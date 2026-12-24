use crate::{
    compiler::{
        constants::ConstantMap,
        map::SymbolMap,
        modules::{MANGLER_PREFIX, MANGLER_SEPARATOR},
        passes::{
            analysis::SemanticAnalysis, begin::flatten_begins_and_expand_defines,
            hygiene::ResolveByScopes, opt::SingleExprOptimizer, shadow::RenameShadowedVariables,
            VisitorMutUnitRef,
        },
    },
    core::{instructions::u24, labels::Expr},
    gc::Shared,
    parser::{
        expand_visitor::{GlobalMap, RequiredKernelMacros},
        interner::InternedString,
        kernel::{Kernel, Phase1Import},
        parser::{
            lower_entire_ast_binding, lower_expanded_ast_binding,
            lower_macro_and_require_definitions, SourcesCollector,
        },
    },
    rvals::{AsRefSteelVal, SteelString},
    steel_vm::{engine::ModuleContainer, primitives::constant_primitives},
    LambdaMetadataTable,
};
use crate::{
    core::{instructions::Instruction, opcode::OpCode},
    parser::parser::Sources,
};

use alloc::borrow::Cow;
use compact_str::CompactString;
use core::iter::Iterator;
use std::{
    collections::{HashMap, HashSet},
    path::PathBuf,
};

use rustc_hash::{FxBuildHasher, FxHashMap, FxHashSet};
use serde::{Deserialize, Serialize};
use steel_parser::{ast::PROVIDE, span::Span};

use crate::rvals::{Result, SteelVal};

use super::passes::contracts::{ContractFacts, ProvenCalls};
use crate::parser::ast::ExprKind;
use crate::parser::expander::SteelMacro;
use crate::parser::parser::SyntaxObject;
use crate::parser::parser::{ParseError, Parser};
use crate::parser::tokens::Datum;

// use crate::core::instructions::{densify, DenseInstruction};

use crate::config::ContractChecking;
use crate::stop;

use crate::steel_vm::const_evaluation::ConstantEvaluatorManager;

use super::{
    constants::SerializableConstantMap,
    modules::{steel_search_dirs, CompiledModule, ModuleManager, SourceModuleResolver},
    passes::{analysis::Analysis, mangle::NameMangler},
    program::RawProgramWithSymbols,
};

use crate::values::HashMap as ImmutableHashMap;

#[cfg(feature = "profiling")]
use crate::time::Instant;

#[derive(PartialEq, Eq, PartialOrd, Ord, Debug)]
enum DefineKind {
    Flat,
    Closure,
}

#[derive(Debug)]
struct FlatDefineLocation {
    kind: DefineKind,
    location: (usize, usize),
}

#[derive(Default)]
pub struct DebruijnIndicesInterner {
    flat_defines: HashMap<InternedString, FlatDefineLocation>,
    second_pass_defines: HashSet<InternedString>,
    // Defined before this compile too, like at the repl, so a reference before the new
    // definition means the old one
    redefined: HashSet<InternedString>,
}

impl DebruijnIndicesInterner {
    pub fn collect_first_pass_defines(
        &mut self,
        index: usize,
        instructions: &mut [Instruction],
        symbol_map: &mut SymbolMap,
    ) -> Result<()> {
        let mut flat_defines_non_closure: HashSet<InternedString> = HashSet::default();

        for i in 2..instructions.len() {
            match (&instructions[i], &instructions[i - 1], &instructions[i - 2]) {
                (
                    Instruction {
                        op_code: OpCode::BIND,
                        contents:
                            Some(Expr::Atom(SyntaxObject {
                                ty: Datum::Identifier(s),
                                // span,
                                ..
                            })),
                        ..
                    },
                    Instruction {
                        op_code: OpCode::EDEF,
                        ..
                    },
                    Instruction {
                        op_code: OpCode::ECLOSURE,
                        ..
                    },
                ) => {
                    // Exiting a definition, clear it
                    flat_defines_non_closure.clear();

                    if symbol_map.contains(*s) {
                        self.redefined.insert(*s);
                    }

                    let idx = symbol_map.define(s);
                    self.flat_defines.insert(
                        s.to_owned(),
                        FlatDefineLocation {
                            kind: DefineKind::Closure,
                            location: (index, i),
                        },
                    );

                    if let Some(x) = instructions.get_mut(i) {
                        x.payload_size = u24::from_usize(idx);
                    }
                }
                (
                    Instruction {
                        op_code: OpCode::BIND,
                        contents:
                            Some(Expr::Atom(SyntaxObject {
                                ty: Datum::Identifier(s),
                                span,
                                ..
                            })),
                        ..
                    },
                    Instruction {
                        op_code: OpCode::EDEF,
                        ..
                    },
                    ..,
                ) => {
                    if symbol_map.contains(*s) {
                        self.redefined.insert(*s);
                    }

                    let idx = symbol_map.define(s);
                    self.flat_defines.insert(
                        s.to_owned(),
                        FlatDefineLocation {
                            kind: DefineKind::Flat,
                            location: (index, i),
                        },
                    );

                    if flat_defines_non_closure.contains(s) {
                        stop!(BadSyntax => format!("Cannot reference identifier before its definition: {}", s.resolve()); *span);
                    }

                    flat_defines_non_closure.clear();

                    // self.flat_defines_idx.insert(idx);
                    // flat_defines_non_closure.insert(s.to_owned());

                    if let Some(x) = instructions.get_mut(i) {
                        x.payload_size = u24::from_usize(idx);
                    }
                }
                (
                    Instruction {
                        op_code:
                            OpCode::CALLGLOBAL | OpCode::CALLGLOBALNOARITY | OpCode::CALLPRIMITIVE,
                        contents:
                            Some(Expr::Atom(SyntaxObject {
                                ty: Datum::Identifier(s),
                                ..
                            })),
                        ..
                    },
                    ..,
                ) => {
                    // We're referencing things within the scope
                    flat_defines_non_closure.insert(*s);
                }

                _ => {}
            }
        }

        Ok(())
    }

    pub fn collect_second_pass_defines(
        &mut self,
        index: usize,
        instructions: &mut [Instruction],
        symbol_map: &mut SymbolMap,
    ) -> Result<()> {
        // let mut second_pass_defines: HashSet<String> = HashSet::new();

        // Only a function body runs after the definitions after it. A let scope runs now.
        let mut closure_depth = 0;

        // name mangle
        // Replace all identifiers with indices
        for i in 0..instructions.len() {
            match &instructions[i] {
                Instruction {
                    op_code: OpCode::SCLOSURE | OpCode::NEWSCLOSURE | OpCode::PUREFUNC,
                    ..
                } => {
                    closure_depth += 1;
                }
                Instruction {
                    op_code: OpCode::ECLOSURE,
                    ..
                } => {
                    closure_depth -= 1;
                }
                Instruction {
                    op_code: OpCode::BEGINSCOPE,
                    ..
                } => {}
                Instruction {
                    op_code: OpCode::LETENDSCOPE,
                    ..
                } => {}
                Instruction {
                    op_code: OpCode::BIND,
                    contents:
                        Some(Expr::Atom(SyntaxObject {
                            ty: Datum::Identifier(s),
                            ..
                        })),
                    ..
                } => {
                    // Keep track of where the defines actually are in the process
                    self.second_pass_defines.insert(s.to_owned());

                    // let idx = symbol_map.get(s).unwrap();

                    // self.second_pass_defines_idx.insert(idx);
                }
                Instruction {
                    op_code: OpCode::PUSH,
                    contents:
                        Some(Expr::Atom(SyntaxObject {
                            ty: Datum::Identifier(s),
                            span,
                            ..
                        })),
                    ..
                }
                | Instruction {
                    op_code: OpCode::SET,
                    contents:
                        Some(Expr::Atom(SyntaxObject {
                            ty: Datum::Identifier(s),
                            span,
                            ..
                        })),
                    ..
                } => {
                    let flat_define = self.flat_defines.get(s);

                    if flat_define.is_some()
                        && self.second_pass_defines.get(s).is_none()
                        && !self.redefined.contains(s)
                    {
                        if closure_depth == 0 {
                            let formatted = if s.resolve().starts_with(MANGLER_PREFIX) {
                                s.resolve()
                                    .split_once(MANGLER_SEPARATOR)
                                    .map(|x| x.1)
                                    .unwrap_or(s.resolve())
                            } else {
                                s.resolve()
                            };

                            let message = format!(
                                "Cannot reference an identifier before its definition: {formatted}"
                            );
                            stop!(FreeIdentifier => message; *span);
                        } else {
                            // If the depth is greater than 0, then we're in a weird spot.
                            // Consider the following:
                            //
                            // (define (foo)
                            //   (list bar 10))
                            // (define bar (foo))
                            //
                            // This should be disallowed, so we need to check if this
                            // definition came _before_ what we wanted.

                            let flat_define = flat_define.unwrap();

                            if flat_define.kind == DefineKind::Flat
                                && flat_define.location < (index, i)
                            {
                                let formatted = if s.resolve().starts_with(MANGLER_PREFIX) {
                                    s.resolve()
                                        .split_once(MANGLER_SEPARATOR)
                                        .map(|x| x.1)
                                        .unwrap_or(s.resolve())
                                } else {
                                    s.resolve()
                                };

                                let message = format!(
                                    "Cannot reference an identifier before its definition: {formatted}"
                                );
                                stop!(FreeIdentifier => message; *span);
                            }
                        }
                    }

                    let idx = symbol_map.get(s).map_err(|e| e.set_span(*span))?;

                    // TODO commenting this for now
                    if let Some(x) = instructions.get_mut(i) {
                        x.payload_size = u24::from_usize(idx);
                    }
                }
                Instruction {
                    op_code: OpCode::CALLGLOBAL | OpCode::CALLGLOBALNOARITY | OpCode::CALLPRIMITIVE,
                    contents:
                        Some(Expr::Atom(SyntaxObject {
                            ty: Datum::Identifier(s),
                            span,
                            ..
                        })),
                    ..
                }
                | Instruction {
                    op_code: OpCode::CALLGLOBALTAIL | OpCode::CALLGLOBALTAILNOARITY,
                    contents:
                        Some(Expr::Atom(SyntaxObject {
                            ty: Datum::Identifier(s),
                            span,
                            ..
                        })),
                    ..
                } => {
                    if self.flat_defines.get(s).is_some()
                        && self.second_pass_defines.get(s).is_none()
                        && closure_depth == 0
                        && !self.redefined.contains(s)
                    {
                        let formatted = if s.resolve().starts_with(MANGLER_PREFIX) {
                            s.resolve()
                                .split_once(MANGLER_SEPARATOR)
                                .map(|x| x.1)
                                .unwrap_or(s.resolve())
                        } else {
                            s.resolve()
                        };

                        let message = format!(
                            "Cannot reference an identifier before its definition: {formatted}"
                        );
                        stop!(FreeIdentifier => message; *span);
                    }

                    if self.flat_defines.get(s).is_some()
                        && self.second_pass_defines.get(s).is_some()
                        && closure_depth == 0
                    {
                        let location = self.flat_defines.get(s).unwrap();
                        if let DefineKind::Flat = location.kind {
                            if (index, i) < location.location {
                                let formatted = if s.resolve().starts_with(MANGLER_PREFIX) {
                                    s.resolve()
                                        .split_once(MANGLER_SEPARATOR)
                                        .map(|x| x.1)
                                        .unwrap_or(s.resolve())
                                } else {
                                    s.resolve()
                                };

                                let message = format!("Cannot reference an identifier before its definition: {formatted}");
                                stop!(FreeIdentifier => message; *span);
                            }
                        }
                    }

                    let idx = symbol_map.get(s).map_err(|e| e.set_span(*span))?;

                    // TODO commenting this for now
                    if let Some(x) = instructions.get_mut(i) {
                        x.payload_size = u24::from_usize(idx);
                    }
                }
                _ => {}
            }
        }

        Ok(())
    }
}

#[derive(Clone, Copy, PartialEq, PartialOrd, Serialize, Deserialize)]
pub enum OptLevel {
    Zero = 0,
    One,
    Two,
    Three,
}

#[derive(Clone, Debug, serde::Serialize, serde::Deserialize)]
pub(crate) struct KernelDefMacroSpec {
    pub(crate) _env: String,
    // The macros the program can use, by the names it uses them by
    pub(crate) exported: FxHashMap<InternedString, InternedString>,
    pub(crate) name_mangler: NameMangler,
}

// Field names and mutability of the structs a top level defines
pub(crate) type TopLevelStructs = FxHashMap<InternedString, (Vec<InternedString>, bool)>;

#[derive(Clone)]
pub struct Compiler {
    pub(crate) symbol_map: SymbolMap,
    pub(crate) constant_map: ConstantMap,
    pub(crate) macro_env: FxHashMap<InternedString, SteelMacro>,
    pub(crate) module_manager: ModuleManager,
    opt_level: OptLevel,
    pub(crate) kernel: Option<Kernel>,
    // Whether the jit compiles this engine's functions. Off for the engines
    // macros run in (`Engine::new_kernel`, `Kernel`).
    pub(crate) jit: bool,
    // Whether a call known to break a contract is an error when it's compiled
    pub(crate) check_contracts: crate::config::ContractChecking,
    // The calls known to break a contract that `check_contracts` had warned about
    pub(crate) contract_warnings: Vec<super::passes::contracts::ProvenViolation>,
    // The names the programs compiled so far have, outside their modules,
    // for what modules provide under a contract. A call by one in a later
    // program is checked against the contract.
    pub(crate) contracted_imports: Vec<super::passes::pass_queries::ProgramImport>,
    // What to do with the checks of contracts that are known to pass
    pub(crate) proven_calls: ProvenCalls,
    // The use made of what contracts say of values
    pub(crate) contract_facts: ContractFacts,
    // Whether code is compiled for a debugger (`Engine::set_debugging`):
    // without the optimisations that hide variables, values and frames
    pub(crate) debug: bool,
    // What debug compiles recorded about each function, by id
    pub(crate) debug_info: FxHashMap<u32, alloc::sync::Arc<crate::steel_vm::debugger::FunctionDebug>>,
    // Compiler passes written in Steel, run in the kernel
    pub(crate) steel_passes: crate::compiler::passes::steel_passes::SteelPasses,
    mangled_identifiers: FxHashMap<InternedString, InternedString>,
    // Try this out?
    lifted_kernel_environments: HashMap<String, KernelDefMacroSpec>,
    // The `begin-for-syntax` bindings the top level's transformers import
    phase1_imports: Vec<Phase1Import>,
    template_globals: crate::compiler::passes::hygiene::TemplateGlobals,
    // Macros that... we need to compile against directly at the top level
    // This is really just a hack, but it solves cases for interactively
    // running at the top level using private macros.
    lifted_macro_environments: HashMap<PathBuf, HashSet<InternedString>>,

    analysis: Analysis,
    shadowed_variable_renamer: RenameShadowedVariables,

    pub(crate) search_dirs: Vec<PathBuf>,

    // Include all the sources, module container, and constants
    // so that we can reference those at runtime. We probably should
    // just ignore the constants function in general. This unfortunately,
    // is under the hood, shared references to the engine, since we
    // want to have the compiler share everything with the runtime.
    pub(crate) sources: Sources,
    pub(crate) builtin_modules: ModuleContainer,

    // Prelude names given another value at the top level or by the host.
    // References to these stay as globals instead of `#%prim.` names.
    pub(crate) redefined_builtins: FxHashSet<InternedString>,

    top_level_variables: FxHashSet<InternedString>,
    // Docs added by `#%function-ptr-table-add`
    pub(crate) function_docs: LambdaMetadataTable,
    top_level_structs: TopLevelStructs,
    template_imports: Vec<crate::parser::expand_visitor::TemplateImport>,

    // While a compile lowers its modules one at a time: the constants the ones
    // so far defined (`STEEL_SEPARATE_MODULES`)
    module_constants: Vec<(InternedString, SteelVal)>,
    // A module's code as later modules lowered on their own should see it
    pending_snapshots: Vec<(PathBuf, ExprKind)>,
    // Each group lowered, for code generation
    group_lengths: Vec<LoweredGroup>,
    // What the module being lowered defines as constants, for the later ones
    learned_constants: Vec<(InternedString, SteelVal)>,
    // The calls this compile found to break a contract, until they are reported
    found_violations: Vec<super::passes::contracts::ProvenViolation>,
    // What modules compiled from source left for later ones, to keep on disk
    // once their code is made (`module_cache`)
    module_keeps: FxHashMap<PathBuf, ModuleKeep>,
}

// A group of statements lowered on its own
#[derive(Clone)]
enum LoweredGroup {
    // This many statements, a module's block if it has a path
    Code(usize, Option<PathBuf>),
    // A module read from the disk cache, whose code is ready
    Cached(Box<crate::compiler::module_cache::CachedModule>),
}

#[derive(Clone, Default)]
struct ModuleKeep {
    snapshot: Option<ExprKind>,
    learned: Vec<(InternedString, SteelVal)>,
    non_mutable: Vec<InternedString>,
    object: Option<core::result::Result<crate::compiler::module_cache::SavedObject, String>>,
}

/// A compiler's state for a boot image saved to disk: what a later compile
/// reads. Caches (the analysis, the renamer), the Steel passes'
/// settings, search directories and the builtin modules come fresh where it's
/// restored. Constants are saved separately (`steel_vm::boot_image`), since
/// executables and the compiler share the map.
#[derive(serde::Serialize, serde::Deserialize)]
pub(crate) struct SavedCompiler {
    symbol_map: SymbolMap,
    macro_env: FxHashMap<InternedString, SteelMacro>,
    module_manager: crate::compiler::modules::SavedModuleManager,
    opt_level: OptLevel,
    mangled_identifiers: FxHashMap<InternedString, InternedString>,
    lifted_kernel_environments: HashMap<String, KernelDefMacroSpec>,
    phase1_imports: Vec<Phase1Import>,
    template_globals: crate::compiler::passes::hygiene::TemplateGlobals,
    lifted_macro_environments: HashMap<PathBuf, HashSet<InternedString>>,
    sources: Sources,
    redefined_builtins: FxHashSet<InternedString>,
    top_level_variables: FxHashSet<InternedString>,
    top_level_structs: TopLevelStructs,
    template_imports: Vec<crate::parser::expand_visitor::TemplateImport>,
    // Local names the renamer has handed out: names stay unique across compiles
    issued_names: (Vec<InternedString>, Vec<(InternedString, u32)>),
}

/// What a map gained, changed and lost, from one saved state to another. Values
/// are compared as written, without syntax object ids (copies of syntax get new
/// ones).
#[derive(Clone, serde::Serialize, serde::Deserialize)]
pub(crate) struct MapDelta<K, V> {
    changed: Vec<(K, V)>,
    removed: Vec<K>,
}

pub(crate) fn same_when_written<T: Serialize>(a: &T, b: &T) -> bool {
    steel_parser::tables::comparing(
        || matches!((crate::values::serde::bincode_to_vec(a), crate::values::serde::bincode_to_vec(b)), (Ok(a), Ok(b)) if a == b),
    )
}

impl<K, V> MapDelta<K, V>
where
    K: Clone + Eq + core::hash::Hash,
    V: Clone + Serialize,
{
    pub(crate) fn between<'a>(
        base: impl IntoIterator<Item = (&'a K, &'a V)>,
        new: impl IntoIterator<Item = (&'a K, &'a V)>,
    ) -> Self
    where
        K: 'a,
        V: 'a,
    {
        let base: FxHashMap<&K, &V> = base.into_iter().collect();
        let new: FxHashMap<&K, &V> = new.into_iter().collect();
        MapDelta {
            changed: new
                .iter()
                .filter(|(k, v)| base.get(*k).is_none_or(|old| !same_when_written(*old, **v)))
                .map(|(k, v)| ((*k).clone(), (*v).clone()))
                .collect(),
            removed: base
                .keys()
                .filter(|k| !new.contains_key(*k))
                .map(|k| (*k).clone())
                .collect(),
        }
    }

    pub(crate) fn into_parts(self) -> (Vec<(K, V)>, Vec<K>) {
        (self.changed, self.removed)
    }

    pub(crate) fn apply<S: core::hash::BuildHasher>(self, map: &mut HashMap<K, V, S>) {
        for key in &self.removed {
            map.remove(key);
        }
        map.extend(self.changed);
    }

    // For maps kept as lists of pairs, keeping their order
    pub(crate) fn apply_to_pairs(self, pairs: &mut Vec<(K, V)>) {
        pairs.retain(|(k, _)| !self.removed.contains(k));
        for (key, value) in self.changed {
            match pairs.iter_mut().find(|(k, _)| *k == key) {
                Some(pair) => pair.1 = value,
                None => pairs.push((key, value)),
            }
        }
    }
}

/// A saved compiler, as what changed from another (the pass engine's image,
/// from the default engine's)
#[derive(Clone, serde::Serialize, serde::Deserialize)]
pub(crate) struct SavedCompilerDelta {
    symbol_map: SymbolMap,
    macro_env: MapDelta<InternedString, SteelMacro>,
    module_manager: crate::compiler::modules::SavedModuleManagerDelta,
    opt_level: OptLevel,
    mangled_identifiers: FxHashMap<InternedString, InternedString>,
    lifted_kernel_environments: HashMap<String, KernelDefMacroSpec>,
    phase1_imports: Vec<Phase1Import>,
    template_globals: crate::compiler::passes::hygiene::TemplateGlobals,
    lifted_macro_environments: MapDelta<PathBuf, HashSet<InternedString>>,
    sources: Sources,
    redefined_builtins: FxHashSet<InternedString>,
    top_level_variables: FxHashSet<InternedString>,
    top_level_structs: TopLevelStructs,
    template_imports: Vec<crate::parser::expand_visitor::TemplateImport>,
    issued_names: (Vec<InternedString>, Vec<(InternedString, u32)>),
}

impl SavedCompiler {
    /// What changed from `base`
    pub(crate) fn delta_from(self, base: &SavedCompiler) -> SavedCompilerDelta {
        // Every field, so a new one is given a place in the delta
        let SavedCompiler {
            symbol_map,
            macro_env,
            module_manager,
            opt_level,
            mangled_identifiers,
            lifted_kernel_environments,
            phase1_imports,
            template_globals,
            lifted_macro_environments,
            sources,
            redefined_builtins,
            top_level_variables,
            top_level_structs,
            template_imports,
            issued_names,
        } = self;
        SavedCompilerDelta {
            symbol_map,
            macro_env: MapDelta::between(&base.macro_env, &macro_env),
            module_manager: module_manager.delta_from(&base.module_manager),
            opt_level,
            mangled_identifiers,
            lifted_kernel_environments,
            phase1_imports,
            template_globals,
            lifted_macro_environments: MapDelta::between(
                &base.lifted_macro_environments,
                &lifted_macro_environments,
            ),
            sources,
            redefined_builtins,
            top_level_variables,
            top_level_structs,
            template_imports,
            issued_names,
        }
    }

    /// `self` with what changed applied
    pub(crate) fn with_delta(mut self, delta: SavedCompilerDelta) -> SavedCompiler {
        let SavedCompilerDelta {
            symbol_map,
            macro_env,
            module_manager,
            opt_level,
            mangled_identifiers,
            lifted_kernel_environments,
            phase1_imports,
            template_globals,
            lifted_macro_environments,
            sources,
            redefined_builtins,
            top_level_variables,
            top_level_structs,
            template_imports,
            issued_names,
        } = delta;
        macro_env.apply(&mut self.macro_env);
        lifted_macro_environments.apply(&mut self.lifted_macro_environments);
        SavedCompiler {
            symbol_map,
            macro_env: self.macro_env,
            module_manager: self.module_manager.with_delta(module_manager),
            opt_level,
            mangled_identifiers,
            lifted_kernel_environments,
            phase1_imports,
            template_globals,
            lifted_macro_environments: self.lifted_macro_environments,
            sources,
            redefined_builtins,
            top_level_variables,
            top_level_structs,
            template_imports,
            issued_names,
        }
    }
}

impl SavedCompilerDelta {
    /// The modules it adds or changes
    pub(crate) fn modules(&self) -> Vec<(PathBuf, CompactString)> {
        self.module_manager.module_prefixes()
    }
}

// How many contract warnings a compiler holds for its host to take
const MOST_CONTRACT_WARNINGS_KEPT: usize = 1000;

impl Compiler {
    /// Makes this compiler, a copy of the one a delta was made from, the one it
    /// was made to: the constants and the kernel are set apart
    pub(crate) fn apply_delta(&mut self, delta: SavedCompilerDelta) {
        // Every field, so a new one is applied here
        let SavedCompilerDelta {
            symbol_map,
            macro_env,
            module_manager,
            opt_level,
            mangled_identifiers,
            lifted_kernel_environments,
            phase1_imports,
            template_globals,
            lifted_macro_environments,
            sources,
            redefined_builtins,
            top_level_variables,
            top_level_structs,
            template_imports,
            issued_names,
        } = delta;
        self.symbol_map = symbol_map;
        macro_env.apply(&mut self.macro_env);
        self.module_manager.apply_delta(module_manager);
        self.opt_level = opt_level;
        self.mangled_identifiers = mangled_identifiers;
        self.lifted_kernel_environments = lifted_kernel_environments;
        self.phase1_imports = phase1_imports;
        self.template_globals = template_globals;
        lifted_macro_environments.apply(&mut self.lifted_macro_environments);
        self.sources = sources;
        self.redefined_builtins = redefined_builtins;
        self.top_level_variables = top_level_variables;
        self.template_imports = template_imports;
        self.shadowed_variable_renamer
            .restore_issued_names(issued_names);
    }

    /// Everything but the constants and the kernel, see `SavedCompiler`
    pub(crate) fn save(&self) -> SavedCompiler {
        // Every field, so a new one has to be saved here or said why not
        let Compiler {
            symbol_map,
            // Saved on its own, with the values it holds
            constant_map: _,
            macro_env,
            module_manager,
            opt_level,
            // Saved on its own (`SavedKernel`)
            kernel: _,
            // Settings, read from the environment again
            steel_passes: _,
            mangled_identifiers,
            lifted_kernel_environments,
            phase1_imports,
            template_globals,
            lifted_macro_environments,
            // Rebuilt from scratch by every compile (`fresh_from_exprs`)
            analysis: _,
            // Only during a compile
            module_constants: _,
            pending_snapshots: _,
            group_lengths: _,
            module_keeps: _,
            learned_constants: _,
            found_violations: _,
            jit: _,
            check_contracts: _,
            contract_warnings: _,
            // Not saved: calls by these names go unreported until the
            // module is required again
            contracted_imports: _,
            proven_calls: _,
            contract_facts: _,
            debug: _,
            debug_info: _,
            shadowed_variable_renamer,
            // The host's
            search_dirs: _,
            builtin_modules: _,
            sources,
            redefined_builtins,
            top_level_variables,
            top_level_structs,
            template_imports,
            // Its values can't be serialized
            function_docs: _,
        } = self;
        SavedCompiler {
            symbol_map: symbol_map.clone(),
            macro_env: macro_env.clone(),
            module_manager: module_manager.save(),
            opt_level: *opt_level,
            mangled_identifiers: mangled_identifiers.clone(),
            lifted_kernel_environments: lifted_kernel_environments.clone(),
            phase1_imports: phase1_imports.clone(),
            template_globals: template_globals.clone(),
            lifted_macro_environments: lifted_macro_environments.clone(),
            sources: sources.clone(),
            redefined_builtins: redefined_builtins.clone(),
            top_level_variables: top_level_variables.clone(),
            top_level_structs: top_level_structs.clone(),
            template_imports: template_imports.clone(),
            issued_names: shadowed_variable_renamer.issued_names(),
        }
    }

    /// A compiler with the saved state, `constant_map`, and no kernel
    pub(crate) fn restore(
        saved: SavedCompiler,
        constant_map: ConstantMap,
        builtin_modules: ModuleContainer,
    ) -> Compiler {
        let mut compiler = Compiler::default_without_kernel(saved.sources, builtin_modules);
        compiler.symbol_map = saved.symbol_map;
        compiler.constant_map = constant_map;
        compiler.macro_env = saved.macro_env;
        compiler.module_manager.restore(saved.module_manager);
        compiler.opt_level = saved.opt_level;
        compiler.mangled_identifiers = saved.mangled_identifiers;
        compiler.lifted_kernel_environments = saved.lifted_kernel_environments;
        compiler.phase1_imports = saved.phase1_imports;
        compiler.template_globals = saved.template_globals;
        compiler.lifted_macro_environments = saved.lifted_macro_environments;
        compiler.redefined_builtins = saved.redefined_builtins;
        compiler.top_level_variables = saved.top_level_variables;
        compiler.template_imports = saved.template_imports;
        compiler
            .shadowed_variable_renamer
            .restore_issued_names(saved.issued_names);
        compiler
    }
}

pub struct SerializableCompiler {
    pub(crate) symbol_map: SymbolMap,
    pub(crate) constant_map: SerializableConstantMap,
    pub(crate) macro_env: FxHashMap<InternedString, SteelMacro>,
    pub(crate) opt_level: OptLevel,
    pub(crate) module_manager: ModuleManager,
}

impl SerializableCompiler {
    #[allow(unused)]
    pub(crate) fn into_compiler(self) -> Compiler {
        let mut compiler = Compiler::default();

        compiler.symbol_map = self.symbol_map;
        compiler.constant_map = ConstantMap::from_serialized(self.constant_map).unwrap();
        compiler.macro_env = self.macro_env;
        compiler.opt_level = self.opt_level;
        compiler.module_manager = self.module_manager;

        compiler
    }
}

pub(crate) enum StringOrSteelString {
    String(String),
    SteelString(SteelString),
}

impl Compiler {
    pub(crate) fn get_doc(&self, value: SteelVal) -> Option<StringOrSteelString> {
        #[cfg(not(feature = "sync"))]
        use crate::gc::shared::ShareableMut;

        for module in self.builtin_modules.inner().values() {
            let doc = module.search(value.clone());

            // If we found a doc on the fast path, just return
            if let Some(doc) = doc {
                let string = doc.doc.map(|x| x.0.to_string());
                return string.map(StringOrSteelString::String);
            }

            for (key, module_value) in module.module.read().values.iter() {
                if value.ptr_eq(module_value) {
                    let doc = module.get_documentation(key);
                    return doc.map(StringOrSteelString::String);
                }
            }
        }

        self.function_docs
            .get(value)
            .map(StringOrSteelString::SteelString)
    }

    // A better solution _in general_ would be to replace the source
    // id with some kind of weak pointer. The problem there, is that
    // we don't have a perfect solution to converting from an expr
    // representation to a steel representation. Thus, we have to
    // do this walk, and occasionally have to do some kind of heuristic
    // for deciding when to clean incremental expressions.
    //
    // Note: We _probably_ also have to check the running bytecode?
    // Note sure how we'd do that besides doing a full walk. We can
    // probably just check the spans on the interner itself, but that would
    // require access to the runtime as well.
    pub(crate) fn gc_sources<'a>(
        &mut self,
        runtime_spans: impl Iterator<Item = &'a Shared<[Span]>>,
    ) {
        if self.sources.should_gc() {
            let mut sources = SourcesCollector::default();

            for spans in runtime_spans {
                for span in spans.iter() {
                    if let Some(source) = span.source_id() {
                        sources.add(source);
                    }
                }
            }

            // Visit all of the expressions, make sure those sources
            // don't get dropped. Figure out a better way to do this, but for
            // now we can just prune the expressions if it comes to that.
            // All the macros that exist in the top level macro environment
            for m in self.macro_env.values() {
                for expr in m.exprs() {
                    sources.visit(expr);
                }
            }

            // All the macros that exist in the modules macro environments
            for (path, module) in self.modules() {
                if let Some(id) = self.sources.get_source_id(path) {
                    sources.add(id);
                }

                for expr in &module.ast {
                    sources.visit(expr);
                }

                for m in module.macro_map.values() {
                    for expr in m.exprs() {
                        sources.visit(expr);
                    }
                }
            }

            for expression in self
                .builtin_modules
                .inner()
                .values()
                .map(|x| x.cached_expression())
            {
                #[cfg(not(feature = "sync"))]
                use crate::gc::shared::ShareableMut;
                let expression = expression.read();
                if let Some(expression) = expression.as_ref() {
                    sources.visit(expression);
                }
            }

            self.sources.gc(sources.into_set());
            // println!("Time taken: {:?}", now.elapsed());
        }
    }

    #[allow(unused)]
    pub(crate) fn into_serializable_compiler(self) -> Result<SerializableCompiler> {
        Ok(SerializableCompiler {
            symbol_map: self.symbol_map,
            constant_map: self.constant_map.into_serializable_map(),
            macro_env: self.macro_env,
            opt_level: self.opt_level,
            module_manager: self.module_manager,
        })
    }
}

impl Default for Compiler {
    fn default() -> Self {
        Compiler::new(
            SymbolMap::new(),
            ConstantMap::new(),
            FxHashMap::default(),
            ModuleManager::default(),
            Sources::default(),
            ModuleContainer::default(),
        )
    }
}

impl Compiler {
    fn new(
        symbol_map: SymbolMap,
        constant_map: ConstantMap,
        macro_env: FxHashMap<InternedString, SteelMacro>,
        module_manager: ModuleManager,
        sources: Sources,
        builtin_modules: ModuleContainer,
    ) -> Compiler {
        // Include additional search directories by default
        let search_dirs = steel_search_dirs();

        Compiler {
            symbol_map,
            constant_map,
            macro_env,
            module_manager,
            opt_level: OptLevel::Three,
            kernel: None,
            mangled_identifiers: FxHashMap::default(),
            lifted_kernel_environments: HashMap::new(),
            steel_passes: crate::compiler::passes::steel_passes::SteelPasses::from_config(),
            phase1_imports: Vec::new(),
            template_globals: Default::default(),
            lifted_macro_environments: HashMap::new(),
            analysis: Analysis::pre_allocated(),
            shadowed_variable_renamer: RenameShadowedVariables::default(),
            search_dirs,
            sources,
            builtin_modules,
            redefined_builtins: FxHashSet::default(),
            top_level_variables: FxHashSet::default(),
            top_level_structs: TopLevelStructs::default(),
            function_docs: LambdaMetadataTable::new(),
            template_imports: Vec::new(),
            module_constants: Vec::new(),
            pending_snapshots: Vec::new(),
            group_lengths: Vec::new(),
            module_keeps: FxHashMap::default(),
            learned_constants: Vec::new(),
            found_violations: Vec::new(),
            jit: true,
            check_contracts: crate::config::config().check_contracts,
            contract_warnings: Vec::new(),
            contracted_imports: Vec::new(),
            proven_calls: ProvenCalls::from_config(),
            contract_facts: ContractFacts::from_config(),
            debug: false,
            debug_info: FxHashMap::default(),
        }
    }

    fn new_with_kernel(
        symbol_map: SymbolMap,
        constant_map: ConstantMap,
        macro_env: FxHashMap<InternedString, SteelMacro>,
        module_manager: ModuleManager,
        kernel: Kernel,
        sources: Sources,
        builtin_modules: ModuleContainer,
    ) -> Compiler {
        let search_dirs = steel_search_dirs();

        Compiler {
            symbol_map,
            constant_map,
            macro_env,
            module_manager,
            opt_level: OptLevel::Three,
            kernel: Some(kernel),
            mangled_identifiers: FxHashMap::default(),
            lifted_kernel_environments: HashMap::new(),
            steel_passes: crate::compiler::passes::steel_passes::SteelPasses::from_config(),
            phase1_imports: Vec::new(),
            template_globals: Default::default(),
            lifted_macro_environments: HashMap::new(),
            analysis: Analysis::pre_allocated(),
            shadowed_variable_renamer: RenameShadowedVariables::default(),
            search_dirs,
            sources,
            builtin_modules,
            redefined_builtins: FxHashSet::default(),
            top_level_variables: FxHashSet::default(),
            top_level_structs: TopLevelStructs::default(),
            function_docs: LambdaMetadataTable::new(),
            template_imports: Vec::new(),
            module_constants: Vec::new(),
            pending_snapshots: Vec::new(),
            group_lengths: Vec::new(),
            module_keeps: FxHashMap::default(),
            learned_constants: Vec::new(),
            found_violations: Vec::new(),
            jit: true,
            check_contracts: crate::config::config().check_contracts,
            contract_warnings: Vec::new(),
            contracted_imports: Vec::new(),
            proven_calls: ProvenCalls::from_config(),
            contract_facts: ContractFacts::from_config(),
            debug: false,
            debug_info: FxHashMap::default(),
        }
    }

    pub fn default_with_kernel(sources: Sources, builtin_modules: ModuleContainer) -> Compiler {
        Compiler::new_with_kernel(
            SymbolMap::new(),
            ConstantMap::new(),
            FxHashMap::default(),
            ModuleManager::default(),
            Kernel::new(),
            sources,
            builtin_modules,
        )
    }

    pub(crate) fn default_without_kernel(
        sources: Sources,
        builtin_modules: ModuleContainer,
    ) -> Compiler {
        Compiler::new(
            SymbolMap::new(),
            ConstantMap::new(),
            FxHashMap::default(),
            ModuleManager::default(),
            sources,
            builtin_modules,
        )
    }

    /// Registers a name in the underlying symbol map and returns the idx that it maps to
    pub fn register(&mut self, name: &str) -> usize {
        let spur: InternedString = name.into();
        if crate::steel_vm::primitives::PRELUDE_INTERNED_STRINGS.with(|x| x.contains(&spur)) {
            self.redefined_builtins.insert(spur);
        }
        self.symbol_map.add(&spur)
    }

    /// Get the index associated with a name in the underlying symbol map
    /// If the name hasn't been registered, this will return `None`
    pub fn get_idx(&self, name: &str) -> Option<usize> {
        self.symbol_map.get(&InternedString::try_get(name)?).ok()
    }

    pub fn register_builtin(&mut self, name: String, contents: String) {
        self.module_manager.add_builtin_module(name, contents);
    }

    pub fn register_source_module_resolver(
        &mut self,
        resolver: impl SourceModuleResolver + 'static,
    ) {
        self.module_manager.register_module_resolver(resolver);
    }

    pub fn set_module_loader(
        &mut self,
        loader: Option<std::sync::Arc<dyn crate::compiler::modules::ModuleLoader>>,
    ) {
        self.module_manager.set_module_loader(loader);
    }

    pub fn set_require_base(&mut self, base: Option<PathBuf>) {
        self.module_manager.set_require_base(base);
    }

    pub(crate) fn forbid_file_requires(&mut self) {
        self.module_manager.forbid_file_requires();
    }

    pub fn add_search_directory(&mut self, dir: PathBuf) {
        self.search_dirs.push(dir);
    }

    pub fn compile_executable_from_expressions(
        &mut self,
        exprs: Vec<ExprKind>,
    ) -> Result<RawProgramWithSymbols> {
        self.compile_raw_program(exprs, None)
    }

    pub fn compile_executable_from_expressions_from_path(
        &mut self,
        exprs: Vec<ExprKind>,
        path: Option<PathBuf>,
    ) -> Result<RawProgramWithSymbols> {
        self.compile_raw_program(exprs, path)
    }

    pub fn compile_executable<E: AsRef<str> + Into<Cow<'static, str>>>(
        &mut self,
        expr_str: E,
        path: Option<PathBuf>,
    ) -> Result<RawProgramWithSymbols> {
        #[cfg(feature = "profiling")]
        let now = Instant::now();

        let expr_str = expr_str.into();

        let id = self.sources.add_source(expr_str.clone(), path.clone());

        super::passes::with_compile_stack(|| {
            // Could fail here
            let parsed: core::result::Result<Vec<ExprKind>, ParseError> = path
                .as_ref()
                .map(|p| Parser::new_from_source(expr_str.as_ref(), p.clone(), Some(id)))
                .unwrap_or_else(|| Parser::new(expr_str.as_ref(), Some(id)))
                .without_lowering()
                .map(|x| x.and_then(lower_macro_and_require_definitions))
                .collect();

            #[cfg(feature = "profiling")]
            if log::log_enabled!(target: "pipeline_time", log::Level::Debug) {
                log::debug!(target: "pipeline_time", "Parsing Time: {:?}", now.elapsed());
            }

            // TODO fix this hack
            self.compile_raw_program(parsed?, path)
        })
    }

    pub fn fully_expand_to_file<E: AsRef<str> + Into<Cow<'static, str>>>(
        &mut self,
        expr_str: E,
        path: Option<PathBuf>,
    ) -> Result<()> {
        #[cfg(feature = "profiling")]
        let now = Instant::now();

        let expr_str = expr_str.into();

        let id = self.sources.add_source(expr_str.clone(), path.clone());

        // Could fail here
        let parsed: core::result::Result<Vec<ExprKind>, ParseError> = path
            .as_ref()
            .map(|p| Parser::new_from_source(expr_str.as_ref(), p.clone(), Some(id)))
            .unwrap_or_else(|| Parser::new(expr_str.as_ref(), Some(id)))
            .without_lowering()
            .map(|x| x.and_then(lower_macro_and_require_definitions))
            .collect();

        #[cfg(feature = "profiling")]
        if log::log_enabled!(target: "pipeline_time", log::Level::Debug) {
            log::debug!(target: "pipeline_time", "Parsing Time: {:?}", now.elapsed());
        }

        self.expand_to_file(parsed?, path)
    }

    // TODO: Add a flag/function for parsing comments as well
    // Move the body of this function into the other one, so that way we have proper
    pub fn emit_expanded_ast(
        &mut self,
        expr_str: &str,
        path: Option<PathBuf>,
    ) -> Result<Vec<ExprKind>> {
        let id = self.sources.add_source(expr_str.to_string(), path.clone());

        // Could fail here
        let parsed: core::result::Result<Vec<ExprKind>, ParseError> =
            Parser::new(expr_str, Some(id))
                .without_lowering()
                .map(|x| x.and_then(lower_macro_and_require_definitions))
                .collect();

        let parsed = parsed?;

        self.lower_expressions_impl(parsed, path)
    }

    pub fn emit_expanded_ast_without_optimizations(
        &mut self,
        expr_str: &str,
        path: Option<PathBuf>,
    ) -> Result<Vec<ExprKind>> {
        let id = self.sources.add_source(expr_str.to_string(), path.clone());

        // Could fail here
        let parsed: core::result::Result<Vec<ExprKind>, ParseError> =
            Parser::new(expr_str, Some(id))
                .without_lowering()
                .map(|x| x.and_then(lower_macro_and_require_definitions))
                .collect();

        let parsed = parsed?;

        self.expand_ast(parsed, path)
    }

    pub fn compile_module(
        &mut self,
        path: PathBuf,
        builtin_modules: ModuleContainer,
    ) -> Result<()> {
        self.module_manager.add_module(
            path,
            &mut self.macro_env,
            &mut self.kernel,
            &mut self.sources,
            builtin_modules,
        )
    }

    pub fn modules(&self) -> &crate::HashMap<PathBuf, CompiledModule> {
        self.module_manager.modules()
    }

    /// Where `(require "spec")` in `requirer` finds the module, without loading it.
    pub(crate) fn resolve_require(
        &self,
        requirer: &std::path::Path,
        spec: &str,
    ) -> Result<PathBuf> {
        self.module_manager.resolve_require(
            requirer,
            &self.builtin_modules,
            &self.search_dirs,
            spec,
        )
    }

    // A macro the program defines, itself or with its macros, hides a required module's
    // procedural one of its name
    fn hide_required_kernel_macros(&mut self, expr: &ExprKind, generated: &[InternedString]) {
        let mut names: rustc_hash::FxHashSet<InternedString> = generated.iter().copied().collect();
        crate::parser::expand_visitor::defined_macro_names(expr, &mut names);

        for lifted in self.lifted_kernel_environments.values_mut() {
            for name in &names {
                lifted.exported.remove(name);
            }
        }
    }

    pub fn expand_expressions(
        &mut self,
        exprs: Vec<ExprKind>,
        path: Option<PathBuf>,
    ) -> Result<Vec<ExprKind>> {
        // #[cfg(feature = "modules")]
        let statements = self.module_manager.compile_main(
            &mut self.macro_env,
            &mut self.kernel,
            &mut self.sources,
            exprs,
            path,
            self.builtin_modules.clone(),
            &mut self.lifted_kernel_environments,
            &mut self.phase1_imports,
            &mut self.lifted_macro_environments,
            &self.search_dirs,
            &self.symbol_map.map(),
        )?;
        self.template_imports
            .append(&mut self.module_manager.template_imports);
        Ok(statements)

        // #[cfg(not(feature = "modules"))]
        // self.module_manager
        //     .expand_expressions(&mut self.macro_env, exprs)
    }

    // The prefixes of the modules with procedural macros, whose expansions can name any of
    // their globals
    fn procedural_macro_modules(&self) -> Vec<CompactString> {
        let Some(kernel) = self.kernel.as_ref() else {
            return Vec::new();
        };

        self.module_manager
            .modules()
            .values()
            .filter(|module| {
                module
                    .name()
                    .to_str()
                    .is_some_and(|name| kernel.has_procedural_macros(name))
            })
            .map(|module| module.prefix())
            .collect()
    }

    fn generate_instructions_for_executable(
        &mut self,
        mut expanded_statements: Vec<ExprKind>,
        analysis_is_current: bool,
    ) -> Result<Vec<Vec<Instruction>>> {
        let mut results = Vec::with_capacity(expanded_statements.len());
        // let mut instruction_buffer = Vec::new();
        // let mut index_buffer = Vec::new();

        let analysis = {
            let mut analysis = core::mem::take(&mut self.analysis);

            if !analysis_is_current {
                analysis.fresh_from_exprs(&expanded_statements);
            }

            analysis.populate_captures_twice(&expanded_statements);

            // let mut analysis = Analysis::from_exprs(&expanded_statements);
            // analysis.populate_captures(&expanded_statements);
            // analysis.populate_captures(&expanded_statements);
            analysis
        };

        let mut analysis = SemanticAnalysis::from_analysis(&mut expanded_statements, analysis);
        analysis.analyze_arity_checks()?;
        let analysis = analysis.into_analysis();

        // Lowered a module at a time: each one's code is put together on its own,
        // with constants and function ids of its own, then linked
        let groups = core::mem::take(&mut self.group_lengths);
        let lowered: usize = groups
            .iter()
            .map(|g| match g {
                LoweredGroup::Code(n, _) => *n,
                LoweredGroup::Cached(_) => 0,
            })
            .sum();
        // Modules read from the cache are only code here
        let cached = groups.iter().any(|g| matches!(g, LoweredGroup::Cached(_)));
        if cached && lowered != expanded_statements.len() {
            stop!(Generic => "modules read from the cache don't match the statements being compiled");
        }
        if !groups.is_empty() && lowered == expanded_statements.len() {
            let mut statements = expanded_statements.into_iter();
            for group in groups {
                let object = match group {
                    LoweredGroup::Code(length, path) => {
                        let group: Vec<ExprKind> = statements.by_ref().take(length).collect();
                        let object = ModuleObject::compile(&group, &analysis)?;
                        if let Some(keep) = path.and_then(|p| self.module_keeps.get_mut(&p)) {
                            keep.object = Some(object.saved());
                        }
                        object
                    }
                    LoweredGroup::Cached(cached) => ModuleObject::from_saved(&cached.object)
                        .ok_or_else(crate::throw!(Generic => "a module from the cache has a constant that can't be read"))?,
                };
                results.extend(object.link(&mut self.constant_map));
            }
            self.keep_modules();
        } else {
            for expr in expanded_statements {
                let instructions =
                    super::code_gen::CodeGenerator::new(&mut self.constant_map, &analysis)
                        .top_level_compile(&expr)?;

                results.push(instructions);
            }
        }

        // Push down the readable constant map
        self.constant_map.flush();

        // This... cannot be efficient?
        // for idx in index_buffer {
        //     let extracted: Vec<Instruction> = instruction_buffer.drain(0..idx).collect();
        //     results.push(extracted);
        // }

        self.analysis = analysis;

        Ok(results)
    }

    // TODO: Compare this to the lower_expressions_impl and merge the behavior
    // Expands the top level's forms with the macros it defines and those its requires
    // provide, a form at a time
    fn expand_top_level(
        &mut self,
        expanded_statements: &mut Vec<ExprKind>,
        path: Option<PathBuf>,
    ) -> Result<()> {
        let _require_context = crate::compiler::modules::RequireContextGuard::set(
            self.module_manager
                .require_context(path.as_deref(), &self.search_dirs),
        );
        // What the program's names refer to is recorded for "top-level", for macros' literals
        let _current = crate::parser::expand_visitor::CurrentModule::set(
            InternedString::from_static("top-level"),
        );
        let variables = self.top_level_variables.clone();
        let expanding = crate::parser::expand_visitor::ExpandingTopLevel::enter(core::mem::take(
            &mut self.top_level_structs,
        ));
        let expanded = self.expand_top_level_forms(expanded_statements, path);
        self.top_level_structs = expanding.finish();
        if expanded.is_err() {
            self.top_level_variables = variables;
        }
        expanded
    }

    fn expand_top_level_forms(
        &mut self,
        expanded_statements: &mut Vec<ExprKind>,
        path: Option<PathBuf>,
    ) -> Result<()> {
        // Definitions of names spelled like core forms hide the forms, as variables do
        let core_definitions =
            crate::compiler::modules::core_spelled_definitions(expanded_statements);
        self.top_level_variables
            .extend(core_definitions.iter().map(|(name, _)| *name));
        let core_spelled: Vec<InternedString> = self
            .top_level_variables
            .iter()
            .copied()
            .filter(|x| steel_parser::ast::CoreForm::is_core_spelling(*x))
            .collect();

        // Declared first, so earlier phase 1 code can refer to later definitions
        if let Some(kernel) = self.kernel.as_mut() {
            kernel.load_syntax_transformers(
                &mut Vec::new(),
                "top-level".to_string(),
                &self.phase1_imports,
                Vec::new(),
                Vec::new(),
            )?;
            kernel.declare_phase1_names("top-level", expanded_statements)?;
        }

        let mut phase1_queue = Vec::new();
        let mut index = 0;
        'forms: while index <= expanded_statements.len() {
            let at_end = index == expanded_statements.len();
            if !at_end && crate::compiler::modules::has_phase1_require(&expanded_statements[index])
            {
                let mut forms = vec![expanded_statements.remove(index)];
                crate::compiler::modules::lift_phase1_requires(&mut forms);
                expanded_statements.splice(index..index, forms);
            }
            // A begin's require goes before its phase 1 code
            if !at_end && crate::compiler::modules::has_require(&expanded_statements[index]) {
                if let Some(forms) =
                    crate::compiler::modules::begin_forms(&mut expanded_statements[index])
                {
                    expanded_statements.splice(index..=index, forms);
                    continue;
                }
            }
            if !at_end && crate::parser::kernel::is_phase1_form(&expanded_statements[index]) {
                phase1_queue.push(expanded_statements.remove(index));
                continue;
            }
            if !phase1_queue.is_empty() {
                let mut forms = core::mem::take(&mut phase1_queue);
                if let Some(kernel) = self.kernel.as_mut() {
                    kernel.load_syntax_transformers(
                        &mut forms,
                        "top-level".to_string(),
                        &self.phase1_imports,
                        Vec::new(),
                        Vec::new(),
                    )?;
                }
                // What a begin had besides phase 1 code goes back in its place
                if !forms.is_empty() {
                    expanded_statements.splice(index..index, forms);
                    continue;
                }
            }
            if at_end {
                break;
            }
            let expr = &mut expanded_statements[index];
            // Both kinds of macros expand where they're used. Another round is for what a
            // definition of one made, or a required module's macro.
            for round in 0.. {
                if round == MAX_EXPANSION_ROUNDS {
                    stop!(BadSyntax => "macro expansion doesn't finish";
                        crate::parser::span_visitor::get_span(expr));
                }

                // Both kinds of macros, each where it's used: the top level's and those its
                // requires provide
                let required = required_kernel_macros(&mut self.lifted_kernel_environments);
                crate::parser::expand_visitor::expand_top_level_form(
                    expr,
                    &self.macro_env,
                    GlobalMap::Map(self.symbol_map.map()),
                    crate::parser::expand_visitor::KernelExpander::in_environment(
                        self.kernel.as_mut(),
                        self.builtin_modules.clone(),
                        "top-level",
                    )
                    .with_required(required),
                    &self.top_level_variables,
                    &core_definitions,
                    &self.template_imports,
                )?;

                let mut changed = false;
                let generated = crate::parser::expand_visitor::define_generated_macros(
                    expr,
                    &mut self.macro_env,
                    GlobalMap::Map(self.symbol_map.map()),
                )?;
                self.hide_required_kernel_macros(expr, &generated);
                changed |= !generated.is_empty();

                if crate::compiler::modules::has_phase1_require(expr) {
                    let mut forms = vec![expanded_statements.remove(index)];
                    crate::compiler::modules::lift_phase1_requires(&mut forms);
                    expanded_statements.splice(index..index, forms);
                    continue 'forms;
                }
                if crate::compiler::modules::has_require(expr) {
                    self.top_level_require(expanded_statements, index, &path)?;
                    continue 'forms;
                }

                crate::parser::expand_visitor::rename_template_imports(
                    core::slice::from_mut(expr),
                    &self.template_imports,
                );
                lower_entire_ast_binding(expr, &core_spelled)?;

                for (module, shadowed_vars) in &self.lifted_macro_environments {
                    if let Some(macro_env) = self.modules().get(module).map(|x| &x.macro_map) {
                        let source_id = self.sources.get_source_id(module).unwrap();

                        changed |= crate::parser::expand_visitor::expand_with_source_id(
                            expr,
                            macro_env,
                            &shadowed_vars,
                            Some(source_id),
                            GlobalMap::Map(self.symbol_map.map()),
                            &self.top_level_variables,
                            &core_definitions,
                        )?;
                    }
                }

                if !changed {
                    break;
                }
            }

            crate::parser::expand_visitor::strip_loaded_procedural_definitions(expr);
            crate::parser::expand_visitor::expand_keyword_arguments(expr)?;
            lower_expanded_ast_binding(expr, &core_spelled)?;

            let by_scopes = crate::compiler::passes::scopes_check::comparing()
                .then(|| crate::compiler::passes::scopes_check::by_scopes(expr));
            ResolveByScopes::resolve(expr, &mut self.template_globals);
            if let Some(by_scopes) = by_scopes {
                crate::compiler::passes::scopes_check::compare(expr, &by_scopes);
            }
            self.top_level_variables
                .extend(crate::compiler::passes::mangle::collect_globals(
                    core::slice::from_ref(expr),
                ));
            index += 1;
        }

        Ok(())
    }

    fn top_level_require(
        &mut self,
        statements: &mut Vec<ExprKind>,
        index: usize,
        path: &Option<PathBuf>,
    ) -> Result<()> {
        let mut form = core::mem::replace(&mut statements[index], ExprKind::empty());
        if let Some(forms) = crate::compiler::modules::begin_forms(&mut form) {
            statements.splice(index..=index, forms);
            return Ok(());
        }
        crate::compiler::modules::as_require(&mut form);
        let ExprKind::Require(require) = &mut form else {
            unreachable!()
        };
        crate::compiler::modules::split_for_syntax(require);

        let mut specs = Vec::new();
        for spec in &require.modules {
            for expanded in self.expand_top_level_spec(spec, path)? {
                if !crate::compiler::modules::is_require_spec(&expanded) {
                    stop!(BadSyntax => crate::compiler::modules::not_a_require_spec(&expanded); crate::parser::span_visitor::get_span(&expanded));
                }
                specs.push(expanded);
            }
        }
        require.modules = specs;

        self.module_manager.late_require = true;
        let compiled = self.expand_expressions(vec![form], path.clone());
        self.module_manager.late_require = false;
        let mut compiled = compiled?;

        // Not again for what the program already imported, unless it defined the name since
        let names: FxHashSet<InternedString> = compiled
            .iter()
            .filter(|x| required_value(x).is_some())
            .filter_map(defined_name)
            .collect();
        let mut current: FxHashMap<InternedString, Option<String>> = FxHashMap::default();
        for statement in &statements[..index] {
            if let Some(name) = defined_name(statement).filter(|x| names.contains(x)) {
                current.insert(name, required_value(statement));
            }
        }
        compiled.retain(|x| match (defined_name(x), required_value(x)) {
            (Some(name), Some(value)) => current.get(&name) != Some(&Some(value)),
            _ => true,
        });
        if let Some(kernel) = self.kernel.as_mut() {
            kernel.load_syntax_transformers(
                &mut compiled,
                "top-level".to_string(),
                &self.phase1_imports,
                Vec::new(),
                Vec::new(),
            )?;
        }

        statements.splice(index..=index, compiled);
        Ok(())
    }

    fn expand_top_level_spec(
        &mut self,
        spec: &ExprKind,
        path: &Option<PathBuf>,
    ) -> Result<Vec<ExprKind>> {
        let mut expanded = spec.clone();
        // The expander holds the kernel, and the module manager answers what the spec's
        // transformers ask
        let mut kernel = self.kernel.take();
        let required = required_kernel_macros(&mut self.lifted_kernel_environments);
        let mut answerer = self.module_manager.spec_answerer(
            &self.macro_env,
            &mut self.sources,
            path.clone(),
            self.builtin_modules.clone(),
            &self.search_dirs,
        );
        let result = crate::parser::expand_visitor::expand_spec(
            &mut expanded,
            &self.macro_env,
            GlobalMap::Map(self.symbol_map.map()),
            crate::parser::expand_visitor::KernelExpander::in_environment(
                kernel.as_mut(),
                self.builtin_modules.clone(),
                "top-level",
            )
            .with_required(required),
            true,
            &mut answerer,
        );
        drop(answerer);
        self.kernel = kernel;
        result?;
        let mut specs = Vec::new();
        crate::compiler::modules::flatten_require_specs(expanded, &mut specs);
        Ok(specs)
    }

    fn expand_ast(&mut self, exprs: Vec<ExprKind>, path: Option<PathBuf>) -> Result<Vec<ExprKind>> {
        let mut expanded_statements = self.expand_expressions(exprs, path.clone())?;

        log::debug!(target: "expansion-phase", "Expanding macros -> phase 1");

        self.expand_top_level(&mut expanded_statements, path)?;

        // @Matt 11/15/2024
        // TODO: At this point, we'll want to remove
        // any remaining provide statements.

        // log::debug!(target: "expansion-phase", "Beginning constant folding");

        // Remove remaining provides from the top level.

        // let mut expanded_statements =
        // self.apply_const_evaluation(constants.clone(), expanded_statements, false)?;

        // expanded_statements.pretty_print();

        // Internal defines become lets before renaming, as in
        // `lower_expressions_impl`. Renaming the `define` forms first leaves a
        // reference to a later sibling define (mutual recursion) unrenamed, so
        // it reads as a free identifier.
        let expanded_statements = flatten_begins_and_expand_defines(expanded_statements)?;

        let mut expanded_statements = filter_provides(expanded_statements);

        // A clause body's `(let () ...)` that defines nothing is its body, before the passes
        // that rename and lift see its scope
        if crate::config::config().flatten_empty_lets {
            self.flatten_empty_lets_site(&mut expanded_statements)?;
        }

        self.shadowed_variable_renamer
            .rename_shadowed_variables(&mut expanded_statements, true);

        let mut analysis = core::mem::take(&mut self.analysis);
        analysis.fresh_from_exprs(&expanded_statements);
        analysis.populate_captures(&expanded_statements);

        let procedural_macro_modules = self.procedural_macro_modules();

        let mut semantic = SemanticAnalysis::from_analysis(&mut expanded_statements, analysis);

        // This is definitely broken still
        semantic
            .elide_single_argument_lambda_applications()
            .replace_non_shadowed_globals_with_builtins(
                &mut self.macro_env,
                &mut self.module_manager,
                &mut self.mangled_identifiers,
                &mut self.redefined_builtins,
                self.symbol_map.map(),
            )
            // TODO: To get this to work, we have to check the macros to make sure those
            // are safe to eliminate. In interactive mode, we'll
            // be unable to optimize those away
            .remove_unused_globals_with_prefix(
                MANGLER_PREFIX,
                &self.macro_env,
                &self.module_manager,
                &procedural_macro_modules,
            );
        // Don't do lambda lifting here
        // .lift_pure_local_functions()
        // .lift_all_local_functions();

        // debug!("About to expand defines");

        log::debug!(target: "expansion-phase", "Flattening begins, converting internal defines to let expressions");

        let mut analysis = semantic.into_analysis();

        // After define expansion, we'll want this
        // RenameShadowedVariables::rename_shadowed_vars(&mut expanded_statements);

        self.shadowed_variable_renamer
            .rename_shadowed_variables(&mut expanded_statements, false);

        analysis.fresh_from_exprs(&expanded_statements);
        analysis.populate_captures(&expanded_statements);

        let mut semantic = SemanticAnalysis::from_analysis(&mut expanded_statements, analysis);

        semantic.check_if_values_are_redefined()?;
        semantic.check_keyword_arguments_accepted()?;

        semantic.refresh_variables();
        semantic.flatten_anonymous_functions();
        semantic.refresh_variables();

        // Replace mutation with boxes

        semantic.populate_captures_twice();

        semantic.replace_mutable_captured_variables_with_boxes();

        log::debug!(target: "expansion-phase", "Expanding multiple arity functions");

        let mut analysis = semantic.into_analysis();

        // Rename them again
        // RenameShadowedVariables::rename_shadowed_vars(&mut expanded_statements);

        self.shadowed_variable_renamer
            .rename_shadowed_variables(&mut expanded_statements, false);

        // let mut expanded_statements =
        // log::info!(target: "expansion-phase", "Aggressive constant evaluation with memoization");

        // Begin lowering anonymous function calls to lets

        analysis.fresh_from_exprs(&expanded_statements);
        analysis.populate_captures(&expanded_statements);
        let mut semantic = SemanticAnalysis::from_analysis(&mut expanded_statements, analysis);

        semantic.replace_anonymous_function_calls_with_plain_lets();

        self.analysis = semantic.into_analysis();

        Ok(expanded_statements)
    }

    pub(crate) fn lower_expressions_impl(
        &mut self,
        exprs: Vec<ExprKind>,
        path: Option<PathBuf>,
    ) -> Result<Vec<ExprKind>> {
        #[cfg(feature = "profiling")]
        let now = Instant::now();

        // What an earlier compile that failed, or didn't make code, left
        let disk = self.module_manager.disk_cache();
        disk.read.clear();
        disk.compiled.clear();
        self.group_lengths.clear();
        self.module_keeps.clear();

        let mut expanded_statements = self.expand_expressions(exprs, path.clone())?;

        // println!("---- Post expansion ----");
        // expanded_statements.pretty_print();
        // println!("{:#?}", expanded_statements);

        #[cfg(feature = "profiling")]
        log::debug!(target: "pipeline_time", "Phase 1 module expansion time: {:?}", now.elapsed());

        #[cfg(feature = "profiling")]
        let now = Instant::now();

        log::debug!(target: "expansion-phase", "Expanding macros -> phase 1");

        self.expand_top_level(&mut expanded_statements, path)?;

        // TODO: Check that defines are in legal positions, post expansion.

        #[cfg(feature = "profiling")]
        log::debug!(target: "pipeline_time", "Top level macro expansion time: {:?}", now.elapsed());

        self.found_violations.clear();
        if !crate::config::config().separate_modules {
            let lowered = self.lower_expanded(expanded_statements)?;
            self.report_contract_violations()?;
            return Ok(lowered);
        }

        // Each module compiled here, and then the rest, each on its own. Later
        // ones fold the constants earlier ones define, as they would together.
        let groups = module_groups(expanded_statements);
        self.module_keeps.clear();
        self.module_constants.clear();
        let mut lowered = Vec::new();
        let mut non_mutable = Vec::new();
        // The snapshots kept for later compiles, as a compile of everything
        // together leaves them
        let mut kept: Vec<(PathBuf, Option<ExprKind>)> = Vec::new();
        let mut result = Ok(());
        let mut lengths = Vec::new();
        for group in groups {
            let path = module_blocks(&group).first().map(|(path, _)| path.clone());
            // Read from the cache: what lowering it would have left for the rest
            if let Some(cached) = path
                .as_ref()
                .and_then(|p| self.module_manager.disk_cache().read.remove(p))
            {
                let path = path.unwrap();
                self.module_constants.extend(cached.learned.iter().cloned());
                // What lowering it would have found out about its names for builtins
                self.mangled_identifiers
                    .extend(cached.builtins.iter().copied());

                if let Some(m) = self.module_manager.modules_mut().get_mut(&path) {
                    let before = m.replace_compiled_ast(cached.snapshot.clone());
                    if !kept.iter().any(|(p, _)| *p == path) {
                        kept.push((path, before));
                    }
                }
                non_mutable.extend(cached.non_mutable.iter().copied());
                lengths.push(LoweredGroup::Cached(Box::new(cached)));
                continue;
            }
            let keeping = path
                .as_ref()
                .filter(|p| self.module_manager.disk_cache().compiled.contains_key(*p))
                .cloned();
            let prefix = path
                .clone()
                .map(crate::compiler::modules::path_to_prefix_name);
            let lowered_group =
                crate::compiler::passes::analysis::with_generated_name_suffix(prefix, || {
                    self.lower_expanded(group)
                });
            match lowered_group {
                Ok(group) => {
                    lengths.push(LoweredGroup::Code(group.len(), path.clone()));
                    lowered.extend(group)
                }
                Err(e) => {
                    result = Err(e);
                    break;
                }
            }
            // What it defined is known to the later ones only
            let learned = core::mem::take(&mut self.learned_constants);
            if let Some(p) = &keeping {
                let keep = self.module_keeps.entry(p.clone()).or_default();
                keep.learned = learned.clone();
                keep.non_mutable = self.symbol_map.non_mutable.clone();
                keep.snapshot = self
                    .pending_snapshots
                    .iter()
                    .find(|(sp, _)| sp == p)
                    .map(|(_, b)| b.clone());
            }
            self.module_constants.extend(learned);
            // Its own inlining used the snapshot from before, as together it would.
            // The rest of this compile sees it as the program would have it.
            for (path, block) in core::mem::take(&mut self.pending_snapshots) {
                if let Some(m) = self.module_manager.modules_mut().get_mut(&path) {
                    let before = m.replace_compiled_ast(Some(block));
                    if !kept.iter().any(|(p, _)| *p == path) {
                        kept.push((path, before));
                    }
                }
            }
            // Each lowering replaces what it found was never assigned. A module's
            // globals can't be assigned from outside it, so the sets add up.
            non_mutable.extend(core::mem::take(&mut self.symbol_map.non_mutable));
        }
        for (path, before) in kept {
            if let Some(m) = self.module_manager.modules_mut().get_mut(&path) {
                m.replace_compiled_ast(before);
            }
        }
        self.pending_snapshots.clear();
        self.learned_constants.clear();
        result?;
        self.report_contract_violations()?;
        self.symbol_map.set_non_mutable(non_mutable);
        self.module_constants.clear();
        // Code generation reads the analysis of what it compiles: each lowering
        // left only its own group's
        self.analysis.fresh_from_exprs(&lowered);
        self.group_lengths = lengths;
        Ok(lowered)
    }

    // Keeps on disk the modules this compile made code for
    fn keep_modules(&mut self) {
        let keeps = core::mem::take(&mut self.module_keeps);
        for (path, keep) in keeps {
            let Some(compiled) = self.module_manager.disk_cache().compiled.remove(&path) else {
                continue;
            };
            let object = match keep.object {
                Some(Ok(object)) => object,
                Some(Err(constant)) => {
                    if crate::config::config().module_cache_debug {
                        eprintln!(
                            "module cache: not keeping {}: a constant isn't plain data: {constant}",
                            path.display()
                        );
                    }
                    continue;
                }
                None => continue,
            };
            let Some(module) = self.module_manager.modules().get(&path) else {
                continue;
            };
            let prefix = module.prefix();
            let builtins = self
                .mangled_identifiers
                .iter()
                .filter(|(name, _)| name.resolve().starts_with(prefix.as_str()))
                .map(|(name, reserved)| (*name, *reserved))
                .collect();
            crate::compiler::module_cache::keep(
                crate::compiler::module_cache::Keep {
                    path: &path,
                    compiled: &compiled,
                    module,
                    snapshot: keep.snapshot.as_ref(),
                    builtins,
                    learned: &keep.learned,
                    non_mutable: &keep.non_mutable,
                    object,
                },
                &self.sources,
            );
        }
    }

    // Reports the calls known to break a contract as `check_contracts` says
    fn report_contract_violations(&mut self) -> Result<()> {
        let violations = core::mem::take(&mut self.found_violations);
        if self.check_contracts == ContractChecking::Off {
            return Ok(());
        }
        if self.check_contracts == ContractChecking::Error {
            if let Some((first, rest)) = violations.split_first() {
                let others = match rest.len() {
                    0 => String::new(),
                    1 => " (and 1 other call breaks a contract)".to_string(),
                    n => format!(" (and {n} other calls break a contract)"),
                };
                let message = format!("{}{others}", first.message);
                stop!(ContractViolation => message; first.span)
            }
        }
        let printed = if self.check_contracts == ContractChecking::Warn {
            violations.as_slice()
        } else {
            &[]
        };
        for violation in printed {
            let source = violation.span.source_id().and_then(|id| {
                let sources = &self.sources.sources;
                Some((sources.get_path(&id), sources.get(id)?))
            });
            if let Some((path, source)) = source {
                let path = path.unwrap_or_default();
                crate::rerrs::report_warning(
                    "ContractViolation",
                    &path.to_string_lossy(),
                    source,
                    violation.message.clone(),
                    violation.span,
                );
            }
        }
        self.contract_warnings.extend(violations);
        // A host that never takes them keeps the latest
        let stored = self.contract_warnings.len();
        if stored > MOST_CONTRACT_WARNINGS_KEPT {
            self.contract_warnings
                .drain(..stored - MOST_CONTRACT_WARNINGS_KEPT);
        }
        Ok(())
    }

    // What other modules inline from: each module block's code as it is now
    fn record_compiled_modules(&mut self, statements: &[ExprKind]) {
        for (path, block) in module_blocks(statements) {
            if let Some(m) = self.module_manager.modules_mut().get_mut(&path) {
                m.replace_compiled_ast(Some(block));
            }
        }
    }

    // The passes after expansion, over `expanded_statements`
    fn lower_expanded(&mut self, expanded_statements: Vec<ExprKind>) -> Result<Vec<ExprKind>> {
        log::debug!(target: "expansion-phase", "Beginning constant folding");

        // For a debugger: no inlining, lifting of closures, copy propagation or
        // other rewrites that hide variables, values or frames. What lowering
        // needs still runs, constant evaluation included: some macro output
        // only compiles once it has folded (keyword arguments, a `require` in
        // a branch that folds away).
        let debug = crate::compiler::session::debug_compile();

        let expanded_statements =
            self.apply_const_evaluation(constant_primitives(), expanded_statements, false)?;

        let expanded_statements =
            self.steel_pass_point("after-constant-folding", expanded_statements)?;

        // TODO: Because this runs here, we're losing the ability to lift pure local functions.
        let expanded_statements = flatten_begins_and_expand_defines(expanded_statements)?;

        // TODO: Move this to its own function
        let mut expanded_statements = filter_provides(expanded_statements);

        #[cfg(feature = "profiling")]
        let now = Instant::now();

        // A clause body's `(let () ...)` that defines nothing is its body, before the passes
        // that rename and lift see its scope
        if crate::config::config().flatten_empty_lets {
            self.flatten_empty_lets_site(&mut expanded_statements)?;
        }

        // TODO: Probably lift this above the const evaluation anyway
        self.shadowed_variable_renamer
            .rename_shadowed_variables(&mut expanded_statements, true);

        let mut analysis = core::mem::take(&mut self.analysis);

        // Pre populate the analysis here
        analysis.fresh_from_exprs(&expanded_statements);

        // let mut analysis = Analysis::from_exprs(&expanded_statements);
        analysis.populate_captures(&expanded_statements);

        let procedural_macro_modules = self.procedural_macro_modules();

        let mut semantic = SemanticAnalysis::from_analysis(&mut expanded_statements, analysis);

        // This is definitely broken still
        if !debug {
            semantic.elide_single_argument_lambda_applications();
        }
        semantic
            .replace_non_shadowed_globals_with_builtins(
                &mut self.macro_env,
                &mut self.module_manager,
                &mut self.mangled_identifiers,
                &mut self.redefined_builtins,
                self.symbol_map.map(),
            )
            // TODO: To get this to work, we have to check the macros to make sure those
            // are safe to eliminate. In interactive mode, we'll
            // be unable to optimize those away
            .remove_unused_globals_with_prefix(
                MANGLER_PREFIX,
                &self.macro_env,
                &self.module_manager,
                &procedural_macro_modules,
            );
        semantic.lift_pure_local_functions();
        // Moves each function that captures nothing to the top level, under
        // a name of the compiler's
        if !debug {
            semantic.lift_all_local_functions();
        }

        log::debug!(target: "expansion-phase", "Flattening begins, converting internal defines to let expressions");

        let mut analysis = semantic.into_analysis();

        expanded_statements =
            self.steel_pass_point("after-analysis-passes", expanded_statements)?;

        if crate::compiler::passes::flat_vector::enabled() {
            crate::compiler::passes::flat_vector::run(&mut expanded_statements, &analysis);
        }

        let mut expanded_statements = flatten_begins_and_expand_defines(expanded_statements)?;

        // And those whose defines are lowered now
        if crate::config::config().flatten_empty_lets {
            self.flatten_empty_lets_site(&mut expanded_statements)?;
        }

        self.shadowed_variable_renamer
            .rename_shadowed_variables(&mut expanded_statements, false);

        // After define expansion, we'll want this
        // RenameShadowedVariables::rename_shadowed_vars(&mut expanded_statements);

        analysis.fresh_from_exprs(&expanded_statements);
        analysis.populate_captures(&expanded_statements);

        // expanded_statements.pretty_print();

        let mut semantic = SemanticAnalysis::from_analysis(&mut expanded_statements, analysis);

        // Check if the values are redefined!
        semantic.check_if_values_are_redefined()?;
        semantic.check_keyword_arguments_accepted()?;

        // semantic.refresh_variables();
        semantic.flatten_anonymous_functions();
        semantic.refresh_variables();

        // Replace mutation with boxes
        semantic.populate_captures_twice();

        semantic.replace_mutable_captured_variables_with_boxes();

        // A module that exports defmacros can have its private globals named by
        // their expansions in other modules, so its globals are left alone.
        if crate::config::config().box_module_globals {
            let kernel = self.kernel.as_ref();
            semantic.box_mutated_module_globals(self.module_manager.modules().values().filter(
                |module| {
                    kernel.is_none_or(|kernel| {
                        module
                            .name()
                            .to_str()
                            .is_none_or(|name| !kernel.has_procedural_macros(name))
                    })
                },
            ));
        }

        log::debug!(target: "expansion-phase", "Expanding multiple arity functions");

        let mut analysis = semantic.into_analysis();

        // Rename them again
        // RenameShadowedVariables::rename_shadowed_vars(&mut expanded_statements);
        self.shadowed_variable_renamer
            .rename_shadowed_variables(&mut expanded_statements, false);

        self.record_compiled_modules(&expanded_statements);

        // TODO - make sure I want to keep this
        // let mut expanded_statements =

        // log::info!(target: "expansion-phase", "Aggressive constant evaluation with memoization");

        // Begin lowering anonymous function calls to lets
        analysis.fresh_from_exprs(&expanded_statements);
        analysis.populate_captures(&expanded_statements);
        let mut semantic = SemanticAnalysis::from_analysis(&mut expanded_statements, analysis);

        // What the passes that look at contracts are told, from here to
        // code generation
        let proven_calls = if debug {
            ProvenCalls::Checked
        } else {
            self.proven_calls
        };
        let contract_facts = self.contract_facts.when(proven_calls);
        let mut told = super::passes::pass_queries::ContractChecks::new(
            self.builtin_modules.clone(),
            super::passes::contracts::library_prefix(self.modules()),
            &self.sources,
            self.module_manager.modules(),
        )
        .handling_proven_calls(proven_calls, contract_facts)
        .with_program_imports(self.contracted_imports.clone());
        if !debug && crate::config::config().decide_contract_checks {
            told = told.deciding_checks();
        }
        if self.check_contracts != ContractChecking::Off {
            told = told.reporting_violations();
        }
        let contract_checks = super::passes::pass_queries::enter_contract_checks(told);
        // A function under a contract gets one that makes the contract's
        // checks as plain tests. The inliner reads a module's functions from
        // its recorded code, where a `define/contract` function is still the
        // one without checks.
        let written = core::mem::take(semantic.exprs);
        *semantic.exprs = self
            .steel_passes
            .run(self.kernel.as_mut(), "write-contracts", written)?;
        if super::passes::pass_queries::contracts_rewritten() {
            semantic.refresh_variables();
            self.record_compiled_modules(semantic.exprs);
        }

        // Inline across module boundaries
        if crate::config::config().module_inline && !debug {
            semantic.inline_idents_across_module_boundaries(self.modules())?;
            semantic.refresh_variables();
        }

        if !debug {
            semantic.resolve_function_aliases(self.modules());
            semantic.refresh_variables_if_changed();
        }

        // Calls of contracted functions are by the functions' own names now.
        // Each is checked where it is, before inlining moves anything.
        let checked = core::mem::take(semantic.exprs);
        *semantic.exprs =
            self.steel_passes
                .run(self.kernel.as_mut(), "check-contract-calls", checked)?;
        if super::passes::pass_queries::contracts_rewritten() {
            semantic.refresh_variables();
            self.record_compiled_modules(semantic.exprs);
        }

        if !debug {

            // Do this, and then inline everything. Do it again
            // TODO: Configure the amount that we inline?
            semantic.inline_function_calls(None, self.modules())?;
        }
        // A module compiled on its own is seen by later ones as it is here, where a
        // compile of everything together would have its code in the program: its
        // definitions with what they call inlined into them
        if crate::config::config().separate_modules {
            self.pending_snapshots = module_blocks(semantic.exprs);
        }
        semantic.refresh_variables_if_changed();

        let mut analysis = semantic.into_analysis();
        self.shadowed_variable_renamer
            .rename_shadowed_variables(&mut expanded_statements, false);

        analysis.fresh_from_exprs(&expanded_statements);
        analysis.populate_captures(&expanded_statements);
        // Do this again
        let mut semantic =
            match self.steel_site("anonymous-lets", &mut expanded_statements, |exprs| {
                crate::compiler::passes::analysis::anonymous_calls_to_lets(exprs)
            })? {
                None => {
                    let mut semantic =
                        SemanticAnalysis::from_analysis(&mut expanded_statements, analysis);
                    semantic.replace_anonymous_function_calls_with_plain_lets();
                    semantic.refresh_variables_if_changed();
                    semantic
                }
                // The analysis was of the program before the pass
                Some(_) => {
                    analysis.fresh_from_exprs(&expanded_statements);
                    analysis.populate_captures(&expanded_statements);
                    let mut semantic =
                        SemanticAnalysis::from_analysis(&mut expanded_statements, analysis);
                    semantic.refresh_variables();
                    semantic
                }
            };

        if !debug {
            semantic.substitute_known_function_bindings(self.modules());
        }
        // Substituting a lambda into its call sites leaves an applied lambda.
        // Lower it to a let, otherwise code gen builds a closure at each site.
        semantic.replace_anonymous_function_calls_with_plain_lets();
        semantic.refresh_variables_if_changed();

        // `STEEL_DEBUG_AST_PRE_LIFT` prints the program as inlining left it, before
        // closure lifting rewrites local functions into globals.
        if crate::config::config().debug_ast_pre_lift {
            steel_parser::ast::AstTools::pretty_print(&semantic.exprs);
        }

        #[cfg(feature = "profiling")]
        log::info!(target: "pipeline_time", "CAT time: {:?}", now.elapsed());

        for _ in 0..3 {
            if crate::config::config().closure_lifting && !debug {
                semantic.lift_closures();
                self.shadowed_variable_renamer
                    .rename_shadowed_variables(&mut semantic.exprs, false);
                semantic.refresh_variables_if_changed();
            }
        }

        // After lifting, so lifted functions take part in the ordering too.
        semantic.sort_top_level_defines();
        semantic.refresh_variables_if_changed();

        // TODO: Configure inlining function size

        // Loop unrolling. That is probably what we need?
        // Inlining?
        if crate::config::config().inline && !debug {
            semantic.inline_function_calls(Some(75), self.modules())?;
            self.shadowed_variable_renamer
                .rename_shadowed_variables(&mut semantic.exprs, false);
            semantic.refresh_variables();
            let mut analysis = semantic.into_analysis();
            analysis.fresh_from_exprs(&expanded_statements);
            analysis.populate_captures(&expanded_statements);
            // Do this again
            semantic = SemanticAnalysis::from_analysis(&mut expanded_statements, analysis);
            semantic.replace_anonymous_function_calls_with_plain_lets();
        }

        // `STEEL_INLINE_RECURSIVE=<depth>` sets how many levels to unroll. An empty
        // or unparseable value uses depth 2.
        if let Some(recursive) = crate::config::config()
            .inline_recursive
            .as_ref()
            .filter(|_| !debug)
        {
            let depth = match recursive.trim() {
                "" => 2,
                other => other.parse().unwrap_or(2),
            };

            semantic.recursively_inline_function_calls(depth, self.modules())?;
            semantic.refresh_variables();
            let mut analysis = semantic.into_analysis();
            self.shadowed_variable_renamer
                .rename_shadowed_variables(&mut expanded_statements, false);
            analysis.fresh_from_exprs(&expanded_statements);
            analysis.populate_captures(&expanded_statements);
            // Do this again
            semantic = SemanticAnalysis::from_analysis(&mut expanded_statements, analysis);
            semantic.replace_anonymous_function_calls_with_plain_lets();
        }

        let mut analysis = semantic.into_analysis();

        // The checks of contracts are inlined into their callers by now. A
        // pass written in Steel decides the ones the types of the arguments
        // settle, and the constant folding below takes them away. Another
        // one, before code generation, reports the calls left that always
        // break a contract.
        let trusted = !debug
            && crate::config::config().decide_contract_checks
            && contract_facts == ContractFacts::DecideChecks;
        if trusted {
            super::passes::pass_queries::know_declared_contract_types();
        }

        let expanded_statements = self.steel_pass_point("after-inlining", expanded_statements)?;

        // We don't want to leave this allocate memory just hanging around, but leave enough for
        // interactive usages
        // self.analysis.shrink_capacity();

        // Run const analysis one more time:

        let mut expanded_statements =
            self.apply_const_evaluation(constant_primitives(), expanded_statements, false)?;

        if !debug {
            SingleExprOptimizer::run(&mut expanded_statements);
        }

        analysis.fresh_from_exprs(&expanded_statements);

        // This might have to run later?
        let lowered = self.steel_site("lower-rest", &mut expanded_statements, |exprs| {
            let analysis = crate::compiler::passes::analysis::Analysis::from_exprs(exprs);
            crate::compiler::passes::analysis::lower_rest_arguments_with(exprs, &analysis)
        })?;
        match lowered {
            None => {
                semantic = SemanticAnalysis::from_analysis(&mut expanded_statements, analysis);
                semantic.lower_rest_arguments();
            }
            Some(changed) => {
                if changed {
                    analysis.fresh_from_exprs(&expanded_statements);
                }
                semantic = SemanticAnalysis::from_analysis(&mut expanded_statements, analysis);
            }
        }

        if let Some(inline_more) = crate::config::config()
            .inline_more
            .as_ref()
            .filter(|_| !debug)
        {
            // A comma separated list of size thresholds, one round per size.
            // "1" is a single round at 25. Larger sizes mostly add compile time.
            let sizes: Vec<usize> = if inline_more == "1" {
                vec![25]
            } else {
                inline_more
                    .split(',')
                    .filter_map(|x| x.trim().parse().ok())
                    .collect()
            };

            for fn_size in sizes {
                semantic.inline_function_calls(Some(fn_size), self.modules())?;
                semantic.refresh_variables();
                let mut analysis = semantic.into_analysis();
                self.shadowed_variable_renamer
                    .rename_shadowed_variables(&mut expanded_statements, false);
                analysis.fresh_from_exprs(&expanded_statements);
                analysis.populate_captures(&expanded_statements);
                // Do this again
                semantic = SemanticAnalysis::from_analysis(&mut expanded_statements, analysis);
                semantic.replace_anonymous_function_calls_with_plain_lets();

                let analysis = semantic.into_analysis();

                expanded_statements =
                    self.apply_const_evaluation(constant_primitives(), expanded_statements, false)?;

                SingleExprOptimizer::run(&mut expanded_statements);
                // analysis.fresh_from_exprs(&expanded_statements);
                semantic = SemanticAnalysis::from_analysis(&mut expanded_statements, analysis);
            }
        }

        // Copy propagation (`RemoveLetsBoundToOtherLocalVars`) can leave
        // `(let () body)` behind, which still emits a BEGINSCOPE/LETENDSCOPE
        // pair, so flatten those.
        if crate::config::config().flatten_empty_lets {
            semantic.flatten_empty_lets();
        }

        // `or` expands to `(let ([z x]) (if z z y))`. The binding can be dropped
        // when `x` is free to evaluate again or is boolean valued. This runs after
        // inlining so it also catches the `or`s that inlining exposes.
        //
        // `(loop (cdr l) ... (car l) ...)` reads `l` after the `cdr`, so the
        // `cdr` cannot advance the list in place and has to build a new one.
        // Binding the `car` first makes the `cdr` the last use.
        //
        // Both have Steel versions; next to each other, they share one trip to
        // syntax when both run in Steel.
        {
            use crate::compiler::passes::analysis::{
                BranchOnTestParts, HoistCarBeforeCdr, SimplifyOrBindings,
            };
            let config = crate::config::config();
            let or_bindings = |exprs: &mut Vec<ExprKind>| SimplifyOrBindings::simplify(exprs) > 0;
            let hoist_car = |exprs: &mut Vec<ExprKind>| {
                let hoisted = HoistCarBeforeCdr::hoist(exprs);
                if config.hoist_car_debug && hoisted > 0 {
                    eprintln!("[hoist-car] rewrote {hoisted} sites");
                }
                hoisted > 0
            };
            let test_parts =
                |exprs: &mut Vec<ExprKind>| BranchOnTestParts::rewrite_tests(exprs) > 0;
            let mut sites: Vec<(&str, &dyn Fn(&mut Vec<ExprKind>) -> bool)> = Vec::new();
            // Before the `or` bindings go, since a test doesn't need the
            // binding whatever its value is
            if config.branch_on_test_parts && !debug {
                sites.push(("test-parts", &test_parts));
            }
            if config.simplify_or && !debug {
                sites.push(("or-bindings", &or_bindings));
            }
            if config.hoist_car && !debug {
                sites.push(("hoist-car", &hoist_car));
            }
            let kernel = self.kernel.is_some();
            self.steel_passes
                .run_sites(kernel, semantic.exprs, &sites)?;
            if config.tail_groups_debug {
                crate::compiler::passes::tail_groups::print_groups(semantic.exprs);
            }
            if config.merge_tail_groups && !debug {
                crate::compiler::passes::tail_groups::merge_tail_groups(semantic.exprs);
            }
        }

        // Inlining and closure lifting can make a variable captured and mutated
        // that wasn't before, and code_gen emits ALLOC for those. Box again.
        {
            let mut analysis = semantic.into_analysis();
            analysis.fresh_from_exprs(&expanded_statements);
            analysis.populate_captures(&expanded_statements);

            let mut reboxed = SemanticAnalysis::from_analysis(&mut expanded_statements, analysis);
            reboxed.populate_captures_twice();
            reboxed.replace_mutable_captured_variables_with_boxes();
            reboxed.set_box_value_first();

            let mut analysis = reboxed.into_analysis();

            // Boxing introduces an inner binding with the same name
            self.shadowed_variable_renamer
                .rename_shadowed_variables(&mut expanded_statements, false);

            analysis.fresh_from_exprs(&expanded_statements);
            analysis.populate_captures(&expanded_statements);
            semantic = SemanticAnalysis::from_analysis(&mut expanded_statements, analysis);
        }

        // Process the fixed values in the compiler

        #[cfg(feature = "jit2")]
        {
            let non_mutable_globals = semantic.non_mutated_globals();
            self.symbol_map.set_non_mutable(non_mutable_globals);
        }

        self.analysis = semantic.into_analysis();
        self.analysis.shrink_capacity();

        let expanded_statements =
            self.steel_pass_point("before-code-generation", expanded_statements)?;

        // Inlining and constant folding decide checks the pass that checks
        // calls could not, and find again the ones it reported, which said
        // more: the same message, with what was wrong after it
        let mut contract_violations: Vec<super::passes::contracts::ProvenViolation> = Vec::new();
        let found = contract_checks.finish();
        if let Some(imports) = found.imports {
            self.contracted_imports = imports;
        }
        for violation in found.violations {
            let same_call = contract_violations.iter_mut().find(|x| {
                x.span == violation.span
                    && (x.message.starts_with(violation.message.as_str())
                        || violation.message.starts_with(x.message.as_str()))
            });
            match same_call {
                Some(kept) if kept.message.len() < violation.message.len() => *kept = violation,
                Some(_) => {}
                None => contract_violations.push(violation),
            }
        }
        // Reported once everything is lowered, so that an error counts the
        // violations of every module
        self.found_violations.extend(contract_violations);

        if crate::config::config().debug_ast {
            steel_parser::ast::AstTools::pretty_print(&expanded_statements);
        }

        Ok(expanded_statements)

        // Done lowering anonymous function calls to let
        // TODO: Re-enable this, but not in the repl. This repl causes... issues with the implementation
        // self.apply_const_evaluation(constant_primitives(), expanded_statements, true)
    }

    // Just write the fully expanded AST out. Then, read it in ~special~.
    // This will have to do a lot of noise in order to get things to work properly,
    // but its probably still faster than starting from scratch each time?
    //
    // Unknown.
    pub fn expand_to_file(&mut self, exprs: Vec<ExprKind>, path: Option<PathBuf>) -> Result<()> {
        let expanded_statements = self.lower_expressions_impl(exprs, path)?;
        let mut file = std::fs::File::create("fully-expanded.bin").unwrap();
        let buffer = crate::values::serde::bincode_to_vec(&expanded_statements).unwrap();
        std::io::Write::write_all(&mut file, &buffer).unwrap();
        Ok(())
    }

    pub fn load_from_file(&mut self, path: &str) -> Result<RawProgramWithSymbols> {
        let contents = std::fs::read(path).unwrap();
        let expanded_statements = bincode::deserialize(&contents).unwrap();

        let instructions = self.generate_instructions_for_executable(expanded_statements, false)?;

        let mut raw_program = RawProgramWithSymbols::new(
            instructions,
            self.constant_map.clone(),
            "0.1.0".to_string(),
        );

        // Make sure to apply the peephole optimizations
        raw_program.apply_optimizations();

        // Lets see everything that gets run!
        // raw_program.debug_print_log();

        Ok(raw_program)
    }

    fn compile_raw_program_impl(
        &mut self,
        exprs: Vec<ExprKind>,
        path: Option<PathBuf>,
    ) -> Result<RawProgramWithSymbols> {
        log::debug!(target: "expansion-phase", "Expanding macros -> phase 0");

        let instructions = crate::compiler::module_cache::generating_code(|| {
            let expanded_statements = self.lower_expressions_impl(exprs, path)?;

            log::debug!(target: "expansion-phase", "Generating instructions");

            self.generate_instructions_for_executable(expanded_statements, true)
        })?;

        let mut raw_program = RawProgramWithSymbols::new(
            instructions,
            self.constant_map.clone(),
            "0.1.0".to_string(),
        );

        // TODO: This isn't great, but its a good way for us to keep track of extra
        // information getting moved across the bytecode. We also could encode this
        // on the bytecode instructions themselves before they're converted into
        // dense instructions.
        raw_program.non_mutable_symbols = std::mem::take(&mut self.symbol_map.non_mutable);

        // Make sure to apply the peephole optimizations
        raw_program.apply_optimizations();

        // Lets see everything that gets run!
        // raw_program.debug_print_log();

        Ok(raw_program)
    }

    // TODO
    // figure out how the symbols will work so that a raw program with symbols
    // can be later pulled in and symbols can be interned correctly
    pub(crate) fn compile_raw_program(
        &mut self,
        exprs: Vec<ExprKind>,
        path: Option<PathBuf>,
    ) -> Result<RawProgramWithSymbols> {
        let _scope = crate::parser::expand_visitor::CompileScope::enter();
        let _memory_tag = crate::memory_profile::tag(
            &path
                .as_ref()
                .map_or_else(|| "<program>".into(), |p| p.to_string_lossy()),
            crate::memory_profile::COMPILE,
        );

        // Roll back any dependencies that got compiled, assuming they did.
        let snapshot_modules = self.module_manager.compiled_modules.clone();

        let debug = crate::compiler::session::DEBUG_COMPILE
            .replace(self.debug || crate::config::config().debugging);
        let res = super::passes::with_compile_stack(|| self.compile_raw_program_impl(exprs, path));
        // What it analysed is read only by this compile. Kept, it holds as
        // much as the largest program compiled yet (MBs for a big one), and
        // the next compile clears it first anyway, so only a little room is
        // kept for reuse.
        self.analysis.clear();
        self.analysis.shrink_capacity();
        crate::compiler::session::DEBUG_COMPILE.set(debug);
        let tables = crate::compiler::session::DEBUG_TABLES.with(|t| core::mem::take(&mut *t.borrow_mut()));
        self.debug_info.extend(
            tables
                .into_iter()
                .map(|(id, table)| (id, alloc::sync::Arc::new(table))),
        );

        if res.is_err() {
            self.module_manager.compiled_modules = snapshot_modules;
            // Also rollback the metadata to match?
        }

        res
    }

    // Where a compiler pass written in Steel could run (STEEL_PASSES_IN_STEEL_PLAN.md).
    // A pass with a Steel version, where its Rust version runs (`rust`). `None`
    // when the Rust version is to run as it always has.
    fn steel_site(
        &mut self,
        site: &str,
        exprs: &mut Vec<ExprKind>,
        rust: impl FnOnce(&mut Vec<ExprKind>) -> bool,
    ) -> Result<Option<bool>> {
        let kernel = self.kernel.is_some();
        self.steel_passes.run_site(kernel, site, exprs, rust)
    }

    // A flatten of the definition free empty lets, by the `empty-lets` pass's mode
    fn flatten_empty_lets_site(&mut self, exprs: &mut Vec<ExprKind>) -> Result<()> {
        use crate::compiler::passes::analysis::flatten_definition_free_empty_lets;
        if self
            .steel_site("empty-lets", exprs, flatten_definition_free_empty_lets)?
            .is_none()
        {
            flatten_definition_free_empty_lets(exprs);
        }
        Ok(())
    }

    // For now only the round trip through Steel syntax, under STEEL_PASS_ROUNDTRIP: the
    // program has to come back exactly as it went, and the rest of compilation uses the copy.
    fn steel_pass_point(&mut self, point: &str, exprs: Vec<ExprKind>) -> Result<Vec<ExprKind>> {
        let exprs = self.steel_passes.run(self.kernel.as_mut(), point, exprs)?;

        let config = crate::config::config();
        if !config.pass_roundtrip {
            return Ok(exprs);
        }

        let start = crate::time::Instant::now();
        let mut bridge = crate::compiler::passes::syntax_bridge::SyntaxBridge::new();
        let syntax = bridge.encode_program(&exprs)?;
        let to_syntax = start.elapsed();
        let back = bridge.decode_program(&syntax)?;
        let total = start.elapsed();

        if config.pass_roundtrip_times {
            eprintln!(
                "pass round trip {point}: {} top level forms, to syntax {:?}, back {:?}",
                exprs.len(),
                to_syntax,
                total - to_syntax
            );
        }

        if let Some(difference) =
            crate::compiler::passes::syntax_bridge::first_difference(&exprs, &back)
        {
            stop!(Generic => "the syntax round trip at {} changed the program: {}", point, difference);
        }

        Ok(back)
    }

    fn apply_const_evaluation(
        &mut self,
        constants: ImmutableHashMap<InternedString, SteelVal, FxBuildHasher>,
        mut expanded_statements: Vec<ExprKind>,
        use_kernel: bool,
    ) -> Result<Vec<ExprKind>> {
        #[cfg(feature = "profiling")]
        let opt_time = Instant::now();

        let mut maybe_kernel = None;

        // Constants of the modules this compile has lowered before, on their own
        let base = constants.clone();
        let mut constants = constants;
        for (name, value) in &self.module_constants {
            constants.insert(*name, value.clone());
        }

        let mut manager = ConstantEvaluatorManager::new(
            constants.clone(),
            self.opt_level,
            if use_kernel {
                &mut self.kernel
            } else {
                &mut maybe_kernel
            },
        );

        match self.opt_level {
            // TODO
            // Cut this off at 10 iterations no matter what
            OptLevel::Three => {
                for _ in 0..3 {
                    expanded_statements = manager.run(expanded_statements)?;

                    if !manager.changed {
                        break;
                    }
                }
                if crate::config::config().separate_modules {
                    let learned = manager.learned_constants(&base);
                    self.learned_constants.extend(learned);
                }
            }
            OptLevel::Two => {
                expanded_statements = ConstantEvaluatorManager::new(
                    constants,
                    self.opt_level,
                    if use_kernel {
                        &mut self.kernel
                    } else {
                        &mut maybe_kernel
                    },
                )
                .run(expanded_statements)?;
            }
            _ => {}
        }

        #[cfg(feature = "profiling")]
        if log::log_enabled!(target: "pipeline_time", log::Level::Debug) {
            log::debug!(
                target: "pipeline_time",
                "Const Evaluation Time: {:?}",
                opt_time.elapsed()
            );
        };

        Ok(expanded_statements)
    }
}

fn defined_name(expr: &ExprKind) -> Option<InternedString> {
    match expr {
        ExprKind::Define(define) => define.name.atom_identifier().copied(),
        _ => None,
    }
}

fn required_value(expr: &ExprKind) -> Option<String> {
    let ExprKind::Define(define) = expr else {
        return None;
    };
    let value = define.body.list()?;
    if value.first_ident() != Some(&*steel_parser::ast::PROTO_HASH_GET) {
        return None;
    }
    Some(format!("{} {}", define.name, value))
}

fn filter_provides(expanded_statements: Vec<ExprKind>) -> Vec<ExprKind> {
    expanded_statements
        .into_iter()
        .filter_map(|expr| match expr {
            ExprKind::Begin(mut b) => {
                let exprs = core::mem::take(&mut b.exprs);
                b.exprs = exprs
                    .into_iter()
                    .filter_map(|e| match e {
                        ExprKind::List(l) => {
                            if l.first_ident().copied() == Some(*PROVIDE) {
                                return None;
                            }
                            Some(ExprKind::List(l))
                        }
                        other => Some(other),
                    })
                    .collect();

                Some(ExprKind::Begin(b))
            }
            ExprKind::List(l) => {
                if l.first_ident().copied() == Some(*PROVIDE) {
                    return None;
                }
                Some(ExprKind::List(l))
            }
            other => Some(other),
        })
        .collect()
}

// How many times the macros of a form can take turns expanding it. Each level of a
// syntax-rules macro expanding to a procedural one takes a turn.
const MAX_EXPANSION_ROUNDS: usize = 4096;

// The procedural macros the top level's requires provide, each with the module it's expanded in
fn required_kernel_macros(
    lifted: &mut HashMap<String, KernelDefMacroSpec>,
) -> Vec<RequiredKernelMacros<'_>> {
    lifted
        .iter_mut()
        .map(|(module, lifted_env)| RequiredKernelMacros {
            environment: module,
            provided: &lifted_env.exported,
            mangler: &mut lifted_env.name_mangler,
        })
        .collect()
}

#[cfg(test)]
impl Compiler {
    /// What `save` leaves out that has to match, by hand: caches and per-compile
    /// state aren't here (see `save`)
    pub(crate) fn unsaved_state(&self) -> Vec<(String, String)> {
        let mut out = vec![("search_dirs".to_string(), format!("{:?}", self.search_dirs))];
        out.extend(
            self.symbol_map
                .unsaved_state()
                .into_iter()
                .map(|(k, v)| (format!("symbol_map {k}"), v)),
        );
        out.extend(
            self.module_manager
                .unsaved_state()
                .into_iter()
                .map(|(k, v)| (format!("module_manager {k}"), v)),
        );
        if let Some(kernel) = &self.kernel {
            out.extend(
                kernel
                    .unsaved_state()
                    .into_iter()
                    .map(|(k, v)| (format!("kernel {k}"), v)),
            );
        }
        out
    }
}

// Expanded statements split into what is compiled on its own: each newly
// compiled module's block, and each run of statements between them
fn module_groups(statements: Vec<ExprKind>) -> Vec<Vec<ExprKind>> {
    let context: InternedString = "#%prim.#%push-module-context".into();
    let is_module = |expr: &ExprKind| match expr {
        ExprKind::Begin(b) => b
            .exprs
            .iter()
            .any(|e| e.list().and_then(|l| l.first_ident()).copied() == Some(context)),
        _ => false,
    };
    let mut groups: Vec<Vec<ExprKind>> = Vec::new();
    let mut in_rest = false;
    for statement in statements {
        if is_module(&statement) {
            groups.push(vec![statement]);
            in_rest = false;
        } else {
            if !in_rest {
                groups.push(Vec::new());
                in_rest = true;
            }
            groups.last_mut().unwrap().push(statement);
        }
    }
    groups
}

// Each module block in `statements`, by its module's path
fn module_blocks(statements: &[ExprKind]) -> Vec<(PathBuf, ExprKind)> {
    let module_context: InternedString = "#%prim.#%push-module-context".into();
    let mut blocks = Vec::new();
    for top_expr in statements.iter() {
        if let ExprKind::Begin(b) = top_expr {
            for expr in &b.exprs {
                if expr.list().and_then(|x| x.first_ident()).copied() == Some(module_context) {
                    if let Some(found) = expr
                        .list()
                        .and_then(|x| x.get(1))
                        .and_then(|x| x.to_string_literal())
                    {
                        blocks.push((PathBuf::from(found), top_expr.clone()));
                        break;
                    }
                }
            }
        }
    }
    blocks
}

/// A module's code put together on its own: its instructions, with the payloads
/// that are its own numbers (constants, function ids) marked, and its constants
pub(crate) struct ModuleObject {
    instructions: Vec<Vec<Instruction>>,
    relocations: Vec<Vec<(usize, crate::core::labels::Reloc)>>,
    constants: Vec<SteelVal>,
    functions: usize,
}

impl ModuleObject {
    fn compile(statements: &[ExprKind], analysis: &Analysis) -> Result<Self> {
        let mut constants = ConstantMap::new();
        let mut instructions = Vec::with_capacity(statements.len());
        let mut relocations = Vec::with_capacity(statements.len());
        let mut functions = 0;
        crate::compiler::code_gen::with_local_function_ids(|| -> Result<()> {
            for expr in statements {
                let (code, relocs) = super::code_gen::CodeGenerator::new(&mut constants, analysis)
                    .top_level_compile_relocatable(expr)?;
                instructions.push(code);
                relocations.push(relocs);
            }
            functions = crate::compiler::code_gen::fresh_function_id();
            Ok(())
        })?;
        Ok(ModuleObject {
            instructions,
            relocations,
            constants: (0..constants.len()).map(|i| constants.get(i)).collect(),
            functions,
        })
    }

    // As kept on disk, if its constants can be
    fn saved(&self) -> core::result::Result<crate::compiler::module_cache::SavedObject, String> {
        crate::compiler::module_cache::SavedObject::new(
            self.instructions.clone(),
            self.relocations.clone(),
            &self.constants,
            self.functions,
        )
    }

    fn from_saved(saved: &crate::compiler::module_cache::SavedObject) -> Option<Self> {
        Some(ModuleObject {
            instructions: saved.instructions.clone(),
            relocations: saved.relocations.clone(),
            constants: saved.constants()?,
            functions: saved.functions,
        })
    }

    /// The code with its constants put in `constant_map` and its functions given
    /// ids of this process
    fn link(self, constant_map: &mut ConstantMap) -> Vec<Vec<Instruction>> {
        use crate::core::labels::Reloc;
        let constants: Vec<usize> = self
            .constants
            .into_iter()
            .map(|value| constant_map.add_or_get(value))
            .collect();
        let functions: Vec<usize> = (0..self.functions)
            .map(|_| crate::compiler::code_gen::fresh_function_id())
            .collect();
        let mut instructions = self.instructions;
        for (code, relocs) in instructions.iter_mut().zip(self.relocations) {
            for (index, reloc) in relocs {
                let local = code[index].payload_size.to_usize();
                let here = match reloc {
                    Reloc::Constant => constants[local],
                    Reloc::Function => functions[local],
                };
                code[index].payload_size = crate::core::instructions::u24::from_usize(here);
            }
        }
        instructions
    }
}

#[cfg(test)]
mod separate_module_tests {
    use super::*;

    // Code for a module read from the cache that doesn't line up with what's
    // being compiled is an error, not a program without that module
    #[test]
    fn cached_modules_that_dont_line_up_are_an_error() {
        let engine = crate::steel_vm::engine::Engine::new();
        let mut compiler = engine.virtual_machine.compiler.write();
        compiler.group_lengths = vec![LoweredGroup::Cached(Box::new(
            crate::compiler::module_cache::CachedModule {
                snapshot: None,
                builtins: Vec::new(),
                learned: Vec::new(),
                non_mutable: Vec::new(),
                object: crate::compiler::module_cache::SavedObject::new(
                    Vec::new(),
                    Vec::new(),
                    &[],
                    0,
                )
                .unwrap(),
            },
        ))];
        let statements = crate::parser::parser::Parser::parse("(+ 1 2)").unwrap();
        assert!(compiler
            .generate_instructions_for_executable(statements, false)
            .is_err());
    }
}

impl Compiler {
    /// Drops what the last compile analysed. Only that compile reads it; the
    /// next one starts again.
    pub(crate) fn forget_analysis(&mut self) {
        self.analysis = Analysis::default();
    }
}

impl Compiler {
    /// What the compiler's tables hold (memory_report.rs)
    pub(crate) fn report(&self, r: &mut crate::memory_report::Reporter) {
        r.scope("modules", |r| self.module_manager.report(r));
        r.macros("macros", self.macro_env.values());
        r.owned("symbols", &self.symbol_map);
        r.add("constants", self.constant_map.report_bytes());
        r.owned("debug-info", &self.debug_info);
        for table in self.debug_info.values() {
            r.shared("debug-info", table);
        }
        r.add("sources", self.sources.owned_bytes());
        r.owned("analysis", &self.analysis);
        r.owned("mangled-identifiers", &self.mangled_identifiers);
        r.owned("lifted-macro-environments", &self.lifted_macro_environments);
        r.owned("template-globals", &self.template_globals);
        if let Some(kernel) = &self.kernel {
            r.scope("kernel", |r| kernel.report(r));
        }
    }
}
