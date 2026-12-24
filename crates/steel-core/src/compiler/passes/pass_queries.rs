//! What a Steel pass can ask about the program it was given
//! (STEEL_PASSES_IN_STEEL_PLAN.md, phase 3).
//!
//! While a pass runs, the program it was given and the bridge's forms are in
//! a thread local. The analysis (`Analysis`, keyed by syntax id) is made the
//! first time the pass asks something, from that program, so it describes
//! exactly what the pass sees. Passes that ask nothing don't pay for it. A
//! pass that rewrites the program and wants fresh facts returns its result;
//! the next pass gets a new analysis.

use crate::compiler::session::{CONTRACT_CHECKS, FACTS};
use alloc::format;
use alloc::vec::Vec;
use core::marker::PhantomData;

use rustc_hash::FxHashSet;
use steel_parser::ast::ExprKind;
use steel_parser::interner::InternedString;
use steel_parser::parser::SyntaxObjectId;

use crate::compiler::passes::analysis::{
    bound_names, struct_predicate_names, Analysis, IdentifierStatus, SemanticInformation,
    BOOLEAN_PRIMITIVES, REORDERABLE_PRIMITIVES,
};
use crate::compiler::modules::CompiledModule;
use crate::compiler::passes::contracts::{ContractFacts, ProvenCalls, ProvenViolation};
use crate::compiler::passes::syntax_bridge::{identifier_names, quoted_value, SyntaxBridge};
use crate::compiler::passes::types::{
    accepted_by_predicate, decided_predicate, infer_types, infer_types_with_contracts,
    ContractTypes, ContractedCall, PrimitiveSignatures, Ty, TypeInfo,
};
use crate::parser::parser::{SourceId, Sources};
use std::path::PathBuf;
use crate::steel_vm::engine::ModuleContainer;
use crate::gc::Gc;
use crate::rerrs::{ErrorKind, SteelErr};
use crate::rvals::{Result, SteelVal};
use crate::steel_vm::builtin::BuiltInModule;
use crate::steel_vm::register_fn::RegisterFn;

// The program a pass was given
enum Program {
    // As ExprKind already: the first pass at a point, or one on its own
    Given(*const [ExprKind]),
    // Syntax an earlier pass in a chain returned, decoded the first time
    // something is asked
    Pending(SteelVal),
    Decoded(Vec<ExprKind>),
}

pub(crate) struct Facts {
    // Valid while the `FactsGuard` that put them here lives, which borrows
    // them
    program: Program,
    bridge: *mut SyntaxBridge,
    analysis: Option<Analysis>,
    types: Option<TypeInfo>,
    // The types with what a pass declared contracts say taken as known
    types_given_contracts: Option<TypeInfo>,
    // The types handed to a pass, which names one by its place here
    handed_types: Vec<Ty>,
    struct_predicates: Option<FxHashSet<InternedString>>,
    bound: Option<FxHashSet<InternedString>>,
}

// What a compile tells the passes that look at the checks of contracts, and
// what they report back.
pub(crate) struct ContractChecks {
    builtins: ModuleContainer,
    // What the names of the contract module's own globals start with
    library: Option<String>,
    // Valid while the guard `enter_contract_checks` returned lives: the
    // compile holds both, and changes neither while a pass runs
    sources: *const Sources,
    modules: *const crate::HashMap<PathBuf, CompiledModule>,
    // What contracts say of the types of values, when that is taken as known
    contracts: Option<ContractTypes>,
    // The same, as the pass that checks calls declared it
    declared: Option<ContractTypes>,
    // Whether checks the types settle are decided
    decided: bool,
    proven: ProvenCalls,
    facts: ContractFacts,
    // Whether a call that always breaks a contract is reported
    reported: bool,
    // Whether a pass said it changed the program for a contract
    rewritten: bool,
    violations: Vec<ProvenViolation>,
    // The names earlier programs had for what modules provide under a
    // contract, and the same after this one, once a pass has said
    imports: Vec<ProgramImport>,
    imports_after: Option<Vec<ProgramImport>>,
}

// A name a program has outside its modules for what a module provides: the
// name, the module's name in the program, and what the module calls it.
#[derive(Clone, Debug, PartialEq)]
pub(crate) struct ProgramImport {
    name: InternedString,
    module: String,
    export: String,
}

// What a compile found of contracts
pub(crate) struct ContractChecksFound {
    // The calls passes reported as always breaking a contract
    pub(crate) violations: Vec<ProvenViolation>,
    // The names the program leaves for contracted imports, when they changed
    pub(crate) imports: Option<Vec<ProgramImport>>,
}

impl ContractChecks {
    pub(crate) fn new(
        builtins: ModuleContainer,
        library: Option<String>,
        sources: &Sources,
        modules: &crate::HashMap<PathBuf, CompiledModule>,
    ) -> Self {
        ContractChecks {
            builtins,
            library,
            sources,
            modules,
            contracts: None,
            declared: None,
            decided: false,
            proven: ProvenCalls::Checked,
            facts: ContractFacts::FindViolations,
            reported: false,
            rewritten: false,
            violations: Vec::new(),
            imports: Vec::new(),
            imports_after: None,
        }
    }

    pub(crate) fn with_program_imports(mut self, imports: Vec<ProgramImport>) -> Self {
        self.imports = imports;
        self
    }

    pub(crate) fn handling_proven_calls(mut self, proven: ProvenCalls, facts: ContractFacts) -> Self {
        self.proven = proven;
        self.facts = facts;
        self
    }

    pub(crate) fn deciding_checks(mut self) -> Self {
        self.decided = true;
        self
    }

    pub(crate) fn reporting_violations(mut self) -> Self {
        self.reported = true;
        self
    }
}

// Makes `checks` what passes are told until `finish` is called on what this
// returns, or it is dropped.
pub(crate) fn enter_contract_checks(checks: ContractChecks) -> ContractChecksGuard {
    CONTRACT_CHECKS.with(|current| *current.borrow_mut() = Some(checks));
    ContractChecksGuard
}

// Whether a pass has said it changed the program for a contract since this
// was last asked.
pub(crate) fn contracts_rewritten() -> bool {
    CONTRACT_CHECKS.with(|current| {
        (current.borrow_mut().as_mut())
            .is_some_and(|checks| core::mem::take(&mut checks.rewritten))
    })
}

// Has the types the passes ask about take what the pass that checks calls
// declared as known from here on.
pub(crate) fn know_declared_contract_types() {
    CONTRACT_CHECKS.with(|current| {
        if let Some(checks) = current.borrow_mut().as_mut() {
            checks.contracts = checks.declared.take();
        }
    });
}

pub(crate) struct ContractChecksGuard;

impl ContractChecksGuard {
    pub(crate) fn finish(self) -> ContractChecksFound {
        match CONTRACT_CHECKS.with(|current| current.borrow_mut().take()) {
            Some(checks) => ContractChecksFound {
                violations: checks.violations,
                imports: checks.imports_after,
            },
            None => ContractChecksFound {
                violations: Vec::new(),
                imports: None,
            },
        }
    }
}

impl Drop for ContractChecksGuard {
    fn drop(&mut self) {
        CONTRACT_CHECKS.with(|current| *current.borrow_mut() = None);
    }
}

impl Facts {
    fn bridge(&self) -> &SyntaxBridge {
        // Safety: see `bridge`
        unsafe { &*self.bridge }
    }

    // A program a pass returned as syntax that can't be decoded gives no facts
    fn exprs(&mut self) -> &[ExprKind] {
        if let Program::Pending(syntax) = &self.program {
            // Safety: see `bridge`
            let bridge = unsafe { &mut *self.bridge };
            let decoded = bridge.decode_detached(syntax).unwrap_or_default();
            self.program = Program::Decoded(decoded);
        }
        match &self.program {
            // Safety: see `program`
            Program::Given(exprs) => unsafe { &**exprs },
            Program::Decoded(exprs) => exprs,
            Program::Pending(_) => unreachable!(),
        }
    }

    fn form_node(&self, key: u32) -> Option<(u32, Option<bool>)> {
        self.bridge().form_node(key)
    }

    fn is_improper_list(&self, key: u32) -> bool {
        self.bridge().is_improper_list(key)
    }

    fn analysis(&mut self) -> &Analysis {
        if self.analysis.is_none() {
            let exprs = self.exprs();
            let mut analysis = Analysis::from_exprs(exprs);
            analysis.populate_captures(exprs);
            self.analysis = Some(analysis);
        }
        self.analysis.as_ref().unwrap()
    }

    // The types of the program, when a compile says how to work them out
    // The types of the program, with what `known` picks of the compile's
    // contract types taken as known
    fn infer_types_knowing(
        &mut self,
        known: fn(&ContractChecks) -> Option<&ContractTypes>,
    ) -> Option<TypeInfo> {
        self.analysis();
        // Safety: see `program`. The analysis is not touched while this borrows it.
        let exprs = unsafe { &*(self.exprs() as *const [ExprKind]) };
        let analysis = self.analysis.as_ref()?;
        CONTRACT_CHECKS.with(|checks| {
            let checks = checks.borrow();
            let checks = checks.as_ref()?;
            let signatures = PrimitiveSignatures::from_modules(&checks.builtins);
            Some(match known(checks) {
                Some(contracts) => {
                    infer_types_with_contracts(exprs, analysis, &signatures, contracts)
                }
                None => infer_types(exprs, analysis, &signatures),
            })
        })
    }

    fn types(&mut self) -> Option<&TypeInfo> {
        if self.types.is_none() {
            self.types = self.infer_types_knowing(|checks| checks.contracts.as_ref());
        }
        self.types.as_ref()
    }

    fn types_given_contracts(&mut self) -> Option<&TypeInfo> {
        if self.types_given_contracts.is_none() {
            self.types_given_contracts =
                self.infer_types_knowing(|checks| checks.declared.as_ref());
        }
        self.types_given_contracts.as_ref()
    }

    fn bound(&mut self) -> &FxHashSet<InternedString> {
        if self.bound.is_none() {
            self.bound = Some(bound_names(self.exprs()));
        }
        self.bound.as_ref().unwrap()
    }

    fn struct_predicates(&mut self) -> &FxHashSet<InternedString> {
        if self.struct_predicates.is_none() {
            self.struct_predicates = Some(struct_predicate_names(self.exprs()));
        }
        self.struct_predicates.as_ref().unwrap()
    }
}

/// Makes a program the one queries answer about until it's dropped
pub(crate) struct FactsGuard<'a> {
    previous: Option<Facts>,
    _program: PhantomData<&'a mut SyntaxBridge>,
}

fn install<'a>(program: Program, bridge: &'a mut SyntaxBridge) -> FactsGuard<'a> {
    let facts = Facts {
        program,
        bridge: bridge as *mut SyntaxBridge,
        analysis: None,
        types: None,
        types_given_contracts: None,
        handed_types: Vec::new(),
        struct_predicates: None,
        bound: None,
    };
    FactsGuard {
        previous: FACTS.with(|current| current.replace(Some(facts))),
        _program: PhantomData,
    }
}

/// Queries answer about `exprs`, which `bridge` encoded
pub(crate) fn enter<'a>(exprs: &'a [ExprKind], bridge: &'a mut SyntaxBridge) -> FactsGuard<'a> {
    install(Program::Given(exprs as *const [ExprKind]), bridge)
}

/// Queries answer about `syntax`, what an earlier pass in a chain returned
/// from syntax `bridge` encoded. Only nodes from the encoded program have ids
/// the analysis knows: what an earlier pass wrote answers #f.
pub(crate) fn enter_pending<'a>(syntax: &SteelVal, bridge: &'a mut SyntaxBridge) -> FactsGuard<'a> {
    install(Program::Pending(syntax.clone()), bridge)
}

impl Drop for FactsGuard<'_> {
    fn drop(&mut self) {
        let previous = self.previous.take();
        FACTS.with(|current| *current.borrow_mut() = previous);
    }
}

fn with_facts<T>(f: impl FnOnce(&mut Facts) -> T) -> Result<T> {
    FACTS.with(|facts| match &mut *facts.borrow_mut() {
        Some(facts) => Ok(f(facts)),
        None => Err(SteelErr::new(
            ErrorKind::Generic,
            "the program can only be asked about while a pass runs".into(),
        )),
    })
}

// The id a query is about: syntax from the program (an atom's own id, a
// form's node id), or an id a query gave back
fn id_of(facts: &Facts, value: &SteelVal) -> Option<u32> {
    match value {
        SteelVal::IntV(id) => u32::try_from(*id).ok(),
        SteelVal::SyntaxObject(s) => {
            let key = s.id()?;
            match facts.form_node(key) {
                Some((0, _)) => None,
                Some((node, _)) => Some(node),
                None => Some(key),
            }
        }
        _ => None,
    }
}

fn symbol(name: &str) -> SteelVal {
    SteelVal::SymbolV(name.into())
}

fn hash(entries: Vec<(&str, SteelVal)>) -> SteelVal {
    let map: crate::values::HashMap<SteelVal, SteelVal> =
        entries.into_iter().map(|(k, v)| (symbol(k), v)).collect();
    SteelVal::HashMapV(Gc::new(map).into())
}

fn kind_name(kind: &IdentifierStatus) -> &'static str {
    match kind {
        IdentifierStatus::Global => "global",
        IdentifierStatus::Local => "local",
        IdentifierStatus::LocallyDefinedFunction => "local-function",
        IdentifierStatus::LetVar => "let",
        IdentifierStatus::Captured => "captured",
        IdentifierStatus::Free => "free",
        IdentifierStatus::HeapAllocated => "heap",
    }
}

fn optional_id(id: Option<SyntaxObjectId>) -> SteelVal {
    id.map(|id| SteelVal::IntV(id.0 as isize))
        .unwrap_or(SteelVal::BoolV(false))
}

fn binding_hash(
    id: u32,
    info: &SemanticInformation,
    binding: Option<&SemanticInformation>,
) -> SteelVal {
    let binding = binding.unwrap_or(info);
    hash(vec![
        ("id", SteelVal::IntV(id as isize)),
        ("kind", symbol(kind_name(&info.kind))),
        // Of the binding a reference refers to, or of this one
        ("binding-kind", symbol(kind_name(&binding.kind))),
        ("refers-to", optional_id(info.refers_to)),
        // Of the binding a reference refers to, or of this one
        ("uses", SteelVal::IntV(binding.usage_count as isize)),
        ("set!", SteelVal::BoolV(binding.set_bang)),
        ("last-use", SteelVal::BoolV(info.last_usage)),
        ("builtin", SteelVal::BoolV(info.builtin)),
        (
            "builtin-name",
            info.builtin_name
                .map(|name| symbol(name.resolve()))
                .unwrap_or(SteelVal::BoolV(false)),
        ),
        ("escapes", SteelVal::BoolV(info.escapes)),
        (
            "captured",
            SteelVal::BoolV(info.captured_from_enclosing || binding.captured_from_enclosing),
        ),
        ("shadowed", SteelVal::BoolV(info.is_shadowed)),
    ])
}

/// `(binding-info id-or-syntax)`: what the analysis knows about an identifier,
/// as a hash, or #f
fn binding_info(value: SteelVal) -> Result<SteelVal> {
    with_facts(|facts| {
        let Some(id) = id_of(facts, &value) else {
            return SteelVal::BoolV(false);
        };
        let analysis = facts.analysis();
        let Some(info) = analysis.info.get(&SyntaxObjectId(id)) else {
            return SteelVal::BoolV(false);
        };
        let binding = info
            .refers_to
            .map(|binding| analysis.resolve_reference(binding))
            .and_then(|binding| analysis.info.get(&binding));
        binding_hash(id, info, binding)
    })
}

/// `(function-info lambda)`: a lambda form's arguments, captured variables
/// and whether it escapes, as a hash, or #f
fn function_info(value: SteelVal) -> Result<SteelVal> {
    with_facts(|facts| {
        let rest = match &value {
            SteelVal::SyntaxObject(s) => s
                .id()
                .and_then(|key| facts.form_node(key))
                .and_then(|(_, rest)| rest),
            _ => None,
        };
        let Some(id) = id_of(facts, &value) else {
            return SteelVal::BoolV(false);
        };
        let analysis = facts.analysis();
        let Some(info) = analysis.function_info.get(&id) else {
            return SteelVal::BoolV(false);
        };
        let names = |vars: &[(InternedString, crate::compiler::passes::analysis::ScopeInfo)]| {
            SteelVal::ListV(
                vars.iter()
                    .map(|(name, _)| symbol(name.resolve()))
                    .collect(),
            )
        };
        hash(vec![
            ("id", SteelVal::IntV(id as isize)),
            ("arguments", names(info.arguments())),
            ("captures", names(info.captured_vars())),
            ("escapes", SteelVal::BoolV(info.escapes)),
            ("rest", SteelVal::BoolV(rest.unwrap_or(false))),
            ("depth", SteelVal::IntV(info.depth as isize)),
        ])
    })
}

/// `(lambda-rest? form)`: whether a lambda from the program takes a rest
/// argument, its last
fn lambda_rest(value: SteelVal) -> Result<bool> {
    with_facts(|facts| match &value {
        SteelVal::SyntaxObject(s) => s
            .id()
            .and_then(|key| facts.form_node(key))
            .and_then(|(_, rest)| rest)
            .unwrap_or(false),
        _ => false,
    })
}

/// `(improper-list-form? form)`: whether a list from the program is a dotted
/// one, like `(1 . 2)`
fn improper_list_form(value: SteelVal) -> Result<bool> {
    with_facts(|facts| match &value {
        SteelVal::SyntaxObject(s) => s.id().is_some_and(|key| facts.is_improper_list(key)),
        _ => false,
    })
}

/// `(syntax-id stx)`: the id the analysis knows `stx` by, or #f
fn syntax_id(value: SteelVal) -> Result<SteelVal> {
    with_facts(|facts| {
        id_of(facts, &value)
            .map(|id| SteelVal::IntV(id as isize))
            .unwrap_or(SteelVal::BoolV(false))
    })
}

// The name an identifier has in the program (not the written one syntax-e
// gives), or a symbol's
fn raw_name(value: &SteelVal) -> Option<InternedString> {
    match value {
        SteelVal::SymbolV(name) => Some(InternedString::from(name.as_str())),
        SteelVal::SyntaxObject(s) => match &s.syntax {
            SteelVal::SymbolV(name) => Some(InternedString::from(name.as_str())),
            _ => None,
        },
        _ => None,
    }
}

/// `(struct-predicate? name)`: whether the program defines `name` (a symbol
/// or identifier) as a struct's predicate
fn struct_predicate(value: SteelVal) -> Result<bool> {
    let Some(name) = raw_name(&value) else {
        return Ok(false);
    };
    with_facts(|facts| facts.struct_predicates().contains(&name))
}

/// `(bound-name? name)`: whether anything in the program binds the name
/// (define, let, lambda), whichever binding a given identifier refers to.
/// Goes by names, so it holds up where the analysis is unsure: inlined copies
/// can share an id, and then `binding-info` describes one of them.
fn bound_name(value: SteelVal) -> Result<bool> {
    let Some(name) = raw_name(&value) else {
        return Ok(false);
    };
    with_facts(|facts| facts.bound().contains(&name))
}

/// `(identifier-name stx)`: an identifier's name in the program, which
/// `syntax-e` doesn't always give: it gives the name as written, without a
/// module's prefix. #f for anything else.
fn identifier_name(value: SteelVal) -> SteelVal {
    match &value {
        SteelVal::SyntaxObject(s) => match &s.syntax {
            SteelVal::SymbolV(_) => s.syntax.clone(),
            _ => SteelVal::BoolV(false),
        },
        SteelVal::SymbolV(_) => value,
        _ => SteelVal::BoolV(false),
    }
}

/// `(fresh-name prefix)`: a symbol no program has, `prefix` and a number
fn fresh_name(prefix: SteelVal) -> Result<SteelVal> {
    let SteelVal::SymbolV(prefix) = prefix else {
        return Err(SteelErr::new(
            ErrorKind::TypeMismatch,
            format!("fresh-name: expects a symbol, found {prefix}"),
        ));
    };
    Ok(symbol(&format!(
        "{}{}",
        prefix.as_str(),
        SyntaxObjectId::fresh().0
    )))
}

/// `(reorderable-primitive? name)`: whether calls to the primitive `name`
/// (with or without `#%prim.`) have no effects, so arguments using it can be
/// evaluated in another order (REORDERABLE_PRIMITIVES)
fn reorderable_primitive(name: SteelVal) -> bool {
    match name {
        SteelVal::SymbolV(name) => {
            let name = name.as_str();
            REORDERABLE_PRIMITIVES.contains(&name.strip_prefix("#%prim.").unwrap_or(name))
        }
        _ => false,
    }
}

/// `(compiler-setting name)`: the compiler settings passes follow (config.rs),
/// by name: `hoist-car-all`. #f for any other name.
fn compiler_setting(name: SteelVal) -> SteelVal {
    let config = crate::config::config();
    match &name {
        SteelVal::SymbolV(name) if name.as_str() == "hoist-car-all" => {
            SteelVal::BoolV(config.hoist_car_all)
        }
        _ => SteelVal::BoolV(false),
    }
}

/// `(boolean-primitive? name)`: whether the primitive `name` (with or without
/// `#%prim.`) only ever answers #t or #f
fn boolean_primitive(name: SteelVal) -> bool {
    match name {
        SteelVal::SymbolV(name) => {
            let name = name.as_str();
            BOOLEAN_PRIMITIVES.contains(&name.strip_prefix("#%prim.").unwrap_or(name))
        }
        _ => false,
    }
}

/// `(contract-checks-setting name)`: what the compile says of the checks
/// of contracts, by name: `decide` for whether the ones the types settle
/// are decided, `verify` for whether a decided one is left in to be
/// confirmed, and `report` for whether a call that always breaks a contract
/// is reported. #f for any other name, or when no compile says.
fn contract_checks_setting(name: SteelVal) -> bool {
    let SteelVal::SymbolV(name) = name else {
        return false;
    };
    CONTRACT_CHECKS.with(|checks| {
        checks.borrow().as_ref().is_some_and(|checks| match name.as_str() {
            "decide" => checks.decided,
            "verify" => checks.proven == ProvenCalls::Verified,
            "keep-proven-checks" => checks.proven == ProvenCalls::Checked,
            "trust-contract-facts" => checks.facts == ContractFacts::DecideChecks,
            "report" => checks.reported,
            _ => false,
        })
    })
}

/// `(predicate-decided name reference)`: what the builtin predicate `name`
/// (a `#%prim.` name) answers for every value the variable can hold where
/// `reference` reads it: #t or #f, or void when it is not known.
fn predicate_decided(name: SteelVal, reference: SteelVal) -> Result<SteelVal> {
    let SteelVal::SymbolV(name) = name else {
        return Ok(SteelVal::Void);
    };
    with_facts(|facts| {
        let Some(id) = id_of(facts, &reference) else {
            return SteelVal::Void;
        };
        let ty = facts
            .types()
            .and_then(|types| types.references.get(&SyntaxObjectId(id)).copied());
        match ty.and_then(|ty| decided_predicate(name.as_str(), ty)) {
            Some(decided) => SteelVal::BoolV(decided),
            None => SteelVal::Void,
        }
    })
}

/// `(report-contract-violation! span message)`: tells the compile that the
/// call at `span` always breaks a contract. The compile warns or stops, as
/// it is set to.
fn report_contract_violation(span: SteelVal, message: SteelVal) -> Result<SteelVal> {
    use crate::rvals::FromSteelVal;
    let span = crate::parser::span::Span::from_steelval(&span)?;
    let SteelVal::StringV(message) = message else {
        return Err(SteelErr::new(
            ErrorKind::TypeMismatch,
            format!("report-contract-violation!: expects a message, found {message}"),
        ));
    };
    CONTRACT_CHECKS.with(|checks| {
        if let Some(checks) = checks.borrow_mut().as_mut() {
            checks.violations.push(ProvenViolation {
                span,
                message: message.to_string(),
            });
        }
    });
    Ok(SteelVal::Void)
}

// The type of `form` in `types`: what a variable holds where `form` reads
// it, or what `form`, a call, returns
fn type_in(types: &TypeInfo, form: &SteelVal, id: u32) -> Option<Ty> {
    let called = matches!(form, SteelVal::SyntaxObject(s) if matches!(s.syntax, SteelVal::ListV(_)));
    if called {
        types.calls.get(&id).copied()
    } else {
        types.references.get(&SyntaxObjectId(id)).copied()
    }
}

fn handed_type(facts: &mut Facts, ty: Option<Ty>) -> SteelVal {
    match ty {
        Some(ty) => {
            facts.handed_types.push(ty);
            SteelVal::IntV(facts.handed_types.len() as isize - 1)
        }
        None => SteelVal::BoolV(false),
    }
}

fn type_handed(facts: &Facts, handle: &SteelVal) -> Option<Ty> {
    match handle {
        SteelVal::IntV(place) => facts.handed_types.get(usize::try_from(*place).ok()?).copied(),
        _ => None,
    }
}

/// `(form-type form)`: the type of what a variable holds where `form` reads
/// it, or of what `form`, a call, returns. #f when nothing is known. A type
/// is only something to hand back to `type-decides` and `type-shown`.
fn form_type(form: SteelVal) -> Result<SteelVal> {
    with_facts(|facts| {
        let ty = id_of(facts, &form)
            .and_then(|id| type_in(facts.types()?, &form, id));
        handed_type(facts, ty)
    })
}

/// `(form-type-given-contracts form)`: `form-type`, with what
/// `declare-contract-types!` was told taken as known.
fn form_type_given_contracts(form: SteelVal) -> Result<SteelVal> {
    with_facts(|facts| {
        let ty = id_of(facts, &form)
            .and_then(|id| type_in(facts.types_given_contracts()?, &form, id));
        handed_type(facts, ty)
    })
}

/// `(type-decides name type)`: what the builtin predicate `name` (a
/// `#%prim.` name) answers for every value of `type`: #t or #f, or void
/// when it is not known.
fn type_decides(name: SteelVal, ty: SteelVal) -> Result<SteelVal> {
    let SteelVal::SymbolV(name) = name else {
        return Ok(SteelVal::Void);
    };
    with_facts(|facts| {
        match type_handed(facts, &ty).and_then(|ty| decided_predicate(name.as_str(), ty)) {
            Some(decided) => SteelVal::BoolV(decided),
            None => SteelVal::Void,
        }
    })
}

/// `(type-shown type)`: `type` as text for a message
fn type_shown(ty: SteelVal) -> Result<SteelVal> {
    with_facts(|facts| {
        let shown = type_handed(facts, &ty)
            .and_then(|ty| Some(facts.types()?.show(ty)))
            .unwrap_or_default();
        SteelVal::StringV(shown.into())
    })
}

// The type `accepted` describes: `top`, `(predicate name)` for the values a
// builtin predicate accepts, and `(both a b)` and `(either a b)` of those
fn accepted_type(accepted: &SteelVal) -> Ty {
    let SteelVal::ListV(parts) = accepted else {
        return Ty::TOP;
    };
    let parts: Vec<&SteelVal> = parts.iter().collect();
    match parts.as_slice() {
        [SteelVal::SymbolV(kind), SteelVal::SymbolV(name)] if kind.as_str() == "predicate" => {
            accepted_by_predicate(name.as_str()).unwrap_or(Ty::TOP)
        }
        [SteelVal::SymbolV(kind), a, b] if kind.as_str() == "both" => {
            accepted_type(a).intersect(accepted_type(b))
        }
        [SteelVal::SymbolV(kind), a, b] if kind.as_str() == "either" => {
            accepted_type(a).union(accepted_type(b))
        }
        _ => Ty::TOP,
    }
}

fn accepted_types(accepted: &SteelVal) -> Vec<Ty> {
    match accepted {
        SteelVal::ListV(each) => each.iter().map(accepted_type).collect(),
        _ => Vec::new(),
    }
}

/// `(declare-contract-types! said)`: what contracts say of the types of
/// the program's values, for `form-type-given-contracts` and, when the
/// compile trusts it, for the passes after. Each of `said` is one of
/// `(checked name leading arguments result)`, for a function that checks a
/// contract and takes `leading` arguments before the function's own;
/// `(reported name result)`, for what a report given `name` returns when
/// the contract holds after all; `(entered name arguments)`, for a function
/// only called with arguments its contract accepts; and `(reports name)`,
/// for a function that reports a violation. Types are as `accepted_type`
/// reads them.
fn declare_contract_types(said: SteelVal) -> Result<SteelVal> {
    let SteelVal::ListV(said) = &said else {
        return Err(SteelErr::new(
            ErrorKind::TypeMismatch,
            format!("declare-contract-types!: expects a list, found {said}"),
        ));
    };
    let mut types = ContractTypes::default();
    for entry in said.iter() {
        let SteelVal::ListV(entry) = entry else {
            continue;
        };
        let entry: Vec<&SteelVal> = entry.iter().collect();
        let [SteelVal::SymbolV(kind), SteelVal::SymbolV(name), rest @ ..] = entry.as_slice() else {
            continue;
        };
        let name = InternedString::from(name.as_str());
        match (kind.as_str(), rest) {
            ("checked", [SteelVal::IntV(leading), arguments, result]) => {
                types.checked.insert(
                    name,
                    ContractedCall {
                        leading: *leading as usize,
                        arguments: accepted_types(arguments),
                        result: accepted_type(result),
                    },
                );
            }
            ("reported", [result]) => {
                types.reported.insert(name, accepted_type(result));
            }
            ("entered", [arguments]) => {
                types.entered.insert(name, accepted_types(arguments));
            }
            ("reports", []) => {
                types.reports.insert(name);
            }
            _ => {}
        }
    }
    with_facts(|facts| facts.types_given_contracts = None)?;
    CONTRACT_CHECKS.with(|checks| {
        if let Some(checks) = checks.borrow_mut().as_mut() {
            checks.declared = (!types.is_empty()).then_some(types);
        }
    });
    Ok(SteelVal::Void)
}

/// `(contracts-rewritten!)`: tells the compile that the pass changed the
/// program for a contract, so that what it knows of the program is made
/// again.
fn contracts_rewritten_by_pass() {
    CONTRACT_CHECKS.with(|checks| {
        if let Some(checks) = checks.borrow_mut().as_mut() {
            checks.rewritten = true;
        }
    });
}

/// `(source-path source)`: the path of the file a span is in, by the
/// number the span has for it, or #f when it has none.
fn source_path(source: SteelVal) -> SteelVal {
    let SteelVal::IntV(source) = source else {
        return SteelVal::BoolV(false);
    };
    CONTRACT_CHECKS.with(|checks| {
        let checks = checks.borrow();
        let path = checks.as_ref().and_then(|checks| {
            // Safety: see `sources`
            let sources = unsafe { &*checks.sources };
            sources.get_path(&SourceId(u32::try_from(source).ok()?))
        });
        match path {
            Some(path) => SteelVal::StringV(path.to_string_lossy().into_owned().into()),
            None => SteelVal::BoolV(false),
        }
    })
}

/// `(contract-records)`: the records the pass that writes contracts out
/// left in the modules compiled so far, as data: those of each module that
/// has one for a name the program uses.
fn contract_records() -> Result<SteelVal> {
    with_facts(|facts| {
        let names = identifier_names(facts.exprs());
        CONTRACT_CHECKS.with(|checks| {
            let checks = checks.borrow();
            let Some(checks) = checks.as_ref() else {
                return Ok(SteelVal::ListV(Default::default()));
            };
            // Safety: see `sources`
            let modules = unsafe { &*checks.modules };
            let mut records = Vec::new();
            for module in modules.values() {
                let found = module.contract_records();
                let imported = || {
                    let module_name = format!("__module-{}", module.prefix());
                    (checks.imports.iter())
                        .any(|import| import.module == module_name && names.contains(&import.name))
                };
                if found.iter().any(|(name, _)| names.contains(name)) || imported() {
                    for (_, record) in found {
                        records.push(quoted_value(record)?);
                    }
                }
            }
            Ok(SteelVal::ListV(records.into()))
        })
    })?
}

/// `(program-imports-remembered)`: the names earlier programs had outside
/// their modules for what modules provide under a contract, each a list of
/// the name, the module's name and what the module calls it.
fn program_imports_remembered() -> SteelVal {
    CONTRACT_CHECKS.with(|checks| {
        let checks = checks.borrow();
        let imports = checks.as_ref().map_or(&[][..], |checks| &checks.imports[..]);
        let listed = imports.iter().map(|import| {
            SteelVal::ListV(
                alloc::vec![
                    SteelVal::SymbolV(import.name.resolve().into()),
                    SteelVal::StringV(import.module.as_str().into()),
                    SteelVal::StringV(import.export.as_str().into()),
                ]
                .into(),
            )
        });
        SteelVal::ListV(listed.collect::<Vec<_>>().into())
    })
}

/// `(remember-program-imports! imports)`: has later programs told `imports`
/// by `program-imports-remembered`, in place of what this one was told.
fn remember_program_imports(imports: SteelVal) -> Result<SteelVal> {
    let malformed = || SteelErr::new(ErrorKind::TypeMismatch, "remember-program-imports!: expects a list of lists of a name and two strings".into());
    let SteelVal::ListV(imports) = &imports else {
        return Err(malformed());
    };
    let mut remembered = Vec::new();
    for import in imports.iter() {
        let SteelVal::ListV(parts) = import else {
            return Err(malformed());
        };
        match parts.iter().collect::<Vec<_>>()[..] {
            [SteelVal::SymbolV(name), SteelVal::StringV(module), SteelVal::StringV(export)] => {
                remembered.push(ProgramImport {
                    name: name.as_str().into(),
                    module: module.as_str().into(),
                    export: export.as_str().into(),
                })
            }
            _ => return Err(malformed()),
        }
    }
    CONTRACT_CHECKS.with(|checks| {
        if let Some(checks) = checks.borrow_mut().as_mut() {
            checks.imports_after = Some(remembered);
        }
    });
    Ok(SteelVal::Void)
}

/// `(contract-library-prefix)`: what the names of the contract module's own
/// globals start with in the program, or #f when the module isn't loaded.
fn contract_library_prefix() -> SteelVal {
    CONTRACT_CHECKS.with(|checks| {
        (checks.borrow().as_ref())
            .and_then(|checks| checks.library.clone())
            .map_or(SteelVal::BoolV(false), |prefix| SteelVal::StringV(prefix.into()))
    })
}

/// `(keyword-function-definition name leading parameters body)`: the
/// definition of `name` as a function that takes `leading`, a list of names,
/// and then `parameters`, each a list of the keyword it is given by or #f,
/// its name, and what it is when left out or #f for one that has to be
/// given. Arguments by keyword and ones that can be left out are read the
/// way the rest of the program reads them by now.
fn keyword_function_definition(
    name: SteelVal,
    leading: SteelVal,
    parameters: SteelVal,
    body: SteelVal,
) -> Result<SteelVal> {
    use steel_parser::ast::{Define, LambdaFunction, List};
    use steel_parser::parser::SyntaxObject;
    use steel_parser::tokens::Datum;

    let malformed = |what: &str| SteelErr::new(ErrorKind::TypeMismatch, format!("keyword-function-definition: {what}"));
    let name_of = |value: &SteelVal| match value {
        SteelVal::SymbolV(name) => Ok(ExprKind::atom(name.as_str())),
        other => Err(malformed(&format!("expects a name, found {other}"))),
    };
    let (SteelVal::ListV(leading), SteelVal::ListV(parameters)) = (&leading, &parameters) else {
        return Err(malformed("expects lists of names and of parameters"));
    };
    with_facts(|facts| {
        // Safety: see `bridge`
        let bridge = unsafe { &mut *facts.bridge };
        let mut decode = |value: &SteelVal| -> Result<ExprKind> {
            let forms = crate::list![value.clone()];
            let mut decoded = bridge.decode_detached(&forms)?;
            decoded.pop().ok_or_else(|| malformed("nothing to decode"))
        };
        let mut arguments = thin_vec::ThinVec::new();
        for name in leading.iter() {
            arguments.push(name_of(name)?);
        }
        for parameter in parameters.iter() {
            let SteelVal::ListV(parameter) = parameter else {
                return Err(malformed("a parameter is a list"));
            };
            let [keyword, name, left_out] = parameter.iter().collect::<Vec<_>>()[..] else {
                return Err(malformed("a parameter is a keyword, a name and a default"));
            };
            if !matches!(keyword, SteelVal::BoolV(false)) {
                arguments.push(decode(keyword)?);
            }
            arguments.push(match left_out {
                SteelVal::BoolV(false) => name_of(name)?,
                left_out => {
                    let pair = alloc::vec![name_of(name)?, decode(left_out)?];
                    ExprKind::List(List::new(thin_vec::ThinVec::from(pair)))
                }
            });
        }
        let function = ExprKind::LambdaFunction(alloc::boxed::Box::new(LambdaFunction::new(
            arguments,
            decode(&body)?,
            SyntaxObject::default(Datum::Lambda),
        )));
        let mut definition = ExprKind::Define(alloc::boxed::Box::new(Define::new(
            name_of(&name)?,
            function,
            SyntaxObject::default(Datum::Define),
        )));
        crate::parser::expand_visitor::expand_keyword_arguments(&mut definition)?;
        bridge.encode_detached(&definition)
    })?
}

pub(crate) fn register(module: &mut BuiltInModule) {
    module
        .register_fn("contract-library-prefix", contract_library_prefix)
        .register_fn("program-imports-remembered", program_imports_remembered)
        .register_fn("remember-program-imports!", remember_program_imports)
        .register_fn("form-type", form_type)
        .register_fn("form-type-given-contracts", form_type_given_contracts)
        .register_fn("type-decides", type_decides)
        .register_fn("type-shown", type_shown)
        .register_fn("declare-contract-types!", declare_contract_types)
        .register_fn("contracts-rewritten!", contracts_rewritten_by_pass)
        .register_fn("source-path", source_path)
        .register_fn("contract-records", contract_records)
        .register_fn("keyword-function-definition", keyword_function_definition)
        .register_fn("contract-checks-setting", contract_checks_setting)
        .register_fn("predicate-decided", predicate_decided)
        .register_fn("report-contract-violation!", report_contract_violation);
    module
        .register_fn("binding-info", binding_info)
        .register_fn("function-info", function_info)
        .register_fn("lambda-rest?", lambda_rest)
        .register_fn("improper-list-form?", improper_list_form)
        .register_fn("syntax-id", syntax_id)
        .register_fn("struct-predicate?", struct_predicate)
        .register_fn("bound-name?", bound_name)
        .register_fn("boolean-primitive?", boolean_primitive)
        .register_fn("identifier-name", identifier_name)
        .register_fn("fresh-name", fresh_name)
        .register_fn("reorderable-primitive?", reorderable_primitive)
        .register_fn("compiler-setting", compiler_setting);
}
