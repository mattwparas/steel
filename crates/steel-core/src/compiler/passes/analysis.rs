use crate::compiler::process_tables::{CAR_HOIST_COUNTER, FRESHEN_COUNTER, SET_BOX_VALUE_COUNTER};
use crate::compiler::session::GENERATED_NAME_SUFFIX;
use compact_str::CompactString;
use core::ops::ControlFlow;
use std::{
    cell::Cell,
    collections::{hash_map, HashMap, HashSet},
    path::PathBuf,
    rc::Rc,
};

use crate::{
    compiler::{
        modules::{CompiledModule, MANGLER_PREFIX, MODULE_PREFIX},
        program::{
            PRIM_APPLY, PRIM_CONST_LIST, PRIM_PLIST_CHECK_KEYWORDS, PRIM_PLIST_GET_KWARG,
            PRIM_PLIST_GET_POSITIONAL_ARG, PRIM_PLIST_GET_POSITIONAL_ARG_LIST,
            PRIM_PLIST_HAS_KWARG, PRIM_PLIST_HAS_POSITIONAL, PRIM_PLIST_TRY_GET,
            PRIM_PLIST_TRY_GET_POSITIONAL, SETBOX, UNBOX,
        },
    },
    parser::ast::List,
    values::HashMap as ImmutableHashMap,
};
use quickscope::{ScopeMap, ScopeSet};
use smallvec::SmallVec;
use steel_parser::{
    ast::{Begin, PROTO_HASH_GET},
    parser::SourceId,
    tokens::{IntLiteral, NumberLiteral, RealLiteral},
};

use crate::{
    compiler::{
        map::SymbolMap,
        modules::{ModuleManager, MANGLER_SEPARATOR},
    },
    parser::{
        ast::{
            Atom, Define, ExprKind, LambdaFunction, Let, Quote, STANDARD_MODULE_GET,
            UNREADABLE_MODULE_GET,
        },
        expander::SteelMacro,
        interner::InternedString,
        parser::{RawSyntaxObject, SyntaxObject, SyntaxObjectId},
        span::Span,
        span_visitor::get_span,
        tokens::Datum,
    },
    steel_vm::primitives::{builtin_to_reserved, MODULE_IDENTIFIERS},
    stop, throw, SteelErr, SteelVal,
};

use super::{VisitorMutControlFlow, VisitorMutRefUnit, VisitorMutUnitRef};

use rustc_hash::{FxBuildHasher, FxHashMap, FxHashSet};

use thin_vec::{thin_vec, ThinVec};

#[derive(Clone, Copy, Debug, PartialEq)]
pub enum IdentifierStatus {
    Global,
    Local,
    LocallyDefinedFunction,
    LetVar,
    Captured,
    Free,
    HeapAllocated,
}

// TODO: Make these not just plain public variables
#[derive(Debug, Clone)]
pub struct SemanticInformation {
    pub kind: IdentifierStatus,
    pub set_bang: bool,
    pub depth: u32,
    pub shadows: Option<SyntaxObjectId>,
    pub usage_count: u32,
    pub span: Span,
    // Referring to a local var definition
    pub refers_to: Option<SyntaxObjectId>,
    // If this is a top level define, what does this alias to?
    pub aliases_to: Option<SyntaxObjectId>,
    pub builtin: bool,
    pub last_usage: bool,
    pub stack_offset: Option<u32>,
    pub escapes: bool,
    // TODO: Move a bunch of these individual things into their own structs
    // something like Option<CaptureInformation>
    pub capture_index: Option<u32>,
    pub read_capture_offset: Option<u32>,
    pub captured_from_enclosing: bool,
    pub heap_offset: Option<u32>,
    pub read_heap_offset: Option<u32>,
    pub is_shadowed: bool,
    pub is_required_identifier: bool,
    /// A global defined as a value of a builtin module, as in
    /// `(define x (%module-get% %-builtin-module-... 'x))`. Set for any builtin
    /// module, where `builtin` is only set for the ones in `MODULE_IDENTIFIERS`.
    pub from_builtin_module: bool,
    pub builtin_name: Option<InternedString>,
}

#[test]
fn check_size_of_info() {
    println!("{}", core::mem::size_of::<SemanticInformation>());
}

impl SemanticInformation {
    pub fn new(kind: IdentifierStatus, depth: u32, span: Span) -> Self {
        Self {
            kind,
            set_bang: false,
            depth,
            shadows: None,
            usage_count: 0,
            span,
            refers_to: None,
            aliases_to: None,
            builtin: false,
            last_usage: false,
            stack_offset: None,
            escapes: false,
            capture_index: None,
            read_capture_offset: None,
            captured_from_enclosing: false,
            heap_offset: None,
            read_heap_offset: None,
            is_shadowed: false,
            is_required_identifier: false,
            from_builtin_module: false,
            builtin_name: None,
        }
    }

    #[inline(always)]
    pub fn shadows(mut self, id: SyntaxObjectId) -> Self {
        self.shadows = Some(id);
        self
    }

    #[inline(always)]
    pub fn with_usage_count(mut self, count: u32) -> Self {
        self.usage_count = count;
        self
    }

    #[inline(always)]
    pub fn refers_to(mut self, id: SyntaxObjectId) -> Self {
        self.refers_to = Some(id);
        self
    }

    #[inline(always)]
    pub fn aliases_to(mut self, id: SyntaxObjectId) -> Self {
        self.aliases_to = Some(id);
        self
    }

    #[inline(always)]
    pub fn mark_builtin(&mut self) {
        self.builtin = true;
    }

    #[inline(always)]
    pub fn mark_required(&mut self) {
        self.is_required_identifier = true;
    }

    #[inline(always)]
    pub fn with_offset(mut self, offset: usize) -> Self {
        self.stack_offset = Some(offset as _);
        self
    }

    #[inline(always)]
    pub fn mark_escapes(&mut self) {
        self.escapes = true;
    }

    #[inline(always)]
    pub fn with_capture_index(mut self, offset: usize) -> Self {
        self.capture_index = Some(offset as _);
        self
    }

    #[inline(always)]
    pub fn with_read_capture_offset(mut self, offset: usize) -> Self {
        self.read_capture_offset = Some(offset as _);
        self
    }

    #[inline(always)]
    pub fn with_heap_offset(mut self, offset: usize) -> Self {
        self.heap_offset = Some(offset as _);
        self
    }

    #[inline(always)]
    pub fn with_read_heap_offset(mut self, offset: usize) -> Self {
        self.read_heap_offset = Some(offset as _);
        self
    }

    #[inline(always)]
    pub fn with_captured_from_enclosing(&mut self, captured_from_enclosing: bool) {
        self.captured_from_enclosing = captured_from_enclosing;
    }
}

// TODO: Make arguments just be a small vec of 8 args?
#[derive(Debug, Clone)]
pub struct FunctionInformation {
    // Just a mapping of the vars to their scope info - holds which vars are being
    // captured by this function
    captured_vars: SmallVec<[(InternedString, ScopeInfo); 4]>,

    arguments: SmallVec<[(InternedString, ScopeInfo); 4]>,

    // Keeps a mapping of vars to their scope info, if the variable was mutated
    // if this variable was mutated and inevitably captured, we want to know
    // mutated_vars: HashMap<String, ScopeInfo>,
    // If this function is defined in the tail position / and or the alias to this function escapes,
    // then this should be marked as true
    pub escapes: bool,
    // If this function is bound to a variable, this is the id of that bound value
    pub aliases_to: Option<SyntaxObjectId>,

    // Depth the function definition occurs at
    pub depth: usize,
}

impl FunctionInformation {
    pub fn new(
        mut captured_vars: SmallVec<[(InternedString, ScopeInfo); 4]>,
        arguments: SmallVec<[(InternedString, ScopeInfo); 4]>,
    ) -> Self {
        captured_vars.sort_by_key(|x| x.1.id);

        Self {
            captured_vars,
            arguments,
            escapes: false,
            aliases_to: None,
            depth: 0,
        }
    }

    pub fn captured_vars(&self) -> &[(InternedString, ScopeInfo)] {
        &self.captured_vars
    }

    pub fn arguments(&self) -> &[(InternedString, ScopeInfo)] {
        &self.arguments
    }

    pub fn escapes(mut self, escapes: bool) -> Self {
        self.escapes = escapes;
        self
    }

    pub fn depth(mut self, depth: usize) -> Self {
        self.depth = depth;
        self
    }
}

#[derive(Debug, PartialEq, Clone)]
pub enum CallKind {
    Normal,
    TailCall,
    SelfTailCall(usize),

    NoArityNormal,
    NoArityTailCall,
    NoAritySelfTailCall(usize),
    // TODO: Add variants here to elide bounds check
}

#[derive(Debug, Clone)]
pub struct CallSiteInformation {
    pub kind: CallKind,
    pub span: Span,
}

impl CallSiteInformation {
    pub fn new(kind: CallKind, span: Span) -> Self {
        Self { kind, span }
    }
}

// TODO: Make this just a smallvec of (InternedString, ScopeInfo)
// aka, assoc list - less allocations
#[derive(Debug, Clone)]
pub struct LetInformation {
    pub stack_offset: usize,
    pub function_context: Option<u32>,
    pub arguments: FxHashMap<InternedString, ScopeInfo>,
}

impl LetInformation {
    pub fn new(
        stack_offset: usize,
        function_context: Option<u32>,
        arguments: FxHashMap<InternedString, ScopeInfo>,
    ) -> Self {
        Self {
            stack_offset,
            function_context,
            arguments,
        }
    }
}

#[derive(Debug, Clone)]
pub enum SemanticInformationType {
    Variable(SemanticInformation),
    Function(FunctionInformation),
    CallSite(CallSiteInformation),
    Let(LetInformation),
}

// Populate the metadata about individual
#[derive(Default, Clone)]
pub struct Analysis {
    // TODO: make these be specific IDs for semantic id, function id, and call info id
    pub(crate) info: FxHashMap<SyntaxObjectId, SemanticInformation>,
    pub(crate) function_info: FxHashMap<u32, FunctionInformation>,
    pub(crate) call_info: FxHashMap<u32, CallSiteInformation>,
    pub(crate) let_info: FxHashMap<u32, LetInformation>,
    pub(crate) scope: ScopeMap<InternedString, ScopeInfo, FxBuildHasher>,
    // The calls marked as self tail calls, each with the name of the function
    self_tail_calls: Vec<(u32, InternedString)>,
    // Every name a `set!` assigns
    assigned: FxHashSet<InternedString>,
}

impl Analysis {
    pub fn pre_allocated() -> Self {
        Analysis {
            info: HashMap::with_capacity_and_hasher(3584, FxBuildHasher::default()),
            function_info: HashMap::with_capacity_and_hasher(128, FxBuildHasher::default()),
            call_info: HashMap::with_capacity_and_hasher(128, FxBuildHasher::default()),
            let_info: HashMap::with_capacity_and_hasher(128, FxBuildHasher::default()),
            scope: ScopeMap::default(),
            self_tail_calls: Vec::new(),
            assigned: FxHashSet::default(),
        }
    }

    pub fn shrink_capacity(&mut self) {
        self.info.shrink_to(128);
        self.function_info.shrink_to(16);
        self.call_info.shrink_to(128);
        self.let_info.shrink_to(128);
    }

    // Reuse the analysis allocation through the process!
    pub fn clear(&mut self) {
        self.info.clear();
        self.function_info.clear();
        self.call_info.clear();
        self.self_tail_calls.clear();
        self.assigned.clear();
        self.let_info.clear();
        self.scope.clear_all();
    }

    pub fn identifier_info(&self) -> &FxHashMap<SyntaxObjectId, SemanticInformation> {
        &self.info
    }

    pub fn syntax_object_ids_to_identifiers<'a>(
        &self,
        exprs: &'a [ExprKind],
        ids: &'a mut HashMap<SyntaxObjectId, Option<InternedString>>,
    ) -> &'a mut HashMap<SyntaxObjectId, Option<InternedString>> {
        let mut identifier_finder = IdentifierFinder { ids };

        for expr in exprs.iter() {
            identifier_finder.visit(expr);
        }

        identifier_finder.ids
    }

    pub fn fresh_from_exprs(&mut self, exprs: &[ExprKind]) {
        self.clear();

        #[cfg(feature = "profiling")]
        let now = crate::time::Instant::now();

        self.run(exprs);

        #[cfg(feature = "profiling")]
        log::debug!(target: "pipeline_time", "Analysis time: {:?}", now.elapsed());
    }

    pub fn from_exprs(exprs: &[ExprKind]) -> Self {
        // let mut analysis = Analysis::default();

        let mut analysis = Analysis {
            info: HashMap::with_capacity_and_hasher(3584, FxBuildHasher::default()),
            function_info: HashMap::with_capacity_and_hasher(128, FxBuildHasher::default()),
            call_info: HashMap::with_capacity_and_hasher(128, FxBuildHasher::default()),
            let_info: HashMap::with_capacity_and_hasher(128, FxBuildHasher::default()),
            scope: ScopeMap::default(),
            self_tail_calls: Vec::new(),
            assigned: FxHashSet::default(),
        };

        analysis.run(exprs);
        analysis
    }

    fn propagate_mutated_and_captured(&mut self) -> bool {
        let mutated_and_captured_vars = self
            .function_info
            .values()
            .flat_map(|x| x.captured_vars.iter().map(|x| &x.1))
            .chain(self.let_info.values().flat_map(|x| x.arguments.values()))
            .filter(|x| x.captured && x.mutated)
            .map(|x| x.id)
            .collect::<FxHashSet<_>>();

        let mut changed = false;

        for value in self.function_info.values_mut() {
            for (_, x) in value
                .captured_vars
                .iter_mut()
                .chain(value.arguments.iter_mut())
            {
                if mutated_and_captured_vars.contains(&x.id) {
                    changed = changed || !(x.mutated && x.captured);
                    x.mutated = true;
                    x.captured = true;
                }
            }
        }

        changed
    }

    pub fn populate_captures_twice(&mut self, exprs: &[ExprKind]) {
        self.propagate_mutated_and_captured();

        self.run(exprs);

        self.propagate_mutated_and_captured();

        self.run(exprs);
    }

    pub fn populate_captures(&mut self, exprs: &[ExprKind]) {
        self.propagate_mutated_and_captured();

        self.run(exprs);
    }

    pub fn resolve_alias(&self, mut id: SyntaxObjectId) -> Option<SyntaxObjectId> {
        while let Some(next) = self
            .info
            .get(&id)
            .and_then(|x| x.aliases_to)
            .and_then(|x| self.info.get(&x))
            .and_then(|x| x.refers_to)
        {
            id = next;
        }

        Some(id)
    }

    pub fn resolve_reference(&self, mut id: SyntaxObjectId) -> SyntaxObjectId {
        while let Some(next) = self.info.get(&id).and_then(|x| x.refers_to) {
            id = next;
        }

        id
    }

    pub fn visit_top_level_define_function_without_body(
        &mut self,
        define: &crate::parser::ast::Define,
    ) {
        let Some(name) = define.name.atom_identifier() else {
            return;
        };

        let mut semantic_info = SemanticInformation::new(
            IdentifierStatus::Global,
            1,
            define.name.atom_syntax_object().unwrap().span,
        );

        if is_a_builtin_definition(define) {
            semantic_info.mark_builtin();
        }

        semantic_info.from_builtin_module = is_a_builtin_module_get(define);
        semantic_info.builtin_name = builtin_module_get_name(define);

        if is_a_require_definition(define) {
            semantic_info.mark_required();
        }

        // If this variable name is already in scope, we should mark that this variable
        // shadows the previous id
        if let Some(shadowed_var) = self.scope.get(name) {
            semantic_info = semantic_info.shadows(shadowed_var.id)
        }

        // log::trace!("Defining global: {:?}", define.name);
        // println!("Defining global: {}", define.name);
        define_var(&mut self.scope, define);

        self.insert(define.name.atom_syntax_object().unwrap(), semantic_info);
    }

    // TODO: This needs to just take an iterator?
    pub fn run_with_scope(&mut self, exprs: &[ExprKind], clear_scope: bool) {
        if clear_scope {
            self.scope.clear_all();
        }

        // TODO: Functions should be globally resolvable but top level identifiers cannot be used before they are defined
        // The way this is implemented right now doesn't respect that
        for expr in exprs.iter() {
            if let ExprKind::Define(define) = expr {
                if define.body.lambda_function().is_some() {
                    self.visit_top_level_define_function_without_body(define);
                }
            }

            if let ExprKind::Begin(b) = expr {
                for expr in &b.exprs {
                    if let ExprKind::Define(define) = expr {
                        if define.body.lambda_function().is_some() {
                            self.visit_top_level_define_function_without_body(define);
                        }
                    }
                }
            }
        }

        // log::info!("Analysis Count: {}", expr_count);

        for expr in exprs {
            let mut pass = AnalysisPass::new(self);

            match expr {
                ExprKind::Define(define) => {
                    if define.body.lambda_function().is_some() {
                        // Since we're at the top level, care should be taken to actually
                        // refer to the defining context correctly
                        pass.defining_context = define.name_id();
                        pass.defining_context_depth = 0;
                        // Continue with the rest of the body here
                        pass.visit(&define.body);
                        pass.defining_context = None;
                    } else {
                        pass.visit_top_level_define_value_without_body(define);
                        pass.visit(&define.body);
                    }
                }
                ExprKind::Begin(b) => {
                    for expr in &b.exprs {
                        if let ExprKind::Define(define) = expr {
                            if define.body.lambda_function().is_some() {
                                // Since we're at the top level, care should be taken to actually
                                // refer to the defining context correctly
                                pass.defining_context = define.name_id();
                                pass.defining_context_depth = 0;
                                // Continue with the rest of the body here
                                pass.visit(&define.body);
                                pass.defining_context = None;
                            } else {
                                pass.visit_top_level_define_value_without_body(define);
                                pass.visit(&define.body);
                            }
                        } else {
                            pass.visit(expr);
                        }
                    }
                }
                _ => {
                    pass.visit(expr);
                }
            }
        }

        // A function that is assigned can be another function by the time
        // it calls itself, so the call has to look the function up. The
        // `set!` can come after the call, so this waits for the whole program.
        for (call, function) in &self.self_tail_calls {
            if self.assigned.contains(function) {
                if let Some(call) = self.call_info.get_mut(call) {
                    call.kind = CallKind::TailCall;
                }
            }
        }
    }

    pub fn run(&mut self, exprs: &[ExprKind]) {
        self.run_with_scope(exprs, true)
    }

    pub fn get_function_info(&self, function: &LambdaFunction) -> Option<&FunctionInformation> {
        self.function_info.get(&function.syntax_object_id)
    }

    pub fn insert(&mut self, object: &SyntaxObject, metadata: SemanticInformation) {
        self.info.insert(object.syntax_object_id, metadata);

        // match self.info.entry(object.syntax_object_id) {
        //     hash_map::Entry::Occupied(m) => {
        //         *m.into_mut() = metadata;
        //     }
        //     hash_map::Entry::Vacant(e) => {
        //         e.insert(metadata);
        //     }
        // }

        // if let Some(existing_metadata) = self.info.get_mut(&object.syntax_object_id) {
        //     *existing_metadata = metadata;
        // } else {
        //     self.info.insert(object.syntax_object_id, metadata);
        // }
    }

    #[inline(always)]
    pub fn update_with(&mut self, object: &SyntaxObject, metadata: SemanticInformation) {
        let existing = self.info.get_mut(&object.syntax_object_id).unwrap();
        existing.kind = metadata.kind;
        existing.set_bang = existing.set_bang || metadata.set_bang;
        existing.shadows = metadata.shadows;
        existing.depth = metadata.depth;
        existing.usage_count = metadata.usage_count;
        existing.aliases_to = metadata.aliases_to;
        existing.refers_to = metadata.refers_to;
        existing.builtin = metadata.builtin;
        existing.captured_from_enclosing = metadata.captured_from_enclosing;
        existing.heap_offset = metadata.heap_offset;
        existing.read_heap_offset = metadata.read_heap_offset;
        existing.is_required_identifier = metadata.is_required_identifier;
        existing.from_builtin_module = metadata.from_builtin_module;
        existing.builtin_name = metadata.builtin_name;
    }

    pub fn get(&self, object: &SyntaxObject) -> Option<&SemanticInformation> {
        self.info.get(&object.syntax_object_id)
    }

    pub fn get_mut(&mut self, id: &SyntaxObjectId) -> Option<&mut SemanticInformation> {
        self.info.get_mut(id)
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ScopeInfo {
    /// The ID of the variable, this is globally unique
    pub id: SyntaxObjectId,
    /// Whether or not this variable is captured by a scope
    /// TODO: This needs to actually just mark the depth at which variable was captured, or something to signify
    /// if a specific scope actually _uses_ the variable
    pub captured: bool,
    /// How many times has this variable been referenced
    pub usage_count: usize,
    /// Last touched by this ID
    pub last_used: Option<SyntaxObjectId>,
    /// Represents the position on the stack that this variable
    /// should live at during the execution of the program
    pub stack_offset: Option<u16>,
    /// Does this variable escape its scope? As in, does the value outlive the scope
    /// that it was defined in
    pub escapes: bool,
    /// If this is a captured var, the capture index
    pub capture_offset: Option<u16>,
    /// Was this var captured from the stack or from an enclosing function
    pub captured_from_enclosing: bool,
    /// Was this var mutated?
    pub mutated: bool,
    /// Heap offset
    pub heap_offset: Option<u16>,
    pub read_capture_offset: Option<u16>,
    pub read_heap_offset: Option<u16>,
    pub parent_heap_offset: Option<u16>,
    pub local_heap_offset: Option<u16>,
    pub depth: Option<u16>,
}

impl ScopeInfo {
    pub fn new(id: SyntaxObjectId) -> Self {
        Self {
            id,
            captured: false,
            usage_count: 0,
            last_used: None,
            stack_offset: None,
            escapes: false,
            capture_offset: None,
            captured_from_enclosing: false,
            mutated: false,
            heap_offset: None,
            read_capture_offset: None,
            read_heap_offset: None,
            parent_heap_offset: None,
            local_heap_offset: None,
            depth: None,
        }
    }

    pub fn new_top_level(id: SyntaxObjectId) -> Self {
        Self {
            id,
            captured: false,
            usage_count: 0,
            last_used: None,
            stack_offset: None,
            escapes: false,
            capture_offset: None,
            captured_from_enclosing: false,
            mutated: false,
            heap_offset: None,
            read_capture_offset: None,
            read_heap_offset: None,
            parent_heap_offset: None,
            local_heap_offset: None,
            depth: Some(1),
        }
    }

    pub fn new_local(id: SyntaxObjectId, offset: usize, depth: u16) -> Self {
        Self {
            id,
            captured: false,
            usage_count: 0,
            last_used: None,
            stack_offset: Some(offset as _),
            escapes: false,
            capture_offset: None,
            captured_from_enclosing: false,
            mutated: false,
            heap_offset: None,
            read_capture_offset: None,
            read_heap_offset: None,
            parent_heap_offset: None,
            local_heap_offset: None,
            depth: Some(depth),
        }
    }

    pub fn new_heap_allocated_var(
        id: SyntaxObjectId,
        stack_offset: usize,
        heap_offset: usize,
        depth: u16,
    ) -> Self {
        Self {
            id,
            captured: true,
            usage_count: 0,
            last_used: None,
            stack_offset: Some(stack_offset as _),
            escapes: false,
            capture_offset: None,
            captured_from_enclosing: false,
            mutated: true,
            heap_offset: Some(heap_offset as _),
            read_capture_offset: None,
            read_heap_offset: Some(heap_offset as _),
            parent_heap_offset: None,
            local_heap_offset: None,
            depth: Some(depth),
        }
    }
}

struct AnalysisPass<'a> {
    info: &'a mut Analysis,
    captures: ScopeMap<InternedString, ScopeInfo, FxBuildHasher>,
    tail_call_eligible: bool,
    escape_analysis: bool,
    defining_context: Option<SyntaxObjectId>,
    // TODO: This should give us the depth (how many things we need to roll back)
    defining_context_depth: usize,
    stack_offset: usize,
    function_context: Option<u32>,
    contains_lambda_func: bool,

    // TODO: Have these all re-use some memory
    vars_used: smallvec::SmallVec<[InternedString; 24]>,
    // ids_referenced_in_tail_position: HashSet<SyntaxObjectId>,
}

fn define_var(
    scope: &mut ScopeMap<InternedString, ScopeInfo, FxBuildHasher>,
    define: &crate::parser::ast::Define,
) {
    let id = define.name.atom_syntax_object().unwrap();
    scope.define(
        *id.ty.identifier().unwrap(),
        ScopeInfo::new_top_level(id.syntax_object_id),
    );
}

impl<'a> AnalysisPass<'a> {
    pub fn new(info: &'a mut Analysis) -> Self {
        AnalysisPass {
            info,
            captures: ScopeMap::default(),
            tail_call_eligible: false,
            escape_analysis: false,
            defining_context: None,
            defining_context_depth: 0,
            stack_offset: 0,
            function_context: None,
            contains_lambda_func: false,
            vars_used: SmallVec::new(),
            // ids_referenced_in_tail_position: HashSet::new(),
        }
    }
}

impl<'a> AnalysisPass<'a> {
    fn get_captured_vars(
        &self,
        let_level_bindings: &[&InternedString],
    ) -> SmallVec<[(InternedString, ScopeInfo); 4]> {
        // log::info!("{}", self.info.scope.iter_without_bottom().count());
        // log::info!("{}", self.info.scope.iter_top().count());

        // TODO: Build an index against captured variables, so that
        // we don't have to iterate over everything in order to find
        // the captured variables.
        self.info
            .scope
            .iter_without_bottom()
            .filter(|x| x.1.captured)
            .filter(|x| !let_level_bindings.contains(&x.0))
            .map(|x| (x.0.clone(), x.1.clone()))
            .collect()
    }

    fn visit_top_level_define_value_without_body(&mut self, define: &crate::parser::ast::Define) {
        let (Some(name), Some(name_syntax_object)) = (
            define.name.atom_identifier(),
            define.name.atom_syntax_object(),
        ) else {
            return;
        };

        let mut semantic_info =
            SemanticInformation::new(IdentifierStatus::Global, 1, name_syntax_object.span);

        // If this variable name is already in scope, we should mark that this variable
        // shadows the previous id
        if let Some(shadowed_var) = self.info.scope.get(name) {
            semantic_info = semantic_info.shadows(shadowed_var.id);

            if let Some(existing_analysis) = self.info.info.get_mut(&shadowed_var.id) {
                if existing_analysis.builtin {
                    existing_analysis.is_shadowed = true;
                }
            }
        }

        if is_a_builtin_definition(define) {
            semantic_info.mark_builtin();
        }

        semantic_info.from_builtin_module = is_a_builtin_module_get(define);
        semantic_info.builtin_name = builtin_module_get_name(define);

        if is_a_require_definition(define) {
            semantic_info.mark_required();
        }

        if let Some(aliases) = define.is_an_alias_definition() {
            semantic_info = semantic_info.aliases_to(aliases);
        }

        // println!("Defining global: {}", define.name);
        define_var(&mut self.info.scope, define);

        self.info.insert(name_syntax_object, semantic_info);
    }

    // TODO: I really hate this identifier status if local nonsense
    fn visit_define_without_body(
        &mut self,
        define: &crate::parser::ast::Define,
        identifier_status_if_local: IdentifierStatus,
    ) {
        let (Some(name), Some(atom_syntax_object)) = (
            define.name.atom_identifier(),
            define.name.atom_syntax_object(),
        ) else {
            return;
        };
        let depth = self.info.scope.depth();

        let mut semantic_info = SemanticInformation::new(
            if depth == 1 {
                IdentifierStatus::Global
            } else {
                identifier_status_if_local
            },
            depth as _,
            atom_syntax_object.span,
        );

        if is_a_builtin_definition(define) {
            semantic_info.mark_builtin();
        }

        semantic_info.from_builtin_module = is_a_builtin_module_get(define);
        semantic_info.builtin_name = builtin_module_get_name(define);

        if is_a_require_definition(define) {
            semantic_info.mark_required();
        }

        // If this variable name is already in scope, we should mark that this variable
        // shadows the previous id
        if let Some(shadowed_var) = self.info.scope.get(name) {
            semantic_info = semantic_info.shadows(shadowed_var.id);
        }

        define_var(&mut self.info.scope, define);

        self.info.insert(atom_syntax_object, semantic_info);
    }

    // Visit the function arguments, marking these as defining in our scope
    // and also defaulting them to be local identifiers. This way, in the event of a set!
    // we have something to refer to
    fn visit_func_args(&mut self, lambda_function: &LambdaFunction, depth: usize) {
        let alloc_capture_count = self
            .info
            .function_info
            .get(&lambda_function.syntax_object_id)
            .map(|x| {
                x.captured_vars()
                    .iter()
                    .filter(|(_, x)| x.captured && x.mutated)
                    .count()
            });

        let mut mut_var_offset = 0;

        for (index, arg) in lambda_function.args.iter().enumerate() {
            // The code generator rejects a parameter that is not a name
            let (Some(name), Some(syntax_object)) =
                (arg.atom_identifier(), arg.atom_syntax_object())
            else {
                continue;
            };
            let id = syntax_object.syntax_object_id;

            // TODO: Don't need to do these repeated hash lookups over and over
            // can coalesce this into one at the top of the args
            let heap_alloc = if let Some(info) = self
                .info
                .function_info
                .get(&lambda_function.syntax_object_id)
            {
                if let Some((_, info)) = info.arguments.iter().find(|(x, _)| x == name) {
                    // println!("Found information: {:#?}", info);
                    info.mutated && info.captured
                } else {
                    false
                }
            } else {
                false
            };

            // TODO: clean this up like a lot
            if heap_alloc {
                self.info.scope.define(
                    *name,
                    ScopeInfo::new_heap_allocated_var(
                        id,
                        index,
                        mut_var_offset + alloc_capture_count.unwrap(),
                        self.info.scope.depth() as _,
                    ),
                );

                // Throw in a dummy info so that no matter what, we have something to refer to
                // in the event of a set!
                // Later on in this function this gets updated accordingly
                self.info.insert(
                    arg.atom_syntax_object().unwrap(),
                    SemanticInformation::new(
                        IdentifierStatus::HeapAllocated,
                        depth as _,
                        arg.atom_syntax_object().unwrap().span,
                    ),
                );

                mut_var_offset += 1;
            } else {
                self.info.scope.define(
                    *name,
                    ScopeInfo::new_local(id, index, self.info.scope.depth() as _),
                );

                // Throw in a dummy info so that no matter what, we have something to refer to
                // in the event of a set!
                // Later on in this function this gets updated accordingly
                self.info.insert(
                    arg.atom_syntax_object().unwrap(),
                    SemanticInformation::new(
                        IdentifierStatus::Local,
                        depth as _,
                        arg.atom_syntax_object().unwrap().span,
                    ),
                );
            }
        }
    }

    // fn pop_top_layer(&mut self) -> FxHashMap<InternedString, ScopeInfo> {
    fn pop_top_layer(&mut self) -> SmallVec<[(InternedString, ScopeInfo); 4]> {
        /*
        let arguments = self
            .info
            .scope
            .iter_top()
            .map(|x| (x.0.clone(), x.1.clone()))
            .collect();

        self.info.scope.pop_layer();

        arguments
        */

        self.info.scope.drain_layer()
    }

    fn find_and_mark_captured_arguments(
        &mut self,
        lambda_function: &LambdaFunction,
        captured_vars: &[(InternedString, ScopeInfo)],
        depth: usize,
        arguments: &[(InternedString, ScopeInfo)],
    ) {
        for var in &lambda_function.args {
            // Anything that isn't an identifier is reported later.
            let Some(ident) = var.atom_identifier() else {
                continue;
            };

            let kind = if let Some((_, info)) = captured_vars.iter().find(|x| x.0 == *ident) {
                if info.mutated {
                    IdentifierStatus::HeapAllocated
                } else {
                    IdentifierStatus::Captured
                }
            } else if let Some(info) = self.info.get(var.atom_syntax_object().unwrap()) {
                match info.kind {
                    IdentifierStatus::HeapAllocated => IdentifierStatus::HeapAllocated,
                    _ => IdentifierStatus::Local,
                }
            } else {
                IdentifierStatus::Local
            };

            let mut semantic_info =
                SemanticInformation::new(kind, depth as _, var.atom_syntax_object().unwrap().span);

            // Update the usage count to collect how many times the variable was referenced
            // Inside of the scope in which the variable existed
            // TODO: merge this into one
            let count = arguments
                .iter()
                .find(|x| x.0 == *ident)
                .unwrap()
                .1
                .usage_count;

            // if count == 0 {
            // log::debug!("Found unused argument: {:?}", ident);
            // }

            semantic_info = semantic_info.with_usage_count(count as _);

            // If this variable name is already in scope, we should mark that this variable
            // shadows the previous id
            if let Some(shadowed_var) = self.info.scope.get(ident) {
                semantic_info = semantic_info.shadows(shadowed_var.id)
            }

            self.info
                .update_with(var.atom_syntax_object().unwrap(), semantic_info);
        }
    }

    fn visit_with_tail_call_eligibility(&mut self, expr: &'a ExprKind, state: bool) {
        let eligibility = self.tail_call_eligible;
        self.tail_call_eligible = state;
        self.visit(expr);
        self.tail_call_eligible = eligibility;
    }
}

impl<'a> VisitorMutUnitRef<'a> for AnalysisPass<'a> {
    // TODO: define expressions are not handled by this for stack offset purposes
    fn visit_define(&mut self, define: &'a crate::parser::ast::Define) {
        if matches!(&define.body, ExprKind::LambdaFunction(_)) {
            self.visit_define_without_body(define, IdentifierStatus::Local);

            let define_ctx = self.defining_context.take();

            // Mark defining context
            self.defining_context = define.name_id();
            self.visit_with_tail_call_eligibility(&define.body, false);
            self.defining_context = define_ctx;
        } else {
            // self.visit_define_without_body(define, IdentifierStatus::Local);

            // let define_ctx = self.defining_context.take();

            // Mark defining context
            // self.defining_context = define.name_id();
            self.visit_with_tail_call_eligibility(&define.body, false);
            self.visit_define_without_body(define, IdentifierStatus::Local);
            // self.defining_context = define_ctx;
        }
    }

    // Quoted values are just constants - lets ignore them for now?
    fn visit_quote(&mut self, _quote: &'a crate::parser::ast::Quote) {}

    fn visit_if(&mut self, f: &'a crate::parser::ast::If) {
        // Explicitly disallow a tail call in the test expression
        // There is no way that this could be a tail call

        self.visit_with_tail_call_eligibility(&f.test_expr, false);

        self.visit(&f.then_expr);
        self.visit(&f.else_expr);
    }

    fn visit_list(&mut self, l: &'a List) {
        let eligibility = self.tail_call_eligible;
        let escape = self.escape_analysis;

        // In this case, each of the arguments (including the function itself) are not in the tail position
        // However, the function call _itself_ might be in the tail position, so we save that state
        self.tail_call_eligible = false;

        // Save the spot in the recursion - here we might be in something like this:
        // (lambda (x y)
        //      (+ 10 (let ((z (function-call))) (+ x y z))))
        // In this case the 10 will be on the stack, but will be reset after
        // the function call.
        let stack_offset = self.stack_offset;

        if l.is_empty() {
            return;
        }

        for expr in &l.args[1..] {
            self.escape_analysis = true;

            self.visit(expr);

            self.stack_offset += 1;
        }

        if !l.is_empty() {
            // self.tail_call_eligible = eligibility;
            self.escape_analysis = eligibility;

            if let ExprKind::LambdaFunction(_) = &l.args[0] {
                self.escape_analysis = false;
            }

            self.visit(&l.args[0]);
        }

        self.stack_offset = stack_offset;

        self.tail_call_eligible = eligibility;
        self.escape_analysis = escape;

        // TODO: Come back here on cleanup
        // This just checks that this is actually a real function call and not just an empty list
        // Every actual call site should in fact have a real span, otherwise its a bit of a waste to include
        // that information - it _has_ to at least be calling something
        if !l.is_empty() {
            // Mark the call site - see what happens
            let mut call_site_kind = if eligibility && self.info.scope.depth() > 1 {
                CallKind::TailCall
            } else {
                CallKind::Normal
            };

            if call_site_kind == CallKind::TailCall {
                for arg in &l.args[1..] {
                    let ExprKind::Atom(a) = arg else { continue };

                    let Some(ident) = a.ident() else { continue };

                    let id = a.syn.syntax_object_id;

                    if self.info.scope.get(ident).and_then(|x| x.last_used) == Some(id) {
                        self.info.get_mut(&id).unwrap().last_usage = true;
                    }
                }
            }

            let syntax_object = l.first().and_then(|x| x.atom_syntax_object());

            if let Some(func) = syntax_object {
                let span = func.span;

                // Assuming this information is here, otherwise we'll panic for whatever reason the symbol is missing
                // But this shouldn't happen given that we're checking this _after_ we visit the function
                if let Some(func_info) = self.info.get(func) {
                    // If we've managed to resolve this call site to the definition, then we should be able
                    // to identify if this refers to the correct definition
                    //
                    // From a lambda inside the definition it's a call to another function: the
                    // jump would start the lambda again.
                    if call_site_kind == CallKind::TailCall
                        && self.defining_context_depth == 1
                        && self.defining_context.is_some()
                        && func_info.refers_to == self.defining_context
                    {
                        call_site_kind = CallKind::SelfTailCall(self.defining_context_depth);
                        if let Some(name) = l.first_ident() {
                            self.info.self_tail_calls.push((l.syntax_object_id, *name));
                        }
                    }

                    self.info.call_info.insert(
                        l.syntax_object_id,
                        CallSiteInformation::new(call_site_kind, span),
                    );
                }
            } else {
                self.info.call_info.insert(
                    l.syntax_object_id,
                    CallSiteInformation::new(call_site_kind, l.location),
                );
            }
        }
    }

    // TODO: -> understand stack offset here. Should begins drop everything inside?
    fn visit_begin(&mut self, begin: &'a crate::parser::ast::Begin) {
        // Collect all of the defines inside of the body first
        for expr in &begin.exprs {
            if let ExprKind::Define(define) = expr {
                if define.body.lambda_function().is_some() {
                    self.visit_define_without_body(
                        define,
                        IdentifierStatus::LocallyDefinedFunction,
                    );
                }
            }
        }

        // TODO: Log the fact we have an empty begin body, or figure out what that is
        if begin.exprs.is_empty() {
            // self.stack_offset -= 1;

            return;
        }

        let last = begin.exprs.len() - 1;

        // TODO: Clean up this bad pattern
        let eligibility = self.tail_call_eligible;
        self.tail_call_eligible = false;

        // After that, we can continue with everything but those
        for (index, expr) in begin.exprs.iter().enumerate() {
            if index == last {
                self.tail_call_eligible = eligibility;
            }

            if let ExprKind::Define(define) = expr {
                let define_ctx = self.defining_context.take();
                let old_depth = self.defining_context_depth;
                self.defining_context = define.name_id();
                self.defining_context_depth = 0;

                if define.body.lambda_function().is_some() {
                    // Continue with the rest of the body here
                    self.visit(&define.body);
                } else {
                    self.visit(expr);
                }

                self.defining_context = define_ctx;
                self.defining_context_depth = old_depth;
            } else {
                self.visit(expr);
            }

            self.tail_call_eligible = false;
        }

        // Overall, 1 for the total

        // if !begin.exprs.is_empty() {
        // println!("BUMPTING STACK OFFSET FOR BEGIN");

        // let is_top_level = self.scope.depth() == 1;
        // println!("Bumping stack")

        // if is_top_level {
        // println!("Top level begin bumping stack");
        // }

        // if !is_top_level {
        // println!("BUMPING STACK OFFSET FOR BEGIN");
        // self.stack_offset += 1;
        // } else {
        // println!("Skiping.. top level ");
        // }

        // self.stack_offset += 1;
        // }

        self.tail_call_eligible = eligibility;
    }

    #[allow(dead_code, unused)]
    fn visit_let(&mut self, l: &'a crate::parser::ast::Let) {
        let eligibility = self.tail_call_eligible;
        self.tail_call_eligible = false;

        let mut stack_offset = self.stack_offset;
        let rollback_offset = stack_offset;

        let defining_context = self.defining_context.take();

        for expr in l.expression_arguments() {
            self.visit(expr);
            self.stack_offset += 1;
        }

        self.defining_context = defining_context;

        self.tail_call_eligible = eligibility;

        let is_top_level = self.info.scope.depth() == 1;

        // Inlining doesn't freshen parameter names, so a let can end up nested
        // inside another that binds the same name. Without its own layer, the
        // inner one's cleanup would remove the outer one's binding.
        let shadows_enclosing = l
            .local_bindings()
            .filter_map(|x| x.atom_identifier())
            .any(|name| self.info.scope.contains_key_at_top(name));

        if is_top_level || shadows_enclosing {
            self.info.scope.push_layer();
        }

        let alloc_capture_count = self
            .function_context
            .and_then(|x| self.info.function_info.get(&x))
            .map(|x| {
                x.captured_vars()
                    // .values()
                    .iter()
                    .filter(|(_, x)| x.captured && x.mutated)
                    .count()
            });

        // We don't want to include normal variables when keeping track
        // of the offset
        let mut mutable_var_offset = 0;

        // let let_info = self.info.let_info.get(&l.syntax_object_id);

        for (index, arg) in l.local_bindings().enumerate() {
            // println!("{}", arg);
            // println!("{}", l);

            let (Some(name), Some(syntax_object)) =
                (arg.atom_identifier(), arg.atom_syntax_object())
            else {
                continue;
            };
            let id = syntax_object.syntax_object_id;

            let heap_alloc = if let Some(info) = self.info.let_info.get(&l.syntax_object_id) {
                if let Some(info) = info.arguments.get(name) {
                    info.mutated && info.captured
                } else {
                    false
                }
            } else {
                false
            };

            #[allow(clippy::diverging_sub_expression)]
            if heap_alloc {
                self.info.scope.define(
                    *name,
                    ScopeInfo::new_heap_allocated_var(
                        id,
                        // todo!("Need to include the stack offset here!"),
                        index,
                        mutable_var_offset + alloc_capture_count.unwrap(),
                        self.info.scope.depth() as _,
                    ),
                );

                // Throw in a dummy info so that no matter what, we have something to refer to
                // in the event of a set!
                // Later on in this function this gets updated accordingly
                self.info.insert(
                    arg.atom_syntax_object().unwrap(),
                    SemanticInformation::new(
                        IdentifierStatus::HeapAllocated,
                        self.info.scope.depth() as _,
                        arg.atom_syntax_object().unwrap().span,
                    ),
                );

                mutable_var_offset += 1;
            } else {
                // println!("---------------");
                // println!("Defining: {} @ stack offset: {}", name, stack_offset);
                // println!("Rollback offset: {}", rollback_offset);
                // println!("{}", l);
                // println!("Top Level: {}", is_top_level);

                self.info.scope.define(
                    *name,
                    ScopeInfo::new_local(id, stack_offset, self.info.scope.depth() as _),
                );

                self.info.info.insert(
                    arg.atom_syntax_object().unwrap().syntax_object_id,
                    SemanticInformation::new(
                        IdentifierStatus::LetVar,
                        self.info.scope.depth() as _,
                        arg.atom_syntax_object().unwrap().span,
                    ),
                );
            }

            stack_offset += 1;
        }

        self.visit(&l.body_expr);

        // This is a little silly but I'm not sure why I can't call the default method on the FxHashMap directly
        let mut arguments =
            FxHashMap::with_capacity_and_hasher(l.bindings.len(), FxBuildHasher::default());

        for arg in l.local_bindings() {
            let name = arg.atom_identifier().unwrap();

            // dbg!(self.scope.keys().map(|x| x.resolve()).collect::<Vec<_>>());

            let scoped_info = self.info.scope.remove(name).expect("missing let binding");

            if let Some(id) = &scoped_info.last_used {
                self.info.get_mut(id).unwrap().last_usage = true;
            }

            arguments.insert(*name, scoped_info);
        }

        // for id in arguments.values().filter_map(|x| x.last_used) {
        //     self.info.get_mut(&id).unwrap().last_usage = true;
        // }

        if let hash_map::Entry::Vacant(e) = self.info.let_info.entry(l.syntax_object_id) {
            e.insert(LetInformation::new(
                // self.stack_offset,
                rollback_offset,
                self.function_context,
                arguments,
            ));
        }

        if is_top_level || shadows_enclosing {
            self.info.scope.pop_layer();
        }

        self.stack_offset = rollback_offset;
    }

    fn visit_lambda_function(&mut self, lambda_function: &'a crate::parser::ast::LambdaFunction) {
        let stack_offset_rollback = self.stack_offset;

        // The captures correspond to what variables _this_ scope should decide to capture, and also
        // arbitrarily decide the index for that capture
        self.captures.push_layer();

        // In this case, we've actually already seen this function. This works if we're on the second pass
        // of running this analysis with the same information
        if let Some(function_info) = self
            .info
            .function_info
            .get_mut(&lambda_function.syntax_object_id)
        {
            // TODO: see if this was necessary
            if function_info.escapes {
                self.defining_context = None;
            }

            let vars = &mut function_info.captured_vars;

            // TODO:
            // If this var is both captured and mutated, lets separate it for a different kind
            // of allocation - this way we can actually separately allocate where these go. Since it is possible
            // that a variable is both captured, and mutated by both the closure and the stack, we want to
            // make sure that things that get captured and mutated end up on the heap, and both references
            // point to the same thing

            // Handle the immutable variables being patched in
            {
                // let mut sorted_vars = vars
                //     .iter_mut()
                //     .filter(|x| !x.1.mutated)
                //     .collect::<SmallVec<[_; 8]>>();
                // sorted_vars.sort_by_key(|x| x.1.id);

                // So for now, we sort by id, then map these directly to indices that will live in the
                // corresponding captured closure
                for (index, (key, value)) in vars.iter_mut().filter(|x| !x.1.mutated).enumerate() {
                    // If we've already captured this variable, mark it as being captured from the enclosing environment
                    // TODO: If there is shadowing, this might not work?
                    if let Some(captured_var) = self.captures.get(key) {
                        // TODO: If the key already exists, we need to check if we're shadowing
                        // the variable - I think we can do this by checking what the variable shadows?

                        // Check if this variable shadows another one. If so, we defer to the
                        // notion that this is a fresh variable
                        // if let Some(analysis) = self.captures.contains_key_at_top(key) {
                        if self.captures.depth_of(key).unwrap() > 1 {
                            value.capture_offset = Some(index as _);
                            value.read_capture_offset = Some(index as _);
                            let mut value = value.clone();
                            value.captured_from_enclosing = false;

                            self.captures.define(key.clone(), value);

                            continue;
                        }

                        value.capture_offset = captured_var.read_capture_offset;

                        value.read_capture_offset = Some(index as _);

                        let mut value = value.clone();
                        value.captured_from_enclosing = true;

                        self.captures.define(key.clone(), value)
                    } else {
                        value.capture_offset = Some(index as _);
                        value.read_capture_offset = Some(index as _);
                        let mut value = value.clone();
                        value.captured_from_enclosing = false;

                        self.captures.define(key.clone(), value);
                    }
                }
            }

            {
                // let mut captured_and_mutated = vars
                //     .iter_mut()
                //     .filter(|x| x.1.mutated)
                //     .collect::<SmallVec<[_; 8]>>();
                // captured_and_mutated.sort_by_key(|x| x.1.id);

                for (index, (key, value)) in vars.iter_mut().filter(|x| x.1.mutated).enumerate() {
                    // value.heap_offset = Some(index);

                    // If we've already captured this variable, mark it as being captured from the enclosing environment
                    // TODO: If there is shadowing, this might not work?
                    if self.captures.contains_key(key) {
                        if self.captures.depth_of(key).unwrap() > 1 {
                            value.heap_offset = value.stack_offset;
                            value.read_heap_offset = Some(index as _);

                            value.parent_heap_offset = value.stack_offset;
                            value.local_heap_offset = Some(index as _);

                            let mut value = value.clone();
                            value.captured_from_enclosing = false;

                            self.captures.define(key.clone(), value);

                            continue;
                        }

                        // TODO: If theres weird bugs here, match behavior of the captures from above
                        // i.e. heap offset just patches in the read offset from the parent
                        value.heap_offset = self.captures.get(key).and_then(|x| x.read_heap_offset);

                        // value.read_heap_offset =
                        //     self.captures.get(key).and_then(|x| x.read_heap_offset);

                        value.read_heap_offset = Some(index as _);

                        value.parent_heap_offset =
                            self.captures.get(key).and_then(|x| x.local_heap_offset);

                        value.local_heap_offset = Some(index as _);

                        let mut value = value.clone();
                        value.captured_from_enclosing = true;

                        self.captures.define(key.clone(), value);
                    } else {
                        value.heap_offset = value.stack_offset;
                        value.read_heap_offset = Some(index as _);

                        value.parent_heap_offset = value.stack_offset;
                        value.local_heap_offset = Some(index as _);

                        let mut value = value.clone();
                        value.captured_from_enclosing = false;

                        self.captures.define(key.clone(), value);
                    }
                }
            }
        }

        // We're entering a new scope since we've entered a lambda function
        self.info.scope.push_layer();

        // Keyword and optional parameters are not identifiers until they
        // are expanded. The code generator rejects whatever is left.
        let let_level_bindings: smallvec::SmallVec<[_; 8]> = lambda_function
            .args
            .iter()
            .filter_map(|x| x.atom_identifier())
            .collect();

        let depth = self.info.scope.depth();

        self.visit_func_args(lambda_function, depth);

        self.stack_offset = lambda_function.args.len();

        let function_context = self.function_context.take();
        self.function_context = Some(lambda_function.syntax_object_id);

        self.defining_context_depth += 1;

        // Start an empty set of used vars for this scope
        let mut enclosing_vars_used = core::mem::take(&mut self.vars_used);

        self.contains_lambda_func = false;

        // TODO: Better abstract this pattern - perhaps have the function call be passed in?
        self.visit_with_tail_call_eligibility(&lambda_function.body, true);

        self.contains_lambda_func = true;

        // for var in &self.vars_used {
        //     self.total_vars_used.insert(var.clone());
        // }

        self.defining_context_depth -= 1;

        self.function_context = function_context;

        // TODO: @Matt: 11/3/2022 -> Seems like theres kind of a bad problem here.
        // This map that we're getting is much bigger than expected
        // Perhaps take the diff of the vars before visiting this, and after? Then reset the state after visiting this tree?
        let mut captured_vars = self.get_captured_vars(&let_level_bindings);

        let vars_used = core::mem::take(&mut self.vars_used);
        // Most functions capture nothing, and the sets would cost more than the lookups
        let used: FxHashSet<InternedString> = if captured_vars.is_empty() {
            FxHashSet::default()
        } else {
            vars_used.iter().copied().collect()
        };

        // if !captured_vars.is_empty() {
        //     log::info!(
        //         "Original: {:#?}",
        //         captured_vars
        //             .iter()
        //             .map(|x| x.0.resolve())
        //             .collect::<Vec<_>>()
        //     );
        // }

        // What this function refers to from outside is also used by the
        // function it is in, which has to capture it to pass it on.
        let mut enclosing_used: FxHashSet<InternedString> = if captured_vars.is_empty() {
            FxHashSet::default()
        } else {
            enclosing_vars_used.iter().copied().collect()
        };

        for (var, _) in captured_vars.iter() {
            if used.contains(var) && enclosing_used.insert(*var) {
                enclosing_vars_used.push(*var);
            }
        }
        self.vars_used = enclosing_vars_used;

        let mut seen = FxHashSet::default();

        for (var, info) in captured_vars.iter_mut() {
            if !seen.insert(*var) {
                continue;
            }

            if let Some(value) = self.captures.get(var) {
                info.captured_from_enclosing = value.captured_from_enclosing;
            }
        }

        if log::log_enabled!(log::Level::Trace) {
            log::trace!("Captured variables: {:?}", captured_vars);
        }

        // Get the arguments to get the counts
        // Pop the layer here - now, we check if any of the arguments below actually already exist
        // in scope. If thats the case, we've shadowed and should mark it accordingly.
        let arguments = self.pop_top_layer();

        // Pop off of the captures
        self.captures.pop_layer();

        // Mark the last usage of the variable after the values go out of scope
        // TODO: This should get moved to every tail call -> if its a tail call, mark
        // the last usage of the variables there. That way, all exit points of the function
        // actually get marked

        for id in arguments.iter().filter_map(|x| x.1.last_used) {
            self.info.get_mut(&id).unwrap().last_usage = true;
        }

        // println!("{:#?}", arguments);

        // Using the arguments, mark the vars that have been captured
        self.find_and_mark_captured_arguments(lambda_function, &captured_vars, depth, &arguments);

        // If we've already seen this function, lets not do anything just quite yet
        if let Some(info) = self
            .info
            .function_info
            .get_mut(&lambda_function.syntax_object_id)
        {
            let mut slated_for_removal = SmallVec::<[InternedString; 5]>::new();

            captured_vars.retain(|(x, _)| used.contains(x));

            let still_captured: FxHashSet<InternedString> =
                captured_vars.iter().map(|x| x.0).collect();

            for (var, _) in info.captured_vars.iter() {
                if !still_captured.contains(var) {
                    slated_for_removal.push(*var);
                }
            }

            for var in slated_for_removal {
                let position = info.captured_vars.iter().position(|x| x.0 == var);

                if let Some(position) = position {
                    info.captured_vars.remove(position);
                }
            }

            for (var, value) in captured_vars {
                if let Some((_, scope_info)) = info.captured_vars.iter_mut().find(|x| x.0 == var) {
                    scope_info.captured_from_enclosing = value.captured_from_enclosing;
                    scope_info.heap_offset = value.heap_offset;
                };
            }

            self.stack_offset = stack_offset_rollback;

            return;
        } else {
            // println!("Depth var: {} - {}", depth, self.scope.depth());

            // Capture the information and store it in the semantic analysis for this individual function
            self.info.function_info.insert(
                lambda_function.syntax_object_id,
                FunctionInformation::new(captured_vars, arguments)
                    .escapes(self.escape_analysis)
                    .depth(depth - 1),
            );
        }

        self.stack_offset = stack_offset_rollback;
    }

    fn visit_set(&mut self, s: &'a crate::parser::ast::Set) {
        let name = s.variable.atom_identifier();

        // let id = s.variable.atom_syntax_object().map(|x| x.syntax_object_id);

        if let Some(info) = s
            .variable
            .atom_syntax_object()
            .and_then(|x| self.info.get(x))
        {
            if info.refers_to == self.defining_context {
                self.defining_context = None;
            }
        }

        self.visit_with_tail_call_eligibility(&s.expr, false);

        if let Some(name) = name {
            self.info.assigned.insert(*name);
            // Mark that we've used this
            self.vars_used.push(*name);
            // let mut found: Option<SyntaxObjectId> = None;

            // Gather the id of the variable that is in fact mutated
            if let Some(scope_info) = self.info.scope.get_mut(name) {
                // Bump the usage count
                // TODO Also mark this as mutated
                scope_info.usage_count += 1;

                // found = Some(scope_info.id);
                scope_info.mutated = true;
                let id = scope_info.id;
                // drop(scope_info);

                if let Some(var) = self.info.get_mut(&id) {
                    var.set_bang = true;
                    // scope_info.mutated = true;
                } else {
                    // println!("Unable to find in info: {}", s);
                }
            } else {
                // println!("Unable to find name in scope: {}", name);
            }
        }

        self.visit(&s.variable);
    }

    fn visit_atom(&mut self, a: &'a crate::parser::ast::Atom) {
        let name = a.ident();
        let depth = self.info.scope.depth();
        // Snag the current id of this node - we're gonna want this for later
        let current_id = a.syn.syntax_object_id;

        // TODO: Check if this is actually a constant - if it is, mark it accordingly and lift it out

        if let Some(ident) = name {
            // Mark that we've seen this one
            self.vars_used.push(*ident);

            let current_depth = self.info.scope.depth();
            let root_info = self.info.scope.get_mut(ident);

            // Check if its a global var - otherwise, we want to check if its a free
            // identifier
            if let Some(depth) = root_info.as_ref().and_then(|x| x.depth) {
                if depth == 1 {
                    // Mark the parent as used
                    let global_var = root_info.unwrap();

                    global_var.usage_count += 1;

                    let global_var_id = global_var.id;
                    let definition = self.info.get_mut(&global_var_id).unwrap();
                    definition.usage_count += 1;
                    // A reference under a prelude name is only a builtin when the
                    // global it resolves to is a builtin definition or a value of
                    // any builtin module (what `require-builtin` defines). A
                    // program's own `car`, or a required user module's, is also a
                    // global named `car` and has to stay mutable with `set!`.
                    // This never marks a reference the prelude name check didn't.
                    // Those would go through the `#%prim.` rewriting, which checks
                    // shadowing on the reference and would turn redefined builtins
                    // back into the primitive.
                    let definition_is_builtin = (definition.builtin
                        || definition.from_builtin_module)
                        && crate::steel_vm::primitives::PRELUDE_INTERNED_STRINGS
                            .with(|x| x.contains(ident));

                    let mut semantic_information =
                        SemanticInformation::new(IdentifierStatus::Global, depth as _, a.syn.span)
                            .with_usage_count(1)
                            .refers_to(global_var_id);

                    if definition_is_builtin {
                        semantic_information.mark_builtin()
                    }

                    self.info.insert(&a.syn, semantic_information);

                    return;
                } else if depth as usize == current_depth {
                    // Set it to not be captured if its contained at the top level
                    // self.scope.get_mut(ident).unwrap().captured = false;

                    // let mut_ref = self.info.scope.get_mut(ident).unwrap();
                    let mut_ref = root_info.unwrap();

                    // log::info!("moved up Key at top, depth: {:?}", mut_ref.depth);
                    // Not sure if this is going to be a problem...
                    // Because if its captured at this stage, I think we want it to be marked as captured
                    // TODO:
                    // mut_ref.captured = false;
                    mut_ref.usage_count += 1;

                    // Mark this as last touched by this identifier
                    mut_ref.last_used = Some(current_id);

                    let mut_ref_id = mut_ref.id;
                    let mut_ref_heap_offset = mut_ref.heap_offset;
                    let mut_ref_read_heap_offset = mut_ref.read_heap_offset;
                    let mut_ref_usage_count = mut_ref.usage_count;
                    let mut_ref_captured = mut_ref.captured;
                    let mut_ref_mutated = mut_ref.mutated;
                    let mut_ref_stack_offset = mut_ref.stack_offset;

                    // In the event there is a local define, we want to count the usage here
                    if let Some(local_define) = self.info.get_mut(&mut_ref_id) {
                        local_define.usage_count = mut_ref_usage_count as _;
                    }

                    let mut semantic_info =
                        SemanticInformation::new(IdentifierStatus::Local, depth as _, a.syn.span)
                            .with_usage_count(1)
                            .refers_to(mut_ref_id);

                    if let Some(stack_offset) = mut_ref_stack_offset {
                        semantic_info = semantic_info.with_offset(stack_offset as _);
                    }

                    if mut_ref_captured && mut_ref_mutated {
                        semantic_info.kind = IdentifierStatus::HeapAllocated;
                        semantic_info.heap_offset = mut_ref_heap_offset.map(|x| x as _);
                        semantic_info.read_heap_offset = mut_ref_read_heap_offset.map(|x| x as _);
                    }

                    self.info.insert(&a.syn, semantic_info);

                    return;
                }
            }

            // If this contains a key at the top, then it shouldn't be marked as captured by this scope
            // if self.info.scope.contains_key_at_top(ident) {
            //     // Set it to not be captured if its contained at the top level
            //     // self.scope.get_mut(ident).unwrap().captured = false;

            //     let mut_ref = self.info.scope.get_mut(ident).unwrap();
            //     // let mut_ref = root_info.unwrap();

            //     log::info!("Key at top, depth: {:?}", mut_ref.depth);
            //     // Not sure if this is going to be a problem...
            //     // Because if its captured at this stage, I think we want it to be marked as captured
            //     // TODO:
            //     // mut_ref.captured = false;
            //     mut_ref.usage_count += 1;

            //     // Mark this as last touched by this identifier
            //     mut_ref.last_used = Some(current_id);

            //     let mut_ref_id = mut_ref.id;
            //     let mut_ref_heap_offset = mut_ref.heap_offset;
            //     let mut_ref_read_heap_offset = mut_ref.read_heap_offset;
            //     let mut_ref_usage_count = mut_ref.usage_count;
            //     let mut_ref_captured = mut_ref.captured;
            //     let mut_ref_mutated = mut_ref.mutated;
            //     let mut_ref_stack_offset = mut_ref.stack_offset;

            //     // In the event there is a local define, we want to count the usage here
            //     if let Some(local_define) = self.info.get_mut(&mut_ref_id) {
            //         local_define.usage_count = mut_ref_usage_count as _;
            //     }

            //     let mut semantic_info =
            //         SemanticInformation::new(IdentifierStatus::Local, depth as _, a.syn.span)
            //             .with_usage_count(1)
            //             .refers_to(mut_ref_id);

            //     if let Some(stack_offset) = mut_ref_stack_offset {
            //         semantic_info = semantic_info.with_offset(stack_offset as _);
            //     }

            //     if mut_ref_captured && mut_ref_mutated {
            //         semantic_info.kind = IdentifierStatus::HeapAllocated;
            //         semantic_info.heap_offset = mut_ref_heap_offset.map(|x| x as _);
            //         semantic_info.read_heap_offset = mut_ref_read_heap_offset.map(|x| x as _);
            //     }

            //     self.info.insert(&a.syn, semantic_info);

            //     return;
            // }

            // This is the result of some fancy fancy stuff
            // We are going to do two of these passes to resolve captures, where the first pass does a holistic
            // analysis of captures for each closure. Then we can do a top down analysis
            // which populates the closures with their capture positions, and then when we do analysis the
            // second time, we'll have closure references populated.
            if let Some(captured) = self.captures.get_mut(ident) {
                captured.captured = true;
                captured.usage_count += 1;

                // TODO: Make sure we want to mark this identifier as last used
                captured.last_used = Some(current_id);

                let mut identifier_status = if captured.mutated {
                    IdentifierStatus::HeapAllocated
                } else if let Some(info) = self.info.get(&a.syn) {
                    if info.kind == IdentifierStatus::HeapAllocated {
                        IdentifierStatus::HeapAllocated
                    } else {
                        IdentifierStatus::Captured
                    }
                } else {
                    IdentifierStatus::Captured
                };

                // We also want to mark the current var thats actually in scope as last used as well
                if let Some(in_scope) = self.info.scope.get_mut(ident) {
                    in_scope.last_used = Some(current_id);
                    in_scope.captured = true;
                }

                if let Some(local_define) = self.info.get_mut(&captured.id) {
                    local_define.usage_count = captured.usage_count as _;

                    // If this _is_ in fact a locally defined function, we don't want to capture it
                    // This is something that is going to get lifted to the top environment anyway
                    if local_define.kind == IdentifierStatus::LocallyDefinedFunction {
                        captured.captured = false;

                        identifier_status = IdentifierStatus::LocallyDefinedFunction;
                    }
                }

                let mut semantic_info =
                    SemanticInformation::new(identifier_status, depth as _, a.syn.span)
                        .with_usage_count(1)
                        .refers_to(captured.id);

                // TODO: Merge the behavior of all of these separate cases into one
                semantic_info.with_captured_from_enclosing(captured.captured_from_enclosing);

                // If we're getting captured and mutated, then we should be fine to do these checks
                // exclusively
                if let Some(capture_offset) = captured.read_capture_offset {
                    semantic_info = semantic_info.with_read_capture_offset(capture_offset as _);
                    semantic_info =
                        semantic_info.with_capture_index(captured.capture_offset.unwrap() as _);
                }

                if let Some(heap_offset) = captured.read_heap_offset {
                    semantic_info = semantic_info.with_read_heap_offset(heap_offset as _);
                }

                if let Some(heap_offset) = captured.heap_offset {
                    semantic_info = semantic_info.with_heap_offset(heap_offset as _);
                }

                self.info.insert(&a.syn, semantic_info);

                return;
            }

            // Otherwise, go ahead and mark it as captured if we can find a reference to it
            // TODO: @Matt - There is an opportunity here to also check extra information. If the
            // variables exists in the local scope - i.e, the var has been patched in via a closure,
            // we could 1. do closure conversion on it via rewriting, or could 2. automatically
            // patch those vars in
            if let Some(is_captured) = root_info {
                is_captured.captured = true;
                is_captured.usage_count += 1;

                // TODO: Make sure we want to mark this identifier as last used
                is_captured.last_used = Some(current_id);

                // drop(is_captured);

                let is_captured_id = is_captured.id;
                let is_captured_stack_offset = is_captured.stack_offset;
                let is_captured_usage_count = is_captured.usage_count;

                // drop(is_captured);

                let mut identifier_status = IdentifierStatus::Captured;

                if let Some(local_define) = self.info.get_mut(&is_captured_id) {
                    local_define.usage_count = is_captured_usage_count as _;

                    // If this _is_ in fact a locally defined function, we don't want to capture it
                    // This is something that is going to get lifted to the top environment anyway
                    if local_define.kind == IdentifierStatus::LocallyDefinedFunction {
                        identifier_status = IdentifierStatus::LocallyDefinedFunction;
                    }
                }

                let mut semantic_info =
                    SemanticInformation::new(identifier_status, depth as _, a.syn.span)
                        .with_usage_count(1)
                        .refers_to(is_captured_id);

                if let Some(stack_offset) = is_captured_stack_offset {
                    semantic_info = semantic_info.with_offset(stack_offset as _);
                }

                self.info.insert(&a.syn, semantic_info);

                return;
            }

            // TODO: Check if we've already marked it as free - also count its usage!

            if let Some(analysis) = self.info.info.get_mut(&a.syn.syntax_object_id) {
                analysis.usage_count += 1;
            } else {
                let mut semantic_info =
                    SemanticInformation::new(IdentifierStatus::Free, depth as _, a.syn.span);

                // TODO: We _really_ should be providing the built-ins in a better way thats not
                // passing around a thread local
                // if crate::steel_vm::primitives::PRELUDE_MODULE.with(|x| x.contains(ident.resolve()))
                if crate::steel_vm::primitives::PRELUDE_INTERNED_STRINGS.with(|x| x.contains(ident))
                {
                    semantic_info.mark_builtin();
                    semantic_info.kind = IdentifierStatus::Global
                }

                // Otherwise, we've hit a free variable at this point
                // TODO: WE don't need to do this?
                self.info.info.insert(a.syn.syntax_object_id, semantic_info);
            }
        }
    }

    fn visit_vector(&mut self, _: &'a steel_parser::ast::Vector) {}
}

impl<'a> VisitorMutUnitRef<'a> for Analysis {
    fn visit_atom(&mut self, a: &'a crate::parser::ast::Atom) {
        if log::log_enabled!(log::Level::Trace) {
            log::trace!(
                "Id: {:?}, Atom: {:?}, Semantic Information: {:?}",
                a.syn.syntax_object_id,
                a.syn.ty,
                self.get(&a.syn)
            );
        }
    }

    fn visit_lambda_function(&mut self, lambda_function: &'a crate::parser::ast::LambdaFunction) {
        for arg in &lambda_function.args {
            if let Some(arg) = arg.atom_syntax_object() {
                if log::log_enabled!(log::Level::Trace) {
                    log::trace!(
                        "Id: {:?}, Atom in function argument: {:?}, Semantic Information: {:?}",
                        arg.syntax_object_id,
                        arg.ty,
                        self.get(arg)
                    );
                }
            }
        }

        self.visit(&lambda_function.body);
    }
}

pub fn query_top_level_define_on_condition<A: AsRef<str>>(
    exprs: &[ExprKind],
    name: A,
    mut func: impl FnMut(&str, &str) -> bool,
) -> Option<&crate::parser::ast::Define> {
    let mut found_defines = Vec::new();
    for expr in exprs {
        match expr {
            ExprKind::Define(d) => match d.name.atom_identifier() {
                Some(n) if func(name.as_ref(), n.resolve()) => found_defines.push(d.as_ref()),
                _ => {}
            },

            ExprKind::Begin(b) => {
                for expr in b.exprs.iter() {
                    if let ExprKind::Define(d) = expr {
                        match d.name.atom_identifier() {
                            Some(n) if func(name.as_ref(), n.resolve()) => {
                                found_defines.push(d.as_ref())
                            }
                            _ => {}
                        }
                    }
                }
            }

            _ => {}
        }
    }

    if found_defines.len() > 1 {
        log::debug!(
            "Multiple defines found, unable to find one unique value to associate with a name"
        );
        return None;
    }

    if found_defines.len() == 1 {
        return found_defines.into_iter().next();
    }

    None
}

pub fn query_top_level_define<A: AsRef<str>>(
    exprs: &[ExprKind],
    name: A,
) -> Option<&crate::parser::ast::Define> {
    let mut found_defines = Vec::new();
    for expr in exprs {
        match expr {
            ExprKind::Define(d) => match d.name.atom_identifier() {
                Some(n) if name.as_ref() == n.resolve() => found_defines.push(d.as_ref()),
                _ => {}
            },

            ExprKind::Begin(b) => {
                for expr in b.exprs.iter() {
                    if let ExprKind::Define(d) = expr {
                        match d.name.atom_identifier() {
                            Some(n) if name.as_ref() == n.resolve() => {
                                found_defines.push(d.as_ref())
                            }
                            _ => {}
                        }
                    }
                }
            }

            _ => {}
        }
    }

    if found_defines.len() > 1 {
        log::debug!(
            "Multiple defines found, unable to find one unique value to associate with a name"
        );
        return found_defines.into_iter().last();
    }

    if found_defines.len() == 1 {
        return found_defines.into_iter().next();
    }

    None
}

pub struct FindCallSiteById<'a, F> {
    id: SyntaxObjectId,
    analysis: &'a Analysis,
    func: F,
    modified: bool,
}

impl<'a, F> FindCallSiteById<'a, F> {
    pub fn _new(id: SyntaxObjectId, analysis: &'a Analysis, func: F) -> Self {
        Self {
            id,
            analysis,
            func,
            modified: false,
        }
    }

    // TODO: clean this up a bit
    pub fn is_required_call_site(&self, l: &List) -> bool {
        if let Some(refers_to) = l
            .args
            .first()
            .and_then(|x| x.atom_syntax_object())
            .and_then(|x| self.analysis.get(x))
            .and_then(|x| x.refers_to)
        {
            refers_to == self.id
        } else {
            false
        }
    }
}

impl<'a, F> VisitorMutRefUnit for FindCallSiteById<'a, F>
where
    F: FnMut(&Analysis, &mut List) -> bool,
{
    fn visit_list(&mut self, l: &mut List) {
        // Go downward and visit each of the arguments (including the function call)
        for arg in &mut l.args {
            self.visit(arg);
        }

        // If we're a match, call the function
        if self.is_required_call_site(l) {
            self.modified |= (self.func)(self.analysis, l)
        }
    }
}

struct FindUsages<'a, F> {
    id: SyntaxObjectId,
    analysis: &'a Analysis,
    func: F,
    modified: bool,
}

impl<'a, F> FindUsages<'a, F> {
    pub fn new(id: SyntaxObjectId, analysis: &'a Analysis, func: F) -> Self {
        Self {
            id,
            analysis,
            func,
            modified: false,
        }
    }
}

impl<'a, F> VisitorMutRefUnit for FindUsages<'a, F>
where
    F: FnMut(&Analysis, &mut crate::parser::ast::Atom) -> bool,
{
    fn visit_atom(&mut self, a: &mut Atom) {
        if let Some(refers_to) = self.analysis.get(&a.syn).and_then(|x| x.refers_to) {
            if refers_to == self.id {
                self.modified |= (self.func)(self.analysis, a)
            }
        }
    }
}

struct FindCallSitesManyMut<'a, F> {
    analysis: &'a mut Analysis,
    sets: HashSet<InternedString>,
    func: F,
}

impl<'a, F> VisitorMutRefUnit for FindCallSitesManyMut<'a, F>
where
    F: FnMut(&mut Analysis, &mut List),
{
    fn visit_list(&mut self, l: &mut List) {
        if let Some(name) = l.first_ident() {
            if let Some(semantic_info) = self.analysis.get(l.args[0].atom_syntax_object().unwrap())
            {
                if semantic_info.kind == IdentifierStatus::Global {
                    if self.sets.contains(name) {
                        (self.func)(self.analysis, l);
                    }
                }
            }

            for arg in &mut l.args[1..] {
                self.visit(arg);
            }

            return;
        }

        for arg in &mut l.args {
            self.visit(arg);
        }
    }

    // TODO: This shouldn't visit at all
    #[inline]
    fn visit_quote(&mut self, _quote: &mut Quote) {}
}

struct FindCallSitesMany<'a, F> {
    analysis: &'a Analysis,
    map: HashMap<InternedString, F>,
    proto_hash: InternedString,
}

impl<'a, F> VisitorMutRefUnit for FindCallSitesMany<'a, F>
where
    F: FnMut(&Analysis, &mut List),
{
    fn visit_list(&mut self, l: &mut List) {
        if let Some(name) = l.first_ident() {
            if *name == self.proto_hash {
                return;
            }

            if let Some(semantic_info) = self.analysis.get(l.args[0].atom_syntax_object().unwrap())
            {
                if semantic_info.kind == IdentifierStatus::Global {
                    if let Some(func) = self.map.get_mut(name) {
                        (func)(self.analysis, l);
                    }
                } else if name.resolve().starts_with("##") {
                    if let Some(func) = self.map.get_mut(name) {
                        (func)(self.analysis, l);
                    }
                }
            }

            for arg in &mut l.args[1..] {
                self.visit(arg);
            }

            return;
        }

        for arg in &mut l.args {
            self.visit(arg);
        }
    }

    // TODO: This shouldn't visit at all
    #[inline]
    fn visit_quote(&mut self, _quote: &mut Quote) {}
}

/// `STEEL_INLINE_FRESH_SNAPSHOTS=0` snapshots each function body before its own
/// callees are inlined into it. On by default.
fn fresh_snapshots_enabled() -> bool {
    crate::config::config().inline_fresh_snapshots
}

/// `STEEL_INLINE_KNOWN_FUNCTION_ARGS=0` stops inlining a function only because a
/// call site hands it a known function for a parameter it calls, and stops
/// substituting such bindings before closure lifting.
fn known_function_args_enabled() -> bool {
    crate::config::config().inline_known_function_args
}

/// Size budget, counting nested lambdas, for inlining a function only because a
/// call site passes a known function for a parameter it calls. Larger than the
/// ordinary budget, since it removes a call through a value on every iteration
/// of the loop inside. `STEEL_INLINE_KNOWN_ARGS_SIZE`.
fn known_function_args_size() -> usize {
    crate::config::config().inline_known_args_size
}

/// Whether `expr` names a function whose identity is fixed for the whole
/// program, meaning a primitive or a global defined as a lambda that is never
/// `set!`.
fn is_known_function(expr: &ExprKind, known: &FxHashSet<InternedString>) -> bool {
    expr.atom_identifier()
        .is_some_and(|name| name.resolve().starts_with("#%prim.") || known.contains(name))
}

/// Top level defines whose value is a lambda and whose name is never `set!`.
fn collect_known_functions<'a>(
    exprs: impl Iterator<Item = &'a ExprKind>,
    assigned: &FxHashSet<InternedString>,
    known: &mut FxHashSet<InternedString>,
) {
    for expr in exprs {
        match expr {
            ExprKind::Begin(b) => collect_known_functions(b.exprs.iter(), assigned, known),
            ExprKind::Define(d) => {
                if let (Some(name), ExprKind::LambdaFunction(_)) =
                    (d.name.atom_identifier(), &d.body)
                {
                    if !assigned.contains(name) {
                        known.insert(*name);
                    }
                }
            }
            _ => {}
        }
    }
}

/// What `known_functions` reads from a compiled module, kept with the module
/// so that each compile doesn't walk every module's code again.
#[derive(Debug, Default)]
pub(crate) struct ModuleFunctions {
    set_targets: FxHashSet<InternedString>,
    // Top level defines whose value is a lambda, assigned or not
    functions: FxHashSet<InternedString>,
}

impl ModuleFunctions {
    pub(crate) fn of(ast: Option<&ExprKind>) -> Self {
        let mut facts = ModuleFunctions::default();
        if let Some(ast) = ast {
            CollectSetTargets {
                targets: &mut facts.set_targets,
            }
            .visit(ast);
            collect_known_functions(
                std::iter::once(ast),
                &FxHashSet::default(),
                &mut facts.functions,
            );
        }
        facts
    }
}

/// `collect_known_functions` over the program and every compiled module, with
/// the modules' own `set!` targets excluded as well as the program's.
fn known_functions(
    exprs: &[ExprKind],
    assigned: &FxHashSet<InternedString>,
    module_map: &crate::HashMap<PathBuf, CompiledModule>,
) -> FxHashSet<InternedString> {
    let mut assigned = assigned.clone();
    for module in module_map.values() {
        assigned.extend(module.compiled_functions().set_targets.iter().copied());
    }

    let mut known = FxHashSet::default();
    collect_known_functions(exprs.iter(), &assigned, &mut known);
    for module in module_map.values() {
        known.extend(
            module
                .compiled_functions()
                .functions
                .iter()
                .filter(|name| !assigned.contains(*name))
                .copied(),
        );
    }
    known
}

/// `STEEL_RESOLVE_FUNCTION_ALIASES=0` leaves `(define a b)` references alone.
fn function_alias_resolution_enabled() -> bool {
    crate::config::config().resolve_function_aliases
}

fn collect_aliases<'a>(
    exprs: impl Iterator<Item = &'a ExprKind>,
    assigned: &FxHashSet<InternedString>,
    aliases: &mut FxHashMap<InternedString, InternedString>,
) {
    for expr in exprs {
        match expr {
            ExprKind::Begin(b) => collect_aliases(b.exprs.iter(), assigned, aliases),
            ExprKind::Define(d) => {
                if let (Some(name), Some(target)) =
                    (d.name.atom_identifier(), d.body.atom_identifier())
                {
                    if !assigned.contains(name) && name != target {
                        aliases.insert(*name, *target);
                    }
                }
            }
            _ => {}
        }
    }
}

/// Rewrites global references to an alias into references to what it names.
/// See `resolve_function_aliases`.
struct RewriteAliasReferences<'a> {
    analysis: &'a Analysis,
    map: &'a FxHashMap<InternedString, InternedString>,
    changed: bool,
}

impl<'a> VisitorMutRefUnit for RewriteAliasReferences<'a> {
    fn visit_define(&mut self, define: &mut Define) {
        // The alias's own definition stays, so `provide` still finds it.
        self.visit(&mut define.body);
    }

    fn visit_atom(&mut self, a: &mut Atom) {
        let Some(ident) = a.ident().copied() else {
            return;
        };
        let Some(target) = self.map.get(&ident) else {
            return;
        };
        let is_global = self
            .analysis
            .get(&a.syn)
            .is_some_and(|info| info.kind == IdentifierStatus::Global);
        if is_global {
            *a.ident_mut().unwrap() = *target;
            self.changed = true;
        }
    }

    fn visit_quote(&mut self, _: &mut Quote) {}
}

/// Which of a lambda's parameters its body calls, including inside nested
/// lambdas, and the size of the body counting those nested lambdas, which the
/// ordinary estimate leaves out.
struct CalledParams {
    params: Vec<InternedString>,
    called: Vec<bool>,
    size: usize,
}

impl CalledParams {
    fn of(l: &LambdaFunction) -> Self {
        let mut this = CalledParams {
            params: l
                .args
                .iter()
                .map(|a| a.atom_identifier().copied().unwrap_or_else(|| "".into()))
                .collect(),
            called: vec![false; l.args.len()],
            size: 0,
        };
        this.visit(&l.body);
        this
    }
}

impl<'a> VisitorMutUnitRef<'a> for CalledParams {
    fn visit(&mut self, expr: &'a ExprKind) {
        crate::compiler::passes::with_stack(|| {
            self.size = self.size.saturating_add(1);
            match expr {
                ExprKind::If(f) => self.visit_if(f),
                ExprKind::Define(d) => self.visit_define(d),
                ExprKind::LambdaFunction(l) => {
                    crate::compiler::passes::with_stack(|| self.visit_lambda_function(l))
                }
                ExprKind::Begin(b) => self.visit_begin(b),
                ExprKind::Return(r) => self.visit_return(r),
                ExprKind::Quote(_) => {}
                ExprKind::Macro(m) => self.visit_macro(m),
                ExprKind::Atom(a) => self.visit_atom(a),
                ExprKind::List(l) => self.visit_list(l),
                ExprKind::SyntaxRules(s) => self.visit_syntax_rules(s),
                ExprKind::Set(s) => self.visit_set(s),
                ExprKind::Require(r) => self.visit_require(r),
                ExprKind::Let(l) => self.visit_let(l),
                ExprKind::Vector(v) => self.visit_vector(v),
            }
        })
    }

    fn visit_list(&mut self, l: &'a List) {
        if let Some(head) = l.first_ident() {
            if let Some(i) = self.params.iter().position(|p| p == head) {
                self.called[i] = true;
            }
        }
        for expr in &l.args {
            self.visit(expr);
        }
    }
}

/// Gives every binder inside a copied lambda (its parameters, nested lambda
/// parameters, let bindings, internal defines) a fresh name, and renames the
/// references to match. Closure lifting finds a local loop's call sites by the
/// loop's local name across the whole program, so two copies of the same body
/// inlined into different functions must not share those names. Binders are
/// already unique within one function by this point, so renaming by name is
/// enough.
/// Gives the parts of an inlined copy that have no place in any source, like
/// the code a compiler pass wrote, the place of the call the copy replaces. An
/// error raised there, or a lookup of the calling span, then points at that
/// call.
fn anchor_to_call_site(copy: &mut LambdaFunction, call: &List) {
    let span = call
        .args
        .first()
        .and_then(|operator| operator.atom_syntax_object())
        .map(|syn| syn.span)
        .filter(|span| span.source_id.is_some());
    if let Some(span) = span {
        AnchorSpans(span).visit_lambda_function(copy);
    }
}

struct AnchorSpans(Span);

impl VisitorMutRefUnit for AnchorSpans {
    fn visit_atom(&mut self, a: &mut Atom) {
        if a.syn.span.source_id.is_none() {
            a.syn.span = self.0;
        }
    }

    fn visit_list(&mut self, l: &mut List) {
        if l.location.source_id.is_none() {
            l.location = self.0;
        }
        for expr in l.args.iter_mut() {
            self.visit(expr);
        }
    }
}

struct FreshenBinders {
    renames: HashMap<InternedString, InternedString>,
}

// Names the boxing pass gives the value a `set!` stores

impl FreshenBinders {
    fn run(l: &mut LambdaFunction) {
        let mut collect = CollectBinders { names: Vec::new() };
        for arg in &l.args {
            if let Some(name) = arg.atom_identifier() {
                collect.names.push(*name);
            }
        }
        collect.visit(&l.body);

        if collect.names.is_empty() {
            return;
        }

        let n = FRESHEN_COUNTER.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        let renames = collect
            .names
            .into_iter()
            .map(|name| (name, format!("{}_k{}", name.resolve(), n).into()))
            .collect();

        let mut this = FreshenBinders { renames };
        for arg in &mut l.args {
            this.visit(arg);
        }
        this.visit(&mut l.body);
    }
}

impl VisitorMutRefUnit for FreshenBinders {
    fn visit_atom(&mut self, a: &mut Atom) {
        if let Some(ident) = a.ident().copied() {
            if let Some(to) = self.renames.get(&ident) {
                *a.ident_mut().unwrap() = *to;
            }
        }
    }

    fn visit_quote(&mut self, _: &mut Quote) {}
}

/// `STEEL_LIFT_DEAD_CAPTURES=0` keeps every captured parameter closure lifting
/// appends, used or not.
fn lift_dead_captures_enabled() -> bool {
    crate::config::config().lift_dead_captures
}

/// Closure lifting appends a parameter for each variable the analysis says a
/// local function captures. That set is only narrowed to what the function
/// uses when it has no nested lambdas, otherwise it is every captured variable
/// in scope, so a loop inlined deep inside closures threads many unused
/// parameters through every iteration.
///
/// This runs once lifting has finished rewriting call sites. A captured
/// parameter is dead when every use of it passes it straight through, in a
/// captured position, to a lifted function whose parameter there is dead too,
/// as with a loop calling itself or mutually recursive local functions. Dead
/// parameters are removed from the definitions and the matching arguments from
/// every call.
fn eliminate_dead_captured_params(
    lifted: &mut [ExprKind],
    exprs: &mut [ExprKind],
    captures: &FxHashMap<InternedString, Vec<InternedString>>,
) {
    struct Info {
        params: Vec<InternedString>,
        start: usize,
    }

    let mut infos: FxHashMap<InternedString, Info> = FxHashMap::default();
    for f in lifted.iter() {
        let ExprKind::Define(d) = f else { continue };
        let (Some(name), ExprKind::LambdaFunction(l)) = (d.name.atom_identifier(), &d.body) else {
            continue;
        };
        let Some(captured) = captures.get(name) else {
            continue;
        };
        let params: Option<Vec<InternedString>> = l
            .args
            .iter()
            .map(|a| a.atom_identifier().copied())
            .collect();
        let Some(params) = params else { continue };
        if l.rest || params.len() < captured.len() {
            continue;
        }
        let start = params.len() - captured.len();
        if params[start..] != captured[..] {
            continue;
        }
        infos.insert(*name, Info { params, start });
    }

    if infos.is_empty() {
        return;
    }

    // `live` holds the captured parameters (f, i) that are used. A dep
    // ((f, i), (g, j)) means f passes its parameter i to g as parameter j, so
    // (f, i) is live when (g, j) is.
    let mut live: FxHashSet<(InternedString, usize)> = FxHashSet::default();
    let mut deps: Vec<((InternedString, usize), (InternedString, usize))> = Vec::new();

    struct Uses<'a> {
        func: InternedString,
        infos: &'a FxHashMap<InternedString, Info>,
        live: &'a mut FxHashSet<(InternedString, usize)>,
        deps: &'a mut Vec<((InternedString, usize), (InternedString, usize))>,
    }

    impl<'a> Uses<'a> {
        fn captured_index(&self, ident: &InternedString) -> Option<usize> {
            let info = &self.infos[&self.func];
            info.params[info.start..]
                .iter()
                .position(|p| p == ident)
                .map(|i| i + info.start)
        }
    }

    impl<'a, 'b> VisitorMutUnitRef<'b> for Uses<'a> {
        fn visit_atom(&mut self, a: &'b Atom) {
            if let Some(ident) = a.ident() {
                if let Some(i) = self.captured_index(ident) {
                    self.live.insert((self.func, i));
                }
            }
        }

        fn visit_quote(&mut self, _: &'b Quote) {}

        fn visit_list(&mut self, l: &'b List) {
            let callee = l
                .first_ident()
                .filter(|g| {
                    self.infos
                        .get(*g)
                        .is_some_and(|info| info.params.len() + 1 == l.args.len())
                })
                .copied();

            match callee {
                Some(g) => {
                    let g_start = self.infos[&g].start;
                    for (i, arg) in l.args.iter().enumerate().skip(1) {
                        let passed = arg
                            .atom_identifier()
                            .and_then(|ident| self.captured_index(ident));
                        match passed {
                            Some(j) if i - 1 >= g_start => {
                                self.deps.push(((self.func, j), (g, i - 1)));
                            }
                            _ => self.visit(arg),
                        }
                    }
                }
                None => {
                    for arg in &l.args {
                        self.visit(arg);
                    }
                }
            }
        }
    }

    for f in lifted.iter() {
        let ExprKind::Define(d) = f else { continue };
        let (Some(name), ExprKind::LambdaFunction(l)) = (d.name.atom_identifier(), &d.body) else {
            continue;
        };
        if !infos.contains_key(name) {
            continue;
        }
        Uses {
            func: *name,
            infos: &infos,
            live: &mut live,
            deps: &mut deps,
        }
        .visit(&l.body);
    }

    loop {
        let before = live.len();
        for (f, g) in &deps {
            if live.contains(g) {
                live.insert(*f);
            }
        }
        if live.len() == before {
            break;
        }
    }

    let dead: FxHashMap<InternedString, Vec<usize>> = infos
        .iter()
        .filter_map(|(name, info)| {
            let dead: Vec<usize> = (info.start..info.params.len())
                .filter(|i| !live.contains(&(*name, *i)))
                .collect();
            (!dead.is_empty()).then_some((*name, dead))
        })
        .collect();

    if dead.is_empty() {
        return;
    }

    struct RemoveArgs<'a> {
        dead: &'a FxHashMap<InternedString, Vec<usize>>,
        infos: &'a FxHashMap<InternedString, Info>,
    }

    impl<'a> VisitorMutRefUnit for RemoveArgs<'a> {
        fn visit_list(&mut self, l: &mut List) {
            for arg in l.args.iter_mut() {
                self.visit(arg);
            }
            if let Some(g) = l.first_ident().copied() {
                if let (Some(dead), Some(info)) = (self.dead.get(&g), self.infos.get(&g)) {
                    if info.params.len() + 1 == l.args.len() {
                        for i in dead.iter().rev() {
                            l.args.remove(i + 1);
                        }
                    }
                }
            }
        }

        fn visit_define(&mut self, define: &mut Define) {
            if let (Some(name), ExprKind::LambdaFunction(lambda)) =
                (define.name.atom_identifier().copied(), &mut define.body)
            {
                if let (Some(dead), Some(info)) = (self.dead.get(&name), self.infos.get(&name)) {
                    if lambda.args.len() == info.params.len() {
                        for i in dead.iter().rev() {
                            lambda.args.remove(*i);
                        }
                    }
                }
            }
            self.visit(&mut define.body);
        }

        fn visit_quote(&mut self, _: &mut Quote) {}
    }

    let mut remove = RemoveArgs {
        dead: &dead,
        infos: &infos,
    };
    for expr in lifted.iter_mut() {
        remove.visit(expr);
    }
    for expr in exprs.iter_mut() {
        remove.visit(expr);
    }
}

fn contains_nested_lambda(expr: &ExprKind) -> bool {
    struct Find(bool);
    impl<'a> VisitorMutUnitRef<'a> for Find {
        fn visit_lambda_function(&mut self, _: &'a LambdaFunction) {
            self.0 = true;
        }
        fn visit_list(&mut self, l: &'a List) {
            // An applied lambda is a let, so only look inside it.
            if let Some(ExprKind::LambdaFunction(head)) = l.args.first() {
                self.visit(&head.body);
                for expr in &l.args[1..] {
                    self.visit(expr);
                }
                return;
            }
            for expr in &l.args {
                self.visit(expr);
            }
        }
        fn visit_quote(&mut self, _: &'a Quote) {}
    }
    let mut find = Find(false);
    find.visit(expr);
    find.0
}

struct CollectBinders {
    names: Vec<InternedString>,
}

impl<'a> VisitorMutUnitRef<'a> for CollectBinders {
    // Inside a lambda body, a define is a local binding too.
    fn visit_define(&mut self, d: &'a Define) {
        if let Some(name) = d.name.atom_identifier() {
            self.names.push(*name);
        }
        self.visit(&d.body);
    }

    fn visit_lambda_function(&mut self, l: &'a LambdaFunction) {
        for arg in &l.args {
            if let Some(name) = arg.atom_identifier() {
                self.names.push(*name);
            }
        }
        self.visit(&l.body);
    }

    fn visit_let(&mut self, l: &'a Let) {
        for (binder, expr) in &l.bindings {
            if let Some(name) = binder.atom_identifier() {
                self.names.push(*name);
            }
            self.visit(expr);
        }
        self.visit(&l.body_expr);
    }

    fn visit_quote(&mut self, _: &'a Quote) {}
}

/// Replaces references to let-bound names with the known function each is
/// bound to, stopping where an inner binder shadows the name.
struct SubstituteBindings {
    map: Vec<(InternedString, InternedString)>,
}

impl SubstituteBindings {
    fn without_shadowed<'b>(
        &mut self,
        binders: impl Iterator<Item = &'b ExprKind>,
    ) -> Vec<(InternedString, InternedString)> {
        let names: Vec<InternedString> = binders
            .filter_map(|b| b.atom_identifier().copied())
            .collect();
        let saved = self.map.clone();
        self.map.retain(|(from, _)| !names.contains(from));
        saved
    }
}

impl VisitorMutRefUnit for SubstituteBindings {
    fn visit_atom(&mut self, a: &mut Atom) {
        if let Some(ident) = a.ident().copied() {
            if let Some((_, to)) = self.map.iter().find(|(from, _)| *from == ident) {
                *a.ident_mut().unwrap() = *to;
            }
        }
    }

    fn visit_quote(&mut self, _: &mut Quote) {}

    fn visit_lambda_function(&mut self, l: &mut LambdaFunction) {
        let saved = self.without_shadowed(l.args.iter());
        self.visit(&mut l.body);
        self.map = saved;
    }

    fn visit_let(&mut self, l: &mut Let) {
        for (_, expr) in l.bindings.iter_mut() {
            self.visit(expr);
        }
        let saved = self.without_shadowed(l.bindings.iter().map(|(b, _)| b));
        self.visit(&mut l.body_expr);
        self.map = saved;
    }
}

/// `STEEL_SUBSTITUTE_LAMBDAS=0` stops inlining a higher order function at a call
/// site that passes a lambda, and stops substituting that lambda into the calls
/// of it.
///
/// On by default.
fn substitute_lambdas_enabled() -> bool {
    crate::config::config().substitute_lambdas
}

/// How many call sites of a let-bound lambda are worth substituting it into.
/// Each one is a copy of the body, and the higher order functions this is for
/// (`map`, `for-each`, `%member-by`) call their function parameter once.
const LAMBDA_SUBSTITUTION_SITES: usize = 2;

/// Counts how a name is used in an expression: how often it is the head of a
/// call, and how often it appears anywhere else (which means it escapes).
struct CountUses<'a> {
    name: &'a InternedString,
    // The lambda's parameter count. A call that passes a different number of
    // arguments cannot become an applied lambda, since the lowering to a let
    // binds parameters against arguments pairwise and would leave the rest
    // free (e.g. `call-with-values` calling its consumer with one argument).
    arity: usize,
    calls: usize,
    other: usize,
}

impl<'a, 'b> VisitorMutUnitRef<'b> for CountUses<'a> {
    fn visit_atom(&mut self, a: &'b Atom) {
        if a.ident() == Some(self.name) {
            self.other += 1;
        }
    }

    fn visit_quote(&mut self, _: &'b Quote) {}

    fn visit_list(&mut self, l: &'b List) {
        if l.first_ident() == Some(self.name) {
            if l.args.len() == self.arity + 1 {
                self.calls += 1;
            } else {
                self.other += 1;
            }
            for expr in &l.args[1..] {
                self.visit(expr);
            }
            return;
        }
        for expr in &l.args {
            self.visit(expr);
        }
    }
}

/// Replaces `(f args ...)` with `((lambda ...) args ...)` for a let-bound `f`,
/// so the lambda is applied where it is called instead of reached through a
/// variable. Each site gets its own copy, with fresh binders.
struct SubstituteLambdaCalls<'a> {
    name: &'a InternedString,
    lambda: &'a LambdaFunction,
    // Names are unique by this point, so a binder of the same name should not
    // occur; stopping at one anyway keeps this from depending on that.
    shadowed: bool,
}

impl<'a> SubstituteLambdaCalls<'a> {
    fn shadows<'b>(&self, binders: impl Iterator<Item = &'b ExprKind>) -> bool {
        binders
            .filter_map(|b| b.atom_identifier())
            .any(|n| n == self.name)
    }
}

impl<'a> VisitorMutRefUnit for SubstituteLambdaCalls<'a> {
    fn visit_quote(&mut self, _: &mut Quote) {}

    fn visit_lambda_function(&mut self, lambda: &mut LambdaFunction) {
        let was = self.shadowed;
        self.shadowed |= self.shadows(lambda.args.iter());
        self.visit(&mut lambda.body);
        self.shadowed = was;
    }

    fn visit_let(&mut self, l: &mut Let) {
        for (_, expr) in l.bindings.iter_mut() {
            self.visit(expr);
        }
        let was = self.shadowed;
        self.shadowed |= self.shadows(l.bindings.iter().map(|(b, _)| b));
        self.visit(&mut l.body_expr);
        self.shadowed = was;
    }

    fn visit_list(&mut self, l: &mut List) {
        for expr in l.args.iter_mut() {
            self.visit(expr);
        }

        if !self.shadowed
            && l.first_ident() == Some(self.name)
            && l.args.len() == self.lambda.args.len() + 1
        {
            let mut copy = self.lambda.clone();
            FreshenBinders::run(&mut copy);
            anchor_to_call_site(&mut copy, l);
            l.args[0] = ExprKind::LambdaFunction(Box::new(copy));
        }
    }
}

/// Removes `(%plain-let ((f <known function>)) body)` bindings by substituting
/// the function into the body. See `substitute_known_function_bindings`.
struct SubstituteKnownFunctionBindings<'a> {
    known: &'a FxHashSet<InternedString>,
    assigned: &'a FxHashSet<InternedString>,
    changed: bool,
}

impl<'a> VisitorMutRefUnit for SubstituteKnownFunctionBindings<'a> {
    fn visit_let(&mut self, l: &mut Let) {
        for (_, expr) in l.bindings.iter_mut() {
            self.visit(expr);
        }

        let mut map = Vec::new();
        l.bindings.retain(|(binder, expr)| {
            let Some(name) = binder.atom_identifier() else {
                return true;
            };
            if self.assigned.contains(name) || !is_known_function(expr, self.known) {
                return true;
            }
            // A later binding in the same let could shadow an earlier
            // substitution's target, so only the first one is used.
            if map.iter().any(|(from, _)| from == name) {
                return true;
            }
            map.push((*name, *expr.atom_identifier().unwrap()));
            false
        });

        if !map.is_empty() {
            self.changed = true;
            SubstituteBindings { map }.visit(&mut l.body_expr);
        }

        // A lambda bound by the let (left by inlining a higher order function
        // with a lambda written at the call site) is substituted into its calls,
        // so the body ends up inline instead of called through a variable. Uses
        // that are not calls keep the binding alive, since they need the closure.
        let mut lambdas = Vec::new();
        for (binder, expr) in l.bindings.iter().filter(|_| substitute_lambdas_enabled()) {
            let (Some(name), ExprKind::LambdaFunction(lambda)) = (binder.atom_identifier(), expr)
            else {
                continue;
            };
            if self.assigned.contains(name) || lambda.rest {
                continue;
            }

            let mut uses = CountUses {
                name,
                arity: lambda.args.len(),
                calls: 0,
                other: 0,
            };
            uses.visit(&l.body_expr);

            // A lambda that mentions its own binding would lose the recursion.
            let mut inner = CountUses {
                name,
                arity: lambda.args.len(),
                calls: 0,
                other: 0,
            };
            inner.visit(&lambda.body);

            if uses.calls > 0
                && uses.calls <= LAMBDA_SUBSTITUTION_SITES
                && inner.calls + inner.other == 0
            {
                lambdas.push((*name, lambda.clone(), uses.other == 0));
            }
        }

        for (name, lambda, dead) in lambdas {
            self.changed = true;
            SubstituteLambdaCalls {
                name: &name,
                lambda: &lambda,
                shadowed: false,
            }
            .visit(&mut l.body_expr);

            if dead {
                l.bindings
                    .retain(|(binder, _)| binder.atom_identifier() != Some(&name));
            }
        }

        self.visit(&mut l.body_expr);
    }
}

/// `FindCallSitesMany`'s replacement over a single definition's body, borrowing
/// the snapshots gathered so far. Skips the definition's own name, since
/// unrolling a function's recursion is left to the final pass. A replaced call's
/// new head is a lambda, and like `FindCallSitesMany` it is not visited, so this
/// does not recurse through what it inserts.
struct InlineIntoDefinition<'a> {
    analysis: &'a Analysis,
    map: &'a HashMap<InternedString, Box<dyn Fn(&Analysis, &mut List) + 'static>>,
    own_name: InternedString,
    proto_hash: InternedString,
    // Definitions of this program already walked, in order.
    walked: &'a FxHashSet<InternedString>,
    // Every definition in this program.
    defined_here: &'a FxHashSet<InternedString>,
}

impl<'a> VisitorMutRefUnit for InlineIntoDefinition<'a> {
    fn visit_list(&mut self, l: &mut List) {
        if let Some(name) = l.first_ident().copied() {
            if name == self.proto_hash {
                return;
            }

            if name != self.own_name {
                if let Some(semantic_info) =
                    self.analysis.get(l.args[0].atom_syntax_object().unwrap())
                {
                    if semantic_info.kind == IdentifierStatus::Global
                        || name.resolve().starts_with("##")
                    {
                        // A snapshot from this program is only usable once its own
                        // definition has been walked. Until then the map holds the
                        // raw module-map copy, whose ids defeat the forward-only
                        // guard, so it could inline a function the final pass would
                        // not, leaving free identifiers in lifted closures.
                        // Definitions from modules compiled elsewhere are not in
                        // this program, so theirs are fine to use.
                        let ordered =
                            self.walked.contains(&name) || !self.defined_here.contains(&name);
                        if ordered {
                            if let Some(func) = self.map.get(&name) {
                                (func)(self.analysis, l);
                            }
                        }
                    }
                }
            }

            for arg in &mut l.args[1..] {
                self.visit(arg);
            }

            return;
        }

        for arg in &mut l.args {
            self.visit(arg);
        }
    }

    #[inline]
    fn visit_quote(&mut self, _quote: &mut Quote) {}
}

struct FindCallSitesManyDepth<'a, F> {
    analysis: &'a Analysis,
    map: HashMap<InternedString, F>,
    depth: usize,
}

impl<'a, F> VisitorMutRefUnit for FindCallSitesManyDepth<'a, F>
where
    F: FnMut(&Analysis, &mut List),
{
    fn visit_list(&mut self, l: &mut List) {
        if self.depth == 0 {
            return;
        }

        if let Some(name) = l.first_ident() {
            // Creates a value that ends up mapping to the new thing?
            // if let Some(semantic_info) = self.analysis.get(l.args[0].atom_syntax_object().unwrap())
            // {
            //     if semantic_info.kind == IdentifierStatus::Global {
            if let Some(func) = self.map.get_mut(name) {
                (func)(self.analysis, l);
                self.depth -= 1;
            }
            //     }
            // }

            for arg in &mut l.args {
                self.visit(arg);
            }

            return;
        }

        for arg in &mut l.args {
            self.visit(arg);
        }
    }

    // TODO: This shouldn't visit at all
    #[inline]
    fn visit_quote(&mut self, _quote: &mut Quote) {}
}

/// The clauses of a `case-lambda`, read off its expansion:
/// `(lambda args (let ([l (length args)]) (if (= l n) (apply clause args) ...)))`.
/// Each entry is the argument count a clause takes and the clause's size.
struct ArityDispatch {
    clauses: Vec<(ArityTest, usize)>,
}

#[derive(Clone, Copy)]
enum ArityTest {
    Exactly(usize),
    AtLeast(usize),
}

impl ArityDispatch {
    fn of(lambda: &LambdaFunction, estimator: &FunctionSizeEstimator) -> Option<Self> {
        if !lambda.rest || lambda.args.len() != 1 {
            return None;
        }
        let rest = lambda.args[0].atom_identifier()?;

        // `(let ([l (length args)]) chain)`, which is still an applied lambda
        // when the inliner first sees it.
        let (count, value, mut chain) = match &lambda.body {
            ExprKind::Let(binding) => match binding.bindings.as_slice() {
                [(count, value)] => (count, value, &binding.body_expr),
                _ => return None,
            },
            ExprKind::List(call) => match call.args.as_slice() {
                [ExprKind::LambdaFunction(inner), value]
                    if !inner.rest && inner.args.len() == 1 =>
                {
                    (&inner.args[0], value, &inner.body)
                }
                _ => return None,
            },
            _ => return None,
        };
        let count = count.atom_identifier()?;
        if !is_call_to(value, &["#%prim.length", "length"])
            .is_some_and(|args| matches!(args, [arg] if arg.atom_identifier() == Some(rest)))
        {
            return None;
        }

        let mut clauses = Vec::new();
        while let ExprKind::If(branch) = chain {
            let test = if let Some([l, n]) = is_call_to(&branch.test_expr, &["#%prim.=", "="]) {
                (l.atom_identifier() == Some(count)).then(|| small_int(n).map(ArityTest::Exactly))
            } else if let Some([l, n]) = is_call_to(&branch.test_expr, &["#%prim.>=", ">="]) {
                (l.atom_identifier() == Some(count)).then(|| small_int(n).map(ArityTest::AtLeast))
            } else {
                None
            };
            let Some(Some(test)) = test else {
                break;
            };
            // `(apply (lambda (a b) ...) args)`, or a clause with no captures
            // that was already lifted to a name.
            let Some([clause, applied]) = is_call_to(&branch.then_expr, &["#%prim.apply", "apply"])
            else {
                break;
            };
            if applied.atom_identifier() != Some(rest) {
                break;
            }
            let id = match clause {
                ExprKind::LambdaFunction(clause) => SyntaxObjectId(clause.syntax_object_id),
                ExprKind::Atom(_) => *estimator.names.get(clause.atom_identifier()?)?,
                _ => break,
            };
            let size = estimator.map.get(&id).copied()?;
            clauses.push((test, size));
            chain = &branch.else_expr;
        }

        (!clauses.is_empty()).then_some(Self { clauses })
    }

    /// The size of the clause a call with `count` arguments runs.
    fn selected(&self, count: usize) -> Option<usize> {
        self.clauses
            .iter()
            .find(|(test, _)| match test {
                ArityTest::Exactly(n) => count == *n,
                ArityTest::AtLeast(n) => count >= *n,
            })
            .map(|(_, size)| *size)
    }
}

/// The arguments of a call whose head is one of `names`.
fn is_call_to<'a>(expr: &'a ExprKind, names: &[&str]) -> Option<&'a [ExprKind]> {
    let ExprKind::List(l) = expr else {
        return None;
    };
    let head = l.first_ident()?.resolve();
    names.contains(&head).then(|| &l.args[1..])
}

/// A non-negative fixnum literal, or the length of a quoted list, which is
/// how `case-lambda` spells a clause's argument count before const folding.
fn small_int(expr: &ExprKind) -> Option<usize> {
    if let Some([ExprKind::Quote(q)]) = is_call_to(expr, &["#%prim.length", "length"]) {
        return match &q.expr {
            ExprKind::List(l) => Some(l.args.len()),
            _ => None,
        };
    }
    let ExprKind::Atom(a) = expr else {
        return None;
    };
    match &a.syn.ty {
        Datum::Number(n) => match n.resolve() {
            NumberLiteral::Real(RealLiteral::Int(IntLiteral::Small(i))) => usize::try_from(i).ok(),
            _ => None,
        },
        _ => None,
    }
}

// NOTE: We want to pessimize anything that encounters a return statement. That makes it a no go.
#[derive(Default)]
struct FunctionSizeEstimator {
    count: usize,
    // Calls to #%prim.* in the body, which the density filter judges against the
    // expression count. Tracked separately because size alone says nothing about
    // whether a body is worth inlining
    prims: usize,
    // Set up the name mapping for the syntax object ids
    names: HashMap<InternedString, SyntaxObjectId>,
    map: HashMap<SyntaxObjectId, usize>,
    prim_map: HashMap<SyntaxObjectId, usize>,
}

impl FunctionSizeEstimator {
    // The size the inliner judges against. None disqualifies the body, so
    // callers skip it as they would a missing entry
    fn inline_size(&self, id: SyntaxObjectId) -> Option<usize> {
        let count = *self.map.get(&id)?;

        // Already pessimized by a return expression, skip the density filter
        if count == usize::MAX {
            return Some(count);
        }

        // `inline_prim_density` is the share of a body, in percent, that has to be
        // primitive calls for it to be inlined. 0 judges on size alone. The
        // default of 5 did best on the r7rs benchmarks and also cuts compile
        // time. Above roughly 15 the filter rejects the case-lambda bodies that
        // LowerRestArguments specializes.
        if crate::config::config().inline_prim_density > 0 {
            let prims = self.prim_map.get(&id).copied().unwrap_or(0);

            if prims.saturating_mul(100)
                < count.saturating_mul(crate::config::config().inline_prim_density)
            {
                return None;
            }
        }

        Some(count)
    }
}

impl<'a> VisitorMutUnitRef<'a> for FunctionSizeEstimator {
    fn visit(&mut self, expr: &ExprKind) {
        crate::compiler::passes::with_stack(|| {
            self.count = self.count.saturating_add(1);
            match expr {
                // An optional argument's `(if (has? args i) (get args i) default)`
                // is lowered to the argument or the default once the arguments
                // are known. Count it as the one call it stands for.
                ExprKind::If(f)
                    if f.test_expr
                        .list()
                        .and_then(|l| l.first_ident())
                        .is_some_and(|ident| {
                            *ident == *PRIM_PLIST_HAS_POSITIONAL || *ident == *PRIM_PLIST_HAS_KWARG
                        }) =>
                {
                    self.count = self.count.saturating_add(3);
                    self.prims = self.prims.saturating_add(1);
                    self.visit(&f.else_expr);
                }
                // The keyword check is gone once the arguments are known
                ExprKind::If(f)
                    if f.test_expr.list().and_then(|l| l.first_ident())
                        == Some(&*PRIM_PLIST_CHECK_KEYWORDS) =>
                {
                    self.visit(&f.then_expr);
                }
                ExprKind::If(f) => self.visit_if(f),
                ExprKind::Define(d) => self.visit_define(d),
                ExprKind::LambdaFunction(l) => {
                    crate::compiler::passes::with_stack(|| self.visit_lambda_function(l))
                }
                ExprKind::Begin(b) => self.visit_begin(b),
                ExprKind::Return(r) => {
                    // TODO: @matt there needs to be a better way
                    // to pessimize this
                    self.count = std::usize::MAX;
                    self.visit_return(r)
                }
                ExprKind::Quote(q) => self.visit_quote(q),
                ExprKind::Macro(m) => self.visit_macro(m),
                ExprKind::Atom(a) => self.visit_atom(a),
                ExprKind::List(l) => self.visit_list(l),
                ExprKind::SyntaxRules(s) => self.visit_syntax_rules(s),
                ExprKind::Set(s) => self.visit_set(s),
                ExprKind::Require(r) => self.visit_require(r),
                ExprKind::Let(l) => self.visit_let(l),
                ExprKind::Vector(v) => self.visit_vector(v),
            }
        })
    }

    #[inline]
    fn visit_define(&mut self, define: &Define) {
        if let ExprKind::LambdaFunction(l) = &define.body {
            if let Some(name) = define.name.atom_identifier() {
                self.names.insert(*name, SyntaxObjectId(l.syntax_object_id));
            }
        }

        self.visit(&define.name);
        self.visit(&define.body);
    }

    #[inline]
    fn visit_lambda_function(&mut self, lambda_function: &LambdaFunction) {
        let current_count = self.count;
        let current_prims = self.prims;

        self.count = 0;
        self.prims = 0;

        for var in &lambda_function.args {
            self.visit(var);
        }
        self.visit(&lambda_function.body);

        self.map
            .insert(SyntaxObjectId(lambda_function.syntax_object_id), self.count);
        self.prim_map
            .insert(SyntaxObjectId(lambda_function.syntax_object_id), self.prims);

        if self.count != std::usize::MAX {
            self.count = current_count;
        }

        self.prims = current_prims;
    }

    #[inline]
    fn visit_list(&mut self, l: &List) {
        if let Some(ident) = l.first_ident() {
            if ident.resolve().starts_with("#%prim.") {
                self.prims = self.prims.saturating_add(1);
            }
        }

        // A lambda applied on the spot is code in this body. `let`, `or` and `and`
        // all have this shape when sizes are estimated, so count it here instead
        // of through `visit_lambda_function`, which resets the counts. A lambda
        // anywhere else (returned, passed to `apply`) still counts as its own
        // function, so a closure factory doesn't look small and a case-lambda
        // dispatcher doesn't look large.
        if let Some(ExprKind::LambdaFunction(head)) = l.args.first() {
            self.count = self.count.saturating_add(1);
            for var in &head.args {
                self.visit(var);
            }
            self.visit(&head.body);

            for expr in &l.args[1..] {
                self.visit(expr);
            }
            return;
        }

        for expr in &l.args {
            self.visit(expr);
        }
    }
}

struct FindCallSites<'a, F> {
    name: &'a str,
    analysis: &'a Analysis,
    func: F,
}

impl<'a, F> FindCallSites<'a, F> {
    pub fn new(name: &'a str, analysis: &'a Analysis, func: F) -> Self {
        Self {
            name,
            analysis,
            func,
        }
    }
}
impl<'a, F> FindCallSites<'a, F> {
    fn is_required_global_function_call(&self, l: &List) -> bool {
        if let Some(name) = l.first_ident() {
            if let Some(semantic_info) = self.analysis.get(l.args[0].atom_syntax_object().unwrap())
            {
                return name.resolve() == self.name
                    && semantic_info.kind == IdentifierStatus::Global;
            }
        }

        false
    }
}

impl<'a, F> VisitorMutUnitRef<'a> for FindCallSites<'a, F>
where
    F: FnMut(&Analysis, &List),
{
    fn visit_list(&mut self, l: &'a List) {
        if self.is_required_global_function_call(l) {
            (self.func)(self.analysis, l)
        }

        for arg in &l.args {
            self.visit(arg);
        }
    }
}

impl<'a, F> VisitorMutRefUnit for FindCallSites<'a, F>
where
    F: FnMut(&Analysis, &mut List),
{
    fn visit_list(&mut self, l: &mut List) {
        if self.is_required_global_function_call(l) {
            (self.func)(self.analysis, l)
        }

        for arg in &mut l.args {
            self.visit(arg);
        }
    }
}

// Every identifier that appears as the target of a set!, by name. The per-node
// analysis is keyed by syntax object id, and ids are regenerated as passes run, so
// a lookup there can miss and report a mutated binding as never assigned. A name
// is stable across that churn.
struct CollectSetTargets<'a> {
    targets: &'a mut FxHashSet<InternedString>,
}

pub(crate) fn set_targets(exprs: &[ExprKind]) -> FxHashSet<InternedString> {
    let mut targets = FxHashSet::default();
    let mut collector = CollectSetTargets {
        targets: &mut targets,
    };
    for expr in exprs {
        collector.visit(expr);
    }
    targets
}

impl<'a, 'b> VisitorMutUnitRef<'a> for CollectSetTargets<'b> {
    fn visit_set(&mut self, s: &'a crate::parser::ast::Set) {
        if let Some(name) = s.variable.atom_identifier() {
            self.targets.insert(*name);
        }

        self.visit(&s.expr);
    }
}

struct RefreshVars;

impl VisitorMutRefUnit for RefreshVars {
    fn visit_atom(&mut self, a: &mut Atom) {
        a.syn.syntax_object_id = SyntaxObjectId::fresh();
    }

    fn visit_list(&mut self, l: &mut List) {
        l.syntax_object_id = SyntaxObjectId::fresh().into();
        for expr in &mut l.args {
            self.visit(expr);
        }
    }

    fn visit_lambda_function(&mut self, lambda_function: &mut LambdaFunction) {
        lambda_function.syntax_object_id = SyntaxObjectId::fresh().into();
        for var in &mut lambda_function.args {
            self.visit(var);
        }
        self.visit(&mut lambda_function.body);
    }

    fn visit_let(&mut self, l: &mut Let) {
        l.syntax_object_id = SyntaxObjectId::fresh().into();
        l.bindings.iter_mut().for_each(|x| {
            self.visit(&mut x.0);
            self.visit(&mut x.1)
        });
        self.visit(&mut l.body_expr);
    }
}

struct MutateCallSites<'a, F> {
    name: &'a str,
    analysis: &'a Analysis,
    func: F,
}

impl<'a, F> MutateCallSites<'a, F> {
    pub fn new(name: &'a str, analysis: &'a Analysis, func: F) -> Self {
        Self {
            name,
            analysis,
            func,
        }
    }
}

impl<'a, F> VisitorMutRefUnit for MutateCallSites<'a, F>
where
    F: FnMut(&Analysis, &mut ExprKind),
{
    fn visit(&mut self, expr: &mut ExprKind) {
        crate::compiler::passes::with_stack(|| {
            match expr {
                ExprKind::If(f) => self.visit_if(f),
                ExprKind::Define(d) => self.visit_define(d),
                ExprKind::LambdaFunction(l) => {
                    crate::compiler::passes::with_stack(|| self.visit_lambda_function(l))
                }
                ExprKind::Begin(b) => self.visit_begin(b),
                ExprKind::Return(r) => self.visit_return(r),
                ExprKind::Quote(q) => self.visit_quote(q),
                ExprKind::Macro(m) => self.visit_macro(m),
                ExprKind::Atom(a) => self.visit_atom(a),
                list @ ExprKind::List(_) => {
                    if let ExprKind::List(l) = &list {
                        if let Some(name) = l.first_ident() {
                            if let Some(semantic_info) =
                                self.analysis.get(l.args[0].atom_syntax_object().unwrap())
                            {
                                if name.resolve() == self.name
                                    && semantic_info.kind == IdentifierStatus::Global
                                {
                                    // At this point, call out to the user given function - if we do in fact mutate
                                    // where the value points to, we should return a full node that needs to be visited
                                    (self.func)(self.analysis, list);

                                    // TODO: Analysis should maybe be re run here - mutations might invalidate the analysis
                                    // This might make it worth rerunning the analysis

                                    return self.visit(list);
                                }
                            }
                        }
                    }

                    if let ExprKind::List(l) = list {
                        return self.visit_list(l);
                    }

                    unreachable!()
                }
                ExprKind::SyntaxRules(s) => self.visit_syntax_rules(s),
                ExprKind::Set(s) => self.visit_set(s),
                ExprKind::Require(r) => self.visit_require(r),
                ExprKind::Let(l) => self.visit_let(l),
                ExprKind::Vector(v) => self.visit_vector(v),
            }
        })
    }
}

struct MutateCallSitesNonGlobal<'a, F> {
    name: String,
    analysis: &'a Analysis,
    func: F,
}

impl<'a, F> MutateCallSitesNonGlobal<'a, F> {
    pub fn new(name: String, analysis: &'a Analysis, func: F) -> Self {
        Self {
            name,
            analysis,
            func,
        }
    }
}

impl<'a, F> VisitorMutRefUnit for MutateCallSitesNonGlobal<'a, F>
where
    F: FnMut(&Analysis, &mut ExprKind),
{
    fn visit(&mut self, expr: &mut ExprKind) {
        crate::compiler::passes::with_stack(|| {
            match expr {
                ExprKind::If(f) => self.visit_if(f),
                ExprKind::Define(d) => self.visit_define(d),
                ExprKind::LambdaFunction(l) => {
                    crate::compiler::passes::with_stack(|| self.visit_lambda_function(l))
                }
                ExprKind::Begin(b) => self.visit_begin(b),
                ExprKind::Return(r) => self.visit_return(r),
                ExprKind::Quote(q) => self.visit_quote(q),
                ExprKind::Macro(m) => self.visit_macro(m),
                ExprKind::Atom(a) => self.visit_atom(a),
                list @ ExprKind::List(_) => {
                    if let ExprKind::List(l) = list {
                        self.visit_list(l);
                    }

                    if let ExprKind::List(l) = &list {
                        if let Some(name) = l.first_ident() {
                            if name.resolve() == self.name {
                                // At this point, call out to the user given function - if we do in fact mutate
                                // where the value points to, we should return a full node that needs to be visited
                                (self.func)(self.analysis, list);

                                // TODO: Analysis should maybe be re run here - mutations might invalidate the analysis
                                // This might make it worth rerunning the analysis

                                return;
                            }
                        }
                    }

                    // unreachable!()
                }
                ExprKind::SyntaxRules(s) => self.visit_syntax_rules(s),
                ExprKind::Set(s) => self.visit_set(s),
                ExprKind::Require(r) => self.visit_require(r),
                ExprKind::Let(l) => self.visit_let(l),
                ExprKind::Vector(v) => self.visit_vector(v),
            }
        })
    }
}

struct LetCallSites<'a, F> {
    analysis: &'a Analysis,
    func: F,
}

impl<'a, F> LetCallSites<'a, F> {
    pub fn new(analysis: &'a Analysis, func: F) -> Self {
        Self { analysis, func }
    }
}

impl<'a, F> VisitorMutRefUnit for LetCallSites<'a, F>
where
    F: FnMut(&Analysis, &mut ExprKind) -> bool,
{
    fn visit(&mut self, expr: &mut ExprKind) {
        crate::compiler::passes::with_stack(|| {
            match expr {
                ExprKind::If(f) => self.visit_if(f),
                ExprKind::Define(d) => self.visit_define(d),
                ExprKind::LambdaFunction(l) => {
                    crate::compiler::passes::with_stack(|| self.visit_lambda_function(l))
                }
                ExprKind::Begin(b) => self.visit_begin(b),
                ExprKind::Return(r) => self.visit_return(r),
                ExprKind::Quote(q) => self.visit_quote(q),
                ExprKind::Macro(m) => self.visit_macro(m),
                ExprKind::Atom(a) => self.visit_atom(a),
                ExprKind::List(l) => self.visit_list(l),
                ExprKind::SyntaxRules(s) => self.visit_syntax_rules(s),
                ExprKind::Set(s) => self.visit_set(s),
                ExprKind::Require(r) => self.visit_require(r),
                let_expr @ ExprKind::Let(_) => {
                    if let ExprKind::Let(l) = let_expr {
                        self.visit_let(l);
                    }

                    if let ExprKind::Let(_) = &let_expr {
                        if (self.func)(self.analysis, let_expr) {
                            // log::debug!("Modified let expression");
                        }
                    }
                }
                ExprKind::Vector(v) => self.visit_vector(v),
            }
        })
    }
}

// TODO: This will need to get changed in the event we actually modify _what_ the mutable pointer points to
// Right now, if we want to modify a call site, we can only change it to a call site - what we _should_ do is have it be able to point
// back to any arbitrary value, and subsequently change l to point to that value by doing another level of the recursion
// Something like:
// where F: FnMut(&mut ExprKind) -> ()
// To do this, the main visit loop would need to be goofed with in the visitor, and we pass in the reference to the wrapped object, rather than the underlying one
struct AnonymousFunctionCallSites<'a, F> {
    analysis: &'a Analysis,
    func: F,
}

impl<'a, F> AnonymousFunctionCallSites<'a, F> {
    pub fn new(analysis: &'a Analysis, func: F) -> Self {
        Self { analysis, func }
    }
}

impl<'a, F> VisitorMutRefUnit for AnonymousFunctionCallSites<'a, F>
where
    F: FnMut(&Analysis, &mut ExprKind) -> bool,
{
    fn visit(&mut self, expr: &mut ExprKind) {
        crate::compiler::passes::with_stack(|| {
            match expr {
                ExprKind::If(f) => self.visit_if(f),
                ExprKind::Define(d) => self.visit_define(d),
                ExprKind::LambdaFunction(l) => {
                    crate::compiler::passes::with_stack(|| self.visit_lambda_function(l))
                }
                ExprKind::Begin(b) => self.visit_begin(b),
                ExprKind::Return(r) => self.visit_return(r),
                ExprKind::Quote(q) => self.visit_quote(q),
                ExprKind::Macro(m) => self.visit_macro(m),
                ExprKind::Atom(a) => self.visit_atom(a),
                list @ ExprKind::List(_) => {
                    // Bottom up approach - visit everything first, then, on the way back up,
                    // modify the value
                    if let ExprKind::List(l) = list {
                        self.visit_list(l);
                    }

                    if let ExprKind::List(l) = &list {
                        if l.is_anonymous_function_call() {
                            // TODO: rerunning analysis might be worth it here - we want to be able to trigger a re run if a mutation would cause a change
                            // In the state of the analysis
                            if (self.func)(self.analysis, list) {
                                // return self.visit(list);
                                // log::debug!("Modified anonymous function call site!");
                            }
                        }
                    }
                }
                ExprKind::SyntaxRules(s) => self.visit_syntax_rules(s),
                ExprKind::Set(s) => self.visit_set(s),
                ExprKind::Require(r) => self.visit_require(r),
                ExprKind::Let(l) => self.visit_let(l),
                ExprKind::Vector(v) => self.visit_vector(v),
            }
        })
    }

    fn visit_quote(&mut self, _quote: &mut Quote) {}
}

struct RemoveUnusedDefineImports<'a> {
    analysis: &'a Analysis,
    provided: &'a FxHashSet<InternedString>,
    depth: usize,
}

impl<'a> RemoveUnusedDefineImports<'a> {
    pub fn new(analysis: &'a Analysis, provided: &'a FxHashSet<InternedString>) -> Self {
        Self {
            analysis,
            provided,
            depth: 0,
        }
    }

    fn is_unused(&self, define: &Define) -> bool {
        if !is_a_builtin_definition(define) {
            return false;
        }
        let Some(name) = define.name.atom_identifier() else {
            return false;
        };
        let local = name
            .resolve()
            .split_once(MANGLER_SEPARATOR)
            .map_or(name.resolve(), |(_, local)| local);
        let renamed = builtin_module_get_name(define).is_some_and(|b| b.resolve() != local);
        if renamed && self.provided.contains(&InternedString::from(local)) {
            return false;
        }
        self.analysis
            .get(define.name.atom_syntax_object().unwrap())
            .is_some_and(|info| info.usage_count == 0)
    }
}

// This should just be a function on the define, not a method - so that it can be moved
// into a different crate

/// Whether `def` is `(define x (%module-get% %-builtin-module-<any> ...))`, a
/// value of any builtin module, whether or not it is in `MODULE_IDENTIFIERS`.
pub(crate) fn is_a_builtin_module_get(def: &Define) -> bool {
    if let ExprKind::List(l) = &def.body {
        if let Some(func) = l.first_ident() {
            if *func == *UNREADABLE_MODULE_GET || *func == *STANDARD_MODULE_GET {
                steel_parser::process_state! {
                    #[state(Cache, local)]
                    thread_local! {
                        static BUILTIN: core::cell::RefCell<HashMap<InternedString, bool>> =
                            core::cell::RefCell::new(HashMap::default());
                    }
                }
                return l.second_ident().is_some_and(|module| {
                    BUILTIN.with(|x| {
                        *x.borrow_mut()
                            .entry(*module)
                            .or_insert_with(|| module.resolve().starts_with("%-builtin-module-"))
                    })
                });
            }
        }
    }
    false
}

fn builtin_module_get_name(def: &Define) -> Option<InternedString> {
    if !is_a_builtin_module_get(def) {
        return None;
    }
    match def.body.list()?.args.get(2)? {
        ExprKind::Quote(quote) => quote.expr.atom_identifier().copied(),
        _ => None,
    }
}

#[inline(always)]
pub(crate) fn is_a_builtin_definition(def: &Define) -> bool {
    if let ExprKind::List(l) = &def.body {
        match l.first_ident() {
            Some(func) if *func == *UNREADABLE_MODULE_GET || *func == *STANDARD_MODULE_GET => {
                if let Some(module) = l.second_ident() {
                    return MODULE_IDENTIFIERS.contains(module);
                }
            }
            _ => {}
        }
    }

    false
}

#[inline(always)]
pub fn is_a_require_definition(def: &Define) -> bool {
    if let ExprKind::List(l) = &def.body {
        match l.first_ident() {
            Some(func) if *func == *PROTO_HASH_GET => {
                return true;
            }
            _ => {}
        }
    }

    false
}

#[inline(always)]
pub fn require_defitinion_to_original_symbol(def: &Define) -> Option<InternedString> {
    if let ExprKind::List(l) = &def.body {
        match l.first_ident() {
            Some(func) if *func == *PROTO_HASH_GET => {
                if let Some(ExprKind::Quote(q)) = l.get(2) {
                    return q.expr.atom_identifier().copied();
                } else {
                    return None;
                }
            }
            _ => {}
        }
    }

    None
}

impl<'a> VisitorMutRefUnit for RemoveUnusedDefineImports<'a> {
    fn visit_lambda_function(&mut self, lambda_function: &mut LambdaFunction) {
        self.depth += 1;
        self.visit(&mut lambda_function.body);
        self.depth -= 1;
    }

    fn visit(&mut self, expr: &mut ExprKind) {
        crate::compiler::passes::with_stack(|| match expr {
            ExprKind::If(f) => self.visit_if(f),
            ExprKind::Define(d) => {
                if self.is_unused(d) {
                    *expr = ExprKind::Begin(Box::new(Begin::new(
                        vec![],
                        RawSyntaxObject::default(Datum::Begin),
                    )));
                }
            }
            ExprKind::LambdaFunction(l) => {
                crate::compiler::passes::with_stack(|| self.visit_lambda_function(l))
            }
            ExprKind::Begin(b) => self.visit_begin(b),
            ExprKind::Return(r) => self.visit_return(r),
            ExprKind::Quote(q) => self.visit_quote(q),
            ExprKind::Macro(m) => self.visit_macro(m),
            ExprKind::Atom(a) => self.visit_atom(a),
            ExprKind::List(l) => self.visit_list(l),
            ExprKind::SyntaxRules(s) => self.visit_syntax_rules(s),
            ExprKind::Set(s) => self.visit_set(s),
            ExprKind::Require(r) => self.visit_require(r),
            ExprKind::Let(l) => self.visit_let(l),
            ExprKind::Vector(v) => self.visit_vector(v),
        })
    }

    fn visit_begin(&mut self, begin: &mut crate::parser::ast::Begin) {
        // Only remove internal definitions here
        if self.depth == 0 {
            let mut exprs_to_drop = Vec::new();

            for (idx, expr) in begin.exprs.iter().enumerate() {
                if let ExprKind::Define(d) = expr {
                    if self.is_unused(d) {
                        exprs_to_drop.push(idx);
                    }
                }
            }

            for idx in exprs_to_drop.iter().rev() {
                begin.exprs.remove(*idx);
            }

            if begin.exprs.is_empty() {
                begin.exprs.push(ExprKind::Quote(Box::new(Quote::new(
                    ExprKind::atom("void"),
                    RawSyntaxObject::default(Datum::Quote),
                ))));
            }

            // println!("Resulting expr: {:?}", begin);
        }

        for expr in &mut begin.exprs {
            self.visit(expr);
        }
    }
}

struct RemovedUnusedImports<'a> {
    analysis: &'a Analysis,
}

impl<'a> RemovedUnusedImports<'a> {
    pub fn new(analysis: &'a Analysis) -> Self {
        Self { analysis }
    }
}

impl<'a> VisitorMutRefUnit for RemovedUnusedImports<'a> {
    fn visit_list(&mut self, l: &mut List) {
        let mut unused_arguments = Vec::new();

        if l.is_anonymous_function_call() {
            let argument_count = l.args.len() - 1;
            if let Some(func) = l.first_func() {
                if argument_count != func.args.len() {
                    log::debug!("-- Static arity mismatch -- Should actually error here");
                } else {
                    unused_arguments = func
                        .args
                        .iter()
                        .enumerate()
                        .filter(|x| {
                            self.analysis
                                .get(x.1.atom_syntax_object().unwrap())
                                .unwrap()
                                .usage_count
                                == 0
                        })
                        .map(|x| x.0)
                        .filter(|x| match l.args.get(*x) {
                            Some(ExprKind::List(l)) => l.is_a_builtin_expr(),
                            Some(ExprKind::Quote(_)) => true,
                            Some(ExprKind::Atom(a)) => match &a.syn.ty {
                                Datum::Number(n) => match n.resolve() {
                                    NumberLiteral::Real(r) => match r {
                                        RealLiteral::Int(IntLiteral::Small(_))
                                        | RealLiteral::Float(_) => true,
                                        _ => false,
                                    },
                                    NumberLiteral::Complex(_, _) => false,
                                    NumberLiteral::Polar(_, _) => false,
                                },
                                _ => false,
                            },
                            _ => false,
                        })
                        .collect();
                }
            }
        }

        if let Some(func) = l.first_func_mut() {
            for index in unused_arguments.iter().rev() {
                func.args.remove(*index);
            }
        }

        for index in unused_arguments.iter().rev() {
            l.args.remove(index + 1);
        }

        // println!("Resulting expression: {}", l);

        for arg in &mut l.args {
            self.visit(arg);
        }
    }
}

struct FreeIdentifierVisitor<'a> {
    analysis: &'a Analysis,
    // Check if identifiers is in the globals list before deciding to reject it
    globals: &'a SymbolMap,

    diagnostics: Vec<(InternedString, &'a SemanticInformation)>,
}

impl<'a> VisitorMutUnitRef<'a> for FreeIdentifierVisitor<'a> {
    fn visit_atom(&mut self, a: &'a Atom) {
        if let Some(info) = self.analysis.get(&a.syn) {
            if info.kind == IdentifierStatus::Free {
                if let Some(ident) = a.ident() {
                    if self.globals.get(ident).is_err() {
                        self.diagnostics.push((*ident, info));
                    }
                }
            }
        }
    }
}

struct IdentifierAtPosition {
    position: u32,
    found: Option<InternedString>,
}

impl<'a> VisitorMutUnitRef<'a> for IdentifierAtPosition {
    fn visit_atom(&mut self, a: &'a Atom) {
        if a.syn.span.range().contains(&self.position) {
            if self.found.is_none() {
                self.found = a.syn.ty.identifier().cloned();
            }
        }
    }
}

pub fn find_identifier_at_position(exprs: &[ExprKind], position: u32) -> Option<InternedString> {
    for expr in exprs {
        let mut finder = IdentifierAtPosition {
            position,
            found: None,
        };

        finder.visit(expr);

        if finder.found.is_some() {
            return finder.found;
        }
    }

    None
}

// TODO: Don't need the analysis at all
struct IdentifierFinder<'a> {
    ids: &'a mut HashMap<SyntaxObjectId, Option<InternedString>>,
}

impl<'a> VisitorMutUnitRef<'a> for IdentifierFinder<'a> {
    fn visit_atom(&mut self, a: &'a Atom) {
        if let Some(ident) = a.ident() {
            self.ids
                .get_mut(&a.syn.syntax_object_id)
                .map(|value| *value = Some(*ident));
        }
    }
}

struct FindContextsWithOffset<'a> {
    analysis: &'a Analysis,
    offset: usize,
    source_id: SourceId,
    contexts: Vec<SemanticInformationType>,
}

impl<'a> VisitorMutUnitRef<'a> for FindContextsWithOffset<'a> {
    fn visit_define(&mut self, define: &'a Define) {
        if let ExprKind::LambdaFunction(lambda_function) = &define.body {
            let mut span = get_span(&lambda_function.body);

            span.start = define.location.span.start;

            log::debug!(
                "Defined function span: {:?} - offset: {}",
                span,
                self.offset
            );

            if span.range().contains(&(self.offset as u32)) {
                if let Some(info) = self.analysis.get_function_info(lambda_function) {
                    if define.location.span.source_id == Some(self.source_id) {
                        let mut new_info = info.clone();

                        new_info.aliases_to = define.name_id();

                        self.contexts
                            .push(SemanticInformationType::Function(new_info));
                    }
                }
            }

            self.visit(&lambda_function.body);
        }
    }

    fn visit_lambda_function(&mut self, lambda_function: &'a LambdaFunction) {
        if lambda_function.location.span.end as usize >= self.offset {
            return;
        }

        let mut span = get_span(&lambda_function.body);

        span.start = lambda_function.location.span.start;

        log::debug!("Lambda function span: {:?} - offset: {}", span, self.offset);

        // This counts, save analysis.
        // TODO: Memoize the span analysis, this is not performant
        if span.range().contains(&(self.offset as u32)) {
            // TODO: Don't clone this
            if let Some(info) = self.analysis.get_function_info(lambda_function) {
                if lambda_function.location.span.source_id == Some(self.source_id) {
                    self.contexts
                        .push(SemanticInformationType::Function(info.clone()));
                }
            }

            self.visit(&lambda_function.body);
        }
    }

    fn visit_let(&mut self, l: &'a Let) {
        if l.location.span.end as usize >= self.offset {
            return;
        }

        let mut span = get_span(&l.body_expr);
        span.start = l.location.span.start;

        if span.range().contains(&(self.offset as u32)) {
            if let Some(info) = self.analysis.let_info.get(&l.syntax_object_id) {
                if l.location.span.source_id() == Some(self.source_id) {
                    self.contexts
                        .push(SemanticInformationType::Let(info.clone()));
                }
            }

            l.bindings.iter().for_each(|x| self.visit(&x.1));
            self.visit(&l.body_expr);
        }
    }
}

struct GlobalDefinitionFinder<'a> {
    analysis: &'a Analysis,
    globals: Vec<(InternedString, Span)>,
}

impl<'a> VisitorMutUnitRef<'a> for GlobalDefinitionFinder<'a> {
    fn visit_atom(&mut self, a: &'a Atom) {
        if let Some(info) = self.analysis.get(&a.syn) {
            if info.kind == IdentifierStatus::Global {
                self.globals.push((*a.ident().unwrap(), info.span));
            }
        }
    }
}

struct TopLevelDefinitionFinder<'a> {
    analysis: &'a Analysis,
    definitions: Vec<(InternedString, ExprKind, Span)>,
}

impl<'a> TopLevelDefinitionFinder<'a> {
    pub fn new(analysis: &'a Analysis) -> Self {
        Self {
            analysis,
            definitions: Vec::new(),
        }
    }
}

impl<'a> VisitorMutUnitRef<'a> for TopLevelDefinitionFinder<'a> {
    fn visit_define(&mut self, expr: &Define) {
        if let ExprKind::Atom(a) = &expr.name {
            if let Some(info) = self.analysis.get(&a.syn) {
                let kind = &expr.body;
                let name = *a.ident().unwrap_or(&InternedString::from_static("unnamed"));

                self.definitions.push((name, kind.clone(), info.span));
            } else {
                let kind = &expr.body;
                let name = *a.ident().unwrap_or(&InternedString::from_str("unknown"));

                self.definitions
                    .push((name, kind.clone(), expr.location.span));
            }
        }
    }
}

struct LetBindingsRawAstFinder {
    definitions: Vec<(InternedString, Span)>,
}

impl<'a> LetBindingsRawAstFinder {
    pub fn new() -> Self {
        Self {
            definitions: Vec::new(),
        }
    }
}

impl<'a> VisitorMutUnitRef<'a> for LetBindingsRawAstFinder {
    fn visit_list(&mut self, l: &'a List) {
        if let Some(ExprKind::Atom(a)) = l.args.first() {
            if let Some(first_element) = a.ident() {
                if first_element.to_string() == "let*" {
                    if let Some(ExprKind::List(defs_tuples_list)) = l.args.get(1) {
                        for def_tuple in &defs_tuples_list.args {
                            if let ExprKind::List(def_l) = def_tuple {
                                if let Some(ExprKind::Atom(name_a)) = def_l.args.first() {
                                    let name = *name_a
                                        .ident()
                                        .unwrap_or(&InternedString::from_static("unnamed"));

                                    self.definitions.push((name, def_l.location));
                                }
                            }
                        }
                    }

                    if let Some(ExprKind::List(_)) = l.args.get(2) {
                        self.visit(l.args.get(2).unwrap());
                    }
                }
            }
        }
    }
}

struct UnusedArguments<'a> {
    analysis: &'a Analysis,
    unused_args: Vec<(InternedString, Span)>,
}

impl<'a> UnusedArguments<'a> {
    pub fn new(analysis: &'a Analysis) -> Self {
        Self {
            analysis,
            unused_args: Vec::new(),
        }
    }
}

impl<'a> VisitorMutUnitRef<'a> for UnusedArguments<'a> {
    fn visit_lambda_function(&mut self, lambda_function: &'a LambdaFunction) {
        for arg in &lambda_function.args {
            if let Some(syntax_object) = arg.atom_syntax_object() {
                if let Some(info) = self.analysis.get(syntax_object) {
                    if info.usage_count == 0 {
                        self.unused_args
                            .push((*arg.atom_identifier().unwrap(), syntax_object.span));
                    }
                }
            }
        }

        self.visit(&lambda_function.body);
    }
}

// TODO: Lower the rest arguments such that any rest argument
// expansion is completely elided
// An error a call raises when it runs, like the arity check's
fn call_error(message: ExprKind) -> ExprKind {
    ExprKind::List(List::new(thin_vec![
        ExprKind::ident("#%prim.error-with-span"),
        ExprKind::List(List::new(thin_vec![ExprKind::ident(
            "#%prim.current-function-span"
        )])),
        message
    ]))
}

// A keyword argument of a call: written as one, not quoted, which is a value
fn call_keyword(expr: &ExprKind) -> Option<&InternedString> {
    match expr {
        ExprKind::Atom(Atom {
            syn:
                SyntaxObject {
                    ty: Datum::Keyword(s),
                    ..
                },
        }) => Some(s),
        _ => None,
    }
}

/// `SemanticAnalysis::lower_rest_arguments` with the analysis given: whether
/// anything changed
pub(crate) fn lower_rest_arguments_with(exprs: &mut [ExprKind], analysis: &Analysis) -> bool {
    let mut lower = LowerRestArguments::new(analysis);
    for expr in exprs.iter_mut() {
        lower.visit(expr);
    }
    lower.changed
}

// Folds reads of `name`, bound to `(#%prim.#%const-list a b ...)`: null?, empty?, pair?,
// list?, length, and car or first after any number of cdr or rest. An `if` whose test
// folds to a boolean keeps only the branch it takes.
struct FoldKnownList<'a> {
    name: InternedString,
    args: &'a [ExprKind],
    folds: usize,
}

impl FoldKnownList<'_> {
    // How many cdrs `expr` is from the list, if it's the list or cdrs of it
    fn offset(&self, expr: &ExprKind) -> Option<usize> {
        match expr {
            ExprKind::Atom(_) => (expr.atom_identifier() == Some(&self.name)).then_some(0),
            ExprKind::List(l) if l.args.len() == 2 => {
                let op = l.first_ident()?.resolve();
                if op != "#%prim.cdr" && op != "#%prim.rest" {
                    return None;
                }
                let offset = self.offset(&l.args[1])?;
                (offset < self.args.len()).then_some(offset + 1)
            }
            _ => None,
        }
    }

    fn fold(&self, expr: &ExprKind) -> Option<ExprKind> {
        let l = expr.list()?;
        if l.args.len() != 2 {
            return None;
        }
        let op = l.first_ident()?.resolve();
        let left = self.args.len() - self.offset(&l.args[1])?;
        let span = l.location;
        Some(match op {
            "#%prim.null?" | "#%prim.empty?" => ExprKind::bool_lit(left == 0),
            "#%prim.pair?" => ExprKind::bool_lit(left > 0),
            "#%prim.list?" => ExprKind::bool_lit(true),
            "#%prim.length" => ExprKind::integer_literal(left as isize, span),
            "#%prim.car" | "#%prim.first" if left > 0 => {
                self.args[self.args.len() - left].clone()
            }
            _ => return None,
        })
    }
}

impl VisitorMutRefUnit for FoldKnownList<'_> {
    fn visit(&mut self, expr: &mut ExprKind) {
        super::with_stack(|| {
            match expr {
                ExprKind::Quote(_) => return,
                ExprKind::If(f) => {
                    let before = self.folds;
                    self.visit(&mut f.test_expr);
                    let test_folded = self.folds > before;
                    self.visit(&mut f.then_expr);
                    self.visit(&mut f.else_expr);
                    if let (true, ExprKind::Atom(Atom { syn, .. })) = (test_folded, &f.test_expr) {
                        if let Datum::BooleanLiteral(test) = syn.ty {
                            *expr = if test {
                                core::mem::take(&mut f.then_expr)
                            } else {
                                core::mem::take(&mut f.else_expr)
                            };
                        }
                    }
                    return;
                }
                ExprKind::Let(l) => self.visit_let(l),
                ExprKind::LambdaFunction(l) => self.visit_lambda_function(l),
                ExprKind::Begin(b) => self.visit_begin(b),
                ExprKind::Define(d) => self.visit_define(d),
                ExprKind::Set(s) => self.visit_set(s),
                ExprKind::Return(r) => self.visit_return(r),
                ExprKind::List(l) => self.visit_list(l),
                _ => return,
            }

            if let Some(folded) = self.fold(expr) {
                *expr = folded;
                self.folds += 1;
            }
        })
    }
}

// Whether `name` appears in `expr`, outside quoted data
fn mentions_name(expr: &ExprKind, name: InternedString) -> bool {
    struct Mentions {
        name: InternedString,
        found: bool,
    }
    impl super::VisitorMutUnit for Mentions {
        fn visit_quote(&mut self, _quote: &Quote) {}
        fn visit_atom(&mut self, a: &Atom) {
            self.found |= a.ident() == Some(&self.name);
        }
    }
    let mut m = Mentions { name, found: false };
    super::VisitorMutUnit::visit(&mut m, expr);
    m.found
}

struct LowerRestArguments<'a> {
    analysis: &'a Analysis,
    bindings: ScopeMap<InternedString, ExprKind, FxBuildHasher>,
    used_bindings: ScopeSet<InternedString, FxBuildHasher>,
    // Whether every argument of a const list in scope can be moved.
    movable: ScopeMap<InternedString, bool, FxBuildHasher>,
    // Const lists with an argument that can't be moved. Their arguments are
    // let bound first.
    needs_names: FxHashSet<InternedString>,
    // The names generated for those arguments.
    argument_names: FxHashSet<InternedString>,
    changed: bool,
}

impl<'a> LowerRestArguments<'a> {
    pub fn new(analysis: &'a Analysis) -> Self {
        Self {
            analysis,
            bindings: Default::default(),
            used_bindings: Default::default(),
            movable: Default::default(),
            needs_names: Default::default(),
            argument_names: Default::default(),
            changed: false,
        }
    }

    // Whether an argument gives the same result wherever it is evaluated, any
    // number of times. Lowering can move it under a branch, past other effects,
    // or into several places.
    fn can_move(&self, expr: &ExprKind) -> bool {
        match expr {
            ExprKind::Quote(_) => true,
            ExprKind::Atom(atom) => {
                let Some(name) = expr.atom_identifier() else {
                    return true;
                };

                if self.argument_names.contains(name) {
                    return true;
                }

                let Some(info) = self.analysis.get(&atom.syn) else {
                    return false;
                };

                let defined = info
                    .refers_to
                    .and_then(|id| self.analysis.info.get(&id))
                    .unwrap_or(info);

                !info.set_bang
                    && !defined.set_bang
                    && !matches!(
                        defined.kind,
                        IdentifierStatus::Global | IdentifierStatus::Free
                    )
            }
            _ => false,
        }
    }

    // The const list bound to `ident` if its arguments can be moved. Otherwise
    // marks it as needing names.
    // `plist-check-keywords` of a known argument list: true, or the check of just the
    // keywords that make it fail, which raises when it runs
    fn check_keywords(&self, l: &List) -> Option<ExprKind> {
        if l.first_ident() != Some(&*PRIM_PLIST_CHECK_KEYWORDS) {
            return None;
        }

        let args = self.bindings.get(l.get(1)?.atom_identifier()?)?.list()?;
        let ExprKind::Quote(declared) = l.get(2)? else {
            return None;
        };
        let declared = declared.expr.list()?;

        let mut seen = Vec::new();
        // Bound without its `#%const-list` head
        let mut iter = args.args.iter();

        while let Some(next) = iter.next() {
            let Some(keyword) = call_keyword(next) else {
                continue;
            };

            let undeclared = !declared
                .args
                .iter()
                .any(|x| x.atom_keyword() == Some(keyword));

            if undeclared || seen.contains(&keyword) {
                // A list of the keyword arguments, which a quoted one wouldn't be
                let mut given = thin_vec![
                    ExprKind::atom("#%prim.list"),
                    next.clone(),
                    ExprKind::bool_lit(false)
                ];
                if !undeclared {
                    given.extend([next.clone(), ExprKind::bool_lit(false)]);
                }

                let mut check = l.clone();
                check.args[1] = ExprKind::List(List::new(given));
                return Some(ExprKind::List(check));
            }

            seen.push(keyword);
            iter.next();
        }

        Some(ExprKind::bool_lit(true))
    }

    fn movable_const_list(&mut self, ident: &InternedString) -> Option<&List> {
        if !*self.movable.get(ident)? {
            self.needs_names.insert(*ident);
            return None;
        }

        self.bindings.get(ident).and_then(|x| x.list())
    }

    fn is_const_list(value: &ExprKind) -> bool {
        value.list().and_then(|x| x.first_ident()).copied() == Some(*PRIM_CONST_LIST)
    }

    // Rewrites
    //
    // (%plain-let ((a A) (args (#%prim.#%const-list X Y)) (b B)) body)
    //
    // into
    //
    // (%plain-let ((a A) (x X) (y Y) (b B))
    //   (%plain-let ((args (#%prim.#%const-list x y))) body))
    //
    // for the lists in `needs_names`, so each argument is evaluated once and in
    // order.
    fn name_arguments(&mut self, expr: &mut ExprKind) {
        let ExprKind::Let(l) = expr else {
            return;
        };

        let mut outer = Vec::with_capacity(l.bindings.len());
        let mut inner = Vec::new();

        for (key, mut value) in core::mem::take(&mut l.bindings) {
            let wanted = Self::is_const_list(&value)
                && key
                    .atom_identifier()
                    .is_some_and(|key| self.needs_names.remove(key));

            let ExprKind::List(list) = &mut value else {
                outer.push((key, value));
                continue;
            };

            if !wanted {
                outer.push((key, value));
                continue;
            }

            for arg in list.args.iter_mut().skip(1) {
                if self.can_move(arg) {
                    continue;
                }

                let name: InternedString =
                    format!("##rest-argument{}", SyntaxObjectId::fresh().0).into();
                self.argument_names.insert(name);

                let argument = core::mem::replace(arg, ExprKind::atom(name));
                outer.push((ExprKind::atom(name), argument));
            }

            inner.push((key, value));
        }

        let body = core::mem::take(&mut l.body_expr);
        l.bindings = outer;
        l.body_expr = ExprKind::Let(Box::new(Let::new(inner, body, l.location.clone())));
        self.changed = true;
    }

    // Also (apply f x ... list): the arguments before the list go first
    fn should_transform_let_apply(
        &mut self,
        apply_body: &mut List,
    ) -> Option<(InternedString, ExprKind, Vec<ExprKind>)> {
        let ident = apply_body.first_ident()?;
        if *ident == *PRIM_APPLY {
            /*
            Before:
            (%plain-let ((####args2 (#%prim.#%const-list
                         (#%prim.box 10)
                         (#%prim.box 20))))
                    (%plain-let ()
                      (#%prim.apply
                         (λ (##arg14 ##arg24)
                           (##mm5133__%#__displayln ##arg14 ##arg24))
                         ####args2)))

            After:
            (%plain-let ((##arg14 (#%prim.box 10))
                         (##arg24 (#%prim.box 20)))
                   (##mm5133__%#__displayln ##arg14 ##arg24))

            */

            if apply_body.args.len() < 3 {
                return None;
            }
            let last = apply_body.args.len() - 1;
            let ident = apply_body.get(last).and_then(|x| x.atom_syntax_object())?;
            let ty = ident.ty.identifier()?;
            // This refers to the actual interned string pointing to the
            // const list.

            if self.bindings.contains_key(ty) {
                let analysis = self.analysis.get(ident)?;
                let refers_to = analysis.refers_to;

                let original_ident = refers_to.and_then(|x| self.analysis.info.get(&x))?;
                if original_ident.usage_count == 1 {
                    let ty = *ty;

                    let given = last - 2 + self.bindings.get(&ty).and_then(|x| x.list())?.len();
                    match apply_body.args.get(1)? {
                        // Only lower when the argument count matches the
                        // parameters. Otherwise leave it to apply.
                        ExprKind::LambdaFunction(function) => {
                            if function.rest || function.args.len() != given {
                                return None;
                            }
                        }
                        // A named function, such as a case-lambda clause that
                        // was lifted to a global, becomes a plain call. The
                        // arguments can move, so evaluating them can't change
                        // what the name refers to, and a wrong count still
                        // raises when the call runs.
                        function if function.atom_identifier().is_some() => {}
                        _ => return None,
                    }

                    self.movable_const_list(&ty)?;

                    let leading = apply_body.args[2..last].to_vec();
                    let func = apply_body.args.get_mut(1);
                    if let Some(f) = func {
                        return Some((ty, std::mem::take(f), leading));
                    }
                }
            }
        }

        None
    }

    fn handle_plist_get_positional_arg_list(
        &mut self,
        binding_expr_replace: &mut Vec<(usize, ExprKind)>,
        index: usize,
        value: &ExprKind,
    ) -> Option<()> {
        let lst = value.list()?;

        let ident = lst.get(1)?.atom_identifier()?;
        let found_index = lst.get(2)?.int_literal()?;

        let const_list = self.movable_const_list(ident)?.clone();
        self.used_bindings.define(*ident);
        let mut iter = const_list.iter();

        let mut positional_arg_offset = 0;

        while let Some(next) = iter.next() {
            if call_keyword(next).is_some() {
                iter.next();
                continue;
            }

            if found_index == positional_arg_offset {
                let mut remaining = thin_vec![ExprKind::ident("#%prim.list"), next.clone()];
                while let Some(next) = iter.next() {
                    if call_keyword(next).is_some() {
                        iter.next();
                    } else {
                        remaining.push(next.clone());
                    }
                }
                let lst = ExprKind::List(List::new(remaining));

                // println!("plist-get-positional-arg-list: {}", lst);
                binding_expr_replace.push((index, lst));
                return Some(());
            }

            positional_arg_offset += 1;
        }

        let error = ExprKind::List(List::new(thin_vec![ExprKind::ident("#%prim.list"),]));
        binding_expr_replace.push((index, error));

        Some(())
    }

    fn handle_plist_get_positional_arg(
        &mut self,
        binding_expr_replace: &mut Vec<(usize, ExprKind)>,
        index: usize,
        value: &ExprKind,
    ) -> Option<()> {
        let lst = value.list()?;

        let ident = lst.get(1)?.atom_identifier()?;
        let found_index = lst.get(2)?.int_literal()?;

        let const_list = self.movable_const_list(ident)?.clone();
        self.used_bindings.define(*ident);
        let mut iter = const_list.iter();

        let mut positional_arg_offset = 0;

        while let Some(next) = iter.next() {
            if call_keyword(next).is_some() {
                iter.next();
                continue;
            }

            if found_index == positional_arg_offset {
                binding_expr_replace.push((index, next.clone()));
                return Some(());
            }

            positional_arg_offset += 1;
        }

        let error = call_error(ExprKind::string_lit("Missing positional arg".to_string()));
        binding_expr_replace.push((index, error));

        Some(())
    }

    fn handle_plist_get_kwarg(
        &mut self,
        binding_expr_replace: &mut Vec<(usize, ExprKind)>,
        index: usize,
        value: &ExprKind,
    ) -> Option<()> {
        let lst = value.list()?;

        let ident = lst.get(1)?.atom_identifier()?;
        let key = lst.get(2)?.atom_keyword()?;
        // The name is quoted, and the message is the one the primitive gives
        let func_name = match lst.get(3)? {
            ExprKind::Quote(q) => &q.expr,
            other => other,
        };

        let const_list = self.movable_const_list(ident)?.clone();
        self.used_bindings.define(*ident);
        let mut iter = const_list.iter();

        let sym = iter.find(|x| call_keyword(x) == Some(key));

        let mut missing_symbol_error = None;

        if sym.is_none() {
            missing_symbol_error = Some(call_error(ExprKind::string_lit(format!(
                "{} : Key not found: {}",
                func_name, key
            ))));
        }

        let value = iter
            .next()
            .cloned()
            .or(missing_symbol_error)
            .unwrap_or_else(|| {
                call_error(ExprKind::string_lit(format!(
                    "{} : Missing value for key: {}",
                    func_name, key
                )))
            });

        binding_expr_replace.push((index, value));

        Some(())
    }

    fn handle_plist_try_get_positional(
        &mut self,
        binding_expr_replace: &mut Vec<(usize, ExprKind)>,
        index: usize,
        value: &ExprKind,
    ) -> Option<()> {
        let lst = value.list()?;

        let ident = lst.get(1)?.atom_identifier()?;

        let int_index = lst.get(2)?.int_literal()?;
        let default_value = lst.get(3)?;

        let const_list = self.movable_const_list(ident)?.clone();
        self.used_bindings.define(*ident);
        let mut iter = const_list.iter();
        let mut positional_arg_offset = 0;

        while let Some(next) = iter.next() {
            if call_keyword(next).is_some() {
                iter.next();
            } else {
                if int_index == positional_arg_offset {
                    binding_expr_replace.push((index, next.clone()));
                    return Some(());
                }

                positional_arg_offset += 1;
            }
        }

        binding_expr_replace.push((index, default_value.clone()));

        Some(())
    }

    // An optional argument whose default is only evaluated when the argument
    // is missing: `(if (has? args which) (get args which) default)`. With
    // the arguments known, this is the argument or the default.
    fn handle_lazy_default(
        &mut self,
        binding_expr_replace: &mut Vec<(usize, ExprKind)>,
        index: usize,
        value: &ExprKind,
    ) -> Option<()> {
        let ExprKind::If(f) = value else {
            return None;
        };
        let test = f.test_expr.list()?;
        let has = test.first_ident()?;
        let ident = test.get(1)?.atom_identifier()?;

        if *has == *PRIM_PLIST_HAS_POSITIONAL {
            let int_index = test.get(2)?.int_literal()?;

            let const_list = self.movable_const_list(ident)?.clone();
            self.used_bindings.define(*ident);
            let mut iter = const_list.iter();
            let mut positional_arg_offset = 0;

            while let Some(next) = iter.next() {
                if call_keyword(next).is_some() {
                    iter.next();
                } else {
                    if int_index == positional_arg_offset {
                        binding_expr_replace.push((index, next.clone()));
                        return Some(());
                    }

                    positional_arg_offset += 1;
                }
            }

            binding_expr_replace.push((index, f.else_expr.clone()));
            Some(())
        } else if *has == *PRIM_PLIST_HAS_KWARG {
            let key = test.get(2)?.atom_keyword()?;

            let const_list = self.movable_const_list(ident)?.clone();
            self.used_bindings.define(*ident);
            let mut iter = const_list.iter();
            let expr_to_replace = iter
                .find(|x| x.atom_identifier() == Some(key) || call_keyword(x) == Some(key))
                .and_then(|_| iter.next())
                .unwrap_or(&f.else_expr);

            binding_expr_replace.push((index, expr_to_replace.clone()));
            Some(())
        } else {
            None
        }
    }

    fn handle_plist_try_get(
        &mut self,
        binding_expr_replace: &mut Vec<(usize, ExprKind)>,
        index: usize,
        value: &ExprKind,
    ) -> Option<()> {
        let lst = value.list()?;

        // Just replace it with the right thing:
        let ident = lst.get(1).and_then(|x| x.atom_identifier())?;

        // dbg!(lst.get(2)?);

        let key = lst.get(2)?.atom_keyword()?;
        let default_value = lst.get(3)?;

        let const_list = self.movable_const_list(ident)?.clone();
        self.used_bindings.define(*ident);
        let mut iter = const_list.iter();
        let expr_to_replace = iter
            .find(|x| x.atom_identifier() == Some(key) || call_keyword(x) == Some(key))
            .and_then(|_| iter.next())
            .unwrap_or(default_value);

        binding_expr_replace.push((index, expr_to_replace.clone()));

        Some(())
    }
}

impl<'a> VisitorMutRefUnit for LowerRestArguments<'a> {
    fn visit(&mut self, expr: &mut ExprKind) {
        crate::compiler::passes::with_stack(|| {
            match expr {
                ExprKind::If(f) => self.visit_if(f),
                ExprKind::Define(d) => self.visit_define(d),
                ExprKind::LambdaFunction(l) => {
                    crate::compiler::passes::with_stack(|| self.visit_lambda_function(l))
                }
                ExprKind::Begin(b) => self.visit_begin(b),
                ExprKind::Return(r) => self.visit_return(r),
                ExprKind::Quote(q) => self.visit_quote(q),
                ExprKind::Macro(m) => self.visit_macro(m),
                ExprKind::Atom(a) => self.visit_atom(a),
                ExprKind::List(l) => {
                    if let Some(checked) = self.check_keywords(l) {
                        *expr = checked;
                        self.changed = true;
                    } else {
                        self.visit_list(l)
                    }
                }
                ExprKind::SyntaxRules(s) => self.visit_syntax_rules(s),
                ExprKind::Set(s) => self.visit_set(s),
                ExprKind::Require(r) => self.visit_require(r),
                ExprKind::Let(l) => {
                    // A binding value is its own expression and can hold the shape
                    // this pass is looking for. Visit those in the enclosing scope, before
                    // this let's own bindings come into view.
                    for (_, value) in l.bindings.iter_mut() {
                        self.visit(value);
                    }

                    // Remove the bindings
                    let mut binding_indices_to_remove = Vec::new();

                    let mut binding_expr_replace = Vec::new();

                    // Getters in the binding values read lists bound further out, so
                    // handle them before this let's lists are in scope.
                    for (index, (_, value)) in l.bindings.iter().enumerate() {
                        if matches!(value, ExprKind::If(_)) {
                            self.handle_lazy_default(&mut binding_expr_replace, index, value);
                            continue;
                        }

                        let Some(getter) = value.list().and_then(|x| x.first_ident()) else {
                            continue;
                        };

                        // Constructing prim plist try get
                        if *getter == *PRIM_PLIST_TRY_GET {
                            self.handle_plist_try_get(&mut binding_expr_replace, index, value);
                        } else if *getter == *PRIM_PLIST_TRY_GET_POSITIONAL {
                            self.handle_plist_try_get_positional(
                                &mut binding_expr_replace,
                                index,
                                value,
                            );
                        } else if *getter == *PRIM_PLIST_GET_POSITIONAL_ARG_LIST {
                            self.handle_plist_get_positional_arg_list(
                                &mut binding_expr_replace,
                                index,
                                value,
                            );
                        } else if *getter == *PRIM_PLIST_GET_POSITIONAL_ARG {
                            self.handle_plist_get_positional_arg(
                                &mut binding_expr_replace,
                                index,
                                value,
                            );
                        } else if *getter == *PRIM_PLIST_GET_KWARG {
                            self.handle_plist_get_kwarg(&mut binding_expr_replace, index, value);
                        }
                    }

                    self.bindings.push_layer();
                    self.movable.push_layer();

                    for (key, value) in l.bindings.iter() {
                        let Some(key) = key.atom_identifier() else {
                            continue;
                        };

                        let Some(list) = value.list() else {
                            continue;
                        };

                        if Self::is_const_list(value) {
                            let movable = list.args.iter().skip(1).all(|arg| self.can_move(arg));
                            self.movable.define(*key, movable);
                            let expr: ThinVec<_> = list.args.get(1..).unwrap().into();
                            self.bindings.define(*key, ExprKind::List(List::new(expr)));
                        }
                    }

                    self.used_bindings.push_layer();

                    self.visit(&mut l.body_expr);

                    // Rest lists bound here that the body takes apart
                    let known: Vec<(InternedString, ThinVec<ExprKind>)> = l
                        .bindings
                        .iter()
                        .filter(|(_, value)| Self::is_const_list(value))
                        .filter(|(key, _)| {
                            key.atom_syntax_object()
                                .and_then(|x| self.analysis.get(x))
                                .is_some_and(|info| !info.set_bang)
                        })
                        .filter_map(|(key, value)| {
                            Some((*key.atom_identifier()?, value.list()?.args[1..].into()))
                        })
                        .collect();
                    for (name, args) in known {
                        let mut fold = FoldKnownList {
                            name,
                            args: &args,
                            folds: 0,
                        };
                        let mut body = l.body_expr.clone();
                        fold.visit(&mut body);
                        // Also drops a list nothing reads
                        let unused = !mentions_name(&body, name);
                        if (fold.folds > 0 || unused) && self.movable_const_list(&name).is_some() {
                            l.body_expr = body;
                            self.changed = true;
                            if unused {
                                self.used_bindings.define(name);
                            }
                        }
                    }

                    // The outer const list this apply was lowered from, if any.
                    let mut lowered_from_outer = None;

                    if let ExprKind::List(apply_body) = &mut l.body_expr {
                        if let Some((list_name, func, leading)) =
                            self.should_transform_let_apply(apply_body)
                        {
                            let arguments = self
                                .bindings
                                .get(&list_name)
                                .and_then(|x| x.list())
                                .map(|x| x.args.clone());

                            if let (Some(arguments), ExprKind::Atom(_)) = (&arguments, &func) {
                                self.used_bindings.define(list_name);

                                let bound_here = l
                                    .bindings
                                    .iter()
                                    .any(|(key, _)| key.atom_identifier() == Some(&list_name));
                                if !bound_here {
                                    lowered_from_outer = Some(list_name);
                                }

                                let mut call =
                                    ThinVec::with_capacity(leading.len() + arguments.len() + 1);
                                call.push(func);
                                call.extend(leading);
                                call.extend(arguments.iter().cloned());
                                l.body_expr = ExprKind::List(List::new(call));

                                self.changed = true;
                            } else if let (Some(arguments), ExprKind::LambdaFunction(f)) =
                                (arguments, func)
                            {
                                self.used_bindings.define(list_name);

                                let bound_here = l
                                    .bindings
                                    .iter()
                                    .any(|(key, _)| key.atom_identifier() == Some(&list_name));
                                if !bound_here {
                                    lowered_from_outer = Some(list_name);
                                }

                                // Bind the parameters in their own let, so this let's
                                // bindings stay in scope for the body.
                                let parameters = f
                                    .args
                                    .into_iter()
                                    .zip(leading.into_iter().chain(arguments))
                                    .collect::<Vec<_>>();
                                l.body_expr = ExprKind::Let(Box::new(Let::new(
                                    parameters,
                                    f.body,
                                    l.location.clone(),
                                )));

                                self.changed = true;
                            }
                        }
                    }

                    for (index, (key, _)) in l.bindings.iter().enumerate() {
                        if let Some(key) = key.atom_identifier() {
                            if self.used_bindings.contains(key) {
                                binding_indices_to_remove.push(index);
                            }
                        }
                    }

                    self.used_bindings.pop_layer();
                    self.bindings.pop_layer();
                    self.movable.pop_layer();

                    // The arguments moved into this let, so the outer let can drop
                    // the list.
                    if let Some(outer) = lowered_from_outer {
                        self.used_bindings.define(outer);
                    }

                    self.changed |=
                        !binding_indices_to_remove.is_empty() || !binding_expr_replace.is_empty();

                    for (index, value) in binding_expr_replace {
                        l.bindings[index].1 = value;
                    }

                    for index in binding_indices_to_remove.into_iter().rev() {
                        l.bindings.remove(index);
                    }

                    let wants_names = l.bindings.iter().any(|(key, value)| {
                        Self::is_const_list(value)
                            && key
                                .atom_identifier()
                                .is_some_and(|key| self.needs_names.contains(key))
                    });

                    // The binding values are already visited, so only visit the
                    // new inner let.
                    if wants_names {
                        self.name_arguments(expr);
                        if let ExprKind::Let(l) = expr {
                            self.visit(&mut l.body_expr);
                        }
                    }
                }
                ExprKind::Vector(v) => self.visit_vector(v),
            }
        })
    }
}

type BoxedCallSiteModifier<'a> =
    MutateCallSitesNonGlobal<'a, Box<dyn FnMut(&Analysis, &mut ExprKind)>>;

// Whether a call to one of some functions, by name or through the box holding it, passes a
// number of arguments it doesn't take
struct WrongArityCall<'r> {
    arities: &'r FxHashMap<InternedString, (usize, bool)>,
    // Names of the group a function or let around the call binds again
    shadowed: Vec<InternedString>,
    found: bool,
}

impl WrongArityCall<'_> {
    // The group names a binder binds again
    fn rebound(&self, binder: &ExprKind) -> Option<InternedString> {
        let binder = match binder {
            ExprKind::List(default) => default.args.first(),
            binder => Some(binder),
        };
        binder
            .and_then(ExprKind::atom_identifier)
            .copied()
            .filter(|x| self.arities.contains_key(x))
    }

    fn shadowing<'a>(&mut self, names: Vec<InternedString>, body: &'a ExprKind)
    where
        Self: VisitorMutUnitRef<'a>,
    {
        let depth = self.shadowed.len();
        self.shadowed.extend(names);
        self.visit(body);
        self.shadowed.truncate(depth);
    }
}

impl<'a> VisitorMutUnitRef<'a> for WrongArityCall<'_> {
    // A function or let that binds one of the names again calls its own by that name
    // A parameter's default sees the parameters before it
    fn visit_lambda_function(&mut self, l: &'a LambdaFunction) {
        let depth = self.shadowed.len();
        for arg in l.args.iter() {
            if let ExprKind::List(default) = arg {
                default.args.iter().skip(1).for_each(|x| self.visit(x));
            }
            if let Some(name) = self.rebound(arg) {
                self.shadowed.push(name);
            }
        }
        self.visit(&l.body);
        self.shadowed.truncate(depth);
    }

    fn visit_let(&mut self, l: &'a Let) {
        for (_, value) in l.bindings.iter() {
            self.visit(value);
        }
        let names = l.bindings.iter().filter_map(|(x, _)| self.rebound(x)).collect();
        self.shadowing(names, &l.body_expr);
    }

    fn visit_list(&mut self, l: &'a List) {
        let callee = match l.args.first() {
            Some(ExprKind::Atom(a)) => a.ident(),
            Some(ExprKind::List(f)) if f.first_ident().copied() == Some(*UNBOX) => {
                f.second_ident()
            }
            _ => None,
        };
        let callee = callee.filter(|x| !self.shadowed.contains(x));
        if let Some(&(params, rest)) = callee.and_then(|x| self.arities.get(x)) {
            let given = l.args.len() - 1;
            let takes = if rest {
                given + 1 >= params
            } else {
                given == params
            };
            self.found |= !takes;
        }
        for x in &l.args {
            self.visit(x);
        }
    }
}

struct LiftClosuresToGlobalScope<'a> {
    analysis: &'a Analysis,
    lifted_functions: Vec<ExprKind>,
    found_funcs: Vec<InternedString>,
    // Call sites are rewritten per let, but lifting moves code between lets. A
    // function lifted out of a nested let can call one lifted out of an
    // enclosing let, and the enclosing let's replacer won't visit that call.
    // Keeping every replacer allows a final pass over everything lifted,
    // whatever order the lets were processed in.
    pending_replacers: Vec<(ReplaceUnboxExpressions, BoxedCallSiteModifier<'a>)>,
    // Each lifted function's name, with the captured variables appended to its
    // parameters (and to every call to it), in order.
    lifted_captures: FxHashMap<InternedString, Vec<InternedString>>,
}

impl<'a> LiftClosuresToGlobalScope<'a> {
    pub fn new(analysis: &'a Analysis) -> Self {
        Self {
            analysis,
            lifted_functions: Vec::new(),
            found_funcs: Vec::new(),
            pending_replacers: Vec::new(),
            lifted_captures: FxHashMap::default(),
        }
    }

    fn perform_closure_lifting(&mut self, ol: &mut Let) {
        let mut changed = false;
        let mut replacers = Vec::new();

        let mut local_functions = Vec::new();

        if let ExprKind::Let(l) = &mut ol.body_expr {
            // Collect each of the bindings that might be potentially
            // lifted and captured, before we figure out what the things
            // that we need to remove are.

            let mut original_func_names = Vec::new();
            let mut captured_vars_set = Vec::new();

            let mut found_escape_checkers = Vec::new();

            // The bindings in this let are one letrec group. They are bound to
            // placeholders and then assigned, so they can see one another, and
            // they get lifted together. Gather the whole group up front so calls
            // between members don't count as escapes.
            let group: Vec<InternedString> = if let ExprKind::Begin(b) = &l.body_expr {
                b.exprs
                    .iter()
                    .filter_map(|expr| match expr {
                        ExprKind::List(sl) if sl.first_ident().copied() == Some(*SETBOX) => {
                            sl.third_ident().copied()
                        }
                        _ => None,
                    })
                    .collect()
            } else {
                Vec::new()
            };

            let group_boxes: Vec<InternedString> = if let ExprKind::Begin(b) = &l.body_expr {
                b.exprs
                    .iter()
                    .filter_map(|expr| match expr {
                        ExprKind::List(sl) if sl.first_ident().copied() == Some(*SETBOX) => {
                            sl.second_ident().copied()
                        }
                        _ => None,
                    })
                    .collect()
            } else {
                Vec::new()
            };

            for (variable, expression) in l.bindings.iter_mut() {
                if let ExprKind::LambdaFunction(_) = expression {
                    if let ExprKind::LambdaFunction(r) = expression {
                        let var = variable.atom_syntax_object().unwrap();
                        let info = self.analysis.get(var).unwrap();

                        let function_info = self.analysis.get_function_info(r).unwrap();

                        if crate::config::config().lift_debug {
                            let nm = variable.atom_identifier().unwrap().resolve().to_string();
                            if nm.contains("state") || nm.contains("scanner") {
                                eprintln!(
                                    "LIFT: {} captured={} usage_count={}",
                                    nm,
                                    function_info.captured_vars().len(),
                                    info.usage_count
                                );
                            }
                        }

                        // This is a lambda function. the temporary binding is only used once.
                        // The captured variables become parameters after the others, which
                        // a rest parameter has to stay after, so those aren't lifted.
                        if !function_info.captured_vars().is_empty()
                            && info.usage_count == 1
                            && !r.rest
                        {
                            let function_name = variable.atom_identifier().unwrap();

                            for var in function_info.captured_vars() {
                                if !captured_vars_set.contains(&var.0) {
                                    captured_vars_set.push(var.0);
                                }
                            }

                            if let ExprKind::Begin(b) = &mut l.body_expr {
                                let mut found_escape_checker: Option<
                                    CheckIdentifierOnlyOccursInUnboxCallPosition,
                                > = None;

                                for expr in b.exprs.iter_mut() {
                                    if let Some(found_escape_checker) = &mut found_escape_checker {
                                        if found_escape_checker.check(expr) {
                                            if crate::config::config().lift_debug {
                                                eprintln!("LIFT BAIL: escape in body expr");
                                            }
                                            return;
                                        }
                                    }

                                    if let ExprKind::List(l) = expr {
                                        if l.first_ident().copied() == Some(*SETBOX) {
                                            if l.third_ident() == Some(function_name) {
                                                // original loop name:
                                                let original_func_name =
                                                    l.second_ident().unwrap().clone();

                                                // Check that the original func name appeared in the outer lets
                                                for (ident, _) in ol.bindings.iter() {
                                                    let name = ident.atom_identifier().unwrap();

                                                    if original_func_name == *name {
                                                        found_escape_checker = Some(
                                                            CheckIdentifierOnlyOccursInUnboxCallPosition::new_with_group(
                                                                original_func_name,
                                                                group.clone(),
                                                                group_boxes.clone(),
                                                            ),
                                                        );

                                                        original_func_names
                                                            .push(original_func_name);
                                                    }
                                                }
                                            }
                                        }
                                    }
                                }

                                if let Some(ec) = found_escape_checker {
                                    found_escape_checkers.push(ec);
                                }
                            }
                        }
                    }
                }
            }

            for mut escape_checker in found_escape_checkers {
                if escape_checker.check_let(l) {
                    if crate::config::config().lift_debug {
                        eprintln!("LIFT BAIL: check_let escape");
                    }
                    return;
                }
            }

            // A call with the wrong number of arguments has to fail with the function's own
            // arity, which the captures lifting adds to its parameters would change
            {
                let mut arities = FxHashMap::default();
                for (variable, expression) in l.bindings.iter() {
                    if let (Some(name), ExprKind::LambdaFunction(f)) =
                        (variable.atom_identifier(), expression)
                    {
                        if let Some(index) = group.iter().position(|x| x == name) {
                            let arity = (f.args.len(), f.rest);
                            arities.insert(*name, arity);
                            if let Some(boxed) = group_boxes.get(index) {
                                arities.insert(*boxed, arity);
                            }
                        }
                    }
                }
                let mut calls = WrongArityCall {
                    arities: &arities,
                    shadowed: Vec::new(),
                    found: false,
                };
                // The group's own let binds the names, so its parts are looked at directly
                for (_, value) in l.bindings.iter() {
                    calls.visit(value);
                }
                calls.visit(&l.body_expr);
                if calls.found {
                    if crate::config::config().lift_debug {
                        eprintln!("LIFT BAIL: a call with the wrong number of arguments");
                    }
                    return;
                }
            }

            // Lifting turns captures into parameters that every call passes. A
            // group whose lifted functions would take too many stays as closures,
            // which capture once when they're made. Captures of the group's own
            // functions become direct calls, so they don't count.
            if let Some(max_arity) = crate::config::config()
                .lift_max_arity
                .filter(|cap| *cap > 0)
                .filter(|_| group.len() >= crate::config::config().lift_cap_min_group)
            {
                let widest = l
                    .bindings
                    .iter()
                    .filter_map(|(_, expression)| match expression {
                        ExprKind::LambdaFunction(r) => Some(r),
                        _ => None,
                    })
                    .filter_map(|r| {
                        let info = self.analysis.get_function_info(r)?;
                        let captures = info
                            .captured_vars()
                            .iter()
                            .filter(|(name, _)| {
                                !group.contains(name) && !group_boxes.contains(name)
                            })
                            .count();
                        Some(r.args.len() + captures)
                    })
                    .max()
                    .unwrap_or(0);
                if crate::config::config().lift_debug {
                    let names: Vec<String> = l
                        .bindings
                        .iter()
                        .filter_map(|(v, _)| v.atom_identifier().map(|n| n.resolve().to_string()))
                        .take(6)
                        .collect();
                    eprintln!(
                        "LIFT ARITY: widest={widest} max={max_arity} group={} {names:?}",
                        group.len()
                    );
                }
                if widest > max_arity {
                    return;
                }
            }

            let mut outer_inner_indexes = Vec::new();

            // for name in &original_func_names {
            //     println!("Original func names: {}", name);
            // }

            self.found_funcs.extend(original_func_names.iter().copied());

            // Inner let:
            for (inner_index, (variable, expression)) in l.bindings.iter_mut().enumerate() {
                if let ExprKind::LambdaFunction(r) = expression {
                    let var = variable.atom_syntax_object().unwrap();
                    let info = self.analysis.get(var).unwrap();
                    let id = r.syntax_object_id;

                    let function_info = self.analysis.get_function_info(r).unwrap();

                    // This is a lambda function. the temporary binding is only used once.
                    if !function_info.captured_vars().is_empty() && info.usage_count == 1 && !r.rest
                    {
                        let function_name = variable.atom_identifier().unwrap();

                        if let ExprKind::Begin(b) = &mut l.body_expr {
                            let mut calculated_replacer = None;
                            let mut index_to_remove = None;
                            let mut callsite_modifier = None;

                            let mut found_escape_checker: Option<
                                CheckIdentifierOnlyOccursInUnboxCallPosition,
                            > = None;

                            for (index, expr) in b.exprs.iter_mut().enumerate() {
                                if let Some(found_escape_checker) = &mut found_escape_checker {
                                    if found_escape_checker.check(expr) {
                                        return;
                                    }
                                }

                                if let ExprKind::List(l) = expr {
                                    if l.first_ident().copied() == Some(*SETBOX) {
                                        if l.third_ident() == Some(function_name) {
                                            // original loop name:
                                            let original_func_name =
                                                l.second_ident().unwrap().clone();

                                            // Check that the original func name appeared in the outer lets
                                            for (outer_index, (ident, _)) in
                                                ol.bindings.iter().enumerate()
                                            {
                                                let name = ident.atom_identifier().unwrap();

                                                if original_func_name == *name {
                                                    outer_inner_indexes
                                                        .push((outer_index, inner_index));

                                                    let mut escape_checker = CheckIdentifierOnlyOccursInUnboxCallPosition {
                                                        unbox_var: original_func_name,
                                                        escapes: false,
                                                        group: group.clone(),
                                                        group_boxes: group_boxes.clone(),
                                                        inside_lambda: false,
                                                    };

                                                    // First, check the function:
                                                    if escape_checker.check_function(expression) {
                                                        return;
                                                    }

                                                    found_escape_checker = Some(escape_checker);
                                                    index_to_remove = Some(index);
                                                }
                                            }
                                        }
                                    }
                                }
                            }

                            // If we've made it to this point, then we're good to go ahead and try:
                            for (index, expr) in b.exprs.iter_mut().enumerate() {
                                if let ExprKind::List(l) = expr {
                                    if l.first_ident().copied() == Some(*SETBOX) {
                                        if l.third_ident() == Some(function_name) {
                                            // original loop name:
                                            let original_func_name =
                                                l.second_ident().unwrap().clone();

                                            // Check that the original func name appeared in the outer lets
                                            for (ident, _) in &ol.bindings {
                                                let name = ident.atom_identifier().unwrap();

                                                if original_func_name == *name {
                                                    let name = generated_name(
                                                        |name, id| {
                                                            format!(
                                                                "##{}-closure-lifting-{}",
                                                                name, id
                                                            )
                                                        },
                                                        name.resolve(),
                                                        id,
                                                    );

                                                    // Replace these with a new name,
                                                    // we're going to lift the expression out
                                                    let mut replacer = ReplaceUnboxExpressions {
                                                        unbox_var: original_func_name,
                                                        ident: ExprKind::atom(name.clone()),
                                                    };

                                                    if let ExprKind::LambdaFunction(r) = expression
                                                    {
                                                        // Note: If the resulting function then has a
                                                        // free variable as a
                                                        // result of this, then we can't necessarily do this?
                                                        let mut pushed = Vec::new();
                                                        for i in &captured_vars_set {
                                                            if self.found_funcs.contains(i) {
                                                                continue;
                                                            }

                                                            r.args.push(ExprKind::atom(*i));
                                                            pushed.push(*i);
                                                        }
                                                        self.lifted_captures
                                                            .insert(name.as_str().into(), pushed);
                                                    } else {
                                                        return;
                                                    }

                                                    replacer.visit(expression);

                                                    // TODO: Modify the function to also have
                                                    // the additional args.
                                                    //
                                                    // Also, we'll need to check that the function
                                                    // does not escape in any way. If the function
                                                    // escapes, then we'll have to bail out of this
                                                    // lambda lifting since all the call sites cannot
                                                    // be known. The easiest way for us to check if
                                                    // the function escapes would be to just walk
                                                    // the AST here and see if its in any position
                                                    // that isn't just the callsite of a function,
                                                    // or if its in any position that isn't the call
                                                    // site for the remaining expressions within
                                                    // the function.

                                                    let func_names = self.found_funcs.clone();
                                                    let captured_values = captured_vars_set.clone();
                                                    let modifier: Box<
                                                        dyn FnMut(&Analysis, &mut ExprKind),
                                                    > = Box::new(
                                                        move |_: &Analysis, expr: &mut ExprKind| {
                                                            if let ExprKind::List(l) = expr {
                                                                for i in &captured_values {
                                                                    if func_names.contains(i) {
                                                                        continue;
                                                                    }

                                                                    // Note: the issue is here I believe.
                                                                    // If we've now modified a call site
                                                                    // for a function, then we're going
                                                                    // to need to make sure that _this_
                                                                    // function also has this variable
                                                                    // available to it as well, since it could
                                                                    // be free w.r.t the enclosing function.
                                                                    l.args.push(ExprKind::atom(*i));
                                                                }
                                                            }
                                                        },
                                                    );

                                                    let find_call_sites =
                                                        MutateCallSitesNonGlobal::new(
                                                            name,
                                                            &self.analysis,
                                                            modifier,
                                                        );

                                                    // find_call_sites.visit(expression);
                                                    calculated_replacer = Some(replacer);
                                                    index_to_remove = Some(index);
                                                    callsite_modifier = Some(find_call_sites);
                                                }
                                            }
                                        }
                                    }
                                }
                            }

                            if let Some(index_to_remove) = index_to_remove {
                                b.exprs.remove(index_to_remove);
                                let mut replacer = calculated_replacer.unwrap();
                                let mut callsite_modifier = callsite_modifier.unwrap();

                                // Rewriting happens once, globally, after the
                                // whole traversal, since appending the captured
                                // arguments is not idempotent.
                                let _ = (&mut replacer, &mut callsite_modifier);

                                // for (_, expr) in &mut l.bindings {
                                //     replacer.visit(expr);
                                //     callsite_modifier.visit(expr);
                                // }

                                let mut dummy = ExprKind::integer_literal(-1, Span::default());
                                core::mem::swap(expression, &mut dummy);
                                let span = dummy.span();

                                let define = ExprKind::Define(Box::new(Define::new(
                                    replacer.ident.clone(),
                                    dummy,
                                    SyntaxObject::new(Datum::Define, span),
                                )));

                                // Check that, if during the course of the action,
                                // we've introduce a new free variable,
                                // then we need to go and modify the callsites accordingly.

                                local_functions.push(define);
                                changed = true;

                                replacers.push((replacer, callsite_modifier));
                            }
                        }
                    }
                }
            }

            if changed {
                while let Some((outer, inner)) = outer_inner_indexes.pop() {
                    ol.bindings.remove(outer);
                    l.bindings.remove(inner);
                }
            }
        }

        // The lifted functions are not rewritten here. Appending the captured
        // arguments is not idempotent, so they are rewritten once, in the final
        // pass over everything lifted, which also reaches other lets.
        self.lifted_functions.append(&mut local_functions);

        // Held for the final pass over everything lifted, see `pending_replacers`.
        self.pending_replacers.append(&mut replacers);
    }
}

// TODO: If its _not_ a pure function, we need to both assert that the function
// does not escape, and then find the captured arguments, assert that those also
// are immutable captures, and then modify the callsites to pass in those variables
// as well.
struct LiftPureFunctionsToGlobalScope<'a> {
    analysis: &'a Analysis,
    lifted_functions: Vec<ExprKind>,
}

impl<'a> LiftPureFunctionsToGlobalScope<'a> {
    pub fn new(analysis: &'a Analysis) -> Self {
        Self {
            analysis,
            lifted_functions: Vec::new(),
        }
    }
}

/// Runs `f` with the globals the passes make named for the module with this
/// prefix, and numbered within it: a module's names are then the same whichever
/// process compiles it, so code inlined from it elsewhere keeps finding them
pub(crate) fn with_generated_name_suffix<T>(prefix: Option<String>, f: impl FnOnce() -> T) -> T {
    let suffix = prefix.map(|p| format!("@{p}")).unwrap_or_default();
    let outer = GENERATED_NAME_SUFFIX.with(|s| s.replace((suffix, 0)));
    let result = f();
    GENERATED_NAME_SUFFIX.with(|s| *s.borrow_mut() = outer);
    result
}

// A global's name: `make(name, id)` outside a module; in one, the name without
// the renamer's marks and a number within the module, then the module
fn generated_name(
    make: impl Fn(&str, String) -> String,
    name: &str,
    id: impl core::fmt::Display,
) -> String {
    GENERATED_NAME_SUFFIX.with(|s| {
        let mut s = s.borrow_mut();
        if s.0.is_empty() {
            return make(name, id.to_string());
        }
        s.1 += 1;
        let base = name
            .trim_start_matches('#')
            .trim_end_matches(|c: char| c.is_ascii_digit() || c == '_');
        format!("{}{}", make(&format!("##{base}"), s.1.to_string()), s.0)
    })
}

struct ReplaceUnboxExpressions {
    unbox_var: InternedString,
    ident: ExprKind,
}

impl VisitorMutRefUnit for ReplaceUnboxExpressions {
    fn visit(&mut self, expr: &mut ExprKind) {
        crate::compiler::passes::with_stack(|| match expr {
            ExprKind::If(f) => self.visit_if(f),
            ExprKind::Define(d) => self.visit_define(d),
            ExprKind::LambdaFunction(l) => {
                crate::compiler::passes::with_stack(|| self.visit_lambda_function(l))
            }
            ExprKind::Begin(b) => self.visit_begin(b),
            ExprKind::Return(r) => self.visit_return(r),
            ExprKind::Quote(q) => self.visit_quote(q),
            ExprKind::Macro(m) => self.visit_macro(m),
            ExprKind::Atom(a) => self.visit_atom(a),
            ExprKind::List(l) => {
                if l.first_ident().copied() == Some(*UNBOX) {
                    if l.second_ident().copied() == Some(self.unbox_var) {
                        *expr = self.ident.clone();
                        return;
                    }
                }

                self.visit_list(l)
            }
            ExprKind::SyntaxRules(s) => self.visit_syntax_rules(s),
            ExprKind::Set(s) => self.visit_set(s),
            ExprKind::Require(r) => self.visit_require(r),
            ExprKind::Let(l) => self.visit_let(l),
            ExprKind::Vector(v) => self.visit_vector(v),
        })
    }
}

// Every lifted function's rewrites in one walk: `(#%unbox v)` becomes the
// function's name, and then a call to one of the names gets its captured
// arguments. The same as running each replacer and then its call site modifier
// over everything in turn: a replacer only touches `(#%unbox v)` forms, a
// modifier only calls of its own name, and it looks at a call once the walk
// below it is done, so after the head has been renamed. When two replacers
// share a variable, the first does the replacing, as it would in turn.
struct LiftedRewrites<'r, 'a> {
    renames: FxHashMap<InternedString, ExprKind>,
    calls: FxHashMap<InternedString, Vec<usize>>,
    rewrites: &'r mut [(ReplaceUnboxExpressions, BoxedCallSiteModifier<'a>)],
}

impl<'r, 'a> LiftedRewrites<'r, 'a> {
    fn new(rewrites: &'r mut [(ReplaceUnboxExpressions, BoxedCallSiteModifier<'a>)]) -> Self {
        let mut renames = FxHashMap::default();
        let mut calls: FxHashMap<InternedString, Vec<usize>> = FxHashMap::default();
        for (index, (replacer, modifier)) in rewrites.iter().enumerate() {
            renames
                .entry(replacer.unbox_var)
                .or_insert_with(|| replacer.ident.clone());
            calls
                .entry(InternedString::from(modifier.name.as_str()))
                .or_default()
                .push(index);
        }
        LiftedRewrites {
            renames,
            calls,
            rewrites,
        }
    }
}

impl<'r, 'a> VisitorMutRefUnit for LiftedRewrites<'r, 'a> {
    fn visit(&mut self, expr: &mut ExprKind) {
        crate::compiler::passes::with_stack(|| match expr {
            ExprKind::If(f) => self.visit_if(f),
            ExprKind::Define(d) => self.visit_define(d),
            ExprKind::LambdaFunction(l) => {
                crate::compiler::passes::with_stack(|| self.visit_lambda_function(l))
            }
            ExprKind::Begin(b) => self.visit_begin(b),
            ExprKind::Return(r) => self.visit_return(r),
            ExprKind::Quote(q) => self.visit_quote(q),
            ExprKind::Macro(m) => self.visit_macro(m),
            ExprKind::Atom(a) => self.visit_atom(a),
            ExprKind::List(l) => {
                if l.first_ident().copied() == Some(*UNBOX) {
                    if let Some(ident) = l.second_ident().and_then(|v| self.renames.get(v)) {
                        *expr = ident.clone();
                        return;
                    }
                }

                self.visit_list(l);

                let head = match &*expr {
                    ExprKind::List(l) => l.first_ident().copied(),
                    _ => None,
                };
                if let Some(indexes) = head.and_then(|head| self.calls.get(&head)) {
                    for &index in indexes {
                        let modifier = &mut self.rewrites[index].1;
                        (modifier.func)(modifier.analysis, expr);
                    }
                }
            }
            ExprKind::SyntaxRules(s) => self.visit_syntax_rules(s),
            ExprKind::Set(s) => self.visit_set(s),
            ExprKind::Require(r) => self.visit_require(r),
            ExprKind::Let(l) => self.visit_let(l),
            ExprKind::Vector(v) => self.visit_vector(v),
        })
    }
}

struct CheckIdentifierOnlyOccursInUnboxCallPosition {
    unbox_var: InternedString,
    // Every function being lifted out of the same binding group. A call between
    // members is not an escape, since they all become globals together and the
    // call becomes a direct one. Only a lambda from outside the group can keep a
    // reference alive.
    group: Vec<InternedString>,
    // The placeholders the group is assigned into. Once the whole group is
    // lifted, a call through one of these is a direct call to a global, so it
    // is safe at any depth. Using one as a value is still an escape.
    group_boxes: Vec<InternedString>,
    escapes: bool,
    // Set while visiting a nested lambda. A call from inside one escapes.
    inside_lambda: bool,
}

impl CheckIdentifierOnlyOccursInUnboxCallPosition {
    fn new(unbox_var: InternedString) -> Self {
        Self {
            unbox_var,
            group: Vec::new(),
            group_boxes: Vec::new(),
            escapes: false,
            inside_lambda: false,
        }
    }

    fn new_with_group(
        unbox_var: InternedString,
        group: Vec<InternedString>,
        group_boxes: Vec<InternedString>,
    ) -> Self {
        Self {
            unbox_var,
            group,
            group_boxes,
            escapes: false,
            inside_lambda: false,
        }
    }

    fn check(&mut self, expr: &ExprKind) -> bool {
        self.escapes = false;
        self.inside_lambda = false;
        self.visit(expr);
        let res = self.escapes;
        self.escapes = false;
        res
    }

    // The lifted function is itself a lambda, so check one level in.
    fn check_function(&mut self, expr: &ExprKind) -> bool {
        self.escapes = false;
        self.inside_lambda = false;
        match expr {
            ExprKind::LambdaFunction(l) => self.visit(&l.body),
            other => self.visit(other),
        }
        let res = self.escapes;
        self.escapes = false;
        res
    }

    fn check_let(&mut self, expr: &Let) -> bool {
        self.escapes = false;
        self.inside_lambda = false;

        for (var, bound) in &expr.bindings {
            // Each function being lifted is itself a lambda, so its body is
            // checked one level in. Only a lambda nested deeper than it can keep
            // a reference alive past the frame. Every member of the group is
            // handled this way, so mutually recursive functions can lift.
            if var
                .atom_identifier()
                .is_some_and(|name| self.group.contains(name))
            {
                if let ExprKind::LambdaFunction(f) = bound {
                    self.visit(&f.body);
                    continue;
                }
            }

            self.visit(bound);
        }

        self.visit(&expr.body_expr);

        let res = self.escapes;
        self.escapes = false;
        res
    }
}

impl<'a> VisitorMutUnitRef<'a> for CheckIdentifierOnlyOccursInUnboxCallPosition {
    fn visit(&mut self, expr: &'a ExprKind) {
        crate::compiler::passes::with_stack(|| {
            match expr {
                ExprKind::If(f) => self.visit_if(f),
                ExprKind::Define(d) => self.visit_define(d),
                ExprKind::LambdaFunction(l) => {
                    crate::compiler::passes::with_stack(|| self.visit_lambda_function(l))
                }
                ExprKind::Begin(b) => self.visit_begin(b),
                ExprKind::Return(r) => self.visit_return(r),
                ExprKind::Quote(q) => self.visit_quote(q),
                ExprKind::Macro(m) => self.visit_macro(m),
                ExprKind::Atom(a) => self.visit_atom(a),
                ExprKind::List(l) => {
                    // A bare (unbox x) reached here is used as a value (returned,
                    // bound or stored), so the reference outlives what we can rewrite.
                    if l.first_ident().copied() == Some(*UNBOX)
                        && l.second_ident().copied() == Some(self.unbox_var)
                    {
                        if crate::config::config().lift_debug {
                            eprintln!("ESCAPE(as-value): {}", self.unbox_var.resolve());
                        }
                        self.escapes = true;
                        return;
                    }

                    // We've hit something like (unbox <foo>)
                    // but we need to make sure that this only happens in the call
                    // position, meaning if we hit the identifier in any other way,
                    // then we've escaped.
                    if let Some(ExprKind::List(il)) = l.first() {
                        if il.first_ident().copied() == Some(*UNBOX) {
                            if il.second_ident().copied() == Some(self.unbox_var) {
                                // A sibling calling this one is fine, since the whole
                                // group becomes globals together and the call becomes
                                // a direct one. That only applies to a mutually
                                // recursive group. For a lone function, a call from a
                                // deeper lambda can still outlive the frame.
                                let mutually_recursive = self.group_boxes.len() > 1
                                    && self.group_boxes.contains(&self.unbox_var);

                                if self.inside_lambda && !mutually_recursive {
                                    if crate::config::config().lift_debug {
                                        eprintln!(
                                            "ESCAPE(call-in-lambda): {} group={}",
                                            self.unbox_var.resolve(),
                                            self.group.len()
                                        );
                                    }
                                    self.escapes = true;
                                    return;
                                }

                                if let Some(rest) = l.args.get(1..) {
                                    for expr in rest {
                                        self.visit(expr);
                                    }
                                }

                                return;
                            }
                        }
                    }

                    if let Some(rest) = l.args.get(1..) {
                        for arg in rest {
                            if let ExprKind::List(il) = arg {
                                if il.first_ident().copied() == Some(*UNBOX) {
                                    if il.second_ident().copied() == Some(self.unbox_var) {
                                        if crate::config::config().lift_debug {
                                            eprintln!(
                                                "ESCAPE(as-argument): {}",
                                                self.unbox_var.resolve()
                                            );
                                        }
                                        self.escapes = true;
                                        return;
                                    }
                                }
                            }
                        }
                    }

                    // The assignment that fills in a group member's placeholder is
                    // its definition, so it doesn't count as a use
                    if l.first_ident().copied() == Some(*SETBOX)
                        && l.second_ident().copied() == Some(self.unbox_var)
                        && l.third_ident()
                            .is_some_and(|name| self.group.contains(name))
                    {
                        return;
                    }

                    self.visit_list(l);
                }
                ExprKind::SyntaxRules(s) => self.visit_syntax_rules(s),
                ExprKind::Set(s) => self.visit_set(s),
                ExprKind::Require(r) => self.visit_require(r),
                ExprKind::Let(l) => self.visit_let(l),
                ExprKind::Vector(v) => self.visit_vector(v),
            }
        })
    }

    // TODO: @Matt: We need to resolve this, and add better tests around
    // how this actually works!
    fn visit_atom(&mut self, a: &'a Atom) {
        if let Some(identifier) = a.ident() {
            if *identifier == self.unbox_var {
                self.escapes = true;
            }
        }
    }

    fn visit_lambda_function(&mut self, lambda_function: &'a LambdaFunction) {
        let previous = self.inside_lambda;
        self.inside_lambda = true;
        self.visit(&lambda_function.body);
        self.inside_lambda = previous;
    }
}

impl<'a> VisitorMutRefUnit for LiftClosuresToGlobalScope<'a> {
    fn visit_let(&mut self, ol: &mut Let) {
        /* We're looking for a specific pattern:

         (let ((outer 0))
          (let ((<foo> (lambda (...))))
               exprs ...

               Assuming <foo> is not used anywhere else in this body,
               then we can remove the (set! outer <foo>)
               and simply assign (lambda (...))
               to the original one since its not necessary anymore
               for it to be there.

               We can then find the call sites for <outer> and replace
               them to have the right stuff. Also, we'll find the outer
               call sites and fix them. If it escapes, then otherwise
               we're cooked

               (begin (set! outer <foo>)
                    ...)

               ))

        */

        // If we're at a nested let:
        // Meaning:
        //
        // (let ((...)) (let ((...)) exprs ...))
        self.perform_closure_lifting(ol);

        // Check where we're at, visit the children:

        ol.bindings.iter_mut().for_each(|x| {
            self.visit(&mut x.0);
            self.visit(&mut x.1)
        });
        self.visit(&mut ol.body_expr);
    }
}

fn atom(name: String) -> ExprKind {
    ExprKind::Atom(Atom::new(SyntaxObject::default(Datum::Identifier(
        name.into(),
    ))))
}

impl<'a> VisitorMutRefUnit for LiftPureFunctionsToGlobalScope<'a> {
    fn visit(&mut self, expr: &mut ExprKind) {
        crate::compiler::passes::with_stack(|| {
            match expr {
                ExprKind::If(f) => self.visit_if(f),
                ExprKind::Define(d) => self.visit_define(d),
                lambda @ ExprKind::LambdaFunction(_) => {
                    // Do this bottom up - visit the children and on the way up we're going to
                    // apply the transformation
                    if let ExprKind::LambdaFunction(l) = lambda {
                        for var in &mut l.args {
                            self.visit(var);
                        }
                        self.visit(&mut l.body);
                    }

                    if let ExprKind::LambdaFunction(l) = lambda {
                        if let Some(info) = self.analysis.get_function_info(l) {
                            // println!("depth: {}", info.depth);

                            // We don't need to lift top level functions to the top level already
                            if info.depth == 1 {
                                return;
                            }

                            for arg in info.arguments() {
                                if arg.1.mutated {
                                    return;
                                }
                            }

                            // If we have no captured variables, this is a pure function for our purposes
                            if info.captured_vars.is_empty() {
                                // TODO: If the function is of the shape:
                                // (lambda (x) (function-call x))
                                // Don't lift - just replace the lambda with the body, and replace the argument
                                // with the right thing

                                // Name the closure something mangled, but something we can refer to later
                                let constructed_name = generated_name(
                                    |_, id| format!("##__lifted_pure_function{}", id),
                                    "",
                                    l.syntax_object_id,
                                );

                                // Point the reference to a dummy list - this is just an ephemeral placeholder
                                let mut dummy = ExprKind::List(List::new(ThinVec::new()));

                                // Have the lambda now actually point to this dummy list
                                core::mem::swap(lambda, &mut dummy);

                                // Construct the global definition, this is something like
                                //
                                // (define ##__lifted_pure_function42 (lambda (x) 10))
                                //
                                // This is going to go into our vec of lifted functions
                                let constructed_definition =
                                    ExprKind::Define(Box::new(Define::new(
                                        atom(constructed_name.clone()),
                                        dummy,
                                        SyntaxObject::default(Datum::Define),
                                    )));

                                self.lifted_functions.push(constructed_definition);

                                // Now update the reference to just point straight to a variable reference
                                // This _should_ be globally unique
                                *lambda = atom(constructed_name);
                            }
                        }
                    }
                }
                ExprKind::Begin(b) => self.visit_begin(b),
                ExprKind::Return(r) => self.visit_return(r),
                ExprKind::Quote(q) => self.visit_quote(q),
                ExprKind::Macro(m) => self.visit_macro(m),
                ExprKind::Atom(a) => self.visit_atom(a),
                ExprKind::List(l) => {
                    if l.is_anonymous_function_call() {
                        if let Some((f, rest)) = l.args.split_first_mut() {
                            if let ExprKind::LambdaFunction(f) = f {
                                self.visit(&mut f.body);
                            }

                            for expr in rest {
                                self.visit(expr);
                            }
                        }
                    } else {
                        for expr in &mut l.args {
                            self.visit(expr);
                        }
                    }

                    // self.visit_list(l)
                }
                ExprKind::SyntaxRules(s) => self.visit_syntax_rules(s),
                ExprKind::Set(s) => self.visit_set(s),
                ExprKind::Require(r) => self.visit_require(r),
                ExprKind::Let(l) => self.visit_let(l),
                ExprKind::Vector(v) => self.visit_vector(v),
            }
        })
    }
}

struct ElideSingleArgumentLambdaApplications<'a> {
    analysis: &'a Analysis,
    re_run_analysis: bool,
}

impl<'a> VisitorMutRefUnit for ElideSingleArgumentLambdaApplications<'a> {
    fn visit(&mut self, expr: &mut ExprKind) {
        crate::compiler::passes::with_stack(|| match expr {
            ExprKind::If(f) => self.visit_if(f),
            ExprKind::Define(d) => self.visit_define(d),
            ExprKind::LambdaFunction(l) => {
                crate::compiler::passes::with_stack(|| self.visit_lambda_function(l))
            }
            ExprKind::Begin(b) => self.visit_begin(b),
            ExprKind::Return(r) => self.visit_return(r),
            ExprKind::Quote(q) => self.visit_quote(q),
            ExprKind::Macro(m) => self.visit_macro(m),
            ExprKind::Atom(a) => self.visit_atom(a),
            application @ ExprKind::List(_) => {
                if let ExprKind::List(l) = application {
                    for expr in &mut l.args {
                        self.visit(expr);
                    }

                    if !l.is_anonymous_function_call() {
                        return;
                    }

                    if l.args.len() != 2 {
                        return;
                    }

                    if l.args[1].atom_identifier().is_none() {
                        return;
                    }

                    let mut replacement: Option<ExprKind> = None;

                    if let ExprKind::LambdaFunction(lf) = &l.args[0] {
                        if lf.args.len() != 1 {
                            return;
                        }

                        if let Some(info) = self.analysis.get_function_info(lf) {
                            for arg in info.arguments() {
                                if arg.1.mutated {
                                    return;
                                }
                            }

                            if !info.captured_vars.is_empty() {
                                return;
                            }

                            if let ExprKind::List(lst) = &lf.body {
                                if lst.len() == 2
                                    && lst.args[0].atom_identifier().is_some()
                                    && lst.args[1].atom_identifier() == lf.args[0].atom_identifier()
                                {
                                    self.re_run_analysis = true;

                                    replacement = Some(lst.args[0].clone());
                                }
                            }
                        }
                    } else {
                        unreachable!();
                    }

                    if let Some(replacement) = replacement {
                        l.args[0] = replacement;
                    }
                }
            }
            ExprKind::SyntaxRules(s) => self.visit_syntax_rules(s),
            ExprKind::Set(s) => self.visit_set(s),
            ExprKind::Require(r) => self.visit_require(r),
            ExprKind::Let(l) => self.visit_let(l),
            ExprKind::Vector(v) => self.visit_vector(v),
        })
    }
}

fn box_argument(ident: ExprKind) -> ExprKind {
    ExprKind::List(List::new(thin_vec![ExprKind::atom("#%box"), ident]))
}

fn unbox_argument(ident: ExprKind) -> ExprKind {
    ExprKind::List(List::new(thin_vec![ExprKind::atom("#%unbox"), ident]))
}

fn setbox_argument(ident: ExprKind, expr: ExprKind) -> ExprKind {
    ExprKind::List(List::new(thin_vec![
        ExprKind::atom("#%set-box!"),
        ident,
        expr
    ]))
}

struct ReplaceSetOperationsWithBoxes<'a> {
    analysis: &'a Analysis,
    // Locals to box even though no closure captures them.
    assigned: FxHashSet<SyntaxObjectId>,
}

impl ReplaceSetOperationsWithBoxes<'_> {
    fn is_boxed(&self, syntax: &SyntaxObject) -> bool {
        self.analysis.get(syntax).is_some_and(|info| {
            info.kind == IdentifierStatus::HeapAllocated
                || info.refers_to.is_some_and(|id| self.assigned.contains(&id))
        })
    }

    fn binds_assigned(&self, var: &ExprKind) -> bool {
        var.atom_syntax_object()
            .is_some_and(|syntax| self.assigned.contains(&syntax.syntax_object_id))
    }
}

// Finds the locals assigned with `set!`. A continuation copies the stack, so
// a local assigned in its stack slot is reset when the continuation is
// entered again. A box is shared by every copy.
struct AssignedLocals<'a> {
    analysis: &'a Analysis,
    bound: FxHashSet<SyntaxObjectId>,
    assigned: FxHashSet<SyntaxObjectId>,
}

impl AssignedLocals<'_> {
    fn bind(&mut self, var: &ExprKind) {
        if let Some(syntax) = var.atom_syntax_object() {
            self.bound.insert(syntax.syntax_object_id);
        }
    }
}

impl VisitorMutRefUnit for AssignedLocals<'_> {
    fn visit_lambda_function(&mut self, lambda_function: &mut LambdaFunction) {
        for var in &lambda_function.args {
            self.bind(var);
        }
        self.visit(&mut lambda_function.body);
    }

    fn visit_let(&mut self, l: &mut Let) {
        for (var, value) in l.bindings.iter_mut() {
            self.bind(var);
            self.visit(value);
        }
        self.visit(&mut l.body_expr);
    }

    fn visit_set(&mut self, s: &mut crate::parser::ast::Set) {
        let target = s
            .variable
            .atom_syntax_object()
            .and_then(|syntax| self.analysis.get(syntax))
            .and_then(|info| info.refers_to);
        if let Some(target) = target {
            self.assigned.insert(target);
        }
        self.visit(&mut s.expr);
    }
}

impl<'a> VisitorMutRefUnit for ReplaceSetOperationsWithBoxes<'a> {
    fn visit(&mut self, expr: &mut ExprKind) {
        crate::compiler::passes::with_stack(|| {
            match expr {
                ExprKind::If(f) => self.visit_if(f),
                ExprKind::Define(d) => self.visit_define(d),
                ExprKind::LambdaFunction(l) => {
                    crate::compiler::passes::with_stack(|| self.visit_lambda_function(l))
                }
                ExprKind::Begin(b) => self.visit_begin(b),
                ExprKind::Return(r) => self.visit_return(r),
                ExprKind::Quote(_) => {}
                ExprKind::Macro(m) => self.visit_macro(m),
                ExprKind::Atom(a) => {
                    // Could also be captured?
                    if self.is_boxed(&a.syn) {
                        let mut dummy = ExprKind::List(List::new(ThinVec::new()));
                        core::mem::swap(&mut dummy, expr);

                        *expr = unbox_argument(dummy);
                    }
                }
                ExprKind::List(l) => self.visit_list(l),
                ExprKind::SyntaxRules(s) => self.visit_syntax_rules(s),
                ExprKind::Set(s) => {
                    let variable = s.variable.atom_syntax_object().unwrap();
                    if self.analysis.get(variable).is_some() && !self.is_boxed(variable) {
                        self.visit(&mut s.expr);

                        return;
                    }

                    // Go ahead and drop down the expression
                    self.visit(&mut s.expr);

                    let mut set_expr = ExprKind::List(List::empty());
                    core::mem::swap(&mut s.expr, &mut set_expr);

                    let mut dummy_ident = ExprKind::List(List::empty());
                    core::mem::swap(&mut dummy_ident, &mut s.variable);

                    let new_set_expr = setbox_argument(dummy_ident, set_expr);

                    *expr = new_set_expr;
                }
                ExprKind::Require(r) => self.visit_require(r),
                ExprKind::Let(l) => self.visit_let(l),
                ExprKind::Vector(v) => self.visit_vector(v),
            }
        })
    }

    fn visit_define(&mut self, define: &mut Define) {
        self.visit(&mut define.body);
    }

    // TODO: Implement the wrapper for lets here as well
    fn visit_let(&mut self, l: &mut Let) {
        l.bindings.iter_mut().for_each(|x| self.visit(&mut x.1));
        self.visit(&mut l.body_expr);

        let let_info = self.analysis.let_info.get(&l.syntax_object_id);

        if let Some(let_info) = let_info {
            let mut mutable_variables = Vec::new();

            // Which arguments do we need to wrap up
            for (var, _) in &l.bindings {
                if let Some(ident) = var.atom_identifier() {
                    if let Some((_, arg)) = let_info.arguments.iter().find(|x| *x.0 == *ident) {
                        if arg.captured && arg.mutated || self.binds_assigned(var) {
                            mutable_variables.push(var.clone());
                        }
                    }
                } else {
                    unreachable!()
                }
            }

            if !mutable_variables.is_empty() {
                // let mut body = ExprKind::List(List::new(Vec::new()));

                // core::mem::swap(&mut lambda_function.body, &mut body);

                // let wrapped_lambda = LambdaFunction::new(
                //     mutable_variables.clone(),
                //     body,
                //     lambda_function.location.clone(),
                // );

                // let mut new_expr = Vec::with_capacity(mutable_variables.len() + 1);

                // new_expr.push(ExprKind::LambdaFunction(Box::new(wrapped_lambda)));

                // // Box the values!
                // new_expr.extend(mutable_variables.into_iter().map(box_argument));

                // lambda_function.body = ExprKind::List(List::new(new_expr));

                let new_let = Let::new(
                    mutable_variables
                        .clone()
                        .into_iter()
                        .zip(mutable_variables.into_iter().map(box_argument))
                        .collect(),
                    core::mem::take(&mut l.body_expr),
                    l.location.clone(),
                );

                l.body_expr = new_let.into();
            }
        }
    }

    fn visit_lambda_function(&mut self, lambda_function: &mut LambdaFunction) {
        // Visit the body first, unwind the recursion on the way up
        self.visit(&mut lambda_function.body);

        let function_info = self
            .analysis
            .function_info
            .get(&lambda_function.syntax_object_id);

        if let Some(function_info) = function_info {
            let mut mutable_variables = ThinVec::new();

            // Which arguments do we need to wrap up
            for var in &lambda_function.args {
                if let Some(ident) = var.atom_identifier() {
                    if let Some((_, arg)) = function_info.arguments().iter().find(|x| x.0 == *ident)
                    {
                        if arg.captured && arg.mutated || self.binds_assigned(var) {
                            mutable_variables.push(var.clone());
                        }
                    }
                } else {
                    unreachable!()
                }
            }

            if !mutable_variables.is_empty() {
                let mut body = ExprKind::List(List::empty());

                core::mem::swap(&mut lambda_function.body, &mut body);

                let wrapped_lambda = LambdaFunction::new(
                    mutable_variables.clone(),
                    body,
                    lambda_function.location.clone(),
                );

                let mut new_expr = ThinVec::with_capacity(mutable_variables.len() + 1);

                new_expr.push(ExprKind::LambdaFunction(Box::new(wrapped_lambda)));

                // Box the values!
                new_expr.extend(mutable_variables.into_iter().map(box_argument));

                lambda_function.body = ExprKind::List(List::new(new_expr));
            }
        }
    }
}

struct LiftLocallyDefinedFunctions<'a> {
    analysis: &'a Analysis,
    lifted_functions: Vec<ExprKind>,
}

impl<'a> LiftLocallyDefinedFunctions<'a> {
    pub fn new(analysis: &'a Analysis) -> Self {
        Self {
            analysis,
            lifted_functions: Vec::new(),
        }
    }
}

impl<'a> VisitorMutRefUnit for LiftLocallyDefinedFunctions<'a> {
    fn visit_begin(&mut self, begin: &mut crate::parser::ast::Begin) {
        // Traverse down the tree first - start bubbling up the lifted functions
        // on the way back up
        for expr in &mut begin.exprs {
            self.visit(expr);
        }

        let mut functions: Vec<(usize, String, SyntaxObjectId)> = Vec::new();

        for (index, expr) in begin.exprs.iter().enumerate() {
            if let ExprKind::Define(define) = expr {
                let ident = define.name.atom_syntax_object().unwrap();
                if let Some(info) = define
                    .body
                    .lambda_function()
                    .and_then(|func| self.analysis.get_function_info(func))
                {
                    let ident_info = self.analysis.get(ident).unwrap();

                    if ident_info.depth > 1 {
                        if !info.captured_vars.is_empty() {
                            if log::log_enabled!(log::Level::Trace) {
                                log::trace!(
                                target: "lambda-lifting",
                                    "Found a local function which captures variables: {} - captures vars: {:#?}",
                                    define.name,
                                    info.captured_vars
                                );
                            }

                            // for (var, _) in info.captured_vars() {
                            // log::debug!(target: "lambda-lifting", "{}", var.resolve());
                            // }

                            if info.captured_vars().len() == 1 {
                                // TODO: Check if the number of captured vars is 1, and if that 1 is equivalent to the
                                // define name. If it is, then we should just mark this as a pure local function, because
                                // then we can lift it and be happy about it!

                                for (_, info) in info.captured_vars() {
                                    if info.id == define.name_id().unwrap() {
                                        log::trace!(target: "lambda-lifting", "Local define where it only captures itself!");

                                        functions.push((
                                            index,
                                            define.name.atom_identifier().unwrap().to_string(),
                                            define.name_id().unwrap(),
                                        ));
                                    }
                                }
                            }

                            // println!("{}", define.body);
                        } else {
                            log::trace!(target: "lambda-lifting", "Found a pure local function: {}", define.name);
                            functions.push((
                                index,
                                define.name.atom_identifier().unwrap().to_string(),
                                define.name_id().unwrap(),
                            ));
                        }
                    }
                }
            }
        }

        for (index, _name, _id) in functions.into_iter().rev() {
            // let constructed_name =
            //     "##lambda-lifting##".to_string() + &name + id.0.to_string().as_str();

            // let mut dummy_define = ExprKind::Define(Box::new(Define::new(
            //     ExprKind::atom(name),
            //     ExprKind::atom(constructed_name),
            //     SyntaxObject::default(Datum::Define),
            // )));

            // let mut removed_function = begin.exprs.get_mut(index).unwrap();

            // core::mem::swap(&mut dummy_define, &mut removed_function);

            let removed_function = begin.exprs.remove(index);
            self.lifted_functions.push(removed_function);
        }
    }
}

struct CollectReferences {
    idents: rustc_hash::FxHashSet<InternedString>,
}

impl<'a> VisitorMutUnitRef<'a> for CollectReferences {
    fn visit_atom(&mut self, a: &'a Atom) {
        // println!("collect references: {}", a);
        if let Datum::Identifier(ident) = a.syn.ty {
            // TODO: Figure out a better way to do this. Perhaps have 2 different interned
            // string namespaces? That way we don't have to mangle the strings?
            if ident.resolve().starts_with(MANGLER_PREFIX) {
                self.idents.insert(ident);
            }
        }
    }
}

/// Globals reassigned with `set!` somewhere inside a function body.
#[derive(Default)]
struct SetTargetsInFunctions {
    targets: FxHashSet<InternedString>,
    depth: usize,
}

impl<'a> VisitorMutUnitRef<'a> for SetTargetsInFunctions {
    fn visit_lambda_function(&mut self, lambda: &'a LambdaFunction) {
        self.depth += 1;
        self.visit(&lambda.body);
        self.depth -= 1;
    }

    fn visit_set(&mut self, s: &'a crate::parser::ast::Set) {
        if self.depth > 0 {
            if let Some(name) = s.variable.atom_identifier() {
                self.targets.insert(*name);
            }
        }

        self.visit(&s.expr);
    }
}

#[derive(Default)]
struct CollectIdentifiers {
    idents: FxHashSet<InternedString>,
}

impl<'a> VisitorMutUnitRef<'a> for CollectIdentifiers {
    fn visit_atom(&mut self, a: &'a Atom) {
        if let Datum::Identifier(ident) = a.syn.ty {
            self.idents.insert(ident);
        }
    }
}

/// See `box_mutated_module_globals`.
struct BoxModuleGlobals<'a> {
    analysis: &'a Analysis,
    boxed: &'a FxHashSet<InternedString>,
}

impl BoxModuleGlobals<'_> {
    fn refers_to_boxed(&self, expr: &ExprKind) -> bool {
        let ExprKind::Atom(a) = expr else {
            return false;
        };
        let Some(name) = a.ident() else {
            return false;
        };
        // A closure lifted above the define sees the global as free.
        self.boxed.contains(name)
            && self.analysis.get(&a.syn).is_none_or(|info| {
                matches!(info.kind, IdentifierStatus::Global | IdentifierStatus::Free)
            })
    }
}

impl VisitorMutRefUnit for BoxModuleGlobals<'_> {
    fn visit(&mut self, expr: &mut ExprKind) {
        crate::compiler::passes::with_stack(|| match expr {
            ExprKind::If(f) => self.visit_if(f),
            ExprKind::Define(d) => self.visit_define(d),
            ExprKind::LambdaFunction(l) => {
                crate::compiler::passes::with_stack(|| self.visit_lambda_function(l))
            }
            ExprKind::Begin(b) => self.visit_begin(b),
            ExprKind::Return(r) => self.visit_return(r),
            ExprKind::Quote(_) => {}
            ExprKind::Macro(m) => self.visit_macro(m),
            ExprKind::Atom(_) => {
                if self.refers_to_boxed(expr) {
                    let global = core::mem::replace(expr, ExprKind::List(List::empty()));
                    *expr = unbox_argument(global);
                }
            }
            ExprKind::List(l) => self.visit_list(l),
            ExprKind::SyntaxRules(s) => self.visit_syntax_rules(s),
            ExprKind::Set(s) => {
                self.visit(&mut s.expr);

                if self.refers_to_boxed(&s.variable) {
                    let value = core::mem::replace(&mut s.expr, ExprKind::List(List::empty()));
                    let global = core::mem::replace(&mut s.variable, ExprKind::List(List::empty()));
                    *expr = setbox_argument(global, value);
                }
            }
            ExprKind::Require(r) => self.visit_require(r),
            ExprKind::Let(l) => self.visit_let(l),
            ExprKind::Vector(v) => self.visit_vector(v),
        })
    }

    fn visit_define(&mut self, define: &mut Define) {
        self.visit(&mut define.body);

        if self.refers_to_boxed(&define.name) {
            let value = core::mem::replace(&mut define.body, ExprKind::List(List::empty()));
            define.body = box_argument(value);
        }
    }

    fn visit_lambda_function(&mut self, lambda: &mut LambdaFunction) {
        self.visit(&mut lambda.body);
    }

    fn visit_let(&mut self, l: &mut Let) {
        l.bindings.iter_mut().for_each(|x| self.visit(&mut x.1));
        self.visit(&mut l.body_expr);
    }
}

struct ReplaceBuiltinUsagesInsideMacros<'a> {
    identifiers_to_replace: &'a mut FxHashMap<InternedString, InternedString>,
    analysis: &'a Analysis,
    changed: bool,
}

impl<'a> VisitorMutRefUnit for ReplaceBuiltinUsagesInsideMacros<'a> {
    fn visit_define(&mut self, define: &mut Define) {
        self.visit(&mut define.body);
    }

    fn visit_quote(&mut self, _: &mut Quote) {}

    fn visit_atom(&mut self, a: &mut Atom) {
        if let Some(info) = self.analysis.get(&a.syn) {
            if info.kind != IdentifierStatus::Global && info.kind != IdentifierStatus::Free {
                return;
            }
        }

        if let Some(ident) = a.ident_mut() {
            if let Some(reserved) = self.identifiers_to_replace.get(ident) {
                *ident = *reserved;
                self.changed = true;
            }
        }
    }
}

struct FlattenModuleReferences<'a> {
    identifier_mapping: &'a mut FxHashMap<InternedString, (InternedString, SyntaxObjectId)>,
    proto_hash: InternedString,
}

impl<'a> VisitorMutRefUnit for FlattenModuleReferences<'a> {
    fn visit_atom(&mut self, a: &mut Atom) {
        if let Some(i) = a.ident_mut() {
            if let Some(value) = self.identifier_mapping.get(i) {
                *i = value.0;
            }
        }
    }

    fn visit_define(&mut self, define: &mut Define) {
        if let Some(name) = define.name.atom_identifier() {
            if name.resolve().starts_with("__module-##mm") {
                if let Some(func) = define.body.list().and_then(|x| x.first_ident()) {
                    if *func == self.proto_hash {
                        return;
                    }
                }
            }
        }

        self.visit(&mut define.body);
    }
}

struct ReplaceBuiltinUsagesWithReservedPrimitiveReferences<'a> {
    analysis: &'a Analysis,
    identifiers_to_replace: &'a mut FxHashMap<InternedString, InternedString>,
    // Prelude names that have been given another value at the top level.
    redefined_builtins: &'a FxHashSet<InternedString>,
    globals: &'a FxHashMap<InternedString, usize>,
    changed: bool,
}

impl<'a> ReplaceBuiltinUsagesWithReservedPrimitiveReferences<'a> {
    pub fn new(
        analysis: &'a Analysis,
        identifiers_to_replace: &'a mut FxHashMap<InternedString, InternedString>,
        redefined_builtins: &'a FxHashSet<InternedString>,
        globals: &'a FxHashMap<InternedString, usize>,
    ) -> Self {
        Self {
            analysis,
            identifiers_to_replace,
            redefined_builtins,
            globals,
            changed: false,
        }
    }

    fn reserved_name(&self, definition: Option<SyntaxObjectId>) -> Option<InternedString> {
        let name = self.analysis.info.get(&definition?)?.builtin_name?;
        Some(builtin_to_reserved(name.resolve()))
    }

    // A free reference to a prelude name, from a program rather than a module.
    // It is replaced with the reserved name when that is bound and nothing
    // has redefined the prelude name.
    fn replace_free_builtin(&mut self, ident: &mut InternedString) {
        if !crate::config::config().rewrite_program_builtins
            || self.redefined_builtins.contains(ident)
            || ident.resolve().starts_with("#%prim.")
        {
            return;
        }

        let reserved = builtin_to_reserved(ident.resolve());

        if self.globals.contains_key(&reserved) {
            *ident = reserved;
            self.changed = true;
        }
    }
}

impl<'a> VisitorMutRefUnit for ReplaceBuiltinUsagesWithReservedPrimitiveReferences<'a> {
    #[inline]
    fn visit_define(&mut self, define: &mut Define) {
        // Don't visit the name!
        self.visit(&mut define.body);
    }

    #[inline]
    fn visit_quote(&mut self, _quote: &mut Quote) {}

    fn visit_set(&mut self, s: &mut crate::parser::ast::Set) {
        // A free `set!` target keeps its name, so code generation still
        // rejects a `set!` of a builtin.
        let free_target = s
            .variable
            .atom_syntax_object()
            .and_then(|a| self.analysis.get(a))
            .is_some_and(|info| info.refers_to.is_none());

        if !free_target {
            self.visit(&mut s.variable);
        }
        self.visit(&mut s.expr);
    }

    fn visit_atom(&mut self, a: &mut Atom) {
        if let Some(info) = self.analysis.get(&a.syn) {
            // println!("Visiting: {}", a);
            // println!("{:#?}", info);

            // Don't even touch non globals
            if info.kind != IdentifierStatus::Global && info.kind != IdentifierStatus::Free {
                // println!("Skipping: {}", a);

                return;
            }

            // println!("Visiting: {}", a);
            // println!("{:#?}", info);

            // if a.ident()
            //     .map(|x| x.resolve().ends_with("get-test-mode"))
            //     .unwrap_or_default()
            // {
            // println!("Visiting: {}", a);
            // println!("{:#?}", info);
            // }

            if info.builtin && !info.is_shadowed && info.shadows.is_none() {
                // todo!()

                // println!("FOUND UNSHADOWED USAGE OF BUILTIN: {}", a);

                let is_free = info.refers_to.is_none();

                let reserved = self.reserved_name(info.refers_to);

                if let Some(ident) = a.ident_mut() {
                    if ident.resolve().contains(MANGLER_SEPARATOR) {
                        if let Some(reserved) = reserved {
                            self.identifiers_to_replace.insert(*ident, reserved);
                            *ident = reserved;
                            self.changed = true;
                        }
                    } else if is_free {
                        self.replace_free_builtin(ident);
                    }
                }
            } else {
                // Check if this _refers_ to a builtin
                // println!("Visiting: {}", a);
                // println!("{:#?}", info);

                if let Some(refers_to) = info.refers_to {
                    if let Some(info) = self.analysis.info.get(&refers_to) {
                        // println!("Visiting: {}", a);
                        // println!("{:#?}", info);
                        // println!("Self id: {}", refers_to);

                        if info.builtin && !info.is_shadowed && info.shadows.is_none() {
                            // todo!()

                            // println!("FOUND UNSHADOWED USAGE OF BUILTIN: {}", a);

                            let reserved = info
                                .builtin_name
                                .map(|name| builtin_to_reserved(name.resolve()));

                            if let Some(ident) = a.ident_mut() {
                                if ident.resolve().contains(MANGLER_SEPARATOR) {
                                    if let Some(reserved) = reserved {
                                        self.identifiers_to_replace.insert(*ident, reserved);
                                        *ident = reserved;
                                        self.changed = true;
                                    }
                                }
                            }
                        }
                    }
                }
            }
        }
    }
}

fn collect_redefined_builtins(expr: &ExprKind, redefined: &mut FxHashSet<InternedString>) {
    match expr {
        ExprKind::Define(define) => {
            if let Some(name) = define.name.atom_identifier() {
                // A prefixed `require-builtin` can bind a prelude name to
                // another builtin, as `string-` does `length` of steel/lists.
                let redefines = !is_a_builtin_definition(define)
                    || builtin_module_get_name(define).is_some_and(|builtin| builtin != *name);
                if redefines
                    && crate::steel_vm::primitives::PRELUDE_INTERNED_STRINGS
                        .with(|x| x.contains(name))
                {
                    redefined.insert(*name);
                }
            }
        }
        ExprKind::Begin(begin) => {
            for expr in &begin.exprs {
                collect_redefined_builtins(expr, redefined);
            }
        }
        _ => {}
    }
}

struct ExprContainsIds<'a> {
    analysis: &'a Analysis,
    ids: &'a SmallVec<[SyntaxObjectId; 8]>,
}

impl<'a> ExprContainsIds<'a> {
    pub fn contains(
        analysis: &'a Analysis,
        ids: &'a SmallVec<[SyntaxObjectId; 8]>,
        expr: &ExprKind,
    ) -> bool {
        matches!(
            ExprContainsIds { analysis, ids }.visit(expr),
            core::ops::ControlFlow::Break(_)
        )
    }
}

impl<'a> VisitorMutControlFlow for ExprContainsIds<'a> {
    fn visit_atom(&mut self, a: &Atom) -> core::ops::ControlFlow<()> {
        if let Some(refers_to) = self.analysis.get(&a.syn).and_then(|x| x.refers_to) {
            if self.ids.contains(&refers_to) {
                return core::ops::ControlFlow::Break(());
            }
        }

        core::ops::ControlFlow::Continue(())
    }
}

/// `STEEL_SIMPLIFY_OR=0` leaves `or`'s let binding in place.
fn simplify_or_enabled() -> bool {
    crate::config::config().simplify_or
}

/// Primitives that answer with `#true` / `#false` and nothing else.
///
/// Only used to decide whether `(or x y)` can drop its binding, so leaving
/// something out only costs a missed rewrite. Anything that can return a
/// non-boolean value (`car`, arithmetic, a user function) must stay off this
/// list, or `(or (car x) y)` would return `#true` instead of the element.
pub(crate) const BOOLEAN_PRIMITIVES: &[&str] = &[
    "null?",
    "empty?",
    "pair?",
    "list?",
    "not",
    "boolean?",
    "number?",
    "int?",
    "integer?",
    "float?",
    "string?",
    "symbol?",
    "char?",
    "vector?",
    "hash?",
    "function?",
    "procedure?",
    "even?",
    "odd?",
    "zero?",
    "equal?",
    "eq?",
    "eqv?",
    "=",
    "<",
    "<=",
    ">",
    ">=",
    "string=?",
    "string<?",
    "string>?",
    "char=?",
    "bytes?",
    "bytevector?",
    "continuation?",
    "exact?",
    "inexact?",
    "nan?",
    "infinite?",
    "positive?",
    "negative?",
    "cdr-null?",
];

/// The top level names that hold a struct's predicate, which is what the
/// `struct` form binds from `(list-ref (make-struct-type ...) 2)`, and the
/// names defined as one of those. A name that is assigned or defined twice
/// isn't one.
pub(crate) fn struct_predicate_names(exprs: &[ExprKind]) -> FxHashSet<InternedString> {
    #[derive(Default)]
    struct Collector {
        tables: FxHashSet<InternedString>,
        predicates: FxHashSet<InternedString>,
        defined: FxHashSet<InternedString>,
        unstable: FxHashSet<InternedString>,
    }

    impl Collector {
        fn top_level(&mut self, expr: &ExprKind) {
            match expr {
                ExprKind::Begin(b) => b.exprs.iter().for_each(|e| self.top_level(e)),
                ExprKind::Define(d) => {
                    let Some(name) = d.name.atom_identifier() else {
                        return;
                    };
                    if !self.defined.insert(*name) {
                        self.unstable.insert(*name);
                    }
                    match &d.body {
                        ExprKind::Atom(_) => {
                            if d.body
                                .atom_identifier()
                                .is_some_and(|alias| self.predicates.contains(alias))
                            {
                                self.predicates.insert(*name);
                            }
                        }
                        body => {
                            if is_call_to(body, &["#%prim.make-struct-type", "make-struct-type"])
                                .is_some()
                            {
                                self.tables.insert(*name);
                            } else if let Some([table, index]) =
                                is_call_to(body, &["#%prim.list-ref"])
                            {
                                if table
                                    .atom_identifier()
                                    .is_some_and(|table| self.tables.contains(table))
                                    && small_int(index) == Some(2)
                                {
                                    self.predicates.insert(*name);
                                }
                            }
                        }
                    }
                }
                _ => {}
            }
        }
    }

    impl<'a> VisitorMutUnitRef<'a> for Collector {
        fn visit_set(&mut self, s: &'a crate::parser::ast::Set) {
            if let Some(name) = s.variable.atom_identifier() {
                self.unstable.insert(*name);
            }
            self.visit(&s.expr);
        }
    }

    let mut collector = Collector::default();
    for expr in exprs {
        collector.visit(expr);
    }
    for expr in exprs {
        collector.top_level(expr);
    }

    let Collector {
        mut predicates,
        tables,
        unstable,
        ..
    } = collector;
    // An assigned table or alias source could have changed what a later
    // define saw, so drop everything when any of them is unstable.
    if tables
        .iter()
        .chain(predicates.iter())
        .any(|name| unstable.contains(name))
    {
        predicates.clear();
    }
    predicates
}

fn is_boolean_valued(
    expr: &ExprKind,
    bound: &FxHashSet<InternedString>,
    struct_predicates: &FxHashSet<InternedString>,
) -> bool {
    let ExprKind::List(l) = expr else {
        return false;
    };

    if l.first_ident()
        .is_some_and(|name| struct_predicates.contains(name))
    {
        return true;
    }

    // The operator is either bare or `#%prim.<name>`. A bare name the program
    // binds itself is not the builtin.
    let Some(name) = l.first().and_then(|op| called_primitive(op, bound)) else {
        return false;
    };

    BOOLEAN_PRIMITIVES.contains(&name)
}

/// Counts references to `var` inside `expr`.
struct CountReferences<'a> {
    var: &'a InternedString,
    count: usize,
}

impl<'a> VisitorMutUnitRef<'a> for CountReferences<'a> {
    fn visit_atom(&mut self, a: &'a Atom) {
        if a.ident() == Some(self.var) {
            self.count += 1;
        }
    }
}

fn reference_count(expr: &ExprKind, var: &InternedString) -> usize {
    let mut counter = CountReferences { var, count: 0 };
    counter.visit(expr);
    counter.count
}

/// Whether `l` is `(let ([z x]) (if z z y))` with no `z` in `y`, which is what
/// `(or x y)` expands to.
fn is_or_binding(l: &crate::parser::ast::Let) -> bool {
    let [(binding, _)] = l.bindings.as_slice() else {
        return false;
    };
    let Some(name) = binding.atom_identifier() else {
        return false;
    };
    let ExprKind::If(if_expr) = &l.body_expr else {
        return false;
    };
    // Any other reference would be left free once the binding is gone
    if_expr.test_expr.atom_identifier() == Some(name)
        && if_expr.then_expr.atom_identifier() == Some(name)
        && reference_count(&if_expr.else_expr, name) == 0
}

/// Drops the binding `or` introduces.
///
/// `(or x y)` expands to `(let ([z x]) (if z z y))`. The binding is there
/// because `or` returns the value of `x`, evaluated once, so `(or 5 #f)` is `5`.
/// `and` is plain `(if x y #f)`.
///
/// Two shapes can drop it:
///   * `x` is a variable or a constant, so re-evaluating it is free and gives
///     the same answer, giving `(if x x y)`.
///   * `x` is a boolean valued primitive, so its value is its truth, giving
///     `(if x #true y)`.
///
/// The binding costs more than a slot, since it also opens a scope.
pub(crate) struct SimplifyOrBindings {
    rewritten: usize,
    bound: FxHashSet<InternedString>,
    struct_predicates: FxHashSet<InternedString>,
}

impl SimplifyOrBindings {
    pub(crate) fn simplify(exprs: &mut Vec<ExprKind>) -> usize {
        let mut pass = Self {
            rewritten: 0,
            bound: bound_names(exprs),
            struct_predicates: struct_predicate_names(exprs),
        };
        for expr in exprs {
            pass.visit(expr);
        }
        pass.rewritten
    }

    /// The `(let ([z x]) (if z z y))` shape, or `None` if this is not one.
    fn rewrite(
        l: &mut crate::parser::ast::Let,
        bound: &FxHashSet<InternedString>,
        struct_predicates: &FxHashSet<InternedString>,
    ) -> Option<ExprKind> {
        if !is_or_binding(l) {
            return None;
        }
        let (_, value) = l.bindings.first()?;

        let cheap_to_repeat = matches!(value, ExprKind::Atom(_));
        if !cheap_to_repeat && !is_boolean_valued(value, bound, struct_predicates) {
            return None;
        }

        let ExprKind::If(mut if_expr) = core::mem::replace(&mut l.body_expr, ExprKind::empty())
        else {
            unreachable!("just matched on it")
        };

        let (_, value) = l.bindings.pop()?;

        if cheap_to_repeat {
            if_expr.then_expr = value.clone();
        } else {
            if_expr.then_expr = ExprKind::bool_lit(true);
        }
        if_expr.test_expr = value;

        Some(ExprKind::If(if_expr))
    }
}

impl VisitorMutRefUnit for SimplifyOrBindings {
    fn visit(&mut self, expr: &mut ExprKind) {
        crate::compiler::passes::with_stack(|| {
            match expr {
                ExprKind::If(f) => self.visit_if(f),
                ExprKind::Define(d) => self.visit_define(d),
                ExprKind::LambdaFunction(l) => {
                    crate::compiler::passes::with_stack(|| self.visit_lambda_function(l))
                }
                ExprKind::Begin(b) => self.visit_begin(b),
                ExprKind::Return(r) => self.visit_return(r),
                ExprKind::Quote(q) => self.visit_quote(q),
                ExprKind::Macro(m) => self.visit_macro(m),
                ExprKind::Atom(a) => self.visit_atom(a),
                ExprKind::List(l) => self.visit_list(l),
                ExprKind::SyntaxRules(s) => self.visit_syntax_rules(s),
                ExprKind::Set(s) => self.visit_set(s),
                ExprKind::Require(r) => self.visit_require(r),
                ExprKind::Vector(v) => self.visit_vector(v),
                ExprKind::Let(l) => {
                    // Inside out, since rewriting a nested `or` first can expose the
                    // outer one.
                    for (_, value) in l.bindings.iter_mut() {
                        self.visit(value);
                    }
                    self.visit(&mut l.body_expr);

                    if let Some(replacement) =
                        Self::rewrite(l, &self.bound, &self.struct_predicates)
                    {
                        *expr = replacement;
                        self.rewritten += 1;
                    }
                }
            }
        })
    }
}

/// Whether a constant is true or false in a test, or `None` for anything else.
fn constant_truth(expr: &ExprKind) -> Option<bool> {
    match expr {
        ExprKind::Atom(Atom { syn, .. }) => match &syn.ty {
            crate::parser::tokens::Datum::BooleanLiteral(b) => Some(*b),
            crate::parser::tokens::Datum::Number(_) | crate::parser::tokens::Datum::StringLiteral(_) | crate::parser::tokens::Datum::CharacterLiteral(_) => {
                Some(true)
            }
            _ => None,
        },
        ExprKind::Quote(q) => Some(constant_truth(&q.expr) != Some(false)),
        _ => None,
    }
}

/// Whether writing `expr` a second time costs next to nothing: a variable, a
/// constant, or a call on those.
fn small_enough_to_repeat(expr: &ExprKind) -> bool {
    let plain = |expr: &ExprKind| matches!(expr, ExprKind::Atom(_) | ExprKind::Quote(_));
    match expr {
        ExprKind::List(l) => l.args.len() <= 5 && l.args.iter().all(plain),
        other => plain(other),
    }
}

fn second_copy_of(expr: &ExprKind) -> ExprKind {
    let mut copy = expr.clone();
    RefreshVars.visit(&mut copy);
    copy
}

/// Branches on the parts of a test that is itself a branch.
///
/// `(if (and a b) x y)` gets here as `(if (if a b #f) x y)`, which makes a
/// boolean and then tests it. `(if a (if b x y) y)` branches once per part.
/// `(if (or a b) x y)` becomes `(if a x (if b x y))`, whatever `a` is, since
/// only its truth is used. One arm is written twice, so it has to be small.
pub(crate) struct BranchOnTestParts {
    rewritten: usize,
}

impl BranchOnTestParts {
    pub(crate) fn rewrite_tests(exprs: &mut Vec<ExprKind>) -> usize {
        let mut pass = Self { rewritten: 0 };
        for expr in exprs {
            pass.visit(expr);
        }
        pass.rewritten
    }

    fn branch_on_or(f: &mut crate::parser::ast::If) -> bool {
        let ExprKind::Let(l) = &mut f.test_expr else {
            return false;
        };
        if !is_or_binding(l) || !small_enough_to_repeat(&f.then_expr) {
            return false;
        }
        let ExprKind::If(inner) = core::mem::replace(&mut l.body_expr, ExprKind::empty()) else {
            unreachable!("just matched on it")
        };
        let (_, first) = l.bindings.pop().expect("an or binding has one");
        let otherwise = core::mem::replace(&mut f.else_expr, ExprKind::empty());
        f.else_expr = ExprKind::If(Box::new(crate::parser::ast::If::new(
            inner.else_expr,
            second_copy_of(&f.then_expr),
            otherwise,
            inner.location,
        )));
        f.test_expr = first;
        true
    }

    fn branch_on_if(f: &mut crate::parser::ast::If) -> bool {
        let ExprKind::If(inner) = &f.test_expr else {
            return false;
        };
        let truths = (
            constant_truth(&inner.then_expr),
            constant_truth(&inner.else_expr),
        );
        // The arm a constant part goes straight to is the one written twice
        let repeated = match truths {
            (Some(true), Some(false)) | (Some(false), Some(true)) => None,
            (Some(known), None) | (None, Some(known)) => {
                Some(if known { &f.then_expr } else { &f.else_expr })
            }
            _ => return false,
        };
        if repeated.is_some_and(|arm| !small_enough_to_repeat(arm)) {
            return false;
        }
        let copy = repeated.map(second_copy_of);

        let ExprKind::If(inner) = core::mem::replace(&mut f.test_expr, ExprKind::empty()) else {
            unreachable!("just matched on it")
        };
        let inner = *inner;
        f.test_expr = inner.test_expr;
        let rest = |part: ExprKind, f: &mut crate::parser::ast::If| {
            ExprKind::If(Box::new(crate::parser::ast::If::new(
                part,
                core::mem::replace(&mut f.then_expr, ExprKind::empty()),
                core::mem::replace(&mut f.else_expr, ExprKind::empty()),
                inner.location.clone(),
            )))
        };
        match truths {
            (Some(true), Some(false)) => {}
            (Some(false), Some(true)) => core::mem::swap(&mut f.then_expr, &mut f.else_expr),
            (Some(_), None) => {
                f.else_expr = rest(inner.else_expr, f);
                f.then_expr = copy.expect("copied above");
            }
            (None, Some(_)) => {
                f.then_expr = rest(inner.then_expr, f);
                f.else_expr = copy.expect("copied above");
            }
            _ => unreachable!("returned above"),
        }
        true
    }
}

impl VisitorMutRefUnit for BranchOnTestParts {
    fn visit_if(&mut self, f: &mut crate::parser::ast::If) {
        // The first part of the test can be a branch too
        while Self::branch_on_if(f) || Self::branch_on_or(f) {
            self.rewritten += 1;
        }
        self.visit(&mut f.test_expr);
        self.visit(&mut f.then_expr);
        self.visit(&mut f.else_expr);
    }
}

/// `STEEL_HOIST_CAR_ALL=1` hoists everywhere, not only in tail position.
fn hoist_tail_only() -> bool {
    !crate::config::config().hoist_car_all
}

/// Evaluates a `set-box!`'s value before its box, where computing the value
/// can spill the operand stack.
///
/// `(#%set-box! x e)` reads `x` first, so a `let`, an `if` or a call in `e`
/// finds the box already on the stack, and the jit has to give the stack an
/// owned copy of it. The same goes for the struct of a `#%mstruct-set!`. `(let ([t e]) (#%set-box! x t))` reads the box right
/// before the store, where the jit can use it in place. Reading `x` has no
/// effect, so evaluating `e` first is not observable.
struct SetBoxValueFirst {
    rewritten: usize,
}

impl SetBoxValueFirst {
    fn run(exprs: &mut Vec<ExprKind>) -> usize {
        let mut pass = Self { rewritten: 0 };
        for expr in exprs {
            pass.visit(expr);
        }
        pass.rewritten
    }

    /// Where the stored value sits in a `(#%set-box! box value)` or a
    /// `(#%mstruct-set! key struct index value)`, when what it is stored into
    /// is a plain variable.
    fn value_index(l: &crate::parser::ast::List) -> Option<usize> {
        match (l.first_ident().map(|x| x.resolve())?, l.args.len()) {
            ("#%set-box!" | "#%prim.set-box!", 3) if l.args[1].atom_identifier().is_some() => {
                Some(2)
            }
            ("#%mstruct-set!" | "#%prim.#%mstruct-set!", 5)
                if l.args[2].atom_identifier().is_some() =>
            {
                Some(4)
            }
            _ => None,
        }
    }

    /// Whether computing `expr` can spill the operand stack. A primitive call
    /// on plain operands can't. A lambda is left alone too, since a named
    /// `let` expands to `(#%set-box! box (λ ...))` and later passes look for
    /// that shape.
    fn spills(expr: &ExprKind) -> bool {
        match expr {
            ExprKind::Atom(_) | ExprKind::Quote(_) | ExprKind::LambdaFunction(_) => false,
            ExprKind::List(l) => match l.first_ident().map(|x| x.resolve()) {
                Some(head) if head.starts_with("#%prim.") || head == "#%unbox" => {
                    l.args[1..].iter().any(Self::spills)
                }
                _ => true,
            },
            _ => true,
        }
    }

    fn rewrite(&mut self, expr: &mut ExprKind) {
        let ExprKind::List(l) = expr else {
            return;
        };
        let Some(index) = Self::value_index(l) else {
            return;
        };
        if !Self::spills(&l.args[index]) {
            return;
        }

        let n = SET_BOX_VALUE_COUNTER.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        let binding = ExprKind::atom(InternedString::from(format!("##%set-box-value{n}")));

        let mut location = SyntaxObject::default(Datum::Let);
        location.set_span(l.location);
        let value = core::mem::replace(&mut l.args[index], binding.clone());
        let set = core::mem::replace(expr, ExprKind::empty());
        *expr = ExprKind::Let(Let::new(vec![(binding, value)], set, location).into());
        self.rewritten += 1;
    }
}

impl VisitorMutRefUnit for SetBoxValueFirst {
    fn visit_quote(&mut self, _quote: &mut crate::parser::ast::Quote) {}

    fn visit(&mut self, expr: &mut ExprKind) {
        crate::compiler::passes::with_stack(|| {
            match expr {
                ExprKind::If(f) => self.visit_if(f),
                ExprKind::Define(d) => self.visit_define(d),
                ExprKind::LambdaFunction(l) => {
                    crate::compiler::passes::with_stack(|| self.visit_lambda_function(l))
                }
                ExprKind::Begin(b) => self.visit_begin(b),
                ExprKind::Return(r) => self.visit_return(r),
                ExprKind::Quote(q) => self.visit_quote(q),
                ExprKind::Macro(m) => self.visit_macro(m),
                ExprKind::Atom(a) => self.visit_atom(a),
                ExprKind::List(l) => self.visit_list(l),
                ExprKind::SyntaxRules(s) => self.visit_syntax_rules(s),
                ExprKind::Set(s) => self.visit_set(s),
                ExprKind::Require(r) => self.visit_require(r),
                ExprKind::Let(l) => self.visit_let(l),
                ExprKind::Vector(v) => self.visit_vector(v),
            }
            self.rewrite(expr);
        })
    }
}

fn set_box_value_first_enabled() -> bool {
    crate::config::config().set_box_value_first
}

fn hoist_car_enabled() -> bool {
    crate::config::config().hoist_car
}

/// Reads of a variable that pure primitives can be reordered around.
pub(crate) const REORDERABLE_PRIMITIVES: &[&str] = &[
    "car",
    "cdr",
    "cons",
    "not",
    "null?",
    "pair?",
    "list?",
    "empty?",
    "eq?",
    "eqv?",
    "equal?",
    "+",
    "-",
    "*",
    "quotient",
    "remainder",
    "modulo",
    "=",
    "<",
    ">",
    "<=",
    ">=",
    "vector-ref",
    "length",
    "list-ref",
    "string-ref",
    "zero?",
    "even?",
    "odd?",
    "abs",
    "min",
    "max",
    "string?",
    "number?",
    "symbol?",
    "boolean?",
    "char?",
    "vector?",
    "string-length",
];

/// Every name bound anywhere in `exprs` (`define`s, `let` bindings, lambda
/// parameters). A bare name in this set is not the builtin of that name, since
/// a program (or a module it requires) can define its own `car`, and in a main
/// program that `car` is a top level define of the bare name.
pub(crate) fn bound_names(exprs: &[ExprKind]) -> FxHashSet<InternedString> {
    fn walk(expr: &ExprKind, out: &mut FxHashSet<InternedString>) {
        let bind = |name: &ExprKind, out: &mut FxHashSet<InternedString>| {
            if let Some(ident) = name.atom_identifier() {
                out.insert(*ident);
            }
        };
        match expr {
            ExprKind::Define(d) => {
                bind(&d.name, out);
                walk(&d.body, out);
            }
            ExprKind::Let(l) => {
                for (name, value) in &l.bindings {
                    bind(name, out);
                    walk(value, out);
                }
                walk(&l.body_expr, out);
            }
            ExprKind::LambdaFunction(l) => {
                for arg in &l.args {
                    bind(arg, out);
                }
                walk(&l.body, out);
            }
            ExprKind::If(i) => {
                walk(&i.test_expr, out);
                walk(&i.then_expr, out);
                walk(&i.else_expr, out);
            }
            ExprKind::Begin(b) => b.exprs.iter().for_each(|e| walk(e, out)),
            ExprKind::List(l) => l.args.iter().for_each(|e| walk(e, out)),
            ExprKind::Set(t) => walk(&t.expr, out),
            ExprKind::Return(r) => walk(&r.expr, out),
            _ => {}
        }
    }
    let mut out = FxHashSet::default();
    exprs.iter().for_each(|e| walk(e, &mut out));
    out
}

/// The builtin this application calls, if it is one, without its prefix, so
/// `(#%prim.car x)` is `car`. A bare `car` is the builtin only when nothing in
/// the program binds that name (`bound`, from [`bound_names`]).
fn called_primitive<'a>(expr: &'a ExprKind, bound: &FxHashSet<InternedString>) -> Option<&'a str> {
    let ident = expr.atom_identifier()?;
    let name = ident.resolve();
    if let Some(builtin) = name.strip_prefix("#%prim.") {
        return Some(builtin);
    }
    if bound.contains(ident) {
        return None;
    }
    Some(name)
}

/// `(car x)` / `(cdr x)` on a plain variable, with that variable.
fn list_accessor_on_var<'a>(
    expr: &'a ExprKind,
    op: &str,
    bound: &FxHashSet<InternedString>,
) -> Option<&'a InternedString> {
    let ExprKind::List(l) = expr else {
        return None;
    };
    if l.args.len() != 2 || called_primitive(l.args.first()?, bound) != Some(op) {
        return None;
    }
    l.args[1].atom_identifier()
}

/// Whether `expr` has no effects, so the arguments of one call can be evaluated
/// in any order. Reordering can only change which error a bad value raises.
fn is_reorderable(expr: &ExprKind, bound: &FxHashSet<InternedString>) -> bool {
    match expr {
        ExprKind::Atom(_) | ExprKind::Quote(_) => true,
        ExprKind::List(l) => match l.args.first().and_then(|op| called_primitive(op, bound)) {
            Some(name) if REORDERABLE_PRIMITIVES.contains(&name) => {
                l.args[1..].iter().all(|arg| is_reorderable(arg, bound))
            }
            _ => false,
        },
        _ => false,
    }
}

/// Replaces every `(car <var>)` with `replacement`, reporting how many.
struct ReplaceCarOf<'a> {
    var: &'a InternedString,
    replacement: &'a ExprKind,
    replaced: usize,
    bound: &'a FxHashSet<InternedString>,
}

impl VisitorMutRefUnit for ReplaceCarOf<'_> {
    // Skip quoted data like `'(car x)`.
    fn visit_quote(&mut self, _quote: &mut crate::parser::ast::Quote) {}

    fn visit(&mut self, expr: &mut ExprKind) {
        crate::compiler::passes::with_stack(|| {
            if list_accessor_on_var(expr, "car", self.bound) == Some(self.var) {
                *expr = self.replacement.clone();
                self.replaced += 1;
                return;
            }

            match expr {
                ExprKind::If(f) => self.visit_if(f),
                ExprKind::Define(d) => self.visit_define(d),
                ExprKind::LambdaFunction(l) => {
                    crate::compiler::passes::with_stack(|| self.visit_lambda_function(l))
                }
                ExprKind::Begin(b) => self.visit_begin(b),
                ExprKind::Return(r) => self.visit_return(r),
                ExprKind::Quote(q) => self.visit_quote(q),
                ExprKind::Macro(m) => self.visit_macro(m),
                ExprKind::Atom(a) => self.visit_atom(a),
                ExprKind::List(l) => self.visit_list(l),
                ExprKind::SyntaxRules(s) => self.visit_syntax_rules(s),
                ExprKind::Set(t) => self.visit_set(t),
                ExprKind::Require(r) => self.visit_require(r),
                ExprKind::Let(l) => self.visit_let(l),
                ExprKind::Vector(v) => self.visit_vector(v),
            }
        })
    }
}

/// Binds `(car x)` before a call that also passes `(cdr x)`, so that the
/// `cdr` becomes `x`'s last use.
///
/// `(loop (cdr l) (+ acc (car l)))` reads `l` after the `cdr`, so the `cdr`
/// has to build a new list. Hoisting gives
/// `(let ([t (car l)]) (loop (cdr l) (+ acc t)))`, where the `cdr` owns the
/// only remaining reference and can advance in place. This is also the shape
/// that lets a jit list cursor carry across the loop.
///
/// Only fires where every argument is effect-free, so the reordering can only
/// change which error a non-list would raise.
pub(crate) struct HoistCarBeforeCdr {
    rewritten: usize,
    // Whether the expression being visited is in tail position. A tail call
    // passing `(cdr x)` is a loop step, where the in-place cdr pays for the
    // added binding. In `(cons (car x) (f (cdr x)))` the binding is pure cost.
    in_tail: bool,
    tail_only: bool,
    // The function being defined. Only its own recursive calls are rewritten,
    // since a loop owns the list it is walking after its first step and the
    // `cdr` can advance in place. A list handed to another function is usually
    // still shared, so the `cdr` allocates either way.
    enclosing: Vec<InternedString>,
    // Names the program binds itself, see `called_primitive`.
    bound: FxHashSet<InternedString>,
}

impl HoistCarBeforeCdr {
    pub(crate) fn hoist(exprs: &mut Vec<ExprKind>) -> usize {
        let mut pass = Self {
            rewritten: 0,
            in_tail: true,
            tail_only: hoist_tail_only(),
            enclosing: Vec::new(),
            bound: bound_names(exprs),
        };
        for expr in exprs {
            pass.visit(expr);
        }
        pass.rewritten
    }

    /// Whether a hoist here pays for its binding, see `in_tail`.
    fn worth_hoisting(&self, calls_self: bool) -> bool {
        !self.tail_only || (self.in_tail && calls_self)
    }

    fn is_self_call(&self, callee: &ExprKind) -> bool {
        match (callee.atom_identifier(), self.enclosing.last()) {
            (Some(name), Some(enclosing)) => name == enclosing,
            _ => false,
        }
    }

    /// The variable to hoist `(car ...)` of, for this call.
    fn candidate(&self, l: &crate::parser::ast::List) -> Option<InternedString> {
        // A complex callee would be evaluated after the hoisted read.
        let callee = l.args.first()?;
        if callee.atom_identifier().is_none() || l.args.len() < 3 {
            return None;
        }
        if !l.args[1..]
            .iter()
            .all(|arg| is_reorderable(arg, &self.bound))
        {
            return None;
        }

        for (i, arg) in l.args.iter().enumerate().skip(1) {
            let Some(var) = list_accessor_on_var(arg, "cdr", &self.bound) else {
                continue;
            };
            let later = &l.args[i + 1..];

            // Every later mention of the variable has to be a `(car x)` that
            // moves out with the hoist. Any other mention keeps the `cdr` from
            // being the last use.
            let mentions: usize = later.iter().map(|e| reference_count(e, var)).sum();
            let cars: usize = later
                .iter()
                .map(|e| count_car_of(e, var, &self.bound))
                .sum();
            if cars > 0 && cars == mentions && self.worth_hoisting(self.is_self_call(callee)) {
                return Some(*var);
            }
        }

        None
    }

    /// The same shape as a `let`'s bindings, which is what a call becomes once
    /// it is inlined, e.g. `(let ([rest (cdr l)] [acc (+ acc (car l))]) ...)`.
    /// Values are evaluated in order, so a `car` after the `cdr` costs the
    /// same as it does in a call.
    fn candidate_let(&self, l: &crate::parser::ast::Let) -> Option<InternedString> {
        if !l
            .bindings
            .iter()
            .all(|(_, value)| is_reorderable(value, &self.bound))
        {
            return None;
        }

        for (i, (_, value)) in l.bindings.iter().enumerate() {
            let Some(var) = list_accessor_on_var(value, "cdr", &self.bound) else {
                continue;
            };

            // A read from the body keeps the list alive past the `cdr` too,
            // and this rewrite cannot hoist that one out.
            if reference_count(&l.body_expr, var) != 0 {
                continue;
            }

            let later = &l.bindings[i + 1..];
            let mentions: usize = later.iter().map(|(_, v)| reference_count(v, var)).sum();
            let cars: usize = later
                .iter()
                .map(|(_, v)| count_car_of(v, var, &self.bound))
                .sum();
            let recurses = self
                .enclosing
                .last()
                .is_some_and(|name| reference_count(&l.body_expr, name) > 0);
            if cars > 0 && cars == mentions && self.worth_hoisting(recurses) {
                return Some(*var);
            }
        }

        None
    }

    fn rewrite(&self, expr: &mut ExprKind) -> bool {
        let var = match expr {
            ExprKind::List(l) => self.candidate(l),
            ExprKind::Let(l) => self.candidate_let(l),
            _ => None,
        };
        let Some(var) = var else {
            return false;
        };

        let n = CAR_HOIST_COUNTER.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        let name = InternedString::from(format!("##%car-hoist{n}"));
        let binding = ExprKind::atom(name);

        let mut location = SyntaxObject::default(Datum::Let);
        let mut replacer = ReplaceCarOf {
            var: &var,
            replacement: &binding,
            replaced: 0,
            bound: &self.bound,
        };
        match expr {
            ExprKind::List(l) => {
                location.set_span(l.location);
                for arg in l.args.iter_mut().skip(1) {
                    replacer.visit(arg);
                }
            }
            // Use an enclosing `let`, since a `let` binds in parallel and its
            // own bindings cannot see each other.
            ExprKind::Let(l) => {
                location.set_span(l.location.span);
                for (_, value) in l.bindings.iter_mut() {
                    replacer.visit(value);
                }
            }
            _ => unreachable!("matched above"),
        }
        debug_assert!(replacer.replaced > 0);

        let value = ExprKind::List(crate::parser::ast::List::new(thin_vec![
            ExprKind::ident("#%prim.car"),
            ExprKind::atom(var),
        ]));

        let call = core::mem::replace(expr, ExprKind::empty());
        *expr = ExprKind::Let(Let::new(vec![(binding, value)], call, location).into());
        true
    }
}

fn count_car_of(expr: &ExprKind, var: &InternedString, bound: &FxHashSet<InternedString>) -> usize {
    struct Counter<'a> {
        var: &'a InternedString,
        count: usize,
        bound: &'a FxHashSet<InternedString>,
    }
    impl VisitorMutUnitRef<'_> for Counter<'_> {
        fn visit_quote(&mut self, _quote: &crate::parser::ast::Quote) {}

        fn visit(&mut self, expr: &ExprKind) {
            crate::compiler::passes::with_stack(|| {
                if list_accessor_on_var(expr, "car", self.bound) == Some(self.var) {
                    self.count += 1;
                    return;
                }

                match expr {
                    ExprKind::If(f) => self.visit_if(f),
                    ExprKind::Define(d) => self.visit_define(d),
                    ExprKind::LambdaFunction(l) => {
                        crate::compiler::passes::with_stack(|| self.visit_lambda_function(l))
                    }
                    ExprKind::Begin(b) => self.visit_begin(b),
                    ExprKind::Return(r) => self.visit_return(r),
                    ExprKind::Quote(q) => self.visit_quote(q),
                    ExprKind::Macro(m) => self.visit_macro(m),
                    ExprKind::Atom(a) => self.visit_atom(a),
                    ExprKind::List(l) => self.visit_list(l),
                    ExprKind::SyntaxRules(sr) => self.visit_syntax_rules(sr),
                    ExprKind::Set(t) => self.visit_set(t),
                    ExprKind::Require(r) => self.visit_require(r),
                    ExprKind::Let(l) => self.visit_let(l),
                    ExprKind::Vector(v) => self.visit_vector(v),
                }
            })
        }
    }
    let mut counter = Counter {
        var,
        count: 0,
        bound,
    };
    counter.visit(expr);
    counter.count
}

impl VisitorMutRefUnit for HoistCarBeforeCdr {
    fn visit_quote(&mut self, _quote: &mut crate::parser::ast::Quote) {}

    fn visit_define(&mut self, define: &mut crate::parser::ast::Define) {
        let named = define.name.atom_identifier().copied();
        if let Some(name) = named {
            self.enclosing.push(name);
        }
        let outer = core::mem::replace(&mut self.in_tail, false);
        self.visit(&mut define.body);
        self.in_tail = outer;
        if named.is_some() {
            self.enclosing.pop();
        }
    }

    fn visit_lambda_function(&mut self, lambda: &mut crate::parser::ast::LambdaFunction) {
        let outer = core::mem::replace(&mut self.in_tail, true);
        self.visit(&mut lambda.body);
        self.in_tail = outer;
    }

    // Both arms of an `if` inherit its position, the test doesn't.
    fn visit_if(&mut self, f: &mut crate::parser::ast::If) {
        let tail = self.in_tail;
        self.in_tail = false;
        self.visit(&mut f.test_expr);
        self.in_tail = tail;
        self.visit(&mut f.then_expr);
        self.in_tail = tail;
        self.visit(&mut f.else_expr);
        self.in_tail = tail;
    }

    // Only the last expression of a `begin` is.
    fn visit_begin(&mut self, begin: &mut crate::parser::ast::Begin) {
        let tail = self.in_tail;
        let last = begin.exprs.len().saturating_sub(1);
        for (i, expr) in begin.exprs.iter_mut().enumerate() {
            self.in_tail = tail && i == last;
            self.visit(expr);
        }
        self.in_tail = tail;
    }

    // A `let`'s body is, its bindings' values aren't.
    fn visit_let(&mut self, l: &mut crate::parser::ast::Let) {
        let tail = self.in_tail;
        for (_, value) in l.bindings.iter_mut() {
            self.in_tail = false;
            self.visit(value);
        }
        self.in_tail = tail;
        self.visit(&mut l.body_expr);
        self.in_tail = tail;
    }

    // Arguments are evaluated before the call, so they are never in tail position.
    fn visit_list(&mut self, l: &mut crate::parser::ast::List) {
        let tail = self.in_tail;
        for expr in l.args.iter_mut() {
            self.in_tail = false;
            self.visit(expr);
        }
        self.in_tail = tail;
    }

    fn visit(&mut self, expr: &mut ExprKind) {
        crate::compiler::passes::with_stack(|| {
            match expr {
                ExprKind::If(f) => self.visit_if(f),
                ExprKind::Define(d) => self.visit_define(d),
                ExprKind::LambdaFunction(l) => {
                    crate::compiler::passes::with_stack(|| self.visit_lambda_function(l))
                }
                ExprKind::Begin(b) => self.visit_begin(b),
                ExprKind::Return(r) => self.visit_return(r),
                ExprKind::Quote(q) => self.visit_quote(q),
                ExprKind::Macro(m) => self.visit_macro(m),
                ExprKind::Atom(a) => self.visit_atom(a),
                ExprKind::List(l) => self.visit_list(l),
                ExprKind::SyntaxRules(s) => self.visit_syntax_rules(s),
                ExprKind::Set(t) => self.visit_set(t),
                ExprKind::Require(r) => self.visit_require(r),
                ExprKind::Let(l) => self.visit_let(l),
                ExprKind::Vector(v) => self.visit_vector(v),
            }

            if self.rewrite(expr) {
                self.rewritten += 1;
            }
        })
    }
}

// Flattens the empty lets that define nothing, before internal defines are lowered, as a clause
// body's `(let () ...)` is. Whether it flattened any.
/// `((lambda (a b) body) x y)` to `(let ([a x] [b y]) body)`, innermost calls
/// first. A rest argument gets the extra values as `(#%prim.#%const-list ...)`.
/// Whether anything changed.
pub(crate) fn anonymous_calls_to_lets(exprs: &mut [ExprKind]) -> bool {
    struct Replace(bool);

    impl VisitorMutRefUnit for Replace {
        fn visit(&mut self, expr: &mut ExprKind) {
            crate::compiler::passes::with_stack(|| match expr {
                ExprKind::If(f) => self.visit_if(f),
                ExprKind::Define(d) => self.visit_define(d),
                ExprKind::LambdaFunction(l) => {
                    crate::compiler::passes::with_stack(|| self.visit_lambda_function(l))
                }
                ExprKind::Begin(b) => self.visit_begin(b),
                ExprKind::Return(r) => self.visit_return(r),
                ExprKind::Quote(q) => self.visit_quote(q),
                ExprKind::Macro(m) => self.visit_macro(m),
                ExprKind::Atom(a) => self.visit_atom(a),
                ExprKind::List(l) => {
                    // Bottom up: the parts first
                    self.visit_list(l);
                    if !l.is_anonymous_function_call() {
                        return;
                    }
                    let ExprKind::LambdaFunction(mut f) = l.args.remove(0) else {
                        unreachable!()
                    };
                    let function_body =
                        core::mem::replace(&mut f.body, ExprKind::List(List::empty()));
                    let mut args = core::mem::take(&mut l.args);
                    if f.rest {
                        let arity = f.args.len().saturating_sub(1);
                        let mut remaining = args.split_off(arity);
                        remaining.insert(0, ExprKind::ident("#%prim.#%const-list"));
                        args.push(ExprKind::List(List::new(remaining)));
                    }
                    let let_expr = Let::new(
                        f.args.into_iter().zip(args).collect(),
                        function_body,
                        f.location.clone(),
                    );
                    *expr = ExprKind::Let(let_expr.into());
                    self.0 = true;
                }
                ExprKind::SyntaxRules(s) => self.visit_syntax_rules(s),
                ExprKind::Set(s) => self.visit_set(s),
                ExprKind::Require(r) => self.visit_require(r),
                ExprKind::Let(l) => self.visit_let(l),
                ExprKind::Vector(v) => self.visit_vector(v),
            })
        }
    }

    let mut replace = Replace(false);
    for expr in exprs.iter_mut() {
        replace.visit(expr);
    }
    replace.0
}

pub(crate) fn flatten_definition_free_empty_lets(exprs: &mut Vec<ExprKind>) -> bool {
    fn defines(expr: &ExprKind) -> bool {
        match expr {
            ExprKind::Define(_) => true,
            ExprKind::Begin(b) => b.exprs.iter().any(defines),
            _ => false,
        }
    }

    struct Flatten(bool);

    impl VisitorMutRefUnit for Flatten {
        fn visit(&mut self, expr: &mut ExprKind) {
            crate::compiler::passes::with_stack(|| {
                // `((lambda () body))`, as `(let () body)` is before it's lowered
                if let ExprKind::List(l) = expr {
                    if let [ExprKind::LambdaFunction(f)] = l.args.as_slice() {
                        if f.args.is_empty() && !f.rest && !defines(&f.body) {
                            let ExprKind::LambdaFunction(f) = l.args.pop().unwrap() else {
                                unreachable!()
                            };
                            *expr = f.body;
                            self.0 = true;
                            return self.visit(expr);
                        }
                    }
                }

                if let ExprKind::Let(l) = expr {
                    if l.bindings.is_empty() && !defines(&l.body_expr) {
                        *expr = core::mem::replace(&mut l.body_expr, ExprKind::empty());
                        self.0 = true;
                        return self.visit(expr);
                    }

                    for (_, value) in l.bindings.iter_mut() {
                        self.visit(value);
                    }
                    return self.visit(&mut l.body_expr);
                }

                match expr {
                    ExprKind::If(f) => self.visit_if(f),
                    ExprKind::Define(d) => self.visit_define(d),
                    ExprKind::LambdaFunction(l) => {
                        crate::compiler::passes::with_stack(|| self.visit_lambda_function(l))
                    }
                    ExprKind::Begin(b) => self.visit_begin(b),
                    ExprKind::Return(r) => self.visit_return(r),
                    ExprKind::List(l) => self.visit_list(l),
                    ExprKind::Set(s) => self.visit_set(s),
                    ExprKind::Vector(v) => self.visit_vector(v),
                    _ => {}
                }
            })
        }
    }

    let mut flatten = Flatten(false);
    for expr in exprs.iter_mut() {
        flatten.visit(expr);
    }
    flatten.0
}

struct FlattenEmptyLets;

impl FlattenEmptyLets {
    pub fn flatten(exprs: &mut Vec<ExprKind>) {
        for expr in exprs {
            Self.visit(expr);
        }
    }
}

/// `STEEL_LIFT_IN_PLACE=false` puts lifted functions back at the front.
fn lift_in_place_enabled() -> bool {
    crate::config::config().lift_in_place
}

impl VisitorMutRefUnit for FlattenEmptyLets {
    fn visit(&mut self, expr: &mut ExprKind) {
        crate::compiler::passes::with_stack(|| match expr {
            ExprKind::If(f) => self.visit_if(f),
            ExprKind::Define(d) => self.visit_define(d),
            ExprKind::LambdaFunction(l) => {
                crate::compiler::passes::with_stack(|| self.visit_lambda_function(l))
            }
            ExprKind::Begin(b) => self.visit_begin(b),
            ExprKind::Return(r) => self.visit_return(r),
            ExprKind::Quote(q) => self.visit_quote(q),
            ExprKind::Macro(m) => self.visit_macro(m),
            ExprKind::Atom(a) => self.visit_atom(a),
            ExprKind::List(l) => self.visit_list(l),
            ExprKind::SyntaxRules(s) => self.visit_syntax_rules(s),
            ExprKind::Set(s) => self.visit_set(s),
            ExprKind::Require(r) => self.visit_require(r),
            ExprKind::Let(l) => {
                if l.bindings.is_empty() {
                    *expr = core::mem::replace(&mut l.body_expr, ExprKind::empty());
                    self.visit(expr)
                } else {
                    for (_, value) in l.bindings.iter_mut() {
                        self.visit(value);
                    }
                    self.visit(&mut l.body_expr)
                }
            }
            ExprKind::Vector(v) => self.visit_vector(v),
        })
    }
}

struct FlattenAnonymousFunctionCalls<'a> {
    analysis: &'a Analysis,
}

impl<'a> FlattenAnonymousFunctionCalls<'a> {
    pub fn flatten(analysis: &'a Analysis, exprs: &mut Vec<ExprKind>) {
        for expr in exprs {
            Self { analysis }.visit(expr);
        }
    }
}

impl<'a> VisitorMutRefUnit for FlattenAnonymousFunctionCalls<'a> {
    fn visit_list(&mut self, l: &mut List) {
        // let mut replacement_body: Option<ExprKind> = None;
        let mut args = ThinVec::new();

        let mut inner_body = None;
        let mut changed = false;

        // This is an anonymous function call
        if let Some(function_a) = l.first_func_mut() {
            // The body is also just an anonymous function call
            if let ExprKind::List(inner_l) = &mut function_a.body {
                let arg_ids = function_a
                    .args
                    .iter()
                    .map(|x| x.atom_syntax_object().unwrap().syntax_object_id)
                    .collect::<smallvec::SmallVec<[_; 8]>>();

                if !inner_l.is_empty() {
                    let all_dont_contain_references = inner_l.args[1..]
                        .iter()
                        .all(|x| !ExprContainsIds::contains(self.analysis, &arg_ids, x));

                    // A rest parameter has to stay last.
                    let outer_rest = function_a.rest;

                    // An assigned local is boxed on function entry. Merged, the
                    // box would be made after the inner arguments are evaluated,
                    // and a continuation captured by one of them would miss it.
                    // This looks at the arguments merged in so far as well.
                    let outer_assigned = function_a.args.iter().any(|arg| {
                        arg.atom_syntax_object()
                            .and_then(|syntax| self.analysis.get(syntax))
                            .is_some_and(|info| info.set_bang)
                    });

                    if all_dont_contain_references && !outer_rest && !outer_assigned {
                        if let Some(function_b) =
                            inner_l.first_func_mut().filter(|inner| !inner.rest)
                        {
                            // Then we should be able to flatten the function into one

                            // TODO: Check that any of the vars we're using are used in the body expression
                            // They can only be used in the argument position

                            let mut dummy = ExprKind::empty();

                            // Extract the inner body
                            core::mem::swap(&mut function_b.body, &mut dummy);

                            inner_body = Some(dummy);

                            // TODO: This doesn't work quite yet -
                            function_a.args.append(&mut function_b.args);
                            args.extend(inner_l.args.drain(1..));

                            changed = true;
                        }
                    }
                }
            }

            if let Some(new_body) = inner_body {
                function_a.body = new_body;
            }
        }

        l.args.append(&mut args);

        if changed {
            self.visit_list(l);
        } else {
            // Visit the children after
            for expr in &mut l.args {
                self.visit(expr)
            }
        }
    }
}

struct FunctionCallCollector<'a> {
    analysis: &'a Analysis,
    functions: FxHashMap<InternedString, FxHashSet<InternedString>>,
    black_box: InternedString,
    context: Option<InternedString>,
    constants: ImmutableHashMap<InternedString, SteelVal, FxBuildHasher>,
    should_mangle: bool,
}

impl<'a> FunctionCallCollector<'a> {
    pub fn mangle(
        analysis: &'a Analysis,
        exprs: &mut Vec<ExprKind>,
        constants: ImmutableHashMap<InternedString, SteelVal, FxBuildHasher>,
        should_mangle: bool,
    ) -> FxHashMap<InternedString, FxHashSet<InternedString>> {
        let black_box: InternedString = "#%black-box".into();

        let mut collector = Self {
            analysis,
            functions: FxHashMap::default(),
            context: None,
            black_box,
            constants,
            should_mangle,
        };

        // TODO: @Matt - This needs to get the
        for expr in exprs.iter() {
            match expr {
                ExprKind::Define(define) => {
                    if let ExprKind::LambdaFunction(_) = &define.body {
                        let name = define.name.atom_identifier().unwrap().clone();

                        collector.functions.entry(name).or_default();
                    }
                }
                ExprKind::Begin(b) => {
                    for expr in &b.exprs {
                        if let ExprKind::Define(define) = expr {
                            if let ExprKind::LambdaFunction(_) = &define.body {
                                let name = define.name.atom_identifier().unwrap().clone();

                                collector.functions.entry(name).or_default();
                            }
                        }
                    }
                }
                _ => {}
            }

            // if let ExprKind::Define(define) = expr {
            //     if let ExprKind::LambdaFunction(_) = &define.body {
            //         let name = define.name.atom_identifier().unwrap().clone();

            //         collector.functions.entry(name).or_default();
            //     }
            // }
        }

        for expr in exprs {
            collector.visit(expr);
        }

        collector.functions
    }
}

impl<'a> VisitorMutRefUnit for FunctionCallCollector<'a> {
    fn visit_define(&mut self, define: &mut Define) {
        if let ExprKind::LambdaFunction(f) = &mut define.body {
            let name = define.name.atom_identifier().unwrap().clone();

            self.functions.entry(name).or_default();

            self.context = Some(name);

            self.visit_lambda_function(f);

            // let should_remove = if let Some(callers) = self
            //     .context
            //     .as_ref()
            //     .and_then(|ctx| self.functions.get(ctx))
            // {
            //     callers.is_empty()
            // } else {
            //     true
            // };

            // if should_remove {
            //     self.functions.remove(&self.context.unwrap());
            // }

            self.context = None;
        } else {
            self.visit(&mut define.body);
        }
    }

    fn visit_list(&mut self, l: &mut List) {
        let mut mangle = false;

        if let Some(function) = l.first() {
            if let ExprKind::Atom(a) = function {
                if let Some(info) = self.analysis.get(&a.syn) {
                    // At this point... we don't care if its a free identifier
                    if info.kind == IdentifierStatus::Global || info.kind == IdentifierStatus::Free
                    {
                        if let Some(function) = a.ident() {
                            // If this isn't a function that has been locally defined,
                            // then we want to mangle the definition of it
                            if !self.functions.contains_key(function)
                                && !self.constants.contains_key(function)
                            {
                                // Remove this function from the possible list
                                self.context
                                    .as_ref()
                                    .and_then(|ctx| self.functions.remove(ctx));

                                mangle = true;
                            } else {
                                // Mark that this
                                self.context
                                    .as_ref()
                                    .and_then(|ctx| self.functions.get_mut(ctx))
                                    .map(|calls| calls.insert(function.clone()));
                            }
                        }
                    }
                }
            }
        }

        // Adjust the function call to be a reference to the black box function
        if self.should_mangle && mangle {
            *l.first_ident_mut().unwrap() = self.black_box.clone()
        }

        for expr in &mut l.args {
            self.visit(expr);
        }
    }

    // Any set expr needs to get purged
    fn visit_set(&mut self, s: &mut crate::parser::ast::Set) {
        if let Some(function) = s.variable.atom_identifier() {
            if self.functions.contains_key(function) {
                self.functions.remove(function);
            }
        }
    }
}

// TODO: There might be opportunity to parallelize this here - perhaps shard the analysis between threads
// across some subset of expressions and then merge afterwards
pub struct SemanticAnalysis<'a> {
    // We want to reserve the right to add or remove expressions from the program as needed
    pub exprs: &'a mut Vec<ExprKind>,
    pub analysis: Analysis,
    changed: bool,
}

#[derive(Debug)]
pub enum RequiredIdentifierInformation<'a> {
    Resolved(
        &'a SemanticInformation,
        InternedString,
        String,
        Option<InternedString>,
    ),
    // Raw Identifier, Full path
    Unresolved(InternedString, String, Option<InternedString>),
}

/// Every identifier an expression refers to, ignoring quoted data.
#[derive(Default)]
struct ReferencedNames {
    names: HashSet<InternedString>,
}

impl<'a> VisitorMutUnitRef<'a> for ReferencedNames {
    fn visit_atom(&mut self, a: &'a Atom) {
        if let Datum::Identifier(ident) = &a.syn.ty {
            self.names.insert(*ident);
        }
    }

    // Quoted data doesn't refer to anything.
    fn visit_quote(&mut self, _quote: &'a crate::parser::ast::Quote) {}
}

/// `STEEL_TOPO_DEFINES=false` keeps source order.
fn topo_defines_enabled() -> bool {
    crate::config::config().topo_defines
}

/// Order one run so a definition follows what it calls. Cycles stay put.
fn sort_define_run(run: Vec<ExprKind>) -> Vec<ExprKind> {
    if run.len() < 2 {
        return run;
    }

    let names: Vec<InternedString> = run
        .iter()
        .filter_map(|e| match e {
            ExprKind::Define(d) => d.name.atom_identifier().copied(),
            _ => None,
        })
        .collect();

    if names.len() != run.len() {
        return run;
    }

    let index: HashMap<InternedString, usize> =
        names.iter().enumerate().map(|(i, n)| (*n, i)).collect();

    let deps: Vec<HashSet<usize>> = run
        .iter()
        .enumerate()
        .map(|(i, e)| {
            let mut refs = ReferencedNames::default();
            refs.visit(e);
            refs.names
                .iter()
                .filter_map(|n| index.get(n).copied())
                .filter(|&j| j != i)
                .collect()
        })
        .collect();

    // Kahn's algorithm, sweeping in source order so the result is deterministic.
    let mut placed = vec![false; run.len()];
    let mut order = Vec::with_capacity(run.len());
    loop {
        let mut progressed = false;
        for i in 0..run.len() {
            if placed[i] {
                continue;
            }
            if deps[i].iter().all(|&j| placed[j]) {
                order.push(i);
                placed[i] = true;
                progressed = true;
            }
        }
        if !progressed {
            break;
        }
    }
    // Whatever is left is part of a cycle and keeps its order.
    for (i, done) in placed.iter().enumerate() {
        if !done {
            order.push(i);
        }
    }

    let mut slots: Vec<Option<ExprKind>> = run.into_iter().map(Some).collect();
    order.into_iter().filter_map(|i| slots[i].take()).collect()
}

impl<'a> SemanticAnalysis<'a> {
    pub fn into_analysis(self) -> Analysis {
        self.analysis
    }

    pub fn from_analysis(exprs: &'a mut Vec<ExprKind>, analysis: Analysis) -> Self {
        Self {
            exprs,
            analysis,
            changed: false,
        }
    }

    pub fn new(exprs: &'a mut Vec<ExprKind>) -> Self {
        let analysis = Analysis::from_exprs(exprs);
        Self {
            exprs,
            analysis,
            changed: false,
        }
    }

    pub fn refresh_variables_if_changed(&mut self) -> &mut Self {
        if core::mem::take(&mut self.changed) {
            self.refresh_variables();
        }

        self
    }

    pub fn populate_captures(&mut self) {
        self.analysis.populate_captures(self.exprs);
    }

    pub fn populate_captures_twice(&mut self) {
        self.analysis.populate_captures_twice(self.exprs);
    }

    pub fn get(&self, object: &SyntaxObject) -> Option<&SemanticInformation> {
        self.analysis.get(object)
    }

    pub fn get_identifier(&self, identifier: SyntaxObjectId) -> Option<&SemanticInformation> {
        self.analysis.info.get(&identifier)
    }

    // Syntax object must be the id associated with a given require define statement
    pub fn resolve_required_identifier(
        &self,
        identifier: SyntaxObjectId,
    ) -> Option<RequiredIdentifierInformation<'_>> {
        for expr in self.exprs.iter() {
            match expr {
                ExprKind::Define(d) => {
                    if is_a_require_definition(d) && d.name_id() == Some(identifier) {
                        let module = d
                            .body
                            .list()
                            .and_then(|x| x.get(1))
                            .and_then(|x| x.atom_identifier())
                            .map(|x| x.resolve())?;

                        let prefix = module.trim_start_matches(MODULE_PREFIX).to_string()
                            + d.name.atom_identifier()?.resolve();

                        let top_level_define = self.query_top_level_define(&prefix);

                        match top_level_define {
                            Some(top_level_define) => {
                                let name = *d.name.atom_identifier()?;

                                return self.get_identifier(top_level_define.name_id()?).map(|x| {
                                    RequiredIdentifierInformation::Resolved(
                                        x,
                                        name,
                                        prefix,
                                        require_defitinion_to_original_symbol(d),
                                    )
                                });
                            }
                            None => {
                                return Some(RequiredIdentifierInformation::Unresolved(
                                    *d.name.atom_identifier()?,
                                    prefix,
                                    require_defitinion_to_original_symbol(d),
                                ))
                            }
                        }
                    }
                }
                ExprKind::Begin(b) => {
                    for expr in &b.exprs {
                        if let ExprKind::Define(d) = expr {
                            if is_a_require_definition(d) && d.name_id() == Some(identifier) {
                                let module = d
                                    .body
                                    .list()
                                    .and_then(|x| x.get(1))
                                    .and_then(|x| x.atom_identifier())
                                    .map(|x| x.resolve())?;

                                let prefix = module.trim_start_matches(MODULE_PREFIX).to_string()
                                    + d.name.atom_identifier()?.resolve();

                                let top_level_define = self.query_top_level_define(&prefix);

                                match top_level_define {
                                    Some(top_level_define) => {
                                        let name = *d.name.atom_identifier()?;
                                        return self
                                            .get_identifier(top_level_define.name_id()?)
                                            .map(|x| {
                                                RequiredIdentifierInformation::Resolved(
                                                    x,
                                                    name,
                                                    prefix,
                                                    require_defitinion_to_original_symbol(d),
                                                )
                                            });
                                    }
                                    None => {
                                        return Some(RequiredIdentifierInformation::Unresolved(
                                            *d.name.atom_identifier()?,
                                            prefix,
                                            require_defitinion_to_original_symbol(d),
                                        ))
                                    }
                                }
                            }
                        }
                    }
                }
                _ => {}
            }
        }

        None
    }

    // Syntax object must be the id associated with a given require define statement
    pub fn resolve_required_identifiers(
        &self,
        identifiers: HashSet<SyntaxObjectId>,
    ) -> Vec<(SyntaxObjectId, RequiredIdentifierInformation<'_>)> {
        let mut results = Vec::new();

        let mut resolve_identifier = |d: &Define| -> Option<()> {
            if is_a_require_definition(d) && identifiers.contains(&d.name_id().unwrap()) {
                let module = d
                    .body
                    .list()
                    .and_then(|x| x.get(1))
                    .and_then(|x| x.atom_identifier())
                    .map(|x| x.resolve())?;

                let prefix = module.trim_start_matches(MODULE_PREFIX).to_string()
                    + d.name.atom_identifier()?.resolve();

                let top_level_define = self.query_top_level_define(&prefix);

                match top_level_define {
                    Some(top_level_define) => {
                        let name = *d.name.atom_identifier()?;

                        results.push((
                            d.name_id()?,
                            self.get_identifier(top_level_define.name_id()?).map(|x| {
                                RequiredIdentifierInformation::Resolved(x, name, prefix, None)
                            })?,
                        ));
                    }
                    None => {
                        results.push((
                            d.name_id()?,
                            RequiredIdentifierInformation::Unresolved(
                                *d.name.atom_identifier()?,
                                prefix,
                                None,
                            ),
                        ));
                    }
                }
            }

            None
        };

        for expr in self.exprs.iter() {
            match expr {
                ExprKind::Define(d) => {
                    resolve_identifier(d);
                }
                ExprKind::Begin(b) => {
                    for expr in &b.exprs {
                        if let ExprKind::Define(d) = expr {
                            resolve_identifier(d);
                        }
                    }
                }
                _ => {}
            }
        }

        results
    }

    pub fn query_top_level_define<A: AsRef<str>>(
        &self,
        name: A,
    ) -> Option<&crate::parser::ast::Define> {
        query_top_level_define(self.exprs, name)
    }

    pub fn analyze_arity_checks(&mut self) -> Result<(), SteelErr> {
        // First, collect the arity of the function calls, and then
        // otherwise annontate them with the fact that they are multi arity. Then we're going
        // to walk through and update the call information with the arity, assuming
        // the arity matches appropriately.
        let mut map: HashMap<InternedString, usize> = HashMap::new();

        for expr in self.exprs.iter() {
            match expr {
                ExprKind::Begin(b) => {
                    for expr in b.exprs.iter() {
                        if let ExprKind::Define(d) = expr {
                            if let ExprKind::LambdaFunction(l) = &d.body {
                                if let Some(name) = d.name.atom_identifier() {
                                    if !l.rest {
                                        if let Some(so) = d.name.atom_syntax_object() {
                                            if let Some(analysis) = self.analysis.get(so) {
                                                // Its not set, so we're okay to do this, assuming
                                                // its also not accessible at the top level.
                                                if !analysis.set_bang
                                                    && name.resolve().starts_with("##")
                                                    && !l.rest
                                                {
                                                    map.insert(*name, l.args.len());
                                                }
                                            }
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
                ExprKind::Define(d) => {
                    if let ExprKind::LambdaFunction(l) = &d.body {
                        if let Some(name) = d.name.atom_identifier() {
                            if !l.rest {
                                if let Some(so) = d.name.atom_syntax_object() {
                                    if let Some(analysis) = self.analysis.get(so) {
                                        // Its not set, so we're okay to do this, assuming
                                        // its also not accessible at the top level.
                                        if !analysis.set_bang
                                            && name.resolve().starts_with("##")
                                            && !l.rest
                                        {
                                            map.insert(*name, l.args.len());
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
                _ => {}
            }
        }

        let sets = map.keys().copied().collect::<HashSet<_>>();
        let func = move |analysis: &mut Analysis, call_site: &mut List| {
            // The no-arity opcodes skip the arity check at run time, so only a
            // call passing exactly the declared number of arguments may use
            // them. Anything else keeps the checked call, and raises. Otherwise
            // `(cons 0 (f 1))` for a two argument `f` would run `f` with the
            // pending `0` as its first argument, leaving the stack a slot off.
            let declared = call_site
                .first_ident()
                .and_then(|name| map.get(name))
                .copied();
            if declared != Some(call_site.args.len() - 1) {
                return;
            }

            let call_site_id = call_site.syntax_object_id;
            if let Some(call) = analysis.call_info.get_mut(&call_site_id) {
                match call.kind {
                    CallKind::Normal => call.kind = CallKind::NoArityNormal,
                    CallKind::TailCall => call.kind = CallKind::NoArityTailCall,
                    CallKind::SelfTailCall(a) => call.kind = CallKind::NoAritySelfTailCall(a),
                    _ => {}
                }
            }
        };
        self.find_call_sites_and_modify_with_many_mut(sets, func);

        Ok(())
    }

    // Inline the function calls n times
    /// Unroll self recursive calls.
    ///
    /// A self recursive function is a loop, and inlining it into itself unrolls
    /// it. Each level removes half the remaining calls along with their frame
    /// push, prologue and arity work.
    ///
    /// Admission uses `inline_handle_define`, the same conditions as the ordinary
    /// inliner, including the `assigned` guard that keeps a placeholder which is
    /// `set!` to its real implementation later from being frozen.
    pub fn recursively_inline_function_calls(
        &mut self,
        depth: usize,
        module_map: &crate::HashMap<PathBuf, CompiledModule>,
    ) -> Result<(), SteelErr> {
        let mut estimator = self.calculate_function_sizes();

        // Module level definitions are where user code lives once it has been
        // required, and they are only reachable through the module map.
        for (_, module) in module_map {
            if let Some(ast) = module.get_compiled_ast() {
                estimator.visit(ast);
            }
        }

        // Self inlining unrolls recursion, so it uses a larger budget than
        // ordinary inlining. The gain scales with the per call overhead removed.
        let threshold: usize = crate::config::config().inline_recursive_size;

        let assigned = set_targets(self.exprs);

        let changed = Rc::new(Cell::new(false));
        let known = Rc::new(known_functions(self.exprs, &assigned, module_map));
        let mut funcs: HashMap<InternedString, Box<dyn Fn(&Analysis, &mut List)>> = HashMap::new();

        let handle = |this: &Self,
                      funcs: &mut HashMap<InternedString, Box<dyn Fn(&Analysis, &mut List)>>,
                      d: &Box<Define>| {
            let _ = this.inline_handle_define(
                &estimator, threshold, funcs, d, &assigned, &changed, &known, false,
            );
        };

        for (_, module) in module_map {
            if let Some(ast) = module.get_compiled_ast() {
                match ast {
                    ExprKind::Define(d) => handle(self, &mut funcs, d),
                    ExprKind::Begin(b) => {
                        for expr in b.exprs.iter() {
                            if let ExprKind::Define(d) = expr {
                                handle(self, &mut funcs, d);
                            }
                        }
                    }
                    _ => {}
                }
            }
        }

        // Only inline forwards, as to not run in to any issues with visibility
        for expr in self.exprs.iter() {
            match expr {
                ExprKind::Define(d) => handle(self, &mut funcs, d),
                ExprKind::Begin(b) => {
                    for expr in b.exprs.iter() {
                        if let ExprKind::Define(d) = expr {
                            handle(self, &mut funcs, d);
                        }
                    }
                }
                _ => {}
            }
        }

        log::debug!(
            target: "self-inline",
            "{} unroll candidates at depth {depth} (threshold {threshold}, {} set! targets, {} modules)",
            funcs.len(),
            assigned.len(),
            module_map.len(),
        );

        self.find_call_sites_and_modify_with_many_depth(funcs, depth);

        self.changed |= changed.get();

        Ok(())
    }

    pub fn inline_idents_across_module_boundaries(
        &mut self,
        module_map: &crate::HashMap<PathBuf, CompiledModule>,
    ) -> Result<(), SteelErr> {
        /*
        (begin
         (#%prim.#%push-module-context
                 "/home/matt/code/steel/test.scm")
              (#%void)
              (quote
                void)
              (define ##mm5673__%#__test-func
                (λ (##x2 ##y2 ##z2)
                  (#%prim.list ##x2 ##y2 ##z2)))
              (define __module-##mm5673__%#__
                (%proto-hash%
                   (quote
                     test-func)
                   ##mm5673__%#__test-func))
              (#%prim.#%pop-module-context))

        (begin
         (define ##mm5800__%#__test-func
                (%proto-hash-get%
                   __module-##mm5673__%#__
                   (quote
                     test-func)))
              (#%prim.#%push-module-context
                 "/home/matt/code/steel/foo.scm")
              (#%void)
              (quote
                void)
              (##mm5800__%#__test-func 10 20 30)
              (if (#%prim.null? (#%prim.cdr (#%prim.list 10)))
                10
                20)
              (define __module-##mm5800__%#__
                (%proto-hash%))
              (#%prim.#%pop-module-context))

        What we're looking for here is to track the usage of the ##mm5800__%#__test-func
        through the proto-hash-get, and link it back to the original definition, and confirm
        that it hasn't been mutated. Assuming that is the case, we can then replace usages
        of the identifier across module boundaries.
                */

        let prefix = "##mm";
        let proto_hash_get: InternedString = "%proto-hash-get%".into();
        let proto_hash: InternedString = "%proto-hash%".into();

        // This is going to be a mapping of module name -> map of symbol name -> original binding.
        //
        // Assuming we do this correctly, we can then just visit identifiers later, and create a
        // mapping of identifier -> original binding. Inlining across module boundaries will let
        // us actually do something real optimizations, especially of primitives like ports, etc.
        let mut module_definitions: FxHashMap<
            InternedString,
            FxHashMap<InternedString, InternedString>,
        > = Default::default();

        // Go through the already compiled modules, and attempt to resolve
        // any remaining references to modules that have already been established.
        //
        // Then we can rename those references, and later during the actual inlining
        // pass we can use them.
        for (_, module) in module_map {
            if let Some(ast) = module.get_compiled_ast() {
                match ast {
                    ExprKind::Define(define) => {
                        self.check_define_module(proto_hash, &mut module_definitions, define)
                    }
                    ExprKind::Begin(b) => {
                        for expression in &b.exprs {
                            if let ExprKind::Define(define) = expression {
                                self.check_define_module(
                                    proto_hash,
                                    &mut module_definitions,
                                    define,
                                )
                            }
                        }
                    }
                    _ => {}
                }
            }
        }

        for expression in self.exprs.iter() {
            match expression {
                ExprKind::Define(define) => {
                    self.check_define_module(proto_hash, &mut module_definitions, define)
                }
                ExprKind::Begin(b) => {
                    for expression in &b.exprs {
                        if let ExprKind::Define(define) = expression {
                            self.check_define_module(proto_hash, &mut module_definitions, define)
                        }
                    }
                }
                _ => {}
            }
        }

        let mut ident_mapping = FxHashMap::default();

        for expression in self.exprs.iter() {
            match expression {
                ExprKind::Define(define) => {
                    self.check_define_proto_hash_get(
                        prefix,
                        proto_hash_get,
                        &module_definitions,
                        define,
                        &mut ident_mapping,
                    );
                }
                ExprKind::Begin(b) => {
                    for expression in &b.exprs {
                        if let ExprKind::Define(define) = expression {
                            self.check_define_proto_hash_get(
                                prefix,
                                proto_hash_get,
                                &module_definitions,
                                define,
                                &mut ident_mapping,
                            );
                        }
                    }
                }
                _ => {}
            }
        }

        let mut visitor = FlattenModuleReferences {
            identifier_mapping: &mut ident_mapping,
            proto_hash,
        };

        for expr in self.exprs.iter_mut() {
            visitor.visit(expr);
        }

        Ok(())
    }

    fn check_define_module(
        &self,
        proto_hash: InternedString,
        module_defs: &mut FxHashMap<InternedString, FxHashMap<InternedString, InternedString>>,
        define: &Box<Define>,
    ) {
        if let Some(name) = define.name.atom_identifier() {
            if name.resolve().starts_with("__module-##mm") {
                if let Some(func) = define.body.list().and_then(|x| x.first_ident()) {
                    if *func == proto_hash {
                        let expr = define.body.list().unwrap();

                        let mut map = FxHashMap::default();

                        for chunk in expr.args[1..].chunks_exact(2) {
                            match &chunk {
                                &[ExprKind::Quote(a), ident] => {
                                    if let Some(quoted_ident) = a.expr.atom_identifier() {
                                        if let Some(rhs) = ident.atom_identifier() {
                                            map.insert(*quoted_ident, *rhs);
                                        }
                                    }
                                }
                                _ => {}
                            }
                        }

                        module_defs.insert(*name, map);
                    }
                }
            }
        }
    }

    fn check_define_proto_hash_get(
        &self,
        prefix: &str,
        proto_hash_get: InternedString,
        modules: &FxHashMap<InternedString, FxHashMap<InternedString, InternedString>>,
        define: &Box<Define>,
        new_mapping: &mut FxHashMap<InternedString, (InternedString, SyntaxObjectId)>,
    ) -> Option<()> {
        let name = define.name.atom_identifier()?;
        if name.resolve().starts_with(prefix) {
            let analysis = define
                .name
                .atom_syntax_object()
                .and_then(|x| self.analysis.get(x))?;

            if !analysis.set_bang {
                let func = define.body.list().and_then(|x| x.first_ident());

                match func {
                    Some(func) if *func == proto_hash_get => {
                        let proto = define.body.list().unwrap();
                        let module = proto.args.get(1).and_then(|x| x.atom_identifier())?;
                        if let Some(ExprKind::Quote(key)) = proto.args.get(2) {
                            let key = key.expr.atom_identifier()?;
                            let mapped_identifier = modules.get(module).and_then(|x| x.get(key))?;

                            new_mapping.insert(
                                *name,
                                (
                                    *mapped_identifier,
                                    define.name.atom_syntax_object().unwrap().syntax_object_id,
                                ),
                            );
                        }
                    }
                    _ => {
                        new_mapping.remove(name);
                    }
                }
            }
        }

        Some(())
    }

    // TODO: Check the arity at the call site and make sure it matches before inlining!
    // Otherwise, we're in trouble and we'll get weird compilation errors
    pub fn inline_function_calls(
        &mut self,
        size: Option<usize>,
        module_map: &crate::HashMap<PathBuf, CompiledModule>,
    ) -> Result<(), SteelErr> {
        // A whole program is handed over as one begin, while something typed at the
        // repl is a bare expression or two. Counting through the begin tells those
        // apart.
        fn top_level_expression_count(exprs: &[ExprKind]) -> usize {
            exprs
                .iter()
                .map(|expr| match expr {
                    ExprKind::Begin(b) => top_level_expression_count(&b.exprs),
                    _ => 1,
                })
                .sum()
        }

        let mut estimator = self.calculate_function_sizes();
        let threshold = size.unwrap_or(50);

        let assigned = set_targets(self.exprs);
        let changed = Rc::new(Cell::new(false));

        let known = Rc::new(known_functions(self.exprs, &assigned, module_map));

        // Only do this for functions in which the arity is exactly known
        let mut funcs: HashMap<InternedString, Box<dyn Fn(&Analysis, &mut List)>> = HashMap::new();

        // Only inline across the modules _if_ the number of expressions warrants it.
        // Otherwise this is a lot of needless allocation. A unit usually arrives as a
        // single begin, so the count has to come from inside it.
        // A module's code is a program, however short (it is compiled on its own
        // with `STEEL_SEPARATE_MODULES`)
        let module_context: InternedString = "#%prim.#%push-module-context".into();
        let is_module = self.exprs.iter().any(|expr| match expr {
            ExprKind::Begin(b) => b
                .exprs
                .iter()
                .any(|e| e.list().and_then(|l| l.first_ident()).copied() == Some(module_context)),
            _ => false,
        });
        // The modules being lowered here are not other modules
        let separate = crate::config::config().separate_modules;
        let here: FxHashSet<PathBuf> = self
            .exprs
            .iter()
            .filter_map(|expr| match expr {
                ExprKind::Begin(b) => b.exprs.iter().find_map(|e| {
                    let l = e.list()?;
                    (l.first_ident().copied() == Some(module_context))
                        .then(|| l.get(1)?.to_string_literal().map(PathBuf::from))?
                }),
                _ => None,
            })
            .collect();
        if (separate && is_module) || top_level_expression_count(self.exprs) > 10 {
            // Only the modules' own functions need sizes from their code
            for module in module_map.values() {
                if let Some(ast) = module.get_compiled_ast() {
                    estimator.visit(ast);
                }
            }
            for (path, module) in module_map {
                let other = separate && !here.contains(path);
                if let Some(ast) = module.get_compiled_ast() {
                    match ast {
                        ExprKind::Define(d) => {
                            if let ControlFlow::Break(_) = self.inline_handle_define(
                                &estimator, threshold, &mut funcs, &d, &assigned, &changed, &known,
                                other,
                            ) {
                                continue;
                            }
                        }

                        ExprKind::Begin(b) => {
                            for expr in b.exprs.iter() {
                                if let ExprKind::Define(d) = expr {
                                    if let ControlFlow::Break(_) = self.inline_handle_define(
                                        &estimator, threshold, &mut funcs, d, &assigned, &changed,
                                        &known, other,
                                    ) {
                                        continue;
                                    }
                                }
                            }
                        }

                        _ => {}
                    }
                }
            }
        }

        // Only inline forwards, as to not run in to any issues with visibility.
        //
        // Each definition's snapshot is what gets copied into its callers, so it
        // should include its own inlined callees. Definitions arrive in order, so
        // before snapshotting one, inline what has been gathered so far into its
        // body in place. It has to be the body itself, since a clone gets fresh
        // syntax object ids the analysis doesn't know, so no call inside it can
        // be recognised. Forward-only means these are the same call sites the
        // final pass below would replace. A replaced call's head is a lambda, so
        // the final pass leaves it alone.
        let refresh = fresh_snapshots_enabled();

        let mut defined_here: FxHashSet<InternedString> = FxHashSet::default();
        for expr in self.exprs.iter() {
            let defines: Vec<&ExprKind> = match expr {
                ExprKind::Begin(b) => b.exprs.iter().collect(),
                other => vec![other],
            };
            for define in defines {
                if let ExprKind::Define(d) = define {
                    if let Some(name) = d.name.atom_identifier() {
                        defined_here.insert(*name);
                    }
                }
            }
        }
        let mut walked: FxHashSet<InternedString> = FxHashSet::default();

        for top in 0..self.exprs.len() {
            let inner_len = match &self.exprs[top] {
                ExprKind::Define(_) => None,
                ExprKind::Begin(b) => Some(b.exprs.len()),
                _ => continue,
            };

            match inner_len {
                None => {
                    if refresh {
                        self.inline_into_definition(top, None, &funcs, &walked, &defined_here);
                        // Judged by the body its callers will get, with its own
                        // callees inlined: a wrapper of an inlined function is
                        // as small and as primitive as that function
                        estimator.visit(&self.exprs[top]);
                    }
                    if let ExprKind::Define(d) = &self.exprs[top] {
                        let _ = self.inline_handle_define(
                            &estimator, threshold, &mut funcs, d, &assigned, &changed, &known,
                            false,
                        );
                        if let Some(name) = d.name.atom_identifier() {
                            walked.insert(*name);
                        }
                    }
                }
                Some(len) => {
                    for inner in 0..len {
                        if refresh {
                            self.inline_into_definition(
                                top,
                                Some(inner),
                                &funcs,
                                &walked,
                                &defined_here,
                            );
                            if let ExprKind::Begin(b) = &self.exprs[top] {
                                estimator.visit(&b.exprs[inner]);
                            }
                        }
                        if let ExprKind::Begin(b) = &self.exprs[top] {
                            if let ExprKind::Define(d) = &b.exprs[inner] {
                                let _ = self.inline_handle_define(
                                    &estimator, threshold, &mut funcs, d, &assigned, &changed,
                                    &known, false,
                                );
                                if let Some(name) = d.name.atom_identifier() {
                                    walked.insert(*name);
                                }
                            }
                        }
                    }
                }
            }
        }

        self.find_call_sites_and_modify_with_many(funcs);

        self.changed |= changed.get();

        Ok(())
    }

    /// Inline the snapshots gathered so far into one top level definition's body,
    /// in place, before that body is itself snapshotted. See the loop in
    /// `inline_function_calls`.
    fn inline_into_definition(
        &mut self,
        top: usize,
        inner: Option<usize>,
        funcs: &HashMap<InternedString, Box<dyn Fn(&Analysis, &mut List) + 'static>>,
        walked: &FxHashSet<InternedString>,
        defined_here: &FxHashSet<InternedString>,
    ) {
        let analysis = &self.analysis;
        let exprs = &mut *self.exprs;

        let expr = match inner {
            None => &mut exprs[top],
            Some(i) => match &mut exprs[top] {
                ExprKind::Begin(b) => &mut b.exprs[i],
                _ => return,
            },
        };

        let ExprKind::Define(d) = expr else {
            return;
        };

        if !matches!(d.body, ExprKind::LambdaFunction(_)) {
            return;
        }

        let Some(own_name) = d.name.atom_identifier().copied() else {
            return;
        };

        InlineIntoDefinition {
            analysis,
            map: funcs,
            own_name,
            proto_hash: "%proto-hash%".into(),
            walked,
            defined_here,
        }
        .visit(&mut d.body);
    }

    fn inline_handle_define(
        &self,
        estimator: &FunctionSizeEstimator,
        threshold: usize,
        funcs: &mut HashMap<InternedString, Box<dyn Fn(&Analysis, &mut List) + 'static>>,
        d: &Box<Define>,
        assigned: &FxHashSet<InternedString>,
        changed: &Rc<Cell<bool>>,
        known: &Rc<FxHashSet<InternedString>>,
        // A definition in another module lowered before this one, with
        // `STEEL_SEPARATE_MODULES`: it runs before any of this code, so every call
        // can have it, not only those after it
        from_other_module: bool,
    ) -> ControlFlow<()> {
        let name = if let Some(name) = d.name.atom_syntax_object() {
            name
        } else {
            return ControlFlow::Break(());
        };
        if let Some(analysis) = self.analysis.get(name) {
            if analysis.set_bang {
                return ControlFlow::Break(());
            }
        }

        // Inlining the body of a function that is reassigned later would freeze the
        // definition it happens to have here, and call sites would keep reaching the
        // old one. A placeholder that is set! to its real implementation further down
        // is the usual shape.
        if d.name
            .atom_identifier()
            .is_some_and(|name| assigned.contains(name))
        {
            return ControlFlow::Break(());
        }

        // Nor one the program can define again, like at the repl
        if d.name
            .atom_identifier()
            .is_some_and(crate::compiler::map::redefinable)
        {
            return ControlFlow::Break(());
        }

        if let ExprKind::LambdaFunction(l) = &d.body {
            let size = estimator.inline_size(SyntaxObjectId(l.syntax_object_id));

            // A `case-lambda` is too big as a whole, but a call picks one of
            // its clauses by argument count, and inlining it there leaves only
            // that clause once `LowerRestArguments` and const folding are done.
            // So it is judged by the size of the clause the call selects.
            if !size.is_some_and(|count| count < threshold) {
                if let Some(dispatch) = ArityDispatch::of(l, estimator) {
                    let original_id = if from_other_module {
                        0
                    } else {
                        l.syntax_object_id
                    };
                    let l = l.clone();
                    let changed = Rc::clone(changed);

                    funcs.insert(
                        *d.name.atom_identifier().unwrap(),
                        Box::new(move |_: &Analysis, lst: &mut List| {
                            if lst.syntax_object_id > original_id
                                && dispatch
                                    .selected(lst.args.len() - 1)
                                    .is_some_and(|size| size < threshold)
                            {
                                let mut copy = l.clone();
                                FreshenBinders::run(&mut copy);
                                anchor_to_call_site(&mut copy, lst);
                                lst.args[0] = ExprKind::LambdaFunction(copy);
                                changed.set(true);
                            }
                        }),
                    );
                    return ControlFlow::Continue(());
                }
            }

            // Too big or too call-heavy on its own, but it calls one of its
            // parameters, as in `(define (%member-by eq x xs) (let loop ...))`.
            // At a call site that passes a known function for that parameter,
            // the inlined copy can have the function substituted in before
            // closure lifting, so its loop calls it directly. Only those call
            // sites inline it.
            if !size.is_some_and(|count| count < threshold) && known_function_args_enabled() {
                let called = CalledParams::of(l);
                if called.called.iter().any(|c| *c) && called.size < known_function_args_size() {
                    let original_id = if from_other_module {
                        0
                    } else {
                        l.syntax_object_id
                    };
                    let params = l.args.len();
                    let rest = l.rest;
                    let l = l.clone();
                    let changed = Rc::clone(changed);
                    let known = Rc::clone(known);
                    let called = called.called;

                    funcs.insert(
                        *d.name.atom_identifier().unwrap(),
                        Box::new(move |_: &Analysis, lst: &mut List| {
                            // A rest argument collects everything past the fixed
                            // parameters, so the call site only has to reach them.
                            let arity_matches = if rest {
                                lst.args.len() >= params
                            } else {
                                lst.args.len() == params + 1
                            };

                            if lst.syntax_object_id > original_id
                                && arity_matches
                                && called.iter().enumerate().any(|(i, c)| {
                                    *c && lst.args.get(i + 1).is_some_and(|arg| {
                                        is_known_function(arg, &known)
                                            // A lambda written at the call site is
                                            // as fixed as a named function, and
                                            // substituting it turns
                                            // `(map (lambda ...) xs)` into a loop
                                            // with the body inlined.
                                            || (substitute_lambdas_enabled()
                                                && matches!(arg, ExprKind::LambdaFunction(_)))
                                    })
                                })
                            {
                                let mut copy = l.clone();
                                FreshenBinders::run(&mut copy);
                                anchor_to_call_site(&mut copy, lst);
                                lst.args[0] = ExprKind::LambdaFunction(copy);
                                changed.set(true);
                            }
                        }),
                    );
                }
                return ControlFlow::Continue(());
            }

            if let Some(count) = size {
                if count < threshold {
                    let original_id = if from_other_module {
                        0
                    } else {
                        l.syntax_object_id
                    };
                    let l = l.clone();

                    let changed = Rc::clone(changed);

                    // A local function in the body becomes a global when closures
                    // are lifted, and lifting finds its call sites (and appends
                    // its captured variables to them) by local name across the
                    // whole program. Copies that share those names end up sharing
                    // one lifted function, which breaks once a known function is
                    // substituted into one copy. Give each copy its own names.
                    let freshen = contains_nested_lambda(&l.body);

                    // Rest-argument functions are inlined too, so
                    // LowerRestArguments can specialize a case-lambda such as
                    // read-char at its call site
                    let params = l.args.len();
                    let rest = l.rest;

                    funcs.insert(
                        *d.name.atom_identifier().unwrap(),
                        Box::new(move |_: &Analysis, lst: &mut List| {
                            // A call with the wrong number of arguments has to
                            // stay a call, so it raises the arity error when it
                            // runs. Substituting the lambda binds the parameters
                            // positionally, and a missing one would be a
                            // FreeIdentifier compile error, even if the bad call
                            // never runs. Same rule as the known-function-args
                            // path above.
                            let arity_matches = if rest {
                                lst.args.len() >= params
                            } else {
                                lst.args.len() == params + 1
                            };

                            if lst.syntax_object_id > original_id && arity_matches {
                                let mut copy = l.clone();
                                if freshen {
                                    FreshenBinders::run(&mut copy);
                                }
                                anchor_to_call_site(&mut copy, lst);
                                lst.args[0] = ExprKind::LambdaFunction(copy);
                                changed.set(true);
                            }
                        }),
                    );
                }
            }
        }
        ControlFlow::Continue(())
    }

    // Takes the function call, and inlines it at the call sites. In theory, with constant evaluation and
    // dead code elimination, this should help streamline some of the more complex cases. This is also just a start.
    pub fn inline_function_call<A: AsRef<str>>(&mut self, name: A) -> Result<(), SteelErr> {
        // TODO: Cloning here is expensive. We should strive to make these trees somehow share the nodes a bit more elegantly.
        // As it stands, each time we close a syntax tree, we're going to do a deep clone of the whole thing, which we really don't
        // want to do.
        let top_level_define_body = self
            .query_top_level_define(name.as_ref())
            .ok_or_else(throw!(TypeMismatch => format!("Cannot inline
                free identifier!: {}", name.as_ref())))?
            .body
            .lambda_function()
            .ok_or_else(throw!(TypeMismatch => format!("Cannot inline
            non function for: {}", name.as_ref())))?
            .clone();

        self.find_call_sites_and_modify_with(name.as_ref(), |_: &Analysis, lst: &mut List| {
            let mut copy = top_level_define_body.clone();
            anchor_to_call_site(&mut copy, lst);
            lst.args[0] = ExprKind::LambdaFunction(Box::new(copy));
        });

        Ok(())
    }

    pub fn get_global_id<A: AsRef<str>>(&self, name: A) -> Option<SyntaxObjectId> {
        self.query_top_level_define(name)?
            .name
            .atom_syntax_object()
            .map(|x| x.syntax_object_id)
    }

    pub fn find_let_call_sites_and_mutate_with<F>(&mut self, func: F)
    where
        F: FnMut(&Analysis, &mut ExprKind) -> bool,
    {
        let mut let_call_sites = LetCallSites::new(&self.analysis, func);
        for expr in self.exprs.iter_mut() {
            let_call_sites.visit(expr);
        }
    }

    /// In this case, `let` also translates directly to an anonymous function call
    pub fn find_anonymous_function_calls_and_mutate_with<F>(&mut self, func: F)
    where
        F: FnMut(&Analysis, &mut ExprKind) -> bool,
    {
        let mut anonymous_function_call_sites =
            AnonymousFunctionCallSites::new(&self.analysis, func);
        for expr in self.exprs.iter_mut() {
            anonymous_function_call_sites.visit(expr);
        }
    }

    pub fn replace_mutable_captured_variables_with_boxes(&mut self) -> &mut Self {
        let mut assigned = FxHashSet::default();
        if crate::config::config().box_assigned_locals {
            let mut locals = AssignedLocals {
                analysis: &self.analysis,
                bound: FxHashSet::default(),
                assigned: FxHashSet::default(),
            };
            for expr in self.exprs.iter_mut() {
                locals.visit(expr);
            }
            assigned = locals
                .assigned
                .intersection(&locals.bound)
                .copied()
                .collect();
        }

        let mut replacer = ReplaceSetOperationsWithBoxes {
            analysis: &self.analysis,
            assigned,
        };

        for expr in self.exprs.iter_mut() {
            replacer.visit(expr);
        }

        self
    }

    /// Rewrite module globals that are reassigned with `set!` to live in a box:
    /// `(define x (#%box e))`, `(#%unbox x)` and `(#%set-box! x v)`. The global
    /// itself is then never reassigned, and writing the box doesn't have to
    /// pause every other thread the way `set!` on a global does.
    ///
    /// Only globals nothing outside the module can name are boxed: not provided,
    /// and not mentioned by any of the module's macros. Functions are left alone,
    /// and so are globals only reassigned at the top level, like the bindings a
    /// struct definition fills in once.
    pub fn box_mutated_module_globals<'m>(
        &mut self,
        modules: impl IntoIterator<Item = &'m CompiledModule>,
    ) -> &mut Self {
        let mut reassigned = SetTargetsInFunctions::default();
        for expr in self.exprs.iter() {
            reassigned.visit(expr);
        }
        let reassigned = reassigned.targets;
        if reassigned.is_empty() {
            return self;
        }

        let mut defines: FxHashMap<InternedString, (usize, bool)> = FxHashMap::default();
        for expr in self.exprs.iter() {
            let top_level = match expr {
                ExprKind::Begin(b) => b.exprs.as_slice(),
                other => core::slice::from_ref(other),
            };
            for expr in top_level {
                if let ExprKind::Define(d) = expr {
                    if let Some(name) = d.name.atom_identifier() {
                        let entry = defines.entry(*name).or_default();
                        entry.0 += 1;
                        entry.1 = !matches!(d.body, ExprKind::LambdaFunction(_));
                    }
                }
            }
        }

        let mut boxed = FxHashSet::default();

        for module in modules {
            let prefix = module.prefix();

            let mut visible = CollectReferences {
                idents: FxHashSet::default(),
            };
            for steel_macro in module.get_macros().values() {
                for expr in steel_macro.exprs() {
                    visible.visit(expr);
                }
            }
            if let Some(exports) =
                query_top_level_define(self.exprs, CompactString::new(MODULE_PREFIX) + &prefix)
            {
                visible.visit(&exports.body);
            }
            let mut provided = CollectIdentifiers::default();
            for provide in module.get_provides() {
                provided.visit(provide);
            }
            let provided: FxHashSet<InternedString> = provided
                .idents
                .into_iter()
                .map(|name| {
                    (CompactString::new(&prefix) + name.resolve())
                        .as_str()
                        .into()
                })
                .collect();

            for name in &reassigned {
                let Some(&(count, is_value)) = defines.get(name) else {
                    continue;
                };
                if count == 1
                    && is_value
                    && name.resolve().starts_with(prefix.as_str())
                    && !visible.idents.contains(name)
                    && !provided.contains(name)
                {
                    boxed.insert(*name);
                }
            }
        }

        if boxed.is_empty() {
            return self;
        }

        let mut replacer = BoxModuleGlobals {
            analysis: &self.analysis,
            boxed: &boxed,
        };
        for expr in self.exprs.iter_mut() {
            replacer.visit(expr);
        }

        self
    }

    /// Find all local pure functions, except those defined already at the top level and those defined with 'define',
    /// and replace them with a globally defined function. This means we're not going to be recreating
    /// the function _on every instance_ and instead can just grab them each time.
    /// TODO: @Matt - figure out a way to simplify the construction of closures as well - perhaps introduce
    /// some sort of combinator for closures as well.
    pub fn lift_all_local_functions(&mut self) -> &mut Self {
        let mut lifter = LiftPureFunctionsToGlobalScope::new(&self.analysis);

        for expr in self.exprs.iter_mut() {
            lifter.visit(expr);
        }

        if !lifter.lifted_functions.is_empty() {
            // This is a silly little way to put the lifted functions actually at the top of
            // the expression list
            lifter.lifted_functions.append(self.exprs);

            *self.exprs = lifter.lifted_functions;

            // log::debug!("Re-running the analysis after lifting local functions");
            self.analysis.fresh_from_exprs(self.exprs);
            self.analysis.populate_captures(self.exprs);
        }

        self
    }

    pub(crate) fn replace_non_shadowed_globals_with_builtins(
        &mut self,
        macros: &mut FxHashMap<InternedString, SteelMacro>,
        module_manager: &mut ModuleManager,
        table: &mut FxHashMap<InternedString, InternedString>,
        redefined_builtins: &mut FxHashSet<InternedString>,
        globals: &FxHashMap<InternedString, usize>,
    ) -> &mut Self {
        #[cfg(feature = "profiling")]
        let now = crate::time::Instant::now();

        // Top level defines of prelude names, other than the prelude's own.
        // This includes forward references, which have no `refers_to` yet.
        for expr in self.exprs.iter() {
            collect_redefined_builtins(expr, redefined_builtins);
        }

        let mut replacer = ReplaceBuiltinUsagesWithReservedPrimitiveReferences::new(
            &self.analysis,
            table,
            redefined_builtins,
            globals,
        );

        for expr in self.exprs.iter_mut() {
            replacer.visit(expr);
        }

        let exprs_changed = replacer.changed;

        let mut macro_replacer = ReplaceBuiltinUsagesInsideMacros {
            identifiers_to_replace: replacer.identifiers_to_replace,
            analysis: &self.analysis,
            changed: false,
        };

        for steel_macro in macros.values_mut() {
            if !steel_macro.is_mangled() {
                for expr in steel_macro.exprs_mut() {
                    macro_replacer.visit(expr);
                }

                steel_macro.mark_mangled();
            }
        }

        let mut should_mangle = false;
        for module in module_manager.modules().iter() {
            for steel_macro in module.1.macro_map.values() {
                if !steel_macro.is_mangled() {
                    should_mangle = true;
                    break;
                }
            }
        }

        // Delay mangling the module unless we have to
        if should_mangle {
            for module in module_manager.modules_mut().iter_mut() {
                for steel_macro in alloc::sync::Arc::make_mut(&mut module.1.macro_map).values_mut()
                {
                    if !steel_macro.is_mangled() {
                        for expr in steel_macro.exprs_mut() {
                            macro_replacer.visit(expr);
                        }
                    }

                    steel_macro.mark_mangled();
                }
            }
        }

        macro_replacer.changed = false;

        for expr in self.exprs.iter_mut() {
            macro_replacer.visit(expr);
        }

        #[cfg(feature = "profiling")]
        log::info!(
            target: "pipeline_time",
            "Replacing non shadowed globals time: {:?}",
            now.elapsed()
        );

        if exprs_changed || macro_replacer.changed {
            self.analysis.fresh_from_exprs(self.exprs);
        }

        self
    }

    pub(crate) fn remove_unused_globals_with_prefix(
        &mut self,
        prefix: &str,
        macros: &FxHashMap<InternedString, SteelMacro>,
        module_manager: &ModuleManager,
        procedural_macro_modules: &[CompactString],
    ) -> &mut Self {
        #[cfg(feature = "profiling")]
        let now = crate::time::Instant::now();

        let module_get_interned: InternedString = "%module-get%".into();
        let proto_hash_get: InternedString = "%proto-hash-get%".into();

        let steel_constant_module: InternedString = "%-builtin-module-steel/constants".into();
        let void: InternedString = "void".into();

        let mut collected = CollectReferences {
            idents: rustc_hash::FxHashSet::default(),
        };

        let mut found = false;

        // Optimistically check if there are expressions to remove in the first place
        for expression in self.exprs.iter() {
            match expression {
                ExprKind::Define(define) => {
                    if let Some(name) = define.name.atom_identifier() {
                        if name.resolve().starts_with(prefix) {
                            if let Some(analysis) = define
                                .name
                                .atom_syntax_object()
                                .and_then(|x| self.analysis.get(x))
                            {
                                if analysis.usage_count == 0 {
                                    if let Some(func) =
                                        define.body.list().and_then(|x| x.first_ident())
                                    {
                                        if *func == module_get_interned || *func == proto_hash_get {
                                            // If this is found inside of a macro, do not remove it
                                            found = true;
                                            break;
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
                ExprKind::Begin(b) => {
                    for expression in &b.exprs {
                        if let ExprKind::Define(define) = expression {
                            if let Some(name) = define.name.atom_identifier() {
                                if name.resolve().starts_with(prefix) {
                                    if let Some(analysis) = define
                                        .name
                                        .atom_syntax_object()
                                        .and_then(|x| self.analysis.get(x))
                                    {
                                        if analysis.usage_count == 0 {
                                            if let Some(func) =
                                                define.body.list().and_then(|x| x.first_ident())
                                            {
                                                if *func == module_get_interned
                                                    || *func == proto_hash_get
                                                {
                                                    // println!("REMOVING: {}", define);
                                                    found = true;
                                                    break;
                                                }
                                            }
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
                _ => {}
            }
        }

        if !found {
            #[cfg(feature = "profiling")]
            log::debug!(target: "pipeline_time", "Removing unused globals time: {:?}", now.elapsed());

            return self;
        }

        for steel_macro in macros.values() {
            // println!("Visiting: {}", steel_macro.name().resolve());
            for expr in steel_macro.exprs() {
                collected.visit(expr);
            }
            // }
        }

        for module in module_manager.modules() {
            // println!("Visiting module: {:?}", module.0);
            for steel_macro in module.1.macro_map.values() {
                // println!("Visiting: {}", steel_macro.name().resolve());
                // if !steel_macro.is_mangled() {
                for expr in steel_macro.exprs() {
                    collected.visit(expr);
                }
                // }
            }
        }

        let found = collected.idents;

        // A module's procedural macros can expand to any of its globals
        let kept_by_module = |name: &InternedString| {
            procedural_macro_modules
                .iter()
                .any(|prefix| name.resolve().starts_with(prefix.as_str()))
        };

        let mut removed = false;

        self.exprs.retain_mut(|expression| {
            match expression {
                ExprKind::Define(define) => {
                    if let Some(name) = define.name.atom_identifier() {
                        if name.resolve().starts_with(prefix) {
                            if let Some(analysis) = define
                                .name
                                .atom_syntax_object()
                                .and_then(|x| self.analysis.get(x))
                            {
                                if analysis.usage_count == 0 {
                                    if let Some(func) =
                                        define.body.list().and_then(|x| x.first_ident())
                                    {
                                        if *func == module_get_interned || *func == proto_hash_get {
                                            // If this is found inside of a macro, do not remove it
                                            if found.contains(name) || kept_by_module(name) {
                                                // println!("Keeping: {}", name);
                                                return true;
                                            }

                                            // println!("REMOVING: {}", name);

                                            removed = true;
                                            return false;
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
                ExprKind::Begin(b) => {
                    let mut offset = 0;
                    let total_length = b.exprs.len();

                    b.exprs.retain_mut(|expression| {
                        if let ExprKind::Define(define) = expression {
                            if let Some(name) = define.name.atom_identifier() {
                                if name.resolve().starts_with(prefix) {
                                    if let Some(analysis) = define
                                        .name
                                        .atom_syntax_object()
                                        .and_then(|x| self.analysis.get(x))
                                    {
                                        if analysis.usage_count == 0 {
                                            if let Some(func) =
                                                define.body.list().and_then(|x| x.first_ident())
                                            {
                                                // (%module-get%
                                                //         %-builtin-module-steel/constants
                                                //         (quote
                                                //           void))

                                                if *func == module_get_interned
                                                    || *func == proto_hash_get
                                                {
                                                    // If this is found inside of a macro, do not remove it
                                                    if found.contains(name) || kept_by_module(name)
                                                    {
                                                        // println!("Keeping: {}", name);
                                                        offset += 1;
                                                        return true;
                                                    }

                                                    // println!("4172 - REMOVING: {}", name);

                                                    // if name.resolve().ends_with("parser") {
                                                    //     println!("Removing: {}", name);
                                                    // }

                                                    offset += 1;
                                                    removed = true;
                                                    return false;
                                                }
                                            }
                                        }
                                    }
                                }
                            }
                        } else if let ExprKind::List(l) = expression {
                            if let Some(func) = l.first_ident() {
                                if *func == module_get_interned
                                    && l[1].atom_identifier() == Some(&steel_constant_module)
                                {
                                    if let ExprKind::Quote(q) = &l[2] {
                                        if q.expr.atom_identifier() == Some(&void)
                                            && offset < total_length
                                        {
                                            offset += 1;
                                            removed = true;
                                            return false;
                                        }
                                    }
                                }
                            }
                        }

                        offset += 1;
                        true
                    });
                }
                _ => {}
            }

            true
        });

        #[cfg(feature = "profiling")]
        log::debug!(target: "pipeline_time", "Removing unused globals time: {:?}", now.elapsed());

        // self.exprs.push(ExprKind::ident("void"));

        if removed {
            log::debug!("Re-running the semantic analysis after removing unused globals");

            self.analysis.fresh_from_exprs(self.exprs);
        }

        self
    }

    /// Find lets without arguments and replace these with just the body of the function.
    /// For instance:
    /// ```scheme
    /// (let () (+ 1 2 3 4 5)) ;; => (+ 1 2 3 4 5)
    /// ```
    ///
    /// The other function - `replace_pure_empty_lets_with_body` explicitly refers to anonymous functions
    /// that lets are naively translated to, so something like this:
    ///
    /// ```scheme
    /// ((lambda () (+ 1 2 3 4 5)))
    /// ```
    ///
    pub fn replace_no_argument_lets_with_body(&mut self) -> &mut Self {
        let mut re_run_analysis = false;

        let func = |_: &Analysis, anon: &mut ExprKind| {
            if let ExprKind::Let(l) = anon {
                if l.bindings.is_empty() {
                    let mut dummy = ExprKind::List(List::empty());
                    core::mem::swap(&mut l.body_expr, &mut dummy);
                    *anon = dummy;

                    re_run_analysis = true;

                    return true;
                }
            } else {
                unreachable!()
            }

            false
        };

        self.find_let_call_sites_and_mutate_with(func);

        if re_run_analysis {
            // log::debug!("Re-running the semantic analysis after modifying let call sites");

            self.analysis.fresh_from_exprs(self.exprs);
        }

        self
    }

    pub fn run_black_box(
        &mut self,
        constants: ImmutableHashMap<InternedString, SteelVal, FxBuildHasher>,
        should_mangle: bool,
    ) -> FxHashMap<InternedString, FxHashSet<InternedString>> {
        let map =
            FunctionCallCollector::mangle(&self.analysis, self.exprs, constants, should_mangle);

        // These are all of the global functions referenced
        let global_keys_that_reference_non_constant_function = map
            .iter()
            .filter(|(_, v)| v.is_empty())
            .map(|x| x.0.clone())
            .collect::<FxHashSet<_>>();

        // Only constant evaluatable functions should be ones that references _other_ const functions
        map.into_iter()
            // This can be better - but this more or less excludes anything recursive from being evaluated
            // by the constant evaluator.
            .filter(|(k, v)| !v.contains(k))
            .filter(|(_, v)| {
                !v.is_empty() && v.is_disjoint(&global_keys_that_reference_non_constant_function)
            })
            .collect()

        // map.drain().filter(|x| )

        // map
    }

    /// Find anonymous function calls with no arguments that don't capture anything,
    /// and replace this with just the body of the function. For instance:
    ///
    /// ```scheme
    /// (let () (+ 1 2 3 4 5)) ;; => (+ 1 2 3 4 5)
    ///
    /// ```
    pub fn replace_pure_empty_lets_with_body(&mut self) -> &mut Self {
        let mut re_run_analysis = false;

        let func = |analysis: &Analysis, anon: &mut ExprKind| {
            if let ExprKind::List(l) = anon {
                let arg_count = l.args.len() - 1;
                let function = l.args.get_mut(0).unwrap();

                if let ExprKind::LambdaFunction(f) = function {
                    let analysis = analysis.get_function_info(f).unwrap();

                    if analysis.captured_vars.is_empty() {
                        // log::debug!("Found a function that does not capture variables");

                        if f.args.is_empty() && arg_count == 0 {
                            // Take out the body of the function - we're going to want to use that now
                            let mut dummy = ExprKind::List(List::empty());
                            core::mem::swap(&mut f.body, &mut dummy);
                            *anon = dummy;

                            re_run_analysis = true;

                            // We changed the function call - we should adjust accordingly
                            return true;
                        }
                    }
                } else {
                    unreachable!()
                }
            } else {
                unreachable!()
            }

            false
        };

        self.find_anonymous_function_calls_and_mutate_with(func);

        if re_run_analysis {
            // log::debug!("Re-running the semantic analysis after modifications");

            // self.analysis = Analysis::from_exprs(self.exprs);
            self.analysis.fresh_from_exprs(self.exprs);
        }

        self
    }

    pub fn replace_anonymous_function_calls_with_plain_lets(&mut self) -> &mut Self {
        #[cfg(feature = "profiling")]
        let now = crate::time::Instant::now();

        let re_run_analysis = anonymous_calls_to_lets(self.exprs);

        #[cfg(feature = "profiling")]
        log::debug!(target: "pipeline_time", "Anonymous function calls -> lets time: {:?}", now.elapsed());

        if re_run_analysis {
            // log::debug!("Re-running the semantic analysis after modifications");

            self.changed = true;
            self.analysis.fresh_from_exprs(self.exprs);
        }

        self
    }

    /// `(define operation blue-edge-operation)` binds a value, so the inliner
    /// never treats `operation` as a function and every call to it goes through
    /// a global closure. When neither name is ever `set!` and the target is a
    /// primitive or a lambda-defined global, the two are the same function for
    /// the whole program, so references to the alias (including chains) are
    /// rewritten to the target before inlining runs.
    pub fn resolve_function_aliases(
        &mut self,
        module_map: &crate::HashMap<PathBuf, CompiledModule>,
    ) -> &mut Self {
        if !function_alias_resolution_enabled() {
            return self;
        }

        let assigned = set_targets(self.exprs);

        let mut aliases = FxHashMap::default();
        collect_aliases(self.exprs.iter(), &assigned, &mut aliases);
        if aliases.is_empty() {
            return self;
        }

        let known = known_functions(self.exprs, &assigned, module_map);

        let resolved: FxHashMap<InternedString, InternedString> = aliases
            .keys()
            .filter_map(|alias| {
                let mut target = aliases[alias];
                for _ in 0..16 {
                    match aliases.get(&target) {
                        Some(next) if next != alias => target = *next,
                        _ => break,
                    }
                }
                (target.resolve().starts_with("#%prim.") || known.contains(&target))
                    .then_some((*alias, target))
            })
            .collect();

        if resolved.is_empty() {
            return self;
        }

        let mut rewrite = RewriteAliasReferences {
            analysis: &self.analysis,
            map: &resolved,
            changed: false,
        };
        for expr in self.exprs.iter_mut() {
            rewrite.visit(expr);
        }

        if rewrite.changed {
            self.changed = true;
        }

        self
    }

    /// `(%plain-let ((eq #%prim.eq?)) body)`, as inlining a call that passes a
    /// known function leaves it, becomes `body` with `#%prim.eq?` in place of
    /// `eq`. Run before closure lifting, otherwise a local loop in `body`
    /// captures `eq`, is lifted with it as an extra argument, and calls it
    /// through a value on every iteration.
    pub fn substitute_known_function_bindings(
        &mut self,
        module_map: &crate::HashMap<PathBuf, CompiledModule>,
    ) -> &mut Self {
        if !known_function_args_enabled() {
            return self;
        }

        let assigned = set_targets(self.exprs);

        let known = known_functions(self.exprs, &assigned, module_map);

        let mut pass = SubstituteKnownFunctionBindings {
            known: &known,
            assigned: &assigned,
            changed: false,
        };
        for expr in self.exprs.iter_mut() {
            pass.visit(expr);
        }

        if pass.changed {
            self.changed = true;
        }

        self
    }

    pub fn refresh_variables(&mut self) -> &mut Self {
        for expr in self.exprs.iter_mut() {
            RefreshVars.visit(expr);
        }

        self.changed = false;

        self.analysis.fresh_from_exprs(self.exprs);

        self
    }

    // Modify the call site to point to another kind of expression
    pub fn find_call_sites_and_mutate_with<F>(&mut self, name: &str, func: F)
    where
        F: FnMut(&Analysis, &mut ExprKind),
    {
        let mut find_call_sites = MutateCallSites::new(name, &self.analysis, func);

        for expr in self.exprs.iter_mut() {
            find_call_sites.visit(expr);
        }
    }

    // Locate the call sites of the given global function name, and calls the given function
    // on the node
    pub fn find_call_sites_and_call<F>(&self, name: &str, func: F)
    where
        F: FnMut(&Analysis, &List),
    {
        let mut find_call_sites = FindCallSites::new(name, &self.analysis, func);

        for expr in self.exprs.iter() {
            find_call_sites.visit(expr);
        }
    }

    fn calculate_function_sizes(&mut self) -> FunctionSizeEstimator {
        let mut estimator = FunctionSizeEstimator::default();
        for expr in self.exprs.iter() {
            estimator.visit(expr);
        }

        estimator
    }

    pub fn find_call_sites_and_modify_with_many<F>(&mut self, mapping: HashMap<InternedString, F>)
    where
        F: FnMut(&Analysis, &mut List),
    {
        let mut find_call_sites = FindCallSitesMany {
            analysis: &self.analysis,
            map: mapping,
            proto_hash: "%proto-hash%".into(),
        };

        for expr in self.exprs.iter_mut() {
            find_call_sites.visit(expr);
        }
    }

    pub fn find_call_sites_and_modify_with_many_depth<F>(
        &mut self,
        mapping: HashMap<InternedString, F>,
        depth: usize,
    ) where
        F: FnMut(&Analysis, &mut List),
    {
        let mut find_call_sites = FindCallSitesManyDepth {
            analysis: &self.analysis,
            map: mapping,
            depth,
        };

        for expr in self.exprs.iter_mut() {
            // Reset the depth per expression
            find_call_sites.depth = depth;
            find_call_sites.visit(expr);
        }
    }

    pub fn find_call_sites_and_modify_with_many_mut<F>(
        &mut self,
        sets: HashSet<InternedString>,
        func: F,
    ) where
        F: FnMut(&mut Analysis, &mut List),
    {
        let mut find_call_sites = FindCallSitesManyMut {
            analysis: &mut self.analysis,
            sets,
            func,
        };

        for expr in self.exprs.iter_mut() {
            find_call_sites.visit(expr);
        }
    }

    // Locate the call sites of the given global function, and calls the given function
    // on the node
    pub fn find_call_sites_and_modify_with<F>(&mut self, name: &str, func: F)
    where
        F: FnMut(&Analysis, &mut List),
    {
        let mut find_call_sites = FindCallSites::new(name, &self.analysis, func);

        for expr in self.exprs.iter_mut() {
            find_call_sites.visit(expr);
        }
    }

    pub fn last_usages(&self) -> impl Iterator<Item = &'_ SemanticInformation> {
        self.analysis.info.values().filter(|x| x.last_usage)
    }

    pub fn free_identifiers(&self) -> impl Iterator<Item = &'_ SemanticInformation> {
        self.analysis
            .info
            .values()
            .filter(|x| x.kind == IdentifierStatus::Free)
    }

    pub fn free_identifiers_with_globals<'b: 'a>(
        &self,
        globals: &'b SymbolMap,
    ) -> Vec<(InternedString, &'_ SemanticInformation)> {
        let mut visitor = FreeIdentifierVisitor {
            analysis: &self.analysis,
            globals,
            diagnostics: Vec::new(),
        };

        for expr in self.exprs.iter() {
            visitor.visit(expr);
        }

        visitor.diagnostics
    }

    pub fn unused_variables(&self) -> impl Iterator<Item = &'_ SemanticInformation> {
        self.analysis.info.values().filter(|x| {
            x.usage_count == 0
                && matches!(x.kind, IdentifierStatus::Local | IdentifierStatus::Global)
        })
    }

    pub fn unused_local_variables(&self) -> impl Iterator<Item = &'_ SemanticInformation> {
        self.analysis
            .info
            .values()
            .filter(|x| x.usage_count == 0 && matches!(x.kind, IdentifierStatus::Local))
    }

    pub fn global_defs(&self) -> impl Iterator<Item = &'_ SemanticInformation> {
        self.analysis
            .info
            .values()
            .filter(|x| x.kind == IdentifierStatus::Global)
    }

    pub fn find_top_level_definitions(&self) -> Vec<(InternedString, ExprKind, Span)> {
        let mut visitor = TopLevelDefinitionFinder::new(&self.analysis);

        for expr in self.exprs.iter() {
            visitor.visit(expr);
        }

        visitor.definitions
    }

    pub fn find_let_bindings(&self) -> Vec<(InternedString, Span)> {
        // this traverses the raw AST to find the let* bindings
        // raw AST does not expand the let* macro, resulting in correct results
        let mut visitor = LetBindingsRawAstFinder::new();

        for expr in self.exprs.iter() {
            visitor.visit(expr);
        }

        visitor.definitions
    }

    pub fn find_global_defs(&self) -> Vec<(InternedString, Span)> {
        let mut global_finder = GlobalDefinitionFinder {
            analysis: &self.analysis,
            globals: Vec::new(),
        };

        for expr in self.exprs.iter() {
            global_finder.visit(expr);
        }

        global_finder.globals
    }

    pub fn built_ins(&self) -> impl Iterator<Item = &'_ SemanticInformation> {
        self.analysis.info.values().filter(|x| x.builtin)
    }

    pub fn find_free_identifiers(&self) -> impl Iterator<Item = &'_ SemanticInformation> {
        self.analysis
            .info
            .values()
            .filter(|x| x.kind == IdentifierStatus::Free)
    }

    pub fn find_unused_arguments(&self) -> Vec<(InternedString, Span)> {
        let mut unused = UnusedArguments::new(&self.analysis);

        for expr in self.exprs.iter() {
            unused.visit(expr);
        }

        unused.unused_args
    }

    pub fn find_identifier_at_offset(
        &self,
        offset: usize,
        source_id: SourceId,
    ) -> Option<(&SyntaxObjectId, &SemanticInformation)> {
        self.analysis.info.iter().find(|(_, x)| {
            x.span.range().contains(&(offset as u32)) && x.span.source_id() == Some(source_id)
        })
    }

    // Find semantic context where this offset exist.
    pub fn find_contexts_with_offset(
        &self,
        offset: usize,
        source_id: SourceId,
    ) -> Vec<SemanticInformationType> {
        let mut context_finder = FindContextsWithOffset {
            analysis: &self.analysis,
            offset,
            contexts: Vec::new(),
            source_id,
        };

        for expr in self.exprs.iter() {
            context_finder.visit(expr);
        }

        context_finder.contexts
    }

    // Convert the syntax object ids back to interned strings. Could end up
    // returning nothing if the ids are not found in the target AST, which could
    // happen if the analysis gets invalidated by refreshing the vars.
    pub fn syntax_object_ids_to_identifiers(
        &self,
        ids: &'a mut HashMap<SyntaxObjectId, Option<InternedString>>,
    ) -> &mut HashMap<SyntaxObjectId, Option<InternedString>> {
        let mut identifier_finder = IdentifierFinder { ids };

        for expr in self.exprs.iter() {
            identifier_finder.visit(expr);
        }

        identifier_finder.ids
    }

    /// Converts function applications of the form:
    ///
    /// ((lambda (x) (global-function-call x)) foo)
    ///
    /// Into:
    ///
    /// (global-function-call foo)
    ///
    /// Note: It is important to run this before lambda lifting, since currently
    /// all `lets` are implemented naively as lambdas.
    pub fn elide_single_argument_lambda_applications(&mut self) -> &mut Self {
        let mut elider = ElideSingleArgumentLambdaApplications {
            analysis: &self.analysis,
            re_run_analysis: false,
        };

        for expr in self.exprs.iter_mut() {
            elider.visit(expr);
        }

        if elider.re_run_analysis {
            // log::debug!(
            // "Re-running the semantic analysis after modifications during lambda lifting"
            // );

            self.analysis.fresh_from_exprs(self.exprs);
            self.analysis.populate_captures(self.exprs);
        }

        self
    }

    // A call giving a keyword to a function of the program that takes none is an error, as in
    // Racket. Calls through other values aren't known until they run.
    pub fn check_keyword_arguments_accepted(&mut self) -> Result<&mut Self, SteelErr> {
        fn takes_keywords(l: &LambdaFunction) -> bool {
            match &l.body {
                ExprKind::If(f) => f
                    .test_expr
                    .list()
                    .is_some_and(|x| x.first_ident() == Some(&*PRIM_PLIST_CHECK_KEYWORDS)),
                _ => false,
            }
        }

        let mut plain = HashSet::new();
        let mut defines = Vec::new();
        for expr in self.exprs.iter() {
            match expr {
                ExprKind::Begin(b) => defines.extend(b.exprs.iter()),
                expr => defines.push(expr),
            }
        }
        // Of the builtins only open-output-file and open-input-output-file take one, apply
        // passes them on, and keyword arguments expand to the plist ones
        fn takes_keyword(name: &str) -> bool {
            let name = name.trim_start_matches("#%prim.");
            matches!(
                name,
                "open-output-file" | "open-input-output-file" | "apply"
            ) || name.starts_with("plist-")
        }

        for expr in defines {
            if let ExprKind::Define(d) = expr {
                if is_a_builtin_definition(d) {
                    if let Some(name) = d.name.atom_identifier() {
                        if !takes_keyword(name.resolve()) {
                            plain.insert(*name);
                        }
                    }
                    continue;
                }

                if let (ExprKind::LambdaFunction(l), Some(so)) =
                    (&d.body, d.name.atom_syntax_object())
                {
                    let set = self.analysis.get(so).is_some_and(|x| x.set_bang);
                    // A rest list passes keywords on, as through apply
                    if !set && !l.rest && !takes_keywords(l) {
                        if let Datum::Identifier(name) = so.ty {
                            plain.insert(name);
                        }
                    }
                }
            }
        }

        struct Calls<'b> {
            plain: &'b HashSet<InternedString>,
            analysis: &'b Analysis,
            error: Option<SteelErr>,
        }

        impl<'a> VisitorMutUnitRef<'a> for Calls<'_> {
            fn visit_list(&mut self, l: &'a List) {
                if self.error.is_none() {
                    let head = l.first().and_then(ExprKind::atom_syntax_object);
                    let global = head.filter(|x| match x.ty {
                        Datum::Identifier(name) if name.resolve().starts_with("#%prim.") => {
                            !takes_keyword(name.resolve())
                        }
                        Datum::Identifier(name) => {
                            self.plain.contains(&name)
                                && self
                                    .analysis
                                    .get(x)
                                    .is_some_and(|x| x.kind == IdentifierStatus::Global)
                        }
                        _ => false,
                    });
                    if let Some(head) = global {
                        if let Some(keyword) =
                            l.args[1..].iter().find(|x| call_keyword(x).is_some())
                        {
                            self.error = Some(
                                SteelErr::new(
                                    crate::rerrs::ErrorKind::BadSyntax,
                                    format!(
                                        "{}: procedure does not accept keyword arguments",
                                        crate::compiler::passes::begin::written_name(
                                            head.ty.identifier().unwrap().resolve()
                                        )
                                    ),
                                )
                                .with_span(keyword.span()),
                            );
                        }
                    }
                }
                for expr in &l.args {
                    self.visit(expr);
                }
            }
            fn visit_quote(&mut self, _: &'a Quote) {}
        }

        let mut calls = Calls {
            plain: &plain,
            analysis: &self.analysis,
            error: None,
        };
        for expr in self.exprs.iter() {
            calls.visit(expr);
        }

        match calls.error {
            Some(error) => Err(error),
            None => Ok(self),
        }
    }

    pub fn check_if_values_are_redefined(&mut self) -> Result<&mut Self, SteelErr> {
        // TODO: Maybe reuse this memory somehow?
        let mut non_builtin_definitions = HashSet::new();

        for expr in self.exprs.iter() {
            match expr {
                ExprKind::Define(d) => {
                    if is_a_builtin_definition(d) || is_a_require_definition(d) {
                        continue;
                    }

                    let name = d.name.atom_identifier().unwrap();

                    if non_builtin_definitions.contains(name) {
                        let name = if name.resolve().starts_with(MANGLER_PREFIX) {
                            name.resolve().split_once(MANGLER_SEPARATOR).unwrap().1
                        } else {
                            name.resolve()
                        };

                        stop!(BadSyntax => format!("Variable re defined within the top level definition: {}", name); d.location.span);
                    }

                    non_builtin_definitions.insert(d.name.atom_identifier().unwrap());
                }
                ExprKind::Begin(b) => {
                    for e in &b.exprs {
                        if let ExprKind::Define(d) = e {
                            if is_a_builtin_definition(d) || is_a_require_definition(d) {
                                continue;
                            }

                            let name = d.name.atom_identifier().unwrap();

                            if non_builtin_definitions.contains(name) {
                                let name = if name.resolve().starts_with(MANGLER_PREFIX) {
                                    name.resolve().split_once(MANGLER_SEPARATOR).unwrap().1
                                } else {
                                    name.resolve()
                                };

                                stop!(BadSyntax => format!("Variable re defined within the top level definition: {}", name); d.location.span);
                            }

                            non_builtin_definitions.insert(d.name.atom_identifier().unwrap());
                        }
                    }
                }
                _ => {}
            }
        }

        Ok(self)
    }

    // When its a constant list, and its been used once
    pub fn lower_rest_arguments(&mut self) -> &mut Self {
        if lower_rest_arguments_with(self.exprs, &self.analysis) {
            self.analysis.fresh_from_exprs(self.exprs);
        }

        self
    }

    /// Order top level function definitions so a definition follows the ones it
    /// calls. Closures compile as they're constructed, so with top down code the
    /// JIT has nothing to specialise at each forward call site. Only runs of
    /// adjacent function definitions move, since defining a lambda has no
    /// effect; anything else ends the run, and a name defined twice never moves.
    pub fn sort_top_level_defines(&mut self) -> &mut Self {
        if !topo_defines_enabled() {
            return self;
        }

        // `Begin`s included, so a name defined twice never moves.
        fn count_defines(exprs: &[ExprKind], counts: &mut HashMap<InternedString, usize>) {
            for expr in exprs {
                match expr {
                    ExprKind::Define(d) => {
                        if let Some(name) = d.name.atom_identifier() {
                            *counts.entry(*name).or_default() += 1;
                        }
                    }
                    ExprKind::Begin(b) => count_defines(&b.exprs, counts),
                    _ => {}
                }
            }
        }

        let mut definitions = HashMap::new();
        count_defines(self.exprs, &mut definitions);

        fn sort_runs(
            exprs: Vec<ExprKind>,
            definitions: &HashMap<InternedString, usize>,
            reordered: &mut bool,
        ) -> Vec<ExprKind> {
            let movable = |expr: &ExprKind| match expr {
                ExprKind::Define(d) => {
                    matches!(d.body, ExprKind::LambdaFunction(_))
                        && d.name
                            .atom_identifier()
                            .and_then(|n| definitions.get(n))
                            .is_some_and(|count| *count == 1)
                }
                _ => false,
            };

            let mut out = Vec::with_capacity(exprs.len());
            let mut run: Vec<ExprKind> = Vec::new();

            for mut expr in exprs {
                if movable(&expr) {
                    run.push(expr);
                    continue;
                }
                if run.len() > 1 {
                    *reordered = true;
                }
                out.extend(sort_define_run(std::mem::take(&mut run)));

                // Top level defines usually arrive inside a `Begin`, same
                // split as `non_mutated_globals`.
                if let ExprKind::Begin(b) = &mut expr {
                    let inner = std::mem::take(&mut b.exprs);
                    b.exprs = sort_runs(inner, definitions, reordered);
                }
                out.push(expr);
            }
            if run.len() > 1 {
                *reordered = true;
            }
            out.extend(sort_define_run(run));
            out
        }

        let originals = std::mem::take(&mut *self.exprs);
        let mut reordered = false;
        *self.exprs = sort_runs(originals, &definitions, &mut reordered);

        if crate::config::config().topo_log {
            eprintln!(
                "topo: {} top level exprs, reordered={reordered}",
                self.exprs.len()
            );
        }

        if reordered {
            self.changed = true;
            self.analysis.fresh_from_exprs(self.exprs);
        }

        self
    }

    pub fn lift_closures(&mut self) -> &mut Self {
        let mut lifter = LiftClosuresToGlobalScope::new(&self.analysis);
        // How many functions were lifted up to each expression, so each one can go
        // back next to the expression it came out of.
        let mut lifted_by_expr = Vec::with_capacity(self.exprs.len());
        for expr in self.exprs.iter_mut() {
            lifter.visit(expr);
            lifter.found_funcs.clear();
            lifted_by_expr.push(lifter.lifted_functions.len());
        }

        if lifter.lifted_functions.is_empty() {
            return self;
        }

        // A function lifted out of a nested let can call one lifted out of an
        // enclosing let, and that call site was not reachable from the enclosing
        // let once it moved. Everything lifted now sits in one list, so replay
        // every replacer over all of it.
        {
            let LiftClosuresToGlobalScope {
                lifted_functions,
                pending_replacers,
                ..
            } = &mut lifter;

            let exprs = &mut *self.exprs;

            let mut rewrites = LiftedRewrites::new(pending_replacers);
            for expr in lifted_functions.iter_mut() {
                rewrites.visit(expr);
            }
            for expr in exprs.iter_mut() {
                rewrites.visit(expr);
            }
        }

        if lift_dead_captures_enabled() {
            let LiftClosuresToGlobalScope {
                lifted_functions,
                lifted_captures,
                ..
            } = &mut lifter;
            eliminate_dead_captured_params(lifted_functions, self.exprs, lifted_captures);
        }

        // At the front they'd be constructed (and jit compiled) before the
        // requires and defines they call have run.
        if lift_in_place_enabled() {
            let lifted = std::mem::take(&mut lifter.lifted_functions);
            let originals = std::mem::take(&mut *self.exprs);
            let mut out = Vec::with_capacity(lifted.len() + originals.len());
            let mut lifted = lifted.into_iter();
            let mut taken = 0usize;
            for (i, expr) in originals.into_iter().enumerate() {
                let upto = lifted_by_expr[i];
                while taken < upto {
                    if let Some(f) = lifted.next() {
                        out.push(f);
                    }
                    taken += 1;
                }
                out.push(expr);
            }
            out.extend(lifted);
            *self.exprs = out;
        } else {
            lifter.lifted_functions.append(&mut self.exprs);
            *self.exprs = lifter.lifted_functions;
        }

        self.changed = true;
        self.analysis.fresh_from_exprs(self.exprs);

        self
    }

    // TODO: Right now this lifts and renames, but it does not handle
    // The extra arguments necessary for this to work
    pub fn lift_pure_local_functions(&mut self) -> &mut Self {
        let mut overall_lifted = Vec::new();
        let mut re_run_analysis = false;

        let exprs_len = self.exprs.len();

        // Window in to the individual values - we're going to want to get access to each of the other ones individually
        for i in 0..exprs_len {
            let mut local_funcs = LiftLocallyDefinedFunctions::new(&self.analysis);

            // Just borrow for exactly how long we need it for
            local_funcs.visit(self.exprs.get_mut(i).unwrap());

            if !local_funcs.lifted_functions.is_empty() {
                re_run_analysis = true;
            }

            // Move out the local functions
            let mut local_functions = local_funcs.lifted_functions;

            let ids = local_functions
                .iter()
                .map(|x| {
                    if let ExprKind::Define(d) = x {
                        // log::debug!("Found a local function to lift: {}", d.name);
                        d.name.atom_syntax_object().unwrap().syntax_object_id
                    } else {
                        unreachable!()
                    }
                })
                .collect::<SmallVec<[_; 8]>>();

            for id in ids {
                // One name for the definition and every use
                let Some(original) = local_functions.iter().find_map(|f| match f {
                    ExprKind::Define(d) => d
                        .name
                        .atom_syntax_object()
                        .filter(|syn| syn.syntax_object_id == id)
                        .and(d.name.atom_identifier().copied()),
                    _ => None,
                }) else {
                    continue;
                };
                let lifted: InternedString = generated_name(
                    |name, id| format!("##lambda-lifting##{}{}", name, id),
                    original.resolve(),
                    id.0,
                )
                .into();
                let mut find_call_site_by_id =
                    FindUsages::new(id, &self.analysis, |_: &Analysis, usage: &mut Atom| {
                        if let Some(ident) = usage.ident_mut() {
                            *ident = lifted;
                            true
                        } else {
                            false
                        }
                    });

                // Mutate the call sites of the original expression we were visiting
                // Similar to here - just borrow exactly how long we need it for
                find_call_site_by_id.visit(self.exprs.get_mut(i).unwrap());
                // Now also mutate the bodies of any of the functions as well
                for local_function in &mut local_functions {
                    find_call_site_by_id.visit(local_function);
                    // println!("Function: {}", local_function);

                    // Also update the name
                    if let ExprKind::Define(define) = local_function {
                        if let Some(syntax_object) = define.name.atom_syntax_object() {
                            if syntax_object.syntax_object_id != id {
                                continue;
                            }
                        }

                        if let Some(name) = define.name.atom_identifier_mut() {
                            *name = lifted;
                        } else {
                            unreachable!("This should explicitly be an identifier here - perhaps a macro was invalid?");
                        }
                    } else {
                        unreachable!("These should only be defines by design");
                    }
                }

                // Visit the other ones
                for j in 0..exprs_len {
                    if i != j {
                        // println!("Revisiting: {}", self.exprs.get_mut(j).unwrap());
                        find_call_site_by_id.visit(self.exprs.get_mut(j).unwrap());
                    }
                }

                // Also visit those that have been lifted out
                // for expr in &mut overall_lifted {
                //     println!("Visiting: {}", expr);
                //     find_call_site_by_id.visit(expr);
                // }

                // Check if we need to re run this analysis - if we've made any modifications up to this point, we
                // Need to re run the analysis afterwards
                re_run_analysis |= find_call_site_by_id.modified;
            }

            // Put the lifted expressions back at the end - they _probably_ should go to the front, but for now
            // Lets just put them at the back
            overall_lifted.append(&mut local_functions);
        }

        // Same as the above - just getting around a double mutable borrow.
        // Move the lifted functions to the back of the original expression list
        // self.exprs.append(&mut overall_lifted);

        overall_lifted.append(self.exprs);
        *self.exprs = overall_lifted;

        if re_run_analysis {
            // log::debug!(
            //     "Re-running the semantic analysis after modifications during lambda lifting"
            // );

            self.analysis.fresh_from_exprs(self.exprs);
            // = Analysis::from_exprs(self.exprs);
            // self.analysis.populate_captures(self.exprs);
        }

        self
    }

    pub fn resolve_alias(&self, id: SyntaxObjectId) -> Option<SyntaxObjectId> {
        self.analysis.resolve_alias(id)
    }

    pub fn resolve_reference(&self, id: SyntaxObjectId) -> SyntaxObjectId {
        self.analysis.resolve_reference(id)
    }

    pub fn flatten_anonymous_functions(&mut self) {
        FlattenAnonymousFunctionCalls::flatten(&self.analysis, self.exprs);
    }

    pub fn flatten_empty_lets(&mut self) {
        FlattenEmptyLets::flatten(self.exprs)
    }

    /// Binds `(car x)` ahead of a call that also passes `(cdr x)`.
    /// See `HoistCarBeforeCdr`.
    pub fn hoist_car_before_cdr(&mut self) -> usize {
        if !hoist_car_enabled() {
            return 0;
        }

        HoistCarBeforeCdr::hoist(self.exprs)
    }

    /// See `SetBoxValueFirst`.
    pub fn set_box_value_first(&mut self) -> usize {
        if !set_box_value_first_enabled() {
            return 0;
        }

        SetBoxValueFirst::run(self.exprs)
    }

    /// Drops the binding that `or` expands into, where that is sound.
    /// See `SimplifyOrBindings`.
    pub fn simplify_or_bindings(&mut self) -> usize {
        if !simplify_or_enabled() {
            return 0;
        }

        SimplifyOrBindings::simplify(self.exprs)
    }

    pub fn remove_unused_imports(&mut self) {
        let mut unused = RemovedUnusedImports::new(&self.analysis);
        for expr in self.exprs.iter_mut() {
            unused.visit(expr);
        }
    }

    pub fn remove_unused_define_imports(&mut self, provided: &FxHashSet<InternedString>) {
        let mut unused = RemoveUnusedDefineImports::new(&self.analysis, provided);
        for expr in self.exprs.iter_mut() {
            unused.visit(expr);
        }

        self.exprs.retain(|x| {
            if let ExprKind::Begin(b) = x {
                !b.exprs.is_empty()
            } else {
                true
            }
        });
    }

    pub fn non_mutated_globals(&mut self) -> Vec<InternedString> {
        // Attempt to figure out which globals... aren't mutated?
        // Such that we can then grab the values
        let mut names = Vec::new();

        // Collect `set!` targets by name first. See `CollectSetTargets` for why
        // the per-define `set_bang` flag cannot be trusted on its own.
        let mutated = set_targets(self.exprs);

        for expr in self.exprs.iter() {
            match expr {
                ExprKind::Define(d) => {
                    let name = if let Some(name) = d.name.atom_syntax_object() {
                        name
                    } else {
                        continue;
                    };

                    if let Some(analysis) = self.analysis.get(name) {
                        if !analysis.set_bang {
                            let name = d.name.atom_identifier().unwrap();
                            if !mutated.contains(name) {
                                names.push(*name);
                            }
                        }
                    }
                }

                ExprKind::Begin(b) => {
                    for expr in b.exprs.iter() {
                        if let ExprKind::Define(d) = expr {
                            let name = if let Some(name) = d.name.atom_syntax_object() {
                                name
                            } else {
                                continue;
                            };

                            if let Some(analysis) = self.analysis.get(name) {
                                if !analysis.set_bang {
                                    let name = d.name.atom_identifier().unwrap();
                                    if !mutated.contains(name) {
                                        names.push(*name);
                                    }
                                }
                            }
                        }
                    }
                }

                _ => {}
            }
        }

        names
    }
}

#[cfg(test)]
mod analysis_pass_tests {

    use crate::{
        parser::{ast::AstTools, parser::Parser},
        rerrs::ErrorKind,
    };

    use super::*;

    fn with_tests_branched(source: &str) -> String {
        let mut exprs = Parser::parse(source).unwrap();
        BranchOnTestParts::rewrite_tests(&mut exprs);
        exprs
            .iter()
            .map(|e| e.to_string())
            .collect::<Vec<_>>()
            .join(" ")
    }

    #[test]
    fn a_test_that_is_a_branch_is_branched_on_by_part() {
        for (before, after) in [
            ("(if (if a b #f) x y)", "(if a (if b x y) y)"),
            ("(if (if a #t b) x y)", "(if a x (if b x y))"),
            ("(if (if a #f b) x y)", "(if a y (if b x y))"),
            ("(if (if a b 1) x y)", "(if a (if b x y) x)"),
            ("(if (if a #t #f) (f x) (g y))", "(if a (f x) (g y))"),
            ("(if (if a #f #t) (f x) (g y))", "(if a (g y) (f x))"),
            (
                "(if (if a (if b c #f) #f) (f x) y)",
                "(if a (if b (if c (f x) y) y) y)",
            ),
            (
                "(if (%plain-let ((z (f a))) (if z z b)) x y)",
                "(if (f a) x (if b x y))",
            ),
        ] {
            assert_eq!(with_tests_branched(before), after);
        }
    }

    #[test]
    fn a_test_is_left_whole_when_branching_on_it_would_copy_much() {
        for unchanged in [
            // The arm that would be written twice is more than a small call
            "(if (if a b #f) x (f (g y)))",
            "(if (%plain-let ((z a)) (if z z b)) (f (g x)) y)",
            // Neither part is a constant
            "(if (if a b c) x y)",
            // The binding is used again
            "(if (%plain-let ((z a)) (if z z (f z))) x y)",
        ] {
            let parsed = Parser::parse(unchanged).unwrap()[0].to_string();
            assert_eq!(with_tests_branched(unchanged), parsed);
        }
    }

    // Without `STEEL_SEPARATE_MODULES` a short program doesn't inline across
    // modules, a module of its own or not
    #[test]
    fn short_programs_dont_inline_across_modules() {
        if crate::config::config().separate_modules {
            return;
        }
        let mut engine = crate::steel_vm::engine::Engine::new();
        engine.register_steel_module(
            "inline-check/tiny".to_string(),
            "(provide tiny-add) (define (tiny-add x) (+ x 1))".to_string(),
        );
        engine.register_steel_module(
            "inline-check/user".to_string(),
            "(require \"inline-check/tiny\") (provide g) (define (g y) (tiny-add y))".to_string(),
        );
        engine.run("(require \"inline-check/tiny\")").unwrap();
        // A short compile: one small module and two forms
        let lowered = engine
            .emit_expanded_ast("(require \"inline-check/user\") (g 1)", None)
            .unwrap();
        let text: String = lowered
            .iter()
            .map(|e| e.to_string())
            .collect::<Vec<_>>()
            .join("\n");
        let g = text
            .split("(define ")
            .find(|d| d.contains("__g "))
            .unwrap_or_else(|| panic!("no g:\n{text}"));
        assert!(
            g.contains("tiny-add"),
            "tiny-add was inlined into g:\n{text}"
        );
    }

    // Inside a module lowered on its own, a lifted function's definition and
    // its uses get one name between them
    #[test]
    fn generated_names_in_a_module_match_their_uses() {
        let script = r#"
(define (f x)
  (define (g y) (+ y 1))
  (define (h y) (* (g y) 2))
  (list (g x) (h x) (g (g x))))
"#;
        let mut exprs = Parser::parse(script).unwrap();
        with_generated_name_suffix(Some("##mm999__%#__".to_string()), || {
            let mut analysis = SemanticAnalysis::new(&mut exprs);
            analysis.lift_pure_local_functions();
        });
        let text: String = exprs
            .iter()
            .map(|e| e.to_string())
            .collect::<Vec<_>>()
            .join("\n");
        let names: std::collections::BTreeSet<&str> = text
            .split(|c: char| c.is_whitespace() || c == '(' || c == ')')
            .filter(|w| w.starts_with("##lambda-lifting##"))
            .collect();
        assert!(names.len() >= 2, "g and h are lifted:\n{text}");
        for name in &names {
            assert!(name.ends_with("@##mm999__%#__"), "{name}");
            assert!(
                text.contains(&format!("(define {name}")),
                "{name} is used but not defined:\n{text}"
            );
        }
    }

    #[test]
    fn test_unused_arguments() {
        let script = r#"

(define lambda-lifting##loop119067
  (λ (port sum)
    (%plain-let
     ((next-line (read-line-from-port port)))
     (if (equal? (quote eof) next-line)
         sum
         (lambda-lifting##loop119067
          port
          (+ sum
             (%plain-let ((digits (filter char-digit? next-line)))
                         (%plain-let ((first-digit (first digits)) (second-digit (last digits)))
                                     (string->number (list->string (list first-digit
                                                                         second-digit)))))))))))

(define lambda-lifting##trie-contains-inner?119977
  (λ (node char-list)
    (if (empty? char-list)
        #true
        (if (char=? (trie-char node) (car char-list))
            (%plain-let ((children-matched
                          (map (λ (node4)
                                 (lambda-lifting##trie-contains-inner?119977 node4 (cdr char-list)))
                               (trie-children node))))
                        (if (empty? children-matched) #true (list? (member #true children-matched))))
            #false))))

(define lambda-lifting##loop120600
  (λ (port sum)
    (%plain-let ((next-line (read-line-from-port port)))
                (if (equal? (quote eof) next-line)
                    sum
                    (lambda-lifting##loop120600 port (+ sum (process-line next-line)))))))

(define scan
  (λ (path) (%plain-let ((file (open-input-file path))) (lambda-lifting##loop119067 file 0))))

(displayln (scan "aoc/day1.data"))

(define word-map
  (transduce (list (cons "one" "1")
                   (cons "two" "2")
                   (cons "three" "3")
                   (cons "four" "4")
                   (cons "five" "5")
                   (cons "six" "6")
                   (cons "seven" "7")
                   (cons "eight" "8")
                   (cons "nine" "9")
                   (cons "1" "1")
                   (cons "2" "2")
                   (cons "3" "3")
                   (cons "4" "4")
                   (cons "5" "5")
                   (cons "6" "6")
                   (cons "7" "7")
                   (cons "8" "8")
                   (cons "9" "9"))
             (mapping (λ (pair) (cons (string->list (car pair)) (cadr pair))))
             (into-hashmap)))

(define sample
  (map
   symbol->string
   (quote
    (two1nine eightwothree abcone2threexyz xtwone3four 4nineeightseven2 zoneight234 7pqrstsixteen))))

(displayln sample)

(begin
  (define ___trie-options___
    (hash (quote #:transparent)
          #true
          (quote #:name)
          (quote trie)
          (quote #:fields)
          (quote (char children end-word? word-up-to))
          (quote #:printer)
          (λ (obj printer-function)
            (begin
              (display "(")
              (display (symbol->string (quote trie)))
              (display " ")
              (printer-function (trie-char obj))
              (display " ")
              (printer-function (trie-children obj))
              (display " ")
              (printer-function (trie-end-word? obj))
              (display " ")
              (printer-function (trie-word-up-to obj))
              (display ")")))
          (quote #:mutable)
          #false))
  (define trie (quote unintialized))
  (define struct:trie (quote uninitialized))
  (define trie? (quote uninitialized))
  (define trie-char (quote uninitialized))
  (define trie-children (quote uninitialized))
  (define trie-end-word? (quote uninitialized))
  (define trie-word-up-to (quote uninitialized))
  (%plain-let ((prototypes (make-struct-type (quote trie) 4)))
              (%plain-let ((struct-type-descriptor (list-ref prototypes 0))
                           (constructor-proto (list-ref prototypes 1))
                           (predicate-proto (list-ref prototypes 2))
                           (getter-proto (list-ref prototypes 3)))
                          (begin
                            (set! struct:trie struct-type-descriptor)
                            (#%vtable-update-entry! struct-type-descriptor #false ___trie-options___)
                            (set! trie constructor-proto)
                            (set! trie? predicate-proto)
                            (set! trie-char (λ (this) (getter-proto this 0)))
                            (set! trie-children (λ (this) (getter-proto this 1)))
                            (set! trie-end-word? (λ (this) (getter-proto this 2)))
                            (set! trie-word-up-to (λ (this) (getter-proto this 3)))
                            void))))

(define empty (quote ()))

(define empty-trie (trie void empty #false empty))

(define flatten
  (λ (lst)
    (if (null? lst)
        empty
        (if (list? lst) (append (flatten (car lst)) (flatten (cdr lst))) (list lst)))))

(define create-children
  (λ (char-list lst prefix-chars)
    (if (= (length char-list) 1)
        (handle-last-letter char-list lst prefix-chars)
        (handle-intern-letter char-list lst prefix-chars))))

(define handle-last-letter
  (λ (char-list lst prefix-chars)
    (%plain-let
     ((char (first char-list)))
     (%plain-let
      ((next-prefix (push-back prefix-chars char)))
      (if (empty? lst)
          (list (trie char empty #true next-prefix))
          (if (< char (trie-char (first lst)))
              (cons (trie char empty #true next-prefix) lst)
              (if (equal? char (trie-char (first lst)))
                  (cons (trie char (trie-children (first lst)) #true next-prefix) (rest lst))
                  (cons (first lst) (create-children char-list (rest lst) prefix-chars)))))))))

(define handle-intern-letter
  (λ (char-list lst prefix-chars)
    (%plain-let
     ((char (first char-list)))
     (%plain-let
      ((next-prefix (push-back prefix-chars char)))
      (if (empty? lst)
          (list (trie char (create-children (rest char-list) empty next-prefix) #false next-prefix))
          (if (< char (trie-char (first lst)))
              (cons
               (trie char (create-children (rest char-list) empty next-prefix) #false next-prefix)
               lst)
              (if (equal? char (trie-char (first lst)))
                  (cons
                   (trie char
                         (create-children (rest char-list) (trie-children (first lst)) next-prefix)
                         (trie-end-word? (first lst))
                         (trie-word-up-to (first lst)))
                   (rest lst))
                  (cons (first lst) (create-children char-list (rest lst) prefix-chars)))))))))

(define insert
  (λ (root-trie word)
    (%plain-let ((char-list (string->list word)))
                (trie (trie-char root-trie)
                      (create-children char-list (trie-children root-trie) empty)
                      (trie-end-word? root-trie)
                      (trie-word-up-to root-trie)))))

(define trie<? (λ (trie-node1 trie-node2) (< (trie-char trie-node1) (trie-char trie-node2))))

(define build-trie-from-list-of-words
  (λ (trie list-of-words)
    (if (= (length list-of-words) 1)
        (insert trie (first list-of-words))
        (build-trie-from-list-of-words (insert trie (first list-of-words)) (rest list-of-words)))))

(define trie-sort
  (λ (list-of-words)
    (%plain-let ((new-trie (build-trie-from-list-of-words empty-trie list-of-words)))
                (pre-order new-trie))))

(define pre-order
  (λ (trie-node)
    (if (trie-end-word? trie-node)
        (cons (list->string (trie-word-up-to trie-node))
              (flatten (map pre-order (trie-children trie-node))))
        (flatten (map pre-order (trie-children trie-node))))))

(define trie-contains-prefix?
  (λ (root word)
    (%plain-let
     ((root-word-char-list (if (string? word) (string->list word) word)))
     (list? (member #true
                    (map (λ (node)
                           (lambda-lifting##trie-contains-inner?119977 node root-word-char-list))
                         (trie-children root)))))))

(define my-trie
  (build-trie-from-list-of-words empty-trie
                                 (quote ("one" "two"
                                               "three"
                                               "four"
                                               "five"
                                               "six"
                                               "seven"
                                               "eight"
                                               "nine"
                                               "1"
                                               "2"
                                               "3"
                                               "4"
                                               "5"
                                               "6"
                                               "7"
                                               "8"
                                               "9"))))

(define check-slices
  (λ (trie-root word-map line)
    (%plain-let
     ((line-length (length line)) (loop 123))
     (%plain-let
      ((loop4 (#%box loop)))
      (%plain-let ((_____loop0 (λ (offset amount accum)
                                 (if (> (+ offset amount) line-length)
                                     (reverse accum)
                                     (if (trie-contains-prefix? trie-root (slice line offset amount))
                                         (if (hash-contains? word-map (slice line offset amount))
                                             ((#%unbox loop4)
                                              (+ offset 1)
                                              1
                                              (cons (hash-get word-map (slice line offset amount))
                                                    accum))
                                             ((#%unbox loop4) offset (+ 1 amount) accum))
                                         ((#%unbox loop4) (+ 1 offset) 1 accum))))))
                  (begin
                    (#%set-box! loop4 _____loop0)
                    ((#%unbox loop4) 0 1 (quote ()))))))))

(define process-line
  (λ (line)
    (%plain-let ((result (check-slices my-trie word-map (string->list line))))
                (string->number (apply string-append (list (first result) (last result)))))))

(define scan2
  (λ (path) (%plain-let ((file (open-input-file path))) (lambda-lifting##loop120600 file 0))))

(displayln (scan2 "aoc/day1.data"))
        "#;

        let mut exprs = Parser::parse(script).unwrap();
        let analysis = SemanticAnalysis::new(&mut exprs);
        // analysis.replace_pure_empty_lets_with_body();

        // Log the free identifiers
        let free_vars = analysis.find_unused_arguments();

        for var in free_vars {
            crate::rerrs::report_info(
                ErrorKind::FreeIdentifier.to_error_code(),
                "input.rkt",
                script,
                "unused arguments".to_string(),
                var.1,
            );
        }
    }

    #[test]
    fn test_free_identifiers() {
        let script = r#"

(begin
 (define ___mcons-options___
        (hash
           (quote
             #:fields)
           (quote
             (mcar mcdr))
           (quote
             #:transparent)
           #false
           (quote
             #:name)
           (quote
             mcons)
           (quote
             #:printer)
           (λ (obj printer)
             (if (mlist? obj)
               (begin
                (simple-display "'")
                     (printer (mcons->list obj)))
               (begin
                (simple-display "'(")
                     (printer (mcons-mcar obj))
                     (simple-display " . ")
                     (printer (mcons-mcdr obj))
                     (simple-display ")"))))
           (quote
             #:mutable)
           #true))
      (define mcons
        (quote
          unintialized))
      (define struct:mcons
        (quote
          uninitialized))
      (define mcons?
        (quote
          uninitialized))
      (define mcons-mcar
        (quote
          uninitialized))
      (define mcons-mcdr
        (quote
          uninitialized))
      (define set-mcons-mcar!
        (quote
          unintialized))
      (define set-mcons-mcdr!
        (quote
          unintialized))
      (%plain-let ((prototypes (make-struct-type
             (quote
               mcons)
             2)))
        (%plain-let ((struct-type-descriptor (list-ref
               prototypes
               0))
            (constructor-proto (list-ref prototypes 1))
            (predicate-proto (list-ref prototypes 2))
            (getter-proto (list-ref prototypes 3)))
          (begin
           (set! struct:mcons struct-type-descriptor)
                (#%vtable-update-entry!
                   struct-type-descriptor
                   #false
                   ___mcons-options___)
                (set! mcons
                  (λ (mcar mcdr)
                    (constructor-proto
                       (#%box mcar)
                       (#%box mcdr))))
                (set! mcons? predicate-proto)
                (set! mcons-mcar
                  (λ (this)
                    (#%unbox (getter-proto this 0))))
                (set! mcons-mcdr
                  (λ (this)
                    (#%unbox (getter-proto this 1))))
                (set! set-mcons-mcar!
                  (λ (this value)
                    (#%set-box!
                       (getter-proto this 0)
                       value)))
                (set! set-mcons-mcdr!
                  (λ (this value)
                    (#%set-box!
                       (getter-proto this 1)
                       value)))
                void))))

(define lambda-lifting##loop118915
  (λ (mutable-cons3 builder)
    (if (not
         (mcons?
            (%plain-let ((result (mcons-mcdr
                   mutable-cons3)))
              (begin
               (simple-display
                       (quote
                         (mcons-mcdr mutable-cons)))
                    (simple-display " = ")
                    (simple-displayln result)
                    result))))
      (#%prim.cons (mcons-mcar mutable-cons3) builder)
      (lambda-lifting##loop118915
         (mcons-mcdr mutable-cons3)
         (#%prim.cons
            (mcons-mcar mutable-cons3)
            builder)))))

(define set-car!
  set-mcons-mcar!)

(define set-cdr!
  set-mcons-mcdr!)

(define mcons->list
  (λ (mutable-cons)
    (reverse
       (lambda-lifting##loop118915
          mutable-cons
          (quote
            ())))))

(define mlist?
  (λ (cell)
    (%plain-let ((next (mcons-mcdr cell)))
      (%plain-let ((z (mcons? next)))
        (if z z (null? next))))))

(define pair?
  (λ (x)
    (%plain-let ((z (mcons? x)))
      (if z z (#%prim.pair? x)))))

(define cons
  (λ (a b !!dummy-rest-arg!!)
    (%plain-let ((!!dummy-rest-arg!!3 (apply
           %keyword-hash
           !!dummy-rest-arg!!)))
      (%plain-let ((mutable (%plain-let ((mutable (hash-try-get
                 !!dummy-rest-arg!!3
                 (quote
                   #:mutable))))
            (if (hash-contains?
                 !!dummy-rest-arg!!3
                 (quote
                   #:mutable))
              mutable
              #false))))
        (if mutable
          (mcons a b)
          (if (list? b)
            (#%prim.cons a b)
            (if (mcons? b)
              (mcons a b)
              (#%prim.cons a b))))))))

(define car
  (λ (a)
    (if (mcons? a) (mcons-mcar a) (#%prim.car a))))

(define cdr
  (λ (a)
    (if (mcons? a) (mcons-mcdr a) (#%prim.cdr a))))

        "#;

        let mut exprs = Parser::parse(script).unwrap();
        let mut analysis = SemanticAnalysis::new(&mut exprs);
        analysis.replace_pure_empty_lets_with_body();

        // Log the free identifiers
        let free_vars = analysis.find_free_identifiers();

        for var in free_vars {
            crate::rerrs::report_info(
                ErrorKind::FreeIdentifier.to_error_code(),
                "input.rkt",
                script,
                "Free identifier".to_string(),
                var.span,
            );
        }
    }

    #[test]
    fn inline_recursive_function_once() {
        let script = r#"

(define (fib n)
  (if (<= n 2)
      1
      (+ (fib (- n 1)) (fib (- n 2)))))

        "#;

        let mut exprs = Parser::parse(script).unwrap();
        let mut analysis = SemanticAnalysis::new(&mut exprs);
        analysis.populate_captures();

        // Inline top level definition -> naively just replace the value with the updated value
        // This should allow constant propagation to take place. TODO: Log optimization misses
        analysis.inline_function_call("fib").unwrap();

        analysis.exprs.pretty_print();
    }

    #[test]
    fn last_usages_map() {
        let script = r#"
(define (map1 func accum lst)
  (if (null? lst)
      (reverse accum)

      (map1 func (cons (func (car lst)) accum) (cdr lst))))
        "#;

        let mut exprs = Parser::parse(script).unwrap();
        let mut analysis = SemanticAnalysis::new(&mut exprs);
        analysis.populate_captures();

        // analysis.

        for var in analysis.last_usages() {
            crate::rerrs::report_info(
                ErrorKind::FreeIdentifier.to_error_code(),
                "input.scm",
                script,
                format!("last usage"),
                var.span,
            );
        }
    }

    #[test]
    fn local_defines() {
        let script = r#"
        (define (applesauce x y z) (list x y z))

        (define (bananas blegh) (applesauce blegh 10 20))

        "#;

        let mut exprs = Parser::parse(script).unwrap();
        let mut analysis = SemanticAnalysis::new(&mut exprs);
        analysis.populate_captures();

        // Inline top level definition -> naively just replace the value with the updated value
        // This should allow constant propagation to take place. TODO: Log optimization misses
        analysis.inline_function_call("applesauce").unwrap();

        analysis.exprs.pretty_print();

        // analysis.

        // for var in analysis.last_usages() {
        //     crate::rerrs::report_info(
        //         ErrorKind::FreeIdentifier.to_error_code(),
        //         "input.rkt",
        //         script,
        //         format!("last usage"),
        //         var.span,
        //     );
        // }
    }

    #[test]
    fn transducer_last_usages() {
        let script = r#"

        (define tmap
            (λ (f)
              (λ (reducer)
                (λ args
                  (let ((l (length args)))
                    (if (= l (length (quote ())))
                      (apply (λ () (reducer)) args)
                      (if (= l (length (quote (result))))
                        (apply (λ (result) (reducer result)) args)
                        (if (= l (length (quote (result input))))
                          (apply
                             (λ (result input)
                               (reducer result (f input)))
                             args)
                          (error! "Arity mismatch")))))))))
        "#;

        let mut exprs = Parser::parse(script).unwrap();
        let mut analysis = SemanticAnalysis::new(&mut exprs);
        analysis.populate_captures();

        for var in analysis.last_usages() {
            crate::rerrs::report_info(
                ErrorKind::FreeIdentifier.to_error_code(),
                "input.rkt",
                script,
                "last usage".to_string(),
                var.span,
            );
        }
    }

    #[test]
    fn escaping_functions() {
        let script = r#"
        (define generate-one-element-at-a-time
            (λ (lst)
              ((λ (control-state)
                   ((λ (control-state0)
                        (begin
                         (set! control-state control-state0)
                          (λ ()
                            (call/cc control-state))))
                      (λ (return)
                        (begin
                         (for-each
                             (λ (element)
                               (set! return
                                 (call/cc
                                    (λ (resume-here)
                                      (begin
                                       (set! control-state resume-here)
                                        (return element))))))
                             lst)
                          (return (quote you-fell-off-the-end))))))
                 123)))

        "#;

        let mut exprs = Parser::parse(script).unwrap();
        let mut analysis = SemanticAnalysis::new(&mut exprs);
        analysis.populate_captures();

        let let_vars = analysis
            .analysis
            .info
            .values()
            .filter(|x| x.kind == IdentifierStatus::HeapAllocated);

        for var in let_vars {
            println!("{var:?}");
            crate::rerrs::report_info(
                ErrorKind::FreeIdentifier.to_error_code(),
                "input.rkt",
                script,
                "let-var".to_string(),
                var.span,
            );
        }
    }

    #[test]
    fn last_usages_test() {
        let script = r#"
        (define Y
            (lambda (f)
                ((lambda (x) (x x))
                (lambda (x) (f (lambda (y) ((x x) y)))))))
        "#;

        let mut exprs = Parser::parse(script).unwrap();
        let mut analysis = SemanticAnalysis::new(&mut exprs);
        analysis.populate_captures();

        for var in analysis.last_usages() {
            crate::rerrs::report_info(
                ErrorKind::FreeIdentifier.to_error_code(),
                "input.rkt",
                script,
                "last usage".to_string(),
                var.span,
            );
        }
    }

    #[test]
    fn mutated_and_captured() {
        let script = r#"
            (define (foo x)
                (lambda (y)
                    (displayln x)
                    (set! x y)))
        "#;

        let mut exprs = Parser::parse(script).unwrap();

        let mut analysis = SemanticAnalysis::new(&mut exprs);
        analysis.populate_captures();
    }

    #[test]
    fn local_vars() {
        let script = r#"
            (define (applesauce)
                (+ 10 20 30
                    (%plain-let ((a 10) (b 20))
                        (+ a b))))
        "#;

        let mut exprs = Parser::parse(script).unwrap();

        let analysis = SemanticAnalysis::new(&mut exprs);

        let let_vars = analysis
            .analysis
            .info
            .values()
            .filter(|x| x.kind == IdentifierStatus::Local);

        for var in let_vars {
            println!("{var:?}");
            crate::rerrs::report_info(
                ErrorKind::FreeIdentifier.to_error_code(),
                "input.rkt",
                script,
                "let-var".to_string(),
                var.span,
            );
        }
    }

    #[test]
    fn tail_call_eligible_test_with_let_local() {
        let script = r#"
(define loop
  (λ ()
    (%plain-let ((captured3 123) (foo3 123))
      (%plain-let ((captured34 (#%box captured3))
          (foo34 (#%box foo3)))
        (%plain-let ((_____captured04 (list))
            (_____foo14 (λ ()
              (begin
               (cons 10 (#%unbox captured34))
                    ((#%unbox foo34))))))
          (begin
           (#%set-box! captured34 _____captured04)
                (#%set-box! foo34 _____foo14)
                ((#%unbox foo34))))))))
        "#;

        let mut exprs = Parser::parse(script).unwrap();
        let mut analysis = SemanticAnalysis::new(&mut exprs);
        analysis.populate_captures();

        let tail_calls = analysis
            .analysis
            .call_info
            .values()
            .filter(|x| matches!(x.kind, CallKind::TailCall))
            .collect::<Vec<_>>();

        assert_eq!(tail_calls.len(), 2);

        for var in tail_calls {
            println!("{var:?}");

            crate::rerrs::report_info(
                ErrorKind::FreeIdentifier.to_error_code(),
                "input.rkt",
                script,
                "tail call".to_string(),
                var.span,
            );
        }
    }

    #[test]
    fn tail_call_eligible_test_with_let() {
        let script = r#"
            (define (loop value accum)
                ;; This should not get registered as a tail call
                (loop value (cons value accum))
                (let ((applesauce 10))
                    (if #true
                        (if #true
                            (loop value (cons value accum))
                            (loop value (cons value accum)))
                        (loop value accum))))
        "#;

        let mut exprs = Parser::parse(script).unwrap();
        let mut analysis = SemanticAnalysis::new(&mut exprs);
        analysis.populate_captures();
        // Code is generated with the let as a let, not as a call to a lambda
        analysis.replace_anonymous_function_calls_with_plain_lets();
        let mut analysis = SemanticAnalysis::new(&mut exprs);
        analysis.populate_captures();

        let tail_calls = analysis
            .analysis
            .call_info
            .values()
            .filter(|x| matches!(x.kind, CallKind::SelfTailCall(_)))
            .collect::<Vec<_>>();

        assert_eq!(tail_calls.len(), 3);

        for var in tail_calls {
            println!("{var:?}");

            crate::rerrs::report_info(
                ErrorKind::FreeIdentifier.to_error_code(),
                "input.rkt",
                script,
                "tail call".to_string(),
                var.span,
            );
        }
    }

    #[test]
    fn tail_call_eligible_test_apply() {
        let script = r#"
        (define list-transduce
            (λ args
              (displayln args)
              (let ((l (length args)))
                (if (= l (length (quote (xform f coll))))
                  (apply
                     (λ (xform f coll)
                       (displayln f)
                       (displayln (multi-arity? f))
                       (displayln list-transduce)
                       (list-transduce xform f (f) coll))
                     args)
                  (if (= l (length (quote (xform f init coll))))
                    (apply
                       (λ (xform f init coll)
                         (let ((xf (xform f)))
                           (let ((result (list-reduce xf init coll)))
                             (xf result))))
                       args)
                    (error! "Arity mismatch"))))))
        "#;

        let mut exprs = Parser::parse(script).unwrap();
        let mut analysis = SemanticAnalysis::new(&mut exprs);
        analysis.populate_captures();

        let tail_calls = analysis
            .analysis
            .call_info
            .values()
            .filter(|x| matches!(x.kind, CallKind::SelfTailCall(_)));

        for var in tail_calls {
            crate::rerrs::report_info(
                ErrorKind::FreeIdentifier.to_error_code(),
                "input.rkt",
                script,
                "tail call".to_string(),
                var.span,
            );
        }
    }

    #[test]
    fn tail_call_eligible_test() {
        let script = r#"
            (begin
                (define loop1
                    (λ (x)
                    (if (= x 100) x (loop1 (+ x 1))))))

            (define (loop value accum)
                ;; This should not get registered as a tail call
                (loop value (cons value accum))
                (if #true
                    (if #true
                        (loop value (cons value accum))
                        (loop value (cons value accum)))
                    (loop value accum)))
        "#;

        let mut exprs = Parser::parse(script).unwrap();
        let mut analysis = SemanticAnalysis::new(&mut exprs);
        analysis.populate_captures();

        let tail_calls = analysis
            .analysis
            .call_info
            .values()
            .filter(|x| matches!(x.kind, CallKind::SelfTailCall(_)));

        for var in tail_calls {
            crate::rerrs::report_info(
                ErrorKind::FreeIdentifier.to_error_code(),
                "input.rkt",
                script,
                "tail call".to_string(),
                var.span,
            );
        }
    }

    #[test]
    fn find_last_usages() {
        let script = r#"
            (define (loop value accum)
                (+ value accum)
                (loop value (cons value accum)))
        "#;

        let mut exprs = Parser::parse(script).unwrap();
        let analysis = SemanticAnalysis::new(&mut exprs);

        let last_usages = analysis.last_usages().collect::<Vec<_>>();
        // In this case, we should be identifying just the two usages for
        // value and accum in the recursive call
        assert_eq!(last_usages.len(), 2);
    }

    #[test]
    fn analysis_pass_finds_call_sites() {
        let script = r#"
            (define (foo) (+ 1 2 3 4 5))
            (define (test) (let ((a 10) (b 20)) (foo)))
            (foo)
            (foo)
            (begin
                (foo)
                (foo)
                (foo))
        "#;

        let mut exprs = Parser::parse(script).unwrap();
        let analysis = SemanticAnalysis::new(&mut exprs);

        let mut count = 0;

        analysis.find_call_sites_and_call("foo", |_, _| count += 1);

        assert_eq!(count, 6);
    }

    #[test]
    fn resolve_alias() {
        let script = r#"
            (define list (%module-get%))
            (define alias-list list)
            (define alias-list2 alias-list)
            (define alias-list3 alias-list2)
            (define alias-list4 alias-list3)
        "#;

        // let mut analysis = Analysis::default();
        let mut exprs = Parser::parse(script).unwrap();
        {
            let analysis = SemanticAnalysis::new(&mut exprs);

            let list_id = analysis
                .query_top_level_define("list")
                .and_then(|x| x.name_id())
                .unwrap();

            let alias_list_4_id = analysis
                .query_top_level_define("alias-list4")
                .and_then(|x| x.name_id())
                .unwrap();

            let found = analysis.resolve_alias(alias_list_4_id);

            assert_eq!(list_id, found.unwrap());
        }
    }

    #[test]
    fn resolve_reference() {
        let script = r#"
            (define (double number)
                (+ number number))
        "#;

        let mut exprs = Parser::parse(script).unwrap();
        let analysis = SemanticAnalysis::new(&mut exprs);

        let identifiers = analysis
            .analysis
            .identifier_info()
            .iter()
            .filter(|(_, semantic_info)| semantic_info.kind == IdentifierStatus::Local)
            .map(|(id, _)| analysis.resolve_reference(*id))
            .collect::<Vec<_>>();

        assert_eq!(identifiers.len(), 3);

        for window in identifiers.windows(2) {
            let [left, right] = window else {
                unreachable!()
            };

            assert_eq!(left, right);
        }
    }

    #[test]
    fn test_capture() {
        let script = r#"

            (define (adder x y z)
                (set! x 100)
                (lambda ()
                    (+ x y z)
                    (lambda ()
                        (+ x y z)
                        (lambda ()
                            (+ x y z)
                            (lambda () (+ x y z))))))

        "#;

        // let mut analysis = Analysis::default();
        let mut exprs = Parser::parse(script).unwrap();
        {
            let mut analysis = SemanticAnalysis::new(&mut exprs);
            analysis.populate_captures();

            // This _should_ print I think 4 lambdas that will have captured x -> each one should actually cascade the capture downward, copying in each value directly
            // Since x is an immutable capture, we're okay with this
            for function in analysis
                .analysis
                .function_info
                .values()
                .filter(|x| !x.captured_vars().is_empty())
            {
                println!("{:?}", function.captured_vars());
            }

            println!("{:?}", analysis.analysis.info.get(&SyntaxObjectId(2)));

            // println!("{:#?}", escaping_functions);
        }
    }

    #[test]
    fn test_complicated_escape_analysis() {
        let script = r#"

            (define (func-lift x) x)

            (define (adder x)

                ;; x == 2

                (define func (lambda () x))
                ;; This is pretty eligible for some sort of
                ;; lifting? closure conversion?
                (define func
                    (let ((a 10) (b 20) (c 30))
                        (lambda () (+ a b c))))

                (func) -> (func-lift x) ;; replace known callsites with the lifted version
                (func) -> (func-lift x)

                (set! x 20)

                (func) -> (func-lift x)
                (func) -> (func-lift x)

                func ;; replace last callsite with something like
                     ;; (lambda () x) -> doesn't interfere with previous calls, and now captures the var
                )
        "#;

        // let mut analysis = Analysis::default();
        let mut exprs = Parser::parse(script).unwrap();
        {
            let analysis = SemanticAnalysis::new(&mut exprs);

            let escaping_functions = analysis
                .analysis
                .function_info
                .values()
                .filter(|x| x.escapes)
                .collect::<Vec<_>>();

            println!("{escaping_functions:#?}");
        }
    }

    #[test]
    fn test_lifting_local_functions_to_global_scope() {
        let script = r#"
            (define (test)
                (mapping (lambda (x) 10) (list 1 2 3 4 5)))
        "#;

        let mut exprs = Parser::parse(script).unwrap();

        {
            let mut analysis = SemanticAnalysis::new(&mut exprs);

            analysis.lift_all_local_functions();
        }

        for expr in exprs {
            println!("{}", expr.to_pretty(60))
        }
    }

    #[test]
    fn test_rudimentary_escape_analysis() {
        let script = r#"
            (define (adder x)

                (map (lambda (y) (+ x y)) (list 1 2 3 4 5))

                (black-box (lambda (y) (+ x y))))
        "#;

        // let mut analysis = Analysis::default();
        let mut exprs = Parser::parse(script).unwrap();
        {
            let analysis = SemanticAnalysis::new(&mut exprs);

            let escaping_functions = analysis
                .analysis
                .function_info
                .values()
                .filter(|x| x.escapes)
                .collect::<Vec<_>>();

            println!("{escaping_functions:#?}");
        }
    }

    #[test]
    fn test_black_box_mangling() {
        let script = r#"
            (define (fib n)
                (if (<= n 2)
                    1
                    (+ (fib (- n 1)) (fib (- n 2)))))

            (define (obviously-not-function-that-works)
                (if (list 100 20 30 40 50 60)
                    (random-call-not-const)
                    (other-random-call-not-const)))

            (fib 100)
            (obviously-not-function-that-works)

        "#;

        // let mut analysis = Analysis::default();
        let mut exprs = Parser::parse(script).unwrap();
        {
            let mut analysis = SemanticAnalysis::new(&mut exprs);

            let mut constants = ImmutableHashMap::default();
            constants.insert("+".into(), SteelVal::Void);
            constants.insert("<=".into(), SteelVal::Void);
            constants.insert("-".into(), SteelVal::Void);

            let result = analysis.run_black_box(constants, true);

            println!("{:#?}", result);

            // Only select expressions which are identified as constant

            analysis
                .exprs
                .iter()
                .filter(|expr| {
                    if let ExprKind::Define(define) = expr {
                        if let ExprKind::LambdaFunction(_) = &define.body {
                            let name = define.name.atom_identifier().unwrap().clone();

                            return result.contains_key(&name);

                            // collector.functions.entry(name).or_default();
                        }
                    }

                    false
                })
                .collect::<Vec<_>>()
                .pretty_print();

            // let constant_exprs = analysis.exprs.iter().filter(|x| )

            // analysis.exprs.pretty_print();
        }
    }

    #[test]
    fn check_analysis_pass() {
        // let mut builder = Builder::new();

        let script = r#"

        (define + (%module-get%))
        (define list (%module-get%))

        (define alias-list list)
        (define alias-list2 alias-list)
        (define alias-list3 alias-list2)
        (define alias-list4 alias-list3)

        (let ()
            (let ()
                (let ()
                    (let () (+ 1 2 3 4 5)))))

        (+ applesauce 20)

        (define applesauce 100)

        ;(let ((a 10) (b 20))
        ;    (+ a b c))

        ;(define (foo x y z)
        ;    (define (inner-func-that-captures a b c)
        ;        (inner-func-that-captures x y z))
        ;    (inner-func-that-captures 1 2 3))

        (define (test)
            (define (foo)
                    (bar))
            (define (bar)
                    (foo))
            (foo))

        (define (loop value accum)
            (loop (cons value accum)))

        ;(define (foo x y z)
        ;    (let ((x x) (y y))
        ;        (lambda (extra-arg x)
        ;            (set! x 100)
        ;            (set! foo "hello world")
        ;            (+ z z z))))

        ;(define (test x y z)
        ;    (let ((foo foo))
        ;        (foo x y z)
        ;        (foo 1 2 3)
        ;        (foo 10 20 30)))

        ;(foo "applesauce" "bananas" "sauce")
        "#;

        // let mut analysis = Analysis::default();
        let mut exprs = Parser::parse(script).unwrap();
        {
            let mut analysis = SemanticAnalysis::new(&mut exprs);
            analysis.replace_pure_empty_lets_with_body();

            // Log the free identifiers
            let free_vars = analysis.find_free_identifiers();

            for var in free_vars {
                crate::rerrs::report_info(
                    ErrorKind::FreeIdentifier.to_error_code(),
                    "input.rkt",
                    script,
                    "Free identifier".to_string(),
                    var.span,
                );
            }

            let _unused_args = analysis.find_unused_arguments();

            // println!("Unused args: {unused_args:?}");

            // for var in analysis.unused_variables() {
            //     crate::rerrs::report_warning(
            //         ErrorKind::FreeIdentifier.to_error_code(),
            //         "input.rkt",
            //         script,
            //         "Unused variable".to_string(),
            //         var.span,
            //     );
            // }

            // for var in analysis.global_defs() {
            //     crate::rerrs::report_info(
            //         ErrorKind::FreeIdentifier.to_error_code(),
            //         "input.rkt",
            //         script,
            //         "global var".to_string(),
            //         var.span,
            //     );
            // }

            // for var in analysis.last_usages() {
            //     crate::rerrs::report_info(
            //         ErrorKind::FreeIdentifier.to_error_code(),
            //         "input.rkt",
            //         script,
            //         "last usage of variable".to_string(),
            //         var.span,
            //     );
            // }

            analysis.lift_pure_local_functions();
            // analysis.lift_local_functions();

            for expr in analysis.exprs.iter() {
                println!("{expr}");
            }

            let list_id = analysis
                .query_top_level_define("list")
                .unwrap()
                .name
                .atom_syntax_object()
                .unwrap()
                .syntax_object_id;

            let alias_list_4_id = analysis
                .query_top_level_define("alias-list4")
                .unwrap()
                .name
                .atom_syntax_object()
                .unwrap()
                .syntax_object_id;

            let found = analysis.resolve_alias(alias_list_4_id);

            println!(
                "List id: {list_id}, list 4 id: {alias_list_4_id}, resolved alias id: {found:?}"
            );
        }
    }
}
