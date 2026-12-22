//! What a compile keeps outside the compiler: one struct per thread, instead of
//! a thread-local for each value. Each field is reached through a handle of
//! the name its thread-local had (`CURRENT_MODULE.with(|x| ..)`).
//!
//! Fields come in two groups:
//! - parameters, set for a dynamic extent and put back after it (Racket's
//!   `parameterize`). A compile leaves them as it found them.
//! - tables, filled while the outermost compile runs and emptied when it ends
//!
//! When the outermost compile ends (`CompileScope`), the tables are emptied and,
//! with debug assertions, the parameters are checked against what they were
//! when it started.

use core::cell::{Cell, RefCell};
use core::fmt::Debug;
use std::path::PathBuf;

use rustc_hash::{FxHashMap, FxHashSet};
use steel_parser::scopes::{Scope, ScopeSetId};

use crate::compiler::modules::RequireContext;
use crate::compiler::passes::pass_queries::{ContractChecks, Facts};
use crate::parser::expand_visitor::ScopeChain;
use crate::parser::interner::InternedString;
use crate::parser::kernel::MacroInput;
use crate::parser::spec_requests::SpecRequest;
use crate::rvals::SteelVal;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Group {
    Parameter,
    Table,
}

/// A field of this thread's session
pub(crate) struct Field<T: 'static>(fn(&CompileSession) -> &T);

impl<T> Field<T> {
    pub(crate) fn with<R>(&self, f: impl FnOnce(&T) -> R) -> R {
        SESSION.with(|session| f((self.0)(session)))
    }
}

impl<T: Copy> Field<Cell<T>> {
    pub(crate) fn get(&self) -> T {
        self.with(|x| x.get())
    }

    pub(crate) fn set(&self, value: T) {
        self.with(|x| x.set(value))
    }

    pub(crate) fn replace(&self, value: T) -> T {
        self.with(|x| x.replace(value))
    }
}

// How a field shows in `describe`: what two processes can compare
trait Describe {
    fn describe(&self) -> String;
}

impl<T: Copy + Debug> Describe for Cell<T> {
    fn describe(&self) -> String {
        format!("{:?}", self.get())
    }
}

impl<T> Describe for RefCell<Vec<T>> {
    fn describe(&self) -> String {
        self.borrow().len().to_string()
    }
}

impl<K, V, S> Describe for RefCell<std::collections::HashMap<K, V, S>> {
    fn describe(&self) -> String {
        self.borrow().len().to_string()
    }
}

impl<T, S> Describe for RefCell<std::collections::HashSet<T, S>> {
    fn describe(&self) -> String {
        self.borrow().len().to_string()
    }
}

impl<T> Describe for RefCell<Option<T>> {
    fn describe(&self) -> String {
        self.borrow().is_some().to_string()
    }
}

impl Describe for RefCell<(String, usize)> {
    fn describe(&self) -> String {
        format!("{:?}", self.borrow())
    }
}

// Emptying a table
trait Empty {
    fn empty(&self);
}

impl<T> Empty for Cell<Option<T>> {
    fn empty(&self) {
        self.set(None);
    }
}

impl<K, V, S> Empty for RefCell<std::collections::HashMap<K, V, S>> {
    fn empty(&self) {
        self.borrow_mut().clear();
    }
}

macro_rules! compile_session {
    ($(
        $group:ident {$(
            $(#[doc = $doc:literal])*
            $handle:ident $field:ident: $ty:ty = $init:expr $(=> $describe:expr)?;
        )*}
    )*) => {
        pub(crate) struct CompileSession {
            $($(
                $(#[doc = $doc])*
                $field: $ty,
            )*)*
        }

        impl CompileSession {
            fn new() -> Self {
                // The session holds Steel values, so it has to be destroyed
                // before what dropping them uses
                crate::rvals::cycles::drop_impls::prepare_for_drops();
                CompileSession { $($($field: $init,)*)* }
            }

            /// Each field's name, group and what it holds, for comparing
            /// sessions in tests
            pub(crate) fn describe(&self) -> Vec<(&'static str, Group, String)> {
                vec![$($(
                    (
                        stringify!($handle),
                        Group::$group,
                        compile_session!(@describe self.$field $(, $describe)?),
                    ),
                )*)*]
            }

            fn empty_tables(&self) {
                $($(compile_session!(@empty $group self.$field);)*)*
            }
        }

        $($(
            $(#[doc = $doc])*
            pub(crate) const $handle: Field<$ty> = Field(|session| &session.$field);
        )*)*
    };

    (@describe $value:expr) => {
        Describe::describe(&$value)
    };
    (@describe $value:expr, $describe:expr) => {
        ($describe)(&$value)
    };

    (@empty Table $value:expr) => {
        Empty::empty(&$value)
    };
    (@empty $group:ident $value:expr) => {};
}

compile_session! {
    Parameter {
        /// How many compiles are running on this thread. They nest when
        /// transformer code evaluates code.
        COMPILES compiles: Cell<usize> = Cell::new(0);

        // Expanding
        /// Procedural macros the code being expanded can use. Their uses get
        /// their arguments as written
        PROCEDURAL_HEADS procedural_heads: RefCell<FxHashSet<InternedString>> =
            RefCell::new(FxHashSet::default())
            => |x: &RefCell<FxHashSet<InternedString>>| {
                let mut names: Vec<String> = x.borrow().iter().map(|x| x.resolve().to_string()).collect();
                names.sort();
                format!("{names:?}")
            };
        /// Variable binders visible at each procedural macro call in progress,
        /// innermost last
        BINDER_TABLES binder_tables: RefCell<Vec<FxHashMap<InternedString, Vec<ScopeSetId>>>> =
            RefCell::new(Vec::new());
        /// The module being compiled
        CURRENT_MODULE current_module: Cell<Option<InternedString>> = Cell::new(None);
        /// What interrupts the compile, for loops in the expander with no safepoint
        COMPILE_INTERRUPTS compile_interrupts: RefCell<Option<crate::steel_vm::ThreadStateController>> =
            RefCell::new(None)
            => |x: &RefCell<Option<crate::steel_vm::ThreadStateController>>| x.borrow().is_some().to_string();
        /// The structs of the top levels being expanded, innermost last. Kept per compiler
        /// since every engine's top level is named "top-level".
        TOP_LEVEL_STRUCTS top_level_structs: RefCell<Vec<crate::compiler::compiler::TopLevelStructs>> =
            RefCell::new(Vec::new());
        /// The module of the macro whose patterns are being matched
        LITERAL_MODULE literal_module: Cell<Option<InternedString>> = Cell::new(None);
        /// The scope chain where the syntax-rules macro being expanded is used
        USE_CHAIN use_chain: Cell<*const ScopeChain> = Cell::new(core::ptr::null())
            => |x: &Cell<*const ScopeChain>| x.get().is_null().to_string();
        /// The scopes of a local macro's definition, which its literals have
        LITERAL_SCOPES literal_scopes: RefCell<Option<ScopeSetId>> = RefCell::new(None);
        /// Set while a boot image is made: kernels made then record what their
        /// engine evaluates
        RECORD_KERNEL_ENGINE record_kernel_engine: Cell<bool> = Cell::new(false);
        /// The uses of procedural macros being expanded, innermost last
        MACRO_INPUTS macro_inputs: RefCell<Vec<MacroInput>> = RefCell::new(Vec::new());
        /// Set while an expander that can answer a transformer's requests
        /// expands a procedural macro use (see `spec_requests`)
        ACCEPTING accepting: Cell<bool> = Cell::new(false);
        /// Set while a transformer runs that can wait for an answer
        SUSPENDABLE suspendable: Cell<bool> = Cell::new(false);
        /// What the transformer running escapes to when it asks
        TRANSFORMER_HOST transformer_host: RefCell<Option<SteelVal>> = RefCell::new(None);
        /// What a transformer that's waiting asked, until the kernel takes it
        SUSPENDED suspended: RefCell<Option<SpecRequest>> = RefCell::new(None);

        // Engines and images
        /// Set while `Engine::new` makes the pass engine's image before any
        /// program
        PREPARING_PASS_IMAGE preparing_pass_image: Cell<bool> = Cell::new(false);
        /// Set while this thread builds a boot image
        BUILDING_BOOT_IMAGE building_boot_image: Cell<bool> = Cell::new(false);
        /// How many pauses of the module cache are in effect
        PAUSED paused: Cell<usize> = Cell::new(0);
        /// Set while a compile that makes code runs (`module_cache::generating_code`)
        GENERATING generating: Cell<bool> = Cell::new(false);

        // Modules and code
        /// What each require being resolved was written in, innermost last
        REQUIRE_CONTEXTS require_contexts: RefCell<Vec<RequireContext>> = RefCell::new(Vec::new());
        /// While a module's code is put together on its own: the next of its
        /// function ids
        LOCAL_FUNCTION_IDS local_function_ids: Cell<Option<usize>> = Cell::new(None);
        /// While a module is lowered on its own: its prefix, which the names of
        /// the globals made for it end with, and how many there are
        GENERATED_NAME_SUFFIX generated_name_suffix: RefCell<(String, usize)> =
            RefCell::new((String::new(), 0));
        /// What the pass running now has worked out about the program
        FACTS facts: RefCell<Option<Facts>> = RefCell::new(None);
        /// What the compile running now tells passes about contract checks,
        /// and what they report back
        CONTRACT_CHECKS contract_checks: RefCell<Option<ContractChecks>> = RefCell::new(None);
        /// Set while the pass engine is made or used: code it compiles doesn't
        /// run passes written in Steel
        IN_PASS_ENGINE in_pass_engine: Cell<bool> = Cell::new(false);
        /// Set while an engine loads its prelude, which is compiled with the
        /// Rust passes
        RUST_PASSES_ONLY rust_passes_only: Cell<bool> = Cell::new(false);
        /// Set while an engine being debugged compiles: the passes that hide
        /// variables, values or frames from a debugger don't run
        DEBUG_COMPILE debug_compile: Cell<bool> = Cell::new(false);
    }

    Table {
        /// Each binding form's scope, keyed by its keyword's syntax object
        FORM_SCOPES form_scopes: RefCell<FxHashMap<(usize, u8), Scope>> =
            RefCell::new(FxHashMap::default());
        /// Use-site scope of the last expansion, for the body that form is in.
        /// One no body took would go to the next compile's first body.
        LAST_USE_SITE last_use_site: Cell<Option<Scope>> = Cell::new(None)
            => |x: &Cell<Option<Scope>>| x.get().is_some().to_string();
        /// For each body, the use-site scopes of the macro uses among its
        /// forms. The body's definitions drop these from their names. Keyed by
        /// the body's scope, since a body keeps the same scope in every pass
        /// that expands it.
        BODY_USE_SITES body_use_sites: RefCell<FxHashMap<Scope, Vec<Scope>>> =
            RefCell::new(FxHashMap::default());
        /// A path id for each prefix of a scope chain
        PATHS paths: RefCell<FxHashMap<(u32, Scope), u32>> = RefCell::new(FxHashMap::default());
        /// The scopes of a slice of a scope chain, by the paths at its ends
        SUFFIXES suffixes: RefCell<FxHashMap<(u32, u32), ScopeSetId>> =
            RefCell::new(FxHashMap::default());
        /// How many template prefixes each module being compiled has made
        MODULE_TEMPLATE_PREFIXES module_template_prefixes: RefCell<FxHashMap<PathBuf, usize>> =
            RefCell::new(FxHashMap::default());
        /// In a debug compile: what a debugger needs about each function made,
        /// by function id, until the compiler takes it
        DEBUG_TABLES debug_tables: RefCell<FxHashMap<u32, crate::steel_vm::debugger::FunctionDebug>> =
            RefCell::new(FxHashMap::default());
        /// In a debug compile: each variable bound so far, for the functions
        /// that capture it
        BINDERS binders: RefCell<FxHashMap<InternedString, crate::steel_vm::debugger::Binder>> =
            RefCell::new(FxHashMap::default());
    }
}

steel_parser::process_state! {
    #[state(PerCompile)]
    thread_local! {
        static SESSION: CompileSession = CompileSession::new();
    }
}

// What the runtime acts on in this file (see `process_state`)
pub(crate) static PROCESS_STATE: &[&steel_parser::process_state::Entry] = &[&SESSION::STATE];

/// Whether the compile running is for a debugger (`DEBUG_COMPILE`)
pub(crate) fn debug_compile() -> bool {
    DEBUG_COMPILE.get()
}

/// This thread's session, described (see `CompileSession::describe`)
pub(crate) fn describe() -> Vec<(&'static str, Group, String)> {
    SESSION.with(|session| session.describe())
}

/// The parameters as the outermost compile found them
pub(crate) struct Entered(Vec<(&'static str, Group, String)>);

/// Called as the outermost compile starts
pub(crate) fn entered() -> Entered {
    if cfg!(debug_assertions) {
        Entered(parameters(describe()))
    } else {
        Entered(Vec::new())
    }
}

/// Called as the outermost compile ends: empties the tables, and with debug
/// assertions checks that the parameters are back to what they were
pub(crate) fn left(entered: Entered) {
    SESSION.with(|session| session.empty_tables());
    if cfg!(debug_assertions) && !std::thread::panicking() {
        let now = parameters(describe());
        let changed: Vec<_> = entered
            .0
            .iter()
            .zip(&now)
            .filter(|(before, after)| before != after)
            .map(|((name, _, before), (_, _, after))| format!("{name}: {before} -> {after}"))
            .collect();
        assert!(
            changed.is_empty(),
            "a compile left parameters changed: {changed:?}"
        );
    }
}

fn parameters(described: Vec<(&'static str, Group, String)>) -> Vec<(&'static str, Group, String)> {
    described
        .into_iter()
        .filter(|(_, group, _)| *group == Group::Parameter)
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn leaving_empties_the_tables() {
        let entered = entered();
        PATHS.with(|x| x.borrow_mut().insert((0, Scope::fresh()), 1));
        LAST_USE_SITE.set(Some(Scope::fresh()));
        left(entered);
        assert!(PATHS.with(|x| x.borrow().is_empty()));
        assert!(LAST_USE_SITE.get().is_none());
    }

    #[test]
    #[should_panic(expected = "IN_PASS_ENGINE: false -> true")]
    fn a_parameter_left_set_is_found() {
        let entered = entered();
        IN_PASS_ENGINE.set(true);
        left(entered);
    }

    struct Counted;

    impl crate::rvals::Custom for Counted {}

    steel_parser::process_state! {
        #[state(Host)]
        static DROPPED: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
    }

    impl Drop for Counted {
        fn drop(&mut self) {
            DROPPED.fetch_add(1, std::sync::atomic::Ordering::SeqCst);
        }
    }

    #[test]
    fn what_the_session_holds_is_dropped_when_its_thread_exits() {
        use crate::rvals::IntoSteelVal;
        let first = std::thread::spawn(|| {
            // The session before anything a value's drop uses, as on a thread
            // whose first work is a compile
            let _ = ACCEPTING.get();
            // Code run after the session was made: an empty list, and a value
            // with a biased count (the thread's id)
            let _ = crate::values::lists::List::<SteelVal>::new();
            let counted = Counted.into_steelval().unwrap();
            let inner = SteelVal::ListV(vec![counted, SteelVal::StringV("x".into())].into());
            let value = SteelVal::ListV(vec![inner, SteelVal::IntV(1)].into());
            SUSPENDED.with(|x| *x.borrow_mut() = Some(SpecRequest::Eval(value)));
            steel_rc::ThreadId::current_thread().raw()
        })
        .join()
        .unwrap();
        assert_eq!(DROPPED.load(std::sync::atomic::Ordering::SeqCst), 1);
        // The thread gave its id back, so the next thread gets it
        let next = std::thread::spawn(|| steel_rc::ThreadId::current_thread().raw())
            .join()
            .unwrap();
        assert_eq!(first, next);
    }

    #[test]
    fn every_field_is_described_once() {
        let described = describe();
        let mut names: Vec<_> = described.iter().map(|(name, _, _)| *name).collect();
        names.sort();
        names.dedup();
        assert_eq!(names.len(), described.len());
        assert!(described.iter().any(|(_, group, _)| *group == Group::Table));
    }
}
