//! Saved process state (`Kind::Saved`): what compiling changes outside any
//! engine, which a boot image records and a process reading it restores. Each
//! field is reached through a handle of the name its static had.
//!
//! `SavedProcess` (in `boot_image`) names every field when it saves and
//! restores them, so a new one can't be left out without saying why. This
//! crate's thread-local saved state is in `ThreadExpanderState`; steel-parser's
//! is in `steel_parser::process_tables`.

use core::sync::atomic::{AtomicBool, AtomicUsize};
use std::path::PathBuf;
use std::sync::{Arc, Mutex, RwLock};

use once_cell::sync::{Lazy, OnceCell};
use rustc_hash::{FxHashMap, FxHashSet};
use steel_parser::parser::SourceId;
use steel_parser::process_state::Shared;

use crate::parser::expander::SteelMacro;
use crate::parser::interner::InternedString;

/// A struct's fields and whether it's mutable, by its module and name
pub(crate) type StructInfo =
    FxHashMap<(InternedString, InternedString), (Vec<InternedString>, bool)>;

pub(crate) type PreludeMacros = OnceCell<Arc<FxHashMap<InternedString, SteelMacro>>>;

pub(crate) struct ProcessTables {
    // Counters names and ids come from. A process reading an image continues
    // past them.
    /// Functions' ids
    pub(crate) function_ids: AtomicUsize,
    /// The prefixes of the names a main program's templates' requires import
    pub(crate) template_prefixes: AtomicUsize,
    /// Phase 1 instances of modules
    pub(crate) phase1_instances: AtomicUsize,
    /// Names `analysis` binds `set!` values to
    pub(crate) set_box_values: AtomicUsize,
    /// Names `HoistCarBeforeCdr` binds
    pub(crate) car_hoists: AtomicUsize,
    /// `analysis`'s fresh binder names
    pub(crate) freshened: AtomicUsize,
    /// The kernel's names for macros defined inside functions
    pub(crate) local_macro_names: AtomicUsize,

    /// Each module's prefix number by path, and the paths in order of their
    /// numbers. Numbered in the order modules are first compiled, so the same
    /// in every process that compiles the same program. (Not the interner's
    /// numbers, which depend on what a process interned first: a boot image's
    /// modules keep the numbers they had, `restore_module_prefixes`.)
    pub(crate) module_prefixes: Lazy<Mutex<(FxHashMap<String, u32>, Vec<String>)>>,
    /// The fields of each struct and whether it's mutable, by the module that
    /// defines it and its name. The struct macro records them as it's
    /// expanded, like Racket's static struct info.
    pub(crate) struct_info: Lazy<RwLock<StructInfo>>,
    /// Every name a procedural macro was registered under, in any environment.
    /// A pass without the kernel leaves forms headed by these to the kernel's
    /// pass.
    pub(crate) registered_procedural: Lazy<RwLock<FxHashSet<InternedString>>>,
    /// Whether any definition has replaced a prelude macro
    pub(crate) prelude_aliases: AtomicBool,
    /// Every source's path
    pub(crate) source_paths: Lazy<parking_lot::Mutex<FxHashMap<SourceId, PathBuf>>>,
    /// The prelude's macros, made once per process (sync builds)
    pub(crate) prelude_macros: PreludeMacros,
    /// The same for the sandboxed prelude
    pub(crate) prelude_macros_sandbox: PreludeMacros,
}

steel_parser::process_state! {
    #[state(Saved)]
    pub(crate) static TABLES: ProcessTables = ProcessTables {
        function_ids: AtomicUsize::new(0),
        template_prefixes: AtomicUsize::new(0),
        phase1_instances: AtomicUsize::new(0),
        set_box_values: AtomicUsize::new(0),
        car_hoists: AtomicUsize::new(0),
        freshened: AtomicUsize::new(0),
        local_macro_names: AtomicUsize::new(0),
        module_prefixes: Lazy::new(Default::default),
        struct_info: Lazy::new(Default::default),
        registered_procedural: Lazy::new(Default::default),
        prelude_aliases: AtomicBool::new(false),
        source_paths: Lazy::new(Default::default),
        prelude_macros: OnceCell::new(),
        prelude_macros_sandbox: OnceCell::new(),
    };
}

// What the runtime acts on in this file (see `process_state`)
pub(crate) static PROCESS_STATE: &[&steel_parser::process_state::Entry] = &[&TABLES::STATE];

pub(crate) const FUNCTION_ID: Shared<AtomicUsize> = Shared(|| &TABLES.function_ids);
pub(crate) const TEMPLATE_PREFIXES: Shared<AtomicUsize> = Shared(|| &TABLES.template_prefixes);
pub(crate) const PHASE1_INSTANCES: Shared<AtomicUsize> = Shared(|| &TABLES.phase1_instances);
pub(crate) const SET_BOX_VALUE_COUNTER: Shared<AtomicUsize> = Shared(|| &TABLES.set_box_values);
pub(crate) const CAR_HOIST_COUNTER: Shared<AtomicUsize> = Shared(|| &TABLES.car_hoists);
pub(crate) const FRESHEN_COUNTER: Shared<AtomicUsize> = Shared(|| &TABLES.freshened);
pub(crate) const LOCAL_MACRO_NAMES: Shared<AtomicUsize> = Shared(|| &TABLES.local_macro_names);
#[allow(clippy::type_complexity)]
pub(crate) const MODULE_PREFIXES: Shared<Lazy<Mutex<(FxHashMap<String, u32>, Vec<String>)>>> =
    Shared(|| &TABLES.module_prefixes);
pub(crate) const STRUCT_INFO: Shared<Lazy<RwLock<StructInfo>>> = Shared(|| &TABLES.struct_info);
pub(crate) const REGISTERED_PROCEDURAL: Shared<Lazy<RwLock<FxHashSet<InternedString>>>> =
    Shared(|| &TABLES.registered_procedural);
pub(crate) const PRELUDE_ALIASES: Shared<AtomicBool> = Shared(|| &TABLES.prelude_aliases);
pub(crate) const GLOBAL_SOURCE_MAPPING: Shared<
    Lazy<parking_lot::Mutex<FxHashMap<SourceId, PathBuf>>>,
> = Shared(|| &TABLES.source_paths);
pub(crate) const STATIC_DEFAULT_PRELUDE_MACROS: Shared<PreludeMacros> =
    Shared(|| &TABLES.prelude_macros);
pub(crate) const STATIC_DEFAULT_PRELUDE_MACROS_SANDBOX: Shared<PreludeMacros> =
    Shared(|| &TABLES.prelude_macros_sandbox);
