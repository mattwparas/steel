//! This crate's saved process state (`Kind::Saved`): what a boot image records
//! and a process reading it restores. `save` and `restore` name every field,
//! so a new one can't be left out without saying why.

use alloc::{string::String, vec::Vec};
use core::sync::atomic::{AtomicU32, AtomicUsize, Ordering};

use serde::{Deserialize, Serialize};

use crate::interner::Lazy;
use crate::process_state::Shared;
use crate::scopes::{FxHashMap, Mutex, Scope};

pub struct ParserTables {
    /// The number the next scope gets
    pub scope_counter: AtomicU32,
    /// The number the next source gets
    pub source_ids: AtomicU32,
    /// The number the next syntax object gets
    pub syntax_object_ids: AtomicUsize,
    /// Maps module names to scopes and back
    #[allow(clippy::type_complexity)]
    pub modules: Lazy<Mutex<(FxHashMap<String, Scope>, FxHashMap<Scope, String>)>>,
}

crate::process_state! {
    #[state(Saved)]
    static TABLES: ParserTables = ParserTables {
        scope_counter: AtomicU32::new(1),
        source_ids: AtomicU32::new(0),
        syntax_object_ids: AtomicUsize::new(0),
        modules: Lazy::new(Default::default),
    };
}

pub static PROCESS_STATE: &[&crate::process_state::Entry] = &[&TABLES::STATE];

pub(crate) const SCOPE_COUNTER: Shared<AtomicU32> = Shared(|| &TABLES.scope_counter);
pub(crate) const SOURCE_ID_COUNTER: Shared<AtomicU32> = Shared(|| &TABLES.source_ids);
pub const SYNTAX_OBJECT_ID: Shared<AtomicUsize> = Shared(|| &TABLES.syntax_object_ids);
#[allow(clippy::type_complexity)]
pub(crate) const MODULES: Shared<
    Lazy<Mutex<(FxHashMap<String, Scope>, FxHashMap<Scope, String>)>>,
> = Shared(|| &TABLES.modules);

/// What a boot image records of this crate's process state
#[derive(Clone, Serialize, Deserialize)]
pub struct ParserImage {
    pub scope_counter: u32,
    pub source_ids: u32,
    pub syntax_object_ids: usize,
    pub module_scopes: Vec<(String, Scope)>,
}

pub fn save() -> ParserImage {
    let ParserTables {
        scope_counter,
        source_ids,
        syntax_object_ids,
        modules: _,
    } = &TABLES;
    ParserImage {
        scope_counter: scope_counter.load(Ordering::Relaxed),
        source_ids: source_ids.load(Ordering::Relaxed),
        syntax_object_ids: syntax_object_ids.load(Ordering::Relaxed),
        // `modules`
        module_scopes: crate::scopes::module_scopes(),
    }
}

/// Before anything else is read from the image. False if a module has another
/// scope here than in the image.
pub fn restore(image: &ParserImage) -> bool {
    let ParserTables {
        scope_counter,
        source_ids,
        syntax_object_ids,
        modules: _,
    } = &TABLES;
    // `modules`
    if !crate::scopes::restore_module_scopes(&image.module_scopes) {
        return false;
    }
    // Later ones number past the image's
    scope_counter.fetch_max(image.scope_counter, Ordering::Relaxed);
    source_ids.fetch_max(image.source_ids, Ordering::Relaxed);
    syntax_object_ids.fetch_max(image.syntax_object_ids, Ordering::Relaxed);
    true
}
