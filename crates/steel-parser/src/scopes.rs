use alloc::{
    boxed::Box,
    string::{String, ToString},
    sync::{Arc, Weak},
    vec::Vec,
};
use core::sync::atomic::Ordering;

use serde::{Deserialize, Serialize};

use crate::interner::Lazy;

// The maps here are private, so the same map type works with and without std
pub(crate) type FxHashMap<K, V> = hashbrown::HashMap<K, V, rustc_hash::FxBuildHasher>;

#[cfg(feature = "std")]
pub(crate) type Mutex<T> = std::sync::Mutex<T>;
#[cfg(not(feature = "std"))]
pub(crate) type Mutex<T> = spin::Mutex<T>;

#[cfg(feature = "std")]
fn lock<T>(mutex: &Mutex<T>) -> std::sync::MutexGuard<'_, T> {
    mutex.lock().unwrap()
}

#[cfg(not(feature = "std"))]
fn lock<T>(mutex: &Mutex<T>) -> spin::MutexGuard<'_, T> {
    mutex.lock()
}

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug, Ord, PartialOrd, Default)]
pub struct Scope(pub u32);

impl Serialize for Scope {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        #[cfg(feature = "std")]
        crate::tables::write_scope(*self);
        self.0.serialize(serializer)
    }
}

impl<'de> Deserialize<'de> for Scope {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        let scope = Scope(u32::deserialize(deserializer)?);
        #[cfg(feature = "std")]
        return Ok(crate::tables::relocate_scope(scope));
        #[cfg(not(feature = "std"))]
        Ok(scope)
    }
}

// What the runtime acts on in this file (see `process_state`)
pub static PROCESS_STATE: &[&crate::process_state::Entry] = &[&MEMO::STATE, &SERIAL::STATE];

use crate::process_tables::{MODULES, SCOPE_COUNTER};

/// The number the next scope gets
pub fn scope_counter() -> u32 {
    SCOPE_COUNTER.load(Ordering::Relaxed)
}

/// Every module's scope
pub fn module_scopes() -> Vec<(String, Scope)> {
    lock(&MODULES)
        .0
        .iter()
        .map(|(name, scope)| (name.clone(), *scope))
        .collect()
}

/// Gives modules the scopes they had where `scopes` was saved. False, with
/// nothing changed, if a module already has a different scope here.
pub fn restore_module_scopes(scopes: &[(String, Scope)]) -> bool {
    let mut modules = lock(&MODULES);
    let conflict = scopes.iter().any(|(name, scope)| {
        modules
            .0
            .get(name)
            .is_some_and(|existing| existing != scope)
            || modules
                .1
                .get(scope)
                .is_some_and(|existing| existing != name)
    });
    if conflict {
        return false;
    }
    crate::shared_table(|| {
        for (name, scope) in scopes {
            modules.0.insert(name.clone(), *scope);
            modules.1.insert(*scope, name.clone());
        }
    });
    true
}

// Scope numbers stay below the flag bits
const SCOPE_LIMIT: u32 = 1 << 30;
// Room left for the current expansion to finish once expanding is told to stop
const SCOPE_HEADROOM: u32 = 1 << 24;

/// Whether expanding should stop because the process has nearly run out of scopes. Leaves
/// room for the current expansion to finish before making one would panic.
pub fn scopes_running_out() -> bool {
    SCOPE_COUNTER.load(Ordering::Relaxed) >= SCOPE_LIMIT - SCOPE_HEADROOM
}

fn next_scope() -> u32 {
    let n = SCOPE_COUNTER.fetch_add(1, Ordering::Relaxed);
    assert!(
        n < SCOPE_LIMIT,
        "out of scopes: more than 2^30 made in this process"
    );
    n
}

impl Scope {
    // Marks a macro expansion's introduction scope, as opposed to a binding form's scope
    const INTRODUCTION: u32 = 1 << 31;
    // Marks a use-site scope. A macro use's input gets it, and a definition's name drops it
    const USE_SITE: u32 = 1 << 30;
    // Marks a module scope with both bits. Identifiers the module's macro templates write get it
    const MODULE: u32 = Self::INTRODUCTION | Self::USE_SITE;

    // A fresh scope for a binding form
    pub fn fresh() -> Self {
        Scope(next_scope())
    }

    pub fn fresh_introduction() -> Self {
        Scope(next_scope() | Self::INTRODUCTION)
    }

    pub fn is_introduction(self) -> bool {
        self.0 & Self::MODULE == Self::INTRODUCTION
    }

    pub fn fresh_use_site() -> Self {
        Scope(next_scope() | Self::USE_SITE)
    }

    pub fn is_use_site(self) -> bool {
        self.0 & Self::MODULE == Self::USE_SITE
    }

    // A module's scope, looked up by name so it's the same each time
    pub fn module(name: &str) -> Self {
        let mut modules = lock(&MODULES);
        if let Some(scope) = modules.0.get(name) {
            return *scope;
        }
        let scope = Scope(next_scope() | Self::MODULE);
        crate::shared_table(|| {
            modules.0.insert(name.to_string(), scope);
            modules.1.insert(scope, name.to_string());
        });
        scope
    }

    // The name of the module this scope belongs to
    pub fn module_name(self) -> Option<String> {
        lock(&MODULES).1.get(&self).cloned()
    }

    // The prelude's scope. Prelude macro templates get it in addition to their module's
    pub fn prelude() -> Self {
        Self::module("#%prelude")
    }

    pub fn is_module(self) -> bool {
        self.0 & Self::MODULE == Self::MODULE
    }

    /// The scope with the same kind (binding, introduction, use site, module) and
    /// this time
    pub fn with_time(self, time: u32) -> Self {
        Scope((self.0 & Self::MODULE) | time)
    }

    /// Reserves `count` scope numbers in a row, giving the first
    pub fn reserve(count: u32) -> u32 {
        let start = SCOPE_COUNTER.fetch_add(count, Ordering::Relaxed);
        assert!(
            start + count < SCOPE_LIMIT,
            "out of scopes: more than 2^30 made in this process"
        );
        start
    }

    // Scopes made later have later times
    pub fn time(self) -> u32 {
        self.0 & !Self::MODULE
    }
}

// A set's sorted scopes and a unique serial number. Names made from the set use the serial,
// since another set can reuse its address once it's freed
struct SetData {
    serial: u64,
    scopes: Box<[Scope]>,
    introduced: bool,
}

// A set of scopes. Sets are hash-consed, so equal sets are the same set, and reference counted,
// so a set no syntax holds anymore is freed. The empty set is `None`.
#[derive(Clone, Default)]
pub struct ScopeSetId(Option<Arc<SetData>>);

impl PartialEq for ScopeSetId {
    fn eq(&self, other: &Self) -> bool {
        match (&self.0, &other.0) {
            (None, None) => true,
            (Some(a), Some(b)) => Arc::ptr_eq(a, b),
            _ => false,
        }
    }
}

impl Eq for ScopeSetId {}

impl core::hash::Hash for ScopeSetId {
    fn hash<H: core::hash::Hasher>(&self, state: &mut H) {
        self.serial().hash(state)
    }
}

impl PartialOrd for ScopeSetId {
    fn partial_cmp(&self, other: &Self) -> Option<core::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for ScopeSetId {
    fn cmp(&self, other: &Self) -> core::cmp::Ordering {
        self.serial().cmp(&other.serial())
    }
}

// A set is written as its scopes in order, and read back by interning them, so
// it is the same set as any other with those scopes
impl Serialize for ScopeSetId {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        #[cfg(feature = "std")]
        if let Some(index) = crate::tables::write_set(self) {
            return index.serialize(serializer);
        }
        self.scopes().serialize(serializer)
    }
}

impl<'de> Deserialize<'de> for ScopeSetId {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        #[cfg(feature = "std")]
        if crate::tables::reading_strings() {
            let index = u32::deserialize(deserializer)?;
            return crate::tables::read_set(index)
                .ok_or_else(|| serde::de::Error::custom("a scope set not in the table"));
        }
        let scopes = Vec::<Scope>::deserialize(deserializer)?;
        Ok(ScopeSetId::of_sorted(&scopes))
    }
}

impl core::fmt::Debug for ScopeSetId {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        write!(f, "ScopeSetId({}: {:?})", self.serial(), self.scopes())
    }
}

crate::process_state! {
    #[state(Cache)]
    #[cfg(target_has_atomic = "64")]
    static SERIAL: core::sync::atomic::AtomicU64 = core::sync::atomic::AtomicU64::new(1);
}

// Targets without 64-bit atomics count with a pointer-sized counter, widened to a serial
crate::process_state! {
    #[state(Cache)]
    #[cfg(not(target_has_atomic = "64"))]
    static SERIAL: core::sync::atomic::AtomicUsize = core::sync::atomic::AtomicUsize::new(1);
}

fn next_serial() -> u64 {
    SERIAL.fetch_add(1, Ordering::Relaxed) as u64
}

// All sets, keyed by a hash of their scopes. The references are weak so they don't keep sets
// alive.
#[derive(Default)]
struct Interner {
    sets: FxHashMap<u64, Vec<Weak<SetData>>>,
    // Sets interned since dead entries were last pruned, and how many entries were left then
    since_prune: usize,
    after_prune: usize,
}

fn hash_scopes(scopes: &[Scope]) -> u64 {
    use core::hash::{Hash, Hasher};
    let mut hasher = rustc_hash::FxHasher::default();
    scopes.hash(&mut hasher);
    hasher.finish()
}

impl Interner {
    // Looks the set up before allocating anything
    fn intern(&mut self, scopes: &[Scope]) -> ScopeSetId {
        if scopes.is_empty() {
            return ScopeSetId::EMPTY;
        }
        let hash = hash_scopes(scopes);
        let bucket = self.sets.entry(hash).or_default();
        let mut found = None;
        bucket.retain(|x| match x.upgrade() {
            Some(set) => {
                if found.is_none() && *set.scopes == *scopes {
                    found = Some(set);
                }
                true
            }
            None => false,
        });
        if let Some(set) = found {
            return ScopeSetId(Some(set));
        }
        let set = Arc::new(SetData {
            serial: next_serial(),
            scopes: scopes.into(),
            introduced: scopes.iter().any(|x| x.is_introduction()),
        });
        bucket.push(Arc::downgrade(&set));

        // Prune dead entries once as many sets have been made as there were entries left after
        // the last prune, so the table stays within twice the live sets
        self.since_prune += 1;
        if self.since_prune > self.after_prune.max(1 << 12) {
            self.since_prune = 0;
            self.sets.retain(|_, bucket| {
                bucket.retain(|x| x.strong_count() > 0);
                !bucket.is_empty()
            });
            self.after_prune = self.sets.len();
            if self.sets.capacity() > 4 * self.sets.len().max(1 << 10) {
                self.sets.shrink_to_fit();
            }
        }

        ScopeSetId(Some(set))
    }
}

crate::process_state! {
    #[state(ByValue)]
    static INTERNER: Lazy<Mutex<Interner>> = Lazy::new(Default::default);
}

fn intern(scopes: &[Scope]) -> ScopeSetId {
    if scopes.is_empty() {
        return ScopeSetId::EMPTY;
    }
    crate::shared_table(|| lock(&INTERNER).intern(scopes))
}

// The result of a memoised operation, only valid while it's alive. Operands are keyed by their
// serials, which are never reused.
#[derive(Clone)]
struct Held(Option<Weak<SetData>>);

impl Held {
    fn of(set: &ScopeSetId) -> Self {
        Held(set.0.as_ref().map(Arc::downgrade))
    }

    fn get(&self) -> Option<ScopeSetId> {
        match &self.0 {
            None => Some(ScopeSetId::EMPTY),
            Some(held) => held.upgrade().map(|x| ScopeSetId(Some(x))),
        }
    }
}

crate::process_state! {
    #[state(Cache)]
    #[cfg(feature = "std")]
    thread_local! {
        // This thread's memoised set operations, keyed by the operands' serials
        static MEMO: core::cell::RefCell<Memo> = core::cell::RefCell::new(Memo::default());
    }
}

// Without std there are no thread locals, so the memoised operations are shared
crate::process_state! {
    #[state(Cache)]
    #[cfg(not(feature = "std"))]
    static MEMO: Lazy<Mutex<Memo>> = Lazy::new(Default::default);
}

// Runs `f` on the memoised operations. `f` must not use them again
#[cfg(feature = "std")]
fn with_memo<R>(f: impl FnOnce(&mut Memo) -> R) -> R {
    crate::shared_table(|| MEMO.with(|x| f(&mut x.borrow_mut())))
}

#[cfg(not(feature = "std"))]
fn with_memo<R>(f: impl FnOnce(&mut Memo) -> R) -> R {
    crate::shared_table(|| f(&mut lock(&MEMO)))
}

#[derive(Default)]
struct Memo {
    added: FxHashMap<(u64, Scope), Held>,
    unions: FxHashMap<(u64, u64), Held>,
    // `introductions` and `without_use_sites`, keyed by which one it is
    filtered: FxHashMap<(u64, bool), Held>,
}

// Maximum number of memoised operations a thread keeps
const MEMO_LIMIT: usize = 1 << 13;

impl Memo {
    fn lookup<K: core::hash::Hash + Eq>(
        map: impl FnOnce(&Memo) -> &FxHashMap<K, Held>,
        key: &K,
    ) -> Option<ScopeSetId> {
        with_memo(|memo| map(memo).get(key)?.get())
    }

    fn insert<K: core::hash::Hash + Eq>(
        map: impl FnOnce(&mut Memo) -> &mut FxHashMap<K, Held>,
        key: K,
        set: &ScopeSetId,
    ) {
        with_memo(|memo| {
            if memo.added.len() + memo.unions.len() + memo.filtered.len() > MEMO_LIMIT {
                memo.added.clear();
                memo.unions.clear();
                memo.filtered.clear();
            }
            map(memo).insert(key, Held::of(set));
        })
    }
}

impl ScopeSetId {
    pub const EMPTY: Self = ScopeSetId(None);

    pub fn of(scopes: &[Scope]) -> Self {
        let mut scopes = scopes.to_vec();
        scopes.sort_unstable();
        scopes.dedup();
        intern(&scopes)
    }

    // Like `of`, for scopes that are already sorted and distinct
    pub fn of_sorted(scopes: &[Scope]) -> Self {
        if !scopes.windows(2).all(|x| x[0] < x[1]) {
            return Self::of(scopes);
        }
        intern(scopes)
    }

    // A number unique to this set, never reused by another set. 0 for the empty set
    pub fn serial(&self) -> u64 {
        self.0.as_ref().map_or(0, |x| x.serial)
    }

    // The scopes, in sorted order
    pub fn scopes(&self) -> &[Scope] {
        self.0.as_ref().map_or(&[], |x| &x.scopes)
    }

    pub fn len(&self) -> usize {
        self.scopes().len()
    }

    pub fn is_empty(&self) -> bool {
        self.0.is_none()
    }

    pub fn contains(&self, scope: Scope) -> bool {
        self.scopes().binary_search(&scope).is_ok()
    }

    pub fn add(&self, scope: Scope) -> Self {
        let key = (self.serial(), scope);
        if let Some(set) = Memo::lookup(|x| &x.added, &key) {
            return set;
        }
        let set = match self.scopes().binary_search(&scope) {
            Ok(_) => self.clone(),
            Err(at) => {
                let mut scopes = Vec::with_capacity(self.len() + 1);
                scopes.extend_from_slice(&self.scopes()[..at]);
                scopes.push(scope);
                scopes.extend_from_slice(&self.scopes()[at..]);
                intern(&scopes)
            }
        };
        Memo::insert(|x| &mut x.added, key, &set);
        set
    }

    pub fn remove(&self, scope: Scope) -> Self {
        match self.scopes().binary_search(&scope) {
            Ok(at) => {
                let mut scopes = self.scopes().to_vec();
                scopes.remove(at);
                intern(&scopes)
            }
            Err(_) => self.clone(),
        }
    }

    // Adds the scope if it isn't there, removes it if it is
    pub fn flip(&self, scope: Scope) -> Self {
        if self.contains(scope) {
            self.remove(scope)
        } else {
            self.add(scope)
        }
    }

    pub fn union(&self, other: &ScopeSetId) -> Self {
        if self == other || other.is_empty() {
            return self.clone();
        }
        if self.is_empty() {
            return other.clone();
        }
        let (a, b) = if self < other {
            (self, other)
        } else {
            (other, self)
        };
        let key = (a.serial(), b.serial());
        if let Some(set) = Memo::lookup(|x| &x.unions, &key) {
            return set;
        }

        // Both are sorted, so merge them
        let (x, y) = (a.scopes(), b.scopes());
        let mut scopes = Vec::with_capacity(x.len() + y.len());
        let (mut i, mut j) = (0, 0);
        while i < x.len() && j < y.len() {
            match x[i].cmp(&y[j]) {
                core::cmp::Ordering::Less => {
                    scopes.push(x[i]);
                    i += 1;
                }
                core::cmp::Ordering::Greater => {
                    scopes.push(y[j]);
                    j += 1;
                }
                core::cmp::Ordering::Equal => {
                    scopes.push(x[i]);
                    i += 1;
                    j += 1;
                }
            }
        }
        scopes.extend_from_slice(&x[i..]);
        scopes.extend_from_slice(&y[j..]);
        let set = intern(&scopes);
        Memo::insert(|x| &mut x.unions, key, &set);
        set
    }

    // When an identifier with these scopes was made: the time of the expansion that wrote it,
    // or 0 for code as written. Introduction scopes sort after binding scopes, and module
    // scopes sort last.
    pub fn birth(&self) -> u32 {
        self.scopes()
            .iter()
            .rev()
            .find(|x| !x.is_module())
            .filter(|x| x.is_introduction())
            .map_or(0, |x| x.time())
    }

    fn filtered(&self, keep: impl Fn(&Scope) -> bool) -> Self {
        if self.scopes().iter().all(&keep) {
            return self.clone();
        }
        let kept: Vec<Scope> = self.scopes().iter().copied().filter(keep).collect();
        intern(&kept)
    }

    fn filtered_memoised(&self, introductions: bool) -> Self {
        let key = (self.serial(), introductions);
        if let Some(set) = Memo::lookup(|x| &x.filtered, &key) {
            return set;
        }
        let set = if introductions {
            self.filtered(|x| x.is_introduction())
        } else {
            self.filtered(|x| !x.is_use_site())
        };
        Memo::insert(|x| &mut x.filtered, key, &set);
        set
    }

    pub fn without(&self, removed: &[Scope]) -> Self {
        if removed.is_empty() {
            return self.clone();
        }
        self.filtered(|x| !removed.contains(x))
    }

    // Only the introduction scopes, which tell apart what different expansions wrote
    pub fn introductions(&self) -> Self {
        self.filtered_memoised(true)
    }

    pub fn without_use_sites(&self) -> Self {
        self.filtered_memoised(false)
    }

    // Whether the most recent expansion wrote this identifier instead of taking it as input,
    // meaning its newest expansion scope is an introduction scope rather than a use-site one
    pub fn from_template(&self) -> bool {
        self.scopes()
            .iter()
            .filter(|x| x.is_introduction() || x.is_use_site())
            .max_by_key(|x| x.time())
            .is_some_and(|x| x.is_introduction())
    }

    // Whether a template wrote this identifier, rather than the original code
    pub fn introduced(&self) -> bool {
        self.0.as_ref().is_some_and(|x| x.introduced)
    }

    // Whether a macro from a module other than `own` wrote this identifier
    pub fn has_module_except(&self, own: Scope) -> bool {
        self.scopes()
            .iter()
            .rev()
            .take_while(|x| x.is_module())
            .any(|x| *x != own)
    }

    // Scopes of the modules whose macros wrote this identifier
    pub fn modules(&self) -> Vec<Scope> {
        self.scopes()
            .iter()
            .copied()
            .filter(|x| x.is_module())
            .collect()
    }

    // Whether a module's macro wrote this identifier
    pub fn has_module(&self) -> bool {
        self.scopes().last().is_some_and(|x| x.is_module())
    }

    pub fn is_subset(&self, other: &ScopeSetId) -> bool {
        if self == other || self.is_empty() {
            return true;
        }
        let (small, large) = (self.scopes(), other.scopes());
        if small.len() > large.len() {
            return false;
        }
        // Both are sorted
        let mut rest = large.iter();
        small.iter().all(|x| rest.any(|y| y == x))
    }
}

// Clears this thread's memoised operations once there are too many
pub fn trim_caches() {
    with_memo(|memo| {
        if memo.added.len() + memo.unions.len() + memo.filtered.len() > MEMO_LIMIT / 2 {
            memo.added.clear();
            memo.unions.clear();
            memo.filtered.clear();
        }
    });
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn operations() {
        let (a, b, c) = (Scope::fresh(), Scope::fresh(), Scope::fresh());
        let ab = ScopeSetId::EMPTY.add(a).add(b);
        let c_set = ScopeSetId::of(&[c]);
        assert_eq!(ab, ScopeSetId::of(&[b, a]));
        assert_eq!(ab.add(a), ab);
        assert_eq!(ab.remove(b), ScopeSetId::of(&[a]));
        assert_eq!(ab.flip(c), ScopeSetId::of(&[a, b, c]));
        assert_eq!(ab.flip(b), ScopeSetId::of(&[a]));
        assert!(ScopeSetId::of(&[a]).is_subset(&ab));
        assert!(!c_set.is_subset(&ab));
        assert_eq!(ab.union(&c_set), ScopeSetId::of(&[a, b, c]));
        assert_eq!(ab.len(), 2);
    }

    #[test]
    fn freed_sets() {
        let (a, b) = (Scope::fresh(), Scope::fresh());
        let ab = ScopeSetId::of(&[a, b]);
        let serial = ab.serial();
        assert_eq!(ScopeSetId::of(&[b, a]).serial(), serial);
        drop(ab);
        // Interning the same scopes again makes a new set
        assert_ne!(ScopeSetId::of(&[a, b]).serial(), serial);
    }
}
