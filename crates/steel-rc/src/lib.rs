use core::alloc::Layout;
use core::any::Any;
use core::borrow::Borrow;
use core::convert::Infallible;

use core::marker::PhantomData;
use core::mem::{ManuallyDrop, MaybeUninit};
use core::ops::Deref;
use core::pin::Pin;
use core::ptr::{drop_in_place, NonNull};
use core::sync::atomic::AtomicU32;

// TODO: Figure out how to make this no std
use std::sync::LazyLock;
use std::thread::JoinHandle;

use core::{cell::Cell, sync::atomic::Ordering};

use core::num::NonZeroU32;

use std::{alloc, cmp, fmt, iter, mem, ptr};

use std::hash::{Hash, Hasher};

pub mod weak;

/// Width of the owner id in the biased half-word. The owner's count gets the
/// rest of the half-word.
///
/// BRC gives the id 18 bits and the count 14 (PACT'18, Fig. 5). We swap that,
/// since the count is the one that runs out. Every live frame of a recursive
/// function holds a reference to its closure, so deep recursion overflows a
/// small count. Past the cap increments spill to the shared counter, and once
/// the biased count drains to zero the object merges and loses its owner for
/// good, so every later count change is atomic and out of line.
///
/// 14 bits of id allow 16382 live threads. Ids are recycled, and a thread that
/// can't get one gets `SENTINEL` and never owns anything.
const TID_BITS: u32 = 14;
const MAX_TID: u32 = (1 << TID_BITS) - 1;

/// Handed out when no id is available. A thread with it owns nothing: what it
/// allocates starts out merged, so every count change takes the atomic path.
const SENTINEL: u32 = MAX_TID;
const SENTINEL_ID: NonZeroU32 = NonZeroU32::new(SENTINEL).unwrap();

static NEXT_TID: AtomicU32 = AtomicU32::new(1);
static FREE_TIDS: std::sync::Mutex<Vec<u32>> = std::sync::Mutex::new(Vec::new());

thread_local! {
    /// No destructor, so this stays readable for the whole life of the thread,
    /// including while other thread locals are being torn down.
    static MY_TID: Cell<u32> = const { Cell::new(0) };

    /// Only here for its `Drop`, which hands the id back when the thread exits.
    static TID_RELEASER: TidReleaser = const { TidReleaser };
}

struct TidReleaser;

impl Drop for TidReleaser {
    fn drop(&mut self) {
        let id = MY_TID.with(|tid| tid.replace(0));
        if id != 0 && id != SENTINEL {
            QueueHandle::release_tid(id);
        }
    }
}

/// The free list, even if a thread panicked holding it. Nothing on it is left
/// half changed, since it's only ever pushed to and popped.
fn free_tids() -> std::sync::MutexGuard<'static, Vec<u32>> {
    FREE_TIDS.lock().unwrap_or_else(|poisoned| poisoned.into_inner())
}

/// Ids are recycled on thread exit, so the id space bounds concurrently live
/// threads rather than total thread creations. That keeps the id small enough
/// for a long running process.
fn acquire_tid() -> u32 {
    if let Some(id) = free_tids().pop() {
        return id;
    }

    let mut current = NEXT_TID.load(Ordering::Relaxed);
    loop {
        if current >= SENTINEL {
            return SENTINEL;
        }
        match NEXT_TID.compare_exchange_weak(
            current,
            current + 1,
            Ordering::Relaxed,
            Ordering::Relaxed,
        ) {
            Ok(_) => return current,
            Err(actual) => current = actual,
        }
    }
}

/// A unique identifier for a running thread.
///
/// Uniqueness is guaranteed between running threads. The ids of dead threads
/// are reused so they stay small enough to pack into the biased half-word.
/// Biased RC only needs one live thread to believe it owns an object, and a
/// recycled id preserves that.
#[derive(Debug, Clone, Copy, Hash, PartialEq, Eq)]
#[repr(transparent)]
pub struct ThreadId(pub(crate) NonZeroU32);

impl ThreadId {
    #[inline(always)]
    pub(crate) const fn new(value: NonZeroU32) -> Self {
        Self(value)
    }

    /// The raw id, as generated code reads it out of the biased half-word.
    #[inline(always)]
    pub fn raw(&self) -> u32 {
        self.0.get()
    }

    /// Gets the id for the thread that invokes it.
    #[inline]
    pub fn current_thread() -> Self {
        let raw = MY_TID.with(|tid| {
            let existing = tid.get();
            if existing != 0 {
                return existing;
            }

            // Registers the destructor that hands the id back. It fails once
            // that destructor has run, while the thread is exiting and later
            // thread locals drop what they hold: an id taken then would never
            // go back, so the thread goes without one. What it drops then
            // merges as values whose owner exited do.
            if TID_RELEASER.try_with(|_| ()).is_err() {
                return SENTINEL;
            }
            let id = acquire_tid();
            tid.set(id);
            id
        });
        Self::new(NonZeroU32::new(raw).unwrap_or(SENTINEL_ID))
    }
}

// Okay, now that this appears to be working, we
// need to shrink this down as much as possible.
/// The owner id occupies the low bits and its count the high ones. Adjusting
/// the count is `word +/- COUNTER_ONE`, so a carry or borrow leaves the word
/// instead of running into the owner id. With the fields the other way round a
/// stray decrement would reassign ownership.
const TID_MASK: u32 = (1 << TID_BITS) - 1;

const COUNTER_SHIFT: u32 = TID_BITS;
const COUNTER_ONE: u32 = 1 << COUNTER_SHIFT;
const BIASED_COUNTER_BITS: u32 = 32 - COUNTER_SHIFT;
const BIASED_COUNTER_MASK: u32 = (1 << BIASED_COUNTER_BITS) - 1;

/// The most references the owning thread can count in the biased half-word.
pub const MAX_BIASED_COUNT: u32 = BIASED_COUNTER_MASK;

/// Shift that moves the biased count down to the bottom of the word. Generated
/// code uses these accessors to pick apart the biased half-word.
pub const fn biased_counter_shift() -> u32 {
    COUNTER_SHIFT
}

/// Mask selecting the owner id.
pub const fn biased_tid_mask() -> u32 {
    TID_MASK
}

/// What to add to the word to move the count by one.
pub const fn biased_counter_one() -> u32 {
    COUNTER_ONE
}

/// Largest count the field holds. Past this the caller must spill to `shared`.
pub const fn biased_counter_max() -> u32 {
    BIASED_COUNTER_MASK
}

/// Offset of the biased half-word within the `RcWord`, which itself sits at the
/// start of the allocation.
pub const fn biased_offset() -> usize {
    core::mem::offset_of!(RcWord, biased)
}

/// Offset of the shared half-word, the counterpart to `biased_offset`.
///
/// Generated code reads this to decide whether any thread other than the owner
/// holds a reference. Every non-owner acquire lands here, so a zero word means
/// every live reference belongs to the owner. A caller holding one is then the
/// owner thread, and nothing else can be touching the payload.
pub const fn shared_offset() -> usize {
    core::mem::offset_of!(RcWord, shared)
}

/// BRC splits the word in two (PACT'18, Fig. 5). The biased half-word is owned
/// by one thread, and every other thread updates the shared half-word
/// atomically. The owner id is packed in with its count to keep the whole
/// thing to 8 bytes.
///
/// Weak references live in a separate type, so the bits the paper reserves for
/// them are spare here and `shared` gets a wider counter.
#[repr(C)]
#[derive(Debug)]
pub struct RcWord {
    /// Owner id in the low `TID_BITS`, the owner's count above it. Only the
    /// owner thread writes it, but other threads read the owner id (to pick
    /// the fast or slow path, and which queue to hand a value to), so it's
    /// atomic. Relaxed throughout: that compiles to plain loads and stores,
    /// which is what the jit's inline paths do too.
    biased: AtomicU32,
    shared: SharedPacked,
}

#[inline(always)]
const fn pack_biased(tid: u32, counter: u32) -> u32 {
    (counter << COUNTER_SHIFT) | tid
}

#[derive(Debug)]
#[repr(transparent)]
pub struct SharedPacked(AtomicU32);

impl SharedPacked {
    #[inline]
    pub fn load(&self, order: Ordering) -> Packed {
        Packed(self.0.load(order))
    }

    #[inline]
    pub fn compare_exchange(
        &self,
        current: Packed,
        new: Packed,
        success: Ordering,
        failure: Ordering,
    ) -> Result<u32, u32> {
        self.0.compare_exchange(current.0, new.0, success, failure)
    }
}

pub const FLAG_MERGED: u32 = 1 << 31;
pub const FLAG_QUEUED: u32 = 1 << 30;

const VALUE_BITS: u32 = 30;
const VALUE_MASK: u32 = (1 << VALUE_BITS) - 1;
const VALUE_SIGN_BIT: u32 = 1 << (VALUE_BITS - 1);

/// The shared half-word counts in a signed 30-bit field, so there is a limit
/// on how many references the non-owning threads can hold between them.
///
/// At the limit the count saturates. Wrapping would free an object that is
/// still referenced, and panicking would unwind arbitrary code with the count
/// already wrong. A saturated count never reaches zero again, so the object
/// leaks, which only costs memory.
pub const MAX_SHARED_COUNT: i32 = (1 << (VALUE_BITS - 1)) - 1;
pub const MIN_SHARED_COUNT: i32 = -(1 << (VALUE_BITS - 1));

/// Room to move by one in either direction. Uses one unsigned compare instead
/// of two signed ones since this sits inside the shared counter's CAS loop.
#[inline(always)]
const fn shared_count_has_headroom(value: i32) -> bool {
    (value.wrapping_sub(MIN_SHARED_COUNT + 1) as u32)
        < ((MAX_SHARED_COUNT - MIN_SHARED_COUNT - 1) as u32)
}

#[derive(Copy, Clone, PartialEq, PartialOrd, Debug)]
pub struct Packed(u32);

impl Packed {
    pub fn set_queued(&mut self, queued: bool) {
        let mask = FLAG_QUEUED;
        if queued {
            self.0 |= mask;
        } else {
            self.0 &= !mask
        }
    }

    pub fn set_merged(&mut self, merged: bool) {
        let mask = FLAG_MERGED;
        if merged {
            self.0 |= mask
        } else {
            self.0 &= !mask
        }
    }

    pub fn get_merged(&self) -> bool {
        self.is_merged()
    }

    pub fn get_queued(&self) -> bool {
        self.is_queued()
    }

    pub fn is_merged(&self) -> bool {
        self.0 & FLAG_MERGED != 0
    }

    pub fn is_queued(&self) -> bool {
        self.0 & FLAG_QUEUED != 0
    }

    // pub fn value(&self) -> i32 {
    //     (self.0 & VALUE_MASK) as _
    // }

    pub fn get_counter(&self) -> i32 {
        self.value()
    }

    // fn set_value(&mut self, value: i32) {
    //     assert!(value >= -(1 << 29) && value < (1 << 29));
    //     let v = (value as u32) & VALUE_MASK;
    //     // self.0 = (self.0 & !VALUE_MASK) | v;

    //     self.0 = v;
    // }

    fn value(&self) -> i32 {
        let raw = self.0 & VALUE_MASK;

        if raw & VALUE_SIGN_BIT != 0 {
            // Sign-extend from bit 29
            (raw | !VALUE_MASK) as i32
        } else {
            raw as i32
        }
    }

    pub fn set_counter(&mut self, value: i32) {
        self.set_value(value);
    }

    fn set_value(&mut self, value: i32) {
        // Clamp instead of asserting, see `MAX_SHARED_COUNT`. The counter
        // operations below already refuse to move a saturated count, so only an
        // out of range value passed in directly hits the clamp.
        self.store_value(value.clamp(MIN_SHARED_COUNT, MAX_SHARED_COUNT));
    }

    /// Stores a value already known to be in range. The mask keeps a wrong one
    /// inside the field instead of spilling into the flags.
    #[inline(always)]
    fn store_value(&mut self, value: i32) {
        self.0 = (self.0 & !VALUE_MASK) | ((value as u32) & VALUE_MASK);
    }

    /// Adds one unless the count has saturated, in which case it stays put and
    /// the object leaks.
    #[inline(always)]
    fn saturating_inc(&mut self) {
        let v = self.value();
        if shared_count_has_headroom(v) {
            self.store_value(v + 1);
        }
    }

    /// Removes one unless the count has saturated. A saturated count must never
    /// come back down: it no longer reflects the real number of references, so
    /// letting it fall to zero would free a live object.
    #[inline(always)]
    fn saturating_dec(&mut self) {
        let v = self.value();
        if shared_count_has_headroom(v) {
            self.store_value(v - 1);
        }
    }

    #[cfg(test)]
    fn update_counter(&mut self, f: impl FnOnce(i32) -> i32) {
        self.set_value((f)(self.value()))
    }

    /// Adds the owner's count in at a merge. A saturated count stays put, as
    /// for `saturating_inc`: it no longer says how many references there
    /// are, so moving it off the limit could later free a live object.
    #[inline(always)]
    fn merge_count(&mut self, biased: i32) {
        let v = self.value();
        if v != MIN_SHARED_COUNT && v != MAX_SHARED_COUNT {
            self.set_value(v.saturating_add(biased));
        }
    }

    fn new_with(value: i32, merged: bool, queued: bool) -> Self {
        // Ensure value fits in signed 30 bits
        assert!(value >= -(1 << 29) && value < (1 << 29));

        let mut bits = (value as u32) & VALUE_MASK;

        if merged {
            bits |= FLAG_MERGED;
        }
        if queued {
            bits |= FLAG_QUEUED;
        }

        Self(bits)
    }

    pub fn new() -> Self {
        Self::new_with(0, false, false)
    }
}

/// `native` iterations normally, `miri` under Miri, which runs code about a
/// thousand times slower
#[cfg(test)]
pub(crate) const fn iterations(native: usize, miri: usize) -> usize {
    if cfg!(miri) {
        miri
    } else {
        native
    }
}

#[test]
fn packed_vs_unpacked() {
    let mut packed = Packed::new();

    packed.set_merged(true);

    assert_eq!(packed.get_merged(), true);
    assert_eq!(packed.get_queued(), false);
    assert_eq!(packed.get_counter(), 0);

    packed.set_merged(false);
    assert_eq!(packed.get_merged(), false);
    assert_eq!(packed.get_queued(), false);
    assert_eq!(packed.get_counter(), 0);

    packed.set_value(100);
    assert_eq!(packed.get_merged(), false);
    assert_eq!(packed.get_queued(), false);
    assert_eq!(packed.get_counter(), 100);

    packed.set_value(-1);
    assert_eq!(packed.get_merged(), false);
    assert_eq!(packed.get_queued(), false);
    assert_eq!(packed.get_counter(), -1);

    packed.set_value(-100);
    packed.set_queued(true);
    assert_eq!(packed.get_merged(), false);
    assert_eq!(packed.get_queued(), true);
    assert_eq!(packed.get_counter(), -100);
}

impl SharedPacked {
    pub fn set_flag_queued(&self, queued: bool) {
        let mask = FLAG_QUEUED;
        if queued {
            self.0.fetch_or(mask, Ordering::Relaxed);
        } else {
            self.0.fetch_and(!mask, Ordering::Relaxed);
        }
    }

    pub fn set_flag_merged(&self, merged: bool) {
        let mask = FLAG_MERGED;
        if merged {
            self.0.fetch_or(mask, Ordering::Relaxed);
        } else {
            self.0.fetch_and(!mask, Ordering::Relaxed);
        }
    }

    fn new() -> Self {
        SharedPacked(AtomicU32::new(Packed::new_with(0, false, false).0))
    }

    pub fn is_merged(&self) -> bool {
        self.0.load(Ordering::Acquire) & FLAG_MERGED != 0
    }

    pub fn is_queued(&self) -> bool {
        self.0.load(Ordering::Acquire) & FLAG_QUEUED != 0
    }

    pub fn value(&self) -> u32 {
        self.0.load(Ordering::Acquire) & VALUE_MASK
    }
}

#[repr(C)]
pub struct RcBox<T: ?Sized> {
    pub rcword: RcWord,
    data: T,
}

impl RcWord {
    pub fn new() -> Self {
        let id = ThreadId::current_thread();

        // A thread without an id can't own anything, since nothing would
        // ever drain a queue for it. So the value starts out merged, with its
        // one reference in the shared count.
        if id.raw() == SENTINEL {
            return Self {
                biased: AtomicU32::new(0),
                shared: SharedPacked(AtomicU32::new(Packed::new_with(1, true, false).0)),
            };
        }

        Self {
            biased: AtomicU32::new(pack_biased(id.raw(), 1)),
            shared: SharedPacked::new(),
        }
    }
}

#[derive(Copy, Clone, PartialEq, Eq)]
pub enum DecrementAction {
    DoNothing,
    Queue,
    Deallocate,
}

// The biased reference counting protocol lives on the word itself, so any
// allocation that begins with one (RcBox, or a packed header) shares a single
// implementation.
impl RcWord {
    /// The thread local portion of the count. A cheap, non destructive hint,
    /// unlike `has_unique_ref`, which consumes the shared count when it wins.
    pub fn biased_count(&self) -> u32 {
        self.biased.load(Ordering::Relaxed) >> COUNTER_SHIFT
    }

    /// The thread this object is biased to, if any.
    #[inline(always)]
    pub fn owner(&self) -> Option<ThreadId> {
        match self.owner_bits() {
            0 => None,
            tid => Some(ThreadId::new(unsafe { NonZeroU32::new_unchecked(tid) })),
        }
    }

    #[inline(always)]
    fn owner_bits(&self) -> u32 {
        self.biased.load(Ordering::Relaxed) & TID_MASK
    }

    /// Unbias the object, leaving the count alone. BRC's `biased.tid := 0`.
    /// Only the owner (or a thread standing in for one that exited) may.
    #[inline(always)]
    pub(crate) fn clear_owner(&self) {
        let word = self.biased.load(Ordering::Relaxed);
        self.biased.store(word & !TID_MASK, Ordering::Relaxed);
    }

    /// Masks the incoming value. The count shares a word with the owner id, so
    /// a wrapping decrement has to stay inside its own field.
    #[inline(always)]
    fn set_biased_count(&self, counter: u32) {
        let word = self.biased.load(Ordering::Relaxed);
        self.biased.store(
            (word & TID_MASK) | ((counter & BIASED_COUNTER_MASK) << COUNTER_SHIFT),
            Ordering::Relaxed,
        );
    }

    #[inline]
    pub(crate) fn fast_increment(&self) {
        let counter = self.biased_count();

        if counter == MAX_BIASED_COUNT {
            // The biased field is full. BRC's invariant is that biased + shared
            // is the true count, so carrying on in the shared half-word is
            // correct, only slower for this object.
            self.slow_increment();
            return;
        }
        self.set_biased_count(counter + 1);
    }

    #[cold]
    #[inline(never)]
    pub(crate) fn slow_increment(&self) {
        let mut old = self.shared.load(Ordering::Relaxed);

        loop {
            let mut new = old;
            new.saturating_inc();

            match self
                .shared
                .compare_exchange(old, new, Ordering::AcqRel, Ordering::Relaxed)
            {
                Ok(_) => break,
                Err(e) => {
                    old = Packed(e);
                }
            }
        }
    }

    #[inline]
    pub(crate) fn increment(&self) {
        if self.owner() == Some(ThreadId::current_thread()) {
            self.fast_increment();
        } else {
            self.slow_increment();
        }
    }

    /// The owner's last biased reference went. BRC's implicit merge: mark the
    /// counts merged, and free if nothing is left.
    ///
    /// Except for a queued value. Its owner's queue points at it without a
    /// reference, and merges and frees it when drained, so it's left to that.
    /// Freeing it here would leave the queue pointing at freed memory: the
    /// shared count of a queued value can come back up to zero (another thread
    /// clones a reference the owner later drops) with the queue entry still
    /// pending.
    #[inline(never)]
    pub(crate) fn fast_decrement_drop_impl(&self) -> DecrementAction {
        let mut new;

        // Once the merge below is published, another thread dropping the last
        // shared reference frees this, so nothing here may touch it after
        // that. The owner id goes first. This thread holds no reference any
        // more, so nothing uses the biased half again either way. Until the
        // merge shows, no other thread frees or takes this, whatever the
        // shared count says.
        self.clear_owner();

        // Acquire, so what another thread did to the value before it gave up
        // its reference is seen by the drop, on the path that skips the merge
        // as on the one that makes it.
        let mut old = self.shared.load(Ordering::Acquire);

        // Nothing counted by another thread, and nothing queued. The biased
        // count was the whole count then, and it is zero, so there is no
        // reference left for another thread to copy or drop, and no merge
        // for one to see.
        if old == Packed::new() {
            return DecrementAction::Deallocate;
        }

        loop {
            if old.is_queued() && !old.is_merged() {
                return DecrementAction::DoNothing;
            }

            new = old;
            new.set_merged(true);
            match self
                .shared
                .compare_exchange(old, new, Ordering::AcqRel, Ordering::Relaxed)
            {
                Ok(_) => break,
                Err(e) => {
                    old = Packed(e);
                }
            }
        }

        std::sync::atomic::fence(Ordering::Acquire);

        if new.get_counter() == 0 {
            DecrementAction::Deallocate
        } else {
            DecrementAction::DoNothing
        }
    }

    #[inline]
    pub(crate) fn fast_decrement(&self) -> DecrementAction {
        self.set_biased_count(self.biased_count() - 1);
        if self.biased_count() > 0 {
            return DecrementAction::DoNothing;
        }

        self.fast_decrement_drop_impl()
    }

    /// A decrement by a thread that isn't the owner. The first one to take the
    /// shared count below zero queues the value: `queue` is called with the
    /// owner, and hands it the caller's handle, which the queue keeps without
    /// a reference until the owner merges. Never returns `Queue`.
    #[cold]
    #[inline(never)]
    pub(crate) fn slow_decrement_with(&self, queue: impl FnOnce(ThreadId)) -> DecrementAction {
        loop {
            // Read before the change below. Once this thread queues the value,
            // the owner can clear its id at any time (its last reference
            // going), but leaves the merge to the queue, so the queue to use
            // is the one of the id as it was before.
            let tid = self.owner_bits();

            let mut old = self.shared.load(Ordering::Relaxed);
            let mut new;
            let mut owner_merging = false;
            loop {
                new = old;
                new.saturating_dec();

                if !old.is_merged() && !old.is_queued() && new.get_counter() < 0 {
                    if tid == 0 {
                        // No owner and not merged yet: the owner is between
                        // clearing its id and publishing the merge. There's no
                        // queue to hand it to, so wait for the merge to show.
                        owner_merging = true;
                        break;
                    }
                    new.set_queued(true);
                }

                match self
                    .shared
                    .compare_exchange(old, new, Ordering::AcqRel, Ordering::Relaxed)
                {
                    Ok(_) => break,
                    Err(e) => {
                        old = Packed(e);
                    }
                }
            }

            if owner_merging {
                std::thread::yield_now();
                continue;
            }

            std::sync::atomic::fence(Ordering::Acquire);

            return if new.is_queued() && !old.is_queued() {
                self.hand_to_owner(tid, queue)
            } else if new.is_merged() && new.get_counter() == 0 {
                DecrementAction::Deallocate
            } else {
                DecrementAction::DoNothing
            };
        }
    }

    /// `slow_decrement_with` for callers with no handle to queue: a queued
    /// value is left for its owner to merge without an entry, which only
    /// leaks. For tests of the counts.
    #[cfg(test)]
    pub(crate) fn slow_decrement(&self) -> DecrementAction {
        self.slow_decrement_with(|_| ())
    }

    /// `queue` is as for `slow_decrement_with`.
    #[inline]
    pub(crate) fn decrement_with(&self, queue: impl FnOnce(ThreadId)) -> DecrementAction {
        if self.owner() == Some(ThreadId::current_thread()) {
            self.fast_decrement()
        } else {
            self.slow_decrement_with(queue)
        }
    }

    #[cfg(test)]
    pub(crate) fn decrement(&self) -> DecrementAction {
        self.decrement_with(|_| ())
    }
}

impl RcWord {
    /// For the thread that just queued this, for owner `tid`: hands it to the
    /// owner's queue, or if the owner has exited, merges the counts in its
    /// place and says what's left to do.
    ///
    /// Without the second case a value that outlives the thread that made it
    /// is never freed, since the queue of a thread that is gone is never read.
    /// Both happen with the free list locked. An exiting thread drains its
    /// queue and frees its id under the same lock, so a value is either on
    /// the queue before the drain or finds the id free afterwards.
    fn hand_to_owner(&self, tid: u32, queue: impl FnOnce(ThreadId)) -> DecrementAction {
        let free = free_tids();

        if free.contains(&tid) {
            // An id on the free list belongs to no thread, and can't be handed
            // out again while the list is locked, so nothing else reads or
            // writes the biased half during the merge. Nothing else merges
            // either: the owner's queue was drained before its id was freed,
            // and only this thread queued the value.
            let merged = self.merge_biased();
            drop(free);

            return if merged.get_counter() == 0 {
                DecrementAction::Deallocate
            } else {
                DecrementAction::DoNothing
            };
        }

        queue(ThreadId::new(
            NonZeroU32::new(tid).expect("a queued value has an owner"),
        ));
        drop(free);

        DecrementAction::DoNothing
    }

    /// Folds the owner's count into the shared half and marks it merged,
    /// giving the shared half as it then is. For the owner merging a queued
    /// value, or a thread standing in for an owner that exited.
    fn merge_biased(&self) -> Packed {
        // Read and give up before the merge is published, after which another
        // thread can free this. See `fast_decrement_drop_impl`.
        let biased = self.biased_count() as i32;
        self.clear_owner();

        let mut old = self.shared.load(Ordering::Acquire);
        loop {
            let mut new = old;
            new.merge_count(biased);
            new.set_merged(true);

            match self
                .shared
                .compare_exchange(old, new, Ordering::AcqRel, Ordering::Relaxed)
            {
                Ok(_) => return new,
                Err(e) => old = Packed(e),
            }
        }
    }

    /// The same for a thread that holds a reference, so that it can find
    /// out whether its reference is the last. Whether the counts are merged
    /// once this returns.
    ///
    /// A value that is queued is left alone. The thread that queued it holds
    /// no reference, and relies on nothing being freed until it has merged.
    fn merge_exited_owner_while_held(&self) -> bool {
        let free = free_tids();
        let tid = self.owner_bits();
        if tid == 0 || tid == SENTINEL || !free.contains(&tid) {
            return self.owner().is_none() && self.shared.load(Ordering::Acquire).is_merged();
        }

        let biased = self.biased_count() as i32;

        let mut old = self.shared.load(Ordering::Acquire);
        loop {
            if old.is_merged() || old.get_queued() {
                return false;
            }

            let mut new = old;
            new.merge_count(biased);
            new.set_merged(true);

            match self
                .shared
                .compare_exchange(old, new, Ordering::AcqRel, Ordering::Relaxed)
            {
                Ok(_) => break,
                Err(e) => old = Packed(e),
            }
        }

        // The caller's reference keeps the value alive, so the id can go
        // after the merge here. It goes before the list is unlocked, while
        // no new thread can be given it.
        self.clear_owner();
        drop(free);

        true
    }

    /// How many references there are, counting the caller's. Never less than
    /// the real number, so `== 1` means the caller holds the only one. It can
    /// be more for a moment, while another thread is changing the count.
    pub fn strong_count(&self) -> usize {
        // The biased half first. Read in this order, a reference the owner
        // gives up between the two reads is counted and one it takes is
        // counted too, so the sum can only err upward.
        let biased = self.biased.load(Ordering::Relaxed);
        let shared = self.shared.load(Ordering::Acquire);

        // After a merge the biased references are in the shared count, and
        // the biased half keeps its old value.
        let biased = if shared.is_merged() {
            0
        } else {
            (biased >> COUNTER_SHIFT) as i32
        };

        (biased + shared.get_counter()).max(0) as usize
    }

    /// Whether the caller's reference is the only one. The count is left
    /// as it is, since the caller keeps its reference.
    pub fn has_unique_ref(&self) -> bool {
        let owner = self.owner();
        match owner {
            // Once merged, nothing is biased any more, so the shared count is
            // the whole count, and one of it is the caller's. Nobody else can
            // raise it without a reference of their own to copy. An owner id
            // that is cleared without the merge showing yet is a merge in
            // progress, whose biased references are not in the count.
            None => {
                let shared = self.shared.load(Ordering::Acquire);
                shared.is_merged() && shared.get_counter() == 1
            }
            Some(tid) if tid == ThreadId::current_thread() => {
                let local_count = self.biased_count();
                if local_count == 1 {
                    let meta = self;
                    let old = meta.shared.load(Ordering::Relaxed);
                    std::sync::atomic::fence(Ordering::Acquire);
                    if old.get_counter() != 0 {
                        false
                    } else {
                        true
                    }
                } else {
                    false
                }
            }

            Some(_) => false,
        }
    }
}

// Changing the count goes through the handles. Public versions of these would
// let safe code drop a reference it doesn't own, through `get_box`.
impl<T: ?Sized> RcBox<T> {
    pub(crate) fn increment(&self) {
        self.rcword.increment()
    }

    fn has_unique_ref(&self) -> bool {
        self.rcword.has_unique_ref()
    }
}

pub struct Wrapper(Box<ManuallyDrop<dyn BiasedMerge>>);

unsafe impl Send for Wrapper {}
unsafe impl Sync for Wrapper {}

#[derive(Default)]
pub struct QueueHandle {
    map: dashmap::DashMap<Option<ThreadId>, Vec<Wrapper>>,
    unregistered: dashmap::DashMap<Option<ThreadId>, Vec<Wrapper>>,
}

/// The same as `std::thread::spawn`, however this will run
/// an explicit merge on that thread when the given function
/// exits, also when it panics.
pub fn with_explicit_merge<F, T>(f: F) -> JoinHandle<T>
where
    F: FnOnce() -> T,
    F: Send + 'static,
    T: Send + 'static,
{
    try_with_explicit_merge(f).expect("failed to spawn thread")
}

/// `with_explicit_merge`, returning an error when the system can't start the thread
pub fn try_with_explicit_merge<F, T>(f: F) -> std::io::Result<JoinHandle<T>>
where
    F: FnOnce() -> T,
    F: Send + 'static,
    T: Send + 'static,
{
    struct MergeOnExit;

    impl Drop for MergeOnExit {
        fn drop(&mut self) {
            QueueHandle::finish_thread_merge();
        }
    }

    std::thread::Builder::new().spawn(|| {
        QueueHandle::register_thread();
        let _merge = MergeOnExit;
        f()
    })
}

pub trait BiasedMerge {
    /// Merges a queued handle for its owner: folds the owner's count in, and
    /// frees the value if no references are left. The handle holds none.
    fn merge(self)
    where
        Self: Sized,
    {
        let mut this = ManuallyDrop::new(self);
        if merge_queued(&*this) {
            unsafe { this.drop_contents_and_maybe_box_outer() };
        }
    }

    fn meta_outer(&self) -> &RcWord;
    unsafe fn drop_contents_and_maybe_box_outer(&mut self);
}

/// The merge for a queued handle, see `BiasedMerge::merge`. True when nothing
/// references the value any more, and the caller frees it.
fn merge_queued(value: &dyn BiasedMerge) -> bool {
    value.meta_outer().merge_biased().get_counter() == 0
}

impl<T: ?Sized> BiasedMerge for BiasedRc<T> {
    fn meta_outer(&self) -> &RcWord {
        self.meta()
    }

    unsafe fn drop_contents_and_maybe_box_outer(&mut self) {
        unsafe { self.drop_contents_and_maybe_box() }
    }
}

pub static QUEUE: LazyLock<QueueHandle> = LazyLock::new(|| QueueHandle::default());

/// Values whose owner exited before they could be freed. A thread merges its
/// queue on the way out, but freeing a value then would run its destructor
/// during thread local teardown, so they wait here for the next merge on any
/// thread. Only values that crossed threads are queued, so they're `Send`.
static ORPHANS: std::sync::Mutex<Vec<Wrapper>> = std::sync::Mutex::new(Vec::new());

/// Whether anything may be queued for the thread with each id, so that a
/// merge with nothing to do (nearly every one: steel-core merges on every
/// vector allocation) skips the queue maps. Set after a push, cleared by the
/// owner before it takes its queue, so a push is never missed: one landing
/// after the take sets it again.
static PENDING: [core::sync::atomic::AtomicBool; 1 << TID_BITS] =
    [const { core::sync::atomic::AtomicBool::new(false) }; 1 << TID_BITS];

/// Whether `ORPHANS` may have anything in it, so a merge with none to free
/// (nearly every one) doesn't take the lock. Set and cleared with it held.
static HAS_ORPHANS: core::sync::atomic::AtomicBool = core::sync::atomic::AtomicBool::new(false);

/// Registers the currently running thread with the queue collector.
/// This isn't explicitly required; however if you do not
pub fn register_thread() {
    QueueHandle::register_thread();
}

impl QueueHandle {
    pub fn register_thread() {
        let key = ThreadId::current_thread();

        // A thread without an id owns nothing, so nothing is queued for it
        if key.raw() == SENTINEL {
            return;
        }

        if !QUEUE.map.contains_key(&Some(key)) {
            QUEUE.map.insert(Some(key), Vec::new());
        }
    }

    /// Hands an owned merge handle to its owning thread's queue, which keeps
    /// it without a reference. Only for the thread that queued the value, with
    /// the free list locked (see `RcWord::hand_to_owner`).
    pub(crate) fn enqueue_merge<M: BiasedMerge + 'static>(key: ThreadId, value: M) {
        Self::push_wrapper(Some(key), Wrapper(Box::new(ManuallyDrop::new(value))));
    }

    #[inline(never)]
    fn push_wrapper(key: Option<ThreadId>, wrapper: Wrapper) {
        if let Some(mut q) = QUEUE.map.get_mut(&key) {
            q.push(wrapper);
        } else {
            // Find or create under one lock, so two threads each creating
            // the list don't lose one
            QUEUE.unregistered.entry(key).or_default().push(wrapper);
        }

        // After the push: an owner that sees this sees the push too, since
        // the map's lock was released before
        if let Some(key) = key {
            PENDING[key.raw() as usize].store(true, Ordering::Release);
        }
    }

    // Everything queued for `id`, taken out of both maps
    fn take_queued(id: ThreadId) -> Vec<Wrapper> {
        // Taken out first, since a merge can drop a value that enqueues and
        // the map's lock is not reentrant
        let mut queued = QUEUE
            .unregistered
            .get_mut(&Some(id))
            .map(|mut queued| core::mem::take(&mut *queued))
            .unwrap_or_default();

        if let Some(mut registered) = QUEUE.map.get_mut(&Some(id)) {
            queued.append(&mut registered);
        }

        queued
    }

    // TODO: @Matt
    // Audit where this is getting run! It doesn't need to run
    // nearly as much as we have it running during GC runs. We can probably
    // just run it after the gc collection rather than during every
    // allocation.
    pub fn run_explicit_merge() -> usize {
        let current = ThreadId::current_thread();

        // Relaxed: one that's missed is freed by a later merge
        let mut orphans = if HAS_ORPHANS.load(Ordering::Relaxed) {
            match ORPHANS.try_lock() {
                Ok(mut orphans) => {
                    HAS_ORPHANS.store(false, Ordering::Relaxed);
                    core::mem::take(&mut *orphans)
                }
                Err(_) => Vec::new(),
            }
        } else {
            Vec::new()
        };
        let freed = orphans.len();
        for mut orphan in orphans.drain(..) {
            unsafe { orphan.0.drop_contents_and_maybe_box_outer() };
        }

        // A plain load first, since there's nearly always nothing
        let pending = current.raw() != SENTINEL && {
            let flag = &PENDING[current.raw() as usize];
            flag.load(Ordering::Relaxed) && flag.swap(false, Ordering::AcqRel)
        };
        if !pending {
            return freed;
        }

        freed + Self::explicit_merge(&mut Self::take_queued(current))
    }

    pub fn finish_thread_merge() {
        let id = ThreadId::current_thread();
        if id.raw() == SENTINEL {
            return;
        }
        let mut queued = Self::take_queued(id);
        // What was pushed since the take goes too. From here on pushes find
        // the thread unregistered, and wait for `release_tid`.
        if let Some((_, mut late)) = QUEUE.map.remove(&Some(id)) {
            queued.append(&mut late);
        }
        Self::explicit_merge(&mut queued);
    }

    /// Drains `id`'s queue and frees the id, for a thread on its way out.
    ///
    /// The last drain and the freeing happen with the free list locked, which
    /// is also held by a thread queueing a value (`RcWord::hand_to_owner`).
    /// So every value is either queued before that, and merged here, or finds
    /// the id free and merges in the owner's place. Values left with no
    /// references go to `ORPHANS` rather than being freed now.
    fn release_tid(id: u32) {
        let id = ThreadId::new(NonZeroU32::new(id).unwrap());
        loop {
            let mut free = free_tids();
            let mut queued = Self::take_queued(id);
            if queued.is_empty() {
                QUEUE.map.remove(&Some(id));
                QUEUE.unregistered.remove(&Some(id));
                // Nothing is queued, and nothing can be until the id is
                // handed out again, with the list locked
                PENDING[id.raw() as usize].store(false, Ordering::Relaxed);
                free.push(id.raw());
                return;
            }
            drop(free);

            for wrapper in queued.drain(..) {
                if merge_queued(&**wrapper.0) {
                    let mut orphans = ORPHANS
                        .lock()
                        .unwrap_or_else(|poisoned| poisoned.into_inner());
                    orphans.push(wrapper);
                    HAS_ORPHANS.store(true, Ordering::Relaxed);
                }
            }
        }
    }

    pub fn explicit_merge(values: &mut Vec<Wrapper>) -> usize {
        let ret = values.len();

        for value in values.drain(..) {
            let mut value = value.0;
            if merge_queued(&**value) {
                unsafe { value.drop_contents_and_maybe_box_outer() };
            }
            drop(value);
        }

        ret
    }
}

impl BiasedRc<dyn Any> {
    #[inline]
    pub fn downcast<T: Any>(self) -> Result<BiasedRc<T>, Self> {
        if (*self).is::<T>() {
            let ptr = self.ptr.cast::<RcBox<T>>();
            mem::forget(self);
            Ok(BiasedRc::from_inner(ptr))
        } else {
            Err(self)
        }
    }
}

impl BiasedRc<dyn Any + Sync + Send> {
    #[inline]
    pub fn downcast<T: Any + Sync + Send>(self) -> Result<BiasedRc<T>, Self> {
        if (*self).is::<T>() {
            let ptr = self.ptr.cast::<RcBox<T>>();
            mem::forget(self);
            Ok(BiasedRc::from_inner(ptr))
        } else {
            Err(self)
        }
    }
}

impl<T: Any + 'static> From<BiasedRc<T>> for BiasedRc<dyn Any + 'static> {
    #[inline]
    fn from(src: BiasedRc<T>) -> Self {
        let ptr = src.ptr.as_ptr() as *mut RcBox<dyn Any>;
        mem::forget(src);
        Self::from_inner(unsafe { NonNull::new_unchecked(ptr) })
    }
}

impl<T: Any + Sync + Send + 'static> From<BiasedRc<T>>
    for BiasedRc<dyn Any + Sync + Send + 'static>
{
    #[inline]
    fn from(src: BiasedRc<T>) -> Self {
        let ptr = src.ptr.as_ptr() as *mut RcBox<dyn Any + Sync + Send>;
        mem::forget(src);
        Self::from_inner(unsafe { NonNull::new_unchecked(ptr) })
    }
}

impl<T: ?Sized> RcBox<T> {
    /// Deallocates an `RcBox`
    ///
    /// `meta` will be dropped, but `data` must have already been dropped in place.
    /// `layout` is the box's, taken before that (`Layout::for_value` would have
    /// to look at the dropped value).
    ///
    /// # Safety
    /// The allocation must have been previously allocated with `RcBox::allocate_*()`.
    #[inline]
    unsafe fn dealloc(ptr: NonNull<RcBox<T>>, layout: Layout) {
        unsafe { ptr::addr_of_mut!((*ptr.as_ptr()).rcword).drop_in_place() };
        unsafe { alloc::dealloc(ptr.as_ptr().cast(), layout) };
    }

    /// Get the pointer to a `RcBox<T>` from a pointer to the data
    ///
    /// # Safety
    ///
    /// The pointer must point to (and have valid metadata for) the data part of a previously
    /// valid instance of `RcBox<T>` and it must not be dangling.
    #[inline]
    unsafe fn ptr_from_data_ptr(ptr: *const T) -> *const RcBox<T> {
        // Calculate layout of RcBox<T> without `data` tail, but including padding
        let base_layout = Layout::new::<RcBox<()>>();
        // Safety: covered by the safety contract above
        let value_alignment = mem::align_of_val(unsafe { &*ptr });
        let value_offset_layout =
            Layout::from_size_align(0, value_alignment).expect("invalid memory layout");
        let layout = base_layout
            .extend(value_offset_layout)
            .expect("invalid memory layout")
            .0;

        // Move pointer to point to the start of the original RcBox<T>
        // Safety: covered by the safety contract above
        let rcbox = unsafe { ptr.cast::<u8>().offset(-(layout.size() as isize)) };
        set_ptr_value(ptr, rcbox as *mut u8) as *const RcBox<T>
    }
}

impl<T> RcBox<T> {
    /// Tries to allocate an `RcBox`
    ///
    /// Returns a mutable reference with arbitrary lifetime on success and the memory layout that
    /// could not be allocated if the allocation failed.
    #[inline]
    fn try_allocate(meta: RcWord) -> Result<NonNull<RcBox<mem::MaybeUninit<T>>>, Layout> {
        let layout = Layout::new::<RcBox<T>>();

        let ptr = unsafe { alloc::alloc(layout) }.cast::<RcBox<mem::MaybeUninit<T>>>();
        if ptr.is_null() {
            Err(layout)
        } else {
            unsafe { ptr::addr_of_mut!((*ptr).rcword).write(meta) };
            Ok(unsafe { NonNull::new_unchecked(ptr) })
        }
    }

    /// Allocates an `RcBox`
    ///
    /// Returns a mutable reference with arbitrary lifetime on success.
    ///
    /// # Panics
    /// Panics or aborts if the allocation failed.
    #[inline]
    fn allocate(meta: RcWord) -> NonNull<RcBox<mem::MaybeUninit<T>>> {
        match Self::try_allocate(meta) {
            Ok(result) => result,
            Err(layout) => alloc::handle_alloc_error(layout),
        }
    }

    /// Tries to allocate an `RcBox` for a slice.
    ///
    /// Returns a mutable reference with arbitrary lifetime on success and the memory layout that
    /// could not be allocated if the allocation failed or the layout calculation overflowed.
    #[inline]
    fn try_allocate_slice<'a>(
        meta: RcWord,
        len: usize,
        zeroed: bool,
    ) -> Result<&'a mut RcBox<[mem::MaybeUninit<T>]>, Layout> {
        // Calculate memory layout
        let layout = Layout::new::<RcBox<[T; 0]>>();
        let payload_layout = Layout::array::<T>(len).map_err(|_| layout)?;
        let layout = layout
            .extend(payload_layout)
            .map_err(|_| layout)?
            .0
            .pad_to_align();

        // Allocate memory
        let ptr = unsafe {
            if zeroed {
                alloc::alloc_zeroed(layout)
            } else {
                alloc::alloc(layout)
            }
        };

        // Build a fat pointer
        // The immediate slice reference [MaybeUninit<u8>] *should* be sound
        let ptr = ptr::slice_from_raw_parts_mut(ptr.cast::<mem::MaybeUninit<u8>>(), len)
            as *mut RcBox<[mem::MaybeUninit<T>]>;

        if ptr.is_null() {
            // Allocation failed
            Err(layout)
        } else {
            // Initialize metadata field and return result
            unsafe { ptr::addr_of_mut!((*ptr).rcword).write(meta) };
            Ok(unsafe { ptr.as_mut().unwrap() })
        }
    }

    /// Allocates an `RcBox` for a slice
    ///
    /// Returns a mutable reference with arbitrary lifetime on success.
    ///
    /// # Panics
    /// Panics or aborts if the allocation failed or the memory layout calculation overflowed.
    #[inline]
    fn allocate_slice<'a>(
        meta: RcWord,
        len: usize,
        zeroed: bool,
    ) -> &'a mut RcBox<[mem::MaybeUninit<T>]> {
        match Self::try_allocate_slice(meta, len, zeroed) {
            Ok(result) => result,
            Err(layout) => alloc::handle_alloc_error(layout),
        }
    }
}

impl<T> RcBox<mem::MaybeUninit<T>> {
    /// Converts to a mutable reference without the `MaybeUninit` wrapper.
    ///
    /// # Safety
    /// The payload must have been fully initialized or this causes immediate undefined behaviour.
    #[inline]
    unsafe fn assume_init(&mut self) -> &mut RcBox<T> {
        unsafe { (self as *mut Self).cast::<RcBox<T>>().as_mut() }.unwrap()
    }
}

impl<T> RcBox<[mem::MaybeUninit<T>]> {
    /// Converts to a mutable reference without the `MaybeUninit` wrapper.
    ///
    /// # Safety
    /// The payload slice must have been fully initialized or this causes immediate undefined
    /// behaviour.
    #[inline]
    unsafe fn assume_init(&mut self) -> &mut RcBox<[T]> {
        unsafe { (self as *mut _ as *mut RcBox<[T]>).as_mut() }.unwrap()
    }
}

/// Reimplementation of `ptr::set_ptr_value` as long as that one is unstable
///
/// Constructs a new pointer to `addr_ptr` with the metadata and type of `meta_ptr`.
#[inline]
fn set_ptr_value<T: ?Sized, U>(mut meta_ptr: *const T, addr_ptr: *mut U) -> *mut T {
    let thin = (&mut meta_ptr as *mut *const T).cast::<*const u8>();
    // Safety: In case of a thin pointer, this operations is identical
    // to a simple assignment. In case of a fat pointer, with the current
    // fat pointer layout implementation, the first field of such a
    // pointer is always the data pointer, which is likewise assigned.
    unsafe { *thin = addr_ptr.cast() };

    meta_ptr as *mut T
}

#[repr(C)]
pub struct BiasedRc<T: ?Sized + 'static> {
    ptr: NonNull<RcBox<T>>,
    phantom2: PhantomData<T>,
}

impl<T: ?Sized + 'static> BiasedRc<T> {
    /// Gives up this handle's reference the way a non-owning thread does,
    /// for code (the jit) that has decided the path itself.
    ///
    /// # Safety
    ///
    /// The caller owns this handle's reference, gives it up here, and never
    /// uses or drops the handle afterwards (forget it). The calling thread is
    /// not the value's owner.
    pub unsafe fn raw_slow_decrement(&mut self) {
        let action = self.meta().slow_decrement_with(self.queue_for_owner());
        unsafe { self.finish_decrement(action) };
    }

    pub fn raw_slow_increment(&mut self) {
        self.meta().slow_increment();
    }

    /// Finishes an owner's decrement whose biased count was already lowered
    /// to zero elsewhere. The jit lowers it inline and calls back in here.
    ///
    /// # Safety
    ///
    /// As for `raw_slow_decrement`, and the calling thread is the owner and
    /// has already taken the biased count to zero for this handle.
    pub unsafe fn fast_decrement_post_ref_count_dec(&mut self) {
        let action = self.meta().fast_decrement_drop_impl();
        unsafe { self.finish_decrement(action) };
    }

    /// Hands this handle, which holds no reference any more, to the owner's
    /// queue. See `RcWord::slow_decrement_with`.
    fn queue_for_owner(&self) -> impl FnOnce(ThreadId) {
        let ptr = self.ptr;
        move |owner| QueueHandle::enqueue_merge(owner, BiasedRc::from_inner(ptr))
    }

    /// # Safety
    ///
    /// `action` is the outcome of giving up this handle's reference.
    unsafe fn finish_decrement(&mut self, action: DecrementAction) {
        if let DecrementAction::Deallocate = action {
            unsafe { self.drop_contents_and_maybe_box() };
        }
    }
}

impl<T: ?Sized + Clone> BiasedRc<T> {
    #[must_use]
    pub fn make_mut(this: &mut Self) -> &mut T {
        if !this.get_box().has_unique_ref() {
            // Another pointer exists; clone
            *this = Self::new(T::clone(this.data()));
        }

        unsafe {
            // This unsafety is ok because we're guaranteed that the pointer
            // returned is the *only* pointer that will ever be returned to T. Our
            // reference count is guaranteed to be 1 at this point, and we required
            // the Arc itself to be `mut`, so we're returning the only possible
            // reference to the inner data.
            Self::get_mut_unchecked(this)
        }
    }
}

impl<T: ?Sized> BiasedRc<T> {
    #[inline(always)]
    fn from_inner(ptr: NonNull<RcBox<T>>) -> Self {
        Self {
            ptr,
            phantom2: PhantomData,
        }
    }

    #[inline(always)]
    pub fn get_box(&self) -> &RcBox<T> {
        unsafe { &(*self.ptr.as_ptr()) }
    }

    /// Provides a reference to the inner value.
    #[inline(always)]
    fn data(&self) -> &T {
        unsafe { &(*self.ptr.as_ptr()).data }
    }

    /// Provides a reference to the shared metadata.
    #[inline(always)]
    fn meta(&self) -> &RcWord {
        unsafe { &(*self.ptr.as_ptr()).rcword }
    }

    #[inline(always)]
    unsafe fn pin_get_ref(this: &Pin<Self>) -> &Self {
        // SAFETY: Pin is repr(transparent) and by contract the caller doesn't use the reference
        // to move the value.
        unsafe { &*(this as *const Pin<Self>).cast::<Self>() }
    }

    #[must_use]
    #[inline]
    pub unsafe fn get_mut_unchecked(this: &mut Self) -> &mut T {
        unsafe { &mut (*this.ptr.as_ptr()).data }
    }

    #[must_use]
    #[inline]
    pub fn get_mut(this: &mut Self) -> Option<&mut T> {
        if this.get_box().has_unique_ref() {
            unsafe { Some(Self::get_mut_unchecked(this)) }
        } else {
            None
        }
    }

    #[must_use]
    #[inline]
    // The jit addresses fields by raw offset from the box pointer the value carries
    pub const fn data_offset() -> usize
    where
        T: Sized,
    {
        core::mem::offset_of!(RcBox<T>, data)
    }

    pub fn as_ptr(this: &Self) -> *const T {
        let ptr = this.ptr.as_ptr();

        // Safety: Neccessary for `from_raw()` (when implemented), retains provenance.
        // Besides that, does basically the same thing as `data()` or `get_mut_unchecked()`.
        unsafe { ptr::addr_of_mut!((*ptr).data) }
    }

    #[must_use = "Memory will leak if the result is not used"]
    pub fn into_raw(this: Self) -> *const T {
        let ptr = Self::as_ptr(&this);
        mem::forget(this);
        ptr
    }

    pub unsafe fn from_raw(ptr: *const T) -> Self {
        // Safety: covered by the safety contract for this function
        let box_ptr = unsafe { RcBox::<T>::ptr_from_data_ptr(ptr) };

        Self::from_inner(NonNull::new(box_ptr as *mut _).expect("invalid pointer"))
    }

    #[inline]
    pub fn ptr_eq(this: &Self, other: &BiasedRc<T>) -> bool {
        std::ptr::eq(this.ptr.as_ptr(), other.ptr.as_ptr())
    }

    #[inline]
    pub fn ptr_eq_pin(this: &Pin<Self>, other: &Pin<BiasedRc<T>>) -> bool {
        // SAFETY: we are not moving anything and we don't expose any pointers.
        let this = unsafe { Self::pin_get_ref(this) };
        let other = unsafe { BiasedRc::<T>::pin_get_ref(other) };
        std::ptr::eq(this.ptr.as_ptr(), other.ptr.as_ptr())
    }

    #[inline]
    pub fn strong_count(this: &Self) -> usize {
        this.meta().strong_count()
    }

    /// Gets the approximate number of strong pointers to the pinned inner value.
    ///
    #[inline]
    pub fn strong_count_pin(this: &Pin<Self>) -> usize {
        // SAFETY: We are not moving anything and we don't expose any pointers.
        let this = unsafe { Self::pin_get_ref(this) };
        Self::strong_count(this)
    }

    #[inline]
    fn build_new_meta() -> RcWord {
        RcWord::new()
    }

    unsafe fn drop_contents_and_maybe_box(&mut self) {
        // Taken while the value is still there
        let layout = Layout::for_value(self.get_box());

        // Safety: only called if this was the last strong reference
        unsafe {
            ptr::drop_in_place(Self::get_mut_unchecked(self));
        }

        // Safety: only called if this was the last (weak) reference
        unsafe {
            RcBox::dealloc(self.ptr, layout);
        }
    }
}

impl<T> BiasedRc<T> {
    #[inline]
    pub fn new(data: T) -> Self {
        // register_thread();
        let mut inner = RcBox::allocate(Self::build_new_meta());
        let inner = unsafe { inner.as_mut() };
        inner.data.write(data);
        Self::from_inner(unsafe { inner.assume_init() }.into())
    }

    pub fn new_branded(data: T) -> Self {
        register_thread();
        Self::new(data)
    }

    #[inline]
    pub fn new_uninit() -> BiasedRc<mem::MaybeUninit<T>> {
        let inner = RcBox::allocate(Self::build_new_meta());
        BiasedRc::from_inner(inner)
    }

    #[inline]
    pub fn new_zeroed() -> BiasedRc<mem::MaybeUninit<T>> {
        let mut inner = RcBox::allocate(Self::build_new_meta());
        unsafe { inner.as_mut() }.data = mem::MaybeUninit::zeroed();
        BiasedRc::from_inner(inner)
    }

    #[inline]
    pub fn pin(data: T) -> Pin<Self> {
        unsafe { Pin::new_unchecked(Self::new(data)) }
    }

    pub fn try_new(data: T) -> Result<Self, AllocError> {
        let mut inner = RcBox::try_allocate(Self::build_new_meta()).map_err(|_| AllocError)?;
        let inner = unsafe { inner.as_mut() };
        inner.data.write(data);
        Ok(Self::from_inner(unsafe { inner.assume_init() }.into()))
    }

    pub fn try_new_uninit() -> Result<BiasedRc<mem::MaybeUninit<T>>, AllocError> {
        let inner = RcBox::try_allocate(Self::build_new_meta()).map_err(|_| AllocError)?;
        Ok(BiasedRc::from_inner(inner.into()))
    }

    pub fn try_new_zeroed() -> Result<BiasedRc<mem::MaybeUninit<T>>, AllocError> {
        let mut inner = RcBox::try_allocate(Self::build_new_meta()).map_err(|_| AllocError)?;
        unsafe { inner.as_mut() }.data = mem::MaybeUninit::zeroed();
        Ok(BiasedRc::from_inner(inner))
    }

    pub fn try_unwrap(this: Self) -> Result<T, Self> {
        // let owner = this.meta().thread_id.load(Ordering::Relaxed);
        let owner = this.meta().owner();
        match owner {
            None => Self::try_unwrap_internal(this),
            Some(tid) if tid == ThreadId::current_thread() => {
                let local_count = this.meta().biased_count();

                if local_count == 1 {
                    Self::try_unwrap_internal_same_thread(this)
                } else {
                    Err(this)
                }
            }
            // Has an owner on a different thread. If that thread is gone
            // and this is the last reference, the value can still be taken.
            // Refusing would leave it to an ordinary drop, which for a long
            // list is a call deep for every cell.
            Some(_) => {
                if this.meta().shared.load(Ordering::Relaxed).get_counter() > 1
                    || !this.meta().merge_exited_owner_while_held()
                {
                    return Err(this);
                }
                Self::try_unwrap_internal(this)
            }
        }
    }

    fn try_unwrap_internal_same_thread(this: Self) -> Result<T, Self> {
        let meta = this.meta();
        let old = meta.shared.load(Ordering::Acquire);

        // A queued value is still on the owner's queue, which reads it when
        // it merges, so it can't be freed until then
        if old.get_counter() != 0 || old.is_queued() {
            Err(this)
        } else {
            let layout = Layout::for_value(this.get_box());
            let copy = unsafe { ptr::read(Self::as_ptr(&this)) };

            unsafe { RcBox::dealloc(this.ptr, layout) };

            mem::forget(this);

            Ok(copy)
        }
    }

    #[inline]
    fn try_unwrap_internal(this: Self) -> Result<T, Self> {
        let meta = this.meta();
        let mut new;
        let mut old;

        // loop {
        old = meta.shared.load(Ordering::Relaxed);
        new = old;

        // An owner id that is cleared before the merge shows is an owner in
        // the middle of merging, which goes on to write the shared count.
        // Only once that is done is the shared count the whole count.
        if !old.is_merged() {
            return Err(this);
        }

        old.set_counter(1);
        new.set_counter(0);

        // AcqRel, so the other threads' uses of the value happen before the
        // read below
        if meta
            .shared
            .compare_exchange(old, new, Ordering::AcqRel, Ordering::Relaxed)
            .is_err()
        {
            Err(this)
        } else {
            let layout = Layout::for_value(this.get_box());
            let copy = unsafe { ptr::read(Self::as_ptr(&this)) };
            unsafe { RcBox::dealloc(this.ptr, layout) };

            mem::forget(this);

            Ok(copy)
        }
    }
}

/// The `AllocError` error indicates an allocation failure when using `try_new()` etc.
///
/// Will become a type alias for [`std::alloc::AllocError`] once that is stabilized.
#[derive(Copy, Clone, PartialEq, Eq, Debug)]
pub struct AllocError;

impl fmt::Display for AllocError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("memory allocation failed")
    }
}

impl std::error::Error for AllocError {}

impl From<Infallible> for AllocError {
    fn from(_: Infallible) -> AllocError {
        unreachable!();
    }
}

impl<T: ?Sized> Deref for BiasedRc<T> {
    type Target = T;

    #[inline]
    fn deref(&self) -> &T {
        self.data()
    }
}

impl<T: ?Sized> Borrow<T> for BiasedRc<T> {
    #[inline]
    fn borrow(&self) -> &T {
        &**self
    }
}

impl<T: ?Sized> AsRef<T> for BiasedRc<T> {
    #[inline]
    fn as_ref(&self) -> &T {
        &**self
    }
}

impl<T: ?Sized> Clone for BiasedRc<T> {
    #[inline]
    fn clone(&self) -> Self {
        self.get_box().increment();
        Self::from_inner(self.ptr)
    }
}

impl<T: ?Sized + 'static> Drop for BiasedRc<T> {
    #[inline]
    fn drop(&mut self) {
        let action = self.meta().decrement_with(self.queue_for_owner());
        unsafe { self.finish_decrement(action) };
    }
}

// Propagate some useful traits implemented by the inner type

impl<T: Default> Default for BiasedRc<T> {
    #[inline]
    fn default() -> Self {
        Self::new(Default::default())
    }
}

impl<T: ?Sized + PartialEq> PartialEq<BiasedRc<T>> for BiasedRc<T> {
    #[inline]
    fn eq(&self, other: &BiasedRc<T>) -> bool {
        **self == **other
    }
}

impl<T: ?Sized + Eq> Eq for BiasedRc<T> {}

impl<T: ?Sized + Hash> Hash for BiasedRc<T> {
    #[inline]
    fn hash<H: Hasher>(&self, state: &mut H) {
        Self::data(self).hash(state);
    }
}

impl<T: ?Sized + PartialOrd> PartialOrd<BiasedRc<T>> for BiasedRc<T> {
    #[inline]
    fn partial_cmp(&self, other: &BiasedRc<T>) -> Option<cmp::Ordering> {
        (**self).partial_cmp(&**other)
    }
}

impl<T: ?Sized + Ord> Ord for BiasedRc<T> {
    #[inline]
    fn cmp(&self, other: &Self) -> cmp::Ordering {
        (**self).cmp(&**other)
    }
}

impl<T: ?Sized + fmt::Display> fmt::Display for BiasedRc<T> {
    #[inline]
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Display::fmt(&Self::data(self), f)
    }
}

impl<T: ?Sized + fmt::Debug> fmt::Debug for BiasedRc<T> {
    #[inline]
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&Self::data(self), f)
    }
}

impl<T: ?Sized> fmt::Pointer for BiasedRc<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Pointer::fmt(&Self::as_ptr(self), f)
    }
}

impl<T: ?Sized> Unpin for BiasedRc<T> {}

unsafe impl<T: ?Sized + Sync + Send> Send for BiasedRc<T> {}
unsafe impl<T: ?Sized + Sync + Send> Sync for BiasedRc<T> {}

impl<T> iter::FromIterator<T> for BiasedRc<[T]> {
    fn from_iter<I: iter::IntoIterator<Item = T>>(iter: I) -> Self {
        let vec: Vec<T> = iter.into_iter().collect();
        vec.into()
    }
}

impl<T> BiasedRc<[T]> {
    /// Creates a new reference-counted slice with uninitialized contents.
    #[inline]
    pub fn new_uninit_slice(len: usize) -> BiasedRc<[mem::MaybeUninit<T>]> {
        let inner = RcBox::allocate_slice(Self::build_new_meta(), len, false);
        BiasedRc::from_inner(inner.into())
    }

    /// Creates a new reference-counted slice with uninitialized contents, with the memory being
    /// filled with 0 bytes.
    #[inline]
    pub fn new_zeroed_slice(len: usize) -> BiasedRc<[mem::MaybeUninit<T>]> {
        let inner = RcBox::allocate_slice(Self::build_new_meta(), len, true);
        BiasedRc::from_inner(inner.into())
    }

    #[inline]
    unsafe fn copy_from_slice_unchecked(src: &[T]) -> Self {
        let len = src.len();
        let inner = RcBox::allocate_slice(Self::build_new_meta(), len, false);
        let dest = ptr::addr_of_mut!((*inner).data).cast();

        // Safety: The freshly allocated `RcBox` can't alias `src` and the payload can be fully
        // initialized by copying the slice memory. The copying is also safe as long as the safety
        // requirements for calling this are fulfilled.
        unsafe {
            src.as_ptr().copy_to_nonoverlapping(dest, src.len());
            BiasedRc::from_inner(inner.assume_init().into())
        }
    }
}

impl<T: Copy> BiasedRc<[T]> {
    #[inline]
    pub fn copy_from_slice(src: &[T]) -> Self {
        // Safety: `T` is `Copy`.
        unsafe { Self::copy_from_slice_unchecked(src) }
    }
}

#[must_use]
pub(crate) struct SliceBuilder<'a, T> {
    rcbox: &'a mut RcBox<[MaybeUninit<T>]>,
    n_elems: usize,
}

impl<'a, T> SliceBuilder<'a, T> {
    /// Constructs a new builder for a `RcBox<[T]>` with a slice length of `length`
    #[inline]
    pub fn new(meta: RcWord, length: usize) -> Self {
        let rcbox = RcBox::<T>::allocate_slice(meta, length, false);
        Self { rcbox, n_elems: 0 }
    }

    /// Fills the next free slot in the slice with `item`
    #[inline]
    pub fn append(&mut self, item: T) {
        self.rcbox.data[self.n_elems].write(item);
        self.n_elems += 1;
    }

    /// Consumes the builder and returns the initialized `RcBox<T>`
    ///
    /// The result is a mutable reference with arbitrary lifetime.
    ///
    /// # Panics
    /// Panics if the number of appended elements doesn't match the promised length.
    #[inline]
    pub fn finish(self) -> &'a mut RcBox<[T]> {
        assert_eq!(self.n_elems, self.rcbox.data.len());
        // Not mem::forget: moving self into it would retag the reference
        // and invalidate the pointer taken from it
        let mut this = ManuallyDrop::new(self);
        let rcbox: *mut RcBox<[MaybeUninit<T>]> = &mut *this.rcbox;
        unsafe { (*rcbox).assume_init() }
    }
}

impl<T> Drop for SliceBuilder<'_, T> {
    /// Drops the already cloned elements and deallocates the temporary `RcBox`
    ///
    /// Only reached if the builder wasn't consumed by `finish`, which should only happen in
    /// a panic unwind.
    #[cold]
    fn drop(&'_ mut self) {
        let slice = &mut self.rcbox.data[..self.n_elems];
        unsafe {
            let slice: &mut [T] = &mut *(slice as *mut [MaybeUninit<T>] as *mut [T]);
            drop_in_place(slice);
        }
        // MaybeUninit elements, so the layout can still be read from them
        let layout = Layout::for_value(&*self.rcbox);
        unsafe {
            RcBox::dealloc(self.rcbox.into(), layout);
        }
    }
}

impl<T> From<T> for BiasedRc<T> {
    #[inline]
    fn from(src: T) -> Self {
        Self::new(src)
    }
}

impl<T: Clone> From<&[T]> for BiasedRc<[T]> {
    #[inline]
    fn from(src: &[T]) -> Self {
        let mut builder = SliceBuilder::new(Self::build_new_meta(), src.len());
        for item in src {
            builder.append(Clone::clone(item));
        }
        Self::from_inner(builder.finish().into())
    }
}

impl<T> From<Vec<T>> for BiasedRc<[T]> {
    #[inline]
    fn from(mut src: Vec<T>) -> Self {
        unsafe {
            let result = BiasedRc::<_>::copy_from_slice_unchecked(&src[..]);

            // Set the length of `src`, so that the moved items are not dropped.
            src.set_len(0);

            result
        }
    }
}

impl From<&str> for BiasedRc<str> {
    #[inline]
    fn from(src: &str) -> Self {
        let bytes = BiasedRc::<_>::copy_from_slice(src.as_bytes());
        let inner = unsafe { (bytes.ptr.as_ptr() as *mut _ as *mut RcBox<str>).as_mut() }.unwrap();
        mem::forget(bytes);
        Self::from_inner(inner.into())
    }
}

impl From<String> for BiasedRc<str> {
    #[inline]
    fn from(src: String) -> Self {
        Self::from(&src[..])
    }
}

#[test]
fn does_this_work() {
    register_thread();
    let value = BiasedRc::new(10);
    println!("{}", value);
}

#[test]
fn test_drop_impl() {
    struct Foo {
        foo: usize,
    }
    impl Drop for Foo {
        fn drop(&mut self) {
            println!("Calling drop: {}", self.foo);
        }
    }
    let value = BiasedRc::new(Foo { foo: 10 });

    drop(value);
}

#[test]
fn test_clone_impl() {
    register_thread();
    struct Foo {
        foo: usize,
    }
    impl Drop for Foo {
        fn drop(&mut self) {
            println!("Calling drop: {}", self.foo);
        }
    }
    let value = BiasedRc::new(Foo { foo: 10 });
    let cloned = BiasedRc::clone(&value);

    drop(value);

    println!("Now we're done");

    drop(cloned);
}

#[test]
fn test_queue_impl() {
    register_thread();
    struct Foo {
        foo: String,
    }
    impl Drop for Foo {
        fn drop(&mut self) {
            println!("Calling drop: {}", self.foo);
        }
    }
    let value = BiasedRc::new(Foo {
        foo: "hello world".to_string(),
    });
    let cloned = BiasedRc::clone(&value);

    let thread = std::thread::spawn(move || {
        drop(cloned);

        // Run explicit merge:
        QueueHandle::run_explicit_merge();
    });

    thread.join().unwrap();

    QueueHandle::run_explicit_merge();
}

#[test]
fn test_try_unwrap_impl_same_thread() {
    #[derive(Debug)]
    struct Foo {
        foo: String,
    }
    impl Drop for Foo {
        fn drop(&mut self) {
            println!("Calling drop: {}", self.foo);
        }
    }
    let value = BiasedRc::new(Foo {
        foo: "hello world".to_string(),
    });
    let cloned = BiasedRc::clone(&value);

    let failed_unwrap = BiasedRc::try_unwrap(value).unwrap_err();

    drop(failed_unwrap);

    assert!(BiasedRc::try_unwrap(cloned).is_ok());

    // let thread = std::thread::spawn(move || {
    //     drop(cloned);

    //     // Run explicit merge:
    //     QueueHandle::run_explicit_merge();
    // });

    // thread.join().unwrap();

    // QueueHandle::run_explicit_merge();
}

#[test]
fn test_try_unwrap_impl_moved_thread() {
    #[derive(Debug)]
    struct Foo {
        foo: String,
    }
    impl Drop for Foo {
        fn drop(&mut self) {
            println!("Calling drop: {}", self.foo);
        }
    }
    let value = BiasedRc::new(Foo {
        foo: "hello world".to_string(),
    });
    let cloned = BiasedRc::clone(&value);

    let failed_unwrap = BiasedRc::try_unwrap(value).unwrap_err();

    drop(failed_unwrap);

    assert!(BiasedRc::try_unwrap(cloned).is_ok());

    // let thread = std::thread::spawn(move || {
    //     drop(cloned);

    //     // Run explicit merge:
    //     QueueHandle::run_explicit_merge();
    // });

    // thread.join().unwrap();

    // QueueHandle::run_explicit_merge();
}

#[test]
fn try_unwrap_data_race() {
    let a = BiasedRc::new(0);
    let b = a.clone();

    std::thread::spawn(move || {
        let _value = b;
    });

    std::thread::spawn(move || {
        BiasedRc::try_unwrap(a).unwrap();
    });
}

#[test]
fn try_unwrap_data_race_sleep() {
    // Exists to be exercised by Miri to check for data races.
    let a = BiasedRc::new(0);
    let b = a.clone();
    let t1 = std::thread::spawn(move || {
        let _value = *b;
    });
    let t2 = std::thread::spawn(move || {
        std::thread::sleep(std::time::Duration::from_millis(100));
        if let Ok(_) = BiasedRc::try_unwrap(a) {
            // u += 1;
        }
    });
    t1.join().unwrap();
    t2.join().unwrap();
}

#[test]
fn get_mut_data_race_sleep() {
    // Exists to be exercised by Miri to check for data races.
    let mut a = BiasedRc::new(0);
    let b = a.clone();
    let t1 = std::thread::spawn(move || {
        let _value = *b;
    });
    let t2 = std::thread::spawn(move || {
        std::thread::sleep(std::time::Duration::from_millis(100));
        if let Some(u) = BiasedRc::get_mut(&mut a) {
            *u += 1;
        }
    });
    t1.join().unwrap();
    t2.join().unwrap();
}

thread_local! {
    static DROP_COUNTER: Cell<usize> = Cell::new(0);
}

#[cfg(test)]
#[derive(Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
struct Test(u8);

#[cfg(test)]
impl Drop for Test {
    fn drop(&mut self) {
        DROP_COUNTER.with(|x| x.set(x.get() + 1));
    }
}
#[cfg(test)]
impl Default for Test {
    fn default() -> Self {
        Test(1)
    }
}

#[cfg(test)]
// Panicing clone to test cloning from slice error cases
impl Clone for Test {
    fn clone(&self) -> Self {
        if self.0 == 0 {
            panic!();
        }
        Self(self.0)
    }
}

#[test]
fn test_any() {
    let a = BiasedRc::<Test>::new(Test(42));
    let b: BiasedRc<dyn Any> = From::from(a.clone());
    let c: BiasedRc<dyn Any + Send + Sync> = From::from(a);

    assert!(b.clone().downcast::<usize>().is_err());
    assert!(c.clone().downcast::<usize>().is_err());
    let a = c.downcast::<Test>().unwrap();
    assert_eq!(a.0, 42);
    let b = b.downcast::<Test>().unwrap();
    assert_eq!(b.0, 42);
}

/*
From the paper:

Lastly, when a thread terminates, it processes the objects re-
maining in its QueuedObjects list, and de-registers itself from
the QueuedObjects structure. Theoretically, an object can out-
live its owner thread if its biased counter is positive, and has not
been queued in the QueuedObjects list when the owner thread
terminates. We handle this case as follows. When a non-owner
thread makes the shared counter of an object negative, it first
checks whether the object’s owner thread is alive by looking-up
the QueuedObjects structure — which implicitly records the live
threads. If the owner thread is not alive, the non-owner thread
merges the counters instead of queuing the object, and either deal-
locates the object or unbiases it
*/
#[test]
fn test_moving_across_threads() {
    let (sender, receiver) = std::sync::mpsc::channel::<BiasedRc<usize>>();

    let (send_finish, receive_finish) = std::sync::mpsc::channel::<()>();

    let start = std::thread::spawn(move || {
        // register_thread();
        let value = BiasedRc::new(0);
        sender.send(value.clone()).unwrap();
        receive_finish.recv().unwrap();

        let _ = value.clone();
        let _ = value.clone();

        drop(value);
    });

    let value = receiver.recv().unwrap();
    dbg!(value.get_box().rcword.biased_count());
    let meta = value.get_box().rcword.shared.load(Ordering::Relaxed);
    dbg!(meta.get_merged());
    dbg!(meta.get_queued());
    dbg!(meta.get_counter());

    // Okay, so now we're in the realm of a value which has escaped its
    // owner thread, but the value has not been enqueued. At this point
    // now it should be clear that the thread is dead, because we've marked it
    // as such?
    dbg!(value.get_box().rcword.owner() == Some(ThreadId::current_thread()));

    drop(value);

    send_finish.send(()).unwrap();

    // Value should be on the thread:
    let merged = QueueHandle::run_explicit_merge();
    start.join().unwrap();

    dbg!(merged);
}

#[test]
fn test_dropping_across_multiple_threads() {
    register_thread();
    let original_value = BiasedRc::new("value".to_string());

    let value_one = original_value.clone();
    let other_thread_1 = std::thread::spawn(move || {
        register_thread();
        let value = value_one;

        for _ in 0..1000 {
            let _ = value.clone();
        }

        drop(value);
    });

    let value_one = original_value.clone();
    let other_thread_2 = std::thread::spawn(move || {
        let value = value_one;

        for _ in 0..1000 {
            let _ = value.clone();
        }

        drop(value);
    });

    other_thread_1.join().unwrap();
    other_thread_2.join().unwrap();

    let mut values = Vec::new();

    for _ in 0..100 {
        values.push(original_value.clone());
    }

    drop(original_value);

    values.clear();

    QueueHandle::run_explicit_merge();
}

#[test]
fn static_values() {
    static ROOT: LazyLock<BiasedRc<String>> = LazyLock::new(|| BiasedRc::new("Hello".to_string()));
    register_thread();

    with_explicit_merge(|| {
        let mut foo = ROOT.clone();

        let new = BiasedRc::make_mut(&mut foo);
        *new = "foo".to_string();

        assert_eq!(foo.data(), "foo");
        assert_eq!(ROOT.data(), "Hello");

        drop(foo);
    });

    with_explicit_merge(|| {
        let mut foo = ROOT.clone();

        let new = BiasedRc::make_mut(&mut foo);
        *new = "foo".to_string();

        drop(foo);
    });

    with_explicit_merge(|| {
        register_thread();
        let mut foo = ROOT.clone();

        let new = BiasedRc::make_mut(&mut foo);
        *new = "foo".to_string();

        drop(foo);
    })
    .join()
    .unwrap();

    with_explicit_merge(|| {
        register_thread();
        let foo = ROOT.clone();
        drop(foo);
    })
    .join()
    .unwrap();

    let foo = ROOT.clone();
    drop(foo);

    // dbg!(ROOT.get_box().rcword.biased_counter.get());
    let meta = ROOT.get_box().rcword.shared.load(Ordering::Relaxed);
    dbg!(meta.get_merged());
    dbg!(meta.get_queued());
    dbg!(meta.get_counter());
}

#[test]
fn make_mut_test() {
    let foo = BiasedRc::new("foo".to_string());
    let mut copy = foo.clone();
    let new_thing = BiasedRc::make_mut(&mut copy);

    *new_thing = "hello".to_string();
}

// #[test]
// fn test_merging() {
//     let word = BiasedRc::new(10);
//     drop(word);
// }

/// How a [`PackedRc`] tears its elements down when the last reference goes.
///
/// The default drops each element where it sits. An owner that can't drop
/// recursively, because a deeply nested value would blow the stack, supplies its
/// own handler and moves the elements into a work list instead, the same way
/// im-lists does with its list drop handler.
pub trait PackedDropHandler<T> {
    /// Must drop or move out every element exactly once. The block is released
    /// by the caller afterwards.
    ///
    /// # Safety
    ///
    /// The elements are live and owned on entry, and must not be read after.
    unsafe fn drop_elements(elements: *mut T, len: usize);

    /// Called with the block when its last reference goes away. Returning
    /// true keeps the block: nothing is dropped and nothing is freed, and
    /// whoever owns the memory releases it with [`PackedRc::free_raw`] or
    /// hands it out again with [`PackedRc::revive`].
    ///
    /// # Safety
    ///
    /// `block` is the header pointer of a live allocation with no references.
    #[inline]
    unsafe fn keep_block(_block: *mut u8) -> bool {
        false
    }
}

/// Drops each element in place.
pub struct DefaultPackedDrop;

impl<T> PackedDropHandler<T> for DefaultPackedDrop {
    #[inline]
    unsafe fn drop_elements(elements: *mut T, len: usize) {
        for i in 0..len {
            unsafe { core::ptr::drop_in_place(elements.add(i)) };
        }
    }
}

/// A thin, reference counted allocation holding a header and an inline slice.
///
/// `BiasedRc<[T]>` is a fat pointer, so it can't be stored anywhere a value has
/// to stay pointer sized. This keeps the element count in the allocation and
/// hands back a one word handle. The elements sit directly after the header, so
/// reading one is a single load off the pointer, and a value plus its elements
/// is one allocation.
///
/// `H` is space in the header for whatever the owner wants to keep beside the
/// count, such as a type descriptor.
pub struct PackedRc<H: 'static, T: 'static, D: PackedDropHandler<T> + 'static = DefaultPackedDrop> {
    ptr: NonNull<PackedHeader<H>>,
    phantom: PhantomData<(H, T, D)>,
}

/// The header of a [`PackedRc`] allocation.
///
/// `rcword` must stay first. The biased protocol addresses it at offset zero,
/// and code that inlines the counter decrement (the JIT) relies on it.
#[repr(C)]
pub struct PackedHeader<H> {
    pub rcword: RcWord,
    pub len: u32,
    /// A word for the owner's use, in what would otherwise be padding before
    /// a pointer sized header. Starts at zero.
    pub aux: AtomicU32,
    pub header: H,
}

impl<H: 'static, T: 'static, D: PackedDropHandler<T> + 'static> PackedRc<H, T, D> {
    /// Where the header payload sits, relative to the pointer.
    ///
    /// Public because code that addresses the allocation directly, like the
    /// JIT, needs both offsets.
    #[inline]
    pub const fn header_offset() -> usize {
        core::mem::offset_of!(PackedHeader<H>, header)
    }

    /// Where the owner's spare word sits, relative to the pointer.
    #[inline]
    pub const fn aux_offset() -> usize {
        core::mem::offset_of!(PackedHeader<H>, aux)
    }

    /// Where the elements start, relative to the header pointer.
    #[inline]
    pub const fn data_offset() -> usize {
        let align = core::mem::align_of::<T>();
        let size = core::mem::size_of::<PackedHeader<H>>();

        // Round the header up to the element alignment
        (size + align - 1) & !(align - 1)
    }

    fn layout(len: usize) -> Layout {
        let size = Self::data_offset() + len * core::mem::size_of::<T>();
        let align = cmp::max(
            core::mem::align_of::<PackedHeader<H>>(),
            core::mem::align_of::<T>(),
        );

        Layout::from_size_align(size, align).expect("packed allocation layout overflowed")
    }

    /// Allocates a header and the elements the iterator yields, in one block.
    ///
    /// # Panics
    ///
    /// If the iterator yields fewer elements than its `len` said. Extra ones
    /// are left in the iterator.
    pub fn new(header: H, values: impl ExactSizeIterator<Item = T>) -> Self {
        // Frees the block, dropping the elements written so far and the
        // header, if the iterator panics or comes up short
        struct Partial<H, T> {
            block: *mut PackedHeader<H>,
            data: *mut T,
            written: usize,
            layout: Layout,
        }

        impl<H, T> Drop for Partial<H, T> {
            fn drop(&mut self) {
                unsafe {
                    for i in 0..self.written {
                        core::ptr::drop_in_place(self.data.add(i));
                    }
                    core::ptr::drop_in_place(core::ptr::addr_of_mut!((*self.block).header));
                    std::alloc::dealloc(self.block as *mut u8, self.layout);
                }
            }
        }

        // `len` is a safe trait method, so it only sizes the block: no more
        // than that is written, and fewer is caught below
        let len = values.len();
        assert!(len <= u32::MAX as usize, "packed allocation is too long");

        let layout = Self::layout(len);

        // Safety: the layout is non zero since the header alone occupies space,
        // and the allocation is fully initialized below before anything reads it.
        unsafe {
            let raw = std::alloc::alloc(layout) as *mut PackedHeader<H>;
            let Some(ptr) = NonNull::new(raw) else {
                std::alloc::handle_alloc_error(layout)
            };

            ptr.as_ptr().write(PackedHeader {
                rcword: RcWord::new(),
                len: len as u32,
                aux: AtomicU32::new(0),
                header,
            });

            let mut partial = Partial {
                block: ptr.as_ptr(),
                data: (ptr.as_ptr() as *mut u8).add(Self::data_offset()) as *mut T,
                written: 0,
                layout,
            };

            for value in values.take(len) {
                partial.data.add(partial.written).write(value);
                partial.written += 1;
            }

            assert_eq!(
                partial.written, len,
                "iterator yielded fewer elements than its len"
            );
            mem::forget(partial);

            Self {
                ptr,
                phantom: PhantomData,
            }
        }
    }

    #[inline]
    pub fn meta(&self) -> &RcWord {
        // Safety: the pointer is live for as long as this handle is
        unsafe { &self.ptr.as_ref().rcword }
    }

    #[inline]
    pub fn header(&self) -> &H {
        unsafe { &self.ptr.as_ref().header }
    }

    #[inline]
    pub fn len(&self) -> usize {
        unsafe { self.ptr.as_ref().len as usize }
    }

    #[inline]
    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    #[inline]
    pub fn as_ptr(&self) -> *const T {
        unsafe { (self.ptr.as_ptr() as *const u8).add(Self::data_offset()) as *const T }
    }

    #[inline]
    pub fn as_slice(&self) -> &[T] {
        unsafe { core::slice::from_raw_parts(self.as_ptr(), self.len()) }
    }

    /// The raw pointer the handle carries. Thin, so it fits in a pointer sized slot.
    #[inline]
    pub fn as_raw(&self) -> *const PackedHeader<H> {
        self.ptr.as_ptr()
    }

    /// The elements, read back from a raw header pointer.
    ///
    /// # Safety
    ///
    /// `ptr` must have come from [`Self::as_raw`] on a handle that is still live.
    #[inline]
    pub unsafe fn slice_from_raw<'a>(ptr: *const PackedHeader<H>) -> &'a [T] {
        let len = unsafe { (*ptr).len as usize };
        let data = unsafe { (ptr as *const u8).add(Self::data_offset()) as *const T };

        unsafe { core::slice::from_raw_parts(data, len) }
    }

    #[inline]
    pub fn ptr_eq(&self, other: &Self) -> bool {
        core::ptr::eq(self.ptr.as_ptr(), other.ptr.as_ptr())
    }

    /// A handle from a raw header pointer, without touching the count.
    ///
    /// # Safety
    ///
    /// `ptr` is a live block, and the caller owns one of its references.
    #[inline]
    pub unsafe fn from_raw(ptr: *const PackedHeader<H>) -> Self {
        Self {
            ptr: NonNull::new_unchecked(ptr as *mut PackedHeader<H>),
            phantom: PhantomData,
        }
    }

    /// Gives up the handle without lowering the count.
    #[inline]
    pub fn into_raw(self) -> *const PackedHeader<H> {
        let ptr = self.ptr.as_ptr();
        core::mem::forget(self);
        ptr
    }

    /// The first reference to a block that [`PackedDropHandler::keep_block`]
    /// kept. The calling thread becomes its owner.
    ///
    /// # Safety
    ///
    /// The block has no references, and its elements are initialized.
    #[inline]
    pub unsafe fn revive(ptr: *mut PackedHeader<H>) -> Self {
        core::ptr::addr_of_mut!((*ptr).rcword).write(RcWord::new());
        Self::from_raw(ptr)
    }

    /// Drops the header and elements of a kept block and frees it.
    ///
    /// # Safety
    ///
    /// The block has no references and nothing else points at it.
    pub unsafe fn free_raw(ptr: *mut PackedHeader<H>) {
        let len = (*ptr).len as usize;
        let data = (ptr as *mut u8).add(Self::data_offset()) as *mut T;

        D::drop_elements(data, len);

        core::ptr::drop_in_place(core::ptr::addr_of_mut!((*ptr).header));

        std::alloc::dealloc(ptr as *mut u8, Self::layout(len));
    }

    /// A mutable view of the elements, if this is the only live reference.
    ///
    /// Mirrors `Gc::get_mut`, callers that need to modify a shared value clone
    /// it instead.
    #[inline]
    pub fn get_mut(&mut self) -> Option<&mut [T]> {
        if self.meta().has_unique_ref() {
            let len = self.len();
            let data = unsafe { (self.ptr.as_ptr() as *mut u8).add(Self::data_offset()) as *mut T };

            Some(unsafe { core::slice::from_raw_parts_mut(data, len) })
        } else {
            None
        }
    }

    /// A fresh allocation with the same header and elements.
    ///
    /// The elements are cloned. `Clone` shares the block instead.
    pub fn deep_clone(&self) -> Self
    where
        H: Clone,
        T: Clone,
    {
        Self::new(self.header().clone(), self.as_slice().iter().cloned())
    }

    /// Applies the outcome of a decrement: nothing, or tearing the block down.
    ///
    /// # Safety
    ///
    /// `action` is the outcome of giving up this handle's reference.
    #[inline]
    unsafe fn apply(&mut self, action: DecrementAction) {
        if let DecrementAction::Deallocate = action {
            unsafe { self.drop_contents_and_dealloc() }
        }
    }

    /// Hands this handle, which holds no reference any more, to the owner's
    /// queue. See `RcWord::slow_decrement_with`.
    fn queue_for_owner(&self) -> impl FnOnce(ThreadId) {
        let ptr = self.ptr;
        move |owner| {
            QueueHandle::enqueue_merge(
                owner,
                Self {
                    ptr,
                    phantom: PhantomData,
                },
            )
        }
    }

    /// Finishes a decrement whose counter was already lowered elsewhere. The
    /// JIT lowers it inline and calls back in here.
    ///
    /// # Safety
    ///
    /// The caller owns this handle's reference, gives it up here, and never
    /// uses or drops the handle afterwards (forget it). The calling thread is
    /// the owner, and has already taken the biased count to zero for it.
    pub unsafe fn fast_decrement_post_ref_count_dec(&mut self) {
        let action = self.meta().fast_decrement_drop_impl();
        unsafe { self.apply(action) };
    }

    pub fn raw_slow_increment(&mut self) {
        self.meta().slow_increment();
    }

    /// Gives up this handle's reference the way a non-owning thread does.
    ///
    /// # Safety
    ///
    /// As for `fast_decrement_post_ref_count_dec`, except that the calling
    /// thread is not the owner.
    pub unsafe fn raw_slow_decrement(&mut self) {
        let action = self.meta().slow_decrement_with(self.queue_for_owner());
        unsafe { self.apply(action) };
    }

    /// Drops the header and every element, then releases the block.
    ///
    /// # Safety
    ///
    /// The caller must hold the last reference.
    unsafe fn drop_contents_and_dealloc(&mut self) {
        if D::keep_block(self.ptr.as_ptr() as *mut u8) {
            return;
        }

        let len = self.len();

        let data = (self.ptr.as_ptr() as *mut u8).add(Self::data_offset()) as *mut T;

        D::drop_elements(data, len);

        core::ptr::drop_in_place(core::ptr::addr_of_mut!((*self.ptr.as_ptr()).header));

        std::alloc::dealloc(self.ptr.as_ptr() as *mut u8, Self::layout(len));
    }
}

impl<H: 'static, T: 'static, D: PackedDropHandler<T> + 'static> Clone for PackedRc<H, T, D> {
    #[inline]
    fn clone(&self) -> Self {
        self.meta().increment();

        Self {
            ptr: self.ptr,
            phantom: PhantomData,
        }
    }
}

impl<H: 'static, T: 'static, D: PackedDropHandler<T> + 'static> Drop for PackedRc<H, T, D> {
    #[inline]
    fn drop(&mut self) {
        let action = self.meta().decrement_with(self.queue_for_owner());
        unsafe { self.apply(action) };
    }
}

impl<H: 'static, T: 'static, D: PackedDropHandler<T> + 'static> BiasedMerge for PackedRc<H, T, D> {
    fn meta_outer(&self) -> &RcWord {
        self.meta()
    }

    unsafe fn drop_contents_and_maybe_box_outer(&mut self) {
        unsafe { self.drop_contents_and_dealloc() }
    }
}

unsafe impl<H: Send + Sync + 'static, T: Send + Sync + 'static, D: PackedDropHandler<T> + 'static>
    Send for PackedRc<H, T, D>
{
}
unsafe impl<H: Send + Sync + 'static, T: Send + Sync + 'static, D: PackedDropHandler<T> + 'static>
    Sync for PackedRc<H, T, D>
{
}

#[cfg(test)]
mod packed_rc_tests {
    use super::*;
    use std::cell::Cell;
    use std::rc::Rc;

    #[derive(Debug, PartialEq, Clone)]
    struct Desc(u32);

    fn packed(desc: u32, values: &[u64]) -> PackedRc<Desc, u64> {
        PackedRc::new(Desc(desc), values.iter().copied())
    }

    #[test]
    fn handle_is_pointer_sized() {
        // A fat BiasedRc<[T]> would not fit where a value has to stay pointer
        // sized.
        assert_eq!(
            core::mem::size_of::<PackedRc<Desc, u64>>(),
            core::mem::size_of::<*const u8>()
        );
        assert_eq!(core::mem::size_of::<BiasedRc<[u64]>>(), 16);
    }

    #[test]
    fn rcword_sits_at_offset_zero() {
        // Code that inlines the counter decrement addresses the word directly
        assert_eq!(core::mem::offset_of!(PackedHeader<Desc>, rcword), 0);
    }

    #[test]
    fn header_and_elements_round_trip() {
        let p = packed(7, &[10, 20, 30, 40]);
        assert_eq!(p.header(), &Desc(7));
        assert_eq!(p.len(), 4);
        assert_eq!(p.as_slice(), &[10, 20, 30, 40]);
    }

    #[test]
    fn empty_is_allowed() {
        let p = packed(1, &[]);
        assert_eq!(p.len(), 0);
        assert!(p.is_empty());
        assert_eq!(p.as_slice(), &[] as &[u64]);
    }

    #[test]
    fn elements_are_one_load_after_the_header() {
        let p = packed(3, &[5, 6]);
        let base = p.as_raw() as usize;
        let first = p.as_ptr() as usize;
        assert_eq!(first - base, PackedRc::<Desc, u64>::data_offset());
        // and the elements are contiguous from there
        assert_eq!(unsafe { *p.as_ptr().add(1) }, 6);
    }

    #[test]
    fn clone_shares_the_allocation() {
        let a = packed(9, &[1, 2, 3]);
        let b = a.clone();
        assert!(a.ptr_eq(&b));
        assert_eq!(b.as_slice(), &[1, 2, 3]);
        drop(a);
        // still readable through the surviving handle
        assert_eq!(b.as_slice(), &[1, 2, 3]);
        assert_eq!(b.header(), &Desc(9));
    }

    // Counts its own drops so we can check every element is dropped once
    #[derive(Clone)]
    struct Tracked(Rc<Cell<usize>>);
    impl Drop for Tracked {
        fn drop(&mut self) {
            self.0.set(self.0.get() + 1);
        }
    }

    #[test]
    fn every_element_is_dropped_exactly_once() {
        let counter = Rc::new(Cell::new(0));

        {
            let values: Vec<Tracked> = (0..5).map(|_| Tracked(counter.clone())).collect();
            let p: PackedRc<Desc, Tracked> = PackedRc::new(Desc(0), values.into_iter());
            assert_eq!(p.len(), 5);
            assert_eq!(counter.get(), 0, "nothing dropped while live");
        }

        assert_eq!(counter.get(), 5, "each element dropped once");
    }

    #[test]
    fn clones_do_not_drop_early() {
        let counter = Rc::new(Cell::new(0));

        let values: Vec<Tracked> = (0..3).map(|_| Tracked(counter.clone())).collect();
        let a: PackedRc<Desc, Tracked> = PackedRc::new(Desc(0), values.into_iter());
        let b = a.clone();

        drop(a);
        assert_eq!(counter.get(), 0, "still held by the clone");

        drop(b);
        assert_eq!(counter.get(), 3);
    }

    // The header owns its contents too
    struct TrackedHeader(Rc<Cell<usize>>);
    impl Drop for TrackedHeader {
        fn drop(&mut self) {
            self.0.set(self.0.get() + 100);
        }
    }

    #[test]
    fn the_header_is_dropped_too() {
        let counter = Rc::new(Cell::new(0));
        {
            let _p: PackedRc<TrackedHeader, u64> =
                PackedRc::new(TrackedHeader(counter.clone()), [1u64, 2].into_iter());
        }
        assert_eq!(counter.get(), 100);
    }

    #[test]
    fn large_element_counts_are_contiguous() {
        let values: Vec<u64> = (0..1000).collect();
        let p: PackedRc<Desc, u64> = PackedRc::new(Desc(42), values.iter().copied());
        assert_eq!(p.len(), 1000);
        assert_eq!(p.as_slice(), values.as_slice());
        assert_eq!(p.header(), &Desc(42));
    }

    #[test]
    fn dropped_on_another_thread_is_handed_back() {
        // A handle released by a thread that does not own it goes through
        // enqueue_merge instead of freeing.
        let p = packed(11, &[1, 2, 3]);
        let kept = p.clone();

        std::thread::spawn(move || {
            assert_eq!(p.as_slice(), &[1, 2, 3]);
            drop(p);
        })
        .join()
        .unwrap();

        // The owning thread's copy is untouched
        assert_eq!(kept.as_slice(), &[1, 2, 3]);
        assert_eq!(kept.header(), &Desc(11));
    }

    // A handler that moves the elements out instead of dropping them in place,
    // which is what the iterative drop path needs.
    struct Collect;
    thread_local! {
        static COLLECTED: Cell<usize> = const { Cell::new(0) };
    }
    impl PackedDropHandler<Tracked> for Collect {
        unsafe fn drop_elements(elements: *mut Tracked, len: usize) {
            let mut taken = Vec::with_capacity(len);
            for i in 0..len {
                taken.push(unsafe { core::ptr::read(elements.add(i)) });
            }
            COLLECTED.with(|c| c.set(c.get() + taken.len()));
            // taken drops here, once each
        }
    }

    #[test]
    fn a_custom_drop_handler_receives_the_elements() {
        let counter = Rc::new(Cell::new(0));
        COLLECTED.with(|c| c.set(0));

        {
            let values: Vec<Tracked> = (0..4).map(|_| Tracked(counter.clone())).collect();
            let _p: PackedRc<Desc, Tracked, Collect> = PackedRc::new(Desc(1), values.into_iter());
        }

        assert_eq!(COLLECTED.with(|c| c.get()), 4, "handler saw every element");
        assert_eq!(counter.get(), 4, "and each was dropped exactly once");
    }

    #[test]
    fn get_mut_when_unique_and_not_when_shared() {
        let mut a = packed(1, &[1, 2, 3]);

        {
            let slice = a.get_mut().expect("unique handle should be mutable");
            slice[1] = 99;
        }
        assert_eq!(a.as_slice(), &[1, 99, 3]);

        let b = a.clone();
        assert!(
            a.get_mut().is_none(),
            "shared handle must not hand out &mut"
        );
        drop(b);
    }

    #[test]
    fn deep_clone_is_a_separate_block() {
        let a = packed(5, &[1, 2, 3]);
        let mut b = a.deep_clone();

        assert!(!a.ptr_eq(&b), "deep clone allocates its own block");
        assert_eq!(b.as_slice(), a.as_slice());
        assert_eq!(b.header(), a.header());

        b.get_mut().unwrap()[0] = 42;
        assert_eq!(b.as_slice(), &[42, 2, 3]);
        assert_eq!(a.as_slice(), &[1, 2, 3], "original is untouched");
    }

    #[test]
    fn deep_clone_drops_both_copies_exactly_once() {
        let counter = Rc::new(Cell::new(0));
        {
            let values: Vec<Tracked> = (0..3).map(|_| Tracked(counter.clone())).collect();
            let a: PackedRc<Desc, Tracked> = PackedRc::new(Desc(0), values.into_iter());
            let _b = a.deep_clone();
            assert_eq!(counter.get(), 0);
        }
        assert_eq!(counter.get(), 6, "three elements in each of two blocks");
    }
}

// A block whose memory belongs to something other than its handles: a heap
// that hands it out, takes it back when the last handle goes, and frees it
// or hands it out again when it sees fit. This is how mutable structs are
// kept.
#[cfg(test)]
mod kept_block_tests {
    use super::*;
    use core::sync::atomic::{AtomicUsize, Ordering};
    use std::cell::RefCell;

    static ELEMENTS_DROPPED: AtomicUsize = AtomicUsize::new(0);
    static HEADERS_DROPPED: AtomicUsize = AtomicUsize::new(0);

    // The tests share the counts above, so they take turns.
    static ONE_AT_A_TIME: std::sync::Mutex<()> = std::sync::Mutex::new(());

    struct Element(#[allow(dead_code)] u64);
    impl Drop for Element {
        fn drop(&mut self) {
            ELEMENTS_DROPPED.fetch_add(1, Ordering::SeqCst);
        }
    }

    struct Header(u64);
    impl Drop for Header {
        fn drop(&mut self) {
            HEADERS_DROPPED.fetch_add(1, Ordering::SeqCst);
        }
    }

    thread_local! {
        // Blocks this thread was asked whether to keep, in order.
        static KEPT: RefCell<Vec<usize>> = const { RefCell::new(Vec::new()) };
    }

    struct Keep;
    impl PackedDropHandler<Element> for Keep {
        unsafe fn drop_elements(elements: *mut Element, len: usize) {
            for i in 0..len {
                unsafe { core::ptr::drop_in_place(elements.add(i)) };
            }
        }

        unsafe fn keep_block(block: *mut u8) -> bool {
            KEPT.with(|kept| kept.borrow_mut().push(block as usize));
            true
        }
    }

    type Kept = PackedRc<Header, Element, Keep>;

    fn block(header: u64, len: u64) -> Kept {
        PackedRc::new(Header(header), (0..len as u32).map(|n| Element(n as u64)))
    }

    fn start() -> std::sync::MutexGuard<'static, ()> {
        let turn = ONE_AT_A_TIME.lock().unwrap_or_else(|e| e.into_inner());
        ELEMENTS_DROPPED.store(0, Ordering::SeqCst);
        HEADERS_DROPPED.store(0, Ordering::SeqCst);
        KEPT.with(|kept| kept.borrow_mut().clear());
        turn
    }

    fn kept() -> Vec<usize> {
        KEPT.with(|kept| kept.borrow().clone())
    }

    fn dropped() -> (usize, usize) {
        (
            ELEMENTS_DROPPED.load(Ordering::SeqCst),
            HEADERS_DROPPED.load(Ordering::SeqCst),
        )
    }

    #[test]
    fn the_last_handle_hands_the_block_over_whole() {
        let _turn = start();

        let handle = block(7, 3);
        let raw = handle.as_raw() as *mut PackedHeader<Header>;
        drop(handle);

        assert_eq!(kept(), vec![raw as usize]);
        assert_eq!(dropped(), (0, 0), "nothing in it was dropped");
        // And it can still be read, which a freed block could not.
        unsafe {
            assert_eq!((*raw).len, 3);
            assert_eq!((*raw).header.0, 7);
            Kept::free_raw(raw);
        }
        assert_eq!(dropped(), (3, 1));
    }

    #[test]
    fn handles_before_the_last_do_not_ask() {
        let _turn = start();

        let first = block(1, 2);
        let second = first.clone();
        let third = first.clone();
        let raw = first.as_raw() as *mut PackedHeader<Header>;

        drop(first);
        drop(third);
        assert!(kept().is_empty());
        drop(second);
        assert_eq!(kept(), vec![raw as usize]);

        unsafe { Kept::free_raw(raw) };
        assert_eq!(dropped(), (2, 1));
    }

    #[test]
    fn a_kept_block_can_be_handed_out_again() {
        let _turn = start();

        let handle = block(5, 4);
        let raw = handle.as_raw() as *mut PackedHeader<Header>;
        drop(handle);

        let again = unsafe { Kept::revive(raw) };
        assert_eq!(again.as_raw() as usize, raw as usize, "the same memory");
        assert_eq!(again.len(), 4);
        assert_eq!(again.header().0, 5);
        assert_eq!(again.meta().strong_count(), 1);
        assert_eq!(dropped(), (0, 0));

        // It counts handles again, and asks again when they are gone.
        let more = again.clone();
        drop(again);
        assert_eq!(kept().len(), 1);
        drop(more);
        assert_eq!(kept(), vec![raw as usize, raw as usize]);

        unsafe { Kept::free_raw(raw) };
        assert_eq!(dropped(), (4, 1));
    }

    #[test]
    fn an_empty_block_is_kept_and_freed_like_any_other() {
        let _turn = start();

        let handle = block(9, 0);
        let raw = handle.as_raw() as *mut PackedHeader<Header>;
        drop(handle);

        assert_eq!(kept(), vec![raw as usize]);
        unsafe { Kept::free_raw(raw) };
        assert_eq!(dropped(), (0, 1));
    }

    #[test]
    fn the_spare_word_starts_at_zero_and_is_the_owners_to_use() {
        let _turn = start();

        let handle = block(1, 2);
        let raw = handle.as_raw() as *mut PackedHeader<Header>;
        let aux = unsafe { &(*raw).aux };
        assert_eq!(aux.load(Ordering::SeqCst), 0);

        // It is where `aux_offset` says, which is what generated code uses.
        let by_offset = unsafe { (raw as *const u8).add(Kept::aux_offset()) as *const AtomicU32 };
        assert_eq!(by_offset, aux as *const AtomicU32);

        aux.store(41, Ordering::SeqCst);
        let other = handle.clone();
        aux.fetch_add(1, Ordering::SeqCst);
        drop(other);
        assert_eq!(
            aux.load(Ordering::SeqCst),
            42,
            "handles coming and going leave it alone"
        );

        // So does the block being kept and handed out again.
        drop(handle);
        let again = unsafe { Kept::revive(raw) };
        assert_eq!(unsafe { (*raw).aux.load(Ordering::SeqCst) }, 42);
        drop(again);

        unsafe { Kept::free_raw(raw) };
    }

    #[test]
    fn the_spare_word_fits_in_what_was_padding() {
        // The count is one word, the length half of the next, and the spare
        // word the other half, so a pointer sized header starts where it
        // did before there was a spare word.
        assert_eq!(core::mem::offset_of!(PackedHeader<u64>, rcword), 0);
        assert_eq!(core::mem::offset_of!(PackedHeader<u64>, len), 8);
        assert_eq!(PackedRc::<u64, u64>::aux_offset(), 12);
        assert_eq!(PackedRc::<u64, u64>::header_offset(), 16);
        assert_eq!(PackedRc::<u64, u64>::data_offset(), 24);
        // Sixteen byte elements, as values are, start on their alignment.
        assert_eq!(PackedRc::<u64, u128>::data_offset(), 32);
    }

    #[test]
    fn a_handle_dropped_on_another_thread_is_still_kept_once() {
        let _turn = start();

        let handle = block(3, 2);
        let raw = handle.as_raw() as usize;
        let elsewhere = handle.clone();

        // Not the owner, so its drop is only noted for the owner to take
        // off its own count later.
        std::thread::spawn(move || drop(elsewhere)).join().unwrap();
        assert!(kept().is_empty());

        // The owner still counts the handle it made for the other thread,
        // so its own going is not yet the last.
        drop(handle);
        assert!(kept().is_empty());
        assert_eq!(dropped(), (0, 0));

        // Until it settles up, on this thread, and is asked once.
        QueueHandle::run_explicit_merge();
        assert_eq!(kept(), vec![raw]);
        assert_eq!(dropped(), (0, 0));

        unsafe { Kept::free_raw(raw as *mut PackedHeader<Header>) };
        assert_eq!(dropped(), (2, 1));
    }
}

#[cfg(test)]
mod rcword_layout {
    use super::*;

    #[test]
    fn rcword_is_one_word() {
        assert_eq!(core::mem::size_of::<ThreadId>(), 4);
        assert_eq!(
            core::mem::size_of::<RcWord>(),
            8,
            "BRC keeps RcWord to one word"
        );
        assert_eq!(
            core::mem::size_of::<Option<ThreadId>>(),
            4,
            "niche keeps it loadable as one u32"
        );
        assert_eq!(BiasedRc::<[u8; 16]>::data_offset(), 8);
    }

    #[test]
    fn biased_packing_roundtrips() {
        let word = RcWord::new();
        let me = ThreadId::current_thread();
        assert_eq!(word.owner(), Some(me));
        assert_eq!(word.biased_count(), 1);

        for _ in 0..1000 {
            word.fast_increment();
        }
        // the count must not have disturbed the owner id
        assert_eq!(word.biased_count(), 1001);
        assert_eq!(word.owner(), Some(me));

        word.clear_owner();
        assert_eq!(word.owner(), None);
        assert_eq!(word.biased_count(), 1001, "unbias must not touch the count");
    }

    #[test]
    fn counter_saturation_spills_to_shared_instead_of_panicking() {
        let word = RcWord::new();
        let me = ThreadId::current_thread();

        // Fill the biased field, then keep going well past it.
        for _ in 0..MAX_BIASED_COUNT + 5_000 {
            word.fast_increment();
        }

        assert_eq!(word.biased_count(), MAX_BIASED_COUNT, "field saturated");
        assert_eq!(word.owner(), Some(me), "owner intact");
        assert!(
            word.shared.load(Ordering::Relaxed).get_counter() >= 5_000,
            "the overflow went to the shared counter"
        );
    }

    #[test]
    fn count_underflow_does_not_disturb_the_owner() {
        let word = RcWord::new();
        // Drive the count to zero and one past it, the way a stray decrement would.
        assert!(matches!(word.fast_decrement(), DecrementAction::Deallocate));
        word.set_biased_count(word.biased_count().wrapping_sub(1));
        assert!(
            word.biased_count() <= MAX_BIASED_COUNT,
            "count escaped its field"
        );
    }

    #[test]
    fn thread_ids_are_unique_among_live_threads() {
        use std::collections::HashSet;
        use std::sync::{Arc, Barrier, Mutex};

        let seen = Arc::new(Mutex::new(HashSet::new()));
        let barrier = Arc::new(Barrier::new(16));
        let handles: Vec<_> = (0..16)
            .map(|_| {
                let seen = seen.clone();
                let barrier = barrier.clone();
                std::thread::spawn(move || {
                    let id = ThreadId::current_thread();
                    assert!(seen.lock().unwrap().insert(id.0), "duplicate live id");
                    // Keep every thread alive at once
                    barrier.wait();
                })
            })
            .collect();
        for h in handles {
            h.join().unwrap();
        }
        assert_eq!(seen.lock().unwrap().len(), 16);
    }

    #[test]
    fn ids_are_recycled_across_sequential_threads() {
        // Without recycling every thread would consume a fresh id
        let before = NEXT_TID.load(Ordering::Relaxed);
        for _ in 0..iterations(4000, 100) {
            std::thread::spawn(|| {
                let _ = ThreadId::current_thread();
            })
            .join()
            .unwrap();
        }
        let consumed = NEXT_TID.load(Ordering::Relaxed) - before;
        assert!(consumed < 64, "ids not being recycled: consumed {consumed}");
    }

    #[test]
    fn ids_are_recycled_when_a_thread_local_holds_the_first_value() {
        // Made before the thread has an id, so it is destroyed after the id
        // goes back, and dropping what it holds needs an id again
        thread_local! {
            static HELD: core::cell::RefCell<Option<BiasedRc<Counted>>> =
                const { core::cell::RefCell::new(None) };
        }
        static DROPPED: AtomicU32 = AtomicU32::new(0);
        struct Counted;
        impl Drop for Counted {
            fn drop(&mut self) {
                DROPPED.fetch_add(1, Ordering::Relaxed);
            }
        }

        let before = NEXT_TID.load(Ordering::Relaxed);
        for _ in 0..iterations(4000, 100) {
            std::thread::spawn(|| {
                HELD.with(|held| *held.borrow_mut() = Some(BiasedRc::new(Counted)));
            })
            .join()
            .unwrap();
        }
        let consumed = NEXT_TID.load(Ordering::Relaxed) - before;
        assert!(consumed < 64, "ids not being recycled: consumed {consumed}");

        // With other tests running, a thread here can drop its value after
        // another test's thread took the recycled id. That thread inherits
        // the value, and merges it when it next merges or exits. A merge at
        // exit leaves the free to the next merge anywhere (`ORPHANS`), so
        // wait for that rather than expecting everything freed already.
        let deadline = std::time::Instant::now() + std::time::Duration::from_secs(30);
        while DROPPED.load(Ordering::Relaxed) != iterations(4000, 100) as u32
            && std::time::Instant::now() < deadline
        {
            QueueHandle::run_explicit_merge();
            std::thread::sleep(std::time::Duration::from_millis(5));
        }
        assert_eq!(
            DROPPED.load(Ordering::Relaxed),
            iterations(4000, 100) as u32,
            "every value is freed"
        );
    }
}

#[cfg(test)]
mod unsized_roundtrip {
    use super::*;

    #[test]
    fn slice_rc_roundtrips() {
        // Same size and alignment as DenseInstruction
        let values: Vec<u32> = (0..21u32).collect();
        let rc: BiasedRc<[u32]> = values.clone().into();
        assert_eq!(rc.len(), 21, "length survived the round trip");
        assert_eq!(&rc[..], &values[..], "contents survived the round trip");

        let c1 = rc.clone();
        let c2 = rc.clone();
        assert_eq!(&c1[..], &values[..]);
        drop(c1);
        assert_eq!(&c2[..], &values[..], "still alive after one drop");
        drop(c2);
        assert_eq!(&rc[..], &values[..], "still alive after both drops");
    }
}

#[cfg(test)]
mod align1_slice {
    use super::*;

    // Mirrors DenseInstruction: 4 bytes, align 1.
    #[derive(Clone, Copy, PartialEq, Debug)]
    #[repr(C)]
    struct DI {
        op: u8,
        payload: [u8; 3],
    }

    #[test]
    fn align1_slice_roundtrips() {
        assert_eq!(size_of::<DI>(), 4);
        assert_eq!(align_of::<DI>(), 1);

        for len in [0usize, 1, 2, 3, 5, 20, 21, 22, 23, 100, 257] {
            let values: Vec<DI> = (0..len)
                .map(|i| DI {
                    op: i as u8,
                    payload: [(i >> 8) as u8, 1, 2],
                })
                .collect();
            let rc: BiasedRc<[DI]> = values.clone().into();
            assert_eq!(rc.len(), len, "len wrong for {len}");
            assert_eq!(&rc[..], &values[..], "contents wrong for {len}");

            // and through the other construction path
            let rc2: BiasedRc<[DI]> = BiasedRc::from(&values[..]);
            assert_eq!(rc2.len(), len, "from_slice len wrong for {len}");
            assert_eq!(&rc2[..], &values[..], "from_slice contents wrong for {len}");

            // clone / drop cycle
            let c = rc.clone();
            drop(rc);
            assert_eq!(&c[..], &values[..], "survived a drop for {len}");
        }
    }
}

#[cfg(test)]
mod biased_word_layout {
    /// The owner id and the count share one 32-bit half-word, so widening
    /// either narrows the other. Deep recursion overflows a narrow count, so pin
    /// both fields here.
    #[test]
    fn id_and_count_do_not_overlap() {
        assert_eq!(
            super::BIASED_COUNTER_BITS,
            18,
            "counter width must not shrink"
        );
        assert_eq!(super::MAX_BIASED_COUNT, (1 << 18) - 1);
        assert_eq!(
            super::TID_MASK,
            (1 << super::COUNTER_SHIFT) - 1,
            "id fills everything below the count"
        );
        assert_eq!(core::mem::size_of::<super::RcWord>(), 8);
    }
}

#[cfg(test)]
mod counter_overflow {
    use super::*;

    /// BRC's invariant I1 says the true count is `biased + shared`. Once the
    /// biased field saturates, increments spill into the shared half-word, so
    /// the decrements that pair with them have to come back out of it.
    #[test]
    fn owner_thread_can_drop_everything_it_cloned_past_saturation() {
        let word = RcWord::new();
        let n = MAX_BIASED_COUNT + 5_000;

        for _ in 0..n {
            word.fast_increment();
        }
        assert_eq!(
            word.biased_count(),
            MAX_BIASED_COUNT,
            "biased field saturated"
        );
        // RcWord::new() starts at 1, so only MAX-1 of the increments fit in the
        // biased field and the remainder spill.
        assert_eq!(
            word.shared.load(Ordering::Relaxed).get_counter(),
            5_001,
            "the rest went to shared"
        );

        // RcWord::new() starts at 1, so `n` increments means n+1 references.
        // Drop them all. Only the last decrement may say Deallocate.
        let mut deallocs = 0;
        for i in 0..=n {
            match word.decrement() {
                DecrementAction::Deallocate => {
                    deallocs += 1;
                    assert_eq!(i, n, "freed with {} references still live", n - i);
                }
                _ => {}
            }
        }
        assert_eq!(deallocs, 1, "exactly one deallocate for n+1 references");
    }

    /// A recursive function's closure holds one reference per live frame on
    /// the owning thread, then releases them all. The object must stay owned
    /// so later count changes keep the fast path.
    #[test]
    fn deep_owner_burst_stays_owned() {
        let word = RcWord::new();
        let owner = word.owner();
        assert!(owner.is_some(), "owned on creation");

        for _ in 0..iterations(20_000, 500) {
            word.increment();
        }
        assert_eq!(
            word.shared.load(Ordering::Relaxed).get_counter(),
            0,
            "nothing spilled"
        );
        for _ in 0..iterations(20_000, 500) {
            assert!(matches!(word.decrement(), DecrementAction::DoNothing));
        }
        assert_eq!(word.owner(), owner, "still owned after the burst");
    }

    /// One value cloned from many threads at once. The owning thread takes the
    /// biased path and saturates it, every other thread goes through the shared
    /// half-word.
    #[test]
    fn many_threads_cloning_one_value_do_not_panic() {
        let rc: BiasedRc<u64> = BiasedRc::new(99);
        let threads = 8;
        let per_thread = 20_000;

        std::thread::scope(|s| {
            for _ in 0..threads {
                let rc = rc.clone();
                s.spawn(move || {
                    let mut held = Vec::with_capacity(per_thread);
                    for _ in 0..per_thread {
                        held.push(rc.clone());
                    }
                    for c in &held {
                        assert_eq!(**c, 99);
                    }
                    drop(held);
                });
            }
        });

        assert_eq!(*rc, 99, "value survived the traffic");
    }

    /// The owning thread alone, holding far more live clones than the biased
    /// field can count.
    #[test]
    fn one_thread_holding_more_clones_than_the_biased_field_can_count() {
        let rc: BiasedRc<u64> = BiasedRc::new(7);
        let n = (MAX_BIASED_COUNT as usize) + 20_000;

        let held: Vec<_> = (0..n).map(|_| rc.clone()).collect();
        assert_eq!(**held.last().unwrap(), 7);
        drop(held);
        assert_eq!(*rc, 7, "still alive with one reference left");
    }

    /// Seeds the shared counter directly instead of counting up to it.
    fn seed_shared(word: &RcWord, value: i32) {
        loop {
            let old = word.shared.load(Ordering::Relaxed);
            let mut new = old;
            new.set_counter(value);
            if word
                .shared
                .compare_exchange(old, new, Ordering::AcqRel, Ordering::Relaxed)
                .is_ok()
            {
                return;
            }
        }
    }

    /// At the ceiling the count pins instead of panicking or wrapping.
    #[test]
    fn shared_counter_saturates_rather_than_overflowing() {
        let word = RcWord::new();
        seed_shared(&word, MAX_SHARED_COUNT - 1);

        word.slow_increment();
        assert_eq!(
            word.shared.load(Ordering::Relaxed).get_counter(),
            MAX_SHARED_COUNT,
            "reaches the ceiling"
        );

        for _ in 0..1_000 {
            word.slow_increment();
        }
        assert_eq!(
            word.shared.load(Ordering::Relaxed).get_counter(),
            MAX_SHARED_COUNT,
            "and stays there instead of wrapping"
        );
    }

    /// A saturated count must never fall back to zero, or the object is freed
    /// while it is still referenced.
    #[test]
    fn a_saturated_count_never_deallocates() {
        let word = RcWord::new();
        seed_shared(&word, MAX_SHARED_COUNT);
        word.shared.set_flag_merged(true);

        for _ in 0..iterations(100_000, 1_000) {
            assert!(
                !matches!(word.slow_decrement(), DecrementAction::Deallocate),
                "a saturated object must never be freed"
            );
        }
        assert_eq!(
            word.shared.load(Ordering::Relaxed).get_counter(),
            MAX_SHARED_COUNT,
            "count stays pinned"
        );
    }

    /// BRC lets the shared count go negative when non-owning threads drop
    /// references the owner created, so the floor saturates like the ceiling.
    #[test]
    fn shared_counter_saturates_at_the_floor_too() {
        let word = RcWord::new();
        seed_shared(&word, MIN_SHARED_COUNT + 1);

        for _ in 0..1_000 {
            word.slow_decrement();
        }
        assert_eq!(
            word.shared.load(Ordering::Relaxed).get_counter(),
            MIN_SHARED_COUNT,
            "pins at the floor rather than wrapping positive"
        );
    }

    /// ExplicitMerge folds the whole biased count in at once, so it can jump
    /// past the ceiling instead of walking up to it. `set_value`'s clamp
    /// catches that.
    #[test]
    fn a_merge_that_jumps_the_ceiling_clamps() {
        let mut p = Packed(0);
        p.set_counter(MAX_SHARED_COUNT - 10);
        p.update_counter(|x| x + 5_000);
        assert_eq!(
            p.get_counter(),
            MAX_SHARED_COUNT,
            "a merge past the ceiling pins instead of wrapping negative"
        );

        let mut q = Packed(0);
        q.set_counter(MIN_SHARED_COUNT + 10);
        q.update_counter(|x| x - 5_000);
        assert_eq!(
            q.get_counter(),
            MIN_SHARED_COUNT,
            "and the same at the floor"
        );
    }

    /// Saturation must not disturb ordinary traffic just below the ceiling.
    #[test]
    fn counts_below_the_ceiling_are_exact() {
        let word = RcWord::new();
        seed_shared(&word, MAX_SHARED_COUNT - 10);

        for _ in 0..5 {
            word.slow_increment();
        }
        assert_eq!(
            word.shared.load(Ordering::Relaxed).get_counter(),
            MAX_SHARED_COUNT - 5
        );
        for _ in 0..5 {
            word.slow_decrement();
        }
        assert_eq!(
            word.shared.load(Ordering::Relaxed).get_counter(),
            MAX_SHARED_COUNT - 10,
            "exact both ways while there is headroom"
        );
    }
}

#[cfg(test)]
mod cross_thread_tests {
    use super::*;
    use std::sync::atomic::AtomicUsize;
    use std::sync::{Arc, Mutex};

    struct Canary<'a>(&'a AtomicUsize);

    impl Drop for Canary<'_> {
        fn drop(&mut self) {
            self.0.fetch_add(1, Ordering::SeqCst);
        }
    }

    // A value whose owner let go of it while another thread still holds a
    // reference: made on one thread, copied on this one, then dropped by the
    // thread that made it.
    fn unowned(drops: &'static AtomicUsize) -> BiasedRc<Canary<'static>> {
        let slot = Arc::new(Mutex::new(None));
        let (made, wait_made) = std::sync::mpsc::channel();
        let (copied, wait_copied) = std::sync::mpsc::channel();

        let theirs = slot.clone();
        let owner = with_explicit_merge(move || {
            *theirs.lock().unwrap() = Some(BiasedRc::new(Canary(drops)));
            made.send(()).unwrap();
            wait_copied.recv().unwrap();
            drop(theirs.lock().unwrap().take());
        });

        wait_made.recv().unwrap();
        let mine: BiasedRc<Canary<'static>> = slot.lock().unwrap().as_ref().unwrap().clone();
        copied.send(()).unwrap();
        owner.join().unwrap();

        assert!(mine.meta().owner().is_none());
        mine
    }

    #[test]
    fn get_mut_leaves_the_count_of_an_unowned_value_alone() {
        static DROPS: AtomicUsize = AtomicUsize::new(0);

        let mut only = unowned(&DROPS);
        assert!(BiasedRc::get_mut(&mut only).is_some());

        // The handle is still a reference. A copy coming and going must not
        // take the value with it.
        let copy = only.clone();
        drop(copy);
        assert_eq!(DROPS.load(Ordering::SeqCst), 0);

        drop(only);
        assert_eq!(DROPS.load(Ordering::SeqCst), 1);
    }

    #[test]
    fn get_mut_refuses_an_unowned_value_with_two_references() {
        static DROPS: AtomicUsize = AtomicUsize::new(0);

        let mut first = unowned(&DROPS);
        let second = first.clone();
        assert!(BiasedRc::get_mut(&mut first).is_none());

        drop(second);
        assert!(BiasedRc::get_mut(&mut first).is_some());
        drop(first);
        assert_eq!(DROPS.load(Ordering::SeqCst), 1);
    }

    // One thread keeps replacing the value in a slot while another copies
    // what is there, asks whether its copy is the only reference, and drops
    // it. Every value has to be dropped exactly once.
    #[test]
    fn values_handed_between_threads_are_dropped_once() {
        static DROPS: AtomicUsize = AtomicUsize::new(0);
        const ROUNDS: usize = iterations(200_000, 500);

        let slot = Arc::new(Mutex::new(Some(BiasedRc::new(Canary(&DROPS)))));

        let theirs = slot.clone();
        let writer = with_explicit_merge(move || {
            for _ in 0..ROUNDS {
                let fresh = BiasedRc::new(Canary(&DROPS));
                let old = theirs.lock().unwrap().replace(fresh);
                drop(old);
                QueueHandle::run_explicit_merge();
            }
        });

        for _ in 0..ROUNDS {
            let mut copy = slot.lock().unwrap().as_ref().unwrap().clone();
            let _ = BiasedRc::get_mut(&mut copy);
            let again = copy.clone();
            drop(copy);
            drop(again);
        }

        writer.join().unwrap();
        drop(slot.lock().unwrap().take());
        QueueHandle::run_explicit_merge();

        // The value the writer left behind is dropped here, unless a thread
        // of another test picked up the writer's id in the meantime, in which
        // case that thread drops it when it next merges.
        let drops = DROPS.load(Ordering::SeqCst);
        assert!(drops == ROUNDS + 1 || drops == ROUNDS, "{drops}");
    }
}

#[cfg(test)]
mod cross_thread_unwrap_tests {
    use super::*;
    use std::sync::atomic::AtomicUsize;
    use std::sync::{Arc, Mutex};

    struct Canary(&'static AtomicUsize);

    impl Drop for Canary {
        fn drop(&mut self) {
            self.0.fetch_add(1, Ordering::SeqCst);
        }
    }

    // As `values_handed_between_threads_are_dropped_once`, with the reader
    // trying to take the value out of its copy, the way a list cell takes the
    // next cell out when it is torn down.
    #[test]
    fn values_unwrapped_on_another_thread_are_dropped_once() {
        static DROPS: AtomicUsize = AtomicUsize::new(0);
        const ROUNDS: usize = iterations(200_000, 500);

        let slot = Arc::new(Mutex::new(Some(BiasedRc::new(Canary(&DROPS)))));

        let theirs = slot.clone();
        let writer = with_explicit_merge(move || {
            for _ in 0..ROUNDS {
                let fresh = BiasedRc::new(Canary(&DROPS));
                let old = theirs.lock().unwrap().replace(fresh);
                drop(old);
                QueueHandle::run_explicit_merge();
            }
        });

        for _ in 0..ROUNDS {
            let copy = slot.lock().unwrap().as_ref().unwrap().clone();
            match BiasedRc::try_unwrap(copy) {
                Ok(value) => drop(value),
                Err(copy) => drop(copy),
            }
        }

        writer.join().unwrap();
        drop(slot.lock().unwrap().take());
        QueueHandle::run_explicit_merge();

        // The value the writer left behind is dropped here, unless a thread
        // of another test picked up the writer's id in the meantime, in which
        // case that thread drops it when it next merges.
        let drops = DROPS.load(Ordering::SeqCst);
        assert!(drops == ROUNDS + 1 || drops == ROUNDS, "{drops}");
    }
}

#[test]
fn a_value_whose_owner_exited_can_be_taken_by_its_last_holder() {
    // A thread started by another test may be given the id of the one that
    // exited, and then the value has a running owner again. So this only
    // has to work once.
    let taken = (0..200).any(|_| {
        let made_elsewhere = std::thread::spawn(|| BiasedRc::new(5)).join().unwrap();
        BiasedRc::try_unwrap(made_elsewhere).ok() == Some(5)
    });
    assert!(taken);

    // Never while something else holds it
    for _ in 0..200 {
        let (first, second) = std::thread::spawn(|| {
            let first = BiasedRc::new(5);
            let second = first.clone();
            (first, second)
        })
        .join()
        .unwrap();
        let first = BiasedRc::try_unwrap(first).unwrap_err();
        assert_eq!(*second, 5);
        drop(first);
        drop(second);
    }
}

#[test]
fn a_chain_whose_owner_exited_is_dropped_without_recursing() {
    // Dropped link by link, the way a list drops its cells
    struct Link(Option<BiasedRc<Link>>);
    impl Drop for Link {
        fn drop(&mut self) {
            let mut next = self.0.take();
            while let Some(link) = next {
                match BiasedRc::try_unwrap(link) {
                    Ok(mut link) => next = link.0.take(),
                    Err(_) => return,
                }
            }
        }
    }

    let chain = std::thread::spawn(|| {
        let mut chain = Link(None);
        for _ in 0..iterations(2_000_000, 2_000) {
            chain = Link(Some(BiasedRc::new(chain)));
        }
        chain
    })
    .join()
    .unwrap();

    // On a small stack, so that a call for each link would overflow it
    std::thread::Builder::new()
        .stack_size(256 * 1024)
        .spawn(move || drop(chain))
        .unwrap()
        .join()
        .unwrap();
}
