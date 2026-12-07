//! Memory budgets: a global allocator that charges what code allocates to
//! the budget current on its thread. See STEEL_ALLOCATOR_PLAN.md.
//!
//! The embedder installs [`Dispatch`] once:
//!
//! ```ignore
//! #[global_allocator]
//! static ALLOC: steel_alloc::Dispatch = steel_alloc::Dispatch::system();
//! ```
//!
//! Every block still comes from the one real allocator; a [`Budget`] only
//! decides who is charged for it. Each block starts with a small prefix
//! naming the budget it was charged to, so frees credit that budget from any
//! thread, also after its scope ended. A budget stays registered until its
//! last block is freed.
//!
//! Limits are soft: allocation never fails. Going over calls the budget's
//! [`Budget::on_exceeded`] hook, and the code running under it is expected
//! to stop at its next safepoint. [`try_reserve`] checks before an
//! allocation whose size comes from input.
//!
//! Threads inside a scope take budget [`CHUNK`] bytes at a time, so counts
//! read from another thread can be off by up to two chunks per thread inside
//! the scope.

use core::alloc::{GlobalAlloc, Layout};
use core::cell::Cell;
use core::marker::PhantomData;
use core::sync::atomic::{AtomicBool, AtomicU32, AtomicU64, AtomicUsize, Ordering};
use std::alloc::System;
use std::sync::Mutex;

/// Budget a thread takes at a time
pub const CHUNK: usize = 64 << 10;

// Budgets registered at once, at most
const SLOTS: usize = 1 << 14;

// The prefix's last 8 bytes: this in the top 16 bits, then the profiling bits
// and tag (see `profile`), and the owner in the low half
const MAGIC: u64 = 0x57ee << 48;
const MAGIC_MASK: u64 = 0xffff << 48;

const NO_LIMIT: usize = usize::MAX;

// A slot is released once it has no handles and nothing charged. Threads
// inside the scope hold credit they took from `charged` and give it back
// when they leave. With no handles no thread is inside the scope (an
// `Entered` borrows a handle), so `charged` is exactly the live blocks by
// then, and only goes down.
struct Slot {
    handles: AtomicUsize,
    // Live blocks plus the credit threads inside the scope hold
    charged: AtomicUsize,
    peak: AtomicUsize,
    limit: AtomicUsize,
    // A generation, counted up by each registration, over the status bits
    state: AtomicU64,
    // The next free slot, when this one is free
    next_free: AtomicU32,
    // `fn(usize)` called when an allocation leaves it over its limit, and
    // its argument
    exceeded: AtomicUsize,
    context: AtomicUsize,
}

const FREE_SLOT: u64 = 0;
const IN_USE: u64 = 1;
const STATUS: u64 = 3;

impl Slot {
    const fn new() -> Slot {
        Slot {
            handles: AtomicUsize::new(0),
            charged: AtomicUsize::new(0),
            peak: AtomicUsize::new(0),
            limit: AtomicUsize::new(NO_LIMIT),
            state: AtomicU64::new(FREE_SLOT),
            next_free: AtomicU32::new(0),
            exceeded: AtomicUsize::new(0),
            context: AtomicUsize::new(0),
        }
    }

    #[inline]
    fn add(&self, bytes: usize) {
        let now = self.charged.fetch_add(bytes, Ordering::SeqCst) + bytes;
        self.peak.fetch_max(now, Ordering::Relaxed);
        if now > self.limit.load(Ordering::Relaxed) {
            self.notify();
        }
    }

    #[cold]
    fn notify(&self) {
        let hook = self.exceeded.load(Ordering::Acquire);
        if hook != 0 {
            let hook: fn(usize) = unsafe { core::mem::transmute(hook) };
            let context = self.context.load(Ordering::Relaxed);
            unscoped(|| hook(context));
        }
    }
}

// Slot 0 is no budget and never used
static REGISTRY: [Slot; SLOTS] = [const { Slot::new() }; SLOTS];
// The first never used slot
static NEXT: AtomicU32 = AtomicU32::new(1);
// Head of the free slots, linked through `next_free`; 0 is none
static FREE: Mutex<u32> = Mutex::new(0);

static INSTALLED: AtomicBool = AtomicBool::new(false);

thread_local! {
    // The current budget's slot; 0 is none. Const thread locals with no
    // destructor, so they can be read at any point, thread exit included.
    static CURRENT: Cell<u32> = const { Cell::new(0) };
    // Bytes taken from the current budget and not used yet
    static CREDIT: Cell<usize> = const { Cell::new(0) };
}

// Charges `bytes` to the current budget `id`
#[inline]
fn charge_here(id: u32, bytes: usize) {
    let credit = CREDIT.get();
    if credit >= bytes {
        CREDIT.set(credit - bytes);
    } else {
        take(id, bytes - credit);
    }
}

#[cold]
fn take(id: u32, missing: usize) {
    REGISTRY[id as usize].add(missing + CHUNK);
    CREDIT.set(CHUNK);
}

// Credits `bytes` to the current budget `id`
#[inline]
fn credit_here(id: u32, bytes: usize) {
    let credit = CREDIT.get() + bytes;
    if credit > 2 * CHUNK {
        REGISTRY[id as usize]
            .charged
            .fetch_sub(credit - CHUNK, Ordering::SeqCst);
        CREDIT.set(CHUNK);
    } else {
        CREDIT.set(credit);
    }
}

// Credits `bytes` of a freed block to `id`, which isn't current here
fn freed_elsewhere(id: u32, bytes: usize) {
    if REGISTRY[id as usize].charged.fetch_sub(bytes, Ordering::SeqCst) == bytes {
        release_if_unused(id);
    }
}

// Releases the slot if it has no handles and nothing charged. Both the last
// free and the last handle drop check, after their own SeqCst decrement, so
// at least one of them sees both at zero; `state` picks one, and its
// generation keeps a late caller from releasing the slot's next budget.
fn release_if_unused(id: u32) {
    let slot = &REGISTRY[id as usize];
    let state = slot.state.load(Ordering::SeqCst);
    if state & STATUS != IN_USE
        || slot.handles.load(Ordering::SeqCst) != 0
        || slot.charged.load(Ordering::SeqCst) != 0
    {
        return;
    }
    if slot
        .state
        .compare_exchange(state, state & !STATUS, Ordering::SeqCst, Ordering::SeqCst)
        .is_err()
    {
        return;
    }
    slot.exceeded.store(0, Ordering::Relaxed);
    let mut free = FREE.lock().unwrap_or_else(|e| e.into_inner());
    slot.next_free.store(*free, Ordering::Relaxed);
    *free = id;
}

// Blocks aligned to 8 or less need only the owner word in front
#[inline]
fn prefix(align: usize) -> usize {
    align.max(8)
}

#[inline]
unsafe fn write_header(base: *mut u8, prefix: usize, word: u64) -> *mut u8 {
    let ptr = base.add(prefix);
    (ptr.sub(8) as *mut u64).write(MAGIC | word);
    ptr
}

// The owner in the low half, the profiling bits above it
#[inline]
unsafe fn header(ptr: *mut u8) -> u64 {
    let word = (ptr.sub(8) as *const u64).read();
    debug_assert_eq!(word & MAGIC_MASK, MAGIC, "block not from steel_alloc::Dispatch");
    word & !MAGIC_MASK
}

/// The global allocator. Install it with `#[global_allocator]`; until then
/// no budget can be made.
pub struct Dispatch<A: GlobalAlloc = System> {
    inner: A,
}

impl Dispatch<System> {
    pub const fn system() -> Self {
        Dispatch { inner: System }
    }
}

impl<A: GlobalAlloc> Dispatch<A> {
    /// Allocates from `inner`
    pub const fn new(inner: A) -> Self {
        Dispatch { inner }
    }

    #[inline]
    unsafe fn allocate(&self, layout: Layout, zeroed: bool) -> *mut u8 {
        if !INSTALLED.load(Ordering::Relaxed) {
            INSTALLED.store(true, Ordering::Relaxed);
        }
        let prefix = prefix(layout.align());
        let Some(size) = layout.size().checked_add(prefix) else {
            return core::ptr::null_mut();
        };
        let full = Layout::from_size_align_unchecked(size, layout.align());
        let base = if zeroed {
            self.inner.alloc_zeroed(full)
        } else {
            self.inner.alloc(full)
        };
        if base.is_null() {
            return base;
        }
        let id = CURRENT.get();
        if id != 0 {
            charge_here(id, size);
            #[cfg(feature = "trace")]
            trace::call(base as usize + prefix, size, id, true);
        }
        #[cfg(feature = "profile")]
        let bits = if profile::RUNNING.load(Ordering::Relaxed) {
            profile::made(size)
        } else {
            0
        };
        #[cfg(not(feature = "profile"))]
        let bits = 0;
        let ptr = write_header(base, prefix, bits | id as u64);
        #[cfg(feature = "profile")]
        if bits & profile::SAMPLED != 0 {
            profile::sampled(ptr as usize, size, bits);
        }
        ptr
    }
}

unsafe impl<A: GlobalAlloc> GlobalAlloc for Dispatch<A> {
    #[inline]
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        self.allocate(layout, false)
    }

    #[inline]
    unsafe fn alloc_zeroed(&self, layout: Layout) -> *mut u8 {
        self.allocate(layout, true)
    }

    #[inline]
    unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
        let prefix = prefix(layout.align());
        let size = layout.size() + prefix;
        let word = header(ptr);
        let id = word as u32;
        self.inner.dealloc(
            ptr.sub(prefix),
            Layout::from_size_align_unchecked(size, layout.align()),
        );
        #[cfg(feature = "profile")]
        if word & profile::PROFILED != 0 {
            profile::freed(ptr as usize, size, word);
        }
        #[cfg(feature = "trace")]
        if id != 0 {
            trace::call(ptr as usize, size, id, false);
        }
        if id == 0 {
        } else if id == CURRENT.get() {
            credit_here(id, size);
        } else {
            freed_elsewhere(id, size);
        }
    }

    #[inline]
    unsafe fn realloc(&self, ptr: *mut u8, layout: Layout, new_size: usize) -> *mut u8 {
        let prefix = prefix(layout.align());
        let size = layout.size() + prefix;
        let Some(new_full) = new_size.checked_add(prefix) else {
            return core::ptr::null_mut();
        };
        let word = header(ptr);
        let id = word as u32;
        let new = self.inner.realloc(
            ptr.sub(prefix),
            Layout::from_size_align_unchecked(size, layout.align()),
            new_full,
        );
        if new.is_null() {
            return new;
        }
        #[cfg(feature = "trace")]
        if id != 0 {
            trace::call(ptr as usize, size, id, false);
            trace::call(new as usize + prefix, new_full, id, true);
        }
        #[cfg(feature = "profile")]
        if word & profile::PROFILED != 0 {
            profile::moved(ptr as usize, new as usize + prefix, size, new_full, word);
        }
        // Stays charged to its owner, whatever is current
        if id != 0 {
            let here = id == CURRENT.get();
            if new_full > size {
                if here {
                    charge_here(id, new_full - size);
                } else {
                    REGISTRY[id as usize].add(new_full - size);
                }
            } else if here {
                credit_here(id, size - new_full);
            } else {
                // The block is alive, so this can't release it
                REGISTRY[id as usize]
                    .charged
                    .fetch_sub(size - new_full, Ordering::SeqCst);
            }
        }
        new.add(prefix)
    }
}

/// Whether [`Dispatch`] is the global allocator (it has handled a call)
pub fn installed() -> bool {
    INSTALLED.load(Ordering::Relaxed)
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BudgetError {
    /// [`Dispatch`] isn't the global allocator
    NotInstalled,
    /// Too many budgets registered at once
    Full,
}

impl core::fmt::Display for BudgetError {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        match self {
            BudgetError::NotInstalled => {
                write!(f, "steel_alloc::Dispatch is not the global allocator")
            }
            BudgetError::Full => write!(f, "too many memory budgets registered"),
        }
    }
}

impl std::error::Error for BudgetError {}

/// A memory budget, and a handle on it. It stays registered while a handle
/// or a block charged to it is alive.
pub struct Budget {
    id: u32,
}

impl Budget {
    /// A budget with a limit in bytes, or none
    pub fn new(limit: Option<usize>) -> Result<Budget, BudgetError> {
        if !installed() {
            return Err(BudgetError::NotInstalled);
        }
        let id = {
            let mut free = FREE.lock().unwrap_or_else(|e| e.into_inner());
            if *free != 0 {
                let id = *free;
                *free = REGISTRY[id as usize].next_free.load(Ordering::Relaxed);
                id
            } else {
                let id = NEXT.fetch_add(1, Ordering::Relaxed);
                if id as usize >= SLOTS {
                    NEXT.fetch_sub(1, Ordering::Relaxed);
                    return Err(BudgetError::Full);
                }
                id
            }
        };
        let slot = &REGISTRY[id as usize];
        slot.charged.store(0, Ordering::Relaxed);
        slot.peak.store(0, Ordering::Relaxed);
        slot.limit.store(limit.unwrap_or(NO_LIMIT), Ordering::Relaxed);
        slot.exceeded.store(0, Ordering::Relaxed);
        slot.handles.store(1, Ordering::Relaxed);
        let generation = (slot.state.load(Ordering::Relaxed) & !STATUS) + (STATUS + 1);
        slot.state.store(generation | IN_USE, Ordering::SeqCst);
        Ok(Budget { id })
    }

    /// The budget current on this thread, if any
    pub fn current() -> Option<Budget> {
        match CURRENT.get() {
            0 => None,
            id => {
                REGISTRY[id as usize].handles.fetch_add(1, Ordering::Relaxed);
                Some(Budget { id })
            }
        }
    }

    fn slot(&self) -> &'static Slot {
        &REGISTRY[self.id as usize]
    }

    /// Charges what this thread allocates to this budget until the guard is
    /// dropped
    pub fn enter(&self) -> Entered<'_> {
        let previous = CURRENT.replace(self.id);
        let previous_credit = CREDIT.replace(0);
        Entered {
            id: self.id,
            previous,
            previous_credit,
            _marker: PhantomData,
        }
    }

    /// As `enter`, holding its own handle, for a guard that can't borrow one
    pub fn scope(&self) -> Scope {
        let budget = self.clone();
        let previous = CURRENT.replace(budget.id);
        let previous_credit = CREDIT.replace(0);
        Scope {
            budget,
            previous,
            previous_credit,
            _marker: PhantomData,
        }
    }

    /// Runs `f` charging what it allocates to this budget
    pub fn run<R>(&self, f: impl FnOnce() -> R) -> R {
        let _entered = self.enter();
        f()
    }

    pub fn limit(&self) -> Option<usize> {
        match self.slot().limit.load(Ordering::Relaxed) {
            NO_LIMIT => None,
            limit => Some(limit),
        }
    }

    /// Changes the limit. If the budget is over the new one, the hook is
    /// called straight away.
    pub fn set_limit(&self, limit: Option<usize>) {
        let slot = self.slot();
        slot.limit.store(limit.unwrap_or(NO_LIMIT), Ordering::SeqCst);
        if self.is_over() {
            slot.notify();
        }
    }

    /// Bytes charged to it: its live blocks, prefixes included, plus credit
    /// other threads inside its scope hold
    pub fn live(&self) -> usize {
        let charged = self.slot().charged.load(Ordering::SeqCst);
        if CURRENT.get() == self.id {
            charged.saturating_sub(CREDIT.get())
        } else {
            charged
        }
    }

    /// The most ever charged to it, credit included
    pub fn peak(&self) -> usize {
        self.slot().peak.load(Ordering::Relaxed)
    }

    /// Starts the peak again from what is charged now, to find the peak of
    /// one stretch of work
    pub fn reset_peak(&self) {
        let slot = self.slot();
        slot.peak
            .store(slot.charged.load(Ordering::SeqCst), Ordering::Relaxed);
    }

    pub fn is_over(&self) -> bool {
        self.live() > self.slot().limit.load(Ordering::Relaxed)
    }

    /// `hook(context)` is called whenever an allocation leaves the budget
    /// over its limit, on the allocating thread, from inside the allocator:
    /// it must not allocate, block or panic. `None` removes it.
    pub fn on_exceeded(&self, hook: Option<fn(usize)>, context: usize) {
        let slot = self.slot();
        slot.exceeded.store(0, Ordering::Release);
        slot.context.store(context, Ordering::Relaxed);
        if let Some(hook) = hook {
            slot.exceeded.store(hook as usize, Ordering::Release);
        }
    }

    /// Watches the budget without keeping it registered
    pub fn watch(&self) -> Watch {
        Watch {
            id: self.id,
            state: self.slot().state.load(Ordering::SeqCst),
        }
    }

    /// The slot it is in, used again once it is released
    pub fn id(&self) -> u32 {
        self.id
    }
}

impl Clone for Budget {
    fn clone(&self) -> Self {
        self.slot().handles.fetch_add(1, Ordering::Relaxed);
        Budget { id: self.id }
    }
}

impl Drop for Budget {
    fn drop(&mut self) {
        if self.slot().handles.fetch_sub(1, Ordering::SeqCst) == 1 {
            release_if_unused(self.id);
        }
    }
}

impl core::fmt::Debug for Budget {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        f.debug_struct("Budget")
            .field("id", &self.id)
            .field("live", &self.live())
            .field("limit", &self.limit())
            .finish()
    }
}

/// A budget made current, until this is dropped
pub struct Entered<'a> {
    id: u32,
    previous: u32,
    previous_credit: usize,
    // Borrows the handle, and stays on its thread
    _marker: PhantomData<(&'a Budget, *const ())>,
}

impl Drop for Entered<'_> {
    fn drop(&mut self) {
        leave(self.id, self.previous, self.previous_credit);
    }
}

/// A budget made current, until this is dropped, holding a handle on it
pub struct Scope {
    budget: Budget,
    previous: u32,
    previous_credit: usize,
    // Stays on its thread
    _marker: PhantomData<*const ()>,
}

impl Drop for Scope {
    fn drop(&mut self) {
        leave(self.budget.id, self.previous, self.previous_credit);
    }
}

// Gives back the credit taken from `id` and puts back what was current
fn leave(id: u32, previous: u32, previous_credit: usize) {
    let credit = CREDIT.replace(previous_credit);
    if credit != 0 {
        REGISTRY[id as usize]
            .charged
            .fetch_sub(credit, Ordering::SeqCst);
    }
    CURRENT.set(previous);
}

/// Follows a budget after its handles are gone, to see what is still
/// charged to it, without keeping it registered
#[derive(Debug, Clone, Copy)]
pub struct Watch {
    id: u32,
    state: u64,
}

impl Watch {
    /// Bytes still charged to it; 0 once it is released
    pub fn live(&self) -> usize {
        let charged = REGISTRY[self.id as usize].charged.load(Ordering::SeqCst);
        if self.released() {
            0
        } else {
            charged
        }
    }

    /// Whether every handle and block of it is gone
    pub fn released(&self) -> bool {
        REGISTRY[self.id as usize].state.load(Ordering::SeqCst) != self.state
    }
}

/// An allocation of `requested` bytes would take a budget over its limit
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct OverBudget {
    pub requested: usize,
    pub live: usize,
    pub limit: usize,
}

impl core::fmt::Display for OverBudget {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        write!(
            f,
            "allocating {} bytes would go over the memory limit ({} of {} bytes in use)",
            self.requested, self.live, self.limit
        )
    }
}

impl std::error::Error for OverBudget {}

/// Checks that the current budget, if any, has room for `bytes` more. For
/// allocations whose size comes from input, before making them. Charges
/// nothing.
pub fn try_reserve(bytes: usize) -> Result<(), OverBudget> {
    let id = CURRENT.get();
    if id == 0 {
        return Ok(());
    }
    let slot = &REGISTRY[id as usize];
    let limit = slot.limit.load(Ordering::Relaxed);
    let live = slot
        .charged
        .load(Ordering::Relaxed)
        .saturating_sub(CREDIT.get());
    if live.saturating_add(bytes) > limit {
        Err(OverBudget {
            requested: bytes,
            live,
            limit,
        })
    } else {
        Ok(())
    }
}

struct Restore(u32);

impl Drop for Restore {
    fn drop(&mut self) {
        CURRENT.set(self.0);
    }
}

/// Runs `f` charging nothing it allocates to any budget. Budgets entered
/// inside it are honoured, and the previous state comes back when it
/// returns or unwinds.
#[inline]
pub fn unscoped<R>(f: impl FnOnce() -> R) -> R {
    let _restore = Restore(CURRENT.replace(0));
    f()
}

/// Hooks for finding what stays charged to a budget
#[cfg(feature = "trace")]
pub mod trace {
    use core::sync::atomic::{AtomicUsize, Ordering};

    /// Called with a block's address, the bytes charged for it, its budget's
    /// id, and whether it was made (or freed). Runs inside the allocator
    /// with no budget current, on whatever thread made or freed the block.
    pub type Hook = fn(address: usize, bytes: usize, budget: u32, made: bool);

    static HOOK: AtomicUsize = AtomicUsize::new(0);

    pub fn set(hook: Option<Hook>) {
        HOOK.store(hook.map_or(0, |hook| hook as usize), Ordering::SeqCst);
    }

    pub(crate) fn call(address: usize, bytes: usize, budget: u32, made: bool) {
        let hook = HOOK.load(Ordering::Relaxed);
        if hook != 0 {
            let hook: Hook = unsafe { core::mem::transmute(hook) };
            super::unscoped(|| hook(address, bytes, budget, made));
        }
    }
}

/// Counting every allocation by tag while profiling is on, budgeted or not,
/// and sampling some of them for the embedder's hooks. See
/// STEEL-HEAP-PROFILER.md, part 0.
///
/// A block made while profiling is on records its tag in its prefix, so it
/// is credited to that tag when it is freed, from any thread and also after
/// profiling stops. Blocks made while it is off are never counted.
#[cfg(feature = "profile")]
pub mod profile {
    use super::unscoped;
    use core::cell::Cell;
    use core::marker::PhantomData;
    use core::sync::atomic::{AtomicBool, AtomicU64, AtomicUsize, Ordering::Relaxed};

    /// Tags there can be, 0 being "untagged"
    pub const TAGS: usize = 4096;

    pub(crate) const COUNTED: u64 = 1 << 47;
    pub(crate) const SAMPLED: u64 = 1 << 46;
    pub(crate) const PROFILED: u64 = COUNTED | SAMPLED;
    const TAG_SHIFT: u32 = 32;
    const TAG_MASK: u64 = (TAGS as u64 - 1) << TAG_SHIFT;

    struct TagSlot {
        live: AtomicUsize,
        blocks: AtomicUsize,
        peak: AtomicUsize,
        at_peak: AtomicUsize,
        allocated: AtomicUsize,
    }

    static SLOTS: [TagSlot; TAGS] = [const {
        TagSlot {
            live: AtomicUsize::new(0),
            blocks: AtomicUsize::new(0),
            peak: AtomicUsize::new(0),
            at_peak: AtomicUsize::new(0),
            allocated: AtomicUsize::new(0),
        }
    }; TAGS];

    // One more than the highest tag entered
    static USED: AtomicUsize = AtomicUsize::new(1);
    pub(crate) static RUNNING: AtomicBool = AtomicBool::new(false);
    static LIVE: AtomicUsize = AtomicUsize::new(0);
    static PEAK: AtomicUsize = AtomicUsize::new(0);
    static ALLOCATED: AtomicUsize = AtomicUsize::new(0);
    // A new peak was reached and nothing counted was freed since, so the
    // live counts are the counts at the peak
    static AT_PEAK_NOW: AtomicBool = AtomicBool::new(false);
    // Times the counts at the peak were copied
    static PEAKS: AtomicU64 = AtomicU64::new(0);
    // Mean bytes between samples; 0 samples nothing
    static RATE: AtomicUsize = AtomicUsize::new(0);
    static ON_SAMPLE: AtomicUsize = AtomicUsize::new(0);
    static ON_FREE: AtomicUsize = AtomicUsize::new(0);
    // Frees of sampled blocks that couldn't be reported
    static LOST: AtomicUsize = AtomicUsize::new(0);

    const PENDING: usize = 32;
    // The countdown hasn't been drawn on this thread yet
    const UNSET: isize = isize::MIN;

    // Const thread locals with no destructor, so they can be read at any
    // point, thread exit included
    thread_local! {
        static TAG: Cell<u16> = const { Cell::new(0) };
        // Bytes until the next sample
        static COUNTDOWN: Cell<isize> = const { Cell::new(UNSET) };
        static RNG: Cell<u64> = const { Cell::new(0) };
        // Inside a hook or `quiet`: nothing is sampled, and frees of sampled
        // blocks wait in `QUEUED` until it ends
        static QUIET: Cell<bool> = const { Cell::new(false) };
        static QUEUED: [Cell<usize>; PENDING] = const { [const { Cell::new(0) }; PENDING] };
        static QUEUED_LEN: Cell<usize> = const { Cell::new(0) };
    }

    /// Called with a sampled block's address, its bytes (prefix included)
    /// and its tag. Runs inside the allocator with no budget current; it may
    /// allocate, which is never sampled.
    pub type OnSample = fn(address: usize, bytes: usize, tag: u16);
    /// Called with the address of a sampled block when it is freed, or moved
    /// by a realloc (which then samples it again at its new address)
    pub type OnFree = fn(address: usize);

    /// Starts counting, with a sample every `sample_rate` bytes on average
    /// (0 for none). The peaks and allocated totals start again from what is
    /// live now.
    pub fn start(sample_rate: usize) {
        RUNNING.store(false, Relaxed);
        let live = LIVE.load(Relaxed);
        PEAK.store(live, Relaxed);
        ALLOCATED.store(0, Relaxed);
        for slot in &SLOTS[..USED.load(Relaxed)] {
            let live = slot.live.load(Relaxed);
            slot.peak.store(live, Relaxed);
            slot.at_peak.store(live, Relaxed);
            slot.allocated.store(0, Relaxed);
        }
        AT_PEAK_NOW.store(true, Relaxed);
        RATE.store(sample_rate, Relaxed);
        RUNNING.store(true, Relaxed);
    }

    /// Stops counting new blocks. Counted blocks are still credited when
    /// they are freed, and sampled ones still reported.
    pub fn stop() {
        RUNNING.store(false, Relaxed);
    }

    pub fn running() -> bool {
        RUNNING.load(Relaxed)
    }

    pub fn sample_rate() -> usize {
        RATE.load(Relaxed)
    }

    /// Sets the hooks sampled blocks are reported to
    pub fn set_hooks(on_sample: Option<OnSample>, on_free: Option<OnFree>) {
        ON_SAMPLE.store(on_sample.map_or(0, |f| f as usize), Relaxed);
        ON_FREE.store(on_free.map_or(0, |f| f as usize), Relaxed);
    }

    /// The tag blocks made on this thread are counted under
    pub fn current_tag() -> u16 {
        TAG.get()
    }

    /// Counts blocks made on this thread under `tag` until the guard is
    /// dropped
    pub fn enter(tag: u16) -> TagGuard {
        assert!((tag as usize) < TAGS, "memory profile tag {tag} out of range");
        USED.fetch_max(tag as usize + 1, Relaxed);
        TagGuard {
            previous: TAG.replace(tag),
            _marker: PhantomData,
        }
    }

    pub struct TagGuard {
        previous: u16,
        _marker: PhantomData<*const ()>,
    }

    impl Drop for TagGuard {
        fn drop(&mut self) {
            TAG.set(self.previous);
        }
    }

    /// Runs `f` without sampling, and with frees of sampled blocks reported
    /// after it returns. Code that holds a lock the hooks take runs in here.
    pub fn quiet<R>(f: impl FnOnce() -> R) -> R {
        struct Restore(bool);
        impl Drop for Restore {
            fn drop(&mut self) {
                QUIET.set(self.0);
                if !self.0 {
                    drain();
                }
            }
        }
        let _restore = Restore(QUIET.replace(true));
        f()
    }

    #[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
    pub struct Counts {
        /// Bytes of its blocks alive now, prefixes included
        pub live: usize,
        pub blocks: usize,
        /// The most it had alive at once
        pub peak: usize,
        /// What it had alive when the total was at its peak
        pub at_peak: usize,
        /// Bytes made under it since profiling started
        pub allocated: usize,
    }

    /// The counts of one tag
    pub fn counts(tag: u16) -> Counts {
        let slot = &SLOTS[tag as usize];
        let live = slot.live.load(Relaxed);
        Counts {
            live,
            blocks: slot.blocks.load(Relaxed),
            peak: slot.peak.load(Relaxed),
            at_peak: if AT_PEAK_NOW.load(Relaxed) {
                live
            } else {
                slot.at_peak.load(Relaxed)
            },
            allocated: slot.allocated.load(Relaxed),
        }
    }

    /// One more than the highest tag entered
    pub fn tags_used() -> u16 {
        USED.load(Relaxed) as u16
    }

    #[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
    pub struct Totals {
        pub live: usize,
        pub peak: usize,
        pub allocated: usize,
        /// Changes every time a new peak is passed, and the live counts are
        /// copied as the counts at the peak
        pub peaks: u64,
        /// Whether the live counts are the counts at the peak
        pub at_peak_now: bool,
        /// Frees of sampled blocks the hook never heard of
        pub lost: usize,
    }

    pub fn totals() -> Totals {
        Totals {
            live: LIVE.load(Relaxed),
            peak: PEAK.load(Relaxed),
            allocated: ALLOCATED.load(Relaxed),
            peaks: PEAKS.load(Relaxed),
            at_peak_now: AT_PEAK_NOW.load(Relaxed),
            lost: LOST.load(Relaxed),
        }
    }

    #[inline]
    fn tag_of(word: u64) -> usize {
        ((word & TAG_MASK) >> TAG_SHIFT) as usize
    }

    fn add(tag: usize, bytes: usize) {
        let slot = &SLOTS[tag];
        let live = slot.live.fetch_add(bytes, Relaxed) + bytes;
        slot.peak.fetch_max(live, Relaxed);
        slot.allocated.fetch_add(bytes, Relaxed);
        ALLOCATED.fetch_add(bytes, Relaxed);
        let total = LIVE.fetch_add(bytes, Relaxed) + bytes;
        if total > PEAK.load(Relaxed) {
            PEAK.fetch_max(total, Relaxed);
            AT_PEAK_NOW.store(true, Relaxed);
        }
    }

    // dhat's trick: the first free after a new peak copies the live counts,
    // which are the counts at the peak
    fn sub(tag: usize, bytes: usize) {
        if AT_PEAK_NOW.load(Relaxed) && AT_PEAK_NOW.swap(false, Relaxed) {
            for slot in &SLOTS[..USED.load(Relaxed)] {
                slot.at_peak.store(slot.live.load(Relaxed), Relaxed);
            }
            PEAKS.fetch_add(1, Relaxed);
        }
        SLOTS[tag].live.fetch_sub(bytes, Relaxed);
        LIVE.fetch_sub(bytes, Relaxed);
    }

    // Counts a block being made, and returns its profiling bits
    pub(crate) fn made(bytes: usize) -> u64 {
        let tag = TAG.get() as usize;
        add(tag, bytes);
        SLOTS[tag].blocks.fetch_add(1, Relaxed);
        let mut bits = COUNTED | (tag as u64) << TAG_SHIFT;
        let rate = RATE.load(Relaxed);
        if rate != 0 && !QUIET.get() {
            let mut left = COUNTDOWN.get();
            if left == UNSET {
                left = interval(rate);
            }
            left -= bytes as isize;
            if left <= 0 {
                COUNTDOWN.set(interval(rate));
                if ON_SAMPLE.load(Relaxed) != 0 {
                    bits |= SAMPLED;
                }
            } else {
                COUNTDOWN.set(left);
            }
        }
        bits
    }

    // Bytes to the next sample, drawn from an exponential distribution with
    // mean `rate`, so bigger blocks are proportionally more likely sampled
    fn interval(rate: usize) -> isize {
        let mut x = RNG.get();
        if x == 0 {
            x = (&RNG as *const _ as u64) ^ 0x9e37_79b9_7f4a_7c15;
        }
        x ^= x << 13;
        x ^= x >> 7;
        x ^= x << 17;
        RNG.set(x);
        // In (0, 1]
        let u = ((x >> 11) + 1) as f64 / (1u64 << 53) as f64;
        ((-u.ln() * rate as f64) as isize).max(1)
    }

    pub(crate) fn sampled(address: usize, bytes: usize, word: u64) {
        let hook = ON_SAMPLE.load(Relaxed);
        if hook != 0 {
            let hook: OnSample = unsafe { core::mem::transmute(hook) };
            in_hook(|| hook(address, bytes, tag_of(word) as u16));
        }
    }

    pub(crate) fn freed(address: usize, bytes: usize, word: u64) {
        if word & COUNTED != 0 {
            let tag = tag_of(word);
            sub(tag, bytes);
            SLOTS[tag].blocks.fetch_sub(1, Relaxed);
        }
        if word & SAMPLED != 0 {
            report_free(address);
        }
    }

    pub(crate) fn moved(old: usize, new: usize, old_bytes: usize, new_bytes: usize, word: u64) {
        if word & COUNTED != 0 {
            let tag = tag_of(word);
            if new_bytes > old_bytes {
                add(tag, new_bytes - old_bytes);
            } else {
                sub(tag, old_bytes - new_bytes);
            }
        }
        if word & SAMPLED != 0 {
            report_free(old);
            if !QUIET.get() {
                sampled(new, new_bytes, word);
            }
        }
    }

    fn report_free(address: usize) {
        if ON_FREE.load(Relaxed) == 0 {
            return;
        }
        if QUIET.get() {
            let len = QUEUED_LEN.get();
            if len < PENDING {
                QUEUED.with(|queued| queued[len].set(address));
                QUEUED_LEN.set(len + 1);
            } else {
                LOST.fetch_add(1, Relaxed);
            }
        } else {
            call_free(address);
        }
    }

    fn call_free(address: usize) {
        let hook = ON_FREE.load(Relaxed);
        if hook != 0 {
            let hook: OnFree = unsafe { core::mem::transmute(hook) };
            in_hook(|| hook(address));
        }
    }

    fn in_hook(f: impl FnOnce()) {
        QUIET.set(true);
        unscoped(f);
        QUIET.set(false);
        drain();
    }

    // Reports the frees that waited while this thread was quiet
    fn drain() {
        loop {
            let len = QUEUED_LEN.get();
            if len == 0 {
                break;
            }
            let address = QUEUED.with(|queued| queued[len - 1].get());
            QUEUED_LEN.set(len - 1);
            call_free(address);
        }
    }
}
