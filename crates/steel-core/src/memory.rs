// Memory limits, with the `memory-limits` feature: `Engine::set_memory_limit`
// and the checks behind it. Without the feature these are no-ops, so the
// rest of the crate calls them either way.

use crate::rvals::{Result, SteelVal};

/// Fails with a `MemoryLimit` error if allocating `bytes` would take the
/// running code's memory budget over its limit. For primitives that allocate
/// a size taken from their arguments, before they allocate it.
#[cfg(feature = "memory-limits")]
pub(crate) fn reserve_memory(who: &str, bytes: usize) -> Result<()> {
    use crate::rerrs::{ErrorKind, SteelErr};
    steel_alloc::try_reserve(bytes)
        .map_err(|e| SteelErr::new(ErrorKind::MemoryLimit, format!("{who}: {e}")))
}

#[cfg(not(feature = "memory-limits"))]
#[inline(always)]
pub(crate) fn reserve_memory(_who: &str, _bytes: usize) -> Result<()> {
    Ok(())
}

/// As `reserve_memory`, for `count` values
#[inline]
pub(crate) fn reserve_values(who: &str, count: usize) -> Result<()> {
    reserve_memory(who, count.saturating_mul(core::mem::size_of::<SteelVal>()))
}

/// Runs `f` with nothing it allocates charged to any budget, for what
/// outlives every engine
#[inline]
pub(crate) fn unscoped<R>(f: impl FnOnce() -> R) -> R {
    #[cfg(feature = "memory-limits")]
    return steel_alloc::unscoped(f);
    #[cfg(not(feature = "memory-limits"))]
    f()
}

/// Fails with a `MemoryLimit` error if the running code's memory budget is
/// over its limit. For loops with no safepoint, like macro expansion, which
/// would otherwise allocate on unchecked.
#[cfg(feature = "memory-limits")]
pub(crate) fn check_memory(doing: &str) -> Result<()> {
    use crate::rerrs::{ErrorKind, SteelErr};
    match steel_alloc::try_reserve(0) {
        Ok(()) => Ok(()),
        Err(e) => Err(SteelErr::new(
            ErrorKind::MemoryLimit,
            format!(
                "out of memory while {doing}: {} bytes in use, over the limit of {} bytes",
                e.live, e.limit
            ),
        )),
    }
}

#[cfg(not(feature = "memory-limits"))]
#[inline(always)]
pub(crate) fn check_memory(_doing: &str) -> Result<()> {
    Ok(())
}

/// How many threads an engine's code has spawned that are still running,
/// and how many it may. Shared by the engine and the threads it spawns.
#[cfg(feature = "memory-limits")]
#[derive(Debug)]
pub(crate) struct Threads {
    running: core::sync::atomic::AtomicUsize,
    limit: core::sync::atomic::AtomicUsize,
}

#[cfg(feature = "memory-limits")]
impl Threads {
    pub(crate) fn new(limit: Option<usize>) -> alloc::sync::Arc<Self> {
        alloc::sync::Arc::new(Self {
            running: core::sync::atomic::AtomicUsize::new(0),
            limit: core::sync::atomic::AtomicUsize::new(limit.unwrap_or(usize::MAX)),
        })
    }

    pub(crate) fn limit(&self) -> Option<usize> {
        Some(self.limit.load(core::sync::atomic::Ordering::Relaxed)).filter(|l| *l != usize::MAX)
    }

    pub(crate) fn set_limit(&self, limit: Option<usize>) {
        self.limit.store(
            limit.unwrap_or(usize::MAX),
            core::sync::atomic::Ordering::Relaxed,
        );
    }

    pub(crate) fn running(&self) -> usize {
        self.running.load(core::sync::atomic::Ordering::SeqCst)
    }

    /// Counts a thread about to start, or fails if the engine is at its
    /// limit. The thread holds what this returns until it finishes.
    pub(crate) fn start(self: &alloc::sync::Arc<Self>, who: &str) -> Result<RunningThread> {
        use core::sync::atomic::Ordering;
        let limit = self.limit.load(Ordering::Relaxed);
        if self.running.fetch_add(1, Ordering::SeqCst) >= limit {
            self.running.fetch_sub(1, Ordering::SeqCst);
            crate::stop!(MemoryLimit => "{}: the engine already runs {} threads, its limit", who, limit);
        }
        Ok(RunningThread(self.clone()))
    }
}

/// A spawned thread, counted while it runs
#[cfg(feature = "memory-limits")]
pub(crate) struct RunningThread(alloc::sync::Arc<Threads>);

#[cfg(feature = "memory-limits")]
impl Drop for RunningThread {
    fn drop(&mut self) {
        self.0
            .running
            .fetch_sub(1, core::sync::atomic::Ordering::SeqCst);
    }
}
