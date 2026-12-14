// What memory and thread limits keep apart from the checks in `limits`: allocating
// outside every budget, and counting an engine's threads.

/// Runs `f` with nothing it allocates charged to any budget, for what
/// outlives every engine
#[inline]
pub(crate) fn unscoped<R>(f: impl FnOnce() -> R) -> R {
    #[cfg(feature = "memory-limits")]
    return steel_alloc::unscoped(f);
    #[cfg(not(feature = "memory-limits"))]
    f()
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
    pub(crate) fn start(self: &alloc::sync::Arc<Self>, who: &str) -> crate::rvals::Result<RunningThread> {
        use core::sync::atomic::Ordering;
        let limit = self.limit.load(Ordering::Relaxed);
        if self.running.fetch_add(1, Ordering::SeqCst) >= limit {
            self.running.fetch_sub(1, Ordering::SeqCst);
            if limit == 0 {
                crate::stop!(MemoryLimit => "{}: this engine can't spawn threads", who);
            }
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
