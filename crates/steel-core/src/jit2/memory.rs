//! The memory compiled code lives in: one reserved region, as in cranelift-jit's
//! `ArenaMemoryProvider` (which this is forked from), so that code stays within
//! reach of direct calls. Unlike it, pages can be given back once the code in
//! them is dead (see STEEL_JIT_CODE_GC_PLAN.md, phase 3). A page given back is
//! left inaccessible for a few collections before it is used again, so that a
//! jump into freed code crashes instead of running other code.

use super::units::Segment;
use core::sync::atomic::{AtomicUsize, Ordering};
use cranelift_jit::{BranchProtection, JITMemoryKind, JITMemoryProvider};
use region::Protection;
use std::sync::{Arc, Mutex};

// Collections a given back page waits before it is used again
const QUARANTINE: u64 = 2;

fn page_size() -> usize {
    region::page::size()
}

fn align_up(value: usize, align: usize) -> usize {
    (value + align - 1) & !(align - 1)
}

// Pages being filled by one jit's compile under way, made accessible once it
// finalizes. Each jit has its own: engines compile at the same time, and a
// finalize must not make another compile's pages executable before that
// compile has written them.
struct Open {
    start: usize,
    len: usize,
    position: usize,
    protection: Protection,
}

impl Open {
    fn has_space_for(&self, size: usize, align: usize) -> bool {
        align_up(self.position, align) + size <= self.len
    }

    fn allocate(&mut self, size: usize, align: usize) -> usize {
        self.position = align_up(self.position, align);
        let at = self.start + self.position;
        self.position += size;
        at
    }
}

struct Arena {
    start: usize,
    size: usize,
    // The end of the region used so far
    position: usize,
    // Pages some jit's compile is still filling, which can't be given back
    in_flight: Vec<(usize, usize)>,
    // Runs of pages given back, by the collection they were given back in
    quarantined: Vec<(u64, usize, usize)>,
    // Runs of pages that can be used again, sorted and merged
    reusable: Vec<(usize, usize)>,
    collections: u64,
}

impl Arena {
    fn new_pages(&mut self, len: usize) -> std::io::Result<usize> {
        if let Some(index) = self.reusable.iter().position(|(_, run)| *run >= len) {
            let (start, run) = self.reusable[index];
            if run == len {
                self.reusable.remove(index);
            } else {
                self.reusable[index] = (start + len, run - len);
            }
            return Ok(start);
        }
        if self.position + len > self.size {
            return Err(std::io::Error::other(
                "pre-allocated jit memory region exhausted",
            ));
        }
        let start = self.start + self.position;
        self.position += len;
        Ok(start)
    }

    // Fresh writable pages for a compile to fill
    fn open_pages(&mut self, len: usize) -> std::io::Result<usize> {
        let start = self.new_pages(len)?;
        unsafe {
            region::protect(start as *const u8, len, Protection::READ_WRITE)
                .expect("unable to change memory protection for jit memory");
        }
        PAGES.fetch_add(len / page_size(), Ordering::Relaxed);
        self.in_flight.push((start, len));
        Ok(start)
    }

    fn filled(&mut self, start: usize) {
        if let Some(index) = self.in_flight.iter().position(|(at, _)| *at == start) {
            self.in_flight.swap_remove(index);
        }
    }

    fn give_back(&mut self, start: usize, len: usize) {
        // Pages still being filled stay
        if self
            .in_flight
            .iter()
            .any(|(at, run)| start < at + run && *at < start + len)
        {
            return;
        }
        unsafe {
            region::protect(start as *const u8, len, Protection::NONE)
                .expect("unable to change memory protection for jit memory");
            #[cfg(unix)]
            libc::madvise(start as *mut libc::c_void, len, libc::MADV_DONTNEED);
        }
        PAGES.fetch_sub(len / page_size(), Ordering::Relaxed);
        self.quarantined.push((self.collections, start, len));
    }

    fn collected(&mut self) {
        self.collections += 1;
        let collections = self.collections;
        let (ready, waiting) = core::mem::take(&mut self.quarantined)
            .into_iter()
            .partition(|(given, _, _)| collections - given >= QUARANTINE);
        self.quarantined = waiting;
        self.reusable
            .extend(ready.into_iter().map(|(_, start, len): (u64, usize, usize)| (start, len)));
        self.reusable.sort_unstable();
        let mut merged: Vec<(usize, usize)> = Vec::with_capacity(self.reusable.len());
        for (start, len) in self.reusable.drain(..) {
            match merged.last_mut() {
                Some((last, last_len)) if *last + *last_len == start => *last_len += len,
                _ => merged.push((start, len)),
            }
        }
        self.reusable = merged;
    }
}

// From cranelift-jit's `set_readable_and_executable`
fn set_readable_and_executable(
    pointer: *mut u8,
    len: usize,
    branch_protection: BranchProtection,
) -> cranelift_module::ModuleResult<()> {
    let backend = |err: std::io::Error| cranelift_module::ModuleError::Allocation { err };
    unsafe {
        wasmtime_jit_icache_coherence::clear_cache(pointer as *const libc::c_void, len)
            .expect("failed cache clear");
        region::protect(pointer, len, Protection::READ_EXECUTE)
            .map_err(|e| backend(std::io::Error::other(e)))?;
    }
    if branch_protection == BranchProtection::BTI {
        #[cfg(all(target_arch = "aarch64", target_os = "linux"))]
        if std::arch::is_aarch64_feature_detected!("bti") {
            let prot = libc::PROT_EXEC | libc::PROT_READ | /* PROT_BTI */ 0x10;
            if unsafe { libc::mprotect(pointer as *mut libc::c_void, len, prot) } < 0 {
                return Err(backend(std::io::Error::last_os_error()));
            }
        }
    }
    Ok(())
}

steel_parser::process_state! {
    #[state(Runtime)]
    // The region every jit in the process uses
    static ARENA: Mutex<Option<Arena>> = Mutex::new(None);
}

steel_parser::process_state! {
    #[state(Runtime)]
    // Pages compiled code has now
    static PAGES: AtomicUsize = AtomicUsize::new(0);
}

fn with_arena<T>(f: impl FnOnce(&mut Arena) -> T) -> T {
    let mut arena = ARENA.lock().unwrap_or_else(|e| e.into_inner());
    f(arena.as_mut().expect("the jit arena is made with the jit"))
}

/// Gives back pages no code is in any more. They are inaccessible from now on,
/// and used again a few collections later.
pub(crate) fn give_back(start: usize, len: usize) {
    with_arena(|arena| arena.give_back(start, len))
}

/// A collection is over, which brings pages given back closer to being used
/// again
pub(crate) fn collected() {
    with_arena(|arena| arena.collected())
}

/// Pages compiled code has now
pub(crate) fn code_pages() -> usize {
    PAGES.load(Ordering::Relaxed)
}

/// Bytes compiled code has now
pub(crate) fn code_bytes() -> usize {
    code_pages() * page_size()
}

pub(crate) fn page_size_bytes() -> usize {
    page_size()
}

/// What one jit's arena handed out, which the jit takes for its units
pub(crate) type Segments = Arc<Mutex<Vec<Segment>>>;

/// The memory handed out since the last call
pub(crate) fn take_segments(segments: &Segments) -> Vec<Segment> {
    core::mem::take(&mut *segments.lock().unwrap_or_else(|e| e.into_inner()))
}

/// One jit's handle on the arena
pub(crate) struct CodeArena {
    open: Vec<Open>,
    segments: Segments,
}

impl CodeArena {
    /// Reserves `size` bytes of address space, the first time there is a jit
    pub(crate) fn new(size: usize) -> std::io::Result<Self> {
        let mut arena = ARENA.lock().unwrap_or_else(|e| e.into_inner());
        if arena.is_none() {
            let size = align_up(size, page_size());
            let allocation = region::alloc(size, Protection::NONE).map_err(std::io::Error::other)?;
            let start = allocation.as_ptr::<u8>() as usize;
            // Code can be in use until the process ends
            core::mem::forget(allocation);
            *arena = Some(Arena {
                start,
                size,
                position: 0,
                in_flight: Vec::new(),
                quarantined: Vec::new(),
                reusable: Vec::new(),
                collections: 0,
            });
        }
        Ok(CodeArena {
            open: Vec::new(),
            segments: Segments::default(),
        })
    }

    /// Where this arena records what it hands out
    pub(crate) fn segments(&self) -> Segments {
        self.segments.clone()
    }

    fn allocate_in(&mut self, size: usize, align: usize, protection: Protection) -> std::io::Result<usize> {
        assert!(align <= page_size(), "alignment over page size is not supported");
        if let Some(open) = self
            .open
            .iter_mut()
            .find(|open| open.protection == protection && open.has_space_for(size, align))
        {
            return Ok(open.allocate(size, align));
        }
        let len = align_up(size.max(1), page_size());
        let start = with_arena(|arena| arena.open_pages(len))?;
        self.open.push(Open {
            start,
            len,
            position: 0,
            protection,
        });
        Ok(self.open.last_mut().unwrap().allocate(size, align))
    }
}

impl JITMemoryProvider for CodeArena {
    fn allocate(&mut self, size: usize, align: u64, kind: JITMemoryKind) -> std::io::Result<*mut u8> {
        let protection = match kind {
            JITMemoryKind::Executable => Protection::READ_EXECUTE,
            JITMemoryKind::Writable => Protection::READ_WRITE,
            JITMemoryKind::ReadOnly => Protection::READ,
        };
        let start = self.allocate_in(size, align as usize, protection)?;
        self.segments
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .push(Segment { start, len: size });
        Ok(start as *mut u8)
    }

    unsafe fn free_memory(&mut self) {
        // Code from every jit is in it
    }

    fn finalize(&mut self, branch_protection: BranchProtection) -> cranelift_module::ModuleResult<()> {
        let open = core::mem::take(&mut self.open);
        for open in &open {
            let pointer = open.start as *mut u8;
            if open.protection == Protection::READ_EXECUTE {
                set_readable_and_executable(pointer, open.len, branch_protection)?;
            } else {
                unsafe {
                    region::protect(pointer, open.len, open.protection)
                        .expect("unable to change memory protection for jit memory");
                }
            }
        }
        wasmtime_jit_icache_coherence::pipeline_flush_mt().expect("failed pipeline flush");
        with_arena(|arena| {
            for open in &open {
                arena.filled(open.start);
            }
        });
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    // Engines compile at the same time, each with its own arena. One
    // finalizing must not make pages another is still writing executable.
    #[test]
    fn a_finalize_leaves_other_arenas_pages_writable() {
        let mut a = CodeArena::new(1024 << 20).unwrap();
        let mut b = CodeArena::new(1024 << 20).unwrap();
        let in_b = b.allocate(64, 16, JITMemoryKind::Executable).unwrap();
        let in_a = a.allocate(64, 16, JITMemoryKind::Executable).unwrap();
        assert_ne!(in_a as usize / page_size(), in_b as usize / page_size());
        a.finalize(BranchProtection::None).unwrap();
        // B applying its relocations after A finalized
        unsafe { in_b.write_bytes(0xc3, 64) };
        b.finalize(BranchProtection::None).unwrap();
        let segments = take_segments(&b.segments());
        assert_eq!(segments.len(), 1);
        assert_eq!(segments[0].start, in_b as usize);
        assert!(take_segments(&b.segments()).is_empty());
    }
}
