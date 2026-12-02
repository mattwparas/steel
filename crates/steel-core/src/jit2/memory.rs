//! The memory compiled code lives in. Cranelift's arena hands it out and never
//! takes it back; this counts what it has handed out, as a start on giving it
//! back (see STEEL_JIT_CODE_GC_PLAN.md).

use core::sync::atomic::{AtomicUsize, Ordering};
use cranelift_jit::{ArenaMemoryProvider, BranchProtection, JITMemoryKind, JITMemoryProvider};

// An estimate: the arena works in the host's pages, which are this size on
// the targets this runs on
const PAGE_SIZE: usize = 4096;

steel_parser::process_state! {
    #[state(Runtime)]
    // Pages compiled code has been given, of each kind
    static PAGES: AtomicUsize = AtomicUsize::new(0);
}

/// Cranelift's arena, counting the pages it hands out
pub(crate) struct CountedArena {
    arena: ArenaMemoryProvider,
    // Bytes asked for of each kind since the last finalize. Each finalize
    // starts new segments, which are whole pages.
    pending: [usize; 3],
}

impl CountedArena {
    pub(crate) fn new(arena: ArenaMemoryProvider) -> Self {
        Self {
            arena,
            pending: [0; 3],
        }
    }
}

impl JITMemoryProvider for CountedArena {
    fn allocate(
        &mut self,
        size: usize,
        align: u64,
        kind: JITMemoryKind,
    ) -> std::io::Result<*mut u8> {
        let index = match kind {
            JITMemoryKind::Executable => 0,
            JITMemoryKind::Writable => 1,
            JITMemoryKind::ReadOnly => 2,
        };
        let align = align as usize;
        self.pending[index] = self.pending[index].div_ceil(align.max(1)) * align.max(1) + size;
        self.arena.allocate(size, align as u64, kind)
    }

    unsafe fn free_memory(&mut self) {
        unsafe { self.arena.free_memory() }
    }

    fn finalize(&mut self, branch_protection: BranchProtection) -> cranelift_module::ModuleResult<()> {
        let pages: usize = self
            .pending
            .iter()
            .map(|bytes| bytes.div_ceil(PAGE_SIZE))
            .sum();
        PAGES.fetch_add(pages, Ordering::Relaxed);
        self.pending = [0; 3];
        self.arena.finalize(branch_protection)
    }
}

/// Pages handed out to compiled code so far
pub(crate) fn code_pages() -> usize {
    PAGES.load(Ordering::Relaxed)
}

/// Bytes handed out to compiled code so far
pub(crate) fn code_bytes() -> usize {
    code_pages() * PAGE_SIZE
}
