//! Staying within an engine's limits: its memory budget, its interrupts, and the scopes
//! the process can still make. A run checks them at its safepoints. Code that can run long
//! or allocate a lot between safepoints, like a primitive or the compiler, checks them
//! itself, and only there:
//!
//! - Allocating a size taken from its arguments: `reserve` or `reserve_values` first.
//! - Building a result that can be far larger than what it was given: `collect`.
//! - Walking data or code that can be deep or share its parts: `check_now_and_then` each
//!   step, without recursion (`rvals::rebuild` does both).
//! - Waiting on something: `vm::wait_interruptibly`.
//!
//! Without the `memory-limits` feature the memory checks do nothing.

use crate::rvals::{Result, SteelVal};

/// Fails with a `MemoryLimit` error if allocating `bytes` would take the
/// running code's memory budget over its limit. For primitives that allocate
/// a size taken from their arguments, before they allocate it.
#[cfg(feature = "memory-limits")]
pub(crate) fn reserve(who: &str, bytes: usize) -> Result<()> {
    use crate::rerrs::{ErrorKind, SteelErr};
    steel_alloc::try_reserve(bytes)
        .map_err(|e| SteelErr::new(ErrorKind::MemoryLimit, format!("{who}: {e}")))?;
    system_has_memory(who, bytes)
}

#[cfg(not(feature = "memory-limits"))]
#[inline]
pub(crate) fn reserve(who: &str, bytes: usize) -> Result<()> {
    system_has_memory(who, bytes)
}

// More than the system can give aborts the process when it's allocated, so with no
// limit (or a limit past it) the size is tried first, where failing is an error
fn system_has_memory(who: &str, bytes: usize) -> Result<()> {
    use crate::rerrs::{ErrorKind, SteelErr};
    if bytes < 1 << 30 {
        return Ok(());
    }
    let mut tried = Vec::<u8>::new();
    match crate::memory::unscoped(|| tried.try_reserve_exact(bytes)) {
        Ok(()) => Ok(()),
        Err(_) => Err(SteelErr::new(
            ErrorKind::MemoryLimit,
            format!("{who}: {bytes} bytes is more memory than the system can give"),
        )),
    }
}

/// As `reserve`, for `count` values
#[inline]
pub(crate) fn reserve_values(who: &str, count: usize) -> Result<()> {
    reserve(who, count.saturating_mul(core::mem::size_of::<SteelVal>()))
}

/// Collects `items`, failing once the memory budget is over, for primitives whose result
/// can be much larger than what they were given. Each thread running one only goes over
/// by what it made since it last looked.
pub(crate) fn collect<T, C: FromIterator<T>>(
    who: &str,
    items: impl Iterator<Item = T>,
) -> Result<C> {
    let mut count = 0u32;
    items
        .map(|item| {
            count = count.wrapping_add(1);
            if count.is_multiple_of(256) {
                check_memory(who)?;
            }
            Ok(item)
        })
        .collect()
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

/// The interrupt of the engine compiling, or of the thread running, if it has one
pub(crate) fn check_interrupt() -> Result<()> {
    match crate::steel_vm::vm::pending_interrupt(true) {
        Some(error) => Err(error),
        None => Ok(()),
    }
}

/// Whether `check_interrupt` would raise, without taking the interrupt: for what stops
/// early and leaves it to the run to raise
pub(crate) fn interrupt_pending() -> bool {
    crate::steel_vm::vm::pending_interrupt(false).is_some()
}

/// Scopes are numbered across the process, and making one past the last panics. An
/// error instead, before that, from where code expands.
pub(crate) fn check_scopes() -> Result<()> {
    if steel_parser::scopes::scopes_running_out() {
        stop!(Generic => "out of scopes: this process has made too many to expand more code")
    }
    Ok(())
}

/// Every limit: memory, scopes and interrupts
pub(crate) fn check(doing: &str) -> Result<()> {
    check_memory(doing)?;
    check_scopes()?;
    check_interrupt()
}

/// Memory each call, as one step can copy a large value, and the scopes and interrupts
/// every so many calls, for loops cheap enough that looking each time would show
pub(crate) fn check_now_and_then(doing: &str) -> Result<()> {
    steel_parser::process_state! {
        #[state(Runtime)]
        thread_local! {
            static CALLS: core::cell::Cell<u32> = const { core::cell::Cell::new(0) };
        }
    }
    check_memory(doing)?;
    match CALLS.with(|x| x.replace(x.get().wrapping_add(1))) % 1024 {
        0 => {
            check_scopes()?;
            check_interrupt()
        }
        _ => Ok(()),
    }
}
