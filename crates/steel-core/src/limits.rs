use crate::rvals::{Result, SteelVal};

// For builtins that block, so an interrupt can stop the wait
pub(crate) use crate::steel_vm::interrupt::{
    park_interruptibly, select_interruptibly, wait_interruptibly,
};

// For primitives that allocate a size taken from their arguments, before allocating it
#[cfg(feature = "memory-limits")]
pub(crate) fn reserve_memory(who: &str, bytes: usize) -> Result<()> {
    use crate::rerrs::{ErrorKind, SteelErr};
    steel_alloc::try_reserve(bytes)
        .map_err(|e| SteelErr::new(ErrorKind::MemoryLimit, format!("{who}: {e}")))?;
    system_has_memory(who, bytes)
}

#[cfg(not(feature = "memory-limits"))]
#[inline]
pub(crate) fn reserve_memory(who: &str, bytes: usize) -> Result<()> {
    system_has_memory(who, bytes)
}

// Allocating more than the system has aborts the process, so large sizes are tried first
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

#[inline]
pub(crate) fn reserve_values(who: &str, count: usize) -> Result<()> {
    reserve_memory(who, count.saturating_mul(core::mem::size_of::<SteelVal>()))
}

// For primitives whose result can be much larger than their input
pub(crate) fn collect_checking_memory<T, C: FromIterator<T>>(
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

// For loops with no safepoint, like macro expansion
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

pub(crate) fn check_interrupt() -> Result<()> {
    match crate::steel_vm::interrupt::take_current_interrupt() {
        Some(error) => Err(error),
        None => Ok(()),
    }
}

// Doesn't take the interrupt, for code that stops early and leaves the run to raise it
pub(crate) fn interrupt_pending() -> bool {
    crate::steel_vm::interrupt::current_interrupt_pending()
}

// Scopes are numbered across the process and making one past the last panics
pub(crate) fn check_scopes() -> Result<()> {
    if steel_parser::scopes::scopes_running_out() {
        stop!(Generic => "out of scopes: this process has made too many to expand more code")
    }
    Ok(())
}

pub(crate) fn check_all_limits(doing: &str) -> Result<()> {
    check_memory(doing)?;
    check_scopes()?;
    check_interrupt()
}

// Memory is checked every call since one step can copy a large value. The rest are
// checked every 1024 calls, which keeps this cheap in tight loops.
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
