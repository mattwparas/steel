#![cfg_attr(not(feature = "std"), no_std)]

extern crate alloc;

pub mod ast;
pub mod bignum;
pub mod interner;
pub mod lexer;
pub mod parser;
pub mod pretty;
pub mod process_state;
pub mod process_tables;
pub mod scopes;
pub mod span;
#[cfg(feature = "std")]
pub mod tables;
pub mod tokens;
pub mod visitors;

/// Runs `f` with nothing it allocates charged to an engine's memory budget,
/// for the tables every engine in the process shares. They outlive the
/// engine that grew them, and anything left charged to a budget keeps it
/// from being released.
#[inline]
pub(crate) fn shared_table<R>(f: impl FnOnce() -> R) -> R {
    #[cfg(feature = "memory-limits")]
    return steel_alloc::unscoped(f);
    #[cfg(not(feature = "memory-limits"))]
    f()
}
