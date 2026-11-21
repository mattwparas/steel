#![cfg_attr(not(feature = "std"), no_std)]

extern crate alloc;
extern crate im_rc;
#[macro_use]
mod env;
#[macro_use]
pub mod core;
pub mod compiler;
pub mod config;
pub mod primitives;
pub mod time;
pub mod value_type;
#[macro_use]
pub mod rerrs;
pub mod rvals;
pub mod stdlib;
#[macro_use]
pub mod gc;
mod containers;
mod conversions;

pub mod parser;
mod process_state;
pub mod steel_vm;

// Lets the binary dump the tail call deopt census. Temporary.
#[doc(hidden)]
#[cfg(feature = "jit2")]
pub use crate::steel_vm::vm::jit::{deopt_census_enabled, dump_deopt_census};

#[cfg(test)]
mod tests;
pub(crate) mod values;

pub use self::{rerrs::SteelErr, rvals::SteelVal, stdlib::PRELUDE};
pub use crate::values::{HashMap, HashSet, Vector};
pub use im_lists::list::List;
pub use primitives::UnRecoverableResult;
pub use steel_derive::steel_quote;
pub use values::serde::{
    register_deserializer, register_serializer, steel_deserialize, steel_serialize,
};
pub use values::LambdaMetadataTable;
pub use values::RootToken;
pub use values::RootedSteelVal;

#[cfg(feature = "jit2")]
pub mod jit2;
