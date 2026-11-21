// pub mod code_generator;
#[allow(clippy::module_inception)]
pub mod compiler;
pub mod constants;
pub mod map;
pub(crate) mod module_cache;
pub mod modules;
pub mod passes;
pub(crate) mod process_tables;
pub mod program;
pub(crate) mod session;

pub mod code_gen;
