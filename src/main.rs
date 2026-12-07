use std::error::Error;

use steel_interpreter::SteelCliArgs;

#[cfg(feature = "mimalloc")]
use mimalloc::MiMalloc;

#[cfg(all(feature = "mimalloc", not(feature = "memory-limits")))]
#[global_allocator]
static GLOBAL: MiMalloc = MiMalloc;

// Memory limits and profiling need every block to go through Dispatch
#[cfg(all(feature = "mimalloc", feature = "memory-limits"))]
#[global_allocator]
static GLOBAL: steel::steel_alloc::Dispatch<MiMalloc> =
    steel::steel_alloc::Dispatch::new(MiMalloc);

#[cfg(all(
    feature = "memory-limits",
    not(any(feature = "mimalloc", feature = "snmalloc"))
))]
#[global_allocator]
static GLOBAL: steel::steel_alloc::Dispatch = steel::steel_alloc::Dispatch::system();

#[cfg(feature = "snmalloc")]
#[global_allocator]
static GLOBAL: snmalloc_rs::SnMalloc = snmalloc_rs::SnMalloc;

fn main() -> Result<(), Box<dyn Error>> {
    steel_logger::init();
    // Later runs start from the boot image this one keeps
    steel::steel_vm::engine::Engine::enable_boot_image_cache(None);
    let clap_args = SteelCliArgs::parse();
    let result = steel_interpreter::run(clap_args);
    if steel::deopt_census_enabled() {
        steel::dump_deopt_census();
    }
    result?;
    Ok(())
}
