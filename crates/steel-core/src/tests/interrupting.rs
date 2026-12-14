// Interrupting a run at a known point, for tests. An interrupt from another thread after a
// while can land anywhere, the compile included, so tests interrupt from the run's own
// code, once it waits, or once long work in Rust has allocated far more than anything
// else would.

use crate::rvals::SteelVal;
use crate::steel_vm::engine::Engine;
use crate::steel_vm::register_fn::RegisterFn;

// `(interrupt!)` interrupts the engine, from its code, and `(tripwire)` makes a value that
// interrupts it when it's printed, for work in Rust that runs no code
pub(crate) fn interruptible(engine: &mut Engine) {
    #[derive(Clone)]
    struct Tripwire(crate::steel_vm::vm::ThreadStateController);
    impl crate::rvals::Custom for Tripwire {
        fn fmt(&self) -> Option<Result<String, core::fmt::Error>> {
            self.0.interrupt();
            Some(Ok("#<tripwire>".into()))
        }
    }

    let controller = engine.get_thread_state_controller();
    let tripped = controller.clone();
    engine.register_fn("interrupt!", move || controller.interrupt());
    engine.register_fn("tripwire", move || Tripwire(tripped.clone()));
}

// Runs `program`, which an interrupt has to end, leaving the engine running
// Resumed while the interrupter may still be sending it, which `resume` waits out.
pub(crate) fn interrupted(engine: &mut Engine, program: &str) {
    let error = engine.run(program.to_string()).unwrap_err().to_string();
    assert!(error.contains("Interrupted"), "{program}: {error}");
    // Until it's resumed, each run is stopped as it starts
    assert!(engine.run("(+ 1 2)").is_err(), "{program}: ran again before resuming");
    engine.get_thread_state_controller().resume();
    let after = engine.run("(+ 1 2)");
    assert!(
        matches!(after.as_deref(), Ok([SteelVal::IntV(3)])),
        "{program}: after resuming: {after:?}"
    );
}

// `interrupted`, with the interrupt sent once the run, or a thread or macro of its, waits
// in a builtin. A wait that spins instead never gets it, and the test times out.
pub(crate) fn interrupted_waiting(engine: &mut Engine, program: &str) {
    let controller = engine.get_thread_state_controller();
    let interrupter = std::thread::spawn(move || {
        while !controller.any_waiting() {
            std::thread::yield_now();
        }
        controller.interrupt();
    });
    interrupted(engine, program);
    interrupter.join().unwrap();
}

// `interrupted`, with the interrupt sent once the run has allocated 256 MB more: for long
// work in Rust, which no code of the run's is inside. If the interrupt doesn't stop it, a
// limit 1 GB further does, with an error that isn't an interrupt's.
#[cfg(feature = "memory-limits")]
pub(crate) fn interrupted_allocating(engine: &mut Engine, program: &str) {
    // A budget to count with
    engine.set_memory_limit(None).unwrap();
    let budget = engine.memory_budget().unwrap().clone();
    let start = budget.live();
    engine.set_memory_limit(Some(start + (1 << 30))).unwrap();
    let controller = engine.get_thread_state_controller();
    let interrupter = std::thread::spawn(move || {
        while budget.live() < start + (256 << 20) {
            std::thread::yield_now();
        }
        controller.interrupt();
    });
    interrupted(engine, program);
    interrupter.join().unwrap();
}
