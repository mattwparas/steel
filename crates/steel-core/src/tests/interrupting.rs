use crate::rvals::SteelVal;
use crate::steel_vm::engine::Engine;
use crate::steel_vm::register_fn::RegisterFn;

// An interrupt sent after a sleep can land in the compile, so tests interrupt at a known
// point. `(tripwire)` interrupts the engine when it is printed.
pub(crate) fn register_interrupt_functions(engine: &mut Engine) {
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

pub(crate) fn assert_interrupted(engine: &mut Engine, program: &str) {
    let error = engine.run(program.to_string()).unwrap_err().to_string();
    assert!(error.contains("Interrupted"), "{program}: {error}");
    assert!(engine.run("(+ 1 2)").is_err(), "{program}: ran again before resuming");
    engine.get_thread_state_controller().resume();
    let after = engine.run("(+ 1 2)");
    assert!(
        matches!(after.as_deref(), Ok([SteelVal::IntV(3)])),
        "{program}: after resuming: {after:?}"
    );
}

// A wait that spins instead of waiting never gets the interrupt, and the test times out
pub(crate) fn assert_interrupted_once_waiting(engine: &mut Engine, program: &str) {
    let controller = engine.get_thread_state_controller();
    let interrupter = std::thread::spawn(move || {
        while !controller.any_waiting() {
            std::thread::yield_now();
        }
        controller.interrupt();
    });
    assert_interrupted(engine, program);
    interrupter.join().unwrap();
}

// For long work in Rust that runs no code. If the interrupt doesn't stop it, the 1 GB limit
// does, with an error that isn't an interrupt.
#[cfg(feature = "memory-limits")]
pub(crate) fn assert_interrupted_once_allocating(engine: &mut Engine, program: &str) {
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
    assert_interrupted(engine, program);
    interrupter.join().unwrap();
}
