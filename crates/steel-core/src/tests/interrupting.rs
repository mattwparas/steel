use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::Arc;

use crate::rvals::SteelVal;
use crate::steel_vm::engine::Engine;
use crate::steel_vm::register_fn::RegisterFn;
use crate::tests::last_value;

// Waits on a completer nobody completes
pub(crate) const BLOCK_FOREVER: &str =
    "(let ([c (make-completer)]) (block-on (completer-future c)) c)";

// An interrupt sent after a sleep can land in the compile, so tests interrupt at a known
// point. `(tripwire)` interrupts the engine when it is printed.
pub(crate) fn register_interrupt_functions(engine: &mut Engine) {
    #[derive(Clone)]
    struct Tripwire(crate::steel_vm::ThreadStateController);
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

// A thread that runs `action` once `ready` holds. Dropping it stops the thread, so a test
// that fails first doesn't leave it spinning.
pub(crate) struct WhenReady {
    stop: Arc<AtomicBool>,
    thread: Option<std::thread::JoinHandle<()>>,
}

pub(crate) fn spawn_when_ready(
    ready: impl Fn() -> bool + Send + 'static,
    action: impl FnOnce() + Send + 'static,
) -> WhenReady {
    let stop = Arc::new(AtomicBool::new(false));
    let stopped = stop.clone();
    let thread = std::thread::spawn(move || {
        while !ready() {
            if stopped.load(Ordering::SeqCst) {
                return;
            }
            std::thread::yield_now();
        }
        action();
    });
    WhenReady {
        stop,
        thread: Some(thread),
    }
}

impl Drop for WhenReady {
    fn drop(&mut self) {
        self.stop.store(true, Ordering::SeqCst);
        if let Some(thread) = self.thread.take() {
            let _ = thread.join();
        }
    }
}

pub(crate) fn assert_interrupted(engine: &mut Engine, program: &str) {
    let error = engine.run(program.to_string()).unwrap_err().to_string();
    assert!(error.contains("Interrupted"), "{program}: {error}");
    assert!(
        engine.run("(+ 1 2)").is_err(),
        "{program}: ran again before resuming"
    );
    engine.get_thread_state_controller().resume();
    let after = engine.run("(+ 1 2)");
    assert!(
        matches!(after.as_deref(), Ok([SteelVal::IntV(3)])),
        "{program}: after resuming: {after:?}"
    );
}

// A wait that spins instead of waiting never gets the interrupt, and the test hangs
pub(crate) fn assert_interrupted_once_waiting(engine: &mut Engine, program: &str) {
    let controller = engine.get_thread_state_controller();
    let waiting = controller.clone();
    let _interrupter = spawn_when_ready(
        move || waiting.any_waiting(),
        move || controller.interrupt(),
    );
    assert_interrupted(engine, program);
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
    let _interrupter = spawn_when_ready(
        move || budget.live() >= start + (256 << 20),
        move || controller.interrupt(),
    );
    assert_interrupted(engine, program);
}

#[test]
fn code_that_catches_interrupts_is_stopped_by_the_next_one() {
    let mut engine = Engine::new_sandboxed();
    register_interrupt_functions(&mut engine);
    last_value(
        &mut engine,
        "(define caught 0)
         (define (spin n) (spin (+ n 1)))
         (define (forever)
           (with-handler (lambda (e) (set! caught (+ caught 1)) (forever))
             (interrupt!)
             (spin 0)))",
    );
    assert_interrupted(&mut engine, "(forever)");
    // The first interrupt goes to the handler, the second past it
    assert_eq!(last_value(&mut engine, "caught"), SteelVal::IntV(1));
}

#[test]
fn dynamic_wind_exits_run_on_an_interrupt() {
    let mut engine = Engine::new_sandboxed();
    register_interrupt_functions(&mut engine);
    last_value(
        &mut engine,
        "(define left #false) (define (spin n) (spin (+ n 1)))",
    );
    assert_interrupted(
        &mut engine,
        "(dynamic-wind (lambda () #false)
                       (lambda () (interrupt!) (spin 0))
                       (lambda () (set! left #true)))",
    );
    assert_eq!(last_value(&mut engine, "left"), SteelVal::BoolV(true));
}

#[cfg(feature = "sync")]
#[test]
fn interrupts_reach_spawned_threads() {
    let mut engine = Engine::new_sandboxed();
    register_interrupt_functions(&mut engine);
    last_value(
        &mut engine,
        "(define (spin n) (spin (+ n 1)))
         (define spinner (spawn-native-thread (lambda () (spin 0))))",
    );
    assert_interrupted(&mut engine, "(interrupt!) (spin 0)");
    // Resuming the engine doesn't resume its threads
    let error = crate::tests::error_message(&mut engine, "(thread-join! spinner)");
    assert!(error.contains("Interrupted"), "{error}");
}

#[test]
fn waits_are_interrupted() {
    let mut engine = Engine::new_sandboxed();
    engine
        .run(
            "(require-builtin steel/time)
             (define channel (channels/new))
             (define completer (make-completer))",
        )
        .unwrap();
    for program in [
        "(time/sleep-ms 1000000000000000)",
        "(channel/recv (channels-receiver channel))",
        "(block-on (completer-future completer))",
        "(receivers-select (channels-receiver channel))",
        #[cfg(feature = "sync")]
        "(will-execute (make-will-executor))",
    ] {
        assert_interrupted_once_waiting(&mut engine, program);
    }
}

// `(gate!)` waits until the test opens it, ignoring interrupts
#[cfg(feature = "sync")]
fn register_gate(engine: &mut Engine) -> std::sync::mpsc::Sender<()> {
    let (open, gate) = std::sync::mpsc::channel::<()>();
    let gate = std::sync::Mutex::new(gate);
    engine.register_fn("gate!", move || {
        let _ = gate.lock().unwrap().recv();
    });
    open
}

// The thread holds the lock behind a closed gate, so each wait here can only end by its
// own interrupt check
#[cfg(feature = "sync")]
#[test]
fn joins_and_locks_are_interrupted() {
    let mut engine = Engine::new_sandboxed();
    let holding = Arc::new(AtomicBool::new(false));
    engine.register_fn("holding!", {
        let holding = holding.clone();
        move || holding.store(true, Ordering::SeqCst)
    });
    let open = register_gate(&mut engine);
    last_value(
        &mut engine,
        "(define lock (mutex))
         (define holder
           (spawn-native-thread
             (lambda () (let ([held (lock-acquire! lock)]) (holding!) (gate!) held))))",
    );
    let controller = engine.get_thread_state_controller();
    for program in ["(thread-join! holder)", "(lock-acquire! lock)"] {
        let (holding, waiting, interrupted) =
            (holding.clone(), controller.clone(), controller.clone());
        let _interrupter = spawn_when_ready(
            move || holding.load(Ordering::SeqCst) && waiting.is_waiting(),
            move || interrupted.interrupt(),
        );
        assert_interrupted(&mut engine, program);
    }
    open.send(()).unwrap();
}

// The thread lets each wait end only once the engine is in it
#[cfg(feature = "sync")]
#[test]
fn waits_still_finish() {
    let mut engine = Engine::new_sandboxed();
    let open = register_gate(&mut engine);
    last_value(
        &mut engine,
        "(define channel (channels/new))
         (define lock (mutex))
         (define worker
           (spawn-native-thread
             (lambda ()
               (let ([held (lock-acquire! lock)])
                 (gate!)
                 (channel/send (channels-sender channel) 7)
                 (gate!)
                 (lock-release! held)
                 8))))",
    );
    let controller = engine.get_thread_state_controller();
    for (program, expected) in [
        ("(channel/recv (channels-receiver channel))", 7),
        ("(lock-acquire! lock) (thread-join! worker)", 8),
    ] {
        let (waiting, open) = (controller.clone(), open.clone());
        let _opener =
            spawn_when_ready(move || waiting.is_waiting(), move || open.send(()).unwrap());
        assert_eq!(last_value(&mut engine, program), SteelVal::IntV(expected));
    }
}

// A boxed function runs on a copy of the thread
#[cfg(feature = "sync")]
#[test]
fn boxed_functions_are_interrupted() {
    let mut engine = Engine::new();
    register_interrupt_functions(&mut engine);
    last_value(
        &mut engine,
        "(require-builtin steel/time)
         (define (spin n) (spin (+ n 1)))
         (define spinning (#%closure->boxed-function (lambda () (interrupt!) (spin 0))))
         (define sleeping (#%closure->boxed-function (lambda () (time/sleep-ms 1000000000000000))))",
    );
    assert_interrupted(&mut engine, "(spinning)");
    assert_interrupted_once_waiting(&mut engine, "(sleeping)");

    engine
        .run("(define quick (#%closure->boxed-function (lambda () 42)))")
        .unwrap();
    let controller = engine.get_thread_state_controller();
    controller.interrupt();
    controller.resume();
    assert_eq!(engine.run("(quick)").unwrap(), vec![SteelVal::IntV(42)]);
}

#[cfg(feature = "sync")]
#[test]
fn threads_spawned_while_interrupted_are_interrupted() {
    let mut engine = Engine::new_sandboxed();
    register_interrupt_functions(&mut engine);
    last_value(
        &mut engine,
        "(define (spin n) (spin (+ n 1))) (define child #false)",
    );
    last_value(
        &mut engine,
        "(with-handler (lambda (e) (set! child (spawn-native-thread (lambda () (spin 0)))))
           (interrupt!)
           (spin 0))",
    );
    engine.get_thread_state_controller().resume();
    let error = crate::tests::error_message(&mut engine, "(thread-join! child)");
    assert!(error.contains("Interrupted"), "{error}");
}

#[cfg(feature = "sync")]
#[test]
fn finished_threads_are_forgotten() {
    let mut engine = Engine::new_sandboxed();
    last_value(
        &mut engine,
        "(define (go n)
           (when (> n 0)
             (thread-join! (spawn-native-thread (lambda () 1)))
             (go (- n 1))))
         (go 300)",
    );
    // A joined thread can still be counted until the next spawn looks, so this allows
    // for some, but far fewer than were spawned
    let kept = engine.get_thread_state_controller().spawned_len();
    assert!(kept < 300 / 2, "kept {kept} threads");
}

#[test]
fn expanding_is_interrupted() {
    // Procedural macros run in the kernel's engine
    let waiting_macro = format!("(define-syntax m (lambda (stx) {BLOCK_FOREVER} #'1))");
    for program in [
        format!("{waiting_macro} (m)"),
        format!(
            "(require (for-syntax \"steel/require-transform\"))
             (define-syntax bad (make-require-transformer (lambda (stx) {BLOCK_FOREVER} stx)))
             (require (bad))"
        ),
        format!("(eval '(begin {waiting_macro} (m)))"),
        format!("(eval-string {:?})", format!("{waiting_macro} (m)")),
        format!("(#%expand '(begin {waiting_macro} (m)))"),
        format!("{waiting_macro} (define (f) (eval '(m))) (f)"),
    ] {
        assert_interrupted_once_waiting(&mut Engine::new_sandboxed(), &program);
    }

    // Expansion in Rust, with no code running
    #[cfg(feature = "memory-limits")]
    assert_interrupted_once_allocating(
        &mut Engine::new_sandboxed(),
        "(define-syntax m (syntax-rules () [(_ x) (m (x x))])) (m 1)",
    );
}

// Engines cloned from one share its kernel
#[test]
fn an_interrupted_copy_does_not_stop_the_others() {
    let mut template = Engine::new_sandboxed();
    for program in [
        BLOCK_FOREVER.to_string(),
        format!("(define-syntax m (lambda (stx) {BLOCK_FOREVER} #'1)) (m)"),
    ] {
        let mut copy = template.clone();
        assert_interrupted_once_waiting(&mut copy, &program);
        drop(copy);
        assert_eq!(
            last_value(
                &mut template,
                "(define-syntax two (lambda (stx) #'2)) (+ 1 (two))"
            ),
            SteelVal::IntV(3),
            "after {program}"
        );
    }
}

#[test]
fn printing_deep_and_shared_hash_maps() {
    let mut engine = Engine::new_sandboxed();
    last_value(
        &mut engine,
        "(define (dbl x n) (if (= n 0) x (dbl (hash 1 x 2 x) (- n 1))))
         (define (dbls x n) (if (= n 0) x (dbls (hashset x (list x)) (- n 1))))
         (define (nest n acc) (if (= n 0) acc (nest (- n 1) (hash 1 acc))))",
    );
    // Ports check for interrupts themselves, and `value->string` writes to none
    register_interrupt_functions(&mut engine);
    assert_interrupted(&mut engine, "(value->string (list (tripwire) (dbl 'a 40)))");
    assert_interrupted(
        &mut engine,
        "(value->string (list (tripwire) (dbls 'a 40)))",
    );
    let message = last_value(
        &mut engine,
        "(with-handler (lambda (e) (error-object-message e)) (+ 1 (nest 2500 1)))",
    );
    assert!(
        matches!(&message, SteelVal::StringV(s) if s.contains("...")),
        "{message}"
    );
    assert_eq!(
        last_value(
            &mut engine,
            "(value->string (list (hash \"s\" (hash 1 '(1 2)))))"
        ),
        SteelVal::StringV(
            "'(#<hashmap {\n    \"s\": #<hashmap {\n        1: '(1 2),\n    }>,\n}>)".into()
        )
    );
}
