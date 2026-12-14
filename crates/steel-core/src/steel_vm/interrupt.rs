use std::sync::{
    atomic::{AtomicBool, Ordering},
    Arc,
};

use crate::steel_vm::{engine::Engine, ThreadStateController};
use crate::time::Duration;

pub struct InterruptHandler {
    controller: ThreadStateController,
    // The run being timed, numbered. Held while interrupting, so an interrupt can't
    // land on a later run, or after the run ended and `resume` was called.
    running: Arc<std::sync::Mutex<Option<u64>>>,
    runs: std::sync::atomic::AtomicU64,
    handle: std::thread::JoinHandle<()>,
    done: crossbeam_channel::Sender<()>,
    dropped: Arc<AtomicBool>,
}

impl Drop for InterruptHandler {
    fn drop(&mut self) {
        self.dropped.store(true, Ordering::Relaxed);
        self.handle.thread().unpark();
    }
}

impl InterruptHandler {
    pub fn new(engine: &mut Engine, timeout: Duration) -> Self {
        let controller = engine.get_thread_state_controller();
        let running = Arc::new(std::sync::Mutex::new(None));
        let dropped = Arc::new(AtomicBool::new(false));
        let (sender, receiver) = crossbeam_channel::bounded::<()>(16);

        let thread_handle = std::thread::spawn({
            let controller = controller.clone();
            let running = running.clone();
            let dropped = dropped.clone();
            move || {
                while !dropped.load(Ordering::Relaxed) {
                    std::thread::park();
                    // Runs that ended as their time ran out
                    while receiver.try_recv().is_ok() {}
                    let Some(run) = *running.lock().unwrap() else {
                        continue;
                    };

                    // Interrupted each `timeout` until the run ends. The second goes past
                    // handlers, so code that catches the first can't keep it going.
                    while let Err(_) = receiver.recv_timeout(timeout) {
                        let running = running.lock().unwrap();
                        if *running != Some(run) {
                            break;
                        }
                        controller.interrupt();
                    }
                }
            }
        });

        Self {
            controller,
            running,
            runs: std::sync::atomic::AtomicU64::new(0),
            handle: thread_handle,
            done: sender,
            dropped,
        }
    }

    pub fn run_with_timeout<F, R>(&self, f: F) -> R
    where
        F: FnOnce() -> R,
    {
        let run = self.runs.fetch_add(1, Ordering::Relaxed);
        *self.running.lock().unwrap() = Some(run);
        self.handle.thread().unpark();

        let res = (f)();

        let _ = self.done.try_send(());
        let mut running = self.running.lock().unwrap();
        *running = None;
        self.controller.resume();

        res
    }
}

#[test]
fn check_engine_timeout_infinite_loop() {
    let mut engine = Engine::new();

    let interrupt_handler = InterruptHandler::new(&mut engine, Duration::from_millis(500));

    let res = interrupt_handler.run_with_timeout(|| {
        engine.run(
            r#"

(define (loop)
    (loop))
(loop)
            "#,
        )
    });

    assert!(res.is_err());
}

#[test]
fn a_timeout_stops_code_that_catches_it() {
    let mut engine = Engine::new();

    engine
        .run(
            r#"
(define caught 0)
(define (loop) (loop))
(define (forever) (with-handler (lambda (e) (set! caught (+ caught 1)) (forever)) (loop)))
            "#,
        )
        .unwrap();
    // Compiled first, so the timer can only go off in the run
    let program = engine.emit_raw_program_no_path("(forever)").unwrap();

    let interrupt_handler = InterruptHandler::new(&mut engine, Duration::from_millis(200));
    let res = interrupt_handler.run_with_timeout(|| engine.run_raw_program(program));

    let error = res.unwrap_err();
    assert!(error.to_string().contains("Interrupted"), "{error}");
}

#[test]
fn check_engine_does_not_timeout() {
    let mut engine = Engine::new();

    // Far longer than any run, so it never goes off: a run that ends is its own result
    let interrupt_handler = InterruptHandler::new(&mut engine, Duration::from_secs(3600));

    let res = interrupt_handler.run_with_timeout(|| {
        engine.run(
            r#"
            (list 10 20 30 40)
            "#,
        )
    });

    assert!(res.is_ok());
}
