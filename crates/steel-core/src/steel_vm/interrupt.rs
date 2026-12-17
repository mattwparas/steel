use std::sync::{
    atomic::{AtomicBool, AtomicU64, AtomicU8, Ordering},
    Arc, Mutex, OnceLock, Weak,
};

use parking_lot::RwLock;

use super::vm::{
    SteelThread, HARD_INTERRUPT, INTERRUPTED, INTERRUPT_PENDING, STOP_REQUESTED, SUSPENDED,
};
use crate::compiler::compiler::Compiler;
use crate::rerrs::{ErrorKind, SteelErr};
use crate::rvals::Result;
use crate::steel_vm::engine::Engine;
use crate::time::{Duration, Instant};
use crate::values::closed::{current_mutator, MutatorState, Running};

// Flags that make the thread raise an interrupt at its next safepoint
const RAISES_INTERRUPT: u8 = INTERRUPT_PENDING | HARD_INTERRUPT;

// Clears the pending interrupt and returns it. After a second interrupt one is always
// returned, in case something swallowed it.
pub(super) fn take_interrupt(flags: &AtomicU8) -> Option<SteelErr> {
    if flags.load(Ordering::SeqCst) & RAISES_INTERRUPT == 0 {
        return None;
    }
    flags.fetch_and(!INTERRUPT_PENDING, Ordering::SeqCst);
    Some(interrupted_error())
}

fn interrupted_error() -> SteelErr {
    SteelErr::new(
        ErrorKind::Generic,
        format!(
            "Thread: {:?} - Interrupted by user",
            std::thread::current().id()
        ),
    )
}

// The interrupt for the current compile, if there is one. A compile's is never cleared,
// since a pass that fails falls back to another and would swallow it.
fn compile_interrupt() -> Option<Option<SteelErr>> {
    crate::compiler::session::COMPILE_INTERRUPTS.with(|x| {
        x.borrow().as_ref().map(|x| {
            (x.flags().load(Ordering::SeqCst) & (INTERRUPTED | HARD_INTERRUPT) != 0)
                .then(interrupted_error)
        })
    })
}

// Takes the interrupt for the current compile, or else the running thread's
pub(crate) fn take_current_interrupt() -> Option<SteelErr> {
    if let Some(compiling) = compile_interrupt() {
        return compiling;
    }
    take_interrupt(current_mutator()?.flags.get()?)
}

// Leaves the running thread's interrupt for the run to raise
pub(crate) fn current_interrupt_pending() -> bool {
    if let Some(compiling) = compile_interrupt() {
        return compiling.is_some();
    }
    current_mutator()
        .and_then(|mutator| mutator.flags.get().cloned())
        .is_some_and(|flags| flags.load(Ordering::SeqCst) & RAISES_INTERRUPT != 0)
}

// Calls `step` until it returns an answer, raising the thread's interrupt if one comes.
// `step` blocks until it has an answer or `wake` is called; an interrupt calls `wake`.
// A wake has to be remembered until `step` next blocks, or an interrupt that comes
// between the check and the block is missed.
pub(crate) fn wait_interruptibly<T>(
    wake: impl Fn() + Send + 'static,
    mut step: impl FnMut() -> Option<T>,
) -> Result<T> {
    struct Waking(Arc<MutatorState>, Option<Box<dyn Fn() + Send>>);
    impl Drop for Waking {
        fn drop(&mut self) {
            self.0.set_waker(self.1.take());
        }
    }

    let mutator = current_mutator();
    let flags = mutator.as_ref().and_then(|x| x.flags.get().cloned());
    // Set before the flags are read, so a later interrupt finds it
    let _waking = mutator.map(|mutator| {
        let outer = mutator.set_waker(Some(Box::new(wake)));
        Waking(mutator, outer)
    });
    loop {
        if let Some(error) = flags.as_deref().and_then(take_interrupt) {
            return Err(error);
        }
        if let Some(answer) = step() {
            return Ok(answer);
        }
    }
}

// Parks the thread until `poll` answers or `deadline` passes, which gives `None`.
// `poll` is called again each time the thread is unparked.
pub(crate) fn park_interruptibly<T>(
    deadline: Option<Instant>,
    mut poll: impl FnMut() -> Option<T>,
) -> Result<Option<T>> {
    let thread = std::thread::current();
    wait_interruptibly(
        move || thread.unpark(),
        || {
            if let Some(answer) = poll() {
                return Some(Some(answer));
            }
            match deadline {
                None => std::thread::park(),
                Some(deadline) => {
                    let now = Instant::now();
                    if now >= deadline {
                        return Some(None);
                    }
                    std::thread::park_timeout(deadline - now);
                }
            }
            None
        },
    )
}

// `select` blocks on its channels and on the receiver it's given, which an interrupt
// sends to, and returns `None` when that receiver was the one ready
pub(crate) fn select_interruptibly<T>(
    mut select: impl FnMut(&crossbeam_channel::Receiver<()>) -> Option<T>,
) -> Result<T> {
    let (wake, woken) = crossbeam_channel::bounded::<()>(1);
    // Kept here, since `wait_interruptibly` drops its copy outside a run
    let waking = wake.clone();
    let answer = wait_interruptibly(
        move || {
            let _ = waking.try_send(());
        },
        || select(&woken),
    );
    drop(wake);
    answer
}

#[derive(Clone, Default)]
pub struct ThreadStateController(Arc<ControllerState>);

#[derive(Default)]
struct ControllerState {
    // Shared with the thread's `MutatorState`, which reads it as it runs
    flags: Arc<AtomicU8>,
    // The thread this controls, once it has run something
    mutator: OnceLock<Arc<MutatorState>>,
    // Threads it spawned or was lent, which its interrupts reach
    spawned: Mutex<Vec<Spawned>>,
    // Held by whoever it's lent to
    lending: Arc<parking_lot::Mutex<()>>,
    // Held while an interrupt is delivered, so `resume` waits for it to finish
    delivering: parking_lot::Mutex<()>,
}

struct Spawned {
    controller: Weak<ControllerState>,
    // A copy of the thread that runs on each call (`make_thread`), which `resume` reaches
    reused: bool,
}

impl Spawned {
    fn controls_same_thread(&self, controller: &ThreadStateController) -> bool {
        core::ptr::eq(self.controller.as_ptr(), Arc::as_ptr(&controller.0))
    }
}

impl ThreadStateController {
    pub fn suspend(&self) {
        self.flags().fetch_or(SUSPENDED, Ordering::SeqCst);
        self.send_to_safepoint();
    }

    /// Stops the thread at its next safepoint, where its stack can be read,
    /// until `resume_from_safepoint`.
    pub fn pause_for_safepoint(&self) {
        self.mark_paused_for_safepoint();
        self.send_to_safepoint();
    }

    pub(super) fn mark_paused_for_safepoint(&self) {
        self.flags().fetch_or(STOP_REQUESTED, Ordering::SeqCst);
    }

    pub fn resume_from_safepoint(&self) {
        self.flags().fetch_and(!STOP_REQUESTED, Ordering::SeqCst);
    }

    /// Undoes `suspend`, leaving an interrupt for the thread to find.
    pub fn unsuspend(&self) {
        self.flags().fetch_and(!SUSPENDED, Ordering::SeqCst);
    }

    /// Undoes `suspend` and `interrupt`, waiting for an interrupt that is being delivered.
    /// Spawned threads stay interrupted.
    pub fn resume(&self) {
        let _sent = self.0.delivering.lock();
        self.flags().fetch_and(
            !(SUSPENDED | INTERRUPTED | INTERRUPT_PENDING | HARD_INTERRUPT),
            Ordering::SeqCst,
        );
        for reused in self.spawned_where(|x| x.reused) {
            reused.resume();
        }
    }

    /// Raises an error in the thread at its next safepoint, and in each thread it spawned.
    /// Handlers see the first interrupt; a second one skips them. Until `resume`, each new
    /// run is interrupted too.
    pub fn interrupt(&self) {
        let _sending = self.0.delivering.lock();
        let before = self
            .flags()
            .fetch_or(INTERRUPTED | INTERRUPT_PENDING, Ordering::SeqCst);
        if before & INTERRUPTED != 0 && before & INTERRUPT_PENDING == 0 {
            self.flags().fetch_or(HARD_INTERRUPT, Ordering::SeqCst);
        }
        self.deliver_interrupt();
    }

    pub(super) fn flags(&self) -> &AtomicU8 {
        &self.0.flags
    }

    pub(super) fn controls_same_thread(&self, other: &ThreadStateController) -> bool {
        Arc::ptr_eq(&self.0, &other.0)
    }

    // Wakes the thread and passes the interrupt on to its spawned threads, hard or not as
    // it is here
    fn deliver_interrupt(&self) {
        self.send_to_safepoint();
        if let Some(mutator) = self.0.mutator.get() {
            mutator.wake();
        }
        let hard = self.flags().load(Ordering::SeqCst) & HARD_INTERRUPT;
        for spawned in self.spawned_where(|_| true) {
            spawned.mark_interrupted(hard);
            spawned.deliver_interrupt();
        }
    }

    fn mark_interrupted(&self, hard: u8) {
        self.flags()
            .fetch_or(INTERRUPTED | INTERRUPT_PENDING | hard, Ordering::SeqCst);
    }

    pub(super) fn hard_interrupted(&self) -> bool {
        self.flags().load(Ordering::SeqCst) & HARD_INTERRUPT != 0
    }

    // Keeps the controller of a thread it spawned, which starts interrupted if this one is
    #[cfg(feature = "sync")]
    pub(crate) fn adopt_spawned(&self, spawned: &ThreadStateController) {
        self.adopt(spawned, false);
    }

    // Keeps the controller of a copy of this thread that runs on each call
    #[cfg(feature = "sync")]
    pub(super) fn adopt_reused(&self, reused: &ThreadStateController) {
        self.adopt(reused, true);
    }

    // Returns false if it was adopted already
    fn adopt(&self, child: &ThreadStateController, reused: bool) -> bool {
        let mut threads = self.0.spawned.lock().unwrap();
        threads.retain(|x| x.controller.strong_count() > 0);
        // A kernel lent again, in a nested compile
        if threads.iter().any(|x| x.controls_same_thread(child)) {
            return false;
        }
        threads.push(Spawned {
            controller: Arc::downgrade(&child.0),
            reused,
        });
        // After the push, so a later interrupt finds it in the list
        let flags = self.flags().load(Ordering::SeqCst);
        if flags & INTERRUPTED != 0 {
            child.mark_interrupted(flags & HARD_INTERRUPT);
        }
        true
    }

    fn has_adopted(&self, child: &ThreadStateController) -> bool {
        self.0
            .spawned
            .lock()
            .unwrap()
            .iter()
            .any(|x| x.controls_same_thread(child))
    }

    // Adopts `child`, such as a shared kernel's engine, until the guard is dropped, which
    // resumes it. Another controller lending it waits until then.
    fn lend_to(&self, child: ThreadStateController) -> Option<Lent> {
        if self.has_adopted(&child) {
            // Lent already, by an outer compile
            return None;
        }
        let lent = child.0.lending.lock_arc();
        child.resume();
        self.adopt(&child, true).then(|| Lent {
            parent: self.clone(),
            child,
            _lent: lent,
        })
    }

    fn spawned_where(&self, keep: impl Fn(&Spawned) -> bool) -> Vec<ThreadStateController> {
        self.0
            .spawned
            .lock()
            .unwrap()
            .iter()
            .filter(|x| keep(x))
            .filter_map(|x| x.controller.upgrade().map(ThreadStateController))
            .collect()
    }

    // Called as an outermost run starts. An interrupt that hasn't been
    // undone stops it too.
    pub(super) fn starting_run(&self) {
        if self.flags().load(Ordering::Relaxed) & INTERRUPTED != 0 {
            self.flags().fetch_or(INTERRUPT_PENDING, Ordering::SeqCst);
        }
    }

    // Jitted code doesn't look at the flags. This gets a thread that is in
    // some out to where it does.
    fn send_to_safepoint(&self) {
        if let Some(mutator) = self.0.mutator.get() {
            mutator.send_to_safepoint();
        }
    }

    // Called by the thread itself as it starts a run. A request made before
    // the run started found no thread to send anywhere.
    #[inline]
    pub(super) fn entered(&self, running: &Running, #[allow(unused)] thread: *mut SteelThread) {
        if self.0.mutator.get().is_none() {
            let _ = self.0.mutator.set(running.state().clone());
        }
        if running.state().flags.get().is_none() {
            let _ = running.state().flags.set(self.0.flags.clone());
        }
        #[cfg(feature = "jit2")]
        if self.flags().load(Ordering::SeqCst) != 0 {
            unsafe {
                (*thread).native_stack_limit = crate::values::closed::CHECK_IN_STACK_LIMIT;
            }
        }
    }
}

struct Lent {
    parent: ThreadStateController,
    child: ThreadStateController,
    // Released after drop resumes the child
    _lent: parking_lot::ArcMutexGuard<parking_lot::RawMutex, ()>,
}

impl Drop for Lent {
    fn drop(&mut self) {
        self.parent
            .0
            .spawned
            .lock()
            .unwrap()
            .retain(|x| !x.controls_same_thread(&self.child));
        self.child.resume();
    }
}

// Sets the controller whose interrupts stop compiles on this thread, and puts back the
// one before on drop. Macros run in the kernel's engine, which is lent to the controller
// for the compile.
pub(crate) struct CompileGuard {
    outer: Option<ThreadStateController>,
    // Given back after the outer controller is put back
    _kernel: Option<Lent>,
}

impl Drop for CompileGuard {
    fn drop(&mut self) {
        let outer = self.outer.take();
        crate::compiler::session::COMPILE_INTERRUPTS.with(|x| *x.borrow_mut() = outer);
    }
}

impl CompileGuard {
    fn set(controller: Option<ThreadStateController>, kernel: Option<Lent>) -> Self {
        CompileGuard {
            outer: crate::compiler::session::COMPILE_INTERRUPTS.with(|x| x.replace(controller)),
            _kernel: kernel,
        }
    }

    // Every compile goes through this
    pub(crate) fn enter(controller: ThreadStateController, compiler: &RwLock<Compiler>) -> Self {
        // Only for this compile, since cloned engines share the kernel
        let kernel = compiler
            .read()
            .kernel
            .as_ref()
            .map(|kernel| kernel.engine.get_thread_state_controller());
        let kernel = kernel.and_then(|kernel| controller.lend_to(kernel));
        controller.starting_run();
        Self::set(Some(controller), kernel)
    }

    pub(crate) fn for_thread(thread: &SteelThread) -> Self {
        Self::enter(thread.synchronizer.state.clone(), &thread.compiler)
    }

    // For what's shared by every engine, like the boot image or a kernel. An engine's
    // interrupt shouldn't break it for the others.
    pub(crate) fn uninterrupted() -> Self {
        Self::set(Some(ThreadStateController::default()), None)
    }

    // A run inside a compile has its own interrupts
    pub(crate) fn for_run() -> Self {
        Self::set(None, None)
    }
}

pub struct InterruptHandler {
    controller: ThreadStateController,
    // The number of the run being timed. Held while interrupting, so an interrupt can't
    // reach a later run.
    running: Arc<Mutex<Option<u64>>>,
    runs: AtomicU64,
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

// Interrupts `run` if it's still the one being timed. False once it has ended.
fn interrupt_if_still_running(
    running: &Mutex<Option<u64>>,
    controller: &ThreadStateController,
    run: u64,
) -> bool {
    let running = running.lock().unwrap();
    if *running != Some(run) {
        return false;
    }
    controller.interrupt();
    true
}

impl InterruptHandler {
    pub fn new(engine: &mut Engine, timeout: Duration) -> Self {
        let controller = engine.get_thread_state_controller();
        let running = Arc::new(Mutex::new(None));
        let dropped = Arc::new(AtomicBool::new(false));
        let (sender, receiver) = crossbeam_channel::bounded::<()>(16);

        let thread_handle = std::thread::spawn({
            let controller = controller.clone();
            let running = running.clone();
            let dropped = dropped.clone();
            move || {
                while !dropped.load(Ordering::Relaxed) {
                    std::thread::park();
                    while receiver.try_recv().is_ok() {}
                    let Some(run) = *running.lock().unwrap() else {
                        continue;
                    };

                    // Interrupt every `timeout` until the run ends. The second interrupt skips
                    // handlers.
                    while receiver.recv_timeout(timeout).is_err() {
                        if !interrupt_if_still_running(&running, &controller, run) {
                            break;
                        }
                    }
                }
            }
        });

        Self {
            controller,
            running,
            runs: AtomicU64::new(0),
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

#[cfg(test)]
impl ThreadStateController {
    // Whether its thread waits in `wait_interruptibly`
    pub(crate) fn is_waiting(&self) -> bool {
        self.0
            .mutator
            .get()
            .is_some_and(|mutator| mutator.is_waiting())
    }

    pub(crate) fn any_waiting(&self) -> bool {
        self.is_waiting()
            || self
                .spawned_where(|_| true)
                .iter()
                .any(|child| child.any_waiting())
    }

    #[cfg(feature = "sync")]
    pub(crate) fn spawned_len(&self) -> usize {
        self.0.spawned.lock().unwrap().len()
    }

    fn is_interrupted(&self) -> bool {
        self.flags().load(Ordering::SeqCst) & INTERRUPTED != 0
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::rvals::SteelVal;

    #[test]
    fn a_kernel_is_lent_to_one_engine_at_a_time() {
        let kernel = ThreadStateController::default();
        let (first, second) = (
            ThreadStateController::default(),
            ThreadStateController::default(),
        );

        let lent = first.lend_to(kernel.clone()).unwrap();
        assert!(kernel.0.lending.try_lock().is_none(), "lent twice at once");
        assert!(
            first.lend_to(kernel.clone()).is_none(),
            "lent again by an outer compile"
        );
        second.interrupt();
        assert!(!kernel.is_interrupted());
        first.interrupt();
        assert!(kernel.is_interrupted());

        drop(lent);
        assert!(kernel.0.lending.try_lock().is_some());
        assert!(!kernel.is_interrupted());
        let _lent = second.lend_to(kernel.clone()).unwrap();
        assert!(kernel.is_interrupted());
    }

    #[test]
    fn a_timeout_does_not_reach_a_later_run() {
        let controller = ThreadStateController::default();
        let running = Mutex::new(Some(2));
        assert!(!interrupt_if_still_running(&running, &controller, 1));
        assert!(!controller.is_interrupted());
        assert!(interrupt_if_still_running(&running, &controller, 2));
        assert!(controller.is_interrupted());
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
        // Compiled first so the timer goes off during the run
        let program = engine.emit_raw_program_no_path("(forever)").unwrap();

        let interrupt_handler = InterruptHandler::new(&mut engine, Duration::from_millis(200));
        let res = interrupt_handler.run_with_timeout(|| engine.run_raw_program(program));

        let error = res.unwrap_err();
        assert!(error.to_string().contains("Interrupted"), "{error}");
        // The handler saw the first interrupt and the second skipped it
        assert_eq!(engine.run("caught").unwrap(), vec![SteelVal::IntV(1)]);
    }

    #[test]
    fn check_engine_does_not_timeout() {
        let mut engine = Engine::new();

        // Long enough to never go off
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
}
