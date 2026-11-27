//! Waiting on futures, being told when one is ready, and making them from Steel
//! (`STEEL_FUTURES_PLAN.md`).

use alloc::sync::Arc;
use core::future::Future;
use core::pin::Pin;
use core::sync::atomic::{AtomicBool, Ordering};
use core::task::{Context, Poll, Waker};
use std::time::{Duration, Instant};

use crate::rvals::cycles::BreadthFirstSearchSteelValVisitor;
use futures_util::future::Shared;
use parking_lot::Mutex;
use steel_derive::native;

use crate::gc::Gc;
use crate::rerrs::{ErrorKind, SteelErr};
use crate::rvals::{
    BoxedFutureResult, Custom, FromSteelVal, FutureResult, IntoSteelVal, Result, SteelVal,
};
use crate::stop;
use crate::values::structs::SteelResult;

fn future_of<'a>(value: &'a SteelVal, who: &str) -> Result<&'a Gc<FutureResult>> {
    match value {
        SteelVal::FutureV(f) => Ok(f),
        other => stop!(TypeMismatch => "{}: expected a future, found: {}", who, other),
    }
}

// Polls `fut` once with `waker`, or gives the value it already finished with
fn poll_with(fut: &mut Shared<BoxedFutureResult>, waker: &Waker) -> Option<Result<SteelVal>> {
    if let Some(output) = fut.peek() {
        return Some(output.clone());
    }
    match Pin::new(fut).poll(&mut Context::from_waker(waker)) {
        Poll::Ready(r) => Some(r),
        Poll::Pending => None,
    }
}

// Wakes a thread parked in `wait`
struct ThreadWaker {
    thread: std::thread::Thread,
    woken: AtomicBool,
}

impl std::task::Wake for ThreadWaker {
    fn wake(self: Arc<Self>) {
        self.wake_by_ref()
    }

    fn wake_by_ref(self: &Arc<Self>) {
        self.woken.store(true, Ordering::Release);
        self.thread.unpark();
    }
}

/// Waits for `fut` on this thread, parked until its waker is woken. `None` once `timeout`
/// passes; the future can still be waited on again.
pub(crate) fn wait(fut: &FutureResult, timeout: Option<Duration>) -> Option<Result<SteelVal>> {
    let mut fut = fut.clone().into_shared();
    let state = Arc::new(ThreadWaker {
        thread: std::thread::current(),
        woken: AtomicBool::new(false),
    });
    let waker = Waker::from(state.clone());
    let deadline = timeout.map(|t| Instant::now() + t);
    loop {
        if let Some(result) = poll_with(&mut fut, &waker) {
            return Some(result);
        }
        while !state.woken.swap(false, Ordering::AcqRel) {
            match deadline {
                None => std::thread::park(),
                Some(deadline) => {
                    let now = Instant::now();
                    if now >= deadline {
                        return None;
                    }
                    std::thread::park_timeout(deadline - now);
                }
            }
        }
    }
}

/// Returns the value of `future` if it's ready, else `pending`, so a future that finished
/// with `#f` can be told from one that hasn't finished. A future that failed raises its
/// error.
///
/// (future-poll future pending) -> any/c
///
/// * future : future?
/// * pending : any/c
///
/// # Examples
///
/// ```scheme
/// > (define pending (list 'pending))
/// > (future-poll (ready-future #f) pending) ;; => #f
/// > (define waiting (make-completer))
/// > (eq? (future-poll (completer-future waiting) pending) pending) ;; => #t
/// ```
#[native(name = "future-poll", arity = Exact(2))]
pub fn future_poll(args: &[SteelVal]) -> Result<SteelVal> {
    let fut = future_of(&args[0], "future-poll")?;
    let mut shared = fut.unwrap().into_shared();
    match poll_with(&mut shared, futures_task::noop_waker_ref()) {
        Some(result) => result,
        None => Ok(args[1].clone()),
    }
}

/// Returns `#t` if `future` has finished, with a value or an error.
///
/// (future-ready? future) -> bool?
///
/// * future : future?
#[native(name = "future-ready?", arity = Exact(1))]
pub fn future_ready(args: &[SteelVal]) -> Result<SteelVal> {
    let fut = future_of(&args[0], "future-ready?")?;
    let mut shared = fut.unwrap().into_shared();
    Ok(SteelVal::BoolV(
        poll_with(&mut shared, futures_task::noop_waker_ref()).is_some(),
    ))
}

/// Waits for `future` and returns its value, raising its error if it failed. The thread
/// sleeps until the future says it can make progress, rather than polling it in a loop.
///
/// With a timeout in milliseconds, returns `timed-out` if the future hasn't finished by then;
/// it can still be waited on again.
///
/// (block-on future) -> any/c
/// (block-on future timeout-ms timed-out) -> any/c
///
/// * future : future?
/// * timeout-ms : (and/c int? (>=/c 0))
/// * timed-out : any/c
///
/// # Examples
///
/// ```scheme
/// > (block-on (ready-future 10)) ;; => 10
/// > (define waiting (make-completer))
/// > (block-on (completer-future waiting) 5 'timed-out) ;; => 'timed-out
/// ```
#[native(name = "block-on", arity = AtLeast(1))]
pub fn block_on(args: &[SteelVal]) -> Result<SteelVal> {
    let fut = future_of(&args[0], "block-on")?;
    let timeout = match args {
        [_] => None,
        [_, SteelVal::IntV(ms), _] if *ms >= 0 => Some(Duration::from_millis(*ms as u64)),
        [_, other, _] => {
            stop!(TypeMismatch => "block-on: expected a timeout in milliseconds, found: {}", other)
        }
        _ => {
            stop!(ArityMismatch => "block-on: expects a future, or a future, a timeout and a value for a timeout, found {} arguments", args.len())
        }
    };
    match wait(fut, timeout) {
        Some(result) => result,
        None => Ok(args[2].clone()),
    }
}

/// Returns a future that has finished with `value`.
///
/// (ready-future value) -> future?
///
/// * value : any/c
#[native(name = "ready-future", arity = Exact(1))]
pub fn ready_future(args: &[SteelVal]) -> Result<SteelVal> {
    let value = args[0].clone();
    Ok(SteelVal::FutureV(Gc::new(FutureResult::new(Box::pin(
        async move { Ok(value) },
    )))))
}

// An error object as the error it is, anything else as an error saying what it is
fn as_error(value: &SteelVal) -> SteelErr {
    SteelErr::from_steelval(value).unwrap_or_else(|_| {
        let message = match value {
            SteelVal::StringV(s) => s.to_string(),
            other => other.to_string(),
        };
        SteelErr::new(ErrorKind::Generic, message)
    })
}

/// Returns a future that has failed with `error`: an error object, or anything else, whose
/// printed form becomes the error's message.
///
/// (failed-future error) -> future?
///
/// * error : any/c
#[native(name = "failed-future", arity = Exact(1))]
pub fn failed_future(args: &[SteelVal]) -> Result<SteelVal> {
    let error = as_error(&args[0]);
    Ok(SteelVal::FutureV(Gc::new(FutureResult::new(Box::pin(
        async move { Err(error) },
    )))))
}

// --- Completers ------------------------------------------------------------------------------

/// What a completer and its future share: the result once there is one, and the wakers of
/// whoever waits for it.
#[derive(Default)]
pub struct CompleterState {
    result: Option<Result<SteelVal>>,
    wakers: Vec<Waker>,
    // Every handle on the completer is gone
    abandoned: bool,
}

pub type Held = Arc<Mutex<CompleterState>>;

/// The value a completer holds, for the collector
pub(crate) fn held_value(held: &Held) -> Option<SteelVal> {
    match &held.lock().result {
        Some(Ok(value)) => Some(value.clone()),
        _ => None,
    }
}

fn finish(held: &Held, result: Result<SteelVal>) -> bool {
    let wakers = {
        let mut state = held.lock();
        if state.result.is_some() {
            return false;
        }
        state.result = Some(result);
        core::mem::take(&mut state.wakers)
    };
    for waker in wakers {
        waker.wake();
    }
    true
}

struct CompleterFuture(Held);

impl Future for CompleterFuture {
    type Output = Result<SteelVal>;

    fn poll(self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Self::Output> {
        let mut state = self.0.lock();
        if let Some(result) = &state.result {
            return Poll::Ready(result.clone());
        }
        if state.abandoned {
            return Poll::Ready(Err(SteelErr::new(
                ErrorKind::Generic,
                "the completer of this future was dropped before completing it".to_string(),
            )));
        }
        if !state.wakers.iter().any(|w| w.will_wake(cx.waker())) {
            state.wakers.push(cx.waker().clone());
        }
        Poll::Pending
    }
}

// Marks the completer abandoned once the last handle on it goes, so its future fails rather
// than waiting for ever
struct CompleterHandle(Held);

impl Drop for CompleterHandle {
    fn drop(&mut self) {
        let wakers = {
            let mut state = self.0.lock();
            if state.result.is_some() {
                return;
            }
            state.abandoned = true;
            core::mem::take(&mut state.wakers)
        };
        for waker in wakers {
            waker.wake();
        }
    }
}

/// The writing end of a future, made by `make-completer`.
#[derive(Clone)]
pub struct Completer {
    handle: Arc<CompleterHandle>,
    future: SteelVal,
}

impl Custom for Completer {
    fn gc_visit_children(&self, context: &mut crate::values::closed::MarkAndSweepContext) {
        if let Some(value) = held_value(&self.handle.0) {
            context.push_back(value);
        }
        context.push_back(self.future.clone());
    }
}

fn completer_of(value: &SteelVal, who: &str) -> Result<Completer> {
    Completer::from_steelval(value).map_err(|_| {
        SteelErr::new(
            ErrorKind::TypeMismatch,
            format!("{who}: expected a completer, found: {value}"),
        )
    })
}

/// Makes a completer: the writing end of a future. `completer-future` is its future, which
/// finishes when `complete!` or `complete-with-error!` is called, from any thread. If the
/// completer is dropped without being completed, the future fails.
///
/// (make-completer) -> completer?
///
/// # Examples
///
/// ```scheme
/// > (define c (make-completer))
/// > (complete! c 42) ;; => #t
/// > (block-on (completer-future c)) ;; => 42
/// ```
#[native(name = "make-completer", arity = Exact(0))]
pub fn make_completer(_args: &[SteelVal]) -> Result<SteelVal> {
    let held: Held = Default::default();
    let future = SteelVal::FutureV(Gc::new(FutureResult::held(
        Box::pin(CompleterFuture(held.clone())),
        held.clone(),
    )));
    Completer {
        handle: Arc::new(CompleterHandle(held)),
        future,
    }
    .into_steelval()
}

/// Returns `#t` if `value` is a completer.
///
/// (completer? value) -> bool?
#[native(name = "completer?", arity = Exact(1))]
pub fn is_completer(args: &[SteelVal]) -> Result<SteelVal> {
    Ok(SteelVal::BoolV(Completer::from_steelval(&args[0]).is_ok()))
}

/// Returns the future of `completer`, the same one each time.
///
/// (completer-future completer) -> future?
///
/// * completer : completer?
#[native(name = "completer-future", arity = Exact(1))]
pub fn completer_future(args: &[SteelVal]) -> Result<SteelVal> {
    Ok(completer_of(&args[0], "completer-future")?.future)
}

/// Finishes the future of `completer` with `value`. Returns `#t`, or `#f` if it was already
/// completed (the first completion stands).
///
/// (complete! completer value) -> bool?
///
/// * completer : completer?
/// * value : any/c
#[native(name = "complete!", arity = Exact(2))]
pub fn complete(args: &[SteelVal]) -> Result<SteelVal> {
    let completer = completer_of(&args[0], "complete!")?;
    Ok(SteelVal::BoolV(finish(
        &completer.handle.0,
        Ok(args[1].clone()),
    )))
}

/// Fails the future of `completer` with `error`: an error object, or anything else, whose
/// printed form becomes the error's message. Returns `#t`, or `#f` if it was already
/// completed.
///
/// (complete-with-error! completer error) -> bool?
///
/// * completer : completer?
/// * error : any/c
#[native(name = "complete-with-error!", arity = Exact(2))]
pub fn complete_with_error(args: &[SteelVal]) -> Result<SteelVal> {
    let completer = completer_of(&args[0], "complete-with-error!")?;
    Ok(SteelVal::BoolV(finish(
        &completer.handle.0,
        Err(as_error(&args[1])),
    )))
}

/// Returns `#t` if `completer` has been completed.
///
/// (completer-done? completer) -> bool?
///
/// * completer : completer?
#[native(name = "completer-done?", arity = Exact(1))]
pub fn completer_done(args: &[SteelVal]) -> Result<SteelVal> {
    let completer = completer_of(&args[0], "completer-done?")?;
    let done = completer.handle.0.lock().result.is_some();
    Ok(SteelVal::BoolV(done))
}

// --- Forwarding to a channel -----------------------------------------------------------------

// The message `future-forward!` sends: `(Ok value)` or `(Err error)`, after a tag if there is one
fn forwarded(result: Result<SteelVal>, tag: Option<SteelVal>) -> Result<SteelVal> {
    let result = match result {
        Ok(value) => SteelResult::<SteelVal, SteelVal>(Ok(value)).into_steelval()?,
        Err(error) => {
            SteelResult::<SteelVal, SteelVal>(Err(error.into_steelval()?)).into_steelval()?
        }
    };
    Ok(match tag {
        Some(tag) => SteelVal::Pair(Gc::new(crate::values::lists::Pair::cons(tag, result))),
        None => result,
    })
}

#[cfg(feature = "sync")]
mod executor {
    use super::*;
    use futures_util::stream::{FuturesUnordered, StreamExt};
    use std::collections::VecDeque;

    pub(super) type Task = Pin<Box<dyn Future<Output = ()> + Send>>;

    #[derive(Default)]
    struct Queue {
        tasks: VecDeque<Task>,
        waker: Option<Waker>,
    }

    steel_parser::process_state! {
        // The thread that drives forwarded futures, started by the first `future-forward!`
        #[state(Runtime)]
        static EXECUTOR: once_cell::sync::Lazy<Arc<Mutex<Queue>>> =
            once_cell::sync::Lazy::new(|| {
                let queue: Arc<Mutex<Queue>> = Default::default();
                let shared = queue.clone();
                std::thread::Builder::new()
                    .name("steel-future-executor".to_string())
                    .spawn(move || run(shared))
                    .expect("steel: couldn't start the future executor thread");
                queue
            });
    }

    fn run(queue: Arc<Mutex<Queue>>) {
        let mut running = FuturesUnordered::new();
        futures_executor::block_on(futures_util::future::poll_fn(move |cx| {
            {
                let mut queue = queue.lock();
                running.extend(queue.tasks.drain(..));
                queue.waker = Some(cx.waker().clone());
            }
            while let Poll::Ready(Some(())) = running.poll_next_unpin(cx) {}
            Poll::<()>::Pending
        }));
    }

    pub(super) fn spawn(task: Task) {
        let waker = {
            let mut queue = EXECUTOR.lock();
            queue.tasks.push_back(task);
            queue.waker.take()
        };
        if let Some(waker) = waker {
            waker.wake();
        }
    }
}

/// When `future` finishes, sends `(Ok value)` or `(Err error)` on the channel `sender`, or
/// `(cons tag (Ok value))` with a tag. Returns at once. The future is driven by a thread of
/// its own, so it finishes whatever this thread is doing, and a loop waiting on its channels
/// (`channel/recv`, `select`) is told when it does.
///
/// (future-forward! future sender) -> void?
/// (future-forward! future sender tag) -> void?
///
/// * future : future?
/// * sender : channel sender (`channels-sender`)
/// * tag : any/c
///
/// # Examples
///
/// ```scheme
/// > (define ch (channels/new))
/// > (future-forward! (ready-future 1) (channels-sender ch) 'first)
/// > (channel/recv (channels-receiver ch)) ;; => (cons 'first (Ok 1))
/// ```
#[native(name = "future-forward!", arity = AtLeast(2))]
pub fn future_forward(args: &[SteelVal]) -> Result<SteelVal> {
    let fut = future_of(&args[0], "future-forward!")?.unwrap();
    let sender = args[1].clone();
    let tag = match args {
        [_, _] => None,
        [_, _, tag] => Some(tag.clone()),
        _ => {
            stop!(ArityMismatch => "future-forward!: expects a future, a sender and optionally a tag, found {} arguments", args.len())
        }
    };
    // Checked now rather than when the future finishes
    crate::steel_vm::vm::threads::check_sender(&sender, "future-forward!")?;

    #[cfg(feature = "sync")]
    {
        use crate::steel_vm::vm::threads::{hold_forwarded, send_forwarded};
        use futures_util::FutureExt;
        // The channel holds the future where a collection sees it until its result is sent:
        // all that's left of a completer's value may be in it
        let held = hold_forwarded(&sender, args[0].clone())?;
        executor::spawn(Box::pin(async move {
            let result = core::panic::AssertUnwindSafe(fut.into_shared())
                .catch_unwind()
                .await
                .unwrap_or_else(|_| {
                    Err(SteelErr::new(
                        ErrorKind::Generic,
                        "future-forward!: the future panicked".to_string(),
                    ))
                });
            let message = forwarded(result, tag).ok();
            let _ = send_forwarded(&sender, held, message);
        }));
        Ok(SteelVal::Void)
    }

    #[cfg(not(feature = "sync"))]
    {
        let _ = (fut, tag);
        stop!(Generic => "future-forward!: needs a build with the sync feature")
    }
}
