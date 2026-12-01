use polling::{AsRawSource, Event, Events, Poller};
use std::{
    cell::RefCell,
    collections::HashMap,
    net::{TcpListener, TcpStream},
    sync::atomic::AtomicUsize,
    time::Duration,
};

use crate::{
    rvals::{AsRefSteelVal, Custom, IntoSteelVal, Result},
    steel_vm::builtin::BuiltInModule,
    stop, SteelVal,
};

/// A poller, and the sources added to it. A source has to stay open for as
/// long as it is added, so the poller keeps each one until it is deleted.
pub struct SteelPoller {
    poller: Poller,
    watched: std::sync::Mutex<HashMap<i64, Watched>>,
}

/// A source on the poller. A kept one stays on between waits (`poller-keep!`).
struct Watched {
    source: SteelVal,
    kept: bool,
}

impl Custom for SteelPoller {}
impl Custom for Events {}

impl Drop for SteelPoller {
    fn drop(&mut self) {
        let watched = core::mem::take(self.watched.get_mut().unwrap());
        for watched in watched.values() {
            let _ = with_source(&watched.source, |source| self.poller.delete(source));
        }
    }
}

// Calls `f` with the listener or stream in `value`.
macro_rules! with_source_as {
    ($value:expr, |$source:ident| $body:expr) => {
        if let Ok(guard) = TcpListener::as_ref($value) {
            let $source = &*guard;
            $body
        } else if let Ok(guard) = TcpStream::as_ref($value) {
            let $source = &*guard;
            $body
        } else {
            stop!(TypeMismatch => "expected a tcp listener or a tcp stream, found {}", $value)
        }
    };
}

fn with_source(
    value: &SteelVal,
    f: impl Fn(&dyn polling::AsSource) -> std::io::Result<()>,
) -> Result<()> {
    with_source_as!(value, |source| Ok(f(source)?))
}

steel_parser::process_state! {
    #[state(Runtime)]
    static KEY_ID: AtomicUsize = AtomicUsize::new(0);
}

#[steel_derive::function(
    name = "fresh-event-id",
    returns = Number,
    args(),
    raises = Never
)]
fn fresh_key() -> Result<SteelVal> {
    KEY_ID
        .fetch_add(1, std::sync::atomic::Ordering::Relaxed)
        .into_steelval()
}

/// Makes a poller, which waits for tcp listeners and streams added to it to
/// be ready.
///
/// (make-poller) -> poller?
#[steel_derive::function(name = "make-poller")]
pub fn new_poller() -> Result<SteelVal> {
    SteelPoller {
        poller: Poller::new()?,
        watched: Default::default(),
    }
    .into_steelval()
}

fn add(poller: &SteelVal, source: &SteelVal, interest: Event) -> Result<SteelVal> {
    let poller = SteelPoller::as_ref(poller)?;
    let mut watched = poller.watched.lock().unwrap();
    let raw = with_source_as!(source, |source| {
        let raw = source.raw() as i64;
        if watched.contains_key(&raw) {
            stop!(Generic => "poller: the source is already added, modify it instead")
        }
        // The poller keeps the source until it is deleted, so it is open for
        // as long as it is added.
        unsafe { poller.poller.add(source, interest)? };
        raw
    });
    watched.insert(
        raw,
        Watched {
            source: source.clone(),
            kept: false,
        },
    );
    Ok(SteelVal::Void)
}

// Waits for `interest` on `source`, adding it if it isn't on the poller yet.
fn arm(poller: &SteelVal, source: &SteelVal, interest: Event) -> Result<SteelVal> {
    let on = {
        let steel_poller = SteelPoller::as_ref(poller)?;
        let watched = steel_poller.watched.lock().unwrap();
        with_source_as!(source, |source| watched.contains_key(&(source.raw() as i64)))
    };
    if on {
        modify(poller, source, interest)
    } else {
        add(poller, source, interest)
    }
}

fn modify(poller: &SteelVal, source: &SteelVal, interest: Event) -> Result<SteelVal> {
    let poller = SteelPoller::as_ref(poller)?;
    with_source(source, |source| poller.poller.modify(source, interest))?;
    Ok(SteelVal::Void)
}

/// Adds a tcp listener or stream to the poller, to wait for it to be readable.
/// Events are one shot: after one is reported, the source has to be modified
/// to wait again. The poller holds on to the source until it is deleted.
///
/// (add-event-interest-read poller source key) -> void?
///
/// * poller : poller?
/// * source : (or/c tcp-listener? tcp-stream?)
/// * key : int? - reported in `events->list` when the source is ready
#[steel_derive::function(
    name = "add-event-interest-read",
    returns = Void,
    args(Any, Any, Number)
)]
pub fn add_read(poller: &SteelVal, socket: &SteelVal, key: usize) -> Result<SteelVal> {
    add(poller, socket, Event::readable(key))
}

/// Adds a tcp listener or stream to the poller, to wait for it to be writable.
/// See `add-event-interest-read`.
///
/// (add-event-interest-write poller source key) -> void?
#[steel_derive::function(
    name = "add-event-interest-write",
    returns = Void,
    args(Any, Any, Number)
)]
pub fn add_write(poller: &SteelVal, socket: &SteelVal, key: usize) -> Result<SteelVal> {
    add(poller, socket, Event::writable(key))
}

/// Adds a tcp listener or stream to the poller, to wait for it to be readable
/// or writable. See `add-event-interest-read`.
///
/// (add-event-interest-all poller source key) -> void?
#[steel_derive::function(
    name = "add-event-interest-all",
    returns = Void,
    args(Any, Any, Number)
)]
pub fn add_all(poller: &SteelVal, socket: &SteelVal, key: usize) -> Result<SteelVal> {
    add(poller, socket, Event::all(key))
}

// Probably, just need to have a thread local events?
steel_parser::process_state! {
    #[state(Runtime)]
    thread_local! {
        pub static EVENTS: RefCell<Events> = RefCell::new(Events::new());
    }
}

#[steel_derive::function(name = "events-clear!", args(), raises = Never)]
pub fn clear_events() {
    EVENTS.with(|x| x.borrow_mut().clear());
}

/// Waits until a source added to the poller is ready, the timeout passes, or
/// another thread calls `poller-notify`, and returns how many events there
/// are. The events replace this thread's earlier ones, see `events->list`.
///
/// (poller-wait poller [timeout-ms]) -> int?
///
/// * poller : poller?
/// * timeout-ms : (or/c int? #f) = #f - the most milliseconds to wait, #f to wait as long as it takes
#[steel_derive::native(name = "poller-wait", arity = AtLeast(1), returns = Int)]
pub fn poller_wait(args: &[SteelVal]) -> Result<SteelVal> {
    let timeout = match args {
        [_] | [_, SteelVal::BoolV(false)] => None,
        [_, SteelVal::IntV(ms)] if *ms >= 0 => Some(Duration::from_millis(*ms as u64)),
        [_, other] => {
            stop!(TypeMismatch => "poller-wait: expected a timeout in milliseconds or #false, found: {}", other)
        }
        _ => {
            stop!(ArityMismatch => "poller-wait: expects a poller and an optional timeout, found {} arguments", args.len())
        }
    };
    let poller = SteelPoller::as_ref(&args[0])?;
    let found = EVENTS.with(|events| {
        let mut events = events.borrow_mut();
        events.clear();
        poller.poller.wait(&mut events, timeout)
    })?;
    Ok(SteelVal::IntV(found as isize))
}

/// Wakes a thread that is waiting on the poller, or the next one to wait if
/// none is. It can be called from any thread.
///
/// (poller-notify poller) -> void?
#[steel_derive::function(name = "poller-notify", returns = Void)]
pub fn poller_notify(poller: &SteelVal) -> Result<SteelVal> {
    SteelPoller::as_ref(poller)?.poller.notify()?;
    Ok(SteelVal::Void)
}

/// The keys of the events from this thread's last `poller-wait`.
///
/// (events->list) -> (listof int?)
#[steel_derive::function(name = "events->list", returns = List, args(), raises = Never)]
pub fn events() -> Result<SteelVal> {
    Ok(SteelVal::ListV(EVENTS.with(|x| {
        x.borrow()
            .iter()
            .map(|x| SteelVal::IntV(x.key as _))
            .collect::<crate::values::lists::List<_>>()
    })))
}

/// Waits again for a source added to the poller to be readable.
///
/// (modify-event-interest-read! poller source key) -> void?
#[steel_derive::function(
    name = "modify-event-interest-read!",
    returns = Void,
    args(Any, Any, Number)
)]
pub fn modify_read(poller: &SteelVal, socket: &SteelVal, key: usize) -> Result<SteelVal> {
    modify(poller, socket, Event::readable(key))
}

/// Waits again for a source added to the poller to be writable.
///
/// (modify-event-interest-write! poller source key) -> void?
#[steel_derive::function(
    name = "modify-event-interest-write!",
    returns = Void,
    args(Any, Any, Number)
)]
pub fn modify_write(poller: &SteelVal, socket: &SteelVal, key: usize) -> Result<SteelVal> {
    modify(poller, socket, Event::writable(key))
}

/// Waits again for a source added to the poller to be readable or writable.
///
/// (modify-event-interest-all! poller source key) -> void?
#[steel_derive::function(
    name = "modify-event-interest-all!",
    returns = Void,
    args(Any, Any, Number)
)]
pub fn modify_all(poller: &SteelVal, socket: &SteelVal, key: usize) -> Result<SteelVal> {
    modify(poller, socket, Event::all(key))
}

/// Waits for a source to be readable, adding it to the poller if it isn't on
/// it, and otherwise waiting again as `modify-event-interest-read!` does.
///
/// (arm-event-interest-read! poller source key) -> void?
#[steel_derive::function(
    name = "arm-event-interest-read!",
    returns = Void,
    args(Any, Any, Number)
)]
pub fn arm_read(poller: &SteelVal, socket: &SteelVal, key: usize) -> Result<SteelVal> {
    arm(poller, socket, Event::readable(key))
}

/// Waits for a source to be writable. See `arm-event-interest-read!`.
///
/// (arm-event-interest-write! poller source key) -> void?
#[steel_derive::function(
    name = "arm-event-interest-write!",
    returns = Void,
    args(Any, Any, Number)
)]
pub fn arm_write(poller: &SteelVal, socket: &SteelVal, key: usize) -> Result<SteelVal> {
    arm(poller, socket, Event::writable(key))
}

/// With `keep?` true, keeps a source on the poller between waits, adding it
/// waiting for nothing if it isn't on it: `poller-done!` leaves it there, and
/// waiting on it again only modifies it. With `keep?` false, takes it off the
/// poller if it is on it, which lets go of it.
///
/// (poller-keep! poller source keep?) -> void?
#[steel_derive::function(name = "poller-keep!", returns = Void)]
pub fn poller_keep(poller: &SteelVal, socket: &SteelVal, keep: bool) -> Result<SteelVal> {
    let steel_poller = SteelPoller::as_ref(poller)?;
    let mut watched = steel_poller.watched.lock().unwrap();
    let raw = with_source_as!(socket, |source| source.raw() as i64);
    match watched.get_mut(&raw) {
        Some(entry) if keep => entry.kept = true,
        Some(_) => {
            with_source(socket, |source| steel_poller.poller.delete(source))?;
            let entry = watched.remove(&raw);
            drop(watched);
            drop(entry);
        }
        None if keep => {
            with_source_as!(socket, |source| unsafe {
                steel_poller.poller.add(source, Event::none(0))?
            });
            watched.insert(
                raw,
                Watched {
                    source: socket.clone(),
                    kept: true,
                },
            );
        }
        None => {}
    }
    Ok(SteelVal::Void)
}

/// A wait on a source has ended: takes it off the poller unless it is kept
/// (`poller-keep!`), or does nothing if it isn't on it.
///
/// (poller-done! poller source) -> void?
#[steel_derive::function(name = "poller-done!", returns = Void)]
pub fn poller_done(poller: &SteelVal, socket: &SteelVal) -> Result<SteelVal> {
    let steel_poller = SteelPoller::as_ref(poller)?;
    let raw = with_source_as!(socket, |source| source.raw() as i64);
    let on_and_not_kept = steel_poller
        .watched
        .lock()
        .unwrap()
        .get(&raw)
        .is_some_and(|entry| !entry.kept);
    if on_and_not_kept {
        delete_interest(poller, socket)?;
    }
    Ok(SteelVal::Void)
}

/// Takes a source off the poller, which lets go of it.
///
/// (poller-delete! poller source) -> void?
#[steel_derive::function(name = "poller-delete!", returns = Void)]
pub fn delete_interest(poller: &SteelVal, socket: &SteelVal) -> Result<SteelVal> {
    let poller = SteelPoller::as_ref(poller)?;
    let mut watched = poller.watched.lock().unwrap();
    let raw = with_source_as!(socket, |source| {
        poller.poller.delete(source)?;
        source.raw() as i64
    });
    // Dropped after the lock is let go, in case it is the last reference.
    let source = watched.remove(&raw);
    drop(watched);
    drop(source);
    Ok(SteelVal::Void)
}

pub fn polling_module() -> BuiltInModule {
    let mut module = BuiltInModule::new("steel/polling".to_string());

    module
        .register_native_fn_definition(FRESH_KEY_DEFINITION)
        .register_native_fn_definition(NEW_POLLER_DEFINITION)
        .register_native_fn_definition(ADD_READ_DEFINITION)
        .register_native_fn_definition(ADD_WRITE_DEFINITION)
        .register_native_fn_definition(ADD_ALL_DEFINITION)
        .register_native_fn_definition(CLEAR_EVENTS_DEFINITION)
        .register_native_fn_definition(POLLER_WAIT_DEFINITION)
        .register_native_fn_definition(EVENTS_DEFINITION)
        .register_native_fn_definition(POLLER_NOTIFY_DEFINITION)
        .register_native_fn_definition(MODIFY_READ_DEFINITION)
        .register_native_fn_definition(MODIFY_WRITE_DEFINITION)
        .register_native_fn_definition(MODIFY_ALL_DEFINITION)
        .register_native_fn_definition(DELETE_INTEREST_DEFINITION)
        .register_native_fn_definition(ARM_READ_DEFINITION)
        .register_native_fn_definition(ARM_WRITE_DEFINITION)
        .register_native_fn_definition(POLLER_KEEP_DEFINITION)
        .register_native_fn_definition(POLLER_DONE_DEFINITION);

    module
}
