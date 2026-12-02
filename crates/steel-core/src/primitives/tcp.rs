use std::io::{BufReader, Write};
use std::net::{TcpListener, TcpStream};

use steel_derive::function;

use crate::gc::Gc;
use crate::primitives::ports::byte_range;
use crate::rvals::{
    AsRefSteelVal, Custom, IntoSteelVal, RestArgsIter, Result, SteelByteVector, SteelString,
    SteelVal,
};
use crate::steel_vm::builtin::BuiltInModule;
use crate::stop;
use crate::time::Duration;
use crate::values::lists::Pair;
use crate::values::port::{would_block, Peekable, SteelPort};
use crate::values::SteelPortRepr;

impl Custom for TcpStream {}
impl Custom for TcpListener {}

// TODO: Maybe include the following as builtins:
// - https://crates.io/crates/httparse
// - https://github.com/hyperium/http
// - Perhaps include hyper as well

/// Opens a TCP connection to a remote host.
///
/// `addr` is an address of the remote host as a string
///
/// If `addr` yields multiple addresses, `tcp-connect` will be attempted with
/// each of the addresses until a connection is successful. If none of
/// the addresses result in a successful connection, the error returned from
/// the last connection attempt (the last address) is returned.
///
/// # Examples
///
/// Open a TCP connection to `127.0.0.1:8080`:
///
/// ```scheme
/// (tcp-connect "127.0.0.1:8080")
/// ```
#[function(name = "tcp-connect", args(String))]
pub fn tcp_connect(addr: SteelString) -> Result<SteelVal> {
    TcpStream::connect(addr.as_str())?.into_steelval()
}

/// Shuts down both halves of this tcp connection.
///
/// This function will cause all pending and future I/O on the specified
/// portions to return immediately with either an error or an okay result,
/// dependong on if it was the write or read half.
///
/// # Platform-specific behavior
///
/// Calling this function multiple times may result in different behavior,
/// depending on the operating system. On Linux, the second call will
/// return `Ok(())`, but on macOS, it will return an error wrapping the rust error
/// `ErrorKind::NotConnected`. This may change in the future.
///
/// ```scheme
/// (tcp-shutdown! stream) ;; stream : TcpStream?
/// ```
#[function(name = "tcp-shutdown!", returns = Void)]
pub fn tcp_close(stream: &SteelVal) -> Result<SteelVal> {
    let writer = TcpStream::as_ref(stream)?.try_clone().unwrap();
    writer.shutdown(std::net::Shutdown::Both)?;
    Ok(SteelVal::Void)
}

/// Closes the output side of a tcp port, like `close-output-port`, but without
/// telling the other end. The other end does not see the end of the stream
/// until the connection itself is shut down or dropped.
///
/// (tcp-abandon-port port) -> void?
///
/// * port : port? - a port from `tcp-stream-reader`
///
/// # Examples
///
/// ```scheme
/// (define stream (tcp-connect "127.0.0.1:8080"))
/// (define port (tcp-stream-reader stream))
/// (tcp-abandon-port port)
/// (output-port? port) ;; => #false
/// ```
#[function(name = "tcp-abandon-port")]
pub fn tcp_abandon_port(port: &SteelPort) -> Result<SteelVal> {
    if !port.is_tcp() {
        stop!(TypeMismatch => "tcp-abandon-port expects a tcp port, found {}", port)
    }

    port.abandon_output_port().map(|_| SteelVal::Void)
}

/// Get the writer half of this tcp stream as a port.
///
/// ```scheme
/// (define my-port (tcp-connect "127.0.0.1:8080"))
/// (tcp-stream-writer my-port) ;; => port?
/// ```
#[function(name = "tcp-stream-writer")]
pub fn tcp_input_port(stream: &SteelVal) -> Result<SteelVal> {
    let writer = TcpStream::as_ref(stream)?.try_clone().unwrap();
    Ok(SteelVal::new_dyn_writer_port(writer))
}

/// Get the reader half of this tcp stream as a port.
///
/// ```scheme
/// (define my-port (tcp-connect "127.0.0.1:8080"))
/// (tcp-stream-reader my-port) ;; => port?
/// ```
#[function(name = "tcp-stream-reader")]
pub fn tcp_output_port(stream: &SteelVal) -> Result<SteelVal> {
    let reader = TcpStream::as_ref(stream)?.try_clone().unwrap();
    Ok(SteelVal::PortV(SteelPort::new(SteelPortRepr::TcpStream(
        Peekable::with_deadline(reader),
    ))))
}

/// Get the reader half of this tcp stream as a buffered reader port.
///
/// ```scheme
/// (define my-port (tcp-connect "127.0.0.1:8080"))
/// (tcp-stream-buffered-reader my-port) ;; => port?
/// ```
#[function(name = "tcp-stream-buffered-reader")]
pub fn tcp_buffered_output_port(stream: &SteelVal) -> Result<SteelVal> {
    let reader = TcpStream::as_ref(stream)?.try_clone().unwrap();
    Ok(SteelVal::PortV(SteelPort::new(SteelPortRepr::DynReader(
        Peekable::with_deadline(BufReader::new(Box::new(reader))),
    ))))
}

/// Creates a new `TcpListener?` which will be bound to the specified
/// address.
///
/// The returned listener is ready for accepting connections.
///
/// ```scheme
/// (tcp-listen addr) -> TcpListener?
/// ```
///
/// Binding with a port number of 0 will request that the OS assigns a port
/// to this listener. The port allocated can be queried via the
/// `tcp-listener-local-addr` method.
///
/// If `addr` yields multiple addresses, `bind` will be attempted with
/// each of the addresses until one succeeds and returns the listener. If
/// none of the addresses succeed in creating a listener, the error returned
/// from the last attempt (the last address) is returned.
///
/// # Examples
///
/// Creates a TCP listener bound to `127.0.0.1:80`:
///
/// ```scheme
/// (tcp-listen "127.0.0.1:80")
/// ```
///
#[function(name = "tcp-listen", args(String))]
pub fn tcp_listen(addr: SteelString) -> Result<SteelVal> {
    TcpListener::bind(addr.as_str())?.into_steelval()
}

/// Returns the local socket address of this listener.
///
/// ```scheme
/// (tcp-listener-local-addr listener) -> string?
/// ```
///
/// listener : TcpListener?
#[function(name = "tcp-listener-local-addr", returns = String)]
pub fn tcp_listener_local_addr(value: &SteelVal) -> Result<SteelVal> {
    TcpListener::as_ref(value)?
        .local_addr()?
        .to_string()
        .into_steelval()
}

// The next connection on a listener, or None when a non-blocking listener
// has none waiting.
fn accept_next(value: &SteelVal) -> Result<Option<(TcpStream, std::net::SocketAddr)>> {
    let listener = TcpListener::as_ref(value)?;
    loop {
        match listener.accept() {
            Ok(accepted) => return Ok(Some(accepted)),
            Err(err) if err.kind() == std::io::ErrorKind::Interrupted => continue,
            Err(err) if err.kind() == std::io::ErrorKind::WouldBlock => return Ok(None),
            Err(err) => return Err(err.into()),
        }
    }
}

/// Accept a new incoming connection from this listener.
///
/// This function will block the calling thread until a new TCP connection
/// is established. When established, the corresponding `TcpStream?` will be
/// returned. On a non-blocking listener with no connection waiting, it
/// returns a would-block object instead.
///
/// # Examples
///
/// ```scheme
/// (define listener (tcp-listen "127.0.0.1:8080"))
///
/// (tcp-accept listener) ;; => TcpStream?
/// ```
#[function(name = "tcp-accept")]
pub fn tcp_accept(value: &SteelVal) -> Result<SteelVal> {
    match accept_next(value)? {
        Some((stream, _)) => stream.into_steelval(),
        None => Ok(would_block()),
    }
}

/// Accept a new incoming connection from this listener.
///
/// This function will block the calling thread until a new TCP connection
/// is established. When established, the corresponding `TcpStream?` will be
/// returned with the remote address in a pair. On a non-blocking listener
/// with no connection waiting, it returns a would-block object instead.
///
/// # Examples
///
/// ```scheme
/// (define listener (tcp-listen "127.0.0.1:8080"))
///
/// (tcp-accept-with-addr listener) ;; => (cons TcpStream? string?)
/// ```
#[function(name = "tcp-accept-with-addr", returns = Pair)]
pub fn tcp_accept_addr(value: &SteelVal) -> Result<SteelVal> {
    let Some(res) = accept_next(value)? else {
        return Ok(would_block());
    };

    Ok(SteelVal::Pair(Gc::new(Pair::cons(
        res.0.into_steelval()?,
        res.1.to_string().into_steelval()?,
    ))))
}

// The optional on? argument of the set-non-blocking functions
fn non_blocking_flag(who: &str, mut rest: RestArgsIter<'_, &SteelVal>) -> Result<bool> {
    let on = match rest.next().transpose()? {
        None => true,
        Some(SteelVal::BoolV(on)) => *on,
        Some(other) => stop!(TypeMismatch => "{} expects #t or #f, found {}", who, other),
    };
    if let Some(extra) = rest.next() {
        stop!(ArityMismatch => "{} expects at most 2 arguments, got an additional argument {}", who, extra?)
    }
    Ok(on)
}

/// Puts the given TCP listener into non-blocking mode. Once set, `tcp-accept`
/// will return a would-block object rather than waiting when no connection is
/// pending. With `on?` as `#f`, puts it back into blocking mode.
///
/// (tcp-listener-set-non-blocking! listener [on?]) -> void?
///
/// * listener : tcp-listener?
/// * on? : bool? = #t
#[function(name = "tcp-listener-set-non-blocking!", args(Any, rest = Any), returns = Void)]
pub fn tcp_listener_set_non_blocking(
    value: &SteelVal,
    rest: RestArgsIter<'_, &SteelVal>,
) -> Result<SteelVal> {
    let on = non_blocking_flag("tcp-listener-set-non-blocking!", rest)?;
    TcpListener::as_ref(value)?.set_nonblocking(on)?;
    Ok(SteelVal::Void)
}

/// Puts the given TCP stream into non-blocking mode. Once set, reads and writes
/// on the stream return immediately rather than waiting when they would block.
/// With `on?` as `#f`, puts it back into blocking mode.
///
/// (tcp-stream-set-non-blocking! stream [on?]) -> void?
///
/// * stream : tcp-stream?
/// * on? : bool? = #t
#[function(name = "tcp-stream-set-non-blocking!", args(Any, rest = Any), returns = Void)]
pub fn tcp_stream_set_non_blocking(
    value: &SteelVal,
    rest: RestArgsIter<'_, &SteelVal>,
) -> Result<SteelVal> {
    let on = non_blocking_flag("tcp-stream-set-non-blocking!", rest)?;
    TcpStream::as_ref(value)?.set_nonblocking(on)?;
    Ok(SteelVal::Void)
}

/// Sets how long a read on the given TCP stream will wait for bytes before
/// giving up. Once set, a read that reaches the deadline behaves like a read on
/// a non-blocking stream: the `*` readers will return a would-block object, the
/// normal (non *) readers will return an error, and bytes that arrived before the deadline are
/// kept.
///
/// (tcp-stream-set-read-timeout! stream ms) -> void?
///
/// * stream : tcp-stream?
/// * ms : (or/c int? #f) - milliseconds to wait, or `#f` to wait forever
///
/// # Examples
///
/// ```scheme
/// (define stream (tcp-connect "127.0.0.1:8080"))
/// (tcp-stream-set-read-timeout! stream 5000)
/// (read-line* (tcp-stream-reader stream)) ;; => a line, or a would-block object
/// ```
#[function(name = "tcp-stream-set-read-timeout!")]
pub fn tcp_stream_set_read_timeout(value: &SteelVal, ms: &SteelVal) -> Result<SteelVal> {
    TcpStream::as_ref(value)?.set_read_timeout(timeout("tcp-stream-set-read-timeout!", ms)?)?;
    Ok(SteelVal::Void)
}

/// Sets how long a write on the given TCP stream will wait for the peer to
/// take bytes before giving up. A write that reaches the deadline is an error,
/// and some of its bytes may already have been sent. The deadline is for each
/// wait, not the whole write, so a slow peer that keeps taking bytes is fine.
///
/// (tcp-stream-set-write-timeout! stream ms) -> void?
///
/// * stream : tcp-stream?
/// * ms : (or/c int? #f) - milliseconds to wait, or `#f` to wait forever
#[function(name = "tcp-stream-set-write-timeout!")]
pub fn tcp_stream_set_write_timeout(value: &SteelVal, ms: &SteelVal) -> Result<SteelVal> {
    TcpStream::as_ref(value)?.set_write_timeout(timeout("tcp-stream-set-write-timeout!", ms)?)?;
    Ok(SteelVal::Void)
}

fn timeout(who: &str, ms: &SteelVal) -> Result<Option<Duration>> {
    match ms {
        SteelVal::BoolV(false) => Ok(None),
        // zero here means no timeout at all
        SteelVal::IntV(0) => {
            stop!(Generic => "{}: a timeout of zero is not a timeout - use tcp-stream-set-non-blocking! to stop waiting entirely", who)
        }
        SteelVal::IntV(ms) if *ms > 0 => Ok(Some(Duration::from_millis(*ms as u64))),
        SteelVal::IntV(ms) => {
            stop!(Generic => "{}: expected a positive number of milliseconds, found {}", who, ms)
        }
        other => {
            stop!(TypeMismatch => "{} expects an integer number of milliseconds or #f, found {}", who, other)
        }
    }
}

/// Writes the bytes of `buf` from `start` up to `end` to a tcp stream, as
/// many as it takes in one go, and returns how many that was. On a
/// non-blocking stream with no room for any, it returns a would-block object
/// instead of waiting. Unlike writing to a port, nothing is held back: what
/// was not taken is still to be written.
///
/// (tcp-write-some stream buf [start end]) -> (or/c int? would-block-object?)
///
/// * stream : tcp-stream?
/// * buf : bytes?
/// * start : int? = 0
/// * end : int? = (bytes-length buf)
///
/// # Examples
///
/// ```scheme
/// (define stream (tcp-connect "127.0.0.1:8080"))
/// (tcp-stream-set-non-blocking! stream)
/// (tcp-write-some stream (bytes 1 2 3)) ;; => 3, or a would-block object
/// ```
#[function(name = "tcp-write-some", args(Any, ByteVector, rest = Int))]
pub fn tcp_write_some(
    stream: &SteelVal,
    bytes: &SteelByteVector,
    mut rest: RestArgsIter<'_, isize>,
) -> Result<SteelVal> {
    let guard = bytes.vec.read();
    let (start, end) = byte_range("tcp-write-some", 4, guard.len(), &mut rest)?;
    if start == end {
        return Ok(SteelVal::IntV(0));
    }

    let stream = TcpStream::as_ref(stream)?;
    loop {
        match (&*stream).write(&guard[start..end]) {
            Ok(written) => return Ok(SteelVal::IntV(written as isize)),
            Err(err) if err.kind() == std::io::ErrorKind::Interrupted => continue,
            Err(err) if err.kind() == std::io::ErrorKind::WouldBlock => return Ok(would_block()),
            Err(err) => return Err(err.into()),
        }
    }
}

pub fn tcp_module() -> BuiltInModule {
    let mut module = BuiltInModule::new("steel/tcp".to_string());

    module
        .register_native_fn_definition(TCP_CONNECT_DEFINITION)
        .register_native_fn_definition(TCP_CLOSE_DEFINITION)
        .register_native_fn_definition(TCP_INPUT_PORT_DEFINITION)
        .register_native_fn_definition(TCP_OUTPUT_PORT_DEFINITION)
        .register_native_fn_definition(TCP_BUFFERED_OUTPUT_PORT_DEFINITION)
        .register_native_fn_definition(TCP_LISTEN_DEFINITION)
        .register_native_fn_definition(TCP_LISTENER_LOCAL_ADDR_DEFINITION)
        .register_native_fn_definition(TCP_ACCEPT_DEFINITION)
        .register_native_fn_definition(TCP_ACCEPT_ADDR_DEFINITION)
        .register_native_fn_definition(TCP_LISTENER_SET_NON_BLOCKING_DEFINITION)
        .register_native_fn_definition(TCP_STREAM_SET_NON_BLOCKING_DEFINITION)
        .register_native_fn_definition(TCP_ABANDON_PORT_DEFINITION)
        .register_native_fn_definition(TCP_STREAM_SET_READ_TIMEOUT_DEFINITION)
        .register_native_fn_definition(TCP_STREAM_SET_WRITE_TIMEOUT_DEFINITION)
        .register_native_fn_definition(TCP_WRITE_SOME_DEFINITION);

    module
}

#[cfg(test)]
mod tcp_tests {
    use super::*;

    fn connected() -> (SteelVal, TcpStream) {
        let listener = TcpListener::bind("127.0.0.1:0").unwrap();
        let client = TcpStream::connect(listener.local_addr().unwrap()).unwrap();
        let (server, _) = listener.accept().unwrap();

        (server.into_steelval().unwrap(), client)
    }

    #[test]
    fn false_timeout_waits_forever() {
        let (stream, _client) = connected();

        tcp_stream_set_read_timeout(&stream, &SteelVal::IntV(250)).unwrap();
        tcp_stream_set_read_timeout(&stream, &SteelVal::BoolV(false)).unwrap();

        assert_eq!(
            TcpStream::as_ref(&stream).unwrap().read_timeout().unwrap(),
            None
        );
    }

    #[test]
    fn zero_timeout_errors() {
        let (stream, _client) = connected();

        for ms in [SteelVal::IntV(0), SteelVal::IntV(-1)] {
            assert!(tcp_stream_set_read_timeout(&stream, &ms).is_err());
        }

        assert_eq!(
            TcpStream::as_ref(&stream).unwrap().read_timeout().unwrap(),
            None
        );
    }

    #[test]
    fn non_numeric_timeout_errors() {
        let (stream, _client) = connected();

        for ms in [SteelVal::BoolV(true), SteelVal::StringV("250".into())] {
            assert!(tcp_stream_set_read_timeout(&stream, &ms).is_err());
        }
    }

    #[test]
    fn write_timeout_is_set_and_cleared() {
        let (stream, _client) = connected();

        tcp_stream_set_write_timeout(&stream, &SteelVal::IntV(250)).unwrap();
        assert_eq!(
            TcpStream::as_ref(&stream).unwrap().write_timeout().unwrap(),
            Some(Duration::from_millis(250))
        );

        tcp_stream_set_write_timeout(&stream, &SteelVal::BoolV(false)).unwrap();
        assert_eq!(
            TcpStream::as_ref(&stream).unwrap().write_timeout().unwrap(),
            None
        );
        assert!(tcp_stream_set_write_timeout(&stream, &SteelVal::IntV(0)).is_err());
    }

    #[test]
    fn timeout_needs_a_tcp_stream() {
        assert!(tcp_stream_set_read_timeout(&SteelVal::IntV(1), &SteelVal::IntV(250)).is_err());
    }
}
