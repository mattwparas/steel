use alloc::sync::Arc;
use core::hash::Hash;
use serde::Deserialize;
use serde::Serialize;
use std::fs::File;
use std::fs::OpenOptions;
use std::io;
use std::io::prelude::*;
use std::io::Cursor;
use std::io::Stderr;
use std::io::{BufReader, BufWriter, Stdin, Stdout};
use std::net::TcpStream;
use std::process::ChildStderr;
use std::process::ChildStdin;
use std::process::ChildStdout;
use std::sync::Mutex;

use crate::gc::Gc;
use crate::gc::GcMut;
use crate::rvals::Result;
use crate::SteelVal;
use steel_parser::parser::ParserState;

// use crate::rvals::{new_rc_ref_cell, RcRefSteelVal};

steel_parser::process_state! {
    #[state(Runtime)]
    thread_local! {
        // TODO: This needs to be per engine, not global, and functions should accept the port they use
        // Probably by boxing up the port that gets used
        pub static DEFAULT_OUTPUT_PORT: GcMut<SteelPort> = Gc::new_mut(SteelPort::new(SteelPortRepr::StdOutput(io::stdout())) );
    }
    #[state(Runtime)]
    thread_local! {
        pub static CAPTURED_OUTPUT_PORT: GcMut<BufWriter<Vec<u8>>> = Gc::new_mut(BufWriter::new(Vec::new()));
    }
}

#[derive(Debug, Clone)]
#[repr(C)]
pub struct SteelPort {
    // TODO: Convert this to be a GcMut but with exclusive locks instead?
    // pub(crate) port: GcMut<SteelPortRepr>,
    pub(crate) port: Gc<PortCell>,
}

#[cfg(feature = "sync")]
type PortLock = parking_lot::Mutex<SteelPortRepr>;
#[cfg(not(feature = "sync"))]
type PortLock = core::cell::RefCell<SteelPortRepr>;

/// A port's allocation: the port behind its lock, and for a port made by `make-input-port` or
/// `make-output-port` what Steel keeps beside it. That's outside the lock so the collector can
/// read the procedures without taking it (a thread can hold the lock while it blocks on stdin).
#[derive(Debug)]
pub struct PortCell {
    lock: PortLock,
    pub(crate) custom: Option<Arc<CustomPort>>,
}

impl PortCell {
    pub fn new(port: SteelPortRepr) -> Gc<PortCell> {
        Gc::new(PortCell {
            lock: PortLock::new(port),
            custom: None,
        })
    }

    pub(crate) fn custom(port: SteelPortRepr, custom: CustomPort) -> Gc<PortCell> {
        Gc::new(PortCell {
            lock: PortLock::new(port),
            custom: Some(Arc::new(custom)),
        })
    }
}

// The port behind its lock. A read takes the lock as a write does
impl PortCell {
    #[cfg(feature = "sync")]
    pub fn read(&self) -> parking_lot::MutexGuard<'_, SteelPortRepr> {
        self.lock.lock()
    }

    #[cfg(feature = "sync")]
    pub fn write(&self) -> parking_lot::MutexGuard<'_, SteelPortRepr> {
        self.lock.lock()
    }

    #[cfg(not(feature = "sync"))]
    pub fn read(&self) -> core::cell::Ref<'_, SteelPortRepr> {
        self.lock.borrow()
    }

    #[cfg(not(feature = "sync"))]
    pub fn write(&self) -> core::cell::RefMut<'_, SteelPortRepr> {
        self.lock.borrow_mut()
    }
}

/// What Steel's `make-input-port` and `make-output-port` keep beside the port. Reads and writes
/// go through an ordinary `DynReader` or `DynWriter` over `fed` or `written`; the Steel side
/// calls the procedures to fill one or drain the other.
#[derive(Debug)]
pub struct CustomPort {
    pub(crate) name: SteelVal,
    // `read-in` or `write-out`
    pub(crate) procedure: SteelVal,
    pub(crate) close: SteelVal,
    pub(crate) fed: Option<Arc<Mutex<Fed>>>,
    pub(crate) written: Option<Arc<Mutex<Vec<u8>>>>,
    // `close` has been called
    pub(crate) closed: core::sync::atomic::AtomicBool,
}

impl CustomPort {
    pub(crate) fn values(&self) -> [SteelVal; 3] {
        [
            self.name.clone(),
            self.procedure.clone(),
            self.close.clone(),
        ]
    }
}

/// The bytes Steel's `read-in` has produced and nothing has read yet.
#[derive(Debug, Default)]
pub struct Fed {
    pub(crate) bytes: std::collections::VecDeque<u8>,
    // `read-in` returned eof: the next read gets it once
    pub(crate) eof: bool,
}

/// The source of a custom input port: what's been fed, else "would block", so the Steel side
/// knows to call `read-in`.
pub(crate) struct FedReader(pub(crate) Arc<Mutex<Fed>>);

impl Read for FedReader {
    fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
        let mut fed = self.0.lock().unwrap();
        if !fed.bytes.is_empty() {
            let amt = usize::min(buf.len(), fed.bytes.len());
            for (slot, byte) in buf.iter_mut().zip(fed.bytes.drain(..amt)) {
                *slot = byte;
            }
            return Ok(amt);
        }
        if fed.eof {
            fed.eof = false;
            return Ok(0);
        }
        Err(io::ErrorKind::WouldBlock.into())
    }
}

/// The sink of a custom output port: a buffer the Steel side hands to `write-out`.
pub(crate) struct WrittenBuffer(pub(crate) Arc<Mutex<Vec<u8>>>);

impl Write for WrittenBuffer {
    fn write(&mut self, buf: &[u8]) -> io::Result<usize> {
        self.0.lock().unwrap().extend_from_slice(buf);
        Ok(buf.len())
    }

    fn flush(&mut self) -> io::Result<()> {
        Ok(())
    }
}

impl PartialEq for SteelPort {
    fn eq(&self, other: &Self) -> bool {
        Gc::ptr_eq(&self.port, &other.port)
    }
}

impl Eq for SteelPort {}

impl Hash for SteelPort {
    fn hash<H: core::hash::Hasher>(&self, state: &mut H) {
        Gc::as_ptr(&self.port).hash(state);
    }
}

impl core::fmt::Display for SteelPort {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        match &self.port.custom {
            Some(custom) if custom.fed.is_some() => write!(f, "#<input-port:{}>", custom.name),
            Some(custom) => write!(f, "#<output-port:{}>", custom.name),
            None => write!(f, "{}", self.port.read()),
        }
    }
}

// pub trait PortLike {
//     fn as_any_ref(&self) -> &dyn Any;
//     fn into_port(self) -> SteelVal;
// }

// impl<T: Write + Send + Sync + 'static> PortLike for T {
//     fn as_any_ref(&self) -> &dyn Any {
//         self as &dyn Any
//     }

//     //
//     fn into_port(self) -> SteelVal {}
// }

const MIN_CHUNK: usize = 8 * 1024;
const MAX_STREAM_CHUNK: usize = 64 * 1024;

#[derive(Debug)]
struct SuspendedRead {
    state: ParserState,
    pending: usize,
}

#[derive(Debug)]
pub struct Peekable<R> {
    inner: R,
    buf: Vec<u8>,
    pos: usize,
    chunk: usize,
    consumed_any: bool,
    deadline: bool,
    suspended: Option<Box<SuspendedRead>>,
}

impl<T> Peekable<T> {
    pub fn new(inner: T) -> Self {
        Peekable {
            inner,
            buf: Vec::new(),
            pos: 0,
            chunk: MIN_CHUNK,
            consumed_any: false,
            deadline: false,
            suspended: None,
        }
    }

    pub fn with_deadline(inner: T) -> Self {
        Peekable {
            deadline: true,
            ..Peekable::new(inner)
        }
    }

    pub fn at_source_start(&self) -> bool {
        !self.consumed_any
    }

    fn map_inner<U>(self, op: impl FnOnce(T) -> U) -> Peekable<U> {
        Peekable {
            inner: op(self.inner),
            buf: self.buf,
            pos: self.pos,
            chunk: self.chunk,
            consumed_any: self.consumed_any,
            deadline: self.deadline,
            suspended: self.suspended,
        }
    }

    pub fn pending(&self) -> &[u8] {
        &self.buf[self.pos..]
    }

    pub fn pending_is_empty(&self) -> bool {
        self.pos >= self.buf.len()
    }

    // For a line of at most `max` bytes before its `\n`: how much of what's
    // buffered to take as the line, None inside when it runs longer, and None
    // when more has to be read to tell.
    fn line_within(&self, max: usize) -> Option<Option<usize>> {
        let pending = self.pending();
        let window = &pending[..pending.len().min(max.saturating_add(1))];
        match window.iter().position(|b| *b == b'\n') {
            Some(pos) => Some(Some(pos + 1)),
            None if pending.len() > max => Some(None),
            None => None,
        }
    }

    fn take_line_of(&mut self, amt: Option<usize>, buf: &mut String) -> MaybeBlocking<Option<usize>> {
        if let Some(amt) = amt {
            buf.push_str(&String::from_utf8_lossy(&self.pending()[..amt]));
            self.consume(amt);
        }

        MaybeBlocking::Nonblocking(amt)
    }

    pub fn consume(&mut self, amt: usize) {
        self.consumed_any |= amt > 0;
        self.suspended = None;
        self.chunk = MIN_CHUNK;
        self.pos = usize::min(self.pos + amt, self.buf.len());

        if self.pos >= self.buf.len() {
            self.buf.clear();
            self.pos = 0;
        } else if self.pos >= self.buf.len() / 2 {
            self.buf.drain(..self.pos);
            self.pos = 0;
        }
    }

    fn discard_read_ahead(&mut self) {
        self.buf.clear();
        self.pos = 0;
        self.chunk = MIN_CHUNK;
        self.suspended = None;
    }

    pub fn take_parse_state(&mut self) -> Option<ParserState> {
        let saved = self.suspended.take()?;

        (saved.pending <= self.pending().len()).then_some(saved.state)
    }

    pub fn save_parse_state(&mut self, state: Option<ParserState>) {
        let pending = self.pending().len();

        self.suspended = state.map(|state| Box::new(SuspendedRead { state, pending }));
    }

    fn take_pending(&mut self, out: &mut Vec<u8>) {
        self.consumed_any |= self.pos < self.buf.len();
        self.suspended = None;
        out.extend_from_slice(&self.buf[self.pos..]);
        self.buf.clear();
        self.pos = 0;
    }
}

impl<R: Read> Peekable<R> {
    fn fill(&mut self, amt: usize) -> Result<MaybeBlocking<usize>> {
        let start = self.buf.len();
        self.buf.resize(start + amt, 0);

        let mut filled = 0;
        let result = read_full(
            &mut self.inner,
            &mut self.buf[start..],
            &mut filled,
            self.deadline,
        );

        self.buf.truncate(start + filled);

        match result? {
            MaybeBlocking::Nonblocking(()) => Ok(MaybeBlocking::Nonblocking(filled)),
            MaybeBlocking::WouldBlock => Ok(MaybeBlocking::WouldBlock),
        }
    }

    pub fn fill_chunk(&mut self, max: usize) -> Result<MaybeBlocking<usize>> {
        let unfinished = !self.pending_is_empty();
        let start = self.buf.len();
        self.buf.resize(start + usize::min(self.chunk, max), 0);

        let result = loop {
            match self.inner.read(&mut self.buf[start..]) {
                Err(err) if err.kind() == io::ErrorKind::Interrupted => {}
                other => break other,
            }
        };

        match result {
            Ok(amt) => {
                self.buf.truncate(start + amt);

                if unfinished && amt > 0 {
                    self.chunk = usize::min(self.chunk.saturating_mul(2), max);
                }

                Ok(MaybeBlocking::Nonblocking(amt))
            }
            Err(err) if blocked(&err, self.deadline) => {
                self.buf.truncate(start);
                Ok(MaybeBlocking::WouldBlock)
            }
            Err(err) => {
                self.buf.truncate(start);
                Err(err.into())
            }
        }
    }

    fn read_byte(&mut self) -> Result<MaybeBlocking<Option<u8>>> {
        if !self.pending_is_empty() {
            let byte = self.buf[self.pos];
            self.consume(1);
            return Ok(MaybeBlocking::Nonblocking(Some(byte)));
        }

        let mut byte = [0];
        if let Err(err) = self.inner.read_exact(&mut byte) {
            if err.kind() == io::ErrorKind::UnexpectedEof {
                return Ok(MaybeBlocking::Nonblocking(None));
            }

            if blocked(&err, self.deadline) {
                return Ok(MaybeBlocking::WouldBlock);
            }

            return Err(err.into());
        }

        self.consumed_any = true;

        Ok(MaybeBlocking::Nonblocking(Some(byte[0])))
    }

    fn peek_char(&mut self) -> Result<MaybeBlocking<Option<char>>> {
        Ok(match self.peek_char_pending()? {
            MaybeBlocking::Nonblocking(peeked) => {
                MaybeBlocking::Nonblocking(peeked.map(|(c, _)| c))
            }
            MaybeBlocking::WouldBlock => MaybeBlocking::WouldBlock,
        })
    }

    fn read_char(&mut self) -> Result<MaybeBlocking<Option<char>>> {
        Ok(match self.peek_char_pending()? {
            MaybeBlocking::Nonblocking(Some((c, pending))) => {
                self.consume(pending);

                MaybeBlocking::Nonblocking(Some(c))
            }
            MaybeBlocking::Nonblocking(None) => MaybeBlocking::Nonblocking(None),
            MaybeBlocking::WouldBlock => MaybeBlocking::WouldBlock,
        })
    }

    fn peek_char_pending(&mut self) -> Result<MaybeBlocking<Option<(char, usize)>>> {
        loop {
            let upto = usize::min(self.pending().len(), 4);

            if upto > 0 {
                let pending = self.pending();

                match core::str::from_utf8(&pending[..upto]) {
                    Ok(str) => return Ok(first_char(str)),
                    Err(err) if err.valid_up_to() > 0 => {
                        let valid = core::str::from_utf8(&pending[..err.valid_up_to()]).unwrap();

                        return Ok(first_char(valid));
                    }
                    Err(err) if err.error_len().is_some() || upto == 4 => {
                        return Ok(replacement_character(err.error_len().unwrap_or(1)));
                    }
                    Err(_) => {}
                }
            }

            match self.fill(1)? {
                MaybeBlocking::WouldBlock => return Ok(MaybeBlocking::WouldBlock),
                MaybeBlocking::Nonblocking(0) => {
                    if upto == 0 {
                        return Ok(MaybeBlocking::Nonblocking(None));
                    }

                    return Ok(replacement_character(upto));
                }
                MaybeBlocking::Nonblocking(_) => {}
            }
        }
    }

    fn peek_byte(&mut self) -> Result<MaybeBlocking<Option<u8>>> {
        if !self.pending_is_empty() {
            return Ok(MaybeBlocking::Nonblocking(Some(self.buf[self.pos])));
        }

        match self.fill(1)? {
            MaybeBlocking::WouldBlock => Ok(MaybeBlocking::WouldBlock),
            MaybeBlocking::Nonblocking(0) => Ok(MaybeBlocking::Nonblocking(None)),
            MaybeBlocking::Nonblocking(_) => {
                Ok(MaybeBlocking::Nonblocking(Some(self.buf[self.pos])))
            }
        }
    }

    pub fn read_bytes_amt(&mut self, buf: &mut [u8]) -> Result<MaybeBlocking<usize>> {
        let at_source_start = self.at_source_start();
        let mut amt = 0;

        if !buf.is_empty() && !self.pending_is_empty() {
            let len = usize::min(buf.len(), self.pending().len());
            buf[..len].copy_from_slice(&self.buf[self.pos..self.pos + len]);

            amt = len;
            self.consume(len);
        }

        let peeked = amt;

        match read_full(&mut self.inner, &mut buf[peeked..], &mut amt, self.deadline) {
            Ok(MaybeBlocking::Nonblocking(())) => {
                self.consumed_any |= amt > 0;

                Ok(MaybeBlocking::Nonblocking(amt))
            }
            Ok(MaybeBlocking::WouldBlock) => Ok(MaybeBlocking::WouldBlock),
            Err(err) => {
                self.unconsume(&buf[..amt], at_source_start);

                Err(err)
            }
        }
    }

    pub fn read_to_end_pending(&mut self, buf: &mut Vec<u8>) -> Result<MaybeBlocking<usize>> {
        let at_source_start = self.at_source_start();
        let start = buf.len();

        self.take_pending(buf);

        if let Err(err) = self.inner.read_to_end(buf) {
            self.put_back(buf.split_off(start), at_source_start);

            if blocked(&err, self.deadline) {
                return Ok(MaybeBlocking::WouldBlock);
            }

            return Err(err.into());
        }

        self.consumed_any |= buf.len() > start;

        Ok(MaybeBlocking::Nonblocking(buf.len() - start))
    }

    pub fn read_to_string_pending(&mut self, buf: &mut String) -> Result<MaybeBlocking<usize>> {
        let at_source_start = self.at_source_start();
        let mut bytes = Vec::new();

        self.take_pending(&mut bytes);

        if let Err(err) = self.inner.read_to_end(&mut bytes) {
            self.put_back(bytes, at_source_start);

            if blocked(&err, self.deadline) {
                return Ok(MaybeBlocking::WouldBlock);
            }

            return Err(err.into());
        }

        let amt = bytes.len();

        buf.push_str(&String::from_utf8_lossy(&bytes));
        self.consumed_any |= amt > 0;

        Ok(MaybeBlocking::Nonblocking(amt))
    }

    fn unconsume(&mut self, bytes: &[u8], at_source_start: bool) {
        debug_assert!(self.pending_is_empty());

        self.buf.splice(..self.pos, bytes.iter().copied());
        self.pos = 0;
        self.consumed_any = !at_source_start;
        self.suspended = None;
    }

    fn put_back(&mut self, bytes: Vec<u8>, at_source_start: bool) {
        debug_assert!(self.buf.is_empty());

        self.buf = bytes;
        self.pos = 0;
        self.consumed_any = !at_source_start;
        self.suspended = None;
    }

    fn read_line_pending_unbuffered(&mut self, buf: &mut String) -> Result<MaybeBlocking<usize>> {
        let mut scanned = 0;

        loop {
            if let Some(pos) = self.pending()[scanned..].iter().position(|b| *b == b'\n') {
                return Ok(self.take_line(scanned + pos + 1, buf));
            }

            scanned = self.pending().len();

            match self.fill_chunk(MAX_STREAM_CHUNK)? {
                MaybeBlocking::Nonblocking(0) => {
                    return Ok(self.take_line(self.pending().len(), buf))
                }
                MaybeBlocking::Nonblocking(_) => {}
                MaybeBlocking::WouldBlock => return Ok(MaybeBlocking::WouldBlock),
            }
        }
    }

    // `read_line_pending_unbuffered` for a line of at most `max` bytes before its
    // `\n`. A longer one is left unread, and gives None.
    fn read_line_limited_pending_unbuffered(
        &mut self,
        max: usize,
        buf: &mut String,
    ) -> Result<MaybeBlocking<Option<usize>>> {
        loop {
            if let Some(found) = self.line_within(max) {
                return Ok(self.take_line_of(found, buf));
            }

            match self.fill_chunk(MAX_STREAM_CHUNK)? {
                MaybeBlocking::Nonblocking(0) => {
                    let amt = self.pending().len();
                    return Ok(self.take_line_of(Some(amt), buf));
                }
                MaybeBlocking::Nonblocking(_) => {}
                MaybeBlocking::WouldBlock => return Ok(MaybeBlocking::WouldBlock),
            }
        }
    }

    fn take_line(&mut self, amt: usize, buf: &mut String) -> MaybeBlocking<usize> {
        buf.push_str(&String::from_utf8_lossy(&self.pending()[..amt]));
        self.consume(amt);

        MaybeBlocking::Nonblocking(amt)
    }
}

pub enum StdioError {
    Unsupported(SteelPortRepr),
    Buffered(SteelPortRepr),
}

impl StdioError {
    pub fn into_port(self) -> SteelPortRepr {
        match self {
            StdioError::Unsupported(port) | StdioError::Buffered(port) => port,
        }
    }

    pub fn is_buffered(&self) -> bool {
        matches!(self, StdioError::Buffered(_))
    }
}

impl<R> Peekable<BufReader<R>> {
    fn buffered(&self) -> usize {
        self.pending().len() + self.inner.buffer().len()
    }
}

impl<R: Read + Seek> Peekable<BufReader<R>> {
    fn position(&mut self) -> io::Result<u64> {
        let ahead = self.buffered() as u64;

        Ok(self
            .inner
            .get_mut()
            .stream_position()?
            .saturating_sub(ahead))
    }

    fn rewind_read_ahead(&mut self) -> io::Result<()> {
        if self.buffered() == 0 {
            return Ok(());
        }

        let at = self.position()?;
        self.inner.seek(io::SeekFrom::Start(at))?;
        self.discard_read_ahead();

        Ok(())
    }
}

// Moves what `src` has ready into `dest`, up to and including a `\n`, and at
// most `want` bytes. 0 at the end of `src`.
fn fill_line_from(src: &mut impl BufRead, dest: &mut Vec<u8>, want: usize) -> io::Result<usize> {
    let available = src.fill_buf()?;
    let window = &available[..available.len().min(want)];
    let amt = window
        .iter()
        .position(|b| *b == b'\n')
        .map_or(window.len(), |pos| pos + 1);
    dest.extend_from_slice(&available[..amt]);
    src.consume(amt);
    Ok(amt)
}

impl<R: Read> Peekable<R> {
    // A line of at most `max` bytes before its `\n`, reading more with `fill`
    // (see `fill_line_from`). A longer one is left unread, and gives None.
    fn read_line_limited_with(
        &mut self,
        max: usize,
        buf: &mut String,
        mut fill: impl FnMut(&mut Self, usize) -> io::Result<usize>,
    ) -> Result<MaybeBlocking<Option<usize>>> {
        loop {
            if let Some(found) = self.line_within(max) {
                return Ok(self.take_line_of(found, buf));
            }

            // At most `max` are buffered, or the line would be too long
            let want = max + 1 - self.pending().len();
            match fill(self, want) {
                Ok(0) => {
                    let amt = self.pending().len();
                    return Ok(self.take_line_of(Some(amt), buf));
                }
                Ok(_) => {}
                Err(err) if err.kind() == io::ErrorKind::Interrupted => {}
                Err(err) if blocked(&err, self.deadline) => return Ok(MaybeBlocking::WouldBlock),
                Err(err) => return Err(err.into()),
            }
        }
    }
}

impl<R: BufRead> Peekable<R> {
    pub fn read_line_limited_pending(
        &mut self,
        max: usize,
        buf: &mut String,
    ) -> Result<MaybeBlocking<Option<usize>>> {
        self.read_line_limited_with(max, buf, |this, want| {
            fill_line_from(&mut this.inner, &mut this.buf, want)
        })
    }

    pub fn read_line_pending(&mut self, buf: &mut String) -> Result<MaybeBlocking<usize>> {
        if let Some(pos) = self.pending().iter().position(|b| *b == b'\n') {
            return Ok(self.take_line(pos + 1, buf));
        }

        if let Err(err) = self.inner.read_until(b'\n', &mut self.buf) {
            if blocked(&err, self.deadline) {
                return Ok(MaybeBlocking::WouldBlock);
            }

            return Err(err.into());
        }

        Ok(self.take_line(self.pending().len(), buf))
    }
}

impl Peekable<Stdin> {
    pub fn read_line_limited_pending_stdin(
        &mut self,
        max: usize,
        buf: &mut String,
    ) -> Result<MaybeBlocking<Option<usize>>> {
        self.read_line_limited_with(max, buf, |this, want| {
            fill_line_from(&mut this.inner.lock(), &mut this.buf, want)
        })
    }

    pub fn read_line_pending_stdin(&mut self, buf: &mut String) -> Result<MaybeBlocking<usize>> {
        if let Some(pos) = self.pending().iter().position(|b| *b == b'\n') {
            return Ok(self.take_line(pos + 1, buf));
        }

        if let Err(err) = self.inner.lock().read_until(b'\n', &mut self.buf) {
            if blocked(&err, self.deadline) {
                return Ok(MaybeBlocking::WouldBlock);
            }

            return Err(err.into());
        }

        Ok(self.take_line(self.pending().len(), buf))
    }
}

fn first_char(str: &str) -> MaybeBlocking<Option<(char, usize)>> {
    MaybeBlocking::Nonblocking(str.chars().next().map(|c| (c, c.len_utf8())))
}

fn replacement_character(amt: usize) -> MaybeBlocking<Option<(char, usize)>> {
    MaybeBlocking::Nonblocking(Some((char::REPLACEMENT_CHARACTER, amt)))
}

// Note: a read that times out is WouldBlock on unix and TimedOut on windows... for some reason?
fn blocked(err: &io::Error, deadline: bool) -> bool {
    err.kind() == io::ErrorKind::WouldBlock || (deadline && err.kind() == io::ErrorKind::TimedOut)
}

fn read_full<R: Read>(
    mut reader: R,
    mut buf: &mut [u8],
    amt: &mut usize,
    deadline: bool,
) -> Result<MaybeBlocking<()>> {
    while !buf.is_empty() {
        match reader.read(buf) {
            Ok(0) => break,
            Ok(n) => {
                *amt += n;
                buf = &mut buf[n..];
            }
            Err(err) if err.kind() == io::ErrorKind::Interrupted => {}
            Err(err) if blocked(&err, deadline) => {
                if *amt == 0 {
                    return Ok(MaybeBlocking::WouldBlock);
                } else {
                    break;
                }
            }
            Err(err) => return Err(err.into()),
        }
    }

    Ok(MaybeBlocking::Nonblocking(()))
}

// #[derive(Debug)]
// Checks there is memory for the rest of a file before reading all of it
fn reserve_file(who: &str, file: &mut Peekable<BufReader<File>>) -> Result<()> {
    let len = file
        .inner
        .get_ref()
        .metadata()
        .map(|metadata| metadata.len())
        .unwrap_or(0);
    crate::memory::reserve_memory(who, len as usize)
}

pub enum SteelPortRepr {
    FileInput(String, Peekable<BufReader<File>>),
    FileOutput(String, BufWriter<File>),
    FileInputOutput(String, Peekable<BufReader<File>>),
    StdInput(Peekable<Stdin>),
    StdOutput(Stdout),
    StdError(Stderr),
    ChildStdOutput(Peekable<BufReader<ChildStdout>>),
    ChildStdError(Peekable<BufReader<ChildStderr>>),
    ChildStdInput(BufWriter<ChildStdin>),
    StringInput(Peekable<Cursor<Vec<u8>>>),
    StringOutput(Vec<u8>),

    // TODO: This does not need to be Arc<Mutex<dyn ...>> - it can
    // get away with just Box<dyn ...> - and also it should be dyn Portlike
    // with blanket trait impls to do the thing otherwise.
    DynWriter(Arc<Mutex<dyn Write + Send + Sync>>),
    DynReader(Peekable<BufReader<Box<dyn Read + Send + Sync>>>),
    TcpStream(Peekable<TcpStream>),
    // DynReader(Box<dyn Read>),
    Closed,
}

impl core::fmt::Debug for SteelPortRepr {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        match self {
            SteelPortRepr::FileInput(name, w) => {
                f.debug_tuple("FileInput").field(name).field(w).finish()
            }
            SteelPortRepr::FileOutput(name, w) => {
                f.debug_tuple("FileOutput").field(name).field(w).finish()
            }
            SteelPortRepr::FileInputOutput(name, w) => f
                .debug_tuple("FileInputOutput")
                .field(name)
                .field(w)
                .finish(),
            SteelPortRepr::StdInput(s) => f.debug_tuple("StdInput").field(s).finish(),
            SteelPortRepr::StdOutput(s) => f.debug_tuple("StdOutput").field(s).finish(),
            SteelPortRepr::StdError(s) => f.debug_tuple("StdError").field(s).finish(),
            SteelPortRepr::ChildStdOutput(s) => f.debug_tuple("ChildStdOutput").field(s).finish(),
            SteelPortRepr::ChildStdError(s) => f.debug_tuple("ChildStdError").field(s).finish(),
            SteelPortRepr::ChildStdInput(s) => f.debug_tuple("ChildStdInput").field(s).finish(),
            SteelPortRepr::StringInput(s) => f.debug_tuple("StringInput").field(s).finish(),
            SteelPortRepr::StringOutput(s) => f.debug_tuple("StringOutput").field(s).finish(),
            SteelPortRepr::DynWriter(_) => f.debug_tuple("DynWriter").field(&"#<opaque>").finish(),
            SteelPortRepr::DynReader(_) => f
                .debug_tuple("DynReader")
                .field(&"#<opaque-reader>")
                .finish(),
            SteelPortRepr::TcpStream(_) => f.debug_tuple("TcpStream").finish(),
            SteelPortRepr::Closed => f.debug_tuple("Closed").finish(),
        }
    }
}

impl core::fmt::Display for SteelPortRepr {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        match self {
            SteelPortRepr::FileInput(file, _) => write!(f, "#<input-port:{file}>"),
            SteelPortRepr::FileOutput(file, _) => write!(f, "#<output-port:{file}>"),
            SteelPortRepr::FileInputOutput(file, _) => {
                write!(f, "#<input-output-port:{file}>")
            }
            SteelPortRepr::StdInput(_) => write!(f, "#<input-port:stdin>"),
            SteelPortRepr::StdOutput(_) => write!(f, "#<output-port:stdout>"),
            SteelPortRepr::StdError(_) => write!(f, "#<output-port:stderr>"),
            SteelPortRepr::ChildStdOutput(_) => write!(f, "#<input-port:child-stdout>"),
            SteelPortRepr::ChildStdError(_) => write!(f, "#<input-port:child-stderr>"),
            SteelPortRepr::ChildStdInput(_) => write!(f, "#<output-port:child-stdin>"),
            SteelPortRepr::StringInput(_) => write!(f, "#<input-port:string>"),
            SteelPortRepr::StringOutput(_) => write!(f, "#<output-port:string>"),
            SteelPortRepr::DynWriter(_) => write!(f, "#<output-port:opaque>"),
            SteelPortRepr::DynReader(_) => write!(f, "#<input-port:opaque>"),
            SteelPortRepr::TcpStream(_) => write!(f, "#<port:tcp>"),
            SteelPortRepr::Closed => write!(f, "#<port:closed>"),
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum SendablePort {
    StdInput,
    StdOutput,
    StdError,
    // BoxDynWriter(Arc<Mutex<dyn Write + Send + Sync>>),
    Closed,
}

impl SendablePort {
    fn from_port_repr(value: &SteelPortRepr) -> Result<SendablePort> {
        match value {
            SteelPortRepr::StdInput(_) => Ok(SendablePort::StdInput),
            SteelPortRepr::StdOutput(_) => Ok(SendablePort::StdOutput),
            SteelPortRepr::StdError(_) => Ok(SendablePort::StdError),
            SteelPortRepr::Closed => Ok(SendablePort::Closed),
            _ => stop!(Generic => "Unable to send port across threads: {}", value),
        }
    }

    pub fn from_port(value: SteelPort) -> Result<SendablePort> {
        Self::from_port_repr(&value.port.read())
    }
}

impl SteelPort {
    /// A port over `repr`
    pub fn new(repr: SteelPortRepr) -> SteelPort {
        SteelPort {
            port: PortCell::new(repr),
        }
    }

    pub fn from_sendable_port(value: SendablePort) -> Self {
        match value {
            SendablePort::StdInput => {
                SteelPort::new(SteelPortRepr::StdInput(Peekable::new(io::stdin())))
            }
            SendablePort::StdOutput => SteelPort::new(SteelPortRepr::StdOutput(io::stdout())),
            SendablePort::StdError => SteelPort::new(SteelPortRepr::StdError(io::stderr())),
            SendablePort::Closed => SteelPort::new(SteelPortRepr::Closed),
        }
    }
}

macro_rules! port_read_str_fn {
    ($br: expr, $fn: ident) => {{
        let mut result = String::new();
        let size = $br.$fn(&mut result)?;

        Ok(size.map(|size| (size, result)))
    }};
}

macro_rules! port_read_vec_fn {
    ($br: expr, $fn: ident) => {{
        let mut result = Vec::new();
        let size = $br.$fn(&mut result)?;

        Ok(size.map(|size| (size, result)))
    }};
}

fn file_as_stdio(
    name: String,
    peekable: Peekable<BufReader<File>>,
    rebuild: fn(String, Peekable<BufReader<File>>) -> SteelPortRepr,
) -> core::result::Result<std::process::Stdio, StdioError> {
    let buffered = peekable.buffered();

    let Ok(mut file) = peekable.inner.get_ref().try_clone() else {
        return Err(StdioError::Unsupported(rebuild(name, peekable)));
    };

    if buffered == 0 {
        return Ok(file.into());
    }

    match file.seek(io::SeekFrom::Current(-(buffered as i64))) {
        Ok(_) => Ok(file.into()),
        Err(_) => Err(StdioError::Buffered(rebuild(name, peekable))),
    }
}

impl SteelPortRepr {
    pub fn take(&mut self) -> Self {
        core::mem::replace(self, SteelPortRepr::Closed)
    }

    pub fn as_stdio(self) -> core::result::Result<std::process::Stdio, StdioError> {
        match self {
            SteelPortRepr::FileInput(name, peekable) => {
                file_as_stdio(name, peekable, SteelPortRepr::FileInput)
            }
            SteelPortRepr::FileInputOutput(name, peekable) => {
                file_as_stdio(name, peekable, SteelPortRepr::FileInputOutput)
            }
            SteelPortRepr::FileOutput(_, buf_writer) => {
                let guard = buf_writer.get_ref().try_clone().unwrap();
                Ok(guard.into())
            }
            SteelPortRepr::StdOutput(_) => Ok(std::io::stdout().into()),
            SteelPortRepr::StdError(_) => Ok(std::io::stderr().into()),
            SteelPortRepr::ChildStdOutput(peekable) => {
                if peekable.buffered() > 0 {
                    return Err(StdioError::Buffered(SteelPortRepr::ChildStdOutput(
                        peekable,
                    )));
                }

                Ok(peekable.inner.into_inner().into())
            }
            SteelPortRepr::ChildStdError(peekable) => {
                if peekable.buffered() > 0 {
                    return Err(StdioError::Buffered(SteelPortRepr::ChildStdError(peekable)));
                }

                Ok(peekable.inner.into_inner().into())
            }
            SteelPortRepr::ChildStdInput(buf_writer) => Ok(buf_writer.into_inner().unwrap().into()),
            _ => Err(StdioError::Unsupported(self)),
        }
    }

    pub fn read_line(&mut self) -> Result<MaybeBlocking<(usize, String)>> {
        match self {
            SteelPortRepr::FileInput(_, br) | SteelPortRepr::FileInputOutput(_, br) => {
                port_read_str_fn!(br, read_line_pending)
            }
            SteelPortRepr::StdInput(br) => port_read_str_fn!(br, read_line_pending_stdin),
            SteelPortRepr::StringInput(s) => port_read_str_fn!(s, read_line_pending),
            SteelPortRepr::ChildStdOutput(br) => port_read_str_fn!(br, read_line_pending),
            SteelPortRepr::ChildStdError(br) => port_read_str_fn!(br, read_line_pending),
            SteelPortRepr::DynReader(br) => port_read_str_fn!(br, read_line_pending),
            SteelPortRepr::TcpStream(t) => port_read_str_fn!(t, read_line_pending_unbuffered),
            _ => stop!(ContractViolation => "expected input-port?, found {}", self),
        }
    }

    /// `read_line` for a line of at most `max` bytes before its `\n`. A longer
    /// one is left unread, and gives None.
    pub fn read_line_limited(&mut self, max: usize) -> Result<MaybeBlocking<Option<(usize, String)>>> {
        let mut result = String::new();
        let size = match self {
            SteelPortRepr::FileInput(_, br) | SteelPortRepr::FileInputOutput(_, br) => {
                br.read_line_limited_pending(max, &mut result)?
            }
            SteelPortRepr::StdInput(br) => br.read_line_limited_pending_stdin(max, &mut result)?,
            SteelPortRepr::StringInput(s) => s.read_line_limited_pending(max, &mut result)?,
            SteelPortRepr::ChildStdOutput(br) => br.read_line_limited_pending(max, &mut result)?,
            SteelPortRepr::ChildStdError(br) => br.read_line_limited_pending(max, &mut result)?,
            SteelPortRepr::DynReader(br) => br.read_line_limited_pending(max, &mut result)?,
            SteelPortRepr::TcpStream(t) => {
                t.read_line_limited_pending_unbuffered(max, &mut result)?
            }
            _ => stop!(ContractViolation => "expected input-port?, found {}", self),
        };

        Ok(size.map(|size| size.map(|size| (size, result))))
    }

    pub fn flush(&mut self) -> Result<()> {
        match self {
            SteelPortRepr::FileOutput(_, s) => Ok(s.flush()?),
            SteelPortRepr::FileInputOutput(_, _) => Ok(()),
            SteelPortRepr::StdOutput(s) => Ok(s.flush()?),
            SteelPortRepr::StdError(s) => Ok(s.flush()?),
            SteelPortRepr::ChildStdInput(s) => Ok(s.flush()?),
            SteelPortRepr::StringOutput(s) => Ok(s.flush()?),
            SteelPortRepr::DynWriter(s) => Ok(s.lock().unwrap().flush()?),
            SteelPortRepr::TcpStream(t) => Ok(t.inner.flush()?),
            SteelPortRepr::Closed => Ok(()),
            _ => stop!(ContractViolation => "expected output-port?, found {}", self),
        }
    }

    pub fn position(&mut self) -> Result<u64> {
        match self {
            SteelPortRepr::FileInput(_, br) | SteelPortRepr::FileInputOutput(_, br) => {
                Ok(br.position()?)
            }
            SteelPortRepr::FileOutput(_, bw) => {
                let buffered = bw.buffer().len() as u64;

                Ok(bw.get_mut().stream_position()? + buffered)
            }
            SteelPortRepr::StringInput(s) => {
                Ok(s.inner.position().saturating_sub(s.pending().len() as u64))
            }
            SteelPortRepr::StringOutput(s) => Ok(s.len() as u64),
            SteelPortRepr::Closed => stop!(Io => "port is closed"),
            _ => stop!(ContractViolation => "this port has no position: {}", self),
        }
    }

    pub fn set_position(&mut self, from: io::SeekFrom) -> Result<u64> {
        let from = match from {
            io::SeekFrom::Current(offset) => {
                let at = self.position()?;

                match at.checked_add_signed(offset) {
                    Some(to) => io::SeekFrom::Start(to),
                    None => {
                        stop!(ContractViolation => "a seek of {} from {} leaves the stream", offset, at)
                    }
                }
            }
            from => from,
        };

        match self {
            SteelPortRepr::FileInput(_, br) | SteelPortRepr::FileInputOutput(_, br) => {
                let at = br.inner.seek(from)?;
                br.discard_read_ahead();
                br.consumed_any = at != 0;

                Ok(at)
            }
            SteelPortRepr::FileOutput(_, bw) => Ok(bw.seek(from)?),
            SteelPortRepr::StringInput(s) => {
                let at = s.inner.seek(from)?;
                s.discard_read_ahead();
                s.consumed_any = at != 0;

                Ok(at)
            }
            SteelPortRepr::Closed => stop!(Io => "port is closed"),
            _ => stop!(ContractViolation => "this port cannot be positioned: {}", self),
        }
    }

    /// The metadata of the open file behind a file port
    pub fn file_metadata(&self) -> Result<std::fs::Metadata> {
        match self {
            SteelPortRepr::FileInput(_, br) | SteelPortRepr::FileInputOutput(_, br) => {
                Ok(br.inner.get_ref().metadata()?)
            }
            SteelPortRepr::FileOutput(_, bw) => Ok(bw.get_ref().metadata()?),
            SteelPortRepr::Closed => stop!(Io => "port is closed"),
            _ => stop!(ContractViolation => "expected a file port, found {}", self),
        }
    }

    pub fn truncate(&mut self, length: u64) -> Result<()> {
        match self {
            SteelPortRepr::FileOutput(_, bw) => {
                bw.flush()?;

                Ok(bw.get_ref().set_len(length)?)
            }
            SteelPortRepr::FileInputOutput(_, br) => {
                br.rewind_read_ahead()?;

                Ok(br.inner.get_ref().set_len(length)?)
            }
            SteelPortRepr::Closed => stop!(Io => "port is closed"),
            _ => stop!(ContractViolation => "expected a file output port, found {}", self),
        }
    }

    pub fn sync(&mut self) -> Result<()> {
        match self {
            SteelPortRepr::FileOutput(_, bw) => {
                bw.flush()?;

                Ok(bw.get_ref().sync_all()?)
            }
            SteelPortRepr::FileInputOutput(_, br) => Ok(br.inner.get_ref().sync_all()?),
            _ => self.flush(),
        }
    }

    pub fn has_position(&mut self) -> bool {
        self.position().is_ok()
    }

    pub fn has_set_position(&mut self) -> bool {
        matches!(
            self,
            SteelPortRepr::FileInput(_, _)
                | SteelPortRepr::FileOutput(_, _)
                | SteelPortRepr::FileInputOutput(_, _)
                | SteelPortRepr::StringInput(_)
        ) && self.position().is_ok()
    }

    pub fn pending(&self) -> &[u8] {
        match self {
            SteelPortRepr::FileInput(_, br) | SteelPortRepr::FileInputOutput(_, br) => br.pending(),
            SteelPortRepr::StdInput(br) => br.pending(),
            SteelPortRepr::StringInput(s) => s.pending(),
            SteelPortRepr::ChildStdOutput(br) => br.pending(),
            SteelPortRepr::ChildStdError(br) => br.pending(),
            SteelPortRepr::DynReader(br) => br.pending(),
            SteelPortRepr::TcpStream(t) => t.pending(),
            _ => &[],
        }
    }

    pub fn at_source_start(&self) -> bool {
        match self {
            SteelPortRepr::FileInput(_, br) | SteelPortRepr::FileInputOutput(_, br) => {
                br.at_source_start()
            }
            SteelPortRepr::StdInput(br) => br.at_source_start(),
            SteelPortRepr::StringInput(s) => s.at_source_start(),
            SteelPortRepr::ChildStdOutput(br) => br.at_source_start(),
            SteelPortRepr::ChildStdError(br) => br.at_source_start(),
            SteelPortRepr::DynReader(br) => br.at_source_start(),
            SteelPortRepr::TcpStream(t) => t.at_source_start(),
            _ => false,
        }
    }

    pub fn take_parse_state(&mut self) -> Option<ParserState> {
        match self {
            SteelPortRepr::FileInput(_, br) | SteelPortRepr::FileInputOutput(_, br) => {
                br.take_parse_state()
            }
            SteelPortRepr::StdInput(br) => br.take_parse_state(),
            SteelPortRepr::StringInput(s) => s.take_parse_state(),
            SteelPortRepr::ChildStdOutput(br) => br.take_parse_state(),
            SteelPortRepr::ChildStdError(br) => br.take_parse_state(),
            SteelPortRepr::DynReader(br) => br.take_parse_state(),
            SteelPortRepr::TcpStream(t) => t.take_parse_state(),
            _ => None,
        }
    }

    pub fn save_parse_state(&mut self, state: Option<ParserState>) {
        match self {
            SteelPortRepr::FileInput(_, br) | SteelPortRepr::FileInputOutput(_, br) => {
                br.save_parse_state(state)
            }
            SteelPortRepr::StdInput(br) => br.save_parse_state(state),
            SteelPortRepr::StringInput(s) => s.save_parse_state(state),
            SteelPortRepr::ChildStdOutput(br) => br.save_parse_state(state),
            SteelPortRepr::ChildStdError(br) => br.save_parse_state(state),
            SteelPortRepr::DynReader(br) => br.save_parse_state(state),
            SteelPortRepr::TcpStream(t) => t.save_parse_state(state),
            _ => {}
        }
    }

    pub fn consume_pending(&mut self, amt: usize) {
        match self {
            SteelPortRepr::FileInput(_, br) | SteelPortRepr::FileInputOutput(_, br) => {
                br.consume(amt)
            }
            SteelPortRepr::StdInput(br) => br.consume(amt),
            SteelPortRepr::StringInput(s) => s.consume(amt),
            SteelPortRepr::ChildStdOutput(br) => br.consume(amt),
            SteelPortRepr::ChildStdError(br) => br.consume(amt),
            SteelPortRepr::DynReader(br) => br.consume(amt),
            SteelPortRepr::TcpStream(t) => t.consume(amt),
            _ => {}
        }
    }

    pub fn fill_more(&mut self) -> Result<MaybeBlocking<usize>> {
        match self {
            SteelPortRepr::FileInput(_, br) | SteelPortRepr::FileInputOutput(_, br) => {
                br.fill_chunk(usize::MAX)
            }
            SteelPortRepr::StringInput(s) => {
                let left = (s.inner.get_ref().len()).saturating_sub(s.inner.position() as usize);
                s.fill_chunk(left)
            }
            SteelPortRepr::StdInput(br) => br.fill_chunk(MAX_STREAM_CHUNK),
            SteelPortRepr::ChildStdOutput(br) => br.fill_chunk(MAX_STREAM_CHUNK),
            SteelPortRepr::ChildStdError(br) => br.fill_chunk(MAX_STREAM_CHUNK),
            SteelPortRepr::DynReader(br) => br.fill_chunk(MAX_STREAM_CHUNK),
            SteelPortRepr::TcpStream(t) => t.fill_chunk(MAX_STREAM_CHUNK),
            _ => stop!(ContractViolation => "expected input-port?, found {}", self),
        }
    }

    pub fn read_all_str(&mut self) -> Result<MaybeBlocking<(usize, String)>> {
        match self {
            SteelPortRepr::FileInput(_, br) | SteelPortRepr::FileInputOutput(_, br) => {
                reserve_file("read-port-to-string", br)?;
                port_read_str_fn!(br, read_to_string_pending)
            }
            SteelPortRepr::StdInput(br) => port_read_str_fn!(br, read_to_string_pending),
            SteelPortRepr::StringInput(s) => port_read_str_fn!(s, read_to_string_pending),
            SteelPortRepr::ChildStdOutput(br) => port_read_str_fn!(br, read_to_string_pending),
            SteelPortRepr::ChildStdError(br) => port_read_str_fn!(br, read_to_string_pending),
            SteelPortRepr::DynReader(br) => port_read_str_fn!(br, read_to_string_pending),
            SteelPortRepr::TcpStream(t) => port_read_str_fn!(t, read_to_string_pending),
            _ => stop!(ContractViolation => "expected input-port?, found {}", self),
        }
    }

    pub fn read_all_bytes(&mut self) -> Result<MaybeBlocking<(usize, Vec<u8>)>> {
        match self {
            SteelPortRepr::FileInput(_, br) | SteelPortRepr::FileInputOutput(_, br) => {
                reserve_file("read-port-to-bytes", br)?;
                port_read_vec_fn!(br, read_to_end_pending)
            }
            SteelPortRepr::StdInput(br) => port_read_vec_fn!(br, read_to_end_pending),
            SteelPortRepr::StringInput(s) => port_read_vec_fn!(s, read_to_end_pending),
            SteelPortRepr::ChildStdOutput(br) => port_read_vec_fn!(br, read_to_end_pending),
            SteelPortRepr::ChildStdError(br) => port_read_vec_fn!(br, read_to_end_pending),
            SteelPortRepr::DynReader(br) => port_read_vec_fn!(br, read_to_end_pending),
            SteelPortRepr::TcpStream(t) => port_read_vec_fn!(t, read_to_end_pending),
            _ => stop!(ContractViolation => "expected input-port?, found {}", self),
        }
    }

    pub fn read_char(&mut self) -> Result<MaybeBlocking<Option<char>>> {
        match self {
            SteelPortRepr::FileInput(_, reader) | SteelPortRepr::FileInputOutput(_, reader) => {
                reader.read_char()
            }
            SteelPortRepr::StdInput(stdin) => stdin.read_char(),
            SteelPortRepr::ChildStdOutput(output) => output.read_char(),
            SteelPortRepr::ChildStdError(output) => output.read_char(),
            SteelPortRepr::StringInput(reader) => reader.read_char(),
            SteelPortRepr::DynReader(reader) => reader.read_char(),
            SteelPortRepr::TcpStream(t) => t.read_char(),
            SteelPortRepr::FileOutput(_, _)
            | SteelPortRepr::StdOutput(_)
            | SteelPortRepr::StdError(_)
            | SteelPortRepr::ChildStdInput(_)
            | SteelPortRepr::StringOutput(_)
            | SteelPortRepr::DynWriter(_) => {
                stop!(ContractViolation => "expected input-port?, found {}", self)
            }
            SteelPortRepr::Closed => Ok(MaybeBlocking::Nonblocking(None)),
        }
    }

    pub fn peek_char(&mut self) -> Result<MaybeBlocking<Option<char>>> {
        match self {
            SteelPortRepr::FileInput(_, br) | SteelPortRepr::FileInputOutput(_, br) => {
                br.peek_char()
            }
            SteelPortRepr::StdInput(br) => br.peek_char(),
            SteelPortRepr::StringInput(s) => s.peek_char(),
            SteelPortRepr::ChildStdOutput(br) => br.peek_char(),
            SteelPortRepr::ChildStdError(br) => br.peek_char(),
            SteelPortRepr::DynReader(br) => br.peek_char(),
            SteelPortRepr::TcpStream(t) => t.peek_char(),
            SteelPortRepr::FileOutput(_, _)
            | SteelPortRepr::StdOutput(_)
            | SteelPortRepr::StdError(_)
            | SteelPortRepr::ChildStdInput(_)
            | SteelPortRepr::StringOutput(_)
            | SteelPortRepr::DynWriter(_) => {
                stop!(ContractViolation => "expected input-port?, found {}", self)
            }
            SteelPortRepr::Closed => Ok(MaybeBlocking::Nonblocking(None)),
        }
    }

    pub fn read_bytes_amt(&mut self, buf: &mut [u8]) -> Result<MaybeBlocking<usize>> {
        match self {
            SteelPortRepr::FileInput(_, reader) | SteelPortRepr::FileInputOutput(_, reader) => {
                reader.read_bytes_amt(buf)
            }
            SteelPortRepr::StdInput(stdin) => stdin.read_bytes_amt(buf),
            SteelPortRepr::ChildStdOutput(output) => output.read_bytes_amt(buf),
            SteelPortRepr::ChildStdError(output) => output.read_bytes_amt(buf),
            SteelPortRepr::StringInput(reader) => reader.read_bytes_amt(buf),
            SteelPortRepr::DynReader(reader) => reader.read_bytes_amt(buf),
            SteelPortRepr::TcpStream(t) => t.read_bytes_amt(buf),
            SteelPortRepr::FileOutput(_, _)
            | SteelPortRepr::StdOutput(_)
            | SteelPortRepr::StdError(_)
            | SteelPortRepr::ChildStdInput(_)
            | SteelPortRepr::StringOutput(_)
            | SteelPortRepr::DynWriter(_) => {
                stop!(ContractViolation => "expected input-port?, found {}", self)
            }
            SteelPortRepr::Closed => stop!(ContractViolation => "input port is closed"),
        }
    }

    pub fn read_byte(&mut self) -> Result<MaybeBlocking<Option<u8>>> {
        match self {
            SteelPortRepr::FileInput(_, reader) | SteelPortRepr::FileInputOutput(_, reader) => {
                reader.read_byte()
            }
            SteelPortRepr::StdInput(stdin) => stdin.read_byte(),
            SteelPortRepr::ChildStdOutput(output) => output.read_byte(),
            SteelPortRepr::ChildStdError(output) => output.read_byte(),
            SteelPortRepr::StringInput(reader) => reader.read_byte(),
            SteelPortRepr::DynReader(reader) => reader.read_byte(),
            SteelPortRepr::TcpStream(t) => t.read_byte(),
            SteelPortRepr::FileOutput(_, _)
            | SteelPortRepr::StdOutput(_)
            | SteelPortRepr::StdError(_)
            | SteelPortRepr::ChildStdInput(_)
            | SteelPortRepr::StringOutput(_)
            | SteelPortRepr::DynWriter(_) => {
                stop!(ContractViolation => "expected input-port?, found {}", self)
            }
            SteelPortRepr::Closed => Ok(MaybeBlocking::Nonblocking(None)),
        }
    }

    pub fn peek_byte(&mut self) -> Result<MaybeBlocking<Option<u8>>> {
        match self {
            SteelPortRepr::FileInput(_, reader) | SteelPortRepr::FileInputOutput(_, reader) => {
                reader.peek_byte()
            }
            SteelPortRepr::StdInput(stdin) => stdin.peek_byte(),
            SteelPortRepr::ChildStdOutput(output) => output.peek_byte(),
            SteelPortRepr::ChildStdError(output) => output.peek_byte(),
            SteelPortRepr::StringInput(reader) => reader.peek_byte(),
            SteelPortRepr::DynReader(reader) => reader.peek_byte(),
            SteelPortRepr::TcpStream(t) => t.peek_byte(),
            SteelPortRepr::FileOutput(_, _)
            | SteelPortRepr::StdOutput(_)
            | SteelPortRepr::StdError(_)
            | SteelPortRepr::ChildStdInput(_)
            | SteelPortRepr::StringOutput(_)
            | SteelPortRepr::DynWriter(_) => {
                stop!(ContractViolation => "expected input-port?, found {}", self)
            }
            SteelPortRepr::Closed => Ok(MaybeBlocking::Nonblocking(None)),
        }
    }

    pub fn write_char(&mut self, c: char) -> Result<()> {
        let mut buf = [0; 4];
        let s = c.encode_utf8(&mut buf);
        self.write(s.as_bytes())
    }

    pub fn write_string_line(&mut self, string: &str) -> Result<()> {
        self.write(string.as_bytes())?;
        self.write(b"\n")
    }

    pub fn is_input(&self) -> bool {
        matches!(
            self,
            SteelPortRepr::FileInput(_, _)
                | SteelPortRepr::FileInputOutput(_, _)
                | SteelPortRepr::StdInput(_)
                | SteelPortRepr::ChildStdOutput(_)
                | SteelPortRepr::ChildStdError(_)
                | SteelPortRepr::StringInput(_)
                | SteelPortRepr::DynReader(_)
                | SteelPortRepr::TcpStream(_)
        )
    }

    pub fn is_string_input(&self) -> bool {
        matches!(self, SteelPortRepr::StringInput(_))
    }

    pub fn is_file_input(&self) -> bool {
        matches!(
            self,
            SteelPortRepr::FileInput(_, _) | SteelPortRepr::FileInputOutput(_, _)
        )
    }

    pub fn is_output(&self) -> bool {
        matches!(
            self,
            SteelPortRepr::FileOutput(_, _)
                | SteelPortRepr::FileInputOutput(_, _)
                | SteelPortRepr::StdOutput(_)
                | SteelPortRepr::StdError(_)
                | SteelPortRepr::DynWriter(_)
                | SteelPortRepr::ChildStdInput(_)
                | SteelPortRepr::StringOutput(_)
                | SteelPortRepr::TcpStream(_)
        )
    }

    pub fn get_output(&self) -> Result<Option<Vec<u8>>> {
        let buf: &Vec<u8> = if let SteelPortRepr::StringOutput(s) = self {
            s
        } else {
            return Ok(None);
        };

        Ok(Some(buf.clone()))
    }

    pub fn close_port(&mut self) {
        *self = SteelPortRepr::Closed;
    }

    pub fn close_output_port(&mut self) -> Result<()> {
        if let SteelPortRepr::TcpStream(tcp) = self {
            match tcp.inner.shutdown(std::net::Shutdown::Write) {
                Err(err) if err.kind() != io::ErrorKind::NotConnected => return Err(err.into()),
                _ => {}
            }
        }

        self.abandon_output_port()
    }

    pub fn abandon_output_port(&mut self) -> Result<()> {
        if !self.is_output() {
            stop!(TypeMismatch => "expected output-port?, found {}", self)
        }

        *self = match core::mem::replace(self, SteelPortRepr::Closed) {
            SteelPortRepr::FileInputOutput(name, reader) => SteelPortRepr::FileInput(name, reader),
            SteelPortRepr::TcpStream(reader) => SteelPortRepr::DynReader(
                reader
                    .map_inner(|tcp| BufReader::new(Box::new(tcp) as Box<dyn Read + Send + Sync>)),
            ),
            _ => SteelPortRepr::Closed,
        };

        Ok(())
    }

    pub fn close_input_port(&mut self) -> Result<()> {
        if !self.is_input() {
            stop!(TypeMismatch => "expected input-port?, found {}", self)
        }

        if let SteelPortRepr::FileInputOutput(_, reader) = self {
            reader.rewind_read_ahead()?;
        }

        *self = match core::mem::replace(self, SteelPortRepr::Closed) {
            SteelPortRepr::FileInputOutput(name, reader) => {
                SteelPortRepr::FileOutput(name, BufWriter::new(reader.inner.into_inner()))
            }
            SteelPortRepr::TcpStream(reader) => {
                SteelPortRepr::DynWriter(Arc::new(Mutex::new(reader.inner)))
            }
            _ => SteelPortRepr::Closed,
        };

        Ok(())
    }

    pub fn write(&mut self, buf: &[u8]) -> Result<()> {
        match self {
            SteelPortRepr::FileOutput(_, writer) => writer.write_all(buf)?,
            SteelPortRepr::FileInputOutput(_, br) => {
                br.rewind_read_ahead()?;
                br.inner.get_mut().write_all(buf)?;
            }
            SteelPortRepr::StdOutput(writer) => writer.write_all(buf)?,
            SteelPortRepr::StdError(writer) => writer.write_all(buf)?,
            SteelPortRepr::ChildStdInput(writer) => writer.write_all(buf)?,
            SteelPortRepr::StringOutput(writer) => writer.write_all(buf)?,
            SteelPortRepr::DynWriter(writer) => writer.lock().unwrap().write_all(buf)?,
            SteelPortRepr::TcpStream(tcp) => tcp.inner.write_all(buf)?,
            SteelPortRepr::FileInput(_, _)
            | SteelPortRepr::StdInput(_)
            | SteelPortRepr::DynReader(_)
            | SteelPortRepr::ChildStdOutput(_)
            | SteelPortRepr::ChildStdError(_)
            | SteelPortRepr::StringInput(_) => {
                stop!(ContractViolation => "expected output-port?, found {}", self)
            }
            SteelPortRepr::Closed => stop!(Io => "port is closed"),
        }

        Ok(())
    }
}

#[derive(Debug, PartialEq, Eq)]
pub enum MaybeBlocking<T> {
    Nonblocking(T),
    WouldBlock,
}

impl<T> MaybeBlocking<T> {
    pub fn map<U>(self, op: impl FnOnce(T) -> U) -> MaybeBlocking<U> {
        match self {
            MaybeBlocking::Nonblocking(value) => MaybeBlocking::Nonblocking(op(value)),
            MaybeBlocking::WouldBlock => MaybeBlocking::WouldBlock,
        }
    }
}

impl SteelPort {
    pub fn new_textual_file_input(path: &str) -> Result<SteelPort> {
        let file = OpenOptions::new().read(true).open(path)?;

        Ok(SteelPort::new(SteelPortRepr::FileInput(
            path.to_string(),
            Peekable::new(BufReader::new(file)),
        )))
    }

    pub fn new_textual_file_output(path: &str) -> Result<SteelPort> {
        let file = OpenOptions::new()
            .truncate(true)
            .write(true)
            .create(true)
            .open(path)?;

        Ok(SteelPort::new(SteelPortRepr::FileOutput(
            path.to_string(),
            BufWriter::new(file),
        )))
    }

    pub fn new_textual_file_output_with_options(
        path: &str,
        open_options: OpenOptions,
    ) -> Result<SteelPort> {
        let file = open_options.open(path)?;

        Ok(SteelPort::new(SteelPortRepr::FileOutput(
            path.to_string(),
            BufWriter::new(file),
        )))
    }

    pub fn new_file_input_output_with_options(
        path: &str,
        open_options: OpenOptions,
    ) -> Result<SteelPort> {
        let file = open_options.open(path)?;

        Ok(SteelPort::new(SteelPortRepr::FileInputOutput(
            path.to_string(),
            Peekable::new(BufReader::new(file)),
        )))
    }

    pub fn new_input_port_string(string: String) -> SteelPort {
        SteelPort::new(SteelPortRepr::StringInput(Peekable::new(Cursor::new(
            string.into_bytes(),
        ))))
    }

    pub fn new_input_port_bytevector(vec: Vec<u8>) -> SteelPort {
        SteelPort::new(SteelPortRepr::StringInput(Peekable::new(Cursor::new(vec))))
    }

    pub fn new_output_port_string() -> SteelPort {
        SteelPort::new(SteelPortRepr::StringOutput(Vec::new()))
    }

    //
    // Read functions
    //
    pub fn read_line(&self) -> Result<MaybeBlocking<(usize, String)>> {
        self.port.write().read_line()
    }

    pub fn read_line_limited(&self, max: usize) -> Result<MaybeBlocking<Option<(usize, String)>>> {
        self.port.write().read_line_limited(max)
    }

    // TODO: Implement the rest of the flush methods
    pub fn flush(&self) -> Result<()> {
        self.port.write().flush()
    }

    pub fn position(&self) -> Result<u64> {
        self.port.write().position()
    }

    pub fn set_position(&self, from: io::SeekFrom) -> Result<u64> {
        self.port.write().set_position(from)
    }

    pub fn file_metadata(&self) -> Result<std::fs::Metadata> {
        self.port.write().file_metadata()
    }

    pub fn truncate(&self, length: u64) -> Result<()> {
        self.port.write().truncate(length)
    }

    pub fn has_position(&self) -> bool {
        self.port.write().has_position()
    }

    pub fn has_set_position(&self) -> bool {
        self.port.write().has_set_position()
    }

    pub fn sync(&self) -> Result<()> {
        self.port.write().sync()
    }

    pub fn read_all_str(&self) -> Result<MaybeBlocking<(usize, String)>> {
        self.port.write().read_all_str()
    }

    pub fn read_all_bytes(&self) -> Result<MaybeBlocking<(usize, Vec<u8>)>> {
        self.port.write().read_all_bytes()
    }

    pub fn read_char(&self) -> Result<MaybeBlocking<Option<char>>> {
        self.port.write().read_char()
    }

    pub fn peek_char(&self) -> Result<MaybeBlocking<Option<char>>> {
        self.port.write().peek_char()
    }

    pub fn read_byte(&self) -> Result<MaybeBlocking<Option<u8>>> {
        self.port.write().read_byte()
    }

    pub fn read_bytes(&self, amount: usize) -> Result<MaybeBlocking<Vec<u8>>> {
        crate::memory::reserve_memory("read-bytes", amount)?;
        // TODO: This is going to allocate unnecessarily
        let mut buf = vec![0; amount];
        match self.port.write().read_bytes_amt(&mut buf)? {
            MaybeBlocking::Nonblocking(amount_read) => {
                buf.truncate(amount_read);
                Ok(MaybeBlocking::Nonblocking(buf))
            }
            MaybeBlocking::WouldBlock => Ok(MaybeBlocking::WouldBlock),
        }
    }

    pub fn read_bytes_into_buf(&self, buf: &mut [u8]) -> Result<MaybeBlocking<usize>> {
        self.port.write().read_bytes_amt(buf)
    }

    pub fn peek_byte(&self) -> Result<MaybeBlocking<Option<u8>>> {
        self.port.write().peek_byte()
    }

    //
    // Write functions
    //
    pub fn write_char(&self, c: char) -> Result<()> {
        self.port.write().write_char(c)
    }

    pub fn write(&self, buf: &[u8]) -> Result<()> {
        self.port.write().write(buf)
    }

    pub fn write_string_line(&self, string: &str) -> Result<()> {
        self.port.write().write_string_line(string)
    }

    //
    // Checks
    //
    pub fn is_input(&self) -> bool {
        self.port.read().is_input()
    }

    pub fn is_string_input(&self) -> bool {
        self.port.read().is_string_input()
    }

    pub fn is_file_input(&self) -> bool {
        self.port.read().is_file_input()
    }

    pub fn is_output(&self) -> bool {
        self.port.read().is_output()
    }

    pub fn default_input_port() -> Self {
        SteelPort::new(SteelPortRepr::StdInput(Peekable::new(io::stdin())))
    }

    pub fn default_output_port() -> Self {
        if cfg!(test) {
            // Write out to thread safe port
            SteelPort::new(SteelPortRepr::DynWriter(Arc::new(Mutex::new(
                BufWriter::new(Vec::new()),
            ))))
        } else {
            SteelPort::new(SteelPortRepr::StdOutput(io::stdout()))
        }
    }

    pub fn default_error_port() -> Self {
        if cfg!(test) {
            // Write out to thread safe port
            SteelPort::new(SteelPortRepr::DynWriter(Arc::new(Mutex::new(
                BufWriter::new(Vec::new()),
            ))))
        } else {
            SteelPort::new(SteelPortRepr::StdError(io::stderr()))
        }
    }

    pub fn get_output(&self) -> Result<Option<Vec<u8>>> {
        self.port.write().get_output()
    }

    pub fn close_port(&self) {
        self.port.write().close_port()
    }

    pub fn close_output_port(&self) -> Result<()> {
        self.port.write().close_output_port()
    }

    pub fn close_input_port(&self) -> Result<()> {
        self.port.write().close_input_port()
    }

    pub fn is_tcp(&self) -> bool {
        matches!(&*self.port.read(), SteelPortRepr::TcpStream(_))
    }

    pub fn abandon_output_port(&self) -> Result<()> {
        self.port.write().abandon_output_port()
    }
}

steel_parser::process_state! {
    #[state(Constant)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static WOULD_BLOCK_OBJECT: once_cell::unsync::Lazy<(crate::SteelVal,
            super::structs::StructTypeDescriptor)>= once_cell::unsync::Lazy::new(|| {
            super::structs::make_struct_singleton("would-block")
        });
    }
}

steel_parser::process_state! {
    #[state(Constant)]
    #[cfg(feature = "sync")]
    pub static WOULD_BLOCK_OBJECT: once_cell::sync::Lazy<(
        crate::SteelVal,
        super::structs::StructTypeDescriptor,
    )> = once_cell::sync::Lazy::new(|| super::structs::make_struct_singleton("would-block"));
}

pub fn would_block() -> SteelVal {
    #[cfg(feature = "sync")]
    {
        WOULD_BLOCK_OBJECT.0.clone()
    }

    #[cfg(not(feature = "sync"))]
    {
        WOULD_BLOCK_OBJECT.with(|eof| eof.0.clone())
    }
}

#[cfg(test)]
mod port_tests {
    use super::*;
    use std::collections::VecDeque;
    use std::net::TcpListener;

    struct Chunks {
        chunks: VecDeque<Vec<u8>>,
    }

    impl Chunks {
        fn new(chunks: &[&[u8]]) -> Self {
            Chunks {
                chunks: chunks.iter().map(|chunk| chunk.to_vec()).collect(),
            }
        }
    }

    impl Read for Chunks {
        fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
            let Some(chunk) = self.chunks.pop_front() else {
                return Ok(0);
            };

            let amt = usize::min(chunk.len(), buf.len());
            buf[..amt].copy_from_slice(&chunk[..amt]);

            if amt < chunk.len() {
                self.chunks.push_front(chunk[amt..].to_vec());
            }

            Ok(amt)
        }
    }

    struct Stalls {
        reads: VecDeque<Option<&'static [u8]>>,
    }

    impl Stalls {
        fn new(reads: &[Option<&'static [u8]>]) -> Self {
            Stalls {
                reads: reads.iter().copied().collect(),
            }
        }
    }

    impl Read for Stalls {
        fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
            match self.reads.pop_front() {
                Some(Some(bytes)) => {
                    buf[..bytes.len()].copy_from_slice(bytes);
                    Ok(bytes.len())
                }
                Some(None) => Err(io::Error::new(io::ErrorKind::WouldBlock, "nothing ready")),
                None => Ok(0),
            }
        }
    }

    struct Breaks {
        before: Option<&'static [u8]>,
    }

    impl Read for Breaks {
        fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
            let Some(bytes) = self.before.take() else {
                return Err(io::Error::new(io::ErrorKind::ConnectionReset, "reset"));
            };

            let amt = usize::min(bytes.len(), buf.len());
            buf[..amt].copy_from_slice(&bytes[..amt]);

            Ok(amt)
        }
    }

    struct Timeouts {
        before: Option<&'static [u8]>,
    }

    impl Read for Timeouts {
        fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
            let Some(bytes) = self.before.take() else {
                return Err(io::Error::new(io::ErrorKind::TimedOut, "timed out"));
            };

            let amt = usize::min(bytes.len(), buf.len());
            buf[..amt].copy_from_slice(&bytes[..amt]);

            Ok(amt)
        }
    }

    struct Interrupts {
        interrupted: bool,
    }

    impl Read for Interrupts {
        fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
            if !self.interrupted {
                self.interrupted = true;
                return Err(io::Error::new(io::ErrorKind::Interrupted, "signal"));
            }

            buf[..2].copy_from_slice(b"ok");
            Ok(2)
        }
    }

    fn ready<T>(value: Result<MaybeBlocking<T>>) -> T {
        match value.unwrap() {
            MaybeBlocking::Nonblocking(value) => value,
            MaybeBlocking::WouldBlock => panic!("expected the read to go through"),
        }
    }

    fn is_blocked<T>(value: Result<MaybeBlocking<T>>) -> bool {
        matches!(value.unwrap(), MaybeBlocking::WouldBlock)
    }

    fn filled(bytes: &[u8]) -> Peekable<Cursor<Vec<u8>>> {
        let mut peekable = Peekable::new(Cursor::new(bytes.to_vec()));
        ready(peekable.fill_chunk(usize::MAX));
        peekable
    }

    #[test]
    fn consume_advances_through_the_buffer() {
        let mut peekable = filled(b"0123456789");
        assert_eq!(peekable.pending(), b"0123456789");

        peekable.consume(3);
        assert_eq!(peekable.pending(), b"3456789");
    }

    #[test]
    fn consume_past_the_end_clears() {
        let mut peekable = filled(b"abc");

        peekable.consume(99);

        assert!(peekable.pending_is_empty());
        assert_eq!(peekable.buf.len(), 0);
        assert_eq!(peekable.pos, 0);
    }

    #[test]
    fn consume_compacts_when_mostly_drained() {
        let mut peekable = filled(b"0123456789");

        peekable.consume(3);
        assert_eq!(peekable.pos, 3);

        peekable.consume(3);
        assert_eq!(peekable.pos, 0);
        assert_eq!(peekable.pending(), b"6789");
    }

    #[test]
    fn at_source_start_until_a_read() {
        let mut peekable = Peekable::new(Cursor::new(b"abc".to_vec()));
        assert!(peekable.at_source_start());

        ready(peekable.fill_chunk(usize::MAX));
        assert!(peekable.at_source_start());

        peekable.consume(0);
        assert!(peekable.at_source_start());

        peekable.consume(1);
        assert!(!peekable.at_source_start());
    }

    #[test]
    fn read_byte_past_the_buffer() {
        let mut peekable = Peekable::new(Cursor::new(b"abc".to_vec()));

        assert_eq!(ready(peekable.read_byte()), Some(b'a'));
        assert!(!peekable.at_source_start());
    }

    #[test]
    fn read_bytes_past_the_buffer() {
        let mut peekable = Peekable::new(Cursor::new(b"abc".to_vec()));
        let mut out = [0; 2];

        assert_eq!(ready(peekable.read_bytes_amt(&mut out)), 2);
        assert!(!peekable.at_source_start());
    }

    #[test]
    fn take_pending_drains_the_buffer() {
        let mut peekable = filled(b"abc");
        let mut out = Vec::new();

        peekable.take_pending(&mut out);

        assert_eq!(out, b"abc");
        assert!(peekable.pending_is_empty());
        assert!(!peekable.at_source_start());
    }

    #[test]
    fn chunk_grows_while_unfinished() {
        let mut peekable = Peekable::new(Chunks::new(&[b"ab", b"cd", b"ef"]));
        assert_eq!(peekable.chunk, MIN_CHUNK);

        ready(peekable.fill_chunk(usize::MAX));
        assert_eq!(peekable.chunk, MIN_CHUNK);

        ready(peekable.fill_chunk(usize::MAX));
        assert_eq!(peekable.chunk, MIN_CHUNK * 2);

        ready(peekable.fill_chunk(usize::MAX));
        assert_eq!(peekable.chunk, MIN_CHUNK * 4);
        assert_eq!(peekable.pending(), b"abcdef");
    }

    #[test]
    fn chunk_resets_on_consume() {
        let mut peekable = Peekable::new(Chunks::new(&[b"ab", b"cd"]));

        ready(peekable.fill_chunk(usize::MAX));
        ready(peekable.fill_chunk(usize::MAX));
        assert_eq!(peekable.chunk, MIN_CHUNK * 2);

        peekable.consume(1);
        assert_eq!(peekable.chunk, MIN_CHUNK);
    }

    #[test]
    fn chunk_is_capped() {
        let mut peekable = Peekable::new(Chunks::new(&[b"ab", b"cd", b"ef"]));

        ready(peekable.fill_chunk(4));
        ready(peekable.fill_chunk(4));

        assert_eq!(peekable.chunk, 4);
    }

    #[test]
    fn interrupted_read_is_retried() {
        let mut peekable = Peekable::new(Interrupts { interrupted: false });

        let amt = ready(peekable.fill_chunk(usize::MAX));

        assert_eq!(amt, 2);
        assert_eq!(peekable.pending(), b"ok");
    }

    #[test]
    fn blocked_source_leaves_the_buffer() {
        let mut peekable = Peekable::new(Stalls::new(&[Some(b"abc"), None]));

        ready(peekable.fill_chunk(usize::MAX));
        assert_eq!(peekable.pending(), b"abc");

        assert!(is_blocked(peekable.fill_chunk(usize::MAX)));
        assert_eq!(peekable.pending(), b"abc");
    }

    struct RanOutOfTime;

    impl Read for RanOutOfTime {
        fn read(&mut self, _: &mut [u8]) -> io::Result<usize> {
            Err(io::Error::new(io::ErrorKind::TimedOut, "timed out"))
        }
    }

    #[test]
    fn timeout_reads_as_would_block() {
        let mut peekable = Peekable::with_deadline(RanOutOfTime);

        assert!(is_blocked(peekable.fill_chunk(usize::MAX)));

        assert!(is_blocked(peekable.read_byte()));

        let mut line = String::new();
        assert!(is_blocked(peekable.read_line_pending_unbuffered(&mut line)));
        assert_eq!(line, "");
    }

    #[test]
    fn timeout_keeps_what_it_took() {
        let mut peekable = Peekable::with_deadline(Timeouts {
            before: Some(b"abc"),
        });

        let mut buf = [0; 8];
        assert_eq!(ready(peekable.read_bytes_amt(&mut buf)), 3);
        assert_eq!(&buf[..3], b"abc");
    }

    #[test]
    fn timeout_without_a_deadline_errors() {
        let mut peekable = Peekable::new(Timeouts {
            before: Some(b"abc"),
        });

        let mut buf = [0; 8];
        assert!(peekable.read_bytes_amt(&mut buf).is_err());
    }

    #[test]
    fn peek_char_does_not_consume() {
        let mut peekable = Peekable::new(Cursor::new("hé".as_bytes().to_vec()));

        assert_eq!(ready(peekable.peek_char()), Some('h'));
        assert_eq!(ready(peekable.peek_char()), Some('h'));

        assert_eq!(ready(peekable.read_byte()), Some(b'h'));
        assert_eq!(ready(peekable.peek_char()), Some('é'));
    }

    #[test]
    fn peek_char_joins_a_split_character() {
        let mut peekable = Peekable::new(Chunks::new(&[&[0xC3], &[0xA9]]));

        assert_eq!(ready(peekable.peek_char()), Some('é'));
    }

    #[test]
    fn peek_char_reports_bad_utf8() {
        let mut peekable = Peekable::new(Cursor::new(vec![0xFF, b'a']));

        assert_eq!(
            ready(peekable.peek_char()),
            Some(char::REPLACEMENT_CHARACTER)
        );
        assert_eq!(
            ready(peekable.peek_char()),
            Some(char::REPLACEMENT_CHARACTER)
        );
        assert_eq!(ready(peekable.read_byte()), Some(0xFF));
    }

    #[test]
    fn peek_char_reports_a_cut_character() {
        let mut peekable = Peekable::new(Cursor::new(vec![0xC3]));

        assert_eq!(
            ready(peekable.peek_char()),
            Some(char::REPLACEMENT_CHARACTER)
        );
        assert_eq!(
            ready(peekable.peek_char()),
            Some(char::REPLACEMENT_CHARACTER)
        );
        assert_eq!(
            ready(peekable.read_char()),
            Some(char::REPLACEMENT_CHARACTER)
        );
        assert_eq!(ready(peekable.read_char()), None);
    }

    #[test]
    fn peek_char_at_eof() {
        let mut peekable = Peekable::new(Cursor::new(Vec::new()));

        assert_eq!(ready(peekable.peek_char()), None);
    }

    #[test]
    fn peek_char_leaves_bad_utf8_unread() {
        let mut peekable = Peekable::new(Cursor::new(vec![0xFF, b'a']));

        assert_eq!(
            ready(peekable.peek_char()),
            Some(char::REPLACEMENT_CHARACTER)
        );
        assert_eq!(
            ready(peekable.read_char()),
            Some(char::REPLACEMENT_CHARACTER)
        );
        assert_eq!(ready(peekable.read_char()), Some('a'));
    }

    #[test]
    fn read_char_keeps_bytes_when_stalled() {
        let mut peekable = Peekable::new(Stalls::new(&[Some(&[0xCE]), None, Some(&[0xBB])]));

        assert!(is_blocked(peekable.read_char()));
        assert_eq!(peekable.pending(), &[0xCE]);
        assert_eq!(ready(peekable.read_char()), Some('\u{3bb}'));
    }

    #[test]
    fn read_char_takes_one_character() {
        let mut peekable = Peekable::new(Chunks::new(&[b"a", b"bc"]));

        assert_eq!(ready(peekable.read_char()), Some('a'));
        assert_eq!(peekable.pending(), b"");
    }

    #[test]
    fn read_char_joins_a_split_character() {
        let mut peekable = Peekable::new(Chunks::new(&[&[0xC3], &[0xA9], b"!"]));

        assert_eq!(ready(peekable.read_char()), Some('\u{e9}'));
        assert_eq!(ready(peekable.read_char()), Some('!'));
    }

    #[test]
    fn read_char_moves_past_bad_utf8() {
        let mut peekable = Peekable::new(Cursor::new(vec![0xFF, b'a']));

        assert_eq!(
            ready(peekable.read_char()),
            Some(char::REPLACEMENT_CHARACTER)
        );
        assert_eq!(ready(peekable.read_char()), Some('a'));
    }

    #[test]
    fn read_char_reports_a_cut_character() {
        let mut peekable = Peekable::new(Cursor::new(vec![0xC3]));

        assert_eq!(
            ready(peekable.read_char()),
            Some(char::REPLACEMENT_CHARACTER)
        );
        assert_eq!(ready(peekable.read_char()), None);
    }

    #[test]
    fn read_char_at_eof() {
        let mut peekable = Peekable::new(Cursor::new(Vec::new()));

        assert_eq!(ready(peekable.read_char()), None);
    }

    #[test]
    fn read_char_on_a_closed_port() {
        let mut port = SteelPortRepr::StringInput(Peekable::new(Cursor::new(b"abc".to_vec())));
        port.close_port();

        assert_eq!(ready(port.read_char()), None);
    }

    #[test]
    fn peek_char_on_a_closed_port() {
        let mut port = SteelPortRepr::StringInput(Peekable::new(Cursor::new(b"abc".to_vec())));
        port.close_port();

        assert_eq!(ready(port.peek_char()), None);
    }

    #[test]
    fn peek_char_on_an_output_port() {
        let mut port = SteelPortRepr::StringOutput(Vec::new());

        assert!(port.peek_char().is_err());
    }

    #[test]
    fn read_byte_drains_the_buffer_first() {
        let mut peekable = Peekable::new(Chunks::new(&[b"ab", b"cd"]));
        ready(peekable.fill_chunk(usize::MAX));

        assert_eq!(ready(peekable.read_byte()), Some(b'a'));
        assert_eq!(ready(peekable.read_byte()), Some(b'b'));
        assert_eq!(ready(peekable.read_byte()), Some(b'c'));
    }

    #[test]
    fn read_bytes_spans_buffer_and_source() {
        let mut peekable = Peekable::new(Chunks::new(&[b"abc", b"def"]));
        ready(peekable.fill_chunk(usize::MAX));
        assert_eq!(peekable.pending(), b"abc");

        let mut buf = [0; 5];
        let amt = ready(peekable.read_bytes_amt(&mut buf));

        assert_eq!(amt, 5);
        assert_eq!(&buf, b"abcde");
    }

    #[test]
    fn read_to_end_includes_the_buffer() {
        let mut peekable = Peekable::new(Chunks::new(&[b"abc", b"def"]));
        ready(peekable.fill_chunk(usize::MAX));

        let mut out = Vec::new();
        let amt = ready(peekable.read_to_end_pending(&mut out));

        assert_eq!(amt, 6);
        assert_eq!(out, b"abcdef");
    }

    #[test]
    fn broken_read_keeps_its_bytes() {
        let mut reader = Breaks {
            before: Some(b"abc"),
        };

        let mut buf = [0; 8];
        let mut amt = 0;
        assert!(read_full(&mut reader, &mut buf, &mut amt, false).is_err());
        assert_eq!(amt, 3);
        assert_eq!(&buf[..amt], b"abc");
    }

    #[test]
    fn filling_keeps_bytes_before_a_break() {
        let mut peekable = Peekable::new(Breaks {
            before: Some(b"abc"),
        });

        assert!(peekable.fill(8).is_err());
        assert_eq!(peekable.pending(), b"abc");
        assert!(peekable.at_source_start());
    }

    #[test]
    fn read_bytes_keeps_bytes_on_a_break() {
        let mut peekable = Peekable::new(Breaks {
            before: Some(b"abc"),
        });

        let mut buf = [0; 8];
        assert!(peekable.read_bytes_amt(&mut buf).is_err());
        assert_eq!(peekable.pending(), b"abc");
        assert!(peekable.at_source_start());
    }

    #[test]
    fn read_bytes_keeps_the_pending_prefix() {
        let mut peekable = Peekable::new(Breaks {
            before: Some(b"abc"),
        });

        ready(peekable.fill_chunk(usize::MAX));
        assert_eq!(peekable.pending(), b"abc");

        let mut buf = [0; 8];
        assert!(peekable.read_bytes_amt(&mut buf).is_err());
        assert_eq!(peekable.pending(), b"abc");
        assert!(peekable.at_source_start());

        assert_eq!(ready(peekable.read_bytes_amt(&mut buf[..3])), 3);
        assert_eq!(&buf[..3], b"abc");
    }

    #[test]
    fn read_to_end_keeps_bytes_when_stalled() {
        let mut peekable = Peekable::new(Stalls::new(&[Some(b"abc"), None, Some(b"def")]));

        let mut bytes = Vec::new();
        assert!(is_blocked(peekable.read_to_end_pending(&mut bytes)));
        assert_eq!(peekable.pending(), b"abc");
        assert!(peekable.at_source_start());

        bytes.clear();
        assert_eq!(ready(peekable.read_to_end_pending(&mut bytes)), 6);
        assert_eq!(bytes, b"abcdef");
    }

    #[test]
    fn read_to_end_keeps_the_buffer() {
        let mut peekable = Peekable::new(Stalls::new(&[Some(b"abc"), None]));

        ready(peekable.fill_chunk(usize::MAX));
        assert_eq!(peekable.pending(), b"abc");

        let mut bytes = Vec::new();
        assert!(is_blocked(peekable.read_to_end_pending(&mut bytes)));
        assert_eq!(peekable.pending(), b"abc");
    }

    #[test]
    fn read_to_string_keeps_bytes_when_stalled() {
        let mut peekable = Peekable::new(Stalls::new(&[Some(b"abc"), None, Some(b"def")]));

        let mut str = String::new();
        assert!(is_blocked(peekable.read_to_string_pending(&mut str)));
        assert_eq!(str, "");
        assert_eq!(peekable.pending(), b"abc");

        assert_eq!(ready(peekable.read_to_string_pending(&mut str)), 6);
        assert_eq!(str, "abcdef");
    }

    #[test]
    fn read_to_string_substitutes_bad_utf8() {
        let mut peekable = Peekable::new(Cursor::new(vec![b'a', 0xFF]));

        let mut str = String::new();
        assert_eq!(ready(peekable.read_to_string_pending(&mut str)), 2);
        assert_eq!(str, "a\u{fffd}");
    }

    #[test]
    fn read_to_string_joins_a_split_character() {
        let mut peekable = Peekable::new(Cursor::new("é".as_bytes().to_vec()));
        ready(peekable.fill(1));
        assert_eq!(peekable.pending(), &[0xC3]);

        let mut out = String::new();
        let amt = ready(peekable.read_to_string_pending(&mut out));

        assert_eq!(amt, 2);
        assert_eq!(out, "é");
    }

    #[test]
    fn read_line_takes_a_buffered_line() {
        let mut peekable = filled(b"ab\ncd");

        let mut out = String::new();
        let amt = ready(peekable.read_line_pending(&mut out));

        assert_eq!(amt, 3);
        assert_eq!(out, "ab\n");
        assert_eq!(peekable.pending(), b"cd");
    }

    #[test]
    fn read_line_spans_buffer_and_source() {
        let mut peekable = Peekable::new(Cursor::new(b"ab\ncd".to_vec()));
        ready(peekable.fill(1));
        assert_eq!(peekable.pending(), b"a");

        let mut out = String::new();
        let amt = ready(peekable.read_line_pending(&mut out));

        assert_eq!(amt, 3);
        assert_eq!(out, "ab\n");
    }

    #[test]
    fn read_line_takes_a_last_line() {
        let mut peekable = filled(b"cd");

        let mut out = String::new();
        let amt = ready(peekable.read_line_pending(&mut out));

        assert_eq!(amt, 2);
        assert_eq!(out, "cd");
    }

    #[test]
    fn read_line_keeps_the_prefix_when_stalled() {
        let mut peekable = Peekable::new(BufReader::new(Stalls::new(&[
            Some(b"half "),
            None,
            Some(b"a line\n"),
        ])));

        assert_eq!(ready(peekable.peek_char()), Some('h'));

        let mut line = String::new();
        assert!(is_blocked(peekable.read_line_pending(&mut line)));
        assert_eq!(line, "");

        assert_eq!(
            ready(peekable.read_line_pending(&mut line)),
            "half a line\n".len()
        );
        assert_eq!(line, "half a line\n");
    }

    #[test]
    fn read_line_keeps_a_partial_line() {
        let mut peekable = Peekable::new(BufReader::new(Stalls::new(&[
            Some(b"half "),
            None,
            Some(b"a line\n"),
        ])));

        let mut line = String::new();
        assert!(is_blocked(peekable.read_line_pending(&mut line)));
        assert_eq!(line, "");

        assert_eq!(
            ready(peekable.read_line_pending(&mut line)),
            "half a line\n".len()
        );
        assert_eq!(line, "half a line\n");
    }

    #[test]
    fn read_line_leaves_the_source_start() {
        let mut peekable = Peekable::new(BufReader::new(Cursor::new(b"one\ntwo\n".to_vec())));

        let mut line = String::new();
        assert_eq!(ready(peekable.read_line_pending(&mut line)), 4);
        assert!(!peekable.at_source_start());
    }

    #[test]
    fn read_line_limited_takes_a_line_up_to_the_limit() {
        let mut peekable = Peekable::new(Cursor::new(b"abc\nabcd\nrest".to_vec()));

        let mut out = String::new();
        assert_eq!(ready(peekable.read_line_limited_pending(3, &mut out)), Some(4));
        assert_eq!(out, "abc\n");

        // One byte over, left where it was
        let mut out = String::new();
        assert_eq!(ready(peekable.read_line_limited_pending(3, &mut out)), None);
        assert_eq!(out, "");
        assert_eq!(peekable.pending(), b"abcd");

        assert_eq!(ready(peekable.read_line_limited_pending(4, &mut out)), Some(5));
        assert_eq!(out, "abcd\n");
    }

    #[test]
    fn read_line_limited_reads_no_further_than_it_needs() {
        let mut peekable = Peekable::new(BufReader::new(Cursor::new(vec![b'x'; 100_000])));

        let mut out = String::new();
        assert_eq!(ready(peekable.read_line_limited_pending(10, &mut out)), None);
        assert_eq!(peekable.pending().len(), 11);
    }

    #[test]
    fn read_line_limited_takes_a_last_line() {
        let mut peekable = Peekable::new(Cursor::new(b"cd".to_vec()));

        let mut out = String::new();
        assert_eq!(ready(peekable.read_line_limited_pending(2, &mut out)), Some(2));
        assert_eq!(out, "cd");
        assert_eq!(ready(peekable.read_line_limited_pending(2, &mut out)), Some(0));
    }

    #[test]
    fn read_line_limited_keeps_a_partial_line() {
        let mut peekable = Peekable::new(BufReader::new(Stalls::new(&[
            Some(b"half "),
            None,
            Some(b"a line\n"),
        ])));

        let mut line = String::new();
        assert!(is_blocked(peekable.read_line_limited_pending(20, &mut line)));
        assert_eq!(line, "");
        assert_eq!(
            ready(peekable.read_line_limited_pending(20, &mut line)),
            Some("half a line\n".len())
        );
        assert_eq!(line, "half a line\n");
    }

    #[test]
    fn read_line_limited_notices_a_long_line_across_stalls() {
        let mut peekable = Peekable::new(BufReader::new(Stalls::new(&[
            Some(b"0123"),
            None,
            Some(b"456789"),
        ])));

        let mut line = String::new();
        assert!(is_blocked(peekable.read_line_limited_pending(6, &mut line)));
        assert_eq!(ready(peekable.read_line_limited_pending(6, &mut line)), None);
        assert_eq!(line, "");
    }

    #[test]
    fn read_line_limited_unbuffered_matches() {
        let mut peekable = Peekable::new(Stalls::new(&[Some(b"ab"), None, Some(b"c\nlong line\n")]));

        let mut line = String::new();
        assert!(is_blocked(peekable.read_line_limited_pending_unbuffered(4, &mut line)));
        assert_eq!(
            ready(peekable.read_line_limited_pending_unbuffered(4, &mut line)),
            Some(4)
        );
        assert_eq!(line, "abc\n");

        let mut line = String::new();
        assert_eq!(ready(peekable.read_line_limited_pending_unbuffered(4, &mut line)), None);
        assert_eq!(peekable.pending(), b"long line\n");
    }

    #[test]
    fn read_line_at_eof_is_zero() {
        let mut peekable = Peekable::new(Cursor::new(Vec::new()));

        let mut out = String::new();

        assert_eq!(ready(peekable.read_line_pending(&mut out)), 0);
        assert_eq!(out, "");
    }

    #[test]
    fn string_port_never_overreads() {
        let mut port = SteelPortRepr::StringInput(Peekable::new(Cursor::new(b"abc".to_vec())));

        assert!(port.at_source_start());
        assert_eq!(ready(port.fill_more()), 3);
        assert_eq!(port.pending(), b"abc");

        port.consume_pending(1);
        assert_eq!(port.pending(), b"bc");
        assert!(!port.at_source_start());

        assert_eq!(ready(port.fill_more()), 0);
    }

    struct TempFile {
        path: std::path::PathBuf,
    }

    impl TempFile {
        fn new(name: &str, bytes: &[u8]) -> Self {
            let path =
                std::env::temp_dir().join(format!("steel-{}-{}.txt", name, std::process::id()));
            std::fs::write(&path, bytes).unwrap();

            TempFile { path }
        }

        fn open(&self) -> (File, File) {
            let file = File::open(&self.path).unwrap();
            let observer = file.try_clone().unwrap();

            (file, observer)
        }

        fn name(&self) -> String {
            self.path.display().to_string()
        }
    }

    impl Drop for TempFile {
        fn drop(&mut self) {
            let _ = std::fs::remove_file(&self.path);
        }
    }

    #[test]
    fn as_stdio_rewinds_the_buffer() {
        let temp = TempFile::new("as-stdio", b"(a) remainder");
        let (file, mut observer) = temp.open();
        let mut peekable = Peekable::new(BufReader::new(file));

        ready(peekable.fill_chunk(usize::MAX));
        assert_eq!(peekable.buffered(), 13);

        peekable.consume(3);
        assert_eq!(peekable.buffered(), 10);

        let port = SteelPortRepr::FileInput(temp.name(), peekable);
        assert!(port.as_stdio().is_ok());

        let mut rest = String::new();
        observer.read_to_string(&mut rest).unwrap();
        assert_eq!(rest, " remainder");
    }

    #[test]
    fn as_stdio_rewinds_the_bufreader() {
        let temp = TempFile::new("as-stdio-buf", b"(a) remainder");
        let (file, mut observer) = temp.open();
        let mut peekable = Peekable::new(BufReader::new(file));

        ready(peekable.fill_chunk(4));
        assert_eq!(peekable.pending(), b"(a) ");
        assert!(!peekable.inner.buffer().is_empty());
        assert_eq!(peekable.buffered(), 13);

        peekable.consume(4);
        assert_eq!(peekable.buffered(), 9);

        let port = SteelPortRepr::FileInput(temp.name(), peekable);
        assert!(port.as_stdio().is_ok());

        let mut rest = String::new();
        observer.read_to_string(&mut rest).unwrap();
        assert_eq!(rest, "remainder");
    }

    #[test]
    fn as_stdio_hands_over_a_file_port() {
        let temp = TempFile::new("as-stdio-cold", b"whole file");
        let (file, mut observer) = temp.open();
        let port = SteelPortRepr::FileInput(temp.name(), Peekable::new(BufReader::new(file)));

        assert!(port.as_stdio().is_ok());

        let mut rest = String::new();
        observer.read_to_string(&mut rest).unwrap();
        assert_eq!(rest, "whole file");
    }

    #[cfg(unix)]
    #[test]
    fn as_stdio_errors_on_an_unseekable_port() {
        use std::os::unix::io::{FromRawFd, IntoRawFd};

        let (mut writer, reader) = std::os::unix::net::UnixStream::pair().unwrap();
        writer.write_all(b"(a) remainder").unwrap();
        drop(writer);

        let file = unsafe { File::from_raw_fd(reader.into_raw_fd()) };
        let mut peekable = Peekable::new(BufReader::new(file));

        ready(peekable.fill_chunk(usize::MAX));
        assert!(peekable.buffered() > 0);
        peekable.consume(4);

        let port = SteelPortRepr::FileInput("socket".to_string(), peekable);
        let Err(err) = port.as_stdio() else {
            panic!("a port that cannot seek must not hand over buffered bytes");
        };

        assert!(err.is_buffered());
    }

    #[test]
    fn as_stdio_errors_on_a_plain_port() {
        let port = SteelPortRepr::StringInput(Peekable::new(Cursor::new(b"abc".to_vec())));

        let Err(err) = port.as_stdio() else {
            panic!("a string port has no handle to give a child");
        };

        assert!(!err.is_buffered());
        assert!(matches!(err.into_port(), SteelPortRepr::StringInput(_)));
    }

    #[test]
    fn as_stdio_errors_on_a_closed_port() {
        let Err(err) = SteelPortRepr::Closed.as_stdio() else {
            panic!("a closed port has no handle to give a child");
        };

        assert!(!err.is_buffered());
        assert!(matches!(err.into_port(), SteelPortRepr::Closed));
    }

    #[test]
    fn unbuffered_read_line_spans_reads() {
        let mut peekable = Peekable::new(Chunks::new(&[b"abc", b"def\nrest"]));

        let mut line = String::new();
        assert_eq!(
            ready(peekable.read_line_pending_unbuffered(&mut line)),
            "abcdef\n".len()
        );
        assert_eq!(line, "abcdef\n");

        let mut rest = String::new();
        ready(peekable.read_line_pending_unbuffered(&mut rest));
        assert_eq!(rest, "rest");
    }

    #[test]
    fn unbuffered_read_line_ends_at_eof() {
        let mut peekable = Peekable::new(Chunks::new(&[b"no newline here"]));

        let mut line = String::new();
        ready(peekable.read_line_pending_unbuffered(&mut line));
        assert_eq!(line, "no newline here");

        let mut nothing = String::new();
        assert_eq!(
            ready(peekable.read_line_pending_unbuffered(&mut nothing)),
            0
        );
        assert_eq!(nothing, "");
    }

    #[test]
    fn unbuffered_read_line_reports_a_block() {
        let mut peekable = Peekable::new(Stalls::new(&[Some(b"half a line"), None]));

        let mut line = String::new();
        assert!(is_blocked(peekable.read_line_pending_unbuffered(&mut line)));
        assert_eq!(line, "");
        assert_eq!(peekable.pending(), b"half a line");
    }

    #[test]
    fn unbuffered_read_line_substitutes_bad_utf8() {
        let mut peekable = Peekable::new(Chunks::new(&[b"bad \xff\n", b"good\n"]));

        let mut line = String::new();
        assert_eq!(ready(peekable.read_line_pending_unbuffered(&mut line)), 6);
        assert_eq!(line, "bad \u{fffd}\n");

        line.clear();
        assert_eq!(ready(peekable.read_line_pending_unbuffered(&mut line)), 5);
        assert_eq!(line, "good\n");
    }

    #[test]
    fn unbuffered_read_line_after_a_stall() {
        let mut peekable = Peekable::new(Stalls::new(&[Some(b"half "), None, Some(b"a line\n")]));

        let mut line = String::new();
        assert!(is_blocked(peekable.read_line_pending_unbuffered(&mut line)));
        assert_eq!(line, "");

        assert_eq!(
            ready(peekable.read_line_pending_unbuffered(&mut line)),
            "half a line\n".len()
        );
        assert_eq!(line, "half a line\n");
    }

    #[test]
    fn unbuffered_read_line_spans_chunks() {
        let long = vec![b'x'; MAX_STREAM_CHUNK * 3];
        let mut source = long.clone();
        source.extend_from_slice(b"\nnext\n");

        let mut peekable = Peekable::new(Cursor::new(source));

        let mut line = String::new();
        assert_eq!(
            ready(peekable.read_line_pending_unbuffered(&mut line)),
            long.len() + 1
        );
        assert_eq!(line.len(), long.len() + 1);
        assert!(line.ends_with("x\n"));

        line.clear();
        assert_eq!(ready(peekable.read_line_pending_unbuffered(&mut line)), 5);
        assert_eq!(line, "next\n");
    }

    fn tcp_pair() -> (TcpStream, TcpStream) {
        let listener = TcpListener::bind("127.0.0.1:0").unwrap();
        let client = TcpStream::connect(listener.local_addr().unwrap()).unwrap();
        let (server, _) = listener.accept().unwrap();

        (client, server)
    }

    fn tcp_port(bytes: &[u8]) -> SteelPortRepr {
        let (client, mut server) = tcp_pair();
        server.write_all(bytes).unwrap();
        drop(server);

        SteelPortRepr::TcpStream(Peekable::new(client))
    }

    #[test]
    fn tcp_port_reads_lines() {
        let mut port = tcp_port(b"first\nsecond\n");

        assert_eq!(ready(port.read_line()), (6, "first\n".to_string()));
        assert_eq!(ready(port.read_line()), (7, "second\n".to_string()));
        assert_eq!(ready(port.read_line()), (0, String::new()));
    }

    #[test]
    fn tcp_port_peeks_then_reads() {
        let mut port = tcp_port("λ rest".as_bytes());

        assert_eq!(ready(port.peek_char()), Some('λ'));
        assert_eq!(ready(port.peek_char()), Some('λ'));
        assert_eq!(ready(port.read_char()), Some('λ'));
        assert_eq!(ready(port.read_all_str()).1, " rest");
    }

    #[test]
    fn tcp_port_reads_after_a_peek() {
        let mut port = tcp_port(b"abc");

        assert_eq!(ready(port.peek_byte()), Some(b'a'));
        assert_eq!(ready(port.read_all_bytes()), (3, b"abc".to_vec()));
    }

    #[test]
    fn tcp_port_writes() {
        let (client, server) = tcp_pair();
        let mut port = SteelPortRepr::TcpStream(Peekable::new(client));

        port.write(b"to the peer\n").unwrap();
        port.flush().unwrap();

        let mut line = String::new();
        BufReader::new(server).read_line(&mut line).unwrap();
        assert_eq!(line, "to the peer\n");
    }

    #[test]
    fn dyn_port_reads_lines() {
        let reader: Box<dyn Read + Send + Sync> = Box::new(Cursor::new(b"first\nsecond".to_vec()));
        let mut port = SteelPortRepr::DynReader(Peekable::new(BufReader::new(reader)));

        assert_eq!(ready(port.read_line()), (6, "first\n".to_string()));
    }

    #[test]
    fn standard_error_port_flushes() {
        let mut port = SteelPortRepr::StdError(io::stderr());

        assert!(port.flush().is_ok());
    }

    fn writable(temp: &TempFile) -> SteelPortRepr {
        let file = OpenOptions::new().write(true).open(&temp.path).unwrap();

        SteelPortRepr::FileOutput(temp.name(), BufWriter::new(file))
    }

    #[test]
    fn position_counts_what_was_read() {
        let temp = TempFile::new("position-read", b"0123456789");
        let (file, _) = temp.open();
        let mut port = SteelPortRepr::FileInput(temp.name(), Peekable::new(BufReader::new(file)));

        assert_eq!(port.position().unwrap(), 0);

        let mut buf = [0; 4];
        assert_eq!(ready(port.read_bytes_amt(&mut buf)), 4);

        assert_eq!(port.position().unwrap(), 4);
    }

    #[test]
    fn seek_drops_the_read_ahead() {
        let temp = TempFile::new("position-seek", b"0123456789");
        let (file, _) = temp.open();
        let mut port = SteelPortRepr::FileInput(temp.name(), Peekable::new(BufReader::new(file)));

        assert_eq!(ready(port.fill_more()), 10);
        port.consume_pending(4);
        assert_eq!(port.pending(), b"456789");

        assert_eq!(port.set_position(io::SeekFrom::Start(8)).unwrap(), 8);
        assert!(port.pending().is_empty());
        assert_eq!(port.position().unwrap(), 8);

        let mut buf = [0; 4];
        assert_eq!(ready(port.read_bytes_amt(&mut buf)), 2);
        assert_eq!(&buf[..2], b"89");
    }

    #[test]
    fn seek_to_the_end_is_the_length() {
        let temp = TempFile::new("position-end", b"0123456789");
        let (file, _) = temp.open();
        let mut port = SteelPortRepr::FileInput(temp.name(), Peekable::new(BufReader::new(file)));

        assert_eq!(port.set_position(io::SeekFrom::End(0)).unwrap(), 10);
        assert_eq!(ready(port.read_byte()), None);
    }

    #[test]
    fn position_counts_buffered_writes() {
        let temp = TempFile::new("position-write", b"0123456789");
        let mut port = writable(&temp);

        port.write(b"ab").unwrap();

        assert_eq!(port.position().unwrap(), 2);
    }

    #[test]
    fn write_lands_at_the_position() {
        let temp = TempFile::new("seek-write", b"0123456789");
        let mut port = writable(&temp);

        port.set_position(io::SeekFrom::Start(4)).unwrap();
        port.write(b"ab").unwrap();
        port.flush().unwrap();

        assert_eq!(std::fs::read(&temp.path).unwrap(), b"0123ab6789");
    }

    #[test]
    fn seek_keeps_what_was_written() {
        let temp = TempFile::new("seek-flush", b"0123456789");
        let mut port = writable(&temp);

        port.write(b"ab").unwrap();
        port.set_position(io::SeekFrom::Start(8)).unwrap();
        port.write(b"cd").unwrap();
        port.flush().unwrap();

        assert_eq!(std::fs::read(&temp.path).unwrap(), b"ab234567cd");
    }

    #[test]
    fn truncate_shortens_the_file() {
        let temp = TempFile::new("truncate", b"0123456789");
        let mut port = writable(&temp);

        port.write(b"ab").unwrap();
        port.truncate(4).unwrap();

        assert_eq!(std::fs::read(&temp.path).unwrap(), b"ab23");
    }

    #[test]
    fn sync_puts_the_writes_on_the_disk() {
        let temp = TempFile::new("sync", b"0123456789");
        let mut port = writable(&temp);

        port.write(b"ab").unwrap();
        port.sync().unwrap();

        assert_eq!(std::fs::read(&temp.path).unwrap(), b"ab23456789");
    }

    #[test]
    fn truncating_an_input_port_errors() {
        let temp = TempFile::new("truncate-input", b"0123456789");
        let (file, _) = temp.open();
        let mut port = SteelPortRepr::FileInput(temp.name(), Peekable::new(BufReader::new(file)));

        assert!(port.truncate(0).is_err());
    }

    #[test]
    fn string_port_has_a_position() {
        let mut port = SteelPortRepr::StringInput(Peekable::new(Cursor::new(b"abcdef".to_vec())));

        let mut buf = [0; 2];
        ready(port.read_bytes_amt(&mut buf));
        assert_eq!(port.position().unwrap(), 2);

        port.set_position(io::SeekFrom::Start(5)).unwrap();
        assert_eq!(ready(port.read_byte()), Some(b'f'));
    }

    #[test]
    fn output_string_port_only_reports_a_position() {
        let mut port = SteelPortRepr::StringOutput(Vec::new());
        port.write(b"abc").unwrap();

        assert_eq!(port.position().unwrap(), 3);
        assert!(port.set_position(io::SeekFrom::Start(0)).is_err());
    }

    #[test]
    fn closed_port_has_no_position() {
        let mut port = SteelPortRepr::Closed;

        assert!(port.position().is_err());
        assert!(port.set_position(io::SeekFrom::Start(0)).is_err());
        assert!(port.truncate(0).is_err());
    }

    #[cfg(unix)]
    #[test]
    fn unseekable_port_has_no_position() {
        use std::os::unix::io::{FromRawFd, IntoRawFd};

        let (mut writer, reader) = std::os::unix::net::UnixStream::pair().unwrap();
        writer.write_all(b"abc").unwrap();
        drop(writer);

        let file = unsafe { File::from_raw_fd(reader.into_raw_fd()) };
        let mut port =
            SteelPortRepr::FileInput("socket".to_string(), Peekable::new(BufReader::new(file)));

        assert_eq!(ready(port.fill_more()), 3);
        assert!(port.position().is_err());
        assert!(port.set_position(io::SeekFrom::Start(0)).is_err());
        assert_eq!(port.pending(), b"abc");
    }

    #[test]
    fn seek_that_fails_keeps_the_read_ahead() {
        let mut port = SteelPortRepr::StringInput(Peekable::new(Cursor::new(b"abcdef".to_vec())));

        assert_eq!(ready(port.fill_more()), 6);
        assert!(port.set_position(io::SeekFrom::End(-10)).is_err());
        assert_eq!(port.pending(), b"abcdef");
    }

    fn read_write(temp: &TempFile) -> SteelPortRepr {
        let file = OpenOptions::new()
            .read(true)
            .write(true)
            .open(&temp.path)
            .unwrap();

        SteelPortRepr::FileInputOutput(temp.name(), Peekable::new(BufReader::new(file)))
    }

    #[test]
    fn read_write_port_is_both() {
        let temp = TempFile::new("read-write-both", b"0123456789");
        let port = read_write(&temp);

        assert!(port.is_input());
        assert!(port.is_output());
        assert!(port.is_file_input());
    }

    #[test]
    fn closing_the_input_side_leaves_the_output_side() {
        let temp = TempFile::new("read-write-close-input", b"0123456789");
        let mut port = read_write(&temp);

        let mut buf = [0; 4];
        ready(port.read_bytes_amt(&mut buf));

        port.close_input_port().unwrap();
        assert!(!port.is_input());
        assert!(port.is_output());
        assert!(port.close_input_port().is_err());

        port.write(b"ab").unwrap();
        port.flush().unwrap();
        assert_eq!(std::fs::read(&temp.path).unwrap(), b"0123ab6789");

        port.close_output_port().unwrap();
        assert!(matches!(port, SteelPortRepr::Closed));
    }

    #[test]
    fn closing_the_output_side_leaves_the_input_side() {
        let temp = TempFile::new("read-write-close-output", b"0123456789");
        let mut port = read_write(&temp);

        let mut buf = [0; 4];
        ready(port.read_bytes_amt(&mut buf));

        port.close_output_port().unwrap();
        assert!(port.is_input());
        assert!(!port.is_output());
        assert!(port.write(b"ab").is_err());

        assert_eq!(ready(port.read_bytes_amt(&mut buf)), 4);
        assert_eq!(&buf, b"4567");

        port.close_input_port().unwrap();
        assert!(matches!(port, SteelPortRepr::Closed));
    }

    #[test]
    fn tcp_port_closes_one_side_at_a_time() {
        let (client, mut server) = tcp_pair();
        server.write_all(b"first\nsecond\n").unwrap();

        let mut port = SteelPortRepr::TcpStream(Peekable::new(client));
        assert_eq!(ready(port.read_line()), (6, "first\n".to_string()));

        port.close_output_port().unwrap();
        assert!(port.write(b"x").is_err());
        assert_eq!(ready(port.read_line()), (7, "second\n".to_string()));

        let (client, mut server) = tcp_pair();
        let mut port = SteelPortRepr::TcpStream(Peekable::new(client));
        port.close_input_port().unwrap();
        assert!(!port.is_input());

        port.write(b"reply\n").unwrap();
        port.flush().unwrap();

        let mut reply = [0; 6];
        server.read_exact(&mut reply).unwrap();
        assert_eq!(&reply, b"reply\n");
    }

    #[test]
    fn closing_the_output_of_a_tcp_port_ends_the_input_of_the_other_end() {
        let (client, mut server) = tcp_pair();
        let mut port = SteelPortRepr::TcpStream(Peekable::new(client));

        port.write(b"hello").unwrap();
        port.close_output_port().unwrap();

        let mut sent = Vec::new();
        server.read_to_end(&mut sent).unwrap();
        assert_eq!(sent, b"hello");

        server.write_all(b"reply\n").unwrap();
        assert_eq!(ready(port.read_line()), (6, "reply\n".to_string()));
    }

    #[test]
    fn abandoning_the_output_of_a_tcp_port_does_not_tell_the_other_end() {
        let (client, mut server) = tcp_pair();
        let writer = client.try_clone().unwrap();
        let mut port = SteelPortRepr::TcpStream(Peekable::new(client));

        port.abandon_output_port().unwrap();
        assert!(port.write(b"x").is_err());

        server
            .set_read_timeout(Some(std::time::Duration::from_millis(100)))
            .unwrap();
        let err = server.read(&mut [0; 1]).unwrap_err();
        assert!(blocked(&err, true));

        (&writer).write_all(b"more\n").unwrap();
        let mut line = [0; 5];
        server.read_exact(&mut line).unwrap();
        assert_eq!(&line, b"more\n");
    }

    #[test]
    fn write_lands_where_the_reads_left_off() {
        let temp = TempFile::new("read-write-after-read", b"0123456789");
        let mut port = read_write(&temp);

        let mut buf = [0; 4];
        ready(port.read_bytes_amt(&mut buf));
        assert_eq!(&buf, b"0123");

        port.write(b"ab").unwrap();

        assert_eq!(port.position().unwrap(), 6);
        assert_eq!(std::fs::read(&temp.path).unwrap(), b"0123ab6789");
    }

    #[test]
    fn read_picks_up_after_a_write() {
        let temp = TempFile::new("read-write-after-write", b"0123456789");
        let mut port = read_write(&temp);

        port.write(b"ab").unwrap();

        let mut buf = [0; 4];
        assert_eq!(ready(port.read_bytes_amt(&mut buf)), 4);
        assert_eq!(&buf, b"2345");
    }

    #[test]
    fn read_write_port_seeks() {
        let temp = TempFile::new("read-write-seek", b"0123456789");
        let mut port = read_write(&temp);

        port.set_position(io::SeekFrom::Start(8)).unwrap();
        port.write(b"ab").unwrap();
        port.set_position(io::SeekFrom::End(-4)).unwrap();

        let mut buf = [0; 4];
        ready(port.read_bytes_amt(&mut buf));
        assert_eq!(&buf, b"67ab");
    }

    #[test]
    fn relative_seek_counts_from_the_program() {
        let temp = TempFile::new("read-write-relative", b"0123456789");
        let mut port = read_write(&temp);

        assert_eq!(ready(port.fill_more()), 10);
        port.consume_pending(4);

        assert_eq!(port.set_position(io::SeekFrom::Current(2)).unwrap(), 6);
        assert_eq!(ready(port.read_byte()), Some(b'6'));
    }

    #[test]
    fn seek_before_the_start_errors() {
        let temp = TempFile::new("read-write-under", b"0123456789");
        let mut port = read_write(&temp);

        assert!(port.set_position(io::SeekFrom::Current(-1)).is_err());
    }

    #[test]
    fn truncating_drops_the_read_ahead() {
        let temp = TempFile::new("read-write-truncate", b"0123456789");
        let mut port = read_write(&temp);

        assert_eq!(ready(port.fill_more()), 10);
        port.truncate(4).unwrap();

        assert_eq!(std::fs::read(&temp.path).unwrap(), b"0123");
        assert_eq!(port.position().unwrap(), 0);
        assert_eq!(ready(port.read_all_bytes()), (4, b"0123".to_vec()));
    }

    #[test]
    fn read_write_port_syncs() {
        let temp = TempFile::new("read-write-sync", b"0123456789");
        let mut port = read_write(&temp);

        port.write(b"ab").unwrap();

        assert!(port.sync().is_ok());
        assert_eq!(std::fs::read(&temp.path).unwrap(), b"ab23456789");
    }

    #[test]
    fn which_ports_can_be_positioned() {
        let temp = TempFile::new("has-position", b"0123456789");
        let (file, _) = temp.open();

        let mut file_input =
            SteelPortRepr::FileInput(temp.name(), Peekable::new(BufReader::new(file)));
        assert!(file_input.has_position());
        assert!(file_input.has_set_position());

        let mut both = read_write(&temp);
        assert!(both.has_position());
        assert!(both.has_set_position());

        let mut string_output = SteelPortRepr::StringOutput(Vec::new());
        assert!(string_output.has_position());
        assert!(!string_output.has_set_position());

        let mut standard_input = SteelPortRepr::StdInput(Peekable::new(io::stdin()));
        assert!(!standard_input.has_position());
        assert!(!standard_input.has_set_position());
    }

    #[test]
    fn line_with_malformed_bytes_substitutes() {
        let temp = TempFile::new("line-not-utf8", b"a\xffb\nsecond\n");
        let (file, _) = temp.open();
        let mut port = SteelPortRepr::FileInput(temp.name(), Peekable::new(BufReader::new(file)));

        assert_eq!(ready(port.read_line()), (4, "a\u{fffd}b\n".to_string()));
        assert_eq!(ready(port.read_line()), (7, "second\n".to_string()));
    }

    #[test]
    fn whole_source_with_malformed_bytes_substitutes() {
        let temp = TempFile::new("all-not-utf8", b"a\xffb\nsecond\n");
        let (file, _) = temp.open();
        let mut port = SteelPortRepr::FileInput(temp.name(), Peekable::new(BufReader::new(file)));

        assert_eq!(
            ready(port.read_all_str()),
            (11, "a\u{fffd}b\nsecond\n".to_string())
        );
    }

    #[test]
    fn sequence_cut_short_at_the_end_substitutes() {
        let temp = TempFile::new("cut-short", b"ab\xe5\x8d");
        let (file, _) = temp.open();
        let mut port = SteelPortRepr::FileInput(temp.name(), Peekable::new(BufReader::new(file)));

        assert_eq!(ready(port.read_all_str()), (4, "ab\u{fffd}".to_string()));
    }
}
