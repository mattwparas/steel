use steel_derive::function;

mod arrays;

use crate::{
    gc::shared::ShareableMut,
    gc::Gc,
    rerrs::ErrorKind,
    rvals::{FromSteelVal, IntoSteelVal, RestArgsIter, Result, SteelByteVector},
    steel_vm::builtin::BuiltInModule,
    stop, throw, SteelErr, SteelVal,
};

#[steel_derive::define_module(name = "steel/bytevectors")]
pub fn bytevector_module() -> BuiltInModule {
    let mut module = BuiltInModule::new("steel/bytevectors");

    module
        .register_native_fn_definition(BYTEVECTOR_DEFINITION)
        .register_native_fn_definition(BYTES_DEFINITION)
        .register_native_fn_definition(IS_BYTES_DEFINITION)
        .register_native_fn_definition(BYTEVECTOR_COPY_NEW_DEFINITION)
        .register_native_fn_definition(BYTEVECTOR_COPY_INTO_DEFINITION)
        .register_native_fn_definition(MAKE_BYTES_DEFINITION)
        .register_native_fn_definition(IS_BYTE_DEFINITION)
        .register_native_fn_definition(BYTES_LENGTH_DEFINITION)
        .register_native_fn_definition(BYTES_REF_DEFINITION)
        .register_native_fn_definition(BYTES_SET_DEFINITION)
        .register_native_fn_definition(BYTES_TO_LIST_DEFINITION)
        .register_native_fn_definition(LIST_TO_BYTES_DEFINITION)
        .register_native_fn_definition(BYTES_APPEND_DEFINITION)
        .register_native_fn_definition(BYTES_TO_STRING_DEFINITION)
        .register_native_fn_definition(BYTES_PUSH_DEFINITION)
        .register_native_fn_definition(BYTES_CLEAR_DEFINITION)
        .register_native_fn_definition(BYTES_RESIZE_DEFINITION)
        .register_native_fn_definition(BYTES_SEARCH_DEFINITION);

    module
        .register_native_fn_definition(SYSTEM_BIG_ENDIAN_DEFINITION)
        .register_native_fn_definition(INTEGER_BYTES_TO_INTEGER_DEFINITION)
        .register_native_fn_definition(INTEGER_TO_INTEGER_BYTES_DEFINITION)
        .register_native_fn_definition(FLOATING_POINT_BYTES_TO_REAL_DEFINITION)
        .register_native_fn_definition(REAL_TO_FLOATING_POINT_BYTES_DEFINITION);

    module
        .register_native_fn_definition(arrays::BYTEVECTOR_FILL_DEFINITION)
        .register_native_fn_definition(arrays::BYTEVECTOR_BINOP_DEFINITION)
        .register_native_fn_definition(arrays::BYTEVECTOR_SCALE_ADD_DEFINITION)
        .register_native_fn_definition(arrays::BYTEVECTOR_REDUCE_DEFINITION)
        .register_native_fn_definition(arrays::BYTEVECTOR_DOT_DEFINITION)
        .register_native_fn_definition(arrays::BYTEVECTOR_CONVERT_DEFINITION)
        .register_native_fn_definition(arrays::BYTEVECTOR_MAP_DEFINITION)
        .register_native_fn_definition(arrays::BYTEVECTOR_CLAMP_DEFINITION)
        .register_native_fn_definition(arrays::BYTEVECTOR_COUNT_DEFINITION)
        .register_native_fn_definition(arrays::BYTEVECTOR_TAKE_DEFINITION);

    module
}

/// Returns a new mutable vector with each byte as the given arguments.
/// Each argument must satisfy the `byte?` predicate, meaning it is an exact
/// integer range from 0 - 255 (inclusive)
///
/// (bytevector b ...)
///
/// * b : byte?
///
///
/// # Examples
/// ```scheme
/// (bytevector 65 112 112 108 101)
/// ```
#[steel_derive::native(
    name = "bytevector",
    arity = AtLeast(0),
    returns = ByteVector,
    args(rest = Int)
)]
pub fn bytevector(args: &[SteelVal]) -> Result<SteelVal> {
    args.iter()
        .map(|x| u8::from_steelval(x))
        .collect::<Result<Vec<_>>>()
        .map(SteelByteVector::new)
        .map(SteelVal::ByteVector)
}

/// Returns a new mutable vector with each byte as the given arguments.
/// Each argument must satisfy the `byte?` predicate, meaning it is an exact
/// integer range from 0 - 255 (inclusive)
///
/// (bytes b ...)
///
/// * b : byte?
///
///
/// # Examples
/// ```scheme
/// (bytes 65 112 112 108 101)
/// ```
#[steel_derive::native(
    name = "bytes",
    alias = "bytevector",
    arity = AtLeast(0),
    returns = ByteVector,
    args(rest = Int)
)]
pub fn bytes(args: &[SteelVal]) -> Result<SteelVal> {
    args.iter()
        .map(|x| u8::from_steelval(x))
        .collect::<Result<Vec<_>>>()
        .map(SteelByteVector::new)
        .map(SteelVal::ByteVector)
}

/// Returns `#t` if this value is a bytevector
///
/// # Examples
/// ```scheme
/// (bytes? (bytes 0 1 2)) ;; => #t
/// (bytes? (list 10 20 30)) ;; => #f
/// ```
#[steel_derive::function(
    name = "bytes?",
    alias = "bytevector?",
    constant = true,
    args(Any),
    raises = Never
)]
pub fn is_bytes(arg: &SteelVal) -> bool {
    matches!(arg, SteelVal::ByteVector(_))
}

/// Creates a copy of a bytevector.
///
/// (bytevector-copy vector [start end]) -> bytes?
///
/// * vector : bytes?
/// * start: int? = 0
/// * end: int? = (bytes-length vector)
///
/// # Examples
///
/// ```scheme
/// (define vec (bytes 1 2 3 4 5))
///
/// (bytes-copy vec) ;; => (bytes 1 2 3 4 5)
/// (bytes-copy vec 1 3) ;; => (bytes 2 3)
/// ```
#[steel_derive::function(
    name = "bytes-copy",
    alias = "bytevector-copy",
    returns = ByteVector,
    args(ByteVector, rest = Any)
)]
pub fn bytevector_copy_new(
    bytevector: &SteelByteVector,
    mut rest: RestArgsIter<'_, isize>,
) -> Result<SteelVal> {
    let guard = bytevector.vec.read();

    let start = if let Some(start) = rest.next() {
        let start = start?;

        start.try_into().map_err(|_err| {
            SteelErr::new(
                ErrorKind::ConversionError,
                format!("Unable to convert isize to usize for indexing: {}", start),
            )
        })?
    } else {
        0
    };

    let end = if let Some(end) = rest.next() {
        let end = end?;

        end.try_into().map_err(|_err| {
            SteelErr::new(
                ErrorKind::ConversionError,
                format!("Unable to convert isize to usize for indexing: {}", start),
            )
        })?
    } else {
        guard.len()
    };

    let copy = guard
        .get(start..end)
        .ok_or_else(throw!(Generic => "index out of bounds: attempted to slice range: {:?} of a bytevector of {} bytes", start..end, guard.len()))?
        .to_vec();

    Ok(SteelVal::ByteVector(SteelByteVector::new(copy)))
}

fn copy_range(
    rest: &mut RestArgsIter<'_, isize>,
    length: usize,
) -> Result<core::ops::Range<usize>> {
    let mut index = |fallback: usize| -> Result<usize> {
        let Some(value) = rest.next() else {
            return Ok(fallback);
        };

        let value = value?;

        value.try_into().map_err(|_err| {
            SteelErr::new(
                ErrorKind::ConversionError,
                format!("Unable to convert isize to usize for indexing: {}", value),
            )
        })
    };

    let start = index(0)?;
    let end = index(length)?;

    if let Some(extra) = rest.next() {
        stop!(ArityMismatch => format!("bytevector-copy! expected 3 to 5 arguments, got an additional argument {}", extra?))
    }

    if start > end || end > length {
        stop!(Generic => "index out of bounds: attempted to slice range: {:?} of a bytevector of {} bytes", start..end, length);
    }

    Ok(start..end)
}

/// Copies the bytes of `from` into `to`, starting at index `at`. The two can be the same
/// bytevector, and the ranges are allowed to overlap.
///
/// (bytevector-copy! to at from [start end])
///
/// * to : bytes?
/// * at : int?
/// * from : bytes?
/// * start : int? = 0
/// * end : int? = (bytes-length from)
///
/// # Examples
///
/// ```scheme
/// (define vec (bytes 0 1 2 3 4))
///
/// (bytevector-copy! vec 1 (bytes 10 20)) ;; vec => (bytes 0 10 20 3 4)
/// (bytevector-copy! vec 0 vec 3 5) ;; vec => (bytes 3 4 20 3 4)
/// ```
#[function(name = "bytes-copy!", alias = "bytevector-copy!")]
pub fn bytevector_copy_into(
    to: &SteelByteVector,
    at: usize,
    from: &SteelByteVector,
    mut rest: RestArgsIter<'_, isize>,
) -> Result<SteelVal> {
    // Reading and writing the same bytevector would take the same lock twice
    if Gc::ptr_eq(&to.vec, &from.vec) {
        let mut guard = to.vec.write();
        let range = copy_range(&mut rest, guard.len())?;
        fits(at, range.len(), guard.len())?;
        guard.copy_within(range, at);

        return Ok(SteelVal::Void);
    }

    let source = from.vec.read();
    let range = copy_range(&mut rest, source.len())?;
    let mut guard = to.vec.write();
    fits(at, range.len(), guard.len())?;
    guard[at..at + range.len()].copy_from_slice(&source[range]);

    Ok(SteelVal::Void)
}

fn fits(at: usize, amount: usize, length: usize) -> Result<()> {
    match at.checked_add(amount) {
        Some(end) if end <= length => Ok(()),
        _ => {
            stop!(Generic => "index out of bounds: {} bytes do not fit at index {} of a bytevector of {} bytes", amount, at, length)
        }
    }
}

/// Creates a bytevector given a length and a default value.
///
/// (make-bytes len default) -> bytes?
///
/// * len : int?
/// * default : byte?
///
/// # Examples
/// ```scheme
/// (make-bytes 6 42) ;; => (bytes 42 42 42 42 42)
/// ```
#[function(
    name = "make-bytes",
    alias = "make-bytevector",
    returns = ByteVector,
    args(Number, rest = Int)
)]
pub fn make_bytes(k: usize, mut c: RestArgsIter<'_, isize>) -> Result<SteelVal> {
    let default = c.next();

    // We want the iterator to be exhaused
    if let Some(next) = c.next() {
        stop!(ArityMismatch => format!("make-bytes expected 1 or 2 arguments, got an additional argument {}", next?))
    }

    let unwrapped = default.unwrap_or(Ok(0))?;

    let default: u8 = unwrapped.try_into().map_err(|_err| {
        SteelErr::new(
            ErrorKind::ConversionError,
            format!(
                "Unable to convert isize to u8 for default value: {}",
                unwrapped
            ),
        )
    })?;

    crate::limits::reserve_memory("make-bytes", k)?;
    Ok(SteelVal::ByteVector(SteelByteVector::new(vec![default; k])))
}

/// Returns `#t` if the given value is a byte, meaning an exact
/// integer between 0 and 255 inclusive, `#f` otherwise.
///
/// # Examples
/// ```scheme
/// (byte? 65) ;; => #t
/// (byte? 0) ;; => #t
/// (byte? 256) ;; => #f
/// (byte? 100000) ;; => #f
/// (byte? -1) ;; => #f
/// ```
#[function(name = "byte?", args(Any), raises = Never)]
pub fn is_byte(value: &SteelVal) -> bool {
    if let SteelVal::IntV(i) = value {
        u8::try_from(*i).is_ok()
    } else {
        false
    }
}

/// Returns the length of the given byte vector
///
/// # Examples
/// ```scheme
/// (bytes-length (bytes 1 2 3 4 5)) ;; => 5
/// ```
#[function(
    name = "bytes-length",
    alias = "bytevector-length",
    args(ByteVector),
    raises = BadArgs
)]
pub fn bytes_length(value: &SteelByteVector) -> usize {
    value.vec.read().len()
}

/// Fetches the byte at the given index within the bytevector.
/// If the index is out of bounds, this will error.
///
/// (bytes-ref vector index)
///
/// * vector : bytes?
/// * index: (and exact? int?)
///
/// # Examples
/// ```scheme
/// (bytes-ref (bytes 0 1 2 3 4 5) 3) ;; => 4
/// (bytes-ref (bytes) 10) ;; error
/// ```
#[function(
    name = "bytes-ref",
    alias = "bytevector-u8-ref",
    returns = Int,
    args(ByteVector, Number)
)]
pub fn bytes_ref(value: &SteelByteVector, index: usize) -> Result<SteelVal> {
    let guard = value.vec.read();
    guard
        .get(index)
        .ok_or_else(
            || out_of_bounds(index, guard.len()),
        )
        .map(|x| SteelVal::IntV(*x as isize))
}

/// Sets the byte at the given index to the given byte. Will error
/// if the index is out of bounds.
///
/// (bytes-set! vector index byte)
///
/// * vector : bytes?
/// * index: (and exact? int?)
/// * byte: byte?
///
/// # Examples
/// ```scheme
/// (define my-bytes (bytes 0 1 2 3 4 5))
/// (bytes-set! my-bytes 0 100)
/// (bytes-ref my-bytes 0) ;; => 100
/// ```
// Takes `&SteelByteVector` since the bytes live behind a `SpinLock` and the
// mutation is interior. This keeps it a `FuncV`, so the jit can recognise it
// by function pointer in the same arm as `vector-set!`.
#[function(
    name = "bytes-set!",
    alias = "bytevector-u8-set!",
    returns = Void,
    args(ByteVector, Number, Int)
)]
pub fn bytes_set(value: &SteelByteVector, index: usize, byte: &SteelVal) -> Result<SteelVal> {
    let byte = byte_from_value(byte)?;
    let mut guard = value.vec.write();

    if index >= guard.len() {
        return Err(out_of_bounds(index, guard.len()));
    }

    guard[index] = byte;

    Ok(SteelVal::Void)
}

/// Appends a byte to the end of the given bytevector, growing it in place.
///
/// (bytes-push! vector byte)
///
/// * vector : bytes?
/// * byte : byte?
///
/// # Examples
/// ```scheme
/// (define my-bytes (bytes 0 1 2))
/// (bytes-push! my-bytes 3)
/// my-bytes ;; => #u8(#x00 #x01 #x02 #x03)
/// ```
#[function(name = "bytes-push!", returns = Void, args(ByteVector, Int))]
pub fn bytes_push(value: &mut SteelByteVector, byte: u8) -> Result<SteelVal> {
    let mut guard = value.vec.write();
    guard.push(byte);
    Ok(SteelVal::Void)
}

/// Removes all bytes from the given bytevector, leaving it empty.
///
/// (bytes-clear! vector)
///
/// * vector : bytes?
///
/// # Examples
/// ```scheme
/// (define my-bytes (bytes 0 1 2 3))
/// (bytes-clear! my-bytes)
/// my-bytes ;; => #u8()
/// ```
#[function(
    name = "bytes-clear!",
    returns = Void,
    args(ByteVector),
    raises = BadArgs
)]
pub fn bytes_clear(value: &mut SteelByteVector) -> Result<SteelVal> {
    let mut guard = value.vec.write();
    guard.clear();
    Ok(SteelVal::Void)
}

/// Makes a bytevector longer or shorter in place. The bytes kept are
/// unchanged, and new bytes are `fill`.
///
/// (bytes-resize! vector length [fill]) -> void?
///
/// * vector : bytes?
/// * length : int?
/// * fill : byte? = 0
///
/// # Examples
/// ```scheme
/// (define buffer (bytes 1 2 3))
/// (bytes-resize! buffer 5 9) ;; buffer => #u8(#x01 #x02 #x03 #x09 #x09)
/// (bytes-resize! buffer 2) ;; buffer => #u8(#x01 #x02)
/// ```
#[function(name = "bytes-resize!", returns = Void, args(ByteVector, Int, rest = Int))]
pub fn bytes_resize(
    value: &SteelByteVector,
    length: usize,
    mut rest: RestArgsIter<'_, &SteelVal>,
) -> Result<SteelVal> {
    let fill = match rest.next().transpose()? {
        Some(fill) => byte_from_value(fill)?,
        None => 0,
    };
    if rest.next().is_some() {
        stop!(ArityMismatch => "bytes-resize!: expected 2 or 3 arguments");
    }

    let mut guard = value.vec.write();
    if length > guard.len() {
        crate::limits::reserve_memory("bytes-resize!", length - guard.len())?;
        guard.resize(length, fill);
    } else {
        guard.truncate(length);
        // Give back the space of a buffer that shrank a lot
        if guard.capacity() / 4 > length {
            guard.shrink_to_fit();
        }
    }
    Ok(SteelVal::Void)
}

/// Where `pattern` is first found among bytes `start` to `end`, or `#f`.
/// The pattern is a byte, or a bytevector whose bytes are found in a row.
///
/// (bytes-search vector pattern [start end]) -> (or/c int? #f)
/// (bytes-index vector byte [start end]) -> (or/c int? #f)
///
/// * vector : bytes?
/// * pattern : (or/c byte? bytes?)
/// * start : int? = 0
/// * end : int? = (bytes-length vector)
///
/// # Examples
/// ```scheme
/// (bytes-index (bytes 1 2 3 2) 2) ;; => 1
/// (bytes-index (bytes 1 2 3 2) 2 2) ;; => 3
/// (bytes-search (string->bytes "a: b\r\n\r\nbody") (string->bytes "\r\n\r\n")) ;; => 4
/// (bytes-search (bytes 1 2 3) (bytes 3 4)) ;; => #f
/// ```
#[function(
    name = "bytes-search",
    alias = "bytes-index",
    args(ByteVector, Any, rest = Int)
)]
pub fn bytes_search(
    value: &SteelByteVector,
    pattern: &SteelVal,
    mut rest: RestArgsIter<'_, &SteelVal>,
) -> Result<SteelVal> {
    let mut index = |fallback: usize| -> Result<usize> {
        match rest.next().transpose()? {
            None => Ok(fallback),
            Some(SteelVal::IntV(n)) if *n >= 0 => Ok(*n as usize),
            Some(other) => {
                stop!(TypeMismatch => "bytes-search: expected an exact non-negative integer index, found: {}", other)
            }
        }
    };

    let guard = value.vec.read();
    let start = index(0)?;
    let end = index(guard.len())?;
    if rest.next().is_some() {
        stop!(ArityMismatch => "bytes-search: expected 2 to 4 arguments");
    }
    if start > end || end > guard.len() {
        stop!(Generic => "bytes-search: index out of bounds: bytes {}..{} of a bytevector of {} bytes", start, end, guard.len());
    }
    let haystack = &guard[start..end];

    let found = match pattern {
        SteelVal::ByteVector(pattern) if Gc::ptr_eq(&pattern.vec, &value.vec) => {
            // Locked already, and the lock isn't reentrant
            memchr::memmem::find(haystack, &guard)
        }
        SteelVal::ByteVector(pattern) => memchr::memmem::find(haystack, &pattern.vec.read()),
        _ => memchr::memchr(byte_from_value(pattern)?, haystack),
    };

    Ok(match found {
        Some(at) => SteelVal::IntV((start + at) as isize),
        None => SteelVal::BoolV(false),
    })
}

/// Converts the bytevector to the equivalent list representation.
///
/// # Examples
/// ```scheme
/// (bytes->list (bytes 0 1 2 3 4 5)) ;; => '(0 1 2 3 4 5)
/// ```
#[function(
    name = "bytes->list",
    returns = ListOf(Int),
    args(ByteVector),
    raises = BadArgs
)]
pub fn bytes_to_list(value: &SteelByteVector) -> Result<SteelVal> {
    let bytes = value.vec.read();
    let items = bytes.iter().map(|x| SteelVal::IntV(*x as isize));
    Ok(SteelVal::ListV(crate::limits::collect_checking_memory("bytes->list", items)?))
}

/// Converts the list of bytes to the equivalent bytevector representation.
/// The list must contain _only_ values which satisfy the `byte?` predicate,
/// otherwise this function will error.
///
/// # Examples
/// ```scheme
/// (list->bytes (list 0 1 2 3 4 5)) ;; => (bytes 0 1 2 3 4 5)
/// ```
#[function(name = "list->bytes", returns = ByteVector, args(List | Vector))]
pub fn list_to_bytes(value: Vec<u8>) -> Result<SteelVal> {
    Ok(SteelVal::ByteVector(SteelByteVector::new(value)))
}

/// Append multiple byte vectors into a new bytevector.
///
/// # Examples
/// ```scheme
/// (bytes-append #u8(0 1 2) #u8(3 4 5)) ;; => #u8(#x00 #x01 #x02 #x03 #x04 #x05)
///
/// (bytes-append #u8(0) #u8(1) #u8() #u8(2)) ;; => #u8(#x00 #x01 #x02)
/// ```
#[function(
    name = "bytes-append",
    alias = "bytevector-append",
    returns = ByteVector,
    args(rest = ByteVector),
    raises = BadArgs
)]
pub fn bytes_append(mut rest: RestArgsIter<'_, &SteelByteVector>) -> Result<SteelVal> {
    let mut vector = vec![];

    while let Some(bytes) = rest.next().transpose()? {
        let borrow = bytes.vec.read();
        // Checked as it goes: the same bytes can be passed many times
        crate::limits::reserve_memory("bytes-append", borrow.len())?;
        vector.extend(&*borrow);
    }

    Ok(SteelVal::ByteVector(SteelByteVector::new(vector)))
}

fn decode_with(bytes: &[u8], on_error: char) -> String {
    let mut decoded = String::with_capacity(bytes.len());
    let mut rest = bytes;

    loop {
        let err = match core::str::from_utf8(rest) {
            Ok(str) => {
                decoded.push_str(str);

                return decoded;
            }
            Err(err) => err,
        };

        let valid = err.valid_up_to();
        decoded.push_str(core::str::from_utf8(&rest[..valid]).unwrap());
        decoded.push(on_error);

        rest = &rest[valid + err.error_len().unwrap_or(rest.len() - valid)..];
    }
}

/// Decodes a string from a bytevector containing valid UTF-8. It is an error if
/// the bytes are not valid UTF-8, unless `err-char` is given as a replacement.
/// Reading the same bytes from a port uses the replacement character instead.
///
/// (bytes->string/utf8 buf [err-char] [start] [end]) -> string?
///
/// * buf : bytes?
/// * err-char : (or/c char? #f) = #f
/// * start: int? = 0
/// * end: int? = (bytes-length buf)
///
/// # Examples
/// ```scheme
/// (bytes->string/utf8 (bytes #xe5 #x8d #x83 #xe8 #x91 #x89)) ;; => "千葉"
/// ```
#[function(
    name = "bytes->string/utf8",
    alias = "utf8->string,bytes->string/utf-8",
    returns = String,
    args(ByteVector, rest = Any)
)]
pub fn bytes_to_string(
    value: &SteelByteVector,
    rest: RestArgsIter<'_, &SteelVal>,
) -> Result<SteelVal> {
    let args = rest.collect::<Result<Vec<_>>>()?;

    let given = match args.first().copied() {
        Some(SteelVal::CharV(c)) => Some(Some(*c)),
        Some(SteelVal::BoolV(false)) => Some(None),
        _ => None,
    };

    let (on_error, args) = match given {
        Some(on_error) => (on_error, &args[1..]),
        None => (None, &args[..]),
    };

    if args.len() > 2 {
        stop!(ArityMismatch => "expected at most 4 arguments");
    }

    let borrowed = value.vec.read();

    let index = |at: usize, fallback: usize| -> Result<usize> {
        let Some(value) = args.get(at) else {
            return Ok(fallback);
        };

        let value = isize::from_steelval(value)?;

        value.try_into().map_err(|_err| {
            SteelErr::new(
                ErrorKind::ConversionError,
                format!("Unable to convert isize to usize for indexing: {}", value),
            )
        })
    };

    let start = index(0, 0)?;
    let end = index(1, borrowed.len())?;

    let Some(bytes) = borrowed.get(start..end) else {
        stop!(Generic => "index out of bounds: attempted to slice range: {:?} of a bytevector of {} bytes", start..end, borrowed.len());
    };

    match (core::str::from_utf8(bytes), on_error) {
        (Ok(str), _) => Ok(str.to_string().into()),
        (Err(_), Some(on_error)) => Ok(decode_with(bytes, on_error).into()),
        (Err(_), None) => stop!(ConversionError => "bytevector contains malformed UTF-8"),
    }
}

// An index past the end. Says how big the bytevector is, not what is in it,
// which can be megabytes.
fn out_of_bounds(index: usize, bytes: usize) -> SteelErr {
    SteelErr::new(
        ErrorKind::Generic,
        format!("index out of bounds: index {index} of a bytevector of {bytes} bytes"),
    )
}

// The value stored in a byte: an exact integer from 0 to 255
fn byte_from_value(value: &SteelVal) -> Result<u8> {
    let fits = match value {
        SteelVal::IntV(n) => u8::try_from(*n).ok(),
        SteelVal::BigNum(_) => None,
        _ => stop!(TypeMismatch => "expected an exact integer, found: {}", value),
    };
    fits.ok_or_else(throw!(ConversionError => "{} does not fit a byte", value))
}

// Racket's byte string conversions, which every typed access is written
// with: the element-indexed `f64vector-ref` (SRFI 4) and the byte-offset
// `bytevector-u16-ref` (R6RS) in the prelude are both these, and the jit
// inlines these.

/// Whether this machine stores numbers with the most significant byte first.
///
/// (system-big-endian?) -> bool?
///
/// # Examples
/// ```scheme
/// (system-big-endian?) ;; => #false, on x86 and most ARM machines
/// ```
#[function(name = "system-big-endian?", returns = Bool, args(), raises = Never, constant = true)]
pub fn system_big_endian() -> bool {
    cfg!(target_endian = "big")
}

// The optional arguments after a value: whether it's big-endian (any value
// but #false is true, as in Racket), then two indexes
fn order_and_indexes(
    who: &str,
    rest: &mut RestArgsIter<'_, &SteelVal>,
) -> Result<(bool, Option<usize>, Option<usize>)> {
    let big = match rest.next() {
        Some(value) => !matches!(value?, SteelVal::BoolV(false)),
        None => cfg!(target_endian = "big"),
    };
    let mut index = || -> Result<Option<usize>> {
        match rest.next() {
            None => Ok(None),
            Some(value) => match value? {
                SteelVal::IntV(n) if *n >= 0 => Ok(Some(*n as usize)),
                other => stop!(TypeMismatch => "{}: expected an exact non-negative integer index, found: {}", who, other),
            },
        }
    };
    let start = index()?;
    let end = index()?;
    if rest.next().is_some() {
        stop!(ArityMismatch => "{}: too many arguments", who);
    }
    Ok((big, start, end))
}

// The `size` bytes of a number, as `big` says. `bits` is two's complement.
fn bits_to_bytes(bits: u64, size: usize, big: bool) -> ([u8; 8], core::ops::Range<usize>) {
    if big {
        (bits.to_be_bytes(), 8 - size..8)
    } else {
        (bits.to_le_bytes(), 0..size)
    }
}

fn bytes_to_bits(bytes: &[u8], big: bool) -> u64 {
    let mut buf = [0u8; 8];
    if big {
        buf[8 - bytes.len()..].copy_from_slice(bytes);
        u64::from_be_bytes(buf)
    } else {
        buf[..bytes.len()].copy_from_slice(bytes);
        u64::from_le_bytes(buf)
    }
}

// The bytes from `start` to `end`, which have to be one of `sizes` long
fn read_range<'a>(
    who: &str,
    bytes: &'a [u8],
    start: Option<usize>,
    end: Option<usize>,
    sizes: &str,
    ok: impl Fn(usize) -> bool,
) -> Result<&'a [u8]> {
    let start = start.unwrap_or(0);
    let end = end.unwrap_or(bytes.len());
    if start > end || end > bytes.len() {
        stop!(Generic => "{}: index out of bounds: range {}..{} of a bytevector of {} bytes", who, start, end, bytes.len());
    }
    if !ok(end - start) {
        stop!(Generic => "{}: the range has to be {} bytes long, found {}", who, sizes, end - start);
    }
    Ok(&bytes[start..end])
}

// Writes `size` bytes at `start` of `dest`, or into a new bytevector
fn write_bytes(
    who: &str,
    bits: u64,
    size: usize,
    big: bool,
    dest: Option<SteelVal>,
    start: Option<usize>,
) -> Result<SteelVal> {
    let (buf, range) = bits_to_bytes(bits, size, big);
    let Some(dest) = dest else {
        if start.is_some() {
            stop!(ArityMismatch => "{}: a start index needs a bytevector to write into", who);
        }
        return Ok(SteelVal::ByteVector(SteelByteVector::new(buf[range].to_vec())));
    };
    let SteelVal::ByteVector(vector) = &dest else {
        stop!(TypeMismatch => "{}: expected a bytevector to write into, found: {}", who, dest);
    };
    let start = start.unwrap_or(0);
    {
        let mut guard = vector.vec.write();
        let length = guard.len();
        match start.checked_add(size) {
            Some(end) if end <= length => guard[start..end].copy_from_slice(&buf[range]),
            _ => {
                let amount = if size == 1 { "a byte does".to_string() } else { format!("{size} bytes do") };
                stop!(Generic => "{}: index out of bounds: {} not fit at index {} of a bytevector of {} bytes", who, amount, start, length)
            }
        }
    }
    Ok(dest)
}

// The optional arguments of a write: big-endian?, dest, start
fn write_options(
    who: &str,
    rest: &mut RestArgsIter<'_, &SteelVal>,
) -> Result<(bool, Option<SteelVal>, Option<usize>)> {
    let big = match rest.next() {
        Some(value) => !matches!(value?, SteelVal::BoolV(false)),
        None => cfg!(target_endian = "big"),
    };
    let dest = rest.next().transpose()?.cloned();
    let start = match rest.next().transpose()? {
        None => None,
        Some(SteelVal::IntV(n)) if *n >= 0 => Some(*n as usize),
        Some(other) => stop!(TypeMismatch => "{}: expected an exact non-negative integer index, found: {}", who, other),
    };
    if rest.next().is_some() {
        stop!(ArityMismatch => "{}: too many arguments", who);
    }
    Ok((big, dest, start))
}

/// Reads an integer from the bytes from `start` to `end`, which have to be
/// 1, 2, 4 or 8 bytes long. As in Racket.
///
/// (integer-bytes->integer bytes signed? [big-endian? start end]) -> int?
///
/// * bytes : bytes?
/// * signed? : any/c - whether the bytes are two's complement
/// * big-endian? : any/c = (system-big-endian?)
/// * start : int? = 0
/// * end : int? = (bytes-length bytes)
///
/// # Examples
/// ```scheme
/// (integer-bytes->integer (bytes 1 2) #f #t) ;; => 258
/// (integer-bytes->integer (bytes 255 255 0 0) #t #f 0 2) ;; => -1
/// ```
#[function(name = "integer-bytes->integer", args(ByteVector, Any, rest = Any))]
pub fn integer_bytes_to_integer(
    bytes: &SteelByteVector,
    signed: &SteelVal,
    mut rest: RestArgsIter<'_, &SteelVal>,
) -> Result<SteelVal> {
    const WHO: &str = "integer-bytes->integer";
    let (big, start, end) = order_and_indexes(WHO, &mut rest)?;
    let guard = bytes.vec.read();
    let range = read_range(WHO, &guard, start, end, "1, 2, 4 or 8", |n| {
        matches!(n, 1 | 2 | 4 | 8)
    })?;
    let bits = bytes_to_bits(range, big);
    if matches!(signed, SteelVal::BoolV(false)) {
        bits.into_steelval()
    } else {
        let shift = 64 - 8 * range.len() as u32;
        (((bits << shift) as i64) >> shift).into_steelval()
    }
}

/// Writes an exact integer as `size` bytes (1, 2, 4 or 8), into `dest` at
/// `start` if given, else into a new bytevector, and returns the bytevector.
/// The integer has to fit. As in Racket.
///
/// (integer->integer-bytes n size signed? [big-endian? dest start]) -> bytes?
///
/// * n : int?
/// * size : (or/c 1 2 4 8)
/// * signed? : any/c - whether to write two's complement
/// * big-endian? : any/c = (system-big-endian?)
/// * dest : bytes? - written in place
/// * start : int? = 0
///
/// # Examples
/// ```scheme
/// (integer->integer-bytes 258 2 #f #t) ;; => (bytes 1 2)
/// (define b (make-bytes 4 0))
/// (integer->integer-bytes -1 2 #t #f b 2) ;; b => (bytes 0 0 255 255)
/// ```
#[function(name = "integer->integer-bytes", args(Any, Int, Any, rest = Any))]
pub fn integer_to_integer_bytes(
    n: &SteelVal,
    size: usize,
    signed: &SteelVal,
    mut rest: RestArgsIter<'_, &SteelVal>,
) -> Result<SteelVal> {
    const WHO: &str = "integer->integer-bytes";
    if !matches!(size, 1 | 2 | 4 | 8) {
        stop!(Generic => "{}: the size has to be 1, 2, 4 or 8, found {}", WHO, size);
    }
    let value: i128 = match n {
        SteelVal::IntV(n) => *n as i128,
        SteelVal::BigNum(n) => n.as_ref().try_into().unwrap_or(i128::MAX),
        _ => stop!(TypeMismatch => "{}: expected an exact integer, found: {}", WHO, n),
    };
    let signed = !matches!(signed, SteelVal::BoolV(false));
    let bits = 8 * size as u32;
    let fits = if signed {
        let half = 1i128 << (bits - 1);
        (-half..half).contains(&value)
    } else {
        (0..1i128 << bits).contains(&value)
    };
    if !fits {
        let kind = if signed { "signed" } else { "unsigned" };
        stop!(Generic => "{}: {} does not fit in {} {} bytes", WHO, n, size, kind);
    }
    let (big, dest, start) = write_options(WHO, &mut rest)?;
    write_bytes(WHO, value as u64, size, big, dest, start)
}

/// Reads a float from the bytes from `start` to `end`, which have to be 4 or
/// 8 bytes long. As in Racket.
///
/// (floating-point-bytes->real bytes [big-endian? start end]) -> float?
///
/// * bytes : bytes?
/// * big-endian? : any/c = (system-big-endian?)
/// * start : int? = 0
/// * end : int? = (bytes-length bytes)
///
/// # Examples
/// ```scheme
/// (floating-point-bytes->real (real->floating-point-bytes 1.5 8)) ;; => 1.5
/// ```
#[function(name = "floating-point-bytes->real", returns = Float, args(ByteVector, rest = Any))]
pub fn floating_point_bytes_to_real(
    bytes: &SteelByteVector,
    mut rest: RestArgsIter<'_, &SteelVal>,
) -> Result<SteelVal> {
    const WHO: &str = "floating-point-bytes->real";
    let (big, start, end) = order_and_indexes(WHO, &mut rest)?;
    let guard = bytes.vec.read();
    let range = read_range(WHO, &guard, start, end, "4 or 8", |n| matches!(n, 4 | 8))?;
    let bits = bytes_to_bits(range, big);
    Ok(SteelVal::NumV(if range.len() == 4 {
        f32::from_bits(bits as u32) as f64
    } else {
        f64::from_bits(bits)
    }))
}

/// Writes a real number as a float of `size` bytes (4 or 8), into `dest` at
/// `start` if given, else into a new bytevector, and returns the bytevector.
/// Exact numbers are converted. As in Racket.
///
/// (real->floating-point-bytes x size [big-endian? dest start]) -> bytes?
///
/// * x : real?
/// * size : (or/c 4 8)
/// * big-endian? : any/c = (system-big-endian?)
/// * dest : bytes? - written in place
/// * start : int? = 0
///
/// # Examples
/// ```scheme
/// (real->floating-point-bytes 1 4 #t) ;; => (bytes 63 128 0 0)
/// ```
#[function(name = "real->floating-point-bytes", args(Any, Int, rest = Any))]
pub fn real_to_floating_point_bytes(
    x: &SteelVal,
    size: usize,
    mut rest: RestArgsIter<'_, &SteelVal>,
) -> Result<SteelVal> {
    const WHO: &str = "real->floating-point-bytes";
    let Some(value) = crate::primitives::numbers::real_to_f64(x) else {
        stop!(TypeMismatch => "{}: expected a real number, found: {}", WHO, x);
    };
    let bits = match size {
        4 => (value as f32).to_bits() as u64,
        8 => value.to_bits(),
        _ => stop!(Generic => "{}: the size has to be 4 or 8, found {}", WHO, size),
    };
    let (big, dest, start) = write_options(WHO, &mut rest)?;
    write_bytes(WHO, bits, size, big, dest, start)
}
