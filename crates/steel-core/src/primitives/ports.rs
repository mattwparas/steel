use std::fs::OpenOptions;
use std::io::{BufReader, Read, Write};
use std::sync::{Arc, Mutex};

use crate::gc::shared::ShareableMut;
use crate::gc::Gc;
use crate::primitives::lists::plist_get_impl;
use crate::rvals::{
    FromSteelVal, IntoSteelVal, RestArgsIter, Result, SteelByteVector, SteelString, SteelVal,
    SteelValDisplay,
};
use crate::steel_vm::builtin::BuiltInModule;
use crate::values::port::{
    would_block, MaybeBlocking, Peekable, SteelPort, SteelPortRepr, WOULD_BLOCK_OBJECT,
};
use crate::values::structs::{make_struct_singleton, StructTypeDescriptor};
use crate::{stop, throw};

use steel_derive::{function, native};

steel_parser::process_state! {
    #[state(Constant)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        static EOF_OBJECT: once_cell::unsync::Lazy<(SteelVal, StructTypeDescriptor)>= once_cell::unsync::Lazy::new(|| {
            make_struct_singleton("eof")
        });
    }
}

steel_parser::process_state! {
    #[state(Constant)]
    #[cfg(feature = "sync")]
    pub static EOF_OBJECT: once_cell::sync::Lazy<(SteelVal, StructTypeDescriptor)> =
        once_cell::sync::Lazy::new(|| make_struct_singleton("eof"));
}

pub fn port_module() -> BuiltInModule {
    let mut module = BuiltInModule::new("steel/ports");
    module
        .register_native_fn_definition(DISPLAY_DEFINITION)
        .register_native_fn_definition(OPEN_STDIN_DEFINITION)
        .register_native_fn_definition(OPEN_STDOUT_DEFINITION)
        .register_native_fn_definition(OPEN_INPUT_FILE_DEFINITION)
        .register_native_fn_definition(OPEN_OUTPUT_FILE_DEFINITION)
        .register_native_fn_definition(OPEN_INPUT_OUTPUT_FILE_DEFINITION)
        .register_native_fn_definition(OPEN_OUTPUT_STRING_DEFINITION)
        .register_native_fn_definition(OPEN_OUTPUT_BYTEVECTOR_DEFINITION)
        .register_native_fn_definition(WRITE_LINE_DEFINITION)
        .register_native_fn_definition(WRITE_STRING_DEFINITION)
        .register_native_fn_definition(WRITE_DEFINITION)
        .register_native_fn_definition(WRITE_CHAR_DEFINITION)
        .register_native_fn_definition(FLUSH_OUTPUT_PORT_DEFINITION)
        .register_native_fn_definition(PORT_POSITION_DEFINITION)
        .register_native_fn_definition(SET_PORT_POSITION_DEFINITION)
        .register_native_fn_definition(PORT_TRUNCATE_DEFINITION)
        .register_native_fn_definition(PORT_SYNC_DEFINITION)
        .register_native_fn_definition(SEEK_DEFINITION)
        .register_native_fn_definition(PORT_HAS_POSITION_DEFINITION)
        .register_native_fn_definition(PORT_HAS_SET_POSITION_DEFINITION)
        .register_value("SEEK_SET", SteelVal::IntV(0))
        .register_value("SEEK_CUR", SteelVal::IntV(1))
        .register_value("SEEK_END", SteelVal::IntV(2))
        .register_native_fn_definition(READ_PORT_TO_STRING_DEFINITION)
        .register_native_fn_definition(READ_PORT_TO_STRING_READY_DEFINITION)
        .register_native_fn_definition(READ_PORT_TO_BYTES_DEFINITION)
        .register_native_fn_definition(READ_PORT_TO_BYTES_READY_DEFINITION)
        .register_native_fn_definition(READ_LINE_DEFINITION)
        .register_native_fn_definition(READ_LINE_READY_DEFINITION)
        .register_native_fn_definition(READ_LINE_FROM_PORT_DEFINITION)
        .register_native_fn_definition(GET_OUTPUT_STRING_DEFINITION)
        .register_native_fn_definition(GET_OUTPUT_BYTEVECTOR_DEFINITION)
        .register_native_fn_definition(IS_INPUT_DEFINITION)
        .register_native_fn_definition(IS_STRING_INPUT_DEFINITION)
        .register_native_fn_definition(IS_FILE_INPUT_DEFINITION)
        .register_native_fn_definition(IS_OUTPUT_DEFINITION)
        .register_native_fn_definition(DEFAULT_INPUT_PORT_DEFINITION)
        .register_native_fn_definition(DEFAULT_OUTPUT_PORT_DEFINITION)
        .register_native_fn_definition(CLOSE_OUTPUT_PORT_DEFINITION)
        .register_native_fn_definition(CLOSE_INPUT_PORT_DEFINITION)
        .register_native_fn_definition(CLOSE_PORT_DEFINITION)
        .register_native_fn_definition(DEFAULT_ERROR_PORT_DEFINITION)
        .register_native_fn_definition(EOF_OBJECT_DEFINITION)
        .register_native_fn_definition(OPEN_INPUT_STRING_DEFINITION)
        .register_native_fn_definition(OPEN_INPUT_BYTEVECTOR_DEFINITION)
        .register_native_fn_definition(READ_BYTE_DEFINITION)
        .register_native_fn_definition(READ_CHAR_DEFINITION)
        .register_native_fn_definition(PEEK_CHAR_DEFINITION)
        .register_native_fn_definition(WRITE_BYTE_DEFINITION)
        .register_native_fn_definition(WRITE_BYTES_DEFINITION)
        .register_native_fn_definition(PEEK_BYTE_DEFINITION)
        .register_native_fn_definition(READ_BYTES_DEFINITION)
        .register_native_fn_definition(READ_BYTES_INTO_DEFINITION)
        .register_native_fn_definition(WOULD_BLOCK_OBJECTP_DEFINITION)
        .register_native_fn_definition(WOULD_BLOCK_OBJECT_DEFINITION)
        .register_native_fn_definition(MAKE_CUSTOM_INPUT_PORT_DEFINITION)
        .register_native_fn_definition(MAKE_CUSTOM_OUTPUT_PORT_DEFINITION)
        .register_native_fn_definition(IS_CUSTOM_PORT_DEFINITION)
        .register_native_fn_definition(CUSTOM_PORT_PROCEDURE_DEFINITION)
        .register_native_fn_definition(CUSTOM_PORT_CLOSE_DEFINITION)
        .register_native_fn_definition(CUSTOM_PORT_FEED_DEFINITION)
        .register_native_fn_definition(CUSTOM_PORT_TAKE_WRITTEN_DEFINITION);
    module
}

pub fn port_module_without_filesystem() -> BuiltInModule {
    let mut module = BuiltInModule::new("steel/ports");
    module
        .register_native_fn_definition(DISPLAY_DEFINITION)
        .register_native_fn_definition(OPEN_STDIN_DEFINITION)
        .register_native_fn_definition(OPEN_STDOUT_DEFINITION)
        .register_native_fn_definition(OPEN_INPUT_FILE_SANDBOXED_DEFINITION)
        .register_native_fn_definition(OPEN_OUTPUT_FILE_SANDBOXED_DEFINITION)
        .register_native_fn_definition(OPEN_INPUT_OUTPUT_FILE_SANDBOXED_DEFINITION)
        .register_native_fn_definition(OPEN_OUTPUT_STRING_DEFINITION)
        .register_native_fn_definition(OPEN_OUTPUT_BYTEVECTOR_DEFINITION)
        .register_native_fn_definition(WRITE_LINE_DEFINITION)
        .register_native_fn_definition(WRITE_STRING_DEFINITION)
        .register_native_fn_definition(WRITE_DEFINITION)
        .register_native_fn_definition(WRITE_CHAR_DEFINITION)
        .register_native_fn_definition(FLUSH_OUTPUT_PORT_DEFINITION)
        .register_native_fn_definition(PORT_POSITION_DEFINITION)
        .register_native_fn_definition(SET_PORT_POSITION_DEFINITION)
        .register_native_fn_definition(PORT_TRUNCATE_DEFINITION)
        .register_native_fn_definition(PORT_SYNC_DEFINITION)
        .register_native_fn_definition(SEEK_DEFINITION)
        .register_native_fn_definition(PORT_HAS_POSITION_DEFINITION)
        .register_native_fn_definition(PORT_HAS_SET_POSITION_DEFINITION)
        .register_value("SEEK_SET", SteelVal::IntV(0))
        .register_value("SEEK_CUR", SteelVal::IntV(1))
        .register_value("SEEK_END", SteelVal::IntV(2))
        .register_native_fn_definition(READ_PORT_TO_STRING_DEFINITION)
        .register_native_fn_definition(READ_PORT_TO_STRING_READY_DEFINITION)
        .register_native_fn_definition(READ_PORT_TO_BYTES_DEFINITION)
        .register_native_fn_definition(READ_PORT_TO_BYTES_READY_DEFINITION)
        .register_native_fn_definition(READ_LINE_DEFINITION)
        .register_native_fn_definition(READ_LINE_READY_DEFINITION)
        .register_native_fn_definition(READ_LINE_FROM_PORT_DEFINITION)
        .register_native_fn_definition(GET_OUTPUT_STRING_DEFINITION)
        .register_native_fn_definition(GET_OUTPUT_BYTEVECTOR_DEFINITION)
        .register_native_fn_definition(IS_INPUT_DEFINITION)
        .register_native_fn_definition(IS_OUTPUT_DEFINITION)
        .register_native_fn_definition(DEFAULT_INPUT_PORT_DEFINITION)
        .register_native_fn_definition(DEFAULT_OUTPUT_PORT_DEFINITION)
        .register_native_fn_definition(CLOSE_OUTPUT_PORT_DEFINITION)
        .register_native_fn_definition(CLOSE_INPUT_PORT_DEFINITION)
        .register_native_fn_definition(CLOSE_PORT_DEFINITION)
        .register_native_fn_definition(DEFAULT_ERROR_PORT_DEFINITION)
        .register_native_fn_definition(EOF_OBJECT_DEFINITION)
        .register_native_fn_definition(OPEN_INPUT_STRING_DEFINITION)
        .register_native_fn_definition(OPEN_INPUT_BYTEVECTOR_DEFINITION)
        .register_native_fn_definition(READ_BYTE_DEFINITION)
        .register_native_fn_definition(READ_CHAR_DEFINITION)
        .register_native_fn_definition(PEEK_CHAR_DEFINITION)
        .register_native_fn_definition(WRITE_BYTE_DEFINITION)
        .register_native_fn_definition(WRITE_BYTES_DEFINITION)
        .register_native_fn_definition(PEEK_BYTE_DEFINITION)
        .register_native_fn_definition(READ_BYTES_DEFINITION)
        .register_native_fn_definition(READ_BYTES_INTO_DEFINITION)
        .register_native_fn_definition(WOULD_BLOCK_OBJECTP_DEFINITION)
        .register_native_fn_definition(WOULD_BLOCK_OBJECT_DEFINITION)
        .register_native_fn_definition(MAKE_CUSTOM_INPUT_PORT_DEFINITION)
        .register_native_fn_definition(MAKE_CUSTOM_OUTPUT_PORT_DEFINITION)
        .register_native_fn_definition(IS_CUSTOM_PORT_DEFINITION)
        .register_native_fn_definition(CUSTOM_PORT_PROCEDURE_DEFINITION)
        .register_native_fn_definition(CUSTOM_PORT_CLOSE_DEFINITION)
        .register_native_fn_definition(CUSTOM_PORT_FEED_DEFINITION)
        .register_native_fn_definition(CUSTOM_PORT_TAKE_WRITTEN_DEFINITION)
        .register_native_fn_definition(IS_STRING_INPUT_DEFINITION)
        .register_native_fn_definition(IS_FILE_INPUT_DEFINITION);
    module
}

// TODO: implement textual-port? and binary-port?

/// Gets the port handle to stdin
///
/// (stdin) -> input-port?
///
/// # Examples
///
/// ```scheme
/// > (stdin) ;; => #<input-port:stdin>
/// ```
#[function(name = "stdin", args(), raises = Never)]
pub fn open_stdin() -> SteelVal {
    SteelVal::PortV(SteelPort {
        port: crate::values::port::PortCell::new(SteelPortRepr::StdInput(Peekable::new(
            std::io::stdin(),
        ))),
    })
}

#[function(name = "stdout", args(), raises = Never)]
pub fn open_stdout() -> SteelVal {
    SteelVal::PortV(SteelPort {
        port: crate::values::port::PortCell::new(SteelPortRepr::StdOutput(std::io::stdout())),
    })
}

/// Takes a filename `path` referring to an existing file and returns an input port. Raises an error
/// if the file does not exist
///
/// (open-input-file string?) -> input-port?
///
/// # Examples
/// ```scheme
/// > (open-input-file "foo-bar.txt") ;; => #<input-port:foo-bar.txt>
/// > (open-input-file "file-does-not-exist.txt")
/// error[E08]: Io
///   ┌─ :1:2
///   │
/// 1 │ (open-input-file "foo-bar.txt")
///   │  ^^^^^^^^^^^^^^^ No such file or directory (os error 2)
/// ```
#[function(name = "open-input-file", args(String))]
pub fn open_input_file(path: &SteelString) -> Result<SteelVal> {
    SteelPort::new_textual_file_input(path).map(SteelVal::PortV)
}

/// Takes a filename `path` referring to a file to be created and returns an output port.
/// `exists` controls what happens when the file already exists:
///
/// * `'error` fails with an error
/// * `'truncate` empties the file
/// * `'append` writes at the end of the file
/// * `'update` keeps the contents and starts at the beginning. It is an error if the file is missing
/// * `'can-update` is like `'update`, but creates the file if it is missing
///
/// (open-output-file path [#:exists exists]) -> output-port?
///
/// * path : string?
/// * exists : symbol? = 'error
///
/// # Examples
/// ```scheme
/// > (open-output-file "foo-bar.txt") ;; => #<output-port:foo-bar.txt>
/// ```
#[native(
    name = "open-output-file",
    arity = AtLeast(1),
    args(String, rest = Any)
)]
pub fn open_output_file(args: &[SteelVal]) -> Result<SteelVal> {
    let path = SteelString::from_steelval(&args[0])?;
    let opts = create_open_options(&args[1..], "error")?;
    SteelPort::new_textual_file_output_with_options(&path, opts).map(SteelVal::PortV)
}

/// Takes a filename `path` and returns a port that both reads and writes that file.
/// Reads and writes share one position. `exists` is the same as for `open-output-file`,
/// except that it defaults to `'can-update`.
///
/// (open-input-output-file path [#:exists exists]) -> port?
///
/// * path : string?
/// * exists : symbol? = 'can-update
///
/// # Examples
/// ```scheme
/// > (open-input-output-file "foo-bar.txt") ;; => #<input-output-port:foo-bar.txt>
/// ```
#[native(name = "open-input-output-file", arity = AtLeast(1))]
pub fn open_input_output_file(args: &[SteelVal]) -> Result<SteelVal> {
    let path = SteelString::from_steelval(&args[0])?;
    let mut opts = create_open_options(&args[1..], "can-update")?;
    opts.read(true);

    SteelPort::new_file_input_output_with_options(&path, opts).map(SteelVal::PortV)
}

pub fn create_open_options(args: &[SteelVal], default: &str) -> Result<OpenOptions> {
    steel_parser::process_state! {
        #[state(Constant)]
        #[cfg(feature = "sync")]
        static EXISTS_FLAG: once_cell::sync::Lazy<SteelVal> =
            once_cell::sync::Lazy::new(|| crate::rvals::keyword_argument("#:exists"));
    }

    #[cfg(feature = "sync")]
    let exists_flag = plist_get_impl(args.iter(), &EXISTS_FLAG).ok();

    steel_parser::process_state! {
        #[state(Constant)]
        #[cfg(not(feature = "sync"))]
        thread_local! {
            static EXISTS_FLAG: SteelVal = crate::rvals::keyword_argument("#:exists");
        }
    }

    #[cfg(not(feature = "sync"))]
    let exists_flag = EXISTS_FLAG.with(|x| plist_get_impl(args.iter(), x)).ok();

    let mut options = OpenOptions::new();

    // We want to write the file no matter what in this context
    options.write(true).create(true);

    let flag = match exists_flag.as_ref() {
        Some(flag) => flag
            .symbol_or_else(throw!(Generic => "#:exists flag expects a symbol, found: {}", flag))?,
        None => default,
    };

    match flag {
        "append" => {
            options.append(true);
            options.truncate(false)
        }
        "truncate" => options.truncate(true),
        "update" => {
            options.create(false);
            options.truncate(false)
        }
        "can-update" => options.truncate(false),
        "error" => options.create_new(true),
        _ => stop!(Generic => "unexpected option provided to open options"),
    };

    Ok(options)
}

/// Takes a filename `path` referring to an existing file and returns an input port. Raises an error
/// if the file does not exist
///
/// (open-input-file string?) -> input-port?
///
/// # Examples
/// ```scheme
/// > (open-input-file "foo-bar.txt") ;; => #<input-port:foo-bar.txt>
/// > (open-input-file "file-does-not-exist.txt")
/// error[E08]: Io
///   ┌─ :1:2
///   │
/// 1 │ (open-input-file "foo-bar.txt")
///   │  ^^^^^^^^^^^^^^^ No such file or directory (os error 2)
/// ```
#[function(name = "open-input-file", args(String))]
pub fn open_input_file_sandboxed(_: &SteelString) -> Result<SteelVal> {
    stop!(Generic => "A sandboxed engine cannot open the file system.")
}

/// Takes a filename `path` referring to a file to be created and returns an output port.
///
/// (open-output-file path [#:exists exists]) -> output-port?
///
/// * path : string?
/// * exists : symbol? = 'error
///
/// # Examples
/// ```scheme
/// > (open-output-file "foo-bar.txt") ;; => #<output-port:foo-bar.txt>
/// ```
#[native(name = "open-output-file", arity = AtLeast(1))]
pub fn open_output_file_sandboxed(_args: &[SteelVal]) -> Result<SteelVal> {
    stop!(Generic => "A sandboxed engine cannot open the file system.")
}

/// Takes a filename `path` and returns a port that both reads and writes that file.
///
/// (open-input-output-file path [#:exists exists]) -> port?
///
/// * path : string?
/// * exists : symbol? = 'can-update
#[native(name = "open-input-output-file", arity = AtLeast(1))]
pub fn open_input_output_file_sandboxed(_args: &[SteelVal]) -> Result<SteelVal> {
    stop!(Generic => "A sandboxed engine cannot open the file system.")
}

/// Creates an output port that accumulates what is written into a string.
/// This string can be recovered calling `get-output-string`.
///
/// (open-output-string) -> output-port?
///
/// # Examples
/// ```scheme
/// (define out (open-output-string))
///
///
/// (write-char "α" out)
/// (write-char "ω" out)
///
/// (get-output-string out) ;; => "αω"
/// ```
#[function(name = "open-output-string", args(), raises = Never)]
pub fn open_output_string() -> SteelVal {
    SteelVal::PortV(SteelPort::new_output_port_string())
}

/// Creates an output port that accumulates what is written into a bytevector.
/// These bytes can be recovered calling `get-output-bytevector`.
///
/// (open-output-bytevector) -> output-port?
///
/// # Examples
/// ```scheme
/// (define out (open-output-bytevector))
///
///
/// (write-byte 30 out)
/// (write-byte 250 out)
///
/// (get-output-bytevector out) ;; => (bytes 30 250)
/// ```
#[function(name = "open-output-bytevector", args(), raises = Never)]
pub fn open_output_bytevector() -> SteelVal {
    SteelVal::PortV(SteelPort::new_output_port_string())
}

/// Creates an input port from a string, that will return the string contents.
///
/// (open-input-string string?) -> input-port?
#[function(name = "open-input-string", args(String), raises = BadArgs)]
pub fn open_input_string(s: &SteelString) -> SteelVal {
    SteelVal::PortV(SteelPort::new_input_port_string(s.to_string()))
}

/// Creates an input port from a bytevector, that will return the bytevector contents.
///
/// (open-input-bytevector bytes?) -> input-port?
#[function(
    name = "open-input-bytevector",
    args(ByteVector),
    raises = BadArgs
)]
pub fn open_input_bytevector(bytes: &SteelByteVector) -> SteelVal {
    // The port owns a `std::vec::Vec` inside a `Cursor`, so the bytes are
    // copied out of the bytevector.
    let vec = bytes.vec.read().to_vec();
    SteelVal::PortV(SteelPort::new_input_port_bytevector(vec))
}
/// Reads the entire content of an input port into a string.
///
/// (read-port-to-string [port]) -> string?
///
/// * port : input-port? = (current-input-port)
#[function(name = "#%read-port-to-string", returns = String)]
pub fn read_port_to_string(port: &SteelPort) -> Result<SteelVal> {
    let (_, result) = expect_ready(port.read_all_str()?)?;

    Ok(SteelVal::StringV(result.into()))
}

/// Reads the entire content of an input port into a string, without waiting.
///
/// (read-port-to-string* [port]) -> (or string? would-block-object?)
///
/// * port : input-port? = (current-input-port)
#[function(name = "#%read-port-to-string*")]
pub fn read_port_to_string_ready(port: &SteelPort) -> Result<SteelVal> {
    match port.read_all_str()? {
        MaybeBlocking::Nonblocking((_, result)) => Ok(SteelVal::StringV(result.into())),
        MaybeBlocking::WouldBlock => Ok(would_block_object()),
    }
}

/// Reads the entire content of an input port into a byte vector.
///
/// (read-port-to-bytes [port]) -> string?
///
/// * port : input-port? = (current-input-port)
#[function(name = "#%read-port-to-bytes", returns = ByteVector)]
pub fn read_port_to_bytes(port: &SteelPort) -> Result<SteelVal> {
    let (_, result) = expect_ready(port.read_all_bytes()?)?;

    Ok(SteelVal::ByteVector(SteelByteVector::new(result)))
}

/// Reads the entire content of an input port into a byte vector, without waiting.
///
/// (read-port-to-bytes* [port]) -> (or bytes? would-block-object?)
///
/// * port : input-port? = (current-input-port)
#[function(name = "#%read-port-to-bytes*")]
pub fn read_port_to_bytes_ready(port: &SteelPort) -> Result<SteelVal> {
    match port.read_all_bytes()? {
        MaybeBlocking::Nonblocking((_, result)) => {
            Ok(SteelVal::ByteVector(SteelByteVector::new(result)))
        }
        MaybeBlocking::WouldBlock => Ok(would_block_object()),
    }
}

/// Checks if a given value is an input port
///
/// (input-port? any/c) -> bool?
///
/// # Examples
///
/// ```scheme
/// > (input-port? (stdin)) ;; => #true
/// > (input-port? "foo") ;; => #false
/// ```
#[function(name = "input-port?", args(Any), raises = Never)]
pub fn is_input(maybe_port: &SteelVal) -> bool {
    if let SteelVal::PortV(port) = maybe_port {
        port.is_input()
    } else {
        false
    }
}

/// Checks if a given value is a string input port
///
/// (string-input-port? any/c) -> bool?
///
/// # Examples
///
/// ```scheme
/// > (string-input-port? (stdin)) ;; => #false
/// > (string-input-port? (open-input-string "foo")) ;; => #true
/// ```
#[function(name = "#%string-input-port?", args(Any), raises = Never)]
pub fn is_string_input(maybe_port: &SteelVal) -> bool {
    if let SteelVal::PortV(port) = maybe_port {
        port.is_string_input()
    } else {
        false
    }
}

/// Checks if a given value is a file input port
///
/// (file-input-port? any/c) -> bool?
///
/// # Examples
///
/// ```scheme
/// > (file-input-port? (stdin)) ;; => #false
/// > (file-input-port? (open-input-file "foo.scm")) ;; => #true
/// ```
#[function(name = "#%file-input-port?", args(Any), raises = Never)]
pub fn is_file_input(maybe_port: &SteelVal) -> bool {
    if let SteelVal::PortV(port) = maybe_port {
        port.is_file_input()
    } else {
        false
    }
}

/// Checks if a given value is an output port
///
/// (output-port? any/c) -> bool?
///
/// # Examples
///
/// ```scheme
/// > (define output (open-output-file "foo.txt"))
/// > (output-port? output) ;; => #true
/// ```
#[function(name = "output-port?", args(Any), raises = Never)]
pub fn is_output(maybe_port: &SteelVal) -> bool {
    if let SteelVal::PortV(port) = maybe_port {
        port.is_output()
    } else {
        false
    }
}

fn line(size: usize, mut result: String) -> SteelVal {
    if size == 0 {
        return eof();
    }

    if result.ends_with('\n') {
        result.pop();
    }

    SteelVal::StringV(result.into())
}

/// Reads a line from an input port.
///
/// (read-line [port]) -> string?
///
/// * port : input-port? = (current-input-port)
#[function(name = "#%read-line")]
pub fn read_line(port: &SteelPort) -> Result<SteelVal> {
    let (size, result) = expect_ready(port.read_line()?)?;

    Ok(line(size, result))
}

/// Reads a line from an input port, without waiting.
///
/// (read-line* [port]) -> (or string? would-block-object?)
///
/// * port : input-port? = (current-input-port)
#[function(name = "#%read-line*")]
pub fn read_line_ready(port: &SteelPort) -> Result<SteelVal> {
    match port.read_line()? {
        MaybeBlocking::Nonblocking((size, result)) => Ok(line(size, result)),
        MaybeBlocking::WouldBlock => Ok(would_block_object()),
    }
}

/// Reads a line from the given port, including the '\n' at the end.
///
/// Use of this procedure is discouraged in favor of the (read-line) procedure,
/// which is included in the scheme spec and therefore more portable.
///
/// (read-line-from-port port?) -> string?
#[function(name = "read-line-from-port")]
pub fn read_line_from_port(port: &SteelPort) -> Result<SteelVal> {
    let (size, result) = expect_ready(port.read_line()?)?;

    if size == 0 {
        Ok(eof())
    } else {
        Ok(SteelVal::StringV(result.into()))
    }
}

#[function(name = "write-line!", returns = Void)]
pub fn write_line(port: &SteelPort, line: &SteelVal) -> Result<SteelVal> {
    let line = line.to_string();
    if let Err(err) = port.write_string_line(line.as_str()) {
        stop!(Generic => "unable to write string to file: {}", err.message());
    }

    Ok(SteelVal::Void)
}

#[function(name = "#%raw-write", returns = Void)]
pub fn write(line: &SteelVal, port: &SteelPort) -> Result<SteelVal> {
    if let Err(err) = port.write(line.to_string().as_bytes()) {
        stop!(Generic => "unable to write string to port: {}", err.message());
    }

    Ok(SteelVal::Void)
}

#[function(name = "#%raw-display", returns = Void)]
pub fn display(line: &SteelVal, port: &SteelPort) -> Result<SteelVal> {
    let line = SteelValDisplay(line).to_string();
    if let Err(err) = port.write(line.as_bytes()) {
        stop!(Generic => "unable to write string to port: {}", err.message());
    }

    Ok(SteelVal::Void)
}

#[function(name = "#%raw-write-char", returns = Void, args(Char, Any))]
pub fn write_char(character: char, port: &SteelPort) -> Result<SteelVal> {
    if let Err(err) = port.write_char(character) {
        stop!(Generic => "unable to write string to port: {}", err.message());
    }

    Ok(SteelVal::Void)
}

// TODO: support start and end
#[function(name = "#%raw-write-string", returns = Void)]
pub fn write_string(line: &SteelVal, port: &SteelPort) -> Result<SteelVal> {
    let res = if let SteelVal::StringV(s) = line {
        port.write(s.as_bytes())
    } else {
        port.write(line.to_string().as_bytes())
    };

    if let Err(err) = res {
        stop!(Generic => "unable to write string to port: {}", err.message());
    }

    Ok(SteelVal::Void)
}

/// Extracts the string contents from a port created with `open-output-string`.
/// Bytes written to the port that are not valid UTF-8 read back as the
/// replacement character.
///
/// (get-output-string port?) -> string?
#[function(name = "get-output-string", returns = String)]
pub fn get_output_string(port: &SteelPort) -> Result<SteelVal> {
    let Some(bytes) = port.get_output()? else {
        stop!(TypeMismatch => "get-output-string expects an output port created with open-output-string");
    };

    Ok(String::from_utf8_lossy(&bytes).into_owned().into())
}

/// Extracts the contents from a port created with `open-output-bytevector`.
///
/// (get-output-bytevector port?) -> bytes?
#[function(name = "get-output-bytevector", returns = ByteVector)]
pub fn get_output_bytevector(port: &SteelPort) -> Result<SteelVal> {
    let Some(bytes) = port.get_output()? else {
        stop!(TypeMismatch => "get-output-bytevector expects an output port created with open-output-bytevector");
    };

    Ok(SteelVal::ByteVector(SteelByteVector::new(bytes)))
}

#[function(name = "#%flush-output-port", returns = Void)]
pub fn flush_output_port(port: &SteelPort) -> Result<SteelVal> {
    port.flush().map(|_| SteelVal::Void)
}

/// Returns the position of a port, in bytes from the start of the stream. Only
/// file ports and string ports have a position. A file opened with
/// `#:exists 'append` reports zero until something is written.
///
/// (port-position port) -> int?
///
/// * port : port?
#[function(name = "port-position")]
pub fn port_position(port: &SteelPort) -> Result<SteelVal> {
    port.position()?.into_steelval()
}

/// Moves a port to `position` bytes from the start of the stream, or to the end
/// if given the eof object. A file opened with `#:exists 'append` always writes
/// at the end, regardless of the position.
///
/// (set-port-position! port position) -> void?
///
/// * port : port?
/// * position : (or/c int? eof-object?)
#[function(name = "set-port-position!")]
pub fn set_port_position(port: &SteelPort, position: &SteelVal) -> Result<SteelVal> {
    let from = if eof_objectp(position) {
        std::io::SeekFrom::End(0)
    } else {
        std::io::SeekFrom::Start(u64::from_steelval(position)?)
    };

    port.set_position(from).map(|_| SteelVal::Void)
}

/// Sets the length of the file behind an output port. Bytes past `length` are
/// dropped. If `length` is past the end, the file is extended with zeros.
///
/// (port-truncate! port length) -> void?
///
/// * port : output-port?
/// * length : int?
#[function(name = "port-truncate!")]
pub fn port_truncate(port: &SteelPort, length: u64) -> Result<SteelVal> {
    port.truncate(length).map(|_| SteelVal::Void)
}

/// Moves a port and returns the new position. `offset` is relative to `whence`:
/// `SEEK_SET` is the start of the stream, `SEEK_CUR` is the current position, and
/// `SEEK_END` is the end of the stream.
///
/// (seek port offset whence) -> int?
///
/// * port : port?
/// * offset : int?
/// * whence : int?
///
/// # Examples
/// ```scheme
/// > (seek port 0 SEEK_END) ;; => 4096
/// > (seek port -16 SEEK_CUR) ;; => 4080
/// ```
#[function(name = "seek")]
pub fn seek(port: &SteelPort, offset: isize, whence: isize) -> Result<SteelVal> {
    let from = match whence {
        0 => match u64::try_from(offset) {
            Ok(at) => std::io::SeekFrom::Start(at),
            Err(_) => {
                stop!(ContractViolation => "seek from SEEK_SET expects an offset of zero or more, found {}", offset)
            }
        },
        1 => std::io::SeekFrom::Current(offset as i64),
        2 => std::io::SeekFrom::End(offset as i64),
        _ => {
            stop!(ContractViolation => "seek expects SEEK_SET, SEEK_CUR or SEEK_END for whence, found {}", whence)
        }
    };

    port.set_position(from)?.into_steelval()
}

/// Returns `#t` if a port can report a position.
///
/// (port-has-port-position? port) -> bool?
///
/// * port : port?
#[function(name = "port-has-port-position?")]
pub fn port_has_position(port: &SteelPort) -> bool {
    port.has_position()
}

/// Returns `#t` if a port can be moved to a position.
///
/// (port-has-set-port-position!? port) -> bool?
///
/// * port : port?
#[function(name = "port-has-set-port-position!?")]
pub fn port_has_set_position(port: &SteelPort) -> bool {
    port.has_set_position()
}

/// Flushes a port. For a file port, also waits for the os to write the bytes to
/// disk.
///
/// (port-sync! port) -> void?
///
/// * port : output-port?
#[function(name = "port-sync!")]
pub fn port_sync(port: &SteelPort) -> Result<SteelVal> {
    port.sync().map(|_| SteelVal::Void)
}

#[function(name = "#%default-input-port", args(), raises = Never)]
pub fn default_input_port() -> SteelVal {
    SteelVal::PortV(SteelPort::default_input_port())
}

#[function(name = "#%default-output-port", args(), raises = Never)]
pub fn default_output_port() -> SteelVal {
    SteelVal::PortV(SteelPort::default_output_port())
}

#[function(name = "#%default-error-port", args(), raises = Never)]
pub fn default_error_port() -> SteelVal {
    SteelVal::PortV(SteelPort::default_error_port())
}

/// Close a port. If the port is a file, the file will be closed.
///
/// (close-port port?) -> void
#[function(name = "#%close-port", returns = Void)]
pub fn close_port(port: &SteelPort) -> SteelVal {
    port.close_port();
    SteelVal::Void
}

/// Close an output port. If the port is a file, the file will be closed.
///
/// (close-output-port output-port?) -> void
#[function(name = "#%close-output-port", returns = Void)]
pub fn close_output_port(port: &SteelPort) -> Result<SteelVal> {
    port.close_output_port().map(|_| SteelVal::Void)
}

/// Close an input port. If the port is a file, the file will be closed.
///
/// (close-input-port input-port?) -> void
#[function(name = "#%close-input-port", returns = Void)]
pub fn close_input_port(port: &SteelPort) -> Result<SteelVal> {
    port.close_input_port().map(|_| SteelVal::Void)
}

/// Returns `#t` if the value is an EOF object.
///
/// (eof-object? any/c) -> bool?
#[function(name = "eof-object?", args(Any), raises = Never)]
pub fn eof_objectp(value: &SteelVal) -> bool {
    let SteelVal::CustomStruct(struct_) = value else {
        return false;
    };

    #[cfg(feature = "sync")]
    {
        struct_.descriptor() == EOF_OBJECT.1
    }

    #[cfg(not(feature = "sync"))]
    {
        EOF_OBJECT.with(|eof| struct_.descriptor() == eof.1)
    }
}

pub fn eof_objectp_jit(value: SteelVal) -> Result<SteelVal> {
    Ok(SteelVal::BoolV(eof_objectp(&value)))
}

/// Returns an EOF object.
///
/// (eof-object) -> eof-object?
#[function(name = "eof-object", args(), raises = Never)]
pub fn eof_object() -> SteelVal {
    eof()
}

#[function(name = "would-block", args(), raises = Never)]
pub fn would_block_object() -> SteelVal {
    would_block()
}

/// Returns `#t` if the value is a would-block object.
///
/// (eof-object? any/c) -> bool?
#[function(name = "would-block-object?", args(Any), raises = Never)]
pub fn would_block_objectp(value: &SteelVal) -> bool {
    let SteelVal::CustomStruct(struct_) = value else {
        return false;
    };

    #[cfg(feature = "sync")]
    {
        struct_.descriptor() == WOULD_BLOCK_OBJECT.1
    }

    #[cfg(not(feature = "sync"))]
    {
        WOULD_BLOCK_OBJECT.with(|eof| struct_.descriptor() == eof.1)
    }
}

fn expect_ready<T>(value: MaybeBlocking<T>) -> Result<T> {
    match value {
        MaybeBlocking::Nonblocking(value) => Ok(value),
        MaybeBlocking::WouldBlock => {
            stop!(Io => "the port has nothing ready and this read would block")
        }
    }
}

/// Reads a single byte from an input port.
///
/// (read-byte [port]) -> byte?
///
/// * port : input-port? = (current-input-port)
#[function(name = "#%read-byte")]
pub fn read_byte(port: &SteelPort) -> Result<SteelVal> {
    match port.read_byte()? {
        MaybeBlocking::Nonblocking(b) => {
            Ok(b.map(|b| SteelVal::IntV(b.into())).unwrap_or_else(eof))
        }
        MaybeBlocking::WouldBlock => Ok(would_block_object()),
    }
}

/// Reads bytes from an input port.
///
/// (read-bytes amt [port]) -> bytes?
///
/// * amt : (and positive? int?)
/// * port : input-port? = (current-input-port)
#[function(name = "#%read-bytes", args(Number, Any))]
pub fn read_bytes(amt: usize, port: &SteelPort) -> Result<SteelVal> {
    let bytes = port.read_bytes(amt)?;

    match bytes {
        MaybeBlocking::Nonblocking(b) => {
            if b.is_empty() {
                Ok(eof_object())
            } else {
                Ok(SteelVal::ByteVector(SteelByteVector::new(b)))
            }
        }
        MaybeBlocking::WouldBlock => Ok(would_block_object()),
    }
}

#[function(name = "#%read-bytes!", args(ByteVector, Any, Number, Number))]
pub fn read_bytes_into(
    buf: &SteelByteVector,
    port: &SteelPort,
    start: usize,
    end: usize,
) -> Result<SteelVal> {
    let mut guard = buf.vec.write();
    let Some(slice) = guard.get_mut(start..end) else {
        stop!(ContractViolation => "start and end indices are not valid for the provided buffer");
    };

    let res = port.read_bytes_into_buf(slice)?;
    match res {
        MaybeBlocking::Nonblocking(0) => Ok(eof_object()),
        MaybeBlocking::Nonblocking(amt) => Ok(SteelVal::IntV(amt as _)),
        MaybeBlocking::WouldBlock => Ok(would_block_object()),
    }
}

/// Writes a single byte to an output port.
///
/// (write-byte b [port])
///
/// * b : byte?
/// * port : output-port? = (current-output-port)
#[function(name = "#%write-byte", returns = Void, args(Int, Any))]
pub fn write_byte(byte: u8, port: &SteelPort) -> Result<SteelVal> {
    port.write(&[byte])?;

    Ok(SteelVal::Void)
}

/// Writes the bytes of `buf` from `start` up to `end` into an output port, and
/// returns how many bytes were written.
///
/// (write-bytes buf [port start end]) -> int?
///
/// * buf : bytes?
/// * port : output-port? = (current-output-port)
/// * start : int? = 0
/// * end : int? = (bytes-length buf)
#[function(name = "#%write-bytes", returns = Int, args(ByteVector, Any, rest = Int))]
pub fn write_bytes(
    bytes: &SteelByteVector,
    port: &SteelPort,
    mut rest: RestArgsIter<'_, isize>,
) -> Result<SteelVal> {
    let guard = bytes.vec.read();
    let length = guard.len();

    let mut index = |default: usize| -> Result<usize> {
        match rest.next().transpose()? {
            None => Ok(default),
            Some(i) => usize::try_from(i).map_err(|_| {
                crate::SteelErr::new(
                    crate::rerrs::ErrorKind::ContractViolation,
                    format!("write-bytes expects a non-negative index, found {}", i),
                )
            }),
        }
    };

    let start = index(0)?;
    let end = index(length)?;

    if let Some(extra) = rest.next() {
        stop!(ArityMismatch => "write-bytes expects at most 4 arguments, got an additional argument {}", extra?)
    }

    if start > length {
        stop!(ContractViolation => "write-bytes: starting index {} is out of range for a bytevector of {} bytes", start, length)
    }

    if end < start || end > length {
        stop!(ContractViolation => "write-bytes: ending index {} is out of range [{}, {}] for a bytevector of {} bytes", end, start, length, length)
    }

    port.write(&guard[start..end])?;

    Ok(SteelVal::IntV((end - start) as isize))
}

/// Peeks the next byte from an input port.
///
/// (peek-byte [port]) -> byte?
///
/// * port : input-port? = (current-input-port)
#[function(name = "#%peek-byte")]
pub fn peek_byte(port: &SteelPort) -> Result<SteelVal> {
    match port.peek_byte()? {
        MaybeBlocking::Nonblocking(b) => {
            Ok(b.map(|b| SteelVal::IntV(b.into())).unwrap_or_else(eof))
        }
        MaybeBlocking::WouldBlock => Ok(would_block_object()),
    }
}

/// Reads the next character from an input port.
///
/// (read-char [port]) -> char?
///
/// * port : input-port? = (current-input-port)
#[function(name = "#%read-char")]
pub fn read_char(port: &SteelPort) -> Result<SteelVal> {
    match port.read_char()? {
        MaybeBlocking::Nonblocking(c) => Ok(c.map(SteelVal::CharV).unwrap_or_else(eof)),
        MaybeBlocking::WouldBlock => Ok(would_block_object()),
    }
}

pub fn read_char_single(port: SteelVal) -> Result<SteelVal> {
    if let SteelVal::PortV(port) = port {
        match port.read_char()? {
            MaybeBlocking::Nonblocking(c) => Ok(c.map(SteelVal::CharV).unwrap_or_else(eof)),
            MaybeBlocking::WouldBlock => Ok(would_block_object()),
        }
    } else {
        stop!(TypeMismatch => "...")
    }
}

// Can we assume there isn't a check here? Just skip the port itself?
pub fn read_char_single_ref(port: &SteelVal) -> Result<SteelVal> {
    if let SteelVal::PortV(port) = port {
        match port.read_char()? {
            MaybeBlocking::Nonblocking(c) => Ok(c.map(SteelVal::CharV).unwrap_or_else(eof)),
            MaybeBlocking::WouldBlock => Ok(would_block_object()),
        }
    } else {
        stop!(TypeMismatch => "...")
    }
}

/// Peeks the next character from an input port.
///
/// (peek-char [port]) -> char?
///
/// * port : input-port? = (current-input-port)
#[function(name = "#%peek-char")]
pub fn peek_char(port: &SteelPort) -> Result<SteelVal> {
    match port.peek_char()? {
        MaybeBlocking::Nonblocking(c) => Ok(c.map(SteelVal::CharV).unwrap_or_else(eof)),
        MaybeBlocking::WouldBlock => Ok(would_block_object()),
    }
}

pub fn eof() -> SteelVal {
    #[cfg(feature = "sync")]
    {
        EOF_OBJECT.0.clone()
    }

    #[cfg(not(feature = "sync"))]
    {
        EOF_OBJECT.with(|eof| eof.0.clone())
    }
}

#[cfg(test)]
mod would_block_tests {
    use super::*;
    use crate::gc::Gc;
    use crate::rvals::SteelByteVector;
    use std::io;
    use std::io::{BufReader, Read, Write};
    use std::net::{TcpListener, TcpStream};
    use std::time::Duration;

    struct NothingReady;

    impl Read for NothingReady {
        fn read(&mut self, _: &mut [u8]) -> io::Result<usize> {
            Err(io::Error::new(io::ErrorKind::WouldBlock, "nothing ready"))
        }
    }

    struct RanOutOfTime;

    impl Read for RanOutOfTime {
        fn read(&mut self, _: &mut [u8]) -> io::Result<usize> {
            Err(io::Error::new(io::ErrorKind::TimedOut, "timed out"))
        }
    }

    fn port_over(reader: Box<dyn Read + Send + Sync>) -> SteelPort {
        SteelPort {
            port: crate::values::port::PortCell::new(SteelPortRepr::DynReader(
                Peekable::with_deadline(BufReader::new(reader)),
            )),
        }
    }

    fn blocked_port() -> SteelPort {
        port_over(Box::new(NothingReady))
    }

    fn timed_out_port() -> SteelPort {
        port_over(Box::new(RanOutOfTime))
    }

    // Return the client too - dropping it would close the connection
    fn connected() -> (TcpStream, TcpStream) {
        let listener = TcpListener::bind("127.0.0.1:0").unwrap();
        let client = TcpStream::connect(listener.local_addr().unwrap()).unwrap();
        let (server, _) = listener.accept().unwrap();

        (server, client)
    }

    fn tcp_port(server: TcpStream) -> SteelPort {
        SteelPort {
            port: crate::values::port::PortCell::new(SteelPortRepr::TcpStream(
                Peekable::with_deadline(server),
            )),
        }
    }

    fn blocked_tcp_port() -> (SteelPort, TcpStream) {
        let (server, client) = connected();
        server.set_nonblocking(true).unwrap();

        (tcp_port(server), client)
    }

    fn timed_out_tcp_port(ms: u64) -> (SteelPort, TcpStream) {
        let (server, client) = connected();
        server
            .set_read_timeout(Some(Duration::from_millis(ms)))
            .unwrap();

        (tcp_port(server), client)
    }

    #[test]
    fn every_read_reports_a_block() {
        let buf = SteelByteVector::new(vec![0; 4]);

        let reads: Vec<SteelVal> = vec![
            read_byte(&blocked_port()).unwrap(),
            read_bytes(4, &blocked_port()).unwrap(),
            read_bytes_into(&buf, &blocked_port(), 0, 4).unwrap(),
            read_line_ready(&blocked_port()).unwrap(),
            read_port_to_string_ready(&blocked_port()).unwrap(),
            read_port_to_bytes_ready(&blocked_port()).unwrap(),
        ];

        for value in reads {
            assert!(would_block_objectp(&value));
        }
    }

    #[test]
    fn waiting_reads_return_the_same_error() {
        let errors: Vec<String> = vec![
            read_line(&blocked_port()).unwrap_err(),
            read_line_from_port(&blocked_port()).unwrap_err(),
            read_port_to_string(&blocked_port()).unwrap_err(),
            read_port_to_bytes(&blocked_port()).unwrap_err(),
        ]
        .into_iter()
        .map(|err| err.message().to_string())
        .collect();

        for message in &errors {
            assert_eq!(message, &errors[0]);
        }
    }

    #[test]
    fn waiting_read_errors_on_any_port() {
        let (tcp, _client) = blocked_tcp_port();

        assert_eq!(
            read_line(&tcp).unwrap_err().message(),
            read_line(&blocked_port()).unwrap_err().message()
        );
    }

    #[test]
    fn timeout_reports_alike_on_any_os() {
        assert!(would_block_objectp(
            &read_line_ready(&timed_out_port()).unwrap()
        ));

        assert_eq!(
            read_line(&timed_out_port()).unwrap_err().message(),
            read_line(&blocked_port()).unwrap_err().message()
        );

        let reads: Vec<SteelVal> = vec![
            read_byte(&timed_out_port()).unwrap(),
            read_bytes(4, &timed_out_port()).unwrap(),
            read_port_to_string_ready(&timed_out_port()).unwrap(),
            read_port_to_bytes_ready(&timed_out_port()).unwrap(),
        ];

        for value in reads {
            assert!(would_block_objectp(&value));
        }
    }

    #[test]
    fn timeout_reports_as_a_block() {
        let (timed_out, _client) = timed_out_tcp_port(50);

        assert!(would_block_objectp(&read_line_ready(&timed_out).unwrap()));

        let (timed_out, _client) = timed_out_tcp_port(50);
        let (non_blocking, _other) = blocked_tcp_port();

        assert_eq!(
            read_line(&timed_out).unwrap_err().message(),
            read_line(&non_blocking).unwrap_err().message()
        );
    }

    #[test]
    fn timeout_keeps_what_arrived() {
        let (timed_out, mut client) = timed_out_tcp_port(500);

        client.write_all(b"ab").unwrap();
        client.flush().unwrap();

        let value = read_bytes(4, &timed_out).unwrap();

        assert_eq!(
            value,
            SteelVal::ByteVector(SteelByteVector::new(b"ab".to_vec()))
        );
    }
}

// --- Ports made from Steel procedures (`make-input-port`, `make-output-port` in ports.scm) ---

fn custom_of<'a>(port: &'a SteelPort, who: &str) -> Result<&'a crate::values::port::CustomPort> {
    match &port.port.custom {
        Some(custom) => Ok(custom),
        None => {
            stop!(TypeMismatch => "{}: expected a port made by make-input-port or make-output-port, found: {}", who, port)
        }
    }
}

/// An input port reading what `#%custom-port-feed!` gives it; reads with nothing fed return
/// the would-block object, for the Steel side to call `read-in`.
#[function(name = "#%make-custom-input-port")]
pub fn make_custom_input_port(name: SteelVal, read_in: SteelVal, close: SteelVal) -> SteelVal {
    use crate::values::port::{CustomPort, Fed, FedReader, PortCell};
    let fed: Arc<Mutex<Fed>> = Default::default();
    let reader: Box<dyn Read + Send + Sync> = Box::new(FedReader(fed.clone()));
    let repr = SteelPortRepr::DynReader(Peekable::new(BufReader::new(reader)));
    SteelVal::PortV(SteelPort {
        port: PortCell::custom(
            repr,
            CustomPort {
                name,
                procedure: read_in,
                close,
                fed: Some(fed),
                written: None,
                closed: Default::default(),
            },
        ),
    })
}

/// An output port whose writes collect for `#%custom-port-take-written`.
#[function(name = "#%make-custom-output-port")]
pub fn make_custom_output_port(name: SteelVal, write_out: SteelVal, close: SteelVal) -> SteelVal {
    use crate::values::port::{CustomPort, PortCell, WrittenBuffer};
    let written: Arc<Mutex<Vec<u8>>> = Default::default();
    let writer: Arc<Mutex<dyn Write + Send + Sync>> =
        Arc::new(Mutex::new(WrittenBuffer(written.clone())));
    SteelVal::PortV(SteelPort {
        port: PortCell::custom(
            SteelPortRepr::DynWriter(writer),
            CustomPort {
                name,
                procedure: write_out,
                close,
                fed: None,
                written: Some(written),
                closed: Default::default(),
            },
        ),
    })
}

/// Whether `value` is a port made by `make-input-port` or `make-output-port`.
#[function(name = "#%custom-port?", args(Any), raises = Never)]
pub fn is_custom_port(value: &SteelVal) -> bool {
    matches!(value, SteelVal::PortV(port) if port.port.custom.is_some())
}

/// The port's `read-in` or `write-out`.
#[function(name = "#%custom-port-procedure")]
pub fn custom_port_procedure(port: &SteelPort) -> Result<SteelVal> {
    Ok(custom_of(port, "#%custom-port-procedure")?
        .procedure
        .clone())
}

/// For `who` (`close-port`, `close-input-port` or `close-output-port`), the first time, the
/// port's `close` (or `#t` if it has none); `#f` after, since the port is closed already. An
/// error, before anything is closed, if the port goes the wrong way for `who`.
#[function(name = "#%custom-port-close!")]
pub fn custom_port_close(port: &SteelPort, who: &SteelString) -> Result<SteelVal> {
    let custom = custom_of(port, "#%custom-port-close!")?;
    let input = custom.fed.is_some();
    match (who.as_str(), input) {
        ("close-input-port", false) => {
            stop!(TypeMismatch => "close-input-port: expected an input port, found: {}", port)
        }
        ("close-output-port", true) => {
            stop!(TypeMismatch => "close-output-port: expected an output port, found: {}", port)
        }
        _ => {}
    }
    if custom
        .closed
        .swap(true, core::sync::atomic::Ordering::AcqRel)
    {
        Ok(SteelVal::BoolV(false))
    } else if custom.close == SteelVal::BoolV(false) {
        Ok(SteelVal::BoolV(true))
    } else {
        Ok(custom.close.clone())
    }
}

/// Gives an input port the first `amount` bytes of `bytes` to read, or with an eof object,
/// an end of file for the next read.
#[function(name = "#%custom-port-feed!", returns = Void)]
pub fn custom_port_feed(
    port: &SteelPort,
    bytes: &SteelByteVector,
    amount: &SteelVal,
) -> Result<SteelVal> {
    let custom = custom_of(port, "#%custom-port-feed!")?;
    let Some(fed) = &custom.fed else {
        stop!(TypeMismatch => "#%custom-port-feed!: expected an input port, found: {}", port);
    };
    let mut fed = fed.lock().unwrap();
    match amount {
        SteelVal::IntV(n) if *n >= 0 => {
            let bytes = bytes.vec.read();
            let Some(slice) = bytes.get(..*n as usize) else {
                stop!(ContractViolation => "read-in: returned {}, more than the {} bytes it was given", n, bytes.len());
            };
            fed.bytes.extend(slice.iter().copied());
        }
        other if eof_objectp(other) => fed.eof = true,
        other => {
            stop!(TypeMismatch => "#%custom-port-feed!: expected a count or eof, found: {}", other)
        }
    }
    Ok(SteelVal::Void)
}

/// Takes what's been written to an output port since the last time, as a byte vector.
#[function(name = "#%custom-port-take-written")]
pub fn custom_port_take_written(port: &SteelPort) -> Result<SteelVal> {
    let custom = custom_of(port, "#%custom-port-take-written")?;
    // An input port has written nothing
    let Some(written) = &custom.written else {
        return Ok(SteelVal::ByteVector(SteelByteVector::new(Vec::new())));
    };
    let bytes = core::mem::take(&mut *written.lock().unwrap());
    Ok(SteelVal::ByteVector(SteelByteVector::new(bytes)))
}
