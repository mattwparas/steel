use crate::rvals::{Result, SteelVal};
use crate::steel_vm::builtin::BuiltInModule;
use crate::steel_vm::engine::Engine;

/// What an engine's code can reach outside the engine. `Engine::new` has `ALL`,
/// `Engine::new_sandboxed` has `NONE`.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub struct Capabilities(u16);

impl Capabilities {
    pub const NONE: Self = Self(0);
    /// Reading, writing, loading and requiring files
    pub const FILES: Self = Self(1);
    /// Running processes, including git
    pub const PROCESSES: Self = Self(1 << 1);
    /// TCP, HTTP and polling sockets
    pub const NETWORK: Self = Self(1 << 2);
    /// Environment variables, the command line, and the host's OS, architecture,
    /// core count and terminal
    pub const ENVIRONMENT: Self = Self(1 << 3);
    /// The host's stdin and stdout
    pub const HOST_IO: Self = Self(1 << 4);
    /// Loading and building dylibs, and the FFI
    pub const DYLIBS: Self = Self(1 << 5);
    /// Making and running other engines
    pub const ENGINES: Self = Self(1 << 6);
    /// Process-wide state and functions that trust their input, like the jit, raw
    /// bytecode, builtin module tables and the memory profiler
    pub const INTERNALS: Self = Self(1 << 7);
    pub const ALL: Self = Self((1 << 8) - 1);

    pub const fn contains(self, other: Self) -> bool {
        self.0 & other.0 == other.0
    }

    pub const fn with(self, other: Self) -> Self {
        Self(self.0 | other.0)
    }

    pub const fn without(self, other: Self) -> Self {
        Self(self.0 & !other.0)
    }

    pub(crate) const fn bits(self) -> u16 {
        self.0
    }

    pub(crate) const fn from_bits(bits: u16) -> Self {
        Self(bits & Self::ALL.0)
    }
}

impl core::ops::BitOr for Capabilities {
    type Output = Self;

    fn bitor(self, other: Self) -> Self {
        self.with(other)
    }
}

type Native = fn(&[SteelVal]) -> Result<SteelVal>;

// What an engine without the capability a name needs gets instead
#[derive(Clone, Copy)]
pub(crate) enum Change {
    Deny,
    Replace(Native),
}

use Change::*;

pub(crate) type Needs = (&'static str, Capabilities, Change);

pub(crate) enum Policy {
    All(&'static [Needs]),
    // Names not in either list need every capability, so new ones stay out of sandboxes
    Only(&'static [&'static str], &'static [Needs]),
    Whole(Capabilities, Change),
    // steel/base, made of the other modules
    Parts,
}

pub(crate) fn policy(module: &str) -> Option<Policy> {
    use Capabilities as C;
    use Policy::*;
    Some(match module {
        "steel/hash" | "steel/sets" | "steel/lists" | "steel/strings" | "steel/vectors"
        | "steel/immutable-vectors" | "steel/bytevectors" | "steel/streams" | "steel/identity"
        | "steel/numbers" | "steel/equality" | "steel/ord" | "steel/transducers"
        | "steel/symbols" | "steel/json" | "steel/constants"
        | "steel/core/result" | "steel/core/option" | "steel/core/types"
        | "steel/time" | "steel/random" | "steel/hashes" | "#%private/steel/mvector"
        | "#%private/steel/reader" => All(&[]),
        "#%private/steel/text" => All(&[
            ("terminal-columns", C::ENVIRONMENT, Replace(no_terminal)),
            ("stdout-terminal?", C::ENVIRONMENT, Replace(no_terminal)),
        ]),
        "steel/syntax" => All(&[("#%debug-syntax->exprkind", C::HOST_IO, Deny)]),
        "steel/io" => All(&[
            ("read-to-string", C::HOST_IO, Replace(no_input_line)),
            ("stdout-simple-displayln", C::HOST_IO, Replace(no_output_line)),
        ]),
        "#%private/steel/primitives" => All(&[
            ("#%module-add", C::INTERNALS, Deny),
            ("#%module-add-doc", C::INTERNALS, Deny),
            ("%string->render-markdown", C::HOST_IO, Replace(no_output_line)),
        ]),
        "steel/threads" => All(&[("thread/available-parallelism", C::ENVIRONMENT, Replace(one_core))]),
        "steel/meta" => Only(META, META_NEEDS),
        // A host that wants the output sets `current-output-port` to its own port
        "steel/ports" => Only(
            PORTS,
            &[
                ("stdin", C::HOST_IO, Replace(no_input)),
                ("#%default-input-port", C::HOST_IO, Replace(no_input)),
                ("stdout", C::HOST_IO, Replace(no_output)),
                ("#%default-output-port", C::HOST_IO, Replace(no_output)),
                ("#%default-error-port", C::HOST_IO, Replace(no_output)),
                ("open-input-file", C::FILES, Deny),
                ("open-output-file", C::FILES, Deny),
                ("open-input-output-file", C::FILES, Deny),
            ],
        ),
        // The profiler is process wide and would show what other engines allocate
        "steel/memory" => Only(
            &["memory-usage", "memory-report", "heap-snapshot", "heap-path"],
            &[
                ("memory-profile", C::INTERNALS, Deny),
                ("memory-profile-era!", C::INTERNALS, Deny),
                ("memory-profile-sites", C::INTERNALS, Deny),
                ("memory-profile-start!", C::INTERNALS, Deny),
                ("memory-profile-stop!", C::INTERNALS, Deny),
            ],
        ),
        "steel/filesystem" => Whole(C::FILES, Deny),
        "steel/process" | "steel/git" => Whole(C::PROCESSES, Deny),
        "steel/tcp" | "steel/http" | "steel/polling" => Whole(C::NETWORK, Deny),
        "steel/ffi" => Whole(C::DYLIBS, Deny),
        "steel/base" => Parts,
        _ => return None,
    })
}

impl Policy {
    pub(crate) fn change_for(&self, name: &str, capabilities: Capabilities) -> Option<(Capabilities, Change)> {
        let needs = |needs: &[Needs]| {
            needs
                .iter()
                .find(|(needing, _, _)| *needing == name)
                .map(|(_, needed, change)| (*needed, *change))
        };
        let needed = match self {
            Policy::All(listed) => needs(listed),
            Policy::Only(names, listed) => needs(listed)
                .or((!names.contains(&name)).then_some((Capabilities::ALL, Deny))),
            Policy::Whole(needed, change) => Some((*needed, *change)),
            Policy::Parts => None,
        };
        needed.filter(|(needed, _)| !capabilities.contains(*needed))
    }
}

const META: &[&str] = &[
    "active-object-count", "arity?", "arity-object->list", "assert!", "attach-contract-struct!",
    "#%black-box", "block-on", "#%box", "box", "box-strong",
    "call/cc", "callstack-hydrate-names", "call-with-current-continuation",
    "call-with-exception-handler", "#%check-assignable", "#%check-initialized",
    "complete!", "completer?", "completer-done?",
    "completer-future", "complete-with-error!", "current-function-span", "current-module",
    "current-module-relative", "deserialize-value",
    "Engine::raise_error", "#%environment-length", "error-object-message",
    "error-with-span", "eval", "eval!", "eval-string", "#%expand", "expand!",
    "#%expand-syntax-case", "failed-future", "feature-dylib-build?", "function-arity",
    "function-name", "#%function-ptr-table", "#%function-ptr-table-add",
    "#%function-ptr-table-get", "function-signature", "future-forward!", "future-poll",
    "future-ready?", "futures-join-all", "#%gc-collect", "get-contract-struct", "get-test-mode",
    "global-mark", "globals-since", "%#interner-memory-usage", "%iterator?",
    "#%iterator-finished", "iter-next!",
    "join!", "local-executor/block-on", "#%lookup-doc", "#%macro-case-bindings",
    "make-callstack-profiler", "make-completer", "make-struct-type", "make-weak-box",
    "make-will-executor", "#%match-syntax-case", "module->exports", "#%mstruct",
    "#%mstruct-ref", "#%mstruct-set!", "multi-arity?", "#%native-entry", "#%native-fn-ptr-doc",
    "#%native-fn-ptr-doc->string", "#%opcode-fingerprint", "path-separator",
    "platform-dll-extension!", "platform-dll-prefix!", "poll!", "#%pop-module-context",
    "#%private-cycle-collector", "#%private-cycle-collector-get",
    "#%private-cycle-collector-values", "#%push-module-context", "raise-error",
    "raise-error-with-span", "read!", "ready-future", "serialized->bytes", "serialize-value",
    "#%set-box!", "set-box!", "set-strong-box!", "set-test-mode!",
    "#%struct-fields", "struct->list", "#%struct-property-ref", "#%struct-type-key",
    "#%struct-update", "#%unbox", "unbox", "unbox-strong", "#%uninitialized",
    "value->iterator", "value->string", "weak-box-value", "will-execute", "will-register",
];

const PORTS: &[&str] = &[
    "#%close-input-port", "#%close-output-port", "#%close-port", "#%custom-port?",
    "#%custom-port-close!", "#%custom-port-feed!", "#%custom-port-procedure",
    "#%custom-port-take-written", "eof-object", "#%file-input-port?", "#%flush-output-port",
    "get-output-bytevector", "get-output-string", "input-port?", "#%make-custom-input-port",
    "#%make-custom-output-port", "open-input-bytevector", "open-input-string",
    "open-output-bytevector", "open-output-string", "output-port?", "#%peek-byte",
    "#%peek-char", "port-has-port-position?", "port-has-set-port-position!?", "port-position",
    "port-sync!", "port-truncate!", "#%raw-display", "#%raw-write", "#%raw-write-char",
    "#%raw-write-string", "#%read-byte", "#%read-bytes", "#%read-bytes!", "#%read-char",
    "#%read-line", "#%read-line*", "read-line-from-port", "#%read-line-limited*",
    "#%read-port-to-bytes", "#%read-port-to-bytes*", "#%read-port-to-string",
    "#%read-port-to-string*", "seek", "SEEK_CUR", "SEEK_END", "SEEK_SET", "set-port-position!",
    "#%string-input-port?", "would-block", "would-block-object?",
    "#%write-byte", "#%write-bytes", "write-line!",
];

const META_NEEDS: &[Needs] = {
    use Capabilities as C;
    &[
        ("load", C::FILES, Deny),
        ("load-expanded", C::FILES, Deny),
        ("emit-expanded", C::FILES, Deny),
        ("steel-home-location", C::FILES, Deny),
        ("env-var", C::ENVIRONMENT, Deny),
        ("maybe-get-env-var", C::ENVIRONMENT, Deny),
        ("set-env-var!", C::ENVIRONMENT, Deny),
        ("command-line", C::ENVIRONMENT, Deny),
        ("current-os!", C::ENVIRONMENT, Deny),
        ("target-arch!", C::ENVIRONMENT, Deny),
        ("breakpoint!", C::HOST_IO, Deny),
        ("debug-globals", C::HOST_IO, Deny),
        ("dump-profiler", C::HOST_IO, Deny),
        ("inspect", C::HOST_IO, Deny),
        ("#%get-dylib", C::DYLIBS, Deny),
        ("#%build-dylib", C::DYLIBS, Deny),
        ("Engine::new", C::ENGINES, Deny),
        ("Engine::clone", C::ENGINES, Deny),
        ("Engine::add-module", C::ENGINES, Deny),
        ("Engine::modules->list", C::ENGINES, Deny),
        ("run!", C::ENGINES, Deny),
        ("bytes->serialized", C::INTERNALS, Deny),
        ("#%jit-compile", C::INTERNALS, Deny),
        ("#%jit-compile-2", C::INTERNALS, Deny),
        ("#%jit-drain", C::INTERNALS, Deny),
        ("#%closure->boxed-function", C::INTERNALS, Deny),
        ("#%snapshot-stacks", C::INTERNALS, Deny),
        ("memory-address", C::INTERNALS, Deny),
    ]
};

fn denied_function(needed: Capabilities) -> Native {
    macro_rules! denied {
        ($($capability:ident => $what:literal),* $(,)?) => {
            match needed {
                $(Capabilities::$capability => {
                    fn deny(_: &[SteelVal]) -> Result<SteelVal> {
                        stop!(Generic => concat!(
                            "A sandboxed engine cannot use this function: it needs ", $what
                        ))
                    }
                    deny
                })*
                _ => {
                    fn deny(_: &[SteelVal]) -> Result<SteelVal> {
                        stop!(Generic => "A sandboxed engine cannot use this function: it reaches outside the engine")
                    }
                    deny
                }
            }
        };
    }
    denied! {
        FILES => "the file system",
        PROCESSES => "to run processes",
        NETWORK => "the network",
        ENVIRONMENT => "to know about the host",
        HOST_IO => "the host's stdin and stdout",
        DYLIBS => "dylibs",
        ENGINES => "to make engines",
        INTERNALS => "what the whole process shares",
    }
}

fn no_input(_: &[SteelVal]) -> Result<SteelVal> {
    Ok(SteelVal::PortV(crate::values::port::SteelPort::new_input_port_string(String::new())))
}

fn no_input_line(_: &[SteelVal]) -> Result<SteelVal> {
    Ok(SteelVal::StringV("".into()))
}

fn no_output(_: &[SteelVal]) -> Result<SteelVal> {
    Ok(SteelVal::PortV(crate::values::port::SteelPort::new(
        crate::values::port::SteelPortRepr::DynWriter(alloc::sync::Arc::new(
            std::sync::Mutex::new(std::io::sink()),
        )),
    )))
}

fn no_output_line(_: &[SteelVal]) -> Result<SteelVal> {
    Ok(SteelVal::Void)
}

fn one_core(_: &[SteelVal]) -> Result<SteelVal> {
    Ok(SteelVal::IntV(1))
}

fn no_terminal(_: &[SteelVal]) -> Result<SteelVal> {
    Ok(SteelVal::BoolV(false))
}

// A copy with each value the engine can't have replaced in place. Every engine keeps the
// same names in the same order, so one boot image works for all of them.
pub(crate) fn restricted_module(module: &BuiltInModule, capabilities: Capabilities) -> Option<BuiltInModule> {
    let policy = policy(&module.name())?;
    if let Policy::Parts = policy {
        let parts = crate::steel_vm::primitives::builtin_modules();
        let restricted: Vec<_> = parts.iter().map(|part| restricted_module(part, capabilities)).collect();
        if restricted.iter().all(Option::is_none) {
            return None;
        }
        return Some(crate::steel_vm::primitives::prelude_of(|name| {
            let index = parts.iter().position(|part| part.name().as_ref() == name)?;
            Some(restricted[index].clone().unwrap_or_else(|| parts[index].clone()))
        }));
    }

    let changes: Vec<_> = module
        .names()
        .into_iter()
        .filter_map(|name| policy.change_for(&name, capabilities).map(|change| (name, change)))
        .collect();
    if changes.is_empty() {
        return None;
    }
    let mut copy = module.independent_copy();
    for (name, (needed, change)) in changes {
        let value = match change {
            Deny => denied_function(needed),
            Replace(replacement) => replacement,
        };
        copy.replace_value(&name, SteelVal::FuncV(value));
    }
    Some(copy)
}

// Has to run before any code reads the builtin modules
pub(crate) fn restrict_builtin_modules(engine: &mut Engine, capabilities: Capabilities) {
    if capabilities == Capabilities::ALL {
        return;
    }
    let modules: Vec<BuiltInModule> = engine.builtin_modules().inner().values().cloned().collect();
    for module in modules {
        let Some(restricted) = restricted_module(&module, capabilities) else {
            continue;
        };
        if restricted.name().as_ref() == "#%private/steel/primitives" {
            let values: Vec<_> = restricted
                .inner_map()
                .iter()
                .map(|(name, value)| (name.clone(), value.clone()))
                .collect();
            for (name, value) in values {
                engine.update_value(&name, value);
            }
        }
        engine.replace_module(restricted);
    }
}
