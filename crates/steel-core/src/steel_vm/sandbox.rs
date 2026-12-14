//! What an engine's code can reach outside it, by the capabilities it's given.
//!
//! Each builtin module has a policy here, which says what of it needs which capability.
//! An engine without a capability has, in place of each name that needs it, a function
//! that raises, or one that stays inside the engine (`Change`). Every engine has the same
//! names in the same order, whatever its capabilities, so one boot image serves them all.
//!
//! A module allowed by name (`Only`) keeps any name added to it later out of engines
//! without every capability, until someone looks at it. A module with no policy fails
//! `every_builtin_module_has_a_policy`; one let in whole has its names in
//! `tests/sandbox_allowed.txt`.
//!
//! Many `#%` names are hooks the stdlib and the expansions of its macros call, so they
//! have to stay.

use crate::rvals::{Result, SteelVal};
use crate::steel_vm::builtin::BuiltInModule;
use crate::steel_vm::engine::Engine;

/// What an engine's code can reach outside the engine. `Capabilities::ALL` is an engine
/// like `Engine::new` makes, `Capabilities::NONE` one like `Engine::new_sandboxed` makes.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub struct Capabilities(u16);

impl Capabilities {
    pub const NONE: Self = Self(0);
    /// The file system: reading and writing files, loading and requiring them
    pub const FILES: Self = Self(1);
    /// Running processes, git included
    pub const PROCESSES: Self = Self(1 << 1);
    /// TCP, HTTP and polling sockets
    pub const NETWORK: Self = Self(1 << 2);
    /// What the host is: environment variables, the command line, its OS and
    /// architecture, how many cores it has, and its terminal
    pub const ENVIRONMENT: Self = Self(1 << 3);
    /// The host's stdin and stdout, and what prints to them directly
    pub const HOST_IO: Self = Self(1 << 4);
    /// Loading and building dylibs, and the FFI
    pub const DYLIBS: Self = Self(1 << 5);
    /// Making and running other engines
    pub const ENGINES: Self = Self(1 << 6);
    /// What every engine in the process shares, or what trusts what it's given: builtin
    /// module tables, the memory profiler, the jit, raw bytecode and heap addresses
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

/// What an engine without a name's capability has in its place
#[derive(Clone, Copy)]
pub(crate) enum Change {
    /// A function that raises
    Deny,
    /// This, which stays inside the engine
    Replace(Native),
}

use Change::*;

/// A name, the capability it needs, and what's in its place without it
pub(crate) type Needs = (&'static str, Capabilities, Change);

/// What of one builtin module needs which capability
pub(crate) enum Policy {
    /// Every name, but these
    All(&'static [Needs]),
    /// These names, and those in the list after, which need a capability. Any other name
    /// needs every capability.
    Only(&'static [&'static str], &'static [Needs]),
    /// Every name needs the capability
    Whole(Capabilities, Change),
    /// Made of other builtin modules, each as its own policy has it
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
        // A read of the host's stdin can't be interrupted
        "steel/io" => All(&[
            ("read-to-string", C::HOST_IO, Replace(no_input_line)),
            ("stdout-simple-displayln", C::HOST_IO, Replace(no_output_line)),
        ]),
        // `help` renders markdown to the host's stdout
        "#%private/steel/primitives" => All(&[
            ("#%module-add", C::INTERNALS, Deny),
            ("#%module-add-doc", C::INTERNALS, Deny),
            ("%string->render-markdown", C::HOST_IO, Replace(no_output_line)),
        ]),
        "steel/threads" => All(&[("thread/available-parallelism", C::ENVIRONMENT, Replace(one_core))]),
        "steel/meta" => Only(META, META_NEEDS),
        // Without the host's stdin and stdout, ports that are empty and that discard. A
        // host that wants the output sets `current-output-port` to a port of its own.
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
        // The profiler is process wide, so it would show what other engines allocate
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
    // What an engine with `capabilities` has in place of `name`, `None` when it has it
    pub(crate) fn change(&self, name: &str, capabilities: Capabilities) -> Option<(Capabilities, Change)> {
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

// What every engine has of `steel/meta`. The rest is in `META_NEEDS`, or new.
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

// What every engine has of `steel/ports`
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

// What else `steel/meta` has, by what it needs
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
        // Its bytes can be any bytecode
        ("bytes->serialized", C::INTERNALS, Deny),
        // Trusts the bytecode it's given
        ("#%jit-compile", C::INTERNALS, Deny),
        ("#%jit-compile-2", C::INTERNALS, Deny),
        ("#%jit-drain", C::INTERNALS, Deny),
        // Runs code on a copy of the thread
        ("#%closure->boxed-function", C::INTERNALS, Deny),
        // Stops every thread
        ("#%snapshot-stacks", C::INTERNALS, Deny),
        ("memory-address", C::INTERNALS, Deny),
    ]
};

// In place of a name an engine doesn't have the capability for
fn denied(needed: Capabilities) -> Native {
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

// In place of the host's stdin, a port that is already at its end
fn no_input(_: &[SteelVal]) -> Result<SteelVal> {
    Ok(SteelVal::PortV(crate::values::port::SteelPort::new_input_port_string(String::new())))
}

fn no_input_line(_: &[SteelVal]) -> Result<SteelVal> {
    Ok(SteelVal::StringV("".into()))
}

// What's written to it goes nowhere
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

/// `module` as an engine with `capabilities` has it, `None` when it has all of it: a copy
/// with what it can't use put in place, so its names stay in the same order
pub(crate) fn restricted(module: &BuiltInModule, capabilities: Capabilities) -> Option<BuiltInModule> {
    let policy = policy(&module.name())?;
    if let Policy::Parts = policy {
        let parts = crate::steel_vm::primitives::builtin_modules();
        let restricted: Vec<_> = parts.iter().map(|part| restricted(part, capabilities)).collect();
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
        .filter_map(|name| policy.change(&name, capabilities).map(|change| (name, change)))
        .collect();
    if changes.is_empty() {
        return None;
    }
    let mut copy = module.copied();
    for (name, (needed, change)) in changes {
        let value = match change {
            Deny => denied(needed),
            Replace(replacement) => replacement,
        };
        copy.replace_value(&name, SteelVal::FuncV(value));
    }
    Some(copy)
}

/// Puts in `engine`'s builtin modules, and the globals they gave it, what an engine with
/// `capabilities` has, before code runs that reads them
pub(crate) fn restrict(engine: &mut Engine, capabilities: Capabilities) {
    if capabilities == Capabilities::ALL {
        return;
    }
    let modules: Vec<BuiltInModule> = engine.builtin_modules().inner().values().cloned().collect();
    for module in modules {
        let Some(restricted) = restricted(&module, capabilities) else {
            continue;
        };
        // Its values are globals too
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
