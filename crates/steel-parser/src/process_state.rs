//! Process-wide values (statics with interior mutability, thread-locals) and
//! what a boot image does about each. An image made in one process is read in
//! another, so state that compiling the stdlib changes has to be saved with it;
//! anything else needs a reason it doesn't.
//!
//! Every such value is declared with `process_state!`, which says its kind:
//!
//! ```ignore
//! process_state! {
//!     #[state(Runtime)]
//!     static NURSERY: AtomicUsize = AtomicUsize::new(0);
//!
//!     #[state(Cache)]
//!     thread_local! {
//!         static MEMO: RefCell<Memo> = RefCell::new(Memo::default());
//!     }
//! }
//! ```
//!
//! Values the runtime acts on (`Saved`, `PerCompile`, `Cache`) also get an
//! [`Entry`] at `NAME::STATE`, which goes in the file's `PROCESS_STATE` list.
//! Those lists are joined in `entries()` (here for this crate, and in
//! steel-core for both). A value declared where that list can't name it (in a
//! function or a nested module) is marked `local` and has no entry.
//! steel-core's census test checks that every static is declared this way and
//! every entry is listed.
//!
//! Most state that matters is gathered into structs rather than declared one
//! static at a time: a compile's in steel-core's `CompileSession` (one
//! thread-local), saved state in `ProcessTables` here and in steel-core, which
//! the boot image saves field by field. Their fields are reached through
//! handles of the names the statics had (`Shared` here).

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Kind {
    /// Written into the image and restored when it's read (`SavedProcess`, the
    /// expander state, the source table)
    Saved,
    /// Interns what's saved: the image holds the values, interned again on load
    ByValue,
    /// Reset by each compile, or only set while one runs
    PerCompile,
    /// Remembers results of a function of its key; a fresh process recomputes them
    Cache,
    /// Made again in every process or engine: images, builtin modules, struct
    /// types (made by running code, which a replay runs again)
    Remade,
    /// The same in every process once made
    Constant,
    /// Settings, the host's registrations, debugging and tests
    Host,
    /// Values, the heap, threads, ports, the jit: not changed by compiling
    Runtime,
}

/// A field of a static struct of process state, reached through the name the
/// static it replaced had (`SYNTAX_OBJECT_ID.fetch_add(..)`)
pub struct Shared<T: 'static>(pub fn() -> &'static T);

impl<T> core::ops::Deref for Shared<T> {
    type Target = T;

    fn deref(&self) -> &T {
        (self.0)()
    }
}

pub struct Entry {
    pub name: &'static str,
    /// The static's full path, unique in the process
    pub path: &'static str,
    pub file: &'static str,
    pub kind: Kind,
}

static LISTS: &[&[&Entry]] = &[
    crate::process_tables::PROCESS_STATE,
    crate::scopes::PROCESS_STATE,
    #[cfg(feature = "std")]
    crate::tables::PROCESS_STATE,
];

/// This crate's entries
pub fn entries() -> impl Iterator<Item = &'static Entry> {
    LISTS.iter().flat_map(|list| list.iter().copied())
}

#[macro_export]
macro_rules! process_state {
    () => {};

    (
        #[state($kind:ident $(, $flag:ident)*)]
        $(#[$attr:meta])*
        $(std::)?thread_local! {
            $(#[$inner:meta])*
            $vis:vis static $name:ident : $ty:ty = $($init:tt)*
        }
        $($rest:tt)*
    ) => {
        $(#[$attr])*
        ::std::thread_local! {
            $(#[$inner])*
            $vis static $name: $ty = $($init)*
        }
        $crate::__process_state_entry!($kind [$($flag)*] [$(#[$attr])* $(#[$inner])*] $vis $name);
        $crate::process_state!($($rest)*);
    };

    (
        #[state($kind:ident $(, $flag:ident)*)]
        $(#[$attr:meta])*
        $vis:vis static $name:ident : $ty:ty = $init:expr;
        $($rest:tt)*
    ) => {
        $(#[$attr])*
        $vis static $name: $ty = $init;
        $crate::__process_state_entry!($kind [$($flag)*] [$(#[$attr])*] $vis $name);
        $crate::process_state!($($rest)*);
    };
}

#[doc(hidden)]
#[macro_export]
macro_rules! __process_state_entry {
    ($kind:ident [local] [$($attr:tt)*] $vis:vis $name:ident) => {
        const _: $crate::process_state::Kind = $crate::process_state::Kind::$kind;
    };
    (Saved [] [$($attr:tt)*] $vis:vis $name:ident) => {
        $crate::__process_state_entry!(@mod Saved [$($attr)*] $vis $name);
    };
    (PerCompile [] [$($attr:tt)*] $vis:vis $name:ident) => {
        $crate::__process_state_entry!(@mod PerCompile [$($attr)*] $vis $name);
    };
    (Cache [] [$($attr:tt)*] $vis:vis $name:ident) => {
        $crate::__process_state_entry!(@mod Cache [$($attr)*] $vis $name);
    };
    ($kind:ident [] [$($attr:tt)*] $vis:vis $name:ident) => {
        const _: $crate::process_state::Kind = $crate::process_state::Kind::$kind;
    };
    (@mod $kind:ident [$($attr:tt)*] $vis:vis $name:ident) => {
        $($attr)*
        #[doc(hidden)]
        #[allow(non_snake_case, dead_code)]
        $vis mod $name {
            pub static STATE: $crate::process_state::Entry = $crate::process_state::Entry {
                name: stringify!($name),
                path: module_path!(),
                file: file!(),
                kind: $crate::process_state::Kind::$kind,
            };

            // Not in a function: the file's list has to be able to name it
            fn declared_in_the_module() {
                let _ = &super::$name;
            }
        }
    };
}
