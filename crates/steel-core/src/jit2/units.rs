//! What each compile made and what its code depends on, so the code can be
//! freed once nothing can run it (STEEL_JIT_CODE_GC_PLAN.md, phases 2 and 3).
//! A unit holds the references its code bakes in, which used to be leaked.

use std::any::Any;
use std::cell::RefCell;
use std::collections::{HashMap, HashSet};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Arc, Mutex};

use crate::core::instructions::DenseInstruction;
use crate::gc::Gc;
use crate::jit2::cgen::JitFnPointer;
use crate::steel_vm::vm::InstructionPointer;
use crate::values::functions::{body_key, ByteCodeLambda};

/// A reference compiled code depends on, kept by its unit
pub(crate) struct Held(Box<dyn Any>);

// Only dropped with its unit. Under biased counting a drop on another thread
// is queued for the owner.
unsafe impl Send for Held {}

/// A unit's held references. Shared, since a background compile's are taken
/// later, on the thread that queued it.
pub(crate) type HeldValues = Arc<Mutex<Vec<Held>>>;

/// Memory the arena handed a compile
#[derive(Clone, Copy, Debug)]
pub(crate) struct Segment {
    pub(crate) start: usize,
    pub(crate) len: usize,
}

/// A body, told from a later one at the same address by its serial
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub(crate) struct BodyId {
    pub(crate) key: usize,
    pub(crate) serial: u64,
}

/// One compile: the functions it defined, the memory they are in, and what
/// they depend on
#[derive(Default)]
pub(crate) struct CodeUnit {
    /// The jit that compiled it (`JIT::id`)
    pub(crate) jit: u64,
    pub(crate) names: Vec<String>,
    /// The function id and environment compiled (`jit_name`)
    pub(crate) id: (u32, u64),
    /// The bodies of the functions whose entry is in this code: the one
    /// compiled, and any other given its entry
    pub(crate) bodies: Vec<BodyId>,
    /// The entry point handed out
    pub(crate) entry: Option<usize>,
    pub(crate) held: HeldValues,
    /// Functions of other units the code calls directly
    pub(crate) callees: Vec<String>,
    pub(crate) segments: Vec<Segment>,
    // The body compiled, before it was known whether it was registered
    compiled: usize,
}

impl CodeUnit {
    fn is_empty(&self) -> bool {
        self.names.is_empty()
            && self.segments.is_empty()
            && self.held.lock().unwrap_or_else(|e| e.into_inner()).is_empty()
    }

    /// The functions its code bakes in
    pub(crate) fn for_each_held_function(&self, mut f: impl FnMut(&Gc<ByteCodeLambda>)) {
        for held in self.held.lock().unwrap_or_else(|e| e.into_inner()).iter() {
            if let Some(function) = held.0.downcast_ref::<Gc<ByteCodeLambda>>() {
                f(function)
            }
        }
    }

    // The pages its code is in, each once, in order
    fn pages(&self) -> Vec<usize> {
        let page = super::memory::page_size_bytes();
        let mut pages: Vec<usize> = self
            .segments
            .iter()
            .flat_map(move |segment| {
                let first = segment.start / page;
                let last = (segment.start + segment.len.max(1) - 1) / page;
                (first..=last).map(move |index| index * page)
            })
            .collect();
        pages.sort_unstable();
        pages.dedup();
        pages
    }
}

/// Every unit of every jit, and which unit defined each name. Shared by all
/// of them, since a function compiled by one engine's jit can outlive it.
#[derive(Default)]
pub(crate) struct Units {
    units: Vec<Option<CodeUnit>>,
    free: Vec<usize>,
    // By jit and name
    by_name: HashMap<(u64, String), usize>,
    by_entry: HashMap<usize, usize>,
    // How many units have code in each page
    page_users: HashMap<usize, usize>,
}

impl Units {
    fn add(&mut self, unit: CodeUnit) -> usize {
        let index = self.free.pop().unwrap_or(self.units.len());
        for name in &unit.names {
            self.by_name.insert((unit.jit, name.clone()), index);
        }
        if let Some(entry) = unit.entry {
            self.by_entry.insert(entry, index);
        }
        for page in unit.pages() {
            *self.page_users.entry(page).or_default() += 1;
        }
        if index == self.units.len() {
            self.units.push(Some(unit));
        } else {
            self.units[index] = Some(unit);
        }
        index
    }

    /// Each unit, by index
    pub(crate) fn iter(&self) -> impl Iterator<Item = (usize, &CodeUnit)> {
        self.units
            .iter()
            .enumerate()
            .filter_map(|(index, unit)| unit.as_ref().map(|unit| (index, unit)))
    }

    /// The units whose code `unit` calls
    pub(crate) fn callees(&self, unit: usize) -> impl Iterator<Item = usize> + '_ {
        self.units[unit].iter().flat_map(move |unit| {
            unit.callees
                .iter()
                .filter_map(move |name| self.by_name.get(&(unit.jit, name.clone())).copied())
        })
    }

    // Bodies given an entry since the last call
    fn take_aliases(&mut self) {
        for (entry, body) in core::mem::take(&mut *ALIASES.lock().unwrap_or_else(|e| e.into_inner())) {
            match self.by_entry.get(&entry).and_then(|index| self.units[*index].as_mut()) {
                Some(unit) => {
                    if !unit.bodies.contains(&body) {
                        unit.bodies.push(body);
                    }
                }
                // Given out before its compile ended, which `end` takes
                None => PENDING_ALIASES
                    .lock()
                    .unwrap_or_else(|e| e.into_inner())
                    .push((entry, body)),
            }
        }
    }

    /// Brings the units up to date with the entries handed out since
    pub(crate) fn settle(&mut self) {
        let pending = core::mem::take(&mut *PENDING_ALIASES.lock().unwrap_or_else(|e| e.into_inner()));
        ALIASES.lock().unwrap_or_else(|e| e.into_inner()).extend(pending);
        self.take_aliases();
    }

    /// Takes out the units in `dead`. Their pages are given back, and what
    /// they held is returned, to be dropped once nothing is locked.
    pub(crate) fn retire(&mut self, dead: &HashSet<usize>) -> Vec<CodeUnit> {
        let mut retired = Vec::new();
        for index in dead {
            let Some(unit) = self.units.get_mut(*index).and_then(Option::take) else {
                continue;
            };
            for name in &unit.names {
                let key = (unit.jit, name.clone());
                if self.by_name.get(&key) == Some(index) {
                    self.by_name.remove(&key);
                }
            }
            if let Some(entry) = unit.entry {
                if self.by_entry.get(&entry) == Some(index) {
                    self.by_entry.remove(&entry);
                }
            }
            let page = super::memory::page_size_bytes();
            let pages = unit.pages();
            let mut run: Option<(usize, usize)> = None;
            for start in pages {
                let users = self.page_users.get_mut(&start).expect("a unit's page is counted");
                *users -= 1;
                if *users > 0 {
                    continue;
                }
                self.page_users.remove(&start);
                run = match run {
                    Some((first, len)) if first + len == start => Some((first, len + page)),
                    Some((first, len)) => {
                        super::memory::give_back(first, len);
                        Some((start, page))
                    }
                    None => Some((start, page)),
                };
            }
            if let Some((first, len)) = run {
                super::memory::give_back(first, len);
            }
            self.free.push(*index);
            RETIREMENTS
                .lock()
                .unwrap_or_else(|e| e.into_inner())
                .entry(unit.jit)
                .or_default()
                .push(Retirement {
                    names: unit.names.clone(),
                    entry: unit.entry,
                    id: unit.id,
                });
            retired.push(unit);
        }
        retired
    }

    /// Whether some unit has the entry of a function with this body
    #[cfg(test)]
    pub(crate) fn has_body(&self, key: usize) -> bool {
        self.iter()
            .any(|(_, unit)| unit.bodies.iter().any(|body| body.key == key))
    }

    /// Aborts if the native stack above `anchor` (where this thread entered
    /// the vm) has a return address into the code of a unit in `dead`. Code
    /// runs only while a frame holds its function, so none should.
    pub(crate) fn verify_unused(&self, dead: &HashSet<usize>, anchor: usize) {
        let mut ranges: Vec<(usize, usize)> = dead
            .iter()
            .filter_map(|index| self.units.get(*index)?.as_ref())
            .flat_map(|unit| &unit.segments)
            .map(|segment| (segment.start, segment.start + segment.len))
            .collect();
        if ranges.is_empty() || anchor == 0 {
            return;
        }
        ranges.sort_unstable();

        let here = 0usize;
        let mut at = core::ptr::addr_of!(here) as usize & !(core::mem::size_of::<usize>() - 1);
        // Only on the thread's own stack. A collection can run on a stack
        // `stacker` grew, with unmapped memory between it and the anchor.
        match thread_stack() {
            Some((low, high)) if low <= at && at < anchor && anchor <= high => {}
            _ => return,
        }
        while at < anchor {
            let word = unsafe { core::ptr::read_volatile(at as *const usize) };
            let index = ranges.partition_point(|(start, _)| *start <= word);
            if index > 0 && word < ranges[index - 1].1 {
                panic!(
                    "the stack at {at:#x} has {word:#x}, in compiled code that is about to be freed"
                );
            }
            at += core::mem::size_of::<usize>();
        }
    }

    pub(crate) fn census(&self) -> UnitCensus {
        UnitCensus {
            units: self.iter().count(),
            held: self
                .iter()
                .map(|(_, unit)| unit.held.lock().unwrap_or_else(|e| e.into_inner()).len())
                .sum(),
            bytes: self
                .iter()
                .flat_map(|(_, unit)| &unit.segments)
                .map(|segment| segment.len)
                .sum(),
            callees: self.iter().map(|(_, unit)| unit.callees.len()).sum(),
            pages: self.page_users.len(),
            unowned: UNOWNED.load(Ordering::Relaxed),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct UnitCensus {
    pub(crate) units: usize,
    pub(crate) held: usize,
    pub(crate) bytes: usize,
    pub(crate) callees: usize,
    /// Pages units have code in
    pub(crate) pages: usize,
    /// References compiled code took outside any unit, which nothing can free
    pub(crate) unowned: usize,
}

/// A retired unit, for the jit that compiled it to forget
pub(crate) struct Retirement {
    pub(crate) names: Vec<String>,
    pub(crate) entry: Option<usize>,
    pub(crate) id: (u32, u64),
}

steel_parser::process_state! {
    #[state(Runtime)]
    static UNITS: std::sync::LazyLock<Mutex<Units>> = std::sync::LazyLock::new(Default::default);
}

steel_parser::process_state! {
    #[state(Runtime)]
    // Retired units, by the jit that compiled them
    static RETIREMENTS: std::sync::LazyLock<Mutex<HashMap<u64, Vec<Retirement>>>> =
        std::sync::LazyLock::new(Default::default);
}

/// Calls `f` with every unit, up to date with the entries handed out.
/// Nothing can be compiled meanwhile.
pub(crate) fn with_units<T>(f: impl FnOnce(&mut Units) -> T) -> T {
    let mut units = UNITS.lock().unwrap_or_else(|e| e.into_inner());
    units.settle();
    f(&mut units)
}

/// What the units of `jit` that were retired since the last call were
pub(crate) fn take_retirements(jit: u64) -> Vec<Retirement> {
    RETIREMENTS
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .remove(&jit)
        .unwrap_or_default()
}

steel_parser::process_state! {
    #[state(Runtime)]
    static NEXT_JIT: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(1);
}

/// A number for a new jit (`JIT::id`)
pub(crate) fn new_jit_id() -> u64 {
    NEXT_JIT.fetch_add(1, Ordering::Relaxed)
}

/// `jit` is gone, and has nothing to forget
pub(crate) fn jit_dropped(jit: u64) {
    RETIREMENTS
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .remove(&jit);
}

steel_parser::process_state! {
    #[state(Runtime)]
    thread_local! {
        // The compile running on this thread
        static CURRENT: RefCell<Option<CodeUnit>> = const { RefCell::new(None) };
    }
}

steel_parser::process_state! {
    #[state(Runtime)]
    static UNOWNED: AtomicUsize = AtomicUsize::new(0);
}

steel_parser::process_state! {
    #[state(Runtime)]
    // Entries put into functions, with the functions' bodies
    static ALIASES: Mutex<Vec<(usize, BodyId)>> = Mutex::new(Vec::new());
}

steel_parser::process_state! {
    #[state(Runtime)]
    // Ones whose unit wasn't known yet
    static PENDING_ALIASES: Mutex<Vec<(usize, BodyId)>> = Mutex::new(Vec::new());
}

steel_parser::process_state! {
    #[state(Runtime)]
    // The code there can be before a collection is due
    static COLLECT_AT: AtomicUsize = AtomicUsize::new(0);
}

/// Whether compiled code has grown enough since the last collection to have one
pub(crate) fn collection_due() -> bool {
    match COLLECT_AT.load(Ordering::Relaxed) {
        // Counted from the first time anything asks
        0 => {
            collected();
            false
        }
        at => super::memory::code_bytes() >= at,
    }
}

/// A collection is over
pub(crate) fn collected() {
    let step = crate::config::config().jit_code_collect_mib.max(1) << 20;
    COLLECT_AT.store(super::memory::code_bytes() + step, Ordering::Relaxed);
}

/// A compile of `body` by `jit`, named `id@env`, starts on this thread
pub(crate) fn begin(body: &[DenseInstruction], id: (u32, u64), jit: u64) {
    CURRENT.with(|current| {
        *current.borrow_mut() = Some(CodeUnit {
            jit,
            id,
            compiled: body_key(body),
            ..CodeUnit::default()
        })
    });
}

/// The compile on this thread is done, and its jit's arena handed out
/// `segments` for it
pub(crate) fn end(segments: Vec<Segment>) {
    let Some(mut unit) = CURRENT.with(|current| current.borrow_mut().take()) else {
        return;
    };
    let mut units = UNITS.lock().unwrap_or_else(|e| e.into_inner());
    unit.segments = segments;
    if let Some(serial) = crate::values::functions::body_serial(unit.compiled) {
        unit.bodies.push(BodyId {
            key: unit.compiled,
            serial,
        });
    }
    if !unit.is_empty() {
        units.add(unit);
    }
    units.settle();
}

fn with_current(f: impl FnOnce(&mut CodeUnit)) {
    CURRENT.with(|current| {
        if let Some(unit) = current.borrow_mut().as_mut() {
            f(unit)
        }
    })
}

/// The compile defines `name`
pub(crate) fn defines(name: &str) {
    with_current(|unit| unit.names.push(name.to_string()))
}

/// The compile's entry point
pub(crate) fn entry(code: *const u8) {
    with_current(|unit| unit.entry = Some(code as usize))
}

/// The compile's code calls `name` directly
pub(crate) fn calls(name: &str) {
    with_current(|unit| {
        if !unit.callees.iter().any(|callee| callee == name) {
            unit.callees.push(name.to_string())
        }
    })
}

/// A function with `body` was given the entry `pointer`, so its unit lives as
/// long as `body` does
pub(crate) fn entry_installed(pointer: JitFnPointer, body: &InstructionPointer<[DenseInstruction]>) {
    let Some(serial) = crate::values::functions::body_serial_registering(body) else {
        return;
    };
    ALIASES.lock().unwrap_or_else(|e| e.into_inner()).push((
        pointer.0.as_ptr() as usize,
        BodyId {
            key: body_key(body),
            serial,
        },
    ));
}

/// Where the compile's references go, or `None` outside a compile
pub(crate) fn held() -> Option<HeldValues> {
    let held = CURRENT.with(|current| current.borrow().as_ref().map(|unit| unit.held.clone()));
    if held.is_none() {
        UNOWNED.fetch_add(1, Ordering::Relaxed);
    }
    held
}

/// Keeps `value` for as long as `held` lives. The code units are the
/// process's, so the box and the table's room are charged to no engine's
/// budget: they outlive whichever engine settled the compile.
pub(crate) fn hold<T: 'static>(held: &HeldValues, value: T) {
    crate::memory::unscoped(|| {
        held.lock()
            .unwrap_or_else(|e| e.into_inner())
            .push(Held(Box::new(value)))
    });
}

// The bounds of the running thread's stack
#[cfg(target_os = "linux")]
fn thread_stack() -> Option<(usize, usize)> {
    unsafe {
        let mut attributes: libc::pthread_attr_t = core::mem::zeroed();
        if libc::pthread_getattr_np(libc::pthread_self(), &mut attributes) != 0 {
            return None;
        }
        let mut low: *mut libc::c_void = core::ptr::null_mut();
        let mut size: libc::size_t = 0;
        let found = libc::pthread_attr_getstack(&attributes, &mut low, &mut size) == 0;
        libc::pthread_attr_destroy(&mut attributes);
        found.then(|| (low as usize, low as usize + size))
    }
}

#[cfg(not(target_os = "linux"))]
fn thread_stack() -> Option<(usize, usize)> {
    None
}
