use crate::compiler::compiler::Compiler;
use crate::compiler::modules::fully_qualified_to_relative;
use crate::compiler::passes::VisitorMutRefUnit;
use crate::core::instructions::u24;
use crate::env::SharedVectorWrapper;
use crate::gc::shared::{
    MutContainer, ShareableMut, Shared, StandardShared, StandardSharedMut, WeakShared,
    WeakSharedMut,
};
#[cfg(feature = "jit2")]
use crate::jit2::cgen::JitFnPointer;
use crate::parser::expander::BindingKind;
use crate::parser::replace_idents::expand_template;
use crate::primitives::lists::car;
use crate::primitives::lists::cdr;
use crate::primitives::lists::is_empty;
use crate::primitives::lists::steel_cons;
use crate::primitives::lists::steel_list_ref;
use crate::primitives::numbers::add_two_fallible;
use crate::primitives::vectors::vec_ref;
use crate::rvals::as_underlying_type;
use crate::rvals::cycles::BreadthFirstSearchSteelValVisitor;
use crate::rvals::number_equality;
use crate::rvals::AsRefMutSteelVal;
use crate::rvals::AsRefSteelVal;
use crate::rvals::BoxedAsyncFunctionSignature;
use crate::rvals::FromSteelVal as _;
use crate::rvals::SteelString;
use crate::steel_vm::primitives::steel_set_box_mutable;
use crate::steel_vm::primitives::steel_unbox_mutable;
use crate::steel_vm::primitives::{gt_primitive, gte_primitive, lt_primitive, steel_not};
use crate::values::closed::Heap;
use crate::values::closed::HeapVec;
use crate::values::functions::CaptureVec;
use crate::values::functions::RootedInstructions;
use crate::values::functions::SerializedLambda;
use crate::values::lists::List;
use crate::values::structs::StructRef;
use crate::values::structs::UserDefinedStruct;
use crate::values::transducers::Reducer;
use crate::{
    compiler::constants::ConstantMap,
    core::{instructions::DenseInstruction, opcode::OpCode},
};
use crate::{
    compiler::program::Executable,
    primitives::{add_primitive, divide_primitive, multiply_primitive, subtract_primitive},
    steel_vm::primitives::{equality_primitive, lte_primitive},
    values::transducers::Transducers,
};

use crate::{
    env::Env,
    gc::Gc,
    parser::span::Span,
    rerrs::{ErrorKind, SteelErr},
    rvals::{Result, SteelVal},
    values::functions::ByteCodeLambda,
};
use alloc::sync::Arc;
use core::hash::Hash;
use core::{cell::RefCell, iter::Iterator};
use std::collections::HashMap;
use std::io::Read as _;
use std::path::PathBuf;
use std::sync::atomic::AtomicPtr;
use std::sync::atomic::Ordering as AtomicOrdering;
use std::sync::Mutex;
use steel_parser::ast::Atom;

use super::engine::EngineId;

#[cfg(feature = "profiling")]
use crate::time::Instant;
use crossbeam_utils::atomic::AtomicCell;
#[cfg(feature = "profiling")]
use log::{debug, log_enabled};
use num_bigint::BigInt;
use num_traits::CheckedSub;
use parking_lot::RwLock;
use smallvec::SmallVec;
use steel_parser::interner::InternedString;
use threads::ThreadHandle;

use crate::rvals::{into_serializable_value, IntoSteelVal};

pub(crate) mod threads;

#[cfg(feature = "jit2")]
pub mod jit;

pub use threads::{mutex_lock, mutex_unlock};

#[inline]
#[cold]
pub fn cold() {}

#[inline]
pub fn likely(b: bool) -> bool {
    if !b {
        cold()
    }
    b
}

#[inline]
pub fn unlikely(b: bool) -> bool {
    if b {
        cold()
    }
    b
}

const STACK_LIMIT: usize = 10000000;

// Don't check stack overflow?
const CHECK_STACK_OVERFLOW: bool = false;

pub type Stack<T> = steel_vec::Vec<T>;

pub type InstructionPointer<T> = steel_rc::BiasedRc<T>;

// pub type Stack<T> = Vec<T>;
// pub type InstructionPointer<T> = StandardShared<T>;

#[repr(C)]
#[derive(Clone, Debug, Copy, PartialEq)]
pub struct DehydratedCallContext {
    span: Option<Span>,
}

impl DehydratedCallContext {
    pub fn span(&self) -> &Option<Span> {
        &self.span
    }
}

impl DehydratedCallContext {
    pub fn new(span: Option<Span>) -> Self {
        DehydratedCallContext { span }
    }
}

#[repr(C)]
#[derive(Clone, Debug, PartialEq)]
pub struct DehydratedStackTrace {
    stack_trace: Vec<DehydratedCallContext>,
}

impl DehydratedStackTrace {
    fn new(stack_trace: Vec<DehydratedCallContext>) -> Self {
        Self { stack_trace }
    }

    pub fn trace(&self) -> &[DehydratedCallContext] {
        &self.stack_trace
    }

    pub fn push(&mut self, context: DehydratedCallContext) {
        self.stack_trace.push(context)
    }
}

// // Eventually expand this to other kinds of continuations
// #[derive(Debug, Clone, Copy)]
// pub enum ContinuationMark {
//     Default,
//     Transducer,
// }

#[derive(Debug, Clone)]
pub struct StackFrameAttachments {
    pub(crate) handler: Option<SteelVal>,
    weak_continuation_mark: Option<WeakContinuation>,
}

// This should be the go to thing for handling basically everything we need
// Then - do I want to always reference the last one, or just refer to the current one?
// TODO: We'll need to add these functions to the GC as well

#[derive(Debug, Clone)]
#[repr(C)]
pub struct StackFrame {
    pub(crate) sp: u32,
    pub(crate) ip: u32,
    pub(crate) instructions: RootedInstructions,
    pub(crate) function: Gc<ByteCodeLambda>,
    pub(crate) attachments: Option<Box<StackFrameAttachments>>,
    // pub(crate) _padding: [u8; 24],
}

impl Eq for StackFrame {}

impl PartialEq for StackFrame {
    fn eq(&self, other: &Self) -> bool {
        self.sp == other.sp
            && self.attachments.as_ref().map(|x| &x.handler)
                == other.attachments.as_ref().map(|x| &x.handler)
            && self.ip == other.ip
            && self.instructions == other.instructions
            && self.function == other.function
    }
}

// The jit builds and tears apart RootedInstructions itself, so the layout has to
// be fixed. repr(C) over an explicit pointer and length gives that; a bare
// *const [DenseInstruction] leaves the order of the halves up to the compiler.
#[cfg(feature = "rooted-instructions")]
const _: () = {
    use core::mem::{offset_of, size_of};

    assert!(size_of::<RootedInstructions>() == 16);
    assert!(offset_of!(RootedInstructions, ptr) == 0);
    assert!(offset_of!(RootedInstructions, len) == 8);

    // The jit moves one of these around as a single i128 built with
    // iconcat(ptr, len), low half first. That only matches the field order
    // above on a little endian target.
    assert!(cfg!(target_endian = "little"));
};

#[test]
fn check_sizes() {
    println!("stack frame: {:?}", core::mem::size_of::<StackFrame>());
    println!(
        "option rc steelval: {:?}",
        core::mem::size_of::<Option<alloc::rc::Rc<SteelVal>>>()
    );
    println!(
        "option box steelval: {:?}",
        core::mem::size_of::<Option<Box<SteelVal>>>()
    );
    println!(
        "option steelval: {:?}",
        core::mem::size_of::<Option<SteelVal>>()
    );
}

steel_parser::process_state! {
    #[state(Constant)]
    thread_local! {
        static THE_EMPTY_INSTRUCTION_SET: InstructionPointer<[DenseInstruction]> = InstructionPointer::from(vec![]);
    }
}

impl StackFrame {
    #[inline(always)]
    pub fn new(
        stack_index: usize,
        function: Gc<ByteCodeLambda>,
        ip: usize,
        instructions: RootedInstructions,
    ) -> Self {
        Self {
            sp: stack_index as _,
            function,
            ip: ip as _,
            instructions,
            attachments: None,
            // _padding: Default::default(),
        }
    }

    fn with_continuation_mark(mut self, continuation_mark: Continuation) -> Self {
        // self.weak_continuation_mark = Some(WeakContinuation::from_strong(&continuation_mark));
        match &mut self.attachments {
            Some(attachments) => {
                attachments.weak_continuation_mark =
                    Some(WeakContinuation::from_strong(&continuation_mark));
            }

            None => {
                self.attachments = Some(Box::new(StackFrameAttachments {
                    handler: None,
                    weak_continuation_mark: Some(WeakContinuation::from_strong(&continuation_mark)),
                }))
            }
        }

        self
    }

    pub fn main() -> Self {
        let function = Gc::new(ByteCodeLambda::main(Vec::new()));
        StackFrame::new(
            0,
            function,
            0,
            RootedInstructions::new(THE_EMPTY_INSTRUCTION_SET.with(|x| x.clone())),
        )
    }

    #[inline(always)]
    pub fn set_function(&mut self, function: Gc<ByteCodeLambda>) {
        self.function = function;
    }

    #[inline(always)]
    pub fn set_continuation(&mut self, continuation: &Continuation) {
        // self.weak_continuation_mark = Some(WeakContinuation::from_strong(&continuation));

        match &mut self.attachments {
            Some(attachments) => {
                attachments.weak_continuation_mark =
                    Some(WeakContinuation::from_strong(continuation));
            }

            None => {
                self.attachments = Some(Box::new(StackFrameAttachments {
                    handler: None,
                    weak_continuation_mark: Some(WeakContinuation::from_strong(continuation)),
                }))
            }
        }
    }

    pub fn with_handler(mut self, handler: SteelVal) -> Self {
        // self.handler = Some(Shared::new(handler));

        match &mut self.attachments {
            Some(attachments) => {
                attachments.handler = Some(handler);
            }

            None => {
                self.attachments = Some(Box::new(StackFrameAttachments {
                    handler: Some(handler),
                    weak_continuation_mark: None,
                }))
            }
        }
        self
    }
}

steel_parser::process_state! {
    #[state(Constant)]
    thread_local! {
        pub(crate) static DEFAULT_CONSTANT_MAP: ConstantMap = ConstantMap::new();
    }
}

/// The thread execution context
#[derive(Clone)]
#[repr(C)]
pub struct SteelThread {
    // TODO: Figure out how to best broadcast changes
    // to the rest of the world? Right now pausing threads
    // means we can get away with one environment that is
    // shared, but in reality this should just be
    pub(crate) global_env: Env,
    // pub(crate) stack: Vec<SteelVal>,
    pub(crate) stack: Stack<SteelVal>,
    pub(crate) stack_frames: Stack<StackFrame>,

    #[cfg(feature = "dynamic")]
    profiler: OpCodeOccurenceProfiler,

    pub(crate) function_interner: FunctionInterner,
    pub(crate) heap: Arc<parking_lot::Mutex<Heap>>,
    pub(crate) runtime_options: RunTimeOptions,
    pub(crate) current_frame: StackFrame,
    pub(crate) constant_map: ConstantMap,
    pub(crate) synchronizer: Synchronizer,
    // This will be static, for the thread. Jitted code reads and writes
    // the slots in place.
    pub(crate) thread_local_storage: steel_vec::Vec<SteelVal>,
    // The next slot, shared with the threads spawned from this one, so a
    // slot has one index on all of them.
    pub(crate) thread_local_slots: Arc<std::sync::atomic::AtomicUsize>,

    // Values native code is holding while it waits at a safepoint, where
    // another thread's collection would otherwise not find them.
    pub(crate) pending_roots: Vec<SteelVal>,

    // The runs of the vm that native code has started on this thread and
    // that have not returned, outermost first. See `NativeEntry`.
    pub(crate) native_entries: Vec<u64>,
    native_entries_made: u64,
    // The builtins running here that call back into Steel, innermost last, with how many runs
    // there were when each started, for errors that name them
    pub(crate) native_callers: Vec<(usize, &'static str)>,
    // Goes into the high bits of each one's number, so that no two threads
    // make the same number.
    native_entry_prefix: u64,
    // A continuation on its way out to the run it belongs to, and the
    // value it was called with.
    pub(crate) escaping: Option<(SteelVal, SteelVal)>,
    // Functions built from serialized ones, by sending process and the id
    // they have there. One sent again reuses the body and its compiled code.
    // Kept without captures, with the capture count the body expects.
    pub(crate) received_functions: rustc_hash::FxHashMap<(u64, u32), (Gc<ByteCodeLambda>, usize)>,
    // Globals defined from what a function was sent with, with their name
    // and the process that sent them. This engine didn't have them, so they
    // follow what that process sends.
    pub(crate) received_globals: rustc_hash::FxHashMap<usize, (InternedString, u64)>,
    // Top level forms of continuations entered during the current runs. A
    // continuation can outlive its run, and resuming it executes that run's
    // instructions.
    entered_roots: Vec<Gc<ByteCodeLambda>>,

    // Store... more stuff here
    pub(crate) compiler: alloc::sync::Arc<RwLock<Compiler>>,

    pub(crate) id: EngineId,

    pub(crate) safepoints_enabled: bool,

    #[cfg(feature = "jit2")]
    pub(crate) jit: Arc<Mutex<crate::jit2::cgen::JIT>>,

    pub(crate) module_context: Vec<SteelString>,

    #[cfg(feature = "jit2")]
    pub(crate) trampoline: extern "C" fn(*mut VmCore, JitFnPointer) -> SteelVal,

    /// Where this thread's native stack was when it first entered the vm loop.
    /// Jitted frames live on the native stack, so the distance of the stack
    /// pointer from here is how much of it recursion has used. Zero until the
    /// first entry.
    #[cfg(feature = "jit2")]
    pub(crate) native_stack_anchor: usize,

    /// The lowest native stack address jitted frames may reach on this thread,
    /// with a margin left for the Rust helpers they call. Below it, calls hand
    /// off to the interpreter, which recurses on the heap. Zero until computed.
    #[cfg(feature = "jit2")]
    pub(crate) native_stack_limit: usize,

    /// While a boot image is made: what this thread's engine is made to do
    pub(crate) recording: crate::steel_vm::engine::Recording,
    /// While a recording is replayed: the programs `eval` compiled, run instead
    pub(crate) replaying: crate::steel_vm::engine::Replaying,

    /// What runs on this thread is charged to, if anything. Shared with the
    /// threads it spawns.
    #[cfg(feature = "memory-limits")]
    pub(crate) memory_budget: Option<steel_alloc::Budget>,

    /// The threads this engine's code has spawned and its limit on them.
    /// Shared with the threads it spawns.
    #[cfg(feature = "memory-limits")]
    pub(crate) threads: Arc<crate::memory::Threads>,

    /// Set by `Engine::set_debugging`: functions run in the interpreter, so a
    /// debugger sees their frames and locals
    pub(crate) debugging: bool,
    /// The engine's debugger: the hook (`Engine::on_stop`) and breakpoints.
    /// Shared with the threads it spawns.
    pub(crate) debug_session: Option<Arc<crate::steel_vm::debugger::DebugSession>>,
    /// A step the debugger asked this thread for
    pub(crate) step: Option<crate::steel_vm::debugger::Step>,
    /// Where each call on this thread's stack last was, as steps see it
    pub(crate) places: Vec<crate::steel_vm::debugger::Place>,
    /// Set while the debugger's hook runs on this thread: code it runs
    /// doesn't stop again
    pub(crate) in_stop: bool,
    /// While debugging: bodies the jit switched to native code, by address,
    /// with a copy of each as it was, which the interpreter runs instead
    #[cfg(feature = "jit2")]
    pub(crate) debug_bodies: rustc_hash::FxHashMap<
        usize,
        (
            InstructionPointer<[DenseInstruction]>,
            InstructionPointer<[DenseInstruction]>,
        ),
    >,
}

#[cfg(feature = "memory-limits")]
fn memory_limit_message(budget: &steel_alloc::Budget) -> String {
    match budget.limit() {
        Some(limit) => format!(
            "out of memory: {} bytes in use, over the limit of {} bytes",
            budget.live(),
            limit
        ),
        None => "out of memory: over the memory limit".to_string(),
    }
}

/// How much of the running thread's stack jitted frames may use, as an absolute
/// address to stay above.
///
/// The margin has to cover the deepest Rust helper a jitted frame can call, such
/// as a collection, drop glue for a deep structure, or an error path. It is
/// measured from the thread's real stack bounds, since a spawned Rust thread
/// gets 2MB by default and a main thread usually 8MB.
#[cfg(feature = "jit2")]
pub(crate) fn native_stack_limit() -> usize {
    const MARGIN: usize = 1024 * 1024;

    if let Some(mb) = crate::config::config().jit_stack_budget {
        // An explicit budget measured from here, for A/B runs.
        let here = 0u8;
        let here = &here as *const u8 as usize;
        return here.saturating_sub(mb * 1024 * 1024);
    }

    let here = 0u8;
    let here = &here as *const u8 as usize;

    match stack_bounds() {
        Some((low, _high)) => low + MARGIN,
        // Bounds unavailable, so use a conservative budget measured from this
        // entry, which is near the top of the stack. `usize::MAX` would make
        // every call hand off to the interpreter.
        None => here.saturating_sub(MARGIN),
    }
}

/// (lowest address, highest address) of the running thread's stack.
#[cfg(all(feature = "jit2", unix))]
fn stack_bounds() -> Option<(usize, usize)> {
    unsafe {
        #[cfg(target_os = "linux")]
        {
            let mut attr: libc::pthread_attr_t = core::mem::zeroed();
            if libc::pthread_getattr_np(libc::pthread_self(), &mut attr) != 0 {
                return None;
            }
            let mut addr: *mut libc::c_void = core::ptr::null_mut();
            let mut size: libc::size_t = 0;
            let ok = libc::pthread_attr_getstack(&attr, &mut addr, &mut size) == 0;
            libc::pthread_attr_destroy(&mut attr);
            if !ok || addr.is_null() || size == 0 {
                return None;
            }
            let low = addr as usize;
            Some((low, low + size))
        }

        #[cfg(not(target_os = "linux"))]
        {
            let this = libc::pthread_self();
            let high = libc::pthread_get_stackaddr_np(this) as usize;
            let size = libc::pthread_get_stacksize_np(this) as usize;
            if high == 0 || size == 0 {
                return None;
            }
            Some((high - size, high))
        }
    }
}

#[cfg(all(feature = "jit2", not(unix)))]
fn stack_bounds() -> Option<(usize, usize)> {
    None
}

#[derive(Clone)]
pub(crate) struct RunTimeOptions {
    pub(crate) contracts_on: bool,
    pub(crate) test: bool,
}

impl RunTimeOptions {
    pub fn new() -> Self {
        Self {
            contracts_on: true,
            test: false,
        }
    }
}

// TODO: This object probably needs to be shared as well
#[derive(Default, Clone)]
pub struct FunctionInterner {
    closure_interner: rustc_hash::FxHashMap<u32, ByteCodeLambda>,
    pub(crate) pure_function_interner: rustc_hash::FxHashMap<u32, Gc<ByteCodeLambda>>,
    // Functions will store a reference to a slot here, rather than any other way
    // getting the span can be super late bound then, and we don't need to worry about
    // cache misses nearly as much
    // Rooted spans more or less are just spans from the top level getting passed in - we'll
    // take them, root them with some sort of gensym, and then free them on the way out.
    //
    // These should get GC'd eventually, by walking the alive set and seeing if there are
    // actually any references to this still in existence. Functions should probably hold a direct
    // reference to the existing thread in which it was created, and if passed in externally by
    // another run time, we can nuke it?
    pub(crate) spans: rustc_hash::FxHashMap<u32, Shared<[Span]>>,

    #[cfg(feature = "jit2")]
    jit_funcs: rustc_hash::FxHashMap<u32, Gc<ByteCodeLambda>>,

    // The bodies each interned function was made from. It is made again only
    // by running one of them, so once they are all dead it can go.
    parents: rustc_hash::FxHashMap<u32, Vec<usize>>,
    // Interned functions there can be before the next prune
    prune_at: usize,
}

impl FunctionInterner {
    /// The first instance made of each closure, which later ones copy
    pub(crate) fn closure_prototypes(&self) -> impl Iterator<Item = &ByteCodeLambda> {
        self.closure_interner.values()
    }

    #[cfg(test)]
    pub(crate) fn census(&self) -> (usize, usize, usize) {
        (
            self.closure_interner.len(),
            self.pure_function_interner.len(),
            self.spans.len(),
        )
    }

    #[cfg(test)]
    pub(crate) fn interned_count(&self) -> usize {
        self.closure_interner.len() + self.pure_function_interner.len()
    }

    #[cfg(test)]
    pub(crate) fn is_interned(&self, closure_id: u32) -> bool {
        self.closure_interner.contains_key(&closure_id)
            || self.pure_function_interner.contains_key(&closure_id)
    }

    fn note_parent(&mut self, closure_id: u32, parent: &[DenseInstruction]) {
        let parent = crate::values::functions::body_key(parent);
        let parents = self.parents.entry(closure_id).or_default();
        if !parents.contains(&parent) {
            parents.push(parent);
        }
    }

    /// What a collection needs to know of the interned functions
    pub(crate) fn interned_functions(&self) -> crate::values::closed::InternedFunctions<'_> {
        let parents = |id: &u32| self.parents.get(id).map_or(&[][..], |bodies| &bodies[..]);
        crate::values::closed::InternedFunctions {
            prototypes: self
                .closure_interner
                .iter()
                .map(|(id, prototype)| (prototype, parents(id)))
                .collect(),
            pure_functions: self
                .pure_function_interner
                .iter()
                .map(|(id, function)| (function, parents(id)))
                .collect(),
            #[cfg(feature = "jit2")]
            compiled: self.jit_funcs.values().collect(),
            #[cfg(not(feature = "jit2"))]
            compiled: Vec::new(),
        }
    }

    /// Drops the interned functions whose bodies a collection found dead
    pub(crate) fn drop_dead(&mut self, live_bodies: &std::collections::HashSet<usize>) {
        use crate::values::functions::body_key;

        let mut dropped = Vec::new();
        self.closure_interner.retain(|id, prototype| {
            let keep = live_bodies.contains(&body_key(&prototype.body_exp));
            if !keep {
                dropped.push(*id);
            }
            keep
        });
        self.pure_function_interner.retain(|id, function| {
            let keep = live_bodies.contains(&body_key(&function.body_exp));
            if !keep {
                dropped.push(*id);
            }
            keep
        });
        #[cfg(feature = "jit2")]
        self.jit_funcs
            .retain(|_, function| live_bodies.contains(&body_key(&function.body_exp)));
        for id in dropped {
            self.spans.remove(&id);
            self.parents.remove(&id);
        }
    }

    /// Spans for a function nothing interns, kept while its body lives
    pub(crate) fn add_spans(&mut self, id: u32, spans: Shared<[Span]>, body: &[DenseInstruction]) {
        self.spans.insert(id, spans);
        self.note_parent(id, body);
    }

    fn prune_if_due(&mut self) {
        if self.closure_interner.len() + self.pure_function_interner.len() >= self.prune_at.max(256)
        {
            self.prune();
        }
    }

    pub(crate) fn intern_closure(
        &mut self,
        closure_id: u32,
        prototype: ByteCodeLambda,
        parent: &[DenseInstruction],
    ) {
        self.closure_interner.insert(closure_id, prototype);
        self.note_parent(closure_id, parent);
        self.prune_if_due();
    }

    pub(crate) fn intern_pure_function(
        &mut self,
        closure_id: u32,
        function: Gc<ByteCodeLambda>,
        parent: &[DenseInstruction],
    ) {
        self.pure_function_interner.insert(closure_id, function);
        self.note_parent(closure_id, parent);
        self.prune_if_due();
    }

    /// Drops the interned functions that nothing uses and that can't be made
    /// again, since every body they were made from is dead
    pub(crate) fn prune(&mut self) {
        use crate::values::functions::{body_holders, body_key};

        let FunctionInterner {
            closure_interner,
            pure_function_interner,
            spans,
            parents,
            ..
        } = self;

        // Dropping one can kill the body of a function made inside it
        loop {
            let holders = body_holders();
            let can_be_made = |id: &u32| {
                parents.get(id).is_some_and(|bodies| {
                    bodies
                        .iter()
                        .any(|body| holders.get(body).is_some_and(|count| *count > 0))
                })
            };

            let mut dropped = Vec::new();
            closure_interner.retain(|id, prototype| {
                // The prototype is one of the body's holders
                let others = match holders.get(&body_key(&prototype.body_exp)) {
                    Some(count) => count.saturating_sub(1),
                    None => InstructionPointer::strong_count(&prototype.body_exp).saturating_sub(1),
                };
                let keep = others > 0 || can_be_made(id);
                if !keep {
                    dropped.push(*id);
                }
                keep
            });
            pure_function_interner.retain(|id, function| {
                let keep = Gc::strong_count(function) > 1 || can_be_made(id);
                if !keep {
                    dropped.push(*id);
                }
                keep
            });

            if dropped.is_empty() {
                break;
            }

            for id in dropped {
                spans.remove(&id);
                parents.remove(&id);
            }
        }

        // Spans of functions nothing interns, like an `eval`'s program
        let holders = body_holders();
        parents.retain(|id, bodies| {
            let keep = closure_interner.contains_key(id)
                || pure_function_interner.contains_key(id)
                || bodies
                    .iter()
                    .any(|body| holders.get(body).is_some_and(|count| *count > 0));
            if !keep {
                spans.remove(id);
            }
            keep
        });

        #[cfg(feature = "jit2")]
        self.jit_funcs
            .retain(|_, function| Gc::strong_count(function) > 1);

        self.prune_at = (self.closure_interner.len() + self.pure_function_interner.len()) * 2;
    }
}

// What a thread has been asked to do, as bits, since more than one can be
// asked of it at a time and none of them undoes another.
const STOP_REQUESTED: u8 = 1;
const SUSPENDED: u8 = 2;
const INTERRUPTED: u8 = 4;
// An interrupt the thread has yet to raise. It is raised once in a run, so
// that handlers and `dynamic-wind` exits run on the way out, while
// `INTERRUPTED` stays until it is undone and stops each run that starts.
const INTERRUPT_PENDING: u8 = 8;
// The thread's memory budget went over its limit while it ran. Raised once,
// like an interrupt; the budget raises it again each time the thread takes
// more while still over.
#[cfg(feature = "memory-limits")]
const MEMORY_EXHAUSTED: u8 = 16;
// A thread that is debugging has breakpoints or a step to watch for, so the
// debugger looks at each instruction before it runs
const DEBUG_CHECK: u8 = 32;
// A memory profile sampled an allocation this thread made: the next safepoint
// records the Steel code running (`memory_profile`)
#[cfg(feature = "memory-profile")]
const PROFILE_SAMPLE: u8 = 64;
// Interrupted again after the first interrupt was raised: handlers no longer
// see what is raised, so code that catches the interrupt can't keep running
const HARD_INTERRUPT: u8 = 128;

/// Called from inside the allocator, as `memory_exhausted`: asks the thread to
/// record its stack at its next safepoint. Must not allocate or lock.
#[cfg(feature = "memory-profile")]
pub(crate) unsafe fn profile_sample_taken(thread: *mut SteelThread) {
    let flags = &*core::ptr::addr_of!((*thread).synchronizer.state.flags);
    flags.fetch_or(PROFILE_SAMPLE, AtomicOrdering::SeqCst);
    #[cfg(feature = "jit2")]
    {
        let limit = core::ptr::addr_of_mut!((*thread).native_stack_limit);
        core::sync::atomic::AtomicUsize::from_ptr(limit).store(
            crate::values::closed::CHECK_IN_STACK_LIMIT,
            AtomicOrdering::SeqCst,
        );
    }
}

/// Called from inside the allocator, on the thread whose allocation took its
/// budget over the limit, with the thread it is running: asks it to stop at
/// its next safepoint. Must not allocate or lock.
#[cfg(feature = "memory-limits")]
pub(crate) unsafe fn memory_exhausted(thread: *mut SteelThread) {
    let flags = &*core::ptr::addr_of!((*thread).synchronizer.state.flags);
    flags.fetch_or(MEMORY_EXHAUSTED, AtomicOrdering::SeqCst);
    // Gets jitted code out to where the flags are read, as
    // `MutatorState::send_to_safepoint` does
    #[cfg(feature = "jit2")]
    {
        let limit = core::ptr::addr_of_mut!((*thread).native_stack_limit);
        core::sync::atomic::AtomicUsize::from_ptr(limit).store(
            crate::values::closed::CHECK_IN_STACK_LIMIT,
            AtomicOrdering::SeqCst,
        );
    }
}

// The interrupt raised on the thread with these flags, which then no longer has one
// waiting. After a second interrupt it always has one, in case something swallowed it.
fn take_interrupt(flags: &std::sync::atomic::AtomicU8) -> Option<SteelErr> {
    if flags.load(AtomicOrdering::SeqCst) & (INTERRUPT_PENDING | HARD_INTERRUPT) == 0 {
        return None;
    }
    flags.fetch_and(!INTERRUPT_PENDING, AtomicOrdering::SeqCst);
    Some(interrupted())
}

fn interrupted() -> SteelErr {
    SteelErr::new(
        ErrorKind::Generic,
        format!("Thread: {:?} - Interrupted by user", std::thread::current().id()),
    )
}

/// The interrupt waiting for the engine compiling, or else for the thread running. With
/// `take`, a run's is raised once. A compile's stays for every later check: a compile has
/// no handlers to see it first, and a pass that fails falls back to another way.
pub(crate) fn pending_interrupt(take: bool) -> Option<SteelErr> {
    let compiling = crate::compiler::session::COMPILE_INTERRUPTS.with(|x| {
        x.borrow()
            .as_ref()
            .map(|x| x.flags.load(AtomicOrdering::SeqCst) & (INTERRUPTED | HARD_INTERRUPT) != 0)
    });
    if let Some(pending) = compiling {
        return pending.then(interrupted);
    }
    let mutator = crate::values::closed::current_mutator()?;
    let flags = mutator.flags.get()?;
    match take {
        true => take_interrupt(flags),
        false => (flags.load(AtomicOrdering::SeqCst) & (INTERRUPT_PENDING | HARD_INTERRUPT) != 0)
            .then(interrupted),
    }
}

/// See `ThreadStateController::lend_to`
pub(crate) struct Lent {
    parent: ThreadStateController,
    child: ThreadStateController,
    // Let go after `drop` has taken back what came from the parent
    _lent: parking_lot::ArcMutexGuard<parking_lot::RawMutex, ()>,
}

impl Drop for Lent {
    fn drop(&mut self) {
        let flags = Arc::as_ptr(&self.child.flags);
        self.parent
            .spawned
            .lock()
            .unwrap()
            .retain(|x| !core::ptr::eq(x.flags.as_ptr(), flags));
        self.child.resume();
    }
}

/// What interrupts the compile running on this thread, put back as it was when dropped
pub(crate) struct CompileSlot(Option<ThreadStateController>);

impl CompileSlot {
    /// `None` for a run inside a compile, which has interrupts of its own
    pub(crate) fn set(controller: Option<ThreadStateController>) -> Self {
        CompileSlot(crate::compiler::session::COMPILE_INTERRUPTS.with(|x| x.replace(controller)))
    }
}

impl Drop for CompileSlot {
    fn drop(&mut self) {
        let outer = self.0.take();
        crate::compiler::session::COMPILE_INTERRUPTS.with(|x| *x.borrow_mut() = outer);
    }
}

/// What makes a compile stoppable by `controller`'s interrupts, as a run would be: macros
/// run in the kernel's engine, which is lent to it for the compile, and `resume`s with it
/// after. Every compile goes through this, whether the host or running code starts it.
pub(crate) struct CompileGuard {
    // Put back before the kernel is
    _slot: CompileSlot,
    _kernel: Option<Lent>,
}

impl CompileGuard {
    pub(crate) fn enter(controller: ThreadStateController, compiler: &RwLock<Compiler>) -> Self {
        // Only for this compile: engines cloned from this one share the kernel
        let kernel = compiler
            .read()
            .kernel
            .as_ref()
            .map(|kernel| kernel.engine.get_thread_state_controller());
        let _kernel = kernel.and_then(|kernel| controller.lend_to(kernel));
        controller.starting_run();
        CompileGuard {
            _slot: CompileSlot::set(Some(controller)),
            _kernel,
        }
    }

    /// For a compile that code running on `thread` starts
    pub(crate) fn for_thread(thread: &SteelThread) -> Self {
        Self::enter(thread.synchronizer.state.clone(), &thread.compiler)
    }

    /// For what is built once for every engine, like the boot image or a kernel: an
    /// interrupt meant for the engine whose compile set it off would break it for all
    pub(crate) fn uninterrupted() -> CompileSlot {
        CompileSlot::set(Some(ThreadStateController::default()))
    }
}

/// Waits in a builtin until `step` has an answer, raising the thread's interrupt if
/// it gets one meanwhile. `step` blocks until it has an answer or `wake` is called,
/// and can return `None` early to be called again; `wake` is what an interrupt calls
/// to cut its wait short. Outside a run there is nothing to interrupt it.
pub(crate) fn wait_interruptibly<T>(
    wake: impl Fn() + Send + 'static,
    mut step: impl FnMut() -> Option<T>,
) -> Result<T> {
    struct Waking(Arc<crate::values::closed::MutatorState>, Option<Box<dyn Fn() + Send>>);
    impl Drop for Waking {
        fn drop(&mut self) {
            self.0.set_waker(self.1.take());
        }
    }

    let mutator = crate::values::closed::current_mutator();
    let flags = mutator.as_ref().and_then(|x| x.flags.get().cloned());
    // Set before the flags are read, so an interrupt after that finds it. Outside a
    // run it's kept here instead, since dropping it can drop the other end of a
    // channel `step` waits on.
    let wake: Box<dyn Fn() + Send> = Box::new(wake);
    let (_waking, _kept) = match mutator {
        Some(mutator) => {
            let outer = mutator.set_waker(Some(wake));
            (Some(Waking(mutator, outer)), None)
        }
        None => (None, Some(wake)),
    };
    loop {
        if let Some(error) = flags.as_deref().and_then(take_interrupt) {
            return Err(error);
        }
        if let Some(answer) = step() {
            return Ok(answer);
        }
    }
}

#[derive(Clone, Default)]
pub struct ThreadStateController {
    flags: Arc<std::sync::atomic::AtomicU8>,
    // The thread this controls, once it has run something.
    mutator: Arc<std::sync::OnceLock<Arc<crate::values::closed::MutatorState>>>,
    // The threads its thread spawned, which interrupts reach too
    spawned: Arc<Mutex<Vec<Spawned>>>,
    // Held by whoever it's lent to, one at a time
    lending: Arc<parking_lot::Mutex<()>>,
    // Held while an interrupt is sent, which goes on after the thread sees it, so `resume`
    // waits for the rest of it rather than have it reach the next run
    delivering: Arc<parking_lot::Mutex<()>>,
}

// A spawned thread's controller, until the thread and its handles are gone. Only
// controllers hold `mutator`, and a thread's own state holds `flags`.
struct Spawned {
    flags: std::sync::Weak<std::sync::atomic::AtomicU8>,
    mutator: std::sync::Weak<std::sync::OnceLock<Arc<crate::values::closed::MutatorState>>>,
    spawned: std::sync::Weak<Mutex<Vec<Spawned>>>,
    lending: std::sync::Weak<parking_lot::Mutex<()>>,
    delivering: std::sync::Weak<parking_lot::Mutex<()>>,
    // A copy of the thread that runs again on each call (`make_thread`), so `resume`
    // has to reach it, as it does the thread itself
    reused: bool,
}

impl Spawned {
    fn upgrade(&self) -> Option<ThreadStateController> {
        Some(ThreadStateController {
            flags: self.flags.upgrade()?,
            mutator: self.mutator.upgrade()?,
            spawned: self.spawned.upgrade()?,
            lending: self.lending.upgrade()?,
            delivering: self.delivering.upgrade()?,
        })
    }
}

impl ThreadStateController {
    pub fn suspend(&self) {
        self.flags.fetch_or(SUSPENDED, AtomicOrdering::SeqCst);
        self.send_to_safepoint();
    }

    /// Stops the thread at its next safepoint, where its stack can be read,
    /// until `resume_from_safepoint`.
    pub fn pause_for_safepoint(&self) {
        self.mark_paused_for_safepoint();
        self.send_to_safepoint();
    }

    fn mark_paused_for_safepoint(&self) {
        self.flags.fetch_or(STOP_REQUESTED, AtomicOrdering::SeqCst);
    }

    pub fn resume_from_safepoint(&self) {
        self.flags
            .fetch_and(!STOP_REQUESTED, AtomicOrdering::SeqCst);
    }

    /// Undoes `suspend`, leaving an interrupt for the thread to find.
    pub fn unsuspend(&self) {
        self.flags.fetch_and(!SUSPENDED, AtomicOrdering::SeqCst);
    }

    /// Undoes `suspend` and `interrupt`, once an interrupt being sent has been. Not for
    /// the threads its thread spawned: each of those is one run, which an interrupt it
    /// hasn't seen yet still has to stop.
    pub fn resume(&self) {
        let _sent = self.delivering.lock();
        self.flags.fetch_and(
            !(SUSPENDED | INTERRUPTED | INTERRUPT_PENDING | HARD_INTERRUPT),
            AtomicOrdering::SeqCst,
        );
        for reused in self.spawned_where(|x| x.reused) {
            reused.resume();
        }
    }

    /// Raises an error in the thread at its next safepoint, and in each thread it
    /// spawned. Handlers see the first one, so `dynamic-wind` exits run; interrupted
    /// again after that, the thread unwinds past every handler. Until `resume`, each
    /// run the thread starts is interrupted too.
    pub fn interrupt(&self) {
        let _sending = self.delivering.lock();
        let before = self
            .flags
            .fetch_or(INTERRUPTED | INTERRUPT_PENDING, AtomicOrdering::SeqCst);
        if before & INTERRUPTED != 0 && before & INTERRUPT_PENDING == 0 {
            self.flags.fetch_or(HARD_INTERRUPT, AtomicOrdering::SeqCst);
        }
        self.deliver_interrupt();
    }

    // Gets the thread to its interrupt, and passes it on to the threads it spawned.
    // They get the interrupt as it is here: one that went to this thread's handlers
    // goes to theirs too, however many times they were sent it.
    fn deliver_interrupt(&self) {
        self.send_to_safepoint();
        // A builtin of it may be waiting
        if let Some(mutator) = self.mutator.get() {
            mutator.wake();
        }
        let hard = self.flags.load(AtomicOrdering::SeqCst) & HARD_INTERRUPT;
        for spawned in self.spawned_where(|_| true) {
            spawned.flags.fetch_or(
                INTERRUPTED | INTERRUPT_PENDING | hard,
                AtomicOrdering::SeqCst,
            );
            spawned.deliver_interrupt();
        }
    }

    // Whether errors go past handlers, after a second interrupt
    fn hard_interrupted(&self) -> bool {
        self.flags.load(AtomicOrdering::SeqCst) & HARD_INTERRUPT != 0
    }

    // Keeps the controller of a thread this one spawned, forgetting threads that
    // are gone. A thread spawned while this one is interrupted starts interrupted.
    /// Whether it wasn't adopted already
    pub(crate) fn adopt(&self, spawned: ThreadStateController, reused: bool) -> bool {
        let mut threads = self.spawned.lock().unwrap();
        threads.retain(|x| x.mutator.strong_count() > 0);
        // Adopted again, as a kernel's engine is in a compile inside a compile
        if threads
            .iter()
            .any(|x| core::ptr::eq(x.flags.as_ptr(), Arc::as_ptr(&spawned.flags)))
        {
            return false;
        }
        threads.push(spawned.downgrade(reused));
        // After the push, so an interrupt after this load finds it in the list
        let flags = self.flags.load(AtomicOrdering::SeqCst);
        if flags & INTERRUPTED != 0 {
            spawned.flags.fetch_or(
                INTERRUPTED | INTERRUPT_PENDING | (flags & HARD_INTERRUPT),
                AtomicOrdering::SeqCst,
            );
        }
        true
    }

    /// Adopts `child` until the guard is dropped, for a thread this one only uses for a
    /// while, like a kernel's engine other engines share. Its interrupts are its own
    /// again after: none that came from this thread are left on it. Another thread that
    /// wants it waits until then, so neither's interrupts reach the other's use of it.
    pub(crate) fn lend_to(&self, child: ThreadStateController) -> Option<Lent> {
        let flags = Arc::as_ptr(&child.flags);
        if self
            .spawned
            .lock()
            .unwrap()
            .iter()
            .any(|x| core::ptr::eq(x.flags.as_ptr(), flags))
        {
            // Lent already, by a compile this one is inside
            return None;
        }
        let lent = child.lending.lock_arc();
        // Anything left on it isn't this thread's
        child.resume();
        self.adopt(child.clone(), true).then(|| Lent {
            parent: self.clone(),
            child,
            _lent: lent,
        })
    }

    /// Whether its thread waits in a builtin that an interrupt wakes (`wait_interruptibly`),
    /// for tests to interrupt it there rather than after a while
    #[cfg(test)]
    pub(crate) fn is_waiting(&self) -> bool {
        self.mutator.get().is_some_and(|mutator| mutator.is_waiting())
    }

    /// `is_waiting`, for it or a thread it spawned or was lent
    #[cfg(test)]
    pub(crate) fn any_waiting(&self) -> bool {
        self.is_waiting() || self.spawned_waiting()
    }

    /// `is_waiting`, for a thread it spawned or was lent
    #[cfg(test)]
    pub(crate) fn spawned_waiting(&self) -> bool {
        self.spawned_where(|_| true).iter().any(|child| child.any_waiting())
    }

    fn spawned_where(&self, keep: impl Fn(&Spawned) -> bool) -> Vec<ThreadStateController> {
        self.spawned
            .lock()
            .unwrap()
            .iter()
            .filter(|x| keep(x))
            .filter_map(Spawned::upgrade)
            .collect()
    }

    #[cfg(test)]
    pub(crate) fn spawned_len(&self) -> usize {
        self.spawned.lock().unwrap().len()
    }

    fn downgrade(&self, reused: bool) -> Spawned {
        Spawned {
            flags: Arc::downgrade(&self.flags),
            mutator: Arc::downgrade(&self.mutator),
            spawned: Arc::downgrade(&self.spawned),
            lending: Arc::downgrade(&self.lending),
            delivering: Arc::downgrade(&self.delivering),
            reused,
        }
    }

    // Called as an outermost run starts. An interrupt that hasn't been
    // undone stops it too.
    fn starting_run(&self) {
        if self.flags.load(AtomicOrdering::Relaxed) & INTERRUPTED != 0 {
            self.flags
                .fetch_or(INTERRUPT_PENDING, AtomicOrdering::SeqCst);
        }
    }

    // Jitted code doesn't look at the flags. This gets a thread that is in
    // some out to where it does.
    fn send_to_safepoint(&self) {
        if let Some(mutator) = self.mutator.get() {
            mutator.send_to_safepoint();
        }
    }

    // Called by the thread itself as it starts a run. A request made before
    // the run started found no thread to send anywhere.
    #[inline]
    fn entered(
        &self,
        running: &crate::values::closed::Running,
        #[allow(unused)] thread: *mut SteelThread,
    ) {
        if self.mutator.get().is_none() {
            let _ = self.mutator.set(running.state().clone());
        }
        // For builtins that wait to find interrupts
        if running.state().flags.get().is_none() {
            let _ = running.state().flags.set(self.flags.clone());
        }
        #[cfg(feature = "jit2")]
        if self.flags.load(AtomicOrdering::SeqCst) != 0 {
            unsafe {
                (*thread).native_stack_limit = crate::values::closed::CHECK_IN_STACK_LIMIT;
            }
        }
    }
}

#[derive(Clone)]
pub(crate) struct ThreadContext {
    pub(crate) ctx: std::sync::Weak<AtomicPtr<SteelThread>>,
    pub(crate) handle: SteelVal,
}

#[derive(Clone)]
pub struct Synchronizer {
    // All of the threads that have been created
    // from the root of the runtime. Since we're now operating
    // in a world in which these kinds of threads might basically
    // share memory space, we probably need to handle this
    pub(crate) threads: Arc<Mutex<Vec<ThreadContext>>>,
    // How many threads have ever been registered. With only one, nobody
    // reads the published context, so safepoints can skip publishing it.
    registered: Arc<std::sync::atomic::AtomicUsize>,
    // The signal to actually tell all the threads to stop
    pub(crate) state: ThreadStateController,

    // If we're at a safe point, then this will include a _live_ pointer
    // to the context. Once we exit the safe point, we're done.
    pub(crate) ctx: Arc<AtomicPtr<SteelThread>>,

    spawned_via_make_thread: bool,

    // The arguments of the builtins running on this thread, which are off the
    // stack while they run. See `BuiltinArguments`.
    pub(crate) builtin_arguments: BuiltinArguments,
}

/// Where the arguments of each builtin running on a thread are, and how many
/// there are, innermost last.
///
/// A builtin's arguments are moved off the stack before it runs. One that calls
/// back into Steel, like `#%prim.transduce`, can then be holding the only
/// reference to a box or a mutable vector while the code it calls collects,
/// so collections treat these as roots too.
///
/// A copy of a thread starts with none, since the builtins in it are the
/// original thread's and their arguments are in its frames.
#[derive(Default)]
pub(crate) struct BuiltinArguments(Vec<(usize, usize)>);

impl Clone for BuiltinArguments {
    fn clone(&self) -> Self {
        Self::default()
    }
}

impl BuiltinArguments {
    /// The values. Their owners are still running, so the slices are live.
    pub(crate) fn values(&self) -> impl Iterator<Item = &SteelVal> {
        self.0.iter().flat_map(|&(address, len)| unsafe {
            core::slice::from_raw_parts(address as *const SteelVal, len).iter()
        })
    }
}

// Removes a builtin's arguments from `BuiltinArguments` when it returns, or
// unwinds.
struct HeldArguments(*mut Vec<(usize, usize)>);

impl Drop for HeldArguments {
    fn drop(&mut self) {
        unsafe { (*self.0).pop() };
    }
}

// TODO: Until I figure out how to note have this be the case
unsafe impl Sync for Synchronizer {}
unsafe impl Send for Synchronizer {}

impl Synchronizer {
    pub fn new() -> Self {
        Self {
            threads: Arc::new(Mutex::new(Vec::new())),
            registered: Arc::new(std::sync::atomic::AtomicUsize::new(0)),
            state: ThreadStateController::default(),
            ctx: Arc::new(AtomicPtr::new(core::ptr::null_mut())),
            spawned_via_make_thread: false,
            builtin_arguments: BuiltinArguments::default(),
        }
    }

    pub(crate) fn register(&self, context: ThreadContext) {
        self.announce();
        self.register_announced(context);
    }

    /// Counts a thread before it starts, so the thread starting it publishes
    /// itself at safepoints from here on. The new thread can collect before
    /// it is registered.
    pub(crate) fn announce(&self) {
        let before = self
            .registered
            .fetch_add(1, std::sync::atomic::Ordering::SeqCst);
        if before > 0 {
            crate::values::closed::share_cells();
        }
    }

    /// Registers a thread already counted by `announce`.
    pub(crate) fn register_announced(&self, context: ThreadContext) {
        if let Some(slot) = context.ctx.upgrade() {
            crate::values::closed::register_mutator(&slot);
        }

        // Forget exited threads whose handle nothing else holds. They can't be
        // joined, and keeping them keeps what they returned.
        let forgotten = {
            let mut threads = self.threads.lock().unwrap();
            let mut forgotten = Vec::new();
            let mut index = 0;
            while index < threads.len() {
                let thread = &threads[index];
                let exited = thread.ctx.strong_count() == 0;
                let unheld =
                    matches!(&thread.handle, SteelVal::Custom(c) if Gc::strong_count(c) == 1);
                if exited && unheld {
                    forgotten.push(threads.swap_remove(index));
                } else {
                    index += 1;
                }
            }
            threads.push(context);
            forgotten
        };

        // Dropped outside the lock, since this drops what they returned.
        drop(forgotten);
    }

    #[inline(always)]
    fn has_other_threads(&self) -> bool {
        self.registered.load(std::sync::atomic::Ordering::SeqCst) > 1
    }

    pub(crate) unsafe fn maybe_call_per_ctx(
        &self,
        mut func: impl FnMut(&mut SteelThread),
        timeout_ms: u128,
    ) {
        let guard = self.threads.lock().unwrap();

        // IMPORTANT - This needs to be all threads except the currently
        // executing one.
        for ThreadContext { ctx, handle } in guard.iter() {
            if let Some(ctx) = ctx.upgrade() {
                if Arc::ptr_eq(&ctx, &self.ctx) {
                    continue;
                }

                let now = crate::time::Instant::now();

                // TODO: Have to use a condvar
                while now.elapsed().as_millis() < timeout_ms {
                    if let Some(ctx) =
                        std::ptr::NonNull::new(ctx.load(AtomicOrdering::SeqCst)).map(|x| x.as_ptr())
                    {
                        unsafe {
                            let live_ctx = &mut (*ctx);
                            (func)(live_ctx)
                        }

                        break;
                    } else {
                        if let SteelVal::Custom(c) = &handle {
                            if let Some(inner) =
                                as_underlying_type::<ThreadHandle>(c.read().as_ref())
                            {
                                if let Some(forked_thread_handle) = &inner.forked_thread_handle {
                                    if let Some(upgraded) = forked_thread_handle.upgrade() {
                                        if let Ok(mut live_ctx) = upgraded.try_lock() {
                                            (func)(&mut live_ctx);

                                            break;
                                        }
                                    }
                                }
                            }
                        }

                        // TODO:
                        // If the thread was spawned via the make_thread function,
                        // then we need to check if that thread is even running to begin with.

                        // Let the thread run to its safepoint. A scheduler that
                        // doesn't preempt (Hermit) would never get it there
                        // while this spins; on one core Linux only does once
                        // the spinning thread's time slice runs out.
                        std::thread::yield_now();
                    }
                }
            } else {
                continue;
            }
        }
    }

    pub(crate) unsafe fn call_per_ctx(&self, mut func: impl FnMut(&mut SteelThread)) {
        let guard = self.threads.lock().unwrap();

        // IMPORTANT - This needs to be all threads except the currently
        // executing one.
        for ThreadContext { ctx, handle } in guard.iter() {
            'inner: loop {
                if let Some(ctx) = ctx.upgrade() {
                    if Arc::ptr_eq(&ctx, &self.ctx) {
                        break 'inner;
                    }

                    if let Some(ctx) =
                        std::ptr::NonNull::new(ctx.load(AtomicOrdering::SeqCst)).map(|x| x.as_ptr())
                    {
                        unsafe {
                            let live_ctx = &mut (*ctx);
                            (func)(live_ctx)
                        }

                        break 'inner;
                    } else {
                        if let SteelVal::Custom(c) = &handle {
                            if let Some(inner) =
                                as_underlying_type::<ThreadHandle>(c.read().as_ref())
                            {
                                if let Some(forked_thread_handle) = &inner.forked_thread_handle {
                                    if let Some(upgraded) = forked_thread_handle.upgrade() {
                                        if let Ok(mut live_ctx) = upgraded.try_lock() {
                                            (func)(&mut live_ctx);

                                            break 'inner;
                                        }
                                    }
                                }
                            }
                        }

                        // Let the thread run to its safepoint, as above
                        std::thread::yield_now();
                    }
                } else {
                    break 'inner;
                }
            }
        }
    }

    /// Waits for every other thread to stop. Nothing is marked before this,
    /// since a thread still running could move a value off its stack into a
    /// cell the mark has already walked.
    pub(crate) fn wait_for_threads(&self) {
        let guard = self.threads.lock().unwrap();

        for ThreadContext { ctx, handle } in guard.iter() {
            loop {
                let Some(ctx) = ctx.upgrade() else {
                    break;
                };
                if Arc::ptr_eq(&ctx, &self.ctx) || !ctx.load(AtomicOrdering::SeqCst).is_null() {
                    break;
                }

                // An idle `make-thread` thread is scanned through its handle
                if let SteelVal::Custom(c) = &handle {
                    if let Some(inner) = as_underlying_type::<ThreadHandle>(c.read().as_ref()) {
                        let idle = inner
                            .forked_thread_handle
                            .as_ref()
                            .and_then(|forked| forked.upgrade())
                            .is_some_and(|forked| forked.try_lock().is_ok());
                        if idle {
                            break;
                        }
                    }
                }

                std::thread::yield_now();
            }
        }
    }

    pub(crate) unsafe fn enumerate_stacks(
        &mut self,
        context: &mut impl crate::values::closed::RootSink,
    ) {
        // TODO: Continue...
        let guard = self.threads.lock().unwrap();

        // Wait for all the threads to be legal
        for ThreadContext { ctx, handle } in guard.iter() {
            // What a finished thread returned is kept in its handle
            context.root(crate::values::closed::RootKind::ThreadHandle, handle);

            loop {
                if let Some(ctx) = ctx.upgrade() {
                    // Don't pause myself, enter safepoint from main thread?
                    if Arc::ptr_eq(&ctx, &self.ctx) {
                        break;
                    }

                    // TODO: Have to use a condvar
                    if let Some(ctx) =
                        std::ptr::NonNull::new(ctx.load(AtomicOrdering::SeqCst)).map(|x| x.as_ptr())
                    {
                        log::debug!("Sweeping other threads");

                        unsafe {
                            let live_ctx = &(*ctx);
                            for value in &live_ctx.stack {
                                context.root(crate::values::closed::RootKind::OtherThread, value);
                            }

                            for frame in &live_ctx.stack_frames {
                                for value in frame.function.captures() {
                                    context.root(crate::values::closed::RootKind::OtherThread, value);
                                }
                            }

                            for value in live_ctx.current_frame.function.captures() {
                                context.root(crate::values::closed::RootKind::OtherThread, value);
                            }

                            for value in &live_ctx.thread_local_storage {
                                context.root(crate::values::closed::RootKind::OtherThread, value);
                            }

                            for value in &live_ctx.pending_roots {
                                context.root(crate::values::closed::RootKind::OtherThread, value);
                            }

                            for value in live_ctx.synchronizer.builtin_arguments.values() {
                                context.root(crate::values::closed::RootKind::OtherThread, value);
                            }

                            if let Some((continuation, value)) = &live_ctx.escaping {
                                context.root(crate::values::closed::RootKind::OtherThread, continuation);
                                context.root(crate::values::closed::RootKind::OtherThread, value);
                            }

                            context.flush();
                        }

                        break;
                    } else {
                        if let SteelVal::Custom(c) = &handle {
                            if let Some(inner) =
                                as_underlying_type::<ThreadHandle>(c.read().as_ref())
                            {
                                if let Some(forked_thread_handle) = &inner.forked_thread_handle {
                                    if let Some(upgraded) = forked_thread_handle.upgrade() {
                                        if let Ok(live_ctx) = upgraded.try_lock() {
                                            for value in &live_ctx.stack {
                                                context.root(crate::values::closed::RootKind::OtherThread, value);
                                            }

                                            for frame in &live_ctx.stack_frames {
                                                for value in frame.function.captures() {
                                                    context.root(crate::values::closed::RootKind::OtherThread, value);
                                                }
                                            }

                                            for value in live_ctx.current_frame.function.captures()
                                            {
                                                context.root(crate::values::closed::RootKind::OtherThread, value);
                                            }

                                            for value in &live_ctx.thread_local_storage {
                                                context.root(crate::values::closed::RootKind::OtherThread, value);
                                            }

                                            for value in &live_ctx.pending_roots {
                                                context.root(crate::values::closed::RootKind::OtherThread, value);
                                            }

                                            for value in
                                                live_ctx.synchronizer.builtin_arguments.values()
                                            {
                                                context.root(crate::values::closed::RootKind::OtherThread, value);
                                            }

                                            if let Some((continuation, value)) = &live_ctx.escaping
                                            {
                                                context.root(crate::values::closed::RootKind::OtherThread, continuation);
                                                context.root(crate::values::closed::RootKind::OtherThread, value);
                                            }

                                            context.flush();

                                            break;
                                        }
                                    }
                                }
                            }
                        }
                    }
                } else {
                    break;
                }
            }
        }
    }

    /// Stops all threads within the context of this virtual machine, and
    /// waits for all of those threads to stop before continuing on.
    pub fn stop_threads(&mut self) {
        // This thread is the one collecting, so it is told nothing.
        self.state.mark_paused_for_safepoint();

        // Stop other threads, wait until we've gathered acknowledgements
        self.threads.lock().unwrap().iter().for_each(|x| {
            if let SteelVal::Custom(c) = &x.handle {
                if let Some(inner) = as_underlying_type::<ThreadHandle>(c.read().as_ref()) {
                    if Arc::ptr_eq(&inner.thread_state_manager.flags, &self.state.flags) {
                        return;
                    }
                    inner.thread_state_manager.pause_for_safepoint();
                }
            }
        });
    }

    pub fn resume_threads(&mut self) {
        self.state.resume_from_safepoint();

        // Go through, and resume all of the threads
        self.threads.lock().unwrap().iter().for_each(|x| {
            if let SteelVal::Custom(c) = &x.handle {
                if let Some(inner) = as_underlying_type::<ThreadHandle>(c.read().as_ref()) {
                    inner.thread_state_manager.resume_from_safepoint();
                    inner.thread.unpark();
                }
            }
        });
    }
}

impl SteelThread {
    pub fn new(compiler: alloc::sync::Arc<RwLock<Compiler>>) -> SteelThread {
        let synchronizer = Synchronizer::new();
        let weak_ctx = Arc::downgrade(&synchronizer.ctx);

        // Get a handle to the current thread?
        let handle = ThreadHandle {
            handle: Mutex::new(None),
            thread: std::thread::current(),
            thread_state_manager: synchronizer.state.clone(),
            forked_thread_handle: None,
            finished: None,
            result: Default::default(),
        }
        .into_steelval()
        .unwrap();

        // TODO: Entering safepoint should happen often
        // for the main thread?
        synchronizer.register(ThreadContext {
            ctx: weak_ctx,
            handle,
        });

        #[cfg(feature = "jit2")]
        let mut jit = crate::jit2::cgen::JIT::default();
        #[cfg(feature = "jit2")]
        let trampoline = unsafe { std::mem::transmute(jit.compile_trampoline()) };

        SteelThread {
            global_env: Env::root(),
            stack: Stack::with_capacity(128),

            #[cfg(feature = "dynamic")]
            profiler: OpCodeOccurenceProfiler::new(),

            function_interner: FunctionInterner::default(),
            // _super_instructions: Vec::new(),
            heap: Arc::new(parking_lot::Mutex::new(Heap::new())),
            runtime_options: RunTimeOptions::new(),
            stack_frames: Stack::with_capacity(128),
            current_frame: StackFrame::main(),
            // Should probably just have this be Option<ConstantMap> - but then every time we look up
            // something we'll have to deal with the fact that its wrapped in an option. Another options
            // Would just have all programs compiled in this thread just share a constant map. For now,
            // we'll have each thread default to an empty constant map, and replace it with the map bundled
            // with the executables
            constant_map: DEFAULT_CONSTANT_MAP.with(|x| x.clone()),
            synchronizer,
            thread_local_storage: steel_vec::Vec::new(),
            thread_local_slots: Arc::new(std::sync::atomic::AtomicUsize::new(0)),
            pending_roots: Vec::new(),
            native_entries: Vec::new(),
            native_entries_made: 0,
            native_callers: Vec::new(),
            native_entry_prefix: next_native_entry_prefix(),
            escaping: None,
            entered_roots: Vec::new(),
            received_functions: rustc_hash::FxHashMap::default(),
            received_globals: rustc_hash::FxHashMap::default(),
            compiler,
            id: EngineId::new(),

            // Only incur the cost of the actual safepoint behavior
            // if multiple threads are enabled
            safepoints_enabled: true,

            #[cfg(feature = "jit2")]
            jit: Arc::new(Mutex::new(jit)),

            module_context: Vec::new(),

            #[cfg(feature = "jit2")]
            trampoline,

            #[cfg(feature = "jit2")]
            native_stack_anchor: 0,

            #[cfg(feature = "jit2")]
            native_stack_limit: 0,

            recording: Default::default(),
            replaying: Default::default(),

            #[cfg(feature = "memory-limits")]
            memory_budget: None,
            #[cfg(feature = "memory-limits")]
            threads: crate::memory::Threads::new(None),

            debugging: crate::config::config().debugging,
            debug_session: None,
            step: None,
            places: Vec::new(),
            in_stop: false,
            #[cfg(feature = "jit2")]
            debug_bodies: rustc_hash::FxHashMap::default(),
        }
    }

    /// Turns the debugger's check before each instruction on or off
    pub(crate) fn set_debug_check(&mut self, on: bool) {
        let flags = &self.synchronizer.state.flags;
        if on {
            flags.fetch_or(DEBUG_CHECK, AtomicOrdering::SeqCst);
        } else if flags.load(AtomicOrdering::Relaxed) & DEBUG_CHECK != 0 {
            flags.fetch_and(!DEBUG_CHECK, AtomicOrdering::SeqCst);
        }
    }

    #[inline(always)]
    fn local_set(&mut self, idx: usize, val: SteelVal) -> Result<SteelVal> {
        self.global_env.repl_set_idx(idx, val)
    }

    fn global_name(&self, index: usize) -> String {
        self.compiler
            .read()
            .symbol_map
            .values()
            .get(index)
            .map(|x| {
                // A transformer's global is `#%phase1-var:<env>:<name>`
                let name = x.resolve();
                let name = name
                    .strip_prefix("#%phase1-var:")
                    .and_then(|x| x.rsplit_once(':'))
                    .map_or(name, |x| x.1);
                crate::compiler::passes::begin::written_name(name)
            })
            .unwrap_or_default()
    }

    // A global read before its define ran
    #[cold]
    pub(crate) fn free_identifier(&self, index: usize) -> SteelErr {
        SteelErr::new(
            ErrorKind::Generic,
            format!(
                "{}: undefined; cannot reference an identifier before its definition",
                self.global_name(index)
            ),
        )
    }

    // The global's value, or an error if its define hasn't run
    #[inline(always)]
    pub(crate) fn defined_global(&self, index: usize) -> Result<SteelVal> {
        self.global_env
            .repl_maybe_lookup_idx(index)
            .ok_or_else(|| self.free_identifier(index))
    }

    // `set!` of a global, which has to be defined first
    pub(crate) fn set_global(&mut self, index: usize, value: SteelVal) -> Result<SteelVal> {
        let old = if self.safepoints_enabled {
            #[cfg(feature = "sync")]
            {
                self.with_locked_env(|_, env| env.set_defined_idx(index, value))
            }

            #[cfg(not(feature = "sync"))]
            self.with_locked_env(|this| this.global_env.repl_set_defined_idx(index, value))
        } else {
            self.global_env.repl_set_defined_idx(index, value)
        };

        old.ok_or_else(|| {
            SteelErr::new(
                ErrorKind::Generic,
                format!(
                    "{}: assignment disallowed; cannot set variable before its definition",
                    self.global_name(index)
                ),
            )
        })
    }

    #[cfg(feature = "sync")]
    pub(crate) fn with_locked_env<T, F: FnOnce(&mut Self, &mut SharedVectorWrapper) -> T>(
        &mut self,
        thunk: F,
    ) -> T {
        // A collection stops every thread as well, and two threads each
        // waiting for the other to stop would wait forever. The collector
        // holds the heap's lock, so with it held here there is only one of
        // the two at a time, and the wait for it is at a safepoint.
        let _one_at_a_time = self.lock_heap_holding(&[]);
        self.with_locked_env_holding_heap(thunk)
    }

    /// `with_locked_env` for a caller that has the heap's lock already.
    #[cfg(feature = "sync")]
    pub(crate) fn with_locked_env_holding_heap<
        T,
        F: FnOnce(&mut Self, &mut SharedVectorWrapper) -> T,
    >(
        &mut self,
        thunk: F,
    ) -> T {
        self.synchronizer.stop_threads();

        let mut env = self.global_env.drain_env();

        unsafe {
            self.synchronizer.call_per_ctx(|thread| {
                thread.global_env.default_env();
            });
        }

        let out = thunk(self, &mut env);

        unsafe {
            self.synchronizer.call_per_ctx(|thread| {
                thread.global_env.update_env(env.clone());
            });
        }

        self.global_env.update_env(env);

        // log::info!("Resuming threads...");

        // Resume.
        // Apply these to all of the things.
        self.synchronizer.resume_threads();
        // log::info!("Threads resumed.");

        out
    }

    #[cfg(not(feature = "sync"))]
    pub(crate) fn with_locked_env<T, F: FnOnce(&mut Self) -> T>(&mut self, thunk: F) -> T {
        thunk(self)
    }

    // Takes back the context published for other threads to read, once none
    // of them wants this thread stopped. `suspended` also waits out a suspend
    // that hasn't been interrupted.
    fn leave_safepoint(&self, suspended: bool) {
        let flags = &self.synchronizer.state.flags;
        loop {
            loop {
                let found = flags.load(AtomicOrdering::SeqCst);
                let wait = found & STOP_REQUESTED != 0
                    || (suspended && found & SUSPENDED != 0 && found & INTERRUPTED == 0);
                if !wait {
                    break;
                }
                // Only park the thread if we actually have the ability to unpark it
                if !self.synchronizer.spawned_via_make_thread {
                    std::thread::park();
                }
            }

            self.synchronizer
                .ctx
                .store(core::ptr::null_mut(), AtomicOrdering::SeqCst);

            // A thread that asked just now may have read the context before
            // it was taken back, and be reading the stack.
            if flags.load(AtomicOrdering::SeqCst) & STOP_REQUESTED == 0 {
                break;
            }
            self.synchronizer
                .ctx
                .store(self as *const _ as *mut _, AtomicOrdering::SeqCst);
        }
    }

    // The call may have already left the safepoint, see
    // `leave_safepoint_early`.
    #[inline(always)]
    fn finish_safepoint(&self) {
        self.leave_safepoint_early();
    }

    // `enter_safepoint` for a caller that only has a shared reference.
    fn at_safepoint<T>(&self, finish: impl FnOnce() -> T) -> T {
        let publish = cfg!(feature = "sync")
            && self.safepoints_enabled
            && self.synchronizer.has_other_threads();

        if publish {
            self.synchronizer
                .ctx
                .store(self as *const _ as *mut _, AtomicOrdering::SeqCst);
        }

        let res = finish();

        if publish {
            self.finish_safepoint();
        }

        res
    }

    /// See `closed::leave_safepoint_for_cells`.
    pub(crate) fn leave_safepoint_early(&self) {
        if !self.synchronizer.ctx.load(AtomicOrdering::SeqCst).is_null() {
            self.leave_safepoint(false);
        }
    }

    /// Takes the heap's lock in order to allocate something that will hold
    /// `held`.
    ///
    /// The thread that has the lock may be collecting, and waiting for this
    /// one to stop, so unless the lock is free it is waited for at a
    /// safepoint. `held` is not on the stack any more, and is kept where
    /// that collection can find it.
    pub(crate) fn lock_heap_holding(
        &mut self,
        held: &[SteelVal],
    ) -> parking_lot::ArcMutexGuard<parking_lot::RawMutex, Heap> {
        if let Some(heap) = self.heap.try_lock_arc() {
            return heap;
        }

        self.enter_safepoint_holding(held, |thread| thread.heap.lock_arc())
    }

    /// `enter_safepoint_once` for native code that holds `held` somewhere
    /// other than the stack, such as arguments that were passed to it in
    /// registers. They are kept where another thread's collection can find
    /// them for as long as this thread can be read.
    pub(crate) fn enter_safepoint_holding<T>(
        &mut self,
        held: &[SteelVal],
        finish: impl FnOnce(&SteelThread) -> T,
    ) -> T {
        let publish = cfg!(feature = "sync")
            && self.safepoints_enabled
            && self.synchronizer.has_other_threads();

        // Copies of the values and not references to them, so they are
        // forgotten below and never dropped. Calls nest, and each takes
        // away only its own.
        let outer = self.pending_roots.len();
        if publish {
            self.pending_roots.reserve(held.len());
            unsafe {
                core::ptr::copy_nonoverlapping(
                    held.as_ptr(),
                    self.pending_roots.as_mut_ptr().add(outer),
                    held.len(),
                );
                self.pending_roots.set_len(outer + held.len());
            }

            // Release is enough: a thread that sees the context reads what
            // this one wrote before it. The ordering that matters is on the
            // way out, see `leave_safepoint`.
            let ptr = self as _;
            self.synchronizer.ctx.store(ptr, AtomicOrdering::Release);
        }

        let res = finish(self);

        if publish {
            self.finish_safepoint();
            unsafe { self.pending_roots.set_len(outer) };
        }

        res
    }

    // Allow this thread to be available for garbage collection
    // during the duration of the provided thunk
    #[inline(always)]
    pub fn enter_safepoint<T>(&mut self, mut finish: impl FnMut(&SteelThread) -> T) -> T {
        let publish = cfg!(feature = "sync")
            && self.safepoints_enabled
            && self.synchronizer.has_other_threads();

        if publish {
            // Release is enough: a thread that sees the context reads what
            // this one wrote before it. The ordering that matters is on the
            // way out, see `leave_safepoint`.
            let ptr = self as _;
            self.synchronizer.ctx.store(ptr, AtomicOrdering::Release);
        }

        let res = finish(self);

        if publish {
            self.finish_safepoint();
        }

        res
    }

    pub fn enter_safepoint_once(
        &mut self,
        finish: impl FnOnce(&SteelThread) -> Result<SteelVal>,
    ) -> Result<SteelVal> {
        let publish = cfg!(feature = "sync")
            && self.safepoints_enabled
            && self.synchronizer.has_other_threads();

        if publish {
            // Release is enough: a thread that sees the context reads what
            // this one wrote before it. The ordering that matters is on the
            // way out, see `leave_safepoint`.
            let ptr = self as _;
            self.synchronizer.ctx.store(ptr, AtomicOrdering::Release);
        }

        let res = finish(self);

        if publish {
            self.finish_safepoint();
        }

        res
    }

    // If you want to explicitly turn off contracts, you can do so
    // Hands back what deep recursion grew the stacks to, once a run is over, so
    // the memory doesn't stay with the engine (or its budget, which would stay
    // over its limit)
    fn release_grown_stacks(&mut self) {
        // Under a memory limit, a small one could stay over it with far less
        #[cfg(feature = "memory-limits")]
        let grown = if self.memory_budget.is_some() { 1 << 10 } else { 1 << 16 };
        #[cfg(not(feature = "memory-limits"))]
        let grown = 1 << 16;
        if self.stack.is_empty() && self.stack.capacity() > grown {
            self.stack = Stack::with_capacity(128);
        }
        if self.stack_frames.is_empty() && self.stack_frames.capacity() > grown {
            self.stack_frames = Stack::with_capacity(128);
        }
    }

    /// Makes the stacks again inside the memory budget. A block stays charged to the
    /// budget it was made in, and the stacks were made before the budget, so as they
    /// grew nothing would count them: deep recursion went on past any limit. Only
    /// while they're empty, between runs, since jitted code holds on to them.
    #[cfg(feature = "memory-limits")]
    pub(crate) fn charge_stacks(&mut self) {
        let Some(budget) = &self.memory_budget else {
            return;
        };
        let _scope = budget.scope();
        if self.stack.is_empty() {
            self.stack = Stack::with_capacity(128);
        }
        if self.stack_frames.is_empty() {
            self.stack_frames = Stack::with_capacity(128);
        }
    }

    pub fn with_contracts(&mut self, contracts: bool) -> &mut Self {
        self.runtime_options.contracts_on = contracts;
        self
    }

    pub fn insert_binding(&mut self, idx: usize, value: SteelVal) {
        let _ = self.enter_safepoint(|thread| thread.heap.lock_arc());

        #[cfg(feature = "sync")]
        self.with_locked_env(move |_, env| {
            env.repl_define_idx(idx, value);
        });

        #[cfg(not(feature = "sync"))]
        self.with_locked_env(move |this| {
            this.global_env.repl_define_idx(idx, value);
        });
    }

    pub fn extract_value(&self, idx: usize) -> Option<SteelVal> {
        // self.global_env.extract(idx)
        self.global_env.repl_maybe_lookup_idx(idx)
    }

    // Run the executable
    // Frees the slots of shadowed and lifted globals that no code that can
    // still run names, once enough have been made. `pending` is a program
    // about to run.
    pub(crate) fn recycle_global_slots(&mut self, pending: &[InstructionPointer<[DenseInstruction]>]) {
        #[cfg(feature = "jit2")]
        let code_grew = crate::jit2::units::collection_due();
        #[cfg(not(feature = "jit2"))]
        let code_grew = false;
        if !code_grew && !self.compiler.read().symbol_map.free_list.should_collect() {
            return;
        }

        // A finished compile job holds its function until it is dropped here
        #[cfg(feature = "jit2")]
        jit::drop_returned_background_jobs();
        // Counts are read below, and other threads' decrements wait in a queue
        // until this one merges them
        #[cfg(feature = "biased")]
        steel_rc::QueueHandle::run_explicit_merge();

        let _heap_lock = self.enter_safepoint(|thread| thread.heap.lock_arc());

        #[cfg(feature = "sync")]
        self.with_locked_env_holding_heap(|ctx, env| {
            crate::steel_vm::engine::recycle_shadowed_slots(
                ctx.global_env.id,
                env.0.as_mut_slice(),
                &mut ctx.function_interner,
                &mut ctx.compiler.write(),
                pending,
                #[cfg(feature = "jit2")]
                ctx.native_stack_anchor,
            )
        });

        #[cfg(not(feature = "sync"))]
        self.with_locked_env(|ctx| {
            crate::steel_vm::engine::recycle_shadowed_slots(
                ctx.global_env.id,
                &mut ctx.global_env.bindings_vec,
                &mut ctx.function_interner,
                &mut ctx.compiler.write(),
                pending,
                #[cfg(feature = "jit2")]
                ctx.native_stack_anchor,
            )
        });
    }

    pub fn run_executable(&mut self, program: &Executable) -> Result<Vec<SteelVal>> {
        let Executable {
            instructions,
            constant_map,
            spans,
            ..
        } = program;

        // The forms yet to run name globals too, for a collection an `eval`
        // starts part way through
        {
            let _environment =
                crate::values::functions::EnvironmentScope::enter(self.global_env.id);
            for form in instructions {
                crate::values::functions::register_body(form);
            }
        }

        self.constant_map = constant_map.clone();

        // dbg!(&self.stack);
        // dbg!(&self.stack_frames);
        // dbg!(&self.current_frame);

        let result = instructions
            .iter()
            .zip(spans.iter())
            .map(|x| {
                let result = self.execute(
                    InstructionPointer::clone(x.0),
                    constant_map.clone(),
                    Shared::clone(x.1),
                );
                #[cfg(feature = "jit2")]
                jit::settle_after_top_level_form();
                result
            })
            .collect();

        // self.constant_map = DEFAULT_CONSTANT_MAP.with(|x| x.clone());

        #[cfg(feature = "op-code-profiling")]
        super::profiling::profiling_report();

        result
    }

    #[allow(unused)]
    pub fn call_fn_from_mut_slice(
        &mut self,
        function: SteelVal,
        args: &mut [SteelVal],
    ) -> Result<SteelVal> {
        let constants = self.compiler.read().constant_map.clone();

        self.call_function_from_mut_slice(constants, function, args)
    }

    pub(crate) fn call_function_from_mut_slice(
        &mut self,
        constant_map: ConstantMap,
        function: SteelVal,
        args: &mut [SteelVal],
    ) -> Result<SteelVal> {
        match function {
            SteelVal::FuncV(func) => func(args).map_err(|x| x.set_span_if_none(Span::default())),
            SteelVal::BoxedFunction(func) => {
                func.func()(args).map_err(|x| x.set_span_if_none(Span::default()))
            }
            // SteelVal::ContractedFunction(cf) => {
            //     let arg_vec: Vec<_> = args.into_iter().collect();
            //     cf.apply(arg_vec, cur_inst_span, self)
            // }
            SteelVal::MutFunc(func) => func(args).map_err(|x| x.set_span_if_none(Span::default())),
            // SteelVal::BuiltIn(func) => {
            //     let arg_vec: Vec<_> = args.into_iter().collect();
            //     func(self, &arg_vec).map_err(|x| x.set_span_if_none(*cur_inst_span))
            // }
            SteelVal::CustomStruct(ref s) => {
                if let Some(procedure) = s.maybe_proc() {
                    if let SteelVal::HeapAllocated(h) = procedure {
                        self.call_function_from_mut_slice(constant_map, h.get(), args)
                    } else {
                        self.call_function_from_mut_slice(constant_map, procedure.clone(), args)
                    }
                } else {
                    stop!(TypeMismatch => format!("application not a procedure: {function}"))
                }
            }
            SteelVal::MutableStruct(ref s) => {
                if let Some(procedure) = s.maybe_proc() {
                    self.call_function_from_mut_slice(constant_map, procedure, args)
                } else {
                    stop!(TypeMismatch => format!("application not a procedure: {function}"))
                }
            }

            SteelVal::Closure(closure) => {
                // Create phony span vec
                let spans = closure
                    .body_exp()
                    .iter()
                    .map(|_| Span::default())
                    .collect::<Vec<_>>();

                let this_thread = self as *mut SteelThread;
                let _environment =
                    crate::values::functions::EnvironmentScope::enter(self.global_env.id);
                let _running =
                    crate::values::closed::enter_mutator(&self.synchronizer.ctx, this_thread);
                self.synchronizer.state.entered(&_running, this_thread);
                let mut vm_instance = VmCore::new_unchecked(
                    // Shared::new([]),
                    RootedInstructions::new(THE_EMPTY_INSTRUCTION_SET.with(|x| x.clone())),
                    constant_map,
                    self,
                    &spans,
                );

                vm_instance.call_with_args(&closure, args.iter().cloned())
            }
            _ => {
                stop!(TypeMismatch => format!("application not a procedure: {function}"))
            }
        }
    }

    pub(crate) fn call_function(
        &mut self,
        constant_map: ConstantMap,
        function: SteelVal,
        mut args: Vec<SteelVal>,
    ) -> Result<SteelVal> {
        match function {
            SteelVal::FuncV(func) => func(&args).map_err(|x| x.set_span_if_none(Span::default())),
            SteelVal::BoxedFunction(func) => {
                func.func()(&args).map_err(|x| x.set_span_if_none(Span::default()))
            }
            // SteelVal::ContractedFunction(cf) => {
            //     let arg_vec: Vec<_> = args.into_iter().collect();
            //     cf.apply(arg_vec, cur_inst_span, self)
            // }
            SteelVal::MutFunc(func) => {
                func(&mut args).map_err(|x| x.set_span_if_none(Span::default()))
            }
            // SteelVal::BuiltIn(func) => {
            //     let arg_vec: Vec<_> = args.into_iter().collect();
            //     func(self, &arg_vec).map_err(|x| x.set_span_if_none(*cur_inst_span))
            // }
            SteelVal::CustomStruct(ref s) => {
                if let Some(procedure) = s.maybe_proc() {
                    if let SteelVal::HeapAllocated(h) = procedure {
                        self.call_function(constant_map, h.get(), args)
                    } else {
                        self.call_function(constant_map, procedure.clone(), args)
                    }
                } else {
                    stop!(TypeMismatch => format!("application not a procedure: {function}"))
                }
            }
            SteelVal::MutableStruct(ref s) => {
                if let Some(procedure) = s.maybe_proc() {
                    self.call_function(constant_map, procedure, args)
                } else {
                    stop!(TypeMismatch => format!("application not a procedure: {function}"))
                }
            }
            SteelVal::ContinuationFunction(c) => {
                let this_thread = self as *mut SteelThread;
                let _environment =
                    crate::values::functions::EnvironmentScope::enter(self.global_env.id);
                let _running =
                    crate::values::closed::enter_mutator(&self.synchronizer.ctx, this_thread);
                self.synchronizer.state.entered(&_running, this_thread);
                let mut vm_instance = VmCore::new_unchecked(
                    RootedInstructions::new(THE_EMPTY_INSTRUCTION_SET.with(|x| x.clone())),
                    constant_map,
                    self,
                    &[],
                );

                vm_instance.call_cont_with_args(c, args)
            }
            SteelVal::Closure(closure) => {
                // TODO: Revisit if we need this phony span vec!
                let spans = closure
                    .body_exp()
                    .iter()
                    .map(|_| Span::default())
                    .collect::<Vec<_>>();

                let this_thread = self as *mut SteelThread;
                let _environment =
                    crate::values::functions::EnvironmentScope::enter(self.global_env.id);
                let _running =
                    crate::values::closed::enter_mutator(&self.synchronizer.ctx, this_thread);
                self.synchronizer.state.entered(&_running, this_thread);
                let mut vm_instance = VmCore::new_unchecked(
                    RootedInstructions::new(THE_EMPTY_INSTRUCTION_SET.with(|x| x.clone())),
                    constant_map,
                    self,
                    &spans,
                );

                vm_instance.call_with_args(&closure, args)
            }
            _ => {
                stop!(TypeMismatch => format!("application not a procedure: {function}"))
            }
        }
    }

    pub fn execute(
        &mut self,
        instructions: InstructionPointer<[DenseInstruction]>,
        constant_map: ConstantMap,
        spans: Shared<[Span]>,
    ) -> Result<SteelVal> {
        #[cfg(feature = "dynamic")]
        self.profiler.reset();

        #[cfg(feature = "profiling")]
        let execution_time = Instant::now();

        let keep_alive = instructions.clone();

        let _environment = crate::values::functions::EnvironmentScope::enter(self.global_env.id);
        self.current_frame
            .set_function(Gc::new(ByteCodeLambda::rooted(keep_alive.clone())));

        let raw_keep_alive = InstructionPointer::into_raw(keep_alive);

        // TODO: Figure out how to keep the first set of instructions around
        // during a continuation? Does it get allocated into something? If its the
        // root one, we should move it into a function?
        let _entered = NativeEntry::enter(self)?;

        let this_thread = self as *mut SteelThread;
        let _running = crate::values::closed::enter_mutator(&self.synchronizer.ctx, this_thread);
        self.synchronizer.state.entered(&_running, this_thread);
        let mut vm_instance = VmCore::new(
            RootedInstructions::new(instructions),
            constant_map,
            self,
            &spans,
        )?;

        // This is our pseudo "dynamic unwind"
        // If we need to, we'll walk back on the stack and find any handlers to pop
        'outer: loop {
            let result = vm_instance.vm().map_err(|error| {
                error
                    .set_span_if_none(vm_instance.current_span())
                    .with_stack_trace(vm_instance.snapshot_stack_trace())
            });

            if let Err(e) = result {
                let e = match vm_instance.land_escape() {
                    Ok(true) => continue 'outer,
                    Ok(false) => e,
                    Err(e) => e,
                };
                // One headed further out is not for the handlers here, nor is
                // anything after a second interrupt
                let escaping = vm_instance.thread.escaping.is_some()
                    || vm_instance.thread.synchronizer.state.hard_interrupted();
                let e = if escaping || vm_instance.thread.debug_session.is_none() {
                    e
                } else {
                    // The debugger can have the program go on from a frame
                    match crate::steel_vm::debugger::error_raised(&mut vm_instance, e) {
                        Some(e) => e,
                        None => continue 'outer,
                    }
                };

                // The frames below belong to whoever called in
                while vm_instance.pop_count > 0 {
                    let Some(mut last) = vm_instance.thread.stack_frames.pop() else {
                        break;
                    };

                    // Drop the pop count along with everything else we're doing
                    vm_instance.pop_count -= 1;

                    // A continuation captured in this frame may be kept
                    let dying = vm_instance
                        .thread
                        .stack
                        .get(last.sp as usize..)
                        .unwrap_or(&[]);
                    Continuation::close_marks_on_return(&vm_instance, &last, dying);

                    if escaping {
                        continue;
                    }

                    if let Some(handler) = last.attachments.as_mut().and_then(|x| x.handler.take())
                    {
                        // Drop the stack BACK to where it was on this level
                        vm_instance.thread.stack.truncate(last.sp as _);
                        vm_instance.thread.stack.push(e.into_steelval()?);

                        // If we're at the top level, we need to handle this _slightly_ differently
                        // if vm_instance.stack_frames.is_empty() {
                        // Somehow update the main instruction group to _just_ be the new group
                        match handler {
                            SteelVal::Closure(closure) => {
                                vm_instance.sp = last.sp as _;
                                vm_instance.instructions = closure.body_exp();

                                if let Some(attachments) = &mut last.attachments {
                                    attachments.handler = None;
                                } else {
                                    panic!("This shouldn't happen")
                                }

                                last.function = closure.clone();

                                vm_instance.ip = 0;

                                // Put this back as the last stack frame
                                vm_instance.thread.stack_frames.push(last);

                                vm_instance.pop_count += 1;
                            }
                            _ => {
                                stop!(TypeMismatch => "expected a function for the exception handler, found: {}", handler)
                            }
                        }

                        continue 'outer;
                    }
                }

                self.stack.clear();
                self.release_grown_stacks();
                unsafe { InstructionPointer::from_raw(raw_keep_alive) };

                return Err(e);
            } else {
                for frame in &vm_instance.thread.stack_frames {
                    Continuation::close_marks(&vm_instance, frame);
                }

                // Clean up
                self.stack.clear();
                self.release_grown_stacks();
                unsafe { InstructionPointer::from_raw(raw_keep_alive) };

                return result;
            }
        }
    }
}

/// One run of the vm started from native code: a top level form, a function
/// the host calls, or a function a builtin calls back into. A continuation
/// belongs to the run it was captured in. Calling it from a run inside that
/// one has to unwind the native code in between, and once its run has
/// returned there is nothing left to go back to.
///
/// The outermost run on a thread always has the same id, so that a
/// continuation kept from one top level form can be called from the next.
pub(crate) struct NativeEntry {
    thread: *mut SteelThread,
}

impl NativeEntry {
    /// Starts a run. Native code that calls back in while a continuation is
    /// escaping to a run that is still going has swallowed the escape error.
    /// Raise it again so the native code returns.
    fn enter(thread: &mut SteelThread) -> Result<Self> {
        if let Some(home) = thread.escaping_to() {
            if thread.native_entries.contains(&home) {
                return Err(escape_in_flight());
            }
            thread.escaping = None;
        }

        // The outermost run has one id for every top level form on a thread,
        // and a different one per thread.
        if thread.debugging {
            // Where the last run was doesn't carry over to a new one
            if thread.native_entries.is_empty() {
                thread.places.clear();
            }
            crate::steel_vm::debugger::update_check(thread);
        }

        let id = if thread.native_entries.is_empty() {
            thread.synchronizer.state.starting_run();
            thread.native_entry_prefix
        } else {
            thread.native_entries_made += 1;
            thread.native_entry_prefix | thread.native_entries_made
        };
        thread.native_entries.push(id);

        Ok(Self { thread })
    }
}

impl Drop for NativeEntry {
    fn drop(&mut self) {
        // The thread outlives every run on it
        let thread = unsafe { &mut *self.thread };
        let ended = thread.native_entries.pop();
        // An escape can't target a run that is over
        if thread.native_entries.is_empty() || thread.escaping_to() == ended {
            thread.escaping = None;
        }
        if thread.native_entries.is_empty() {
            thread.entered_roots.clear();
        }
    }
}

#[cold]
fn escape_in_flight() -> SteelErr {
    SteelErr::new(
        ErrorKind::Generic,
        "a continuation was called through native code that did not pass it on".to_string(),
    )
}

fn next_native_entry_prefix() -> u64 {
    steel_parser::process_state! {
        #[state(Runtime)]
        static THREADS_MADE: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(1);
    }
    THREADS_MADE.fetch_add(1, AtomicOrdering::Relaxed) << 40
}

impl SteelThread {
    /// For a copy of a thread that is about to run as a thread of its own.
    /// None of the runs it was copied in the middle of are its own.
    pub(crate) fn forget_native_entries(&mut self) {
        self.native_entries.clear();
        self.native_entries_made = 0;
        self.native_entry_prefix = next_native_entry_prefix();
        self.native_callers.clear();
        self.escaping = None;
    }

    fn current_entry(&self) -> u64 {
        self.native_entries
            .last()
            .copied()
            .unwrap_or(self.native_entry_prefix)
    }

    /// The run an escaping continuation is headed for.
    fn escaping_to(&self) -> Option<u64> {
        match &self.escaping {
            Some((SteelVal::ContinuationFunction(continuation), _)) => Some(continuation.entry()),
            _ => None,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct OpenContinuationMark {
    // Lazily capture the frames we need to?
    pub(crate) current_frame: StackFrame,
    pub(crate) stack_frame_offset: usize,
    instructions: RootedInstructions,

    // Captured at creation, everything on the stack
    // from the current frame
    pub(crate) current_stack_values: Stack<SteelVal>,

    ip: usize,
    sp: usize,
    pop_count: usize,
    // The `NativeEntry` it was captured in
    entry: u64,

    #[cfg(debug_assertions)]
    closed_continuation: ClosedContinuation,
}

#[derive(Clone, Debug, PartialEq, Eq)]
// TODO: This should replace the continuation value.
pub enum ContinuationMark {
    Closed(ClosedContinuation),
    Open(OpenContinuationMark),
}

impl ContinuationMark {
    pub fn close(&mut self, ctx: &VmCore<'_>) {
        if let ContinuationMark::Open(_) = self {
            self.close_with(ctx.new_closed_continuation_from_state());
        }
    }

    /// `close` for a caller about to throw away the vm's frames and stack,
    /// which moves them in instead of copying them.
    fn close_taking(&mut self, ctx: &mut VmCore<'_>) {
        if let ContinuationMark::Open(_) = self {
            self.close_with(ctx.take_closed_continuation_from_state());
        }
    }

    // Closes an open continuation with `continuation`, the vm's state where it
    // was captured.
    fn close_with(&mut self, mut continuation: ClosedContinuation) {
        match self {
            ContinuationMark::Closed(_) => {}
            ContinuationMark::Open(open) => {
                // continuation.stack.truncate(open.stack_frame_offset);
                continuation.stack.truncate(open.sp);
                continuation.stack.append(&mut open.current_stack_values);

                continuation.ip = open.ip;
                continuation.sp = open.sp;
                continuation.pop_count = open.pop_count;
                continuation.entry = open.entry;
                // continuation.instructions = Shared::clone(&open.instructions);
                continuation.instructions = open.instructions.clone();

                continuation.current_frame = open.current_frame.clone();

                #[cfg(debug_assertions)]
                {
                    debug_assert_eq!(
                        open.closed_continuation.stack.len(),
                        continuation.stack.len()
                    );
                    debug_assert_eq!(
                        open.closed_continuation.stack_frames.len(),
                        continuation.stack_frames.len()
                    );
                    debug_assert_eq!(
                        open.closed_continuation.stack_frames,
                        continuation.stack_frames
                    );
                }

                *self = ContinuationMark::Closed(continuation);
            }
        }
    }

    fn into_closed(self) -> Option<ClosedContinuation> {
        if let Self::Closed(closed) = self {
            Some(closed)
        } else {
            None
        }
    }
}

impl VmCore<'_> {
    /// The builtin that started the run this is since `continuation` was captured, if one did:
    /// calling it from here unwinds that builtin's native code, and it can't be resumed after
    pub(crate) fn native_call_since(&self, continuation: &SteelVal) -> Option<&'static str> {
        match continuation {
            SteelVal::ContinuationFunction(c) if c.entry() != self.thread.current_entry() => {
                // Only when this run is the one its callback started
                let runs = self.thread.native_entries.len();
                Some(match self.thread.native_callers.last() {
                    Some((started, name)) if started + 1 == runs => name,
                    _ => "a native function",
                })
            }
            _ => None,
        }
    }
}

impl Continuation {
    fn entry(&self) -> u64 {
        match &*self.inner.read() {
            ContinuationMark::Open(open) => open.entry,
            ContinuationMark::Closed(closed) => closed.entry,
        }
    }

    #[inline(always)]
    pub fn close_marks(ctx: &VmCore<'_>, stack_frame: &StackFrame) -> bool {
        if let Some(cont_mark) = Self::mark_of(stack_frame) {
            cont_mark.write().close(ctx);

            return true;
        }

        false
    }

    /// The continuation captured in `stack_frame`, if it is still alive.
    #[inline(always)]
    fn mark_of(stack_frame: &StackFrame) -> Option<StandardSharedMut<ContinuationMark>> {
        stack_frame.attachments.as_ref().and_then(|x| {
            x.weak_continuation_mark
                .as_ref()
                .and_then(|x| WeakShared::upgrade(&x.inner))
        })
    }

    /// Whether `mark` is referenced by anything other than `dying`, the
    /// stack values going away with its frame, and so has to be closed.
    /// `known` is how many references the caller holds.
    ///
    /// References are also counted through closures and structs that only
    /// `dying` holds, since `call/cc` wraps the continuation in both.
    #[inline]
    pub(crate) fn outlives(
        mark: &StandardSharedMut<ContinuationMark>,
        known: usize,
        dying: &[SteelVal],
    ) -> bool {
        let held = StandardShared::strong_count(mark).saturating_sub(known);
        if held == 0 {
            return false;
        }

        let mut walk = DyingReferences {
            mark,
            found: 0,
            holders: SmallVec::new(),
        };
        for value in dying {
            walk.reference(value);
        }

        held > walk.found
    }

    /// Closes the continuation of a returning frame if it outlives `dying`.
    #[inline(always)]
    fn close_marks_on_return(ctx: &VmCore<'_>, stack_frame: &StackFrame, dying: &[SteelVal]) {
        if stack_frame.attachments.is_none() {
            return;
        }

        if let Some(mark) = Self::mark_of(stack_frame) {
            if Self::outlives(&mark, 1, dying) {
                mark.write().close(ctx);
            }
        }
    }

    pub fn set_state_from_continuation(ctx: &mut VmCore<'_>, this: Self) -> Result<()> {
        let open_sp = match &*this.inner.read() {
            ContinuationMark::Open(open) => Some(open.sp),
            ContinuationMark::Closed(_) => None,
        };

        if let Some(open_sp) = open_sp {
            let on_the_stack = ctx.thread.stack_frames.iter().rev().any(|frame| {
                Self::mark_of(frame).is_some_and(|mark| StandardShared::ptr_eq(&mark, &this.inner))
            });
            if !on_the_stack {
                stop!(Generic => "the frame this continuation was captured in is gone"; ctx.current_span());
            }

            let weak_count = StandardShared::weak_count(&this.inner);

            while let Some(stack_frame) = ctx.thread.stack_frames.pop() {
                ctx.pop_count -= 1;

                let mark = Self::mark_of(&stack_frame);

                if let Some(mark) = &mark {
                    if StandardShared::ptr_eq(mark, &this.inner) {
                        // `this` and `mark` are held here
                        let kept = weak_count == 1
                            && Self::outlives(
                                mark,
                                2,
                                ctx.thread.stack.get(open_sp..).unwrap_or(&[]),
                            );

                        if kept && Self::close_marks(ctx, &stack_frame) {
                            // TODO: We shouldn't have to both close the frame and also
                            // set state from the continuation in both spots. There is a nefarious
                            // bug here that I haven't yet resolved.
                            let definitely_closed =
                                this.inner.read().clone().into_closed().unwrap();

                            ctx.set_state_from_continuation(definitely_closed);

                            return Ok(());
                        }

                        let mut guard = this.inner.write();
                        let ContinuationMark::Open(open) = &mut *guard else {
                            unreachable!("only a frame going away closes a continuation")
                        };

                        ctx.sp = open.sp;
                        ctx.ip = open.ip;
                        ctx.instructions = open.instructions.clone();

                        ctx.thread.stack.truncate(open.sp);

                        // TODO: Probably move the pointer for the stack frame as well?
                        if kept || weak_count != 1 {
                            ctx.thread
                                .stack
                                .extend(open.current_stack_values.iter().cloned());
                        } else {
                            ctx.thread
                                .stack
                                .extend(core::mem::take(&mut open.current_stack_values));
                        }

                        #[cfg(debug_assertions)]
                        {
                            debug_assert_eq!(ctx.sp, open.closed_continuation.sp);
                            debug_assert_eq!(ctx.ip, open.closed_continuation.ip);
                            debug_assert_eq!(
                                ctx.instructions,
                                open.closed_continuation.instructions
                            );
                            debug_assert_eq!(
                                ctx.thread.stack.len(),
                                open.closed_continuation.stack.len()
                            );

                            debug_assert_eq!(ctx.pop_count, open.closed_continuation.pop_count);

                            debug_assert_eq!(
                                ctx.thread.stack_frames,
                                open.closed_continuation.stack_frames
                            );
                        }

                        return Ok(());
                    }
                }

                let kept = mark.as_ref().is_some_and(|mark| {
                    Self::outlives(mark, 1, ctx.thread.stack.get(open_sp..).unwrap_or(&[]))
                });
                drop(mark);

                ctx.thread.stack.truncate(stack_frame.sp as _);
                ctx.ip = stack_frame.ip as _;
                ctx.sp = ctx.get_last_stack_frame_sp();
                // ctx.instructions = Shared::clone(&stack_frame.instructions);

                ctx.instructions = stack_frame.instructions.clone();

                if kept {
                    Self::close_marks(ctx, &stack_frame);
                }
            }

            unreachable!("the frame was on the stack");
        } else {
            match StandardShared::try_unwrap(this.inner).map(|x| x.into_inner()) {
                Ok(cont) => {
                    ctx.set_state_from_continuation(cont.into_closed().unwrap());
                }
                Err(e) => {
                    let definitely_closed = e.read().clone().into_closed().unwrap();

                    ctx.set_state_from_continuation(definitely_closed);
                }
            }

            Ok(())
        }
    }

    pub fn ptr_eq(&self, other: &Self) -> bool {
        StandardShared::ptr_eq(&self.inner, &other.inner)
    }
}

/// See `Continuation::outlives`.
struct DyingReferences<'a> {
    mark: &'a StandardSharedMut<ContinuationMark>,
    found: usize,
    // Closures and structs seen, with the references to each found so far
    holders: SmallVec<[(usize, usize); 8]>,
}

impl DyingReferences<'_> {
    // Past this the continuation is assumed to be kept
    const MOST_HOLDERS: usize = 64;

    fn reference(&mut self, value: &SteelVal) {
        match value {
            SteelVal::ContinuationFunction(c) if StandardShared::ptr_eq(&c.inner, self.mark) => {
                self.found += 1;
            }
            SteelVal::Closure(closure) => {
                if self.last_reference(Gc::as_ptr(closure) as usize, Gc::strong_count(closure)) {
                    for captured in closure.captures() {
                        self.reference(captured);
                    }
                }
            }
            SteelVal::CustomStruct(s) => {
                if self.last_reference(s.as_ptr() as usize, s.strong_count()) {
                    for field in s.fields() {
                        self.reference(field);
                    }
                }
            }
            _ => {}
        }
    }

    // Whether this accounts for every reference to the holder
    fn last_reference(&mut self, holder: usize, references: usize) -> bool {
        let seen = match self.holders.iter_mut().find(|(known, _)| *known == holder) {
            Some((_, seen)) => {
                *seen += 1;
                *seen
            }
            None => {
                if self.holders.len() == Self::MOST_HOLDERS {
                    return false;
                }
                self.holders.push((holder, 1));
                1
            }
        };

        seen == references
    }
}

#[derive(Clone, Debug)]
#[repr(C)]
pub struct Continuation {
    // TODO: This _might_ need to be a weak reference. We'll see!
    pub(crate) inner: StandardSharedMut<ContinuationMark>,
}

impl PartialEq for Continuation {
    fn eq(&self, other: &Self) -> bool {
        *(self.inner.read()) == *(other.inner.read())
    }
}

impl Eq for Continuation {}

#[derive(Clone, Debug)]
struct WeakContinuation {
    pub(crate) inner: WeakSharedMut<ContinuationMark>,
}

impl WeakContinuation {
    fn from_strong(cont: &Continuation) -> Self {
        Self {
            inner: StandardShared::downgrade(&cont.inner),
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ClosedContinuation {
    pub(crate) stack: Stack<SteelVal>,
    pub(crate) current_frame: StackFrame,
    // Keeps the top level form's instructions alive, since the bottom frame
    // returns into them.
    root: Gc<ByteCodeLambda>,
    instructions: RootedInstructions,
    pub(crate) stack_frames: Stack<StackFrame>,
    ip: usize,
    sp: usize,
    pop_count: usize,
    entry: u64,

    // #[cfg(feature = "rooted-instructions")]
    // rooted_instructions: Vec<Shared<[DenseInstruction]>>,
    #[cfg(debug_assertions)]
    closed_continuation: Option<Box<ClosedContinuation>>,
}

pub trait VmContext {
    fn call_transduce(
        &mut self,
        ops: &[Transducers],
        root: SteelVal,
        reducer: &Reducer,
        span: Option<Span>,
    ) -> Result<SteelVal>;
}

// For when we want a reference to the built in context as well -> In the event we want to call something
// See if this is even possible -> if you ever want to offload function calls to the
// pub type BuiltInSignature2 = fn(Vec<SteelVal>, &mut dyn VmContext) -> Result<SteelVal>;

// These reference the current existing thread
// TODO: Change this to refer directly to SteelThread in some way
pub type BuiltInSignature =
    for<'a, 'b> fn(&'a mut VmCore<'b>, &[SteelVal]) -> Option<Result<SteelVal>>;

impl<'a> VmContext for VmCore<'a> {
    fn call_transduce(
        &mut self,
        ops: &[Transducers],
        root: SteelVal,
        reducer: &Reducer,
        span: Option<Span>,
    ) -> Result<SteelVal> {
        let span = span.unwrap_or_default();
        let runs = self.thread.native_entries.len();
        self.thread.native_callers.push((runs, "#%prim.transduce"));
        let result = self.transduce(ops, root, reducer, &span);
        self.thread.native_callers.pop();
        result
    }
}

#[repr(C)]
pub struct VmCore<'a> {
    pub(crate) is_native: bool,
    pub(crate) thread: &'a mut SteelThread,
    #[cfg(feature = "biased")]
    pub(crate) thread_id: Option<steel_rc::ThreadId>,
    // Can make this be a u32 now since
    // we'll never have a stack that large
    pub(crate) sp: usize,
    pub(crate) ip: usize,
    pub(crate) instructions: RootedInstructions,
    pub(crate) constants: ConstantMap,
    pub(crate) pop_count: usize,
    pub(crate) depth: usize,
    pub(crate) root_spans: &'a [Span],
    pub(crate) return_value: Option<SteelVal>,
    // TODO: This means we've entered the native section of the code
    pub(crate) result: Option<Result<SteelVal>>,
    // Set by a builtin called in tail position from jitted code, like `apply`,
    // that set up the frame of a compiled function instead of returning a
    // value: that function's entry, for the caller to tail call into.
    pub(crate) tail_target: usize,
    // Where jitted code puts aside values it swaps out of shared cells. See
    // `RecentDeferred`.
    pub(crate) recent_deferred: *mut crate::values::closed::RecentDeferred,
}

impl<'a> VmCore<'a> {
    /// `value` with its symbols replaced by the interned ones, so they are
    /// `eq?` to the same symbols written in the program.
    pub(crate) fn intern_symbols(&mut self, value: SteelVal) -> Result<SteelVal> {
        self.thread
            .compiler
            .write()
            .constant_map
            .intern_symbols(value)
    }

    fn new_unchecked(
        instructions: RootedInstructions,
        constants: ConstantMap,
        thread: &'a mut SteelThread,
        root_spans: &'a [Span],
    ) -> VmCore<'a> {
        VmCore {
            instructions,
            #[cfg(feature = "biased")]
            thread_id: Some(steel_rc::ThreadId::current_thread()),
            constants,
            ip: 0,
            sp: 0,
            pop_count: 1,
            depth: 0,
            thread,
            root_spans,
            return_value: None,
            is_native: false,
            result: None,
            tail_target: 0,
            recent_deferred: crate::values::closed::recent_deferred(),
        }
    }

    fn new(
        instructions: RootedInstructions,
        constants: ConstantMap,
        thread: &'a mut SteelThread,
        root_spans: &'a [Span],
    ) -> Result<VmCore<'a>> {
        if instructions.is_empty() {
            stop!(Generic => "empty stack!")
        }

        Ok(VmCore {
            instructions,
            #[cfg(feature = "biased")]
            thread_id: Some(steel_rc::ThreadId::current_thread()),
            constants,
            ip: 0,
            sp: 0,
            pop_count: 1,
            depth: 0,
            thread,
            root_spans,
            return_value: None,
            is_native: false,
            result: None,
            tail_target: 0,
            recent_deferred: crate::values::closed::recent_deferred(),
        })
    }

    #[cfg(feature = "sync")]
    pub fn steel_function_to_rust_function(
        &self,
        func: SteelVal,
    ) -> Box<dyn Fn(&mut [SteelVal]) -> Result<SteelVal> + Send + Sync + 'static> {
        let thread = self.make_thread();
        let rooted = func.as_rooted();

        Box::new(move |args: &mut [SteelVal]| {
            let func = rooted.value();

            let mut guard = thread.lock().unwrap();
            guard.call_fn_from_mut_slice(func.clone(), args)
        })
    }

    #[cfg(feature = "sync")]
    pub(crate) fn steel_function_to_arc_rust_function(
        &self,
        func: SteelVal,
    ) -> Arc<dyn Fn(&[SteelVal]) -> Result<SteelVal> + Send + Sync + 'static> {
        let thread = self.make_thread();
        let rooted = func.as_rooted();

        Arc::new(move |args: &[SteelVal]| {
            let func = rooted.value();
            let mut guard = thread.lock().unwrap();
            let mut args = args.to_vec();
            guard.call_fn_from_mut_slice(func.clone(), &mut args)
        })
    }

    // Copy the thread of execution. This just blindly copies the thread, and closes
    // the continuations found.
    // TODO: Add this thread to the parent VM thread handler -> this is necessary
    // for safepoints to work correctly
    #[cfg(feature = "sync")]
    pub fn make_thread(&self) -> Arc<Mutex<SteelThread>> {
        let mut thread = self.thread.clone();
        thread.forget_native_entries();
        // It runs on a stack of its own. See `spawn_native_thread`.
        #[cfg(feature = "jit2")]
        {
            thread.native_stack_limit = 0;
        }

        let controller = ThreadStateController::default();
        thread.synchronizer.state = controller.clone();
        // Interrupts reach it as they do a spawned thread
        self.thread.synchronizer.state.adopt(controller.clone(), true);
        // This thread needs its own context
        thread.synchronizer.ctx = Arc::new(AtomicPtr::new(core::ptr::null_mut()));

        thread.synchronizer.spawned_via_make_thread = true;

        let weak_ctx = Arc::downgrade(&thread.synchronizer.ctx);

        thread.id = EngineId::new();

        let forked_thread = Arc::new(Mutex::new(thread));

        let value = ThreadHandle {
            handle: Mutex::new(None),
            thread: std::thread::current(),
            thread_state_manager: controller,
            forked_thread_handle: Some(Arc::downgrade(&forked_thread)),
            finished: None,
            result: Default::default(),
        }
        .into_steelval()
        .unwrap();

        // At a safepoint, since a collection holds the list while it waits
        // for this thread to stop.
        self.thread.synchronizer.announce();
        let context = ThreadContext {
            ctx: weak_ctx,
            handle: value.clone(),
        };
        self.thread
            .at_safepoint(|| self.thread.synchronizer.register_announced(context));

        for frame in &self.thread.stack_frames {
            self.close_continuation_marks(frame);
        }
        self.close_continuation_marks(&self.thread.current_frame);

        forked_thread
    }

    #[inline(always)]
    pub fn safepoint_or_interrupt(&mut self) -> Result<()> {
        // The interpreter takes a reference to everything it reads, so any
        // instruction boundary will do.
        #[cfg(feature = "jit2")]
        if self.thread.native_stack_limit == crate::values::closed::CHECK_IN_STACK_LIMIT {
            self.thread.native_stack_limit = crate::steel_vm::vm::native_stack_limit();
            crate::values::closed::check_in();
        }

        let found = self
            .thread
            .synchronizer
            .state
            .flags
            .load(AtomicOrdering::Relaxed);

        if found != 0 {
            let interrupted = found & INTERRUPTED != 0;
            if found & STOP_REQUESTED != 0 || (found & SUSPENDED != 0 && !interrupted) {
                let ptr = self.thread as *mut SteelThread;
                self.thread
                    .synchronizer
                    .ctx
                    .store(ptr, AtomicOrdering::SeqCst);
                self.thread.leave_safepoint(true);
            }

            if found & DEBUG_CHECK != 0 {
                crate::steel_vm::debugger::check(self);
            }

            #[cfg(feature = "memory-profile")]
            if found & PROFILE_SAMPLE != 0 {
                self.thread
                    .synchronizer
                    .state
                    .flags
                    .fetch_and(!PROFILE_SAMPLE, AtomicOrdering::SeqCst);
                crate::memory_profile::capture_steel_stack(self);
            }

            let found = self
                .thread
                .synchronizer
                .state
                .flags
                .load(AtomicOrdering::SeqCst);
            if let Some(error) = take_interrupt(&self.thread.synchronizer.state.flags) {
                return Err(error.with_span(self.current_span()));
            }
            #[cfg(feature = "memory-limits")]
            if found & MEMORY_EXHAUSTED != 0 {
                self.thread
                    .synchronizer
                    .state
                    .flags
                    .fetch_and(!MEMORY_EXHAUSTED, AtomicOrdering::SeqCst);
                // Only if still over: the flag can outlive a run that was
                // over, and the limit can have been raised since
                // The current budget, which a macro run on the kernel's
                // thread shares with the engine that is expanding
                if let Some(budget) =
                    steel_alloc::Budget::current().filter(|budget| budget.is_over())
                {
                    let message = memory_limit_message(&budget);
                    stop!(MemoryLimit => message; self.current_span());
                }
            }
        }

        Ok(())
    }

    pub fn make_box(&mut self, value: SteelVal) -> SteelVal {
        let mut heap_lock = self.thread.lock_heap_holding(core::slice::from_ref(&value));
        let allocated_var = heap_lock.allocate(
            value,
            &self.thread.stack,
            self.thread.stack_frames.iter().map(|x| x.function.as_ref()),
            self.thread.global_env.roots(),
            &self.thread.thread_local_storage,
            &mut self.thread.synchronizer,
        );

        SteelVal::HeapAllocated(allocated_var)
    }

    // TODO: Accept a slice instead, or an iterator with a known size.
    // That way we can take advantage of a pre allocation.
    pub fn make_mutable_vector(&mut self, values: HeapVec) -> SteelVal {
        let mut heap_lock = self.thread.lock_heap_holding(&values);
        let allocated_var = heap_lock.allocate_vector(
            values,
            &self.thread.stack,
            self.thread.stack_frames.iter().map(|x| x.function.as_ref()),
            self.thread.global_env.roots(),
            &self.thread.thread_local_storage,
            &mut self.thread.synchronizer,
        );

        SteelVal::MutableVector(allocated_var)
    }

    pub fn make_mutable_vector_iter(
        &mut self,
        values: impl Iterator<Item = SteelVal> + Clone,
    ) -> SteelVal {
        let mut heap_lock = self.thread.enter_safepoint(|thread| thread.heap.lock_arc());

        let allocated_var = heap_lock.allocate_vector_iter(
            values,
            &self.thread.stack,
            self.thread.stack_frames.iter().map(|x| x.function.as_ref()),
            self.thread.global_env.roots(),
            &self.thread.thread_local_storage,
            &mut self.thread.synchronizer,
        );

        SteelVal::MutableVector(allocated_var)
    }

    /// Runs a collection, and gives how many boxes, vectors and structs it
    /// emptied.
    /// A census of everything reachable, with the world stopped. Charged to
    /// no budget.
    pub(crate) fn heap_snapshot(&mut self) -> crate::values::heap_snapshot::HeapSnapshot {
        self.thread.heap_snapshot()
    }

    pub(crate) fn gc_collect(&mut self) -> usize {
        // Before we acquire a lock on the heap, make sure we're not going to block
        // anything since we could deadlock up to this point.
        let mut heap_lock = self.thread.enter_safepoint(|thread| thread.heap.lock_arc());
        let swept = heap_lock.swept();

        heap_lock.collection(
            &self.thread.stack,
            self.thread.stack_frames.iter().map(|x| x.function.as_ref()),
            self.thread.global_env.roots(),
            &self.thread.thread_local_storage,
            &mut self.thread.synchronizer,
            true,
        );

        heap_lock.swept() - swept
    }

    // TODO: Expose a function for this! Or alternatively, set up an incremental
    // way of doing things
    // pub fn weak_collection(&mut self) {
    //     todo!()
    //     // self.thread.heap.lock().unwrap().weak_collection();
    // }

    fn new_open_continuation_from_state(&self) -> Continuation {
        let offset = self.get_offset();
        Continuation {
            inner: StandardShared::new(MutContainer::new(ContinuationMark::Open(
                OpenContinuationMark {
                    current_frame: self
                        .thread
                        .stack_frames
                        .last()
                        .cloned()
                        .unwrap_or_else(|| self.thread.current_frame.clone()),
                    stack_frame_offset: self.thread.stack.len(),
                    // current_stack_values: self.thread.stack[offset..].to_vec(),
                    current_stack_values: self.thread.stack[offset..].iter().cloned().collect(),
                    instructions: self.instructions.clone(),
                    ip: self.ip,
                    sp: self.sp,
                    pop_count: self.pop_count,
                    entry: self.thread.current_entry(),
                    #[cfg(debug_assertions)]
                    closed_continuation: self.new_closed_continuation_from_state(),
                },
            ))),
        }
    }

    // Could be neat at some point: https://docs.rs/stacker/latest/stacker/
    fn new_closed_continuation_from_state(&self) -> ClosedContinuation {
        ClosedContinuation {
            stack: self.thread.stack.clone(),
            instructions: self.instructions.clone(),
            root: self.thread.current_frame.function.clone(),
            current_frame: self
                .thread
                .stack_frames
                .last()
                .cloned()
                .unwrap_or_else(|| self.thread.current_frame.clone()),
            stack_frames: self.thread.stack_frames.clone(),
            ip: self.ip,
            sp: self.sp,
            pop_count: self.pop_count,
            entry: self.thread.current_entry(),
            #[cfg(debug_assertions)]
            closed_continuation: None,
        }
    }

    /// `new_closed_continuation_from_state`, taking the stack and frames out of
    /// the vm instead of copying them, for a caller that is about to replace them.
    fn take_closed_continuation_from_state(&mut self) -> ClosedContinuation {
        let current_frame = self
            .thread
            .stack_frames
            .last()
            .cloned()
            .unwrap_or_else(|| self.thread.current_frame.clone());
        ClosedContinuation {
            stack: core::mem::take(&mut self.thread.stack),
            instructions: self.instructions.clone(),
            root: self.thread.current_frame.function.clone(),
            current_frame,
            stack_frames: core::mem::take(&mut self.thread.stack_frames),
            ip: self.ip,
            sp: self.sp,
            pop_count: self.pop_count,
            entry: self.thread.current_entry(),
            #[cfg(debug_assertions)]
            closed_continuation: None,
        }
    }

    pub fn snapshot_stack_trace(&self) -> DehydratedStackTrace {
        let last = self.thread.stack_frames.len();
        DehydratedStackTrace::new(
            self.thread
                .stack_frames
                .iter()
                .enumerate()
                .map(|(index, frame)| {
                    DehydratedCallContext::new(
                        self.thread
                            .function_interner
                            .spans
                            .get(&frame.function.id)
                            .and_then(|x| {
                                let ip = if index == last - 1 {
                                    self.ip
                                } else {
                                    frame.ip.saturating_sub(1) as _
                                };
                                x.get(ip).or_else(|| self.root_spans.get(ip))
                            })
                            .copied(),
                    )
                })
                .collect(),
        )
    }

    // #[inline(always)]
    fn set_state_from_continuation(&mut self, continuation: ClosedContinuation) {
        // dbg!(&continuation.stack);

        // Linked list of frames perhaps?
        // TODO: This, unfortunately, will close any open continuations even if they're within the same subset.
        // So what we really should do is keep a set of sub continuations inside each open continuation, to see
        // if there are currently open continuations inside of those?
        //
        // Or maybe a List<MaybeContinuation> inside of each continuation? Something like that
        //
        // That way we can in relatively quick amount of time scan for the continuations and delay
        // copying everything over.

        let mut marks_still_open = rustc_hash::FxHashSet::default();

        for frame in &continuation.stack_frames {
            // if let Some(cont_mark) = frame
            //     .weak_continuation_mark
            //     .as_ref()
            //     .and_then(|x| WeakShared::upgrade(&x.inner))
            // {

            if let Some(cont_mark) = frame.attachments.as_ref().and_then(|x| {
                x.weak_continuation_mark
                    .as_ref()
                    .and_then(|x| WeakShared::upgrade(&x.inner))
            }) {
                marks_still_open.insert(StandardShared::as_ptr(&cont_mark) as usize);
            }
        }

        while let Some(frame) = self.thread.stack_frames.pop() {
            // if let Some(cont_mark) = frame
            //     .weak_continuation_mark
            //     .as_ref()
            //     .and_then(|x| WeakShared::upgrade(&x.inner))
            // {
            if let Some(cont_mark) = frame.attachments.as_ref().and_then(|x| {
                x.weak_continuation_mark
                    .as_ref()
                    .and_then(|x| WeakShared::upgrade(&x.inner))
            }) {
                // Close frame if the new continuation doesn't have it
                if !marks_still_open.contains(&(StandardShared::as_ptr(&cont_mark) as usize)) {
                    self.thread.stack.truncate(frame.sp as _);
                    self.ip = frame.ip as _;
                    self.sp = self.get_last_stack_frame_sp();
                    // self.instructions = Shared::clone(&frame.instructions);

                    self.instructions = frame.instructions.clone();

                    // The frames and stack go once the loop is done. When no
                    // frame below has a continuation to close, nothing else
                    // needs them, so this one takes them instead of copying.
                    let last_to_close = !self.thread.stack_frames.iter().any(|below| {
                        Continuation::mark_of(below).is_some_and(|mark| {
                            !marks_still_open.contains(&(StandardShared::as_ptr(&mark) as usize))
                        })
                    });
                    if last_to_close {
                        cont_mark.write().close_taking(self);
                    } else {
                        self.close_continuation_marks(&frame);
                    }
                    continue;
                }
            }
        }

        if !self
            .thread
            .entered_roots
            .iter()
            .any(|root| Gc::ptr_eq(root, &continuation.root))
        {
            self.thread.entered_roots.push(continuation.root);
        }

        self.thread.stack = continuation.stack;
        self.instructions = continuation.instructions;
        self.ip = continuation.ip;
        self.sp = continuation.sp;
        self.pop_count = continuation.pop_count;
        self.thread.stack_frames = continuation.stack_frames;
        self.thread.current_frame = continuation.current_frame;
    }

    // #[inline(always)]
    fn construct_continuation_function(&self) -> Continuation {
        self.new_open_continuation_from_state()
    }

    /// Runs from where the vm is until the frame it was entered on returns.
    /// An error goes to the nearest handler among the frames of this run.
    fn run_to_return(&mut self) -> Result<SteelVal> {
        'outer: loop {
            let result = self
                .vm()
                .map_err(|error| error.with_stack_trace(self.snapshot_stack_trace()));

            if let Err(e) = result {
                let e = match self.land_escape() {
                    Ok(true) => continue 'outer,
                    Ok(false) => e,
                    Err(e) => e,
                };
                // One headed further out is not for the handlers here, nor is
                // anything after a second interrupt
                let escaping = self.thread.escaping.is_some()
                    || self.thread.synchronizer.state.hard_interrupted();
                let e = if escaping || self.thread.debug_session.is_none() {
                    e
                } else {
                    // The debugger can have the program go on from a frame
                    match crate::steel_vm::debugger::error_raised(self, e) {
                        Some(e) => e,
                        None => continue 'outer,
                    }
                };

                // The frames below belong to whoever called in
                while self.pop_count > 0 {
                    let Some(mut last) = self.thread.stack_frames.pop() else {
                        break;
                    };

                    // Drop the pop count along with everything else we're doing
                    self.pop_count -= 1;

                    // A continuation captured in this frame may be kept
                    let dying = self.thread.stack.get(last.sp as usize..).unwrap_or(&[]);
                    Continuation::close_marks_on_return(self, &last, dying);

                    if escaping {
                        continue;
                    }

                    if let Some(handler) = last.attachments.as_mut().and_then(|x| x.handler.take())
                    {
                        // Drop the stack BACK to where it was on this level
                        self.thread.stack.truncate(last.sp as _);

                        self.thread.stack.push(e.into_steelval()?);

                        // If we're at the top level, we need to handle this _slightly_ differently
                        // if vm_instance.stack_frames.is_empty() {
                        // Somehow update the main instruction group to _just_ be the new group
                        match handler {
                            SteelVal::Closure(closure) => {
                                self.sp = last.sp as _;
                                self.instructions = closure.body_exp();

                                last.function = closure.clone();

                                self.ip = 0;

                                // Put this back as the last stack frame
                                self.thread.stack_frames.push(last);

                                self.pop_count += 1;
                            }
                            _ => {
                                stop!(TypeMismatch => "expected a function for the exception handler, found: {}", handler)
                            }
                        }

                        continue 'outer;
                    }
                }

                // self.thread.stack.clear();

                return Err(e);
            } else {
                // TODO: Do we need to close frames here?
                // for frame in &self.thread.stack_frames {
                //     Continuation::close_marks(&self, &frame);
                // }

                // self.thread.stack.truncate(self.sp);

                return result;
            }
        }
    }

    /// Pops the frame and arguments pushed for a call that won't be made.
    fn drop_pushed_frame(&mut self) {
        if let Some(frame) = self.thread.stack_frames.pop() {
            self.thread.stack.truncate(frame.sp as usize);
        }
        self.sp = self
            .thread
            .stack_frames
            .last()
            .map(|x| x.sp as _)
            .unwrap_or(0);
    }

    fn adjust_pushed_frame(&mut self, closure: &Gc<ByteCodeLambda>, given: usize) -> Result<()> {
        let adjusted = self.adjust_stack_for_multi_arity(closure, given, &mut 0);
        if adjusted.is_err() {
            self.drop_pushed_frame();
        }
        adjusted
    }

    // Reset state FULLY
    pub(crate) fn call_with_instructions_and_reset_state(
        &mut self,
        closure: RootedInstructions,
    ) -> Result<SteelVal> {
        let _entered = match NativeEntry::enter(self.thread) {
            Ok(entered) => entered,
            Err(e) => {
                self.drop_pushed_frame();
                return Err(e);
            }
        };

        // Where the arguments of the call start
        let base = self.thread.stack_frames.last().map(|x| x.sp as usize);

        let old_ip = self.ip;
        let old_instructions = core::mem::replace(&mut self.instructions, closure);
        let old_pop_count = self.pop_count;
        // Compiled code that called in is still running when this returns,
        // whatever the compiled code run in here leaves the flag as
        #[cfg(feature = "jit2")]
        let was_native = self.is_native;

        self.ip = 0;
        // Force the execution to be done earlier
        self.pop_count = 1;

        self.depth += 1;

        let res = self.run_to_return();

        self.depth -= 1;

        self.ip = old_ip;
        self.instructions = old_instructions;
        self.pop_count = old_pop_count;
        #[cfg(feature = "jit2")]
        {
            self.is_native = was_native;
        }
        // self.spans = old_spans;
        self.sp = self
            .thread
            .stack_frames
            .last()
            .map(|x| x.sp as _)
            .unwrap_or(0);

        // A call that errored unwound its frame but left values on the stack
        // above it.
        if let (Err(_), Some(base)) = (&res, base) {
            self.thread.stack.truncate(base);
        }

        res
    }

    // #[inline(always)]
    pub(crate) fn call_func_or_else<F: FnOnce() -> SteelErr>(
        &mut self,
        func: &SteelVal,
        arg: SteelVal,
        cur_inst_span: &Span,
        err: F,
    ) -> Result<SteelVal> {
        match func {
            SteelVal::FuncV(func) => {
                let arg_vec = [arg];
                func(&arg_vec).map_err(|x| x.set_span_if_none(*cur_inst_span))
            }
            SteelVal::BoxedFunction(func) => {
                let arg_vec = [arg];
                func.func()(&arg_vec).map_err(|x| x.set_span_if_none(*cur_inst_span))
            }
            SteelVal::MutFunc(func) => {
                let mut arg_vec = [arg];
                func(&mut arg_vec).map_err(|x| x.set_span_if_none(*cur_inst_span))
            }
            SteelVal::Closure(closure) => self.call_with_one_arg(closure, arg),
            _ => Err(err()),
        }
    }

    // #[inline(always)]
    pub(crate) fn call_func_or_else_two_args<F: FnOnce() -> SteelErr>(
        &mut self,
        func: &SteelVal,
        arg1: SteelVal,
        arg2: SteelVal,
        cur_inst_span: &Span,
        err: F,
    ) -> Result<SteelVal> {
        match func {
            SteelVal::FuncV(func) => {
                let arg_vec = [arg1, arg2];
                func(&arg_vec).map_err(|x| x.set_span_if_none(*cur_inst_span))
            }
            SteelVal::BoxedFunction(func) => {
                let arg_vec = [arg1, arg2];
                func.func()(&arg_vec).map_err(|x| x.set_span_if_none(*cur_inst_span))
            }
            // SteelVal::ContractedFunction(cf) => {
            //     let arg_vec = vec![arg1, arg2];
            //     cf.apply(arg_vec, cur_inst_span, self)
            // }
            SteelVal::MutFunc(func) => {
                let mut arg_vec: Vec<_> = vec![arg1, arg2];
                func(&mut arg_vec).map_err(|x| x.set_span_if_none(*cur_inst_span))
            }
            // SteelVal::BuiltIn(func) => {
            //     let arg_vec = [arg1, arg2];
            //     func(self, &arg_vec).map_err(|x| x.set_span_if_none(*cur_inst_span))
            // }
            SteelVal::Closure(closure) => self.call_with_two_args(closure, arg1, arg2),
            _ => Err(err()),
        }
    }

    // #[inline(always)]
    pub(crate) fn call_func_or_else_many_args<F: FnOnce() -> SteelErr>(
        &mut self,
        func: &SteelVal,
        args: impl IntoIterator<Item = SteelVal>,
        cur_inst_span: &Span,
        err: F,
    ) -> Result<SteelVal> {
        match func {
            SteelVal::FuncV(func) => {
                let arg_vec: Vec<_> = args.into_iter().collect();
                func(&arg_vec).map_err(|x| x.set_span_if_none(*cur_inst_span))
            }
            SteelVal::BoxedFunction(func) => {
                let arg_vec: Vec<_> = args.into_iter().collect();
                func.func()(&arg_vec).map_err(|x| x.set_span_if_none(*cur_inst_span))
            }
            SteelVal::MutFunc(func) => {
                let mut arg_vec: Vec<_> = args.into_iter().collect();
                func(&mut arg_vec).map_err(|x| x.set_span_if_none(*cur_inst_span))
            }
            // SteelVal::BuiltIn(func) => {
            //     let arg_vec: Vec<_> = args.into_iter().collect();
            //     func(self, &arg_vec).map_err(|x| x.set_span_if_none(*cur_inst_span))
            // }
            SteelVal::Closure(closure) => self.call_with_args(closure, args),
            _ => Err(err()),
        }
    }

    // Call with an arbitrary number of arguments
    /// Carries on from `cont` and runs what it had left to do, for a call
    /// from the host. The result is that computation's, as it is when a
    /// later top level form calls a continuation kept from an earlier one.
    pub(crate) fn call_cont_with_args(
        &mut self,
        cont: Continuation,
        args: impl IntoIterator<Item = SteelVal>,
    ) -> Result<SteelVal> {
        let mut args = args.into_iter();
        let (Some(value), None) = (args.next(), args.next()) else {
            stop!(ArityMismatch => "continuation expected 1 argument");
        };

        let _entered = NativeEntry::enter(self.thread)?;
        self.leave_for_continuation(&cont, &value)?;

        // Whatever the host was in the middle of is put back afterwards
        let stack = core::mem::take(&mut self.thread.stack);
        let stack_frames = core::mem::take(&mut self.thread.stack_frames);
        let old_ip = self.ip;
        let old_instructions = self.instructions.clone();
        let old_pop_count = self.pop_count;
        #[cfg(feature = "jit2")]
        let was_native = self.is_native;

        self.depth += 1;
        let res = self
            .enter_continuation(cont, value)
            .and_then(|_| self.run_to_return());
        self.depth -= 1;

        self.thread.stack = stack;
        self.thread.stack_frames = stack_frames;
        self.ip = old_ip;
        self.instructions = old_instructions;
        self.pop_count = old_pop_count;
        #[cfg(feature = "jit2")]
        {
            self.is_native = was_native;
        }
        self.sp = self.get_last_stack_frame_sp();

        res
    }

    // pub(crate) fn eval_executable(&mut self, executable: &Executable) -> Result<Vec<SteelVal>> {
    //     // let prev_length = self.thread.stack.len();

    //     // let prev_stack_frames = core::mem::take(&mut self.thread.stack_frames);

    //     // let mut results = Vec::new();

    //     // for instr in executable.instructions {
    //     //     self.call_with_instructions_and_reset_state(Arc::clone(instr))
    //     // }

    //     let Executable {
    //         instructions,
    //         constant_map,
    //         spans,
    //         ..
    //     } = executable;

    //     // let res = instructions
    //     //     .iter()
    //     //     .zip(spans.iter())
    //     //     .map(|x| {
    //     //         pretty_print_dense_instructions(&x.0);

    //     //         self.call_with_instructions_and_reset_state(
    //     //             Shared::clone(x.0),
    //     //             // constant_map.clone(),
    //     //             // Shared::clone(x.1),
    //     //         )
    //     //     })
    //     //     .collect::<Result<Vec<_>>>();

    //     // self.thread.stack.truncate(prev_length);

    //     // self.thread.stack_frames = prev_stack_frames;

    //     res
    // }

    // Call with an arbitrary number of arguments
    pub(crate) fn call_with_args(
        &mut self,
        closure: &Gc<ByteCodeLambda>,
        args: impl IntoIterator<Item = SteelVal>,
    ) -> Result<SteelVal> {
        let prev_length = self.thread.stack.len();
        // let prev_stack_frame = self.thread.current_frame.clone();
        // let stack_frame_len = self.thread.stack_frames.len();

        let instructions = closure.body_exp();

        // TODO:
        self.thread.stack_frames.push(StackFrame::new(
            prev_length,
            Gc::clone(closure),
            0,
            instructions.clone(),
        ));

        self.sp = prev_length;

        let mut argument_count = 0;
        for arg in args {
            self.thread.stack.push(arg);
            argument_count += 1;
        }

        self.adjust_pushed_frame(closure, argument_count)?;

        let res = self.call_with_instructions_and_reset_state(instructions);

        // Clean up the stack now
        self.thread.stack.truncate(prev_length);
        // self.thread.current_frame = prev_stack_frame;
        // self.thread.stack_frames.truncate(stack_frame_len);

        res
    }

    // Calling convention
    pub(crate) fn call_with_two_args(
        &mut self,
        closure: &Gc<ByteCodeLambda>,
        arg1: SteelVal,
        arg2: SteelVal,
    ) -> Result<SteelVal> {
        let prev_length = self.thread.stack.len();
        // self.stack_index.push(prev_length);

        self.thread.stack_frames.push(StackFrame::new(
            prev_length,
            Gc::clone(closure),
            0,
            RootedInstructions::new(THE_EMPTY_INSTRUCTION_SET.with(|x| x.clone())),
        ));

        self.sp = prev_length;

        self.thread.stack.push(arg1);
        self.thread.stack.push(arg2);
        // self.function_stack
        //     .push(CallContext::new(Gc::clone(closure)));

        self.adjust_pushed_frame(closure, 2)?;

        self.call_with_instructions_and_reset_state(closure.body_exp())
    }

    // Calling convention
    pub(crate) fn call_with_one_arg(
        &mut self,
        closure: &Gc<ByteCodeLambda>,
        arg: SteelVal,
    ) -> Result<SteelVal> {
        let prev_length = self.thread.stack.len();

        self.thread.stack_frames.push(StackFrame::new(
            prev_length,
            Gc::clone(closure),
            0,
            RootedInstructions::new(THE_EMPTY_INSTRUCTION_SET.with(|x| x.clone())),
        ));

        self.sp = prev_length;

        self.thread.stack.push(arg);

        self.adjust_pushed_frame(closure, 1)?;
        self.call_with_instructions_and_reset_state(closure.body_exp())
    }

    pub(crate) fn call_with_one_arg_test<const M: bool>(
        &mut self,
        closure: &Gc<ByteCodeLambda>,
        arg: SteelVal,
    ) -> Result<SteelVal> {
        let prev_length = self.thread.stack.len();

        self.thread.stack_frames.push(StackFrame::new(
            prev_length,
            Gc::clone(closure),
            0,
            RootedInstructions::new(THE_EMPTY_INSTRUCTION_SET.with(|x| x.clone())),
        ));

        self.sp = prev_length;

        self.thread.stack.push(arg);

        if M {
            self.adjust_pushed_frame(closure, 1)?;
        }

        self.call_with_instructions_and_reset_state(closure.body_exp())
    }

    pub(crate) fn vm(&mut self) -> Result<SteelVal> {
        #[cfg(feature = "jit2")]
        if self.thread.native_stack_limit == 0 {
            self.thread.native_stack_limit = crate::steel_vm::vm::native_stack_limit();
        }

        #[cfg(feature = "jit2")]
        {
            // Use the shallowest vm entry seen on this thread. The first one
            // happens deep inside startup, below where the run loop later
            // settles, so later frames would look like they had gained stack.
            let here = 0u8;
            let here = &here as *const u8 as usize;
            if here > self.thread.native_stack_anchor {
                self.thread.native_stack_anchor = here;
            }
        }

        // if self.depth > 1024 {
        if self.depth > 1024 * 128 {
            // TODO: Unwind the callstack? Patch over to the VM call stack rather than continue to do recursive calls?
            stop!(Generic => "stack overflow! The rust call stack is currently used for transducers, so we impose a hard recursion limit of 1024"; self.current_span());
        }

        macro_rules! inline_primitive {
            ($name:tt, $payload_size:expr) => {{
                let last_index = self.thread.stack.len() - $payload_size.to_usize();

                let result = match $name(&mut self.thread.stack[last_index..]) {
                    Ok(value) => value,
                    Err(e) => return Err(e.set_span_if_none(self.current_span())),
                };

                self.thread.stack.truncate(last_index + 1);
                *self.thread.stack.last_mut().unwrap() = result;

                self.ip += 2;
            }};
        }

        macro_rules! inline_register_primitive {
            ($name:tt) => {{
                let read_local = &self.instructions[self.ip];
                let push_const = &self.instructions[self.ip + 1];

                // get the local
                // let offset = self.stack_frames.last().map(|x| x.index).unwrap_or(0);
                let offset = self.get_offset();
                let local_value =
                    self.thread.stack[read_local.payload_size.to_usize() + offset].clone();

                // get the const
                let const_val = self.constants.get_value(push_const.payload_size.to_usize());

                let result = match $name(&[local_value, const_val]) {
                    Ok(value) => value,
                    Err(e) => return Err(e.set_span_if_none(self.current_span())),
                };

                self.thread.stack.push(result);

                self.ip += 2;
            }};
        }

        // TODO: Directly call the binary operation with the value as an isize
        macro_rules! inline_register_primitive_immediate {
            ($name:tt) => {{
                let read_local = &self.instructions[self.ip];
                let push_const = &self.instructions[self.ip + 1];

                // get the local
                // let offset = self.stack_frames.last().map(|x| x.index).unwrap_or(0);
                let offset = self.get_offset();
                let local_value =
                    self.thread.stack[read_local.payload_size.to_usize() + offset].clone();

                // get the const value, if it can fit into the value...
                let const_val = SteelVal::IntV(push_const.payload_size.to_usize() as isize);

                // sub_handler_none_int

                let result = match $name(&[local_value, const_val]) {
                    Ok(value) => value,
                    Err(e) => return Err(e.set_span_if_none(self.current_span())),
                };

                self.thread.stack.push(result);

                self.ip += 2;
            }};
        }

        loop {
            // Maybe take this out?
            self.safepoint_or_interrupt()?;

            #[cfg(feature = "op-code-profiling")]
            crate::steel_vm::profiling::record_start_op(self.instructions[self.ip]);

            // Process the op code
            // TODO: Just build up a slice, don't directly store the full vec of op codes

            // assert_eq!(self.spans.len(), self.instructions.len());

            #[cfg(feature = "dynamic")]
            if let Some(pat) = self.thread.profiler.process_opcode(
                &self.instructions[self.ip].op_code,
                self.ip,
                &self.instructions,
                // Grab the current stack frame
                self.thread.stack_frames.last().map(|x| x.function.as_ref()),
            ) {
                // if count > 1000 {
                log::debug!(target: "super-instructions", "Found a hot pattern, creating super instruction...");

                log::debug!(target: "super-instructions", "{:#?}", pat);
            }

            // println!("{:?}", self.instructions[self.ip]);

            // let now = crate::time::Instant::now();

            // TODO -> don't just copy the value from the instructions
            // We don't need to do that... Figure out a way to just take a reference to the value
            // Perhaps if the instructions are guaranteed to be immutable references that cannot be mutated
            // The cost of moving the instruction out of the vector is not what we want. Perhaps move instructions
            // into its own local array since we don't recur in this function?

            // cur_inst = self.instructions[self.ip];

            // Try to eliminate the current instruction variable
            // We can elide the reads, and instead opt to just go for values directly on the instructions
            // Otherwise, we're going to be copying the instruction _every_ time we iterate which is going to slow down the loop
            // We'd rather just reference the instruction and call it a day

            let instr = self.instructions[self.ip];

            match instr {
                #[cfg(feature = "jit2")]
                DenseInstruction {
                    op_code: OpCode::DynSuperInstruction,
                    ..
                } => {
                    if self.thread.debugging && self.run_interpreted_copy() {
                        continue;
                    }

                    // Entering the context of the native code.
                    // If at any point we deopt, we should check this flag on the
                    // runtime, which tells the function to just return and let
                    // the runtime do the thing now.
                    self.is_native = true;

                    #[cfg(feature = "biased")]
                    {
                        self.thread_id = Some(steel_rc::ThreadId::current_thread());
                    }

                    let tramp = self.thread.trampoline;

                    let function = &self.thread.stack_frames.last().unwrap().function;
                    // Empty only for a lambda made before a background compile
                    // of its body landed.
                    let fn_ptr = function
                        .super_instructions()
                        .or_else(|| jit::resolve_background_entry(function))
                        .unwrap();

                    // Did we return a value? If we have a result, then we did, otherwise, we did not?
                    //
                    // Is this right? Maybe we just need to check the is native part?
                    let trace = crate::config::config().jit_trace;
                    steel_parser::process_state! {
                        #[state(Runtime)]
                        static TN: std::sync::atomic::AtomicUsize =
                            std::sync::atomic::AtomicUsize::new(0);
                    }
                    let n = if trace {
                        TN.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
                    } else {
                        usize::MAX
                    };
                    if trace && n < 20 {
                        eprintln!(
                            "[enter {n}] frames={} stack={} sp={} pop={} ip={}",
                            self.thread.stack_frames.len(),
                            self.thread.stack.len(),
                            self.sp,
                            self.pop_count,
                            self.ip
                        );
                    }

                    let jt = crate::config::config().jit_trace;
                    if jt {
                        eprintln!(
                            "[in ] frames={} stack={} sp={} pop={} ip={} fn={:?}",
                            self.thread.stack_frames.len(),
                            self.thread.stack.len(),
                            self.sp,
                            self.pop_count,
                            self.ip,
                            self.thread.stack_frames.last().map(|f| f.function.id)
                        );
                    }

                    let maybe_result = (tramp)(self as _, fn_ptr);

                    if jt {
                        eprintln!(
                            "[out] frames={} stack={} sp={} pop={} ip={} native={} res={}",
                            self.thread.stack_frames.len(),
                            self.thread.stack.len(),
                            self.sp,
                            self.pop_count,
                            self.ip,
                            self.is_native,
                            if self.result.is_some() { "set" } else { "-" }
                        );
                    }

                    if trace && n < 20 {
                        eprintln!(
                            "[leave {n}] result={maybe_result:?} native={} frames={} stack={} sp={} pop={} ip={}",
                            self.is_native, self.thread.stack_frames.len(),
                            self.thread.stack.len(), self.sp, self.pop_count, self.ip
                        );
                    }

                    // Only describes this dispatch, so clear it on the way out.
                    // A stale true left by the early return below shifts the
                    // enclosing frame's stack by one slot on a re-entrant call.
                    let was_native = core::mem::replace(&mut self.is_native, false);

                    if let Some(res) = self.result.take() {
                        return res;
                    }

                    if was_native {
                        self.thread.stack.push(maybe_result);
                    }
                }

                DenseInstruction {
                    op_code: OpCode::POPN,
                    payload_size,
                    ..
                } => {
                    let last = self.thread.stack.pop().unwrap();
                    self.thread
                        .stack
                        .truncate(self.thread.stack.len() - payload_size.to_usize());
                    self.thread.stack.push(last);
                    self.ip += 1;
                }

                DenseInstruction {
                    op_code: OpCode::POPSINGLE,
                    ..
                } => {
                    self.thread.stack.pop();
                    self.ip += 1;
                }

                DenseInstruction {
                    op_code: OpCode::POPPURE,
                    ..
                } => {
                    if let Some(r) = self.handle_pop_pure() {
                        return r;
                    }
                }

                DenseInstruction {
                    op_code: OpCode::SUBREGISTER1,
                    ..
                } => {
                    let read_local = &self.instructions[self.ip + 1];

                    // get the local
                    // let offset = frame.index;
                    // let offset = self.stack_frames.last().map(|x| x.index).unwrap_or(0);
                    let offset = self.get_offset();
                    let local_value =
                        self.thread.stack[read_local.payload_size.to_usize() + offset].clone();

                    let result = match subtract_primitive(&[local_value, SteelVal::IntV(1)]) {
                        Ok(value) => value,
                        Err(e) => return Err(e.set_span_if_none(self.current_span())),
                    };

                    self.thread.stack.push(result);

                    self.ip += 2;
                }

                // Specialization of specific library functions!
                DenseInstruction {
                    op_code: OpCode::CONS,
                    ..
                } => {
                    cons_handler(self)?;
                }

                DenseInstruction {
                    op_code: OpCode::Apply,
                    // payload_size,
                    ..
                } => {
                    todo!()
                }

                DenseInstruction {
                    op_code: OpCode::LIST,
                    payload_size,
                    ..
                } => {
                    list_handler(self, payload_size.to_usize())?;
                }

                DenseInstruction {
                    op_code: OpCode::VECTORREF,
                    ..
                } => {
                    let index = self.thread.stack.pop().unwrap();
                    let last_mut = self.thread.stack.last_mut().unwrap();

                    let result = match vec_ref(last_mut, &index) {
                        Ok(value) => value,
                        Err(e) => return Err(e.set_span_if_none(self.current_span())),
                    };

                    *last_mut = result;

                    self.ip += 2;
                }

                DenseInstruction {
                    op_code: OpCode::LISTREF,
                    ..
                } => {
                    listref_handler(self)?;
                }

                DenseInstruction {
                    op_code: OpCode::NEWBOX,
                    ..
                } => {
                    new_box_handler(self)?;
                }

                DenseInstruction {
                    op_code: OpCode::UNBOX,
                    ..
                } => {
                    // unbox_handler(self)?;

                    let last = self.thread.stack.last_mut().unwrap();
                    if let SteelVal::HeapAllocated(var) = last {
                        *last = var.get();
                    } else {
                        stop!(TypeMismatch => format!("Unable to unbox non box: {}", last); self.current_span())
                    }
                    self.ip += 2;
                }

                DenseInstruction {
                    op_code: OpCode::UNBOXCALL,
                    payload_size,
                    ..
                } => {
                    let mut last = self.thread.stack.pop().unwrap();
                    if let SteelVal::HeapAllocated(var) = last {
                        last = var.get();
                    } else {
                        stop!(TypeMismatch => format!("Unable to unbox non box: {}", last); self.current_span())
                    }
                    self.ip += 2;
                    self.handle_function_call(last, payload_size.to_usize())?;
                }

                DenseInstruction {
                    op_code: OpCode::UNBOXTAIL,
                    payload_size,
                    ..
                } => {
                    let mut last = self.thread.stack.pop().unwrap();
                    if let SteelVal::HeapAllocated(var) = last {
                        last = var.get();
                    } else {
                        stop!(TypeMismatch => format!("Unable to unbox non box: {}", last); self.current_span())
                    }
                    self.ip += 2;
                    self.handle_tail_call(last, payload_size.to_usize())?
                }

                DenseInstruction {
                    op_code: OpCode::SETBOX,
                    ..
                } => {
                    setbox_handler(self)?;
                }

                DenseInstruction {
                    op_code: OpCode::CAR,
                    ..
                } => {
                    car_handler(self)?;
                }

                DenseInstruction {
                    op_code: OpCode::NOT,
                    ..
                } => {
                    not_handler(self)?;
                }

                DenseInstruction {
                    op_code: OpCode::CDR,
                    ..
                } => {
                    cdr_handler(self)?;
                }

                DenseInstruction {
                    op_code: OpCode::ADDREGISTER,
                    ..
                } => {
                    inline_register_primitive!(add_primitive)
                }
                DenseInstruction {
                    op_code: OpCode::SUBREGISTER,
                    ..
                } => {
                    inline_register_primitive!(subtract_primitive)
                }
                DenseInstruction {
                    op_code: OpCode::LTEREGISTER,
                    ..
                } => {
                    inline_register_primitive!(lte_primitive)
                }
                DenseInstruction {
                    op_code: OpCode::ADDIMMEDIATE,
                    ..
                } => {
                    inline_register_primitive_immediate!(add_primitive)
                }
                DenseInstruction {
                    op_code: OpCode::SUBIMMEDIATE,
                    ..
                } => {
                    // inline_register_primitive_immediate!(subtract_primitive)

                    let read_local = &self.instructions[self.ip];
                    let push_const = &self.instructions[self.ip + 1];

                    // get the local
                    // let offset = self.stack_frames.last().map(|x| x.index).unwrap_or(0);
                    let offset = self.get_offset();
                    let l = &self.thread.stack[read_local.payload_size.to_usize() + offset];

                    // get the const value, if it can fit into the value...
                    let r = push_const.payload_size.to_usize() as isize;

                    let result = match l {
                        // Fast path with an integer, otherwise slow path
                        SteelVal::IntV(l) => {
                            match l.checked_sub(&r) {
                                Some(r) => SteelVal::IntV(r),
                                // Slow path
                                None => SteelVal::BigNum(Gc::new(BigInt::from(*l) - r)),
                            }
                        }

                        SteelVal::NumV(_)
                        | SteelVal::Rational(_)
                        | SteelVal::BigNum(_)
                        | SteelVal::BigRational(_) => {
                            // TODO: Create a specialized version of this!
                            subtract_primitive(&[l.clone(), SteelVal::IntV(r)])
                                .map_err(|x| x.set_span_if_none(self.current_span()))?
                        }
                        _ => {
                            cold();
                            stop!(TypeMismatch => "sub expected a number, found: {}", l)
                        }
                    };

                    self.thread.stack.push(result);

                    self.ip += 2;
                }
                DenseInstruction {
                    op_code: OpCode::LTEIMMEDIATE,
                    ..
                } => {
                    // inline_register_primitive_immediate!(subtract_primitive)
                    let read_local = &self.instructions[self.ip];
                    let push_const = &self.instructions[self.ip + 1];

                    // get the local
                    // let offset = self.stack_frames.last().map(|x| x.index).unwrap_or(0);
                    let offset = self.get_offset();
                    let l = &self.thread.stack[read_local.payload_size.to_usize() + offset];

                    // get the const value, if it can fit into the value...
                    let r = push_const.payload_size.to_usize() as isize;

                    // sub_handler_none_int

                    // TODO: Probably elide the stack push if the next inst is an IF
                    // let result = lte_handler_none_int(self, local_value, const_val)?;

                    let result = match l {
                        SteelVal::IntV(_)
                        | SteelVal::NumV(_)
                        | SteelVal::Rational(_)
                        | SteelVal::BigNum(_)
                        | SteelVal::BigRational(_) => l.clone() <= SteelVal::IntV(r),
                        _ => {
                            stop!(TypeMismatch => format!("lte expected an number, found: {}", l); self.current_span())
                        }
                    };

                    self.thread.stack.push(SteelVal::BoolV(result));

                    self.ip += 2;
                }
                DenseInstruction {
                    op_code: OpCode::LTEIMMEDIATEIF,
                    ..
                } => {
                    // inline_register_primitive_immediate!(subtract_primitive)

                    let read_local = &self.instructions[self.ip];
                    let push_const = &self.instructions[self.ip + 1];

                    // get the local
                    // let offset = self.stack_frames.last().map(|x| x.index).unwrap_or(0);
                    let offset = self.get_offset();
                    let l = &self.thread.stack[read_local.payload_size.to_usize() + offset];

                    // get the const value, if it can fit into the value...
                    let r = push_const.payload_size.to_usize() as isize;

                    // sub_handler_none_int

                    // TODO: Probably elide the stack push if the next inst is an IF
                    // let result = lte_handler_none_int(self, local_value, const_val)?;

                    let result = match l {
                        SteelVal::IntV(_)
                        | SteelVal::NumV(_)
                        | SteelVal::Rational(_)
                        | SteelVal::BigNum(_)
                        | SteelVal::BigRational(_) => l.clone() <= SteelVal::IntV(r),
                        _ => {
                            stop!(TypeMismatch => format!("lte expected an number, found: {}", l); self.current_span())
                        }
                    };

                    self.ip += 2;

                    // change to truthy...
                    if result {
                        self.ip += 1;
                    } else {
                        self.ip = self.instructions[self.ip].payload_size.to_usize();
                    }
                }

                DenseInstruction {
                    op_code: OpCode::ADD,
                    payload_size,
                    ..
                } => {
                    add_handler_payload(self, payload_size.to_usize())?;
                    // inline_primitive!(add_primitive, payload_size)
                }
                DenseInstruction {
                    op_code: OpCode::BINOPADD,
                    ..
                } => {
                    // add_handler_payload(self, 2)?;

                    let right = self.thread.stack.pop().unwrap();
                    let left = self.thread.stack.last_mut().unwrap();

                    let result = match add_two_fallible(left, &right) {
                        Ok(value) => value,
                        Err(e) => return Err(e.set_span_if_none(self.current_span())),
                    };

                    *left = result;

                    self.ip += 2;
                }

                DenseInstruction {
                    op_code: OpCode::BINOPADDTAIL,
                    ..
                } => {
                    let right = self.thread.stack.pop().unwrap();
                    let left = self.thread.stack.pop().unwrap();

                    let result = match add_handler_none_none(&left, &right) {
                        Ok(value) => value,
                        Err(e) => return Err(e.set_span_if_none(self.current_span())),
                    };

                    // *left = result;

                    if let Some(r) = self.handle_pop_pure_value(result) {
                        return r;
                    }

                    // self.ip += 2;
                }

                DenseInstruction {
                    op_code: OpCode::SUB,
                    payload_size,
                    ..
                } => {
                    sub_handler_payload(self, payload_size.to_usize())?;
                    // inline_primitive!(subtract_primitive, payload_size)
                }
                DenseInstruction {
                    op_code: OpCode::MUL,
                    payload_size,
                    ..
                } => {
                    inline_primitive!(multiply_primitive, payload_size)
                }
                DenseInstruction {
                    op_code: OpCode::DIV,
                    payload_size,
                    ..
                } => inline_primitive!(divide_primitive, payload_size),

                DenseInstruction {
                    op_code: OpCode::EQUAL,
                    payload_size,
                    ..
                } => {
                    inline_primitive!(equality_primitive, payload_size);
                }

                DenseInstruction {
                    op_code: OpCode::EQUAL2,
                    ..
                } => {
                    let top = self.thread.stack.pop().unwrap();
                    let last = self.thread.stack.last_mut().unwrap();
                    *last = SteelVal::BoolV(last == &top);
                    self.ip += 2;
                }

                DenseInstruction {
                    op_code: OpCode::EQUALCONST,
                    payload_size,
                } => {
                    self.constants
                        .get_map(payload_size.to_usize(), |const_value: &SteelVal| {
                            let last = self.thread.stack.last_mut().unwrap();
                            let res = last == const_value;
                            *last = SteelVal::BoolV(res);
                        });

                    self.ip += 3;
                }

                DenseInstruction {
                    op_code: OpCode::NUMEQUAL,
                    ..
                } => {
                    number_equality_handler(self)?;
                }

                DenseInstruction {
                    op_code: OpCode::NULL,
                    ..
                } => {
                    // Simply fast path case for checking null or empty
                    let last = self.thread.stack.last_mut().unwrap();
                    let result = is_empty(last);
                    *last = SteelVal::BoolV(result);
                    self.ip += 2;
                }

                DenseInstruction {
                    op_code: OpCode::NULLIF,
                    ..
                } => {
                    // Simply fast path case for checking null or empty
                    let last = self.thread.stack.pop().unwrap();
                    let result = is_empty(&last);
                    self.ip += 2;
                    if result {
                        self.ip += 1;
                    } else {
                        self.ip = self.instructions[self.ip].payload_size.to_usize();
                    }
                }

                DenseInstruction {
                    op_code: OpCode::LTE,
                    payload_size,
                    ..
                } => {
                    lte_handler_payload(self, payload_size.to_usize())?;
                    // inline_primitive!(lte_primitive, payload_size);
                }

                DenseInstruction {
                    op_code: OpCode::LT,
                    payload_size,
                    ..
                } => {
                    // #[cfg(feature = "jit2")]
                    lt_handler_payload(self, payload_size.to_usize())?;
                }

                DenseInstruction {
                    op_code: OpCode::GT,
                    payload_size,
                    ..
                } => {
                    // #[cfg(feature = "jit2")]
                    gt_handler_payload(self, payload_size.to_usize())?;
                }

                DenseInstruction {
                    op_code: OpCode::GTE,
                    payload_size,
                    ..
                } => {
                    // #[cfg(feature = "jit2")]
                    gte_handler_payload(self, payload_size.to_usize())?;
                }

                DenseInstruction {
                    op_code: OpCode::VOID,
                    ..
                } => {
                    self.thread.stack.push(SteelVal::Void);
                    self.ip += 1;
                }
                DenseInstruction {
                    op_code: OpCode::SET,
                    payload_size,
                    ..
                } => self.handle_set(payload_size.to_usize())?,
                DenseInstruction {
                    op_code: OpCode::PUSHCONST,
                    payload_size,
                    ..
                } => {
                    let val = self.constants.get_value(payload_size.to_usize());
                    self.thread.stack.push(val);
                    self.ip += 1;
                }
                DenseInstruction {
                    op_code: OpCode::PUSH,
                    payload_size,
                    ..
                } => self.handle_push(payload_size.to_usize())?,
                DenseInstruction {
                    op_code: OpCode::READLOCAL,
                    payload_size,
                    ..
                } => self.handle_local(payload_size.to_usize())?,
                DenseInstruction {
                    op_code: OpCode::READLOCAL0,
                    ..
                } => local_handler0(self)?,
                DenseInstruction {
                    op_code: OpCode::READLOCAL1,
                    ..
                } => local_handler1(self)?,
                DenseInstruction {
                    op_code: OpCode::READLOCAL2,
                    ..
                } => local_handler2(self)?,
                DenseInstruction {
                    op_code: OpCode::READLOCAL3,
                    ..
                } => local_handler3(self)?,
                DenseInstruction {
                    op_code: OpCode::READCAPTURED,
                    payload_size,
                    ..
                } => self.handle_read_captures(payload_size.to_usize())?,
                DenseInstruction {
                    op_code: OpCode::MOVEREADLOCAL,
                    payload_size,
                    ..
                } => self.handle_move_local(payload_size.to_usize())?,
                // TODO: Introduce macro for this
                DenseInstruction {
                    op_code: OpCode::MOVEREADLOCAL0,
                    ..
                } => {
                    let offset = self.get_offset();
                    let value = self.move_from_stack(offset);

                    self.thread.stack.push(value);
                    self.ip += 1;
                }
                DenseInstruction {
                    op_code: OpCode::MOVEREADLOCAL1,
                    ..
                } => {
                    let offset = self.get_offset();
                    let value = self.move_from_stack(offset + 1);

                    self.thread.stack.push(value);
                    self.ip += 1;
                }
                DenseInstruction {
                    op_code: OpCode::MOVEREADLOCAL2,
                    ..
                } => {
                    let offset = self.get_offset();
                    let value = self.move_from_stack(offset + 2);

                    self.thread.stack.push(value);
                    self.ip += 1;
                }

                DenseInstruction {
                    op_code: OpCode::MOVEREADLOCAL3,
                    ..
                } => {
                    let offset = self.get_offset();
                    let value = self.move_from_stack(offset + 3);

                    self.thread.stack.push(value);
                    self.ip += 1;
                }

                DenseInstruction {
                    op_code: OpCode::SETLOCAL,
                    payload_size,
                    ..
                } => self.handle_set_local(payload_size.to_usize()),

                DenseInstruction {
                    op_code: OpCode::TRUE,
                    ..
                } => {
                    self.thread.stack.push(SteelVal::BoolV(true));
                    self.ip += 1;
                }

                DenseInstruction {
                    op_code: OpCode::FALSE,
                    ..
                } => {
                    self.thread.stack.push(SteelVal::BoolV(false));
                    self.ip += 1;
                }

                DenseInstruction {
                    op_code: OpCode::LOADINT0,
                    ..
                } => {
                    self.thread.stack.push(SteelVal::INT_ZERO);
                    self.ip += 1;
                }
                DenseInstruction {
                    op_code: OpCode::LOADINT1,
                    ..
                } => {
                    self.thread.stack.push(SteelVal::INT_ONE);
                    self.ip += 1;
                }
                DenseInstruction {
                    op_code: OpCode::LOADINT2,
                    ..
                } => {
                    self.thread.stack.push(SteelVal::INT_TWO);
                    self.ip += 1;
                }

                DenseInstruction {
                    op_code: OpCode::LOADINT1POP,
                    ..
                } => {
                    // self.thread.stack.push(SteelVal::INT_TWO);
                    self.ip += 1;
                    if let Some(r) = self.handle_pop_pure_value(SteelVal::INT_ONE) {
                        return r;
                    }
                }

                // DenseInstruction {
                //     op_code: OpCode::CGLOCALCONST,
                //     payload_size,
                //     ..
                // } => {
                //     let read_local = &self.instructions[self.ip + 1];
                //     let push_const = &self.instructions[self.ip + 2];

                //     // Snag the function
                //     let func = self
                //         .thread
                //         .global_env
                //         .repl_lookup_idx(payload_size.to_usize());

                //     // get the local
                //     // let offset = self.stack_frames.last().map(|x| x.index).unwrap_or(0);
                //     let offset = self.get_offset();
                //     let local_value =
                //         self.thread.stack[read_local.payload_size.to_usize() + offset].clone();

                //     // get the const
                //     let const_val = self.constants.get(push_const.payload_size.to_usize());

                //     self.handle_lazy_function_call(func, local_value, const_val)?;
                // }
                DenseInstruction {
                    op_code: OpCode::READLOCAL0CALLGLOBAL,
                    // payload_size,
                    ..
                } => {
                    // Handling the local
                    let offset = self.get_offset();
                    let value = self.thread.stack[offset].clone();
                    self.thread.stack.push(value);
                    self.ip += 1;

                    //
                    let payload_size = self.instructions[self.ip].payload_size;
                    self.ip += 1;
                    let next_inst = self.instructions[self.ip];

                    // TODO: Handle lazy function call instead to avoid pushing on
                    // to the stack if necessary
                    self.handle_call_global(
                        payload_size.to_usize(),
                        next_inst.payload_size.to_usize(),
                    )?;
                }

                DenseInstruction {
                    op_code: OpCode::READLOCAL1CALLGLOBAL,
                    // payload_size,
                    ..
                } => {
                    let offset = self.get_offset();
                    let value = self.thread.stack[offset + 1].clone();
                    self.thread.stack.push(value);
                    self.ip += 1;

                    // assert!(self.ip + 2 < self.instructions.len());

                    let payload_size = self.instructions[self.ip].payload_size;
                    self.ip += 1;
                    let next_inst = self.instructions[self.ip];

                    self.handle_call_global(
                        payload_size.to_usize(),
                        next_inst.payload_size.to_usize(),
                    )?;
                }

                DenseInstruction {
                    op_code: OpCode::CALLGLOBAL | OpCode::CALLPRIMITIVE,
                    payload_size,
                    ..
                } => {
                    // println!("Calling primitive");
                    self.ip += 1;
                    let next_inst = self.instructions[self.ip];
                    self.handle_call_global(
                        payload_size.to_usize(),
                        next_inst.payload_size.to_usize(),
                    )?;
                }

                DenseInstruction {
                    op_code: OpCode::CALLGLOBALNOARITY,
                    payload_size,
                    ..
                } => {
                    self.ip += 1;
                    let next_inst = self.instructions[self.ip];
                    self.handle_call_global_no_arity(
                        payload_size.to_usize(),
                        next_inst.payload_size.to_usize(),
                    )?;
                }

                /*
                DenseInstruction {
                    op_code: OpCode::CALLGLOBALIF,
                    payload_size,
                    ..
                } => {
                    self.ip += 1;
                    let next_inst = self.instructions[self.ip];
                    let res = self.handle_call_global_no_stack(
                        payload_size.to_usize(),
                        next_inst.payload_size.to_usize(),
                    )?;

                    // If there is something, then we can move on to the if. Otherwise
                    // we've yielded control back to the calling function.
                    if let Some(value) = res {
                        if value.is_truthy() {
                            self.ip += 1;
                        } else {
                            self.ip = self.instructions[self.ip].payload_size.to_usize();
                        }
                    }
                }
                */
                DenseInstruction {
                    op_code:
                        OpCode::CALLGLOBALTAIL
                        | OpCode::CALLPRIMITIVETAIL
                        | OpCode::CALLGLOBALTAILNOARITY,
                    payload_size,
                    ..
                } => {
                    let next_inst = self.instructions[self.ip + 1];
                    // self.handle_tail_call_global(
                    //     payload_size.to_usize(),
                    //     next_inst.payload_size.to_usize(),
                    // )?;

                    let stack_func = self.thread.defined_global(payload_size.to_usize())?;
                    self.ip += 1;
                    let payload_size = next_inst.payload_size.to_usize();
                    // self.handle_tail_call(stack_func, next_inst.payload_size.to_usize());

                    use SteelVal::*;

                    match stack_func {
                        FuncV(f) => {
                            let last_index = self.thread.stack.len() - payload_size;
                            let result =
                                match self.thread.enter_safepoint(move |ctx: &SteelThread| {
                                    f(&ctx.stack[last_index..])
                                }) {
                                    Ok(v) => v,
                                    Err(e) => return Err(e.set_span_if_none(self.current_span())),
                                };

                            // This is the old way... lets see if the below way improves the speed
                            self.thread.stack.truncate(last_index);
                            if let Some(r) = self.handle_pop_pure_value(result) {
                                return r;
                            }
                            Ok(())
                        }
                        MutFunc(f) => self.call_primitive_mut_func(f, payload_size),
                        BoxedFunction(f) => self.call_boxed_func(f.func(), payload_size),
                        Closure(closure) => {
                            self.new_handle_tail_call_closure(closure, payload_size)
                        }
                        BuiltIn(f) => self.call_builtin_func(f, payload_size),
                        CustomStruct(s) => self.call_custom_struct(&s, payload_size),
                        MutableStruct(s) => self.call_mutable_struct(&s, payload_size),
                        ContinuationFunction(cc) => self.call_continuation(cc),
                        _ => {
                            // println!("{:?}", self.stack);
                            // println!("{:?}", self.stack_index);
                            // println!("Bad tail call");
                            // crate::core::instructions::pretty_print_dense_instructions(&self.instructions);
                            stop!(BadSyntax => format!("TailCall - Application not a procedure or function type
                    not supported: {stack_func}"); self.current_span());
                        }
                    }?
                }

                DenseInstruction {
                    op_code: OpCode::FUNC | OpCode::FUNCNOARITY,
                    payload_size,
                    ..
                } => {
                    // TODO: @Matt -> don't pop the function off of the stack, just read it from there directly.
                    let func = self.thread.stack.pop().unwrap();
                    self.handle_function_call(func, payload_size.to_usize())?;
                }
                // Tail call basically says "hey this function is exiting"
                // In the closure case, transfer ownership of the stack to the called function
                DenseInstruction {
                    op_code: OpCode::TAILCALL | OpCode::TAILCALLNOARITY,
                    payload_size,
                    ..
                } => {
                    let func = self.thread.stack.pop().unwrap();
                    self.handle_tail_call(func, payload_size.to_usize())?
                }
                DenseInstruction {
                    op_code: OpCode::IF,
                    payload_size,
                    ..
                } => {
                    // change to truthy...
                    if self.thread.stack.pop().unwrap().is_truthy() {
                        self.ip += 1;
                    } else {
                        self.ip = payload_size.to_usize();
                    }
                }

                DenseInstruction {
                    op_code: OpCode::SELFTAILCALLNOARITY,
                    payload_size,
                } => {
                    // println!("self tail cail: {:?}", self.thread.stack);
                    let current_arity = payload_size.to_usize();

                    // let last_stack_frame = self.thread.stack_frames.last().unwrap();

                    // #[cfg(feature = "dynamic")]
                    // {
                    //     last_stack_frame.function.increment_call_count();
                    // }

                    // self.instructions = last_stack_frame.function.body_exp();
                    // dbg!(last_stack_frame.sp);
                    // dbg!(self.sp);

                    // self.sp = last_stack_frame.sp;

                    self.ip = 0;

                    // TODO: Adjust the stack for multiple arity functions
                    // let offset = last_stack_frame.sp;

                    // We should have arity at this point, drop the stack up to this point
                    // take the last arity off the stack, go back and replace those in order
                    // [... arg1 arg2 arg3]
                    //      ^^^ <- back = this index
                    // offset = the start of the stack frame
                    // Copy the arg1 arg2 arg3 values to
                    // [... frame-start ... arg1 arg2 arg3]
                    //      ^^^^^^~~~~~~~~
                    let back = self.thread.stack.len() - current_arity;
                    let _ = self.thread.stack.drain(self.sp..back);
                }

                DenseInstruction {
                    op_code: OpCode::TCOJMP,
                    payload_size,
                    ..
                } => {
                    // println!("tcojmp: {:?}", self.thread.stack);
                    let mut current_arity = payload_size.to_usize();

                    let last_stack_frame = self.thread.stack_frames.last().unwrap();

                    // #[cfg(feature = "dynamic")]
                    // {
                    //     last_stack_frame.function.increment_call_count();
                    // }

                    // self.instructions = last_stack_frame.function.body_exp();
                    // self.spans = last_stack_frame.function.spans();
                    // self.sp = last_stack_frame.sp;

                    // crate::core::instructions::pretty_print_dense_instructions(&self.instructions);

                    // panic!("Stopping");

                    self.ip = 0;

                    // TODO: Adjust the stack for multiple arity functions
                    let is_multi_arity = last_stack_frame.function.is_multi_arity;
                    let original_arity = last_stack_frame.function.arity();
                    let payload_size = current_arity;
                    // let new_arity = &mut closure_arity;

                    // TODO: Reuse the original list allocation, if it exists.
                    if likely(!is_multi_arity) {
                        if unlikely(original_arity != payload_size) {
                            stop!(ArityMismatch => format!("function expected {} arguments, found {}", original_arity, payload_size); self.current_span());
                        }
                    } else {
                        // println!(
                        //     "multi closure function, multi arity, arity: {:?} - called with: {:?}",
                        //     original_arity, payload_size
                        // );

                        if payload_size < original_arity - 1 {
                            stop!(ArityMismatch => format!("function expected at least {} arguments, found {}", original_arity - 1, payload_size); self.current_span());
                        }

                        // (define (test x . y))
                        // (test 1 2 3 4 5)
                        // in this case, arity = 2 and payload size = 5
                        // pop off the last 4, collect into a list
                        let amount_to_remove = 1 + payload_size - original_arity;

                        let values = self
                            .thread
                            .stack
                            .drain(self.thread.stack.len() - amount_to_remove..)
                            .collect();

                        let list = SteelVal::ListV(values);

                        self.thread.stack.push(list);

                        current_arity = original_arity;
                    }

                    // let offset = self.stack_index.last().copied().unwrap_or(0);
                    // let offset = last_stack_frame.sp;

                    // We should have arity at this point, drop the stack up to this point
                    // take the last arity off the stack, go back and replace those in order
                    // [... arg1 arg2 arg3]
                    //      ^^^ <- back = this index
                    // offset = the start of the stack frame
                    // Copy the arg1 arg2 arg3 values to
                    // [... frame-start ... arg1 arg2 arg3]
                    //      ^^^^^^~~~~~~~~
                    let back = self.thread.stack.len() - current_arity;
                    // for i in 0..current_arity {
                    //     self.stack[offset + i] = self.stack[back + i].clone();
                    // }

                    let _ = self.thread.stack.drain(self.sp..back);
                }

                // Blindly go to the next instructions
                DenseInstruction {
                    op_code: OpCode::JMP,
                    payload_size,
                    ..
                } => {
                    self.ip = payload_size.to_usize();
                }

                // If the JMP points to a pop, just pop
                DenseInstruction {
                    op_code: OpCode::POPJMP,
                    ..
                } => {
                    // self.ip = payload_size.to_usize();
                    if let Some(r) = self.handle_pop_pure() {
                        return r;
                    }
                }

                DenseInstruction {
                    op_code: OpCode::BEGINSCOPE,
                    ..
                } => {
                    self.ip += 1;
                }

                DenseInstruction {
                    op_code: OpCode::LetVar,
                    ..
                } => {
                    // println!("At let var: {:#?}", self.thread.stack);
                    self.ip += 1;
                }

                DenseInstruction {
                    op_code: OpCode::SETALLOC,
                    ..
                } => set_alloc_handler(self)?,
                DenseInstruction {
                    op_code: OpCode::READALLOC,
                    ..
                } => read_alloc_handler(self)?,

                DenseInstruction {
                    op_code: OpCode::ALLOC,
                    ..
                } => alloc_handler(self)?,
                DenseInstruction {
                    op_code: OpCode::LETENDSCOPE,
                    ..
                } => {
                    let_end_scope_handler(self)?;
                }
                DenseInstruction {
                    op_code: OpCode::BIND,
                    payload_size,
                    ..
                } => self.handle_bind(payload_size.to_usize()),
                DenseInstruction {
                    op_code: OpCode::NEWSCLOSURE,
                    payload_size,
                    ..
                } => self.handle_new_start_closure(payload_size.to_usize())?,
                DenseInstruction {
                    op_code: OpCode::PUREFUNC,
                    payload_size,
                    ..
                } => self.handle_pure_function(payload_size.to_usize()),
                DenseInstruction {
                    op_code: OpCode::SDEF,
                    ..
                } => self.handle_start_def(),
                DenseInstruction {
                    op_code: OpCode::EDEF,
                    ..
                } => {
                    self.ip += 1;
                }
                DenseInstruction {
                    op_code: OpCode::Arity,
                    ..
                } => {
                    self.ip += 1;
                }
                DenseInstruction {
                    op_code: OpCode::PANIC,
                    ..
                } => self.handle_panic(self.current_span())?,
                DenseInstruction {
                    op_code: OpCode::PASS,
                    ..
                } => {
                    self.ip += 1;
                }

                DenseInstruction {
                    op_code: OpCode::VEC,
                    payload_size,
                } => {
                    let payload = payload_size.to_usize();
                    let len = payload / 2;
                    let bytes = payload % 2 != 0;

                    // let args = self.thread.stack.split_off(self.thread.stack.len() - len);

                    let args = self
                        .thread
                        .stack
                        .drain(self.thread.stack.len() - len..)
                        .collect::<Vec<_>>();

                    let val = if bytes {
                        let buffer: Vec<_> = args
                            .into_iter()
                            .flat_map(|val| {
                                let int = val.int_or_else(|| "unexpected non integer");

                                debug_assert!(int.is_ok());

                                int.ok()
                            })
                            .flat_map(|int| {
                                let byte = u8::try_from(int);

                                debug_assert!(byte.is_ok());
                                byte.ok()
                            })
                            .collect();

                        SteelVal::ByteVector(crate::rvals::SteelByteVector::new(buffer))
                    } else {
                        SteelVal::VectorV(crate::rvals::SteelVector(Gc::new(args.into())))
                    };

                    self.thread.stack.push(val);
                    self.ip += 1;
                }

                // DenseInstruction {
                //     op_code: OpCode::ECLOSURE,
                //     ..
                // } => {
                //     self.ip += 1;
                // }

                // match_dynamic_super_instructions!()
                _ => {
                    #[cfg(feature = "dynamic")]
                    // TODO: Dispatch on the function here for super instructions!
                    dynamic::vm_match_dynamic_super_instruction(self, instr)?;

                    // crate::core::instructions::pretty_print_dense_instructions(&self.instructions);
                    // panic!(
                    //     "Unhandled opcode: {:?} @ {}",
                    //     self.instructions[self.ip], self.ip
                    // );
                }
            }

            #[cfg(feature = "op-code-profiling")]
            crate::steel_vm::profiling::record_next_op(self.instructions[self.ip]);
        }
    }

    fn move_from_stack(&mut self, offset: usize) -> SteelVal {
        core::mem::replace(&mut self.thread.stack[offset], SteelVal::Void)
    }

    pub(crate) fn current_span_for_index(&self, ip: usize) -> Span {
        self.thread
            .stack_frames
            .last()
            .map(|x| x.function.id)
            .and_then(|x| {
                self.thread
                    .function_interner
                    .spans
                    .get(&x)
                    .and_then(|x| x.get(ip))
            })
            .or_else(|| self.root_spans.get(ip))
            .copied()
            .unwrap_or_default()
    }

    /// For a debugger: runs `program`, of one top level form, compiled while
    /// this thread is stopped, as a function called from here (as `eval`
    /// does), and returns its value
    pub(crate) fn run_debugger_program(
        &mut self,
        program: crate::compiler::program::Executable,
    ) -> Result<SteelVal> {
        let crate::compiler::program::Executable {
            instructions,
            spans,
            ..
        } = program;
        let ([body], [spans]) = (&instructions[..], &spans[..]) else {
            stop!(Generic => "the debugger's code made {} top level forms", instructions.len());
        };
        let mut body: Vec<DenseInstruction> = body.iter().copied().collect();
        let Some(last) = body.last_mut() else {
            stop!(Generic => "the debugger's code compiled to nothing");
        };
        last.op_code = OpCode::POPPURE;
        let function_id = crate::compiler::code_gen::fresh_function_id() as u32;
        let function = Gc::new(ByteCodeLambda::new(
            function_id,
            InstructionPointer::from(body),
            0,
            false,
            CaptureVec::new(),
        ));
        self.thread
            .function_interner
            .add_spans(function_id, spans.clone(), &function.body_exp);
        self.call_with_args(&function, [])
    }

    // For a debugger: pops the frames above the one at `index`, as unwinding
    // does
    fn debugger_pop_above(&mut self, index: usize) {
        while self.thread.stack_frames.len() > index + 1 {
            let Some(last) = self.thread.stack_frames.pop() else {
                break;
            };
            self.pop_count -= 1;
            let dying = self.thread.stack.get(last.sp as usize..).unwrap_or(&[]);
            Continuation::close_marks_on_return(self, &last, dying);
        }
    }

    /// For a debugger: returns `value` from the frame at `index` of the stack
    /// and goes on in its caller, as if the function had returned it. The
    /// frames above it are popped as unwinding does. They and it must be of
    /// this run, it not its first (`debugger::Stop::return_from` checks).
    pub(crate) fn debugger_return(&mut self, index: usize, value: SteelVal) {
        self.debugger_pop_above(index);
        let Some(last) = self.thread.stack_frames.pop() else {
            return;
        };
        self.pop_count -= 1;
        let dying = self.thread.stack.get(last.sp as usize..).unwrap_or(&[]);
        Continuation::close_marks_on_return(self, &last, dying);
        self.thread.stack.truncate(last.sp as usize);
        self.thread.stack.push(value);
        self.ip = last.ip as usize;
        self.instructions = last.instructions;
        self.sp = self.get_last_stack_frame_sp();
    }

    /// For a debugger: runs the function of the frame at `index` again from
    /// its start, with the arguments in its first slots. The frames above it
    /// are popped as unwinding does, and what it attached to its frame
    /// (handlers, marks) goes.
    pub(crate) fn debugger_retry(&mut self, index: usize) {
        self.debugger_pop_above(index);
        let Some(mut frame) = self.thread.stack_frames.pop() else {
            return;
        };
        let dying = self
            .thread
            .stack
            .get(frame.sp as usize..)
            .unwrap_or(&[]);
        Continuation::close_marks_on_return(self, &frame, dying);
        frame.attachments = None;
        let sp = frame.sp as usize;
        self.thread.stack.truncate(sp + frame.function.arity());
        self.instructions = frame.function.body_exp();
        self.ip = 0;
        self.sp = sp;
        self.thread.stack_frames.push(frame);
    }

    /// While debugging, the function about to start in native code runs in the
    /// interpreter instead: its frame gets a copy of the function whose body
    /// has the first instruction the jit replaced, and no compiled entry. The
    /// frame holds the copy, as does whatever captures the frame. False if
    /// the first instruction wasn't kept.
    #[cfg(feature = "jit2")]
    #[cold]
    fn run_interpreted_copy(&mut self) -> bool {
        let Some(frame) = self.thread.stack_frames.last_mut() else {
            return false;
        };
        let Some(first) = frame.function.header else {
            return false;
        };
        let key = frame.function.body_exp.as_ptr() as usize;
        let body = match self.thread.debug_bodies.get(&key) {
            Some((_, copy)) => copy.clone(),
            None => {
                let mut instructions: Vec<_> = frame.function.body_exp.iter().copied().collect();
                instructions[0].op_code = first;
                let copy = InstructionPointer::from(instructions);
                crate::values::functions::register_body(&copy);
                // Holding the original keeps its address from being reused
                self.thread
                    .debug_bodies
                    .insert(key, (frame.function.body_exp.clone(), copy.clone()));
                copy
            }
        };
        let mut function = (*frame.function).clone();
        function.body_exp = body.clone();
        function.set_super_instructions(None);
        frame.function = Gc::new(function);
        self.instructions = RootedInstructions::new(body);
        true
    }

    // #[inline(always)]
    // TODO: This is definitely an issue - if the instruction stack is empty,
    // We will probably end up grabbing a garbage span
    fn current_span(&self) -> Span {
        self.current_span_for_index(self.ip)
    }

    pub(crate) fn previous_span(&self) -> Span {
        self.current_span_for_index(self.ip - 1)
    }

    // TODO: Tail calls see to obfuscate the proper span information.
    // These will need to be rewritten, somehow, assuming we have knowledge
    // if the last function was called in tail position.
    /// The span of the call that entered the running function. A call site
    /// with no place in any source, like one in code a compiler pass wrote, is
    /// part of whatever called that code, so the search moves on to its caller.
    fn enclosing_span(&self) -> Option<Span> {
        let frames = &self.thread.stack_frames;
        let call_site = |index: usize| {
            let frame = &frames[index];
            if frame.ip <= 1 {
                return None;
            }
            let at = frame.ip as usize - 1;
            if index == 0 {
                self.root_spans.get(at).copied()
            } else {
                self.thread
                    .function_interner
                    .spans
                    .get(&frames[index - 1].function.id)
                    .and_then(|spans| spans.get(at))
                    .copied()
            }
        };

        let nearest = call_site(frames.len().checked_sub(1)?);
        (0..frames.len())
            .rev()
            .filter_map(call_site)
            .find(|span| span.source_id.is_some())
            .or(nearest)
    }

    // TODO: Anytime we genuinely close a continuation mark, we should check that we
    // are not in a recursive installment of the VM. Any recursive call sharing the
    // stack will need to be instrumented with the point in time that we are at
    // with respect to the existing continuation.
    #[inline(always)]
    fn close_continuation_marks(&self, last: &StackFrame) -> bool {
        // TODO: @Matt - continuation marks should actually do something here
        // What we'd like: This marks the stack frame going out of scope. Since it is going out of scope,
        // the stack frame should check if there are marks here, specifying that we should grab
        // the values out of the existing frame, and "close" the open continuation. That way the continuation (if called)
        // does not need to actually copy the entire frame eagerly, but rather can do so lazily.
        Continuation::close_marks(self, last)
    }

    #[inline(always)]
    fn handle_pop_pure_value(&mut self, value: SteelVal) -> Option<Result<SteelVal>> {
        // println!("calling pop pure value: {}", value);
        // Check that the amount we're looking to pop and the function stack length are equivalent
        // otherwise we have a problem
        // println!("{} - {}", self.pop_count, self.thread.stack_frames.len());
        self.pop_count -= 1;

        let last = self.thread.stack_frames.pop();

        // let should_return = self.stack_frames.is_empty();
        let should_continue = self.pop_count != 0;

        if should_continue {
            let last = last.unwrap();

            let rollback_index = last.sp;

            Continuation::close_marks_on_return(
                self,
                &last,
                self.thread
                    .stack
                    .get(rollback_index as usize..)
                    .unwrap_or(&[]),
            );
            self.thread.stack.truncate(rollback_index as _);
            self.thread.stack.push(value);

            self.ip = last.ip as _;
            self.instructions = last.instructions;

            self.sp = self.get_last_stack_frame_sp();

            None
        } else {
            let ret_val = Ok(value);

            let rollback_index = last
                .map(|x| {
                    self.close_continuation_marks(&x);
                    x.sp
                })
                .unwrap_or(0);

            // Move forward past the pop
            self.ip += 1;

            self.thread.stack.truncate(rollback_index as _);
            self.sp = 0;

            Some(ret_val)
        }
    }

    #[inline(always)]
    fn handle_pop_pure(&mut self) -> Option<Result<SteelVal>> {
        // Check that the amount we're looking to pop and the function stack length are equivalent
        // otherwise we have a problem
        // println!("{} - {}", self.pop_count, self.thread.stack_frames.len());
        self.pop_count -= 1;

        let last = self.thread.stack_frames.pop();

        // let should_return = self.stack_frames.is_empty();
        let should_continue = self.pop_count != 0;

        if should_continue {
            let last = last.unwrap();
            // let last = unsafe { last.unwrap_unchecked() };

            let rollback_index = last.sp as _;

            // The return value is on top and survives the frame
            let top = self.thread.stack.len().saturating_sub(1);
            Continuation::close_marks_on_return(
                self,
                &last,
                self.thread.stack.get(rollback_index..top).unwrap_or(&[]),
            );

            let _ = self
                .thread
                .stack
                .drain(rollback_index..self.thread.stack.len() - 1);

            // println!("Stack at pop: {:?}", self.thread.stack);
            // println!("rollback index: {}", rollback_index);

            // for value in other {
            //     self.thread.delayed_dropper.push(value);
            // }

            self.ip = last.ip as _;
            self.instructions = last.instructions;

            self.sp = self.get_last_stack_frame_sp();

            None
        } else {
            let ret_val = self.thread.stack.pop().ok_or_else(|| {
                SteelErr::new(ErrorKind::Generic, "stack empty at pop".to_string())
                    .with_span(self.current_span())
            });

            let rollback_index = last
                .map(|x| {
                    self.close_continuation_marks(&x);
                    x.sp
                })
                .unwrap_or(0);

            // Move forward past the pop
            self.ip += 1;

            self.thread.stack.truncate(rollback_index as _);
            self.sp = 0;

            Some(ret_val)
        }
    }

    #[inline(always)]
    fn get_last_stack_frame_sp(&self) -> usize {
        self.thread
            .stack_frames
            .last()
            .map(|x| x.sp as _)
            .unwrap_or(0)
    }

    // #[inline(always)]
    fn handle_panic(&mut self, span: Span) -> Result<()> {
        let error_message = self.thread.stack.pop().unwrap();
        stop!(Generic => error_message.to_string(); span);
    }

    // TODO: One neat thing to do here would be to
    // put a guard to move the value out of the top level before
    // the expression for the set, in an effort to try to
    // get in place mutation.
    // Basically a `MoveReadGlobal`
    fn handle_set(&mut self, index: usize) -> Result<()> {
        let _ = self.thread.enter_safepoint(|thread| thread.heap.lock_arc());
        let value_to_assign = self.thread.stack.pop().unwrap();
        let value = self.thread.set_global(index, value_to_assign)?;

        self.thread.stack.push(value);
        self.ip += 1;
        Ok(())
    }

    #[inline(always)]
    fn handle_call_global(&mut self, index: usize, payload_size: usize) -> Result<()> {
        // TODO: Lazily fetch the function. Avoid cloning where relevant.
        // Boxed functions probably _should_ be rooted in the modules?
        let func = self.thread.defined_global(index)?;
        self.handle_global_function_call(func, payload_size)
    }

    #[inline(always)]
    fn handle_call_global_no_arity(&mut self, index: usize, payload_size: usize) -> Result<()> {
        // TODO: Lazily fetch the function. Avoid cloning where relevant.
        // Boxed functions probably _should_ be rooted in the modules?
        let func = self.thread.defined_global(index)?;
        self.handle_global_function_call_no_arity(func, payload_size)
    }

    #[allow(unused)]
    #[inline(always)]
    fn handle_call_global_no_stack(
        &mut self,
        index: usize,
        payload_size: usize,
    ) -> Result<Option<SteelVal>> {
        // TODO: Lazily fetch the function. Avoid cloning where relevant.
        // Boxed functions probably _should_ be rooted in the modules?
        let func = self.thread.defined_global(index)?;
        self.handle_global_function_call_no_stack(func, payload_size)
    }

    #[inline(always)]
    fn handle_push(&mut self, index: usize) -> Result<()> {
        let value = self.thread.defined_global(index)?;

        self.thread.stack.push(value);
        self.ip += 1;
        Ok(())
    }

    #[inline(always)]
    fn handle_local(&mut self, index: usize) -> Result<()> {
        // println!("STACK HERE: {:?}", self.thread.stack);
        // let offset = self.stack_frames.last().map(|x| x.index).unwrap_or(0);
        let offset = self.get_offset();

        let value = self.thread.stack[index + offset].clone();
        self.thread.stack.push(value);
        self.ip += 1;
        Ok(())
    }

    // How many captures?
    fn handle_read_captures(&mut self, index: usize) -> Result<()> {
        // println!(
        //     "Reading capture: super instruction: {} - multi arity: {} - contains pure func: {}",
        //     self.thread
        //         .stack_frames
        //         .last()
        //         .unwrap()
        //         .function
        //         .super_instructions()
        //         .is_some(),
        //     self.thread
        //         .stack_frames
        //         .last()
        //         .unwrap()
        //         .function
        //         .is_multi_arity,
        //     self.thread
        //         .stack_frames
        //         .last()
        //         .unwrap()
        //         .function
        //         .body_exp
        //         .iter()
        //         .any(|x| matches!(x.op_code, OpCode::PUREFUNC))
        // );

        let value = self.thread.stack_frames.last().unwrap().function.captures()[index].clone();
        self.thread.stack.push(value);
        self.ip += 1;
        Ok(())
    }

    // #[inline(always)]
    fn handle_move_local(&mut self, index: usize) -> Result<()> {
        // let offset = self.stack_frames.last().map(|x| x.index).unwrap_or(0);
        // let offset = self.stack_frames.last().unwrap().index;
        let offset = self.get_offset();
        let value = self.move_from_stack(index + offset);

        // println!("Move read local: {} -> {}", index, value);

        self.thread.stack.push(value);
        self.ip += 1;
        Ok(())
    }

    // Read a pure function's header at `self.ip`, leaving `self.ip` at its
    // body. Gives the interned closure, or a new lambda (its spans interned)
    // that the caller compiles and interns, and the index after the body.
    #[inline(always)]
    fn read_pure_function(&mut self, offset: usize) -> (PureFunction, usize) {
        assert!(self.ip < self.instructions.len());

        self.ip += 1;

        let is_multi_arity = self.instructions[self.ip].payload_size.to_u32() == 1;

        self.ip += 1;

        // Check whether this is a let or a rooted function
        let closure_id = self.instructions[self.ip].payload_size.to_u32();

        // if is_multi_arity {
        //     println!("Found multi arity function");
        // }

        self.ip += 1;

        // TODO - used to be offset - 2, now 3 with the multi arity
        let forward_jump = offset - 2;
        // let forward_jump = offset;

        // TODO clean this up a bit
        // hold the spot for where we need to jump aftwards
        let forward_index = self.ip + forward_jump;

        let lambda = if let Some(prototype) = self
            .thread
            .function_interner
            .pure_function_interner
            .get(&closure_id)
        {
            PureFunction::Interned(prototype.clone())
        } else {
            // debug_assert!(self.instructions[forward_index - 1].op_code == OpCode::ECLOSURE);

            // TODO -> this is probably quite slow
            // If extraneous lets are lifted, we probably don't need this
            // or if instructions get stored in some sort of shared memory so I'm not deep cloning the window

            let forward_jump_index = self.ip + forward_jump - 1;

            // Construct the closure body using the offsets from the payload
            // used to be - 1, now - 2
            let closure_body = self.instructions[self.ip..forward_jump_index].into();

            let spans = if let Some(spans) = self
                .thread
                .stack_frames
                .last()
                .and_then(|x| self.thread.function_interner.spans.get(&x.function.id))
            {
                if forward_jump_index >= spans.len() {
                    // TODO: This is a bug! We can panic here if we are
                    // not running on the root?
                    // self.root_spans[self.ip..forward_jump_index].into()
                    if let Some(span_range) = self.root_spans.get(self.ip..forward_jump_index) {
                        span_range.to_vec().into()
                    } else {
                        Shared::from(Vec::new())
                    }
                } else {
                    spans[self.ip..forward_jump_index].into()
                }
            } else {
                // TODO: Under certain circumstances, it is possible we're doing some funky
                // call/cc business, and the rooted spans don't make it back on during the call/cc
                // section of the evaluation. In this case, we should try to optimistically store
                // all of the spans that we have, rather than doing it lazily like we're doing now.
                // See this body of code for an offending edge case:
                /*

                λ > (define the-empty-cont #f)
                λ > (call/cc (lambda (k) (set! the-empty-cont k)))
                => #false
                λ > the-empty-cont
                => #<procedure>
                λ > (+ 10 20 30 40 (call/cc (k) (the-empty-cont k) k))
                error[E02]: FreeIdentifier
                  ┌─ :1:26
                  │
                1 │ (+ 10 20 30 40 (call/cc (k) (the-empty-cont k) k))
                  │                          ^ k

                λ > (+ 10 20 30 40 (call/cc (lambda (k) (the-empty-cont k) k)))
                => #<procedure>
                λ > ((+ 10 20 30 40 (call/cc (lambda (k) (the-empty-cont k) k))) 100)
                => #<procedure>
                λ > (+ 10 20 30 40 (call/cc (lambda (k) (the-empty-cont k) k)))
                => #<procedure>
                λ > ((+ 10 20 30 40 (call/cc (lambda (k) (the-empty-cont k) k))))
                => #<procedure>
                λ > ((+ 10 20 30 40 (call/cc (lambda (k) (the-empty-cont k) k))) 10)
                => #<procedure>
                λ > ((+ 10 20 30 40 (call/cc (lambda (k) (the-empty-cont k) k))) 100)
                => #<procedure>
                λ > (define the-next-cont #f)
                λ > (+ 10 20 30 40 (call/cc (lambda (k) (set! the-next-cont k) k)))
                error[E03]: TypeMismatch
                  ┌─ :1:2
                  │
                1 │ (+ 10 20 30 40 (call/cc (lambda (k) (set! the-next-cont k) k)))
                  │  ^ + expects a number, found: (Continuation)

                λ > (+ 10 20 30 40 (call/cc (lambda (k) (set! the-next-cont k) (the-empty-cont #f))))

                => #false
                λ > the-next-cont
                => #<procedure>
                λ > (the-next-cont 10)
                => 110
                λ > (+ 10 20 30 40 (call/cc (lambda (k) (set! the-next-cont k) (the-empty-cont #f))) (begin (displayln "hello world") 100))
                => #false
                λ > (the-next-cont 10)
                hello world
                => 210
                // λ > (+ 10 20 30 40 (call/cc (lambda (k) (set! the-next-cont k) (the-empty-cont #f))) (begin (displayln "hello world") (call/cc (lambda (k) (set! the-next-cont k) (the-empty-cont #f))) 100))
                => #false
                λ > (the-next-cont 10)
                hello world
                thread 'main' panicked at crates/steel-core/src/steel_vm/vm.rs:2699:32:
                range end index 31 out of range for slice of length 4
                note: run with `RUST_BACKTRACE=1` environment variable to display a backtrace

                                */
                // self.root_spans[self.ip..forward_jump_index].into()
                if let Some(span_range) = self.root_spans.get(self.ip..forward_jump_index) {
                    span_range.to_vec().into()
                } else {
                    Shared::from(Vec::new())
                }
            };

            // snag the arity from the eclosure instruction
            let arity = self.instructions[forward_index - 1].payload_size;

            let constructed_lambda = ByteCodeLambda::new(
                closure_id,
                closure_body,
                arity.to_usize(),
                is_multi_arity,
                CaptureVec::new(),
            );

            // Put the spans into the interner as well
            self.thread
                .function_interner
                .spans
                .insert(closure_id, spans);

            PureFunction::New(closure_id, constructed_lambda)
        };

        (lambda, forward_index)
    }

    fn handle_pure_function(&mut self, offset: usize) {
        let (lambda, forward_index) = self.read_pure_function(offset);

        let constructed_lambda = match lambda {
            PureFunction::Interned(lambda) => lambda,
            PureFunction::New(closure_id, constructed_lambda) => {
                // The jit wants a Gc it can point self calls at before the real
                // lambda exists, so hand it a placeholder and move the finished one
                // into that same allocation afterwards.
                #[cfg(feature = "jit2")]
                let constructed_lambda = {
                    let mut fake_lambda = ByteCodeLambda::default();
                    fake_lambda.id = closure_id;
                    fake_lambda.body_exp = constructed_lambda.body_exp.clone();
                    // The jit reads the callee's arity off this for self calls, so
                    // it has to be the real one. With the default arity of 0 no self
                    // call matches and each goes through the helper, and a variadic
                    // function's self calls look fixed arity.
                    fake_lambda.arity = constructed_lambda.arity;
                    fake_lambda.is_multi_arity = constructed_lambda.is_multi_arity;

                    let mut slot = Gc::new(fake_lambda);

                    // Maybe slot:
                    let maybe_bind = self.instructions.get(forward_index + 1).and_then(|x| {
                        if matches!(x.op_code, OpCode::BIND) {
                            Some(x.payload_size.to_usize())
                        } else {
                            None
                        }
                    });

                    let (constructed_lambda, background_job) = if crate::config::config().jit
                        && cfg!(not(all(target_os = "windows", target_arch = "aarch64")))
                    {
                        jit::jit_compile_lambda_deferred(
                            self,
                            constructed_lambda,
                            Some(&mut slot),
                            maybe_bind,
                        )
                    } else {
                        (constructed_lambda, None)
                    };

                    unsafe {
                        *steel_rc::BiasedRc::get_mut_unchecked(&mut slot.0) = constructed_lambda;
                    }

                    // Submit only once the lambda is in its final allocation, since
                    // the worker compiles against it and installs into it.
                    if let Some(job) = background_job {
                        jit::submit_background_job(job, &slot);
                    }

                    slot
                };

                #[cfg(not(feature = "jit2"))]
                let constructed_lambda = Gc::new(constructed_lambda);

                self.thread.function_interner.intern_pure_function(
                    closure_id,
                    Gc::clone(&constructed_lambda),
                    &self.instructions,
                );

                constructed_lambda
            }
        };

        let value = SteelVal::Closure(constructed_lambda);

        self.thread.stack.push(value);

        self.ip = forward_index;
    }

    // Read a closure's header and captures at `self.ip`, leaving `self.ip` at
    // its body. Gives an instance of the interned prototype, or a new lambda
    // with its captures and spans that the caller compiles and interns, and
    // the index after the body.
    #[inline(always)]
    fn read_closure(&mut self, offset: usize) -> (NewClosure, usize) {
        assert!(self.ip < self.instructions.len());

        self.ip += 1;

        let is_multi_arity = self.instructions[self.ip].payload_size.to_u32() == 1;

        self.ip += 1;

        // Get the ID of the function
        let closure_id = self.instructions[self.ip].payload_size.to_u32();

        self.ip += 1;

        // TODO - used to be offset - 2, now 3 with the multi arity
        // let forward_jump = offset;
        let forward_jump = offset - 3;
        // println!("Forward jump: {}", forward_jump);

        // Snag the number of upvalues here
        let ndefs = self.instructions[self.ip].payload_size.to_usize();
        self.ip += 1;

        // TODO preallocate size
        let mut captures = CaptureVec::with_capacity(ndefs);

        // TODO clean this up a bit
        // hold the spot for where we need to jump aftwards
        let forward_index = self.ip + forward_jump;

        // Insert metadata
        // TODO: We probably can get a bit better than this.
        // A lot of the captures are static, I'm not quite sure we necessarily need to patch down _every_ single one
        // each time, especially since each lambda is a standalone instance of this.

        // Top level %plain-let with closures will panic here:
        // (%plain-let ((foo 10) (bar 20)) (lambda (+ foo bar)))
        // So, this should probably do something like this:

        if let Some(guard) = self.thread.stack_frames.last() {
            let stack_index = self.get_offset();

            for _ in 0..ndefs {
                let instr = self.instructions[self.ip];
                match (instr.op_code, instr.payload_size) {
                    (OpCode::COPYCAPTURESTACK, n) => {
                        let offset = stack_index;
                        let value = self.thread.stack[n.to_usize() + offset].clone();
                        captures.push(value);
                    }
                    (OpCode::COPYCAPTURECLOSURE, n) => {
                        debug_assert!(
                            !self.thread.stack_frames.is_empty(),
                            "Trying to capture from closure that doesn't exist",
                        );

                        debug_assert!((n.to_usize()) < guard.function.captures().len());

                        let value = guard.function.captures()[n.to_usize()].clone();

                        captures.push(value);
                    }
                    (l, _) => {
                        crate::core::instructions::pretty_print_dense_instructions(
                            &self.instructions,
                        );
                        panic!(
                            "Something went wrong in closure construction!, found: {:?} @ {}",
                            l, self.ip,
                        );
                    }
                }
                self.ip += 1;
            }
        } else {
            // let stack_index = self.stack_index.last().copied().unwrap_or(0);
            // let stack_index = self.stack_frames.last().map(|x| x.index).unwrap_or(0);
            let stack_index = self.get_offset();

            for _ in 0..ndefs {
                let instr = self.instructions[self.ip];
                match (instr.op_code, instr.payload_size) {
                    (OpCode::COPYCAPTURESTACK, n) => {
                        let offset = stack_index;
                        let value = self.thread.stack[n.to_usize() + offset].clone();
                        captures.push(value);
                    }
                    (l, _) => {
                        panic!(
                            "Something went wrong in closure construction!, found: {:?} @ {}",
                            l, self.ip,
                        );
                    }
                }
                self.ip += 1;
            }
        }

        let lambda = if let Some(prototype) = self
            .thread
            .function_interner
            .closure_interner
            .get(&closure_id)
        {
            NewClosure::Instance(ByteCodeLambda::from_prototype(prototype, captures))
        } else {
            // log::trace!("Constructing closure for the first time");

            debug_assert!(self.instructions[forward_index - 1].op_code == OpCode::ECLOSURE);

            // debug_assert!(self.ip + forward_jump - 1 <= self.instructions.len())

            if forward_index - 1 > self.instructions.len() {
                crate::core::instructions::pretty_print_dense_instructions(
                    self.instructions.as_ref(),
                );
                println!("Forward index: {}", self.ip + forward_jump - 1);
                println!("Length: {}", self.instructions.len());
                panic!("Out of bounds forward jump");
            }

            let forward_jump_index = forward_index - 1;

            // Construct the closure body using the offsets from the payload
            // used to be - 1, now - 2
            let closure_body = self.instructions[self.ip..forward_jump_index].into();
            // let spans = self.spans[self.ip..forward_jump_index].into();

            let spans = if let Some(spans) = self
                .thread
                .stack_frames
                .last()
                .and_then(|x| self.thread.function_interner.spans.get(&x.function.id))
            {
                if forward_jump_index >= spans.len() {
                    // self.root_spans[self.ip..forward_jump_index].into()

                    if let Some(span_range) = self.root_spans.get(self.ip..forward_jump_index) {
                        span_range.to_vec().into()
                    } else {
                        Shared::from(Vec::new())
                    }
                } else {
                    spans[self.ip..forward_jump_index].into()
                }
            } else {
                // TODO: This seems to be causing an error
                // self.root_spans[self.ip..forward_jump_index].into()

                // For now, lets go ahead and use this... hack to get us going
                if let Some(span_range) = self.root_spans.get(self.ip..forward_jump_index) {
                    span_range.to_vec().into()
                } else {
                    Shared::from(Vec::new())
                }
            };

            // snag the arity from the eclosure instruction
            let arity = self.instructions[forward_jump_index].payload_size;

            let constructed_lambda = ByteCodeLambda::new(
                closure_id,
                closure_body,
                arity.to_usize(),
                is_multi_arity,
                CaptureVec::new(),
            );

            NewClosure::New {
                closure_id,
                lambda: constructed_lambda,
                captures,
                spans,
            }
        };

        (lambda, forward_index)
    }

    fn handle_new_start_closure(&mut self, offset: usize) -> Result<()> {
        let (lambda, forward_index) = self.read_closure(offset);

        // TODO: Consider moving these captures into the interned closure directly
        // Its possible we're just doing a lot of extra capturing that way if we repeatedly copy things
        let constructed_lambda = match lambda {
            NewClosure::Instance(lambda) => lambda,
            NewClosure::New {
                closure_id,
                lambda: constructed_lambda,
                captures,
                spans,
            } => {
                #[cfg(not(feature = "jit2"))]
                let mut constructed_lambda = constructed_lambda;

                #[cfg(feature = "jit2")]
                let mut constructed_lambda = if crate::config::config().jit {
                    let (lambda, background_job) =
                        jit::jit_compile_lambda_deferred(self, constructed_lambda, None, None);
                    // The prototype is interned by value, so the worker gets a
                    // copy. They share the body, which the install patches and
                    // instances resolve the entry by.
                    if let Some(job) = background_job {
                        jit::submit_background_job(job, &Gc::new(lambda.clone()));
                    }
                    lambda
                } else {
                    constructed_lambda
                };

                self.thread.function_interner.intern_closure(
                    closure_id,
                    constructed_lambda.clone(),
                    &self.instructions,
                );

                // Put the spans into the interner
                self.thread
                    .function_interner
                    .spans
                    .insert(closure_id, spans);

                constructed_lambda.set_captures(captures);

                constructed_lambda
            }
        };

        let value = SteelVal::Closure(Gc::new(constructed_lambda));

        self.thread.stack.push(value);

        self.ip = forward_index;
        Ok(())
    }

    // #[inline(always)]
    fn handle_bind(&mut self, payload_size: usize) {
        // Guard against the heap
        let _ = self.thread.enter_safepoint(|thread| thread.heap.lock_arc());

        let value = self.thread.stack.pop().unwrap();

        #[cfg(feature = "sync")]
        self.thread.with_locked_env(move |_, env| {
            env.repl_define_idx(payload_size, value);
        });

        #[cfg(not(feature = "sync"))]
        self.thread.with_locked_env(move |this| {
            this.global_env.repl_define_idx(payload_size, value);
        });

        self.ip += 1;
    }

    // #[inline(always)]
    fn handle_set_local(&mut self, index: usize) {
        let value_to_set = self.thread.stack.pop().unwrap();
        let offset = self.get_offset();
        // let offset = self.stack_frames.last().map(|x| x.index).unwrap_or(0);

        let old_index = index + offset;

        assert!(old_index < self.thread.stack.len());

        // Modify the stack and change the value to the new one
        let old_value = core::mem::replace(&mut self.thread.stack[old_index], value_to_set);

        self.thread.stack.push(old_value);
        self.ip += 1;
    }

    // Set local value:
    // this thing needs to be spilled? Does this work properly?
    #[cfg(feature = "jit2")]
    fn handle_set_local_value(&mut self, index: usize, value_to_set: SteelVal) -> SteelVal {
        let offset = self.get_offset();
        // let offset = self.stack_frames.last().map(|x| x.index).unwrap_or(0);

        let old_index = index + offset;

        assert!(old_index < self.thread.stack.len());

        // Modify the stack and change the value to the new one
        let old_value = core::mem::replace(&mut self.thread.stack[old_index], value_to_set);

        self.ip += 1;

        old_value
    }

    // Calls the given function in tail position.
    fn new_handle_tail_call_closure(
        &mut self,
        closure: Gc<ByteCodeLambda>,
        payload_size: usize,
    ) -> Result<()> {
        self.cut_sequence();

        let mut new_arity = payload_size;

        self.adjust_stack_for_multi_arity(&closure, payload_size, &mut new_arity)?;

        let last = self.thread.stack_frames.last_mut().unwrap();

        let offset = last.sp as _;

        // We should have arity at this point, drop the stack up to this point
        // take the last arity off the stack, go back and replace those in order
        let back = self.thread.stack.len() - new_arity;

        let _ = self.thread.stack.drain(offset..back);

        self.instructions = closure.body_exp();

        last.set_function(closure);

        self.ip = 0;
        Ok(())
    }

    #[inline(always)]
    fn adjust_stack_for_multi_arity(
        &mut self,
        closure: &Gc<ByteCodeLambda>,
        payload_size: usize,
        new_arity: &mut usize,
    ) -> Result<()> {
        if likely(!closure.is_multi_arity) {
            if unlikely(closure.arity() != payload_size) {
                stop!(ArityMismatch => format!("function expected {} arguments, found {}", closure.arity(), payload_size); self.current_span());
            }
        } else {
            // println!(
            //     "multi closure function, multi arity, arity: {:?}",
            //     closure.arity()
            // );

            if payload_size < closure.arity() - 1 {
                stop!(ArityMismatch => format!("function expected at least {} arguments, found {}", closure.arity() - 1, payload_size); self.current_span());
            }

            // (define (test x . y))
            // (test 1 2 3 4 5)
            // in this case, arity = 2 and payload size = 5
            // pop off the last 4, collect into a list
            let amount_to_remove = 1 + payload_size - closure.arity();

            let values = self
                .thread
                .stack
                .drain(self.thread.stack.len() - amount_to_remove..)
                .collect();
            // .split_off(self.thread.stack.len() - amount_to_remove);

            let list = SteelVal::ListV(values);

            self.thread.stack.push(list);

            *new_arity = closure.arity();

            // println!("Stack after list conversion: {:?}", self.stack);
        }

        // else if closure.arity() != payload_size {
        //     stop!(ArityMismatch => format!("function expected {} arguments, found {}", closure.arity(), payload_size); self.current_span());
        // }

        Ok(())
    }

    #[inline(always)]
    fn cut_sequence(&mut self) {
        #[cfg(feature = "dynamic")]
        if let Some(pat) = self.thread.profiler.cut_sequence(
            &self.instructions,
            self.thread.stack_frames.last().map(|x| x.function.as_ref()),
        ) {
            log::debug!(target: "super-instructions", "Found a hot pattern, creating super instruction...");
            log::debug!(target: "super-instructions", "{:#?}", pat);

            // if USE_SUPER_INSTRUCTIONS {
            //     // Index of the starting opcode
            //     let start = pat.pattern.start;

            //     let id = self.thread.super_instructions.len();

            //     let guard = self.thread.stack_frames.last_mut().unwrap();

            //     // We don't want to repeatedly thrash by calculating hashes for the block pattern, so
            //     // we mark the tail of the block directly on the function itself.
            //     // guard.function.mark_block_tail(self.ip);

            //     // Next run should get the new sequence of opcodes
            //     let (head, _) = guard.function.update_to_super_instruction(start, id);

            //     let block = DynamicBlock::construct_basic_block(head, pat);
            //     self.thread.super_instructions.push(Rc::new(block));
            // }
        }
    }

    #[inline(always)]
    fn handle_tail_call(&mut self, stack_func: SteelVal, payload_size: usize) -> Result<()> {
        use SteelVal::*;

        match stack_func {
            FuncV(f) => self.call_primitive_func(f, payload_size),
            MutFunc(f) => self.call_primitive_mut_func(f, payload_size),
            BoxedFunction(f) => self.call_boxed_func(f.func(), payload_size),
            Closure(closure) => self.new_handle_tail_call_closure(closure, payload_size),
            BuiltIn(f) => self.call_builtin_func(f, payload_size),
            CustomStruct(s) => self.call_custom_struct(&s, payload_size),
            MutableStruct(s) => self.call_mutable_struct(&s, payload_size),
            ContinuationFunction(cc) => self.call_continuation(cc),
            _ => {
                // println!("{:?}", self.stack);
                // println!("{:?}", self.stack_index);
                // println!("Bad tail call");
                // crate::core::instructions::pretty_print_dense_instructions(&self.instructions);
                stop!(BadSyntax => format!("TailCall - Application not a procedure or function type
                    not supported: {stack_func}"); self.current_span());
            }
        }
    }

    // TODO: This is a bit of a concern; we're just going to clone
    // needlessly off the stack, only for the values to just get dropped
    // again on the other side. It might make a bit more sense (although)
    // it would be a chore - to instead move values?
    fn call_boxed_func(
        &mut self,
        func: &dyn Fn(&[SteelVal]) -> Result<SteelVal>,
        payload_size: usize,
    ) -> Result<()> {
        let last_index = self.thread.stack.len() - payload_size;

        let result = self
            .thread
            .enter_safepoint(|ctx| func(&ctx.stack[last_index..]))
            .map_err(|x| x.set_span_if_none(self.current_span()))?;

        // TODO: Drain, and push onto another thread to drop?
        self.thread.stack.truncate(last_index);
        self.thread.stack.push(result);
        self.ip += 1;
        Ok(())
    }

    // #[inline(always)]
    fn call_builtin_func(&mut self, func: BuiltInSignature, payload_size: usize) -> Result<()> {
        self.call_builtin_func_reporting(func, payload_size)
            .map(|_| ())
    }

    /// As `call_builtin_func`, reporting whether the builtin produced a value
    /// (`true`) or transferred control (`false`). `apply` and `call/cc` set up
    /// a frame and return nothing.
    ///
    /// This can't be inferred from the frame count, because `apply` in tail
    /// position replaces the current frame and leaves the count unchanged.
    fn call_builtin_func_reporting(
        &mut self,
        func: BuiltInSignature,
        payload_size: usize,
    ) -> Result<bool> {
        // println!("Calling builtin function");

        // Note: We Advance the pointer here. In the event we're calling a builtin that fusses with
        // the instruction pointer, we allow the function to override this. For example, call/cc will
        // advance the pointer - or perhaps, even fuss with the control flow.
        self.ip += 1;

        // TODO: Don't do this - just read directly from the stack
        let args = self
            .thread
            .stack
            .drain(self.thread.stack.len() - payload_size..)
            .collect::<SmallVec<[_; 4]>>();

        // Seen by collections while they're off the stack
        self.thread
            .synchronizer
            .builtin_arguments
            .0
            .push((args.as_ptr() as usize, args.len()));
        let _held = HeldArguments(&mut self.thread.synchronizer.builtin_arguments.0);

        let result = func(self, &args).map(|x| {
            x.map_err(|x| {
                // TODO: @Matt 4/24/2022 -> combine this into one function probably
                if x.has_span() {
                    x
                } else {
                    x.set_span_if_none(self.current_span())
                }
                // x.set_span_if_none(self.current_span())
            })
        });

        self.keep_escaping()?;

        if let Some(result) = result {
            self.thread.stack.push(result?);
            return Ok(true);
        }

        Ok(false)
    }

    // #[inline(always)]
    fn call_primitive_mut_func(
        &mut self,
        f: fn(&mut [SteelVal]) -> Result<SteelVal>,
        payload_size: usize,
    ) -> Result<()> {
        let last_index = self.thread.stack.len() - payload_size;

        // These kinds of functions aren't valid for a safepoint.
        let result = f(&mut self.thread.stack[last_index..])
            .map_err(|x| x.set_span_if_none(self.current_span()))?;

        self.thread.stack.truncate(last_index);
        self.thread.stack.push(result);

        self.ip += 1;
        Ok(())
    }

    // @Matt
    // TODO: This should handle tail calls as well!
    fn call_custom_struct(&mut self, s: &StructRef, payload_size: usize) -> Result<()> {
        if let Some(procedure) = s.maybe_proc() {
            if let SteelVal::HeapAllocated(h) = procedure {
                self.handle_global_function_call(h.get(), payload_size)
            } else {
                self.handle_global_function_call(procedure.clone(), payload_size)
            }
        } else {
            stop!(Generic => "Attempted to call struct as a function - no procedure found!");
        }
    }

    pub(crate) fn call_mutable_struct(
        &mut self,
        s: &crate::values::structs::MutableStructRef,
        payload_size: usize,
    ) -> Result<()> {
        if let Some(procedure) = s.maybe_proc() {
            self.handle_global_function_call(procedure, payload_size)
        } else {
            stop!(Generic => "Attempted to call struct as a function - no procedure found!");
        }
    }

    #[inline(always)]
    fn call_primitive_func(
        &mut self,
        f: fn(&[SteelVal]) -> Result<SteelVal>,
        payload_size: usize,
    ) -> Result<()> {
        let last_index = self.thread.stack.len() - payload_size;

        let result = match self
            .thread
            .enter_safepoint(move |ctx: &SteelThread| f(&ctx.stack[last_index..]))
        {
            Ok(v) => v,
            Err(e) => return Err(e.set_span_if_none(self.current_span())),
        };

        // This is the old way... lets see if the below way improves the speed
        self.thread.stack.truncate(last_index);
        self.thread.stack.push(result);

        self.ip += 1;
        Ok(())
    }

    // #[inline(always)]
    fn call_future_func(
        &mut self,
        // f: Shared<Box<dyn Fn(&[SteelVal]) -> Result<FutureResult>>>,
        f: BoxedAsyncFunctionSignature,
        payload_size: usize,
    ) -> Result<()> {
        let last_index = self.thread.stack.len() - payload_size;

        let result = SteelVal::FutureV(Gc::new(f(&self.thread.stack[last_index..])?));

        self.thread.stack.truncate(last_index);
        self.thread.stack.push(result);
        self.ip += 1;
        Ok(())
    }

    // #[inline(always)]
    // TODO: See if calling continuations can be implemented in terms of the core ABI
    // That way, we dont need a special "continuation" function
    fn call_continuation(&mut self, continuation: Continuation) -> Result<()> {
        let last =
            self.thread.stack.pop().ok_or_else(
                throw!(ArityMismatch => "continuation expected 1 argument, found none"),
            )?;

        self.enter_continuation(continuation, last)
    }

    /// Carries on from `continuation` with `value`, if it belongs to the
    /// run of the vm this is. If it belongs to one further out, the error
    /// this returns takes it there through the native code in between.
    fn enter_continuation(&mut self, continuation: Continuation, value: SteelVal) -> Result<()> {
        self.leave_for_continuation(&continuation, &value)?;

        Continuation::set_state_from_continuation(self, continuation)?;

        self.ip += 1;

        self.thread.stack.push(value);
        Ok(())
    }

    fn leave_for_continuation(
        &mut self,
        continuation: &Continuation,
        value: &SteelVal,
    ) -> Result<()> {
        let home = continuation.entry();
        if home == self.thread.current_entry() {
            return Ok(());
        }

        if self.thread.native_entries.contains(&home) {
            self.thread.escaping = Some((
                SteelVal::ContinuationFunction(continuation.clone()),
                value.clone(),
            ));
            return Err(escape_in_flight().with_span(self.current_span()));
        }

        stop!(Generic => "this continuation was captured under a call from native code that has returned"; self.current_span());
    }

    /// Called when a builtin returns. If it ran a function that called a
    /// continuation of an outer run, it may have swallowed the escape error
    /// and returned normally.
    #[inline(always)]
    fn keep_escaping(&self) -> Result<()> {
        if unlikely(self.thread.escaping.is_some()) {
            return Err(escape_in_flight().with_span(self.current_span()));
        }
        Ok(())
    }

    /// Whether the error just raised is a continuation on its way to this
    /// run, in which case the run has now carried on from it.
    fn land_escape(&mut self) -> Result<bool> {
        if self.thread.escaping_to() != Some(self.thread.current_entry()) {
            return Ok(false);
        }

        let Some((SteelVal::ContinuationFunction(continuation), value)) =
            self.thread.escaping.take()
        else {
            return Ok(false);
        };

        self.enter_continuation(continuation, value)?;
        Ok(true)
    }

    #[inline(always)]
    fn check_stack_overflow(&self) -> Result<()> {
        if CHECK_STACK_OVERFLOW {
            if unlikely(self.thread.stack_frames.len() >= STACK_LIMIT) {
                // let last_id = self.thread.stack_frames.last().unwrap().function.id;

                // last 100
                // let last = self
                //     .thread
                //     .stack_frames
                //     .get(self.thread.stack_frames.len() - 10000..self.thread.stack_frames.len())
                //     .unwrap();

                // let last = last.iter().map(|x| x.function.id).collect::<Vec<_>>();

                // dbg!(last);

                crate::core::instructions::pretty_print_dense_instructions(&self.instructions);
                stop!(Generic => "stack overflowed!"; self.current_span());
            }
        }

        Ok(())
    }

    #[inline(always)]
    fn get_offset(&self) -> usize {
        self.sp
        // self.stack_frames.last().map(|x| x.index).unwrap_or(0)
    }

    // // #[inline(always)]
    pub(crate) fn handle_function_call_closure(
        &mut self,
        closure: Gc<ByteCodeLambda>,
        payload_size: usize,
    ) -> Result<()> {
        self.cut_sequence();

        #[cfg(feature = "jit")]
        {
            closure.increment_call_count();
        }

        self.adjust_stack_for_multi_arity(&closure, payload_size, &mut 0)?;

        self.sp = self.thread.stack.len() - closure.arity();

        let instructions = closure.body_exp();

        self.thread.stack_frames.push(StackFrame::new(
            self.sp,
            closure,
            self.ip + 1,
            core::mem::replace(&mut self.instructions, instructions),
        ));

        self.check_stack_overflow()?;

        self.pop_count += 1;

        // self.instructions = instructions;

        self.ip = 0;
        Ok(())
    }

    // TODO improve this a bit
    // #[inline(always)]
    #[inline(always)]
    fn handle_function_call_closure_jit(
        &mut self,
        closure: Gc<ByteCodeLambda>,
        payload_size: usize,
    ) -> Result<()> {
        self.adjust_stack_for_multi_arity(&closure, payload_size, &mut 0)?;
        self.sp = self.thread.stack.len() - closure.arity();

        #[cfg(not(feature = "rooted-instructions"))]
        {
            let mut instructions = closure.body_exp();

            core::mem::swap(&mut instructions, &mut self.instructions);

            // Do this _after_ the multi arity business
            // TODO: can these rcs be avoided
            self.thread.stack_frames.push(
                StackFrame::new(self.sp, closure, self.ip + 1, instructions), // .with_span(self.current_span()),
            );
        }

        #[cfg(feature = "rooted-instructions")]
        {
            let frame = StackFrame {
                sp: self.sp as _,
                function: closure,
                ip: self.ip as u32 + 1,
                instructions: self.instructions,
                attachments: None,
                // _padding: Default::default(),
            };
            self.instructions = frame.function.body_exp();
            self.thread.stack_frames.push(frame);
        }

        self.check_stack_overflow()?;
        self.pop_count += 1;
        self.ip = 0;
        Ok(())
    }

    // TODO: We could also check if the frame is like, the existing one,
    // and if the locals are empty, we could fast path? Reuse the frames here?
    #[inline(always)]
    fn handle_function_call_closure_jit_no_arity(
        &mut self,
        closure: Gc<ByteCodeLambda>,
    ) -> Result<()> {
        self.sp = self.thread.stack.len() - closure.arity();

        #[cfg(not(feature = "rooted-instructions"))]
        {
            let mut instructions = closure.body_exp();

            core::mem::swap(&mut instructions, &mut self.instructions);

            // Do this _after_ the multi arity business
            // TODO: can these rcs be avoided
            self.thread.stack_frames.push(
                StackFrame::new(self.sp, closure, self.ip + 1, instructions), // .with_span(self.current_span()),
            );
        }

        #[cfg(feature = "rooted-instructions")]
        {
            let frame = StackFrame {
                sp: self.sp as _,
                function: closure,
                ip: self.ip as u32 + 1,
                instructions: self.instructions,
                attachments: None,
            };
            self.instructions = frame.function.body_exp();
            self.thread.stack_frames.push(frame);
        }

        self.check_stack_overflow()?;
        self.pop_count += 1;
        self.ip = 0;
        Ok(())
    }

    #[inline(always)]
    fn handle_global_function_call(
        &mut self,
        stack_func: SteelVal,
        payload_size: usize,
    ) -> Result<()> {
        use SteelVal::*;

        match stack_func {
            Closure(closure) => self.handle_function_call_closure_jit(closure, payload_size),
            FuncV(f) => self.call_primitive_func(f, payload_size),
            BoxedFunction(f) => self.call_boxed_func(f.func(), payload_size),
            MutFunc(f) => self.call_primitive_mut_func(f, payload_size),
            FutureFunc(f) => self.call_future_func(f, payload_size),
            ContinuationFunction(cc) => self.call_continuation(cc),
            BuiltIn(f) => self.call_builtin_func(f, payload_size),
            CustomStruct(s) => self.call_custom_struct(&s, payload_size),
            MutableStruct(s) => self.call_mutable_struct(&s, payload_size),
            _ => {
                cold();
                stop!(BadSyntax => format!("Function application not a procedure or function type not supported: {}", stack_func); self.current_span());
            }
        }
    }

    #[inline(always)]
    fn handle_global_function_call_no_arity(
        &mut self,
        stack_func: SteelVal,
        payload_size: usize,
    ) -> Result<()> {
        use SteelVal::*;

        match stack_func {
            Closure(closure) => self.handle_function_call_closure_jit_no_arity(closure),
            FuncV(f) => self.call_primitive_func(f, payload_size),
            BoxedFunction(f) => self.call_boxed_func(f.func(), payload_size),
            MutFunc(f) => self.call_primitive_mut_func(f, payload_size),
            FutureFunc(f) => self.call_future_func(f, payload_size),
            ContinuationFunction(cc) => self.call_continuation(cc),
            BuiltIn(f) => self.call_builtin_func(f, payload_size),
            CustomStruct(s) => self.call_custom_struct(&s, payload_size),
            MutableStruct(s) => self.call_mutable_struct(&s, payload_size),
            _ => {
                cold();
                stop!(BadSyntax => format!("Function application not a procedure or function type not supported: {}", stack_func); self.current_span());
            }
        }
    }
    #[inline(always)]
    fn handle_global_function_call_no_stack(
        &mut self,
        stack_func: SteelVal,
        payload_size: usize,
    ) -> Result<Option<SteelVal>> {
        use SteelVal::*;

        match stack_func {
            Closure(closure) => {
                self.handle_function_call_closure_jit(closure, payload_size)?;
                Ok(None)
            }
            FuncV(f) => {
                let this = &mut *self;
                let last_index = this.thread.stack.len() - payload_size;

                let result = match this
                    .thread
                    .enter_safepoint(move |ctx: &SteelThread| f(&ctx.stack[last_index..]))
                {
                    Ok(v) => v,
                    Err(e) => return Err(e.set_span_if_none(this.current_span())),
                };

                // This is the old way... lets see if the below way improves the speed
                this.thread.stack.truncate(last_index);
                this.ip += 1;
                Ok(Some(result))
            }
            BoxedFunction(f) => {
                let this = &mut *self;
                let func: &dyn Fn(&[SteelVal]) -> Result<SteelVal> = f.func();
                let last_index = this.thread.stack.len() - payload_size;

                let result = this
                    .thread
                    .enter_safepoint(|ctx| func(&ctx.stack[last_index..]))
                    .map_err(|x| x.set_span_if_none(this.current_span()))?;

                // TODO: Drain, and push onto another thread to drop?
                this.thread.stack.truncate(last_index);
                this.ip += 1;
                Ok(Some(result))
            }
            MutFunc(f) => {
                let this = &mut *self;
                let last_index = this.thread.stack.len() - payload_size;

                // These kinds of functions aren't valid for a safepoint.
                let result = f(&mut this.thread.stack[last_index..])
                    .map_err(|x| x.set_span_if_none(this.current_span()))?;

                this.thread.stack.truncate(last_index);
                this.ip += 1;
                Ok(Some(result))
            }
            FutureFunc(f) => {
                let this = &mut *self;
                let last_index = this.thread.stack.len() - payload_size;

                let result = SteelVal::FutureV(Gc::new(f(&this.thread.stack[last_index..])?));

                this.thread.stack.truncate(last_index);
                this.ip += 1;
                Ok(Some(result))
            }
            ContinuationFunction(cc) => {
                self.call_continuation(cc)?;
                Ok(None)
            }
            BuiltIn(f) => {
                let this = &mut *self;
                // println!("Calling builtin function");

                // Note: We Advance the pointer here. In the event we're calling a builtin that fusses with
                // the instruction pointer, we allow the function to override this. For example, call/cc will
                // advance the pointer - or perhaps, even fuss with the control flow.
                this.ip += 1;

                // TODO: Don't do this - just read directly from the stack
                let args = this
                    .thread
                    .stack
                    .drain(this.thread.stack.len() - payload_size..)
                    .collect::<SmallVec<[_; 4]>>();

                let result = f(this, &args).map(|x| {
                    x.map_err(|x| {
                        if x.has_span() {
                            x
                        } else {
                            x.set_span_if_none(this.current_span())
                        }
                    })
                });

                this.keep_escaping()?;

                if let Some(result) = result {
                    // this.thread.stack.push(result?);

                    Ok(Some(result?))
                } else {
                    Ok(None)
                }

                // self.stack.push(result);
                // Ok(())
            }
            CustomStruct(s) => {
                let this = &mut *self;
                let s: &StructRef = &s;
                if let Some(procedure) = s.maybe_proc() {
                    if let SteelVal::HeapAllocated(h) = procedure {
                        this.handle_global_function_call_no_stack(h.get(), payload_size)
                    } else {
                        this.handle_global_function_call_no_stack(procedure.clone(), payload_size)
                    }
                } else {
                    stop!(Generic => "Attempted to call struct as a function - no procedure found!");
                }
            }
            MutableStruct(s) => {
                if let Some(procedure) = s.maybe_proc() {
                    self.handle_global_function_call_no_stack(procedure, payload_size)
                } else {
                    stop!(Generic => "Attempted to call struct as a function - no procedure found!");
                }
            }
            _ => {
                cold();
                stop!(BadSyntax => format!("Function application not a procedure or function type not supported: {}", stack_func); self.current_span());
            }
        }
    }

    // #[inline(always)]
    fn handle_function_call(&mut self, stack_func: SteelVal, payload_size: usize) -> Result<()> {
        use SteelVal::*;

        match stack_func {
            FuncV(f) => self.call_primitive_func(f, payload_size),
            MutFunc(f) => self.call_primitive_mut_func(f, payload_size),
            Closure(closure) => self.handle_function_call_closure(closure, payload_size),
            BoxedFunction(f) => self.call_boxed_func(f.func(), payload_size),
            FutureFunc(f) => self.call_future_func(f, payload_size),
            ContinuationFunction(cc) => self.call_continuation(cc),
            BuiltIn(f) => self.call_builtin_func(f, payload_size),
            CustomStruct(s) => self.call_custom_struct(&s, payload_size),
            MutableStruct(s) => self.call_mutable_struct(&s, payload_size),
            _ => {
                log::error!("{stack_func:?}");
                log::error!("stack: {:?}", self.thread.stack);
                stop!(BadSyntax => format!("Function application not a procedure or function type not supported: {stack_func}"); self.current_span());
            }
        }
    }

    // #[inline(always)]
    fn handle_start_def(&mut self) {
        self.ip += 1;
    }
}

// TODO: This is gonna cause issues assuming this was called in tail call.
pub fn current_function_span(ctx: &mut VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    if !args.is_empty() {
        builtin_stop!(ArityMismatch => format!("current-function-span requires no arguments, found {}", args.len()))
    }

    match ctx.enclosing_span() {
        Some(s) => Some(Span::into_steelval(s)),
        None => Some(Ok(SteelVal::Void)),
    }
}

fn inspect_impl(ctx: &VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    let guard = &ctx.thread.compiler.read().sources.sources;

    if let Some(SteelVal::Closure(c)) = args.first() {
        let spans = ctx.thread.function_interner.spans.get(&c.id);

        let instructions = c.body_exp();

        let first_column_width = instructions.len().to_string().len();
        let second_column_width = instructions
            .iter()
            .map(|x| format!("{:?}", x.op_code).len())
            .max()
            .unwrap();
        let third_column_width = instructions
            .iter()
            .map(|x| x.payload_size.to_string().len())
            .max()
            .unwrap();

        let mut buffer = String::new();

        for (i, instruction) in c.body_exp().iter().enumerate() {
            let span = spans.and_then(|x| x.get(i));

            let index = i.to_string();

            buffer.push_str(index.as_str());
            for _ in 0..(first_column_width - index.len()) {
                buffer.push(' ');
            }

            buffer.push_str("    ");

            let op_code = format!("{:?}", instruction.op_code);
            buffer.push_str(op_code.as_str());
            for _ in 0..(second_column_width - op_code.len()) {
                buffer.push(' ');
            }

            buffer.push_str(" : ");

            let payload_size = instruction.payload_size.to_string();
            buffer.push_str(payload_size.as_str());
            for _ in 0..(third_column_width - payload_size.len()) {
                buffer.push(' ');
            }

            buffer.push_str("    ");

            if let Some(source_id) = span.and_then(|x| x.source_id()) {
                let source = guard.get(source_id);
                if let Some(span) = span {
                    if let Some(source) = source {
                        let range = source.get(span.start as usize..span.end as usize);

                        if let Some(range) =
                            range.and_then(|x| if x.len() > 30 { x.get(0..30) } else { Some(x) })
                        {
                            buffer.push_str(";; ");
                            buffer.push_str(range);
                        }
                    }
                }
            }

            println!("{}", buffer);
            buffer.clear();
        }
    }

    Some(Ok(SteelVal::Void))
}

#[steel_derive::context(
    name = "inspect",
    arity = Exact(1),
    returns = Void,
    args(Any),
    raises = Never
)]
pub fn inspect(ctx: &mut VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    inspect_impl(ctx, args)
}

/// Inspect the locals at the given function. Probably need to provide a way to
/// loop this back into the sources, in order to resolve any span information.
pub fn breakpoint(ctx: &mut VmCore, _args: &[SteelVal]) -> Option<Result<SteelVal>> {
    let offset = ctx.get_offset();

    // Wait for user input to continue...
    // -> Evaluation context, but lets first see if we can resolve what everything is on the stack

    let guard = &ctx.thread.compiler.read().sources.sources;

    // Determine the globals at the current spot, use the span in order to resolve
    // what they're looking for, into something more interesting.
    // - Note: This can probably be done externally, as a library, in order to avoid
    // having to bundle read line into steel-core
    for (index, instr) in ctx.instructions.iter().enumerate() {
        match instr {
            DenseInstruction {
                op_code:
                    OpCode::READLOCAL
                    | OpCode::MOVEREADLOCAL
                    | OpCode::MOVEREADLOCAL0
                    | OpCode::MOVEREADLOCAL1
                    | OpCode::MOVEREADLOCAL2
                    | OpCode::MOVEREADLOCAL3
                    | OpCode::READLOCAL0
                    | OpCode::READLOCAL1
                    | OpCode::READLOCAL2
                    | OpCode::READLOCAL3,
                payload_size,
            } => {
                let span = ctx.current_span_for_index(index);

                if let Some(source_id) = span.source_id() {
                    let source = guard.get(source_id);

                    if let Some(source) = source {
                        let range = source.get(span.start as usize..span.end as usize);

                        println!(
                            "x{} = {:?} = {}",
                            payload_size,
                            range,
                            ctx.thread.stack[payload_size.to_usize() + offset]
                        );
                    }
                }
            }

            DenseInstruction {
                op_code: OpCode::READCAPTURED,
                payload_size,
            } => {
                let span = ctx.current_span_for_index(index);

                if let Some(source_id) = span.source_id() {
                    let source = guard.get(source_id);

                    if let Some(source) = source {
                        let range = source.get(span.start as usize..span.end as usize);

                        let value = ctx.thread.stack_frames.last().unwrap().function.captures()
                            [payload_size.to_usize()]
                        .clone();

                        println!("x(captured){} = {:?} = {}", payload_size, range, value);
                    }
                }
            }

            _ => {}
        }
    }

    Some(Ok(SteelVal::Void))
}

#[steel_derive::context(
    name = "call-with-exception-handler",
    arity = Exact(2),
    args(Any, Procedure)
)]
pub fn call_with_exception_handler(
    ctx: &mut VmCore,
    args: &[SteelVal],
) -> Option<Result<SteelVal>> {
    let handler = args[0].clone();
    let thunk = args[1].clone();

    match thunk {
        SteelVal::Closure(closure) => {
            if ctx.thread.stack_frames.len() == STACK_LIMIT {
                println!("stack frame at exit: {:?}", ctx.thread.stack);
                builtin_stop!(Generic => "call/cc: stack overflowed!"; ctx.current_span());
            }

            if closure.arity() != 0 {
                builtin_stop!(Generic => "call-with-exception-handler expects a thunk with arity 0");
            }

            // Roll back one level
            ctx.ip -= 1;

            ctx.sp = ctx.thread.stack.len();

            // Push the previous state on
            ctx.thread.stack_frames.push(
                StackFrame::new(
                    ctx.sp,
                    Gc::clone(&closure),
                    ctx.ip + 1,
                    // Shared::clone(&ctx.instructions),
                    ctx.instructions.clone(),
                )
                .with_handler(handler),
            );

            ctx.pop_count += 1;

            ctx.instructions = closure.body_exp();

            ctx.ip = 0;
        }

        _ => {
            builtin_stop!(TypeMismatch => format!("call-with-exception-handler expects a thunk as an argument, found: {thunk}"); ctx.current_span())
        }
    }

    None
}

/// Identifies the run of the VM this call is in. A run starts again each time
/// native code calls back into Steel, so two calls that see the same value
/// have no native code between them. A continuation captured in a run can
/// only be resumed while that run is still going.
///
/// (#%native-entry) -> int?
#[steel_derive::context(name = "#%native-entry", arity = Exact(0))]
pub fn native_entry(ctx: &mut VmCore, _args: &[SteelVal]) -> Option<Result<SteelVal>> {
    Some(Ok(SteelVal::IntV(ctx.thread.current_entry() as isize)))
}

#[steel_derive::context(name = "call/cc", arity = Exact(1), args(Procedure))]
pub fn call_cc(ctx: &mut VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    /*
    - Construct the continuation
    - Get the function that has been passed in (off the stack)
    - Apply the function with the continuation
    - Handle continuation function call separately in the handle_func_call
    */

    // Roll back one because we advanced prior to entering the builtin
    ctx.ip -= 1;

    let function = args[0].clone();

    match &function {
        SteelVal::Closure(c) => {
            if c.arity() != 1 {
                builtin_stop!(Generic => "function arity in call/cc must be 1"; ctx.current_span())
            }
        }
        SteelVal::ContinuationFunction(_) => {}
        SteelVal::FuncV(_) => {}
        _ => {
            builtin_stop!(Generic => format!("call/cc expects a function, found: {function}"); ctx.current_span())
        }
    }

    let continuation = ctx.construct_continuation_function();

    match function {
        SteelVal::Closure(closure) => {
            if ctx.thread.stack_frames.len() == STACK_LIMIT {
                log::error!("stack frame at exit: {:?}", ctx.thread.stack);
                builtin_stop!(Generic => "call/cc: stack overflowed!"; ctx.current_span());
            }

            if closure.arity() != 1 {
                builtin_stop!(Generic => "call/cc expects a function with arity 1");
            }

            ctx.sp = ctx.thread.stack.len();

            ctx.thread.stack_frames.push(
                StackFrame::new(
                    ctx.sp,
                    Gc::clone(&closure),
                    ctx.ip + 1,
                    // Shared::clone(&ctx.instructions),
                    ctx.instructions.clone(),
                )
                .with_continuation_mark(continuation.clone()),
            );

            ctx.pop_count += 1;

            ctx.instructions = closure.body_exp();

            ctx.ip = 0;
        }
        SteelVal::ContinuationFunction(cc) => {
            let passed = SteelVal::ContinuationFunction(continuation.clone());
            if let Err(e) = ctx.leave_for_continuation(&cc, &passed) {
                return Some(Err(e));
            }
            if let Err(e) = Continuation::set_state_from_continuation(ctx, cc) {
                return Some(Err(e));
            }

            ctx.ip += 1;
        }
        SteelVal::FuncV(f) => return Some(f(&[SteelVal::ContinuationFunction(continuation)])),

        _ => {
            builtin_stop!(Generic => format!("call/cc expects a function, found: {function}"));
        }
    }

    Some(Ok(SteelVal::ContinuationFunction(continuation)))
}

#[steel_derive::context(
    name = "debug-globals",
    arity = Exact(0),
    returns = Void,
    args(),
    raises = Never
)]
fn debug_globals(ctx: &mut VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    Some(debug_global_env(ctx, args))
}

fn debug_global_env(ctx: &mut VmCore, _args: &[SteelVal]) -> Result<SteelVal> {
    let compiler = ctx.thread.compiler.read();

    let symbols = compiler.symbol_map.values();
    let globals = &ctx.thread.global_env.roots();

    for (key, value) in symbols.iter().zip(globals.iter()) {
        println!("{} = {}", key, value);
    }

    Ok(SteelVal::Void)
}

fn eval_impl(ctx: &mut crate::steel_vm::vm::VmCore, args: &[SteelVal]) -> Result<SteelVal> {
    let _compiling = CompileGuard::for_thread(ctx.thread);
    // A replay already has what this compiled when it was recorded
    if let Some(program) = ctx.thread.replaying.next() {
        eval_program(program, ctx)?;
        return Ok(SteelVal::Void);
    }

    // Can we have this... not lower?
    let mut expr = crate::parser::ast::TryFromSteelValVisitorForExprKind::root_quoted(&args[0])?;

    expr = steel_parser::parser::lower_macro_and_require_definitions(expr)?;

    let maybe_path = ctx
        .thread
        .module_context
        .last()
        .map(|x| x.as_str().to_owned())
        .map(PathBuf::from)
        // A module registered from a string has no file. A loader's ids aren't files.
        .filter(|path| ctx.thread.compiler.read().module_manager.reads_disk() && path.exists());

    // TODO: Provide a path / context from which to do this? Or grab it implicitly?
    let res = ctx
        .thread
        .compiler
        .write()
        .compile_executable_from_expressions_from_path(vec![expr], maybe_path);

    // Gc the sources, if possible
    ctx.thread
        .compiler
        .write()
        .gc_sources(ctx.thread.function_interner.spans.values());

    match res {
        Ok(program) => {
            let result = program.build(
                "eval-context".to_string(),
                &mut ctx.thread.compiler.write().symbol_map,
            )?;

            ctx.thread
                .recording
                .record(|| crate::steel_vm::engine::BootStep::Eval(result.clone()));

            eval_program(result, ctx)?;

            Ok(SteelVal::Void)
        }
        Err(e) => Err(e),
    }
}

fn eval_program(program: crate::compiler::program::Executable, ctx: &mut VmCore) -> Result<()> {
    // A program that evaluates forever makes globals with each one
    ctx.thread.recycle_global_slots(&program.instructions);

    let current_instruction = ctx.instructions[ctx.ip - 1];

    let tail_call = matches!(
        current_instruction.op_code,
        OpCode::TAILCALL | OpCode::CALLGLOBALTAIL | OpCode::CALLGLOBALTAILNOARITY
    );

    let Executable {
        instructions,
        spans,
        ..
    } = program;
    let mut bytecode = Vec::new();
    let mut new_spans = Vec::new();

    // let mut global_offset = 0;

    // Rewrite relative jumps at the top level into absolute jumps.
    for (instr, span) in instructions.into_iter().zip(spans) {
        let mut depth = 0;

        let offset = bytecode.len();

        new_spans.extend_from_slice(&span);
        bytecode.extend_from_slice(&instr);

        bytecode
            .last_mut()
            .ok_or_else(throw!(Generic => "Compilation error: empty expression"))?
            .op_code = OpCode::POPSINGLE;

        for instruction in &mut bytecode[offset..] {
            match instruction {
                DenseInstruction {
                    op_code: OpCode::JMP | OpCode::IF,
                    payload_size,
                } => {
                    if depth == 0 {
                        *payload_size = *payload_size + u24::from_usize(offset);
                    }
                }
                DenseInstruction {
                    op_code: OpCode::BIND,
                    payload_size,
                } => {
                    let mut compiler_guard = ctx.thread.compiler.write();
                    if compiler_guard
                        .symbol_map
                        .free_list
                        .recently_freed
                        .contains(&payload_size.to_usize())
                    {
                        compiler_guard
                            .symbol_map
                            .free_list
                            .recently_freed
                            .remove(&payload_size.to_usize());
                    }
                }
                DenseInstruction {
                    op_code:
                        OpCode::PUSH
                        | OpCode::CALLGLOBAL
                        | OpCode::CALLPRIMITIVE
                        | OpCode::CALLGLOBALTAIL
                        | OpCode::CALLGLOBALNOARITY
                        | OpCode::CALLGLOBALTAILNOARITY,
                    payload_size,
                } => {
                    if depth == 0 {
                        // if payload_size.to_usize() >= ctx.thread.global_env.len() + global_offset {
                        //     let guard = ctx.thread.compiler.read();
                        //     let value = guard
                        //         .symbol_map
                        //         .values()
                        //         .get(payload_size.to_usize())
                        //         .map(|x| x.resolve());

                        //     let recently_freed = guard
                        //         .symbol_map
                        //         .free_list
                        //         .recently_freed
                        //         .contains(&payload_size.to_usize());

                        //     stop!(Generic => "Free identifier: eval referenced an identifier before it was bound: {:?} - {} - {} - {} - {}",
                        //           value, payload_size.to_usize(), ctx.thread.global_env.len() + global_offset, recently_freed, global_offset)
                        // }

                        let compiler_guard = ctx.thread.compiler.read();

                        // TODO: Figure out how to make the recently freed list
                        // move down in size. Eval is the only way that we could
                        // reclaim these slots, so assuming there isn't any
                        // eval, we'll want to make sure this goes down in size.
                        if compiler_guard
                            .symbol_map
                            .free_list
                            .recently_freed
                            .contains(&payload_size.to_usize())
                            && ctx
                                .thread
                                .global_env
                                .repl_maybe_lookup_idx(payload_size.to_usize())
                                == Some(SteelVal::Void)
                        {
                            stop!(Generic => "Free identifier: eval (maybe) referenced an identifier before it was bound");
                        }
                    }
                }
                DenseInstruction {
                    op_code: OpCode::NEWSCLOSURE | OpCode::PUREFUNC,
                    ..
                } => {
                    depth += 1;
                }
                DenseInstruction {
                    op_code: OpCode::ECLOSURE,
                    ..
                } => {
                    depth -= 1;
                }
                _ => {}
            }
        }
    }

    // TODO: Fix the unwrap here
    if let Some(last) = bytecode.last_mut() {
        last.op_code = OpCode::POPPURE;
    } else {
        // Push an op code void?
        bytecode.push(DenseInstruction {
            op_code: OpCode::VOID,
            payload_size: crate::core::instructions::u24::from_u32(0),
        });
        bytecode.push(DenseInstruction {
            op_code: OpCode::POPPURE,
            payload_size: crate::core::instructions::u24::from_u32(0),
        });
    }

    let function_id = crate::compiler::code_gen::fresh_function_id();
    let function = Gc::new(ByteCodeLambda::new(
        function_id as _,
        InstructionPointer::from(bytecode),
        0,
        false,
        CaptureVec::new(),
    ));
    ctx.thread.function_interner.add_spans(
        function_id as _,
        Shared::from(new_spans),
        &function.body_exp,
    );

    if tail_call {
        ctx.new_handle_tail_call_closure(function, 0).unwrap();
    } else {
        ctx.ip -= 1;
        ctx.handle_function_call_closure(function, 0).unwrap();
    }

    Ok(())
}

#[steel_derive::function(name = "emit-expanded", arity = Exact(1), args(String | Symbol))]
fn emit_expanded_file(path: String) {
    let mut engine = crate::steel_vm::engine::Engine::new();

    let contents = std::fs::read_to_string(&path).unwrap();

    engine.expand_to_file(contents, std::path::PathBuf::from(path))
}

#[steel_derive::function(name = "load-expanded", arity = Exact(1), args(String | Symbol))]
fn load_expanded_file(path: String) {
    let mut engine = crate::steel_vm::engine::Engine::new();
    engine.load_from_expanded_file(&path)
}

#[steel_derive::context(
    name = "current-module",
    arity = Exact(0),
    args(),
    raises = Never
)]
fn get_module_context(
    ctx: &mut crate::steel_vm::vm::VmCore,
    args: &[SteelVal],
) -> Option<Result<SteelVal>> {
    let last = ctx
        .thread
        .module_context
        .last()
        .cloned()
        .map(SteelVal::StringV)
        .unwrap_or(SteelVal::BoolV(false));

    Some(Ok(last))
}

#[steel_derive::context(name = "current-module-relative", arity = Exact(0))]
fn get_module_relative_context(
    ctx: &mut crate::steel_vm::vm::VmCore,
    args: &[SteelVal],
) -> Option<Result<SteelVal>> {
    let last = ctx
        .thread
        .module_context
        .last()
        .cloned()
        .map(|x| PathBuf::from(x.as_str()));

    let Some(last) = last else {
        return Some(Ok(SteelVal::BoolV(false)));
    };

    if cfg!(target_family = "wasm") {
        return Some(Ok(SteelVal::BoolV(false)));
    }

    let compiler = ctx.thread.compiler.read();

    // The path under the module's root doesn't depend on where the program
    // is or where it was started from.
    if let Some(origin) = compiler.module_manager.origins().get(&last) {
        return Some(Ok(SteelVal::StringV(origin.relative.as_str().into())));
    }

    // Finding it under the working directory looks at the disk, which would tell code
    // that pushed any path whether it's there
    let relative = if compiler.module_manager.reads_disk() {
        fully_qualified_to_relative(last.clone(), &compiler.search_dirs).unwrap_or(last)
    } else {
        last
    };

    Some(Ok(SteelVal::StringV(
        relative.to_string_lossy().into_owned().into(),
    )))
}

#[steel_derive::context(
    name = "#%push-module-context",
    arity = Exact(1),
    returns = Void,
    args(Any),
    raises = Never
)]
fn push_module_context(
    ctx: &mut crate::steel_vm::vm::VmCore,
    args: &[SteelVal],
) -> Option<Result<SteelVal>> {
    let arg = args[0].clone();
    if let SteelVal::StringV(s) = arg {
        ctx.thread.module_context.push(s);
    }

    Some(Ok(SteelVal::Void))
}

#[steel_derive::context(
    name = "#%pop-module-context",
    arity = Exact(0),
    returns = Void,
    args(),
    raises = Never
)]
fn pop_module_context(
    ctx: &mut crate::steel_vm::vm::VmCore,
    args: &[SteelVal],
) -> Option<Result<SteelVal>> {
    ctx.thread.module_context.pop();
    Some(Ok(SteelVal::Void))
}

#[steel_derive::context(name = "eval", arity = Exact(1))]
fn eval(ctx: &mut crate::steel_vm::vm::VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    match eval_impl(ctx, args) {
        Ok(_) => None,
        Err(e) => Some(Err(e)),
    }
}

#[steel_derive::context(name = "load", arity = Exact(1), args(String))]
fn eval_file(ctx: &mut crate::steel_vm::vm::VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    match eval_file_impl(ctx, args) {
        Ok(_) => None,
        Err(e) => Some(Err(e)),
    }
}

/// Returns a mark for the globals defined so far, for `globals-since`.
///
/// (global-mark) -> int?
///
/// # Examples
///
/// ```scheme
/// > (define mark (global-mark))
/// > (eval-string "(define (greet) 'hi)")
/// > (globals-since mark) ;; => '(greet)
/// ```
#[steel_derive::context(name = "global-mark", arity = Exact(0), args())]
fn global_mark(ctx: &mut VmCore, _args: &[SteelVal]) -> Option<Result<SteelVal>> {
    let len = ctx.thread.compiler.read().symbol_map.values().len();
    Some(len.into_steelval())
}

/// Returns the names of the globals defined after `mark` (from `global-mark`), in the order
/// they were defined. Internal names (mangled module names, names starting with `#` or `%`)
/// are left out, and a name defined twice is listed once. `(globals-since 0)` lists them all.
///
/// Whatever defined them counts: `define`, a macro that defines, a `require`, `eval` or
/// `eval-string`. Redefining a name that existed before `mark` doesn't list it. A program's own
/// definitions exist once it's compiled, before it runs, so take the mark before compiling
/// what it's for: around an `eval-string`, or in an earlier input.
///
/// (globals-since mark) -> (listof symbol?)
///
/// * mark : int?
///
/// # Examples
///
/// ```scheme
/// > (define mark (global-mark))
/// > (eval-string "(define (greet) 'hi) (define answer 42)")
/// > (globals-since mark) ;; => '(greet answer)
/// ```
#[steel_derive::context(name = "globals-since", arity = Exact(1), args(Int), returns = List)]
fn globals_since(ctx: &mut VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    let mark = match &args[0] {
        SteelVal::IntV(n) if *n >= 0 => *n as usize,
        other => {
            return Some(Err(crate::rerrs::SteelErr::new(
                crate::rerrs::ErrorKind::TypeMismatch,
                format!("globals-since expects a mark from global-mark, found: {other}"),
            )))
        }
    };
    let names = crate::steel_vm::engine::readable_globals(
        ctx.thread.compiler.read().symbol_map.values(),
        mark,
    );
    Some(Ok(SteelVal::ListV(
        names
            .into_iter()
            .map(|x| SteelVal::SymbolV(x.resolve().into()))
            .collect(),
    )))
}

#[steel_derive::context(name = "eval-string", arity = Exact(1), args(String))]
fn eval_string(
    ctx: &mut crate::steel_vm::vm::VmCore,
    args: &[SteelVal],
) -> Option<Result<SteelVal>> {
    match eval_string_impl(ctx, args) {
        Ok(_) => None,
        Err(e) => Some(Err(e)),
    }
}

#[steel_derive::context(name = "#%expand", arity = Exact(1))]
fn expand_syntax_objects(
    ctx: &mut crate::steel_vm::vm::VmCore,
    args: &[SteelVal],
) -> Option<Result<SteelVal>> {
    Some(expand_impl(ctx, args))
}

// Expand syntax objects?
fn expand_impl(ctx: &mut VmCore, args: &[SteelVal]) -> Result<SteelVal> {
    let _compiling = CompileGuard::for_thread(ctx.thread);
    // Syntax Objects -> Expr, expand, put back to syntax objects.
    let expr = crate::parser::ast::TryFromSteelValVisitorForExprKind::root(&args[0])?;

    let maybe_path = ctx
        .thread
        .module_context
        .last()
        .map(|x| x.as_str().to_owned())
        .map(PathBuf::from);

    let res = ctx
        .thread
        .compiler
        .write()
        .lower_expressions_impl(vec![expr], maybe_path)?;

    crate::parser::tryfrom_visitor::SyntaxObjectFromExprKind::try_from_expr_kind(
        res.into_iter().next().unwrap(),
    )
}

fn eval_file_impl(ctx: &mut crate::steel_vm::vm::VmCore, args: &[SteelVal]) -> Result<SteelVal> {
    // A replay already has what this compiled when it was recorded
    if let Some(program) = ctx.thread.replaying.next() {
        eval_program(program, ctx)?;
        return Ok(SteelVal::Void);
    }

    let path = SteelString::from_steelval(&args[0])?;

    let mut file = std::fs::File::open(path.as_str())?;

    let mut exprs = String::new();
    file.read_to_string(&mut exprs)?;

    let res = ctx
        .thread
        .compiler
        .write()
        .compile_executable(exprs, Some(std::path::PathBuf::from(path.as_str())));

    ctx.thread
        .compiler
        .write()
        .gc_sources(ctx.thread.function_interner.spans.values());

    match res {
        Ok(program) => {
            let result = program.build(
                "eval-context".to_string(),
                &mut ctx.thread.compiler.write().symbol_map,
            )?;

            ctx.thread
                .recording
                .record(|| crate::steel_vm::engine::BootStep::Eval(result.clone()));

            eval_program(result, ctx)?;

            Ok(SteelVal::Void)
        }
        Err(e) => Err(e),
    }
}

fn eval_string_impl(ctx: &mut crate::steel_vm::vm::VmCore, args: &[SteelVal]) -> Result<SteelVal> {
    let _compiling = CompileGuard::for_thread(ctx.thread);
    // A replay already has what this compiled when it was recorded
    if let Some(program) = ctx.thread.replaying.next() {
        eval_program(program, ctx)?;
        return Ok(SteelVal::Void);
    }

    let string = SteelString::from_steelval(&args[0])?;

    let maybe_path = ctx
        .thread
        .module_context
        .last()
        .map(|x| x.as_str().to_owned())
        .map(PathBuf::from);

    let res = ctx
        .thread
        .compiler
        .write()
        .compile_executable(string.to_string(), maybe_path);

    ctx.thread
        .compiler
        .write()
        .gc_sources(ctx.thread.function_interner.spans.values());

    match res {
        Ok(program) => {
            let result = program.build(
                "eval-context".to_string(),
                &mut ctx.thread.compiler.write().symbol_map,
            )?;

            ctx.thread
                .recording
                .record(|| crate::steel_vm::engine::BootStep::Eval(result.clone()));

            eval_program(result, ctx)?;

            Ok(SteelVal::Void)
        }
        Err(e) => Err(e),
    }
}
pub(crate) fn get_test_mode(ctx: &mut VmCore, _args: &[SteelVal]) -> Option<Result<SteelVal>> {
    Some(Ok(ctx.thread.runtime_options.test.into()))
}

pub(crate) fn set_test_mode(ctx: &mut VmCore, _args: &[SteelVal]) -> Option<Result<SteelVal>> {
    ctx.thread.runtime_options.test = true;

    Some(Ok(ctx.thread.runtime_options.test.into()))
}

pub(crate) fn list_modules(ctx: &mut VmCore, _args: &[SteelVal]) -> Option<Result<SteelVal>> {
    use crate::rvals::AsRefSteelVal;
    use crate::steel_vm::builtin::BuiltInModule;

    // Find all of the modules that are
    let modules = ctx
        .thread
        .global_env
        .roots()
        .iter()
        .filter(|x| BuiltInModule::as_ref(x).is_ok())
        .cloned()
        .collect();

    Some(Ok(SteelVal::ListV(modules)))
}

pub(crate) fn environment_offset(ctx: &mut VmCore, _args: &[SteelVal]) -> Option<Result<SteelVal>> {
    Some(Ok(ctx.thread.global_env.len().into_steelval().unwrap()))
}

// Should really change this to be:
// Snag values, then expand them, then convert back? The constant conversion
// back and forth will probably hamper performance significantly. That being said,
// it is entirely at compile time, so probably _okay_
pub(crate) fn expand_syntax_case_impl(ctx: &mut VmCore, args: &[SteelVal]) -> Result<SteelVal> {
    let mut bindings: rustc_hash::FxHashMap<_, _> = if let SteelVal::HashMapV(h) = &args[1] {
        h.iter()
            .map(|(k, v)| match (k, v) {
                (SteelVal::SymbolV(k), _e) => Ok((
                    InternedString::from_str(k.as_str()),
                    crate::parser::ast::TryFromSteelValVisitorForExprKind::root(v)?,
                )),
                _ => stop!(TypeMismatch => "#%expand-template error"),
            })
            .collect::<Result<_>>()?
    } else {
        stop!(TypeMismatch => "#%expand-template expected a map of bindings")
    };

    let mut binding_kind: rustc_hash::FxHashMap<_, _> = if let SteelVal::HashMapV(h) = &args[2] {
        h.iter()
            .map(|(k, v)| match (k, v) {
                (SteelVal::SymbolV(k), e) => Ok((
                    InternedString::from_str(k.as_str()),
                    if usize::from_steelval(e)? == 1 {
                        BindingKind::Many
                    } else {
                        BindingKind::Single
                    },
                )),
                _ => stop!(TypeMismatch => "#%expand-template error"),
            })
            .collect::<Result<_>>()?
    } else {
        stop!(TypeMismatch => "#%expand-template expected a map of bindings")
    };

    if bindings.is_empty() && binding_kind.is_empty() {
        // If its a quoted expr, convert it.
        if let SteelVal::SyntaxObject(_) = &args[0] {
            return Ok(args[0].clone());
        } else {
            let template =
                crate::parser::ast::TryFromSteelValVisitorForExprKind::root_quoted(&args[0])?;
            return crate::parser::tryfrom_visitor::SyntaxObjectFromExprKind::try_from_expr_kind(
                template,
            );
        }
    }

    // println!(
    //     "CALLING EXPAND SYNTAX CASE - kernel: {}",
    //     ctx.thread.compiler.read().kernel.is_none()
    // );

    // println!("Template: {}", &args[0]);

    let mut template =
        crate::parser::ast::TryFromSteelValVisitorForExprKind::root_quoted(&args[0])?;

    struct UnresolvedByMacro;
    impl VisitorMutRefUnit for UnresolvedByMacro {
        fn visit_atom(&mut self, a: &mut Atom) {
            a.syn.unresolved = true;
        }
    }

    UnresolvedByMacro.visit(&mut template);

    expand_template(&mut template, &mut bindings, &mut binding_kind)?;

    // TODO: Pass a reference from the parent symbol map
    // down to the child one, as well as "whatever" values are currently
    // in scope at the call site. This can be tracked as well from the
    // kernel expansion level.

    let mut res =
        crate::parser::tryfrom_visitor::SyntaxObjectFromExprKind::try_from_expr_kind(template);

    if let Ok(SteelVal::SyntaxObject(s)) = &mut res {
        let inner = Gc::get_mut(s);

        if let Some(inner) = inner {
            let mut guard = ctx.thread.compiler.write();

            if let Some(inner) = &mut inner.raw {
                if let SteelVal::Void = inner {
                    return res;
                }

                // Its symbols are the interned ones, which `eq?` compares by identity. The
                // datum itself isn't kept as a constant.
                *inner = guard.constant_map.intern_symbols(inner.clone())?;
            }
        }

        res
    } else {
        res
    }
}

#[steel_derive::context(
    name = "#%expand-syntax-case",
    arity = Exact(3),
    args(Any, HashMap, HashMap)
)]
pub(crate) fn expand_syntax_case(ctx: &mut VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    Some(expand_syntax_case_impl(ctx, args))
}

pub(crate) fn match_syntax_case_impl(ctx: &mut VmCore, args: &[SteelVal]) -> Result<SteelVal> {
    let macro_name: InternedString = String::from_steelval(&args[0])?.into();
    let guard = ctx.thread.compiler.read();
    let macro_object = guard.macro_env.get(&macro_name).ok_or_else(
        throw!(Generic => format!("unable to find macro: {}", &macro_name); ctx.current_span()),
    )?;
    let expr = crate::parser::ast::TryFromSteelValVisitorForExprKind::root_quoted(&args[1])?;

    // The cases before this one matched with a fender that said no
    let start = usize::from_steelval(&args[2])?;

    // A bare identifier only matches a clause whose pattern takes any form
    let Some(list) = expr.list() else {
        let index = macro_object
            .cases
            .iter()
            .enumerate()
            .skip(start)
            .find(|(_, case)| case.matches_identifier())
            .map(|(index, _)| index);
        let Some(index) = index else {
            stop!(BadSyntax => format!("{}: bad syntax", expr); ctx.current_span());
        };
        let empty = || SteelVal::HashMapV(Gc::new(crate::values::HashMap::new()).into());
        return Ok(crate::list![index.into_steelval()?, empty(), empty()]);
    };
    let (case, index) = macro_object.match_case_index(list, start)?;

    let (bindings, binding_kind) = case.gather_bindings(list.clone())?;

    let map = bindings
        .into_iter()
        .map(|(k, v)| {
            (
                SteelVal::SymbolV(k.resolve().trim_start_matches("##").into()),
                crate::parser::tryfrom_visitor::SyntaxObjectFromExprKind::try_from_expr_kind(v)
                    .unwrap(),
            )
        })
        .collect::<crate::values::HashMap<_, _>>();

    let kind = binding_kind
        .into_iter()
        .map(|(k, v)| {
            (
                SteelVal::SymbolV(k.resolve().trim_start_matches("##").into()),
                match v {
                    crate::parser::expander::BindingKind::Single => 0.into_steelval().unwrap(),
                    crate::parser::expander::BindingKind::Many => 1.into_steelval().unwrap(),
                },
            )
        })
        .collect::<crate::values::HashMap<_, _>>();

    Ok(crate::list![
        // The index of the case that matched
        index.into_steelval()?,
        SteelVal::HashMapV(Gc::new(map).into()),
        SteelVal::HashMapV(Gc::new(kind).into())
    ])
}

fn macro_case_bindings_impl(ctx: &mut VmCore, args: &[SteelVal]) -> Result<SteelVal> {
    let macro_name = String::from_steelval(&args[0])?.into();
    let guard = ctx.thread.compiler.read();
    let Some(macro_object) = guard.macro_env.get(&macro_name) else {
        stop!(Generic => "#%macro-case-bindings: no macro named {}", args[0]);
    };

    Ok(SteelVal::ListV(
        macro_object
            .cases
            .iter()
            .map(|x| {
                SteelVal::ListV(
                    x.all_bindings()
                        .into_iter()
                        .map(|x| SteelVal::SymbolV(x.trim_start_matches("##").into()))
                        .collect(),
                )
            })
            .collect(),
    ))
}

#[steel_derive::context(
    name = "#%macro-case-bindings",
    arity = Exact(1),
    returns = List,
    args(String | Symbol)
)]
pub(crate) fn macro_case_bindings(ctx: &mut VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    Some(macro_case_bindings_impl(ctx, args))
}

#[steel_derive::context(
    name = "#%match-syntax-case",
    arity = Exact(3),
    returns = List,
    args(String | Symbol, Any, Int)
)]
pub(crate) fn match_syntax_case(ctx: &mut VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    Some(match_syntax_case_impl(ctx, args))
}

pub struct CallStackCapture {
    timer: HashMap<u32, usize>,

    // Map the name of the function to the name, if we have it
    names: HashMap<u32, InternedString>,
}

#[steel_derive::function(name = "dump-profiler", returns = Void)]
pub fn dump_profiler(value: &SteelVal) -> Result<SteelVal> {
    let capture = CallStackCapture::as_ref(value)?;

    let mut values = Vec::new();
    let mut total_count = 0;

    for (id, count) in &capture.timer {
        let name = capture.names.get(id);
        total_count += count;

        if let Some(name) = name {
            values.push((name.resolve().to_string(), count));
            // println!("{} : {}", name, count);
        } else {
            values.push((id.to_string(), count));
            // println!("{} : {}", id, count);
        }
    }

    values.sort_by(|a, b| b.1.cmp(a.1));

    for (key, count) in values {
        println!("{} | {}", key, (*count as f64 / total_count as f64) * 100.0);
    }

    Ok(SteelVal::Void)
}

#[steel_derive::function(name = "make-callstack-profiler", args(), raises = Never)]
pub fn make_callstack_profiler() -> Result<SteelVal> {
    CallStackCapture {
        timer: HashMap::default(),
        names: HashMap::default(),
    }
    .into_steelval()
}

#[steel_derive::context(name = "callstack-hydrate-names", arity = Exact(1), returns = Void)]
pub fn callstack_hydrate_names(ctx: &mut VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    let mut capture = match CallStackCapture::as_mut_ref(&args[0]) {
        Ok(capture) => capture,
        Err(e) => return Some(Err(e)),
    };

    // Map the name back to the value
    for (idx, global) in ctx.thread.global_env.roots().iter().enumerate() {
        // Find the name for this function, if possible?
        if let SteelVal::Closure(c) = global {
            if let Some(name) = ctx.thread.compiler.read().symbol_map.values().get(idx) {
                capture.names.insert(c.id, *name);
            }
        }
    }

    Some(Ok(SteelVal::Void))
}

impl crate::rvals::Custom for CallStackCapture {}

#[steel_derive::context(name = "#%snapshot-stacks", arity = Exact(1), returns = Void)]
pub(crate) fn sample_stacks(ctx: &mut VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    let mut capture = match CallStackCapture::as_mut_ref(&args[0]) {
        Ok(capture) => capture,
        Err(e) => return Some(Err(e)),
    };

    // See `with_locked_env`.
    let _one_at_a_time = ctx.thread.lock_heap_holding(&[]);
    ctx.thread.synchronizer.stop_threads();
    unsafe {
        ctx.thread.synchronizer.maybe_call_per_ctx(
            |thread| {
                // Can we snag the values without locking...
                for frame in thread.stack_frames.iter() {
                    capture
                        .timer
                        .entry(frame.function.id)
                        .and_modify(|x| *x += 1)
                        .or_default();
                }
            },
            100,
        );
    }

    // Resume.
    // Apply these to all of the things.
    ctx.thread.synchronizer.resume_threads();
    log::info!("Threads resumed.");
    // }
    // out

    Some(Ok(SteelVal::Void))
}

/// Applies the given `function` with arguments as the contents of the `list`.
///
/// (apply proc arg1 ... lst) -> any?
///
/// * proc : function?
/// * arg1 : any/c
/// * list : list?
///
/// # Examples
///
/// ```scheme
/// > (apply + (list 1 2 3 4)) ;; => 10
/// > (apply list (list 1 2 3 4)) ;; => '(1 2 3 4)
/// > (apply list 1 2 (list 3 4)) ;; => '(1 2 3 4)
///```
#[steel_derive::context(name = "apply", arity = AtLeast(2), args(Procedure, Any, rest = Any))]
pub(crate) fn apply(ctx: &mut VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    let current_instruction = ctx.instructions[ctx.ip - 1];

    let tail_call = matches!(
        current_instruction.op_code,
        OpCode::TAILCALL | OpCode::CALLGLOBALTAIL | OpCode::CALLGLOBALTAILNOARITY
    );

    let mut arg_iter = args.iter();
    let fun = arg_iter.next().unwrap();
    let lst = arg_iter.next_back().unwrap();

    // A callable struct stands for its procedure. The walk is bounded in
    // case the procedure leads back to the struct.
    let mut fun = fun.clone();
    let mut steps = 0;
    loop {
        let procedure = match &fun {
            SteelVal::CustomStruct(s) => s.maybe_proc().cloned(),
            SteelVal::MutableStruct(s) => s.maybe_proc(),
            _ => None,
        };
        match procedure {
            Some(procedure) => fun = procedure,
            None => break,
        }
        steps += 1;
        if steps > 256 {
            let err = || stop!(TypeMismatch => "apply expects a function, found a struct whose procedure never reaches one"; ctx.current_span());
            return Some(err());
        }
    }
    let fun = &fun;

    if let SteelVal::ListV(mut lst) = lst.clone() {
        for arg in arg_iter.rev() {
            lst = List::cons(arg.clone(), lst);
        }

        if fun.is_function() || matches!(fun, SteelVal::ContinuationFunction(_)) {
            match fun {
                SteelVal::Closure(closure) => {
                    for arg in &lst {
                        ctx.thread.stack.push(arg.clone());
                    }

                    let res = if tail_call {
                        ctx.new_handle_tail_call_closure(closure.clone(), lst.len())
                    } else {
                        ctx.ip -= 1;
                        ctx.handle_function_call_closure(closure.clone(), lst.len())
                    };

                    if res.is_err() {
                        // This is explicitly unreachable, since we're checking
                        // that this is an error variant
                        return Some(res.map(|_| unreachable!()));
                    }

                    None
                }
                SteelVal::ContinuationFunction(cc) => {
                    if lst.len() != 1 {
                        builtin_stop!(ArityMismatch => "continuation expected 1 argument, found {}", lst.len());
                    }
                    let value = lst.first().cloned().unwrap();

                    match ctx.enter_continuation(cc.clone(), value) {
                        Ok(()) => None,
                        Err(e) => Some(Err(e)),
                    }
                }
                // TODO: Reuse the allocation for apply
                SteelVal::FuncV(f) => {
                    let args = lst.iter().cloned().collect::<Vec<_>>();

                    let result = f(&args).map_err(|e| e.set_span_if_none(ctx.current_span()));

                    Some(result)
                }
                SteelVal::MutFunc(f) => {
                    let mut args = lst.iter().cloned().collect::<Vec<_>>();

                    let result = f(&mut args).map_err(|e| e.set_span_if_none(ctx.current_span()));

                    Some(result)
                }
                SteelVal::BoxedFunction(f) => {
                    let args = lst.iter().cloned().collect::<Vec<_>>();

                    let result =
                        f.func()(&args).map_err(|e| e.set_span_if_none(ctx.current_span()));

                    Some(result)
                }

                // Calling a builtin here might involve a little recursion business
                SteelVal::BuiltIn(f) => {
                    // println!("Calling a builtin with apply!");

                    let args = lst.iter().cloned().collect::<Vec<_>>();

                    // ctx.ip += 1;

                    // TODO: Don't do this - just read directly from the stack

                    let result = f(ctx, &args).map(|x| {
                        x.map_err(|x| {
                            // TODO: @Matt 4/24/2022 -> combine this into one function probably
                            if x.has_span() {
                                x
                            } else {
                                x.set_span_if_none(ctx.current_span())
                            }
                            // x.set_span_if_none(self.current_span())
                        })
                    });

                    // TODO: Check if this is right - I think we really just want to return the value?
                    if let Some(result) = result {
                        match result {
                            Ok(value) => ctx.thread.stack.push(value),
                            e @ Err(_) => return Some(e),
                        }
                    }

                    // ctx.ip += 1;

                    None
                }

                // SteelVal::CustomStruct(s) => {
                //     let args = l.into_iter().cloned().collect::<Vec<_>>();

                // }
                _ => {
                    builtin_stop!(Generic => format!("apply expects a function, found: {fun}"));
                }
            }
        } else {
            builtin_stop!(TypeMismatch => "apply expected a function, found: {}", fun);
        }
    } else {
        builtin_stop!(TypeMismatch => "apply expects a list, found: {}", lst);
    }
}

#[derive(PartialEq, Eq, Hash, Clone, PartialOrd, Ord, Debug)]
#[cfg(feature = "dynamic")]
pub struct InstructionPattern {
    pub(crate) block: alloc::rc::Rc<[(OpCode, usize)]>,
    pub(crate) pattern: BlockPattern,
}

#[cfg(feature = "dynamic")]
impl InstructionPattern {
    pub fn new(block: Rc<[(OpCode, usize)]>, pattern: BlockPattern) -> Self {
        Self { block, pattern }
    }
}

#[derive(PartialEq, Eq, Hash, Clone, PartialOrd, Ord, Debug)]
pub struct BlockPattern {
    start: usize,
    end: usize,
}

#[derive(Debug, Clone, Default, PartialOrd, Ord, PartialEq, Eq, Hash)]
pub struct BlockMetadata {
    count: usize,
    length: usize,
    created: bool,
}

#[cfg(feature = "dynamic")]
#[derive(Clone)]
pub struct OpCodeOccurenceProfiler {
    occurrences: HashMap<(OpCode, usize), usize>,
    time: HashMap<(OpCode, usize), core::time::Duration>,
    starting_index: Option<usize>,
    ending_index: Option<usize>,
    sample_count: usize,
}

#[cfg(feature = "dynamic")]
impl OpCodeOccurenceProfiler {
    pub fn new() -> Self {
        OpCodeOccurenceProfiler {
            occurrences: HashMap::new(),
            time: HashMap::new(),
            starting_index: None,
            ending_index: None,
            sample_count: 0,
        }
    }

    pub fn reset(&mut self) {
        self.occurrences.clear();
        self.time.clear();
    }

    // Process the op code and the associated payload
    // TODO: Get this to just use offsets, don't actually clone the instruction set directly
    #[cfg(feature = "dynamic")]
    pub fn process_opcode(
        &mut self,
        opcode: &OpCode,
        // payload: usize,
        index: usize,
        instructions: &[DenseInstruction],
        function: Option<&ByteCodeLambda>,
    ) -> Option<InstructionPattern> {
        // *self.occurrences.entry((*opcode, payload)).or_default() += 1;

        let function = function?;

        // Trace once it becomes hot
        let call_count = function.call_count();
        // If we're in the special zone, profile, otherwise don't
        if call_count < 1000 || call_count > 10000 {
            self.starting_index = None;
            self.ending_index = None;
            return None;
        }

        match opcode {
            OpCode::SDEF | OpCode::EDEF => return None,
            _ => {}
        }

        if self.starting_index.is_none() {
            self.starting_index = Some(index);
        }

        self.ending_index = Some(index);

        match opcode {
            OpCode::JMP
            | OpCode::IF
            // | OpCode::CALLGLOBAL
            | OpCode::CALLGLOBALTAIL
            | OpCode::TAILCALL
            | OpCode::TCOJMP
            | OpCode::POPPURE
            | OpCode::LTEIMMEDIATEIF
            // | OpCode::FUNC
            => {

                let block_pattern = BlockPattern {
                    start: self.starting_index.unwrap(),
                    end: index
                };

                let mut guard = function.blocks.borrow_mut();


                if let Some((_, metadata)) = guard.iter_mut().find(|x| x.0 == block_pattern) {

                    // self.sample_count += 1;
                    // println!("Sampling on op code: {:?}", opcode);

                    metadata.count += 1;
                    metadata.length = index - block_pattern.start;
                    // self.last_sequence = Some(pattern);

                    if metadata.count > 1000 && !metadata.created {
                        metadata.created = true;

                        // println!("{} {}", block_pattern.start, index);

                        let sequence = instructions[block_pattern.start..=index]
                            .iter()
                            .map(|x| (x.op_code, x.payload_size.to_usize()))
                            .filter(|x| !x.0.is_ephemeral_opcode() && x.0 != OpCode::POPPURE)
                            .collect();

                        self.starting_index = None;
                        self.ending_index = None;


                        // println!("Pattern finished");

                        return Some(InstructionPattern::new(sequence, block_pattern));
                    }

                } else if index - block_pattern.start > 2 {
                    guard.push((block_pattern, BlockMetadata::default()));
                }

                self.starting_index = None;
                self.ending_index = None;

                // println!("Pattern finished");
            }
            _ => {
                // println!("Updating end to be: {}", index);
                self.ending_index = Some(index);
                // self.sequence.push((*opcode, index));
            }
        }

        None
    }

    #[cfg(feature = "dynamic")]
    pub fn cut_sequence(
        &mut self,
        instructions: &[DenseInstruction],
        function: Option<&ByteCodeLambda>,
    ) -> Option<InstructionPattern> {
        // println!(
        //     "Cutting sequence: {:?} {:?} {:?}",
        //     function_id, self.starting_index, self.ending_index
        // );

        let function = function?;

        // Trace once it becomes hot
        let call_count = function.call_count();

        // If we're in the special zone, profile, otherwise don't
        if !(1000..=10000).contains(&call_count) {
            self.starting_index = None;
            self.ending_index = None;
            return None;
        }

        let start = self.starting_index?;
        let index = self.ending_index?;

        let block_pattern = BlockPattern { start, end: index };

        // if function.check_tail(&block_pattern) {
        //     self.starting_index = None;
        //     self.ending_index = None;
        //     return None;
        // }

        let mut guard = function.blocks.borrow_mut();

        if let Some((_, metadata)) = guard.iter_mut().find(|x| x.0 == block_pattern) {
            metadata.count += 1;
            metadata.length = index - block_pattern.start;
            // self.last_sequence = Some(pattern);

            // self.sample_count += 1;
            // println!("Sampling on op code: {:?}", instructions[index].op_code);

            if metadata.count > 1000 && !metadata.created {
                metadata.created = true;

                let sequence = instructions[block_pattern.start..=index]
                    .iter()
                    .map(|x| (x.op_code, x.payload_size.to_usize()))
                    .filter(|x| !x.0.is_ephemeral_opcode() && x.0 != OpCode::POPPURE)
                    .collect();

                self.starting_index = None;
                self.ending_index = None;

                // println!("Pattern finished");

                return Some(InstructionPattern::new(sequence, block_pattern));
            }
        } else if index - block_pattern.start > 3 {
            guard.push((block_pattern, BlockMetadata::default()));
        }

        self.starting_index = None;
        self.ending_index = None;

        // println!("Pattern finished");

        None
    }

    pub fn add_time(&mut self, opcode: &OpCode, payload: usize, time: core::time::Duration) {
        *self.time.entry((*opcode, payload)).or_default() += time;
    }

    // pub fn report_basic_blocks(&self) {
    //     println!("--------------- Basic Blocks ---------------");

    //     let mut blocks = self
    //         .super_instructions()
    //         .basic_blocks
    //         .iter()
    //         .collect::<Vec<_>>();

    //     blocks.sort_by_key(|x| x.1);
    //     blocks.reverse();

    //     for block in blocks.iter().take(10) {
    //         if block.1.count > 0 {
    //             println!("{:#?}", block)
    //         }
    //     }

    //     println!("--------------------------------------------")
    // }

    pub fn report_time_spend(&self) {
        let total_time: u128 = self.time.values().map(|x| x.as_micros()).sum();

        let mut counts = self
            .time
            .iter()
            .map(|x| (x.0, (x.1.as_micros() as f64 / total_time as f64) * 100.0))
            .filter(|x| !f64::is_nan(x.1))
            .collect::<Vec<(&(OpCode, usize), f64)>>();

        counts.sort_by(|x, y| y.1.partial_cmp(&x.1).unwrap());

        println!("------- Time Spent: Profiling Report -------");
        for row in counts {
            println!("{:?} => {:.2}%", row.0, row.1);
        }
        println!("--------------------------------------------")
    }

    pub fn report(&self) {
        let total: usize = self.occurrences.values().sum();

        let mut counts = self
            .occurrences
            .iter()
            .map(|x| (x.0, (*x.1 as f64 / total as f64) * 100.0))
            .collect::<Vec<(&(OpCode, usize), f64)>>();

        counts.sort_by(|x, y| y.1.partial_cmp(&x.1).unwrap());

        println!("------- Profiling Report -------");
        println!("Total instructions executed: {total}");
        for row in counts {
            println!("{:?} => {:.2}%", row.0, row.1);
        }
        println!("--------------------------------")

        // println!("{:#?}", counts);
    }
}

// If the op code requires the original payload from the instruction that we're overwriting, we should
// attach it to the basic block, because otherwise we'll have lost the payload
// fn op_code_requires_payload(
//     op_code: OpCode,
// ) -> Option<for<'r> fn(&'r mut VmCore<'_>, usize) -> Result<()>> {
//     match op_code {
//         OpCode::VOID => None,
//         OpCode::PUSH => Some(push_handler_with_payload),
//         OpCode::IF => todo!(),
//         OpCode::JMP => todo!(),
//         OpCode::FUNC => Some(func_handler_with_payload),
//         OpCode::SCLOSURE => todo!(),
//         OpCode::ECLOSURE => todo!(),
//         OpCode::BIND => Some(bind_handler_with_payload),
//         OpCode::SDEF => todo!(),
//         OpCode::EDEF => todo!(),
//         OpCode::POPPURE => todo!(),
//         OpCode::PASS => todo!(),
//         OpCode::PUSHCONST => Some(push_const_handler_with_payload),
//         OpCode::NDEFS => todo!(),
//         OpCode::PANIC => None,
//         OpCode::TAILCALL => todo!(),
//         OpCode::SET => Some(set_handler_with_payload),
//         OpCode::READLOCAL => Some(local_handler_with_payload),
//         OpCode::READLOCAL0 => None,
//         OpCode::READLOCAL1 => None,
//         OpCode::READLOCAL2 => None,
//         OpCode::READLOCAL3 => None,
//         OpCode::SETLOCAL => Some(set_local_handler_with_payload),
//         OpCode::COPYCAPTURESTACK => todo!(),
//         OpCode::COPYCAPTURECLOSURE => todo!(),
//         OpCode::COPYHEAPCAPTURECLOSURE => todo!(),
//         OpCode::FIRSTCOPYHEAPCAPTURECLOSURE => todo!(),
//         OpCode::TCOJMP => todo!(),
//         OpCode::CALLGLOBAL => Some(call_global_handler_with_payload),
//         OpCode::CALLGLOBALTAIL => todo!(),
//         OpCode::LOADINT0 => None,
//         OpCode::LOADINT1 => None,
//         OpCode::LOADINT2 => None,
//         OpCode::CGLOCALCONST => todo!(),
//         OpCode::MOVEREADLOCAL => Some(move_local_handler_with_payload),
//         OpCode::MOVEREADLOCAL0 => None,
//         OpCode::MOVEREADLOCAL1 => None,
//         OpCode::MOVEREADLOCAL2 => None,
//         OpCode::MOVEREADLOCAL3 => None,
//         OpCode::READCAPTURED => Some(read_captured_handler_with_payload),
//         OpCode::BEGINSCOPE => None,
//         OpCode::LETENDSCOPE => Some(let_end_scope_handler_with_payload),
//         OpCode::PUREFUNC => Some(pure_function_handler_with_payload),
//         OpCode::ADD => Some(add_handler_payload),
//         OpCode::SUB => Some(sub_handler_payload),
//         OpCode::MUL => Some(multiply_handler_payload),
//         OpCode::DIV => Some(division_handler_payload),
//         OpCode::EQUAL => Some(equality_handler_payload),
//         OpCode::LTE => Some(lte_handler_payload),
//         OpCode::NEWSCLOSURE => Some(new_sclosure_handler_with_payload),
//         OpCode::ADDREGISTER => todo!(),
//         OpCode::SUBREGISTER => todo!(),
//         OpCode::LTEREGISTER => todo!(),
//         OpCode::SUBREGISTER1 => todo!(),
//         OpCode::ALLOC => None,
//         OpCode::READALLOC => Some(read_alloc_handler_with_payload),
//         OpCode::SETALLOC => Some(set_alloc_handler_with_payload),
//         // OpCode::GIMMICK => todo!(),
//         // OpCode::MOVEREADLOCALCALLGLOBAL => Some(move_read_local_call_global_handler_payload),
//         OpCode::DynSuperInstruction => todo!(),
//         _ => None,
//     }
// }

// Table to map opcode discriminant directly to an individual handler function
// Why do we want this? When generating dynamic super instructions, we create
// basic blocks, and from there transfer contexts away from the core vm loop, and instead
// over to a basic block sequence of handler function, which we will call directly
// on the main VM context. In order to construct these sequences, we will need to be able
// to grab a basic block from the running sequence, and directly patch an instruction set
// on the fly, to transfer context over to that sequence.
// static OP_CODE_TABLE: [for<'r> fn(&'r mut VmCore<'_>) -> Result<()>; 66] = [
//     void_handler,
//     push_handler,
//     if_handler,   // If
//     jump_handler, // jmp
//     func_handler,
//     dummy, // sclosure
//     dummy, // eclosure
//     bind_handler,
//     dummy, // sdef
//     dummy, // edef
//     dummy, // pop
//     dummy, // popn
//     dummy, // pass
//     push_const_handler,
//     dummy, // ndefs,
//     panic_handler,
//     tail_call_handler, // tailcall
//     set_handler,
//     local_handler,
//     local_handler0,
//     local_handler1,
//     local_handler2,
//     local_handler3,
//     set_local_handler,
//     dummy,            // copycapturestack
//     dummy,            // copycaptureclosure
//     dummy,            // copyheapcaptureclosure
//     dummy,            // firstcopyheapcaptureclosure
//     tco_jump_handler, // tcojmp
//     call_global_handler,
//     call_global_tail_handler, // callglobaltail
//     handle_load_int0,
//     handle_load_int1,
//     handle_load_int2,
//     dummy, // cglocalconst
//     move_local_handler,
//     move_local_handler0,
//     move_local_handler1,
//     move_local_handler2,
//     move_local_handler3,
//     read_captured_handler,
//     begin_scope_handler,
//     let_end_scope_handler,
//     pure_function_handler,
//     add_handler,
//     sub_handler,
//     multiply_handler,
//     division_handler,
//     equality_handler,
//     lte_handler,
//     new_sclosure_handler,
//     dummy, // addregister
//     dummy, // subregister
//     dummy, // lteregister
//     dummy, // subregister
//     alloc_handler,
//     read_alloc_handler,
//     set_alloc_handler,
//     // dummy,                               // gimmick
//     // move_read_local_call_global_handler, // movereadlocalcallglobal,
//     dummy, // dynsuperinstruction,
//     dummy,
//     dummy,
//     dummy,
//     dummy,
//     dummy,
//     binop_add_handler,
//     dummy,
// ];

// macro_rules! opcode_to_function {
//     (VOID) => {
//         void_handler
//     };
//     (PUSH) => {
//         push_handler
//     };
//     (FUNC) => {
//         func_handler
//     };
//     (BIND) => {
//         bind_handler
//     };
//     (PUSHCONST) => {
//         push_const_handler
//     };
//     (PANIC) => {
//         panic_handler
//     };
//     (SET) => {
//         set_handler
//     };
//     (READLOCAL0) => {
//         local_handler0
//     };
//     (LOADINT2) => {
//         handle_load_int2
//     };
//     (LTE) => {
//         lte_handler
//     };
//     (MOVEREADLOCAL0) => {
//         move_local_handler0
//     };
//     (SUB) => {
//         sub_handler
//     };
//     (LOADINT1) => {
//         handle_load_int1
//     };
//     (MUL) => {
//         multiply_handler
//     };
//     (MOVEREADLOCAL1) => {
//         move_local_handler1
//     };
//     (READLOCAL1) => {
//         local_handler1
//     };
//     (READLOCAL2) => {
//         local_handler2
//     };
//     (READLOCAL3) => {
//         local_handler3
//     };
//     (LOADINT0) => {
//         handle_load_int0
//     };
//     (CALLGLOBAL) => {
//         call_global_handler
//     };
//     (READCAPTURED) => {
//         read_captured_handler
//     };
//     (IF) => {
//         if_handler
//     };
//     (EQUAL) => {
//         equality_handler
//     };
//     (JMP) => {
//         jump_handler
//     };
//     (ADD) => {
//         add_handler
//     };
//     (TAILCALL) => {
//         tail_call_handler
//     };
// }

// static SUPER_PATTERNS: Lazy<
//     std::collections::HashMap<Vec<OpCode>, for<'r> fn(&'r mut VmCore<'_>) -> Result<()>>,
// > = Lazy::new(|| create_super_instruction_map());

// lazy_static! {
//     static ref SUPER_PATTERNS: std::collections::HashMap<
//         Vec<(OpCode, Option<usize>)>,
//         for<'r> fn(&'r mut VmCore<'_>) -> Result<()>,
//     > = create_super_instruction_map();
// }

// fn create_super_instruction_map(
// ) -> std::collections::HashMap<Vec<OpCode>, for<'r> fn(&'r mut VmCore<'_>) -> Result<()>> {
//     use OpCode::*;

//     let mut map = HashMap::new();

//     macro_rules! create_super_pattern {
//         ($($args:tt),*) => {

//             // fn func(ctx: &mut VmCore<'_>) -> Result<()> {
//             //     $(
//             //         OP_CODE_TABLE[$args.to_usize()](ctx)?;
//             //     )*

//             //     Ok(())
//             // }

//             // TODO: This isn't actually doing the correct mapping. Set up a const mapping instead using macros
//             map.insert(vec![
//                 $($args,)*
//             ], |ctx: &mut VmCore<'_>| -> Result<()> {
//                 $(
//                     opcode_to_function!($args)(ctx)?;
//                 )*

//                 Ok(())
//             } as for<'r> fn(&'r mut VmCore<'_>) -> Result<()>);
//         };
//     }

//     // Fib patterns identified from the benchmarks
//     // yes, this is explicitly gaming the benchmarks. But the idea is sound,
//     // and this is just a start.
//     // create_super_pattern!(READLOCAL0, LOADINT2, LTE, IF);

//     map.insert(
//         vec![READLOCAL0, LOADINT2, LTE, IF],
//         specialized_lte0 as for<'r> fn(&'r mut VmCore<'_>) -> Result<()>,
//     );

//     map.insert(
//         vec![MOVEREADLOCAL0, LOADINT2, SUB, CALLGLOBAL],
//         specialized_sub02 as for<'r> fn(&'r mut VmCore<'_>) -> Result<()>,
//     );

//     map.insert(
//         vec![READLOCAL0, LOADINT1, SUB, CALLGLOBAL],
//         specialized_sub01 as for<'r> fn(&'r mut VmCore<'_>) -> Result<()>,
//     );

//     // create_super_pattern!(MOVEREADLOCAL0, LOADINT2, SUB, CALLGLOBAL);
//     // create_super_pattern!(READLOCAL0, LOADINT1, SUB, CALLGLOBAL);

//     // bin trees patterns
//     create_super_pattern!(
//         READLOCAL0,
//         LOADINT2,
//         MUL,
//         MOVEREADLOCAL1,
//         LOADINT1,
//         SUB,
//         READLOCAL2,
//         LOADINT1,
//         SUB,
//         READLOCAL3,
//         CALLGLOBAL
//     );

//     create_super_pattern!(READLOCAL1, LOADINT0, CALLGLOBAL, IF);
//     create_super_pattern!(MOVEREADLOCAL0, LOADINT0, READCAPTURED, TAILCALL);
//     create_super_pattern!(MOVEREADLOCAL0, LOADINT2, READCAPTURED, TAILCALL);

//     // Ack patterns
//     create_super_pattern!(READLOCAL0, LOADINT0, EQUAL, IF);

//     create_super_pattern!(READLOCAL1, LOADINT0, EQUAL, IF);

//     create_super_pattern!(
//         READLOCAL0,
//         LOADINT1,
//         SUB,
//         MOVEREADLOCAL0,
//         MOVEREADLOCAL1,
//         LOADINT1,
//         SUB,
//         CALLGLOBAL
//     );

//     create_super_pattern!(READLOCAL1, LOADINT1, ADD, JMP);

//     map
// }

/*

TODO:
* https://www3.hhu.de/stups/downloads/pdf/BoCuFiRi09_246.pdf
* https://github.com/playXE/stack2ssa/blob/main/src/lower.rs

^^ The above actually seems to generate an honest to god JIT backend. What I'm suggesting
is to still just use the runtime, but instead to profile guided optimization to constantly be
creating sequences of instructions that speed things up.

Develop a DSL for generating super instructions, via macros.

If the op code handler pushes a value to the stack, it should be declared like so:

fn returns_value(ctx: &mut VmCore<'_>) -> Result<SteelVal> {
    ...
}

if its a bin op, make it look like this:

fn bin_op(ctx: &mut VmCore<'_>) -> Result<SteelVal> {
    ...
}

if we know it returns a bool, have it just return a bool:

fn bool(ctx: &mut VmCore<'_>) -> Result<bool> {
    ...
}

Then, with a sequence of fairly silly macros transformations, we could define a sequence of meta
instructions with some funny macros:

super_instruction! {
    READLOCAL0,
    LOADINT1,
    SUB,
    MOVEREADLOCAL0,
    MOVEREADLOCAL1,
    LOADINT1,
    SUB,
    CALLGLOBAL
}

could translate directly to something like (where we have comp time fresh vars, somehow):

let x = read_local_0(ctx);
let y = 1;
let z = x - y // somehow

let foo = move_read_local_0(ctx);
let bar = move_read_local_1(ctx);
let baz = 1;

let quux = bar - baz;
let call_global = call_global(ctx, ...)

ret call_global

We would have to perform stack to ssa conversion, such that its implicitly possible to reconstruct
the call stack, and then we can "compile" this directly to the rust code that manipulates the state
of the VM context.

"Unlocking" the state by removing from the state of the

*/

// OpCode::READLOCAL0
#[inline(always)]
fn local_handler0(ctx: &mut VmCore<'_>) -> Result<()> {
    // let offset = ctx.get_offset();
    // dbg!(&ctx.thread.stack.get(offset..));
    ctx.handle_local(0)
}

// OpCode::READLOCAL1
fn local_handler1(ctx: &mut VmCore<'_>) -> Result<()> {
    ctx.handle_local(1)
}

// OpCode::READLOCAL2
fn local_handler2(ctx: &mut VmCore<'_>) -> Result<()> {
    ctx.handle_local(2)
}

// OpCode::READLOCAL3
fn local_handler3(ctx: &mut VmCore<'_>) -> Result<()> {
    ctx.handle_local(3)
}

// OpCode::LETENDSCOPE
fn let_end_scope_handler(ctx: &mut VmCore<'_>) -> Result<()> {
    let beginning_scope = ctx.instructions[ctx.ip].payload_size.to_usize();
    let_end_scope_handler_with_payload(ctx, beginning_scope)
}

// OpCode::LETENDSCOPE
fn let_end_scope_handler_with_payload(ctx: &mut VmCore<'_>, beginning_scope: usize) -> Result<()> {
    // let offset = ctx.stack_frames.last().map(|x| x.index).unwrap_or(0);
    let offset = ctx.get_offset();
    // let offset = ctx.sp;

    let rollback_index = beginning_scope + offset;

    ctx.ip += 1;

    // println!(
    //     "Draining: {:#?}",
    //     ctx.thread
    //         .stack
    //         .get(rollback_index..ctx.thread.stack.len() - 1)
    // );

    // println!("Stack at let end scope: {:?}", ctx.thread.stack);

    let _ = ctx
        .thread
        .stack
        .drain(rollback_index..ctx.thread.stack.len() - 1);

    // dbg!(dropped_locals.collect::<Vec<_>>());

    // let last = ctx.stack.pop().expect("stack empty at pop");

    // ctx.stack.truncate(rollback_index);
    // ctx.stack.push(last);

    Ok(())
}

macro_rules! handler_inline_primitive_payload {
    ($ctx:expr, $name:tt, $payload_size: expr) => {{
        let last_index = $ctx.thread.stack.len() - $payload_size;

        let result = match $name(&mut $ctx.thread.stack[last_index..]) {
            Ok(value) => value,
            Err(e) => return Err(e.set_span_if_none($ctx.current_span())),
        };

        // This is the old way... lets see if the below way improves the speed
        // $ctx.thread.stack.truncate(last_index);
        // $ctx.thread.stack.push(result);

        $ctx.thread.stack.truncate(last_index + 1);
        *$ctx.thread.stack.last_mut().unwrap() = result;

        $ctx.ip += 2;
    }};
}

macro_rules! handler_inline_primitive_payload_1 {
    ($ctx:expr, $name:tt) => {{
        let last_index = $ctx.thread.stack.len() - 1;

        let result = match $name(&mut $ctx.thread.stack[last_index..]) {
            Ok(value) => value,
            Err(e) => return Err(e.set_span_if_none($ctx.current_span())),
        };

        *$ctx.thread.stack.last_mut().unwrap() = result;

        $ctx.ip += 2;
    }};
}

macro_rules! handler_inline_primitive_payload_1_single {
    ($ctx:expr, $name:tt) => {{
        let last = $ctx.thread.stack.last_mut().unwrap();

        let result = match $name(last) {
            Ok(value) => value,
            Err(e) => return Err(e.set_span_if_none($ctx.current_span())),
        };

        *last = result;

        $ctx.ip += 2;
    }};
}

macro_rules! handler_inline_primitive_payload_2 {
    ($ctx:expr, $name:tt) => {{
        let mut last = $ctx.thread.stack.pop().unwrap();
        let second_last = $ctx.thread.stack.last_mut().unwrap();

        let result = match $name(second_last, &mut last) {
            Ok(value) => value,
            Err(e) => return Err(e.set_span_if_none($ctx.current_span())),
        };

        *second_last = result;

        $ctx.ip += 2;
    }};
}

// OpCode::ADD
fn cons_handler(ctx: &mut VmCore<'_>) -> Result<()> {
    handler_inline_primitive_payload!(ctx, steel_cons, 2);
    Ok(())
}

fn new_box_handler(ctx: &mut VmCore<'_>) -> Result<()> {
    let last = ctx.thread.stack.pop().unwrap();

    let mut heap_lock = ctx.thread.lock_heap_holding(core::slice::from_ref(&last));
    let allocated_var = heap_lock.allocate(
        last,
        &ctx.thread.stack,
        ctx.thread.stack_frames.iter().map(|x| x.function.as_ref()),
        ctx.thread.global_env.roots(),
        &ctx.thread.thread_local_storage,
        &mut ctx.thread.synchronizer,
    );

    let result = SteelVal::HeapAllocated(allocated_var);

    ctx.thread.stack.push(result);

    ctx.ip += 2;
    Ok(())
}

#[allow(unused)]
fn unbox_handler(ctx: &mut VmCore<'_>) -> Result<()> {
    handler_inline_primitive_payload!(ctx, steel_unbox_mutable, 1);
    Ok(())
}

fn setbox_handler(ctx: &mut VmCore<'_>) -> Result<()> {
    handler_inline_primitive_payload!(ctx, steel_set_box_mutable, 2);
    Ok(())
}

fn car_handler(ctx: &mut VmCore<'_>) -> Result<()> {
    handler_inline_primitive_payload_1_single!(ctx, car);
    Ok(())
}

fn not_handler(ctx: &mut VmCore<'_>) -> Result<()> {
    handler_inline_primitive_payload_1!(ctx, steel_not);
    Ok(())
}

fn cdr_handler(ctx: &mut VmCore<'_>) -> Result<()> {
    handler_inline_primitive_payload_1_single!(ctx, cdr);
    Ok(())
}

fn number_equality_handler(ctx: &mut VmCore<'_>) -> Result<()> {
    handler_inline_primitive_payload_2!(ctx, number_equality);
    Ok(())
}

fn listref_handler(ctx: &mut VmCore<'_>) -> Result<()> {
    handler_inline_primitive_payload!(ctx, steel_list_ref, 2);
    Ok(())
}

fn list_handler(ctx: &mut VmCore<'_>, payload: usize) -> Result<()> {
    // handler_inline_primitive_payload!(ctx, new_list, payload);
    let last_index = ctx.thread.stack.len() - payload;
    // let remaining = ctx.thread.stack.split_off(last_index);

    let remaining = ctx.thread.stack.drain(last_index..).collect();

    let list = SteelVal::ListV(remaining);
    ctx.thread.stack.push(list);

    ctx.ip += 2;

    Ok(())
}

// OpCode::ADD
fn add_handler_payload(ctx: &mut VmCore<'_>, payload: usize) -> Result<()> {
    handler_inline_primitive_payload!(ctx, add_primitive, payload);
    Ok(())
}

// // OpCode::SUB
// #[inline(always)]
// fn sub_handler(ctx: &mut VmCore<'_>) -> Result<()> {
//     handler_inline_primitive!(ctx, subtract_primitive);
//     Ok(())
// }

// OpCode::SUB
#[inline(always)]
fn sub_handler_payload(ctx: &mut VmCore<'_>, payload: usize) -> Result<()> {
    handler_inline_primitive_payload!(ctx, subtract_primitive, payload);
    Ok(())
}

// OpCode::LTE
fn lte_handler_payload(ctx: &mut VmCore<'_>, payload: usize) -> Result<()> {
    handler_inline_primitive_payload!(ctx, lte_primitive, payload);
    Ok(())
}

// OpCode::ALLOC
fn alloc_handler(_ctx: &mut VmCore<'_>) -> Result<()> {
    panic!("OpCode::ALLOC has no implementation: a captured and mutated variable was not boxed");
}

// OpCode::READALLOC
#[inline(always)]
fn read_alloc_handler(_ctx: &mut VmCore<'_>) -> Result<()> {
    panic!("Deprecated - this shouldn't be hit")
}

// OpCode::SETALLOC
#[inline(always)]
fn set_alloc_handler(_ctx: &mut VmCore<'_>) -> Result<()> {
    panic!("Deprecated - this shouldn't be hit")
}

pub(super) fn lt_handler_payload(ctx: &mut VmCore<'_>, payload: usize) -> Result<()> {
    handler_inline_primitive_payload!(ctx, lt_primitive, payload);
    Ok(())
}

pub(super) fn gt_handler_payload(ctx: &mut VmCore<'_>, payload: usize) -> Result<()> {
    handler_inline_primitive_payload!(ctx, gt_primitive, payload);
    Ok(())
}

pub(super) fn gte_handler_payload(ctx: &mut VmCore<'_>, payload: usize) -> Result<()> {
    handler_inline_primitive_payload!(ctx, gte_primitive, payload);
    Ok(())
}

#[inline(always)]
pub(crate) fn add_handler_none_none(l: &SteelVal, r: &SteelVal) -> Result<SteelVal> {
    add_two_fallible(l, r)
}

// What `read_pure_function` found
enum PureFunction {
    Interned(Gc<ByteCodeLambda>),
    New(u32, ByteCodeLambda),
}

// What `read_closure` found
enum NewClosure {
    Instance(ByteCodeLambda),
    New {
        closure_id: u32,
        lambda: ByteCodeLambda,
        captures: CaptureVec,
        spans: Shared<[Span]>,
    },
}

impl SteelThread {
    /// What this engine holds outside Steel's heap (memory_report.rs)
    pub(crate) fn report(&self, r: &mut crate::memory_report::Reporter) {
        r.scope("compiler", |r| self.compiler.read().report(r));
        r.add(
            "globals",
            self.global_env.len() * core::mem::size_of::<SteelVal>(),
        );
    }

    /// The rows of `memory-report`: largest first, then what the budget is
    /// charged and no row claims
    pub(crate) fn memory_report(&self) -> Vec<crate::memory_report::ReportEntry> {
        let mut r = crate::memory_report::Reporter::new();
        self.report(&mut r);
        let mut entries = r.entries();
        entries.sort_by(|a, b| b.bytes.cmp(&a.bytes));
        #[cfg(feature = "memory-limits")]
        if let Some(budget) = &self.memory_budget {
            let reported: usize = entries.iter().map(|e| e.bytes).sum();
            entries.push(crate::memory_report::ReportEntry {
                path: "unclassified".to_string(),
                bytes: budget.live().saturating_sub(reported),
            });
        }
        entries
    }
}

impl SteelThread {
    /// Everything reachable from this thread's roots and the process's, as a
    /// graph, with the world stopped (`heap_snapshot.rs`). Charged to no
    /// budget.
    pub(crate) fn heap_snapshot(&mut self) -> crate::values::heap_snapshot::HeapSnapshot {
        let global_names = crate::memory::unscoped(|| self.global_names());
        // Not roots to the collector, but what compiled code holds
        let constants =
            crate::memory::unscoped(|| self.compiler.read().constant_map.values());
        let mut heap_lock = self.enter_safepoint(|thread| thread.heap.lock_arc());
        crate::memory::unscoped(|| {
            heap_lock.snapshot(
                &self.stack,
                self.stack_frames.iter().map(|x| x.function.as_ref()),
                self.global_env.roots(),
                &self.thread_local_storage,
                &mut self.synchronizer,
                global_names,
                constants,
            )
        })
    }

    // Each global slot's name, without its module's prefix
    fn global_names(&self) -> Vec<String> {
        let compiler = self.compiler.read();
        compiler
            .symbol_map
            .values()
            .iter()
            .map(|name| crate::steel_vm::debugger::global_display_name(name.resolve()))
            .collect()
    }
}

#[cfg(test)]
mod lending_tests {
    use super::*;

    // Engines cloned from one share its kernel. While one compiles with it, another can't
    // borrow it, so neither's interrupts reach the other's macros.
    #[test]
    fn a_kernel_is_lent_to_one_engine_at_a_time() {
        let kernel = ThreadStateController::default();
        let (first, second) = (ThreadStateController::default(), ThreadStateController::default());

        let lent = first.lend_to(kernel.clone()).unwrap();
        assert!(kernel.lending.try_lock().is_none(), "lent twice at once");
        // The other engine's interrupt doesn't reach the kernel the first one has
        second.interrupt();
        assert_eq!(kernel.flags.load(AtomicOrdering::SeqCst) & INTERRUPTED, 0);
        first.interrupt();
        assert_ne!(kernel.flags.load(AtomicOrdering::SeqCst) & INTERRUPTED, 0);

        // Given back with none of the first one's interrupts on it
        drop(lent);
        assert!(kernel.lending.try_lock().is_some());
        assert_eq!(kernel.flags.load(AtomicOrdering::SeqCst) & INTERRUPTED, 0);
        // Lent to the other, which still has its interrupt, it gets that
        let _lent = second.lend_to(kernel.clone()).unwrap();
        assert_ne!(kernel.flags.load(AtomicOrdering::SeqCst) & INTERRUPTED, 0);
    }
}
