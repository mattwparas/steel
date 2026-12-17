//! A debugger's view of a running program (STEEL-DEBUGGER.md).
//!
//! `Engine::on_stop` installs a hook that runs on a thread of the program when
//! it stops: at an error, before the error unwinds any frame; at a breakpoint;
//! or after a step. It sees a `Stop`: why, the frames with where each one is
//! and its variables, and the breakpoints. The program waits while the hook
//! runs; the hook's answer (`Resume`) says how it goes on. One that wants a
//! post-mortem keeps `Stop::post_mortem`.
//!
//! `Engine::set_debugging` makes what the hook sees trustworthy: functions run
//! in the interpreter rather than as native code, and code compiled afterwards
//! keeps its variables and frames and records their names (`FunctionDebug`).
//! Breakpoints and steps only stop a thread that is debugging.

use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex};

use rustc_hash::FxHashMap;
use steel_parser::parser::SourceId;

use crate::core::opcode::OpCode;
use crate::parser::span::Span;
use crate::rerrs::SteelErr;
use crate::rvals::SteelVal;
use crate::steel_vm::vm::VmCore;

/// What a debug compile records about a function that its instructions
/// don't say: its name, which slot holds which variable where, and what each
/// capture is. Kept by the compiler, by function id.
#[derive(Clone, Debug, Default)]
pub(crate) struct FunctionDebug {
    /// The variable the function is bound to where it is made
    pub(crate) name: Option<Binder>,
    /// Its parameters (live throughout) and the variables its lets bind
    pub(crate) locals: Vec<LocalDebug>,
    /// Its captures, by index
    pub(crate) captures: Vec<Binder>,
    /// Its instructions that have a place in a source, as offsets from the
    /// start of its body, in order: where a breakpoint or a step can stop.
    /// A function made inside it has its own.
    pub(crate) steps: Vec<(usize, Span)>,
}

/// A variable where it is bound
#[derive(Clone, Debug)]
pub(crate) struct Binder {
    /// As the compiler renamed it
    pub(crate) name: crate::parser::interner::InternedString,
    /// The binding occurrence: the name as written, for a variable the
    /// program wrote
    pub(crate) span: Span,
    /// Whether its slot holds a box the compiler made, with the value in it
    pub(crate) boxed: bool,
}

/// A local variable: the slot it is in, and the instructions it is bound
/// across, counted from the start of the function's body
#[derive(Clone, Debug)]
pub(crate) struct LocalDebug {
    pub(crate) slot: usize,
    pub(crate) binder: Binder,
    pub(crate) live: core::ops::Range<usize>,
}

/// Which errors stop the program
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ErrorStops {
    /// Errors that no `with-handler` on the thread's stack will catch. An
    /// error can still be caught by Rust code: a builtin or host function
    /// that called the closure raising it. Those stop too.
    Uncaught,
    /// Every error, before the handler that catches it runs
    All,
}

/// Why a program stopped
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum StopReason {
    /// It raised an error, which hasn't unwound yet
    Error,
    /// It reached a line with a breakpoint
    Breakpoint,
    /// It finished the step the hook asked for
    Step,
}

/// How a stopped program goes on, as the hook answers
#[derive(Clone, Debug, Default)]
pub enum Resume {
    /// Until the next breakpoint, or error that stops
    #[default]
    Continue,
    /// Until the next line, in this function or one it calls
    StepIn,
    /// Until the next line in this function, or wherever it returns to
    StepOver,
    /// Until the function returns
    StepOut,
    /// From a frame: returning a value from it, or running it again
    /// (`Stop::return_from`, `Stop::retry`). At an error, the error is
    /// dropped instead of unwinding.
    Restart(Restart),
}

/// A restart `Stop` checked could be done
#[derive(Clone, Debug)]
pub struct Restart {
    // The frame's index in the thread's stack
    index: usize,
    // None to run it again
    value: Option<SteelVal>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum StepMode {
    In,
    Over,
    Out,
}

/// A breakpoint: stops a thread that is debugging when it reaches the line
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Breakpoint {
    pub id: usize,
    /// As it was given: a relative path matches any source whose path ends
    /// with it
    pub path: PathBuf,
    /// Counted from 1
    pub line: usize,
}

pub(crate) type StopHook = Box<dyn FnMut(&mut Stop) -> Resume + Send>;

/// An engine's debugger: the hook and the breakpoints. Shared by the threads
/// the engine spawns, and by copies of the engine.
#[derive(Default)]
pub(crate) struct DebugSession {
    // One stop at a time, when threads of the engine stop together
    hook: Mutex<Option<(ErrorStops, StopHook)>>,
    breakpoints: Mutex<Breakpoints>,
    // Whether there are any, read where each run starts
    armed: AtomicBool,
}

#[derive(Default)]
struct Breakpoints {
    set: Vec<Breakpoint>,
    next_id: usize,
    // The lines with one in each source seen, worked out when first needed
    by_source: FxHashMap<SourceId, Vec<usize>>,
    // Where each line of each source seen starts
    line_starts: FxHashMap<SourceId, Arc<[usize]>>,
}

impl DebugSession {
    pub(crate) fn set_hook(&self, stops: ErrorStops, hook: StopHook) {
        *self.hook.lock().unwrap_or_else(|e| e.into_inner()) = Some((stops, hook));
    }

    pub(crate) fn remove_hook(&self) {
        *self.hook.lock().unwrap_or_else(|e| e.into_inner()) = None;
    }

    pub(crate) fn set_breakpoint(&self, path: PathBuf, line: usize) -> usize {
        let mut breakpoints = self.breakpoints.lock().unwrap_or_else(|e| e.into_inner());
        let id = breakpoints.next_id;
        breakpoints.next_id += 1;
        breakpoints.set.push(Breakpoint { id, path, line });
        breakpoints.by_source.clear();
        self.armed.store(true, Ordering::Relaxed);
        id
    }

    pub(crate) fn remove_breakpoint(&self, id: usize) -> bool {
        let mut breakpoints = self.breakpoints.lock().unwrap_or_else(|e| e.into_inner());
        let before = breakpoints.set.len();
        breakpoints.set.retain(|breakpoint| breakpoint.id != id);
        breakpoints.by_source.clear();
        self.armed
            .store(!breakpoints.set.is_empty(), Ordering::Relaxed);
        breakpoints.set.len() != before
    }

    pub(crate) fn breakpoints(&self) -> Vec<Breakpoint> {
        self.breakpoints
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .set
            .clone()
    }

    // The line `offset` in `source` is on, and whether it has a breakpoint
    fn line(
        &self,
        sources: impl Fn() -> Option<(Arc<[usize]>, Option<PathBuf>)>,
        source: SourceId,
        offset: usize,
    ) -> Option<(usize, bool)> {
        let mut breakpoints = self.breakpoints.lock().unwrap_or_else(|e| e.into_inner());
        if !breakpoints.line_starts.contains_key(&source)
            || !breakpoints.by_source.contains_key(&source)
        {
            let (starts, path) = sources()?;
            let lines = match &path {
                Some(path) => breakpoints
                    .set
                    .iter()
                    .filter(|breakpoint| same_file(&breakpoint.path, path))
                    .map(|breakpoint| breakpoint.line)
                    .collect(),
                None => Vec::new(),
            };
            breakpoints.line_starts.insert(source, starts);
            breakpoints.by_source.insert(source, lines);
        }
        let starts = &breakpoints.line_starts[&source];
        let line = starts.partition_point(|start| *start <= offset);
        let marked = breakpoints.by_source[&source].contains(&line);
        Some((line, marked))
    }
}

// Whether a breakpoint's path names the source at `path`
fn same_file(breakpoint: &Path, path: &Path) -> bool {
    if breakpoint == path {
        return true;
    }
    if let (Ok(a), Ok(b)) = (breakpoint.canonicalize(), path.canonicalize()) {
        if a == b {
            return true;
        }
    }
    breakpoint.is_relative() && path.ends_with(breakpoint)
}

/// Where a thread is, as steps and breakpoints see it: a line of a function
/// at a depth of the stack
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct Place {
    depth: usize,
    // None for top level code
    function: Option<u32>,
    source: SourceId,
    line: usize,
    ip: usize,
}

/// A step the hook asked for, from where the thread stopped
#[derive(Clone, Copy, Debug)]
pub(crate) struct Step {
    mode: StepMode,
    from: Place,
}

impl Step {
    /// A step in from nowhere: stops at the first line reached
    pub(crate) fn any() -> Self {
        Step {
            mode: StepMode::In,
            from: Place {
                depth: 0,
                function: None,
                source: SourceId(u32::MAX),
                line: 0,
                ip: 0,
            },
        }
    }

    fn done(&self, at: &Place) -> bool {
        let from = &self.from;
        match self.mode {
            StepMode::In => true,
            StepMode::Over => {
                at.depth < from.depth || (at.depth == from.depth && at.function == from.function)
            }
            StepMode::Out => at.depth < from.depth,
        }
    }
}

/// A stopped program
pub struct Stop<'a, 'b> {
    ctx: &'a mut VmCore<'b>,
    reason: StopReason,
    error: Option<&'a SteelErr>,
    caught: bool,
    session: &'a DebugSession,
}

/// A frame of a stopped program
#[derive(Clone, Debug)]
pub struct Frame {
    /// The global the function is defined as, when it is one. None for an
    /// anonymous function and for top level code.
    pub function: Option<String>,
    /// Whether this is top level code rather than a function
    pub top_level: bool,
    /// Where it is: the instruction that raised the error in the innermost
    /// frame, the call it is waiting on in the others. None where that isn't
    /// known: in code with no source, and in frames of runs further out (a
    /// builtin that called back into Steel started the run the error is in).
    pub location: Option<Location>,
    /// Its arguments and local variables, by slot
    pub locals: Vec<Variable>,
    /// The variables the function captured, by index
    pub captures: Vec<Variable>,
    // Which frame of the thread's stack, none for top level code
    pub(crate) index: Option<usize>,
    // Where its locals start on the thread's stack
    pub(crate) base: usize,
}

/// A place in a source
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Location {
    pub path: Option<PathBuf>,
    /// Counted from 1
    pub line: usize,
    /// Counted from 1, in characters
    pub column: usize,
    pub span: Span,
}

/// A variable and its value
#[derive(Clone, Debug)]
pub struct Variable {
    /// Its name: as the program wrote it, for code compiled while debugging
    /// (`Engine::set_debugging`); otherwise from where the code reads it, and
    /// a local in a box (one that is `set!`, or captured and changed) shows
    /// as the box. None for a slot holding something else, like an argument
    /// being put together for a call.
    pub name: Option<String>,
    /// Whether a macro or the compiler made it, rather than the program, or
    /// it is hidden by another variable of the same name
    pub introduced: bool,
    /// Its slot among the frame's locals, or its index among the captures
    pub slot: usize,
    /// Its value; for one in a box the compiler made, what is in the box
    pub value: SteelVal,
    // Whether the slot holds a box the compiler made
    pub(crate) boxed: bool,
}

/// What a stop showed, kept after the program has gone on
#[derive(Clone, Debug)]
pub struct PostMortem {
    pub reason: StopReason,
    /// The error, for a stop at one
    pub error: Option<SteelErr>,
    /// Innermost first
    pub frames: Vec<Frame>,
}

impl Stop<'_, '_> {
    /// Why it stopped
    pub fn reason(&self) -> StopReason {
        self.reason
    }

    /// The error that stopped it, for a stop at an error. Once the hook
    /// returns it unwinds, however the hook answers.
    pub fn error(&self) -> Option<&SteelErr> {
        self.error
    }

    /// Whether a `with-handler` on the thread's stack will catch the error
    pub fn caught(&self) -> bool {
        self.caught
    }

    /// Sets a breakpoint, for this engine's threads, on line `line` (counted
    /// from 1) of the file at `path`, and returns its id. It needn't be loaded
    /// yet. Another thread already running sees it from its next run.
    pub fn set_breakpoint(&self, path: impl Into<PathBuf>, line: usize) -> usize {
        self.session.set_breakpoint(path.into(), line)
    }

    /// Removes a breakpoint; false if there is none with that id
    pub fn remove_breakpoint(&self, id: usize) -> bool {
        self.session.remove_breakpoint(id)
    }

    /// The breakpoints set
    pub fn breakpoints(&self) -> Vec<Breakpoint> {
        self.session.breakpoints()
    }

    /// How many places on `line` of `path` code compiled while debugging can
    /// stop at: none means a breakpoint there won't stop, unless code on that
    /// line is compiled later
    pub fn places_on_line(&self, path: impl AsRef<Path>, line: usize) -> usize {
        let compiler = self.ctx.thread.compiler.read();
        let path = path.as_ref();
        let found = compiler
            .sources
            .sources
            .paths()
            .filter(|known| same_file(path, known))
            .map(|known| line_locations(&compiler, known, line).len())
            .sum();
        found
    }

    /// The frames, innermost first
    pub fn frames(&self) -> Vec<Frame> {
        let ctx: &VmCore = self.ctx;
        let frames = &ctx.thread.stack_frames;
        let count = frames.len();
        let compiler = ctx.thread.compiler.read();
        let sources = &compiler.sources;
        let names = function_names(ctx, compiler.symbol_map.values());
        let stack = &ctx.thread.stack;
        // Whether the error is in the innermost frame's function, rather than
        // in the top level code of a run started inside it (an `eval`)
        let in_top_frame = frames.last().is_some_and(|top| {
            core::ptr::eq(ctx.instructions.as_ptr(), top.function.body_exp.as_ptr())
        });
        // Only the outermost run's top level code is the program's; one
        // started from Rust code is a call of what it runs
        let outermost = ctx.thread.native_entries.len() <= 1;
        let top_level = |instructions: &[_], at: Option<usize>, base: usize, end: usize| {
            let (local_names, _) = read_names(instructions, ctx.root_spans, sources);
            Frame {
                function: None,
                top_level: true,
                location: at
                    .and_then(|ip| ctx.root_spans.get(ip))
                    .and_then(|span| location(sources, *span)),
                locals: variables(stack.get(base..end).unwrap_or(&[]), &local_names),
                captures: Vec::new(),
                index: None,
                base,
            }
        };

        let mut found = Vec::with_capacity(count + 1);
        if !in_top_frame {
            let base = if outermost && count == 0 {
                0
            } else {
                frames.last().map_or(0, |top| top.sp as usize)
            };
            found.push(top_level(
                &ctx.instructions,
                Some(ctx.ip),
                base,
                stack.len(),
            ));
        }
        for index in (0..count).rev() {
            let frame = &frames[index];
            let function = &frame.function;
            let spans = ctx.thread.function_interner.spans.get(&function.id);
            // A frame pushed by a call holds where its caller goes on from;
            // one pushed by Rust code holds 0
            let at = match frames.get(index + 1) {
                None => in_top_frame.then_some(ctx.ip),
                Some(next) => (next.ip as usize).checked_sub(1),
            };
            let location = at
                .and_then(|ip| spans.and_then(|spans| spans.get(ip)))
                .and_then(|span| location(sources, *span));

            let start = frame.sp as usize;
            let end = frames
                .get(index + 1)
                .map_or(stack.len(), |next| next.sp as usize);
            let values = stack.get(start..end).unwrap_or(&[]);
            let frame = match compiler.debug_info.get(&function.id) {
                Some(table) => Frame {
                    function: table
                        .name
                        .as_ref()
                        .map(|binder| display_name(binder, sources).0)
                        .or_else(|| names.get(&function.id).cloned()),
                    top_level: false,
                    location,
                    locals: table_locals(table, at, values, sources),
                    captures: function
                        .captures()
                        .iter()
                        .enumerate()
                        .map(|(slot, value)| match table.captures.get(slot) {
                            Some(binder) => named(binder, slot, value, sources),
                            None => unnamed(slot, value),
                        })
                        .collect(),
                    index: Some(index),
                    base: start,
                },
                // Compiled without debugging
                None => {
                    let spans = spans.map_or(&[][..], |spans| &spans[..]);
                    let (local_names, capture_names) =
                        read_names(&function.body_exp, spans, sources);
                    Frame {
                        function: names.get(&function.id).cloned(),
                        top_level: false,
                        location,
                        locals: variables(values, &local_names),
                        captures: variables(function.captures(), &capture_names),
                        index: Some(index),
                        base: start,
                    }
                }
            };
            found.push(frame);
        }
        if in_top_frame && outermost {
            if let Some(first) = frames.first().filter(|first| first.ip > 0) {
                found.push(top_level(
                    &first.instructions,
                    Some(first.ip as usize - 1),
                    0,
                    first.sp as usize,
                ));
            }
        }
        found
    }

    /// Has frame `frame` (counted as `frames` lists them) return `value` to
    /// its caller, which goes on from there: the answer for the hook to give.
    /// The frames inside it are left as unwinding leaves them (handlers and
    /// `dynamic-wind` exits don't run). Refused for top level code and for
    /// frames that Rust code (a builtin or host function that called back
    /// into Steel) is under or between.
    pub fn return_from(&self, frame: usize, value: SteelVal) -> Result<Resume, String> {
        let index = self.restartable(frame, true)?;
        Ok(Resume::Restart(Restart {
            index,
            value: Some(value),
        }))
    }

    /// Has frame `frame` run its function again from the start, with the
    /// arguments it was called with, stopping at its first line: the answer
    /// for the hook to give. What the function did before isn't undone.
    /// Only for functions compiled while debugging, which keep their
    /// arguments, and refused as `return_from` is.
    pub fn retry(&self, frame: usize) -> Result<Resume, String> {
        let index = self.restartable(frame, false)?;
        Ok(Resume::Restart(Restart { index, value: None }))
    }

    // The index in the thread's stack of frame `frame`, if it can return or
    // run again
    fn restartable(&self, frame: usize, returning: bool) -> Result<usize, String> {
        let frames = self.frames();
        let found = frames
            .get(frame)
            .ok_or_else(|| format!("there is no frame {frame}"))?;
        let index = found
            .index
            .ok_or_else(|| "top level code isn't a function".to_string())?;
        let stack = &self.ctx.thread.stack_frames;
        // A frame Rust code pushed holds 0 for where its caller goes on
        let first = if returning { index } else { index + 1 };
        if stack[first..].iter().any(|frame| frame.ip == 0) {
            return Err(
                "Rust code (a builtin or host function that called back into Steel) is in the way"
                    .to_string(),
            );
        }
        let popped = stack.len() - first;
        if self.ctx.pop_count <= popped {
            return Err("that frame belongs to a run further out".to_string());
        }
        if !returning
            && !self
                .ctx
                .thread
                .compiler
                .read()
                .debug_info
                .contains_key(&stack[index].function.id)
        {
            return Err(
                "its function was compiled without debugging, so its arguments may be gone"
                    .to_string(),
            );
        }
        Ok(index)
    }

    /// Sets variable `name` of frame `frame` to `value`: its slot, or the box
    /// the compiler made for it. A captured variable can only be set if it
    /// is in such a box (it is `set!` somewhere); otherwise the function has
    /// its own copy of the value.
    pub fn set_local(&mut self, frame: usize, name: &str, value: SteelVal) -> Result<(), String> {
        let frames = self.frames();
        let found = frames
            .get(frame)
            .ok_or_else(|| format!("there is no frame {frame}"))?;
        let target = targets(found)
            .into_iter()
            .find(|(named, _, _)| named == name)
            .map(|(_, target, _)| target)
            .ok_or_else(|| format!("no variable `{name}` in frame {frame}"))?;
        self.write(target, value)
    }

    fn write(&mut self, target: Target, value: SteelVal) -> Result<(), String> {
        let thread = &mut self.ctx.thread;
        match target {
            Target::Slot { at, boxed: false } => match thread.stack.get_mut(at) {
                Some(slot) => *slot = value,
                None => return Err("the slot is gone".to_string()),
            },
            Target::Slot { at, boxed: true } => match thread.stack.get(at) {
                Some(SteelVal::HeapAllocated(boxed)) => {
                    boxed.set_and_return(value);
                }
                _ => return Err("the box is gone".to_string()),
            },
            Target::Capture { frame, slot } => {
                match thread.stack_frames[frame].function.captures().get(slot) {
                    Some(SteelVal::HeapAllocated(boxed)) => {
                        boxed.set_and_return(value);
                    }
                    _ => {
                        return Err(
                            "it is captured as a copy (nothing `set!`s it), so it can't be changed"
                                .to_string(),
                        )
                    }
                }
            }
        }
        Ok(())
    }

    /// Evaluates `code` as if it were written in frame `frame` (counted as
    /// `frames` lists them): its variables by name, the globals of the module
    /// it is in by the names that module uses (its own and what it imports),
    /// and top level names. A `set!` of one of the frame's variables changes
    /// it in the frame. The module's own macros aren't available, and
    /// breakpoints and errors don't stop the code it runs. Returns the value
    /// of the last form, or the error it raised.
    /// A census of everything reachable (`heap-snapshot`)
    pub fn heap_snapshot(&mut self) -> crate::values::heap_snapshot::HeapSnapshot {
        self.ctx.heap_snapshot()
    }

    /// What the engine's tables hold outside Steel's heap (`memory-report`)
    pub fn memory_report(&self) -> Vec<crate::memory_report::ReportEntry> {
        crate::memory::unscoped(|| self.ctx.thread.memory_report())
    }

    pub fn eval(&mut self, frame: usize, code: &str) -> crate::rvals::Result<SteelVal> {
        let frames = self.frames();
        let Some(found) = frames.get(frame) else {
            crate::stop!(Generic => "there is no frame {}", frame);
        };
        let variables = targets(found);
        let parameters: Vec<&str> = variables.iter().map(|(name, _, _)| name.as_str()).collect();
        let parameters = parameters.join(" ");
        let result = "debugger-result-of-code";
        let prefix = format!("(lambda ({parameters}) (let ([{result} (begin\n");
        let text = format!("{prefix}{code}\n)]) (list {result} {parameters})))");
        let code_range = prefix.len()..prefix.len() + code.len();

        let program = {
            let _compiling = crate::steel_vm::interrupt::CompileGuard::for_thread(self.ctx.thread);
            let mut compiler = self.ctx.thread.compiler.write();
            let module = found
                .location
                .as_ref()
                .and_then(|at| at.path.as_deref())
                .map(|path| module_globals(&compiler, path))
                .unwrap_or_default();
            let id = compiler.sources.add_source(text.clone(), None);
            let mut exprs = crate::parser::parser::Parser::new(&text, Some(id))
                .without_lowering()
                .map(|x| x.and_then(steel_parser::parser::lower_macro_and_require_definitions))
                .collect::<core::result::Result<Vec<_>, _>>()?;
            let mut renamer = ModuleNames {
                globals: &module,
                range: code_range,
                locals: variables
                    .iter()
                    .map(|(name, _, _)| name.as_str().into())
                    .collect(),
            };
            for expr in &mut exprs {
                crate::compiler::passes::VisitorMutRefUnit::visit(&mut renamer, expr);
            }
            let raw = compiler.compile_executable_from_expressions(exprs)?;
            raw.build("debugger-eval".to_string(), &mut compiler.symbol_map)?
        };

        let made = self.ctx.run_debugger_program(program)?;
        let arguments = variables.iter().map(|(_, _, value)| value.clone());
        let SteelVal::Closure(function) = made else {
            crate::stop!(Generic => "the debugger's code made {}, not a function", made);
        };
        let returned = self.ctx.call_with_args(&function, arguments)?;
        let SteelVal::ListV(returned) = returned else {
            crate::stop!(Generic => "the debugger's code returned {}", returned);
        };
        let mut returned = returned.iter().cloned();
        let value = returned.next().unwrap_or(SteelVal::Void);
        // Whatever it `set!`
        for ((_, target, before), after) in variables.into_iter().zip(returned) {
            let same = matches!(
                crate::steel_vm::primitives::eq(&before, &after),
                Ok(SteelVal::BoolV(true))
            );
            if !same {
                if let Err(e) = self.write(target, after) {
                    crate::stop!(Generic => "{}", e);
                }
            }
        }
        Ok(value)
    }

    /// Why it stopped, the error and the frames, to keep
    pub fn post_mortem(&self) -> PostMortem {
        PostMortem {
            reason: self.reason,
            error: self.error.cloned(),
            frames: self.frames(),
        }
    }
}

/// Runs the hook for an error raised on this thread, before it unwinds, if
/// one is installed and wants it. Each error stops once, in the innermost run
/// it is raised in.
#[cold]
/// None when the hook had the program go on from a frame instead
/// (`Resume::Restart`): the error is dropped.
pub(crate) fn error_raised(ctx: &mut VmCore, mut error: SteelErr) -> Option<SteelErr> {
    if ctx.thread.in_stop {
        return Some(error);
    }
    let Some(session) = ctx.thread.debug_session.clone() else {
        return Some(error);
    };
    let caught = ctx.thread.stack_frames.iter().any(|frame| {
        frame
            .attachments
            .as_ref()
            .is_some_and(|attachments| attachments.handler.is_some())
    });
    let wanted = match &*session.hook.lock().unwrap_or_else(|e| e.into_inner()) {
        Some((ErrorStops::All, _)) => true,
        Some((ErrorStops::Uncaught, _)) => !caught,
        None => false,
    };
    if !wanted || !error.mark_stopped() {
        return Some(error);
    }
    // A step asked for before doesn't go on past the error
    ctx.thread.step = None;
    match stop(ctx, &session, StopReason::Error, Some(&error), caught) {
        Resume::Restart(restart) => {
            restarted(ctx, restart);
            None
        }
        _ => Some(error),
    }
}

// Goes on from the frame the hook chose
fn restarted(ctx: &mut VmCore, restart: Restart) {
    match restart.value {
        Some(value) => ctx.debugger_return(restart.index, value),
        None => {
            ctx.debugger_retry(restart.index);
            // At the start of what runs again
            ctx.thread.step = Some(Step::any());
        }
    }
    ctx.thread.places.truncate(restart.index + 1);
    update_check(ctx.thread);
}

// Runs the hook. What the debugger does isn't the program's: an engine out
// of memory is still over its limit here.
fn stop(
    ctx: &mut VmCore,
    session: &DebugSession,
    reason: StopReason,
    error: Option<&SteelErr>,
    caught: bool,
) -> Resume {
    ctx.thread.in_stop = true;
    let resume = crate::memory::unscoped(|| {
        let mut hook = session.hook.lock().unwrap_or_else(|e| e.into_inner());
        let Some((_, hook)) = hook.as_mut() else {
            return Resume::Continue;
        };
        hook(&mut Stop {
            ctx: &mut *ctx,
            reason,
            error,
            caught,
            session,
        })
    });
    ctx.thread.in_stop = false;
    resume
}

/// Checks before each instruction, while a thread that is debugging has
/// breakpoints or a step to watch for (`DEBUG_CHECK`): stops it when it
/// arrives on a line with a breakpoint, or where the step it was asked for
/// ends (`arrived`).
#[cold]
pub(crate) fn check(ctx: &mut VmCore) {
    if ctx.thread.in_stop {
        return;
    }
    let Some(session) = ctx.thread.debug_session.clone() else {
        return;
    };
    // A body the jit switched over runs as its copy, checked next
    #[cfg(feature = "jit2")]
    if ctx
        .instructions
        .get(ctx.ip)
        .is_some_and(|instruction| instruction.op_code == OpCode::DynSuperInstruction)
    {
        return;
    }
    let frames = &ctx.thread.stack_frames;
    let top = frames
        .last()
        .filter(|top| core::ptr::eq(ctx.instructions.as_ptr(), top.function.body_exp.as_ptr()));
    let span = match top {
        Some(top) => ctx
            .thread
            .function_interner
            .spans
            .get(&top.function.id)
            .and_then(|spans| spans.get(ctx.ip))
            .copied(),
        None => ctx.root_spans.get(ctx.ip).copied(),
    };
    let Some((span, source)) = span.and_then(|span| Some((span, span.source_id()?))) else {
        return;
    };
    let sources = || {
        let compiler = ctx.thread.compiler.read();
        let text = compiler.sources.sources.get(source)?;
        let starts: Arc<[usize]> = core::iter::once(0)
            .chain(text.match_indices('\n').map(|(at, _)| at + 1))
            .collect();
        Some((starts, compiler.sources.get_path(&source)))
    };
    let Some((line, marked)) = session.line(sources, source, span.start as usize) else {
        return;
    };
    let place = Place {
        depth: frames.len(),
        function: top.map(|top| top.function.id),
        source,
        line,
        ip: ctx.ip,
    };

    if !arrived(&mut ctx.thread.places, place) {
        return;
    }

    let reason = if marked {
        StopReason::Breakpoint
    } else if ctx.thread.step.is_some_and(|step| step.done(&place)) {
        StopReason::Step
    } else {
        return;
    };
    ctx.thread.step = None;
    let mode = match stop(ctx, &session, reason, None, false) {
        Resume::Continue => None,
        Resume::StepIn => Some(StepMode::In),
        Resume::StepOver => Some(StepMode::Over),
        Resume::StepOut => Some(StepMode::Out),
        Resume::Restart(restart) => return restarted(ctx, restart),
    };
    ctx.thread.step = mode.map(|mode| Step { mode, from: place });
    update_check(ctx.thread);
}

/// Whether `place` is a line arrived on, rather than one the thread was
/// already on. `places` is where each call on the stack was last, outermost
/// first. Staying on a line, coming back to it from a call made there, and
/// code a macro placed after what it wraps (whose span is on an earlier
/// line) are not arriving; going back to an earlier line by jumping back (a
/// loop) is.
fn arrived(places: &mut Vec<Place>, place: Place) -> bool {
    // The calls that have returned since
    while places.last().is_some_and(|last| last.depth > place.depth) {
        places.pop();
    }
    match places.last_mut() {
        Some(last) if last.depth == place.depth => {
            let same_call = last.function == place.function && last.source == place.source;
            let staying = same_call && place.ip >= last.ip && place.line <= last.line;
            if staying {
                last.ip = place.ip;
                return false;
            }
            *last = place;
            true
        }
        _ => {
            places.push(place);
            true
        }
    }
}

/// Turns the check before each instruction on for a thread that is
/// debugging and has breakpoints or a step to watch for, and off otherwise
pub(crate) fn update_check(thread: &mut crate::steel_vm::vm::SteelThread) {
    let wanted = thread.debugging
        && thread
            .debug_session
            .as_ref()
            .is_some_and(|session| thread.step.is_some() || session.armed.load(Ordering::Relaxed));
    thread.set_debug_check(wanted);
}

// Where a variable of a frame is, to write it
#[derive(Clone, Copy, Debug)]
enum Target {
    Slot { at: usize, boxed: bool },
    Capture { frame: usize, slot: usize },
}

// A frame's variables that the program wrote, by name, each where it is and
// with its value. A capture hidden by a local of the same name is left out.
fn targets(frame: &Frame) -> Vec<(String, Target, SteelVal)> {
    let mut found: Vec<(String, Target, SteelVal)> = Vec::new();
    for variable in &frame.locals {
        let (Some(name), false) = (&variable.name, variable.introduced) else {
            continue;
        };
        found.retain(|(other, _, _)| other != name);
        found.push((
            name.clone(),
            Target::Slot {
                at: frame.base + variable.slot,
                boxed: variable.boxed,
            },
            variable.value.clone(),
        ));
    }
    if let Some(index) = frame.index {
        for variable in &frame.captures {
            let (Some(name), false) = (&variable.name, variable.introduced) else {
                continue;
            };
            if found.iter().any(|(other, _, _)| other == name) {
                continue;
            }
            found.push((
                name.clone(),
                Target::Capture {
                    frame: index,
                    slot: variable.slot,
                },
                variable.value.clone(),
            ));
        }
    }
    found
}

// The globals code in the module at `path` names, by the names it uses: its
// own definitions and what it imports from other modules. Empty for code
// that isn't in a module.
fn module_globals(
    compiler: &crate::compiler::compiler::Compiler,
    path: &Path,
) -> FxHashMap<crate::parser::interner::InternedString, crate::parser::interner::InternedString> {
    let modules = compiler.modules();
    let Some(module) = modules
        .iter()
        .find(|(known, _)| same_file(known, path))
        .map(|(_, module)| module)
    else {
        return FxHashMap::default();
    };
    let mut globals = FxHashMap::default();
    for (local, global) in module.imported_globals(modules) {
        if compiler.symbol_map.get(&global).is_ok() {
            globals.insert(local, global);
        }
    }
    // Its own definitions hide what it imports
    let prefix = module.prefix();
    for name in compiler.symbol_map.map().keys() {
        if let Some(local) = name.resolve().strip_prefix(prefix.as_str()) {
            globals.insert(local.into(), *name);
        }
    }
    globals
}

// Renames the free identifiers of the code being evaluated (the part of the
// source in `range`) that are a module's globals, to those globals. The
// frame's variables, and names bound inside the code, aren't renamed.
struct ModuleNames<'a> {
    globals: &'a FxHashMap<
        crate::parser::interner::InternedString,
        crate::parser::interner::InternedString,
    >,
    range: core::ops::Range<usize>,
    locals: rustc_hash::FxHashSet<crate::parser::interner::InternedString>,
}

impl ModuleNames<'_> {
    fn bind(&mut self, binder: &steel_parser::ast::ExprKind) {
        if let Some(name) = binder.atom_identifier() {
            self.locals.insert(*name);
        }
    }

    fn visit_quasiquoted(&mut self, expr: &mut steel_parser::ast::ExprKind, depth: usize) {
        use crate::compiler::passes::VisitorMutRefUnit;
        use steel_parser::ast::{ExprKind, QUASIQUOTE};
        match expr {
            ExprKind::List(l) => {
                let depth = match l.first_ident() {
                    Some(head) if *head == *QUASIQUOTE => depth + 1,
                    Some(head) if crate::compiler::passes::mangle::is_unquote(head) => depth - 1,
                    _ => depth,
                };
                for expr in &mut l.args {
                    if depth == 0 {
                        self.visit(expr);
                    } else {
                        self.visit_quasiquoted(expr, depth);
                    }
                }
            }
            ExprKind::Vector(v) => {
                for expr in &mut v.args {
                    self.visit_quasiquoted(expr, depth);
                }
            }
            ExprKind::Quote(q) => self.visit_quasiquoted(&mut q.expr, depth),
            _ => {}
        }
    }
}

impl crate::compiler::passes::VisitorMutRefUnit for ModuleNames<'_> {
    fn visit_atom(&mut self, atom: &mut steel_parser::ast::Atom) {
        if !self.range.contains(&(atom.syn.span.start as usize)) {
            return;
        }
        let steel_parser::tokens::Datum::Identifier(name) = &mut atom.syn.ty else {
            return;
        };
        if self.locals.contains(name) {
            return;
        }
        if let Some(global) = self.globals.get(name) {
            *name = *global;
        }
    }

    fn visit_quote(&mut self, _quote: &mut steel_parser::ast::Quote) {}

    // Quoted data stays as written; in a quasiquote, only what is unquoted
    // is code
    fn visit_list(&mut self, l: &mut steel_parser::ast::List) {
        use steel_parser::ast::{CoreForm, QUASIQUOTE, QUOTE, RAW_QUOTE};
        let quote_keyword = l
            .first()
            .and_then(|head| head.atom_syntax_object())
            .is_some_and(|head| CoreForm::Quote.is(&head.ty));
        match l.first_ident() {
            _ if quote_keyword => {}
            Some(head) if *head == *QUOTE || *head == *RAW_QUOTE => {}
            Some(head) if *head == *QUASIQUOTE => {
                for expr in &mut l.args[1..] {
                    self.visit_quasiquoted(expr, 1);
                }
            }
            _ => {
                for expr in &mut l.args {
                    self.visit(expr);
                }
            }
        }
    }

    fn visit_lambda_function(&mut self, lambda: &mut steel_parser::ast::LambdaFunction) {
        for arg in &lambda.args {
            self.bind(arg);
        }
        self.visit(&mut lambda.body);
    }

    fn visit_let(&mut self, l: &mut steel_parser::ast::Let) {
        for (binder, value) in &mut l.bindings {
            self.visit(value);
            self.bind(binder);
        }
        self.visit(&mut l.body_expr);
    }

    fn visit_define(&mut self, define: &mut steel_parser::ast::Define) {
        self.bind(&define.name);
        self.visit(&mut define.body);
    }
}

// The global each function is defined as, by function id
fn function_names(
    ctx: &VmCore,
    symbols: &[crate::parser::interner::InternedString],
) -> rustc_hash::FxHashMap<u32, String> {
    let mut names = rustc_hash::FxHashMap::default();
    for (index, value) in ctx.thread.global_env.roots().iter().enumerate() {
        if let SteelVal::Closure(function) = value {
            if let Some(name) = symbols.get(index) {
                names
                    .entry(function.id)
                    .or_insert_with(|| name.resolve().to_string());
            }
        }
    }
    names
}

// Names of a function's local slots and captures, from the source text where
// its instructions read them
fn read_names(
    instructions: &[crate::core::instructions::DenseInstruction],
    spans: &[Span],
    sources: &crate::parser::parser::Sources,
) -> (
    rustc_hash::FxHashMap<usize, String>,
    rustc_hash::FxHashMap<usize, String>,
) {
    let mut locals = rustc_hash::FxHashMap::default();
    let mut captures = rustc_hash::FxHashMap::default();
    for (index, instruction) in instructions.iter().enumerate() {
        let payload = instruction.payload_size.to_usize();
        let (names, slot) = match instruction.op_code {
            OpCode::READLOCAL | OpCode::MOVEREADLOCAL | OpCode::SETLOCAL => (&mut locals, payload),
            OpCode::READLOCAL0 | OpCode::MOVEREADLOCAL0 => (&mut locals, 0),
            OpCode::READLOCAL1 | OpCode::MOVEREADLOCAL1 => (&mut locals, 1),
            OpCode::READLOCAL2 | OpCode::MOVEREADLOCAL2 => (&mut locals, 2),
            OpCode::READLOCAL3 | OpCode::MOVEREADLOCAL3 => (&mut locals, 3),
            OpCode::READCAPTURED => (&mut captures, payload),
            _ => continue,
        };
        if names.contains_key(&slot) {
            continue;
        }
        let Some(span) = spans.get(index) else {
            continue;
        };
        if let Some(name) = source_text(sources, *span).filter(|text| is_identifier(text)) {
            names.insert(slot, name.to_string());
        }
    }
    (locals, captures)
}

// A `set!` has the span of the whole form, not of its variable
fn is_identifier(text: &str) -> bool {
    !text.is_empty()
        && !text.starts_with('(')
        && !text.starts_with('[')
        && !text.chars().any(char::is_whitespace)
}

fn variables(values: &[SteelVal], names: &rustc_hash::FxHashMap<usize, String>) -> Vec<Variable> {
    values
        .iter()
        .enumerate()
        .map(|(slot, value)| Variable {
            name: names.get(&slot).cloned(),
            introduced: false,
            slot,
            value: value.clone(),
            boxed: false,
        })
        .collect()
}

// A frame's slots named from its function's debug table: each slot by the
// innermost variable bound in it at `at`
fn table_locals(
    table: &FunctionDebug,
    at: Option<usize>,
    values: &[SteelVal],
    sources: &crate::parser::parser::Sources,
) -> Vec<Variable> {
    let mut found: Vec<Variable> = values
        .iter()
        .enumerate()
        .map(|(slot, value)| {
            let local = table
                .locals
                .iter()
                .filter(|local| local.slot == slot)
                .filter(|local| at.is_none_or(|ip| local.live.contains(&ip)))
                .max_by_key(|local| local.live.start);
            match local {
                Some(local) => named(&local.binder, slot, value, sources),
                None => unnamed(slot, value),
            }
        })
        .collect();
    // A variable boxed by the compiler is bound again, in a later slot; the
    // earlier binding of the name is hidden
    for index in 0..found.len() {
        if found[index].introduced {
            continue;
        }
        let shadowed = found[index + 1..]
            .iter()
            .any(|later| !later.introduced && later.name == found[index].name);
        if shadowed {
            found[index].introduced = true;
        }
    }
    found
}

fn named(
    binder: &Binder,
    slot: usize,
    value: &SteelVal,
    sources: &crate::parser::parser::Sources,
) -> Variable {
    let (name, introduced) = display_name(binder, sources);
    let (value, boxed) = match value {
        SteelVal::HeapAllocated(boxed) if binder.boxed => (boxed.get(), true),
        value => (value.clone(), false),
    };
    Variable {
        name: Some(name),
        introduced,
        slot,
        value,
        boxed,
    }
}

fn unnamed(slot: usize, value: &SteelVal) -> Variable {
    Variable {
        name: None,
        introduced: true,
        slot,
        value: value.clone(),
        boxed: false,
    }
}

// The name of a variable as the program wrote it, or as the compiler named
// it and whether it was introduced (by a macro or the compiler) rather than
// written
fn display_name(binder: &Binder, sources: &crate::parser::parser::Sources) -> (String, bool) {
    let renamed = binder.name.resolve();
    let base = renamed.trim_start_matches('#');
    match source_text(sources, binder.span).filter(|text| is_identifier(text)) {
        Some(text) if base.starts_with(text) => (text.to_string(), false),
        _ => (demangle(base), true),
    }
}

/// A global's name for people, without its module's prefix
pub(crate) fn global_display_name(mangled: &str) -> String {
    use crate::compiler::modules::MANGLER_SEPARATOR;
    match mangled.split_once(MANGLER_SEPARATOR) {
        // A module's table of what it provides
        Some((module, "")) => format!("{} provides", module.trim_start_matches("__module-")),
        Some((_, name)) => name.to_string(),
        None => mangled.to_string(),
    }
}

// A name the compiler made, without the marks renaming added: `_____loop07`
// is `loop`. A name the program wrote with digits at its end loses them, so
// this is only for names that have no source text.
fn demangle(renamed: &str) -> String {
    let name = renamed
        .trim_start_matches('_')
        .trim_end_matches(|c: char| c.is_ascii_digit() || c == '_');
    if name.is_empty() {
        renamed.to_string()
    } else {
        name.to_string()
    }
}

fn source_text(sources: &crate::parser::parser::Sources, span: Span) -> Option<&str> {
    let text = sources.sources.get(span.source_id()?)?;
    text.get(span.start as usize..span.end as usize)
}

fn location(sources: &crate::parser::parser::Sources, span: Span) -> Option<Location> {
    let id = span.source_id()?;
    let text = sources.sources.get(id)?;
    let before = text.get(..span.start as usize)?;
    let line_start = before.rfind('\n').map_or(0, |at| at + 1);
    Some(Location {
        path: sources.get_path(&id),
        line: before.matches('\n').count() + 1,
        column: before[line_start..].chars().count() + 1,
        span,
    })
}

/// The instructions a breakpoint on `line` (counted from 1) of `path` stops
/// at: each function's id and the offsets in its body of its instructions
/// whose place starts on that line. Only code compiled while debugging is
/// known, including functions that haven't been made yet.
pub(crate) fn line_locations(
    compiler: &crate::compiler::compiler::Compiler,
    path: &std::path::Path,
    line: usize,
) -> Vec<(u32, usize)> {
    let sources = &compiler.sources;
    let Some(source) = sources.get_source_id(path) else {
        return Vec::new();
    };
    let Some(text) = sources.sources.get(source) else {
        return Vec::new();
    };
    let mut starts = text
        .char_indices()
        .filter(|(_, c)| *c == '\n')
        .map(|(at, _)| at + 1);
    let first = match line {
        0 => return Vec::new(),
        1 => 0,
        line => match starts.nth(line - 2) {
            Some(at) => at,
            None => return Vec::new(),
        },
    };
    let next = text[first..].find('\n').map_or(text.len(), |at| first + at);
    let on_line = first..next;
    let mut found: Vec<(u32, usize)> = compiler
        .debug_info
        .iter()
        .flat_map(|(id, table)| {
            table
                .steps
                .iter()
                .filter(|(_, span)| {
                    span.source_id() == Some(source) && on_line.contains(&(span.start as usize))
                })
                .map(move |(at, _)| (*id, *at))
        })
        .collect();
    found.sort_unstable();
    found
}

#[cfg(feature = "memory-profile")]
// A global function's name for people: without its module's prefix and the
// marks the compiler adds, a lifted lambda as `λ`, and a function closure
// lifting made from `f` as `f`
fn function_display_name(name: &str) -> String {
    let name = global_display_name(name);
    let name = name.trim_start_matches('#');
    if name.trim_start_matches('_').starts_with("lifted_pure_function") {
        return "λ".to_string();
    }
    let name = match name.split_once("-closure-lifting-") {
        Some((made_from, _)) => made_from,
        None => name,
    };
    demangle(name)
}

#[cfg(feature = "memory-profile")]
/// A frame of the running code, cheap to take: its function (`None` for top
/// level code) and where in it. For a memory profile's samples.
pub(crate) type RawFrame = (Option<u32>, Option<Span>);

#[cfg(feature = "memory-profile")]
/// The running code's frames, innermost first, at most `depth`: what
/// `Stop::frames` finds, without names or variables
pub(crate) fn raw_stack(ctx: &VmCore, depth: usize) -> Vec<RawFrame> {
    let frames = &ctx.thread.stack_frames;
    let in_top_frame = frames.last().is_some_and(|top| {
        core::ptr::eq(ctx.instructions.as_ptr(), top.function.body_exp.as_ptr())
    });
    let outermost = ctx.thread.native_entries.len() <= 1;
    let mut found = Vec::with_capacity(depth.min(frames.len() + 2));
    if !in_top_frame {
        found.push((None, ctx.root_spans.get(ctx.ip).copied()));
    }
    for index in (0..frames.len()).rev() {
        if found.len() >= depth {
            return found;
        }
        let function = &frames[index].function;
        let at = match frames.get(index + 1) {
            None => in_top_frame.then_some(ctx.ip),
            Some(next) => (next.ip as usize).checked_sub(1),
        };
        let span = at.and_then(|ip| {
            ctx.thread
                .function_interner
                .spans
                .get(&function.id)
                .and_then(|spans| spans.get(ip).copied())
        });
        found.push((Some(function.id), span));
    }
    if in_top_frame && outermost && found.len() < depth {
        if let Some(first) = frames.first().filter(|first| first.ip > 0) {
            let span = ctx.root_spans.get(first.ip as usize - 1).copied();
            found.push((None, span));
        }
    }
    found
}

#[cfg(feature = "memory-profile")]
/// Frames as text, `name (file:line)`, for the engine running `ctx`.
/// Functions it doesn't know show by number.
pub(crate) fn describe_stacks(ctx: &VmCore, stacks: &[&[RawFrame]]) -> Vec<Vec<String>> {
    let compiler = ctx.thread.compiler.read();
    let sources = &compiler.sources;
    let names = function_names(ctx, compiler.symbol_map.values());
    let mut lines: FxHashMap<Span, String> = FxHashMap::default();
    let mut describe = |(function, span): &RawFrame| {
        let name = match function {
            None => "top level".to_string(),
            Some(id) => compiler
                .debug_info
                .get(id)
                .and_then(|table| table.name.as_ref())
                .map(|binder| display_name(binder, sources).0)
                .or_else(|| names.get(id).map(|name| function_display_name(name)))
                .unwrap_or_else(|| format!("#<function {id}>")),
        };
        let place = span.and_then(|span| {
            lines
                .entry(span)
                .or_insert_with(|| {
                    location(sources, span).map_or_else(String::new, |at| {
                        let file = at
                            .path
                            .as_ref()
                            .and_then(|p| p.file_name())
                            .map_or_else(|| "?".to_string(), |f| f.to_string_lossy().into_owned());
                        format!("{file}:{}", at.line)
                    })
                })
                .clone()
                .into()
        });
        match place {
            Some(place) if !place.is_empty() => format!("{name} ({place})"),
            _ => name,
        }
    };
    stacks
        .iter()
        .map(|stack| stack.iter().map(&mut describe).collect())
        .collect()
}
