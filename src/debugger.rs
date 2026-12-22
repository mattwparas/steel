//! `steel debug FILE`: runs a file with debugging on, stopping it with a
//! prompt for looking at its frames and variables at breakpoints, after
//! steps, and when it raises an error (STEEL-DEBUGGER.md)

use std::collections::HashMap;
use std::io::{BufRead, Write};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicBool, Ordering};

use steel::steel_vm::debugger::{ErrorStops, Frame, Resume, Stop, StopReason, Variable};
use steel::steel_vm::engine::Engine;

const HELP: &str = "\
Commands:
  bt, where             list the frames
  f N, frame N          look at frame N
  up, u / down, d       look at the frame further out / further in
  l, locals [all]       the frame's variables (all: also ones macros or the
                        compiler made, hidden ones, and unnamed slots)
  captures              what the frame's function captured
  p EXPR, print EXPR    evaluate code in the frame: its variables, its
                        module's names; `(set! NAME EXPR)` changes the frame
  return EXPR           return a value from the frame and go on
  retry                 run the frame's function again from its start
  list                  the source around the frame's position
  s, step               go on to the next line, into calls
  n, next               go on to the next line of this function
  finish, out           go on until this function returns
  b, break [FILE:]LINE  set a breakpoint (FILE: the frame's file)
  breaks                list the breakpoints
  delete N              remove breakpoint N
  heap                  what is reachable, by kind and by root, and what
                        keeps the most alive
  heap tables           what the engine's tables hold outside the heap
  heap save FILE        write a snapshot for Chrome DevTools (Memory tab,
                        Load), FILE.heapsnapshot
  why EXPR              what keeps a value alive: each thing that refers to
                        it and how the roots reach that, and how much goes
                        with it
  c, continue           go on until a breakpoint or an error
  q, quit               end the program
  h, help               this
";

// Returns from the command loop with the answer, if there is one
macro_rules! return_if {
    ($answer:expr) => {
        if let Some(answer) = $answer {
            return answer;
        }
    };
}

// Whether the help hint was shown
static HINTED: AtomicBool = AtomicBool::new(false);

// The longest a value is shown
const SHOWN: usize = 400;

/// Runs `path` on `vm`, stopping at `breaks` (`[FILE:]LINE`, the file
/// `path` when left out), at the first line with `first`, and on errors no
/// handler catches, or on every error with `all`
pub(crate) fn run(
    mut vm: Engine,
    path: PathBuf,
    all: bool,
    breaks: Vec<String>,
    first: bool,
) -> Result<(), Box<dyn std::error::Error>> {
    let contents = std::fs::read_to_string(&path)?;
    vm.set_debugging(true);
    let stops = if all {
        ErrorStops::All
    } else {
        ErrorStops::Uncaught
    };
    for spec in &breaks {
        let Some((file, line)) = breakpoint_spec(spec, &path) else {
            return Err(format!("not a breakpoint: `{spec}` (give [FILE:]LINE)").into());
        };
        vm.set_breakpoint(file, line);
    }
    if first {
        vm.stop_at_next_line();
    }
    let main = path.clone();
    vm.on_stop(stops, move |stop| Session::new(stop, &main).run());
    if let Err(e) = vm.compile_and_run_raw_program_with_path(contents, path) {
        vm.raise_error(e);
        std::process::exit(1);
    }
    Ok(())
}

// `[FILE:]LINE`, the file `default` when left out
fn breakpoint_spec(spec: &str, default: &Path) -> Option<(PathBuf, usize)> {
    match spec.rsplit_once(':') {
        Some((file, line)) => Some((PathBuf::from(file), line.parse().ok()?)),
        None => Some((default.to_path_buf(), spec.parse().ok()?)),
    }
}

struct Session<'a, 'b, 'c> {
    stop: &'a mut Stop<'b, 'c>,
    frames: Vec<Frame>,
    current: usize,
    // The file run, for breakpoints given by line alone where the frame has
    // no file
    main: &'a Path,
    // Source files read so far, by path
    sources: HashMap<PathBuf, Option<Vec<String>>>,
}

impl<'a, 'b, 'c> Session<'a, 'b, 'c> {
    fn new(stop: &'a mut Stop<'b, 'c>, main: &'a Path) -> Self {
        let frames = stop.frames();
        Self {
            stop,
            frames,
            current: 0,
            main,
            sources: HashMap::new(),
        }
    }

    fn run(mut self) -> Resume {
        match (self.stop.reason(), self.stop.error()) {
            (StopReason::Error, Some(error)) => {
                eprintln!();
                eprintln!("stopped: {error}");
                if self.stop.caught() {
                    eprintln!("(a handler will catch it)");
                }
            }
            (StopReason::Breakpoint, _) => eprintln!("breakpoint"),
            _ => {}
        }
        if !HINTED.swap(true, Ordering::Relaxed) {
            eprintln!("type `help` for commands");
        }
        self.show_frame();

        let stdin = std::io::stdin();
        let mut line = String::new();
        loop {
            eprint!("(debug) ");
            let _ = std::io::stderr().flush();
            line.clear();
            match stdin.lock().read_line(&mut line) {
                Ok(0) | Err(_) => {
                    eprintln!();
                    return Resume::Continue;
                }
                Ok(_) => {}
            }
            // Commands that take code: the rest of the line
            let trimmed = line.trim();
            let (head, rest) = trimmed
                .split_once(char::is_whitespace)
                .map(|(head, rest)| (head, rest.trim()))
                .unwrap_or((trimmed, ""));
            if !rest.is_empty() {
                match head {
                    "p" | "print" | "e" | "eval" => {
                        self.eval(rest);
                        continue;
                    }
                    "return" => {
                        return_if!(self.return_value(rest));
                        continue;
                    }
                    "why" => {
                        self.why(rest);
                        continue;
                    }
                    _ => {}
                }
            }
            let words: Vec<&str> = line.split_whitespace().collect();
            match words.as_slice() {
                [] => {}
                ["h" | "help" | "?"] => eprint!("{HELP}"),
                ["bt" | "where" | "w" | "backtrace"] => self.backtrace(),
                ["f" | "frame", n] => match n.parse::<usize>() {
                    Ok(n) if n < self.frames.len() => {
                        self.current = n;
                        self.show_frame();
                    }
                    _ => eprintln!("no frame {n}: there are {}", self.frames.len()),
                },
                ["up" | "u"] => self.select(self.current + 1),
                ["down" | "d"] => match self.current.checked_sub(1) {
                    Some(n) => self.select(n),
                    None => eprintln!("already at the innermost frame"),
                },
                ["l" | "locals"] => self.variables(false),
                ["l" | "locals", "all"] => self.variables(true),
                ["captures"] => self.captures(),
                ["list"] => self.list(5),
                ["s" | "step"] => return_if!(self.step(Resume::StepIn)),
                ["n" | "next"] => return_if!(self.step(Resume::StepOver)),
                ["finish" | "out"] => return_if!(self.step(Resume::StepOut)),
                ["b" | "break", spec] => self.set_breakpoint(spec),
                ["breaks"] => self.list_breakpoints(),
                ["delete", n] => match n.parse() {
                    Ok(id) if self.stop.remove_breakpoint(id) => eprintln!("removed {id}"),
                    _ => eprintln!("no breakpoint {n}"),
                },
                ["retry"] => return_if!(self.retry()),
                ["heap"] => self.heap(),
                ["heap", "tables"] => self.heap_tables(),
                ["heap", "save", file] => self.heap_save(file),
                ["c" | "continue"] => return Resume::Continue,
                ["q" | "quit"] => std::process::exit(1),
                _ => eprintln!("unknown command `{}`; type `help`", line.trim()),
            }
        }
    }

    // How to go on, or None (with why) for a stop at an error
    fn step(&self, how: Resume) -> Option<Resume> {
        if self.stop.reason() == StopReason::Error {
            eprintln!("the error unwinds once this stop ends, so there is nothing to step through; `c` to go on");
            return None;
        }
        Some(how)
    }

    fn set_breakpoint(&self, spec: &str) {
        let file = self
            .frame()
            .location
            .as_ref()
            .and_then(|at| at.path.clone())
            .unwrap_or_else(|| self.main.to_path_buf());
        let Some((file, line)) = breakpoint_spec(spec, &file) else {
            eprintln!("give [FILE:]LINE");
            return;
        };
        let places = self.stop.places_on_line(&file, line);
        let id = self.stop.set_breakpoint(file.clone(), line);
        eprint!("breakpoint {id} at {}:{line}", file.display());
        if places == 0 {
            eprint!(" (no code there that has been compiled yet)");
        }
        eprintln!();
    }

    fn list_breakpoints(&self) {
        let breakpoints = self.stop.breakpoints();
        if breakpoints.is_empty() {
            eprintln!("no breakpoints");
        }
        for breakpoint in breakpoints {
            eprintln!(
                "  {}  {}:{}",
                breakpoint.id,
                breakpoint.path.display(),
                breakpoint.line
            );
        }
    }

    fn select(&mut self, n: usize) {
        if n < self.frames.len() {
            self.current = n;
            self.show_frame();
        } else {
            eprintln!("already at the outermost frame");
        }
    }

    fn frame(&self) -> &Frame {
        &self.frames[self.current]
    }

    fn backtrace(&self) {
        for (n, frame) in self.frames.iter().enumerate() {
            let marker = if n == self.current { ">" } else { " " };
            eprintln!("{marker}#{n:<3} {}", describe(frame));
        }
    }

    fn show_frame(&mut self) {
        eprintln!("#{} {}", self.current, describe(self.frame()));
        self.list(0);
    }

    fn variables(&self, all: bool) {
        let shown: Vec<&Variable> = self
            .frame()
            .locals
            .iter()
            .filter(|variable| all || (variable.name.is_some() && !variable.introduced))
            .collect();
        if shown.is_empty() {
            eprintln!("no named variables (`locals all` shows every slot)");
        }
        for variable in shown {
            eprintln!("  {}", show_variable(variable));
        }
    }

    fn captures(&self) {
        let captures = &self.frame().captures;
        if captures.is_empty() {
            eprintln!("nothing captured");
        }
        for variable in captures {
            eprintln!("  {}", show_variable(variable));
        }
    }

    // Evaluates code in the frame, and shows what it gives
    fn heap(&mut self) {
        let snapshot = self.stop.heap_snapshot();
        eprintln!(
            "{} objects, about {} reachable",
            snapshot.objects,
            bytes(snapshot.bytes)
        );
        for row in snapshot.census.iter().take(20) {
            eprintln!("  {:>10}  {:>8}  {}", bytes(row.bytes), row.count, row.kind);
        }
        if snapshot.census.len() > 20 {
            eprintln!("  ... {} more kinds", snapshot.census.len() - 20);
        }
        eprintln!("keeping the most alive:");
        for (node, retained) in snapshot.top_retainers(10) {
            let path = snapshot.path_to(node).unwrap_or_default();
            eprintln!(
                "  {:>10}  {}  via {}",
                bytes(retained),
                snapshot.kind(node),
                snapshot.describe_path(&path).join(" ▸ ")
            );
        }
        eprintln!("reached first from:");
        for row in &snapshot.roots {
            eprintln!(
                "  {:>10}  {:>8}  {} ({} roots)",
                bytes(row.bytes),
                row.objects,
                row.kind,
                row.roots
            );
        }
    }

    fn heap_save(&mut self, file: &str) {
        let snapshot = self.stop.heap_snapshot();
        let written = std::fs::File::create(file).and_then(|f| {
            let mut out = std::io::BufWriter::new(f);
            snapshot.write_heapsnapshot(&mut out)?;
            std::io::Write::flush(&mut out)
        });
        match written {
            Ok(()) => eprintln!("wrote {} objects to {file}", snapshot.objects),
            Err(e) => eprintln!("couldn't write {file}: {e}"),
        }
    }

    fn why(&mut self, code: &str) {
        let value = match self.stop.eval(self.current, code) {
            Ok(value) => value,
            Err(e) => {
                eprintln!("error: {e}");
                return;
            }
        };
        let snapshot = self.stop.heap_snapshot();
        let Some(node) = snapshot.node_of(&value) else {
            eprintln!("{} is not on the heap, or nothing reaches it", shorten(value.to_string()));
            return;
        };
        let (_, retained) = snapshot.dominators();
        // Each thing that refers to it, and how the roots reach that
        let referrers: Vec<_> = snapshot.edges.iter().filter(|e| e.to == node).collect();
        for edge in referrers.iter().take(8) {
            let mut steps = snapshot
                .path_to(edge.from)
                .map(|path| snapshot.describe_path(&path))
                .unwrap_or_default();
            steps.push(snapshot.describe_edge(edge));
            eprintln!("  {}", steps.join(" ▸ "));
        }
        if referrers.len() > 8 {
            eprintln!("  ... {} more", referrers.len() - 8);
        }
        eprintln!(
            "a {} of about {}, keeping about {} alive with it",
            snapshot.kind(node),
            bytes(snapshot.nodes[node as usize].shallow as usize),
            bytes(retained[node as usize])
        );
        drop(value);
    }

    fn heap_tables(&self) {
        for entry in self.stop.memory_report().iter().take(30) {
            eprintln!("  {:>10}  {}", bytes(entry.bytes), entry.path);
        }
    }

    fn eval(&mut self, code: &str) {
        match self.stop.eval(self.current, code) {
            Ok(value) => eprintln!("{}", shorten(value.to_string())),
            Err(e) => eprintln!("error: {e}"),
        }
        // It can have changed the frame's variables
        self.frames = self.stop.frames();
    }

    // Returns what the code gives from the frame
    fn return_value(&mut self, code: &str) -> Option<Resume> {
        let value = match self.stop.eval(self.current, code) {
            Ok(value) => value,
            Err(e) => {
                eprintln!("error: {e}");
                return None;
            }
        };
        match self.stop.return_from(self.current, value) {
            Ok(resume) => Some(resume),
            Err(e) => {
                eprintln!("can't return from this frame: {e}");
                None
            }
        }
    }

    fn retry(&self) -> Option<Resume> {
        match self.stop.retry(self.current) {
            Ok(resume) => Some(resume),
            Err(e) => {
                eprintln!("can't run this frame again: {e}");
                None
            }
        }
    }

    // The lines `around` the frame's position, and a caret under it
    fn list(&mut self, around: usize) {
        let Some(location) = self.frame().location.clone() else {
            if around > 0 {
                eprintln!("no position for this frame");
            }
            return;
        };
        let Some(path) = location.path.clone() else {
            return;
        };
        let lines = self
            .sources
            .entry(path.clone())
            .or_insert_with(|| read_lines(&path));
        let Some(lines) = lines else {
            return;
        };
        let first = location.line.saturating_sub(around).max(1);
        let last = (location.line + around).min(lines.len());
        for number in first..=last {
            let marker = if number == location.line { ">" } else { " " };
            eprintln!("{marker}{number:>5} | {}", lines[number - 1]);
            if number == location.line {
                eprintln!(
                    "       | {}^",
                    " ".repeat(location.column.saturating_sub(1))
                );
            }
        }
    }
}

fn read_lines(path: &Path) -> Option<Vec<String>> {
    std::fs::read_to_string(path)
        .ok()
        .map(|text| text.lines().map(str::to_string).collect())
}

fn describe(frame: &Frame) -> String {
    let name = if frame.top_level {
        "top level".to_string()
    } else {
        frame
            .function
            .clone()
            .unwrap_or_else(|| "(anonymous function)".to_string())
    };
    match &frame.location {
        Some(location) => {
            let path = location
                .path
                .as_ref()
                .map_or("<input>".to_string(), |path| {
                    // Relative to where steel runs, when it's below there
                    let cwd = std::env::current_dir().ok();
                    cwd.and_then(|cwd| path.strip_prefix(cwd).ok().map(Path::to_path_buf))
                        .unwrap_or_else(|| path.clone())
                        .display()
                        .to_string()
                });
            format!("{name} at {path}:{}:{}", location.line, location.column)
        }
        None => format!("{name} (position unknown)"),
    }
}

fn show_variable(variable: &Variable) -> String {
    let name = variable
        .name
        .clone()
        .unwrap_or_else(|| format!("#{}", variable.slot));
    let marker = if variable.introduced && variable.name.is_some() {
        " (introduced)"
    } else {
        ""
    };
    format!("{name}{marker} = {}", shorten(variable.value.to_string()))
}

fn shorten(mut text: String) -> String {
    if let Some((cut, _)) = text.char_indices().nth(SHOWN) {
        text.truncate(cut);
        text.push_str(" ...");
    }
    text
}

// A byte count for people
fn bytes(n: usize) -> String {
    match n {
        n if n >= 1 << 20 => format!("{:.1} MiB", n as f64 / (1 << 20) as f64),
        n if n >= 1 << 10 => format!("{:.1} KiB", n as f64 / (1 << 10) as f64),
        n => format!("{n} B"),
    }
}
