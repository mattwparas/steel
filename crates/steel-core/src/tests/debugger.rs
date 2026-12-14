use std::sync::{Arc, Mutex};

use crate::rvals::{Result, SteelVal};
use crate::steel_vm::debugger::{ErrorStops, Frame, PostMortem, Resume, StopReason};
use crate::steel_vm::engine::Engine;
use crate::steel_vm::runtime_fn::{RegisterRuntimeFn, Runtime};

// An engine that keeps what each stop showed
fn stopping(stops: ErrorStops, debugging: bool) -> (Engine, Arc<Mutex<Vec<PostMortem>>>) {
    let mut engine = Engine::new();
    engine.set_debugging(debugging);
    let kept = Arc::new(Mutex::new(Vec::new()));
    let into = kept.clone();
    engine.on_stop(stops, move |stop| {
        into.lock().unwrap().push(stop.post_mortem());
        Resume::Continue
    });
    (engine, kept)
}

fn only_stop(kept: &Arc<Mutex<Vec<PostMortem>>>) -> PostMortem {
    let kept = kept.lock().unwrap();
    assert_eq!(kept.len(), 1, "stops: {:?}", *kept);
    kept[0].clone()
}

fn local(frame: &Frame, name: &str) -> Option<String> {
    variable(&frame.locals, name).map(|variable| variable.value.to_string())
}

fn named<'a>(stop: &'a PostMortem, function: &str) -> &'a Frame {
    stop.frames
        .iter()
        .find(|frame| frame.function.as_deref() == Some(function))
        .unwrap_or_else(|| panic!("no frame of {function}: {:#?}", stop.frames))
}

#[test]
fn an_uncaught_error_stops_with_its_frames() {
    let (mut engine, kept) = stopping(ErrorStops::Uncaught, true);
    let program = "(define (inner x)
  (car x))
(define (outer y)
  (let ([z (+ y 1)])
    (+ 1 (inner z))))
(outer 41)";
    assert!(engine.compile_and_run_raw_program(program).is_err());

    let stop = only_stop(&kept);
    let error = stop.error.as_ref().unwrap();
    assert!(error.to_string().contains("car"), "{error}");
    let names: Vec<_> = stop.frames.iter().map(|f| f.function.clone()).collect();
    assert_eq!(
        names,
        [Some("inner".to_string()), Some("outer".to_string()), None]
    );

    let inner = &stop.frames[0];
    assert_eq!(local(inner, "x").as_deref(), Some("42"));
    assert_eq!(inner.location.as_ref().map(|at| at.line), Some(2));

    let outer = &stop.frames[1];
    assert_eq!(local(outer, "y").as_deref(), Some("41"));
    assert_eq!(local(outer, "z").as_deref(), Some("42"));
    assert_eq!(outer.location.as_ref().map(|at| at.line), Some(5));

    let top = &stop.frames[2];
    assert!(top.top_level);
    assert_eq!(top.location.as_ref().map(|at| at.line), Some(6));
}

#[test]
fn a_caught_error_stops_only_when_asked() {
    let program = "(define (bad x) (car x))
(with-handler (lambda (e) 'handled) (bad 1))";

    let (mut engine, kept) = stopping(ErrorStops::Uncaught, true);
    engine.compile_and_run_raw_program(program).unwrap();
    assert!(kept.lock().unwrap().is_empty());

    let (mut engine, kept) = stopping(ErrorStops::All, true);
    let caught = Arc::new(Mutex::new(Vec::new()));
    let into = caught.clone();
    engine.on_stop(ErrorStops::All, move |stop| {
        into.lock().unwrap().push(stop.caught());
        Resume::Continue
    });
    engine.compile_and_run_raw_program(program).unwrap();
    assert_eq!(*caught.lock().unwrap(), [true]);
    drop(kept);
}

#[test]
fn an_error_stops_once_however_many_runs_it_leaves() {
    let (mut engine, kept) = stopping(ErrorStops::Uncaught, true);
    engine.register_fn_with_runtime(
        "host-call",
        |runtime: &mut Runtime, f: SteelVal| -> Result<SteelVal> { runtime.call_function(&f, []) },
    );
    let program = "(define (fails n) (car n))
(define (calls-back m) (+ 1 (host-call (lambda () (fails m)))))
(calls-back 7)";
    assert!(engine.compile_and_run_raw_program(program).is_err());

    let stop = only_stop(&kept);
    let fails = named(&stop, "fails");
    assert_eq!(local(fails, "n").as_deref(), Some("7"));
    assert_eq!(fails.location.as_ref().map(|at| at.line), Some(1));
    // Further out than the run the builtin started, only the functions
    assert!(stop
        .frames
        .iter()
        .any(|frame| frame.function.as_deref() == Some("calls-back")));
}

#[test]
fn compiled_functions_run_in_the_interpreter_while_debugging() {
    let (mut engine, kept) = stopping(ErrorStops::Uncaught, false);
    // Compiled as for a debugger, and to native code too
    engine.virtual_machine.compiler.write().debug = true;
    engine
        .compile_and_run_raw_program(
            "(define (compiled x) (let ([y (car x)]) (+ y 1)))
             (compiled (list 1))
             (#%jit-drain)",
        )
        .unwrap_or_else(|e| panic!("{e}"));
    engine.set_debugging(true);
    assert!(engine.compile_and_run_raw_program("(compiled 5)").is_err());

    let stop = only_stop(&kept);
    let compiled = named(&stop, "compiled");
    assert_eq!(local(compiled, "x").as_deref(), Some("5"));
    assert_eq!(compiled.location.as_ref().map(|at| at.line), Some(1));
    // It had been switched over to native code
    #[cfg(feature = "jit2")]
    if crate::config::config().jit {
        assert!(!engine.virtual_machine.debug_bodies.is_empty());
    }
}

#[test]
fn debugging_keeps_variables_and_frames_that_optimising_removes() {
    let program = "(define (callee x) (car x))
(define (caller y) (+ 1 (callee y)))
(define (moved a) (let ([b (+ a 1)]) (car b)))
(define (both) (+ (caller 5) (moved 4)))";

    let (mut engine, kept) = stopping(ErrorStops::Uncaught, true);
    engine.compile_and_run_raw_program(program).unwrap();
    assert!(engine.compile_and_run_raw_program("(caller 5)").is_err());
    assert!(engine.compile_and_run_raw_program("(moved 4)").is_err());
    let kept = kept.lock().unwrap();
    assert_eq!(kept.len(), 2);

    // Not inlined into its caller
    let callee = named(&kept[0], "callee");
    assert_eq!(local(callee, "x").as_deref(), Some("5"));
    assert_eq!(local(named(&kept[0], "caller"), "y").as_deref(), Some("5"));

    // Not moved out of its slot at its last use
    let moved = named(&kept[1], "moved");
    assert_eq!(local(moved, "a").as_deref(), Some("4"));
    assert_eq!(local(moved, "b").as_deref(), Some("5"));
}

#[test]
fn without_a_hook_nothing_changes() {
    let mut engine = Engine::new();
    engine.set_debugging(true);
    let error = engine
        .compile_and_run_raw_program("(define (f x) (car x)) (f 1)")
        .unwrap_err();
    assert!(error.to_string().contains("car"));
    engine.on_stop(ErrorStops::All, |_| panic!("removed"));
    engine.remove_stop_hook();
    assert!(engine.compile_and_run_raw_program("(f 2)").is_err());
}

#[cfg(feature = "memory-limits")]
#[test]
fn running_out_of_memory_stops_and_the_hook_can_look() {
    let (mut engine, kept) = stopping(ErrorStops::Uncaught, true);
    engine.set_memory_limit(Some(32 << 20)).unwrap();
    let result = engine.compile_and_run_raw_program(
        "(define (grow acc n) (grow (cons n acc) (+ n 1))) (grow '() 0)",
    );
    assert!(result.is_err());
    let stop = only_stop(&kept);
    assert_eq!(
        stop.error.as_ref().unwrap().kind(),
        crate::rerrs::ErrorKind::MemoryLimit
    );
    let grow = named(&stop, "grow");
    assert!(local(grow, "n").is_some());
}

// Where the spans of code that macros wrote point. Run with
// `--run-ignored only --no-capture`.
#[test]
#[ignore]
fn macro_span_probe() {
    let program = r#"(define-syntax swap!
  (syntax-rules ()
    [(_ a b) (let ([tmp a]) (set! a b) (set! b tmp))]))
(define (probe x y)
  (when (> x 0)
    (displayln "positive"))
  (unless (< y 0)
    (displayln "not negative"))
  (define z
    (cond [(= x 1) 'one]
          [(and (> x 1) (< x 5)) 'few]
          [else (or y 'many)]))
  (let* ([a 1]
         [b (+ a x)])
    (swap! a b)
    (case b
      [(1 2) (list a b)]
      [else (let loop ([i 0])
              (if (< i 3)
                  (loop (+ i 1))
                  `(,i ,z)))])))
(probe 2 3)
"#;
    let mut engine = Engine::new();
    engine.set_debugging(true);
    let raw = engine.emit_raw_program_no_path(program).unwrap();
    let compiler = engine.virtual_machine.compiler.read();
    for (form, instructions) in raw.instructions.iter().enumerate() {
        eprintln!("=== form {form}");
        for (i, instruction) in instructions.iter().enumerate() {
            let span = instruction.contents.as_ref().map(|x| match x {
                crate::core::labels::Expr::Atom(a) => a.span,
                crate::core::labels::Expr::List(l) => crate::parser::span_visitor::get_span(l),
            });
            let text = span
                .and_then(|span| {
                    let id = span.source_id()?;
                    let source = compiler.sources.sources.get(id)?;
                    let line = source[..span.start as usize].matches('\n').count() + 1;
                    let text: String = source
                        .get(span.start as usize..span.end as usize)?
                        .chars()
                        .take(40)
                        .collect();
                    let ours = source.contains("define (probe x y)");
                    Some(format!(
                        "{}{line}: {}",
                        if ours { "" } else { "OTHER SOURCE " },
                        text.replace('\n', " ")
                    ))
                })
                .unwrap_or_else(|| "-".to_string());
            eprintln!(
                "{i:4} {:?} {}  | {text}",
                instruction.op_code, instruction.payload_size
            );
        }
    }
}

fn variable<'a>(
    variables: &'a [crate::steel_vm::debugger::Variable],
    name: &str,
) -> Option<&'a crate::steel_vm::debugger::Variable> {
    variables
        .iter()
        .find(|variable| variable.name.as_deref() == Some(name) && !variable.introduced)
}

#[test]
fn debug_tables_name_what_the_code_never_reads() {
    let (mut engine, kept) = stopping(ErrorStops::Uncaught, true);
    let program = "(define (f used unused) (car used))
(f 1 2)";
    assert!(engine.compile_and_run_raw_program(program).is_err());
    let stop = only_stop(&kept);
    let f = named(&stop, "f");
    assert_eq!(local(f, "used").as_deref(), Some("1"));
    assert_eq!(local(f, "unused").as_deref(), Some("2"));
}

#[test]
fn boxed_variables_show_their_values() {
    let (mut engine, kept) = stopping(ErrorStops::Uncaught, true);
    let program = "(define-syntax swap!
  (syntax-rules ()
    [(_ a b) (let ([tmp a]) (set! a b) (set! b tmp))]))
(define (process items)
  (let* ([first (car items)]
         [second (cadr items)])
    (swap! first second)
    (+ 1 (vector-ref first 0))))
(process (list 1 2))";
    assert!(engine.compile_and_run_raw_program(program).is_err());
    let stop = only_stop(&kept);
    let process = named(&stop, "process");
    assert_eq!(local(process, "first").as_deref(), Some("2"));
    assert_eq!(local(process, "second").as_deref(), Some("1"));
    // The bindings boxed again are hidden, and the macro's are out of scope
    let shown: Vec<_> = process
        .locals
        .iter()
        .filter(|variable| !variable.introduced)
        .filter_map(|variable| variable.name.clone())
        .collect();
    assert_eq!(shown, ["items", "first", "second"]);
}

#[test]
fn functions_are_named_where_they_are_bound() {
    let (mut engine, kept) = stopping(ErrorStops::All, true);
    let program = "(define (count-down n)
  (let loop ([i n])
    (if (= i 0) (car i) (loop (- i 1)))))
(define (use-helper)
  (let ([helper (lambda (q) (car q))])
    (+ 1 (helper 5))))
(with-handler (lambda (e) 'caught) (count-down 2))
(with-handler (lambda (e) 'caught) (use-helper))";
    engine.compile_and_run_raw_program(program).unwrap();
    let kept = kept.lock().unwrap();
    assert_eq!(kept.len(), 2);
    let looping = named(&kept[0], "loop");
    assert_eq!(local(looping, "i").as_deref(), Some("0"));
    assert_eq!(local(named(&kept[1], "helper"), "q").as_deref(), Some("5"));
}

#[test]
fn what_macros_introduce_is_marked() {
    let (mut engine, kept) = stopping(ErrorStops::Uncaught, true);
    let program = "(define (h y)
  (let ([w y])
    (or (pair? w) (car w))))
(h 3)";
    assert!(engine.compile_and_run_raw_program(program).is_err());
    let stop = only_stop(&kept);
    let h = named(&stop, "h");
    assert_eq!(local(h, "w").as_deref(), Some("3"));
    // `or`'s variable for `(pair? w)`
    assert!(h
        .locals
        .iter()
        .any(|variable| variable.introduced && variable.value.to_string() == "#false"));
}

#[test]
fn captures_are_named() {
    let (mut engine, kept) = stopping(ErrorStops::Uncaught, true);
    let program = "(define (outer a)
  (lambda (b) (+ b (car a))))
((outer 5) 1)";
    assert!(engine.compile_and_run_raw_program(program).is_err());
    let stop = only_stop(&kept);
    let inner = &stop.frames[0];
    assert_eq!(local(inner, "b").as_deref(), Some("1"));
    let a = variable(&inner.captures, "a").expect("a is captured");
    assert_eq!(a.value.to_string(), "5");
}

#[test]
fn the_line_map_knows_code_that_has_not_run() {
    let mut engine = Engine::new();
    engine.set_debugging(true);
    let path = std::path::PathBuf::from("line-map-probe.scm");
    let program = "(define (later x)
  ;; a comment
  (let ([y (+ x 1)])
    (* y 2)))
(define (other) 1)";
    engine
        .compile_and_run_raw_program_with_path(program, path.clone())
        .unwrap();
    let compiler = engine.virtual_machine.compiler.read();
    let on = |line| crate::steel_vm::debugger::line_locations(&compiler, &path, line);
    // `later` has never been called
    let third = on(3);
    assert!(!third.is_empty());
    let fourth = on(4);
    assert!(!fourth.is_empty());
    assert!(fourth
        .iter()
        .all(|(id, _)| third.iter().any(|(other, _)| other == id)));
    assert!(on(2).is_empty());
    assert!(on(9).is_empty());
    assert_ne!(on(5).first().map(|x| x.0), third.first().map(|x| x.0));
}

// Where a stop was: why, the innermost frame's function and line, and its
// variables by name
#[derive(Debug, Clone, PartialEq)]
struct Seen {
    reason: StopReason,
    function: Option<String>,
    line: Option<usize>,
    locals: Vec<(String, String)>,
}

// An engine whose hook records each stop and answers with `answers` in
// turn, then with `Continue`
fn scripted(answers: &[Resume]) -> (Engine, Arc<Mutex<Vec<Seen>>>) {
    let mut engine = Engine::new();
    engine.set_debugging(true);
    let seen = Arc::new(Mutex::new(Vec::new()));
    let into = seen.clone();
    let mut answers: std::collections::VecDeque<Resume> = answers.iter().cloned().collect();
    engine.on_stop(ErrorStops::Uncaught, move |stop| {
        let frame = &stop.frames()[0];
        into.lock().unwrap().push(Seen {
            reason: stop.reason(),
            function: frame.function.clone(),
            line: frame.location.as_ref().map(|at| at.line),
            locals: frame
                .locals
                .iter()
                .filter(|variable| !variable.introduced)
                .filter_map(|variable| Some((variable.name.clone()?, variable.value.to_string())))
                .collect(),
        });
        answers.pop_front().unwrap_or(Resume::Continue)
    });
    (engine, seen)
}

fn lines(seen: &Arc<Mutex<Vec<Seen>>>) -> Vec<(StopReason, Option<usize>)> {
    seen.lock()
        .unwrap()
        .iter()
        .map(|seen| (seen.reason, seen.line))
        .collect()
}

const STEPS: &str = "(define (helper n)
  (let ([doubled (* n 2)])
    (+ doubled 1)))
(define (main x)
  (let ([a (helper x)])
    (when (> a 0)
      (list a))
    (+ a (helper a))))
(main 3)
";

fn run_file(engine: &mut Engine, name: &str, program: &str) -> SteelVal {
    engine
        .compile_and_run_raw_program_with_path(program.to_string(), std::path::PathBuf::from(name))
        .unwrap_or_else(|e| panic!("{e}"))
        .pop()
        .unwrap_or(SteelVal::Void)
}

#[test]
fn a_breakpoint_stops_where_it_is_set_before_the_file_is_loaded() {
    let (mut engine, seen) = scripted(&[]);
    engine.set_breakpoint("steps.scm", 3);
    assert_eq!(run_file(&mut engine, "steps.scm", STEPS).to_string(), "22");
    let seen = seen.lock().unwrap();
    // `helper` is called twice
    assert_eq!(seen.len(), 2, "{seen:?}");
    assert!(seen
        .iter()
        .all(|seen| seen.reason == StopReason::Breakpoint));
    assert_eq!(seen[0].function.as_deref(), Some("helper"));
    assert_eq!(seen[0].line, Some(3));
    assert!(seen[0]
        .locals
        .contains(&("doubled".to_string(), "6".to_string())));
    assert!(seen[1].locals.contains(&("n".to_string(), "7".to_string())));
}

#[test]
fn step_over_goes_line_by_line_in_the_function() {
    let (mut engine, seen) = scripted(&vec![Resume::StepOver; 4]);
    engine.set_breakpoint("steps.scm", 5);
    run_file(&mut engine, "steps.scm", STEPS);
    let lines = lines(&seen);
    assert_eq!(lines[0], (StopReason::Breakpoint, Some(5)));
    // Over the calls of `helper`, and not back to `when` after its body
    let stepped: Vec<_> = lines[1..4].iter().map(|x| x.1).collect();
    assert_eq!(stepped, [Some(6), Some(7), Some(8)], "{lines:?}");
    assert!(lines[1..].iter().all(|x| x.0 == StopReason::Step));
}

#[test]
fn step_in_enters_the_call_and_step_out_leaves_it() {
    let (mut engine, seen) = scripted(&[Resume::StepIn, Resume::StepOut]);
    engine.set_breakpoint("steps.scm", 5);
    run_file(&mut engine, "steps.scm", STEPS);
    let seen = seen.lock().unwrap();
    assert_eq!(seen.len(), 3, "{seen:?}");
    assert_eq!(
        (seen[1].function.as_deref(), seen[1].line),
        (Some("helper"), Some(2))
    );
    // The rest of line 5 has no place of its own once `helper` returns
    assert_eq!(
        (seen[2].function.as_deref(), seen[2].line),
        (Some("main"), Some(6))
    );
}

#[test]
fn a_breakpoint_in_a_loop_stops_each_time_round() {
    let (mut engine, seen) = scripted(&[]);
    engine.set_breakpoint("loop.scm", 5);
    let program = "(define (count-to n)
  (let loop ([i 0] [acc '()])
    (if (= i n)
        acc
        (loop (+ i 1) (cons i acc)))))
(count-to 3)
";
    run_file(&mut engine, "loop.scm", program);
    let seen = seen.lock().unwrap();
    let rounds: Vec<_> = seen
        .iter()
        .map(|seen| seen.locals.iter().find(|x| x.0 == "i").map(|x| x.1.clone()))
        .collect();
    assert_eq!(
        rounds,
        [
            Some("0".to_string()),
            Some("1".to_string()),
            Some("2".to_string())
        ]
    );
}

#[test]
fn stopping_at_the_next_line_and_stepping_through() {
    let (mut engine, seen) = scripted(&vec![Resume::StepIn; 4]);
    engine.stop_at_next_line();
    run_file(&mut engine, "steps.scm", STEPS);
    let lines = lines(&seen);
    // The definitions, the call, then into `main` and `helper`
    let first: Vec<_> = lines.iter().take(5).copied().collect();
    assert_eq!(
        first,
        [1, 4, 9, 5, 2].map(|line| (StopReason::Step, Some(line))),
        "{lines:?}"
    );
}

#[test]
fn breakpoints_set_from_the_hook_and_removed() {
    let mut engine = Engine::new();
    engine.set_debugging(true);
    let seen = Arc::new(Mutex::new(Vec::new()));
    let into = seen.clone();
    engine.on_stop(ErrorStops::Uncaught, move |stop| {
        let line = stop.frames()[0].location.as_ref().map(|at| at.line);
        let mut seen = into.lock().unwrap();
        seen.push(line);
        if seen.len() == 1 {
            // Stop in `helper` instead, once
            for breakpoint in stop.breakpoints() {
                stop.remove_breakpoint(breakpoint.id);
            }
            assert!(stop.places_on_line("steps.scm", 3) > 0);
            assert_eq!(stop.places_on_line("steps.scm", 9), 0);
            stop.set_breakpoint("steps.scm", 3);
        }
        Resume::Continue
    });
    engine.set_breakpoint("steps.scm", 5);
    run_file(&mut engine, "steps.scm", STEPS);
    assert_eq!(*seen.lock().unwrap(), [Some(5), Some(3), Some(3)]);
}

#[test]
fn breakpoints_stop_only_threads_that_are_debugging() {
    let (mut engine, seen) = scripted(&[]);
    engine.set_debugging(false);
    engine.set_breakpoint("steps.scm", 3);
    run_file(&mut engine, "steps.scm", STEPS);
    assert!(seen.lock().unwrap().is_empty());
    assert!(!engine.breakpoints().is_empty());
}

#[test]
fn a_spawned_thread_stops_at_a_breakpoint() {
    let (mut engine, seen) = scripted(&[]);
    engine.set_breakpoint("threads.scm", 2);
    let program = "(define (work n)
  (* n 10))
(thread-join! (spawn-native-thread (lambda () (work 4))))
";
    run_file(&mut engine, "threads.scm", program);
    let seen = seen.lock().unwrap();
    assert_eq!(seen.len(), 1, "{seen:?}");
    assert_eq!(seen[0].function.as_deref(), Some("work"));
    assert!(seen[0].locals.contains(&("n".to_string(), "4".to_string())));
}

// An engine whose hook runs `each` at every stop, with how many stops came
// before, and answers what it returns
fn with_hook(
    mut each: impl FnMut(usize, &mut crate::steel_vm::debugger::Stop) -> Resume + Send + 'static,
) -> Engine {
    let mut engine = Engine::new();
    engine.set_debugging(true);
    let mut count = 0;
    engine.on_stop(ErrorStops::Uncaught, move |stop| {
        let answer = each(count, stop);
        count += 1;
        answer
    });
    engine
}

fn shown(value: crate::rvals::Result<SteelVal>) -> String {
    match value {
        Ok(value) => value.to_string(),
        Err(e) => format!("error: {e}"),
    }
}

#[test]
fn code_evaluates_in_a_frame() {
    let seen = Arc::new(Mutex::new(Vec::new()));
    let into = seen.clone();
    let mut engine = with_hook(move |count, stop| {
        if count == 0 {
            let mut seen = into.lock().unwrap();
            // The frame's variables
            seen.push(shown(stop.eval(0, "(+ doubled n)")));
            // Functions run while stopped, and top level names
            seen.push(shown(stop.eval(0, "(helper 10)")));
            // Errors come back, and don't stop again
            seen.push(shown(stop.eval(0, "(car n)")));
            // Nor do breakpoints in what it runs (`helper` has one)
            seen.push(shown(stop.eval(0, "(helper 1)")));
            // Several forms, the last one's value
            seen.push(shown(stop.eval(0, "(define (twice x) (* 2 x)) (twice n)")));
        }
        Resume::Continue
    });
    engine.set_breakpoint("steps.scm", 3);
    assert_eq!(run_file(&mut engine, "steps.scm", STEPS).to_string(), "22");
    let seen = seen.lock().unwrap();
    assert_eq!(seen[0], "9");
    assert_eq!(seen[1], "21");
    assert!(seen[2].starts_with("error:"), "{}", seen[2]);
    assert_eq!(seen[3], "3");
    assert_eq!(seen[4], "6");
}

#[test]
fn set_bang_in_evaluated_code_changes_the_frame() {
    let mut engine = with_hook(|count, stop| {
        if count == 0 {
            // `set!` gives the value it replaced
            assert_eq!(shown(stop.eval(0, "(set! doubled 100)")), "6");
        }
        Resume::Continue
    });
    engine.set_breakpoint("steps.scm", 3);
    // helper 3 gives 101, then helper 101 gives 203
    assert_eq!(run_file(&mut engine, "steps.scm", STEPS).to_string(), "304");
}

#[test]
fn set_local_changes_slots_and_boxes() {
    let mut engine = with_hook(|_, stop| {
        stop.set_local(0, "first", SteelVal::IntV(40)).unwrap();
        stop.set_local(0, "items", SteelVal::IntV(2)).unwrap();
        assert!(stop.set_local(0, "nothing", SteelVal::IntV(0)).is_err());
        Resume::Continue
    });
    engine.set_breakpoint("boxes.scm", 8);
    let program = "(define-syntax swap!
  (syntax-rules ()
    [(_ a b) (let ([tmp a]) (set! a b) (set! b tmp))]))
(define (process items)
  (let* ([first (car items)]
         [second (cadr items)])
    (swap! first second)
    (+ first items)))
(process (list 1 2))
";
    assert_eq!(
        run_file(&mut engine, "boxes.scm", program).to_string(),
        "42"
    );
}

#[test]
fn a_frame_returns_a_value_at_an_error() {
    let mut engine = with_hook(|_, stop| {
        assert_eq!(stop.reason(), StopReason::Error);
        stop.return_from(0, SteelVal::IntV(41)).unwrap()
    });
    let program = "(define (risky n) (car n))
(define (safe n) (+ 1 (risky n)))
(safe 5)
";
    assert_eq!(
        run_file(&mut engine, "returns.scm", program).to_string(),
        "42"
    );
}

#[test]
fn a_frame_returns_a_value_at_a_breakpoint() {
    let mut engine = with_hook(|count, stop| {
        if count == 0 {
            // `helper` returns 10 to `main` instead of 7
            return stop.return_from(0, SteelVal::IntV(10)).unwrap();
        }
        Resume::Continue
    });
    engine.set_breakpoint("steps.scm", 3);
    assert_eq!(run_file(&mut engine, "steps.scm", STEPS).to_string(), "31");
}

#[test]
fn a_frame_runs_again_with_a_fixed_argument() {
    let lines = Arc::new(Mutex::new(Vec::new()));
    let into = lines.clone();
    let mut engine = with_hook(move |count, stop| {
        into.lock()
            .unwrap()
            .push(stop.frames()[0].location.as_ref().map(|at| at.line));
        if count == 0 {
            assert_eq!(stop.reason(), StopReason::Error);
            let fixed = stop.eval(0, "(list 7)").unwrap();
            stop.set_local(0, "x", fixed).unwrap();
            return stop.retry(0).unwrap();
        }
        // Stopped at the start of the function run again
        assert_eq!(stop.reason(), StopReason::Step);
        Resume::Continue
    });
    let program = "(define (f x)
  (let ([y (car x)])
    (+ y 1)))
(define (g) (* 2 (f 5)))
(g)
";
    assert_eq!(
        run_file(&mut engine, "retry.scm", program).to_string(),
        "16"
    );
    assert_eq!(*lines.lock().unwrap(), [Some(2), Some(2)]);
}

#[test]
fn restarts_are_refused_across_rust_code() {
    let answers = Arc::new(Mutex::new(Vec::new()));
    let into = answers.clone();
    let mut engine = with_hook(move |_, stop| {
        let frames = stop.frames();
        let outer = frames
            .iter()
            .position(|frame| frame.function.as_deref() == Some("calls-back"))
            .unwrap();
        let mut answers = into.lock().unwrap();
        answers.push(stop.return_from(outer, SteelVal::IntV(0)).is_err());
        answers.push(stop.retry(frames.len() - 1).is_err());
        answers.push(stop.return_from(0, SteelVal::IntV(0)).is_ok());
        Resume::Continue
    });
    engine.register_fn_with_runtime(
        "host-call",
        |runtime: &mut Runtime, f: SteelVal| -> Result<SteelVal> { runtime.call_function(&f, []) },
    );
    let program = "(define (fails n) (car n))
(define (calls-back m) (+ 1 (host-call (lambda () (+ 1 (fails m))))))
(calls-back 7)
";
    assert!(engine
        .compile_and_run_raw_program_with_path(program.to_string(), "rust.scm".into())
        .is_err());
    assert_eq!(*answers.lock().unwrap(), [true, true, true]);
}

#[test]
fn code_evaluates_with_a_modules_names() {
    let seen = Arc::new(Mutex::new(Vec::new()));
    let into = seen.clone();
    let mut engine = with_hook(move |_, stop| {
        let mut seen = into.lock().unwrap();
        seen.push(shown(stop.eval(0, "secret")));
        seen.push(shown(stop.eval(0, "(lib-double n)")));
        seen.push(shown(stop.eval(0, "(let ([secret 1]) secret)")));
        seen.push(shown(stop.eval(0, "(quote secret)")));
        seen.push(shown(stop.eval(0, "`(secret ,secret)")));
        Resume::Continue
    });
    engine.register_steel_module(
        "debugger-lib".to_owned(),
        "(provide lib-double) (define (lib-double x) (* 2 x))".to_owned(),
    );
    engine.register_steel_module(
        "debugger-module".to_owned(),
        "(require \"debugger-lib\")
(provide use-it)
(define secret 42)
(define (use-it n) (+ (lib-double n) (car n)))"
            .to_owned(),
    );
    assert!(engine
        .compile_and_run_raw_program(r#"(require "debugger-module") (use-it 5)"#)
        .is_err());
    let seen = seen.lock().unwrap();
    assert_eq!(*seen, ["42", "10", "1", "secret", "(secret 42)"]);
}
