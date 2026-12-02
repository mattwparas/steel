// The first instance of each closure is kept (interned) for later ones to
// copy. It goes once nothing uses it and every body that makes it is dead.

use crate::rvals::SteelVal;
use crate::steel_vm::engine::Engine;

fn run(engine: &mut Engine, program: &str) -> SteelVal {
    engine
        .compile_and_run_raw_program(program.to_string())
        .unwrap_or_else(|e| panic!("{program}: {e}"))
        .pop()
        .unwrap_or(SteelVal::Void)
}

fn function_id(engine: &mut Engine, name: &str) -> u32 {
    match engine.extract_value(name).unwrap() {
        SteelVal::Closure(function) => function.id,
        other => panic!("{name} is {other}"),
    }
}

fn prune(engine: &mut Engine) {
    // Queued background compiles hold the functions they compile
    run(engine, "(#%jit-drain)");
    engine.virtual_machine.function_interner.prune();
}

fn is_interned(engine: &Engine, id: u32) -> bool {
    engine.virtual_machine.function_interner.is_interned(id)
}

#[test]
fn a_closure_from_a_dropped_function_goes() {
    let mut engine = Engine::new();
    run(&mut engine, "(define (make n) (lambda () n)) (define c (make 1))");
    let id = function_id(&mut engine, "c");
    assert!(is_interned(&engine, id));

    run(&mut engine, "(set! make #f) (set! c #f)");
    prune(&mut engine);
    assert!(!is_interned(&engine, id));
}

// Dropping it would only mean making it, and compiling it, again
#[test]
fn a_closure_a_live_function_makes_stays() {
    let mut engine = Engine::new();
    run(&mut engine, "(define (make n) (lambda () n)) (define c (make 1))");
    let id = function_id(&mut engine, "c");

    run(&mut engine, "(set! c #f)");
    prune(&mut engine);
    assert!(is_interned(&engine, id));
    assert_eq!(run(&mut engine, "((make 2))"), SteelVal::IntV(2));
}

#[test]
fn a_closure_in_use_stays() {
    let mut engine = Engine::new();
    run(&mut engine, "(define (make n) (lambda () n)) (define c (make 1))");
    let id = function_id(&mut engine, "c");

    run(&mut engine, "(set! make #f)");
    prune(&mut engine);
    assert!(is_interned(&engine, id));
    assert_eq!(run(&mut engine, "(c)"), SteelVal::IntV(1));
}

// One without captures is interned as the very function handed out. (An
// inner one without captures is lifted to a global of its own instead.)
#[test]
fn a_function_without_captures_goes_once_unused() {
    let mut engine = Engine::new();
    run(&mut engine, "(define (g x) (+ x 1))");
    let id = function_id(&mut engine, "g");
    assert!(is_interned(&engine, id));

    run(&mut engine, "(set! g #f)");
    prune(&mut engine);
    assert!(!is_interned(&engine, id));
}

// Programs evaluated one after another leave nothing behind
#[test]
fn evaluated_programs_leave_no_interned_functions() {
    let mut engine = Engine::new();
    run(&mut engine, "(define (run-one n) (eval `(let ([f (lambda (x) (+ x ,n))]) (f 1))))");
    run(&mut engine, "(run-one 0)");
    prune(&mut engine);
    let before = engine.virtual_machine.function_interner.interned_count();

    run(&mut engine, "(let loop ([i 0]) (when (< i 200) (run-one i) (loop (+ i 1))))");
    prune(&mut engine);
    let after = engine.virtual_machine.function_interner.interned_count();
    assert!(after <= before + 2, "{before} -> {after}");
}

