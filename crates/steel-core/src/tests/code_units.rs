// Each compile is a unit that keeps what its code depends on
// (`jit2::units`), and is freed once nothing can run its code.

use crate::rvals::SteelVal;
use crate::steel_vm::engine::Engine;

fn run(engine: &mut Engine, program: &str) -> SteelVal {
    engine
        .compile_and_run_raw_program(program.to_string())
        .unwrap_or_else(|e| panic!("{program}: {e}"))
        .pop()
        .unwrap_or(SteelVal::Void)
}

fn census(engine: &Engine) -> crate::jit2::units::UnitCensus {
    engine
        .virtual_machine
        .jit
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .unit_census()
}

fn has_unit_for(_engine: &Engine, body: usize) -> bool {
    crate::jit2::units::with_units(|units| units.has_body(body))
}

// Makes enough shadowed globals for a collection, then runs a program, which
// collects first
fn collect(engine: &mut Engine) {
    run(engine, "(#%jit-drain)");
    let mut i = 0;
    while !engine
        .virtual_machine
        .compiler
        .read()
        .symbol_map
        .free_list
        .should_collect()
    {
        let name = format!("collect-pad-{i}");
        engine.register_value(&name, SteelVal::IntV(0));
        engine.register_value(&name, SteelVal::IntV(0));
        i += 1;
    }
    run(engine, "0");
}

fn body_of(engine: &mut Engine, name: &str) -> usize {
    match engine.extract_value(name).unwrap() {
        SteelVal::Closure(function) => {
            assert!(function.super_instructions().is_some(), "{name} isn't compiled");
            crate::values::functions::body_key(&function.body_exp)
        }
        other => panic!("{name} is {other}"),
    }
}

// Loops within itself, so it can run with its global gone
const HOT: &str = "(define (hot n) (let loop ([i n] [acc 0]) (if (= i 0) acc (loop (- i 1) (+ acc 1)))))
                   (hot 2000) (hot 2000)
                   (#%jit-drain)";

#[test]
fn compiled_code_keeps_its_references_in_units() {
    let mut engine = Engine::new();
    run(
        &mut engine,
        "(define (leaf x) (+ x 1))
         (define (caller n) (if (= n 0) 0 (+ (leaf n) (caller (- n 1)))))
         (caller 2000)
         (#%jit-drain)",
    );

    let census = census(&engine);
    assert!(census.units > 0, "{census:?}");
    assert!(census.held > 0, "{census:?}");
    assert!(census.callees > 0, "{census:?}");
    assert!(census.bytes > 0, "{census:?}");
    // Every reference baked into code belongs to a unit
    assert_eq!(census.unowned, 0, "{census:?}");
}

#[test]
fn the_code_of_a_dropped_function_is_freed() {
    let mut engine = Engine::new();
    run(&mut engine, HOT);
    let body = body_of(&mut engine, "hot");
    assert!(has_unit_for(&engine, body));

    run(&mut engine, "(set! hot #f)");
    collect(&mut engine);
    assert!(!has_unit_for(&engine, body));
}

#[test]
fn a_function_the_host_holds_keeps_its_code() {
    let mut engine = Engine::new();
    run(&mut engine, HOT);
    let body = body_of(&mut engine, "hot");
    let hot = engine.extract_value("hot").unwrap();
    run(&mut engine, "(set! hot #f)");

    // Freed pages are used again after a few collections, by new code
    for round in 0..4 {
        run(
            &mut engine,
            &format!(
                "(define (other n) (if (= n 0) {round} (other (- n 1))))
                 (other 2000) (other 2000) (#%jit-drain) (set! other #f)"
            ),
        );
        collect(&mut engine);
    }

    assert!(has_unit_for(&engine, body));
    assert_eq!(
        engine.call_function_with_args(hot, vec![SteelVal::IntV(500)]).unwrap(),
        SteelVal::IntV(500)
    );
}

#[test]
fn an_eval_loop_frees_its_code() {
    let mut engine = Engine::new();
    run(&mut engine, "(#%jit-drain)");
    let program = |round: usize| {
        format!(
            "(eval '(begin
                      (define (count-{round} n) (if (= n 0) {round} (count-{round} (- n 1))))
                      (count-{round} 2000) (count-{round} 2000)))
             (#%jit-drain)
             (eval '(set! count-{round} #f))"
        )
    };
    for round in 0..50 {
        run(&mut engine, &program(round));
    }
    collect(&mut engine);
    let after_50 = census(&engine).units;
    for round in 50..250 {
        run(&mut engine, &program(round));
    }
    collect(&mut engine);
    let after_250 = census(&engine).units;
    assert!(
        after_250 < after_50 + 50,
        "units went from {after_50} to {after_250}"
    );
}

// Each engine has a jit of its own, and its code can outlive it, so it is
// freed by a later collection in any engine
#[test]
fn the_code_of_dropped_engines_is_freed() {
    let mut keep = Engine::new();
    run(&mut keep, "(#%jit-drain)");
    let before = census(&keep).units;
    for round in 0..8 {
        let mut engine = Engine::new();
        run(
            &mut engine,
            &format!("(define (f x) (+ x {round})) (map f (list 1 2 3)) (#%jit-drain)"),
        );
        drop(engine);
    }
    run(&mut keep, "(#%jit-drain)");
    assert!(census(&keep).units > before);
    collect(&mut keep);
    let after = census(&keep).units;
    // A few functions of each engine stay, which something outside it holds
    assert!(after < before + 8 * 20, "units went from {before} to {after}");
}

// Each `Engine::new` queues its stdlib for the background compiler. Once the
// engine is dropped those compiles are skipped, though the functions in the
// queue still hold each other.
#[test]
fn the_compiles_of_a_dropped_engine_are_skipped() {
    use core::sync::atomic::Ordering;
    if !crate::steel_vm::vm::jit::jit_background_enabled() {
        return;
    }
    let skipped = &crate::steel_vm::vm::jit::SKIPPED_BACKGROUND_JOBS;
    let mut keep = Engine::new();
    run(&mut keep, "(#%jit-drain)");
    let before = skipped.load(Ordering::Relaxed);
    let engine = Engine::new();
    drop(engine);
    run(&mut keep, "(#%jit-drain)");
    let after = skipped.load(Ordering::Relaxed);
    // About 320 queued, and the 170 or so that nothing calls skip anyway
    assert!(after - before > 250, "{} compiles skipped", after - before);
}

// The engine keeps the prototype of a closure that captures something by
// value. Compiled in the background, the queue holds the only handle to the
// copy it compiles, and that compile is not skipped for having no other
// holder: a closure made once it is done has the compiled code.
#[test]
fn a_closure_that_captures_is_compiled() {
    let mut engine = Engine::new();
    run(
        &mut engine,
        "(define (make-adder n) (lambda (x) (+ x n)))
         (define made-before (make-adder 1))
         (#%jit-drain)",
    );
    let SteelVal::Closure(made_after) = run(&mut engine, "(make-adder 2)") else {
        panic!("make-adder did not return a closure");
    };
    assert!(made_after.super_instructions().is_some());
    assert_eq!(run(&mut engine, "(+ (made-before 1) ((make-adder 2) 1))"), SteelVal::IntV(5));
}
