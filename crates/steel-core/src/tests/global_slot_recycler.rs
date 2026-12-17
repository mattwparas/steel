// A global's slot is given back once it has been shadowed and no code that
// can still run names it (`GlobalSlotRecycler`). Code keeps its slots
// wherever it is held: by a global, the host, thread local storage or a
// continuation.

use crate::rvals::SteelVal;
use crate::steel_vm::engine::Engine;

fn run(engine: &mut Engine, program: &str) -> SteelVal {
    engine
        .compile_and_run_raw_program(program.to_string())
        .unwrap_or_else(|e| panic!("{program}: {e}"))
        .pop()
        .unwrap_or(SteelVal::Void)
}

fn slot(engine: &Engine, name: &str) -> usize {
    engine
        .virtual_machine
        .compiler
        .read()
        .get_idx(name)
        .unwrap_or_else(|| panic!("{name} has no slot"))
}

fn is_free(engine: &Engine, slot: usize) -> bool {
    engine
        .virtual_machine
        .compiler
        .read()
        .symbol_map
        .free_list
        .free_list
        .contains(&slot)
}

// Registers `hv` again, which shadows its slot, and other names twice over
// until there are enough shadowed slots to collect, then runs a program,
// which collects first.
fn shadow_and_collect(engine: &mut Engine) {
    // Queued background compiles hold the functions they compile
    run(engine, "(#%jit-drain)");

    engine.register_value("hv", SteelVal::IntV(2));

    let mut i = 0;
    while !engine
        .virtual_machine
        .compiler
        .read()
        .symbol_map
        .free_list
        .should_collect()
    {
        let name = format!("pad-{i}");
        engine.register_value(&name, SteelVal::IntV(0));
        engine.register_value(&name, SteelVal::IntV(0));
        i += 1;
    }

    run(engine, "0");
}

// Defines enough globals to take every freed slot, each holding 999
fn fill_freed(engine: &mut Engine) {
    let count = engine
        .virtual_machine
        .compiler
        .read()
        .symbol_map
        .free_list
        .free_list
        .len();
    let program: String = (0..count + 1)
        .map(|i| format!("(define refill-{i} 999)\n"))
        .collect();
    run(engine, &program);
}

fn engine_with_hv() -> (Engine, usize) {
    let mut engine = Engine::new();
    engine.register_value("hv", SteelVal::IntV(1));
    let hv = slot(&engine, "hv");
    (engine, hv)
}

#[test]
fn a_slot_no_code_names_is_freed() {
    let (mut engine, hv) = engine_with_hv();
    shadow_and_collect(&mut engine);
    assert!(is_free(&engine, hv));
}

#[test]
fn a_global_function_keeps_its_globals() {
    let (mut engine, hv) = engine_with_hv();
    run(&mut engine, "(define (get) hv)");
    shadow_and_collect(&mut engine);
    assert!(!is_free(&engine, hv));
    fill_freed(&mut engine);
    assert_eq!(run(&mut engine, "(get)"), SteelVal::IntV(1));
}

#[test]
fn a_function_only_the_host_holds_keeps_its_globals() {
    let (mut engine, hv) = engine_with_hv();
    run(&mut engine, "(define cb (lambda () hv))");
    let cb = engine.extract_value("cb").unwrap();
    run(&mut engine, "(set! cb #f)");
    shadow_and_collect(&mut engine);
    assert!(!is_free(&engine, hv));
    fill_freed(&mut engine);
    assert_eq!(
        engine.call_function_with_args(cb, vec![]).unwrap(),
        SteelVal::IntV(1)
    );
}

#[test]
fn a_dropped_function_frees_its_globals() {
    let (mut engine, hv) = engine_with_hv();
    run(&mut engine, "(define cb (lambda () hv))");
    run(&mut engine, "(set! cb #f)");
    shadow_and_collect(&mut engine);
    assert!(is_free(&engine, hv));
}

#[test]
fn a_function_in_thread_local_storage_keeps_its_globals() {
    let (mut engine, hv) = engine_with_hv();
    run(
        &mut engine,
        "(define key (make-tls #f)) (set-tls! key (lambda () hv))",
    );
    shadow_and_collect(&mut engine);
    assert!(!is_free(&engine, hv));
    fill_freed(&mut engine);
    assert_eq!(run(&mut engine, "((get-tls key))"), SteelVal::IntV(1));
}

#[test]
fn a_function_only_a_continuation_holds_keeps_its_globals() {
    let (mut engine, hv) = engine_with_hv();
    run(
        &mut engine,
        "(define k-holder (box #f))
         (define f (lambda () (+ (call/cc (lambda (k) (set-box! k-holder k) 0)) hv)))
         (f)
         (set! f #f)",
    );
    shadow_and_collect(&mut engine);
    assert!(!is_free(&engine, hv));
    fill_freed(&mut engine);
    assert_eq!(run(&mut engine, "((unbox k-holder) 5)"), SteelVal::IntV(6));
}

// A shadowed function a live one calls keeps what it names in turn
#[test]
fn a_kept_shadowed_function_keeps_its_globals() {
    let (mut engine, hv) = engine_with_hv();
    // `length` is a builtin's name, so defining it again takes a new slot
    run(&mut engine, "(define (length x) hv) (define (keep) (length 0))");
    let first = slot(&engine, "length");
    run(&mut engine, "(define (length x) 0)");
    assert_ne!(first, slot(&engine, "length"));

    shadow_and_collect(&mut engine);
    assert!(!is_free(&engine, first));
    assert!(!is_free(&engine, hv));
    fill_freed(&mut engine);
    assert_eq!(run(&mut engine, "(keep)"), SteelVal::IntV(1));
}

#[test]
fn a_dropped_chain_of_shadowed_functions_is_freed() {
    let (mut engine, hv) = engine_with_hv();
    run(&mut engine, "(define (length x) hv) (define (keep) (length 0))");
    let first = slot(&engine, "length");
    run(&mut engine, "(define (length x) 0) (set! keep #f)");

    shadow_and_collect(&mut engine);
    assert!(is_free(&engine, first));
    assert!(is_free(&engine, hv));
}

// A shadowed function that calls itself names its own slot
#[test]
fn a_recursive_shadowed_function_is_freed() {
    let mut engine = Engine::new();
    let program = "(define (length l) (if (null? l) 0 (+ 1 (length (cdr l)))))";
    run(&mut engine, program);
    let first = slot(&engine, "length");
    run(&mut engine, program);
    assert_ne!(first, slot(&engine, "length"));

    shadow_and_collect(&mut engine);
    assert!(is_free(&engine, first));
    fill_freed(&mut engine);
    assert_eq!(run(&mut engine, "(length '(1 2 3))"), SteelVal::IntV(3));
}

// Nothing is traced, so a cycle through a strong box can't keep it going
#[test]
fn a_strong_box_cycle_does_not_stop_a_collection() {
    let (mut engine, hv) = engine_with_hv();
    run(
        &mut engine,
        "(define cyc (let ([b (box-strong #f)]) (set-strong-box! b (lambda () b)) b))",
    );
    shadow_and_collect(&mut engine);
    assert!(is_free(&engine, hv));
}

// The compiler lifts a lambda without captures to a global of its own

fn globals(engine: &Engine) -> usize {
    engine.virtual_machine.compiler.read().symbol_map.len()
}

fn lifted_names(engine: &Engine) -> std::collections::HashSet<String> {
    engine
        .virtual_machine
        .compiler
        .read()
        .symbol_map
        .map()
        .keys()
        .map(|name| name.resolve().to_string())
        .filter(|name| name.starts_with("##__lifted_pure_function"))
        .collect()
}

#[test]
fn lifted_globals_of_replaced_code_are_reused() {
    let mut engine = Engine::new();
    run(&mut engine, "(#%jit-drain)");
    let before = globals(&engine);
    // A compile waiting in the background holds its function, so each round
    // waits for them, as it would if they kept up
    for round in 0..400 {
        run(
            &mut engine,
            &format!("(define (draw items) (map (lambda (x) (+ x {round})) items))"),
        );
        run(&mut engine, "(#%jit-drain)");
    }
    assert!(globals(&engine) < before + 250, "{} globals", globals(&engine) - before);
    assert_eq!(
        run(&mut engine, "(draw (list 1))"),
        run(&mut engine, "(list 400)")
    );
}

#[test]
fn eval_reuses_lifted_globals() {
    let mut engine = Engine::new();
    run(&mut engine, "(#%jit-drain)");
    let before = globals(&engine);
    run(
        &mut engine,
        "(let loop ([i 0])
           (when (< i 400)
             (eval `(define (g items) (map (lambda (x) (+ x ,i)) items)))
             (#%jit-drain)
             (loop (+ i 1))))",
    );
    assert!(globals(&engine) < before + 250, "{} globals", globals(&engine) - before);
    assert_eq!(run(&mut engine, "(g (list 1))"), run(&mut engine, "(list 400)"));
}

#[test]
fn forms_yet_to_run_keep_their_lifted_globals() {
    let mut engine = Engine::new();
    run(&mut engine, "(#%jit-drain)");
    // The evals collect while the definition of `show`, which names a lifted
    // global, has yet to run
    let result = run(
        &mut engine,
        "(let loop ([i 0])
           (when (< i 400)
             (eval `(define (g items) (map (lambda (x) (+ x ,i)) items)))
             (loop (+ i 1))))
         (define show (let ([n (eval 1)]) (lambda () (map (lambda (y) (+ y 7)) (list n)))))
         (show)",
    );
    assert_eq!(result, run(&mut engine, "(list 8)"));
}

#[test]
fn a_lifted_global_found_live_is_freed_once_dead() {
    let mut engine = Engine::new();
    let before = lifted_names(&engine);
    run(&mut engine, "(define (f items) (map (lambda (x) (+ x 1)) items))");
    let mine: Vec<String> = lifted_names(&engine).difference(&before).cloned().collect();
    assert!(!mine.is_empty());

    shadow_and_collect(&mut engine);
    assert!(lifted_names(&engine).is_superset(&mine.iter().cloned().collect()));
    assert_eq!(run(&mut engine, "(f (list 1))"), run(&mut engine, "(list 2)"));

    run(&mut engine, "(define (f items) items)");
    shadow_and_collect(&mut engine);
    let left = lifted_names(&engine);
    assert!(mine.iter().all(|name| !left.contains(name)), "{mine:?} still defined");
}

#[test]
fn a_failed_compile_leaves_no_lifted_candidates() {
    let mut engine = Engine::new();
    assert!(engine
        .compile_and_run_raw_program(
            "(define (f items) (map (lambda (x) (+ x 1)) items)) (not-defined-anywhere)".to_string()
        )
        .is_err());
    let compiler = engine.virtual_machine.compiler.read();
    let len = compiler.symbol_map.len();
    assert!(compiler
        .symbol_map
        .free_list
        .lambda_lifted
        .iter()
        .all(|slot| *slot < len));
}
