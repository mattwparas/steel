// What builds up in an engine that evaluates new programs all the time, like a
// fantasy console does. Run by hand:
//
//   cargo nextest run -p steel-core --lib --features ... memory_census \
//       --run-ignored only --no-capture
//
// `census_fresh_engines` makes `CENSUS_ENGINES` engines (200), reporting every
// `CENSUS_EVERY`. A report waits for the background compiler, so reporting
// often hides a queue that falls behind.

use crate::rvals::SteelVal;
use crate::steel_vm::engine::Engine;

fn run(engine: &mut Engine, program: &str) -> SteelVal {
    engine
        .compile_and_run_raw_program(program.to_string())
        .unwrap_or_else(|e| panic!("{program}: {e}"))
        .pop()
        .unwrap_or(SteelVal::Void)
}

fn rss_kib() -> usize {
    std::fs::read_to_string("/proc/self/statm")
        .ok()
        .and_then(|s| s.split_whitespace().nth(1)?.parse::<usize>().ok())
        .map_or(0, |pages| pages * 4)
}

// Resident memory once the allocator has returned what it can
fn trimmed_rss_kib() -> usize {
    #[cfg(all(target_os = "linux", target_env = "gnu"))]
    unsafe {
        libc::malloc_trim(0);
    }
    rss_kib()
}

fn report(engine: &mut Engine, label: &str, round: usize) {
    eprintln!(
        "QUEUE {label:>10} round {round:>5} | queued {:>6} skipped {:>6} | rss MiB {:>5}",
        crate::steel_vm::vm::jit::queued_background_jobs(),
        crate::steel_vm::vm::jit::SKIPPED_BACKGROUND_JOBS.load(core::sync::atomic::Ordering::Relaxed),
        rss_kib() / 1024,
    );
    let _ = engine.compile_and_run_raw_program("(#%jit-drain)".to_string());
    let holders = crate::values::functions::body_holders();
    let live_bodies = holders.values().filter(|count| **count > 0).count();
    let compiles = crate::jit2::cgen::COMPILES.lock().unwrap().clone();
    let code_pages: usize = compiles.iter().map(|(_, pages)| pages).sum();
    let dead_pages: usize = compiles
        .iter()
        .filter(|(body, _)| !holders.get(body).is_some_and(|count| *count > 0))
        .map(|(_, pages)| pages)
        .sum();
    let compiler = engine.virtual_machine.compiler.read();
    let free_list = &compiler.symbol_map.free_list;
    let (closures, pure, spans) = engine.virtual_machine.function_interner.census();
    let units = engine
        .virtual_machine
        .jit
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .unit_census();
    eprintln!(
        "CENSUS {label:>10} round {round:>5} | globals {:>6} free {:>4} pending {:>5} | \
         closures {:>5} pure {:>5} spans {:>5} | bodies {:>6} live {:>6} | \
         compiles {:>6} code KiB {:>7} dead KiB {:>7} | units {:>6} unit KiB {:>7} pages KiB {:>7} now KiB {:>7} | rss MiB {:>5} trimmed {:>5}",
        compiler.symbol_map.len(),
        free_list.free_list.len(),
        free_list.shadowed_slots.len() + free_list.lambda_lifted.len(),
        closures,
        pure,
        spans,
        holders.len(),
        live_bodies,
        compiles.len(),
        code_pages * 4,
        dead_pages * 4,
        units.units,
        units.bytes / 1024,
        units.pages * 4,
        crate::jit2::memory::code_bytes() / 1024,
        rss_kib() / 1024,
        trimmed_rss_kib() / 1024,
    );
}

const ROUNDS: usize = 2000;

// A cart reloaded over and over: the same names, new code each time
#[test]
#[ignore]
fn census_reloaded_cart() {
    let mut engine = Engine::new();
    for round in 0..=ROUNDS {
        let program = format!(
            "(define (update state)
               (let loop ([i 0] [acc state])
                 (if (< i 100) (loop (+ i 1) (+ acc (* i {round}))) acc)))
             (define (draw items) (map (lambda (x) (+ x {round})) items))
             (define (make-counter) (let ([n {round}]) (lambda () (set! n (+ n 1)) n)))
             (define counter (make-counter))
             (counter)
             (update 0)
             (draw (list 1 2 3))"
        );
        run(&mut engine, &program);
        if round % 400 == 0 {
            report(&mut engine, "reload", round);
        }
    }
}

// Programs given to `eval`, each one new
#[test]
#[ignore]
fn census_eval_loop() {
    let mut engine = Engine::new();
    run(
        &mut engine,
        "(define (run-one n)
           (eval `(let ([f (lambda (x) (+ x ,n))]
                        [g (lambda (xs) (map (lambda (y) (* y ,n)) xs))])
                    (define (h k) (if (= k 0) 0 (+ ,n (h (- k 1)))))
                    (list (f 1) (g (list 1 2)) (h 10)))))",
    );
    for round in 0..=ROUNDS {
        run(&mut engine, &format!("(run-one {round})"));
        if round % 400 == 0 {
            report(&mut engine, "eval", round);
        }
    }
}

// New programs with new names each time, like a REPL session
#[test]
#[ignore]
fn census_new_names() {
    let mut engine = Engine::new();
    for round in 0..=ROUNDS {
        let program = format!(
            "(define (f{round} x) (+ x {round}))
             (define v{round} (map (lambda (y) (f{round} y)) (list 1 2 3)))
             v{round}"
        );
        run(&mut engine, &program);
        if round % 400 == 0 {
            report(&mut engine, "new-names", round);
        }
    }
}

// An engine per program, dropped after
#[test]
#[ignore]
fn census_fresh_engines() {
    let mut keep = Engine::new();
    let engines = std::env::var("CENSUS_ENGINES")
        .ok()
        .and_then(|n| n.parse().ok())
        .unwrap_or(200);
    let every = std::env::var("CENSUS_EVERY")
        .ok()
        .and_then(|n| n.parse().ok())
        .unwrap_or((engines / 4).max(1));
    for round in 0..=engines {
        let mut engine = Engine::new();
        run(
            &mut engine,
            &format!("(define (f x) (+ x {round})) (map f (list 1 2 3))"),
        );
        drop(engine);
        if round % every == 0 {
            report(&mut keep, "engines", round);
        }
    }
}
