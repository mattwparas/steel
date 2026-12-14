// Engines with a memory limit (`Engine::set_memory_limit`): what they
// allocate is charged to their budget, and going over stops the running code
// at its next safepoint, in the interpreter or in jitted code.

use crate::rerrs::ErrorKind;
use crate::rvals::SteelVal;
use crate::steel_vm::engine::Engine;
use std::collections::HashMap;
use std::sync::atomic::{AtomicU32, Ordering};
use std::sync::Mutex;

const LIMIT: usize = 64 << 20;

fn limited() -> Engine {
    let mut engine = Engine::new();
    engine.set_memory_limit(Some(LIMIT)).unwrap();
    engine
}

fn run(engine: &mut Engine, program: &str) -> SteelVal {
    engine
        .compile_and_run_raw_program(program.to_string())
        .unwrap_or_else(|e| panic!("{program}: {e}"))
        .pop()
        .unwrap_or(SteelVal::Void)
}

fn over_limit(engine: &mut Engine, program: &str) -> String {
    match engine.compile_and_run_raw_program(program.to_string()) {
        Err(e) if e.kind() == ErrorKind::MemoryLimit => e.to_string(),
        Err(e) => panic!("{program}: expected a memory limit error, got: {e}"),
        Ok(values) => panic!("{program}: ran past its limit, returned {values:?}"),
    }
}

fn live(engine: &Engine) -> usize {
    engine.memory_budget().unwrap().live()
}

// It stopped soon after going over
fn stopped_promptly(engine: &Engine) {
    let peak = engine.memory_budget().unwrap().peak();
    assert!(peak < LIMIT + (8 << 20), "went {} bytes over", peak - LIMIT);
}

#[test]
fn a_runaway_list_stops() {
    let mut engine = limited();
    over_limit(
        &mut engine,
        "(define (grow acc) (grow (cons 1 acc))) (grow '())",
    );
    stopped_promptly(&engine);
    // The list went on the way out, and the engine still runs
    assert!(live(&engine) < LIMIT / 2, "{} still charged", live(&engine));
    assert_eq!(run(&mut engine, "(+ 1 2)"), SteelVal::IntV(3));
}

// The kick that gets jitted code to a safepoint is the one interrupts use,
// tested on a loop that calls nothing by
// `interrupt_reaches_a_loop_that_calls_nothing`. This loop allocates through
// the jit's cons helper.
#[test]
fn a_runaway_list_stops_in_jitted_code() {
    let mut engine = limited();
    run(
        &mut engine,
        "(define (grow acc n) (if (= n 0) acc (grow (cons n acc) (- n 1))))
         (grow '() 10000)
         (grow '() 10000)
         (#%jit-drain)",
    );
    over_limit(&mut engine, "(grow '() 100000000000)");
    stopped_promptly(&engine);
    assert!(live(&engine) < LIMIT / 2, "{} still charged", live(&engine));
}

// The stacks are made before the budget, and once counted nothing on them
// escapes it
#[test]
fn deep_recursion_stops() {
    for engine in [limited(), limited().clone()] {
        let mut engine = engine;
        over_limit(
            &mut engine,
            "(define (deep n) (+ 1 (deep (+ n 1)))) (deep 0)",
        );
        // A stack grows by doubling, so its last step can go over by as much
        let peak = engine.memory_budget().unwrap().peak();
        assert!(peak < 2 * LIMIT, "went {} bytes over", peak - LIMIT);
        assert_eq!(run(&mut engine, "(+ 1 2)"), SteelVal::IntV(3));
    }
}

// The stacks deep recursion grew are given back even when they're small, as a small
// limit would stay over them
#[test]
fn deep_recursion_under_a_small_limit_leaves_the_engine_usable() {
    let mut probe = limited();
    run(&mut probe, "(+ 1 2)");
    let base = live(&probe);

    let mut engine = Engine::new();
    engine.set_memory_limit(Some(base + (2 << 20))).unwrap();
    run(&mut engine, "(+ 1 2)");
    over_limit(
        &mut engine,
        "(define (deep n) (+ 1 (deep (+ n 1)))) (deep 0)",
    );
    assert_eq!(run(&mut engine, "(+ 1 2)"), SteelVal::IntV(3));
}

#[test]
fn runaway_vectors_and_strings_stop() {
    let mut engine = limited();
    over_limit(
        &mut engine,
        "(define (vectors acc) (vectors (cons (make-vector 100 0) acc))) (vectors '())",
    );
    over_limit(
        &mut engine,
        "(define (strings s) (strings (string-append s s))) (strings \"x\")",
    );
    over_limit(
        &mut engine,
        "(define table (hash))
         (define (fill n) (set! table (hash-insert table n (list n n n))) (fill (+ n 1)))
         (fill 0)",
    );
}

#[test]
fn sized_allocations_are_refused_before_they_are_made() {
    let mut engine = limited();
    for (program, who) in [
        ("(make-vector 1000000000 0)", "make-vector"),
        (
            "(make-immutable-vector 1000000000 0)",
            "make-immutable-vector",
        ),
        ("(make-string 1000000000 #\\a)", "make-string"),
        ("(make-bytes 1000000000)", "make-bytes"),
        ("(range 1000000000)", "range"),
        ("((lambda (n) (expt 3 n)) 10000000000)", "expt"),
        // About 70 MB: 2.8 bits for each 7
        ("((lambda (n) (expt 7 n)) 200000000)", "expt"),
        // A 30 MB number has 72 MB of digits
        (
            "(number->string ((lambda (n) (arithmetic-shift 1 n)) 240000000))",
            "number->string",
        ),
        (
            "((lambda (n) (arithmetic-shift 1 n)) 100000000000)",
            "arithmetic-shift",
        ),
    ] {
        let message = over_limit(&mut engine, program);
        assert!(message.contains(who), "{program}: {message}");
    }
    // None of them got as far as allocating
    let budget = engine.memory_budget().unwrap();
    assert!(budget.peak() < LIMIT, "peak {}", budget.peak());
    // A size that fits is fine
    run(&mut engine, "(make-vector 1000 0)");
}

// Copies that can be far bigger than what they are given, when they are
// given the same value many times
#[test]
fn copies_of_shared_values_are_refused_as_they_grow() {
    let mut engine = limited();
    run(
        &mut engine,
        "(define (repeat x n) (if (= n 0) '() (cons x (repeat x (- n 1)))))
         (define s (make-string 100000 #\\a))
         (define strings (repeat s 2000))
         (define v (make-vector 10000 0))
         (define vectors (repeat v 1000))
         (define l (repeat 0 10000))
         (define lists (repeat l 1000))
         (define b (make-bytes 100000))
         (define bytes (repeat b 2000))",
    );
    for (program, who) in [
        ("(apply string-append strings)", "string-append"),
        ("(string-join strings)", "string-join"),
        ("(string-replace s \"a\" s)", "string-replace"),
        ("(apply bytes-append bytes)", "bytes-append"),
        ("(apply vector-append vectors)", "vector-append"),
        ("(apply append lists)", "append"),
        ("(apply append (append lists (list 'tail)))", "append"),
    ] {
        let message = over_limit(&mut engine, program);
        assert!(message.contains(who), "{program}: {message}");
        assert!(
            live(&engine) < LIMIT,
            "{program}: {} still charged",
            live(&engine)
        );
    }
    // None got far past the limit: the result grows by doubling, so the
    // last piece that fits can take it to twice the limit
    let peak = engine.memory_budget().unwrap().peak();
    assert!(peak < 2 * LIMIT, "peak {peak}");
    // Sizes that fit are fine
    run(
        &mut engine,
        "(string-replace s \"a\" \"bb\") (string-replace s \"x\" s)",
    );
}

// A value that shares its parts prints each of them every time: this one is
// a few KB and prints as hundreds of MB. A small limit keeps the test quick.
#[test]
fn printing_a_shared_value_stops() {
    const SMALL: usize = 8 << 20;
    let mut engine = Engine::new();
    engine.set_memory_limit(Some(SMALL)).unwrap();
    run(
        &mut engine,
        "(define (dag n) (if (= n 0) 'x (let ([s (dag (- n 1))]) (list s s))))
         (define big (dag 27))",
    );
    let message = over_limit(&mut engine, "(string-length (to-string big))");
    assert!(message.contains("to-string"), "{message}");
    let peak = engine.memory_budget().unwrap().peak();
    assert!(peak < 3 * SMALL, "peak {peak}");
    // An error message that prints it stops short, ending in "..."
    let message = engine
        .compile_and_run_raw_program("(vector-ref big 0)".to_string())
        .unwrap_err()
        .to_string();
    assert!(
        message.len() < SMALL,
        "a message of {} bytes",
        message.len()
    );
    assert!(message.contains("..."));
    assert_eq!(run(&mut engine, "(+ 1 2)"), SteelVal::IntV(3));
}

#[test]
fn make_vector_in_jitted_code_is_refused_too() {
    let mut engine = limited();
    run(
        &mut engine,
        "(define (make n) (make-vector n 0))
         (define (warm i) (if (= i 0) #t (begin (make 4) (warm (- i 1)))))
         (warm 10000)
         (warm 10000)
         (#%jit-drain)",
    );
    let message = over_limit(&mut engine, "(make 1000000000)");
    assert!(message.contains("make-vector"), "{message}");
}

#[test]
fn a_handler_that_keeps_allocating_is_stopped_again() {
    let mut engine = limited();
    run(
        &mut engine,
        "(define kept '())
         (define (hoard) (set! kept (cons (make-vector 1000 0) kept)) (hoard))",
    );
    over_limit(&mut engine, "(with-handler (lambda (e) (hoard)) (hoard))");
    stopped_promptly(&engine);
    // `kept` holds about the whole limit, so the host gives it room to clear
    // up. (A run that starts over the limit is in
    // `the_limit_can_be_lowered_and_raised`.)
    engine.set_memory_limit(None).unwrap();
    run(&mut engine, "(set! kept '())");
    engine.set_memory_limit(Some(LIMIT)).unwrap();
    assert!(live(&engine) < LIMIT / 2, "{} still charged", live(&engine));
    assert_eq!(run(&mut engine, "(+ 1 2)"), SteelVal::IntV(3));
}

// Expanding has no safepoint of its own, so it checks the budget as it goes.
// What a failed expansion made is freed straight away.
#[test]
fn a_macro_that_keeps_growing_stops() {
    for program in [
        // Longer each step
        "(define-syntax grow (syntax-rules () [(_ x ...) (grow x ... x ... 1)]))
         (grow 1)",
        // Deeper each step, through a template repeated for each element
        "(define-syntax grow (syntax-rules () [(_ x ...) (grow (x x) ... 1)]))
         (grow 1)",
    ] {
        let mut engine = limited();
        let message = over_limit(&mut engine, program);
        assert!(message.contains("expanding macros"), "{message}");
        // The step that goes over copies what it was given, at most about
        // as much again
        let peak = engine.memory_budget().unwrap().peak();
        assert!(peak < 2 * LIMIT, "peak {peak}");
        assert!(live(&engine) < LIMIT / 2, "{} still charged", live(&engine));
        assert_eq!(run(&mut engine, "(+ 1 2)"), SteelVal::IntV(3));
    }
}

// A macro written in Steel runs on the kernel's thread, charged to the
// engine expanding it, and stops at a safepoint like any other code
#[test]
fn a_macro_written_in_steel_is_stopped() {
    let mut engine = limited();
    let message = over_limit(
        &mut engine,
        "(define-syntax (grow stx) (let loop ([acc '()]) (loop (cons 1 acc))))
         (grow)",
    );
    assert!(message.contains("bytes in use"), "{message}");
    stopped_promptly(&engine);
    assert_eq!(run(&mut engine, "(+ 1 2)"), SteelVal::IntV(3));
}

#[test]
fn the_limit_can_be_lowered_and_raised() {
    let mut engine = limited();
    run(&mut engine, "(define held (make-vector 1000000 0))");
    assert!(live(&engine) >= 16_000_000);
    engine.set_memory_limit(Some(8 << 20)).unwrap();
    over_limit(&mut engine, "(+ 1 2)");
    engine.set_memory_limit(Some(LIMIT)).unwrap();
    assert_eq!(run(&mut engine, "(+ 1 2)"), SteelVal::IntV(3));
}

#[test]
fn values_outlive_their_engine_and_stay_charged() {
    let mut engine = limited();
    let watch = engine.memory_budget().unwrap().watch();
    run(&mut engine, "(define big (make-string 1000000 #\\a))");
    let big = engine.extract_value("big").unwrap();
    drop(engine);
    assert!(watch.live() >= 1_000_000, "{}", watch.live());
    drop(big);
    // What else the engine left charged after it was dropped
    eprintln!(
        "left charged after the engine and its values: {} bytes",
        watch.live()
    );
}

// Each thread has a stack the memory limit doesn't count, so threads are
// capped by number
#[test]
fn threads_are_capped() {
    let mut engine = limited();
    engine.set_thread_limit(Some(2));
    run(
        &mut engine,
        "(define ch (channels/new))
         (define (wait) (channel/recv (channels-receiver ch)))
         (define a (spawn-native-thread wait))
         (define b (spawn-native-thread wait))",
    );
    assert_eq!(engine.running_threads(), 2);
    let message = over_limit(&mut engine, "(spawn-native-thread wait)");
    assert!(message.contains("spawn-native-thread"), "{message}");
    // Finished threads make room again
    run(
        &mut engine,
        "(channel/send (channels-sender ch) 1)
         (channel/send (channels-sender ch) 1)
         (thread-join! a)
         (thread-join! b)",
    );
    assert_eq!(engine.running_threads(), 0);
    assert_eq!(
        run(
            &mut engine,
            "(thread-join! (spawn-native-thread (lambda () 7)))"
        ),
        SteelVal::IntV(7)
    );
    // Threads spawned by threads count against the same limit
    engine.set_thread_limit(Some(1));
    assert_eq!(
        run(
            &mut engine,
            "(thread-join!
               (spawn-native-thread
                 (lambda ()
                   (with-handler (lambda (e) 'refused)
                     (spawn-native-thread (lambda () 1))))))",
        ),
        SteelVal::SymbolV("refused".into())
    );
    engine.set_thread_limit(None);
    assert_eq!(engine.running_threads(), 0);
}

// A sandboxed engine caps its threads by default, and its macros can't spawn any:
// they would be the kernel's, out of reach of the engine's limits and interrupts
#[test]
fn sandboxed_threads_are_capped() {
    let mut engine = Engine::new_sandboxed();
    let error = engine
        .compile_and_run_raw_program(
            "(define (f n) (if (= n 0) 0 (+ 1 (thread-join! (spawn-native-thread (lambda () (f (- n 1))))))))
             (f 100000)"
                .to_string(),
        )
        .unwrap_err()
        .to_string();
    assert!(error.contains("already runs 64 threads"), "{error}");
    assert_eq!(engine.running_threads(), 0);

    let error = engine
        .compile_and_run_raw_program(
            "(define-syntax m (lambda (stx) (spawn-native-thread (lambda () 1)) #'1)) (m)"
                .to_string(),
        )
        .unwrap_err()
        .to_string();
    assert!(error.contains("can't spawn threads"), "{error}");
}

// Limits are per engine, so a copy has its own, with the same values
#[test]
fn a_copy_of_an_engine_has_limits_of_its_own() {
    let mut engine = limited();
    engine.set_thread_limit(Some(1));
    run(
        &mut engine,
        "(define ch (channels/new))
         (define waiting (spawn-native-thread (lambda () (channel/recv (channels-receiver ch)))))",
    );
    let mut copy = engine.clone();
    let (original, own) = (
        engine.memory_budget().unwrap(),
        copy.memory_budget().unwrap(),
    );
    assert_ne!(original.id(), own.id());
    assert_eq!(own.limit(), Some(LIMIT));
    // The original's running thread isn't the copy's
    assert_eq!(copy.running_threads(), 0);
    run(
        &mut copy,
        "(thread-join! (spawn-native-thread (lambda () 1)))",
    );
    // What the copy allocates is charged to it alone
    let before = engine.memory_budget().unwrap().live();
    run(&mut copy, "(define kept (make-string 1000000 #\\a))");
    assert!(copy.memory_budget().unwrap().live() >= 1_000_000);
    assert!(engine.memory_budget().unwrap().live() < before + 100_000);
    run(
        &mut engine,
        "(channel/send (channels-sender ch) 1) (thread-join! waiting)",
    );
}

// What a dropped engine leaves charged to its budget, by where it was
// allocated. Run with `--run-ignored only --no-capture`. Whatever it lists
// is memory the engine left behind: a leak, or something process wide that
// should be allocated `unscoped`.
steel_parser::process_state! {
    #[state(Host)]
    static WATCHED: AtomicU32 = AtomicU32::new(0);
}
steel_parser::process_state! {
    #[state(Host)]
    static LIVE: Mutex<Option<HashMap<usize, (usize, std::backtrace::Backtrace)>>> =
        Mutex::new(None);
}

fn hook(address: usize, bytes: usize, budget: u32, made: bool) {
    if budget != WATCHED.load(Ordering::Relaxed) {
        return;
    }
    let mut live = LIVE.lock().unwrap();
    let live = live.get_or_insert_with(HashMap::new);
    if made {
        live.insert(address, (bytes, std::backtrace::Backtrace::force_capture()));
    } else {
        live.remove(&address);
    }
}

#[test]
#[ignore]
fn census_what_a_dropped_engine_leaves() {
    let mut engine = Engine::new();
    engine.set_memory_limit(None).unwrap();
    let watch = engine.memory_budget().unwrap().watch();
    WATCHED.store(engine.memory_budget().unwrap().id(), Ordering::SeqCst);
    steel_alloc::trace::set(Some(hook));
    engine
        .compile_and_run_raw_program("(define x (list 1 2 3)) (define (f n) (+ n 1)) (f 2)")
        .unwrap();
    drop(engine);
    std::thread::sleep(std::time::Duration::from_millis(300));
    let mut other = Engine::new();
    other.compile_and_run_raw_program("(#%jit-drain)").unwrap();
    drop(other);
    steel_alloc::trace::set(None);
    let live = LIVE.lock().unwrap().take().unwrap_or_default();
    eprintln!("CENSUS left {} in {} blocks", watch.live(), live.len());
    let mut by_site: HashMap<String, (usize, usize)> = HashMap::new();
    for (_, (bytes, trace)) in live {
        let text = format!("{trace}");
        let frames: Vec<String> = text
            .lines()
            .map(|l| l.trim())
            .filter(|l| l.chars().next().is_some_and(|c| c.is_ascii_digit()))
            .map(|l| l.split(": ").nth(1).unwrap_or(l).to_string())
            .filter(|l| {
                !l.contains("alloc::")
                    && !l.contains("steel_alloc")
                    && !l.contains("std::backtrace")
                    && !l.contains("memory_limits_probe")
                    && !l.contains("core::ptr")
                    && !l.contains("hashbrown")
                    && !l.contains("RawVec")
                    && !l.contains("Clone")
                    && !l.contains("clone")
                    && !l.contains("stacker")
                    && !l.contains("with_stack")
                    && !l.contains("{closure")
            })
            .take(6)
            .collect();
        let entry = by_site.entry(frames.join("\n      ")).or_default();
        entry.0 += bytes;
        entry.1 += 1;
    }
    let mut sites: Vec<_> = by_site.into_iter().collect();
    sites.sort_by_key(|site| std::cmp::Reverse(site.1 .0));
    for (frames, (bytes, count)) in sites.iter().take(15) {
        eprintln!("CENSUS {bytes} bytes in {count}\n      {frames}");
    }
}

// A dropped engine leaves nothing charged once what it queued is done, so
// its budget's slot can be used again. Running the shared pass engine and
// compiling code (process-wide state) and the tables every engine shares
// aren't charged to it.
#[test]
fn a_dropped_engine_releases_its_budget() {
    let mut engine = Engine::new();
    engine.set_memory_limit(Some(LIMIT)).unwrap();
    let watch = engine.memory_budget().unwrap().watch();
    run(
        &mut engine,
        "(define names-only-this-engine-has (list 1 2 3))
         (define (a-function-only-this-engine-has n) (+ n 1))
         (a-function-only-this-engine-has 2)
         (read (open-input-string \"a-symbol-only-this-engine-reads\"))",
    );
    drop(engine);
    // Finished compiles and queued drops are dealt with by the next engine
    // that runs
    for _ in 0..3 {
        if watch.released() {
            break;
        }
        let mut other = Engine::new();
        run(&mut other, "(#%jit-drain)");
    }
    assert!(watch.released(), "{} bytes still charged", watch.live());
}

// The limits were checked every 1024 values, and each can be a copy of one large string
#[test]
fn copies_of_one_large_value_stop() {
    let mut engine = limited();
    run(
        &mut engine,
        "(define s (make-string 8000000 #\\a))
         (define l (map (lambda (i) s) (range 0 100)))",
    );
    for program in [
        "(value->string l)",
        "(value->jsexpr-string l)",
        "(eval (list 'quote l))",
        "(#%expand (list 'quote l))",
        "(serialize-value l)",
    ] {
        engine.memory_budget().unwrap().reset_peak();
        over_limit(&mut engine, program);
        stayed_near_limit(&engine, program);
    }
}

// Primitives whose result is many times what they're given
#[test]
fn primitives_that_grow_their_input_stop() {
    let mut engine = limited();
    run(
        &mut engine,
        "(define s (make-string 20000000 #\\a))
         (define b (make-bytes 20000000 0))",
    );
    for program in [
        "(string->list s)",
        "(string->vector s)",
        "(bytes->list b)",
        "(split-many s \"\")",
        "(regexp-replace* \"a\" (substring s 0 1000000) (make-string 2000 #\\&))",
        "(regexp-replace \".*\" (substring s 0 1000000) (make-string 2000 #\\&))",
    ] {
        engine.memory_budget().unwrap().reset_peak();
        over_limit(&mut engine, program);
        stayed_near_limit(&engine, program);
    }
}

// Within what one step can make past the limit: a buffer that doubles
fn stayed_near_limit(engine: &Engine, program: &str) {
    let peak = engine.memory_budget().unwrap().peak();
    assert!(peak < 3 * LIMIT, "{program}: peaked at {peak} bytes");
}
