use crate::compiler::modules::ModuleLoader;
use crate::rvals::SteelVal;
use crate::steel_vm::engine::Engine;
use crate::steel_vm::engine::{Capabilities, EngineConfig};
use crate::steel_vm::register_fn::RegisterFn;
use crate::tests::interrupting::*;
use crate::steel_vm::sandbox::{policy, Policy};

fn error_of(engine: &mut Engine, program: &str) -> String {
    match engine.compile_and_run_raw_program(program.to_string()) {
        Ok(values) => panic!("{program} ran in the sandbox: {values:?}"),
        Err(error) => error.to_string(),
    }
}

fn run(engine: &mut Engine, program: &str) -> SteelVal {
    engine
        .compile_and_run_raw_program(program.to_string())
        .unwrap_or_else(|e| panic!("{program}: {e}"))
        .pop()
        .unwrap()
}

// Something added to Steel gets a policy before it gets into a sandbox
#[test]
fn every_builtin_module_has_a_policy() {
    let engine = Engine::new();
    let modules = engine.builtin_modules().inner();
    let mut missing: Vec<_> = modules
        .keys()
        .filter(|name| policy(name).is_none())
        .collect();
    missing.sort();
    assert!(
        missing.is_empty(),
        "builtin modules with no sandbox policy (steel_vm/sandbox.rs): {missing:?}"
    );

    // A name allowed or changed by name that is gone was renamed, and the new name is
    // denied, or let in unchanged. Builds without these features leave some names out.
    if !cfg!(all(feature = "sync", feature = "jit2")) {
        return;
    }
    for (name, module) in modules.iter() {
        let names: Vec<&str> = match policy(name) {
            Some(Policy::Only(names, needs)) => {
                names.iter().copied().chain(needs.iter().map(|(name, _, _)| *name)).collect()
            }
            Some(Policy::All(needs)) => needs.iter().map(|(name, _, _)| *name).collect(),
            _ => continue,
        };
        let have = module.names();
        let gone: Vec<_> = names.iter().filter(|x| !have.iter().any(|y| y == *x)).collect();
        assert!(gone.is_empty(), "{name} has none of {gone:?}");
    }
}

// A name added to a module a sandbox lets in whole is in every sandbox, so someone has to
// look at it: if it reaches outside the engine, deny or replace it in steel_vm/sandbox.rs.
// Then `STEEL_BLESS=1` writes the new list.
#[test]
fn names_a_sandbox_lets_in_are_known() {
    let engine = Engine::new();
    let mut allowed: Vec<String> = Vec::new();
    for (module_name, module) in engine.builtin_modules().inner().iter() {
        let Some(policy @ Policy::All(_)) = policy(module_name) else {
            continue;
        };
        for name in module.names() {
            if policy.change(&name, Capabilities::NONE).is_none() {
                allowed.push(format!("{module_name} {name}"));
            }
        }
    }
    allowed.sort();
    let allowed = allowed.join("\n") + "\n";

    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/src/tests/sandbox_allowed.txt");
    if std::env::var_os("STEEL_BLESS").is_some() {
        std::fs::write(path, &allowed).unwrap();
        return;
    }
    let known = std::fs::read_to_string(path).unwrap_or_default();
    let added: Vec<_> = allowed.lines().filter(|x| !known.lines().any(|y| y == *x)).collect();
    let removed: Vec<_> = known.lines().filter(|x| !allowed.lines().any(|y| y == *x)).collect();
    assert!(
        added.is_empty() && removed.is_empty(),
        "names sandboxes let in changed (see this test): added {added:?}, removed {removed:?}"
    );
}

#[test]
fn every_engine_has_the_same_names_in_the_same_places() {
    // So engines with any capabilities are made from one boot image
    let layout = |engine: &Engine| {
        let globals = engine.virtual_machine.compiler.read().symbol_map.values().clone();
        let base = engine.builtin_modules().get("steel/base").unwrap().names();
        (globals, base)
    };
    let all = layout(&Engine::new());
    assert_eq!(layout(&Engine::new_sandboxed()), all);
    let some = Engine::with_config(EngineConfig {
        capabilities: Capabilities::FILES | Capabilities::NETWORK,
        ..EngineConfig::default()
    });
    assert_eq!(layout(&some), all);
}

// What an engine has is what its capabilities give it, in any mix
#[test]
fn capabilities_mix() {
    let manifest = concat!(env!("CARGO_MANIFEST_DIR"), "/Cargo.toml");
    let reads_files = format!("(path-exists? {manifest:?})");

    // A sandbox that can use files, and nothing else
    let mut files = Engine::with_config(EngineConfig {
        capabilities: Capabilities::FILES,
        ..EngineConfig::sandboxed()
    });
    assert_eq!(run(&mut files, &reads_files), SteelVal::BoolV(true));
    let error = error_of(&mut files, "(command-line)");
    assert!(error.contains("to know about the host"), "{error}");

    // An engine with everything but files
    let mut no_files = Engine::with_config(EngineConfig {
        capabilities: Capabilities::ALL.without(Capabilities::FILES),
        ..EngineConfig::default()
    });
    let error = error_of(&mut no_files, &reads_files);
    assert!(error.contains("the file system"), "{error}");
    let error = error_of(&mut no_files, &format!("(require {manifest:?})"));
    assert!(error.contains("can't require files"), "{error}");
    assert!(matches!(run(&mut no_files, "(command-line)"), SteelVal::ListV(_)));

    // Its macros have their own
    let mut macros = Engine::with_config(EngineConfig {
        macro_capabilities: Capabilities::ENVIRONMENT,
        ..EngineConfig::sandboxed()
    });
    let value = run(
        &mut macros,
        "(define-syntax (args stx) (datum->syntax stx (list? (command-line)))) (args)",
    );
    assert_eq!(value, SteelVal::BoolV(true));
    let error = error_of(&mut macros, "(command-line)");
    assert!(error.contains("to know about the host"), "{error}");
}

#[test]
fn a_sandboxed_engine_cannot_require_files() {
    let mut engine = Engine::new_sandboxed();
    // A file that is there, whatever the working directory
    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/Cargo.toml");

    for program in [
        format!("(require {path:?})"),
        format!("(eval '(require {path:?}))"),
        format!("(eval-string {:?})", format!("(require {path:?})")),
        "(require \"Cargo.toml\")".to_string(),
    ] {
        let error = error_of(&mut engine, &program);
        assert!(error.contains("can't require files"), "{program}: {error}");
        assert!(!error.contains("[package]"), "{program} read the file: {error}");
    }
}

#[test]
fn a_sandboxed_engine_requires_registered_modules() {
    let mut engine = Engine::new_sandboxed();
    engine.register_steel_module(
        "sandbox/helper".to_string(),
        "(provide twice) (define (twice x) (* 2 x))".to_string(),
    );
    let value = run(&mut engine, "(require \"sandbox/helper\") (twice 21)");
    assert_eq!(value, SteelVal::IntV(42));
}

struct One;

impl ModuleLoader for One {
    fn resolve(&self, _: Option<&str>, spec: &str) -> Option<String> {
        (spec == "one.scm").then(|| "one.scm".to_string())
    }

    fn read(&self, _: &str) -> std::io::Result<String> {
        Ok("(provide one) (define one 1)".to_string())
    }
}

#[test]
fn a_sandboxed_engine_takes_a_loader_and_goes_back_to_none() {
    let mut engine = Engine::new_sandboxed();
    engine.set_module_loader(One);
    assert_eq!(run(&mut engine, "(require \"one.scm\") one"), SteelVal::IntV(1));

    engine.clear_module_loader();
    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/Cargo.toml");
    let error = error_of(&mut engine, &format!("(require {path:?})"));
    assert!(error.contains("can't require files"), "{error}");
}

#[test]
fn what_reaches_outside_the_engine_raises() {
    let mut engine = Engine::new_sandboxed();

    for call in [
        "(env-var \"HOME\")",
        "(maybe-get-env-var \"HOME\")",
        "(set-env-var! \"STEEL_SANDBOX_TEST\" \"1\")",
        "(command-line)",
        "(steel-home-location)",
        "(memory-address (list 1))",
        "(#%build-dylib (list) (list))",
        "(Engine::new)",
        "(load \"foo.scm\")",
        "(open-input-file \"foo.txt\")",
        "(open-output-file \"foo.txt\" #:exists 'append)",
        "(read-dir \"/\")",
        "(#%prim.env-var \"HOME\")",
        "((%module-get% %-builtin-module-steel/meta 'env-var) \"HOME\")",
        "((%module-get% %-builtin-module-steel/base 'env-var) \"HOME\")",
    ] {
        let error = error_of(&mut engine, call);
        assert!(error.contains("sandboxed engine"), "{call}: {error}");
    }

    for program in [
        "(require-builtin steel/meta) (env-var \"HOME\")",
        "(require-builtin steel/process) (command \"true\" '())",
        "(require-builtin steel/memory) (memory-profile-start!)",
    ] {
        let error = error_of(&mut engine, program);
        assert!(error.contains("sandboxed engine"), "{program}: {error}");
    }

    // Every engine has the same names, so the network's are there, but raise
    let error = error_of(&mut engine, "(require-builtin steel/tcp) (tcp-connect \"localhost:1\")");
    assert!(error.contains("the network"), "{error}");
}

#[test]
fn macros_of_a_sandboxed_engine_cannot_read_the_environment() {
    let mut engine = Engine::new_sandboxed();
    let error = error_of(
        &mut engine,
        "(define-syntax home (lambda (stx) (datum->syntax stx (env-var \"HOME\")))) (home)",
    );
    assert!(error.contains("sandboxed engine"), "{error}");
}

#[test]
fn the_rest_works_in_a_sandbox() {
    let mut engine = Engine::new_sandboxed();
    for (program, expected) in [
        ("(+ 1 2)", SteelVal::IntV(3)),
        (
            "(let ([out (open-output-string)]) (write-string \"hi\" out) (get-output-string out))",
            SteelVal::StringV("hi".into()),
        ),
        ("(+ 1 (call/cc (lambda (k) (k 2))))", SteelVal::IntV(3)),
        ("(eval-string \"(* 6 7)\")", SteelVal::IntV(42)),
        ("(with-handler (lambda (e) 'caught) (error \"no\"))", SteelVal::SymbolV("caught".into())),
        ("(hash-ref (hash 'a 1) 'a)", SteelVal::IntV(1)),
        #[cfg(feature = "sync")]
        ("(thread-join! (spawn-native-thread (lambda () 5)))", SteelVal::IntV(5)),
    ] {
        assert_eq!(run(&mut engine, program), expected, "{program}");
    }
}

#[test]
fn code_that_catches_interrupts_is_stopped_by_the_next_one() {
    let mut engine = Engine::new_sandboxed();
    interruptible(&mut engine);
    run(
        &mut engine,
        "(define caught 0)
         (define (spin n) (spin (+ n 1)))
         (define (forever)
           (with-handler (lambda (e) (set! caught (+ caught 1)) (forever))
             (interrupt!)
             (spin 0)))",
    );
    interrupted(&mut engine, "(forever)");
    // The first interrupt went to the handler, the second past it
    assert_eq!(run(&mut engine, "caught"), SteelVal::IntV(1));
}

#[test]
fn dynamic_wind_exits_run_on_an_interrupt() {
    let mut engine = Engine::new_sandboxed();
    interruptible(&mut engine);
    run(&mut engine, "(define left #false) (define (spin n) (spin (+ n 1)))");
    interrupted(
        &mut engine,
        "(dynamic-wind (lambda () #false)
                       (lambda () (interrupt!) (spin 0))
                       (lambda () (set! left #true)))",
    );
    assert_eq!(run(&mut engine, "left"), SteelVal::BoolV(true));
}

#[cfg(feature = "sync")]
#[test]
fn interrupts_reach_spawned_threads() {
    let mut engine = Engine::new_sandboxed();
    interruptible(&mut engine);
    run(
        &mut engine,
        "(define (spin n) (spin (+ n 1)))
         (define spinner (spawn-native-thread (lambda () (spin 0))))",
    );
    interrupted(&mut engine, "(interrupt!) (spin 0)");
    // Resuming the engine doesn't resume it, so it ended with the interrupt
    let error = error_of(&mut engine, "(thread-join! spinner)");
    assert!(error.contains("Interrupted"), "{error}");
}

#[test]
fn waits_are_interrupted() {
    let mut engine = Engine::new_sandboxed();
    engine
        .run(
            "(require-builtin steel/time)
             (define channel (channels/new))
             (define completer (make-completer))",
        )
        .unwrap();
    for program in [
        "(time/sleep-ms 1000000000000000)",
        "(channel/recv (channels-receiver channel))",
        "(block-on (completer-future completer))",
        "(receivers-select (channels-receiver channel))",
        // It collected for as long as a collection freed something, and every collection
        // counted the free slots as freed, so it never got to waiting. Wills need `sync`.
        #[cfg(feature = "sync")]
        "(will-execute (make-will-executor))",
    ] {
        interrupted_waiting(&mut engine, program);
    }
}

// Waiting to join a thread, and for a lock another thread holds, end with an interrupt.
// The thread holds the lock in a host function that ignores interrupts until the test lets
// it go, so each wait can only end by its own.
#[cfg(feature = "sync")]
#[test]
fn joins_and_locks_are_interrupted() {
    use std::sync::atomic::{AtomicBool, Ordering};
    use std::sync::{mpsc, Arc, Mutex};

    let mut engine = Engine::new_sandboxed();
    let holding = Arc::new(AtomicBool::new(false));
    let (release, released) = mpsc::channel::<()>();
    let released = Arc::new(Mutex::new(released));
    engine.register_fn("hold!", {
        let holding = holding.clone();
        move || {
            holding.store(true, Ordering::SeqCst);
            let _ = released.lock().unwrap().recv();
        }
    });
    run(
        &mut engine,
        "(define lock (mutex))
         (define holder
           (spawn-native-thread (lambda () (let ([held (lock-acquire! lock)]) (hold!) held))))",
    );
    let controller = engine.get_thread_state_controller();
    let interrupt_once_waiting = || {
        let controller = controller.clone();
        let holding = holding.clone();
        std::thread::spawn(move || {
            while !(holding.load(Ordering::SeqCst) && controller.is_waiting()) {
                std::thread::yield_now();
            }
            controller.interrupt();
        })
    };

    for program in ["(thread-join! holder)", "(lock-acquire! lock)"] {
        let interrupter = interrupt_once_waiting();
        interrupted(&mut engine, program);
        interrupter.join().unwrap();
    }
    release.send(()).unwrap();
}

#[cfg(feature = "sync")]
#[test]
fn waits_still_finish() {
    let mut engine = Engine::new_sandboxed();
    let values = engine
        .run(
            "(require-builtin steel/time)
             (time/sleep-ms 10)
             (define channel (channels/new))
             (define lock (mutex))
             (define worker
               (spawn-native-thread
                 (lambda ()
                   (time/sleep-ms 50)
                   (channel/send (channels-sender channel) 7)
                   (lock-acquire! lock)
                   8)))
             (list (channel/recv (channels-receiver channel)) (thread-join! worker))",
        )
        .unwrap();
    assert_eq!(
        values.last().unwrap().to_string(),
        "(7 8)",
        "{values:?}"
    );
}

// Bytes can be made into any bytecode, which the VM and the JIT trust
#[test]
fn code_cannot_make_bytecode() {
    let mut engine = Engine::new_sandboxed();
    for call in [
        "(bytes->serialized (serialized->bytes (serialize-value (lambda (x) x))))",
        #[cfg(feature = "jit2")]
        "(#%jit-compile (lambda (x) x))",
        #[cfg(feature = "sync")]
        "(#%closure->boxed-function (lambda (x) x))",
    ] {
        let error = error_of(&mut engine, call);
        assert!(error.contains("sandboxed engine"), "{call}: {error}");
    }
    // Values still go through serialization in memory
    assert_eq!(
        run(&mut engine, "((deserialize-value (serialize-value (lambda (x) (+ x 1)))) 1)"),
        SteelVal::IntV(2)
    );
}

// Builtin modules are shared by every engine in the process
#[test]
fn code_cannot_change_builtin_modules() {
    let mut engine = Engine::new_sandboxed();
    for call in [
        "(#%module-add %-builtin-module-steel/hash \"sandbox-mark\" 777)",
        "(#%module-add-doc %-builtin-module-steel/hash \"hash\" \"changed\")",
        "((%module-get% |%-builtin-module-#%private/steel/primitives| '#%module-add) %-builtin-module-steel/hash \"sandbox-mark\" 777)",
    ] {
        let error = error_of(&mut engine, call);
        assert!(error.contains("sandboxed engine"), "{call}: {error}");
    }
    let error = error_of(
        &mut Engine::new(),
        "(%module-get% %-builtin-module-steel/hash 'sandbox-mark)",
    );
    assert!(error.contains("sandbox-mark"), "{error}");
}

// The require transformers' file helpers, called from code outside a require, in any engine
#[test]
fn code_cannot_look_for_files() {
    let manifest = concat!(env!("CARGO_MANIFEST_DIR"), "/Cargo.toml");
    let exists = format!("(#%module-exists? {manifest:?})");
    for mut engine in [Engine::new(), Engine::new_sandboxed()] {
        assert_eq!(run(&mut engine, &exists), SteelVal::BoolV(false));
        assert_eq!(run(&mut engine, "(#%path-up \"Cargo.toml\")"), SteelVal::BoolV(false));
        assert_eq!(run(&mut engine, "(null? (#%glob \"*\"))"), SteelVal::BoolV(true));
        assert_eq!(run(&mut engine, "(null? (#%glob \"../../*\"))"), SteelVal::BoolV(true));
    }
}

// Each was a panic in the host
#[test]
fn bad_arguments_to_internal_hooks_are_errors() {
    for mut engine in [Engine::new(), Engine::new_sandboxed()] {
        let error = error_of(
            &mut engine,
            "(struct Foo (a)) (#%vtable-update-entry! struct:Foo 7 (hash)) ((Foo 1) 2)",
        );
        assert!(error.contains("no procedure found"), "{error}");
    }
    error_of(&mut Engine::new(), "(#%snapshot-stacks 1)");
}

// It runs on a copy of the thread, which interrupts have to reach too
#[cfg(feature = "sync")]
#[test]
fn boxed_functions_are_interrupted() {
    let mut engine = Engine::new();
    interruptible(&mut engine);
    run(
        &mut engine,
        "(require-builtin steel/time)
         (define (spin n) (spin (+ n 1)))
         (define spinning (#%closure->boxed-function (lambda () (interrupt!) (spin 0))))
         (define sleeping (#%closure->boxed-function (lambda () (time/sleep-ms 1000000000000000))))",
    );
    interrupted(&mut engine, "(spinning)");
    interrupted_waiting(&mut engine, "(sleeping)");

    // Resumed with the engine, as it runs again on each call
    engine.run("(define quick (#%closure->boxed-function (lambda () 42)))").unwrap();
    let controller = engine.get_thread_state_controller();
    controller.interrupt();
    controller.resume();
    assert_eq!(engine.run("(quick)").unwrap(), vec![SteelVal::IntV(42)]);
}

// Spawned after the interrupt, by the handler that caught it
#[cfg(feature = "sync")]
#[test]
fn threads_spawned_while_interrupted_are_interrupted() {
    let mut engine = Engine::new_sandboxed();
    interruptible(&mut engine);
    run(&mut engine, "(define (spin n) (spin (+ n 1))) (define child #false)");
    run(
        &mut engine,
        "(with-handler (lambda (e) (set! child (spawn-native-thread (lambda () (spin 0)))))
           (interrupt!)
           (spin 0))",
    );
    engine.get_thread_state_controller().resume();
    let error = error_of(&mut engine, "(thread-join! child)");
    assert!(error.contains("Interrupted"), "{error}");
}

#[cfg(feature = "sync")]
#[test]
fn finished_threads_are_forgotten() {
    let mut engine = Engine::new_sandboxed();
    engine
        .run(
            "(define (go n)
               (when (> n 0)
                 (thread-join! (spawn-native-thread (lambda () 1)))
                 (go (- n 1))))
             (go 300)",
        )
        .unwrap();
    let kept = engine.get_thread_state_controller().spawned_len();
    assert!(kept < 50, "kept {kept} threads");
}

// The timer could go off as the run ended, and interrupt the next one
#[test]
fn a_timeout_does_not_reach_the_next_run() {
    use crate::steel_vm::interrupt::InterruptHandler;
    let mut engine = Engine::new_sandboxed();
    let handler = InterruptHandler::new(&mut engine, std::time::Duration::from_micros(1));
    for _ in 0..1000 {
        let _ = handler.run_with_timeout(|| engine.run("(+ 1 2)"));
        assert_eq!(engine.run("(+ 1 2)").unwrap(), vec![SteelVal::IntV(3)]);
    }
}

// Each was a panic in the host
#[test]
fn bad_arguments_are_errors() {
    let mut engine = Engine::new_sandboxed();
    for call in [
        "(assert! #f)",
        "(require-builtin steel/random) (rng->gen-range 5 1)",
        "(require-builtin steel/time) (local-time/now! \"%Q\")",
        "(receivers-select)",
        "(#%macro-case-bindings \"nope\")",
        "(load-from-module! %-builtin-module-steel/base \"nope\")",
        "(%module-get% %-builtin-module-steel/base 'nope)",
        "(raise-error)",
        "(iter-next!)",
        "(attach-contract-struct!)",
        "(attach-contract-struct! (lambda (x) x))",
        "(get-contract-struct)",
        "(make-struct-type 'foo -1)",
        "(make-struct-type 'foo 100000000)",
    ] {
        error_of(&mut engine, call);
    }
}

// Each aborted the process
#[test]
fn what_would_abort_the_host_is_an_error() {
    let mut engine = Engine::new_sandboxed();
    for call in [
        "(define (nest n acc) (if (= n 0) acc (nest (- n 1) (list acc))))
         (value->jsexpr-string (nest 100000 '()))",
        "(make-vector 99999999999 0)",
        "(make-string 99999999999 #\\a)",
        "(range 0 99999999999)",
        "(range-vec 0 99999999999)",
        "(make-bytes 99999999999)",
    ] {
        error_of(&mut engine, call);
    }
    // Nested as deep as JSON is
    assert_eq!(
        run(&mut engine, "(value->jsexpr-string (list (list 1)))"),
        SteelVal::StringV("[[1]]".into())
    );
}

// Every engine's top level is "top-level", where the structs `match` finds were kept
// for the whole process
#[test]
fn structs_of_one_engine_dont_change_another() {
    let mut host = Engine::new();
    host.run("(struct Point (x y))").unwrap();
    let matched = "(match (Point 1 2) [(Point a b) (list a b)])";
    let before = host.run(matched).unwrap();

    let mut sandbox = Engine::new_sandboxed();
    sandbox.run("(struct Point (y x))").unwrap();
    sandbox.run("(#%record-struct-info! 'Point '(q) #f)").unwrap();

    assert_eq!(host.run(matched).unwrap(), before);
    assert_eq!(
        sandbox.run("(match (Point 1 2) [(Point a b) (list a b)])").unwrap(),
        before
    );
}

// Whether a sandbox has another function in place of `name` than an engine with every
// capability. Under a test runner the host's stdin is empty and its stdout isn't a
// terminal, so what the replacements return doesn't show that they're there.
fn replaced(module: &str, name: &str) -> bool {
    let value = |engine: Engine| {
        engine.builtin_modules().get(module).unwrap().try_get_ref(name).unwrap()
    };
    !value(Engine::new_sandboxed()).ptr_eq(&value(Engine::new()))
}

#[test]
fn the_host_stdin_is_not_read() {
    assert!(replaced("steel/ports", "stdin"));
    assert!(replaced("steel/ports", "#%default-input-port"));
    assert!(replaced("steel/io", "read-to-string"));
    let mut engine = Engine::new_sandboxed();
    assert_eq!(run(&mut engine, "(eof-object? (read-line (stdin)))"), SteelVal::BoolV(true));
    assert_eq!(run(&mut engine, "(eof-object? (read-char))"), SteelVal::BoolV(true));
    assert_eq!(run(&mut engine, "(read-to-string)"), SteelVal::StringV("".into()));
}

// Macros run in the kernel's engine, and expanding loops in Rust, neither of which
// the engine's interrupts reached
#[test]
fn expanding_is_interrupted() {
    // Procedural macros, which run in the kernel's engine, here waiting on what never comes
    for program in [
        "(define-syntax m (lambda (stx) (let ([c (make-completer)]) (block-on (completer-future c)) c) #'1)) (m)",
        "(require (for-syntax \"steel/require-transform\"))
         (define-syntax bad (make-require-transformer (lambda (stx) (let ([c (make-completer)]) (block-on (completer-future c)) c) stx)))
         (require (bad))",
        // In compiles that running code starts
        "(eval '(begin (define-syntax m (lambda (stx) (let ([c (make-completer)]) (block-on (completer-future c)) c) #'1)) (m)))",
        "(eval-string \"(define-syntax m (lambda (stx) (let ([c (make-completer)]) (block-on (completer-future c)) c) #'1)) (m)\")",
        "(#%expand '(begin (define-syntax m (lambda (stx) (let ([c (make-completer)]) (block-on (completer-future c)) c) #'1)) (m)))",
        "(define-syntax m (lambda (stx) (let ([c (make-completer)]) (block-on (completer-future c)) c) #'1)) (define (f) (eval '(m))) (f)",
    ] {
        interrupted_waiting(&mut Engine::new_sandboxed(), program);
    }

    // Expanding in Rust, with no code running: a syntax-rules macro that grows without end
    #[cfg(feature = "memory-limits")]
    interrupted_allocating(
        &mut Engine::new_sandboxed(),
        "(define-syntax m (syntax-rules () [(_ x) (m (x x))])) (m 1)",
    );
}

// Visiting each head that was itself a list copied it first, which was quadratic in
// the nesting, and dropping a deep list overflowed the native stack
// Without `stacker`, code this deep overflows the native stack
#[cfg(feature = "stacker")]
#[test]
fn deeply_nested_code_is_not_quadratic() {
    // Deep enough that copying each head, which allocates, would run for hours, past the
    // test runner's timeout, where linear takes seconds. The span walk is bounded
    // (`a_heads_span_comes_from_a_few_levels`).
    let depth = 100_000;
    let mut engine = Engine::new_sandboxed();
    let deep = format!("{}{}", "(".repeat(2 * depth), ")".repeat(2 * depth));
    let error = error_of(&mut engine, &deep);
    assert!(error.contains("empty function application"), "{error}");

    // Each call's head was walked in full for its span
    let deep = format!("{}1{}", "(".repeat(depth), ")".repeat(depth));
    let error = error_of(&mut engine, &deep);
    assert!(error.contains("not a procedure"), "{error}");

    use steel_parser::ast::{ExprKind, List};
    let mut nested = ExprKind::atom("x");
    for _ in 0..100_000 {
        nested = ExprKind::List(List::new(core::iter::once(nested).collect()));
    }
    drop(nested);
}

// What a transformer escapes to was a thread-local that code could set, which the next
// engine on the thread read: a closure of a dropped engine, or one of its freed cells
#[test]
fn the_transformer_host_is_not_left_for_another_engine() {
    let mut first = Engine::new_sandboxed();
    let error = error_of(&mut first, "(#%set-transformer-host! (mutable-vector 1 2 3))");
    assert!(error.contains("only available while"), "{error}");
    drop(first);
    let mut second = Engine::new_sandboxed();
    let error = error_of(&mut second, "(#%transformer-host)");
    assert!(error.contains("no transformer is running"), "{error}");
    // Transformers that ask still work
    run(
        &mut second,
        "(require (for-syntax \"steel/require-transform\"))
         (define-syntax mine
           (make-require-transformer (lambda (stx) (expand-import #'(only-in \"steel/lists\" list)))))
         (require (mine))",
    );
}

// Engines cloned from one share its kernel, which used to keep the interrupts of every
// compile of any of them
#[test]
fn an_interrupted_copy_does_not_stop_the_others() {
    let mut template = Engine::new_sandboxed();
    for program in [
        "(let ([c (make-completer)]) (block-on (completer-future c)) c)",
        "(define-syntax m (lambda (stx) (let ([c (make-completer)]) (block-on (completer-future c)) c) #'1)) (m)",
    ] {
        let mut copy = template.clone();
        interrupted_waiting(&mut copy, program);
        drop(copy);
        assert_eq!(
            template
                .run("(define-syntax two (lambda (stx) #'2)) (+ 1 (two))")
                .unwrap()
                .pop(),
            Some(SteelVal::IntV(3)),
            "after {program}"
        );
    }
}

// Values that contain themselves, or share parts that double at each level
#[test]
fn cyclic_and_shared_values_stop() {
    let mut engine = Engine::new_sandboxed();
    let cyclic = "(define v (mutable-vector 1)) (vector-set! v 0 v)";
    let error = error_of(&mut engine, &format!("{cyclic} (eval v)"));
    assert!(error.contains("contains itself"), "{error}");
    let error = error_of(&mut engine, &format!("{cyclic} (mutable-vector->string v)"));
    assert!(error.contains("expected a vector of chars"), "{error}");
    assert_eq!(
        run(
            &mut engine,
            "(define a (box 1)) (set-box! a a) (define b (box 1)) (set-box! b b) (equal? a b)"
        ),
        SteelVal::BoolV(true)
    );

    // Converting each path of a shared value makes 2^40 nodes
    let shared = "(define (dbl x n) (if (= n 0) x (dbl (list x x) (- n 1))))
                  (define d (dbl \"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\" 40))";
    for use_it in ["(eval (list 'quote d))", "(value->jsexpr-string d)"] {
        let mut engine = Engine::new_sandboxed();
        let program = format!("{shared} {use_it}");
        #[cfg(feature = "memory-limits")]
        {
            engine.set_memory_limit(Some(256 << 20)).unwrap();
            let error = error_of(&mut engine, &program);
            assert!(error.contains("out of memory"), "{use_it}: {error}");
            // It stopped soon after going over
            let peak = engine.memory_budget().unwrap().peak();
            assert!(peak < 2 * (256 << 20), "{use_it}: peaked at {peak}");
            engine.set_memory_limit(None).unwrap();
            interrupted_allocating(&mut engine, &program);
        }
    }
}

// Pushing a module context made `current-module-relative` look for the path on disk
#[test]
fn the_module_context_does_not_look_at_files() {
    let mut engine = Engine::new_sandboxed();
    let here = std::env::current_dir().unwrap();
    for name in ["Cargo.toml", "no-such-file.toml"] {
        let path = here.join(name).to_string_lossy().into_owned();
        let found = run(
            &mut engine,
            &format!("(#%push-module-context {path:?}) (current-module-relative)"),
        );
        assert_eq!(found, SteelVal::StringV(path.as_str().into()));
        run(&mut engine, "(#%pop-module-context)");
    }
}

// Output went to the host's stdout, outside of tests
#[test]
fn output_does_not_reach_the_host() {
    for (module, name) in [
        ("steel/ports", "stdout"),
        ("steel/ports", "#%default-output-port"),
        ("steel/ports", "#%default-error-port"),
        ("steel/io", "stdout-simple-displayln"),
        ("#%private/steel/primitives", "%string->render-markdown"),
    ] {
        assert!(replaced(module, name), "{name}");
    }
    let mut engine = Engine::new_sandboxed();
    run(
        &mut engine,
        "(write-string \"x\" (stdout)) (display \"x\") (stdout-simple-displayln \"x\")
         (display \"x\" (current-error-port))",
    );
    for program in [
        "(debug-globals)",
        "(inspect (lambda (x) x))",
        "(dump-profiler)",
        "(#%debug-syntax->exprkind 'x)",
        "(current-os!)",
    ] {
        let error = error_of(&mut engine, program);
        assert!(error.contains("cannot use this function"), "{program}: {error}");
    }
    assert_eq!(run(&mut engine, "(thread/available-parallelism)"), SteelVal::IntV(1));
    // What the host sets is still where output goes
    assert_eq!(
        run(
            &mut engine,
            "(define out (open-output-string))
             (parameterize ([current-output-port out]) (display \"mine\"))
             (get-output-string out)"
        ),
        SteelVal::StringV("mine".into())
    );
}

// A drop that panicked left the depth where it was, so deep drops after it waited forever
#[test]
fn deep_drops_after_a_drop_panics() {
    use std::sync::atomic::{AtomicUsize, Ordering};

    steel_parser::process_state! {
        #[state(Host)]
        static DROPPED: AtomicUsize = AtomicUsize::new(0);
    }
    #[derive(Clone)]
    struct Counted;
    impl crate::rvals::Custom for Counted {}
    impl Drop for Counted {
        fn drop(&mut self) {
            DROPPED.fetch_add(1, Ordering::SeqCst);
        }
    }
    #[derive(Clone)]
    struct Bomb;
    impl crate::rvals::Custom for Bomb {}
    impl Drop for Bomb {
        fn drop(&mut self) {
            panic!("dropped");
        }
    }

    let mut engine = Engine::new();
    engine.register_fn("make-counted", || Counted);
    engine.register_fn("make-bomb", || Bomb);
    run(
        &mut engine,
        "(define (build n)
           (let loop ([i 0] [f (lambda () 0)])
             (if (= i n) f (loop (+ i 1) (let ([g f] [c (make-counted)]) (lambda () (g) c))))))",
    );
    let bomb = run(
        &mut engine,
        "(let ([b (make-bomb)]) (let ([f (lambda () b)]) (lambda () (f))))",
    );
    assert!(std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| drop(bomb))).is_err());
    let before = DROPPED.load(Ordering::SeqCst);
    drop(run(&mut engine, "(build 200)"));
    assert_eq!(DROPPED.load(Ordering::SeqCst) - before, 200);
}

// Dropping a value goes down the stack once per container it is inside, so a deep
// chain of any of them overflowed it, which aborts the host
#[test]
fn deeply_nested_values_drop() {
    let kinds = [
        "(let ([x acc]) (lambda () x))",
        "(list (lambda () acc))",
        "(box-strong acc)",
        "(let ([b (box-strong acc)]) (list (make-weak-box b) b))",
        "(box acc)",
        "(ready-future acc)",
        "(let ([c (make-completer)]) (complete! c acc) c)",
        "(let ([c (channels/new)]) (channel/send (channels-sender c) acc) c)",
        "(value->iterator (list acc))",
        "(mapping (lambda (x) acc))",
        "(compose (mapping (lambda (x) acc)) (taking 1))",
        "(stream-cons 1 (lambda () acc))",
        "(call/cc (lambda (k) (let ([x acc]) k)))",
        "(#%make-custom-output-port \"p\" (lambda (s) acc) (lambda () acc))",
        "(let ([x acc]) (make-tls x))",
        "(datum->syntax #'x (list acc))",
        "(list acc)",
        "(cons acc 1)",
        "(hash 1 acc)",
        "(immutable-vector acc)",
        "(vector acc)",
    ];
    for kind in kinds {
        eprintln!("{kind}");
        let mut engine = Engine::new_sandboxed();
        let program = format!(
            "(define (nest n acc) (if (= n 0) acc (nest (- n 1) {kind})))
             (define (go) (nest 300000 '()) 1)
             (go)"
        );
        assert_eq!(run(&mut engine, &program), SteelVal::IntV(1), "{kind}");
    }
}

// datum->syntax went down the stack once per level, and made a copy of a shared part
// each time it was met
#[test]
fn datum_to_syntax_of_deep_and_shared_data() {
    // Converting or rebuilding each path of the shared value would never end
    let mut engine = Engine::new_sandboxed();
    run(
        &mut engine,
        "(define (nest n acc) (if (= n 0) acc (nest (- n 1) (list acc))))
         (define (dbl x n) (if (= n 0) x (dbl (list x x) (- n 1))))
         (define deep (datum->syntax #'x (nest 300000 '())))
         (define shared (datum->syntax #'x (dbl 'a 40)))
         (assert! (syntax? shared))
         ;; And back, which also renamed each symbol
         (assert! (equal? (syntax->datum deep) (nest 300000 '())))
         (define back (syntax->datum shared))
         (define (leftmost x) (if (pair? x) (leftmost (car x)) x))
         (assert! (eq? (leftmost back) 'a))
         ;; Still shared
         (assert! (eq? (car back) (cadr back)))
         (assert! (equal? (syntax->datum (datum->syntax #'x '(a #(b 1) \"c\"))) '(a #(b 1) \"c\")))
         (assert! (eq? (car (syntax->datum (datum->syntax #'x '(a b)))) 'a))",
    );
}

// A hash map or set printed each key and value with a printer of its own, which forgot
// the depth, what was shared and how much it had printed
#[test]
fn printing_deep_and_shared_hash_maps() {
    let mut engine = Engine::new_sandboxed();
    run(
        &mut engine,
        "(define (dbl x n) (if (= n 0) x (dbl (hash 1 x 2 x) (- n 1))))
         (define (dbls x n) (if (= n 0) x (dbls (hashset x (list x)) (- n 1))))
         (define (nest n acc) (if (= n 0) acc (nest (- n 1) (hash 1 acc))))",
    );
    // What they print is far too big, but interrupts stop it: one sent as printing starts,
    // which only the printer's own checks see, as `value->string` writes to no port
    interruptible(&mut engine);
    interrupted(&mut engine, "(value->string (list (tripwire) (dbl 'a 40)))");
    interrupted(&mut engine, "(value->string (list (tripwire) (dbls 'a 40)))");
    // Deeper than the printer goes: printed with "..."
    let message = run(
        &mut engine,
        "(with-handler (lambda (e) (error-object-message e)) (+ 1 (nest 2500 1)))",
    );
    assert!(matches!(&message, SteelVal::StringV(s) if s.contains("...")), "{message}");
    // Printed as before
    let printed = engine
        .run("(value->string (list (hash \"s\" (hash 1 '(1 2)))))")
        .unwrap()
        .pop()
        .unwrap();
    assert_eq!(
        printed,
        SteelVal::StringV("'(#<hashmap {\n    \"s\": #<hashmap {\n        1: '(1 2),\n    }>,\n}>)".into())
    );
}

// The host's terminal isn't the sandbox's to know about
#[test]
fn terminal_is_hidden() {
    assert!(replaced("#%private/steel/text", "terminal-columns"));
    assert!(replaced("#%private/steel/text", "stdout-terminal?"));
    let mut engine = Engine::new_sandboxed();
    assert_eq!(
        run(
            &mut engine,
            "(require-builtin #%private/steel/text)
             (list (terminal-columns) (stdout-terminal?))"
        ),
        run(&mut engine, "(list #false #false)")
    );
}
