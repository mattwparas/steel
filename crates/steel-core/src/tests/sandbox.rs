use crate::compiler::modules::ModuleLoader;
use crate::rvals::SteelVal;
use crate::steel_vm::engine::Engine;
use crate::steel_vm::engine::{Capabilities, EngineConfig};
use crate::steel_vm::sandbox::{policy, Policy};
use crate::tests::{error_message, last_value};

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
}

// A listed name that is gone was probably renamed. Other builds leave some names out.
#[cfg(all(feature = "sync", feature = "jit2"))]
#[test]
fn listed_policy_names_exist() {
    let engine = Engine::new();
    for (name, module) in engine.builtin_modules().inner().iter() {
        let names: Vec<&str> = match policy(name) {
            Some(Policy::Only(names, needs)) => names
                .iter()
                .copied()
                .chain(needs.iter().map(|(name, _, _)| *name))
                .collect(),
            Some(Policy::All(needs)) => needs.iter().map(|(name, _, _)| *name).collect(),
            _ => continue,
        };
        let have = module.names();
        let gone: Vec<_> = names
            .iter()
            .filter(|x| !have.iter().any(|y| y == *x))
            .collect();
        assert!(gone.is_empty(), "{name} has none of {gone:?}");
    }
}

// New names in modules a sandbox lets in are in every sandbox. Check them against
// steel_vm/sandbox.rs, then `STEEL_BLESS=1` writes the new list. The list is made with
// `sync` and `jit2`, so other builds only check for added names.
#[test]
fn names_a_sandbox_lets_in_are_known() {
    let engine = Engine::new();
    let mut allowed: Vec<String> = Vec::new();
    for (module_name, module) in engine.builtin_modules().inner().iter() {
        let Some(policy @ Policy::All(_)) = policy(module_name) else {
            continue;
        };
        for name in module.names() {
            if policy.change_for(&name, Capabilities::NONE).is_none() {
                allowed.push(format!("{module_name} {name}"));
            }
        }
    }
    allowed.sort();
    let allowed = allowed.join("\n") + "\n";

    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/src/tests/sandbox_allowed.txt");
    let full_build = cfg!(all(feature = "sync", feature = "jit2"));
    if std::env::var_os("STEEL_BLESS").is_some() {
        assert!(full_build, "bless with the sync and jit2 features");
        std::fs::write(path, &allowed).unwrap();
        return;
    }
    let known = std::fs::read_to_string(path).expect("run with STEEL_BLESS=1");
    let added: Vec<_> = allowed
        .lines()
        .filter(|x| !known.lines().any(|y| y == *x))
        .collect();
    let mut removed: Vec<_> = known
        .lines()
        .filter(|x| !allowed.lines().any(|y| y == *x))
        .collect();
    if !full_build {
        removed.clear();
    }
    assert!(
        added.is_empty() && removed.is_empty(),
        "names sandboxes let in changed (see this test): added {added:?}, removed {removed:?}"
    );
}

#[test]
fn every_engine_has_the_same_names_in_the_same_places() {
    // Every set of capabilities uses one boot image
    let layout = |engine: &Engine| {
        let globals = engine
            .virtual_machine
            .compiler
            .read()
            .symbol_map
            .values()
            .clone();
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

#[test]
fn each_capability_opens_only_its_functions() {
    let manifest = concat!(env!("CARGO_MANIFEST_DIR"), "/Cargo.toml");
    let reads_files = format!("(path-exists? {manifest:?})");

    let mut files = Engine::with_config(EngineConfig {
        capabilities: Capabilities::FILES,
        ..EngineConfig::new_sandboxed()
    });
    assert_eq!(last_value(&mut files, &reads_files), SteelVal::BoolV(true));
    let error = error_message(&mut files, "(command-line)");
    assert!(error.contains("to know about the host"), "{error}");

    let mut no_files = Engine::with_config(EngineConfig {
        capabilities: Capabilities::ALL.without(Capabilities::FILES),
        ..EngineConfig::default()
    });
    let error = error_message(&mut no_files, &reads_files);
    assert!(error.contains("the file system"), "{error}");
    let error = error_message(&mut no_files, &format!("(require {manifest:?})"));
    assert!(error.contains("can't require files"), "{error}");
    assert!(matches!(
        last_value(&mut no_files, "(command-line)"),
        SteelVal::ListV(_)
    ));

    let mut macros = Engine::with_config(EngineConfig {
        macro_capabilities: Capabilities::ENVIRONMENT,
        ..EngineConfig::new_sandboxed()
    });
    let value = last_value(
        &mut macros,
        "(define-syntax (args stx) (datum->syntax stx (list? (command-line)))) (args)",
    );
    assert_eq!(value, SteelVal::BoolV(true));
    let error = error_message(&mut macros, "(command-line)");
    assert!(error.contains("to know about the host"), "{error}");
}

#[test]
fn a_sandboxed_engine_cannot_require_files() {
    let mut engine = Engine::new_sandboxed();
    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/Cargo.toml");

    for program in [
        format!("(require {path:?})"),
        format!("(eval '(require {path:?}))"),
        format!("(eval-string {:?})", format!("(require {path:?})")),
        "(require \"Cargo.toml\")".to_string(),
    ] {
        let error = error_message(&mut engine, &program);
        assert!(error.contains("can't require files"), "{program}: {error}");
        assert!(
            !error.contains("[package]"),
            "{program} read the file: {error}"
        );
    }
}

#[test]
fn a_sandboxed_engine_requires_registered_modules() {
    let mut engine = Engine::new_sandboxed();
    engine.register_steel_module(
        "sandbox/helper".to_string(),
        "(provide twice) (define (twice x) (* 2 x))".to_string(),
    );
    let value = last_value(&mut engine, "(require \"sandbox/helper\") (twice 21)");
    assert_eq!(value, SteelVal::IntV(42));
}

struct OneModuleLoader;

impl ModuleLoader for OneModuleLoader {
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
    engine.set_module_loader(OneModuleLoader);
    assert_eq!(
        last_value(&mut engine, "(require \"one.scm\") one"),
        SteelVal::IntV(1)
    );

    engine.clear_module_loader();
    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/Cargo.toml");
    let error = error_message(&mut engine, &format!("(require {path:?})"));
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
        let error = error_message(&mut engine, call);
        assert!(error.contains("sandboxed engine"), "{call}: {error}");
    }

    for program in [
        "(require-builtin steel/meta) (env-var \"HOME\")",
        "(require-builtin steel/process) (command \"true\" '())",
        "(require-builtin steel/memory) (memory-profile-start!)",
    ] {
        let error = error_message(&mut engine, program);
        assert!(error.contains("sandboxed engine"), "{program}: {error}");
    }

    // The network functions are there in a sandbox, but raise
    let error = error_message(
        &mut engine,
        "(require-builtin steel/tcp) (tcp-connect \"localhost:1\")",
    );
    assert!(error.contains("the network"), "{error}");
}

#[test]
fn macros_of_a_sandboxed_engine_cannot_read_the_environment() {
    let mut engine = Engine::new_sandboxed();
    let error = error_message(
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
        (
            "(with-handler (lambda (e) 'caught) (error \"no\"))",
            SteelVal::SymbolV("caught".into()),
        ),
        ("(hash-ref (hash 'a 1) 'a)", SteelVal::IntV(1)),
        #[cfg(feature = "sync")]
        (
            "(thread-join! (spawn-native-thread (lambda () 5)))",
            SteelVal::IntV(5),
        ),
    ] {
        assert_eq!(last_value(&mut engine, program), expected, "{program}");
    }
}

// The VM and the JIT trust bytecode, which these can make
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
        let error = error_message(&mut engine, call);
        assert!(error.contains("sandboxed engine"), "{call}: {error}");
    }
    assert_eq!(
        last_value(
            &mut engine,
            "((deserialize-value (serialize-value (lambda (x) (+ x 1)))) 1)"
        ),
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
        let error = error_message(&mut engine, call);
        assert!(error.contains("sandboxed engine"), "{call}: {error}");
    }
    let error = error_message(
        &mut Engine::new(),
        "(%module-get% %-builtin-module-steel/hash 'sandbox-mark)",
    );
    assert!(error.contains("sandbox-mark"), "{error}");
}

#[test]
fn code_cannot_look_for_files() {
    let manifest = concat!(env!("CARGO_MANIFEST_DIR"), "/Cargo.toml");
    let exists = format!("(#%module-exists? {manifest:?})");
    for mut engine in [Engine::new(), Engine::new_sandboxed()] {
        assert_eq!(last_value(&mut engine, &exists), SteelVal::BoolV(false));
        assert_eq!(
            last_value(&mut engine, "(#%path-up \"Cargo.toml\")"),
            SteelVal::BoolV(false)
        );
        assert_eq!(
            last_value(&mut engine, "(null? (#%glob \"*\"))"),
            SteelVal::BoolV(true)
        );
        assert_eq!(
            last_value(&mut engine, "(null? (#%glob \"../../*\"))"),
            SteelVal::BoolV(true)
        );
    }
}

#[test]
fn bad_arguments_to_internal_hooks_are_errors() {
    for mut engine in [Engine::new(), Engine::new_sandboxed()] {
        let error = error_message(
            &mut engine,
            "(struct Foo (a)) (#%vtable-update-entry! struct:Foo 7 (hash)) ((Foo 1) 2)",
        );
        assert!(error.contains("no procedure found"), "{error}");
    }
    let error = error_message(&mut Engine::new(), "(#%snapshot-stacks 1)");
    assert!(error.contains("CallStackCapture"), "{error}");
}

#[test]
fn bad_arguments_are_errors() {
    let mut engine = Engine::new_sandboxed();
    for (call, expected) in [
        ("(assert! #f)", "assert!"),
        (
            "(require-builtin steel/random) (rng->gen-range 5 1)",
            "rng->gen-range",
        ),
        (
            "(require-builtin steel/time) (local-time/now! \"%Q\")",
            "local-time/now!",
        ),
        ("(receivers-select)", "receivers-select"),
        ("(#%macro-case-bindings \"nope\")", "#%macro-case-bindings"),
        (
            "(load-from-module! %-builtin-module-steel/base \"nope\")",
            "nope",
        ),
        ("(%module-get% %-builtin-module-steel/base 'nope)", "nope"),
        ("(raise-error)", "raise-error"),
        ("(iter-next!)", "iter-next!"),
        ("(attach-contract-struct!)", "attach-contract-struct!"),
        (
            "(attach-contract-struct! (lambda (x) x))",
            "attach-contract-struct!",
        ),
        ("(get-contract-struct)", "get-contract-struct"),
        ("(make-struct-type 'foo -1)", "make-struct-type"),
        ("(make-struct-type 'foo 100000000)", "make-struct-type"),
    ] {
        let error = error_message(&mut engine, call);
        assert!(error.contains(expected), "{call}: {error}");
        assert!(!error.contains("sandboxed engine"), "{call}: {error}");
    }
}

#[test]
fn what_would_abort_the_host_is_an_error() {
    let mut engine = Engine::new_sandboxed();
    for (call, expected) in [
        (
            "(define (nest n acc) (if (= n 0) acc (nest (- n 1) (list acc))))
             (value->jsexpr-string (nest 100000 '()))",
            "nested more than 512 deep",
        ),
        ("(make-vector 99999999999 0)", "make-vector"),
        ("(make-string 99999999999 #\\a)", "make-string"),
        ("(range 0 99999999999)", "range"),
        ("(range-vec 0 99999999999)", "range-vec"),
        ("(make-bytes 99999999999)", "make-bytes"),
    ] {
        let error = error_message(&mut engine, call);
        assert!(error.contains(expected), "{call}: {error}");
        assert!(!error.contains("sandboxed engine"), "{call}: {error}");
    }
    assert_eq!(
        last_value(&mut engine, "(value->jsexpr-string (list (list 1)))"),
        SteelVal::StringV("[[1]]".into())
    );
}

#[test]
fn structs_of_one_engine_dont_change_another() {
    let mut host = Engine::new();
    host.run("(struct Point (x y))").unwrap();
    let matched = "(match (Point 1 2) [(Point a b) (list a b)])";
    let before = host.run(matched).unwrap();

    let mut sandbox = Engine::new_sandboxed();
    sandbox.run("(struct Point (y x))").unwrap();
    sandbox
        .run("(#%record-struct-info! 'Point '(q) #f)")
        .unwrap();

    assert_eq!(host.run(matched).unwrap(), before);
    assert_eq!(
        sandbox
            .run("(match (Point 1 2) [(Point a b) (list a b)])")
            .unwrap(),
        before
    );
}

fn assert_replaced_in_sandbox(names: &[(&str, &str)]) {
    let (sandboxed, host) = (Engine::new_sandboxed(), Engine::new());
    let value = |engine: &Engine, module: &str, name: &str| {
        engine
            .builtin_modules()
            .get(module)
            .unwrap()
            .try_get_ref(name)
            .unwrap()
    };
    for (module, name) in names {
        let replaced = !value(&sandboxed, module, name).ptr_eq(&value(&host, module, name));
        assert!(replaced, "{module} {name} is the host's");
    }
}

#[test]
fn the_host_stdin_is_not_read() {
    assert_replaced_in_sandbox(&[
        ("steel/ports", "stdin"),
        ("steel/ports", "#%default-input-port"),
        ("steel/io", "read-to-string"),
    ]);
    // What the replacements return. A test runner's stdin can be empty too, so these
    // don't show the host's stdin isn't read.
    let mut engine = Engine::new_sandboxed();
    assert_eq!(
        last_value(&mut engine, "(eof-object? (read-line (stdin)))"),
        SteelVal::BoolV(true)
    );
    assert_eq!(
        last_value(&mut engine, "(eof-object? (read-char))"),
        SteelVal::BoolV(true)
    );
    assert_eq!(
        last_value(&mut engine, "(read-to-string)"),
        SteelVal::StringV("".into())
    );
}

#[test]
fn the_transformer_host_is_not_left_for_another_engine() {
    let mut first = Engine::new_sandboxed();
    let error = error_message(
        &mut first,
        "(#%set-transformer-host! (mutable-vector 1 2 3))",
    );
    assert!(error.contains("only available while"), "{error}");
    drop(first);
    let mut second = Engine::new_sandboxed();
    let error = error_message(&mut second, "(#%transformer-host)");
    assert!(error.contains("no transformer is running"), "{error}");
    last_value(
        &mut second,
        "(require (for-syntax \"steel/require-transform\"))
         (define-syntax mine
           (make-require-transformer (lambda (stx) (expand-import #'(only-in \"steel/lists\" list)))))
         (require (mine))",
    );
}

#[test]
fn the_module_context_does_not_look_at_files() {
    let mut engine = Engine::new_sandboxed();
    let here = std::env::current_dir().unwrap();
    for name in ["Cargo.toml", "no-such-file.toml"] {
        let path = here.join(name).to_string_lossy().into_owned();
        let found = last_value(
            &mut engine,
            &format!("(#%push-module-context {path:?}) (current-module-relative)"),
        );
        assert_eq!(found, SteelVal::StringV(path.as_str().into()));
        last_value(&mut engine, "(#%pop-module-context)");
    }
}

#[test]
fn output_does_not_reach_the_host() {
    assert_replaced_in_sandbox(&[
        ("steel/ports", "stdout"),
        ("steel/ports", "#%default-output-port"),
        ("steel/ports", "#%default-error-port"),
        ("steel/io", "stdout-simple-displayln"),
        ("#%private/steel/primitives", "%string->render-markdown"),
    ]);
    let mut engine = Engine::new_sandboxed();
    // The replaced ports take writes without an error
    last_value(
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
        let error = error_message(&mut engine, program);
        assert!(
            error.contains("cannot use this function"),
            "{program}: {error}"
        );
    }
    assert_eq!(
        last_value(&mut engine, "(thread/available-parallelism)"),
        SteelVal::IntV(1)
    );
    assert_eq!(
        last_value(
            &mut engine,
            "(define out (open-output-string))
             (parameterize ([current-output-port out]) (display \"mine\"))
             (get-output-string out)"
        ),
        SteelVal::StringV("mine".into())
    );
}

#[test]
fn terminal_is_hidden() {
    assert_replaced_in_sandbox(&[
        ("#%private/steel/text", "terminal-columns"),
        ("#%private/steel/text", "stdout-terminal?"),
    ]);
    let mut engine = Engine::new_sandboxed();
    assert_eq!(
        last_value(
            &mut engine,
            "(require-builtin #%private/steel/text)
             (list (terminal-columns) (stdout-terminal?))"
        ),
        last_value(&mut engine, "(list #false #false)")
    );
}
