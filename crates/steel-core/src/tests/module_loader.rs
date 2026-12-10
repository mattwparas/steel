use std::collections::HashMap;
use std::sync::{Arc, Mutex};

use crate::compiler::modules::ModuleLoader;
use crate::rvals::SteelVal;
use crate::steel_vm::engine::Engine;

// A console-like file system in memory: absolute ids, relative specs resolved against the
// requiring module's directory. Records every resolve it's asked.
#[derive(Clone, Default)]
struct Files {
    files: Arc<Mutex<HashMap<String, String>>>,
    asked: Arc<Mutex<Vec<(Option<String>, String)>>>,
}

impl Files {
    fn put(&self, id: &str, source: &str) {
        self.files
            .lock()
            .unwrap()
            .insert(id.to_string(), source.to_string());
    }
}

impl ModuleLoader for Files {
    fn resolve(&self, from: Option<&str>, spec: &str) -> Option<String> {
        self.asked
            .lock()
            .unwrap()
            .push((from.map(str::to_string), spec.to_string()));
        let id = if spec.starts_with('/') {
            spec.to_string()
        } else {
            let dir = from.and_then(|x| x.rsplit_once('/')).map_or("", |x| x.0);
            format!("{dir}/{spec}")
        };
        self.files.lock().unwrap().contains_key(&id).then_some(id)
    }

    fn read(&self, id: &str) -> std::io::Result<String> {
        self.files.lock().unwrap().get(id).cloned().ok_or_else(|| {
            std::io::Error::new(std::io::ErrorKind::NotFound, format!("no file {id}"))
        })
    }
}

fn console() -> (Engine, Files) {
    let files = Files::default();
    files.put(
        "/system/lib/kit.scm",
        r#"(require "util.scm")
           (provide kit-name kit-double)
           (define kit-name "kit")
           (define (kit-double x) (util-twice x))"#,
    );
    files.put(
        "/system/lib/util.scm",
        r#"(provide util-twice)
           (define (util-twice x) (* 2 x))"#,
    );
    files.put(
        "/ram/prog/shapes.scm",
        r#"(provide square)
           (define (square x) (* x x))"#,
    );
    let mut engine = Engine::new();
    engine.set_module_loader(files.clone());
    (engine, files)
}

fn last(values: Vec<SteelVal>) -> SteelVal {
    values.into_iter().last().unwrap()
}

#[test]
fn requires_go_to_the_loader() {
    let (mut engine, files) = console();
    let value = engine
        .compile_and_run_raw_program_with_path(
            r#"(require "shapes.scm")
               (require "/system/lib/kit.scm")
               (require "steel/result")
               (require (prefix-in k: "/system/lib/kit.scm"))
               (list (square 3) (kit-double 5) kit-name k:kit-name (Ok->value (Ok 1)))"#,
            "/ram/prog/main.scm".into(),
        )
        .unwrap();
    assert_eq!(
        last(value).to_string(),
        r#"(9 10 "kit" "kit" 1)"#.to_string()
    );

    let asked = files.asked.lock().unwrap().clone();
    // Relative requires come back with the requiring module's id, the library's own included
    let from = |x: &str| Some(x.to_string());
    assert!(asked.contains(&(from("/ram/prog/main.scm"), "shapes.scm".to_string())));
    assert!(asked.contains(&(from("/system/lib/kit.scm"), "util.scm".to_string())));
    // Steel's own modules never reach it
    assert!(!asked.iter().any(|(_, spec)| spec == "steel/result"));

    // The loader's ids are the modules' names
    let modules = engine.modules();
    assert!(modules.contains_key(std::path::Path::new("/system/lib/util.scm")));
    assert!(modules.contains_key(std::path::Path::new("/ram/prog/shapes.scm")));
}

#[test]
fn modules_added_or_changed_later_are_seen() {
    let (mut engine, files) = console();
    engine
        .compile_and_run_raw_program_with_path(
            r#"(require "/system/lib/kit.scm")"#,
            "/ram/prog/main.scm".into(),
        )
        .unwrap();

    files.put(
        "/system/lib/late.scm",
        r#"(provide late) (define late 'late)"#,
    );
    let value = engine
        .compile_and_run_raw_program_with_path(
            r#"(require "/system/lib/late.scm") late"#,
            "/ram/prog/main.scm".into(),
        )
        .unwrap();
    assert_eq!(last(value).to_string(), "late");

    // A module that changed is compiled again, and so is one requiring it
    files.put(
        "/system/lib/util.scm",
        r#"(provide util-twice)
           (define (util-twice x) (* 20 x))"#,
    );
    let value = engine
        .compile_and_run_raw_program_with_path(
            r#"(require "/system/lib/kit.scm") (kit-double 5)"#,
            "/ram/prog/main.scm".into(),
        )
        .unwrap();
    assert_eq!(last(value), SteelVal::IntV(100));
}

#[test]
fn eval_and_pathless_code_require_from_the_base() {
    let (mut engine, files) = console();
    // Without a base there is no requiring module, so a relative spec finds nothing
    assert!(engine.run(r#"(require "shapes.scm")"#).is_err());
    assert_eq!(
        files.asked.lock().unwrap().last().unwrap(),
        &(None, "shapes.scm".to_string())
    );

    engine.set_require_base(Some("/ram/prog/main.scm"));
    let value = engine
        .run(r#"(require "shapes.scm") (square 4)"#)
        .unwrap();
    assert_eq!(last(value), SteelVal::IntV(16));

    let value = engine
        .run(r#"(eval-string "(require \"shapes.scm\") (set! result (square 5))") result"#.replace(
            "(eval-string",
            "(define result 0) (eval-string",
        ))
        .unwrap();
    assert_eq!(last(value), SteelVal::IntV(25));
}

#[test]
fn the_disk_is_never_used() {
    let (mut engine, _) = console();
    // A real file relative to the working directory, which a plain engine would load
    let on_disk = "src/tests/success/numbers.scm";
    assert!(std::path::Path::new(on_disk).is_file());
    let err = engine
        .compile_and_run_raw_program_with_path(
            format!(r#"(require "{on_disk}")"#),
            "/ram/prog/main.scm".into(),
        )
        .unwrap_err()
        .to_string();
    assert!(err.contains("the module loader has none"), "{err}");
    assert!(err.contains("/ram/prog/main.scm"), "{err}");

    // Nor for the requiring file's own location
    let err = engine
        .compile_and_run_raw_program_with_path(
            r#"(require "numbers.scm")"#,
            std::path::PathBuf::from(on_disk),
        )
        .unwrap_err()
        .to_string();
    assert!(err.contains("the module loader has none"), "{err}");
}

#[test]
fn read_errors_are_reported() {
    struct Broken;
    impl ModuleLoader for Broken {
        fn resolve(&self, _: Option<&str>, spec: &str) -> Option<String> {
            Some(format!("/broken/{spec}"))
        }
        fn read(&self, id: &str) -> std::io::Result<String> {
            Err(std::io::Error::new(
                std::io::ErrorKind::PermissionDenied,
                format!("cannot read {id}"),
            ))
        }
    }
    let mut engine = Engine::new();
    engine.set_module_loader(Broken);
    let err = engine
        .run(r#"(require "a.scm")"#)
        .unwrap_err()
        .to_string();
    assert!(err.contains("cannot read /broken/a.scm"), "{err}");

    // And without the loader, the disk again
    engine.clear_module_loader();
    let err = engine
        .run(r#"(require "no-such-module-here.scm")"#)
        .unwrap_err()
        .to_string();
    assert!(err.contains("no file beside"), "{err}");
}
