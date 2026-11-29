// Requiring a module again after a module it requires changed on disk. These
// are real files since their modification times are what is tested.

use crate::rvals::SteelVal;
use crate::steel_vm::engine::Engine;
use std::path::{Path, PathBuf};
use std::time::{Duration, SystemTime};

struct Dir(PathBuf);

impl Dir {
    fn new(name: &str) -> Self {
        let dir = std::env::temp_dir().join(format!(
            "steel-module-reload-{}-{}",
            std::process::id(),
            name
        ));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).unwrap();
        Dir(std::fs::canonicalize(dir).unwrap())
    }

    fn write(&self, file: &str, source: &str) {
        std::fs::write(self.0.join(file), source).unwrap();
    }

    // Rewrites `file` with a modification time that's later than any before,
    // so the change shows however coarse the file system's times are
    fn edit(&self, file: &str, source: &str, step: u64) {
        let path = self.0.join(file);
        std::fs::write(&path, source).unwrap();
        let later = SystemTime::now() + Duration::from_secs(60 * step);
        std::fs::File::options()
            .write(true)
            .open(&path)
            .unwrap()
            .set_modified(later)
            .unwrap();
    }

    fn path(&self, file: &str) -> PathBuf {
        self.0.join(file)
    }
}

impl Drop for Dir {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

fn last(values: Vec<SteelVal>) -> SteelVal {
    values.into_iter().last().unwrap()
}

fn require_and_call(engine: &mut Engine, path: &Path, call: &str) -> SteelVal {
    last(
        engine
            .run(format!("(require \"{}\") ({call})", path.display()))
            .unwrap_or_else(|e| panic!("requiring {} again failed: {e}", path.display())),
    )
}

fn leaf(value: i32) -> String {
    format!("(provide leaf-value) (define leaf-value {value})")
}

// Used to fail with "Variable re defined within the top level definition:
// __module-..." since the dependent was compiled and emitted twice
#[test]
fn dependent_of_an_edited_module() {
    let dir = Dir::new("dependent");
    dir.write("leaf.scm", &leaf(1));
    dir.write(
        "parent.scm",
        "(require \"leaf.scm\") (provide parent-value) (define (parent-value) (+ leaf-value 100))",
    );

    let mut engine = Engine::new();
    let parent = dir.path("parent.scm");
    assert_eq!(
        require_and_call(&mut engine, &parent, "parent-value"),
        SteelVal::IntV(101)
    );

    for step in 1..4 {
        dir.edit("leaf.scm", &leaf(step + 1), step as u64);
        assert_eq!(
            require_and_call(&mut engine, &parent, "parent-value"),
            SteelVal::IntV(step as isize + 101)
        );
    }
}

#[test]
fn chain_of_dependents() {
    let dir = Dir::new("chain");
    dir.write("leaf.scm", &leaf(1));
    dir.write(
        "middle.scm",
        "(require \"leaf.scm\") (provide middle-value) (define (middle-value) (* leaf-value 10))",
    );
    dir.write(
        "top.scm",
        "(require \"middle.scm\") (provide top-value) (define (top-value) (+ (middle-value) 1))",
    );

    let mut engine = Engine::new();
    let top = dir.path("top.scm");
    assert_eq!(
        require_and_call(&mut engine, &top, "top-value"),
        SteelVal::IntV(11)
    );

    dir.edit("leaf.scm", &leaf(2), 1);
    assert_eq!(
        require_and_call(&mut engine, &top, "top-value"),
        SteelVal::IntV(21)
    );

    // The middle module itself changing
    dir.edit(
        "middle.scm",
        "(require \"leaf.scm\") (provide middle-value) (define (middle-value) (* leaf-value 100))",
        2,
    );
    assert_eq!(
        require_and_call(&mut engine, &top, "top-value"),
        SteelVal::IntV(201)
    );
}

// A dependent with no provides takes the branch that recompiles a stale cached
// copy, which the fix must not skip
#[test]
fn dependent_without_provides() {
    let dir = Dir::new("no-provides");
    dir.write("leaf.scm", &leaf(1));
    dir.write("quiet.scm", "(require \"leaf.scm\") (define unused (+ leaf-value 1))");

    let mut engine = Engine::new();
    let quiet = dir.path("quiet.scm");
    engine
        .run(format!("(require \"{}\")", quiet.display()))
        .unwrap();

    dir.edit("leaf.scm", &leaf(2), 1);
    engine
        .run(format!("(require \"{}\")", quiet.display()))
        .unwrap();

    let leaf_path = dir.path("leaf.scm");
    assert_eq!(
        require_and_call(&mut engine, &leaf_path, "(lambda () leaf-value)"),
        SteelVal::IntV(2)
    );
}
