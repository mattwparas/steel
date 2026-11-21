// Every process-wide value (statics with interior mutability, thread-locals) in
// steel-core and steel-parser is declared with `process_state!`, which says
// what a boot image does about it (see `steel_parser::process_state`). This
// checks that none is declared without it, and that every entry the runtime
// acts on is in its file's `PROCESS_STATE` list and those lists in `entries()`.

use std::collections::BTreeSet;
use std::path::Path;

// Kinds the runtime acts on, which have entries
const LISTED: [&str; 3] = ["Saved", "PerCompile", "Cache"];

// Types a static can have without being able to change
const PLAIN: [&str; 21] = [
    // The `PROCESS_STATE` lists
    "steel_parser",
    "crate",
    "process_state",
    "Entry",
    "str",
    "bool",
    "char",
    "u8",
    "u16",
    "u32",
    "u64",
    "u128",
    "usize",
    "i8",
    "i16",
    "i32",
    "i64",
    "i128",
    "isize",
    "f32",
    "f64",
];

struct Declared {
    name: String,
    kind: String,
    flags: Vec<String>,
}

// Comments out, so commented-out code isn't counted. Strings are kept, but
// skipped over so a `//` or `/*` in one isn't taken for a comment
fn without_comments(source: &str) -> String {
    let mut out = String::with_capacity(source.len());
    let mut rest = source;
    while !rest.is_empty() {
        let raw = rest
            .strip_prefix('r')
            .map(|after| after.len() - after.trim_start_matches('#').len());
        let string = if let Some(hashes) = raw.filter(|h| rest[1 + h..].starts_with('"')) {
            let close = format!("\"{}", "#".repeat(hashes));
            Some(
                2 + hashes
                    + rest[2 + hashes..]
                        .find(&close)
                        .map(|i| i + close.len())
                        .unwrap_or(0),
            )
        } else if rest.starts_with("'\"'") {
            Some(3)
        } else if rest.starts_with('"') {
            let mut escaped = false;
            rest[1..].char_indices().find_map(|(i, c)| {
                let end = c == '"' && !escaped;
                escaped = c == '\\' && !escaped;
                end.then_some(i + 2)
            })
        } else {
            None
        };
        // An identifier ending in `r` isn't a raw string
        let after_word = out.ends_with(|c: char| c.is_alphanumeric() || c == '_');
        if let Some(len) = string.filter(|_| !(raw.is_some() && after_word)) {
            out.push_str(&rest[..len.min(rest.len())]);
            rest = &rest[len.min(rest.len())..];
        } else if let Some(after) = rest.strip_prefix("//") {
            let end = after.find('\n').unwrap_or(after.len());
            rest = &after[end..];
        } else if let Some(after) = rest.strip_prefix("/*") {
            let end = after.find("*/").map(|i| i + 2).unwrap_or(after.len());
            out.extend(after[..end].chars().filter(|c| *c == '\n'));
            rest = &after[end..];
        } else {
            let c = rest.chars().next().unwrap();
            out.push(c);
            rest = &rest[c.len_utf8()..];
        }
    }
    out
}

// Where the block opened at `open` closes
fn closing(source: &str, open: usize) -> usize {
    let mut depth = 0;
    for (i, c) in source[open..].char_indices() {
        match c {
            '{' => depth += 1,
            '}' => {
                depth -= 1;
                if depth == 0 {
                    return open + i;
                }
            }
            _ => {}
        }
    }
    source.len()
}

// The spans of `<marker> {` blocks
fn blocks(source: &str, marker: &str) -> Vec<(usize, usize)> {
    let mut spans = Vec::new();
    let mut at = 0;
    while let Some(start) = source[at..].find(marker) {
        let start = at + start;
        let after = source[start + marker.len()..].trim_start();
        if !after.starts_with('{') {
            at = start + marker.len();
            continue;
        }
        let open = source.len() - after.len();
        let close = closing(source, open);
        spans.push((start, close));
        at = close;
    }
    spans
}

fn identifier(text: &str) -> String {
    text.chars()
        .take_while(|c| c.is_ascii_alphanumeric() || *c == '_')
        .collect()
}

// `static NAME: Type =`: the name and type of each, with where it starts
fn statics(source: &str) -> Vec<(usize, String, String)> {
    let mut found = Vec::new();
    let mut at = 0;
    while let Some(i) = source[at..].find("static ") {
        let start = at + i;
        at = start + "static ".len();
        // A whole word, not `'static`
        if source[..start].ends_with(|c: char| c.is_alphanumeric() || c == '_' || c == '\'') {
            continue;
        }
        let rest = &source[at..];
        let name = identifier(rest);
        let after = rest[name.len()..].trim_start();
        if name.is_empty() || !after.starts_with(':') {
            continue;
        }
        let ty = after[1..]
            .split(['=', ';'])
            .next()
            .unwrap_or("")
            .trim()
            .to_string();
        found.push((start, name, ty));
    }
    found
}

fn plain(ty: &str) -> bool {
    ty.replace("'static", "")
        .split(|c: char| !(c.is_alphanumeric() || c == '_'))
        .filter(|word| !word.is_empty())
        .all(|word| PLAIN.contains(&word))
}

// What a file declares with `process_state!`, and the statics it declares
// without it that can change
fn census(source: &str) -> (Vec<Declared>, Vec<String>) {
    let source = without_comments(source);
    let macros = blocks(&source, "process_state!");
    let thread_locals = blocks(&source, "thread_local!");
    let inside =
        |at: usize, spans: &[(usize, usize)]| spans.iter().any(|(a, b)| *a <= at && at <= *b);

    let mut declared = Vec::new();
    for (a, b) in &macros {
        let block = &source[*a..*b];
        let mut at = 0;
        while let Some(i) = block[at..].find("#[state(") {
            let start = at + i + "#[state(".len();
            let end = start + block[start..].find(')').unwrap();
            let mut words = block[start..end].split(',').map(|w| w.trim().to_string());
            let kind = words.next().unwrap();
            let flags = words.collect();
            let (_, name, _) = statics(&block[end..]).into_iter().next().unwrap();
            declared.push(Declared { name, kind, flags });
            at = end;
        }
    }

    let undeclared = statics(&source)
        .into_iter()
        .filter(|(at, _, ty)| !inside(*at, &macros) && (inside(*at, &thread_locals) || !plain(ty)))
        .map(|(_, name, _)| name)
        .collect();
    (declared, undeclared)
}

fn walk(dir: &Path, root: &Path, prefix: &str, out: &mut Vec<(String, String)>) {
    let mut entries: Vec<_> = std::fs::read_dir(dir)
        .unwrap()
        .filter_map(|e| e.ok())
        .collect();
    entries.sort_by_key(|e| e.path());
    for entry in entries {
        let path = entry.path();
        if path.is_dir() {
            walk(&path, root, prefix, out);
        } else if path.extension().is_some_and(|e| e == "rs") {
            let relative = path
                .strip_prefix(root)
                .unwrap()
                .to_string_lossy()
                .replace('\\', "/");
            out.push((
                format!("{prefix}{relative}"),
                std::fs::read_to_string(&path).unwrap(),
            ));
        }
    }
}

fn sources() -> Vec<(String, String)> {
    let core = Path::new(env!("CARGO_MANIFEST_DIR")).join("src");
    let parser = Path::new(env!("CARGO_MANIFEST_DIR")).join("../steel-parser/src");
    let mut found = Vec::new();
    walk(&core, &core, "", &mut found);
    walk(&parser, &parser, "steel-parser/", &mut found);
    // The macro's own file and this one only talk about it
    found.retain(|(file, _)| {
        file != "steel-parser/process_state.rs" && file != "tests/process_state_census.rs"
    });
    found
}

// `file!()` as the census names files
fn short(file: &str) -> String {
    let file = file.replace('\\', "/");
    if let Some(i) = file.find("steel-parser/src/") {
        format!("steel-parser/{}", &file[i + "steel-parser/src/".len()..])
    } else if let Some(i) = file.find("steel-core/src/") {
        file[i + "steel-core/src/".len()..].to_string()
    } else {
        file
    }
}

#[test]
fn every_process_wide_value_is_declared_with_its_kind() {
    let mut undeclared = Vec::new();
    let mut expected = BTreeSet::new();
    let mut kinds = BTreeSet::new();
    for (file, source) in sources() {
        let (declared, missing) = census(&source);
        undeclared.extend(missing.into_iter().map(|name| format!("{file}: {name}")));
        for d in declared {
            kinds.insert(d.kind.clone());
            if LISTED.contains(&d.kind.as_str()) && !d.flags.iter().any(|f| f == "local") {
                expected.insert((file.clone(), d.name, d.kind));
            }
        }
    }
    assert!(
        undeclared.is_empty(),
        "process-wide values not declared with `process_state!` (say what a boot image does about them): {undeclared:?}"
    );
    assert!(kinds.contains("Saved") && kinds.contains("Runtime"));

    let listed: BTreeSet<(String, String, String)> = crate::process_state::entries()
        .map(|entry| {
            (
                short(entry.file),
                entry.name.to_string(),
                format!("{:?}", entry.kind),
            )
        })
        .collect();
    let unlisted: Vec<_> = expected.difference(&listed).collect();
    let extra: Vec<_> = listed.difference(&expected).collect();
    assert!(
        unlisted.is_empty() && extra.is_empty(),
        "entries not in their file's `PROCESS_STATE` (or that file's list not in `process_state::entries`): {unlisted:?}\n\
         listed but not declared so: {extra:?}"
    );

    let paths: BTreeSet<&str> = crate::process_state::entries()
        .map(|entry| entry.path)
        .collect();
    assert_eq!(
        paths.len(),
        crate::process_state::entries().count(),
        "two entries share a path"
    );
}

#[test]
fn statics_outside_the_macro_are_found() {
    let source = r#"
        static PLAIN: &[(&str, usize)] = &[];
        static ONCE: std::sync::Once = std::sync::Once::new();
        thread_local! {
            static SCRATCH: Vec<u8> = Vec::new();
        }
        steel_parser::process_state! {
            #[state(PerCompile)]
            static DECLARED: AtomicBool = AtomicBool::new(false);
            #[state(Cache, local)]
            thread_local! {
                static TABLE: RefCell<Vec<u8>> = RefCell::new(Vec::new());
            }
        }
        // static COMMENTED: Mutex<()> = Mutex::new(());
        fn f(_: &'static str) {}
    "#;
    let (declared, undeclared) = census(source);
    assert_eq!(undeclared, ["ONCE", "SCRATCH"]);
    let declared: Vec<_> = declared
        .iter()
        .map(|d| (d.name.as_str(), d.kind.as_str(), d.flags.clone()))
        .collect();
    assert_eq!(
        declared,
        [
            ("DECLARED", "PerCompile", vec![]),
            ("TABLE", "Cache", vec!["local".to_string()])
        ]
    );
}
