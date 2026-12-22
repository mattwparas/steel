// Memory profiling by module and compiler stage (crate::memory_profile,
// with the memory-profile feature), and what modules cost under a budget.
// Profiling is process-wide, so one test starts it and the others only read
// budgets.

#[cfg(feature = "memory-profile")]
use crate::memory_profile;
use crate::rvals::SteelVal;
use crate::steel_vm::engine::Engine;

// An engine with `n` registered one-function modules, and a program
// requiring them
fn modules(prefix: &str, n: usize) -> (Engine, String) {
    let mut engine = Engine::new();
    engine.set_memory_limit(None).unwrap();
    let mut text = String::new();
    for i in 0..n {
        engine.register_steel_module(
            format!("{prefix}/m{i}"),
            format!("(provide f{i}) (define (f{i}) {i})"),
        );
        text.push_str(&format!("(require \"{prefix}/m{i}\")\n"));
    }
    text.push_str("(define x 1)\n");
    (engine, text)
}

// What each required module costs. It was 1.9 MB before modules shared
// their imported macros' cases, and is about 0.33 MB now.
#[test]
fn each_required_module_costs_little() {
    let live = |n: usize| {
        let (mut engine, text) = modules("cost", n);
        engine.compile_and_run_raw_program(text).unwrap();
        engine.memory_budget().unwrap().live()
    };
    // The names these modules intern go in a table every engine shares,
    // which grows a few megabytes at a time and charges whichever engine is
    // compiling then. Compiled once before, the names are there already.
    live(11);
    let one = live(1);
    let eleven = live(11);
    let each = eleven.saturating_sub(one) / 10;
    assert!(
        each < 600 << 10,
        "each required module costs {} KiB",
        each >> 10
    );
}

#[cfg(feature = "memory-profile")]
fn get(hash: &SteelVal, key: &str) -> SteelVal {
    let SteelVal::HashMapV(map) = hash else {
        panic!("not a hash: {hash}");
    };
    map.get(&SteelVal::SymbolV(key.into()))
        .unwrap_or_else(|| panic!("no {key} in {hash}"))
        .clone()
}

#[cfg(feature = "memory-profile")]
fn int(value: SteelVal) -> usize {
    match value {
        SteelVal::IntV(n) => n as usize,
        other => panic!("not an int: {other}"),
    }
}

#[test]
#[cfg(feature = "memory-profile")]
fn the_profile_names_each_module_and_stage() {
    let (mut engine, text) = modules("tagged", 5);
    memory_profile::start(16 << 10).unwrap();
    engine.compile_and_run_raw_program(text).unwrap();
    memory_profile::stop();

    let profile = memory_profile::report();
    assert!(profile.live > 0 && profile.peak >= profile.live);
    for i in 0..5 {
        let module = format!("tagged/m{i}");
        let stages: Vec<&str> = profile
            .tags
            .iter()
            .filter(|row| row.module.as_deref() == Some(&module))
            .map(|row| row.stage.as_str())
            .collect();
        for stage in [memory_profile::EXPAND, memory_profile::PHASE1, memory_profile::MACROS] {
            assert!(stages.contains(&stage), "{module} has no {stage} row: {stages:?}");
        }
        let expand = profile
            .tags
            .iter()
            .find(|row| row.module.as_deref() == Some(&module) && row.stage == "expand")
            .unwrap();
        assert!(expand.live > 0 && expand.allocated >= expand.live);
    }
    assert!(profile
        .tags
        .iter()
        .any(|row| row.module.as_deref() == Some("<program>") && row.stage == "compile"));

    // The sampled sites name steel-core's own code, not the allocator's
    let sites = memory_profile::sites(4);
    assert!(!sites.is_empty());
    assert!(sites
        .iter()
        .all(|site| !site.frames.iter().any(|f| f.contains("memory_profile::imp"))));
    assert!(
        sites
            .iter()
            .any(|site| site.frames.iter().any(|f| f.contains("steel::") || f.contains("steel_parser::"))),
        "{:?}",
        &sites[..sites.len().min(5)]
    );

    // The same from Steel
    let mut engine = Engine::new();
    let values = engine
        .compile_and_run_raw_program(
            "(require \"steel/memory\")
             (memory-profile-start! 4096)
             (define kept (map (lambda (x) (list x x)) (range 0 2000)))
             (define profile (memory-profile))
             (memory-profile-stop!)
             (list profile (memory-profile-sites 3) (memory-usage))"
                .to_string(),
        )
        .unwrap();
    let SteelVal::ListV(results) = values.last().unwrap() else {
        panic!("{values:?}");
    };
    let profile = &results[0];
    assert!(int(get(profile, "live")) > 0);
    assert_eq!(int(get(profile, "sample-rate")), 4096);
    let SteelVal::ListV(tags) = get(profile, "tags") else {
        panic!("tags");
    };
    assert!(tags.iter().any(|row| {
        get(row, "module") == SteelVal::StringV("<program>".into())
            && get(row, "stage") == SteelVal::SymbolV("run".into())
            && int(get(row, "live")) > 0
    }));
    let SteelVal::ListV(sites) = &results[1] else {
        panic!("sites");
    };
    assert!(!sites.is_empty());
    // No budget on this engine
    assert_eq!(results[2], SteelVal::BoolV(false));
}

// What N required modules cost: `cargo nextest run ... module_cost_table --run-ignored all --no-capture`
#[test]
#[ignore]
fn module_cost_table() {
    for n in [1usize, 10, 20] {
        let (mut engine, text) = modules("table", n);
        let started = std::time::Instant::now();
        engine.compile_and_run_raw_program(text).unwrap();
        let elapsed = started.elapsed();
        let budget = engine.memory_budget().unwrap();
        eprintln!(
            "modules {n:>3}: live {:>6} KiB, peak {:>6} KiB, {elapsed:?}",
            budget.live() >> 10,
            budget.peak() >> 10
        );
    }
}

#[test]
fn the_memory_report_names_each_module() {
    let (mut engine, mut text) = modules("reported", 3);
    text.push_str("(require \"steel/memory\") (memory-report)");
    let values = engine.compile_and_run_raw_program(text).unwrap();
    let SteelVal::ListV(rows) = values.last().unwrap() else {
        panic!("{values:?}");
    };
    let row = |row: &SteelVal, key: &str| {
        let SteelVal::HashMapV(map) = row else {
            panic!("not a hash: {row}");
        };
        map.get(&SteelVal::SymbolV(key.into())).unwrap().clone()
    };
    let paths: Vec<String> = rows
        .iter()
        .map(|r| match row(r, "path") {
            SteelVal::StringV(s) => s.to_string(),
            other => panic!("{other}"),
        })
        .collect();
    let bytes: Vec<isize> = rows
        .iter()
        .map(|r| match row(r, "bytes") {
            SteelVal::IntV(n) => n,
            other => panic!("{other}"),
        })
        .collect();
    for i in 0..3 {
        let code = format!("compiler/modules/reported/m{i}/code");
        assert!(paths.contains(&code), "no {code} in {paths:?}");
    }
    assert!(paths.iter().any(|p| p.starts_with("compiler/kernel/")));
    // Largest first, then what no row claims
    assert_eq!(paths.last().unwrap(), "unclassified");
    let sorted = &bytes[..bytes.len() - 1];
    assert!(sorted.windows(2).all(|w| w[0] >= w[1]), "{bytes:?}");
    assert!(sorted.iter().all(|b| *b > 0));
}

// The census rows of `(heap-snapshot)`, by kind: (count, bytes)
fn census(engine: &mut Engine, program: &str) -> (std::collections::HashMap<String, (usize, usize)>, SteelVal) {
    let text = format!("(require \"steel/memory\") {program} (heap-snapshot)");
    let values = engine.compile_and_run_raw_program(text).unwrap();
    let snapshot = values.last().unwrap().clone();
    let SteelVal::HashMapV(map) = &snapshot else {
        panic!("{snapshot}");
    };
    let SteelVal::ListV(rows) = map.get(&SteelVal::SymbolV("census".into())).unwrap() else {
        panic!("census");
    };
    let field = |row: &SteelVal, key: &str| {
        let SteelVal::HashMapV(row) = row else { panic!() };
        row.get(&SteelVal::SymbolV(key.into())).unwrap().clone()
    };
    let rows = rows
        .iter()
        .map(|row| {
            let SteelVal::StringV(kind) = field(row, "kind") else { panic!() };
            let (SteelVal::IntV(count), SteelVal::IntV(bytes)) =
                (field(row, "count"), field(row, "bytes"))
            else {
                panic!()
            };
            (kind.to_string(), (count as usize, bytes as usize))
        })
        .collect();
    (rows, snapshot)
}

#[test]
fn the_heap_snapshot_counts_what_is_reachable() {
    let mut engine = Engine::new();
    let (rows, _) = census(
        &mut engine,
        "(struct snapshot-point (x y))
         (struct snapshot-node (value next) #:mutable)
         (define points (map (lambda (i) (snapshot-point i i)) (range 0 1000)))
         ;; The same values from two globals are counted once
         (define also-points points)
         (define shared (list (snapshot-point 'a 'b)))
         (define holder-1 (vector shared shared))
         (define holder-2 shared)
         ;; A cycle ends the walk
         (define looped (snapshot-node 1 #f))
         (set-snapshot-node-next! looped looped)
         ;; Garbage is not counted
         (map (lambda (i) (snapshot-point i i)) (range 0 500))",
    );
    assert_eq!(rows.get("struct:snapshot-point").map(|r| r.0), Some(1001), "{rows:?}");
    assert_eq!(rows.get("struct:snapshot-node").map(|r| r.0), Some(1), "{rows:?}");
    assert!(rows.values().all(|(count, bytes)| *count > 0 && *bytes > 0));
}

#[test]
fn the_heap_snapshot_is_charged_to_no_budget() {
    let mut engine = Engine::new();
    engine.set_memory_limit(None).unwrap();
    engine
        .compile_and_run_raw_program(
            "(require \"steel/memory\")
             (struct charged-point (x y))
             (define points (map (lambda (i) (charged-point i i)) (range 0 20000)))
             (define (count-points)
               (define snapshot (heap-snapshot))
               (define row
                 (filter (lambda (r) (equal? (hash-ref r 'kind) \"struct:charged-point\"))
                         (hash-ref snapshot 'census)))
               (list (hash-ref (car row) 'count) (hash-ref snapshot 'budget-live)))
             (count-points)"
                .to_string(),
        )
        .unwrap();
    // What compiling and running a call charges, against the same with a
    // snapshot in it: the snapshot charges only its small result
    let peak_growth = |engine: &mut Engine, program: &str| {
        engine.memory_budget().unwrap().reset_peak();
        let before = engine.memory_budget().unwrap().peak();
        let values = engine.compile_and_run_raw_program(program.to_string()).unwrap();
        (engine.memory_budget().unwrap().peak().saturating_sub(before), values)
    };
    let (baseline, _) = peak_growth(&mut engine, "(list 20000 1)");
    let (with_snapshot, values) = peak_growth(&mut engine, "(count-points)");
    let grew = with_snapshot.saturating_sub(baseline);
    let SteelVal::ListV(result) = values.last().unwrap() else {
        panic!("{values:?}");
    };
    assert_eq!(result[0], SteelVal::IntV(20000));
    assert!(matches!(result[1], SteelVal::IntV(n) if n > 0));
    // The walk's tables for 20,000 objects are over 1 MB
    assert!(grew < 128 << 10, "the snapshot was charged {grew} bytes");
}

#[test]
fn heap_paths_and_references_from_outside() {
    let mut engine = Engine::new();
    let values = engine
        .compile_and_run_raw_program(
            "(require \"steel/memory\")
             (struct held-point (x y))
             (define table (hash 'bob (vector 1 (held-point 'deep (list 1 2)))))
             (define kept (held-point 1 2))
             (list (heap-path (held-point-y (vector-ref (hash-ref table 'bob) 1)))
                   (heap-path (held-point 3 4))
                   kept)"
                .to_string(),
        )
        .unwrap();
    let SteelVal::ListV(result) = values.last().unwrap() else {
        panic!("{values:?}");
    };
    let path: Vec<String> = match &result[0] {
        SteelVal::ListV(steps) => steps.iter().map(|s| s.to_string()).collect(),
        other => panic!("{other}"),
    };
    assert_eq!(path, ["\"global table\"", "\"value\"", "\"[1]\"", "\".y\""]);
    // Nothing but the call reaches a fresh value
    assert_eq!(result[1], SteelVal::BoolV(false));

    // `kept` is now also held by Rust, here: one reference from outside
    let kept = result[2].clone();
    drop(values);
    let outside = |engine: &mut Engine| {
        let values = engine
            .compile_and_run_raw_program(
                "(define rows (hash-ref (heap-snapshot) 'held-outside))
                 (define row (filter (lambda (r) (equal? (hash-ref r 'kind) \"struct:held-point\")) rows))
                 (if (null? row) 0 (hash-ref (car row) 'references))"
                    .to_string(),
            )
            .unwrap();
        values.last().unwrap().clone()
    };
    assert_eq!(outside(&mut engine), SteelVal::IntV(1));
    drop(kept);
    assert_eq!(outside(&mut engine), SteelVal::IntV(0));
}

// What an engine and an empty program cost:
// `cargo nextest run ... empty_program_baseline --run-ignored all --no-capture`
#[test]
#[ignore]
fn empty_program_baseline() {
    let kib = |n: usize| n >> 10;
    // The first engine also sets up the process
    let first = steel_alloc::Budget::new(None).unwrap();
    let first_engine = first.run(Engine::new);
    eprintln!("first Engine::new charged {} KiB (peak {} KiB)", kib(first.live()), kib(first.peak()));
    drop(first_engine);
    eprintln!("  still charged after dropping it: {} KiB", kib(first.live()));
    // A later engine, inside a budget
    let budget = steel_alloc::Budget::new(None).unwrap();
    let mut engine = budget.run(Engine::new);
    eprintln!("second Engine::new charged {} KiB (peak {} KiB)", kib(budget.live()), kib(budget.peak()));
    let third = steel_alloc::Budget::new(None).unwrap();
    let third_engine = third.run(Engine::new);
    eprintln!("third Engine::new charged {} KiB (peak {} KiB)", kib(third.live()), kib(third.peak()));
    drop(third_engine);
    // Running an empty program under the engine's own budget
    engine.set_memory_limit(None).unwrap();
    engine.compile_and_run_raw_program("(define x 1)".to_string()).unwrap();
    let own = engine.memory_budget().unwrap();
    eprintln!("empty program charged {} KiB (peak {} KiB)", kib(own.live()), kib(own.peak()));
    let values = engine
        .compile_and_run_raw_program(
            "(require \"steel/memory\")
             (list (memory-report) (heap-snapshot))"
                .to_string(),
        )
        .unwrap();
    eprintln!("after the report program {} KiB", kib(engine.memory_budget().unwrap().live()));
    let SteelVal::ListV(results) = values.last().unwrap() else { panic!() };
    let field = |row: &SteelVal, key: &str| {
        let SteelVal::HashMapV(row) = row else { panic!() };
        row.get(&SteelVal::SymbolV(key.into())).cloned().unwrap()
    };
    let SteelVal::ListV(rows) = &results[0] else { panic!() };
    let mut total = 0;
    for row in rows.iter() {
        if let SteelVal::IntV(b) = field(row, "bytes") {
            total += b as usize;
        }
    }
    eprintln!("report total {} KiB over {} rows", kib(total), rows.len());
    for row in rows.iter().take(25) {
        eprintln!("  {:>6} KiB  {}", kib(match field(row, "bytes") { SteelVal::IntV(b) => b as usize, _ => 0 }), field(row, "path"));
    }
    if let Some(last) = rows.last() {
        eprintln!("  last: {} {}", field(last, "path"), field(last, "bytes"));
    }
    let snapshot = &results[1];
    eprintln!("heap: {} objects, {} KiB", field(snapshot, "objects"), kib(match field(snapshot, "bytes") { SteelVal::IntV(b) => b as usize, _ => 0 }));
}

// Where a later engine's memory comes from, by Rust site
#[test]
#[ignore]
#[cfg(feature = "memory-profile")]
fn engine_baseline_sites() {
    drop(Engine::new());
    memory_profile::start(8 << 10).unwrap();
    let budget = steel_alloc::Budget::new(None).unwrap();
    let engine = budget.run(Engine::new);
    memory_profile::stop();
    eprintln!("charged {} KiB", budget.live() >> 10);
    let depth: usize = std::env::var("SITE_DEPTH").ok().and_then(|d| d.parse().ok()).unwrap_or(30);
    let keep: usize = std::env::var("SITE_KEEP").ok().and_then(|d| d.parse().ok()).unwrap_or(4);
    // Group by the first few frames of steel's own code
    let mut grouped: std::collections::HashMap<Vec<String>, (usize, usize)> = Default::default();
    for site in memory_profile::sites(depth) {
        let frames: Vec<String> = site
            .frames
            .iter()
            .filter(|f| f.contains("steel::") || f.contains("steel_parser::"))
            .filter(|f| !f.contains("as core::clone::Clone") && !f.contains("with_stack"))
            .take(keep)
            .map(|f| f.split(" (").next().unwrap().chars().take(110).collect())
            .collect();
        let entry = grouped.entry(frames).or_default();
        entry.0 += site.live;
        entry.1 += site.samples;
    }
    let mut grouped: Vec<_> = grouped.into_iter().collect();
    grouped.sort_by(|a, b| b.1 .0.cmp(&a.1 .0));
    for (frames, (live, samples)) in grouped.iter().take(25) {
        eprintln!("{:>6} KiB ({samples})\n    {}", live >> 10, frames.join("\n    "));
    }
    drop(engine);
}

// What an engine costs its budget. The boot image is the process's, and
// engines made from it share its code: before, the first engine paid ~25 MB
// for the image and each engine copied ~2.5 MB of the prelude's stale
// analysis and its kernel's programs.
#[test]
fn an_engine_costs_its_budget_little() {
    let made = || {
        let budget = steel_alloc::Budget::new(None).unwrap();
        let engine = budget.run(Engine::new);
        let live = budget.live();
        drop(engine);
        live
    };
    // Whether or not this is the first engine in the process
    let first = made();
    let later = made();
    for (which, live) in [("first", first), ("later", later)] {
        assert!(live < 4 << 20, "the {which} engine cost {} KiB", live >> 10);
    }
}

// Samples are charged to the Steel code that was running
#[test]
#[cfg(feature = "memory-profile")]
fn samples_name_the_steel_code_that_allocated() {
    let mut engine = Engine::new();
    let values = engine
        .compile_and_run_raw_program(
            "(require \"steel/memory\")
             (struct sampled-point (x y))
             (define (build-sampled n acc)
               (if (= n 0) acc (build-sampled (- n 1) (cons (sampled-point n n) acc))))
             (memory-profile-start! 4096)
             (define kept (build-sampled 20000 '()))
             (define sites (memory-profile-sites 4))
             (memory-profile-stop!)
             sites"
                .to_string(),
        )
        .unwrap();
    let SteelVal::ListV(sites) = values.last().unwrap() else {
        panic!("{values:?}");
    };
    let field = |row: &SteelVal, key: &str| {
        let SteelVal::HashMapV(row) = row else { panic!() };
        row.get(&SteelVal::SymbolV(key.into())).cloned().unwrap()
    };
    let named: Vec<(String, isize)> = sites
        .iter()
        .map(|site| {
            let SteelVal::ListV(frames) = field(site, "frames") else { panic!() };
            let frames = frames.iter().map(|f| f.to_string()).collect::<Vec<_>>().join(" ");
            let SteelVal::IntV(live) = field(site, "live") else { panic!() };
            (frames, live)
        })
        .collect();
    // About 20,000 structs and pairs; sampled every 4 KiB, estimated
    let built: isize = named
        .iter()
        .filter(|(frames, _)| frames.contains("build-sampled"))
        .map(|(_, live)| live)
        .sum();
    assert!(built > 1 << 20, "{named:?}");
}

// What each era made and still holds, and live bytes over time
#[test]
#[cfg(feature = "memory-profile")]
fn eras_and_the_timeline() {
    let mut engine = Engine::new();
    let values = engine
        .compile_and_run_raw_program(
            "(require \"steel/memory\")
             (struct era-point (x y))
             (define (build-era-a n acc)
               (if (= n 0) acc (build-era-a (- n 1) (cons (era-point n n) acc))))
             (define (build-era-b n acc)
               (if (= n 0) acc (build-era-b (- n 1) (cons (era-point n n) acc))))
             (memory-profile-start! 4096)
             (define a (build-era-a 10000 '()))
             (define era (memory-profile-era!))
             (define b (build-era-b 10000 '()))
             (define sites (memory-profile-sites 4))
             (define profile (memory-profile))
             (memory-profile-stop!)
             (list era sites profile)"
                .to_string(),
        )
        .unwrap();
    let SteelVal::ListV(result) = values.last().unwrap() else {
        panic!("{values:?}");
    };
    assert_eq!(result[0], SteelVal::IntV(1));
    let field = |row: &SteelVal, key: &str| {
        let SteelVal::HashMapV(row) = row else { panic!() };
        row.get(&SteelVal::SymbolV(key.into())).cloned().unwrap()
    };
    // The eras of the sites that name each builder
    let eras_of = |name: &str| -> Vec<isize> {
        let SteelVal::ListV(sites) = &result[1] else { panic!() };
        let mut eras = Vec::new();
        for site in sites.iter() {
            let SteelVal::ListV(frames) = field(site, "frames") else { panic!() };
            if !frames.iter().any(|f| f.to_string().contains(name)) {
                continue;
            }
            let SteelVal::ListV(by_era) = field(site, "by-era") else { panic!() };
            for pair in by_era.iter() {
                let SteelVal::Pair(pair) = pair else { panic!() };
                if let SteelVal::IntV(era) = pair.car() {
                    eras.push(era);
                }
            }
        }
        eras.sort();
        eras.dedup();
        eras
    };
    assert_eq!(eras_of("build-era-a"), [0]);
    assert_eq!(eras_of("build-era-b"), [1]);

    let profile = &result[2];
    assert_eq!(field(profile, "era"), SteelVal::IntV(1));
    let SteelVal::ListV(timeline) = field(profile, "timeline") else { panic!() };
    let points: Vec<(isize, isize)> = timeline
        .iter()
        .map(|p| {
            let SteelVal::Pair(p) = p else { panic!() };
            match (p.car(), p.cdr()) {
                (SteelVal::IntV(ms), SteelVal::IntV(bytes)) => (ms, bytes),
                other => panic!("{other:?}"),
            }
        })
        .collect();
    assert!(points.len() >= 2, "{points:?}");
    assert!(points.windows(2).all(|w| w[0].0 <= w[1].0));
    assert!(points.last().unwrap().1 > 0);
}

// The host's view: a snapshot outside any run, and what changed between two
#[test]
fn snapshots_from_the_host_and_what_changed() {
    let mut engine = Engine::new();
    engine
        .compile_and_run_raw_program("(struct compared-point (x y)) (define kept '())".to_string())
        .unwrap();
    let before = engine.heap_snapshot();
    engine
        .compile_and_run_raw_program(
            "(set! kept (map (lambda (i) (compared-point i i)) (range 0 1000)))".to_string(),
        )
        .unwrap();
    let after = engine.heap_snapshot();
    let changed = after.compare(&before);
    let points = changed
        .iter()
        .find(|row| row.kind == "struct:compared-point")
        .unwrap_or_else(|| panic!("{changed:?}"));
    assert_eq!(points.count, 1000);
    assert!(points.bytes > 0);
    assert!(before.compare(&before).is_empty());
}

// A compile leaves little of its analysis behind: the next compile starts
// again anyway. It kept all of it, 1.6 MB of 2.9 MB after this program.
#[test]
fn a_compile_keeps_little_of_its_analysis() {
    let mut engine = Engine::new();
    engine.set_memory_limit(None).unwrap();
    let mut program = String::new();
    for i in 0..400 {
        program.push_str(&format!(
            "(define (f{i} x) (let ([y (+ x {i})]) (if (> y 10) (list y x) (vector y (* x 2)))))\n"
        ));
    }
    engine.compile_and_run_raw_program(program).unwrap();
    let live = engine.memory_budget().unwrap().live();
    assert!(live < 2 << 20, "compiling 400 functions left {} KiB", live >> 10);
}

// Where what a compile leaves comes from, by Rust site

#[test]
#[ignore]
#[cfg(feature = "memory-profile")]
fn compile_leftovers_sites_probe() {
    let mut engine = Engine::new();
    engine.set_memory_limit(None).unwrap();
    engine.compile_and_run_raw_program("(define warm 1)".to_string()).unwrap();
    let mut program = String::new();
    for i in 0..400 {
        program.push_str(&format!(
            "(define (f{i} x) (let ([y (+ x {i})]) (if (> y 10) (list y x) (vector y (* x 2)))))\n"
        ));
    }
    memory_profile::start(2048).unwrap();
    engine.compile_and_run_raw_program(program).unwrap();
    memory_profile::stop();
    eprintln!("charged {} KiB", engine.memory_budget().unwrap().live() >> 10);
    let mut grouped: std::collections::HashMap<Vec<String>, usize> = Default::default();
    for site in memory_profile::sites(40) {
        let frames: Vec<String> = site
            .frames
            .iter()
            .filter(|f| f.contains("steel::") || f.contains("steel_parser::"))
            .filter(|f| !f.contains("as core::clone::Clone") && !f.contains("with_stack") && !f.contains("{closure"))
            .take(3)
            .map(|f| f.split(" (").next().unwrap().chars().take(100).collect())
            .collect();
        *grouped.entry(frames).or_default() += site.live;
    }
    let mut grouped: Vec<_> = grouped.into_iter().collect();
    grouped.sort_by(|a, b| b.1.cmp(&a.1));
    for (frames, live) in grouped.iter().take(14) {
        eprintln!("{:>6} KiB\n    {}", live >> 10, frames.join("\n    "));
    }
}
