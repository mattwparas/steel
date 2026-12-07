//! Where memory goes, by module and compiler stage and by Rust site: part 0
//! of STEEL-HEAP-PROFILER.md. Counting is done by `steel_alloc::profile`, so
//! it needs `steel_alloc::Dispatch` as the global allocator and the
//! `memory-profile` feature; without them `start` fails and the reports are
//! empty, and tags cost nothing. Profiling is process-wide, as the allocator is.
//!
//! Rust: `start`, `stop`, `report`, `sites`, and `tag` for a host to name its
//! own work. Steel: the `steel/memory` module.

use crate::rvals::{Result, SteelVal};
use crate::steel_vm::builtin::BuiltInModule;

/// The mean bytes between samples when none is given
pub const DEFAULT_SAMPLE_RATE: usize = 64 << 10;

/// A module's own expansion, and whatever compiling it does not listed below
pub const EXPAND: &str = "expand";
/// Building a module's phase-1 environment
pub const PHASE1: &str = "phase1";
/// Copying a module's imported macros into its tables
pub const MACROS: &str = "macros";
/// Lowering and generating code for a program
pub const COMPILE: &str = "compile";
/// Running a program's top level
pub const RUN: &str = "run";
/// Compiling to native code on the background jit thread
pub const JIT: &str = "jit";

#[derive(Debug, Clone, Default)]
pub struct Profile {
    pub running: bool,
    pub sample_rate: usize,
    /// Bytes counted and still alive, prefixes included
    pub live: usize,
    /// The most counted bytes alive at once since `start`
    pub peak: usize,
    /// Bytes made since `start`
    pub allocated: usize,
    /// Tags that have anything counted
    pub tags: Vec<TagRow>,
}

#[derive(Debug, Clone, Default)]
pub struct TagRow {
    /// `None` for what was made under no tag
    pub module: Option<String>,
    pub stage: String,
    pub live: usize,
    pub blocks: usize,
    /// The most it had alive at once
    pub peak: usize,
    /// What it had alive when the total was at its peak
    pub at_peak: usize,
    pub allocated: usize,
}

/// Sampled blocks grouped by the first frames of the Rust stack that made them
#[derive(Debug, Clone, Default)]
pub struct Site {
    pub frames: Vec<String>,
    /// Estimated bytes of its blocks alive now
    pub live: usize,
    /// Estimated bytes of its blocks alive at the peak
    pub at_peak: usize,
    /// Sampled blocks alive now
    pub samples: usize,
}

#[cfg(feature = "memory-profile")]
mod imp {
    use super::*;
    use std::backtrace::Backtrace;
    use std::collections::HashMap;
    use std::sync::{Arc, Mutex, OnceLock};
    use steel_alloc::profile;

    struct Tags {
        ids: HashMap<(String, String), u16>,
        names: Vec<(Option<String>, String)>,
    }

    struct Captured {
        backtrace: Backtrace,
        frames: OnceLock<Vec<String>>,
    }

    struct Record {
        captured: Arc<Captured>,
        // Bytes this sample stands for
        weight: f64,
        // `Totals::peaks` when it was made
        epoch: u64,
    }

    #[derive(Default)]
    struct Samples {
        live: HashMap<usize, Record>,
        // Freed after the latest peak but alive at it, and that peak's number
        peak_freed: Vec<Record>,
        peak_freed_epoch: u64,
    }

    steel_parser::process_state! {
        // Debugging tools, set by the host or a program
        #[state(Host)]
        static TAGS: Mutex<Option<Tags>> = Mutex::new(None);
        #[state(Host)]
        static SAMPLES: Mutex<Option<Samples>> = Mutex::new(None);
    }

    pub(super) fn available() -> bool {
        steel_alloc::installed()
    }

    pub(super) fn start(sample_rate: usize) -> core::result::Result<(), &'static str> {
        if !available() {
            return Err("steel_alloc::Dispatch is not the global allocator");
        }
        profile::quiet(|| {
            let mut samples = SAMPLES.lock().unwrap_or_else(|e| e.into_inner());
            let samples = samples.get_or_insert_with(Samples::default);
            samples.peak_freed.clear();
        });
        profile::set_hooks(Some(on_sample), Some(on_free));
        profile::start(sample_rate);
        Ok(())
    }

    pub(super) fn stop() {
        profile::stop();
    }

    pub(super) fn running() -> bool {
        profile::running()
    }

    // The table outlives every engine, so no engine's budget pays for it
    pub(super) fn tag_id(module: &str, stage: &str) -> u16 {
        crate::memory::unscoped(|| intern_tag(module, stage))
    }

    fn intern_tag(module: &str, stage: &str) -> u16 {
        let mut tags = TAGS.lock().unwrap_or_else(|e| e.into_inner());
        let tags = tags.get_or_insert_with(|| Tags {
            ids: HashMap::new(),
            names: vec![(None, "untagged".to_string())],
        });
        let key = (module.to_string(), stage.to_string());
        if let Some(id) = tags.ids.get(&key) {
            return *id;
        }
        let id = tags.names.len();
        if id >= profile::TAGS {
            // Out of tags: counted as untagged
            return 0;
        }
        tags.names.push((Some(key.0.clone()), key.1.clone()));
        tags.ids.insert(key, id as u16);
        id as u16
    }

    pub(super) fn module_of(tag: u16) -> Option<String> {
        let tags = TAGS.lock().unwrap_or_else(|e| e.into_inner());
        tags.as_ref()?.names.get(tag as usize)?.0.clone()
    }

    pub(super) fn enter(tag: u16) -> profile::TagGuard {
        profile::enter(tag)
    }

    // Go's estimate of the bytes a sample of `bytes` stands for
    fn weight(bytes: usize) -> f64 {
        let rate = profile::sample_rate().max(1) as f64;
        let size = bytes as f64;
        size / (1.0 - (-size / rate).exp())
    }

    fn on_sample(address: usize, bytes: usize, _tag: u16) {
        let captured = Arc::new(Captured {
            backtrace: Backtrace::force_capture(),
            frames: OnceLock::new(),
        });
        let record = Record {
            captured,
            weight: weight(bytes),
            epoch: profile::totals().peaks,
        };
        let mut samples = SAMPLES.lock().unwrap_or_else(|e| e.into_inner());
        samples
            .get_or_insert_with(Samples::default)
            .live
            .insert(address, record);
    }

    fn on_free(address: usize) {
        let mut samples = SAMPLES.lock().unwrap_or_else(|e| e.into_inner());
        let Some(samples) = samples.as_mut() else {
            return;
        };
        let Some(record) = samples.live.remove(&address) else {
            return;
        };
        let epoch = profile::totals().peaks;
        // Alive at the latest peak: made before its counts were copied
        if record.epoch < epoch {
            if samples.peak_freed_epoch != epoch {
                samples.peak_freed.clear();
                samples.peak_freed_epoch = epoch;
            }
            samples.peak_freed.push(record);
        }
    }

    pub(super) fn report() -> Profile {
        let totals = profile::totals();
        let mut rows = Vec::new();
        profile::quiet(|| {
            let tags = TAGS.lock().unwrap_or_else(|e| e.into_inner());
            for id in 0..profile::tags_used() {
                let counts = profile::counts(id);
                if counts.live == 0 && counts.allocated == 0 && counts.at_peak == 0 {
                    continue;
                }
                let (module, stage) = tags
                    .as_ref()
                    .and_then(|tags| tags.names.get(id as usize).cloned())
                    .unwrap_or((None, "untagged".to_string()));
                rows.push(TagRow {
                    module,
                    stage,
                    live: counts.live,
                    blocks: counts.blocks,
                    peak: counts.peak,
                    at_peak: counts.at_peak,
                    allocated: counts.allocated,
                });
            }
        });
        rows.sort_by(|a, b| b.live.cmp(&a.live).then(b.at_peak.cmp(&a.at_peak)));
        Profile {
            running: profile::running(),
            sample_rate: profile::sample_rate(),
            live: totals.live,
            peak: totals.peak,
            allocated: totals.allocated,
            tags: rows,
        }
    }

    pub(super) fn sites(depth: usize) -> Vec<Site> {
        profile::quiet(|| {
            let totals = profile::totals();
            // (stack, weight, alive now, alive at the peak)
            let taken: Vec<(Arc<Captured>, f64, bool, bool)> = {
                let samples = SAMPLES.lock().unwrap_or_else(|e| e.into_inner());
                let Some(samples) = samples.as_ref() else {
                    return Vec::new();
                };
                let mut taken: Vec<_> = samples
                    .live
                    .values()
                    .map(|r| {
                        let at_peak = totals.at_peak_now || r.epoch < totals.peaks;
                        (r.captured.clone(), r.weight, true, at_peak)
                    })
                    .collect();
                if !totals.at_peak_now && samples.peak_freed_epoch == totals.peaks {
                    taken.extend(
                        samples
                            .peak_freed
                            .iter()
                            .map(|r| (r.captured.clone(), r.weight, false, true)),
                    );
                }
                taken
            };
            let mut by_frames: HashMap<Vec<String>, (f64, f64, usize)> = HashMap::new();
            for (captured, weight, live, at_peak) in taken {
                let frames = captured
                    .frames
                    .get_or_init(|| frames_of(&captured.backtrace));
                let key = frames.iter().take(depth.max(1)).cloned().collect();
                let entry = by_frames.entry(key).or_default();
                if live {
                    entry.0 += weight;
                    entry.2 += 1;
                }
                if at_peak {
                    entry.1 += weight;
                }
            }
            let mut sites: Vec<Site> = by_frames
                .into_iter()
                .map(|(frames, (live, at_peak, samples))| Site {
                    frames,
                    live: live as usize,
                    at_peak: at_peak as usize,
                    samples,
                })
                .collect();
            sites.sort_by(|a, b| b.live.cmp(&a.live).then(b.at_peak.cmp(&a.at_peak)));
            sites
        })
    }

    // Frames that only say how memory is allocated
    const SKIPPED: &[&str] = &[
        "std::",
        "core::",
        "alloc::",
        "hashbrown::",
        "allocator_api2::",
        "steel_alloc::",
        "steel::memory_profile::",
        "thin_vec::",
        "smallvec::",
        "bumpalo::",
        "stacker::",
        "__rust",
        "rust_begin",
    ];

    fn skipped(symbol: &str) -> bool {
        let symbol = symbol.trim_start_matches(['<', '&']).trim_start_matches("mut ");
        SKIPPED.iter().any(|prefix| symbol.starts_with(prefix))
    }

    // "symbol (file:line)" for each frame of the stack, outermost last,
    // without the allocator's own frames
    fn frames_of(backtrace: &Backtrace) -> Vec<String> {
        let text = backtrace.to_string();
        let mut frames: Vec<(String, Option<String>)> = Vec::new();
        for line in text.lines() {
            let line = line.trim();
            if let Some(location) = line.strip_prefix("at ") {
                if let Some(last) = frames.last_mut() {
                    if last.1.is_none() {
                        last.1 = Some(short_location(location));
                    }
                }
                continue;
            }
            let symbol = match line.split_once(": ") {
                Some((index, symbol)) if index.chars().all(|c| c.is_ascii_digit()) => symbol,
                _ => line,
            };
            frames.push((strip_hash(symbol).to_string(), None));
        }
        frames
            .into_iter()
            .filter(|(symbol, _)| !skipped(symbol))
            .map(|(symbol, location)| match location {
                Some(location) => format!("{symbol} ({location})"),
                None => symbol,
            })
            .collect()
    }

    fn strip_hash(symbol: &str) -> &str {
        match symbol.rsplit_once("::h") {
            Some((rest, hash))
                if hash.len() == 16 && hash.chars().all(|c| c.is_ascii_hexdigit()) =>
            {
                rest
            }
            _ => symbol,
        }
    }

    // The path from the crate's directory, and the line
    fn short_location(location: &str) -> String {
        let mut location = location.trim_start_matches("./");
        for marker in ["/registry/src/", "/rustlib/src/rust/", "/crates/"] {
            if let Some((_, rest)) = location.split_once(marker) {
                location = match marker {
                    // Past the registry index's directory
                    "/registry/src/" => rest.split_once('/').map_or(rest, |x| x.1),
                    "/crates/" => &location[location.find("/crates/").unwrap() + 1..],
                    _ => rest,
                };
                break;
            }
        }
        // Drop the column
        let location = match location.rsplit_once(':') {
            Some((rest, column)) if column.chars().all(|c| c.is_ascii_digit()) => rest,
            _ => location,
        };
        location.to_string()
    }
}

#[cfg(not(feature = "memory-profile"))]
mod imp {
    use super::*;

    pub(super) fn available() -> bool {
        false
    }

    pub(super) fn start(_sample_rate: usize) -> core::result::Result<(), &'static str> {
        Err("built without the memory-profile feature")
    }

    pub(super) fn stop() {}

    pub(super) fn running() -> bool {
        false
    }

    pub(super) fn report() -> Profile {
        Profile::default()
    }

    pub(super) fn sites(_depth: usize) -> Vec<Site> {
        Vec::new()
    }
}

/// Whether profiling can run: built with `memory-profile` and
/// `steel_alloc::Dispatch` installed
pub fn available() -> bool {
    imp::available()
}

/// Starts counting every allocation by tag, with a Rust backtrace taken about
/// every `sample_rate` bytes (0 for none). Peaks start again from now.
pub fn start(sample_rate: usize) -> core::result::Result<(), &'static str> {
    imp::start(sample_rate)
}

/// Stops counting new allocations; what was counted stays in the reports
/// until it is freed
pub fn stop() {
    imp::stop()
}

pub fn running() -> bool {
    imp::running()
}

/// The totals and the counts of every tag
pub fn report() -> Profile {
    imp::report()
}

/// Sampled blocks grouped by their first `depth` Rust frames. Resolving the
/// backtraces is slow the first time.
pub fn sites(depth: usize) -> Vec<Site> {
    imp::sites(depth)
}

/// Counts what this thread allocates under `(module, stage)` until the guard
/// is dropped. Tags are kept whenever profiling is available, so a profile
/// started part way through still names what was running.
#[must_use]
pub fn tag(module: &str, stage: &str) -> Tag {
    #[cfg(feature = "memory-profile")]
    {
        if imp::available() {
            let id = imp::tag_id(module, stage);
            return Tag(Some(imp::enter(id)));
        }
        Tag(None)
    }
    #[cfg(not(feature = "memory-profile"))]
    {
        let _ = (module, stage);
        Tag(())
    }
}

/// As `tag`, keeping the module of the tag current on this thread
#[must_use]
pub(crate) fn stage(stage: &str) -> Tag {
    #[cfg(feature = "memory-profile")]
    {
        if imp::available() {
            let current = steel_alloc::profile::current_tag();
            let module = current_module(current);
            return tag(module.as_deref().unwrap_or(""), stage);
        }
        Tag(None)
    }
    #[cfg(not(feature = "memory-profile"))]
    {
        let _ = stage;
        Tag(())
    }
}

#[cfg(feature = "memory-profile")]
fn current_module(tag: u16) -> Option<String> {
    if tag == 0 {
        return None;
    }
    imp::module_of(tag)
}

#[cfg(feature = "memory-profile")]
pub struct Tag(#[allow(dead_code)] Option<steel_alloc::profile::TagGuard>);

#[cfg(not(feature = "memory-profile"))]
pub struct Tag(());

fn symbol(name: &str) -> SteelVal {
    SteelVal::SymbolV(name.into())
}

fn hash(pairs: Vec<(&str, SteelVal)>) -> SteelVal {
    let mut map = crate::values::HashMap::new();
    for (key, value) in pairs {
        map.insert(symbol(key), value);
    }
    SteelVal::HashMapV(crate::gc::Gc::new(map).into())
}

fn int(n: usize) -> SteelVal {
    SteelVal::IntV(n as isize)
}

fn list(values: Vec<SteelVal>) -> SteelVal {
    SteelVal::ListV(values.into())
}

/// Starts counting every allocation by module and compiler stage, sampling a
/// Rust backtrace about every `sample-rate` bytes (0 for none). Peaks start
/// again from now. Fails if the build can't profile memory.
///
/// (memory-profile-start! [sample-rate]) -> void?
///
/// * sample-rate : int? = 65536
#[steel_derive::native(name = "memory-profile-start!", arity = Range(0, 1), returns = Void)]
pub fn memory_profile_start(args: &[SteelVal]) -> Result<SteelVal> {
    let rate = match args {
        [] => DEFAULT_SAMPLE_RATE,
        [SteelVal::IntV(n)] if *n >= 0 => *n as usize,
        [other] => {
            stop!(TypeMismatch => "memory-profile-start!: expected a sample rate in bytes, found: {}", other)
        }
        _ => unreachable!(),
    };
    match start(rate) {
        Ok(()) => Ok(SteelVal::Void),
        Err(e) => stop!(Generic => "memory-profile-start!: {}", e),
    }
}

/// Stops counting new allocations. What was counted stays in the reports
/// until it is freed.
///
/// (memory-profile-stop!) -> void?
#[steel_derive::function(name = "memory-profile-stop!", args(), raises = Never)]
pub fn memory_profile_stop() -> SteelVal {
    stop();
    SteelVal::Void
}

/// The memory counted since `memory-profile-start!`, as a hash:
///
/// * `'running`, `'sample-rate`
/// * `'live`, `'peak`, `'allocated`: bytes alive now, the most alive at once,
///   and bytes made
/// * `'tags`: a list of hashes, one per module and stage, with `'module`
///   (`#f` for what no tag covered), `'stage`, `'live`, `'blocks`, `'peak`,
///   `'at-peak` (alive when the total was at its peak) and `'allocated`
///
/// (memory-profile) -> hash?
#[steel_derive::function(name = "memory-profile", args())]
pub fn memory_profile() -> Result<SteelVal> {
    let profile = report();
    let tags = profile
        .tags
        .into_iter()
        .map(|row| {
            hash(vec![
                (
                    "module",
                    row.module
                        .map_or(SteelVal::BoolV(false), |m| SteelVal::StringV(m.into())),
                ),
                ("stage", symbol(&row.stage)),
                ("live", int(row.live)),
                ("blocks", int(row.blocks)),
                ("peak", int(row.peak)),
                ("at-peak", int(row.at_peak)),
                ("allocated", int(row.allocated)),
            ])
        })
        .collect();
    Ok(hash(vec![
        ("running", SteelVal::BoolV(profile.running)),
        ("sample-rate", int(profile.sample_rate)),
        ("live", int(profile.live)),
        ("peak", int(profile.peak)),
        ("allocated", int(profile.allocated)),
        ("tags", list(tags)),
    ]))
}

/// The sampled allocations grouped by the first `depth` Rust frames that made
/// them, as a list of hashes with `'frames` (a list of strings, innermost
/// first), `'live` and `'at-peak` (estimated bytes) and `'samples`. Slow the
/// first time, while backtraces are resolved.
///
/// (memory-profile-sites [depth]) -> (listof hash?)
///
/// * depth : int? = 8
#[steel_derive::native(name = "memory-profile-sites", arity = Range(0, 1), returns = List)]
pub fn memory_profile_sites(args: &[SteelVal]) -> Result<SteelVal> {
    let depth = match args {
        [] => 8,
        [SteelVal::IntV(n)] if *n > 0 => *n as usize,
        [other] => {
            stop!(TypeMismatch => "memory-profile-sites: expected a positive depth, found: {}", other)
        }
        _ => unreachable!(),
    };
    let sites = sites(depth)
        .into_iter()
        .map(|site| {
            hash(vec![
                (
                    "frames",
                    list(
                        site.frames
                            .into_iter()
                            .map(|f| SteelVal::StringV(f.into()))
                            .collect(),
                    ),
                ),
                ("live", int(site.live)),
                ("at-peak", int(site.at_peak)),
                ("samples", int(site.samples)),
            ])
        })
        .collect();
    Ok(list(sites))
}

/// The memory budget of the running engine, as a hash with `'live`, `'peak`
/// and `'limit` (`#f` for none) in bytes, or `#f` if it has no budget.
///
/// (memory-usage) -> (or/c hash? #f)
#[steel_derive::function(name = "memory-usage", args(), raises = Never)]
pub fn memory_usage() -> SteelVal {
    #[cfg(feature = "memory-limits")]
    if let Some(budget) = steel_alloc::Budget::current() {
        return hash(vec![
            ("live", int(budget.live())),
            ("peak", int(budget.peak())),
            ("limit", budget.limit().map_or(SteelVal::BoolV(false), int)),
        ]);
    }
    SteelVal::BoolV(false)
}

pub fn memory_module() -> BuiltInModule {
    let mut module = BuiltInModule::new("steel/memory");
    module.register_doc(
        "steel/memory",
        crate::steel_vm::builtin::MarkdownDoc::from_str(
            "Memory profiling: what each module and compiler stage allocates, \
             and which Rust code made it. Needs `steel_alloc::Dispatch` as the \
             global allocator (the `memory-profile` feature).",
        ),
    );
    module
        .register_native_fn_definition(MEMORY_PROFILE_START_DEFINITION)
        .register_native_fn_definition(MEMORY_PROFILE_STOP_DEFINITION)
        .register_native_fn_definition(MEMORY_PROFILE_DEFINITION)
        .register_native_fn_definition(MEMORY_PROFILE_SITES_DEFINITION)
        .register_native_fn_definition(MEMORY_USAGE_DEFINITION)
        .register_native_fn_definition(crate::memory_report::MEMORY_REPORT_DEFINITION)
        .register_native_fn_definition(crate::memory_report::HEAP_SNAPSHOT_DEFINITION)
        .register_native_fn_definition(crate::memory_report::HEAP_PATH_DEFINITION);
    module
}
