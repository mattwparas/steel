use std::error::Error;
use std::io::Write;
use std::path::{Path, PathBuf};

use steel::rvals::SteelVal;
use steel::steel_vm::engine::Engine;

pub(crate) fn run(
    mut vm: Engine,
    file: PathBuf,
    rate: usize,
    out: Option<PathBuf>,
) -> Result<(), Box<dyn Error>> {
    // Loaded before profiling starts, so the report's own code isn't in it
    vm.compile_and_run_raw_program("(require \"steel/memory\")".to_string())?;
    if let Err(e) = steel::memory_profile::start(rate) {
        return Err(format!("steel heap needs a build with the memory-profile feature: {e}").into());
    }
    // Required, as `steel FILE` runs it. The path is written as a string.
    let path = file.to_string_lossy().replace('\\', "/").replace('"', "\\\"");
    let ran = vm.compile_and_run_raw_program(format!("(require \"{path}\")"));
    steel::memory_profile::stop();
    let sites = vm.compile_and_run_raw_program("(memory-profile-sites 64)".to_string());
    let failed = ran.is_err();
    if let Err(e) = ran {
        vm.raise_error(e);
        eprintln!("(the program failed; what it had made so far follows)");
    }

    let out = out.unwrap_or_else(|| file.with_extension(""));
    let profile = steel::memory_profile::report();
    let snapshot = vm.heap_snapshot();

    let heap_file = with_suffix(&out, "heapsnapshot");
    let mut writer = std::io::BufWriter::new(std::fs::File::create(&heap_file)?);
    snapshot.write_heapsnapshot(&mut writer)?;
    writer.flush()?;

    let sites = match sites.map(|mut values| values.pop()) {
        Ok(Some(SteelVal::ListV(sites))) => sites.iter().filter_map(site_frames).collect(),
        Ok(other) => {
            eprintln!("memory-profile-sites gave {other:?}");
            Vec::new()
        }
        Err(e) => {
            vm.raise_error(e);
            Vec::new()
        }
    };
    let folded_file = with_suffix(&out, "allocs.folded");
    let mut folded = std::io::BufWriter::new(std::fs::File::create(&folded_file)?);
    for (frames, live) in &sites {
        // Outermost first, as flame graph tools read them
        let stack: Vec<String> = frames.iter().rev().map(|f| f.replace(';', ",")).collect();
        writeln!(folded, "{} {live}", stack.join(";"))?;
    }
    folded.flush()?;

    eprintln!(
        "\nmemory: {} live, {} at the peak, {} allocated",
        readable_bytes(profile.live),
        readable_bytes(profile.peak),
        readable_bytes(profile.allocated)
    );
    eprintln!("by module and stage:");
    for row in profile.tags.iter().take(8) {
        eprintln!(
            "  {:>10}  {} {}",
            readable_bytes(row.live),
            row.module.as_deref().unwrap_or("(untagged)"),
            row.stage
        );
    }
    eprintln!("live allocations by Steel code (sampled):");
    for (frames, live) in sites.iter().take(8) {
        let frames: Vec<&str> = frames.iter().take(3).map(|f| f.as_str()).collect();
        eprintln!("  {:>10}  {}", readable_bytes(*live), frames.join(" ◂ "));
    }
    eprintln!(
        "heap: {} objects, about {}; keeping the most alive:",
        snapshot.objects,
        readable_bytes(snapshot.bytes)
    );
    for (node, retained) in snapshot.top_retainers(5) {
        let path = snapshot.path_to(node).unwrap_or_default();
        eprintln!(
            "  {:>10}  {}  via {}",
            readable_bytes(retained),
            snapshot.kind(node),
            snapshot.describe_path(&path).join(" ▸ ")
        );
    }
    eprintln!(
        "wrote {} (Chrome DevTools: Memory, Load) and {} (flame graphs: inferno, speedscope)",
        heap_file.display(),
        folded_file.display()
    );
    if failed {
        return Err("the program failed".into());
    }
    Ok(())
}

// A site's frames and live bytes, from `memory-profile-sites`
fn site_frames(value: &SteelVal) -> Option<(Vec<String>, usize)> {
    let SteelVal::HashMapV(map) = value else {
        return None;
    };
    let frames = match map.get(&SteelVal::SymbolV("frames".into()))? {
        SteelVal::ListV(frames) => frames
            .iter()
            .filter_map(|f| match f {
                SteelVal::StringV(s) => Some(s.to_string()),
                _ => None,
            })
            .collect(),
        _ => return None,
    };
    let live = match map.get(&SteelVal::SymbolV("live".into()))? {
        SteelVal::IntV(n) => *n as usize,
        _ => return None,
    };
    Some((frames, live))
}

fn with_suffix(prefix: &Path, suffix: &str) -> PathBuf {
    let mut name = prefix.as_os_str().to_owned();
    name.push(".");
    name.push(suffix);
    PathBuf::from(name)
}

pub(crate) fn readable_bytes(n: usize) -> String {
    match n {
        n if n >= 1 << 20 => format!("{:.1} MiB", n as f64 / (1 << 20) as f64),
        n if n >= 1 << 10 => format!("{:.1} KiB", n as f64 / (1 << 10) as f64),
        n => format!("{n} B"),
    }
}
