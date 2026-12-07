//! Memory reporters, as in Firefox's about:memory: each owner of a big table
//! says how much it holds, as a path ("compiler/modules/steel/serde/code").
//! What a budget has charged and no reporter claimed is "unclassified".
//! STEEL-HEAP-PROFILER.md, part 0.
//!
//! A table is measured by cloning it inside a budget of its own and reading
//! what was charged, so any `Clone` type can be measured without code of its
//! own. That counts what the value owns, not:
//! - what it shares behind an `Arc` (sized with `shared`, once per pointer,
//!   wherever it's first seen);
//! - Steel values (their clones only count references), which are heap data;
//! - spare capacity, since clones allocate only what's used;
//! - persistent maps, whose clones share everything (their entries are
//!   measured one by one instead).
//!
//! It needs `steel_alloc::Dispatch` as the global allocator (the
//! `memory-limits` feature).

use crate::rvals::{Result, SteelVal};
use crate::steel_vm::vm::VmCore;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ReportEntry {
    pub path: String,
    pub bytes: usize,
}

#[derive(Default)]
pub struct Reporter {
    prefix: Vec<String>,
    entries: Vec<ReportEntry>,
    seen: std::collections::HashSet<usize>,
}

impl Reporter {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn entries(self) -> Vec<ReportEntry> {
        self.entries
    }

    fn path(&self, name: &str) -> String {
        let mut path = self.prefix.join("/");
        if !name.is_empty() {
            if !path.is_empty() {
                path.push('/');
            }
            path.push_str(name);
        }
        path
    }

    /// Reports under `name/` what `f` reports
    pub fn scope<R>(&mut self, name: &str, f: impl FnOnce(&mut Self) -> R) -> R {
        self.prefix.push(name.to_string());
        let result = f(self);
        self.prefix.pop();
        result
    }

    /// Adds `bytes` to `name`
    pub fn add(&mut self, name: &str, bytes: usize) {
        if bytes == 0 {
            return;
        }
        let path = self.path(name);
        match self.entries.iter_mut().find(|e| e.path == path) {
            Some(entry) => entry.bytes += bytes,
            None => self.entries.push(ReportEntry { path, bytes }),
        }
    }

    /// Adds what `value` owns, by cloning it
    pub fn owned<T: Clone>(&mut self, name: &str, value: &T) {
        self.add(name, measure(|| value.clone()));
    }

    /// Adds what an `Arc` points to, the first time it's seen
    pub fn shared<T: Clone>(&mut self, name: &str, value: &alloc::sync::Arc<T>) {
        if self.first_sight(alloc::sync::Arc::as_ptr(value) as *const () as usize) {
            self.add(
                name,
                measure(|| (**value).clone()) + core::mem::size_of::<T>() + 16,
            );
        }
    }

    /// Whether an address hasn't been reported yet
    pub fn first_sight(&mut self, address: usize) -> bool {
        self.seen.insert(address)
    }

    /// Adds a macro table: the table, and each macro's cases once
    pub fn macros<'a>(
        &mut self,
        name: &str,
        macros: impl IntoIterator<Item = &'a crate::parser::expander::SteelMacro> + Clone,
    ) {
        let table: Vec<crate::parser::expander::SteelMacro> =
            macros.clone().into_iter().cloned().collect();
        self.add(name, measure(|| table.clone()));
        drop(table);
        for m in macros {
            self.shared(name, &m.cases);
        }
    }
}

/// The bytes `f` leaves allocated: what it returns owns. 0 without
/// `steel_alloc::Dispatch`.
#[cfg(feature = "memory-limits")]
pub fn measure<T>(f: impl FnOnce() -> T) -> usize {
    let Ok(budget) = steel_alloc::Budget::new(None) else {
        return 0;
    };
    let value = budget.run(f);
    let bytes = budget.live();
    crate::memory::unscoped(|| drop(value));
    bytes
}

#[cfg(not(feature = "memory-limits"))]
pub fn measure<T>(f: impl FnOnce() -> T) -> usize {
    let _ = f;
    0
}

/// Whether reports can measure anything
pub fn available() -> bool {
    #[cfg(feature = "memory-limits")]
    {
        steel_alloc::installed()
    }
    #[cfg(not(feature = "memory-limits"))]
    {
        false
    }
}

/// What the engine running `ctx` holds outside Steel's heap, as a list of
/// hashes with `'path` (a string) and `'bytes`, largest first. With a memory
/// budget, the last row is `"unclassified"`: what the budget is charged and
/// no row claims, Steel's heap data included. Measuring copies each table
/// for a moment, so it is slow and briefly needs as much memory again.
/// Empty unless the build can measure memory (`memory-limits`).
///
/// (memory-report) -> (listof hash?)
#[steel_derive::context(name = "memory-report", arity = Exact(0))]
pub fn memory_report(ctx: &mut VmCore, _args: &[SteelVal]) -> Option<Result<SteelVal>> {
    let entries = crate::memory::unscoped(|| ctx.thread.memory_report());
    let rows = entries
        .into_iter()
        .map(|entry| {
            let mut map = crate::values::HashMap::new();
            map.insert(
                SteelVal::SymbolV("path".into()),
                SteelVal::StringV(entry.path.into()),
            );
            map.insert(
                SteelVal::SymbolV("bytes".into()),
                SteelVal::IntV(entry.bytes as isize),
            );
            SteelVal::HashMapV(crate::gc::Gc::new(map).into())
        })
        .collect::<Vec<_>>();
    Some(Ok(SteelVal::ListV(rows.into())))
}

fn hash(pairs: Vec<(&str, SteelVal)>) -> SteelVal {
    let mut map = crate::values::HashMap::new();
    for (key, value) in pairs {
        map.insert(SteelVal::SymbolV(key.into()), value);
    }
    SteelVal::HashMapV(crate::gc::Gc::new(map).into())
}

fn int(n: usize) -> SteelVal {
    SteelVal::IntV(n as isize)
}

/// Walks every value reachable from the roots, with every thread stopped,
/// and counts them by kind. Returns a hash:
///
/// * `'objects`, `'bytes`: values reached, and their estimated bytes
/// * `'census`: a list of hashes with `'kind` (a string: `"pair"`,
///   `"closure"`, `"struct:point"`, `"custom:<type>"`, ...), `'count` and
///   `'bytes`, largest first
/// * `'roots`: a list of hashes with `'kind` (`global`, `stack`, `capture`,
///   `thread-local`, `host`, ...), `'roots`, and the `'objects` and `'bytes`
///   first reached from that kind of root, globals walked first
/// * `'budget-live`: the engine's budget's live bytes, or `#f` without one.
///   What it has beyond `'bytes` is not Steel data (see `memory-report`).
/// * `'retainers`: the 20 objects that keep the most alive, as hashes with
///   `'kind`, `'retained` (estimated bytes freed with it), `'shallow`, and
///   `'path` (how the roots reach it, a list of strings like
///   `"global points"`, `"[3]"`, `"field 0"`)
/// * `'held-outside`: kinds of objects referenced from outside the heap
///   graph (Rust, the host, compiled code's constants, or leaks), as hashes
///   with `'kind`, `'objects` and `'references`
///
/// Sizes are estimates. The walk itself is charged to no budget.
///
/// (heap-snapshot) -> hash?
#[steel_derive::context(name = "heap-snapshot", arity = Exact(0))]
pub fn heap_snapshot(ctx: &mut VmCore, _args: &[SteelVal]) -> Option<Result<SteelVal>> {
    let snapshot = ctx.heap_snapshot();
    // The analyses are as big as the walk, and charged to no budget either
    let (top, outside) = crate::memory::unscoped(|| {
        let top: Vec<(String, usize, usize, Vec<String>)> = snapshot
            .top_retainers(20)
            .into_iter()
            .map(|(node, retained)| {
                let path = snapshot.path_to(node).unwrap_or_default();
                (
                    snapshot.kind(node).to_string(),
                    retained,
                    snapshot.nodes[node as usize].shallow as usize,
                    snapshot.describe_path(&path),
                )
            })
            .collect();
        (top, snapshot.held_outside())
    });
    let census = snapshot
        .census
        .iter()
        .cloned()
        .map(|row| {
            hash(vec![
                ("kind", SteelVal::StringV(row.kind.into())),
                ("count", int(row.count)),
                ("bytes", int(row.bytes)),
            ])
        })
        .collect::<Vec<_>>();
    let roots = snapshot
        .roots
        .iter()
        .cloned()
        .map(|row| {
            hash(vec![
                ("kind", SteelVal::SymbolV(row.kind.into())),
                ("roots", int(row.roots)),
                ("objects", int(row.objects)),
                ("bytes", int(row.bytes)),
            ])
        })
        .collect::<Vec<_>>();
    let retainers = top
        .into_iter()
        .map(|(kind, retained, shallow, path)| {
            let steps = path
                .into_iter()
                .map(|step| SteelVal::StringV(step.into()))
                .collect::<Vec<_>>();
            hash(vec![
                ("kind", SteelVal::StringV(kind.into())),
                ("retained", int(retained)),
                ("shallow", int(shallow)),
                ("path", SteelVal::ListV(steps.into())),
            ])
        })
        .collect::<Vec<_>>();
    let outside = outside
        .into_iter()
        .map(|row| {
            hash(vec![
                ("kind", SteelVal::StringV(row.kind.into())),
                ("objects", int(row.objects)),
                ("references", int(row.references)),
            ])
        })
        .collect::<Vec<_>>();
    #[cfg(feature = "memory-limits")]
    let budget = ctx
        .thread
        .memory_budget
        .as_ref()
        .map_or(SteelVal::BoolV(false), |b| int(b.live()));
    #[cfg(not(feature = "memory-limits"))]
    let budget = SteelVal::BoolV(false);
    Some(Ok(hash(vec![
        ("objects", int(snapshot.objects)),
        ("bytes", int(snapshot.bytes)),
        ("census", SteelVal::ListV(census.into())),
        ("roots", SteelVal::ListV(roots.into())),
        ("budget-live", budget),
        ("retainers", SteelVal::ListV(retainers.into())),
        ("held-outside", SteelVal::ListV(outside.into())),
    ])))
}

/// How the roots reach `value`: a shortest path, as a list of steps like
/// `"global points"`, `"[3]"`, `"field 0"`, `"capture 1"`; `'()` for a
/// root itself. `#f` if nothing but this call reaches it, or it is not a
/// heap value.
/// Walks the whole heap, as `heap-snapshot` does.
///
/// (heap-path value) -> (or/c (listof string?) #f)
#[steel_derive::context(name = "heap-path", arity = Exact(1))]
pub fn heap_path(ctx: &mut VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    let snapshot = ctx.heap_snapshot();
    // Not through this call's own argument
    let path = crate::memory::unscoped(|| snapshot.node_of(&args[0]).and_then(|node| {
        snapshot.path_avoiding(node, |edge| {
            matches!(
                edge.label,
                crate::values::heap_snapshot::Label::Root(
                    crate::values::closed::RootKind::BuiltinArguments,
                    _
                )
            )
        })
    }));
    Some(Ok(match path {
        None => SteelVal::BoolV(false),
        Some(path) => SteelVal::ListV(
            snapshot
                .describe_path(&path)
                .into_iter()
                .map(|step| SteelVal::StringV(step.into()))
                .collect::<Vec<_>>()
                .into(),
        ),
    }))
}
