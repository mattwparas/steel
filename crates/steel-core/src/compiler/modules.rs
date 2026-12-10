use crate::compiler::process_tables::{MODULE_PREFIXES, PHASE1_INSTANCES, TEMPLATE_PREFIXES};
use crate::compiler::session::{MODULE_TEMPLATE_PREFIXES, REQUIRE_CONTEXTS};
use crate::rvals::{Result, SteelVal};
use crate::{
    compiler::{
        passes::{analysis::SemanticAnalysis, VisitorMutRefUnit},
        program::PROVIDE,
    },
    parser::{
        ast::{Atom, Begin, Define, ExprKind, List, Macro, PatternPair, Quote, SyntaxRules},
        expand_visitor::{expand_foreign, ExpanderMany, GlobalMap, RequiredMacroMap},
        interner::InternedString,
        kernel::{Kernel, MacroModule, Phase1Import, RenameInstance},
        parser::{
            lower_entire_ast, lower_entire_ast_binding, lower_macro_and_require_definitions,
            ParseError, Parser, Sources, SyntaxObject,
        },
        spec_requests,
        tokens::Datum,
    },
    steel_vm::{engine::ModuleContainer, transducers::interleave},
};

use compact_str::CompactString;
use crossbeam_channel::Sender;
use once_cell::sync::Lazy;
use parking_lot::Mutex;
use rustc_hash::{FxHashMap, FxHashSet};
// use smallvec::SmallVec;
use steel_parser::{
    ast::PROTO_HASH_GET, expr_list, parser::SourceId, scopes::ScopeSetId, span::Span,
};

use thin_vec::{thin_vec, ThinVec};

use std::{
    borrow::Cow,
    collections::{HashMap, HashSet},
    io::Read,
    path::{Path, PathBuf},
    sync::Arc,
};

use crate::parser::expander::SteelMacro;
use crate::stop;

use crate::time::SystemTime;

use crate::parser::expand_visitor::{
    define_generated_macros, expand, extract_macro_defs, lift_macro_defs_from_begins,
    MacroRedefinitions,
};

use super::{
    compiler::KernelDefMacroSpec,
    passes::{
        analysis::is_a_builtin_definition,
        begin::FlattenBegin,
        mangle::{collect_globals, NameMangler},
    },
    program::{BEGIN, FOR_SYNTAX, REQUIRE_IDENT_SPEC},
};

macro_rules! time {
    ($label:expr, $e:expr) => {{
        #[cfg(feature = "profiling")]
        let now = crate::time::Instant::now();

        let e = $e;

        #[cfg(feature = "profiling")]
        log::debug!(target: "pipeline_time", "{}: {:?}", $label, now.elapsed());

        e
    }};
}

macro_rules! declare_builtins {
    (
        $( $name:expr => $path:expr ),* ;
        // Modules whose source is picked some other way, by features say
        $( $source_name:expr => source $source:expr ),*
    ) => {
        pub static BUILT_INS: &[(&str, &str)] = &[
            $( ($name, include_str!($path)), )*
            $( ($source_name, $source), )*
        ];

        // TODO: Why was this an issue? Bugs with static string internment issues?
        pub(crate) fn intern_modules() {
            $(
                let _ = InternedString::from($name);
                let _ = InternedString::from($path);
            )*
            $(
                let _ = InternedString::from($source_name);
            )*
        }
    };
}

// steel/markdown renders docs when `help` first loads it. Built without the
// markdown feature it's a module that leaves docs as written.
#[cfg(feature = "markdown")]
const MARKDOWN_MODULE: &str = include_str!("../scheme/modules/markdown.scm");
#[cfg(not(feature = "markdown"))]
const MARKDOWN_MODULE: &str = include_str!("../scheme/modules/markdown-plain.scm");

pub(crate) const MANGLER_SEPARATOR: &str = "__%#__";

macro_rules! create_prelude {
    (
        $stdlib:literal,
        $( $module:literal, )*
    ) => {
        pub static PRELUDE_MODULES: &[&str] = &[$stdlib, $( $module, )*];

        // The language at phase 1 as well, as Racket's `racket/base` provides itself for
        // syntax. Transformer code already has the stdlib.
        pub static PRELUDE_WITHOUT_BASE: &str = concat!(
            "(require \"", $stdlib, "\")\n",
            $( "(require \"", $module, "\")\n", )*
            $( "(require (for-syntax \"", $module, "\"))\n", )*
        );

        pub static PRELUDE_STRING: &str = concat!(
            "(require-builtin steel/base)\n",
            "(require \"", $stdlib, "\")\n",
            $( "(require \"", $module, "\")\n", )*
            $( "(require (for-syntax \"", $module, "\"))\n", )*
        );
    }
}

// TODO: These need to be set up and interned in a stable position.
declare_builtins!(
    "steel/option" => "../scheme/modules/option.scm",
    "steel/result" => "../scheme/modules/result.scm",
    "steel/iterators" => "../scheme/modules/iterators.scm",
    "steel/async" => "../scheme/modules/async.scm",
    "steel/sync" => "../scheme/modules/sync.scm",
    "steel/fibers" => "../scheme/modules/fibers.scm",
    "steel/coroutines" => "../scheme/modules/coroutines.scm",
    "#%private/steel/contract" => "../scheme/modules/contracts.scm",
    "#%private/steel/print" => "../scheme/print.scm",
    "#%private/steel/ports" => "../scheme/modules/ports.scm",
    "#%private/steel/control" => "../scheme/modules/parameters.scm",
    "#%private/steel/switch" => "../scheme/modules/switch.scm",
    "#%private/steel/bytevectors" => "../scheme/modules/bytevectors.scm",
    "srfi/4" => "../scheme/modules/srfi-4.scm",
    "rnrs/bytevectors" => "../scheme/modules/rnrs-bytevectors.scm",
    "steel/typed-arrays" => "../scheme/modules/typed-arrays.scm",
    "#%private/steel/reader" => "../scheme/modules/reader.scm",
    "#%private/steel/stdlib" => "../scheme/stdlib.scm",
    "#%private/steel/let" => "../scheme/modules/let.scm",
    "#%private/steel/match" => "../scheme/modules/match.scm",
    "#%private/steel/sort" => "../scheme/modules/sort.scm",
    "#%private/steel/streams" => "../scheme/modules/streams.scm",
    "#%private/steel/transducers" => "../scheme/modules/transducers.scm",
    "steel/serde" => "../scheme/modules/serde.scm",
    "steel/signatures" => "../scheme/modules/signatures.scm",
    "steel/require-transform" => "../scheme/modules/require-transform.scm",
    "steel/provide-transform" => "../scheme/modules/provide-transform.scm",
    "steel/require" => "../scheme/modules/require.scm",
    "steel/provide" => "../scheme/modules/provide.scm",
    "#%private/steel/passes" => "../scheme/modules/passes.scm";
    "steel/markdown" => source MARKDOWN_MODULE
);

// The stdlib, whose macros code gets by requiring it
pub(crate) const STDLIB_MODULE: &str = "#%private/steel/stdlib";
pub(crate) const STDLIB_REQUIRE: &str = "(require \"#%private/steel/stdlib\")";
// The language's `let`, which checks its names and expands to the stdlib's
pub(crate) const LET_MODULE: &str = "#%private/steel/let";

// The stdlib's `let`, which stands for the core form. Templates write it as `let`, not under a
// module's name for it, so what reads code by its forms (binders in templates, phase 1 locals)
// sees a `let`. Its module scope still says whose `let` it is (`replaces_core`).
fn stands_for_let(m: &SteelMacro) -> bool {
    m.is_core() && m.name().resolve() == "let"
}

// The disk cache doesn't keep a module that requires a module for syntax, other than the
// language's own for-syntax requires, which are part of the build key
fn cache_refuses(require: &RequireObject) -> bool {
    require.for_syntax
        && !PRELUDE_MODULES.contains(&require.path.get_path().to_str().unwrap_or_default())
}

// A module's own requires shadow the prelude it imports, as a Racket module's shadow its
// language, so the prelude's macros are looked for last
fn language_last(mut overlays: Vec<RequiredMacroMap<'_>>) -> Vec<RequiredMacroMap<'_>> {
    overlays.sort_by_key(|x| x.map.language);
    overlays
}

create_prelude!(
    "#%private/steel/stdlib",
    "#%private/steel/let",
    "#%private/steel/control",
    "#%private/steel/contract",
    "#%private/steel/print",
    "#%private/steel/ports",
    "#%private/steel/reader",
    "#%private/steel/match",
    "#%private/steel/sort",
    "#%private/steel/streams",
    "#%private/steel/transducers",
    "#%private/steel/bytevectors",
);

/// Takes a fully qualified path, and resolves it to a relative path,
/// for use in determining a unique module name irrespective of where the
/// module was loaded.
pub(crate) fn fully_qualified_to_relative(
    path: PathBuf,
    search_dirs: &[PathBuf],
) -> std::io::Result<PathBuf> {
    // First, check if the path is relative:
    let working_dir = std::env::current_dir()?;

    if let Ok(p) = path.strip_prefix(&working_dir) {
        if p.exists() {
            return Ok(p.to_path_buf());
        }
    }

    for p in search_dirs {
        if let Ok(p) = p.strip_prefix(&working_dir) {
            if p.exists() {
                return Ok(p.to_path_buf());
            }
        }
    }

    Ok(path)
}

steel_parser::process_state! {
    #[state(Host)]
    #[cfg(not(target_family = "wasm"))]
    pub static STEEL_SEARCH_PATHS: Lazy<Option<Vec<PathBuf>>> = Lazy::new(|| {
        std::env::var("STEEL_SEARCH_PATHS")
            .ok()
            .map(|x| std::env::split_paths(x.as_str()).collect::<Vec<_>>())
    });
}

pub fn steel_search_dirs() -> Vec<PathBuf> {
    #[cfg(not(target_family = "wasm"))]
    return STEEL_SEARCH_PATHS.clone().unwrap_or_default();

    #[cfg(target_family = "wasm")]
    return Vec::new();
}

steel_parser::process_state! {
    #[state(Host)]
    #[cfg(not(target_family = "wasm"))]
    pub static STEEL_HOME: Lazy<Option<String>> = Lazy::new(|| {
        std::env::var("STEEL_HOME").ok().or_else(|| {
            let home = env_home::env_home_dir().map(|x| x.join(".steel"));

            if let Some(home) = home {
                if home.exists() {
                    return Some(home.into_os_string().into_string().unwrap());
                }

                #[cfg(target_os = "windows")]
                {
                    if let Err(e) = std::fs::create_dir(&home) {
                        eprintln!("Unable to create steel home directory {:?}: {}", home, e)
                    }

                    return Some(home.into_os_string().into_string().unwrap());
                }
            }

            // No XDG directories on Hermit: STEEL_HOME, or ~/.steel if it exists
            #[cfg(target_os = "hermit")]
            return None;

            #[cfg(not(any(target_os = "windows", target_os = "hermit")))]
            {
                let bd = xdg::BaseDirectories::new();
                let home = bd.data_home;

                home.map(|mut x: PathBuf| {
                    x.push("steel");

                    // Just go ahead and initialize the directory, even though
                    // this is probably not the best place to do this. This almost
                    // assuredly could be lifted out of this check since failing here
                    // could cause some annoyance.
                    if !x.exists() {
                        if let Err(e) = std::fs::create_dir(&x) {
                            eprintln!("Unable to create steel home directory {:?}: {}", x, e)
                        }
                    }

                    x.into_os_string().into_string().unwrap()
                })
            }

            #[cfg(target_os = "windows")]
            None
        })
    });
}

steel_parser::process_state! {
    #[state(Host)]
    #[cfg(target_family = "wasm")]
    pub static STEEL_HOME: Lazy<Option<String>> = Lazy::new(|| None);
}

pub fn steel_home() -> Option<String> {
    STEEL_HOME.clone()
}

/// The directory a module's path is relative to.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize)]
pub enum ModuleRoot {
    /// The directory of the first module the main program required.
    Entry,
    /// The cogs directory of the steel home.
    Home,
    /// One of the search directories.
    Search,
}

/// Where a module was found when it was required.
#[derive(Clone, Debug, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub struct ModuleOrigin {
    pub path: PathBuf,
    pub root: ModuleRoot,
    pub root_dir: PathBuf,
    /// The path from the root directory, separated by `/`.
    pub relative: String,
}

// How a require was resolved.
enum Found<'a> {
    Beside,
    Home(&'a Path),
    Search(&'a Path),
}

/// Module origins by prefix path, and prefix paths by root and relative
/// path.
#[derive(Clone, Default, serde::Serialize, serde::Deserialize)]
pub struct ModuleOrigins {
    entry: Option<PathBuf>,
    by_prefix_path: FxHashMap<String, ModuleOrigin>,
    by_relative: FxHashMap<(ModuleRoot, String), String>,
}

impl ModuleOrigins {
    pub fn get(&self, path: &Path) -> Option<&ModuleOrigin> {
        self.by_prefix_path.get(prefix_path(path))
    }

    pub(crate) fn by_prefix_path(&self, prefix_path: &str) -> Option<&ModuleOrigin> {
        self.by_prefix_path.get(prefix_path)
    }

    pub(crate) fn prefix_path_for(&self, root: ModuleRoot, relative: &str) -> Option<&str> {
        self.by_relative
            .get(&(root, relative.to_string()))
            .map(|x| x.as_str())
    }

    // Keeps the first origin recorded for a module.
    fn record(&mut self, requirer: &Path, main: bool, found: Found, spec: &str, path: &Path) {
        let Some(key) = path.to_str().map(|_| prefix_path(path).to_string()) else {
            return;
        };

        if self.by_prefix_path.contains_key(&key) {
            return;
        }

        let origin = match found {
            Found::Beside if main => {
                if self.entry.is_none() {
                    self.entry = path.parent().map(|x| x.to_path_buf());
                }

                self.entry.clone().and_then(|root_dir| {
                    let relative = relative_to_root(&root_dir, path)?;
                    Some((ModuleRoot::Entry, root_dir, relative))
                })
            }
            Found::Beside => self.get(requirer).and_then(|parent| {
                let dir = parent.relative.rsplit_once('/').map_or("", |x| x.0);
                relative_from(dir, Path::new(spec))
                    .map(|relative| (parent.root, parent.root_dir.clone(), relative))
            }),
            Found::Home(dir) => relative_from("", Path::new(spec))
                .map(|relative| (ModuleRoot::Home, dir.to_path_buf(), relative)),
            Found::Search(dir) => relative_from("", Path::new(spec))
                .map(|relative| (ModuleRoot::Search, dir.to_path_buf(), relative)),
        };

        let Some((root, root_dir, relative)) = origin else {
            return;
        };

        // Another file already has this name under the root.
        if self.by_relative.contains_key(&(root, relative.clone())) {
            return;
        }

        self.by_relative
            .insert((root, relative.clone()), key.clone());
        self.by_prefix_path.insert(
            key,
            ModuleOrigin {
                path: path.to_path_buf(),
                root,
                root_dir,
                relative,
            },
        );
    }
}

// `path` relative to `dir`, or None if `path` is absolute. A path that
// leaves the root keeps its leading `..`.
fn relative_from(dir: &str, path: &Path) -> Option<String> {
    use std::path::Component;

    let mut parts: Vec<&str> = dir.split('/').filter(|x| !x.is_empty()).collect();

    for component in path.components() {
        match component {
            Component::Normal(part) => parts.push(part.to_str()?),
            Component::CurDir => {}
            Component::ParentDir => match parts.last() {
                Some(&"..") | None => parts.push(".."),
                Some(_) => {
                    parts.pop();
                }
            },
            Component::RootDir | Component::Prefix(_) => return None,
        }
    }

    Some(parts.join("/"))
}

// `path` relative to `root`. Both are absolute.
fn relative_to_root(root: &Path, path: &Path) -> Option<String> {
    let shared = root
        .components()
        .zip(path.components())
        .take_while(|(a, b)| a == b)
        .count();

    let mut parts = vec![".."; root.components().count() - shared];
    for component in path.components().skip(shared) {
        parts.push(component.as_os_str().to_str()?);
    }

    Some(parts.join("/"))
}

/// Manages the modules
/// keeps some visited state on the manager for traversal
/// Also keeps track of the metadata for each file in order to determine
/// if it needs to be recompiled
#[derive(Clone)]
pub struct ModuleManager {
    pub(crate) compiled_modules: CompiledModuleCache,
    pub(crate) file_metadata: crate::HashMap<PathBuf, SystemTime>,
    visited: FxHashSet<PathBuf>,
    custom_builtins: HashMap<String, String>,
    rollback_metadata: crate::HashMap<PathBuf, SystemTime>,
    // Phase 0 code that modules had kept when the last compile began
    rollback_deferred: crate::HashMap<PathBuf, DeferredCode>,
    pub(crate) late_require: bool,
    // The program's phase 1 instances of modules, for its later requires in the same compile
    top_level_instances: FxHashMap<PathBuf, String>,
    pub(crate) template_imports: Vec<crate::parser::expand_visitor::TemplateImport>,
    // #[serde(skip_serializing, skip_deserializing)]
    module_resolvers: Resolvers,

    prelude_string: Cow<'static, str>,

    pub(crate) origins: ModuleOrigins,
}

#[derive(serde::Serialize, serde::Deserialize)]
pub(crate) struct SavedModuleManager {
    compiled_modules: Vec<(PathBuf, CompiledModule)>,
    deferred: Vec<(PathBuf, ExprKind)>,
    late_require: bool,
    template_imports: Vec<crate::parser::expand_visitor::TemplateImport>,
    origins: ModuleOrigins,
}

/// A saved module manager as what changed from another, see `SavedCompilerDelta`
#[derive(Clone, serde::Serialize, serde::Deserialize)]
pub(crate) struct SavedModuleManagerDelta {
    compiled_modules: crate::compiler::compiler::MapDelta<PathBuf, CompiledModule>,
    deferred: crate::compiler::compiler::MapDelta<PathBuf, ExprKind>,
    late_require: bool,
    template_imports: Vec<crate::parser::expand_visitor::TemplateImport>,
    origins: ModuleOrigins,
}

impl SavedModuleManagerDelta {
    pub(crate) fn module_prefixes(&self) -> Vec<(PathBuf, CompactString)> {
        self.compiled_modules
            .clone()
            .into_parts()
            .0
            .into_iter()
            .map(|(path, module)| (path, module.prefix()))
            .collect()
    }
}

impl ModuleManager {
    /// See `Compiler::apply_delta`
    pub(crate) fn apply_delta(&mut self, delta: SavedModuleManagerDelta) {
        let SavedModuleManagerDelta {
            compiled_modules,
            deferred,
            late_require,
            template_imports,
            origins,
        } = delta;
        let (changed, removed) = compiled_modules.into_parts();
        for path in removed {
            self.compiled_modules.compiled_modules.remove(&path);
        }
        for (path, module) in changed {
            self.compiled_modules.compiled_modules.insert(path, module);
        }
        let (changed, removed) = deferred.into_parts();
        for path in removed {
            self.compiled_modules.deferred.remove(&path);
        }
        for (path, code) in changed {
            self.compiled_modules
                .deferred
                .insert(path, DeferredCode(code));
        }
        self.late_require = late_require;
        self.template_imports = template_imports;
        self.origins = origins;
    }
}

impl SavedModuleManager {
    pub(crate) fn delta_from(self, base: &SavedModuleManager) -> SavedModuleManagerDelta {
        use crate::compiler::compiler::MapDelta;
        SavedModuleManagerDelta {
            compiled_modules: MapDelta::between(
                base.compiled_modules.iter().map(|(k, v)| (k, v)),
                self.compiled_modules.iter().map(|(k, v)| (k, v)),
            ),
            deferred: MapDelta::between(
                base.deferred.iter().map(|(k, v)| (k, v)),
                self.deferred.iter().map(|(k, v)| (k, v)),
            ),
            late_require: self.late_require,
            template_imports: self.template_imports,
            origins: self.origins,
        }
    }

    pub(crate) fn with_delta(mut self, delta: SavedModuleManagerDelta) -> SavedModuleManager {
        delta
            .compiled_modules
            .apply_to_pairs(&mut self.compiled_modules);
        delta.deferred.apply_to_pairs(&mut self.deferred);
        SavedModuleManager {
            compiled_modules: self.compiled_modules,
            deferred: self.deferred,
            late_require: delta.late_require,
            template_imports: delta.template_imports,
            origins: delta.origins,
        }
    }
}

pub trait SourceModuleResolver: Send + Sync {
    fn resolve(&self, key: &str) -> Option<String>;
    fn exists(&self, key: &str) -> bool;
}

/// Answers every `require` that isn't of Steel's own modules, a Rust module or a module
/// registered by name, in place of the file system: with a loader set, Steel never looks for
/// or reads module files itself. Set with `Engine::set_module_loader`.
pub trait ModuleLoader: Send + Sync {
    /// The id of the module `spec` names when the module `from` requires it, or `None` if
    /// there is no such module. `from` is the requiring module's id, or for code compiled
    /// without one (`eval-string`, a program run without a path) the engine's require base,
    /// `None` if that isn't set either. The id is the module's identity: two requires that
    /// resolve to the same id get the same module, and its own requires come back here with
    /// it as `from`.
    fn resolve(&self, from: Option<&str>, spec: &str) -> Option<String>;

    /// The source of the module `id`.
    fn read(&self, id: &str) -> std::io::Result<String>;

    /// A value that changes whenever the source of `id` does, so that a module required
    /// again is compiled again only if it changed. Hashes the source by default.
    fn version(&self, id: &str) -> std::io::Result<u64> {
        use std::hash::{Hash, Hasher};
        let mut hasher = std::collections::hash_map::DefaultHasher::new();
        self.read(id)?.hash(&mut hasher);
        Ok(hasher.finish())
    }
}

// Where required modules come from besides Steel's own and Rust's
#[derive(Clone, Default)]
pub(crate) struct Resolvers {
    sources: Vec<Arc<dyn SourceModuleResolver>>,
    loader: Option<Arc<dyn ModuleLoader>>,
    // The requiring module of code compiled without a path
    base: Option<PathBuf>,
}

impl Resolvers {
    fn exists(&self, key: &str) -> bool {
        self.sources.iter().any(|x| x.exists(key))
    }

    // A module's id as the loader's `from`
    fn from(name: &Path) -> Option<&str> {
        name.to_str().filter(|x| !x.is_empty())
    }

    // When the file or the loader's module `path` last changed
    fn stamp(&self, path: &Path) -> std::io::Result<SystemTime> {
        match &self.loader {
            Some(loader) => {
                let version = loader.version(&path.to_string_lossy())?;
                Ok(crate::time::UNIX_EPOCH + crate::time::Duration::from_nanos(version))
            }
            None => std::fs::metadata(path)?.modified(),
        }
    }
}

/// Whether requires are answered by a `ModuleLoader`, so that nothing about them is looked
/// up on the disk.
pub(crate) fn module_loader_in_use() -> bool {
    REQUIRE_CONTEXTS.with(|x| {
        x.borrow()
            .last()
            .is_some_and(|context| context.resolvers.loader.is_some())
    })
}

impl ModuleManager {
    pub(crate) fn new(
        compiled_modules: crate::HashMap<PathBuf, CompiledModule>,
        file_metadata: crate::HashMap<PathBuf, SystemTime>,
    ) -> Self {
        ModuleManager {
            compiled_modules: CompiledModuleCache::new(compiled_modules),
            file_metadata,
            visited: FxHashSet::default(),
            custom_builtins: HashMap::new(),
            rollback_metadata: crate::HashMap::new(),
            rollback_deferred: crate::HashMap::new(),
            late_require: false,
            top_level_instances: FxHashMap::default(),
            template_imports: Vec::new(),
            module_resolvers: Resolvers::default(),
            prelude_string: Cow::Borrowed(PRELUDE_STRING),
            origins: ModuleOrigins::default(),
        }
    }

    /// What compiling modules left here that a later compile reads, for a boot
    /// image saved to disk. Resolvers, custom builtins and file times are the
    /// host's, and left to it.
    pub(crate) fn save(&self) -> SavedModuleManager {
        // Every field, so a new one has to be saved here or said why not
        let ModuleManager {
            compiled_modules,
            // The host's files: none of the stdlib's modules are files
            file_metadata: _,
            // Per compile
            visited: _,
            rollback_metadata: _,
            rollback_deferred: _,
            top_level_instances: _,
            // The host's
            custom_builtins: _,
            module_resolvers: _,
            // The same in every process
            prelude_string: _,
            late_require,
            template_imports,
            origins,
        } = self;
        let CompiledModuleCache {
            // The host's
            cache_dir: _,
            compiled_modules,
            deferred,
            // This process's
            disk: _,
        } = compiled_modules;
        SavedModuleManager {
            compiled_modules: compiled_modules
                .iter()
                .map(|(path, module)| (path.clone(), module.clone()))
                .collect(),
            deferred: deferred
                .iter()
                .map(|(path, code)| (path.clone(), code.0.clone()))
                .collect(),
            late_require: *late_require,
            template_imports: template_imports.clone(),
            origins: origins.clone(),
        }
    }

    /// Puts what `save` kept back into this manager
    pub(crate) fn restore(&mut self, saved: SavedModuleManager) {
        self.compiled_modules
            .compiled_modules
            .extend(saved.compiled_modules);
        self.compiled_modules.deferred.extend(
            saved
                .deferred
                .into_iter()
                .map(|(path, code)| (path, DeferredCode(code))),
        );
        self.late_require = saved.late_require;
        self.template_imports = saved.template_imports;
        self.origins = saved.origins;
    }

    pub fn origins(&self) -> &ModuleOrigins {
        &self.origins
    }

    pub fn add_builtin_module(&mut self, module_name: String, mut text: String) {
        // Custom external builtins should be loaded with the prelude first, otherwise
        // they'll need to handle a bunch of imports
        text.insert_str(0, &self.prelude_string);

        self.custom_builtins.insert(module_name, text);
    }

    pub fn modules(&self) -> &crate::HashMap<PathBuf, CompiledModule> {
        &self.compiled_modules.compiled_modules
    }

    /// Where `(require "spec")` in `requirer` (a module's path, or a directory) finds the
    /// module, without loading it: the key in `modules()`.
    pub(crate) fn resolve_require(
        &self,
        requirer: &Path,
        builtin_modules: &ModuleContainer,
        search_dirs: &[PathBuf],
        spec: &str,
    ) -> Result<PathBuf> {
        let home = cogs_home();
        let (path, _) = resolve_require_spec(
            requirer,
            &self.custom_builtins,
            &self.module_resolvers,
            builtin_modules,
            search_dirs,
            &home,
            spec,
            Span::default(),
        )?;
        Ok(path.get_path().into_owned())
    }

    pub fn modules_mut(&mut self) -> &mut crate::HashMap<PathBuf, CompiledModule> {
        &mut self.compiled_modules.compiled_modules
    }

    pub(crate) fn disk_cache(&mut self) -> &mut crate::compiler::module_cache::State {
        &mut self.compiled_modules.disk
    }

    pub(crate) fn default() -> Self {
        Self::new(crate::HashMap::default(), crate::HashMap::default())
    }

    pub fn set_prelude_string(&mut self, prelude_string: Cow<'static, str>) {
        self.prelude_string = prelude_string;
    }

    pub fn use_default_prelude_string(&mut self) {
        self.prelude_string = Cow::Borrowed(PRELUDE_STRING);
    }

    pub(crate) fn register_module_resolver(
        &mut self,
        resolver: impl SourceModuleResolver + 'static,
    ) {
        self.module_resolvers.sources.push(Arc::new(resolver));
    }

    pub(crate) fn set_module_loader(&mut self, loader: Option<Arc<dyn ModuleLoader>>) {
        self.module_resolvers.loader = loader;
    }

    pub(crate) fn set_require_base(&mut self, base: Option<PathBuf>) {
        self.module_resolvers.base = base;
    }

    // Add the module directly to the compiled module cache
    pub(crate) fn add_module(
        &mut self,
        path: PathBuf,
        global_macro_map: &mut FxHashMap<InternedString, SteelMacro>,
        kernel: &mut Option<Kernel>,
        sources: &mut Sources,
        builtin_modules: ModuleContainer,
    ) -> Result<()> {
        self.visited.clear();

        // TODO: Expand macros on the fly when visiting a module. Don't wait till the end
        // Macro expansion should happen as we enter a module.
        let mut module_builder = ModuleBuilder::new_from_path(
            path,
            &mut self.compiled_modules,
            &mut self.visited,
            &mut self.file_metadata,
            sources,
            kernel,
            builtin_modules,
            global_macro_map,
            &self.custom_builtins,
            &[],
            &self.module_resolvers,
            &self.prelude_string,
            &mut self.origins,
        )?;

        module_builder.compile()?;

        Ok(())
    }

    /// Answers what the transformers of a top level require's specs ask, as the builder of the
    /// main program would
    pub(crate) fn spec_answerer<'a>(
        &'a mut self,
        global_macro_map: &'a FxHashMap<InternedString, SteelMacro>,
        sources: &'a mut Sources,
        path: Option<PathBuf>,
        builtin_modules: ModuleContainer,
        search_dirs: &'a [PathBuf],
    ) -> TopLevelAnswerer<'a> {
        TopLevelAnswerer {
            manager: self,
            global_macro_map,
            sources,
            path,
            builtin_modules,
            search_dirs,
        }
    }

    pub(crate) fn require_context(
        &self,
        path: Option<&Path>,
        search_dirs: &[PathBuf],
    ) -> RequireContext {
        let dir = match path.or(self.module_resolvers.base.as_deref()) {
            Some(path) => path.to_path_buf(),
            None if self.module_resolvers.loader.is_some() => PathBuf::new(),
            None => std::env::current_dir().unwrap_or_default(),
        };
        RequireContext::new(
            &dir,
            &self.custom_builtins,
            &self.module_resolvers,
            search_dirs,
        )
    }

    pub(crate) fn rollback_metadata(&mut self) {
        self.file_metadata = self.rollback_metadata.clone();
        self.compiled_modules.deferred = self.rollback_deferred.clone();
    }

    // #[allow(unused)]
    pub(crate) fn compile_main(
        &mut self,
        global_macro_map: &mut FxHashMap<InternedString, SteelMacro>,
        kernel: &mut Option<Kernel>,
        sources: &mut Sources,
        mut exprs: Vec<ExprKind>,
        path: Option<PathBuf>,
        builtin_modules: ModuleContainer,
        lifted_kernel_environments: &mut HashMap<String, KernelDefMacroSpec>,
        phase1_imports: &mut Vec<Phase1Import>,
        lifted_macro_environments: &mut HashMap<PathBuf, HashSet<InternedString>>,
        search_dirs: &[PathBuf],
        global_map: &FxHashMap<InternedString, usize>,
    ) -> Result<Vec<ExprKind>> {
        // Wipe the visited set on entry
        self.visited.clear();

        if !self.late_require {
            self.rollback_metadata = self.file_metadata.clone();
            self.rollback_deferred = self.compiled_modules.deferred.clone();
        }

        // TODO
        // This is also explicitly wrong -> we should separate the global macro map from the macros found locally in this module
        // For instance, (cond) is global, but (define-syntax blagh) might be local to main
        // if a module then defines a function (blagh) that is used inside its scope, this would expand the macro in that scope
        // which we do not want
        // The program's own definitions shadow what it requires
        let mut redefinitions = MacroRedefinitions::default();
        let mut defined: FxHashSet<InternedString> =
            extract_macro_defs(&mut exprs, global_macro_map, &mut redefinitions)?
                .into_iter()
                .collect();

        defined.extend(collect_globals(&exprs));
        exprs.iter().for_each(|x| defined_names(x, &mut defined));
        exprs
            .iter()
            .for_each(|x| crate::parser::expand_visitor::defined_macro_names(x, &mut defined));

        let mut module_builder = ModuleBuilder::main(
            path,
            exprs,
            &mut self.compiled_modules,
            &mut self.visited,
            &mut self.file_metadata,
            sources,
            kernel,
            builtin_modules.clone(),
            global_macro_map,
            &self.custom_builtins,
            search_dirs,
            &self.module_resolvers,
            &self.prelude_string,
            &mut self.origins,
        )?;

        let mut module_statements = module_builder.compile()?;

        module_builder.collect_provides()?;

        // What the program's names refer to, for macros' literals and free-identifier=?
        let mut imports = FxHashMap::default();
        for require_object in module_builder
            .require_objects
            .iter()
            .filter(|x| !x.for_syntax)
        {
            let path = require_object.path.get_path();
            if let Some(module) = module_builder
                .compiled_modules
                .compiled_modules
                .get(path.as_ref())
            {
                let from: InternedString = module.name.to_string_lossy().as_ref().into();
                for (local, original) in imported_names(require_object, module) {
                    imports.insert(local, (from, original));
                }
            }
        }
        let top_level = InternedString::from_static("top-level");
        crate::parser::expand_visitor::imports_replace_definitions(top_level, &imports, &defined);
        crate::parser::expand_visitor::record_module_bindings(
            top_level,
            crate::parser::expand_visitor::ModuleBindings {
                own: defined.iter().copied().collect(),
                imports,
            },
        );
        let _current = crate::parser::expand_visitor::CurrentModule::set(top_level);

        let mut ast = core::mem::take(&mut module_builder.source_ast);

        let mut require_defines = Vec::new();

        let mut explicit_requires = HashMap::new();

        for require_object in module_builder
            .require_objects
            .iter()
            .filter(|x| !x.for_syntax)
        {
            let path = require_object.path.get_path();
            explicit_requires.clear();

            // If there _are_ explicit identifiers to import, limit what we import to what
            // is in the set
            for ident in &require_object.idents_to_import {
                match ident {
                    MaybeRenamed::Normal(i) => {
                        explicit_requires.insert(i.atom_identifier().unwrap().clone(), None);
                    }

                    MaybeRenamed::Renamed(from, to) => {
                        explicit_requires.insert(
                            from.atom_identifier().unwrap().clone(),
                            Some(to.atom_identifier().unwrap().clone()),
                        );
                    }
                }
            }

            // println!("{:?}", path);
            let module = if let Some(module) = module_builder
                .compiled_modules
                .get(path.as_ref(), module_builder.sources)
            {
                module
            } else {
                // log::debug!(target: "modules", "No provides found for module, skipping: {:?}", path);

                continue;
            };

            for provide_expr in &module.provides {
                // For whatever reason, the value coming into module.provides is an expression like: (provide expr...)
                for provide in &provide_expr.list().unwrap().args[1..] {
                    let other_module_prefix = module.prefix();

                    // TODO: Expand the contract out into something we expect
                    // Otherwise, this is going to blow up
                    match provide {
                        ExprKind::List(l) => {
                            if let Some(qualifier) = l.first_ident() {
                                match *qualifier {
                                    x if x == *REQUIRE_IDENT_SPEC => {
                                        // Directly expand into define/contract, but with the value just being the hash get below

                                        // (bind/c contract name 'name)

                                        let name = l.args.get(1).unwrap();

                                        if !explicit_requires.is_empty()
                                            && !name
                                                .atom_identifier()
                                                .map(|x| explicit_requires.contains_key(x))
                                                .unwrap_or_default()
                                        {
                                            continue;
                                        }

                                        if module
                                            .macro_map
                                            .contains_key(name.atom_identifier().unwrap())
                                        {
                                            continue;
                                        }

                                        let hash_get = expr_list![
                                            ExprKind::atom(*PROTO_HASH_GET),
                                            ExprKind::atom(
                                                CompactString::new(MODULE_PREFIX)
                                                    + &other_module_prefix
                                            ),
                                            ExprKind::Quote(Box::new(Quote::new(
                                                name.clone(),
                                                SyntaxObject::default(Datum::Quote)
                                            ))),
                                        ];

                                        let mut owned_name = name.clone();

                                        // If we have the alias listed, we should use it
                                        if !explicit_requires.is_empty() {
                                            if let Some(alias) = explicit_requires
                                                .get(name.atom_identifier().unwrap())
                                                .copied()
                                                .flatten()
                                            {
                                                *owned_name.atom_identifier_mut().unwrap() =
                                                    alias.clone();
                                            }
                                        }

                                        if let Some(prefix) = &require_object.prefix {
                                            if let Some(existing) = owned_name.atom_identifier_mut()
                                            {
                                                let mut prefixed_identifier = prefix.clone();
                                                prefixed_identifier.push_str(existing.resolve());

                                                // Update the existing identifier to point to a new one with the prefix applied
                                                *existing = prefixed_identifier.into();
                                            }
                                        }

                                        let define = ExprKind::Define(Box::new(Define::new(
                                            owned_name,
                                            hash_get,
                                            SyntaxObject::default(Datum::Define),
                                        )));

                                        require_defines.push(define);
                                    }
                                    _ => {
                                        stop!(TypeMismatch => format!("provide expects either an identifier, (for-syntax <ident>), or (contract/out ...), found: {}", provide))
                                    }
                                }
                            } else {
                                stop!(TypeMismatch => "provide expects either an identifier or a (for-syntax <ident>)")
                            }
                        }
                        ExprKind::Atom(_) => {
                            if !explicit_requires.is_empty()
                                && !provide
                                    .atom_identifier()
                                    .map(|x| explicit_requires.contains_key(x))
                                    .unwrap_or_default()
                            {
                                continue;
                            }

                            if module
                                .macro_map
                                .contains_key(provide.atom_identifier().unwrap())
                            {
                                continue;
                            }

                            let hash_get = expr_list![
                                ExprKind::atom(*PROTO_HASH_GET),
                                ExprKind::atom(
                                    CompactString::new(MODULE_PREFIX) + &other_module_prefix
                                ),
                                ExprKind::Quote(Box::new(Quote::new(
                                    provide.clone(),
                                    SyntaxObject::default(Datum::Quote)
                                ))),
                            ];

                            let mut owned_provide = provide.clone();

                            // If we have the alias listed, we should use it
                            if !explicit_requires.is_empty() {
                                if let Some(alias) = explicit_requires
                                    .get(provide.atom_identifier().unwrap())
                                    .copied()
                                    .flatten()
                                {
                                    *owned_provide.atom_identifier_mut().unwrap() = alias.clone();
                                }
                            }

                            // TODO: If there is a prefix applied, use it here?
                            if let Some(prefix) = &require_object.prefix {
                                // println!("Found prefix: {}", prefix);

                                if let Some(existing) = owned_provide.atom_identifier_mut() {
                                    let mut prefixed_identifier = prefix.clone();
                                    prefixed_identifier.push_str(existing.resolve());

                                    // Update the existing identifier to point to a new one with the prefix applied
                                    *existing = prefixed_identifier.into();
                                }
                            }

                            let define = ExprKind::Define(Box::new(Define::new(
                                owned_provide,
                                hash_get,
                                SyntaxObject::default(Datum::Define),
                            )));

                            require_defines.push(define);
                        }
                        _ => {
                            stop!(TypeMismatch => "provide expression needs to either be a `contract/out` form or an identifier")
                        }
                    }
                }
            }

            for (source, local) in extra_aliases(require_object, module) {
                let local = match &require_object.prefix {
                    Some(prefix) => (prefix.clone() + local.resolve()).into(),
                    None => local,
                };
                require_defines.push(ExprKind::Define(Box::new(Define::new(
                    ExprKind::atom(local),
                    module_get(&module.prefix(), source),
                    SyntaxObject::default(Datum::Define),
                ))));
            }
        }

        let mut mangled_asts = Vec::with_capacity(ast.len());

        let require_objects = core::mem::take(&mut module_builder.require_objects);
        drop(module_builder);
        self.template_imports.extend(
            require_objects
                .iter()
                .flat_map(|x| x.template_imports.iter().cloned()),
        );

        if let Some(kernel) = kernel.as_mut() {
            // A require of the program's that comes later shares its instances
            if !self.late_require {
                self.top_level_instances.clear();
            }
            let instantiated = &mut self.top_level_instances;

            for require_object in require_objects.iter().filter(|x| x.for_syntax) {
                let path = require_object.path.get_path().into_owned();
                let mut unused = Vec::new();
                let (module, macros, _) = Self::find_in_scope_macros(
                    &mut self.compiled_modules,
                    Some(&mut *kernel),
                    &path,
                    require_object,
                    &mut unused,
                );

                let procedural = procedural_for_syntax(kernel, module, require_object);

                let instance = instantiate_for_syntax(
                    kernel,
                    &self.compiled_modules.compiled_modules,
                    global_macro_map,
                    &builtin_modules,
                    require_object,
                    true,
                    &macros,
                    instantiated,
                )?;

                for import in instance.imports {
                    phase1_imports.retain(|x| x.local != import.local);
                    phase1_imports.push(import);
                }

                kernel.add_phase1_macros("top-level", macros, procedural, instance.renames);
            }
        }

        // TODO: Move this to the lower level as well
        // It seems we're only doing this expansion at the top level, but we _should_ do this at the lower level as well
        // Also require the macros that the requires re-export, from the modules that define them
        let reexported: Vec<RequireObject> = require_objects
            .iter()
            .filter(|x| !x.for_syntax)
            .flat_map(|x| reexport_requires(&self.compiled_modules.compiled_modules, x))
            .collect();

        // Gather each require's macros first, so the program can be expanded one form at a
        // time, and a macro defined by one form's macros hides the imported ones from then on
        struct RequiredMacros {
            path: PathBuf,
            module_name: String,
            in_scope_macros: FxHashMap<InternedString, SteelMacro>,
            name_mangler: NameMangler,
            exported: FxHashMap<InternedString, InternedString>,
            private: HashSet<InternedString>,
        }

        let mut required = Vec::new();

        for require_object in require_objects
            .iter()
            .filter(|x| !x.for_syntax)
            .chain(reexported.iter())
        {
            let require_for_syntax = require_object.path.get_path();

            let (module, mut in_scope_macros, name_mangler) = Self::find_in_scope_macros(
                &mut self.compiled_modules,
                kernel.as_mut(),
                require_for_syntax.as_ref(),
                require_object,
                &mut mangled_asts,
            );

            in_scope_macros.retain(|name, _| !defined.contains(name));

            let module_name = module.name.to_str().unwrap().to_string();

            for import in provided_phase1_bindings(kernel.as_ref(), module, require_object) {
                if !phase1_imports.iter().any(|x| x.local == import.local) {
                    phase1_imports.push(import);
                }
            }

            let has_kernel_macros = kernel
                .as_ref()
                .is_some_and(|kernel| kernel.has_procedural_macros(&module_name));

            let exported = provided_kernel_macros(kernel.as_ref(), module, require_object);

            // A procedural macro required again replaces any macro of the same name defined
            // since, of either kind
            for name in exported.keys() {
                if !defined.contains(name) {
                    crate::parser::expand_visitor::remove_macro(global_macro_map, name);

                    if let Some(kernel) = kernel.as_mut() {
                        kernel.forget_macro("top-level", name);
                    }
                }
            }

            // Even if it provides none, the module's macros can expand to its private ones
            if has_kernel_macros {
                let exported = exported.clone();

                lifted_kernel_environments
                    .entry(module_name.clone())
                    .or_insert_with(|| KernelDefMacroSpec {
                        _env: module_name.clone(),
                        exported: FxHashMap::default(),
                        name_mangler: name_mangler.clone(),
                    })
                    .exported
                    .extend(exported);
            }

            // Code here can't use the module's private macros. The module's own macros refer to
            // them with its prefix
            let prefix = module.prefix();
            let provided = provided_names(module);
            let private: HashSet<InternedString> = module
                .macro_map
                .keys()
                .filter(|name| !provided.contains(*name))
                .filter(|name| !name.resolve().starts_with(prefix.as_str()))
                .copied()
                .collect();

            required.push(RequiredMacros {
                path: module.name.clone(),
                module_name,
                in_scope_macros,
                name_mangler,
                exported,
                private,
            });
        }

        // Procedural macros from the requires and the program get their arguments as written
        let _procedural = crate::parser::expand_visitor::ProceduralHeads::set(
            lifted_kernel_environments
                .values()
                .flat_map(|x| x.exported.keys().copied())
                .chain(
                    kernel
                        .as_ref()
                        .map(|kernel| kernel.procedural_names("top-level"))
                        .unwrap_or_default(),
                )
                .collect(),
            &ast,
        );

        for expr in ast.iter_mut() {
            for index in 0..required.len() {
                // @matt 12/8/2023
                // The easiest thing to do here, is to go to the other module, and find
                // what defmacros have been exposed on the require for syntax. Once those
                // have been found, we run a pass with kernel expansion, limiting the
                // expander to only use the macros that we've exposed. After that,
                // we run the expansion again, using the full suite of defmacro capabilities.
                //
                // The question that remains - how to define the neat phases of what kinds
                // of macros can expand into what? Can defmacro -> syntax-rules -> defmacro?
                // This could eventually prove to be cumbersome, but it is still early
                // for defmacro. Plus, I need to create a syntax-case or syntax-parse
                // frontend before the defmacro style macros become too pervasive.
                //
                // TODO: Replicate this behavior over to builtin modules
                let RequiredMacros {
                    path,
                    module_name,
                    in_scope_macros,
                    name_mangler,
                    exported,
                    ..
                } = &mut required[index];

                // First expand the in scope macros
                if !expand_foreign(expr, in_scope_macros, GlobalMap::Set(&name_mangler.globals))? {
                    continue;
                }

                let _source_id = sources.get_source_id(path).unwrap();

                // Their expansions refer to the module's other macros of both kinds with its
                // prefix, but only to the procedural ones it provides
                let globals = name_mangler.globals.clone();
                crate::parser::expand_visitor::expand_with_kernel_defining(
                    expr,
                    in_scope_macros,
                    GlobalMap::Set(&globals),
                    crate::parser::expand_visitor::KernelExpander::for_module(
                        kernel.as_mut(),
                        module_name,
                        Some(exported),
                        name_mangler,
                    ),
                    false,
                )?;

                let mut generated = FxHashSet::default();
                crate::parser::expand_visitor::defined_macro_names(expr, &mut generated);

                for name in generated {
                    if defined.insert(name) {
                        for other in required.iter_mut() {
                            other.in_scope_macros.remove(&name);
                            other.exported.remove(&name);
                        }
                    }
                }
            }
        }

        for RequiredMacros {
            path,
            in_scope_macros,
            mut private,
            ..
        } in required
        {
            // Global macro map - also need to expand with ALL macros
            // post expansion in the target environment, which means we can't _just_
            // extend the global macro map with the target in scope macros, we need to
            // do something like the two pass expansion
            // An imported macro with a prelude macro's name doesn't change what the prelude's
            // templates use
            for (name, m) in in_scope_macros {
                crate::parser::expand_visitor::define_macro(global_macro_map, name, m);
            }

            // Also hide the macros the program shadows with its own definitions
            private.extend(defined.iter().copied());

            lifted_macro_environments.insert(path, private);
        }

        // The program's and its imports' variables spelled like core forms hide the forms
        let core_definitions = core_spelled_definitions(&ast);
        let core_variables: FxHashSet<InternedString> = core_spelled_definitions(&require_defines)
            .into_iter()
            .chain(core_definitions.iter().copied())
            .map(|(name, _)| name)
            .collect();

        // Include the defines from the modules now imported
        module_statements.append(&mut require_defines);

        // The next two lines here expand _all_ of the source code with the top level macros
        // This is necessary because of the std library macros, although this should be able to be
        // solved with scoped imports of the standard library explicitly
        module_statements.append(&mut ast);

        time!("Top level macro evaluation time", {
            // Forms after a require are expanded once it's done, with what it imports, by the
            // compiler's pass over the top level forms in order
            let mut required = false;
            for expr in module_statements.iter_mut() {
                if redefinitions.reached(global_macro_map, expr) {
                    continue;
                }

                if let ExprKind::List(l) = expr {
                    crate::parser::expand_visitor::forget_replaced_macro(global_macro_map, l);
                }

                required = required || has_require(expr);
                // Phase 1 code is expanded where it runs, with its own macros
                if required || crate::parser::kernel::is_phase1_form(expr) {
                    continue;
                }

                let found_in_scope = crate::parser::expand_visitor::expand_with_variables(
                    expr,
                    global_macro_map,
                    GlobalMap::Map(global_map),
                    Some(&core_variables),
                    &core_definitions,
                )?;

                for item in found_in_scope.iter() {
                    crate::parser::expand_visitor::remove_macro(global_macro_map, item);

                    for (_, shadowed_vars) in lifted_macro_environments.iter_mut() {
                        // If this was recently shadowed, then we don't want it any more.
                        shadowed_vars.insert(*item);
                    }
                }
            }

            redefinitions.finish(global_macro_map);
        });

        Ok(module_statements)
    }

    fn find_in_scope_macros<'a>(
        compiled_modules: &'a mut CompiledModuleCache,
        mut kernel: Option<&mut Kernel>,
        require_for_syntax: &'a PathBuf,
        require_object: &'a RequireObject,
        mangled_asts: &'a mut Vec<ExprKind>,
    ) -> (
        &'a CompiledModule,
        FxHashMap<InternedString, SteelMacro>,
        NameMangler,
    ) {
        // Looked up for reading: the map is persistent and a compile keeps a snapshot of it,
        // so a `get_mut` copies the modules sharing its node, code and all
        let module = compiled_modules
            .compiled_modules
            .get(require_for_syntax)
            .unwrap_or_else(|| panic!("Module missing!: {:?}", require_for_syntax));

        let prefix = module.prefix();

        // Collect globals and also, anything that is imported
        let mut globals = collect_globals(&module.ast);

        // Bring in what they provided first, but then if we can't find that, we'll have to
        // find all of the remaining ones by fetching all of their dependencies, and then
        // reborrowing
        globals.extend(
            module
                .require_objects
                .iter()
                .filter(|x| !x.for_syntax)
                .flat_map(|x| x.as_identifiers()),
        );

        let modules_to_check = module
            .require_objects
            .iter()
            .filter_map(|x| {
                if x.idents_to_import.is_empty() && !x.for_syntax {
                    Some(x.path.get_path().into_owned())
                } else {
                    None
                }
            })
            .collect::<Vec<_>>();

        let requires: Vec<RequireObject> = module
            .require_objects
            .iter()
            .filter(|x| !x.for_syntax)
            .cloned()
            .collect();

        let module_name = module.name.to_str().unwrap_or_default().to_owned();

        // Macros the module imports. Its code refers to them with its prefix, unless it
        // defines the same names itself
        let mut rules = FxHashMap::default();
        let mut procedural = FxHashMap::default();
        let mut own = collect_globals(&module.ast);
        own.extend(module.own_macros.iter().copied());
        // Imports its templates write as they are (`stands_for_let`)
        let mut unmangled = FxHashSet::default();
        // The variables it imports, which hide the prelude's macros
        let imported = imported_values(compiled_modules, kernel.as_deref(), &requires);

        for required in &requires {
            let Some(other) = compiled_modules
                .compiled_modules
                .get(required.path.get_path().as_ref())
            else {
                continue;
            };
            let hidden = |local: &InternedString| is_prelude(other) && imported.contains(local);

            for (local, name) in as_required(&provided_names(other), required) {
                match other.macro_map.get(&name) {
                    Some(_) if own.contains(&local) || hidden(&local) => {}
                    // Under another name, `base:let`, it's mangled like any import and
                    // `core_named_head` finds it
                    Some(m) if stands_for_let(m) && local.resolve() == "let" => {
                        unmangled.insert(local);
                    }
                    Some(m) => {
                        rules.insert(local, m.clone());
                    }
                    None => {}
                }
            }

            // And the macros it re-exports, from the modules that define them
            let reexported: FxHashSet<InternedString> =
                other.reexports.iter().map(|x| x.provided).collect();
            for (local, provided) in as_required(&reexported, required) {
                if own.contains(&local) || hidden(&local) {
                    continue;
                }
                let Some(m) = other
                    .reexports
                    .iter()
                    .find(|x| x.provided == provided)
                    .and_then(|x| {
                        compiled_modules
                            .compiled_modules
                            .get(x.source.get_path().as_ref())?
                            .macro_map
                            .get(&x.name)
                    })
                else {
                    continue;
                };
                if stands_for_let(m) && local.resolve() == "let" {
                    unmangled.insert(local);
                } else {
                    rules.insert(local, m.clone());
                }
            }

            let environment = other.name.to_str().unwrap_or_default().to_owned();

            for (local, name) in provided_kernel_macros(kernel.as_deref(), other, required) {
                if !own.contains(&local) && !hidden(&local) {
                    procedural.insert(local, (environment.clone(), name));
                }
            }
        }

        for importing_module in modules_to_check {
            let other_module = compiled_modules
                .compiled_modules
                .get(&importing_module)
                .unwrap();

            for provide_expr in &other_module.provides {
                // TODO: Handle provide spec stuff!
                for provide in &provide_expr.list().unwrap().args[1..] {
                    if let Some(ident) = provide.atom_identifier() {
                        globals.insert(*ident);
                    }

                    if let Some(list) = provide.list().and_then(|x| x.second_ident()) {
                        globals.insert(*list);
                    }
                }
            }
        }

        let module = compiled_modules
            .compiled_modules
            .get(require_for_syntax)
            .unwrap_or_else(|| panic!("Module missing!: {:?}", require_for_syntax));

        globals.retain(|x| !unmangled.contains(x));
        let mut name_mangler = NameMangler::new(globals, prefix.clone()).in_module(&module_name);

        // If the module hasn't been emitted already, then include it here
        if !module.emitted {
            let mut module_ast = module.ast.clone();

            name_mangler.mangle_vars(&mut module_ast);

            mangled_asts.append(&mut module_ast);
        }

        // The module's code refers to its imported macros and its own procedural macros with
        // its prefix, using the names it imports them as
        let own_procedural = kernel
            .as_deref()
            .and_then(|kernel| kernel.exported_defmacros(&module_name))
            .unwrap_or_default();

        procedural.extend(
            own_procedural
                .iter()
                .map(|name| (*name, (module_name.clone(), *name))),
        );

        name_mangler.add_macros(procedural.keys().chain(rules.keys()).copied());

        // Its templates also refer to its own syntax-rules macros with its prefix, so a macro
        // of the same name at the use site can't replace them. Its macros can also be found
        // under those names.
        let own_rules: Vec<InternedString> = module
            .macro_map
            .iter()
            .filter(|(name, m)| {
                !m.special_mangled && module.own_macros.contains(*name) && !stands_for_let(m)
            })
            .map(|(name, _)| *name)
            .collect();

        name_mangler.add_macros(own_rules.iter().copied());

        let should_mangle = module
            .macro_map
            .iter()
            .any(|(_, smacro)| !smacro.special_mangled && !smacro.is_mangled());

        // Only the first import of a module mangles its macros, and writes to it
        if should_mangle {
            let module = compiled_modules
                .compiled_modules
                .get_mut(require_for_syntax)
                .unwrap();
            {
                for (_, smacro) in Arc::make_mut(&mut module.macro_map).iter_mut() {
                    if !smacro.special_mangled && !smacro.is_mangled() {
                        for expr in smacro.exprs_mut() {
                            name_mangler.visit(expr);
                        }
                        smacro.mark_mangled();
                        smacro.mark_definition_resolved(&module_name);
                    }
                }

                let aliases: Vec<(InternedString, SteelMacro)> = own_rules
                    .iter()
                    .filter_map(|name| {
                        let m = module.macro_map.get(name)?.clone();
                        Some(((prefix.clone() + name.resolve()).into(), m))
                    })
                    .collect();

                Arc::make_mut(&mut module.macro_map).extend(aliases);
            }
        }
        let module = compiled_modules
            .compiled_modules
            .get(require_for_syntax)
            .unwrap();

        // let provided_macros = module.provides_for
        // let expander = Expander::new(&module.macro_map);
        // TODO
        // expand expressions one by one
        // if expansion with _just_ public macros from the required module doesn't do anything, stop
        // if it _does_ change, do another pass with all of the macros in scope
        // do this for each of the expressions in the file in this loop
        // TODO -> try not cloning this
        // TODO -> do this in the module expansion as well
        let mut in_scope_macros = module
            .provides_for_syntax
            .iter()
            // Chain with just the normal provides!
            .chain(module.provides.iter().flat_map(|x| {
                x.list().unwrap().args[1..]
                    .iter()
                    .filter_map(|x| x.atom_identifier())
            }))
            .filter_map(|x| {
                let smacro = module.macro_map.get(x);
                if let Some(smacro) = smacro {
                    Some((*x, smacro.clone()))
                } else {
                    None
                }
            })
            .collect::<FxHashMap<_, _>>();

        // If the require_object specifically imports things, we should reference it

        if !require_object.idents_to_import.is_empty() {
            // Only the macros the require names
            let provided = core::mem::take(&mut in_scope_macros);

            for maybe in &require_object.idents_to_import {
                match maybe {
                    MaybeRenamed::Normal(n) => {
                        if let Some(ident) = n.atom_identifier() {
                            // If the macro is not provided, we should
                            // not bring it in
                            if !provided.contains_key(ident) {
                                continue;
                            }

                            if let Some(mut m) = module.macro_map.get(ident).cloned() {
                                for expr in m.exprs_mut() {
                                    name_mangler.visit(expr);
                                }

                                if let Some(prefix) = &require_object.prefix {
                                    in_scope_macros
                                        .insert((prefix.to_string() + ident.resolve()).into(), m);

                                    in_scope_macros.remove(ident);
                                } else {
                                    in_scope_macros.insert(*ident, m);
                                }
                            }
                        }
                    }
                    MaybeRenamed::Renamed(from, to) => {
                        if let Some(ident) = from.atom_identifier() {
                            if let Some(mut m) = module.macro_map.get(ident).cloned() {
                                for expr in m.exprs_mut() {
                                    name_mangler.visit(expr);
                                }
                                // TODO: Remove this unwrap
                                // in_scope_macros.insert(*to.atom_identifier().unwrap(), m);

                                if let Some(ident) = from.atom_identifier() {
                                    if !provided.contains_key(ident) {
                                        continue;
                                    }
                                }

                                if let Some(prefix) = &require_object.prefix {
                                    in_scope_macros.insert(
                                        (prefix.to_string()
                                            + to.atom_identifier().unwrap().resolve())
                                        .into(),
                                        m,
                                    );
                                } else {
                                    in_scope_macros.insert(*to.atom_identifier().unwrap(), m);
                                }
                            }
                        }
                    }
                }
            }
        } else {
            // Pull in all of the macros that the module exposes

            for provide_expr in &module.provides {
                if let Some(provide_expr) = provide_expr.list() {
                    for ident in provide_expr.args.split_first().unwrap().1 {
                        if let Some(ident) = ident.atom_identifier() {
                            if let Some(mut m) = module.macro_map.get(ident).cloned() {
                                for expr in m.exprs_mut() {
                                    name_mangler.visit(expr);
                                }

                                if let Some(prefix) = &require_object.prefix {
                                    in_scope_macros
                                        .insert((prefix.to_string() + ident.resolve()).into(), m);

                                    in_scope_macros.remove(ident);
                                } else {
                                    in_scope_macros.insert(*ident, m);
                                }
                            }
                        }
                    }
                }
            }
        }

        // Imported syntax-rules macros. Its templates refer to them with its prefix, like its
        // globals
        let imported: Vec<(InternedString, SteelMacro)> = rules
            .iter()
            .map(|(local, m)| ((prefix.clone() + local.resolve()).into(), m.clone()))
            .filter(|(alias, _)| !module.macro_map.contains_key(alias))
            .collect();

        // Also only on its first import
        if !imported.is_empty() {
            let module = compiled_modules
                .compiled_modules
                .get_mut(require_for_syntax)
                .unwrap();
            Arc::make_mut(&mut module.macro_map).extend(imported);
        }
        let compiled_modules: &'a CompiledModuleCache = compiled_modules;
        let module = compiled_modules
            .compiled_modules
            .get(require_for_syntax)
            .unwrap();

        // Code using the module needs the prefixed names its macros expand to
        in_scope_macros.extend(
            module
                .macro_map
                .iter()
                .filter(|(name, _)| name.resolve().starts_with(prefix.as_str()))
                .map(|(name, m)| (*name, m.clone())),
        );

        rules.extend(
            own_rules
                .iter()
                .filter_map(|name| Some((*name, module.macro_map.get(name)?.clone()))),
        );

        if let Some(kernel) = kernel.as_deref_mut() {
            kernel.add_macro_module(
                prefix,
                MacroModule {
                    environment: module_name,
                    mangler: name_mangler.clone(),
                    rules,
                    procedural,
                },
            );
        }

        (module, in_scope_macros, name_mangler)
    }
}

// Pre-compile module to bytecode? Is it even possible?
// Dynamically linking the module would then make it relatively
// easy to just load everything up at the start.
// Compiled module _should_ be possible now. Just create a target
// Code shared between the copies of a module, and copied only when one is
// written. The map of compiled modules is persistent and each compile keeps a
// snapshot of it, so writing to it copies the modules sharing a node with the
// one written; without this that copied all their code.
#[derive(Debug, Default)]
pub(crate) struct SharedCode<T>(Arc<T>);

impl<T> Clone for SharedCode<T> {
    fn clone(&self) -> Self {
        SharedCode(self.0.clone())
    }
}

impl<T> core::ops::Deref for SharedCode<T> {
    type Target = T;

    fn deref(&self) -> &T {
        &self.0
    }
}

impl<T: Clone> core::ops::DerefMut for SharedCode<T> {
    fn deref_mut(&mut self) -> &mut T {
        Arc::make_mut(&mut self.0)
    }
}

impl<T> From<T> for SharedCode<T> {
    fn from(value: T) -> Self {
        SharedCode(Arc::new(value))
    }
}

impl<T: serde::Serialize> serde::Serialize for SharedCode<T> {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> core::result::Result<S::Ok, S::Error> {
        (*self.0).serialize(serializer)
    }
}

impl<'de, T: serde::Deserialize<'de>> serde::Deserialize<'de> for SharedCode<T> {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> core::result::Result<Self, D::Error> {
        T::deserialize(deserializer).map(SharedCode::from)
    }
}

impl<'a, T> IntoIterator for &'a SharedCode<Vec<T>> {
    type Item = &'a T;
    type IntoIter = core::slice::Iter<'a, T>;

    fn into_iter(self) -> Self::IntoIter {
        self.0.iter()
    }
}

impl SharedCode<Vec<ExprKind>> {
    // The code, if no other copy shares it, for dropping without recursion
    fn take_unshared(&mut self) -> Vec<ExprKind> {
        Arc::get_mut(&mut self.0).map(core::mem::take).unwrap_or_default()
    }
}

#[derive(Debug, Clone, serde::Serialize, serde::Deserialize)]
pub struct CompiledModule {
    name: PathBuf,
    provides: SharedCode<Vec<ExprKind>>,
    require_objects: Vec<RequireObject>,
    provides_for_syntax: Vec<InternedString>,
    pub(crate) macro_map: Arc<FxHashMap<InternedString, SteelMacro>>,
    pub(crate) ast: SharedCode<Vec<ExprKind>>,
    emitted: bool,
    cached_prefix: CompactString,
    downstream: Vec<PathBuf>,
    downstream_builtins: Vec<PathBuf>,

    pub(crate) compiled_ast: Option<ExprKind>,
    // The syntax-rules macros it defines. The rest of its macro map comes from the prelude
    #[serde(default)]
    own_macros: FxHashSet<InternedString>,
    // Macros it imports and re-exports
    #[serde(default)]
    reexports: Vec<Reexport>,
}

// A module's code can nest too deep to drop recursively
impl Drop for CompiledModule {
    fn drop(&mut self) {
        steel_parser::ast::drop_deep(self.ast.take_unshared());
        steel_parser::ast::drop_deep(self.provides.take_unshared());
        steel_parser::ast::drop_deep(self.compiled_ast.take());
    }
}

// A macro that a module provides but another module defines
#[derive(Debug, Clone, serde::Serialize, serde::Deserialize)]
struct Reexport {
    source: PathOrBuiltIn,
    // Its name in the defining module
    name: InternedString,
    // The name the module provides it as
    provided: InternedString,
}

// Requires for the macros a required module re-exports: one require of each defining module,
// for those macros only
fn reexport_requires(
    modules: &crate::HashMap<PathBuf, CompiledModule>,
    require_object: &RequireObject,
) -> Vec<RequireObject> {
    let Some(module) = modules.get(require_object.path.get_path().as_ref()) else {
        return Vec::new();
    };

    let provided: FxHashSet<InternedString> = module.reexports.iter().map(|x| x.provided).collect();

    as_required(&provided, require_object)
        .into_iter()
        .filter_map(|(local, provided)| {
            let reexport = module.reexports.iter().find(|x| x.provided == provided)?;

            Some(RequireObject {
                path: reexport.source.clone(),
                for_syntax: false,
                idents_to_import: vec![MaybeRenamed::Renamed(
                    ExprKind::atom(reexport.name),
                    ExprKind::atom(local),
                )],
                prefix: None,
                span: require_object.span,
                ops: Vec::new(),
                template: Vec::new(),
                template_imports: Vec::new(),
                spec: None,
            })
        })
        .collect()
}

pub(crate) const BAD_REQUIRE_SPEC: &str = "require expects a module path, or a require spec such as only-in, prefix-in, rename-in, except-in or for-syntax";

pub(crate) fn is_require_spec(spec: &ExprKind) -> bool {
    match spec {
        ExprKind::Atom(a) => matches!(a.syn.ty, Datum::StringLiteral(_)),
        ExprKind::List(l) => l.first_ident().is_some_and(|x| {
            x.resolve() == "#%require-spec"
                || (x.resolve() == "#%require-specs" && l.args[1..].iter().all(is_require_spec))
                || (*x == *FOR_SYNTAX && l.args.get(1).is_some_and(is_require_spec))
        }),
        _ => false,
    }
}

pub(crate) fn flatten_require_specs(spec: ExprKind, out: &mut Vec<ExprKind>) {
    match spec {
        ExprKind::List(l)
            if l.first_ident()
                .is_some_and(|x| x.resolve() == "#%require-specs") =>
        {
            l.args
                .into_iter()
                .skip(1)
                .for_each(|x| flatten_require_specs(x, out))
        }
        // `(for-syntax (#%require-specs a b))` is `(for-syntax a) (for-syntax b)`
        ExprKind::List(l) if l.first_ident() == Some(&*FOR_SYNTAX) && l.len() == 2 => {
            let mut inner = Vec::new();
            flatten_require_specs(l.args[1].clone(), &mut inner);
            let head = l.args[0].clone();
            out.extend(
                inner
                    .into_iter()
                    .map(|x| ExprKind::List(List::new(thin_vec![head.clone(), x]))),
            );
        }
        spec => out.push(spec),
    }
}

pub(crate) struct RequireContext {
    dir: PathBuf,
    file: Option<PathBuf>,
    custom_builtins: Vec<String>,
    resolvers: Resolvers,
    search_dirs: Vec<PathBuf>,
}

impl RequireContext {
    fn new(
        location: &Path,
        custom_builtins: &HashMap<String, String>,
        resolvers: &Resolvers,
        search_dirs: &[PathBuf],
    ) -> Self {
        let mut dir = location.to_path_buf();
        // A loader's ids aren't files on this disk
        let file = if resolvers.loader.is_some() {
            Resolvers::from(&dir).map(|_| dir.clone())
        } else {
            dir.is_file().then(|| dir.clone())
        };
        if file.is_some() {
            dir.pop();
        }
        RequireContext {
            dir,
            file,
            custom_builtins: custom_builtins.keys().cloned().collect(),
            resolvers: resolvers.clone(),
            search_dirs: search_dirs.to_vec(),
        }
    }
}

pub(crate) struct RequireContextGuard;

impl RequireContextGuard {
    pub(crate) fn set(context: RequireContext) -> Self {
        REQUIRE_CONTEXTS.with(|x| x.borrow_mut().push(context));
        RequireContextGuard
    }
}

impl Drop for RequireContextGuard {
    fn drop(&mut self) {
        REQUIRE_CONTEXTS.with(|x| x.borrow_mut().pop());
    }
}

pub(crate) fn module_exists(path: &str) -> bool {
    if BUILT_INS.iter().any(|x| x.0 == path) {
        return true;
    }
    REQUIRE_CONTEXTS.with(|x| {
        let contexts = x.borrow();
        let Some(context) = contexts.last() else {
            return Path::new(path).is_file();
        };
        if context.custom_builtins.iter().any(|x| x == path) || context.resolvers.exists(path) {
            return true;
        }
        if let Some(loader) = &context.resolvers.loader {
            let from = context.file.as_deref().and_then(Resolvers::from);
            return loader.resolve(from, path).is_some();
        }
        context.dir.join(path).is_file()
            || cogs_home().is_some_and(|home| home.join(path).is_file())
            || context.search_dirs.iter().any(|x| x.join(path).is_file())
    })
}

// The requiring module's directory and file
pub(crate) fn requiring_location() -> (PathBuf, Option<PathBuf>) {
    REQUIRE_CONTEXTS
        .with(|x| {
            x.borrow()
                .last()
                .map(|context| (context.dir.clone(), context.file.clone()))
        })
        .unwrap_or_else(|| (std::env::current_dir().unwrap_or_default(), None))
}

pub(crate) fn provided_by(spec: &ExprKind, out: &mut Vec<SteelVal>) -> Result<()> {
    use crate::parser::tryfrom_visitor::SyntaxObjectFromExprKind;

    let span = crate::parser::span_visitor::get_span(spec);
    let mut provide = |local: &ExprKind, exported: &InternedString| -> Result<()> {
        out.push(SteelVal::ListV(
            vec![
                SyntaxObjectFromExprKind::try_from_expr_kind(local.clone())?,
                SteelVal::SymbolV(exported.resolve().into()),
            ]
            .into_iter()
            .collect(),
        ));
        Ok(())
    };
    if let Some(name) = spec.atom_identifier() {
        return provide(spec, name);
    }
    let ExprKind::List(l) = spec else {
        stop!(BadSyntax => format!("bad provide spec: {spec}"); span);
    };
    match l.first_ident().map(|x| x.resolve()) {
        Some("#%provide-specs") => l.args[1..].iter().try_for_each(|x| provided_by(x, out)),
        Some("#%provide-as") if l.len() == 3 => {
            let Some(exported) = l.args[2].atom_identifier() else {
                stop!(BadSyntax => "#%provide-as expects a name to provide it as"; span);
            };
            provide(&l.args[1], exported)
        }
        _ => stop!(BadSyntax => format!("bad provide spec: {spec}"); span),
    }
}

fn spec_path(spec: &ExprKind) -> Option<&Atom> {
    match spec {
        ExprKind::Atom(a) if matches!(a.syn.ty, Datum::StringLiteral(_)) => Some(a),
        ExprKind::List(l) => l.args.iter().find_map(spec_path),
        _ => None,
    }
}

pub(crate) fn imports_to_require_spec(
    imports: SteelVal,
    sources: SteelVal,
    stx: SteelVal,
) -> Result<SteelVal> {
    use crate::parser::ast::TryFromSteelValVisitorForExprKind as FromValue;

    let list = |x: &SteelVal| match x {
        SteelVal::ListV(l) => Ok(l.iter().cloned().collect::<Vec<_>>()),
        other => stop!(TypeMismatch => "expected a list of imports, found: {}", other),
    };
    let span = match &stx {
        SteelVal::SyntaxObject(s) => s.syntax_loc(),
        _ => Span::default(),
    };

    // Grouped by module and phase, in order
    struct Group {
        key: String,
        for_syntax: bool,
        path: ExprKind,
        pairs: Vec<ExprKind>,
    }
    fn group(modules: &mut Vec<Group>, path: &SteelVal, phase: &SteelVal) -> Result<usize> {
        let path = FromValue::root(path)?;
        let for_syntax = match phase {
            SteelVal::IntV(0) => false,
            SteelVal::IntV(1) => true,
            other => stop!(TypeMismatch => "expected phase 0 or 1, found: {}", other),
        };
        let key = path.to_string();
        Ok(
            match modules
                .iter()
                .position(|x| x.key == key && x.for_syntax == for_syntax)
            {
                Some(i) => i,
                None => {
                    modules.push(Group {
                        key,
                        for_syntax,
                        path,
                        pairs: Vec::new(),
                    });
                    modules.len() - 1
                }
            },
        )
    }
    let mut modules: Vec<Group> = Vec::new();
    // A name from one module is bound once, here rather than by the only-in it becomes
    let mut bound: FxHashMap<(String, usize), crate::rvals::SteelString> = FxHashMap::default();
    for import in list(&imports)? {
        let [local, src, path, phase] = &list(&import)?[..] else {
            stop!(TypeMismatch => "expected (local-id src-sym mod-path phase), found: {}", import);
        };
        let i = group(&mut modules, path, phase)?;
        let SteelVal::SymbolV(src) = src else {
            stop!(TypeMismatch => "expected a symbol, found: {}", src);
        };
        let name = match local {
            SteelVal::SyntaxObject(s) => s.syntax_datum().to_string(),
            other => other.to_string(),
        };
        match bound.get(&(name.clone(), i)) {
            Some(other) if other == src => continue,
            Some(_) => {
                let span = match local {
                    SteelVal::SyntaxObject(s) => s.syntax_loc(),
                    _ => span,
                };
                stop!(BadSyntax => format!("{name}: imported twice with different bindings"); span);
            }
            None => {
                bound.insert((name, i), src.clone());
            }
        }
        let pair = ExprKind::List(List::new(thin_vec![
            ExprKind::atom(src.as_str()),
            FromValue::root(local)?
        ]));
        modules[i].pairs.push(pair);
    }
    for source in list(&sources)? {
        let [path, phase] = &list(&source)?[..] else {
            stop!(TypeMismatch => "expected (mod-path phase), found: {}", source);
        };
        group(&mut modules, path, phase)?;
    }

    let mut specs = thin_vec![ExprKind::atom("#%require-specs")];
    for Group {
        for_syntax,
        path,
        pairs,
        ..
    } in modules
    {
        let mut only = thin_vec![ExprKind::Atom(Atom::new(SyntaxObject::new(
            Datum::Keyword("#:only".into()),
            span
        )))];
        only.extend(pairs);
        let spec = ExprKind::List(List::new(thin_vec![
            ExprKind::atom("#%require-spec"),
            path,
            ExprKind::List(List::new(only))
        ]));
        specs.push(if for_syntax {
            ExprKind::List(List::new(thin_vec![ExprKind::atom(*FOR_SYNTAX), spec]))
        } else {
            spec
        });
    }
    crate::parser::tryfrom_visitor::SyntaxObjectFromExprKind::try_from_expr_kind(ExprKind::List(
        List::new(specs),
    ))
}

fn load_phase1(
    expander: &mut ExpanderMany,
    queue: &mut Vec<ExprKind>,
    environment: &str,
) -> Result<Vec<ExprKind>> {
    let mut forms = core::mem::take(queue);
    let Some(kernel) = expander.kernel.as_mut().and_then(|x| x.map.as_deref_mut()) else {
        return Ok(forms);
    };
    kernel.load_syntax_transformers(
        &mut forms,
        environment.to_owned(),
        &[],
        Vec::new(),
        Vec::new(),
    )?;
    Ok(forms)
}

#[derive(Clone, Default)]
struct FormInfo {
    expanded: bool,
    written: bool,
    procedural: FxHashSet<InternedString>,
    span: Span,
}

impl FormInfo {
    fn from_macro(span: Span) -> Self {
        FormInfo {
            span,
            ..Default::default()
        }
    }
}

fn template_path(spec: &ExprKind) -> Option<ScopeSetId> {
    match spec {
        ExprKind::Atom(a) if matches!(a.syn.ty, Datum::StringLiteral(_)) => a
            .syn
            .scopes
            .introduced()
            .then(|| a.syn.scopes.introductions()),
        ExprKind::List(l) => l.args.iter().find_map(template_path),
        _ => None,
    }
}

// The prefix for the names a template's require imports. A module's are numbered
// within it and name it, so they're the same whichever process compiles it.
fn template_prefix(module: &Path, main: bool) -> String {
    if main {
        let n = TEMPLATE_PREFIXES.fetch_add(1, core::sync::atomic::Ordering::Relaxed);
        return format!("#%template{n}:");
    }
    let n = MODULE_TEMPLATE_PREFIXES.with(|m| {
        let mut m = m.borrow_mut();
        let n = m.entry(module.to_path_buf()).or_default();
        *n += 1;
        *n
    });
    format!(
        "#%template{n}@{}:",
        path_to_prefix_name(module.to_path_buf())
    )
}

// A module compile starts its template prefixes over
fn restart_template_prefixes(module: &Path) {
    MODULE_TEMPLATE_PREFIXES.with(|m| m.borrow_mut().remove(module));
}

pub(crate) fn split_for_syntax(require: &mut crate::parser::ast::Require) {
    if !require.modules.iter().any(|x| {
        x.list()
            .is_some_and(|l| l.first_ident() == Some(&*FOR_SYNTAX) && l.len() > 2)
    }) {
        return;
    }
    let mut specs = Vec::with_capacity(require.modules.len());
    for spec in core::mem::take(&mut require.modules) {
        match spec {
            ExprKind::List(l) if l.first_ident() == Some(&*FOR_SYNTAX) && l.len() > 2 => {
                let head = l.args[0].clone();
                for inner in l.args.into_iter().skip(1) {
                    specs.push(ExprKind::List(List::new(thin_vec![head.clone(), inner])));
                }
            }
            spec => specs.push(spec),
        }
    }
    require.modules = specs;
}

pub(crate) fn not_a_require_spec(spec: &ExprKind) -> String {
    match spec.list().and_then(|x| x.first_ident()) {
        Some(head) => format!("{head}: not a require sub-form"),
        None => BAD_REQUIRE_SPEC.to_owned(),
    }
}

fn require_ops(ops: &[ExprKind], require_object: &mut RequireObjectBuilder) -> Result<()> {
    let pair = |x: &ExprKind| {
        let l = x.list().filter(|x| x.len() == 2)?;
        Some((*l.args[0].atom_identifier()?, *l.args[1].atom_identifier()?))
    };
    for op in ops {
        let parsed = op.list().filter(|x| !x.is_empty()).and_then(|l| {
            let names = &l.args[1..];
            let op = match l.args[0].atom_syntax_object()?.ty.to_string().as_str() {
                "#:only" => RequireOp::Only(
                    names
                        .iter()
                        .map(|x| x.atom_identifier().map(|x| (*x, *x)).or_else(|| pair(x)))
                        .collect::<Option<_>>()?,
                ),
                "#:prefix" => match names {
                    [prefix] => RequireOp::Prefix(prefix.atom_identifier()?.resolve().to_owned()),
                    _ => return None,
                },
                "#:rename" => RequireOp::Rename(names.iter().map(pair).collect::<Option<_>>()?),
                "#:except" => RequireOp::Except(
                    names
                        .iter()
                        .map(|x| x.atom_identifier().copied())
                        .collect::<Option<_>>()?,
                ),
                _ => return None,
            };
            Some(op)
        });
        let Some(parsed) = parsed else {
            stop!(BadSyntax => "#%require-spec: bad operation"; op.span());
        };
        // For a module that isn't compiled from source, only these apply
        match &parsed {
            RequireOp::Only(names) if require_object.idents_to_import.is_empty() => {
                require_object.idents_to_import = names
                    .iter()
                    .map(|(from, to)| {
                        MaybeRenamed::Renamed(ExprKind::atom(*from), ExprKind::atom(*to))
                    })
                    .collect();
            }
            RequireOp::Prefix(prefix) => {
                let inner = require_object.prefix.take().unwrap_or_default();
                require_object.prefix = Some(prefix.clone() + &inner);
            }
            _ => {}
        }
        require_object.ops.push(parsed);
    }
    Ok(())
}

fn rename_targets<'a>(spec: &'a ExprKind, out: &mut Vec<&'a SyntaxObject>) {
    let Some(l) = spec.list() else {
        return;
    };
    match l.first_ident().map(|x| x.resolve()) {
        Some("#%require-spec") => {
            if let Some(path) = l.args.get(1) {
                rename_targets(path, out);
            }
            for op in l.args.iter().skip(2).filter_map(ExprKind::list) {
                let kind = op.first().and_then(ExprKind::atom_syntax_object);
                if kind.is_some_and(|x| matches!(x.ty.to_string().as_str(), "#:only" | "#:rename"))
                {
                    out.extend(
                        op.args[1..]
                            .iter()
                            .filter_map(ExprKind::list)
                            .filter_map(|x| x.args.get(1)?.atom_syntax_object()),
                    );
                }
            }
        }
        Some("for-syntax") => {
            if let Some(inner) = l.args.get(1) {
                rename_targets(inner, out);
            }
        }
        _ => {}
    }
}

pub(crate) fn has_phase1_require(form: &ExprKind) -> bool {
    match form {
        ExprKind::List(l)
            if l.first_ident() == Some(&*crate::compiler::program::BEGIN_FOR_SYNTAX) =>
        {
            l.args[1..].iter().any(has_require)
        }
        ExprKind::Begin(b) => b.exprs.iter().any(has_phase1_require),
        ExprKind::List(l) if crate::parser::expand_visitor::is_begin(l) => {
            l.args[1..].iter().any(has_phase1_require)
        }
        _ => false,
    }
}

pub(crate) fn lift_phase1_requires(forms: &mut Vec<ExprKind>) {
    let mut lifted = Vec::with_capacity(forms.len());
    for mut form in core::mem::take(forms) {
        match &mut form {
            ExprKind::Begin(b) => lift_phase1_requires(&mut b.exprs),
            ExprKind::List(l) if crate::parser::expand_visitor::is_begin(l) => {
                let mut inner: Vec<ExprKind> = l.args.drain(1..).collect();
                lift_phase1_requires(&mut inner);
                l.args.extend(inner);
            }
            _ => {}
        }
        if let ExprKind::List(l) = &mut form {
            if l.first_ident() == Some(&*crate::compiler::program::BEGIN_FOR_SYNTAX) {
                let mut rest = ThinVec::new();
                for mut x in l.args.drain(1..) {
                    if !as_require(&mut x) {
                        rest.push(x);
                        continue;
                    }
                    let ExprKind::Require(mut require) = x else {
                        unreachable!()
                    };
                    for spec in require.modules.iter_mut() {
                        let inner = core::mem::replace(spec, ExprKind::empty());
                        *spec = ExprKind::List(List::new(thin_vec![
                            ExprKind::atom(*FOR_SYNTAX),
                            inner
                        ]));
                    }
                    lifted.push(ExprKind::Require(require));
                }
                if rest.is_empty() {
                    continue;
                }
                l.args.extend(rest);
            }
        }
        lifted.push(form);
    }
    *forms = lifted;
}

pub(crate) fn has_require(form: &ExprKind) -> bool {
    match form {
        ExprKind::Require(_) => true,
        ExprKind::Begin(b) => b.exprs.iter().any(has_require),
        ExprKind::List(l) if crate::parser::expand_visitor::is_begin(l) => {
            l.args[1..].iter().any(has_require)
        }
        ExprKind::List(l) => require_head(l).is_some(),
        _ => false,
    }
}

fn require_head(l: &List) -> Option<&SyntaxObject> {
    l.first()
        .and_then(ExprKind::atom_syntax_object)
        .filter(|x| {
            steel_parser::ast::CoreForm::Require.is(&x.ty)
                || x.ty == Datum::Identifier("require".into())
        })
}

pub(crate) fn as_require(form: &mut ExprKind) -> bool {
    if let ExprKind::List(l) = form {
        if let Some(head) = require_head(l) {
            let location = head.clone();
            let modules = l.args[1..].to_vec();
            *form = ExprKind::Require(Box::new(crate::parser::ast::Require::new(
                modules, location,
            )));
        }
    }
    matches!(form, ExprKind::Require(_))
}

fn cogs_home() -> Option<PathBuf> {
    STEEL_HOME
        .clone()
        .map(|x| {
            // TODO: Fix this - try to hack in a root drive
            // for windows if a unix path is provided
            if cfg!(target_os = "windows") {
                let mut result = x.trim_start_matches("/").to_string();

                let mut iter = result.chars();
                iter.next();
                if matches!(iter.next(), Some(':')) {
                    return PathBuf::from(result);
                }

                result.insert(1, ':');
                return PathBuf::from(result);
            }

            PathBuf::from(x)
        })
        .map(|mut x| {
            x.push("cogs");

            x
        })
}

// A name provided both as itself and under contract/out is provided with its contract
fn drop_uncontracted_duplicates(provides: &mut [ExprKind]) {
    let contracted: FxHashSet<InternedString> = provides
        .iter()
        .filter_map(ExprKind::list)
        .flat_map(|l| l.args.iter())
        .filter_map(ExprKind::list)
        .filter(|x| x.first_ident() == Some(&*REQUIRE_IDENT_SPEC))
        .filter_map(|x| x.args.get(1)?.atom_identifier().copied())
        .collect();
    if contracted.is_empty() {
        return;
    }
    for l in provides.iter_mut().filter_map(ExprKind::list_mut) {
        l.args
            .retain(|x| x.atom_identifier().is_none_or(|x| !contracted.contains(x)));
    }
}

pub static MANGLER_PREFIX: &str = "##mm";
pub static MODULE_PREFIX: &str = "__module-";
pub static MANGLED_MODULE_PREFIX: &str = "__module-##mm";
fn imported_variables(
    kernel: Option<&Kernel>,
    require_object: &RequireObject,
    module: &CompiledModule,
) -> Vec<InternedString> {
    let macros = provided_kernel_macros(kernel, module, require_object);
    imported_names(require_object, module)
        .into_iter()
        .filter(|(local, original)| {
            !module.macro_map.contains_key(original)
                && !macros.contains_key(local)
                && !module.provides_for_syntax.contains(original)
                && !module.reexports.iter().any(|x| x.provided == *original)
        })
        .map(|(local, _)| local)
        .collect()
}

fn import_pairs(require_object: &RequireObject) -> Vec<(InternedString, InternedString)> {
    require_object
        .idents_to_import
        .iter()
        .filter_map(|x| match x {
            MaybeRenamed::Normal(name) => name.atom_identifier().map(|x| (*x, *x)),
            MaybeRenamed::Renamed(from, to) => {
                Some((*from.atom_identifier()?, *to.atom_identifier()?))
            }
        })
        .collect()
}

fn extra_aliases(
    require_object: &RequireObject,
    module: &CompiledModule,
) -> Vec<(InternedString, InternedString)> {
    let pairs = import_pairs(require_object);
    pairs
        .iter()
        .enumerate()
        .filter(|(i, (from, _))| pairs[i + 1..].iter().any(|x| x.0 == *from))
        .map(|(_, pair)| *pair)
        .filter(|(from, _)| !module.macro_map.contains_key(from))
        .collect()
}

fn module_get(module_prefix: &str, name: InternedString) -> ExprKind {
    expr_list![
        ExprKind::atom(*PROTO_HASH_GET),
        ExprKind::atom(CompactString::new(MODULE_PREFIX) + module_prefix),
        ExprKind::Quote(Box::new(Quote::new(
            ExprKind::atom(name),
            SyntaxObject::default(Datum::Quote)
        ))),
    ]
}

// The names a require brings in, each with its name in the module it comes from
fn imported_names(
    require_object: &RequireObject,
    module: &CompiledModule,
) -> Vec<(InternedString, InternedString)> {
    let mut explicit: FxHashMap<InternedString, Vec<InternedString>> = FxHashMap::default();
    for (from, to) in import_pairs(require_object) {
        explicit.entry(from).or_default().push(to);
    }

    // Procedural macros and re-exported macros too
    let provided = module
        .provides
        .iter()
        .filter_map(ExprKind::list)
        .flat_map(|provides| provides.args.iter().skip(1))
        .filter_map(|provide| match provide {
            ExprKind::Atom(_) => provide.atom_identifier(),
            ExprKind::List(l) if l.first_ident() == Some(&*REQUIRE_IDENT_SPEC) => {
                l.args.get(1).and_then(ExprKind::atom_identifier)
            }
            _ => None,
        })
        .copied()
        .chain(module.provides_for_syntax.iter().copied())
        .chain(module.reexports.iter().map(|x| x.provided));

    let mut names = Vec::new();
    for name in provided {
        let locals = if explicit.is_empty() {
            vec![name]
        } else {
            match explicit.get(&name) {
                Some(locals) => locals.clone(),
                None => continue,
            }
        };
        for local in locals {
            let local = match &require_object.prefix {
                Some(prefix) => (prefix.clone() + local.resolve()).into(),
                None => local,
            };
            names.push((local, name));
        }
    }
    names
}

// The module path without the steel home. The module's prefix is keyed on it.
fn prefix_path(name: &Path) -> &str {
    let name = name.to_str().unwrap();

    match STEEL_HOME.as_ref() {
        Some(steel_home) => name.trim_start_matches(steel_home.as_str()),
        None => name,
    }
}

fn push_prefix_id(base: &mut CompactString, name: &Path) {
    base.push_str(&prefix_number(prefix_path(name)).to_string());
    base.push_str(MANGLER_SEPARATOR);
}

/// The number in the prefix of the module with this prefix path
pub(crate) fn prefix_number(path: &str) -> u32 {
    let mut table = MODULE_PREFIXES.lock().unwrap();
    if let Some(number) = table.0.get(path) {
        return *number;
    }
    table.1.push(path.to_string());
    let number = table.1.len() as u32;
    table.0.insert(path.to_string(), number);
    number
}

/// The prefix path of the module whose prefix has this number
pub(crate) fn prefix_path_of(number: u32) -> Option<String> {
    let table = MODULE_PREFIXES.lock().unwrap();
    table.1.get((number as usize).checked_sub(1)?).cloned()
}

/// Whether a name under a module's prefix, `##mm3__%#__let`, is one that module defines itself,
/// rather than a name it imports, such as the stdlib's `define`, which its templates write under
/// its prefix too
pub(crate) fn names_own_definition(name: &str) -> bool {
    let Some(number) = name
        .strip_prefix(MANGLER_PREFIX)
        .and_then(|rest| rest.split_once(MANGLER_SEPARATOR))
        .and_then(|(number, _)| number.parse::<u32>().ok())
    else {
        return false;
    };
    let Some(path) = prefix_path_of(number) else {
        return false;
    };
    let local = crate::parser::expand_visitor::unmangled(name);
    crate::parser::expand_visitor::module_owns(
        |module| prefix_path(Path::new(module)) == path,
        local,
    )
}

/// The modules with prefixes, in the order of their numbers
pub(crate) fn module_prefixes() -> Vec<String> {
    MODULE_PREFIXES.lock().unwrap().1.clone()
}

/// Gives the modules the numbers they had in the process that made `saved`.
/// False if this process gave one of those numbers to another module.
pub(crate) fn restore_module_prefixes(saved: &[String]) -> bool {
    let mut table = MODULE_PREFIXES.lock().unwrap();
    if table.1.iter().zip(saved).any(|(here, there)| here != there) {
        return false;
    }
    for path in saved.iter().skip(table.1.len()) {
        table.1.push(path.clone());
        let number = table.1.len() as u32;
        table.0.insert(path.clone(), number);
    }
    true
}

pub fn path_to_prefix_name(name: PathBuf) -> String {
    let mut base = CompactString::new(MANGLER_PREFIX);
    push_prefix_id(&mut base, &name);
    base.into_string()
}

pub fn path_to_module_name(name: PathBuf) -> String {
    let mut base = CompactString::new(MANGLED_MODULE_PREFIX);
    push_prefix_id(&mut base, &name);
    base.into_string()
}

// TODO: @Matt 6/12/23 - This _should_ be serializable. If possible, we can try to store intermediate objects down to some file.
impl CompiledModule {
    pub fn new(
        name: PathBuf,
        provides: Vec<ExprKind>,
        require_objects: Vec<RequireObject>,
        provides_for_syntax: Vec<InternedString>,
        macro_map: Arc<FxHashMap<InternedString, SteelMacro>>,
        ast: Vec<ExprKind>,
        downstream: Vec<PathBuf>,
        downstream_builtins: Vec<PathBuf>,
    ) -> Self {
        let mut base = CompactString::new(MANGLER_PREFIX);
        push_prefix_id(&mut base, &name);

        Self {
            name,
            provides: provides.into(),
            require_objects,
            provides_for_syntax,
            macro_map,
            ast: ast.into(),
            emitted: false,
            cached_prefix: base,
            downstream,
            downstream_builtins,
            compiled_ast: None,
            own_macros: FxHashSet::default(),
            reexports: Vec::new(),
        }
    }

    // TODO: Should cache this
    pub fn prefix(&self) -> CompactString {
        self.cached_prefix.clone()
    }

    /// What this module imports from the other modules in `modules` at run
    /// time: each name it uses, and the global that is. For a debugger
    /// evaluating code as this module sees it.
    pub(crate) fn imported_globals(
        &self,
        modules: &crate::HashMap<PathBuf, CompiledModule>,
    ) -> Vec<(InternedString, InternedString)> {
        self.require_objects
            .iter()
            .filter(|require| !require.for_syntax)
            .filter_map(|require| {
                let module = modules.get(require.path.get_path().as_ref())?;
                let prefix = module.prefix();
                Some(
                    imported_names(require, module)
                        .into_iter()
                        .map(move |(local, name)| {
                            (local, InternedString::from(prefix.clone() + name.resolve()))
                        }),
                )
            })
            .flatten()
            .collect()
    }

    /// Made this process's after it's read from the disk cache: its prefix, and
    /// the module prefixes in its requires' template prefixes (`rename`). These
    /// are plain strings, outside the tables the rest is renumbered in. (Every
    /// other string field of a module is checked to have none by the test
    /// `modules_read_from_the_cache_run_as_compiled`.)
    pub(crate) fn renumber(&mut self, rename: &mut impl FnMut(&str) -> Option<String>) {
        self.cached_prefix = path_to_prefix_name(self.name.to_path_buf()).into();
        for require in &mut self.require_objects {
            for (prefix, _) in &mut require.template {
                if let Some(renamed) = rename(prefix) {
                    *prefix = renamed;
                }
            }
            if let Some(renamed) = require.prefix.as_deref().and_then(&mut *rename) {
                require.prefix = Some(renamed);
            }
            for op in &mut require.ops {
                if let RequireOp::Prefix(prefix) = op {
                    if let Some(renamed) = rename(prefix) {
                        *prefix = renamed;
                    }
                }
            }
        }
    }

    pub fn get_compiled_ast(&self) -> &Option<ExprKind> {
        &self.compiled_ast
    }

    pub fn get_macros(&self) -> Arc<FxHashMap<InternedString, SteelMacro>> {
        self.macro_map.clone()
    }

    pub fn get_ast(&self) -> &[ExprKind] {
        &self.ast
    }

    pub fn name(&self) -> &PathBuf {
        &self.name
    }

    pub fn get_provides(&self) -> &[ExprKind] {
        &self.provides
    }

    pub fn get_requires(&self) -> &[RequireObject] {
        &self.require_objects
    }

    // pub fn get_requires(&self) -> &[PathBuf] {
    //     &self.requires
    // }

    pub fn set_emitted(&mut self, emitted: bool) {
        self.emitted = emitted;
    }

    fn to_top_level_module(
        &mut self,
        modules: &crate::HashMap<PathBuf, CompiledModule>,
        global_macro_map: &FxHashMap<InternedString, SteelMacro>,
    ) -> Result<ExprKind> {
        let mut globals = collect_globals(&self.ast);

        let mut exprs = (*self.ast).clone();

        let mut provide_definitions = Vec::new();

        // TODO: Change this to not use the full path. Unfortunately that isn't portable,
        // so we should use something that is more agnostic of the target location
        // if we were to load.
        //
        // Probably a better idea would be to somehow assign a unique ID to each module;
        // the path from the $STEEL_HOME would be relatively safe. That way we can just strip
        // the $STEEL_HOME root away from the path if it starts with it, and then have
        // that resolve to be the "name" of the module.
        let prefix = self.prefix();

        // Now we should be able to set up a series of requires with the right style
        // ;; Refresh the module definition in this namespace
        // (define a-module.rkt-b (hash-get 'b b-module.rkt-b))

        let mut explicit_requires = HashMap::new();

        // TODO: This is the same as the top level, they should be merged
        for require_object in self.require_objects.iter().filter(|x| !x.for_syntax) {
            let path = require_object.path.get_path();

            explicit_requires.clear();

            for ident in &require_object.idents_to_import {
                match ident {
                    MaybeRenamed::Normal(i) => {
                        explicit_requires.insert(i.atom_identifier().unwrap().clone(), None);
                    }
                    MaybeRenamed::Renamed(from, to) => {
                        explicit_requires.insert(
                            from.atom_identifier().unwrap().clone(),
                            Some(to.atom_identifier().unwrap().clone()),
                        );
                    }
                }
            }

            // println!("{:?}", path);
            // println!("{:?}", modules.keys().collect::<Vec<_>>());
            let module = modules.get(path.as_ref()).unwrap();

            let other_module_prefix = module.prefix();

            for provide_expr in &module.provides {
                // For whatever reason, the value coming into module.provides is an expression like: (provide expr...)
                for provide in &provide_expr.list().unwrap().args[1..] {
                    match provide {
                        ExprKind::List(l) => {
                            if let Some(qualifier) = l.first_ident() {
                                if module.macro_map.contains_key(qualifier) {
                                    continue;
                                }

                                match *qualifier {
                                    x if x == *REQUIRE_IDENT_SPEC => {
                                        // Directly expand into define/contract, but with the value just being the hash get below

                                        // (bind/c contract name 'name)

                                        let name = l.args.get(1).unwrap();

                                        if !explicit_requires.is_empty()
                                            && !name
                                                .atom_identifier()
                                                .map(|x| explicit_requires.contains_key(x))
                                                .unwrap_or_default()
                                        {
                                            continue;
                                        }

                                        if module
                                            .macro_map
                                            .contains_key(name.atom_identifier().unwrap())
                                        {
                                            continue;
                                        }

                                        let hash_get = expr_list![
                                            ExprKind::atom(*PROTO_HASH_GET),
                                            ExprKind::atom(
                                                CompactString::new(MODULE_PREFIX)
                                                    + &other_module_prefix
                                            ),
                                            ExprKind::Quote(Box::new(Quote::new(
                                                name.clone(),
                                                SyntaxObject::default(Datum::Quote)
                                            ))),
                                        ];

                                        let mut owned_name = name.clone();

                                        // If we have the alias listed, we should use it
                                        if !explicit_requires.is_empty() {
                                            if let Some(alias) = explicit_requires
                                                .get(name.atom_identifier().unwrap())
                                                .copied()
                                                .flatten()
                                            {
                                                *owned_name.atom_identifier_mut().unwrap() =
                                                    alias.clone();
                                            }
                                        }

                                        if let Some(prefix) = &require_object.prefix {
                                            if let Some(existing) = owned_name.atom_identifier_mut()
                                            {
                                                let mut prefixed_identifier = prefix.clone();
                                                prefixed_identifier.push_str(existing.resolve());

                                                // Update the existing identifier to point to a new one with the prefix applied
                                                *existing = prefixed_identifier.into();
                                            }
                                        }

                                        globals.insert(*name.atom_identifier().unwrap());

                                        let define = ExprKind::Define(Box::new(Define::new(
                                            owned_name,
                                            hash_get,
                                            SyntaxObject::default(Datum::Define),
                                        )));

                                        provide_definitions.push(define);
                                    }

                                    _ => {
                                        stop!(TypeMismatch => format!("provide expects either an identifier, (for-syntax <ident>), or (contract/out ...) - found: {}", provide))
                                    }
                                }
                            } else {
                                stop!(TypeMismatch => "provide expects either an identifier or a (for-syntax <ident>)")
                            }
                        }
                        ExprKind::Atom(_) => {
                            if !explicit_requires.is_empty()
                                && !provide
                                    .atom_identifier()
                                    .map(|x| explicit_requires.contains_key(x))
                                    .unwrap_or_default()
                            {
                                continue;
                            }

                            if module
                                .macro_map
                                .contains_key(provide.atom_identifier().unwrap())
                            {
                                continue;
                            }

                            // Mangle with a prefix if necessary
                            let mut provide = provide.clone();
                            let raw_provide = provide.clone();

                            // If we have the alias listed, we should use it
                            if !explicit_requires.is_empty() {
                                if let Some(alias) = explicit_requires
                                    .get(provide.atom_identifier().unwrap())
                                    .copied()
                                    .flatten()
                                {
                                    *provide.atom_identifier_mut().unwrap() = alias.clone();
                                }
                            }

                            if let Some(prefix) = &require_object.prefix {
                                if let Some(existing) = provide.atom_identifier_mut() {
                                    let mut prefixed_identifier = prefix.clone();
                                    prefixed_identifier.push_str(existing.resolve());

                                    // Update the existing identifier to point to a new one with the prefix applied
                                    *existing = prefixed_identifier.into();
                                }
                            }

                            let provide_ident = provide.atom_identifier().unwrap();

                            // Since this is now bound to be in the scope of the current working module, we also want
                            // this to be mangled. In the event we do something like, qualify the import, then we might
                            // have to mangle this differently
                            globals.insert(*provide_ident);

                            let define = ExprKind::Define(Box::new(Define::new(
                                ExprKind::atom(prefix.clone() + provide_ident.resolve()),
                                expr_list![
                                    ExprKind::atom(*PROTO_HASH_GET),
                                    ExprKind::atom(
                                        CompactString::new(MODULE_PREFIX) + &other_module_prefix
                                    ),
                                    ExprKind::Quote(Box::new(Quote::new(
                                        raw_provide.clone(),
                                        SyntaxObject::default(Datum::Quote)
                                    )))
                                ],
                                SyntaxObject::default(Datum::Define),
                            )));

                            // if require_object.prefix.is_some() {
                            //     println!("{}", define);
                            // }

                            provide_definitions.push(define);
                        }
                        _ => {
                            stop!(TypeMismatch => "provide expression needs to either be a `contract/out` form or an identifier")
                        }
                    }
                }
            }

            for (source, local) in extra_aliases(require_object, module) {
                let local = match &require_object.prefix {
                    Some(prefix) => (prefix.clone() + local.resolve()).into(),
                    None => local,
                };
                globals.insert(local);
                provide_definitions.push(ExprKind::Define(Box::new(Define::new(
                    ExprKind::atom(prefix.clone() + local.resolve()),
                    module_get(&other_module_prefix, source),
                    SyntaxObject::default(Datum::Define),
                ))));
            }
        }

        // Mangle all of the variables that are either:
        // 1. Defined locally in this file
        // 2. Required by another file
        let mut name_mangler =
            NameMangler::new(globals, prefix.clone()).in_module(&self.name.to_string_lossy());

        // Afterwards, walk through and unmangle any quoted values, since these
        // were intended to be used with non mangled values.
        // let name_unmangler = NameUnMangler::new(&prefix);

        name_mangler.mangle_vars(&mut exprs);

        // The provide definitions should also be mangled
        name_mangler.mangle_vars(&mut provide_definitions);

        // let mut hash_builder = Vec::new();

        // These are gonna be the pairs
        // hash_builder.push(());

        // Construct the series of provides as well, we'll want these to refer to the correct values
        //
        let mut provides: smallvec::SmallVec<[(ExprKind, ExprKind); 24]> = self
            .provides
            .iter()
            .flat_map(|x| &x.list().unwrap().args[1..])
            .cloned()
            .map(|x| (x.clone(), x))
            .collect();

        for provide in &mut provides {
            match &provide.1 {
                ExprKind::List(l) => {
                    if let Some(qualifier) = l.first_ident() {
                        match qualifier {
                            x if *x == *REQUIRE_IDENT_SPEC => {
                                // *provide = expand(l.get(2).unwrap().clone(), global_macro_map)?;

                                // *provide = expand(l.)

                                let (Some(name), Some(value)) = (l.get(1), l.get(2)) else {
                                    stop!(BadSyntax => "provide: contract/out expects a name and a contract"; l.location)
                                };

                                if name.atom_identifier().is_none() {
                                    stop!(BadSyntax => "provide: contract/out expects an identifier, found: {}", name; l.location)
                                }

                                provide.0 = name.clone();

                                let mut provide_expr = value.clone();
                                expand(
                                    &mut provide_expr,
                                    global_macro_map,
                                    GlobalMap::Set(&name_mangler.globals),
                                )?;

                                provide.1 = provide_expr;

                                continue;

                                // name_unmangler.unmangle_expr(provide);
                            }
                            unknown => {
                                stop!(TypeMismatch => "provide expects either an identifier, (for-syntax <ident>), or (contract/out ...), found: {}", unknown; l.location)
                            }
                        }
                    } else {
                        stop!(TypeMismatch => "provide expects either an identifier or a (for-syntax <ident>)"; l.location)
                    }
                }
                ExprKind::Atom(_) => {
                    continue;
                }
                other => {
                    stop!(TypeMismatch => "provide expression needs to either be a `contract/out` form or an identifier"; other.span())
                }
            }
        }

        // Drop all of the macro references here
        provides.retain(|x| !self.macro_map.contains_key(x.0.atom_identifier().unwrap()));

        // We want one without the mangled version, for the actual provides
        let un_mangled = provides.clone();

        let left_unmangled: Vec<_> = un_mangled.into_iter().map(|x| x.0).collect();

        let mut right: Vec<_> = provides.into_iter().map(|x| x.1).collect();

        name_mangler.mangle_vars(&mut right);
        // name_unmangler.unmangle_vars(&mut provides);

        let mut hash_body = thin_vec![ExprKind::ident("%proto-hash%")];

        // We can put the module name in there, but that doesn't help us get the docs out...
        // Probably need to just store the docs directly in the module itself as well?
        // hash_body.push(ExprKind::atom("#:module-name"));
        // hash_body.push(ExprKind::atom(prefix.clone()));

        // left_unmangled.pretty_print();

        hash_body.extend(interleave(
            left_unmangled.into_iter().map(|x| {
                if let ExprKind::Atom(_) = x {
                    ExprKind::Quote(Box::new(Quote::new(x, SyntaxObject::default(Datum::Quote))))
                } else if let ExprKind::List(l) = x {
                    if let Some(qualifier) = l.first_ident() {
                        match qualifier {
                            x if *x == *REQUIRE_IDENT_SPEC => {
                                todo!()
                            }
                            _ => {
                                return ExprKind::Quote(Box::new(Quote::new(
                                    l.get(2).unwrap().clone(),
                                    SyntaxObject::default(Datum::Quote),
                                )))
                            }
                        }
                    }

                    // Then this is a contract out, and we should handle it here

                    ExprKind::Quote(Box::new(Quote::new(
                        l.get(2).unwrap().clone(),
                        SyntaxObject::default(Datum::Quote),
                    )))
                    // ExprKind::Quote(Box::new(Quote::new(
                    //     x,
                    //     SyntaxObject::default(Datum::Quote),
                    // )))
                } else {
                    panic!("TODO this shouldn't be possible")
                }
            }),
            right,
        ));

        let module_define = ExprKind::Define(Box::new(Define::new(
            ExprKind::atom(CompactString::new(MODULE_PREFIX) + &prefix),
            ExprKind::List(List::new(hash_body)),
            SyntaxObject::default(Datum::Quote),
        )));
        // } else {
        //     println!("Didn't find any provides: {:?} - {}", self.name, prefix);

        //     let res = ExprKind::List(List::new(hash_body));

        //     res
        // };

        // println!("{}", module_define);

        // let mut offset = None;

        // Find offset of first non builtin require definition:
        // for (idx, expr) in exprs.iter().enumerate() {
        //     if let ExprKind::Define(d) = expr {
        //         // if !is_a_builtin_definition(d) || !is_a_require_definition(d) {
        //         if !is_a_builtin_definition(d) {
        //             // println!("Found offset at: {:?}", offset);

        //             offset = Some(idx);
        //             println!("Found offset at: {:?}", offset);
        //             break;
        //         }
        //     }
        // }

        exprs.push(module_define);

        // exprs.append(&mut provide_definitions);

        let mut builtin_definitions = Vec::new();

        exprs.retain_mut(|expr| {
            if let ExprKind::Define(d) = expr {
                if is_a_builtin_definition(d) {
                    builtin_definitions.push(core::mem::take(expr));
                    false
                } else {
                    true
                }
            } else {
                true
            }
        });

        builtin_definitions.append(&mut provide_definitions);

        let module = self.name.as_os_str().to_str().unwrap().to_owned();

        // Introduce a call to set the current module context?
        builtin_definitions.push(expr_list!(
            ExprKind::atom("#%prim.#%push-module-context"),
            ExprKind::string_lit(module)
        ));

        builtin_definitions.append(&mut exprs);

        builtin_definitions.push(expr_list!(ExprKind::atom("#%prim.#%pop-module-context"),));

        // provide_definitions.append(&mut builtin_definitions);
        // provide_definitions.append(&mut exprs);

        exprs = builtin_definitions;

        // if let Some(offset) = offset {
        // for (idx, expr) in provide_definitions.into_iter().enumerate() {
        //     exprs.insert(offset + idx, expr);
        // }
        // } else {
        // provide_definitions.append(&mut exprs);
        // }

        // println!("MODULE DEFINITIONS----");

        // exprs.pretty_print();

        // println!("END MODULE DEFINITIONS");

        // exprs.pretty_print();

        // exprs.push(module_define);

        // Construct the overall definition
        // TODO: Perhaps mangle these as well, especially if they have contracts associated with them

        // if offset.is_none() {
        //     provide_definitions.append(&mut exprs);
        // }

        let res = ExprKind::Begin(Box::new(Begin::new(
            exprs,
            SyntaxObject::default(Datum::Begin),
        )));

        // Don't include this... yet
        // self.compiled_ast = Some(res.clone());

        Ok(res)
    }

    // Turn the module into the AST node that represents the macro module in the stdlib
    fn _to_module_ast_node(&self) -> ExprKind {
        let mut body = thin_vec![
            ExprKind::Atom(Atom::new(SyntaxObject::default(Datum::Identifier(
                "module".into(),
            )))),
            ExprKind::Atom(Atom::new(SyntaxObject::default(Datum::Identifier(
                ("___".to_string() + self.name.to_str().unwrap()).into(),
            )))),
        ];

        // Put any provides at the top
        body.extend((*self.provides).clone());

        // Include any dependencies here
        // body.append(&mut self.requires.clone());

        // TODO: @Matt 10/8/22
        // Reconsider how to address this expansion.
        // We really don't want to pollute the module space - perhaps disallow shadowed built-ins so we don't need this?
        // That would probably be annoying
        // let steel_base = ExprKind::List(List::new(vec![ExprKind::atom("steel/base".to_string())]));

        // self.ast.pretty_print();

        // body.push(steel_base);

        // Put the ast nodes inside the macro
        body.extend((*self.ast).clone());

        // TODO clean this up
        let res = ExprKind::List(List::new(body));

        // if log_enabled!(target: "requires", log::Level::Debug) {
        //     debug!(target: "requires", "Module ast node: {}", res.to_string());
        // }

        res
    }
}

#[derive(Debug, Clone, PartialEq, serde::Serialize, serde::Deserialize)]
pub enum MaybeRenamed {
    Normal(ExprKind),
    Renamed(ExprKind, ExprKind),
}

#[derive(Debug, Clone, serde::Serialize, serde::Deserialize)]
pub struct RequireObject {
    pub path: PathOrBuiltIn,
    pub for_syntax: bool,
    pub idents_to_import: Vec<MaybeRenamed>,
    pub prefix: Option<String>,
    pub span: Span,
    #[serde(default)]
    ops: Vec<RequireOp>,
    #[serde(default)]
    template: Vec<(String, ScopeSetId)>,
    #[serde(default)]
    template_imports: Vec<crate::parser::expand_visitor::TemplateImport>,
    // The module as the require named it, when that's a string
    #[serde(default)]
    spec: Option<String>,
}

#[derive(Debug, Clone, serde::Serialize, serde::Deserialize)]
enum RequireOp {
    Only(Vec<(InternedString, InternedString)>),
    Prefix(String),
    Rename(Vec<(InternedString, InternedString)>),
    Except(Vec<InternedString>),
}

impl RequireObject {
    fn as_identifiers(&self) -> Vec<InternedString> {
        self.idents_to_import
            .iter()
            .filter_map(|x| match x {
                MaybeRenamed::Normal(name) => name.atom_identifier(),
                MaybeRenamed::Renamed(_, to) => to.atom_identifier(),
            })
            .map(|name| match self.prefix.as_ref() {
                Some(prefix) => (prefix.clone() + name.resolve()).into(),
                None => *name,
            })
            .collect()
    }
}

#[derive(Debug, Clone, serde::Serialize, serde::Deserialize)]
pub enum PathOrBuiltIn {
    BuiltIn(Cow<'static, str>),
    Path(PathBuf),
}

impl PathOrBuiltIn {
    pub fn get_path(&self) -> Cow<'_, PathBuf> {
        match self {
            Self::Path(p) => Cow::Borrowed(p),
            Self::BuiltIn(p) => Cow::Owned(PathBuf::from(p.to_string())),
        }
    }
}

#[derive(Default, Debug, Clone)]
struct RequireObjectBuilder {
    path: Option<PathOrBuiltIn>,
    for_syntax: bool,
    idents_to_import: Vec<MaybeRenamed>,
    // Built up prefix
    prefix: Option<String>,
    span: Span,
    ops: Vec<RequireOp>,
    template: Vec<(String, ScopeSetId)>,
    spec: Option<String>,
}

impl RequireObjectBuilder {
    fn build(self) -> Result<RequireObject> {
        let path = self
            .path
            .ok_or_else(crate::throw!(Generic => "require must have a path!"))?;

        Ok(RequireObject {
            path,
            for_syntax: self.for_syntax,
            idents_to_import: self.idents_to_import,
            prefix: self.prefix,
            span: self.span,
            ops: self.ops,
            template: self.template,
            template_imports: Vec::new(),
            spec: self.spec,
        })
    }
}

fn try_canonicalize(path: PathBuf) -> PathBuf {
    std::fs::canonicalize(&path).unwrap_or_else(|_| path)
}

/*
#[derive(Default, Clone)]
struct DependencyGraph {
    downstream: HashMap<PathBuf, Vec<PathBuf>>,
}

impl DependencyGraph {
    // Adding edges downward.
    pub fn add_edges(&mut self, parent: PathBuf, children: Vec<PathBuf>) {
        self.downstream.insert(parent, children);
    }

    pub fn remove(&mut self, parent: &PathBuf) {
        self.downstream.remove(parent);
    }

    pub fn add_edge(&mut self, parent: &PathBuf, child: PathBuf) {
        if let Some(children) = self.downstream.get_mut(parent) {
            children.push(child);
        } else {
            self.downstream.insert(parent.clone(), vec![child]);
        }
    }

    // Check everything downstream of this, to see if anything needs to be invalidated
    pub fn check_downstream_changes(
        &self,
        root: &PathBuf,
        updated_at: &crate::HashMap<PathBuf, SystemTime>,
    ) -> std::io::Result<bool> {
        let mut stack = vec![root];

        while let Some(next) = stack.pop() {
            let meta = std::fs::metadata(next)?;

            if let Some(prev) = updated_at.get(next) {
                if *prev != meta.modified()? {
                    return Ok(true);
                }
            }

            if let Some(children) = self.downstream.get(next) {
                for child in children {
                    stack.push(child);
                }
            }
        }

        Ok(false)
    }
}
*/

// A Steel module providing what a Rust module has, for `(require "name")`. Names the reader
// wouldn't read back as one identifier are left out, `require-builtin` still reaches them
fn rust_module_source(module: &crate::steel_vm::builtin::BuiltInModule) -> String {
    let mut names = module.names();
    names.retain(|name| {
        !name.is_empty()
            && !name.chars().any(|c| {
                c.is_whitespace()
                    || matches!(
                        c,
                        '(' | ')' | '[' | ']' | '{' | '}' | '"' | '\'' | '`' | ',' | ';' | '|'
                    )
            })
    });
    names.sort();
    let mut source = format!("(require-builtin {:?})\n(provide", module.name().as_ref());
    for name in names {
        source.push(' ');
        source.push_str(&name);
    }
    source.push_str(")\n");
    source
}

// `spec` in `dir`: as written, or with `.scm` when it has no extension. Returns the path and the
// spec as found
fn find_in_dir(dir: &Path, spec: &str) -> Option<(PathBuf, String)> {
    let path = dir.join(spec);
    // A file, so a directory `foo/` beside `foo.scm` doesn't hide it
    if path.is_file() {
        return Some((path, spec.to_string()));
    }
    if Path::new(spec).extension().is_none() {
        let spec = format!("{spec}.scm");
        let path = dir.join(&spec);
        if path.is_file() {
            return Some((path, spec));
        }
    }
    None
}

// Where a require of the string `s` in the module `name` finds the module: the
// stdlib, a module the host registered, a resolver's or a Rust builtin module, else
// a file beside it, in a search directory (`STEEL_SEARCH_PATHS` and
// `add_search_directory`) or the cogs. Also returns
// how a file was found, and the spec as found (with `.scm` when that was added)
#[allow(clippy::too_many_arguments)]
fn resolve_require_spec<'b>(
    name: &Path,
    custom_builtins: &HashMap<String, String>,
    module_resolvers: &Resolvers,
    builtin_modules: &ModuleContainer,
    search_dirs: &'b [PathBuf],
    home: &'b Option<PathBuf>,
    s: &str,
    span: Span,
) -> Result<(PathOrBuiltIn, Option<(Found<'b>, String)>)> {
    // The stdlib, a module registered from Steel source or by a resolver, or a Rust module,
    // which `load_requires` wraps in a Steel one
    if BUILT_INS.iter().any(|x| x.0 == s)
        || custom_builtins.contains_key(s)
        || module_resolvers.exists(s)
        || builtin_modules.get(s).is_some()
    {
        return Ok((PathOrBuiltIn::BuiltIn(s.to_string().into()), None));
    }

    // Everything else is the loader's, when there is one
    if let Some(loader) = &module_resolvers.loader {
        let from = Resolvers::from(name);
        return match loader.resolve(from, s) {
            Some(id) => Ok((PathOrBuiltIn::Path(PathBuf::from(id)), None)),
            None => stop!(Generic => format!(
                "Module not found: {s:?}: no builtin module by that name, and the module loader has none{}",
                from.map_or(String::new(), |x| format!(" for {x:?}"))
            ); span),
        };
    }

    if cfg!(target_family = "wasm") {
        stop!(Generic => "requiring modules is not supported for wasm");
    }

    let mut beside = name.to_path_buf();
    if beside.is_file() {
        beside.pop();
    }

    let found = find_in_dir(&beside, s)
        .map(|(path, spec)| (path, Found::Beside, spec))
        .or_else(|| {
            search_dirs.iter().find_map(|dir| {
                find_in_dir(dir, s).map(|(path, spec)| (path, Found::Search(dir), spec))
            })
        })
        .or_else(|| {
            let home = home.as_ref()?;
            log::info!("Searching STEEL_HOME for {:?}", s);
            find_in_dir(home, s).map(|(path, spec)| (path, Found::Home(home), spec))
        });

    let Some((current, found, spec)) = found else {
        let cogs = home
            .as_ref()
            .map_or(String::new(), |x| format!(", or in {}", x.display()));
        stop!(Generic => format!(
            "Module not found: {s:?}: no builtin module by that name, and no file beside {}, in the search directories{cogs}",
            beside.display()
        ); span)
    };

    Ok((
        PathOrBuiltIn::Path(try_canonicalize(current)),
        Some((found, spec)),
    ))
}

#[derive(Clone)]
#[allow(unused)]
pub(crate) struct CompiledModuleCache {
    cache_dir: Option<Arc<PathBuf>>,
    compiled_modules: crate::HashMap<PathBuf, CompiledModule>,
    // Phase 0 code of modules only required for syntax so far. It runs once the module is
    // required normally
    deferred: crate::HashMap<PathBuf, DeferredCode>,
    // Modules kept on disk (`module_cache`)
    pub(crate) disk: crate::compiler::module_cache::State,
}

// A module's code kept for later. It can nest too deep to drop recursively
#[derive(Clone)]
pub(crate) struct DeferredCode(ExprKind);

impl DeferredCode {
    fn into_inner(mut self) -> ExprKind {
        core::mem::take(&mut self.0)
    }
}

impl Drop for DeferredCode {
    fn drop(&mut self) {
        steel_parser::ast::drop_deep([core::mem::replace(&mut self.0, ExprKind::hole())]);
    }
}

// impl Drop for ModuleManager {
// fn drop(&mut self) {
// self.compiled_modules.cache_modules();
// }
// }

#[allow(unused)]
impl CompiledModuleCache {
    fn cache_module(&mut self, key: &PathBuf, module: &CompiledModule) {
        if let Some(cache_dir) = &self.cache_dir {
            let key = Self::create_key(&cache_dir, key);

            if key.exists() {
                return;
            }

            let encoded = crate::values::serde::bincode_to_vec(&module).unwrap();
            log::info!("Writing to key: {:?}", key);
            let parent = key.parent().unwrap();
            if !parent.exists() {
                std::fs::create_dir_all(parent).unwrap();
            }
            if !key.exists() {
                std::fs::write(key, encoded).unwrap();
            }
        }
    }

    pub fn create_key(cache_dir: &PathBuf, key: &PathBuf) -> PathBuf {
        if key.exists() {
            let parts: PathBuf = key.components().skip(1).collect();
            cache_dir.join(parts)
        } else {
            cache_dir.join(key)
        }
    }

    pub fn get_cached(&mut self, path: &PathBuf, sources: &mut Sources) -> Option<&CompiledModule> {
        self.read_cached_module(path, sources)?;
        self.compiled_modules.get(path)
    }

    pub fn get_cached_mut(
        &mut self,
        path: &PathBuf,
        sources: &mut Sources,
    ) -> Option<&mut CompiledModule> {
        self.read_cached_module(path, sources)?;
        self.compiled_modules.get_mut(path)
    }

    // Note: Some modules simply cannot be cached.
    // If there are modules where we need the side effects of compilation, i.e.
    // anything to do with the kernel, we should designate that some side
    // effect too place and make sure to not include those in the cache.
    fn read_cached_module(&mut self, path: &PathBuf, sources: &mut Sources) -> Option<()> {
        // Load the module in the background from the cache
        steel_parser::process_state! {
            #[state(Cache, local)]
            static BACKGROUND_DESERIALIZING: Lazy<(
                Mutex<HashMap<PathBuf, Option<CompiledModule>>>,
                Sender<PathBuf>,
            )> = Lazy::new(|| {
                let (sender, receiver) = crossbeam_channel::unbounded();

                std::thread::spawn(move || {
                    for key in receiver {
                        log::info!("Background thread received: {:?}", key);
                        let guard = BACKGROUND_DESERIALIZING.0.lock();
                        if !guard.contains_key(&key) {
                            drop(guard);
                            if let Ok(contents) = std::fs::read(&key) {
                                let value: bincode::Result<CompiledModule> =
                                    bincode::deserialize(&contents);
                                match value {
                                    Ok(mut value) => {
                                        value.emitted = false;
                                        value.cached_prefix =
                                            path_to_prefix_name(value.name.to_path_buf()).into();

                                        log::info!(
                                            "Successfully read cached module in background -> {:?}",
                                            key
                                        );

                                        BACKGROUND_DESERIALIZING.0.lock().insert(key, Some(value));
                                    }
                                    Err(e) => {
                                        log::info!("Error: {:?}", e);
                                    }
                                }
                            }
                        }
                    }

                    log::info!("Thread finished");
                });

                (Mutex::new(HashMap::new()), sender)
            });
        }

        fn drain_module(key: &PathBuf) -> Option<CompiledModule> {
            BACKGROUND_DESERIALIZING
                .0
                .lock()
                .get_mut(key)
                .and_then(|x| x.take())
        }

        fn enqueue_module(key: PathBuf) {
            BACKGROUND_DESERIALIZING.1.send(key).unwrap();
        }

        let now = crate::time::Instant::now();

        if let Some(cache_dir) = &self.cache_dir {
            let key = Self::create_key(cache_dir, path);

            if let Some(value) = drain_module(&key) {
                self.compiled_modules.insert(path.to_owned(), value);
                return Some(());
            }

            // Check the cache first, otherwise
            // kick off loading the background values:

            let contents = std::fs::read(&key).ok()?;
            let mut value: CompiledModule = bincode::deserialize(&contents).unwrap();

            value.emitted = false;
            value.cached_prefix = path_to_prefix_name(value.name.to_path_buf()).into();

            for downstream in value
                .downstream
                .iter()
                .chain(value.downstream_builtins.iter())
            {
                enqueue_module(Self::create_key(&cache_dir, downstream));
            }

            log::info!("Downstream: {:?}", value.downstream);
            log::info!("Downstream builtins: {:?}", value.downstream_builtins);

            self.compiled_modules.insert(path.to_owned(), value);

            log::info!(
                "Successfully read cached module: {:?} - {:?}",
                path,
                now.elapsed()
            );

            Some(())
        } else {
            None
        }
    }

    #[cfg(not(target_family = "wasm"))]
    pub fn new(compiled_modules: crate::HashMap<PathBuf, CompiledModule>) -> Self {
        // No steel home (Hermit, or a home directory that doesn't exist):
        // run without the on-disk cache
        let cache_dir = steel_home().map(|home| {
            let cache_dir = Arc::new(PathBuf::from(home).join("cached-modules"));

            if !cache_dir.exists() {
                std::fs::create_dir(cache_dir.as_path()).ok();
            }

            cache_dir
        });

        Self {
            cache_dir,
            compiled_modules,
            deferred: crate::HashMap::default(),
            disk: Default::default(),
        }
    }

    #[cfg(target_family = "wasm")]
    pub fn new(compiled_modules: crate::HashMap<PathBuf, CompiledModule>) -> Self {
        Self {
            cache_dir: None,
            compiled_modules,
            deferred: crate::HashMap::default(),
            disk: Default::default(),
        }
    }

    pub fn get(&mut self, key: &PathBuf, sources: &mut Sources) -> Option<&CompiledModule> {
        // if !self.compiled_modules.contains_key(key) {
        //     return self.get_cached(key, sources);
        // }

        self.compiled_modules.get(key)
    }

    pub fn cached_mut(
        &mut self,
        key: &PathBuf,
        sources: &mut Sources,
    ) -> Option<&mut CompiledModule> {
        if !self.compiled_modules.contains_key(key) {
            return self.get_cached_mut(key, sources);
        }

        self.compiled_modules.get_mut(key)
    }
}

// impl core::ops::Deref for CompiledModuleCache {
//     type Target = crate::HashMap<PathBuf, CompiledModule>;

//     fn deref(&self) -> &Self::Target {
//         &self.compiled_modules
//     }
// }

// impl core::ops::DerefMut for CompiledModuleCache {
//     fn deref_mut(&mut self) -> &mut Self::Target {
//         &mut self.compiled_modules
//     }
// }

// Emits the phase 0 code a module kept while it was only required for syntax, after the code
// of the modules it requires
fn emit_deferred(cache: &mut CompiledModuleCache, path: &PathBuf, new_exprs: &mut Vec<ExprKind>) {
    if let Some(expr) = cache.deferred.remove(path) {
        let requires = cache
            .compiled_modules
            .get(path)
            .map(|module| {
                module
                    .downstream_builtins
                    .iter()
                    .chain(&module.downstream)
                    .cloned()
                    .collect::<Vec<_>>()
            })
            .unwrap_or_default();

        for required in &requires {
            emit_deferred(cache, required, new_exprs);
        }

        new_exprs.push(expr.into_inner());
    }
}

struct ModuleBuilder<'a> {
    name: PathBuf,
    main: bool,
    // Only required for syntax, so its phase 0 code waits until something requires it
    for_syntax_only: bool,
    // compile_module ran, so the module is cached and emitted already
    compiled_module: bool,
    late_exprs: Vec<ExprKind>,
    source_ast: Vec<ExprKind>,
    local_macros: FxHashSet<InternedString>,
    macro_map: Arc<FxHashMap<InternedString, SteelMacro>>,
    // TODO: Change the requires / requires_for_syntax to just be a require enum?
    require_objects: Vec<RequireObject>,

    provides: Vec<ExprKind>,
    provides_for_syntax: Vec<ExprKind>,
    compiled_modules: &'a mut CompiledModuleCache,
    visited: &'a mut FxHashSet<PathBuf>,
    file_metadata: &'a mut crate::HashMap<PathBuf, SystemTime>,
    sources: &'a mut Sources,
    kernel: &'a mut Option<Kernel>,
    builtin_modules: ModuleContainer,
    global_macro_map: &'a FxHashMap<InternedString, SteelMacro>,
    custom_builtins: &'a HashMap<String, String>,
    search_dirs: &'a [PathBuf],
    module_resolvers: &'a Resolvers,
    prelude_string: &'a str,
    origins: &'a mut ModuleOrigins,
}

// How many rounds the two kinds of macros can take turns expanding a form. Each level of a
// syntax-rules macro expanding to a procedural one takes a round.
const MAX_EXPANSION_ROUNDS: usize = 4096;

// The names a program's top level defines, before its defines are parsed
fn defined_names(expr: &ExprKind, names: &mut FxHashSet<InternedString>) {
    match expr {
        ExprKind::Define(d) => names.extend(d.name.atom_identifier()),
        ExprKind::Begin(b) => b.exprs.iter().for_each(|x| defined_names(x, names)),
        ExprKind::List(l) if crate::parser::expand_visitor::is_define(l) => {
            let name = l
                .get(1)
                .and_then(steel_parser::ast::CoreForm::define_target);
            names.extend(name.and_then(ExprKind::atom_identifier));
        }
        ExprKind::List(l) if l.first_ident() == Some(&*BEGIN) => {
            l.args.iter().skip(1).for_each(|x| defined_names(x, names))
        }
        _ => {}
    }
}

// Whether this is what a require-builtin expands to. A module can redefine the names it imports
fn is_builtin_import(form: &ExprKind) -> bool {
    fn imports(form: &ExprKind) -> bool {
        let value = match form {
            ExprKind::Define(d) => &d.body,
            ExprKind::List(l)
                if l.first_ident()
                    .is_some_and(|x| matches!(x.resolve(), "define" | "#%define"))
                    && l.len() == 3 =>
            {
                &l.args[2]
            }
            _ => return false,
        };
        value
            .list()
            .and_then(|x| x.first_ident())
            .is_some_and(|x| x.resolve() == "%module-get%")
    }

    match form {
        ExprKind::Begin(b) => b.exprs.iter().any(imports),
        ExprKind::List(l) if crate::parser::expand_visitor::is_begin(l) => {
            l.args[1..].iter().any(imports)
        }
        form => imports(form),
    }
}

// The name of a define-syntax, as written
fn define_syntax_name(form: &ExprKind) -> Option<&SyntaxObject> {
    match form {
        ExprKind::Macro(m) => m.name.atom_syntax_object(),
        ExprKind::List(l) if l.is_define_syntax() => match l.get(1)? {
            ExprKind::List(header) => header.first()?.atom_syntax_object(),
            name => name.atom_syntax_object(),
        },
        _ => None,
    }
}

// Spans of the macro names a form defines, keyed by the names as written
fn defined_name_spans(form: &ExprKind, spans: &mut FxHashMap<InternedString, Span>) {
    match form {
        ExprKind::Begin(b) => b.exprs.iter().for_each(|x| defined_name_spans(x, spans)),
        ExprKind::List(l) if crate::parser::expand_visitor::is_begin(l) => l.args[1..]
            .iter()
            .for_each(|x| defined_name_spans(x, spans)),
        form => {
            if let Some(syn) = define_syntax_name(form) {
                if let Datum::Identifier(name) = syn.ty {
                    spans.insert(name, syn.span);
                }
            }
        }
    }
}

// A begin written by a macro can define each macro only once, like a body
fn check_begin_definitions(forms: &[ExprKind]) -> Result<()> {
    let mut seen = FxHashSet::default();

    for syn in forms.iter().filter_map(define_syntax_name) {
        if let Datum::Identifier(name) = syn.ty {
            if !seen.insert(name) {
                stop!(BadSyntax => format!("define-syntax: duplicate binding name: {name}"); syn.span);
            }
        }
    }

    Ok(())
}

// Takes the forms out of a non-empty begin. Macros a template defines in it are renamed for
// the begin first, as they would be inside it.
pub(crate) fn begin_forms(expr: &mut ExprKind) -> Option<Vec<ExprKind>> {
    let mut forms: Vec<ExprKind> = match expr {
        ExprKind::Begin(b) if !b.exprs.is_empty() => core::mem::take(&mut b.exprs),
        ExprKind::List(l) if crate::parser::expand_visitor::is_begin(l) && l.args.len() > 1 => {
            l.args.drain(1..).collect()
        }
        _ => return None,
    };

    crate::parser::expand_visitor::rename_template_macros(&mut forms, true);
    if forms.iter().any(crate::parser::kernel::has_phase1) {
        crate::parser::expand_visitor::rename_template_definitions(&mut forms);
        lift_phase1_requires(&mut forms);
    }
    Some(forms)
}

// A written procedural define-syntax spliced out of a begin gets the same head as one written at
// the top level
fn as_written_top_level(form: &mut ExprKind) {
    if let ExprKind::List(l) = form {
        let head = l.first().and_then(ExprKind::atom_syntax_object);
        if head.is_some_and(|x| steel_parser::ast::CoreForm::DefineSyntax.is(&x.ty))
            && crate::parser::expand_visitor::procedural_macro_name(l).is_some()
        {
            let span = head.map(|x| x.span).unwrap_or_default();
            l.args[0] = ExprKind::Atom(Atom::new(SyntaxObject::new(
                Datum::Identifier(*steel_parser::ast::DEFINE_SYNTAX),
                span,
            )));
        }
    }
}

// Splices begins into the module's forms, like a Racket module body
fn splice_begins(forms: Vec<ExprKind>) -> Vec<ExprKind> {
    let mut spliced = Vec::with_capacity(forms.len());

    fn splice(mut form: ExprKind, out: &mut Vec<ExprKind>) {
        match begin_forms(&mut form) {
            Some(forms) => forms.into_iter().for_each(|x| splice(x, out)),
            None => out.push(form),
        }
    }

    forms.into_iter().for_each(|x| splice(x, &mut spliced));
    spliced
}

// Whether a form defines a macro, as written or as a begin of such forms
fn defines_macros(expr: &ExprKind) -> bool {
    let mut names = FxHashSet::default();
    crate::parser::expand_visitor::defined_macro_names(expr, &mut names);

    if !names.is_empty() {
        return true;
    }

    // Also a procedural one with definitions in its transformer
    let written = expr.list().and_then(|l| l.first()).is_some_and(|head| {
        head.atom_syntax_object()
            .is_some_and(|x| steel_parser::ast::CoreForm::DefineSyntax.is(&x.ty))
            || head.atom_identifier().is_some_and(|x| {
                matches!(
                    x.resolve(),
                    "define-syntax" | "define-syntax-rule" | "defmacro"
                )
            })
    });

    if written {
        return true;
    }

    match expr {
        ExprKind::Begin(b) => b.exprs.iter().any(defines_macros),
        ExprKind::List(l) if crate::parser::expand_visitor::is_begin(l) => {
            l.args[1..].iter().any(defines_macros)
        }
        _ => false,
    }
}

// Turns macro definitions in a procedural macro's output back into lists, the way the kernel
// expander leaves them for the syntax-rules expansion that follows
fn macros_as_lists(expr: &mut ExprKind) {
    fn as_list(expr: &mut ExprKind) {
        if let ExprKind::Macro(_) = expr {
            let ExprKind::Macro(m) = core::mem::replace(expr, ExprKind::empty()) else {
                unreachable!()
            };
            *expr = ExprKind::List(crate::parser::tryfrom_visitor::macro_as_list(*m));
        }
    }

    struct AsLists;

    impl VisitorMutRefUnit for AsLists {
        fn visit_list(&mut self, l: &mut List) {
            for arg in l.args.iter_mut() {
                as_list(arg);
                self.visit(arg);
            }
        }

        fn visit_begin(&mut self, b: &mut Begin) {
            for expr in b.exprs.iter_mut() {
                as_list(expr);
                self.visit(expr);
            }
        }
    }

    as_list(expr);
    AsLists.visit(expr);
}

// Expands a form's head until it's a core form, to tell whether it defines a macro. Like in a
// Racket module, every form's head is expanded, in order, before any of their bodies.
fn expand_head(
    expr: &mut ExprKind,
    expander: &mut ExpanderMany,
    environment: &str,
    globals: GlobalMap,
) -> Result<()> {
    // Where the form is written, for the macros defined before it
    let form = match expr {
        ExprKind::List(l) => l.location,
        _ => crate::parser::span_visitor::get_span(expr),
    };
    for _ in 0..MAX_EXPANSION_ROUNDS {
        let next = match expr {
            // A begin's forms are the module's forms
            ExprKind::Begin(b) => {
                for form in b.exprs.iter_mut() {
                    expand_head(form, expander, environment, globals)?;
                }
                return Ok(());
            }
            ExprKind::List(l) if crate::parser::expand_visitor::is_begin(l) => {
                for form in l.args[1..].iter_mut() {
                    expand_head(form, expander, environment, globals)?;
                }
                return Ok(());
            }
            // A macro definition is already a core form
            ExprKind::List(l)
                if l.is_define_syntax() || defines_macros(&ExprKind::List(l.clone())) =>
            {
                return Ok(());
            }
            ExprKind::List(l) => {
                let Some(head) = l.first_ident().copied() else {
                    return Ok(());
                };

                // A core form isn't a macro use, a plain `define` included, unless a macro
                // defined before the form replaces it
                if steel_parser::ast::CoreForm::named_head(head, l).is_some()
                    && !l
                        .first()
                        .and_then(ExprKind::atom_syntax_object)
                        .is_some_and(|x| expander.replaces_core(x, Some(form)))
                {
                    return Ok(());
                }

                // A head the prelude or a required module wrote is left to the full expansion
                if l.first()
                    .and_then(ExprKind::atom_syntax_object)
                    .is_some_and(|x| {
                        crate::parser::expand_visitor::is_foreign(&x.scopes)
                            || x.scopes.contains(steel_parser::scopes::Scope::prelude())
                    })
                {
                    return Ok(());
                }

                let span = l
                    .first()
                    .and_then(ExprKind::atom_syntax_object)
                    .map(|x| x.span)
                    .unwrap_or_default();

                // Look for a required module's syntax-rules macro first, then the module's own
                let required = expander
                    .overlays
                    .iter()
                    .position(|x| x.map.in_scope_macros.contains_key(&head));
                let rules = match required {
                    Some(index) => expander.overlays[index].map.in_scope_macros.get(&head),
                    None => expander.map.get(&head),
                };

                if let Some(m) = rules {
                    let list = core::mem::replace(l, List::new(ThinVec::new()));
                    let (expanded, introduction) =
                        m.expand_marked(list, span, &Default::default(), globals)?;

                    if let Some(index) = required {
                        crate::parser::expand_visitor::record_foreign(introduction);
                        expander.overlays[index].changed = true;
                    }

                    Some(expanded)
                } else if let Some(kernel) =
                    expander.kernel.as_mut().and_then(|x| x.map.as_deref_mut())
                {
                    // A procedural macro: a required module's, expanded where it's defined, or
                    // the module's own
                    let provided = expander
                        .overlays
                        .iter()
                        .position(|x| x.map.provided_kernel_macros.contains_key(&head));

                    if let Some(index) = provided {
                        let required = &mut expander.overlays[index].map;
                        let name = required.provided_kernel_macros[&head];
                        let list = core::mem::replace(l, List::new(ThinVec::new()));
                        let mut expanded = kernel.expand_syntax_object(
                            &name,
                            ExprKind::List(list),
                            &required.module_name,
                            Some(&mut required.name_mangler),
                        )?;
                        macros_as_lists(&mut expanded);
                        Some(expanded)
                    } else if kernel.contains_syntax_object_macro(&head, Some(environment)) {
                        let list = core::mem::replace(l, List::new(ThinVec::new()));
                        let mut expanded = kernel.expand_syntax_object(
                            &head,
                            ExprKind::List(list),
                            environment,
                            None,
                        )?;
                        macros_as_lists(&mut expanded);
                        Some(expanded)
                    } else {
                        None
                    }
                } else {
                    None
                }
            }
            _ => None,
        };

        match next {
            Some(expanded) => *expr = expanded,
            None => return Ok(()),
        }
    }

    Ok(())
}

// The names a module provides
fn provided_list(module: &CompiledModule) -> Vec<InternedString> {
    let mut seen = FxHashSet::default();
    module
        .provides
        .iter()
        .filter_map(ExprKind::list)
        .flat_map(|provide| provide.args.iter().skip(1))
        .filter_map(|provide| {
            provide
                .atom_identifier()
                .or_else(|| provide.list().and_then(|x| x.second_ident()))
                .copied()
        })
        .chain(module.provides_for_syntax.iter().copied())
        .chain(module.reexports.iter().map(|x| x.provided))
        .filter(|x| seen.insert(*x))
        .collect()
}

fn is_prelude(module: &CompiledModule) -> bool {
    PRELUDE_MODULES.contains(&module.name.to_str().unwrap_or_default())
}

// The variables a module's requires import, other than the prelude's
fn imported_values(
    compiled_modules: &CompiledModuleCache,
    kernel: Option<&Kernel>,
    requires: &[RequireObject],
) -> FxHashSet<InternedString> {
    requires
        .iter()
        .filter(|x| !x.for_syntax)
        .filter_map(|x| {
            let module = compiled_modules
                .compiled_modules
                .get(x.path.get_path().as_ref())?;
            Some(imported_variables(kernel, x, module)).filter(|_| !is_prelude(module))
        })
        .flatten()
        .collect()
}

fn provided_names(module: &CompiledModule) -> FxHashSet<InternedString> {
    module
        .provides
        .iter()
        .filter_map(ExprKind::list)
        .flat_map(|x| x.args.iter().skip(1))
        .filter_map(ExprKind::atom_identifier)
        .chain(module.provides_for_syntax.iter())
        .copied()
        .collect()
}

// The module's own macros can make begin-for-syntax forms, which have to be found before
// its transformers are loaded. Only the uses that make one are expanded this early.
fn expand_phase1_forms(
    ast: &mut [ExprKind],
    own: &FxHashMap<InternedString, SteelMacro>,
    language: &FxHashMap<InternedString, SteelMacro>,
) -> Result<()> {
    // Finds templates that mention `begin-for-syntax`
    struct NamesBeginForSyntax(bool);

    impl<'a> crate::compiler::passes::VisitorMutUnitRef<'a> for NamesBeginForSyntax {
        fn visit_atom(&mut self, a: &'a Atom) {
            self.0 |= a
                .ident()
                .is_some_and(|x| *x == *crate::compiler::program::BEGIN_FOR_SYNTAX);
        }
    }

    fn writes_phase1(m: &SteelMacro) -> bool {
        m.cases.iter().any(|case| {
            let mut names = NamesBeginForSyntax(false);
            crate::compiler::passes::VisitorMutUnitRef::visit(&mut names, &case.body);
            names.0
        })
    }

    fn heads(expr: &ExprKind, out: &mut Vec<InternedString>) {
        match expr {
            ExprKind::Begin(b) => b.exprs.iter().for_each(|x| heads(x, out)),
            ExprKind::List(l) if crate::parser::expand_visitor::is_begin(l) => {
                l.args[1..].iter().for_each(|x| heads(x, out))
            }
            ExprKind::List(l) => out.extend(l.first_ident().copied()),
            _ => {}
        }
    }

    let globals = collect_globals(ast);

    // The macros whose templates can write phase 1 code: the module's own, and the language's
    // it uses at its top level, like `define-for-syntax`, where it doesn't bind the name itself
    let mut makes_phase1: FxHashSet<InternedString> = own
        .iter()
        .filter(|(_, m)| writes_phase1(m))
        .map(|(name, _)| *name)
        .collect();

    let mut used = Vec::new();
    ast.iter().for_each(|x| heads(x, &mut used));
    let from_language: Vec<(InternedString, &SteelMacro)> = used
        .into_iter()
        .filter(|name| !own.contains_key(name) && !globals.contains(name))
        .filter_map(|name| Some((name, language.get(&name)?)))
        .filter(|(_, m)| writes_phase1(m))
        .collect();

    if makes_phase1.is_empty() && from_language.is_empty() {
        return Ok(());
    }

    let mut combined;
    let macro_map = if from_language.is_empty() {
        own
    } else {
        combined = own.clone();
        for (name, m) in from_language {
            makes_phase1.insert(name);
            combined.insert(name, m.clone());
        }
        &combined
    };

    // A use of one of those macros, or a begin containing one
    fn uses_macro(expr: &ExprKind, makes_phase1: &FxHashSet<InternedString>) -> bool {
        match expr {
            ExprKind::Begin(b) => b.exprs.iter().any(|x| uses_macro(x, makes_phase1)),
            ExprKind::List(l) if crate::parser::expand_visitor::is_begin(l) => {
                l.args[1..].iter().any(|x| uses_macro(x, makes_phase1))
            }
            ExprKind::List(l) => l
                .first_ident()
                .is_some_and(|name| makes_phase1.contains(name)),
            _ => false,
        }
    }

    for expr in ast.iter_mut() {
        if uses_macro(expr, &makes_phase1) {
            let mut expanded = expr.clone();
            expand(&mut expanded, macro_map, GlobalMap::Set(&globals))?;

            if crate::parser::kernel::has_phase1(&expanded) {
                *expr = expanded;
            }
        }
    }

    Ok(())
}

// The top-level definitions of names spelled like core forms, with where each form is
pub(crate) fn core_spelled_definitions(ast: &[ExprKind]) -> Vec<(InternedString, Span)> {
    ast.iter()
        .flat_map(|form| {
            let at = crate::parser::span_visitor::get_span(form);
            collect_globals(core::slice::from_ref(form))
                .into_iter()
                .filter(|name| steel_parser::ast::CoreForm::is_core_spelling(*name))
                .map(move |name| (name, at))
        })
        .collect()
}

fn procedural_for_syntax(
    kernel: &Kernel,
    module: &CompiledModule,
    require_object: &RequireObject,
) -> FxHashMap<InternedString, (String, InternedString)> {
    let environment = module.name.to_str().unwrap_or_default().to_owned();

    provided_kernel_macros(Some(kernel), module, require_object)
        .into_iter()
        .map(|(local, name)| (local, (environment.clone(), name)))
        .collect()
}

// The procedural macros a module provides to a require, keyed by the names they're required as
fn provided_kernel_macros(
    kernel: Option<&Kernel>,
    module: &CompiledModule,
    require_object: &RequireObject,
) -> FxHashMap<InternedString, InternedString> {
    let Some(defined) =
        kernel.and_then(|kernel| kernel.exported_defmacros(module.name.to_str().unwrap()))
    else {
        return FxHashMap::default();
    };

    let provided: FxHashSet<InternedString> = module
        .provides
        .iter()
        .filter_map(ExprKind::list)
        .flat_map(|x| x.args.iter().skip(1))
        .filter_map(ExprKind::atom_identifier)
        .chain(module.provides_for_syntax.iter())
        .filter(|name| defined.contains(*name))
        .copied()
        .collect();

    as_required(&provided, require_object)
}

// The `begin-for-syntax` bindings a module provides to a require
fn provided_phase1_bindings(
    kernel: Option<&Kernel>,
    module: &CompiledModule,
    require_object: &RequireObject,
) -> Vec<Phase1Import> {
    let Some(kernel) = kernel else {
        return Vec::new();
    };

    let environment = module.name.to_str().unwrap();

    let provided: FxHashSet<InternedString> = module
        .provides_for_syntax
        .iter()
        .filter(|name| kernel.defines_for_syntax(environment, name))
        .copied()
        .collect();

    as_required(&provided, require_object)
        .into_iter()
        .map(|(local, name)| Phase1Import::for_syntax_binding(local, environment, name))
        .collect()
}

// The prelude and Steel's builtin modules have a single phase 1 instance, shared by all
// transformer code
fn shared_at_phase1(module: &Path) -> bool {
    let name = module.to_str().unwrap_or_default();
    PRELUDE_MODULES.contains(&name) || BUILT_INS.iter().any(|x| x.0 == name)
}

struct CollectIdentifiers(FxHashSet<InternedString>);

impl VisitorMutRefUnit for CollectIdentifiers {
    fn visit_atom(&mut self, a: &mut Atom) {
        if let Some(name) = a.syn.ty.identifier() {
            self.0.insert(*name);
        }
    }
}

struct CollectDefinitions(FxHashSet<InternedString>);

impl VisitorMutRefUnit for CollectDefinitions {
    fn visit_define(&mut self, define: &mut Define) {
        if let Some(name) = define.name.atom_identifier() {
            self.0.insert(*name);
        }
    }
}

// A module instantiated for syntax
struct ForSyntaxInstance {
    imports: Vec<Phase1Import>,
    // The code of the module and the modules it requires, under their own names
    code: Vec<ExprKind>,
    // New names the instance gave those modules, where it needed to
    renames: Vec<(String, String)>,
    // The prefixes of the modules in `code`
    prefixes: Vec<String>,
}

// Instantiates the module of a `for-syntax` require in the kernel, along with the modules it
// requires, and returns the bindings it provides to transformer code. With `rename`, the
// instance gives those modules names of its own. Without it, it uses the modules' own names,
// which is fine when compiling a module, since other modules get their own instances.
// `instantiated` holds the modules this compile already has instances of.
fn instantiate_for_syntax(
    kernel: &mut Kernel,
    modules: &crate::HashMap<PathBuf, CompiledModule>,
    global_macro_map: &FxHashMap<InternedString, SteelMacro>,
    host_modules: &ModuleContainer,
    require_object: &RequireObject,
    rename: bool,
    macros: &FxHashMap<InternedString, SteelMacro>,
    instantiated: &mut FxHashMap<PathBuf, String>,
) -> Result<ForSyntaxInstance> {
    if kernel.share_host_modules {
        for module in host_modules.inner().values() {
            kernel.share_module(module);
        }
    }

    fn dependencies_first(
        path: PathBuf,
        modules: &crate::HashMap<PathBuf, CompiledModule>,
        order: &mut Vec<PathBuf>,
    ) {
        if order.contains(&path) {
            return;
        }

        // A builtin module's code uses the prelude without requiring it
        let name = path.to_str().unwrap_or_default();

        if BUILT_INS.iter().any(|x| x.0 == name) && !PRELUDE_MODULES.contains(&name) {
            for prelude in PRELUDE_MODULES {
                dependencies_first(PathBuf::from(*prelude), modules, order);
            }
        }

        if let Some(module) = modules.get(&path) {
            for required in module.require_objects.iter().filter(|x| !x.for_syntax) {
                dependencies_first(required.path.get_path().into_owned(), modules, order);
            }
        }

        order.push(path);
    }

    let path = require_object.path.get_path().into_owned();

    let mut order = Vec::new();
    dependencies_first(path.clone(), modules, &mut order);

    let instance = PHASE1_INSTANCES.fetch_add(1, core::sync::atomic::Ordering::Relaxed);

    // The module being compiled gets one instance of each module, no matter which of its
    // requires reach it
    let fresh: Vec<PathBuf> = order
        .iter()
        .filter(|x| !shared_at_phase1(x) && !instantiated.contains_key(*x))
        .cloned()
        .collect();

    for path in &fresh {
        if let Some(module) = modules.get(path) {
            let prefix = module.prefix().to_string();
            let renamed = if rename {
                prefix.replacen(
                    MANGLER_SEPARATOR,
                    &format!("#phase1-{instance}{MANGLER_SEPARATOR}"),
                    1,
                )
            } else {
                prefix
            };
            instantiated.insert(path.clone(), renamed);
        }
    }

    let prefixes: Vec<(String, String)> = order
        .iter()
        .filter(|x| rename && !shared_at_phase1(x))
        .filter_map(|x| {
            Some((
                modules.get(x)?.prefix().to_string(),
                instantiated.get(x)?.clone(),
            ))
        })
        .collect();

    let own_prefixes: Vec<String> = fresh
        .iter()
        .filter_map(|x| modules.get(x))
        .map(|module| module.prefix().to_string())
        .collect();

    let mut code = Vec::new();
    let mut own_code = Vec::new();
    let mut shared = Vec::new();
    let mut after_prelude = None;

    for module_path in &order {
        let Some(module) = modules.get(module_path) else {
            continue;
        };

        let is_shared = shared_at_phase1(module_path);

        if !is_shared && !fresh.contains(module_path) {
            continue;
        }

        if is_shared
            && (shared.contains(module_path)
                || kernel.has_shared_instance(
                    module_path,
                    &format!("{MODULE_PREFIX}{}", module.prefix()),
                ))
        {
            continue;
        }

        let mut expr = module
            .clone()
            .to_top_level_module(modules, global_macro_map)?;

        if !PRELUDE_MODULES.contains(&module_path.to_str().unwrap_or_default()) {
            after_prelude.get_or_insert(code.len());
        }

        if is_shared {
            shared.push(module_path.clone());
        } else {
            own_code.push(expr.clone());

            RenameInstance {
                prefixes: &prefixes,
            }
            .visit(&mut expr);
        }

        code.push(expr);
    }

    // A builtin module's code refers to the prelude's provides as globals, which a program's
    // prelude defines, so define them for transformer code too
    let mut prelude = Vec::new();

    for name in PRELUDE_MODULES {
        let Some(module) = modules.get(&PathBuf::from(*name)) else {
            continue;
        };

        let table = format!("{MODULE_PREFIX}{}", module.prefix());

        if !shared.contains(&module.name) && !kernel.defines(&table) {
            continue;
        }

        for provided in provided_names(module) {
            if module.macro_map.contains_key(&provided) || kernel.defines(provided.resolve()) {
                continue;
            }

            prelude.push(ExprKind::List(List::new(thin_vec![
                ExprKind::ident("#%define"),
                ExprKind::atom(provided),
                ExprKind::List(List::new(thin_vec![
                    ExprKind::ident("%proto-hash-get%"),
                    ExprKind::ident(&table),
                    ExprKind::Quote(Box::new(Quote::new(
                        ExprKind::atom(provided),
                        SyntaxObject::default(Datum::Quote),
                    ))),
                ])),
            ])));
        }
    }

    let at = after_prelude.unwrap_or(code.len());
    code.splice(at..at, prelude);

    // The compiler drops globals that nothing refers to, and some of them are only referred to
    // by the macros' templates
    let mut templates = CollectIdentifiers(FxHashSet::default());

    for m in macros.values() {
        for expr in m.clone().exprs_mut() {
            templates.visit(expr);
        }
    }

    let mut defined = CollectDefinitions(FxHashSet::default());

    for expr in code.iter_mut() {
        defined.visit(expr);
    }

    let mut kept = thin_vec![ExprKind::ident("list")];
    let mut own_kept = thin_vec![ExprKind::ident("list")];

    for name in templates.0 {
        let renamed: InternedString = prefixes
            .iter()
            .find(|(from, _)| name.resolve().contains(from.as_str()))
            .map(|(from, to)| name.resolve().replacen(from.as_str(), to, 1).into())
            .unwrap_or(name);

        if defined.0.contains(&renamed) {
            kept.push(ExprKind::atom(renamed));
            own_kept.push(ExprKind::atom(name));
        }
    }

    // A procedural macro's expansion can name any of its module's globals, the ones it
    // imports included, as `match` writes out `map`
    for module_path in &order {
        let Some(module) = modules.get(module_path) else {
            continue;
        };
        if !module_path
            .to_str()
            .is_some_and(|name| kernel.has_procedural_macros(name))
        {
            continue;
        }
        let own = module.prefix();
        let own = own.as_str();
        let prefix = instantiated.get(module_path).map_or(own, |x| x.as_str());
        for name in defined.0.iter().filter(|x| x.resolve().starts_with(prefix)) {
            kept.push(ExprKind::atom(*name));
            own_kept.push(ExprKind::atom(name.resolve().replacen(prefix, own, 1)));
        }
    }

    code.push(ExprKind::List(List::new(kept)));
    own_code.push(ExprKind::List(List::new(own_kept)));

    kernel.instantiate(code, shared).map_err(|mut err| {
        err.prepend_message(&format!(
            "instantiating {} for syntax: ",
            path.to_str().unwrap_or_default()
        ));
        err
    })?;

    let Some(module) = modules.get(&path) else {
        return Ok(ForSyntaxInstance {
            imports: Vec::new(),
            code: own_code,
            renames: prefixes,
            prefixes: own_prefixes,
        });
    };

    let table = prefixes
        .iter()
        .find(|(from, _)| *from == module.prefix().as_str())
        .map(|(_, to)| format!("{MODULE_PREFIX}{to}"))
        .unwrap_or_else(|| format!("{MODULE_PREFIX}{}", module.prefix()));

    let provided: FxHashSet<InternedString> = module
        .provides
        .iter()
        .filter_map(ExprKind::list)
        .flat_map(|x| x.args.iter().skip(1))
        .filter_map(|x| match x {
            ExprKind::List(l) => l.second_ident(),
            x => x.atom_identifier(),
        })
        .filter(|name| !module.macro_map.contains_key(*name))
        .copied()
        .collect();

    Ok(ForSyntaxInstance {
        imports: as_required(&provided, require_object)
            .into_iter()
            .map(|(local, name)| Phase1Import::provided(local, &table, name))
            .collect(),
        code: own_code,
        renames: prefixes,
        prefixes: own_prefixes,
    })
}

// Names a module provides, keyed by the names a require gives them
fn as_required(
    provided: &FxHashSet<InternedString>,
    require_object: &RequireObject,
) -> FxHashMap<InternedString, InternedString> {
    let required: FxHashMap<InternedString, InternedString> =
        if require_object.idents_to_import.is_empty() {
            provided.iter().map(|name| (*name, *name)).collect()
        } else {
            require_object
                .idents_to_import
                .iter()
                .filter_map(|maybe| match maybe {
                    MaybeRenamed::Normal(n) => n.atom_identifier().map(|name| (*name, *name)),
                    MaybeRenamed::Renamed(from, to) => {
                        Some((*to.atom_identifier()?, *from.atom_identifier()?))
                    }
                })
                .filter(|(_, name)| provided.contains(name))
                .collect()
        };

    match &require_object.prefix {
        Some(prefix) => required
            .into_iter()
            .map(|(local, name)| ((prefix.clone() + local.resolve()).into(), name))
            .collect(),
        None => required,
    }
}

#[derive(Debug)]
pub struct RequiredModuleMacros {
    pub module_key: PathBuf,
    pub module_name: String,
    pub module_macros: Arc<FxHashMap<InternedString, SteelMacro>>,
    pub in_scope_macros: FxHashMap<InternedString, SteelMacro>,
    pub name_mangler: NameMangler,
    // The procedural macros the module provides, keyed by the names they're required as
    pub provided_kernel_macros: FxHashMap<InternedString, InternedString>,
    // A plain require of the prelude, which the module's other requires shadow
    pub language: bool,
}

// What a module's provide specs' transformers can ask: only about provide specs, which the
// expander answers itself, and phase 1 values
struct ProvideAnswerer<'a> {
    module: &'a str,
}

impl spec_requests::SpecAnswerer for ProvideAnswerer<'_> {
    fn imports(&mut self, _: &mut Kernel, specs: &[ExprKind]) -> Result<SteelVal> {
        let span = specs.first().map(crate::parser::span_visitor::get_span);
        stop!(BadSyntax => "a provide spec can only ask about provide specs"; span.unwrap_or_default())
    }

    fn exports(&mut self, _: &mut Kernel, spec: &ExprKind) -> Result<SteelVal> {
        stop!(BadSyntax => "a provide spec can only ask about provide specs"; crate::parser::span_visitor::get_span(spec))
    }

    fn eval(&mut self, kernel: &mut Kernel, expr: ExprKind) -> Result<SteelVal> {
        kernel.eval_phase1(self.module, expr)
    }
}

pub(crate) struct TopLevelAnswerer<'a> {
    manager: &'a mut ModuleManager,
    global_macro_map: &'a FxHashMap<InternedString, SteelMacro>,
    sources: &'a mut Sources,
    path: Option<PathBuf>,
    builtin_modules: ModuleContainer,
    search_dirs: &'a [PathBuf],
}

impl TopLevelAnswerer<'_> {
    fn answer<R>(
        &mut self,
        kernel: &mut Kernel,
        f: impl FnOnce(&mut ModuleBuilder) -> Result<R>,
    ) -> Result<R> {
        spec_requests::lend_kernel(kernel, |slot| {
            let manager = &mut *self.manager;
            let mut builder = ModuleBuilder::main(
                self.path.clone(),
                Vec::new(),
                &mut manager.compiled_modules,
                &mut manager.visited,
                &mut manager.file_metadata,
                self.sources,
                slot,
                self.builtin_modules.clone(),
                self.global_macro_map,
                &manager.custom_builtins,
                self.search_dirs,
                &manager.module_resolvers,
                &manager.prelude_string,
                &mut manager.origins,
            )?;
            f(&mut builder)
        })
    }
}

impl spec_requests::SpecAnswerer for TopLevelAnswerer<'_> {
    fn imports(&mut self, kernel: &mut Kernel, specs: &[ExprKind]) -> Result<SteelVal> {
        self.answer(kernel, |builder| builder.imports_of(specs))
    }

    fn exports(&mut self, kernel: &mut Kernel, spec: &ExprKind) -> Result<SteelVal> {
        self.answer(kernel, |builder| builder.module_exports(spec))
    }

    fn eval(&mut self, kernel: &mut Kernel, expr: ExprKind) -> Result<SteelVal> {
        self.answer(kernel, |builder| {
            let name = builder.name.to_string_lossy().into_owned();
            match builder.kernel.as_mut() {
                Some(kernel) => kernel.eval_phase1(&name, expr),
                None => stop!(Generic => "transformer code needs the kernel"),
            }
        })
    }
}

impl spec_requests::SpecAnswerer for ModuleBuilder<'_> {
    fn imports(&mut self, kernel: &mut Kernel, specs: &[ExprKind]) -> Result<SteelVal> {
        self.with_lent_kernel(kernel, |this| this.imports_of(specs))
    }

    fn exports(&mut self, kernel: &mut Kernel, spec: &ExprKind) -> Result<SteelVal> {
        self.with_lent_kernel(kernel, |this| this.module_exports(spec))
    }

    fn eval(&mut self, kernel: &mut Kernel, expr: ExprKind) -> Result<SteelVal> {
        kernel.eval_phase1(&self.name.to_string_lossy(), expr)
    }
}

impl<'a> ModuleBuilder<'a> {
    #[allow(clippy::too_many_arguments)]
    #[allow(unused)]
    fn main(
        name: Option<PathBuf>,
        source_ast: Vec<ExprKind>,
        compiled_modules: &'a mut CompiledModuleCache,
        visited: &'a mut FxHashSet<PathBuf>,
        file_metadata: &'a mut crate::HashMap<PathBuf, SystemTime>,
        sources: &'a mut Sources,
        kernel: &'a mut Option<Kernel>,
        builtin_modules: ModuleContainer,
        global_macro_map: &'a FxHashMap<InternedString, SteelMacro>,
        custom_builtins: &'a HashMap<String, String>,
        search_dirs: &'a [PathBuf],
        module_resolvers: &'a Resolvers,
        prelude_string: &'a str,
        origins: &'a mut ModuleOrigins,
    ) -> Result<Self> {
        // TODO don't immediately canonicalize the path unless we _know_ its coming from a path
        // change the path to not always be required
        // if its not required we know its not coming in

        let name = name.or_else(|| module_resolvers.base.clone());

        // A loader's ids are used as given
        let name = if module_resolvers.loader.is_some() {
            name.unwrap_or_default()
        } else if cfg!(target_family = "wasm") {
            PathBuf::new()
        } else if let Some(p) = name {
            // Falls back to the path as given where canonicalize isn't
            // available (Hermit's std doesn't implement it)
            try_canonicalize(p)
        } else {
            std::env::current_dir()?
        };

        Ok(ModuleBuilder {
            name,
            main: true,
            for_syntax_only: false,
            compiled_module: false,
            late_exprs: Vec::new(),
            source_ast,
            local_macros: FxHashSet::default(),
            macro_map: Default::default(),
            require_objects: Vec::new(),
            provides: Vec::new(),
            provides_for_syntax: Vec::new(),
            compiled_modules,
            visited,
            file_metadata,
            sources,
            kernel,
            builtin_modules,
            global_macro_map,
            custom_builtins,
            search_dirs,
            module_resolvers,
            prelude_string,
            origins,
        })
    }

    fn compile(&mut self) -> Result<Vec<ExprKind>> {
        restart_template_prefixes(&self.name);
        // println!("Compiling: {:?}", self.name);

        // debug!(target: "requires", "Visiting: {:?}", self.name);

        let mut new_exprs = Vec::new();

        // self.source_ast.pretty_print();

        lift_phase1_requires(&mut self.source_ast);
        self.collect_requires()?;

        self.collect_provides()?;

        // if log_enabled!(log::Level::Info) {
        // debug!(target: "requires", "Requires: {:#?}", self.require_objects);
        // debug!(target: "requires", "Provides: {:#?}", self.provides);
        // debug!(target: "requires", "Provides for-syntax: {:?}", self.provides_for_syntax);
        // }

        if self.visited.contains(&self.name) {
            stop!(Generic => format!("circular dependency found during module resolution with: {:?}", self.name))
        }

        self.visited.insert(self.name.clone());

        if self.main {
            let exprs = core::mem::take(&mut self.source_ast);
            self.source_ast = exprs
                .into_iter()
                .filter(|x| {
                    if let ExprKind::List(l) = x {
                        if let Some(provide) = l.first_ident() {
                            return *provide != *PROVIDE;
                        }
                    }
                    true
                })
                .collect();
        }

        self.extract_macro_defs()?;

        // TODO include built ins here
        if self.require_objects.is_empty() && !self.main {
            // We're at a leaf, put into the cache
            let expr = self.compile_module()?;
            self.emit(&mut new_exprs, expr);
        } else {
            new_exprs.append(&mut self.load_requires(0)?);
        }

        self.resolve_require_ops()?;

        // log::info!("Compiling module: {:?} took {:?}", self.name, now.elapsed());
        // new_exprs.pretty_print();

        Ok(new_exprs)
    }

    fn load_for_introspection(&mut self, spec: &ExprKind) -> Result<RequireObject> {
        let home = cogs_home();
        let require = crate::parser::ast::Require::new(
            vec![spec.clone()],
            SyntaxObject::new(Datum::Require, crate::parser::span_visitor::get_span(spec)),
        );
        let mut object = self.parse_require(&home, &require, spec, false)?;
        let for_syntax = object.for_syntax;
        object.for_syntax = true;
        let start = self.require_objects.len();
        self.require_objects.push(object);
        let loaded = self.load_requires(start).and_then(|mut code| {
            self.late_exprs.append(&mut code);
            self.resolve_require_ops()
        });
        let mut object = self.require_objects.remove(start);
        loaded?;
        object.for_syntax = for_syntax;
        let path = object.path.get_path();
        if !self
            .compiled_modules
            .compiled_modules
            .contains_key(path.as_ref())
        {
            stop!(BadSyntax => format!("{:?} isn't a module compiled from source", object.path); crate::parser::span_visitor::get_span(spec));
        }
        Ok(object)
    }

    // The import records of a spec, and its module as (path phase)
    fn spec_imports(&mut self, spec: &ExprKind) -> Result<(Vec<SteelVal>, SteelVal)> {
        let object = self.load_for_introspection(spec)?;
        let module = &self.compiled_modules.compiled_modules[object.path.get_path().as_ref()];
        let pairs: Vec<(InternedString, InternedString)> = if object.idents_to_import.is_empty() {
            provided_list(module).into_iter().map(|x| (x, x)).collect()
        } else {
            import_pairs(&object)
                .into_iter()
                .filter(|x| x.0.resolve() != "#%nothing")
                .collect()
        };
        let Some(path) = spec_path(spec) else {
            stop!(BadSyntax => "a require spec needs a module"; crate::parser::span_visitor::get_span(spec));
        };
        let mut targets = Vec::new();
        rename_targets(spec, &mut targets);
        let to_value = crate::parser::tryfrom_visitor::SyntaxObjectFromExprKind::try_from_expr_kind;
        let path_value = to_value(ExprKind::Atom(path.clone()))?;
        let phase = SteelVal::IntV(object.for_syntax as isize);
        let source = SteelVal::ListV(
            vec![path_value.clone(), phase.clone()]
                .into_iter()
                .collect(),
        );
        let imports = pairs
            .into_iter()
            .map(|(source, local)| {
                let local = match &object.prefix {
                    Some(prefix) => (prefix.clone() + local.resolve()).into(),
                    None => local,
                };
                // A name a rename binds keeps where it's written, the others are the path's
                let mut syn = targets
                    .iter()
                    .find(|x| x.ty.identifier() == Some(&local))
                    .map(|x| (*x).clone())
                    .unwrap_or_else(|| path.syn.clone());
                syn.ty = Datum::Identifier(local);
                Ok(SteelVal::ListV(
                    vec![
                        to_value(ExprKind::Atom(Atom::new(syn)))?,
                        SteelVal::SymbolV(source.resolve().into()),
                        path_value.clone(),
                        phase.clone(),
                    ]
                    .into_iter()
                    .collect(),
                ))
            })
            .collect::<Result<Vec<_>>>()?;
        Ok((imports, source))
    }

    fn module_exports(&mut self, spec: &ExprKind) -> Result<SteelVal> {
        let object = self.load_for_introspection(spec)?;
        let module = &self.compiled_modules.compiled_modules[object.path.get_path().as_ref()];
        let procedural = provided_kernel_macros(self.kernel.as_ref(), module, &object);
        let (syntax, variables): (Vec<_>, Vec<_>) =
            provided_list(module).into_iter().partition(|name| {
                module.own_macros.contains(name)
                    || procedural.contains_key(name)
                    || module.provides_for_syntax.contains(name)
                    || module.reexports.iter().any(|x| x.provided == *name)
            });
        let symbols = |names: Vec<InternedString>| {
            SteelVal::ListV(
                names
                    .into_iter()
                    .map(|x| SteelVal::SymbolV(x.resolve().into()))
                    .collect(),
            )
        };
        Ok(SteelVal::ListV(
            vec![symbols(variables), symbols(syntax)]
                .into_iter()
                .collect(),
        ))
    }

    // `expand-import` of expanded specs: their import records and modules
    fn imports_of(&mut self, specs: &[ExprKind]) -> Result<SteelVal> {
        let mut imports = Vec::new();
        let mut sources = Vec::new();
        for spec in specs {
            let (records, source) = self.spec_imports(spec)?;
            imports.extend(records);
            sources.push(source);
        }
        let list = |x: Vec<SteelVal>| SteelVal::ListV(x.into_iter().collect());
        Ok(list(vec![list(imports), list(sources)]))
    }

    // Answers a spec's transformer, with the kernel the expander holds put back meanwhile
    fn with_lent_kernel<R>(
        &mut self,
        kernel: &mut Kernel,
        f: impl FnOnce(&mut Self) -> Result<R>,
    ) -> Result<R> {
        spec_requests::lend_kernel(kernel, |slot| {
            core::mem::swap(self.kernel, slot);
            let result = f(self);
            core::mem::swap(self.kernel, slot);
            result
        })
    }

    fn require_macros(
        &mut self,
        requires: &[RequireObject],
        shadowing: &FxHashSet<InternedString>,
        mangled_asts: &mut Vec<ExprKind>,
        required_macros: &mut Vec<RequiredModuleMacros>,
        downstream: &mut Vec<PathBuf>,
        downstream_builtins: &mut Vec<PathBuf>,
    ) {
        let _memory_tag = crate::memory_profile::stage(crate::memory_profile::MACROS);
        for require_object in requires {
            let require_for_syntax = require_object.path.get_path();

            if let PathOrBuiltIn::Path(_) = &require_object.path {
                downstream.push(require_for_syntax.clone().into_owned());
            }

            if let PathOrBuiltIn::BuiltIn(_) = &require_object.path {
                downstream_builtins.push(require_for_syntax.clone().into_owned());
            }

            if require_object.for_syntax {
                continue;
            }

            // Stash this?
            let (module, in_scope_macros, name_mangler) = ModuleManager::find_in_scope_macros(
                &mut self.compiled_modules,
                self.kernel.as_mut(),
                require_for_syntax.as_ref(),
                require_object,
                mangled_asts,
            );

            let module_name = module.name.to_str().unwrap().to_owned();
            let mut provided_kernel_macros =
                provided_kernel_macros(self.kernel.as_ref(), module, require_object);

            // The module's own definitions shadow what it requires
            let mut in_scope_macros = in_scope_macros;
            in_scope_macros.retain(|name, _| !shadowing.contains(name));
            provided_kernel_macros.retain(|name, _| !shadowing.contains(name));

            let language = PRELUDE_MODULES.contains(&module_name.as_str())
                && require_object.idents_to_import.is_empty()
                && require_object.prefix.is_none();
            required_macros.push(RequiredModuleMacros {
                module_key: require_for_syntax.clone().into_owned(),
                module_macros: module.macro_map.clone(),
                in_scope_macros,
                name_mangler,
                module_name,
                provided_kernel_macros,
                language,
            });

            if require_object.idents_to_import.is_empty() {
                if let Some(m) = self
                    .compiled_modules
                    .get(&require_object.path.get_path(), self.sources)
                {
                    for provide_expr in &m.provides {
                        // TODO: Handle provide spec stuff!
                        // An import replaces a prelude macro of the same name, but not one the
                        // module defines
                        for provide in &provide_expr.list().unwrap().args[1..] {
                            if let Some(ident) = provide.atom_identifier() {
                                if !shadowing.contains(ident) {
                                    crate::parser::expand_visitor::remove_macro(
                                        Arc::make_mut(&mut self.macro_map),
                                        ident,
                                    );
                                }
                            }

                            if let Some(list) = provide.list().and_then(|x| x.second_ident()) {
                                if !shadowing.contains(list) {
                                    crate::parser::expand_visitor::remove_macro(
                                        Arc::make_mut(&mut self.macro_map),
                                        list,
                                    );
                                }
                            }
                        }
                    }
                }
            }
        }

        // Also require the macros that the requires re-export, from the modules that define them
        let reexported: Vec<RequireObject> = requires
            .iter()
            .filter(|x| !x.for_syntax)
            .flat_map(|x| reexport_requires(&self.compiled_modules.compiled_modules, x))
            .collect();

        for require_object in &reexported {
            let path = require_object.path.get_path();

            let (module, mut in_scope_macros, name_mangler) = ModuleManager::find_in_scope_macros(
                &mut self.compiled_modules,
                self.kernel.as_mut(),
                path.as_ref(),
                require_object,
                mangled_asts,
            );

            let module_name = module.name.to_str().unwrap().to_owned();
            let mut provided_kernel_macros =
                provided_kernel_macros(self.kernel.as_ref(), module, require_object);

            in_scope_macros.retain(|name, _| !shadowing.contains(name));
            provided_kernel_macros.retain(|name, _| !shadowing.contains(name));

            for name in in_scope_macros.keys().chain(provided_kernel_macros.keys()) {
                crate::parser::expand_visitor::remove_macro(
                    Arc::make_mut(&mut self.macro_map),
                    name,
                );
            }

            required_macros.push(RequiredModuleMacros {
                module_key: path.clone().into_owned(),
                module_macros: module.macro_map.clone(),
                in_scope_macros,
                name_mangler,
                module_name,
                provided_kernel_macros,
                language: false,
            });
        }
    }

    fn phase1_requires(
        &mut self,
        requires: &[RequireObject],
        instantiated: &mut FxHashMap<PathBuf, String>,
    ) -> Result<Option<(Vec<Phase1Import>, Vec<ExprKind>, Vec<String>)>> {
        let Some(kernel) = self.kernel.as_mut() else {
            return Ok(None);
        };
        let mut imports: Vec<Phase1Import> = requires
            .iter()
            .filter(|x| !x.for_syntax)
            .filter_map(|require_object| {
                let module = self
                    .compiled_modules
                    .compiled_modules
                    .get(require_object.path.get_path().as_ref())?;
                Some(provided_phase1_bindings(
                    Some(&*kernel),
                    module,
                    require_object,
                ))
            })
            .flatten()
            .collect();
        let mut for_syntax = Vec::new();
        let mut prefixes = Vec::new();
        let mut phase1_macros = FxHashMap::default();
        let mut phase1_procedural = FxHashMap::default();

        for require_object in requires.iter().filter(|x| x.for_syntax) {
            // The required module's macros, for this module's transformer code
            let path = require_object.path.get_path().into_owned();
            let mut unused = Vec::new();
            let (module, macros, _) = ModuleManager::find_in_scope_macros(
                &mut self.compiled_modules,
                Some(&mut *kernel),
                &path,
                require_object,
                &mut unused,
            );
            phase1_procedural.extend(procedural_for_syntax(kernel, module, require_object));
            let instance = instantiate_for_syntax(
                kernel,
                &self.compiled_modules.compiled_modules,
                self.global_macro_map,
                &self.builtin_modules,
                require_object,
                false,
                &macros,
                instantiated,
            )?;
            imports.extend(instance.imports);
            for_syntax.extend(instance.code);
            prefixes.extend(instance.prefixes);
            phase1_macros.extend(macros);
        }

        kernel.add_phase1_macros(
            self.name.to_str().unwrap(),
            phase1_macros,
            phase1_procedural,
            Vec::new(),
        );
        Ok(Some((imports, for_syntax, prefixes)))
    }

    // `explicit` are the names a require that isn't the language's imported, kept across the
    // calls for one module, since a later require can conflict with an earlier one
    fn record_imports(
        &self,
        requires: &[RequireObject],
        imported: &mut FxHashMap<InternedString, (InternedString, InternedString)>,
        explicit: &mut FxHashSet<InternedString>,
        own: &FxHashSet<InternedString>,
    ) -> Result<()> {
        let mut imports = FxHashMap::default();
        // The prelude is like a module's language: a require can shadow what
        // it provides, two requires can't disagree
        let in_prelude = |module: InternedString| PRELUDE_MODULES.contains(&module.resolve());
        // Only a plain require of it is the language, not one that picks or renames its names
        for require_object in requires.iter().filter(|x| !x.for_syntax) {
            let path = require_object.path.get_path();
            let Some(module) = self.compiled_modules.compiled_modules.get(path.as_ref()) else {
                continue;
            };
            let from: InternedString = module.name.to_string_lossy().as_ref().into();
            let prelude = in_prelude(from)
                && require_object.idents_to_import.is_empty()
                && require_object.prefix.is_none();
            for (local, original) in imported_names(require_object, module) {
                let binding = (from, original);
                if let Some(&existing) = imported.get(&local) {
                    let existing_prelude = in_prelude(existing.0) && !explicit.contains(&local);
                    // A later module of the language replaces an earlier one's binding, as the
                    // checked `let` does the stdlib's
                    let shadows_prelude = existing_prelude && (!prelude || existing.0 != from);
                    if prelude && !existing_prelude {
                        continue;
                    }
                    let defined = |(module, name)| {
                        crate::parser::expand_visitor::defining_binding(module, name)
                    };
                    let different = defined(existing)
                        .zip(defined(binding))
                        .is_some_and(|(a, b)| a != b);
                    if different && !own.contains(&local) && !shadows_prelude {
                        stop!(BadSyntax => format!("identifier imported twice with different bindings: {local}"); require_object.span);
                    }
                }
                imported.insert(local, binding);
                imports.insert(local, binding);
                if !prelude {
                    explicit.insert(local);
                }
            }
        }
        crate::parser::expand_visitor::record_module_bindings(
            self.name.to_string_lossy().as_ref().into(),
            crate::parser::expand_visitor::ModuleBindings {
                own: FxHashSet::default(),
                imports,
            },
        );
        Ok(())
    }

    fn load_requires(&mut self, start: usize) -> Result<Vec<ExprKind>> {
        let mut new_exprs = Vec::new();

        let required_at_phase0: FxHashSet<PathBuf> = self.require_objects[start..]
            .iter()
            .filter(|x| !x.for_syntax)
            .map(|x| x.path.get_path().into_owned())
            .collect();

        // TODO come back for parsing built ins
        let builtins: Vec<PathBuf> = self.require_objects[start..]
            .iter()
            .filter(|x| matches!(x.path, PathOrBuiltIn::BuiltIn(_)))
            .map(|x| x.path.get_path().into_owned())
            .collect();
        for module in builtins {
            let module: Cow<'_, PathBuf> = Cow::Owned(module);
            // We've established nothing has changed with this file
            // Check to see if its in the cache first
            // Otherwise go ahead and compile
            // If we already have compiled this module, get it from the cache
            let for_syntax_only =
                self.for_syntax_only || !required_at_phase0.contains(module.as_ref());

            if self
                .compiled_modules
                .compiled_modules
                .contains_key(module.as_ref())
            {
                if !for_syntax_only {
                    emit_deferred(self.compiled_modules, module.as_ref(), &mut new_exprs);
                }
                continue;
            }

            // TODO this is some bad crap here don't do this
            let input = BUILT_INS
                .iter()
                .find(|x| x.0 == module.to_str().unwrap())
                .map(|x| Cow::Borrowed(x.1))
                .or_else(|| {
                    self.custom_builtins
                        .get(module.to_str().unwrap())
                        .map(|x| Cow::Owned(x.to_string()))
                })
                .or_else(|| {
                    self.module_resolvers
                        .sources
                        .iter()
                        .find_map(|x| x.resolve(module.to_str().unwrap()))
                        // Insert the prelude
                        .map(|mut x| {
                            x.insert_str(0, self.prelude_string);
                            x
                        })
                        .map(Cow::Owned)
                })
                .or_else(|| {
                    self.builtin_modules
                        .get(module.to_str().unwrap())
                        .map(|x| Cow::Owned(rust_module_source(&x)))
                })
                .ok_or_else(
                    crate::throw!(Generic => "Unable to find builtin module: {:?}", module),
                )?;

            if !for_syntax_only && crate::compiler::module_cache::enabled() {
                let (mut code, read) = self.read_cached_module(module.as_ref(), Some(&input))?;
                new_exprs.append(&mut code);
                if read {
                    continue;
                }
            }

            let mut new_module = ModuleBuilder::new_built_in(
                module.into_owned(),
                input,
                self.compiled_modules,
                self.visited,
                self.file_metadata,
                self.sources,
                self.kernel,
                self.builtin_modules.clone(),
                self.global_macro_map,
                self.custom_builtins,
                self.module_resolvers,
                self.prelude_string,
                self.origins,
            )?;

            new_module.for_syntax_only = for_syntax_only;

            // Walk the tree and compile any dependencies
            // This will eventually put the module in the cache
            let mut module_exprs = new_module.compile()?;

            new_exprs.append(&mut module_exprs);

            // Probably want to evaluate a module even if it has no provides?
            if !new_module.provides.is_empty() {
                let expr = new_module.compile_module()?;
                new_module.emit(&mut new_exprs, expr);
            } else if !new_module
                .compiled_modules
                .compiled_modules
                .contains_key(&new_module.name)
            {
                let expr = new_module.compile_module()?;
                new_module.emit(&mut new_exprs, expr);
            }
        }

        // At this point, requires should be fully qualified (absolute) paths

        let required: Vec<_> = self.require_objects[start..]
            .iter()
            .filter(|x| matches!(x.path, PathOrBuiltIn::Path(_)))
            .map(|x| (x.path.get_path().into_owned(), x.span))
            .collect();
        for (module, require_statement_span) in required {
            let module: Cow<'_, PathBuf> = Cow::Owned(module);
            if cfg!(target_family = "wasm") && self.module_resolvers.loader.is_none() {
                stop!(Generic => "requiring modules is not supported for wasm");
            }

            let last_modified = self.module_resolvers.stamp(module.as_ref()).map_err(|err| {
                let mut err = crate::SteelErr::from(err);
                err.prepend_message(&format!("Attempting to load module from: {:?} ", module));
                err.set_span(require_statement_span)
            })?;

            // Check if we should compile based on the last time modified
            // If we're unable to get information, we want to compile
            let should_recompile =
                if let Some(cached_modified) = self.file_metadata.get(module.as_ref()) {
                    last_modified != *cached_modified
                } else {
                    true
                };

            let mut downstream_validated = true;

            let for_syntax_only =
                self.for_syntax_only || !required_at_phase0.contains(module.as_ref());

            // We've established nothing has changed with this file
            // Check to see if its in the cache first
            // Otherwise go ahead and compile
            if !should_recompile {
                // If we already have compiled this module, get it from the cache
                if let Some(m) = self.compiled_modules.get(module.as_ref(), self.sources) {
                    // debug!("Getting {:?} from the module cache", module);
                    // println!("Already found in the cache: {:?}", module);
                    // new_exprs.push(m.to_module_ast_node());
                    // No need to do anything

                    // Check the dependencies all the way down.
                    // if any are invalidated, re-compile the whole thing.
                    let mut stack = m.downstream.clone();

                    while let Some(next) = stack.pop() {
                        let modified = self.module_resolvers.stamp(&next)?;

                        if let Some(prev) = self.file_metadata.get(&next) {
                            if *prev != modified {
                                // println!(
                                //     "Detected change in {:?}, recompiling root starting from {:?}",
                                //     next,
                                //     module.as_ref()
                                // );
                                downstream_validated = false;
                                break;
                            }
                        }

                        if let Some(module) = self.compiled_modules.get(&next, self.sources) {
                            for child in &module.downstream {
                                stack.push(child.to_owned());
                            }
                        }
                    }

                    if downstream_validated {
                        if !for_syntax_only {
                            emit_deferred(self.compiled_modules, module.as_ref(), &mut new_exprs);
                        }
                        continue;
                    }
                }
            }

            // TODO: Parallelize this?
            // There is quite the opportunity to parallelize a chunk
            // of the compilation.

            // The disk cache is keyed by and reads files
            if !for_syntax_only
                && crate::compiler::module_cache::enabled()
                && self.module_resolvers.loader.is_none()
            {
                let (mut code, read) = self.read_cached_module(module.as_ref(), None)?;
                new_exprs.append(&mut code);
                if read {
                    continue;
                }
            }

            let mut new_module = ModuleBuilder::new_from_path(
                module.into_owned(),
                self.compiled_modules,
                self.visited,
                self.file_metadata,
                self.sources,
                self.kernel,
                self.builtin_modules.clone(),
                self.global_macro_map,
                self.custom_builtins,
                self.search_dirs,
                self.module_resolvers,
                self.prelude_string,
                self.origins,
            )?;

            new_module.for_syntax_only = for_syntax_only;

            // Walk the tree and compile any dependencies
            // This will eventually put the module in the cache
            let mut module_exprs = new_module.compile()?;

            new_exprs.append(&mut module_exprs);

            // If we need to, revisit because there are new provides
            if !new_module.provides.is_empty() {
                let expr = new_module.compile_module()?;
                new_module.emit(&mut new_exprs, expr);
            // If the module hasn't yet been compiled, compile it anyway
            } else if !new_module
                .compiled_modules
                .compiled_modules
                .contains_key(&new_module.name)
            {
                // else if !new_module.compiled_modules.contains_key(&new_module.name) {
                let expr = new_module.compile_module()?;
                new_module.emit(&mut new_exprs, expr);
            // Something it requires changed, so the cached copy is stale. compile
            // already replaced it unless it skipped the module itself
            } else if !downstream_validated && !new_module.compiled_module {
                let expr = new_module.compile_module()?;
                new_module.emit(&mut new_exprs, expr);
            }
        }

        Ok(new_exprs)
    }

    // The module read from the disk cache in place of compiling it, if its entry
    // is for its source and what it requires now. What it requires is loaded
    // first either way: the code for that, and whether it was read. A builtin
    // module's source is given, a file's is read.
    fn read_cached_module(
        &mut self,
        path: &PathBuf,
        builtin: Option<&str>,
    ) -> Result<(Vec<ExprKind>, bool)> {
        use crate::compiler::module_cache;
        let debug = crate::config::config().module_cache_debug;
        let (source, modified) = match builtin {
            Some(source) => (source.to_string(), None),
            None => match (
                std::fs::read_to_string(path),
                std::fs::metadata(path).and_then(|m| m.modified()),
            ) {
                (Ok(source), Ok(modified)) => (source, Some(modified)),
                _ => return Ok((Vec::new(), false)),
            },
        };
        // Nothing is loaded for an entry of another version
        let Some((key, requires, bytes)) = module_cache::find(path, &source) else {
            return Ok((Vec::new(), false));
        };
        // Its spans refer to it
        self.sources.add_source(source.clone(), Some(path.clone()));
        let Some(read) = module_cache::read(path, &bytes, self.sources) else {
            return Ok((Vec::new(), false));
        };

        // What it required, as it required it
        let mut builder = ModuleBuilder::raw(
            path.clone(),
            self.compiled_modules,
            self.visited,
            self.file_metadata,
            self.sources,
            self.kernel,
            self.builtin_modules.clone(),
            self.global_macro_map,
            self.custom_builtins,
            self.search_dirs,
            self.module_resolvers,
            true,
            self.prelude_string,
            self.origins,
        );
        // What it required is where its requires find it now: a module can have
        // gone, or one found first can have appeared (a file beside it, a module
        // the host registered)
        let home = cogs_home();
        let same = read.module.require_objects.iter().all(|r| match &r.spec {
            Some(spec) => resolve_require_spec(
                path,
                builder.custom_builtins,
                builder.module_resolvers,
                &builder.builtin_modules,
                builder.search_dirs,
                &home,
                spec,
                r.span,
            )
            .is_ok_and(|(now, _)| now.get_path() == r.path.get_path()),
            None => !matches!(&r.path, PathOrBuiltIn::Path(p) if !p.is_file()),
        });
        if !same {
            if debug {
                eprintln!(
                    "module cache: what {} requires is somewhere else now",
                    path.display()
                );
            }
            return Ok((Vec::new(), false));
        }

        builder.require_objects = read.module.require_objects.clone();
        if builder.require_objects.iter().any(cache_refuses) {
            return Ok((Vec::new(), false));
        }
        let code = builder.load_requires(0)?;

        let state = &builder.compiled_modules.disk;
        let mut keys = Vec::with_capacity(requires.len());
        for required in &requires {
            match state.keys.get(required) {
                Some(Some(k)) => keys.push((required.clone(), *k)),
                found => {
                    if debug {
                        eprintln!(
                            "module cache: not reading {}: {} {}",
                            path.display(),
                            required.display(),
                            if found.is_some() {
                                "can't be kept"
                            } else {
                                "wasn't loaded"
                            }
                        );
                    }
                    return Ok((code, false));
                }
            }
        }
        if module_cache::module_key(&source, builder.prelude_string, &keys) != Some(key) {
            if debug {
                eprintln!("module cache: what {} requires changed", path.display());
            }
            return Ok((code, false));
        }
        if let Some(modified) = modified {
            builder.file_metadata.insert(path.clone(), modified);
        }

        module_cache::used(path);
        // What an older version of it left
        crate::parser::expand_visitor::forget_module(path.to_string_lossy().as_ref().into());
        read.expander.install();
        crate::parser::expand_visitor::restore_recorded_globally(read.structs, Vec::new());
        let disk = &mut builder.compiled_modules.disk;
        disk.keys.insert(path.clone(), Some(key));
        disk.read.insert(path.clone(), read.cached);
        builder
            .compiled_modules
            .compiled_modules
            .insert(path.clone(), read.module);
        builder.visited.insert(path.clone());

        // In its code's place, what the compile finds it by
        let mut code = code;
        builder.emit(
            &mut code,
            ExprKind::Begin(Box::new(crate::parser::ast::Begin::new(
                vec![expr_list!(
                    ExprKind::atom("#%prim.#%push-module-context"),
                    ExprKind::string_lit(path.to_str().unwrap().to_owned())
                )],
                SyntaxObject::default(Datum::Begin),
            ))),
        );
        Ok((code, true))
    }

    // Notes what's needed to keep the module just compiled on disk, if it can be
    fn record_for_disk_cache(
        &mut self,
        foreign_before: &crate::parser::expand_visitor::ForeignMark,
    ) {
        use crate::compiler::module_cache;
        let path = self.name.clone();
        let name = path.to_string_lossy().to_string();
        let disk = &self.compiled_modules.disk;
        // Not the internal modules
        let mut keepable = !self.for_syntax_only
            && !self.main
            && !name.starts_with("#%")
            && !disk.refused.contains(&path)
            && !self.require_objects.iter().any(cache_refuses)
            && self
                .kernel
                .as_ref()
                .is_none_or(|kernel| !kernel.has_procedural_macros(&name));
        let mut requires: Vec<PathBuf> = Vec::new();
        let mut keys = Vec::new();
        for required in &self.require_objects {
            let p = required.path.get_path().into_owned();
            if requires.contains(&p) {
                continue;
            }
            match (&required.path, disk.keys.get(&p)) {
                (_, Some(Some(k))) => {
                    requires.push(p.clone());
                    keys.push((p, *k));
                }
                // A builtin module this process didn't compile is the boot image's,
                // if its source is Steel's own (part of the build key). A module
                // the host registered and a compile without the cache loaded has
                // no key: what requires it can't be kept.
                (PathOrBuiltIn::BuiltIn(name), None)
                    if BUILT_INS.iter().any(|(n, _)| *n == name.as_ref()) => {}
                _ => keepable = false,
            }
        }
        let source_text = self
            .sources
            .get_source_id(&path)
            .and_then(|id| self.sources.sources.get(id).cloned());
        let key = match (keepable, &source_text) {
            (true, Some(source)) => module_cache::module_key(source, self.prelude_string, &keys),
            _ => None,
        };
        let disk = &mut self.compiled_modules.disk;
        disk.keys.insert(path.clone(), key);
        if let Some(key) = key {
            let module: InternedString = name.as_str().into();
            disk.compiled.insert(
                path,
                module_cache::Compiled {
                    key,
                    source: module_cache::source_hash(
                        source_text.as_deref().map(|s| &**s).unwrap_or(""),
                    ),
                    requires,
                    expander: crate::parser::expand_visitor::ThreadExpanderState::capture(
                        [module],
                        foreign_before,
                    ),
                    structs: crate::parser::expand_visitor::struct_info_of(module),
                },
            );
        } else if crate::config::config().module_cache_debug {
            eprintln!("module cache: can't keep {}", path.display());
        }
    }

    // Where the macro the module imports as `name` is defined
    // The macro a provide of `name` passes on, found the way the module's code finds it: an
    // explicit require's, or else the language's, where a later module of it replaces an
    // earlier one's, as the checked `let` does the stdlib's
    fn reexport(&self, name: &InternedString) -> Option<Reexport> {
        let kernel = self.kernel.as_ref();
        let language = |require_object: &RequireObject| {
            PRELUDE_MODULES.contains(&require_object.path.get_path().to_str().unwrap_or_default())
                && require_object.idents_to_import.is_empty()
                && require_object.prefix.is_none()
        };

        let found: Vec<(bool, Reexport)> = self
            .require_objects
            .iter()
            .filter(|x| !x.for_syntax)
            .filter_map(|require_object| {
                let found = self.reexport_from(kernel, require_object, name)?;
                Some((language(require_object), found))
            })
            .collect();
        let explicit = found.iter().position(|(language, _)| !language);
        let index = explicit.or_else(|| found.len().checked_sub(1))?;
        found.into_iter().nth(index).map(|(_, found)| found)
    }

    fn reexport_from(
        &self,
        kernel: Option<&Kernel>,
        require_object: &RequireObject,
        name: &InternedString,
    ) -> Option<Reexport> {
        let module = self
            .compiled_modules
            .compiled_modules
            .get(require_object.path.get_path().as_ref())?;

        let defined = kernel
            .and_then(|kernel| kernel.exported_defmacros(module.name.to_str()?))
            .unwrap_or_default();

        let imported = as_required(&provided_names(module), require_object);

        if let Some(original) = imported.get(name) {
            if module.macro_map.contains_key(original) || defined.contains(original) {
                return Some(Reexport {
                    source: require_object.path.clone(),
                    name: *original,
                    provided: *name,
                });
            }
        }

        // Re-exported by the module it's required from
        let provided: FxHashSet<InternedString> =
            module.reexports.iter().map(|x| x.provided).collect();
        let original = as_required(&provided, require_object).remove(name)?;
        let reexport = module.reexports.iter().find(|x| x.provided == original)?;

        Some(Reexport {
            source: reexport.source.clone(),
            name: reexport.name,
            provided: *name,
        })
    }

    fn resolve_require_ops(&mut self) -> Result<()> {
        for require_object in self.require_objects.iter_mut() {
            if require_object.ops.is_empty() {
                continue;
            }
            let ops = core::mem::take(&mut require_object.ops);
            let path = require_object.path.get_path().into_owned();
            let Some(module) = self.compiled_modules.get(&path, self.sources) else {
                continue;
            };
            let span = require_object.span;

            // Each name the module provides, and the name it's bound as
            let mut names: Vec<(InternedString, InternedString)> = provided_list(module)
                .into_iter()
                .map(|name| (name, name))
                .collect();

            let find = |names: &[(InternedString, InternedString)], name: InternedString| {
                names.iter().find(|x| x.1 == name).copied()
            };

            for op in ops {
                match op {
                    RequireOp::Only(only) => {
                        let mut kept: Vec<(InternedString, InternedString)> = Vec::new();
                        for (from, to) in only {
                            let Some((source, _)) = find(&names, from) else {
                                stop!(BadSyntax => format!("only-in: {from} isn't included in the require spec inside it"); span);
                            };
                            if kept.iter().any(|x| x.1 == to) {
                                stop!(BadSyntax => format!("only-in: duplicate identifier: {to}"); span);
                            }
                            kept.push((source, to));
                        }
                        names = kept;
                    }
                    RequireOp::Prefix(prefix) => {
                        for name in names.iter_mut() {
                            name.1 = (prefix.clone() + name.1.resolve()).into();
                        }
                    }
                    RequireOp::Rename(renames) => {
                        for (from, _) in &renames {
                            if find(&names, *from).is_none() {
                                stop!(BadSyntax => format!("rename-in: {from} isn't imported from {path:?}"); span);
                            }
                        }
                        names = names
                            .into_iter()
                            .flat_map(|(source, local)| {
                                let to: Vec<_> = renames
                                    .iter()
                                    .filter(|x| x.0 == local)
                                    .map(|x| (source, x.1))
                                    .collect();
                                if to.is_empty() {
                                    vec![(source, local)]
                                } else {
                                    to
                                }
                            })
                            .collect();
                    }
                    RequireOp::Except(excluded) => {
                        for (i, name) in excluded.iter().enumerate() {
                            if excluded[..i].contains(name) {
                                stop!(BadSyntax => format!("except-in: duplicate identifier: {name}"); span);
                            }
                            if find(&names, *name).is_none() {
                                stop!(BadSyntax => format!("except-in: {name} isn't provided by {path:?}"); span);
                            }
                        }
                        names.retain(|x| !excluded.contains(&x.1));
                    }
                }
            }

            // An empty list means everything, so import a name no module provides instead
            if names.is_empty() {
                names.push(("#%nothing".into(), "#%nothing".into()));
            }
            require_object.template_imports = require_object
                .template
                .iter()
                .flat_map(|(prefix, scopes)| {
                    names.iter().filter_map(|(_, local)| {
                        let name = local.resolve().strip_prefix(prefix.as_str())?;
                        Some(crate::parser::expand_visitor::TemplateImport {
                            name: name.into(),
                            scopes: scopes.clone(),
                            alias: *local,
                        })
                    })
                })
                .collect();
            require_object.idents_to_import = names
                .into_iter()
                .map(|(source, local)| {
                    MaybeRenamed::Renamed(ExprKind::atom(source), ExprKind::atom(local))
                })
                .collect();
            require_object.prefix = None;
        }

        Ok(())
    }

    // A module only required for syntax keeps its phase 0 code until something requires it
    fn emit(&mut self, new_exprs: &mut Vec<ExprKind>, expr: ExprKind) {
        new_exprs.append(&mut self.late_exprs);

        if self.for_syntax_only {
            self.compiled_modules
                .deferred
                .insert(self.name.clone(), DeferredCode(expr));
        } else {
            self.compiled_modules.deferred.remove(&self.name);
            new_exprs.push(expr);
        }
    }

    // TODO: This should run again on itself, probably
    fn compile_module(&mut self) -> Result<ExprKind> {
        self.compiled_module = true;
        let _memory_tag = crate::memory_profile::tag(
            &self.name.to_string_lossy(),
            crate::memory_profile::EXPAND,
        );

        if let Some(kernel) = self.kernel.as_mut() {
            kernel.begin_compiling(self.name.to_str().unwrap().to_string());
        }

        let keeping = crate::compiler::module_cache::enabled();
        let foreign_before = if keeping {
            crate::parser::expand_visitor::ThreadExpanderState::foreign_expansions()
        } else {
            Default::default()
        };

        let result = self.compile_this_module();

        if let Some(kernel) = self.kernel.as_mut() {
            kernel.end_compiling();
        }

        if keeping && result.is_ok() {
            self.record_for_disk_cache(&foreign_before);
        }

        result
    }

    fn compile_this_module(&mut self) -> Result<ExprKind> {
        let _require_context = RequireContextGuard::set(RequireContext::new(
            &self.name,
            self.custom_builtins,
            self.module_resolvers,
            self.search_dirs,
        ));
        // A begin's forms are module forms, so its procedural macros are loaded together with
        // the module's written ones
        let mut ast = splice_begins(core::mem::take(&mut self.source_ast));
        ast.iter_mut().for_each(as_written_top_level);

        let mut own_names = collect_globals(&ast);
        own_names.extend(self.local_macros.iter().copied());

        // Locations of its written syntax-rules macros
        let written_rule_spans: FxHashMap<InternedString, Span> = self
            .local_macros
            .iter()
            .filter_map(|name| Some((*name, self.macro_map.get(name)?.location)))
            .collect();

        // Its procedural macros are its own names too
        let mut procedural = FxHashSet::default();
        ast.iter()
            .for_each(|x| crate::parser::expand_visitor::defined_macro_names(x, &mut procedural));
        own_names.extend(procedural);
        let mut provides = core::mem::take(&mut self.provides);

        // info!(
        //     target: "requires",
        //     "Into compiled module: provides for syntax: {:?}",
        //     self.provides_for_syntax
        // );

        expand_phase1_forms(&mut ast, &self.macro_map, self.global_macro_map)?;
        lift_phase1_requires(&mut ast);

        let mut instantiated = FxHashMap::default();

        // Attempt extracting the syntax transformers from this module
        let written_requires = self.require_objects.clone();
        let phase1_tag = crate::memory_profile::stage(crate::memory_profile::PHASE1);
        if let Some((imports, for_syntax, for_syntax_prefixes)) =
            self.phase1_requires(&written_requires, &mut instantiated)?
        {
            let kernel = self.kernel.as_mut().unwrap();

            // Templates in phase 1 code refer to this module's definitions
            {
                let mut mangler = NameMangler::new(
                    collect_globals(&ast),
                    path_to_prefix_name(self.name.to_path_buf()).into(),
                )
                .in_module(&self.name.to_string_lossy());
                for expr in ast.iter_mut() {
                    if let ExprKind::List(l) = expr {
                        if l.first_ident() == Some(&*crate::compiler::program::BEGIN_FOR_SYNTAX) {
                            for form in l.args.iter_mut().skip(1) {
                                mangler.visit_phase1_code(form);
                            }
                        }
                    }
                }
            }

            kernel.load_syntax_transformers(
                &mut Vec::new(),
                self.name.to_str().unwrap().to_string(),
                &imports,
                for_syntax,
                for_syntax_prefixes,
            )?;
            kernel.declare_phase1_names(self.name.to_str().unwrap(), &ast)?;
        };
        drop(phase1_tag);

        let loaded_syntax_transformers =
            ast.iter().any(|x| crate::parser::kernel::is_phase1_form(x));
        if loaded_syntax_transformers
            || self
                .kernel
                .as_ref()
                .is_some_and(|k| k.has_procedural_macros(self.name.to_str().unwrap_or_default()))
        {
            self.compiled_modules.disk.refused.insert(self.name.clone());
        }

        let globals = collect_globals(&ast);
        // Its definitions of names spelled like core forms, which hide the forms in it as its
        // variables do
        let core_definitions = core_spelled_definitions(&ast);

        // What its names refer to, for macros' literals and free-identifier=?
        let module_key: InternedString = self.name.to_string_lossy().as_ref().into();
        crate::parser::expand_visitor::forget_module_bindings(module_key);
        crate::parser::expand_visitor::record_module_bindings(
            module_key,
            crate::parser::expand_visitor::ModuleBindings {
                own: globals.iter().chain(own_names.iter()).copied().collect(),
                imports: FxHashMap::default(),
            },
        );
        let mut imported = FxHashMap::default();
        let mut explicit = FxHashSet::default();
        self.record_imports(&written_requires, &mut imported, &mut explicit, &own_names)?;
        let _current = crate::parser::expand_visitor::CurrentModule::set(module_key);

        let globals = GlobalMap::Set(&globals);

        // TODO: Revisit if caching is something we want here
        // if self.kernel.is_some() && !loaded_syntax_transformers {
        //     let modules = self.compiled_modules.compiled_modules.clone();
        //     if let Some(module) = self.compiled_modules.cached_mut(&self.name, self.sources) {
        //         log::info!("Using cached module: {:?}", self.name);

        //         module.set_emitted(true);

        //         let top_level_time = crate::time::Instant::now();

        //         let res = module.to_top_level_module(&modules, self.global_macro_map);

        //         log::info!("Cached top level time: {:?}", top_level_time.elapsed());

        //         log::info!("Using cached module took: {:?}", now.elapsed());

        //         return res;
        //     } else {
        //         log::info!("Module not found in the cache: {:?}", self.name);
        //     }
        // }

        // This needs to be overlayed with imported macros. So the idea being that this
        // expansion _also_ interweaves with the other requires... seems to make sense.
        //
        // And it also seems like it needs to happen at the same time. So the lookups
        // should happen together.

        if self.require_objects.is_empty() && !ast.iter().any(has_require) {
            for expr in ast.iter_mut() {
                // Expand both kinds of macros, each where it's used
                crate::parser::expand_visitor::expand_with_kernel(
                    expr,
                    &self.macro_map,
                    globals,
                    crate::parser::expand_visitor::KernelExpander::in_environment(
                        self.kernel.as_mut(),
                        self.builtin_modules.clone(),
                        self.name.to_str().unwrap(),
                    ),
                )?;
            }
        }

        let mut mangled_asts = Vec::with_capacity(ast.len() + 16);
        let mut downstream = Vec::new();
        let mut downstream_builtins = Vec::new();

        let mut required_macros = Vec::new();

        self.require_macros(
            &written_requires,
            &own_names,
            &mut mangled_asts,
            &mut required_macros,
            &mut downstream,
            &mut downstream_builtins,
        );

        // Procedural macros from the module and its requires get their arguments as written
        let _procedural = crate::parser::expand_visitor::ProceduralHeads::set(
            required_macros
                .iter()
                .flat_map(|x| x.provided_kernel_macros.keys().copied())
                .chain(
                    self.kernel
                        .as_ref()
                        .map(|kernel| kernel.procedural_names(self.name.to_str().unwrap()))
                        .unwrap_or_default(),
                )
                .collect(),
            &ast,
        );

        let name = self.name.to_str().unwrap().to_owned();
        let module_name = name.as_str();
        let mut generated = Vec::new();

        // Like in a Racket module, every form's head is expanded first, in order, and forms
        // that turn out to define macros are expanded right away, so those macros are visible
        // in the whole module. Then the rest are expanded, staying in place. Finally the forms
        // before the last one that defined a macro are expanded again, in case a macro was
        // defined deeper inside a form. A begin's forms are module forms, so its definitions
        // and expressions are expanded along with the module's.
        //
        // A begin with phase 1 code is kept whole for renaming, unless it has a require
        let mut ast = ast
            .into_iter()
            .flat_map(|form| {
                if crate::parser::kernel::has_phase1(&form) && !has_require(&form) {
                    vec![form]
                } else {
                    splice_begins(vec![form])
                }
            })
            .collect::<Vec<_>>();
        let mut info: Vec<FormInfo> = ast
            .iter()
            .map(|form| {
                let mut procedural = FxHashSet::default();
                crate::parser::expand_visitor::defined_procedural_macro_names(
                    form,
                    &mut procedural,
                );
                FormInfo {
                    expanded: false,
                    written: true,
                    procedural,
                    span: crate::parser::span_visitor::get_span(form),
                }
            })
            .collect();

        // A written procedural macro can only be defined once, including inside a begin
        let mut written_once = FxHashSet::default();
        for (form, names) in ast.iter().zip(info.iter().map(|x| &x.procedural)) {
            for name in names {
                if !written_once.insert(*name) {
                    let mut spans = FxHashMap::default();
                    defined_name_spans(form, &mut spans);
                    let at = spans
                        .get(name)
                        .copied()
                        .unwrap_or_else(|| crate::parser::span_visitor::get_span(form));
                    stop!(BadSyntax => format!("Macro re defined within the top level definition: {name}"); at);
                }
            }
        }
        let mut last_defining = None;

        // Expansion stops at a require and resumes there with its macros
        let home = cogs_home();
        let mut variables: FxHashSet<InternedString> = written_requires
            .iter()
            .filter(|x| !x.for_syntax)
            .filter_map(|x| {
                let module = self
                    .compiled_modules
                    .compiled_modules
                    .get(x.path.get_path().as_ref())?;
                Some(imported_variables(self.kernel.as_ref(), x, module))
            })
            .flatten()
            .chain(core_definitions.iter().map(|(name, _)| *name))
            .collect();
        let mut template_imports = Vec::new();
        let mut phase1_queue = Vec::new();
        let mut state = None;
        let mut pass = 0;
        let mut resume = 0;
        loop {
            // Expand both kinds of macros, each where it's used
            let overlays = language_last(
                required_macros
                    .iter_mut()
                    .map(|x| RequiredMacroMap {
                        map: x,
                        changed: false,
                    })
                    .collect::<Vec<_>>(),
            );
            let mut many_expander =
                ExpanderMany::many(Arc::make_mut(&mut self.macro_map), overlays, globals)
                    .with_kernel(
                        crate::parser::expand_visitor::KernelExpander::in_environment(
                            self.kernel.as_mut(),
                            self.builtin_modules.clone(),
                            module_name,
                        ),
                    )
                    .with_state(state.take())
                    .with_variables(&variables)
                    .with_core_definitions(&core_definitions)
                    .with_template_imports(&template_imports);
            many_expander.define_top_level_procedural = true;

            let mut found = None;
            while pass < 3 {
                let mut next = core::mem::take(&mut resume);
                while next <= ast.len() {
                    let index = next;
                    next += 1;
                    let at_end = index == ast.len();

                    // Queued phase 1 code is loaded before the next other form
                    if !at_end
                        && pass == 0
                        && info[index].written
                        && crate::parser::kernel::is_phase1_form(&ast[index])
                    {
                        phase1_queue.push(ast.remove(index));
                        info.remove(index);
                        next = index;
                        continue;
                    }
                    if !phase1_queue.is_empty() {
                        // The rest of the begin goes back in its place
                        let rest = load_phase1(&mut many_expander, &mut phase1_queue, module_name)?;
                        if !rest.is_empty() {
                            let count = rest.len();
                            let span = info
                                .get(index)
                                .or(info.last())
                                .map(|x| x.span)
                                .unwrap_or_default();
                            ast.splice(index..index, rest);
                            info.splice(index..index, vec![FormInfo::from_macro(span); count]);
                            next = index;
                            continue;
                        }
                    }
                    if at_end {
                        break;
                    }

                    if as_require(&mut ast[index]) {
                        found = Some(index);
                        break;
                    }

                    let skip = match pass {
                        // Expand each form's head, in order. Forms that define a macro are expanded
                        // fully now.
                        0 => {
                            expand_head(&mut ast[index], &mut many_expander, module_name, globals)?;

                            // Splice in a begin it expanded to, and handle its forms in turn
                            if let Some(forms) = begin_forms(&mut ast[index]) {
                                check_begin_definitions(&forms)?;
                                let count = forms.len();
                                let span = info[index].span;
                                ast.splice(index..=index, forms);
                                info.splice(index..=index, vec![FormInfo::from_macro(span); count]);
                                next = index;
                                continue;
                            }

                            if has_phase1_require(&ast[index]) {
                                let mut forms = vec![ast.remove(index)];
                                lift_phase1_requires(&mut forms);
                                let span = info[index].span;
                                let count = forms.len();
                                ast.splice(index..index, forms);
                                info.splice(index..=index, vec![FormInfo::from_macro(span); count]);
                                next = index;
                                continue;
                            }

                            if as_require(&mut ast[index]) {
                                found = Some(index);
                                break;
                            }

                            // Phase 1 code a macro made is loaded in order too
                            !defines_macros(&ast[index])
                                && !crate::parser::kernel::is_phase1_form(&ast[index])
                        }
                        1 => info[index].expanded,
                        // Every form before the last one that defined a macro, in either pass
                        _ => last_defining.map_or(true, |last| index >= last),
                    };

                    if skip {
                        continue;
                    }

                    info[index].expanded = true;
                    let expr = &mut ast[index];
                    let span = crate::parser::span_visitor::get_span(expr);

                    // The two kinds of macros take turns until none are left, like at the top level
                    let mut form_defined = FxHashSet::default();

                    for round in 0.. {
                        if round == MAX_EXPANSION_ROUNDS {
                            stop!(BadSyntax => "macro expansion doesn't finish"; span);
                        }

                        many_expander.changed = false;
                        // A macro's template, before the macro is defined
                        if defines_macros(expr) {
                            crate::parser::expand_visitor::rename_template_imports(
                                core::slice::from_mut(expr),
                                &template_imports,
                            );
                        }
                        many_expander.expand(expr)?;
                        // Only do another round if the form defined a macro
                        let mut changed = false;

                        _procedural.add(expr);
                        // A macro defined by one of this module's macros belongs to the module, so
                        // its other macros can refer to it wherever they're used. The last pass
                        // only expands. Record the name spans first, since the definitions are
                        // removed once defined
                        let mut name_spans = FxHashMap::default();
                        defined_name_spans(expr, &mut name_spans);

                        let mut defined = if pass < 2 {
                            define_generated_macros(
                                expr,
                                many_expander.map.macros_mut().unwrap(),
                                globals,
                            )?
                        } else {
                            Default::default()
                        };

                        // The same goes for procedural macros the module's macros define
                        let mut procedural = FxHashSet::default();
                        if pass < 2 {
                            crate::parser::expand_visitor::defined_macro_names(
                                expr,
                                &mut procedural,
                            );
                        }
                        // Including the ones the expander defined where they were made
                        let made = core::mem::take(&mut many_expander.defined_procedural);
                        if pass < 2 {
                            procedural.extend(made.iter().map(|x| x.0));
                            name_spans.extend(made);
                        }
                        // A definition stays in the form until the kernel's last pass, so later
                        // rounds see it again. One the form wrote itself is a written macro.
                        procedural.retain(|x| {
                            !form_defined.contains(x) && !info[index].procedural.contains(x)
                        });

                        // A name the form defines twice, as either kind of macro
                        let mut repeated = None;
                        let mut once = FxHashSet::default();
                        for name in defined.iter().chain(procedural.iter()) {
                            if !once.insert(*name) {
                                repeated = Some(*name);
                            }
                        }

                        defined.extend(
                            procedural
                                .into_iter()
                                .filter(|x| !defined.contains(x))
                                .collect::<Vec<_>>(),
                        );
                        form_defined.extend(defined.iter().copied());
                        changed |= !defined.is_empty();

                        if !defined.is_empty() {
                            last_defining = last_defining.max(Some(index));
                        }

                        // Like a written macro, a macro defined by the module's macros can only be
                        // defined once. The error points at the second definition.
                        for name in defined.iter().chain(repeated.iter()) {
                            let written = info
                                .iter()
                                .find(|x| x.procedural.contains(name))
                                .map(|x| x.span)
                                .or_else(|| written_rule_spans.get(name).copied());

                            if written.is_some()
                                || self.local_macros.contains(name)
                                || generated.contains(name)
                                || repeated == Some(*name)
                            {
                                // Point at where the form is written, since its expansion has the
                                // template's spans
                                let at = written
                                    .filter(|written| written.start() > info[index].span.start())
                                    .or_else(|| name_spans.get(name).copied())
                                    .unwrap_or(span);
                                stop!(BadSyntax => format!("Macro re defined within the top level definition: {name}"); at);
                            }
                        }

                        // A macro the module defines hides an imported one
                        for overlay in many_expander.overlays.iter_mut() {
                            for name in &defined {
                                overlay.map.in_scope_macros.remove(name);
                                overlay.map.provided_kernel_macros.remove(name);
                            }
                        }

                        generated.extend(defined);

                        if !changed {
                            break;
                        }
                    }

                    if has_phase1_require(&ast[index]) {
                        let mut forms = vec![ast.remove(index)];
                        lift_phase1_requires(&mut forms);
                        let span = info[index].span;
                        let count = forms.len();
                        ast.splice(index..index, forms);
                        info.splice(index..=index, vec![FormInfo::from_macro(span); count]);
                        if let Some(last) = last_defining.as_mut().filter(|x| **x >= index) {
                            *last += count - 1;
                        }
                        next = index;
                        continue;
                    }
                    if has_require(&ast[index]) {
                        if let Some(forms) = begin_forms(&mut ast[index]) {
                            check_begin_definitions(&forms)?;
                            let count = forms.len();
                            let before = forms.iter().take_while(|x| !has_require(x)).count();
                            let span = info[index].span;
                            ast.splice(index..=index, forms);
                            let made = (0..count).map(|i| FormInfo {
                                expanded: i < before,
                                ..FormInfo::from_macro(span)
                            });
                            info.splice(index..=index, made);
                            if let Some(last) = last_defining.as_mut().filter(|x| **x >= index) {
                                *last += count - 1;
                            }
                        }
                        next = index;
                    }
                }

                if found.is_some() {
                    break;
                }
                pass += 1;
            }

            let Some(index) = found else {
                // Last, so provide specs see the module's macros and definitions
                let defined: Vec<InternedString> = collect_globals(
                    &ast.iter()
                        .filter(|x| !is_builtin_import(x))
                        .cloned()
                        .collect::<Vec<_>>(),
                )
                .into_iter()
                .chain(generated.iter().copied())
                .chain(self.local_macros.iter().copied())
                .chain(info.iter().flat_map(|x| x.procedural.iter().copied()))
                .collect();
                crate::parser::expand_visitor::record_module_bindings(
                    module_name.into(),
                    crate::parser::expand_visitor::ModuleBindings {
                        own: defined.iter().copied().collect(),
                        imports: FxHashMap::default(),
                    },
                );
                crate::parser::expand_visitor::record_defined_names(module_name.into(), defined);
                // A template's provide of what its require imported provides it by its name
                let written = ast
                    .iter_mut()
                    .filter_map(ExprKind::list_mut)
                    .filter(|x| x.first_ident() == Some(&*PROVIDE));
                for provide in provides
                    .iter_mut()
                    .filter_map(ExprKind::list_mut)
                    .chain(written)
                {
                    for spec in provide.args.iter_mut().skip(1) {
                        let alias = spec.atom_syntax_object().and_then(|x| {
                            Some((
                                crate::parser::expand_visitor::template_import_alias(
                                    x,
                                    &template_imports,
                                )?,
                                *x.ty.identifier()?,
                            ))
                        });
                        if let Some((alias, name)) = alias {
                            *spec = ExprKind::List(List::new(thin_vec![
                                ExprKind::atom("#%provide-as"),
                                ExprKind::atom(alias),
                                ExprKind::atom(name)
                            ]));
                        }
                    }
                }
                crate::parser::expand_visitor::rename_template_imports(&mut ast, &template_imports);
                // What their transformers ask is answered here, by the expander
                let mut answerer = ProvideAnswerer {
                    module: module_name,
                };
                many_expander.answer_with(&mut answerer);
                for expr in provides.iter_mut() {
                    many_expander.expand(expr)?;
                }
                break;
            };

            let ExprKind::Require(mut require) = ast.remove(index) else {
                unreachable!()
            };
            info.remove(index);
            if let Some(last) = last_defining.as_mut().filter(|x| **x > index) {
                *last -= 1;
            }
            split_for_syntax(&mut require);
            // Its specs are expanded by an expander of their own, with this builder answering
            // what their transformers ask
            state = Some(many_expander.into_state());
            let mut specs = Vec::new();
            {
                let macros = self.macro_map.clone();
                let builtin_modules = self.builtin_modules.clone();
                let mut kernel = self.kernel.take();
                let overlays = language_last(
                    required_macros
                        .iter_mut()
                        .map(|x| RequiredMacroMap {
                            map: x,
                            changed: false,
                        })
                        .collect::<Vec<_>>(),
                );
                let mut expander =
                    crate::parser::expand_visitor::Expander::for_specs(&macros, overlays, globals)
                        .with_kernel(
                            crate::parser::expand_visitor::KernelExpander::in_environment(
                                kernel.as_mut(),
                                builtin_modules,
                                module_name,
                            ),
                        )
                        .with_state(state.take())
                        .with_variables(&variables)
                        .with_template_imports(&template_imports)
                        .with_answerer(self);
                let mut result = Ok(());
                for spec in require.modules.iter() {
                    let mut spec = spec.clone();
                    result = expander.expand(&mut spec);
                    if result.is_err() {
                        break;
                    }
                    flatten_require_specs(spec, &mut specs);
                }
                state = Some(expander.into_state());
                *self.kernel = kernel;
                result?;
            }
            require.modules = specs;
            resume = index;
            // Later forms are expanded again with its macros
            pass = pass.min(1);

            let start = self.require_objects.len();
            for spec in &require.modules {
                let require_object = self.parse_require_object(&home, &require, spec)?;
                self.require_objects.push(require_object);
            }
            let mut code = self.load_requires(start)?;
            self.late_exprs.append(&mut code);
            self.resolve_require_ops()?;
            let added = self.require_objects[start..].to_vec();
            template_imports.extend(
                added
                    .iter()
                    .flat_map(|x| x.template_imports.iter().cloned()),
            );
            for require_object in added.iter().filter(|x| !x.for_syntax) {
                if let Some(module) = self
                    .compiled_modules
                    .compiled_modules
                    .get(require_object.path.get_path().as_ref())
                {
                    variables.extend(imported_variables(
                        self.kernel.as_ref(),
                        require_object,
                        module,
                    ));
                }
            }

            let shadowing: FxHashSet<InternedString> =
                own_names.iter().chain(generated.iter()).copied().collect();
            self.record_imports(&added, &mut imported, &mut explicit, &shadowing)?;

            let phase1_tag = crate::memory_profile::stage(crate::memory_profile::PHASE1);
            if let Some((imports, for_syntax, for_syntax_prefixes)) =
                self.phase1_requires(&added, &mut instantiated)?
            {
                if !imports.is_empty() || !for_syntax.is_empty() {
                    self.kernel.as_mut().unwrap().load_syntax_transformers(
                        &mut Vec::new(),
                        module_name.to_owned(),
                        &imports,
                        for_syntax,
                        for_syntax_prefixes,
                    )?;
                }
            }
            drop(phase1_tag);

            let before = required_macros.len();
            self.require_macros(
                &added,
                &shadowing,
                &mut mangled_asts,
                &mut required_macros,
                &mut downstream,
                &mut downstream_builtins,
            );
            _procedural.add_names(
                required_macros[before..]
                    .iter()
                    .flat_map(|x| x.provided_kernel_macros.keys().copied()),
            );
        }

        self.local_macros.extend(generated);

        // Like in Racket, a name can only be defined once, as either a value or a macro
        let mut macros: FxHashSet<InternedString> = self.local_macros.iter().copied().collect();
        info.iter()
            .for_each(|x| macros.extend(x.procedural.iter().copied()));
        for form in ast.iter().filter(|x| !is_builtin_import(x)) {
            if let Some(name) = collect_globals(core::slice::from_ref(form))
                .into_iter()
                .find(|x| macros.contains(x))
            {
                stop!(BadSyntax => format!("define: identifier already defined as a macro: {name}");
                    crate::parser::span_visitor::get_span(form));
            }
        }

        // TODO: Check HERE for whether there are more requires than were previously found.
        // If so, we should go back and compile the module again

        // Its own and imported variables spelled like core forms
        let core_spelled: Vec<InternedString> = variables
            .iter()
            .copied()
            .filter(|x| steel_parser::ast::CoreForm::is_core_spelling(*x))
            .collect();
        for expr in &mut ast {
            lower_entire_ast_binding(expr, &core_spelled)?;
            FlattenBegin::flatten(expr);
        }

        // And then finally, expand the keyword arguments
        for expr in &mut ast {
            crate::parser::expand_visitor::strip_loaded_procedural_definitions(expr);
            crate::parser::expand_visitor::expand_keyword_arguments(expr)?;
        }

        for provide in provides.iter_mut().filter_map(ExprKind::list_mut) {
            let args = core::mem::take(&mut provide.args);
            provide.args = self.filter_out_for_syntax_provides(args)?;
        }

        // Collect the provides the expansion made along with the written ones, before sorting
        {
            self.source_ast = ast;
            self.provides = provides;

            self.collect_provides()?;

            provides = core::mem::take(&mut self.provides);
            ast = core::mem::take(&mut self.source_ast);
        }

        // `(#%provide-as name exported)` provides the name as another. The provide forms in
        // kernel.scm expand to it, once the module is expanded like Racket's provide transformers.
        // An imported macro is provided from the module that defines it, under the new name.
        let mut renamed_reexports = Vec::new();
        for provide in provides.iter_mut().filter_map(ExprKind::list_mut) {
            let mut expanded = ThinVec::new();
            for spec in core::mem::take(&mut provide.args) {
                let Some(l) = spec.list().filter(|x| {
                    x.first_ident()
                        .is_some_and(|x| x.resolve() == "#%provide-as")
                }) else {
                    expanded.push(spec);
                    continue;
                };
                let names = match l.args.as_slice() {
                    [_, name, exported] => name.atom_identifier().zip(exported.atom_identifier()),
                    _ => None,
                };
                let Some((name, &exported)) = names else {
                    stop!(BadSyntax => "#%provide-as expects a name and the name to provide it as"; spec.span());
                };
                if !self.macro_map.contains_key(name) && !self.local_macros.contains(name) {
                    if let Some(mut reexport) = self.reexport(name) {
                        reexport.provided = exported;
                        renamed_reexports.push(reexport);
                        continue;
                    }
                }
                // Its own macro, or one a require brings in
                let imported_macro = self
                    .require_objects
                    .iter()
                    .filter(|x| !x.for_syntax)
                    .filter_map(|x| {
                        let module = self
                            .compiled_modules
                            .compiled_modules
                            .get(x.path.get_path().as_ref())?;
                        Some((x, module))
                    })
                    .any(|(x, module)| {
                        imported_names(x, module).iter().any(|(local, original)| {
                            local == name && module.macro_map.contains_key(original)
                        })
                    });
                if self.macro_map.contains_key(name) || imported_macro {
                    // A macro that passes its use on to the macro of the name
                    let rest = ExprKind::atom("rest");
                    let pattern = List::new_maybe_improper(
                        thin_vec![ExprKind::atom("_"), rest.clone()],
                        true,
                    );
                    let template =
                        List::new_maybe_improper(thin_vec![ExprKind::atom(*name), rest], true);
                    let mut alias = SteelMacro::parse_from_ast_macro(Box::new(Macro::new(
                        ExprKind::atom(exported),
                        Box::new(SyntaxRules::new(
                            ThinVec::new(),
                            thin_vec![PatternPair::new(pattern.into(), template.into()).map_err(
                                |x| {
                                    crate::rerrs::SteelErr::new(
                                        crate::rerrs::ErrorKind::BadSyntax,
                                        x.to_string(),
                                    )
                                },
                            )?],
                            SyntaxObject::default(Datum::SyntaxRules),
                        )),
                        SyntaxObject::default(Datum::DefineSyntax),
                    )))?;
                    alias.mark_definition_resolved(&self.name.to_string_lossy());
                    Arc::make_mut(&mut self.macro_map).insert(exported, alias);
                    self.local_macros.insert(exported);
                } else {
                    ast.push(ExprKind::Define(Box::new(Define::new(
                        ExprKind::atom(exported),
                        ExprKind::atom(*name),
                        SyntaxObject::default(Datum::Define),
                    ))));
                }
                own_names.insert(exported);
                expanded.push(ExprKind::atom(exported));
            }
            provide.args = expanded;
        }
        drop_uncontracted_duplicates(&mut provides);

        // A procedural macro provided by name is provided for syntax
        if let Some(defined) = self
            .kernel
            .as_ref()
            .and_then(|kernel| kernel.exported_defmacros(self.name.to_str().unwrap()))
        {
            for provide in provides.iter_mut() {
                if let ExprKind::List(l) = provide {
                    let (macros, rest): (Vec<_>, Vec<_>) = l
                        .args
                        .drain(1..)
                        .partition(|x| x.atom_identifier().is_some_and(|x| defined.contains(x)));

                    l.args.extend(rest);
                    self.provides_for_syntax.extend(macros);
                }
            }
        }

        // A macro the module imports and provides by name is provided from the module that
        // defines it
        let mut reexports = renamed_reexports;

        for provide in provides.iter_mut() {
            let ExprKind::List(l) = provide else {
                continue;
            };

            l.args.retain(|x| {
                let name = match x {
                    ExprKind::List(l) if l.first_ident() == Some(&*FOR_SYNTAX) => l.second_ident(),
                    x => x.atom_identifier(),
                };

                let Some(name) = name.filter(|x| !own_names.contains(*x)) else {
                    return true;
                };

                match self.reexport(name) {
                    Some(reexport) => {
                        reexports.push(reexport);
                        false
                    }
                    None => true,
                }
            });
        }

        let mut for_syntax = Vec::new();

        for provide in core::mem::take(&mut self.provides_for_syntax) {
            let name = provide
                .atom_identifier()
                .filter(|x| !own_names.contains(*x));

            match name.and_then(|name| self.reexport(name)) {
                Some(reexport) => reexports.push(reexport),
                None => for_syntax.push(provide),
            }
        }

        self.provides_for_syntax = for_syntax;

        // Put the mangled asts at the top
        // then include the ast there
        // mangled_asts.append(&mut ast);

        for expr in mangled_asts.iter_mut() {
            lower_entire_ast(expr)?;

            FlattenBegin::flatten(expr);
        }

        mangled_asts.append(&mut ast);

        // TODO: @Matt: 7/3/25
        // Re-exporting macros needs to work here
        let mut module = CompiledModule::new(
            self.name.clone(),
            provides,
            self.require_objects.clone(),
            self.provides_for_syntax
                .iter()
                .map(|x| *x.atom_identifier().unwrap())
                .collect(),
            // core::mem::take(&mut self.macro_map),
            self.macro_map.clone(),
            mangled_asts,
            downstream,
            downstream_builtins,
        );

        module.set_emitted(true);
        module.own_macros = self.local_macros.clone();
        module.reexports = reexports;

        // Cache it
        if !loaded_syntax_transformers
            && module.provides_for_syntax.is_empty()
            && self.local_macros.is_empty()
            && module.get_provides().iter().all(|x| {
                if let ExprKind::List(l) = x {
                    let mut iter = l.args.iter();
                    iter.next();

                    for provide in iter {
                        if let Some(ident) = provide.atom_identifier() {
                            if self.local_macros.contains(ident) {
                                return false;
                            }
                        } else {
                            return false;
                        }
                    }

                    return true;
                }

                true
            })
        {
            // Remove the unused defines since this module
            // won't need to reference these later from any macros
            {
                let provided = module
                    .get_provides()
                    .iter()
                    .filter_map(|provide| provide.list())
                    .flat_map(|provide| provide.args.iter().skip(1))
                    .filter_map(|name| name.atom_identifier().copied())
                    .collect();
                let mut sem = SemanticAnalysis::new(&mut module.ast);
                sem.remove_unused_define_imports(&provided);
            }

            // TODO: Revisit with some caching later
            // self.compiled_modules.cache_module(&module.name, &module);
        }

        let result = module.to_top_level_module(
            &self.compiled_modules.compiled_modules,
            self.global_macro_map,
        )?;

        self.compiled_modules
            .compiled_modules
            .insert(self.name.clone(), module);

        Ok(result)
    }

    fn extract_macro_defs(&mut self) -> Result<()> {
        // Probably don't have more than 128 macros in a module, but who knows?
        // let mut macro_indices = SmallVec::<[usize; 128]>::new();

        // let exprs = core::mem::take(&mut self.source_ast);

        lift_macro_defs_from_begins(&mut self.source_ast)?;

        let mut error = None;
        let mut procedural = FxHashSet::default();

        self.source_ast.retain_mut(|expr| {
            // A procedural macro defined twice, or also defined as a syntax-rules macro
            if let ExprKind::List(l) = expr {
                if l.is_define_syntax() {
                    if let Some(name) = crate::parser::expand_visitor::procedural_macro_name(l) {
                        if (self.local_macros.contains(&name) || !procedural.insert(name))
                            && error.is_none()
                        {
                            error = Some(
                                crate::rerrs::SteelErr::new(
                                    crate::rerrs::ErrorKind::BadSyntax,
                                    format!(
                                        "Macro re defined within the top level definition: {name}"
                                    ),
                                )
                                .with_span(l.location),
                            );
                        }
                    }
                }
            }

            if let ExprKind::Macro(_) = expr {
                // Replace with dummy begin value so we don't have to copy
                // everything other for every macro definition
                let mut taken_expr = ExprKind::Begin(Box::new(Begin::new(
                    Vec::new(),
                    SyntaxObject::default(Datum::Begin),
                )));

                core::mem::swap(expr, &mut taken_expr);

                if let ExprKind::Macro(m) = taken_expr {
                    match SteelMacro::parse_from_ast_macro(m) {
                        Ok(mut generated_macro) => {
                            // Its free names refer to the module's globals
                            generated_macro.mark_definition_resolved(&self.name.to_string_lossy());
                            let name = generated_macro.name();

                            let name = *name;

                            // Like a variable, a macro can only be defined once in a module
                            if !self.local_macros.insert(name) || procedural.contains(&name) {
                                if error.is_none() {
                                    error = Some(crate::rerrs::SteelErr::new(
                                        crate::rerrs::ErrorKind::BadSyntax,
                                        format!(
                                            "Macro re defined within the top level definition: {name}"
                                        ),
                                    )
                                    .with_span(generated_macro.span()));
                                }

                                return false;
                            }

                            crate::parser::expand_visitor::define_macro(
                                Arc::make_mut(&mut self.macro_map),
                                name,
                                generated_macro,
                            );
                        }
                        Err(e) => {
                            if error.is_none() {
                                error = Some(e);
                            }
                            // error = Some(e);
                            return false;
                        }
                    }
                } else {
                    unreachable!();
                }

                return false;
            }

            true
        });

        if let Some(e) = error {
            return Err(e);
        }

        Ok(())
    }

    // Takes out the (for-syntax) forms from the provides
    fn filter_out_for_syntax_provides(
        &mut self,
        exprs: ThinVec<ExprKind>,
    ) -> Result<ThinVec<ExprKind>> {
        let mut normal_provides = ThinVec::new();

        for expr in exprs {
            match &expr {
                ExprKind::Atom(_) => {
                    if expr.atom_identifier().is_none() {
                        stop!(TypeMismatch => "provide expects either an identifier or a (for-syntax <ident>)"; expr.span())
                    }

                    normal_provides.push(expr);
                }
                // What a provide spec's macro expands to can be several specs
                ExprKind::List(l)
                    if l.first()
                        .and_then(ExprKind::atom_syntax_object)
                        .is_some_and(|x| steel_parser::ast::CoreForm::Begin.is(&x.ty))
                        || l.first_ident()
                            .is_some_and(|x| x.resolve() == "#%provide-specs") =>
                {
                    let specs = l.args[1..].iter().cloned().collect();
                    normal_provides.extend(self.filter_out_for_syntax_provides(specs)?);
                }
                ExprKind::List(l) => {
                    if let Some(for_syntax) = l.first_ident() {
                        match *for_syntax {
                            x if x == *FOR_SYNTAX => {
                                if l.args.len() != 2 {
                                    stop!(ArityMismatch => "provide expects a single identifier in the (for-syntax <ident>)"; l.location)
                                }

                                if l.args[1].atom_identifier().is_none() {
                                    stop!(TypeMismatch => "provide expects a single identifier in the (for-syntax <ident>)"; l.location)
                                }

                                // Collect the for syntax expressions
                                // TODO -> remove this clone
                                self.provides_for_syntax.push(l.args[1].clone());
                            }
                            x if x == *REQUIRE_IDENT_SPEC => {
                                normal_provides.push(expr);
                            }
                            // x if x == *CONTRACT_OUT || x == *REQUIRE_IDENT_SPEC => {
                            //     normal_provides.push(expr);
                            // }
                            _ => {
                                normal_provides.push(expr);
                                // stop!(TypeMismatch => "provide expects either an identifier, (for-syntax <ident>), or (contract/out ...)")
                            }
                        }
                    } else {
                        stop!(TypeMismatch => "provide expects either an identifier or a (for-syntax <ident>)"; l.location)
                    }
                }
                ExprKind::Begin(b) => {
                    let specs = b.exprs.iter().cloned().collect();
                    normal_provides.extend(self.filter_out_for_syntax_provides(specs)?);
                }
                _ => {
                    stop!(TypeMismatch => "provide expects either a (for-syntax <ident>) or an ident"; expr.span())
                }
            }
        }

        Ok(normal_provides)
    }

    // TODO -> collect (provide (for-syntax ...))
    // I think these will already be collected for the macro, however I think for syntax should be found earlier
    // Otherwise the macro expansion will not be able to understand it
    fn collect_provides(&mut self) -> Result<()> {
        // let now = crate::time::Instant::now();

        let mut non_provides = Vec::with_capacity(self.source_ast.len());
        let exprs = core::mem::take(&mut self.source_ast);

        fn walk(
            module_builder: &mut ModuleBuilder,
            exprs: Vec<ExprKind>,
            non_provides: &mut Vec<ExprKind>,
        ) -> Result<()> {
            for mut expr in exprs {
                match &mut expr {
                    ExprKind::List(l) => {
                        if let Some(provide) = l.first_ident() {
                            if *provide == *PROVIDE {
                                // Provides nothing
                                if l.len() == 1 {
                                    continue;
                                }

                                // Swap out the value inside the list
                                let args = core::mem::take(&mut l.args);

                                let filtered =
                                    module_builder.filter_out_for_syntax_provides(args)?;

                                l.args = filtered;

                                module_builder.provides.push(expr);

                                continue;
                            }
                        }
                    }
                    ExprKind::Begin(b) => {
                        let exprs = core::mem::take(&mut b.exprs);

                        // Reserve capacity for these to be moved to the top level
                        non_provides.reserve(exprs.len());

                        walk(module_builder, exprs, non_provides)?;
                    }
                    _ => {}
                }

                non_provides.push(expr);
            }

            Ok(())
        }

        walk(self, exprs, &mut non_provides)?;

        self.source_ast = non_provides;

        // log::debug!(target: "pipeline_time", "Collecting provides time: {:?}", now.elapsed());

        Ok(())
    }

    fn parse_require_object(
        &mut self,
        home: &Option<PathBuf>,
        r: &crate::parser::ast::Require,
        atom: &ExprKind,
    ) -> Result<RequireObject> {
        self.parse_require(home, r, atom, true)
    }

    fn parse_require(
        &mut self,
        home: &Option<PathBuf>,
        r: &crate::parser::ast::Require,
        atom: &ExprKind,
        hygiene: bool,
    ) -> Result<RequireObject> {
        let mut object = RequireObjectBuilder::default();
        object.span = match crate::parser::span_visitor::get_span(atom) {
            span if span.source_id().is_some() => span,
            _ => r.location.span,
        };

        self.parse_require_object_inner(home, r, atom, &mut object)?;

        // A template's module path or rename target binds only for the template's identifiers
        if hygiene && !object.for_syntax {
            let mut targets = Vec::new();
            rename_targets(atom, &mut targets);
            match template_path(atom) {
                Some(scopes) => {
                    let prefix = template_prefix(&self.name, self.main);
                    object.ops.push(RequireOp::Prefix(prefix.clone()));
                    let written: Vec<_> = targets
                        .iter()
                        .filter(|x| !x.scopes.introduced())
                        .filter_map(|x| x.ty.identifier().copied())
                        .map(|x| ((prefix.clone() + x.resolve()).into(), x))
                        .collect();
                    if !written.is_empty() {
                        object.ops.push(RequireOp::Rename(written));
                    }
                    let inner = object.prefix.take().unwrap_or_default();
                    object.prefix = Some(prefix.clone() + &inner);
                    object.template.push((prefix, scopes));
                }
                None => {
                    for target in targets.iter().filter(|x| x.scopes.introduced()) {
                        let Some(name) = target.ty.identifier().copied() else {
                            continue;
                        };
                        let prefix = template_prefix(&self.name, self.main);
                        object.ops.push(RequireOp::Rename(vec![(
                            name,
                            (prefix.clone() + name.resolve()).into(),
                        )]));
                        object
                            .template
                            .push((prefix, target.scopes.introductions()));
                    }
                }
            }
        }

        object.build()
    }

    // TODO: Recursively crunch the requires to gather up the necessary information
    fn parse_require_object_inner(
        &mut self,
        home: &Option<PathBuf>,
        r: &crate::parser::ast::Require,
        atom: &ExprKind,
        require_object: &mut RequireObjectBuilder,
    ) -> Result<()> {
        log::info!("Parsing require object from: {:?}", self.name);
        match atom {
            ExprKind::Atom(Atom {
                syn:
                    SyntaxObject {
                        ty: Datum::StringLiteral(s),
                        span,
                        ..
                    },
            }) => {
                if require_object.path.is_some() {
                    stop!(Generic => "require object only expects one path!")
                }

                let (path, found) = resolve_require_spec(
                    &self.name,
                    self.custom_builtins,
                    self.module_resolvers,
                    &self.builtin_modules,
                    self.search_dirs,
                    home,
                    s.resolve(),
                    *span,
                )?;
                if let (PathOrBuiltIn::Path(current), Some((found, spec))) = (&path, found) {
                    self.origins
                        .record(&self.name, self.main, found, &spec, current);
                }
                require_object.spec = Some(s.resolve().to_string());
                require_object.path = Some(path);
            }

            // TODO: Requires with qualifiers, that aren't just for-syntax
            // Perhaps like:
            // (with-prefix <xyz>)
            ExprKind::List(l) => {
                match l.first_ident() {
                    // From kernel.scm's specs: the module, then each spec's operation, innermost first
                    Some(x) if x.resolve() == "#%require-spec" => {
                        let Some(path) = l.args.get(1) else {
                            stop!(BadSyntax => "#%require-spec expects a module"; l.location);
                        };
                        self.parse_require_object_inner(home, r, path, require_object)?;

                        require_ops(&l.args[2..], require_object)?;
                    }

                    // A require for transformer code, which gets a phase 1 instance of the module
                    Some(x) if *x == *FOR_SYNTAX => {
                        if l.args.len() != 2 {
                            stop!(BadSyntax => "for-syntax expects one module to require"; l.location);
                        }
                        self.parse_require_object_inner(home, r, &l.args[1], require_object)?;
                        if require_object.for_syntax {
                            stop!(BadSyntax => "for-syntax: only phase 1 requires are supported"; l.location);
                        }
                        require_object.for_syntax = true;
                    }
                    _ => {
                        stop!(BadSyntax => not_a_require_spec(atom); l.location)
                    }
                }
            }

            unknown => {
                stop!(Generic => format!("require object expected a string literal referring to a file/module, found: {}", unknown); atom.span())
            }
        }

        Ok(())
    }

    fn collect_requires(&mut self) -> Result<()> {
        // unimplemented!()

        let mut exprs_without_requires = Vec::new();
        let exprs = core::mem::take(&mut self.source_ast);

        let home = cogs_home();

        // Requires after a module's first other form are handled in order by the expansion
        let mut in_body = false;

        fn walk(
            module_builder: &mut ModuleBuilder,
            home: &Option<PathBuf>,
            exprs_without_requires: &mut Vec<ExprKind>,
            exprs: Vec<ExprKind>,
            in_body: &mut bool,
        ) -> Result<()> {
            for expr in exprs {
                match expr {
                    ExprKind::Require(r) if *in_body => {
                        exprs_without_requires.push(ExprKind::Require(r))
                    }
                    // Include require/for-syntax here
                    // This way we have some understanding of what dependencies a file has
                    ExprKind::Require(mut r) => {
                        split_for_syntax(&mut r);
                        // A spec that's a macro use is expanded where the require is, by the
                        // module's expansion
                        if !r.modules.iter().all(is_require_spec) {
                            exprs_without_requires.push(ExprKind::Require(r));
                            continue;
                        }
                        let mut specs = Vec::new();
                        for spec in &r.modules {
                            flatten_require_specs(spec.clone(), &mut specs);
                        }
                        for atom in &specs {
                            let require_object =
                                module_builder.parse_require_object(home, &r, atom)?;

                            module_builder.require_objects.push(require_object);
                        }
                    }
                    ExprKind::Begin(b) => walk(
                        module_builder,
                        home,
                        exprs_without_requires,
                        b.exprs,
                        in_body,
                    )?,
                    _ => {
                        let provide = expr
                            .list()
                            .is_some_and(|x| x.first_ident() == Some(&*PROVIDE));
                        if !module_builder.main && !provide && !is_builtin_import(&expr) {
                            *in_body = true;
                        }
                        exprs_without_requires.push(expr)
                    }
                }
            }

            Ok(())
        }

        walk(
            self,
            &home,
            &mut exprs_without_requires,
            exprs,
            &mut in_body,
        )?;

        self.source_ast = exprs_without_requires;
        Ok(())
    }

    #[allow(clippy::too_many_arguments)]
    fn new_built_in(
        name: PathBuf,
        input: Cow<'static, str>,
        compiled_modules: &'a mut CompiledModuleCache,
        visited: &'a mut FxHashSet<PathBuf>,
        file_metadata: &'a mut crate::HashMap<PathBuf, SystemTime>,
        sources: &'a mut Sources,
        kernel: &'a mut Option<Kernel>,
        builtin_modules: ModuleContainer,
        global_macro_map: &'a FxHashMap<InternedString, SteelMacro>,
        custom_builtins: &'a HashMap<String, String>,
        module_resolvers: &'a Resolvers,
        prelude_string: &'a str,
        origins: &'a mut ModuleOrigins,
    ) -> Result<Self> {
        ModuleBuilder::raw(
            name,
            compiled_modules,
            visited,
            file_metadata,
            sources,
            kernel,
            builtin_modules,
            global_macro_map,
            custom_builtins,
            &[],
            module_resolvers,
            false,
            prelude_string,
            origins,
        )
        .parse_builtin(input)
    }

    fn new_from_path(
        name: PathBuf,
        compiled_modules: &'a mut CompiledModuleCache,
        visited: &'a mut FxHashSet<PathBuf>,
        file_metadata: &'a mut crate::HashMap<PathBuf, SystemTime>,
        sources: &'a mut Sources,
        kernel: &'a mut Option<Kernel>,
        builtin_modules: ModuleContainer,
        global_macro_map: &'a FxHashMap<InternedString, SteelMacro>,
        custom_builtins: &'a HashMap<String, String>,
        search_dirs: &'a [PathBuf],
        module_resolvers: &'a Resolvers,
        prelude_string: &'a str,
        origins: &'a mut ModuleOrigins,
    ) -> Result<Self> {
        ModuleBuilder::raw(
            name,
            compiled_modules,
            visited,
            file_metadata,
            sources,
            kernel,
            builtin_modules,
            global_macro_map,
            custom_builtins,
            search_dirs,
            module_resolvers,
            module_resolvers.loader.is_none(),
            prelude_string,
            origins,
        )
        .parse_from_path()
    }

    fn raw(
        name: PathBuf,
        compiled_modules: &'a mut CompiledModuleCache,
        visited: &'a mut FxHashSet<PathBuf>,
        file_metadata: &'a mut crate::HashMap<PathBuf, SystemTime>,
        sources: &'a mut Sources,
        kernel: &'a mut Option<Kernel>,
        builtin_modules: ModuleContainer,
        global_macro_map: &'a FxHashMap<InternedString, SteelMacro>,
        custom_builtins: &'a HashMap<String, String>,
        search_dirs: &'a [PathBuf],
        module_resolvers: &'a Resolvers,
        canonicalize: bool,
        prelude_string: &'a str,
        origins: &'a mut ModuleOrigins,
    ) -> Self {
        // println!("New module found: {:?}", name);

        let name = if canonicalize {
            try_canonicalize(name)
        } else {
            name
        };

        ModuleBuilder {
            name,
            main: false,
            for_syntax_only: false,
            compiled_module: false,
            late_exprs: Vec::new(),
            local_macros: FxHashSet::default(),
            source_ast: Vec::new(),
            // TODO: This used to be empty
            macro_map: Default::default(),
            require_objects: Vec::new(),
            provides: Vec::new(),
            provides_for_syntax: Vec::new(),
            compiled_modules,
            visited,
            file_metadata,
            sources,
            kernel,
            builtin_modules,
            global_macro_map,
            custom_builtins,
            search_dirs,
            module_resolvers,
            prelude_string,
            origins,
        }
    }

    fn parse_builtin(mut self, input: Cow<'static, str>) -> Result<Self> {
        #[cfg(feature = "profiling")]
        let now = crate::time::Instant::now();

        let id = self
            .sources
            .add_source(input.clone(), Some(self.name.clone()));

        let parsed = Parser::new_from_source(&input, self.name.clone(), Some(id))
            .without_lowering()
            .map(|x| x.and_then(lower_macro_and_require_definitions))
            .collect::<core::result::Result<Vec<_>, ParseError>>()?;

        // Steel's own modules are written in the stdlib's language, so they import it like
        // any module does. Modules from elsewhere had the prelude put in front already.
        let name = self.name.to_str();
        self.source_ast = if name != Some(STDLIB_MODULE)
            && BUILT_INS.iter().any(|(module, _)| Some(*module) == name)
        {
            let mut exprs = Parser::new(STDLIB_REQUIRE, SourceId::none())
                .without_lowering()
                .map(|x| x.and_then(lower_macro_and_require_definitions))
                .collect::<core::result::Result<Vec<_>, ParseError>>()?;
            exprs.extend(parsed);
            exprs
        } else {
            parsed
        };

        #[cfg(feature = "profiling")]
        log::debug!(target: "pipeline_time", "Parsing: {:?} - {:?}", self.name, now.elapsed());

        // self.source_ast.pretty_print();

        Ok(self)
    }

    fn parse_from_path(mut self) -> Result<Self> {
        log::info!("Opening: {:?}", self.name);
        let mut exprs = String::new();
        let attempting = |err| {
            let mut err = crate::SteelErr::from(err);
            err.prepend_message(&format!("Attempting to load module from: {:?}", self.name));
            err
        };

        // From the loader if there is one, else the file system
        if let Some(loader) = &self.module_resolvers.loader {
            exprs = loader.read(&self.name.to_string_lossy()).map_err(attempting)?;
            let modified = self.module_resolvers.stamp(&self.name).map_err(attempting)?;
            self.file_metadata.insert(self.name.clone(), modified);
        } else {
            let mut file = std::fs::File::open(&self.name).map_err(attempting)?;
            self.file_metadata
                .insert(self.name.clone(), file.metadata()?.modified()?);
            file.read_to_string(&mut exprs)?;
        }

        let mut expressions = Parser::new(self.prelude_string, SourceId::none())
            .without_lowering()
            .map(|x| x.and_then(lower_macro_and_require_definitions))
            .collect::<core::result::Result<Vec<_>, ParseError>>()?;

        let id = self.sources.add_source(exprs, Some(self.name.clone()));

        {
            // Fetch the exprs after adding them to the sources
            // We did _just_ add it, so its fine to unwrap
            let guard = &self.sources.sources;

            let exprs = guard.get(id).unwrap();

            let mut parsed = Parser::new_from_source(exprs, self.name.clone(), Some(id))
                .without_lowering()
                .map(|x| x.and_then(lower_macro_and_require_definitions))
                .collect::<core::result::Result<Vec<_>, ParseError>>()?;

            expressions.append(&mut parsed);

            self.source_ast = expressions;
        }

        Ok(self)
    }
}

#[cfg(test)]
impl ModuleManager {
    /// What `save` leaves out, and each compiled module's require templates
    pub(crate) fn unsaved_state(&self) -> Vec<(String, String)> {
        let mut out = vec![
            (
                "file_metadata".to_string(),
                self.file_metadata.len().to_string(),
            ),
            // `visited` is left out: every compile clears it on entry
            (
                "rollback_metadata".to_string(),
                self.rollback_metadata.len().to_string(),
            ),
            (
                "rollback_deferred".to_string(),
                self.rollback_deferred.len().to_string(),
            ),
            (
                "custom_builtins".to_string(),
                self.custom_builtins.len().to_string(),
            ),
            (
                "module_resolvers".to_string(),
                self.module_resolvers.sources.len().to_string(),
            ),
            (
                "cache_dir".to_string(),
                self.compiled_modules.cache_dir.is_some().to_string(),
            ),
        ];
        let mut modules: Vec<_> = self.compiled_modules.compiled_modules.iter().collect();
        modules.sort_by(|a, b| a.0.cmp(b.0));
        for (path, module) in modules {
            for (i, require) in module.require_objects.iter().enumerate() {
                if require.template.is_empty() && require.template_imports.is_empty() {
                    continue;
                }
                out.push((
                    format!("{} require {i}", path.display()),
                    format!("{:?} {:?}", require.template, require.template_imports),
                ));
            }
        }
        out
    }
}

#[cfg(test)]
mod resolve_require_spec_tests {
    use super::*;

    fn src(dir: &str) -> PathBuf {
        Path::new(env!("CARGO_MANIFEST_DIR")).join("src").join(dir)
    }

    fn resolve(
        requirer: &Path,
        builtins: &ModuleContainer,
        search: &[PathBuf],
        home: &Option<PathBuf>,
        spec: &str,
    ) -> Result<(PathBuf, String)> {
        let (path, found) = resolve_require_spec(
            requirer,
            &HashMap::new(),
            &Resolvers::default(),
            builtins,
            search,
            home,
            spec,
            Span::default(),
        )?;
        Ok((
            path.get_path().into_owned(),
            found.map_or(String::new(), |(found, spec)| {
                let how = match found {
                    Found::Beside => "beside".to_string(),
                    Found::Search(dir) => format!("search {}", dir.display()),
                    Found::Home(dir) => format!("home {}", dir.display()),
                };
                format!("{how}: {spec}")
            }),
        ))
    }

    #[test]
    fn search_directories_come_before_the_cogs() {
        // values/ and steel_vm/ both have a mod.rs, scheme/ doesn't
        let builtins = ModuleContainer::with_expected_capacity();
        let (path, how) = resolve(
            &src("scheme/kernel.scm"),
            &builtins,
            &[src("steel_vm")],
            &Some(src("values")),
            "mod.rs",
        )
        .unwrap();
        assert_eq!(path, try_canonicalize(src("steel_vm/mod.rs")));
        assert_eq!(how, format!("search {}: mod.rs", src("steel_vm").display()));
    }

    #[test]
    fn search_directories_without_a_home() {
        let builtins = ModuleContainer::with_expected_capacity();
        let (path, _) = resolve(
            &src("scheme/kernel.scm"),
            &builtins,
            &[src("steel_vm")],
            &None,
            "mod.rs",
        )
        .unwrap();
        assert_eq!(path, try_canonicalize(src("steel_vm/mod.rs")));
    }

    #[test]
    fn beside_comes_first() {
        let builtins = ModuleContainer::with_expected_capacity();
        let (path, how) = resolve(
            &src("values/structs.rs"),
            &builtins,
            &[src("steel_vm")],
            &None,
            "mod.rs",
        )
        .unwrap();
        assert_eq!(path, try_canonicalize(src("values/mod.rs")));
        assert_eq!(how, "beside: mod.rs");
    }

    #[test]
    fn a_directory_is_not_a_module() {
        // scheme/modules/ is a directory, so `foo/` beside `foo.scm` doesn't hide it
        let builtins = ModuleContainer::with_expected_capacity();
        assert!(resolve(&src("scheme/kernel.scm"), &builtins, &[], &None, "modules").is_err());
    }

    #[test]
    fn scm_is_optional() {
        let builtins = ModuleContainer::with_expected_capacity();
        let (path, how) =
            resolve(&src("scheme/kernel.scm"), &builtins, &[], &None, "print").unwrap();
        assert_eq!(path, try_canonicalize(src("scheme/print.scm")));
        assert_eq!(how, "beside: print.scm");
        // Only added when the spec has no extension
        assert!(resolve(
            &src("scheme/kernel.scm"),
            &builtins,
            &[],
            &None,
            "print.rkt"
        )
        .is_err());
    }

    #[test]
    fn rust_modules_come_before_files() {
        let mut builtins = ModuleContainer::with_expected_capacity();
        builtins.insert(
            "print".into(),
            crate::steel_vm::builtin::BuiltInModule::new("print"),
        );
        let (path, how) =
            resolve(&src("scheme/kernel.scm"), &builtins, &[], &None, "print").unwrap();
        assert_eq!(path, PathBuf::from("print"));
        assert_eq!(how, "");
    }
}

impl ModuleManager {
    /// Each compiled module's code, macros and the rest (memory_report.rs)
    pub(crate) fn report(&self, r: &mut crate::memory_report::Reporter) {
        for (name, module) in self.compiled_modules.compiled_modules.iter() {
            r.scope(&name.to_string_lossy(), |r| {
                r.shared("code", &module.ast.0);
                r.shared("code", &module.provides.0);
                if r.first_sight(Arc::as_ptr(&module.macro_map) as usize) {
                    r.macros("macros", module.macro_map.values());
                }
                let compiled = crate::memory_report::measure(|| module.compiled_ast.clone());
                r.add("compiled-code", compiled);
                r.owned("require-objects", &module.require_objects);
                let requires = crate::memory_report::measure(|| module.require_objects.clone());
                // Shallow: what it shares is reported above
                let whole = crate::memory_report::measure(|| module.clone());
                r.add("other", whole.saturating_sub(compiled + requires));
            });
        }
        for (name, code) in self.compiled_modules.deferred.iter() {
            r.scope(&name.to_string_lossy(), |r| r.owned("deferred", code));
        }
    }
}
