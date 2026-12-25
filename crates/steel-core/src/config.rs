/// How one type of setting is read from its environment variable.
pub trait ConfigValue: Sized {
    fn parse(raw: &str) -> Option<Self>;
}

impl ConfigValue for bool {
    fn parse(raw: &str) -> Option<Self> {
        Some(!matches!(
            raw.trim().to_ascii_lowercase().as_str(),
            "0" | "false" | "off" | "no"
        ))
    }
}

macro_rules! numeric_config_value {
    ($($t:ty),*) => {
        $(impl ConfigValue for $t {
            fn parse(raw: &str) -> Option<Self> {
                raw.trim().parse().ok()
            }
        })*
    };
}

numeric_config_value!(usize, u64);

/// What the compiler does about a call that is known to break a contract.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ContractChecking {
    /// Nothing: the call fails when it runs
    Off,
    /// Prints a warning, and keeps it for `Engine::take_contract_warnings`
    Warn,
    /// Keeps it for `Engine::take_contract_warnings` without printing
    Collect,
    /// Fails to compile
    Error,
}

impl ConfigValue for ContractChecking {
    fn parse(raw: &str) -> Option<Self> {
        Some(match raw.trim().to_ascii_lowercase().as_str() {
            "warn" => ContractChecking::Warn,
            "collect" => ContractChecking::Collect,
            "0" | "false" | "off" | "no" => ContractChecking::Off,
            "1" | "true" | "on" | "yes" | "error" => ContractChecking::Error,
            _ => return None,
        })
    }
}

impl ConfigValue for String {
    fn parse(raw: &str) -> Option<Self> {
        Some(raw.to_string())
    }
}

impl ConfigValue for Vec<u32> {
    fn parse(raw: &str) -> Option<Self> {
        Some(
            raw.split(',')
                .filter_map(|x| x.trim().parse().ok())
                .collect(),
        )
    }
}

impl ConfigValue for Vec<String> {
    fn parse(raw: &str) -> Option<Self> {
        Some(
            raw.split(',')
                .map(str::trim)
                .filter(|x| !x.is_empty())
                .map(str::to_string)
                .collect(),
        )
    }
}

impl<T: ConfigValue> ConfigValue for Option<T> {
    fn parse(raw: &str) -> Option<Self> {
        T::parse(raw).map(Some)
    }
}

fn read<T: ConfigValue>(var: &str, default: T) -> T {
    match std::env::var(var) {
        Ok(raw) => T::parse(&raw).unwrap_or(default),
        Err(_) => default,
    }
}

/// One setting, as [`describe`] reports it.
pub struct Setting {
    pub var: &'static str,
    pub default: &'static str,
    pub current: String,
    pub doc: &'static str,
}

macro_rules! steel_config {
    ($(
        $(#[doc = $doc:literal])*
        $field:ident : $ty:ty = $default:expr, $var:literal;
    )*) => {
        /// The process's settings; see the module docs.
        #[derive(Debug, Clone)]
        pub struct Config {
            $(
                $(#[doc = $doc])*
                #[doc = concat!("\n\n`", $var, "`, default `", stringify!($default), "`.")]
                pub $field: $ty,
            )*
        }

        impl Config {
            /// Read every setting from the environment.
            pub fn from_env() -> Self {
                Self {
                    $($field: read::<$ty>($var, $default),)*
                }
            }

            /// Every setting and its value.
            pub fn settings(&self) -> Vec<Setting> {
                vec![$(
                    Setting {
                        var: $var,
                        default: stringify!($default),
                        current: format!("{:?}", self.$field),
                        doc: concat!($($doc, "\n",)*).trim_ascii(),
                    },
                )*]
            }
        }
    };
}

steel_config! {
    // Jit

    /// Compile functions with the jit.
    jit: bool = true, "STEEL_JIT";
    /// Compile on a background thread while the interpreter runs; off compiles
    /// each function as it is defined. Turn off when bisecting a miscompile or
    /// profiling compiled code, so which code is native doesn't depend on timing.
    jit_background: bool = true, "STEEL_JIT_BACKGROUND";
    /// Run cranelift's verifier on everything the jit emits. Slow on compile
    /// heavy programs.
    jit_verifier: bool = true, "STEEL_JIT_VERIFIER";
    /// Experiment: keep compiled functions on disk with Cranelift's incremental
    /// cache, next to the boot images, and reuse them when the IR is the same.
    jit_code_cache: bool = false, "STEEL_JIT_CODE_CACHE";
    /// Print each `STEEL_JIT_CODE_CACHE` lookup: hit or miss, time, size.
    jit_code_cache_log: bool = false, "STEEL_JIT_CODE_CACHE_LOG";
    /// Past this many files, a cleanup deletes the least recently used
    /// compiled functions until 70% of the limit is left.
    jit_code_cache_max_files: u64 = 65536, "STEEL_JIT_CODE_CACHE_MAX_FILES";
    /// The same for their total size, in MiB.
    jit_code_cache_max_mib: u64 = 512, "STEEL_JIT_CODE_CACHE_MAX_MIB";
    /// A cleanup runs at most this often, in seconds.
    jit_code_cache_cleanup_secs: u64 = 3600, "STEEL_JIT_CODE_CACHE_CLEANUP_SECS";
    /// Generated code refers to the addresses it bakes in (heap objects,
    /// functions) through named symbols instead of constants, so the same
    /// function compiled for two engines has the same IR and is compiled once.
    jit_named_addresses: bool = true, "STEEL_JIT_NAMED_ADDRESSES";
    /// Compiled functions kept in memory for other engines to reuse, in MiB.
    /// 0 turns it off.
    jit_shared_code_mib: u64 = 64, "STEEL_JIT_SHARED_CODE_MIB";
    /// Size of the code arena in MiB (default 1024, 256 on windows; at most 2047).
    jit_memory_size: Option<usize> = None, "STEEL_JIT_MEMORY_SIZE";
    /// Past this many speculation exits a function is recompiled without
    /// speculating.
    jit_deopt_limit: u64 = 64, "STEEL_JIT_DEOPT_LIMIT";

    // Jit bisecting and dumping

    /// Log every compile candidate by index and id.
    jit_log: bool = false, "STEEL_JIT_LOG";
    /// Log the names of the functions being compiled.
    jit_log_names: bool = false, "STEEL_JIT_LOG_NAMES";
    /// Compile functions that build a lambda with no captures (`=0` leaves
    /// them to the interpreter).
    jit_purefunc: bool = true, "STEEL_JIT_PUREFUNC";
    /// Print how long each jit compile took.
    jit_log_time: bool = false, "STEEL_JIT_LOG_TIME";
    /// Compile only the first n candidates (bisect on this).
    jit_max: Option<usize> = None, "STEEL_JIT_MAX";
    /// Compile only these function ids.
    jit_only: Option<Vec<u32>> = None, "STEEL_JIT_ONLY";
    /// Never compile these function ids.
    jit_skip: Option<Vec<u32>> = None, "STEEL_JIT_SKIP";
    /// Print the bytecode of these function ids before compiling them.
    jit_dump_bc: Option<Vec<u32>> = None, "STEEL_JIT_DUMP_BC";
    /// Print the bytecode of these function ids as the code generator sees it.
    jit_dump_id: Option<Vec<u32>> = None, "STEEL_JIT_DUMP_ID";
    /// Print the cranelift ir of functions whose name contains this; `1` prints
    /// only functions the verifier rejected.
    jit_dump_clif: Option<String> = None, "STEEL_JIT_DUMP_CLIF";
    /// Print the machine code of functions whose name contains this.
    jit_dump_asm: Option<String> = None, "STEEL_JIT_DUMP_ASM";
    /// Also write the dumped functions' machine code to this directory.
    jit_dump_asm_dir: Option<String> = None, "STEEL_JIT_DUMP_ASM_DIR";
    /// Append compiled functions to /tmp/perf-<pid>.map for `perf report`.
    jit_perf_map: bool = false, "STEEL_JIT_PERF_MAP";
    /// Write jit-<pid>.dump for `perf inject --jit`.
    jit_dump: bool = false, "STEEL_JIT_DUMP";
    /// Trace entries into and exits out of native code.
    jit_trace: bool = false, "STEEL_JIT_TRACE";
    /// Report a mismatch between a native branch and the interpreter's.
    jit_branch_check: bool = false, "STEEL_JIT_BRANCH_CHECK";
    /// Tally what the global tail call deopt handler dispatches on.
    deopt_census: bool = false, "STEEL_DEOPT_CENSUS";
    /// Report native stack use at the trampoline.
    stack_debug: bool = false, "STEEL_STACK_DEBUG";

    // Jit calls and the stack

    /// Check the remaining native stack on calls instead of capping at 100 vm
    /// frames.
    jit_stack_check: bool = true, "STEEL_JIT_STACK_CHECK";
    /// Native stack the check allows, in MiB, measured from where it is first
    /// taken. Defaults to what the thread has.
    jit_stack_budget: Option<usize> = None, "STEEL_JIT_STACK_BUDGET";
    /// Self-recursive calls that push no vm frame.
    jit_frameless: bool = true, "STEEL_JIT_FRAMELESS";
    /// Let a frameless copy use `car`, `cdr`, `cons` and `null?`.
    jit_frameless_lists: bool = true, "STEEL_JIT_FRAMELESS_LISTS";
    /// Direct calls to global closures proven never `set!`.
    jit_callglobal_direct: bool = true, "STEEL_JIT_CALLGLOBAL_DIRECT";
    /// Direct (address baked) global tail calls.
    jit_inline_tail_call: bool = true, "STEEL_JIT_INLINE_TAIL_CALL";
    /// A run time compiled check on a direct global tail call whose callee
    /// wasn't compiled yet.
    jit_late_tail: bool = true, "STEEL_JIT_LATE_TAIL";
    /// Build rest lists at call sites of variadic functions.
    jit_rest_args: bool = true, "STEEL_JIT_REST_ARGS";

    // Jit primitive inlining

    /// Inline primitive calls in tail position.
    jit_prim_tail: bool = true, "STEEL_JIT_PRIM_TAIL";
    /// The list predicates, `cdr` and `mutable-vector` in tail position.
    jit_prim_tail2: bool = true, "STEEL_JIT_PRIM_TAIL2";
    /// Of those, the predicates.
    jit_tail_pred: bool = true, "STEEL_JIT_TAIL_PRED";
    /// Of those, `cdr`.
    jit_tail_cdr: bool = true, "STEEL_JIT_TAIL_CDR";
    /// Of those, `reverse`.
    jit_tail_rev: bool = true, "STEEL_JIT_TAIL_REV";
    /// Of those, `mutable-vector`.
    jit_tail_vec: bool = true, "STEEL_JIT_TAIL_VEC";
    /// `eq?` and `vector-set!` in tail position.
    jit_prim_tail_extra: bool = true, "STEEL_JIT_PRIM_TAIL_EXTRA";
    /// Inline float arithmetic.
    jit_float_inline: bool = true, "STEEL_JIT_FLOAT_INLINE";
    /// Inline comparisons and `vector-ref` on arbitrary values.
    jit_generic_inline: bool = true, "STEEL_JIT_GENERIC_INLINE";
    /// Inline the integer division operators.
    jit_inline_divmod: bool = true, "STEEL_JIT_INLINE_DIVMOD";
    /// Inline the bitwise operators on two fixnums.
    jit_inline_bitwise: bool = true, "STEEL_JIT_INLINE_BITWISE";
    /// Inline `floor`, `ceiling`, `truncate`, `round` and `exact`.
    jit_inline_rounding: bool = true, "STEEL_JIT_INLINE_ROUNDING";
    /// Inline `eq?` on two non-constant operands.
    jit_inline_eq: bool = true, "STEEL_JIT_INLINE_EQ";
    /// Inline `bytes-ref` / `bytes-set!`.
    jit_inline_bytevector: bool = true, "STEEL_JIT_INLINE_BYTEVECTOR";
    /// Make bytevector lock elision also require a reference count of one.
    jit_bytevector_strict_unshared: bool = false, "STEEL_JIT_BYTEVECTOR_STRICT_UNSHARED";
    /// Inline the `SETBOX` opcode.
    jit_inline_setbox: bool = true, "STEEL_JIT_INLINE_SETBOX";
    /// Inline heap reference clones instead of calling `clone_one`.
    jit_inline_weak_clone: bool = true, "STEEL_JIT_INLINE_WEAK_CLONE";
    /// Free the compiled code of functions that can't run any more.
    jit_free_code: bool = true, "STEEL_JIT_FREE_CODE";
    /// Before freeing compiled code, check the collecting thread's native
    /// stack for return addresses into it, and abort if there are any. Always
    /// on in tests.
    jit_verify_free: bool = false, "STEEL_JIT_VERIFY_FREE";
    /// Collect once compiled code has grown by this many MiB since the last
    /// collection.
    jit_code_collect_mib: usize = 32, "STEEL_JIT_CODE_COLLECT_MIB";
    /// Leave values read out of containers borrowed until a consumer needs
    /// them owned.
    jit_borrow: bool = true, "STEEL_JIT_BORROW";
    /// Read a capture without cloning it when a struct predicate or getter
    /// takes it.
    jit_borrow_captures: bool = true, "STEEL_JIT_BORROW_CAPTURES";
    /// Pass locals to a primitive call without cloning them.
    jit_borrow_primitive_args: bool = true, "STEEL_JIT_BORROW_PRIMITIVE_ARGS";
    /// Drop a discarded value inline instead of through a helper call.
    jit_inline_pop: bool = true, "STEEL_JIT_INLINE_POP";
    /// Have jitted loops look for another thread waiting on them, either
    /// to collect or to release values it has put aside. Off, a thread in a
    /// loop that calls nothing holds up every other thread's collections
    /// until the loop ends. See `CHECK_IN_STACK_LIMIT`.
    jit_check_in: bool = true, "STEEL_JIT_CHECK_IN";
    /// Iterations a counted loop runs between safepoint polls. 0 polls on
    /// every iteration.
    jit_strip_mine: usize = 1024, "STEEL_JIT_STRIP_MINE";
    /// Load the running closure's captures once on entry.
    jit_cache_captures: bool = true, "STEEL_JIT_CACHE_CAPTURES";
    /// Read and write thread local storage slots in place when the handle is a closed global.
    jit_inline_tls: bool = true, "STEEL_JIT_INLINE_TLS";
    /// Keep a pushed closed global as a reference to its slot until it is used.
    jit_closed_global_operands: bool = true, "STEEL_JIT_CLOSED_GLOBAL_OPERANDS";
    /// Read `(vector-ref (unbox G) i)` on a closed global box without cloning the vector.
    jit_box_vector_ref: bool = true, "STEEL_JIT_BOX_VECTOR_REF";
    /// Inline type predicates.
    jit_predicate: bool = true, "STEEL_JIT_PREDICATE";
    /// Inline `pair?` on a local, and let `car` of a local known to be a pair
    /// or non-empty list skip its checks.
    jit_inline_pair_p: bool = true, "STEEL_JIT_INLINE_PAIR_P";
    /// Type the result of a primitive call by the return type its definition
    /// declares.
    jit_primitive_types: bool = true, "STEEL_JIT_PRIMITIVE_TYPES";
    /// After a primitive call returns normally, narrow the locals passed to it
    /// to the argument types its definition declares (`args(..)`).
    jit_primitive_arg_types: bool = true, "STEEL_JIT_PRIMITIVE_ARG_TYPES";
    /// Log each generic primitive call site the jit compiles, with the type
    /// its result was given.
    jit_primitive_types_log: bool = false, "STEEL_JIT_PRIMITIVE_TYPES_LOG";
    /// Treat a value's inferred type as proof of its tag, so tag checks on it
    /// fold away.
    jit_proven_tags: bool = true, "STEEL_JIT_PROVEN_TAGS";

    // Jit specialization and experiments

    /// Type specialized copies of loops and self-recursive functions.
    jit_specialize_loops: bool = true, "STEEL_JIT_SPECIALIZE_LOOPS";
    /// Log specialization seeds and results.
    jit_spec_debug: bool = false, "STEEL_JIT_SPEC_DEBUG";
    /// Specialize only functions whose name contains one of these.
    jit_spec_only: Option<Vec<String>> = None, "STEEL_JIT_SPEC_ONLY";
    /// Don't specialize functions whose name contains one of these.
    jit_spec_skip: Option<Vec<String>> = None, "STEEL_JIT_SPEC_SKIP";
    /// Speculate on integer tags (experimental).
    jit_speculate_int: bool = false, "STEEL_JIT_SPECULATE_INT";
    /// Cache the value stack's buffer pointer (experimental).
    jit_buf_ptr_cache: bool = false, "STEEL_JIT_BUF_PTR_CACHE";
    /// Cache let-variable reads (experimental).
    jit_letvar_cache: bool = false, "STEEL_JIT_LETVAR_CACHE";
    /// Lazy basic block versioning (experimental).
    lbbv: bool = false, "STEEL_LBBV";
    /// Walk a list in a self tail call as a cell and an index held in
    /// registers, so `cdr` there allocates nothing.
    jit_list_cursor: bool = true, "STEEL_JIT_LIST_CURSOR";
    /// Leave a self tail call's argument slot alone when it is passed its own value.
    jit_skip_unchanged_args: bool = true, "STEEL_JIT_SKIP_UNCHANGED_ARGS";
    /// Leave the register operands on top of the stack unspilled across an `if`.
    jit_lazy_branch_spill: bool = true, "STEEL_JIT_LAZY_BRANCH_SPILL";
    /// Cursor only functions whose name contains one of these (comma separated).
    cursor_only: Option<String> = None, "STEEL_CURSOR_ONLY";
    /// Why a function kept or lost its cursors.
    cursor_stats: bool = false, "STEEL_CURSOR_STATS";
    /// Where cursors were seeded and which join lost one.
    cursor_trace: bool = false, "STEEL_CURSOR_TRACE";
    /// The bytecode of functions given cursors.
    cursor_dump: bool = false, "STEEL_CURSOR_DUMP";

    // Compiler

    /// Inline across module boundaries.
    module_inline: bool = true, "STEEL_MODULE_INLINE";
    /// What to do about a call that is known to break a contract when it is
    /// compiled: `warn` prints it, and `error` or `1` stops the compile.
    /// `Engine::check_contracts_when_compiling` sets it for one engine.
    check_contracts: ContractChecking = ContractChecking::Warn, "STEEL_CHECK_CONTRACTS";
    /// Use the types of the arguments to decide the checks of contracts that
    /// are inlined into their callers.
    decide_contract_checks: bool = true, "STEEL_DECIDE_CONTRACT_CHECKS";
    /// Leave in the checks of contracts the compiler proved, and raise an
    /// error that says so when one fails. For finding mistakes in the proofs.
    verify_contract_proofs: bool = false, "STEEL_VERIFY_CONTRACT_PROOFS";
    /// Take what a contract says of a value as known when deciding a check:
    /// the result of a contracted call, its arguments once it has returned,
    /// and the parameters of a contracted function. Off, this only finds
    /// calls that break a contract.
    trust_contract_facts: bool = false, "STEEL_TRUST_CONTRACT_FACTS";
    /// Lift closures into top level functions.
    closure_lifting: bool = true, "STEEL_CLOSURE_LIFTING";
    /// Run the passes after expansion once per newly compiled module, then once
    /// for the rest of the program, instead of once over all of it.
    separate_modules: bool = false, "STEEL_SEPARATE_MODULES";
    /// Keep modules compiled on their own (`STEEL_SEPARATE_MODULES`) on disk,
    /// and read them instead of compiling them again. Needs a boot image.
    module_cache: bool = false, "STEEL_MODULE_CACHE";
    /// Log what the module cache keeps and reads.
    module_cache_debug: bool = false, "STEEL_MODULE_CACHE_DEBUG";
    /// Lift closures in place.
    lift_in_place: bool = true, "STEEL_LIFT_IN_PLACE";
    /// Drop captures a lifted closure never uses.
    lift_dead_captures: bool = true, "STEEL_LIFT_DEAD_CAPTURES";
    /// Log closure lifting.
    lift_debug: bool = false, "STEEL_LIFT_DEBUG";
    /// Leave a letrec group of local functions as closures when lifting would
    /// give one of them more than this many parameters. Every call passes all
    /// of them, and a captured box costs an atomic clone and drop per call.
    /// 8 was the lowest cap that changed nothing but parsing in the r7rs suite;
    /// at 6 quicksort ran twice as long. 0 turns the cap off.
    lift_max_arity: Option<usize> = Some(8), "STEEL_LIFT_MAX_ARITY";
    /// The cap only applies to groups of at least this many functions. A lone
    /// self recursive loop passes its captures through unchanged on each
    /// iteration, so it stays cheap at any arity, and lifting it saves making a
    /// closure each time its enclosing function runs.
    lift_cap_min_group: usize = 2, "STEEL_LIFT_CAP_MIN_GROUP";
    /// An extra inlining round with a size budget of 75.
    inline: bool = false, "STEEL_INLINE";
    /// Unroll recursive functions: bare presence unrolls 2 levels, a number that
    /// many.
    inline_recursive: Option<String> = None, "STEEL_INLINE_RECURSIVE";
    /// Size budget for inlining a recursive function into itself.
    inline_recursive_size: usize = 75, "STEEL_INLINE_RECURSIVE_SIZE";
    /// Extra inlining rounds: `1` for one round at 25, or comma separated sizes.
    inline_more: Option<String> = None, "STEEL_INLINE_MORE";
    /// Re-snapshot inlined bodies after they change.
    inline_fresh_snapshots: bool = true, "STEEL_INLINE_FRESH_SNAPSHOTS";
    /// Inline a function because a call site passes a known function for a
    /// parameter it calls.
    inline_known_function_args: bool = true, "STEEL_INLINE_KNOWN_FUNCTION_ARGS";
    /// Size budget for that.
    inline_known_args_size: usize = 150, "STEEL_INLINE_KNOWN_ARGS_SIZE";
    /// Primitive density threshold for inlining.
    inline_prim_density: usize = 5, "STEEL_INLINE_PRIM_DENSITY";
    /// Resolve defines that alias another function.
    resolve_function_aliases: bool = true, "STEEL_RESOLVE_FUNCTION_ALIASES";
    /// Substitute lambdas bound by `let` into their call sites.
    substitute_lambdas: bool = true, "STEEL_SUBSTITUTE_LAMBDAS";
    /// Drop the binding `or` expands to where it is dead.
    simplify_or: bool = true, "STEEL_SIMPLIFY_OR";
    /// Branch on each part of an `and` or `or` used as a test.
    branch_on_test_parts: bool = true, "STEEL_BRANCH_ON_TEST_PARTS";
    /// Refer to builtins in programs by their `#%prim.` names, as modules do.
    rewrite_program_builtins: bool = true, "STEEL_REWRITE_PROGRAM_BUILTINS";
    /// Remove the `(let () body)` shells copy propagation leaves.
    flatten_empty_lets: bool = true, "STEEL_FLATTEN_EMPTY_LETS";
    /// Compiler passes in Steel, phase 0: at each point a Steel pass could run, send the
    /// program through Steel syntax and back, fail compilation if anything changed (ids,
    /// spans and flags included), and carry on with the copy.
    pass_roundtrip: bool = false, "STEEL_PASS_ROUNDTRIP";
    /// With `STEEL_PASS_ROUNDTRIP`, print what each round trip costs.
    pass_roundtrip_times: bool = false, "STEEL_PASS_ROUNDTRIP_TIMES";
    /// Modes of compiler passes written in Steel, `name=mode,...` with modes off, steel,
    /// compare and rust; `*` names every pass. See compiler/passes/steel_passes.rs.
    passes: Option<String> = None, "STEEL_PASSES";
    /// More modules of Steel compiler passes to load, comma separated paths.
    pass_modules: Option<String> = None, "STEEL_PASS_MODULES";
    /// A Steel pass in `compare` mode that differs from its Rust version fails compilation.
    pass_compare_fail: bool = false, "STEEL_PASS_COMPARE_FAIL";
    /// Run the Steel passes (as `STEEL_PASSES` sets them) on the prelude each engine
    /// loads too. Otherwise it is compiled with the Rust passes, which give the same
    /// bytecode in about a quarter of the time.
    passes_on_prelude: bool = false, "STEEL_PASSES_ON_PRELUDE";
    /// Start engines from a boot image: the prelude compiled once per process, its
    /// programs run again in each engine. Off compiles the prelude in every engine.
    boot_image: bool = true, "STEEL_BOOT_IMAGE";
    /// Save each boot image to bytes and read it back before any engine uses it,
    /// to check a saved image makes engines that behave the same.
    boot_image_roundtrip: bool = false, "STEEL_BOOT_IMAGE_ROUNDTRIP";
    /// Keep boot images in a cache directory and start from them, whether or not
    /// the program asks (`Engine::enable_boot_image_cache`). See
    /// `STEEL_BOOT_IMAGE_DIR`.
    boot_image_cache: Option<bool> = None, "STEEL_BOOT_IMAGE_CACHE";
    /// Where boot images are kept: by default `$XDG_CACHE_HOME/steel`, or
    /// `~/.cache/steel`.
    boot_image_dir: Option<String> = None, "STEEL_BOOT_IMAGE_DIR";
    /// Bind `(car x)` before a recursive call passing `(cdr x)`.
    hoist_car: bool = true, "STEEL_HOIST_CAR";
    /// Evaluate a `set-box!`'s value before reading the box when the value
    /// can spill the stack.
    set_box_value_first: bool = true, "STEEL_SET_BOX_VALUE_FIRST";
    /// Drop a released box's contents in place while releases nest shallowly.
    box_release_direct: bool = true, "STEEL_BOX_RELEASE_DIRECT";
    /// Hoist at every call, not only in tail position.
    hoist_car_all: bool = false, "STEEL_HOIST_CAR_ALL";
    /// Log hoisted sites.
    hoist_car_debug: bool = false, "STEEL_HOIST_CAR_DEBUG";
    /// Merge functions that tail call each other into one looping function.
    merge_tail_groups: bool = true, "STEEL_MERGE_TAIL_GROUPS";
    /// Print the groups of functions that tail call each other.
    tail_groups_debug: bool = false, "STEEL_TAIL_GROUPS_DEBUG";
    /// Order top level defines callee first.
    topo_defines: bool = true, "STEEL_TOPO_DEFINES";
    /// Log the ordering.
    topo_log: bool = false, "STEEL_TOPO_LOG";
    /// Box every local assigned with `set!`, captured or not, so a continuation
    /// entered again sees the assignment.
    box_assigned_locals: bool = true, "STEEL_BOX_ASSIGNED_LOCALS";
    /// Run every engine as `Engine::set_debugging(true)` does: compiled
    /// without the passes that hide variables, values and frames, and run in
    /// the interpreter. For testing that programs run the same that way.
    debugging: bool = false, "STEEL_DEBUGGING";

    /// Lower acyclic internal defines sequentially rather than as `letrec`.
    sequential_defines: bool = true, "STEEL_SEQUENTIAL_DEFINES";
    /// Keep module globals that are reassigned with `set!` in boxes.
    box_module_globals: bool = true, "STEEL_BOX_MODULE_GLOBALS";
    /// Log internal defines that couldn't be lowered sequentially.
    seq_defines_log: bool = false, "STEEL_SEQ_DEFINES_LOG";
    /// The flat vector representation.
    flat_vectors: bool = false, "STEEL_FLAT_VECTORS";
    /// Print the program after optimization.
    debug_ast: bool = false, "STEEL_DEBUG_AST";
    /// Print the program as inlining left it, before closure lifting.
    debug_ast_pre_lift: bool = false, "STEEL_DEBUG_AST_PRE_LIFT";

    // Gc

    /// Allocation work per unit of collection work.
    gc_work_ratio: usize = 16, "STEEL_GC_WORK_RATIO";
    /// How much a weak collection must reclaim, as a fraction of the list it
    /// walks, to be repeated.
    gc_weak_yield: usize = 32, "STEEL_GC_WEAK_YIELD";
    /// Ceiling on the heap's headroom, in slots.
    gc_max_headroom: usize = 256 * 100 * 128, "STEEL_GC_MAX_HEADROOM";
    /// How many emptied boxes a thread keeps for its next allocations. 0 keeps
    /// none.
    gc_spare_handles: usize = 1024, "STEEL_GC_SPARE_HANDLES";
    /// Threads marking in parallel (0 means 1).
    gc_mark_threads: usize = 1, "STEEL_GC_MARK_THREADS";
}

steel_parser::process_state! {
    #[state(Host)]
    static CONFIG: std::sync::LazyLock<Config> = std::sync::LazyLock::new(Config::from_env);
}

/// The settings, read from the environment the first time this is called.
#[inline]
pub fn config() -> &'static Config {
    &CONFIG
}

/// Every setting as `VAR = current (default ...)`, one per line.
pub fn describe() -> String {
    let mut out = String::new();
    for setting in config().settings() {
        out.push_str(&format!(
            "{} = {} (default {})\n",
            setting.var, setting.current, setting.default
        ));
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn bools_are_on_unless_turned_off() {
        for off in ["0", "false", "FALSE", "off", "no", " 0 "] {
            assert_eq!(bool::parse(off), Some(false), "{off:?}");
        }
        for on in ["1", "true", "", "yes", "anything"] {
            assert_eq!(bool::parse(on), Some(true), "{on:?}");
        }
    }

    #[test]
    fn numbers_fall_back_to_the_default() {
        assert_eq!(usize::parse(" 42 "), Some(42));
        assert_eq!(usize::parse("lots"), None);
        assert_eq!(read::<usize>("STEEL_CONFIG_TEST_UNSET_VARIABLE", 7), 7);
    }

    #[test]
    fn lists_split_on_commas() {
        assert_eq!(Vec::<u32>::parse("1, 2,x,3"), Some(vec![1, 2, 3]));
        assert_eq!(
            Vec::<String>::parse("a, b,,c"),
            Some(vec!["a".to_string(), "b".to_string(), "c".to_string()])
        );
        assert_eq!(Option::<Vec<u32>>::parse(""), Some(Some(vec![])));
    }

    #[test]
    fn every_setting_is_listed_once() {
        let settings = Config::from_env().settings();
        let mut vars: Vec<_> = settings.iter().map(|s| s.var).collect();
        vars.sort_unstable();
        let count = vars.len();
        vars.dedup();
        assert_eq!(vars.len(), count, "a variable is declared twice");
        assert!(settings.iter().all(|s| s.var.starts_with("STEEL_")));
    }
}
