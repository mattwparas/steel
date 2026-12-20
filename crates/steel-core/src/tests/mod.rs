use alloc::borrow::Cow;

use crate::steel_vm::engine::Engine;

mod assigned_locals;
mod bytevectors_from_host;
#[cfg(all(feature = "sync", feature = "jit2"))]
mod compiled_shape;
mod continuations_from_host;
mod core_form_bindings;
// Debugger hooks hold values, which need `sync` to be sent
#[cfg(feature = "sync")]
mod debugger;
mod module_loader;
#[cfg(all(feature = "sync", feature = "jit2"))]
mod counted_loops;
mod cross_module_macros;
mod deep_values;
mod engine_isolation;
mod global_slot_recycler;
mod interned_functions;
pub(crate) mod interrupting;
#[cfg(feature = "jit2")]
mod code_units;
#[cfg(feature = "jit2")]
mod memory_census;
#[cfg(feature = "memory-limits")]
mod memory_limits;
#[cfg(feature = "memory-limits")]
mod memory_profile;
#[cfg(feature = "sync")]
mod engines_side_by_side;
#[cfg(feature = "sync")]
mod history;
mod local_macros;
mod macro_modules;
mod malformed_bindings;
mod markdown;
mod module_contracts;
mod module_reload;
mod module_template_names;
mod phase1_bindings;
mod prelude_module;
mod process_state_census;
mod runtime_functions;
#[cfg(feature = "sync")]
mod serialization;
mod sandbox;
mod steel_passes;

fn generate_asserting_machine() -> Engine {
    // Background compilation is on by default, so a test program could finish
    // before the worker compiles any of it. Settling after each top level form
    // keeps the compiled code covered. Run the suite again with
    // `STEEL_JIT_BACKGROUND=0` to cover synchronous compilation.
    #[cfg(feature = "jit2")]
    crate::steel_vm::vm::jit::settle_background_compiles(
        crate::steel_vm::vm::jit::jit_background_enabled(),
    );
    let vm = Engine::new();
    vm
}

pub(crate) fn assert_script<T: AsRef<str> + Into<Cow<'static, str>>>(script: T) {
    let mut vm = generate_asserting_machine();
    vm.compile_and_run_raw_program(script).unwrap();
}

pub(crate) fn assert_script_error<T: AsRef<str> + Into<Cow<'static, str>>>(script: T) {
    let mut vm = generate_asserting_machine();
    assert!(vm.compile_and_run_raw_program(script).is_err());
}

// The error of code that names something it can't see, rather than of anything else
// failing on the way
pub(crate) fn assert_free_identifier<T: core::fmt::Debug>(
    result: core::result::Result<T, crate::rerrs::SteelErr>,
    name: &str,
) {
    let error = result.expect_err("expected an error");
    assert_eq!(
        error.kind(),
        crate::rerrs::ErrorKind::FreeIdentifier,
        "{error}"
    );
    assert!(error.to_string().contains(name), "{error}");
}

pub(crate) fn last_value(engine: &mut Engine, program: &str) -> crate::rvals::SteelVal {
    engine
        .compile_and_run_raw_program(program.to_string())
        .unwrap_or_else(|e| panic!("{program}: {e}"))
        .pop()
        .unwrap_or(crate::rvals::SteelVal::Void)
}

pub(crate) fn error_message(engine: &mut Engine, program: &str) -> String {
    match engine.compile_and_run_raw_program(program.to_string()) {
        Ok(values) => panic!("{program} ran: {values:?}"),
        Err(error) => error.to_string(),
    }
}

pub(crate) fn assert_script_module<T: AsRef<str> + Into<Cow<'static, str>>>(name: &str, script: T) {
    let mut vm = generate_asserting_machine();
    vm.register_steel_module(name.to_string(), script.into().to_string());

    vm.compile_and_run_raw_program(format!(r#"(require "{}")"#, name))
        .unwrap();
}

macro_rules! test_harness_success {
    ($($(#[$attr:meta])* $file_name:ident),* $(,)?) => {
        #[cfg(test)]
        mod integration_success {
            use super::*;
            $(
                $(#[$attr])*
                #[test]
                fn $file_name() {
                    let script = include_str!(concat!("success/", stringify!($file_name), ".scm"));
                    assert_script(script);
                }
            )*
        }
    };
}

macro_rules! test_harness_success_module {
    ($($(#[$attr:meta])* $file_name:ident),* $(,)?) => {
        #[cfg(test)]
        mod integration_success_module {
            use super::*;
            $(
                $(#[$attr])*
                #[test]
                fn $file_name() {
                    println!("RUNNING: {}", stringify!($file_name));
                    let script = include_str!(concat!("success/", stringify!($file_name), ".scm"));
                    assert_script_module(stringify!($file_name), script);
                }
            )*
        }
    };
}

macro_rules! test_harness_success_sync {
    ($($file_name:ident),* $(,)?) => {
        #[cfg(feature = "sync")]
        #[cfg(test)]
        mod integration_success_sync {
            use super::*;
            $(
                #[test]
                fn $file_name() {
                    let script = include_str!(concat!("success/", stringify!($file_name), ".scm"));
                    assert_script(script);
                }
            )*
        }
    };
}

macro_rules! test_harness_failure {
    ($($file_name:ident),* $(,)?) => {
        #[cfg(test)]
        mod integration_failure {
            use super::*;
            $(
                #[test]
                fn $file_name() {
                    let script = include_str!(concat!("failure/", stringify!($file_name), ".scm"));
                    assert_script_error(script);
                }
            )*
        }
    };
}

test_harness_success_sync! {
    native_threads,
    gc_deadlock,
    strong_boxes,
    polling_streams,
    fibers
}

test_harness_success! {
    coroutines,
    bytevector_typed_access,
    bytevector_byte_order,
    bytevector_whole_array,
    bytevector_buffers,
    exact_and_float_comparisons,
    identifier_macros,
    comparisons_of_nan_and_non_numbers,
    keyword_args_are_checked,
    macros_expand_outside_in,
    macros_in_transformer_code,
    macros_local_bindings,
    constant_fold_unused_function_args,
    template_quotes_and_keyword_params,
    quoted_false_and_variadic_equal,
    template_binder_scope,
    scope_hygiene,
    match_patterns,
    match_for_syntax,
    own_builtin_redefinition,
    begin_in_body_and_expression_position,
    define_values_one_name,
    jit_errors_and_wide_arithmetic,
    macros_defining_macros,
    transformers_as_plain_code,
    abc_problem,
    arity_mismatch_calls,
    box_release,
    jit_arithmetic_errors,
    jit_branch_in_argument_list,
    jit_compare_register_int,
    jit_struct_getter_moved_operand,
    jit_tail_apply_paths,
    jit_many_arg_calls,
    jit_captures,
    jit_control_flow,
    jit_higher_order,
    jit_indirect_calls,
    jit_mutation,
    jit_structs,
    jit_tail_calls,
    jit_type_facts,
    jit_fixnum_arith,
    jit_frameless_self_calls,
    jit_background_stress,
    jit_helper_error_exits,
    jit_exception_handler_calls,
    read_line_limit,
    inline_mutated_parameter,
    case_eqv_and_builtin_tails,
    lift_arity_cap_group,
    captured_struct_reads,
    memq_constant_list_and_lt_constant,
    captured_reads_deferred,
    set_box_value_first,
    case_member_dispatch,
    char_class_predicates,
    apply_tail_native,
    deep_mutable_teardown,
    type_predicates_inline,
    macro_template_builtins,
    or_struct_predicate,
    #[cfg(feature = "sync")]
    packed_mutable_structs,
    #[cfg(feature = "sync")]
    cells_across_threads,
    #[cfg(feature = "sync")]
    threads_stop_in_loops,
    #[cfg(feature = "sync")]
    vectors_across_threads,
    #[cfg(feature = "sync")]
    structs_across_threads,
    #[cfg(feature = "sync")]
    boxes_across_threads,
    #[cfg(feature = "sync")]
    vectors_of_many_kinds_across_threads,
    #[cfg(feature = "sync")]
    counted_loops,
    #[cfg(feature = "sync")]
    functions_made_while_collecting,
    #[cfg(feature = "sync")]
    joins_while_collecting,
    #[cfg(feature = "sync")]
    channels_while_collecting,
    #[cfg(feature = "sync")]
    weak_boxes_while_collecting,
    #[cfg(feature = "sync")]
    wills_while_collecting,
    #[cfg(feature = "sync")]
    will_executors_and_weak_boxes,
    #[cfg(feature = "sync")]
    will_executors_registered_twice,
    #[cfg(feature = "sync")]
    will_procedures_keep_what_they_reach,
    #[cfg(feature = "sync")]
    wills_of_counted_values_while_collecting,
    #[cfg(feature = "sync")]
    wills_of_values_in_shared_lists,
    #[cfg(feature = "sync")]
    wills_over_shared_structure,
    #[cfg(feature = "sync")]
    wills_ready_together,
    continuations_kept_and_dropped,
    continuations_and_errors,
    #[cfg(feature = "sync")]
    continuations_through_native_calls,
    #[cfg(feature = "sync")]
    builtin_callbacks_in_tail_position,
    #[cfg(feature = "sync")]
    cells_pending_while_collecting,
    #[cfg(feature = "sync")]
    with_handler,
    #[cfg(feature = "sync")]
    wills_of_values_held_twice_by_a_vector,
    #[cfg(feature = "sync")]
    wills_of_values_in_maps_that_share,
    #[cfg(feature = "sync")]
    wills_behind_garbage_and_weak_boxes,
    shared_values_compare_hash_and_print,
    hashing_shared_values,
    default_arguments_in_order,
    let_values,
    local_macros,
    binding_macros_in_templates,
    template_names_at_use_site,
    syntax_case_template_names,
    syntax_case_patterns,
    #[cfg(feature = "sync")]
    interrupt_runs_dynamic_wind_exits,
    #[cfg(feature = "sync")]
    will_execute_with_nothing_else_collecting,
    #[cfg(feature = "sync")]
    serialization_struct_types_of_one_name,
    channels_held_by_their_pair,
    #[cfg(feature = "sync")]
    boxes_dropped_while_collecting,
    #[cfg(feature = "sync")]
    retired_values_and_macro_expansion,
    #[cfg(feature = "sync")]
    continuations_through_swallowing_builtins,
    rest_arguments_evaluated_once,
    continuations_and_dynamic_wind,
    continuations_reentered,
    #[cfg(feature = "sync")]
    continuations_edge_cases,
    #[cfg(feature = "sync")]
    values_read_while_collecting,
    #[cfg(feature = "sync")]
    structs_of_many_kinds_across_threads,
    #[cfg(feature = "sync")]
    vectors_reshaped_across_threads,
    #[cfg(feature = "sync")]
    collections_with_busy_threads,
    #[cfg(feature = "sync")]
    suspend_resume_interrupt,
    #[cfg(feature = "sync")]
    thread_local_storage_slots,
    #[cfg(feature = "sync")]
    values_dropped_on_other_threads,
    #[cfg(feature = "sync")]
    threads_come_and_go,
    #[cfg(feature = "sync")]
    swapped_values_are_released,
    #[cfg(feature = "sync")]
    will_executors_and_cycles,
    #[cfg(feature = "sync")]
    serialization_round_trips,
    serialization_refusals,
    #[cfg(feature = "sync")]
    serialization_sharing_and_cycles,
    #[cfg(feature = "sync")]
    serialization_across_threads,
    #[cfg(feature = "sync")]
    serialization_set_globals_holding_natives,
    #[cfg(feature = "sync")]
    parameterize_per_thread,
    closure_captures_only_what_it_uses,
    contract_signatures,
    dotted_ellipsis_patterns,
    jit_type_test_narrowing,
    nested_lambda_tail_calls,
    delay_and_force,
    dependent_contracts,
    transducer_paths_agree,
    runtime_symbols_are_interned,
    ranged_vector_copies,
    vector_equality,
    struct_equality,
    builtin_arguments_survive_collection,
    escaped_ellipses,
    #[cfg(feature = "sync")]
    serialization_deep_values,
    identity_and_equality,
    #[cfg(feature = "sync")]
    immutable_structs,
    equal_takes_two,
    jit_pair_predicate,
    primitive_edge_cases,
    jit_primitive_arg_narrowing,
    drop_hash_vector_string,
    jit_loop_specialization,
    jit_varargs,
    jit_shift_and_bitwise,
    apply,
    apply_more_complex,
    babbage_problem,
    balanced_brackets,
    basic_apply,
    binary_search,
    bytevectors,
    calculator,
    capture_upvalue,
    capture_upvalues_arity_two,
    close_upvalue,
    closure_value_capture,
    comma_quibbling,
    complex_lets,
    cond_clauses,
    constant_eval_set,
    curried,
    contracts,
    define_normal,
    defmacro,
    delim_control,
    delim_control_n,
    dfs,
    dll,
    docs,
    ellipses,
    empty,
    fib,
    generator,
    generic_execution,
    generic_execution_dropping,
    generic_execution_output_different_type,
    generic_transducer,
    generic_transducer_with_different_functions,
    hailstone,
    hash,
    hashes,
    heap_sort,
    help,
    html_table,
    internal_define_ordering,
    internal_define_forward_references,
    into_string,
    letrec_mutual_recursion,
    letrec_simple_recursion,
    list_append,
    list_functions,
    local_struct,
    macro_quoted_names,
    matcher,
    maxsubseq,
    merge_sort,
    ncsubseq,
    numbers,
    pascals,
    print,
    permutations,
    ports,
    quicksort,
    quoted_pair_symbols,
    read,
    require_alias,
    require_only_in,
    require_prefix,
    result,
    search,
    set_local,
    set_tail_call,
    shift_reset,
    local_reset_shadow,
    sicp_example,
    sieve,
    simple_stream,
    simple_stream_with_map,
    simple_stream_with_mapping,
    simple_stream_with_transduce_operation,
    simple_stream_with_transducer,
    stack_state,
    stack_struct,
    stack_test_with_contract,
    string,
    string_eq,
    structs,
    symbols,
    // TODO: @Matt 11/11/2023
    syntax_case,
    syntax_rules_token_literals,
    threads,
    transducer_over_streams,
    tree_traversal,
    trie_sort,
    y_combinator,
}

test_harness_success_module! {
    abc_problem,
    prefixed_require_builtin,
    macro_template_builtins,
    or_struct_predicate,
    #[cfg(feature = "sync")]
    packed_mutable_structs,
    #[cfg(feature = "sync")]
    cells_across_threads,
    #[cfg(feature = "sync")]
    threads_stop_in_loops,
    #[cfg(feature = "sync")]
    vectors_across_threads,
    #[cfg(feature = "sync")]
    structs_across_threads,
    #[cfg(feature = "sync")]
    boxes_across_threads,
    #[cfg(feature = "sync")]
    vectors_of_many_kinds_across_threads,
    #[cfg(feature = "sync")]
    counted_loops,
    #[cfg(feature = "sync")]
    functions_made_while_collecting,
    #[cfg(feature = "sync")]
    joins_while_collecting,
    #[cfg(feature = "sync")]
    channels_while_collecting,
    #[cfg(feature = "sync")]
    weak_boxes_while_collecting,
    #[cfg(feature = "sync")]
    wills_while_collecting,
    #[cfg(feature = "sync")]
    will_executors_and_weak_boxes,
    #[cfg(feature = "sync")]
    will_executors_registered_twice,
    #[cfg(feature = "sync")]
    will_procedures_keep_what_they_reach,
    #[cfg(feature = "sync")]
    wills_of_counted_values_while_collecting,
    #[cfg(feature = "sync")]
    wills_of_values_in_shared_lists,
    #[cfg(feature = "sync")]
    wills_over_shared_structure,
    #[cfg(feature = "sync")]
    wills_ready_together,
    continuations_kept_and_dropped,
    continuations_and_errors,
    #[cfg(feature = "sync")]
    continuations_through_native_calls,
    #[cfg(feature = "sync")]
    builtin_callbacks_in_tail_position,
    #[cfg(feature = "sync")]
    cells_pending_while_collecting,
    #[cfg(feature = "sync")]
    with_handler,
    #[cfg(feature = "sync")]
    wills_of_values_held_twice_by_a_vector,
    #[cfg(feature = "sync")]
    wills_of_values_in_maps_that_share,
    #[cfg(feature = "sync")]
    wills_behind_garbage_and_weak_boxes,
    shared_values_compare_hash_and_print,
    hashing_shared_values,
    default_arguments_in_order,
    let_values,
    local_macros,
    binding_macros_in_templates,
    template_names_at_use_site,
    syntax_case_template_names,
    syntax_case_patterns,
    #[cfg(feature = "sync")]
    interrupt_runs_dynamic_wind_exits,
    #[cfg(feature = "sync")]
    will_execute_with_nothing_else_collecting,
    #[cfg(feature = "sync")]
    serialization_struct_types_of_one_name,
    channels_held_by_their_pair,
    #[cfg(feature = "sync")]
    boxes_dropped_while_collecting,
    #[cfg(feature = "sync")]
    retired_values_and_macro_expansion,
    #[cfg(feature = "sync")]
    continuations_through_swallowing_builtins,
    rest_arguments_evaluated_once,
    continuations_and_dynamic_wind,
    continuations_reentered,
    #[cfg(feature = "sync")]
    continuations_edge_cases,
    #[cfg(feature = "sync")]
    values_read_while_collecting,
    #[cfg(feature = "sync")]
    structs_of_many_kinds_across_threads,
    #[cfg(feature = "sync")]
    vectors_reshaped_across_threads,
    #[cfg(feature = "sync")]
    collections_with_busy_threads,
    #[cfg(feature = "sync")]
    suspend_resume_interrupt,
    #[cfg(feature = "sync")]
    thread_local_storage_slots,
    #[cfg(feature = "sync")]
    values_dropped_on_other_threads,
    #[cfg(feature = "sync")]
    threads_come_and_go,
    #[cfg(feature = "sync")]
    swapped_values_are_released,
    #[cfg(feature = "sync")]
    will_executors_and_cycles,
    #[cfg(feature = "sync")]
    serialization_round_trips,
    serialization_refusals,
    #[cfg(feature = "sync")]
    serialization_sharing_and_cycles,
    #[cfg(feature = "sync")]
    serialization_across_threads,
    #[cfg(feature = "sync")]
    serialization_set_globals_holding_natives,
    #[cfg(feature = "sync")]
    parameterize_per_thread,
    closure_captures_only_what_it_uses,
    contract_signatures,
    dotted_ellipsis_patterns,
    jit_type_test_narrowing,
    nested_lambda_tail_calls,
    delay_and_force,
    dependent_contracts,
    transducer_paths_agree,
    runtime_symbols_are_interned,
    ranged_vector_copies,
    vector_equality,
    struct_equality,
    builtin_arguments_survive_collection,
    escaped_ellipses,
    #[cfg(feature = "sync")]
    serialization_deep_values,
    identity_and_equality,
    #[cfg(feature = "sync")]
    immutable_structs,
    equal_takes_two,
    jit_arithmetic_errors,
    jit_branch_in_argument_list,
    jit_compare_register_int,
    jit_struct_getter_moved_operand,
    jit_tail_apply_paths,
    jit_many_arg_calls,
    jit_captures,
    jit_control_flow,
    jit_higher_order,
    jit_indirect_calls,
    jit_mutation,
    jit_structs,
    jit_tail_calls,
    jit_varargs,
    jit_shift_and_bitwise,
    apply,
    apply_more_complex,
    babbage_problem,
    balanced_brackets,
    basic_apply,
    binary_search,
    bytevectors,
    calculator,
    capture_upvalue,
    capture_upvalues_arity_two,
    close_upvalue,
    closure_value_capture,
    comma_quibbling,
    complex_lets,
    cond_clauses,
    constant_eval_set,
    curried,
    contracts,
    define_normal,
    // defmacro,
    delim_control,
    delim_control_n,
    dfs,
    dll,
    docs,
    ellipses,
    empty,
    fib,
    generator,
    generic_execution,
    generic_execution_dropping,
    generic_execution_output_different_type,
    generic_transducer,
    generic_transducer_with_different_functions,
    hailstone,
    hash,
    hashes,
    heap_sort,
    help,
    html_table,
    internal_define_ordering,
    internal_define_forward_references,
    into_string,
    letrec_mutual_recursion,
    letrec_simple_recursion,
    list_append,
    list_functions,
    local_struct,
    matcher,
    maxsubseq,
    merge_sort,
    ncsubseq,
    numbers,
    pascals,
    print,
    permutations,
    ports,
    quicksort,
    quoted_pair_symbols,
    read,
    require_alias,
    require_only_in,
    require_prefix,
    result,
    search,
    set_local,
    set_tail_call,
    shift_reset,
    sicp_example,
    sieve,
    simple_stream,
    simple_stream_with_map,
    simple_stream_with_mapping,
    simple_stream_with_transduce_operation,
    simple_stream_with_transducer,
    stack_state,
    stack_struct,
    stack_test_with_contract,
    string,
    string_eq,
    structs,
    symbols,
    // TODO: @Matt 11/11/2023
    syntax_case,
    syntax_rules_token_literals,
    threads,
    transducer_over_streams,
    tree_traversal,
    trie_sort,
    y_combinator,
}

test_harness_failure! {
    capped_depth_defmacro,
    constant_fold_rest,
    duplicate_local_rules_macro_and_variable,
    duplicate_local_variable,
    duplicate_local_variable_from_one_macro,
    duplicate_local_variable_from_datum,
    duplicate_local_macro_and_variable,
    duplicate_local_procedural_macro,
    define_syntax_ends_a_body,
    set_local_macro,
    set_global_macro,
    define_syntax_outside_a_body,
    function_used_before_definition,
    global_env,
    identifier_used_before_definition,
    bare_syntax_rules_macro,
    local_define_does_not_escape,
    local_define_does_not_escape_non_const,
    local_macro_does_not_escape,
    template_define_values_does_not_escape,
    template_macro_does_not_escape,
    template_struct_does_not_escape,
    local_struct_inaccessible,
    require_only_in_missing_identifier,
    syntax_rules_empty_list,
}
