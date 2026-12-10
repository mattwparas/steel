use super::{
    builtin::{Arity, BuiltInModule, MarkdownDoc},
    engine::Engine,
    register_fn::RegisterFn,
    vm::{
        get_test_mode, list_modules, set_test_mode, VmCore, CALLSTACK_HYDRATE_NAMES_DEFINITION,
        CALL_CC_DEFINITION, CALL_WITH_EXCEPTION_HANDLER_DEFINITION, DUMP_PROFILER_DEFINITION,
        EVAL_DEFINITION, EVAL_FILE_DEFINITION, EVAL_STRING_DEFINITION,
        EXPAND_SYNTAX_CASE_DEFINITION, EXPAND_SYNTAX_OBJECTS_DEFINITION, INSPECT_DEFINITION,
        MACRO_CASE_BINDINGS_DEFINITION, MAKE_CALLSTACK_PROFILER_DEFINITION,
        MATCH_SYNTAX_CASE_DEFINITION, NATIVE_ENTRY_DEFINITION, SAMPLE_STACKS_DEFINITION,
    },
};
use crate::{
    compiler::modules::steel_home,
    gc::shared::ShareableMut,
    parser::{
        ast::TryFromSteelValVisitorForExprKind, interner::InternedString, span::Span,
        tryfrom_visitor::TryFromExprKindForSteelVal,
    },
    primitives::{
        bytevectors::bytevector_module,
        fs_module, fs_module_sandbox,
        git::git_module,
        git_module_sandbox,
        hashes::hashes_module,
        hashmaps::{hashmap_module, HM_CONSTRUCT, HM_GET, HM_INSERT},
        hashsets::hashset_module,
        http::http_module,
        lists::{list_module, UnRecoverableResult},
        numbers::{self, realp},
        port_module,
        ports::{port_module_without_filesystem, EOF_OBJECTP_DEFINITION},
        process::process_module,
        process_module_sandbox,
        random::random_module,
        string_module, symbol_module,
        tcp::tcp_module,
        time::time_module,
        transducers::transducer_module,
        vectors::{
            flat_vector_construct, immutable_vectors_module, FLAT_VECTORP_DEFINITION,
            FLAT_VECTOR_CONSTRUCT_DEFINITION, FLAT_VECTOR_TO_LIST_DEFINITION,
            IMMUTABLE_VECTOR_CONSTRUCT_DEFINITION, LIST_VEC_NULL_DEFINITION,
            MAKE_VECTOR_DEFINITION, MUTABLE_VECTOR_CLEAR_DEFINITION, MUTABLE_VECTOR_POP_DEFINITION,
            MUTABLE_VECTOR_TO_STRING_DEFINITION, MUT_VECTOR_COPY_DEFINITION,
            MUT_VEC_APPEND_DEFINITION, MUT_VEC_CONSTRUCT_DEFINITION,
            MUT_VEC_CONSTRUCT_VEC_DEFINITION, MUT_VEC_GET_DEFINITION, MUT_VEC_LENGTH_DEFINITION,
            MUT_VEC_PUSH_DEFINITION, MUT_VEC_SET_DEFINITION, MUT_VEC_SWAP_DEFINITION,
            MUT_VEC_TO_LIST_DEFINITION, VECTOR_FILL_DEFINITION, VEC_APPEND_DEFINITION,
            VEC_CAR_DEFINITION, VEC_CDR_DEFINITION, VEC_CONS_DEFINITION, VEC_LENGTH_DEFINITION,
            VEC_PUSH_DEFINITION, VEC_RANGE_DEFINITION, VEC_REF_DEFINITION,
        },
        ControlOperations, IoFunctions, MetaOperations,
    },
    rerrs::ErrorKind,
    rvals::{
        as_underlying_type,
        cycles::{BreadthFirstSearchSteelValVisitor, SteelCycleCollector},
        CustomType, FromSteelVal, SteelString, ITERATOR_FINISHED, NUMBER_EQUALITY_MANY_DEFINITION,
    },
    steel_vm::{
        builtin::{get_function_metadata, get_function_name, BuiltInFunctionType},
        vm::{
            threads::{
                threading_module, BYTES_TO_SERIALIZED_DEFINITION, DESERIALIZE_VALUE_DEFINITION,
                SERIALIZED_TO_BYTES_DEFINITION, SERIALIZE_VALUE_DEFINITION,
            },
            DEBUG_GLOBALS_DEFINITION, GET_MODULE_CONTEXT_DEFINITION,
            GET_MODULE_RELATIVE_CONTEXT_DEFINITION, POP_MODULE_CONTEXT_DEFINITION,
            PUSH_MODULE_CONTEXT_DEFINITION,
        },
    },
    values::{
        closed::{HeapRef, MAKE_WEAK_BOX_DEFINITION, WEAK_BOX_VALUE_DEFINITION},
        functions::{attach_contract_struct, get_contract, LambdaMetadataTable},
        lists::{List, SteelList},
        structs::{
            build_type_id_module, make_struct_type, struct_update_primitive, SteelResult,
            StructRef, StructTypeDescriptor,
        },
    },
};

use crate::parser::parser::{ParseError, Parser};
use crate::primitives::ports::{eof, would_block_object};
use crate::values::closed::{
    MAKE_WILL_EXECUTOR_DEFINITION, WILL_EXECUTE_DEFINITION, WILL_REGISTER_DEFINITION,
};
use crate::values::port::MaybeBlocking;
use crate::values::port::{SteelPort, SteelPortRepr};

use crate::{
    rvals::IntoSteelVal,
    values::structs::{build_option_structs, build_result_structs},
};
use crate::{
    rvals::{Result, SteelVal},
    SteelErr,
};
use alloc::borrow::Cow;
use compact_str::CompactString;
use core::cmp::Ordering;
use once_cell::sync::Lazy;
use rustc_hash::{FxBuildHasher, FxHashMap, FxHashSet};
use std::path::{Path, PathBuf};
use steel_parser::{
    ast::ExprKind,
    interner::interned_current_memory_usage,
    parser::{ParserState, SourceId},
};

#[cfg(not(target_family = "wasm"))]
use crate::primitives::polling::polling_module;

#[cfg(target_family = "wasm")]
fn polling_module() -> BuiltInModule {
    let mut module = BuiltInModule::new("steel/polling".to_string());

    module
}

#[cfg(feature = "dylibs")]
use crate::steel_vm::ffi::ffi_module;

pub const CONSTANTS: &[&str] = &[
    "#%prim.+",
    "#%prim.i+",
    "#%prim.f+",
    "#%prim.*",
    "#%prim./",
    "#%prim.-",
    "#%prim.car",
    "#%prim.cdr",
    "#%prim.first",
    "#%prim.rest",
    "#%prim.null?",
    "#%prim.int?",
    "#%prim.float?",
    "#%prim.number?",
    "#%prim.string?",
    "#%prim.symbol?",
    "#%prim.vector?",
    "#%prim.list?",
    "#%prim.integer?",
    "#%prim.boolean?",
    "#%prim.=",
    "#%prim.equal?",
    "#%prim.>",
    "#%prim.>=",
    "#%prim.<",
    "#%prim.<=",
    "#%prim.string-append",
    "#%prim.string->list",
    "#%prim.string-upcase",
    "#%prim.string-lowercase",
    "#%prim.trim",
    "#%prim.trim-start",
    "#%prim.trim-end",
    "#%prim.split-whitespace",
    "#%prim.void",
    "#%prim.list->string",
    "#%prim.concat-symbols",
    "#%prim.string->int",
    "#%prim.even?",
    "#%prim.append",
    "#%prim.length",
    "#%prim.list->string",
    "#%prim.not",
];

#[macro_export]
macro_rules! define_modules {
    ($($name:tt => $func:expr,) * ) => {
        $(
            pub static $name: once_cell::sync::Lazy<BuiltInModule> = once_cell::sync::Lazy::new($func);
        )*
    };
}

#[cfg(feature = "sync")]
define_modules! {
    STEEL_MAP_MODULE => hashmap_module,
    STEEL_SET_MODULE => hashset_module,
    STEEL_LIST_MODULE => list_module,
    STEEL_STRING_MODULE => string_module,
    STEEL_VECTOR_MODULE => vector_module,
    STEEL_IMMUTABLE_VECTOR_MODULE => immutable_vectors_module,
    STEEL_BYTEVECTOR_MODULE => bytevector_module,
    STEEL_STREAM_MODULE => stream_module,
    STEEL_IDENTITY_MODULE => identity_module,
    STEEL_NUMBER_MODULE => number_module,
    STEEL_EQUALITY_MODULE => equality_module,
    STEEL_ORD_MODULE => ord_module,
    STEEL_TRANSDUCER_MODULE => transducer_module,
    STEEL_SYMBOL_MODULE => symbol_module,
    STEEL_IO_MODULE => io_module,
    STEEL_FS_MODULE => fs_module,
    STEEL_FS_MODULE_SB => fs_module_sandbox,
    STEEL_PROCESS_MODULE_SB => process_module_sandbox,
    STEEL_GIT_MODULE_SB => git_module_sandbox,
    STEEL_PORT_MODULE => port_module,
    STEEL_PORT_WITHOUT_FS_MODULE => port_module_without_filesystem,
    STEEL_META_MODULE => meta_module,
    STEEL_JSON_MODULE => json_module,
    STEEL_CONSTANTS_MODULE => constants_module,
    STEEL_SYNTAX_MODULE => syntax_module,
    STEEL_SANDBOXED_META_MODULE => sandboxed_meta_module,
    STEEL_PROCESS_MODULE => process_module,
    STEEL_RANDOM_MODULE => random_module,
    STEEL_RESULT_MODULE => build_result_structs,
    STEEL_TYPE_ID_MODULE => build_type_id_module,
    STEEL_OPTION_MODULE => build_option_structs,
    STEEL_THREADING_MODULE => threading_module,
    STEEL_TIME_MODULE => time_module,
    STEEL_MUTABLE_VECTOR_MODULE => mutable_vector_module,
    STEEL_PRIVATE_READER_MODULE => reader_module,
    STEEL_TCP_MODULE => tcp_module,
    STEEL_POLLING_MODULE => polling_module,
    STEEL_HTTP_MODULE => http_module,
    STEEL_PRELUDE_MODULE => prelude,
    STEEL_SB_PRELUDE => sandboxed_prelude,

    STEEL_GIT_MODULE => git_module,
    STEEL_HASH_MODULE => hashes_module,
    STEEL_MEMORY_MODULE => crate::memory_profile::memory_module,
}

steel_parser::process_state! {
    #[state(Constant)]
    #[cfg(all(feature = "dylibs", feature = "sync"))]
    pub static STEEL_FFI_MODULE: once_cell::sync::Lazy<BuiltInModule> =
        once_cell::sync::Lazy::new(ffi_module);
}

steel_parser::process_state! {
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static MAP_MODULE: BuiltInModule = hashmap_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static SET_MODULE: BuiltInModule = hashset_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static LIST_MODULE: BuiltInModule = list_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static STRING_MODULE: BuiltInModule = string_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static VECTOR_MODULE: BuiltInModule = vector_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static IMMUTABLE_VECTOR_MODULE: BuiltInModule = immutable_vectors_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static BYTEVECTOR_MODULE: BuiltInModule = bytevector_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static STREAM_MODULE: BuiltInModule = stream_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static IDENTITY_MODULE: BuiltInModule = identity_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static NUMBER_MODULE: BuiltInModule = number_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static EQUALITY_MODULE: BuiltInModule = equality_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static ORD_MODULE: BuiltInModule = ord_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static TRANSDUCER_MODULE: BuiltInModule = transducer_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static SYMBOL_MODULE: BuiltInModule = symbol_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static IO_MODULE: BuiltInModule = io_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static FS_MODULE: BuiltInModule = fs_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static FS_MODULE_SB: BuiltInModule = fs_module_sandbox();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static PROCESS_MODULE_SB: BuiltInModule = process_module_sandbox();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static GIT_MODULE_SB: BuiltInModule = git_module_sandbox();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static PORT_MODULE: BuiltInModule = port_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static PORT_MODULE_WITHOUT_FILESYSTEM: BuiltInModule = port_module_without_filesystem();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static META_MODULE: BuiltInModule = meta_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static JSON_MODULE: BuiltInModule = json_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static CONSTANTS_MODULE: BuiltInModule = constants_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static SYNTAX_MODULE: BuiltInModule = syntax_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static SANDBOXED_META_MODULE: BuiltInModule = sandboxed_meta_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static PROCESS_MODULE: BuiltInModule = process_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static RANDOM_MODULE: BuiltInModule = random_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static RESULT_MODULE: BuiltInModule = build_result_structs();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static TYPE_ID_MODULE: BuiltInModule = build_type_id_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static OPTION_MODULE: BuiltInModule = build_option_structs();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static TCP_MODULE: BuiltInModule = tcp_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static HTTP_MODULE: BuiltInModule = http_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static POLLING_MODULE: BuiltInModule = polling_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        #[cfg(feature = "dylibs")]
        pub static FFI_MODULE: BuiltInModule = ffi_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static PRELUDE_MODULE: BuiltInModule = prelude();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static SB_PRELUDE: BuiltInModule = sandboxed_prelude();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static TIME_MODULE: BuiltInModule = time_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static THREADING_MODULE: BuiltInModule = threading_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static MUTABLE_VECTOR_MODULE: BuiltInModule = mutable_vector_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static PRIVATE_READER_MODULE: BuiltInModule = reader_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static GIT_MODULE: BuiltInModule = git_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static HASHES_MODULE: BuiltInModule = hashes_module();
    }
    #[state(Remade)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static MEMORY_MODULE: BuiltInModule = crate::memory_profile::memory_module();
    }
}

steel_parser::process_state! {
    #[state(Constant)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub(crate) static PRELUDE_INTERNED_STRINGS: FxHashSet<InternedString> = PRELUDE_MODULE.with(|x| x.names().into_iter().map(|x| x.into()).collect());
    }
}

steel_parser::process_state! {
    #[state(Constant)]
    #[cfg(feature = "sync")]
    thread_local! {
        pub(crate) static PRELUDE_INTERNED_STRINGS: FxHashSet<InternedString> = STEEL_PRELUDE_MODULE.names().into_iter().map(|x| x.into()).collect();
    }
}

pub fn prelude() -> BuiltInModule {
    #[cfg(feature = "sync")]
    {
        BuiltInModule::new("steel/base")
            .with_module(STEEL_MAP_MODULE.clone())
            .with_module(STEEL_SET_MODULE.clone())
            .with_module(STEEL_LIST_MODULE.clone())
            .with_module(STEEL_STRING_MODULE.clone())
            .with_module(STEEL_VECTOR_MODULE.clone())
            .with_module(STEEL_STREAM_MODULE.clone())
            .with_module(STEEL_IDENTITY_MODULE.clone())
            .with_module(STEEL_NUMBER_MODULE.clone())
            .with_module(STEEL_EQUALITY_MODULE.clone())
            .with_module(STEEL_ORD_MODULE.clone())
            .with_module(STEEL_TRANSDUCER_MODULE.clone())
            .with_module(STEEL_SYMBOL_MODULE.clone())
            .with_module(STEEL_IO_MODULE.clone())
            .with_module(STEEL_FS_MODULE.clone())
            .with_module(STEEL_PORT_MODULE.clone())
            .with_module(STEEL_META_MODULE.clone())
            .with_module(STEEL_JSON_MODULE.clone())
            .with_module(STEEL_CONSTANTS_MODULE.clone())
            .with_module(STEEL_SYNTAX_MODULE.clone())
            .with_module(STEEL_PROCESS_MODULE.clone())
            .with_module(STEEL_RESULT_MODULE.clone())
            .with_module(STEEL_OPTION_MODULE.clone())
            .with_module(STEEL_TYPE_ID_MODULE.clone())
            .with_module(STEEL_TIME_MODULE.clone())
            .with_module(STEEL_THREADING_MODULE.clone())
            .with_module(STEEL_BYTEVECTOR_MODULE.clone())
    }

    #[cfg(not(feature = "sync"))]
    {
        BuiltInModule::new("steel/base")
            .with_module(MAP_MODULE.with(|x| x.clone()))
            .with_module(SET_MODULE.with(|x| x.clone()))
            .with_module(LIST_MODULE.with(|x| x.clone()))
            .with_module(STRING_MODULE.with(|x| x.clone()))
            .with_module(VECTOR_MODULE.with(|x| x.clone()))
            .with_module(STREAM_MODULE.with(|x| x.clone()))
            .with_module(IDENTITY_MODULE.with(|x| x.clone()))
            .with_module(NUMBER_MODULE.with(|x| x.clone()))
            .with_module(EQUALITY_MODULE.with(|x| x.clone()))
            .with_module(ORD_MODULE.with(|x| x.clone()))
            .with_module(TRANSDUCER_MODULE.with(|x| x.clone()))
            .with_module(SYMBOL_MODULE.with(|x| x.clone()))
            .with_module(IO_MODULE.with(|x| x.clone()))
            .with_module(FS_MODULE.with(|x| x.clone()))
            .with_module(PORT_MODULE.with(|x| x.clone()))
            .with_module(META_MODULE.with(|x| x.clone()))
            .with_module(JSON_MODULE.with(|x| x.clone()))
            .with_module(CONSTANTS_MODULE.with(|x| x.clone()))
            .with_module(SYNTAX_MODULE.with(|x| x.clone()))
            .with_module(PROCESS_MODULE.with(|x| x.clone()))
            .with_module(RESULT_MODULE.with(|x| x.clone()))
            .with_module(OPTION_MODULE.with(|x| x.clone()))
            .with_module(TYPE_ID_MODULE.with(|x| x.clone()))
            .with_module(TIME_MODULE.with(|x| x.clone()))
            .with_module(THREADING_MODULE.with(|x| x.clone()))
            .with_module(BYTEVECTOR_MODULE.with(|x| x.clone()))
    }
}

pub fn sandboxed_prelude() -> BuiltInModule {
    #[cfg(feature = "sync")]
    {
        BuiltInModule::new("steel/base")
            .with_module(STEEL_MAP_MODULE.clone())
            .with_module(STEEL_SET_MODULE.clone())
            .with_module(STEEL_LIST_MODULE.clone())
            .with_module(STEEL_STRING_MODULE.clone())
            .with_module(STEEL_VECTOR_MODULE.clone())
            .with_module(STEEL_STREAM_MODULE.clone())
            .with_module(STEEL_IDENTITY_MODULE.clone())
            .with_module(STEEL_NUMBER_MODULE.clone())
            .with_module(STEEL_EQUALITY_MODULE.clone())
            .with_module(STEEL_ORD_MODULE.clone())
            .with_module(STEEL_TRANSDUCER_MODULE.clone())
            .with_module(STEEL_SYMBOL_MODULE.clone())
            .with_module(STEEL_IO_MODULE.clone())
            .with_module(STEEL_FS_MODULE_SB.clone())
            .with_module(STEEL_PORT_WITHOUT_FS_MODULE.clone())
            .with_module(STEEL_SANDBOXED_META_MODULE.clone())
            .with_module(STEEL_JSON_MODULE.clone())
            .with_module(STEEL_CONSTANTS_MODULE.clone())
            .with_module(STEEL_SYNTAX_MODULE.clone())
            .with_module(STEEL_RESULT_MODULE.clone())
            .with_module(STEEL_OPTION_MODULE.clone())
            .with_module(STEEL_TYPE_ID_MODULE.clone())
            .with_module(STEEL_TIME_MODULE.clone())
            .with_module(STEEL_THREADING_MODULE.clone())
            .with_module(STEEL_BYTEVECTOR_MODULE.clone())
    }

    #[cfg(not(feature = "sync"))]
    {
        BuiltInModule::new("steel/base")
            .with_module(MAP_MODULE.with(|x| x.clone()))
            .with_module(SET_MODULE.with(|x| x.clone()))
            .with_module(LIST_MODULE.with(|x| x.clone()))
            .with_module(STRING_MODULE.with(|x| x.clone()))
            .with_module(VECTOR_MODULE.with(|x| x.clone()))
            .with_module(STREAM_MODULE.with(|x| x.clone()))
            .with_module(IDENTITY_MODULE.with(|x| x.clone()))
            .with_module(NUMBER_MODULE.with(|x| x.clone()))
            .with_module(EQUALITY_MODULE.with(|x| x.clone()))
            .with_module(ORD_MODULE.with(|x| x.clone()))
            .with_module(TRANSDUCER_MODULE.with(|x| x.clone()))
            .with_module(SYMBOL_MODULE.with(|x| x.clone()))
            .with_module(IO_MODULE.with(|x| x.clone()))
            .with_module(FS_MODULE_SB.with(|x| x.clone()))
            .with_module(PORT_MODULE_WITHOUT_FILESYSTEM.with(|x| x.clone()))
            .with_module(SANDBOXED_META_MODULE.with(|x| x.clone()))
            .with_module(JSON_MODULE.with(|x| x.clone()))
            .with_module(CONSTANTS_MODULE.with(|x| x.clone()))
            .with_module(SYNTAX_MODULE.with(|x| x.clone()))
            .with_module(RESULT_MODULE.with(|x| x.clone()))
            .with_module(OPTION_MODULE.with(|x| x.clone()))
            .with_module(TYPE_ID_MODULE.with(|x| x.clone()))
            .with_module(TIME_MODULE.with(|x| x.clone()))
            .with_module(THREADING_MODULE.with(|x| x.clone()))
            .with_module(BYTEVECTOR_MODULE.with(|x| x.clone()))
    }
}

// Rendering for the terminal is steel/markdown's job, loaded by `help`
fn render_as_md(text: String) {
    println!("{}", text);
}

pub fn bootstrap_globals(engine: &mut Engine) {
    engine.register_value("std::env::args", SteelVal::ListV(List::new()));

    engine.register_fn("##__module-get", BuiltInModule::get);
    engine.register_fn("%module-get%", BuiltInModule::get_or_error);
    engine.register_fn("%#maybe-module-get", BuiltInModule::try_get);

    engine.register_fn("load-from-module!", BuiltInModule::get);

    // Registering values in modules
    engine.register_fn("#%module", BuiltInModule::new::<String>);
    engine.register_fn(
        "#%module-add",
        |module: &mut BuiltInModule, name: SteelString, value: SteelVal| {
            module.register_value(&name, value);
        },
    );

    engine.register_fn(
        "#%module-add-doc",
        |module: &mut BuiltInModule, name: SteelString, value: String| {
            module.register_doc(
                Cow::Owned(name.as_str().to_string()),
                super::builtin::Documentation::Markdown(MarkdownDoc(value.into())),
            );
        },
    );

    engine.register_fn("%doc?", BuiltInModule::get_doc);
    engine.register_fn("%doc-string", BuiltInModule::get_doc_string);
    engine.register_value("%list-modules!", SteelVal::BuiltIn(list_modules));
    engine.register_fn("%module/lookup-function", BuiltInModule::search);
    engine.register_fn("%string->render-markdown", render_as_md);
    engine.register_fn(
        "%module-bound-identifiers->list",
        BuiltInModule::bound_identifiers,
    );

    // TODO: Provide a better version of this that is able to
    // reject anything larger than a certain amount. At this point
    // if the user attempts to type proto hash they could build something
    // large.
    engine.register_value("%proto-hash%", HM_CONSTRUCT);
    engine.register_value("%proto-hash-insert%", HM_INSERT);
    engine.register_value("%proto-hash-get%", HM_GET);
    engine.register_value("error!", ControlOperations::error());

    engine.register_value("error", ControlOperations::error());

    engine.register_value("#%error", ControlOperations::error());

    engine
        .register_value("#%box", SteelVal::BuiltIn(make_mutable_box))
        .register_value("#%mstruct", SteelVal::BuiltIn(make_packed_struct))
        .register_value("#%mstruct-ref", SteelVal::FuncV(packed_struct_ref))
        .register_value("#%mstruct-set!", SteelVal::FuncV(packed_struct_set))
        .register_value("#%struct-type-key", SteelVal::FuncV(struct_type_key));

    engine.register_fn("#%void", || SteelVal::Void);

    for definition in &[
        PUSH_MODULE_CONTEXT_DEFINITION,
        POP_MODULE_CONTEXT_DEFINITION,
        GET_MODULE_CONTEXT_DEFINITION,
        GET_MODULE_RELATIVE_CONTEXT_DEFINITION,
        SET_BOX_DEFINITION,
        UNBOX_DEFINITION,
    ] {
        let steel_val = match definition.func {
            BuiltInFunctionType::Reference(value) => SteelVal::FuncV(value),
            BuiltInFunctionType::Mutable(value) => SteelVal::MutFunc(value),
            BuiltInFunctionType::Context(value) => SteelVal::BuiltIn(value),
        };

        let names = std::iter::once(definition.name).chain(definition.aliases.iter().cloned());

        for name in names {
            engine.register_value(&format!("#%prim.{}", name), steel_val.clone());
        }
    }
}

pub fn private_prim_module() -> BuiltInModule {
    let mut module = BuiltInModule::new("#%private/steel/primitives");

    module.register_value("std::env::args", SteelVal::ListV(List::new()));

    module.register_fn("##__module-get", BuiltInModule::get);
    module.register_fn("%module-get%", BuiltInModule::get_or_error);
    module.register_fn("%#maybe-module-get", BuiltInModule::try_get);

    module.register_fn("load-from-module!", BuiltInModule::get);

    module.register_fn("#%void", || SteelVal::Void);

    // Registering values in modules
    module.register_fn("#%module", BuiltInModule::new::<String>);
    module.register_fn(
        "#%module-add",
        |module: &mut BuiltInModule, name: SteelString, value: SteelVal| {
            module.register_value(&name, value);
        },
    );

    module.register_fn(
        "#%module-add-doc",
        |module: &mut BuiltInModule, name: SteelString, value: String| {
            module.register_doc(
                Cow::Owned(name.as_str().to_string()),
                super::builtin::Documentation::Markdown(MarkdownDoc(value.into())),
            );
        },
    );

    module.register_fn("%doc?", BuiltInModule::get_doc);
    module.register_fn("%doc-string", BuiltInModule::get_doc_string);
    module.register_value("%list-modules!", SteelVal::BuiltIn(list_modules));
    module.register_fn("%module/lookup-function", BuiltInModule::search);
    module.register_fn("%string->render-markdown", render_as_md);
    module.register_fn(
        "%module-bound-identifiers->list",
        BuiltInModule::bound_identifiers,
    );
    module.register_value("%proto-hash%", HM_CONSTRUCT);
    module.register_value("%proto-hash-insert%", HM_INSERT);
    module.register_value("%proto-hash-get%", HM_GET);
    module.register_value("error!", ControlOperations::error());

    module.register_value("error", ControlOperations::error());

    module.register_value("#%error", ControlOperations::error());

    module
}

pub fn register_builtin_modules(engine: &mut Engine, sandbox: bool) {
    let prims = private_prim_module();
    engine.register_module(prims.clone());

    engine.register_module(crate::primitives::text::text_module());

    for (key, value) in prims.inner_map().iter() {
        engine.register_value(key, value.clone());
    }

    #[cfg(feature = "sync")]
    {
        engine
            .register_module(STEEL_MAP_MODULE.clone())
            .register_module(STEEL_SET_MODULE.clone())
            .register_module(STEEL_LIST_MODULE.clone())
            .register_module(STEEL_STRING_MODULE.clone())
            .register_module(STEEL_VECTOR_MODULE.clone())
            .register_module(STEEL_STREAM_MODULE.clone())
            .register_module(STEEL_IDENTITY_MODULE.clone())
            .register_module(STEEL_NUMBER_MODULE.clone())
            .register_module(STEEL_EQUALITY_MODULE.clone())
            .register_module(STEEL_ORD_MODULE.clone())
            .register_module(STEEL_TRANSDUCER_MODULE.clone())
            .register_module(STEEL_SYMBOL_MODULE.clone())
            .register_module(STEEL_IO_MODULE.clone())
            .register_module(STEEL_PORT_MODULE.clone())
            .register_module(STEEL_FS_MODULE.clone())
            .register_module(STEEL_META_MODULE.clone())
            .register_module(STEEL_JSON_MODULE.clone())
            .register_module(STEEL_CONSTANTS_MODULE.clone())
            .register_module(STEEL_SYNTAX_MODULE.clone())
            .register_module(STEEL_PROCESS_MODULE.clone())
            .register_module(STEEL_RESULT_MODULE.clone())
            .register_module(STEEL_OPTION_MODULE.clone())
            .register_module(STEEL_TYPE_ID_MODULE.clone())
            .register_module(STEEL_PRELUDE_MODULE.clone())
            .register_module(STEEL_TIME_MODULE.clone())
            .register_module(STEEL_RANDOM_MODULE.clone())
            .register_module(STEEL_THREADING_MODULE.clone())
            .register_module(STEEL_BYTEVECTOR_MODULE.clone());

        engine.register_module(STEEL_GIT_MODULE.clone());

        engine.register_module(STEEL_HASH_MODULE.clone());
        engine.register_module(STEEL_MEMORY_MODULE.clone());

        if !sandbox {
            engine
                .register_module(STEEL_TCP_MODULE.clone())
                .register_module(STEEL_HTTP_MODULE.clone())
                .register_module(STEEL_POLLING_MODULE.clone());
        } else {
            engine
                .register_module(STEEL_FS_MODULE_SB.clone())
                .register_module(STEEL_PROCESS_MODULE_SB.clone())
                .register_module(STEEL_GIT_MODULE_SB.clone())
                .register_module(STEEL_SANDBOXED_META_MODULE.clone())
                .register_module(STEEL_PORT_WITHOUT_FS_MODULE.clone())
                .register_module(STEEL_SB_PRELUDE.clone());
        }

        #[cfg(feature = "dylibs")]
        engine.register_module(STEEL_FFI_MODULE.clone());

        // Private module
        engine.register_module(STEEL_MUTABLE_VECTOR_MODULE.clone());
        engine.register_module(STEEL_PRIVATE_READER_MODULE.clone());
        engine.register_module(STEEL_IMMUTABLE_VECTOR_MODULE.clone());
    }

    #[cfg(not(feature = "sync"))]
    {
        engine
            .register_module(MAP_MODULE.with(|x| x.clone()))
            .register_module(SET_MODULE.with(|x| x.clone()))
            .register_module(LIST_MODULE.with(|x| x.clone()))
            .register_module(STRING_MODULE.with(|x| x.clone()))
            .register_module(VECTOR_MODULE.with(|x| x.clone()))
            .register_module(STREAM_MODULE.with(|x| x.clone()))
            .register_module(IDENTITY_MODULE.with(|x| x.clone()))
            .register_module(NUMBER_MODULE.with(|x| x.clone()))
            .register_module(EQUALITY_MODULE.with(|x| x.clone()))
            .register_module(ORD_MODULE.with(|x| x.clone()))
            .register_module(TRANSDUCER_MODULE.with(|x| x.clone()))
            .register_module(SYMBOL_MODULE.with(|x| x.clone()))
            .register_module(IO_MODULE.with(|x| x.clone()))
            .register_module(FS_MODULE.with(|x| x.clone()))
            .register_module(PORT_MODULE.with(|x| x.clone()))
            .register_module(META_MODULE.with(|x| x.clone()))
            .register_module(JSON_MODULE.with(|x| x.clone()))
            .register_module(CONSTANTS_MODULE.with(|x| x.clone()))
            .register_module(SYNTAX_MODULE.with(|x| x.clone()))
            .register_module(PROCESS_MODULE.with(|x| x.clone()))
            .register_module(RESULT_MODULE.with(|x| x.clone()))
            .register_module(OPTION_MODULE.with(|x| x.clone()))
            .register_module(TYPE_ID_MODULE.with(|x| x.clone()))
            .register_module(PRELUDE_MODULE.with(|x| x.clone()))
            .register_module(TIME_MODULE.with(|x| x.clone()))
            .register_module(RANDOM_MODULE.with(|x| x.clone()))
            .register_module(THREADING_MODULE.with(|x| x.clone()))
            .register_module(BYTEVECTOR_MODULE.with(|x| x.clone()));

        engine.register_module(GIT_MODULE.with(|x| x.clone()));

        engine.register_module(HASHES_MODULE.with(|x| x.clone()));
        engine.register_module(MEMORY_MODULE.with(|x| x.clone()));

        if !sandbox {
            engine
                .register_module(TCP_MODULE.with(|x| x.clone()))
                .register_module(HTTP_MODULE.with(|x| x.clone()))
                .register_module(POLLING_MODULE.with(|x| x.clone()));
        } else {
            engine
                .register_module(FS_MODULE_SB.with(|x| x.clone()))
                .register_module(PROCESS_MODULE_SB.with(|x| x.clone()))
                .register_module(GIT_MODULE_SB.with(|x| x.clone()))
                .register_module(SANDBOXED_META_MODULE.with(|x| x.clone()))
                .register_module(PORT_MODULE_WITHOUT_FILESYSTEM.with(|x| x.clone()))
                .register_module(SB_PRELUDE.with(|x| x.clone()));
        }

        #[cfg(feature = "dylibs")]
        engine.register_module(FFI_MODULE.with(|x| x.clone()));

        // Private module
        engine.register_module(MUTABLE_VECTOR_MODULE.with(|x| x.clone()));
        engine.register_module(PRIVATE_READER_MODULE.with(|x| x.clone()));

        engine.register_module(IMMUTABLE_VECTOR_MODULE.with(|x| x.clone()));
    }
}

steel_parser::process_state! {
    #[state(Constant)]
    pub static MODULE_IDENTIFIERS: Lazy<rustc_hash::FxHashSet<InternedString>> = Lazy::new(|| {
        let mut set = rustc_hash::FxHashSet::default();

        // TODO: Consolidate the prefixes and module names into one spot
        set.insert("%-builtin-module-steel/hash".into());
        set.insert("%-builtin-module-steel/sets".into());
        set.insert("%-builtin-module-steel/lists".into());
        set.insert("%-builtin-module-steel/strings".into());
        set.insert("%-builtin-module-steel/vectors".into());
        set.insert("%-builtin-module-steel/immutable-vectors".into());
        set.insert("%-builtin-module-steel/streams".into());
        set.insert("%-builtin-module-steel/identity".into());
        set.insert("%-builtin-module-steel/numbers".into());
        set.insert("%-builtin-module-steel/equality".into());
        set.insert("%-builtin-module-steel/ord".into());
        set.insert("%-builtin-module-steel/transducers".into());
        set.insert("%-builtin-module-steel/io".into());
        set.insert("%-builtin-module-steel/filesystem".into());
        set.insert("%-builtin-module-steel/ports".into());
        set.insert("%-builtin-module-steel/meta".into());
        set.insert("%-builtin-module-steel/constants".into());
        set.insert("%-builtin-module-steel/syntax".into());
        set.insert("%-builtin-module-steel/process".into());
        set.insert("%-builtin-module-steel/core/result".into());
        set.insert("%-builtin-module-steel/core/option".into());
        set.insert("%-builtin-module-steel/threads".into());
        set.insert("%-builtin-module-steel/bytevectors".into());
        set.insert("%-builtin-module-steel/base".into());

        set
    });
}

steel_parser::process_state! {
    #[state(Constant)]
    pub(crate) static PRELUDE_TO_RESERVED_MAP: Lazy<FxHashMap<String, InternedString>> =
        Lazy::new(|| {
            PRELUDE_INTERNED_STRINGS.with(|x| {
                x.iter()
                    .map(|x| {
                        (
                            x.resolve().to_string(),
                            (CompactString::new("#%prim.") + x.resolve()).into(),
                        )
                    })
                    .collect()
            })
        });
}

pub fn builtin_to_reserved(ident: &str) -> InternedString {
    if let Some(value) = PRELUDE_TO_RESERVED_MAP.get(ident) {
        *value
    } else {
        (CompactString::new("#%prim.") + ident).into()
    }
}

// TODO: Do the same for the single threaded version as well

pub(crate) fn constant_primitives(
) -> crate::values::HashMap<InternedString, SteelVal, FxBuildHasher> {
    #[cfg(feature = "sync")]
    {
        CONSTANT_PRIMITIVES.clone()
    }

    #[cfg(not(feature = "sync"))]
    {
        CONSTANT_PRIMITIVES.with(|x| x.clone())
    }
}

steel_parser::process_state! {
    #[state(Constant)]
    #[cfg(feature = "sync")]
    pub static CONSTANT_PRIMITIVES: Lazy<
        crate::values::HashMap<InternedString, SteelVal, FxBuildHasher>,
    > = Lazy::new(|| STEEL_PRELUDE_MODULE.constant_funcs());
}

steel_parser::process_state! {
    #[state(Constant)]
    #[cfg(not(feature = "sync"))]
    thread_local! {
        pub static CONSTANT_PRIMITIVES: crate::values::HashMap<InternedString, SteelVal, FxBuildHasher> = {
            PRELUDE_MODULE.with(|x| x.constant_funcs())
        };
    }
}

// TODO: Make the prelude string generation lazy - so that
// the first time we load (steel/base) we don't have to regenerate
// the string. Probably just need a lazy static for loading 'steel/base'
// and then reference that directly.
pub static ALL_MODULES: &str = r#"
    (require-builtin steel/hash)
    (require-builtin steel/sets)
    (require-builtin steel/lists)
    (require-builtin steel/strings)
    (require-builtin steel/symbols)
    (require-builtin steel/vectors)
    (require-builtin steel/immutable-vectors)
    (require-builtin steel/streams)
    (require-builtin steel/identity)
    (require-builtin steel/numbers)
    (require-builtin steel/equality)
    (require-builtin steel/ord)
    (require-builtin steel/transducers)
    (require-builtin steel/io)
    (require-builtin steel/filesystem)
    (require-builtin steel/ports)
    (require-builtin steel/meta)
    (require-builtin steel/json)
    (require-builtin steel/constants)
    (require-builtin steel/syntax)
    (require-builtin steel/process)
    (require-builtin steel/core/result)
    (require-builtin steel/core/option)
    (require-builtin steel/core/types)
    (require-builtin steel/threads)
    (require-builtin steel/bytevectors)

    (require-builtin steel/hash as #%prim.)
    (require-builtin steel/sets as #%prim.)
    (require-builtin steel/lists as #%prim.)
    (require-builtin steel/strings as #%prim.)
    (require-builtin steel/symbols as #%prim.)
    (require-builtin steel/vectors as #%prim.)
    (require-builtin steel/immutable-vectors as #%prim.)
    (require-builtin steel/streams as #%prim.)
    (require-builtin steel/identity as #%prim.)
    (require-builtin steel/numbers as #%prim.)
    (require-builtin steel/equality as #%prim.)
    (require-builtin steel/ord as #%prim.)
    (require-builtin steel/transducers as #%prim.)
    (require-builtin steel/io as #%prim.)
    (require-builtin steel/filesystem as #%prim.)
    (require-builtin steel/ports as #%prim.)
    (require-builtin steel/meta as #%prim.)
    (require-builtin steel/json as #%prim.)
    (require-builtin steel/constants as #%prim.)
    (require-builtin steel/syntax as #%prim.)
    (require-builtin steel/process as #%prim.)
    (require-builtin steel/core/result as #%prim.)
    (require-builtin steel/core/option as #%prim.)
    (require-builtin steel/core/types as #%prim.)
    (require-builtin steel/threads as #%prim.)
    (require-builtin steel/bytevectors as #%prim.)
"#;

pub static ALL_MODULES_RESERVED: &str = r#"
    (require-builtin steel/hash as #%prim.)
    (require-builtin steel/sets as #%prim.)
    (require-builtin steel/lists as #%prim.)
    (require-builtin steel/strings as #%prim.)
    (require-builtin steel/symbols as #%prim.)
    (require-builtin steel/vectors as #%prim.)
    (require-builtin steel/immutable-vectors as #%prim.)
    (require-builtin steel/streams as #%prim.)
    (require-builtin steel/identity as #%prim.)
    (require-builtin steel/numbers as #%prim.)
    (require-builtin steel/equality as #%prim.)
    (require-builtin steel/ord as #%prim.)
    (require-builtin steel/transducers as #%prim.)
    (require-builtin steel/io as #%prim.)
    (require-builtin steel/filesystem as #%prim.)
    (require-builtin steel/ports as #%prim.)
    (require-builtin steel/meta as #%prim.)
    (require-builtin steel/json as #%prim.)
    (require-builtin steel/constants as #%prim.)
    (require-builtin steel/syntax as #%prim.)
    (require-builtin steel/process as #%prim.)
    (require-builtin steel/core/result as #%prim.)
    (require-builtin steel/core/option as #%prim.)
    (require-builtin steel/core/types as #%prim.)
    (require-builtin steel/threads as #%prim.)
    (require-builtin steel/bytevectors as #%prim.)
"#;

pub static SANDBOXED_MODULES: &str = r#"
    (require-builtin steel/hash)
    (require-builtin steel/sets)
    (require-builtin steel/lists)
    (require-builtin steel/strings)
    (require-builtin steel/symbols)
    (require-builtin steel/vectors)
    (require-builtin steel/immutable-vectors)
    (require-builtin steel/streams)
    (require-builtin steel/identity)
    (require-builtin steel/numbers)
    (require-builtin steel/equality)
    (require-builtin steel/ord)
    (require-builtin steel/transducers)
    (require-builtin steel/io)
    (require-builtin steel/meta)
    (require-builtin steel/json)
    (require-builtin steel/constants)
    (require-builtin steel/syntax)
"#;

// TODO: Clean this up a lot
fn vector_module() -> BuiltInModule {
    let mut module = BuiltInModule::new("steel/vectors");
    module
        .register_native_fn_definition(MUT_VEC_CONSTRUCT_DEFINITION)
        .register_native_fn_definition(MUT_VEC_SWAP_DEFINITION)
        .register_native_fn_definition(MUT_VEC_CONSTRUCT_VEC_DEFINITION)
        .register_native_fn_definition(MAKE_VECTOR_DEFINITION)
        .register_native_fn_definition(MUT_VEC_TO_LIST_DEFINITION)
        .register_native_fn_definition(VECTOR_FILL_DEFINITION)
        .register_native_fn_definition(MUT_VECTOR_COPY_DEFINITION)
        .register_native_fn_definition(MUT_VEC_PUSH_DEFINITION)
        .register_native_fn_definition(MUT_VEC_LENGTH_DEFINITION)
        .register_native_fn_definition(VEC_LENGTH_DEFINITION)
        .register_native_fn_definition(FLAT_VECTOR_CONSTRUCT_DEFINITION)
        .register_native_fn_definition(FLAT_VECTORP_DEFINITION)
        .register_native_fn_definition(FLAT_VECTOR_TO_LIST_DEFINITION)
        .register_native_fn_definition(MUT_VEC_APPEND_DEFINITION)
        .register_native_fn_definition(MUT_VEC_GET_DEFINITION)
        .register_native_fn_definition(MUT_VEC_SET_DEFINITION)
        // Immutable vector operations
        .register_native_fn_definition(IMMUTABLE_VECTOR_CONSTRUCT_DEFINITION)
        .register_native_fn_definition(VEC_CONS_DEFINITION)
        .register_native_fn_definition(VEC_CAR_DEFINITION)
        .register_native_fn_definition(VEC_CDR_DEFINITION)
        .register_native_fn_definition(LIST_VEC_NULL_DEFINITION)
        .register_native_fn_definition(VEC_PUSH_DEFINITION)
        .register_native_fn_definition(VEC_RANGE_DEFINITION)
        .register_native_fn_definition(VEC_APPEND_DEFINITION)
        // TODO: This has to be cleaned up
        .register_native_fn_definition(VEC_REF_DEFINITION)
        .register_native_fn_definition(MUTABLE_VECTOR_CLEAR_DEFINITION)
        .register_native_fn_definition(MUTABLE_VECTOR_TO_STRING_DEFINITION)
        .register_native_fn_definition(MUTABLE_VECTOR_POP_DEFINITION);
    module
}

/// Returns true if the given value is exactly `#false`.
///
/// (not value) -> boolean?
///
/// * `value` : any — the value to test
///
/// # Examples
/// ```scheme
/// > (not #false)
/// #true
///
/// > (not #true)
/// #false
///
/// > (not "hello")
/// #false
/// ```
#[steel_derive::function(name = "not", constant = true, args(Any), raises = Never)]
pub fn not(value: &SteelVal) -> bool {
    matches!(value, SteelVal::BoolV(false))
}

/// Returns true if the value is a string.
///
/// (string? value) -> boolean?
///
/// * `value` : any — the value to test
///
/// # Examples
/// ```scheme
/// > (string? "hello")
/// #true
///
/// > (string? 'foo)
/// #false
/// ```
#[steel_derive::function(name = "string?", constant = true, args(Any), raises = Never)]
pub fn stringp(value: &SteelVal) -> bool {
    matches!(value, SteelVal::StringV(_))
}

/// Returns `#t` if the value is a mutable vector.
///
/// (mutable-vector? value) -> bool?
///
/// # Examples
/// ```scheme
/// > (mutable-vector? (vector 1 2))
/// #true
///
/// > (mutable-vector? #(1 2))
/// #false
/// ```
#[steel_derive::function(name = "mutable-vector?", args(Any), raises = Never)]
pub fn mutable_vectorp(value: &SteelVal) -> bool {
    matches!(value, SteelVal::MutableVector(_))
}

/// Returns `#t` if the value is an immutable vector.
///
/// (immutable-vector? value) -> bool?
///
/// # Examples
/// ```scheme
/// > (immutable-vector? #(1 2))
/// #true
///
/// > (immutable-vector? (vector 1 2))
/// #false
/// ```
#[steel_derive::function(name = "immutable-vector?", args(Any), raises = Never)]
pub fn immutable_vectorp(value: &SteelVal) -> bool {
    matches!(value, SteelVal::VectorV(_))
}

/// Returns `#t` if the value is a character.
///
/// (char? value) -> bool?
///
/// # Examples
/// ```scheme
/// > (char? #\a)
/// #true
///
/// > (char? "a")
/// #false
/// ```
#[steel_derive::function(name = "char?", args(Any), raises = Never)]
pub fn charp(value: &SteelVal) -> bool {
    matches!(value, SteelVal::CharV(_))
}

/// Returns `#t` if the value is a future.
///
/// (future? value) -> bool?
#[steel_derive::function(name = "future?", args(Any), raises = Never)]
pub fn futurep(value: &SteelVal) -> bool {
    matches!(value, SteelVal::FutureV(_))
}

/// Returns `#t` if the value is an atom, meaning a number, string, symbol,
/// boolean or character.
///
/// (atom? value) -> bool?
///
/// # Examples
/// ```scheme
/// > (atom? 'foo)
/// #true
///
/// > (atom? (list 1 2))
/// #false
/// ```
#[steel_derive::function(name = "atom?", args(Any), raises = Never)]
pub fn atomp(value: &SteelVal) -> bool {
    matches!(
        value,
        SteelVal::NumV(_)
            | SteelVal::IntV(_)
            | SteelVal::StringV(_)
            | SteelVal::SymbolV(_)
            | SteelVal::BoolV(_)
            | SteelVal::CharV(_)
    )
}

/// Returns `#t` if the value is an iterator (for internal use).
///
/// (%iterator? value) -> bool?
#[steel_derive::function(name = "%iterator?", args(Any), raises = Never)]
pub fn iteratorp(value: &SteelVal) -> bool {
    matches!(value, SteelVal::BoxedIterator(_))
}

/// Returns `#t` if the value is a syntax object.
///
/// (syntax? value) -> bool?
#[steel_derive::function(name = "syntax?", args(Any), raises = Never)]
pub fn syntaxp(value: &SteelVal) -> bool {
    matches!(value, SteelVal::SyntaxObject(_))
}

/// Returns true if the value is a list.
///
/// (list? value) -> boolean?
///
/// * `value` : any — the value to test
///
/// # Examples
/// ```scheme
/// > (list? '(1 2 3))
/// #true
///
/// > (list? "not-a-list")
/// #false
/// ```
#[steel_derive::function(name = "list?", constant = true, args(Any), raises = Never)]
pub fn listp(value: &SteelVal) -> bool {
    matches!(value, SteelVal::ListV(_))
}

/// Returns true if the value is a vector (mutable or immutable).
///
/// (vector? value) -> boolean?
///
/// * `value` : any — the value to test
///
/// # Examples
/// ```scheme
/// > (vector? #(1 2 3))
/// #true
///
/// > (vector? 'foo)
/// #false
/// ```
#[steel_derive::function(name = "vector?", constant = true, args(Any), raises = Never)]
pub fn vectorp(value: &SteelVal) -> bool {
    matches!(
        value,
        SteelVal::VectorV(_) | SteelVal::MutableVector(_) | SteelVal::FlatVector(_)
    )
}

/// Returns true if the value is a symbol.
///
/// (symbol? value) -> boolean?
///
/// * `value` : any — the value to test
///
/// # Examples
/// ```scheme
/// > (symbol? 'hello)
/// #true
///
/// > (symbol? "hello")
/// #false
/// ```
#[steel_derive::function(name = "symbol?", constant = true, args(Any), raises = Never)]
pub fn symbolp(value: &SteelVal) -> bool {
    matches!(value, SteelVal::SymbolV(_))
}

/// Returns true if the value is a hash map.
///
/// (hash? value) -> boolean?
///
/// * `value` : any — the value to test
///
/// # Examples
/// ```scheme
/// > (hash? (hash 'a 10 'b 20))
/// #true
///
/// > (hash? '(a b c))
/// #false
/// ```
#[steel_derive::function(name = "hash?", constant = true, args(Any), raises = Never)]
pub fn hashp(value: &SteelVal) -> bool {
    matches!(value, SteelVal::HashMapV(_))
}

/// Returns true if the value is a hash set.
///
/// (set? value) -> boolean?
///
/// * `value` : any — the value to test
///
/// # Examples
/// ```scheme
/// > (set? (hashset 10 20 30 40))
/// #true
///
/// > (set? "abc")
/// #false
/// ```
#[steel_derive::function(name = "set?", constant = true, args(Any), raises = Never)]
pub fn hashsetp(value: &SteelVal) -> bool {
    matches!(value, SteelVal::HashSetV(_))
}

#[steel_derive::function(
    name = "continuation?",
    constant = true,
    args(Any),
    raises = Never
)]
pub fn continuationp(value: &SteelVal) -> bool {
    matches!(value, SteelVal::ContinuationFunction(_))
}

/// Returns true if the value is a boolean (`#true` or `#false`).
///
/// (boolean? value) -> boolean?
///
/// * `value` : any — the value to test
///
/// # Examples
/// ```scheme
/// > (boolean? #true)
/// #true
///
/// > (boolean? #false)
/// #true
///
/// > (boolean? 0)
/// #false
/// ```
#[steel_derive::function(name = "boolean?", constant = true, args(Any), raises = Never)]
pub fn booleanp(value: &SteelVal) -> bool {
    matches!(value, SteelVal::BoolV(_))
}

/// Alias for `boolean?`. Returns true if the value is a boolean.
///
/// (bool? value) -> boolean?
///
/// * `value` : any — the value to test
///
/// # Examples
/// ```scheme
/// > (bool? #false)
/// #true
///
/// > (bool? "hi")
/// #false
/// ```
#[steel_derive::function(name = "bool?", constant = true, args(Any), raises = Never)]
pub fn boolp(value: &SteelVal) -> bool {
    matches!(value, SteelVal::BoolV(_))
}

/// Returns true if the value is `void`.
///
/// (void? value) -> boolean?
///
/// * `value` : any — the value to test
///
/// # Examples
/// ```scheme
/// > (void? void)
/// #true
///
/// > (void? 42)
/// #false
/// ```
#[steel_derive::function(name = "void?", constant = true, args(Any), raises = Never)]
pub fn voidp(value: &SteelVal) -> bool {
    matches!(value, SteelVal::Void)
}

/// Checks if the given value is a box made with `box`.
///
/// (box? value) -> bool?
///
/// * value : any? - The value to check
///
/// # Examples
/// ```scheme
/// > (box? (box 1))
/// #true
///
/// > (box? 1)
/// #false
/// ```
#[steel_derive::function(name = "box?", constant = true, args(Any), raises = Never)]
pub fn boxp(value: &SteelVal) -> bool {
    matches!(value, SteelVal::HeapAllocated(_))
}

#[steel_derive::function(name = "struct?", constant = true, args(Any), raises = Never)]
pub fn structp(value: &SteelVal) -> bool {
    match value {
        SteelVal::CustomStruct(s) => s.is_transparent(),
        SteelVal::MutableStruct(s) => s.is_transparent(),
        _ => false,
    }
}

#[steel_derive::function(name = "port?", constant = true, args(Any), raises = Never)]
pub fn portp(value: &SteelVal) -> bool {
    matches!(value, SteelVal::PortV(..))
}

#[steel_derive::function(
    name = "#%private-struct?",
    constant = true,
    args(Any),
    raises = Never
)]
pub fn private_structp(value: &SteelVal) -> bool {
    matches!(
        value,
        SteelVal::CustomStruct(_) | SteelVal::MutableStruct(_)
    )
}

#[steel_derive::function(
    name = "error-object?",
    constant = true,
    args(Any),
    raises = Never
)]
pub fn error_objectp(value: &SteelVal) -> bool {
    let SteelVal::Custom(val) = value else {
        return false;
    };

    // let cell: &RefCell<_> = &*val;
    as_underlying_type::<SteelErr>(val.read().as_ref()).is_some()
}

#[steel_derive::function(name = "#%function-pointer?", args(Any), raises = Never)]
pub fn is_function_pointer(value: &SteelVal) -> bool {
    matches!(value, |SteelVal::FuncV(_)| SteelVal::BoxedFunction(_)
        | SteelVal::MutFunc(_))
}

/// Returns true if the value is a function or callable.
///
/// (function? value) -> boolean?
///
/// * `value` : any — the value to test
///
/// # Examples
/// ```scheme
/// > (function? (lambda (x) x))
/// #true
///
/// > (function? map)
/// #true
///
/// > (function? 42)
/// #false
/// ```
#[steel_derive::function(name = "function?", constant = true, args(Any), raises = Never)]
pub fn functionp(value: &SteelVal) -> bool {
    matches!(
        value,
        SteelVal::Closure(_)
            | SteelVal::FuncV(_)
            | SteelVal::BoxedFunction(_)
            | SteelVal::ContinuationFunction(_)
            | SteelVal::MutFunc(_)
            | SteelVal::BuiltIn(_)
    )
}

#[steel_derive::function(name = "procedure?", constant = true, args(Any), raises = Never)]
pub fn procedurep(value: &SteelVal) -> bool {
    if let SteelVal::CustomStruct(s) = value {
        return s.maybe_proc().map(|x| procedurep(x)).unwrap_or(false);
    }

    if let SteelVal::MutableStruct(s) = value {
        return s.maybe_proc().map(|x| procedurep(&x)).unwrap_or(false);
    }

    matches!(
        value,
        SteelVal::Closure(_)
            | SteelVal::FuncV(_)
            | SteelVal::BoxedFunction(_)
            | SteelVal::ContinuationFunction(_)
            | SteelVal::MutFunc(_)
            | SteelVal::BuiltIn(_)
    )
}
/// The name of a host value's type, which is what `(custom "...")` in a
/// signature refers to, or `#false` for any other value.
#[steel_derive::function(name = "#%custom-type-name", args(Any), raises = Never)]
pub fn custom_type_name(value: &SteelVal) -> SteelVal {
    match value {
        SteelVal::Custom(custom) => SteelVal::StringV(custom.read().name().into()),
        _ => SteelVal::BoolV(false),
    }
}

fn identity_module() -> BuiltInModule {
    let mut module = BuiltInModule::new("steel/identity");
    module
        .register_native_fn_definition(NOT_DEFINITION)
        .register_native_fn_definition(numbers::COMPLEXP_DEFINITION)
        .register_native_fn_definition(numbers::EXACT_INTEGERP_DEFINITION)
        .register_native_fn_definition(numbers::FLOATP_DEFINITION)
        .register_native_fn_definition(numbers::INTEGERP_DEFINITION)
        .register_native_fn_definition(numbers::INTP_DEFINITION)
        .register_native_fn_definition(numbers::FIXNUMP_DEFINITION)
        .register_native_fn_definition(numbers::NUMBERP_DEFINITION)
        .register_native_fn_definition(numbers::RATIONALP_DEFINITION)
        .register_native_fn_definition(numbers::REALP_DEFINITION)
        .register_native_fn_definition(STRINGP_DEFINITION)
        .register_native_fn_definition(LISTP_DEFINITION)
        .register_native_fn_definition(VECTORP_DEFINITION)
        .register_native_fn_definition(SYMBOLP_DEFINITION)
        .register_native_fn_definition(HASHP_DEFINITION)
        .register_native_fn_definition(HASHSETP_DEFINITION)
        .register_native_fn_definition(CONTINUATIONP_DEFINITION)
        .register_native_fn_definition(BOOLEANP_DEFINITION)
        .register_native_fn_definition(BOOLP_DEFINITION)
        .register_native_fn_definition(VOIDP_DEFINITION)
        .register_native_fn_definition(BOXP_DEFINITION)
        .register_native_fn_definition(STRUCTP_DEFINITION)
        .register_native_fn_definition(PORTP_DEFINITION)
        .register_native_fn_definition(EOF_OBJECTP_DEFINITION)
        .register_native_fn_definition(PRIVATE_STRUCTP_DEFINITION)
        .register_native_fn_definition(ERROR_OBJECTP_DEFINITION)
        .register_native_fn_definition(MUTABLE_VECTORP_DEFINITION)
        .register_native_fn_definition(IMMUTABLE_VECTORP_DEFINITION)
        .register_native_fn_definition(CHARP_DEFINITION)
        .register_native_fn_definition(FUTUREP_DEFINITION)
        .register_native_fn_definition(FUNCTIONP_DEFINITION)
        .register_native_fn_definition(IS_FUNCTION_POINTER_DEFINITION)
        .register_native_fn_definition(PROCEDUREP_DEFINITION)
        .register_native_fn_definition(ATOMP_DEFINITION)
        .register_native_fn_definition(CUSTOM_TYPE_NAME_DEFINITION);
    module
}

// Streams are written in scheme, in `#%private/steel/streams`. The module
// stays so that requiring it still works.
fn stream_module() -> BuiltInModule {
    BuiltInModule::new("steel/streams")
}

// fn contract_module() -> BuiltInModule {
//     let mut module = BuiltInModule::new("steel/contracts");
//     module
//         .register_value("bind/c", contracts::BIND_CONTRACT_TO_FUNCTION)
//         .register_value("make-flat/c", contracts::MAKE_FLAT_CONTRACT)
//         .register_value(
//             "make-dependent-function/c",
//             contracts::MAKE_DEPENDENT_CONTRACT,
//         )
//         .register_value("make-function/c", contracts::MAKE_FUNCTION_CONTRACT)
//         .register_value("make/c", contracts::MAKE_C);

//     module
// }

fn number_module() -> BuiltInModule {
    let mut module = BuiltInModule::new("steel/numbers");
    module
        .register_native_fn_definition(numbers::ADD_PRIMITIVE_DEFINITION)
        .register_native_fn_definition(numbers::FLOAT_ADD_DEFINITION)
        .register_native_fn_definition(numbers::MULTIPLY_PRIMITIVE_DEFINITION)
        .register_native_fn_definition(numbers::DIVIDE_PRIMITIVE_DEFINITION)
        .register_native_fn_definition(numbers::SUBTRACT_PRIMITIVE_DEFINITION)
        .register_native_fn_definition(numbers::TRUNCATE_DEFINITION)
        .register_native_fn_definition(numbers::EVEN_DEFINITION)
        .register_native_fn_definition(numbers::ODD_DEFINITION)
        .register_native_fn_definition(numbers::ARITHMETIC_SHIFT_DEFINITION)
        .register_native_fn_definition(numbers::ABS_DEFINITION)
        .register_native_fn_definition(numbers::NANP_DEFINITION)
        .register_native_fn_definition(numbers::ZEROP_DEFINITION)
        .register_native_fn_definition(numbers::POSITIVEP_DEFINITION)
        .register_native_fn_definition(numbers::NEGATIVEP_DEFINITION)
        .register_native_fn_definition(numbers::CEILING_DEFINITION)
        .register_native_fn_definition(numbers::DENOMINATOR_DEFINITION)
        .register_native_fn_definition(numbers::EXACTP_DEFINITION)
        .register_native_fn_definition(numbers::EXACT_INTEGER_SQRT_DEFINITION)
        .register_native_fn_definition(numbers::EXPT_DEFINITION)
        .register_native_fn_definition(numbers::EXP_DEFINITION)
        .register_native_fn_definition(numbers::FINITEP_DEFINITION)
        .register_native_fn_definition(numbers::FLOOR_DEFINITION)
        .register_native_fn_definition(numbers::INEXACTP_DEFINITION)
        .register_native_fn_definition(numbers::INEXACT_DEFINITION)
        .register_native_fn_definition(numbers::EXACT_DEFINITION)
        .register_native_fn_definition(numbers::INFINITEP_DEFINITION)
        .register_native_fn_definition(numbers::LOG_DEFINITION)
        .register_native_fn_definition(numbers::MAGNITUDE_DEFINITION)
        .register_native_fn_definition(numbers::ANGLE_DEFINITION)
        .register_native_fn_definition(numbers::MAKE_RECTANGULAR_DEFINITION)
        .register_native_fn_definition(numbers::MAKE_POLAR_DEFINITION)
        .register_native_fn_definition(numbers::REAL_PART_DEFINITION)
        .register_native_fn_definition(numbers::IMAG_PART_DEFINITION)
        .register_native_fn_definition(numbers::NUMERATOR_DEFINITION)
        .register_native_fn_definition(numbers::TRUNCATE_SLASH_DEFINITION)
        .register_native_fn_definition(numbers::TRUNCATE_QUOTIENT_DEFINITION)
        .register_native_fn_definition(numbers::TRUNCATE_REMAINDER_DEFINITION)
        .register_native_fn_definition(numbers::FLOOR_SLASH_DEFINITION)
        .register_native_fn_definition(numbers::FLOOR_QUOTIENT_DEFINITION)
        .register_native_fn_definition(numbers::FLOOR_REMAINDER_DEFINITION)
        .register_native_fn_definition(numbers::EUCLIDEAN_SLASH_DEFINITION)
        .register_native_fn_definition(numbers::EUCLIDEAN_QUOTIENT_DEFINITION)
        .register_native_fn_definition(numbers::EUCLIDEAN_REMAINDER_DEFINITION)
        .register_native_fn_definition(numbers::QUOTIENT_DEFINITION)
        .register_native_fn_definition(numbers::REMAINDER_DEFINITION)
        .register_native_fn_definition(numbers::MODULO_DEFINITION)
        .register_native_fn_definition(numbers::ROUND_DEFINITION)
        .register_native_fn_definition(numbers::SQUARE_DEFINITION)
        .register_native_fn_definition(numbers::SQRT_DEFINITION)
        .register_native_fn_definition(numbers::SIN_DEFINITION)
        .register_native_fn_definition(numbers::COS_DEFINITION)
        .register_native_fn_definition(numbers::TAN_DEFINITION)
        .register_native_fn_definition(numbers::ASIN_DEFINITION)
        .register_native_fn_definition(numbers::ACOS_DEFINITION)
        .register_native_fn_definition(numbers::ATAN_DEFINITION)
        .register_native_fn_definition(numbers::BITWISE_AND_DEFINITION)
        .register_native_fn_definition(numbers::BITWISE_IOR_DEFINITION)
        .register_native_fn_definition(numbers::BITWISE_XOR_DEFINITION)
        .register_native_fn_definition(numbers::BITWISE_NOT_DEFINITION);

    module
}

#[inline(always)]
pub fn equality_primitive(args: &[SteelVal]) -> Result<SteelVal> {
    Ok(SteelVal::BoolV(args.windows(2).all(|x| x[0] == x[1])))
}

#[inline(always)]
fn ordering_primitive(
    args: &[SteelVal],
    name: &'static str,
    holds: fn(Ordering) -> bool,
) -> Result<SteelVal> {
    if args.is_empty() {
        stop!(ArityMismatch => format!("{} expected at least one argument", name));
    }

    // One value is checked too
    if let [value] = args {
        if !is_real_number(value) && value.partial_cmp(value).is_none() {
            stop!(TypeMismatch => format!("{} expected a comparable value, found: {}", name, value));
        }
    }

    let mut result = true;

    for pair in args.windows(2) {
        match pair[0].partial_cmp(&pair[1]) {
            Some(ordering) => result &= holds(ordering),
            // NaN is no order with anything, which is false
            None if is_real_number(&pair[0]) && is_real_number(&pair[1]) => result = false,
            None => {
                stop!(TypeMismatch => format!(
                    "{} expected comparable values, found: {} and {}",
                    name, pair[0], pair[1]
                ))
            }
        }
    }

    Ok(SteelVal::BoolV(result))
}

// Two real numbers without an order: one is NaN, so the comparison is false
pub(crate) fn real_pair(a: &SteelVal, b: &SteelVal) -> bool {
    is_real_number(a) && is_real_number(b)
}

fn is_real_number(value: &SteelVal) -> bool {
    matches!(
        value,
        SteelVal::IntV(_)
            | SteelVal::NumV(_)
            | SteelVal::Rational(_)
            | SteelVal::BigNum(_)
            | SteelVal::BigRational(_)
    )
}

pub fn gte_primitive(args: &[SteelVal]) -> Result<SteelVal> {
    ordering_primitive(args, ">=", |ordering| ordering != Ordering::Less)
}

#[inline(always)]
pub fn lte_primitive(args: &[SteelVal]) -> Result<SteelVal> {
    ordering_primitive(args, "<=", |ordering| ordering != Ordering::Greater)
}

#[inline(always)]
pub fn lt_primitive(args: &[SteelVal]) -> Result<SteelVal> {
    ordering_primitive(args, "<", |ordering| ordering == Ordering::Less)
}

#[inline(always)]
pub fn gt_primitive(args: &[SteelVal]) -> Result<SteelVal> {
    ordering_primitive(args, ">", |ordering| ordering == Ordering::Greater)
}

/// Checks two values for pointer equality, i.e. returns #t if the two values
/// refer to the same object.
///
/// # Examples
/// ```scheme
/// (eq? 'yes 'yes) ;; => #t
/// (eq? 'yes 'no) ;; => #f
/// (eq? (* 6 7) 42) ;; => #t
/// (eq? (list 10) (list 10)) ;; => #f
/// ```
#[steel_derive::function(name = "eq?", returns = Bool, args(Any, Any), raises = Never)]
pub fn eq(left: &SteelVal, right: &SteelVal) -> Result<SteelVal> {
    Ok(SteelVal::BoolV(left.ptr_eq(&right)))
}

/// Checks two values for value equality, i.e. returns #t if the two values
/// are the same data type, and also are equal recursively structurally.
///
/// # Examples
/// ```scheme
/// (equal? 'yes 'yes) ;; => #t
/// (equal? 'yes 'no) ;; => #f
/// (equal? (* 6 7) 42) ;; => #t
/// (equal? (list 10) (list 10)) ;; => #t
/// ```
#[steel_derive::function(name = "equal?", returns = Bool, args(Any, Any), raises = Never)]
pub fn equalp(left: &SteelVal, right: &SteelVal) -> Result<SteelVal> {
    Ok(SteelVal::BoolV(left == right))
}

#[steel_derive::function(name = "eqv?", returns = Bool, args(Any, Any), raises = Never)]
pub fn eqv(left: &SteelVal, right: &SteelVal) -> Result<SteelVal> {
    Ok(SteelVal::BoolV(left.ptr_eq(&right)))
}

/// Whether `value` is `eqv?` to an element of `list`. A `case` clause with
/// several datums tests its key with this.
#[steel_derive::function(
    name = "#%case-member?",
    returns = Bool,
    args(Any, List),
    raises = BadArgs
)]
pub fn case_member(value: &SteelVal, list: &List<SteelVal>) -> Result<SteelVal> {
    Ok(SteelVal::BoolV(list.iter().any(|x| x.ptr_eq(value))))
}

fn equality_module() -> BuiltInModule {
    let mut module = BuiltInModule::new("steel/equality");
    module
        .register_native_fn_definition(EQUALP_DEFINITION)
        .register_native_fn_definition(EQV_DEFINITION)
        .register_native_fn_definition(CASE_MEMBER_DEFINITION)
        .register_native_fn_definition(EQ_DEFINITION)
        .register_native_fn_definition(NUMBER_EQUALITY_MANY_DEFINITION);

    module
}

fn ensure_real(x: &SteelVal) -> Result<&SteelVal> {
    realp(x).then_some(x).ok_or_else(|| {
        SteelErr::new(
            ErrorKind::TypeMismatch,
            format!("expected real numbers, found: {}", x),
        )
    })
}

fn ord_internal(
    args: &[SteelVal],
    ordering_f: impl Fn(Option<Ordering>) -> bool,
) -> Result<SteelVal> {
    match args {
        [x] => {
            ensure_real(x)?;
            Ok(SteelVal::BoolV(true))
        }
        [x, rest @ ..] => {
            let mut left = ensure_real(x)?;
            for r in rest {
                let right = ensure_real(r)?;
                if !ordering_f(left.partial_cmp(right)) {
                    return Ok(SteelVal::BoolV(false));
                }
                left = right;
            }
            Ok(SteelVal::BoolV(true))
        }
        _ => stop!(ArityMismatch => "expected at least one argument"),
    }
}

/// Compares real numbers to check if any number is greater than the subsequent.
///
/// (> x . rest) -> bool?
///
/// * x : real? - The first real number to compare.
/// * rest : real? - The rest of the numbers to compare.
///
/// # Examples
/// ```scheme
/// > (> 1) ;; => #t
/// > (> 3 2) ;; => #t
/// > (> 1 1) ;; => #f
/// > (> 3/2 1.5) ;; => #f
/// > (> 3/2 1.4) ;; => #t
/// > (> 3 4/2 1) ;; #t
/// ```
#[steel_derive::native(
    name = ">",
    arity = AtLeast(1),
    returns = Bool,
    args(Number, rest = Any)
)]
pub fn greater_than(args: &[SteelVal]) -> Result<SteelVal> {
    ord_internal(args, |o| matches!(o, Some(Ordering::Greater)))
}

/// Compares real numbers to check if any number is greater than or equal than the subsequent.
///
/// (>= x . rest) -> bool?
///
/// * x : real? - The first real number to compare.
/// * rest : real? - The rest of the numbers to compare.
///
/// # Examples
/// ```scheme
/// > (>= 1) ;; => #t
/// > (>= 3 2) ;; => #t
/// > (>= 2 3) ;; => #f
/// > (>= 3/2 1.5) ;; => #t
/// > (>= 3/2 1.4) ;; => #t
/// > (>= 2 4/2 1) ;; #t
/// ```
#[steel_derive::native(
    name = ">=",
    arity = AtLeast(1),
    returns = Bool,
    args(Number, rest = Any)
)]
pub fn greater_than_equal(args: &[SteelVal]) -> Result<SteelVal> {
    ord_internal(args, |o| {
        matches!(o, Some(Ordering::Greater | Ordering::Equal))
    })
}

/// Compares real numbers to check if any number is less than the subsequent.
///
/// (< x . rest) -> bool?
///
/// * x : real? - The first real number to compare.
/// * rest : real? - The rest of the numbers to compare.
///
/// # Examples
/// ```scheme
/// > (< 1) ;; => #t
/// > (< 3 2) ;; => #f
/// > (< 2 3) ;; => #t
/// > (< 3/2 1.5) ;; => #f
/// > (< 2.5 3/2) ;; => #t
/// > (< 2 5/2 3) ;; #t
/// ```
#[steel_derive::native(
    name = "<",
    arity = AtLeast(1),
    returns = Bool,
    args(Number, rest = Any)
)]
pub fn less_than(args: &[SteelVal]) -> Result<SteelVal> {
    ord_internal(args, |o| matches!(o, Some(Ordering::Less)))
}

/// Compares real numbers to check if any number is less than or equal than the subsequent.
///
/// (<= x . rest) -> bool?
///
/// * x : real? - The first real number to compare.
/// * rest : real? - The rest of the numbers to compare.
///
/// # Examples
/// ```scheme
/// > (<= 1) ;; => #t
/// > (<= 3 2) ;; => #f
/// > (<= 2 3) ;; => #t
/// > (<= 3/2 1.5) ;; => #t
/// > (<= 2.5 3/2) ;; => #f
/// > (<= 2 6/2 3) ;; #t
/// ```
#[steel_derive::native(
    name = "<=",
    arity = AtLeast(1),
    returns = Bool,
    args(Number, rest = Any)
)]
fn less_than_equal(args: &[SteelVal]) -> Result<SteelVal> {
    ord_internal(args, |o| {
        matches!(o, Some(Ordering::Less | Ordering::Equal))
    })
}

/// Real numbers ordering module.
#[steel_derive::define_module(name = "steel/ord")]
fn ord_module() -> BuiltInModule {
    let mut module = BuiltInModule::new("steel/ord");

    module
        .register_native_fn_definition(GREATER_THAN_DEFINITION)
        .register_native_fn_definition(GREATER_THAN_EQUAL_DEFINITION)
        .register_native_fn_definition(LESS_THAN_DEFINITION)
        .register_native_fn_definition(LESS_THAN_EQUAL_DEFINITION);
    module
}

fn io_module() -> BuiltInModule {
    let mut module = BuiltInModule::new("steel/io");
    module
        .register_value("stdout-simple-displayln", IoFunctions::displayln())
        .register_value("read-to-string", IoFunctions::read_to_string());

    module
}

pub const VOID_DOC: MarkdownDoc = MarkdownDoc::from_str(
    "The void value, returned by many forms with side effects, such as `define`.",
);

/// Miscellaneous constants
#[steel_derive::define_module(name = "steel/constants")]
fn constants_module() -> BuiltInModule {
    let mut module = BuiltInModule::new("steel/constants");
    module.register_value("void", SteelVal::Void);
    module.register_doc("void", VOID_DOC);
    module
}

/// Retrieves the value of the given environment variable as a string. Raises an
/// error if the variable is not set.
///
/// (env-var name) -> string?
///
/// * name : string?
///
/// ```scheme
/// > (env-var "PATH") ;; => "/usr/bin:/bin:..."
/// ```
#[steel_derive::function(name = "env-var", returns = String, args(String | Symbol))]
fn get_environment_variable(var: String) -> Result<SteelVal> {
    std::env::var(var)
        .map(|x| x.into_steelval().unwrap())
        .map_err(|x| SteelErr::new(ErrorKind::Generic, x.to_string()))
}

/// Retrieves the value of the given environment variable as a string, returning
/// a `Result` instead of raising if the variable is not set.
///
/// (maybe-get-env-var name) -> (Result? string?)
///
/// * name : string?
#[steel_derive::function(name = "maybe-get-env-var", args(String | Symbol))]
fn maybe_get_environment_variable(var: String) -> SteelResult<SteelVal, SteelErr> {
    get_environment_variable(var).into()
}

/// Returns the name of the operating system that this Steel runtime was built
/// for, for example `"linux"`, `"macos"`, or `"windows"`.
///
/// (current-os!) -> string?
#[steel_derive::function(name = "current-os!", args(), raises = Never)]
fn current_os() -> &'static str {
    std::env::consts::OS
}

/// Returns the CPU architecture that this Steel runtime was built for, for
/// example `"x86_64"` or `"aarch64"`.
///
/// (target-arch!) -> string?
#[steel_derive::function(name = "target-arch!", args(), raises = Never)]
fn target_arch() -> &'static str {
    std::env::consts::ARCH
}

/// Returns the filename prefix used for dynamic libraries on the current
/// platform, for example `"lib"` on Linux and macOS, or `""` on Windows.
///
/// (platform-dll-prefix!) -> string?
#[steel_derive::function(name = "platform-dll-prefix!", args(), raises = Never)]
fn platform_dll_prefix() -> &'static str {
    std::env::consts::DLL_PREFIX
}

/// Returns the file extension used for dynamic libraries on the current
/// platform, for example `"so"`, `"dylib"`, or `"dll"`.
///
/// (platform-dll-extension!) -> string?
#[steel_derive::function(name = "platform-dll-extension!", args(), raises = Never)]
fn platform_dll_extension() -> &'static str {
    std::env::consts::DLL_EXTENSION
}

/// Returns the primary path component separator for the current platform as a
/// string, for example `"/"` on Unix or `"\"` on Windows.
///
/// (path-separator) -> string?
#[steel_derive::function(name = "path-separator", args(), raises = Never)]
fn path_separator() -> &'static str {
    std::path::MAIN_SEPARATOR_STR
}

/// Returns `#true` if this Steel runtime was compiled with support for building
/// dynamic libraries (the `dylib-build` feature).
///
/// (feature-dylib-build?) -> bool?
#[steel_derive::function(name = "feature-dylib-build?", args(), raises = Never)]
fn feature_dylib_build() -> bool {
    cfg!(feature = "dylib-build")
}

/// Returns the path to the Steel home directory (`STEEL_HOME`), where installed
/// packages and cogs are resolved from, or `#false` if it is not set.
///
/// (steel-home-location) -> (or string? #false)
#[steel_derive::function(name = "steel-home-location", args(), raises = Never)]
fn steel_home_location() -> Option<String> {
    steel_home()
}

fn no_engines(_: &[SteelVal]) -> Result<SteelVal> {
    stop!(Generic => "A sandboxed engine cannot make engines, load files or set environment variables.")
}

// The meta module, where what would leave the sandbox raises when called
fn sandboxed_meta_module() -> BuiltInModule {
    let mut module = meta_module();

    for name in [
        "Engine::new",
        "Engine::clone",
        "Engine::add-module",
        "run!",
        "get-value",
        "load",
        "emit-expanded",
        "load-expanded",
        "set-env-var!",
    ] {
        module.register_value(name, SteelVal::FuncV(no_engines));
    }

    module
}

/// Returns the message of an error object.
///
/// (error-object-message error?) -> string?
#[steel_derive::function(name = "error-object-message", returns = String)]
fn error_object_message(val: &SteelVal) -> Result<SteelVal> {
    let SteelVal::Custom(custom) = val else {
        stop!(TypeMismatch => "error-object-message: expected an error object");
    };

    let value = custom.read();

    let Some(error) = as_underlying_type::<SteelErr>(value.as_ref()) else {
        stop!(TypeMismatch => "error-object-message: expected an error object");
    };

    Ok(error.message().to_string().into())
}

pub fn lookup_function_name(value: SteelVal) -> Option<SteelVal> {
    match value {
        SteelVal::BoxedFunction(f) => f.name().map(|x| x.into_steelval().unwrap()),
        SteelVal::FuncV(f) => get_function_name(f).map(|x| x.name.into_steelval().unwrap()),
        SteelVal::BuiltIn(f) => {
            get_function_metadata(super::builtin::BuiltInFunctionType::Context(f as _))
                .map(|x| x.name().into_steelval().unwrap())
        }
        SteelVal::MutFunc(f) => {
            get_function_metadata(super::builtin::BuiltInFunctionType::Mutable(f as _))
                .map(|x| x.name().into_steelval().unwrap())
        }
        _ => None,
    }
}

#[steel_derive::context(
    name = "#%lookup-doc",
    arity = Exact(1),
    args(Any),
    raises = Never
)]
pub fn lookup_doc_ctx(ctx: &mut VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    // Attempt to find the docs for a given value.
    let compiler = ctx.thread.compiler.read();
    let value = args[0].clone();

    let doc = compiler.get_doc(value);

    match doc {
        Some(crate::compiler::compiler::StringOrSteelString::String(s)) => {
            Some(Ok(SteelVal::StringV(s.into())))
        }
        Some(crate::compiler::compiler::StringOrSteelString::SteelString(s)) => {
            Some(Ok(SteelVal::StringV(s)))
        }
        None => Some(Ok(SteelVal::BoolV(false))),
    }
}

fn lookup_doc(value: SteelVal) -> bool {
    match value {
        // SteelVal::BoxedFunction(f) => ,
        SteelVal::FuncV(f) => {
            let metadata = get_function_metadata(BuiltInFunctionType::Reference(f));

            if let Some(data) = metadata.and_then(|x| x.doc) {
                println!("{}", data);
                true
            } else {
                false
            }
        }
        SteelVal::MutFunc(f) => {
            let metadata = get_function_metadata(BuiltInFunctionType::Mutable(f));
            if let Some(data) = metadata.and_then(|x| x.doc) {
                println!("{}", data);
                true
            } else {
                false
            }
        }
        SteelVal::BuiltIn(f) => {
            let metadata = get_function_metadata(BuiltInFunctionType::Context(f));
            if let Some(data) = metadata.and_then(|x| x.doc) {
                println!("{}", data);
                true
            } else {
                false
            }
        }
        _ => false,
    }
}

fn lookup_doc_value(value: SteelVal) -> Option<String> {
    match value {
        SteelVal::FuncV(f) => {
            let metadata = get_function_metadata(BuiltInFunctionType::Reference(f));
            metadata.and_then(|x| x.doc.map(|x| x.0.to_string()))
        }
        SteelVal::MutFunc(f) => {
            let metadata = get_function_metadata(BuiltInFunctionType::Mutable(f));
            metadata.and_then(|x| x.doc.map(|x| x.0.to_string()))
        }
        SteelVal::BuiltIn(f) => {
            let metadata = get_function_metadata(BuiltInFunctionType::Context(f));
            metadata.and_then(|x| x.doc.map(|x| x.0.to_string()))
        }
        _ => None,
    }
}

fn arity_to_list(arity: &Arity) -> SteelVal {
    match arity {
        Arity::Exact(e) => vec!["exact".into_steelval().unwrap(), e.into_steelval().unwrap()],
        Arity::AtLeast(e) => vec![
            "at-least".into_steelval().unwrap(),
            e.into_steelval().unwrap(),
        ],
        Arity::AtMost(e) => vec![
            "at-most".into_steelval().unwrap(),
            e.into_steelval().unwrap(),
        ],
        Arity::Range(l, h) => vec![
            "range".into_steelval().unwrap(),
            l.into_steelval().unwrap(),
            h.into_steelval().unwrap(),
        ],
    }
    .into_steelval()
    .unwrap()
}

// Only works with fixed size arity functions
fn arity(value: SteelVal) -> UnRecoverableResult {
    match value {
        SteelVal::Closure(c) => {
            // Ok(SteelVal::IntV(c.arity() as isize)).into()

            if let Some(SteelVal::CustomStruct(s)) = c.get_contract_information() {
                let guard = s;
                if guard.name().resolve() == "FunctionContract" {
                    if let SteelVal::ListV(l) = &guard.fields()[0] {
                        Ok(SteelVal::IntV(l.len() as isize)).into()
                    } else {
                        steelerr!(TypeMismatch => "Unable to find the arity for the given function")
                            .into()
                    }
                } else if guard.name().resolve() == "FlatContract" {
                    Ok(SteelVal::IntV(1)).into()
                } else {
                    // This really shouldn't happen
                    Ok(SteelVal::IntV(c.arity() as isize)).into()
                }
            } else {
                Ok(SteelVal::IntV(c.arity() as isize)).into()
            }
        }
        SteelVal::BoxedFunction(f) => f
            .get_arity()
            .map(|x| SteelVal::IntV(x as isize))
            .ok_or(SteelErr::new(
                ErrorKind::TypeMismatch,
                "Unable to find the arity for the given function".to_string(),
            ))
            // .ok_or(steelerr!(TypeMismatch => "Unable to find the arity for the give function"))
            .into(),

        // Lookup the function signature metadata, return the arity payload
        SteelVal::FuncV(f) => {
            let metadata = get_function_name(f);

            metadata
                .map(|x| x.arity)
                .ok_or(SteelErr::new(
                    ErrorKind::TypeMismatch,
                    "Unable to find the arity for the given function".to_string(),
                ))
                .and_then(|x| x.into_steelval())
                .into()
        }

        // Ok(SteelVal::IntV(f.get_arity()))
        _ => steelerr!(TypeMismatch => "Unable to find the arity for the given function").into(),
    }
}

// Only works with fixed size arity functions
fn is_multi_arity(value: SteelVal) -> UnRecoverableResult {
    match value {
        SteelVal::Closure(c) => Ok(SteelVal::BoolV(c.is_multi_arity)).into(),
        _ => steelerr!(TypeMismatch => "Unable to find the arity for the given function").into(),
    }
}

struct MutableVector {
    vector: Vec<SteelVal>,
}

impl MutableVector {
    fn new() -> Self {
        Self { vector: Vec::new() }
    }

    fn vector_push(&mut self, value: SteelVal) {
        self.vector.push(value);
    }

    fn vector_pop(&mut self) -> Option<SteelVal> {
        self.vector.pop()
    }

    fn vector_set(&mut self, index: usize, value: SteelVal) {
        self.vector[index] = value;
    }

    fn vector_ref(&self, index: usize) -> SteelVal {
        self.vector[index].clone()
    }

    fn vector_len(&self) -> usize {
        self.vector.len()
    }

    fn vector_to_list(&self) -> SteelVal {
        SteelVal::ListV(self.vector.clone().into())
    }

    fn vector_is_empty(&self) -> bool {
        self.vector.is_empty()
    }

    fn vector_from_list(lst: List<SteelVal>) -> Self {
        Self {
            vector: lst.into_iter().collect(),
        }
    }
}

impl crate::rvals::Custom for MutableVector {
    fn gc_visit_children(&self, context: &mut crate::values::closed::MarkAndSweepContext) {
        for value in &self.vector {
            context.push_back(value.clone());
        }
    }

    fn visit_equality(&self, visitor: &mut crate::rvals::cycles::EqualityVisitor) {
        for value in &self.vector {
            visitor.push_back(value.clone());
        }
    }

    // Compare the two for equality otherwise
    fn equality_hint(&self, other: &dyn crate::rvals::CustomType) -> bool {
        if let Some(other) = as_underlying_type::<MutableVector>(other) {
            self.vector.len() == other.vector.len()
        } else {
            false
        }
    }
}

fn lossy_text(pending: &[u8], at_eof: bool) -> Cow<'_, str> {
    let mut text = String::new();
    let mut rest = pending;

    loop {
        let err = match core::str::from_utf8(rest) {
            Ok(valid) if text.is_empty() => return Cow::Borrowed(valid),
            Ok(valid) => {
                text.push_str(valid);
                return Cow::Owned(text);
            }
            Err(err) => err,
        };

        let (valid, bad) = rest.split_at(err.valid_up_to());
        let valid = core::str::from_utf8(valid).unwrap();

        let len = match err.error_len() {
            Some(len) => len,
            None if at_eof => bad.len(),
            None if text.is_empty() => return Cow::Borrowed(valid),
            None => {
                text.push_str(valid);
                return Cow::Owned(text);
            }
        };

        text.push_str(valid);
        text.push(char::REPLACEMENT_CHARACTER);
        rest = &bad[len..];
    }
}

fn raw_offset(pending: &[u8], offset: usize, at_eof: bool) -> usize {
    let mut raw = 0;
    let mut text = 0;

    loop {
        let err = match core::str::from_utf8(&pending[raw..]) {
            Ok(_) => return usize::min(raw + (offset - text), pending.len()),
            Err(err) => err,
        };

        let valid = err.valid_up_to();

        if offset <= text + valid {
            return raw + (offset - text);
        }

        let len = match err.error_len() {
            Some(len) => len,
            None if at_eof => pending.len() - raw - valid,
            None => return raw + valid,
        };

        raw += valid + len;
        text += valid + char::REPLACEMENT_CHARACTER.len_utf8();

        if offset < text {
            return raw;
        }
    }
}

enum Attempt {
    Parsed(ExprKind, usize),
    Nothing,
    Incomplete,
}

fn attempt_parse(
    port: &mut SteelPortRepr,
    state: &mut Option<ParserState>,
    at_eof: bool,
) -> Result<Attempt> {
    if port.pending().is_empty() {
        return Ok(Attempt::Nothing);
    }

    let saved = state.take();
    let at_source_start = port.at_source_start();

    let outcome = {
        let pending = port.pending();
        let text = lossy_text(pending, at_eof);
        let text: &str = &text;

        let hold_back = !at_eof;

        let mut parser = match saved {
            Some(state) => {
                Parser::resume(text, SourceId::none(), state, hold_back, at_source_start)
            }
            None => Parser::new_incremental(text, SourceId::none(), hold_back, at_source_start),
        };

        let result = parser.next();
        let offset = parser.offset();

        match result {
            Some(Ok(expr)) => Outcome::Parsed(expr, raw_offset(pending, offset, at_eof)),
            Some(Err(err)) if parser.needs_more_input(&err) => {
                Outcome::Incomplete(parser.take_state())
            }
            Some(Err(err)) => {
                let bad = usize::min(usize::max(err.span().end as usize, 1), text.len());

                Outcome::Bad(err, raw_offset(pending, bad, at_eof))
            }
            None => Outcome::Nothing(parser.take_state()),
        }
    };

    match outcome {
        Outcome::Parsed(expr, offset) => Ok(Attempt::Parsed(expr, offset)),
        Outcome::Incomplete(saved) => {
            *state = saved;
            Ok(Attempt::Incomplete)
        }
        Outcome::Nothing(saved) => {
            *state = saved;
            Ok(Attempt::Nothing)
        }
        Outcome::Bad(err, amt) => {
            port.consume_pending(amt);
            Err(err.into())
        }
    }
}

// The bindings and their kinds a with-syntax pattern gives, as the syntax-case matcher
// returns them
fn with_syntax_match(pattern: SteelVal, value: SteelVal) -> Result<SteelVal> {
    match syntax_case_match(pattern, SteelVal::ListV(Default::default()), value.clone())? {
        SteelVal::BoolV(false) => {
            stop!(BadSyntax => "with-syntax: the pattern doesn't match {}", value)
        }
        matched => Ok(matched),
    }
}

// The same for a syntax-case clause, or #f when the clause doesn't match
// Whether two identifiers given to a procedural macro refer to the same binding where it's
// used: the same local, or the same global in the modules their scopes are from
// The module where an identifier given to a procedural macro is used
fn use_module(scopes: &steel_parser::scopes::ScopeSetId) -> Option<InternedString> {
    use crate::parser::expand_visitor::{current_module, literal_module};

    scopes
        .modules()
        .into_iter()
        .rev()
        .filter(|x| *x != steel_parser::scopes::Scope::prelude())
        .find_map(|x| x.module_name())
        .map(|x| InternedString::from(x.as_str()))
        .or_else(|| {
            // What the transformer made itself is in the module that defines it
            if crate::parser::kernel::is_macro_input_scopes(scopes) {
                current_module()
            } else {
                literal_module().or_else(current_module)
            }
        })
}

fn same_binding(
    a: (InternedString, &steel_parser::scopes::ScopeSetId),
    b: (InternedString, &steel_parser::scopes::ScopeSetId),
) -> bool {
    use crate::parser::expand_visitor::{local_binding, same_global_binding};

    let locals = (local_binding(a.0, a.1), local_binding(b.0, b.1));
    if locals.0.is_some() || locals.1.is_some() {
        return a.0 == b.0 && locals.0 == locals.1;
    }

    match (use_module(a.1), use_module(b.1)) {
        (Some(x), Some(y)) => same_global_binding((x, a.0), (y, b.0)).unwrap_or(a.0 == b.0),
        _ => a.0 == b.0,
    }
}

// What a struct's name refers to: its name where it's defined, its fields, whether it's
// mutable, the prefix its module's names have once compiled ("" at the top level), and whether
// it's defined in the module being compiled. #f for a name that isn't a struct.
fn struct_info_of(id: SteelVal) -> Result<SteelVal> {
    use crate::parser::expand_visitor::{
        current_module, import_origin, local_binding, struct_info,
    };

    let SteelVal::SyntaxObject(syntax) = &id else {
        stop!(TypeMismatch => "#%struct-info expects an identifier, found: {}", id);
    };
    let SteelVal::SymbolV(name) = &syntax.syntax else {
        return Ok(SteelVal::BoolV(false));
    };
    let name = InternedString::from(name.as_str());
    let scopes = syntax.scopes();
    if local_binding(name, &scopes).is_some() {
        return Ok(SteelVal::BoolV(false));
    }

    let top_level = InternedString::from_static("top-level");
    let here = current_module().unwrap_or(top_level);
    let (module, original) = import_origin(use_module(&scopes).unwrap_or(here), name);
    let Some((fields, mutable)) = struct_info(module, original)
        .or_else(|| struct_info(top_level, original).filter(|_| here == top_level))
    else {
        return Ok(SteelVal::BoolV(false));
    };
    let prefix = if module == top_level {
        String::new()
    } else {
        crate::compiler::modules::path_to_prefix_name(std::path::PathBuf::from(module.resolve()))
    };

    Ok(SteelVal::ListV(
        vec![
            SteelVal::SymbolV(original.resolve().into()),
            SteelVal::ListV(
                fields
                    .iter()
                    .map(|x| SteelVal::SymbolV(x.resolve().into()))
                    .collect(),
            ),
            SteelVal::BoolV(mutable),
            SteelVal::StringV(prefix.into()),
            SteelVal::BoolV(module == here),
        ]
        .into(),
    ))
}

fn record_struct_info(name: SteelVal, fields: SteelVal, mutable: SteelVal) -> Result<SteelVal> {
    let (SteelVal::SymbolV(name), Some(fields)) = (&name, fields.list()) else {
        stop!(TypeMismatch => "#%record-struct-info! expects a name and a list of fields");
    };
    let fields = fields
        .iter()
        .map(|x| match x {
            SteelVal::SymbolV(x) => Ok(InternedString::from(x.as_str())),
            _ => stop!(TypeMismatch => "#%record-struct-info! expects field names, found: {}", x),
        })
        .collect::<Result<Vec<_>>>()?;
    crate::parser::expand_visitor::record_struct_info(
        InternedString::from(name.as_str()),
        fields,
        mutable.is_truthy(),
    );
    Ok(SteelVal::Void)
}

fn syntax_case_match(pattern: SteelVal, literals: SteelVal, value: SteelVal) -> Result<SteelVal> {
    use crate::parser::ast::TryFromSteelValVisitorForExprKind;
    use crate::parser::expander::BindingKind;
    use crate::parser::tryfrom_visitor::SyntaxObjectFromExprKind;

    let pattern = TryFromSteelValVisitorForExprKind::root_quoted(&pattern)?;
    let value = TryFromSteelValVisitorForExprKind::root_quoted(&value)?;

    let SteelVal::ListV(literals) = &literals else {
        stop!(TypeMismatch => "syntax-case expects a list of literals, found: {}", literals);
    };

    let literals = literals
        .iter()
        .map(|x| match x {
            SteelVal::SymbolV(s) => Ok(InternedString::from(s.as_str())),
            other => stop!(TypeMismatch => "syntax-case expects identifiers as literals, found: {}", other),
        })
        .collect::<Result<Vec<_>>>()?;

    let Some((bindings, binding_kind)) =
        crate::parser::expander::match_with_syntax_pattern(pattern, &literals, value)?
    else {
        return Ok(SteelVal::BoolV(false));
    };

    let name = |k: InternedString| SteelVal::SymbolV(k.resolve().trim_start_matches("##").into());

    let bindings = bindings
        .into_iter()
        .map(|(k, v)| Ok((name(k), SyntaxObjectFromExprKind::try_from_expr_kind(v)?)))
        .collect::<Result<crate::values::HashMap<_, _>>>()?;

    let kinds = binding_kind
        .into_iter()
        .map(|(k, v)| (name(k), SteelVal::IntV((v == BindingKind::Many) as isize)))
        .collect::<crate::values::HashMap<_, _>>();

    Ok(crate::list![
        SteelVal::HashMapV(crate::gc::Gc::new(bindings).into()),
        SteelVal::HashMapV(crate::gc::Gc::new(kinds).into())
    ])
}

// Syntax for a datum with the lexical context of `context`, as Racket's `datum->syntax`
fn datum_to_syntax(context: SteelVal, datum: SteelVal) -> Result<SteelVal> {
    let SteelVal::SyntaxObject(context) = &context else {
        stop!(TypeMismatch => "datum->syntax expects syntax for its context, found: {}", context);
    };

    // Lists have their own scopes. Lists from the input carry the use site's, and lists a
    // template built carry none, so they get the template's
    fn context_scopes(context: &crate::rvals::Syntax) -> steel_parser::scopes::ScopeSetId {
        context.scopes()
    }

    let scopes = context_scopes(context);

    fn convert(
        context: &crate::rvals::Syntax,
        scopes: &steel_parser::scopes::ScopeSetId,
        datum: &SteelVal,
    ) -> SteelVal {
        let span = context.syntax_loc();

        match datum {
            SteelVal::SyntaxObject(_) => datum.clone(),
            SteelVal::ListV(items) => crate::rvals::Syntax::proto(
                datum.clone(),
                SteelVal::ListV(items.iter().map(|x| convert(context, scopes, x)).collect()),
                span,
            )
            .with_scopes(scopes.clone())
            .into(),
            _ => crate::rvals::Syntax::proto(datum.clone(), datum.clone(), span)
                .with_scopes(scopes.clone())
                .into(),
        }
    }

    Ok(convert(context, &scopes, &datum))
}

// A part of a syntax object, with its symbols the interned ones under the names the code
// gave them, so they are `eq?` to the same symbols written in the program
fn interned_syntax_part(
    ctx: &mut VmCore,
    value: &SteelVal,
    part: fn(&crate::rvals::Syntax) -> SteelVal,
    written: bool,
) -> Result<SteelVal> {
    match value {
        SteelVal::SyntaxObject(syntax) => {
            let value = part(syntax);

            if !written {
                return Ok(ctx.intern_symbols(value));
            }

            let written = ctx
                .thread
                .compiler
                .write()
                .constant_map
                .written_symbols(&value);
            Ok(written.unwrap_or(value))
        }
        _ => stop!(TypeMismatch => "expected a syntax object, found: {}", value),
    }
}

#[steel_derive::context(name = "syntax-e", arity = Exact(1), args(Any))]
fn syntax_e(ctx: &mut VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    Some(interned_syntax_part(
        ctx,
        &args[0],
        crate::rvals::Syntax::syntax_e,
        true,
    ))
}

#[steel_derive::context(name = "syntax->datum", arity = Exact(1), args(Any))]
fn syntax_to_datum(ctx: &mut VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    Some(interned_syntax_part(
        ctx,
        &args[0],
        crate::rvals::Syntax::syntax_datum,
        true,
    ))
}

// The parts of syntax as the code names them, for macros that put them back in code
#[steel_derive::context(name = "#%syntax-e", arity = Exact(1), args(Any))]
fn kernel_syntax_e(ctx: &mut VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    Some(interned_syntax_part(
        ctx,
        &args[0],
        crate::rvals::Syntax::syntax_e,
        false,
    ))
}

// The datum as the code names it, which the kernel reads its own forms with
#[steel_derive::context(name = "#%syntax->datum/kernel", arity = Exact(1), args(Any))]
fn kernel_syntax_to_datum(ctx: &mut VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    Some(interned_syntax_part(
        ctx,
        &args[0],
        crate::rvals::Syntax::syntax_datum,
        false,
    ))
}

#[steel_derive::context(name = "#%syntax->datum", arity = Exact(1), args(Any))]
fn raw_syntax_to_datum(ctx: &mut VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    Some(interned_syntax_part(
        ctx,
        &args[0],
        crate::rvals::Syntax::syntax_datum_raw,
        false,
    ))
}

enum Outcome {
    Parsed(ExprKind, usize),
    Incomplete(Option<ParserState>),
    Nothing(Option<ParserState>),
    Bad(ParseError, usize),
}

fn read_datum(port: &SteelPort, finisher: fn(ExprKind) -> Result<SteelVal>) -> Result<SteelVal> {
    let expr = {
        // Note: we're going to hold the lock for the whole datum we read
        // so that concurrent readers don't produce garbage. I'm not sure
        // other implementations do this, but for now this seems fine.
        let mut guard = port.port.write();
        let mut at_eof = false;
        let mut state = guard.take_parse_state();

        loop {
            let attempt = attempt_parse(&mut guard, &mut state, at_eof)?;

            match attempt {
                Attempt::Parsed(expr, consumed) => {
                    guard.consume_pending(consumed);
                    break expr;
                }
                Attempt::Nothing | Attempt::Incomplete => {
                    if at_eof {
                        let len = guard.pending().len();
                        guard.consume_pending(len);

                        return match attempt {
                            Attempt::Nothing => Ok(eof()),
                            Attempt::Incomplete => {
                                stop!(Generic => "read: unexpected eof while reading datum")
                            }
                            Attempt::Parsed(..) => unreachable!("handled above"),
                        };
                    }

                    loop {
                        let seen = guard.pending().len();

                        match guard.fill_more()? {
                            MaybeBlocking::Nonblocking(0) => {
                                at_eof = true;
                                break;
                            }
                            MaybeBlocking::Nonblocking(_) => {
                                let stuck = state.as_ref().is_some_and(|state| {
                                    !state.could_advance(guard.pending(), seen)
                                });

                                if !stuck {
                                    break;
                                }
                            }
                            MaybeBlocking::WouldBlock => {
                                guard.save_parse_state(state.take());

                                return Ok(would_block_object());
                            }
                        }
                    }
                }
            }
        }
    };

    finisher(expr)
}

#[steel_derive::function(name = "reader-read-one")]
pub fn read_one(port: &SteelPort) -> Result<SteelVal> {
    read_datum(port, TryFromExprKindForSteelVal::try_from_expr_kind_quoted)
}

#[steel_derive::function(name = "reader-read-one-syntax-object")]
pub fn read_one_syntax_object(port: &SteelPort) -> Result<SteelVal> {
    read_datum(
        port,
        crate::parser::tryfrom_visitor::SyntaxObjectFromExprKind::try_from_expr_kind,
    )
}

#[steel_derive::context(name = "#%intern", arity = Exact(1), args(Any), raises = Never)]
pub fn intern_symbol(ctx: &mut VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    let mut guard = ctx.thread.compiler.write();
    let arg = args[0].clone();
    if let SteelVal::Void = arg {
        return Some(Ok(arg));
    }

    let interned_index = guard.constant_map.add_or_get(arg);
    let value = guard.constant_map.get(interned_index);
    Some(Ok(value))
}

fn reader_module() -> BuiltInModule {
    let mut module = BuiltInModule::new("#%private/steel/reader");

    module
        .register_native_fn_definition(READ_ONE_DEFINITION)
        .register_native_fn_definition(READ_ONE_SYNTAX_OBJECT_DEFINITION)
        .register_native_fn_definition(INTERN_SYMBOL_DEFINITION);

    module
}

fn mutable_vector_module() -> BuiltInModule {
    let mut module = BuiltInModule::new("#%private/steel/mvector");

    module
        .register_fn("make-mutable-vector", MutableVector::new)
        .register_fn("mutable-vector-ref", MutableVector::vector_ref)
        .register_fn("mutable-vector-set!", MutableVector::vector_set)
        .register_fn("mutable-vector-pop!", MutableVector::vector_pop)
        .register_fn("mutable-vector-push!", MutableVector::vector_push)
        .register_fn("mutable-vector-len", MutableVector::vector_len)
        .register_fn("mutable-vector->list", MutableVector::vector_to_list)
        .register_fn("mutable-vector-empty?", MutableVector::vector_is_empty)
        .register_fn("mutable-vector-from-list", MutableVector::vector_from_list);

    module
}

// What a variable of a group of internal defines holds until its define runs. Code can't
// make one, so no other value is taken for it.
#[derive(Clone)]
struct Uninitialized;

impl crate::rvals::Custom for Uninitialized {
    fn fmt(&self) -> Option<core::result::Result<String, core::fmt::Error>> {
        Some(Ok("#<uninitialized>".to_string()))
    }
}

// A variable of a group of internal defines, read before its define ran
fn check_initialized(value: SteelVal, name: SteelVal) -> Result<SteelVal> {
    if let SteelVal::Custom(custom) = &value {
        if custom.read().as_any_ref().is::<Uninitialized>() {
            stop!(FreeIdentifier => "{}: undefined; cannot use before initialization", name);
        }
    }

    Ok(value)
}

// A variable of a group of internal defines, assigned before its define ran. The value is
// what it's being given.
fn check_assignable(current: SteelVal, name: SteelVal, value: SteelVal) -> Result<SteelVal> {
    if let SteelVal::Custom(custom) = &current {
        if custom.read().as_any_ref().is::<Uninitialized>() {
            stop!(FreeIdentifier => "{}: assignment disallowed; cannot assign before initialization", name);
        }
    }

    Ok(value)
}

#[steel_derive::function(name = "#%unbox")]
pub fn unbox_mutable(value: &HeapRef<SteelVal>) -> SteelVal {
    value.get()
}

#[steel_derive::function(name = "#%set-box!")]
pub fn set_box_mutable(value: &HeapRef<SteelVal>, update: SteelVal) -> SteelVal {
    value.set_and_return(update)
}

/// Returns the value stored inside a box created with `box`.
///
/// (unbox the-box) -> any?
///
/// * the-box : box? - The box to read from.
///
/// # Examples
/// ```scheme
/// > (define b (box 'a)) ;;
/// > (unbox b) ;; => 'a
/// ```
#[steel_derive::function(name = "unbox")]
pub fn plain_unbox_mutable(value: &HeapRef<SteelVal>) -> SteelVal {
    value.get()
}

/// Stores a new value inside a box created with `box`, returning the value that
/// the box held previously.
///
/// (set-box! the-box value) -> any?
///
/// * the-box : box? - The box to mutate.
/// * value : any? - The new value to store in the box.
///
/// # Examples
/// ```scheme
/// > (define b (box 1)) ;;
/// > (set-box! b 2) ;; => 1
/// > (unbox b) ;; => 2
/// ```
#[steel_derive::function(name = "set-box!")]
pub fn plain_set_box_mutable(value: &HeapRef<SteelVal>, update: SteelVal) -> SteelVal {
    value.set_and_return(update)
}

fn gc_collection(ctx: &mut VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    if args.len() != 0 {
        return Some(Err(
            throw!(ArityMismatch => "gc-collect expects 0 arguments, found: {}", args.len())(),
        ));
    }

    ctx.gc_collect();

    Some(Ok(SteelVal::Void))
}

/// Builds a mutable struct with its fields inline. `args` is the descriptor
/// followed by the fields.
#[steel_derive::context(name = "#%mstruct", arity = AtLeast(1))]
pub(crate) fn make_packed_struct(ctx: &mut VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    fn inner(ctx: &mut VmCore, args: &[SteelVal]) -> Result<SteelVal> {
        let Some((descriptor, fields)) = args.split_first() else {
            stop!(ArityMismatch => "#%mstruct expects a struct type descriptor");
        };

        let descriptor = StructTypeDescriptor::from_key_value(descriptor)?;
        let fields: smallvec::SmallVec<[SteelVal; 8]> = fields.iter().cloned().collect();

        Ok(make_packed_struct_known(ctx, descriptor, fields))
    }

    Some(inner(ctx, args))
}

/// `#%mstruct` for a caller that owns the arguments, which are the type's key
/// followed by the fields.
pub(crate) fn make_packed_struct_from_owned(
    ctx: &mut VmCore,
    mut args: smallvec::SmallVec<[SteelVal; 8]>,
) -> Result<SteelVal> {
    if args.is_empty() {
        stop!(ArityMismatch => "#%mstruct expects a struct type key");
    }

    let descriptor = StructTypeDescriptor::from_key_value(&args[0])?;
    args.remove(0);

    Ok(make_packed_struct_known(ctx, descriptor, args))
}

/// `(#%struct-type-key descriptor)`. The accessors of a mutable struct name
/// their type by this, which they can compare without unwrapping anything.
pub(crate) fn struct_type_key(args: &[SteelVal]) -> Result<SteelVal> {
    let [descriptor] = args else {
        stop!(ArityMismatch => "#%struct-type-key expects 1 argument, found: {}", args.len());
    };

    Ok(SteelVal::IntV(
        StructTypeDescriptor::from_steelval(descriptor)?.key() as isize,
    ))
}

/// A mutable struct of a known type, for a caller that owns the fields.
#[inline]
pub(crate) fn make_packed_struct_known<V>(
    ctx: &mut VmCore,
    descriptor: StructTypeDescriptor,
    fields: V,
) -> SteelVal
where
    V: AsRef<[SteelVal]> + IntoIterator<Item = SteelVal>,
    V::IntoIter: ExactSizeIterator,
{
    // See `make_mutable_struct_known` for why the lock is tried first.
    {
        let free = ctx.thread.heap.try_lock();
        if let Some(mut heap) = free {
            let value = heap.allocate_mutable_struct(
                descriptor,
                fields,
                &ctx.thread.stack,
                ctx.thread.stack_frames.iter().map(|x| x.function.as_ref()),
                ctx.thread.global_env.roots(),
                &ctx.thread.thread_local_storage,
                &mut ctx.thread.synchronizer,
            );
            return SteelVal::MutableStruct(value);
        }
    }

    let mut heap = ctx.thread.lock_heap_holding(fields.as_ref());
    let value = heap.allocate_mutable_struct(
        descriptor,
        fields,
        &ctx.thread.stack,
        ctx.thread.stack_frames.iter().map(|x| x.function.as_ref()),
        ctx.thread.global_env.roots(),
        &ctx.thread.thread_local_storage,
        &mut ctx.thread.synchronizer,
    );

    SteelVal::MutableStruct(value)
}

// The struct of an accessor call, once it is known to be of the type the
// accessor was made for and to have the field.
#[inline]
fn packed_struct_field<'a>(
    name: &str,
    descriptor: StructTypeDescriptor,
    value: &'a SteelVal,
    index: usize,
) -> Result<&'a crate::values::structs::MutableStructRef> {
    let SteelVal::MutableStruct(s) = value else {
        stop!(TypeMismatch => "{} expected a {}, found: {}", name, descriptor.name().resolve(), value);
    };

    if s.descriptor() != descriptor {
        stop!(TypeMismatch => "{} expected a {}, found: {}", name, descriptor.name().resolve(), value);
    }

    if index >= s.len() {
        stop!(Generic => "{}: {} - index out of bounds: {}", name, descriptor.name().resolve(), index);
    }

    Ok(s)
}

fn packed_struct_index(name: &str, index: &SteelVal) -> Result<usize> {
    match index {
        SteelVal::IntV(i) if *i >= 0 => Ok(*i as usize),
        _ => stop!(TypeMismatch => "{} expected a non negative index, found: {}", name, index),
    }
}

/// The field `index` of `value`, a mutable struct of the type `descriptor`.
#[inline]
pub(crate) fn packed_struct_ref_known(
    descriptor: StructTypeDescriptor,
    value: &SteelVal,
    index: usize,
) -> Result<SteelVal> {
    let s = packed_struct_field("#%mstruct-ref", descriptor, value, index)?;

    Ok(s.get_index(index).unwrap_or(SteelVal::Void))
}

/// Stores `new` in the field `index` of `value`, and returns what it held.
#[inline]
pub(crate) fn packed_struct_set_known(
    descriptor: StructTypeDescriptor,
    value: &SteelVal,
    index: usize,
    new: SteelVal,
) -> Result<SteelVal> {
    let s = packed_struct_field("#%mstruct-set!", descriptor, value, index)?;

    Ok(s.set_index(index, new).unwrap_or(SteelVal::Void))
}

/// `(#%mstruct-ref descriptor struct index)`, the field of a mutable struct.
pub(crate) fn packed_struct_ref(args: &[SteelVal]) -> Result<SteelVal> {
    let [descriptor, value, index] = args else {
        stop!(ArityMismatch => "#%mstruct-ref expects 3 arguments, found: {}", args.len());
    };

    packed_struct_ref_known(
        StructTypeDescriptor::from_key_value(descriptor)?,
        value,
        packed_struct_index("#%mstruct-ref", index)?,
    )
}

/// `(#%mstruct-set! descriptor struct index value)`. Returns what the field
/// held.
pub(crate) fn packed_struct_set(args: &[SteelVal]) -> Result<SteelVal> {
    let [descriptor, value, index, new] = args else {
        stop!(ArityMismatch => "#%mstruct-set! expects 4 arguments, found: {}", args.len());
    };

    packed_struct_set_known(
        StructTypeDescriptor::from_key_value(descriptor)?,
        value,
        packed_struct_index("#%mstruct-set!", index)?,
        new.clone(),
    )
}

/// Creates a mutable box holding the given value. The box is tracked by the
/// garbage collector, so values stored in it (including ones that form cycles)
/// are reclaimed safely. Use `unbox` to read the value and `set-box!` to update
/// it.
///
/// (box value) -> box?
///
/// * value : any? - The initial value to store in the box.
///
/// # Examples
/// ```scheme
/// > (define b (box 10)) ;;
/// > (unbox b) ;; => 10
/// > (set-box! b 20) ;; => 10
/// > (unbox b) ;; => 20
/// ```
#[steel_derive::context(name = "box", arity = Exact(1), args(Any), raises = Never)]
fn make_mutable_box(ctx: &mut VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    if args.len() != 1 {
        return Some(Err(
            throw!(ArityMismatch => "box expects one argument, found: {}", args.len())(),
        ));
    }

    let mut heap_lock = ctx.thread.lock_heap_holding(args);

    let allocated_var = heap_lock.allocate(
        args[0].clone(), // TODO: Could actually move off of the stack entirely
        &ctx.thread.stack,
        ctx.thread.stack_frames.iter().map(|x| x.function.as_ref()),
        ctx.thread.global_env.roots(),
        &ctx.thread.thread_local_storage,
        &mut ctx.thread.synchronizer,
    );

    Some(Ok(SteelVal::HeapAllocated(allocated_var)))
}

/// Returns the value stored inside a strong box created with `box-strong`.
///
/// (unbox-strong the-box) -> any?
///
/// * the-box : box-strong? - The strong box to read from.
///
/// Strong boxes are reference counted and not tracked by the garbage collector.
/// Storing a value that refers back to the box, directly or indirectly, creates
/// a cycle that is never reclaimed. They skip the bookkeeping that `box` needs,
/// so they are a bit cheaper and preferred when no cycles can form.
///
/// # Examples
/// ```scheme
/// > (define b (box-strong 'a)) ;;
/// > (unbox-strong b) ;; => 'a
/// ```
#[steel_derive::function(name = "unbox-strong")]
pub fn unbox(value: &crate::rvals::StrongBox) -> SteelVal {
    value.read().clone()
}

/// Stores a new value inside a strong box created with `box-strong`.
///
/// (set-strong-box! the-box value) -> void?
///
/// * the-box : box-strong? - The strong box to mutate.
/// * value : any? - The new value to store in the box.
///
/// Strong boxes are reference counted and not tracked by the garbage collector.
/// Storing a value that refers back to the box, directly or indirectly, creates
/// a cycle that is never reclaimed. They skip the bookkeeping that `box` needs,
/// so they are a bit cheaper and preferred when no cycles can form.
///
/// # Examples
/// ```scheme
/// > (define b (box-strong 1)) ;;
/// > (set-strong-box! b 2) ;;
/// > (unbox-strong b) ;; => 2
/// ```
#[steel_derive::function(name = "set-strong-box!")]
pub fn set_box(value: &crate::rvals::StrongBox, update_to: SteelVal) {
    *value.write() = update_to;
}

/// Creates a strong box holding the given value. Use `unbox-strong` to read the
/// value and `set-strong-box!` to update it.
///
/// (box-strong value) -> box-strong?
///
/// * value : any? - The initial value to store in the box.
///
/// Strong boxes are reference counted and not tracked by the garbage collector.
/// Storing a value that refers back to the box, directly or indirectly, creates
/// a cycle that is never reclaimed. They skip the bookkeeping that `box` needs,
/// so they are a bit cheaper and preferred when no cycles can form.
///
/// # Examples
/// ```scheme
/// > (define b (box-strong 10)) ;;
/// > (unbox-strong b) ;; => 10
/// > (set-strong-box! b 20) ;;
/// > (unbox-strong b) ;; => 20
/// ```
#[steel_derive::function(name = "box-strong", args(Any), raises = Never)]
pub fn box_strong(value: SteelVal) -> SteelVal {
    SteelVal::boxed(value)
}

pub fn black_box(a: &[SteelVal]) -> Result<SteelVal> {
    Ok(a.get(0).cloned().unwrap_or(SteelVal::Void))
}

// Names the instruction set this steel was built with. Functions sent between
// processes carry their instructions by number, so two processes can only
// share them if this is the same in both.
fn opcode_fingerprint() -> String {
    let mut hash: u64 = 0xcbf2_9ce4_8422_2325;
    for op in steel_gen::opcode::OPCODES_ARRAY {
        for byte in format!("{op:?};").bytes() {
            hash = (hash ^ byte as u64).wrapping_mul(0x0100_0000_01b3);
        }
    }
    format!("{hash:016x}")
}

#[steel_derive::function(name = "struct->list")]
pub fn struct_to_list(value: &SteelVal) -> Result<SteelVal> {
    match value {
        SteelVal::CustomStruct(value) if value.is_transparent() => {
            Ok(SteelVal::ListV(value.fields().iter().cloned().collect()))
        }
        SteelVal::MutableStruct(value) if value.is_transparent() => {
            Ok(SteelVal::ListV(value.fields().into_iter().collect()))
        }
        SteelVal::CustomStruct(_) | SteelVal::MutableStruct(_) => Ok(SteelVal::BoolV(false)),
        _ => stop!(TypeMismatch => "struct->list expects a struct, found: {}", value),
    }
}

// The fields of a struct that a match pattern with `count` fields is for
#[steel_derive::function(name = "#%struct-fields")]
pub fn struct_fields(value: &SteelVal, count: usize) -> Result<SteelVal> {
    let (name, fields): (_, List<SteelVal>) = match value {
        SteelVal::CustomStruct(value) => (value.name(), value.fields().iter().cloned().collect()),
        SteelVal::MutableStruct(value) => (value.name(), value.fields().into_iter().collect()),
        _ => stop!(TypeMismatch => "#%struct-fields expects a struct, found: {}", value),
    };
    if fields.len() != count {
        stop!(Generic => "match: a pattern for {} has {} fields, but the struct has {}", name, count, fields.len());
    }
    Ok(SteelVal::ListV(fields))
}

#[cfg(feature = "sync")]
#[steel_derive::context(name = "#%closure->boxed-function", arity = Exact(1), args(Procedure))]
pub fn closure_to_boxed_function(ctx: &mut VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    fn function_to_ffi_impl(ctx: &mut VmCore, args: &[SteelVal]) -> Result<SteelVal> {
        let function = args[0].clone();

        if function.is_function() {
            let function = ctx.steel_function_to_arc_rust_function(function);

            Ok(SteelVal::BoxedFunction(crate::gc::Gc::new(
                crate::values::functions::BoxedDynFunction {
                    function,
                    name: None,
                    arity: None,
                    signature: None,
                },
            )))
        } else {
            stop!(TypeMismatch => "#%closure->boxed-function expected a function, found: {}", function);
        }
    }

    Some(function_to_ffi_impl(ctx, args))
}

/// Returns the names a module provides. The module is found as `require` finds it from the
/// running module (or the working directory at the top level), and must already be loaded:
/// this doesn't load it, so asking about a module nothing has required is an error. A Rust
/// builtin module needs no loading, its exports are its functions.
///
/// (module->exports module) -> (listof symbol?)
///
/// * module : (or string? symbol?)
///
/// # Examples
///
/// ```scheme
/// > (require "sorting/quick-sort.scm")
/// > (module->exports "sorting/quick-sort.scm") ;; => '(quicksort)
/// ```
#[steel_derive::context(
    name = "module->exports",
    arity = Exact(1),
    returns = List,
    args(String | Symbol)
)]
fn module_exports(ctx: &mut VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    fn module_exports_impl(ctx: &mut VmCore, args: &[SteelVal]) -> Result<SteelVal> {
        let module = args[0].clone();

        match module {
            SteelVal::StringV(s) | SteelVal::SymbolV(s) => {
                // Found as `require` would find it from here: the running module, or at the top
                // level the working directory
                let requirer = ctx
                    .thread
                    .module_context
                    .last()
                    .map(|x| PathBuf::from(x.as_str()))
                    .filter(|x| x.exists())
                    .or_else(|| std::env::current_dir().ok())
                    .unwrap_or_default();

                let guard = ctx.thread.compiler.read();
                let modules = guard.modules();
                let resolved = guard.resolve_require(&requirer, s.as_str());

                // A path from the working directory, as this took before
                let from_cwd = std::fs::canonicalize(s.as_str()).ok();

                let module = resolved
                    .as_ref()
                    .ok()
                    .and_then(|x| modules.get(x))
                    .or_else(|| from_cwd.as_ref().and_then(|x| modules.get(x)));

                let mut symbols = Vec::new();

                if let Some(module) = module {
                    let provides = module.get_provides();

                    for p in provides {
                        for provide in &p.list().unwrap().args[1..] {
                            if let Some(ident) = provide.atom_identifier() {
                                symbols.push(SteelVal::SymbolV(ident.resolve().into()));
                            }

                            if let Some(list) = provide.list().and_then(|x| x.second_ident()) {
                                symbols.push(SteelVal::SymbolV(list.resolve().into()));
                            }
                        }
                    }

                    return symbols.into_steelval();
                }

                match resolved {
                    // A Rust module has nothing to run: its names are its exports
                    Ok(path) => match path.to_str().and_then(|x| guard.builtin_modules.get(x)) {
                        Some(builtin) => {
                            let mut names = builtin.names();
                            names.sort();
                            names
                                .into_iter()
                                .map(|x| SteelVal::SymbolV(x.into()))
                                .collect::<Vec<_>>()
                                .into_steelval()
                        }
                        None => {
                            stop!(Generic => "module->exports: {:?} ({}) is not loaded; require it before asking for its exports", s.as_str(), path.to_string_lossy())
                        }
                    },
                    Err(e) => Err(e),
                }
            }
            _ => {
                stop!(TypeMismatch => "module->exports expects a string or symbol referring to a module, found: {}", module);
            }
        }
    }
    Some(module_exports_impl(ctx, args).map(|exports| ctx.intern_symbols(exports)))
}

fn meta_module() -> BuiltInModule {
    let mut module = BuiltInModule::new("steel/meta");
    module
        .register_value("#%black-box", SteelVal::FuncV(black_box))
        .register_fn("#%opcode-fingerprint", opcode_fingerprint)
        .register_value(
            "#%function-ptr-table",
            LambdaMetadataTable::new().into_steelval().unwrap(),
        )
        .register_fn("#%function-ptr-table-add", LambdaMetadataTable::add)
        .register_fn("#%function-ptr-table-get", LambdaMetadataTable::get)
        .register_native_fn_definition(LOOKUP_DOC_CTX_DEFINITION)
        .register_fn("#%private-cycle-collector", SteelCycleCollector::from_root)
        .register_fn("#%private-cycle-collector-get", SteelCycleCollector::get)
        .register_fn(
            "#%private-cycle-collector-values",
            SteelCycleCollector::values,
        )
        .register_value("assert!", MetaOperations::assert_truthy())
        .register_value("active-object-count", MetaOperations::active_objects())
        .register_value("memory-address", MetaOperations::memory_address())
        // .register_value("async-exec", MetaOperations::exec_async())
        .register_value("poll!", MetaOperations::poll_value())
        .register_native_fn_definition(crate::primitives::futures::BLOCK_ON_DEFINITION)
        // The waiting block-on had this name before block-on waited
        .register_value(
            "local-executor/block-on",
            SteelVal::FuncV(crate::primitives::futures::block_on),
        )
        .register_native_fn_definition(crate::primitives::futures::FUTURE_POLL_DEFINITION)
        .register_native_fn_definition(crate::primitives::futures::FUTURE_READY_DEFINITION)
        .register_native_fn_definition(crate::primitives::futures::READY_FUTURE_DEFINITION)
        .register_native_fn_definition(crate::primitives::futures::FAILED_FUTURE_DEFINITION)
        .register_native_fn_definition(crate::primitives::futures::MAKE_COMPLETER_DEFINITION)
        .register_native_fn_definition(crate::primitives::futures::IS_COMPLETER_DEFINITION)
        .register_native_fn_definition(crate::primitives::futures::COMPLETER_FUTURE_DEFINITION)
        .register_native_fn_definition(crate::primitives::futures::COMPLETE_DEFINITION)
        .register_native_fn_definition(
            crate::primitives::futures::COMPLETE_WITH_ERROR_DEFINITION,
        )
        .register_native_fn_definition(crate::primitives::futures::COMPLETER_DONE_DEFINITION)
        .register_native_fn_definition(crate::primitives::futures::FUTURE_FORWARD_DEFINITION)
        .register_value("join!", MetaOperations::join_futures())
        .register_value("futures-join-all", MetaOperations::join_futures())
        .register_fn(
            "#%struct-property-ref",
            |value: SteelVal, key: SteelVal| -> Result<Option<SteelVal>> {
                match &value {
                    SteelVal::CustomStruct(s) => Ok(StructRef::get(s, &key)),
                    SteelVal::MutableStruct(s) => Ok(s.get_property(&key)),
                    _ => {
                        stop!(TypeMismatch => "#%struct-property-ref expects a struct, found: {}", value)
                    }
                }
            },
        )
        .register_native_fn_definition(STRUCT_TO_LIST_DEFINITION)
        .register_native_fn_definition(STRUCT_FIELDS_DEFINITION)
        .register_value("expand!", SteelVal::FuncV(super::meta::expand_macros))
        .register_value("read!", SteelVal::FuncV(super::meta::read))
        .register_value(
            "current-function-span",
            SteelVal::BuiltIn(super::vm::current_function_span),
        )
        .register_value("error-with-span", error_with_src_loc())
        .register_value("raise-error-with-span", error_from_error_with_span())
        .register_value("raise-error", raise_error_from_error())
        .register_native_fn_definition(CALL_CC_DEFINITION)
        .register_native_fn_definition(NATIVE_ENTRY_DEFINITION)
        .register_native_fn_definition(EVAL_DEFINITION)
        .register_native_fn_definition(EVAL_FILE_DEFINITION)
        .register_native_fn_definition(DEBUG_GLOBALS_DEFINITION)
        // .register_native_fn_definition(SERIALIZE_THREAD_DEFINITION)
        .register_native_fn_definition(DESERIALIZE_VALUE_DEFINITION)
        .register_native_fn_definition(SERIALIZED_TO_BYTES_DEFINITION)
        .register_native_fn_definition(BYTES_TO_SERIALIZED_DEFINITION)
        .register_native_fn_definition(SERIALIZE_VALUE_DEFINITION)
        .register_native_fn_definition(EXPAND_SYNTAX_OBJECTS_DEFINITION)
        .register_native_fn_definition(MATCH_SYNTAX_CASE_DEFINITION)
        .register_native_fn_definition(EXPAND_SYNTAX_CASE_DEFINITION)
        .register_native_fn_definition(MACRO_CASE_BINDINGS_DEFINITION)
        .register_native_fn_definition(EVAL_STRING_DEFINITION)
        .register_native_fn_definition(super::vm::GLOBAL_MARK_DEFINITION)
        .register_native_fn_definition(super::vm::GLOBALS_SINCE_DEFINITION)
        .register_native_fn_definition(CALL_WITH_EXCEPTION_HANDLER_DEFINITION)
        .register_value("breakpoint!", SteelVal::BuiltIn(super::vm::breakpoint))
        .register_native_fn_definition(INSPECT_DEFINITION)
        // TODO: Come back to this
        .register_native_fn_definition(super::vm::EMIT_EXPANDED_FILE_DEFINITION)
        .register_native_fn_definition(super::vm::LOAD_EXPANDED_FILE_DEFINITION)
        .register_value(
            "#%environment-length",
            SteelVal::BuiltIn(super::vm::environment_offset),
        )
        .register_value(
            "call-with-current-continuation",
            SteelVal::BuiltIn(super::vm::call_cc),
        )
        .register_fn("eval!", super::meta::eval)
        .register_fn("value->string", super::meta::value_to_string)
        // TODO: @Matt -> implement the traits for modules as well
        .register_fn("Engine::new", super::meta::EngineWrapper::new)
        .register_fn("Engine::clone", super::meta::EngineWrapper::deep_copy)
        .register_fn("Engine::add-module", super::meta::EngineWrapper::add_module)
        .register_fn("Engine::modules->list", super::meta::EngineWrapper::modules)
        .register_fn(
            "Engine::raise_error",
            super::meta::EngineWrapper::raise_error,
        )
        .register_value("set-test-mode!", SteelVal::BuiltIn(set_test_mode))
        .register_value("get-test-mode", SteelVal::BuiltIn(get_test_mode))
        .register_fn("run!", super::meta::EngineWrapper::call)
        // .register_fn("get-value", super::meta::EngineWrapper::get_value)
        .register_fn("value->iterator", crate::rvals::value_into_iterator)
        .register_value("iter-next!", SteelVal::FuncV(crate::rvals::iterator_next))
        // Check whether the iterator is done
        .register_value("#%iterator-finished", ITERATOR_FINISHED.with(|x| x.clone()))
        .register_native_fn_definition(ITERATORP_DEFINITION)
        .register_native_fn_definition(GET_ENVIRONMENT_VARIABLE_DEFINITION)
        .register_native_fn_definition(MAYBE_GET_ENVIRONMENT_VARIABLE_DEFINITION)
        // TODO: Maybe just remove this, or provide a steel wrapper in place of this
        .register_fn("set-env-var!", |name, val| unsafe {
            std::env::set_var::<String, String>(name, val)
        })
        .register_fn("arity?", arity)
        .register_fn("function-arity", arity)
        .register_fn("arity-object->list", arity_to_list)
        .register_fn("function-name", lookup_function_name)
        .register_native_fn_definition(super::host_signature::FUNCTION_SIGNATURE_DEFINITION)
        .register_fn("#%native-fn-ptr-doc", lookup_doc)
        .register_fn("#%native-fn-ptr-doc->string", lookup_doc_value)
        .register_fn("multi-arity?", is_multi_arity)
        .register_value("make-struct-type", SteelVal::FuncV(make_struct_type))
        .register_value(
            "#%struct-update",
            SteelVal::MutFunc(struct_update_primitive),
        )
        .register_native_fn_definition(BOX_STRONG_DEFINITION)
        .register_native_fn_definition(UNBOX_DEFINITION)
        .register_native_fn_definition(SET_BOX_DEFINITION)
        .register_native_fn_definition(MAKE_WEAK_BOX_DEFINITION)
        .register_native_fn_definition(WEAK_BOX_VALUE_DEFINITION)
        .register_value("#%box", SteelVal::BuiltIn(make_mutable_box))
        .register_fn("#%check-initialized", check_initialized)
        .register_fn("#%check-assignable", check_assignable)
        .register_value(
            "#%uninitialized",
            Uninitialized.into_steelval().unwrap(),
        )
        .register_value("#%mstruct", SteelVal::BuiltIn(make_packed_struct))
        .register_value("#%mstruct-ref", SteelVal::FuncV(packed_struct_ref))
        .register_value("#%mstruct-set!", SteelVal::FuncV(packed_struct_set))
        .register_value("#%struct-type-key", SteelVal::FuncV(struct_type_key))
        .register_value("#%gc-collect", SteelVal::BuiltIn(gc_collection))
        .register_native_fn_definition(MAKE_MUTABLE_BOX_DEFINITION)
        .register_native_fn_definition(SET_BOX_MUTABLE_DEFINITION)
        .register_native_fn_definition(UNBOX_MUTABLE_DEFINITION)
        .register_native_fn_definition(PLAIN_UNBOX_MUTABLE_DEFINITION)
        .register_native_fn_definition(PLAIN_SET_BOX_MUTABLE_DEFINITION)
        .register_native_fn_definition(MAKE_CALLSTACK_PROFILER_DEFINITION)
        .register_native_fn_definition(CALLSTACK_HYDRATE_NAMES_DEFINITION)
        .register_native_fn_definition(SAMPLE_STACKS_DEFINITION)
        .register_native_fn_definition(DUMP_PROFILER_DEFINITION)
        .register_value(
            "attach-contract-struct!",
            SteelVal::FuncV(attach_contract_struct),
        )
        .register_value("get-contract-struct", SteelVal::FuncV(get_contract))
        .register_native_fn_definition(CURRENT_OS_DEFINITION)
        .register_native_fn_definition(TARGET_ARCH_DEFINITION)
        .register_native_fn_definition(PLATFORM_DLL_PREFIX_DEFINITION)
        .register_native_fn_definition(PATH_SEPARATOR_DEFINITION)
        .register_native_fn_definition(PLATFORM_DLL_EXTENSION_DEFINITION)
        .register_fn(
            "#%build-dylib",
            |_args: Vec<String>, _env_vars: Vec<(String, String)>| {
                #[cfg(feature = "dylib-build")]
                cargo_steel_lib::run(_args, _env_vars)
                    .map_err(|x| SteelErr::new(ErrorKind::Generic, x.to_string()))
            },
        )
        .register_native_fn_definition(FEATURE_DYLIB_BUILD_DEFINITION)
        .register_native_fn_definition(COMMAND_LINE_DEFINITION)
        .register_native_fn_definition(ERROR_OBJECT_MESSAGE_DEFINITION)
        .register_native_fn_definition(STEEL_HOME_LOCATION_DEFINITION)
        .register_fn("%#interner-memory-usage", interned_current_memory_usage)
        .register_native_fn_definition(PUSH_MODULE_CONTEXT_DEFINITION)
        .register_native_fn_definition(POP_MODULE_CONTEXT_DEFINITION)
        .register_native_fn_definition(GET_MODULE_CONTEXT_DEFINITION)
        .register_native_fn_definition(GET_MODULE_RELATIVE_CONTEXT_DEFINITION)
        .register_native_fn_definition(MODULE_EXPORTS_DEFINITION);

    module
        .register_native_fn_definition(WILL_EXECUTE_DEFINITION)
        .register_native_fn_definition(WILL_REGISTER_DEFINITION)
        .register_native_fn_definition(MAKE_WILL_EXECUTOR_DEFINITION);

    #[cfg(not(feature = "dylibs"))]
    module.register_native_fn_definition(super::engine::LOAD_MODULE_NOOP_DEFINITION);

    // TODO: Remove
    #[cfg(feature = "dylibs")]
    module.register_native_fn_definition(crate::steel_vm::dylib::LOAD_MODULE_DEFINITION);

    #[cfg(feature = "jit2")]
    module.register_native_fn_definition(super::vm::jit::JIT_COMPILE_DEFINITION);

    #[cfg(feature = "jit2")]
    module.register_native_fn_definition(super::vm::jit::JIT_COMPILE_TWO_DEFINITION);
    #[cfg(feature = "jit2")]
    module.register_native_fn_definition(super::vm::jit::JIT_DRAIN_DEFINITION);
    #[cfg(not(feature = "jit2"))]
    module.register_native_fn_definition(JIT_DRAIN_NOOP_DEFINITION);

    #[cfg(feature = "sync")]
    module.register_native_fn_definition(CLOSURE_TO_BOXED_FUNCTION_DEFINITION);

    module
}

// Without the jit nothing is ever queued for compilation, so there is nothing
// to wait for.
#[cfg(not(feature = "jit2"))]
#[steel_derive::function(name = "#%jit-drain", returns = Void, args(), raises = Never)]
fn jit_drain_noop() -> SteelVal {
    SteelVal::Void
}

/// Returns the command line passed to this process,
/// including the command name as first argument.
#[steel_derive::function(name = "command-line", args(), raises = Never)]
fn command_line() -> SteelList<String> {
    std::env::args().collect()
}

/// De/serialization from/to JSON.
#[steel_derive::define_module(name = "steel/json")]
fn json_module() -> BuiltInModule {
    let mut module = BuiltInModule::new("steel/json");
    module
        .register_native_fn_definition(
            crate::values::json_vals::STRING_TO_JSEXPR_INTERNED_DEFINITION,
        )
        .register_native_fn_definition(
            crate::values::json_vals::SERIALIZE_VAL_TO_STRING_DEFINITION,
        );
    module
}

fn syntax_to_module_impl(ctx: &mut VmCore, args: &[SteelVal]) -> Result<SteelVal> {
    if let SteelVal::SyntaxObject(s) = &args[0] {
        let span = s.syntax_loc();
        let source = span.source_id();

        if let Some(source) = source {
            let path = ctx.thread.compiler.read().sources.get_path(&source);
            // Check the OS:
            if cfg!(windows) {
                return path
                    .map(|x| x.to_str().unwrap().to_string().replace("\\", "/"))
                    .into_steelval();
            } else {
                return path
                    .map(|x| x.to_str().unwrap().to_string())
                    .into_steelval();
            }
        }
    }

    Ok(SteelVal::BoolV(false))
}

#[steel_derive::context(
    name = "syntax-originating-file",
    arity = Exact(1),
    args(Any),
    raises = Never
)]
fn syntax_to_module(ctx: &mut VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    Some(syntax_to_module_impl(ctx, args))
}

#[steel_derive::context(name = "#%syntax/raw", arity = Exact(3))]
fn syntax_raw(ctx: &mut VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    fn syntax_raw_impl(ctx: &mut VmCore, args: &[SteelVal]) -> Result<SteelVal> {
        let syntax = args[1].clone();
        let span = Span::from_steelval(&args[2])?;
        let interned_raw = intern_symbol(ctx, &args[..1]).unwrap()?;
        crate::rvals::Syntax::proto(interned_raw, syntax, span).into_steelval()
    }

    Some(syntax_raw_impl(ctx, args))
}

#[steel_derive::context(
    name = "#%path->source-id",
    arity = Exact(1),
    args(String),
    raises = BadArgs
)]
fn path_to_source_id(ctx: &mut VmCore, args: &[SteelVal]) -> Option<Result<SteelVal>> {
    fn path_to_source_id_impl(ctx: &mut VmCore, args: &[SteelVal]) -> Result<SteelVal> {
        let path = SteelString::from_steelval(&args[0])?;

        ctx.thread
            .compiler
            .read()
            .sources
            .get_source_id(Path::new(path.as_str()))
            .map(|x| SteelVal::IntV(x.0 as isize))
            .into_steelval()
    }

    Some(path_to_source_id_impl(ctx, args))
}

fn path_up(relative: SteelString) -> SteelVal {
    // Modules from a loader aren't on the disk
    if crate::compiler::modules::module_loader_in_use() {
        return SteelVal::BoolV(false);
    }
    let (dir, _) = crate::compiler::modules::requiring_location();
    dir.ancestors()
        .map(|dir| dir.join(relative.as_str()))
        .find(|path| path.is_file())
        .map(|path| SteelVal::StringV(path.to_string_lossy().as_ref().into()))
        .unwrap_or(SteelVal::BoolV(false))
}

fn wildcard(pattern: &[u8], name: &[u8]) -> bool {
    let (mut p, mut n) = (0, 0);
    let mut star = None;
    while n < name.len() {
        if p < pattern.len() && (pattern[p] == b'?' || pattern[p] == name[n]) {
            p += 1;
            n += 1;
        } else if p < pattern.len() && pattern[p] == b'*' {
            star = Some((p, n));
            p += 1;
        } else if let Some((at, matched)) = star {
            star = Some((at, matched + 1));
            p = at + 1;
            n = matched + 1;
        } else {
            return false;
        }
    }
    pattern[p..].iter().all(|x| *x == b'*')
}

// The files matching the pattern from the requiring module's directory, without the module itself
fn glob(pattern: SteelString) -> SteelVal {
    if crate::compiler::modules::module_loader_in_use() {
        return SteelVal::ListV(Default::default());
    }
    let (dir, own) = crate::compiler::modules::requiring_location();
    let parts: Vec<&str> = pattern.as_str().split('/').collect();
    let mut found = vec![std::path::PathBuf::new()];
    for (i, part) in parts.iter().enumerate() {
        let last = i + 1 == parts.len();
        let wanted = |path: &std::path::Path| {
            let full = dir.join(path);
            if last {
                full.is_file()
            } else {
                full.is_dir()
            }
        };
        let mut next = Vec::new();
        for path in found {
            if !part.contains(['*', '?']) {
                let path = path.join(part);
                if wanted(&path) {
                    next.push(path);
                }
                continue;
            }
            let mut names: Vec<String> = std::fs::read_dir(dir.join(&path))
                .into_iter()
                .flatten()
                .flatten()
                .filter_map(|x| x.file_name().into_string().ok())
                .filter(|x| wildcard(part.as_bytes(), x.as_bytes()))
                .collect();
            names.sort();
            next.extend(
                names
                    .into_iter()
                    .map(|x| path.join(x))
                    .filter(|x| wanted(x)),
            );
        }
        found = next;
    }
    let own = own.and_then(|x| std::fs::canonicalize(x).ok());
    SteelVal::ListV(
        found
            .into_iter()
            .filter(|x| own.is_none() || std::fs::canonicalize(dir.join(x)).ok() != own)
            .map(|x| SteelVal::StringV(x.to_string_lossy().as_ref().into()))
            .collect(),
    )
}

fn syntax_module() -> BuiltInModule {
    let mut module = BuiltInModule::new("steel/syntax");
    module
        .register_native_fn_definition(SYNTAX_TO_DATUM_DEFINITION)
        .register_native_fn_definition(RAW_SYNTAX_TO_DATUM_DEFINITION)
        .register_native_fn_definition(KERNEL_SYNTAX_TO_DATUM_DEFINITION)
        .register_native_fn_definition(KERNEL_SYNTAX_E_DEFINITION)
        .register_fn("#%syntax-spans", crate::rvals::syntax_spans)
        .register_fn("#%with-spans", crate::rvals::with_spans)
        .register_fn("syntax-loc", crate::rvals::Syntax::syntax_loc)
        .register_fn("syntax/loc", crate::rvals::Syntax::new)
        .register_fn("#%datum->syntax", datum_to_syntax)
        .register_fn("#%with-syntax-match", with_syntax_match)
        .register_fn("#%syntax-case-match", syntax_case_match)
        .register_fn("#%struct-info", struct_info_of)
        .register_native_fn_definition(crate::parser::spec_requests::SPEC_CHECK_DEFINITION)
        .register_fn("#%transformer-host", crate::parser::spec_requests::host)
        .register_fn(
            "#%set-transformer-host!",
            crate::parser::spec_requests::set_host,
        )
        .register_fn(
            "#%imports->require-spec",
            crate::compiler::modules::imports_to_require_spec,
        )
        .register_fn("#%path-up", path_up)
        .register_fn("#%glob", glob)
        .register_fn("#%module-exists?", |path: SteelString| {
            crate::compiler::modules::module_exists(path.as_str())
        })
        .register_fn("#%current-module-path", || {
            crate::parser::expand_visitor::current_module()
                .filter(|x| x.resolve() != "top-level")
                .map(|x| SteelVal::StringV(x.resolve().into()))
                .unwrap_or(SteelVal::BoolV(false))
        })
        .register_fn("#%record-struct-info!", record_struct_info)
        .register_fn("#%imported-from", |path: SteelString| {
            match crate::parser::expand_visitor::imported_from(path.as_str()) {
                Some(names) => SteelVal::ListV(
                    names
                        .into_iter()
                        .map(|x| SteelVal::SymbolV(x.resolve().into()))
                        .collect(),
                ),
                None => SteelVal::BoolV(false),
            }
        })
        .register_fn("#%defined-names", || {
            SteelVal::ListV(
                crate::parser::expand_visitor::defined_names()
                    .into_iter()
                    .map(|x| SteelVal::SymbolV(x.resolve().into()))
                    .collect(),
            )
        })
        .register_fn("#%imported?", |name: SteelVal| match name {
            SteelVal::SymbolV(name) => {
                crate::parser::expand_visitor::imported_here(InternedString::from(name.as_str()))
            }
            _ => false,
        })
        // Whether two identifiers given to a procedural macro refer to the same binding at the
        // use site: the same local, or neither is a local
        .register_fn(
            "#%syntax-same-binding?",
            |a: SteelVal, b: SteelVal| match (&a, &b) {
                (SteelVal::SyntaxObject(a), SteelVal::SyntaxObject(b)) => {
                    match (&a.syntax, &b.syntax) {
                        (SteelVal::SymbolV(x), SteelVal::SymbolV(y)) => {
                            let (x, y) = (
                                InternedString::from(x.as_str()),
                                InternedString::from(y.as_str()),
                            );
                            same_binding((x, &a.scopes()), (y, &b.scopes()))
                        }
                        _ => false,
                    }
                }
                _ => false,
            },
        )
        // Whether two syntax objects have the same scopes, like `bound-identifier=?`
        .register_fn("#%syntax-same-scopes?", |a: SteelVal, b: SteelVal| {
            match (&a, &b) {
                (SteelVal::SyntaxObject(a), SteelVal::SyntaxObject(b)) => a.scopes() == b.scopes(),
                _ => false,
            }
        })
        .register_fn(
            "#%syntax/with-mark-of",
            |syntax: SteelVal, other: SteelVal| match (&syntax, &other) {
                (SteelVal::SyntaxObject(s), SteelVal::SyntaxObject(o)) => {
                    crate::rvals::Syntax::clone(s).with_mark_of(o).into()
                }
                _ => syntax,
            },
        )
        .register_fn(
            "#%syntax/hygienic",
            crate::parser::kernel::hygienic_macro_input,
        )
        // A keyword argument's marker, which code made into data has for its keywords
        .register_fn("#%keyword-marker?", |x: SteelVal| match &x {
            SteelVal::SymbolV(s) => crate::rvals::keyword_argument_symbol(s).is_some(),
            _ => false,
        })
        .register_fn("syntax-span", crate::rvals::Syntax::syntax_loc)
        .register_fn("span-file-id", |span: Span| span.source_id.map(|x| x.0))
        .register_native_fn_definition(SYNTAX_RAW_DEFINITION)
        .register_native_fn_definition(SYNTAX_E_DEFINITION)
        .register_native_fn_definition(SYNTAXP_DEFINITION)
        .register_native_fn_definition(PATH_TO_SOURCE_ID_DEFINITION)
        .register_fn("#%debug-syntax->exprkind", |value| {
            let expr = TryFromSteelValVisitorForExprKind::root(&value);

            match expr {
                Ok(v) => {
                    println!("{}", v.to_pretty(60));
                }
                Err(e) => {
                    println!("{}", e);
                }
            }
        })
        .register_native_fn_definition(SYNTAX_TO_MODULE_DEFINITION);
    module
}

// #[derive(Clone, Copy)]
// pub struct SourceLocation {
//     span: Span,
//     source: Option<usize>,
// }

// impl Custom for SourceLocation {}

// TODO: Add integration for native functions to just write something like:
// pub fn dummy(args: RestArgs) where RestArgs just derefs to &[SteelVal] and the arguments
// can be selected that way

pub fn error_with_src_loc() -> SteelVal {
    SteelVal::FuncV(|args: &[SteelVal]| -> Result<SteelVal> {
        let mut error_message = String::new();

        if args.len() < 2 {
            stop!(ArityMismatch => "error-with-span expects at least 2 arguments - the span and the error message")
        }

        if let SteelVal::Void = &args[0] {
            for arg in &args[1..] {
                let error_val = arg.to_string();
                error_message.push(' ');
                error_message.push_str(error_val.trim_matches('\"'));
            }

            stop!(Generic => error_message);
        }

        let span = Span::from_steelval(&args[0])?;

        if !args[1..].is_empty() {
            for arg in &args[1..] {
                let error_val = arg.to_string();
                error_message.push(' ');
                error_message.push_str(error_val.trim_matches('\"'));
            }

            stop!(Generic => error_message; span);
        } else {
            stop!(ArityMismatch => "error-with-span takes at least one argument"; span);
        }
    })
}

pub fn error_from_error_with_span() -> SteelVal {
    SteelVal::FuncV(|args: &[SteelVal]| -> Result<SteelVal> {
        if args.len() != 2 {
            stop!(ArityMismatch => "raise-error-with-span expects at least 2 arguments - the error object and the span")
        }

        let mut steel_error = SteelErr::from_steelval(&args[0])?;

        // steel_error.span()

        if let Some(span) = steel_error.span() {
            steel_error.push_span_context_to_stack_trace_if_trace_exists(span);
        }

        let span = Span::from_steelval(&args[1])?;

        Err(steel_error.with_span(span))
    })
}

pub fn raise_error_from_error() -> SteelVal {
    SteelVal::FuncV(|args: &[SteelVal]| -> Result<SteelVal> {
        let steel_error = SteelErr::from_steelval(&args[0])?;

        Err(steel_error)
    })
}

// Be able to introspect on the modules - probably just need to add a modules
// field on the vm, or use a wrapped type with modules to find things
// TODO: Add magic number for modules. - key to magic number, do pointer equality
fn _lookup_doc(_ctx: &mut VmCore, _args: &[SteelVal]) -> Result<SteelVal> {
    // for value in ctx.thread.global_env.bindings_vec.iter() {
    //     if let
    // }

    todo!()
}

#[cfg(test)]
mod read_datum_tests {
    use super::*;
    use crate::gc::Gc;
    use crate::primitives::ports::would_block_objectp;
    use crate::values::port::Peekable;
    use std::io::{BufReader, Read, Write};
    use std::net::{TcpListener, TcpStream};
    use std::time::{Duration, Instant};

    struct Chunks {
        chunks: Vec<&'static [u8]>,
        next: usize,
        then_block: bool,
    }

    impl Read for Chunks {
        fn read(&mut self, buf: &mut [u8]) -> std::io::Result<usize> {
            match self.chunks.get(self.next) {
                Some(chunk) => {
                    buf[..chunk.len()].copy_from_slice(chunk);
                    self.next += 1;
                    Ok(chunk.len())
                }
                None if self.then_block => panic!("read again after the datum was complete"),
                None => Ok(0),
            }
        }
    }

    struct Trickle {
        bytes: Vec<u8>,
        at: usize,
        chunk: usize,
        stall: bool,
        stalling: bool,
    }

    impl Read for Trickle {
        fn read(&mut self, buf: &mut [u8]) -> std::io::Result<usize> {
            if self.stalling {
                self.stalling = false;

                return Err(std::io::Error::new(
                    std::io::ErrorKind::WouldBlock,
                    "nothing ready",
                ));
            }

            self.stalling = self.stall;

            let len = usize::min(
                usize::min(self.chunk, buf.len()),
                self.bytes.len() - self.at,
            );
            buf[..len].copy_from_slice(&self.bytes[self.at..self.at + len]);
            self.at += len;

            Ok(len)
        }
    }

    struct Blocks;

    impl Read for Blocks {
        fn read(&mut self, _: &mut [u8]) -> std::io::Result<usize> {
            Err(std::io::Error::new(
                std::io::ErrorKind::WouldBlock,
                "nothing ready",
            ))
        }
    }

    fn port_over(source: impl Read + Send + Sync + 'static) -> SteelPort {
        SteelPort::new(SteelPortRepr::DynReader(Peekable::new(BufReader::new(
            Box::new(source) as Box<dyn Read + Send + Sync>,
        ))))
    }

    fn stream(chunks: &[&'static str], then_block: bool) -> SteelPort {
        byte_stream(
            &chunks
                .iter()
                .map(|chunk| chunk.as_bytes())
                .collect::<Vec<_>>(),
            then_block,
        )
    }

    fn byte_stream(chunks: &[&'static [u8]], then_block: bool) -> SteelPort {
        port_over(Chunks {
            chunks: chunks.to_vec(),
            next: 0,
            then_block,
        })
    }

    fn trickle(source: &str, chunk: usize, stall: bool) -> SteelPort {
        port_over(Trickle {
            bytes: source.as_bytes().to_vec(),
            at: 0,
            chunk,
            stall,
            stalling: false,
        })
    }

    fn datums(port: &SteelPort) -> Vec<SteelVal> {
        let mut out = Vec::new();

        loop {
            let value = read_until_ready(port).0;

            if crate::primitives::ports::eof_objectp(&value) {
                return out;
            }

            out.push(value);
        }
    }

    fn read_until_ready(port: &SteelPort) -> (SteelVal, usize) {
        let deadline = Instant::now() + Duration::from_secs(10);
        let mut retries = 0;

        loop {
            let value = read_one(port).unwrap();

            if !would_block_objectp(&value) {
                return (value, retries);
            }

            assert!(Instant::now() < deadline);

            retries += 1;
        }
    }

    fn wait_for<T>(mut attempt: impl FnMut() -> Option<T>) -> T {
        let deadline = Instant::now() + Duration::from_secs(10);

        loop {
            if let Some(value) = attempt() {
                return value;
            }

            assert!(Instant::now() < deadline);

            std::thread::sleep(Duration::from_millis(1));
        }
    }

    fn is_suspended(port: &SteelPort) -> bool {
        let kept = port.port.write().take_parse_state();
        let there = kept.is_some();

        port.port.write().save_parse_state(kept);

        there
    }

    fn whole(input: &str) -> SteelVal {
        read_one(&SteelPort::new_input_port_string(input.to_string())).unwrap()
    }

    #[test]
    fn complete_list_does_not_wait() {
        let port = stream(&["(a b)"], true);
        assert_eq!(read_one(&port).unwrap(), whole("(a b)"));
    }

    #[test]
    fn closed_string_does_not_wait() {
        let port = stream(&["\"hi\""], true);
        assert_eq!(read_one(&port).unwrap(), whole("\"hi\""));
    }

    #[test]
    fn number_spans_a_read_boundary() {
        let port = stream(&["4", "2", " "], true);
        assert_eq!(read_one(&port).unwrap(), whole("42"));
    }

    #[test]
    fn number_finishes_at_eof() {
        let port = stream(&["4", "2"], false);
        assert_eq!(read_one(&port).unwrap(), whole("42"));
    }

    #[test]
    fn unquote_splicing_split_across_reads() {
        let port = stream(&["(a ,", "@b)"], true);
        assert_eq!(read_one(&port).unwrap(), whole("(a ,@b)"));
    }

    #[test]
    fn identifier_split_across_reads() {
        let port = stream(&["(vec", "tor 1)"], true);
        assert_eq!(read_one(&port).unwrap(), whole("(vector 1)"));
    }

    #[test]
    fn quoted_datum_split_across_reads() {
        let port = stream(&["'(1 ", "2 3)"], true);
        assert_eq!(read_one(&port).unwrap(), whole("'(1 2 3)"));
    }

    #[test]
    fn leftover_stays_on_the_port() {
        let port = stream(&["(a) (b)"], true);
        assert_eq!(read_one(&port).unwrap(), whole("(a)"));
        assert_eq!(read_one(&port).unwrap(), whole("(b)"));
    }

    #[test]
    fn unterminated_datum_at_eof() {
        let port = stream(&["(a ", "b"], false);
        assert!(read_one(&port).is_err());
    }

    #[test]
    fn blocked_source_does_not_wait() {
        let port = port_over(Blocks);

        assert!(would_block_objectp(&read_one(&port).unwrap()));
    }

    #[test]
    fn sequence_cut_short_waits_for_the_rest() {
        let port = byte_stream(&[b"\xe5", b"\x8d", b"\x83", b" "], false);

        assert_eq!(datums(&port), vec![SteelVal::SymbolV("\u{5343}".into())]);
    }

    #[test]
    fn chunking_does_not_change_the_datums() {
        static PROGRAMS: &[&str] = &[
            "1 2 3",
            "(a b) (c d)",
            "'(1 2) `(3 ,x ,@y) #'q",
            "#;(skipped) (kept) #;(also skipped) 42",
            "\"a string with ) and ( in it\" (after)",
            "#\\a #\\space (c)",
            "#u8(1 2 3) #(4 5)",
            "(nested (deeply (enough))) tail",
            "; a comment\n(after the comment)",
            "#| a block comment |# 7",
            "1/2 2.5 1+2i 10000000000000000000000",
            "(a\u{e9}b \"\u{1f600}\") end",
            "#!/usr/bin/env steel\n(shebang) 2",
        ];

        for program in PROGRAMS {
            let expected = datums(&SteelPort::new_input_port_string(program.to_string()));

            assert!(!expected.is_empty());

            for chunk in 1..=8 {
                for stall in [false, true] {
                    assert_eq!(datums(&trickle(program, chunk, stall)), expected);
                }
            }
        }
    }

    #[test]
    fn character_split_across_reads() {
        let port = byte_stream(&[b"(a \xc3", b"\xa9)"], true);

        assert_eq!(read_one(&port).unwrap(), whole("(a \u{e9})"));
    }

    #[test]
    fn cut_sequence_joins_the_token_in_front_of_it() {
        let port = SteelPort::new_input_port_bytevector(vec![b'4', b'2', 0xC3]);

        assert_eq!(datums(&port), vec![whole("42\u{fffd}")]);
    }

    #[test]
    fn malformed_bytes_join_the_token_in_front_of_them() {
        let port = SteelPort::new_input_port_bytevector(vec![b'4', b'2', 0xFF]);

        assert_eq!(datums(&port), vec![whole("42\u{fffd}")]);
    }

    #[test]
    fn malformed_bytes_are_not_the_end_of_the_source() {
        for bytes in [vec![0xC3], vec![0xFF]] {
            let port = SteelPort::new_input_port_bytevector(bytes.clone());

            assert_eq!(datums(&port), vec![whole("\u{fffd}")]);
        }
    }

    #[test]
    fn stalling_source_still_reads() {
        let port = trickle("(a b c)", 3, true);

        let (value, retries) = read_until_ready(&port);

        assert_eq!(value, whole("(a b c)"));
        assert!(retries > 0);
    }

    #[test]
    fn block_keeps_the_parsers_place() {
        let port = trickle("(a b c)", 4, true);

        assert!(would_block_objectp(&read_one(&port).unwrap()));
        assert!(is_suspended(&port));
        assert_eq!(read_until_ready(&port).0, whole("(a b c)"));
    }

    #[test]
    fn read_char_drops_the_parsers_place() {
        let port = trickle("(a b c)", 4, true);

        assert!(would_block_objectp(&read_one(&port).unwrap()));
        assert_eq!(
            port.read_char().unwrap(),
            MaybeBlocking::Nonblocking(Some('('))
        );
        assert!(!is_suspended(&port));
    }

    #[test]
    fn read_line_drops_the_parsers_place() {
        let port = trickle("(a b\nc)", 4, true);

        assert!(would_block_objectp(&read_one(&port).unwrap()));
        assert!(is_suspended(&port));

        let line = wait_for(|| match port.read_line().unwrap() {
            MaybeBlocking::Nonblocking((_, line)) => Some(line),
            MaybeBlocking::WouldBlock => None,
        });

        assert_eq!(line, "(a b\n");
        assert!(!is_suspended(&port));
        assert_eq!(read_until_ready(&port).0, whole("c"));
    }

    #[test]
    fn read_all_drops_the_parsers_place() {
        let port = trickle("(a b c)", 4, true);

        assert!(would_block_objectp(&read_one(&port).unwrap()));
        assert!(is_suspended(&port));

        let rest = wait_for(|| match port.read_all_str().unwrap() {
            MaybeBlocking::Nonblocking((_, text)) => Some(text),
            MaybeBlocking::WouldBlock => None,
        });

        assert_eq!(rest, "(a b c)");
        assert!(!is_suspended(&port));
    }

    #[test]
    fn socket_keeps_the_parsers_place() {
        let listener = TcpListener::bind("127.0.0.1:0").unwrap();
        let mut client = TcpStream::connect(listener.local_addr().unwrap()).unwrap();
        let (server, _) = listener.accept().unwrap();

        server.set_nonblocking(true).unwrap();

        let port = SteelPort::new(SteelPortRepr::TcpStream(Peekable::with_deadline(server)));

        client.write_all(b"(a b").unwrap();

        wait_for(|| {
            assert!(would_block_objectp(&read_one(&port).unwrap()));

            (!port.port.read().pending().is_empty()).then_some(())
        });

        assert!(is_suspended(&port));

        client.write_all(b" c)").unwrap();

        assert_eq!(read_until_ready(&port).0, whole("(a b c)"));
    }

    #[test]
    fn malformed_bytes_inside_a_list_substitute() {
        let port = SteelPort::new_input_port_bytevector(vec![b'(', 0xFF, b')']);

        assert_eq!(datums(&port), vec![whole("(\u{fffd})")]);
    }

    #[test]
    fn datum_before_malformed_bytes() {
        let port = SteelPort::new_input_port_bytevector(vec![b'(', b'a', b')', b' ', 0xFF]);

        assert_eq!(datums(&port), vec![whole("(a)"), whole("\u{fffd}")]);
    }

    #[test]
    fn error_leaves_the_rest() {
        let port = SteelPort::new_input_port_string(") (a)".to_string());

        assert!(read_one(&port).is_err());
        assert_eq!(read_one(&port).unwrap(), whole("(a)"));
    }

    #[test]
    fn datum_comment_is_skipped() {
        let port = SteelPort::new_input_port_string("#;(a) (b)".to_string());

        assert_eq!(read_one(&port).unwrap(), whole("(b)"));
    }

    #[test]
    fn datum_comment_split_across_reads() {
        let port = stream(&["#;(a", ") (b", ")"], true);

        assert_eq!(read_one(&port).unwrap(), whole("(b)"));
    }
}
