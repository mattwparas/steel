use super::*;

/// A primitive's result as its value's tag and payload words, read where the
/// primitive wrote them (see `copy_by_halves`). An error is put in `err` and
/// gives the tag `u64::MAX`. Two words stay in registers on the way out, where
/// a `Result` would be copied whole. It is read in place and forgotten: moving
/// it copies it in words, which stalls as a whole copy does.
#[inline(always)]
pub(super) fn result_halves(res: Result<SteelVal>, err: &mut Option<SteelErr>) -> [u64; 2] {
    // Volatile, as in `value_halves`
    let halves = match &res {
        Ok(v) => unsafe { value_halves(v) },
        Err(_) => {
            *err = unsafe { core::ptr::read_volatile(&res as *const Result<SteelVal>) }.err();
            [u64::MAX, 0]
        }
    };
    core::mem::forget(res);
    halves
}

/// The value `result_halves` read, or its error handed to the interpreter.
#[inline(always)]
pub(super) fn value_or_raise(
    ctx: *mut VmCore,
    fallback_ip: usize,
    halves: [u64; 2],
    err: Option<SteelErr>,
) -> SteelVal {
    match err {
        None => unsafe { core::mem::transmute::<[u64; 2], SteelVal>(halves) },
        Some(e) => raise_at(unsafe { &mut *ctx }, fallback_ip, e),
    }
}

/// `result_halves` then `value_or_raise`.
#[inline(always)]
pub(super) fn ok_or_raise(ctx: *mut VmCore, fallback_ip: usize, res: Result<SteelVal>) -> SteelVal {
    let mut err = None;
    let halves = result_halves(res, &mut err);
    value_or_raise(ctx, fallback_ip, halves, err)
}

/// Hands an error from a primitive to the interpreter, which reports it from
/// `fallback_ip`.
#[cold]
pub(super) fn raise_at(ctx: &mut VmCore, fallback_ip: usize, e: SteelErr) -> SteelVal {
    ctx.ip = fallback_ip;
    ctx.result = Some(Err(e.set_span_if_none(ctx.current_span())));
    ctx.is_native = false;
    SteelVal::Void
}

helper_family! {
    CallPrimitiveDefinitions, mod call_primitive_function_deopt,
    names "call_primitive_function_deopt_" "",
    add_func fn(
        ctx: *mut VmCore,
        func: fn(&[SteelVal]) -> Result<SteelVal>,
        fallback_ip: usize
    ) -> SteelVal,
    arities [0 1 2 3 4 5 6 7 8],
    |args| {
        let ctx = unsafe { &mut *ctx };
        let mut err = None;
        let halves = ctx.thread.enter_safepoint_holding(&args, |_: &SteelThread| {
            result_halves((func)(&args), &mut err)
        });
        value_or_raise(ctx, fallback_ip, halves, err)
    }
}

helper_family! {
    CallPrimitiveBorrowedDefinitions, mod call_primitive_function_borrowed,
    names "call_primitive_function_borrowed_" "",
    add_func fn(
        ctx: *mut VmCore,
        func: fn(&[SteelVal]) -> Result<SteelVal>,
        fallback_ip: usize,
        owned: u64
    ) -> SteelVal,
    arities [1 2 3 4 5 6 7 8],
    |args| {
        // Bit `i` of `owned` is set when argument `i` was handed over. The rest
        // are still held by the caller, so they are read here but not dropped.
        let ctx = unsafe { &mut *ctx };
        let mut args = core::mem::ManuallyDrop::new(args);
        let mut err = None;
        let halves = ctx.thread.enter_safepoint_holding(&*args, |_: &SteelThread| {
            result_halves((func)(&*args), &mut err)
        });
        // Dropped where they are, a copy to drop would stall (see `copy_by_halves`)
        for (i, arg) in args.iter_mut().enumerate() {
            if owned & (1 << i) != 0 {
                unsafe { core::ptr::drop_in_place(arg) };
            }
        }
        value_or_raise(ctx, fallback_ip, halves, err)
    }
}

helper_family! {
    CallPrimitiveMutDefinitions, mod call_primitive_mut_function_deopt,
    names "call_primitive_mut_function_deopt_" "",
    add_func fn(
        ctx: *mut VmCore,
        func: fn(&mut [SteelVal]) -> Result<SteelVal>,
        fallback_ip: usize
    ) -> SteelVal,
    arities [0 1 2 3 4 5 6 7 8],
    |args| ok_or_raise(ctx, fallback_ip, (func)(&mut args))
}

/// `call_primitive_function_fixed_deopt_N`, for a primitive taking exactly `N`
/// arguments by value. The function pointer's type depends on the arity, which
/// `helper_family!` can't express.
macro_rules! make_primitive_function_fixed_arity_deopt {
    ($(($name:tt, $($typ:ident),*)),*) => {

        pub struct CallPrimitiveFixedDefinitions;

        impl CallPrimitiveFixedDefinitions {
            pub fn register(map: &mut crate::jit2::cgen::FunctionMap) {
                $(
                    #[cfg(target_os = "windows")]
                    map.add_func(
                        stringify!($name),
                        $name as extern "sysv64-unwind" fn(ctx: *mut VmCore, func: fn($($typ: SteelVal),*) -> Result<SteelVal>, fallback_ip: usize, $($typ: SteelVal),*) -> SteelVal
                    );


                    #[cfg(not(target_os = "windows"))]
                    map.add_func(
                        stringify!($name),
                        $name as extern "C-unwind" fn(ctx: *mut VmCore, func: fn($($typ: SteelVal),*) -> Result<SteelVal>, fallback_ip: usize, $($typ: SteelVal),*) -> SteelVal
                    );
                )*
            }

            pub fn arity_to_name(count: usize) -> Option<&'static str> {
                $(
                    {
                        $(
                            let $typ = 0usize;
                        )*

                        let arr: &[usize] = &[$($typ),*];

                        if count == arr.len() {
                            return Some(stringify!($name));
                        }
                    }
                )*

                None
            }
        }

        $(
            #[cross_platform_fn]
            fn $name(
                ctx: *mut VmCore,
                func: fn($($typ: SteelVal),*) -> Result<SteelVal>,
                fallback_ip: usize,
                $($typ: SteelVal),*
            ) -> SteelVal {
                ok_or_raise(ctx, fallback_ip, (func)($($typ),*))
            }
        )*
    };
}

make_primitive_function_fixed_arity_deopt!(
    (call_primitive_function_fixed_deopt_0,),
    (call_primitive_function_fixed_deopt_1, a),
    (call_primitive_function_fixed_deopt_2, a, b),
    (call_primitive_function_fixed_deopt_3, a, b, c),
    (call_primitive_function_fixed_deopt_4, a, b, c, d),
    (call_primitive_function_fixed_deopt_5, a, b, c, d, e),
    (call_primitive_function_fixed_deopt_6, a, b, c, d, e, f),
    (call_primitive_function_fixed_deopt_7, a, b, c, d, e, f, g),
    (
        call_primitive_function_fixed_deopt_8,
        a,
        b,
        c,
        d,
        e,
        f,
        g,
        h
    )
);
