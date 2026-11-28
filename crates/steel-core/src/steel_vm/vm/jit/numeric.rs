use super::*;

#[cross_platform_fn]
fn num_equal_value_bool(ctx: *mut VmCore, left: SteelVal, right: SteelVal) -> bool {
    let guard = unsafe { &mut *ctx };

    match number_equality(&left, &right) {
        Ok(SteelVal::BoolV(b)) => b,
        // Same as extern_c_lte_register. Comparing a number against a
        // non-number is a runtime error, so report it.
        Ok(other) => {
            guard.is_native = false;
            guard.result = Some(Err(SteelErr::new(
                ErrorKind::TypeMismatch,
                format!("=: expected a boolean result, found: {}", other),
            )));
            false
        }
        Err(e) => {
            guard.is_native = false;
            guard.result = Some(Err(e));
            false
        }
    }
}

#[cross_platform_fn]
fn num_equal_int(ctx: *mut VmCore, left: SteelVal, right: SteelVal) -> SteelVal {
    // The jit only picks this when it has inferred an integer on the right.
    // The left can still be any value.
    assert!(matches!(right, SteelVal::IntV(_) | SteelVal::BigNum(_)));

    or_stash(ctx, number_equality(&left, &right))
}

#[cross_platform_fn]
fn num_equal_int_register(ctx: *mut VmCore, i: usize, right: SteelVal) -> bool {
    assert!(matches!(right, SteelVal::IntV(_) | SteelVal::BigNum(_)));
    let ctx = unsafe { &mut *ctx };
    let offset = ctx.get_offset();
    let left = &ctx.thread.stack[i + offset];

    match number_equality(&left, &right) {
        Ok(SteelVal::BoolV(b)) => b,
        Err(e) => {
            ctx.result = Some(Err(e));
            ctx.is_native = false;
            false
        }
        _ => unreachable!(),
    }
}

#[cross_platform_fn]
fn equal_binop_bool(_ctx: *mut VmCore, left: SteelVal, right: SteelVal) -> bool {
    left == right
}

#[cross_platform_fn]
fn equal_binop_register_bool(ctx: *mut VmCore, i: usize, right: SteelVal) -> bool {
    let ctx = unsafe { &mut *ctx };
    let offset = ctx.get_offset();
    let left = &ctx.thread.stack[i + offset];
    left == &right
}

// The value of `result`, or with an error, void and the error left for the interpreter, which
// takes over when the compiled code checks for a deopt. `result` is worked out before the
// reference to `ctx` is made.
#[inline(always)]
fn or_stash(ctx: *mut VmCore, result: Result<SteelVal>) -> SteelVal {
    super::calls::stash_error(unsafe { &mut *ctx }, result)
}

// `stash_error` for an answer that is a bool, false with an error
#[inline(always)]
fn stash_bool(ctx: &mut VmCore, result: Result<bool>) -> bool {
    match result {
        Ok(b) => b,
        Err(e) => {
            ctx.is_native = false;
            ctx.result = Some(Err(e));
            false
        }
    }
}

#[inline(always)]
fn or_stash_bool(ctx: *mut VmCore, result: Result<bool>) -> bool {
    stash_bool(unsafe { &mut *ctx }, result)
}

// `+` of all of them, folded left like the interpreter's
#[inline(always)]
fn add_all(a: &SteelVal, b: &SteelVal, rest: &[&SteelVal]) -> Result<SteelVal> {
    rest.iter()
        .try_fold(add_two_fallible(a, b)?, |sum, x| add_two_fallible(&sum, x))
}

// Whether `a` orders against `b` as `holds` asks, for `op`. A NaN orders against nothing,
// which is false; values that don't order against each other are an error.
#[inline(always)]
fn ordered(
    op: &str,
    a: &SteelVal,
    b: &SteelVal,
    holds: impl Fn(std::cmp::Ordering) -> bool,
) -> Result<bool> {
    match a.partial_cmp(b) {
        Some(ordering) => Ok(holds(ordering)),
        None if crate::steel_vm::primitives::real_pair(a, b) => Ok(false),
        None => Err(SteelErr::new(
            ErrorKind::TypeMismatch,
            format!("{} expected comparable values, found: {} and {}", op, a, b),
        )),
    }
}

macro_rules! extern_binop {
    ($name:tt, $func:tt) => {
        #[cross_platform_fn]
        fn $name(ctx: *mut VmCore, a: SteelVal, b: SteelVal) -> SteelVal {
            // Hand the error back the way extern_c_div_one does, so errors
            // like a divide by zero raise instead of panicking.
            or_stash(ctx, $func(&[a, b]))
        }
    };
}

#[cross_platform_fn]
fn extern_c_add_two(ctx: *mut VmCore, a: SteelVal, b: SteelVal) -> SteelVal {
    or_stash(ctx, add_two_fallible(&a, &b))
}

#[cross_platform_fn]
fn extern_c_add_three(ctx: *mut VmCore, a: SteelVal, b: SteelVal, c: SteelVal) -> SteelVal {
    or_stash(ctx, add_all(&a, &b, &[&c]))
}

#[cross_platform_fn]
fn extern_c_mult_three(ctx: *mut VmCore, a: SteelVal, b: SteelVal, c: SteelVal) -> SteelVal {
    or_stash(ctx, multiply_primitive(&[a, b, c]))
}

#[cross_platform_fn]
fn extern_c_sub_three(ctx: *mut VmCore, a: SteelVal, b: SteelVal, c: SteelVal) -> SteelVal {
    or_stash(ctx, subtract_primitive(&[a, b, c]))
}

#[cross_platform_fn]
fn extern_c_add_four(
    ctx: *mut VmCore,
    a: SteelVal,
    b: SteelVal,
    c: SteelVal,
    d: SteelVal,
) -> SteelVal {
    or_stash(ctx, add_all(&a, &b, &[&c, &d]))
}

// `+` of 5 values, folded left like the interpreter's
#[cross_platform_fn]
fn extern_c_add_five(
    ctx: *mut VmCore,
    a: SteelVal,
    b: SteelVal,
    c: SteelVal,
    d: SteelVal,
    e: SteelVal,
) -> SteelVal {
    or_stash(ctx, add_all(&a, &b, &[&c, &d, &e]))
}

// `+` of 6 values, folded left like the interpreter's
#[cross_platform_fn]
fn extern_c_add_six(
    ctx: *mut VmCore,
    a: SteelVal,
    b: SteelVal,
    c: SteelVal,
    d: SteelVal,
    e: SteelVal,
    f: SteelVal,
) -> SteelVal {
    or_stash(ctx, add_all(&a, &b, &[&c, &d, &e, &f]))
}

// `+` of 7 values, folded left like the interpreter's
#[cross_platform_fn]
fn extern_c_add_seven(
    ctx: *mut VmCore,
    a: SteelVal,
    b: SteelVal,
    c: SteelVal,
    d: SteelVal,
    e: SteelVal,
    f: SteelVal,
    g: SteelVal,
) -> SteelVal {
    or_stash(ctx, add_all(&a, &b, &[&c, &d, &e, &f, &g]))
}

// `+` of 8 values, folded left like the interpreter's
#[cross_platform_fn]
fn extern_c_add_eight(
    ctx: *mut VmCore,
    a: SteelVal,
    b: SteelVal,
    c: SteelVal,
    d: SteelVal,
    e: SteelVal,
    f: SteelVal,
    g: SteelVal,
    h: SteelVal,
) -> SteelVal {
    or_stash(ctx, add_all(&a, &b, &[&c, &d, &e, &f, &g, &h]))
}

#[cross_platform_fn]
fn extern_c_add_two_binop_register(ctx: *mut VmCore, reg: usize, b: SteelVal) -> SteelVal {
    let ctx = unsafe { &mut *ctx };
    let offset = ctx.get_offset();
    let a = &ctx.thread.stack[reg + offset];

    let result = add_two_fallible(a, &b);
    stash_error(ctx, result)
}

#[cross_platform_fn]
fn extern_c_add_two_binop_register_both(ctx: *mut VmCore, reg1: usize, reg2: usize) -> SteelVal {
    let ctx = unsafe { &mut *ctx };
    let offset = ctx.get_offset();
    let a = &ctx.thread.stack[reg1 + offset];
    let b = &ctx.thread.stack[reg2 + offset];

    let result = add_two_fallible(a, b);
    stash_error(ctx, result)
}

#[cross_platform_fn]
fn extern_c_sub_two_int_reg(ctx: *mut VmCore, reg: usize, b: SteelVal) -> SteelVal {
    let ctx = unsafe { &mut *ctx };
    // Lets try to avoid the drop glue getting generated here?
    let b = std::mem::ManuallyDrop::new(b);
    let rhs = if let SteelVal::IntV(i) = &*b {
        *i
    } else {
        unsafe { unreachable_unchecked() }
    };

    let offset = ctx.get_offset();
    let a = &ctx.thread.stack[reg + offset];

    match a {
        SteelVal::IntV(l) => match (*l).checked_sub(rhs as _) {
            Some(x) => SteelVal::IntV(x),
            None => {
                let res = BigInt::from(*l) - rhs;
                res.into_steelval().unwrap()
            }
        },
        _ => {
            let result = subtract_primitive(&[a.clone(), SteelVal::IntV(rhs as _)]);
            stash_error(ctx, result)
        }
    }
}

#[cross_platform_fn]
fn extern_c_add_two_int_reg(ctx: *mut VmCore, reg: usize, b: SteelVal) -> SteelVal {
    let ctx = unsafe { &mut *ctx };
    // Lets try to avoid the drop glue getting generated here?
    let b = std::mem::ManuallyDrop::new(b);
    let rhs = if let SteelVal::IntV(i) = &*b {
        *i
    } else {
        unsafe { unreachable_unchecked() }
    };

    let offset = ctx.get_offset();
    let a = &ctx.thread.stack[reg + offset];

    let result = add_primitive(&[a.clone(), SteelVal::IntV(rhs as _)]);
    stash_error(ctx, result)
}

#[cross_platform_fn]
fn extern_c_sub_two_float_reg(ctx: *mut VmCore, reg: usize, b: SteelVal) -> SteelVal {
    let ctx = unsafe { &mut *ctx };
    // Lets try to avoid the drop glue getting generated here?
    let b = std::mem::ManuallyDrop::new(b);
    let rhs = if let SteelVal::NumV(i) = &*b {
        *i
    } else {
        unsafe { unreachable_unchecked() }
    };

    let offset = ctx.get_offset();
    let a = &ctx.thread.stack[reg + offset];

    match a {
        _ => {
            let result = subtract_primitive(&[a.clone(), SteelVal::NumV(rhs as _)]);
            stash_error(ctx, result)
        }
    }
}

#[cross_platform_fn]
fn extern_c_sub_two_reg(ctx: *mut VmCore, reg: usize, b: SteelVal) -> SteelVal {
    use crate::primitives::numbers::sub_two;

    let ctx = unsafe { &mut *ctx };

    let offset = ctx.get_offset();
    let a = &ctx.thread.stack[reg + offset];

    let result = sub_two(a, &b);
    stash_error(ctx, result)
}

#[cross_platform_fn]
fn extern_c_sub_two_int(ctx: *mut VmCore, a: SteelVal, b: SteelVal) -> SteelVal {
    let ctx = unsafe { &mut *ctx };
    let rhs = if let SteelVal::IntV(i) = b {
        i
    } else {
        panic!()
    };

    match a {
        SteelVal::IntV(l) => match l.checked_sub(rhs) {
            Some(x) => SteelVal::IntV(x),
            None => {
                let res = BigInt::from(l) - rhs;
                res.into_steelval().unwrap()
            }
        },
        _ => {
            let result = subtract_primitive(&[a.clone(), SteelVal::IntV(rhs)]);
            stash_error(ctx, result)
        }
    }
}

#[cross_platform_fn]
fn extern_c_sub_two_both_reg(ctx: *mut VmCore, l: usize, r: usize) -> SteelVal {
    let ctx = unsafe { &mut *ctx };

    let offset = ctx.get_offset();
    let a = &ctx.thread.stack[l + offset];
    let b = &ctx.thread.stack[r + offset];

    let result = crate::primitives::numbers::sub_two(a, b);
    stash_error(ctx, result)
}

#[cross_platform_fn]
fn extern_c_negate(ctx: *mut VmCore, arg: SteelVal) -> SteelVal {
    or_stash(ctx, crate::primitives::numbers::negate(&arg))
}

extern_binop!(extern_c_sub_two, subtract_primitive);

// Go through the primitive so a pair that cannot be ordered raises, the same
// as `gt`/`gte`. `SteelVal::BoolV(a <= b)` would answer `#false` for it.
extern_binop!(extern_c_lt_two, lt_outlined);

extern_binop!(extern_c_lte_two, lte_outlined);

// Bool-returning comparisons on two arbitrary values.
//
// The `*-binop` helpers return a boxed `SteelVal`, which works when the JIT
// pushes the result. The fallback arm of an inlined comparison needs an unboxed
// `i1` to match the inlined arm.
//
// These must match `ordering_primitive` (the shared body of `<`, `<=`, `>` and
// `>=`), or an expression answers differently depending on whether the jit
// inlined the comparison. So they raise when `partial_cmp` returns `None`, unless both
// are real numbers (NaN), which is false.
//
// The check is comparability, and does not require `realp` like
// `extern_c_lte_register` does. Strings order against strings; an incomparable
// pair, such as a number and a string, raises.
//
// These are plain comments because `cross_platform_fn` re-emits the item's
// attributes after the `extern "C-unwind"`, so a `///` here is a syntax error.
#[cross_platform_fn]
fn extern_c_lt_two_value_bool(ctx: *mut VmCore, a: SteelVal, b: SteelVal) -> bool {
    or_stash_bool(ctx, ordered("<", &a, &b, std::cmp::Ordering::is_lt))
}

#[cross_platform_fn]
fn extern_c_lte_two_value_bool(ctx: *mut VmCore, a: SteelVal, b: SteelVal) -> bool {
    or_stash_bool(ctx, ordered("<=", &a, &b, std::cmp::Ordering::is_le))
}

#[cross_platform_fn]
fn extern_c_gt_two_value_bool(ctx: *mut VmCore, a: SteelVal, b: SteelVal) -> bool {
    or_stash_bool(ctx, ordered(">", &a, &b, std::cmp::Ordering::is_gt))
}

#[cross_platform_fn]
fn extern_c_gte_two_value_bool(ctx: *mut VmCore, a: SteelVal, b: SteelVal) -> bool {
    or_stash_bool(ctx, ordered(">=", &a, &b, std::cmp::Ordering::is_ge))
}

// The three argument orderings, `(< a b c)`. Like the two argument ones, these
// go through the primitive so an unorderable pair raises instead of answering
// `#false`.
#[cross_platform_fn]
fn extern_c_lt_three(ctx: *mut VmCore, a: SteelVal, b: SteelVal, c: SteelVal) -> SteelVal {
    or_stash(ctx, lt_outlined(&[a, b, c]))
}

#[cross_platform_fn]
fn extern_c_lte_three(ctx: *mut VmCore, a: SteelVal, b: SteelVal, c: SteelVal) -> SteelVal {
    or_stash(ctx, lte_outlined(&[a, b, c]))
}

#[cross_platform_fn]
fn extern_c_gt_three(ctx: *mut VmCore, a: SteelVal, b: SteelVal, c: SteelVal) -> SteelVal {
    or_stash(ctx, gt_outlined(&[a, b, c]))
}

#[cross_platform_fn]
fn extern_c_gte_three(ctx: *mut VmCore, a: SteelVal, b: SteelVal, c: SteelVal) -> SteelVal {
    or_stash(ctx, gte_outlined(&[a, b, c]))
}

// `b` is known to be an integer, but `a` is whatever was on the stack, so this
// still has to reject an `a` that will not order against it.
#[cross_platform_fn]
fn extern_c_lte_two_int(ctx: *mut VmCore, a: SteelVal, b: SteelVal) -> SteelVal {
    assert!(matches!(b, SteelVal::IntV(_)));
    or_stash(ctx, lte_outlined(&[a, b]))
}

#[cross_platform_fn]
fn extern_c_lte_register(ctx: *mut VmCore, reg: usize, b: SteelVal) -> bool {
    let ctx = unsafe { &mut *ctx };
    let offset = ctx.get_offset();
    let a = &ctx.thread.stack[reg + offset];

    let result = ordered("<=", a, &b, std::cmp::Ordering::is_le);
    stash_bool(ctx, result)
}

#[cross_platform_fn]
fn extern_c_lte_register_int(ctx: *mut VmCore, reg: usize, b: SteelVal) -> bool {
    assert!(matches!(b, SteelVal::IntV(_)));
    let ctx = unsafe { &mut *ctx };
    let offset = ctx.get_offset();
    let a = &ctx.thread.stack[reg + offset];

    // Avoid the drop glue. We've already asserted that this is an integer
    let b = ManuallyDrop::new(b);

    let result = ordered("<=", a, &*b, std::cmp::Ordering::is_le);
    stash_bool(ctx, result)
}

#[cross_platform_fn]
fn extern_c_gte_register_int(ctx: *mut VmCore, reg: usize, b: SteelVal) -> bool {
    assert!(matches!(b, SteelVal::IntV(_)));
    let ctx = unsafe { &mut *ctx };
    let offset = ctx.get_offset();
    let a = &ctx.thread.stack[reg + offset];

    // Avoid the drop glue. We've already asserted that this is an integer
    let b = ManuallyDrop::new(b);

    let result = ordered(">=", a, &*b, std::cmp::Ordering::is_ge);
    stash_bool(ctx, result)
}

#[cross_platform_fn]
fn extern_c_gte_register_unknown(ctx: *mut VmCore, reg: usize, b: SteelVal) -> bool {
    let ctx = unsafe { &mut *ctx };
    let offset = ctx.get_offset();
    let a = &ctx.thread.stack[reg + offset];

    let result = ordered(">=", a, &b, std::cmp::Ordering::is_ge);
    stash_bool(ctx, result)
}

#[cross_platform_fn]
fn extern_c_lt_register_int(ctx: *mut VmCore, reg: usize, b: SteelVal) -> bool {
    assert!(matches!(b, SteelVal::IntV(_)));
    let ctx = unsafe { &mut *ctx };
    let offset = ctx.get_offset();
    let a = &ctx.thread.stack[reg + offset];

    // Avoid the drop glue. We've already asserted that this is an integer
    let b = ManuallyDrop::new(b);

    let result = ordered("<", a, &*b, std::cmp::Ordering::is_lt);
    stash_bool(ctx, result)
}

#[cross_platform_fn]
fn extern_c_gt_register_int(ctx: *mut VmCore, reg: usize, b: SteelVal) -> bool {
    assert!(matches!(b, SteelVal::IntV(_)));
    let ctx = unsafe { &mut *ctx };
    let offset = ctx.get_offset();
    let a = &ctx.thread.stack[reg + offset];

    // Avoid the drop glue. We've already asserted that this is an integer
    let b = ManuallyDrop::new(b);

    let result = ordered(">", a, &*b, std::cmp::Ordering::is_gt);
    stash_bool(ctx, result)
}

#[cross_platform_fn]
fn extern_c_lt_two_int(ctx: *mut VmCore, a: SteelVal, b: SteelVal) -> SteelVal {
    assert!(matches!(b, SteelVal::IntV(_)));
    or_stash(ctx, lt_outlined(&[a, b]))
}

#[cross_platform_fn]
fn extern_c_null_handler(a: SteelVal) -> SteelVal {
    let result = match a {
        SteelVal::ListV(l) => l.is_empty(),
        SteelVal::VectorV(v) => v.is_empty(),
        SteelVal::MutableVector(v) => {
            let ptr = v.strong_ptr();
            let guard = &ptr.lock().value;
            guard.is_empty()
        }
        _ => false,
    };

    SteelVal::BoolV(result)
}

extern_binop!(extern_c_gt_two, gt_outlined);

extern_binop!(extern_c_gte_two, gte_outlined);

extern_binop!(extern_c_mult_two, multiply_primitive);

extern_binop!(extern_c_div_two, divide_primitive);

#[cross_platform_fn]
fn extern_c_div_one(ctx: *mut VmCore, a: SteelVal) -> SteelVal {
    or_stash(ctx, divide_primitive(&[a]))
}

// Arithmetic or a comparison at an arity the jit has no fixed helper for. The
// operands are the top `arity` values of the vm stack. `code` is
// `variadic_numeric_code` in the jit.
#[cross_platform_fn]
fn variadic_numeric_spilled(ctx: *mut VmCore<'_>, code: usize, arity: usize) -> SteelVal {
    let ctx = unsafe { &mut *ctx };

    let func: fn(&[SteelVal]) -> Result<SteelVal> = match code {
        0 => add_primitive,
        1 => subtract_primitive,
        2 => multiply_primitive,
        3 => divide_primitive,
        4 => lt_primitive,
        5 => crate::steel_vm::primitives::lte_primitive,
        6 => gt_primitive,
        7 => gte_primitive,
        _ => unreachable!("not a code the jit gives"),
    };

    let len = ctx.thread.stack.len();
    let result = func(&ctx.thread.stack[len - arity..]);
    let _ = ctx.thread.stack.truncate(len - arity);

    stash_error(ctx, result)
}

// The comparisons are `#[inline(always)]` for the VM; these slow paths share
// one copy of each instead.
#[inline(never)]
fn lt_outlined(args: &[SteelVal]) -> Result<SteelVal> {
    lt_primitive(args)
}

#[inline(never)]
fn lte_outlined(args: &[SteelVal]) -> Result<SteelVal> {
    lte_primitive(args)
}

#[inline(never)]
fn gt_outlined(args: &[SteelVal]) -> Result<SteelVal> {
    gt_primitive(args)
}

#[inline(never)]
fn gte_outlined(args: &[SteelVal]) -> Result<SteelVal> {
    gte_primitive(args)
}
