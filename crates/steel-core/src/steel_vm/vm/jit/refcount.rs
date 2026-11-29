use super::*;

#[cross_platform_fn]
fn drop_value(ctx: *mut VmCore, arg: SteelVal) {
    unsafe { &mut *ctx }.ip += 1;
    drop(arg);
}

#[cross_platform_fn]
fn drop_box(arg: crate::values::closed::HeapRef<SteelVal>) {
    drop(arg);
}

#[cross_platform_fn]
fn drop_one(arg: SteelVal) {
    drop(arg);
}

#[cross_platform_fn]
fn clone_one(arg: SteelVal) {
    // Manually drop, means the destructor won't get called.
    let arg = ManuallyDrop::new(arg);

    // Clone it, don't call the destructor
    std::mem::forget((&*arg).clone());
}

// The post-decrement and slow-decrement helpers below are called by jitted code
// that has given up the value's reference (lowering the biased count to zero
// itself for the post-decrement ones, on the owner thread; or as a non-owner
// for the slow ones). Each handle is held in a ManuallyDrop so it's not
// dropped a second time, which is what the steel_rc functions require.
#[cross_platform_fn]
fn drop_value_post_fast_decrement(arg: SteelVal) {
    use SteelVal::*;

    let mut arg = ManuallyDrop::new(arg);

    match &mut *arg {
        Closure(gc) => {
            // Fast decrement
            unsafe { gc.0.fast_decrement_post_ref_count_dec() };
        }

        VectorV(v) => {
            unsafe { v.0 .0.fast_decrement_post_ref_count_dec() };
        }

        StringV(s) => {
            unsafe { s.0 .0.fast_decrement_post_ref_count_dec() };
        }

        SymbolV(s) => {
            unsafe { s.0 .0.fast_decrement_post_ref_count_dec() };
        }

        KeywordV(s) => {
            unsafe { s.0 .0.fast_decrement_post_ref_count_dec() };
        }

        Custom(gc) => {
            unsafe { gc.0.fast_decrement_post_ref_count_dec() };
        }

        HashMapV(hm) => {
            unsafe { hm.0 .0.fast_decrement_post_ref_count_dec() };
        }

        HashSetV(hs) => {
            unsafe { hs.0 .0.fast_decrement_post_ref_count_dec() };
        }

        CustomStruct(gc) => {
            unsafe { gc.fast_decrement_post_ref_count_dec() };
        }

        MutableStruct(gc) => {
            unsafe { gc.fast_decrement_post_ref_count_dec() };
        }

        PortV(gc) => {
            unsafe { gc.port.0.fast_decrement_post_ref_count_dec() };
        }

        IterV(gc) => {
            unsafe { gc.0.fast_decrement_post_ref_count_dec() };
        }

        ReducerV(r) => {
            unsafe { r.0.fast_decrement_post_ref_count_dec() };
        }

        BoxedFunction(f) => {
            unsafe { f.0.fast_decrement_post_ref_count_dec() };
        }

        FutureFunc(f) => {
            unsafe { f.fast_decrement_post_ref_count_dec() };
        }

        FutureV(v) => {
            unsafe { v.0.fast_decrement_post_ref_count_dec() };
        }

        BoxedIterator(i) => {
            unsafe { i.0.fast_decrement_post_ref_count_dec() };
        }

        SyntaxObject(s) => {
            unsafe { s.0.fast_decrement_post_ref_count_dec() };
        }

        Reference(r) => {
            unsafe { r.0.fast_decrement_post_ref_count_dec() };
        }

        ListV(l) => {
            unsafe { l.inner_ptr_mut().0.fast_decrement_post_ref_count_dec() };
        }

        Pair(gc) => {
            unsafe { gc.0.fast_decrement_post_ref_count_dec() };
        }

        Boxed(gc) => {
            unsafe { gc.0.fast_decrement_post_ref_count_dec() };
        }

        BigNum(gc) => {
            unsafe { gc.0.fast_decrement_post_ref_count_dec() };
        }

        BigRational(gc) => {
            unsafe { gc.0.fast_decrement_post_ref_count_dec() };
        }

        Complex(gc) => {
            unsafe { gc.0.fast_decrement_post_ref_count_dec() };
        }

        ByteVector(bv) => {
            unsafe { bv.vec.0.fast_decrement_post_ref_count_dec() };
        }

        other => {
            panic!(
                "Calling fast decrement post ref count on a non pointer value: {}",
                other
            );
        }
    };
}

#[cross_platform_fn]
fn drop_value_post_fast_decrement_closure(arg: Gc<ByteCodeLambda>) {
    let mut arg = ManuallyDrop::new(arg);
    unsafe { arg.0.fast_decrement_post_ref_count_dec() };
}

#[cross_platform_fn]
fn increment_ref_count_slow_closure(arg: Gc<ByteCodeLambda>) {
    let mut arg = ManuallyDrop::new(arg);

    arg.0.raw_slow_increment();
}

#[cross_platform_fn]
fn drop_value_slow_decrement(arg: SteelVal) {
    use SteelVal::*;

    let mut arg = ManuallyDrop::new(arg);

    match &mut *arg {
        Closure(gc) => {
            // Fast decrement
            unsafe { gc.0.raw_slow_decrement() };
        }

        VectorV(v) => {
            unsafe { v.0 .0.raw_slow_decrement() };
        }

        StringV(s) => {
            unsafe { s.0 .0.raw_slow_decrement() };
        }

        SymbolV(s) => {
            unsafe { s.0 .0.raw_slow_decrement() };
        }

        KeywordV(s) => {
            unsafe { s.0 .0.raw_slow_decrement() };
        }

        Custom(gc) => {
            unsafe { gc.0.raw_slow_decrement() };
        }

        HashMapV(hm) => {
            unsafe { hm.0 .0.raw_slow_decrement() };
        }

        HashSetV(hs) => {
            unsafe { hs.0 .0.raw_slow_decrement() };
        }

        CustomStruct(gc) => {
            unsafe { gc.raw_slow_decrement() };
        }

        MutableStruct(gc) => {
            unsafe { gc.raw_slow_decrement() };
        }

        PortV(gc) => {
            unsafe { gc.port.0.raw_slow_decrement() };
        }

        IterV(gc) => {
            unsafe { gc.0.raw_slow_decrement() };
        }

        ReducerV(r) => {
            unsafe { r.0.raw_slow_decrement() };
        }

        BoxedFunction(f) => {
            unsafe { f.0.raw_slow_decrement() };
        }

        FutureFunc(f) => {
            unsafe { f.raw_slow_decrement() };
        }

        FutureV(v) => {
            unsafe { v.0.raw_slow_decrement() };
        }

        BoxedIterator(i) => {
            unsafe { i.0.raw_slow_decrement() };
        }

        SyntaxObject(s) => {
            unsafe { s.0.raw_slow_decrement() };
        }

        Reference(r) => {
            unsafe { r.0.raw_slow_decrement() };
        }

        ListV(l) => {
            unsafe { l.inner_ptr_mut().0.raw_slow_decrement() };
        }

        Pair(gc) => {
            unsafe { gc.0.raw_slow_decrement() };
        }

        Boxed(gc) => {
            unsafe { gc.0.raw_slow_decrement() };
        }

        BigNum(gc) => {
            unsafe { gc.0.raw_slow_decrement() };
        }

        BigRational(gc) => {
            unsafe { gc.0.raw_slow_decrement() };
        }

        Complex(gc) => {
            unsafe { gc.0.raw_slow_decrement() };
        }

        ByteVector(bv) => {
            unsafe { bv.vec.0.raw_slow_decrement() };
        }

        _ => {
            panic!("Calling fast decrement post ref count on a non pointer value");
        }
    };
}

#[cross_platform_fn]
fn drop_value_slow_decrement_closure(arg: Gc<ByteCodeLambda>) {
    let mut arg = ManuallyDrop::new(arg);
    unsafe { arg.0.raw_slow_decrement() };
}
