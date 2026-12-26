use super::*;

#[cross_platform_fn]
fn setup_closure_call_arity(
    ctx: *mut VmCore,
    closure: Gc<ByteCodeLambda>,
    arity: usize,
    fallback_arity: usize,
) -> SteelVal {
    let ctx = unsafe { &mut *ctx };

    // With `STEEL_STACK_DEBUG=1`, report how much native stack the jitted frames
    // are using when they hand off here.
    if crate::config::config().stack_debug {
        steel_parser::process_state! {
            #[state(Runtime)]
            static N: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
        }
        if N.fetch_add(1, std::sync::atomic::Ordering::Relaxed) % 200000 == 0 {
            let here = 0u8;
            let sp = &here as *const u8 as usize;
            let anchor = ctx.thread.native_stack_anchor;
            eprintln!(
                "[stack] anchor={anchor:#x} sp={sp:#x} used={} frames={}",
                anchor.wrapping_sub(sp) as i64,
                ctx.thread.stack_frames.len()
            );
        }
    }
    let closure = ManuallyDrop::new(closure);

    ctx.ip = fallback_arity;
    // Arity mismatches end up here, since the generated fast path only takes a
    // closure whose arity matches. The error has to be reported, otherwise no
    // frame is pushed and the stack is misread.
    if let Err(e) = ctx.handle_function_call_closure_jit((&*closure).clone(), arity) {
        ctx.result = Some(Err(e));
        ctx.is_native = false;
    }
    SteelVal::Void
}

#[inline(never)]
pub(super) fn handle_multi_arity(
    is_multi_arity: bool,
    original_arity: usize,
    payload_size: usize,
    ctx: &mut VmCore<'_>,
    current_arity: &mut usize,
) -> Result<()> {
    if likely(!is_multi_arity) {
        if unlikely(original_arity != payload_size) {
            stop!(ArityMismatch => format!("function expected {} arguments, found {}", original_arity, payload_size); ctx.current_span());
        }
    } else {
        if payload_size < original_arity - 1 {
            stop!(ArityMismatch => format!("function expected at least {} arguments, found {}", original_arity - 1, payload_size); ctx.current_span());
        }

        // (define (test x . y))
        // (test 1 2 3 4 5)
        // in this case, arity = 2 and payload size = 5
        // pop off the last 4, collect into a list
        let amount_to_remove = 1 + payload_size - original_arity;

        let values = ctx
            .thread
            .stack
            .drain(ctx.thread.stack.len() - amount_to_remove..)
            .collect();

        let list = SteelVal::ListV(values);

        ctx.thread.stack.push(list);

        *current_arity = original_arity;
    }

    Ok(())
}

#[cross_platform_fn]
fn handle_pure_function(ctx: *mut VmCore, ip: usize, offset: usize) -> SteelVal {
    let ctx = unsafe { &mut *ctx };
    ctx.ip = ip;

    let (lambda, forward_index) = ctx.read_pure_function(offset);

    let constructed_lambda = match lambda {
        PureFunction::Interned(lambda) => lambda,
        PureFunction::New(closure_id, constructed_lambda) => {
            #[cfg(feature = "jit2")]
            let (constructed_lambda, background_job) =
                jit::jit_compile_lambda_deferred(ctx, constructed_lambda, None, None);

            let constructed_lambda = Gc::new(constructed_lambda);

            if let Some(job) = background_job {
                jit::submit_background_job(job, &constructed_lambda);
            }

            ctx.thread.function_interner.intern_pure_function(
                closure_id,
                Gc::clone(&constructed_lambda),
                &ctx.instructions,
            );

            constructed_lambda
        }
    };

    let res = SteelVal::Closure(constructed_lambda);

    ctx.ip = forward_index;

    res
}

#[cross_platform_fn]
fn handle_new_start_closure(ctx: *mut VmCore, ip: usize, offset: usize) -> SteelVal {
    let ctx = unsafe { &mut *ctx };
    ctx.ip = ip;

    if let Some(closure) = ctx.closure_of_known_function(offset) {
        return closure;
    }

    let (lambda, forward_index) = ctx.read_closure(offset);

    let constructed_lambda = match lambda {
        NewClosure::Instance(lambda) => lambda,
        NewClosure::New {
            closure_id,
            lambda: constructed_lambda,
            captures,
            spans,
        } => {
            // Put the spans into the interner
            ctx.thread.function_interner.spans.insert(closure_id, spans);

            #[cfg(feature = "jit2")]
            let mut constructed_lambda = if crate::config::config().jit
                && cfg!(not(all(target_os = "windows", target_arch = "aarch64")))
            {
                let (lambda, background_job) =
                    jit::jit_compile_lambda_deferred(ctx, constructed_lambda, None, None);
                // Interned by value, as in `VmCore::handle_new_start_closure`.
                if let Some(job) = background_job {
                    jit::submit_background_job_for_prototype(job, &lambda);
                }
                lambda
            } else {
                constructed_lambda
            };

            ctx.thread.function_interner.intern_closure(
                closure_id,
                constructed_lambda.clone(),
                &ctx.instructions,
            );

            constructed_lambda.set_captures(captures);

            constructed_lambda
        }
    };

    ctx.ip = forward_index;

    let closure = SteelVal::Closure(Gc::new(constructed_lambda));

    closure
}
