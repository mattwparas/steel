//! A transformer's questions to the compiler (`expand-import`, `module->exports`, ...).
//!
//! The transformer waits for the answer where it asked, as in Racket. `#%spec-answer`
//! (`stdlib.scm`) escapes to the kernel with a continuation that resumes it, without leaving
//! its dynamic extent, so its parameters and handlers are still in effect when it goes on.
//! The kernel hands the request up to the expander that called the macro (a `Suspension`),
//! which answers it with what it's expanding with: nested specs are expanded by that same
//! expander, and what needs modules goes to its `SpecAnswerer`.

use crate::compiler::session::{ACCEPTING, SUSPENDABLE, SUSPENDED, TRANSFORMER_HOST};
use crate::parser::ast::ExprKind;
use crate::parser::kernel::Kernel;
use crate::rvals::{Result, SteelVal};

#[derive(Clone)]
pub(crate) enum SpecRequest {
    Import(SteelVal),
    Export(SteelVal),
    Exports(SteelVal),
    Eval(SteelVal),
}

/// What an expander needs answered by whoever compiles the module
pub(crate) trait SpecAnswerer {
    /// The import records of these expanded specs and their modules, as `expand-import` gives
    /// them
    fn imports(&mut self, kernel: &mut Kernel, specs: &[ExprKind]) -> Result<SteelVal>;
    /// `module->exports` of a module spec
    fn exports(&mut self, kernel: &mut Kernel, spec: &ExprKind) -> Result<SteelVal>;
    /// The value of phase 1 code
    fn eval(&mut self, kernel: &mut Kernel, expr: ExprKind) -> Result<SteelVal>;

    /// The error for a spec asked about that expanded to something other than require specs
    fn not_a_spec(&mut self, spec: &ExprKind) -> crate::rerrs::SteelErr {
        crate::rerrs::SteelErr::new(
            crate::rerrs::ErrorKind::BadSyntax,
            crate::compiler::modules::not_a_require_spec(spec),
        )
        .with_span(crate::parser::span_visitor::get_span(spec))
    }
}

// `#%spec-check`: takes a transformer's request, before `#%spec-answer` waits for its answer
#[steel_derive::context(name = "#%spec-check", arity = Exact(2))]
pub(crate) fn spec_check(
    ctx: &mut crate::steel_vm::vm::VmCore,
    args: &[SteelVal],
) -> Option<Result<SteelVal>> {
    Some(check(ctx, args[0].clone(), args[1].clone()))
}

fn check(ctx: &crate::steel_vm::vm::VmCore, kind: SteelVal, value: SteelVal) -> Result<SteelVal> {
    let kind = match &kind {
        SteelVal::SymbolV(s) => s.to_string(),
        _ => stop!(TypeMismatch => "#%spec-answer expects a symbol, found: {}", kind),
    };
    let (request, name) = match kind.as_str() {
        "import" => (SpecRequest::Import(value), "expand-import"),
        "export" => (SpecRequest::Export(value), "expand-export"),
        "exports" => (SpecRequest::Exports(value), "module->exports"),
        "eval" => (SpecRequest::Eval(value), "#%spec-answer"),
        _ => stop!(BadSyntax => "#%spec-answer: unknown request: {}", kind),
    };
    if !SUSPENDABLE.get() {
        stop!(Generic => "{}: only available while a require or provide spec expands", name)
    }
    // Waiting leaves through the native code in between, and nothing could go back into it
    if let Some(host) = TRANSFORMER_HOST.with(|x| x.borrow().clone()) {
        if let Some(caller) = ctx.native_call_since(&host) {
            stop!(Generic => "{}: can't wait for the compiler's answer inside a function called by {}; ask outside of it", name, caller)
        }
    }
    SUSPENDED.with(|x| *x.borrow_mut() = Some(request));
    Ok(SteelVal::Void)
}

/// What a transformer that just returned to the kernel asked, if it's waiting
pub(crate) fn take_suspended() -> Option<SpecRequest> {
    SUSPENDED.with(|x| x.borrow_mut().take())
}

/// Sets whether a procedural macro expanded now can wait for an answer, until dropped
pub(crate) struct Accepting(bool);

pub(crate) fn accepting(accept: bool) -> Accepting {
    Accepting(ACCEPTING.replace(accept))
}

impl Drop for Accepting {
    fn drop(&mut self) {
        ACCEPTING.set(self.0);
    }
}

/// Whether the transformer about to run can wait for an answer. Only the first transformer
/// an accepting expander calls can, not ones it calls in turn.
pub(crate) fn take_accepting() -> bool {
    ACCEPTING.replace(false)
}

// `#%transformer-host`
pub(crate) fn host() -> Result<SteelVal> {
    match TRANSFORMER_HOST.with(|x| x.borrow().clone()) {
        Some(host) => Ok(host),
        None => stop!(Generic => "#%spec-answer: no transformer is running"),
    }
}

// `#%set-transformer-host!`. Only while a transformer that can ask runs: the host is put
// back as it was when it ends, so nothing is left for another run or engine on this thread.
pub(crate) fn set_host(host: SteelVal) -> Result<SteelVal> {
    if !SUSPENDABLE.get() {
        stop!(Generic => "#%set-transformer-host!: only available while a require or provide spec expands")
    }
    TRANSFORMER_HOST.with(|x| *x.borrow_mut() = Some(host));
    Ok(SteelVal::Void)
}

/// Sets whether the transformer running can ask, until dropped. What it escapes to is put back
/// as it was too.
pub(crate) struct Suspendable(bool, Option<SteelVal>);

pub(crate) fn suspendable(can: bool) -> Suspendable {
    // The transformer sets its own host, an outer one isn't for it
    Suspendable(
        SUSPENDABLE.replace(can),
        TRANSFORMER_HOST.with(|x| x.borrow_mut().take()),
    )
}

impl Drop for Suspendable {
    fn drop(&mut self) {
        SUSPENDABLE.set(self.0);
        TRANSFORMER_HOST.with(|x| *x.borrow_mut() = self.1.take());
    }
}

/// Runs `f` with the kernel moved into a slot it can put where a module builder expects it,
/// for an answer that compiles modules while an expander holds the kernel. `f` gives the
/// kernel back in the slot.
pub(crate) fn lend_kernel<R>(kernel: &mut Kernel, f: impl FnOnce(&mut Option<Kernel>) -> R) -> R {
    // The kernel's place is empty while `f` runs. Whatever way `f` ends, a kernel goes
    // back in it: the one in the slot, or if a panic dropped that, a fresh one with the
    // same capabilities. The panic goes on to the host, which can catch it.
    struct GiveBack<'a> {
        kernel: *mut Kernel,
        slot: &'a mut Option<Kernel>,
        capabilities: crate::steel_vm::engine::Capabilities,
    }
    impl Drop for GiveBack<'_> {
        fn drop(&mut self) {
            let back = self
                .slot
                .take()
                .unwrap_or_else(|| Kernel::with_capabilities(self.capabilities));
            // SAFETY: the place was read out below and nothing has used it since
            unsafe { core::ptr::write(self.kernel, back) };
        }
    }
    let capabilities = kernel.capabilities;
    // SAFETY: `kernel` isn't used until `GiveBack` writes a kernel back in it
    let mut slot = Some(unsafe { core::ptr::read(kernel) });
    let give_back = GiveBack {
        kernel,
        slot: &mut slot,
        capabilities,
    };
    let result = f(give_back.slot);
    drop(give_back);
    result
}

/// A failed answer, as `#%spec-answer` raises it in the transformer
pub(crate) fn resume_value(answer: Result<SteelVal>) -> Result<SteelVal> {
    use crate::rvals::IntoSteelVal;
    let (ok, value) = match answer {
        Ok(value) => (true, value),
        Err(e) => (false, e.into_steelval()?),
    };
    Ok(SteelVal::ListV(
        vec![SteelVal::BoolV(ok), value].into_iter().collect(),
    ))
}
