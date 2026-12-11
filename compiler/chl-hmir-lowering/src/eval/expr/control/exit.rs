use chl_hmir::{
    HMIRBodyContext,
    expr::HMIRExprID,
    ty::{HMIRTypeID, HMIRTypeKind, context::HMIRTypeContext},
};
use chl_log::{
    CHLResult,
    catalogue::{self, typecheck},
};
use chl_mir::MIRInstructionKind;
use chl_tokens::TokenRange;

use super::defer;
use crate::{
    emit,
    env::function::{
        FnContext, LocalLoweringContext,
        runtime::{Emission, Exit},
    },
    eval::{
        EvalResult,
        call::contract,
        coerce, deduce, eval_expected, eval_type,
        flow::{self, ComptimeStop, EvalExit, Evaluation},
        staged, types,
    },
    log::hmir_error,
    value::{self, HMIRValue},
};

pub(super) fn eval_return(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    value: Option<HMIRExprID>,
) -> EvalResult<Evaluation<HMIRValue>> {
    if deferred(context) {
        return Err(hmir_error(span, &typecheck::DEFER_JUMP, "return".into()).into());
    }
    let inline = match context.context() {
        FnContext::Runtime(runtime) => runtime.inline_target(body.id())
            .map(|depth| (Some(depth), runtime.scopes().control(depth).yield_type())),
        FnContext::Comptime(frame) => frame.inline_result(body.id()).map(|ty| (None, Some(ty))),
    };
    if let Some((depth, expected)) = inline {
        let value = match value {
            Some(value) => eval_expected(context, body, value, expected)?.complete(context, body, expected)?,
            None => value::unit(context.env()),
        };
        let value = match expected {
            Some(ty) => coerce::implicit::standard(context, value, ty, span)?,
            None => value,
        };
        return match depth {
            Some(depth) => yield_value(context, depth, value, span),
            None => Err(EvalExit::Stop(ComptimeStop::Return { value, span: span.clone() }.into())),
        };
    }
    check_jump(context, 0, span, "return")?;
    if context.is_unevaluated() {
        if let Some(value) = value {
            if context.runtime().checking_splices()
                && let Some(ty) = context.return_type()
            {
                let value =
                    eval_return_operand(context, body, value)?.complete(context, body, Some(ty))?;
                coerce::implicit::standard(context, value, ty, span)?;
            } else if context.expectations().requires_constexpr() {
                eval_return_operand(context, body, value)?;
            }
        }
        return flow::diverged();
    }
    let value = value.map(|value| eval_return_operand(context, body, value)).transpose()?;
    return_value(context, body, value, true, span)
}

pub(crate) fn eval_return_operand(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    value: HMIRExprID,
) -> EvalResult<Evaluation<HMIRValue>> {
    if let FnContext::Comptime(frame) = context.context()
        && let Some(reserved) = frame.aggregate_result
        && let Some(aggregate) = types::aggregate(body, value)
    {
        let ty = types::define_aggregate(context, body, aggregate, Some(reserved))?;
        return deduce::type_result(context, ty, body.expr(value).span());
    }
    eval_expected(context, body, value, context.return_type())
}

pub(super) fn eval_yield(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    value: Option<HMIRExprID>,
) -> EvalResult<Evaluation<HMIRValue>> {
    let target = match context.context() {
        FnContext::Runtime(runtime) => runtime
            .yield_target(body.id())
            .map(|scope| runtime.scopes().control(scope).yield_type()),
        FnContext::Comptime(comptime) => comptime.yield_target(),
    };
    let Some(expected) = target else {
        staged::record_escape(context, 0, "yield", span);
        return untargeted(context, span, "yield", "a yielding expression");
    };
    let value = match value {
        Some(value) => match eval_expected(context, body, value, expected)?
            .try_complete(context, body, expected)?
        {
            Evaluation::Incomplete(pending) => Evaluation::Incomplete(pending.yielding()),
            value => value,
        },
        None => Evaluation::Ready(value::unit(context.env())),
    };
    let (span, origin) = (span.clone(), body.id());
    value.and_then(context, body, move |context, _, value| {
        let value = coerce::promotion::std_rvalue(context, value, &span)?;
        if !context.is_runtime() {
            return Err(EvalExit::Stop(ComptimeStop::Yield(value).into()));
        }
        let depth = context
            .runtime()
            .yield_target(origin)
            .expect("yield has a target");
        staged::record_escape(context, depth, "yield", &span);
        yield_value(context, depth, value, &span)
    })
}

fn yield_value(
    context: &mut LocalLoweringContext,
    depth: usize,
    value: HMIRValue,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    defer::leave(context, depth + 1, span)?;
    let runtime = context.runtime_mut();
    runtime.yield_value(depth, value);
    if !runtime.checking_splices() {
        runtime.set_emission(Emission::Suppressed);
    }
    flow::diverged()
}

pub(super) fn eval_loop_exit(
    context: &mut LocalLoweringContext,
    span: &TokenRange,
    stop: ComptimeStop,
) -> EvalResult<Evaluation<HMIRValue>> {
    if !context.is_runtime() {
        return Err(EvalExit::Stop(stop.into()));
    }
    let breaks = matches!(stop, ComptimeStop::Break);
    let exit = context.runtime().target(|scope| match breaks {
        true => scope.exit().map(Exit::break_block),
        false => scope.exit().and_then(Exit::continue_block),
    });
    let jump = if breaks { "break" } else { "continue" };
    let Some((depth, target)) = exit else {
        staged::record_escape(context, 0, jump, span);
        return match breaks {
            true => untargeted(context, span, "break", "a loop or switch"),
            false => untargeted(context, span, "continue", "a loop"),
        };
    };
    check_jump(context, depth, span, jump)?;
    if context.is_unevaluated() {
        return flow::diverged();
    }
    defer::leave(context, depth, span)?;
    emit::runtime::flow::jump(context, target, span);
    flow::diverged()
}

pub(super) fn check_jump(
    context: &mut LocalLoweringContext,
    depth: usize,
    span: &TokenRange,
    jump: &'static str,
) -> CHLResult<()> {
    match context.context() {
        FnContext::Runtime(_) => {
            staged::record_escape(context, depth, jump, span);
            Ok(())
        }
        FnContext::Comptime(comptime) if comptime.quoting() => {
            Err(hmir_error(span, &catalogue::mir::COMPTIME_CONTROL_ESCAPE, ()))
        }
        _ => Ok(()),
    }
}

fn deferred(context: &LocalLoweringContext) -> bool {
    matches!(context.context(), FnContext::Runtime(runtime) if runtime.deferred())
}

// A dry run has no targets to leave to, so an exit only marks its code as diverging
fn untargeted(
    context: &LocalLoweringContext,
    span: &TokenRange,
    jump: &str,
    required: &str,
) -> EvalResult<Evaluation<HMIRValue>> {
    if context.is_unevaluated() {
        return flow::diverged();
    }
    if deferred(context) {
        return Err(hmir_error(span, &typecheck::DEFER_JUMP, jump.into()).into());
    }
    Err(hmir_error(
        span,
        &typecheck::REQUIRED_CONTEXT,
        (format!("'{jump}'"), required.into()),
    )
    .into())
}

fn return_type(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRTypeID>> {
    if let Some(ty) = context.return_type() {
        return Ok(Evaluation::Ready(ty));
    }
    let Some(signature) = context.signature() else {
        return Err(hmir_error(span, &catalogue::mir::COMPTIME_CONTROL_ESCAPE, ()).into());
    };
    eval_type(context, body, *signature.return_type())
}

// Always stops evaluation: a runtime return diverges, and a comptime return carries its value to the caller
pub(crate) fn return_value(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    value: Option<Evaluation<HMIRValue>>,
    explicit: bool,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    let ty = return_type(context, body, span)?.ready()?;
    if matches!(context.env().resolve_kind(ty), HMIRTypeKind::Unreachable) {
        return Err(hmir_error(span, &typecheck::NORETURN_RETURN, ()).into());
    }
    let value = match (value, context.env().is_void(ty)) {
        (Some(_), true) if explicit => {
            return Err(hmir_error(span, &typecheck::VOID_RETURN_VALUE, ()).into());
        }
        (Some(Evaluation::Ready(value)), true) if context.env().is_void(value.ty()) => None,
        (Some(_), true) => return Err(hmir_error(span, &typecheck::VOID_RETURN_VALUE, ()).into()),
        (None, true) => None,
        (None, false) => return Err(hmir_error(span, &typecheck::MISSING_RETURN_VALUE, ()).into()),
        (Some(value), false) => {
            let value = value.complete(context, body, Some(ty))?;
            Some(coerce::implicit::standard(context, value, ty, span)?)
        }
    };

    if !context.is_runtime() {
        let value = value.unwrap_or_else(|| value::unit(context.env()).with_ty(ty));
        return Err(EvalExit::Stop(ComptimeStop::Return { value, span: span.clone() }.into()));
    }
    contract::exit(context, value.as_ref(), span)?;
    defer::leave(context, 0, span)?;
    let value = value
        .map(|value| emit::runtime::value(context, &value, span))
        .transpose()?;
    context
        .runtime_mut()
        .emit(MIRInstructionKind::Return { value }, span.clone());
    flow::diverged()
}

pub(crate) fn fallthrough(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    is_main: bool,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    let ty = return_type(context, body, span)?.ready()?;
    match context.env().resolve_kind(ty) {
        HMIRTypeKind::Void => return_value(context, body, None, false, span),
        HMIRTypeKind::Int(_) if is_main => {
            let zero = value::int(context.env(), 0, ty);
            return_value(context, body, Some(Evaluation::Ready(zero)), false, span)
        }
        kind if !matches!(kind, HMIRTypeKind::Unreachable)
            && context.env().settings().require_explicit_return()
            && context.runtime().builder().current_block_reachable() =>
        {
            let name = context
                .runtime()
                .builder()
                .prototype()
                .display_name()
                .to_string();
            Err(hmir_error(span, &catalogue::mir::FUNCTION_RETURN, name).into())
        }
        _ => {
            context
                .runtime_mut()
                .emit(MIRInstructionKind::Unreachable, span.clone());
            flow::diverged()
        }
    }
}
