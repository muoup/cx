use chl_hmir::{
    HMIRBodyContext, HMIRInternalOp, HMIRVAOp,
    expr::HMIRExprID,
    ty::{HMIRTypeID, HMIRTypeKind, PointerKind, context::HMIRTypeContext, intrinsic::HMIRIntWidth},
};
use chl_log::{CHLResult, catalogue::typecheck};
use chl_tokens::TokenRange;

use crate::{
    emit::{
        self,
        op::{InternalOp, VAOp},
    },
    env::{HMIREnvironment, function::LocalLoweringContext},
    eval::{
        EvalResult, coerce, eval, eval_type,
        expr::name,
        flow::{self, Evaluation},
        types::{self, alike},
    },
    log::hmir_error,
    value::HMIRValue,
};

pub(crate) fn eval_internal(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    op: &HMIRInternalOp,
) -> EvalResult<Evaluation<HMIRValue>> {
    let path = op.path();
    let (emit_op, result) = match op {
        HMIRInternalOp::Assert { condition, message } => {
            let condition = eval_condition(context, body, *condition, path, span)?.ready()?;
            let unit = types::unit(context.env_mut());
            (
                InternalOp::Assert {
                    condition,
                    message: message.clone(),
                },
                unit,
            )
        }
        HMIRInternalOp::Assume(condition) => {
            let condition = eval_condition(context, body, *condition, path, span)?.ready()?;
            let unit = types::unit(context.env_mut());
            (InternalOp::Assume { condition }, unit)
        }
        HMIRInternalOp::Trap => {
            let unreachable = types::realize(context.env_mut(), HMIRTypeKind::Unreachable, span);
            (InternalOp::Trap, unreachable)
        }
    };

    if context.is_unevaluated() {
        return match context.env().resolve_kind(result) {
            HMIRTypeKind::Unreachable => flow::diverged(),
            _ => Ok(Evaluation::Ready(HMIRValue::new(
                result,
                emit::runtime::register(context, result, span)?,
            ))),
        };
    }

    let value = emit::intrinsics::internal(context, &emit_op, result, span)?;
    match context.env().resolve_kind(result) {
        HMIRTypeKind::Unreachable => flow::diverged(),
        _ => Ok(Evaluation::Ready(value)),
    }
}

pub(crate) fn eval_va(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    op: &HMIRVAOp,
) -> EvalResult<Evaluation<HMIRValue>> {
    let op = match op {
        HMIRVAOp::Start { list, last } => {
            let list = va_list(context, body, *list)?.ready()?;
            let last = eval(context, body, *last)?.ready()?;
            let last = coerce::promotion::std_rvalue(context, last, span)?;
            VAOp::Start { list, last }
        }
        HMIRVAOp::End { list } => VAOp::End {
            list: va_list(context, body, *list)?.ready()?,
        },
        HMIRVAOp::Arg { list, ty } => VAOp::Arg {
            list: va_list(context, body, *list)?.ready()?,
            ty: eval_type(context, body, *ty)?.ready()?,
        },
    };
    let result = match &op {
        VAOp::Arg { ty, .. } => *ty,
        VAOp::Start { .. } | VAOp::End { .. } => types::unit(context.env_mut()),
    };
    Ok(Evaluation::Ready(emit::intrinsics::va(
        context, &op, result, span,
    )?))
}

fn eval_condition(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    expr: HMIRExprID,
    path: &str,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    let value = eval(context, body, expr)?.ready()?;
    let value = coerce::promotion::operand(context, value, span)?;
    require_bool(context.env(), value.ty(), path, span)?;
    Ok(Evaluation::Ready(value))
}

fn require_bool(
    env: &HMIREnvironment,
    ty: HMIRTypeID,
    path: &str,
    span: &TokenRange,
) -> CHLResult<()> {
    if env.is_int(ty) && types::int_type(env, ty).width() == HMIRIntWidth::I1 {
        return Ok(());
    }
    let subject = format!("'{}' operand of '@{path}'", types::name(env, ty));
    Err(hmir_error(
        span,
        &typecheck::UNEXPECTED_KIND,
        (subject, "a bool".into()),
    ))
}

fn va_list(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    list: HMIRExprID,
) -> EvalResult<Evaluation<HMIRValue>> {
    let span = body.expr(list).span();
    let value = eval(context, body, list)?.ready()?;
    let expected = name::intrinsic_type(context, "__builtin_va_list", span)
        .expect("va_list is an intrinsic type");
    let actual = context.env().reference_inner(value.ty());
    if !actual.is_some_and(|actual| alike(context.env(), actual, expected, false)) {
        let mismatch = (
            "va_list expression".into(),
            types::name(context.env(), expected),
            types::name(context.env(), value.ty()),
        );
        return Err(hmir_error(span, &typecheck::TYPE_MISMATCH, mismatch).into());
    }
    let ty = types::pointer(context.env_mut(), expected, PointerKind::Standard, span);
    Ok(Evaluation::Ready(value.with_ty(ty)))
}
