use chl_hmir::{
    HMIRBodyContext, HMIRContract, HMIRFnSignature, HMIRFunctionStage,
    expr::{HMIRExprID, HMIRExprKind},
    ty::{Contextuality, HMIRTypeID, HMIRTypeKind, context::HMIRTypeContext},
    unit::function::HMIRFnParam,
};
use chl_log::{CHLResult, catalogue::typecheck, error::CHLError};
use chl_mir::MIRFunctionID;
use chl_tokens::TokenRange;

use super::{Shape, code_type, function_signature, lift, shape};
use crate::{
    env::{
        HMIREnvironment,
        function::{ComptimeContext, FnContext, LocalLoweringContext},
        generation::Generation,
    },
    eval::{EvalResult, coerce, comptime, deduce::Incomplete, eval_type, flow::Evaluation, types},
    log::hmir_error,
    lower,
    value::{
        HMIRValue,
        immediate::{HMIRImmValue, HMIRImmediate, ReifyBody},
        staged::Quote,
    },
};

pub(crate) fn eval_reify(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    sig_expr: HMIRExprID,
    value_expr: HMIRExprID,
) -> EvalResult<Evaluation<HMIRValue>> {
    let sig_span = body.expr(sig_expr).span().clone();
    if matches!(body.expr(sig_expr).kind(), HMIRExprKind::Hole(_)) {
        let span = span.clone();
        let pending =
            Incomplete::synthesizing(context, &span.clone(), move |context, body, expected| {
                match expected {
                    Some(expected) => {
                        let signature =
                            runtime_signature(context.env(), expected, true, &sig_span)?;
                        build(context, body, signature, value_expr, &span)
                    }
                    None => {
                        let code = comptime::freeze(context, body, value_expr, None)?
                            .complete(context, body, None)?;
                        let signature = synthesize(context, &code, &sig_span)?;
                        finish(context, signature, code, &span)
                    }
                }
            });
        return Ok(Evaluation::Incomplete(pending));
    }

    let ty = eval_type(context, body, sig_expr)?.complete(context, body, None)?;
    let signature = runtime_signature(context.env(), ty, false, &sig_span)?;
    build(context, body, signature, value_expr, span)
}

pub(crate) fn function(
    env: &mut HMIREnvironment,
    ty: HMIRTypeID,
    body: &ReifyBody,
    span: &TokenRange,
) -> CHLResult<MIRFunctionID> {
    let HMIRTypeKind::Function { signature, .. } = env.resolve_kind(ty) else {
        unreachable!("reify type is a function type");
    };
    let signature = signature.clone();
    lower::declare(
        env,
        Generation::Reify {
            ty,
            body: body.clone(),
        },
        &signature,
        span,
    )
}

fn build(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    signature: HMIRFnSignature<HMIRTypeID>,
    value_expr: HMIRExprID,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    let params: Vec<_> = signature
        .params()
        .iter()
        .map(|param| {
            let ty = types::qualify::unqualified(context, *param.ty(), span);
            lift(context.env_mut(), ty, span)
        })
        .collect::<CHLResult<Vec<_>>>()?;
    let result = code_type(
        context.env_mut(),
        *signature.return_type(),
        if params.is_empty() {
            Contextuality::Independent
        } else {
            Contextuality::Contextual
        },
        span,
    )?;
    let target = function_signature(context, HMIRFunctionStage::Comptime, params, result, span);
    let code = comptime::freeze(context, body, value_expr, Some(target))?.complete(
        context,
        body,
        Some(target),
    )?;
    finish(context, signature, code, span)
}

fn finish(
    context: &mut LocalLoweringContext,
    signature: HMIRFnSignature<HMIRTypeID>,
    code: HMIRValue,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    let code = comptime::independent(context, code, "'@reify'", span)?;
    Ok(Evaluation::Ready(make(
        context,
        signature,
        ReifyBody::Code(Box::new(code)),
        span,
    )))
}

pub(super) fn closure(
    context: &mut LocalLoweringContext,
    params: Vec<HMIRTypeID>,
    result: HMIRTypeID,
    quote: Quote,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    let signature = HMIRFnSignature::new(
        HMIRFunctionStage::Runtime,
        params
            .into_iter()
            .map(|ty| HMIRFnParam::new(false, ty))
            .collect(),
        result,
        false,
        HMIRContract::default(),
    );
    let ty = types::callable(context.env_mut(), signature.clone(), span);
    let code = comptime::independent(
        context,
        HMIRValue::new(ty, quote.into_kind(context.env())),
        "an ordinary closure",
        span,
    )?;
    let HMIRImmValue::Quote(quote) = code.into_value() else {
        unreachable!("a closure immediate holds a quote");
    };
    Ok(Evaluation::Ready(make(
        context,
        signature,
        ReifyBody::Closure(quote),
        span,
    )))
}

fn make(
    context: &mut LocalLoweringContext,
    signature: HMIRFnSignature<HMIRTypeID>,
    body: ReifyBody,
    span: &TokenRange,
) -> HMIRValue {
    let callable = types::callable(context.env_mut(), signature, span);
    let ty = context.env().referent(callable);
    HMIRValue::new(callable, HMIRImmValue::Reify { ty, body })
}

fn requirement(
    env: &HMIREnvironment,
    expected: &str,
    ty: HMIRTypeID,
    span: &TokenRange,
) -> CHLError {
    hmir_error(
        span,
        &typecheck::TYPE_REQUIREMENT,
        ("@reify".into(), expected.into(), Some(types::name(env, ty))),
    )
}

fn runtime_signature(
    env: &HMIREnvironment,
    ty: HMIRTypeID,
    unwrap_indirection: bool,
    span: &TokenRange,
) -> CHLResult<HMIRFnSignature<HMIRTypeID>> {
    let candidate = if unwrap_indirection {
        let referent = env.referent(ty);
        env.pointer_inner(referent).unwrap_or(referent)
    } else {
        ty
    };
    let HMIRTypeKind::Function { signature, .. } = env.resolve_kind(candidate) else {
        return Err(requirement(env, "a function type", ty, span));
    };
    if !types::runtime_function(env, candidate) {
        return Err(requirement(env, "a runtime function type", candidate, span));
    }
    if signature.is_variadic() {
        return Err(requirement(
            env,
            "a non-variadic function type",
            candidate,
            span,
        ));
    }
    Ok(signature.clone())
}

fn synthesize(
    context: &mut LocalLoweringContext,
    code: &HMIRValue,
    span: &TokenRange,
) -> CHLResult<HMIRFnSignature<HMIRTypeID>> {
    let env = context.env();
    let Some(Shape { params, result }) = shape(env, code.ty()) else {
        return Err(requirement(env, "a staged expression", code.ty(), span));
    };
    let mut runtime_params = Vec::with_capacity(params.len());
    for param in params {
        let HMIRTypeKind::Staged(inner, _) = env.resolve_kind(param) else {
            return Err(requirement(env, "a staged parameter type", param, span));
        };
        types::require_runtime(env, *inner, span)?;
        runtime_params.push(HMIRFnParam::new(false, *inner));
    }
    types::require_runtime(env, result, span)?;
    Ok(HMIRFnSignature::new(
        HMIRFunctionStage::Runtime,
        runtime_params,
        result,
        false,
        HMIRContract::default(),
    ))
}

pub(crate) fn call_closure(
    context: &mut LocalLoweringContext,
    quote: &Quote<HMIRImmediate>,
    args: &[HMIRValue],
    result: HMIRTypeID,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    let evaluation = context.evaluation();
    let mut child = context
        .child(
            None,
            FnContext::Comptime(ComptimeContext::new()),
            Some(evaluation),
        )
        .with_return_type(result);
    let mut bound = Vec::with_capacity(args.len());
    for arg in args {
        bound.push(if child.env().is_reference(arg.ty()) {
            arg.clone()
        } else {
            coerce::temporary(&mut child, arg, span)?
        });
    }
    super::quote::expand(&mut child, quote, &bound, Some(result), true)
}
