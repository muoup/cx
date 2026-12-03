use chl_hmir::{
    HMIRBodyContext, HMIRContract, HMIRFnSignature, HMIRFunctionStage,
    expr::{HMIRExprID, HMIRExprKind},
    ty::{HMIRTypeID, HMIRTypeKind, context::HMIRTypeContext},
    unit::function::HMIRFnParam,
};
use chl_log::{CHLResult, catalogue::typecheck};
use chl_mir::MIRFunctionID;
use chl_tokens::TokenRange;

use super::{Shape, lift, shape, signature as staged_signature};
use crate::{
    env::{HMIREnvironment, function::LocalLoweringContext, generation::Generation},
    eval::{
        EvalResult, comptime,
        deduce::Incomplete,
        eval_type,
        flow::Evaluation,
        types,
    },
    log::hmir_error,
    lower,
    value::{
        HMIRValue,
        immediate::{HMIRImmValue, HMIRImmediate},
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
    code: &HMIRImmediate,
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
            code: code.clone(),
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
    let params = signature
        .params()
        .iter()
        .map(|param| {
            let ty = types::qualify::unqualified(context, *param.ty(), span);
            lift(context.env_mut(), ty, span)
        })
        .collect();
    let target = staged_signature(context, params, *signature.return_type(), span);
    let code = comptime::freeze(context, body, value_expr, Some(target))?
        .complete(context, body, Some(target))?;
    finish(context, signature, code, span)
}

fn finish(
    context: &mut LocalLoweringContext,
    signature: HMIRFnSignature<HMIRTypeID>,
    code: HMIRValue,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    let code = comptime::independent(context, code, "'@reify'", span)?;
    let callable = types::callable(context.env_mut(), signature, span);
    let ty = context.env().referent(callable);
    Ok(Evaluation::Ready(HMIRValue::new(
        callable,
        HMIRImmValue::Reify {
            ty,
            code: Box::new(code),
        },
    )))
}

fn runtime_signature(
    env: &HMIREnvironment,
    ty: HMIRTypeID,
    unwrap_indirection: bool,
    span: &TokenRange,
) -> CHLResult<HMIRFnSignature<HMIRTypeID>> {
    let candidate = if unwrap_indirection {
        let referent = env.referent(ty);
        match env.resolve_kind(referent) {
            HMIRTypeKind::PointerTo { inner, .. } => *inner,
            _ => referent,
        }
    } else {
        ty
    };
    let HMIRTypeKind::Function { signature, .. } = env.resolve_kind(candidate) else {
        return Err(hmir_error(
            span,
            &typecheck::TYPE_REQUIREMENT,
            ("@reify".into(), "a function type".into(), Some(types::name(env, ty))),
        ));
    };
    if !types::runtime_function(env, candidate) {
        return Err(hmir_error(
            span,
            &typecheck::TYPE_REQUIREMENT,
            (
                "@reify".into(),
                "a runtime function type".into(),
                Some(types::name(env, candidate)),
            ),
        ));
    }
    if signature.is_variadic() {
        return Err(hmir_error(
            span,
            &typecheck::TYPE_REQUIREMENT,
            (
                "@reify".into(),
                "a non-variadic function type".into(),
                Some(types::name(env, candidate)),
            ),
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
        return Err(hmir_error(
            span,
            &typecheck::TYPE_REQUIREMENT,
            (
                "@reify".into(),
                "a staged expression".into(),
                Some(types::name(env, code.ty())),
            ),
        ));
    };
    let mut runtime_params = Vec::with_capacity(params.len());
    for param in params {
        let HMIRTypeKind::Staged(inner) = env.resolve_kind(param) else {
            return Err(hmir_error(
                span,
                &typecheck::TYPE_REQUIREMENT,
                (
                    "@reify".into(),
                    "a staged parameter type".into(),
                    Some(types::name(env, param)),
                ),
            ));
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
