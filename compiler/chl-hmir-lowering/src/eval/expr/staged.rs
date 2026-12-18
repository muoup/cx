mod captures;
mod escape;
mod quote;
mod reify;

pub(crate) use captures::references;
pub(crate) use escape::{materialize, record as record_escape};
pub(crate) use quote::{
    closure, declared, eval_quote, expand as expand_quote, ordinary, quote_mode, synthesize,
};
pub(crate) use reify::{call_closure, eval_reify, function as reify_function};

use chl_hmir::{
    HMIRBodyContext, HMIRContract, HMIRFnSignature, HMIRFunctionStage, HMIROp, HMIRStageOp,
    expr::{HMIRExprID, HMIRExprKind},
    ty::{Contextuality, HMIRTypeID, HMIRTypeKind, context::HMIRTypeContext},
    unit::function::HMIRFnParam,
};
use chl_log::{
    CHLResult,
    catalogue::{mir, typecheck},
    error::CHLError,
};
use chl_mir::expr::instruction::MIRInvalidationKind;
use chl_tokens::TokenRange;

use crate::{
    emit,
    env::{HMIREnvironment, function::LocalLoweringContext},
    eval::{
        EvalResult, call::lifted, coerce, comptime, deduce, eval_expected,
        flow::{EvalExit, Evaluation},
        types,
    },
    log::hmir_error,
    value::{self, HMIRApplication, HMIRValue, HMIRValueKind, immediate::HMIRImmValue},
};

// The parameters and result carried by a staged type, '^T' or a comptime function to code
struct Shape {
    params: Vec<HMIRTypeID>,
    result: HMIRTypeID,
}

fn shape(env: &HMIREnvironment, ty: HMIRTypeID) -> Option<Shape> {
    let carried = |ty: HMIRTypeID| match env.resolve_kind(ty) {
        HMIRTypeKind::Staged(inner, _) => Some(*inner),
        _ => None,
    };
    let HMIRTypeKind::Function { signature, .. } = env.resolve_kind(ty) else {
        return Some(Shape {
            params: Vec::new(),
            result: carried(ty)?,
        });
    };
    if signature.stage() != HMIRFunctionStage::Comptime || signature.is_variadic() {
        return None;
    }
    Some(Shape {
        params: signature.params().iter().map(|param| *param.ty()).collect(),
        result: carried(*signature.return_type())?,
    })
}

// There is no stage above comptime, so staging staged code leaves it as it is
pub(crate) fn lift(env: &mut HMIREnvironment, inner: HMIRTypeID, span: &TokenRange) -> CHLResult<HMIRTypeID> {
    code_type(env, inner, Contextuality::Contextual, span)
}

pub(crate) fn code_type(
    env: &mut HMIREnvironment,
    inner: HMIRTypeID,
    mode: Contextuality,
    span: &TokenRange,
) -> CHLResult<HMIRTypeID> {
    if shape(env, inner).is_some() {
        return Ok(inner);
    }
    if mode == Contextuality::Contextual
        && types::comptime_only(env, inner)
        && !types::runtime_function(env, inner)
    {
        return Err(hmir_error(
            span,
            &typecheck::CONTEXTUAL_CODE,
            types::name(env, inner),
        ));
    }
    Ok(types::realize(env, HMIRTypeKind::Staged(inner, mode), span))
}

pub(crate) fn specialize(
    env: &mut HMIREnvironment,
    value: HMIRValue,
    mode: Contextuality,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    if mode == Contextuality::Polymorphic {
        return Ok(value);
    }
    let ty = types::instantiate(env, value.ty(), mode, span)?;
    let origin = value.origin().cloned();
    let escape = value.allows_escape();
    let kind = match value.take_kind() {
        HMIRValueKind::Quote(quote) => {
            let quote = quote
                .get()
                .map_captures(|capture| specialize(env, capture.clone(), mode, span))?;
            quote.into_kind(env)
        }
        HMIRValueKind::Application(application) => {
            let application = application.try_map(|arg| specialize(env, arg, mode, span))?;
            value::application(env, ty, application).take_kind()
        }
        kind => kind,
    };
    Ok(HMIRValue::new(ty, kind)
        .with_origin(origin)
        .with_escape(escape))
}

pub(crate) fn unlift(env: &HMIREnvironment, ty: HMIRTypeID) -> HMIRTypeID {
    match env.resolve_kind(ty) {
        HMIRTypeKind::Staged(inner, _) => *inner,
        _ => ty,
    }
}

fn function_signature(
    context: &mut LocalLoweringContext,
    stage: HMIRFunctionStage,
    params: Vec<HMIRTypeID>,
    result: HMIRTypeID,
    span: &TokenRange,
) -> HMIRTypeID {
    if params.is_empty() {
        return result;
    }
    let params = params
        .into_iter()
        .map(|param| HMIRFnParam::new(false, param))
        .collect();
    let signature = HMIRFnSignature::new(stage, params, result, false, HMIRContract::default());
    types::realize(
        context.env_mut(),
        HMIRTypeKind::Function {
            signature,
            decays: false,
        },
        span,
    )
}

pub(crate) fn is_code(context: &LocalLoweringContext, ty: HMIRTypeID) -> bool {
    shape(context.env(), context.env().referent(ty)).is_some()
}

pub(crate) fn direct_emit(span: &TokenRange) -> CHLError {
    hmir_error(span, &typecheck::DIRECT_EMIT, ()).with_note(
        "pass the quote to a staged parameter, or remove 'emit' to evaluate the expression here",
        None,
    )
}

pub(crate) fn eta_result(
    env: &HMIREnvironment,
    source: &HMIRFnSignature<HMIRTypeID>,
    arity: usize,
) -> Option<HMIRTypeID> {
    let result = *source.return_type();
    (source.stage() == HMIRFunctionStage::Runtime
        && !source.is_variadic()
        && source.params().len() == arity
        && !types::comptime_only(env, result))
    .then_some(result)
}

fn adapts(env: &HMIREnvironment, underlying: HMIRTypeID, exposed: HMIRTypeID) -> bool {
    matches!(
        env.resolve_kind(env.referent(underlying)),
        HMIRTypeKind::Function { signature, .. }
            if signature.stage() == HMIRFunctionStage::Runtime
                && !matches!(env.resolve_kind(*signature.return_type()), HMIRTypeKind::Staged(..))
    ) && shape(env, env.referent(exposed)).is_some()
}

pub(crate) fn applies(context: &LocalLoweringContext, value: &HMIRValue) -> bool {
    let env = context.env();
    if matches!(env.resolve_kind(value.ty()), HMIRTypeKind::Staged(..)) {
        return true;
    }
    match value::into_application(value.clone()) {
        Ok(app) => adapts(env, app.callee.ty(), value.ty()) || applies(context, &app.callee),
        Err(value) => matches!(
            value.kind(),
            HMIRValueKind::Quote(_)
                | HMIRValueKind::Immediate(HMIRImmValue::Quote(_) | HMIRImmValue::Opaque)
        ),
    }
}

pub(crate) fn splice(
    context: &mut LocalLoweringContext,
    value: HMIRValue,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    let value = if context.is_runtime() && value.is_application() {
        value
    } else {
        comptime::converge(context, value, span)?
    };
    if matches!(context.env().resolve_kind(value.ty()), HMIRTypeKind::Staged(..)) {
        materialize(context, value, span)
    } else {
        Ok(Evaluation::Ready(value))
    }
}

pub(crate) fn argument(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    arg: HMIRExprID,
    target: HMIRTypeID,
) -> EvalResult<Evaluation<HMIRValue>> {
    let mut operand = arg;
    let mut piped = false;
    while let HMIRExprKind::Piped(inner) = body.expr(operand).kind() {
        operand = *inner;
        piped = true;
    }
    let span = body.expr(operand).span();
    let value = match body.expr(operand).kind() {
        HMIRExprKind::Op(HMIROp::StageOp(HMIRStageOp::Quote {
            params,
            body: root,
            qualifier,
        })) if params.is_empty() => quote::capture(context, body, params, *root, *qualifier, span)?,
        _ if !matches!(context.env().resolve_kind(target), HMIRTypeKind::Staged(..)) => {
            eval_expected(context, body, operand, Some(target))?
        }
        _ if context.is_runtime() && context.runtime().inline_target(body.id()).is_some()
            || context.is_comptime() && context.comptime().inline_result(body.id()).is_some() =>
        {
            let inner = unlift(context.env(), target);
            let value = eval_expected(context, body, operand, Some(inner))?.complete(context, body, Some(inner))?;
            let value = coerce::implicit::standard(context, value, inner, span)?;
            let value = if context.is_runtime() {
                HMIRValue::new(target, HMIRValueKind::Staged(Box::new(value)))
            } else {
                comptime::converge(context, value, span)?.with_ty(target)
            };
            Evaluation::Ready(value)
        }
        _ if piped => quote::capture(context, body, &[], operand, None, span)?,
        _ => comptime::freeze(context, body, operand, Some(target)).map_err(|exit| match exit {
            EvalExit::Diagnostic(error) => {
                let hint = "to pass it as runtime code, write 'emit' before it or pipe it in";
                EvalExit::Diagnostic(error.with_note(hint, None))
            }
            exit => exit,
        })?,
    };
    let span = span.clone();
    value
        .try_complete(context, body, Some(target))?
        .map(context, move |context, value| {
            let target = types::infer(context.env_mut(), target, value.ty(), &span)?;
            coerce::implicit::standard(context, value, target, &span)
        })
}

pub(crate) fn apply(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    code: HMIRValue,
    args: &[HMIRExprID],
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    let application = value::into_application(code.clone()).ok();
    let callee = application
        .as_ref()
        .map_or(&code, |application| application.callee.as_ref());
    let comptime_body = quote::is_closure(callee);
    let (stage, shape) = match context.env().resolve_kind(code.ty()) {
        HMIRTypeKind::Function { signature, .. } if comptime_body => (
            signature.stage(),
            Some(Shape {
                params: signature.params().iter().map(|param| *param.ty()).collect(),
                result: *signature.return_type(),
            }),
        ),
        _ => (HMIRFunctionStage::Comptime, shape(context.env(), code.ty())),
    };
    let Some(Shape { params, .. }) = shape else {
        let kind = ("applied value".into(), "a staged expression".into());
        return Err(hmir_error(span, &typecheck::UNEXPECTED_KIND, kind).into());
    };
    if args.len() > params.len() || (args.is_empty() && !params.is_empty()) {
        let count = ("staged expression".into(), params.len(), args.len(), false);
        return Err(hmir_error(span, &typecheck::ARGUMENT_COUNT, count).into());
    }
    let full = args.len() == params.len();
    let remaining = params[args.len()..].to_vec();
    let exposed = match context.env().resolve_kind(code.ty()) {
        HMIRTypeKind::Function { signature, .. } => *signature.return_type(),
        _ => code.ty(),
    };
    let mut exposed = exposed;
    let value = if args.is_empty() {
        code
    } else {
        let opaque = matches!(code.kind(), HMIRValueKind::Immediate(HMIRImmValue::Opaque));
        let mut application = application.unwrap_or_else(|| HMIRApplication {
            callee: Box::new(code),
            args: vec![None; params.len()],
        });
        let mut mode = Contextuality::Independent;
        let mut slots = application.args.iter_mut().filter(|slot| slot.is_none());
        for (arg, param) in args.iter().zip(params) {
            let value = match is_code(context, param) {
                true => argument(context, body, *arg, param)?,
                false => comptime::freeze(context, body, *arg, Some(param))?,
            };
            let value = value.ready()?;
            if types::polymorphic(context.env(), param) {
                mode = mode.max(types::contextuality(context.env(), value.ty()));
            }
            *slots
                .next()
                .expect("the application has a slot for each parameter") = Some(value);
        }
        if full || mode == Contextuality::Contextual {
            exposed = types::instantiate(context.env_mut(), exposed, mode, span)?;
        }
        let ty = function_signature(context, stage, remaining, exposed, span);
        match opaque {
            true => HMIRValue::new(ty, HMIRImmValue::Opaque),
            false => value::application(context.env(), ty, application),
        }
    };
    if full && comptime_body {
        let application =
            value::into_application(value).expect("a parameterized closure has an application");
        let args: Vec<_> = application.args.into_iter().flatten().collect();
        let value = apply_comptime(context, &application.callee, &args, exposed, span)?;
        if context.is_runtime() {
            let span = span.clone();
            return value.and_then(context, body, move |context, _, value| {
                splice(context, value, &span)
            });
        }
        return Ok(value);
    }
    match context.is_runtime() && full {
        true => materialize(context, value, span),
        false => Ok(Evaluation::Ready(value)),
    }
}

fn apply_comptime(
    context: &mut LocalLoweringContext,
    callee: &HMIRValue,
    args: &[HMIRValue],
    result: HMIRTypeID,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    comptime::frozen(context, span, |context| {
        quote::expand_value(context, callee, args, Some(result))
            .expect("a comptime closure has a body")
    })
}

fn expand(
    context: &mut LocalLoweringContext,
    code: HMIRValue,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    let code_ty = code.ty();
    let HMIRTypeKind::Staged(result, _) = *context.env().resolve_kind(code_ty) else {
        unreachable!("materialization requires code");
    };
    let code = if context.is_comptime() {
        comptime::independent(context, code, "comptime materialization", span)?.into()
    } else {
        code
    };
    let (callee, values) = match value::into_application(code) {
        Ok(application) => {
            let args = application
                .args
                .into_iter()
                .collect::<Option<Vec<_>>>()
                .expect("a code application is fully bound");
            (*application.callee, args)
        }
        Err(code) => match code.kind() {
            HMIRValueKind::Immediate(HMIRImmValue::Quote(_)) | HMIRValueKind::Quote(_) => {
                (code, Vec::new())
            }
            HMIRValueKind::Immediate(HMIRImmValue::Opaque) if context.is_runtime() => {
                record_escape(context, 0, "unknown staged code", span);
                return if context.env().is_void(result) {
                    Ok(Evaluation::Ready(value::unit(context.env())))
                } else {
                    Ok(Evaluation::Ready(deduce::placeholder(
                        context,
                        result,
                        &TokenRange::internal(),
                    )?))
                };
            }
            HMIRValueKind::Staged(inner) => {
                let inner = inner.as_ref().clone();
                let value = if !context.env().is_reference(result)
                    && (context.env().is_nodrop(result) || context.env().is_nocopy(result))
                    && let Some(place) = value::as_place(&inner)
                {
                    let moved = emit::storage::lift(context, &inner, span)?;
                    emit::storage::invalidate(context, place, MIRInvalidationKind::Move, span)?;
                    moved
                } else {
                    inner
                };
                return Ok(Evaluation::Ready(if context.env().is_void(result) {
                    value::unit(context.env())
                } else {
                    coerce::implicit::standard(context, value, result, span)?
                }));
            }
            HMIRValueKind::Immediate(HMIRImmValue::Opaque) => {
                return Err(hmir_error(
                    span,
                    &mir::COMPTIME_UNAVAILABLE,
                    "this staged value".into(),
                )
                .into());
            }
            HMIRValueKind::Immediate(_) => return Ok(Evaluation::Ready(code.with_ty(result))),
            _ => {
                return Err(hmir_error(
                    span,
                    &mir::COMPTIME_UNAVAILABLE,
                    "this staged value".into(),
                )
                .into());
            }
        },
    };
    if quote::is_closure(&callee) {
        let code = apply_comptime(context, &callee, &values, code_ty, span)?;
        let span = span.clone();
        return code.and_then(context, &HMIRBodyContext::new(), move |context, _, code| {
            materialize(context, code, &span)
        });
    }
    let expected = (!context.env().is_void(result)).then_some(result);
    let evaluated = match quote::expand_value(context, &callee, &values, expected) {
        Some(result) => result?,
        None => lifted::expand(context, callee, values, result, span)?,
    };
    let span = span.clone();
    evaluated.map(context, move |context, value| {
        if context.env().is_void(result) {
            Ok(value::unit(context.env()))
        } else {
            coerce::implicit::standard(context, value, result, &span)
        }
    })
}
