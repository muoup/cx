use std::rc::Rc;

use chl_hmir::{
    HMIRBodyContext, HMIRContract, HMIRFnSignature, HMIRFunctionStage,
    body::HMIRLocalID,
    expr::{HMIRExprID, HMIRExprKind},
    ty::{HMIRExprTypeKind, HMIRTypeID, HMIRTypeKind, context::HMIRTypeContext},
    unit::function::HMIRFnParam,
};
use chl_log::{
    CHLResult,
    catalogue::{mir, typecheck},
};
use chl_tokens::TokenRange;

use super::{Shape, captures, comptime_signature, lift, reify, shape, signature};
use crate::{
    emit,
    env::function::{
        ComptimeContext, FnContext, LocalLoweringContext, comptime::ComptimeScope,
        runtime::RuntimeScope, scope::Bindings,
    },
    eval::{
        EvalResult, coerce, comptime, control,
        deduce::{self, Incomplete},
        eval_expected, eval_type,
        flow::{self, ComptimeStop, Evaluation, StopReason},
        types,
    },
    log::hmir_error,
    value::{
        HMIRValue, HMIRValueKind,
        immediate::HMIRImmValue,
        staged::{Quote, QuoteBody},
    },
};

// Emitting code that is already being emitted changes nothing, so it stands as the code itself
pub(crate) fn eval_quote(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    params: &[HMIRLocalID],
    root: HMIRExprID,
    arrow: bool,
    span: &TokenRange,
    expected: Option<HMIRTypeID>,
) -> EvalResult<Evaluation<HMIRValue>> {
    match context.is_runtime() && params.is_empty() {
        true => eval_expected(context, body, root, expected),
        false => capture(context, body, params, root, arrow, span),
    }
}

pub(super) fn capture(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    params: &[HMIRLocalID],
    root: HMIRExprID,
    arrow: bool,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    let (code, arrow) = parsed_closure(context, body, params, root, arrow)?;
    complete(context, code, arrow, span)
}

pub(crate) fn parsed_closure(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    params: &[HMIRLocalID],
    root: HMIRExprID,
    arrow: bool,
) -> CHLResult<(Quote, bool)> {
    let (root, arrow) = match body.expr(root).kind() {
        HMIRExprKind::Quote { arrow: false, params, body } if arrow && params.is_empty() => {
            (*body, false)
        }
        _ => (root, arrow),
    };
    let code = closure(context, body, params, root)?;
    let code = if !arrow && !params.is_empty() {
        code.with_body(QuoteBody::Continuation)
    } else {
        code
    };
    Ok((code, arrow))
}

pub(super) fn emitted(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    params: &[HMIRLocalID],
    root: HMIRExprID,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    let code = closure(context, body, params, root)?;
    complete(context, code, false, span)
}

fn complete(
    context: &mut LocalLoweringContext,
    code: Quote,
    arrow: bool,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    let span = span.clone();
    let pending =
        Incomplete::synthesizing(
            context,
            &span.clone(),
            move |context, _, expected| match expected {
                Some(expected) => resolve(context, code, arrow, expected, &span),
                None => synthesized(context, code, arrow, &span),
            },
        );
    Ok(Evaluation::Incomplete(pending))
}

// The quote a closure makes where it is evaluated, before it is typed
fn closure(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    params: &[HMIRLocalID],
    root: HMIRExprID,
) -> CHLResult<Quote> {
    let captures = captures::collect(context, body, params, root)?;
    Ok(Quote::new(
        context.source(),
        root,
        params.to_vec(),
        captures,
    ))
}

// A quote with nothing expected of it is typed by its declared parameters and the result its body has with them
fn synthesized(
    context: &mut LocalLoweringContext,
    code: Quote,
    arrow: bool,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    let declared = declared(context, &code, None)?;
    let Some(types) = declared.into_iter().collect::<Option<Vec<_>>>() else {
        return Err(hmir_error(span, &typecheck::CANNOT_INFER, "this type".into()).into());
    };
    let ordinary = ordinary(context, &code, arrow, &types);
    let result = if arrow && !ordinary {
        synthesize_comptime(context, &code, &types, span)?.ready()?
    } else {
        synthesize(context, &code, &types, ordinary, span)?.ready()?
    };
    if ordinary {
        let result = types::qualify::value(context, result, span);
        return runtime(context, code, types, result, span);
    }
    let (ty, code) = if arrow {
        (
            comptime_signature(context, types, result, span),
            code.with_body(QuoteBody::Comptime),
        )
    } else {
        (signature(context, types, result, span), code)
    };
    Ok(Evaluation::Ready(HMIRValue::new(ty, code.into_kind())))
}

pub(crate) fn synthesize(
    context: &mut LocalLoweringContext,
    quote: &Quote,
    types: &[HMIRTypeID],
    ordinary: bool,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRTypeID>> {
    deduce::typed(context, span, true, |context| {
        let mut args = Vec::with_capacity(types.len());
        for &param in types {
            let arg = if ordinary && !context.env().is_reference(param) {
                emit::storage::scratch(context, param, span)?
            } else {
                deduce::placeholder(context, param, span)?
            };
            args.push(arg);
        }
        let quote = deduce::shadowed(context, quote, span)?;
        expand(context, &quote, &args, None)
    })
}

pub(crate) fn synthesize_comptime(
    context: &mut LocalLoweringContext,
    quote: &Quote,
    params: &[HMIRTypeID],
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRTypeID>> {
    deduce::typed(context, span, true, |context| {
        let args = params
            .iter()
            .map(|&ty| HMIRValue::new(ty, HMIRImmValue::Opaque))
            .collect::<Vec<_>>();
        let quote = deduce::shadowed(context, quote, span)?.with_body(QuoteBody::Comptime);
        comptime::frozen(context, span, |child| {
            expand(child, &quote, &args, None)?.try_complete(child, &HMIRBodyContext::new(), None)
        })
    })
}

fn resolve(
    context: &mut LocalLoweringContext,
    code: Quote,
    arrow: bool,
    expected: HMIRTypeID,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    let env = context.env();
    let function = env
        .pointer_inner(expected)
        .unwrap_or_else(|| env.referent(expected));
    let runtime_target = types::runtime_function(env, function);
    let Shape { params, result } = match env.resolve_kind(function) {
        HMIRTypeKind::Function { signature, .. } if arrow => Shape {
            params: signature.params().iter().map(|param| *param.ty()).collect(),
            result: *signature.return_type(),
        },
        _ => match shape(env, expected) {
            Some(shape) => shape,
            None if !code.params().is_empty() => {
                let conversion = (
                    "a staged closure".into(),
                    types::name(context.env(), expected),
                );
                return Err(hmir_error(span, &typecheck::INVALID_CONVERSION, conversion).into());
            }
            None => Shape {
                params: Vec::new(),
                result: expected,
            },
        },
    };
    if params.len() != code.params().len() {
        let count = (
            "staged expression".into(),
            params.len(),
            code.params().len(),
            false,
        );
        return Err(hmir_error(span, &typecheck::ARGUMENT_COUNT, count).into());
    }
    if ordinary(context, &code, arrow, &params)
        && (runtime_target || super::is_code(context, result))
    {
        let result = super::unlift(context.env(), result);
        let params = ordinary_parameters(context, &code, &params, span)?;
        let inferred = synthesize(context, &code, &params, true, span)?
            .try_complete(context, &HMIRBodyContext::new(), Some(result))?
            .ready()?;
        let result = if runtime_target
            || context.env().is_reference(result)
            || matches!(
                context.env().resolve_kind(inferred),
                HMIRTypeKind::Unreachable
            ) {
            result
        } else {
            types::qualify::value(context, inferred, span)
        };
        return runtime(context, code, params, result, span);
    }
    let declared = declared(context, &code, Some(&params))?;
    for (actual, expected) in declared.into_iter().zip(&params) {
        let Some(actual) = actual else {
            continue;
        };
        if !context.env().same_type(actual, *expected) {
            let names = (
                "staged parameter".into(),
                types::name(context.env(), *expected),
                types::name(context.env(), actual),
            );
            return Err(hmir_error(span, &typecheck::TYPE_MISMATCH, names).into());
        }
    }
    let (ty, code) = if arrow {
        (
            comptime_signature(context, params, result, span),
            code.with_body(QuoteBody::Comptime),
        )
    } else {
        (signature(context, params, result, span), code)
    };
    Ok(Evaluation::Ready(HMIRValue::new(ty, code.into_kind())))
}

pub(crate) fn declared(
    context: &mut LocalLoweringContext,
    quote: &Quote,
    expected: Option<&[HMIRTypeID]>,
) -> CHLResult<Vec<Option<HMIRTypeID>>> {
    let unit = context.unit(quote.source());
    let body = unit
        .body(quote.root().body())
        .expect("a quoted body exists");
    let captures = quote
        .captures()
        .iter()
        .filter_map(|(local, value)| Some((*local, comptime::known(context, value)?)))
        .collect::<Vec<_>>();
    let evaluation = context.evaluation();
    let comptime = FnContext::Comptime(ComptimeContext::new());
    let mut child = context
        .child(None, comptime, Some(evaluation))
        .sourced(quote.source());
    for (local, value) in captures {
        emit::storage::bind_local(&mut child, local, value);
    }
    let mut types = Vec::with_capacity(quote.params().len());
    for (index, local) in quote.params().iter().enumerate() {
        let declared = body.local(*local).ty();
        let expected = expected.map(|expected| expected[index]);
        if quote.body() == QuoteBody::Continuation
            && inferred_reference(body, declared)
            && let Some(expected) = expected
            && let HMIRTypeKind::Staged(inner) = *child.env().resolve_kind(expected)
        {
            let reference = if child.env().is_reference(inner) {
                inner
            } else {
                types::reference(child.env_mut(), inner, None, body.expr(declared).span())
            };
            let reference = parameter_type(&mut child, body, declared, Some(reference))?
                .expect("a contextual reference type completes auto&");
            types.push(Some(lift(child.env_mut(), reference, body.expr(declared).span())));
        } else {
            types.push(parameter_type(&mut child, body, declared, expected)?);
        }
    }
    Ok(types)
}

pub(crate) fn ordinary(
    context: &mut LocalLoweringContext,
    quote: &Quote,
    arrow: bool,
    params: &[HMIRTypeID],
) -> bool {
    let unit = context.unit(quote.source());
    let body = unit
        .body(quote.root().body())
        .expect("a quoted body exists");
    arrow
        && !quote.params().iter().any(|local| {
            matches!(body.expr(body.local(*local).ty()).kind(),
                HMIRExprKind::Type(ty) if matches!(ty.kind(), HMIRExprTypeKind::Staged(_)))
        })
        && params.iter().all(|&ty| {
            let env = context.env();
            let inner = match env.resolve_kind(ty) {
                HMIRTypeKind::Staged(inner) => *inner,
                _ => ty,
            };
            !types::comptime_only(env, env.referent(inner))
        })
}

pub(crate) fn ordinary_parameters(
    context: &mut LocalLoweringContext,
    quote: &Quote,
    params: &[HMIRTypeID],
    span: &TokenRange,
) -> CHLResult<Vec<HMIRTypeID>> {
    let unit = context.unit(quote.source());
    let body = unit
        .body(quote.root().body())
        .expect("a quoted body exists");
    let params = quote
        .params()
        .iter()
        .zip(params)
        .map(|(local, ty)| {
            let ty = match context.env().resolve_kind(*ty) {
                HMIRTypeKind::Staged(inner) => *inner,
                _ => *ty,
            };
            let declared = body.local(*local).ty();
            if matches!(body.expr(declared).kind(), HMIRExprKind::Hole(_)) {
                types::qualify::value(context, ty, span)
            } else if inferred_reference(body, declared) && !context.env().is_reference(ty) {
                types::reference(context.env_mut(), ty, None, span)
            } else {
                ty
            }
        })
        .collect::<Vec<_>>();
    let declared = declared(context, quote, Some(&params))?;
    Ok(params
        .into_iter()
        .zip(declared)
        .map(|(expected, declared)| declared.unwrap_or(expected))
        .collect())
}

pub(crate) fn runtime_signature(
    params: &[HMIRTypeID],
    result: HMIRTypeID,
) -> HMIRFnSignature<HMIRTypeID> {
    HMIRFnSignature::new(
        HMIRFunctionStage::Runtime,
        params
            .iter()
            .map(|&ty| HMIRFnParam::new(false, ty))
            .collect(),
        result,
        false,
        HMIRContract::default(),
    )
}

fn runtime(
    context: &mut LocalLoweringContext,
    code: Quote,
    params: Vec<HMIRTypeID>,
    result: HMIRTypeID,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    let signature = runtime_signature(&params, result);
    let staged_params = params
        .into_iter()
        .map(|ty| lift(context.env_mut(), ty, span))
        .collect();
    let ty = super::signature(context, staged_params, result, span);
    let code = code.with_body(QuoteBody::Function);
    reify::finish(
        context,
        signature,
        HMIRValue::new(ty, code.into_kind()),
        true,
        span,
    )
}

fn inferred_reference(body: &HMIRBodyContext, id: HMIRExprID) -> bool {
    matches!(body.expr(id).kind(),
        HMIRExprKind::Type(ty) if matches!(ty.kind(),
            HMIRExprTypeKind::ReferenceTo { inner, .. }
                if matches!(body.expr(*inner).kind(), HMIRExprKind::Hole(_))))
}

fn parameter_type(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    expr: HMIRExprID,
    expected: Option<HMIRTypeID>,
) -> CHLResult<Option<HMIRTypeID>> {
    let node = body.expr(expr);
    match node.kind() {
        HMIRExprKind::Hole(_) => return Ok(expected),
        HMIRExprKind::Type(ty) => match ty.kind() {
            HMIRExprTypeKind::Staged(inner) => {
                let expected = expected.and_then(|ty| match context.env().resolve_kind(ty) {
                    HMIRTypeKind::Staged(inner) => Some(*inner),
                    _ => None,
                });
                return Ok(parameter_type(context, body, *inner, expected)?
                    .map(|inner| lift(context.env_mut(), inner, node.span())));
            }
            HMIRExprTypeKind::ReferenceTo { inner, .. } => {
                let expected = expected.and_then(|ty| context.env().reference_inner(ty));
                return Ok(parameter_type(context, body, *inner, expected)?
                    .map(|inner| types::reference(context.env_mut(), inner, None, node.span())));
            }
            _ => {}
        },
        _ => {}
    }
    flow::top(
        eval_type(context, body, expr)
            .and_then(|ty| ty.try_complete(context, body, expected))
            .and_then(Evaluation::description),
    )
    .map(Some)
}

pub(super) fn expand<V: Clone + Into<HMIRValue>>(
    context: &mut LocalLoweringContext,
    quote: &Quote<V>,
    args: &[HMIRValue],
    expected: Option<HMIRTypeID>,
) -> EvalResult<Evaluation<HMIRValue>> {
    let unit = context.unit(quote.source());
    let body = unit
        .body(quote.root().body())
        .expect("a quoted body exists");
    let span = body.expr(quote.root()).span();
    let mut bindings: Bindings = quote
        .captures()
        .iter()
        .map(|(&local, value)| (local, value.clone().into()))
        .collect();
    match context.context_mut() {
        FnContext::Runtime(runtime) => {
            let scope = RuntimeScope::new(false).quoted(body.id());
            runtime.scopes_mut().push(scope, None, bindings);
        }
        FnContext::Comptime(comptime) => {
            if quote.body() == QuoteBody::Comptime {
                let mut runtime_captures = (*comptime.runtime_captures).clone();
                bindings.retain(|local, value| {
                    if matches!(
                        value.kind(),
                        HMIRValueKind::Immediate(_)
                            | HMIRValueKind::Quote(_)
                            | HMIRValueKind::Staged(_)
                            | HMIRValueKind::Application(_)
                    ) {
                        return true;
                    }
                    runtime_captures.insert(*local, value.clone());
                    false
                });
                comptime.runtime_captures = Rc::new(runtime_captures);
            }
            comptime.scopes_mut().push(ComptimeScope::quoted(), None, bindings);
        }
    }

    let source = quote.source();
    let completion = context.relocated(source, |context| {
        for (local, value) in quote.params().iter().zip(args.iter().cloned()) {
            let declared = body.local(*local).ty();
            let value = if quote.body() == QuoteBody::Continuation
                && matches!(body.expr(declared).kind(), HMIRExprKind::Hole(_))
                && let HMIRTypeKind::Staged(inner) = *context.env().resolve_kind(value.ty())
            {
                let ty = types::qualify::value(context, inner, span);
                let value = super::materialize(context, value, span)?.ready()?;
                bind_value(context, value, ty, span)?
            } else if quote.body() == QuoteBody::Continuation
                && inferred_reference(body, declared)
                && matches!(context.env().resolve_kind(value.ty()), HMIRTypeKind::Staged(_))
            {
                super::materialize(context, value, span)?.ready()?
            } else if context.is_comptime()
                && quote.body() == QuoteBody::Function
                && !context.env().is_reference(value.ty())
            {
                let ty = value.ty();
                bind_value(context, value, ty, span)?
            } else {
                value
            };
            emit::storage::bind_local(context, *local, value);
        }
        let span = span.clone();
        eval_expected(context, body, quote.root(), expected)?
            .try_complete(context, body, expected)?
            .map(context, move |context, value| match expected {
                Some(expected) => coerce::implicit::standard(context, value, expected, &span),
                None => Ok(value),
            })
    });
    let completion = if context.is_comptime() {
        let span = span.clone();
        let ordinary = quote.body() == QuoteBody::Function;
        flow::catch(completion, move |stop| match stop {
            StopReason::Comptime(ComptimeStop::Return(value)) if ordinary => {
                Ok(Evaluation::Ready(value))
            }
            _ => Err(hmir_error(&span, &mir::COMPTIME_CONTROL_ESCAPE, ()).into()),
        })
    } else {
        completion
    };
    Ok(match control::closing(context, body, completion, span)? {
        Evaluation::Incomplete(pending) => {
            Evaluation::Incomplete(pending.in_source(source, quote.root().body()))
        }
        finished => finished,
    })
}

fn bind_value(
    context: &mut LocalLoweringContext,
    value: HMIRValue,
    ty: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let value = coerce::implicit::standard(context, value, ty, span)?;
    let destination = emit::storage::scratch(context, ty, span)?;
    crate::eval::storage::initialize(context, &destination, Some(&value), span)?;
    Ok(destination)
}

pub(super) fn has_comptime_body(callee: &HMIRValue) -> bool {
    match callee.kind() {
        HMIRValueKind::Immediate(HMIRImmValue::Quote(quote)) => {
            quote.get().body() == QuoteBody::Comptime
        }
        HMIRValueKind::Quote(quote) => quote.get().body() == QuoteBody::Comptime,
        _ => false,
    }
}

pub(super) fn apply_comptime(
    context: &mut LocalLoweringContext,
    callee: &HMIRValue,
    args: &[HMIRValue],
    result: HMIRTypeID,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    let evaluate = |context: &mut LocalLoweringContext| match callee.kind() {
        HMIRValueKind::Immediate(HMIRImmValue::Quote(quote)) => {
            expand(context, quote.get(), args, Some(result))
        }
        HMIRValueKind::Quote(quote) => expand(context, quote.get(), args, Some(result)),
        _ => unreachable!("a comptime closure has a body"),
    };
    comptime::frozen(context, span, evaluate)
}
