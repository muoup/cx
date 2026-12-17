use std::rc::Rc;

use chl_hmir::{
    HMIRBodyContext, HMIRFunctionStage, HMIROp, HMIRStageOp,
    body::HMIRLocalID,
    expr::{HMIRExprID, HMIRExprKind},
    ty::{
        Contextuality, HMIRExprTypeKind, HMIRTypeID, HMIRTypeKind, Qualifier,
        aggregate::{HMIRDeclaredMove, HMIRTypeSemantics},
        context::HMIRTypeContext,
    },
};
use chl_log::{
    CHLResult,
    catalogue::{mir, typecheck},
};
use chl_tokens::TokenRange;

use super::{Shape, captures, code_type, function_signature, reify, shape, unlift};
use crate::{
    emit,
    env::function::{
        ComptimeContext, FnContext, LocalLoweringContext, comptime::ComptimeScope,
        runtime::RuntimeScope, scope::Bindings,
    },
    eval::{
        EvalResult, binding, coerce, comptime, control,
        deduce::{self, Incomplete},
        eval_expected, eval_type,
        flow::{self, ComptimeStop, Evaluation, StopReason},
        types,
    },
    log::hmir_error,
    value::{HMIRValue, HMIRValueKind, immediate::HMIRImmValue, staged::Quote},
};

pub(crate) fn eval_quote(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    params: &[HMIRLocalID],
    root: HMIRExprID,
    qualifier: Option<Qualifier>,
    span: &TokenRange,
    expected: Option<HMIRTypeID>,
) -> EvalResult<Evaluation<HMIRValue>> {
    if !context.is_runtime()
        || !params.is_empty()
        || expected.is_some_and(|ty| super::is_code(context, ty))
    {
        return capture(context, body, params, root, qualifier, span);
    }
    if qualifier.is_some() && !context.runtime().in_quote() {
        return Err(super::direct_emit(span).into());
    }
    if qualifier == Some(Qualifier::Independent) {
        let code = closure(context, body, params, root)?;
        quote_mode(context, &code, qualifier, span)?;
    }
    // A nested quote at the same runtime stage contributes its body to the outer quote.
    eval_expected(context, body, root, expected)
}

pub(super) fn capture(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    params: &[HMIRLocalID],
    root: HMIRExprID,
    qualifier: Option<Qualifier>,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    let code = closure(context, body, params, root)?;
    if qualifier == Some(Qualifier::Independent) {
        quote_mode(context, &code, qualifier, span)?;
    }
    let span = span.clone();
    let pending =
        Incomplete::synthesizing(
            context,
            &span.clone(),
            move |context, _, expected| match expected {
                Some(expected) => resolve(context, code, qualifier, expected, &span),
                None => synthesized(context, code, qualifier, &span),
            },
        );
    Ok(Evaluation::Incomplete(pending))
}

// The quote a closure makes where it is evaluated, before it is typed
pub(crate) fn closure(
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
    qualifier: Option<Qualifier>,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    let Some(types) = declared(context, &code, None)?
        .into_iter()
        .collect::<Option<Vec<_>>>()
    else {
        return Err(hmir_error(span, &typecheck::CANNOT_INFER, "this type".into()).into());
    };
    let result = synthesize(context, &code, &types, None, span)?.ready()?;
    if code.params().is_empty() {
        return Ok(Evaluation::Ready(expression(
            context, code, qualifier, result, span,
        )?));
    }
    if ordinary(context, &code, &types)
        && !types::comptime_only(context.env(), context.env().referent(result))
    {
        let result = types::qualify::value(context, result, span);
        return reify::closure(context, types, result, code, span);
    }
    let ty = function_signature(context, HMIRFunctionStage::Comptime, types, result, span);
    Ok(Evaluation::Ready(HMIRValue::new(
        ty,
        code.into_kind(context.env()),
    )))
}

pub(crate) fn synthesize(
    context: &mut LocalLoweringContext,
    quote: &Quote,
    params: &[HMIRTypeID],
    expected: Option<HMIRTypeID>,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRTypeID>> {
    let emitted = quote.params().is_empty();
    let ordinary = ordinary(context, quote, params);
    let unit = context.unit(quote.source());
    let body = unit
        .body(quote.root().body())
        .expect("a quoted body exists");
    deduce::typed(context, span, true, |context| {
        let quote = deduce::shadowed(context, quote, span)?;
        if !emitted && !ordinary {
            let args = params
                .iter()
                .map(|&ty| HMIRValue::new(ty, HMIRImmValue::Opaque))
                .collect::<Vec<_>>();
            return comptime::frozen(context, span, |child| {
                expand(child, &quote, &args, None, false)?.try_complete(child, body, None)
            });
        }
        let mut args = Vec::with_capacity(params.len());
        for &param in params {
            let arg = if ordinary && !context.env().is_reference(param) {
                emit::storage::scratch(context, param, span)?
            } else {
                deduce::placeholder(context, param, span)?
            };
            args.push(arg);
        }
        if ordinary {
            let expectations = context.expectations().expecting_constexpr();
            flow::scoped(context, expectations, |context| {
                expand(context, &quote, &args, expected, false)
            })
        } else {
            expand(context, &quote, &args, expected, false)
        }
    })
}

pub(crate) fn quote_mode(
    context: &LocalLoweringContext,
    code: &Quote,
    qualifier: Option<Qualifier>,
    span: &TokenRange,
) -> CHLResult<Contextuality> {
    let mut mode = Contextuality::Independent;
    for capture in code.captures().values() {
        let dependency = match capture.kind() {
            HMIRValueKind::Immediate(_) | HMIRValueKind::Staged(_) => {
                types::contextuality(context.env(), capture.ty())
            }
            HMIRValueKind::Quote(inner) => types::contextuality(context.env(), capture.ty())
                .max(quote_mode(context, inner.get(), None, span)?),
            HMIRValueKind::Application(_)
                if matches!(
                    context.env().resolve_kind(capture.ty()),
                    HMIRTypeKind::Staged(..)
                ) =>
            {
                types::contextuality(context.env(), capture.ty())
            }
            _ => Contextuality::Contextual,
        };
        mode = mode.max(dependency);
    }
    match qualifier {
        Some(Qualifier::Independent) if mode != Contextuality::Independent => {
            let invalid = ("a contextual capture".into(), "an independent quote".into());
            Err(hmir_error(span, &typecheck::INVALID_CONTEXT, invalid)
                .with_note("use 'emit' to infer the surrounding context", None))
        }
        Some(Qualifier::Contextual) => Ok(Contextuality::Contextual),
        _ => Ok(mode),
    }
}

fn expression(
    context: &mut LocalLoweringContext,
    code: Quote,
    qualifier: Option<Qualifier>,
    result: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let mode = quote_mode(context, &code, qualifier, span)?;
    let kind = code.into_kind(context.env());
    let ty = code_type(context.env_mut(), result, mode, span)?;
    Ok(HMIRValue::new(ty, kind))
}

fn resolve(
    context: &mut LocalLoweringContext,
    code: Quote,
    qualifier: Option<Qualifier>,
    expected: HMIRTypeID,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    let env = context.env();
    if code.params().is_empty() {
        let result = match shape(env, expected) {
            Some(Shape { params, .. }) if !params.is_empty() => {
                let count = ("staged expression".into(), params.len(), 0, false);
                return Err(hmir_error(span, &typecheck::ARGUMENT_COUNT, count).into());
            }
            Some(Shape { result, .. }) => result,
            None => expected,
        };
        return Ok(Evaluation::Ready(expression(
            context, code, qualifier, result, span,
        )?));
    }

    let function = env
        .pointer_inner(expected)
        .unwrap_or_else(|| env.referent(expected));
    let runtime_target = types::runtime_function(env, function);
    let HMIRTypeKind::Function { signature, .. } = env.resolve_kind(function) else {
        let conversion = ("a staged closure".into(), types::name(env, expected));
        return Err(hmir_error(span, &typecheck::INVALID_CONVERSION, conversion).into());
    };
    let stage = signature.stage();
    let params: Vec<_> = signature.params().iter().map(|param| *param.ty()).collect();
    let result = *signature.return_type();
    if params.len() != code.params().len() {
        let count = (
            "staged expression".into(),
            params.len(),
            code.params().len(),
            false,
        );
        return Err(hmir_error(span, &typecheck::ARGUMENT_COUNT, count).into());
    }

    let declared = declared(context, &code, Some(&params))?;
    let actual: Vec<_> = declared
        .iter()
        .zip(&params)
        .map(|(declared, expected)| declared.unwrap_or(*expected))
        .collect();
    if ordinary(context, &code, &actual) && (runtime_target || super::is_code(context, result)) {
        let result = unlift(context.env(), result);
        let expected_result = (!context.env().is_void(result)).then_some(result);
        let inferred = synthesize(context, &code, &actual, expected_result, span)?.ready()?;
        let result = if !context.env().is_void(result)
            || runtime_target
            || matches!(
                context.env().resolve_kind(inferred),
                HMIRTypeKind::Unreachable
            ) {
            result
        } else {
            types::qualify::value(context, inferred, span)
        };
        return reify::closure(context, actual, result, code, span);
    }

    for (index, (actual, parameter)) in declared.into_iter().zip(&params).enumerate() {
        if let Some(actual) = actual
            && !context.env().same_type(actual, *parameter)
        {
            return Err(types::diagnostics::staged_parameter_mismatch(
                context.env(), expected, index, *parameter, actual, span,
            )
            .into());
        }
    }
    let ty = function_signature(context, stage, params, result, span);
    Ok(Evaluation::Ready(HMIRValue::new(
        ty,
        code.into_kind(context.env()),
    )))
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
    let captures: Vec<_> = quote
        .captures()
        .iter()
        .filter_map(|(local, value)| Some((*local, comptime::known(context, value)?)))
        .collect();
    let evaluation = context.evaluation();
    let mut child = context
        .child(
            None,
            FnContext::Comptime(ComptimeContext::new()),
            Some(evaluation),
        )
        .sourced(quote.source());
    for (local, value) in captures {
        emit::storage::bind_local(&mut child, local, value);
    }
    quote
        .params()
        .iter()
        .enumerate()
        .map(|(index, local)| {
            let expected = expected.map(|expected| expected[index]);
            parameter_type(&mut child, body, body.local(*local).ty(), expected, false)
        })
        .collect()
}

pub(crate) fn ordinary(
    context: &mut LocalLoweringContext,
    quote: &Quote,
    params: &[HMIRTypeID],
) -> bool {
    let unit = context.unit(quote.source());
    let body = unit
        .body(quote.root().body())
        .expect("a quoted body exists");
    !quote.params().is_empty()
        && !matches!(
            body.expr(quote.root()).kind(),
            HMIRExprKind::Op(HMIROp::StageOp(HMIRStageOp::Quote { params, .. }))
                if params.is_empty()
        )
        && params
            .iter()
            .all(|&ty| !types::comptime_only(context.env(), context.env().referent(ty)))
}

fn parameter_type(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    expr: HMIRExprID,
    expected: Option<HMIRTypeID>,
    preserve_qualifiers: bool,
) -> CHLResult<Option<HMIRTypeID>> {
    let node = body.expr(expr);
    let span = node.span();
    match node.kind() {
        HMIRExprKind::Hole(_) => {
            return Ok(expected.map(|ty| {
                let inner = unlift(context.env(), ty);
                if preserve_qualifiers {
                    context.env().referent(inner)
                } else {
                    types::qualify::value(context, inner, span)
                }
            }));
        }
        HMIRExprKind::Type(ty) => match ty.kind() {
            HMIRExprTypeKind::Staged(inner, qualifier) => {
                let mut mode = Contextuality::from(*qualifier);
                let expected = expected.and_then(|ty| match context.env().resolve_kind(ty) {
                    HMIRTypeKind::Staged(inner, actual) => {
                        if mode == Contextuality::Polymorphic {
                            mode = *actual;
                        }
                        Some(*inner)
                    }
                    _ => None,
                });
                return parameter_type(context, body, *inner, expected, false)?
                    .map(|inner| code_type(context.env_mut(), inner, mode, span))
                    .transpose();
            }
            HMIRExprTypeKind::ReferenceTo { inner, .. } => {
                let expected = expected.map(|ty| context.env().referent(unlift(context.env(), ty)));
                return Ok(parameter_type(context, body, *inner, expected, true)?
                    .map(|inner| types::reference(context.env_mut(), inner, None, span)));
            }
            HMIRExprTypeKind::Nominal { inner, .. }
                if !ty.semantics().unsafe_move
                    && ty.semantics().move_semantics == HMIRDeclaredMove::default() =>
            {
                let qualifiers = HMIRTypeSemantics {
                    constant: ty.semantics().constant,
                    volatile: ty.semantics().volatile,
                    ..Default::default()
                };
                let expected =
                    expected.map(|ty| types::qualify::remove(context, ty, qualifiers, span));
                return Ok(
                    parameter_type(context, body, *inner, expected, preserve_qualifiers)?
                        .map(|inner| types::qualify::specify(context, inner, qualifiers, span)),
                );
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

pub(crate) fn expand<V: Clone + Into<HMIRValue>>(
    context: &mut LocalLoweringContext,
    quote: &Quote<V>,
    args: &[HMIRValue],
    expected: Option<HMIRTypeID>,
    allow_return: bool,
) -> EvalResult<Evaluation<HMIRValue>> {
    let unit = context.unit(quote.source());
    let body = unit
        .body(quote.root().body())
        .expect("a quoted body exists");
    let span = body.expr(quote.root()).span();
    let bindings: Bindings = quote
        .captures()
        .iter()
        .map(|(&local, value)| (local, value.clone().into()))
        .collect();
    match context.context_mut() {
        FnContext::Runtime(runtime) => {
            let mut scope = RuntimeScope::new(false).quoted(body.id());
            if allow_return {
                scope.begin_yield(expected);
            }
            runtime.scopes_mut().push(scope, None, bindings);
        }
        FnContext::Comptime(comptime) => {
            let (known, runtime): (Bindings, Bindings) = bindings.into_iter().partition(|(_, value)| {
                matches!(
                    value.kind(),
                    HMIRValueKind::Immediate(_)
                        | HMIRValueKind::Quote(_)
                        | HMIRValueKind::Aggregate(_)
                        | HMIRValueKind::Union { .. }
                        | HMIRValueKind::Staged(_)
                        | HMIRValueKind::Application(_)
                )
            });
            if !runtime.is_empty() {
                let mut captures = (*comptime.runtime_captures).clone();
                captures.extend(runtime);
                comptime.runtime_captures = Rc::new(captures);
            }
            let inline = expected.filter(|_| allow_return).map(|ty| (body.id(), ty));
            comptime.scopes_mut().push(ComptimeScope::quoted(inline), None, known);
        }
    }

    let source = quote.source();
    let completion = context.relocated(source, |context| {
        for (local, value) in quote.params().iter().zip(args.iter().cloned()) {
            emit::storage::bind_local(context, *local, value);
        }
        let span = span.clone();
        let evaluation = eval_expected(context, body, quote.root(), expected);
        let evaluation = if allow_return && context.is_runtime() {
            binding::yielded(context, body, context.runtime().scopes().top(), evaluation, &span)
        } else {
            evaluation
        };
        evaluation?
            .try_complete(context, body, expected)?
            .map(context, move |context, value| match expected {
                Some(expected) => coerce::implicit::standard(context, value, expected, &span),
                None => Ok(value),
            })
    });
    let completion = if context.is_comptime() {
        let span = span.clone();
        flow::catch(completion, move |stop| match stop {
            StopReason::Comptime(ComptimeStop::Return { value, .. }) if allow_return => {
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

pub(super) fn is_closure(callee: &HMIRValue) -> bool {
    match callee.kind() {
        HMIRValueKind::Immediate(HMIRImmValue::Quote(quote)) => !quote.get().params().is_empty(),
        HMIRValueKind::Quote(quote) => !quote.get().params().is_empty(),
        _ => false,
    }
}

pub(super) fn expand_value(
    context: &mut LocalLoweringContext,
    callee: &HMIRValue,
    args: &[HMIRValue],
    expected: Option<HMIRTypeID>,
) -> Option<EvalResult<Evaluation<HMIRValue>>> {
    match callee.kind() {
        HMIRValueKind::Immediate(HMIRImmValue::Quote(quote)) => {
            Some(expand(context, quote.get(), args, expected, false))
        }
        HMIRValueKind::Quote(quote) => Some(expand(context, quote.get(), args, expected, false)),
        _ => None,
    }
}
