use std::rc::Rc;

use chl_hmir::{
    HMIRBodyContext, HMIRUnitID,
    body::HMIRLocalID,
    expr::HMIRExprID,
    ty::{HMIRTypeID, context::HMIRTypeContext},
};
use chl_log::{
    CHLResult,
    catalogue::{mir, typecheck},
};
use chl_tokens::TokenRange;

use crate::{
    emit,
    env::function::{ComptimeContext, FnContext, LocalLoweringContext},
    eval::{
        EvalResult,
        binding::UnavailableLocal,
        coerce, deduce, eval_expected,
        flow::{EvalExit, Evaluation, StopReason},
        name::type_value,
        staged, types,
    },
    log::hmir_error,
    value::{self, HMIRValue, HMIRValueKind, immediate::HMIRImmediate},
};

// Evaluates an expression in a comptime child that sees only the known values of the visible locals
pub(crate) fn freeze(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    expr: HMIRExprID,
    expected: Option<HMIRTypeID>,
) -> EvalResult<Evaluation<HMIRValue>> {
    let span = body.expr(expr).span();
    frozen(context, span, |child| {
        evaluate(child, body, expr, expected, false, span)
    })
}

pub(crate) fn explicit(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    expr: HMIRExprID,
    span: &TokenRange,
    expected: Option<HMIRTypeID>,
) -> EvalResult<Evaluation<HMIRValue>> {
    if context.is_comptime() {
        return eval_expected(context, body, expr, expected);
    }
    let span = span.clone();
    let annotate = move |result: EvalResult<Evaluation<HMIRValue>>| {
        result.map_err(|exit| match exit {
            EvalExit::Diagnostic(error) if error.message_as::<UnavailableLocal>().is_some() => {
                EvalExit::Diagnostic(
                    error.with_note("while evaluating this comptime expression", Some(&span)),
                )
            }
            exit => exit,
        })
    };
    let inner_span = body.expr(expr).span();
    let result = frozen(context, inner_span, |child| {
        evaluate(child, body, expr, expected, true, inner_span)
    });
    Ok(match annotate(result)? {
        Evaluation::Incomplete(pending) => {
            Evaluation::Incomplete(pending.settle(move |_, _, result| annotate(result)))
        }
        value => value,
    })
}

pub(crate) fn frozen<T: 'static>(
    context: &mut LocalLoweringContext,
    span: &TokenRange,
    evaluate: impl FnOnce(&mut LocalLoweringContext) -> EvalResult<Evaluation<T>>,
) -> EvalResult<Evaluation<T>> {
    let mut child = child(context);
    match evaluate(&mut child) {
        Ok(Evaluation::Incomplete(incomplete)) => Ok(Evaluation::Incomplete(
            incomplete.in_context(child.into_context()),
        )),
        Err(EvalExit::Stop(stop)) => match *stop {
            StopReason::Comptime(_) => {
                Err(hmir_error(span, &mir::COMPTIME_CONTROL_ESCAPE, ()).into())
            }
            StopReason::Runtime(stop) => {
                unreachable!("runtime stop {stop:?} in a comptime evaluation")
            }
        },
        Ok(result) => Ok(result),
        Err(EvalExit::Diagnostic(error)) => Err(EvalExit::Diagnostic(error)),
    }
}

pub(crate) fn child<'a, 'global, 'hmir>(
    context: &'a mut LocalLoweringContext<'_, 'global, 'hmir>,
) -> LocalLoweringContext<'a, 'global, 'hmir> {
    let inputs = inputs(context);
    let evaluation = context.evaluation();
    let mut comptime = ComptimeContext::new();
    comptime.runtime_captures = match context.context() {
        FnContext::Runtime(_) => Rc::new(context.visible_locals()),
        FnContext::Comptime(parent) => Rc::clone(&parent.runtime_captures),
    };
    let mut child = context.child(None, FnContext::Comptime(comptime), Some(evaluation));
    for (local, value) in inputs {
        emit::storage::bind_local(&mut child, local, value);
    }
    child
}

fn evaluate(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    expr: HMIRExprID,
    expected: Option<HMIRTypeID>,
    preserve_code: bool,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    let value = eval_expected(context, body, expr, expected)?;
    let value = match value.known().and_then(value::as_type) {
        Some(_) => {
            let span = span.clone();
            deduce::described_type(context, body, value, &span)?
                .description()?
                .and_then(context, body, move |context, _, ty| {
                    Ok(Evaluation::Ready(type_value(context, ty, &span)))
                })?
        }
        None => deduce::complete(context, body, value, expected, span)?,
    };
    let span = span.clone();
    value.and_then(context, body, move |context, _, value| {
        let expected = expected.filter(|&target| {
            !preserve_code
                || !staged::is_code(context, value.ty())
                || staged::is_code(context, target)
        });
        let value = match expected {
            Some(expected) => {
                let expected = types::infer(context.env_mut(), expected, value.ty(), &span)?;
                coerce::implicit::standard(context, value, expected, &span)?
            }
            None => coerce::promotion::std_rvalue(context, value, &span)?,
        };
        Ok(Evaluation::Ready(converge(context, value, &span)?))
    })
}

pub(crate) fn converge(
    context: &mut LocalLoweringContext,
    value: HMIRValue,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    // A function in compile-time storage cannot change, so a reference to it converges to the function itself
    let env = context.env();
    let contents = matches!(value.kind(), HMIRValueKind::Reference(_))
        && !context.is_runtime()
        && !env.is_pointer(value.ty())
        && (!env.is_reference(value.ty()) || env.is_function(env.referent(value.ty())));
    let value = match contents {
        true => emit::comptime::storage::contents(context, &value, span)?,
        false => value,
    };
    let ty = value.ty();
    let allows_escape = value.allows_escape();
    let origin = value.origin().cloned();
    match value.take_kind() {
        HMIRValueKind::Application(application) => {
            let application = application.try_map(|operand| converge(context, operand, span))?;
            return Ok(value::application(context.env(), ty, application)
                .with_escape(allows_escape)
                .with_origin(origin));
        }
        kind @ (HMIRValueKind::Immediate(_)
        | HMIRValueKind::Quote(_)
        | HMIRValueKind::Aggregate(_)
        | HMIRValueKind::Union { .. }
        | HMIRValueKind::Staged(_)) => {
            return Ok(HMIRValue::new(ty, kind)
                .with_escape(allows_escape)
                .with_origin(origin));
        }
        _ => {}
    }
    let subject = match context.env().is_reference(ty) {
        true => ("a reference to compile-time storage", "an exported value"),
        false => (
            "the address of compile-time storage",
            "the result of a compile-time expression",
        ),
    };
    let subject = (subject.0.into(), subject.1.into());
    Err(hmir_error(span, &typecheck::INVALID_CONTEXT, subject))
}

pub(crate) fn independent(
    context: &mut LocalLoweringContext,
    value: HMIRValue,
    destination: &str,
    span: &TokenRange,
) -> CHLResult<HMIRImmediate> {
    HMIRImmediate::independent(context.env(), value).map_err(|value| {
        let description = if types::contextual(context.env(), value.ty()) {
            format!(
                "contextual value of type '{}'",
                types::name(context.env(), value.ty())
            )
        } else {
            "a value that depends on the caller's runtime context".into()
        };
        let subject = (description, destination.into());
        let error = hmir_error(span, &typecheck::INVALID_CONTEXT, subject);
        let Some((source, local)) = runtime_capture(&value) else {
            return error;
        };
        let unit = context.unit(source);
        let body = unit.body(local.body()).expect("a captured local has a body");
        let local = body.local(local);
        let note = match local.name() {
            Some(name) => format!("runtime binding '{name}' captured here"),
            None => "runtime binding captured here".into(),
        };
        error.with_note(note, Some(local.span()))
    })
}

fn runtime_capture(value: &HMIRValue) -> Option<(HMIRUnitID, HMIRLocalID)> {
    match value.kind() {
        HMIRValueKind::Aggregate(fields) => fields.iter().find_map(runtime_capture),
        HMIRValueKind::Union { payload, .. } => runtime_capture(payload),
        HMIRValueKind::Quote(quote) => {
            let quote = quote.get();
            let (&local, value) = quote
                .captures()
                .iter()
                .filter(|(_, value)| !matches!(value.kind(), HMIRValueKind::Immediate(_)))
                .min_by_key(|(local, _)| local.index())?;
            runtime_capture(value).or(Some((quote.source(), local)))
        }
        HMIRValueKind::Application(application) => {
            runtime_capture(&application.callee)
                .or_else(|| application.args.iter().flatten().find_map(runtime_capture))
        }
        _ => None,
    }
}

pub(crate) fn known(context: &mut LocalLoweringContext, value: &HMIRValue) -> Option<HMIRValue> {
    let span = TokenRange::internal();
    let value = match value.kind() {
        HMIRValueKind::Reference(_) if context.is_comptime() => {
            emit::storage::read(context, value, &span).ok()?
        }
        _ => value.clone(),
    };
    converge(context, value, &span).ok()
}

// The known values of the visible locals, including those a detached context only binds placeholders for
pub(crate) fn inputs(context: &mut LocalLoweringContext) -> Vec<(HMIRLocalID, HMIRValue)> {
    context
        .visible_locals()
        .into_iter()
        .filter_map(|(local, value)| {
            let frozen = match context.context() {
                FnContext::Runtime(runtime) => runtime.frozen(local).cloned(),
                FnContext::Comptime(_) => None,
            };
            Some((local, known(context, &value).or(frozen)?))
        })
        .collect()
}
