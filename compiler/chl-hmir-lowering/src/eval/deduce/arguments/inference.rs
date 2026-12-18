use chl_hmir::{
    HMIRBodyContext, HMIRFunctionStage, HMIROp, HMIRStageOp,
    body::HMIRLocalID,
    expr::{HMIRExprID, HMIRExprKind},
    ty::{HMIRExprTypeKind, HMIRTypeID, HMIRTypeKind, context::HMIRTypeContext},
};
use chl_log::{
    CHLResult,
    catalogue::{mir, typecheck},
};
use chl_tokens::TokenRange;

use crate::{
    env::function::LocalLoweringContext,
    eval::{
        EvalResult,
        binding::UnavailableLocal,
        call::dependent::{Frame, specialize_callback},
        comptime, eval, eval_type,
        flow::{self, EvalExit, Evaluation},
        staged, subject, types,
    },
    log::hmir_error,
    value::HMIRValue,
};

use super::{Deduction, Form, Input, bind, matching::unify, pattern_text};

pub(crate) fn infer_from_types(
    deduction: &mut Deduction,
    context: &mut LocalLoweringContext,
    frame: &mut Frame,
    types: impl IntoIterator<Item = (usize, HMIRTypeID)>,
    span: &TokenRange,
) -> CHLResult<Option<Vec<Option<HMIRValue>>>> {
    let function = deduction.function;
    let body = function.body();
    let params = function.signature().params();
    for (index, ty) in types {
        let form = Form::new(body, *params[index].ty());
        unify(deduction, context, frame, form, ty, span)?;
    }
    if deduction
        .slots
        .values()
        .any(|slot| slot.evidence.is_none() && slot.candidates.is_empty())
    {
        return Ok(None);
    }
    let mut values = vec![None; params.len()];
    flow::boundary(bind(deduction, context, Some(frame), body, &mut values, span))?;
    Ok(deduction.first_open().is_none().then_some(values))
}

#[allow(clippy::too_many_arguments)]
pub(crate) fn infer(
    deduction: &mut Deduction,
    context: &mut LocalLoweringContext,
    frame: &mut Frame,
    body: &HMIRBodyContext,
    args: &[Option<HMIRExprID>],
    values: &mut [Option<HMIRValue>],
    from: usize,
    span: &TokenRange,
) -> EvalResult<()> {
    let function = deduction.function;
    let mut closures = Vec::new();
    let mut templates = Vec::new();
    for (index, arg) in args.iter().enumerate().skip(from) {
        let Some(arg) = arg.filter(|_| !deduction.is_open(index)) else {
            continue;
        };
        if let Some(closure) = closure(body, arg) {
            closures.push((index, closure));
        } else if let Some((actual, callback)) = try_actual_type(context, body, arg)? {
            let actual = frame.input(context, index, actual);
            let form = Form {
                argument: true,
                eta: callback.is_some(),
                ..Form::new(function.body(), *function.signature().params()[index].ty())
            };
            let span = body.expr(arg).span();
            deduction.inputs.insert(
                index,
                Input { ty: actual, span: span.clone() },
            );
            if let Some(callback) = callback
                && let HMIRTypeKind::Function { signature, .. } =
                    context.env().resolve_kind(context.env().referent(actual))
                && signature.params().iter().any(|param| param.comptime())
            {
                templates.push((form, callback, span.clone()));
            }
            unify(deduction, context, frame, form, actual, span).map_err(|error| {
                if error.code() == typecheck::CONFLICTING_DEDUCTIONS.code
                    && let Some(pattern) = pattern_text(form.body.expr(form.expr).span())
                {
                    let actual = types::name(context.env(), actual);
                    error.with_note(format!("matching type '{actual}' against '{pattern}'"), None)
                } else {
                    error
                }
            })?;
        }
    }
    bind(deduction, context, Some(frame), body, values, span)?;
    for (form, callback, location) in templates {
        infer_template(deduction, context, frame, form, callback, &location)?;
        bind(deduction, context, Some(frame), body, values, span)?;
    }
    for (index, (params, root)) in closures {
        infer_closure(
            deduction, context, frame, body, values, index, params, root, span,
        )?;
        bind(deduction, context, Some(frame), body, values, span)?;
    }
    Ok(())
}

fn infer_template(
    deduction: &mut Deduction,
    context: &mut LocalLoweringContext,
    frame: &mut Frame,
    form: Form<'_>,
    callback: HMIRValue,
    span: &TokenRange,
) -> CHLResult<()> {
    let HMIRExprKind::Type(ty) = form.body.expr(form.expr).kind() else {
        return Ok(());
    };
    let HMIRExprTypeKind::Function { signature, .. } = ty.kind() else {
        return Ok(());
    };
    if signature.stage() != HMIRFunctionStage::Comptime {
        return Ok(());
    }
    let mut params = Vec::with_capacity(signature.params().len());
    for param in signature.params() {
        let Some(ty) = try_probe(context, frame, form.at(*param.ty()), span, eval_type)? else {
            return Ok(());
        };
        params.push(staged::unlift(context.env(), ty));
    }
    if let Some((signature, _)) = specialize_callback(context, callback, &params, span)? {
        let ty = types::callable(context.env_mut(), signature, span);
        unify(deduction, context, frame, form, ty, span)?;
    }
    Ok(())
}

#[allow(clippy::too_many_arguments)]
fn infer_closure(
    deduction: &mut Deduction,
    context: &mut LocalLoweringContext,
    frame: &mut Frame,
    body: &HMIRBodyContext,
    values: &mut [Option<HMIRValue>],
    index: usize,
    params: &[HMIRLocalID],
    root: HMIRExprID,
    span: &TokenRange,
) -> EvalResult<()> {
    let function = deduction.function;
    let form = *function.signature().params()[index].ty();
    let HMIRExprKind::Type(ty) = function.body().expr(form).kind() else {
        return Ok(());
    };
    let HMIRExprTypeKind::Function { signature, .. } = ty.kind() else {
        return Ok(());
    };
    if signature.params().len() != params.len() {
        return Ok(());
    }

    let quote = staged::closure(context, body, params, root)?;
    let declared = staged::declared(context, &quote, None)?;
    for (declared, param) in declared.iter().zip(signature.params()) {
        if let Some(ty) = *declared {
            let form = Form::new(function.body(), *param.ty());
            let ty = if frame.lift.is_some() { staged::unlift(context.env(), ty) } else { ty };
            unify(deduction, context, frame, form, ty, span)?;
        }
    }
    bind(deduction, context, Some(frame), body, values, span)?;

    let result_form = Form::new(function.body(), *signature.return_type());
    let references = staged::references(result_form.body, result_form.expr);
    if !deduction
        .slots
        .keys()
        .any(|&index| references.contains(&function.params()[index]))
    {
        return Ok(());
    }

    let mut expected = Vec::with_capacity(params.len());
    for (declared, param) in declared.into_iter().zip(signature.params()) {
        let form = Form::new(function.body(), *param.ty());
        let ty = match declared {
            Some(ty) => ty,
            None => {
                let Some(ty) = try_probe(context, frame, form, span, eval_type)? else {
                    return Ok(());
                };
                ty
            }
        };
        expected.push(ty);
    }

    let types: Vec<_> = staged::declared(context, &quote, Some(&expected))?
        .into_iter()
        .zip(expected)
        .map(|(declared, expected)| declared.unwrap_or(expected))
        .collect();
    let Some(mut result) = staged::synthesize(context, &quote, &types, None, span)?
        .standing()
        .copied()
    else {
        return Ok(());
    };
    if staged::ordinary(context, &quote, &types) {
        result = types::qualify::value(context, result, span);
        if signature.stage() == HMIRFunctionStage::Comptime {
            result = staged::lift(context.env_mut(), result, span)?;
        }
    }
    if frame.lift.is_some() {
        result = staged::unlift(context.env(), result);
    }
    unify(deduction, context, frame, result_form, result, span)?;
    Ok(())
}

pub(super) fn try_probe<T: Clone>(
    context: &mut LocalLoweringContext,
    frame: &mut Frame,
    form: Form<'_>,
    span: &TokenRange,
    evaluate: impl FnOnce(
        &mut LocalLoweringContext,
        &HMIRBodyContext,
        HMIRExprID,
    ) -> EvalResult<Evaluation<T>>,
) -> CHLResult<Option<T>> {
    let params = frame.params();
    frame.enter(context, span, |child| {
        let source = form.source.unwrap_or_else(|| child.source());
        let result = child.relocated(source, |child| evaluate(child, form.body, form.expr));
        match result {
            Ok(Evaluation::Ready(value)) => Ok(Some(value)),
            Ok(pending) => Ok(pending.standing().cloned()),
            Err(EvalExit::Diagnostic(error)) => {
                if error.message_as::<UnavailableLocal>().is_some_and(|missing| {
                    missing.evaluation == child.evaluation() && params.contains(&missing.local)
                }) {
                    Ok(None)
                } else {
                    Err(error)
                }
            }
            Err(EvalExit::Stop(_)) => Err(hmir_error(
                form.body.expr(form.expr).span(),
                &mir::COMPTIME_CONTROL_ESCAPE,
                (),
            )),
        }
    })
}

fn closure(body: &HMIRBodyContext, mut arg: HMIRExprID) -> Option<(&[HMIRLocalID], HMIRExprID)> {
    while let HMIRExprKind::Piped(inner) = body.expr(arg).kind() {
        arg = *inner;
    }
    match body.expr(arg).kind() {
        HMIRExprKind::Op(HMIROp::StageOp(HMIRStageOp::Quote { params, body, .. }))
            if !params.is_empty() =>
        {
            Some((params, *body))
        }
        _ => None,
    }
}

fn try_actual_type(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    mut arg: HMIRExprID,
) -> EvalResult<Option<(HMIRTypeID, Option<HMIRValue>)>> {
    let mut quoted = false;
    loop {
        match body.expr(arg).kind() {
            HMIRExprKind::Piped(inner) => {
                quoted = true;
                arg = *inner;
            }
            HMIRExprKind::Op(HMIROp::StageOp(HMIRStageOp::Quote {
                params,
                body: inner,
                qualifier,
            })) if params.is_empty() => {
                let span = body.expr(arg).span();
                let quote = staged::closure(context, body, params, *inner)?;
                let result = staged::synthesize(context, &quote, &[], None, span)?;
                let Some(&ty) = result.standing() else { return Ok(None) };
                let mode = staged::quote_mode(context, &quote, *qualifier, span)?;
                let ty = staged::code_type(context.env_mut(), ty, mode, span)?;
                return Ok(Some((ty, None)));
            }
            HMIRExprKind::Hole(_) | HMIRExprKind::Op(HMIROp::StageOp(HMIRStageOp::Quote { .. })) => {
                return Ok(None);
            }
            _ => break,
        }
    }
    let mut callback = None;
    let span = body.expr(arg).span();
    let ty = subject::typed(context, span, true, |child| {
        let evaluation = eval(child, body, arg)?;
        if !quoted
            && let Some(value) = evaluation.standing()
            && let HMIRTypeKind::Function { signature, .. } =
                child.env().resolve_kind(child.env().referent(value.ty()))
            && signature.stage() == HMIRFunctionStage::Runtime
        {
            callback = comptime::known(child, value);
        }
        Ok(evaluation)
    })?;
    Ok(ty.standing().map(|ty| (*ty, callback)))
}
