mod defer;
mod exit;
mod label;
mod loops;
mod matching;
mod switch;

pub(crate) use defer::closing;
pub(crate) use exit::{eval_return_operand, fallthrough, return_value};
pub(crate) use label::eval_label;
pub(crate) use loops::{eval_for, eval_while};
pub(crate) use matching::eval_match;
pub(crate) use switch::{eval_case, eval_switch, seek};

use chl_hmir::{
    HMIRBinaryOp, HMIRBodyContext, HMIRControlOp,
    expr::HMIRExprID,
    ty::{HMIRTypeID, HMIRTypeKind, PointerKind, aggregate::HMIRTypeSemantics, context::HMIRTypeContext, intrinsic::HMIRIntWidth},
};
use chl_mir::{MIRBasicBlockID, MIRValue};
use chl_tokens::TokenRange;

use crate::{
    emit,
    env::function::{FnContext, LocalLoweringContext, Permission},
    eval::{
        EvalResult,
        binding::eval_scoped,
        coerce, eval, eval_expected, staged,
        flow::{self, ComptimeStop, Evaluation},
        storage,
        types::{self, alike},
    },
    value::{self, HMIRValue},
};

pub(crate) fn eval_control(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    control: &HMIRControlOp,
    expected: Option<HMIRTypeID>,
) -> EvalResult<Evaluation<HMIRValue>> {
    match control {
        HMIRControlOp::Return(value) => exit::eval_return(context, body, span, *value),
        HMIRControlOp::Yield(value) => exit::eval_yield(context, body, span, *value),
        HMIRControlOp::Break => exit::eval_loop_exit(context, span, ComptimeStop::Break),
        HMIRControlOp::Continue => exit::eval_loop_exit(context, span, ComptimeStop::Continue),
        HMIRControlOp::Goto(name) => label::eval_goto(context, span, name),
        HMIRControlOp::IndirectGoto(target) => {
            label::eval_indirect_goto(context, body, span, *target)
        }
        HMIRControlOp::LabelAddress { function, name } => {
            label::eval_label_address(context, span, *function, name)
        }
        HMIRControlOp::Defer(operand) => defer::eval_defer(context, body, span, *operand),
        HMIRControlOp::Unsafe(operand) => {
            let expectations = context.expectations().permitting(Permission::Unsafe);
            flow::scoped(context, expectations, |context| {
                eval_expected(context, body, *operand, expected)
            })
        }
        HMIRControlOp::Escape(operand) => {
            let expectations = context.expectations().allowing_escape();
            flow::scoped(context, expectations, |context| {
                eval_expected(context, body, *operand, expected)
            })?
            .map(context, |context, value| {
                let allowed = staged::is_code(context, value.ty());
                Ok(value.with_escape(allowed))
            })
        }
        HMIRControlOp::Unreachable => todo!("HMIRControlOp::Unreachable"),
    }
}

pub(crate) fn eval_if(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    condition: HMIRExprID,
    then_branch: HMIRExprID,
    else_branch: Option<HMIRExprID>,
    expected: Option<HMIRTypeID>,
) -> EvalResult<Evaluation<HMIRValue>> {
    emit::open_scope(context);
    let result = branch(
        context,
        body,
        span,
        condition,
        then_branch,
        else_branch,
        expected,
    );
    closing(context, body, result, span)
}

fn branch(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    condition: HMIRExprID,
    then_branch: HMIRExprID,
    else_branch: Option<HMIRExprID>,
    expected: Option<HMIRTypeID>,
) -> EvalResult<Evaluation<HMIRValue>> {
    match context.context() {
        FnContext::Comptime(_) => {
            let condition = eval_truthy(context, body, body.expr(condition).span(), condition)?.ready()?;

            match (comptime_truth(&condition), else_branch) {
                (true, Some(_)) => eval_scoped(context, body, then_branch, false, expected),
                (false, Some(else_branch)) => {
                    eval_scoped(context, body, else_branch, false, expected)
                }
                (true, None) => {
                    eval_scoped(context, body, then_branch, false, None)?.ready()?;
                    Ok(Evaluation::Ready(value::unit(context.env())))
                }
                (false, None) => Ok(Evaluation::Ready(value::unit(context.env()))),
            }
        }
        FnContext::Runtime(_) => {
            let then_block = emit::runtime::flow::block(context, "if.then");
            let merge_block = emit::runtime::flow::block(context, "if.merge");

            let else_block = match else_branch {
                Some(_) => emit::runtime::flow::block(context, "if.else"),
                None => merge_block,
            };

            let declared = context.runtime().declared_places();
            let condition = eval_condition(context, body, condition)?.ready()?;
            emit::runtime::flow::branch(context, condition, then_block, else_block, span);

            emit::runtime::flow::switch_to(context, then_block);
            let place = else_branch.is_some();
            let expected = else_branch.and(expected);
            let then_expr =
                flow::catch_diverged(eval_scoped(context, body, then_branch, place, expected))?;
            let span = span.clone();

            then_expr.chain(
                context,
                body,
                expected,
                |_| None,
                move |context, body, then, expected| {
                    if let Some(else_branch) = else_branch {
                        let mut arms = Vec::from_iter(
                            then.map(|value| (emit::runtime::flow::current_block(context), value)),
                        );

                        emit::runtime::flow::switch_to(context, else_block);
                        flow::catch_diverged(eval_scoped(
                            context,
                            body,
                            else_branch,
                            true,
                            expected,
                        ))?
                        .try_complete(context, body, expected)?
                        .and_then(
                            context,
                            body,
                            move |context, _, otherwise| {
                                arms.extend(otherwise.map(|value| {
                                    (emit::runtime::flow::current_block(context), value)
                                }));
                                let place = context.runtime().declared_places() == declared;
                                merge(context, arms, place, None, &span)
                            })
                    } else {
                        emit::runtime::flow::jump(context, merge_block, &span);
                        emit::runtime::flow::switch_to(context, merge_block);
                        Ok(Evaluation::Ready(value::unit(context.env())))
                    }
                },
            )
        }
    }
}

// Joins the values that reach a merge point. Arms that may still be places join as one when they all designate
// places of the same type, as a C++ conditional does; otherwise every arm is read as a value first
pub(crate) fn merge(
    context: &mut LocalLoweringContext,
    mut arms: Vec<(MIRBasicBlockID, HMIRValue)>,
    place: bool,
    expected: Option<HMIRTypeID>,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    if arms.is_empty() {
        return flow::diverged();
    }
    let merge = emit::runtime::flow::block(context, "if.merge");
    let ty = match expected {
        Some(ty) => (!context.env().is_void(ty)).then_some(ty),
        None => {
            let ty = merged_type(context, &arms, span);
            let keep_place = place
                && ty.is_some_and(|ty| {
                    let env = context.env();
                    env.is_reference(ty)
                        && arms
                            .iter()
                            .all(|(_, value)| alike(env, ty, value.ty(), true))
                });
            if keep_place {
                ty
            } else {
                for (block, value) in &mut arms {
                    emit::runtime::flow::switch_to(context, *block);
                    *value = coerce::promotion::std_rvalue(context, value.clone(), span)?;
                    *block = emit::runtime::flow::current_block(context);
                }
                merged_type(context, &arms, span)
            }
        }
    };
    let result = match ty {
        Some(ty) => Some(emit::storage::scratch(context, ty, span)?),
        None => None,
    };
    for (block, value) in arms {
        emit::runtime::flow::switch_to(context, block);
        if let Some((ty, result)) = ty.zip(result.as_ref()) {
            let value = coerce::implicit::standard(context, value, ty, span)?;
            storage::initialize(context, result, Some(&value), span)?;
        }
        emit::runtime::flow::jump(context, merge, span);
    }
    emit::runtime::flow::switch_to(context, merge);
    let result = match result {
        Some(result) => read_scratch(context, &result, span)?,
        None => value::unit(context.env()),
    };
    Ok(Evaluation::Ready(result))
}

fn read_scratch(
    context: &mut LocalLoweringContext,
    scratch: &HMIRValue,
    span: &TokenRange,
) -> chl_log::CHLResult<HMIRValue> {
    let value = emit::storage::read(context, scratch, span)?;
    let place = value::as_place(scratch).expect("scratch storage has a place");
    storage::drop(context, place, span)?;
    Ok(value)
}

fn merged_type(
    context: &mut LocalLoweringContext,
    arms: &[(MIRBasicBlockID, HMIRValue)],
    span: &TokenRange,
) -> Option<HMIRTypeID> {
    let mut merged: Option<HMIRTypeID> = None;
    for (_, value) in arms {
        let ty = value.ty();
        if context.env().is_void(ty) {
            return None;
        }
        merged = Some(match merged {
            None => ty,
            Some(current) if alike(context.env(), current, ty, true) => current,
            Some(current) => {
                let left = types::qualify::value(context, current, span);
                let right = types::qualify::value(context, ty, span);
                let env = context.env();
                match (env.pointer_inner(left), env.pointer_inner(right)) {
                    (Some(lhs), Some(rhs))
                        if env.is_str(lhs) && env.is_str(rhs)
                            && env.pointer_kind(left) == Some(PointerKind::Ref)
                            && env.pointer_kind(right) == Some(PointerKind::Ref)
                            && env.strong_identifier(lhs).is_none()
                            && env.strong_identifier(rhs).is_none() =>
                    {
                        let (lhs, rhs) = (env.semantics(lhs), env.semantics(rhs));
                        let qualifiers = HMIRTypeSemantics {
                            constant: lhs.constant || rhs.constant,
                            volatile: lhs.volatile || rhs.volatile,
                            ..Default::default()
                        };
                        let ty = types::realize(context.env_mut(), HMIRTypeKind::Str(None), span);
                        let ty = types::qualify::specify(context, ty, qualifiers, span);
                        types::pointer(context.env_mut(), ty, PointerKind::Ref, span)
                    }
                    (Some(left), Some(right)) => coerce::pointer(context, left, right, span),
                    _ => coerce::promotion::common(context, current, ty, span).unwrap_or(current),
                }
            }
        });
    }
    merged
}

pub(super) fn comptime_truth(condition: &HMIRValue) -> bool {
    value::as_int(condition).expect("a comptime condition reads as an integer constant") != 0
}

fn eval_condition(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    condition: HMIRExprID,
) -> EvalResult<Evaluation<MIRValue>> {
    let span = body.expr(condition).span();
    let value = eval_truthy(context, body, span, condition)?.ready()?;
    Ok(Evaluation::Ready(emit::runtime::value(
        context, &value, span,
    )?))
}

fn eval_truthy(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    operand: HMIRExprID,
) -> EvalResult<Evaluation<HMIRValue>> {
    let value = eval(context, body, operand)?.ready()?;
    Ok(Evaluation::Ready(coerce::condition(context, value, span)?))
}

pub(crate) fn eval_short_circuit(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    op: HMIRBinaryOp,
    lhs: HMIRExprID,
    rhs: HMIRExprID,
) -> EvalResult<Evaluation<HMIRValue>> {
    let left = eval_truthy(context, body, span, lhs)?.ready()?;
    let or = op == HMIRBinaryOp::LOr;
    if !context.is_runtime() {
        return match comptime_truth(&left) == or {
            true => Ok(Evaluation::Ready(left)),
            false => eval_truthy(context, body, span, rhs),
        };
    }

    let condition = emit::runtime::value(context, &left, span)?;
    let rhs_block = emit::runtime::flow::block(context, "logical.rhs");
    let short_block = emit::runtime::flow::block(context, "logical.short");
    let merge = emit::runtime::flow::block(context, "logical.merge");
    match or {
        true => emit::runtime::flow::branch(context, condition, short_block, rhs_block, span),
        false => emit::runtime::flow::branch(context, condition, rhs_block, short_block, span),
    }

    emit::runtime::flow::switch_to(context, rhs_block);
    let right = flow::catch_diverged(eval_truthy(context, body, span, rhs))?.ready()?;
    let ty = types::int(context.env_mut(), HMIRIntWidth::I1, false, span);
    let result = emit::storage::scratch(context, ty, span)?;
    if let Some(right) = right {
        storage::initialize(context, &result, Some(&right), span)?;
        emit::runtime::flow::jump(context, merge, span);
    }

    emit::runtime::flow::switch_to(context, short_block);
    storage::initialize(context, &result, Some(&left), span)?;
    emit::runtime::flow::jump(context, merge, span);
    emit::runtime::flow::switch_to(context, merge);
    Ok(Evaluation::Ready(read_scratch(context, &result, span)?))
}
