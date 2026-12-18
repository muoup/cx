pub(crate) mod deduce;
pub(crate) mod flow;
pub(crate) mod storage;
pub(crate) mod symbol;

mod expr;
mod subject;

pub(crate) use expr::{
    aggregate, arithmetic, binding, call, coerce, comptime, control, name, place, staged, types,
};
pub(crate) use flow::EvalResult;

use chl_hmir::{
    HMIRBodyContext, HMIRBuiltinOp, HMIROp, HMIRStageOp, HMIRTempOp,
    expr::{HMIRExprID, HMIRExprKind},
    ty::{Contextuality, HMIRExprTypeKind, HMIRNominal, HMIRTypeID},
};
use chl_log::{CHLResult, catalogue::mir};

use crate::{
    emit,
    env::{
        function::{FnContext, LocalLoweringContext},
        resolver::NominalSite,
    },
    eval::flow::Evaluation,
    log::hmir_error,
    value::HMIRValue,
};

pub(crate) fn eval(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    id: HMIRExprID,
) -> EvalResult<Evaluation<HMIRValue>> {
    eval_expected(context, body, id, None)
}

pub(crate) fn eval_expected(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    id: HMIRExprID,
    expected: Option<HMIRTypeID>,
) -> EvalResult<Evaluation<HMIRValue>> {
    let expr = body.expr(id);
    let span = expr.span();
    let selected = match context.context() {
        FnContext::Comptime(comptime) => comptime.selected_case(),
        FnContext::Runtime(_) => None,
    };
    let result = match expr.kind() {
        _ if let Some(selected) = selected => control::seek(context, body, id, selected),
        HMIRExprKind::Literal(literal) => Ok(Evaluation::Ready(expr::eval_literal(
            context, span, literal,
        ))),
        HMIRExprKind::Type(ty) if let Some(element) = types::hole_bounded(body, ty) => {
            deduce::hole_bound(context, body, ty, element, span)
        }
        HMIRExprKind::BindType { .. } => {
            let aggregate = types::aggregate(body, id).expect("a bound type defines an aggregate");
            let ty = types::define_aggregate(context, body, aggregate, None)?;
            deduce::type_result(context, ty, span)
        }
        HMIRExprKind::Type(ty)
            if let HMIRExprTypeKind::Nominal(HMIRNominal::Strong(inner)) = ty.kind() =>
        {
            let inner = eval_type(context, body, *inner)?.description()?;
            let span = span.clone();
            inner.and_then(context, body, move |context, _, inner| {
                let site = NominalSite {
                    unit: context.source(),
                    expression: id,
                    specialization: context.nominal_scope(),
                    inner,
                };
                let ty = context.env_mut().resolver_mut().nominal_at(site, &span);
                deduce::type_result(context, ty, &span)
            })
        }
        HMIRExprKind::Type(ty) => {
            let ty = types::construct_type(context, body, ty, None)?;
            let ty = types::instantiate(context.env_mut(), ty, Contextuality::Contextual, span)?;
            deduce::type_result(context, ty, span)
        }
        HMIRExprKind::Local(local) => binding::eval_local(context, body, span, *local),
        HMIRExprKind::Let { local, initializer } => {
            binding::eval_let(context, body, span, *local, *initializer)
        }
        HMIRExprKind::Assign { target, op, value } => {
            place::eval_assign(context, body, span, *target, *op, *value)
        }
        HMIRExprKind::Block {
            statements,
            scoped,
            yields,
        } => binding::eval_block(context, body, span, statements, *scoped, *yields, expected),

        HMIRExprKind::If {
            condition,
            then_branch,
            else_branch,
        } => control::eval_if(
            context,
            body,
            span,
            *condition,
            *then_branch,
            *else_branch,
            expected,
        ),
        HMIRExprKind::While {
            condition,
            body: loop_body,
            pre_eval,
        } => control::eval_while(context, body, span, *condition, *loop_body, None, *pre_eval),
        HMIRExprKind::For {
            init,
            condition,
            increment,
            body: loop_body,
        } => control::eval_for(
            context, body, span, *init, *condition, *increment, *loop_body,
        ),
        HMIRExprKind::Switch {
            condition,
            body: switch_body,
        } => control::eval_switch(context, body, span, *condition, *switch_body),
        HMIRExprKind::Case {
            body: statement, ..
        } => control::eval_case(context, body, id, *statement),
        HMIRExprKind::Match {
            scrutinee,
            subject,
            arms,
        } => control::eval_match(context, body, span, *scrutinee, *subject, arms, expected),
        HMIRExprKind::Label {
            name,
            body: statement,
        } => control::eval_label(context, body, span, name, *statement),

        HMIRExprKind::Op(op) => match op {
            HMIROp::BuiltinOp(op) => match op {
                HMIRBuiltinOp::BinOp { op, ty, lhs, rhs } => {
                    arithmetic::eval_binary(context, body, span, *op, *ty, *lhs, *rhs)
                }
                HMIRBuiltinOp::UnOp { op, ty, operand } => {
                    arithmetic::eval_unary(context, body, span, *op, *ty, *operand)
                }
                HMIRBuiltinOp::LAnd { lhs, rhs } => {
                    control::eval_short_circuit(context, body, span, false, *lhs, *rhs)
                }
                HMIRBuiltinOp::LOr { lhs, rhs } => {
                    control::eval_short_circuit(context, body, span, true, *lhs, *rhs)
                }
                HMIRBuiltinOp::LNot(operand) => {
                    arithmetic::eval_lnot(context, body, span, *operand)
                }
                HMIRBuiltinOp::Coerce {
                    mode,
                    value,
                    target,
                } => coerce::eval_coerce(context, body, span, *mode, *value, *target),
                HMIRBuiltinOp::EnumMember { value, target } => {
                    symbol::eval_enum_member(context, body, span, *value, *target)
                }
                HMIRBuiltinOp::AddressOf { operand, kind } => {
                    place::eval_address_of(context, body, span, *operand, *kind)
                }
                HMIRBuiltinOp::Dereference(pointer) => {
                    place::eval_dereference(context, body, span, *pointer)
                }
                HMIRBuiltinOp::SizeOf(_)
                | HMIRBuiltinOp::AlignOf(_)
                | HMIRBuiltinOp::OffsetOf { .. } => {
                    types::eval_layout(context, body, span, op)
                }
            },
            HMIROp::ControlOp(control) => {
                control::eval_control(context, body, span, control, expected)
            }
            HMIROp::OwnershipOp(op) => place::eval_ownership(context, body, span, op),
            HMIROp::TypeOp(op) => types::query::eval_type_op(context, body, span, op),
            HMIROp::AggregateOp(aggregate) => {
                aggregate::eval_aggregate(context, body, span, aggregate)
            }
            HMIROp::StageOp(stage) => match stage {
                HMIRStageOp::Quote {
                    params,
                    body: root,
                    qualifier,
                } => staged::eval_quote(context, body, params, *root, *qualifier, span, expected),
                HMIRStageOp::Reify { signature, value } => {
                    staged::eval_reify(context, body, span, *signature, *value)
                }
                HMIRStageOp::Escape(operand) => {
                    let expectations = context.expectations().allowing_escape();
                    flow::scoped(context, expectations, |context| {
                        eval_expected(context, body, *operand, expected)
                    })?
                    .map(context, |context, value| {
                        let allowed = staged::is_code(context, value.ty());
                        Ok(value.with_escape(allowed))
                    })
                }
            },
            HMIROp::InternalOp(internal) => {
                expr::intrinsic::eval_internal(context, body, span, internal)
            }
            HMIROp::VAOp(va) => expr::intrinsic::eval_va(context, body, span, va),
            HMIROp::TempOp(HMIRTempOp::StrConcat { lhs, rhs }) => {
                expr::string::concat(context, body, span, *lhs, *rhs)
            }
        },

        HMIRExprKind::Def(def) => name::eval_def(context, span, *def),
        HMIRExprKind::Name { name, tag } => name::eval_name(context, span, name, *tag),
        HMIRExprKind::ScopeAccess { base, member } => {
            name::eval_scope_access(context, body, span, *base, member)
        }
        HMIRExprKind::Piped(value) => eval_expected(context, body, *value, expected),
        HMIRExprKind::Call {
            callee,
            args,
            named,
        } => call::eval_call(context, body, span, *callee, args, named),

        HMIRExprKind::Hole(_) => deduce::eval_hole(context, span),
        HMIRExprKind::Comptime(inner) => comptime::explicit(context, body, *inner, span, expected),
    }?;

    let finish = move |context: &mut LocalLoweringContext, value: HMIRValue| match context.context()
    {
        FnContext::Runtime(runtime) if runtime.is_terminated() => flow::diverged(),
        FnContext::Runtime(_) => {
            emit::runtime::record_expr(context, id, &value);
            Ok(Evaluation::Ready(value))
        }
        FnContext::Comptime(_) => Ok(Evaluation::Ready(value)),
    };
    match result {
        Evaluation::Ready(value) => finish(context, value),
        Evaluation::Incomplete(_) => result.chain(
            context,
            body,
            None,
            |value| Some(value.clone()),
            move |context, _, value, _| finish(context, value),
        ),
    }
}

pub(crate) fn eval_annotation(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    id: HMIRExprID,
) -> EvalResult<Evaluation<HMIRTypeID>> {
    if body.is_polymorphic_type(id)
        && let HMIRExprKind::Type(ty) = body.expr(id).kind()
    {
        return Ok(Evaluation::Ready(types::construct_type(
            context, body, ty, None,
        )?));
    }
    eval_type(context, body, id)
}

pub(crate) fn eval_type(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    id: HMIRExprID,
) -> EvalResult<Evaluation<HMIRTypeID>> {
    let span = body.expr(id).span();
    if context.is_runtime() {
        return comptime::frozen(context, span, |child| eval_type(child, body, id));
    }
    match eval(context, body, id)
        .and_then(|value| deduce::described_type(context, body, value, span))
    {
        Err(flow::EvalExit::Stop(_)) => {
            Err(hmir_error(span, &mir::COMPTIME_CONTROL_ESCAPE, ()).into())
        }
        result => result,
    }
}

pub(crate) fn eval_comptime(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    expr: HMIRExprID,
    expected: Option<HMIRTypeID>,
) -> CHLResult<HMIRValue> {
    flow::top(comptime::freeze(context, body, expr, expected))
}
