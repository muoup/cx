use chl_hmir::{
    HMIRBinaryOp, HMIRBodyContext, HMIROp, HMIRStageOp, HMIRUnaryOp,
    expr::{HMIRExprID, HMIRExprKind},
    ty::{HMIRTypeID, HMIRTypeKind, context::HMIRTypeContext, intrinsic::HMIRIntWidth},
};
use chl_log::{CHLResult, catalogue::typecheck, error::CHLError};
use chl_tokens::TokenRange;

use crate::{
    emit::{
        self, intrinsics,
        op::{
            FloatBinaryOp, FloatOp, IntBinaryOp, IntOp, IntUnaryOp, PointerCompareOp,
            PointerOffsetOp, PointerOp,
        },
    },
    env::{
        function::{LocalLoweringContext, memory::layout},
        resolver::demand,
    },
    eval::{EvalResult, call, coerce, eval, eval_type, expr, flow::Evaluation, staged, types},
    log::hmir_error,
    value::{self, HMIRValue},
};

pub(crate) fn eval_operand(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    expr: HMIRExprID,
) -> EvalResult<Evaluation<HMIRValue>> {
    let operand = body.expr(expr);
    if matches!(
        operand.kind(),
        HMIRExprKind::Op(HMIROp::StageOp(HMIRStageOp::Quote {
            qualifier: Some(_),
            ..
        }))
    ) {
        return Err(staged::direct_emit(operand.span()).into());
    }
    let span = span.clone();

    eval(context, body, expr)?.map(context, move |context, value| {
        coerce::promotion::operand(context, value, &span)
    })
}

fn eval_target(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    ty: HMIRExprID,
) -> EvalResult<Option<HMIRTypeID>> {
    match body.expr(ty).kind() {
        HMIRExprKind::Hole(_) => Ok(None),
        _ => Ok(Some(eval_type(context, body, ty)?.ready()?)),
    }
}

fn is_comparison(op: HMIRBinaryOp) -> bool {
    matches!(
        op,
        HMIRBinaryOp::Eq
            | HMIRBinaryOp::Neq
            | HMIRBinaryOp::Lt
            | HMIRBinaryOp::Le
            | HMIRBinaryOp::Gt
            | HMIRBinaryOp::Ge
    )
}

fn is_integral_only(op: HMIRBinaryOp) -> bool {
    matches!(
        op,
        HMIRBinaryOp::Mod
            | HMIRBinaryOp::BAnd
            | HMIRBinaryOp::BOr
            | HMIRBinaryOp::BXor
            | HMIRBinaryOp::LShift
            | HMIRBinaryOp::RShift
    )
}

fn int_op(op: HMIRBinaryOp, signed: bool) -> IntBinaryOp {
    match (op, signed) {
        (HMIRBinaryOp::Add, _) => IntBinaryOp::Add,
        (HMIRBinaryOp::Sub, _) => IntBinaryOp::Sub,
        (HMIRBinaryOp::Mul, true) => IntBinaryOp::SMul,
        (HMIRBinaryOp::Mul, false) => IntBinaryOp::UMul,
        (HMIRBinaryOp::Div, true) => IntBinaryOp::SDiv,
        (HMIRBinaryOp::Div, false) => IntBinaryOp::UDiv,
        (HMIRBinaryOp::Mod, true) => IntBinaryOp::SMod,
        (HMIRBinaryOp::Mod, false) => IntBinaryOp::UMod,
        (HMIRBinaryOp::Eq, _) => IntBinaryOp::Eq,
        (HMIRBinaryOp::Neq, _) => IntBinaryOp::Neq,
        (HMIRBinaryOp::Lt, true) => IntBinaryOp::SLt,
        (HMIRBinaryOp::Lt, false) => IntBinaryOp::ULt,
        (HMIRBinaryOp::Le, true) => IntBinaryOp::SLe,
        (HMIRBinaryOp::Le, false) => IntBinaryOp::ULe,
        (HMIRBinaryOp::Gt, true) => IntBinaryOp::SGt,
        (HMIRBinaryOp::Gt, false) => IntBinaryOp::UGt,
        (HMIRBinaryOp::Ge, true) => IntBinaryOp::SGe,
        (HMIRBinaryOp::Ge, false) => IntBinaryOp::UGe,
        (HMIRBinaryOp::BAnd, _) => IntBinaryOp::BAnd,
        (HMIRBinaryOp::BOr, _) => IntBinaryOp::BOr,
        (HMIRBinaryOp::BXor, _) => IntBinaryOp::BXor,
        (HMIRBinaryOp::LShift, _) => IntBinaryOp::LShift,
        (HMIRBinaryOp::RShift, true) => IntBinaryOp::ARShift,
        (HMIRBinaryOp::RShift, false) => IntBinaryOp::LRShift,
    }
}

fn float_op(op: HMIRBinaryOp) -> FloatBinaryOp {
    match op {
        HMIRBinaryOp::Add => FloatBinaryOp::Add,
        HMIRBinaryOp::Sub => FloatBinaryOp::Sub,
        HMIRBinaryOp::Mul => FloatBinaryOp::Mul,
        HMIRBinaryOp::Div => FloatBinaryOp::Div,
        HMIRBinaryOp::Eq => FloatBinaryOp::Eq,
        HMIRBinaryOp::Neq => FloatBinaryOp::Neq,
        HMIRBinaryOp::Lt => FloatBinaryOp::Lt,
        HMIRBinaryOp::Le => FloatBinaryOp::Le,
        HMIRBinaryOp::Gt => FloatBinaryOp::Gt,
        HMIRBinaryOp::Ge => FloatBinaryOp::Geq,
        _ => unreachable!("'{}' has no floating form", op.path()),
    }
}

fn pointer_op(op: HMIRBinaryOp) -> PointerCompareOp {
    match op {
        HMIRBinaryOp::Eq => PointerCompareOp::Eq,
        HMIRBinaryOp::Neq => PointerCompareOp::Neq,
        HMIRBinaryOp::Lt => PointerCompareOp::Lt,
        HMIRBinaryOp::Le => PointerCompareOp::Leq,
        HMIRBinaryOp::Gt => PointerCompareOp::Gt,
        HMIRBinaryOp::Ge => PointerCompareOp::Geq,
        _ => unreachable!("'{}' has no pointer form", op.path()),
    }
}

fn invalid_binary_operands(
    context: &LocalLoweringContext,
    span: &TokenRange,
    op: HMIRBinaryOp,
    lhs: HMIRTypeID,
    rhs: HMIRTypeID,
) -> CHLError {
    let operands = (
        op.path().into(),
        types::name(context.env(), lhs),
        types::name(context.env(), rhs),
    );
    hmir_error(span, &typecheck::INVALID_BINARY_OPERANDS, operands)
}

fn invalid_operand(
    context: &LocalLoweringContext,
    span: &TokenRange,
    action: String,
    ty: HMIRTypeID,
) -> CHLError {
    let operand = (action, types::name(context.env(), ty));
    hmir_error(span, &typecheck::INVALID_OPERAND, operand)
}

pub(crate) fn eval_binary(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    op: HMIRBinaryOp,
    ty: HMIRExprID,
    lhs: HMIRExprID,
    rhs: HMIRExprID,
) -> EvalResult<Evaluation<HMIRValue>> {
    let target = eval_target(context, body, ty)?;
    let mut lhs = eval_operand(context, body, span, lhs)?.ready()?;
    let mut rhs = eval_operand(context, body, span, rhs)?.ready()?;
    if matches!(op, HMIRBinaryOp::Eq | HMIRBinaryOp::Neq) {
        lhs = call::apply_type(context, body, span, lhs)?.ready()?;
        rhs = call::apply_type(context, body, span, rhs)?.ready()?;
    }
    let target = match target {
        Some(ty) => ty,
        None => deduce_binary_type(context, span, op, &lhs, &rhs)?,
    };
    Ok(Evaluation::Ready(apply_binary(
        context, span, op, target, lhs, rhs,
    )?))
}

pub(crate) fn binary_operands(
    context: &mut LocalLoweringContext,
    span: &TokenRange,
    op: HMIRBinaryOp,
    lhs: HMIRValue,
    rhs: HMIRValue,
) -> CHLResult<HMIRValue> {
    let target = deduce_binary_type(context, span, op, &lhs, &rhs)?;
    apply_binary(context, span, op, target, lhs, rhs)
}

fn deduce_binary_type(
    context: &mut LocalLoweringContext,
    span: &TokenRange,
    op: HMIRBinaryOp,
    lhs: &HMIRValue,
    rhs: &HMIRValue,
) -> CHLResult<HMIRTypeID> {
    let kinds = (
        context.env().resolve_kind(lhs.ty()).clone(),
        context.env().resolve_kind(rhs.ty()).clone(),
    );
    match kinds {
        (HMIRTypeKind::PointerTo { .. }, HMIRTypeKind::Int(_))
            if matches!(op, HMIRBinaryOp::Add | HMIRBinaryOp::Sub) =>
        {
            Ok(lhs.ty())
        }
        (HMIRTypeKind::Int(_), HMIRTypeKind::PointerTo { .. }) if op == HMIRBinaryOp::Add => {
            Ok(rhs.ty())
        }
        (HMIRTypeKind::PointerTo { .. }, HMIRTypeKind::PointerTo { .. })
            if op == HMIRBinaryOp::Sub =>
        {
            Ok(types::int(context.env_mut(), HMIRIntWidth::I64, true, span))
        }
        (
            HMIRTypeKind::PointerTo { inner: left, .. },
            HMIRTypeKind::PointerTo { inner: right, .. },
        ) if is_comparison(op) => Ok(coerce::pointer(context, left, right, span)),
        (HMIRTypeKind::PointerTo { .. }, _) if is_comparison(op) => {
            Ok(types::raw_pointer(context.env_mut(), lhs.ty(), span))
        }
        (_, HMIRTypeKind::PointerTo { .. }) if is_comparison(op) => {
            Ok(types::raw_pointer(context.env_mut(), rhs.ty(), span))
        }
        (HMIRTypeKind::Type(_), HMIRTypeKind::Type(_))
            if matches!(op, HMIRBinaryOp::Eq | HMIRBinaryOp::Neq) =>
        {
            Ok(lhs.ty())
        }
        _ => {
            let rhs_ty = match op {
                HMIRBinaryOp::LShift | HMIRBinaryOp::RShift => lhs.ty(),
                _ => rhs.ty(),
            };
            coerce::promotion::common(context, lhs.ty(), rhs_ty, span)
                .ok_or_else(|| invalid_binary_operands(context, span, op, lhs.ty(), rhs.ty()))
        }
    }
}

fn expect_type(
    context: &LocalLoweringContext,
    value: &HMIRValue,
    span: &TokenRange,
) -> CHLResult<HMIRTypeID> {
    value::as_type(value).ok_or_else(|| {
        let found = format!(
            "expression of type '{}'",
            types::name(context.env(), value.ty())
        );
        hmir_error(span, &typecheck::EXPECTED_TYPE, found)
    })
}

fn apply_binary(
    context: &mut LocalLoweringContext,
    span: &TokenRange,
    op: HMIRBinaryOp,
    target: HMIRTypeID,
    lhs: HMIRValue,
    rhs: HMIRValue,
) -> CHLResult<HMIRValue> {
    match context.env().resolve_kind(target).clone() {
        HMIRTypeKind::Type(_) if matches!(op, HMIRBinaryOp::Eq | HMIRBinaryOp::Neq) => {
            let a = expect_type(context, &lhs, span)?;
            let b = expect_type(context, &rhs, span)?;
            demand::prepare(context.env_mut(), a)?;
            demand::prepare(context.env_mut(), b)?;
            let equal = types::alike(context.env(), a, b, true);
            let result = match op {
                HMIRBinaryOp::Eq => equal,
                HMIRBinaryOp::Neq => !equal,
                _ => unreachable!(),
            };
            let ty = types::int(context.env_mut(), HMIRIntWidth::I1, false, span);
            Ok(value::int(context.env(), result as i128, ty))
        }
        HMIRTypeKind::PointerTo { inner: element, .. }
            if matches!(op, HMIRBinaryOp::Add | HMIRBinaryOp::Sub) =>
        {
            let (ptr, index) = if op == HMIRBinaryOp::Add
                && context.env().is_int(lhs.ty())
                && context.env().is_pointer(rhs.ty())
            {
                (rhs, lhs)
            } else {
                (lhs, rhs)
            };
            let ptr = coerce::implicit::standard(context, ptr, target, span)?;
            if !context.env().is_int(index.ty()) {
                return Err(invalid_binary_operands(
                    context,
                    span,
                    op,
                    ptr.ty(),
                    index.ty(),
                ));
            }
            pointer_offset(context, span, ptr, index, element, op == HMIRBinaryOp::Sub)
        }
        HMIRTypeKind::PointerTo { .. } if is_comparison(op) => {
            let lhs = coerce::implicit::standard(context, lhs, target, span)?;
            let rhs = coerce::implicit::standard(context, rhs, target, span)?;
            let bool_ty = types::int(context.env_mut(), HMIRIntWidth::I1, false, span);
            binary(context, op, &lhs, &rhs, bool_ty, span)
        }
        HMIRTypeKind::Int(_)
            if op == HMIRBinaryOp::Sub
                && context.env().is_pointer(lhs.ty())
                && context.env().is_pointer(rhs.ty()) =>
        {
            let element = context
                .env()
                .pointer_inner(lhs.ty())
                .expect("checked pointer");
            let diff_ty = types::int(context.env_mut(), HMIRIntWidth::I64, true, span);
            let diff = difference(context, &lhs, &rhs, element, diff_ty, span)?;
            coerce::implicit::standard(context, diff, target, span)
        }
        HMIRTypeKind::Int(_) | HMIRTypeKind::Float(_) => {
            if is_integral_only(op) && context.env().is_float(target) {
                return Err(hmir_error(
                    span,
                    &typecheck::FLOATING_OPERAND,
                    op.path().into(),
                ));
            }
            let lhs = coerce::implicit::standard(context, lhs, target, span)?;
            let rhs = coerce::implicit::standard(context, rhs, target, span)?;
            let result = match is_comparison(op) {
                true => types::int(context.env_mut(), HMIRIntWidth::I1, false, span),
                false => target,
            };
            binary(context, op, &lhs, &rhs, result, span)
        }
        _ => Err(invalid_operand(
            context,
            span,
            format!("apply '{}' to", op.path()),
            target,
        )),
    }
}

fn pointer_offset(
    context: &mut LocalLoweringContext,
    span: &TokenRange,
    pointer: HMIRValue,
    index: HMIRValue,
    element: HMIRTypeID,
    subtract: bool,
) -> CHLResult<HMIRValue> {
    let signed =
        matches!(context.env().resolve_kind(index.ty()), HMIRTypeKind::Int(int) if int.signed());
    let offset_ty = types::int(context.env_mut(), HMIRIntWidth::I64, signed, span);
    let index = coerce::implicit::standard(context, index, offset_ty, span)?;
    offset(context, &pointer, &index, element, subtract, span)
}

pub(crate) fn binary(
    context: &mut LocalLoweringContext,
    op: HMIRBinaryOp,
    lhs: &HMIRValue,
    rhs: &HMIRValue,
    result: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let (lhs, rhs) = (lhs.clone(), rhs.clone());
    match context.env().resolve_kind(lhs.ty()) {
        HMIRTypeKind::Int(int) => {
            let op = int_op(op, int.signed());
            intrinsics::int(context, &IntOp::Binary { op, lhs, rhs }, result, span)
        }
        HMIRTypeKind::Float(_) => {
            let op = float_op(op);
            intrinsics::float(context, &FloatOp::Binary { op, lhs, rhs }, result, span)
        }
        HMIRTypeKind::PointerTo { .. } => {
            let op = pointer_op(op);
            intrinsics::pointer(context, &PointerOp::Compare { op, lhs, rhs }, result, span)
        }
        _ => unreachable!("'{}' applies to scalar operands", op.path()),
    }
}

pub(crate) fn unary(
    context: &mut LocalLoweringContext,
    op: HMIRUnaryOp,
    value: &HMIRValue,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let (ty, value) = (value.ty(), value.clone());
    if op == HMIRUnaryOp::Neg && context.env().is_float(ty) {
        return intrinsics::float(context, &FloatOp::Neg { value }, ty, span);
    }
    let op = match op {
        HMIRUnaryOp::Neg => IntUnaryOp::Neg,
        HMIRUnaryOp::BNot => IntUnaryOp::BNot,
        _ => unreachable!("'{}' is not a value operator", op.path()),
    };
    intrinsics::int(context, &IntOp::Unary { op, value }, ty, span)
}

// Offsets 'pointer' by 'index' elements of 'element', scaled to bytes
pub(crate) fn offset(
    context: &mut LocalLoweringContext,
    pointer: &HMIRValue,
    index: &HMIRValue,
    element: HMIRTypeID,
    subtract: bool,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let ty = index.ty();
    let size = layout(context.env_mut(), element, span)?.size() as i128;
    let offset = match value::as_int(index) {
        Some(index) => value::int(context.env(), index * size, ty),
        None => {
            let size = value::int(context.env(), size, ty);
            binary(context, HMIRBinaryOp::Mul, index, &size, ty, span)?
        }
    };
    let op = match subtract {
        true => PointerOffsetOp::Sub,
        false => PointerOffsetOp::Add,
    };
    let ptr = pointer.clone();
    let result = types::raw_pointer(context.env_mut(), pointer.ty(), span);
    intrinsics::pointer(
        context,
        &PointerOp::Offset { op, ptr, offset },
        result,
        span,
    )
}

pub(crate) fn difference(
    context: &mut LocalLoweringContext,
    lhs: &HMIRValue,
    rhs: &HMIRValue,
    element: HMIRTypeID,
    result: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let (lhs, rhs) = (lhs.clone(), rhs.clone());
    intrinsics::pointer(
        context,
        &PointerOp::Diff { lhs, rhs, element },
        result,
        span,
    )
}

pub(crate) fn eval_lnot(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    operand: HMIRExprID,
) -> EvalResult<Evaluation<HMIRValue>> {
    let value = eval(context, body, operand)?.ready()?;
    let value = coerce::condition(context, value, span)?;
    let ty = value.ty();
    Ok(Evaluation::Ready(intrinsics::int(
        context,
        &IntOp::Unary {
            op: IntUnaryOp::LNot,
            value,
        },
        ty,
        span,
    )?))
}

pub(crate) fn eval_unary(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    op: HMIRUnaryOp,
    ty: HMIRExprID,
    operand: HMIRExprID,
) -> EvalResult<Evaluation<HMIRValue>> {
    let target = eval_target(context, body, ty)?;
    match op {
        HMIRUnaryOp::PreIncrement
        | HMIRUnaryOp::PreDecrement
        | HMIRUnaryOp::PostIncrement
        | HMIRUnaryOp::PostDecrement => {
            expr::require_impure(context, span, "increment or decrement")?;
            let value = eval(context, body, operand)?.ready()?;
            let value = coerce::collapse(context, value, span)?;
            let result = increment(context, span, op, value)?;
            let result = match target {
                Some(target) => coerce::implicit::standard(context, result, target, span)?,
                None => result,
            };
            Ok(Evaluation::Ready(result))
        }
        HMIRUnaryOp::Neg | HMIRUnaryOp::BNot => {
            let value = eval_operand(context, body, span, operand)?.ready()?;
            let target =
                target.unwrap_or_else(|| coerce::promotion::integer(context, value.ty(), span));
            match (op, context.env().resolve_kind(target)) {
                (HMIRUnaryOp::Neg, HMIRTypeKind::Float(_) | HMIRTypeKind::Int(_))
                | (HMIRUnaryOp::BNot, HMIRTypeKind::Int(_)) => {
                    let value = coerce::implicit::standard(context, value, target, span)?;
                    Ok(Evaluation::Ready(unary(context, op, &value, span)?))
                }
                (_, HMIRTypeKind::Float(_)) => {
                    Err(hmir_error(span, &typecheck::FLOATING_OPERAND, op.path().into()).into())
                }
                _ => {
                    Err(
                        invalid_operand(context, span, format!("apply '{}' to", op.path()), target)
                            .into(),
                    )
                }
            }
        }
    }
}

fn increment(
    context: &mut LocalLoweringContext,
    span: &TokenRange,
    op: HMIRUnaryOp,
    target: HMIRValue,
) -> CHLResult<HMIRValue> {
    let Some(ty) = context.env().reference_inner(target.ty()) else {
        return Err(hmir_error(
            span,
            &typecheck::NOT_ADDRESSABLE,
            "increment".into(),
        ));
    };
    if context.env().qualifiers(ty).constant {
        let mutation = ("increment".into(), types::name(context.env(), ty));
        return Err(hmir_error(span, &typecheck::MUTATE_CONST, mutation));
    }
    let (prefix, op) = match op {
        HMIRUnaryOp::PreIncrement => (true, HMIRBinaryOp::Add),
        HMIRUnaryOp::PostIncrement => (false, HMIRBinaryOp::Add),
        HMIRUnaryOp::PreDecrement => (true, HMIRBinaryOp::Sub),
        HMIRUnaryOp::PostDecrement => (false, HMIRBinaryOp::Sub),
        _ => unreachable!("increment called with non-increment operator"),
    };
    let current = coerce::promotion::std_rvalue(context, target.clone(), span)?;
    let updated = match context.env().resolve_kind(ty) {
        HMIRTypeKind::Int(_) => {
            let one = value::int(context.env(), 1, ty);
            binary(context, op, &current, &one, ty, span)?
        }
        HMIRTypeKind::Float(_) => {
            let one = value::float(context.env(), 1.0, ty);
            binary(context, op, &current, &one, ty, span)?
        }
        HMIRTypeKind::PointerTo { inner: element, .. } => {
            let element = *element;
            let offset_ty = types::int(context.env_mut(), HMIRIntWidth::I64, true, span);
            let one = value::int(context.env(), 1, offset_ty);
            offset(
                context,
                &current,
                &one,
                element,
                op == HMIRBinaryOp::Sub,
                span,
            )?
        }
        _ => {
            let operand = ("increment".into(), "type name".into());
            return Err(hmir_error(span, &typecheck::INVALID_OPERAND, operand));
        }
    };
    let updated = coerce::implicit::standard(context, updated, ty, span)?;
    emit::storage::write(context, &target, &updated, span)?;
    Ok(if prefix { target } else { current })
}
