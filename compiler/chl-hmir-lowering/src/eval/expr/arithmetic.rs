use chl_hmir::{
    HMIRBinaryOp, HMIRBodyContext, HMIROp, HMIRStageOp, HMIRTypeOp, HMIRUnaryOp,
    expr::{HMIRExprID, HMIRExprKind},
    ty::{HMIRTypeID, HMIRTypeKind, context::HMIRTypeContext, intrinsic::HMIRIntWidth},
};
use chl_log::{CHLResult, catalogue::typecheck};
use chl_tokens::TokenRange;

use crate::{
    emit::{
        self, intrinsics,
        op::{
            FloatBinaryOp, FloatOp, IntBinaryOp, IntOp, IntUnaryOp, PointerCompareOp,
            PointerOffsetOp, PointerOp,
        },
    },
    env::function::{LocalLoweringContext, memory::layout},
    eval::{
        EvalResult, coerce, control, eval, eval_type, expr,
        flow::Evaluation,
        staged, types,
    },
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
        coerce::arithmetic(context, value, &span)
    })
}

fn eval_value_operand(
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

fn is_comparison(op: HMIRBinaryOp) -> bool {
    match op {
        HMIRBinaryOp::Eq
        | HMIRBinaryOp::Neq
        | HMIRBinaryOp::Lt
        | HMIRBinaryOp::Le
        | HMIRBinaryOp::Gt
        | HMIRBinaryOp::Ge => true,

        _ => false,
    }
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
        (HMIRBinaryOp::LAnd | HMIRBinaryOp::LOr, _) => {
            unreachable!("logical operators evaluate as short circuits")
        }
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

pub(crate) fn eval_binary(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    op: HMIRBinaryOp,
    ty: HMIRExprID,
    lhs: HMIRExprID,
    rhs: HMIRExprID,
) -> EvalResult<Evaluation<HMIRValue>> {
    if !matches!(body.expr(ty).kind(), HMIRExprKind::Hole(_)) {
        return eval_typed_binary(context, body, span, op, ty, lhs, rhs);
    }
    if matches!(op, HMIRBinaryOp::LAnd | HMIRBinaryOp::LOr) {
        return control::eval_short_circuit(context, body, span, op, lhs, rhs);
    }
    if matches!(op, HMIRBinaryOp::Eq | HMIRBinaryOp::Neq)
        && context.is_runtime()
        && (is_type_expr(context, body, lhs) || is_type_expr(context, body, rhs))
    {
        return eval_type_equality(context, body, span, op, lhs, rhs);
    }
    let lhs = (eval_operand(context, body, span, lhs))?.ready()?;
    let rhs = (eval_operand(context, body, span, rhs))?.ready()?;
    if matches!(op, HMIRBinaryOp::Eq | HMIRBinaryOp::Neq)
        && let (Some(a), Some(b)) = (value::as_type(&lhs), value::as_type(&rhs))
    {
        let equal = types::alike(context.env(), a, b, true);
        let result = match op {
            HMIRBinaryOp::Eq => equal,
            HMIRBinaryOp::Neq => !equal,
            _ => unreachable!(),
        };
        let ty = types::int(context.env_mut(), HMIRIntWidth::I1, false, span);
        return Ok(Evaluation::Ready(value::int(
            context.env(),
            result as i128,
            ty,
        )));
    }
    Ok(Evaluation::Ready(binary_operands(
        context, span, op, lhs, rhs,
    )?))
}

fn is_type_expr(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    expr: HMIRExprID,
) -> bool {
    match body.expr(expr).kind() {
        HMIRExprKind::Type(_) => true,
        HMIRExprKind::Op(HMIROp::TypeOp(
            HMIRTypeOp::AsType(_)
            | HMIRTypeOp::PointerInner(_)
            | HMIRTypeOp::ReferenceInner(_)
            | HMIRTypeOp::Member { .. }
            | HMIRTypeOp::TypeOf(_)
            | HMIRTypeOp::Decay(_)
            | HMIRTypeOp::Unqualify(_)
            | HMIRTypeOp::Aggregate { .. },
        )) => true,
        HMIRExprKind::Local(local) => context
            .get_local(local)
            .is_some_and(|value| value::as_type(value).is_some()),
        HMIRExprKind::Def(def) => context
            .env()
            .symbols()
            .resolve_definition(*def)
            .declares_type(),
        HMIRExprKind::Name { name: ident, tag } => {
            if tag.is_some() {
                return true;
            }
            let source = context.source();
            let ids = context.env_mut().symbols_mut().lookup(source, ident, None);
            if let Some(first) = ids.first() {
                return context
                    .env()
                    .symbols()
                    .resolve_definition(*first)
                    .declares_type();
            }
            ident.root_name_ref().is_some_and(|root| {
                chl_hir::intrinsic_types::INTRINSIC_TYPES
                    .iter()
                    .any(|(builtin, _)| *builtin == root.as_str())
            })
        }
        _ => false,
    }
}

fn eval_type_equality(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    op: HMIRBinaryOp,
    lhs: HMIRExprID,
    rhs: HMIRExprID,
) -> EvalResult<Evaluation<HMIRValue>> {
    let lhs = eval_type(context, body, lhs)?.ready()?;
    let rhs = eval_type(context, body, rhs)?.ready()?;
    let equal = types::alike(context.env(), lhs, rhs, true);
    let result = match op {
        HMIRBinaryOp::Eq => equal,
        HMIRBinaryOp::Neq => !equal,
        _ => unreachable!(),
    };
    let ty = types::int(context.env_mut(), HMIRIntWidth::I1, false, span);
    Ok(Evaluation::Ready(value::int(
        context.env(),
        result as i128,
        ty,
    )))
}

fn eval_typed_binary(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    op: HMIRBinaryOp,
    ty: HMIRExprID,
    lhs: HMIRExprID,
    rhs: HMIRExprID,
) -> EvalResult<Evaluation<HMIRValue>> {
    let target = eval_type(context, body, ty)?.ready()?;
    let kind = context.env().resolve_kind(target).clone();
    match kind {
        HMIRTypeKind::Type(_) if matches!(op, HMIRBinaryOp::Eq | HMIRBinaryOp::Neq) => {
            eval_type_equality(context, body, span, op, lhs, rhs)
        }
        HMIRTypeKind::Int(_) if matches!(op, HMIRBinaryOp::LAnd | HMIRBinaryOp::LOr) => {
            let value = control::eval_short_circuit(context, body, span, op, lhs, rhs)?.ready()?;
            Ok(Evaluation::Ready(coerce::implicit::standard(
                context, value, target, span,
            )?))
        }
        HMIRTypeKind::PointerTo { inner: element, .. }
            if matches!(op, HMIRBinaryOp::Add | HMIRBinaryOp::Sub) =>
        {
            let lhs = eval_value_operand(context, body, span, lhs)?.ready()?;
            let lhs = coerce::implicit::standard(context, lhs, target, span)?;
            let rhs = eval_operand(context, body, span, rhs)?.ready()?;
            if !context.env().is_int(rhs.ty()) {
                let operands = (
                    op.path().into(),
                    types::name(context.env(), lhs.ty()),
                    types::name(context.env(), rhs.ty()),
                );
                return Err(hmir_error(span, &typecheck::INVALID_BINARY_OPERANDS, operands).into());
            }
            Ok(Evaluation::Ready(pointer_offset(
                context,
                span,
                lhs,
                rhs,
                element,
                op == HMIRBinaryOp::Sub,
            )?))
        }
        HMIRTypeKind::PointerTo { .. } if is_comparison(op) => {
            let lhs = eval_value_operand(context, body, span, lhs)?.ready()?;
            let rhs = eval_value_operand(context, body, span, rhs)?.ready()?;
            let lhs = coerce::implicit::standard(context, lhs, target, span)?;
            let rhs = coerce::implicit::standard(context, rhs, target, span)?;
            let bool_ty = types::int(context.env_mut(), HMIRIntWidth::I1, false, span);
            Ok(Evaluation::Ready(binary(
                context, op, &lhs, &rhs, bool_ty, span,
            )?))
        }
        HMIRTypeKind::Int(_) => {
            let lhs = eval_value_operand(context, body, span, lhs)?.ready()?;
            let rhs = eval_value_operand(context, body, span, rhs)?.ready()?;
            if op == HMIRBinaryOp::Sub
                && let (
                    HMIRTypeKind::PointerTo { inner: element, .. },
                    HMIRTypeKind::PointerTo { .. },
                ) = (
                    context.env().resolve_kind(lhs.ty()).clone(),
                    context.env().resolve_kind(rhs.ty()).clone(),
                )
            {
                let diff_ty = types::int(context.env_mut(), HMIRIntWidth::I64, true, span);
                let diff = difference(context, &lhs, &rhs, element, diff_ty, span)?;
                return Ok(Evaluation::Ready(coerce::implicit::standard(
                    context, diff, target, span,
                )?));
            }
            let lhs = coerce::implicit::standard(context, lhs, target, span)?;
            let rhs = coerce::implicit::standard(context, rhs, target, span)?;
            let result = match is_comparison(op) {
                true => types::int(context.env_mut(), HMIRIntWidth::I1, false, span),
                false => target,
            };
            Ok(Evaluation::Ready(binary(
                context, op, &lhs, &rhs, result, span,
            )?))
        }
        HMIRTypeKind::Float(_) => {
            if is_integral_only(op) {
                return Err(hmir_error(span, &typecheck::FLOATING_OPERAND, op.path().into()).into());
            }
            let lhs = eval_value_operand(context, body, span, lhs)?.ready()?;
            let rhs = eval_value_operand(context, body, span, rhs)?.ready()?;
            let lhs = coerce::implicit::standard(context, lhs, target, span)?;
            let rhs = coerce::implicit::standard(context, rhs, target, span)?;
            let result = match is_comparison(op) {
                true => types::int(context.env_mut(), HMIRIntWidth::I1, false, span),
                false => target,
            };
            Ok(Evaluation::Ready(binary(
                context, op, &lhs, &rhs, result, span,
            )?))
        }
        _ => {
            let operand = (
                format!("apply '{}' to", op.path()),
                types::name(context.env(), target),
            );
            Err(hmir_error(span, &typecheck::INVALID_OPERAND, operand).into())
        }
    }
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

pub(crate) fn binary_operands(
    context: &mut LocalLoweringContext,
    span: &TokenRange,
    op: HMIRBinaryOp,
    lhs: HMIRValue,
    rhs: HMIRValue,
) -> CHLResult<HMIRValue> {
    let env = context.env();
    match (env.resolve_kind(lhs.ty()), env.resolve_kind(rhs.ty())) {
        (HMIRTypeKind::PointerTo { inner: element, .. }, HMIRTypeKind::Int(_))
            if matches!(op, HMIRBinaryOp::Add | HMIRBinaryOp::Sub) =>
        {
            pointer_offset(context, span, lhs, rhs, *element, op == HMIRBinaryOp::Sub)
        }
        (HMIRTypeKind::Int(_), HMIRTypeKind::PointerTo { inner: element, .. })
            if op == HMIRBinaryOp::Add =>
        {
            pointer_offset(context, span, rhs, lhs, *element, false)
        }
        (HMIRTypeKind::PointerTo { inner: element, .. }, HMIRTypeKind::PointerTo { .. })
            if op == HMIRBinaryOp::Sub =>
        {
            let element = *element;
            let ty = types::int(context.env_mut(), HMIRIntWidth::I64, true, span);
            difference(context, &lhs, &rhs, element, ty, span)
        }
        (left, right)
            if is_comparison(op)
                && matches!(
                    (left, right),
                    (HMIRTypeKind::PointerTo { .. }, _) | (_, HMIRTypeKind::PointerTo { .. })
                ) =>
        {
            let (lhs, rhs) = match (left, right) {
                (
                    HMIRTypeKind::PointerTo { inner: left, .. },
                    HMIRTypeKind::PointerTo { inner: right, .. },
                ) => {
                    let ty = coerce::pointer(context, *left, *right, span);
                    let lhs = coerce::implicit::standard(context, lhs, ty, span)?;
                    (lhs, coerce::implicit::standard(context, rhs, ty, span)?)
                }
                (HMIRTypeKind::PointerTo { .. }, _) => {
                    let ty = types::raw_pointer(context.env_mut(), lhs.ty(), span);
                    let lhs = coerce::implicit::standard(context, lhs, ty, span)?;
                    (lhs, coerce::implicit::standard(context, rhs, ty, span)?)
                }
                (_, HMIRTypeKind::PointerTo { .. }) => {
                    let ty = types::raw_pointer(context.env_mut(), rhs.ty(), span);
                    let lhs = coerce::implicit::standard(context, lhs, ty, span)?;
                    (lhs, coerce::implicit::standard(context, rhs, ty, span)?)
                }
                _ => unreachable!(),
            };
            let ty = types::int(context.env_mut(), HMIRIntWidth::I1, false, span);
            binary(context, op, &lhs, &rhs, ty, span)
        }
        _ => promoted(context, span, op, lhs, rhs),
    }
}

fn promoted(
    context: &mut LocalLoweringContext,
    span: &TokenRange,
    op: HMIRBinaryOp,
    lhs: HMIRValue,
    rhs: HMIRValue,
) -> CHLResult<HMIRValue> {
    let operand = match op {
        HMIRBinaryOp::LShift | HMIRBinaryOp::RShift => lhs.ty(),
        _ => rhs.ty(),
    };
    let Some(common) = coerce::promotion::common(context, lhs.ty(), operand, span) else {
        let operands = (
            op.path().into(),
            types::name(context.env(), lhs.ty()),
            types::name(context.env(), rhs.ty()),
        );
        return Err(hmir_error(
            span,
            &typecheck::INVALID_BINARY_OPERANDS,
            operands,
        ));
    };
    if is_integral_only(op) && context.env().is_float(common) {
        return Err(hmir_error(
            span,
            &typecheck::FLOATING_OPERAND,
            op.path().into(),
        ));
    }
    let lhs = coerce::implicit::standard(context, lhs, common, span)?;
    let rhs = coerce::implicit::standard(context, rhs, common, span)?;
    let result = match is_comparison(op) {
        true => types::int(context.env_mut(), HMIRIntWidth::I1, false, span),
        false => common,
    };
    binary(context, op, &lhs, &rhs, result, span)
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
        HMIRUnaryOp::LNot => IntUnaryOp::LNot,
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

pub(crate) fn eval_unary(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    op: HMIRUnaryOp,
    ty: HMIRExprID,
    operand: HMIRExprID,
) -> EvalResult<Evaluation<HMIRValue>> {
    if !matches!(body.expr(ty).kind(), HMIRExprKind::Hole(_)) {
        return eval_typed_unary(context, body, span, op, ty, operand);
    }
    match op {
        HMIRUnaryOp::LNot => {
            let value = (eval(context, body, operand))?.ready()?;
            let value = coerce::condition(context, value, span)?;
            Ok(Evaluation::Ready(unary(context, op, &value, span)?))
        }
        HMIRUnaryOp::PreIncrement
        | HMIRUnaryOp::PreDecrement
        | HMIRUnaryOp::PostIncrement
        | HMIRUnaryOp::PostDecrement => {
            expr::require_impure(context, span, "increment or decrement")?;
            let value = (eval(context, body, operand))?.ready()?;
            let value = coerce::collapse(context, value, span)?;
            Ok(Evaluation::Ready(increment(context, span, op, value)?))
        }
        HMIRUnaryOp::Neg | HMIRUnaryOp::BNot => {
            let value = (eval_operand(context, body, span, operand))?.ready()?;
            match (op, context.env().resolve_kind(value.ty())) {
                (HMIRUnaryOp::Neg, HMIRTypeKind::Float(_) | HMIRTypeKind::Int(_))
                | (HMIRUnaryOp::BNot, HMIRTypeKind::Int(_)) => {
                    Ok(Evaluation::Ready(unary(context, op, &value, span)?))
                }
                (_, HMIRTypeKind::Float(_)) => {
                    Err(hmir_error(span, &typecheck::FLOATING_OPERAND, op.path().into()).into())
                }
                _ => {
                    let operand = (
                        format!("apply '{}' to", op.path()),
                        types::name(context.env(), value.ty()),
                    );
                    Err(hmir_error(span, &typecheck::INVALID_OPERAND, operand).into())
                }
            }
        }
    }
}

fn eval_typed_unary(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    op: HMIRUnaryOp,
    ty: HMIRExprID,
    operand: HMIRExprID,
) -> EvalResult<Evaluation<HMIRValue>> {
    let target = eval_type(context, body, ty)?.ready()?;
    match op {
        HMIRUnaryOp::LNot => {
            if !context.env().is_int(target) {
                let subject = (
                    format!("apply '{}' to", op.path()),
                    types::name(context.env(), target),
                );
                return Err(hmir_error(span, &typecheck::INVALID_OPERAND, subject).into());
            }
            let value = eval(context, body, operand)?.ready()?;
            let value = coerce::condition(context, value, span)?;
            let result = unary(context, op, &value, span)?;
            Ok(Evaluation::Ready(coerce::implicit::standard(
                context, result, target, span,
            )?))
        }
        HMIRUnaryOp::Neg | HMIRUnaryOp::BNot => {
            match (op, context.env().resolve_kind(target)) {
                (HMIRUnaryOp::Neg, HMIRTypeKind::Float(_) | HMIRTypeKind::Int(_))
                | (HMIRUnaryOp::BNot, HMIRTypeKind::Int(_)) => {
                    let value = eval_value_operand(context, body, span, operand)?.ready()?;
                    let value = coerce::implicit::standard(context, value, target, span)?;
                    Ok(Evaluation::Ready(unary(context, op, &value, span)?))
                }
                (_, HMIRTypeKind::Float(_)) => {
                    Err(hmir_error(span, &typecheck::FLOATING_OPERAND, op.path().into()).into())
                }
                _ => {
                    let subject = (
                        format!("apply '{}' to", op.path()),
                        types::name(context.env(), target),
                    );
                    Err(hmir_error(span, &typecheck::INVALID_OPERAND, subject).into())
                }
            }
        }
        HMIRUnaryOp::PreIncrement
        | HMIRUnaryOp::PreDecrement
        | HMIRUnaryOp::PostIncrement
        | HMIRUnaryOp::PostDecrement => {
            expr::require_impure(context, span, "increment or decrement")?;
            let value = eval(context, body, operand)?.ready()?;
            let value = coerce::collapse(context, value, span)?;
            let result = increment(context, span, op, value)?;
            Ok(Evaluation::Ready(coerce::implicit::standard(
                context, result, target, span,
            )?))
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
    if context.env().semantics(ty).constant {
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
