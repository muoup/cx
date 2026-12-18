use chl_hir::ast::expression::{HIRBinOp, HIRExprKind, HIRExpression, HIRUnOp};
use chl_hmir::{
    HMIRAggregateOp, HMIRBinaryOp, HMIRBuiltinOp, HMIRCoerceMode, HMIROwnershipOp, HMIRStageOp,
    HMIRUnaryOp,
    expr::{HMIRExprID, HMIRExprKind},
};
use chl_log::{
    CHLResult,
    catalogue::{mir, typecheck},
};
use chl_tokens::TokenRange;

use crate::{
    body::BodyLowering,
    expr::{lower_expr, pattern::lower_pattern},
    log::log_hir_error,
    ty::lower_type,
};

fn binary_op(op: &HIRBinOp) -> Option<HMIRBinaryOp> {
    Some(match op {
        HIRBinOp::Add => HMIRBinaryOp::Add,
        HIRBinOp::Subtract => HMIRBinaryOp::Sub,
        HIRBinOp::Multiply => HMIRBinaryOp::Mul,
        HIRBinOp::Divide => HMIRBinaryOp::Div,
        HIRBinOp::Modulus => HMIRBinaryOp::Mod,
        HIRBinOp::Less => HMIRBinaryOp::Lt,
        HIRBinOp::Greater => HMIRBinaryOp::Gt,
        HIRBinOp::LessEqual => HMIRBinaryOp::Le,
        HIRBinOp::GreaterEqual => HMIRBinaryOp::Ge,
        HIRBinOp::Equal => HMIRBinaryOp::Eq,
        HIRBinOp::NotEqual => HMIRBinaryOp::Neq,
        HIRBinOp::BitAnd => HMIRBinaryOp::BAnd,
        HIRBinOp::BitOr => HMIRBinaryOp::BOr,
        HIRBinOp::BitXor => HMIRBinaryOp::BXor,
        HIRBinOp::LShift => HMIRBinaryOp::LShift,
        HIRBinOp::RShift => HMIRBinaryOp::RShift,
        _ => return None,
    })
}

pub(crate) fn lower_binop<'a>(
    context: &mut BodyLowering<'a>,
    op: &HIRBinOp,
    lhs: &'a HIRExpression,
    rhs: &'a HIRExpression,
    span: &TokenRange,
) -> CHLResult<HMIRExprID> {
    if let Some(op) = binary_op(op) {
        let ty = context.hole(span);
        let lhs = lower_expr(context, lhs)?;
        let rhs = lower_expr(context, rhs)?;
        return Ok(context.builtin(HMIRBuiltinOp::BinOp { op, ty, lhs, rhs }, span));
    }

    match op {
        HIRBinOp::LAnd => {
            let lhs = lower_expr(context, lhs)?;
            let rhs = lower_expr(context, rhs)?;
            Ok(context.builtin(HMIRBuiltinOp::LAnd { lhs, rhs }, span))
        }
        HIRBinOp::LOr => {
            let lhs = lower_expr(context, lhs)?;
            let rhs = lower_expr(context, rhs)?;
            Ok(context.builtin(HMIRBuiltinOp::LOr { lhs, rhs }, span))
        }
        // The value of an unscoped block is that of its last statement
        HIRBinOp::Comma | HIRBinOp::GroupedComma => {
            let statement = lower_expr(context, lhs)?;
            let value = lower_expr(context, rhs)?;
            Ok(context.block(vec![statement, value], false, false, span))
        }
        HIRBinOp::As => {
            let value = lower_expr(context, lhs)?;
            let target = lower_expr(context, rhs)?;
            Ok(context.coerce(HMIRCoerceMode::As, value, target, span))
        }
        HIRBinOp::Assign(compound) => {
            let op = match compound.as_deref().map(binary_op) {
                Some(None) => {
                    return log_hir_error(
                        span,
                        &mir::MALFORMED_HIR,
                        "compound assignment without a binary operator".into(),
                    );
                }
                Some(op) => op,
                None => None,
            };
            let target = lower_expr(context, lhs)?;
            let value = lower_expr(context, rhs)?;
            Ok(context.push(HMIRExprKind::Assign { target, op, value }, span))
        }
        HIRBinOp::Access { indirect } => {
            let HIRExprKind::Identifier { name, .. } = &rhs.kind else {
                return log_hir_error(
                    span,
                    &typecheck::TYPE_REQUIREMENT,
                    ("member access".into(), "a member name".into(), None),
                );
            };
            let base = lower_expr(context, lhs)?;
            let name = name.name.clone();
            Ok(context.aggregate_op(
                HMIRAggregateOp::Member {
                    base,
                    name,
                    indirect: *indirect,
                },
                span,
            ))
        }
        HIRBinOp::ArrayIndex => {
            let base = lower_expr(context, lhs)?;
            let index = lower_expr(context, rhs)?;
            Ok(context.aggregate_op(HMIRAggregateOp::Index { base, index }, span))
        }
        _ => log_hir_error(
            span,
            &mir::MALFORMED_HIR,
            "call operator outside of a call".into(),
        ),
    }
}

pub(crate) fn lower_unop<'a>(
    context: &mut BodyLowering<'a>,
    op: &'a HIRUnOp,
    operand: &'a HIRExpression,
    span: &TokenRange,
) -> CHLResult<HMIRExprID> {
    let value = lower_expr(context, operand)?;
    let unary = |this: &mut BodyLowering<'_>, op| {
        let ty = this.hole(span);
        this.builtin(HMIRBuiltinOp::UnOp { op, ty, operand: value }, span)
    };

    Ok(match op {
        HIRUnOp::Dereference => context.builtin(HMIRBuiltinOp::Dereference(value), span),
        HIRUnOp::AddressOf(kind) => context.builtin(
            HMIRBuiltinOp::AddressOf {
                operand: value,
                kind: *kind,
            },
            span,
        ),
        HIRUnOp::Negative => unary(context, HMIRUnaryOp::Neg),
        HIRUnOp::BNot => unary(context, HMIRUnaryOp::BNot),
        HIRUnOp::LNot => context.builtin(HMIRBuiltinOp::LNot(value), span),
        HIRUnOp::Move => context.ownership(HMIROwnershipOp::Move(value), span),
        HIRUnOp::ExplicitCast(ty) => {
            let target = lower_type(context, ty)?;
            context.coerce(HMIRCoerceMode::CCast, value, target, span)
        }
        HIRUnOp::Is(pattern) => {
            let pattern = lower_pattern(context, pattern)?;
            context.aggregate_op(HMIRAggregateOp::Is { value, pattern }, span)
        }
        HIRUnOp::PreIncrement(delta) if *delta < 0 => unary(context, HMIRUnaryOp::PreDecrement),
        HIRUnOp::PreIncrement(_) => unary(context, HMIRUnaryOp::PreIncrement),
        HIRUnOp::PostIncrement(delta) if *delta < 0 => unary(context, HMIRUnaryOp::PostDecrement),
        HIRUnOp::PostIncrement(_) => unary(context, HMIRUnaryOp::PostIncrement),
        HIRUnOp::Escape => context.stage(HMIRStageOp::Escape(value), span),
    })
}
