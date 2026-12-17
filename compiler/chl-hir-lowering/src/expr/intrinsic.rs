use chl_hir::ast::expression::HIRExpression;
use chl_hmir::{
    HMIRControlOp, HMIROwnershipOp, expr::{
        HMIRExprID, HMIRExprKind, op::{
            HMIROp,
            HMIROwnershipOp::{Adopt, Copy, Leak},
        },
    },
};
use chl_log::{
    CHLResult,
    catalogue::{parse, typecheck},
};
use chl_tokens::TokenRange;
use chl_util::identifier::CHLIdent;

use crate::{body::BodyLowering, expr::lower_expr, log::log_hir_error} ;

pub(crate) fn lower_intrinsic<'a>(
    context: &mut BodyLowering<'a>,
    path: &CHLIdent,
    args: &'a [HIRExpression],
    span: &TokenRange,
) -> CHLResult<HMIRExprID> {
    let (start, next) = path.as_str().split_once('.').unwrap_or_else(|| (path.as_str(), ""));

    let expr : HMIROp = match start {
        "ownership" => lower_ownership_intrinsic(context, path, next, args, span)?.into(),
        "control" => lower_control_intrinsic(context, path, next, args, span)?.into(),

        _ => return log_hir_error(span, &parse::UNKNOWN_NAME, ("operator".into(), path.as_string()))
    };

    Ok(context.push(HMIRExprKind::Op(expr), span))
}

fn lower_ownership_intrinsic<'a>(
    context: &mut BodyLowering<'a>,
    path: &CHLIdent,
    next_path: &str,
    args: &'a [HIRExpression],
    span: &TokenRange,
) -> CHLResult<HMIROwnershipOp> {
    match next_path {
        "adopt" => standard_single_op(context, args, span).map(HMIROwnershipOp::Adopt),
        "leak" => standard_single_op(context, args, span).map(HMIROwnershipOp::Leak),
        "move" => standard_single_op(context, args, span).map(HMIROwnershipOp::Move),
        "copy" => standard_single_op(context, args, span).map(HMIROwnershipOp::Copy),

        _ => return log_hir_error(span, &parse::UNKNOWN_NAME, ("ownership intrinsic".into(), path.as_string()))
    }
}

fn lower_control_intrinsic<'a>(
    _: &mut BodyLowering<'a>,
    path: &CHLIdent,
    next_path: &str,
    args: &'a [HIRExpression],
    span: &TokenRange,
) -> CHLResult<HMIRControlOp> {
    match next_path {
        "break" => standard_unitary_op(args, span).map(|_| HMIRControlOp::Break),
        "continue" => standard_unitary_op(args, span).map(|_| HMIRControlOp::Continue),
        "unreachable" => standard_unitary_op(args, span).map(|_| HMIRControlOp::Unreachable),

        _ => return log_hir_error(span, &parse::UNKNOWN_NAME, ("control intrinsic".into(), path.as_string()))
    }
}

fn standard_unitary_op<'a>(
    args: &'a [HIRExpression],
    span: &TokenRange,
) -> CHLResult<()> {
    if args.len() != 0 {
        return log_hir_error(span, &typecheck::ARGUMENT_COUNT, ("intrinsic".into(), 0, args.len(), false));
    }

    Ok(())
}

fn standard_single_op<'a>(
    context: &mut BodyLowering<'a>,
    args: &'a [HIRExpression],
    span: &TokenRange,
) -> CHLResult<HMIRExprID> {
    if args.len() != 1 {
        return log_hir_error(span, &typecheck::ARGUMENT_COUNT, ("intrinsic".into(), 1, args.len(), false));
    }

    lower_expr(context, &args[0])
}
