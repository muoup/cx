use chl_hir::ast::expression::{HIRBinOp, HIRExprKind, HIRExpression};
use chl_hmir::{
    HMIRBinaryOp, HMIRBuiltinOp, HMIRCoerceMode, HMIRControlOp, HMIRInternalOp, HMIRMemberStep,
    HMIROp, HMIROwnershipOp, HMIRTempOp, HMIRTypeOp, HMIRUnaryOp,
    expr::HMIRExprID,
};
use chl_log::{
    CHLResult,
    catalogue::{parse, typecheck},
};
use chl_tokens::TokenRange;
use chl_util::identifier::CHLIdent;

use crate::{body::BodyLowering, expr::lower_expr, log::log_hir_error};

pub(crate) fn lower_intrinsic<'a>(
    context: &mut BodyLowering<'a>,
    path: &CHLIdent,
    args: &'a [HIRExpression],
    span: &TokenRange,
) -> CHLResult<HMIRExprID> {
    let (start, next) = path.as_str().split_once('.').unwrap_or((path.as_str(), ""));

    let op: HMIROp = match start {
        "builtin" => lower_builtin_intrinsic(context, path, next, args, span)?.into(),
        "ownership" => lower_ownership_intrinsic(context, path, next, args, span)?.into(),
        "control" => lower_control_intrinsic(path, next, args, span)?.into(),
        "type" => lower_type_intrinsic(context, path, next, args, span)?.into(),
        "internal" => lower_internal_intrinsic(context, path, next, args, span)?.into(),
        "temp" => lower_temp_intrinsic(context, path, next, args, span)?.into(),
        _ => {
            return log_hir_error(
                span,
                &parse::UNKNOWN_NAME,
                ("intrinsic".into(), format!("@{path}")),
            );
        }
    };

    Ok(context.op(op, span))
}

fn lower_builtin_intrinsic<'a>(
    context: &mut BodyLowering<'a>,
    path: &CHLIdent,
    next_path: &str,
    args: &'a [HIRExpression],
    span: &TokenRange,
) -> CHLResult<HMIRBuiltinOp> {
    if let Some(cast) = next_path.strip_prefix("cast.") {
        return lower_cast_intrinsic(context, path, cast, args, span);
    }

    if let Some(op) = match next_path {
        "add" => Some(HMIRBinaryOp::Add),
        "sub" => Some(HMIRBinaryOp::Sub),
        "mul" => Some(HMIRBinaryOp::Mul),
        "div" => Some(HMIRBinaryOp::Div),
        "mod" => Some(HMIRBinaryOp::Mod),
        "eq" => Some(HMIRBinaryOp::Eq),
        "neq" => Some(HMIRBinaryOp::Neq),
        "lt" => Some(HMIRBinaryOp::Lt),
        "le" => Some(HMIRBinaryOp::Le),
        "gt" => Some(HMIRBinaryOp::Gt),
        "ge" => Some(HMIRBinaryOp::Ge),
        "b_and" => Some(HMIRBinaryOp::BAnd),
        "b_or" => Some(HMIRBinaryOp::BOr),
        "b_xor" => Some(HMIRBinaryOp::BXor),
        "l_shift" => Some(HMIRBinaryOp::LShift),
        "r_shift" => Some(HMIRBinaryOp::RShift),
        _ => None,
    } {
        let [ty, lhs, rhs] = exact_args(args, path, span)?;
        let ty = lower_expr(context, ty)?;
        let lhs = lower_expr(context, lhs)?;
        let rhs = lower_expr(context, rhs)?;
        return Ok(HMIRBuiltinOp::BinOp { op, ty, lhs, rhs });
    }

    if let Some(op) = match next_path {
        "neg" => Some(HMIRUnaryOp::Neg),
        "b_not" => Some(HMIRUnaryOp::BNot),
        "pre_inc" => Some(HMIRUnaryOp::PreIncrement),
        "pre_dec" => Some(HMIRUnaryOp::PreDecrement),
        "post_inc" => Some(HMIRUnaryOp::PostIncrement),
        "post_dec" => Some(HMIRUnaryOp::PostDecrement),
        _ => None,
    } {
        let [ty, operand] = exact_args(args, path, span)?;
        let ty = lower_expr(context, ty)?;
        let operand = lower_expr(context, operand)?;
        return Ok(HMIRBuiltinOp::UnOp { op, ty, operand });
    }

    match next_path {
        "l_and" => {
            let [lhs, rhs] = exact_args(args, path, span)?;
            let lhs = lower_expr(context, lhs)?;
            let rhs = lower_expr(context, rhs)?;
            Ok(HMIRBuiltinOp::LAnd { lhs, rhs })
        }
        "l_or" => {
            let [lhs, rhs] = exact_args(args, path, span)?;
            let lhs = lower_expr(context, lhs)?;
            let rhs = lower_expr(context, rhs)?;
            Ok(HMIRBuiltinOp::LOr { lhs, rhs })
        }
        "l_not" => {
            let [operand] = exact_args(args, path, span)?;
            Ok(HMIRBuiltinOp::LNot(lower_expr(context, operand)?))
        }
        "size_of" => {
            let [subject] = exact_args(args, path, span)?;
            Ok(HMIRBuiltinOp::SizeOf(lower_expr(context, subject)?))
        }
        "align_of" => {
            let [subject] = exact_args(args, path, span)?;
            Ok(HMIRBuiltinOp::AlignOf(lower_expr(context, subject)?))
        }
        "offset_of" => {
            let [ty, member] = exact_args(args, path, span)?;
            let ty = lower_expr(context, ty)?;
            let mut steps = Vec::new();
            lower_member_steps(context, member, &mut steps)?;
            Ok(HMIRBuiltinOp::OffsetOf { ty, member: steps })
        }
        _ => log_hir_error(
            span,
            &parse::UNKNOWN_NAME,
            ("builtin intrinsic".into(), format!("@{path}")),
        ),
    }
}

fn lower_cast_intrinsic<'a>(
    context: &mut BodyLowering<'a>,
    path: &CHLIdent,
    cast: &str,
    args: &'a [HIRExpression],
    span: &TokenRange,
) -> CHLResult<HMIRBuiltinOp> {
    let mode = match cast {
        "c" => HMIRCoerceMode::CCast,
        "as" => HMIRCoerceMode::As,
        "int" => HMIRCoerceMode::Int,
        "int_to_float" => HMIRCoerceMode::IntToFloat,
        "float_to_int" => HMIRCoerceMode::FloatToInt,
        "float" => HMIRCoerceMode::Float,
        "int_to_ptr" => HMIRCoerceMode::IntToPtr,
        "ptr_to_int" => HMIRCoerceMode::PtrToInt,
        "bitcast" => HMIRCoerceMode::Bitcast,
        _ => {
            return log_hir_error(
                span,
                &parse::UNKNOWN_NAME,
                ("cast intrinsic".into(), format!("@{path}")),
            );
        }
    };

    let [target, value] = exact_args(args, path, span)?;
    let target = lower_expr(context, target)?;
    let value = lower_expr(context, value)?;
    Ok(HMIRBuiltinOp::Coerce {
        mode,
        value,
        target,
    })
}

fn lower_member_steps<'a>(
    context: &mut BodyLowering<'a>,
    expr: &'a HIRExpression,
    steps: &mut Vec<HMIRMemberStep>,
) -> CHLResult<()> {
    match &expr.kind {
        HIRExprKind::Identifier { name } if name.namespace.is_root() => {
            steps.push(HMIRMemberStep::Field(name.name.clone()));
            Ok(())
        }
        HIRExprKind::BinOp {
            op: HIRBinOp::Access { indirect: false },
            lhs,
            rhs,
        } => {
            lower_member_steps(context, lhs, steps)?;
            let HIRExprKind::Identifier { name } = &rhs.kind else {
                return log_hir_error(
                    &rhs.range,
                    &typecheck::TYPE_REQUIREMENT,
                    ("member access".into(), "a member name".into(), None),
                );
            };
            steps.push(HMIRMemberStep::Field(name.name.clone()));
            Ok(())
        }
        HIRExprKind::BinOp {
            op: HIRBinOp::ArrayIndex,
            lhs,
            rhs,
        } => {
            lower_member_steps(context, lhs, steps)?;
            let index = lower_expr(context, rhs)?;
            steps.push(HMIRMemberStep::Index(index));
            Ok(())
        }
        _ => log_hir_error(
            &expr.range,
            &typecheck::TYPE_REQUIREMENT,
            ("offset_of member".into(), "a member designator".into(), None),
        ),
    }
}

fn lower_ownership_intrinsic<'a>(
    context: &mut BodyLowering<'a>,
    path: &CHLIdent,
    next_path: &str,
    args: &'a [HIRExpression],
    span: &TokenRange,
) -> CHLResult<HMIROwnershipOp> {
    let ctor = match next_path {
        "adopt" => HMIROwnershipOp::Adopt,
        "leak" => HMIROwnershipOp::Leak,
        "move" => HMIROwnershipOp::Move,
        "copy" => HMIROwnershipOp::Copy,
        _ => {
            return log_hir_error(
                span,
                &parse::UNKNOWN_NAME,
                ("ownership intrinsic".into(), format!("@{path}")),
            );
        }
    };
    let [arg] = exact_args(args, path, span)?;
    Ok(ctor(lower_expr(context, arg)?))
}

fn lower_control_intrinsic(
    path: &CHLIdent,
    next_path: &str,
    args: &[HIRExpression],
    span: &TokenRange,
) -> CHLResult<HMIRControlOp> {
    let op = match next_path {
        "break" => HMIRControlOp::Break,
        "continue" => HMIRControlOp::Continue,
        "unreachable" => HMIRControlOp::Unreachable,
        _ => {
            return log_hir_error(
                span,
                &parse::UNKNOWN_NAME,
                ("control intrinsic".into(), format!("@{path}")),
            );
        }
    };
    let [] = exact_args(args, path, span)?;
    Ok(op)
}

fn lower_type_intrinsic<'a>(
    context: &mut BodyLowering<'a>,
    path: &CHLIdent,
    next_path: &str,
    args: &'a [HIRExpression],
    span: &TokenRange,
) -> CHLResult<HMIRTypeOp> {
    let ctor = match next_path {
        "pointer_inner" => HMIRTypeOp::PointerInner,
        "reference_inner" => HMIRTypeOp::ReferenceInner,
        "type_of" => HMIRTypeOp::TypeOf,
        "decay" => HMIRTypeOp::Decay,
        "unqualify" => HMIRTypeOp::Unqualify,
        "is_int" => HMIRTypeOp::IsInt,
        "is_float" => HMIRTypeOp::IsFloat,
        "is_pointer" => HMIRTypeOp::IsPointer,
        "is_signed" => HMIRTypeOp::IsSigned,
        "is_reference" => HMIRTypeOp::IsReference,
        "is_const" => HMIRTypeOp::IsConst,
        "is_nodrop" => HMIRTypeOp::IsNodrop,
        "is_nocopy" => HMIRTypeOp::IsNocopy,
        "is_unsafe_move" => HMIRTypeOp::IsUnsafeMove,
        _ => {
            return log_hir_error(
                span,
                &parse::UNKNOWN_NAME,
                ("type intrinsic".into(), format!("@{path}")),
            );
        }
    };
    let [arg] = exact_args(args, path, span)?;
    Ok(ctor(lower_expr(context, arg)?))
}

fn lower_internal_intrinsic<'a>(
    context: &mut BodyLowering<'a>,
    path: &CHLIdent,
    next_path: &str,
    args: &'a [HIRExpression],
    span: &TokenRange,
) -> CHLResult<HMIRInternalOp> {
    match next_path {
        "assert" => {
            let (condition, message) = match args {
                [condition] => (condition, None),
                [condition, message] => match &message.kind {
                    HIRExprKind::StringLiteral { val, .. } => (condition, Some(val.clone())),
                    _ => {
                        let subject = format!("argument 2 of intrinsic '@{path}'");
                        return log_hir_error(
                            &message.range,
                            &typecheck::UNEXPECTED_KIND,
                            (subject, "a string literal".into()),
                        );
                    }
                },
                _ => {
                    return log_hir_error(
                        span,
                        &typecheck::ARGUMENT_COUNT,
                        (format!("intrinsic '@{path}'"), 1, args.len(), false),
                    );
                }
            };
            let condition = lower_expr(context, condition)?;
            Ok(HMIRInternalOp::Assert { condition, message })
        }
        "assume" => {
            let [condition] = exact_args(args, path, span)?;
            Ok(HMIRInternalOp::Assume(lower_expr(context, condition)?))
        }
        "trap" => {
            let [] = exact_args(args, path, span)?;
            Ok(HMIRInternalOp::Trap)
        }
        _ => log_hir_error(
            span,
            &parse::UNKNOWN_NAME,
            ("internal intrinsic".into(), format!("@{path}")),
        ),
    }
}

fn lower_temp_intrinsic<'a>(
    context: &mut BodyLowering<'a>,
    path: &CHLIdent,
    next_path: &str,
    args: &'a [HIRExpression],
    span: &TokenRange,
) -> CHLResult<HMIRTempOp> {
    match next_path {
        "str_concat" => {
            let [lhs, rhs] = exact_args(args, path, span)?;
            let lhs = lower_expr(context, lhs)?;
            let rhs = lower_expr(context, rhs)?;
            Ok(HMIRTempOp::StrConcat { lhs, rhs })
        }
        _ => log_hir_error(
            span,
            &parse::UNKNOWN_NAME,
            ("temporary intrinsic".into(), format!("@{path}")),
        ),
    }
}

fn exact_args<'a, const N: usize>(
    args: &'a [HIRExpression],
    path: &CHLIdent,
    span: &TokenRange,
) -> CHLResult<[&'a HIRExpression; N]> {
    if args.len() != N {
        return log_hir_error(
            span,
            &typecheck::ARGUMENT_COUNT,
            (format!("intrinsic '@{path}'"), N, args.len(), false),
        );
    }
    Ok(std::array::from_fn(|index| &args[index]))
}
