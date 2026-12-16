use chl_hir::ast::types::Qualifier;
pub(crate) mod call;
pub(crate) mod control;
pub(crate) mod intrinsic;
pub(crate) mod literal;
pub(crate) mod op;
pub(crate) mod pattern;

use chl_hir::ast::expression::{
    HIRBinOp, HIRBlockKind, HIRClosureParam, HIRExprKind, HIRExpression, HIRInitIndex,
    HIRMemberDesignator, HIRUnpackBinding,
};
use chl_hir::ast::types::HIRType;
use chl_hmir::{
    HMIRAggregateOp, HMIRControlOp,
    expr::{
        HMIRExprID, HMIRExprKind, literal::HMIRLiteral,
        op::{HMIRMemberStep, HMIRTypeOp},
    },
    ty::intrinsic::{HMIRIntType, HMIRIntWidth},
};
use chl_intrinsics::{Intrinsic, VAIntrinsic};
use chl_log::{
    CHLResult,
    catalogue::{mir, typecheck},
};
use chl_namespace::module::QualifiedName;
use chl_tokens::TokenRange;
use chl_util::{identifier::CHLIdent, linkage::LinkageMode};

use crate::{
    body::{BodyLowering, ScopeKind, Symbol, lower_static},
    expr::call::lower_call,
    expr::intrinsic::lower_intrinsic,
    expr::control::{lower_case, lower_for, lower_if, lower_match, lower_switch, lower_while},
    expr::literal::{lower_float_literal, lower_int_literal},
    expr::op::{lower_binop, lower_unop},
    log::log_hir_error,
    ty::lower_type,
};

pub(crate) fn lower_expr<'a>(
    context: &mut BodyLowering<'a>,
    expr: &'a HIRExpression,
) -> CHLResult<HMIRExprID> {
    let span = &expr.range;
    Ok(match &expr.kind {
        HIRExprKind::Taken => {
            return log_hir_error(span, &mir::MALFORMED_HIR, "expression was taken".into());
        }
        HIRExprKind::Then => {
            let statements = context.lower_block_statements()?;
            let body = context.block(statements, false, false, span);
            context.push(
                HMIRExprKind::Quote {
                    params: Vec::new(),
                    body,
                    qualifier: None,
                },
                span,
            )
        }
        HIRExprKind::Void => context.push(HMIRExprKind::Literal(HMIRLiteral::Unit), span),

        HIRExprKind::Identifier { name } => lower_identifier(context, name, span)?,
        HIRExprKind::Type(ty) => lower_type(context, ty)?,
        HIRExprKind::Hole => context.hole(span),
        HIRExprKind::HoleBinding(name) => context.bind_parameter_hole(name, span)?,
        HIRExprKind::ScopeAccess { base, member } => {
            let base = lower_scope_base(context, base)?;
            let member = member.clone();
            context.push(HMIRExprKind::ScopeAccess { base, member }, span)
        }
        HIRExprKind::IntLiteral {
            magnitude,
            base,
            suffix,
        } => lower_int_literal(context, *magnitude, *base, *suffix, span)?,
        HIRExprKind::BoolLiteral(value) => {
            let ty = HMIRIntType::new(HMIRIntWidth::I1, false);
            context.int_literal(ty, *value as i128, span)
        }
        HIRExprKind::FloatLiteral { val, suffix } => {
            lower_float_literal(context, *val, *suffix, span)?
        }
        HIRExprKind::StringLiteral { val, c_mode } => {
            context.push(HMIRExprKind::Literal(HMIRLiteral::Str(val.clone(), *c_mode)), span)
        }

        HIRExprKind::If {
            condition,
            then_branch,
            else_branch,
        } => lower_if(
            context,
            condition,
            then_branch,
            else_branch.as_deref(),
            true,
            span,
        )?,
        HIRExprKind::Ternary {
            condition,
            then_branch,
            else_branch,
        } => lower_if(
            context,
            condition,
            then_branch,
            Some(else_branch),
            false,
            span,
        )?,
        HIRExprKind::While {
            condition,
            body,
            pre_eval,
        } => lower_while(context, condition, body, *pre_eval, span)?,
        HIRExprKind::For {
            init,
            condition,
            increment,
            body,
        } => lower_for(context, init, condition.as_deref(), increment, body, span)?,
        HIRExprKind::Match { condition, arms } => lower_match(context, condition, arms, span)?,
        HIRExprKind::Switch { condition, body } => lower_switch(context, condition, body, span)?,
        HIRExprKind::Case { value, statement } => {
            lower_case(context, value.as_deref(), statement, span)?
        }

        HIRExprKind::SizeOfExpr { expr: operand } => {
            let operand = lower_expr(context, operand)?;
            context.type_op(HMIRTypeOp::SizeOf(operand), span)
        }
        HIRExprKind::SizeOfType { ty } => {
            let ty = lower_type(context, ty)?;
            context.type_op(HMIRTypeOp::SizeOf(ty), span)
        }
        HIRExprKind::AlignOfExpr { expr: operand } => {
            let operand = lower_expr(context, operand)?;
            context.type_op(HMIRTypeOp::AlignOf(operand), span)
        }
        HIRExprKind::AlignOfType { ty } => {
            let ty = lower_type(context, ty)?;
            context.type_op(HMIRTypeOp::AlignOf(ty), span)
        }
        HIRExprKind::OffsetOf { ty, member } => {
            let ty = lower_type(context, ty)?;
            let member = member
                .iter()
                .map(|step| match step {
                    HIRMemberDesignator::Field(name) => Ok(HMIRMemberStep::Field(name.clone())),
                    HIRMemberDesignator::Index(index) => {
                        Ok(HMIRMemberStep::Index(lower_expr(context, index)?))
                    }
                })
                .collect::<CHLResult<_>>()?;
            context.type_op(HMIRTypeOp::OffsetOf { ty, member }, span)
        }

        HIRExprKind::VarDeclaration {
            ty,
            name,
            initial_value,
            linkage: linkage @ (LinkageMode::Static | LinkageMode::Extern),
            section,
        } if !context.comptime() => {
            lower_static(
                context,
                name,
                ty,
                initial_value.as_deref(),
                *linkage,
                section.clone(),
                span,
            )?;
            context.push(HMIRExprKind::Literal(HMIRLiteral::Unit), span)
        }
        HIRExprKind::VarDeclaration {
            ty,
            name,
            initial_value,
            ..
        } => lower_declaration(context, ty, name, initial_value.as_deref(), span)?,
        HIRExprKind::Call { .. }
        | HIRExprKind::BinOp {
            op: HIRBinOp::Pipe { .. } | HIRBinOp::BackwardPipe,
            ..
        } => context.scoped(|this| lower_call(this, expr, Vec::new(), Vec::new()))?,
        HIRExprKind::BinOp { lhs, rhs, op } => lower_binop(context, op, lhs, rhs, span)?,
        HIRExprKind::UnOp { operand, operator } => lower_unop(context, operator, operand, span)?,

        HIRExprKind::Block { exprs, kind } => lower_block(context, exprs, *kind, span)?,

        HIRExprKind::Defer { expr: inner } => {
            let inner = lower_expr(context, inner)?;
            context.control(HMIRControlOp::Defer(inner), span)
        }
        HIRExprKind::Unsafe { expr: inner } => {
            let inner = lower_expr(context, inner)?;
            context.control(HMIRControlOp::Unsafe(inner), span)
        }
        HIRExprKind::Closure { params, body } => {
            lower_quote(context, params, None, span, |this| lower_expr(this, body))?
        }
        HIRExprKind::Emit {
            expr: inner,
            qualifier,
        } => lower_quote(context, &[], Some(*qualifier), span, |this| {
            lower_expr(this, inner)
        })?,
        HIRExprKind::Comptime { expr: inner } => {
            let inner = context.with_stage(true, |context| lower_expr(context, inner))?;
            context.push(HMIRExprKind::Comptime(inner), span)
        }

        HIRExprKind::Break => context.control(HMIRControlOp::Break, span),
        HIRExprKind::Continue => context.control(HMIRControlOp::Continue, span),
        HIRExprKind::Goto { name } => context.control(HMIRControlOp::Goto(name.clone()), span),
        HIRExprKind::IndirectGoto { target } => {
            let target = lower_expr(context, target)?;
            context.control(HMIRControlOp::IndirectGoto(target), span)
        }
        HIRExprKind::LabelAddress { name } => context.label_address(name, span),
        HIRExprKind::Label { name, statement } => {
            let name = name.clone();
            let body = lower_expr(context, statement)?;
            context.push(HMIRExprKind::Label { name, body }, span)
        }
        HIRExprKind::Return { value } => {
            let value = lower_optional(context, value.as_deref())?;
            context.control(HMIRControlOp::Return(value), span)
        }
        HIRExprKind::Yield { value } => {
            let value = lower_optional(context, value.as_deref())?;
            context.control(HMIRControlOp::Yield(value), span)
        }

        HIRExprKind::Reify { signature, value } => {
            let signature = context.with_stage(true, |this| lower_expr(this, signature))?;
            let value = context.with_stage(true, |this| lower_expr(this, value))?;
            context.push(HMIRExprKind::Reify { signature, value }, span)
        }
        HIRExprKind::Intrinsic { path, args } => lower_intrinsic(context, path, args, span)?,
        HIRExprKind::NamedArgument { .. } => {
            return log_hir_error(
                span,
                &typecheck::INVALID_CONTEXT,
                ("a named argument".into(), "anything but a call".into()),
            );
        }
        HIRExprKind::Unpack {
            expr: inner,
            bindings,
        } => lower_unpack(context, inner, bindings, span)?,

        HIRExprKind::InitializerList { indices } => {
            lower_initializer(context, None, indices, span)?
        }

        HIRExprKind::VaArg { list, ty } => {
            let list = lower_expr(context, list)?;
            let ty = lower_type(context, ty)?;
            context.push(
                HMIRExprKind::Intrinsic(Intrinsic::VA(VAIntrinsic::Arg { list, ty })),
                span,
            )
        }
    })
}

fn lower_optional<'a>(
    context: &mut BodyLowering<'a>,
    expr: Option<&'a HIRExpression>,
) -> CHLResult<Option<HMIRExprID>> {
    expr.map(|expr| lower_expr(context, expr)).transpose()
}

fn lower_block<'a>(
    context: &mut BodyLowering<'a>,
    exprs: &'a [HIRExpression],
    kind: HIRBlockKind,
    span: &TokenRange,
) -> CHLResult<HMIRExprID> {
    let yields = match kind {
        HIRBlockKind::Sequence => {
            let statements = exprs
                .iter()
                .map(|expr| lower_expr(context, expr))
                .collect::<CHLResult<_>>()?;
            return Ok(context.block(statements, false, false, span));
        }
        HIRBlockKind::Statement => false,
        HIRBlockKind::Expression => true,
    };
    let statements = lower_scope_statements(context, exprs)?;

    Ok(context.block(statements, true, yields, span))
}

pub(crate) fn lower_scope_statements<'a>(
    context: &mut BodyLowering<'a>,
    statements: &'a [HIRExpression],
) -> CHLResult<Vec<HMIRExprID>> {
    let scope = ScopeKind::Block {
        statements,
        next: 0,
    };
    context.scoped_as(scope, BodyLowering::lower_block_statements)
}

pub(crate) fn lower_identifier(
    context: &mut BodyLowering<'_>,
    name: &QualifiedName,
    span: &TokenRange,
) -> CHLResult<HMIRExprID> {
    Ok(match context.lookup(name, None) {
        Symbol::Local(local) => context.push(HMIRExprKind::Local(local), span),
        Symbol::Def(def) => context.push(HMIRExprKind::Def(def), span),
        Symbol::Name => context.push(
            HMIRExprKind::Name {
                name: name.clone(),
                tag: None,
            },
            span,
        ),
    })
}

// The type a 'base::variant(...)' constructor builds. A base left to the compiler, '_' or a
// generator applied to holes, is completed from the type the value is expected to have.
fn lower_scope_base<'a>(
    context: &mut BodyLowering<'a>,
    base: &'a HIRExpression,
) -> CHLResult<HMIRExprID> {
    match &base.kind {
        HIRExprKind::Hole => Ok(context.hole(&base.range)),
        HIRExprKind::Type(ty) => lower_type(context, ty),
        _ => lower_expr(context, base),
    }
}

fn lower_declaration<'a>(
    context: &mut BodyLowering<'a>,
    ty: &'a HIRType,
    name: &CHLIdent,
    initial_value: Option<&'a HIRExpression>,
    span: &TokenRange,
) -> CHLResult<HMIRExprID> {
    let local_ty = lower_type(context, ty)?;
    let local = context.declare_local(Some(name), local_ty, span);
    let initializer = initial_value
        .map(|value| lower_initial_value(context, local_ty, value))
        .transpose()?;

    Ok(context.push(HMIRExprKind::Let { local, initializer }, span))
}

// An initializer list shares the lowered type of its declaration: lowering an aggregate declared
// in place a second time would make a distinct type of it
pub(crate) fn lower_initial_value<'a>(
    context: &mut BodyLowering<'a>,
    ty: HMIRExprID,
    value: &'a HIRExpression,
) -> CHLResult<HMIRExprID> {
    match &value.kind {
        HIRExprKind::InitializerList { indices } => {
            lower_initializer(context, Some(ty), indices, &value.range)
        }
        _ => lower_expr(context, value),
    }
}

fn lower_initializer<'a>(
    context: &mut BodyLowering<'a>,
    ty: Option<HMIRExprID>,
    indices: &'a [HIRInitIndex],
    span: &TokenRange,
) -> CHLResult<HMIRExprID> {
    let ty = ty.unwrap_or_else(|| context.hole(span));
    let fields = indices
        .iter()
        .map(|index| {
            let value = match &index.value.kind {
                HIRExprKind::InitializerList { indices } => {
                    lower_initializer(context, None, indices, &index.value.range)?
                }
                _ => lower_expr(context, &index.value)?,
            };
            Ok((index.name.as_deref().map(CHLIdent::from), value))
        })
        .collect::<CHLResult<_>>()?;

    Ok(context.aggregate_op(HMIRAggregateOp::Initialize { ty, fields }, span))
}

fn lower_unpack<'a>(
    context: &mut BodyLowering<'a>,
    inner: &'a HIRExpression,
    bindings: &[HIRUnpackBinding],
    span: &TokenRange,
) -> CHLResult<HMIRExprID> {
    let value = lower_expr(context, inner)?;
    let bindings = bindings
        .iter()
        .map(|binding| {
            let ty = context.hole(span);
            let local = context.declare_local(Some(&binding.binding), ty, span);
            (binding.field.clone(), local)
        })
        .collect();

    Ok(context.aggregate_op(HMIRAggregateOp::Unpack { value, bindings }, span))
}

pub(crate) fn lower_quote<'a>(
    context: &mut BodyLowering<'a>,
    params: &'a [HIRClosureParam],
    qualifier: Option<Qualifier>,
    span: &TokenRange,
    lower_body: impl FnOnce(&mut BodyLowering<'a>) -> CHLResult<HMIRExprID>,
) -> CHLResult<HMIRExprID> {
    let types = params
        .iter()
        .map(|param| lower_type(context, &param.ty))
        .collect::<CHLResult<Vec<_>>>()?;

    context.with_stage(false, |this| {
        this.scoped_as(ScopeKind::Staged, |this| {
            let params = params
                .iter()
                .zip(types)
                .map(|(param, ty)| this.declare(Some(&param.name), ty, false, &param.range))
                .collect();
            let body = lower_body(this)?;

            Ok(this.push(
                HMIRExprKind::Quote {
                    params,
                    body,
                    qualifier,
                },
                span,
            ))
        })
    })
}
