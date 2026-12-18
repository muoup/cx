mod symbolic;

use chl_hmir::{
    HMIRBodyContext, HMIRBuiltinOp, HMIRMemberStep,
    ty::{HMIRTypeID, HMIRTypeKind, HMIRUndefined, context::HMIRTypeContext, intrinsic::HMIRIntWidth},
};
use chl_log::{
    CHLResult,
    catalogue::{mir, typecheck},
    error::CHLError,
};
use chl_tokens::TokenRange;

use crate::{
    emit::comptime::int,
    env::{
        HMIREnvironment,
        function::{
            LocalLoweringContext,
            memory::{layout, member_layout},
        },
        resolver::{RecordedLayout, demand},
    },
    eval::{EvalResult, aggregate, deduce, eval_comptime, flow::Evaluation, types},
    log::hmir_error,
    value::{self, HMIRValue},
};

use symbolic::LayoutDemand;

pub(crate) fn access_alignment(
    env: &mut HMIREnvironment,
    ty: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<usize> {
    let ty = match *env.resolve_kind(ty) {
        HMIRTypeKind::Undefined(HMIRUndefined::Array { element }) => element,
        HMIRTypeKind::Void | HMIRTypeKind::Function { .. } => return Ok(1),
        _ => ty,
    };
    if !demand::complete(env, ty)? {
        return Ok(1);
    }
    Ok(layout(env, ty, span)?.alignment())
}

pub(crate) fn verify_symbolic_layout(
    env: &mut HMIREnvironment,
    ty: HMIRTypeID,
    recorded: RecordedLayout,
    span: &TokenRange,
) -> CHLResult<()> {
    if recorded.full.is_none() && recorded.alignment.is_none() {
        return Ok(());
    }
    if !types::is_complete(env, ty) {
        return Ok(());
    }
    let actual = layout(env, ty, span)?;
    if let Some(expected) = recorded.full {
        debug_assert_eq!(
            actual,
            expected,
            "symbolic layout mismatch for '{}'",
            types::name(env, ty),
        );
    }
    if let Some(expected) = recorded.alignment {
        debug_assert_eq!(
            actual.alignment(),
            expected,
            "symbolic alignment mismatch for '{}'",
            types::name(env, ty),
        );
    }
    Ok(())
}

pub(crate) fn eval_layout(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    op: &HMIRBuiltinOp,
) -> EvalResult<Evaluation<HMIRValue>> {
    let (HMIRBuiltinOp::SizeOf(subject)
    | HMIRBuiltinOp::AlignOf(subject)
    | HMIRBuiltinOp::OffsetOf { ty: subject, .. }) = op
    else {
        unreachable!("only layout queries are evaluated here")
    };

    let subject = deduce::subject(context, body, *subject)?;
    let (span, op) = (span.clone(), op.clone());

    subject.and_then(context, body, move |context, body, ty| {
        let width = HMIRIntWidth::pointer_width(context.env().architecture());
        let size_type = types::int(context.env_mut(), width, false, &span);
        let value = if demand::complete(context.env_mut(), ty)? {
            match &op {
                HMIRBuiltinOp::SizeOf(_) => layout(context.env_mut(), ty, &span)?.size() as i128,
                HMIRBuiltinOp::AlignOf(_) => {
                    layout(context.env_mut(), ty, &span)?.alignment() as i128
                }
                HMIRBuiltinOp::OffsetOf { member, .. } => {
                    offset(context, body, ty, member, size_type, &span)?
                }
                _ => unreachable!("only layout queries are evaluated here"),
            }
        } else {
            match &op {
                HMIRBuiltinOp::SizeOf(_) => {
                    let Some(computed) =
                        symbolic::resolve_type(context, ty, LayoutDemand::Full, &span)?
                    else {
                        return Err(incomplete_type(context, ty, &span).into());
                    };
                    computed.size() as i128
                }
                HMIRBuiltinOp::AlignOf(_) => {
                    let Some(computed) =
                        symbolic::resolve_type(context, ty, LayoutDemand::AlignOnly, &span)?
                    else {
                        return Err(incomplete_type(context, ty, &span).into());
                    };
                    computed.alignment() as i128
                }
                HMIRBuiltinOp::OffsetOf { member, .. } => {
                    let Some(computed) =
                        symbolic::resolve_offset(context, body, ty, member, size_type, &span)?
                    else {
                        return Err(incomplete_type(context, ty, &span).into());
                    };
                    computed
                }
                _ => unreachable!("only layout queries are evaluated here"),
            }
        };
        Ok(Evaluation::Ready(value::int(
            context.env(),
            value,
            size_type,
        )))
    })
}

fn offset(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    mut current: HMIRTypeID,
    member: &[HMIRMemberStep],
    size_type: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<i128> {
    let mut offset = 0i128;
    for step in member {
        match step {
            HMIRMemberStep::Field(name) => {
                let Some(path) = aggregate::member_path(context.env(), current, name) else {
                    let member = (types::name(context.env(), current), name.to_string());
                    return Err(hmir_error(span, &typecheck::UNKNOWN_MEMBER, member));
                };
                for index in path {
                    let (field_ty, field_offset) = field(context, current, index, span)?;
                    current = field_ty;
                    offset = offset.wrapping_add(field_offset as i128);
                }
            }
            HMIRMemberStep::Index(index) => {
                let index_span = body.expr(*index).span();
                let Some(element) = context.env().array_inner(current) else {
                    let mismatch = (
                        "offsetof subscript".into(),
                        "an array member".into(),
                        types::name(context.env(), current),
                    );
                    return Err(hmir_error(index_span, &typecheck::TYPE_MISMATCH, mismatch));
                };
                let element_size = layout(context.env_mut(), element, span)?.size() as i128;
                let value = eval_comptime(context, body, *index, Some(size_type))?;
                let (HMIRTypeKind::Int(int_type), Some(value)) = (
                    context.env().resolve_kind(value.ty()),
                    value::as_int(&value),
                ) else {
                    let subject = ("offsetof subscript".into(), "integer".into());
                    return Err(hmir_error(index_span, &mir::EXPECTED_CONSTANT, subject));
                };

                let index = int::normalize(value, *int_type);
                offset = offset.wrapping_add(element_size.wrapping_mul(index));
                current = element;
            }
        }
    }
    Ok(offset)
}

fn field(
    context: &mut LocalLoweringContext,
    owner: HMIRTypeID,
    index: usize,
    span: &TokenRange,
) -> CHLResult<(HMIRTypeID, usize)> {
    let missing = || {
        hmir_error(
            span,
            &mir::MISSING_ENTITY,
            (format!("field {index}"), "aggregate layout".into()),
        )
    };
    let field = aggregate::member_fields(context.env(), owner)
        .get(index)
        .ok_or_else(missing)?;
    if field.bit_width().is_some() {
        let form = ("offsetof".into(), "bit-field member".into());
        return Err(hmir_error(span, &typecheck::INVALID_FORM, form));
    }

    let field_ty = *field.ty();
    Ok((
        field_ty,
        member_layout(context.env_mut(), owner, index, span)?.0,
    ))
}

fn incomplete_type(context: &LocalLoweringContext, ty: HMIRTypeID, span: &TokenRange) -> CHLError {
    let subject = format!("operand of type '{}'", types::name(context.env(), ty));
    hmir_error(span, &typecheck::INCOMPLETE_TYPE, subject)
}
