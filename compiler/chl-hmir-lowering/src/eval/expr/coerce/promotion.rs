use chl_hmir::ty::Contextuality;
use chl_hmir::ty::{
    HMIRTypeID, HMIRTypeKind, HMIRUndefined, PointerKind,
    context::HMIRTypeContext,
    intrinsic::{HMIRFloatType, HMIRFloatWidth, HMIRIntWidth},
};
use chl_log::{CHLResult, catalogue::typecheck};
use chl_tokens::TokenRange;

use std::cmp::Ordering;

use super::Coercion;
use crate::value::immediate::HMIRImmValue;
use crate::{
    emit,
    env::function::LocalLoweringContext,
    eval::{expr, flow, staged, types},
    log::hmir_error,
    value::{self, HMIRValue, HMIRValueKind},
};

pub(crate) fn std_rvalue(
    context: &mut LocalLoweringContext,
    value: HMIRValue,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    rvalue(context, value, false, span)
}

fn rvalue(
    context: &mut LocalLoweringContext,
    mut value: HMIRValue,
    decay_comptime_arrays: bool,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    loop {
        match step(context, value, decay_comptime_arrays, span)? {
            Coercion::Applied(promoted) => value = promoted,
            Coercion::Unapplied(value) => return Ok(value),
        }
    }
}

// The rvalue a C operator or a variadic argument takes, where a function decays to a pointer to it
pub(crate) fn operand(
    context: &mut LocalLoweringContext,
    value: HMIRValue,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let value = rvalue(context, value, true, span)?;
    if context.is_comptime()
        && matches!(
            context.env().resolve_kind(value.ty()),
            HMIRTypeKind::Staged(_, Contextuality::Independent)
        )
    {
        let value = flow::top(staged::materialize(context, value, span))?;
        return operand(context, value, span);
    }
    match function_pointer(context, value, span)? {
        Coercion::Applied(value) | Coercion::Unapplied(value) => Ok(value),
    }
}

pub(crate) fn function_pointer(
    context: &mut LocalLoweringContext,
    value: HMIRValue,
    span: &TokenRange,
) -> CHLResult<Coercion> {
    let function = context.env().referent(value.ty());
    if types::runtime_function(context.env(), function) {
        address(context, value, function, span)
    } else {
        Ok(Coercion::Unapplied(value))
    }
}

pub(crate) fn step(
    context: &mut LocalLoweringContext,
    value: HMIRValue,
    decay_comptime_arrays: bool,
    span: &TokenRange,
) -> CHLResult<Coercion> {
    let env = context.env();
    let subject = env.referent(value.ty());
    let strong = env.strong_identifier(subject).is_some();
    match env.resolve_kind(subject) {
        HMIRTypeKind::Staged(..) if !strong && context.is_runtime() && subject == value.ty() => {
            let value = match flow::top(flow::catch_diverged(staged::materialize(
                context, value, span,
            )))? {
                Some(value) => value,
                None => {
                    let ty = types::realize(context.env_mut(), HMIRTypeKind::Unreachable, span);
                    value::unit(context.env()).with_ty(ty)
                }
            };
            Ok(Coercion::Applied(value))
        }
        HMIRTypeKind::Str(_)
        | HMIRTypeKind::Array { .. }
        | HMIRTypeKind::Undefined(HMIRUndefined::Array { .. })
            if !strong && (decay_comptime_arrays || !types::comptime_only(env, subject)) =>
        {
            if types::is_unaligned(env, value.ty()) {
                let usage = "take the address of".into();
                return Err(hmir_error(span, &typecheck::PACKED_FIELD_REFERENCE, usage));
            }
            let element =
                types::element(context, subject, span).expect("an array has an element type");
            let strip_align = chl_hmir::ty::aggregate::HMIRTypeSemantics {
                alignment: Some(1),
                ..Default::default()
            };
            let element = types::qualify::remove(context, element, strip_align, span);
            let value = match context.env().is_reference(value.ty()) {
                true => value,
                false => super::temporary(context, &value, span)?,
            };
            address(context, value, element, span)
        }
        HMIRTypeKind::Function { .. }
            if subject != value.ty() && !types::runtime_function(env, subject) =>
        {
            function(context, value, subject, span).map(Coercion::Applied)
        }
        HMIRTypeKind::Function { .. } => Ok(Coercion::Unapplied(value)),
        _ if subject != value.ty() => {
            reference_load(context, value, subject, span).map(Coercion::Applied)
        }
        _ => Ok(Coercion::Unapplied(value)),
    }
}

// A comptime function read through its reference: a definition is the function itself, storage holds one
pub(super) fn function(
    context: &mut LocalLoweringContext,
    value: HMIRValue,
    subject: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    if value::as_function(&value).is_some()
        || value.is_application()
        || matches!(
            value.kind(),
            HMIRValueKind::Immediate(HMIRImmValue::Reify { .. } | HMIRImmValue::Constructor { .. })
        )
    {
        Ok(value.with_ty(subject))
    } else {
        reference_load(context, value, subject, span)
    }
}

fn address(
    context: &mut LocalLoweringContext,
    value: HMIRValue,
    pointee: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<Coercion> {
    emit::storage::require_live(context, &value, span)?;
    let pointer = types::pointer(context.env_mut(), pointee, PointerKind::Standard, span);
    Ok(Coercion::Applied(value.with_ty(pointer)))
}

pub fn reference_load(
    context: &mut LocalLoweringContext,
    value: HMIRValue,
    inner: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let env = context.env();

    if env.is_nocopy(inner) {
        let args = (types::name(env, value.ty()), types::name(env, inner));
        return Err(hmir_error(span, &typecheck::INVALID_CONVERSION, args));
    }

    let semantics = env.semantics(inner);
    let external_write = matches!(value.kind(), HMIRValueKind::Immediate(_));

    if semantics.volatile {
        expr::require_impure(context, span, "reading a volatile value")?;
    } else if external_write && (!semantics.constant && context.is_runtime()) {
        expr::require_impure(context, span, "reading a mutable pointer")?;
    }

    emit::storage::read(context, &value, span)
}

pub(super) fn integer(
    context: &mut LocalLoweringContext,
    ty: HMIRTypeID,
    span: &TokenRange,
) -> HMIRTypeID {
    match context.env().resolve_kind(ty) {
        HMIRTypeKind::Int(int) if int.width() < HMIRIntWidth::I32 && context.env().strong_identifier(ty).is_none() => {
            types::int(context.env_mut(), HMIRIntWidth::I32, true, span)
        }
        _ => ty,
    }
}

// What an argument that no parameter gives a type to is passed as
pub(super) fn argument(
    context: &mut LocalLoweringContext,
    ty: HMIRTypeID,
    span: &TokenRange,
) -> HMIRTypeID {
    match context.env().resolve_kind(ty) {
        HMIRTypeKind::Float(float) if float.width() < HMIRFloatWidth::F64 => {
            let kind = HMIRTypeKind::Float(HMIRFloatType::new(HMIRFloatWidth::F64));
            types::realize(context.env_mut(), kind, span)
        }
        _ => integer(context, ty, span),
    }
}

pub(crate) fn common(
    context: &mut LocalLoweringContext,
    lhs: HMIRTypeID,
    rhs: HMIRTypeID,
    span: &TokenRange,
) -> Option<HMIRTypeID> {
    let env = context.env();
    let identities = (env.strong_identifier(lhs), env.strong_identifier(rhs));
    if identities.0.is_some() || identities.1.is_some() {
        return (identities.0 == identities.1 && (env.is_int(lhs) || env.is_float(lhs))).then_some(lhs);
    }
    let lhs = integer(context, lhs, span);
    let rhs = integer(context, rhs, span);
    let kinds = (
        context.env().resolve_kind(lhs).clone(),
        context.env().resolve_kind(rhs).clone(),
    );
    match kinds {
        (HMIRTypeKind::Float(left), HMIRTypeKind::Float(right)) => {
            let kind = HMIRTypeKind::Float(HMIRFloatType::new(left.width().max(right.width())));
            Some(types::realize(context.env_mut(), kind, span))
        }
        (HMIRTypeKind::Float(_), HMIRTypeKind::Int(_)) => Some(lhs),
        (HMIRTypeKind::Int(_), HMIRTypeKind::Float(_)) => Some(rhs),
        (HMIRTypeKind::Int(left), HMIRTypeKind::Int(right)) => {
            let (width, signed) = match left.width().cmp(&right.width()) {
                Ordering::Equal => (left.width(), left.signed() && right.signed()),
                Ordering::Greater => (left.width(), left.signed()),
                Ordering::Less => (right.width(), right.signed()),
            };
            Some(types::int(context.env_mut(), width, signed, span))
        }
        _ => None,
    }
}
