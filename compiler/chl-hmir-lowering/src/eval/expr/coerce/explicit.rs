use chl_hmir::ty::{HMIRNominal, HMIRTypeID, HMIRTypeKind, PointerKind, context::HMIRTypeContext};
use chl_log::CHLResult;
use chl_tokens::TokenRange;

use crate::{
    env::{HMIREnvironment, function::LocalLoweringContext},
    eval::{
        coerce::{
            self, Coercion, applied, implicit, is_char, pointer_pointees, promotion, qualified,
        },
        expr, place, types,
    },
    value::{self, HMIRValue, HMIRValueKind, immediate::HMIRImmValue},
};

pub(crate) fn standard(
    context: &mut LocalLoweringContext,
    value: HMIRValue,
    target: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let source = value.ty();
    if nominal_reference(context.env(), source, target) {
        return Ok(value.with_ty(target));
    }
    let coercion = match context.env().is_void(target) {
        true => Coercion::Applied(value::unit(context.env()).with_ty(target)),
        false => implicit::convert(context, value, target, span, true)?
            .or_else(|value| extension(context, value, target, span))?,
    };
    applied(context, coercion, source, target, span)
}

fn nominal_reference(env: &HMIREnvironment, source: HMIRTypeID, target: HMIRTypeID) -> bool {
    let (
        HMIRTypeKind::ReferenceTo {
            inner: from,
            bitfield: None,
            unaligned: false,
        },
        HMIRTypeKind::ReferenceTo {
            inner: to,
            bitfield: None,
            unaligned: false,
        },
    ) = (env.resolve_kind(source), env.resolve_kind(target))
    else {
        return false;
    };
    preserves_semantics(env, source, target)
        && (unwraps_nominal(env, source, target)
            || (env.strong_id(source) == env.strong_id(target)
                && unwraps_nominal(env, *from, *to)
                && preserves_semantics(env, *from, *to)))
}

fn unwraps_nominal(env: &HMIREnvironment, source: HMIRTypeID, target: HMIRTypeID) -> bool {
    matches!(
        env.resolve_type_id(env.underlying(source)).kind(),
        HMIRTypeKind::Nominal(HMIRNominal::Strong(inner))
            if types::base_identity(env, *inner) == types::base_identity(env, target)
    )
}

fn preserves_semantics(env: &HMIREnvironment, source: HMIRTypeID, target: HMIRTypeID) -> bool {
    let (from_q, to_q) = (env.qualifiers(source), env.qualifiers(target));
    let (from_t, to_t) = (env.traits(source), env.traits(target));
    let align_ok = match (env.alignment(source), env.alignment(target)) {
        (Some(from), Some(to)) => from <= to,
        (None, _) => true,
        (Some(_), None) => false,
    };
    from_q.apply(to_q) == to_q
        && from_t.move_semantics == to_t.move_semantics
        && from_t.apply(to_t) == to_t
        && align_ok
}

fn extension(
    context: &mut LocalLoweringContext,
    value: HMIRValue,
    target: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<Coercion> {
    let subject = context.env().referent(value.ty());
    let array = context.env().is_array(subject);
    let value = match array || context.env().pointer_inner(subject).is_some() {
        true => promotion::std_rvalue(context, value, span)?,
        false => value,
    };
    let env = context.env();
    let source = value.ty();
    if env.traits(source).move_semantics != env.traits(target).move_semantics {
        return Ok(Coercion::Unapplied(value));
    }
    Ok(match (env.resolve_kind(source), env.resolve_kind(target)) {
        (
            HMIRTypeKind::PointerTo {
                inner: from,
                kind: source_kind,
            },
            HMIRTypeKind::PointerTo {
                inner: to,
                kind: target_kind,
            },
        ) => {
            let checked = *source_kind == PointerKind::Standard
                && *target_kind == PointerKind::NonNull
                && pointer_pointees(env, *from, *to, *target_kind)
                && qualified(env, source, target);
            let needs_check =
                *source_kind == PointerKind::Standard && *target_kind != PointerKind::Standard;
            if !checked {
                expr::require_nonsafe(context, span, "Unsafe type conversion")?;
            }
            if needs_check {
                place::require_nonnull(
                    context,
                    &value,
                    "Cannot convert a null pointer to a non-null pointer",
                    span,
                )?;
            }
            Coercion::Applied(value.with_ty(target))
        }
        (
            HMIRTypeKind::PointerTo { inner: char, .. },
            HMIRTypeKind::ReferenceTo { inner: string, .. },
        ) if env.is_str(*string) && is_char(env, *char) => {
            let operation = if array {
                "Unsafe type conversion"
            } else {
                "Dereferencing a pointer"
            };
            expr::require_nonsafe(context, span, operation)?;
            Coercion::Applied(value.with_ty(target))
        }
        (HMIRTypeKind::PointerTo { .. }, HMIRTypeKind::Int(_)) => {
            expr::require_nonsafe(context, span, "Unsafe type conversion")?;
            Coercion::Applied(coerce::cast(context, &value, target, span)?)
        }
        (
            HMIRTypeKind::Int(_),
            HMIRTypeKind::PointerTo {
                kind: PointerKind::Standard,
                ..
            },
        ) => {
            if !matches!(value.kind(), HMIRValueKind::Immediate(HMIRImmValue::Int(0))) {
                expr::require_nonsafe(context, span, "Unsafe type conversion")?;
            }
            Coercion::Applied(coerce::cast(context, &value, target, span)?)
        }
        _ => Coercion::Unapplied(value),
    })
}
