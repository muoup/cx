use chl_hmir::ty::{
    HMIRNominal, HMIRType, HMIRTypeID, HMIRTypeKind,
    aggregate::{HMIRTypeQualifiers, HMIRTypeTraits},
    context::HMIRTypeContext,
};
use chl_tokens::TokenRange;

use crate::env::function::LocalLoweringContext;

pub fn unqualified(
    context: &mut LocalLoweringContext,
    ty: HMIRTypeID,
    span: &TokenRange,
) -> HMIRTypeID {
    rebuild(context, ty, HMIRTypeQualifiers::default(), None, span)
}

pub fn value(
    context: &mut LocalLoweringContext,
    mut ty: HMIRTypeID,
    span: &TokenRange,
) -> HMIRTypeID {
    let env = context.env();
    while env.strong_id(ty).is_none()
        && let Some(inner) = env.reference_inner(ty)
    {
        ty = inner;
    }
    unqualified(context, ty, span)
}

pub(crate) fn specify(
    context: &mut LocalLoweringContext,
    ty: HMIRTypeID,
    qualifiers: HMIRTypeQualifiers,
    span: &TokenRange,
) -> HMIRTypeID {
    let env = context.env_mut();
    let current = env.qualifiers(ty);
    let merged = current.apply(qualifiers);
    if merged == current {
        return ty;
    }

    let kind = HMIRTypeKind::Nominal(HMIRNominal::Qualified(ty));
    env.resolver_mut().realize_type(HMIRType::new(
        kind,
        merged,
        HMIRTypeTraits::default(),
        span.clone(),
        None,
    ))
}

pub(crate) fn unalign(
    context: &mut LocalLoweringContext,
    ty: HMIRTypeID,
    span: &TokenRange,
) -> HMIRTypeID {
    let qualifiers = context.env().qualifiers(ty);
    rebuild(context, ty, qualifiers, None, span)
}

pub(crate) fn remove(
    context: &mut LocalLoweringContext,
    ty: HMIRTypeID,
    removed: HMIRTypeQualifiers,
    span: &TokenRange,
) -> HMIRTypeID {
    let env = context.env();
    let current = env.qualifiers(ty);
    let qualifiers = HMIRTypeQualifiers {
        constant: current.constant && !removed.constant,
        volatile: current.volatile && !removed.volatile,
        restrict: current.restrict && !removed.restrict,
    };
    let alignment = env.alignment(ty);
    rebuild(context, ty, qualifiers, alignment, span)
}

fn rebuild(
    context: &mut LocalLoweringContext,
    ty: HMIRTypeID,
    qualifiers: HMIRTypeQualifiers,
    alignment: Option<u64>,
    span: &TokenRange,
) -> HMIRTypeID {
    let env = context.env();
    if qualifiers == env.qualifiers(ty) && alignment == env.alignment(ty) {
        return ty;
    }

    let mut view = env.resolver().type_view(ty);
    let mut base_qualifiers = env.qualifiers(view);
    let mut base_alignment = env.alignment(view);
    let base_exceeds = |bq: HMIRTypeQualifiers, ba: Option<u64>| {
        (bq.constant && !qualifiers.constant)
            || (bq.volatile && !qualifiers.volatile)
            || (bq.restrict && !qualifiers.restrict)
            || (ba.is_some() && alignment != ba)
    };
    if base_exceeds(base_qualifiers, base_alignment) && env.strong_id(view).is_none() {
        view = env.resolver().base_identity(view);
        base_qualifiers = env.qualifiers(view);
        base_alignment = env.alignment(view);
    }
    let traits = env.traits(ty);
    if qualifiers == base_qualifiers && alignment == base_alignment && traits == env.traits(view) {
        return view;
    }
    let base = match env.resolve_type_id(view).kind() {
        _ if !base_exceeds(base_qualifiers, base_alignment) => view,
        kind @ (HMIRTypeKind::Int(_) | HMIRTypeKind::Float(_) | HMIRTypeKind::PointerTo { .. }) => {
            let kind = kind.clone();
            context.env_mut().resolver_mut().realize_type(HMIRType::new(
                kind,
                HMIRTypeQualifiers::default(),
                HMIRTypeTraits::default(),
                span.clone(),
                None,
            ))
        }
        _ => return ty,
    };
    context
        .env_mut()
        .resolver_mut()
        .qualify(base, qualifiers, alignment, traits, span)
}
