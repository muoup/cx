use chl_hmir::ty::{
    HMIRNominal, HMIRType, HMIRTypeID, HMIRTypeKind,
    aggregate::{HMIRMoveSemantics, HMIRTypeQualifiers, HMIRTypeTraits},
    context::HMIRTypeContext,
};
use chl_tokens::TokenRange;

use crate::{
    env::{HMIREnvironment, function::LocalLoweringContext},
    eval::types,
};

pub(crate) fn apply(
    env: &mut HMIREnvironment,
    base: HMIRTypeID,
    qualifiers: HMIRTypeQualifiers,
    alignment: Option<u64>,
    traits: HMIRTypeTraits,
    span: &TokenRange,
) -> HMIRTypeID {
    let own_qualifiers = env.qualifiers(base);
    let own_alignment = env.alignment(base);
    let own_traits = env.traits(base);
    let added_qualifiers = HMIRTypeQualifiers {
        constant: qualifiers.constant && !own_qualifiers.constant,
        volatile: qualifiers.volatile && !own_qualifiers.volatile,
        restrict: qualifiers.restrict && !own_qualifiers.restrict,
    };
    let added_alignment = match alignment > own_alignment {
        true => alignment,
        false => None,
    };
    let added_traits = HMIRTypeTraits {
        unsafe_move: traits.unsafe_move && !own_traits.unsafe_move,
        comptime: traits.comptime && !own_traits.comptime,
        contextual: if traits.contextual > own_traits.contextual {
            traits.contextual
        } else {
            Default::default()
        },
        move_semantics: match traits.move_semantics > own_traits.move_semantics {
            true => traits.move_semantics,
            false => HMIRMoveSemantics::POD,
        },
    };
    let base = match added_alignment {
        Some(alignment) => {
            let kind = HMIRTypeKind::Nominal(HMIRNominal::Aligned {
                inner: base,
                alignment,
            });
            env.resolver_mut().types.intern(HMIRType::new(
                kind,
                HMIRTypeQualifiers::default(),
                HMIRTypeTraits::default(),
                span.clone(),
                None,
            ))
        }
        None => base,
    };
    if added_qualifiers.is_empty() && added_traits.is_empty() {
        return base;
    }
    let kind = HMIRTypeKind::Nominal(HMIRNominal::Qualified(base));
    env.resolver_mut().types.intern(HMIRType::new(
        kind,
        added_qualifiers,
        added_traits,
        span.clone(),
        None,
    ))
}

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
    types::realize_type(
        env,
        HMIRType::new(
            kind,
            merged,
            HMIRTypeTraits::default(),
            span.clone(),
            None,
        ),
    )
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

    let mut view = types::view(env, ty);
    let mut base_qualifiers = env.qualifiers(view);
    let mut base_alignment = env.alignment(view);
    let base_exceeds = |bq: HMIRTypeQualifiers, ba: Option<u64>| {
        (bq.constant && !qualifiers.constant)
            || (bq.volatile && !qualifiers.volatile)
            || (bq.restrict && !qualifiers.restrict)
            || (ba.is_some() && alignment != ba)
    };
    if base_exceeds(base_qualifiers, base_alignment) && env.strong_id(view).is_none() {
        view = types::base_identity(env, view);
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
            types::realize_type(
                context.env_mut(),
                HMIRType::new(
                    kind,
                    HMIRTypeQualifiers::default(),
                    HMIRTypeTraits::default(),
                    span.clone(),
                    None,
                ),
            )
        }
        _ => return ty,
    };
    apply(context.env_mut(), base, qualifiers, alignment, traits, span)
}
