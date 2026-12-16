use chl_hmir::ty::{
    HMIRType, HMIRTypeID, HMIRTypeKind, aggregate::HMIRTypeSemantics, context::HMIRTypeContext,
};
use chl_tokens::TokenRange;

use crate::env::function::LocalLoweringContext;

pub fn unqualified(
    context: &mut LocalLoweringContext,
    ty: HMIRTypeID,
    span: &TokenRange,
) -> HMIRTypeID {
    let qualifiers = HMIRTypeSemantics {
        constant: true,
        volatile: true,
        alignment: Some(1),
        ..Default::default()
    };
    remove(context, ty, qualifiers, span)
}

// The type a value of 'ty' reads as: its referent without qualifiers
pub fn value(
    context: &mut LocalLoweringContext,
    mut ty: HMIRTypeID,
    span: &TokenRange,
) -> HMIRTypeID {
    let env = context.env();
    while env.strong_identifier(ty).is_none()
        && let Some(inner) = env.reference_inner(ty)
    {
        ty = inner;
    }
    unqualified(context, ty, span)
}

// Specifiers only accumulate, so a type that already carries them stands for itself
pub(crate) fn specify(
    context: &mut LocalLoweringContext,
    ty: HMIRTypeID,
    specifiers: HMIRTypeSemantics,
    span: &TokenRange,
) -> HMIRTypeID {
    let env = context.env_mut();
    let current = env.semantics(ty);
    let semantics = current.apply(specifiers);
    if semantics == current {
        return ty;
    }

    let kind = HMIRTypeKind::Nominal { inner: ty, strong_identifier: None };
    env.resolver_mut()
        .realize_type(HMIRType::new(kind, semantics, span.clone(), None))
}

pub(crate) fn remove(
    context: &mut LocalLoweringContext,
    ty: HMIRTypeID,
    qualifiers: HMIRTypeSemantics,
    span: &TokenRange,
) -> HMIRTypeID {
    let env = context.env();
    let current = env.semantics(ty);
    let semantics = HMIRTypeSemantics {
        constant: current.constant && !qualifiers.constant,
        volatile: current.volatile && !qualifiers.volatile,
        alignment: if qualifiers.alignment.is_some() {
            None
        } else {
            current.alignment
        },
        ..current
    };
    if semantics == current {
        return ty;
    }

    let mut view = env.resolver().type_view(ty);
    let mut base = env.semantics(view);
    if (base.constant && !semantics.constant)
        || (base.volatile && !semantics.volatile)
        || (base.alignment.is_some() && semantics.alignment != base.alignment)
    {
        if env.strong_identifier(view).is_none() {
            view = env.resolver().base_identity(view);
            base = env.semantics(view);
        }
    }
    if semantics == base {
        return view;
    }
    let kind = match env.resolve_type_id(view).kind() {
        _ if (!base.constant || semantics.constant)
            && (!base.volatile || semantics.volatile)
            && (base.alignment.is_none() || semantics.alignment == base.alignment) =>
        {
            HMIRTypeKind::Nominal { inner: view, strong_identifier: None }
        }
        kind @ (HMIRTypeKind::Int(_) | HMIRTypeKind::Float(_) | HMIRTypeKind::PointerTo { .. }) => {
            kind.clone()
        }
        _ => return ty,
    };
    context.env_mut().resolver_mut().realize_type(HMIRType::new(
        kind,
        semantics,
        span.clone(),
        None,
    ))
}
