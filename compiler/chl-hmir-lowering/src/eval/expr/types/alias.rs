use rustc_hash::FxHashSet;
use chl_hmir::ty::{
    HMIRNominal, HMIRType, HMIRTypeID, HMIRTypeKind, HMIRUndefined,
    aggregate::{HMIRTypeQualifiers, HMIRTypeTraits},
    context::HMIRTypeContext,
};
use chl_log::{CHLResult, catalogue::mir};
use chl_tokens::TokenRange;

use crate::{
    env::{HMIREnvironment, function::LocalLoweringContext},
    eval::{name::type_value, types},
    log::hmir_error,
    value::HMIRValue,
};

// A type definition is the type it evaluates to. 'evaluate' builds an aggregate it defines into the type reserved
// for it beforehand, which 'publish' gives to whatever refers to the definition meanwhile; any other type that
// refers to the definition has no end
pub(crate) fn define(
    context: &mut LocalLoweringContext,
    name: String,
    span: &TokenRange,
    publish: impl FnOnce(&mut HMIREnvironment, HMIRValue),
    evaluate: impl FnOnce(&mut LocalLoweringContext, HMIRTypeID) -> CHLResult<HMIRTypeID>,
) -> CHLResult<HMIRValue> {
    let forward = HMIRTypeKind::Undefined(HMIRUndefined::Forward(None));
    let placeholder = HMIRType::new(
        forward,
        HMIRTypeQualifiers::default(),
        HMIRTypeTraits::default(),
        span.clone(),
        Some(name.clone()),
    );
    let reserved = types::reserve_nominal(context.env_mut(), placeholder, None);
    let provisional = type_value(context, reserved, span);
    publish(context.env_mut(), provisional);
    let defined = evaluate(context, reserved)?;
    let built = defined == reserved
        && !matches!(
            context.env().resolve_kind(reserved),
            HMIRTypeKind::Undefined(HMIRUndefined::Forward(None))
        );
    if !built && reaches(context.env(), defined, reserved, &mut FxHashSet::default()) {
        return Err(hmir_error(span, &mir::DEPENDENCY_CYCLE, format!("{name} -> {name}")));
    }
    name_fresh_nominal(context.env_mut(), defined, reserved, name);
    Ok(type_value(context, defined, span))
}

fn name_fresh_nominal(
    env: &mut HMIREnvironment,
    id: HMIRTypeID,
    reserved: HMIRTypeID,
    name: String,
) {
    let id = env.underlying(id);
    let ty = env.resolver_mut().types.get_mut(id);
    if id.index() > reserved.index()
        && ty.debug_name().is_none()
        && matches!(ty.kind(), HMIRTypeKind::Nominal(HMIRNominal::Strong(_)))
    {
        ty.set_debug_name(name);
    }
}

fn reaches(
    env: &HMIREnvironment,
    ty: HMIRTypeID,
    target: HMIRTypeID,
    seen: &mut FxHashSet<HMIRTypeID>,
) -> bool {
    if ty == target {
        return true;
    }
    if !seen.insert(ty) {
        return false;
    }
    match env.resolve_type_id(ty).kind() {
        HMIRTypeKind::PointerTo { inner, .. }
        | HMIRTypeKind::ReferenceTo { inner, .. }
        | HMIRTypeKind::Staged(inner, _)
        | HMIRTypeKind::Array { element: inner, .. }
        | HMIRTypeKind::Undefined(HMIRUndefined::Array { element: inner }) => {
            reaches(env, *inner, target, seen)
        }
        HMIRTypeKind::Nominal(nominal) => reaches(env, *nominal.inner(), target, seen),
        HMIRTypeKind::Function { signature, .. } => signature
            .params()
            .iter()
            .map(|param| *param.ty())
            .chain(std::iter::once(*signature.return_type()))
            .any(|ty| reaches(env, ty, target, seen)),
        HMIRTypeKind::Struct { fields, .. }
        | HMIRTypeKind::Union { fields, .. }
        | HMIRTypeKind::TaggedUnion { fields } => {
            fields.iter().any(|field| reaches(env, *field.ty(), target, seen))
        }
        _ => false,
    }
}
