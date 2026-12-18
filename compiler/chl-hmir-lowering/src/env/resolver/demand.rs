use chl_hmir::ty::{HMIRTypeID, HMIRTypeKind, HMIRUndefined, context::HMIRTypeContext};
use chl_log::CHLResult;

use crate::{
    env::HMIREnvironment,
    eval::{symbol, types},
};

pub(crate) fn force(env: &mut HMIREnvironment, ty: HMIRTypeID) -> CHLResult<()> {
    let ty = env.underlying(ty);
    if let Some(def) = env.resolver_mut().pending.remove(&ty) {
        symbol::complete(env, def, ty)?;
    }
    match *env.resolve_type_id(ty).kind() {
        HMIRTypeKind::Nominal(nominal) => force(env, *nominal.inner()),
        HMIRTypeKind::Array { element, .. }
        | HMIRTypeKind::Undefined(HMIRUndefined::Array { element }) => force(env, element),
        _ => Ok(()),
    }
}

pub(crate) fn complete(env: &mut HMIREnvironment, ty: HMIRTypeID) -> CHLResult<bool> {
    force(env, ty)?;
    Ok(types::is_complete(env, ty))
}
