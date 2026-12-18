use chl_hmir::ty::context::HMIRTypeContext;
use chl_log::CHLResult;
use chl_mir::expr::instruction::MIRInvalidationKind;
use chl_tokens::TokenRange;

use crate::{
    emit,
    env::function::{FnContext, LocalLoweringContext},
    eval::types,
    value::{self, HMIRValue, place::HMIRPlaceID},
};

pub(crate) fn initialize(
    context: &mut LocalLoweringContext,
    storage: &HMIRValue,
    contents: Option<&HMIRValue>,
    span: &TokenRange,
) -> CHLResult<()> {
    let place = value::as_place(storage).expect("fresh storage has a place");
    emit::storage::initialize(context, place, span)?;
    if let Some(value) = contents {
        emit::storage::write(context, storage, value, span)?;
    }
    Ok(())
}

pub(crate) fn tracked(
    context: &mut LocalLoweringContext,
    target: &HMIRValue,
    _span: &TokenRange,
) -> CHLResult<Option<HMIRPlaceID>> {
    let Some(place) = value::as_place(target) else {
        return Ok(None);
    };

    if types::bitfield(context.env(), target.ty()).is_some() {
        return Ok(None);
    }

    let ty = context.env().referent(target.ty());
    let tracked = match context.context() {
        FnContext::Runtime(runtime) => {
            let Some(meta) = runtime.place_meta(place) else {
                return Ok(None);
            };
            let env = context.env();
            env.is_nodrop(ty) == meta.nodrop
                && env.same_type(
                    env.representation(meta.ty),
                    env.representation(ty),
                )
        }
        FnContext::Comptime(comptime) => comptime
            .slot(place)
            .is_some_and(|slot| context.env().same_type(slot.ty(), ty)),
    };

    Ok(tracked.then_some(place))
}

pub(crate) fn drop(
    context: &mut LocalLoweringContext,
    place: HMIRPlaceID,
    span: &TokenRange,
) -> CHLResult<()> {
    emit::storage::invalidate(context, place, MIRInvalidationKind::Drop, span)
}
