use chl_hmir::{
    body::HMIRLocalID,
    ty::{HMIRTypeID, aggregate::HMIRBitfield, context::HMIRTypeContext},
};
use chl_log::CHLResult;
use chl_mir::{
    MIRBindable, MIRBitfieldAccess, MIRInstructionKind, MIRInternalIntrinsic, MIRStoreBitfield,
    MIRTarget, MIRTypeID, MIRValue, expr::instruction::MIRInvalidationKind,
};
use chl_tokens::TokenRange;
use chl_util::identifier::CHLIdent;

use crate::{
    emit::runtime,
    env::{function::LocalLoweringContext, resolver::demand},
    eval::types,
    lower::{global, types::lower_access_type},
    value::{
        self, HMIRValue, HMIRValueKind,
        address::{Addressable, HMIRAddress},
        immediate::HMIRImmValue,
        place::HMIRPlaceID,
    },
};

// The storage a reference designates
fn target(
    context: &mut LocalLoweringContext,
    reference: &HMIRValue,
    span: &TokenRange,
) -> CHLResult<MIRTarget> {
    let stored = context.env().referent(reference.ty());
    let unaligned = types::is_unaligned(context.env(), reference.ty());
    Ok(match reference.kind() {
        HMIRValueKind::Reference(address) if address.offset() == 0 => {
            MIRTarget::Place(context.runtime().place(*address.base()))
        }
        HMIRValueKind::Reference(_) => MIRTarget::Indirect {
            value: runtime::local(context, reference, span)?,
            ty: lower_access_type(context.env_mut(), stored, unaligned, span)?,
        },
        HMIRValueKind::Immediate(HMIRImmValue::Address(address))
            if let Addressable::Def(def) = address.base() =>
        {
            let mut global =
                global::reference(context.env_mut(), *def, address.offset(), stored, span)?;
            if unaligned {
                global.ty = lower_access_type(context.env_mut(), stored, true, span)?;
            }
            MIRTarget::Global(global)
        }
        _ => MIRTarget::Indirect {
            value: runtime::value(context, reference, span)?,
            ty: lower_access_type(context.env_mut(), stored, unaligned, span)?,
        },
    })
}

// The contents of the storage a reference designates as an operand, read where the operand is used
pub(crate) fn contents(
    context: &mut LocalLoweringContext,
    reference: &HMIRValue,
    span: &TokenRange,
) -> CHLResult<MIRValue> {
    let stored = context.env().referent(reference.ty());
    let unaligned = types::is_unaligned(context.env(), reference.ty());
    let ty = lower_access_type(context.env_mut(), stored, unaligned, span)?;
    Ok(match target(context, reference, span)? {
        MIRTarget::Place(place) => MIRValue::PlaceRef { place, ty },
        MIRTarget::Global(global) => MIRValue::GlobalRef(global),
        MIRTarget::Indirect { value, .. } => MIRValue::Indirect {
            value: Box::new(value),
            ty,
        },
        MIRTarget::Register(_) => unreachable!("a register has no address"),
    })
}

fn declared(
    context: &mut LocalLoweringContext,
    place: HMIRPlaceID,
    ty: HMIRTypeID,
    span: &TokenRange,
) -> HMIRValue {
    let reference = types::reference(context.env_mut(), ty, None, span);
    HMIRValue::new(reference, HMIRAddress::new(place, 0))
}

pub fn allocate(
    context: &mut LocalLoweringContext,
    ty: HMIRTypeID,
    name: Option<CHLIdent>,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    demand::force(context.env_mut(), ty)?;
    let nodrop = context.env().is_nodrop(ty);
    let place = runtime::place(context, ty, name, nodrop, false, span)?;
    context.runtime_mut().declare(place);

    Ok(declared(context, place, ty, span))
}

pub fn scratch(
    context: &mut LocalLoweringContext,
    ty: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let place = runtime::place(context, ty, None, false, false, span)?;

    Ok(declared(context, place, ty, span))
}

pub fn adopt(
    context: &mut LocalLoweringContext,
    ty: HMIRTypeID,
    name: Option<CHLIdent>,
    source: &HMIRValue,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    demand::force(context.env_mut(), ty)?;
    let nodrop = context.env().is_nodrop(ty);
    let place = runtime::place(context, ty, name, nodrop, true, span)?;
    context.runtime_mut().declare(place);

    if context.runtime().is_emitting() {
        let address = runtime::value(context, source, span)?;
        let adopt = MIRInternalIntrinsic::AdoptPlace {
            place: context.runtime().place(place),
            address,
        };
        context.runtime_mut().emit_intrinsic(adopt, span.clone());
        initialize(context, place, span);
    }
    Ok(declared(context, place, ty, span))
}

pub fn parameter(
    context: &mut LocalLoweringContext,
    ty: HMIRTypeID,
    name: Option<CHLIdent>,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let target = allocate(context, ty, name, span)?;
    let place = value::as_place(&target).expect("a parameter is allocated as a place");
    let id = context.runtime().place(place);
    context.runtime_mut().builder_mut().add_parameter(id);
    initialize(context, place, span);

    Ok(target)
}

pub fn require_live(context: &mut LocalLoweringContext, target: HMIRPlaceID, span: &TokenRange) {
    let place = context.runtime().place(target);
    context
        .runtime_mut()
        .emit(MIRInstructionKind::RequireLive { place }, span.clone());
}

pub fn bind_local(context: &mut LocalLoweringContext, local: HMIRLocalID, value: HMIRValue) {
    let value = value.clear_effects();
    runtime::record_local(context, local, &value);
    context.runtime_mut().scopes_mut().bind(local, value);
}

pub fn initialize(context: &mut LocalLoweringContext, target: HMIRPlaceID, span: &TokenRange) {
    let place = context.runtime().place(target);

    context
        .runtime_mut()
        .emit(MIRInstructionKind::Initialize { place }, span.clone());
}

pub fn invalidate(
    context: &mut LocalLoweringContext,
    target: HMIRPlaceID,
    kind: MIRInvalidationKind,
    span: &TokenRange,
) {
    let place = context.runtime().place(target);
    context
        .runtime_mut()
        .emit(MIRInstructionKind::Invalidate { place, kind }, span.clone());
}

pub fn lift(
    context: &mut LocalLoweringContext,
    source: &HMIRValue,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let inner = context.env().referent(source.ty());
    if !context.runtime().is_emitting() {
        return Ok(HMIRValue::new(
            inner,
            runtime::register(context, inner, span)?,
        ));
    }
    let origin = match source.kind() {
        HMIRValueKind::Reference(address) => {
            MIRBindable::Place(context.runtime().place(*address.base()))
        }
        HMIRValueKind::Register(register) => {
            MIRBindable::Register(context.runtime().register(*register))
        }
        HMIRValueKind::Immediate(_)
        | HMIRValueKind::Application(_)
        | HMIRValueKind::Quote(_)
        | HMIRValueKind::Aggregate(_)
        | HMIRValueKind::Union { .. }
        | HMIRValueKind::Staged(_) => {
            unreachable!("a lift reads out of local storage")
        }
    };
    let source = target(context, source, span)?;
    let (out, result) = runtime::output(context, inner, span)?;
    let MIRTarget::Register(out) = out else {
        unreachable!("an output is a register")
    };

    let lift = MIRInstructionKind::Lift {
        out,
        source,
        origin,
    };
    context.runtime_mut().emit(lift, span.clone());

    Ok(result)
}

// The contents of the storage a reference designates, copied out as they are now
pub fn read(
    context: &mut LocalLoweringContext,
    source: &HMIRValue,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let inner = context.env().referent(source.ty());
    if !context.runtime().is_emitting() {
        return Ok(HMIRValue::new(
            inner,
            runtime::register(context, inner, span)?,
        ));
    }
    let unaligned = types::is_unaligned(context.env(), source.ty());
    let bitfield = types::bitfield(context.env(), source.ty())
        .map(|bitfield| MIRStoreBitfield::Source(access(context, inner, bitfield)));
    let value = contents(context, source, span)?;
    let ty = lower_access_type(context.env_mut(), inner, unaligned, span)?;
    let (target, result) = runtime::output(context, inner, span)?;
    store(context, target, value, ty, bitfield, span);

    Ok(result)
}

pub fn write(
    context: &mut LocalLoweringContext,
    target: &HMIRValue,
    value: &HMIRValue,
    span: &TokenRange,
) -> CHLResult<()> {
    if !context.runtime().is_emitting() {
        return Ok(());
    }
    let unaligned = types::is_unaligned(context.env(), target.ty());
    let bitfield = types::bitfield(context.env(), target.ty())
        .map(|bitfield| MIRStoreBitfield::Target(access(context, value.ty(), bitfield)));
    let destination = self::target(context, target, span)?;
    let ty = lower_access_type(context.env_mut(), value.ty(), unaligned, span)?;
    let source = runtime::value(context, value, span)?;
    store(context, destination, source, ty, bitfield, span);

    Ok(())
}

fn store(
    context: &mut LocalLoweringContext,
    target: MIRTarget,
    value: MIRValue,
    ty: MIRTypeID,
    bitfield: Option<MIRStoreBitfield>,
    span: &TokenRange,
) {
    let store = MIRInstructionKind::Store {
        target,
        value,
        ty,
        bitfield,
    };
    context.runtime_mut().emit(store, span.clone())
}

fn access(
    context: &LocalLoweringContext,
    ty: HMIRTypeID,
    bitfield: HMIRBitfield,
) -> MIRBitfieldAccess {
    MIRBitfieldAccess {
        bit_offset: bitfield.offset,
        bit_width: bitfield.width,
        signed: types::int_type(context.env(), ty).signed(),
    }
}
