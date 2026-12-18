pub mod flow;
pub mod intrinsics;
pub mod storage;

use chl_hmir::{
    body::HMIRLocalID,
    expr::HMIRExprID,
    ty::{HMIRTypeID, HMIRTypeKind, context::HMIRTypeContext},
};
use chl_log::{CHLResult, catalogue::typecheck};
use chl_mir::{
    MIRFunctionID, MIRIntType, MIRInternalIntrinsic, MIRPlaceDecl, MIRPtrIntrinsic,
    MIRRegisterDecl, MIRTarget, MIRValue,
    expr::instruction::MIRInvalidationKind,
    immediate::{MIRAddressable, MIRImmediate},
};
use chl_tokens::TokenRange;
use chl_util::identifier::CHLIdent;

use crate::{
    env::function::{
        LocalLoweringContext,
        runtime::{RuntimeScope, RuntimeSink},
        scope::Bindings,
    },
    eval::{aggregate::variant, call, staged, symbol, types},
    log::hmir_error,
    lower::{
        declaration, global,
        types::{lower_prototype, lower_type, mir_float, mir_int},
    },
    value::{
        HMIRRegisterID, HMIRValue, HMIRValueKind,
        address::{Addressable, HMIRAddress},
        immediate::HMIRImmValue,
        place::HMIRPlaceID,
    },
};

pub fn open_scope(context: &mut LocalLoweringContext) -> usize {
    let scopes = context.runtime_mut().scopes_mut();
    let parent = scopes.top();

    scopes.push(RuntimeScope::new(false), Some(parent), Bindings::default())
}

pub fn drop_scope(context: &mut LocalLoweringContext, index: usize, span: &TokenRange) {
    let places = context.runtime().scopes().control(index).places().to_vec();
    for place in places.into_iter().rev() {
        storage::invalidate(context, place, MIRInvalidationKind::Drop, span);
    }
}

pub fn close_scope(context: &mut LocalLoweringContext, span: &TokenRange) {
    let index = context.runtime().scopes().top();
    drop_scope(context, index, span);
    context.runtime_mut().scopes_mut().pop();
}

pub(crate) fn record_expr(
    context: &mut LocalLoweringContext,
    id: HMIRExprID,
    value: &HMIRValue,
) {
    let runtime = context.runtime();
    if !runtime.is_emitting()
        || runtime.is_terminated()
        || !context
            .env()
            .lsp()
            .is_some_and(|lsp| lsp.is_recording(id.body()))
    {
        return;
    }
    let ty = types::name(context.env(), context.env().referent(value.ty()));
    if let Some(lsp) = context.env_mut().lsp_mut() {
        lsp.record_expr(id, ty);
    }
}

pub(crate) fn record_local(
    context: &mut LocalLoweringContext,
    id: HMIRLocalID,
    value: &HMIRValue,
) {
    let runtime = context.runtime();
    if !runtime.is_emitting()
        || runtime.is_terminated()
        || !context
            .env()
            .lsp()
            .is_some_and(|lsp| lsp.is_recording(id.body()))
    {
        return;
    }
    let ty = types::name(context.env(), context.env().referent(value.ty()));
    if let Some(lsp) = context.env_mut().lsp_mut() {
        lsp.record_local(id, ty);
    }
}

// The operand a value is at its own type: a reference or pointer is the address it holds, and a reference to a
// place used as a plain value is the contents of that place
pub fn value(
    context: &mut LocalLoweringContext,
    value: &HMIRValue,
    span: &TokenRange,
) -> CHLResult<MIRValue> {
    Ok(match value.kind() {
        HMIRValueKind::Immediate(immediate) => {
            MIRValue::Immediate(self::immediate(context, immediate, value.ty(), span)?)
        }
        HMIRValueKind::Application(application) => {
            let function = call::dependent::template(
                context,
                &application.callee,
                &application.args,
                value.ty(),
                span,
            )?;
            MIRValue::Immediate(self::function(function))
        }
        HMIRValueKind::Quote(_)
        | HMIRValueKind::Aggregate(_)
        | HMIRValueKind::Union { .. }
        | HMIRValueKind::Staged(_) => {
            return Err(hmir_error(
                span,
                &typecheck::COMPTIME_ONLY_TYPE,
                types::name(context.env(), value.ty()),
            ));
        }
        HMIRValueKind::Register(register) => {
            MIRValue::Register(context.runtime().register(*register))
        }
        HMIRValueKind::Reference(_)
            if context.env().is_reference(value.ty()) || context.env().is_pointer(value.ty()) =>
        {
            local(context, value, span)?
        }
        HMIRValueKind::Reference(_) => storage::contents(context, value, span)?,
    })
}

pub(super) fn local(
    context: &mut LocalLoweringContext,
    value: &HMIRValue,
    span: &TokenRange,
) -> CHLResult<MIRValue> {
    let HMIRValueKind::Reference(reference) = value.kind() else {
        unreachable!("a local address names a place")
    };
    let place = context.runtime().place(*reference.base());
    let (out, base) = output(context, value.ty(), span)?;
    let intrinsic = MIRInternalIntrinsic::PlaceAddress { out, place };
    context
        .runtime_mut()
        .emit_intrinsic(intrinsic, span.clone());
    let base = self::value(context, &base, span)?;
    if reference.offset() == 0 {
        return Ok(base);
    }
    let offset = MIRValue::Immediate(MIRImmediate::Integer {
        ty: MIRIntType::I64,
        value: i128::from(reference.offset()),
    });
    let (out, address) = output(context, value.ty(), span)?;
    let intrinsic = MIRPtrIntrinsic::Add {
        out,
        ptr: base,
        offset,
    };
    context
        .runtime_mut()
        .emit_intrinsic(intrinsic, span.clone());
    self::value(context, &address, span)
}

pub fn immediate(
    context: &mut LocalLoweringContext,
    immediate: &HMIRImmValue,
    ty: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<MIRImmediate> {
    let ty = types::storage(context.env_mut(), ty, span);
    Ok(match (immediate, context.env().resolve_kind(ty)) {
        (HMIRImmValue::Unit, _) => MIRImmediate::Unit,
        (
            HMIRImmValue::Int(0),
            HMIRTypeKind::PointerTo { .. } | HMIRTypeKind::ReferenceTo { .. },
        ) => MIRImmediate::Nullptr {
            ty: lower_type(context.env_mut(), ty, span)?,
        },
        (HMIRImmValue::Int(value), &HMIRTypeKind::Int(int)) => MIRImmediate::Integer {
            ty: mir_int(int.width()),
            value: *value,
        },
        (HMIRImmValue::Float(value), &HMIRTypeKind::Float(float)) => MIRImmediate::Float {
            value: *value,
            ty: mir_float(float.width()),
        },
        (HMIRImmValue::Address(address), _) => self::address(context, address, span)?,
        (
            HMIRImmValue::Aggregate { fields: items },
            HMIRTypeKind::Array { .. } | HMIRTypeKind::Struct { .. },
        ) => {
            let mut fields = Vec::with_capacity(items.len());
            for (index, item) in items.iter().enumerate() {
                let field = types::member(context.env(), ty, index);
                fields.push((index, self::immediate(context, item, field, span)?));
            }
            MIRImmediate::Aggregate {
                ty: lower_type(context.env_mut(), ty, span)?,
                fields,
            }
        }
        (
            HMIRImmValue::Union { variant, payload },
            HMIRTypeKind::Union { .. } | HMIRTypeKind::TaggedUnion { .. },
        ) => {
            let field = types::member(context.env(), ty, *variant);
            let payload = self::immediate(context, payload, field, span)?;
            MIRImmediate::Aggregate {
                ty: lower_type(context.env_mut(), ty, span)?,
                fields: vec![(*variant, payload)],
            }
        }
        (HMIRImmValue::Constructor { ty, variant }, _) => {
            function(variant::function(context.env_mut(), *ty, *variant, span)?)
        }
        (HMIRImmValue::Reify { ty, body }, _) => {
            function(staged::reify_function(context.env_mut(), *ty, body, span)?)
        }
        (HMIRImmValue::Application(application), _) => {
            let callee = (*application.callee).clone().into();
            let args = application
                .args
                .iter()
                .cloned()
                .map(|arg| arg.map(Into::into))
                .collect::<Vec<_>>();
            function(call::dependent::template(
                context, &callee, &args, ty, span,
            )?)
        }
        (
            HMIRImmValue::Type(_) | HMIRImmValue::Quote(_) | HMIRImmValue::Opaque,
            _,
        ) => {
            return Err(hmir_error(
                span,
                &typecheck::COMPTIME_ONLY_TYPE,
                types::name(context.env(), ty),
            ));
        }
        (immediate, _) => unreachable!("{immediate:?} has no runtime form"),
    })
}

fn function(function: MIRFunctionID) -> MIRImmediate {
    MIRImmediate::Address {
        base: MIRAddressable::Function(function),
        offset: 0,
    }
}

fn address(
    context: &mut LocalLoweringContext,
    address: &HMIRAddress<Addressable>,
    span: &TokenRange,
) -> CHLResult<MIRImmediate> {
    let offset = address.offset();
    let base = match address.base() {
        Addressable::Def(def) => {
            if declaration::is_function(context.env().symbols().resolve_definition(*def)) {
                declaration::referenced(context.env_mut(), *def);
                let prototype = lower_prototype(context.env_mut(), *def, span)?;
                MIRAddressable::Function(context.env_mut().module_mut().declare_function(prototype))
            } else {
                let object = symbol::value_type(context.env_mut(), *def)?;
                MIRAddressable::Global(global::declare(context.env_mut(), *def, object, span)?)
            }
        }
        Addressable::Label { function, label } => MIRAddressable::Block {
            function: *function,
            label: label.to_string(),
        },
        Addressable::Literal(value) => {
            return Ok(MIRImmediate::String {
                value: value.clone(),
                offset,
            });
        }
    };
    Ok(MIRImmediate::Address { base, offset })
}

pub(crate) fn register(
    context: &mut LocalLoweringContext,
    ty: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRRegisterID> {
    let id = match context.runtime_mut().sink_mut() {
        RuntimeSink::Emit(_) => {
            let ty = lower_type(context.env_mut(), ty, span)?;
            context
                .runtime_mut()
                .builder_mut()
                .allocate_register(MIRRegisterDecl::new(ty, None))
                .0
        }
        RuntimeSink::Unevaluated { next_register, .. } => {
            let id = *next_register;
            *next_register += 1;
            id
        }
    };

    Ok(HMIRRegisterID::new(id))
}

// A fresh register for the result of an instruction, which holds it once the instruction is emitted
pub(crate) fn output(
    context: &mut LocalLoweringContext,
    ty: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<(MIRTarget, HMIRValue)> {
    let register = register(context, ty, span)?;
    let target = MIRTarget::Register(context.runtime().register(register));

    Ok((target, HMIRValue::new(ty, register)))
}

pub(crate) fn place(
    context: &mut LocalLoweringContext,
    ty: HMIRTypeID,
    name: Option<CHLIdent>,
    nodrop: bool,
    adopted: bool,
    span: &TokenRange,
) -> CHLResult<HMIRPlaceID> {
    let id = match context.runtime_mut().sink_mut() {
        RuntimeSink::Emit(_) => {
            let mir_ty = lower_type(context.env_mut(), ty, span)?;
            context
                .runtime_mut()
                .builder_mut()
                .allocate_place(MIRPlaceDecl::new(mir_ty, name, nodrop, adopted))
                .0
        }
        RuntimeSink::Unevaluated { next_place, .. } => {
            let id = *next_place;
            *next_place += 1;
            id
        }
    };
    let place = HMIRPlaceID::new(context.runtime().brand(), id);
    context.runtime_mut().record_place(place, ty, nodrop);

    Ok(place)
}
