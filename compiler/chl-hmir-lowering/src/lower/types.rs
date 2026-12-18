use chl_hir::ast::types::HIRTagKind;
use chl_hmir::{
    HMIRDefID, HMIRDefKind, HMIRFnSignature, HMIRFunctionStage,
    ty::{
        HMIRTypeID, HMIRTypeKind, HMIRUndefined,
        aggregate::HMIRFieldDef,
        context::HMIRTypeContext,
        intrinsic::{HMIRFloatWidth, HMIRIntWidth},
    },
};
use chl_log::{
    CHLResult,
    catalogue::{mir, typecheck},
};
use chl_mir::{
    MIRField, MIRFloatType, MIRFnParam, MIRFnPrototype, MIRFnSignature, MIRIntType, MIRType,
    MIRTypeID, MIRTypeKind, MIRTypeLayout, MIRTypeMetadata, MIRUndefined,
    ty::interface::MTRegistry,
};
use chl_tokens::TokenRange;
use chl_util::identifier::CHLIdent;

use crate::{
    env::{HMIREnvironment, resolver::demand},
    eval::{
        symbol,
        types::{self, comptime_only, validate},
    },
    log::hmir_error,
    lower::declaration,
};

pub(crate) fn lower_signature(
    env: &mut HMIREnvironment,
    signature: &HMIRFnSignature<HMIRTypeID>,
    span: &TokenRange,
) -> CHLResult<MIRFnSignature> {
    let params = signature
        .params()
        .iter()
        .map(|param| Ok(MIRFnParam::new(None, lower_type(env, *param.ty(), span)?)))
        .collect::<CHLResult<_>>()?;
    let return_type = lower_type(env, *signature.return_type(), span)?;

    Ok(MIRFnSignature::new(
        params,
        return_type,
        signature.is_variadic(),
        signature.contract().is_safe(),
    ))
}

pub(crate) fn lower_prototype(
    env: &mut HMIREnvironment,
    def: HMIRDefID,
    span: &TokenRange,
) -> CHLResult<MIRFnPrototype> {
    let source = env.symbols().resolve_definition(def);
    let symbol_name = declaration::link_name(def, source).expect("a prototype names a function");
    let linkage = declaration::linkage(source);
    let section = declaration::section(source);
    let value = symbol::value(env, def)?;

    if !types::runtime_function(env, env.referent(value.ty())) {
        let source = env.symbols().resolve_definition(def);
        if let HMIRDefKind::Function(function) = declaration::canonical(source).kind()
            && function.signature().stage() == HMIRFunctionStage::Runtime
        {
            return Err(hmir_error(
                span,
                &typecheck::UNSUPPORTED_FEATURE,
                "runtime function specialization".into(),
            ));
        }
        return Err(hmir_error(
            span,
            &mir::COMPTIME_FUNCTION_AT_RUNTIME,
            symbol_name.to_string(),
        ));
    }
    
    let signature = symbol::signature(env, def)?;
    Ok(MIRFnPrototype::new(
        lower_signature(env, &signature, span)?,
        linkage,
        section,
        symbol_name,
        None,
    ))
}

pub(crate) fn lower_type(
    env: &mut HMIREnvironment,
    ty: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<MIRTypeID> {
    demand::force(env, ty)?;
    types::require_runtime(env, ty, span)?;
    lower_representation(env, ty, span)
}

pub(super) fn lower_representation(
    env: &mut HMIREnvironment,
    ty: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<MIRTypeID> {
    let underlying = types::base_identity(env, ty);
    let metadata = lower_metadata(env, ty);
    let alignment = env.alignment(ty).map(|a| a as u32);
    let base = match env.resolver().lowered.types.get(&underlying).copied() {
        Some(id) => id,
        None => lower_underlying(env, underlying, span)?,
    };

    let id = qualify(env, base, metadata, alignment);
    if let Some(name) = types::symbol_name(env, underlying).cloned() {
        env.module_mut().name_type(id, name);
    }
    Ok(id)
}

pub(crate) fn lower_access_type(
    env: &mut HMIREnvironment,
    ty: HMIRTypeID,
    unaligned: bool,
    span: &TokenRange,
) -> CHLResult<MIRTypeID> {
    let lowered = lower_type(env, ty, span)?;
    if !unaligned {
        return Ok(lowered);
    }
    Ok(qualify(env, lowered, MIRTypeMetadata::UNALIGNED, None))
}

fn merge_alignment(a: Option<u32>, b: Option<u32>) -> Option<u32> {
    match (a, b) {
        (Some(x), Some(y)) => Some(x.max(y)),
        (x, y) => x.or(y),
    }
}

// C qualifies the elements of a qualified array rather than the array itself
fn qualify(
    env: &mut HMIREnvironment,
    base: MIRTypeID,
    metadata: MIRTypeMetadata,
    alignment: Option<u32>,
) -> MIRTypeID {
    if metadata.is_empty() && alignment.is_none() {
        return base;
    }

    let resolved = env.module().resolve_type(base);
    let merged_align = merge_alignment(resolved.alignment(), alignment);
    match *resolved.kind() {
        MIRTypeKind::Array { length, inner } => {
            let elem_meta = if metadata.contains(MIRTypeMetadata::UNALIGNED) {
                let mut m = MIRTypeMetadata::NONE;
                if metadata.contains(MIRTypeMetadata::CONST) {
                    m = m.with(MIRTypeMetadata::CONST);
                }
                if metadata.contains(MIRTypeMetadata::VOLATILE) {
                    m = m.with(MIRTypeMetadata::VOLATILE);
                }
                if metadata.contains(MIRTypeMetadata::RESTRICT) {
                    m = m.with(MIRTypeMetadata::RESTRICT);
                }
                m
            } else {
                metadata
            };
            let outer_meta = if metadata.contains(MIRTypeMetadata::UNALIGNED) {
                resolved.metadata().with(MIRTypeMetadata::UNALIGNED)
            } else {
                resolved.metadata()
            };
            let inner = qualify(env, inner, elem_meta, None);
            let ty = MIRType::qualified(MIRTypeKind::Array { length, inner }, outer_meta)
                .with_alignment(merged_align);
            env.module_mut().intern_type(ty)
        }

        MIRTypeKind::Undefined(MIRUndefined::Array { element, flexible }) => {
            let element = qualify(env, element, metadata, None);
            let kind = MIRTypeKind::Undefined(MIRUndefined::Array { element, flexible });
            env.module_mut()
                .intern_type(MIRType::new(kind).with_alignment(merged_align))
        }

        _ => {
            if resolved.metadata().contains(metadata) && resolved.alignment() == merged_align {
                return base;
            }

            if let Some(id) = env.module().qualified(base, metadata, alignment) {
                return id;
            }

            let ty = qualified_copy(env, base, metadata, alignment);
            let debug_name = env.module().debug_name(base).map(str::to_string);
            let id = env.module_mut().add_type(ty, debug_name);
            env.module_mut()
                .cache_qualified(base, metadata, alignment, id);

            id
        }
    }
}

// A copy of an aggregate still being lowered is incomplete, and is redefined alongside it
fn qualified_copy(
    env: &HMIREnvironment,
    base: MIRTypeID,
    metadata: MIRTypeMetadata,
    alignment: Option<u32>,
) -> MIRType {
    let resolved = env.module().resolve_type(base);
    MIRType::qualified(resolved.kind().clone(), resolved.metadata().with(metadata))
        .with_alignment(merge_alignment(resolved.alignment(), alignment))
}

fn lower_metadata(
    env: &mut HMIREnvironment,
    ty: HMIRTypeID,
) -> MIRTypeMetadata {
    let qualifiers = env.qualifiers(ty);
    let mut metadata = MIRTypeMetadata::NONE;

    if qualifiers.constant {
        metadata = metadata.with(MIRTypeMetadata::CONST);
    }
    if qualifiers.volatile {
        metadata = metadata.with(MIRTypeMetadata::VOLATILE);
    }
    if qualifiers.restrict {
        metadata = metadata.with(MIRTypeMetadata::RESTRICT);
    }

    metadata
}

fn lower_underlying(
    env: &mut HMIREnvironment,
    ty: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<MIRTypeID> {
    validate(env, env.resolve_type_id(ty))?;

    let kind = match env.resolve_kind(ty).clone() {
        HMIRTypeKind::Struct { fields, packed } => {
            let kind = |fields| MIRTypeKind::Structured { fields, packed };
            return lower_aggregate(env, ty, &fields, MIRUndefined::Struct, kind, span);
        }
        HMIRTypeKind::Union { fields, packed } => {
            let kind = |variants| MIRTypeKind::Union { variants, packed };
            return lower_aggregate(env, ty, &fields, MIRUndefined::Union, kind, span);
        }
        HMIRTypeKind::TaggedUnion { fields } => {
            let kind = |variants| MIRTypeKind::TaggedUnion { variants };
            return lower_aggregate(env, ty, &fields, MIRUndefined::TaggedUnion, kind, span);
        }
        HMIRTypeKind::Undefined(HMIRUndefined::Forward(None)) => {
            unreachable!("a type definition is complete once evaluated")
        }
        HMIRTypeKind::Undefined(HMIRUndefined::Forward(Some(tag))) => {
            let undefined = MIRType::new(MIRTypeKind::Undefined(mir_tag(tag)));
            let debug_name = env.resolve_type_id(ty).debug_name().map(str::to_string);
            return Ok(lower_named(env, ty, undefined, debug_name));
        }
        HMIRTypeKind::Nominal(_) => {
            unreachable!("not a representation type")
        }

        HMIRTypeKind::Void | HMIRTypeKind::Unreachable => MIRTypeKind::Void,
        HMIRTypeKind::Type(_) | HMIRTypeKind::Staged(..) | HMIRTypeKind::Dependent => {
            unreachable!("comptime-only types are not lowered")
        }
        HMIRTypeKind::Str(Some(_)) => {
            let storage = types::storage(env, ty, span);
            return lower_type(env, storage, span);
        }
        HMIRTypeKind::Str(None) => MIRTypeKind::Str,
        HMIRTypeKind::Int(int) => MIRTypeKind::Integer {
            ty: mir_int(int.width()),
        },
        HMIRTypeKind::Float(float) => MIRTypeKind::Float {
            ty: mir_float(float.width()),
        },
        HMIRTypeKind::PointerTo { inner, .. } => MIRTypeKind::PointerTo {
            inner: lower_pointee(env, inner, span)?,
        },
        HMIRTypeKind::ReferenceTo { inner, .. } => MIRTypeKind::MemoryReference {
            inner: lower_pointee(env, inner, span)?,
        },
        HMIRTypeKind::Array { element, length } => MIRTypeKind::Array {
            length: length as usize,
            inner: lower_type(env, element, span)?,
        },
        HMIRTypeKind::Undefined(HMIRUndefined::Array { element }) => {
            MIRTypeKind::Undefined(MIRUndefined::Array {
                element: lower_type(env, element, span)?,
                flexible: false,
            })
        }
        HMIRTypeKind::Builtin {
            name,
            size,
            alignment,
        } => MIRTypeKind::Builtin {
            name,
            layout: MIRTypeLayout::new(size, alignment),
        },
        HMIRTypeKind::Function { signature, .. } => MIRTypeKind::Function {
            signature: lower_signature(env, &signature, span)?,
        },
    };

    let id = env.module_mut().intern_type(MIRType::new(kind));
    env.resolver_mut().lowered.types.insert(ty, id);
    Ok(id)
}

fn lower_pointee(
    env: &mut HMIREnvironment,
    inner: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<MIRTypeID> {
    demand::force(env, inner)?;
    if comptime_only(env, inner) && !types::runtime_function(env, inner) {
        return Ok(env.module_mut().intern_type(MIRType::new(MIRTypeKind::Void)));
    }
    lower_representation(env, inner, span)
}

// Named types keep their identity, so two with the same shape are never interned together
fn lower_named(
    env: &mut HMIREnvironment,
    ty: HMIRTypeID,
    lowered: MIRType,
    debug_name: Option<String>,
) -> MIRTypeID {
    let id = env.module_mut().add_type(lowered, debug_name);
    env.resolver_mut().lowered.types.insert(ty, id);
    id
}

fn lower_aggregate(
    env: &mut HMIREnvironment,
    ty: HMIRTypeID,
    fields: &[HMIRFieldDef<HMIRTypeID>],
    tag: MIRUndefined,
    kind: impl FnOnce(Vec<MIRField>) -> MIRTypeKind,
    span: &TokenRange,
) -> CHLResult<MIRTypeID> {
    // An aggregate may refer to itself, so it is undefined while its fields lower
    let undefined = MIRType::new(MIRTypeKind::Undefined(tag));
    let debug_name = env.resolve_type_id(ty).debug_name().map(str::to_string);
    let id = lower_named(env, ty, undefined, debug_name);

    let fields = fields
        .iter()
        .map(|field| {
            let name = field.name().map(CHLIdent::as_string);
            let ty = lower_type(env, *field.ty(), span)?;
            let ty = match tag {
                MIRUndefined::Struct => flexible(env, ty),
                _ => ty,
            };

            Ok(match field.bit_width() {
                Some(width) => MIRField::Bitfield {
                    name,
                    integer_type_id: ty,
                    width,
                },
                None => MIRField::Standard { name, type_id: ty },
            })
        })
        .collect::<CHLResult<_>>()?;

    env.module_mut().define_type(id, MIRType::new(kind(fields)));
    for (metadata, alignment, qualified) in env.module().qualifications(id).to_vec() {
        let ty = qualified_copy(env, id, metadata, alignment);
        env.module_mut().define_type(qualified, ty);
    }
    Ok(id)
}

// Validation leaves an unbounded array only as the trailing member of a struct, where it is a flexible array
fn flexible(env: &mut HMIREnvironment, ty: MIRTypeID) -> MIRTypeID {
    let MIRTypeKind::Undefined(MIRUndefined::Array { element, .. }) = *env.module().resolve_type(ty).kind() else {
        return ty;
    };
    let kind = MIRTypeKind::Undefined(MIRUndefined::Array { element, flexible: true });
    env.module_mut().intern_type(MIRType::new(kind))
}

fn mir_tag(tag: HIRTagKind) -> MIRUndefined {
    match tag {
        HIRTagKind::Struct => MIRUndefined::Struct,
        HIRTagKind::Union => MIRUndefined::Union,
        HIRTagKind::Enum => MIRUndefined::Enum,
    }
}

pub(crate) fn mir_int(width: HMIRIntWidth) -> MIRIntType {
    match width {
        HMIRIntWidth::I1 => MIRIntType::I1,
        HMIRIntWidth::I8 => MIRIntType::I8,
        HMIRIntWidth::I16 => MIRIntType::I16,
        HMIRIntWidth::I32 => MIRIntType::I32,
        HMIRIntWidth::I64 => MIRIntType::I64,
        HMIRIntWidth::I128 => MIRIntType::I128,
    }
}

pub(crate) fn mir_float(width: HMIRFloatWidth) -> MIRFloatType {
    match width {
        HMIRFloatWidth::F32 => MIRFloatType::F32,
        HMIRFloatWidth::F64 => MIRFloatType::F64,
    }
}
