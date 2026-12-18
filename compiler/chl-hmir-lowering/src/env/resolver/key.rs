use std::mem::{Discriminant, discriminant};

use chl_hmir::ty::{
    HMIRNominal, HMIRTypeID, HMIRTypeKind, HMIRUndefined,
    aggregate::{HMIRTypeQualifiers, HMIRTypeTraits},
};
use smallvec::SmallVec;

#[derive(Debug, PartialEq, Eq, Hash)]
pub(super) struct TypeKey {
    kind: Discriminant<HMIRTypeKind>,
    qualifiers: HMIRTypeQualifiers,
    traits: HMIRTypeTraits,
    pub(super) types: SmallVec<[HMIRTypeID; 4]>,
    scalars: SmallVec<[u64; 4]>,
    names: Vec<Option<String>>,
}

pub(super) fn key(
    kind: &HMIRTypeKind,
    qualifiers: HMIRTypeQualifiers,
    traits: HMIRTypeTraits,
) -> TypeKey {
    let mut key = TypeKey {
        kind: discriminant(kind),
        qualifiers,
        traits,
        types: SmallVec::new(),
        scalars: SmallVec::new(),
        names: Vec::new(),
    };
    match kind {
        HMIRTypeKind::Str(length) => key.scalars.extend(length.iter().copied()),
        HMIRTypeKind::Int(int) => {
            key.scalars.push(int.width() as u64);
            key.scalars.push(int.signed() as u64);
        }
        HMIRTypeKind::Float(float) => key.scalars.push(float.width().bytes() as u64),
        HMIRTypeKind::PointerTo { inner, kind } => {
            key.types.push(*inner);
            key.scalars.push(*kind as u64);
        }
        HMIRTypeKind::Type(mode) => key.scalars.push(*mode as u64),
        HMIRTypeKind::Staged(inner, independent) => {
            key.types.push(*inner);
            key.scalars.push(*independent as u64);
        }
        HMIRTypeKind::Nominal(nominal) => {
            key.types.push(*nominal.inner());
            match nominal {
                HMIRNominal::Qualified(_) => key.scalars.push(0),
                HMIRNominal::Strong(_) => key.scalars.push(1),
                HMIRNominal::Aligned { alignment, .. } => {
                    key.scalars.push(2);
                    key.scalars.push(*alignment);
                }
            }
        }
        HMIRTypeKind::ReferenceTo {
            inner,
            bitfield,
            unaligned,
        } => {
            key.types.push(*inner);
            key.scalars.push(*unaligned as u64);
            if let Some(bitfield) = bitfield {
                key.scalars.push(bitfield.offset as u64);
                key.scalars.push(bitfield.width as u64);
            }
        }
        HMIRTypeKind::Array { element, length } => {
            key.types.push(*element);
            key.scalars.push(*length);
        }
        HMIRTypeKind::Function { signature, decays } => {
            key.scalars.push(*decays as u64);
            key.scalars.push(signature.stage() as u64);
            key.scalars.push(signature.contract().is_safe() as u64);
            key.scalars.push(signature.is_variadic() as u64);
            for param in signature.params() {
                key.scalars.push(param.comptime() as u64);
                key.types.push(*param.ty());
            }
            key.types.push(*signature.return_type());
        }
        HMIRTypeKind::Struct { fields, packed }
        | HMIRTypeKind::Union { fields, packed } => {
            key.scalars.push(*packed as u64);
            for field in fields {
                key.types.push(*field.ty());
                key.names.push(field.name().map(|name| name.as_string()));
                key.scalars.push(field.bit_width().map_or(0, |width| width as u64 + 1));
                key.scalars.push(field.has_payload() as u64);
            }
        }
        HMIRTypeKind::TaggedUnion { fields } => {
            for field in fields {
                key.types.push(*field.ty());
                key.names.push(field.name().map(|name| name.as_string()));
                key.scalars.push(field.bit_width().map_or(0, |width| width as u64 + 1));
                key.scalars.push(field.has_payload() as u64);
            }
        }
        HMIRTypeKind::Undefined(HMIRUndefined::Array { element }) => key.types.push(*element),
        HMIRTypeKind::Undefined(HMIRUndefined::Forward(tag)) => {
            key.scalars.push(tag.map_or(0, |tag| tag as u64 + 1))
        }
        HMIRTypeKind::Builtin {
            name,
            size,
            alignment,
        } => {
            key.names.push(Some(name.clone()));
            key.scalars.push(*size as u64);
            key.scalars.push(*alignment as u64);
        }
        HMIRTypeKind::Void
        | HMIRTypeKind::Unreachable
        | HMIRTypeKind::Dependent => {}
    }
    key
}
