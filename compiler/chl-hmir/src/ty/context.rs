use chl_compile_config::ArchitectureConfig;

use crate::ty::{
    HMIRNominal, HMIRType, HMIRTypeID, HMIRTypeKind, HMIRUndefined, PointerKind,
    aggregate::{HMIRTypeQualifiers, HMIRTypeTraits},
};

pub trait HMIRTypeContext {
    fn architecture(&self) -> &ArchitectureConfig;

    fn resolve_type_id(&self, id: HMIRTypeID) -> &HMIRType;

    fn underlying(&self, id: HMIRTypeID) -> HMIRTypeID {
        match self.resolve_type_id(id).kind() {
            HMIRTypeKind::Nominal(nominal) if !nominal.is_strong() => {
                self.underlying(*nominal.inner())
            }
            _ => id,
        }
    }

    fn representation(&self, id: HMIRTypeID) -> HMIRTypeID {
        match self.resolve_type_id(id).kind() {
            HMIRTypeKind::Nominal(nominal) => self.representation(*nominal.inner()),
            _ => id,
        }
    }

    fn strong_id(&self, id: HMIRTypeID) -> Option<HMIRTypeID> {
        let base = self.underlying(id);
        matches!(
            self.resolve_type_id(base).kind(),
            HMIRTypeKind::Nominal(HMIRNominal::Strong(_))
        )
        .then_some(base)
    }

    fn resolve_kind(&self, id: HMIRTypeID) -> &HMIRTypeKind {
        self.resolve_type_id(self.representation(id)).kind()
    }

    fn pointer_inner(&self, ty: HMIRTypeID) -> Option<HMIRTypeID> {
        self.resolve_type_id(self.representation(ty))
            .pointer_inner()
            .copied()
    }

    fn is_pointer(&self, ty: HMIRTypeID) -> bool {
        self.pointer_kind(ty).is_some()
    }

    fn pointer_kind(&self, ty: HMIRTypeID) -> Option<PointerKind> {
        match self.resolve_kind(ty) {
            HMIRTypeKind::PointerTo { kind, .. } => Some(*kind),
            _ => None,
        }
    }

    fn reference_inner(&self, ty: HMIRTypeID) -> Option<HMIRTypeID> {
        self.resolve_type_id(self.representation(ty))
            .reference_inner()
            .copied()
    }

    fn is_reference(&self, ty: HMIRTypeID) -> bool {
        matches!(self.resolve_kind(ty), HMIRTypeKind::ReferenceTo { .. })
    }

    /// Returns the inner of a reference or the base type
    fn referent(&self, ty: HMIRTypeID) -> HMIRTypeID {
        self.reference_inner(ty).unwrap_or(ty)
    }

    fn array_inner(&self, ty: HMIRTypeID) -> Option<HMIRTypeID> {
        self.resolve_type_id(self.representation(ty))
            .array_inner()
            .copied()
    }

    fn is_array(&self, ty: HMIRTypeID) -> bool {
        self.array_inner(ty).is_some()
    }

    fn is_unbounded_array(&self, ty: HMIRTypeID) -> bool {
        matches!(self.resolve_kind(ty), HMIRTypeKind::Undefined(HMIRUndefined::Array { .. }))
    }

    fn is_float(&self, ty: HMIRTypeID) -> bool {
        matches!(self.resolve_kind(ty), HMIRTypeKind::Float(_))
    }

    fn is_int(&self, ty: HMIRTypeID) -> bool {
        matches!(self.resolve_kind(ty), HMIRTypeKind::Int(_))
    }

    fn is_void(&self, ty: HMIRTypeID) -> bool {
        matches!(self.resolve_kind(ty), HMIRTypeKind::Void)
    }

    fn is_unreachable(&self, ty: HMIRTypeID) -> bool {
        matches!(self.resolve_kind(ty), HMIRTypeKind::Unreachable)
    }
    
    fn is_str(&self, ty: HMIRTypeID) -> bool {
        matches!(self.resolve_kind(ty), HMIRTypeKind::Str(_))
    }

    fn is_function(&self, ty: HMIRTypeID) -> bool {
        matches!(self.resolve_kind(ty), HMIRTypeKind::Function { .. })
    }

    fn qualifiers(&self, ty: HMIRTypeID) -> HMIRTypeQualifiers {
        let resolved = self.resolve_type_id(ty);
        match resolved.kind() {
            HMIRTypeKind::Nominal(nominal) => {
                resolved.qualifiers().apply(self.qualifiers(*nominal.inner()))
            }
            _ => resolved.qualifiers(),
        }
    }

    fn alignment(&self, ty: HMIRTypeID) -> Option<u64> {
        match self.resolve_type_id(ty).kind() {
            HMIRTypeKind::Nominal(HMIRNominal::Aligned { inner, alignment }) => {
                Some(match self.alignment(*inner) {
                    Some(inner_align) => (*alignment).max(inner_align),
                    None => *alignment,
                })
            }
            HMIRTypeKind::Nominal(nominal) => self.alignment(*nominal.inner()),
            _ => None,
        }
    }

    fn traits(&self, ty: HMIRTypeID) -> HMIRTypeTraits {
        let resolved = self.resolve_type_id(ty);
        match resolved.kind() {
            HMIRTypeKind::Nominal(nominal) => {
                resolved.traits().apply(self.traits(*nominal.inner()))
            }
            _ => *resolved.traits(),
        }
    }

    fn is_nodrop(&self, ty: HMIRTypeID) -> bool {
        self.traits(ty).move_semantics.is_nodrop()
    }

    fn is_nocopy(&self, ty: HMIRTypeID) -> bool {
        self.traits(ty).move_semantics.is_nocopy()
    }
}
