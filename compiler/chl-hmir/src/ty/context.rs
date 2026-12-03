use chl_target::ArchitectureConfig;

use crate::ty::{
    HMIRType, HMIRTypeID, HMIRTypeKind, HMIRUndefined, NominalID, PointerKind,
    aggregate::HMIRTypeSemantics,
};

pub trait HMIRTypeContext {
    fn architecture(&self) -> &ArchitectureConfig;

    fn resolve_type_id(&self, id: HMIRTypeID) -> &HMIRType;

    fn underlying(&self, id: HMIRTypeID) -> HMIRTypeID {
        match self.resolve_type_id(id).kind() {
            HMIRTypeKind::Nominal { inner, strong_identifier: None } => self.underlying(*inner),
            _ => id,
        }
    }

    fn representation(&self, id: HMIRTypeID) -> HMIRTypeID {
        match self.resolve_type_id(id).kind() {
            HMIRTypeKind::Nominal { inner, .. } => self.representation(*inner),
            _ => id,
        }
    }

    fn strong_identifier(&self, id: HMIRTypeID) -> Option<NominalID> {
        match self.resolve_type_id(self.underlying(id)).kind() {
            HMIRTypeKind::Nominal { strong_identifier, .. } => *strong_identifier,
            _ => None,
        }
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

    // The qualifiers of 'ty' itself; those of a type it references or points to are not its own
    fn semantics(&self, ty: HMIRTypeID) -> HMIRTypeSemantics {
        let resolved = self.resolve_type_id(ty);
        match resolved.kind() {
            HMIRTypeKind::Nominal { inner, .. } => resolved.semantics().apply(self.semantics(*inner)),
            _ => *resolved.semantics(),
        }
    }

    fn is_nodrop(&self, ty: HMIRTypeID) -> bool {
        self.semantics(ty).move_semantics.is_nodrop()
    }

    fn is_nocopy(&self, ty: HMIRTypeID) -> bool {
        self.semantics(ty).move_semantics.is_nocopy()
    }
}
