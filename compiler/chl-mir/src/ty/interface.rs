use rustc_hash::FxHashSet;

use chl_compile_config::ArchitectureConfig;

use crate::ty::{
    MIRType, MIRTypeID, MIRTypeKind,
    comparison::same_type_inner,
    layout::{MIRTypeLayout, recursive_layout},
};

pub trait MTRegistry: Sized {
    // --- INTERFACE ---

    fn architecture(&self) -> &ArchitectureConfig;
    fn definition(&self, id: MIRTypeID) -> Option<&MIRType>;
    fn find(&self, ty: &MIRType) -> Option<MIRTypeID>;
    fn find_kind(&self, kind: &MIRTypeKind) -> Option<MIRTypeID>;
    fn debug_name(&self, id: MIRTypeID) -> Option<&str>;
    fn symbol_name(&self, id: MIRTypeID) -> Option<&str>;

    // --- HELPERS ---

    fn layout(&self, ty: MIRTypeID) -> MIRTypeLayout {
        recursive_layout(self, ty, &mut FxHashSet::default())
    }

    fn unit(&self) -> MIRTypeID {
        MIRTypeID::new(0)
    }

    fn same_type(&self, left: MIRTypeID, right: MIRTypeID) -> bool {
        same_type_inner(self, &mut FxHashSet::default(), left, right)
    }

    fn is_reference_type(&self, ty: &MIRType) -> bool {
        matches!(ty.kind, MIRTypeKind::MemoryReference { .. })
    }

    fn reference_inner(&self, ty: &MIRType) -> Option<MIRTypeID> {
        match &ty.kind {
            MIRTypeKind::MemoryReference { inner, .. } => Some(*inner),
            _ => None,
        }
    }

    fn is_pointer_type(&self, ty: &MIRType) -> bool {
        matches!(ty.kind, MIRTypeKind::PointerTo { .. })
    }

    fn pointer_inner(&self, ty: &MIRType) -> Option<MIRTypeID> {
        match &ty.kind {
            MIRTypeKind::PointerTo { inner } => Some(*inner),
            _ => None,
        }
    }
}
