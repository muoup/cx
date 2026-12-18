pub mod cache;

use rustc_hash::FxHashSet;

use crate::ty::{MIRField, MIRTypeKind, MIRUndefined, interface::MTRegistry};

use super::MIRTypeID;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct MIRTypeLayout {
    size: usize,
    alignment: usize,
}

impl MIRTypeLayout {
    pub fn new(size: usize, alignment: usize) -> Self {
        Self { size, alignment }
    }

    pub fn size(&self) -> usize {
        self.size
    }

    pub fn alignment(&self) -> usize {
        self.alignment
    }

    pub fn with_tag(self) -> Self {
        let size = self.size.checked_add(1).expect("sum layout overflows");
        Self::new(align_to(size, self.alignment), self.alignment)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MIRFieldLayout<T = MIRTypeID> {
    Standard {
        offset: usize,
        ty: T,
    },
    Bitfield {
        offset: usize,
        bit_offset: usize,
        bit_width: usize,
        storage_type: T,
    },
}

impl<T: Copy> MIRFieldLayout<T> {
    pub fn offset(&self) -> usize {
        match self {
            Self::Standard { offset, .. } | Self::Bitfield { offset, .. } => *offset,
        }
    }

    /// The type stored at `offset()`; for a bitfield, its storage unit.
    pub fn ty(&self) -> T {
        match self {
            Self::Standard { ty, .. } => *ty,
            Self::Bitfield { storage_type, .. } => *storage_type,
        }
    }
}

pub fn calculate_type_layout<Registry: MTRegistry>(
    registry: &Registry,
    ty: MIRTypeID,
) -> MIRTypeLayout {
    registry.layout(ty)
}

pub fn calculate_field_layouts<Registry: MTRegistry>(
    registry: &Registry,
    ty: MIRTypeID,
) -> Option<Vec<MIRFieldLayout>> {
    let (fields, is_union, packed) = match registry.definition(ty)?.kind() {
        MIRTypeKind::Structured { fields, packed } => (fields, false, *packed),
        MIRTypeKind::Union { variants, packed } => (variants, true, *packed),
        MIRTypeKind::TaggedUnion { variants } => (variants, true, false),
        _ => return None,
    };
    let (layouts, _) = layout_mir_fields(
        registry,
        fields,
        is_union,
        packed,
        |ty| calculate_type_layout(registry, ty),
    );
    Some(layouts)
}

pub fn calculate_field_layout<Registry: MTRegistry>(
    registry: &Registry,
    ty: MIRTypeID,
    index: usize,
) -> Option<MIRFieldLayout> {
    calculate_field_layouts(registry, ty)?.get(index).copied()
}

pub(crate) fn recursive_layout<Registry: MTRegistry>(
    registry: &Registry,
    ty: MIRTypeID,
    active: &mut FxHashSet<MIRTypeID>,
) -> MIRTypeLayout {
    assert!(active.insert(ty), "recursive value type {ty}");
    let layout = compute_layout(registry, ty, &mut |child| {
        recursive_layout(registry, child, active)
    });
    active.remove(&ty);
    layout
}

pub(crate) fn compute_layout<Registry: MTRegistry>(
    registry: &Registry,
    ty: MIRTypeID,
    child: &mut impl FnMut(MIRTypeID) -> MIRTypeLayout,
) -> MIRTypeLayout {
    let definition = registry.definition(ty).expect("MIR type has no definition");
    let layout = match definition.kind() {
        MIRTypeKind::Void => MIRTypeLayout::new(0, 1),
        MIRTypeKind::Integer { ty, .. } => MIRTypeLayout::new(
            ty.bytes(),
            ty.bytes().min(registry.architecture().pointer_size()),
        ),
        MIRTypeKind::Float { ty } => MIRTypeLayout::new(
            ty.bytes(),
            ty.bytes().min(registry.architecture().pointer_size()),
        ),
        MIRTypeKind::PointerTo { .. }
        | MIRTypeKind::MemoryReference { .. }
        | MIRTypeKind::Function { .. } => MIRTypeLayout::new(
            registry.architecture().pointer_size(),
            registry.architecture().pointer_alignment(),
        ),
        MIRTypeKind::Array { length, inner } => {
            let element = child(*inner);
            MIRTypeLayout::new(
                element
                    .size
                    .checked_mul(*length)
                    .expect("array layout overflows"),
                element.alignment,
            )
        }
        MIRTypeKind::Structured { fields, packed } => {
            layout_mir_fields(registry, fields, false, *packed, &mut *child).1
        }
        MIRTypeKind::Union { variants, packed } => {
            layout_mir_fields(registry, variants, true, *packed, &mut *child).1
        }
        MIRTypeKind::TaggedUnion { variants } => {
            layout_mir_fields(registry, variants, true, false, &mut *child)
                .1
                .with_tag()
        }
        MIRTypeKind::Builtin { layout, .. } => *layout,
        MIRTypeKind::Undefined(MIRUndefined::Array { element, flexible: true }) => {
            MIRTypeLayout::new(0, child(*element).alignment)
        }
        MIRTypeKind::Undefined(_) => panic!("undefined MIR type {ty} has no layout"),
        MIRTypeKind::Str => MIRTypeLayout::new(1, 1),
    };

    let explicit = definition.alignment().map(|a| a as usize);
    let alignment = layout.alignment.max(explicit.unwrap_or(1)).max(1);
    let size = match definition.kind() {
        MIRTypeKind::Structured { .. }
        | MIRTypeKind::Union { .. }
        | MIRTypeKind::TaggedUnion { .. } => align_to(layout.size, alignment),
        _ => layout.size,
    };
    MIRTypeLayout::new(size, alignment)
}

fn layout_mir_fields<Registry: MTRegistry>(
    registry: &Registry,
    fields: &[MIRField],
    is_union: bool,
    packed: bool,
    mut storage_layout: impl FnMut(MIRTypeID) -> MIRTypeLayout,
) -> (Vec<MIRFieldLayout>, MIRTypeLayout) {
    let fields = fields.iter().map(|field| {
        let ty = field.ty();
        let bitfield = match field {
            MIRField::Bitfield { width, name, .. } => Some((*width, name.is_some())),
            MIRField::Standard { .. } => None,
        };
        let explicit_align = registry
            .definition(ty)
            .and_then(|def| def.alignment())
            .map(|a| a as usize);
        (ty, storage_layout(ty), explicit_align, bitfield)
    });
    layout_fields(fields, is_union, packed)
}

/// System V bitfield layout: a bitfield takes the next free bit unless it would cross an alignment
/// boundary of its type, and is accessed as a word of its type at the aligned offset containing it.
pub fn layout_fields<T: Copy>(
    fields: impl ExactSizeIterator<Item = (T, MIRTypeLayout, Option<usize>, Option<(usize, bool)>)>,
    is_union: bool,
    packed: bool,
) -> (Vec<MIRFieldLayout<T>>, MIRTypeLayout) {
    let mut layouts = Vec::with_capacity(fields.len());
    let mut bits = 0usize;
    let mut size = 0usize;
    let mut alignment = 1usize;

    for (ty, storage, explicit_align, bitfield) in fields {
        let layout = match bitfield {
            None => {
                let field_align = if packed {
                    explicit_align.unwrap_or(1)
                } else {
                    storage.alignment
                };
                alignment = alignment.max(field_align);
                let offset = if is_union {
                    0
                } else {
                    align_to(bits.div_ceil(8), field_align)
                };
                let end = offset
                    .checked_add(storage.size)
                    .expect("aggregate layout overflows");
                bits = end * 8;
                size = size.max(end);
                MIRFieldLayout::Standard { offset, ty }
            }
            Some((width, named)) => {
                let capacity = storage.size * 8;
                assert!(width <= capacity, "bitfield exceeds its storage type");
                let (start, offset) = if packed {
                    let start = if is_union {
                        0
                    } else if width == 0 {
                        align_to(bits, 8)
                    } else {
                        bits
                    };
                    let offset = start / 8;
                    let (start, offset) = if !is_union && (start - offset * 8) + width > capacity {
                        let aligned = align_to(bits, 8);
                        (aligned, aligned / 8)
                    } else {
                        (start, offset)
                    };
                    (start, offset)
                } else {
                    let boundary = storage.alignment * 8;
                    let start = if is_union {
                        0
                    } else if width == 0 || bits % boundary + width > capacity {
                        align_to(bits, boundary)
                    } else {
                        bits
                    };
                    (start, start / boundary * storage.alignment)
                };
                if width != 0 {
                    bits = start + width;
                    size = size.max(bits.div_ceil(8));
                    if named {
                        if !packed {
                            alignment = alignment.max(storage.alignment);
                        }
                        size = size.max(offset + storage.size);
                    }
                } else {
                    bits = start;
                }

                MIRFieldLayout::Bitfield {
                    offset,
                    bit_offset: start - offset * 8,
                    bit_width: width,
                    storage_type: ty,
                }
            }
        };
        layouts.push(layout);
    }

    if !is_union {
        size = size.max(bits.div_ceil(8));
    }
    (
        layouts,
        MIRTypeLayout::new(align_to(size, alignment), alignment),
    )
}

fn align_to(size: usize, alignment: usize) -> usize {
    assert!(alignment != 0, "type alignment must be nonzero");
    let remainder = size % alignment;
    if remainder == 0 {
        size
    } else {
        size.checked_add(alignment - remainder)
            .expect("type layout overflows")
    }
}
