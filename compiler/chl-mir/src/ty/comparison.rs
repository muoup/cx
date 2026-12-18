use rustc_hash::FxHashSet;

use crate::ty::{MIRField, MIRUndefined, MIRTypeID, MIRTypeKind, interface::MTRegistry};

pub(crate) fn same_type_inner<T: MTRegistry>(
    registry: &T,
    compared: &mut FxHashSet<(MIRTypeID, MIRTypeID)>,
    left: MIRTypeID,
    right: MIRTypeID,
) -> bool {
    if left == right {
        return true;
    }

    if !compared.insert((left, right)) {
        return true;
    }

    let (Some(left), Some(right)) = (registry.definition(left), registry.definition(right)) else {
        return false;
    };

    if left.alignment != right.alignment {
        return false;
    }

    same_kind(registry, compared, &left.kind, &right.kind)
}

fn same_kind<T: MTRegistry>(
    registry: &T,
    compared: &mut FxHashSet<(MIRTypeID, MIRTypeID)>,
    left: &MIRTypeKind,
    right: &MIRTypeKind,
) -> bool {
    match (left, right) {
        (MIRTypeKind::Void, MIRTypeKind::Void) | (MIRTypeKind::Str, MIRTypeKind::Str) => true,
        (MIRTypeKind::Integer { ty: left }, MIRTypeKind::Integer { ty: right }) => left == right,
        (MIRTypeKind::Float { ty: left }, MIRTypeKind::Float { ty: right }) => left == right,
        (
            MIRTypeKind::Structured {
                fields: left,
                packed: left_packed,
            },
            MIRTypeKind::Structured {
                fields: right,
                packed: right_packed,
            },
        )
        | (
            MIRTypeKind::Union {
                variants: left,
                packed: left_packed,
            },
            MIRTypeKind::Union {
                variants: right,
                packed: right_packed,
            },
        ) => {
            left_packed == right_packed
                && left.len() == right.len()
                && left
                    .iter()
                    .zip(right)
                    .all(|(left, right)| same_field(registry, compared, left, right))
        }
        (
            MIRTypeKind::TaggedUnion { variants: left },
            MIRTypeKind::TaggedUnion { variants: right },
        ) => {
            left.len() == right.len()
                && left
                    .iter()
                    .zip(right)
                    .all(|(left, right)| same_field(registry, compared, left, right))
        }
        (MIRTypeKind::PointerTo { inner: left }, MIRTypeKind::PointerTo { inner: right }) => {
            same_type_inner(registry, compared, *left, *right)
        }
        (
            MIRTypeKind::MemoryReference { inner: left },
            MIRTypeKind::MemoryReference { inner: right },
        ) => same_type_inner(registry, compared, *left, *right),
        (
            MIRTypeKind::Array {
                length: left_length,
                inner: left_inner,
            },
            MIRTypeKind::Array {
                length: right_length,
                inner: right_inner,
            },
        ) => {
            left_length == right_length
                && same_type_inner(registry, compared, *left_inner, *right_inner)
        }
        (MIRTypeKind::Function { signature: left }, MIRTypeKind::Function { signature: right }) => {
            left.variadic() == right.variadic()
                && same_type_inner(registry, compared, left.return_type(), right.return_type())
                && left.params().len() == right.params().len()
                && left
                    .params()
                    .iter()
                    .zip(right.params())
                    .all(|(left, right)| same_type_inner(registry, compared, left.ty(), right.ty()))
        }
        (
            MIRTypeKind::Undefined(MIRUndefined::Array { element: left, flexible: left_flexible }),
            MIRTypeKind::Undefined(MIRUndefined::Array { element: right, flexible: right_flexible }),
        ) => left_flexible == right_flexible && same_type_inner(registry, compared, *left, *right),
        (MIRTypeKind::Undefined(left), MIRTypeKind::Undefined(right)) => left == right,
        (MIRTypeKind::Builtin { .. }, MIRTypeKind::Builtin { .. }) => left == right,
        _ => false,
    }
}

fn same_field<T: MTRegistry>(
    registry: &T,
    compared: &mut FxHashSet<(MIRTypeID, MIRTypeID)>,
    left: &MIRField,
    right: &MIRField,
) -> bool {
    match (left, right) {
        (
            MIRField::Bitfield {
                integer_type_id: left_itd,
                width: left_width,
                ..
            },
            MIRField::Bitfield {
                integer_type_id: right_itd,
                width: right_width,
                ..
            },
        ) => {
            left_width == right_width && same_type_inner(registry, compared, *left_itd, *right_itd)
        }

        (
            MIRField::Standard {
                type_id: left_type, ..
            },
            MIRField::Standard {
                type_id: right_type,
                ..
            },
        ) => same_type_inner(registry, compared, *left_type, *right_type),

        _ => false,
    }
}
