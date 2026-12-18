use std::fmt::{self, Formatter};

use crate::{
    expr::literal::HMIRLiteral,
    ty::{
        HMIRGenericType, HMIRGenericTypeKind, HMIRNominal, HMIRUndefined,
        aggregate::HMIRFieldDef,
        intrinsic::{HMIRFloatType, HMIRIntType},
    },
    unit::{HMIRUnit, def::HMIRDefID},
};

pub(super) fn write_def(f: &mut Formatter<'_>, unit: &HMIRUnit, def: HMIRDefID) -> fmt::Result {
    match unit.resolve_def(def) {
        Some(def) => write!(f, "@{}", def.display_name()),
        None => write!(f, "@{def}"),
    }
}

pub(super) fn write_literal(f: &mut Formatter<'_>, literal: &HMIRLiteral) -> fmt::Result {
    match literal {
        HMIRLiteral::Unit => f.write_str("()"),
        HMIRLiteral::Int { value, ty } => {
            write!(f, "{value}:")?;
            write_int_type(f, ty)
        }
        HMIRLiteral::Float { value, ty } => {
            write!(f, "{value}:")?;
            write_float_type(f, ty)
        }
        HMIRLiteral::Str(value, _) => write!(f, "{value:?}"),
    }
}

fn write_int_type(f: &mut Formatter<'_>, ty: &HMIRIntType) -> fmt::Result {
    write!(
        f,
        "{}{}",
        if ty.signed() { "i" } else { "u" },
        ty.width().bytes() * 8
    )
}

fn write_float_type(f: &mut Formatter<'_>, ty: &HMIRFloatType) -> fmt::Result {
    write!(f, "f{}", ty.width().bytes() * 8)
}

pub(super) fn write_generic_type<T, L, M, Q: fmt::Display>(
    f: &mut Formatter<'_>,
    ty: &HMIRGenericType<T, L, M, Q>,
    write_inner: &impl Fn(&mut Formatter<'_>, &T) -> fmt::Result,
    write_length: &impl Fn(&mut Formatter<'_>, &L) -> fmt::Result,
) -> fmt::Result {
    match ty.kind() {
        HMIRGenericTypeKind::Void => f.write_str("void"),
        HMIRGenericTypeKind::Unreachable => f.write_str("never"),
        HMIRGenericTypeKind::Type(mode) => write!(f, "{mode}type"),
        HMIRGenericTypeKind::Dependent => f.write_str("_"),
        HMIRGenericTypeKind::Str(Some(length)) => write!(f, "str<{length}>"),
        HMIRGenericTypeKind::Str(None) => f.write_str("str"),
        HMIRGenericTypeKind::Int(ty) => write_int_type(f, ty),
        HMIRGenericTypeKind::Float(ty) => write_float_type(f, ty),
        HMIRGenericTypeKind::PointerTo { inner, kind } => {
            write_inner(f, inner)?;
            f.write_str(kind.spelling())
        }
        HMIRGenericTypeKind::ReferenceTo { inner, bitfield, unaligned } => {
            write_inner(f, inner)?;
            f.write_str("&")?;
            if *unaligned {
                f.write_str(" unaligned")?;
            }
            match bitfield {
                Some(bitfield) => write!(f, "[{}:{}]", bitfield.offset, bitfield.width),
                None => Ok(()),
            }
        }
        HMIRGenericTypeKind::Array { element, length } => {
            write_inner(f, element)?;
            f.write_str("[")?;
            write_length(f, length)?;
            f.write_str("]")
        }
        HMIRGenericTypeKind::Undefined(HMIRUndefined::Array { element }) => {
            f.write_str("undefined ")?;
            write_inner(f, element)?;
            f.write_str("[]")
        }
        HMIRGenericTypeKind::Undefined(HMIRUndefined::Forward(Some(tag))) => write!(f, "undefined {}", tag.prefix()),
        HMIRGenericTypeKind::Undefined(HMIRUndefined::Forward(None)) => f.write_str("undefined"),
        HMIRGenericTypeKind::Function { signature, .. } => {
            f.write_str("fn(")?;
            for (index, param) in signature.params().iter().enumerate() {
                if index != 0 {
                    f.write_str(", ")?;
                }
                if param.comptime() {
                    f.write_str("comptime ")?;
                }
                write_inner(f, param.ty())?;
            }
            if signature.is_variadic() {
                f.write_str(if signature.params().is_empty() {
                    "..."
                } else {
                    ", ..."
                })?;
            }
            f.write_str(") -> ")?;
            write_inner(f, signature.return_type())
        }
        HMIRGenericTypeKind::Struct { fields, packed } => {
            write_fields(f, if *packed { "packed struct" } else { "struct" }, fields, write_inner)
        }
        HMIRGenericTypeKind::Union { fields, packed } => {
            write_fields(f, if *packed { "packed union" } else { "union" }, fields, write_inner)
        }
        HMIRGenericTypeKind::TaggedUnion { fields } => {
            write_fields(f, "enum union", fields, write_inner)
        }
        HMIRGenericTypeKind::Staged(inner, mode) => {
            write!(f, "{mode}^")?;
            write_inner(f, inner)
        }
        HMIRGenericTypeKind::Builtin { name, .. } => f.write_str(name),
        HMIRGenericTypeKind::Nominal(nominal) => {
            let qualifiers = ty.qualifiers();
            if qualifiers.constant {
                f.write_str("const ")?;
            }
            if qualifiers.volatile {
                f.write_str("volatile ")?;
            }
            if qualifiers.restrict {
                f.write_str("restrict ")?;
            }
            match nominal {
                HMIRNominal::Strong(_) => f.write_str("@strong ")?,
                HMIRNominal::Aligned { alignment, .. } => {
                    f.write_str("alignas(")?;
                    write_length(f, alignment)?;
                    f.write_str(") ")?;
                }
                HMIRNominal::Qualified(_) => {}
            }
            write_inner(f, nominal.inner())
        }
    }
}

fn write_fields<T>(
    f: &mut Formatter<'_>,
    keyword: &str,
    fields: &[HMIRFieldDef<T>],
    write_inner: &impl Fn(&mut Formatter<'_>, &T) -> fmt::Result,
) -> fmt::Result {
    write!(f, "{keyword} {{")?;
    for (index, field) in fields.iter().enumerate() {
        f.write_str(if index == 0 { " " } else { ", " })?;
        if !field.has_payload() {
            write!(f, "{}", field.name().expect("a tagged variant has a name"))?;
            continue;
        }
        match field.name() {
            Some(name) => write!(f, "{name}: ")?,
            None => f.write_str("_: ")?,
        }
        write_inner(f, field.ty())?;
        if let Some(width) = field.bit_width() {
            write!(f, " : {width}")?;
        }
    }
    f.write_str(" }")
}
