use chl_lmir::types::{LMIRType, LMIRTypeKind};
use inkwell::attributes::Attribute;
use inkwell::context::Context;
use inkwell::types::AnyTypeEnum;

pub(crate) fn attr_nonnull(context: &Context) -> Attribute {
    context.create_enum_attribute(Attribute::get_named_enum_kind_id("nonnull"), 1)
}

pub(crate) fn attr_noalias(context: &Context) -> Attribute {
    context.create_enum_attribute(Attribute::get_named_enum_kind_id("noalias"), 0)
}

pub(crate) fn attr_dereferenceable(context: &Context, bytes: u64) -> Attribute {
    context.create_enum_attribute(Attribute::get_named_enum_kind_id("dereferenceable"), bytes)
}

pub(crate) fn attr_sret(context: &Context, pointee: AnyTypeEnum) -> Attribute {
    context.create_type_attribute(Attribute::get_named_enum_kind_id("sret"), pointee)
}

pub(crate) fn attr_byval(context: &Context, pointee: AnyTypeEnum) -> Attribute {
    context.create_type_attribute(Attribute::get_named_enum_kind_id("byval"), pointee)
}

pub(crate) fn attr_alignment(context: &Context, alignment: u32) -> Attribute {
    context.create_enum_attribute(
        Attribute::get_named_enum_kind_id("align"),
        u64::from(alignment),
    )
}

pub fn get_type_attributes(context: &Context, ty: &LMIRType) -> Vec<Attribute> {
    let LMIRTypeKind::Pointer {
        nullable,
        noalias,
        dereferenceable,
        ..
    } = ty.kind
    else {
        return Vec::new();
    };
    let mut attributes = Vec::new();
    if !nullable {
        attributes.push(attr_nonnull(context));
        if dereferenceable > 0 {
            attributes.push(attr_dereferenceable(context, dereferenceable as u64));
        }
    }
    if noalias {
        attributes.push(attr_noalias(context));
    }
    attributes
}
