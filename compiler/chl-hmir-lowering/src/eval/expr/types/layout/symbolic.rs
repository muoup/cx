use chl_hmir::{
    HMIRBodyContext, HMIRDefID, HMIRDefKind, HMIRFunction, HMIRMemberStep,
    expr::{HMIRExprID, HMIRExprKind},
    ty::{
        HMIRExprTypeKind, HMIRNominal, HMIRTypeID, HMIRTypeKind, HMIRUndefined, aggregate::HMIRFieldDef,
        context::HMIRTypeContext,
    },
};
use chl_log::{
    CHLResult,
    catalogue::{mir, typecheck},
};
use chl_mir::ty::layout::{MIRTypeLayout, layout_fields};
use chl_tokens::TokenRange;
use chl_util::identifier::CHLIdent;

use crate::{
    emit::{comptime::int, storage},
    env::{
        function::{ComptimeContext, FnContext, LocalLoweringContext, memory::layout},
        resolver::{CompletingSource, demand},
    },
    eval::{
        call,
        deduce::pattern::{self, AliasScope, Form, Substituted},
        eval, eval_comptime, eval_type,
        flow::{self, EvalExit},
        name, staged, symbol,
    },
    log::hmir_error,
    lower::{
        declaration,
        types::{mir_float, mir_int},
    },
    value::{self, HMIRValue},
};

#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum LayoutDemand {
    Full,
    AlignOnly,
}

enum ArrayLength {
    Unbounded,
    Bounded(u64),
}

pub(super) fn resolve_type(
    context: &mut LocalLoweringContext,
    ty: HMIRTypeID,
    demand: LayoutDemand,
    span: &TokenRange,
) -> CHLResult<Option<MIRTypeLayout>> {
    if demand::complete(context.env_mut(), ty)? {
        return Ok(Some(layout(context.env_mut(), ty, span)?));
    }

    if let HMIRTypeKind::Array { element, length } = *context.env().resolve_kind(ty) {
        let Some(elem) = resolve_type(context, element, demand, span)? else {
            return Ok(None);
        };
        return match demand {
            LayoutDemand::AlignOnly => Ok(Some(MIRTypeLayout::new(0, elem.alignment()))),
            LayoutDemand::Full => {
                let size = usize::try_from(length)
                    .ok()
                    .and_then(|length| elem.size().checked_mul(length))
                    .ok_or_else(|| hmir_error(span, &mir::SIZE_OVERFLOW, ()))?;
                Ok(Some(MIRTypeLayout::new(size, elem.alignment())))
            }
        };
    }

    let base = context.env().underlying(ty);
    let Some(entry) = context.env().resolver().layout.completing.get(&base) else {
        return Ok(None);
    };
    match demand {
        LayoutDemand::Full => {
            if let Some(cached) = entry.recorded.full {
                return Ok(Some(cached));
            }
        }
        LayoutDemand::AlignOnly => {
            if let Some(alignment) = entry.recorded.alignment {
                return Ok(Some(MIRTypeLayout::new(0, alignment)));
            }
        }
    }
    if entry.resolving {
        return Ok(None);
    }

    let source = entry.source.clone();
    context
        .env_mut()
        .resolver_mut()
        .layout
        .completing
        .get_mut(&base)
        .expect("completing aggregate exists")
        .resolving = true;
    let result = resolve_source(context, &source, demand, span);
    if let Some(entry) = context.env_mut().resolver_mut().layout.completing.get_mut(&base) {
        entry.resolving = false;
        if let Ok(Some(layout)) = result {
            entry.recorded.alignment = Some(layout.alignment());
            if demand == LayoutDemand::Full {
                entry.recorded.full = Some(layout);
            }
        }
    }
    result
}

pub(super) fn resolve_offset(
    context: &mut LocalLoweringContext,
    caller_body: &HMIRBodyContext,
    ty: HMIRTypeID,
    member: &[HMIRMemberStep],
    size_type: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<Option<i128>> {
    resolve_offset_type(context, caller_body, ty, member, size_type, 0, span)
}

fn resolve_offset_type(
    context: &mut LocalLoweringContext,
    caller_body: &HMIRBodyContext,
    ty: HMIRTypeID,
    member: &[HMIRMemberStep],
    size_type: HMIRTypeID,
    offset: i128,
    span: &TokenRange,
) -> CHLResult<Option<i128>> {
    if member.is_empty() {
        return Ok(Some(offset));
    }
    if demand::complete(context.env_mut(), ty)? {
        let rest = super::offset(context, caller_body, ty, member, size_type, span)?;
        return Ok(Some(offset.wrapping_add(rest)));
    }
    let base = context.env().underlying(ty);
    let Some(entry) = context.env().resolver().layout.completing.get(&base) else {
        return Ok(None);
    };
    if entry.resolving {
        return Ok(None);
    }
    let source = entry.source.clone();
    context
        .env_mut()
        .resolver_mut()
        .layout
        .completing
        .get_mut(&base)
        .expect("completing aggregate exists")
        .resolving = true;
    let result = resolve_offset_source(
        context,
        caller_body,
        &source,
        member,
        size_type,
        offset,
        span,
    );
    if let Some(entry) = context.env_mut().resolver_mut().layout.completing.get_mut(&base) {
        entry.resolving = false;
    }
    result
}

fn resolve_offset_source(
    context: &mut LocalLoweringContext,
    caller_body: &HMIRBodyContext,
    source: &CompletingSource,
    member: &[HMIRMemberStep],
    size_type: HMIRTypeID,
    offset: i128,
    span: &TokenRange,
) -> CHLResult<Option<i128>> {
    match source {
        CompletingSource::Global(def) => {
            let unit = context.unit(def.brand());
            let source_def = unit
                .resolve_def(*def)
                .expect("completing global exists in its unit");
            let HMIRDefKind::ComptimeGlobal(global) = declaration::canonical(source_def).kind()
            else {
                return Ok(None);
            };
            let form = Form {
                source: Some(def.brand()),
                ..Form::new(global.body(), global.initializer())
            };
            resolve_offset_form(context, caller_body, form, member, size_type, offset, span)
        }
        CompletingSource::Template { def, args } => {
            let function = symbol::function(context.env_mut(), *def)?;
            let Some(definition) = function.def() else {
                return Ok(None);
            };
            let scope = AliasScope {
                def: *def,
                function: &function,
                arguments: vec![None; function.params().len()],
                values: args.iter().cloned().map(Some).collect(),
                parent: None,
            };
            let form = Form {
                body: function.body(),
                expr: definition.root(),
                scope: Some(&scope),
                source: Some(def.brand()),
                argument: false,
                eta: false,
            };
            resolve_offset_form(context, caller_body, form, member, size_type, offset, span)
        }
    }
}

fn resolve_offset_form(
    context: &mut LocalLoweringContext,
    caller_body: &HMIRBodyContext,
    form: Form<'_>,
    member: &[HMIRMemberStep],
    size_type: HMIRTypeID,
    offset: i128,
    span: &TokenRange,
) -> CHLResult<Option<i128>> {
    if member.is_empty() {
        return Ok(Some(offset));
    }
    let form = match form.resolve() {
        Some(Substituted::Form(form)) => form,
        Some(Substituted::Value(value)) => {
            let Some(ty) = value::as_type(value) else {
                return Ok(None);
            };
            return resolve_offset_type(context, caller_body, ty, member, size_type, offset, span);
        }
        None => return Ok(None),
    };

    match form.body.expr(form.expr).kind() {
        HMIRExprKind::BindType { ty, .. } => resolve_offset_form(
            context,
            caller_body,
            form.at(*ty),
            member,
            size_type,
            offset,
            span,
        ),
        HMIRExprKind::Type(ty) => match ty.kind() {
            HMIRExprTypeKind::Nominal(nominal) => resolve_offset_form(
                context,
                caller_body,
                form.at(*nominal.inner()),
                member,
                size_type,
                offset,
                span,
            ),
            HMIRExprTypeKind::Struct { fields, packed }
            | HMIRExprTypeKind::Union { fields, packed } => {
                let is_union = matches!(ty.kind(), HMIRExprTypeKind::Union { .. });
                let HMIRMemberStep::Field(name) = &member[0] else {
                    return Ok(None);
                };
                let Some((field_index, field_offset, nested)) =
                    find_field_offset(context, form, fields, is_union, *packed, name, span)?
                else {
                    return Ok(None);
                };
                let next_offset = offset.wrapping_add(field_offset as i128);
                let next_form = form.at(*fields[field_index].ty());
                if nested {
                    resolve_offset_form(
                        context,
                        caller_body,
                        next_form,
                        member,
                        size_type,
                        next_offset,
                        span,
                    )
                } else {
                    resolve_offset_form(
                        context,
                        caller_body,
                        next_form,
                        &member[1..],
                        size_type,
                        next_offset,
                        span,
                    )
                }
            }
            HMIRExprTypeKind::Array { element, .. }
            | HMIRExprTypeKind::Undefined(HMIRUndefined::Array { element }) => {
                let HMIRMemberStep::Index(index_expr) = &member[0] else {
                    return Ok(None);
                };
                let Some(elem_layout) =
                    resolve_form(context, form.at(*element), LayoutDemand::Full, span)?
                else {
                    return Ok(None);
                };
                let index_span = caller_body.expr(*index_expr).span();
                let value = eval_comptime(context, caller_body, *index_expr, Some(size_type))?;
                let (HMIRTypeKind::Int(int_type), Some(value)) = (
                    context.env().resolve_kind(value.ty()),
                    value::as_int(&value),
                ) else {
                    let subject = ("offsetof subscript".into(), "integer".into());
                    return Err(hmir_error(index_span, &mir::EXPECTED_CONSTANT, subject));
                };
                let index = int::normalize(value, *int_type);
                let next_offset =
                    offset.wrapping_add((elem_layout.size() as i128).wrapping_mul(index));
                resolve_offset_form(
                    context,
                    caller_body,
                    form.at(*element),
                    &member[1..],
                    size_type,
                    next_offset,
                    span,
                )
            }
            _ => Ok(None),
        },
        HMIRExprKind::Call {
            callee,
            args,
            named,
        } => {
            if let Some((def, curried)) = resolve_callee(context, form, *callee, span)? {
                let function = symbol::function(context.env_mut(), def)?;
                if let Some(root) = layout_body(&function) {
                    if form.scope.is_some_and(|scope| scope.contains(def)) {
                        return Ok(None);
                    }
                    let Ok((bound, false)) = call::bind(
                        Some(&function),
                        function.signature(),
                        &curried,
                        form.body,
                        args,
                        named,
                        &symbol::name(context.env(), def),
                        form.body.expr(form.expr).span(),
                    ) else {
                        return Ok(None);
                    };
                    let scope = pattern::bind_alias(form, def, &function, &curried, bound);
                    let expanded = Form {
                        body: function.body(),
                        expr: root,
                        scope: Some(&scope),
                        source: Some(def.brand()),
                        argument: false,
                        eta: false,
                    };
                    return resolve_offset_form(
                        context,
                        caller_body,
                        expanded,
                        member,
                        size_type,
                        offset,
                        span,
                    );
                }
            }
            let Some(ty) = eval_form_type(context, form, span)? else {
                return Ok(None);
            };
            resolve_offset_type(context, caller_body, ty, member, size_type, offset, span)
        }
        HMIRExprKind::Def(_) | HMIRExprKind::Name { .. } => {
            let Some(ty) = eval_form_type(context, form, span)? else {
                return Ok(None);
            };
            resolve_offset_type(context, caller_body, ty, member, size_type, offset, span)
        }
        _ => Ok(None),
    }
}

fn find_field_offset(
    context: &mut LocalLoweringContext,
    form: Form<'_>,
    fields: &[HMIRFieldDef<HMIRExprID>],
    is_union: bool,
    packed: bool,
    name: &CHLIdent,
    span: &TokenRange,
) -> CHLResult<Option<(usize, usize, bool)>> {
    let mut target = None;
    for (index, field) in fields.iter().enumerate() {
        if field.name() == Some(name) {
            if field.bit_width().is_some() {
                let form_err = ("offsetof".into(), "bit-field member".into());
                return Err(hmir_error(span, &typecheck::INVALID_FORM, form_err));
            }
            target = Some((index, false));
            break;
        }
    }
    if target.is_none() {
        for (index, field) in fields.iter().enumerate() {
            if field.name().is_none()
                && form_has_member(context, form.at(*field.ty()), name, span)?
            {
                target = Some((index, true));
                break;
            }
        }
    }
    let Some((index, nested)) = target else {
        return Ok(None);
    };

    let mut input = Vec::with_capacity(fields.len());
    for (i, field) in fields.iter().enumerate() {
        let storage = if !field.has_payload() {
            MIRTypeLayout::new(0, 1)
        } else {
            let Some(layout) = resolve_field_layout(
                context,
                form.at(*field.ty()),
                !is_union,
                LayoutDemand::Full,
                span,
            )?
            else {
                return Ok(None);
            };
            layout
        };
        input.push((
            i,
            storage,
            None,
            field
                .bit_width()
                .map(|width| (width, field.name().is_some())),
        ));
    }
    let (layouts, _) = layout_fields(input.into_iter(), is_union, packed);
    Ok(Some((index, layouts[index].offset(), nested)))
}

fn form_has_member(
    context: &mut LocalLoweringContext,
    form: Form<'_>,
    name: &CHLIdent,
    span: &TokenRange,
) -> CHLResult<bool> {
    let form = match form.resolve() {
        Some(Substituted::Form(form)) => form,
        Some(Substituted::Value(value)) => {
            let Some(ty) = value::as_type(value) else {
                return Ok(false);
            };
            return Ok(crate::eval::aggregate::member_path(context.env(), ty, name).is_some());
        }
        None => return Ok(false),
    };
    match form.body.expr(form.expr).kind() {
        HMIRExprKind::BindType { ty, .. } => form_has_member(context, form.at(*ty), name, span),
        HMIRExprKind::Type(ty) => match ty.kind() {
            HMIRExprTypeKind::Nominal(nominal) => {
                form_has_member(context, form.at(*nominal.inner()), name, span)
            }
            HMIRExprTypeKind::Struct { fields, .. } | HMIRExprTypeKind::Union { fields, .. } => {
                for field in fields {
                    if field.name() == Some(name) {
                        return Ok(true);
                    }
                    if field.name().is_none()
                        && form_has_member(context, form.at(*field.ty()), name, span)?
                    {
                        return Ok(true);
                    }
                }
                Ok(false)
            }
            _ => Ok(false),
        },
        _ => Ok(false),
    }
}

fn resolve_source(
    context: &mut LocalLoweringContext,
    source: &CompletingSource,
    demand: LayoutDemand,
    span: &TokenRange,
) -> CHLResult<Option<MIRTypeLayout>> {
    match source {
        CompletingSource::Global(def) => {
            let unit = context.unit(def.brand());
            let source_def = unit
                .resolve_def(*def)
                .expect("completing global exists in its unit");
            let HMIRDefKind::ComptimeGlobal(global) = declaration::canonical(source_def).kind()
            else {
                return Ok(None);
            };
            let form = Form {
                source: Some(def.brand()),
                ..Form::new(global.body(), global.initializer())
            };
            resolve_form(context, form, demand, span)
        }
        CompletingSource::Template { def, args } => {
            let function = symbol::function(context.env_mut(), *def)?;
            let Some(definition) = function.def() else {
                return Ok(None);
            };
            let scope = AliasScope {
                def: *def,
                function: &function,
                arguments: vec![None; function.params().len()],
                values: args.iter().cloned().map(Some).collect(),
                parent: None,
            };
            let form = Form {
                body: function.body(),
                expr: definition.root(),
                scope: Some(&scope),
                source: Some(def.brand()),
                argument: false,
                eta: false,
            };
            resolve_form(context, form, demand, span)
        }
    }
}

fn resolve_form(
    context: &mut LocalLoweringContext,
    form: Form<'_>,
    demand: LayoutDemand,
    span: &TokenRange,
) -> CHLResult<Option<MIRTypeLayout>> {
    let form = match form.resolve() {
        Some(Substituted::Form(form)) => form,
        Some(Substituted::Value(value)) => {
            let Some(ty) = value::as_type(value) else {
                return Ok(None);
            };
            return resolve_type(context, ty, demand, span);
        }
        None => return Ok(None),
    };

    match form.body.expr(form.expr).kind() {
        HMIRExprKind::BindType { ty, .. } => resolve_form(context, form.at(*ty), demand, span),
        HMIRExprKind::Type(ty) => {
            let arch = context.env().architecture();
            match ty.kind() {
                HMIRExprTypeKind::Void | HMIRExprTypeKind::Unreachable => {
                    Ok(Some(MIRTypeLayout::new(0, 1)))
                }
                HMIRExprTypeKind::Str(None) => Ok(Some(MIRTypeLayout::new(1, 1))),
                HMIRExprTypeKind::Str(Some(length)) => {
                    Ok(Some(MIRTypeLayout::new(*length as usize, 1)))
                }
                HMIRExprTypeKind::Int(int_ty) => {
                    let bytes = mir_int(int_ty.width()).bytes();
                    Ok(Some(MIRTypeLayout::new(
                        bytes,
                        bytes.min(arch.pointer_size()),
                    )))
                }
                HMIRExprTypeKind::Float(float_ty) => {
                    let bytes = mir_float(float_ty.width()).bytes();
                    Ok(Some(MIRTypeLayout::new(
                        bytes,
                        bytes.min(arch.pointer_size()),
                    )))
                }
                HMIRExprTypeKind::PointerTo { .. } | HMIRExprTypeKind::ReferenceTo { .. } => Ok(Some(
                    MIRTypeLayout::new(arch.pointer_size(), arch.pointer_alignment()),
                )),
                HMIRExprTypeKind::Type(_)
                | HMIRExprTypeKind::Staged(..)
                | HMIRExprTypeKind::Dependent
                | HMIRExprTypeKind::Function { .. } => Ok(Some(MIRTypeLayout::new(1, 1))),
                HMIRExprTypeKind::Builtin {
                    size, alignment, ..
                } => Ok(Some(MIRTypeLayout::new(*size, (*alignment).max(1)))),
                HMIRExprTypeKind::Nominal(HMIRNominal::Aligned { .. }) => Ok(None),
                HMIRExprTypeKind::Nominal(nominal) => {
                    resolve_form(context, form.at(*nominal.inner()), demand, span)
                }
                HMIRExprTypeKind::Array { element, length } => match demand {
                    LayoutDemand::AlignOnly => {
                        let Some(elem) = resolve_form(
                            context,
                            form.at(*element),
                            LayoutDemand::AlignOnly,
                            span,
                        )?
                        else {
                            return Ok(None);
                        };
                        Ok(Some(MIRTypeLayout::new(0, elem.alignment())))
                    }
                    LayoutDemand::Full => {
                        let Some(elem) =
                            resolve_form(context, form.at(*element), LayoutDemand::Full, span)?
                        else {
                            return Ok(None);
                        };
                        let Some(ArrayLength::Bounded(length)) =
                            eval_array_length(context, form.at(*length), span)?
                        else {
                            return Ok(None);
                        };
                        let size = usize::try_from(length)
                            .ok()
                            .and_then(|length| elem.size().checked_mul(length))
                            .ok_or_else(|| hmir_error(span, &mir::SIZE_OVERFLOW, ()))?;
                        Ok(Some(MIRTypeLayout::new(size, elem.alignment())))
                    }
                },
                HMIRExprTypeKind::Struct { fields, packed }
                | HMIRExprTypeKind::Union { fields, packed } => {
                    let is_struct = matches!(ty.kind(), HMIRExprTypeKind::Struct { .. });
                    let is_union = !is_struct;
                    resolve_aggregate(
                        context,
                        form,
                        fields,
                        is_struct,
                        is_union,
                        false,
                        *packed,
                        demand,
                        span,
                    )
                }
                HMIRExprTypeKind::TaggedUnion { fields } => resolve_aggregate(
                    context,
                    form,
                    fields,
                    false,
                    true,
                    true,
                    false,
                    demand,
                    span,
                ),
                HMIRExprTypeKind::Undefined(_) => Ok(None),
            }
        }
        HMIRExprKind::Call {
            callee,
            args,
            named,
        } => {
            if let Some((def, curried)) = resolve_callee(context, form, *callee, span)? {
                let function = symbol::function(context.env_mut(), def)?;
                if let Some(root) = layout_body(&function) {
                    if form.scope.is_some_and(|scope| scope.contains(def)) {
                        return Ok(None);
                    }
                    let Ok((bound, false)) = call::bind(
                        Some(&function),
                        function.signature(),
                        &curried,
                        form.body,
                        args,
                        named,
                        &symbol::name(context.env(), def),
                        form.body.expr(form.expr).span(),
                    ) else {
                        return Ok(None);
                    };
                    let scope = pattern::bind_alias(form, def, &function, &curried, bound);
                    let expanded = Form {
                        body: function.body(),
                        expr: root,
                        scope: Some(&scope),
                        source: Some(def.brand()),
                        argument: false,
                        eta: false,
                    };
                    return resolve_form(context, expanded, demand, span);
                }
            }
            let Some(ty) = eval_form_type(context, form, span)? else {
                return Ok(None);
            };
            resolve_type(context, ty, demand, span)
        }
        HMIRExprKind::Local(_) => Ok(None),
        _ => {
            let Some(ty) = eval_form_type(context, form, span)? else {
                return Ok(None);
            };
            resolve_type(context, ty, demand, span)
        }
    }
}

fn resolve_aggregate(
    context: &mut LocalLoweringContext,
    form: Form<'_>,
    fields: &[HMIRFieldDef<HMIRExprID>],
    is_struct: bool,
    is_union: bool,
    is_tagged: bool,
    packed: bool,
    demand: LayoutDemand,
    span: &TokenRange,
) -> CHLResult<Option<MIRTypeLayout>> {
    if demand == LayoutDemand::AlignOnly {
        if packed {
            return Ok(None);
        }
        let mut alignment = 1usize;
        for field in fields {
            if !field.has_payload() {
                continue;
            }
            if let Some(width) = field.bit_width()
                && (width == 0 || field.name().is_none())
            {
                continue;
            }
            let Some(layout) = resolve_field_layout(
                context,
                form.at(*field.ty()),
                is_struct,
                LayoutDemand::AlignOnly,
                span,
            )?
            else {
                return Ok(None);
            };
            alignment = alignment.max(layout.alignment());
        }
        return Ok(Some(MIRTypeLayout::new(0, alignment)));
    }

    let mut input = Vec::with_capacity(fields.len());
    for (index, field) in fields.iter().enumerate() {
        let storage = if !field.has_payload() {
            MIRTypeLayout::new(0, 1)
        } else {
            let Some(layout) = resolve_field_layout(
                context,
                form.at(*field.ty()),
                is_struct,
                LayoutDemand::Full,
                span,
            )?
            else {
                return Ok(None);
            };
            layout
        };
        input.push((
            index,
            storage,
            None,
            field
                .bit_width()
                .map(|width| (width, field.name().is_some())),
        ));
    }
    let (_, payload) = layout_fields(input.into_iter(), is_union, packed);
    Ok(Some(if is_tagged {
        payload.with_tag()
    } else {
        payload
    }))
}

fn resolve_field_layout(
    context: &mut LocalLoweringContext,
    form: Form<'_>,
    in_struct: bool,
    demand: LayoutDemand,
    span: &TokenRange,
) -> CHLResult<Option<MIRTypeLayout>> {
    if in_struct
        && let Some(Substituted::Form(resolved)) = form.resolve()
        && let HMIRExprKind::Type(ty) = resolved.body.expr(resolved.expr).kind()
    {
        match ty.kind() {
            HMIRExprTypeKind::Undefined(HMIRUndefined::Array { element }) => {
                let Some(elem) = resolve_form(
                    context,
                    resolved.at(*element),
                    LayoutDemand::AlignOnly,
                    span,
                )?
                else {
                    return Ok(None);
                };
                return Ok(Some(MIRTypeLayout::new(0, elem.alignment())));
            }
            HMIRExprTypeKind::Array { element, length } => {
                if matches!(
                    eval_array_length(context, resolved.at(*length), span)?,
                    Some(ArrayLength::Unbounded)
                ) {
                    let Some(elem) = resolve_form(
                        context,
                        resolved.at(*element),
                        LayoutDemand::AlignOnly,
                        span,
                    )?
                    else {
                        return Ok(None);
                    };
                    return Ok(Some(MIRTypeLayout::new(0, elem.alignment())));
                }
            }
            _ => {}
        }
    }
    resolve_form(context, form, demand, span)
}

fn resolve_callee(
    context: &mut LocalLoweringContext,
    form: Form<'_>,
    callee: HMIRExprID,
    span: &TokenRange,
) -> CHLResult<Option<(HMIRDefID, Vec<Option<HMIRValue>>)>> {
    let callee_form = match form.at(callee).resolve() {
        Some(Substituted::Form(form)) => form,
        Some(Substituted::Value(value)) => {
            return Ok(extract_function(value.clone()));
        }
        None => return Ok(None),
    };
    let expr = callee_form.body.expr(callee_form.expr);
    let source = callee_form.source.unwrap_or_else(|| context.source());
    match expr.kind() {
        HMIRExprKind::Def(def) => Ok(Some((*def, Vec::new()))),
        HMIRExprKind::Name { name: ident, tag } => {
            let def = context.relocated(source, |context| {
                name::resolve(context, expr.span(), ident, *tag)
            })?;
            Ok(def.map(|def| (def, Vec::new())))
        }
        _ => {
            let Some(value) = eval_form_value(context, callee_form, span)? else {
                return Ok(None);
            };
            Ok(extract_function(value))
        }
    }
}

fn layout_body(function: &HMIRFunction) -> Option<HMIRExprID> {
    if let Some(root) = function.transparent_body() {
        return Some(root);
    }
    if !function.returns_type() {
        return None;
    }
    let root = function.def()?.root();
    matches!(function.body().expr(root).kind(), HMIRExprKind::Type(_)).then_some(root)
}

fn extract_function(value: HMIRValue) -> Option<(HMIRDefID, Vec<Option<HMIRValue>>)> {
    let (callee, curried) = match value::into_application(value) {
        Ok(application) => (*application.callee, application.args),
        Err(callee) => (callee, Vec::new()),
    };
    Some((value::as_function(&callee)?, curried))
}

fn eval_array_length(
    context: &mut LocalLoweringContext,
    form: Form<'_>,
    span: &TokenRange,
) -> CHLResult<Option<ArrayLength>> {
    let value = match form.resolve() {
        Some(Substituted::Value(value)) => value.clone(),
        Some(Substituted::Form(form)) => {
            if matches!(form.body.expr(form.expr).kind(), HMIRExprKind::Hole(_)) {
                return Ok(None);
            }
            let Some(value) = eval_form_value(context, form, span)? else {
                return Ok(None);
            };
            value
        }
        None => return Ok(None),
    };
    if matches!(context.env().resolve_kind(value.ty()), HMIRTypeKind::Void) {
        return Ok(Some(ArrayLength::Unbounded));
    }
    let (HMIRTypeKind::Int(int_ty), Some(raw)) = (
        context.env().resolve_kind(value.ty()),
        value::as_int(&value),
    ) else {
        return Ok(None);
    };
    let normalized = int::normalize(raw, *int_ty);
    if int::signed(*int_ty) && normalized < 0 {
        return Ok(None);
    }
    Ok(u64::try_from(normalized as u128).ok().map(ArrayLength::Bounded))
}

fn eval_form_type(
    context: &mut LocalLoweringContext,
    form: Form<'_>,
    span: &TokenRange,
) -> CHLResult<Option<HMIRTypeID>> {
    in_form_context(context, form, span, |child| {
        eval_type(child, form.body, form.expr)
            .and_then(|evaluation| Ok(flow::top(evaluation.description())?))
    })
}

fn eval_form_value(
    context: &mut LocalLoweringContext,
    form: Form<'_>,
    span: &TokenRange,
) -> CHLResult<Option<HMIRValue>> {
    in_form_context(context, form, span, |child| {
        eval(child, form.body, form.expr)?.ready()
    })
}

fn in_form_context<T>(
    context: &mut LocalLoweringContext,
    form: Form<'_>,
    span: &TokenRange,
    run: impl FnOnce(&mut LocalLoweringContext) -> crate::eval::EvalResult<T>,
) -> CHLResult<Option<T>> {
    let Some(bindings) = collect_bindings(form) else {
        return Ok(None);
    };
    let source = form.source.unwrap_or_else(|| context.source());
    let mut child = context
        .child(None, FnContext::Comptime(ComptimeContext::new()), None)
        .sourced(source);
    for (local, value) in bindings {
        let decl = form.body.local(local);
        let target = storage::allocate(&mut child, value.ty(), decl.name().cloned(), decl.span())?;
        crate::eval::storage::initialize(&mut child, &target, Some(&value), decl.span())?;
        storage::bind_local(&mut child, local, target);
    }
    match run(&mut child) {
        Ok(value) => Ok(Some(value)),
        Err(EvalExit::Diagnostic(error)) if error.code() == typecheck::INCOMPLETE_TYPE.code => {
            Ok(None)
        }
        Err(EvalExit::Diagnostic(error)) => Err(error),
        Err(EvalExit::Stop(_)) => Err(hmir_error(span, &mir::COMPTIME_CONTROL_ESCAPE, ())),
    }
}

fn collect_bindings(form: Form<'_>) -> Option<Vec<(chl_hmir::body::HMIRLocalID, HMIRValue)>> {
    let references = staged::references(form.body, form.expr);
    if references.is_empty() {
        return Some(Vec::new());
    }
    let scope = form.scope?;
    let mut bindings = Vec::with_capacity(references.len());
    for local in references {
        let index = scope.function.params().iter().position(|param| *param == local)?;
        let value = if let Some(arg) = scope.arguments[index] {
            match arg.resolve()? {
                Substituted::Value(value) => value.clone(),
                Substituted::Form(_) => return None,
            }
        } else {
            scope.values.get(index).and_then(Option::as_ref)?.clone()
        };
        bindings.push((local, value));
    }
    Some(bindings)
}
