mod initializer;
pub(crate) mod pattern;
pub(crate) mod variant;

use rustc_hash::FxHashSet;

use chl_hmir::{
    HMIRAggregateOp, HMIRBinaryOp, HMIRBodyContext,
    body::HMIRLocalID,
    expr::HMIRExprID,
    ty::{
        HMIRTypeID, HMIRTypeKind, PointerKind,
        aggregate::{HMIRFieldDef, HMIRTypeQualifiers},
        context::HMIRTypeContext,
    },
};
use chl_log::{CHLResult, catalogue::typecheck};
use chl_tokens::TokenRange;
use chl_util::identifier::CHLIdent;

use crate::{
    emit::{self, op::AggregateOp},
    env::{
        HMIREnvironment,
        function::{LocalLoweringContext, memory::member_layout},
        resolver::demand,
    },
    eval::{
        EvalResult,
        arithmetic::{binary_operands, eval_input},
        coerce, comptime, deduce, eval, expr,
        flow::Evaluation,
        place, storage, types,
    },
    log::hmir_error,
    value::{self, HMIRValue, HMIRValueKind, immediate::HMIRImmValue},
};

pub(crate) fn eval_aggregate(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    op: &HMIRAggregateOp,
) -> EvalResult<Evaluation<HMIRValue>> {
    match op {
        HMIRAggregateOp::Member {
            base,
            name,
            indirect,
        } => eval_member(context, body, span, *base, name, *indirect),
        HMIRAggregateOp::Initialize { ty, fields } => {
            initializer::eval_initializer(context, body, span, *ty, fields)
        }
        HMIRAggregateOp::Index { base, index } => eval_index(context, body, span, *base, *index),
        HMIRAggregateOp::Is { value, pattern } => {
            pattern::eval_is(context, body, span, *value, pattern)
        }
        HMIRAggregateOp::Unpack { value, bindings } => {
            eval_unpack(context, body, span, *value, bindings)
        }
    }
}

pub(crate) fn eval_index(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    base: HMIRExprID,
    subscript: HMIRExprID,
) -> EvalResult<Evaluation<HMIRValue>> {
    let mut operand = |expr| -> EvalResult<_> {
        let value = eval_input(context, body, expr)?;
        let env = context.env();
        let unaligned =
            types::is_unaligned(env, value.ty()) && env.is_array(env.referent(value.ty()));
        Ok((coerce::promotion::operand(context, value, span)?, unaligned))
    };
    let (base, base_unaligned) = operand(base)?;
    let (subscript, subscript_unaligned) = operand(subscript)?;
    let (pointer, unaligned) = match context.env().pointer_inner(base.ty()) {
        Some(_) => (base.clone(), base_unaligned),
        None => (subscript.clone(), subscript_unaligned),
    };
    let element = binary_operands(context, span, HMIRBinaryOp::Add, base, subscript)?;
    let value = place::dereference(context, element, Some((&pointer, unaligned)), span)?;
    Ok(Evaluation::Ready(value))
}

pub(crate) fn eval_member(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    base: HMIRExprID,
    name: &CHLIdent,
    indirect: bool,
) -> EvalResult<Evaluation<HMIRValue>> {
    let base = eval(context, body, base)?.ready()?;
    let base = coerce::collapse(context, base, span)?;
    let owner = context.env().referent(base.ty());
    if context.env().pointer_kind(owner) == Some(PointerKind::Ref) {
        if !indirect {
            let member = (types::name(context.env(), owner), name.to_string());
            let error = hmir_error(span, &typecheck::UNKNOWN_MEMBER, member);
            return Err(error
                .with_note(
                    "use '->' to access a member through a reference pointer",
                    None,
                )
                .into());
        }
        let base = place::dereference(context, base, None, span)?;
        return Ok(Evaluation::Ready(member(context, base, name, span, false)?));
    }
    let opaque = matches!(base.kind(), HMIRValueKind::Immediate(HMIRImmValue::Opaque));
    if context.is_runtime() && types::comptime_only(context.env(), owner) && !opaque {
        let mut child = comptime::child(context);
        let field = member(&mut child, base, name, span, true)?;
        let value = emit::comptime::storage::contents(&mut child, &field, span)?;
        return Ok(Evaluation::Ready(comptime::converge(
            &mut child, value, span,
        )?));
    }
    Ok(Evaluation::Ready(member(context, base, name, span, true)?))
}

fn member(
    context: &mut LocalLoweringContext,
    base: HMIRValue,
    name: &CHLIdent,
    span: &TokenRange,
    coerce_base: bool,
) -> CHLResult<HMIRValue> {
    let opaque = matches!(base.kind(), HMIRValueKind::Immediate(HMIRImmValue::Opaque));
    let mut value = if opaque || !coerce_base {
        base
    } else {
        coerce::aggregate(context, base, span)?
    };
    let mut ty = context.env().referent(value.ty());
    demand::force(context.env_mut(), ty)?;
    let Some(path) = member_path(context.env(), ty, name) else {
        let member = (types::name(context.env(), ty), name.to_string());
        return Err(hmir_error(span, &typecheck::UNKNOWN_MEMBER, member));
    };
    for index in path {
        let field_ty = *member_fields(context.env(), ty)[index].ty();
        if !opaque {
            value = field(context, &value, index, field_ty, span)?;
        }
        ty = field_ty;
    }
    if opaque {
        return deduce::placeholder(context, ty, span);
    }
    Ok(value)
}

// The member 'index' of the aggregate 'base' references, referenced as 'ty&' with the owner's qualifiers
pub(crate) fn field(
    context: &mut LocalLoweringContext,
    base: &HMIRValue,
    index: usize,
    ty: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let owner = context.env().referent(base.ty());
    if matches!(
        context.env().resolve_kind(owner),
        HMIRTypeKind::Union { .. }
    ) && types::contains_nonnull_pointer(context.env(), ty)
    {
        expr::require_nonsafe(
            context,
            span,
            "accessing a union field containing a non-null pointer",
        )?;
    }
    let owner_qualifiers = context.env().qualifiers(owner);
    let qualifiers = HMIRTypeQualifiers {
        constant: owner_qualifiers.constant,
        volatile: owner_qualifiers.volatile,
        restrict: false,
    };
    let ty = types::qualify::specify(context, ty, qualifiers, span);
    let bitfield = match member_fields(context.env(), owner)
        .get(index)
        .and_then(HMIRFieldDef::bit_width)
    {
        Some(_) => member_layout(context.env_mut(), owner, index, span)?.1,
        None => None,
    };
    let owner_packed = matches!(
        context.env().resolve_kind(owner),
        HMIRTypeKind::Struct { packed: true, .. } | HMIRTypeKind::Union { packed: true, .. }
    );
    let base_unaligned = types::is_unaligned(context.env(), base.ty());
    let maybe_unaligned = base_unaligned
        || (owner_packed && context.env().alignment(ty).is_none());
    let unaligned = maybe_unaligned && types::access_alignment(context.env_mut(), ty, span)? > 1;
    let reference = types::realize(
        context.env_mut(),
        HMIRTypeKind::ReferenceTo {
            inner: ty,
            bitfield,
            unaligned,
        },
        span,
    );
    let base = base.clone();
    let projection = match context.env().resolve_kind(owner) {
        HMIRTypeKind::TaggedUnion { .. } => AggregateOp::SumVariant {
            value: base,
            variant: index,
            sum: owner,
        },
        _ => AggregateOp::StructField {
            base,
            field: index,
            aggregate: owner,
        },
    };
    emit::intrinsics::aggregate(context, &projection, reference, span)
}

pub(crate) fn eval_unpack(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    value: HMIRExprID,
    bindings: &[(CHLIdent, HMIRLocalID)],
) -> EvalResult<Evaluation<HMIRValue>> {
    struct Projection {
        index: usize,
        name: CHLIdent,
        local: HMIRLocalID,
        ty: HMIRTypeID,
    }

    expr::require_impure(context, span, "@unpack")?;
    let source = (eval(context, body, value))?.ready()?;
    let source_ty = source.ty();
    demand::force(context.env_mut(), source_ty)?;
    let fields = match context.env().resolve_kind(source_ty) {
        HMIRTypeKind::Struct { fields, .. } if !context.env().is_reference(source_ty) => fields.clone(),
        _ => {
            let mismatch = (
                "@unpack".into(),
                "owned structured type".into(),
                types::name(context.env(), source_ty),
            );
            return Err(hmir_error(span, &typecheck::TYPE_MISMATCH, mismatch).into());
        }
    };

    let mut seen_fields = FxHashSet::default();
    let mut seen_bindings = FxHashSet::default();
    let mut projections = Vec::with_capacity(bindings.len());
    for (name, local) in bindings {
        let Some(index) = fields.iter().position(|field| field.name() == Some(name)) else {
            let member = (types::name(context.env(), source_ty), name.to_string());
            return Err(hmir_error(span, &typecheck::UNKNOWN_MEMBER, member).into());
        };
        if !seen_fields.insert(index) {
            let item = (name.to_string(), "@unpack binding".into());
            return Err(hmir_error(span, &typecheck::DUPLICATE_ITEM, item).into());
        }
        let binding = body
            .local(*local)
            .name()
            .expect("an unpack binding is named");
        if !seen_bindings.insert(binding.clone()) {
            return Err(hmir_error(
                span,
                &typecheck::INCOMPATIBLE_DECLARATION,
                binding.to_string(),
            )
            .into());
        }
        projections.push(Projection {
            index,
            name: binding.clone(),
            local: *local,
            ty: *fields[index].ty(),
        });
    }

    let dropped = fields.iter().enumerate().find(|(index, field)| {
        context.env().is_nodrop(*field.ty()) && !seen_fields.contains(index)
    });
    if let Some((index, field)) = dropped {
        let name = field
            .name()
            .map_or_else(|| format!("field {index}"), ToString::to_string);
        let entity = (
            format!("drop of @nodrop field {name}"),
            "@unpack statement".into(),
        );
        return Err(hmir_error(span, &typecheck::MISSING_ENTITY, entity).into());
    }

    let source = match value::as_place(&source) {
        Some(_) => source,
        None => coerce::temporary(context, &source, span)?,
    };
    for Projection {
        index,
        name,
        local,
        ty,
    } in projections
    {
        let projected = field(context, &source, index, ty, span)?;
        let value = if types::bitfield(context.env(), projected.ty()).is_some() {
            emit::storage::read(context, &projected, span)?
        } else {
            emit::storage::lift(context, &projected, span)?
        };
        let target = emit::storage::allocate(context, ty, Some(name), span)?;
        storage::initialize(context, &target, Some(&value), span)?;
        emit::storage::bind_local(context, local, target);
    }
    Ok(Evaluation::Ready(value::unit(context.env())))
}

pub(crate) fn member_fields<'a>(
    env: &'a HMIREnvironment,
    ty: HMIRTypeID,
) -> &'a [HMIRFieldDef<HMIRTypeID>] {
    match env.resolve_kind(ty) {
        HMIRTypeKind::Struct { fields, .. } | HMIRTypeKind::Union { fields, .. } => fields,
        _ => &[],
    }
}

// The field indices that lead to a member, which may sit inside of anonymous members
pub(crate) fn member_path(
    env: &HMIREnvironment,
    ty: HMIRTypeID,
    name: &CHLIdent,
) -> Option<Vec<usize>> {
    member_fields(env, ty)
        .iter()
        .enumerate()
        .find_map(|(index, field)| match field.name() {
            Some(field_name) if field_name == name => Some(vec![index]),
            Some(_) => None,
            None => {
                let mut path = member_path(env, *field.ty(), name)?;
                path.insert(0, index);
                Some(path)
            }
        })
}
