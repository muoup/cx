use chl_hir::ast::types::HIRTagKind;
use chl_hmir::{
    HMIRBodyContext,
    body::HMIRLocalID,
    expr::{HMIRExprID, HMIRExprKind},
    ty::{
        HMIRExprType, HMIRExprTypeKind, HMIRType, HMIRTypeID, HMIRTypeKind, HMIRUndefined,
        aggregate::{HMIRDeclaredMove, HMIRMoveSemantics},
        context::HMIRTypeContext,
    },
};
use chl_log::{
    CHLResult,
    catalogue::{mir, typecheck},
};

use crate::{
    emit::{comptime::int, storage},
    env::{
        function::{LocalLoweringContext, memory::layout},
        resolver::demand,
    },
    eval::{eval_annotation, eval_comptime, eval_type, flow, name::type_value, staged, types},
    log::hmir_error,
    value,
};

// A named aggregate is reserved before its members are evaluated, so that they may refer to it; 'reserved' is
// the type already reserved for it
pub(crate) fn construct_type(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    ty: &HMIRExprType,
    reserved: Option<HMIRTypeID>,
) -> CHLResult<HMIRTypeID> {
    let semantics = ty.semantics().map(|declared| {
        CHLResult::Ok(match declared {
            HMIRDeclaredMove::Explicit(semantics) => *semantics,
            HMIRDeclaredMove::CopyTraits(_) => HMIRMoveSemantics::default(),
        })
    })?;
    // A tagged union shares the union tag namespace
    let aggregate = match ty.kind() {
        HMIRExprTypeKind::Struct { .. } => Some(HIRTagKind::Struct),
        HMIRExprTypeKind::Union { .. } | HMIRExprTypeKind::TaggedUnion { .. } => {
            Some(HIRTagKind::Union)
        }
        _ => None,
    };
    let nominal = aggregate.zip(reserved).map(|(tag, id)| {
        let kind = HMIRTypeKind::Undefined(HMIRUndefined::Forward(Some(tag)));
        let placeholder = HMIRType::new(kind, semantics, ty.decl_span().clone(), None);
        context.env_mut().resolver_mut().set_nominal_placeholder(id, placeholder);
        id
    });
    let move_semantics = declared_move(context, body, &ty.semantics().move_semantics)?;
    let complete = match ty.kind() {
        HMIRExprTypeKind::Function { signature: source, decays } => {
            let complete = evaluate(context, body, ty, move_semantics)?;
            let HMIRTypeKind::Function { signature, .. } = complete.kind() else {
                unreachable!("a function type evaluates to one")
            };
            let signature = types::adjust_signature(context, body, source, signature)?;
            HMIRType::new(
                HMIRTypeKind::Function { signature, decays: *decays },
                *complete.semantics(),
                complete.decl_span().clone(),
                complete.debug_name().map(str::to_owned),
            )
        }
        HMIRExprTypeKind::Nominal { inner, .. } => {
            let inner =
                flow::top(eval_type(context, body, *inner).and_then(|ty| ty.description()))?;
            HMIRType::new(
                HMIRTypeKind::Nominal { inner, strong_identifier: None },
                semantics,
                ty.decl_span().clone(),
                None,
            )
        }
        HMIRExprTypeKind::Staged(inner, mode) => {
            let inner =
                flow::top(eval_type(context, body, *inner).and_then(|ty| ty.description()))?;
            return staged::code_type(context.env_mut(), inner, (*mode).into(), ty.decl_span());
        }
        HMIRExprTypeKind::Aligned { inner, alignment } => {
            let inner =
                flow::top(eval_type(context, body, *inner).and_then(|ty| ty.description()))?;
            let requested = eval_alignment(context, body, *alignment)?;
            let Some(requested) = requested else {
                return Ok(inner);
            };
            validate_aligned_target(context, inner, requested, ty.decl_span())?;
            let specifiers = chl_hmir::ty::aggregate::HMIRTypeSemantics {
                alignment: Some(requested),
                ..semantics
            };
            return Ok(types::qualify::specify(
                context,
                inner,
                specifiers,
                ty.decl_span(),
            ));
        }
        HMIRExprTypeKind::Array { element, length } => {
            let element = member(context, body, *element, ty.kind())?;
            validate_array_element_alignment(context, element, ty.decl_span())?;
            let kind = match array_length(context, body, *length)? {
                Some(length) => HMIRTypeKind::Array { element, length },
                None => HMIRTypeKind::Undefined(HMIRUndefined::Array { element }),
            };
            array_type(ty, kind, move_semantics)?
        }
        _ => evaluate(context, body, ty, move_semantics)?,
    };
    types::validate(context.env(), &complete)?;
    let resolver = context.env_mut().resolver_mut();
    let inner = resolver.realize_type(complete);
    Ok(match nominal {
        Some(id) => {
            resolver.complete_nominal(id, inner);
            id
        }
        None => inner,
    })
}

pub(crate) struct Aggregate<'a> {
    pub ty: &'a HMIRExprType,
    binding: Option<HMIRLocalID>,
}

pub(crate) fn aggregate(body: &HMIRBodyContext, expr: HMIRExprID) -> Option<Aggregate<'_>> {
    let HMIRExprKind::Type(ty) = body.expr(expr).kind() else {
        return None;
    };
    let (ty, binding) = match ty.kind() {
        HMIRExprTypeKind::Strong { inner, binding } => {
            let HMIRExprKind::Type(inner) = body.expr(*inner).kind() else {
                return None;
            };
            (inner, *binding)
        }
        _ => (ty, None),
    };
    matches!(
        ty.kind(),
        HMIRExprTypeKind::Struct { .. }
            | HMIRExprTypeKind::Union { .. }
            | HMIRExprTypeKind::TaggedUnion { .. }
            | HMIRExprTypeKind::Undefined(HMIRUndefined::Forward(_))
    )
    .then_some(Aggregate { ty, binding })
}

pub(crate) fn define_aggregate(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    aggregate: Aggregate<'_>,
    mut reserved: Option<HMIRTypeID>,
) -> CHLResult<HMIRTypeID> {
    if let Some(local) = aggregate.binding {
        if let Some(ty) = context.get_local(&local).and_then(value::as_type) {
            return Ok(ty);
        }
        let ty = aggregate.ty;
        let span = ty.decl_span();
        let reserved = *reserved.get_or_insert_with(|| {
            let forward = HMIRTypeKind::Undefined(HMIRUndefined::Forward(None));
            let placeholder = HMIRType::new(
                forward,
                Default::default(),
                span.clone(),
                ty.debug_name().map(str::to_owned),
            );
            let specialization = context.nominal_scope();
            context
                .env_mut()
                .resolver_mut()
                .reserve_nominal(placeholder, specialization)
        });
        let value = type_value(context, reserved, span)?;
        storage::bind_local(context, local, value);
    }
    construct_type(context, body, aggregate.ty, reserved)
}

// An array bounded by '_' has no type of its own, only one an expected array type completes
pub(crate) fn hole_bounded(body: &HMIRBodyContext, ty: &HMIRExprType) -> Option<HMIRExprID> {
    match ty.kind() {
        HMIRExprTypeKind::Array { element, length }
            if matches!(body.expr(*length).kind(), HMIRExprKind::Hole(_)) =>
        {
            Some(*element)
        }
        _ => None,
    }
}

// The undefined array a hole-bounded array is completed from, apart from the type its expression names
pub(crate) fn undefined_array(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    ty: &HMIRExprType,
    element: HMIRExprID,
) -> CHLResult<HMIRTypeID> {
    let move_semantics = declared_move(context, body, &ty.semantics().move_semantics)?;
    let element = member(context, body, element, ty.kind())?;
    validate_array_element_alignment(context, element, ty.decl_span())?;
    let kind = HMIRTypeKind::Undefined(HMIRUndefined::Array { element });
    let undefined = array_type(ty, kind, move_semantics)?;
    types::validate(context.env(), &undefined)?;
    Ok(context.env_mut().resolver_mut().realize_type(undefined))
}

fn array_type(
    ty: &HMIRExprType,
    kind: HMIRTypeKind,
    move_semantics: HMIRMoveSemantics,
) -> CHLResult<HMIRType> {
    Ok(HMIRType::new(
        kind,
        ty.semantics().map(|_| CHLResult::Ok(move_semantics))?,
        ty.decl_span().clone(),
        ty.debug_name().map(str::to_owned),
    ))
}

fn evaluate(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    ty: &HMIRExprType,
    move_semantics: HMIRMoveSemantics,
) -> CHLResult<HMIRType> {
    ty.map(
        context,
        |context, inner| member(context, body, *inner, ty.kind()),
        |_, _| unreachable!("an array is constructed from its bound"),
        |_, _| Ok(move_semantics),
    )
}

fn declared_move(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    declared: &HMIRDeclaredMove,
) -> CHLResult<HMIRMoveSemantics> {
    match declared {
        HMIRDeclaredMove::Explicit(semantics) => Ok(*semantics),
        HMIRDeclaredMove::CopyTraits(source) => {
            let source =
                flow::top(eval_type(context, body, *source).and_then(|ty| ty.description()))?;
            demand::force(context.env_mut(), source)?;
            Ok(types::owned_semantics(context.env(), source).move_semantics)
        }
    }
}

fn member(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    expr: HMIRExprID,
    owner: &HMIRExprTypeKind,
) -> CHLResult<HMIRTypeID> {
    if matches!(owner, HMIRExprTypeKind::Function { .. }) {
        return flow::top(eval_annotation(context, body, expr).and_then(|ty| ty.description()));
    }
    let ty = flow::top(eval_type(context, body, expr).and_then(|ty| ty.description()))?;
    let subject = match owner {
        HMIRExprTypeKind::Array { .. } => "an array element",
        HMIRExprTypeKind::Struct { .. }
        | HMIRExprTypeKind::Union { .. }
        | HMIRExprTypeKind::TaggedUnion { .. } => "an aggregate member",
        _ => return Ok(ty),
    };
    types::require_nonreference(context.env(), ty, subject, body.expr(expr).span())?;
    let flexible = matches!(owner, HMIRExprTypeKind::Struct { .. })
        && context.env().is_unbounded_array(ty);
    if demand::complete(context.env_mut(), ty)? || flexible {
        return Ok(ty);
    }
    let subject = format!("{subject} of type '{}'", types::name(context.env(), ty));
    Err(hmir_error(
        body.expr(expr).span(),
        &typecheck::INCOMPLETE_TYPE,
        subject,
    ))
}

fn array_length(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    length: HMIRExprID,
) -> CHLResult<Option<u64>> {
    let span = body.expr(length).span();
    if matches!(body.expr(length).kind(), HMIRExprKind::Hole(_)) {
        return Err(hmir_error(
            span,
            &typecheck::CANNOT_INFER,
            "the array bound".into(),
        ));
    }
    let value = eval_comptime(context, body, length, None)?;
    if matches!(context.env().resolve_kind(value.ty()), HMIRTypeKind::Void) {
        return Ok(None);
    }
    let (HMIRTypeKind::Int(ty), Some(value)) =
        (context.env().resolve_kind(value.ty()), value::as_int(&value))
    else {
        let subject = ("array length".into(), "integer".into());
        return Err(hmir_error(span, &mir::EXPECTED_CONSTANT, subject));
    };

    let value = int::normalize(value, *ty);
    let (negative, found) = match int::signed(*ty) {
        true => (value < 0, value.to_string()),
        false => (false, (value as u128).to_string()),
    };
    let requirement = match negative {
        true => "a non-negative value".to_string(),
        false => match u64::try_from(value as u128) {
            Ok(length) => return Ok(Some(length)),
            Err(_) => format!("a value of at most {}", u64::MAX),
        },
    };

    let subject = ("array length".into(), requirement, Some(found));
    Err(hmir_error(span, &typecheck::TYPE_REQUIREMENT, subject))
}

const MAX_ALIGNMENT: u128 = 1 << 29;

fn eval_alignment(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    alignment: HMIRExprID,
) -> CHLResult<Option<u32>> {
    let span = body.expr(alignment).span();
    let value = eval_comptime(context, body, alignment, None)?;
    if let Some(ty) = value::as_type(&value) {
        if !demand::complete(context.env_mut(), ty)? {
            let subject = format!("alignas target '{}'", types::name(context.env(), ty));
            return Err(hmir_error(span, &typecheck::INCOMPLETE_TYPE, subject));
        }
        let align = layout(context.env_mut(), ty, span)?.alignment();
        return Ok(Some(align as u32));
    }
    let (HMIRTypeKind::Int(int_ty), Some(raw)) =
        (context.env().resolve_kind(value.ty()), value::as_int(&value))
    else {
        return Err(hmir_error(
            span,
            &typecheck::INVALID_ALIGNMENT,
            "expected a type or integer constant expression".into(),
        ));
    };
    let normalized = int::normalize(raw, *int_ty);
    if int::signed(*int_ty) && normalized < 0 {
        return Err(hmir_error(
            span,
            &typecheck::INVALID_ALIGNMENT,
            format!("{normalized} cannot be negative"),
        ));
    }
    let unsigned = normalized as u128;
    if unsigned == 0 {
        return Ok(None);
    }
    if !unsigned.is_power_of_two() {
        return Err(hmir_error(
            span,
            &typecheck::INVALID_ALIGNMENT,
            format!("{unsigned} is not a power of two"),
        ));
    }
    if unsigned > MAX_ALIGNMENT {
        return Err(hmir_error(
            span,
            &typecheck::INVALID_ALIGNMENT,
            format!("{unsigned} exceeds maximum supported alignment"),
        ));
    }
    Ok(Some(unsigned as u32))
}

fn validate_aligned_target(
    context: &mut LocalLoweringContext,
    inner: HMIRTypeID,
    requested: u32,
    span: &chl_tokens::TokenRange,
) -> CHLResult<()> {
    if matches!(
        context.env().resolve_kind(inner),
        HMIRTypeKind::Void | HMIRTypeKind::Function { .. } | HMIRTypeKind::Unreachable
    ) {
        return Err(hmir_error(
            span,
            &typecheck::INVALID_ALIGNMENT,
            format!(
                "cannot apply alignas to '{}'",
                types::name(context.env(), inner)
            ),
        ));
    }
    if !demand::complete(context.env_mut(), inner)? {
        let subject = format!("aligned type '{}'", types::name(context.env(), inner));
        return Err(hmir_error(span, &typecheck::INCOMPLETE_TYPE, subject));
    }
    let natural = layout(context.env_mut(), inner, span)?.alignment();
    if (requested as usize) < natural {
        return Err(hmir_error(
            span,
            &typecheck::WEAKER_ALIGNMENT,
            (requested as usize, natural),
        ));
    }
    Ok(())
}

fn validate_array_element_alignment(
    context: &mut LocalLoweringContext,
    element: HMIRTypeID,
    span: &chl_tokens::TokenRange,
) -> CHLResult<()> {
    if context.env().semantics(element).alignment.is_none() {
        return Ok(());
    }
    if !demand::complete(context.env_mut(), element)? {
        return Ok(());
    }
    let elem = layout(context.env_mut(), element, span)?;
    if elem.size() > 0 && elem.size() % elem.alignment() != 0 {
        return Err(hmir_error(
            span,
            &typecheck::OVERALIGNED_ARRAY_ELEMENT,
            (elem.size(), elem.alignment()),
        ));
    }
    Ok(())
}
