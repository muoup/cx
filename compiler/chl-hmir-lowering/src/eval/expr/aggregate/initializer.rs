use chl_hmir::{
    HMIRBodyContext,
    expr::HMIRExprID,
    ty::{
        HMIRTypeID, HMIRTypeKind, HMIRUndefined, aggregate::HMIRFieldDef,
        context::HMIRTypeContext, intrinsic::HMIRIntWidth,
    },
};
use chl_log::{CHLResult, catalogue::typecheck};
use chl_tokens::TokenRange;
use chl_util::identifier::CHLIdent;

use super::variant;
use crate::{
    emit::{self, op::AggregateOp},
    env::{function::LocalLoweringContext, resolver::demand},
    eval::{EvalResult, coerce, eval_expected, eval_type, flow::{EvalExit, Evaluation}, types},
    log::hmir_error,
    value::HMIRValue,
};

pub(crate) fn eval_initializer(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    ty: HMIRExprID,
    fields: &[(Option<CHLIdent>, HMIRExprID)],
) -> EvalResult<Evaluation<HMIRValue>> {
    let ty = eval_type(context, body, ty)?.guide();
    let (span, fields) = (span.clone(), fields.to_vec());
    ty.and_then(context, body, move |context, body, ty| {
        let (span, fields) = (&span, fields.as_slice());
        demand::force(context.env_mut(), ty)?;
        match context.env().resolve_kind(ty) {
            HMIRTypeKind::Struct { fields: declared, .. }
            | HMIRTypeKind::Union { fields: declared, .. } => {
                let declared = declared.clone();
                structure(context, body, span, ty, &declared, fields)
            }
            HMIRTypeKind::Array { element, length } => {
                array(context, body, span, ty, *element, Some(*length), fields)
            }
            HMIRTypeKind::Undefined(HMIRUndefined::Array { element }) => {
                array(context, body, span, ty, *element, None, fields)
            }
            HMIRTypeKind::TaggedUnion { .. } => tagged(context, body, span, ty, fields),
            _ => scalar(context, body, span, ty, fields),
        }
    })
}

pub(crate) fn initialize(
    context: &mut LocalLoweringContext,
    ty: HMIRTypeID,
    fields: &[(usize, HMIRValue)],
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let env = context.env();
    let error = match env.resolve_kind(ty) {
        HMIRTypeKind::Struct { fields: declared, .. } => {
            let require_all = env.is_nocopy(ty);
            declared.iter().enumerate().find_map(|(index, field)| {
                let field_ty = *field.ty();
                if env.is_unbounded_array(field_ty) || fields.iter().any(|(i, _)| *i == index) {
                    return None;
                }
                let zeroable = types::is_zero_initializable(env, field_ty);
                if !require_all && zeroable {
                    return None;
                }
                let owner = types::name(env, ty);
                let subject = match field.name() {
                    Some(name) => format!("field '{name}' of '{owner}'"),
                    None => format!("field {index} of '{owner}'"),
                };
                let note = match zeroable {
                    true => format!("'{owner}' cannot zero-initialize omitted fields"),
                    false => format!(
                        "type '{}' cannot be zero-initialized",
                        types::name(env, field_ty)
                    ),
                };
                Some((subject, note))
            })
        }
        HMIRTypeKind::Union { fields: declared, .. } if fields.is_empty() => {
            let disallowed = declared.first().is_some_and(|field| {
                env.is_nocopy(ty) || !types::is_zero_initializable(env, *field.ty())
            });
            disallowed.then(|| {
                let owner = types::name(env, ty);
                (
                    format!("union '{owner}'"),
                    format!("'{owner}' cannot be zero-initialized"),
                )
            })
        }
        HMIRTypeKind::Array { element, length }
            if *length > fields.len() as u64 && !types::is_zero_initializable(env, *element) =>
        {
            let element = types::name(env, *element);
            Some((
                format!("omitted element of type '{element}'"),
                format!("type '{element}' cannot be zero-initialized"),
            ))
        }
        _ => None,
    };
    if let Some((subject, note)) = error {
        let requirement = (subject, "an explicit initializer".into(), None);
        return Err(
            hmir_error(span, &typecheck::TYPE_REQUIREMENT, requirement).with_note(note, None),
        );
    }
    let init = AggregateOp::Init { ty, fields: fields.to_vec() };
    emit::intrinsics::aggregate(context, &init, ty, span)
}

fn structure(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    ty: HMIRTypeID,
    declared: &[HMIRFieldDef<HMIRTypeID>],
    fields: &[(Option<CHLIdent>, HMIRExprID)],
) -> EvalResult<Evaluation<HMIRValue>> {
    let mut values = Vec::with_capacity(fields.len());
    let mut next = 0;
    for (name, value) in fields {
        let index = match name {
            Some(name) => match declared.iter().position(|field| field.name() == Some(name)) {
                Some(index) => index,
                None => {
                    let member = (types::name(context.env(), ty), name.to_string());
                    return Err(hmir_error(span, &typecheck::UNKNOWN_MEMBER, member).into());
                }
            },
            None => next,
        };
        let Some(field) = declared.get(index) else {
            let limit = ("aggregate".into(), Some(declared.len()));
            return Err(hmir_error(span, &typecheck::INITIALIZER_LIMIT, limit).into());
        };
        if context.env().is_unbounded_array(*field.ty()) {
            let name = field.name().map(CHLIdent::to_string).unwrap_or_default();
            let subject = (name, "cannot be initialized".into());
            return Err(hmir_error(span, &typecheck::FLEXIBLE_ARRAY_MEMBER, subject).into());
        }
        next = index + 1;
        let member = *field.ty();
        let value = field_value(context, body, *value, member).map_err(|exit| match exit {
            EvalExit::Diagnostic(error) => {
                types::diagnostics::name_field_mismatch(context.env(), ty, member, index, error).into()
            }
            exit => exit,
        })?;
        values.push((index, value.ready()?));
    }
    Ok(Evaluation::Ready(initialize(context, ty, &values, span)?))
}

fn array(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    ty: HMIRTypeID,
    element: HMIRTypeID,
    length: Option<u64>,
    fields: &[(Option<CHLIdent>, HMIRExprID)],
) -> EvalResult<Evaluation<HMIRValue>> {
    if let Some(length) = length
        && fields.len() as u64 > length
    {
        let limit = ("array".into(), usize::try_from(length).ok());
        return Err(hmir_error(span, &typecheck::INITIALIZER_LIMIT, limit).into());
    }

    let mut values = Vec::with_capacity(fields.len());
    for (index, (name, value)) in fields.iter().enumerate() {
        if let Some(name) = name {
            let member = (types::name(context.env(), ty), name.to_string());
            return Err(hmir_error(span, &typecheck::UNKNOWN_MEMBER, member).into());
        }
        let value_span = body.expr(*value).span();
        let value = eval_expected(context, body, *value, Some(element))?.complete(
            context,
            body,
            Some(element),
        )?;
        if fields.len() == 1
            && matches!(context.env().resolve_kind(element), HMIRTypeKind::Int(int) if int.width() == HMIRIntWidth::I8)
            && matches!(context.env().resolve_kind(context.env().pointer_inner(value.ty()).unwrap_or_else(|| context.env().referent(value.ty()))), HMIRTypeKind::Str(_))
        {
            return Ok(Evaluation::Ready(coerce::implicit::standard(context, value, ty, span)?));
        }
        values.push((index, coerce::implicit::standard(context, value, element, value_span)?));
    }
    let ty = match length {
        Some(_) => ty,
        None => types::array(context.env_mut(), ty, fields.len() as u64, span),
    };
    Ok(Evaluation::Ready(initialize(context, ty, &values, span)?))
}

fn tagged(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    ty: HMIRTypeID,
    fields: &[(Option<CHLIdent>, HMIRExprID)],
) -> EvalResult<Evaluation<HMIRValue>> {
    let [(Some(name), value)] = fields else {
        let subject = types::name(context.env(), ty);
        return Err(hmir_error(span, &typecheck::LIST_INITIALIZATION, subject).into());
    };
    let Some(found) = variant::lookup(context.env(), ty, name) else {
        let member = (types::name(context.env(), ty), name.to_string());
        return Err(hmir_error(span, &typecheck::UNKNOWN_MEMBER, member).into());
    };
    let payload = (field_value(context, body, *value, found.payload))?.ready()?;
    Ok(Evaluation::Ready(variant::construct(context, ty, found.index, Some(payload), span)?))
}

fn scalar(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    ty: HMIRTypeID,
    fields: &[(Option<CHLIdent>, HMIRExprID)],
) -> EvalResult<Evaluation<HMIRValue>> {
    match fields {
        [(None, value)] => field_value(context, body, *value, ty),
        [(Some(name), _)] => {
            let member = (types::name(context.env(), ty), name.to_string());
            Err(hmir_error(span, &typecheck::UNKNOWN_MEMBER, member).into())
        }
        _ => Err(hmir_error(span, &typecheck::LIST_INITIALIZATION, types::name(context.env(), ty)).into()),
    }
}

fn field_value(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    value: HMIRExprID,
    ty: HMIRTypeID,
) -> EvalResult<Evaluation<HMIRValue>> {
    let span = body.expr(value).span();
    let value = eval_expected(context, body, value, Some(ty))?.complete(context, body, Some(ty))?;
    Ok(Evaluation::Ready(coerce::implicit::standard(context, value, ty, span)?))
}
