mod construct;
pub(crate) mod diagnostics;
mod flexible;
mod layout;
mod names;
mod properties;

pub(crate) mod alias;
pub(crate) mod qualify;
pub(crate) mod query;

pub(crate) use construct::{
    aggregate, construct_type, define_aggregate, hole_bounded, undefined_array,
};

pub use names::{conversion_names, generated_name, name};

pub(crate) use layout::verify_symbolic_layout;
pub(crate) use properties::{comptime_only, contextual, opaque_slot, require_runtime, runtime_function};

use chl_hmir::{
    HMIRBodyContext, HMIRFnSignature, HMIRFunction, HMIRFunctionStage,
    expr::{HMIRExprID, HMIRExprKind},
    ty::{
        HMIRExprTypeKind, HMIRType, HMIRTypeID, HMIRTypeKind, HMIRUndefined, PointerKind,
        aggregate::{HMIRBitfield, HMIRTypeSemantics},
        context::HMIRTypeContext,
        intrinsic::{HMIRFloatType, HMIRIntType, HMIRIntWidth},
    },
    unit::function::HMIRFnParam,
};
use chl_log::{CHLResult, catalogue::typecheck};
use chl_tokens::TokenRange;

use crate::{
    env::{HMIREnvironment, function::LocalLoweringContext},
    eval::{
        EvalResult, eval_type,
        flow::{self, Evaluation},
        staged,
    },
    log::hmir_error,
    value::immediate::HMIRImmValue,
};

// A slot naming a parameter is only fixed by the arguments of a call, so the shape leaves it dependent
pub(crate) fn eval_signature(
    context: &mut LocalLoweringContext,
    function: &HMIRFunction,
) -> EvalResult<Evaluation<HMIRFnSignature<HMIRTypeID>>> {
    let (body, signature) = (function.body(), function.signature());
    let slot = |context: &mut LocalLoweringContext, expr: HMIRExprID| {
        if body.is_polymorphic_type(expr) {
            return Ok(realize(context.env_mut(), HMIRTypeKind::ContextualType, body.expr(expr).span()));
        }
        let references = staged::references(body, expr);
        match function
            .params()
            .iter()
            .any(|param| references.contains(param))
        {
            true => Ok(realize(
                context.env_mut(),
                HMIRTypeKind::Dependent,
                body.expr(expr).span(),
            )),
            false => flow::top(eval_type(context, body, expr).and_then(|ty| ty.description())),
        }
    };
    let params: Vec<_> = signature
        .params()
        .iter()
        .enumerate()
        .map(|(index, param)| {
            let ty = if function.prototype().params()[index].inferred() {
                realize(
                    context.env_mut(),
                    HMIRTypeKind::Dependent,
                    body.expr(*param.ty()).span(),
                )
            } else {
                slot(context, *param.ty())?
            };
            let comptime = signature.is_comptime_param(index);
            let ty = parameter(context, ty, comptime, body.expr(*param.ty()).span())?;
            Ok(HMIRFnParam::new(param.comptime(), ty))
        })
        .collect::<CHLResult<_>>()?;
    let return_type = slot(context, *signature.return_type())?;
    check_signature(context.env(), body, signature, &params, return_type)?;
    Ok(Evaluation::Ready(HMIRFnSignature::new(
        signature.stage(),
        params,
        return_type,
        signature.is_variadic(),
        signature.contract().clone(),
    )))
}

pub(crate) fn adjust_signature(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    source: &HMIRFnSignature<HMIRExprID>,
    evaluated: &HMIRFnSignature<HMIRTypeID>,
) -> CHLResult<HMIRFnSignature<HMIRTypeID>> {
    let params: Vec<_> = source
        .params()
        .iter()
        .zip(evaluated.params())
        .enumerate()
        .map(|(index, (source, param))| {
            let span = body.expr(*source.ty()).span();
            let comptime = evaluated.is_comptime_param(index);
            let ty = parameter(context, *param.ty(), comptime, span)?;
            Ok(HMIRFnParam::new(param.comptime(), ty))
        })
        .collect::<CHLResult<_>>()?;

    check_signature(context.env(), body, source, &params, *evaluated.return_type())?;
    Ok(HMIRFnSignature::new(
        evaluated.stage(),
        params,
        *evaluated.return_type(),
        evaluated.is_variadic(),
        evaluated.contract().clone(),
    ))
}

// 'signature' without the parameters that 'bound' holds of, by index
pub(crate) fn residual(
    signature: &HMIRFnSignature<HMIRTypeID>,
    bound: impl Fn(usize) -> bool,
) -> HMIRFnSignature<HMIRTypeID> {
    let params = signature
        .params()
        .iter()
        .enumerate()
        .filter(|(index, _)| !bound(*index))
        .map(|(_, param)| param.clone())
        .collect();
    HMIRFnSignature::new(
        signature.stage(),
        params,
        *signature.return_type(),
        signature.is_variadic(),
        signature.contract().clone(),
    )
}

pub(crate) fn check_signature(
    env: &HMIREnvironment,
    body: &HMIRBodyContext,
    source: &HMIRFnSignature<HMIRExprID>,
    params: &[HMIRFnParam<HMIRTypeID>],
    result: HMIRTypeID,
) -> CHLResult<()> {
    let runtime = source.stage() == HMIRFunctionStage::Runtime;
    let generator = matches!(env.resolve_kind(result), HMIRTypeKind::Type)
        || body.is_polymorphic_type(*source.return_type());
    for (param, declared) in params.iter().zip(source.params()) {
        if !generator && !(runtime && param.comptime()) {
            continue;
        }
        if body.is_polymorphic_type(*declared.ty())
            && (body.is_polymorphic_type(*source.return_type()) || !generator)
        {
            continue;
        }
        let expr = body.expr(*declared.ty());
        let ty = *param.ty();
        let dependent = matches!(env.resolve_kind(ty), HMIRTypeKind::Dependent);
        let contextual = if dependent {
            matches!(expr.kind(), HMIRExprKind::Type(ty) if matches!(ty.kind(), HMIRExprTypeKind::Staged(_, false)))
        } else {
            contextual(env, ty)
        };
        if !contextual {
            continue;
        }
        let destination = if runtime {
            "a runtime function's comptime parameters"
        } else {
            "a function returning 'type'"
        };
        let parameter = if body.is_polymorphic_type(*declared.ty()) {
            "a '?type' parameter".into()
        } else if dependent {
            "a contextual staged parameter".into()
        } else {
            format!("contextual parameter of type '{}'", name(env, ty))
        };
        let hint = if runtime {
            "runtime specialization requires independent arguments"
        } else {
            "return '!type' to accept contextual arguments"
        };
        return Err(hmir_error(
            expr.span(),
            &typecheck::INVALID_CONTEXT,
            (parameter, destination.into()),
        )
        .with_note(hint, None));
    }
    Ok(())
}

pub(crate) fn parameter(
    context: &mut LocalLoweringContext,
    ty: HMIRTypeID,
    comptime: bool,
    span: &TokenRange,
) -> CHLResult<HMIRTypeID> {
    let pointee = match context.env().resolve_kind(ty) {
        HMIRTypeKind::Type | HMIRTypeKind::ContextualType if !comptime => {
            let kind = (
                "a 'type' parameter".into(),
                "a function signature unless explicitly marked 'comptime'".into(),
            );
            return Err(hmir_error(span, &typecheck::INVALID_CONTEXT, kind));
        }
        HMIRTypeKind::Array { .. } | HMIRTypeKind::Undefined(HMIRUndefined::Array { .. })
            if !comptime_only(context.env(), ty) =>
        {
            element(context, ty, span).unwrap()
        }
        HMIRTypeKind::Function { decays: false, .. }
            if !comptime && runtime_function(context.env(), ty) =>
        {
            let requirement = (
                "a function parameter".into(),
                "an explicit 'fn*' or 'fn&'".into(),
                Some(name(context.env(), ty)),
            );
            return Err(hmir_error(span, &typecheck::TYPE_REQUIREMENT, requirement));
        }
        HMIRTypeKind::Function { .. } if !comptime && runtime_function(context.env(), ty) => ty,
        _ => return Ok(ty),
    };

    Ok(pointer(
        context.env_mut(),
        pointee,
        PointerKind::Standard,
        span,
    ))
}

pub(crate) fn element(
    context: &mut LocalLoweringContext,
    array: HMIRTypeID,
    span: &TokenRange,
) -> Option<HMIRTypeID> {
    let element = match context.env().resolve_kind(array) {
        HMIRTypeKind::Str(_) => int(context.env_mut(), HMIRIntWidth::I8, false, span),
        _ => context.env().array_inner(array)?,
    };
    let semantics = context.env().semantics(array);
    let qualifiers = HMIRTypeSemantics {
        constant: semantics.constant,
        volatile: semantics.volatile,
        ..Default::default()
    };
    Some(qualify::specify(context, element, qualifiers, span))
}

pub(crate) fn realize(
    env: &mut HMIREnvironment,
    kind: HMIRTypeKind,
    span: &TokenRange,
) -> HMIRTypeID {
    env.resolver_mut().realize_type(HMIRType::new(
        kind,
        HMIRTypeSemantics::default(),
        span.clone(),
        None,
    ))
}

pub(crate) fn int(
    env: &mut HMIREnvironment,
    width: HMIRIntWidth,
    signed: bool,
    span: &TokenRange,
) -> HMIRTypeID {
    realize(
        env,
        HMIRTypeKind::Int(HMIRIntType::new(width, signed)),
        span,
    )
}

pub(crate) fn unit(_: &mut HMIREnvironment) -> HMIRTypeID {
    HMIRTypeID::new(0)
}

pub(crate) fn int_type(env: &HMIREnvironment, ty: HMIRTypeID) -> HMIRIntType {
    match env.resolve_kind(ty) {
        HMIRTypeKind::Int(int) => *int,
        _ => unreachable!("'{}' is not an integer type", name(env, ty)),
    }
}

pub(crate) fn float_type(env: &HMIREnvironment, ty: HMIRTypeID) -> HMIRFloatType {
    match env.resolve_kind(ty) {
        HMIRTypeKind::Float(float) => *float,
        _ => unreachable!("'{}' is not a floating type", name(env, ty)),
    }
}

pub(crate) fn universe(env: &mut HMIREnvironment, ty: HMIRTypeID, span: &TokenRange) -> HMIRTypeID {
    let kind = if contextual(env, ty) {
        HMIRTypeKind::ContextualType
    } else {
        HMIRTypeKind::Type
    };
    realize(env, kind, span)
}

pub(crate) fn pointer(
    env: &mut HMIREnvironment,
    inner: HMIRTypeID,
    kind: PointerKind,
    span: &TokenRange,
) -> HMIRTypeID {
    realize(env, HMIRTypeKind::PointerTo { inner, kind }, span)
}

pub(crate) fn raw_pointer(
    env: &mut HMIREnvironment,
    ty: HMIRTypeID,
    span: &TokenRange,
) -> HMIRTypeID {
    let HMIRTypeKind::PointerTo { inner, kind } = *env.resolve_kind(ty) else {
        unreachable!("raw pointer conversion requires a pointer");
    };
    match kind {
        PointerKind::Standard => ty,
        _ => pointer(env, inner, PointerKind::Standard, span),
    }
}

pub(crate) fn reference(
    env: &mut HMIREnvironment,
    inner: HMIRTypeID,
    bitfield: Option<HMIRBitfield>,
    span: &TokenRange,
) -> HMIRTypeID {
    realize(env, HMIRTypeKind::ReferenceTo { inner, bitfield }, span)
}

// The type of a function value: a reference to the function, which only a pointer conversion takes the address of
pub(crate) fn callable(
    env: &mut HMIREnvironment,
    signature: HMIRFnSignature<HMIRTypeID>,
    span: &TokenRange,
) -> HMIRTypeID {
    let function = realize(env, HMIRTypeKind::Function { signature, decays: true }, span);
    reference(env, function, None, span)
}

pub(crate) fn array(
    env: &mut HMIREnvironment,
    ty: HMIRTypeID,
    length: u64,
    span: &TokenRange,
) -> HMIRTypeID {
    let HMIRTypeKind::Undefined(HMIRUndefined::Array { element }) = *env.resolve_kind(ty) else {
        unreachable!("only an undefined array has its length completed")
    };
    let kind = HMIRTypeKind::Array { element, length };
    let semantics = env.semantics(ty);
    env.resolver_mut()
        .realize_type(HMIRType::new(kind, semantics, span.clone(), None))
}

pub(crate) fn storage(env: &mut HMIREnvironment, ty: HMIRTypeID, span: &TokenRange) -> HMIRTypeID {
    match *env.resolve_kind(ty) {
        HMIRTypeKind::Str(Some(length)) => {
            let element = int(env, HMIRIntWidth::I8, false, span);
            realize(env, HMIRTypeKind::Array { element, length }, span)
        }
        _ => ty,
    }
}

pub(crate) fn owned_semantics(env: &HMIREnvironment, ty: HMIRTypeID) -> HMIRTypeSemantics {
    match env.resolve_kind(ty) {
        HMIRTypeKind::Array { element, .. }
        | HMIRTypeKind::Undefined(HMIRUndefined::Array { element }) => {
            owned_semantics(env, *element)
        }
        HMIRTypeKind::Struct { .. }
        | HMIRTypeKind::Union { .. }
        | HMIRTypeKind::TaggedUnion { .. } => env.semantics(ty),
        _ => HMIRTypeSemantics::default(),
    }
}

pub(crate) fn is_aggregate(env: &HMIREnvironment, ty: HMIRTypeID) -> bool {
    matches!(
        env.resolve_kind(ty),
        HMIRTypeKind::Array { .. }
            | HMIRTypeKind::Str(Some(_))
            | HMIRTypeKind::Struct { .. }
            | HMIRTypeKind::Union { .. }
            | HMIRTypeKind::TaggedUnion { .. }
    )
}

pub(crate) fn member(env: &HMIREnvironment, ty: HMIRTypeID, index: usize) -> HMIRTypeID {
    match env.resolve_kind(ty) {
        HMIRTypeKind::Array { element, .. } => *element,
        HMIRTypeKind::Struct { fields }
        | HMIRTypeKind::Union { fields }
        | HMIRTypeKind::TaggedUnion { fields } => *fields[index].ty(),
        _ => unreachable!("only an aggregate has members"),
    }
}

pub(crate) fn zero(env: &HMIREnvironment, ty: HMIRTypeID) -> Option<HMIRImmValue> {
    if env.is_nocopy(ty) {
        return None;
    }
    Some(match env.resolve_kind(ty) {
        HMIRTypeKind::Int(_)
        | HMIRTypeKind::PointerTo {
            kind: PointerKind::Standard,
            ..
        } => HMIRImmValue::Int(0),
        HMIRTypeKind::Float(_) => HMIRImmValue::Float(0.0.into()),
        HMIRTypeKind::Void => HMIRImmValue::Unit,
        HMIRTypeKind::Array { length: 0, .. } => HMIRImmValue::Aggregate { fields: Vec::new() },
        HMIRTypeKind::Array { element, length } => HMIRImmValue::Aggregate {
            fields: vec![zero(env, *element)?; *length as usize],
        },
        HMIRTypeKind::Struct { fields } => HMIRImmValue::Aggregate {
            fields: fields
                .iter()
                .map(|field| zero(env, *field.ty()))
                .collect::<Option<_>>()?,
        },
        HMIRTypeKind::Union { fields } | HMIRTypeKind::TaggedUnion { fields } => HMIRImmValue::Union {
            variant: 0,
            payload: Box::new(zero(env, *fields.first()?.ty())?),
        },
        _ => return None,
    })
}

pub(crate) fn is_zero_initializable(env: &HMIREnvironment, ty: HMIRTypeID) -> bool {
    if env.is_nocopy(ty) {
        return false;
    }
    match env.resolve_kind(ty) {
        HMIRTypeKind::Int(_) | HMIRTypeKind::Float(_) | HMIRTypeKind::Void => true,
        HMIRTypeKind::PointerTo { kind, .. } => *kind == PointerKind::Standard,
        HMIRTypeKind::Array { element, length } => {
            *length == 0 || is_zero_initializable(env, *element)
        }
        HMIRTypeKind::Undefined(HMIRUndefined::Array { .. }) => true,
        HMIRTypeKind::Struct { fields } => fields
            .iter()
            .all(|field| is_zero_initializable(env, *field.ty())),
        HMIRTypeKind::Union { fields } | HMIRTypeKind::TaggedUnion { fields } => fields
            .first()
            .is_some_and(|field| is_zero_initializable(env, *field.ty())),
        _ => false,
    }
}

pub(crate) fn contains_nonnull_pointer(env: &HMIREnvironment, ty: HMIRTypeID) -> bool {
    let contains = |ty| contains_nonnull_pointer(env, ty);
    match env.resolve_kind(ty) {
        HMIRTypeKind::PointerTo { kind, .. } => *kind != PointerKind::Standard,
        HMIRTypeKind::Array { element, length } => *length != 0 && contains(*element),
        HMIRTypeKind::Struct { fields }
        | HMIRTypeKind::Union { fields }
        | HMIRTypeKind::TaggedUnion { fields } => fields
            .iter()
            .any(|field| contains(*field.ty())),
        _ => false,
    }
}

pub(crate) fn is_complete(env: &HMIREnvironment, ty: HMIRTypeID) -> bool {
    match env.resolve_kind(ty) {
        HMIRTypeKind::Array { element, .. } => is_complete(env, *element),
        HMIRTypeKind::Undefined(_) | HMIRTypeKind::Unreachable => false,
        _ => true,
    }
}

// Types are interned, so two are one type when they qualify one underlying type alike; constness is only
// compared when 'qualified'
pub(crate) fn alike(env: &HMIREnvironment, a: HMIRTypeID, b: HMIRTypeID, qualified: bool) -> bool {
    let (mut left, mut right) = (env.semantics(a), env.semantics(b));
    if !qualified {
        left.constant = false;
        right.constant = false;
    }
    left == right && env.resolver().base_identity(a) == env.resolver().base_identity(b)
}

// Declarations of one function agree apart from the qualifiers of their parameters and result
pub(crate) fn signatures_alike(
    env: &HMIREnvironment,
    a: &HMIRFnSignature<HMIRTypeID>,
    b: &HMIRFnSignature<HMIRTypeID>,
) -> bool {
    signatures_match(a, b, |left, right| alike(env, left, right, false))
}

pub(crate) fn signatures_match(
    a: &HMIRFnSignature<HMIRTypeID>,
    b: &HMIRFnSignature<HMIRTypeID>,
    alike: impl Fn(HMIRTypeID, HMIRTypeID) -> bool,
) -> bool {
    a.stage() == b.stage()
        && a.contract().is_safe() == b.contract().is_safe()
        && a.is_variadic() == b.is_variadic()
        && a.params().len() == b.params().len()
        && a.params()
            .iter()
            .zip(b.params())
            .all(|(a, b)| a.comptime() == b.comptime() && alike(*a.ty(), *b.ty()))
        && alike(*a.return_type(), *b.return_type())
}

pub(crate) fn bitfield(env: &HMIREnvironment, reference: HMIRTypeID) -> Option<HMIRBitfield> {
    match env.resolve_kind(reference) {
        HMIRTypeKind::ReferenceTo { bitfield, .. } => *bitfield,
        _ => None,
    }
}

pub(crate) fn require_nonreference(
    env: &HMIREnvironment,
    ty: HMIRTypeID,
    context: &str,
    span: &TokenRange,
) -> CHLResult<()> {
    if env.is_reference(ty) {
        let kind = (format!("a reference of type '{}'", name(env, ty)), context.into());
        return Err(hmir_error(span, &typecheck::INVALID_CONTEXT, kind));
    }
    Ok(())
}

pub(crate) fn validate(env: &HMIREnvironment, ty: &HMIRType) -> CHLResult<()> {
    flexible::validate(env, ty)?;
    let fields = match ty.kind() {
        HMIRTypeKind::Struct { fields }
        | HMIRTypeKind::Union { fields }
        | HMIRTypeKind::TaggedUnion { fields } => fields,
        HMIRTypeKind::PointerTo { inner, .. }
            if matches!(env.resolve_kind(*inner), HMIRTypeKind::Unreachable) =>
        {
            let requirement = ("pointer target".into(), "a reachable type".into(), None);
            return Err(hmir_error(
                ty.decl_span(),
                &typecheck::TYPE_REQUIREMENT,
                requirement,
            ));
        }
        _ => return Ok(()),
    };
    let semantics = ty.semantics();
    for field in fields {
        let owned = owned_semantics(env, *field.ty());
        let required = if owned.move_semantics.is_nodrop() && !semantics.move_semantics.is_nodrop()
        {
            "@nodrop"
        } else if owned.move_semantics.is_nocopy() && !semantics.move_semantics.is_nocopy() {
            "@nocopy"
        } else if owned.unsafe_move && !semantics.unsafe_move {
            "@unsafe_move"
        } else {
            continue;
        };
        let name = field
            .name()
            .map(|name| name.as_str())
            .unwrap_or("<anonymous>");
        let trait_ = (name.into(), required.into(), required.into());
        return Err(hmir_error(ty.decl_span(), &typecheck::FIELD_TRAIT, trait_));
    }
    Ok(())
}
