mod construct;
mod contextuality;
pub(crate) mod diagnostics;
mod flexible;
mod layout;
mod names;
mod properties;

pub(crate) mod alias;
pub(crate) mod qualify;
pub(crate) mod query;

pub(crate) use construct::{
    aggregate, construct_type, define_aggregate, hole_bounded, reserve_nominal, strong,
    undefined_array,
};

pub(crate) use contextuality::{accepts_callback, infer, instantiate, polymorphic};
pub use names::{conversion_names, generated_name, name};

pub(crate) use layout::{access_alignment, eval_layout, verify_symbolic_layout};
pub(crate) use properties::{
    comptime_only, contextual, contextuality, opaque_slot, require_runtime, runtime_function,
};

use chl_hmir::{
    HMIRBodyContext, HMIRFnSignature, HMIRFunction, HMIRFunctionStage,
    expr::HMIRExprID,
    ty::{
        Contextuality, HMIRNominal, HMIRType, HMIRTypeID, HMIRTypeKind, HMIRUndefined, PointerKind,
        aggregate::{HMIRBitfield, HMIRTypeQualifiers, HMIRTypeTraits},
        context::HMIRTypeContext,
        intrinsic::{HMIRFloatType, HMIRIntType, HMIRIntWidth},
    },
    unit::function::HMIRFnParam,
};
use chl_log::{CHLResult, catalogue::typecheck};
use chl_tokens::TokenRange;
use chl_util::identifier::CHLIdent;

use crate::{
    env::{HMIREnvironment, function::LocalLoweringContext},
    eval::{
        EvalResult, eval_annotation,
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
            false => {
                flow::top(eval_annotation(context, body, expr).and_then(|ty| ty.description()))
            }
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
    let return_type = check_signature(context.env_mut(), body, signature, &params, return_type)?;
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

    let result = check_signature(
        context.env_mut(),
        body,
        source,
        &params,
        *evaluated.return_type(),
    )?;
    Ok(HMIRFnSignature::new(
        evaluated.stage(),
        params,
        result,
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
    env: &mut HMIREnvironment,
    body: &HMIRBodyContext,
    source: &HMIRFnSignature<HMIRExprID>,
    params: &[HMIRFnParam<HMIRTypeID>],
    result: HMIRTypeID,
) -> CHLResult<HMIRTypeID> {
    if source.stage() != HMIRFunctionStage::Runtime {
        if source
            .params()
            .iter()
            .any(|param| body.is_polymorphic_type(*param.ty()))
        {
            return Ok(result);
        }
        return instantiate(
            env,
            result,
            Contextuality::Independent,
            body.expr(*source.return_type()).span(),
        );
    }
    for (param, declared) in params.iter().zip(source.params()) {
        if !param.comptime() {
            continue;
        }
        let expr = body.expr(*declared.ty());
        let ty = *param.ty();
        let mode = contextuality(env, ty);
        if mode == Contextuality::Independent
            || mode == Contextuality::Polymorphic
                && matches!(
                    env.resolve_kind(ty),
                    HMIRTypeKind::Type(_) | HMIRTypeKind::Staged(..)
                )
        {
            continue;
        }
        let parameter = format!("contextual parameter of type '{}'", name(env, ty));
        return Err(hmir_error(
            expr.span(),
            &typecheck::INVALID_CONTEXT,
            (parameter, "a runtime function's comptime parameters".into()),
        )
        .with_note(
            "runtime specialization requires independent arguments",
            None,
        ));
    }
    Ok(result)
}

pub(crate) fn parameter(
    context: &mut LocalLoweringContext,
    ty: HMIRTypeID,
    comptime: bool,
    span: &TokenRange,
) -> CHLResult<HMIRTypeID> {
    let pointee = match context.env().resolve_kind(ty) {
        HMIRTypeKind::Type(_) if !comptime => {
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
    let qualifiers = context.env().qualifiers(array);
    let qualifiers = HMIRTypeQualifiers {
        constant: qualifiers.constant,
        volatile: qualifiers.volatile,
        restrict: false,
    };
    Some(qualify::specify(context, element, qualifiers, span))
}

pub(crate) fn identity(env: &HMIREnvironment, id: HMIRTypeID) -> HMIRTypeID {
    env.resolver().types.identity(id)
}

pub(crate) fn base_identity(env: &HMIREnvironment, id: HMIRTypeID) -> HMIRTypeID {
    env.underlying(identity(env, id))
}

pub(crate) fn view(env: &HMIREnvironment, mut id: HMIRTypeID) -> HMIRTypeID {
    while let HMIRTypeKind::Nominal(nominal) = *env.resolve_type_id(id).kind()
        && !nominal.is_strong()
        && !env.resolver().generated.origins.contains_key(&id)
    {
        id = *nominal.inner();
    }
    id
}

pub(crate) fn symbol_name<'a>(env: &'a HMIREnvironment, id: HMIRTypeID) -> Option<&'a CHLIdent> {
    env.resolver()
        .lowered
        .symbol_names
        .get(&base_identity(env, id))
}

pub(crate) fn name_type(env: &mut HMIREnvironment, id: HMIRTypeID, name: CHLIdent) {
    let base = base_identity(env, id);
    env.resolver_mut().lowered.symbol_names.insert(base, name);
}

pub(crate) fn realize_type(env: &mut HMIREnvironment, ty: HMIRType) -> HMIRTypeID {
    let qualifiers = ty.qualifiers();
    let traits = *ty.traits();
    if let HMIRTypeKind::Nominal(nominal) = *ty.kind()
        && !nominal.is_strong()
    {
        let inner = *nominal.inner();
        let own_alignment = match nominal {
            HMIRNominal::Aligned { alignment, .. } => Some(alignment),
            _ => None,
        };
        let qualifiers = qualifiers.apply(env.qualifiers(inner));
        let alignment = match (own_alignment, env.alignment(inner)) {
            (Some(a), Some(b)) => Some(a.max(b)),
            (a, b) => a.or(b),
        };
        let traits = traits.apply(env.traits(inner));
        let view = view(env, inner);
        return qualify::apply(env, view, qualifiers, alignment, traits, ty.decl_span());
    }
    let aggregate = matches!(
        ty.kind(),
        HMIRTypeKind::Struct { .. }
            | HMIRTypeKind::Union { .. }
            | HMIRTypeKind::TaggedUnion { .. }
            | HMIRTypeKind::Undefined(HMIRUndefined::Forward(_))
    );
    let own_traits = match aggregate {
        true => traits,
        false => HMIRTypeTraits::default(),
    };
    let own_qualifiers = HMIRTypeQualifiers::default();
    let span = ty.decl_span().clone();
    let base = env.resolver_mut().types.intern(HMIRType::new(
        ty.kind().clone(),
        own_qualifiers,
        own_traits,
        span.clone(),
        ty.debug_name().filter(|_| !aggregate).map(str::to_owned),
    ));
    qualify::apply(env, base, qualifiers, None, traits, &span)
}

pub(crate) fn realize(
    env: &mut HMIREnvironment,
    kind: HMIRTypeKind,
    span: &TokenRange,
) -> HMIRTypeID {
    realize_type(
        env,
        HMIRType::new(
            kind,
            HMIRTypeQualifiers::default(),
            HMIRTypeTraits::default(),
            span.clone(),
            None,
        ),
    )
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
    realize(env, HMIRTypeKind::Type(contextuality(env, ty)), span)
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
    realize(
        env,
        HMIRTypeKind::ReferenceTo {
            inner,
            bitfield,
            unaligned: false,
        },
        span,
    )
}

pub(crate) fn is_unaligned(env: &HMIREnvironment, reference: HMIRTypeID) -> bool {
    matches!(
        env.resolve_kind(reference),
        HMIRTypeKind::ReferenceTo { unaligned: true, .. }
    )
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
    let qualifiers = env.qualifiers(ty);
    let alignment = env.alignment(ty);
    let traits = env.traits(ty);
    let base = realize(env, kind, span);
    qualify::apply(env, base, qualifiers, alignment, traits, span)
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

pub(crate) fn owned_traits(env: &HMIREnvironment, ty: HMIRTypeID) -> HMIRTypeTraits {
    match env.resolve_kind(ty) {
        HMIRTypeKind::Array { element, .. }
        | HMIRTypeKind::Undefined(HMIRUndefined::Array { element }) => owned_traits(env, *element),
        HMIRTypeKind::Struct { .. }
        | HMIRTypeKind::Union { .. }
        | HMIRTypeKind::TaggedUnion { .. } => env.traits(ty),
        _ => HMIRTypeTraits {
            comptime: comptime_only(env, ty),
            ..Default::default()
        },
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
        HMIRTypeKind::Struct { fields, .. }
        | HMIRTypeKind::Union { fields, .. }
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
        HMIRTypeKind::Struct { fields, .. } => HMIRImmValue::Aggregate {
            fields: fields
                .iter()
                .map(|field| zero(env, *field.ty()))
                .collect::<Option<_>>()?,
        },
        HMIRTypeKind::Union { fields, .. } | HMIRTypeKind::TaggedUnion { fields } => HMIRImmValue::Union {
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
        HMIRTypeKind::Struct { fields, .. } => fields
            .iter()
            .all(|field| is_zero_initializable(env, *field.ty())),
        HMIRTypeKind::Union { fields, .. } | HMIRTypeKind::TaggedUnion { fields } => fields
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
        HMIRTypeKind::Struct { fields, .. }
        | HMIRTypeKind::Union { fields, .. }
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
    let (mut left_q, mut right_q) = (env.qualifiers(a), env.qualifiers(b));
    let (mut left_a, mut right_a) = (env.alignment(a), env.alignment(b));
    if !qualified {
        left_q.constant = false;
        right_q.constant = false;
        left_q.restrict = false;
        right_q.restrict = false;
        left_a = None;
        right_a = None;
    }
    left_q == right_q
        && left_a == right_a
        && env.traits(a) == env.traits(b)
        && base_identity(env, a) == base_identity(env, b)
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
        HMIRTypeKind::Struct { fields, .. }
        | HMIRTypeKind::Union { fields, .. }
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
    let traits = ty.traits();
    for field in fields {
        if field.bit_width().is_some() && env.alignment(*field.ty()).is_some() {
            return Err(hmir_error(
                ty.decl_span(),
                &typecheck::BITFIELD_ALIGNMENT,
                (),
            ));
        }
        let owned = owned_traits(env, *field.ty());
        let required = if owned.move_semantics.is_nodrop() && !traits.move_semantics.is_nodrop() {
            "@nodrop"
        } else if owned.move_semantics.is_nocopy() && !traits.move_semantics.is_nocopy() {
            "@nocopy"
        } else if owned.unsafe_move && !traits.unsafe_move {
            "@unsafe_move"
        } else if owned.comptime && !traits.comptime {
            "@comptime"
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
