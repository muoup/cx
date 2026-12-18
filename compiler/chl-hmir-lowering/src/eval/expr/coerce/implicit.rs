use chl_hmir::{
    HMIRFnSignature, HMIRFunctionStage,
    ty::{
        HMIRTypeID, HMIRTypeKind, HMIRUndefined, PointerKind, context::HMIRTypeContext,
        intrinsic::HMIRIntWidth,
    },
    unit::function::HMIRFnParam,
};
use chl_log::{CHLResult, catalogue::typecheck};
use chl_tokens::TokenRange;

use super::{Coercion, compatible, is_char, pointer_pointees, promotion, qualified, truth};
use crate::{
    emit,
    env::{HMIREnvironment, function::LocalLoweringContext},
    eval::{
        call::dependent,
        coerce::{self, applied},
        comptime, flow, place, staged,
        types::{self, signatures_alike},
    },
    log::hmir_error,
    value::{self, HMIRApplication, HMIRValue, HMIRValueKind, immediate::HMIRImmValue},
};

pub(crate) fn standard(
    context: &mut LocalLoweringContext,
    value: HMIRValue,
    target: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let source = value.ty();
    let coercion = convert(context, value, target, span, false)?;
    applied(context, coercion, source, target, span)
}

pub(super) fn convert(
    context: &mut LocalLoweringContext,
    value: HMIRValue,
    target: HMIRTypeID,
    span: &TokenRange,
    explicit: bool,
) -> CHLResult<Coercion> {
    let env = context.env();
    let source = value.ty();
    let same_identity = env.strong_id(source) == env.strong_id(target);
    if let (
        HMIRTypeKind::Array {
            element: from,
            length,
        },
        HMIRTypeKind::Undefined(HMIRUndefined::Array { element: to }),
    ) = (env.resolve_kind(source), env.resolve_kind(target))
        && same_identity
        && env.same_type(*from, *to)
        && env.traits(source).move_semantics == env.traits(target).move_semantics
    {
        let length = *length;
        let ty = types::array(context.env_mut(), target, length, span);
        return Ok(Coercion::Applied(value.with_ty(ty)));
    }
    let unreachable = |ty| matches!(env.resolve_kind(ty), HMIRTypeKind::Unreachable);
    if same_identity
        && matches!(
            (env.resolve_kind(source), env.resolve_kind(target)),
            (HMIRTypeKind::Type(from), HMIRTypeKind::Type(to)) if from <= to
        )
    {
        return Ok(Coercion::Applied(value.with_ty(target)));
    }
    if let (HMIRTypeKind::Staged(from, a), HMIRTypeKind::Staged(to, b)) =
        (env.resolve_kind(source), env.resolve_kind(target))
        && same_identity
        && a <= b
        && compatible(env, *from, *to)
        && qualified(env, *from, *to)
    {
        return Ok(Coercion::Applied(value.with_ty(target)));
    }
    if same_identity
        && let (
            HMIRTypeKind::Function {
                signature: from, ..
            },
            HMIRTypeKind::Function { signature: to, .. },
        ) = (env.resolve_kind(source), env.resolve_kind(target))
        && types::accepts_callback(env, from, to)
    {
        return Ok(Coercion::Applied(value.with_ty(target)));
    }
    let staged_unreachable = same_identity
        && matches!(
            (env.resolve_kind(source), env.resolve_kind(target)),
            (HMIRTypeKind::Staged(inner, x), HMIRTypeKind::Staged(_, y)) if x <= y && unreachable(*inner)
        );
    if unreachable(source) || staged_unreachable {
        return Ok(Coercion::Applied(value.with_ty(target)));
    }
    if compatible(env, source, target) && qualified(env, source, target) {
        if source != target && env.is_pointer(source) {
            place::check_pointer(context, &value, target, span)?;
        }
        return Ok(Coercion::Applied(value.with_ty(target)));
    }
    match step(context, value, target, span, explicit)? {
        Coercion::Applied(value) => convert(context, value, target, span, explicit),
        unapplied => Ok(unapplied),
    }
}

fn step(
    context: &mut LocalLoweringContext,
    value: HMIRValue,
    target: HMIRTypeID,
    span: &TokenRange,
    explicit: bool,
) -> CHLResult<Coercion> {
    let env = context.env();
    let source = value.ty();
    let source_id = env.strong_id(source);
    let target_id = env.strong_id(target);
    let same_move = env.traits(source).move_semantics == env.traits(target).move_semantics;
    if explicit
        && source_id != target_id
        && types::base_identity(env, env.representation(source))
            == types::base_identity(env, env.representation(target))
        && same_move
        && !env.is_reference(source)
    {
        return Ok(Coercion::Applied(value.with_ty(target)));
    }
    let (from, to) = (
        env.resolve_kind(source).clone(),
        env.resolve_kind(target).clone(),
    );
    let is_wrapper = |ty, kind: &HMIRTypeKind| {
        env.strong_id(ty).is_none()
            && matches!(kind, HMIRTypeKind::ReferenceTo { .. } | HMIRTypeKind::Staged(..))
    };
    if !explicit
        && ((source_id.is_some() && !is_wrapper(target, &to))
            || (target_id.is_some() && !is_wrapper(source, &from)))
    {
        return Ok(Coercion::Unapplied(value));
    }

    match (from, to) {
        (_, HMIRTypeKind::Staged(result, _)) => {
            to_staged(context, value, source, result, target, span, explicit)
        }
        (
            HMIRTypeKind::ReferenceTo {
                inner,
                bitfield,
                unaligned,
            },
            to,
        ) => from_reference(
            context,
            value,
            inner,
            bitfield.is_some(),
            unaligned,
            to,
            target,
            span,
        ),
        (HMIRTypeKind::Staged(..), _) if !staged::is_code(context, target) => {
            match context.is_comptime() {
                true => Ok(Coercion::Applied(flow::top(staged::materialize(
                    context, value, span,
                ))?)),
                false => promotion::step(context, value, false, span),
            }
        }
        (_, HMIRTypeKind::ReferenceTo { inner, .. }) => bind(context, value, inner, target, span),
        (
            HMIRTypeKind::PointerTo {
                inner,
                kind: PointerKind::Ref,
            },
            to @ (HMIRTypeKind::Array { .. }
            | HMIRTypeKind::Undefined(HMIRUndefined::Array { .. })),
        ) => match *env.resolve_kind(inner) {
            HMIRTypeKind::Str(Some(length)) if env.strong_id(inner).is_none() => {
                string(context, value, target, length, &to, span)
            }
            _ => Ok(Coercion::Unapplied(value)),
        },
        (
            HMIRTypeKind::Array { .. } | HMIRTypeKind::Undefined(HMIRUndefined::Array { .. }),
            HMIRTypeKind::PointerTo { .. },
        ) => promotion::step(context, value, true, span),
        (HMIRTypeKind::Function { .. }, HMIRTypeKind::PointerTo { .. }) => {
            promotion::function_pointer(context, value, span)
        }
        (
            HMIRTypeKind::Function { signature: from, .. },
            HMIRTypeKind::Function { signature: to, .. },
        ) if from.stage() == HMIRFunctionStage::Runtime
            && to.stage() == HMIRFunctionStage::Comptime =>
        {
            eta(context, value, &from, &to, target, span)
        }
        (
            HMIRTypeKind::PointerTo {
                inner: from,
                kind: source_kind,
            },
            HMIRTypeKind::PointerTo {
                inner: to,
                kind: target_kind,
            },
        ) if same_move && source_kind >= target_kind => {
            if source_kind == PointerKind::Ref
                && target_kind == PointerKind::Standard
                && env.is_str(from)
                && is_char(env, to)
                && qualified(env, source, target)
                && env.strong_id(from).is_none()
                && env.strong_id(to).is_none()
            {
                return Ok(Coercion::Applied(value.with_ty(target)));
            }
            if pointer_pointees(env, from, to, target_kind) && qualified(env, source, target) {
                place::check_pointer(context, &value, target, span)?;
                return Ok(Coercion::Applied(value.with_ty(target)));
            }
            discard(context, value, target, span)
        }
        (
            HMIRTypeKind::Int(from),
            HMIRTypeKind::PointerTo {
                kind: PointerKind::Standard,
                ..
            },
        ) if same_move
            && from.width() != HMIRIntWidth::I1
            && matches!(value.kind(), HMIRValueKind::Immediate(HMIRImmValue::Int(0))) =>
        {
            Ok(Coercion::Applied(HMIRValue::new(
                target,
                HMIRImmValue::Int(0),
            )))
        }
        (HMIRTypeKind::PointerTo { .. }, HMIRTypeKind::Int(to))
            if same_move && to.width() == HMIRIntWidth::I1 =>
        {
            Ok(truth(context, value, span)?.map(|value| value.with_ty(target)))
        }
        (
            HMIRTypeKind::Int(_) | HMIRTypeKind::Float(_),
            to @ (HMIRTypeKind::Int(_) | HMIRTypeKind::Float(_)),
        ) if same_move => {
            if let HMIRTypeKind::Int(to) = to
                && to.width() == HMIRIntWidth::I1
            {
                return Ok(truth(context, value, span)?.map(|value| value.with_ty(target)));
            }
            let origin = value.origin().cloned();
            let casted = coerce::cast(context, &value, target, span)?;
            let lossless = !explicit
                && value::as_int(&value).is_some()
                && value::as_int(&value) == value::as_int(&casted);
            Ok(Coercion::Applied(if lossless {
                casted.with_origin(origin)
            } else {
                casted
            }))
        }
        _ => Ok(Coercion::Unapplied(value)),
    }
}

fn to_staged(
    context: &mut LocalLoweringContext,
    value: HMIRValue,
    source: HMIRTypeID,
    result: HMIRTypeID,
    target: HMIRTypeID,
    span: &TokenRange,
    explicit: bool,
) -> CHLResult<Coercion> {
    let env = context.env();
    if let Some(inner) = env.reference_inner(source)
        && env.is_reference(inner)
    {
        return promotion::reference_load(context, value, inner, span).map(Coercion::Applied);
    }
    let referent = env.referent(source);
    if env.strong_id(referent).is_none()
        && let HMIRTypeKind::Function { signature: from, .. } = env.resolve_kind(referent)
        && from.stage() == HMIRFunctionStage::Runtime
        && from.params().is_empty()
        && (env.same_type(*from.return_type(), result) || discards(env, *from.return_type(), result))
    {
        let from = from.clone();
        let to = HMIRFnSignature::new(
            HMIRFunctionStage::Comptime,
            Vec::new(),
            target,
            false,
            from.contract().clone(),
        );
        return eta(context, value, &from, &to, target, span);
    }
    if !context.is_runtime() && !staged::is_code(context, source) {
        return lift(context, value, result, target, span, explicit);
    }
    if let Some(inner) = env.reference_inner(source) {
        return load_copyable(context, value, inner, span);
    }
    Ok(Coercion::Unapplied(value))
}

#[allow(clippy::too_many_arguments)]
fn from_reference(
    context: &mut LocalLoweringContext,
    value: HMIRValue,
    inner: HMIRTypeID,
    bitfield: bool,
    unaligned: bool,
    to: HMIRTypeKind,
    target: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<Coercion> {
    let env = context.env();
    if let HMIRTypeKind::ReferenceTo {
        inner: to_inner,
        bitfield: to_bitfield,
        unaligned: to_unaligned,
    } = to
    {
        if env.is_reference(inner) {
            return promotion::reference_load(context, value, inner, span).map(Coercion::Applied);
        }
        if bitfield && to_bitfield.is_none() && compatible(env, inner, to_inner) {
            let usage = "bind a reference to".into();
            return Err(hmir_error(span, &typecheck::BITFIELD_REFERENCE, usage));
        }
        if unaligned && !to_unaligned && compatible(env, inner, to_inner) {
            let usage = "bind a reference to".into();
            return Err(hmir_error(span, &typecheck::PACKED_FIELD_REFERENCE, usage));
        }
        return Ok(Coercion::Unapplied(value));
    }
    let anonymous = env.strong_id(inner).is_none();
    match (env.resolve_kind(inner), &to) {
        (
            HMIRTypeKind::Str(Some(length)),
            HMIRTypeKind::Array { .. } | HMIRTypeKind::Undefined(HMIRUndefined::Array { .. }),
        ) if anonymous => string(context, value, target, *length, &to, span),
        (
            HMIRTypeKind::Array { .. },
            HMIRTypeKind::Array { .. } | HMIRTypeKind::Undefined(HMIRUndefined::Array { .. }),
        ) => load_copyable(context, value, inner, span),
        (
            HMIRTypeKind::Str(_)
            | HMIRTypeKind::Array { .. }
            | HMIRTypeKind::Undefined(HMIRUndefined::Array { .. }),
            _,
        ) if anonymous => {
            let decay_comptime_arrays = matches!(to, HMIRTypeKind::PointerTo { .. });
            promotion::step(context, value, decay_comptime_arrays, span)
        }
        (HMIRTypeKind::Function { .. }, HMIRTypeKind::PointerTo { .. }) if anonymous => {
            promotion::function_pointer(context, value, span)
        }
        (
            HMIRTypeKind::Function { signature: from, .. },
            HMIRTypeKind::Function {
                signature: to_sig, ..
            },
        ) if anonymous => {
            if from.stage() == HMIRFunctionStage::Runtime
                && to_sig.stage() == HMIRFunctionStage::Comptime
            {
                let from = from.clone();
                eta(context, value, &from, to_sig, target, span)
            } else if context.is_comptime() || !types::runtime_function(env, inner) {
                promotion::function(context, value, inner, span).map(Coercion::Applied)
            } else {
                Ok(Coercion::Unapplied(value))
            }
        }
        _ => load_copyable(context, value, inner, span),
    }
}

fn load_copyable(
    context: &mut LocalLoweringContext,
    value: HMIRValue,
    inner: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<Coercion> {
    if matches!(
        context.env().resolve_kind(inner),
        HMIRTypeKind::Str(_)
            | HMIRTypeKind::Undefined(_)
            | HMIRTypeKind::Unreachable
            | HMIRTypeKind::Function { .. }
    ) {
        return Ok(Coercion::Unapplied(value));
    }
    promotion::reference_load(context, value, inner, span).map(Coercion::Applied)
}

fn lift(
    context: &mut LocalLoweringContext,
    value: HMIRValue,
    inner: HMIRTypeID,
    target: HMIRTypeID,
    span: &TokenRange,
    explicit: bool,
) -> CHLResult<Coercion> {
    if types::comptime_only(context.env(), inner) {
        return Ok(Coercion::Unapplied(value));
    }
    let value = match convert(context, value, inner, span, explicit)? {
        Coercion::Applied(value) => comptime::converge(context, value, span)?,
        unapplied => return Ok(unapplied),
    };
    Ok(Coercion::Applied(value.with_ty(target)))
}

// A runtime function as a comptime function on code, which calls it where the code it yields is spliced. Each
// parameter is the same or lifted, and the result is lifted, or discarded for a void one
fn eta(
    context: &mut LocalLoweringContext,
    value: HMIRValue,
    from: &HMIRFnSignature<HMIRTypeID>,
    to: &HMIRFnSignature<HMIRTypeID>,
    target: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<Coercion> {
    let env = context.env();
    let HMIRTypeKind::Staged(result, result_mode) = *env.resolve_kind(*to.return_type()) else {
        return Ok(Coercion::Unapplied(value));
    };
    if from.is_variadic() {
        return Ok(Coercion::Unapplied(value));
    }
    let specialization = if from.params().iter().any(|param| param.comptime()) {
        let Some(callee) = comptime::known(context, &value) else {
            return Ok(Coercion::Unapplied(value));
        };
        let expected = to
            .params()
            .iter()
            .map(|param| staged::unlift(context.env(), *param.ty()))
            .collect::<Vec<_>>();
        let Some(specialization) =
            dependent::specialize_callback(context, callee, &expected, span)?
        else {
            return Ok(Coercion::Unapplied(value));
        };
        Some(specialization)
    } else {
        None
    };
    let from = specialization
        .as_ref()
        .map_or(from, |(signature, _)| signature);
    let env = context.env();
    let Some(returned) = staged::eta_result(env, from, to.params().len()) else {
        return Ok(Coercion::Unapplied(value));
    };
    let discarding = discards(env, returned, result);
    let mut params = Vec::with_capacity(from.params().len());
    for (param, expected) in from.params().iter().zip(to.params()) {
        let ty = match *context.env().resolve_kind(*expected.ty()) {
            HMIRTypeKind::Staged(_, input_mode) => {
                if input_mode > result_mode {
                    return Ok(Coercion::Unapplied(value));
                }
                staged::code_type(context.env_mut(), *param.ty(), input_mode, span)?
            }
            _ => *param.ty(),
        };
        params.push(HMIRFnParam::new(false, ty));
    }
    let result = staged::code_type(
        context.env_mut(),
        if discarding { result } else { returned },
        result_mode,
        span,
    )?;
    let lifted = HMIRFnSignature::new(
        HMIRFunctionStage::Comptime,
        params,
        result,
        from.is_variadic(),
        from.contract().clone(),
    );
    if !signatures_alike(context.env(), &lifted, to) {
        return Ok(Coercion::Unapplied(value));
    }
    if discarding {
        discarded(context, returned, value.ty(), target, span)?;
    }
    let application = match specialization {
        Some((_, application)) => application,
        None => {
            let Some(callee) = comptime::known(context, &value) else {
                return Ok(Coercion::Unapplied(value));
            };
            value::into_application(callee).unwrap_or_else(|callee| HMIRApplication {
                callee: Box::new(callee),
                args: vec![None; from.params().len()],
            })
        }
    };
    let lifted = value::application(context.env(), target, application);
    Ok(Coercion::Applied(lifted))
}

fn bind(
    context: &mut LocalLoweringContext,
    value: HMIRValue,
    inner: HMIRTypeID,
    target: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<Coercion> {
    if !compatible(context.env(), value.ty(), inner) {
        let source = types::reference(context.env_mut(), value.ty(), None, span);
        if !compatible(context.env(), source, target) || !qualified(context.env(), source, target) {
            return Ok(Coercion::Unapplied(value));
        }
    }
    if context.env().is_function(value.ty()) && value.is_application() {
        return Ok(Coercion::Applied(value.with_ty(target)));
    }
    let storage = coerce::temporary(context, &value, span)?;
    Ok(Coercion::Applied(storage.with_ty(target)))
}

fn string(
    context: &mut LocalLoweringContext,
    value: HMIRValue,
    target: HMIRTypeID,
    extent: u64,
    to: &HMIRTypeKind,
    span: &TokenRange,
) -> CHLResult<Coercion> {
    let (element, length) = match to {
        HMIRTypeKind::Array { element, length } => (*element, Some(*length)),
        HMIRTypeKind::Undefined(HMIRUndefined::Array { element }) => (*element, None),
        _ => unreachable!("string coercion requires an array target"),
    };
    if !is_char(context.env(), element) || context.env().strong_id(element).is_some() {
        return Ok(Coercion::Unapplied(value));
    }
    let bound = length.unwrap_or(extent);
    if extent - 1 > bound {
        let limit = ("string".into(), usize::try_from(bound).ok());
        return Err(hmir_error(span, &typecheck::INITIALIZER_LIMIT, limit));
    }
    let ty = match length {
        None => types::array(context.env_mut(), target, bound, span),
        Some(_) => target,
    };
    let copy_ty = types::realize(
        context.env_mut(),
        HMIRTypeKind::Array { element, length: bound.min(extent) },
        span,
    );
    let reference = types::reference(context.env_mut(), copy_ty, None, span);
    let copy = emit::storage::read(context, &value.with_ty(reference), span)?;
    if bound <= extent {
        return Ok(Coercion::Applied(copy.with_ty(ty)));
    }
    let empty = HMIRValue::new(ty, types::zero(context.env(), ty).expect("a character array has a zero value"));
    let storage = coerce::temporary(context, &empty, span)?;
    emit::storage::write(context, &storage.clone().with_ty(reference), &copy, span)?;
    Ok(Coercion::Applied(emit::storage::read(context, &storage, span)?))
}

fn discard(
    context: &mut LocalLoweringContext,
    value: HMIRValue,
    target: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<Coercion> {
    fn signature<'a>(
        env: &'a HMIREnvironment,
        ty: HMIRTypeID,
    ) -> Option<&'a HMIRFnSignature<HMIRTypeID>> {
        match env.resolve_kind(env.pointer_inner(ty)?) {
            HMIRTypeKind::Function { signature, .. } => Some(signature),
            _ => None,
        }
    }

    let env = context.env();
    if !qualified(env, value.ty(), target) {
        return Ok(Coercion::Unapplied(value));
    }
    let (Some(from), Some(to)) = (signature(env, value.ty()), signature(env, target)) else {
        return Ok(Coercion::Unapplied(value));
    };
    let result = *from.return_type();
    if !discards(env, result, *to.return_type()) {
        return Ok(Coercion::Unapplied(value));
    }
    let discarding = HMIRFnSignature::new(
        from.stage(),
        from.params().to_vec(),
        *to.return_type(),
        from.is_variadic(),
        from.contract().clone(),
    );
    if !signatures_alike(env, &discarding, to) {
        return Ok(Coercion::Unapplied(value));
    }
    discarded(context, result, value.ty(), target, span)?;
    Ok(Coercion::Applied(value.with_ty(target)))
}

// Whether a function returning 'from' may be taken as one returning 'to', which discards what it returns
fn discards(env: &HMIREnvironment, from: HMIRTypeID, to: HMIRTypeID) -> bool {
    env.is_void(to) && !env.is_void(from)
}

// A function of type 'source' taken as one of type 'target' discards its result, which must be one that drops
fn discarded(
    context: &LocalLoweringContext,
    result: HMIRTypeID,
    source: HMIRTypeID,
    target: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<()> {
    let env = context.env();
    if !env.is_nodrop(result) {
        return Ok(());
    }
    let names = (types::name(env, source), types::name(env, target));
    Err(hmir_error(span, &typecheck::DISCARDED_NODROP, names))
}
