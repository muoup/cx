pub(crate) mod explicit;
pub(crate) mod implicit;
pub(crate) mod promotion;

use chl_hmir::{
    HMIRBinaryOp, HMIRBodyContext, HMIRCoerceMode,
    expr::HMIRExprID,
    ty::{
        Contextuality, HMIRTypeID, HMIRTypeKind, HMIRUndefined, PointerKind,
        aggregate::HMIRTypeQualifiers, context::HMIRTypeContext, intrinsic::HMIRIntWidth,
    },
};
use chl_log::{CHLResult, catalogue::typecheck};
use chl_tokens::TokenRange;

use crate::{
    emit::{
        self, intrinsics,
        op::{FloatOp, IntOp, InternalOp, PointerOp},
    },
    env::{HMIREnvironment, function::LocalLoweringContext},
    eval::{
        EvalResult, arithmetic, eval_expected, eval_type, flow::Evaluation, place, storage,
        types::{self, alike, conversion_names},
    },
    log::hmir_error,
    value::{self, HMIRValue, HMIRValueKind, immediate::HMIRImmValue},
};

pub(crate) enum Coercion {
    Applied(HMIRValue),
    Unapplied(HMIRValue),
}

impl Coercion {
    fn map(self, f: impl FnOnce(HMIRValue) -> HMIRValue) -> Self {
        match self {
            Coercion::Applied(value) => Coercion::Applied(f(value)),
            unapplied => unapplied,
        }
    }

    fn or_else(self, f: impl FnOnce(HMIRValue) -> CHLResult<Self>) -> CHLResult<Self> {
        match self {
            Coercion::Unapplied(value) => f(value),
            applied => Ok(applied),
        }
    }
}

pub(crate) fn eval_coerce(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    mode: HMIRCoerceMode,
    value: HMIRExprID,
    target: HMIRExprID,
) -> EvalResult<Evaluation<HMIRValue>> {
    let target = (eval_type(context, body, target))?.ready()?;
    let value =
        eval_expected(context, body, value, Some(target))?.complete(context, body, Some(target))?;
    Ok(Evaluation::Ready(match mode {
        HMIRCoerceMode::CCast | HMIRCoerceMode::As => {
            explicit::standard(context, value, target, span)?
        }
        _ => narrow_cast(context, mode, value, target, span)?,
    }))
}

fn narrow_cast(
    context: &mut LocalLoweringContext,
    mode: HMIRCoerceMode,
    value: HMIRValue,
    target: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let value = promotion::operand(context, value, span)?;
    let path = mode.path();
    let expect = |context: &LocalLoweringContext, ty: HMIRTypeID, ok: bool, expected: &str| {
        if ok {
            return Ok(());
        }
        let subject = format!("'{}' operand of '@{path}'", types::name(context.env(), ty));
        Err(hmir_error(
            span,
            &typecheck::UNEXPECTED_KIND,
            (subject, expected.into()),
        ))
    };

    match mode {
        HMIRCoerceMode::Int => {
            expect(context, value.ty(), context.env().is_int(value.ty()), "an integer")?;
            expect(context, target, context.env().is_int(target), "an integer type")?;
            cast(context, &value, target, span)
        }
        HMIRCoerceMode::IntToFloat => {
            expect(context, value.ty(), context.env().is_int(value.ty()), "an integer")?;
            expect(context, target, context.env().is_float(target), "a floating type")?;
            cast(context, &value, target, span)
        }
        HMIRCoerceMode::FloatToInt => {
            expect(context, value.ty(), context.env().is_float(value.ty()), "a floating value")?;
            expect(context, target, context.env().is_int(target), "an integer type")?;
            cast(context, &value, target, span)
        }
        HMIRCoerceMode::Float => {
            expect(context, value.ty(), context.env().is_float(value.ty()), "a floating value")?;
            expect(context, target, context.env().is_float(target), "a floating type")?;
            cast(context, &value, target, span)
        }
        HMIRCoerceMode::IntToPtr => {
            expect(context, value.ty(), context.env().is_int(value.ty()), "an integer")?;
            expect(context, target, context.env().is_pointer(target), "a pointer type")?;
            let raw = types::raw_pointer(context.env_mut(), target, span);
            let pointer = cast(context, &value, raw, span)?;
            place::check_pointer(context, &pointer, target, span)?;
            Ok(pointer.with_ty(target))
        }
        HMIRCoerceMode::PtrToInt => {
            expect(context, value.ty(), context.env().is_pointer(value.ty()), "a pointer")?;
            expect(context, target, context.env().is_int(target), "an integer type")?;
            cast(context, &value, target, span)
        }
        HMIRCoerceMode::Bitcast => {
            let env = context.env();
            let compatible = match (env.resolve_kind(value.ty()), env.resolve_kind(target)) {
                (
                    HMIRTypeKind::PointerTo { kind: from, .. },
                    HMIRTypeKind::PointerTo { kind: to, .. },
                ) => {
                    from >= to
                        && (*to != PointerKind::Ref || alike(env, value.ty(), target, false))
                }
                (HMIRTypeKind::Int(from), HMIRTypeKind::Int(to)) => from.width() == to.width(),
                _ => false,
            };
            if !compatible {
                let subject = format!("'{}' operand of '@{path}'", types::name(env, value.ty()));
                let expected = format!(
                    "a pointer or an integer the size of '{}'",
                    types::name(env, target)
                );
                return Err(hmir_error(span, &typecheck::UNEXPECTED_KIND, (subject, expected)));
            }
            place::check_pointer(context, &value, target, span)?;
            intrinsics::internal(context, &InternalOp::Bitcast { value, target }, target, span)
        }
        HMIRCoerceMode::CCast | HMIRCoerceMode::As => unreachable!(),
    }
}

// Collapses a type T&...& to T&, any non-reference type remains unchanged
pub(crate) fn collapse(
    context: &mut LocalLoweringContext,
    mut value: HMIRValue,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    loop {
        let Some(inner) = context.env().reference_inner(value.ty()) else {
            return Ok(value);
        };
        if !context.env().is_reference(inner) {
            return Ok(value);
        };

        value = promotion::reference_load(context, value, inner, span)?;
    }
}

// Gives a value storage of its own, coercing T to T&
pub(crate) fn temporary(
    context: &mut LocalLoweringContext,
    value: &HMIRValue,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let storage = emit::storage::scratch(context, value.ty(), span)?;
    if context.is_runtime() {
        let place = value::as_place(&storage).expect("scratch storage has a place");
        storage::drop(context, place, span)?;
    }
    storage::initialize(context, &storage, Some(value), span)?;

    Ok(storage)
}

// Converts between scalar types, which the caller has already checked are convertible
pub(crate) fn cast(
    context: &mut LocalLoweringContext,
    value: &HMIRValue,
    target: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let value = value.clone();
    let env = context.env();
    match (env.resolve_kind(value.ty()), env.resolve_kind(target)) {
        (HMIRTypeKind::Int(from), HMIRTypeKind::Int(_)) => {
            let sign_extend = from.signed() && from.width() != HMIRIntWidth::I1;
            let cast = IntOp::Cast { value, target, sign_extend };
            intrinsics::int(context, &cast, target, span)
        }
        (HMIRTypeKind::Int(from), HMIRTypeKind::Float(_)) => {
            let cast = IntOp::ToFloat { value, target, signed: from.signed() };
            intrinsics::int(context, &cast, target, span)
        }
        (HMIRTypeKind::Int(from), HMIRTypeKind::PointerTo { .. }) => {
            let cast = IntOp::ToPtr { value, sign_extend: from.signed() };
            intrinsics::int(context, &cast, target, span)
        }
        (HMIRTypeKind::Float(_), HMIRTypeKind::Int(to)) => {
            let cast = FloatOp::ToInt { value, target, signed: to.signed() };
            intrinsics::float(context, &cast, target, span)
        }
        (HMIRTypeKind::Float(_), HMIRTypeKind::Float(_)) => {
            intrinsics::float(context, &FloatOp::Cast { value, target }, target, span)
        }
        (HMIRTypeKind::PointerTo { .. }, HMIRTypeKind::Int(_)) => {
            let cast = PointerOp::ToInt { ptr: value, target };
            intrinsics::pointer(context, &cast, target, span)
        }
        (HMIRTypeKind::PointerTo { .. }, HMIRTypeKind::PointerTo { .. }) => {
            let cast = InternalOp::Bitcast { value, target };
            intrinsics::internal(context, &cast, target, span)
        }
        _ => unreachable!("conversions are between scalar types"),
    }
}

// Coerces towards a single reference layer -- i.e. T& -- useful for aggregate operations 
pub(crate) fn aggregate(
    context: &mut LocalLoweringContext,
    value: HMIRValue,
    span: &TokenRange
) -> CHLResult<HMIRValue> {
    let coerced = match context.env().resolve_kind(value.ty()) {
        HMIRTypeKind::ReferenceTo { inner, .. } => {
            let env = context.env();
            match *inner {
                inner if env.is_reference(inner) => {
                    promotion::reference_load(context, value, inner, span)?
                }
                inner if env.is_pointer(inner) || env.is_array(inner) => {
                    promotion::operand(context, value, span)?
                }
                _ => return Ok(value),
            }
        },

        HMIRTypeKind::PointerTo { .. } => place::dereference(context, value, None, span)?,

        _ => temporary(context, &value, span)?
    };

    aggregate(context, coerced, span)
}

pub(crate) fn arithmetic(
    context: &mut LocalLoweringContext,
    value: HMIRValue,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let value = promotion::operand(context, value, span)?;
    let target = promotion::integer(context, value.ty(), span);
    implicit::standard(context, value, target, span)
}

pub(crate) fn default_argument(
    context: &mut LocalLoweringContext,
    value: HMIRValue,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let value = promotion::operand(context, value, span)?;
    let target = promotion::argument(context, value.ty(), span);
    implicit::standard(context, value, target, span)
}

pub(crate) fn condition(
    context: &mut LocalLoweringContext,
    value: HMIRValue,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let value = promotion::operand(context, value, span)?;
    let source = value.ty();
    match truth(context, value, span)? {
        Coercion::Applied(value) => Ok(value),
        Coercion::Unapplied(_) => Err(hmir_error(
            span,
            &typecheck::NO_TRUTH_VALUE,
            types::name(context.env(), source),
        )),
    }
}

fn truth(
    context: &mut LocalLoweringContext,
    value: HMIRValue,
    span: &TokenRange,
) -> CHLResult<Coercion> {
    let ty = value.ty();
    let env = context.env();
    let zero = match env.resolve_kind(ty) {
        HMIRTypeKind::Int(int) if int.width() == HMIRIntWidth::I1 => {
            return Ok(Coercion::Applied(value));
        }
        HMIRTypeKind::Int(_) => value::int(env, 0, ty),
        HMIRTypeKind::Float(_) => value::float(env, 0.0, ty),
        HMIRTypeKind::PointerTo {
            kind: PointerKind::Standard,
            ..
        } => HMIRValue::new(ty, HMIRImmValue::Int(0)),
        HMIRTypeKind::PointerTo { .. } => {
            let boolean = types::int(context.env_mut(), HMIRIntWidth::I1, false, span);
            return Ok(Coercion::Applied(value::int(context.env(), 1, boolean)));
        }
        _ => return Ok(Coercion::Unapplied(value)),
    };
    let boolean = types::int(context.env_mut(), HMIRIntWidth::I1, false, span);
    let known = match value.kind() {
        HMIRValueKind::Immediate(HMIRImmValue::Int(value)) => Some(*value != 0),
        HMIRValueKind::Immediate(HMIRImmValue::Float(value)) => Some(f64::from(value) != 0.0),
        _ => None,
    };
    Ok(Coercion::Applied(match known {
        Some(known) => value::int(context.env(), i128::from(known), boolean),
        None => arithmetic::binary(context, HMIRBinaryOp::Neq, &value, &zero, boolean, span)?,
    }))
}

pub(crate) fn pointer(
    context: &mut LocalLoweringContext,
    left: HMIRTypeID,
    right: HMIRTypeID,
    span: &TokenRange,
) -> HMIRTypeID {
    let env = context.env();
    let (pointee, other) = match env.is_void(right) || (env.is_str(left) && is_char(env, right)) {
        true => (right, left),
        false => (left, right),
    };
    let other = env.qualifiers(other);
    let qualifiers = HMIRTypeQualifiers {
        constant: other.constant,
        volatile: other.volatile,
        restrict: false,
    };
    let pointee = types::qualify::specify(context, pointee, qualifiers, span);
    types::pointer(context.env_mut(), pointee, PointerKind::Standard, span)
}

fn compatible(env: &HMIREnvironment, lhs: HMIRTypeID, rhs: HMIRTypeID) -> bool {
    if env.strong_id(lhs) != env.strong_id(rhs)
        || env.traits(lhs).move_semantics != env.traits(rhs).move_semantics
    {
        return false;
    }
    match (env.resolve_kind(lhs), env.resolve_kind(rhs)) {
        (HMIRTypeKind::Staged(lhs, x), HMIRTypeKind::Staged(rhs, y)) => {
            x == y && compatible(env, *lhs, *rhs)
        }
        (
            HMIRTypeKind::PointerTo {
                inner: lhs,
                kind: from,
            },
            HMIRTypeKind::PointerTo {
                inner: rhs,
                kind: to,
            },
        ) => from == to && pointer_pointees(env, *lhs, *rhs, *to),
        (
            HMIRTypeKind::ReferenceTo {
                inner: lhs,
                bitfield: lhs_bitfield,
                unaligned: lhs_unaligned,
            },
            HMIRTypeKind::ReferenceTo {
                inner: rhs,
                bitfield: rhs_bitfield,
                unaligned: rhs_unaligned,
            },
        ) => {
            lhs_bitfield == rhs_bitfield
                && (!*lhs_unaligned || *rhs_unaligned)
                && compatible_pointees(env, *lhs, *rhs)
        }
        (
            HMIRTypeKind::Array {
                element: lhs,
                length: lhs_length,
            },
            HMIRTypeKind::Array {
                element: rhs,
                length: rhs_length,
            },
        ) => lhs_length == rhs_length && compatible(env, *lhs, *rhs),
        (
            HMIRTypeKind::Undefined(HMIRUndefined::Array { element: lhs }),
            HMIRTypeKind::Undefined(HMIRUndefined::Array { element: rhs }),
        ) => compatible(env, *lhs, *rhs),
        _ => env.same_type(lhs, rhs),
    }
}

fn pointer_pointees(
    env: &HMIREnvironment,
    from: HMIRTypeID,
    to: HMIRTypeID,
    kind: PointerKind,
) -> bool {
    env.is_void(to)
        || (kind != PointerKind::Ref && env.is_void(from))
        || compatible_pointees(env, from, to)
}

fn compatible_pointees(env: &HMIREnvironment, from: HMIRTypeID, to: HMIRTypeID) -> bool {
    if [from, to]
        .into_iter()
        .filter_map(|ty| env.pointer_kind(ty))
        .any(|kind| kind != PointerKind::Standard)
    {
        return types::alike(env, from, to, false);
    }
    compatible(env, from, to)
        || matches!(
            (env.resolve_kind(from), env.resolve_kind(to)),
            (HMIRTypeKind::Str(Some(_)), HMIRTypeKind::Str(None))
        ) && env.traits(from).move_semantics == env.traits(to).move_semantics
}

fn qualified(env: &HMIREnvironment, from: HMIRTypeID, to: HMIRTypeID) -> bool {
    let pointee = |ty| env.pointer_inner(ty).or_else(|| env.reference_inner(ty));
    match (pointee(from), pointee(to)) {
        (Some(from), Some(to)) => {
            let (from, to) = (env.qualifiers(from), env.qualifiers(to));
            (!from.constant || to.constant) && (!from.volatile || to.volatile)
        }
        _ => true,
    }
}

fn is_char(env: &HMIREnvironment, ty: HMIRTypeID) -> bool {
    matches!(env.resolve_kind(ty), HMIRTypeKind::Int(int) if int.width() == HMIRIntWidth::I8)
}

fn applied(
    context: &LocalLoweringContext,
    coercion: Coercion,
    source: HMIRTypeID,
    target: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    match coercion {
        Coercion::Applied(value) => Ok(value),
        Coercion::Unapplied(value) => {
            let env = context.env();
            let names = conversion_names(env, source, target);
            let error = hmir_error(span, &typecheck::INVALID_CONVERSION, names);
            if matches!(
                env.resolve_kind(target),
                HMIRTypeKind::Type(Contextuality::Independent | Contextuality::Polymorphic)
            ) && let Some(ty) = value::as_type(&value)
                && let HMIRTypeKind::Struct { fields, .. }
                | HMIRTypeKind::Union { fields, .. }
                | HMIRTypeKind::TaggedUnion { fields } = env.resolve_kind(ty)
                && let Some(field) = fields.iter().find(|field| types::contextual(env, *field.ty()))
                && let Some(name) = field.name()
            {
                let ty = types::name(env, *field.ty());
                let note = format!(
                    "field '{name}' has contextual type '{ty}', so the enclosing type requires '+type'"
                );
                return Err(error.with_note(note, None));
            }
            Err(error)
        }
    }
}
