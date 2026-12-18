use chl_hmir::{
    HMIRBinaryOp, HMIRBodyContext, HMIRControlOp, HMIROp, HMIROwnershipOp,
    body::HMIRLocalID,
    expr::{HMIRExprID, HMIRExprKind},
    ty::{
        HMIRTypeID, HMIRTypeKind, PointerKind, context::HMIRTypeContext, intrinsic::HMIRIntWidth,
    },
};
use chl_log::{
    CHLResult,
    catalogue::{mir, typecheck},
};
use chl_mir::expr::instruction::MIRInvalidationKind;
use chl_tokens::TokenRange;

use crate::{
    emit::{self, op::InternalOp},
    env::{
        function::{LocalLoweringContext, Permission},
        resolver::demand,
    },
    eval::{
        EvalResult,
        arithmetic::{self, binary_operands, eval_operand},
        coerce::{self, promotion},
        eval, eval_expected,
        expr::{binding, require_impure, require_nonsafe},
        flow::{self, EvalExit, Evaluation},
        storage,
        types::{self, qualify},
    },
    log::{hmir_error, log_hmir_error},
    value::{self, HMIRValue, immediate::HMIRImmValue},
};

pub(crate) fn eval_assign(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    target: HMIRExprID,
    op: Option<HMIRBinaryOp>,
    value: HMIRExprID,
) -> EvalResult<Evaluation<HMIRValue>> {
    require_impure(context, span, "assignment")?;
    let target = (eval(context, body, target))?.ready()?;
    let target = coerce::collapse(context, target, span)?;
    let Some(inner) = context.env().reference_inner(target.ty()) else {
        return Err(hmir_error(span, &typecheck::NOT_ADDRESSABLE, "assign to".into()).into());
    };
    if context.env().qualifiers(inner).constant {
        let mutated = ("assign to".into(), types::name(context.env(), inner));
        return Err(hmir_error(span, &typecheck::MUTATE_CONST, mutated).into());
    }

    let value = match op {
        Some(op) => {
            let current = coerce::promotion::operand(context, target.clone(), span)?;
            let operand = eval_operand(context, body, span, value)?;
            binary_operands(context, span, op, current, operand)?
        }
        None => eval_expected(context, body, value, Some(inner))?.complete(
            context,
            body,
            Some(inner),
        )?,
    };
    let value = coerce::implicit::standard(context, value, inner, span)?;
    let nodrop = context.env().is_nodrop(inner);
    if let Some(place) = storage::tracked(context, &target, span)? {
        if !nodrop {
            storage::drop(context, place, span)?;
        }
        emit::storage::initialize(context, place, span)?;
    } else if nodrop {
        return Err(hmir_error(
            span,
            &typecheck::UNTRACKED_NODROP_DROP,
            types::name(context.env(), inner),
        )
        .into());
    }
    emit::storage::write(context, &target, &value, span)?;
    Ok(Evaluation::Ready(target))
}

pub(crate) fn eval_ownership(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    op: &HMIROwnershipOp,
) -> EvalResult<Evaluation<HMIRValue>> {
    match op {
        HMIROwnershipOp::Move(operand) => eval_move(context, body, span, *operand),
        HMIROwnershipOp::Leak(operand) => eval_leak(context, body, span, *operand),
        HMIROwnershipOp::Adopt(operand) => eval_adopt(context, body, span, *operand),
        HMIROwnershipOp::Copy(operand) => eval_copy(context, body, span, *operand),
    }
}

fn eval_copy(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    operand: HMIRExprID,
) -> EvalResult<Evaluation<HMIRValue>> {
    let value = (eval(context, body, operand))?.ready()?;
    let value = coerce::collapse(context, value, span)?;
    let ty = qualify::value(context, value.ty(), span);
    if context.env().is_nocopy(ty) || context.env().is_nodrop(ty) {
        return Err(
            hmir_error(span, &typecheck::UNCOPYABLE, types::name(context.env(), ty)).into(),
        );
    }
    let value = match context.env().reference_inner(value.ty()) {
        Some(inner) => promotion::reference_load(context, value, inner, span)?,
        None => value,
    };
    Ok(Evaluation::Ready(coerce::implicit::standard(
        context, value, ty, span,
    )?))
}

fn eval_move(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    operand: HMIRExprID,
) -> EvalResult<Evaluation<HMIRValue>> {
    require_impure(context, span, "move")?;
    let local = require_local(body, operand, span, "move")?;
    let binding = binding::lookup(context, body, span, local)?;
    let (Some(place), Some(inner)) = (
        value::as_place(&binding),
        context.env().reference_inner(binding.ty()),
    ) else {
        let invalid = ("non-local variable".into(), "move expression".into());
        return Err(hmir_error(span, &typecheck::INVALID_FORM, invalid).into());
    };
    if context.env().qualifiers(inner).constant {
        let mutated = ("move out of".into(), types::name(context.env(), inner));
        return Err(hmir_error(span, &typecheck::MUTATE_CONST, mutated).into());
    }
    if context.env().traits(inner).unsafe_move {
        require_nonsafe(context, span, "move of a type declared as @unsafe_move")?;
    }
    let moved = emit::storage::lift(context, &binding, span)?;
    emit::storage::invalidate(context, place, MIRInvalidationKind::Move, span)?;
    Ok(Evaluation::Ready(moved))
}

fn eval_leak(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    operand: HMIRExprID,
) -> EvalResult<Evaluation<HMIRValue>> {
    require_nonsafe(context, span, "@ownership.leak")?;
    require_impure(context, span, "@ownership.leak")?;
    require_local(body, operand, span, "@ownership.leak")?;

    let value = eval(context, body, operand)?.ready()?;

    if let Some(place) = storage::tracked(context, &value, span)? {
        emit::storage::invalidate(context, place, MIRInvalidationKind::Leak, span)?;
    };
    
    Ok(Evaluation::Ready(value::unit(context.env())))
}

fn eval_adopt(
    _: &mut LocalLoweringContext,
    _: &HMIRBodyContext,
    span: &TokenRange,
    _: HMIRExprID,
) -> EvalResult<Evaluation<HMIRValue>> {
    Err(hmir_error(span, &typecheck::ADOPT_DECLARATION, ()).into())
}

// The operand of an '@adopt' initializer, and whether an '@unsafe' wraps the adoption
pub(crate) fn adoption(body: &HMIRBodyContext, expr: HMIRExprID) -> Option<(HMIRExprID, bool)> {
    match body.expr(expr).kind() {
        HMIRExprKind::Op(HMIROp::OwnershipOp(HMIROwnershipOp::Adopt(operand))) => {
            Some((*operand, false))
        }
        HMIRExprKind::Op(HMIROp::ControlOp(HMIRControlOp::Unsafe(inner))) => {
            adoption(body, *inner).map(|(operand, _)| (operand, true))
        }
        _ => None,
    }
}

// Binds a declared local to the storage its initializer designates, taking over its obligations; the declared type
// is exactly the adopted one, so no conversion copies out of the adopted storage
pub(crate) fn adopt(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    local: HMIRLocalID,
    declared: Evaluation<HMIRTypeID>,
    operand: HMIRExprID,
    unsafe_: bool,
) -> EvalResult<Evaluation<HMIRValue>> {
    let expectations = match unsafe_ {
        true => context.expectations().permitting(Permission::Unsafe),
        false => context.expectations(),
    };
    flow::scoped(context, expectations, |context| {
        require_nonsafe(context, span, "@ownership.adopt")?;
        require_impure(context, span, "@ownership.adopt")?;
        if !context.is_runtime() {
            return Err(
                hmir_error(
                    span,
                    &mir::COMPTIME_INVALID_OPERATION,
                    "'@ownership.adopt'".into(),
                )
                .into(),
            );
        }
        let source = (eval(context, body, operand))?.ready()?;
        let adopted = referenced(context, &source, "@ownership.adopt", span)?;
        let ty = declared.complete(context, body, Some(adopted))?;
        types::require_nonreference(context.env(), ty, "a local variable declaration", span)?;
        let (from, to) = (
            context.env().qualifiers(adopted),
            context.env().qualifiers(ty),
        );
        let qualified = (!from.constant || to.constant) && (!from.volatile || to.volatile);
        let (bare, adopted_bare) = (
            qualify::unqualified(context, ty, span),
            qualify::unqualified(context, adopted, span),
        );
        if !qualified || !context.env().same_type(bare, adopted_bare) {
            let mismatch = (
                "@ownership.adopt".into(),
                types::name(context.env(), ty),
                types::name(context.env(), adopted),
            );
            return Err(hmir_error(span, &typecheck::TYPE_MISMATCH, mismatch).into());
        }
        let name = body.local(local).name().cloned();
        let storage = emit::storage::adopt(context, ty, name, &source, span)?;
        emit::storage::bind_local(context, local, storage);
        Ok(Evaluation::Ready(value::unit(context.env())))
    })
}

fn referenced(
    context: &LocalLoweringContext,
    value: &HMIRValue,
    operation: &str,
    span: &TokenRange,
) -> CHLResult<HMIRTypeID> {
    context.env().reference_inner(value.ty()).ok_or_else(|| {
        let mismatch = (
            operation.into(),
            "memory reference type".into(),
            types::name(context.env(), value.ty()),
        );
        hmir_error(span, &typecheck::TYPE_MISMATCH, mismatch)
    })
}

fn require_local(
    body: &HMIRBodyContext,
    operand: HMIRExprID,
    span: &TokenRange,
    operation: &str,
) -> CHLResult<HMIRLocalID> {
    match body.expr(operand).kind() {
        HMIRExprKind::Local(local) => Ok(*local),
        _ => Err(hmir_error(
            span,
            &typecheck::LOCAL_VARIABLE_REQUIRED,
            operation.into(),
        )),
    }
}

pub(crate) fn eval_address_of(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    operand: HMIRExprID,
    kind: PointerKind,
) -> EvalResult<Evaluation<HMIRValue>> {
    let value = eval(context, body, operand)?
        .ready()
        .and_then(|value| coerce::collapse(context, value, span).map_err(EvalExit::from))?;
    if types::bitfield(context.env(), value.ty()).is_some() {
        let usage = "take the address of".into();
        return Err(hmir_error(span, &typecheck::BITFIELD_REFERENCE, usage).into());
    }

    Ok(Evaluation::Ready(
        match context.env().resolve_kind(value.ty()) {
            HMIRTypeKind::ReferenceTo { .. } | HMIRTypeKind::Function { .. } => {
                let inner = context.env().referent(value.ty());
                if context.is_runtime() && !types::runtime_function(context.env(), inner) {
                    types::require_runtime(context.env(), inner, span)?;
                }
                emit::storage::require_live(context, &value, span)?;

                let kind = match context.env().resolve_kind(inner) {
                    HMIRTypeKind::Function { .. } => PointerKind::Standard,
                    _ if types::is_unaligned(context.env(), value.ty()) => PointerKind::Standard,
                    _ => kind,
                };

                let pointee = types::qualify::unalign(context, inner, span);
                let ty = types::pointer(context.env_mut(), pointee, kind, span);
                value.with_ty(ty)
            }

            _ => {
                return log_hmir_error(
                    span,
                    &typecheck::NOT_ADDRESSABLE,
                    "take the address of".into(),
                )
                .map_err(EvalExit::from);
            }
        },
    ))
}

pub(crate) fn eval_dereference(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    pointer: HMIRExprID,
) -> EvalResult<Evaluation<HMIRValue>> {
    let span = span.clone();

    eval(context, body, pointer)?.and_then(context, body, move |context, _, value| {
        dereference(context, value, None, &span)
            .map(Evaluation::Ready)
            .map_err(EvalExit::from)
    })
}

pub(crate) fn dereference(
    context: &mut LocalLoweringContext,
    pointer: HMIRValue,
    base: Option<(&HMIRValue, bool)>,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let pointer = promotion::operand(context, pointer, span)?;
    let HMIRTypeKind::PointerTo { inner, kind } = *context.env().resolve_kind(pointer.ty()) else {
        let kind = (types::name(context.env(), pointer.ty()), "a pointer".into());
        return Err(hmir_error(span, &typecheck::UNEXPECTED_KIND, kind));
    };
    demand::force(context.env_mut(), inner)?;
    if context.is_runtime() && !types::runtime_function(context.env(), inner) {
        types::require_runtime(context.env(), inner, span)?;
    }

    if kind != PointerKind::Ref {
        require_nonsafe(context, span, "dereferencing a pointer")?;
    }
    let (base, unaligned) = base.unwrap_or((&pointer, false));
    if kind == PointerKind::Standard && !context.env().config.unsafe_flags.no_assert {
        let subject = match context.env().pointer_kind(base.ty()) {
            Some(PointerKind::Standard) => base,
            _ => &pointer,
        };
        require_nonnull(
            context,
            subject,
            "Attempted to dereference a null pointer",
            span,
        )?;
    }

    let ref_ty = types::realize(
        context.env_mut(),
        HMIRTypeKind::ReferenceTo { inner, bitfield: None, unaligned },
        span,
    );
    Ok(pointer.with_ty(ref_ty))
}

pub(crate) fn require_nonnull(
    context: &mut LocalLoweringContext,
    pointer: &HMIRValue,
    message: &str,
    span: &TokenRange,
) -> CHLResult<()> {
    let null = HMIRValue::new(pointer.ty(), HMIRImmValue::Int(0));
    let boolean = types::int(context.env_mut(), HMIRIntWidth::I1, false, span);
    let valid = arithmetic::binary(context, HMIRBinaryOp::Neq, pointer, &null, boolean, span)?;
    assert_pointer(context, valid, message, span)
}

pub(crate) fn check_pointer(
    context: &mut LocalLoweringContext,
    pointer: &HMIRValue,
    target: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<()> {
    let env = context.env();
    let HMIRTypeKind::PointerTo { inner, kind } = *env.resolve_kind(target) else {
        return Ok(());
    };
    if kind == PointerKind::Standard {
        return Ok(());
    }
    if env.pointer_kind(pointer.ty()) == Some(PointerKind::Standard) {
        require_nonnull(
            context,
            pointer,
            "Cannot convert a null pointer to a non-null pointer",
            span,
        )?;
    } else if env.pointer_inner(pointer.ty()).is_some_and(|from| {
        env.same_type(from, inner) && env.alignment(from) >= env.alignment(inner)
    }) {
        return Ok(());
    }
    let alignment = types::access_alignment(context.env_mut(), inner, span)?;
    if alignment <= 1 {
        return Ok(());
    }
    let boolean = types::int(context.env_mut(), HMIRIntWidth::I1, false, span);
    let valid = if context.is_comptime() {
        let aligned = context.is_aligned(pointer.kind(), alignment, span)?;
        value::int(context.env(), aligned as i128, boolean)
    } else {
        let width = HMIRIntWidth::pointer_width(context.env().architecture());
        let word = types::int(context.env_mut(), width, false, span);
        let address = coerce::cast(context, pointer, word, span)?;
        let mask = value::int(context.env(), (alignment - 1) as i128, word);
        let bits = arithmetic::binary(context, HMIRBinaryOp::BAnd, &address, &mask, word, span)?;
        let zero = value::int(context.env(), 0, word);
        arithmetic::binary(context, HMIRBinaryOp::Eq, &bits, &zero, boolean, span)?
    };
    assert_pointer(
        context,
        valid,
        "Cannot convert a misaligned pointer to a non-null pointer",
        span,
    )
}

fn assert_pointer(
    context: &mut LocalLoweringContext,
    valid: HMIRValue,
    message: &str,
    span: &TokenRange,
) -> CHLResult<()> {
    let unit = value::unit(context.env()).ty();
    let assert = InternalOp::Assert {
        condition: valid,
        message: Some(message.into()),
    };
    emit::intrinsics::internal(context, &assert, unit, span)?;

    Ok(())
}
