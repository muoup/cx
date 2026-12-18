use chl_hmir::{
    HMIRBodyContext, HMIRDefID,
    expr::HMIRExprID,
    ty::{
        HMIRType, HMIRTypeID, HMIRTypeKind, PointerKind,
        aggregate::{HMIRTypeQualifiers, HMIRTypeTraits},
    },
};
use chl_log::{
    CHLResult,
    catalogue::{self, typecheck},
};
use chl_tokens::TokenRange;
use chl_util::identifier::CHLIdent;

use crate::{
    emit,
    env::function::{FnContext, LocalLoweringContext, RuntimeContext},
    eval::{
        EvalResult, coerce,
        control::exit::check_jump,
        eval,
        expr::require_nonsafe,
        flow::{self, Evaluation},
        types,
    },
    log::hmir_error,
    value::HMIRValue,
};

pub(crate) fn eval_label(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    name: &CHLIdent,
    statement: HMIRExprID,
) -> EvalResult<Evaluation<HMIRValue>> {
    let ctx = require_jumpable_context(context, span)?;
    let target = ctx.label(name);
    emit::runtime::flow::jump(context, target, span);
    emit::runtime::flow::switch_to(context, target);

    eval(context, body, statement)
}

pub(super) fn eval_goto(
    context: &mut LocalLoweringContext,
    span: &TokenRange,
    name: &CHLIdent,
) -> EvalResult<Evaluation<HMIRValue>> {
    let ctx = require_jumpable_context(context, span)?;
    let target = ctx.label(name);
    emit::runtime::flow::jump(context, target, span);

    flow::diverged()
}

pub(super) fn eval_indirect_goto(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    target: HMIRExprID,
) -> EvalResult<Evaluation<HMIRValue>> {
    require_nonsafe(context, span, "indirect jump")?;
    require_jumpable_context(context, span)?;

    let ty = void_ptr_type(context, true, span);
    let addr = eval(context, body, target)?.ready()?;
    let value = coerce::implicit::standard(context, addr, ty, span)?;
    emit::runtime::flow::indirect_jump(context, &value, span)?;

    flow::diverged()
}

pub(super) fn eval_label_address(
    context: &mut LocalLoweringContext,
    span: &TokenRange,
    function: Option<HMIRDefID>,
    name: &CHLIdent,
) -> EvalResult<Evaluation<HMIRValue>> {
    if function.is_none() && context.is_comptime() {
        let required = ("label address".into(), "a function".into());
        return Err(hmir_error(span, &typecheck::REQUIRED_CONTEXT, required).into());
    }
    let ty = void_ptr_type(context, false, span);
    Ok(Evaluation::Ready(emit::runtime::flow::label_address(
        context, function, name, ty, span,
    )?))
}

fn require_jumpable_context<'a>(
    context: &'a mut LocalLoweringContext,
    span: &TokenRange,
) -> CHLResult<&'a mut RuntimeContext> {
    match context.context() {
        FnContext::Comptime(_) => Err(hmir_error(
            span,
            &catalogue::mir::COMPTIME_INVALID_OPERATION,
            "'goto'".into(),
        )),
        FnContext::Runtime(runtime) if runtime.deferred() => {
            Err(hmir_error(span, &typecheck::DEFER_JUMP, "jump".into()))
        }
        FnContext::Runtime(_) => {
            check_jump(context, 0, span, "goto").map(|_| context.runtime_mut())
        }
    }
}

fn void_ptr_type(
    context: &mut LocalLoweringContext,
    constant: bool,
    span: &TokenRange,
) -> HMIRTypeID {
    let qualifiers = HMIRTypeQualifiers {
        constant,
        ..Default::default()
    };
    let void = types::realize_type(
        context.env_mut(),
        HMIRType::new(
            HMIRTypeKind::Void,
            qualifiers,
            HMIRTypeTraits::default(),
            span.clone(),
            None,
        ),
    );
    types::pointer(context.env_mut(), void, PointerKind::Standard, span)
}
