use chl_hmir::{
    HMIRBodyContext, HMIRDefID,
    expr::HMIRExprID,
    ty::{HMIRType, HMIRTypeID, HMIRTypeKind, PointerKind, aggregate::HMIRTypeSemantics},
};
use chl_log::{
    CHLResult,
    catalogue::{self, typecheck},
};
use chl_mir::{MIRBlockTarget, MIRInstructionKind};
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
    lower::types::lower_prototype,
    value::{
        HMIRValue,
        address::{Addressable, HMIRAddress},
        immediate::HMIRImmValue,
    },
};

pub(crate) fn eval_label(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    name: &CHLIdent,
    statement: HMIRExprID,
) -> EvalResult<Evaluation<HMIRValue>> {
    let evaluated = !context.is_unevaluated();
    let ctx = require_jumpable_context(context, span)?;

    if evaluated {
        let target = ctx.label(name);
        emit::runtime::flow::jump(context, target, span);
        emit::runtime::flow::switch_to(context, target);
    }

    eval(context, body, statement)
}

pub(super) fn eval_goto(
    context: &mut LocalLoweringContext,
    span: &TokenRange,
    name: &CHLIdent,
) -> EvalResult<Evaluation<HMIRValue>> {
    let evaluated = !context.is_unevaluated();
    let ctx = require_jumpable_context(context, span)?;

    if evaluated {
        let target = ctx.label(name);
        emit::runtime::flow::jump(context, target, span);
    }

    flow::diverged()
}

pub(super) fn eval_indirect_goto(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    target: HMIRExprID,
) -> EvalResult<Evaluation<HMIRValue>> {
    let evaluated = context.is_unevaluated();

    require_nonsafe(context, span, "indirect jump")?;
    require_jumpable_context(context, span)?;

    if evaluated {
        let ty = void_ptr_type(context, true, span);
        let addr = eval(context, body, target)?.ready()?;

        let value = coerce::implicit::standard(context, addr, ty, span)?;

        let address = emit::runtime::value(context, &value, span)?;
        let builder = context.runtime().builder();
        let targets = builder
            .address_labels()
            .iter()
            .map(|(_, block)| MIRBlockTarget::new(*block))
            .collect();
        
        let jump = MIRInstructionKind::IndirectJump { address, targets };
        context.runtime_mut().emit(jump, span.clone());
    }

    flow::diverged()
}

pub(super) fn eval_label_address(
    context: &mut LocalLoweringContext,
    span: &TokenRange,
    function: Option<HMIRDefID>,
    name: &CHLIdent,
) -> EvalResult<Evaluation<HMIRValue>> {
    let prototype = match (function, context.context()) {
        (Some(def), _) => lower_prototype(context.env_mut(), def, span)?,
        (None, FnContext::Runtime(runtime)) => runtime.builder().prototype().clone(),
        (None, FnContext::Comptime(_)) => {
            let required = ("label address".into(), "a function".into());
            return Err(hmir_error(span, &typecheck::REQUIRED_CONTEXT, required).into());
        }
    };
    let function = context.env_mut().module_mut().declare_function(prototype);
    let ty = void_ptr_type(context, false, span);
    let label = Addressable::Label {
        function,
        label: name.clone(),
    };
    Ok(Evaluation::Ready(HMIRValue::new(
        ty,
        HMIRImmValue::Address(HMIRAddress::new(label, 0)),
    )))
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
    let semantics = HMIRTypeSemantics {
        constant,
        ..Default::default()
    };
    let void = context.env_mut().resolver_mut().realize_type(HMIRType::new(
        HMIRTypeKind::Void,
        semantics,
        span.clone(),
        None,
    ));
    types::pointer(context.env_mut(), void, PointerKind::Standard, span)
}
