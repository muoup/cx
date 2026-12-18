use chl_hmir::{HMIRDefID, ty::HMIRTypeID};
use chl_log::CHLResult;
use chl_mir::{MIRBasicBlockID, MIRBlockTarget, MIRInstructionKind};
use chl_tokens::TokenRange;
use chl_util::identifier::CHLIdent;

use crate::{
    emit::runtime,
    env::function::{LocalLoweringContext, runtime::RuntimeSink},
    lower::types::lower_prototype,
    value::{
        HMIRValue,
        address::{Addressable, HMIRAddress},
        immediate::HMIRImmValue,
    },
};

pub fn block(context: &mut LocalLoweringContext, name: &str) -> MIRBasicBlockID {
    match context.runtime_mut().sink_mut() {
        RuntimeSink::Emit(builder) => builder.add_block(Some(CHLIdent::new(name))),
        RuntimeSink::Unevaluated { next_block, .. } => {
            let id = MIRBasicBlockID::new(*next_block);
            *next_block += 1;
            id
        }
    }
}

pub fn current_block(context: &LocalLoweringContext) -> MIRBasicBlockID {
    match context.runtime().sink() {
        RuntimeSink::Emit(builder) => builder.current_block(),
        RuntimeSink::Unevaluated { current_block, .. } => *current_block,
    }
}

pub fn is_reachable(context: &LocalLoweringContext) -> bool {
    match context.runtime().sink() {
        RuntimeSink::Emit(builder) => builder.current_block_reachable(),
        RuntimeSink::Unevaluated { .. } => false,
    }
}

pub fn enter_unreachable(context: &mut LocalLoweringContext) {
    if context.runtime().is_emitting() {
        let block = block(context, "unreachable");
        switch_to(context, block);
    }
}

pub fn switch_to(context: &mut LocalLoweringContext, block: MIRBasicBlockID) {
    let runtime = context.runtime_mut();

    match runtime.sink_mut() {
        RuntimeSink::Emit(builder) => builder.switch_to(block),
        RuntimeSink::Unevaluated { current_block, .. } => *current_block = block,
    }
    runtime.resume();
}

pub fn jump(context: &mut LocalLoweringContext, target: MIRBasicBlockID, span: &TokenRange) {
    let target = MIRBlockTarget::new(target);
    context
        .runtime_mut()
        .emit(MIRInstructionKind::Jump { target }, span.clone())
}

pub fn branch(
    context: &mut LocalLoweringContext,
    cond: &HMIRValue,
    true_target: MIRBasicBlockID,
    false_target: MIRBasicBlockID,
    span: &TokenRange,
) -> CHLResult<()> {
    if !context.runtime().is_emitting() {
        context.runtime_mut().terminate();
        return Ok(());
    }
    let cond = runtime::value(context, cond, span)?;
    let branch = MIRInstructionKind::Branch {
        cond,
        true_target: MIRBlockTarget::new(true_target),
        false_target: MIRBlockTarget::new(false_target),
    };

    context.runtime_mut().emit(branch, span.clone());
    Ok(())
}

pub fn case_branch(
    context: &mut LocalLoweringContext,
    value: &HMIRValue,
    signed: bool,
    cases: Vec<(i128, MIRBasicBlockID)>,
    default: Option<MIRBasicBlockID>,
    span: &TokenRange,
) -> CHLResult<()> {
    if !context.runtime().is_emitting() {
        context.runtime_mut().terminate();
        return Ok(());
    }
    let value = runtime::value(context, value, span)?;
    let branch = MIRInstructionKind::CaseBranch {
        value,
        signed,
        cases: cases
            .into_iter()
            .map(|(v, block)| (v, MIRBlockTarget::new(block)))
            .collect(),
        default: default.map(MIRBlockTarget::new),
    };
    context.runtime_mut().emit(branch, span.clone());
    Ok(())
}

pub fn indirect_jump(
    context: &mut LocalLoweringContext,
    address: &HMIRValue,
    span: &TokenRange,
) -> CHLResult<()> {
    if !context.runtime().is_emitting() {
        context.runtime_mut().terminate();
        return Ok(());
    }
    let address = runtime::value(context, address, span)?;
    let targets = context
        .runtime()
        .builder()
        .address_labels()
        .iter()
        .map(|(_, block)| MIRBlockTarget::new(*block))
        .collect();
    let jump = MIRInstructionKind::IndirectJump { address, targets };
    context.runtime_mut().emit(jump, span.clone());
    Ok(())
}

pub fn label_address(
    context: &mut LocalLoweringContext,
    function: Option<HMIRDefID>,
    name: &CHLIdent,
    ty: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    if context.is_runtime() && !context.runtime().is_emitting() {
        return Ok(HMIRValue::new(ty, runtime::register(context, ty, span)?));
    }
    let prototype = match function {
        Some(def) => lower_prototype(context.env_mut(), def, span)?,
        None => context.runtime().builder().prototype().clone(),
    };
    let function = context.env_mut().module_mut().declare_function(prototype);
    let label = Addressable::Label {
        function,
        label: name.clone(),
    };
    Ok(HMIRValue::new(
        ty,
        HMIRImmValue::Address(HMIRAddress::new(label, 0)),
    ))
}

pub fn ret(
    context: &mut LocalLoweringContext,
    value: Option<&HMIRValue>,
    span: &TokenRange,
) -> CHLResult<()> {
    if !context.runtime().is_emitting() {
        context.runtime_mut().terminate();
        return Ok(());
    }
    let value = value
        .map(|value| runtime::value(context, value, span))
        .transpose()?;
    context
        .runtime_mut()
        .emit(MIRInstructionKind::Return { value }, span.clone());
    Ok(())
}

pub fn unreachable(context: &mut LocalLoweringContext, span: &TokenRange) {
    context
        .runtime_mut()
        .emit(MIRInstructionKind::Unreachable, span.clone());
}

pub fn call(
    context: &mut LocalLoweringContext,
    callee: &HMIRValue,
    args: &[HMIRValue],
    result: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    if !context.runtime().is_emitting() {
        return Ok(HMIRValue::new(
            result,
            runtime::register(context, result, span)?,
        ));
    }
    let callee = runtime::value(context, callee, span)?;
    let args = args
        .iter()
        .map(|arg| runtime::value(context, arg, span))
        .collect::<CHLResult<_>>()?;

    let out = runtime::register(context, result, span)?;
    let mir_out = context.runtime().register(out);

    context.runtime_mut().emit(
        MIRInstructionKind::Call {
            out: Some(mir_out),
            callee,
            args,
        },
        span.clone(),
    );

    Ok(HMIRValue::new(result, out))
}
