use crate::value_type::get_cranelift_abi_type;
use crate::varargs;
use crate::{CodegenValue, FunctionState};
use cranelift::codegen::ir;
use cranelift::codegen::ir::{ArgumentPurpose, FuncRef, Inst};
use cranelift::prelude::{Signature, Value};
use cranelift_module::{FuncId, Module};
use cranelift_object::ObjectModule;
use chl_lmir::{LMIRFunctionSignature, LMIRParameterABI, LMIRReturnABI, LMIRValue};
use chl_log::CHLRawResult;

pub(crate) fn prepare_function_sig(
    object_module: &mut ObjectModule,
    signature: &LMIRFunctionSignature,
) -> CHLRawResult<Signature> {
    let mut sig = Signature::new(object_module.target_config().default_call_conv);

    match &signature.return_abi {
        LMIRReturnABI::Void => {}
        LMIRReturnABI::Direct { slots } => {
            for slot in slots {
                sig.returns.push(get_cranelift_abi_type(&slot.ty)?);
            }
        }
        LMIRReturnABI::IndirectSret { .. } => {}
    }

    if let LMIRReturnABI::IndirectSret { .. } = &signature.return_abi {
        sig.params.push(ir::AbiParam::special(
            object_module.target_config().pointer_type(),
            ArgumentPurpose::StructReturn,
        ));
    }

    for param in signature.params.iter() {
        match &param.abi {
            LMIRParameterABI::Direct { slots } => {
                for slot in slots {
                    sig.params.push(get_cranelift_abi_type(&slot.ty)?);
                }
            }
            LMIRParameterABI::Indirect { .. } => sig.params.push(ir::AbiParam::new(
                object_module.target_config().pointer_type(),
            )),
            LMIRParameterABI::ByValue { .. } => {
                let stack_alignment = object_module.target_config().pointer_type().bytes() as usize;
                let size = usize::from(param.ty.size())
                    .div_ceil(stack_alignment)
                    .saturating_mul(stack_alignment);
                sig.params.push(ir::AbiParam::special(
                    object_module.target_config().pointer_type(),
                    ArgumentPurpose::StructArgument(size as u32),
                ));
            }
        }
    }

    Ok(sig)
}

pub(crate) fn prepare_method_call<'a>(
    context: &'a mut FunctionState,
    func: &LMIRValue,
    args: &'a [LMIRValue],
) -> CHLRawResult<(CodegenValue, Vec<Value>)> {
    let val = context.get_value(func)?;
    let params = prepare_parameters(context, args)?;

    Ok((val, params))
}

pub(crate) fn prepare_parameters<'a>(
    context: &'a mut FunctionState,
    args: &'a [LMIRValue],
) -> CHLRawResult<Vec<Value>> {
    let mut params = Vec::new();
    for arg in args {
        match context.get_value(arg)? {
            CodegenValue::Value(value) => params.push(value),
            CodegenValue::Aggregate(values) => params.extend(values),
            CodegenValue::AggregateSlots(values) => {
                params.extend(values.into_iter().map(|(_, value)| value))
            }
            CodegenValue::Null => {}
        }
    }
    Ok(params)
}

pub(crate) fn get_method_return(
    context: &FunctionState,
    signature: &LMIRFunctionSignature,
    inst: Inst,
) -> CodegenValue {
    let results = context.builder.inst_results(inst);
    match results {
        [] => CodegenValue::Null,
        [value] => CodegenValue::Value(*value),
        values => match &signature.return_abi {
            LMIRReturnABI::Direct { slots } => CodegenValue::AggregateSlots(
                slots.iter().cloned().zip(values.iter().copied()).collect(),
            ),
            _ => CodegenValue::Aggregate(values.to_vec()),
        },
    }
}

pub(crate) fn get_func_ref(
    context: &mut FunctionState,
    func_id: FuncId,
    signature: &LMIRFunctionSignature,
    args: &[Value],
) -> CHLRawResult<FuncRef> {
    if !signature.var_args {
        return Ok(context
            .object_module
            .declare_func_in_func(func_id, context.builder.func));
    }

    let mut sig = prepare_function_sig(context.object_module, signature)?;

    for arg in &args[signature.expanded_param_count()..] {
        let arg_type = context.builder.func.dfg.value_type(*arg);
        sig.params.push(ir::AbiParam::new(arg_type));
    }

    let target = if varargs::needs_sysv_al_stub(context.object_module) {
        varargs::direct_stub(context, func_id, &sig)?
    } else {
        func_id
    };

    Ok(varargs::import_with_sig(context, target, sig))
}
