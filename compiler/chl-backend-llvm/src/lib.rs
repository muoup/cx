use crate::attributes::*;
use crate::log::{LLVMError, LLVMResult};
use crate::typing::{
    any_to_basic_type, any_to_basic_val, apply_llvm_parameter_attributes, bc_llvm_prototype,
    bc_llvm_type, convert_linkage,
};
use chl_lmir::{
    ElementID, LMIRABISlot, LMIRBasicBlock, LMIRBlockID, LMIRBlockTarget, LMIRFunction,
    LMIRFunctionMap, LMIRFunctionPrototype, LMIRFunctionSignature, LMIRRegister, LMIRReturnABI,
    LMIRUnit, LMIRValue,
};
use chl_log::CHLResult;
use chl_log::catalogue::backend as catalogue;
use chl_compile_config::{
    ArchitectureConfig, CodeModel as TargetCodeModel, CompilationFlags, CompilerConfig,
    OptimizationLevel, RelocModel as TargetRelocModel,
};
use chl_util::identifier::CHLIdent;
use inkwell::AddressSpace;
use inkwell::attributes::AttributeLoc;
use inkwell::builder::Builder;
use inkwell::context::Context;
use inkwell::module::Module;
use inkwell::passes::PassBuilderOptions;
use inkwell::targets::{
    CodeModel, FileType, InitializationConfig, RelocMode, Target, TargetMachine,
};
use inkwell::types::{BasicType, FunctionType, IntType};
use inkwell::values::{
    AnyValue, AnyValueEnum, BasicValueEnum, FunctionValue, GlobalValue, PhiValue,
};

use crate::globals::{declare_global_variable, define_global_variable, has_block_address};
use crate::instruction::reset_num;
use chl_util::format::{dump_data, dumps_enabled};
use inkwell::basic_block::BasicBlock;
use std::cell::Cell;
use rustc_hash::FxHashMap;

mod arithmetic;
mod attributes;
mod globals;
mod instruction;
mod log;
mod routines;
pub(crate) mod typing;

pub(crate) struct GlobalState<'a> {
    architecture: &'a ArchitectureConfig,
    flags: &'a CompilationFlags,
    module: Module<'a>,
    context: &'a Context,
    pointer_int_type: IntType<'a>,

    globals: Vec<GlobalValue<'a>>,

    functions: FxHashMap<String, FunctionType<'a>>,
    function_map: &'a LMIRFunctionMap,
}

pub(crate) struct FunctionState<'a, 'b> {
    context: &'a Context,
    function_value: &'b FunctionValue<'a>,

    current_function: CHLIdent,
    signature: LMIRFunctionSignature,

    builder: Builder<'a>,
    block_map: FxHashMap<LMIRBlockID, BasicBlock<'a>>,
    value_map: FxHashMap<LMIRValue, CodegenValue<'a>>,
    block_params: FxHashMap<LMIRBlockID, Vec<(LMIRRegister, PhiValue<'a>)>>,
    assert_fail: Cell<Option<(BasicBlock<'a>, PhiValue<'a>)>>,
}

impl<'a> FunctionState<'a, '_> {
    pub(crate) fn get_value(&self, val: &LMIRValue) -> LLVMResult<CodegenValue<'a>> {
        match val {
            LMIRValue::ParameterRef(index) => {
                let param_val = self
                    .function_value
                    .get_nth_param(*index)
                    .ok_or_else(|| {
                        LLVMError::new(
                            &catalogue::INDEX_BOUNDS,
                            (
                                format!("parameter of function '{}'", self.current_function),
                                format!("{}", index),
                            ),
                        )
                    })?
                    .as_any_value_enum();

                Ok(CodegenValue::Value(param_val))
            }

            LMIRValue::IntImmediate { val, ty } => {
                let int_type = bc_llvm_type(self.context, ty)?;
                let int_val = int_type
                    .into_int_type()
                    .const_int(*val as u64, true)
                    .as_any_value_enum();

                Ok(CodegenValue::Value(int_val))
            }

            LMIRValue::FloatImmediate { val, ty } => {
                let float_type = bc_llvm_type(self.context, ty)?;
                let float_val = float_type
                    .into_float_type()
                    .const_float(val.into())
                    .as_any_value_enum();

                Ok(CodegenValue::Value(float_val))
            }


            LMIRValue::BlockAddress { function, block } => {
                let address = (function == &self.current_function)
                    .then(|| self.get_block(block))
                    .transpose()?
                    // SAFETY: the address is only ever the operand of an indirect branch.
                    .and_then(|block| unsafe { block.get_address() })
                    .ok_or_else(|| {
                        LLVMError::new(
                            &catalogue::MISSING_ENTITY,
                            (
                                format!("block '{block}' of function '{function}'"),
                                format!("function '{}'", self.current_function),
                            ),
                        )
                    })?;

                Ok(CodegenValue::Value(address.as_any_value_enum()))
            }

            LMIRValue::Register { .. } | LMIRValue::Global(..) => {
                self.value_map.get(val).cloned().ok_or_else(|| {
                    LLVMError::new(
                        &catalogue::MISSING_ENTITY,
                        (format!("value '{val}'"), "LLVM value map".into()),
                    )
                })
            }

            LMIRValue::NULL => Ok(CodegenValue::Null),
        }
    }

    pub(crate) fn get_block(&self, block_id: &LMIRBlockID) -> LLVMResult<BasicBlock<'a>> {
        self.block_map.get(block_id).copied().ok_or_else(|| {
            LLVMError::new(
                &catalogue::MISSING_ENTITY,
                (format!("block '{block_id}'"), "LLVM block map".into()),
            )
        })
    }

    pub(crate) fn add_block_arguments(
        &self,
        target: &LMIRBlockTarget,
        predecessor: BasicBlock<'a>,
    ) -> LLVMResult<()> {
        let params = self.block_params.get(&target.block).ok_or_else(|| {
            LLVMError::new(
                &catalogue::MISSING_ENTITY,
                (
                    format!("block parameters for '{}'", target.block),
                    "LLVM block map".into(),
                ),
            )
        })?;
        if params.len() != target.args.len() {
            return Err(LLVMError::new(
                &catalogue::ARGUMENT_COUNT,
                (
                    format!("LMIR edge to '{}'", target.block),
                    format!("{}", params.len()),
                    format!("{}", target.args.len()),
                ),
            ));
        }

        for ((_, phi), argument) in params.iter().zip(&target.args) {
            let value = self.get_value(argument)?.as_basic_value()?;
            phi.add_incoming(&[(&value, predecessor)]);
        }
        Ok(())
    }
}

#[derive(Debug, Clone)]
pub(crate) enum CodegenValue<'a> {
    Value(AnyValueEnum<'a>),
    AggregateSlots(Vec<(LMIRABISlot, BasicValueEnum<'a>)>),
    Null,
}

impl<'a> CodegenValue<'a> {
    pub fn get_value(&self) -> LLVMResult<AnyValueEnum<'a>> {
        match self {
            CodegenValue::Value(value) => Ok(*value),

            _ => Err(LLVMError::new(
                &catalogue::ENTITY_REQUIREMENT,
                (
                    "LLVM value".into(),
                    "a scalar value".into(),
                    Some(format!("{:?}", self)),
                ),
            )),
        }
    }

    pub fn as_basic_value(&self) -> LLVMResult<BasicValueEnum<'a>> {
        match self {
            CodegenValue::Value(value) => any_to_basic_val(*value),
            CodegenValue::AggregateSlots(_) | CodegenValue::Null => Err(LLVMError::new(
                &catalogue::ENTITY_REQUIREMENT,
                (
                    "LLVM value".into(),
                    "a basic LLVM value".into(),
                    Some(format!("{:?}", self)),
                ),
            )),
        }
    }
}

pub fn lmir_aot_codegen(
    bytecode: &LMIRUnit,
    output_path: &str,
    config: &CompilerConfig,
) -> CHLResult<Vec<u8>> {
    let context = Context::create();
    Target::initialize_native(&InitializationConfig::default()).map_err(LLVMError::from_error)?;

    let triple = TargetMachine::get_default_triple();
    let target = Target::from_triple(&triple).map_err(LLVMError::from_error)?;
    let (pass_manager_str, inkwell_optimization_level) = match config.optimization_level {
        OptimizationLevel::O0 => ("default<O0>", inkwell::OptimizationLevel::None),
        OptimizationLevel::O1 => ("default<O1>", inkwell::OptimizationLevel::Less),
        OptimizationLevel::O2 => ("default<O2>", inkwell::OptimizationLevel::Default),
        OptimizationLevel::O3 => ("default<O3>", inkwell::OptimizationLevel::Aggressive),
        OptimizationLevel::Osize => ("default<Os>", inkwell::OptimizationLevel::Default),
        OptimizationLevel::Ofast => ("default<O3>", inkwell::OptimizationLevel::Aggressive),
    };
    let reloc_mode = match config.flags.reloc_model.unwrap_or_default() {
        TargetRelocModel::Default | TargetRelocModel::Pic => RelocMode::PIC,
        TargetRelocModel::Static => RelocMode::Static,
        TargetRelocModel::DynamicNoPic => RelocMode::DynamicNoPic,
    };
    let code_model = match config.flags.code_model.unwrap_or_default() {
        TargetCodeModel::Default => CodeModel::Default,
        TargetCodeModel::Small => CodeModel::Small,
        TargetCodeModel::Kernel => CodeModel::Kernel,
        TargetCodeModel::Medium => CodeModel::Medium,
        TargetCodeModel::Large => CodeModel::Large,
    };
    let target_machine = target
        .create_target_machine(
            &triple,
            "generic",
            &config.flags.target_features.join(","),
            inkwell_optimization_level,
            reloc_mode,
            code_model,
        )
        .ok_or_else(|| {
            LLVMError::new(
                &catalogue::OPERATION_FAILED,
                ("create LLVM target machine".into(), None),
            )
        })?;
    let target_data = target_machine.get_target_data();
    let pointer_size = target_data.get_pointer_byte_size(None) as usize;
    let pointer_alignment =
        target_data.get_abi_alignment(&context.ptr_type(AddressSpace::from(0))) as usize;
    if bytecode.architecture.pointer_size() != pointer_size
        || bytecode.architecture.pointer_alignment() != pointer_alignment
    {
        return Err(LLVMError::new(
            &catalogue::TARGET_LAYOUT,
            (
                "LLVM".into(),
                "pointer size/alignment".into(),
                format!(
                    "{}/{}",
                    bytecode.architecture.pointer_size(),
                    bytecode.architecture.pointer_alignment()
                ),
                format!("{pointer_size}/{pointer_alignment}"),
            ),
        )
        .complete("LMIR and LLVM target configurations disagree"));
    }

    let module = context.create_module(output_path);
    module.set_triple(&triple);
    module.set_data_layout(&target_data.get_data_layout());

    let mut global_state = GlobalState {
        architecture: &bytecode.architecture,
        flags: &config.flags,
        module,
        context: &context,
        pointer_int_type: context.ptr_sized_int_type(&target_data, None),

        globals: Vec::new(),
        functions: FxHashMap::default(),

        function_map: &bytecode.fn_map,
    };

    for prototypes in global_state.function_map.values() {
        cache_prototype(&mut global_state, prototypes)?;
    }

    for global in bytecode.global_vars.iter() {
        declare_global_variable(&mut global_state, global)?;
    }

    // A block address can only be formed once its block exists, so the globals initialized with
    // one are defined after the functions.
    let (after_functions, before_functions): (Vec<_>, Vec<_>) = bytecode
        .global_vars
        .iter()
        .enumerate()
        .partition(|(_, global)| has_block_address(global));

    for (index, global) in before_functions {
        define_global_variable(&mut global_state, index, global)?;
    }

    for func in bytecode.fn_defs.iter() {
        fn_aot_codegen(func, &global_state)?;
    }

    for (index, global) in after_functions {
        define_global_variable(&mut global_state, index, global)?;
    }

    if let Err(error) = global_state.module.verify() {
        if dumps_enabled() {
            dump_data(&global_state.module.print_to_string().to_string_lossy());
        }
        return Err(LLVMError::from_error(error).into());
    }
    global_state
        .module
        .run_passes(
            pass_manager_str,
            &target_machine,
            PassBuilderOptions::create(),
        )
        .map_err(LLVMError::from_error)?;

    if dumps_enabled() && !output_path.contains("std/") {
        dump_data(&format!(
            "{}",
            global_state.module.print_to_string().to_string_lossy()
        ));
    }

    let buff = target_machine
        .write_to_memory_buffer(&global_state.module, FileType::Object)
        .map_err(LLVMError::from_error)?;

    Ok(buff.as_slice().to_vec())
}

fn fn_aot_codegen(bytecode: &LMIRFunction, global_state: &GlobalState) -> LLVMResult<()> {
    reset_num();

    let func_val = global_state
        .module
        .get_function(bytecode.prototype.name.as_str())
        .ok_or_else(|| {
            LLVMError::new(
                &catalogue::MISSING_ENTITY,
                (
                    format!("function '{}'", bytecode.prototype.name),
                    "LLVM module".into(),
                ),
            )
        })?;
    let builder = global_state.context.create_builder();

    let mut function_state = FunctionState {
        context: global_state.context,
        function_value: &func_val,

        current_function: bytecode.prototype.name.clone(),
        signature: bytecode.prototype.signature.clone(),

        builder,
        block_map: FxHashMap::default(),
        value_map: FxHashMap::default(),
        block_params: FxHashMap::default(),
        assert_fail: Cell::new(None),
    };

    for (i, global) in global_state.globals.iter().enumerate() {
        function_state.value_map.insert(
            LMIRValue::Global(i as ElementID),
            CodegenValue::Value(global.as_pointer_value().as_any_value_enum()),
        );
    }

    let entry = global_state.context.append_basic_block(func_val, "entry");
    function_state
        .block_map
        .insert(CHLIdent::from("entry"), entry);

    for block in &bytecode.blocks {
        let llvm_block = global_state
            .context
            .append_basic_block(func_val, block.id.as_str());
        function_state
            .block_map
            .insert(block.id.clone(), llvm_block);
    }

    for block in &bytecode.blocks {
        let llvm_block = function_state.get_block(&block.id)?;
        function_state.builder.position_at_end(llvm_block);

        let mut params = Vec::with_capacity(block.params.len());
        for parameter in &block.params {
            let llvm_type = if parameter.ty.is_memory_resident() {
                global_state
                    .context
                    .ptr_type(AddressSpace::from(0))
                    .as_basic_type_enum()
            } else {
                any_to_basic_type(bc_llvm_type(global_state.context, &parameter.ty)?)?
            };
            let phi = function_state
                .builder
                .build_phi(
                    llvm_type,
                    &format!("block_param_{}", parameter.register.name),
                )
                .map_err(LLVMError::from_error)?;
            function_state.value_map.insert(
                LMIRValue::Register {
                    register: parameter.register.clone(),
                    ty: parameter.ty.clone(),
                },
                CodegenValue::Value(phi.as_basic_value().as_any_value_enum()),
            );
            params.push((parameter.register.clone(), phi));
        }
        function_state.block_params.insert(block.id.clone(), params);
    }

    let first_block = bytecode.blocks.first().ok_or_else(|| {
        LLVMError::new(
            &catalogue::MISSING_ENTITY,
            (
                format!("blocks for function '{}'", bytecode.prototype.name),
                "LMIR function".into(),
            ),
        )
    })?;

    function_state.builder.position_at_end(entry);
    function_state
        .builder
        .build_unconditional_branch(function_state.get_block(&first_block.id)?)
        .map_err(LLVMError::from_error)?;

    for block in bytecode.blocks.iter() {
        codegen_block(global_state, &mut function_state, &block.id, block)?;
    }

    Ok(())
}

fn codegen_block<'a, 'b>(
    global_state: &GlobalState<'a>,
    function_state: &mut FunctionState<'a, 'b>,
    block_id: &LMIRBlockID,
    block: &LMIRBasicBlock,
) -> LLVMResult<()> {
    let block_val = function_state.get_block(block_id)?;
    function_state.builder.position_at_end(block_val);

    for inst in block.body.iter() {
        let value = instruction::generate_instruction(global_state, function_state, inst)?;

        if let Some(result_reg) = &inst.result {
            let bc_reg = LMIRValue::Register {
                register: result_reg.clone(),
                ty: inst.value_type.clone(),
            };

            function_state.value_map.insert(bc_reg, value.clone());
        }

        if inst.kind.is_block_terminating() {
            break;
        }
    }

    Ok(())
}

fn cache_prototype<'a>(
    global_state: &mut GlobalState<'a>,
    prototype: &'a LMIRFunctionPrototype,
) -> LLVMResult<()> {
    let llvm_prototype = bc_llvm_prototype(global_state, prototype)?;

    let func = global_state.module.add_function(
        prototype.name.as_str(),
        llvm_prototype,
        Some(convert_linkage(prototype.linkage)),
    );

    if let Some(section) = prototype.section.as_deref() {
        func.set_section(Some(section));
    } else {
        func.set_section(Some(&format!(".text.{}", prototype.name)));
    }

    if global_state.flags.no_red_zone {
        func.add_attribute(
            AttributeLoc::Function,
            global_state.context.create_string_attribute("no-red-zone", ""),
        );
    }
    if global_state.flags.freestanding {
        func.add_attribute(
            AttributeLoc::Function,
            global_state.context.create_string_attribute("no-builtins", ""),
        );
    }

    let signature = prototype.signature();
    apply_llvm_parameter_attributes(
        global_state.context,
        global_state.architecture,
        &func,
        signature,
    )?;

    if let LMIRReturnABI::IndirectSret { alignment } = &signature.return_abi {
        let pointee = bc_llvm_type(global_state.context, &signature.return_type)?;
        func.add_attribute(
            AttributeLoc::Param(0),
            attr_sret(global_state.context, pointee),
        );
        func.add_attribute(
            AttributeLoc::Param(0),
            attr_alignment(global_state.context, *alignment),
        );
    }
    global_state
        .functions
        .insert(prototype.name.to_string(), func.get_type());

    Ok(())
}
