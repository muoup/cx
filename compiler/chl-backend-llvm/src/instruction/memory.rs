use super::inst_num;
use crate::log::{LLVMError, LLVMResult};
use crate::typing::{any_to_basic_type, any_to_basic_val, bc_llvm_type};
use crate::{CodegenValue, FunctionState, GlobalState};
use chl_lmir::LMIRValue;
use chl_lmir::types::LMIRType;
use chl_log::catalogue::backend as catalogue;
use chl_util::identifier::CHLIdent;
use inkwell::AddressSpace;
use inkwell::intrinsics::Intrinsic;
use inkwell::types::{AnyTypeEnum, BasicType};
use inkwell::values::{AnyValue, AnyValueEnum, BasicValue};

pub(super) fn generate_allocate<'a, 'b>(
    function_state: &FunctionState<'a, 'b>,
    ty: &LMIRType,
    alignment: u32,
) -> LLVMResult<CodegenValue<'a>> {
    let basic_ty = function_state
        .context
        .i8_type()
        .array_type(usize::from(ty.size()) as u32);
    let previous_block = function_state
        .builder
        .get_insert_block()
        .unwrap_or_else(|| unreachable!("no LLVM insertion block while allocating memory"));
    let entry = function_state.get_block(&CHLIdent::from("entry"))?;
    function_state.builder.position_before(
        entry
            .get_first_instruction()
            .as_ref()
            .unwrap_or_else(|| unreachable!("LLVM entry block has no instruction")),
    );

    let value = function_state
        .builder
        .build_alloca(basic_ty, inst_num().as_str())
        .map_err(LLVMError::from_error)?;
    value
        .as_instruction()
        .unwrap_or_else(|| unreachable!("LLVM alloca did not produce an instruction"))
        .set_alignment(alignment)
        .map_err(LLVMError::from_error)?;
    function_state.builder.position_at_end(previous_block);

    Ok(CodegenValue::Value(value.as_any_value_enum()))
}

pub(super) fn generate_struct_access<'a, 'b>(
    function_state: &FunctionState<'a, 'b>,
    struct_: &LMIRValue,
    struct_type: &LMIRType,
    field_index: usize,
) -> LLVMResult<CodegenValue<'a>> {
    let struct_type = match bc_llvm_type(function_state.context, struct_type)? {
        AnyTypeEnum::StructType(struct_type) => struct_type,
        llvm_type => {
            return Err(LLVMError::new(
                &catalogue::ENTITY_REQUIREMENT,
                (
                    "struct access base".into(),
                    "a struct type".into(),
                    Some(format!("{llvm_type:?}")),
                ),
            ));
        }
    };
    let struct_ptr = function_state
        .get_value(struct_)?
        .get_value()?
        .into_pointer_value();
    let gep = function_state
        .builder
        .build_struct_gep(
            struct_type,
            struct_ptr,
            field_index as u32,
            inst_num().as_str(),
        )
        .map_err(LLVMError::from_error)?;
    Ok(CodegenValue::Value(gep.as_any_value_enum()))
}

pub(super) fn generate_store<'a, 'b>(
    global_state: &GlobalState<'a>,
    function_state: &FunctionState<'a, 'b>,
    memory: &LMIRValue,
    value: &LMIRValue,
    ty: &LMIRType,
    volatile: bool,
) -> LLVMResult<CodegenValue<'a>> {
    let codegen_value = function_state.get_value(value)?;
    let memory = function_state
        .get_value(memory)?
        .get_value()?
        .into_pointer_value();

    match codegen_value {
        CodegenValue::AggregateSlots(values) => {
            let usize_type = global_state.pointer_int_type;
            let base = function_state
                .builder
                .build_ptr_to_int(memory, usize_type, inst_num().as_str())
                .map_err(LLVMError::from_error)?;
            for (slot, value) in values {
                let offset = usize_type.const_int(slot.offset as u64, false);
                let ptr_int = function_state
                    .builder
                    .build_int_add(base, offset, inst_num().as_str())
                    .map_err(LLVMError::from_error)?;
                let field_ptr = function_state
                    .builder
                    .build_int_to_ptr(
                        ptr_int,
                        global_state.context.ptr_type(AddressSpace::from(0)),
                        inst_num().as_str(),
                    )
                    .map_err(LLVMError::from_error)?;
                let store = function_state
                    .builder
                    .build_store(field_ptr, value)
                    .map_err(LLVMError::from_error)?;
                store
                    .set_alignment(slot.ty.alignment().min(ty.alignment()).max(1))
                    .map_err(LLVMError::from_error)?;
                if volatile {
                    store.set_volatile(true).map_err(LLVMError::from_error)?;
                }
            }
        }
        CodegenValue::Value(any_value) => {
            let basic_value = any_to_basic_val(any_value)?;
            let store = function_state
                .builder
                .build_store(memory, basic_value)
                .map_err(LLVMError::from_error)?;
            store
                .set_alignment(ty.alignment())
                .map_err(LLVMError::from_error)?;
            if volatile {
                store.set_volatile(true).map_err(LLVMError::from_error)?;
            }
        }
        CodegenValue::Null => {}
    }

    Ok(CodegenValue::Null)
}

pub(super) fn generate_memcpy<'a, 'b>(
    global_state: &GlobalState<'a>,
    function_state: &FunctionState<'a, 'b>,
    dest: &LMIRValue,
    src: &LMIRValue,
    size: &LMIRValue,
    alignment: u32,
    volatile: bool,
) -> LLVMResult<CodegenValue<'a>> {
    let AnyValueEnum::PointerValue(src) = function_state.get_value(src)?.get_value()? else {
        return Err(LLVMError::new(
            &catalogue::ENTITY_REQUIREMENT,
            ("memcpy source".into(), "a pointer value".into(), None),
        ));
    };
    let dest = function_state
        .get_value(dest)?
        .get_value()?
        .into_pointer_value();
    let size = function_state
        .get_value(size)?
        .get_value()?
        .into_int_value();
    if volatile {
        let ptr_ty = global_state
            .context
            .ptr_type(AddressSpace::from(0))
            .as_basic_type_enum();
        let len_ty = size.get_type().as_basic_type_enum();
        let intrinsic = Intrinsic::find("llvm.memcpy").ok_or_else(|| {
            LLVMError::new(
                &catalogue::MISSING_ENTITY,
                ("llvm.memcpy intrinsic".into(), "LLVM".into()),
            )
        })?;
        let decl = intrinsic
            .get_declaration(&global_state.module, &[ptr_ty, ptr_ty, len_ty])
            .ok_or_else(|| {
                LLVMError::new(
                    &catalogue::MISSING_ENTITY,
                    ("llvm.memcpy declaration".into(), "LLVM module".into()),
                )
            })?;
        let is_volatile = global_state.context.bool_type().const_int(1, false);
        function_state
            .builder
            .build_call(
                decl,
                &[dest.into(), src.into(), size.into(), is_volatile.into()],
                "",
            )
            .map_err(LLVMError::from_error)?;
    } else {
        function_state
            .builder
            .build_memcpy(dest, alignment, src, alignment, size)
            .map_err(LLVMError::from_error)?;
    }
    Ok(CodegenValue::Null)
}

pub(super) fn generate_load<'a, 'b>(
    global_state: &GlobalState<'a>,
    function_state: &FunctionState<'a, 'b>,
    memory: &LMIRValue,
    ty: &LMIRType,
    volatile: bool,
) -> LLVMResult<CodegenValue<'a>> {
    let memory = function_state
        .get_value(memory)?
        .get_value()?
        .into_pointer_value();
    let loaded = function_state
        .builder
        .build_load(
            any_to_basic_type(bc_llvm_type(global_state.context, ty)?)?,
            memory,
            inst_num().as_str(),
        )
        .map_err(LLVMError::from_error)?;
    let inst = loaded
        .as_instruction_value()
        .unwrap_or_else(|| unreachable!("LLVM load did not produce an instruction"));
    inst.set_alignment(ty.alignment())
        .map_err(LLVMError::from_error)?;
    if volatile {
        inst.set_volatile(true).map_err(LLVMError::from_error)?;
    }
    Ok(CodegenValue::Value(loaded.as_any_value_enum()))
}

pub(super) fn generate_zero_memory<'a, 'b>(
    global_state: &GlobalState<'a>,
    function_state: &FunctionState<'a, 'b>,
    memory: &LMIRValue,
    ty: &LMIRType,
    volatile: bool,
) -> LLVMResult<CodegenValue<'a>> {
    let memory = function_state
        .get_value(memory)?
        .get_value()?
        .into_pointer_value();
    let zero = global_state.context.i8_type().const_zero();
    let size = global_state
        .pointer_int_type
        .const_int(usize::from(ty.size()) as u64, false);
    if volatile {
        let ptr_ty = global_state
            .context
            .ptr_type(AddressSpace::from(0))
            .as_basic_type_enum();
        let len_ty = global_state.pointer_int_type.as_basic_type_enum();
        let intrinsic = Intrinsic::find("llvm.memset").ok_or_else(|| {
            LLVMError::new(
                &catalogue::MISSING_ENTITY,
                ("llvm.memset intrinsic".into(), "LLVM".into()),
            )
        })?;
        let decl = intrinsic
            .get_declaration(&global_state.module, &[ptr_ty, len_ty])
            .ok_or_else(|| {
                LLVMError::new(
                    &catalogue::MISSING_ENTITY,
                    ("llvm.memset declaration".into(), "LLVM module".into()),
                )
            })?;
        let is_volatile = global_state.context.bool_type().const_int(1, false);
        function_state
            .builder
            .build_call(
                decl,
                &[memory.into(), zero.into(), size.into(), is_volatile.into()],
                "",
            )
            .map_err(LLVMError::from_error)?;
    } else {
        function_state
            .builder
            .build_memset(memory, ty.alignment(), zero, size)
            .map_err(LLVMError::from_error)?;
    }
    Ok(CodegenValue::Null)
}
