use crate::log::raw;
use crate::FunctionState;
use chl_log::catalogue::backend::OPERATION_FAILED;
use chl_log::CHLRawResult;
use cranelift::codegen::binemit::Reloc;
use cranelift::codegen::ir::{self, ArgumentPurpose, FuncRef, Signature};
use cranelift::codegen::isa::CallConv;
use cranelift_module::{FuncId, Linkage, Module, ModuleReloc, ModuleRelocTarget};
use cranelift_object::ObjectModule;

#[derive(Clone, Copy)]
pub(crate) struct SysVArgLayout {
    pub(crate) gprs: usize,
    pub(crate) xmms: u8,
    pub(crate) stack_bytes: u32,
}

impl SysVArgLayout {
    pub(crate) fn of(params: &[ir::AbiParam]) -> Self {
        let mut gprs = 0usize;
        let mut xmms = 0u8;
        let mut stack_bytes = 0u32;

        for param in params {
            if let ArgumentPurpose::StructArgument(size) = param.purpose {
                stack_bytes += size;
                continue;
            }

            let ty = param.value_type;
            if ty == ir::types::I128 {
                if gprs + 2 <= 6 {
                    gprs += 2;
                } else {
                    stack_bytes = align_up(stack_bytes, 16) + 16;
                }
                continue;
            }

            if ty.is_float() || ty.is_vector() {
                if xmms < 8 {
                    xmms += 1;
                } else {
                    let size = ty.bytes().max(8);
                    stack_bytes = align_up(stack_bytes, size) + size;
                }
            } else if gprs < 6 {
                gprs += 1;
            } else {
                stack_bytes = align_up(stack_bytes, 8) + 8;
            }
        }

        Self {
            gprs,
            xmms,
            stack_bytes,
        }
    }
}

pub(crate) fn needs_sysv_al_stub(module: &ObjectModule) -> bool {
    module.isa().name() == "x64" && module.target_config().default_call_conv == CallConv::SystemV
}

pub(crate) fn import_with_sig(
    context: &mut FunctionState,
    func_id: FuncId,
    sig: Signature,
) -> FuncRef {
    let func_ref = context
        .object_module
        .declare_func_in_func(func_id, context.builder.func);
    let sig_ref = context
        .builder
        .func
        .dfg
        .ext_funcs
        .get(func_ref)
        .unwrap()
        .signature;
    context.builder.func.dfg.signatures[sig_ref] = sig;
    func_ref
}

pub(crate) fn direct_stub(
    context: &mut FunctionState,
    target: FuncId,
    sig: &Signature,
) -> CHLRawResult<FuncId> {
    let layout = SysVArgLayout::of(&sig.params);
    let name = format!("__chl_vararg.direct.{}.{}", target.as_u32(), layout.xmms);
    if let Some(&id) = context.function_ids.get(&name) {
        return Ok(id);
    }

    let mut bytes = Vec::with_capacity(10);
    bytes.push(0xB8);
    bytes.extend_from_slice(&u32::from(layout.xmms).to_le_bytes());
    bytes.push(0xE9);
    bytes.extend_from_slice(&0u32.to_le_bytes());

    let relocs = [ModuleReloc {
        offset: 6,
        kind: Reloc::X86CallPLTRel4,
        name: ModuleRelocTarget::user(0, target.as_u32()),
        addend: -4,
    }];

    define_stub(context, name, &bytes, &relocs)
}

pub(crate) fn indirect_stub(
    context: &mut FunctionState,
    layout: SysVArgLayout,
) -> CHLRawResult<FuncId> {
    let (name, bytes) = if layout.gprs < 6 {
        let name = format!("__chl_vararg.indirect.reg.{}.{}", layout.gprs, layout.xmms);
        if let Some(&id) = context.function_ids.get(&name) {
            return Ok(id);
        }
        let mut bytes = Vec::with_capacity(8);
        bytes.push(0xB8);
        bytes.extend_from_slice(&u32::from(layout.xmms).to_le_bytes());
        match layout.gprs {
            0 => bytes.extend_from_slice(&[0xFF, 0xE7]),
            1 => bytes.extend_from_slice(&[0xFF, 0xE6]),
            2 => bytes.extend_from_slice(&[0xFF, 0xE2]),
            3 => bytes.extend_from_slice(&[0xFF, 0xE1]),
            4 => bytes.extend_from_slice(&[0x41, 0xFF, 0xE0]),
            5 => bytes.extend_from_slice(&[0x41, 0xFF, 0xE1]),
            _ => unreachable!(),
        }
        (name, bytes)
    } else {
        let disp = 8 + align_up(layout.stack_bytes, 8);
        let name = format!("__chl_vararg.indirect.stk.{}.{}", disp, layout.xmms);
        if let Some(&id) = context.function_ids.get(&name) {
            return Ok(id);
        }
        let mut bytes = Vec::with_capacity(12);
        bytes.push(0xB8);
        bytes.extend_from_slice(&u32::from(layout.xmms).to_le_bytes());
        bytes.extend_from_slice(&[0xFF, 0xA4, 0x24]);
        bytes.extend_from_slice(&disp.to_le_bytes());
        (name, bytes)
    };

    define_stub(context, name, &bytes, &[])
}

fn define_stub(
    context: &mut FunctionState,
    name: String,
    bytes: &[u8],
    relocs: &[ModuleReloc],
) -> CHLRawResult<FuncId> {
    let stub_sig = Signature::new(context.object_module.target_config().default_call_conv);
    let stub_id = context
        .object_module
        .declare_function(&name, Linkage::Local, &stub_sig)
        .map_err(|err| {
            raw(
                &OPERATION_FAILED,
                (format!("declare varargs stub {name}"), Some(err.to_string())),
            )
        })?;
    let alignment = u64::from(context.object_module.isa().function_alignment().preferred);
    context
        .object_module
        .define_function_bytes(stub_id, alignment, bytes, relocs)
        .map_err(|err| {
            raw(
                &OPERATION_FAILED,
                (format!("define varargs stub {name}"), Some(err.to_string())),
            )
        })?;
    context.function_ids.insert(name, stub_id);
    Ok(stub_id)
}

fn align_up(value: u32, align: u32) -> u32 {
    let rem = value % align;
    if rem == 0 {
        value
    } else {
        value + (align - rem)
    }
}
