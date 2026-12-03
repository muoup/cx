use crate::lowering::memory;
use chl_lmir::types::LMIRType;
use chl_lmir::{LMIRBasicBlock, LMIRBlockTarget, LMIRInstruction, LMIRInstructionKind};
use chl_mir::ty::interface::MTRegistry;
use chl_mir::{
    MIRInstruction, MIRInstructionKind, MIRIntType, MIRStoreBitfield, MIRTypeKind, MIRValue,
};
use chl_util::identifier::CHLIdent;

use crate::context::FunctionContext;

use super::{calls, intrinsics, lifts, values};

pub(super) fn lower_instruction(
    context: &mut FunctionContext<'_, '_>,
    instruction: &MIRInstruction,
) {
    match &instruction.kind {
        MIRInstructionKind::RequireLive { .. }
        | MIRInstructionKind::Initialize { .. }
        | MIRInstructionKind::Invalidate { .. }
        | MIRInstructionKind::BindLifetime { .. } => {}
        MIRInstructionKind::Lift { out, source, .. } => lifts::lower(context, *out, source),
        MIRInstructionKind::Store {
            target,
            value,
            ty,
            bitfield: Some(MIRStoreBitfield::Source(access)),
        } => {
            let MIRValue::Indirect {
                value: reference,
                ..
            } = value
            else {
                unreachable!("a bitfield load reads through a reference")
            };
            let unit = values::read(context, reference);
            let value = values::read_bitfield(context, unit, *ty, access);
            values::write_target(context, target, value, Some(*ty));
        }
        MIRInstructionKind::Store {
            target,
            value,
            ty,
            bitfield: Some(MIRStoreBitfield::Target(access)),
        } => {
            let source = values::read(context, value);
            let address = values::target_address(context, target);
            values::write_bitfield(
                context,
                address,
                source,
                *ty,
                access.bit_offset,
                access.bit_width,
            );
        }
        MIRInstructionKind::Store {
            target,
            value,
            ty,
            bitfield: None,
        } => {
            let source = values::read(context, value);
            if matches!(target, chl_mir::MIRTarget::Register(_))
                && context.ty(*ty).is_memory_resident()
            {
                let copy = memory::allocate(context, *ty);
                memory::store(context, copy.clone(), source, *ty);
                values::write_target(context, target, copy, Some(*ty));
            } else {
                values::write_target(context, target, source, Some(*ty));
            }
        }
        MIRInstructionKind::Call { out, callee, args } => {
            calls::lower_call(context, *out, callee, args)
        }
        MIRInstructionKind::IntrinsicOp(op) => {
            intrinsics::lower_intrinsic(context, op, &instruction.token_range);
        }
        MIRInstructionKind::Return { value } => calls::lower_return(context, value.as_ref()),
        MIRInstructionKind::Jump { target } => {
            let target = context.target(target);
            memory::void(context, LMIRInstructionKind::Jump { target });
        }
        MIRInstructionKind::Branch {
            cond,
            true_target,
            false_target,
        } => {
            let condition = values::read(context, cond);
            let true_target = context.target(true_target);
            let false_target = context.target(false_target);
            memory::void(
                context,
                LMIRInstructionKind::Branch {
                    condition,
                    true_target,
                    false_target,
                },
            );
        }
        MIRInstructionKind::CaseBranch {
            value,
            signed,
            cases,
            default,
        } => {
            let signed = *signed;
            let integer_type = case_integer_type(context, value);
            let value = values::read(context, value);
            let targets = cases
                .iter()
                .filter_map(|(case, target)| {
                    if integer_type.is_some_and(|ty| !case_fits(ty, signed, *case)) {
                        return None;
                    }
                    let case = integer_type
                        .map(|ty| case_entry(ty, signed, *case))
                        .unwrap_or(*case as u64);
                    Some((case, context.target(target)))
                })
                .collect();
            let default = default
                .as_ref()
                .map(|target| context.target(target))
                .unwrap_or_else(|| unreachable_target(context));
            memory::void(
                context,
                LMIRInstructionKind::JumpTable {
                    value,
                    targets,
                    default,
                },
            );
        }
        MIRInstructionKind::IndirectJump { address, targets } => {
            let address = values::read(context, address);
            let targets = targets.iter().map(|target| context.target(target)).collect();
            memory::void(context, LMIRInstructionKind::IndirectJump { address, targets });
        }
        MIRInstructionKind::Unreachable => memory::void(context, LMIRInstructionKind::Unreachable),
    }
}

fn case_integer_type(context: &FunctionContext<'_, '_>, value: &MIRValue) -> Option<MIRIntType> {
    let ty = values::value_type(context, value)?;
    match context.types().definition(ty)?.kind() {
        MIRTypeKind::Integer { ty } => Some(*ty),
        _ => None,
    }
}

fn case_fits(ty: MIRIntType, signed: bool, case: i128) -> bool {
    let width = integer_width(ty);
    if width == 128 {
        return signed || case >= 0;
    }
    if signed {
        let limit = 1i128 << (width - 1);
        case >= -limit && case < limit
    } else {
        case >= 0 && case < (1i128 << width)
    }
}

fn case_entry(ty: MIRIntType, signed: bool, case: i128) -> u64 {
    let width = integer_width(ty);
    if signed && case < 0 && width < 64 {
        (case as u64) & ((1u64 << width) - 1)
    } else {
        case as u64
    }
}

fn integer_width(ty: MIRIntType) -> usize {
    match ty {
        MIRIntType::I1 => 1,
        MIRIntType::I8 => 8,
        MIRIntType::I16 => 16,
        MIRIntType::I32 => 32,
        MIRIntType::I64 => 64,
        MIRIntType::I128 => 128,
    }
}

fn unreachable_target(context: &mut FunctionContext<'_, '_>) -> LMIRBlockTarget {
    let id = CHLIdent::new(format!("unreachable.{}", context.blocks.len()));
    context.blocks.push(LMIRBasicBlock {
        id: id.clone(),
        debug_name: None,
        params: Vec::new(),
        body: vec![LMIRInstruction {
            kind: LMIRInstructionKind::Unreachable,
            value_type: LMIRType::unit(),
            result: None,
        }],
    });
    LMIRBlockTarget::new(id)
}
