use chl_hmir::ty::{HMIRTypeID, context::HMIRTypeContext};
use chl_log::{CHLResult, catalogue::typecheck};
use chl_mir::{
    MIRAggregateIntrinsic, MIRFloatIntrinsic, MIRFloatType, MIRIntIntrinsic, MIRIntType,
    MIRInternalIntrinsic, MIRIntrinsic, MIRPtrIntrinsic, MIRTarget, MIRVAIntrinsic, MIRValue,
};
use chl_tokens::TokenRange;

use crate::{
    emit::{
        op::{
            AggregateOp, FloatBinaryOp, FloatOp, IntBinaryOp, IntOp, IntUnaryOp, InternalOp,
            PointerCompareOp, PointerOffsetOp, PointerOp, VAOp,
        },
        runtime::{self, storage},
    },
    env::function::{LocalLoweringContext, memory::layout},
    eval::types,
    log::hmir_error,
    lower::types::{lower_type, mir_float, mir_int},
    value::{HMIRValue, immediate::HMIRImmValue},
};

type Operands = (MIRTarget, MIRValue, MIRValue);

fn int_type(context: &LocalLoweringContext, ty: HMIRTypeID) -> MIRIntType {
    mir_int(types::int_type(context.env(), ty).width())
}

fn float_type(context: &LocalLoweringContext, ty: HMIRTypeID) -> MIRFloatType {
    mir_float(types::float_type(context.env(), ty).width())
}

// An aggregate operand is its storage, so one held behind a reference is read where it is used
fn aggregate_operand(
    context: &mut LocalLoweringContext,
    value: &HMIRValue,
    span: &TokenRange,
) -> CHLResult<MIRValue> {
    match context.env().is_reference(value.ty()) {
        true => storage::contents(context, value, span),
        false => runtime::value(context, value, span),
    }
}

fn emit(
    context: &mut LocalLoweringContext,
    intrinsic: impl Into<MIRIntrinsic>,
    result: HMIRValue,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    context.runtime_mut().emit_intrinsic(intrinsic, span.clone());
    Ok(result)
}

fn binary(
    context: &mut LocalLoweringContext,
    lhs: &HMIRValue,
    rhs: &HMIRValue,
    result: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<(Operands, HMIRValue)> {
    let lhs = runtime::value(context, lhs, span)?;
    let rhs = runtime::value(context, rhs, span)?;
    let (out, result) = runtime::output(context, result, span)?;
    Ok(((out, lhs, rhs), result))
}

fn unary(
    context: &mut LocalLoweringContext,
    value: &HMIRValue,
    result: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<(MIRTarget, MIRValue, HMIRValue)> {
    let value = runtime::value(context, value, span)?;
    let (out, result) = runtime::output(context, result, span)?;
    Ok((out, value, result))
}

pub fn int(
    context: &mut LocalLoweringContext,
    intrinsic: &IntOp,
    result: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    if !context.runtime().is_emitting() {
        return Ok(HMIRValue::new(
            result,
            runtime::register(context, result, span)?,
        ));
    }
    let (instruction, output) = match intrinsic {
        IntOp::Binary { op, lhs, rhs } => {
            let ((out, lhs, rhs), output) = binary(context, lhs, rhs, result, span)?;
            let instruction = match op {
            IntBinaryOp::Add => MIRIntIntrinsic::Add { out, lhs, rhs },
            IntBinaryOp::Sub => MIRIntIntrinsic::Sub { out, lhs, rhs },
            IntBinaryOp::UMul => MIRIntIntrinsic::UMul { out, lhs, rhs },
            IntBinaryOp::SMul => MIRIntIntrinsic::SMul { out, lhs, rhs },
            IntBinaryOp::UDiv => MIRIntIntrinsic::UDiv { out, lhs, rhs },
            IntBinaryOp::SDiv => MIRIntIntrinsic::SDiv { out, lhs, rhs },
            IntBinaryOp::UMod => MIRIntIntrinsic::UMod { out, lhs, rhs },
            IntBinaryOp::SMod => MIRIntIntrinsic::SMod { out, lhs, rhs },
            IntBinaryOp::Eq => MIRIntIntrinsic::Eq { out, lhs, rhs },
            IntBinaryOp::Neq => MIRIntIntrinsic::Neq { out, lhs, rhs },
            IntBinaryOp::ULt => MIRIntIntrinsic::ULt { out, lhs, rhs },
            IntBinaryOp::SLt => MIRIntIntrinsic::SLt { out, lhs, rhs },
            IntBinaryOp::ULe => MIRIntIntrinsic::ULe { out, lhs, rhs },
            IntBinaryOp::SLe => MIRIntIntrinsic::SLe { out, lhs, rhs },
            IntBinaryOp::UGt => MIRIntIntrinsic::UGt { out, lhs, rhs },
            IntBinaryOp::SGt => MIRIntIntrinsic::SGt { out, lhs, rhs },
            IntBinaryOp::UGe => MIRIntIntrinsic::UGe { out, lhs, rhs },
            IntBinaryOp::SGe => MIRIntIntrinsic::SGe { out, lhs, rhs },
            IntBinaryOp::BAnd => MIRIntIntrinsic::BAnd { out, lhs, rhs },
            IntBinaryOp::BOr => MIRIntIntrinsic::BOr { out, lhs, rhs },
            IntBinaryOp::BXor => MIRIntIntrinsic::BXor { out, lhs, rhs },
            IntBinaryOp::LShift => MIRIntIntrinsic::LShift { out, lhs, rhs },
            IntBinaryOp::ARShift => MIRIntIntrinsic::ARShift { out, lhs, rhs },
            IntBinaryOp::LRShift => MIRIntIntrinsic::LRShift { out, lhs, rhs },
            };
            (instruction, output)
        }
        IntOp::Unary { op, value } => {
            let (out, value, output) = unary(context, value, result, span)?;
            let instruction = match op {
                IntUnaryOp::Neg => MIRIntIntrinsic::Neg { out, value },
                IntUnaryOp::LNot => MIRIntIntrinsic::LNot { out, value },
                IntUnaryOp::BNot => MIRIntIntrinsic::BNot { out, value },
            };
            (instruction, output)
        }
        IntOp::ToFloat {
            value,
            target,
            signed,
        } => {
            let (out, value, output) = unary(context, value, result, span)?;
            let target = float_type(context, *target);
            let signed = *signed;
            (MIRIntIntrinsic::ToFloat { out, value, target, signed }, output)
        }
        IntOp::Cast {
            value,
            target,
            sign_extend,
        } => {
            let (out, value, output) = unary(context, value, result, span)?;
            let target = int_type(context, *target);
            let sign_extend = *sign_extend;
            (MIRIntIntrinsic::IntCast { out, value, target, sign_extend }, output)
        }
        IntOp::ToPtr { value, sign_extend } => {
            let (out, value, output) = unary(context, value, result, span)?;
            let sign_extend = *sign_extend;
            (MIRIntIntrinsic::ToPtr { out, value, sign_extend }, output)
        }
    };
    emit(context, instruction, output, span)
}

pub fn float(
    context: &mut LocalLoweringContext,
    intrinsic: &FloatOp,
    result: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    if !context.runtime().is_emitting() {
        return Ok(HMIRValue::new(
            result,
            runtime::register(context, result, span)?,
        ));
    }
    let (instruction, output) = match intrinsic {
        FloatOp::Binary { op, lhs, rhs } => {
            let ((out, lhs, rhs), output) = binary(context, lhs, rhs, result, span)?;
            let instruction = match op {
            FloatBinaryOp::Add => MIRFloatIntrinsic::Add { out, lhs, rhs },
            FloatBinaryOp::Sub => MIRFloatIntrinsic::Sub { out, lhs, rhs },
            FloatBinaryOp::Mul => MIRFloatIntrinsic::Mul { out, lhs, rhs },
            FloatBinaryOp::Div => MIRFloatIntrinsic::Div { out, lhs, rhs },
            FloatBinaryOp::Eq => MIRFloatIntrinsic::Eq { out, lhs, rhs },
            FloatBinaryOp::Neq => MIRFloatIntrinsic::Neq { out, lhs, rhs },
            FloatBinaryOp::Lt => MIRFloatIntrinsic::Lt { out, lhs, rhs },
            FloatBinaryOp::Le => MIRFloatIntrinsic::Le { out, lhs, rhs },
            FloatBinaryOp::Gt => MIRFloatIntrinsic::Gt { out, lhs, rhs },
            FloatBinaryOp::Geq => MIRFloatIntrinsic::Geq { out, lhs, rhs },
            };
            (instruction, output)
        }
        FloatOp::Neg { value } => {
            let (out, value, output) = unary(context, value, result, span)?;
            (MIRFloatIntrinsic::Neg { out, value }, output)
        }
        FloatOp::ToInt {
            value,
            target,
            signed,
        } => {
            let target_ty = lower_type(context.env_mut(), *target, span)?;
            let (out, value, output) = unary(context, value, result, span)?;
            let signed = *signed;
            (MIRFloatIntrinsic::ToInt { out, value, target_ty, signed }, output)
        }
        FloatOp::Cast { value, target } => {
            let float_ty = float_type(context, *target);
            let (out, value, output) = unary(context, value, result, span)?;
            (MIRFloatIntrinsic::FloatCast { out, value, float_ty }, output)
        }
    };
    emit(context, instruction, output, span)
}

// Offsets are counted in bytes
pub fn pointer(
    context: &mut LocalLoweringContext,
    intrinsic: &PointerOp,
    result: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    if !context.runtime().is_emitting() {
        if let PointerOp::Diff { element, .. } = intrinsic {
            let stride = layout(context.env_mut(), *element, span)?.size();
            if stride == 0 {
                let subject = ("a zero-sized element".into(), "pointer subtraction".into());
                return Err(hmir_error(span, &typecheck::INVALID_CONTEXT, subject));
            }
        }
        return Ok(HMIRValue::new(
            result,
            runtime::register(context, result, span)?,
        ));
    }
    let (instruction, output) = match intrinsic {
        PointerOp::ToInt { ptr, target } => {
            let target_ty = lower_type(context.env_mut(), *target, span)?;
            let ptr = runtime::value(context, ptr, span)?;
            let (out, output) = runtime::output(context, result, span)?;
            (MIRPtrIntrinsic::ToInt { out, ptr, target_ty }, output)
        }
        PointerOp::Offset { op, ptr, offset } => {
            let ((out, ptr, offset), output) = binary(context, ptr, offset, result, span)?;
            let instruction = match op {
                PointerOffsetOp::Add => MIRPtrIntrinsic::Add { out, ptr, offset },
                PointerOffsetOp::Sub => MIRPtrIntrinsic::Sub { out, ptr, offset },
            };
            (instruction, output)
        }
        PointerOp::Diff { lhs, rhs, element } => {
            let stride = layout(context.env_mut(), *element, span)?.size();
            if stride == 0 {
                let subject = ("a zero-sized element".into(), "pointer subtraction".into());
                return Err(hmir_error(span, &typecheck::INVALID_CONTEXT, subject));
            }
            let ((out, lhs, rhs), output) = binary(context, lhs, rhs, result, span)?;
            let instruction = MIRPtrIntrinsic::Diff {
                out,
                lhs,
                rhs,
                stride,
            };
            (instruction, output)
        }
        PointerOp::Compare { op, lhs, rhs } => {
            let ((out, lhs, rhs), output) = binary(context, lhs, rhs, result, span)?;
            let instruction = match op {
                PointerCompareOp::Eq => MIRPtrIntrinsic::Eq { out, lhs, rhs },
                PointerCompareOp::Neq => MIRPtrIntrinsic::Neq { out, lhs, rhs },
                PointerCompareOp::Lt => MIRPtrIntrinsic::Lt { out, lhs, rhs },
                PointerCompareOp::Leq => MIRPtrIntrinsic::Leq { out, lhs, rhs },
                PointerCompareOp::Gt => MIRPtrIntrinsic::Gt { out, lhs, rhs },
                PointerCompareOp::Geq => MIRPtrIntrinsic::Geq { out, lhs, rhs },
            };
            (instruction, output)
        }
    };
    emit(context, instruction, output, span)
}

// Projections take a reference to the aggregate and produce a reference to the projected member
pub fn aggregate(
    context: &mut LocalLoweringContext,
    intrinsic: &AggregateOp,
    result: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    if !context.runtime().is_emitting() {
        return Ok(HMIRValue::new(
            result,
            runtime::register(context, result, span)?,
        ));
    }
    let (instruction, output) = match intrinsic {
        AggregateOp::SumIndex { value, sum } => {
            let sum_ty = lower_type(context.env_mut(), *sum, span)?;
            let value = aggregate_operand(context, value, span)?;
            let (out, output) = runtime::output(context, result, span)?;
            (MIRAggregateIntrinsic::SumIndex { out, value, sum_ty }, output)
        }
        AggregateOp::SumVariant {
            value,
            variant,
            sum,
        } => {
            let sum_ty = lower_type(context.env_mut(), *sum, span)?;
            let base = aggregate_operand(context, value, span)?;
            let (out, output) = runtime::output(context, result, span)?;
            let instruction = MIRAggregateIntrinsic::SumVariant {
                out,
                base,
                variant: *variant,
                sum_ty,
            };
            (instruction, output)
        }
        AggregateOp::Init { ty, fields } => {
            let ty = lower_type(context.env_mut(), *ty, span)?;
            let fields = fields
                .iter()
                .map(|(index, value)| Ok((*index, runtime::value(context, value, span)?)))
                .collect::<CHLResult<_>>()?;
            let (out, output) = runtime::output(context, result, span)?;
            (MIRAggregateIntrinsic::AggregateInit { out, ty, fields }, output)
        }
        AggregateOp::StructField {
            base,
            field,
            aggregate,
        } => {
            let struct_ty = lower_type(context.env_mut(), *aggregate, span)?;
            let base = aggregate_operand(context, base, span)?;
            let (out, output) = runtime::output(context, result, span)?;
            let instruction = MIRAggregateIntrinsic::StructField {
                out,
                base,
                field: *field,
                struct_ty,
            };
            (instruction, output)
        }
    };
    emit(context, instruction, output, span)
}

pub fn internal(
    context: &mut LocalLoweringContext,
    intrinsic: &InternalOp,
    result: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let unit = HMIRValue::new(result, HMIRImmValue::Unit);
    if !context.runtime().is_emitting() {
        return match intrinsic {
            InternalOp::Bitcast { .. } => Ok(HMIRValue::new(
                result,
                runtime::register(context, result, span)?,
            )),
            InternalOp::Trap => {
                context.runtime_mut().terminate();
                Ok(unit)
            }
            InternalOp::Assert { .. } | InternalOp::Assume { .. } => Ok(unit),
        };
    }
    match intrinsic {
        InternalOp::Bitcast { value, target } => {
            let target_ty = lower_type(context.env_mut(), *target, span)?;
            let value = runtime::value(context, value, span)?;
            let (out, output) = runtime::output(context, result, span)?;
            let instruction = MIRInternalIntrinsic::Bitcast {
                out,
                value,
                target_ty,
            };
            emit(context, instruction, output, span)
        }
        InternalOp::Assert { condition, message } => {
            let condition = runtime::value(context, condition, span)?;
            let message = message.clone();
            emit(context, MIRInternalIntrinsic::Assert { condition, message }, unit, span)
        }
        InternalOp::Assume { condition } => {
            let condition = runtime::value(context, condition, span)?;
            emit(context, MIRInternalIntrinsic::Assume { condition }, unit, span)
        }
        InternalOp::Trap => emit(context, MIRInternalIntrinsic::Trap, unit, span),
    }
}

pub fn va(
    context: &mut LocalLoweringContext,
    intrinsic: &VAOp,
    result: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let unit = HMIRValue::new(result, HMIRImmValue::Unit);
    if !context.runtime().is_emitting() {
        return match intrinsic {
            VAOp::Start { .. } | VAOp::End { .. } => Ok(unit),
            VAOp::Arg { .. } => Ok(HMIRValue::new(
                result,
                runtime::register(context, result, span)?,
            )),
        };
    }
    match intrinsic {
        VAOp::Start { list, last } => {
            let list = runtime::value(context, list, span)?;
            let last = runtime::value(context, last, span)?;
            emit(context, MIRVAIntrinsic::VaStart { list, last }, unit, span)
        }
        VAOp::End { list } => {
            let list = runtime::value(context, list, span)?;
            emit(context, MIRVAIntrinsic::VaEnd { list }, unit, span)
        }
        VAOp::Arg { list, ty } => {
            let list = runtime::value(context, list, span)?;
            let ty = lower_type(context.env_mut(), *ty, span)?;
            let (out, output) = runtime::output(context, result, span)?;
            emit(context, MIRVAIntrinsic::VaArg { out, list, ty }, output, span)
        }
    }
}
