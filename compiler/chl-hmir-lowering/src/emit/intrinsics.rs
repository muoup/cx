use chl_hmir::ty::HMIRTypeID;
use chl_log::CHLResult;
use chl_tokens::TokenRange;

use crate::{
    emit::{
        comptime,
        op::{AggregateOp, FloatOp, IntOp, InternalOp, PointerOp, VAOp},
        runtime,
    },
    env::function::{FnContext, LocalLoweringContext},
    value::HMIRValue,
};

pub fn int(
    context: &mut LocalLoweringContext,
    op: &IntOp,
    result: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    match context.context() {
        FnContext::Runtime(_) => runtime::intrinsics::int(context, op, result, span),
        FnContext::Comptime(_) => comptime::intrinsics::int(context, op, result, span),
    }
}

pub fn float(
    context: &mut LocalLoweringContext,
    op: &FloatOp,
    result: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    match context.context() {
        FnContext::Runtime(_) => runtime::intrinsics::float(context, op, result, span),
        FnContext::Comptime(_) => comptime::intrinsics::float(context, op, result, span),
    }
}

pub fn pointer(
    context: &mut LocalLoweringContext,
    op: &PointerOp,
    result: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    match context.context() {
        FnContext::Runtime(_) => runtime::intrinsics::pointer(context, op, result, span),
        FnContext::Comptime(_) => comptime::intrinsics::pointer(context, op, result, span),
    }
}

pub fn aggregate(
    context: &mut LocalLoweringContext,
    op: &AggregateOp,
    result: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    match context.context() {
        FnContext::Runtime(_) => runtime::intrinsics::aggregate(context, op, result, span),
        FnContext::Comptime(_) => comptime::intrinsics::aggregate(context, op, result, span),
    }
}

pub fn internal(
    context: &mut LocalLoweringContext,
    op: &InternalOp,
    result: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    match context.context() {
        FnContext::Runtime(_) => runtime::intrinsics::internal(context, op, result, span),
        FnContext::Comptime(_) => comptime::intrinsics::internal(context, op, result, span),
    }
}

pub fn va(
    context: &mut LocalLoweringContext,
    op: &VAOp,
    result: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    match context.context() {
        FnContext::Runtime(_) => runtime::intrinsics::va(context, op, result, span),
        FnContext::Comptime(_) => comptime::intrinsics::va(context, op, result, span),
    }
}
