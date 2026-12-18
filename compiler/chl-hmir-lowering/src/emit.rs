pub mod comptime;
pub mod intrinsics;
pub mod op;
pub mod runtime;
pub mod storage;

use chl_hmir::ty::HMIRTypeID;
use chl_log::{CHLResult, catalogue::mir};
use chl_tokens::TokenRange;

use crate::{
    env::function::{FnContext, LocalLoweringContext},
    log::hmir_error,
    value::HMIRValue,
};

pub(crate) fn unsupported<T>(span: &TokenRange, operation: &str) -> CHLResult<T> {
    Err(hmir_error(
        span,
        &mir::COMPTIME_INVALID_OPERATION,
        operation.into(),
    ))
}

pub fn open_scope(context: &mut LocalLoweringContext) -> usize {
    match context.context() {
        FnContext::Runtime(_) => runtime::open_scope(context),
        FnContext::Comptime(_) => comptime::open_scope(context),
    }
}

pub fn close_scope(context: &mut LocalLoweringContext, span: &TokenRange) {
    match context.context() {
        FnContext::Runtime(_) => runtime::close_scope(context, span),
        FnContext::Comptime(_) => comptime::close_scope(context),
    }
}

pub fn call(
    context: &mut LocalLoweringContext,
    callee: &HMIRValue,
    args: &[HMIRValue],
    result: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    match context.context() {
        FnContext::Runtime(_) => runtime::flow::call(context, callee, args, result, span),
        FnContext::Comptime(_) => unsupported(span, "a function call"),
    }
}
