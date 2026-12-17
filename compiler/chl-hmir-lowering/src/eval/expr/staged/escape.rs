use chl_log::catalogue::{mir, typecheck};
use chl_tokens::TokenRange;

use crate::{
    env::function::{FnContext, LocalLoweringContext},
    eval::{
        EvalResult,
        flow::{self, EvalExit, Evaluation},
    },
    log::hmir_error,
    value::{HMIRValue, staged::EscapeEffect},
};

use super::expand;

pub(crate) fn materialize(
    context: &mut LocalLoweringContext,
    code: HMIRValue,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    let expectations = context.expectations();
    let allowed = expectations.allows_escape() || code.allows_escape();
    let checking = context.is_runtime() && !expectations.is_unevaluated();

    if checking {
        context.runtime_mut().begin_splice();
    }
    let result = flow::scoped(context, expectations.without_escape(), |context| {
        expand(context, code.with_escape(false), span)
    });
    let result = match checking {
        true => check(context, result, allowed, span.clone()),
        false => result,
    };
    materialization_context(result, span)
}

fn materialization_context(
    result: EvalResult<Evaluation<HMIRValue>>,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    if span.source_bounds().is_none() {
        return result;
    }
    match result {
        Ok(Evaluation::Incomplete(pending)) => {
            let span = span.clone();
            Ok(Evaluation::Incomplete(pending.settle(
                move |_, _, result| materialization_context(result, &span),
            )))
        }
        Err(EvalExit::Diagnostic(error)) if error.code() == mir::COMPTIME_INVALID_ACCESS.code => {
            Err(error.with_note("while expanding staged code here", Some(span)).into())
        }
        result => result,
    }
}

fn check(
    context: &mut LocalLoweringContext,
    result: EvalResult<Evaluation<HMIRValue>>,
    allowed: bool,
    splice: TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    if let Ok(Evaluation::Incomplete(pending)) = result {
        return Ok(Evaluation::Incomplete(pending.settle(
            move |context, _, result| check(context, result, allowed, splice),
        )));
    }
    let effect = context.runtime_mut().end_splice();
    if !allowed
        && !matches!(result, Err(EvalExit::Diagnostic(_)))
        && let EscapeEffect::MayEscape { jump, span } = effect
    {
        return Err(
            hmir_error(&splice, &typecheck::ESCAPING_SPLICE, jump.into())
                .with_note("control can leave the staged expression here", Some(&span))
                .into(),
        );
    }
    result
}

pub(crate) fn record(
    context: &mut LocalLoweringContext,
    depth: usize,
    jump: &'static str,
    span: &TokenRange,
) {
    if let FnContext::Runtime(runtime) = context.context_mut() {
        runtime.record_escape(depth, jump, span);
    }
}
