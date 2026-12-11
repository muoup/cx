use chl_log::catalogue::{mir, typecheck};
use chl_tokens::TokenRange;

use crate::{
    env::function::{FnContext, LocalLoweringContext, runtime::Emission},
    eval::{
        EvalResult, deduce,
        flow::{self, EvalExit, Evaluation},
    },
    log::hmir_error,
    value::{HMIRValue, HMIRValueKind, immediate::HMIRImmValue, staged::EscapeEffect},
};

use super::expand;

pub(crate) fn materialize(
    context: &mut LocalLoweringContext,
    code: HMIRValue,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    let expectations = context.expectations();
    let allowed = expectations.allows_escape() || code.allows_escape();
    let checking = context.is_runtime() && context.runtime().checking_splices();
    if context.is_runtime()
        && !context.is_unevaluated()
        && matches!(
            code.kind(),
            HMIRValueKind::Quote(_)
                | HMIRValueKind::Application(_)
                | HMIRValueKind::Immediate(
                    HMIRImmValue::Quote(_) | HMIRImmValue::Application(_) | HMIRImmValue::Opaque
                )
        )
    {
        let mut child = deduce::detached(context, Emission::Unevaluated, false, span)?;
        child.runtime_mut().check_splices();
        let code = deduce::shadow(&mut child, code.clone(), span)?.with_escape(allowed);
        flow::catch_diverged(materialize(&mut child, code, span))?.ready()?;
    }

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
