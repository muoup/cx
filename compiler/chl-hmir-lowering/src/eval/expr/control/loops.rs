use chl_hmir::{HMIRBodyContext, expr::HMIRExprID};
use chl_tokens::TokenRange;

use super::{closing, comptime_truth, eval_truthy};
use crate::{
    emit,
    env::function::{LocalLoweringContext, runtime::Exit},
    eval::{
        EvalResult,
        binding::eval_scoped,
        eval,
        flow::{self, ComptimeStop, EvalExit, Evaluation, StopReason},
    },
    value::{self, HMIRValue},
};

pub(crate) fn eval_for(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    init: HMIRExprID,
    condition: HMIRExprID,
    increment: HMIRExprID,
    loop_body: HMIRExprID,
) -> EvalResult<Evaluation<HMIRValue>> {
    emit::open_scope(context);
    let result = match eval(context, body, init) {
        Ok(Evaluation::Ready(_)) => eval_while(
            context,
            body,
            span,
            condition,
            loop_body,
            Some(increment),
            true,
        ),
        Ok(Evaluation::Incomplete(incomplete)) => Err(incomplete.error().into()),
        result => result,
    };
    closing(context, body, result, span)
}

// 'increment' runs after each iteration of the body, and is where 'continue' leads
pub(crate) fn eval_while(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    condition: HMIRExprID,
    loop_body: HMIRExprID,
    increment: Option<HMIRExprID>,
    pre_eval: bool,
) -> EvalResult<Evaluation<HMIRValue>> {
    if !context.is_runtime() {
        return comptime_while(
            context, body, span, condition, loop_body, increment, pre_eval,
        );
    }

    let condition_block = emit::runtime::flow::block(context, "loop.condition");
    let body_block = emit::runtime::flow::block(context, "loop.body");
    let increment_block = increment.map(|_| emit::runtime::flow::block(context, "loop.increment"));
    let exit = emit::runtime::flow::block(context, "loop.exit");
    emit::runtime::flow::jump(
        context,
        if pre_eval {
            condition_block
        } else {
            body_block
        },
        span,
    );

    emit::runtime::flow::switch_to(context, condition_block);
    let scope = emit::open_scope(context);
    let cond_span = body.expr(condition).span();
    let Some(condition) =
        flow::catch_diverged(eval_truthy(context, body, cond_span, condition))?.ready()?
    else {
        for block in [Some(body_block), increment_block, Some(exit)]
            .into_iter()
            .flatten()
        {
            emit::runtime::flow::switch_to(context, block);
            emit::runtime::flow::unreachable(context, span);
        }
        emit::close_scope(context, span);
        return flow::diverged();
    };
    emit::runtime::flow::branch(context, &condition, body_block, exit, span)?;

    let continue_block = increment_block.unwrap_or(condition_block);
    let exits = Exit::new(exit, Some(continue_block), Vec::new());
    context
        .runtime_mut()
        .scopes_mut()
        .control_mut(scope)
        .set_exit(exits);

    emit::runtime::flow::switch_to(context, body_block);
    let completion = flow::catch_diverged(eval_scoped(context, body, loop_body, false, None));
    emit::close_scope(context, span);
    completion?.ready()?;
    emit::runtime::flow::jump(context, continue_block, span);

    if let (Some(block), Some(increment)) = (increment_block, increment) {
        emit::runtime::flow::switch_to(context, block);
        flow::catch_diverged(eval(context, body, increment))?.ready()?;
        emit::runtime::flow::jump(context, condition_block, span);
    }

    emit::runtime::flow::switch_to(context, exit);
    Ok(Evaluation::Ready(value::unit(context.env())))
}

fn comptime_while(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    _span: &TokenRange,
    condition: HMIRExprID,
    loop_body: HMIRExprID,
    increment: Option<HMIRExprID>,
    pre_eval: bool,
) -> EvalResult<Evaluation<HMIRValue>> {
    let mut checks = pre_eval;
    let span = body.expr(condition).span();
    
    loop {
        if checks {
            let cond = eval_truthy(context, body, span, condition)?.ready()?;

            if !comptime_truth(&cond) {
                break;
            }
        }
        checks = true;

        match eval_scoped(context, body, loop_body, false, None) {
            Ok(Evaluation::Ready(_)) => {}
            Err(EvalExit::Stop(stop)) if matches!(*stop, StopReason::Comptime(ComptimeStop::Continue)) => {}
            Err(EvalExit::Stop(stop)) if matches!(*stop, StopReason::Comptime(ComptimeStop::Break)) => break,
            Ok(Evaluation::Incomplete(incomplete)) => return Err(incomplete.error().into()),

            // Miscellaneous propogated 'errors' like yield
            Err(exit) => return Err(exit),
        }
        
        if let Some(increment) = increment {
            eval(context, body, increment)?.ready()?;
        }
    }
    
    Ok(Evaluation::Ready(value::unit(context.env())))
}
