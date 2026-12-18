mod incomplete;

pub(crate) use incomplete::{Incomplete, IncompleteReason};

use chl_hmir::{HMIRBodyContext, ty::HMIRTypeID};
use chl_log::{CHLResult, error::CHLError};
use chl_tokens::TokenRange;

use crate::{
    env::function::{Expectations, LocalLoweringContext},
    value::HMIRValue,
};

pub(crate) type EvalResult<T> = Result<T, EvalExit>;

pub(crate) enum EvalExit {
    Diagnostic(CHLError),
    Stop(Box<StopReason>),
}

impl EvalExit {
    pub(crate) fn stop(reason: impl Into<StopReason>) -> Self {
        Self::Stop(Box::new(reason.into()))
    }
}

impl From<CHLError> for EvalExit {
    fn from(error: CHLError) -> Self {
        Self::Diagnostic(error)
    }
}

pub(crate) enum Evaluation<T> {
    Ready(T),
    Incomplete(Incomplete<T>),
}

pub(crate) enum StopReason {
    Comptime(ComptimeStop),
    Runtime(RuntimeStop),
}

#[derive(Debug)]
pub(crate) enum ComptimeStop {
    Return { value: HMIRValue, span: TokenRange },
    Yield(HMIRValue),
    Break,
    Continue,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum RuntimeStop {
    Diverged,
}

pub(crate) fn diverged<T>() -> EvalResult<Evaluation<T>> {
    Err(EvalExit::stop(RuntimeStop::Diverged))
}

fn unknown<T, U>(_: &T) -> Option<U> {
    None
}

impl<T> Evaluation<T> {
    pub(crate) fn ready(self) -> EvalResult<T> {
        match self {
            Self::Ready(value) => Ok(value),
            Self::Incomplete(incomplete) => Err(incomplete.error().into()),
        }
    }

    pub(crate) fn known(&self) -> Option<&T> {
        match self {
            Self::Ready(value) => Some(value),
            Self::Incomplete(incomplete) => incomplete.partial(),
        }
    }

    // What may stand as the result if nothing completes it
    pub(crate) fn standing(&self) -> Option<&T> {
        match self {
            Self::Ready(value) => Some(value),
            Self::Incomplete(incomplete) => incomplete.fallback(),
        }
    }
}

impl<T: 'static> Evaluation<T> {
    pub(crate) fn try_complete(
        self,
        context: &mut LocalLoweringContext,
        body: &HMIRBodyContext,
        expected: Option<HMIRTypeID>,
    ) -> EvalResult<Evaluation<T>> {
        match (self, expected) {
            (Self::Incomplete(incomplete), Some(expected)) => incomplete.resolve(context, body, Some(expected)),
            (Self::Incomplete(incomplete), None) if incomplete.synthesizes() => {
                incomplete.resolve(context, body, None)
            }
            (result, _) => Ok(result),
        }
    }

    pub(crate) fn complete(
        self,
        context: &mut LocalLoweringContext,
        body: &HMIRBodyContext,
        expected: Option<HMIRTypeID>,
    ) -> EvalResult<T> {
        self.try_complete(context, body, expected)?.ready()
    }

    pub(crate) fn and_then<U: 'static>(
        self,
        context: &mut LocalLoweringContext,
        body: &HMIRBodyContext,
        then: impl FnOnce(&mut LocalLoweringContext, &HMIRBodyContext, T) -> EvalResult<Evaluation<U>> + 'static,
    ) -> EvalResult<Evaluation<U>> {
        self.chain(context, body, None, unknown, move |context, body, value, _| then(context, body, value))
    }

    // 'and_then' in full: 'partial' maps what this result is known to be to what the suspended result is, and
    // 'then' also receives the type this evaluation was completed from
    pub(crate) fn chain<U: 'static>(
        self,
        context: &mut LocalLoweringContext,
        body: &HMIRBodyContext,
        expected: Option<HMIRTypeID>,
        partial: impl FnOnce(&T) -> Option<U>,
        then: impl FnOnce(&mut LocalLoweringContext, &HMIRBodyContext, T, Option<HMIRTypeID>) -> EvalResult<Evaluation<U>> + 'static,
    ) -> EvalResult<Evaluation<U>> {
        match self {
            Self::Ready(value) => then(context, body, value, expected),
            Self::Incomplete(incomplete) => {
                let partial = incomplete.partial().and_then(partial);
                Ok(Evaluation::Incomplete(incomplete.wrap(
                    partial,
                    move |context, body, expected, resolve| {
                        resolve(context, body, expected)?.chain(context, body, expected, unknown, then)
                    },
                )))
            }
        }
    }

    pub(crate) fn map<U: 'static>(
        self,
        context: &mut LocalLoweringContext,
        map: impl FnOnce(&mut LocalLoweringContext, T) -> CHLResult<U> + 'static,
    ) -> EvalResult<Evaluation<U>> {
        match self {
            Self::Ready(value) => Ok(Evaluation::Ready(map(context, value)?)),
            Self::Incomplete(incomplete) => Ok(Evaluation::Incomplete(incomplete.wrap(
                None,
                move |context, body, expected, resolve| resolve(context, body, expected)?.map(context, map),
            ))),
        }
    }

    fn scoped(self, expectations: Expectations) -> Self {
        match self {
            Self::Incomplete(incomplete) => Self::Incomplete(incomplete.scoped(expectations)),
            result => result,
        }
    }
}

impl Evaluation<HMIRTypeID> {
    pub(crate) fn description(self) -> EvalResult<Evaluation<HMIRTypeID>> {
        Ok(match self {
            Self::Incomplete(incomplete) => match incomplete.fallback().copied() {
                Some(value) => Self::Ready(value),
                None => Self::Incomplete(incomplete),
            },
            result => result,
        })
    }

    // The type an evaluation is known to describe, even where it must still be completed
    pub(crate) fn guide(self) -> Evaluation<HMIRTypeID> {
        match self {
            Self::Incomplete(incomplete) => match incomplete.partial().copied() {
                Some(value) => Self::Ready(value),
                None => Self::Incomplete(incomplete),
            },
            result => result,
        }
    }
}

pub(crate) fn scoped<T: 'static>(
    context: &mut LocalLoweringContext,
    expectations: Expectations,
    eval: impl FnOnce(&mut LocalLoweringContext) -> EvalResult<Evaluation<T>>,
) -> EvalResult<Evaluation<T>> {
    let result = context.with_expectations(expectations, eval)?;
    Ok(result.scoped(expectations))
}

pub(crate) fn catch<T: 'static>(
    result: EvalResult<Evaluation<T>>,
    handler: impl FnOnce(StopReason) -> EvalResult<Evaluation<T>> + 'static,
) -> EvalResult<Evaluation<T>> {
    match result {
        Err(EvalExit::Stop(stop)) => handler(*stop),
        Ok(Evaluation::Incomplete(incomplete)) => Ok(Evaluation::Incomplete(incomplete.settle(
            move |_, _, result| catch(result, handler),
        ))),
        result => result,
    }
}

pub(crate) fn catch_diverged<T: 'static>(result: EvalResult<Evaluation<T>>) -> EvalResult<Evaluation<Option<T>>> {
    let result = result.map(|value| match value {
        Evaluation::Ready(value) => Evaluation::Ready(Some(value)),
        Evaluation::Incomplete(incomplete) => Evaluation::Incomplete(incomplete.project(Some)),
    });
    catch(result, |stop| match stop {
        StopReason::Runtime(RuntimeStop::Diverged) => Ok(Evaluation::Ready(None)),
        stop => Err(EvalExit::stop(stop)),
    })
}

pub(crate) fn finally<T: 'static>(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    result: EvalResult<Evaluation<T>>,
    finish: impl FnOnce(&mut LocalLoweringContext, &HMIRBodyContext, bool) -> CHLResult<()> + 'static,
) -> EvalResult<Evaluation<T>> {
    match result {
        Ok(Evaluation::Incomplete(incomplete)) => Ok(Evaluation::Incomplete(incomplete.finally(finish))),
        Ok(result) => {
            finish(context, body, true)?;
            Ok(result)
        }
        Err(error) => {
            finish(context, body, false)?;
            Err(error)
        }
    }
}

pub(crate) fn top<T>(result: EvalResult<Evaluation<T>>) -> CHLResult<T> {
    boundary(result.and_then(Evaluation::ready))
}

pub(crate) fn boundary<T>(result: EvalResult<T>) -> CHLResult<T> {
    match result {
        Ok(value) => Ok(value),
        Err(EvalExit::Diagnostic(error)) => Err(error),
        Err(EvalExit::Stop(stop)) => match *stop {
            StopReason::Comptime(stop) => unreachable!("uncaught comptime stop: {stop:?}"),
            StopReason::Runtime(stop) => unreachable!("uncaught runtime stop: {stop:?}"),
        },
    }
}

impl From<ComptimeStop> for StopReason {
    fn from(stop: ComptimeStop) -> Self { Self::Comptime(stop) }
}

impl From<RuntimeStop> for StopReason {
    fn from(stop: RuntimeStop) -> Self { Self::Runtime(stop) }
}
