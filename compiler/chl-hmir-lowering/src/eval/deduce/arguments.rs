mod inference;
mod matching;

pub(crate) use inference::{infer, infer_from_types};

use std::{collections::BTreeMap, mem};

use chl_hmir::{
    HMIRBodyContext, HMIRDefID, HMIRFunction,
    expr::HMIRExprID,
    ty::{HMIRTypeID, HMIRTypeKind, context::HMIRTypeContext},
};
use chl_log::{CHLResult, catalogue::typecheck, error::CHLError};
use chl_tokens::TokenRange;

use crate::{
    env::function::{ComptimeContext, LocalLoweringContext},
    eval::{
        EvalResult,
        call::dependent::Frame,
        coerce, comptime,
        flow::{Evaluation, Incomplete, IncompleteReason},
        staged, symbol,
        types::{self, alike},
    },
    log::hmir_error,
    value::{self, HMIRValue},
};

use super::pattern::Form;

pub(crate) struct Deduction<'a> {
    function: &'a HMIRFunction,
    def: HMIRDefID,
    slots: BTreeMap<usize, Slot>,
    inputs: BTreeMap<usize, Input>,
}

struct Input {
    ty: HMIRTypeID,
    span: TokenRange,
}

struct Slot {
    pending: Option<Pending>,
    evidence: Option<HMIRValue>,
    candidates: Vec<Candidate>,
}

struct Candidate {
    value: HMIRValue,
    span: TokenRange,
}

pub(crate) enum Pending {
    Value,
    Argument(Incomplete<HMIRValue>),
    Default(Incomplete<HMIRValue>),
}

impl<'a> Deduction<'a> {
    pub(crate) fn new(function: &'a HMIRFunction, def: HMIRDefID) -> Self {
        Self {
            function,
            def,
            slots: BTreeMap::new(),
            inputs: BTreeMap::new(),
        }
    }

    pub(crate) fn defer(&mut self, index: usize, pending: Pending) {
        self.slots.insert(
            index,
            Slot {
                pending: Some(pending),
                evidence: None,
                candidates: Vec::new(),
            },
        );
    }

    pub(crate) fn has_slot(&self, index: usize) -> bool {
        self.slots.contains_key(&index)
    }

    fn is_open(&self, index: usize) -> bool {
        self.slots
            .get(&index)
            .is_some_and(|slot| slot.pending.is_some())
    }

    fn open(&self) -> impl Iterator<Item = usize> + '_ {
        self.slots
            .iter()
            .filter_map(|(&index, slot)| slot.pending.as_ref().map(|_| index))
    }

    pub(crate) fn first_open(&self) -> Option<usize> {
        self.open().next()
    }
}

pub(crate) fn blocking(
    deduction: &Deduction,
    deferred: &[usize],
    index: usize,
    default: Option<HMIRExprID>,
) -> Option<usize> {
    let mut blocked = deduction.open().chain(deferred.iter().copied()).peekable();
    blocked.peek()?;
    let function = deduction.function;
    let form = *function.signature().params()[index].ty();
    let references = staged::references(function.body(), form);
    let prototype = function.prototype();
    let default = default.map(|expr| staged::references(prototype.defaults(), expr));
    blocked.find(|&hole| {
        references.contains(&function.params()[hole])
            || prototype.params()[hole]
                .default_local()
                .is_some_and(|local| default.as_ref().is_some_and(|refs| refs.contains(&local)))
    })
}

pub(crate) fn bind(
    deduction: &mut Deduction,
    context: &mut LocalLoweringContext,
    mut frame: Option<&mut Frame>,
    body: &HMIRBodyContext,
    values: &mut [Option<HMIRValue>],
    span: &TokenRange,
) -> EvalResult<()> {
    for (&index, slot) in &mut deduction.slots {
        if let Some(frame) = frame.as_deref_mut()
            && !slot.candidates.is_empty()
        {
            if !frame.parameter_ready(index) {
                continue;
            }
            let function = deduction.function;
            for candidate in mem::take(&mut slot.candidates) {
                let value = normalize(context, frame, index, candidate.value, &candidate.span)?;
                compare(context, function, slot, index, value, &candidate.span)?;
            }
        }
        let Some(evidence) = &slot.evidence else {
            continue;
        };
        let Some(pending) = slot.pending.take() else {
            continue;
        };
        let (pending, source) = match pending {
            Pending::Value => (None, body),
            Pending::Argument(pending) => (Some(pending), body),
            Pending::Default(pending) => (Some(pending), deduction.function.prototype().defaults()),
        };
        let value = match pending {
            None => evidence.clone(),
            Some(pending) => {
                let ty = value::as_type(evidence).expect("a deferred type infers a type");
                Evaluation::Incomplete(pending).complete(context, source, Some(ty))?
            }
        };
        let value = match frame.as_deref_mut() {
            Some(frame) => frame.argument(context, index, value, span)?,
            None => value,
        };
        values[index] = Some(value);
    }
    Ok(())
}

fn record(
    deduction: &mut Deduction,
    context: &mut LocalLoweringContext,
    frame: &mut Frame,
    index: usize,
    actual: HMIRValue,
    span: &TokenRange,
) -> CHLResult<()> {
    if !deduction.has_slot(index) {
        return Ok(());
    }
    let function = deduction.function;
    let actual = match value::as_type(&actual) {
        Some(ty) if context.env().is_unreachable(ty) => {
            return Ok(());
        }
        Some(_) => actual,
        None if function.prototype().params()[index].inferred() => actual,
        None if !frame.parameter_ready(index) => {
            if blocking(deduction, &[], index, None).is_some() {
                let form = Form::new(function.body(), *function.signature().params()[index].ty());
                matching::unify(deduction, context, frame, form, actual.ty(), span)?;
            }
            let slot = deduction.slots.get_mut(&index).unwrap();
            slot.candidates.push(Candidate {
                value: actual,
                span: span.clone(),
            });
            return Ok(());
        }
        None => normalize(context, frame, index, actual, span)?,
    };
    let slot = deduction.slots.get_mut(&index).unwrap();
    compare(context, function, slot, index, actual, span)
}

fn normalize(
    context: &mut LocalLoweringContext,
    frame: &mut Frame,
    index: usize,
    actual: HMIRValue,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let ty = frame.parameter(context, index, span)?;
    frame.enter(context, span, |child| {
        let actual = coerce::implicit::standard(child, actual, ty, span)?;
        comptime::converge(child, actual, span)
    })
}

fn compare(
    context: &LocalLoweringContext,
    function: &HMIRFunction,
    slot: &mut Slot,
    index: usize,
    actual: HMIRValue,
    span: &TokenRange,
) -> CHLResult<()> {
    let Some(first) = &slot.evidence else {
        slot.evidence = Some(actual);
        return Ok(());
    };
    let agrees = match (value::as_type(first), value::as_type(&actual)) {
        (Some(first), Some(actual)) => alike(context.env(), first, actual, true),
        _ => first == &actual,
    };
    if agrees {
        return Ok(());
    }
    let describe = |value: &HMIRValue| {
        value::describe(context.env(), value)
            .unwrap_or_else(|| format!("a value of '{}'", types::name(context.env(), value.ty())))
    };
    let names = match (value::as_type(first), value::as_type(&actual)) {
        (Some(first), Some(actual)) => {
            types::diagnostics::deduction_names(context.env(), first, actual, None)
        }
        _ => (describe(first), describe(&actual)),
    };
    Err(hmir_error(
        span,
        &typecheck::CONFLICTING_DEDUCTIONS,
        (parameter(function, index), names.0, names.1),
    ))
}

fn parameter(function: &HMIRFunction, index: usize) -> String {
    let local = function.params()[index];
    function
        .body()
        .local(local)
        .name()
        .map_or_else(|| index.to_string(), ToString::to_string)
}

pub(crate) fn undeduced(
    deduction: &Deduction,
    context: &LocalLoweringContext,
    mut index: usize,
    span: &TokenRange,
) -> CHLError {
    while deduction
        .slots
        .get(&index)
        .is_some_and(|slot| !slot.candidates.is_empty())
        && let Some(blocker) = blocking(deduction, &[], index, None)
    {
        index = blocker;
    }
    let subject = format!(
        "comptime argument '{}' of '{}'",
        parameter(deduction.function, index),
        symbol::name(context.env(), deduction.def)
    );
    let mut error = hmir_error(span, &typecheck::TEMPLATE_DEDUCTION, subject);
    let function = deduction.function;
    let inputs = deduction
        .inputs
        .iter()
        .map(|(&index, input)| (index, input.ty, &input.span, false));
    let recovered = deduction.slots.iter().flat_map(|(&index, slot)| {
        slot.candidates
            .iter()
            .map(move |candidate| (index, candidate.value.ty(), &candidate.span, true))
    });
    for (argument, actual, source, recovered) in inputs.chain(recovered) {
        let form = *function.signature().params()[argument].ty();
        if staged::references(function.body(), form).contains(&function.params()[index]) {
            let pattern = function.body().expr(form).span();
            let fallback = || format!("the type of argument '{}'", parameter(function, argument));
            let pattern = pattern_text(pattern).unwrap_or_else(fallback);
            let actual = types::name(context.env(), actual);
            let mut note = format!("could not deduce type '{pattern}' from type '{actual}'");
            if recovered {
                let argument = parameter(function, argument);
                note.push_str(&format!(" (recovered for comptime argument '{argument}')"));
            }
            error = error.with_note(note, Some(source));
        }
    }
    error
}

fn pattern_text(span: &TokenRange) -> Option<String> {
    let (file, start, end) = span.source_bounds()?;
    let source = std::fs::read_to_string(file).ok()?;
    let text = source.get(start..end)?.trim();
    (!text.is_empty()).then(|| text.to_owned())
}

fn instance(
    context: &LocalLoweringContext,
    def: HMIRDefID,
    mut ty: HMIRTypeID,
) -> Option<Vec<HMIRValue>> {
    let env = context.env();
    loop {
        if let Some((origin, args)) = env.resolver().generated.origin(ty)
            && origin == def
        {
            return Some(args.to_vec());
        }
        let HMIRTypeKind::Nominal(nominal) = *env.resolve_type_id(ty).kind() else {
            return None;
        };
        if nominal.is_strong() {
            return None;
        }
        ty = *nominal.inner();
    }
}

pub(crate) fn generates_type(function: &HMIRFunction) -> bool {
    let signature = function.signature();
    function.returns_type()
        && (function.transparent_body().is_some()
            || (0..signature.params().len()).all(|index| signature.is_comptime_param(index)))
}

pub(crate) fn generated(
    deduction: Deduction,
    context: &LocalLoweringContext,
    values: Vec<Option<HMIRValue>>,
    span: &TokenRange,
) -> Evaluation<Vec<Option<HMIRValue>>> {
    let Deduction {
        def, slots, inputs, ..
    } = deduction;
    let span = span.clone();
    Evaluation::Incomplete(Incomplete::new(
        context,
        &span.clone(),
        IncompleteReason::ExpectedType,
        None,
        move |context, body, expected| {
            let error = |deduction: &Deduction, context: &LocalLoweringContext, index| {
                let pattern = pattern_text(&span).unwrap_or_else(|| symbol::name(context.env(), def));
                let actual = types::name(context.env(), expected);
                undeduced(deduction, context, index, &span).with_note(
                    format!("could not deduce '{pattern}' from expected type '{actual}'"),
                    None,
                )
            };
            let direct = instance(context, def, expected);
            let expected = context.env().referent(expected);
            let direct = direct.or_else(|| instance(context, def, expected));
            let function = symbol::function(context.env_mut(), def)?;
            let mut values = values;
            let mut deduction = Deduction {
                function: &function,
                def,
                slots,
                inputs,
            };
            let mut frame = if let Some(instance) = direct {
                for (index, bound) in instance.into_iter().enumerate() {
                    if values[index].is_none()
                        && let Some(slot) = deduction.slots.get_mut(&index)
                    {
                        slot.evidence = Some(bound);
                        slot.candidates.clear();
                    }
                }
                None
            } else if let Some(root) = function.structural_body() {
                let mut frame = Frame::new(&function, def, ComptimeContext::of(def), false);
                for (index, value) in values.iter().enumerate() {
                    if let Some(value) = value {
                        frame.argument(context, index, value.clone(), &span)?;
                    }
                }
                matching::unify(
                    &mut deduction,
                    context,
                    &mut frame,
                    Form::new(function.body(), root),
                    expected,
                    &span,
                )?;
                Some(frame)
            } else {
                let index = deduction.first_open().expect("a suspended call has an open argument");
                return Err(error(&deduction, context, index).into());
            };
            bind(&mut deduction, context, frame.as_mut(), body, &mut values, &span)?;
            if let Some(index) = deduction.first_open() {
                return Err(error(&deduction, context, index).into());
            }
            Ok(Evaluation::Ready(values))
        },
    ))
}
