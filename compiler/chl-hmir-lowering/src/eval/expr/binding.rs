use chl_hmir::{
    HMIRBodyContext,
    body::HMIRLocalID,
    expr::{HMIRExprID, HMIRExprKind},
    ty::{Contextuality, HMIRExprTypeKind, HMIRTypeID, HMIRTypeKind, context::HMIRTypeContext},
};
use chl_log::{
    CHLResult,
    catalogue::{mir, typecheck},
    error::{CHLError, CHLRawError, context::from_token_range, message::CHLErrorMessage},
};
use chl_tokens::TokenRange;

use crate::{
    emit,
    env::{
        function::{EvaluationID, FnContext, LocalLoweringContext},
        resolver::demand,
    },
    eval::{
        EvalResult, coerce,
        control::{self, closing},
        deduce, eval_annotation, eval_expected,
        expr::place,
        flow::{self, ComptimeStop, EvalExit, Evaluation, RuntimeStop, StopReason},
        staged, storage, types,
    },
    log::hmir_error,
    value::{self, HMIRValue, HMIRValueKind, immediate::{HMIRImmValue, ReifyBody}},
};

pub(crate) fn eval_local(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    local: HMIRLocalID,
) -> EvalResult<Evaluation<HMIRValue>> {
    let value = lookup(context, body, span, local)?;
    let value = coerce::collapse(context, value, span)?;
    let referent = context.env().referent(value.ty());
    match context.env().resolve_kind(referent) {
        HMIRTypeKind::Staged(..) if context.is_runtime() => staged::splice(context, value, span),
        _ => Ok(Evaluation::Ready(value)),
    }
}

pub(crate) fn lookup(
    context: &LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    local: HMIRLocalID,
) -> CHLResult<HMIRValue> {
    if let Some(value) = context.get_local(&local) {
        return Ok(value.clone());
    }
    let subject = match body.local(local).name() {
        Some(name) => format!("variable '{name}'"),
        None => "this variable".into(),
    };
    if context.is_runtime() && !context.detached_from_comptime() {
        return Err(hmir_error(
            span,
            &typecheck::CANNOT_INFER,
            format!("the type of {subject} from its initializer"),
        ));
    }
    Err(unavailable(context, local, span, subject))
}

pub(crate) struct UnavailableLocal {
    pub(crate) local: HMIRLocalID,
    pub(crate) evaluation: EvaluationID,
    subject: String,
}

impl CHLErrorMessage for UnavailableLocal {
    fn code(&self) -> String {
        mir::COMPTIME_UNAVAILABLE.code.into()
    }

    fn message(&self) -> String {
        (mir::COMPTIME_UNAVAILABLE.message)(self.subject.clone())
    }
}

pub(crate) fn unavailable(
    context: &LocalLoweringContext,
    local: HMIRLocalID,
    span: &TokenRange,
    subject: String,
) -> CHLError {
    let message = UnavailableLocal {
        local,
        evaluation: context.evaluation(),
        subject,
    };
    CHLError::new(CHLRawError(Box::new(message)), from_token_range(span))
}

// A declaration is a statement, and evaluates to unit. Each evaluation binds a fresh instance of the local, so a
// binding left by an earlier evaluation of the same declaration, as a comptime loop makes, is forgotten first
pub(crate) fn eval_let(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    local_id: HMIRLocalID,
    initializer: Option<HMIRExprID>,
) -> EvalResult<Evaluation<HMIRValue>> {
    let local = body.local(local_id);
    if local.comptime() && context.is_runtime() {
        todo!("comptime let binding in a runtime context");
    }

    let adoption = initializer.and_then(|initializer| place::adoption(body, initializer));
    if is_auto_reference(body, local.ty()) {
        let kind = ("a reference".into(), "a local variable declaration".into());
        return Err(hmir_error(span, &typecheck::INVALID_CONTEXT, kind).into());
    }
    let declared = eval_annotation(context, body, local.ty())?;
    if let Some(ty) = declared.known().copied()
        && context.is_runtime()
        && staged::is_code(context, ty)
    {
        types::require_nonreference(context.env(), ty, "a local variable declaration", span)?;
        let Some(initializer) = initializer else {
            let kind = (
                "staged local".into(),
                "a declaration without an initializer".into(),
            );
            return Err(hmir_error(span, &typecheck::INVALID_CONTEXT, kind).into());
        };
        let value = staged::argument(context, body, initializer, ty)?;
        return value.map(context, move |context, value| {
            emit::storage::bind_local(context, local_id, value);
            Ok(value::unit(context.env()))
        });
    }
    if let Some((operand, unsafe_)) = adoption {
        return place::adopt(context, body, span, local_id, declared, operand, unsafe_);
    }
    let infer_mode = body.is_polymorphic_type(local.ty()) && initializer.is_some();
    let storage = match declared.known().copied().filter(|_| !infer_mode) {
        Some(ty) if demand::complete(context.env_mut(), ty)? => {
            Some(declare(context, body, local_id, ty, span)?)
        }
        _ => None,
    };
    let initialized = storage.is_some()
        && declared
            .known()
            .is_some_and(|ty| live_on_declaration(context.env(), *ty));
    if initialized && let Some(storage) = &storage {
        storage::initialize(context, storage, None, span)?;
    }

    let Some(initializer) = initializer else {
        let ty = declared.complete(context, body, None)?;
        let ty = types::instantiate(context.env_mut(), ty, Contextuality::Contextual, span)?;
        let storage = match storage {
            Some(storage) => storage,
            None => declare(context, body, local_id, ty, span)?,
        };
        if !initialized && live_on_declaration(context.env(), ty) {
            storage::initialize(context, &storage, None, span)?;
        }
        return Ok(Evaluation::Ready(value::unit(context.env())));
    };

    let is_runtime = context.is_runtime();
    let expected = declared.known().copied();
    let value = eval_expected(context, body, initializer, expected)?;
    let value = deduce::complete(context, body, value, expected, span)?;
    let span = span.clone();
    let inferred_whole = matches!(body.expr(local.ty()).kind(), HMIRExprKind::Hole(_));
    value.and_then(context, body, move |context, body, value| {
        let declared = match declared.known() {
            Some(&ty) if infer_mode => {
                Evaluation::Ready(types::infer(context.env_mut(), ty, value.ty(), &span)?)
            }
            _ => declared,
        };
        let value = match declared.known() {
            Some(ty) => coerce::implicit::standard(context, value, *ty, &span)?,
            None => value,
        };
        let value = coerce::collapse(context, value, &span)?;
        let closure = matches!(
            value.kind(),
            HMIRValueKind::Immediate(HMIRImmValue::Reify {
                body: ReifyBody::Closure(_),
                ..
            })
        );
        let inferred = types::qualify::value(context, value.ty(), &span);
        declared
            .try_complete(context, body, Some(inferred))?
            .and_then(context, body, move |context, body, ty| {
                let direct_fn = context.env().is_function(ty)
                    && ((inferred_whole && (value.is_application() || closure))
                        || (is_runtime && !types::runtime_function(context.env(), ty)));
                if direct_fn {
                    let value = if closure {
                        value
                    } else {
                        coerce::implicit::standard(context, value, ty, &span)?
                    };
                    emit::storage::bind_local(context, local_id, value);
                    return Ok(Evaluation::Ready(value::unit(context.env())));
                }
                let value = coerce::implicit::standard(context, value, ty, &span)?;
                let storage = match storage {
                    Some(storage) => storage,
                    None => declare(context, body, local_id, ty, &span)?,
                };
                if initialized {
                    emit::storage::write(context, &storage, &value, &span)?;
                } else {
                    storage::initialize(context, &storage, Some(&value), &span)?;
                }
                Ok(Evaluation::Ready(value::unit(context.env())))
            })
    })
}

fn live_on_declaration(env: &crate::env::HMIREnvironment, ty: HMIRTypeID) -> bool {
    !types::owned_traits(env, ty).move_semantics.is_nocopy()
        && !types::contains_nonnull_pointer(env, ty)
}

fn is_auto_reference(body: &HMIRBodyContext, declared: HMIRExprID) -> bool {
    let HMIRExprKind::Type(ty) = body.expr(declared).kind() else {
        return false;
    };
    let HMIRExprTypeKind::ReferenceTo { mut inner, .. } = *ty.kind() else {
        return false;
    };
    loop {
        match body.expr(inner).kind() {
            HMIRExprKind::Hole(_) => return true,
            HMIRExprKind::Type(ty) => match ty.kind() {
                HMIRExprTypeKind::Nominal(nominal) if !nominal.is_strong() => {
                    inner = *nominal.inner()
                }
                _ => return false,
            },
            _ => return false,
        }
    }
}

fn declare(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    local_id: HMIRLocalID,
    ty: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let local = body.local(local_id);
    types::require_nonreference(context.env(), ty, "a local variable declaration", span).map_err(
        |error| error.with_note("use '&' to store a pointer to the referent", None),
    )?;
    if context.is_runtime() && context.env().is_function(ty) {
        let requirement = (
            "local variable".into(),
            "an object type".into(),
            Some(types::name(context.env(), ty)),
        );
        let hint = "take the function's address with '&' to store it";
        return Err(hmir_error(span, &typecheck::TYPE_REQUIREMENT, requirement).with_note(hint, None));
    }
    if context.is_runtime() {
        types::require_runtime(context.env(), ty, span)?;
    }
    if !demand::complete(context.env_mut(), ty)? {
        let subject = format!("variable of type '{}'", types::name(context.env(), ty));
        return Err(hmir_error(span, &typecheck::INCOMPLETE_TYPE, subject));
    }

    let storage = emit::storage::allocate(context, ty, local.name().cloned(), span)?;
    emit::storage::bind_local(context, local_id, storage.clone());

    Ok(storage)
}

pub(crate) fn eval_block(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    statements: &[HMIRExprID],
    scoped: bool,
    yields: bool,
    expected: Option<HMIRTypeID>,
) -> EvalResult<Evaluation<HMIRValue>> {
    if !scoped {
        return eval_statements(context, body, span, statements, true, expected);
    }

    let scope = emit::open_scope(context);
    if yields {
        match context.context_mut() {
            FnContext::Runtime(runtime) => runtime
                .scopes_mut()
                .control_mut(scope)
                .begin_yield(expected),
            FnContext::Comptime(comptime) => comptime
                .scopes_mut()
                .control_mut(scope)
                .begin_yield(expected),
        }
    }
    let result = eval_statements(context, body, span, statements, false, None);
    let result = if yields {
        yielded(context, body, scope, result, span)
    } else {
        result
    };
    closing(context, body, result, span)
}

pub(crate) fn yielded(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    scope: usize,
    result: EvalResult<Evaluation<HMIRValue>>,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    if !context.is_runtime() {
        return flow::catch(result, |stop| match stop {
            StopReason::Comptime(ComptimeStop::Yield(value)) => Ok(Evaluation::Ready(value)),
            stop => Err(EvalExit::stop(stop)),
        });
    }
    let span = span.clone();
    flow::catch_diverged(result)?.and_then(context, body, move |context, _, value| {
        let block = emit::runtime::flow::current_block(context);
        let mut exits = context
            .runtime_mut()
            .scopes_mut()
            .control_mut(scope)
            .end_yield();
        match value {
            Some(value) if exits.is_empty() => return Ok(Evaluation::Ready(value)),
            Some(value) => exits.push((block, value)),
            None => {}
        }
        let env = context.env();
        let voids = exits
            .iter()
            .filter(|(_, value)| env.is_void(value.ty()))
            .count();
        if voids != 0 && voids != exits.len() {
            let subject = "every path of an expression block".into();
            return Err(hmir_error(&span, &typecheck::MISSING_YIELD, subject).into());
        }
        control::merge(context, exits, false, None, &span)
    })
}

fn eval_statements(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    statements: &[HMIRExprID],
    keep_last: bool,
    expected: Option<HMIRTypeID>,
) -> EvalResult<Evaluation<HMIRValue>> {
    let mut dead = false;
    for (index, statement) in statements.iter().enumerate() {
        let final_statement = index + 1 == statements.len();
        let last = keep_last && final_statement;
        let result = eval_expected(
            context,
            body,
            *statement,
            if last { expected } else { None },
        );
        if matches!(
            &result,
            Err(EvalExit::Stop(stop)) if matches!(stop.as_ref(), StopReason::Runtime(RuntimeStop::Diverged))
        ) {
            if final_statement {
                // A yield can leave its block open until the enclosing expression merges its result.
                context.runtime_mut().terminate();
                return result;
            }
            dead = true;
            emit::runtime::flow::enter_unreachable(context);
            continue;
        }
        if last && dead && !emit::runtime::flow::is_reachable(context) {
            result?;
            return flow::diverged();
        }
        if last {
            return result;
        }
        match result {
            Ok(Evaluation::Incomplete(pending)) if pending.is_yielding() => {
                let remaining = statements[index + 1..].to_vec();
                let span = span.clone();
                let pending = Evaluation::Incomplete(pending);
                return pending.and_then(context, body, move |context, body, _| {
                    eval_statements(context, body, &span, &remaining, keep_last, expected)
                });
            }
            result => {
                let value = (result)?.ready()?;
                if context.is_runtime()
                    && !context.expectations().is_unevaluated()
                    && let Some(ty) = value::as_type(&value)
                {
                    let subject = (
                        format!("type '{}'", types::name(context.env(), ty)),
                        "a runtime expression".into(),
                    );
                    let span = body.expr(*statement).span();
                    return Err(hmir_error(span, &typecheck::INVALID_CONTEXT, subject).into());
                }
                if !context.env().is_reference(value.ty()) && context.env().is_nodrop(value.ty()) {
                    let ty = types::name(context.env(), value.ty());
                    let span = body.expr(*statement).span();
                    return Err(hmir_error(span, &typecheck::NODROP_DISCARDED, ty).into());
                }
            }
        };
    }
    if dead && !emit::runtime::flow::is_reachable(context) {
        return flow::diverged();
    }
    Ok(Evaluation::Ready(value::unit(context.env())))
}

// Evaluates an expression in a scope of its own; a 'place' result is kept as the place it designates, unless the
// expression is a block
pub(crate) fn eval_scoped(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    expr: HMIRExprID,
    place: bool,
    expected: Option<HMIRTypeID>,
) -> EvalResult<Evaluation<HMIRValue>> {
    let node = body.expr(expr);
    if matches!(node.kind(), HMIRExprKind::Block { scoped: true, .. }) {
        return eval_expected(context, body, expr, expected);
    }

    let span = node.span();
    emit::open_scope(context);
    let result = eval_expected(context, body, expr, expected);
    let result = if place {
        result
    } else {
        let span = span.clone();
        let partial = |value: &HMIRValue| value::as_type(value).map(|_| value.clone());
        result.and_then(|result| {
            result.chain(
                context,
                body,
                expected,
                partial,
                move |context, _, value, _| {
                    Ok(Evaluation::Ready(coerce::promotion::std_rvalue(
                        context, value, &span,
                    )?))
                },
            )
        })
    };
    closing(context, body, result, span)
}
