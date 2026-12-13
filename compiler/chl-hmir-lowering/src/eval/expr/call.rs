pub(crate) mod contract;
pub(crate) mod dependent;
mod diagnostic;
pub(crate) mod lifted;

use chl_hmir::{
    HMIRBodyContext, HMIRDefID, HMIRFnSignature, HMIRFunction, HMIRFunctionStage,
    expr::HMIRExprID,
    ty::{Contextuality, HMIRTypeID, HMIRTypeKind, PointerKind, context::HMIRTypeContext},
};
use chl_log::{
    CHLResult,
    catalogue::{mir, typecheck},
};
use chl_mir::MIRInstructionKind;
use chl_tokens::TokenRange;
use chl_util::identifier::CHLIdent;

use crate::{
    emit,
    env::function::{ComptimeContext, FnContext, LocalLoweringContext},
    eval::{
        EvalResult,
        aggregate::variant,
        coerce, comptime, eval, eval_expected, expr,
        flow::{self, Evaluation},
        place, staged, symbol, types,
    },
    log::hmir_error,
    value::{
        self, HMIRApplication, HMIRValue, HMIRValueKind, address::Addressable,
        immediate::{HMIRImmValue, ReifyBody},
    },
};

pub(crate) fn eval_call(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    callee: HMIRExprID,
    args: &[HMIRExprID],
    named: &[(CHLIdent, HMIRExprID)],
) -> EvalResult<Evaluation<HMIRValue>> {
    let callee_span = body.expr(callee).span().clone();
    let (span, args, named) = (span.clone(), args.to_vec(), named.to_vec());
    eval(context, body, callee)?.chain(
        context,
        body,
        None,
        |_| None,
        move |context, body, callee, expected| {
            let callee = coerce::collapse(context, callee, &span)?;
            apply(context, body, &span, &callee_span, callee, &args, &named)?
                .try_complete(context, body, expected)
        },
    )
}

pub(crate) fn apply_type(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    callee: HMIRValue,
) -> EvalResult<Evaluation<HMIRValue>> {
    let env = context.env();
    let mut ty = callee.ty();
    while let Some(inner) = env.reference_inner(ty) {
        ty = inner;
    }
    let ty = env.pointer_inner(ty).unwrap_or(ty);
    let HMIRTypeKind::Function { signature, .. } = env.resolve_kind(ty) else {
        return Ok(Evaluation::Ready(callee));
    };
    if !context.is_comptime()
        || signature.is_variadic()
        || !matches!(
            env.resolve_kind(*signature.return_type()),
            HMIRTypeKind::Type(_)
        )
    {
        return Ok(Evaluation::Ready(callee));
    }
    if !signature.params().is_empty() {
        let (base, applied) = match value::into_application(callee.clone()) {
            Ok(application) => (*application.callee, application.args),
            Err(callee) => (callee, Vec::new()),
        };
        let Some(def) = value::as_function(&base) else {
            return Ok(Evaluation::Ready(callee));
        };
        let function = symbol::function(context.env_mut(), def)?;
        if !accepts_empty(&function, &applied) {
            return Ok(Evaluation::Ready(callee));
        }
    }
    let callee = coerce::collapse(context, callee, span)?;
    apply(context, body, span, span, callee, &[], &[])
}

fn defaulted(function: Option<&HMIRFunction>, index: usize) -> bool {
    function
        .and_then(|function| function.prototype().params().get(index))
        .is_some_and(|param| param.default().is_some())
}

fn required<'a>(
    function: Option<&'a HMIRFunction>,
    applied: &'a [Option<HMIRValue>],
    count: usize,
) -> impl Iterator<Item = usize> + 'a {
    (0..count).filter(move |&index| {
        !applied.get(index).is_some_and(Option::is_some) && !defaulted(function, index)
    })
}

pub(crate) fn accepts_empty(function: &HMIRFunction, applied: &[Option<HMIRValue>]) -> bool {
    !function.signature().is_variadic()
        && required(Some(function), applied, function.signature().params().len())
            .next()
            .is_none()
}

// Binds the arguments of a call to the parameters of its callee, evaluates them, and calls the callee with the
// values, or curries it with them where the call is partial
fn apply(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    callee_span: &TokenRange,
    callee: HMIRValue,
    args: &[HMIRExprID],
    named: &[(CHLIdent, HMIRExprID)],
) -> EvalResult<Evaluation<HMIRValue>> {
    let callee = match staged::is_code(context, callee.ty()) {
        true => comptime::known(context, &callee).unwrap_or(callee),
        false => callee,
    };
    if staged::applies(context, &callee) {
        if let Some((_, argument)) = named.first() {
            let named = ("a named argument".into(), "a staged expression call".into());
            let span = body.expr(*argument).span();
            return Err(hmir_error(span, &typecheck::INVALID_CONTEXT, named).into());
        }
        return staged::apply(context, body, callee, args, span);
    }

    let callee = callable(context, callee, span)?;
    let (callee, applied) = match value::into_application(callee) {
        Ok(application) => (*application.callee, application.args),
        Err(callee) => (callee, Vec::new()),
    };
    let (callee, signature) = coerce_callee(context, callee, span)?;
    let def = value::as_function(&callee);

    // Only a callee that names a function knows the names and the defaults of its parameters
    let function = def
        .map(|def| symbol::function(context.env_mut(), def))
        .transpose()?;
    let declared = def.zip(function.as_deref());
    let function = declared.map(|(_, function)| function);
    let name = name(context, &callee);
    let (args, partial) = bind(
        function, &signature, &applied, body, args, named, &name, span,
    )?;

    let referent = context.env().referent(callee.ty());
    let adapted = context.is_comptime()
        && signature.stage() == HMIRFunctionStage::Comptime
        && match def {
            Some(def) => {
                let original = symbol::value_type(context.env_mut(), def)?;
                original != referent
                    && matches!(context.env().resolve_kind(original),
                    HMIRTypeKind::Function { signature: supplied, .. }
                        if types::accepts_callback(context.env(), supplied, &signature))
            }
            None => false,
        };
    if let Some((def, function)) = declared.filter(|(_, function)| {
        !adapted
            && (dependent::applies(context, referent)
                || function.prototype().is_constexpr()
                    && args
                        .iter()
                        .flatten()
                        .any(|&arg| lifted::quotation(body, arg).is_some()))
    }) {
        if !partial {
            context_require(context, span, signature.contract().is_safe(), false)?;
        }
        return dependent::call(
            context,
            body,
            def,
            function,
            applied,
            &args,
            partial,
            None,
            span,
            callee_span,
        );
    }
    let values = arguments(context, body, &signature, declared, applied, &args, partial)?;
    if partial {
        return Ok(Evaluation::Ready(curry(context, callee, values, &signature, span)?));
    }
    hmir_call(
        context,
        span,
        callee,
        values.into_iter().flatten().collect(),
    )
}

// The argument of each parameter of a callee, then those past the parameters of a variadic one:
//   - 'named' bind the parameters that have a default, by name;
//   - 'args' bind the parameters that have none, in order, less those that 'applied' has bound.
// A call that leaves one of the latter unbound is partial, which only a call whose every argument binds a comptime
// parameter may be
pub(crate) fn bind<T>(
    function: Option<&HMIRFunction>,
    signature: &HMIRFnSignature<T>,
    applied: &[Option<HMIRValue>],
    body: &HMIRBodyContext,
    args: &[HMIRExprID],
    named: &[(CHLIdent, HMIRExprID)],
    name: &str,
    span: &TokenRange,
) -> CHLResult<(Vec<Option<HMIRExprID>>, bool)> {
    let params = signature.params();
    let declared = function.map_or(&[][..], |function| function.prototype().params());
    let defaulted = |index| defaulted(function, index);
    let is_applied = |index: usize| applied.get(index).is_some_and(Option::is_some);

    let mut bound = vec![None; params.len()];
    for (argument, expr) in named {
        let named = |index: &usize| defaulted(*index) && declared[*index].name() == Some(argument);
        let arg_span = body.expr(*expr).span();
        let Some(index) = (0..params.len()).find(named) else {
            let unknown = (format!("'{name}'"), argument.to_string());
            return Err(hmir_error(arg_span, &typecheck::UNKNOWN_PARAMETER, unknown));
        };
        if is_applied(index) || bound[index].is_some() {
            let duplicate = (
                format!("argument '{argument}'"),
                format!("call to '{name}'"),
            );
            return Err(hmir_error(arg_span, &typecheck::DUPLICATE_ITEM, duplicate));
        }
        bound[index] = Some(*expr);
    }

    let positional = required(function, applied, params.len());
    let positional = positional.collect::<Vec<_>>();
    for (index, expr) in positional.iter().zip(args) {
        bound[*index] = Some(*expr);
    }
    let partial = args.len() < positional.len();
    let curries = (!args.is_empty() || !named.is_empty())
        && (0..params.len())
            .all(|index| bound[index].is_none() || signature.is_comptime_param(index));
    if (partial && !curries) || (args.len() > positional.len() && !signature.is_variadic()) {
        let counts = (
            format!("'{name}'"),
            positional.len(),
            args.len(),
            signature.is_variadic(),
        );
        let mut error = hmir_error(span, &typecheck::ARGUMENT_COUNT, counts);
        if args.len() == positional.len() + 1 {
            let mut available = (0..params.len())
                .filter(|&index| defaulted(index) && !is_applied(index) && bound[index].is_none());
            if let (Some(index), None) = (available.next(), available.next())
                && let Some(name) = declared[index].name()
            {
                error = error.with_note(
                    format!("'{name}' has a default and can be supplied by name as '.{name} = …'"),
                    None,
                );
            }
        }
        return Err(error);
    }
    bound.extend(args.iter().skip(positional.len()).map(|arg| Some(*arg)));
    Ok((bound, partial))
}

// The value of each argument of a call that is emitted as it is. A parameter without one takes its default,
// unless the call is partial, which leaves it open
fn arguments(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    signature: &HMIRFnSignature<HMIRTypeID>,
    declared: Option<(HMIRDefID, &HMIRFunction)>,
    applied: Vec<Option<HMIRValue>>,
    args: &[Option<HMIRExprID>],
    partial: bool,
) -> EvalResult<Vec<Option<HMIRValue>>> {
    let mut applied = applied.into_iter();
    let mut values = Vec::with_capacity(args.len());
    for (index, arg) in args.iter().enumerate() {
        let param = signature.params().get(index).map(|param| *param.ty());
        values.push(match (applied.next().flatten(), *arg, param) {
            (Some(value), _, _) => Some(value),
            (None, Some(arg), Some(ty))
                if signature.stage() == HMIRFunctionStage::Comptime
                    && staged::is_code(context, ty) =>
            {
                Some(staged::argument(context, body, arg, ty)?.ready()?)
            }
            (None, Some(arg), Some(ty)) => {
                let value = eval_expected(context, body, arg, Some(ty))?.complete(
                    context,
                    body,
                    Some(ty),
                )?;
                let ty = types::infer(context.env_mut(), ty, value.ty(), body.expr(arg).span())?;
                Some(coerce::implicit::standard(
                    context,
                    value,
                    ty,
                    body.expr(arg).span(),
                )?)
            }
            (None, Some(arg), None) => {
                let value = eval(context, body, arg)?.complete(context, body, None)?;
                Some(coerce::default_argument(
                    context,
                    value,
                    body.expr(arg).span(),
                )?)
            }
            (None, None, Some(ty)) => match declared {
                Some((def, function))
                    if !partial && function.prototype().params()[index].default().is_some() =>
                {
                    Some(default(context, def, function, index, ty, &[])?.ready()?)
                }
                _ => None,
            },
            (None, None, None) => None,
        });
    }
    Ok(values)
}

// 'callee' partially applied to 'values', each of which binds a comptime parameter and so is known here
pub(crate) fn curry(
    context: &mut LocalLoweringContext,
    callee: HMIRValue,
    values: Vec<Option<HMIRValue>>,
    signature: &HMIRFnSignature<HMIRTypeID>,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let signature = types::residual(signature, |index| values[index].is_some());
    let ty = types::realize(
        context.env_mut(),
        HMIRTypeKind::Function { signature, decays: false },
        span,
    );
    let value = value::application(
        context.env(),
        ty,
        HMIRApplication {
            callee: Box::new(callee),
            args: values,
        },
    );
    comptime::converge(context, value, span)
}

pub fn default(
    context: &mut LocalLoweringContext,
    def: HMIRDefID,
    function: &HMIRFunction,
    index: usize,
    ty: HMIRTypeID,
    values: &[Option<HMIRValue>],
) -> EvalResult<Evaluation<HMIRValue>> {
    let prototype = function.prototype();
    let default = prototype.params()[index]
        .default()
        .expect("a parameter left to its default has one");
    let body = prototype.defaults();
    let references = staged::references(body, default);
    let comptime = FnContext::Comptime(ComptimeContext::new());
    let evaluation = context.evaluation();
    let mut child = context
        .child(None, comptime, Some(evaluation))
        .sourced(def.brand());
    let mut dependent = false;
    for (index, (parameter, value)) in prototype.params().iter().zip(values).enumerate() {
        if let Some(local) = parameter.default_local()
            && references.contains(&local)
            && function.signature().is_comptime_param(index)
        {
            if let Some(value) = value {
                emit::storage::bind_local(&mut child, local, value.clone());
            }
            dependent = true;
        }
    }
    let result = comptime::freeze(&mut child, body, default, Some(ty))?;
    if dependent {
        let span = body.expr(default).span().clone();
        result.map(&mut child, move |context, value| {
            comptime::independent(context, value, "a default argument", &span).map(Into::into)
        })
    } else {
        Ok(result)
    }
}

// Calls 'callee', which is not curried, with a value for each of its parameters
pub(crate) fn hmir_call(
    context: &mut LocalLoweringContext,
    span: &TokenRange,
    callee: HMIRValue,
    args: Vec<HMIRValue>,
) -> EvalResult<Evaluation<HMIRValue>> {
    let (callee, signature) = coerce_callee(context, callee, span)?;
    let params = signature.params();
    if args.len() < params.len() || (args.len() > params.len() && !signature.is_variadic()) {
        let counts = (
            format!("'{}'", name(context, &callee)),
            params.len(),
            args.len(),
            signature.is_variadic(),
        );
        return Err(hmir_error(span, &typecheck::ARGUMENT_COUNT, counts).into());
    }

    let closure = match callee.kind() {
        HMIRValueKind::Immediate(HMIRImmValue::Reify {
            body: ReifyBody::Closure(quote),
            ..
        }) if context.is_comptime() => Some(quote),
        _ => None,
    };
    let constructor = match *callee.kind() {
        HMIRValueKind::Immediate(HMIRImmValue::Constructor { ty, variant }) => Some((ty, variant)),
        _ => None,
    };
    if constructor.is_none() {
        context_require(context, span, signature.contract().is_safe(), false)?;

        let referent = context.env().referent(callee.ty());
        if closure.is_none() && dependent::applies(context, referent) {
            let Some(def) = value::as_function(&callee) else {
                let unavailable = "this function".into();
                return Err(hmir_error(span, &mir::COMPTIME_UNAVAILABLE, unavailable).into());
            };
            let mode = params
                .iter()
                .zip(&args)
                .filter(|(param, _)| types::polymorphic(context.env(), *param.ty()))
                .map(|(_, arg)| types::contextuality(context.env(), arg.ty()))
                .fold(Contextuality::Independent, Contextuality::max);
            let result =
                types::instantiate(context.env_mut(), *signature.return_type(), mode, span)?;
            let values = args.into_iter().map(Some).collect();
            let value = dependent::apply(context, def, values, &[], span)?;
            if context.is_runtime() || signature.stage() != HMIRFunctionStage::Comptime {
                return Ok(value);
            }
            let span = span.clone();
            return value.map(context, move |context, value| {
                coerce::implicit::standard(context, value, result, &span)
            });
        }
    }

    let mut values = Vec::with_capacity(args.len());
    for (index, value) in args.into_iter().enumerate() {
        values.push(match params.get(index) {
            Some(param) => coerce::implicit::standard(context, value, *param.ty(), span)?,
            None => coerce::default_argument(context, value, span)?,
        });
    }
    let return_type = *signature.return_type();
    if let Some(quote) = closure {
        return staged::call_closure(context, quote.get(), &values, return_type, span);
    }
    match (constructor, value::as_function(&callee)) {
        (Some((ty, variant)), _) if !context.is_runtime() => {
            let payload = values.into_iter().next();
            let value = variant::construct(context, ty, variant, payload, span)?;
            Ok(Evaluation::Ready(value))
        }
        (None, Some(def)) if !context.is_unevaluated() => {
            contract::call(context, def, &values, span, |context| {
                finish(context, &callee, &values, return_type, span)
            })
        }
        _ => finish(context, &callee, &values, return_type, span),
    }
}

// To simplify semantics, all function callees are unified into fn& types. Whether a direct or indirect
// call is generated at runtime depends on the underlying MIRValue produced, not on the type.
// A callee read out of the storage holding it, unless it names a function itself
fn callable(
    context: &mut LocalLoweringContext,
    callee: HMIRValue,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let env = context.env();
    match env.is_function(env.referent(callee.ty())) {
        true => Ok(callee),
        false => coerce::promotion::std_rvalue(context, callee, span),
    }
}

fn coerce_callee(
    context: &mut LocalLoweringContext,
    callee: HMIRValue,
    span: &TokenRange,
) -> CHLResult<(HMIRValue, HMIRFnSignature<HMIRTypeID>)> {
    let callee = callable(context, callee, span)?;
    let ty = callee.ty();
    let (subject, ty) = match *context.env().resolve_kind(ty) {
        HMIRTypeKind::ReferenceTo { inner, .. } => (inner, ty),
        HMIRTypeKind::PointerTo { inner: base, kind } => {
            if kind == PointerKind::Standard && context.env().settings().assertions() {
                place::require_nonnull(
                    context,
                    &callee,
                    "Attempted to dereference a null pointer",
                    span,
                )?;
            }
            (base, types::reference(context.env_mut(), base, None, span))
        }
        _ => (ty, types::reference(context.env_mut(), ty, None, span)),
    };
    let HMIRTypeKind::Function { signature, .. } = context.env().resolve_kind(subject) else {
        let kind = (types::name(context.env(), callee.ty()), "callable".into());
        return Err(hmir_error(span, &typecheck::UNEXPECTED_KIND, kind));
    };
    let signature = signature.clone();
    let callee = callee.with_ty(ty);
    let callee = if context.is_comptime() && matches!(callee.kind(), HMIRValueKind::Reference(_)) {
        emit::storage::read(context, &callee, span)?.with_ty(ty)
    } else {
        callee
    };
    Ok((callee, signature))
}

fn name(context: &LocalLoweringContext, callee: &HMIRValue) -> String {
    match callee.kind() {
        HMIRValueKind::Immediate(HMIRImmValue::Address(address))
            if let Addressable::Def(def) = address.base() =>
        {
            context
                .env()
                .symbols()
                .resolve_definition(*def)
                .name()
                .to_string()
        }

        HMIRValueKind::Immediate(HMIRImmValue::Constructor { ty, variant }) => {
            variant::name(context.env(), *ty, *variant)
        }

        _ => "function".into(),
    }
}

fn context_require(
    context: &LocalLoweringContext,
    span: &TokenRange,
    safe: bool,
    pure: bool,
) -> CHLResult<()> {
    if !safe {
        expr::require_nonsafe(context, span, "call to non-safe function")?;
    }

    if !pure {
        expr::require_impure(context, span, "call to a user-defined function")?;
    }

    Ok(())
}

pub fn finish(
    context: &mut LocalLoweringContext,
    callee: &HMIRValue,
    args: &[HMIRValue],
    return_type: HMIRTypeID,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    if context.expectations().requires_constexpr() {
        require_constexpr_callee(context, callee, span)?;
    }
    let result = match context.is_unevaluated() {
        true => HMIRValue::new(
            return_type,
            emit::runtime::register(context, return_type, span)?,
        ),
        false => emit::call(context, callee, args, return_type, span)?,
    };

    match context.env().resolve_kind(return_type) {
        HMIRTypeKind::Unreachable => {
            context
                .runtime_mut()
                .emit(MIRInstructionKind::Unreachable, span.clone());

            flow::diverged()
        }

        _ => Ok(Evaluation::Ready(result)),
    }
}

fn require_constexpr_callee(
    context: &mut LocalLoweringContext,
    callee: &HMIRValue,
    span: &TokenRange,
) -> CHLResult<()> {
    let base = match value::into_application(callee.clone()) {
        Ok(application) => *application.callee,
        Err(callee) => callee,
    };
    if matches!(
        base.kind(),
        HMIRValueKind::Immediate(
            HMIRImmValue::Constructor { .. }
                | HMIRImmValue::Reify {
                    body: ReifyBody::Closure(_),
                    ..
                },
        )
    ) {
        return Ok(());
    }
    if let Some(def) = value::as_function(&base) {
        let function = symbol::function(context.env_mut(), def)?;
        if function.signature().stage() == HMIRFunctionStage::Comptime
            || function.prototype().is_constexpr()
        {
            return Ok(());
        }
        return Err(diagnostic::require_constexpr_error(context, def, span));
    }
    Err(hmir_error(span, &mir::COMPTIME_UNAVAILABLE, "this function".into())
        .with_note("closures must be 'constexpr'; use 'emit' for runtime-only code", None))
}
