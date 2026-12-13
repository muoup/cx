mod generated;

use std::{mem, rc::Rc};

use chl_hmir::{
    HMIRBodyContext, HMIRDefID, HMIRFnSignature, HMIRFunction, HMIRFunctionStage,
    body::HMIRLocalID,
    expr::{HMIRExprID, HMIRExprKind},
    ty::{HMIRTypeID, HMIRTypeKind, context::HMIRTypeContext},
    unit::function::HMIRFnParam,
};
use chl_log::{
    CHLResult,
    catalogue::{analysis, mir, typecheck},
};
use chl_mir::MIRFunctionID;
use chl_tokens::TokenRange;

use crate::{
    emit,
    env::{
        HMIREnvironment,
        function::{ComptimeContext, FnContext, LocalLoweringContext},
        generation::Generation,
        resolver::demand,
    },
    eval::{
        EvalResult,
        call::{
            contract, curry, default as default_argument,
            diagnostic::{DiagnosticApplication, require_constexpr_error},
            finish as finish_call, lifted,
        },
        coerce, comptime, control,
        deduce::{self, Deduction, Pending},
        eval, eval_expected, eval_type,
        flow::{self, ComptimeStop, EvalExit, Evaluation, StopReason},
        staged, storage, symbol, types,
    },
    log::hmir_error,
    lower,
    value::{
        self, HMIRApplication, HMIRValue, HMIRValueKind, ValueOrigin, immediate::HMIRImmValue,
    },
};

// The comptime state of a function as it is called. The arguments of its comptime parameters are bound in it as
// they arrive, so that the types of the parameters after them can be evaluated
pub(crate) struct Frame<'a> {
    function: &'a HMIRFunction,
    def: HMIRDefID,
    state: ComptimeContext,
    types: Vec<Option<HMIRTypeID>>,
    return_type: Option<HMIRTypeID>,
    runtime: bool,
    pub(crate) lift: Option<bool>,
}

impl<'a> Frame<'a> {
    // 'runtime' is whether the call is emitted rather than executed here, which leaves the arguments of the
    // parameters that are not comptime unbound
    pub(crate) fn new(
        function: &'a HMIRFunction,
        def: HMIRDefID,
        state: ComptimeContext,
        runtime: bool,
    ) -> Self {
        Self {
            function,
            def,
            state,
            types: vec![None; function.params().len()],
            return_type: None,
            runtime,
            lift: None,
        }
    }

    pub(crate) fn input(
        &mut self,
        caller: &LocalLoweringContext,
        index: usize,
        actual: HMIRTypeID,
    ) -> HMIRTypeID {
        if self.function.prototype().is_constexpr()
            && !self.function.signature().is_comptime_param(index)
            && let HMIRTypeKind::Staged(inner, independent) =
                caller.env().resolve_kind(caller.env().referent(actual))
        {
            self.lift = Some(self.lift.unwrap_or(true) && *independent);
            return *inner;
        }
        actual
    }

    pub(crate) fn parameter(
        &mut self,
        caller: &mut LocalLoweringContext,
        index: usize,
        span: &TokenRange,
    ) -> CHLResult<HMIRTypeID> {
        if let Some(ty) = self.types[index] {
            return Ok(ty);
        }
        let (function, runtime) = (self.function, self.runtime);
        let ty = self.enter(caller, span, |child| {
            let param = &function.signature().params()[index];
            let span = function.body().expr(*param.ty()).span();
            let ty = if function.body().is_polymorphic_type(*param.ty()) {
                types::realize(child.env_mut(), HMIRTypeKind::ContextualType, span)
            } else {
                flow::top(
                    eval_type(child, function.body(), *param.ty()).and_then(|ty| ty.description()),
                )?
            };
            let comptime = function.signature().is_comptime_param(index);
            let ty = types::parameter(child, ty, comptime, span)?;
            if runtime && !comptime && staged::is_code(child, ty) {
                let requirement = (
                    "a staged-expression parameter".into(),
                    "'comptime' on a runtime function".into(),
                    None,
                );
                return Err(hmir_error(span, &typecheck::TYPE_REQUIREMENT, requirement));
            }
            Ok(ty)
        })?;
        let ty = match self.lift {
            Some(independent) if function.signature().params()[index].comptime() => {
                lifted::callback(caller, ty, independent, span)?
            }
            _ => ty,
        };
        self.types[index] = Some(ty);
        Ok(ty)
    }

    pub(crate) fn parameter_ready(&self, index: usize) -> bool {
        if self.types[index].is_some() {
            return true;
        }
        let ty = *self.function.signature().params()[index].ty();
        let references = staged::references(self.function.body(), ty);
        references.iter().all(|&local| {
            !self.function.params().contains(&local) || self.state.scopes().local(local).is_some()
        })
    }

    // 'value' as the argument of the parameter 'index'
    pub(crate) fn argument(
        &mut self,
        caller: &mut LocalLoweringContext,
        index: usize,
        value: HMIRValue,
        span: &TokenRange,
    ) -> CHLResult<HMIRValue> {
        let declared = *self.function.signature().params()[index].ty();
        let ty = if self.function.body().is_polymorphic_type(declared) {
            let ty = caller.env().referent(value.ty());
            if matches!(
                caller.env().resolve_kind(ty),
                HMIRTypeKind::Type | HMIRTypeKind::ContextualType
            ) {
                self.types[index] = Some(ty);
            }
            self.parameter(caller, index, span)?
        } else if self.function.prototype().params()[index].inferred() {
            self.types[index] = Some(value.ty());
            value.ty()
        } else {
            self.parameter(caller, index, span)?
        };
        if let Some(ty) = value::as_type(&value) {
            demand::prepare(caller.env_mut(), ty)?;
        }
        let frozen = self.function.signature().params()[index].comptime();
        if self.input(caller, index, value.ty()) != value.ty()
            && let Some(independent) = self.lift
        {
            let code = staged::code_type(caller.env_mut(), ty, independent, span)?;
            return coerce::implicit::standard(caller, value, code, span);
        }
        let value = coerce::implicit::standard(caller, value, ty, span)?;
        if self.lift.is_some() && staged::is_code(caller, ty) || self.runtime && !frozen {
            return Ok(value);
        }
        let value = match caller.is_runtime() {
            true => value,
            false => comptime::converge(caller, value, span)?,
        };
        let value = if self.runtime {
            comptime::independent(caller, value, "a runtime specialization", span)?.into()
        } else {
            value
        };
        let function = self.function;
        self.enter(caller, span, |child| {
            let local = function.params()[index];
            let declaration = function.body().local(local);
            let span = declaration.span();
            let target = emit::storage::allocate(child, ty, declaration.name().cloned(), span)?;
            storage::initialize(child, &target, Some(&value), span)?;
            emit::storage::bind_local(child, local, target);
            Ok(())
        })?;
        Ok(value)
    }

    // Each of 'values' as the argument of its parameter. A parameter without a value must not be one that the
    // types of the parameters after it depend on
    fn instantiate(
        &mut self,
        caller: &mut LocalLoweringContext,
        values: Vec<Option<HMIRValue>>,
        span: &TokenRange,
    ) -> CHLResult<Vec<Option<HMIRValue>>> {
        let mut arguments = Vec::with_capacity(values.len());
        for (index, value) in values.into_iter().enumerate() {
            arguments.push(match value {
                Some(value) => Some(self.argument(caller, index, value, span)?),
                None => None,
            });
        }
        Ok(arguments)
    }

    fn concretize(
        &mut self,
        caller: &mut LocalLoweringContext,
        values: &mut [Option<HMIRValue>],
        span: &TokenRange,
    ) -> CHLResult<()> {
        let function = self.function;
        let slots = function
            .signature()
            .params()
            .iter()
            .enumerate()
            .filter(|(_, param)| function.body().is_polymorphic_type(*param.ty()))
            .map(|(index, _)| index);
        let Some(universe) = slots
            .clone()
            .filter_map(|i| self.types[i])
            .find(|&ty| types::contextual(caller.env(), ty))
        else {
            return Ok(());
        };
        for index in slots {
            if self.types[index] != Some(universe)
                && let Some(value) = values[index].take()
            {
                let value = coerce::implicit::standard(caller, value, universe, span)?;
                values[index] = Some(self.argument(caller, index, value, span)?);
            }
        }
        Ok(())
    }

    // The signature that the function has for the arguments bound so far
    fn signature(
        &mut self,
        caller: &mut LocalLoweringContext,
        span: &TokenRange,
    ) -> CHLResult<HMIRFnSignature<HMIRTypeID>> {
        let function = self.function;
        let declared = function.signature();
        let mut params = Vec::with_capacity(declared.params().len());
        for (index, param) in declared.params().iter().enumerate() {
            let ty = self.parameter(caller, index, span)?;
            params.push(HMIRFnParam::new(param.comptime(), ty));
        }
        let contextual = declared
            .params()
            .iter()
            .zip(&params)
            .any(|(param, actual)| {
                function.body().is_polymorphic_type(*param.ty())
                    && types::contextual(caller.env(), *actual.ty())
            });
        let return_type = self.enter(caller, span, |child| {
            if function.body().is_polymorphic_type(*declared.return_type()) {
                let kind = if contextual {
                    HMIRTypeKind::ContextualType
                } else {
                    HMIRTypeKind::Type
                };
                return Ok(types::realize(child.env_mut(), kind, span));
            }
            flow::top(
                eval_type(child, function.body(), *declared.return_type())
                    .and_then(|ty| ty.description()),
            )
        })?;
        if self.runtime && staged::is_code(caller, return_type) {
            let operation = "a staged-expression result".into();
            return Err(hmir_error(
                span,
                &mir::COMPTIME_INVALID_OPERATION,
                operation,
            ));
        }
        types::check_signature(
            caller.env(),
            function.body(),
            declared,
            &params,
            return_type,
        )?;
        self.return_type = Some(return_type);
        Ok(HMIRFnSignature::new(
            declared.stage(),
            params,
            return_type,
            declared.is_variadic(),
            declared.contract().clone(),
        ))
    }

    pub(crate) fn params(&self) -> &'a [HMIRLocalID] {
        self.function.params()
    }

    pub(crate) fn enter<T>(
        &mut self,
        caller: &mut LocalLoweringContext,
        span: &TokenRange,
        evaluate: impl FnOnce(&mut LocalLoweringContext) -> CHLResult<T>,
    ) -> CHLResult<T> {
        let state = FnContext::Comptime(mem::take(&mut self.state));
        let mut child = caller
            .child(Some(self.function.signature()), state, None)
            .sourced(self.def.brand());
        if let Some(ty) = self.return_type {
            child = child.with_return_type(ty);
        }
        let result = child.enter_call(span).and_then(|()| evaluate(&mut child));
        self.state = child.into_comptime();
        result
    }
}

// Whether a call to a function of type 'ty' is applied to its arguments here, rather than emitted as it is
pub(crate) fn applies(context: &LocalLoweringContext, ty: HMIRTypeID) -> bool {
    !context.is_runtime() || !types::runtime_function(context.env(), ty)
}

// Whether a call to 'function' executes it here for the code that it produces, which is emitted in its place
fn is_spliced(context: &LocalLoweringContext, function: &HMIRFunction) -> bool {
    context.is_runtime() && function.signature().stage() == HMIRFunctionStage::Comptime
}

pub(crate) fn specialize_callback(
    context: &mut LocalLoweringContext,
    callee: HMIRValue,
    expected: &[HMIRTypeID],
    span: &TokenRange,
) -> CHLResult<Option<(HMIRFnSignature<HMIRTypeID>, HMIRApplication<HMIRValue>)>> {
    let Some(def) = value::as_function(&callee) else {
        return Ok(None);
    };
    let function = symbol::function(context.env_mut(), def)?;
    let params = function.signature().params();
    let runtime = params
        .iter()
        .enumerate()
        .filter(|(_, param)| !param.comptime());
    if runtime.clone().count() != expected.len() {
        return Ok(None);
    }
    let prototype = function.prototype();
    let mut deduction = Deduction::new(&function, def);
    for (index, _) in params
        .iter()
        .enumerate()
        .filter(|(_, param)| param.comptime())
    {
        let default = prototype.params()[index].default();
        if !default.is_some_and(|expr| {
            matches!(
                prototype.defaults().expr(expr).kind(),
                HMIRExprKind::Hole(_)
            )
        }) {
            return Ok(None);
        }
        deduction.defer(index, Pending::Value);
    }
    let mut frame = Frame::new(&function, def, ComptimeContext::of(def), true);
    let param_types = runtime.zip(expected).map(|((index, _), &ty)| (index, ty));
    let Some(args) =
        deduce::infer_from_types(&mut deduction, context, &mut frame, param_types, span)?
    else {
        return Ok(None);
    };
    let application = DiagnosticApplication {
        def,
        function: &function,
        span,
        runtime: true,
    };
    let signature = frame
        .signature(context, span)
        .map_err(|error| error.with_frame(application.frame(context.env(), &args)))?;
    let signature = types::residual(&signature, |index| args[index].is_some());
    let application = HMIRApplication {
        callee: Box::new(callee),
        args,
    };
    Ok(Some((signature, application)))
}

// Calls the function 'def' with 'args', each evaluated as the type of its parameter has it, which the arguments
// of the comptime parameters before it decide. 'applied' are the values that a curried call has bound. A
// parameter with neither takes its default, unless the call is partial, which leaves it open
pub(crate) fn call(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    def: HMIRDefID,
    function: &HMIRFunction,
    mut applied: Vec<Option<HMIRValue>>,
    args: &[Option<HMIRExprID>],
    partial: bool,
    defaults: Option<Vec<usize>>,
    span: &TokenRange,
    callee_span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    let params = function.signature().params();
    if function.signature().is_variadic() {
        let operation = "a variadic dependent function call".into();
        return Err(hmir_error(span, &mir::COMPTIME_INVALID_OPERATION, operation).into());
    }
    let spliced = is_spliced(context, function);
    let runtime = context.is_runtime() && !spliced;
    let application = DiagnosticApplication {
        def,
        function,
        span,
        runtime,
    };
    let mut frame = Frame::new(function, def, ComptimeContext::of(def), runtime);
    if function.prototype().is_constexpr() {
        frame.lift = args
            .iter()
            .zip(params)
            .filter(|(_, param)| !param.comptime())
            .filter_map(|(arg, _)| lifted::quotation(body, (*arg)?))
            .reduce(|a, b| a && b);
    }
    let mut deduction = Deduction::new(function, def);

    let prototype = function.prototype();
    let default = |index: usize| prototype.params()[index].default().filter(|_| !partial);
    for (index, arg) in args.iter().enumerate().take(params.len()) {
        if applied.get(index).is_some_and(Option::is_some)
            || !function.signature().is_comptime_param(index)
        {
            continue;
        }
        let given = arg
            .map(|arg| body.expr(arg))
            .or_else(|| default(index).map(|expr| prototype.defaults().expr(expr)));
        if given.is_some_and(|expr| matches!(expr.kind(), HMIRExprKind::Hole(_))) {
            deduction.defer(index, Pending::Value);
        }
    }
    let mut values = vec![None; params.len()];
    let mut defaults = defaults.unwrap_or_default();
    let mut deferred = Vec::new();
    let defer_to_expected = !partial && deduce::generates_type(function);
    for index in 0..params.len() {
        if deduction.has_slot(index) {
            continue;
        }
        let arg = args[index];
        let has_applied = applied.get(index).is_some_and(Option::is_some);
        let omitted = default(index).filter(|_| arg.is_none() && !has_applied);
        if deduce::blocking(&deduction, &deferred, index, omitted).is_some() {
            deduce::infer(
                &mut deduction,
                context,
                &mut frame,
                body,
                args,
                &mut values,
                index,
                span,
            )?;
            if let Some(hole) = deduce::blocking(&deduction, &deferred, index, omitted) {
                if !defer_to_expected {
                    return Err(deduce::undeduced(&deduction, context, hole, span).into());
                }
                if has_applied || arg.is_some() || omitted.is_some() {
                    deferred.push(index);
                }
                continue;
            }
        }
        if let Some(value) = applied.get_mut(index).and_then(Option::take) {
            values[index] = Some(frame.argument(context, index, value, span)?);
            continue;
        }
        if arg.is_none() && omitted.is_none() {
            continue;
        }
        let arg_span = arg.map_or(span, |arg| body.expr(arg).span());
        let ty = frame.parameter(context, index, arg_span).map_err(|error| {
            application.parameter(context.env(), index, arg_span, &values, error)
        })?;
        let given = match arg {
            Some(arg) => body.expr(arg),
            None => prototype
                .defaults()
                .expr(omitted.expect("a default is given")),
        };
        if omitted.is_some() && !matches!(given.kind(), HMIRExprKind::Hole(_)) {
            defaults.push(index);
        }
        let frozen_arg = arg.is_some()
            && !staged::is_code(context, ty)
            && ((runtime && params[index].comptime()) || spliced);
        let ty = if !params[index].comptime()
            && let Some(independent) = arg.and_then(|arg| lifted::quotation(body, arg))
            && frame.lift.is_some()
        {
            staged::code_type(context.env_mut(), ty, independent, arg_span)?
        } else {
            ty
        };
        let evaluation = match arg {
            Some(arg) if staged::is_code(context, ty) => staged::argument(context, body, arg, ty),
            Some(arg) if frozen_arg => comptime::freeze(context, body, arg, Some(ty)),
            Some(arg) => eval_expected(context, body, arg, Some(ty)).and_then(|evaluated| {
                deduce::complete(context, body, evaluated, Some(ty), arg_span)
            }),
            None => default_argument(context, def, function, index, ty, &values[..index]),
        }
        .map_err(|exit| application.argument(context, index, callee_span, frozen_arg, exit))?;
        let value = match evaluation {
            Evaluation::Incomplete(pending)
                if matches!(
                    context.env().resolve_kind(ty),
                    HMIRTypeKind::Type | HMIRTypeKind::ContextualType
                ) =>
            {
                let pending = if arg.is_some() {
                    Pending::Argument(pending)
                } else {
                    Pending::Default(pending)
                };
                deduction.defer(index, pending);
                continue;
            }
            evaluation => evaluation.ready()?,
        };
        values[index] = Some(frame.argument(context, index, value, arg_span)?);
    }

    if deduction.first_open().is_some() {
        deduce::bind(
            &mut deduction,
            context,
            Some(&mut frame),
            body,
            &mut values,
            span,
        )?;
    }
    let Some(index) = deduction.first_open() else {
        return finish(context, frame, values, &defaults, span);
    };
    if !defer_to_expected {
        return Err(deduce::undeduced(&deduction, context, index, span).into());
    }
    if function.structural_body().is_none() {
        defaults.retain(|&index| values[index].is_some());
    }
    let span = span.clone();
    let callee_span = callee_span.clone();
    let replay = (!deferred.is_empty()).then(|| args.to_vec());
    deduce::generated(deduction, context, values, &span).and_then(
        context,
        body,
        move |context, body, mut values| {
            let Some(args) = replay else {
                return apply(context, def, values, &defaults, &span);
            };
            for (value, provided) in values.iter_mut().zip(applied) {
                if provided.is_some() {
                    *value = provided;
                }
            }
            let function = symbol::function(context.env_mut(), def)?;
            call(
                context,
                body,
                def,
                &function,
                values,
                &args,
                false,
                Some(defaults),
                &span,
                &callee_span,
            )
        },
    )
}

// Applies the function 'def' to the values given for its parameters; one without a value is left open
pub(crate) fn apply(
    context: &mut LocalLoweringContext,
    def: HMIRDefID,
    values: Vec<Option<HMIRValue>>,
    defaults: &[usize],
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    let function = symbol::function(context.env_mut(), def)?;
    let runtime = context.is_runtime() && !is_spliced(context, &function);
    let state = ComptimeContext::of(def);
    let mut frame = Frame::new(&function, def, state, runtime);
    let values = frame.instantiate(context, values, span)?;
    finish(context, frame, values, defaults, span)
}

// Given a value for every parameter, a call that is emitted calls the function generated for its comptime
// arguments, and any other call executes the function here. Short of them all, the result is the function
// curried with those given
fn finish(
    context: &mut LocalLoweringContext,
    mut frame: Frame,
    mut values: Vec<Option<HMIRValue>>,
    defaults: &[usize],
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    let (function, def) = (frame.function, frame.def);
    let declared = function.signature();
    let open = declared.params().iter().zip(&values);
    let staged = declared.stage() == HMIRFunctionStage::Comptime;
    if open
        .clone()
        .any(|(param, value)| value.is_none() && (staged || param.comptime()))
    {
        let signature = symbol::signature(context.env_mut(), def)?;
        return Ok(Evaluation::Ready(curried(
            context, def, &signature, values, span,
        )?));
    }

    if function.def().is_none() {
        return Err(match frame.runtime {
            true => {
                let feature = "specializing a function without a definition".into();
                hmir_error(span, &typecheck::UNSUPPORTED_FEATURE, feature)
            }
            false => hmir_error(
                span,
                &mir::COMPTIME_NO_BODY,
                symbol::name(context.env(), def),
            ),
        }
        .into());
    }
    let application = DiagnosticApplication {
        def,
        function,
        span,
        runtime: frame.runtime,
    };
    let signature = frame
        .concretize(context, &mut values, span)
        .and_then(|()| frame.signature(context, span))
        .map_err(|error| error.with_frame(application.frame(context.env(), &values)))?;
    let Some(args) = values.iter().cloned().collect::<Option<Vec<_>>>() else {
        return Ok(Evaluation::Ready(curried(
            context, def, &signature, values, span,
        )?));
    };
    application.evaluate(context, &values, |context| {
        complete(context, frame, signature, args, defaults, span)
    })
}

fn complete(
    context: &mut LocalLoweringContext,
    mut frame: Frame,
    signature: HMIRFnSignature<HMIRTypeID>,
    args: Vec<HMIRValue>,
    defaults: &[usize],
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    let (function, def) = (frame.function, frame.def);
    let declared = function.signature();
    let staged = declared.stage() == HMIRFunctionStage::Comptime;
    let spliced = is_spliced(context, function);
    if let Some(independent) = frame.lift {
        return lifted::apply(
            context,
            def,
            args,
            *signature.return_type(),
            independent,
            span,
        );
    }
    if frame.runtime {
        let bound = declared.params().iter().zip(&args);
        let bindings = bound
            .clone()
            .map(|(param, value)| param.comptime().then(|| value.clone()));
        let callee = curried(context, def, &signature, bindings.collect(), span)?;
        let runtime = bound.filter(|(param, _)| !param.comptime());
        let runtime = runtime.map(|(_, value)| value.clone()).collect::<Vec<_>>();
        let return_type = *signature.return_type();
        return contract::call(context, def, &args, span, |context| {
            finish_call(context, &callee, &runtime, return_type, span)
        });
    }
    if !staged && !function.prototype().is_constexpr() {
        return Err(require_constexpr_error(context, def, span).into());
    }
    // A type generator yields one type for the same arguments, however often it is called
    let generator = !spliced
        && matches!(
            context.env().resolve_kind(*signature.return_type()),
            HMIRTypeKind::Type | HMIRTypeKind::ContextualType
        );
    let mut run = |context: &mut LocalLoweringContext, defining| {
        frame.enter(context, span, |child| {
            execute(child, function, &signature, &args, def, defining, span)
        })
    };
    if generator {
        let transparent = function.structural_body().is_some();
        let value = generated::evaluate(
            context,
            def,
            &args,
            defaults,
            transparent,
            *signature.return_type(),
            span,
            run,
        )?;
        return Ok(Evaluation::Ready(value));
    }
    let value = run(context, None)?;
    let value = if spliced
        || matches!(
            value.kind(),
            HMIRValueKind::Immediate(HMIRImmValue::Unit | HMIRImmValue::Type(_))
        ) {
        value
    } else {
        let origin = ValueOrigin::Call {
            def,
            args,
            defaults: defaults.to_vec(),
        };
        value.with_origin(Some(Rc::new(origin)))
    };
    match spliced {
        true => staged::splice(context, value, span),
        false => Ok(Evaluation::Ready(value)),
    }
}

// The function 'def' curried with 'values'. With an argument for each of its comptime parameters, it is the
// function generated for them, which is only generated once it is lowered as a runtime operand
fn curried(
    context: &mut LocalLoweringContext,
    def: HMIRDefID,
    signature: &HMIRFnSignature<HMIRTypeID>,
    values: Vec<Option<HMIRValue>>,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let callee = symbol::value(context.env_mut(), def)?;
    curry(context, callee, values, signature, span)
}

// The function generated for 'callee' curried with the arguments of its comptime parameters, where 'ty' is the
// type of the curried function or of a pointer to it
pub(crate) fn template(
    context: &mut LocalLoweringContext,
    callee: &HMIRValue,
    comptime_bindings: &[Option<HMIRValue>],
    ty: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<MIRFunctionID> {
    let env = context.env();
    let function = env.pointer_inner(ty).unwrap_or_else(|| env.referent(ty));
    let (def, signature) = match (value::as_function(callee), env.resolve_kind(function)) {
        (Some(def), HMIRTypeKind::Function { signature, .. }) => (def, signature.clone()),
        _ => {
            let unavailable = "this function".into();
            return Err(hmir_error(span, &mir::COMPTIME_UNAVAILABLE, unavailable));
        }
    };
    if signature.params().iter().any(|param| param.comptime()) {
        let name = types::name(context.env(), function);
        return Err(hmir_error(span, &typecheck::COMPTIME_ONLY_TYPE, name));
    }
    let bindings = comptime_bindings
        .iter()
        .flatten()
        .cloned()
        .map(|value| comptime::independent(context, value, "a runtime specialization", span))
        .collect::<CHLResult<_>>()?;
    let generation = Generation::Template {
        def,
        comptime_bindings: bindings,
    };
    if let Some(function) = context.env().generation().function(&generation) {
        return Ok(function);
    }
    let function = symbol::function(context.env_mut(), def)?;
    let application = DiagnosticApplication {
        def,
        function: &function,
        span,
        runtime: true,
    };
    application.trace(context, comptime_bindings, |context| {
        lower::declare(context.env_mut(), generation, &signature, span)
    })
}

// The signature that 'function' has for the arguments of its comptime parameters
pub(crate) fn signature(
    env: &mut HMIREnvironment,
    def: HMIRDefID,
    function: &HMIRFunction,
    comptime_bindings: &[HMIRValue],
    span: &TokenRange,
) -> CHLResult<HMIRFnSignature<HMIRTypeID>> {
    let comptime = FnContext::Comptime(ComptimeContext::new());
    let mut context = LocalLoweringContext::new(env, None, comptime).sourced(def.brand());
    let mut bindings = comptime_bindings.iter().cloned();
    let params = function.signature().params().iter();
    let values = params.map(|param| param.comptime().then(|| bindings.next()).flatten());
    let mut frame = Frame::new(function, def, ComptimeContext::new(), true);
    frame.instantiate(&mut context, values.collect(), span)?;
    frame.signature(&mut context, span)
}

fn execute(
    context: &mut LocalLoweringContext,
    function: &HMIRFunction,
    signature: &HMIRFnSignature<HMIRTypeID>,
    args: &[HMIRValue],
    def: HMIRDefID,
    defining: Option<HMIRTypeID>,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    if let Some(scope) = defining {
        context.set_nominal_scope(scope);
        if function.structural_body().is_none() {
            context.comptime_mut().aggregate_result = Some(scope);
        }
    }
    contract::check(context, signature.contract(), args, None, def, span)?;
    let (value, return_span) = match body(context, function) {
        Err(EvalExit::Stop(StopReason::Comptime(ComptimeStop::Return { value, span }))) => {
            (value, span)
        }
        Err(EvalExit::Stop(StopReason::Comptime(_))) => {
            return Err(hmir_error(span, &mir::COMPTIME_CONTROL_ESCAPE, ()));
        }
        Err(EvalExit::Stop(StopReason::Runtime(stop))) => {
            unreachable!("runtime stop {stop:?} in a comptime function")
        }
        Err(EvalExit::Diagnostic(error)) => return Err(error),
        Ok(Evaluation::Incomplete(incomplete)) => return Err(incomplete.error()),
        Ok(Evaluation::Ready(_)) => {
            unreachable!("a function body returns or diagnoses fallthrough")
        }
    };
    let return_span = if return_span.source_bounds().is_some() {
        &return_span
    } else {
        span
    };
    let value = comptime::converge(context, value, return_span)?.with_escape(false);
    let env = context.env();
    if let Some(slot) = context.comptime().unconsumed(|ty| env.is_nodrop(ty)) {
        let place = slot
            .name()
            .map_or_else(|| "temporary".into(), |place| place.to_string());
        let discarded = place == "_";
        let args = (
            symbol::name(context.env(), def),
            "variable".into(),
            place,
            "function".into(),
            discarded,
        );
        return Err(hmir_error(span, &analysis::VALUE_NOT_CONSUMED, args));
    }
    contract::check(context, signature.contract(), args, Some(&value), def, span)?;
    Ok(value)
}

pub(crate) fn body(
    context: &mut LocalLoweringContext,
    function: &HMIRFunction,
) -> EvalResult<Evaluation<HMIRValue>> {
    let definition = function.def().expect("an executed function has a body");
    let body = function.body();
    let root = body.expr(definition.root());
    if !matches!(root.kind(), HMIRExprKind::Block { yields: false, .. }) {
        let value = control::eval_return_operand(context, body, definition.root())?;
        return control::return_value(context, body, Some(value), false, root.span());
    }
    (eval(context, body, definition.root()))?.ready()?;
    let name = function.prototype().symbol_name();
    if !context.is_runtime() {
        let ty = context
            .return_type()
            .expect("function return type is evaluated");
        match context.env().resolve_kind(ty) {
            HMIRTypeKind::Void => {
                return control::return_value(context, body, None, false, root.span());
            }
            HMIRTypeKind::Unreachable => {
                return Err(hmir_error(root.span(), &mir::COMPTIME_UNREACHABLE, ()).into());
            }
            HMIRTypeKind::Int(_) if name.as_str() == "main" => {}
            _ => {
                return Err(
                    hmir_error(root.span(), &mir::FUNCTION_RETURN, name.to_string()).into(),
                );
            }
        }
    }
    control::fallthrough(context, body, name.as_str() == "main", root.span())
}
