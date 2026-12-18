use chl_hmir::{HMIRDefID, HMIRFunction};
use chl_log::{
    catalogue::{mir, typecheck},
    error::{CHLError, frame::CHLCallFrame},
};
use chl_tokens::TokenRange;

use crate::{
    env::{HMIREnvironment, function::LocalLoweringContext},
    eval::{EvalResult, flow::EvalExit, symbol, types},
    log::hmir_error,
    value::{HMIRValue, HMIRValueKind, format::format_value},
};

pub struct DiagnosticApplication<'a> {
    pub def: HMIRDefID,
    pub function: &'a HMIRFunction,
    pub span: &'a TokenRange,
    pub runtime: bool,
}

impl DiagnosticApplication<'_> {
    pub fn evaluate<T>(
        &self,
        context: &mut LocalLoweringContext,
        values: &[Option<HMIRValue>],
        run: impl FnOnce(&mut LocalLoweringContext) -> EvalResult<T>,
    ) -> EvalResult<T> {
        let result = if self.runtime {
            run(context)
        } else {
            self.trace(context, values, run)
        };
        result.map_err(|exit| match exit {
            EvalExit::Diagnostic(error) => {
                EvalExit::Diagnostic(error.with_frame(self.frame(context.env(), values)))
            }
            exit => exit,
        })
    }

    pub fn trace<T>(
        &self,
        context: &mut LocalLoweringContext,
        values: &[Option<HMIRValue>],
        run: impl FnOnce(&mut LocalLoweringContext) -> T,
    ) -> T {
        context.env_mut().generation_mut().trace.enter();
        let result = run(context);
        if let Some(call) = context.env_mut().generation_mut().trace.leave() {
            call.frame.get_or_init(|| self.frame(context.env(), values));
        }
        result
    }

    pub fn frame(&self, env: &HMIREnvironment, values: &[Option<HMIRValue>]) -> CHLCallFrame {
        let name = env.symbols().relative_name(self.def).to_string();
        let generator = self.function.returns_type();
        let action = if self.runtime {
            "specializing"
        } else if generator {
            "instantiating"
        } else {
            "evaluating"
        };
        let signature = self.function.signature();
        let mut bindings = Vec::new();
        for (index, value) in values.iter().enumerate() {
            let Some(value) = value else { continue };
            if !signature.is_comptime_param(index) {
                continue;
            }
            let text = match value.kind() {
                HMIRValueKind::Quote(_) | HMIRValueKind::Staged(_) => continue,
                _ => format_value(env, value, false, &mut |ty| types::name(env, ty)),
            };
            let param = self.function.body().local(self.function.params()[index]);
            bindings.push(match param.name() {
                Some(label) if !generator => format!("{label} = {text}"),
                _ => text,
            });
        }
        let message = format!("while {action} '{name}({})'", bindings.join(", "));
        CHLCallFrame {
            function: name,
            message,
            span: self.span.clone(),
        }
    }

    pub fn parameter(
        &self,
        env: &HMIREnvironment,
        index: usize,
        arg_span: &TokenRange,
        values: &[Option<HMIRValue>],
        error: CHLError,
    ) -> CHLError {
        if error.code() == typecheck::CONTEXTUAL_CODE.code {
            let param = &self.function.signature().params()[index];
            let declaration = self.function.body().expr(*param.ty()).span();
            error
                .with_span(arg_span)
                .with_note("contextual code required here", Some(declaration))
        } else {
            error.with_frame(self.frame(env, values))
        }
    }

    pub fn argument(
        &self,
        context: &LocalLoweringContext,
        index: usize,
        callee_span: &TokenRange,
        frozen: bool,
        exit: EvalExit,
    ) -> EvalExit {
        let EvalExit::Diagnostic(error) = exit else {
            return exit;
        };
        let parameter = || self.function.body().local(self.function.params()[index]);
        if error.code() == typecheck::INVALID_CONVERSION.code {
            let parameter = parameter();
            let name = parameter.name().map_or("<anonymous>", |name| name.as_str());
            return EvalExit::Diagnostic(error.with_note(
                format!("parameter '{name}' declared here"),
                Some(parameter.span()),
            ));
        }
        if frozen
            && !context.detached_from_comptime()
            && error.code() == mir::COMPTIME_UNAVAILABLE.code
        {
            let callee = symbol::name(context.env(), self.def);
            let subject = match parameter().name() {
                Some(name) => format!("parameter '{name}' of '{callee}'"),
                None => format!("parameter {} of '{callee}'", index + 1),
            };
            let requirement = (subject, "a comptime value".into(), None);
            return EvalExit::Diagnostic(
                hmir_error(callee_span, &mir::ENTITY_REQUIREMENT, requirement).with_cause(error),
            );
        }
        EvalExit::Diagnostic(error)
    }
}

pub fn require_constexpr_error(
    context: &LocalLoweringContext,
    def: HMIRDefID,
    span: &TokenRange,
) -> CHLError {
    let subject = format!("runtime function '{}'", symbol::name(context.env(), def));
    hmir_error(span, &mir::COMPTIME_UNAVAILABLE, subject).with_note(
        "declare the function 'constexpr' to allow comptime calls",
        None,
    )
}
