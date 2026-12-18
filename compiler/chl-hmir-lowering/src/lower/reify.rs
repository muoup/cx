use chl_hmir::{
    HMIRBodyContext,
    ty::{HMIRTypeID, HMIRTypeKind, context::HMIRTypeContext},
};
use chl_log::CHLResult;
use chl_mir::{MIRFunction, MIRFunctionID};

use crate::{
    emit::{self, runtime},
    env::{
        HMIREnvironment,
        function::{FnContext, LocalLoweringContext, RuntimeContext},
    },
    eval::{EvalResult, coerce, control, flow, staged, types},
    value::{
        self, HMIRApplication, HMIRValue, HMIRValueKind,
        immediate::{HMIRImmValue, ReifyBody},
        place::HMIRPlaceBrand,
    },
};

pub(crate) fn lower(
    env: &mut HMIREnvironment,
    ty: HMIRTypeID,
    body: ReifyBody,
    function: MIRFunctionID,
) -> CHLResult<MIRFunction> {
    let HMIRTypeKind::Function { signature, .. } = env.resolve_kind(ty) else {
        unreachable!("reify type is a function type");
    };
    let signature = signature.clone();
    let return_type = *signature.return_type();
    let quote = match &body {
        ReifyBody::Closure(quote) => Some(quote.get()),
        ReifyBody::Code(code) => match code.value() {
            HMIRImmValue::Quote(quote) => Some(quote.get()),
            _ => None,
        },
    };
    let span = quote
        .and_then(|quote| {
            env.symbols_mut()
                .owner(quote.source())?
                .body(quote.root().body())
                .map(|body| body.expr(quote.root()).span().clone())
        })
        .unwrap_or_else(|| env.resolve_type_id(ty).decl_span().clone());

    let prototype = env.module().function(function).prototype().clone();
    let runtime = FnContext::Runtime(Box::new(RuntimeContext::new(
        prototype,
        HMIRPlaceBrand::runtime(function),
    )));
    let mut context = LocalLoweringContext::new(env, None, runtime).with_return_type(return_type);

    emit::open_scope(&mut context);
    let completion = (|| -> EvalResult<flow::Evaluation<HMIRValue>> {
        let mut args = Vec::with_capacity(signature.params().len());
        for param in signature.params() {
            let param_ty = *param.ty();
            let storage = runtime::storage::parameter(&mut context, param_ty, None, &span)?;
            let value = coerce::collapse(&mut context, storage, &span)?;
            args.push(match &body {
                ReifyBody::Closure(_) => value,
                ReifyBody::Code(_) => {
                    let unqualified = types::qualify::unqualified(&mut context, param_ty, &span);
                    let staged_ty = staged::lift(context.env_mut(), unqualified, &span)?;
                    HMIRValue::new(staged_ty, HMIRValueKind::Staged(Box::new(value)))
                }
            });
        }

        let value = match body {
            ReifyBody::Closure(quote) => {
                let expected = (!context.env().is_void(return_type)).then_some(return_type);
                let evaluated =
                    staged::expand_quote(&mut context, quote.get(), &args, expected, false)?;
                let span = span.clone();
                evaluated.map(&mut context, move |context, value| {
                    if context.env().is_void(return_type) {
                        Ok(value::unit(context.env()))
                    } else {
                        coerce::implicit::standard(context, value, return_type, &span)
                    }
                })?
            }
            ReifyBody::Code(code) => {
                let result_ty = staged::lift(context.env_mut(), return_type, &span)?;
                let code: HMIRValue = (*code).into();
                let applied = if args.is_empty() {
                    code.with_ty(result_ty)
                } else {
                    let mut application =
                        value::into_application(code).unwrap_or_else(|callee| HMIRApplication {
                            callee: Box::new(callee),
                            args: vec![None; args.len()],
                        });
                    for (slot, arg) in application
                        .args
                        .iter_mut()
                        .filter(|slot| slot.is_none())
                        .zip(args)
                    {
                        *slot = Some(arg);
                    }
                    value::application(context.env(), result_ty, application)
                };
                staged::materialize(&mut context, applied.with_escape(true), &span)?
            }
        };
        control::return_value(
            &mut context,
            &HMIRBodyContext::new(),
            Some(value),
            false,
            &span,
        )
    })();
    emit::close_scope(&mut context, &span);
    flow::top(flow::catch_diverged(completion))?;

    Ok(context.into_runtime().finish())
}
