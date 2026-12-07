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
        immediate::{HMIRImmValue, HMIRImmediate},
        place::HMIRPlaceBrand,
        staged::QuoteBody,
    },
};

pub(crate) fn lower(
    env: &mut HMIREnvironment,
    ty: HMIRTypeID,
    code: HMIRImmediate,
    function: MIRFunctionID,
) -> CHLResult<MIRFunction> {
    let HMIRTypeKind::Function { signature, .. } = env.resolve_kind(ty) else {
        unreachable!("reify type is a function type");
    };
    let signature = signature.clone();
    let return_type = *signature.return_type();
    let ordinary = matches!(code.value(), HMIRImmValue::Quote(quote) if quote.get().body() == QuoteBody::Function);
    let span = match code.value() {
        HMIRImmValue::Quote(quote) => {
            let quote = quote.get();
            env.symbols_mut()
                .owner(quote.source())
                .and_then(|unit| {
                    unit.body(quote.root().body())
                        .map(|body| body.expr(quote.root()).span().clone())
                })
                .unwrap_or_else(|| env.resolve_type_id(ty).decl_span().clone())
        }
        _ => env.resolve_type_id(ty).decl_span().clone(),
    };

    let prototype = env.module().function(function).prototype().clone();
    let brand = HMIRPlaceBrand::runtime(function);
    let runtime = FnContext::Runtime(RuntimeContext::new(prototype, brand));
    let mut context =
        LocalLoweringContext::new(env, None, runtime).with_return_type(return_type);

    emit::open_scope(&mut context);
    let completion = (|| -> EvalResult<flow::Evaluation<HMIRValue>> {
        let mut args = Vec::with_capacity(signature.params().len());
        for param in signature.params() {
            let param_ty = *param.ty();
            let storage = runtime::storage::parameter(&mut context, param_ty, None, &span)?;
            let value = coerce::collapse(&mut context, storage, &span)?;
            if ordinary {
                args.push(value);
                continue;
            }
            let unqualified = types::qualify::unqualified(&mut context, param_ty, &span);
            let staged_ty = staged::lift(context.env_mut(), unqualified, &span);
            args.push(HMIRValue::new(
                staged_ty,
                HMIRValueKind::Staged(Box::new(value)),
            ));
        }

        let result_ty = staged::lift(context.env_mut(), return_type, &span);
        let code: HMIRValue = code.into();
        let applied = if args.is_empty() {
            code.with_ty(result_ty)
        } else {
            let mut application = value::into_application(code).unwrap_or_else(|callee| {
                HMIRApplication {
                    callee: Box::new(callee),
                    args: vec![None; args.len()],
                }
            });
            let mut slots = application.args.iter_mut().filter(|slot| slot.is_none());
            for arg in args {
                *slots
                    .next()
                    .expect("the application has a slot for each parameter") = Some(arg);
            }
            value::application(result_ty, application)
        };

        let value = staged::materialize(&mut context, applied.with_escape(true), &span)?;
        let body = HMIRBodyContext::new();
        control::return_value(&mut context, &body, Some(value), false, &span)
    })();
    emit::close_scope(&mut context, &span);
    flow::top(flow::catch_diverged(completion))?;

    Ok(context.into_runtime().finish())
}
