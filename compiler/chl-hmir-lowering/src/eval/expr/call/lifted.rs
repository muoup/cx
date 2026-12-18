use chl_hmir::{
    HMIRBodyContext, HMIRDefID, HMIRFnSignature, HMIRFunctionStage, HMIROp, HMIRStageOp,
    expr::{HMIRExprID, HMIRExprKind},
    ty::{
        Contextuality, DeclaredContextuality, HMIRTypeID, HMIRTypeKind, context::HMIRTypeContext,
    },
    unit::function::HMIRFnParam,
};
use chl_log::CHLResult;
use chl_tokens::TokenRange;

use crate::{
    env::function::LocalLoweringContext,
    eval::{
        EvalResult,
        call::{contract, hmir_call},
        coerce, comptime,
        flow::Evaluation,
        staged, symbol, types,
    },
    value::{self, HMIRApplication, HMIRValue, staged::Quote},
};

pub fn quotation(body: &HMIRBodyContext, mut arg: HMIRExprID) -> Option<Contextuality> {
    while let HMIRExprKind::Piped(inner) = body.expr(arg).kind() {
        arg = *inner;
    }
    match body.expr(arg).kind() {
        HMIRExprKind::Op(HMIROp::StageOp(HMIRStageOp::Quote { qualifier, .. })) => {
            qualifier.map(|q| match q {
                DeclaredContextuality::Contextual => Contextuality::Contextual,
                _ => Contextuality::Independent,
            })
        }
        _ => None,
    }
}

pub fn callback(
    context: &mut LocalLoweringContext,
    ty: HMIRTypeID,
    mode: Contextuality,
    span: &TokenRange,
) -> CHLResult<HMIRTypeID> {
    let HMIRTypeKind::Function { signature, .. } = context.env().resolve_kind(ty) else {
        return Ok(ty);
    };
    if signature.stage() != HMIRFunctionStage::Runtime || signature.is_variadic() {
        return Ok(ty);
    }
    let signature = signature.clone();
    let mut params = Vec::new();
    for param in signature.params() {
        let ty = staged::code_type(context.env_mut(), *param.ty(), mode, span)?;
        params.push(HMIRFnParam::new(false, ty));
    }
    let result = staged::code_type(context.env_mut(), *signature.return_type(), mode, span)?;
    let signature = HMIRFnSignature::new(
        HMIRFunctionStage::Comptime,
        params,
        result,
        false,
        signature.contract().clone(),
    );
    Ok(types::realize(
        context.env_mut(),
        HMIRTypeKind::Function {
            signature,
            decays: false,
        },
        span,
    ))
}

pub fn apply(
    context: &mut LocalLoweringContext,
    def: HMIRDefID,
    args: Vec<HMIRValue>,
    result: HMIRTypeID,
    mode: Contextuality,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    let ty = staged::code_type(context.env_mut(), result, mode, span)?;
    let callee = symbol::value(context.env_mut(), def)?;
    let application = HMIRApplication {
        callee: Box::new(callee),
        args: args.into_iter().map(Some).collect(),
    };
    let code = value::application(context.env(), ty, application);
    let code = if mode == Contextuality::Independent {
        comptime::independent(context, code, "an independent application", span)?.into()
    } else {
        code
    };
    if context.is_runtime() {
        staged::materialize(context, code, span)
    } else {
        Ok(Evaluation::Ready(code))
    }
}

pub fn expand(
    context: &mut LocalLoweringContext,
    callee: HMIRValue,
    mut args: Vec<HMIRValue>,
    result: HMIRTypeID,
    span: &TokenRange,
) -> EvalResult<Evaluation<HMIRValue>> {
    let Some(def) = value::as_function(&callee) else {
        return hmir_call(context, span, callee, args);
    };
    let function = symbol::function(context.env_mut(), def)?;
    if !function.prototype().is_constexpr() {
        return hmir_call(context, span, callee, args);
    }
    let params = function.signature().params();
    let mut inline = false;
    for (arg, param) in args.iter_mut().zip(params) {
        if param.comptime() {
            if staged::is_code(context, arg.ty()) {
                match value::into_application(arg.clone()) {
                    Ok(application) if application.args.iter().all(Option::is_none) => {
                        let ty = context.env().referent(application.callee.ty());
                        *arg = application.callee.with_ty(ty);
                    }
                    _ => inline = true,
                }
            }
        } else if matches!(
            context.env().resolve_kind(arg.ty()),
            HMIRTypeKind::Staged(..)
        ) {
            *arg = staged::materialize(context, arg.clone(), span)?.ready()?;
        }
    }
    if !inline {
        return hmir_call(context, span, callee, args);
    }
    let root = function
        .def()
        .expect("a lifted definition has a body")
        .root();
    let quote = Quote::<HMIRValue>::new(
        def.brand(),
        root,
        function.params().to_vec(),
        Default::default(),
    );
    contract::call(context, def, &args, span, |context| {
        let mut bindings = Vec::with_capacity(args.len());
        for (arg, param) in args.iter().zip(params) {
            let binding = if param.comptime() || context.env().is_reference(arg.ty()) {
                arg.clone()
            } else {
                coerce::temporary(context, arg, span)?
            };
            bindings.push(binding);
        }
        staged::expand_quote(context, &quote, &bindings, Some(result), true)
    })
}
