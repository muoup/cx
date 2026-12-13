use chl_hmir::{
    HMIRDefID,
    ty::{HMIRTypeID, context::HMIRTypeContext},
};
use chl_log::CHLResult;
use chl_tokens::TokenRange;

use crate::{
    env::{HMIREnvironment, function::LocalLoweringContext, resolver::CompletingSource},
    eval::{EvalResult, call::dependent::apply, coerce, types},
    value::{self, HMIRValue, immediate::HMIRImmValue},
};

pub(crate) fn evaluate(
    context: &mut LocalLoweringContext,
    def: HMIRDefID,
    args: &[HMIRValue],
    defaults: &[usize],
    transparent: bool,
    universe: HMIRTypeID,
    span: &TokenRange,
    run: impl FnOnce(&mut LocalLoweringContext, Option<HMIRTypeID>) -> CHLResult<HMIRValue>,
) -> EvalResult<HMIRValue> {
    let mut key = std::borrow::Cow::Borrowed(args);
    for (index, arg) in args.iter().enumerate() {
        if types::polymorphic(context.env(), arg.ty())
            && let Some(ty) = value::as_type(arg)
        {
            let concrete = types::universe(context.env_mut(), ty, span);
            key.to_mut()[index] = arg.clone().with_ty(concrete);
        }
    }
    let args = key.as_ref();
    let resolver = context.env().resolver();
    if let Some(value) = resolver.generated(def, args) {
        return Ok(value.clone().with_ty(universe));
    }

    let mut canonical = None;
    if !transparent {
        for (index, arg) in args.iter().enumerate() {
            if let Some(ty) = value::as_type(arg)
                && let identity = resolver.identity(ty)
                && identity != ty
            {
                let bindings = canonical.get_or_insert_with(|| args.to_vec());
                bindings[index] = HMIRValue::new(arg.ty(), HMIRImmValue::Type(identity));
            }
        }
    }

    let name = types::generated_name(context.env(), def, args, defaults);
    let reserved = canonical.is_none();
    let (mut value, needs_view) = if let Some(canonical) = canonical {
        let bindings = canonical.iter().cloned().map(Some).collect();
        let value = apply(context, def, bindings, defaults, span)?.ready()?;
        let inner = value::as_type(&value).expect("a type generator yields a type");
        let env = context.env();
        let origin = env.resolver().origin(env.underlying(inner));
        (value, origin == Some((def, canonical.as_slice())))
    } else {
        let publish = |env: &mut HMIREnvironment, provisional: HMIRValue| {
            let provisional = provisional.with_ty(universe);
            let ty = value::as_type(&provisional).expect("a type reservation has a type");
            let resolver = env.resolver_mut();
            let args = args.to_vec();
            resolver.begin_completing(
                ty,
                CompletingSource::Template {
                    def,
                    args: args.clone(),
                },
            );
            resolver.reserve_generated(def, args, provisional, !transparent);
        };
        let result =
            types::alias::define(context, name.clone(), span, publish, |context, reserved| {
                let value = run(context, Some(reserved))?;
                Ok(value::as_type(&value).expect("a type generator yields a type"))
            });
        match result {
            Ok(value) => (value, transparent),
            Err(error) => {
                context.env_mut().resolver_mut().forget_generated(def, args);
                return Err(error.into());
            }
        }
    };
    value = coerce::implicit::standard(context, value, universe, span)?;
    let resolver = context.env_mut().resolver_mut();
    if needs_view {
        let inner = value::as_type(&value).expect("a type generator yields a type");
        let ty = resolver.generated_view(inner, def, args.to_vec(), name, span);
        value = HMIRValue::new(value.ty(), HMIRImmValue::Type(ty));
    }
    resolver.complete_generated(def, args, value.clone(), reserved);
    Ok(value)
}
