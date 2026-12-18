use chl_hmir::{
    HMIRDefID,
    ty::{
        HMIRNominal, HMIRType, HMIRTypeID, HMIRTypeKind,
        aggregate::{HMIRTypeQualifiers, HMIRTypeTraits},
        context::HMIRTypeContext,
    },
};
use chl_log::CHLResult;
use chl_tokens::TokenRange;

use crate::{
    env::{
        HMIREnvironment,
        function::LocalLoweringContext,
        resolver::{CompletingAggregate, CompletingSource},
    },
    eval::{EvalResult, call::dependent::apply, coerce, types},
    value::{self, HMIRValue, immediate::HMIRImmValue},
};

#[allow(clippy::too_many_arguments)]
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
    if let Some(value) = context.env().resolver().generated.get(def, args) {
        return Ok(value.clone().with_ty(universe));
    }

    let mut canonical = None;
    if !transparent {
        for (index, arg) in args.iter().enumerate() {
            if let Some(ty) = value::as_type(arg)
                && let identity = types::identity(context.env(), ty)
                && identity != ty
            {
                let bindings = canonical.get_or_insert_with(|| args.to_vec());
                bindings[index] = HMIRValue::new(arg.ty(), HMIRImmValue::Type(identity));
            }
        }
    }

    let name = types::generated_name(context.env(), def, args, defaults);
    let reserved = canonical.is_none();
    let mut owned_nominals = Vec::new();
    let (mut value, needs_view) = if let Some(canonical) = canonical {
        let bindings = canonical.iter().cloned().map(Some).collect();
        let value = apply(context, def, bindings, defaults, span)?.ready()?;
        let inner = value::as_type(&value).expect("a type generator yields a type");
        let env = context.env();
        let origin = env.resolver().generated.origin(env.underlying(inner));
        (value, origin == Some((def, canonical.as_slice())))
    } else {
        let mut reserved_id = None;
        let result = {
            let publish = |env: &mut HMIREnvironment, provisional: HMIRValue| {
                let provisional = provisional.with_ty(universe);
                let ty = value::as_type(&provisional).expect("a type reservation has a type");
                reserved_id = Some(ty);
                let base = env.underlying(ty);
                let args = args.to_vec();
                let source = CompletingSource::Template {
                    def,
                    args: args.clone(),
                };
                env.resolver_mut()
                    .layout
                    .completing
                    .insert(base, CompletingAggregate::new(source));
                if !transparent {
                    env.resolver_mut()
                        .generated
                        .origins
                        .insert(ty, (def, args.clone()));
                }
                env.resolver_mut()
                    .generated
                    .calls
                    .entry(def)
                    .or_default()
                    .insert(args, provisional);
            };
            types::alias::define(context, name.clone(), span, publish, |context, reserved| {
                let value = run(context, Some(reserved))?;
                Ok(value::as_type(&value).expect("a type generator yields a type"))
            })
        };
        let completed = reserved_id.and_then(|ty| {
            let base = context.env().underlying(ty);
            context.env_mut().resolver_mut().layout.completing.remove(&base)
        });
        match result {
            Ok(value) => {
                if let Some(entry) = completed {
                    owned_nominals = entry.owned_nominals;
                    #[cfg(debug_assertions)]
                    {
                        let defined = value::as_type(&value).expect("a type generator yields a type");
                        types::verify_symbolic_layout(context.env_mut(), defined, entry.recorded, span)?;
                    }
                }
                (value, transparent)
            }
            Err(error) => {
                forget_generated(context.env_mut(), def, args);
                return Err(error.into());
            }
        }
    };
    value = coerce::implicit::standard(context, value, universe, span)?;
    if needs_view {
        let inner = value::as_type(&value).expect("a type generator yields a type");
        let ty = generated_view(context.env_mut(), inner, def, args.to_vec(), name, span);
        value = HMIRValue::new(value.ty(), HMIRImmValue::Type(ty));
    }
    complete_generated(
        context.env_mut(),
        def,
        args,
        value.clone(),
        reserved,
        &owned_nominals,
    );
    Ok(value)
}

fn generated_view(
    env: &mut HMIREnvironment,
    inner: HMIRTypeID,
    def: HMIRDefID,
    args: Vec<HMIRValue>,
    name: String,
    span: &TokenRange,
) -> HMIRTypeID {
    let qualifiers = env.qualifiers(inner);
    let alignment = env.alignment(inner);
    let traits = env.traits(inner);
    let inner = types::view(env, inner);
    let canonical = types::identity(env, inner);
    let kind = HMIRTypeKind::Nominal(HMIRNominal::Qualified(inner));
    let view = env.resolver_mut().types.alloc(HMIRType::new(
        kind,
        HMIRTypeQualifiers::default(),
        HMIRTypeTraits::default(),
        span.clone(),
        Some(name),
    ));
    env.resolver_mut().types.set_identity(view, canonical);
    env.resolver_mut().generated.origins.insert(view, (def, args));
    types::qualify::apply(env, view, qualifiers, alignment, traits, span)
}

fn complete_generated(
    env: &mut HMIREnvironment,
    def: HMIRDefID,
    args: &[HMIRValue],
    value: HMIRValue,
    reserved: bool,
    owned_nominals: &[HMIRTypeID],
) {
    if !reserved {
        env.resolver_mut()
            .generated
            .calls
            .entry(def)
            .or_default()
            .insert(args.to_vec(), value);
        return;
    }
    let ty = env.underlying(value::as_type(&value).expect("a type generator returns a type"));
    let generated = &mut env.resolver_mut().generated;
    let pending = generated
        .calls
        .get_mut(&def)
        .and_then(|calls| calls.get_mut(args))
        .expect("the generated type has a reservation");
    let reserved = value::as_type(pending).expect("a type reservation has a type");
    *pending = value;
    if let Some(origin) = generated.origins.remove(&reserved)
        && (ty == reserved || owned_nominals.contains(&ty))
    {
        generated.origins.insert(ty, origin);
    }
}

fn forget_generated(env: &mut HMIREnvironment, def: HMIRDefID, args: &[HMIRValue]) {
    let generated = &mut env.resolver_mut().generated;
    if let Some(value) = generated.calls.get_mut(&def).and_then(|calls| calls.remove(args)) {
        let reserved = value::as_type(&value).expect("a type reservation has a type");
        generated.origins.remove(&reserved);
    }
}
