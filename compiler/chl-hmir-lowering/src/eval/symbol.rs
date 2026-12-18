use std::{ops::Deref, rc::Rc};

use chl_hir::ast::types::HIRTagKind;
use chl_hmir::{
    HMIRBodyContext, HMIRComptimeGlobal, HMIRDeclaration, HMIRDeclarationRole, HMIRDef, HMIRDefID,
    HMIRDefKind, HMIRFnSignature, HMIRFunction, HMIRGlobal,
    expr::HMIRExprID,
    ty::{
        HMIRExprType, HMIRType, HMIRTypeID, HMIRTypeKind, HMIRUndefined,
        aggregate::{HMIRTypeQualifiers, HMIRTypeTraits},
        context::HMIRTypeContext,
    },
};
use chl_log::{
    CHLResult,
    catalogue::{mir, typecheck},
    error::CHLError,
};
use chl_tokens::TokenRange;
use chl_util::linkage::LinkageMode;

use crate::{
    env::{
        HMIREnvironment,
        function::{ComptimeContext, FnContext, LocalLoweringContext},
        resolver::{CompletingAggregate, CompletingSource, SymbolState, demand},
        symbols::HMIRUnitHandle,
    },
    eval::{self, EvalResult, comptime, deduce, eval_expected, eval_type, flow, name::type_value, types},
    log::hmir_error,
    lower::declaration,
    value::{
        HMIRValue, HMIRValueKind, ValueOrigin,
        address::{Addressable, HMIRAddress},
        as_int,
        immediate::HMIRImmValue,
        int,
    },
};

// The value 'def' names, evaluated the first time it is asked for
pub(crate) fn value(env: &mut HMIREnvironment, def: HMIRDefID) -> CHLResult<HMIRValue> {
    match env.resolver().symbols.state(def) {
        SymbolState::Ready(value) | SymbolState::Evaluating(Some(value)) => return Ok(value.clone()),
        SymbolState::Evaluating(None) => return Err(cycle(env, def)),
        SymbolState::Declared => {}
    }
    env.resolver_mut()
        .symbols
        .states
        .insert(def, SymbolState::Evaluating(None));
    let result = evaluating(env, def, |context| evaluate(context, def));
    let state = match &result {
        Ok(value) => SymbolState::Ready(value.clone()),
        Err(_) => SymbolState::Declared,
    };
    env.resolver_mut().symbols.states.insert(def, state);
    result
}

// Evaluates the body of the type 'def' reserved as 'ty'
pub(crate) fn complete(env: &mut HMIREnvironment, def: HMIRDefID, ty: HMIRTypeID) -> CHLResult<()> {
    let base = env.underlying(ty);
    env.resolver_mut().pending.remove(&base);
    env.resolver_mut()
        .layout
        .completing
        .insert(base, CompletingAggregate::new(CompletingSource::Global(def)));
    let result = evaluating(env, def, |context| body(context, def, ty));
    let recorded = env
        .resolver_mut()
        .layout
        .completing
        .remove(&base)
        .map(|entry| entry.recorded);
    result?;
    #[cfg(debug_assertions)]
    if let Some(recorded) = recorded {
        let span = env.resolve_type_id(ty).decl_span().clone();
        types::verify_symbolic_layout(env, ty, recorded, &span)?;
    }
    Ok(())
}

pub(crate) fn signature(
    env: &mut HMIREnvironment,
    def: HMIRDefID,
) -> CHLResult<HMIRFnSignature<HMIRTypeID>> {
    let value = value(env, def)?;
    let HMIRTypeKind::Function { signature, .. } = env.resolve_kind(env.referent(value.ty())) else {
        unreachable!("a function binding has a function type")
    };
    Ok(signature.clone())
}

pub(crate) fn value_type(env: &mut HMIREnvironment, def: HMIRDefID) -> CHLResult<HMIRTypeID> {
    let value = value(env, def)?;
    Ok(env.referent(value.ty()))
}

pub(crate) enum Function<'hmir> {
    Source(HMIRUnitHandle<'hmir>, HMIRDefID),
    Elaborated(Rc<HMIRFunction>),
}

impl Deref for Function<'_> {
    type Target = HMIRFunction;

    fn deref(&self) -> &Self::Target {
        match self {
            Self::Source(unit, def) => {
                declaration::function(unit.resolve_def(*def).expect("function exists"))
            }
            Self::Elaborated(function) => function,
        }
    }
}

pub(crate) fn function<'hmir>(
    env: &mut HMIREnvironment<'_, 'hmir>,
    def: HMIRDefID,
) -> CHLResult<Function<'hmir>> {
    let unit = env
        .symbols_mut()
        .owner(def.brand())
        .expect("function owner exists");
    let source = Function::Source(unit, def);
    let expanded = match env.resolver().symbols.elaborated.get(&def) {
        Some(expanded) => expanded.clone(),
        None => {
            let expanded = deduce::signature::elaborate(env, def, &source)?.map(Rc::new);
            env.resolver_mut()
                .symbols
                .elaborated
                .insert(def, expanded.clone());
            expanded
        }
    };
    Ok(expanded.map_or(source, Function::Elaborated))
}

fn evaluating<T>(
    env: &mut HMIREnvironment,
    def: HMIRDefID,
    evaluate: impl FnOnce(&mut LocalLoweringContext) -> CHLResult<T>,
) -> CHLResult<T> {
    env.resolver_mut().symbols.active.push(def);
    let result = {
        let mut context =
            LocalLoweringContext::new(env, None, FnContext::Comptime(ComptimeContext::new()))
                .sourced(def.brand());
        evaluate(&mut context)
    };
    env.resolver_mut().symbols.active.pop();
    result
}

pub(crate) fn name(env: &HMIREnvironment, def: HMIRDefID) -> String {
    env.symbols().resolve_definition(def).display_name()
}

fn cycle(env: &HMIREnvironment, def: HMIRDefID) -> CHLError {
    let active = &env.resolver().symbols.active;
    let start = active.iter().position(|active| *active == def).unwrap_or(0);
    let path = active[start..]
        .iter()
        .chain(std::iter::once(&def))
        .map(|id| name(env, *id))
        .collect::<Vec<_>>()
        .join(" -> ");
    let span = env.symbols().resolve_definition(def).declarations()[0].span();
    hmir_error(span, &mir::DEPENDENCY_CYCLE, path)
}

fn evaluate(context: &mut LocalLoweringContext, id: HMIRDefID) -> CHLResult<HMIRValue> {
    let unit = context.unit(id.brand());
    let def = unit.resolve_def(id).unwrap();
    let declaration = declaration::canonical(def);
    let span = declaration.span();
    match declaration.kind() {
        HMIRDefKind::ComptimeGlobal(global)
            if let Some(tag) = declaration.tag()
                && let Some(declared) = types::aggregate(global.body(), global.initializer()) =>
        {
            tagged(context, id, declaration, tag, declared.ty)
        }
        HMIRDefKind::Function(_) => {
            let function = function(context.env_mut(), id)?;
            function_value(context, id, &function, span)
        }
        HMIRDefKind::Global(_) => global_value(context, id, def, declaration),
        HMIRDefKind::ComptimeGlobal(global) => comptime_value(context, id, global, span),
    }
}

// The body of the aggregate 'id' declares, completing the type reserved for it
fn body(context: &mut LocalLoweringContext, id: HMIRDefID, ty: HMIRTypeID) -> CHLResult<()> {
    let unit = context.unit(id.brand());
    let def = unit.resolve_def(id).unwrap();
    let HMIRDefKind::ComptimeGlobal(global) = declaration::canonical(def).kind() else {
        unreachable!("an aggregate is declared by a type")
    };
    let declared = types::aggregate(global.body(), global.initializer())
        .expect("a pending type declares an aggregate");
    types::define_aggregate(context, global.body(), declared, Some(ty))?;
    Ok(())
}

// A tagged aggregate is named before its body is evaluated, so that the body may refer to it
fn tagged(
    context: &mut LocalLoweringContext,
    id: HMIRDefID,
    declaration: &HMIRDeclaration,
    tag: HIRTagKind,
    declared: &HMIRExprType,
) -> CHLResult<HMIRValue> {
    let placeholder = HMIRType::new(
        HMIRTypeKind::Undefined(HMIRUndefined::Forward(Some(tag))),
        HMIRTypeQualifiers::default(),
        HMIRTypeTraits::default(),
        declaration.span().clone(),
        declared.debug_name().map(str::to_owned),
    );
    let name = declaration::type_name(context.unit(id.brand()).resolve_def(id).unwrap());
    let ty = types::reserve_nominal(context.env_mut(), placeholder, None);
    types::name_type(context.env_mut(), ty, name);
    if declaration.role() == HMIRDeclarationRole::Definition {
        context.env_mut().resolver_mut().pending.insert(ty, id);
    }
    Ok(type_value(context, ty, declaration.span()))
}

fn function_value(
    context: &mut LocalLoweringContext,
    id: HMIRDefID,
    function: &HMIRFunction,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let signature = flow::top(types::eval_signature(context, function))?;
    let ty = types::callable(context.env_mut(), signature, span);
    let address = HMIRAddress::new(Addressable::Def(id), 0);
    Ok(HMIRValue::new(ty, HMIRImmValue::Address(address)))
}

fn global_value(
    context: &mut LocalLoweringContext,
    id: HMIRDefID,
    def: &HMIRDef,
    declaration: &HMIRDeclaration,
) -> CHLResult<HMIRValue> {
    let span = declaration.span();
    let HMIRDefKind::Global(canonical) = declaration.kind() else {
        unreachable!("a global is declared as one")
    };
    let replacement = if declaration.overwrites() {
        Some(global_type(context, id, canonical, span)?)
    } else {
        None
    };
    let mut merged = replacement;
    let mut original = None;
    for other in def.declarations() {
        if replacement.is_some() && std::ptr::eq(other, declaration) {
            continue;
        }
        let HMIRDefKind::Global(global) = other.kind() else {
            continue;
        };
        let ty = global_type(context, id, global, other.span())?;
        if let Some(replacement) = replacement {
            let env = context.env();
            let matches = if other.point() < declaration.point() {
                declaration::integer_types_alike(env, replacement, ty, true)
                    && types::alike(env, *original.get_or_insert(ty), ty, true)
            } else {
                types::alike(env, replacement, ty, true)
            };
            if !matches {
                return Err(declaration::incompatible(def, other));
            }
            continue;
        }
        merged = Some(match merged {
            None => ty,
            Some(previous) => composite(context.env(), previous, ty)
                .ok_or_else(|| declaration::incompatible(def, other))?,
        });
    }
    let mut ty = merged.expect("a global has a type");
    types::require_nonreference(context.env(), ty, "a global variable declaration", span)?;
    let linkage = declaration::linkage(def);
    let unbounded = matches!(
        context.env().resolve_kind(ty),
        HMIRTypeKind::Undefined(HMIRUndefined::Array { .. })
    );
    if unbounded && linkage != LinkageMode::Extern && canonical.initializer().is_none() {
        ty = types::array(context.env_mut(), ty, 1, span);
    }
    let tentative = declaration.role() == HMIRDeclarationRole::Tentative && unbounded;
    if !demand::complete(context.env_mut(), ty)? && !tentative && linkage != LinkageMode::Extern {
        let subject = format!("global of type '{}'", types::name(context.env(), ty));
        return Err(hmir_error(span, &typecheck::INCOMPLETE_TYPE, subject));
    }
    Ok(address(context, id, ty, span))
}

// The type one declaration gives a global, completed from its initializer where the declared type is not
fn global_type(
    context: &mut LocalLoweringContext,
    id: HMIRDefID,
    global: &HMIRGlobal,
    span: &TokenRange,
) -> CHLResult<HMIRTypeID> {
    let declared = flow::boundary(eval_type(context, global.body(), global.ty()))?;
    let known = declared.known().copied();
    if let Some(known) = known
        && (demand::complete(context.env_mut(), known)?
            || global.initializer().is_none() && declared.standing().is_some())
    {
        return Ok(known);
    }
    let Some(initializer) = global.initializer() else {
        return Err(match declared {
            flow::Evaluation::Incomplete(incomplete) => incomplete.error(),
            flow::Evaluation::Ready(_) => unreachable!("a ready type without an initializer stands"),
        });
    };
    if let Some(known) = known {
        let provisional = address(context, id, known, span);
        context
            .env_mut()
            .resolver_mut()
            .symbols
            .states
            .insert(id, SymbolState::Evaluating(Some(provisional)));
    }
    let inferred = match known {
        Some(_) => eval::eval_comptime(context, global.body(), initializer, known)?.ty(),
        None => {
            let ty = flow::top(
                flow::boundary(crate::eval::deduce::typed(context, span, false, |child| {
                    eval::eval(child, global.body(), initializer)
                }))?
                .description(),
            )?;
            types::qualify::value(context, ty, span)
        }
    };
    flow::boundary(declared.complete(context, global.body(), Some(inferred)))
}

fn address(
    context: &mut LocalLoweringContext,
    id: HMIRDefID,
    ty: HMIRTypeID,
    span: &TokenRange,
) -> HMIRValue {
    let reference = types::reference(context.env_mut(), ty, None, span);
    HMIRValue::new(
        reference,
        HMIRImmValue::Address(HMIRAddress::new(Addressable::Def(id), 0)),
    )
}

// A type definition names the type it evaluates to; any other comptime global is its frozen initializer
fn comptime_value(
    context: &mut LocalLoweringContext,
    id: HMIRDefID,
    global: &HMIRComptimeGlobal,
    span: &TokenRange,
) -> CHLResult<HMIRValue> {
    let declared = flow::top(
        flow::boundary(eval::eval_annotation(context, global.body(), global.ty()))?.description(),
    )?;
    if !matches!(context.env().resolve_kind(declared), HMIRTypeKind::Type(_)) {
        types::require_nonreference(
            context.env(),
            declared,
            "a global variable declaration",
            span,
        )?;
        let value =
            eval::eval_comptime(context, global.body(), global.initializer(), Some(declared))?;
        types::require_nonreference(
            context.env(),
            value.ty(),
            "a global variable declaration",
            span,
        )?;
        let value: HMIRValue =
            comptime::independent(context, value, "a comptime global initializer", span)?.into();
        let origin = (!matches!(
            value.kind(),
            HMIRValueKind::Immediate(HMIRImmValue::Unit | HMIRImmValue::Type(_))
        ))
        .then(|| Rc::new(ValueOrigin::Symbol(id)));
        return Ok(value.with_origin(origin));
    }
    let source = context.env().symbols().resolve_definition(id);
    let name = source.name().name.to_string();
    let symbol_name = declaration::type_name(source);
    let publish = |env: &mut HMIREnvironment, value| {
        env.resolver_mut()
            .symbols
            .states
            .insert(id, SymbolState::Evaluating(Some(value)));
    };
    let body = global.body();
    let value =
        types::alias::define(
            context,
            name,
            span,
            publish,
            |context, reserved| match types::aggregate(body, global.initializer()) {
                Some(declared) => {
                    types::name_type(context.env_mut(), reserved, symbol_name);
                    types::define_aggregate(context, body, declared, Some(reserved))
                }
                None => flow::top(
                    flow::boundary(eval_type(context, body, global.initializer()))?.description(),
                ),
            },
        )?;
    let declared = types::infer(context.env_mut(), declared, value.ty(), span)?;
    eval::coerce::implicit::standard(context, value, declared, span)
}

// Two declarations of a global agree on its type, though one may bound an array the other leaves unbounded
fn composite(env: &HMIREnvironment, a: HMIRTypeID, b: HMIRTypeID) -> Option<HMIRTypeID> {
    if types::alike(env, a, b, true) {
        return Some(a);
    }
    if env.qualifiers(a) != env.qualifiers(b)
        || env.alignment(a) != env.alignment(b)
        || env.traits(a) != env.traits(b)
    {
        return None;
    }
    let array = |ty| match *env.resolve_kind(ty) {
        HMIRTypeKind::Array { element, .. } => Some((element, true)),
        HMIRTypeKind::Undefined(HMIRUndefined::Array { element }) => Some((element, false)),
        _ => None,
    };
    let ((left, left_bound), (right, right_bound)) = (array(a)?, array(b)?);
    match (left_bound, right_bound) {
        (false, true) if types::alike(env, left, right, true) => Some(b),
        (true, false) if types::alike(env, left, right, true) => Some(a),
        _ => None,
    }
}

pub(crate) fn eval_enum_member(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    span: &TokenRange,
    value: HMIRExprID,
    target: HMIRExprID,
) -> EvalResult<flow::Evaluation<HMIRValue>> {
    let target = eval_type(context, body, target)?.ready()?;
    let value = eval_expected(context, body, value, Some(target))?
        .complete(context, body, Some(target))?;
    let Some(number) = as_int(&value) else {
        let subject = ("enum member".into(), "a compile-time integer".into(), None);
        return Err(hmir_error(span, &typecheck::TYPE_REQUIREMENT, subject).into());
    };
    let typed = int(context.env(), number, target);
    if number < 0 && !types::int_type(context.env(), value.ty()).signed() {
        return Err(
            hmir_error(span, &typecheck::ENUM_MEMBER_RANGE, (number as u128).to_string()).into(),
        );
    }
    if as_int(&typed) != Some(number) {
        return Err(hmir_error(span, &typecheck::ENUM_MEMBER_RANGE, number.to_string()).into());
    }
    Ok(flow::Evaluation::Ready(typed))
}

// The value a storage global starts with: its initializer, or else zero
pub(crate) fn initialize(context: &mut LocalLoweringContext, id: HMIRDefID) -> CHLResult<HMIRValue> {
    let unit = context.unit(id.brand());
    let def = unit.resolve_def(id).unwrap();
    let declaration = declaration::canonical(def);
    let HMIRDefKind::Global(global) = declaration.kind() else {
        unreachable!("only storage globals have initial values");
    };
    let span = declaration.span();
    let mut child = context
        .child(None, FnContext::Comptime(ComptimeContext::new()), None)
        .sourced(id.brand());
    let ty = value_type(child.env_mut(), id)?;
    match global.initializer() {
        Some(expr) => eval::eval_comptime(&mut child, global.body(), expr, Some(ty)),
        None if global.linkage() == LinkageMode::Extern => {
            let subject = format!("initial value of '{}'", def.name());
            Err(hmir_error(span, &mir::COMPTIME_UNAVAILABLE, subject))
        }
        None => zero(&mut child, ty, span).map(|value| HMIRValue::new(ty, value)),
    }
}

fn zero(
    context: &mut LocalLoweringContext,
    ty: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRImmValue> {
    require_global_zero(context.env(), ty, span)?;
    types::zero(context.env(), ty).ok_or_else(|| {
        let subject = format!("global of type '{}'", types::name(context.env(), ty));
        hmir_error(span, &typecheck::INCOMPLETE_TYPE, subject)
    })
}

pub(crate) fn require_global_zero(
    env: &HMIREnvironment,
    ty: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<()> {
    if !types::is_zero_initializable(env, ty) {
        let kind = (
            format!("a global of type '{}'", types::name(env, ty)),
            "a declaration without an initializer".into(),
        );
        return Err(hmir_error(span, &typecheck::INVALID_CONTEXT, kind));
    }
    Ok(())
}
