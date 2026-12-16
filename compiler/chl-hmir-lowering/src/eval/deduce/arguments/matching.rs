use chl_hmir::{
    HMIRFunction, HMIRFunctionStage,
    expr::{HMIRExprID, HMIRExprKind},
    ty::{
        HMIRExprType, HMIRExprTypeKind, HMIRTypeID, HMIRTypeKind, HMIRUndefined, PointerKind,
        aggregate::{HMIRDeclaredMove, HMIRTypeSemantics},
        context::HMIRTypeContext,
        intrinsic::HMIRIntWidth,
    },
};
use chl_log::{CHLResult, catalogue::mir};
use chl_tokens::TokenRange;

use crate::{
    env::function::LocalLoweringContext,
    eval::{
        call::{self, dependent::Frame},
        deduce::{
            self,
            pattern::{self, Form},
        },
        eval, staged, symbol, types,
    },
    log::hmir_error,
    value::{self, HMIRValue},
};

use super::{Deduction, inference::try_probe, instance, record};

pub(super) fn unify(
    deduction: &mut Deduction,
    context: &mut LocalLoweringContext,
    frame: &mut Frame,
    form: Form<'_>,
    actual: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<()> {
    let Some(form) = form.substitute() else {
        return Ok(());
    };
    match form.body.expr(form.expr).kind() {
        HMIRExprKind::Local(_) => {
            if let Some(index) = parameter(deduction.function, form) {
                let actual = argument_type(context, form, actual, span);
                let actual = deduce::type_constant(context, actual, span);
                record(deduction, context, frame, index, actual, span)?;
            }
            Ok(())
        }
        HMIRExprKind::Call {
            callee,
            args,
            named,
        } => {
            let Some(callee) = try_probe(context, frame, form.at(*callee), span, eval)? else {
                return Ok(());
            };
            let (callee, curried) = match value::into_application(callee) {
                Ok(application) => (*application.callee, application.args),
                Err(callee) => (callee, Vec::new()),
            };
            let Some(def) = value::as_function(&callee) else {
                return Ok(());
            };
            let function = symbol::function(context.env_mut(), def)?;
            let instance = instance(context, def, actual).or_else(|| {
                let inner = context.env().reference_inner(actual).filter(|_| form.argument)?;
                instance(context, def, inner)
            });
            let root = function.structural_body().filter(|_| instance.is_none());
            if instance.is_none() && root.is_none() {
                return Ok(());
            }
            let name = symbol::name(context.env(), def);
            if root.is_some() && form.scope.is_some_and(|scope| scope.contains(def)) {
                let subject = format!("transparent type alias '{name}'");
                return Err(hmir_error(span, &mir::DEPENDENCY_CYCLE, subject));
            }
            let (arguments, partial) = call::bind(
                Some(&function),
                function.signature(),
                &curried,
                form.body,
                args,
                named,
                &name,
                form.body.expr(form.expr).span(),
            )?;
            if partial {
                return Ok(());
            }
            if let Some(instance) = instance {
                return match_instance(deduction, context, frame, form, arguments, instance, span);
            }
            let scope = pattern::bind_alias(form, def, &function, &curried, arguments);
            let expanded = Form {
                body: function.body(),
                expr: root.expect("a constructor match without an instance has a structural body"),
                scope: Some(&scope),
                source: Some(def.brand()),
                argument: form.argument,
                eta: form.eta,
            };
            unify(deduction, context, frame, expanded, actual, span)
        }
        HMIRExprKind::Type(ty) => structure(deduction, context, frame, form, ty, actual, span),
        _ => Ok(()),
    }
}

fn match_instance(
    deduction: &mut Deduction,
    context: &mut LocalLoweringContext,
    frame: &mut Frame,
    form: Form<'_>,
    arguments: Vec<Option<HMIRExprID>>,
    instance: Vec<HMIRValue>,
    span: &TokenRange,
) -> CHLResult<()> {
    for (arg, actual) in arguments.into_iter().zip(instance) {
        let Some(arg) = arg else {
            continue;
        };
        let arg = form.at(arg);
        if let Some(ty) = value::as_type(&actual) {
            unify(deduction, context, frame, arg, ty, span)?;
        } else if let Some(index) = arg
            .substitute()
            .and_then(|arg| parameter(deduction.function, arg))
        {
            record(deduction, context, frame, index, actual, span)?;
        }
    }
    Ok(())
}

fn argument_type(
    context: &mut LocalLoweringContext,
    form: Form<'_>,
    actual: HMIRTypeID,
    span: &TokenRange,
) -> HMIRTypeID {
    if form.argument {
        types::qualify::value(context, actual, span)
    } else {
        actual
    }
}

fn structure(
    deduction: &mut Deduction,
    context: &mut LocalLoweringContext,
    frame: &mut Frame,
    form: Form<'_>,
    ty: &HMIRExprType,
    actual: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<()> {
    let actual = match ty.kind() {
        HMIRExprTypeKind::ReferenceTo { .. } | HMIRExprTypeKind::Staged(..) => actual,
        _ => argument_type(context, form, actual, span),
    };
    let env = context.env();
    let transparent = form.scope.is_some() || deduction.function.transparent_body().is_some();
    let (inner, actual) = match ty.kind() {
        HMIRExprTypeKind::PointerTo { inner, kind } => {
            let actual = match env.resolve_kind(actual) {
                HMIRTypeKind::PointerTo {
                    inner,
                    kind: actual_kind,
                } if actual_kind == kind || form.argument && actual_kind >= kind => Some(*inner),
                _ if *kind == PointerKind::Standard => {
                    let base = env.referent(actual);
                    if env.is_function(base) {
                        Some(base)
                    } else {
                        env.array_inner(actual)
                    }
                }
                _ => None,
            };
            (*inner, actual)
        }
        HMIRExprTypeKind::ReferenceTo { inner, .. } => (*inner, Some(env.referent(actual))),
        HMIRExprTypeKind::Array { element, length } => {
            let actual_element = env
                .array_inner(actual)
                .or_else(|| env.pointer_inner(actual));
            let actual_length = match env.resolve_kind(actual) {
                HMIRTypeKind::Array { length, .. } => Some(*length),
                _ => None,
            };
            if let Some(actual_element) = actual_element {
                unify(
                    deduction,
                    context,
                    frame,
                    form.at(*element),
                    actual_element,
                    span,
                )?;
            }
            if let Some(actual_length) = actual_length.filter(|_| transparent)
                && let Some(index) = form
                    .at(*length)
                    .substitute()
                    .and_then(|bound| parameter(deduction.function, bound))
            {
                let ty = types::int(context.env_mut(), HMIRIntWidth::I64, false, span);
                let value = value::int(context.env(), i128::from(actual_length), ty);
                record(deduction, context, frame, index, value, span)?;
            }
            return Ok(());
        }
        HMIRExprTypeKind::Undefined(HMIRUndefined::Array { element }) if transparent => {
            (*element, env.array_inner(actual))
        }
        HMIRExprTypeKind::Struct { fields, packed }
        | HMIRExprTypeKind::Union { fields, packed }
            if transparent =>
        {
            let actual_fields = match (ty.kind(), env.resolve_kind(actual)) {
                (
                    HMIRExprTypeKind::Struct { .. },
                    HMIRTypeKind::Struct {
                        fields,
                        packed: actual_packed,
                    },
                )
                | (
                    HMIRExprTypeKind::Union { .. },
                    HMIRTypeKind::Union {
                        fields,
                        packed: actual_packed,
                    },
                ) if packed == actual_packed => fields,
                _ => return Ok(()),
            };
            let HMIRDeclaredMove::Explicit(move_semantics) = ty.semantics().move_semantics else {
                return Ok(());
            };
            let actual_semantics = env.semantics(actual);
            if env.strong_identifier(actual).is_some()
                || move_semantics != actual_semantics.move_semantics
                || ty.semantics().unsafe_move != actual_semantics.unsafe_move
                || fields.len() != actual_fields.len()
                || fields.iter().zip(actual_fields).any(|(pattern, actual)| {
                    pattern.name() != actual.name()
                        || pattern.bit_width() != actual.bit_width()
                        || pattern.has_payload() != actual.has_payload()
                })
            {
                return Ok(());
            }

            let actual_types = actual_fields.iter().map(|field| *field.ty()).collect::<Vec<_>>();
            for (pattern, actual) in fields.iter().zip(actual_types) {
                unify(deduction, context, frame, form.at(*pattern.ty()), actual, span)?;
            }
            return Ok(());
        }
        HMIRExprTypeKind::TaggedUnion { fields } if transparent => {
            let HMIRTypeKind::TaggedUnion {
                fields: actual_fields,
            } = env.resolve_kind(actual)
            else {
                return Ok(());
            };
            let HMIRDeclaredMove::Explicit(move_semantics) = ty.semantics().move_semantics else {
                return Ok(());
            };
            let actual_semantics = env.semantics(actual);
            if env.strong_identifier(actual).is_some()
                || move_semantics != actual_semantics.move_semantics
                || ty.semantics().unsafe_move != actual_semantics.unsafe_move
                || fields.len() != actual_fields.len()
                || fields.iter().zip(actual_fields).any(|(pattern, actual)| {
                    pattern.name() != actual.name()
                        || pattern.bit_width() != actual.bit_width()
                        || pattern.has_payload() != actual.has_payload()
                })
            {
                return Ok(());
            }

            let actual_types = actual_fields.iter().map(|field| *field.ty()).collect::<Vec<_>>();
            for (pattern, actual) in fields.iter().zip(actual_types) {
                unify(deduction, context, frame, form.at(*pattern.ty()), actual, span)?;
            }
            return Ok(());
        }
        HMIRExprTypeKind::Aligned { inner, .. } => {
            unify(deduction, context, frame, form.at(*inner), actual, span)?;
            return Ok(());
        }
        HMIRExprTypeKind::Nominal { inner, .. } => {
            let declared = ty.semantics();
            if declared.unsafe_move || declared.move_semantics != HMIRDeclaredMove::default() {
                return Ok(());
            }
            let qualifiers = HMIRTypeSemantics {
                constant: declared.constant,
                volatile: declared.volatile,
                ..Default::default()
            };
            (
                *inner,
                Some(types::qualify::remove(context, actual, qualifiers, span)),
            )
        }
        HMIRExprTypeKind::Staged(inner, _) => {
            let shape = if form.argument {
                env.referent(actual)
            } else {
                actual
            };
            let mut inner = form.at(*inner);
            let actual = match env.resolve_kind(shape) {
                HMIRTypeKind::Staged(inner_ty, _) => {
                    inner.argument = form.argument;
                    *inner_ty
                }
                HMIRTypeKind::Function { signature, .. } if form.eta => {
                    staged::eta_result(env, signature, 0).unwrap_or(actual)
                }
                _ => {
                    inner.argument = form.argument;
                    actual
                }
            };
            return unify(deduction, context, frame, inner, actual, span);
        }
        HMIRExprTypeKind::Function { signature, .. } => {
            let actual = env
                .pointer_inner(actual)
                .unwrap_or_else(|| env.referent(actual));
            let HMIRTypeKind::Function {
                signature: actual, ..
            } = env.resolve_kind(actual)
            else {
                return Ok(());
            };
            if actual.is_variadic() != signature.is_variadic()
                || actual.params().len() != signature.params().len()
            {
                return Ok(());
            }
            let actual = actual.clone();
            for (param, actual) in signature.params().iter().zip(actual.params()) {
                unify(
                    deduction,
                    context,
                    frame,
                    form.at(*param.ty()),
                    if frame.lift.is_some() { staged::unlift(context.env(), *actual.ty()) } else { *actual.ty() },
                    span,
                )?;
            }
            let result = if form.eta
                && signature.stage() == HMIRFunctionStage::Comptime
                && let Some(result) =
                    staged::eta_result(context.env(), &actual, signature.params().len())
            {
                staged::lift(context.env_mut(), result, span)?
            } else {
                if frame.lift.is_some() { staged::unlift(context.env(), *actual.return_type()) } else { *actual.return_type() }
            };
            return unify(
                deduction,
                context,
                frame,
                form.at(*signature.return_type()),
                result,
                span,
            );
        }
        _ => return Ok(()),
    };
    if let Some(actual) = actual {
        unify(deduction, context, frame, form.at(inner), actual, span)?;
    }
    Ok(())
}

fn parameter(function: &HMIRFunction, form: Form<'_>) -> Option<usize> {
    let HMIRExprKind::Local(local) = form.body.expr(form.expr).kind() else {
        return None;
    };
    let index = function.params().iter().position(|param| param == local)?;
    function.prototype().params()[index]
        .deduction_site()
        .is_none_or(|site| site == form.expr)
        .then_some(index)
}
