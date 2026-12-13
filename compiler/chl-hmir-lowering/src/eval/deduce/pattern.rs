use chl_hir::ast::types::Qualifier;
use rustc_hash::FxHashSet;

use chl_hmir::{
    HMIRBodyContext, HMIRDefID, HMIRDefKind, HMIRFunction, HMIRUnitID,
    expr::{HMIRExprID, HMIRExprKind},
    ty::{HMIRExprTypeKind, aggregate::HMIRDeclaredMove},
};
use chl_log::{
    CHLResult,
    catalogue::{mir, typecheck},
};
use chl_tokens::TokenRange;

use crate::{
    env::{
        HMIREnvironment,
        function::{ComptimeContext, FnContext, LocalLoweringContext},
    },
    eval::{eval_type, expr::name, flow, symbol},
    log::hmir_error,
    lower::declaration,
    value::HMIRValue,
};

#[derive(Clone, Copy)]
pub(crate) struct Form<'a> {
    pub(crate) body: &'a HMIRBodyContext,
    pub(crate) expr: HMIRExprID,
    pub(crate) scope: Option<&'a AliasScope<'a>>,
    pub(crate) source: Option<HMIRUnitID>,
    pub(crate) argument: bool,
    pub(crate) eta: bool,
}

pub(crate) struct AliasScope<'a> {
    pub(crate) def: HMIRDefID,
    pub(crate) function: &'a HMIRFunction,
    pub(crate) arguments: Vec<Option<Form<'a>>>,
    pub(crate) values: Vec<Option<HMIRValue>>,
    pub(crate) parent: Option<&'a AliasScope<'a>>,
}

pub(crate) enum Substituted<'a> {
    Form(Form<'a>),
    Value(&'a HMIRValue),
}

impl<'a> Form<'a> {
    pub(crate) fn new(body: &'a HMIRBodyContext, expr: HMIRExprID) -> Self {
        Self {
            body,
            expr,
            scope: None,
            source: None,
            argument: false,
            eta: false,
        }
    }

    pub(crate) fn at(self, expr: HMIRExprID) -> Self {
        Self {
            expr,
            argument: false,
            eta: false,
            ..self
        }
    }

    pub(crate) fn substitute(self) -> Option<Self> {
        match self.resolve() {
            Some(Substituted::Form(form)) => Some(form),
            Some(Substituted::Value(_)) | None => None,
        }
    }

    pub(crate) fn resolve(mut self) -> Option<Substituted<'a>> {
        let argument = self.argument;
        let eta = self.eta;
        while let Some(scope) = self.scope
            && let HMIRExprKind::Local(local) = self.body.expr(self.expr).kind()
            && let Some(index) = scope
                .function
                .params()
                .iter()
                .position(|param| param == local)
        {
            if let Some(arg) = scope.arguments[index] {
                self = arg;
            } else if let Some(value) = scope.values.get(index).and_then(Option::as_ref) {
                return Some(Substituted::Value(value));
            } else {
                return None;
            }
        }
        self.argument = argument;
        self.eta = eta;
        Some(Substituted::Form(self))
    }
}

impl AliasScope<'_> {
    pub(crate) fn contains(&self, def: HMIRDefID) -> bool {
        let mut scope = Some(self);
        while let Some(current) = scope {
            if current.def == def {
                return true;
            }
            scope = current.parent;
        }
        false
    }
}

pub(crate) fn bind_alias<'a>(
    form: Form<'a>,
    def: HMIRDefID,
    function: &'a HMIRFunction,
    curried: &[Option<HMIRValue>],
    bound: Vec<Option<HMIRExprID>>,
) -> AliasScope<'a> {
    let arguments = bound
        .into_iter()
        .enumerate()
        .map(|(index, arg)| {
            if let Some(arg) = arg {
                Some(form.at(arg))
            } else if curried.get(index).is_some_and(Option::is_some) {
                None
            } else {
                function.prototype().params()[index]
                    .default()
                    .map(|expr| Form {
                        source: Some(def.brand()),
                        ..Form::new(function.prototype().defaults(), expr)
                    })
            }
        })
        .collect();
    AliasScope {
        def,
        function,
        arguments,
        values: curried.to_vec(),
        parent: form.scope,
    }
}

pub(crate) fn validate(
    env: &mut HMIREnvironment,
    id: HMIRDefID,
    span: &TokenRange,
) -> CHLResult<()> {
    let comptime = FnContext::Comptime(ComptimeContext::new());
    let mut context = LocalLoweringContext::new(env, None, comptime).sourced(id.brand());
    validate_factory(&mut Validation::default(), &mut context, id, span).map(drop)
}

#[derive(Default)]
struct Validation {
    active: FxHashSet<HMIRDefID>,
    checked: FxHashSet<HMIRDefID>,
}

fn validate_factory(
    validation: &mut Validation,
    context: &mut LocalLoweringContext,
    def: HMIRDefID,
    span: &TokenRange,
) -> CHLResult<bool> {
    if validation.checked.contains(&def) {
        return Ok(true);
    }
    let unit = context.unit(def.brand());
    let source = unit
        .resolve_def(def)
        .expect("alias owner contains its definition");
    let Some(HMIRDefKind::Function(_)) = declaration::canonical(source).kind() else {
        return Err(invalid(span, "a call without a named type factory"));
    };
    let function = symbol::function(context.env_mut(), def)?;
    if !function.returns_type() {
        return Err(invalid(
            span,
            "a call to a function that does not return a type",
        ));
    }
    let Some(root) = function.transparent_body() else {
        return Ok(false);
    };
    if !validation.active.insert(def) {
        return Err(hmir_error(
            span,
            &mir::DEPENDENCY_CYCLE,
            source.name().to_string(),
        ));
    }
    let result = context.relocated(def.brand(), |context| {
        validate_expr(validation, context, &function, root, true)
    });
    validation.active.remove(&def);
    result?;
    validation.checked.insert(def);
    Ok(true)
}

fn validate_expr(
    validation: &mut Validation,
    context: &mut LocalLoweringContext,
    function: &HMIRFunction,
    expr: HMIRExprID,
    type_position: bool,
) -> CHLResult<()> {
    let body = function.body();
    let expression = body.expr(expr);
    match expression.kind() {
        HMIRExprKind::Local(local)
            if !type_position || body.is_type_kind(body.local(*local).ty()) =>
        {
            Ok(())
        }
        HMIRExprKind::Literal(_) if !type_position => Ok(()),
        HMIRExprKind::Def(_) | HMIRExprKind::Name { .. } if type_position => {
            flow::top(eval_type(context, body, expr).and_then(|ty| ty.description())).map(drop)
        }
        HMIRExprKind::Def(_) | HMIRExprKind::Name { .. } => Ok(()),
        HMIRExprKind::Type(ty)
            if !matches!(
                ty.kind(),
                HMIRExprTypeKind::Dependent
            ) && !matches!(
                ty.semantics().move_semantics,
                HMIRDeclaredMove::CopyTraits(_)
            ) =>
        {
            ty.kind().map::<_, _, _, Qualifier, _>(
                &mut (validation, context),
                |(validation, context), expr| {
                    validate_expr(validation, context, function, *expr, true)
                },
                |(validation, context), expr| {
                    validate_expr(validation, context, function, *expr, false)
                },
            )?;
            Ok(())
        }
        HMIRExprKind::Call {
            callee,
            args,
            named,
        } => {
            let callee = body.expr(*callee);
            let def = match callee.kind() {
                HMIRExprKind::Def(def) => Some(*def),
                HMIRExprKind::Name { name, tag } => {
                    name::resolve(context, callee.span(), name, *tag)?
                }
                _ => None,
            };
            let Some(def) = def else {
                return Err(invalid(
                    callee.span(),
                    "a call without a named type factory",
                ));
            };
            let transparent = validate_factory(validation, context, def, callee.span())?;
            if transparent {
                for arg in args.iter().chain(named.iter().map(|(_, arg)| arg)) {
                    validate_expr(validation, context, function, *arg, false)?;
                }
            }
            Ok(())
        }
        _ => Err(invalid(expression.span(), "this expression")),
    }
}

fn invalid(span: &TokenRange, feature: &str) -> chl_log::error::CHLError {
    let args = (feature.into(), "a transparent type alias".into());
    hmir_error(span, &typecheck::INVALID_CONTEXT, args)
}
