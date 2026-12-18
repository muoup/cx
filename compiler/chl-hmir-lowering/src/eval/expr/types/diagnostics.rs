use chl_hmir::{
    HMIRBodyContext, HMIRDefKind,
    expr::{HMIRExprID, HMIRExprKind},
    ty::{HMIRExprTypeKind, HMIRTypeID, HMIRTypeKind, context::HMIRTypeContext},
};
use chl_log::{
    catalogue::typecheck,
    error::{CHLError, CHLRawError, context::from_token_range, message::CHLErrorMessage},
};
use chl_tokens::TokenRange;

use crate::{
    env::HMIREnvironment,
    eval::types::{self, aggregate, conversion_names},
    value,
};

struct StagedParameterMismatch {
    function: HMIRTypeID,
    parameter: usize,
    expected: HMIRTypeID,
    actual: HMIRTypeID,
    names: (String, String),
}

impl CHLErrorMessage for StagedParameterMismatch {
    fn code(&self) -> String {
        typecheck::TYPE_MISMATCH.code.into()
    }

    fn message(&self) -> String {
        let (expected, actual) = self.names.clone();
        (typecheck::TYPE_MISMATCH.message)(("staged parameter".into(), expected, actual))
    }
}

pub(crate) fn staged_parameter_mismatch(
    env: &HMIREnvironment,
    function: HMIRTypeID,
    parameter: usize,
    expected: HMIRTypeID,
    actual: HMIRTypeID,
    span: &TokenRange,
) -> CHLError {
    let names = deduction_names(env, expected, actual, None);
    let message = StagedParameterMismatch {
        function,
        parameter,
        expected,
        actual,
        names,
    };
    CHLError::new(CHLRawError(Box::new(message)), from_token_range(span))
}

pub(crate) fn name_field_mismatch(
    env: &HMIREnvironment,
    owner: HMIRTypeID,
    field: HMIRTypeID,
    index: usize,
    error: CHLError,
) -> CHLError {
    let Some(mismatch) = error.message_as::<StagedParameterMismatch>() else {
        return error;
    };
    if mismatch.function != field {
        return error;
    }
    let view = argument_view(env, owner, index, mismatch.parameter);
    let names = deduction_names(env, mismatch.expected, mismatch.actual, view);
    if names == mismatch.names {
        return error;
    }
    error.with_message(typecheck::TYPE_MISMATCH.bind(("staged parameter".into(), names.0, names.1)))
}

pub(crate) fn deduction_names(
    env: &HMIREnvironment,
    mut expected: HMIRTypeID,
    mut actual: HMIRTypeID,
    view: Option<HMIRTypeID>,
) -> (String, String) {
    loop {
        if let Some(view) = view
            && types::identity(env, view) == expected
            && env.qualifiers(view) == env.qualifiers(expected)
            && env.alignment(view) == env.alignment(expected)
            && env.traits(view) == env.traits(expected)
        {
            expected = view;
        }
        let Some((left, right)) = shared_operator(env, expected, actual) else {
            return conversion_names(env, expected, actual);
        };
        expected = left;
        actual = right;
    }
}

fn argument_view(
    env: &HMIREnvironment,
    owner: HMIRTypeID,
    field: usize,
    parameter: usize,
) -> Option<HMIRTypeID> {
    let (def, args) = env.resolver().generated.origin(types::view(env, owner))?;
    let generator = env
        .symbols()
        .resolve_definition(def)
        .declarations()
        .iter()
        .find_map(|decl| match decl.kind() {
            HMIRDefKind::Function(function) if function.def().is_some() => Some(function),
            _ => None,
        })?;
    let body = generator.body();
    let ty = aggregate(body, generator.def()?.root())?.ty;
    let (HMIRExprTypeKind::Struct { fields, .. } | HMIRExprTypeKind::Union { fields, .. }) =
        ty.kind()
    else {
        return None;
    };
    let HMIRExprKind::Type(callback) = operator_base(body, *fields.get(field)?.ty()) else {
        return None;
    };
    let HMIRExprTypeKind::Function { signature, .. } = callback.kind() else {
        return None;
    };
    let HMIRExprKind::Local(local) = operator_base(body, *signature.params().get(parameter)?.ty())
    else {
        return None;
    };
    let index = generator.params().iter().position(|param| param == local)?;
    value::as_type(args.get(index)?)
}

fn operator_base(body: &HMIRBodyContext, mut expr: HMIRExprID) -> &HMIRExprKind {
    loop {
        let kind = body.expr(expr).kind();
        let HMIRExprKind::Type(ty) = kind else {
            return kind;
        };
        expr = match ty.kind() {
            HMIRExprTypeKind::Staged(inner, _)
            | HMIRExprTypeKind::PointerTo { inner, .. }
            | HMIRExprTypeKind::ReferenceTo { inner, .. }
            | HMIRExprTypeKind::Array { element: inner, .. } => *inner,
            HMIRExprTypeKind::Nominal(nominal) if !nominal.is_strong() => *nominal.inner(),
            _ => return kind,
        };
    }
}

fn shared_operator(
    env: &HMIREnvironment,
    left: HMIRTypeID,
    right: HMIRTypeID,
) -> Option<(HMIRTypeID, HMIRTypeID)> {
    if [left, right].iter().any(|&ty| {
        env.strong_id(ty).is_some()
            || env
                .resolver()
                .generated
                .origin(types::view(env, ty))
                .is_some()
    }) || env.qualifiers(left) != env.qualifiers(right)
        || env.alignment(left) != env.alignment(right)
        || env.traits(left) != env.traits(right)
    {
        return None;
    }
    let (left, right) = match (env.resolve_kind(left), env.resolve_kind(right)) {
        (HMIRTypeKind::Staged(left, x), HMIRTypeKind::Staged(right, y)) if x == y => (*left, *right),
        (
            HMIRTypeKind::PointerTo {
                inner: left,
                kind: lhs,
            },
            HMIRTypeKind::PointerTo {
                inner: right,
                kind: rhs,
            },
        ) if lhs == rhs => (*left, *right),
        (
            HMIRTypeKind::ReferenceTo {
                inner: left,
                bitfield: lhs,
                unaligned: lhs_unaligned,
            },
            HMIRTypeKind::ReferenceTo {
                inner: right,
                bitfield: rhs,
                unaligned: rhs_unaligned,
            },
        ) if lhs == rhs && lhs_unaligned == rhs_unaligned => (*left, *right),
        (
            HMIRTypeKind::Array {
                element: left,
                length: lhs,
            },
            HMIRTypeKind::Array {
                element: right,
                length: rhs,
            },
        ) if lhs == rhs => (*left, *right),
        _ => return None,
    };
    (left != right).then_some((left, right))
}
