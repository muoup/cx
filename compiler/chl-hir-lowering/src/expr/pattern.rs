use chl_hir::ast::{
    expression::HIRExprKind,
    pattern::{HIRBindingMode, HIRPattern},
};
use chl_hmir::{
    HMIRPattern,
    expr::HMIRExprID,
    ty::{
        HMIRExprTypeKind, HMIRNominal,
        aggregate::{HMIRDeclaredTraits, HMIRTypeQualifiers},
    },
};
use chl_log::CHLResult;
use chl_tokens::TokenRange;

use crate::{body::BodyLowering, expr::lower_expr, ty::lower_type};

pub(crate) fn lower_pattern<'a>(
    context: &mut BodyLowering<'a>,
    pattern: &'a HIRPattern,
) -> CHLResult<HMIRPattern> {
    Ok(match pattern {
        HIRPattern::Wildcard => HMIRPattern::Wildcard,
        HIRPattern::Binding { name, mode, span } => {
            let ty = lower_binding_type(context, *mode, span);
            HMIRPattern::Binding(context.declare_local(Some(name), ty, span))
        }
        HIRPattern::Integer(value) => HMIRPattern::Integer(*value),
        HIRPattern::Float(value) => HMIRPattern::Float(*value),
        HIRPattern::Value(value) => HMIRPattern::Value(lower_expr(context, value)?),
        HIRPattern::Variant {
            qualifier,
            name,
            inner,
        } => {
            let sum = match qualifier.as_deref().map(|qualifier| &qualifier.kind) {
                Some(HIRExprKind::Type(ty)) => Some(lower_type(context, ty)?),
                _ => None,
            };
            let inner = match inner.as_deref() {
                Some(inner) => Some(Box::new(lower_pattern(context, inner)?)),
                None => None,
            };
            HMIRPattern::Variant {
                sum,
                name: name.clone(),
                inner,
            }
        }
    })
}

// 'auto x' takes the matched value, 'auto& x' refers to it where it is
fn lower_binding_type(
    context: &mut BodyLowering<'_>,
    mode: HIRBindingMode,
    span: &TokenRange,
) -> HMIRExprID {
    let hole = context.hole(span);
    match mode {
        HIRBindingMode::Owned => hole,
        HIRBindingMode::Reference => {
            let kind = HMIRExprTypeKind::ReferenceTo {
                inner: hole,
                bitfield: None,
                unaligned: false,
            };
            context.type_ref(kind, span)
        }
        HIRBindingMode::ConstReference => {
            let constant = HMIRTypeQualifiers {
                constant: true,
                ..Default::default()
            };
            let inner = context.expr_type(
                HMIRExprTypeKind::Nominal(HMIRNominal::Qualified(hole)),
                constant,
                HMIRDeclaredTraits::default(),
                None,
                span,
            );
            let kind = HMIRExprTypeKind::ReferenceTo {
                inner,
                bitfield: None,
                unaligned: false,
            };
            context.type_ref(kind, span)
        }
    }
}
