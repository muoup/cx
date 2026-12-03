use std::slice::Iter;

use chl_hir::ast::expression::{HIRExprKind, HIRExpression};
use chl_hmir::expr::{
    HMIRExprID, HMIRExprKind,
    literal::HMIRLiteral,
    op::{HMIROp, HMIROwnershipOp::{Adopt, Copy, Leak}, HMIRTypeOp},
};
use chl_intrinsics::{Intrinsic, IntrinsicSource};
use chl_log::{
    CHLResult,
    catalogue::{parse, typecheck},
    error::CHLError,
};
use chl_tokens::TokenRange;
use chl_util::identifier::CHLIdent;

use crate::{body::BodyLowering, expr::lower_expr, log::log_hir_error};

pub(crate) fn lower_intrinsic<'a>(
    context: &mut BodyLowering<'a>,
    path: &CHLIdent,
    args: &'a [HIRExpression],
    span: &TokenRange,
) -> CHLResult<HMIRExprID> {
    let subject = format!("intrinsic '@{path}'");
    let mut source = Arguments {
        context,
        args: args.iter(),
        subject: &subject,
        demanded: 0,
        span,
    };
    let kind = match path.as_str() {
        "adopt" => Some(HMIRExprKind::Op(HMIROp::OwnershipOp(Adopt(source.value()?)))),
        "copy" => Some(HMIRExprKind::Op(HMIROp::OwnershipOp(Copy(source.value()?)))),
        "leak" => Some(HMIRExprKind::Op(HMIROp::OwnershipOp(Leak(source.value()?)))),
        "str.concat" => Some(HMIRExprKind::Op(HMIROp::StrConcat {
            lhs: source.value()?,
            rhs: source.value()?,
        })),
        path if path.starts_with("type.") => HMIRTypeOp::from_path(path, &mut source)?
            .map(|op| HMIRExprKind::Op(HMIROp::Type(op))),
        path => Intrinsic::from_path(path, &mut source)?.map(HMIRExprKind::Intrinsic),
    };
    let Some(kind) = kind else {
        return log_hir_error(span, &parse::UNKNOWN_NAME, ("intrinsic".into(), format!("@{path}")));
    };
    if source.demanded != args.len() {
        let count = (subject.clone(), source.demanded, args.len(), false);
        return log_hir_error(span, &typecheck::ARGUMENT_COUNT, count);
    }
    Ok(source.context.push(kind, span))
}

struct Arguments<'c, 'a> {
    context: &'c mut BodyLowering<'a>,
    args: Iter<'a, HIRExpression>,
    subject: &'c str,
    demanded: usize,
    span: &'c TokenRange,
}

impl<'a> Arguments<'_, 'a> {
    fn next(&mut self) -> Option<&'a HIRExpression> {
        self.demanded += 1;
        self.args.next()
    }

    fn lowered(&mut self) -> CHLResult<HMIRExprID> {
        match self.next() {
            Some(arg) => lower_expr(self.context, arg),
            None => Ok(self.context.push(HMIRExprKind::Literal(HMIRLiteral::Unit), self.span)),
        }
    }

    fn not_literal<T>(&self, arg: &HIRExpression, literal: &str) -> CHLResult<T> {
        let subject = format!("argument {} of {}", self.demanded, self.subject);
        log_hir_error(&arg.range, &typecheck::UNEXPECTED_KIND, (subject, literal.into()))
    }
}

impl IntrinsicSource<HMIRExprID, HMIRExprID> for Arguments<'_, '_> {
    type Error = CHLError;

    fn value(&mut self) -> CHLResult<HMIRExprID> {
        self.lowered()
    }

    fn ty(&mut self) -> CHLResult<HMIRExprID> {
        self.lowered()
    }

    fn bool(&mut self) -> CHLResult<bool> {
        match self.next() {
            Some(HIRExpression { kind: HIRExprKind::BoolLiteral(value), .. }) => Ok(*value),
            Some(arg) => self.not_literal(arg, "a bool literal"),
            None => Ok(false),
        }
    }

    fn string(&mut self) -> CHLResult<Option<String>> {
        let Some(arg) = self.args.as_slice().first() else {
            return Ok(None);
        };
        self.next();
        match &arg.kind {
            HIRExprKind::StringLiteral { val, .. } => Ok(Some(val.clone())),
            _ => self.not_literal(arg, "a string literal"),
        }
    }
}
