use rustc_hash::{FxHashMap, FxHashSet};

use chl_hmir::{
    HMIRAggregateOp, HMIRBodyContext, HMIRBuiltinOp, HMIRControlOp, HMIRInternalOp, HMIRMemberStep,
    HMIROp, HMIROwnershipOp, HMIRPattern, HMIRStageOp, HMIRTempOp, HMIRTypeOp, HMIRVAOp,
    body::HMIRLocalID,
    expr::{HMIRExprID, HMIRExprKind},
};
use chl_log::CHLResult;

use crate::{
    env::function::{FnContext, LocalLoweringContext, scope::Bindings},
    eval::{binding, coerce, comptime},
};

pub(super) fn collect(
    context: &mut LocalLoweringContext,
    body: &HMIRBodyContext,
    params: &[HMIRLocalID],
    root: HMIRExprID,
) -> CHLResult<Bindings> {
    let mut walk = Locals {
        body,
        seen: FxHashSet::default(),
        references: FxHashMap::default(),
        bound: FxHashSet::default(),
    };
    for local in params {
        walk.bind(*local);
    }
    walk.visit(root);
    let mut captures = Bindings::default();
    for (local, use_site) in walk
        .references
        .iter()
        .filter(|(local, _)| !walk.bound.contains(local))
    {
        let span = body.expr(*use_site).span();
        let value = match (context.get_local(local).cloned(), context.context()) {
            (Some(value), FnContext::Runtime(_)) => Ok(value),
            (Some(value), FnContext::Comptime(_)) => {
                let value = coerce::promotion::std_rvalue(context, value, span)?;
                Ok(comptime::converge(context, value, span)?)
            }
            (None, FnContext::Comptime(comptime)) => Ok(comptime
                .runtime_captures
                .get(local)
                .cloned()
                .expect("Could not find local")),
            (None, FnContext::Runtime(_)) => {
                Err(
                    binding::unavailable(context, *local, span, "this captured binding".into())
                        .with_note("binding declared here", Some(body.local(*local).span())),
                )
            }
        }?;

        captures.insert(*local, value);
    }
    Ok(captures)
}

pub(crate) fn references(body: &HMIRBodyContext, root: HMIRExprID) -> FxHashSet<HMIRLocalID> {
    let mut walk = Locals {
        body,
        seen: FxHashSet::default(),
        references: FxHashMap::default(),
        bound: FxHashSet::default(),
    };
    walk.visit(root);
    walk.references.into_keys().collect()
}

struct Locals<'a> {
    body: &'a HMIRBodyContext,
    seen: FxHashSet<HMIRExprID>,
    references: FxHashMap<HMIRLocalID, HMIRExprID>,
    bound: FxHashSet<HMIRLocalID>,
}

impl Locals<'_> {
    fn bind(&mut self, local: HMIRLocalID) {
        self.bound.insert(local);
        self.visit(self.body.local(local).ty());
    }

    fn pattern(&mut self, pattern: &HMIRPattern) {
        match pattern {
            HMIRPattern::Binding(local) => self.bind(*local),
            HMIRPattern::Value(value) => self.visit(*value),
            HMIRPattern::Variant { sum, inner, .. } => {
                if let Some(sum) = sum {
                    self.visit(*sum);
                }
                if let Some(inner) = inner {
                    self.pattern(inner);
                }
            }
            _ => {}
        }
    }

    fn visit(&mut self, expr: HMIRExprID) {
        if !self.seen.insert(expr) {
            return;
        }
        let mut children = Vec::new();
        match self.body.expr(expr).kind() {
            HMIRExprKind::Local(local) => {
                self.references.entry(*local).or_insert(expr);
            }
            HMIRExprKind::Type(ty) => {
                let _: Result<chl_hmir::ty::HMIRExprType, ()> = ty.map(
                    &mut children,
                    |children, id| {
                        children.push(*id);
                        Ok(*id)
                    },
                    |children, id| {
                        children.push(*id);
                        Ok(*id)
                    },
                    |children, declared| {
                        children.extend(declared.copy_from.iter().copied());
                        Ok(declared.clone())
                    },
                );
            }
            HMIRExprKind::BindType { local, ty } => {
                self.bind(*local);
                children.push(*ty);
            }
            HMIRExprKind::ScopeAccess { base, .. }
            | HMIRExprKind::Comptime(base)
            | HMIRExprKind::Piped(base) => children.push(*base),
            HMIRExprKind::Let { local, initializer } => {
                self.bind(*local);
                children.extend(initializer);
            }
            HMIRExprKind::Assign { target, value, .. } => {
                children.extend([*target, *value]);
            }
            HMIRExprKind::Call {
                callee,
                args,
                named,
            } => {
                children.push(*callee);
                children.extend(args);
                children.extend(named.iter().map(|(_, value)| *value));
            }
            HMIRExprKind::Block { statements, .. } => children.extend(statements),
            HMIRExprKind::If {
                condition,
                then_branch,
                else_branch,
            } => {
                children.extend([*condition, *then_branch]);
                children.extend(else_branch);
            }
            HMIRExprKind::While {
                condition, body, ..
            } => children.extend([*condition, *body]),
            HMIRExprKind::For {
                init,
                condition,
                increment,
                body,
            } => children.extend([*init, *condition, *increment, *body]),
            HMIRExprKind::Switch { condition, body } => children.extend([*condition, *body]),
            HMIRExprKind::Case { value, body } => {
                children.extend(value);
                children.push(*body);
            }
            HMIRExprKind::Label { body, .. } => children.push(*body),
            HMIRExprKind::Match {
                scrutinee,
                subject,
                arms,
            } => {
                children.push(*scrutinee);
                self.bind(*subject);
                for (pattern, arm) in arms {
                    self.pattern(pattern);
                    children.push(*arm);
                }
            }
            HMIRExprKind::Op(op) => match op {
                HMIROp::BuiltinOp(op) => match op {
                    HMIRBuiltinOp::BinOp { ty, lhs, rhs, .. } => {
                        children.extend([*ty, *lhs, *rhs]);
                    }
                    HMIRBuiltinOp::UnOp { ty, operand, .. } => {
                        children.extend([*ty, *operand]);
                    }
                    HMIRBuiltinOp::LAnd { lhs, rhs } | HMIRBuiltinOp::LOr { lhs, rhs } => {
                        children.extend([*lhs, *rhs]);
                    }
                    HMIRBuiltinOp::LNot(operand) => children.push(*operand),
                    HMIRBuiltinOp::Coerce { value, target, .. }
                    | HMIRBuiltinOp::EnumMember { value, target } => {
                        children.extend([*value, *target]);
                    }
                    HMIRBuiltinOp::AddressOf { operand, .. }
                    | HMIRBuiltinOp::Dereference(operand)
                    | HMIRBuiltinOp::SizeOf(operand)
                    | HMIRBuiltinOp::AlignOf(operand) => children.push(*operand),
                    HMIRBuiltinOp::OffsetOf { ty, member } => {
                        children.push(*ty);
                        for step in member {
                            if let HMIRMemberStep::Index(index) = step {
                                children.push(*index);
                            }
                        }
                    }
                },
                HMIROp::ControlOp(control) => match control {
                    HMIRControlOp::Return(value) | HMIRControlOp::Yield(value) => {
                        children.extend(value)
                    }
                    HMIRControlOp::Unsafe(value)
                    | HMIRControlOp::Defer(value)
                    | HMIRControlOp::IndirectGoto(value) => children.push(*value),
                    _ => {}
                },
                HMIROp::OwnershipOp(
                    HMIROwnershipOp::Adopt(value)
                    | HMIROwnershipOp::Leak(value)
                    | HMIROwnershipOp::Move(value)
                    | HMIROwnershipOp::Copy(value),
                ) => children.push(*value),
                HMIROp::StageOp(stage) => match stage {
                    HMIRStageOp::Quote { params, body, .. } => {
                        for local in params {
                            self.bind(*local);
                        }
                        children.push(*body);
                    }
                    HMIRStageOp::Reify { signature, value } => {
                        children.extend([*signature, *value]);
                    }
                    HMIRStageOp::Escape(value) => children.push(*value),
                },
                HMIROp::InternalOp(internal) => match internal {
                    HMIRInternalOp::Assert { condition, .. } | HMIRInternalOp::Assume(condition) => {
                        children.push(*condition);
                    }
                    HMIRInternalOp::Trap => {}
                },
                HMIROp::VAOp(va) => match va {
                    HMIRVAOp::Start { list, last } => children.extend([*list, *last]),
                    HMIRVAOp::End { list } => children.push(*list),
                    HMIRVAOp::Arg { list, ty } => children.extend([*list, *ty]),
                },
                HMIROp::TempOp(HMIRTempOp::StrConcat { lhs, rhs }) => {
                    children.extend([*lhs, *rhs]);
                }
                HMIROp::AggregateOp(op) => match op {
                    HMIRAggregateOp::Member { base, .. } => children.push(*base),
                    HMIRAggregateOp::Index { base, index } => children.extend([*base, *index]),
                    HMIRAggregateOp::Initialize { ty, fields } => {
                        children.push(*ty);
                        children.extend(fields.iter().map(|(_, value)| value));
                    }
                    HMIRAggregateOp::Is { value, pattern } => {
                        children.push(*value);
                        self.pattern(pattern);
                    }
                    HMIRAggregateOp::Unpack { value, bindings } => {
                        children.push(*value);
                        for (_, local) in bindings {
                            self.bind(*local);
                        }
                    }
                },
                HMIROp::TypeOp(op) => match op {
                    HMIRTypeOp::Aggregate { ty, pairs } => {
                        children.push(*ty);
                        children.extend(pairs.iter().map(|(_, value)| value));
                    }
                    HMIRTypeOp::AsType(value)
                    | HMIRTypeOp::PointerInner(value)
                    | HMIRTypeOp::ReferenceInner(value)
                    | HMIRTypeOp::Member { ty: value, .. }
                    | HMIRTypeOp::TypeOf(value)
                    | HMIRTypeOp::Decay(value)
                    | HMIRTypeOp::Unqualify(value)
                    | HMIRTypeOp::IsInt(value)
                    | HMIRTypeOp::IsFloat(value)
                    | HMIRTypeOp::IsPointer(value)
                    | HMIRTypeOp::IsSigned(value)
                    | HMIRTypeOp::IsReference(value)
                    | HMIRTypeOp::IsConst(value)
                    | HMIRTypeOp::IsNodrop(value)
                    | HMIRTypeOp::IsNocopy(value)
                    | HMIRTypeOp::IsUnsafeMove(value) => children.push(*value),
                },
            },
            HMIRExprKind::Literal(_)
            | HMIRExprKind::Def(_)
            | HMIRExprKind::Name { .. }
            | HMIRExprKind::Hole(_) => {}
        }
        for child in children {
            self.visit(child);
        }
    }
}
