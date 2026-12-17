use chl_util::identifier::CHLIdent;

use crate::expr::{
    HMIRExprID,
    aggregate::HMIRAggregateOp,
    builtin::{HMIRBuiltinOp, HMIRMemberStep, HMIRUnaryOp},
    op::{
        HMIRControlOp, HMIRInternalOp, HMIROp, HMIROwnershipOp, HMIRStageOp, HMIRTempOp,
        HMIRTypeOp, HMIRVAOp,
    },
};

use super::body::BodyPrinter;

pub(super) enum Arg {
    Value(HMIRExprID),
    Place(HMIRExprID),
    Named(CHLIdent, HMIRExprID),
    Text(String),
}

pub(super) fn render_args(
    args: &[Arg],
    render: &mut dyn FnMut(HMIRExprID, bool) -> String,
) -> Vec<String> {
    args.iter()
        .map(|arg| match arg {
            Arg::Value(id) => render(*id, false),
            Arg::Place(id) => render(*id, true),
            Arg::Named(name, id) => format!(".{name} = {}", render(*id, false)),
            Arg::Text(text) => text.clone(),
        })
        .collect()
}

fn values(ids: &[HMIRExprID]) -> Vec<Arg> {
    ids.iter().map(|id| Arg::Value(*id)).collect()
}

fn fields(ty: HMIRExprID, fields: &[(Option<CHLIdent>, HMIRExprID)]) -> Vec<Arg> {
    let fields = fields.iter().map(|(name, value)| match name {
        Some(name) => Arg::Named(name.clone(), *value),
        None => Arg::Value(*value),
    });
    std::iter::once(Arg::Value(ty)).chain(fields).collect()
}

impl BodyPrinter<'_> {
    pub(super) fn native_parts(&self, op: &HMIROp) -> (String, Vec<Arg>) {
        match op {
            HMIROp::BuiltinOp(op) => self.builtin_parts(op),
            HMIROp::TypeOp(op) => self.type_parts(op),
            HMIROp::ControlOp(op) => control_parts(op),
            HMIROp::OwnershipOp(op) => {
                let (HMIROwnershipOp::Adopt(operand)
                | HMIROwnershipOp::Leak(operand)
                | HMIROwnershipOp::Move(operand)
                | HMIROwnershipOp::Copy(operand)) = op;
                (op.path().to_string(), values(&[*operand]))
            }
            HMIROp::AggregateOp(op) => self.aggregate_parts(op),
            HMIROp::StageOp(op) => stage_parts(op),
            HMIROp::InternalOp(op) => internal_parts(op),
            HMIROp::VAOp(op) => va_parts(op),
            HMIROp::TempOp(op) => temp_parts(op),
        }
    }

    fn builtin_parts(&self, op: &HMIRBuiltinOp) -> (String, Vec<Arg>) {
        match op {
            HMIRBuiltinOp::BinOp { op, ty, lhs, rhs } => {
                (op.path().to_string(), values(&[*ty, *lhs, *rhs]))
            }
            HMIRBuiltinOp::UnOp { op, ty, operand } => {
                let operand = match op {
                    HMIRUnaryOp::PreIncrement
                    | HMIRUnaryOp::PreDecrement
                    | HMIRUnaryOp::PostIncrement
                    | HMIRUnaryOp::PostDecrement => Arg::Place(*operand),
                    _ => Arg::Value(*operand),
                };
                (op.path().to_string(), vec![Arg::Value(*ty), operand])
            }
            HMIRBuiltinOp::Coerce {
                mode,
                value,
                target,
            } => (
                format!("{}<{}>", mode.path(), self.inline(*target)),
                values(&[*value]),
            ),
            HMIRBuiltinOp::EnumMember { value, target } => (
                format!("builtin.enum_member<{}>", self.inline(*target)),
                values(&[*value]),
            ),
            HMIRBuiltinOp::Assign { target, op, value } => {
                let head = match op {
                    Some(op) => format!("builtin.assign<{}>", op.path()),
                    None => "builtin.assign".to_string(),
                };
                (head, vec![Arg::Place(*target), Arg::Value(*value)])
            }
            HMIRBuiltinOp::AddressOf { operand, .. } => {
                ("builtin.address_of".to_string(), vec![Arg::Place(*operand)])
            }
            HMIRBuiltinOp::Dereference(operand) => {
                ("builtin.dereference".to_string(), values(&[*operand]))
            }
            HMIRBuiltinOp::SizeOf(operand) => ("builtin.size_of".to_string(), values(&[*operand])),
            HMIRBuiltinOp::AlignOf(operand) => {
                ("builtin.align_of".to_string(), values(&[*operand]))
            }
            HMIRBuiltinOp::OffsetOf { ty, member } => {
                let steps = member
                    .iter()
                    .map(|step| match step {
                        HMIRMemberStep::Field(name) => format!(".{name}"),
                        HMIRMemberStep::Index(index) => format!("[{}]", self.inline(*index)),
                    })
                    .collect::<String>();
                (
                    "builtin.offset_of".to_string(),
                    vec![Arg::Value(*ty), Arg::Text(steps)],
                )
            }
        }
    }

    fn aggregate_parts(&self, op: &HMIRAggregateOp) -> (String, Vec<Arg>) {
        let args = match op {
            HMIRAggregateOp::Member { base, name, .. } => {
                vec![Arg::Value(*base), Arg::Text(name.to_string())]
            }
            HMIRAggregateOp::Index { base, index } => values(&[*base, *index]),
            HMIRAggregateOp::Initialize { ty, fields: items } => fields(*ty, items),
            HMIRAggregateOp::Is { value, pattern } => {
                vec![Arg::Value(*value), Arg::Text(self.pattern(pattern))]
            }
            HMIRAggregateOp::Unpack { value, bindings } => {
                let bindings = bindings.iter().map(|(field, local)| {
                    Arg::Text(format!(".{field} = {}", self.local_decl(*local)))
                });
                std::iter::once(Arg::Value(*value))
                    .chain(bindings)
                    .collect()
            }
        };
        (op.path().to_string(), args)
    }

    fn type_parts(&self, op: &HMIRTypeOp) -> (String, Vec<Arg>) {
        let args = match op {
            HMIRTypeOp::Member { ty, name } => {
                vec![Arg::Value(*ty), Arg::Text(name.to_string())]
            }
            HMIRTypeOp::Aggregate { ty, pairs } => fields(*ty, pairs),
            HMIRTypeOp::AsType(ty)
            | HMIRTypeOp::PointerInner(ty)
            | HMIRTypeOp::ReferenceInner(ty)
            | HMIRTypeOp::TypeOf(ty)
            | HMIRTypeOp::Decay(ty)
            | HMIRTypeOp::Unqualify(ty)
            | HMIRTypeOp::IsInt(ty)
            | HMIRTypeOp::IsFloat(ty)
            | HMIRTypeOp::IsPointer(ty)
            | HMIRTypeOp::IsSigned(ty)
            | HMIRTypeOp::IsReference(ty)
            | HMIRTypeOp::IsConst(ty)
            | HMIRTypeOp::IsNodrop(ty)
            | HMIRTypeOp::IsNocopy(ty)
            | HMIRTypeOp::IsUnsafeMove(ty) => values(&[*ty]),
        };
        (op.path().to_string(), args)
    }
}

fn control_parts(op: &HMIRControlOp) -> (String, Vec<Arg>) {
    let args = match op {
        HMIRControlOp::Return(Some(operand))
        | HMIRControlOp::Yield(Some(operand))
        | HMIRControlOp::Defer(operand)
        | HMIRControlOp::Unsafe(operand)
        | HMIRControlOp::IndirectGoto(operand) => values(&[*operand]),
        HMIRControlOp::Goto(label) | HMIRControlOp::LabelAddress { name: label, .. } => {
            vec![Arg::Text(label.to_string())]
        }
        HMIRControlOp::Return(None)
        | HMIRControlOp::Yield(None)
        | HMIRControlOp::Break
        | HMIRControlOp::Continue
        | HMIRControlOp::Unreachable => Vec::new(),
    };
    (op.path().to_string(), args)
}

fn stage_parts(op: &HMIRStageOp) -> (String, Vec<Arg>) {
    let args = match op {
        HMIRStageOp::Quote { body, .. } => values(&[*body]),
        HMIRStageOp::Reify { signature, value } => values(&[*signature, *value]),
        HMIRStageOp::Escape(operand) => values(&[*operand]),
    };
    (op.path().to_string(), args)
}

fn internal_parts(op: &HMIRInternalOp) -> (String, Vec<Arg>) {
    let args = match op {
        HMIRInternalOp::Assert { condition, message } => {
            let mut args = vec![Arg::Value(*condition)];
            if let Some(message) = message {
                args.push(Arg::Text(format!("{message:?}")));
            }
            args
        }
        HMIRInternalOp::Assume(condition) => values(&[*condition]),
        HMIRInternalOp::Trap => Vec::new(),
    };
    (op.path().to_string(), args)
}

fn va_parts(op: &HMIRVAOp) -> (String, Vec<Arg>) {
    let args = match op {
        HMIRVAOp::Start { list, last } => values(&[*list, *last]),
        HMIRVAOp::End { list } => values(&[*list]),
        HMIRVAOp::Arg { list, ty } => values(&[*list, *ty]),
    };
    (op.path().to_string(), args)
}

fn temp_parts(op: &HMIRTempOp) -> (String, Vec<Arg>) {
    let args = match op {
        HMIRTempOp::StrConcat { lhs, rhs } => values(&[*lhs, *rhs]),
    };
    (op.path().to_string(), args)
}
