use chl_intrinsics::IntrinsicSource;
use chl_util::identifier::CHLIdent;

use crate::{
    expr::{HMIRExprID, aggregate::HMIRAggregateOp},
    ty::PointerKind,
    unit::def::HMIRDefID,
};

#[derive(Debug, Clone)]
pub enum HMIROp {
    BinOp {
        op: HMIRBinaryOp,
        lhs: HMIRExprID,
        rhs: HMIRExprID,
    },
    UnOp {
        op: HMIRUnaryOp,
        operand: HMIRExprID,
    },
    Coerce {
        mode: HMIRCoerceMode,
        value: HMIRExprID,
        target: HMIRExprID,
    },
    EnumMember {
        value: HMIRExprID,
        target: HMIRExprID,
    },
    Assign {
        target: HMIRExprID,
        op: Option<HMIRBinaryOp>,
        value: HMIRExprID,
    },
    AddressOf {
        operand: HMIRExprID,
        kind: PointerKind,
    },
    Dereference(HMIRExprID),
    StrConcat {
        lhs: HMIRExprID,
        rhs: HMIRExprID,
    },

    TypeOp(HMIRTypeOp),
    ControlOp(HMIRControlOp),
    OwnershipOp(HMIROwnershipOp),
    AggregateOp(HMIRAggregateOp),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum HMIRBinaryOp {
    Add,
    Sub,
    Mul,
    Div,
    Mod,

    Eq,
    Neq,
    Lt,
    Le,
    Gt,
    Ge,

    LAnd,
    LOr,
    BAnd,
    BOr,
    BXor,

    LShift,
    RShift,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum HMIRUnaryOp {
    Neg,
    LNot,
    BNot,
    PreIncrement,
    PreDecrement,
    PostIncrement,
    PostDecrement,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum HMIRCoerceMode {
    CCast,
    As,
}

#[derive(Debug, Clone)]
pub enum HMIRControlOp {
    Return(Option<HMIRExprID>),
    Yield(Option<HMIRExprID>),
    Break,
    Continue,
    Goto(CHLIdent),
    // Jumps to the label whose address the operand holds
    IndirectGoto(HMIRExprID),
    // 'function' owns the label; a function-level static takes the address outside of its body
    LabelAddress {
        function: Option<HMIRDefID>,
        name: CHLIdent,
    },

    Defer(HMIRExprID),
    Unsafe(HMIRExprID),
    Escape(HMIRExprID),
    Unreachable,
}

#[derive(Debug, Clone)]
pub enum HMIROwnershipOp {
    Adopt(HMIRExprID),
    Leak(HMIRExprID),
    Move(HMIRExprID),
    Copy(HMIRExprID),
}

#[derive(Debug, Clone)]
pub enum HMIRTypeOp {
    AsType(HMIRExprID),
    PointerInner(HMIRExprID),
    ReferenceInner(HMIRExprID),
    Member {
        ty: HMIRExprID,
        name: CHLIdent,
    },
    TypeOf(HMIRExprID),
    Decay(HMIRExprID),
    Unqualify(HMIRExprID),
    Aggregate {
        ty: HMIRExprID,
        pairs: Vec<(Option<CHLIdent>, HMIRExprID)>,
    },

    SizeOf(HMIRExprID),
    AlignOf(HMIRExprID),
    // The offset in bytes of the subobject of 'ty' that 'member' leads to
    OffsetOf {
        ty: HMIRExprID,
        member: Vec<HMIRMemberStep>,
    },
    IsInt(HMIRExprID),
    IsFloat(HMIRExprID),
    IsPointer(HMIRExprID),
    IsSigned(HMIRExprID),
    IsReference(HMIRExprID),
    IsConst(HMIRExprID),
    IsNodrop(HMIRExprID),
    IsNocopy(HMIRExprID),
    IsUnsafeMove(HMIRExprID),
    Equal(HMIRExprID, HMIRExprID),
}

#[derive(Debug, Clone)]
pub enum HMIRMemberStep {
    Field(CHLIdent),
    Index(HMIRExprID),
}

impl HMIRBinaryOp {
    pub fn path(self) -> &'static str {
        match self {
            Self::Add => "op.add",
            Self::Sub => "op.sub",
            Self::Mul => "op.mul",
            Self::Div => "op.div",
            Self::Mod => "op.mod",
            Self::Eq => "op.eq",
            Self::Neq => "op.neq",
            Self::Lt => "op.lt",
            Self::Le => "op.le",
            Self::Gt => "op.gt",
            Self::Ge => "op.ge",
            Self::LAnd => "op.l_and",
            Self::LOr => "op.l_or",
            Self::BAnd => "op.b_and",
            Self::BOr => "op.b_or",
            Self::BXor => "op.b_xor",
            Self::LShift => "op.l_shift",
            Self::RShift => "op.r_shift",
        }
    }
}

impl HMIRUnaryOp {
    pub fn path(self) -> &'static str {
        match self {
            Self::Neg => "op.neg",
            Self::LNot => "op.l_not",
            Self::BNot => "op.b_not",
            Self::PreIncrement => "op.pre_inc",
            Self::PreDecrement => "op.pre_dec",
            Self::PostIncrement => "op.post_inc",
            Self::PostDecrement => "op.post_dec",
        }
    }
}

impl HMIRCoerceMode {
    pub fn path(self) -> &'static str {
        match self {
            Self::CCast => "op.c_cast",
            Self::As => "op.as",
        }
    }
}

impl HMIRControlOp {
    pub fn path(&self) -> &'static str {
        match self {
            Self::Return(_) => "return",
            Self::Yield(_) => "yield",
            Self::Break => "break",
            Self::Continue => "continue",
            Self::Goto(_) => "goto",
            Self::IndirectGoto(_) => "goto *",
            Self::LabelAddress { .. } => "label_address",
            Self::Defer(_) => "defer",
            Self::Unsafe(_) => "unsafe",
            Self::Escape(_) => "escape",
            Self::Unreachable => "unreachable",
        }
    }
}

impl HMIROwnershipOp {
    pub fn path(&self) -> &'static str {
        match self {
            Self::Adopt(_) => "ownership.adopt",
            Self::Leak(_) => "ownership.leak",
            Self::Move(_) => "ownership.move",
            Self::Copy(_) => "ownership.copy",
        }
    }
}

impl HMIRTypeOp {
    pub fn path(&self) -> &'static str {
        match self {
            Self::AsType(_) => "type",
            Self::PointerInner(_) => "type.pointer_inner",
            Self::ReferenceInner(_) => "type.reference_inner",
            Self::Member { .. } => "type.member",
            Self::TypeOf(_) => "type.type_of",
            Self::Decay(_) => "type.decay",
            Self::Unqualify(_) => "type.unqualify",
            Self::Aggregate { .. } => "type.aggregate",
            Self::SizeOf(_) => "type.c_sizeof",
            Self::AlignOf(_) => "type.align_of",
            Self::OffsetOf { .. } => "type.offset_of",
            Self::IsInt(_) => "type.is_int",
            Self::IsFloat(_) => "type.is_float",
            Self::IsPointer(_) => "type.is_pointer",
            Self::IsSigned(_) => "type.is_signed",
            Self::IsReference(_) => "type.is_reference",
            Self::IsConst(_) => "type.is_const",
            Self::IsNodrop(_) => "type.is_nodrop",
            Self::IsNocopy(_) => "type.is_nocopy",
            Self::IsUnsafeMove(_) => "type.is_unsafe_move",
            Self::Equal(..) => "type.equal",
        }
    }

    pub fn from_path<S: IntrinsicSource<HMIRExprID, HMIRExprID>>(
        path: &str,
        source: &mut S,
    ) -> Result<Option<Self>, S::Error> {
        Ok(Some(match path {
            "type.pointer_inner" => Self::PointerInner(source.ty()?),
            "type.reference_inner" => Self::ReferenceInner(source.ty()?),
            "type.type_of" => Self::TypeOf(source.value()?),
            "type.decay" => Self::Decay(source.ty()?),
            "type.unqualify" => Self::Unqualify(source.ty()?),
            "type.c_sizeof" => Self::SizeOf(source.ty()?),
            "type.align_of" => Self::AlignOf(source.ty()?),
            "type.is_int" => Self::IsInt(source.ty()?),
            "type.is_float" => Self::IsFloat(source.ty()?),
            "type.is_pointer" => Self::IsPointer(source.ty()?),
            "type.is_signed" => Self::IsSigned(source.ty()?),
            "type.is_reference" => Self::IsReference(source.ty()?),
            "type.is_const" => Self::IsConst(source.ty()?),
            "type.is_nodrop" => Self::IsNodrop(source.ty()?),
            "type.is_nocopy" => Self::IsNocopy(source.ty()?),
            "type.is_unsafe_move" => Self::IsUnsafeMove(source.ty()?),
            "type.equal" => Self::Equal(source.ty()?, source.ty()?),
            _ => return Ok(None),
        }))
    }
}

impl Into<HMIROp> for HMIRAggregateOp {
    fn into(self) -> HMIROp {
        HMIROp::AggregateOp(self)
    }
}

impl Into<HMIROp> for HMIRControlOp {
    fn into(self) -> HMIROp {
        HMIROp::ControlOp(self)
    }
}

impl Into<HMIROp> for HMIRTypeOp {
    fn into(self) -> HMIROp {
        HMIROp::TypeOp(self)
    }
}

impl Into<HMIROp> for HMIROwnershipOp {
    fn into(self) -> HMIROp {
        HMIROp::OwnershipOp(self)
    }
}