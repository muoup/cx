use chl_util::identifier::CHLIdent;

use crate::{expr::HMIRExprID, ty::PointerKind};

#[derive(Debug, Clone)]
pub enum HMIRBuiltinOp {
    BinOp {
        op: HMIRBinaryOp,
        ty: HMIRExprID,
        lhs: HMIRExprID,
        rhs: HMIRExprID,
    },
    UnOp {
        op: HMIRUnaryOp,
        ty: HMIRExprID,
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

    SizeOf(HMIRExprID),
    AlignOf(HMIRExprID),
    OffsetOf {
        ty: HMIRExprID,
        member: Vec<HMIRMemberStep>,
    },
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
    Int,
    IntToFloat,
    FloatToInt,
    Float,
    IntToPtr,
    PtrToInt,
    Bitcast,
}

#[derive(Debug, Clone)]
pub enum HMIRMemberStep {
    Field(CHLIdent),
    Index(HMIRExprID),
}

impl HMIRBinaryOp {
    pub fn path(self) -> &'static str {
        match self {
            Self::Add => "builtin.add",
            Self::Sub => "builtin.sub",
            Self::Mul => "builtin.mul",
            Self::Div => "builtin.div",
            Self::Mod => "builtin.mod",
            Self::Eq => "builtin.eq",
            Self::Neq => "builtin.neq",
            Self::Lt => "builtin.lt",
            Self::Le => "builtin.le",
            Self::Gt => "builtin.gt",
            Self::Ge => "builtin.ge",
            Self::LAnd => "builtin.l_and",
            Self::LOr => "builtin.l_or",
            Self::BAnd => "builtin.b_and",
            Self::BOr => "builtin.b_or",
            Self::BXor => "builtin.b_xor",
            Self::LShift => "builtin.l_shift",
            Self::RShift => "builtin.r_shift",
        }
    }
}

impl HMIRUnaryOp {
    pub fn path(self) -> &'static str {
        match self {
            Self::Neg => "builtin.neg",
            Self::LNot => "builtin.l_not",
            Self::BNot => "builtin.b_not",
            Self::PreIncrement => "builtin.pre_inc",
            Self::PreDecrement => "builtin.pre_dec",
            Self::PostIncrement => "builtin.post_inc",
            Self::PostDecrement => "builtin.post_dec",
        }
    }
}

impl HMIRCoerceMode {
    pub fn path(self) -> &'static str {
        match self {
            Self::CCast => "builtin.cast.c",
            Self::As => "builtin.cast.as",
            Self::Int => "builtin.cast.int",
            Self::IntToFloat => "builtin.cast.int_to_float",
            Self::FloatToInt => "builtin.cast.float_to_int",
            Self::Float => "builtin.cast.float",
            Self::IntToPtr => "builtin.cast.int_to_ptr",
            Self::PtrToInt => "builtin.cast.ptr_to_int",
            Self::Bitcast => "builtin.cast.bitcast",
        }
    }
}
