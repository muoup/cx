use chl_hmir::ty::HMIRTypeID;

use crate::value::HMIRValue;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum IntUnaryOp {
    Neg,
    LNot,
    BNot,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum IntBinaryOp {
    Add,
    Sub,
    UMul,
    SMul,
    UDiv,
    SDiv,
    UMod,
    SMod,

    Eq,
    Neq,
    ULt,
    SLt,
    ULe,
    SLe,
    UGt,
    SGt,
    UGe,
    SGe,

    BAnd,
    BOr,
    BXor,

    LShift,
    ARShift,
    LRShift,
}

impl IntBinaryOp {
    pub fn name(self) -> &'static str {
        match self {
            Self::Add => "int.add",
            Self::Sub => "int.sub",
            Self::UMul => "int.u_mul",
            Self::SMul => "int.s_mul",
            Self::UDiv => "int.u_div",
            Self::SDiv => "int.s_div",
            Self::UMod => "int.u_mod",
            Self::SMod => "int.s_mod",
            Self::Eq => "int.eq",
            Self::Neq => "int.neq",
            Self::ULt => "int.u_lt",
            Self::SLt => "int.s_lt",
            Self::ULe => "int.u_le",
            Self::SLe => "int.s_le",
            Self::UGt => "int.u_gt",
            Self::SGt => "int.s_gt",
            Self::UGe => "int.u_ge",
            Self::SGe => "int.s_ge",
            Self::BAnd => "int.b_and",
            Self::BOr => "int.b_or",
            Self::BXor => "int.b_xor",
            Self::LShift => "int.l_shift",
            Self::ARShift => "int.ar_shift",
            Self::LRShift => "int.lr_shift",
        }
    }
}

#[derive(Debug, Clone)]
pub enum IntOp {
    Unary {
        op: IntUnaryOp,
        value: HMIRValue,
    },
    Binary {
        op: IntBinaryOp,
        lhs: HMIRValue,
        rhs: HMIRValue,
    },
    ToFloat {
        value: HMIRValue,
        target: HMIRTypeID,
        signed: bool,
    },
    Cast {
        value: HMIRValue,
        target: HMIRTypeID,
        sign_extend: bool,
    },
    ToPtr {
        value: HMIRValue,
        sign_extend: bool,
    },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum FloatBinaryOp {
    Add,
    Sub,
    Mul,
    Div,

    Eq,
    Neq,
    Lt,
    Le,
    Gt,
    Geq,
}

impl FloatBinaryOp {
    pub fn name(self) -> &'static str {
        match self {
            Self::Add => "float.add",
            Self::Sub => "float.sub",
            Self::Mul => "float.mul",
            Self::Div => "float.div",
            Self::Eq => "float.eq",
            Self::Neq => "float.neq",
            Self::Lt => "float.lt",
            Self::Le => "float.le",
            Self::Gt => "float.gt",
            Self::Geq => "float.geq",
        }
    }
}

#[derive(Debug, Clone)]
pub enum FloatOp {
    Neg {
        value: HMIRValue,
    },
    Binary {
        op: FloatBinaryOp,
        lhs: HMIRValue,
        rhs: HMIRValue,
    },
    ToInt {
        value: HMIRValue,
        target: HMIRTypeID,
        signed: bool,
    },
    Cast {
        value: HMIRValue,
        target: HMIRTypeID,
    },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum PointerOffsetOp {
    Add,
    Sub,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum PointerCompareOp {
    Eq,
    Neq,
    Lt,
    Leq,
    Gt,
    Geq,
}

#[derive(Debug, Clone)]
pub enum PointerOp {
    ToInt {
        ptr: HMIRValue,
        target: HMIRTypeID,
    },
    Offset {
        op: PointerOffsetOp,
        ptr: HMIRValue,
        offset: HMIRValue,
    },
    Diff {
        lhs: HMIRValue,
        rhs: HMIRValue,
        element: HMIRTypeID,
    },
    Compare {
        op: PointerCompareOp,
        lhs: HMIRValue,
        rhs: HMIRValue,
    },
}

#[derive(Debug, Clone)]
pub enum AggregateOp {
    SumIndex {
        value: HMIRValue,
        sum: HMIRTypeID,
    },
    SumVariant {
        value: HMIRValue,
        variant: usize,
        sum: HMIRTypeID,
    },
    Init {
        ty: HMIRTypeID,
        fields: Vec<(usize, HMIRValue)>,
    },
    StructField {
        base: HMIRValue,
        field: usize,
        aggregate: HMIRTypeID,
    },
}

#[derive(Debug, Clone)]
pub enum InternalOp {
    Bitcast {
        value: HMIRValue,
        target: HMIRTypeID,
    },
    Assert {
        condition: HMIRValue,
        message: Option<String>,
    },
    Assume {
        condition: HMIRValue,
    },
    Trap,
}

#[derive(Debug, Clone)]
pub enum VAOp {
    Start { list: HMIRValue, last: HMIRValue },
    End { list: HMIRValue },
    Arg { list: HMIRValue, ty: HMIRTypeID },
}

impl VAOp {
    pub fn name(&self) -> &'static str {
        match self {
            Self::Start { .. } => "va.start",
            Self::End { .. } => "va.end",
            Self::Arg { .. } => "va.arg",
        }
    }
}
