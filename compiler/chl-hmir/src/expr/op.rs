use chl_hir::ast::types::DeclaredContextuality;
use chl_util::identifier::CHLIdent;

use crate::{
    body::HMIRLocalID,
    expr::{HMIRExprID, aggregate::HMIRAggregateOp, builtin::HMIRBuiltinOp},
    unit::def::HMIRDefID,
};

#[derive(Debug, Clone)]
pub enum HMIROp {
    BuiltinOp(HMIRBuiltinOp),
    TypeOp(HMIRTypeOp),
    ControlOp(HMIRControlOp),
    OwnershipOp(HMIROwnershipOp),
    AggregateOp(HMIRAggregateOp),
    StageOp(HMIRStageOp),
    InternalOp(HMIRInternalOp),
    VAOp(HMIRVAOp),
    TempOp(HMIRTempOp),
}

#[derive(Debug, Clone)]
pub enum HMIRControlOp {
    Return(Option<HMIRExprID>),
    Yield(Option<HMIRExprID>),
    Break,
    Continue,
    Goto(CHLIdent),
    IndirectGoto(HMIRExprID),
    LabelAddress {
        function: Option<HMIRDefID>,
        name: CHLIdent,
    },

    Defer(HMIRExprID),
    Unsafe(HMIRExprID),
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
pub enum HMIRStageOp {
    Quote {
        params: Vec<HMIRLocalID>,
        body: HMIRExprID,
        qualifier: Option<DeclaredContextuality>,
    },
    Reify {
        signature: HMIRExprID,
        value: HMIRExprID,
    },
    Escape(HMIRExprID),
}

#[derive(Debug, Clone)]
pub enum HMIRInternalOp {
    Assert {
        condition: HMIRExprID,
        message: Option<String>,
    },
    Assume(HMIRExprID),
    Trap,
}

#[derive(Debug, Clone)]
pub enum HMIRVAOp {
    Start { list: HMIRExprID, last: HMIRExprID },
    End { list: HMIRExprID },
    Arg { list: HMIRExprID, ty: HMIRExprID },
}

#[derive(Debug, Clone)]
pub enum HMIRTempOp {
    StrConcat { lhs: HMIRExprID, rhs: HMIRExprID },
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

    IsInt(HMIRExprID),
    IsFloat(HMIRExprID),
    IsPointer(HMIRExprID),
    IsSigned(HMIRExprID),
    IsReference(HMIRExprID),
    IsConst(HMIRExprID),
    IsNodrop(HMIRExprID),
    IsNocopy(HMIRExprID),
    IsUnsafeMove(HMIRExprID),
}

impl HMIRControlOp {
    pub fn path(&self) -> &'static str {
        match self {
            Self::Return(_) => "control.return",
            Self::Yield(_) => "control.yield",
            Self::Break => "control.break",
            Self::Continue => "control.continue",
            Self::Goto(_) => "control.goto",
            Self::IndirectGoto(_) => "control.goto_indirect",
            Self::LabelAddress { .. } => "control.label_address",
            Self::Defer(_) => "control.defer",
            Self::Unsafe(_) => "control.unsafe",
            Self::Unreachable => "control.unreachable",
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

impl HMIRStageOp {
    pub fn path(&self) -> &'static str {
        match self {
            Self::Quote { .. } => "stage.quote",
            Self::Reify { .. } => "stage.reify",
            Self::Escape(_) => "stage.escape",
        }
    }
}

impl HMIRInternalOp {
    pub fn path(&self) -> &'static str {
        match self {
            Self::Assert { .. } => "internal.assert",
            Self::Assume(_) => "internal.assume",
            Self::Trap => "internal.trap",
        }
    }
}

impl HMIRVAOp {
    pub fn path(&self) -> &'static str {
        match self {
            Self::Start { .. } => "va.start",
            Self::End { .. } => "va.end",
            Self::Arg { .. } => "va.arg",
        }
    }
}

impl HMIRTempOp {
    pub fn path(&self) -> &'static str {
        match self {
            Self::StrConcat { .. } => "temp.str_concat",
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
            Self::IsInt(_) => "type.is_int",
            Self::IsFloat(_) => "type.is_float",
            Self::IsPointer(_) => "type.is_pointer",
            Self::IsSigned(_) => "type.is_signed",
            Self::IsReference(_) => "type.is_reference",
            Self::IsConst(_) => "type.is_const",
            Self::IsNodrop(_) => "type.is_nodrop",
            Self::IsNocopy(_) => "type.is_nocopy",
            Self::IsUnsafeMove(_) => "type.is_unsafe_move",
        }
    }
}

impl From<HMIRBuiltinOp> for HMIROp {
    fn from(value: HMIRBuiltinOp) -> Self {
        HMIROp::BuiltinOp(value)
    }
}

impl From<HMIRAggregateOp> for HMIROp {
    fn from(value: HMIRAggregateOp) -> Self {
        HMIROp::AggregateOp(value)
    }
}

impl From<HMIRControlOp> for HMIROp {
    fn from(value: HMIRControlOp) -> Self {
        HMIROp::ControlOp(value)
    }
}

impl From<HMIRTypeOp> for HMIROp {
    fn from(value: HMIRTypeOp) -> Self {
        HMIROp::TypeOp(value)
    }
}

impl From<HMIROwnershipOp> for HMIROp {
    fn from(value: HMIROwnershipOp) -> Self {
        HMIROp::OwnershipOp(value)
    }
}

impl From<HMIRStageOp> for HMIROp {
    fn from(value: HMIRStageOp) -> Self {
        HMIROp::StageOp(value)
    }
}

impl From<HMIRInternalOp> for HMIROp {
    fn from(value: HMIRInternalOp) -> Self {
        HMIROp::InternalOp(value)
    }
}

impl From<HMIRVAOp> for HMIROp {
    fn from(value: HMIRVAOp) -> Self {
        HMIROp::VAOp(value)
    }
}

impl From<HMIRTempOp> for HMIROp {
    fn from(value: HMIRTempOp) -> Self {
        HMIROp::TempOp(value)
    }
}
