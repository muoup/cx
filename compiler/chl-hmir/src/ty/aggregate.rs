use crate::ty::Contextuality;
use chl_util::identifier::CHLIdent;

use crate::expr::HMIRExprID;

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct HMIRTypeQualifiers {
    pub constant: bool,
    pub volatile: bool,
    pub restrict: bool,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct HMIRTypeTraits {
    pub move_semantics: HMIRMoveSemantics,
    pub unsafe_move: bool,
    pub comptime: bool,
    pub contextual: Contextuality,
}

#[derive(Debug, Clone, Default, PartialEq, Eq, Hash)]
pub struct HMIRDeclaredTraits {
    pub explicit: HMIRTypeTraits,
    pub copy_from: Vec<HMIRExprID>,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum HMIRMoveSemantics {
    #[default]
    POD,
    Nocopy,
    Nodrop,
}

#[derive(Debug, Clone)]
pub struct HMIRFieldDef<T> {
    name: Option<CHLIdent>,
    ty: T,
    bit_width: Option<usize>,
    has_payload: bool,
}

// Where a bitfield sits within the storage unit its reference addresses, in bits
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct HMIRBitfield {
    pub offset: usize,
    pub width: usize,
}

impl HMIRMoveSemantics {
    pub fn is_nocopy(&self) -> bool {
        matches!(self, HMIRMoveSemantics::Nocopy | HMIRMoveSemantics::Nodrop)
    }

    pub fn is_nodrop(&self) -> bool {
        matches!(self, HMIRMoveSemantics::Nodrop)
    }
}

impl HMIRTypeQualifiers {
    pub fn apply(self, other: Self) -> Self {
        Self {
            constant: self.constant || other.constant,
            volatile: self.volatile || other.volatile,
            restrict: self.restrict || other.restrict,
        }
    }

    pub fn is_empty(self) -> bool {
        self == Self::default()
    }
}

impl HMIRTypeTraits {
    pub fn apply(self, other: Self) -> Self {
        Self {
            move_semantics: self.move_semantics.max(other.move_semantics),
            unsafe_move: self.unsafe_move || other.unsafe_move,
            comptime: self.comptime || other.comptime,
            contextual: self.contextual.max(other.contextual),
        }
    }

    pub fn is_empty(self) -> bool {
        self == Self::default()
    }
}

impl HMIRDeclaredTraits {
    pub fn is_empty(&self) -> bool {
        self.explicit.is_empty() && self.copy_from.is_empty()
    }
}

impl<T> HMIRFieldDef<T> {
    pub fn new(name: Option<CHLIdent>, ty: T, bit_width: Option<usize>) -> Self {
        Self {
            name,
            ty,
            bit_width,
            has_payload: true,
        }
    }

    pub fn name(&self) -> Option<&CHLIdent> {
        self.name.as_ref()
    }

    pub fn payloadless(name: CHLIdent, void: T) -> Self {
        Self {
            name: Some(name),
            ty: void,
            bit_width: None,
            has_payload: false,
        }
    }

    pub fn has_payload(&self) -> bool {
        self.has_payload
    }

    pub fn ty(&self) -> &T {
        &self.ty
    }

    pub fn bit_width(&self) -> Option<usize> {
        self.bit_width
    }

    pub fn map<U, E>(&self, ty: impl FnOnce(&T) -> Result<U, E>) -> Result<HMIRFieldDef<U>, E> {
        Ok(HMIRFieldDef {
            name: self.name.clone(),
            ty: ty(&self.ty)?,
            bit_width: self.bit_width,
            has_payload: self.has_payload,
        })
    }
}
