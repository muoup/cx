use crate::ty::Contextuality;
use chl_util::identifier::CHLIdent;

use crate::expr::HMIRExprID;

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct HMIRTypeSemantics<M = HMIRMoveSemantics> {
    pub constant: bool,
    pub volatile: bool,
    pub unsafe_move: bool,
    pub comptime: bool,
    pub contextual: Contextuality,
    pub move_semantics: M,
    pub alignment: Option<u32>,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum HMIRMoveSemantics {
    #[default]
    POD,
    Nocopy,
    Nodrop,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum HMIRDeclaredMove {
    Explicit(HMIRMoveSemantics),
    CopyTraits(HMIRExprID),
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

impl HMIRTypeSemantics {
    pub fn apply(self, specifiers: Self) -> Self {
        Self {
            constant: self.constant || specifiers.constant,
            volatile: self.volatile || specifiers.volatile,
            unsafe_move: self.unsafe_move || specifiers.unsafe_move,
            comptime: self.comptime || specifiers.comptime,
            contextual: self.contextual.max(specifiers.contextual),
            move_semantics: self.move_semantics.max(specifiers.move_semantics),
            alignment: match (self.alignment, specifiers.alignment) {
                (Some(a), Some(b)) => Some(a.max(b)),
                (a, b) => a.or(b),
            },
        }
    }
}

impl<M> HMIRTypeSemantics<M> {
    pub fn map<N, E>(
        &self,
        move_semantics: impl FnOnce(&M) -> Result<N, E>,
    ) -> Result<HMIRTypeSemantics<N>, E> {
        Ok(HMIRTypeSemantics {
            constant: self.constant,
            volatile: self.volatile,
            unsafe_move: self.unsafe_move,
            comptime: self.comptime,
            contextual: self.contextual,
            move_semantics: move_semantics(&self.move_semantics)?,
            alignment: self.alignment,
        })
    }
}

impl Default for HMIRDeclaredMove {
    fn default() -> Self {
        Self::Explicit(HMIRMoveSemantics::default())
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
