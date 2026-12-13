use crate::ty::Qualifier;
use std::cell::Cell;

use chl_tokens::TokenRange;
use chl_util::identifier::CHLIdent;

use crate::{
    expr::{HMIRExpr, HMIRExprID, HMIRExprKind},
    ty::HMIRExprTypeKind,
};

thread_local! {
    static NEXT_BODY: Cell<u32> = const { Cell::new(0) };
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct HMIRBodyID(u32);

// An index into one of a body's tables, stamped with the body it belongs to
macro_rules! body_id {
    ($name:ident) => {
        #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
        pub struct $name {
            body: HMIRBodyID,
            index: u32,
        }

        impl $name {
            pub const fn new(body: HMIRBodyID, index: usize) -> Self {
                Self {
                    body,
                    index: index as u32,
                }
            }

            pub const fn body(self) -> HMIRBodyID {
                self.body
            }

            pub const fn index(self) -> usize {
                self.index as usize
            }
        }
    };
}

body_id!(HMIRLocalID);
body_id!(HMIRHoleID);

#[derive(Debug, Clone)]
pub struct HMIRBodyContext {
    id: HMIRBodyID,
    visible_through: Option<crate::unit::def::HMIRDeclarationPoint>,
    exprs: Vec<HMIRExpr>,
    locals: Vec<HMIRLocal>,
    holes: Vec<HMIRHole>,
}

#[derive(Debug, Clone)]
pub struct HMIRLocal {
    name: Option<CHLIdent>,
    ty: HMIRExprID,
    span: TokenRange,

    comptime: bool,
}

#[derive(Debug, Clone)]
pub struct HMIRHole {
    span: TokenRange,
}

impl HMIRLocal {
    pub fn new(name: Option<CHLIdent>, ty: HMIRExprID, span: TokenRange, comptime: bool) -> Self {
        Self {
            name,
            ty,
            span,
            comptime,
        }
    }

    pub fn name(&self) -> Option<&CHLIdent> {
        self.name.as_ref()
    }

    pub fn ty(&self) -> HMIRExprID {
        self.ty
    }

    pub fn span(&self) -> &TokenRange {
        &self.span
    }

    pub fn comptime(&self) -> bool {
        self.comptime
    }
}

impl HMIRHole {
    pub fn new(span: TokenRange) -> Self {
        Self { span }
    }

    pub fn span(&self) -> &TokenRange {
        &self.span
    }
}

impl Default for HMIRBodyContext {
    fn default() -> Self {
        Self::new()
    }
}

impl HMIRBodyContext {
    pub fn new() -> Self {
        let id = NEXT_BODY.get();
        NEXT_BODY.replace(id + 1);
        
        Self {
            id: HMIRBodyID(id),
            visible_through: None,
            exprs: Vec::new(),
            locals: Vec::new(),
            holes: Vec::new(),
        }
    }

    pub fn at(mut self, point: Option<crate::unit::def::HMIRDeclarationPoint>) -> Self {
        self.visible_through = point;
        self
    }
    pub fn visible_through(&self) -> Option<crate::unit::def::HMIRDeclarationPoint> {
        self.visible_through
    }

    pub fn id(&self) -> HMIRBodyID {
        self.id
    }

    pub fn push_expr(&mut self, expr: HMIRExpr) -> HMIRExprID {
        self.exprs.push(expr);
        HMIRExprID::new(self.id, self.exprs.len() - 1)
    }

    pub fn declare_local(&mut self, local: HMIRLocal) -> HMIRLocalID {
        self.locals.push(local);
        HMIRLocalID::new(self.id, self.locals.len() - 1)
    }

    pub fn declare_hole(&mut self, hole: HMIRHole) -> HMIRHoleID {
        self.holes.push(hole);
        HMIRHoleID::new(self.id, self.holes.len() - 1)
    }

    pub fn expr(&self, id: HMIRExprID) -> &HMIRExpr {
        debug_assert_eq!(id.body(), self.id, "expression used outside of its body");
        &self.exprs[id.index()]
    }

    pub fn is_staged_type(&self, id: HMIRExprID) -> bool {
        matches!(self.expr(id).kind(), HMIRExprKind::Type(ty) if matches!(ty.kind(), HMIRExprTypeKind::Staged(..)))
    }

    pub fn is_polymorphic_type(&self, id: HMIRExprID) -> bool {
        matches!(self.expr(id).kind(), HMIRExprKind::Type(ty) if matches!(ty.kind(), HMIRExprTypeKind::Type(Qualifier::Implicit) | HMIRExprTypeKind::Staged(_, Qualifier::Implicit)))
    }

    // Whether the expression is the type 'type' itself
    pub fn is_type_kind(&self, id: HMIRExprID) -> bool {
        matches!(
            self.expr(id).kind(),
            HMIRExprKind::Type(ty) if matches!(ty.kind(), HMIRExprTypeKind::Type(_))
        )
    }

    pub fn expr_mut(&mut self, id: HMIRExprID) -> &mut HMIRExpr {
        debug_assert_eq!(id.body(), self.id, "expression used outside of its body");
        &mut self.exprs[id.index()]
    }

    pub fn local(&self, id: HMIRLocalID) -> &HMIRLocal {
        debug_assert_eq!(id.body(), self.id, "local used outside of its body");
        &self.locals[id.index()]
    }

    pub fn local_mut(&mut self, id: HMIRLocalID) -> &mut HMIRLocal {
        debug_assert_eq!(id.body(), self.id, "local used outside of its body");
        &mut self.locals[id.index()]
    }

    pub fn hole(&self, id: HMIRHoleID) -> &HMIRHole {
        debug_assert_eq!(id.body(), self.id, "hole used outside of its body");
        &self.holes[id.index()]
    }

    pub fn exprs(&self) -> impl Iterator<Item = (HMIRExprID, &HMIRExpr)> {
        self.exprs
            .iter()
            .enumerate()
            .map(|(index, expr)| (HMIRExprID::new(self.id, index), expr))
    }

    pub fn locals(&self) -> impl Iterator<Item = (HMIRLocalID, &HMIRLocal)> {
        self.locals
            .iter()
            .enumerate()
            .map(|(index, local)| (HMIRLocalID::new(self.id, index), local))
    }
}
