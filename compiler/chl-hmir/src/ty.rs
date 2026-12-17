pub mod aggregate;
pub mod context;
pub mod intrinsic;

use crate::{
    HMIRFnSignature,
    body::HMIRLocalID,
    expr::HMIRExprID,
    ty::{
        aggregate::{
            HMIRBitfield, HMIRDeclaredMove, HMIRFieldDef, HMIRMoveSemantics, HMIRTypeSemantics,
        },
        intrinsic::{HMIRFloatType, HMIRIntType},
    },
};
use chl_hir::ast::types::HIRTagKind;
pub use chl_hir::ast::types::{PointerKind, Qualifier};

#[derive(Debug, Default, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Contextuality {
    #[default]
    Independent,
    Polymorphic,
    Contextual,
}

impl From<Qualifier> for Contextuality {
    fn from(qualifier: Qualifier) -> Self {
        match qualifier {
            Qualifier::Independent => Self::Independent,
            Qualifier::Implicit => Self::Polymorphic,
            Qualifier::Contextual => Self::Contextual,
        }
    }
}

impl std::fmt::Display for Contextuality {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(match self {
            Self::Independent => "-",
            Self::Polymorphic => "",
            Self::Contextual => "+",
        })
    }
}
use chl_tokens::TokenRange;
use chl_util::dense_id;

dense_id!(HMIRTypeID, "ty");
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct NominalID(pub u64);

// An evaluated type, which refers to the types it is built from by their IDs
pub type HMIRType = HMIRGenericType<HMIRTypeID, u64, HMIRMoveSemantics, Contextuality>;
pub type HMIRTypeKind = HMIRGenericTypeKind<HMIRTypeID, u64, Contextuality>;

// A declared type, which refers to the types it is built from by the expressions that evaluate to them
pub type HMIRExprType = HMIRGenericType<HMIRExprID, HMIRExprID, HMIRDeclaredMove, Qualifier>;
pub type HMIRExprTypeKind = HMIRGenericTypeKind<HMIRExprID, HMIRExprID, Qualifier>;

#[derive(Debug, Clone)]
pub struct HMIRGenericType<T, L, M, Q> {
    debug_name: Option<String>,
    decl_span: TokenRange,

    kind: HMIRGenericTypeKind<T, L, Q>,
    semantics: HMIRTypeSemantics<M>,
}

#[derive(Debug, Clone)]
pub enum HMIRGenericTypeKind<T, L, Q> {
    // U_0
    Unreachable,
    Undefined(HMIRUndefined<T>),

    Builtin { name: String, size: usize, alignment: usize }, // A complete type of unguaranteed layout, usable w/ intrinsics
    
    Void,
    Int(HMIRIntType),
    Float(HMIRFloatType),
    PointerTo { inner: T, kind: PointerKind },
    ReferenceTo { inner: T, bitfield: Option<HMIRBitfield>, unaligned: bool },
    Str(Option<u64>), // not a const char* but a built-in 'str', indicating a zero-terminated unsized byte string
    Array { element: T, length: L },
    Function { signature: HMIRFnSignature<T>, decays: bool },
    Struct { fields: Vec<HMIRFieldDef<T>>, packed: bool },
    Union { fields: Vec<HMIRFieldDef<T>>, packed: bool },
    TaggedUnion { fields: Vec<HMIRFieldDef<T>> },
    Strong { inner: T, binding: Option<HMIRLocalID> },

    // U_0 - transparent refs
    Nominal { inner: T, strong_identifier: Option<NominalID> },
    Aligned { inner: T, alignment: L },

    // U_1
    Type(Q),
    Staged(T, Q),
    Dependent, // A signature slot whose type is fixed by an earlier comptime argument
}

// A declared type that was never defined; it is only usable through a pointer, or as an array through its element.
// A forward type without a tag stands for a type definition while it is evaluated, and never outlives it
#[derive(Debug, Clone, Copy)]
pub enum HMIRUndefined<T> {
    Forward(Option<HIRTagKind>),
    Array { element: T },
}

impl<T, L, M, Q> HMIRGenericType<T, L, M, Q> {
    pub fn new(
        kind: HMIRGenericTypeKind<T, L, Q>,
        semantics: HMIRTypeSemantics<M>,
        decl_span: TokenRange,
        debug_name: Option<String>,
    ) -> Self {
        Self {
            debug_name,
            kind,
            semantics,
            decl_span,
        }
    }

    pub fn debug_name(&self) -> Option<&str> {
        self.debug_name.as_deref()
    }

    pub fn set_debug_name(&mut self, name: String) {
        self.debug_name = Some(name);
    }

    pub fn kind(&self) -> &HMIRGenericTypeKind<T, L, Q> {
        &self.kind
    }

    pub fn semantics(&self) -> &HMIRTypeSemantics<M> {
        &self.semantics
    }

    pub fn decl_span(&self) -> &TokenRange {
        &self.decl_span
    }

    pub fn pointer_inner(&self) -> Option<&T> {
        match &self.kind {
            HMIRGenericTypeKind::PointerTo { inner, .. } => Some(inner),
            _ => None,
        }
    }

    pub fn reference_inner(&self) -> Option<&T> {
        match &self.kind {
            HMIRGenericTypeKind::ReferenceTo { inner, .. } => Some(inner),
            _ => None,
        }
    }

    pub fn array_inner(&self) -> Option<&T> {
        match &self.kind {
            HMIRGenericTypeKind::Array { element, .. }
            | HMIRGenericTypeKind::Undefined(HMIRUndefined::Array { element }) => Some(element),
            _ => None,
        }
    }

    // 'state' is handed to whichever of them is mapping, as they usually need the same context
    pub fn map<S, U, K, N, R, E>(
        &self,
        state: &mut S,
        ty: impl Fn(&mut S, &T) -> Result<U, E>,
        length: impl Fn(&mut S, &L) -> Result<K, E>,
        move_semantics: impl FnOnce(&mut S, &M) -> Result<N, E>,
    ) -> Result<HMIRGenericType<U, K, N, R>, E>
    where
        Q: Copy + Into<R>,
    {
        let semantics = self
            .semantics
            .map(|declared| move_semantics(state, declared))?;

        Ok(HMIRGenericType {
            debug_name: self.debug_name.clone(),
            decl_span: self.decl_span.clone(),
            kind: self.kind.map(state, ty, length)?,
            semantics,
        })
    }
}

impl<T, L, Q> HMIRGenericTypeKind<T, L, Q> {
    pub fn map<S, U, M, R, E>(
        &self,
        state: &mut S,
        ty: impl Fn(&mut S, &T) -> Result<U, E>,
        length: impl Fn(&mut S, &L) -> Result<M, E>,
    ) -> Result<HMIRGenericTypeKind<U, M, R>, E>
    where
        Q: Copy + Into<R>,
    {
        let fields = |state: &mut S, fields: &[HMIRFieldDef<T>]| {
            fields
                .iter()
                .map(|field| field.map(|field| ty(state, field)))
                .collect::<Result<Vec<_>, E>>()
        };

        Ok(match self {
            Self::Void => HMIRGenericTypeKind::Void,
            Self::Unreachable => HMIRGenericTypeKind::Unreachable,
            Self::Type(mode) => HMIRGenericTypeKind::Type((*mode).into()),
            Self::Dependent => HMIRGenericTypeKind::Dependent,
            Self::Str(length) => HMIRGenericTypeKind::Str(*length),
            Self::Int(int) => HMIRGenericTypeKind::Int(*int),
            Self::Float(float) => HMIRGenericTypeKind::Float(*float),
            Self::Builtin { name, size, alignment } => HMIRGenericTypeKind::Builtin {
                name: name.clone(),
                size: *size,
                alignment: *alignment,
            },
            Self::Undefined(HMIRUndefined::Forward(tag)) => HMIRGenericTypeKind::Undefined(HMIRUndefined::Forward(*tag)),
            Self::Undefined(HMIRUndefined::Array { element }) => {
                HMIRGenericTypeKind::Undefined(HMIRUndefined::Array { element: ty(state, element)? })
            }

            Self::PointerTo { inner, kind } => HMIRGenericTypeKind::PointerTo {
                inner: ty(state, inner)?,
                kind: *kind,
            },
            Self::ReferenceTo { inner, bitfield, unaligned } => HMIRGenericTypeKind::ReferenceTo {
                inner: ty(state, inner)?,
                bitfield: *bitfield,
                unaligned: *unaligned,
            },
            Self::Nominal { inner, strong_identifier } => HMIRGenericTypeKind::Nominal {
                inner: ty(state, inner)?,
                strong_identifier: *strong_identifier,
            },
            Self::Strong { inner, binding } => HMIRGenericTypeKind::Strong {
                inner: ty(state, inner)?,
                binding: *binding,
            },
            Self::Aligned { inner, alignment } => HMIRGenericTypeKind::Aligned {
                inner: ty(state, inner)?,
                alignment: length(state, alignment)?,
            },
            Self::Array {
                element,
                length: declared,
            } => HMIRGenericTypeKind::Array {
                element: ty(state, element)?,
                length: length(state, declared)?,
            },
            Self::Function { signature, decays } => HMIRGenericTypeKind::Function {
                signature: signature.map(|param| ty(state, param))?,
                decays: *decays,
            },
            Self::Staged(inner, mode) => {
                HMIRGenericTypeKind::Staged(ty(state, inner)?, (*mode).into())
            }

            Self::Struct { fields: declared, packed } => HMIRGenericTypeKind::Struct {
                fields: fields(state, declared)?,
                packed: *packed,
            },
            Self::Union { fields: declared, packed } => HMIRGenericTypeKind::Union {
                fields: fields(state, declared)?,
                packed: *packed,
            },
            Self::TaggedUnion { fields: declared } => HMIRGenericTypeKind::TaggedUnion {
                fields: fields(state, declared)?,
            },
        })
    }
}
