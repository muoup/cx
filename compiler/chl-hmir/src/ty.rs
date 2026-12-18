pub mod aggregate;
pub mod context;
pub mod intrinsic;

use crate::{
    HMIRFnSignature,
    expr::HMIRExprID,
    ty::{
        aggregate::{
            HMIRBitfield, HMIRDeclaredTraits, HMIRFieldDef, HMIRTypeQualifiers, HMIRTypeTraits,
        },
        intrinsic::{HMIRFloatType, HMIRIntType},
    },
};
use chl_hir::ast::types::HIRTagKind;
pub use chl_hir::ast::types::{DeclaredContextuality, PointerKind};

#[derive(Debug, Default, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Contextuality {
    #[default]
    Independent,
    Polymorphic,
    Contextual,
}

impl From<DeclaredContextuality> for Contextuality {
    fn from(contextuality: DeclaredContextuality) -> Self {
        match contextuality {
            DeclaredContextuality::Independent => Self::Independent,
            DeclaredContextuality::Implicit => Self::Polymorphic,
            DeclaredContextuality::Contextual => Self::Contextual,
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

pub type HMIRType = HMIRGenericType<HMIRTypeID, u64, HMIRTypeTraits, Contextuality>;
pub type HMIRTypeKind = HMIRGenericTypeKind<HMIRTypeID, u64, Contextuality>;

pub type HMIRExprType =
    HMIRGenericType<HMIRExprID, HMIRExprID, HMIRDeclaredTraits, DeclaredContextuality>;
pub type HMIRExprTypeKind = HMIRGenericTypeKind<HMIRExprID, HMIRExprID, DeclaredContextuality>;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum HMIRNominal<Ty, Scalar> {
    Qualified(Ty),
    Strong(Ty),
    Aligned { inner: Ty, alignment: Scalar },
}

impl<Ty, Scalar> HMIRNominal<Ty, Scalar> {
    pub fn inner(&self) -> &Ty {
        match self {
            Self::Qualified(inner) | Self::Strong(inner) | Self::Aligned { inner, .. } => inner,
        }
    }

    pub fn is_strong(&self) -> bool {
        matches!(self, Self::Strong(_))
    }

    pub fn map<S, U, K, E>(
        &self,
        state: &mut S,
        ty: impl FnOnce(&mut S, &Ty) -> Result<U, E>,
        scalar: impl FnOnce(&mut S, &Scalar) -> Result<K, E>,
    ) -> Result<HMIRNominal<U, K>, E> {
        Ok(match self {
            Self::Qualified(inner) => HMIRNominal::Qualified(ty(state, inner)?),
            Self::Strong(inner) => HMIRNominal::Strong(ty(state, inner)?),
            Self::Aligned { inner, alignment } => HMIRNominal::Aligned {
                inner: ty(state, inner)?,
                alignment: scalar(state, alignment)?,
            },
        })
    }
}

#[derive(Debug, Clone)]
pub struct HMIRGenericType<Ty, Scalar, Traits, Context> {
    debug_name: Option<String>,
    decl_span: TokenRange,

    kind: HMIRGenericTypeKind<Ty, Scalar, Context>,
    qualifiers: HMIRTypeQualifiers,
    traits: Traits,
}

#[derive(Debug, Clone)]
pub enum HMIRGenericTypeKind<Ty, Scalar, Context> {
    // U_0
    Unreachable,
    Undefined(HMIRUndefined<Ty>),

    Builtin { name: String, size: usize, alignment: usize },

    Void,
    Int(HMIRIntType),
    Float(HMIRFloatType),
    PointerTo { inner: Ty, kind: PointerKind },
    ReferenceTo { inner: Ty, bitfield: Option<HMIRBitfield>, unaligned: bool },
    Str(Option<u64>),
    Array { element: Ty, length: Scalar },
    Function { signature: HMIRFnSignature<Ty>, decays: bool },
    Struct { fields: Vec<HMIRFieldDef<Ty>>, packed: bool },
    Union { fields: Vec<HMIRFieldDef<Ty>>, packed: bool },
    TaggedUnion { fields: Vec<HMIRFieldDef<Ty>> },
    Nominal(HMIRNominal<Ty, Scalar>),

    // U_1
    Type(Context),
    Staged(Ty, Context),
    Dependent,
}

// A declared type that was never defined; it is only usable through a pointer, or as an array through its element.
// A forward type without a tag stands for a type definition while it is evaluated, and never outlives it
#[derive(Debug, Clone, Copy)]
pub enum HMIRUndefined<T> {
    Forward(Option<HIRTagKind>),
    Array { element: T },
}

impl<Ty, Scalar, Traits, Context> HMIRGenericType<Ty, Scalar, Traits, Context> {
    pub fn new(
        kind: HMIRGenericTypeKind<Ty, Scalar, Context>,
        qualifiers: HMIRTypeQualifiers,
        traits: Traits,
        decl_span: TokenRange,
        debug_name: Option<String>,
    ) -> Self {
        Self {
            debug_name,
            kind,
            qualifiers,
            traits,
            decl_span,
        }
    }

    pub fn debug_name(&self) -> Option<&str> {
        self.debug_name.as_deref()
    }

    pub fn set_debug_name(&mut self, name: String) {
        self.debug_name = Some(name);
    }

    pub fn kind(&self) -> &HMIRGenericTypeKind<Ty, Scalar, Context> {
        &self.kind
    }

    pub fn qualifiers(&self) -> HMIRTypeQualifiers {
        self.qualifiers
    }

    pub fn traits(&self) -> &Traits {
        &self.traits
    }

    pub fn decl_span(&self) -> &TokenRange {
        &self.decl_span
    }

    pub fn pointer_inner(&self) -> Option<&Ty> {
        match &self.kind {
            HMIRGenericTypeKind::PointerTo { inner, .. } => Some(inner),
            _ => None,
        }
    }

    pub fn reference_inner(&self) -> Option<&Ty> {
        match &self.kind {
            HMIRGenericTypeKind::ReferenceTo { inner, .. } => Some(inner),
            _ => None,
        }
    }

    pub fn array_inner(&self) -> Option<&Ty> {
        match &self.kind {
            HMIRGenericTypeKind::Array { element, .. }
            | HMIRGenericTypeKind::Undefined(HMIRUndefined::Array { element }) => Some(element),
            _ => None,
        }
    }

    pub fn map<S, U, K, N, R, E>(
        &self,
        state: &mut S,
        ty: impl Fn(&mut S, &Ty) -> Result<U, E>,
        scalar: impl Fn(&mut S, &Scalar) -> Result<K, E>,
        traits: impl FnOnce(&mut S, &Traits) -> Result<N, E>,
    ) -> Result<HMIRGenericType<U, K, N, R>, E>
    where
        Context: Copy + Into<R>,
    {
        let traits = traits(state, &self.traits)?;

        Ok(HMIRGenericType {
            debug_name: self.debug_name.clone(),
            decl_span: self.decl_span.clone(),
            kind: self.kind.map(state, ty, scalar)?,
            qualifiers: self.qualifiers,
            traits,
        })
    }
}

impl<Ty, Scalar, Context> HMIRGenericTypeKind<Ty, Scalar, Context> {
    pub fn map<S, U, M, R, E>(
        &self,
        state: &mut S,
        ty: impl Fn(&mut S, &Ty) -> Result<U, E>,
        scalar: impl Fn(&mut S, &Scalar) -> Result<M, E>,
    ) -> Result<HMIRGenericTypeKind<U, M, R>, E>
    where
        Context: Copy + Into<R>,
    {
        let fields = |state: &mut S, fields: &[HMIRFieldDef<Ty>]| {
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
            Self::Nominal(nominal) => HMIRGenericTypeKind::Nominal(nominal.map(state, ty, scalar)?),
            Self::Array {
                element,
                length: declared,
            } => HMIRGenericTypeKind::Array {
                element: ty(state, element)?,
                length: scalar(state, declared)?,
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
