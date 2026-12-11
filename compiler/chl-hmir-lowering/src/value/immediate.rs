use std::{
    hash::{Hash, Hasher},
    rc::Rc,
};

use chl_hmir::ty::HMIRTypeID;
use chl_util::unsafe_float::FloatWrapper;

use crate::{env::HMIREnvironment, eval::types};
use crate::value::{
    HMIRApplication, HMIRValue, HMIRValueKind, ValueOrigin,
    address::{Addressable, HMIRAddress},
    staged::QuoteRef,
};

#[derive(Debug, Clone)]
pub struct HMIRImmediate {
    ty: HMIRTypeID,
    value: HMIRImmValue,
    origin: Option<Rc<ValueOrigin>>,
}

impl PartialEq for HMIRImmediate {
    fn eq(&self, other: &Self) -> bool {
        self.ty == other.ty && self.value == other.value
    }
}

impl Eq for HMIRImmediate {}

impl Hash for HMIRImmediate {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.ty.hash(state);
        self.value.hash(state);
    }
}

impl HMIRImmediate {
    pub fn new(ty: HMIRTypeID, value: HMIRImmValue) -> Self {
        Self {
            ty,
            value,
            origin: None,
        }
    }

    pub fn ty(&self) -> HMIRTypeID {
        self.ty
    }

    pub fn value(&self) -> &HMIRImmValue {
        &self.value
    }

    pub fn into_value(self) -> HMIRImmValue {
        self.value
    }

    pub fn origin(&self) -> Option<&Rc<ValueOrigin>> {
        self.origin.as_ref()
    }

    pub(crate) fn is_application(&self) -> bool {
        matches!(self.value, HMIRImmValue::Application(_))
    }
}

impl From<HMIRImmediate> for HMIRValue {
    fn from(immediate: HMIRImmediate) -> Self {
        HMIRValue::new(immediate.ty, immediate.value).with_origin(immediate.origin)
    }
}

impl HMIRImmediate {
    pub(crate) fn independent(env: &HMIREnvironment, value: HMIRValue) -> Result<Self, HMIRValue> {
        let ty = value.ty();
        if types::contextual(env, ty) {
            return Err(value);
        }
        let origin = value.origin().cloned();
        match value.take_kind() {
            HMIRValueKind::Immediate(immediate) => Ok(Self {
                ty,
                value: immediate,
                origin,
            }),
            kind => Err(HMIRValue::new(ty, kind).with_origin(origin)),
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum HMIRImmValue {
    Unit,

    Address(HMIRAddress<Addressable>),
    Application(HMIRApplication<HMIRImmediate>),

    Int(i128),
    Float(FloatWrapper),
    Aggregate {
        fields: Vec<HMIRImmValue>,
    },
    /// A union holding one of its members, tagged or not; the layout of its type is constructed where it is stored
    Union {
        variant: usize,
        payload: Box<HMIRImmValue>,
    },

    Quote(QuoteRef<HMIRImmediate>),
    /// The function constructing a variant of a tagged union. It is generated only where it is lowered as a
    /// runtime operand; a comptime call constructs the variant in place
    Constructor {
        ty: HMIRTypeID,
        variant: usize,
    },
    Reify {
        ty: HMIRTypeID,
        body: ReifyBody,
    },

    Type(HMIRTypeID),

    // REVIEW: Do we need this?
    /// A value of a comptime-only type whose contents are unknown, standing in where nothing is evaluated
    Opaque,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum ReifyBody {
    Code(Box<HMIRImmediate>),
    Closure(QuoteRef<HMIRImmediate>),
}
