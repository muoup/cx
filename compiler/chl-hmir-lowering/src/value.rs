pub mod address;
pub mod format;
pub mod immediate;
pub mod place;
pub mod staged;

use std::{
    hash::{Hash, Hasher},
    rc::Rc,
};

use chl_hmir::{HMIRDefID, ty::HMIRTypeID};
use chl_intrinsics::Intrinsic;
use chl_util::{dense_id, unsafe_float::FloatWrapper};

use crate::{
    emit::comptime,
    env::HMIREnvironment,
    eval::types,
    value::{
        address::{Addressable, HMIRAddress},
        immediate::{HMIRImmValue, HMIRImmediate},
        place::HMIRPlaceID,
        staged::QuoteRef,
    },
};

dense_id!(HMIRRegisterID, "$");

pub type HMIRValIntrinsic = Intrinsic<HMIRValue, HMIRTypeID>;

pub fn unit(_: &HMIREnvironment) -> HMIRValue {
    HMIRValue::new(HMIRTypeID::new(0), HMIRImmValue::Unit)
}

pub fn int(env: &HMIREnvironment, value: i128, ty: HMIRTypeID) -> HMIRValue {
    let value = comptime::int::normalize(value, types::int_type(env, ty));
    HMIRValue::new(ty, HMIRImmValue::Int(value))
}

pub fn float(env: &HMIREnvironment, value: f64, ty: HMIRTypeID) -> HMIRValue {
    let value = comptime::float::round(value, types::float_type(env, ty).width());
    HMIRValue::new(ty, HMIRImmValue::Float(FloatWrapper::from(value)))
}

pub fn string(ty: HMIRTypeID, value: String) -> HMIRValue {
    let address = HMIRAddress::new(Addressable::Literal(value), 0);
    HMIRValue::new(ty, HMIRImmValue::Address(address))
}

pub fn as_type(value: &HMIRValue) -> Option<HMIRTypeID> {
    match value.kind() {
        HMIRValueKind::Immediate(HMIRImmValue::Type(ty)) => Some(*ty),
        _ => None,
    }
}

pub fn as_int(value: &HMIRValue) -> Option<i128> {
    match value.kind() {
        HMIRValueKind::Immediate(HMIRImmValue::Int(int)) => Some(*int),
        _ => None,
    }
}

pub fn describe(env: &HMIREnvironment, value: &HMIRValue) -> Option<String> {
    match value.kind() {
        HMIRValueKind::Immediate(HMIRImmValue::Type(ty)) => Some(types::name(env, *ty)),
        HMIRValueKind::Immediate(HMIRImmValue::Int(int)) => Some(int.to_string()),
        _ => None,
    }
}

fn as_addressable(value: &HMIRValue) -> Option<&Addressable> {
    match value.kind() {
        HMIRValueKind::Immediate(HMIRImmValue::Address(address)) if address.offset() == 0 => {
            Some(address.base())
        }
        _ => None,
    }
}

pub fn as_string(value: &HMIRValue) -> Option<&str> {
    match as_addressable(value)? {
        Addressable::Literal(text) => Some(text),
        _ => None,
    }
}

pub fn as_function(value: &HMIRValue) -> Option<HMIRDefID> {
    match as_addressable(value)? {
        Addressable::Def(function) => Some(*function),
        _ => None,
    }
}

pub fn as_place(value: &HMIRValue) -> Option<HMIRPlaceID> {
    match value.kind() {
        HMIRValueKind::Reference(reference) if reference.offset() == 0 => Some(*reference.base()),
        _ => None,
    }
}

pub fn application(
    env: &HMIREnvironment,
    ty: HMIRTypeID,
    application: HMIRApplication<HMIRValue>,
) -> HMIRValue {
    let kind = match application
        .clone()
        .try_map(|value| HMIRImmediate::independent(env, value))
    {
        Ok(immediate) => HMIRValueKind::Immediate(HMIRImmValue::Application(immediate)),
        Err(_) => HMIRValueKind::Application(application),
    };
    HMIRValue::new(ty, kind)
}

pub fn into_application(value: HMIRValue) -> Result<HMIRApplication<HMIRValue>, HMIRValue> {
    let ty = value.ty();
    let origin = value.origin().cloned();
    match value.take_kind() {
        HMIRValueKind::Application(application) => Ok(application),
        HMIRValueKind::Immediate(HMIRImmValue::Application(application)) => {
            let args = application
                .args
                .into_iter()
                .map(|arg| arg.map(Into::into))
                .collect();
            Ok(HMIRApplication {
                callee: Box::new((*application.callee).into()),
                args,
            })
        }
        kind => Err(HMIRValue::new(ty, kind).with_origin(origin)),
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct HMIRApplication<V> {
    pub callee: Box<V>,
    pub args: Vec<Option<V>>,
}

impl<V> HMIRApplication<V> {
    pub fn try_map<U, E>(
        self,
        mut map: impl FnMut(V) -> Result<U, E>,
    ) -> Result<HMIRApplication<U>, E> {
        let callee = map(*self.callee)?;
        let args = self
            .args
            .into_iter()
            .map(|arg| arg.map(&mut map).transpose())
            .collect::<Result<_, _>>()?;
        Ok(HMIRApplication {
            callee: Box::new(callee),
            args,
        })
    }
}

#[derive(Debug, Clone)]
pub enum ValueOrigin {
    Symbol(HMIRDefID),
    Call {
        def: HMIRDefID,
        args: Vec<HMIRValue>,
        defaults: Vec<usize>,
    },
}

#[derive(Debug, Clone)]
pub struct HMIRValue {
    ty: HMIRTypeID,
    kind: HMIRValueKind,
    allow_escape: bool,
    origin: Option<Rc<ValueOrigin>>,
}

impl PartialEq for HMIRValue {
    fn eq(&self, other: &Self) -> bool {
        self.ty == other.ty
            && self.kind == other.kind
            && self.allow_escape == other.allow_escape
    }
}

impl Eq for HMIRValue {}

impl Hash for HMIRValue {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.ty.hash(state);
        self.kind.hash(state);
        self.allow_escape.hash(state);
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum HMIRValueKind {
    /// Well-formed representation of a full value in any context
    Immediate(HMIRImmValue),

    Aggregate(Vec<HMIRValue>),
    Union {
        variant: usize,
        payload: Box<HMIRValue>,
    },
    Application(HMIRApplication<HMIRValue>),
    Quote(QuoteRef<HMIRValue>),
    Staged(Box<HMIRValue>),

    /// An address into storage local to the function evaluating it, whether runtime or comptime; it is never
    /// well-formed outside of that function, so a comptime value holding one cannot converge
    Reference(HMIRAddress<HMIRPlaceID>),

    /// Intermediate computed values of a function, non-addressable
    Register(HMIRRegisterID),
}

impl HMIRValue {
    pub fn new(ty: HMIRTypeID, kind: impl Into<HMIRValueKind>) -> Self {
        Self {
            ty,
            kind: kind.into(),
            allow_escape: false,
            origin: None,
        }
    }

    pub fn with_ty(mut self, ty: HMIRTypeID) -> Self {
        self.ty = ty;
        self
    }

    pub fn ty(&self) -> HMIRTypeID {
        self.ty
    }

    pub fn origin(&self) -> Option<&Rc<ValueOrigin>> {
        self.origin.as_ref()
    }

    pub fn with_origin(mut self, origin: Option<Rc<ValueOrigin>>) -> Self {
        self.origin = origin;
        self
    }

    pub(crate) fn clear_effects(self) -> Self {
        self.with_escape(false)
    }

    pub(crate) fn with_escape(mut self, allowed: bool) -> Self {
        self.allow_escape = allowed;
        self
    }

    pub(crate) fn allows_escape(&self) -> bool {
        self.allow_escape
    }

    pub fn kind(&self) -> &HMIRValueKind {
        &self.kind
    }

    pub(crate) fn is_application(&self) -> bool {
        matches!(
            self.kind(),
            HMIRValueKind::Application(_) | HMIRValueKind::Immediate(HMIRImmValue::Application(_))
        )
    }

    pub fn take_kind(self) -> HMIRValueKind {
        self.kind
    }
}

impl From<HMIRImmValue> for HMIRValueKind {
    fn from(value: HMIRImmValue) -> Self {
        HMIRValueKind::Immediate(value)
    }
}

impl From<HMIRRegisterID> for HMIRValueKind {
    fn from(value: HMIRRegisterID) -> Self {
        HMIRValueKind::Register(value)
    }
}

impl From<HMIRAddress<HMIRPlaceID>> for HMIRValueKind {
    fn from(value: HMIRAddress<HMIRPlaceID>) -> Self {
        HMIRValueKind::Reference(value)
    }
}
