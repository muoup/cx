use std::collections::BTreeMap;

use chl_util::{dense_id, identifier::CHLIdent, linkage::LinkageMode};

pub mod function;
pub mod body;
pub mod interface;

use crate::{
    immediate::MIRImmediate,
    ty::{MIRTypeID, registry::MIRTypeRegistry},
    unit::function::{MIRFunction, MIRFunctionID},
};

dense_id!(MIRGlobalID, "global.");
dense_id!(MIRBasicBlockID, "bb");

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum MIRGlobalState {
    External,
    ZeroInitialized,
    Initialized(MIRImmediate),
}

#[derive(Debug, Clone)]
pub struct MIRUnit {
    types: MIRTypeRegistry,

    functions: BTreeMap<MIRFunctionID, MIRFunction>,
    globals: BTreeMap<MIRGlobalID, MIRGlobalVariable>,
    global_order: Vec<MIRGlobalID>,
    c_interface: interface::MIRCInterface,
}

impl MIRUnit {
    pub fn new(
        types: MIRTypeRegistry,
        functions: BTreeMap<MIRFunctionID, MIRFunction>,
        globals: BTreeMap<MIRGlobalID, MIRGlobalVariable>,
        global_order: Vec<MIRGlobalID>,
        c_interface: interface::MIRCInterface,
    ) -> Self {
        Self {
            types,
            functions,
            globals,
            global_order,
            c_interface,
        }
    }

    pub fn types(&self) -> &MIRTypeRegistry {
        &self.types
    }

    pub fn c_interface(&self) -> &interface::MIRCInterface {
        &self.c_interface
    }

    pub fn functions(&self) -> impl ExactSizeIterator<Item = (MIRFunctionID, &MIRFunction)> {
        self.functions.iter().map(|(id, func)| (*id, func))
    }

    pub fn globals(&self) -> impl ExactSizeIterator<Item = (MIRGlobalID, &MIRGlobalVariable)> {
        self.globals.iter().map(|(id, global)| (*id, global))
    }

    pub fn global_order(&self) -> &[MIRGlobalID] {
        &self.global_order
    }

    pub fn function(&self, id: MIRFunctionID) -> Option<&MIRFunction> {
        self.functions.get(&id)
    }

    pub fn global(&self, id: MIRGlobalID) -> Option<&MIRGlobalVariable> {
        self.globals.get(&id)
    }
}

#[derive(Debug, Clone)]
pub struct MIRGlobalVariable {
    name: CHLIdent,
    linkage: LinkageMode,
    section: Option<String>,

    ty: MIRTypeID,
    state: MIRGlobalState,
    is_mutable: bool,
}

impl MIRGlobalVariable {
    pub fn new(
        name: CHLIdent,
        linkage: LinkageMode,
        section: Option<String>,
        ty: MIRTypeID,
        state: MIRGlobalState,
        is_mutable: bool,
    ) -> Self {
        Self {
            name,
            linkage,
            section,
            ty,
            state,
            is_mutable,
        }
    }

    pub fn section(&self) -> Option<&str> {
        self.section.as_deref()
    }

    pub fn define(&mut self, state: MIRGlobalState) {
        assert!(
            matches!(self.state, MIRGlobalState::External),
            "Attempt to redefine global variable: {}",
            self.name
        );

        self.state = state;
    }

    pub fn name(&self) -> &CHLIdent {
        &self.name
    }

    pub fn linkage(&self) -> LinkageMode {
        self.linkage
    }

    pub fn ty(&self) -> MIRTypeID {
        self.ty
    }

    pub fn state(&self) -> &MIRGlobalState {
        &self.state
    }

    pub fn is_mutable(&self) -> bool {
        self.is_mutable
    }
}
