use std::rc::Rc;

use chl_hmir::{HMIRDefID, HMIRFunction};
use rustc_hash::FxHashMap;

use crate::value::HMIRValue;

#[derive(Debug, Clone)]
pub(crate) enum SymbolState {
    Declared,
    Evaluating(Option<HMIRValue>),
    Ready(HMIRValue),
}

#[derive(Debug, Default)]
pub(crate) struct SymbolCache {
    pub states: FxHashMap<HMIRDefID, SymbolState>,
    pub active: Vec<HMIRDefID>,
    pub elaborated: FxHashMap<HMIRDefID, Option<Rc<HMIRFunction>>>,
}

impl SymbolCache {
    pub fn state(&self, def: HMIRDefID) -> &SymbolState {
        self.states.get(&def).unwrap_or(&SymbolState::Declared)
    }
}
