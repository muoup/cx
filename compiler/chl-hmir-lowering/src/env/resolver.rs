use chl_hmir::{HMIRDefID, ty::HMIRTypeID};
use chl_mir::MIRTypeID;
use chl_util::identifier::CHLIdent;
use rustc_hash::FxHashMap;

pub(crate) mod demand;
pub(crate) mod generated;
mod key;
pub(crate) mod layout;
pub(crate) mod symbols;
pub(crate) mod types;

pub(crate) use generated::GeneratorCache;
pub(crate) use layout::{CompletingAggregate, CompletingSource, LayoutCache, RecordedLayout};
pub(crate) use symbols::{SymbolCache, SymbolState};
pub(crate) use types::TypeStore;

#[derive(Debug, Default)]
pub(crate) struct LoweredTypes {
    pub types: FxHashMap<HMIRTypeID, MIRTypeID>,
    pub symbol_names: FxHashMap<HMIRTypeID, CHLIdent>,
}

#[derive(Debug, Default)]
pub(crate) struct HMIRResolver {
    pub types: TypeStore,
    pub symbols: SymbolCache,
    pub generated: GeneratorCache,
    pub layout: LayoutCache,
    pub lowered: LoweredTypes,
    pub pending: FxHashMap<HMIRTypeID, HMIRDefID>,
}

impl HMIRResolver {
    pub fn new() -> Self {
        Self {
            types: TypeStore::new(),
            ..Self::default()
        }
    }
}
