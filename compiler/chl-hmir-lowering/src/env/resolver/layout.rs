use chl_hmir::{HMIRDefID, ty::HMIRTypeID};
use chl_mir::MIRTypeLayout;
use rustc_hash::FxHashMap;

use crate::value::HMIRValue;

#[derive(Debug, Clone)]
pub(crate) enum CompletingSource {
    Global(HMIRDefID),
    Template {
        def: HMIRDefID,
        args: Vec<HMIRValue>,
    },
}

#[derive(Debug, Default, Clone, Copy)]
pub(crate) struct RecordedLayout {
    pub full: Option<MIRTypeLayout>,
    pub alignment: Option<usize>,
}

#[derive(Debug, Clone)]
pub(crate) struct CompletingAggregate {
    pub source: CompletingSource,
    pub recorded: RecordedLayout,
    pub resolving: bool,
    pub owned_nominals: Vec<HMIRTypeID>,
}

impl CompletingAggregate {
    pub fn new(source: CompletingSource) -> Self {
        Self {
            source,
            recorded: RecordedLayout::default(),
            resolving: false,
            owned_nominals: Vec::new(),
        }
    }
}

#[derive(Debug, Default)]
pub(crate) struct LayoutCache {
    pub completing: FxHashMap<HMIRTypeID, CompletingAggregate>,
}
