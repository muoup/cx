use chl_hmir::{HMIRDefID, ty::HMIRTypeID};
use rustc_hash::FxHashMap;

use crate::value::HMIRValue;

#[derive(Debug, Default)]
pub(crate) struct GeneratorCache {
    pub calls: FxHashMap<HMIRDefID, FxHashMap<Vec<HMIRValue>, HMIRValue>>,
    pub origins: FxHashMap<HMIRTypeID, (HMIRDefID, Vec<HMIRValue>)>,
}

impl GeneratorCache {
    pub fn get(&self, def: HMIRDefID, args: &[HMIRValue]) -> Option<&HMIRValue> {
        self.calls.get(&def)?.get(args)
    }

    pub fn origin(&self, ty: HMIRTypeID) -> Option<(HMIRDefID, &[HMIRValue])> {
        let (def, args) = self.origins.get(&ty)?;
        Some((*def, args.as_slice()))
    }
}
