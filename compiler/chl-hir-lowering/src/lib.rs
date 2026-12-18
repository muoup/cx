mod body;
mod builder;
mod def;
mod expr;
mod log;
mod plan;
mod ty;

use chl_hir::ast::HIR;
use chl_hmir::{HMIRDefID, HMIRUnit, HMIRUnitID};
use chl_log::CHLResult;
use chl_namespace::module::NamespacePath;

use crate::{builder::HMIRUnitBuilder, def::lower_symbol, plan::plan_symbols};

pub fn generate_hmir(
    hir: &HIR,
    id: HMIRUnitID,
    namespace: NamespacePath,
) -> CHLResult<HMIRUnit> {
    let planned = plan_symbols(hir, &namespace, id)?;
    let mut unit = HMIRUnitBuilder::new(id, namespace, hir, &planned);
    for (index, symbol) in planned.iter().enumerate() {
        let def = HMIRDefID::new(id, index);
        lower_symbol(&mut unit, def, symbol)?;
    }
    Ok(unit.finish())
}
