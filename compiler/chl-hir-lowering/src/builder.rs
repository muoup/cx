use rustc_hash::FxHashMap;

use chl_hir::ast::{
    HIR,
    modifiers::{HIRSymbolNameScheme, VisibilityMode},
};
use chl_hmir::{
    HMIRDeclaration, HMIRDeclarationRole, HMIRDef, HMIRDefID, HMIRDefKind, HMIRUnit, HMIRUnitID,
    unit::{
        def::HMIRDeclarationPoint,
        symbols::{HMIRLookupClass, HMIRSymbolTable},
    },
};
use chl_namespace::module::{NamespacePath, QualifiedName};
use chl_tokens::TokenRange;

use crate::plan::PlannedSymbol;

pub(crate) struct HMIRUnitBuilder {
    id: HMIRUnitID,
    namespace: NamespacePath,
    symbols: HMIRSymbolTable,
    defs: FxHashMap<HMIRDefID, HMIRDef>,
    next_def: usize,
    ordinary: FxHashMap<QualifiedName, HMIRDefID>,
}

impl HMIRUnitBuilder {
    pub(crate) fn new(
        id: HMIRUnitID,
        namespace: NamespacePath,
        hir: &HIR,
        planned: &[PlannedSymbol<'_>],
    ) -> Self {
        let mut imports = Vec::<NamespacePath>::new();
        for path in hir.imports.iter().flat_map(|import| &import.paths) {
            if !imports.contains(&path.resolved) {
                imports.push(path.resolved.clone());
            }
        }

        let mut table = FxHashMap::default();
        let mut defs = FxHashMap::default();
        let mut ordinary = FxHashMap::default();
        for (index, symbol) in planned.iter().enumerate() {
            let def_id = HMIRDefID::new(id, index);
            let name = symbol.name().clone();
            let class = symbol.class();
            table.insert((name.clone(), class), def_id);
            defs.insert(def_id, HMIRDef::new(name.clone(), Vec::new()));
            if class == HMIRLookupClass::Ordinary {
                ordinary.insert(name, def_id);
            }
        }

        let symbols = HMIRSymbolTable::new(imports, hir.namespace_aliases.clone(), table);
        Self {
            id,
            namespace,
            symbols,
            defs,
            next_def: planned.len(),
            ordinary,
        }
    }

    pub(crate) fn namespace(&self) -> &NamespacePath {
        &self.namespace
    }

    fn alloc_def_id(&mut self) -> HMIRDefID {
        let id = HMIRDefID::new(self.id, self.next_def);
        self.next_def += 1;
        id
    }

    pub(crate) fn extend_def(
        &mut self,
        id: HMIRDefID,
        declarations: impl IntoIterator<Item = HMIRDeclaration>,
    ) {
        self.defs
            .get_mut(&id)
            .expect("definition was registered")
            .extend(declarations);
    }

    pub(crate) fn push_static(
        &mut self,
        name: QualifiedName,
        point: HMIRDeclarationPoint,
        span: &TokenRange,
        kind: HMIRDefKind,
    ) -> HMIRDefID {
        let id = self.alloc_def_id();
        let declaration = HMIRDeclaration::new(
            point,
            span.clone(),
            HMIRDeclarationRole::Definition,
            None,
            VisibilityMode::Private,
            None,
            kind,
            false,
        );
        self.defs.insert(id, HMIRDef::new(name, vec![declaration]));
        id
    }

    pub(crate) fn push_extern(
        &mut self,
        name: QualifiedName,
        point: HMIRDeclarationPoint,
        span: &TokenRange,
        kind: HMIRDefKind,
    ) -> HMIRDefID {
        let role = match &kind {
            HMIRDefKind::Global(global) if global.initializer().is_some() => {
                HMIRDeclarationRole::Definition
            }
            _ => HMIRDeclarationRole::Declaration,
        };
        let declaration = HMIRDeclaration::new(
            point,
            span.clone(),
            role,
            None,
            VisibilityMode::Private,
            Some(HIRSymbolNameScheme::Unmangled),
            kind,
            false,
        );
        if let Some(&id) = self.ordinary.get(&name) {
            self.extend_def(id, [declaration]);
            return id;
        }
        let id = self.alloc_def_id();
        self.defs
            .insert(id, HMIRDef::new(name.clone(), vec![declaration]));
        self.ordinary.insert(name, id);
        id
    }

    pub(crate) fn finish(self) -> HMIRUnit {
        HMIRUnit::new(self.id, self.namespace, self.symbols, self.defs)
    }
}
