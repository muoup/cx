use std::convert::Infallible;

use chl_hmir::ty::{
    HMIRType, HMIRTypeID, HMIRTypeKind,
    aggregate::{HMIRTypeQualifiers, HMIRTypeTraits},
};
use chl_tokens::TokenRange;
use index_vec::IndexVec;
use rustc_hash::FxHashMap;

use super::key::{self, TypeKey};

#[derive(Debug, Default)]
pub(crate) struct TypeStore {
    types: IndexVec<HMIRTypeID, HMIRType>,
    interned: FxHashMap<TypeKey, HMIRTypeID>,
    identities: FxHashMap<HMIRTypeID, HMIRTypeID>,
}

impl TypeStore {
    pub fn new() -> Self {
        let mut store = Self::default();
        let void = HMIRType::new(
            HMIRTypeKind::Void,
            HMIRTypeQualifiers::default(),
            HMIRTypeTraits::default(),
            TokenRange::Internal,
            None,
        );
        store.intern(void);
        store
    }

    pub fn get(&self, id: HMIRTypeID) -> &HMIRType {
        &self.types[id]
    }

    pub fn get_mut(&mut self, id: HMIRTypeID) -> &mut HMIRType {
        &mut self.types[id]
    }

    pub fn alloc(&mut self, ty: HMIRType) -> HMIRTypeID {
        self.types.push(ty)
    }

    pub fn identity(&self, id: HMIRTypeID) -> HMIRTypeID {
        self.identities.get(&id).copied().unwrap_or(id)
    }

    pub fn set_identity(&mut self, id: HMIRTypeID, canonical: HMIRTypeID) {
        self.identities.insert(id, canonical);
    }

    pub fn intern(&mut self, ty: HMIRType) -> HMIRTypeID {
        let key = key::key(ty.kind(), ty.qualifiers(), *ty.traits());
        if let Some(&id) = self.interned.get(&key) {
            return id;
        }
        let canonical = key
            .types
            .iter()
            .any(|&ty| self.identity(ty) != ty)
            .then(|| {
                ty.map(
                    &mut (),
                    |_, ty| Ok::<_, Infallible>(self.identity(*ty)),
                    |_, scalar| Ok(*scalar),
                    |_, traits| Ok(*traits),
                )
                .unwrap()
            });
        let id = self.insert_interned(key, ty);
        if let Some(canonical) = canonical {
            let canonical_key = key::key(
                canonical.kind(),
                canonical.qualifiers(),
                *canonical.traits(),
            );
            let identity = match self.interned.get(&canonical_key) {
                Some(&identity) => identity,
                None => self.insert_interned(canonical_key, canonical),
            };
            self.identities.insert(id, identity);
        }
        id
    }

    fn insert_interned(&mut self, key: TypeKey, ty: HMIRType) -> HMIRTypeID {
        let id = self.alloc(ty);
        self.interned.insert(key, id);
        id
    }
}
