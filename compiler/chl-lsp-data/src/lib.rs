use std::sync::{RwLock, RwLockReadGuard};

use chl_hmir::{
    body::{HMIRBodyID, HMIRLocalID},
    expr::HMIRExprID,
};
use rustc_hash::FxHashMap;

#[derive(Debug, Default)]
pub struct LspDatabase {
    facts: RwLock<TypeFacts>,
}

#[derive(Debug, Default)]
struct TypeFacts {
    exprs: FxHashMap<HMIRExprID, String>,
    locals: FxHashMap<HMIRLocalID, String>,
}

#[derive(Debug)]
pub struct LspRecorder<'db> {
    db: &'db LspDatabase,
    bodies: Vec<HMIRBodyID>,
    staged: TypeFacts,
}

#[derive(Debug)]
pub struct LspQuery<'db> {
    facts: RwLockReadGuard<'db, TypeFacts>,
}

impl LspDatabase {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn recorder(&self) -> LspRecorder<'_> {
        LspRecorder {
            db: self,
            bodies: Vec::new(),
            staged: TypeFacts::default(),
        }
    }

    pub fn query(&self) -> LspQuery<'_> {
        LspQuery {
            facts: self.facts.read().expect("LspDatabase read lock poisoned"),
        }
    }

    fn merge(&self, mut staged: TypeFacts) {
        if staged.exprs.is_empty() && staged.locals.is_empty() {
            return;
        }
        let mut facts = self.facts.write().expect("LspDatabase write lock poisoned");
        facts.exprs.extend(staged.exprs.drain());
        facts.locals.extend(staged.locals.drain());
    }
}

impl LspRecorder<'_> {
    pub fn set_bodies(&mut self, bodies: Vec<HMIRBodyID>) {
        self.bodies = bodies;
    }

    pub fn clear_bodies(&mut self) {
        self.bodies.clear();
    }

    pub fn is_recording(&self, body: HMIRBodyID) -> bool {
        self.bodies.contains(&body)
    }

    pub fn record_expr(&mut self, id: HMIRExprID, ty: String) {
        if self.is_recording(id.body()) {
            self.staged.exprs.insert(id, ty);
        }
    }

    pub fn record_local(&mut self, id: HMIRLocalID, ty: String) {
        if self.is_recording(id.body()) {
            self.staged.locals.insert(id, ty);
        }
    }

    pub fn flush(&mut self) {
        let staged = std::mem::take(&mut self.staged);
        self.db.merge(staged);
    }
}

impl Drop for LspRecorder<'_> {
    fn drop(&mut self) {
        self.flush();
    }
}

impl LspQuery<'_> {
    pub fn expr_type(&self, id: HMIRExprID) -> Option<&str> {
        self.facts.exprs.get(&id).map(String::as_str)
    }

    pub fn local_type(&self, id: HMIRLocalID) -> Option<&str> {
        self.facts.locals.get(&id).map(String::as_str)
    }
}
