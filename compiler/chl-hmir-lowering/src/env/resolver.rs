use std::{convert::Infallible, rc::Rc};

use rustc_hash::{FxHashMap, FxHashSet};

use chl_hmir::{
    HMIRDefID, HMIRFunction, HMIRUnitID,
    expr::HMIRExprID,
    ty::{
        HMIRNominal, HMIRType, HMIRTypeID, HMIRTypeKind, HMIRUndefined,
        aggregate::{HMIRMoveSemantics, HMIRTypeQualifiers, HMIRTypeTraits},
    },
};
use chl_mir::{MIRTypeID, MIRTypeLayout};
use chl_tokens::TokenRange;
use chl_util::identifier::CHLIdent;
use index_vec::IndexVec;

use crate::value::{self, HMIRValue};

pub(crate) mod demand;
mod key;

use key::TypeKey;

#[derive(Debug)]
struct TypeState {
    ty: HMIRType,
    identity: Option<HMIRTypeID>,
    symbol_name: Option<CHLIdent>,
    specialization: Option<HMIRTypeID>,
    pending: Option<HMIRDefID>,
    prepared: bool,
    lowered: Option<MIRTypeID>,
}

#[derive(Debug, Clone)]
pub(crate) enum SymbolState {
    Declared,
    // A provisional value stands for the symbol while its own evaluation refers to it
    Evaluating(Option<HMIRValue>),
    Ready(HMIRValue),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) struct NominalSite {
    pub unit: HMIRUnitID,
    pub expression: HMIRExprID,
    pub specialization: Option<HMIRTypeID>,
    pub inner: HMIRTypeID,
}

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
}

#[derive(Debug, Default)]
pub(crate) struct HMIRResolver {
    types: IndexVec<HMIRTypeID, TypeState>,
    interned: FxHashMap<TypeKey, HMIRTypeID>,
    symbols: FxHashMap<HMIRDefID, SymbolState>,
    active: Vec<HMIRDefID>,
    deferred: Vec<HMIRTypeID>,
    completing: FxHashMap<HMIRTypeID, CompletingAggregate>,
    active_layout: FxHashSet<HMIRTypeID>,
    generated: FxHashMap<HMIRDefID, FxHashMap<Vec<HMIRValue>, HMIRValue>>,
    origins: FxHashMap<HMIRTypeID, (HMIRDefID, Vec<HMIRValue>)>,
    pub(crate) elaborated_functions: FxHashMap<HMIRDefID, Option<Rc<HMIRFunction>>>,
    nominal_sites: FxHashMap<NominalSite, HMIRTypeID>,
}

impl HMIRResolver {
    pub fn new() -> Self {
        let mut resolver = Self::default();
        let void = HMIRType::new(
            HMIRTypeKind::Void,
            HMIRTypeQualifiers::default(),
            HMIRTypeTraits::default(),
            TokenRange::Internal,
            None,
        );
        resolver.realize_type(void);
        resolver
    }

    pub fn realize_type(&mut self, ty: HMIRType) -> HMIRTypeID {
        let qualifiers = ty.qualifiers();
        let traits = *ty.traits();
        if let HMIRTypeKind::Nominal(nominal) = *ty.kind()
            && !nominal.is_strong()
        {
            let inner = *nominal.inner();
            let own_alignment = match nominal {
                HMIRNominal::Aligned { alignment, .. } => Some(alignment),
                _ => None,
            };
            let qualifiers = qualifiers.apply(self.qualifiers(inner));
            let alignment = merge_alignment(own_alignment, self.alignment(inner));
            let traits = traits.apply(self.traits(inner));
            return self.qualify(
                self.type_view(inner),
                qualifiers,
                alignment,
                traits,
                ty.decl_span(),
            );
        }
        let aggregate = matches!(
            ty.kind(),
            HMIRTypeKind::Struct { .. }
                | HMIRTypeKind::Union { .. }
                | HMIRTypeKind::TaggedUnion { .. }
                | HMIRTypeKind::Undefined(HMIRUndefined::Forward(_))
        );
        let own_traits = match aggregate {
            true => traits,
            false => HMIRTypeTraits::default(),
        };
        let own_qualifiers = HMIRTypeQualifiers::default();
        let base = self.intern(
            key::key(ty.kind(), own_qualifiers, own_traits),
            || {
                HMIRType::new(
                    ty.kind().clone(),
                    own_qualifiers,
                    own_traits,
                    ty.decl_span().clone(),
                    ty.debug_name().filter(|_| !aggregate).map(str::to_owned),
                )
            },
        );
        self.qualify(base, qualifiers, None, traits, ty.decl_span())
    }

    fn nominal(
        &mut self,
        inner: HMIRTypeID,
        span: &TokenRange,
        name: Option<String>,
        specialization: Option<HMIRTypeID>,
    ) -> HMIRTypeID {
        let kind = HMIRTypeKind::Nominal(HMIRNominal::Strong(inner));
        let ty = HMIRType::new(
            kind,
            HMIRTypeQualifiers::default(),
            HMIRTypeTraits::default(),
            span.clone(),
            name,
        );
        let id = self.reserve_type(ty);
        self.types[id].specialization = specialization;
        id
    }

    pub fn nominal_at(&mut self, site: NominalSite, span: &TokenRange) -> HMIRTypeID {
        if let Some(&id) = self.nominal_sites.get(&site) {
            return id;
        }
        let id = self.nominal(site.inner, span, None, site.specialization);
        self.nominal_sites.insert(site, id);
        id
    }

    pub fn reserve_nominal(
        &mut self,
        representation: HMIRType,
        specialization: Option<HMIRTypeID>,
    ) -> HMIRTypeID {
        let span = representation.decl_span().clone();
        let name = representation.debug_name().map(str::to_owned);
        let inner = self.reserve_type(representation);
        self.nominal(inner, &span, name, specialization)
    }

    pub fn set_nominal_placeholder(&mut self, id: HMIRTypeID, ty: HMIRType) {
        let HMIRTypeKind::Nominal(nominal) = *self.realized_type(id).kind() else {
            unreachable!("a reserved nominal type has a representation");
        };
        self.complete_type(*nominal.inner(), ty);
    }

    pub fn complete_nominal(&mut self, id: HMIRTypeID, inner: HMIRTypeID) {
        let ty = self.realized_type(id);
        let HMIRTypeKind::Nominal(HMIRNominal::Strong(_)) = *ty.kind() else {
            unreachable!("a reserved nominal type is strong");
        };
        let ty = HMIRType::new(
            HMIRTypeKind::Nominal(HMIRNominal::Strong(inner)),
            ty.qualifiers(),
            *ty.traits(),
            ty.decl_span().clone(),
            ty.debug_name().map(str::to_owned),
        );
        self.complete_type(id, ty);
    }

    pub fn name_fresh_nominal(&mut self, id: HMIRTypeID, reserved: HMIRTypeID, name: String) {
        let id = self.underlying(id);
        let ty = &mut self.types[id].ty;
        if id.index() > reserved.index()
            && ty.debug_name().is_none()
            && matches!(ty.kind(), HMIRTypeKind::Nominal(HMIRNominal::Strong(_)))
        {
            ty.set_debug_name(name);
        }
    }

    pub fn reserve_type(&mut self, ty: HMIRType) -> HMIRTypeID {
        self.types.push(TypeState {
            ty,
            identity: None,
            symbol_name: None,
            specialization: None,
            pending: None,
            prepared: false,
            lowered: None,
        })
    }

    fn complete_type(&mut self, id: HMIRTypeID, ty: HMIRType) {
        self.types[id].ty = ty;
    }

    pub fn realized_type(&self, id: HMIRTypeID) -> &HMIRType {
        &self.types[id].ty
    }

    pub fn identity(&self, id: HMIRTypeID) -> HMIRTypeID {
        self.types[id].identity.unwrap_or(id)
    }

    pub fn base_identity(&self, id: HMIRTypeID) -> HMIRTypeID {
        self.underlying(self.identity(id))
    }

    pub fn type_view(&self, mut id: HMIRTypeID) -> HMIRTypeID {
        while let HMIRTypeKind::Nominal(nominal) = *self.realized_type(id).kind()
            && !nominal.is_strong()
            && !self.origins.contains_key(&id)
        {
            id = *nominal.inner();
        }
        id
    }

    pub fn type_name(&self, id: HMIRTypeID) -> Option<&CHLIdent> {
        self.types[self.base_identity(id)].symbol_name.as_ref()
    }

    pub fn name_type(&mut self, id: HMIRTypeID, name: CHLIdent) {
        let id = self.base_identity(id);
        self.types[id].symbol_name = Some(name);
    }

    pub fn pending(&self, id: HMIRTypeID) -> Option<HMIRDefID> {
        self.types[id].pending
    }
    pub fn set_pending(&mut self, id: HMIRTypeID, def: Option<HMIRDefID>) {
        self.types[id].pending = def;
    }

    pub fn prepared(&self, id: HMIRTypeID) -> bool {
        self.types[id].prepared
    }
    pub fn mark_prepared(&mut self, id: HMIRTypeID) {
        self.types[id].prepared = true;
    }

    pub fn lowered_type(&self, id: HMIRTypeID) -> Option<MIRTypeID> {
        self.types[id].lowered
    }
    pub fn cache_lowered(&mut self, id: HMIRTypeID, mir: MIRTypeID) {
        self.types[id].lowered = Some(mir);
    }

    pub fn symbol(&self, def: HMIRDefID) -> &SymbolState {
        self.symbols.get(&def).unwrap_or(&SymbolState::Declared)
    }
    pub fn set_symbol(&mut self, def: HMIRDefID, state: SymbolState) {
        self.symbols.insert(def, state);
    }

    pub fn active(&self) -> &[HMIRDefID] {
        &self.active
    }
    pub fn enter(&mut self, def: HMIRDefID) {
        self.active.push(def);
    }
    pub fn leave(&mut self) {
        self.active.pop();
    }

    pub fn defer(&mut self, ty: HMIRTypeID) {
        self.deferred.push(ty);
    }
    pub fn take_deferred(&mut self) -> Option<HMIRTypeID> {
        self.deferred.pop()
    }

    pub fn begin_completing(&mut self, id: HMIRTypeID, source: CompletingSource) {
        let base = self.underlying(id);
        self.completing.insert(
            base,
            CompletingAggregate {
                source,
                recorded: RecordedLayout::default(),
            },
        );
    }

    pub fn completing(&self, id: HMIRTypeID) -> Option<&CompletingAggregate> {
        self.completing.get(&self.underlying(id))
    }

    pub fn record_symbolic_layout(&mut self, id: HMIRTypeID, full: bool, layout: MIRTypeLayout) {
        let base = self.underlying(id);
        if let Some(entry) = self.completing.get_mut(&base) {
            entry.recorded.alignment = Some(layout.alignment());
            if full {
                entry.recorded.full = Some(layout);
            }
        }
    }

    pub fn finish_completing(&mut self, id: HMIRTypeID) -> Option<CompletingAggregate> {
        self.completing.remove(&self.underlying(id))
    }

    pub fn enter_layout(&mut self, id: HMIRTypeID) -> bool {
        self.active_layout.insert(self.underlying(id))
    }

    pub fn leave_layout(&mut self, id: HMIRTypeID) {
        self.active_layout.remove(&self.underlying(id));
    }

    pub fn generated(&self, def: HMIRDefID, args: &[HMIRValue]) -> Option<&HMIRValue> {
        self.generated.get(&def)?.get(args)
    }
    pub fn reserve_generated(
        &mut self,
        def: HMIRDefID,
        args: Vec<HMIRValue>,
        value: HMIRValue,
        track_origin: bool,
    ) {
        if track_origin {
            let ty = value::as_type(&value).expect("a type reservation has a type");
            self.origins.insert(ty, (def, args.clone()));
        }
        self.generated.entry(def).or_default().insert(args, value);
    }

    pub fn complete_generated(
        &mut self,
        def: HMIRDefID,
        args: &[HMIRValue],
        value: HMIRValue,
        reserved: bool,
    ) {
        if !reserved {
            self.generated.entry(def).or_default().insert(args.to_vec(), value);
            return;
        }
        let ty = self.underlying(value::as_type(&value).expect("a type generator returns a type"));
        let pending = self.generated.get_mut(&def)
            .and_then(|calls| calls.get_mut(args))
            .expect("the generated type has a reservation");
        let reserved = value::as_type(pending).expect("a type reservation has a type");
        *pending = value;
        if let Some(origin) = self.origins.remove(&reserved)
            && (ty == reserved || self.types[ty].specialization == Some(reserved))
        {
            self.origins.insert(ty, origin);
        }
    }

    pub fn forget_generated(&mut self, def: HMIRDefID, args: &[HMIRValue]) {
        if let Some(value) = self.generated.get_mut(&def).and_then(|calls| calls.remove(args)) {
            let reserved = value::as_type(&value).expect("a type reservation has a type");
            self.origins.remove(&reserved);
        }
    }
    pub fn origin(&self, ty: HMIRTypeID) -> Option<(HMIRDefID, &[HMIRValue])> {
        let (def, args) = self.origins.get(&ty)?;
        Some((*def, args.as_slice()))
    }

    pub fn generated_view(
        &mut self,
        inner: HMIRTypeID,
        def: HMIRDefID,
        args: Vec<HMIRValue>,
        name: String,
        span: &TokenRange,
    ) -> HMIRTypeID {
        let qualifiers = self.qualifiers(inner);
        let alignment = self.alignment(inner);
        let traits = self.traits(inner);
        let inner = self.type_view(inner);
        let kind = HMIRTypeKind::Nominal(HMIRNominal::Qualified(inner));
        let view = self.reserve_type(HMIRType::new(
            kind,
            HMIRTypeQualifiers::default(),
            HMIRTypeTraits::default(),
            span.clone(),
            Some(name),
        ));
        self.types[view].identity = Some(self.identity(inner));
        self.origins.insert(view, (def, args));
        self.qualify(view, qualifiers, alignment, traits, span)
    }

    fn intern(&mut self, key: TypeKey, make_type: impl FnOnce() -> HMIRType) -> HMIRTypeID {
        if let Some(id) = self.interned.get(&key) {
            return *id;
        }
        let ty = make_type();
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
            let key = key::key(
                canonical.kind(),
                canonical.qualifiers(),
                *canonical.traits(),
            );
            let identity = match self.interned.get(&key) {
                Some(&identity) => identity,
                None => self.insert_interned(key, canonical),
            };
            self.types[id].identity = Some(identity);
        }
        id
    }

    fn insert_interned(&mut self, key: TypeKey, ty: HMIRType) -> HMIRTypeID {
        let id = self.reserve_type(ty);
        self.interned.insert(key, id);
        id
    }

    pub(crate) fn qualify(
        &mut self,
        base: HMIRTypeID,
        qualifiers: HMIRTypeQualifiers,
        alignment: Option<u64>,
        traits: HMIRTypeTraits,
        span: &TokenRange,
    ) -> HMIRTypeID {
        let own_qualifiers = self.qualifiers(base);
        let own_alignment = self.alignment(base);
        let own_traits = self.traits(base);
        let added_qualifiers = HMIRTypeQualifiers {
            constant: qualifiers.constant && !own_qualifiers.constant,
            volatile: qualifiers.volatile && !own_qualifiers.volatile,
            restrict: qualifiers.restrict && !own_qualifiers.restrict,
        };
        let added_alignment = match alignment > own_alignment {
            true => alignment,
            false => None,
        };
        let added_traits = HMIRTypeTraits {
            unsafe_move: traits.unsafe_move && !own_traits.unsafe_move,
            comptime: traits.comptime && !own_traits.comptime,
            contextual: if traits.contextual > own_traits.contextual {
                traits.contextual
            } else {
                Default::default()
            },
            move_semantics: match traits.move_semantics > own_traits.move_semantics {
                true => traits.move_semantics,
                false => HMIRMoveSemantics::POD,
            },
        };
        let base = match added_alignment {
            Some(alignment) => {
                let kind = HMIRTypeKind::Nominal(HMIRNominal::Aligned {
                    inner: base,
                    alignment,
                });
                self.intern(
                    key::key(&kind, HMIRTypeQualifiers::default(), HMIRTypeTraits::default()),
                    || {
                        HMIRType::new(
                            kind,
                            HMIRTypeQualifiers::default(),
                            HMIRTypeTraits::default(),
                            span.clone(),
                            None,
                        )
                    },
                )
            }
            None => base,
        };
        if added_qualifiers.is_empty() && added_traits.is_empty() {
            return base;
        }
        let kind = HMIRTypeKind::Nominal(HMIRNominal::Qualified(base));
        self.intern(
            key::key(&kind, added_qualifiers, added_traits),
            || {
                HMIRType::new(
                    kind,
                    added_qualifiers,
                    added_traits,
                    span.clone(),
                    None,
                )
            },
        )
    }

    fn underlying(&self, id: HMIRTypeID) -> HMIRTypeID {
        match self.types[id].ty.kind() {
            HMIRTypeKind::Nominal(nominal) if !nominal.is_strong() => {
                self.underlying(*nominal.inner())
            }
            _ => id,
        }
    }

    fn qualifiers(&self, id: HMIRTypeID) -> HMIRTypeQualifiers {
        let ty = &self.types[id].ty;
        match ty.kind() {
            HMIRTypeKind::Nominal(nominal) => ty.qualifiers().apply(self.qualifiers(*nominal.inner())),
            _ => ty.qualifiers(),
        }
    }

    fn alignment(&self, id: HMIRTypeID) -> Option<u64> {
        match self.types[id].ty.kind() {
            HMIRTypeKind::Nominal(HMIRNominal::Aligned { inner, alignment }) => {
                merge_alignment(Some(*alignment), self.alignment(*inner))
            }
            HMIRTypeKind::Nominal(nominal) => self.alignment(*nominal.inner()),
            _ => None,
        }
    }

    fn traits(&self, id: HMIRTypeID) -> HMIRTypeTraits {
        let ty = &self.types[id].ty;
        match ty.kind() {
            HMIRTypeKind::Nominal(nominal) => ty.traits().apply(self.traits(*nominal.inner())),
            _ => *ty.traits(),
        }
    }
}

fn merge_alignment(a: Option<u64>, b: Option<u64>) -> Option<u64> {
    match (a, b) {
        (Some(a), Some(b)) => Some(a.max(b)),
        (a, b) => a.or(b),
    }
}
