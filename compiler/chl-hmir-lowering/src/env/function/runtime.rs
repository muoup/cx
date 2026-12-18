use rustc_hash::FxHashMap;

use chl_hmir::{
    body::{HMIRBodyID, HMIRLocalID},
    ty::HMIRTypeID,
};
use chl_mir::{
    MIRBasicBlockID, MIRFnPrototype, MIRFunction, MIRInstructionKind, MIRIntrinsic, MIRPlaceID,
    MIRRegister,
};
use chl_tokens::TokenRange;
use chl_util::identifier::CHLIdent;

use crate::{
    env::{
        function::scope::{Bindings, Scopes},
        module::MIRFunctionBuilder,
    },
    value::{
        HMIRRegisterID, HMIRValue,
        place::{HMIRPlaceBrand, HMIRPlaceID},
        staged::EscapeEffect,
    },
};

mod scope;

pub(crate) use scope::{Defer, Exit, RuntimeScope};

#[derive(Debug)]
pub enum RuntimeSink {
    Emit(MIRFunctionBuilder),
    Unevaluated {
        next_register: usize,
        next_place: usize,
        next_block: usize,
        current_block: MIRBasicBlockID,
    },
}

#[derive(Debug, Clone, Copy)]
pub(crate) struct PlaceMeta {
    pub(crate) ty: HMIRTypeID,
    pub(crate) nodrop: bool,
}

#[derive(Debug)]
pub struct RuntimeContext {
    sink: RuntimeSink,
    brand: HMIRPlaceBrand,
    terminated: bool,
    from_comptime: bool,
    splice_effects: Vec<(usize, EscapeEffect)>,
    // The values known of the locals a detached context binds placeholders for
    frozen: Bindings,

    scopes: Scopes<RuntimeScope>,
    declared: usize,
    places: Vec<PlaceMeta>,
    labels: FxHashMap<String, MIRBasicBlockID>,
}

impl RuntimeContext {
    pub fn new(prototype: MIRFnPrototype, brand: HMIRPlaceBrand) -> Self {
        Self::with_sink(RuntimeSink::Emit(MIRFunctionBuilder::new(prototype)), brand)
    }

    pub fn unevaluated(brand: HMIRPlaceBrand) -> Self {
        let sink = RuntimeSink::Unevaluated {
            next_register: 0,
            next_place: 0,
            next_block: 1,
            current_block: MIRBasicBlockID::new(0),
        };
        Self::with_sink(sink, brand)
    }

    fn with_sink(sink: RuntimeSink, brand: HMIRPlaceBrand) -> Self {
        Self {
            sink,
            brand,
            terminated: false,
            from_comptime: false,
            splice_effects: Vec::new(),
            frozen: Bindings::default(),

            scopes: Scopes::default(),
            declared: 0,
            places: Vec::new(),
            labels: FxHashMap::default(),
        }
    }

    pub(crate) fn frozen(&self, local: HMIRLocalID) -> Option<&HMIRValue> {
        self.frozen.get(&local)
    }

    pub(crate) fn freeze(&mut self, frozen: Bindings) {
        self.frozen = frozen;
    }

    pub fn is_emitting(&self) -> bool {
        matches!(self.sink, RuntimeSink::Emit(_))
    }

    pub fn is_terminated(&self) -> bool {
        self.terminated
    }

    pub fn terminate(&mut self) {
        self.terminated = true;
    }

    pub fn resume(&mut self) {
        self.terminated = false;
    }

    pub fn sink(&self) -> &RuntimeSink {
        &self.sink
    }

    pub fn sink_mut(&mut self) -> &mut RuntimeSink {
        &mut self.sink
    }

    pub fn builder(&self) -> &MIRFunctionBuilder {
        match &self.sink {
            RuntimeSink::Emit(builder) => builder,
            RuntimeSink::Unevaluated { .. } => {
                unreachable!("MIR builder requested in an unevaluated context")
            }
        }
    }

    pub fn builder_mut(&mut self) -> &mut MIRFunctionBuilder {
        match &mut self.sink {
            RuntimeSink::Emit(builder) => builder,
            RuntimeSink::Unevaluated { .. } => {
                unreachable!("MIR builder requested in an unevaluated context")
            }
        }
    }

    pub fn is_from_comptime(&self) -> bool {
        self.from_comptime
    }

    pub fn set_from_comptime(&mut self, from_comptime: bool) {
        self.from_comptime = from_comptime;
    }

    pub fn emit(&mut self, kind: MIRInstructionKind, span: TokenRange) {
        if self.terminated {
            return;
        }
        let terminator = kind.is_terminator();
        if let RuntimeSink::Emit(builder) = &mut self.sink {
            builder.emit(kind, span);
        }
        if terminator {
            self.terminated = true;
        }
    }

    pub fn emit_intrinsic(&mut self, intrinsic: impl Into<MIRIntrinsic>, span: TokenRange) {
        self.emit(MIRInstructionKind::IntrinsicOp(intrinsic.into()), span)
    }

    pub(crate) fn register(&self, id: HMIRRegisterID) -> MIRRegister {
        MIRRegister::new(id.0)
    }

    pub(crate) fn brand(&self) -> HMIRPlaceBrand {
        self.brand
    }

    pub(crate) fn place(&self, id: HMIRPlaceID) -> MIRPlaceID {
        debug_assert_eq!(id.brand(), self.brand, "a place of another function");
        MIRPlaceID::new(id.index())
    }

    pub(crate) fn record_place(&mut self, id: HMIRPlaceID, ty: HMIRTypeID, nodrop: bool) {
        debug_assert_eq!(id.brand(), self.brand, "a place of another function");
        debug_assert_eq!(id.index(), self.places.len(), "places are allocated sequentially");
        self.places.push(PlaceMeta { ty, nodrop });
    }

    pub(crate) fn place_meta(&self, id: HMIRPlaceID) -> Option<PlaceMeta> {
        (id.brand() == self.brand)
            .then(|| self.places.get(id.index()).copied())
            .flatten()
    }

    pub(crate) fn scopes(&self) -> &Scopes<RuntimeScope> {
        &self.scopes
    }

    pub(crate) fn scopes_mut(&mut self) -> &mut Scopes<RuntimeScope> {
        &mut self.scopes
    }

    // Places declared here are dropped when the innermost open scope closes
    pub(crate) fn declare(&mut self, place: HMIRPlaceID) {
        let top = self.scopes.top();
        self.scopes.control_mut(top).declare(place);
        self.declared += 1;
    }

    pub(crate) fn declared_places(&self) -> usize {
        self.declared
    }

    pub(crate) fn deferred(&self) -> bool {
        self.scopes.controls().any(|(_, scope)| scope.deferred())
    }

    pub(crate) fn in_quote(&self) -> bool {
        self.scopes.controls().any(|(_, scope)| scope.quote().is_some())
    }

    pub(crate) fn target<T>(
        &self,
        find: impl Fn(&RuntimeScope) -> Option<T>,
    ) -> Option<(usize, T)> {
        for (index, scope) in self.scopes.controls().rev() {
            if let Some(target) = find(scope) {
                return Some((index, target));
            }
            if scope.deferred() {
                break;
            }
        }
        None
    }

    pub(crate) fn begin_splice(&mut self) {
        self.splice_effects
            .push((self.scopes.len(), EscapeEffect::Closed));
    }

    pub(crate) fn end_splice(&mut self) -> EscapeEffect {
        self.splice_effects
            .pop()
            .expect("a splice is open")
            .1
    }

    pub(crate) fn record_escape(&mut self, target: usize, jump: &'static str, span: &TokenRange) {
        for (boundary, effect) in &mut self.splice_effects {
            if target < *boundary {
                effect.include(jump, span);
            }
        }
    }

    pub(crate) fn defers_past(&self, depth: usize) -> bool {
        self.scopes
            .controls()
            .skip(depth)
            .any(|(_, scope)| !scope.defers().is_empty())
    }

    pub(crate) fn inline_target(&self, body: HMIRBodyID) -> Option<usize> {
        self.scopes.controls().rev().find_map(|(index, scope)| {
            (scope.quote() == Some(body) && scope.yields()).then_some(index)
        })
    }

    // A yield written in 'body' targets only the scopes of quotes materialized from that body, so a quote spliced
    // into another quote's code passes over that quote's yielding blocks
    pub(crate) fn yield_target(&self, body: HMIRBodyID) -> Option<usize> {
        let frame = |depth: usize| {
            self.scopes
                .controls()
                .rev()
                .filter(|(index, _)| *index < depth)
                .find_map(|(_, scope)| scope.quote())
        };
        let mut current = frame(self.scopes.len());
        for (index, scope) in self.scopes.controls().rev() {
            if scope.yields() && current.is_none_or(|current| current == body) {
                return Some(index);
            }
            if scope.deferred() {
                break;
            }
            if scope.quote().is_some() {
                current = frame(index);
            }
        }
        None
    }

    pub(crate) fn yield_value(&mut self, depth: usize, value: HMIRValue) {
        let block = match &self.sink {
            RuntimeSink::Emit(builder) => builder.current_block(),
            RuntimeSink::Unevaluated { current_block, .. } => *current_block,
        };
        self.scopes.control_mut(depth).push_yield(block, value);
    }

    pub(crate) fn label(&mut self, name: &CHLIdent) -> MIRBasicBlockID {
        if let Some(block) = self.labels.get(name.as_str()) {
            return *block;
        }
        let block = match &mut self.sink {
            RuntimeSink::Emit(builder) => builder.add_block(Some(name.clone())),
            RuntimeSink::Unevaluated { next_block, .. } => {
                let id = MIRBasicBlockID::new(*next_block);
                *next_block += 1;
                id
            }
        };
        self.labels.insert(name.to_string(), block);
        block
    }

    pub fn finish(self) -> MIRFunction {
        match self.sink {
            RuntimeSink::Emit(builder) => builder.finish(),
            RuntimeSink::Unevaluated { .. } => {
                unreachable!("an unevaluated context cannot produce MIR")
            }
        }
    }
}
