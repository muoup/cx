use rustc_hash::FxHashMap;
use std::{cell::RefCell, rc::Rc};

use chl_hmir::{HMIRDefID, body::HMIRBodyID, expr::HMIRExprID, ty::HMIRTypeID};
use chl_util::identifier::CHLIdent;

use crate::{
    env::function::{
        memory::{Memory, Page},
        scope::{Bindings, Scopes},
    },
    value::place::{HMIRPageID, HMIRPlaceID},
};

#[derive(Debug, Default)]
pub struct ComptimeContext {
    scopes: Scopes<ComptimeScope>,
    pub(crate) runtime_captures: Rc<Bindings>,
    slots: FxHashMap<HMIRPlaceID, ComptimeSlot>,
    function: Option<HMIRDefID>,
    pub(crate) aggregate_result: Option<HMIRTypeID>,
    // The page the places of this frame are allocated in, from the memory of the context it is installed in
    page: Option<Page>,
}

#[derive(Debug)]
pub struct ComptimeSlot {
    ty: HMIRTypeID,
    name: Option<CHLIdent>,
    state: ComptimeSlotState,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ComptimeSlotState {
    Uninitialized,
    Live,
    Invalidated,
}

impl ComptimeContext {
    pub fn new() -> Self {
        Self::default()
    }

    pub(crate) fn of(function: HMIRDefID) -> Self {
        Self {
            function: Some(function),
            ..Self::default()
        }
    }

    pub(crate) fn function(&self) -> Option<HMIRDefID> {
        self.function
    }

    pub(crate) fn install(&mut self, memory: &Rc<RefCell<Memory>>) {
        self.page.get_or_insert_with(|| Page::new(memory));
    }

    pub(crate) fn page(&self) -> HMIRPageID {
        self.page.as_ref().expect("an installed comptime context has a page").id()
    }

    pub(crate) fn unconsumed(&self, nodrop: impl Fn(HMIRTypeID) -> bool) -> Option<&ComptimeSlot> {
        self.slots
            .iter()
            .filter(|(_, slot)| slot.state == ComptimeSlotState::Live && nodrop(slot.ty))
            .min_by_key(|(region, _)| **region)
            .map(|(_, slot)| slot)
    }

    pub(crate) fn scopes(&self) -> &Scopes<ComptimeScope> {
        &self.scopes
    }

    pub(crate) fn scopes_mut(&mut self) -> &mut Scopes<ComptimeScope> {
        &mut self.scopes
    }

    pub(crate) fn yield_target(&self) -> Option<Option<HMIRTypeID>> {
        self.controls()
            .find_map(|(_, scope)| scope.yields.then_some(scope.yield_type))
    }

    pub(crate) fn inline_result(&self, body: HMIRBodyID) -> Option<HMIRTypeID> {
        self.scopes.controls().rev().find_map(|(_, scope)| {
            let (origin, ty) = scope.inline?;
            (origin == body).then_some(ty)
        })
    }

    pub(crate) fn quoting(&self) -> bool {
        self.scopes.controls().any(|(_, scope)| scope.quoted)
    }

    pub(crate) fn switch(&self) -> Option<Switch> {
        self.controls().find_map(|(_, scope)| scope.switch)
    }

    pub(crate) fn selected_case(&self) -> Option<HMIRExprID> {
        match self.switch() {
            Some(Switch::Seeking(selected)) => Some(selected),
            _ => None,
        }
    }

    pub(crate) fn activate_case(&mut self) {
        let (index, _) = self
            .controls()
            .find(|(_, scope)| scope.switch.is_some())
            .expect("a switch is open");
        self.scopes.control_mut(index).switch = Some(Switch::Active);
    }

    fn controls(&self) -> impl Iterator<Item = (usize, &ComptimeScope)> {
        self.scopes
            .controls()
            .rev()
            .take_while(|(_, scope)| !scope.quoted)
    }

    pub fn slot(&self, place: HMIRPlaceID) -> Option<&ComptimeSlot> {
        self.slots.get(&place)
    }

    pub fn slot_mut(&mut self, place: HMIRPlaceID) -> Option<&mut ComptimeSlot> {
        self.slots.get_mut(&place)
    }

    pub fn declare_slot(&mut self, place: HMIRPlaceID, ty: HMIRTypeID, name: Option<CHLIdent>) {
        let state = ComptimeSlotState::Uninitialized;
        self.slots.insert(place, ComptimeSlot { ty, name, state });
    }
}

impl ComptimeSlot {
    pub fn ty(&self) -> HMIRTypeID {
        self.ty
    }

    pub fn name(&self) -> Option<&CHLIdent> {
        self.name.as_ref()
    }

    pub fn state(&self) -> ComptimeSlotState {
        self.state
    }

    pub fn set_state(&mut self, state: ComptimeSlotState) {
        self.state = state;
    }
}

#[derive(Debug, Clone, Copy)]
pub(crate) enum Switch {
    Seeking(HMIRExprID),
    Active,
}

#[derive(Debug, Default)]
pub(crate) struct ComptimeScope {
    quoted: bool,
    inline: Option<(HMIRBodyID, HMIRTypeID)>,
    yields: bool,
    yield_type: Option<HMIRTypeID>,
    switch: Option<Switch>,
}

impl ComptimeScope {
    pub(crate) fn quoted(inline: Option<(HMIRBodyID, HMIRTypeID)>) -> Self {
        Self {
            quoted: true,
            inline,
            ..Self::default()
        }
    }

    pub(crate) fn begin_yield(&mut self, expected: Option<HMIRTypeID>) {
        self.yields = true;
        self.yield_type = expected;
    }

    pub(crate) fn begin_switch(&mut self, selected: HMIRExprID) {
        self.switch = Some(Switch::Seeking(selected));
    }
}
