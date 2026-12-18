use rustc_hash::FxHashMap;
use std::{cell::OnceCell, collections::VecDeque, rc::Rc};

use chl_hmir::{HMIRDefID, ty::HMIRTypeID};
use chl_log::error::{CHLError, frame::CHLCallFrame};
use chl_mir::MIRFunctionID;

use crate::value::immediate::{HMIRImmediate, ReifyBody};

/// Something the unit has to generate, as whatever refers to it asks for it
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum Generation {
    /// The function or global that a definition declares
    Definition(HMIRDefID),
    /// A function definition completed with the arguments of its comptime parameters, in their order
    Template {
        def: HMIRDefID,
        comptime_bindings: Vec<HMIRImmediate>,
    },
    /// The function constructing a variant of a tagged union from its payload
    Constructor {
        ty: HMIRTypeID,
        variant: usize,
    },
    Reify {
        ty: HMIRTypeID,
        body: ReifyBody,
    },
}

#[derive(Debug, Default, Clone)]
pub struct CallTrace(Option<Rc<Call>>);

#[derive(Debug)]
pub struct Call {
    parent: CallTrace,
    pub frame: OnceCell<CHLCallFrame>,
}

impl CallTrace {
    pub fn enter(&mut self) {
        let parent = std::mem::take(self);
        self.0 = Some(Rc::new(Call {
            parent,
            frame: OnceCell::new(),
        }));
    }

    pub fn leave(&mut self) -> Option<Rc<Call>> {
        let call = self.0.take().expect("a call was entered");
        *self = call.parent.clone();
        (Rc::strong_count(&call) > 1).then_some(call)
    }

    pub fn annotate(&self, mut error: CHLError) -> CHLError {
        let mut trace = self;
        while let Some(call) = &trace.0 {
            if let Some(frame) = call.frame.get() {
                error = error.with_frame(frame.clone());
            }
            trace = &call.parent;
        }
        error
    }
}

///
/// Tracks what the unit has to generate. Each generation is requested at most once, and is generated only after
/// the definition being lowered at the time of the request has finished.
///
#[derive(Debug, Default)]
pub struct GenerationQueue {
    requested: FxHashMap<Generation, Option<MIRFunctionID>>,
    pending: VecDeque<(Generation, CallTrace)>,
    pub trace: CallTrace,
}

impl GenerationQueue {
    pub fn new() -> Self {
        Self::default()
    }

    // 'function' is the function declared for the generation, where no definition declares it
    pub fn request(&mut self, generation: Generation, function: Option<MIRFunctionID>) {
        if !self.requested.contains_key(&generation) {
            self.requested.insert(generation.clone(), function);
            self.pending.push_back((generation, self.trace.clone()));
        }
    }

    pub fn requested_count(&self) -> usize {
        self.requested.len()
    }

    pub fn function(&self, generation: &Generation) -> Option<MIRFunctionID> {
        self.requested.get(generation).copied().flatten()
    }

    pub fn next(&mut self) -> Option<Generation> {
        let (generation, trace) = self.pending.pop_front()?;
        self.trace = trace;
        Some(generation)
    }
}
