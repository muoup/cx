use std::{
    cell::{Cell, RefCell},
    mem,
    rc::Rc,
};

use chl_hmir::{
    HMIRFnSignature, HMIRFunctionStage, HMIRUnitID, body::HMIRLocalID, expr::HMIRExprID,
    ty::HMIRTypeID,
};
use chl_log::{CHLResult, catalogue::mir};
use chl_tokens::TokenRange;
use chl_util::dense_id;

pub mod comptime;
pub mod expectation;
pub(crate) mod memory;
pub mod runtime;
pub(crate) mod scope;

use self::memory::Memory;
use crate::{
    env::{HMIREnvironment, function::scope::Bindings, symbols::HMIRUnitHandle},
    log::hmir_error,
    value::HMIRValue,
};

pub use self::{
    comptime::ComptimeContext,
    expectation::{Expectations, Permission},
    runtime::RuntimeContext,
};

thread_local! {
    static NEXT_EVALUATION: Cell<usize> = const { Cell::new(0) };
}
dense_id!(EvaluationID, "ev.");

impl EvaluationID {
    pub fn fresh() -> Self {
        NEXT_EVALUATION.with(|next| {
            let id = next.get();
            next.set(id + 1);
            EvaluationID(id)
        })
    }
}

#[derive(Debug)]
pub struct LocalLoweringContext<'env, 'global, 'hmir> {
    env: &'env mut HMIREnvironment<'global, 'hmir>,

    source: HMIRUnitID,
    evaluation: EvaluationID,
    nominal_scope: Option<HMIRTypeID>,

    signature: Option<&'env HMIRFnSignature<HMIRExprID>>,
    // REVIEW: Unclear why 'signature' uses the expr form here so we need to track this
    return_type: Option<HMIRTypeID>,

    context: FnContext,
    expectations: Expectations,
    memory: Rc<RefCell<Memory>>,

    // REVIEW: I don't think this should be unconditionally tracked here
    call_depth: usize,
}

#[derive(Debug)]
pub enum FnContext {
    Runtime(Box<RuntimeContext>),
    Comptime(ComptimeContext),
}

impl<'env, 'global, 'hmir> LocalLoweringContext<'env, 'global, 'hmir> {
    pub fn new(
        env: &'env mut HMIREnvironment<'global, 'hmir>,
        signature: Option<&'env HMIRFnSignature<HMIRExprID>>,
        context: FnContext,
    ) -> Self {
        Self::within(env, signature, context, Rc::default())
    }

    fn within(
        env: &'env mut HMIREnvironment<'global, 'hmir>,
        signature: Option<&'env HMIRFnSignature<HMIRExprID>>,
        mut context: FnContext,
        memory: Rc<RefCell<Memory>>,
    ) -> Self {
        // A comptime context may stage a runtime signature, as prototype resolution does
        if let Some(signature) = signature {
            assert!(
                context.stage() == HMIRFunctionStage::Comptime
                    || signature.stage() == HMIRFunctionStage::Runtime,
                "comptime signature evaluated in a runtime context"
            );
        }

        if let FnContext::Comptime(comptime) = &mut context {
            comptime.install(&memory);
        }
        let source = env.symbols().local_unit().id();
        Self {
            source,
            return_type: None,
            call_depth: 0,
            env,
            signature,
            context,
            evaluation: EvaluationID::fresh(),
            nominal_scope: None,
            memory,
            expectations: Expectations::new(match signature {
                Some(signature) if signature.contract().is_safe() => Permission::Safe,
                _ => Permission::Nonsafe,
            }),
        }
    }

    pub fn child<'parent>(
        &'parent mut self,
        signature: Option<&'parent HMIRFnSignature<HMIRExprID>>,
        context: FnContext,
        evaluation: Option<EvaluationID>,
    ) -> LocalLoweringContext<'parent, 'global, 'hmir> {
        let memory = Rc::clone(&self.memory);
        let mut child = LocalLoweringContext::within(&mut *self.env, signature, context, memory);
        if let Some(evaluation) = evaluation {
            child.evaluation = evaluation;
            child.expectations = self.expectations;
        }
        child.source = self.source;
        child.nominal_scope = self.nominal_scope;
        child.return_type = self.return_type;
        child.call_depth = self.call_depth;
        child
    }

    pub(crate) fn enter_call(&mut self, span: &TokenRange) -> CHLResult<()> {
        const LIMIT: usize = 64;
        if self.call_depth >= LIMIT {
            return Err(hmir_error(span, &mir::COMPTIME_CALL_DEPTH, LIMIT));
        }
        self.call_depth += 1;
        Ok(())
    }

    pub fn sourced(mut self, source: HMIRUnitID) -> Self {
        self.source = source;
        self
    }

    pub fn source(&self) -> HMIRUnitID {
        self.source
    }

    pub(crate) fn without_signature<R>(&mut self, scoped: impl FnOnce(&mut Self) -> R) -> R {
        let signature = self.signature.take();
        let return_type = self.return_type.take();
        let result = scoped(self);
        self.signature = signature;
        self.return_type = return_type;
        result
    }

    pub(crate) fn relocated<R>(
        &mut self,
        source: HMIRUnitID,
        scoped: impl FnOnce(&mut Self) -> R,
    ) -> R {
        let outer = mem::replace(&mut self.source, source);
        let result = scoped(self);
        self.source = outer;
        result
    }

    pub(crate) fn unit(&mut self, source: HMIRUnitID) -> HMIRUnitHandle<'hmir> {
        self.env
            .symbols_mut()
            .owner(source)
            .expect("an evaluated source unit is loaded")
    }

    pub fn return_type(&self) -> Option<HMIRTypeID> {
        self.return_type
    }

    pub fn with_return_type(mut self, ty: HMIRTypeID) -> Self {
        self.return_type = Some(ty);
        self
    }

    pub fn env(&self) -> &HMIREnvironment<'global, 'hmir> {
        self.env
    }

    pub fn env_mut(&mut self) -> &mut HMIREnvironment<'global, 'hmir> {
        self.env
    }

    pub fn signature(&self) -> Option<&'env HMIRFnSignature<HMIRExprID>> {
        self.signature
    }

    pub fn context(&self) -> &FnContext {
        &self.context
    }

    pub fn context_mut(&mut self) -> &mut FnContext {
        &mut self.context
    }

    pub fn runtime(&self) -> &RuntimeContext {
        match self.context() {
            FnContext::Runtime(context) => context,
            FnContext::Comptime(_) => {
                unreachable!("runtime context requested in a comptime context")
            }
        }
    }

    pub fn runtime_mut(&mut self) -> &mut RuntimeContext {
        match self.context_mut() {
            FnContext::Runtime(context) => context,
            FnContext::Comptime(_) => {
                unreachable!("runtime context requested in a comptime context")
            }
        }
    }

    pub fn comptime(&self) -> &ComptimeContext {
        match self.context() {
            FnContext::Runtime(_) => {
                unreachable!("comptime context requested in a runtime context")
            }
            FnContext::Comptime(context) => context,
        }
    }

    pub fn comptime_mut(&mut self) -> &mut ComptimeContext {
        match self.context_mut() {
            FnContext::Runtime(_) => {
                unreachable!("comptime context requested in a runtime context")
            }
            FnContext::Comptime(context) => context,
        }
    }

    pub fn is_runtime(&self) -> bool {
        matches!(self.context, FnContext::Runtime(_))
    }

    pub fn is_comptime(&self) -> bool {
        matches!(self.context, FnContext::Comptime(_))
    }

    pub fn is_emitting(&self) -> bool {
        matches!(&self.context, FnContext::Runtime(runtime) if runtime.is_emitting())
    }

    pub fn detached_from_comptime(&self) -> bool {
        matches!(&self.context, FnContext::Runtime(runtime) if runtime.is_from_comptime())
    }

    pub fn nominal_scope(&self) -> Option<HMIRTypeID> {
        self.nominal_scope
    }

    pub fn set_nominal_scope(&mut self, scope: HMIRTypeID) {
        self.nominal_scope = Some(scope);
    }

    pub fn evaluation(&self) -> EvaluationID {
        self.evaluation
    }

    pub fn expectations(&self) -> Expectations {
        self.expectations
    }

    pub fn set_expectations(&mut self, expectations: Expectations) {
        self.expectations = expectations;
    }

    pub fn with_expectations<R>(
        &mut self,
        expectations: Expectations,
        scoped: impl FnOnce(&mut Self) -> R,
    ) -> R {
        let outer = mem::replace(&mut self.expectations, expectations);
        let result = scoped(self);
        self.expectations = outer;
        result
    }

    pub fn into_context(self) -> FnContext {
        self.context
    }

    pub fn into_runtime(self) -> RuntimeContext {
        match self.context {
            FnContext::Runtime(context) => *context,
            FnContext::Comptime(_) => {
                unreachable!("runtime context requested in a comptime context")
            }
        }
    }

    pub fn into_comptime(self) -> ComptimeContext {
        match self.context {
            FnContext::Runtime(_) => {
                unreachable!("comptime context requested in a runtime context")
            }
            FnContext::Comptime(context) => context,
        }
    }

    pub fn remove_local(&mut self, id: HMIRLocalID) {
        match &mut self.context {
            FnContext::Runtime(context) => context.scopes_mut().remove(id),
            FnContext::Comptime(context) => context.scopes_mut().remove(id),
        };
    }

    pub fn get_local(&self, id: &HMIRLocalID) -> Option<&HMIRValue> {
        match &self.context {
            FnContext::Runtime(context) => context.scopes().local(*id),
            FnContext::Comptime(context) => context.scopes().local(*id),
        }
    }

    pub(crate) fn visible_locals(&self) -> Bindings {
        match &self.context {
            FnContext::Runtime(context) => context.scopes().visible(),
            FnContext::Comptime(context) => context.scopes().visible(),
        }
    }
}

impl FnContext {
    pub fn stage(&self) -> HMIRFunctionStage {
        match self {
            Self::Runtime(_) => HMIRFunctionStage::Runtime,
            Self::Comptime(_) => HMIRFunctionStage::Comptime,
        }
    }
}
