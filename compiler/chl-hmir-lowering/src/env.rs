pub(crate) mod function;
pub(crate) mod generation;
pub(crate) mod module;
pub(crate) mod resolver;
pub mod symbols;

use chl_hmir::{
    HMIRUnit,
    ty::{HMIRType, HMIRTypeID, HMIRTypeKind, HMIRUndefined, context::HMIRTypeContext},
};
use chl_lsp_data::{LspDatabase, LspRecorder};
use chl_mir::MIRUnit;
use chl_pipeline_data::{CompilationUnit, GlobalCompilationContext};
use chl_compile_config::{ArchitectureConfig, CompilerConfig};

use crate::env::{
    generation::GenerationQueue, module::MIRModuleBuilder, resolver::HMIRResolver,
    symbols::HMIRSymbolEnv,
};

#[derive(Debug)]
pub struct HMIREnvironment<'global, 'hmir> {
    pub(crate) config: &'global CompilerConfig,
    pub(crate) c_interface: bool,
    recorder: Option<LspRecorder<'global>>,
    
    module: MIRModuleBuilder,
    symbols: HMIRSymbolEnv<'global, 'hmir>,
    resolver: HMIRResolver,
    generation: GenerationQueue,   
}

impl<'global, 'hmir> HMIREnvironment<'global, 'hmir> {
    pub fn new(
        global: &'global GlobalCompilationContext,
        source: &CompilationUnit,
        unit: &'hmir HMIRUnit,
    ) -> Self {
        let config = &global.config.compiler;
        Self {
            config,
            c_interface: global.config.header_modules.contains(source.module().as_path()),
            module: MIRModuleBuilder::new(config.architecture.clone()),
            symbols: HMIRSymbolEnv::new(&global.module_db.hmir, unit),
            resolver: HMIRResolver::new(),
            generation: GenerationQueue::new(),
            recorder: global.lsp_data.as_ref().map(LspDatabase::recorder),
        }
    }

    // Equivalent types are interchangeable views of one value, so they may differ in constness but never in the
    // ownership obligations of their move semantics, at any depth
    pub fn same_type(&self, a: HMIRTypeID, b: HMIRTypeID) -> bool {
        if self.traits(a).move_semantics != self.traits(b).move_semantics {
            return false;
        }

        let (a, b) = (self.underlying(a), self.underlying(b));
        if self.underlying(self.resolver.types.identity(a))
            == self.underlying(self.resolver.types.identity(b))
        {
            return true;
        }

        if self.strong_id(a).is_some() || self.strong_id(b).is_some() {
            return false;
        }

        match (self.resolve_kind(a), self.resolve_kind(b)) {
            (
                HMIRTypeKind::PointerTo { inner: a, kind: ak },
                HMIRTypeKind::PointerTo { inner: b, kind: bk },
            ) => ak == bk && self.same_type(*a, *b),
            (HMIRTypeKind::Staged(a, x), HMIRTypeKind::Staged(b, y)) => x == y && self.same_type(*a, *b),
            (
                HMIRTypeKind::Undefined(HMIRUndefined::Array { element: a }),
                HMIRTypeKind::Undefined(HMIRUndefined::Array { element: b }),
            ) => self.same_type(*a, *b),
            (
                HMIRTypeKind::ReferenceTo {
                    inner: a,
                    bitfield: a_bitfield,
                    unaligned: a_unaligned,
                },
                HMIRTypeKind::ReferenceTo {
                    inner: b,
                    bitfield: b_bitfield,
                    unaligned: b_unaligned,
                },
            ) => a_bitfield == b_bitfield && a_unaligned == b_unaligned && self.same_type(*a, *b),

            (
                HMIRTypeKind::Array {
                    element: a,
                    length: a_length,
                },
                HMIRTypeKind::Array {
                    element: b,
                    length: b_length,
                },
            ) => a_length == b_length && self.same_type(*a, *b),

            (HMIRTypeKind::Function { signature: a, .. }, HMIRTypeKind::Function { signature: b, .. }) => {
                a.is_variadic() == b.is_variadic()
                    && a.params().len() == b.params().len()
                    && a.params()
                        .iter()
                        .zip(b.params())
                        .all(|(a, b)| self.same_type(*a.ty(), *b.ty()))
                    && self.same_type(*a.return_type(), *b.return_type())
            }

            _ => false,
        }
    }

    pub fn module(&self) -> &MIRModuleBuilder {
        &self.module
    }

    pub fn module_mut(&mut self) -> &mut MIRModuleBuilder {
        &mut self.module
    }

    pub fn symbols(&self) -> &HMIRSymbolEnv<'global, 'hmir> {
        &self.symbols
    }

    pub fn symbols_mut(&mut self) -> &mut HMIRSymbolEnv<'global, 'hmir> {
        &mut self.symbols
    }

    #[allow(private_interfaces)]
    pub fn resolver(&self) -> &HMIRResolver {
        &self.resolver
    }

    #[allow(private_interfaces)]
    pub fn resolver_mut(&mut self) -> &mut HMIRResolver {
        &mut self.resolver
    }

    pub fn generation(&self) -> &GenerationQueue {
        &self.generation
    }

    pub fn generation_mut(&mut self) -> &mut GenerationQueue {
        &mut self.generation
    }

    pub(crate) fn lsp(&self) -> Option<&LspRecorder<'global>> {
        self.recorder.as_ref()
    }

    pub(crate) fn lsp_mut(&mut self) -> Option<&mut LspRecorder<'global>> {
        self.recorder.as_mut()
    }

    pub fn finish(self) -> MIRUnit {
        self.module.finish()
    }
}

impl HMIRTypeContext for HMIREnvironment<'_, '_> {
    fn architecture(&self) -> &ArchitectureConfig {
        &self.config.architecture
    }

    fn resolve_type_id(&self, id: HMIRTypeID) -> &HMIRType {
        self.resolver.types.get(id)
    }
}
