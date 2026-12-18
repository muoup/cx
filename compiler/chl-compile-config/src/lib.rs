mod architecture;
mod flags;
mod strict;

pub use architecture::ArchitectureConfig;
pub use flags::{CodeModel, CompilationFlags, RelocModel, parse_code_model, parse_reloc_model};
pub use strict::StrictFlags;

#[derive(Debug, Clone)]
pub struct CompilerConfig {
    pub architecture: ArchitectureConfig,
    pub backend: CompilerBackend,
    pub optimization_level: OptimizationLevel,
    pub flags: CompilationFlags,
    pub strict_flags: StrictFlags,
    pub unsafe_flags: UnsafeFlags,
}

impl CompilerConfig {
    pub fn new(backend: CompilerBackend) -> Self {
        Self {
            architecture: ArchitectureConfig::native(),
            backend,
            optimization_level: OptimizationLevel::default(),
            flags: CompilationFlags::default(),
            strict_flags: StrictFlags::default(),
            unsafe_flags: UnsafeFlags::default(),
        }
    }
}

#[derive(Debug, Default, Clone, Copy)]
pub struct UnsafeFlags {
    pub no_assert: bool,
    pub no_analysis: bool,
}

#[derive(Default, Debug, Copy, Clone, Hash)]
pub enum OptimizationLevel {
    #[default]
    O0,
    O1,
    O2,
    O3,
    Osize,
    Ofast,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum CompilerBackend {
    Cranelift,
    LLVM,
}
