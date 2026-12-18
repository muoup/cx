use chl_lmir::LMIRUnit;
use chl_log::CHLResult;
use chl_pipeline_data::{CompilerBackend, CompilerConfig};

pub(crate) fn compile(
    unit: &LMIRUnit,
    output: &str,
    config: &CompilerConfig,
) -> CHLResult<Vec<u8>> {
    match config.backend {
        CompilerBackend::Cranelift => chl_backend_cranelift::lmir_aot_codegen(unit, output, config),
        #[cfg(feature = "backend-llvm")]
        CompilerBackend::LLVM => chl_backend_llvm::lmir_aot_codegen(unit, output, config),
        #[cfg(not(feature = "backend-llvm"))]
        CompilerBackend::LLVM => panic!(
            "LLVM backend is not enabled. Please enable the `backend-llvm` feature to compile with its implementation."
        ),
    }
}
