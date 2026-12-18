mod compilation;
mod format;
mod process;
mod project;
mod project_build;
mod reference;

pub use compilation::{
    compile_file, compile_file_at, compiler_config, CompilationFailure,
    CompilationResult, TestTempDir,
};
pub use chl_pipeline_data::config::LinkEntry;
pub use chl_pipeline_data::{
    ArchitectureConfig, BuildConfig, CompilationMode, CompilerBackend, CompilerConfig, OptimizationLevel,
};
pub use format::{expected_stdout, parse_file, FormatError, StdoutExpectation, TestSpec};
pub use process::{run_binary, run_command, ExecutionResult};
pub use project::ProjectBinary;
pub use project_build::{build_project, FfiLibArtifact, ProjectBuild};
pub use reference::ReferenceCompiler;

pub fn assert_stdout(expected: &str, actual: &str, label: &str) -> Result<(), String> {
    if expected == actual {
        return Ok(());
    }

    Err(format!(
        "{label} stdout mismatch:\nexpected:\n{expected:?}\nactual:\n{actual:?}"
    ))
}

pub fn backend_name(backend: CompilerBackend) -> &'static str {
    match backend {
        CompilerBackend::Cranelift => "cranelift",
        CompilerBackend::LLVM => "llvm",
    }
}
