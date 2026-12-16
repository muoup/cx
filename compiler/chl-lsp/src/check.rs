use crate::diagnostics;
use crate::index::{self, FileIndex};
use crate::position::SourceCache;
use crate::project::ProjectSettings;
use chl_pipeline::pipeline::{FailurePolicy, Pipeline};
use chl_pipeline_data::jobs::CompilationStep;
use chl_pipeline_data::{
    ArchitectureConfig, CompilationMode, CompilerBackend, CompilerConfig,
    GlobalCompilationContext, OptimizationLevel, UnsafeFlags,
};
use rustc_hash::{FxHashMap, FxHashSet};
use std::path::Path;
use tower_lsp::lsp_types::{Diagnostic, Url};

pub struct CheckReport {
    pub diagnostics: FxHashMap<Url, Vec<Diagnostic>>,
    pub checked_files: FxHashSet<Url>,
    pub index: FxHashMap<Url, FileIndex>,
}

pub fn check(file_path: &Path, project: &ProjectSettings) -> CheckReport {
    let (packages, unit) = project.unit(file_path);
    let context = GlobalCompilationContext::new(CompilerConfig {
        architecture: ArchitectureConfig::native(),
        backend: CompilerBackend::Cranelift,
        optimization_level: OptimizationLevel::O0,
        require_explicit_return: None,
        output: project.root.join("chl-lsp-output"),

        module_mode: true,
        record_lsp_data: true,
        unsafe_flags: UnsafeFlags::default(),
        verbose: false,
        dump: false,

        packages,
        internal_directory: project.root.join(".internal").join("chl-lsp"),
        compilation_mode: CompilationMode::Executable,

        link_entries: vec![],
        native_objects: vec![],
        header_modules: Default::default(),
        core_adapter: None,
        flags: Default::default(),
    });

    let mut checked_files = FxHashSet::default();
    let failures = Pipeline::new(&context, CompilationStep::MIR)
        .policy(FailurePolicy::Continue)
        .run([unit], |job| {
            if let Ok(uri) = Url::from_file_path(job.unit.module().as_path()) {
                checked_files.insert(uri);
            }
        })
        .err()
        .unwrap_or_default();

    let mut sources = SourceCache::default();
    CheckReport {
        diagnostics: diagnostics::from_failures(&failures, &mut sources),
        checked_files,
        index: index::build::from_context(&context, &mut sources),
    }
}
