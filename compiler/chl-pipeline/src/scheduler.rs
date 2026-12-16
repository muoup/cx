use crate::backends::{cranelift_compile, llvm_compile};
use crate::pipeline::{FailurePolicy, PipelineFailure};
use crate::{COMPILER_STACK_SIZE, pipeline_error};
use chl_hir::intrinsic_types::INTRINSIC_IMPORTS;
use chl_hir_lowering::generate_hmir;
use chl_hmir_lowering::{
    env::{HMIREnvironment, settings::HMIRSettings},
    generate_mir,
};
use chl_log::{
    CHLResult,
    catalogue::driver as catalogue,
    error::{CHLError, context::from_token_range},
};
use chl_mir_analysis::{MIRAnalysisOptions, analyze};

use chl_mir_lowering::generate_lmir;
use chl_namespace::module::{ModulePath, NamespacePath};
use chl_parsing::preparse::PreparseConfig;
use chl_parsing::{parse_ast, preparse};
use chl_pipeline_data::internal_storage::resource_path;
use chl_pipeline_data::jobs::{
    CompilationJob, CompilationJobRequirement, CompilationStep, JobQueue,
};
use chl_pipeline_data::{CompilationUnit, CompilerBackend, GlobalCompilationContext};
use chl_preparse_data::{Import, ImportPath};
use chl_tokens::{TokenIter, TokenRange};
use chl_util::format::{dump_data, dumps_enabled, with_dump_directory, with_dump_file};
use chl_util::identifier::CHLIdent;
use fs2::FileExt;
use std::io::{ErrorKind, Write};

use std::num::NonZeroUsize;
use std::panic::{AssertUnwindSafe, catch_unwind, resume_unwind};
use std::sync::mpsc;

pub(crate) fn scheduling_loop(
    context: &GlobalCompilationContext,
    queue: &mut JobQueue,
    final_step: CompilationStep,
    policy: FailurePolicy,
    mut on_start: impl FnMut(&CompilationJob),
) -> Result<(), Vec<PipelineFailure>> {
    let workers = std::thread::available_parallelism().map_or(1, NonZeroUsize::get);
    let dumps = dumps_enabled();
    let (sender, receiver) = mpsc::channel();

    std::thread::scope(|scope| {
        let mut running = 0;
        let mut failures = Vec::new();

        loop {
            let dispatching = failures.is_empty() || policy == FailurePolicy::Continue;
            while dispatching && running < workers {
                let Some(job) = queue.pop_ready(|unit| import_units_for_unit(context, unit)) else {
                    break;
                };
                context.module_db.register_unit(&job.unit);
                on_start(&job);

                let sender = sender.clone();
                std::thread::Builder::new()
                    .stack_size(COMPILER_STACK_SIZE)
                    .spawn_scoped(scope, move || {
                        let result = catch_unwind(AssertUnwindSafe(|| {
                            with_dump_directory(
                                context.config.internal_directory.clone(),
                                dumps,
                                || handle_job(context, &job),
                            )
                        }));
                        let _ = sender.send((job, result));
                    })
                    .expect("failed to spawn a compiler worker thread");
                running += 1;
            }

            if running == 0 {
                break;
            }

            let (job, result) = receiver
                .recv()
                .expect("compiler workers hold a sender until they report");
            running -= 1;

            match result {
                Ok(Ok(next_jobs)) => {
                    queue.complete_job(&job);
                    for next_job in next_jobs.into_iter().filter(|next| next.step <= final_step) {
                        queue.push_new_job(next_job);
                    }
                }
                Ok(Err(error)) => failures.push(PipelineFailure { job, error }),
                Err(payload) => resume_unwind(payload),
            }
        }

        if !failures.is_empty() {
            return Err(failures);
        }
        let stalled = std::iter::from_fn(|| queue.pop_job()).collect::<Vec<_>>();
        if let Some(job) = stalled.first() {
            let jobs = stalled
                .iter()
                .map(|job| format!("{} ({:?})", job.unit, job.step))
                .collect::<Vec<_>>()
                .join(", ");
            return Err(vec![PipelineFailure {
                job: job.clone(),
                error: pipeline_error(&catalogue::SCHEDULER_STALL, jobs),
            }]);
        }
        Ok(())
    })
}

fn resolve_import(
    context: &GlobalCompilationContext,
    importer: &CompilationUnit,
    path: &ImportPath,
) -> CHLResult<CompilationUnit> {
    let unknown_module = || {
        CHLError::new(
            catalogue::UNKNOWN_MODULE.bind(path.written.to_string()),
            from_token_range(&path.span),
        )
    };
    let packages = &context.config.packages;
    let imported = packages.locate(&path.resolved).ok_or_else(unknown_module)?;
    if !context.config.module_mode && !imported.is_builtin_lib() {
        return Err(CHLError::new(
            catalogue::SINGLE_FILE_IMPORT.bind(path.written.to_string()),
            from_token_range(&path.span),
        ));
    }

    let source = imported.module().as_path();
    match std::fs::metadata(source) {
        Ok(metadata) if metadata.is_file() => {}
        Err(error) if !matches!(error.kind(), ErrorKind::NotFound | ErrorKind::NotADirectory) => {
            return Err(CHLError::new(
                catalogue::FILE_OPERATION.bind((
                    "inspect".into(),
                    "source file".into(),
                    Some(source.display().to_string()),
                    error.to_string(),
                )),
                from_token_range(&path.span),
            ));
        }
        _ => return Err(unknown_module()),
    }

    let owner = packages.get(imported.package());
    if imported.package() != importer.package() && !owner.exports(source) {
        let package = owner
            .name
            .as_ref()
            .map(ToString::to_string)
            .unwrap_or_default();
        return Err(CHLError::new(
            catalogue::UNEXPORTED_MODULE.bind((path.written.to_string(), package)),
            from_token_range(&path.span),
        ));
    }
    Ok(imported)
}

pub fn import_units_for_unit(
    context: &GlobalCompilationContext,
    unit: &CompilationUnit,
) -> Option<Vec<CompilationUnit>> {
    context
        .module_db
        .preparse_base
        .lock()
        .get(unit.namespace())
        .map(|preparse| import_units(context, &preparse.imports).collect())
}

fn import_units<'a>(
    context: &'a GlobalCompilationContext,
    imports: &'a [Import],
) -> impl Iterator<Item = CompilationUnit> + 'a {
    imports
        .iter()
        .flat_map(|import| &import.paths)
        .filter_map(|path| context.config.packages.locate(&path.resolved))
}

fn import_from_module_path(path: ModulePath) -> Import {
    let segments = path
        .as_path()
        .components()
        .map(|component| CHLIdent::new(component.as_os_str().to_string_lossy().as_ref()))
        .collect::<Vec<_>>();
    let namespace = NamespacePath::new(segments);
    Import {
        paths: vec![ImportPath {
            written: namespace.clone(),
            resolved: namespace,
            span: TokenRange::internal(),
        }],
        alias: None,
    }
}

pub(crate) fn handle_job(
    context: &GlobalCompilationContext,
    job: &CompilationJob,
) -> CHLResult<Box<[CompilationJob]>> {
    let map_reqs_new_stage = |new_step: CompilationStep, shallow: bool| {
        let new_requirements = job
            .requirements
            .iter()
            .map(|req| {
                CompilationJobRequirement {
                    unit: req.unit.clone(),

                    // requirement for the next step of a standard job is that all imports
                    // have completed the step it has just completed
                    step: job.step,
                    shallow,
                }
            })
            .collect::<Vec<_>>();

        Ok([CompilationJob::new(
            new_requirements,
            new_step,
            job.unit.clone(),
        )]
        .into())
    };

    let result = perform_job_with_dump(context, job)?;

    match job.step {
        CompilationStep::PreParse => {
            let pp_data = context.module_db.preparse_base.get(job.unit.namespace());
            let mut new_jobs = pp_data
                .imports
                .iter()
                .flat_map(|import| &import.paths)
                .map(|path| {
                    let imported = resolve_import(context, &job.unit, path)?;
                    Ok(CompilationJob::new(
                        vec![],
                        CompilationStep::PreParse,
                        imported,
                    ))
                })
                .collect::<CHLResult<Vec<_>>>()?;

            let mut next_job = job.clone();
            next_job.step = CompilationStep::Parse;
            next_job.requirements = import_units(context, &pp_data.imports)
                .map(|import| CompilationJobRequirement {
                    unit: import,
                    step: CompilationStep::PreParse,
                    shallow: true,
                })
                .collect();
            next_job.compilation_exists =
                matches!(result, JobResult::UnchangedSinceLastCompilation);
            new_jobs.push(next_job);

            Ok(new_jobs.into())
        }
        CompilationStep::Parse => map_reqs_new_stage(CompilationStep::HMIR, false),
        CompilationStep::HMIR => map_reqs_new_stage(CompilationStep::MIR, false),
        CompilationStep::MIR => map_reqs_new_stage(CompilationStep::LMIR, true),
        CompilationStep::LMIR => map_reqs_new_stage(CompilationStep::Codegen, true),
        CompilationStep::Codegen => Ok([].into()),
    }
}

pub(crate) enum JobResult {
    StandardSuccess,

    #[allow(dead_code)]
    UnchangedSinceLastCompilation,
}

fn require_explicit_return(context: &GlobalCompilationContext, unit: &CompilationUnit) -> bool {
    context.config.require_explicit_return.unwrap_or_else(|| {
        unit.module()
            .as_path()
            .extension()
            .and_then(|extension| extension.to_str())
            != Some("c")
    })
}

fn perform_job_with_dump(
    context: &GlobalCompilationContext,
    job: &CompilationJob,
) -> CHLResult<JobResult> {
    if !dumps_enabled() {
        return perform_job(context, job);
    }
    let dump_path = resource_path(context, &job.unit, ".dump");
    if matches!(job.step, CompilationStep::PreParse) {
        std::fs::create_dir_all(dump_path.parent().unwrap()).map_err(|error| {
            pipeline_error(
                &catalogue::FILE_OPERATION,
                (
                    "create".into(),
                    "dump directory".into(),
                    Some(format!("{}", dump_path.parent().unwrap().display())),
                    format!("{}", error),
                ),
            )
        })?;
        std::fs::File::create(&dump_path).map_err(|error| {
            pipeline_error(
                &catalogue::FILE_OPERATION,
                (
                    "create".into(),
                    "dump file".into(),
                    Some(format!("{}", dump_path.display())),
                    format!("{}", error),
                ),
            )
        })?;
    }

    with_dump_file(dump_path, || perform_job(context, job))
}

pub(crate) fn perform_job(
    context: &GlobalCompilationContext,
    job: &CompilationJob,
) -> CHLResult<JobResult> {
    match job.step {
        CompilationStep::PreParse => {
            let file_path = job.unit.module().as_path().to_path_buf();
            let file_contents = std::fs::read_to_string(&file_path).map_err(|error| {
                pipeline_error(
                    &catalogue::FILE_OPERATION,
                    (
                        "read".into(),
                        "source file".into(),
                        Some(format!("{}", file_path.display())),
                        format!("{}", error),
                    ),
                )
            })?;

            // let mut hasher = DefaultHasher::new();
            // file_contents.hash(&mut hasher);

            // let current_hash = hasher.finish().to_string();
            // let previous_hash = retrieve_text(context, &job.unit, ".hash").unwrap_or_default();

            // let identical_hash = previous_hash == current_hash;
            // let object_exists =
            //     std::fs::metadata(internal_directory(context, &job.unit).with_extension("o"))
            //         .is_ok();

            // store_text(context, &job.unit, ".hash", &current_hash);

            let package = context.config.packages.get(job.unit.package());
            let lexer_options = chl_lexer::LexerOptions {
                freestanding: context.config.flags.freestanding,
                nostdinc: context.config.flags.nostdinc,
            };
            let tokens = chl_lexer::lex_with_context(
                file_contents.as_str(),
                &file_path,
                &package.lexer_includes(&file_path),
                &package.defines,
                lexer_options,
            )?;

            let preparse_config = PreparseConfig {
                module_mode: context.config.module_mode,
                scope: context.config.packages.scope(job.unit.package()),
            };
            let mut output = preparse(
                &preparse_config,
                TokenIter::new(&tokens, file_path.clone()),
                file_path.to_string_lossy().into_owned(),
                job.unit.namespace().clone(),
            )?;

            if !job.unit.is_core_lib() {
                output.imports.extend(
                    INTRINSIC_IMPORTS
                        .iter()
                        .map(|s| import_from_module_path(ModulePath::from_source_path(s))),
                );
            }
            context
                .module_db
                .preparse_registry
                .insert_module(output.module_symbols.clone());
            context
                .module_db
                .lex_tokens
                .insert(job.unit.namespace().clone(), tokens.into_boxed_slice());
            context
                .module_db
                .preparse_base
                .insert(job.unit.namespace().clone(), output);

            return Ok(JobResult::StandardSuccess);

            // FIXME: Cached compilation artifacts aren't currently supported.

            // return if identical_hash && object_exists {
            //     Some(JobResult::UnchangedSinceLastCompilation)
            // } else {
            //     Some(JobResult::StandardSuccess)
            // };
        }

        CompilationStep::Parse => {
            let pp_data = context.module_db.preparse_base.get(job.unit.namespace());
            let lexemes = context.module_db.lex_tokens.get(job.unit.namespace());

            let parsed_ast = parse_ast(
                TokenIter::new(&lexemes, job.unit.module().as_path().to_path_buf()),
                pp_data.as_ref(),
                &context.module_db.preparse_registry,
            )?;

            if !job.unit.is_builtin_lib() || context.config.verbose {
                dump_data(&parsed_ast);
            }

            context
                .module_db
                .hir
                .insert(job.unit.namespace().clone(), parsed_ast);
        }

        CompilationStep::HMIR => {
            let hir = context.module_db.hir.get(job.unit.namespace());

            let hmir = generate_hmir(
                hir.as_ref(),
                context.module_db.hmir.allocate(),
                job.unit.namespace().clone(),
            )?;

            if !job.unit.is_builtin_lib() || context.config.verbose {
                dump_data(&hmir);
            }

            context.module_db.hmir.insert(hmir);
        }

        CompilationStep::MIR => {
            let hmir = context
                .module_db
                .hmir
                .get(job.unit.namespace())
                .expect("HMIR unit not found for its compilation unit");
            let settings = HMIRSettings::new(context.config.architecture.clone())
                .with_explicit_return(require_explicit_return(context, &job.unit))
                .with_assertions(!context.config.unsafe_flags.no_assert)
                .with_c_interface(
                    context
                        .config
                        .header_modules
                        .contains(job.unit.module().as_path()),
                )
                .with_lsp_data(context.lsp_data.as_ref());

            let mut env = HMIREnvironment::new(&context.module_db, hmir.as_ref(), settings);
            generate_mir(hmir.as_ref(), &mut env)?;
            let mir = env.finish();

            if !job.unit.is_builtin_lib() || context.config.verbose {
                dump_data(&mir);
            }

            if !context.config.unsafe_flags.no_analysis {
                analyze(&mir, MIRAnalysisOptions::default())?;
            }

            context
                .module_db
                .mir
                .insert(job.unit.namespace().clone(), mir);
        }

        CompilationStep::LMIR => {
            let mir = context.module_db.mir.take(job.unit.namespace());
            let module = job.unit.module().as_path();
            if context.config.header_modules.contains(module) {
                let header = chl_c_header::generate_header(&mir);
                context
                    .headers
                    .lock()
                    .expect("Deadlock on headers mutex")
                    .insert(module.to_path_buf(), header);
            }
            let lmir = generate_lmir(&mir)?;

            if !job.unit.is_builtin_lib() || context.config.verbose {
                dump_data(&lmir);
            }

            context
                .module_db
                .lmir
                .insert(job.unit.namespace().clone(), lmir);
        }

        CompilationStep::Codegen => {
            let lmir = context.module_db.lmir.take(job.unit.namespace());
            let internal_directory = resource_path(context, &job.unit, ".o");
            if let Some(parent) = internal_directory.parent() {
                std::fs::create_dir_all(parent).map_err(|error| {
                    pipeline_error(
                        &catalogue::FILE_OPERATION,
                        (
                            "create".into(),
                            "object directory".into(),
                            Some(format!("{}", parent.display())),
                            format!("{}", error),
                        ),
                    )
                })?;
            }
            let internal_directory_str = internal_directory.to_str().ok_or(pipeline_error(
                &catalogue::PATH_ENCODING,
                "internal directory".into(),
            ))?;

            let buffer = match context.config.backend {
                CompilerBackend::LLVM => llvm_compile(
                    &lmir,
                    internal_directory_str,
                    context.config.optimization_level,
                ),
                CompilerBackend::Cranelift => cranelift_compile(&lmir, internal_directory_str),
            }?;

            let mut file =
                std::fs::File::create(&internal_directory).expect("Failed to create object file");

            file.lock_exclusive()
                .expect("Failed to lock object file for writing");
            file.write_all(&buffer)
                .expect("Failed to write object file");

            context
                .linking_files
                .lock()
                .expect("Deadlock on linking files mutex")
                .insert(internal_directory);
        }
    }

    Ok(JobResult::StandardSuccess)
}
