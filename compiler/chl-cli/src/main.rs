mod args;
mod build;
mod doc;
mod help;
mod init;
mod log;

use crate::log::error;
use args::Command;
use chl_log::{error::write_bug_report_notes, CHLResult};
use chl_pipeline::{compile, link_object_files, COMPILER_STACK_SIZE};
use chl_lexer::IncludeRoot;
use chl_pipeline_data::package::{PackageId, Packages};
use chl_pipeline_data::{ArchitectureConfig, CompilationMode, CompilerConfig};
use std::io::{IsTerminal, Write};
use std::path::{Path, PathBuf};
use std::process::ExitCode;

use crate::{
    build::{build_project, run_project},
    init::init_project,
};

fn setup_internal_directory(working_directory: &Path) -> CHLResult<PathBuf> {
    let internal_directory = working_directory.join(".internal");
    std::fs::create_dir_all(&internal_directory).map_err(|err| {
        error(
            format!("failed to create {}: {err}", internal_directory.display()),
            None,
        )
    })?;
    let legacy_dump = internal_directory.join("compiler-dump.data");
    if legacy_dump.exists() {
        std::fs::remove_file(&legacy_dump).map_err(|err| {
            error(
                format!("failed to remove {}: {err}", legacy_dump.display()),
                None,
            )
        })?;
    }
    Ok(internal_directory)
}

fn resolve_invocation_path(invocation_directory: &Path, path: impl Into<PathBuf>) -> PathBuf {
    let path = path.into();
    if path.is_absolute() {
        path
    } else {
        invocation_directory.join(path)
    }
}

fn default_object_output(invocation_directory: &Path, input_file: &str) -> PathBuf {
    let stem = Path::new(input_file)
        .file_stem()
        .and_then(|stem| stem.to_str())
        .unwrap_or("a");
    invocation_directory.join(format!("{stem}.o"))
}

fn intermediate_object_output(
    internal_directory: &Path,
    index: usize,
    input_file: &str,
) -> PathBuf {
    let stem = Path::new(input_file)
        .file_stem()
        .and_then(|stem| stem.to_str())
        .unwrap_or("a");
    internal_directory
        .join("objects")
        .join(format!("{index}-{stem}.o"))
}

fn compiler_config_with_dirs(
    args: &args::FileArgs,
    output: PathBuf,
    mode: CompilationMode,
    working_directory: PathBuf,
    internal_directory: PathBuf,
) -> (CompilerConfig, PackageId) {
    let includes = args
        .include_dirs
        .iter()
        .map(|path| IncludeRoot::directory(resolve_invocation_path(&working_directory, path), None))
        .collect();
    let core_adapter_path = args.core_adapter.and_then(|adapter| adapter.builtin_path());
    let (packages, package) = Packages::standalone(
        working_directory,
        includes,
        args.predefined_macros.clone(),
        core_adapter_path,
    );

    let config = CompilerConfig {
        architecture: ArchitectureConfig::native().with_codegen(args.flags.codegen_options()),
        backend: args.backend,
        optimization_level: args.optimization_level,
        output,
        unsafe_flags: args.unsafe_flags,
        verbose: args.verbose,
        dump: args.dump,
        internal_directory,
        packages,
        compilation_mode: mode,
        require_explicit_return: args.require_explicit_return,

        module_mode: false,
        record_lsp_data: false,
        link_entries: vec![],
        native_objects: vec![],
        header_modules: Default::default(),
        core_adapter: args.core_adapter,
        flags: args.flags.clone(),
    };
    (config, package)
}

fn run_file_mode(args: args::FileArgs) -> CHLResult<()> {
    let invocation_directory = std::env::current_dir()
        .map_err(|err| error(format!("failed to get current directory: {err}"), None))?;

    if args.compile_only {
        let internal_directory = setup_internal_directory(&invocation_directory)?;
        for input_file in &args.input_files {
            let output = args
                .output_file
                .as_ref()
                .map(|output| resolve_invocation_path(&invocation_directory, output))
                .unwrap_or_else(|| default_object_output(&invocation_directory, input_file));
            let (config, package) = compiler_config_with_dirs(
                &args,
                output,
                CompilationMode::Object,
                invocation_directory.clone(),
                internal_directory.clone(),
            );
            compile(config, package, &[resolve_invocation_path(&invocation_directory, input_file)])?;
        }
        return Ok(());
    }

    let output = args
        .output_file
        .as_ref()
        .map(|output| resolve_invocation_path(&invocation_directory, output))
        .unwrap_or_else(|| invocation_directory.join("a.out"));

    if args.input_files.len() == 1 {
        let internal_directory = setup_internal_directory(&invocation_directory)?;
        let (config, package) = compiler_config_with_dirs(
            &args,
            output,
            CompilationMode::Executable,
            invocation_directory.clone(),
            internal_directory,
        );
        compile(config, package, &[resolve_invocation_path(&invocation_directory, &args.input_files[0])])?;
        return Ok(());
    }

    let working_directory = invocation_directory.clone();
    let internal_directory = setup_internal_directory(&working_directory)?;
    let mut object_files = Vec::with_capacity(args.input_files.len());

    for (index, input_file) in args.input_files.iter().enumerate() {
        let object_output = intermediate_object_output(&internal_directory, index, input_file);
        let (config, package) = compiler_config_with_dirs(
            &args,
            object_output.clone(),
            CompilationMode::Object,
            working_directory.clone(),
            internal_directory.clone(),
        );

        compile(config, package, &[resolve_invocation_path(&working_directory, input_file)])?;
        object_files.push(object_output);
    }

    link_object_files(&output, &object_files, args.flags.nostdlib)?;

    Ok(())
}

fn execute(command: Command) -> CHLResult<ExitCode> {
    match command {
        Command::Help(topic) => help::dispatch(topic),
        Command::Version => help::print_version(),
        Command::CompileFile(args) => run_file_mode(args)?,
        Command::Build(args) => {
            build_project(args, help::Topic::Build)?;
        }
        Command::Run(args) => return run_project(args),
        Command::Init(args) => init_project(args)?,
        Command::Doc(args) => doc::document(args)?,
    }
    Ok(ExitCode::SUCCESS)
}

fn report_panic(info: &std::panic::PanicHookInfo<'_>) {
    let mut stderr = std::io::stderr().lock();
    if stderr.is_terminal() {
        let _ = write!(stderr, "\r\x1b[2K");
    }
    let payload = info.payload();
    let message = payload
        .downcast_ref::<&str>()
        .copied()
        .or_else(|| payload.downcast_ref::<String>().map(String::as_str))
        .unwrap_or("unknown panic");
    let _ = writeln!(stderr, "error: internal compiler error: {message}");
    if let Some(location) = info.location() {
        let _ = writeln!(stderr, "note: panicked at {location}");
    }
    let _ = write_bug_report_notes(&mut stderr);
    let backtrace = std::backtrace::Backtrace::capture();
    if backtrace.status() == std::backtrace::BacktraceStatus::Captured {
        let _ = writeln!(stderr, "\n{backtrace}");
    } else {
        let _ = writeln!(stderr, "note: run with `RUST_BACKTRACE=1` to include a backtrace");
    }
}

fn run(command: Command) -> ExitCode {
    match execute(command) {
        Ok(status) => status,
        Err(err) => {
            let _ = err.print();
            ExitCode::FAILURE
        }
    }
}

fn main() -> ExitCode {
    std::panic::set_hook(Box::new(report_panic));
    let command = match args::parse_args(std::env::args().skip(1)) {
        Ok(command) => command,
        Err(err) => {
            let _ = err.print();
            return ExitCode::from(2);
        }
    };
    let compiler = std::thread::Builder::new()
        .name("chl".into())
        .stack_size(COMPILER_STACK_SIZE)
        .spawn(move || run(command))
        .expect("failed to spawn the compiler thread");
    compiler.join().unwrap_or(ExitCode::from(101))
}
