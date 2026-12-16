use crate::log::error;
use chl_log::CHLResult;

use chl_pipeline_data::config::{parse_code_model, parse_reloc_model, CompilationFlags, CoreAdapter};
use chl_pipeline_data::{CompilerBackend, OptimizationLevel, UnsafeFlags};

use crate::help::{self, Topic};

#[derive(Debug)]
pub enum Command {
    Help(Topic),
    Version,
    /// Legacy single-file mode: chl <file.chl> [options]
    CompileFile(FileArgs),
    /// Project build mode: chl build [target] [options]
    Build(BuildArgs),
    /// Project run mode: chl run [target] [options] [-- args...]
    Run(RunArgs),
    /// Initialize a new project: chl init <project-name>
    Init(InitArgs),
    /// Extract documentation as JSON: chl doc [path] [-o file]
    Doc(DocArgs),
}

#[derive(Debug)]
pub struct InitArgs {
    pub project_name: String,
}

#[derive(Debug)]
pub struct DocArgs {
    pub path: Option<String>,
    pub output: Option<String>,
}

#[derive(Debug)]
pub struct FileArgs {
    pub input_files: Vec<String>,
    pub include_dirs: Vec<String>,
    pub predefined_macros: Vec<(String, String)>,
    pub output_file: Option<String>,
    pub compile_only: bool,
    pub backend: CompilerBackend,
    pub optimization_level: OptimizationLevel,
    pub unsafe_flags: UnsafeFlags,
    pub verbose: bool,
    pub dump: bool,
    pub require_explicit_return: Option<bool>,
    pub core_adapter: Option<CoreAdapter>,
    pub flags: CompilationFlags,
}

#[derive(Debug)]
pub struct BuildArgs {
    pub targets: Vec<String>,
    pub profile: Option<String>,
    pub backend: Option<CompilerBackend>,
    pub optimization_level: Option<OptimizationLevel>,
    pub unsafe_flags: UnsafeFlags,
    pub verbose: bool,
    pub dump: bool,
    pub require_explicit_return: Option<bool>,
    pub core_adapter: Option<CoreAdapter>,
    pub flags: CompilationFlags,
}

#[derive(Debug)]
pub struct RunArgs {
    pub build: BuildArgs,
    pub executable_args: Vec<String>,
}

#[derive(Debug, Default)]
struct CommonArgs {
    backend: Option<CompilerBackend>,
    optimization_level: Option<OptimizationLevel>,
    unsafe_flags: UnsafeFlags,
    verbose: bool,
    dump: bool,
    require_explicit_return: Option<bool>,
    core_adapter: Option<CoreAdapter>,
    flags: CompilationFlags,
}

#[derive(Debug)]
struct ParsedCommonArgs {
    common: CommonArgs,
    rest: Vec<String>,
}

#[derive(Debug, Default)]
struct FileSpecificArgs {
    input_files: Vec<String>,
    include_dirs: Vec<String>,
    predefined_macros: Vec<(String, String)>,
    output_file: Option<String>,
    compile_only: bool,
}

pub(crate) fn default_backend() -> CompilerBackend {
    #[cfg(feature = "backend-llvm")]
    {
        CompilerBackend::LLVM
    }
    #[cfg(not(feature = "backend-llvm"))]
    {
        CompilerBackend::Cranelift
    }
}

fn parse_common_flags(
    args: impl IntoIterator<Item = String>,
    topic: Topic,
) -> CHLResult<ParsedCommonArgs> {
    let mut common = CommonArgs::default();
    let mut rest = Vec::new();
    let mut args_iter = args.into_iter();

    while let Some(arg) = args_iter.next() {
        if matches!(arg.as_str(), "-o" | "-I" | "-D" | "-p" | "--profile") {
            rest.push(arg);
            if let Some(path) = args_iter.next() {
                rest.push(path);
            }
            continue;
        }

        if let Some(value) = arg.strip_prefix("--core-adapter=") {
            common.core_adapter = Some(
                CoreAdapter::parse_builtin(value).map_err(|msg| error(msg, Some(topic)))?,
            );
            continue;
        }
        if arg == "--core-adapter" {
            let value = args_iter.next().ok_or_else(|| {
                error("option '--core-adapter' requires a value (hosted or bare)", Some(topic))
            })?;
            common.core_adapter = Some(
                CoreAdapter::parse_builtin(&value).map_err(|msg| error(msg, Some(topic)))?,
            );
            continue;
        }

        if CompilationFlags::is_flag(&arg) {
            common
                .flags
                .apply(&arg)
                .map_err(|msg| error(msg, Some(topic)))?;
            continue;
        }
        if arg == "--code-model" {
            let value = args_iter.next().ok_or_else(|| {
                error("option '--code-model' requires a value", Some(topic))
            })?;
            common.flags.code_model =
                Some(parse_code_model(&value).map_err(|msg| error(msg, Some(topic)))?);
            continue;
        }
        if arg == "--reloc-model" {
            let value = args_iter.next().ok_or_else(|| {
                error("option '--reloc-model' requires a value", Some(topic))
            })?;
            common.flags.reloc_model =
                Some(parse_reloc_model(&value).map_err(|msg| error(msg, Some(topic)))?);
            continue;
        }
        if arg == "--target-features" {
            let value = args_iter.next().ok_or_else(|| {
                error("option '--target-features' requires a value", Some(topic))
            })?;
            common
                .flags
                .push_target_features(&value)
                .map_err(|msg| error(msg, Some(topic)))?;
            continue;
        }

        match arg.as_str() {
            #[cfg(feature = "backend-llvm")]
            "--backend-llvm" => common.backend = Some(CompilerBackend::LLVM),
            "--backend-cranelift" => common.backend = Some(CompilerBackend::Cranelift),
            "-O0" => common.optimization_level = Some(OptimizationLevel::O0),
            "-O1" => common.optimization_level = Some(OptimizationLevel::O1),
            "-O2" => common.optimization_level = Some(OptimizationLevel::O2),
            "-O3" => common.optimization_level = Some(OptimizationLevel::O3),
            "-Osize" => common.optimization_level = Some(OptimizationLevel::Osize),
            "-Ofast" => common.optimization_level = Some(OptimizationLevel::Ofast),
            "--unsafe" => {
                common.unsafe_flags = UnsafeFlags {
                    no_assert: true,
                    no_analysis: true,
                }
            }
            "--unsafe-no-assert" => common.unsafe_flags.no_assert = true,
            "--unsafe-no-analysis" => common.unsafe_flags.no_analysis = true,
            "--verbose" => common.verbose = true,
            "--dump" => common.dump = true,
            "--allow-implicit-return" => common.require_explicit_return = Some(false),
            "--require-explicit-return" => common.require_explicit_return = Some(true),
            _ => rest.push(arg),
        }
    }

    Ok(ParsedCommonArgs { common, rest })
}

pub fn parse_args(args: impl IntoIterator<Item = String>) -> CHLResult<Command> {
    let mut args_iter = args.into_iter();
    let Some(first_arg) = args_iter.next() else {
        return Err(error(
            "expected a command or source file",
            Some(Topic::General),
        ));
    };
    let (topic, mut args) = match first_arg.as_str() {
        "build" => (Topic::Build, args_iter.collect::<Vec<_>>()),
        "run" => (Topic::Run, args_iter.collect::<Vec<_>>()),
        "init" => (Topic::Init, args_iter.collect::<Vec<_>>()),
        "doc" => (Topic::Doc, args_iter.collect::<Vec<_>>()),
        _ if help::is_help_flag(&first_arg) => return Ok(Command::Help(Topic::General)),
        _ if help::is_version_flag(&first_arg) => return Ok(Command::Version),
        _ => (
            Topic::File,
            std::iter::once(first_arg).chain(args_iter).collect(),
        ),
    };
    let executable_args = if topic == Topic::Run {
        if let Some(separator) = args.iter().position(|arg| arg == "--") {
            let executable_args = args.split_off(separator + 1);
            args.pop();
            executable_args
        } else {
            Vec::new()
        }
    } else {
        Vec::new()
    };
    let mut iter = args.iter();
    while let Some(arg) = iter.next() {
        if matches!(topic, Topic::File | Topic::Doc) && matches!(arg.as_str(), "-o" | "-I" | "-D") {
            iter.next();
        } else if help::is_help_flag(arg) {
            return Ok(Command::Help(topic));
        } else if help::is_version_flag(arg) {
            return Ok(Command::Version);
        }
    }
    match topic {
        Topic::Build => Ok(Command::Build(parse_build_args(args, topic)?)),
        Topic::Run => Ok(Command::Run(RunArgs {
            build: parse_build_args(args, topic)?,
            executable_args,
        })),
        Topic::Init => parse_init_args(args),
        Topic::Doc => parse_doc_args(args),
        Topic::File | Topic::General => parse_file_args(args),
    }
}

fn parse_build_args(args: impl IntoIterator<Item = String>, topic: Topic) -> CHLResult<BuildArgs> {
    let ParsedCommonArgs { common, rest } = parse_common_flags(args, topic)?;
    let mut targets = Vec::new();
    let mut profile = None;

    let mut rest = rest.into_iter();
    while let Some(arg) = rest.next() {
        match arg.as_str() {
            "-p" | "--profile" => {
                let name = rest.next().ok_or_else(|| {
                    error(format!("option '{arg}' requires a profile name"), Some(topic))
                })?;
                if profile.replace(name).is_some() {
                    return Err(error("expected at most one profile", Some(topic)));
                }
                continue;
            }
            "-c" | "-o" => {
                return Err(error(
                    format!("option '{arg}' is not supported by '{}'", help::name(topic)),
                    Some(topic),
                ))
            }
            _ => {}
        }

        if arg.starts_with('-') {
            return Err(error(format!("unknown option '{arg}'"), Some(topic)));
        }
        targets.push(arg);
    }

    if topic == Topic::Run && targets.len() > 1 {
        return Err(error("expected at most one target", Some(topic)));
    }

    Ok(BuildArgs {
        targets,
        profile,
        backend: common.backend,
        optimization_level: common.optimization_level,
        unsafe_flags: common.unsafe_flags,
        verbose: common.verbose,
        dump: common.dump,
        require_explicit_return: common.require_explicit_return,
        core_adapter: common.core_adapter,
        flags: common.flags,
    })
}

fn parse_file_args(args: impl IntoIterator<Item = String>) -> CHLResult<Command> {
    let ParsedCommonArgs { common, rest } = parse_common_flags(args, Topic::File)?;
    let FileSpecificArgs {
        input_files,
        include_dirs,
        predefined_macros,
        output_file,
        compile_only,
    } = parse_file_specific_args(rest)?;

    if input_files.is_empty() {
        return Err(error(
            "expected at least one source file",
            Some(Topic::File),
        ));
    }

    if input_files
        .iter()
        .any(|file| ![".chl", ".c"].iter().any(|extension| file.ends_with(extension)))
    {
        return Err(error(
            "input files must have a .chl or .c extension",
            Some(Topic::File),
        ));
    }

    if compile_only && input_files.len() > 1 && output_file.is_some() {
        return Err(error(
            "option '-o' cannot be used with '-c' and multiple input files",
            Some(Topic::File),
        ));
    }

    Ok(Command::CompileFile(FileArgs {
        input_files,
        include_dirs,
        predefined_macros,
        output_file,
        compile_only,
        backend: common.backend.unwrap_or_else(default_backend),
        optimization_level: common.optimization_level.unwrap_or_default(),
        unsafe_flags: common.unsafe_flags,
        verbose: common.verbose,
        dump: common.dump,
        require_explicit_return: common.require_explicit_return,
        core_adapter: common.core_adapter,
        flags: common.flags,
    }))
}

fn parse_file_specific_args(args: impl IntoIterator<Item = String>) -> CHLResult<FileSpecificArgs> {
    let mut parsed = FileSpecificArgs::default();
    let mut args_iter = args.into_iter();

    while let Some(arg) = args_iter.next() {
        if arg == "-c" {
            parsed.compile_only = true;
            continue;
        }

        if arg == "-o" {
            parsed.output_file = Some(args_iter.next().ok_or_else(|| {
                error(
                    "option '-o' requires an output file path",
                    Some(Topic::File),
                )
            })?);
            continue;
        }

        if arg == "-I" {
            parsed.include_dirs.push(args_iter.next().ok_or_else(|| {
                error("option '-I' requires a directory path", Some(Topic::File))
            })?);
            continue;
        }

        if let Some(path) = arg.strip_prefix("-I") {
            if !path.is_empty() {
                parsed.include_dirs.push(path.to_string());
                continue;
            }
        }

        if arg == "-D" {
            let definition = args_iter.next().ok_or_else(|| {
                error("option '-D' requires a macro definition", Some(Topic::File))
            })?;
            parsed
                .predefined_macros
                .push(parse_macro_definition(&definition)?);
            continue;
        }

        if let Some(definition) = arg.strip_prefix("-D") {
            if !definition.is_empty() {
                parsed
                    .predefined_macros
                    .push(parse_macro_definition(definition)?);
                continue;
            }
        }

        if arg.starts_with('-') {
            return Err(error(format!("unknown option '{arg}'"), Some(Topic::File)));
        }

        parsed.input_files.push(arg);
    }

    Ok(parsed)
}

fn parse_macro_definition(definition: &str) -> CHLResult<(String, String)> {
    let (name, value) = definition
        .split_once('=')
        .map_or((definition, "1"), |(name, value)| (name, value));

    let mut characters = name.chars();
    let valid_start = characters
        .next()
        .is_some_and(|character| character == '_' || character.is_ascii_alphabetic());
    let valid_rest =
        characters.all(|character| character == '_' || character.is_ascii_alphanumeric());

    if !valid_start || !valid_rest {
        return Err(error(
            format!("invalid macro name in -D definition: '{name}'"),
            Some(Topic::File),
        ));
    }

    Ok((name.to_string(), value.to_string()))
}

fn parse_init_args(args: impl IntoIterator<Item = String>) -> CHLResult<Command> {
    let mut args_iter = args.into_iter();
    let project_name = args_iter
        .next()
        .ok_or_else(|| error("expected a project name", Some(Topic::Init)))?;

    if project_name.starts_with('-') {
        return Err(error(
            format!("invalid project name: '{project_name}'"),
            Some(Topic::Init),
        ));
    }

    if args_iter.next().is_some() {
        return Err(error(
            "expected exactly one project name",
            Some(Topic::Init),
        ));
    }

    Ok(Command::Init(InitArgs { project_name }))
}

fn parse_doc_args(args: impl IntoIterator<Item = String>) -> CHLResult<Command> {
    let mut path = None;
    let mut output = None;
    let mut args_iter = args.into_iter();
    while let Some(arg) = args_iter.next() {
        if arg == "-o" {
            let file = args_iter
                .next()
                .ok_or_else(|| error("option '-o' requires an output file", Some(Topic::Doc)))?;
            output = Some(file);
        } else if arg.starts_with('-') {
            return Err(error(format!("unknown option '{arg}'"), Some(Topic::Doc)));
        } else if path.replace(arg).is_some() {
            return Err(error("expected at most one path", Some(Topic::Doc)));
        }
    }
    Ok(Command::Doc(DocArgs { path, output }))
}
