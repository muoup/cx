#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Topic {
    General,
    File,
    Build,
    Run,
    Init,
    Doc,
}

pub(crate) fn usage(topic: Topic) -> &'static str {
    match topic {
        Topic::General => "chloro <file.chl|file.c>... [options]\n       chloro build [targets...] [options]\n       chloro run [target] [options] [-- args...]\n       chloro init <project-name>\n       chloro doc [path] [-o file]",
        Topic::File => "chloro <file.chl|file.c>... [options]",
        Topic::Build => "chloro build [targets...] [options]",
        Topic::Run => "chloro run [target] [options] [-- args...]",
        Topic::Init => "chloro init <project-name>",
        Topic::Doc => "chloro doc [path] [-o file]",
    }
}

pub(crate) fn name(topic: Topic) -> &'static str {
    match topic {
        Topic::General | Topic::File => "chloro",
        Topic::Build => "chloro build",
        Topic::Run => "chloro run",
        Topic::Init => "chloro init",
        Topic::Doc => "chloro doc",
    }
}

pub(crate) fn dispatch(topic: Topic) {
    match topic {
        Topic::General => print_general_help(),
        Topic::File => print_file_help(),
        Topic::Build => print_build_help(),
        Topic::Run => print_run_help(),
        Topic::Init => print_init_help(),
        Topic::Doc => print_doc_help(),
    }
}

pub(crate) fn print_version() {
    println!("chloro 0.0 pre-alpha");
}

pub(crate) fn is_help_flag(flag: &str) -> bool {
    matches!(flag, "-h" | "--help" | "-help")
}

pub(crate) fn is_version_flag(flag: &str) -> bool {
    flag == "--version"
}

fn print_general_help() {
    println!("Usage: {}", usage(Topic::General));
    println!();
    println!("Commands:");
    println!("  build [targets...]   Build all targets from chl.lua or select targets by name");
    println!("  run [target]         Build and run a project executable");
    println!("  init <project-name>  Create a new chloro project");
    println!("  doc [path]           Extract documentation from the .chl files under a path as JSON");
    println!();
    println!("Legacy single-file mode:");
    println!("  <file.chl|file.c>...  Compile source files without using chloro.lua");
    println!();
    print_common_options();
    println!("  -c                   Compile only; emit an object file.");
    println!("  -I <directory>       Add a header search directory (also accepts -Idir).");
    println!("  -D <name>[=value]    Define a preprocessor macro (also accepts -Dname[=value]).");
    println!("  -o <output_file>     Specify the output file name.");
}

fn print_file_help() {
    println!("Usage: {}", usage(Topic::File));
    println!();
    println!("Compile source files without using chloro.lua.");
    println!();
    print_common_options();
    println!("  -c                   Compile only; emit an object file.");
    println!("  -I <directory>       Add a header search directory (also accepts -Idir).");
    println!("  -D <name>[=value]    Define a preprocessor macro (also accepts -Dname[=value]).");
    println!("  -o <output_file>     Specify the output file name.");
}

fn print_build_help() {
    println!("Usage: {}", usage(Topic::Build));
    println!();
    println!("Build all targets in the root package or select targets by name.");
    println!();
    println!("  -p, --profile <name> Build with a registered profile (default: debug).");
    print_common_options();
}

fn print_run_help() {
    println!("Usage: {}", usage(Topic::Run));
    println!();
    println!("Build and run one project executable. Use -- to pass arguments to the executable.");
    println!();
    println!("  -p, --profile <name> Build with a registered profile (default: debug).");
    print_common_options();
}

fn print_init_help() {
    println!("Usage: {}", usage(Topic::Init));
    println!();
    println!("Create a new chloro project in a directory named project-name.");
}

fn print_doc_help() {
    println!("Usage: {}", usage(Topic::Doc));
    println!();
    println!("Extract the public API and doc comments of every .chl file under path (default: the");
    println!("current directory) as JSON.");
    println!();
    println!("  -o <output_file>     Write the JSON to a file instead of standard output.");
}

fn print_common_options() {
    #[cfg(feature = "backend-llvm")]
    {
        println!("  --backend-llvm       Use the LLVM backend for code generation. (default)");
        println!("  --backend-cranelift  Use the Cranelift backend for code generation.");
    }
    #[cfg(not(feature = "backend-llvm"))]
    {
        println!("  --backend-cranelift  Use the Cranelift backend for code generation (default).");
    }
    println!("  -O0                  No optimization.");
    println!("  -O1                  Basic optimization.");
    println!("  -O2                  More optimization.");
    println!("  -O3                  Aggressive optimization.");
    println!("  -Osize               Optimize for code size.");
    println!("  -Ofast               Allow fast, but imprecise floating-point optimizations.");
    println!("  --unsafe             Skip all safety checks for faster builds (use with caution).");
    println!("  --unsafe-no-assert   Skip runtime assertions (null checks, contract checks).");
    println!("  --unsafe-no-analysis Skip compile-time MIR analysis (liveness, values).");
    println!("  --dump               Write intermediate compiler representations to .internal.");
    println!("  --allow-implicit-return  Permit missing returns in non-void functions.");
    println!("  --require-explicit-return  Require explicit returns in non-void functions.");
    println!("  --core-adapter=<name> Select the core adapter (hosted or bare).");
    println!("  --freestanding       Compile in freestanding mode (__STDC_HOSTED__=0, no-builtins).");
    println!("  --nostdlib           Do not link standard system libraries or startup files.");
    println!("  --nostdinc           Do not search host system include directories.");
    println!("  --no-red-zone        Disable the x86-64 red zone (LLVM backend).");
    println!("  --code-model=<model> Set code model: default, small, kernel, medium, large.");
    println!("  --reloc-model=<mode> Set relocation model: default, static, pic, dynamic-no-pic.");
    println!("  --target-features=<f> Comma-separated target features (e.g. -mmx,-sse,-sse2).");
    println!("  --verbose            Print each compilation step on its own line.");
    println!("  --version            Display the compiler version.");
    println!("  -h, --help, -help    Display this help message.");
}
