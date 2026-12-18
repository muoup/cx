# Chloro Compiler
Chloro is a systems language taking an alternative angle at modernizing the C programming language, backward compatible both with its syntax and its philosophy.

## Philosophy
Chloro is built with a strong allegiance to three principles: explicitness, traceability, and gradually defined guarantees. Everything that a routine does, and every safety mechanism enforced is spelled out in the code that's written, no hidden behavior and no confusing error traces. The language is intentionally verbose like its ancestor, rejecting RAII in favor of linear typing, and using a restricted form of namespaces such that every symbol corresponds to exactly one meaning.

## Getting Started

### Prerequisites

- [Rust](https://www.rust-lang.org/tools/install)
- [GCC](https://gcc.gnu.org/install/) for linking executables

#### Optional Prerequisite: LLVM

LLVM is the compiler tools framework powering many modern systems language compilers like Rustc and Clang. LLVM will in most cases produce faster, more optimized binaries at the cost of slower compile times, and additionally can prove troublesome to set up if you are building from scratch on Windows. As such, the default code generation backend for this project is Cranelift, a lighterweight alternative that is set up automatically when building the project.

##### On Ubuntu/Debian
The [LLVM releases page](https://github.com/llvm/llvm-project/releases) provides prebuilt binaries for common Linux targets.

1. Download and extract the release, for example to `/usr/opt/llvm-22.1.X`.
2. Set `LLVM_SYS_221_PREFIX` or add `llvm-config` to `PATH`, for example:
   ```bash
   export LLVM_SYS_221_PREFIX=/usr/opt/llvm-22.1.X
   sudo ln -s /usr/opt/llvm-22.1.X/bin/llvm-config /usr/bin/llvm-config
   ```
3. Verify the installation:
   ```bash
   llvm-config --version
   ```

##### Other Platforms
See the [official LLVM build documentation](https://llvm.org/docs/GettingStarted.html#getting-the-source-code-and-building-llvm).

### Installation

1. Clone the repository:
   ```bash
   git clone https://github.com/muoup/chloro.git
   ```
2. Build the compiler:
   ```bash
   cargo build --release [--features backend-llvm]
   ```

### Editor extensions

Run `./setup-extensions.sh` with the Tree-sitter CLI on your PATH to build
`chl-lsp` and both editor parsers from your working tree. The Wasm parser build
uses the Tree-sitter CLI's WASI SDK support.

- In Neovim, load `compiler/chl-extension-nvim` as a plugin and call
  `require("chl").setup()`. Restart Neovim after rebuilding a loaded parser.
  Use `:CHLGrammarBuild` for a parser-only rebuild.
- In Zed, use **Install Dev Extension** and select `target/chl-extension-zed`.
  After running the script again, use **Rebuild** on the installed extension.

## Usage

For an overview and documentation on language features, see the
[public project site](https://muoup.github.io/chloro/).

Basic usage:

```bash
cargo run --bin chloro -- build [options]
cargo run --bin chloro -- run [target] [options] [-- args...]
cargo run --bin chloro -- <file.chl|file.c> [options]
```

It is also recommended after building to create a symlink to the executable or alias to make invoking the compiler simpler.

If on Linux or MacOS for instance, you may do:

```bash
ln -s [PROJECT_DIRECTORY]/target/release/chloro ~/.local/bin/chloro
```

so that your shell can access your compiler directly from its PATH:

```bash
chloro build [options]
chloro run [target] [options]
chloro <file.chl|file.c> [options]
```

### Options

- `--backend-cranelift`: use the Cranelift backend (default if not built with the LLVM backend)
- `--backend-llvm`: use the LLVM backend if compiled with LLVM support (default if built with the LLVM backend)
- `-O0`, `-O1`, `-O2`, `-O3`, `-Osize`, `-Ofast`: optimization level
- `-Wexplicit-return` rejects reachable fallthrough in non-void functions. `-Wno-explicit-return` disables the check (the default).
- `-p`, `--profile <name>`: build with a registered profile (default: `debug`)
- `-c`: compile without linking (single-file mode)
- `-I <directory>`: add a header search directory (single-file mode)
- `-D <name>[=value]`: define a preprocessor macro (single-file mode)
- `-o <output_file>`: output path (single-file mode)
- `--unsafe`, `--unsafe-no-assert`, `--unsafe-no-analysis`: disable runtime assertions and/or compile-time MIR analysis
- `--core-adapter=<hosted|bare>`: select the core runtime adapter
- `--freestanding`, `--nostdlib`, `--nostdinc`, `--no-red-zone`, `--code-model=<model>`, `--reloc-model=<mode>`, `--target-features=<features>`: freestanding and codegen options
- `--dump`: write intermediate compiler representations to `.internal`
- `--verbose`: print each compilation step
- `--version`: print the compiler version

### Project Build System

Chloro includes a project-oriented build system configured with `chl.lua`. Initialize a new project and build or run it with:

```bash
chloro init my_project
cd my_project
chloro build
chloro run
```

See the [build system specification](https://muoup.github.io/chloro/docs/spec/build-system) for
`chl.lua` configuration, profiles, targets, core adapters, and C interop.

## Testing

Run the test suite with:

```bash
cargo test

# If the LLVM backend is available
cargo test --features backend-llvm
```

For a better test runner experience, it is recommended to install [nextest](https://nexte.st/) for richer and cleaner output. If installed, invoke `cargo nextest run` in place of `cargo test`.

The integration suite is autogenerated from `tests/integration/fixtures/`:

- `c-parity`: C99 compatibility fixtures compared against a reference C compiler (`CHL_TEST_CC`, default `cc`)
- `chl-e2e`: Chloro end-to-end fixtures verified against inline `/* CHL-STDOUT: ... */` expectations
- `compile-only`: link-free compile-success checks
- `errors/parse`, `errors/type`, `errors/analysis`, `errors/runtime`: expected parse, typecheck, MIR analysis, and runtime assertion failures
- `projects`: multi-file `chl.lua` project and C interop builds

## Contributing

Any and all contributions are greatly appreciated. Make sure to refer to the `dev` branch to ensure you are working on the most up-to-date version of the codebase. Write your patches in whatever way works best for you, but all changes should be well-understood and taken responsibility by a human contributor. Please note that the compiler is still early in development and major architectural changes are still expected, so for any medium+ scale work, it would be appreciated to check in to make sure your implementation will not conflict with ongoing development.

## License

This project is licensed under the MIT License. See [LICENSE](LICENSE).
