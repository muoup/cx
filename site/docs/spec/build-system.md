---
title: Build system
description: Project layout, chl.lua API, profiles, targets, core adapters, and freestanding flags.
---

# Build system

Chloro supports single-file compilation and project builds configured by `chl.lua`.

## Commands

```bash
chloro <file.chl|file.c>... [options]
chloro init <project-name>
chloro build [targets...] [-p|--profile <name>] [options]
chloro run [target] [-p|--profile <name>] [options] [-- args...]
chloro doc [path] [-o <file>]
```

- **Single-file mode** compiles `.chl` or `.c` inputs directly (`-c`, `-o`, `-I`, `-D`). Imports in single-file mode are limited to compiler-owned libraries.
- **Project mode** walks upward from the working directory to find `chl.lua`. Artifacts are written under `.internal/<profile>/`: executables as `<target>`, and FFI libraries as `<target>.o` with headers under `include/<target>/`.
- **`chloro doc`** extracts public API and doc comments from `.chl` files as JSON.

## Package configuration (`chl.lua`)

Every package script must call `package("name")` once (names `std`, `core`, and `core_adapter` are reserved).

```lua title="chl.lua"
package("my_project")
source_root("src")
stdlib("std")

dep("deps/mathlib", "math")
include("deps/c_inc", "clib")
define("ENABLE_TRACE", 1)
link("m", { "z", kind = "static" })
object("prebuilt/helper.o")
```

- `package(name)` — declares the unique package identifier.
- `source_root(path)` — sets the module root relative to `chl.lua` (defaults to the directory containing `chl.lua`).
- `stdlib(prefix)` — mounts the compiler standard library under `prefix::`.
- `dep(path[, prefix])` — depends on another package's `chl.lua` (which must declare `library()`). When `prefix` is given, mounts its exported modules under `prefix::`.
- `include(source[, alias])` — exposes a C header directory or glob pattern (`*`, `?`, `[`) to `#include`. With `alias`, headers are included as `<alias/...>`.
- `define(name[, value])` — defines a package-wide preprocessor macro (`nil` or `true` defines `1`; `false` omits it; strings and numbers are formatted directly).
- `link(...)` — adds linker libraries. Entries may be library name strings (default `kind = "system"`) or tables `{ "name", kind = "system" | "static" | "dynamic" }`, or nested lists thereof.
- `object(...)` — adds prebuilt object files to link against.
- `core_adapter(name)` — sets the package-default core adapter (`"hosted"`, `"bare"`, or the name of a `core-adapter` target).
- `flags(...)` — applies compilation flags across all targets in the package.

## Profiles

Every package starts with a built-in `debug` profile. Modify it with `debug_profile()`, or declare additional profiles with `profile(name[, base])`, optionally inheriting settings from another profile in the same package.

```lua
local debug = debug_profile()
debug:backend("cranelift")

local release = profile("release")
release:backend("llvm")
release:optimize("O2")
release:define("NDEBUG", 1)

local fast = profile("fast", release)
fast:no_assert(true)
fast:no_analysis(true)
```

Profile methods:

- `:backend("cranelift" | "llvm")` — selects the code generator.
- `:optimize("O0" | "O1" | "O2" | "O3" | "Osize" | "Ofast")` — sets the optimization level.
- `:no_assert([bool])` — disables runtime assertions (default `true` when argument is omitted).
- `:no_analysis([bool])` — disables compile-time MIR analysis.
- `:strict(name[, enabled])` enables a strict rule. Pass `false` to disable an inherited rule.
- `:define(name[, value])` — adds a profile-specific preprocessor macro.

CLI flags (`--backend-*`, `-O*`, `--unsafe`, `--unsafe-no-assert`, `--unsafe-no-analysis`, `-W*`) override profile settings for that invocation.

Cranelift uses `none` for `-O0`, `speed_and_size` for `-Osize`, and `speed` for all other optimization levels. Its `-Ofast` setting keeps ordinary floating-point semantics.

### Strict flags

Strict rules default to off for both C and Chloro. Violations are errors. The command line accepts `-W<name>` and `-Wno-<name>`.

```lua
local checked = profile("checked")
checked:strict("explicit-return")
local relaxed = profile("relaxed", checked)
relaxed:strict("explicit-return", false)
```

`-Wexplicit-return` rejects reachable fallthrough in a non-void runtime function. Integer `main` still returns zero on fallthrough. Disabling the check with `-Wno-explicit-return` leaves fallthrough unreachable and supplies no return value. Comptime evaluation still requires a result.

## Targets

Create targets with `target(name, kind)` where `kind` is `"executable"`, `"ffi-lib"`, or `"core-adapter"`:

```lua
local app = target("app", "executable")
app:match("main.chl", "c_src/*.c")
app:exclude("c_src/legacy.c")

local api = target("api", "ffi-lib")
api:headers("api.chl")
```

Target methods:

- `:match(...)` / `:exclude(...)` — adds or excludes root source files or glob patterns. Chloro modules imported by matched files are compiled automatically.
- `:headers(...)` (`ffi-lib` only) — selects `.chl` files whose public `extern "C"` declarations are emitted into generated `.h` headers alongside `<target>.o`.
- `:ffi_lib_c_include(path, name[, alias])` — exposes generated headers from another package's `ffi-lib` target to C/Chloro `#include`s (optionally under `alias`).
- `:core_adapter(name)` (not allowed on `core-adapter` targets) — overrides the package core adapter for this target.
- `:flags(...)` (not allowed on `core-adapter` targets) — merges target-specific compilation flags on top of package flags.

## Libraries

A package exposes importable Chloro modules to dependents via `library()`:

```lua
package("mathlib")
stdlib("std")

local lib = library()
lib:match("*.chl")
lib:exclude("internal/*.chl")
```

Dependents reference the package via `dep("path/to/mathlib", "math")` and import matched modules as `import math::module_name;`.

## Core adapters and freestanding compilation

Runtime support required by `core` (such as `panic`) is provided by a core adapter:

- `"hosted"` (default) — prints assertion messages via libc and exits.
- `"bare"` — minimal freestanding adapter without libc I/O.
- Custom — define `local a = target("my_adapter", "core-adapter")` with `a:match(...)` and select it via `core_adapter("my_adapter")` on a package or target (names `"hosted"` and `"bare"` are reserved).

Freestanding and low-level codegen flags can be passed via CLI or `flags(...)` in `chl.lua`:

- `--freestanding` — sets `__STDC_HOSTED__=0` and disables host builtins.
- `--nostdlib` — omits standard system libraries and startup files when linking.
- `--nostdinc` — disables host system include directories.
- `--no-red-zone` — disables the x86-64 red zone (LLVM backend).
- `--code-model=default|small|kernel|medium|large` — sets the code model.
- `--reloc-model=default|static|pic|dynamic-no-pic` — sets the relocation model.
- `--target-features=+feat,-feat,...` — enables or disables target CPU features.
