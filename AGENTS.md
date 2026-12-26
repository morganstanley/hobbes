# AGENTS.md

## Project Overview

Hobbes is a compiled, strongly-typed language with an embedded JIT compiler and runtime for efficient dynamic expression evaluation, data storage, and analysis. It is designed for high-performance integration with C/C++ applications. Originally developed at Morgan Stanley, licensed under Apache 2.0.

## Build

Requires CMake 3.19+, LLVM (see the supported-version list in `include/hobbes/util/llvm.H`), a C++17 compiler (GCC or Clang), and system libraries (zlib, readline, ncurses, zstd).

```bash
cmake --build /path/to/build -j$(nproc)
```

The build produces:
- `libhobbes.a` / `libhobbes-pic.a` — static libraries
- `hi` — interactive REPL shell
- `hog` — structured data recording utility
- `hobbes-test` — test runner

Set `LLVM_DIR` if CMake cannot find LLVM's `LLVMConfig.cmake`.

### Setting up a fresh machine

Hobbes is usually built on Ubuntu 24.04 or macOS (Apple Silicon). A cloud
agent container (such as Claude Code on the web) is Ubuntu 24.04. It ships
`clang`, `cmake` and the LLVM 18 runtime but not the LLVM development files,
so CMake stops with "Could not find a package configuration file provided by
LLVM" until you install them:

```bash
# Ubuntu 24.04 (cloud containers run as root; prefix with sudo elsewhere)
apt-get update
apt-get install -y cmake clang llvm-18-dev zlib1g-dev libreadline-dev libncurses-dev libzstd-dev
# also needed for ASan/UBSan and libFuzzer builds (USE_ASAN_AND_UBSAN, BUILD_FUZZERS)
apt-get install -y libclang-rt-18-dev

cmake -B build -DCMAKE_BUILD_TYPE=Debug -DLLVM_DIR=/usr/lib/llvm-18/lib/cmake/llvm
cmake --build build -j$(nproc) --target hobbes-test hi mock-proc
./build/hobbes-test
```

```bash
# macOS (Homebrew)
brew install cmake llvm@18 readline zstd
LLVM="$(brew --prefix llvm@18)"
cmake -B build -DCMAKE_BUILD_TYPE=Release \
  -DCMAKE_C_COMPILER="$LLVM/bin/clang" -DCMAKE_CXX_COMPILER="$LLVM/bin/clang++" \
  -DCMAKE_OSX_SYSROOT="$(xcrun --show-sdk-path)" \
  -DCMAKE_OSX_DEPLOYMENT_TARGET="$(sw_vers -productVersion | cut -d. -f1)" \
  -DLLVM_DIR="$LLVM/lib/cmake/llvm"
cmake --build build -j$(sysctl -n hw.ncpu)
```

A Debug build of `hobbes-test` takes a few minutes on 4 cores. The `PREPL`,
`Process` and `Spawn` test groups launch `hi` and `mock-proc` from the build
directory and fail with "Unable to launch process" if those targets were not
built. Keep build directories outside the source tree or under `build*/`
(git ignores those).

To reproduce an OSS-Fuzz crash, build the harness with the flags OSS-Fuzz
uses (an `-O1` ASan build; a `Debug` build has different stack frames and may
not reproduce stack overflows) and run it on the testcase:

```bash
F="-O1 -fno-omit-frame-pointer -gline-tables-only -fsanitize=address -fsanitize-address-use-after-scope -fsanitize=fuzzer-no-link"
echo 'add_compile_options(-Wno-error)' > /tmp/overrides.cmake
CC=clang CXX=clang++ cmake -B build-fuzz -DCMAKE_BUILD_TYPE=Release \
  -DCMAKE_C_FLAGS="$F" -DCMAKE_CXX_FLAGS="$F" -DCMAKE_PROJECT_hobbes_INCLUDE=/tmp/overrides.cmake \
  -DLLVM_DIR=/usr/lib/llvm-18/lib/cmake/llvm -DBUILD_FUZZERS=ON -DFUZZING_ENGINE_LIB=-fsanitize=fuzzer
cmake --build build-fuzz -j$(nproc) --target fuzz-type-decode
ASAN_OPTIONS=detect_container_overflow=0:detect_stack_use_after_return=1 \
  ./build-fuzz/fuzz/fuzz-type-decode <testcase>
```

ClusterFuzz may have less stack headroom than your shell. If a reported stack
overflow does not reproduce, retry with a smaller stack (`ulimit -s 4096`)
before deciding the report is spurious. See `fuzz/README.md` for more.

## Testing

Custom framework in `test/test.H`. Tests use the `TEST(Group, Name)` macro and assertions like `EXPECT_EQ`, `EXPECT_TRUE`, `EXPECT_ALMOST_EQ`, `EXPECT_EXCEPTION`.

```bash
# Run all tests
./hobbes-test

# Run a specific test group
./hobbes-test --tests Storage
```

`ctest` (and `make test`) runs each group as a test of its own, `hobbes-test-<Group>`, in a separate process (`ctest -R hobbes-test-Storage`), because a process that runs the whole suite under ASan needs more memory than a CI runner has. `CMakeLists.txt` takes the groups from the file names, and the `hobbes-test-groups` test fails if a group is defined that no file is named for. The groups share a `RESOURCE_LOCK`, so `ctest -j` still runs them one at a time. `ctest` also runs the Rosetta Code examples (`rosetta-examples`) and `hi --check` on one of them (`hi-check`).

One test file per group under `test/`; the file name is the group name (`test/Safe.C` holds `TEST(Safe, ...)`), and `hobbes-test --tests <Group>` runs one. Tests for a hardening change go with what they exercise (`Safe`, `Process`, `Arrays`, `Region`, ...) rather than into `Compiler`, so unrelated changes do not collide in one file.

## Architecture

### Directory Layout

```
include/hobbes/       Public C++ API headers
  eval/               Compiler and JIT infrastructure
  lang/               Type system and language core
  db/                 Structured data handling
  ipc/                Inter-process communication
  parse/              LALR(1) parser infrastructure
  read/               Expression/module parsing
  events/             Event handling
  mc/                 Machine code generation (x86-64 only)
  util/               Utilities (strings, memory regions, arrays)
lib/hobbes/           Implementation sources (.C files)
  boot/               Bootstrap and prelude definitions
  db/                 Storage implementation
  eval/               JIT/compilation implementation
  ipc/                Network and RPC
  lang/               Core language and type system
    preds/            Type class constraint system
    pat/              Pattern matching
  parse/              Parser implementation
  read/               Lexer/parser generation
  events/             Event signal infrastructure
  util/               Utility implementation
bin/
  hi/                 Interactive REPL source
  hog/                Data recording utility source
test/                 Test suite (one .C file per group)
scripts/              Python utilities (fregion.py reader)
cmake/                CMake find-modules
lean/                 Lean 4 model of the core type system, proved sound and checked
                      against the compiler on the test expressions (see lean/README.md)
doc/                  Documentation
```

### Key Subsystems

**Compiler (`eval/`)**: `cc.H` is the main compiler class. `jitcc.H` handles LLVM JIT. Expression compilation produces native code via LLVM MCJIT or ORC JIT.

**Type System (`lang/`)**: Hindley-Milner type inference with type classes, functional dependencies, and qualified types. Core types in `expr.H` and `type.C`. Constraint resolution in `preds/`.

**Storage (`db/`, `storage.H`, `fregion.H`)**: Memory-mapped file regions with page-based allocation. `fregion.H` defines the on-disk format — file header, page table, and environment bindings. `storage.H` provides ring-buffer shared memory with QoS and transaction support.

**Machine Code (`mc/`)**: `encode.H` is an x86-64 instruction encoder. `regalloc.H` does register allocation (depends on `encode.H`). `liveness.H` is architecture-independent liveness analysis. The entire MC encoding/regalloc path is x86-64 only.

**Boot scripts (`lib/hobbes/boot/*.hob`, `bin/hog/boot/*.hob`)**: The prelude, written in Hobbes and compiled by every `hobbes::cc` when it is constructed. The build embeds the scripts in a generated header (`cmake/EmbedBootScripts.cmake`, run from `CMakeLists.txt`), so editing a `.hob` file and rebuilding is all it takes; there is no checked-in copy to regenerate. Scripts are compiled in file name order.

**Networking (`ipc/`)**: RPC protocol via `prepl.C` and `net.C`. Supports remote expression evaluation.

**Parsing (`parse/`, `read/`)**: LALR(1) parser generator. `hexpr.parse.C` and `hexpr.lex.C` define the Hobbes expression grammar.

## Platform Notes

### macOS / Apple Silicon (ARM64)

- Page size is 16KB (vs 4KB on x86-64). The fregion format supports this.
- MC module tests (`test/MC.C`) are guarded with `#if defined(__x86_64__)` since the encoder emits x86 opcodes. The `BlockLivenessEqualsBasicLiveness` test is architecture-independent and runs on all platforms.

## Conventions

### File Extensions

- Headers: `.H` (e.g., `expr.H`, `storage.H`)
- Implementation: `.C` (e.g., `expr.C`, `cc.C`)

### Naming

- Types/classes: `PascalCase` (e.g., `ExprPtr`, `MonoTypePtr`)
- Functions/methods: `camelCase` (e.g., `compileFn`, `typeEnv`)
- Type aliases use `using` declarations

### Macros

- `DEFINE_STRUCT(Name, fields...)` — reflect C++ structs for Hobbes
- `DEFINE_STORAGE_GROUP(Name, ...)` — configure storage groups
- `HSTORE(group, field, value)` — record data
- `DEFINE_NET_CLIENT(Name, ...)` — define RPC client interfaces
- `TEST(Group, Name)` — define a test case

### Contribution Requirements

See `CONTRIBUTING.md`. Key points:
- Developer Certificate of Origin (DCO) required for first contribution
- The first line of each commit message must include a `Covered by` reference
  to your DCO file path, written without angle brackets (e.g. `Covered by dco/Jane_Doe.md`)
- Update README for API/behavior changes
- Add or update tests for all changes
- Squashed commits preferred
- One reviewer sign-off required to merge
