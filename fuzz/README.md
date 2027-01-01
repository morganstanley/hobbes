# Fuzzing harnesses

Hobbes consumes untrusted bytes in a few places (see the security model
documentation in `doc/en/security.rst`, added by #514), and each has a
harness here:

| Harness              | Surface                                                          |
| -------------------- | ---------------------------------------------------------------- |
| `fuzz-type-decode`   | binary type descriptions (`hobbes::decode`, used by the RPC layer on peer-supplied bytes) |
| `fuzz-fregion-reader`| structured data file images (`hobbes::fregion::reader`: header, page table, environment records) |
| `fuzz-parse-expr`    | source text through the lexer/LALR parser (`cc::readExpr`; parse only, nothing is evaluated) |
| `fuzz-typecheck-expr`| source text on through type inference, constraint resolution, match compilation and lowering to LLVM IR (`cc::verifyCodeForExpr`, or `cc::verifyCodeForFn` for an input that uses one of the function arguments the harness offers; nothing is evaluated, and no machine code is made) |
| `fuzz-hog-session`   | `hog`'s live transaction stream (`storage::Transaction`, read by the JIT-compiled `HStoreRead` instances in `bin/hog/boot/read.hob`) |
| `fuzz-queue-peer`    | the shared-memory queue between a producer and `hog` (`storage.H`: `reader`, `rpipe`, `writer` and `wpipe`), against a process at the other end that changes it at any time |

One more harness is built only where it is asked for, and looks for
something else: `fuzz-lean-check` compiles source text and has the Lean
model of the language (`lean/`) type check what was compiled. See
[The compiler against the Lean model](#the-compiler-against-the-lean-model).

For all of them, throwing an exception on malformed input is the expected
behavior; the harnesses catch those. What fuzzing hunts for is memory
unsafety — out-of-bounds access, overflow-driven size math — which is why
these should run under sanitizers.

The type checker and code generator are a different kind of target from the
others. The security model treats type-checking source as carrying the same trust as
running it, because some type-class constraints have side effects; so a
crash there is a robustness bug in the compiler rather than a vulnerability,
and belongs in an ordinary issue. Evaluating an expression is not fuzzed at
all: compiled Hobbes code is native code with the host's privileges, and a
crash in it is the expression's doing, not the compiler's.

## Building

Requires a Clang that ships libFuzzer (upstream or Homebrew Clang; Apple's
Xcode Clang does not). Whether a Clang has it is decided by trying to link
against it rather than by assuming, since a distribution can package the
sanitizer runtimes apart from the compiler. With any other compiler -- or a
Clang without libFuzzer -- the same targets build as standalone runners that
replay input files named on the command line, which is also the convenient
way to check a crash reproducer.

With Clang, `BUILD_FUZZERS=ON` compiles the whole build (including
`libhobbes`) with `-fsanitize=fuzzer-no-link` so the fuzzers observe coverage
inside the library, not just in the harness. Use a dedicated build directory
for fuzzing rather than sharing one with normal development builds.

```bash
cmake -B build-fuzz -DCMAKE_BUILD_TYPE=Debug -DBUILD_FUZZERS=ON -DUSE_ASAN_AND_UBSAN=ON
cmake --build build-fuzz -j --target fuzz-type-decode fuzz-fregion-reader fuzz-parse-expr fuzz-typecheck-expr fuzz-hog-session fuzz-queue-peer
```

### Sanitizers on macOS: use Clang 22

On macOS, build the fuzzers with Homebrew's `llvm@22`. Older Homebrew Clangs
have two problems there that it does not. With `llvm@18`, an ASan binary
hangs before `main` on macOS 26, inside the ASan runtime's initialization.
And a UBSan build from Clang 17 or 18 aborts while the first `hobbes::cc` is
being constructed:

```
include/hobbes/reflect.H:566:7: runtime error: call to function hobbes::variantAppInit<0ul, void, hobbes::variantPayloadDtor, void, hobbes::tuple<>, hobbes::unit, bool>::thunk(void*) through pointer to incorrect function type 'void (*)(void *)'
```

That report is false; the function and the pointer have the same type. The
`function` check, which `undefined` includes, works by having Clang put a
magic word and a hash of the function's type in the eight bytes in front of
every function, and having each indirect call compare the hash with the
pointer's type. On Mach-O, Clang 18 writes those eight bytes before the
function's symbol with no symbol of their own, so the linker, which splits
sections into atoms at symbols, counts them as the tail of the *preceding*
function. When that preceding function is a template instantiation whose copy
from another object file is the one kept, it is dropped with the callee's
header inside it, and the callee ends up behind some other function's header
-- valid magic, somebody else's hash. Whether a given call trips depends only
on link order. Clang 22 labels the header so that it stays with its own
function; ELF has no such problem, so Linux builds, OSS-Fuzz's and
ClusterFuzzLite's UBSan jobs among them, are unaffected.

```bash
brew install llvm@22
LLVM=$(brew --prefix llvm@22)
cmake -B build-fuzz -DCMAKE_BUILD_TYPE=Debug -DBUILD_FUZZERS=ON -DUSE_ASAN_AND_UBSAN=ON \
  -DCMAKE_C_COMPILER=$LLVM/bin/clang -DCMAKE_CXX_COMPILER=$LLVM/bin/clang++ \
  -DCMAKE_PREFIX_PATH=$LLVM -DLLVM_DIR=$LLVM/lib/cmake/llvm
```

Install the versioned `llvm@22` formula rather than relying on `llvm`, which
moves to each new major release; a major that `include/hobbes/util/llvm.H`
does not list yet fails the build.

If you are stuck on Clang 17 or 18, use UBSan alone and turn that one check
off; every other UBSan check stays on, and function-type mismatches are
still caught on Linux:

```bash
UB="-fno-omit-frame-pointer -fsanitize=undefined,signed-integer-overflow,shift,integer-divide-by-zero -fno-sanitize=function -fno-sanitize-recover=all"
cmake -B build-fuzz -DCMAKE_BUILD_TYPE=Debug -DBUILD_FUZZERS=ON \
  -DCMAKE_C_COMPILER=/opt/homebrew/opt/llvm@18/bin/clang \
  -DCMAKE_CXX_COMPILER=/opt/homebrew/opt/llvm@18/bin/clang++ \
  -DCMAKE_PREFIX_PATH=/opt/homebrew/opt/llvm@18 \
  -DCMAKE_CXX_FLAGS="$UB" -DCMAKE_EXE_LINKER_FLAGS="$UB"
```

## Replaying the corpus

`BUILD_FUZZERS=ON` also registers a ctest test per harness that replays every
input in its `corpus/` directory once:

```bash
ctest --test-dir build-fuzz -R corpus
```

This needs no fuzzing engine and says nothing about coverage -- it is a
regression check. Each of those inputs is a reproducer for something that
once crashed hobbes, so replaying them under whatever sanitizers the build
enables is worth the few minutes it costs (nearly all of it the typecheck-expr
corpus). The corpus is read when the test runs rather than when cmake
configured, so a reproducer committed alongside a fix is picked up by the next
`ctest` with nothing to reconfigure.

CI runs this in the `clang-*-ASanAndUBSan` builds, which are the ones with
both sanitizers on. It is distinct from the ClusterFuzzLite job, which hands
the same corpus to a real fuzzer for a few minutes on pull requests that touch
covered code.

## Running

```bash
mkdir -p corpus/type-decode
./build-fuzz/fuzz/fuzz-type-decode -max_len=512 corpus/type-decode
```

Notes per harness:

* **fuzz-type-decode** — seeds can be generated from any hobbes type with
  `hobbes::encode(type, &bytes)`; short random inputs also make progress
  quickly since the format is compact.
* **fuzz-fregion-reader** — writes each input to one scratch file under
  `$TMPDIR` and opens it. Seeds in `corpus/fregion-reader/`, which holds past
  reproducers; add to them by copying small structured data files produced by
  `hog` or the `Storage` tests. Malformed page metadata can make the reader
  attempt large mappings, so keep the default `-rss_limit_mb` in place, and a
  malformed page table can make it spin, so keep `-timeout` in place too.
* **fuzz-parse-expr** — seeds in `corpus/parse-expr/`. Reading a regex
  literal, a match expression or a `parse {}` grammar compiles it into the
  compiler and interns its types in the process-wide type memo, and nothing
  releases either, so a run grows without bound unless the harness
  intervenes: it compacts the memo every 64 inputs and replaces the compiler
  every 1024 (see the harness for the figures). Parsing also allocates from arenas that are not reclaimed
  per-iteration, so run with `-detect_leaks=0`. That is policy, not a
  workaround: hobbes reclaims evaluation memory by resetting an arena at the
  end of a transaction rather than by running destructors, so a
  per-allocation leak checker reports transaction-scoped data as lost by
  design (see the memory model section in `doc/en/embedding/compiler.rst`).
  What is worth watching is growth *across* iterations, which the harnesses
  bound themselves and the fuzzer's RSS limit catches.
* **fuzz-typecheck-expr** — only gets past the parser on input that parses,
  which random bytes almost never do, so seed it with real expressions:
  `extract-seeds.py` pulls every expression the test suite compiles out of
  `test/*.C` (about five hundred), and `oss-fuzz-build.sh` does that to build
  the seed corpus it ships. Locally:

  ```bash
  ./fuzz/extract-seeds.py corpus/typecheck-expr test/*.C
  ./build-fuzz/fuzz/fuzz-typecheck-expr -dict=fuzz/parse-expr.dict -timeout=60 -report_slow_units=5 corpus/typecheck-expr
  ```

  Past the type checker, the harness lowers each input to LLVM IR and runs
  LLVM's verifier over it, then throws the IR away rather than handing it to
  the JIT. The verifier is the oracle: IR it rejects is reported as a crash,
  since a release build of LLVM does not check what it is given and may
  crash or miscompile on it. Optimizing and making machine code are left
  out because they are LLVM's code rather than hobbes's, and on an
  expression that type checks they cost more than type checking does
  (about 3ms against 2ms on the test suite's expressions, unsanitized),
  where lowering costs about 0.04ms. Most of what a fuzzer generates is
  rejected before it gets that far -- about a quarter of a grown corpus
  type checks -- so in a campaign the back end is a smaller share than
  that, but it is a share spent on code this project does not own.

  An expression compiled as the body of a function with arguments
  (`compileFn` with argument names) has local variables that no source text
  can bind, so the harness offers a few: `x`, `y`, `d`, `s`, `xs`, `p`, `r`
  and `v`, of the types listed in `fnArgs` in the harness. An input that uses
  one of them as a free variable is compiled as the body of a function of all
  of them (`cc::verifyCodeForFn`); any other input is compiled alone, as it
  would compile to the same thing either way. The seeds that
  `extract-seeds.py` takes from the test suite's `compileFn` calls with
  arguments reach the type checker this way where the argument's type agrees.

  Type checking is not linear in the input the way parsing is, and a fuzzer
  chasing coverage finds the expensive corners (large matches, regexes that
  determinize badly) quickly, then spends the rest of the campaign mutating
  inputs that each take seconds. So the harness times every input and
  returns -1 to libFuzzer for anything that finishes but takes over five
  seconds, which keeps it out of the corpus regardless of the coverage it
  found. `-timeout` is then only for inputs that never finish, and is kept
  well above the soft limit so the two are never confused; the
  `-report_slow_units` flag, set at the soft limit, keeps the dropped
  inputs visible in the log. Five seconds is measured under whatever the
  build is instrumented with, so an ASan build admits several times less
  work per input than an unsanitized one; `HOBBES_FUZZ_SLOW_SECONDS` in the
  environment overrides the figure. Every input that parses also
  leaves something behind in the compiler, so the harness replaces it every
  1024 inputs and compacts the type memo every 64; the same `-detect_leaks=0`
  policy as the parser harness applies.
* **fuzz-hog-session** — seeds in `corpus/hog-session/`, including the
  reproducer for STRFR-433920 (a negative element count read off the wire,
  which used to wrap `newArray`'s size computation to an undersized
  allocation while `hstoreReadArr` kept writing past it). Setup (compiling
  five `HStoreRead` instances against a fresh `cc`) happens once per process
  on the first input, not per iteration, so this harness needs the JIT to
  actually work in the build -- unlike the others, which never invoke
  it. Each iteration is a `storage::Transaction` view over the raw input
  bytes, mirroring `bin/hog/session.C`'s own dispatch loop, with no sockets or
  files involved: the memory for a statement's value is released before the
  next statement is read, and the first statement without a value to read ends
  the input, as it ends a transaction in `hog`. So a seed only tests what
  comes before its first unreadable statement: `array-allocated-then-unread.bin`
  is the case that OSS-Fuzz 601049817 has thousands of, an array that is
  allocated before its first element turns out not to be there.

  The input is read as a session from the network is. The statement types are
  ones that `hog` accepts from there (the harness asks `checkStatementType`
  and `checkWireType` as it starts), and `hstoreCanMake` refuses what would
  take the memory that a statement's values are read into past 8MB
  (`DecodeLimit`, which `hog` sets at 256MB or more). That is more than 1MB of
  input can take as a `[long]`, `[byte]` or `[[byte]]`, and low enough that the
  `large-value*` seeds, of 8KB at most, get `hstoreCanMake` to each answer
  that a transaction can get from it.
* **fuzz-queue-peer** — the input is what the process at the other end does.
  It can store to the shared words between any two loads, so a value that is
  checked and then loaded again may not be the value that was checked. The
  harness has Clang call it in front of each load
  (`-fsanitize-coverage=trace-loads`) and makes the peer's next move there, in
  one thread, so an input does the same thing each time. It stops at startup
  if the calls aren't made. With GCC the peer only moves between calls, which
  does not find a value that is loaded twice. Each seed in
  `corpus/queue-peer/` crashes a version of `storage.H` with the mistake it is
  named after. Whether the two ends can lose a value or both go to sleep is a
  question about the order of their steps, which
  [`scripts/esbmc`](../scripts/esbmc/README.md) checks.

Replaying a reproducer (works in both build modes):

```bash
./build-fuzz/fuzz/fuzz-fregion-reader crash-abc123
```

## The compiler against the Lean model

`fuzz-lean-check` (`fuzz_lean_check.C`) compiles each input as
`fuzz-typecheck-expr` does and then on to machine code, which is never run.
Every function compiled is written in the terms of the Lean model in `lean/`
and the model's type check has to derive the type the compiler gave it
(`lean/README.md`, "The type check in the compiler's process"). An input the
two type differently is a bug in the compiler or in the model, and the
harness ends the process there, so the fuzzer keeps it as a crash. An input
that does not compile, or that uses something the model does not have, is
passed over. It is not one of the harnesses OSS-Fuzz builds
(`oss-fuzz-build.sh`): it needs a Lean toolchain.

```bash
(cd lean && lake build HobbesCore:static HobbesCheck:static)
F="-O1 -fno-omit-frame-pointer -gline-tables-only -fsanitize=address -fsanitize-address-use-after-scope -fsanitize=fuzzer-no-link"
echo 'add_compile_options(-Wno-error)' > /tmp/overrides.cmake
CC=clang CXX=clang++ cmake -B build-fuzz -DCMAKE_BUILD_TYPE=Release \
  -DCMAKE_C_FLAGS="$F" -DCMAKE_CXX_FLAGS="$F" -DCMAKE_PROJECT_hobbes_INCLUDE=/tmp/overrides.cmake \
  -DLLVM_DIR=/usr/lib/llvm-18/lib/cmake/llvm -DBUILD_FUZZERS=ON -DFUZZING_ENGINE_LIB=-fsanitize=fuzzer \
  -DHOBBES_LEAN_CHECK=ON
cmake --build build-fuzz --target fuzz-lean-check
mkdir -p work && build-fuzz/fuzz/fuzz-lean-check work fuzz/corpus/lean-check fuzz/corpus/typecheck-expr \
  -dict=fuzz/parse-expr.dict -max_len=256 -rss_limit_mb=3500 -max_total_time=300
```

When it stops it says how many expressions the model typed as the compiler
did and how many were outside the model. `ctest -R fuzz-lean-check-corpus`
replays `corpus/lean-check/` in a build that has the harness.

**The Lean runtime under AddressSanitizer.** The Lean runtime is a shared
library with its own allocator (mimalloc), its own copy of part of the
unwinder, and a handler for `SIGSEGV` that it uses to report stack overflow.
None of it is built with a sanitizer. On Ubuntu 24.04 x86-64 with Clang 18
and Lean 4.22 the two ran in one process without a report from either:

| Run | Inputs | Expressions checked | Time | Memory at its most |
|---|---|---|---|---|
| `corpus/typecheck-expr` and three more seeds, once each | 41 | 17 typed, 0 outside | 2 min 15 s | 1.5 GB |
| Fuzzing from those, `-max_total_time=300` | 12545 | 128 typed, 0 outside | 5 min 3 s | 1.3 GB |

No input was typed otherwise. Three things make it work, and are what to
look at if it stops working:

* Clang links the ASan runtime into the executable, so its `malloc` is the
  one the program and `libhobbes` use. Lean's objects are allocated by its
  own allocator inside its shared library, which ASan does not see: a
  mistake in the model's compiled code or in the Lean runtime is not
  reported. The harness looks for memory errors in the compiler and the term
  writer, and for a disagreement about a type.
* `libgcc_s` is named before the Lean runtime on the link line
  (`CMakeLists.txt`), so that C++ exceptions are thrown with one unwinder.
  Without that every exception the compiler throws at a malformed input ends
  the process with `terminate called recursively`.
* The harness's one compiler is made when the static variable that holds it
  is (`compilerSlot` in `fuzz_lean_check.C`), as in `fuzz_typecheck_expr.C`.
  Made afterwards, it was destroyed at exit after LLVM's own static state,
  and the process ended with a segmentation fault in
  `llvm::LLVMContext::removeModule`. That was the order of destruction in
  the harness, with or without Lean in the process.

**Without the Lean runtime in the process.** Where a sanitizer and the Lean
runtime cannot share a process, configure with `-DHOBBES_LEAN_FUZZ_LINES=ON`
in place of `-DHOBBES_LEAN_CHECK=ON`. The harness then links nothing of Lean
and has to be given a file to write each distinct expression to, which the
model checks afterwards:

```bash
HOBBES_LEAN_FUZZ_LINES=lines.sexp build-fuzz/fuzz/fuzz-lean-check work fuzz/corpus/lean-check -max_total_time=120
(cd lean && lake exe difftest ../lines.sexp --types)
```

The harness with the check linked in does the same when the variable is set,
and that is how this path was run: two minutes gave 5890 inputs and 33
lines, all 33 typed as the compiler typed them. What is lost this way is the
input: a line the model types otherwise has the source text of its
expression in it, and the fuzzer has not kept it as a crash.

## Running a campaign

The commands above are fine for a quick look, but fuzzing pays off over hours
and days. `run-fuzzer.sh` runs one harness for a bounded time and is meant to
be invoked repeatedly by a scheduler (cron, systemd, launchd), so a campaign
survives reboots and OOM kills:

```bash
export FUZZ_HOME=~/hobbes-fuzz   # holds the build, corpus/, artifacts/, logs/
./fuzz/run-fuzzer.sh parse-expr 3600
```

The build directory is `$FUZZ_BUILD` if you set it, otherwise whichever of
`build-fuzz/` or `build/` it finds under `$FUZZ_HOME`. Copy the script into
your campaign directory if you would rather not run it from a checkout.

It runs libFuzzer in **fork mode**, which matters once anything has been
found: by default libFuzzer stops at the first crash, so a single known bug
blocks all further progress. It also writes a one-line summary per run to
`logs/summary.log`, and calls `$FUZZ_HOME/bin/notify.sh "<message>"` if you
provide one.

Two environment notes it handles for you:

* Linking against an LLVM that was not itself built with ASan produces
  spurious `container-overflow` reports, because only one side of a shared
  `std::vector` updates the annotations. This is normal for distro and
  Homebrew LLVM packages; set `HOBBES_FUZZ_UNINSTRUMENTED_LLVM=0` if your
  LLVM *is* instrumented.
* Leak detection needs disabling for the harnesses that compile source
  (`parse-expr`, `typecheck-expr`, `hog-session`) in two places — libFuzzer's
  `-detect_leaks=0` and LeakSanitizer's own at-exit check via `ASAN_OPTIONS`.
  The harness also turns the at-exit check off from inside the binary
  (`__lsan_is_turned_off`), because not every engine that replays a testcase
  on OSS-Fuzz reads the `.options` file; see the comment there.

## Comparing fuzzing coverage with test coverage

`coverage.sh` measures which lines of hobbes a set of corpora reaches and
compares that, line by line, with what `hobbes-test` reaches, using Clang's
source-based coverage for both. It needs a build where the harnesses and the
test binary link against the same instrumented library, so the harnesses are
built as standalone replay runners (`FUZZ_STANDALONE`) instead of fuzzers:

```bash
COV="-fprofile-instr-generate -fcoverage-mapping"
cmake -B build-cov -DCMAKE_BUILD_TYPE=RelWithDebInfo \
  -DCMAKE_CXX_COMPILER=clang++ -DCMAKE_C_COMPILER=clang \
  -DBUILD_FUZZERS=ON -DFUZZ_STANDALONE=ON \
  -DCMAKE_CXX_FLAGS="$COV" -DCMAKE_C_FLAGS="$COV" -DCMAKE_EXE_LINKER_FLAGS="$COV"
cmake --build build-cov
fuzz/coverage.sh build-cov path/to/corpora
```

The corpora directory holds one directory per harness, named as under
`corpus/` (`parse-expr`, `typecheck-expr`, ...). The checked-in `corpus/`
holds only reproducers, so the useful input is a corpus a fuzzer has grown:
point a libFuzzer build at a copy of the seeds for a while (see "Running a
campaign") and pass that. The report, `build-cov/coverage-compare/report.md`,
splits every instrumented line into covered by both, by the tests only, by
the fuzzers only, or by neither, per directory and per file, and counts the
lines each harness reaches that nothing else does; the lcov files next to it
can go to `genhtml` for a browsable view.

The two are measured the same way but answer different questions. Test
coverage says which lines some test has run; fuzzing coverage says which
lines arbitrary input can reach, which for a parser or a decoder is the
attack surface that the harness actually exercises. A line both reach is
not redundant: the fuzzer runs it with inputs no test thought of. The
numbers differ from the CI coverage report, which uses gcov over a Debug
build of the tests only and counts lines differently.

## Triaging findings

A campaign produces far more artifacts than distinct bugs — one defect
reachable many ways yields many reproducers. `triage.py` replays every
artifact, groups them by root cause (error class plus the first hobbes source
location, with value-specific detail normalised away), and writes one
markdown report per distinct issue:

```bash
FUZZ_HOME=~/hobbes-fuzz ./fuzz/triage.py
```

It resolves the build directory the same way as `run-fuzzer.sh`, and the
reproduce command in each report uses the paths it actually found.

Each `reports/<issue>.md` contains the reproduce command, the sanitizer
output, the hobbes stack frames, a hexdump of the smallest reproducer, and a
triage checklist. `reports/README.md` indexes them.

**Before filing anything**, check the finding against the threat model in
`doc/en/security.rst`. Memory unsafety reachable from malformed data files,
wire bytes or source text is a security issue and should be reported through
the process in `SECURITY.md` — *not* a public issue. Behaviour that the
threat model calls out as intended (Hobbes code having full host-process
access, an RPC peer executing code) is not a vulnerability.

## OSS-Fuzz

The same harnesses run continuously on Google's
[OSS-Fuzz](https://github.com/google/oss-fuzz), which accepted the project in
August 2026 and builds `main` daily; ClusterFuzzLite below is what covers pull
requests, before a change lands. The submission is the `projects/hobbes/`
directory there — a `project.yaml`, a `Dockerfile` that installs LLVM and
clones this repository, and a `build.sh` that is a one-line wrapper around
`fuzz/oss-fuzz-build.sh` here. Keeping the real build script in this tree
means harness changes and build changes land in the same commit.

Three places show what it is doing: the build badge at the top of the
repository `README.md`, the [project
profile](https://introspector.oss-fuzz.com/project-profile?project=hobbes),
which links the daily coverage report, and the [issue
tracker](https://issues.oss-fuzz.com/issues?q=project:hobbes). The badge
covers the coverage and introspector builds as well as the fuzzing one, so it
can go yellow over a report that failed to generate while fuzzing itself is
fine. Findings are restricted until they are fixed or the disclosure deadline
passes, so the tracker looks empty to anyone who is not a project contact.

`oss-fuzz-build.sh` differs from a local fuzzing build in three ways worth
knowing about:

* It links `$LIB_FUZZING_ENGINE` through the `FUZZING_ENGINE_LIB` CMake
  variable instead of `-fsanitize=fuzzer`, so the harnesses also build under
  AFL++ and honggfuzz. Not centipede: its runner is prebuilt against libc++,
  which the dropped `-stdlib=libc++` below rules out.
* It writes a `.options` file per target disabling ASan's
  `detect_container_overflow`. hobbes links an LLVM that OSS-Fuzz did not
  build, and the two disagree about `std::vector` container annotations — the
  same problem `run-fuzzer.sh` works around locally.
* It drops `-stdlib=libc++` from `CXXFLAGS`. OSS-Fuzz defaults C++ builds to
  libc++, and the packaged LLVM is built against libstdc++; mixing them breaks
  the link. MemorySanitizer is not enabled for the same underlying reason —
  MSan needs every dependency instrumented, LLVM included.

To reproduce an OSS-Fuzz build locally you need Docker and a checkout of the
OSS-Fuzz repository:

```bash
python3 infra/helper.py build_image hobbes
python3 infra/helper.py build_fuzzers --sanitizer address hobbes
python3 infra/helper.py check_build hobbes
python3 infra/helper.py run_fuzzer hobbes fuzz-parse-expr
```

Findings arrive as OSS-Fuzz issues with a reproducer attached; `triage.py`
above is for local campaigns, but the same rule applies — check a finding
against the threat model in `doc/en/security.rst` before treating it as a
vulnerability.

## ClusterFuzzLite

`.clusterfuzzlite/` and `.github/workflows/clusterfuzzlite.yml` run the same
harnesses on pull requests that touch code they cover, for a few minutes each,
against the change itself rather than against `main`. That is the half
OSS-Fuzz cannot do: it builds what has already been merged, so a crash it
finds is a crash that already shipped to `main`.

The image mirrors the OSS-Fuzz one and the build script is shared; the only
difference is that the source is copied in from the checkout being tested
instead of cloned. A finding fails the check and attaches the reproducer to the
workflow run, which `fuzz-<harness> <reproducer>` replays locally.

Two extensions are deliberately not configured, because both need a separate
repository to hold state that this project does not have yet:

* **Batch fuzzing** on a schedule, which builds up a corpus over time rather
  than starting cold on each pull request.
* **Continuous builds** on pushes to `main`, which is what lets pull request
  fuzzing tell a newly introduced crash from one that was already there.

See the [ClusterFuzzLite documentation](https://google.github.io/clusterfuzzlite/)
for both.
