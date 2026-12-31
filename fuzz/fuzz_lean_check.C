// Fuzz the compiler against the Lean model of the language (lean/): every
// input that parses, type checks and compiles is written in the model's
// terms, and the model's type check has to derive the type the compiler gave
// it. The check is a function that is proved to give only types the model's
// rules derive (infer_sound in lean/HobbesCore/Check.lean), so an input the
// two type differently is a bug in the compiler or in the model, and is
// reported as a crash. An input with something the model does not have (most
// of them) is passed over.
//
// The input is compiled as fuzz_typecheck_expr compiles one, and then on to
// machine code, because what is checked is what cc::compileFn hands to its
// observer (cc::observeCompiledFunctions): the typed tree the code was
// generated from. The code is never run.
//
// There are two ways to have the lines checked.
//
// In this process, with the model's type check linked in (the CMake option
// HOBBES_LEAN_CHECK, lean/difftest/leanswitch.H): the harness ends the
// process at the first input the model types otherwise.
//
// Out of this process, where the file HOBBES_LEAN_FUZZ_LINES names is given
// each line instead, for
//
//   (cd lean && lake exe difftest FILE --types)
//
// to answer afterwards. This is how a build without the Lean runtime works,
// and it is there for a sanitizer the Lean runtime cannot share a process
// with (fuzz/README.md says what was found of that).
#include <hobbes/hobbes.H>

#include "../lean/difftest/termwriter.H"
#ifdef HOBBES_LEAN_CHECK
#include "../lean/difftest/leanswitch.H"
#endif

#include <cstddef>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <exception>
#include <fstream>
#include <memory>
#include <set>
#include <string>

// compiled functions are kept by the JIT of a compiler that is replaced on a
// schedule; what a compiler leaves behind when it goes is not this harness's
extern "C" int __lsan_is_turned_off() {
  return 1;
}

namespace {

const unsigned long inputsPerCompaction = 64;
const unsigned long inputsPerCompiler   = 256;

std::ofstream& lines() {
  static std::ofstream f;
  return f;
}

// (the same line is written once)
void writeLine(const hobbes::cc::CompiledFunction& cf) {
  static std::set<std::string> written;
  std::string                  line;
  try {
    line = hobbes_lean::writer::lineFor(cf);
  } catch (const std::exception&) {
    return;
  }
  if (written.insert(line).second) {
    lines() << line << std::endl;
  }
}

#ifdef HOBBES_LEAN_CHECK
// how many inputs the model was asked about, as the process ends
void sayTotals() {
  const hobbes_lean::CheckTotals t = hobbes_lean::checkTotals();
  std::fprintf(stderr, "the model's type check: %zu typed as the compiler typed them, %zu outside the model\n", t.typed,
               t.outside);
}
#endif

// (made with its first compiler, as in fuzz_typecheck_expr: what a compiler
// makes for the process the first time one is made is then made before this
// is, and so outlives the last compiler as the process ends)
std::unique_ptr<hobbes::cc>& compilerSlot() {
  static std::unique_ptr<hobbes::cc> c(new hobbes::cc());
  return c;
}

hobbes::cc& compiler() {
  std::unique_ptr<hobbes::cc>& c = compilerSlot();
  if (!c) {
    c = std::unique_ptr<hobbes::cc>(new hobbes::cc());
  }
  return *c;
}

void reclaimPeriodically() {
  static unsigned long inputs = 0;
  ++inputs;
  if (inputs % inputsPerCompiler == 0) {
    compilerSlot().reset();
  }
  if (inputs % inputsPerCompaction == 0) {
    hobbes::compactMTypeMemory();
  }
}

} // namespace

extern "C" int LLVMFuzzerInitialize(int*, char***) {
  // before the first compiler is made: one made with an observer set keeps
  // the functions it generates, which the translation needs
  const char* path = std::getenv("HOBBES_LEAN_FUZZ_LINES");
  if (path != nullptr && *path != '\0') {
    lines().open(path, std::ios::out | std::ios::app);
    if (!lines()) {
      std::fprintf(stderr, "%s: cannot write\n", path);
      std::abort();
    }
    hobbes::cc::observeCompiledFunctions(&writeLine);
  } else {
#ifdef HOBBES_LEAN_CHECK
    hobbes_lean::checkCompiledFunctions(hobbes_lean::OnDifference::Abort);
    std::atexit(&sayTotals);
#else
    std::fprintf(stderr, "this harness was built without the model's type check (HOBBES_LEAN_CHECK): "
                         "set HOBBES_LEAN_FUZZ_LINES to a file for the lines to be checked afterwards\n");
    std::abort();
#endif
  }
  compiler();
  return 0;
}

extern "C" int LLVMFuzzerTestOneInput(const uint8_t* data, size_t size) {
  std::string src(reinterpret_cast<const char*>(data), size);
  try {
    hobbes::cc&         c  = compiler();
    hobbes::ExprPtr     e  = c.readExpr(src);
    hobbes::MonoTypePtr ty = hobbes::requireMonotype(c.unsweetenExpression(e)->type());
    // (compiled, which is where the observer sees it, and not run)
    c.unsafeCompileFn(hobbes::functy(hobbes::list(hobbes::primty("unit")), ty), hobbes::str::seq(), e);
  } catch (const std::exception&) {
    // source that does not parse, type check or compile is passed over
  }
  reclaimPeriodically();
  return 0;
}
