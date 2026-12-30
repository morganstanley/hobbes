/*
 * leanswitch: see leanswitch.H.
 */
#include "leanswitch.H"

#include "leancheck.H"
#include "termwriter.H"

#include <hobbes/hobbes.H>

#include <cstdlib>
#include <iostream>
#include <mutex>

namespace hobbes_lean {
namespace {

struct Switch {
  std::mutex                         lock;
  bool                               on   = false;
  OnDifference                       what = OnDifference::Count;
  hobbes::cc::CompiledFunctionObserver before;
  CheckTotals                        totals;
};
Switch& theSwitch() {
  // (never destroyed: a compiler may compile while the program ends)
  static Switch* s = new Switch();
  return *s;
}

void check(const hobbes::cc::CompiledFunction& cf) {
  Switch& s = theSwitch();
  std::string line;
  std::string verdict;
  try {
    line    = writer::lineFor(cf);
    verdict = leanCheck(line);
  } catch (std::exception& ex) {
    // (the writer could not read the compiler's tree: nothing the model can be asked)
    line    = "(skip \"\" \"\")";
    verdict = std::string("outside the expression could not be written: ") + ex.what();
  }
  OnDifference what;
  {
    std::lock_guard<std::mutex> hold(s.lock);
    what = s.what;
    if (verdict.compare(0, 5, "typed") == 0) {
      ++s.totals.typed;
      return;
    }
    if (verdict.compare(0, 8, "outside ") == 0) {
      ++s.totals.outside;
      return;
    }
    ++s.totals.differ;
    s.totals.lastDifference = verdict + "\n  " + line;
  }
  if (what != OnDifference::Count) {
    std::cerr << "the model's type check: " << verdict << "\n  " << line << std::endl;
  }
  if (what == OnDifference::Abort) {
    std::abort();
  }
}

void sayTotals() {
  CheckTotals t = checkTotals();
  std::cerr << "the model's type check: " << t.typed << " typed as the compiler typed them, " << t.outside
            << " outside the model, " << t.differ << " typed otherwise" << std::endl;
}

} // namespace

void checkCompiledFunctions(OnDifference what) {
  Switch&                     s = theSwitch();
  std::lock_guard<std::mutex> hold(s.lock);
  s.what = what;
  if (!s.on) {
    s.before = hobbes::cc::observeCompiledFunctions(&check);
    s.on     = true;
  }
}

void stopCheckingCompiledFunctions() {
  Switch&                     s = theSwitch();
  std::lock_guard<std::mutex> hold(s.lock);
  if (s.on) {
    hobbes::cc::observeCompiledFunctions(s.before);
    s.before = hobbes::cc::CompiledFunctionObserver();
    s.on     = false;
  }
}

CheckTotals checkTotals() {
  Switch&                     s = theSwitch();
  std::lock_guard<std::mutex> hold(s.lock);
  return s.totals;
}

bool checkCompiledFunctionsFromEnvironment() {
  const char* v = std::getenv("HOBBES_LEAN_CHECK");
  std::string how = v == nullptr ? "" : v;
  if (how == "count" || how == "report") {
    checkCompiledFunctions(how == "count" ? OnDifference::Count : OnDifference::Report);
    std::atexit(&sayTotals);
    return true;
  }
  if (how == "abort") {
    checkCompiledFunctions(OnDifference::Abort);
    return true;
  }
  return false;
}

} // namespace hobbes_lean
