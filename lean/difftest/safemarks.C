/*
 * The group LeanSafeMarks: writes, for each definition of the boot scripts
 * that is marked SAFE, the term of the definition itself, for the model's
 * checker of the safe subset to be run on (lean/HobbesCore/SafeCheck.lean).
 *
 * A mark lifts option Safe's refusal of what the definition reaches, and the
 * option does not look inside a definition that has one. The tests' own
 * expressions reach some of the marked definitions and not others; this
 * asks about each of them, whether a test calls it or not.
 *
 * HOBBES_LEAN_SAFEMARKS_IN names a list (lean/difftest/safemarks.txt) that
 * has, for each marked name, one or more expressions that name it at
 * particular types ("all :: (int -> bool, [int]) -> bool"): a definition
 * that is written for any type, or for any instance of a class, is a term
 * only at one. With HOBBES_LEAN_SAFEMARKS a file to write, this writes
 *
 *   (marked "NAME")
 *
 * for each name this process's compiler has marked SAFE, and for each
 * expression of the list one of
 *
 *   (mark "NAME" "EXPR" (case "SOURCE" TERM TYPE (none)))
 *   (mark "NAME" "EXPR" (skip "SOURCE" "WHY"))
 *
 * as the exporter writes an expression (termwriter.H), where the term is
 * the definition's: the expression is a name, and a name is written as what
 * it is defined to be. A name that is not a function (a value made once)
 * is written from its definition directly.
 *
 * 'difftest --safemarks' reads the file with the names lean/difftest.sh
 * found marked in the boot scripts themselves.
 */
#include <hobbes/hobbes.H>
#include <hobbes/eval/cmodule.H>
#include "test.H"
#include "termwriter.H"

#include <cstdlib>
#include <fstream>
#include <string>

using namespace hobbes;
using namespace hobbes_lean::writer;

namespace {

// the definition of a name that is a value and not a function, as a line
std::string valueLine(cc& c, const std::string& name, const std::string& src) {
  try {
    size_t first = 0;
    size_t end   = 0;
    takeGenerated(&c, &first, &end);
    ExprPtr def = c.globalDefinition(name);
    if (!def) {
      return "(skip " + quote(src) + " " + quote("the global " + name) + ")";
    }
    GlobalNames globals;
    Scope       s;
    s.globals = &globals;
    const std::string t = term(stripAssumptions(def), s);
    if (!globals.empty()) {
      return "(skip " + quote(src) + " " + quote("the global " + globals[0].first) + ")";
    }
    TyEnv closed;
    return "(case " + quote(src) + " " + t + " " + modelType(typeOf(def), closed) + " (none))";
  } catch (std::exception& ex) {
    return "(skip " + quote(src) + " " + quote(ex.what()) + ")";
  }
}

} // namespace

TEST(LeanSafeMarks, Written) {
  const char* names = std::getenv("HOBBES_LEAN_SAFEMARKS_IN");
  const char* path = std::getenv("HOBBES_LEAN_SAFEMARKS");
  if (names == nullptr || path == nullptr) {
    return;
  }
  std::ifstream in(names);
  EXPECT_TRUE(static_cast<bool>(in));
  std::ofstream out(path);
  EXPECT_TRUE(static_cast<bool>(out));

  // the compiler reports what it compiles, and keeps the functions it writes
  // for the members of instances, while something is watching
  std::string line;
  const cc::CompiledFunctionObserver before =
    cc::observeCompiledFunctions([&line](const cc::CompiledFunction& cf) {
      size_t first = 0;
      size_t end   = 0;
      takeGenerated(cf.compiler, &first, &end);
      const std::string src = show(cf.source);
      try {
        const Written w = writeFunction(cf);
        // (a definition has no name of its test's to take: what it takes from
        // outside is something of the compiler's that the model does not have)
        line = w.globals.empty() ? "(case " + quote(src) + " " + w.term + " " + w.type + " (none))"
                                 : "(skip " + quote(src) + " " + quote("the global " + w.globals[0].first) + ")";
      } catch (Outside& o) {
        line = "(skip " + quote(src) + " " + quote(o.what()) + ")";
      }
    });
  {
    cc c;
    SafeSet::forEach([&out](const std::string& name, const SafeSet::Status& status, const std::string&) {
      if (status == SafeSet::Status::Safe) {
        out << "(marked " << quote(name) << ")\n";
      }
    });

    size_t      written = 0;
    std::string entry;
    while (std::getline(in, entry)) {
      if (entry.empty() || entry[0] == '#') {
        continue;
      }
      const size_t sp = entry.find(' ');
      EXPECT_TRUE(sp != std::string::npos);
      const std::string name = entry.substr(0, sp);
      const std::string src  = entry.substr(entry.find_first_not_of(' ', sp));
      line.clear();
      try {
        const ExprPtr     e  = c.readExpr(src);
        const MonoTypePtr ty = requireMonotype(c.unsweetenExpression(e)->type());
        c.unsafeCompileFn(ty, str::seq(), list(primty("unit")), e);
      } catch (std::exception& ex) {
        line = "(skip " + quote(src) + " " + quote(ex.what()) + ")";
      }
      if (line.empty()) {
        line = "(skip " + quote(src) + " \"nothing was compiled\")";
      }
      // (a name that is a value and not a function is not written where it is used)
      if (src == name && line == "(skip " + quote(src) + " " + quote("the global " + name) + ")") {
        line = valueLine(c, name, src);
      }
      out << "(mark " << quote(name) << " " << quote(src) << " " << line << ")\n";
      ++written;
    }
    EXPECT_TRUE(written > 0);
  }
  cc::observeCompiledFunctions(before);
  out.flush();
  EXPECT_TRUE(static_cast<bool>(out));
}
