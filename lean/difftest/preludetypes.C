/*
 * The group LeanPreludeTypes: has the types the model proves functions of
 * the prelude have (lean/HobbesCore/PreludeTypes.lean) checked against the
 * types the compiler gives them.
 *
 * 'difftest --preludetypes-list' writes an expression for each function,
 * naming it at particular types ("repeat :: (int, long) -> [int]"). With
 * HOBBES_LEAN_PRELUDETYPES_IN naming that list and HOBBES_LEAN_PRELUDETYPES
 * a file to write, this has the compiler type each expression and writes a
 * line for it,
 *
 *   (sig "EXPR" TYPE)
 *
 * with the type as the model writes types, or
 *
 *   (untyped "EXPR" "WHY")
 *
 * where the compiler does not give the function that type.
 *
 * 'difftest --preludetypes' requires each type to be the one the model's
 * theorem for the function is about.
 */
#include <hobbes/hobbes.H>
#include "test.H"
#include "termwriter.H"

#include <cstdlib>
#include <fstream>
#include <string>

using namespace hobbes;
using namespace hobbes_lean::writer;

TEST(LeanPreludeTypes, Written) {
  const char* list = std::getenv("HOBBES_LEAN_PRELUDETYPES_IN");
  const char* path = std::getenv("HOBBES_LEAN_PRELUDETYPES");
  if (list == nullptr || path == nullptr) {
    return;
  }
  std::ifstream in(list);
  EXPECT_TRUE(static_cast<bool>(in));
  std::ofstream out(path);
  EXPECT_TRUE(static_cast<bool>(out));

  cc     c;
  size_t typed = 0;
  std::string src;
  while (std::getline(in, src)) {
    if (src.empty()) {
      continue;
    }
    try {
      const ExprPtr     e  = c.readExpr(src);
      const MonoTypePtr ty = requireMonotype(c.unsweetenExpression(e)->type());
      TyEnv             closed;
      out << "(sig " << quote(src) << " " << modelType(ty, closed) << ")\n";
      ++typed;
    } catch (std::exception& ex) {
      out << "(untyped " << quote(src) << " " << quote(ex.what()) << ")\n";
    }
  }
  out.flush();
  EXPECT_TRUE(static_cast<bool>(out));
  EXPECT_TRUE(typed > 0);
}
