/*
 * The tests of the model's type check where it is linked into a program
 * (leancheck.H) and of the switch that has it check what a compiler compiles
 * (leanswitch.H). They are part of hobbes-lean-export, and do nothing in a
 * build without the CMake option HOBBES_LEAN_CHECK:
 *
 *   hobbes-lean-export --tests LeanSwitch
 */
#include <hobbes/hobbes.H>
#include "test.H"

#include "leancheck.H"

#ifdef HOBBES_LEAN_CHECK
#include "leanswitch.H"
#endif

#include <string>

using namespace hobbes;

namespace {

bool startsWith(const std::string& s, const std::string& p) {
  return s.compare(0, p.size(), p) == 0;
}

} // namespace

TEST(LeanSwitch, AnswersALine) {
  if (!hobbes_lean::leanCheckLinked()) {
    EXPECT_TRUE(startsWith(hobbes_lean::leanCheck("(skip \"x\" \"why\")"), "malformed "));
    return;
  }
  EXPECT_EQ(hobbes_lean::leanCheck("(case \"1+2\" (op2 \"iadd\" (int 1) (int 2)) int (int 3))"), std::string("typed"));
  EXPECT_TRUE(startsWith(hobbes_lean::leanCheck("(case \"1+2\" (op2 \"iadd\" (int 1) (int 2)) long (int 3))"), "mistyped "));
  EXPECT_EQ(hobbes_lean::leanCheck("(case \"1+2L\" (op2 \"iadd\" (int 1) (long 2)) int (int 3))"), std::string("untyped"));
  EXPECT_EQ(hobbes_lean::leanCheck("(skip \"f(x)\" \"why\")"), std::string("outside why"));

  // a variant taken as one of more constructors (variantLiftTail): typed where each of its
  // constructors is one of the wider type's at the same payload type, and not otherwise
  const std::string b5 = "(inj (variant (\"b\" int)) \"b\" (int 5))";
  const auto lifted = [&](const std::string& to) {
    return "(case \"v\" (vlift " + to + " " + b5 + ") " + to + " (none))";
  };
  EXPECT_EQ(hobbes_lean::leanCheck(lifted("(variant (\"a\" char) (\"b\" int))")), std::string("typed"));
  EXPECT_EQ(hobbes_lean::leanCheck(lifted("(variant (\"a\" char) (\"b\" long))")), std::string("untyped"));
  EXPECT_EQ(hobbes_lean::leanCheck(lifted("(variant (\"a\" char) (\"c\" int))")), std::string("untyped"));
  EXPECT_TRUE(startsWith(hobbes_lean::leanCheck("(case \"x\""), "malformed "));
}

#ifdef HOBBES_LEAN_CHECK
TEST(LeanSwitch, ChecksWhatIsCompiled) {
  const hobbes_lean::CheckTotals before = hobbes_lean::checkTotals();
  hobbes_lean::checkCompiledFunctions(hobbes_lean::OnDifference::Count);
  try {
    // (made with the switch on, so that it keeps the functions it generates)
    cc c;
    EXPECT_EQ(c.compileFn<int()>("1+2")(), 3);
    EXPECT_EQ(c.compileFn<long(long)>("x", "x+1L")(41L), 42L);
    EXPECT_EQ(c.compileFn<long()>("sum([1L,2L,3L])")(), 6L);
    // a zeroed fixed-length array of variants, which have no zero in the model
    EXPECT_EQ(c.compileFn<long()>("salength(newPrimZ()::[:(|a:int, b:long|)|2:])")(), 2L);
  } catch (...) {
    hobbes_lean::stopCheckingCompiledFunctions();
    throw;
  }
  hobbes_lean::stopCheckingCompiledFunctions();
  const hobbes_lean::CheckTotals after = hobbes_lean::checkTotals();
  EXPECT_EQ(after.typed - before.typed, size_t(3));
  EXPECT_EQ(after.outside - before.outside, size_t(1));
  EXPECT_EQ(after.differ, before.differ);

  // off again: nothing more is counted
  cc c;
  EXPECT_EQ(c.compileFn<int()>("2+2")(), 4);
  const hobbes_lean::CheckTotals later = hobbes_lean::checkTotals();
  EXPECT_EQ(later.typed, after.typed);
  EXPECT_EQ(later.outside, after.outside);
}
#endif
