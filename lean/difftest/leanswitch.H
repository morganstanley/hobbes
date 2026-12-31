/*
 * leanswitch: have the Lean model check the type of every function a program
 * compiles, as it compiles it.
 *
 * This is the hobbes-leancheck library (CMake option HOBBES_LEAN_CHECK),
 * which a program links beside libhobbes; libhobbes itself never has it. With
 * the switch on, each function compiled through cc::compileFn, by any
 * compiler in the process, is written in the model's terms (termwriter.H) and
 * given to the model's type check (leancheck.H). Where the model's rules
 * derive the compiler's type for it, that is a derivation by a checker that
 * is proved sound (infer_sound in lean/HobbesCore/Check.lean); where they
 * derive another type or none, the compiler and the model disagree about the
 * expression, which is a bug in one of them.
 *
 * The switch is cc::observeCompiledFunctions, of which there is one for the
 * process: a program that has an observer of its own cannot have this one
 * too.
 */
#ifndef HOBBES_LEAN_DIFFTEST_LEANSWITCH_H_INCLUDED
#define HOBBES_LEAN_DIFFTEST_LEANSWITCH_H_INCLUDED

#include <cstddef>
#include <string>

namespace hobbes_lean {

// what to do with an expression the model types otherwise than the compiler
enum class OnDifference {
  Count,  // count it
  Report, // and say so on stderr, with the expression
  Abort   // and end the program there (std::abort), as a fuzzer wants
};

struct CheckTotals {
  size_t typed   = 0; // the model derives the compiler's type
  size_t outside = 0; // part of the expression has no counterpart in the model
  size_t differ  = 0; // the model derives another type, or none
  std::string lastDifference; // the verdict and the line of the last of those
};

// turn the switch on. A compiler made before this keeps no record of the
// functions it generates for type class instances, and what it compiles
// with one of those is outside the model
void checkCompiledFunctions(OnDifference what);

// turn it off, and put back the observer that was there
void stopCheckingCompiledFunctions();

CheckTotals checkTotals();

// as the environment variable HOBBES_LEAN_CHECK says: 'count', 'report' or
// 'abort' turn the switch on, anything else leaves it off. With 'count' or
// 'report' the totals are written to stderr when the program ends. Returns
// whether it is on
bool checkCompiledFunctionsFromEnvironment();

} // namespace hobbes_lean

#endif
