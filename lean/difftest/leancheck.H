/*
 * leancheck: the model's type check of one expression, made in this process.
 *
 * lean/HobbesCheck.lean is the check (`infer`, which `infer_sound` proves
 * gives only types the model's rules derive), built as a library by
 * `lake build HobbesCore:static HobbesCheck:static`. With the CMake option
 * HOBBES_LEAN_CHECK=ON the exporter has it linked in, and leanCheck is a call
 * of it; without the option it is not linked, and leanCheckLinked is false.
 */
#ifndef HOBBES_LEAN_DIFFTEST_LEANCHECK_H_INCLUDED
#define HOBBES_LEAN_DIFFTEST_LEANCHECK_H_INCLUDED

#include <string>

namespace hobbes_lean {

// whether the library is linked into this program
bool leanCheckLinked();

// the verdict on one line of the exporter's file, (case ...), (open ...) or
// (skip ...). Its first word says which it is:
//
//   typed             the model gives the expression the compiler's type
//   mistyped TYPE     the model gives it another type
//   untyped           the model gives it no type
//   outside WHY       part of it has no counterpart in the model
//   malformed WHY     the line is not one the exporter writes
//
// Where the library is not linked every line is malformed, with that for the
// reason. Throws std::runtime_error if the library cannot start.
std::string leanCheck(const std::string& line);

} // namespace hobbes_lean

#endif
