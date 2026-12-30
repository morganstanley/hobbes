/*
 * hicheck: hi with the model's type check of what it compiles.
 *
 * This file is part of hi only in a build with the CMake option
 * HOBBES_LEAN_CHECK. It turns the switch of leanswitch.H on, before main
 * makes hi's compiler, if the environment variable HOBBES_LEAN_CHECK says to:
 *
 *   HOBBES_LEAN_CHECK=report hi -e '1+2'
 *
 * ('count' and 'report' write the totals to stderr as hi ends; 'abort' ends
 * hi at the first expression the model types otherwise than the compiler).
 */
#include "leanswitch.H"

namespace hobbes_lean {
// (set before main runs, and so before hi makes its compiler)
extern const bool hiChecksWhatItCompiles;
const bool hiChecksWhatItCompiles = checkCompiledFunctionsFromEnvironment();
} // namespace hobbes_lean
