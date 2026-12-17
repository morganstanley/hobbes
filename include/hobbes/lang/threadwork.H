/*
 * threadwork : what the library keeps per thread about work that is under way,
 *              and putting it back for a thread that left without unwinding
 */

#ifndef HOBBES_LANG_THREADWORK_HPP_INCLUDED
#define HOBBES_LANG_THREADWORK_HPP_INCLUDED

#include <cstddef>

namespace hobbes {

// What abandonThreadWork found set on the thread, and put back: all false and
// zero for a thread that nothing was under way on.
struct AbandonedThreadWork {
  // a scope was holding the budget for ...
  bool reductionWork = false; // the work of type-level reductions (TypeReductionWork)
  bool typeVarSets   = false; // the sets of type variable names made with them (TypeReductionWork)
  bool inferenceWork = false; // the constraints refined by one inference
  bool parserSize    = false; // the size of generated parsers (ParserSizeScope)

  // ... or the nesting depths of types already measured (NestingDepthScope)
  bool exprDepths = false;

  // released expressions were being drained
  bool exprReleases = false;

  // levels that were counted against a nesting bound, and not given back
  size_t layoutNesting        = 0;
  size_t reductionNesting     = 0;
  size_t translationNesting   = 0;
  size_t inferenceNesting     = 0;
  size_t decodeNesting        = 0;
  size_t decodeQuoteNesting   = 0;
  size_t reflectDecodeNesting = 0;

  // instance resolution: generator steps on the stack, how many of them grew,
  // how many resolutions were counted in progress (a step, or a class holding a
  // type "assumed satisfiable"), and how many questions were being answered
  size_t instanceResolutionSteps       = 0;
  size_t instanceResolutionGrowthSteps = 0;
  size_t resolutionsInProgress         = 0;
  size_t questionsInProgress           = 0;

  // directories that imports under way had put in front of the ones that
  // modules are looked for in
  size_t importDirectories = 0;
};

// For a thread that has just left this library without returning from it and
// without an exception: by longjmp out of a signal handler, as 'hi' leaves
// whatever is running when it is interrupted.
//
// The library keeps track, per thread, of work that is under way: which scope
// holds the budget for the work of type-level reductions, of type inference,
// for the size of parsers; how deep a layout, a reduction, a translation, a
// decode or an instance resolution has nested; which directories the imports
// under way are looked for in. Each is put back by the destructor of a local
// variable (the directories, by a catch block), and a longjmp runs none of
// them. The thread is then left pointing at budgets in stack frames that are
// gone -- the next scope takes itself to be nested in one and counts its work
// down in whatever is there now -- and at depths that are never given back,
// until everything is refused for nesting too deep. This puts those back to
// "nothing is under way on this thread" (AbandonedThreadWork lists them, and
// says which were set), has the type classes forget what they had memoized
// (an interrupted resolution leaves a type "assumed satisfiable"; this is the
// memo of every class of every compiler in the process, as when an instance
// is defined), and lets released expressions be drained again.
//
// It is not what makes such an exit safe, and nothing does. What it puts back
// is what is listed above and no more; of the rest that a thread or the
// process keeps, it leaves:
//  * the thread's memory region, if it was switched (a global's initializer
//    runs in the compiler's region for globals): the caller puts back the one
//    it had, with setThreadRegion, or the next reset of the scratch region
//    frees the globals
//  * each compiler's own state (cc::abandonInterruptedWork puts back some of
//    it, and says what it does not)
//  * a parse that was under way: its buffers, its place in the file being
//    read, the path that it resolves the imports it reads against, and the
//    memory that parses release when none is under way, which is then never
//    released; and the file or text that positions in what is read are
//    reported against (a stack per thread, which keeps the entry of a read
//    that was abandoned)
//  * a network request or an event dispatch that was under way (they have
//    their own per-thread state, and 'hi' does not evaluate a line inside
//    either)
//  * whatever the abandoned frames held: memory, and locks. The locks on the
//    compiler, the parser and the LLVM context are recursive, so the
//    abandoned thread can take them again and another thread never can. A
//    lock that is not recursive -- the allocator's, the ones inside LLVM's
//    JIT, the one on a network connection's requests -- stays held if the
//    thread was inside it, and the thread itself stops at it the next time
//  * what LLVM's JIT was in the middle of, if it was linking
//
// Call it on the thread that was abandoned: what it puts back is the calling
// thread's, and another thread's is out of its reach. No scope of the kinds above may
// still be live on that thread and be left afterwards: the budgets and depths
// it has put back are the thread's, and a scope that is left later gives back
// what is no longer counted. (The scopes do not count below zero for that, so
// what such a call does is defined; but what it put back was not abandoned.)
AbandonedThreadWork abandonThreadWork();

// Each file's part of that: what it keeps per thread. These are for
// abandonThreadWork to call and are not part of the library's interface (they
// are declared here because the library has no headers of its own).
void abandonTypeWork(AbandonedThreadWork*);           // lang/type.C
void abandonInferenceWork(AbandonedThreadWork*);      // lang/typeinf.C
void abandonExprWork(AbandonedThreadWork*);           // lang/expr.C
void abandonInstanceResolution(AbandonedThreadWork*); // lang/preds/class.C
void abandonParserWork(AbandonedThreadWork*);         // parse/parser.C
void abandonTranslationWork(AbandonedThreadWork*);    // eval/ctype.C
void abandonImports(AbandonedThreadWork*);            // eval/cmodule.C

} // namespace hobbes

#endif
