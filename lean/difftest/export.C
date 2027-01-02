/*
 * hobbes-lean-export: hands the compiler's own view of the expressions the
 * tests compile to the Lean model in lean/.
 *
 * usage: HOBBES_LEAN_EXPORT=cases.sexp hobbes-lean-export [--tests <group>]
 *
 * This is the test suite (test/) with this file linked in. With the
 * environment variable set, it watches every function the tests compile
 * through cc::compileFn while they run (cc::observeCompiledFunctions), so
 * each expression is seen where its test compiles it, with the storage
 * files, definitions and C++ bindings the test has made in place. For each
 * one it takes the typed tree the code was generated from (after closure
 * conversion, type inference, constraint resolution and macro expansion).
 * Where that tree stays inside what the model covers, it writes it in the
 * model's terms, with the type the compiler gave it and, for a result of
 * primitive type, the value the compiled code returns:
 *
 *   (case "source" TERM TYPE VALUE)
 *
 * An expression that uses something its test bound (a C++ function or value,
 * or a definition) is written with each of those as a free variable of its
 * type, so the model can check the type and nothing else:
 *
 *   (open "source" (GLOBAL-TYPE ...) TERM TYPE)
 *
 * and anything else says why not:
 *
 *   (skip "source" "reason")
 *
 * lean/DiffTest.lean reads this and checks each case against the model.
 *
 * The group LeanDivergences, defined here, compiles the expressions listed
 * in the file HOBBES_LEAN_DIVERGENCES names, to have them written the same
 * way (lean/difftest/divergences.txt).
 *
 * The group LeanRoundTrip, also here, checks the translation by going the
 * other way: it reads each term in the file HOBBES_LEAN_ROUNDTRIP names back
 * as an expression, compiles that, and compares what is written for it with
 * what was written the first time.
 *
 * The group LeanGenerated does the same with terms the model made for itself
 * ('difftest --generate'), in the file HOBBES_LEAN_GENERATED names: each has
 * to compile, and return the value the model gave it.
 *
 * With HOBBES_LEAN_MEMBERS naming a second file, each function the compiler
 * generates for a member of a type class instance (see 'Generated' below) is
 * written there the same way, whether or not an expression that is written
 * uses it, under the name of the member and the instance: (case ...) with no
 * value if it is closed, (open ...) if it uses names from outside it.
 *
 * With HOBBES_LEAN_CHECK_OUT naming a file, and the program built with the
 * model's type check linked in (cmake -DHOBBES_LEAN_CHECK=ON, leancheck.H),
 * each line is checked by the model as it is written, in this process, and
 * the verdict is written there: one a line, in the order of the lines of
 * HOBBES_LEAN_EXPORT. A line the model gives another type than the
 * compiler's, or none, makes the run fail. HOBBES_LEAN_CHECK_TIMES names a
 * file for the nanoseconds each check took. 'difftest FILE --types --against
 * VERDICTS' checks that the verdicts are the ones lean/DiffTest.lean gives.
 *
 * With HOBBES_LEAN_SAFE naming another file, whether each expression would
 * be accepted under 'option Safe' is written there:
 *
 *   (safe "source" yes)
 *   (safe "source" retyped)
 *   (safe "source" "why it is refused")
 *
 * and, once, what the option makes of each name the model's terms for memory
 * that is not written or not checked are written from:
 *
 *   (deny "name" refused)
 *   (deny "name" "the name the option has in its place")
 *   (deny "name" accepted)
 *
 * 'retyped' is an expression the option accepts at another type than the
 * one its test compiled it at: the option has an array index give an
 * optional value (it writes 'elementM' for 'element'). It is also an
 * expression that assigns to an element of an array, where its test's
 * compiler was told not to compare indexes: the option compares the indexes
 * of the place assigned whatever the compiler was told, so what it accepts
 * is again not what the test compiled.
 *
 * An expression compiled by a compiler that was told not to compare indexes
 * is written down as well:
 *
 *   (unchecked "expression")
 *
 * The functions of the boot scripts that it calls compare their indexes all
 * the same (cc::checkArrayBounds), so only what the expression indexes itself
 * can be without a comparison.
 *
 * The tests compile without the option. For this the expression is put
 * through the option's translation (translateExprWithOpts, which refuses the
 * names on its list and has 'element' checked), and what that gives is typed
 * a second time by the same compiler with the instances the option withholds
 * withheld (cc::trustPointerLengthPairs). This is a measurement ('difftest
 * --safe-subset --safe-accepted FILE'), and nothing is decided by it.
 *
 * An expression that is 'retyped' is not the expression its test compiled,
 * so what the option makes of it is compiled as well, by the same compiler,
 * and written after its answer under the source of the expression it
 * translates, with the value it returns if it is closed and inside the model:
 *
 *   (safecase "source" term type value)
 *     (a value that is optional, as an index is under the option, is
 *     written (opt) where it is nothing and (opt VALUE) where it is a
 *     value of a primitive type)
 *   (safeopen "source" (TYPE ...) term type)   it uses names its test bound
 *   (safeskip "source" "why it is not a term of the model")
 *
 * 'difftest --safe-subset --safe-accepted FILE' types and runs each such
 * term as it does a test's expression, and a value that differs fails it.
 *
 * What this file does is not verified, and the comparison is only as good as
 * the translation here, so it is kept mechanical:
 *
 *   - a function of n arguments becomes a function of one record with
 *     members .f0 .. .f(n-1), a reference to argument i a projection, and
 *     the arguments of a call that record, made without copying them;
 *   - a record or array literal becomes a chain of single extensions;
 *   - a case over a variant becomes a chain of single-constructor tests in
 *     the order of the variant type's constructors, with the default branch,
 *     if there is one, at each constructor the case does not name;
 *   - a switch becomes its value bound once and a chain of equality tests
 *     (over a truth value, tests of the value or of its negation);
 *   - newArray(n) becomes a new array at its element type, whose cells are
 *     unwritten, and newArrayZ(n) is written 'anewz' with its element type:
 *     the model's reader has it be the model's zeroed array at a primitive
 *     element type, a new array with a loop that writes the record of zeros
 *     to each cell at a record of them, and a new array of unwritten cells
 *     at any other type (see "Zeroed allocations" in lean/README.md); an assignment
 *     to an array element or to a record member a write; any other assignment
 *     is outside the model; unsafeSetLength(a, n) is the model's cut of an
 *     array;
 *   - newPrim() at a fixed-length array type becomes a new array of that
 *     length, salength and saelem its length and an element, and an
 *     assignment to saelem a write, and saacopy(a, s, n) the model's copy of
 *     the first n elements of an array to a fixed-length array;
 *   - newPrimZ() at a record type becomes the record of zeros, and at a
 *     fixed-length array type an array with a zero in each element;
 *   - a function the compiler wrote for a type class instance becomes a
 *     recursive function, written out at each place that refers to it;
 *   - a type that a name was given to (data bitvec = [byte]) becomes the type
 *     it names, and a cast between the two the value that is cast;
 *   - a function defined at a single type (newBitvec) is written out at each
 *     place that refers to it, as a type class instance's function is;
 *   - the boot scripts' table of the number of bits set in a byte
 *     (nybBCounts), a literal that nothing writes to, is written out at each
 *     place that refers to it as well: the model makes the table again where
 *     the compiled code reads the one there is;
 *   - a variable becomes the number of binders between it and its own;
 *   - a function of arguments (compileFn<int(int)>("x", "x+1")) becomes a
 *     function of the model, as any other function does.
 */
#include <hobbes/hobbes.H>
#include <hobbes/lang/preds/class.H>
#include "test.H"
#include "leancheck.H"
#include "termwriter.H"

#include <algorithm>
#include <cctype>
#include <chrono>
#include <cstdint>
#include <cstdlib>
#include <cstring>
#include <fstream>
#include <functional>
#include <iostream>
#include <map>
#include <memory>
#include <set>
#include <sstream>
#include <stdexcept>
#include <string>
#include <vector>

using namespace hobbes;

using namespace hobbes_lean::writer;

namespace {

/*
 * the value the compiled code returns, for results of primitive type
 */
template <typename T>
T call(void* code) {
  return reinterpret_cast<T (*)()>(code)();
}

std::string run(void* code, const MonoTypePtr& t) {
  const Prim* p = is<Prim>(t);
  if (p == nullptr || p->representation()) {
    return "(none)";
  }
  const std::string& n = p->name();
  if (n == "unit")   { call<void>(code); return "(unit)"; }
  if (n == "bool")   { return std::string("(bool ") + (call<bool>(code) ? "true" : "false") + ")"; }
  if (n == "char")   { return "(char " + std::to_string(static_cast<unsigned int>(static_cast<unsigned char>(call<char>(code)))) + ")"; }
  if (n == "byte")   { return "(byte " + std::to_string(static_cast<unsigned int>(call<unsigned char>(code))) + ")"; }
  if (n == "short")  { return "(short " + std::to_string(call<short>(code)) + ")"; }
  if (n == "int")    { return "(int " + std::to_string(call<int>(code)) + ")"; }
  if (n == "long")   { return "(long " + std::to_string(call<long>(code)) + ")"; }
  if (n == "int128") { return "(int128 " + decimal(call<int128_t>(code)) + ")"; }
  if (n == "float")  { return "(float " + bits<float, uint32_t>(call<float>(code)) + ")"; }
  if (n == "double") { return "(double " + bits<double, uint64_t>(call<double>(code)) + ")"; }
  return "(none)";
}

// the value of an optional result, (() + a) at a primitive a, which is what
// an array index gives under option Safe: (opt) where there is no value and
// (opt VALUE) where there is one
std::string runOptional(void* code, const MonoTypePtr& t) {
  const Variant* v = is<Variant>(t);
  if (v == nullptr || v->members().size() != 2) {
    return "(none)";
  }
  const Variant::Member& none = v->members()[0];
  const Variant::Member& some = v->members()[1];
  const Prim*            p    = is<Prim>(some.type);
  if (none.selector != ".f0" || some.selector != ".f1" || !isUnit(none.type) || p == nullptr || p->representation()) {
    return "(none)";
  }
  const std::string& n = p->name();
  if (n != "bool" && n != "char" && n != "byte" && n != "short" && n != "int" && n != "long" && n != "double") {
    return "(none)";
  }
  const char*  r = call<const char*>(code);
  unsigned int tag = 0;
  std::memcpy(&tag, r, sizeof(tag));
  if (tag == none.id) {
    return "(opt)";
  }
  if (tag != some.id) {
    return "(none)";
  }
  const char* at = r + v->payloadOffset();
  if (n == "bool")  { bool x; std::memcpy(&x, at, sizeof(x)); return std::string("(opt (bool ") + (x ? "true" : "false") + "))"; }
  if (n == "char")  { unsigned char x; std::memcpy(&x, at, sizeof(x)); return "(opt (char " + std::to_string(static_cast<unsigned int>(x)) + "))"; }
  if (n == "byte")  { unsigned char x; std::memcpy(&x, at, sizeof(x)); return "(opt (byte " + std::to_string(static_cast<unsigned int>(x)) + "))"; }
  if (n == "short") { short x; std::memcpy(&x, at, sizeof(x)); return "(opt (short " + std::to_string(x) + "))"; }
  if (n == "int")   { int x; std::memcpy(&x, at, sizeof(x)); return "(opt (int " + std::to_string(x) + "))"; }
  if (n == "long")  { long x; std::memcpy(&x, at, sizeof(x)); return "(opt (long " + std::to_string(x) + "))"; }
  double x;
  std::memcpy(&x, at, sizeof(x));
  return "(opt (double " + bits<double, uint64_t>(x) + "))";
}

/*
 * the expressions the tests compile as functions of no arguments:
 *   compileFn<T()>("expr")
 */
std::string unescape(const std::string& lit) {
  std::string r;
  for (size_t i = 0; i < lit.size(); ++i) {
    if (lit[i] != '\\' || i + 1 == lit.size()) {
      r += lit[i];
      continue;
    }
    ++i;
    switch (lit[i]) {
    case 'n': r += '\n'; break;
    case 't': r += '\t'; break;
    case 'r': r += '\r'; break;
    case '0': r += '\0'; break;
    default:  r += lit[i]; break;
    }
  }
  return r;
}

size_t skipSpace(const std::string& s, size_t i) {
  while (i < s.size() && (std::isspace(static_cast<unsigned char>(s[i])) != 0)) {
    ++i;
  }
  return i;
}

std::vector<std::string> testExpressions(const std::string& text) {
  static const std::string call = "compileFn<";
  std::vector<std::string> r;

  for (size_t at = text.find(call); at != std::string::npos; at = text.find(call, at + 1)) {
    // the template argument, which has to be a function type of no arguments
    size_t i     = at + call.size();
    int    depth = 1;
    size_t close = std::string::npos;
    for (; i < text.size() && depth > 0; ++i) {
      if (text[i] == '<') { ++depth; }
      if (text[i] == '>' && text[i - 1] != '-') { if (--depth == 0) { close = i; } }
      if (text[i] == ';') { break; }
    }
    if (close == std::string::npos) { continue; }

    std::string targ;
    for (size_t k = at + call.size(); k < close; ++k) {
      if (std::isspace(static_cast<unsigned char>(text[k])) == 0) { targ += text[k]; }
    }
    if (targ.size() < 2 || targ.compare(targ.size() - 2, 2, "()") != 0) { continue; }

    // one or more adjacent string literals, and nothing else, as the argument
    i = skipSpace(text, close + 1);
    if (i >= text.size() || text[i] != '(') { continue; }
    i = skipSpace(text, i + 1);

    std::string lit;
    bool        any = false;
    while (i < text.size() && text[i] == '"') {
      size_t k = i + 1;
      while (k < text.size() && text[k] != '"') {
        k += (text[k] == '\\') ? 2 : 1;
      }
      if (k >= text.size()) { break; }
      lit += text.substr(i + 1, k - i - 1);
      any = true;
      i   = skipSpace(text, k + 1);
    }
    if (any && i < text.size() && text[i] == ')') {
      r.push_back(unescape(lit));
    }
  }
  return r;
}

/*
 * one compiled function, written for the model
 */
struct Export {
  std::ofstream                 out;
  std::set<std::string>         written;

  // the functions written for instance members (HOBBES_LEAN_MEMBERS), and
  // which member of which instance each generated function is, by the type
  // environment of the compiler that generated it
  std::ofstream                                            members;
  std::set<std::string>                                    membersWritten;
  std::map<std::pair<const TEnv*, std::string>, std::string> memberOf;

  // whether each expression is accepted under option Safe (HOBBES_LEAN_SAFE)
  std::ofstream         safe;
  std::set<std::string> safeWritten;
  bool                  checkingSafe = false;
  // where to write what the option's translation of an expression compiles
  // to, while that is compiled (instead of to the file of the expressions)
  std::string*          safeCase = nullptr;

  // the last closed function written, for the round trip below
  bool        lastIsCase = false;
  std::string lastTerm;
  std::string lastType;
  std::string lastValue;
  std::string lastWhy; // why not, where it is not a closed function inside the model
};
Export& exported() {
  static Export e;
  return e;
}

// the model's type check of each line written, made in this process
// (leancheck.H), where HOBBES_LEAN_CHECK_OUT names a file for the verdicts:
// one a line, in the order of the lines of HOBBES_LEAN_EXPORT.
// HOBBES_LEAN_CHECK_TIMES names a file for how long each took, in
// nanoseconds. A line the model gives another type than the compiler's, or
// none, is a failure of the run
struct Checked {
  bool          on = false;
  std::ofstream out;
  std::ofstream times;
  size_t        count  = 0;
  size_t        differ = 0;

  void line(const std::string& l) {
    auto        t0      = std::chrono::steady_clock::now();
    std::string verdict = hobbes_lean::leanCheck(l);
    auto        t1      = std::chrono::steady_clock::now();
    out << verdict << std::endl;
    if (times.is_open()) {
      times << std::chrono::duration_cast<std::chrono::nanoseconds>(t1 - t0).count() << "\n";
    }
    ++count;
    if (verdict.compare(0, 5, "typed") != 0 && verdict.compare(0, 8, "outside ") != 0) {
      std::cerr << "the model's type check: " << verdict << "\n  " << l << std::endl;
      ++differ;
    }
  }

  ~Checked() {
    if (on) {
      out.flush();
      times.flush();
      std::cerr << "the model's type check, in this process: " << count << " expressions, " << differ
                << " not at the compiler's type" << std::endl;
      if (differ != 0) {
        // (the tests have run and reported; this is the only place left to fail)
        std::_Exit(1);
      }
    }
  }
};
Checked& checked() {
  static Checked c;
  return c;
}

void write(const std::string& line) {
  // (the same expression is often compiled many times over)
  if (exported().written.insert(line).second) {
    exported().out << line << std::endl;
    if (checked().on) {
      checked().line(line);
    }
  }
}

// an instance a generator made: remember which of its members each function
// generated for it is
TClass::ResolutionObserver& resolutionsBefore() {
  static TClass::ResolutionObserver f;
  return f;
}
void noteMembers(const TClass::Resolution& r) {
  if (r.found.size() == 1 && r.found[0]->generatedBy >= 0) {
    for (const auto& m : r.found[0]->memberMapping()) {
      if (const Var* v = is<Var>(stripAssumptions(m.second))) {
        exported().memberOf[std::make_pair(r.tenv->root(), v->value())] =
          m.first + " of " + r.cls->name() + " " + str::cdelim(showNoSimpl(r.types), " ");
      }
    }
  }
  if (resolutionsBefore()) {
    resolutionsBefore()(r);
  }
}

// a function the compiler generated for an instance member, written as the
// test expressions are but never run: (case ...) with no value if it is
// closed, (open ...) if it uses names from outside it
void exportMember(const cc* c, const std::string& name, const ExprPtr& tree) {
  auto        of    = exported().memberOf.find(std::make_pair(c->typeEnv()->root(), name));
  std::string label = of == exported().memberOf.end() ? std::string("a generated definition") : of->second;
  std::string line;
  try {
    GlobalNames globals;
    Scope   s;
    s.globals = &globals;

    ExprPtr     e = stripAssumptions(tree);
    std::string t;
    std::string tty;
    if (const Fn* f = is<Fn>(e)) {
      // (it may call itself: see generatedTerm)
      Bind        self(s.env, Binder{name, {}});
      std::string argTy;
      std::string resTy;
      std::string body = function(f, typeOf(e), s, &argTy, &resTy);
      t   = "(fix " + argTy + " " + resTy + " " + body + ")";
      tty = "(fn " + argTy + " " + resTy + ")";
    } else {
      t   = term(e, s);
      tty = modelType(typeOf(e), s.tenv);
    }
    if (globals.empty()) {
      line = "(case " + quote(label) + " " + t + " " + tty + " (none))";
    } else {
      std::string gtys;
      for (const auto& g : globals) {
        gtys += (gtys.empty() ? "" : " ") + g.second;
      }
      line = "(open " + quote(label) + " (" + gtys + ") " + t + " " + tty + ")";
    }
  } catch (Outside& o) {
    line = "(skip " + quote(label) + " " + quote(o.what()) + ")";
  } catch (std::exception& ex) {
    line = "(skip " + quote(label) + " " + quote(std::string("cannot be written: ") + ex.what()) + ")";
  }
  if (exported().membersWritten.insert(line).second) {
    exported().members << line << std::endl;
  }
}

// whether an expression would be accepted under option Safe: the option's
// translation of it, typed again by the compiler that compiled it with the
// instances the option withholds withheld (as cc::setModuleOptions does).
// Gives the refusal, or nothing if it is accepted
struct WithoutPointerLengthPairs {
  cc*  c;
  bool was;
  explicit WithoutPointerLengthPairs(cc* c) : c(c), was(c->trustPointerLengthPairs()) {
    if (this->was) { this->c->trustPointerLengthPairs(false); }
  }
  ~WithoutPointerLengthPairs() {
    if (this->was) { this->c->trustPointerLengthPairs(true); }
  }
  WithoutPointerLengthPairs(const WithoutPointerLengthPairs&) = delete;
  WithoutPointerLengthPairs& operator=(const WithoutPointerLengthPairs&) = delete;
};

// whether an expression has an assignment to a place that an array index is
// on the way to (xs[i] <- v, xs[i].f <- v, xss[i][j] <- v)
bool placeHasIndex(const ExprPtr& e) {
  if (is<AIndex>(e) != nullptr) {
    return true;
  } else if (const Proj* pj = is<Proj>(e)) {
    return placeHasIndex(pj->record());
  } else if (const Assump* as = is<Assump>(e)) {
    return placeHasIndex(as->expr());
  }
  return false;
}
struct assignsThroughAnIndexF : public switchExprTyFn {
  mutable bool found = false;
  ExprPtr with(const Assign* v) const override {
    if (placeHasIndex(v->left())) {
      this->found = true;
    }
    return switchExprTyFn::with(v);
  }
};
bool assignsThroughAnIndex(const ExprPtr& e) {
  assignsThroughAnIndexF f;
  switchOf(e, f);
  return f.found;
}

std::string refusedUnderSafe(const cc::CompiledFunction& cf, ExprPtr* retyped, MonoTypePtr* retypedAs) {
  std::string refusal;
  ExprPtr     safe;
  try {
    safe = translateExprWithOpts(std::vector<std::string>{"Safe"}, cf.source, [&refusal](const std::string& why) { refusal = why; });
  } catch (std::exception& ex) {
    return ex.what();
  }
  if (!refusal.empty()) {
    return refusal;
  }

  // (as cc::unsafeCompileFn prepares the body of a function)
  str::seq names;
  for (const auto& n : cf.argNames) {
    names.push_back(writtenVarName(n));
  }
  ExprPtr body = hideLocalNames(safe, &names);
  TEnvPtr frame(new TEnv(cf.compiler->typeEnv()));
  for (size_t i = 0; i < names.size() && i < cf.argTypes.size(); ++i) {
    frame->bind(names[i], polytype(cf.argTypes[i]));
  }
  WithoutPointerLengthPairs withheld(cf.compiler);
  try {
    cf.compiler->unsweetenExpression(frame, assume(body, cf.resultType, cf.source->la()));
    // an assignment under the option compares every index on the way to the
    // place it assigns, whatever the compiler was told (cexpr.C). A compiler
    // that was told not to compare indexes compiled the test's expression
    // without those comparisons, so there the expression the option accepts
    // is not the one the test compiled, and it is compiled as well
    if (!cf.compiler->checkArrayBounds() && assignsThroughAnIndex(safe)) {
      *retypedAs = cf.resultType;
      *retyped   = safe;
      return "retyped";
    }
    return "";
  } catch (std::exception&) {
  }
  // the option has 'element' give an optional value, so an expression that
  // indexes an array can be accepted and not have the type its test asked for
  try {
    QualTypePtr as = cf.compiler->unsweetenExpression(frame, body)->type();
    // (to be compiled too, by exportSafe, where its type is one type)
    if (as && as->constraints().empty()) {
      *retypedAs = as->monoType();
      *retyped   = safe;
    }
    return "retyped";
  } catch (std::exception& ex) {
    return std::string("does not type: ") + ex.what();
  }
}

// what option Safe makes of a name on its own: the names the model's terms
// for memory that is not written, lengths that are set and indexes that are
// not checked are written from (termwriter.C), and two it has no reason to
// refuse. Written once to the file HOBBES_LEAN_SAFE names:
//
//   (deny "name" refused)       the option refuses it
//   (deny "name" "other")       the option has the name 'other' in its place
//   (deny "name" accepted)      the option leaves it as it is
void exportDenied() {
  for (const char* name : {"newArray", "newPrim", "newPrimZ", "unsafeSetLength", "saelem", "saacopy", "element", "salength", "length"}) {
    std::string made;
    try {
      std::string refusal;
      ExprPtr     safe = translateExprWithOpts(std::vector<std::string>{"Safe"}, var(name, LexicalAnnotation::null()), [&refusal](const std::string& why) { refusal = why; });
      const Var*  v    = is<Var>(safe);
      if (!refusal.empty()) {
        made = "refused";
      } else if (v != nullptr && v->value() != name) {
        made = quote(v->value());
      } else if (v != nullptr) {
        made = "accepted";
      } else {
        made = quote("not a name");
      }
    } catch (std::exception&) {
      made = "refused";
    }
    exported().safe << "(deny " << quote(name) << " " << made << ")" << std::endl;
  }
}

void exportSafe(const cc::CompiledFunction& cf, const std::string& src) {
  if (!exported().safe.is_open()) {
    return;
  }
  // (typing it again can compile something: that is not a test's expression)
  exported().checkingSafe = true;
  std::string why;
  ExprPtr     retyped;
  MonoTypePtr retypedAs;
  try {
    why = refusedUnderSafe(cf, &retyped, &retypedAs);
  } catch (...) {
    why = "does not type";
  }

  // accepted at another type: what the option makes of it is compiled too
  // (and run, if it is closed and inside the model), so that the model can
  // be asked about the expression the option accepts and not only about the
  // one the test compiled
  std::string translated;
  if (why == "retyped" && retyped && retypedAs) {
    std::string made;
    exported().safeCase = &made;
    try {
      // (the arguments under the names the expression has them by)
      str::seq names;
      for (const auto& n : cf.argNames) {
        names.push_back(writtenVarName(n));
      }
      WithoutPointerLengthPairs withheld(cf.compiler);
      cf.compiler->unsafeCompileFn(functy(cf.argTypes, retypedAs), names, retyped);
      size_t at = made.find('\x01');
      if (at != std::string::npos) {
        translated = made.substr(0, at) + quote(src) + made.substr(at + 1);
      }
    } catch (std::exception& ex) {
      translated = "(safeskip " + quote(src) + " " + quote(std::string("does not compile: ") + ex.what()) + ")";
    } catch (...) {
      translated = "(safeskip " + quote(src) + " " + quote("does not compile") + ")";
    }
    exported().safeCase = nullptr;
  }
  exported().checkingSafe = false;

  std::string line = "(safe " + quote(src) + " " + (why.empty() ? std::string("yes") : why == "retyped" ? why : quote(why)) + ")";
  if (exported().safeWritten.insert(line).second) {
    exported().safe << line << std::endl;
  }
  // (compiled without the comparisons: see 'unchecked' above)
  if (!cf.compiler->checkArrayBounds()) {
    std::string unchecked = "(unchecked " + quote(src) + ")";
    if (exported().safeWritten.insert(unchecked).second) {
      exported().safe << unchecked << std::endl;
    }
  }
  if (!translated.empty() && exported().safeWritten.insert(translated).second) {
    exported().safe << translated << std::endl;
  }
}

void exportFunction(const cc::CompiledFunction& cf) {
  // (the option's translation of an expression, compiled by exportSafe: it
  // is written under the source of the expression it translates)
  std::string* const safeCase = exported().safeCase;
  if (exported().checkingSafe && safeCase == nullptr) {
    return;
  }
  if (safeCase == nullptr) {
    exported().lastIsCase = false;
    exported().lastWhy    = "it uses names from outside it";
  }
  size_t first = 0;
  size_t read  = 0;
  takeGenerated(cf.compiler, &first, &read);
  if (exported().members.is_open()) {
    // (once all of them are known: one may refer to another)
    const auto& gds = cf.compiler->generatedDefinitions();
    for (size_t i = first; i < read; ++i) {
      exportMember(cf.compiler, gds[i].first, gds[i].second);
    }
  }

  // a function of no arguments is its body, and is run to see what it returns
  bool        thunk = cf.argTypes.size() == 1 && isUnit(cf.argTypes[0]);
  std::string src   = show(cf.source);
  if (!thunk) {
    src = "\\" + str::cdelim(cf.argNames, " ") + "." + src;
  }
  if (safeCase != nullptr) {
    exported().safeCase = nullptr; // (only the one function asked for)
    // (exportSafe puts the source of the expression this translates here)
    const std::string here(1, '\x01');
    try {
      const Written      w       = writeFunction(cf);
      const GlobalNames& globals = w.globals;
      const std::string& t       = w.term;
      const std::string& tty     = w.type;
      if (!globals.empty()) {
        std::string gtys;
        for (const auto& g : globals) {
          gtys += (gtys.empty() ? "" : " ") + g.second;
        }
        *safeCase = "(safeopen " + here + " (" + gtys + ") " + t + " " + tty + ")";
      } else {
        std::string value = thunk ? run(cf.code, cf.resultType) : std::string("(none)");
        if (thunk && value == "(none)") {
          value = runOptional(cf.code, cf.resultType);
        }
        *safeCase = "(safecase " + here + " " + t + " " + tty + " " + value + ")";
      }
    } catch (Outside& o) {
      *safeCase = "(safeskip " + here + " " + quote(o.what()) + ")";
    } catch (std::exception& ex) {
      *safeCase = "(safeskip " + here + " " + quote(std::string("stops with an error when run: ") + ex.what()) + ")";
    }
    return;
  }
  exportSafe(cf, src);

  try {
    const Written      w       = writeFunction(cf);
    const GlobalNames& globals = w.globals;
    const std::string& t       = w.term;
    const std::string& tty     = w.type;

    if (!globals.empty()) {
      std::string gtys;
      for (const auto& g : globals) {
        gtys += (gtys.empty() ? "" : " ") + g.second;
      }
      write("(open " + quote(src) + " (" + gtys + ") " + t + " " + tty + ")");
    } else {
      // closed, and inside the model, which has no effects outside the
      // arrays the expression makes for itself: running it changes nothing
      // for the test that is about to
      std::string value = thunk ? run(cf.code, cf.resultType) : std::string("(none)");
      write("(case " + quote(src) + " " + t + " " + tty + " " + value + ")");
      exported().lastIsCase = true;
      exported().lastTerm   = t;
      exported().lastType   = tty;
      exported().lastValue  = value;
    }
  } catch (Outside& o) {
    exported().lastWhy = o.what();
    write("(skip " + quote(src) + " " + quote(o.what()) + ")");
  } catch (std::exception& ex) {
    exported().lastWhy = std::string("stops with an error when run: ") + ex.what();
    write("(skip " + quote(src) + " " + quote(std::string("stops with an error when run: ") + ex.what()) + ")");
  }
}

/*
 * the way back: a term of the model as an expression for the compiler
 *
 * This is the inverse of the translation above, and what checks it. If a
 * term that was written for an expression is read back, compiled and written
 * again, it has to come out with the same type and value, and for the most
 * part as the same term. A translation that lost or changed something on the
 * way out shows up as a term that will not compile, or that comes back
 * different.
 */

// a model term or type as it is written: an atom, a string or a list
struct Sexp {
  enum Kind { Atom, Str, List } kind = List;
  std::string       text;
  std::vector<Sexp> items;

  bool isList(const char* head, size_t n) const {
    return kind == List && items.size() == n && items[0].kind == Atom && items[0].text == head;
  }
  bool headed(const char* head) const {
    return kind == List && !items.empty() && items[0].kind == Atom && items[0].text == head;
  }
};

struct NoWayBack : std::runtime_error {
  explicit NoWayBack(const std::string& what) : std::runtime_error(what) {}
};

Sexp readSexp(const std::string& s, size_t* i) {
  while (*i < s.size() && std::isspace(static_cast<unsigned char>(s[*i])) != 0) {
    ++*i;
  }
  if (*i == s.size()) {
    throw std::runtime_error("a line that ends inside a term");
  }
  Sexp r;
  if (s[*i] == '(') {
    ++*i;
    for (;;) {
      while (*i < s.size() && std::isspace(static_cast<unsigned char>(s[*i])) != 0) {
        ++*i;
      }
      if (*i == s.size()) {
        throw std::runtime_error("a list that is not closed");
      }
      if (s[*i] == ')') {
        ++*i;
        return r;
      }
      r.items.push_back(readSexp(s, i));
    }
  }
  if (s[*i] == '"') {
    r.kind = Sexp::Str;
    for (++*i; *i < s.size() && s[*i] != '"'; ++*i) {
      if (s[*i] == '\\' && *i + 1 < s.size()) {
        ++*i;
      }
      r.text += s[*i];
    }
    if (*i == s.size()) {
      throw std::runtime_error("a string that is not closed");
    }
    ++*i;
    return r;
  }
  r.kind = Sexp::Atom;
  while (*i < s.size() && std::isspace(static_cast<unsigned char>(s[*i])) == 0 && s[*i] != '(' && s[*i] != ')') {
    r.text += s[(*i)++];
  }
  return r;
}

std::string show(const Sexp& s);

// what a binder of the model stands for in the expression being built
struct Bound {
  std::string name;     // a variable, if not empty
  str::seq    members;  // else the arguments of a function: the members of the record it binds
  MonoTypes   types;    // and their types, each empty if it has no way back
  std::vector<bool> used; // and whether the function's body refers to each
};

struct Back {
  std::vector<Bound>       env;
  std::vector<std::string> tenv; // "" for the witness of an unpack, which has no name to write
  LexicalAnnotation        la;

  // (the compiler names the code of a recursive function after it, so no
  // two expressions may use one name)
  std::string name(const char* prefix) {
    static size_t fresh = 0;
    return std::string(".") + prefix + std::to_string(fresh++);
  }

  // an argument, at the type its function says it has: nothing else may fix
  // the type, where the function is not called or the argument not used
  ExprPtr argument(Bound& b, size_t i) {
    b.used[i] = true;
    return b.types[i] ? assume(var(b.members[i], la), b.types[i], la) : var(b.members[i], la);
  }

  MonoTypePtr type(const Sexp& t) {
    if (t.kind == Sexp::Atom) {
      return primty(t.text.c_str());
    }
    if (t.isList("tv", 2)) {
      size_t n = std::stoul(t.items[1].text);
      if (n >= tenv.size() || tenv[tenv.size() - 1 - n].empty()) {
        throw NoWayBack("a type that names the hidden type of an unpack");
      }
      return tvar(tenv[tenv.size() - 1 - n]);
    }
    if (t.isList("arr", 2)) {
      return arrayty(type(t.items[1]));
    }
    if (t.isList("farr", 3)) {
      return arrayty(type(t.items[1]), std::stoul(t.items[2].text));
    }
    if (t.isList("fn", 3) && t.items[1].headed("rec")) {
      MonoTypes ps;
      for (size_t i = 1; i < t.items[1].items.size(); ++i) {
        ps.push_back(type(t.items[1].items[i].items.at(1)));
      }
      return functy(ps, type(t.items[2]));
    }
    if (t.headed("rec")) {
      Record::Members ms;
      for (size_t i = 1; i < t.items.size(); ++i) {
        ms.push_back(Record::Member(t.items[i].items.at(0).text, type(t.items[i].items.at(1))));
      }
      if (ms.empty()) {
        throw NoWayBack("the record type with no members");
      }
      return Record::make(ms);
    }
    if (t.headed("variant")) {
      Variant::Members ms;
      for (size_t i = 1; i < t.items.size(); ++i) {
        ms.push_back(Variant::Member(t.items[i].items.at(0).text, type(t.items[i].items.at(1)), static_cast<unsigned int>(i - 1)));
      }
      return Variant::make(ms);
    }
    if (t.isList("mu", 2) || t.isList("ex", 2)) {
      // the compiler tells such types apart by the names of their variables,
      // so the same type has to get the same name wherever it is written
      std::string n = ".t" + std::to_string(std::hash<std::string>()(show(t)));
      tenv.push_back(n);
      MonoTypePtr body;
      try {
        body = type(t.items[1]);
      } catch (...) {
        tenv.pop_back();
        throw;
      }
      tenv.pop_back();
      return t.items[0].text == "mu" ? Recursive::make(n, body) : Exists::make(n, body);
    }
    throw NoWayBack("a type with no way back");
  }

  ExprPtr variable(size_t n) {
    if (n >= env.size()) {
      throw NoWayBack("a variable that nothing binds");
    }
    return var(env[env.size() - 1 - n].name, la);
  }

  ExprPtr call(const std::string& f, const Exprs& args) { return fncall(var(f, la), args, la); }

  // the arguments of a function, from the record type that stands for them
  Bound arguments(const Sexp& row) {
    if (!row.headed("rec")) {
      throw NoWayBack("a function of something other than a record of arguments");
    }
    Bound args;
    for (size_t i = 1; i < row.items.size(); ++i) {
      if (row.items[i].items.at(0).text != ".f" + std::to_string(i - 1)) {
        throw NoWayBack("a function of something other than a record of arguments");
      }
      args.members.push_back(name("a"));
      args.used.push_back(false);
      try {
        args.types.push_back(type(row.items[i].items.at(1)));
      } catch (NoWayBack&) {
        args.types.push_back(MonoTypePtr());
      }
    }
    return args;
  }

  // 'result' is the function's result type, where the term gives it
  ExprPtr function(const Sexp& row, const Sexp& body, const Sexp* result = nullptr) {
    Bound args = arguments(row);
    env.push_back(args);
    ExprPtr b;
    try {
      b = term(body);
    } catch (...) {
      env.pop_back();
      throw;
    }
    args = env.back();
    env.pop_back();
    // an argument the body ignores still has the type the function says
    for (size_t i = 0; i < args.members.size(); ++i) {
      if (!args.used[i] && args.types[i]) {
        b = ExprPtr(new Let(name("u"), assume(var(args.members[i], la), args.types[i], la), b, la));
      }
    }
    ExprPtr fn(new Fn(args.members, b, la));
    if (result != nullptr) {
      try {
        MonoTypePtr r = type(*result);
        for (const auto& t : args.types) {
          if (!t) {
            return fn;
          }
        }
        return assume(fn, functy(args.types, r), la);
      } catch (NoWayBack&) {
      }
    }
    return fn;
  }

  ExprPtr under(const std::string& n, const Sexp& body) {
    Bound b;
    b.name = n;
    env.push_back(b);
    ExprPtr r;
    try {
      r = term(body);
    } catch (...) {
      env.pop_back();
      throw;
    }
    env.pop_back();
    return r;
  }

  // whether a term is what is written for packLong, and of which characters
  static bool packedLong(const Sexp& t, std::vector<const Sexp*>* cs) {
    const Sexp* r = &t;
    for (size_t i = 1; i < 8; ++i) {
      if (!(r->isList("op2", 4) && r->items[1].text == "lor")) {
        return false;
      }
      const Sexp& sh = r->items[2];
      if (!(sh.isList("op2", 4) && sh.items[1].text == "lshl" && sh.items[2].isList("op1", 3) && sh.items[2].items[1].text == "c2l" &&
            sh.items[3].isList("long", 2) && sh.items[3].items[1].text == std::to_string(8 * (8 - i)))) {
        return false;
      }
      cs->push_back(&sh.items[2].items[2]);
      r = &r->items[3];
    }
    if (!(r->isList("op1", 3) && r->items[1].text == "c2l")) {
      return false;
    }
    cs->push_back(&r->items[2]);
    return true;
  }

  ExprPtr term(const Sexp& t) {
    if (t.isList("unit", 1)) { return ExprPtr(new Unit(la)); }
    if (t.isList("bool", 2)) { return ExprPtr(new Bool(t.items[1].text == "true", la)); }
    if (t.isList("char", 2)) { return ExprPtr(new Char(static_cast<char>(std::stoul(t.items[1].text)), la)); }
    if (t.isList("byte", 2)) { return ExprPtr(new Byte(static_cast<unsigned char>(std::stoul(t.items[1].text)), la)); }
    if (t.isList("short", 2)) { return ExprPtr(new Short(static_cast<short>(std::stol(t.items[1].text)), la)); }
    if (t.isList("int", 2)) { return ExprPtr(new Int(static_cast<int>(std::stol(t.items[1].text)), la)); }
    if (t.isList("long", 2)) { return ExprPtr(new Long(std::stol(t.items[1].text), la)); }
    if (t.isList("int128", 2)) { return ExprPtr(new Int128(fromDecimal(t.items[1].text), la)); }
    if (t.isList("float", 2)) {
      auto  b = static_cast<uint32_t>(std::stoul(t.items[1].text));
      float x;
      std::memcpy(&x, &b, sizeof(x));
      return ExprPtr(new Float(x, la));
    }
    if (t.isList("double", 2)) {
      uint64_t b = std::stoull(t.items[1].text);
      double   x;
      std::memcpy(&x, &b, sizeof(x));
      return ExprPtr(new Double(x, la));
    }
    if (t.isList("v", 2)) {
      size_t n = std::stoul(t.items[1].text);
      if (n < env.size() && env[env.size() - 1 - n].name.empty()) {
        // a function's arguments, taken together
        Bound&              b = env[env.size() - 1 - n];
        MkRecord::FieldDefs fs;
        for (size_t i = 0; i < b.members.size(); ++i) {
          fs.push_back(MkRecord::FieldDef(".f" + std::to_string(i), argument(b, i)));
        }
        return ExprPtr(new MkRecord(fs, la));
      }
      return variable(n);
    }
    if (t.isList("proj", 3)) {
      const Sexp& r = t.items[1];
      if (r.isList("v", 2)) {
        size_t n = std::stoul(r.items[1].text);
        if (n < env.size() && env[env.size() - 1 - n].name.empty()) {
          Bound& b = env[env.size() - 1 - n];
          for (size_t i = 0; i < b.members.size(); ++i) {
            if (t.items[2].text == ".f" + std::to_string(i)) {
              return argument(b, i);
            }
          }
          throw NoWayBack("an argument the function does not have");
        }
      }
      return ExprPtr(new Proj(term(r), t.items[2].text, la));
    }
    if (t.isList("op1", 3)) {
      if (t.items[1].text == "c2l") {
        throw NoWayBack("a character widened to a long, which only packLong does");
      }
      return call(t.items[1].text, list(term(t.items[2])));
    }
    if (t.isList("op2", 4)) {
      std::vector<const Sexp*> cs;
      if (packedLong(t, &cs)) {
        Exprs args;
        for (const Sexp* c : cs) {
          args.push_back(term(*c));
        }
        return call("packLong", args);
      }
      return call(t.items[1].text, list(term(t.items[2]), term(t.items[3])));
    }
    if (t.isList("if", 4)) {
      return call("if", list(term(t.items[1]), term(t.items[2]), term(t.items[3])));
    }
    if (t.isList("lam", 3)) {
      return function(t.items[1], t.items[2]);
    }
    if (t.isList("fix", 4)) {
      std::string f = name("f");
      Bound       self;
      self.name = f;
      env.push_back(self);
      ExprPtr fn;
      try {
        fn = function(t.items[1], t.items[3], &t.items[2]);
      } catch (...) {
        env.pop_back();
        throw;
      }
      env.pop_back();
      LetRec::Bindings bs;
      bs.push_back(LetRec::Binding(f, fn));
      return ExprPtr(new LetRec(bs, var(f, la), la));
    }
    if (t.isList("app", 3)) {
      Exprs       args;
      const Sexp* r = &t.items[2];
      while (r->isList("arg", 4) && r->items[1].text == ".f" + std::to_string(args.size())) {
        args.push_back(term(r->items[2]));
        r = &r->items[3];
      }
      if (!r->isList("rnil", 1)) {
        throw NoWayBack("a call whose arguments are not written out");
      }
      return ExprPtr(new App(term(t.items[1]), args, la));
    }
    if (t.isList("let", 3)) {
      if (t.items[1].isList("fix", 4)) {
        // a recursive function and the scope it is bound for: a letrec
        const Sexp& fix = t.items[1];
        std::string f   = name("f");
        Bound       self;
        self.name = f;
        env.push_back(self);
        LetRec::Bindings bs;
        ExprPtr          body;
        try {
          bs.push_back(LetRec::Binding(f, function(fix.items[1], fix.items[3], &fix.items[2])));
          body = term(t.items[2]);
        } catch (...) {
          env.pop_back();
          throw;
        }
        env.pop_back();
        return ExprPtr(new LetRec(bs, body, la));
      }
      std::string x = name("x");
      ExprPtr     e = term(t.items[1]);
      return ExprPtr(new Let(x, e, under(x, t.items[2]), la));
    }
    if (t.isList("rnil", 1)) {
      throw NoWayBack("the record with no members");
    }
    if (t.isList("rcons", 4)) {
      MkRecord::FieldDefs fs;
      const Sexp*         r = &t;
      while (r->isList("rcons", 4)) {
        fs.push_back(MkRecord::FieldDef(r->items[1].text, term(r->items[2])));
        r = &r->items[3];
      }
      if (!r->isList("rnil", 1)) {
        throw NoWayBack("a record that extends something other than a record written out");
      }
      return ExprPtr(new MkRecord(fs, la));
    }
    if (t.isList("inj", 4)) {
      return assume(ExprPtr(new MkVariant(t.items[2].text, term(t.items[3]), la)), type(t.items[1]), la);
    }
    if (t.isList("vcase", 5)) {
      // a chain of tests on one value, ending where no constructor is left:
      // a case with a branch for each
      std::string    v = name("s");
      ExprPtr        e = term(t.items[1]);
      Case::Bindings bs;
      const Sexp*    c = &t;
      Bound          rest;
      rest.name = v;
      size_t pushed = 0;
      try {
        for (;;) {
          std::string x = name("x");
          bs.push_back(Case::Binding(c->items[2].text, x, under(x, c->items[3])));
          env.push_back(rest);
          ++pushed;
          const Sexp& r = c->items[4];
          if (r.isList("absurd", 3) && r.items[2].isList("v", 2) && r.items[2].items[1].text == "0") {
            break;
          }
          if (!(r.isList("vcase", 5) && r.items[1].isList("v", 2) && r.items[1].items[1].text == "0")) {
            throw NoWayBack("a test on a variant that is not part of a chain over all its constructors");
          }
          c = &r;
        }
      } catch (...) {
        env.resize(env.size() - pushed);
        throw;
      }
      env.resize(env.size() - pushed);
      return ExprPtr(new Let(v, e, ExprPtr(new Case(var(v, la), bs, la)), la));
    }
    if (t.isList("absurd", 3)) {
      throw NoWayBack("a value of the variant with no constructors, outside a chain of tests");
    }
    if (t.isList("anil", 2) || t.isList("acons", 3)) {
      Exprs       es;
      const Sexp* a = &t;
      while (a->isList("acons", 3)) {
        es.push_back(term(a->items[1]));
        a = &a->items[2];
      }
      if (!a->isList("anil", 2)) {
        throw NoWayBack("an array that extends something other than an array written out");
      }
      return assume(ExprPtr(new MkArray(es, la)), arrayty(type(a->items[1])), la);
    }
    if (t.isList("aidx", 3) || t.isList("aidxU", 3)) {
      return ExprPtr(new AIndex(term(t.items[1]), term(t.items[2]), la));
    }
    if (t.isList("acell", 4) || t.isList("acellU", 4)) {
      return ExprPtr(new AIndex(term(t.items[2]), term(t.items[3]), la));
    }
    if (t.isList("alen", 2)) {
      return call("length", list(term(t.items[1])));
    }
    if (t.isList("acut", 3)) {
      return call("unsafeSetLength", list(term(t.items[1]), term(t.items[2])));
    }
    if (t.isList("anew", 3)) {
      return assume(call("newArray", list(term(t.items[2]))), arrayty(type(t.items[1])), la);
    }
    if (t.isList("anewz", 3)) {
      return assume(call("newArrayZ", list(term(t.items[2]))), arrayty(type(t.items[1])), la);
    }
    if (t.isList("aset", 4) || t.isList("asetU", 4)) {
      ExprPtr cell(new AIndex(term(t.items[1]), term(t.items[2]), la));
      return ExprPtr(new Assign(cell, term(t.items[3]), la));
    }
    if (t.isList("fnew", 3)) {
      return assume(call("newPrim", list(ExprPtr(new Unit(la)))), arrayty(type(t.items[1]), std::stoul(t.items[2].text)), la);
    }
    if (t.isList("flen", 2)) {
      return call("salength", list(term(t.items[1])));
    }
    if (t.isList("fidx", 3) || t.isList("fidxU", 3)) {
      return call("saelem", list(term(t.items[1]), term(t.items[2])));
    }
    if (t.isList("fset", 4) || t.isList("fsetU", 4)) {
      return ExprPtr(new Assign(call("saelem", list(term(t.items[1]), term(t.items[2]))), term(t.items[3]), la));
    }
    if (t.isList("fcopy", 4) || t.isList("fcopyU", 4)) {
      return call("saacopy", list(term(t.items[1]), term(t.items[2]), term(t.items[3])));
    }
    if (t.isList("rzero", 2)) {
      return assume(call("newPrimZ", list(ExprPtr(new Unit(la)))), type(t.items[1]), la);
    }
    if (t.isList("rnew", 2)) {
      return assume(call("newPrim", list(ExprPtr(new Unit(la)))), type(t.items[1]), la);
    }
    if (t.isList("rset", 4)) {
      ExprPtr member(new Proj(term(t.items[1]), t.items[2].text, la));
      return ExprPtr(new Assign(member, term(t.items[3]), la));
    }
    // (a stream's type, ^x.exists E.T: where an annotation gives it, the compiler solves E
    // for the type the value has, and the expression no longer has the type it was written at)
    if ((t.isList("roll", 3) || t.isList("unroll", 3)) && t.items[1].isList("mu", 2) && t.items[1].items[1].isList("ex", 2)) {
      throw NoWayBack("a value of a recursive type that hides a type");
    }
    if (t.isList("rtail", 2)) {
      throw NoWayBack("the tail of a record");
    }
    // (the compiler's type for the tail keeps the numbers its constructors have in the whole
    // variant, |b(1):int|, and the model's type for it has their names alone: read back at
    // that type, |b:int|, the tail is another type to the compiler and does not unify)
    if (t.isList("vlift", 3)) {
      throw NoWayBack("a variant taken as one of more constructors");
    }
    if (t.isList("roll", 3)) {
      return assume(call(".cast", list(term(t.items[2]))), type(t.items[1]), la);
    }
    if (t.isList("unroll", 3)) {
      MonoTypePtr from = type(t.items[1]);
      return assume(call(".cast", list(assume(term(t.items[2]), from, la))), unroll(from), la);
    }
    if (t.isList("pack", 3)) {
      return assume(ExprPtr(new Pack(term(t.items[2]), la)), type(t.items[1]), la);
    }
    if (t.isList("unpack", 3)) {
      std::string x = name("p");
      ExprPtr     e = term(t.items[1]);
      tenv.emplace_back("");
      ExprPtr b;
      try {
        b = under(x, t.items[2]);
      } catch (...) {
        tenv.pop_back();
        throw;
      }
      tenv.pop_back();
      return ExprPtr(new Unpack(x, e, b, la));
    }
    throw NoWayBack("a term with no way back");
  }
};

std::string show(const Sexp& s) {
  if (s.kind == Sexp::Atom) {
    return s.text;
  }
  if (s.kind == Sexp::Str) {
    return quote(s.text);
  }
  std::string r = "(";
  for (size_t i = 0; i < s.items.size(); ++i) {
    r += (i == 0 ? "" : " ") + show(s.items[i]);
  }
  return r + ")";
}

// start watching, if asked to, before any test makes a compiler
struct Watch {
  Watch() {
    const char* path = std::getenv("HOBBES_LEAN_EXPORT");
    if (path != nullptr && *path != '\0') {
      exported().out.open(path, std::ios::out | std::ios::trunc);
      if (!exported().out) {
        std::cerr << path << ": cannot write\n";
        std::exit(2);
      }
      cc::observeCompiledFunctions(&exportFunction);
    }
    const char* check = std::getenv("HOBBES_LEAN_CHECK_OUT");
    if (path != nullptr && *path != '\0' && check != nullptr && *check != '\0') {
      if (!hobbes_lean::leanCheckLinked()) {
        std::cerr << "HOBBES_LEAN_CHECK_OUT: this program was built without the model's type check (cmake -DHOBBES_LEAN_CHECK=ON)\n";
        std::exit(2);
      }
      checked().out.open(check, std::ios::out | std::ios::trunc);
      if (!checked().out) {
        std::cerr << check << ": cannot write\n";
        std::exit(2);
      }
      const char* times = std::getenv("HOBBES_LEAN_CHECK_TIMES");
      if (times != nullptr && *times != '\0') {
        checked().times.open(times, std::ios::out | std::ios::trunc);
      }
      checked().on = true;
    }
    const char* safe = std::getenv("HOBBES_LEAN_SAFE");
    if (path != nullptr && *path != '\0' && safe != nullptr && *safe != '\0') {
      exported().safe.open(safe, std::ios::out | std::ios::trunc);
      if (!exported().safe) {
        std::cerr << safe << ": cannot write\n";
        std::exit(2);
      }
      exportDenied();
    }
    const char* members = std::getenv("HOBBES_LEAN_MEMBERS");
    if (path != nullptr && *path != '\0' && members != nullptr && *members != '\0') {
      exported().members.open(members, std::ios::out | std::ios::trunc);
      if (!exported().members) {
        std::cerr << members << ": cannot write\n";
        std::exit(2);
      }
      resolutionsBefore() = TClass::observeResolutions(&noteMembers);
    }
  }
};
Watch watch;

} // namespace

// the expressions listed in the file HOBBES_LEAN_DIVERGENCES names (one
// compileFn<T()>("...") each), compiled so that they are written as the
// tests' are. One that does not compile is written as skipped
TEST(LeanDivergences, Listed) {
  const char* path = std::getenv("HOBBES_LEAN_DIVERGENCES");
  if (path == nullptr || *path == '\0') {
    return;
  }
  std::ifstream in(path);
  EXPECT_TRUE(static_cast<bool>(in));
  std::stringstream text;
  text << in.rdbuf();

  cc c;
  for (const auto& src : testExpressions(text.str())) {
    try {
      ExprPtr     e  = c.readExpr(src);
      MonoTypePtr ty = requireMonotype(c.unsweetenExpression(e)->type());
      c.unsafeCompileFn(functy(list(primty("unit")), ty), str::seq(), e);
    } catch (std::exception& ex) {
      write("(skip " + quote(src) + " " + quote(std::string("does not compile: ") + ex.what()) + ")");
    }
  }
}

// whether a term has an index or a count the compiler was told not to compare
// (aidxU and the like): read back, the compiler compares it, so a term whose
// value came from going past an array does not come back with that value
bool uncompared(const Sexp& t) {
  if (t.kind != Sexp::List) {
    return false;
  }
  if (!t.items.empty() && t.items[0].kind == Sexp::Atom) {
    for (const char* op : {"aidxU", "asetU", "acellU", "fidxU", "fsetU", "fcopyU"}) {
      if (t.items[0].text == op) {
        return true;
      }
    }
  }
  for (const auto& i : t.items) {
    if (uncompared(i)) {
      return true;
    }
  }
  return false;
}

// whether a run was stopped by the comparison of an index or a count with the
// length of an array (failArrayIndex and failArrayCount in eval/funcdefs.C)
bool stoppedPastAnArray(const std::string& why) {
  return why.find("Array index out of range") != std::string::npos ||
         why.find("Array length out of range") != std::string::npos;
}

// every closed expression in the file HOBBES_LEAN_ROUNDTRIP names (what a
// run of the tests wrote) that has a value: its term is read back as an
// expression, compiled and written again, and has to have the type and value
// it had. The outcome of each goes to the file HOBBES_LEAN_ROUNDTRIP_OUT names:
//
//   (same ...)        it came back as the same term
//   (alike ...)       as another term with the same type and value
//   (differ ...)      with another type or value, which fails the test
//   (uncompiled ...)  read back, the compiler would not take it
//   (noway ...)       the term has a part with no expression to read it as,
//                     or went past an array the compiler was told not to check
TEST(LeanRoundTrip, Written) {
  const char* path = std::getenv("HOBBES_LEAN_ROUNDTRIP");
  const char* dest = std::getenv("HOBBES_LEAN_ROUNDTRIP_OUT");
  if (path == nullptr || *path == '\0' || dest == nullptr || *dest == '\0') {
    return;
  }
  std::ifstream in(path);
  EXPECT_TRUE(static_cast<bool>(in));
  std::ofstream out(dest, std::ios::out | std::ios::trunc);
  EXPECT_TRUE(static_cast<bool>(out));

  cc     c;
  size_t differ = 0;
  for (std::string line; std::getline(in, line);) {
    if (line.compare(0, 6, "(case ") != 0) {
      continue;
    }
    size_t at = 0;
    Sexp   k  = readSexp(line, &at);
    if (k.items.size() != 5 || k.items[4].isList("none", 1)) {
      continue;
    }
    std::string src = quote(k.items[1].text);
    try {
      Back    back;
      ExprPtr e = back.term(k.items[2]);

      exported().lastIsCase = false;
      try {
        MonoTypePtr ty = requireMonotype(c.unsweetenExpression(e)->type());
        c.unsafeCompileFn(functy(list(primty("unit")), ty), str::seq(), e);
      } catch (std::exception& ex) {
        // the compiler has to infer again what the typed tree had settled,
        // and the term may not say enough for it to: not a difference, but
        // not a round trip either (lean/difftest.sh allows only a few)
        out << "(uncompiled " << src << " " << quote(ex.what()) << " " << quote(show(e)) << ")\n";
        continue;
      }
      const Export& x = exported();
      if (!x.lastIsCase && uncompared(k.items[2]) && stoppedPastAnArray(x.lastWhy)) {
        out << "(noway " << src << " " << quote("it was compiled without the comparison that stops it when read back: " + x.lastWhy) << ")\n";
      } else if (!x.lastIsCase) {
        out << "(differ " << src << " " << quote("read back and compiled, it is outside the model: " + x.lastWhy) << ")\n";
        ++differ;
      } else if (x.lastType != show(k.items[3])) {
        out << "(differ " << src << " " << quote("its type was " + show(k.items[3]) + " and is now " + x.lastType) << ")\n";
        ++differ;
      } else if (x.lastValue != show(k.items[4])) {
        out << "(differ " << src << " " << quote("its value was " + show(k.items[4]) + " and is now " + x.lastValue) << ")\n";
        ++differ;
      } else if (x.lastTerm == show(k.items[2])) {
        out << "(same " << src << ")\n";
      } else {
        out << "(alike " << src << ")\n";
      }
    } catch (NoWayBack& n) {
      out << "(noway " << src << " " << quote(n.what()) << ")\n";
    }
  }
  EXPECT_EQ(differ, size_t(0));
}

// whether a value, as written, is a double that is not a number. Which one
// an operation gives (its sign and payload) is the processor's choice and
// not the language's, so any is as good as another
bool isNaN(const std::string& value) {
  if (value.compare(0, 8, "(double ") != 0) {
    return false;
  }
  uint64_t b = std::stoull(value.substr(8));
  double   x;
  std::memcpy(&x, &b, sizeof(x));
  return x != x;
}

// every term in the file HOBBES_LEAN_GENERATED names (what 'difftest
// --generate' wrote: terms the model made, each with the type and value the
// model gives it), read as an expression, compiled and run. The compiler has
// to accept each and the code return the model's value. The outcome of each
// goes to the file HOBBES_LEAN_GENERATED_OUT names:
//
//   (agree ...)       the compiler's type and the code's value are the model's
//   (differ ...)      they are not, which fails the test
//   (uncompiled ...)  the compiler would not take the expression
//   (noway ...)       the term has a part with no expression to read it as
TEST(LeanGenerated, Written) {
  const char* path = std::getenv("HOBBES_LEAN_GENERATED");
  const char* dest = std::getenv("HOBBES_LEAN_GENERATED_OUT");
  if (path == nullptr || *path == '\0' || dest == nullptr || *dest == '\0') {
    return;
  }
  std::ifstream in(path);
  EXPECT_TRUE(static_cast<bool>(in));
  std::ofstream out(dest, std::ios::out | std::ios::trunc);
  EXPECT_TRUE(static_cast<bool>(out));

  // (a compiler keeps all it has compiled, so a long run takes a new one now and then)
  std::unique_ptr<cc> compiler;
  size_t              compiled = 0;
  size_t              differ   = 0;
  for (std::string line; std::getline(in, line);) {
    if (line.compare(0, 5, "(gen ") != 0) {
      continue;
    }
    if (compiled++ % 1000 == 0) {
      compiler.reset(new cc());
    }
    cc& c = *compiler;
    size_t at = 0;
    Sexp   k  = readSexp(line, &at);
    if (k.items.size() != 5) {
      continue;
    }
    std::string id = quote(k.items[1].text);
    // (should the compiler or the compiled code crash, this says on what)
    std::cout << "    " << k.items[1].text << std::endl;
    try {
      Back        back;
      ExprPtr     e = back.term(k.items[2]);
      MonoTypePtr ty;
      void*       code = nullptr;
      try {
        ty   = requireMonotype(c.unsweetenExpression(e)->type());
        code = c.unsafeCompileFn(functy(list(primty("unit")), ty), str::seq(), e);
      } catch (std::exception& ex) {
        out << "(uncompiled " << id << " " << quote(ex.what()) << " " << quote(show(e)) << ")" << std::endl;
        continue;
      }
      TyEnv       closed;
      std::string type  = modelType(ty, closed);
      std::string value = run(code, ty);
      if (type != show(k.items[3])) {
        out << "(differ " << id << " " << quote("the model's type is " + show(k.items[3]) + ", the compiler's " + type) << " " << quote(show(e)) << ")" << std::endl;
        ++differ;
      } else if (value != show(k.items[4]) && !(isNaN(value) && isNaN(show(k.items[4])))) {
        out << "(differ " << id << " " << quote("the model's value is " + show(k.items[4]) + ", the compiled code's " + value) << " " << quote(show(e)) << ")" << std::endl;
        ++differ;
      } else {
        out << "(agree " << id << ")" << std::endl;
      }
    } catch (NoWayBack& n) {
      out << "(noway " << id << " " << quote(n.what()) << ")" << std::endl;
    } catch (std::exception& ex) {
      out << "(differ " << id << " " << quote(std::string("the model gives it a value, and the compiled code stops: ") + ex.what()) << ")" << std::endl;
      ++differ;
    }
  }
  EXPECT_EQ(differ, size_t(0));
}
