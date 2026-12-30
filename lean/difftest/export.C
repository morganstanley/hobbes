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
 * 'retyped' is an expression the option accepts at another type than the
 * one its test compiled it at: the option has an array index give an
 * optional value (it writes 'elementM' for 'element').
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
 *   - a switch becomes its value bound once and a chain of equality tests;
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

namespace {

// raised for anything the model has no counterpart for
struct Outside : std::runtime_error {
  explicit Outside(const std::string& what) : std::runtime_error(what) {}
};

std::string quote(const std::string& s) {
  std::string r = "\"";
  for (char c : s) {
    if (c == '"' || c == '\\') {
      r += '\\';
      r += c;
    } else if (c == '\n' || c == '\r' || c == '\t') {
      r += ' ';
    } else {
      r += c;
    }
  }
  return r + "\"";
}

/*
 * types
 */

// the type variables in scope, innermost last. a name is a variable bound by
// a recursive or existential type; the empty string is the witness of an
// enclosing unpack
using TyEnv = std::vector<std::string>;

// the compiler gives the variable that an unpack binds its package's type
// with this type put where the hidden witness goes (unpackedType in type.C)
bool isUnpackedWitness(const MonoTypePtr& t) {
  if (const FixedArray* fa = is<FixedArray>(t)) {
    const Prim*  p = is<Prim>(fa->type());
    const TLong* n = is<TLong>(fa->length());
    return (p != nullptr) && p->name() == "char" && !p->representation() && (n != nullptr) && n->value() == 1;
  }
  return false;
}

std::string tyVar(const TyEnv& tenv, const std::string& name, const std::string& shown) {
  for (size_t i = tenv.size(); i > 0; --i) {
    if (tenv[i - 1] == name) {
      return "(tv " + std::to_string(tenv.size() - i) + ")";
    }
  }
  throw Outside("a type variable that nothing binds: " + shown);
}

std::string modelType(const MonoTypePtr& t, TyEnv& tenv);

std::string argumentRow(const MonoTypes& ps, TyEnv& tenv) {
  std::string r = "(rec";
  for (size_t i = 0; i < ps.size(); ++i) {
    r += " (" + quote(".f" + std::to_string(i)) + " " + modelType(ps[i], tenv) + ")";
  }
  return r + ")";
}

std::string modelType(const MonoTypePtr& t, TyEnv& tenv) {
  if (const Prim* p = is<Prim>(t)) {
    static const std::set<std::string> prims = {"unit", "bool", "char", "byte", "short", "int", "long", "int128", "float", "double"};
    if (!p->representation() && prims.count(p->name()) != 0) {
      return p->name();
    }
    // a type that a name was given to ('data bitvec = [byte]') is the type it names
    if (p->representation() && !is<TAbs>(p->representation())) {
      return modelType(p->representation(), tenv);
    }
    throw Outside("the type " + show(t));
  }
  // (a witness only where an unpack is open: elsewhere [:char|1:] is the array it says)
  if (isUnpackedWitness(t) && std::find(tenv.begin(), tenv.end(), std::string()) != tenv.end()) {
    return tyVar(tenv, "", show(t));
  }
  if (const TVar* v = is<TVar>(t)) {
    return tyVar(tenv, v->name(), show(t));
  }
  if (const Array* a = is<Array>(t)) {
    return "(arr " + modelType(a->type(), tenv) + ")";
  }
  // a fixed-length array carries its length in its type. One of no elements is a unit to
  // the compiler, with no address, and is left out
  if (const FixedArray* fa = is<FixedArray>(t)) {
    const TLong* n = is<TLong>(fa->length());
    if (n == nullptr) {
      throw Outside("a fixed-length array whose length is not a number");
    }
    if (n->value() <= 0) {
      throw Outside("a fixed-length array of no elements");
    }
    // (nor one of elements of no size, which are read without having been written)
    if (isUnit(fa->type())) {
      throw Outside("a fixed-length array of elements of no size");
    }
    return "(farr " + modelType(fa->type(), tenv) + " " + std::to_string(n->value()) + ")";
  }
  // an opaque type is what a C++ type is to Hobbes: a name. The model has no value of
  // one, so an expression at such a type can only pass along what it is given. (The
  // compiler also keeps whether the value is held in place or behind a pointer, and gives
  // a member held in place as the pointer when it is read: here both are the one type.)
  if (const OpaquePtr* o = is<OpaquePtr>(t)) {
    return "(ptr " + quote(o->name()) + ")";
  }
  if (const Record* r = is<Record>(t)) {
    // (the tail of a record is typed as the record with its first members hidden, under
    // names that begin '.p': Record::tailType in lang/type.C. The model's type for it has
    // the members that are left)
    std::string s      = "(rec";
    bool        hidden = true;
    for (const auto& m : r->members()) {
      hidden = hidden && m.field.substr(0, 2) == ".p";
      if (!hidden) {
        s += " (" + quote(m.field) + " " + modelType(m.type, tenv) + ")";
      }
    }
    return s + ")";
  }
  if (const Variant* v = is<Variant>(t)) {
    std::string s = "(variant";
    for (const auto& m : v->members()) {
      s += " (" + quote(m.selector) + " " + modelType(m.type, tenv) + ")";
    }
    return s + ")";
  }
  if (const Func* f = is<Func>(t)) {
    return "(fn " + argumentRow(f->parameters(), tenv) + " " + modelType(f->result(), tenv) + ")";
  }
  if (const Exists* e = is<Exists>(t)) {
    tenv.push_back(e->absTypeName());
    std::string body = modelType(e->absType(), tenv);
    tenv.pop_back();
    return "(ex " + body + ")";
  }
  if (const Recursive* r = is<Recursive>(t)) {
    tenv.push_back(r->recTypeName());
    std::string body = modelType(r->recType(), tenv);
    tenv.pop_back();
    return "(mu " + body + ")";
  }
  throw Outside("the type " + show(t));
}

/*
 * terms
 */

// one binder of the model. a function of several arguments binds one record,
// and its argument names are that record's members
struct Binder {
  std::string              name;
  std::vector<std::string> members;
};
using Env = std::vector<Binder>;

// a name the expression refers to that nothing in it binds, with its type
using Globals = std::vector<std::pair<std::string, std::string>>;

struct Scope {
  Env   env;
  TyEnv tenv;
  // where the names the expression takes from outside are collected, if it
  // may take any: each is the variable that many binders beyond the
  // expression's own
  Globals* globals = nullptr;
  // a generated function is written out once and put wherever it is used, so
  // the names it takes from outside are left as marks until it is put there
  bool marksGlobals = false;
};

// a mark for a name from outside, under that many binders of the function it is in
const char markOpen  = '\x01';
const char markSep   = '\x1f';
const char markClose = '\x02';
std::string globalMark(const std::string& name, const std::string& mty, size_t depth) {
  return std::string(1, markOpen) + name + markSep + mty + markSep + std::to_string(depth) + markClose;
}

// the variable a name from outside is, under that many binders
std::string globalVariable(const std::string& name, const std::string& mty, size_t depth, Scope& s) {
  size_t k = 0;
  while (k < s.globals->size() && ((*s.globals)[k].first != name || (*s.globals)[k].second != mty)) {
    ++k;
  }
  if (k == s.globals->size()) {
    s.globals->push_back(std::make_pair(name, mty));
  }
  return "(v " + std::to_string(depth + k) + ")";
}

std::string global(const std::string& name, const MonoTypePtr& ty, Scope& s) {
  // a C++ object passed as one of its base classes has its pointer adjusted by one of
  // these where it is passed (ObjUnqualify in lang/preds/subtype/obj.C). The function it
  // is passed to is left with the type it had before, which takes the derived class, so
  // the expression as the compiler leaves it is not typed by its own annotations
  if (name == ".adjustPtr" || name == ".adjustVtblPtr") {
    throw Outside("a C++ object passed as one of its base classes");
  }
  if (s.globals == nullptr && !s.marksGlobals) {
    throw Outside("the global " + name);
  }
  TyEnv       closed;
  std::string mty = modelType(ty, closed);
  if (s.marksGlobals) {
    return globalMark(name, mty, s.env.size());
  }
  return globalVariable(name, mty, s.env.size(), s);
}

// a generated function's term where it is used: each name it takes from
// outside is a variable beyond the binders around the use and its own
std::string placeGlobals(const std::string& t, Scope& s) {
  std::string out;
  size_t      i = 0;
  while (true) {
    size_t m = t.find(markOpen, i);
    if (m == std::string::npos) {
      out.append(t, i, std::string::npos);
      return out;
    }
    out.append(t, i, m - i);
    size_t a = t.find(markSep, m);
    size_t b = t.find(markSep, a + 1);
    size_t c = t.find(markClose, b + 1);
    std::string name  = t.substr(m + 1, a - m - 1);
    std::string mty   = t.substr(a + 1, b - a - 1);
    size_t      depth = std::stoul(t.substr(b + 1, c - b - 1)) + s.env.size();
    if (s.marksGlobals) {
      out += globalMark(name, mty, depth);
    } else if (s.globals == nullptr) {
      throw Outside("the global " + name);
    } else {
      out += globalVariable(name, mty, depth, s);
    }
    i = c + 1;
  }
}

// removes a binder when it goes out of scope, however the scope is left
struct Bind {
  Env& env;
  Bind(Env& env, const Binder& b) : env(env) { env.push_back(b); }
  ~Bind() { env.pop_back(); }
  Bind(const Bind&) = delete;
  Bind& operator=(const Bind&) = delete;
};

bool local(const Env& env, const std::string& name, std::string* ref) {
  for (size_t i = env.size(); i > 0; --i) {
    const Binder& b   = env[i - 1];
    std::string   var = "(v " + std::to_string(env.size() - i) + ")";
    if (b.name == name && !name.empty()) {
      *ref = var;
      return true;
    }
    for (size_t k = b.members.size(); k > 0; --k) {
      if (b.members[k - 1] == name) {
        *ref = "(proj " + var + " " + quote(".f" + std::to_string(k - 1)) + ")";
        return true;
      }
    }
  }
  return false;
}

const MonoTypePtr& typeOf(const ExprPtr& e) {
  if (!e->type()) {
    throw Outside("an expression the compiler left untyped");
  }
  if (!e->type()->constraints().empty()) {
    throw Outside("a type with unresolved constraints");
  }
  return e->type()->monoType();
}

ExprPtr stripAssumptions(ExprPtr e) {
  while (const Assump* a = is<Assump>(e)) {
    e = a->expr();
  }
  return e;
}

template <typename T, typename Bits>
std::string bits(T x) {
  Bits b = 0;
  static_assert(sizeof(b) == sizeof(x), "bit pattern of the wrong width");
  std::memcpy(&b, &x, sizeof(b));
  return std::to_string(b);
}

std::string term(const ExprPtr& e, Scope& s);
bool zeroable(const MonoTypePtr& t);
bool indexIsChecked();

// an int128 as the model writes one, in decimal with its sign
std::string decimal(int128_t x) {
  std::ostringstream ss;
  printInt128(ss, x);
  return ss.str();
}

int128_t fromDecimal(const std::string& s) {
  // (built up as a negative number, so that the least one is read too)
  const bool neg = !s.empty() && s[0] == '-';
  int128_t   x   = 0;
  for (size_t i = neg ? 1 : 0; i < s.size(); ++i) {
    x = x * 10 - (s[i] - '0');
  }
  return neg ? x : -x;
}

// the built-in operators the model has, by the names the compiler binds them
// to (DiffTest.lean gives each its meaning). every other global is outside
// the model, which matters beyond the translation: an expression is only run
// here once all of it is known to be inside the model, where nothing has an
// effect
const std::set<std::string>& modelOperators1() {
  static const std::set<std::string> ops = {
    "not", "sneg", "ineg", "lneg", "i16neg", "fneg", "dneg",
    "b2i", "b2l", "i2d", "i2f", "i2l", "l2d", "l2f", "l2i16", "s2i", "f2d", "tl2i", "ti162l", "ti2s", "ti2b", "tl2b"};
  return ops;
}

const std::set<std::string>& modelOperators2() {
  static const std::set<std::string> ops = [] {
    // (no crem, bdiv or brem: the model has no division at char and byte yet)
    std::set<std::string> r = {"fdiv", "ddiv", "sdiv", "idiv", "ldiv", "i16div", "srem", "irem", "lrem", "i16rem"};
    for (const char* p : {"b", "i", "l", "i16"}) {
      for (const char* o : {"and", "or", "xor", "shl", "lshr", "ashr"}) {
        r.insert(std::string(p) + o);
      }
    }
    for (const char* p : {"c", "b", "s", "i", "l", "i16", "f", "d"}) {
      for (const char* o : {"add", "sub", "mul", "eq", "neq", "lt", "lte", "gt", "gte"}) {
        r.insert(std::string(p) + o);
      }
    }
    return r;
  }();
  return ops;
}

std::string function(const Fn* f, const MonoTypePtr& fty, Scope& s, std::string* argTy, std::string* resTy);

/*
 * the functions the compiler writes while it resolves constraints, one for
 * each type class instance member that is used (.rfn.tN). the compiler is
 * made to keep their typed trees (cc::KeepGeneratedDefinitions), and main
 * copies them here. a reference to one becomes its definition, written out
 * in place: a definition has no variable free, and a name it takes from outside
 * is marked in it and becomes a variable where it is put (placeGlobals)
 */
struct Generated {
  ExprPtr     tree;
  enum { Untranslated, InProgress, Inside, Excluded } state = Untranslated;
  std::string term;   // when Inside
  std::string reason; // when Excluded
};
// (each compiler numbers the functions it generates for itself, so they are kept apart)
const cc*& exporting() {
  static const cc* c = nullptr;
  return c;
}
std::map<std::string, Generated>& generated() {
  static std::map<const cc*, std::map<std::string, Generated>> defs;
  return defs[exporting()];
}

// the tables of the boot scripts that are written out where they are used:
// nybBCounts (farrfilt.hob), the number of bits set in each byte, which
// bvCount8 reads and nothing writes
bool constantTable(const std::string& name) {
  return name == "nybBCounts";
}

bool generatedTerm(const std::string& name, std::string* out) {
  auto d = generated().find(name);
  if (d == generated().end()) {
    // a function that was defined at one type ('newBitvec') is not among the generated
    // definitions, and is written out in place as they are. Only a function: any other
    // value is made once, and writing its definition at each use would make it again.
    // The one exception is a table of the boot scripts that is a literal and that nothing
    // writes to (constantTable): made again at each use, it is the same table
    ExprPtr def = (exporting() == nullptr || name.empty()) ? ExprPtr() : exporting()->globalDefinition(name);
    if (!def || (is<Fn>(stripAssumptions(def)) == nullptr && !constantTable(name))) {
      return false;
    }
    d = generated().insert(std::make_pair(name, Generated())).first;
    d->second.tree = def;
  }
  Generated& g = d->second;
  if (g.state == Generated::InProgress) {
    // the model's recursive functions each refer to themselves alone
    throw Outside("functions that are defined in terms of each other");
  }
  if (g.state == Generated::Untranslated) {
    g.state = Generated::InProgress;
    try {
      Scope   s;
      s.marksGlobals = true;
      ExprPtr e = stripAssumptions(g.tree);
      if (const Fn* f = is<Fn>(e)) {
        // it may call itself, so it is the model's recursive function, with
        // its own name bound around its arguments
        Bind        self(s.env, Binder{name, {}});
        std::string argTy;
        std::string resTy;
        std::string body = function(f, typeOf(e), s, &argTy, &resTy);
        g.term = "(fix " + argTy + " " + resTy + " " + body + ")";
      } else {
        g.term = term(e, s);
      }
      g.state = Generated::Inside;
    } catch (Outside& o) {
      g.state  = Generated::Excluded;
      g.reason = o.what();
    } catch (...) {
      // (not left in progress, which would have every later use of it read as a cycle)
      g.state = Generated::Untranslated;
      throw;
    }
  }
  if (g.state == Generated::Excluded) {
    throw Outside(g.reason);
  }
  *out = g.term;
  return true;
}

std::string function(const Fn* f, const MonoTypePtr& fty, Scope& s, std::string* argTy, std::string* resTy) {
  const Func* ft = is<Func>(fty);
  if (ft == nullptr) {
    throw Outside("a function whose type is not a function type");
  }
  MonoTypes ps = ft->parameters();
  if (ps.size() != f->varNames().size()) {
    throw Outside("a function whose type and argument list disagree");
  }
  *argTy = argumentRow(ps, s.tenv);
  *resTy = modelType(ft->result(), s.tenv);

  Bind args(s.env, Binder{"", f->varNames()});
  return term(f->body(), s);
}

// a default branch stands for a branch at each constructor the case does not
// name, which ignores the constructor's value
std::string caseChain(const Case* c, const Variant::Members& ms, size_t i, const std::string& scrutinee, const std::string& resultTy, Scope& s) {
  if (i == ms.size()) {
    return "(absurd " + resultTy + " " + scrutinee + ")";
  }
  std::string name;
  ExprPtr     body;
  for (const auto& b : c->bindings()) {
    if (b.selector == ms[i].selector) {
      name = b.vname;
      body = b.exp;
    }
  }
  if (!body) {
    body = c->defaultExpr();
  }
  if (!body) {
    throw Outside("a case that does not name every constructor");
  }
  std::string branch;
  {
    Bind payload(s.env, Binder{name, {}});
    branch = term(body, s);
  }
  Bind rest(s.env, Binder{"", {}});
  return "(vcase " + scrutinee + " " + quote(ms[i].selector) + " " + branch + " " + caseChain(c, ms, i + 1, "(v 0)", resultTy, s) + ")";
}

// a switch is a chain of equality tests on its value, which is bound once
std::string switchChain(const Switch* sw, Scope& s) {
  if (!sw->defaultExpr()) {
    throw Outside("a switch without a default branch");
  }
  static const std::map<std::string, std::string> eqs = {{"char", "ceq"}, {"byte", "beq"}, {"short", "seq"}, {"int", "ieq"}, {"long", "leq"}, {"int128", "i16eq"}};
  const Prim* p  = is<Prim>(typeOf(sw->expr()));
  auto        eq = (p == nullptr || p->representation()) ? eqs.end() : eqs.find(p->name());
  if (eq == eqs.end()) {
    throw Outside("a switch over the type " + show(typeOf(sw->expr())));
  }
  std::string value = term(sw->expr(), s);
  Bind        var(s.env, Binder{"", {}});
  std::string out   = term(sw->defaultExpr(), s);
  for (size_t i = sw->bindings().size(); i > 0; --i) {
    const auto& b = sw->bindings()[i - 1];
    out = "(if (op2 " + quote(eq->second) + " (v 0) " + term(b.value, s) + ") " + term(b.exp, s) + " " + out + ")";
  }
  return "(let " + value + " " + out + ")";
}

std::string apply(const App* a, Scope& s) {
  ExprPtr fn = stripAssumptions(a->fn());

  std::string ignored;
  if (const Var* v = is<Var>(fn)) {
    if (!local(s.env, v->value(), &ignored)) {
      const std::string& name = v->value();
      const Exprs&       args = a->args();

      if (name == "if" && args.size() == 3) {
        return "(if " + term(args[0], s) + " " + term(args[1], s) + " " + term(args[2], s) + ")";
      }
      if (name == "id" && args.size() == 1) {
        return term(args[0], s);
      }
      if ((name == ".recordTail" || name == ".recordHeadValue") && args.size() == 1) {
        // the tail of a record is the same record from its second member on, and the
        // tail of a record of one member is the unit value (recTail in eval/func.C)
        const Record* rt = is<Record>(typeOf(args[0]));
        if (rt == nullptr || rt->members().empty()) {
          throw Outside("the global " + name);
        }
        // a record with padding between its members has members that are not seen,
        // which the model's records do not have: the tail leaves them out with the first
        const Record* tt     = is<Record>(rt->tailType());
        bool          hidden = true;
        for (const auto& m : rt->members()) {
          bool pad = m.field.substr(0, 2) == ".p";
          if (pad && !hidden) {
            throw Outside("the tail of a record with padding");
          }
          hidden = hidden && pad;
        }
        if (name == ".recordHeadValue") {
          return "(proj " + term(args[0], s) + " " + quote(rt->headMember().field) + ")";
        }
        if (tt == nullptr) {
          return "(let " + term(args[0], s) + " (unit))";
        }
        return "(rtail " + term(args[0], s) + ")";
      }
      if (name == ".cast" && args.size() == 1) {
        // roll and unroll are casts between a recursive type and its unrolling
        const Func* ft = is<Func>(typeOf(fn));
        if (ft != nullptr && ft->parameters().size() == 1) {
          MonoTypePtr from = ft->parameters()[0];
          MonoTypePtr to   = ft->result();
          if (is<Recursive>(to) != nullptr && *unroll(to) == *from) {
            return "(roll " + modelType(to, s.tenv) + " " + term(args[0], s) + ")";
          }
          if (is<Recursive>(from) != nullptr && *unroll(from) == *to) {
            return "(unroll " + modelType(from, s.tenv) + " " + term(args[0], s) + ")";
          }
        }
        // a cast between a type that a name was given to and the type it names is the value
        if (ft != nullptr && ft->parameters().size() == 1) {
          bool same = false;
          try {
            same = modelType(ft->parameters()[0], s.tenv) == modelType(ft->result(), s.tenv);
          } catch (const Outside&) {
          }
          if (same) {
            return term(args[0], s);
          }
        }
        throw Outside("a cast other than roll or unroll");
      }
      if (name == "length" && args.size() == 1 && is<Array>(typeOf(args[0])) != nullptr) {
        return "(alen " + term(args[0], s) + ")";
      }
      if (name == "salength" && args.size() == 1) {
        return "(flen " + term(args[0], s) + ")";
      }
      if (name == "saelem" && args.size() == 2) {
        return std::string(indexIsChecked() ? "(fidx " : "(fidxU ") + term(args[0], s) + " " + term(args[1], s) + ")";
      }
      if (name == "saacopy" && args.size() == 3) {
        return std::string(indexIsChecked() ? "(fcopy " : "(fcopyU ") + term(args[0], s) + " " + term(args[1], s) + " " + term(args[2], s) + ")";
      }
      if (name == "unsafeSetLength" && args.size() == 2) {
        return "(acut " + term(args[0], s) + " " + term(args[1], s) + ")";
      }
      if ((name == "newArray" || name == "newArrayZ") && args.size() == 1) {
        const Func*  ft = is<Func>(typeOf(fn));
        const Array* at = (ft == nullptr) ? nullptr : is<Array>(ft->result());
        if (at == nullptr) {
          throw Outside("a new array at a type that is not an array type");
        }
        return std::string(name == "newArrayZ" ? "(anewz " : "(anew ") + modelType(at->type(), s.tenv) + " " + term(args[0], s) + ")";
      }
      if ((name == "newPrim" || name == "newPrimZ") && args.size() == 1) {
        // a new value of the type with one value is that value
        const Func* ft = is<Func>(typeOf(fn));
        const Prim* pt = (ft == nullptr) ? nullptr : is<Prim>(ft->result());
        if (pt != nullptr && pt->name() == "unit" && !pt->representation()) {
          return "(let " + term(args[0], s) + " (unit))";
        }
        // a new fixed-length array has its elements, none of them written
        const FixedArray* fat = (ft == nullptr || name != "newPrim") ? nullptr : is<FixedArray>(ft->result());
        if (fat != nullptr) {
          std::string ty = modelType(ft->result(), s.tenv);   // (farr T n)
          return "(let " + term(args[0], s) + " (fnew" + ty.substr(5) + ")";
        }
        // a zeroed record is the record of its members' zeros, a zeroed array has a zero
        // in each element
        if (name == "newPrimZ" && ft != nullptr && (is<Record>(ft->result()) != nullptr || is<FixedArray>(ft->result()) != nullptr)) {
          // (a member that has no zero in the model, as an array, is one not written)
          if (!zeroable(ft->result())) {
            if (is<Record>(ft->result()) == nullptr) {
              throw Outside("a zeroed value of the type " + show(ft->result()));
            }
            return "(let " + term(args[0], s) + " (rzerou " + modelType(ft->result(), s.tenv) + "))";
          }
          return "(let " + term(args[0], s) + " (rzero " + modelType(ft->result(), s.tenv) + "))";
        }
        // a new record has its members, none of them written
        if (name == "newPrim" && ft != nullptr && is<Record>(ft->result()) != nullptr) {
          return "(let " + term(args[0], s) + " (rnew " + modelType(ft->result(), s.tenv) + "))";
        }
        throw Outside("the global " + name);
      }
      if (name == "packLong" && args.size() == 8) {
        // eight characters as the bytes of a long, first character highest:
        // each is widened, shifted into place and or-ed with the rest, in
        // the order packLongF (lib/hobbes/eval/func.C) builds them
        std::string packed = "(op1 \"c2l\" " + term(args[7], s) + ")";
        for (size_t i = 7; i > 0; --i) {
          std::string shifted = "(op2 \"lshl\" (op1 \"c2l\" " + term(args[i - 1], s) + ") (long " + std::to_string(8 * (8 - i)) + "))";
          packed = "(op2 \"lor\" " + shifted + " " + packed + ")";
        }
        return packed;
      }
      if (args.size() == 1 && modelOperators1().count(name) != 0) {
        return "(op1 " + quote(name) + " " + term(args[0], s) + ")";
      }
      if (args.size() == 2 && modelOperators2().count(name) != 0) {
        return "(op2 " + quote(name) + " " + term(args[0], s) + " " + term(args[1], s) + ")";
      }
    }
  }

  std::string args = "(rnil)";
  for (size_t i = a->args().size(); i > 0; --i) {
    args = "(arg " + quote(".f" + std::to_string(i - 1)) + " " + term(a->args()[i - 1], s) + " " + args + ")";
  }
  return "(app " + term(fn, s) + " " + args + ")";
}

// The model's recursive function refers to itself alone, and a letrec may bind
// several functions that can each refer to any of them. Where none refers to
// another that refers back to it, they can be bound one at a time, each after
// the ones it refers to: this is that order. (The pattern-match compiler
// makes such letrecs, one function for each row's result.)
std::vector<size_t> letrecOrder(const LetRec* l) {
  const auto&                   bs = l->bindings();
  std::vector<std::set<size_t>> uses(bs.size());
  for (size_t i = 0; i < bs.size(); ++i) {
    VarSet fvs = freeVars(bs[i].second);
    for (size_t j = 0; j < bs.size(); ++j) {
      if (j != i && fvs.count(bs[j].first) != 0) {
        uses[i].insert(j);
      }
    }
  }

  std::vector<size_t> order;
  std::vector<bool>   placed(bs.size(), false);
  while (order.size() < bs.size()) {
    size_t before = order.size();
    for (size_t i = 0; i < bs.size(); ++i) {
      bool ready = !placed[i];
      for (size_t j : uses[i]) {
        ready = ready && placed[j];
      }
      if (ready) {
        placed[i] = true;
        order.push_back(i);
      }
    }
    if (order.size() == before) {
      throw Outside("functions that are defined in terms of each other");
    }
  }
  return order;
}

// the functions of a letrec from the i-th of that order on, each bound for
// the ones after it and for the letrec's body
std::string letrecChain(const LetRec* l, const std::vector<size_t>& order, size_t i, Scope& s) {
  if (i == order.size()) {
    return term(l->bodyExpr(), s);
  }
  const auto& b  = l->bindings()[order[i]];
  ExprPtr     be = stripAssumptions(b.second);
  const Fn*   f  = is<Fn>(be);
  if (f == nullptr) {
    throw Outside("a letrec of something other than a function");
  }
  Bind        self(s.env, Binder{b.first, {}});
  std::string argTy;
  std::string resTy;
  std::string body = function(f, typeOf(be), s, &argTy, &resTy);
  return "(let (fix " + argTy + " " + resTy + " " + body + ") " + letrecChain(l, order, i + 1, s) + ")";
}

// whether the compiler that made the expression compares an index with the
// length of its array (cc::checkArrayBounds): the model has both kinds of
// index, aidx and aset that do and aidxU and asetU that do not
bool indexIsChecked() {
  return exporting() == nullptr || exporting()->checkArrayBounds();
}

// whether the model has what newPrimZ gives at a type: a zero of a primitive
// type, or a record of such
bool zeroable(const MonoTypePtr& t) {
  if (const Prim* p = is<Prim>(t)) {
    static const std::set<std::string> prims = {"unit", "bool", "char", "byte", "short", "int", "long", "int128", "float", "double"};
    return !p->representation() && prims.count(p->name()) != 0;
  }
  if (const Record* r = is<Record>(t)) {
    for (const auto& m : r->members()) {
      if (!zeroable(m.type)) { return false; }
    }
    return true;
  }
  // (the model writes each element's zero out, so not an array of very many)
  if (const FixedArray* fa = is<FixedArray>(t)) {
    const TLong* n = is<TLong>(fa->length());
    return n != nullptr && n->value() > 0 && n->value() <= 256 && zeroable(fa->type());
  }
  return false;
}

std::string term(const ExprPtr& ae, Scope& s) {
  ExprPtr e = stripAssumptions(ae);

  if (is<Unit>(e) != nullptr) { return "(unit)"; }
  if (const Bool*   x = is<Bool>(e))   { return std::string("(bool ") + (x->value() ? "true" : "false") + ")"; }
  if (const Char*   x = is<Char>(e))   { return "(char " + std::to_string(static_cast<unsigned int>(static_cast<unsigned char>(x->value()))) + ")"; }
  if (const Byte*   x = is<Byte>(e))   { return "(byte " + std::to_string(static_cast<unsigned int>(x->value())) + ")"; }
  if (const Short*  x = is<Short>(e))  { return "(short " + std::to_string(x->value()) + ")"; }
  if (const Int*    x = is<Int>(e))    { return "(int " + std::to_string(x->value()) + ")"; }
  if (const Long*   x = is<Long>(e))   { return "(long " + std::to_string(x->value()) + ")"; }
  if (const Int128* x = is<Int128>(e)) { return "(int128 " + decimal(x->value()) + ")"; }
  if (const Float*  x = is<Float>(e))  { return "(float " + bits<float, uint32_t>(x->value()) + ")"; }
  if (const Double* x = is<Double>(e)) { return "(double " + bits<double, uint64_t>(x->value()) + ")"; }

  if (const Var* v = is<Var>(e)) {
    std::string ref;
    if (local(s.env, v->value(), &ref)) {
      return ref;
    }
    if (generatedTerm(v->value(), &ref)) {
      return placeGlobals(ref, s);
    }
    if (v->value().compare(0, 5, ".rfn.") == 0) {
      throw Outside("a function a type class instance stands for");
    }
    // an operator passed as a value is the function of its arguments that applies it
    if (const Func* ft = is<Func>(typeOf(e))) {
      const MonoTypes& ps = ft->parameters();
      const std::string& name = v->value();
      std::string x = "(proj (v 0) \".f0\")";
      std::string y = "(proj (v 0) \".f1\")";
      if (name == "length" && ps.size() == 1 && is<Array>(ps[0]) != nullptr) {
        return "(lam (rec (\".f0\" " + modelType(ps[0], s.tenv) + ")) (alen " + x + "))";
      }
      if (ps.size() == 1 && modelOperators1().count(name) != 0) {
        return "(lam (rec (\".f0\" " + modelType(ps[0], s.tenv) + ")) (op1 " + quote(name) + " " + x + "))";
      }
      if (ps.size() == 2 && modelOperators2().count(name) != 0) {
        return "(lam (rec (\".f0\" " + modelType(ps[0], s.tenv) + ") (\".f1\" " + modelType(ps[1], s.tenv) + ")) (op2 " + quote(name) + " " + x + " " + y + "))";
      }
    }
    return global(v->value(), typeOf(e), s);
  }
  if (const Let* l = is<Let>(e)) {
    std::string bound = term(l->varExpr(), s);
    Bind        var(s.env, Binder{l->var(), {}});
    return "(let " + bound + " " + term(l->bodyExpr(), s) + ")";
  }
  if (const LetRec* l = is<LetRec>(e)) {
    return letrecChain(l, letrecOrder(l), 0, s);
  }
  if (const Fn* f = is<Fn>(e)) {
    std::string argTy;
    std::string resTy;
    std::string body = function(f, typeOf(e), s, &argTy, &resTy);
    return "(lam " + argTy + " " + body + ")";
  }
  if (const App* a = is<App>(e)) {
    return apply(a, s);
  }
  if (const MkRecord* r = is<MkRecord>(e)) {
    std::string out = "(rnil)";
    for (size_t i = r->fields().size(); i > 0; --i) {
      const auto& f = r->fields()[i - 1];
      out = "(rcons " + quote(f.first) + " " + term(f.second, s) + " " + out + ")";
    }
    return out;
  }
  if (const Proj* p = is<Proj>(e)) {
    return "(proj " + term(p->record(), s) + " " + quote(p->field()) + ")";
  }
  if (const MkVariant* v = is<MkVariant>(e)) {
    if (is<Variant>(typeOf(e)) == nullptr) {
      throw Outside("a variant constructor at the type " + show(typeOf(e)));
    }
    return "(inj " + modelType(typeOf(e), s.tenv) + " " + quote(v->label()) + " " + term(v->value(), s) + ")";
  }
  if (const MkArray* a = is<MkArray>(e)) {
    const Array* at = is<Array>(typeOf(e));
    if (at == nullptr) {
      throw Outside("an array literal at the type " + show(typeOf(e)));
    }
    std::string out = "(anil " + modelType(at->type(), s.tenv) + ")";
    for (size_t i = a->values().size(); i > 0; --i) {
      out = "(acons " + term(a->values()[i - 1], s) + " " + out + ")";
    }
    return out;
  }
  if (const AIndex* a = is<AIndex>(e)) {
    return std::string(indexIsChecked() ? "(aidx " : "(aidxU ") + term(a->array(), s) + " " + term(a->index(), s) + ")";
  }
  if (const Case* c = is<Case>(e)) {
    const Variant* vt = is<Variant>(typeOf(c->variant()));
    if (vt == nullptr) {
      throw Outside("a case over the type " + show(typeOf(c->variant())));
    }
    std::string resultTy = modelType(typeOf(e), s.tenv);
    return caseChain(c, vt->members(), 0, term(c->variant(), s), resultTy, s);
  }
  if (const Pack* p = is<Pack>(e)) {
    if (is<Exists>(typeOf(e)) == nullptr) {
      throw Outside("a pack at the type " + show(typeOf(e)));
    }
    return "(pack " + modelType(typeOf(e), s.tenv) + " " + term(p->expr(), s) + ")";
  }
  if (const Unpack* u = is<Unpack>(e)) {
    std::string package = term(u->package(), s);
    Bind        var(s.env, Binder{u->varName(), {}});
    s.tenv.emplace_back("");
    std::string body;
    try {
      body = term(u->expr(), s);
    } catch (...) {
      s.tenv.pop_back();
      throw;
    }
    s.tenv.pop_back();
    return "(unpack " + package + " " + body + ")";
  }
  if (const Assign* as = is<Assign>(e)) {
    ExprPtr left = stripAssumptions(as->left());
    if (const Proj* member = is<Proj>(left)) {
      // (a member of an array's element, xs[i].f <- v: the element is the array's own memory,
      // there to be written to whether or not anything was written to it before; acell says
      // so, with the element's type)
      ExprPtr rec = stripAssumptions(member->record());
      if (const AIndex* cell = is<AIndex>(rec)) {
        if (is<Record>(typeOf(rec)) != nullptr) {
          return std::string("(rset (") + (indexIsChecked() ? "acell " : "acellU ") + modelType(typeOf(rec), s.tenv) + " " +
                 term(cell->array(), s) + " " + term(cell->index(), s) + ") " + quote(member->field()) + " " + term(as->right(), s) + ")";
        }
      }
      return "(rset " + term(member->record(), s) + " " + quote(member->field()) + " " + term(as->right(), s) + ")";
    }
    if (const App* elem = is<App>(left)) {
      const Var* f = is<Var>(stripAssumptions(elem->fn()));
      std::string ignored;
      if (f != nullptr && f->value() == "saelem" && elem->args().size() == 2 && !local(s.env, f->value(), &ignored)) {
        return std::string(indexIsChecked() ? "(fset " : "(fsetU ") + term(elem->args()[0], s) + " " + term(elem->args()[1], s) + " " + term(as->right(), s) + ")";
      }
    }
    const AIndex* cell = is<AIndex>(left);
    if (cell == nullptr) {
      throw Outside("assignment to something other than an array element or a record member");
    }
    return std::string(indexIsChecked() ? "(aset " : "(asetU ") + term(cell->array(), s) + " " + term(cell->index(), s) + " " + term(as->right(), s) + ")";
  }
  if (const Switch* sw = is<Switch>(e)) {
    return switchChain(sw, s);
  }
  throw Outside("an expression form the model does not have");
}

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
  std::map<const cc*, size_t>   read; // how many of each compiler's generated definitions have been taken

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
    Globals globals;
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
  exporting() = cf.compiler;
  size_t& read = exported().read[cf.compiler];
  const size_t first = read;
  for (const auto& gds = cf.compiler->generatedDefinitions(); read < gds.size(); ++read) {
    generated()[gds[read].first].tree = gds[read].second;
  }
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
      Globals globals;
      Scope   s;
      s.globals = &globals;

      std::string t;
      std::string tty;
      if (thunk) {
        t   = term(cf.typed, s);
        tty = modelType(cf.resultType, s.tenv);
      } else {
        std::string argTy = argumentRow(cf.argTypes, s.tenv);
        tty = "(fn " + argTy + " " + modelType(cf.resultType, s.tenv) + ")";
        Bind args(s.env, Binder{"", cf.argNames});
        t = "(lam " + argTy + " " + term(cf.typed, s) + ")";
      }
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
    Globals     globals;
    Scope       s;
    s.globals = &globals;

    std::string t;
    std::string tty;
    if (thunk) {
      t   = term(cf.typed, s);
      tty = modelType(cf.resultType, s.tenv);
    } else {
      std::string argTy = argumentRow(cf.argTypes, s.tenv);
      tty = "(fn " + argTy + " " + modelType(cf.resultType, s.tenv) + ")";
      Bind args(s.env, Binder{"", cf.argNames});
      t = "(lam " + argTy + " " + term(cf.typed, s) + ")";
    }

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
