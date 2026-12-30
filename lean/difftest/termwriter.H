/*
 * termwriter: a function the compiler has typed, written in the terms of the
 * Lean model (lean/HobbesCore).
 *
 * This is the translation that lean/difftest/export.C writes its file with
 * (the head of that file says what the translation is), apart from it so
 * that a program that is not the test suite can have what it compiles
 * checked by the model too (leanswitch.H). Nothing here runs the code that
 * was compiled.
 */
#ifndef HOBBES_LEAN_DIFFTEST_TERMWRITER_H_INCLUDED
#define HOBBES_LEAN_DIFFTEST_TERMWRITER_H_INCLUDED

#include <hobbes/hobbes.H>

#include <cstring>
#include <map>
#include <set>
#include <stdexcept>
#include <string>
#include <vector>

namespace hobbes_lean {
namespace writer {

using namespace hobbes;

// raised for anything the model has no counterpart for
struct Outside : std::runtime_error {
  explicit Outside(const std::string& what) : std::runtime_error(what) {}
};

using TyEnv = std::vector<std::string>;

// one binder of the model. a function of several arguments binds one record,
// and its argument names are that record's members
struct Binder {
  std::string              name;
  std::vector<std::string> members;
};
using Env = std::vector<Binder>;

// a name the expression refers to that nothing in it binds, with its type
using GlobalNames = std::vector<std::pair<std::string, std::string>>;

struct Scope {
  Env   env;
  TyEnv tenv;
  // where the names the expression takes from outside are collected, if it
  // may take any: each is the variable that many binders beyond the
  // expression's own
  GlobalNames* globals = nullptr;
  // a generated function is written out once and put wherever it is used, so
  // the names it takes from outside are left as marks until it is put there
  bool marksGlobals = false;
};

// removes a binder when it goes out of scope, however the scope is left
struct Bind {
  Env& env;
  Bind(Env& env, const Binder& b) : env(env) { env.push_back(b); }
  ~Bind() { env.pop_back(); }
  Bind(const Bind&) = delete;
  Bind& operator=(const Bind&) = delete;
};

template <typename T, typename Bits>
std::string bits(T x) {
  Bits b = 0;
  static_assert(sizeof(b) == sizeof(x), "bit pattern of the wrong width");
  std::memcpy(&b, &x, sizeof(b));
  return std::to_string(b);
}

struct Generated {
  ExprPtr     tree;
  enum { Untranslated, InProgress, Inside, Excluded } state = Untranslated;
  std::string term;   // when Inside
  std::string reason; // when Excluded
};

std::string quote(const std::string& s);
bool        isUnpackedWitness(const MonoTypePtr& t);
std::string argumentRow(const MonoTypes& ps, TyEnv& tenv);
std::string modelType(const MonoTypePtr& t, TyEnv& tenv);
const MonoTypePtr& typeOf(const ExprPtr& e);
ExprPtr     stripAssumptions(ExprPtr e);
std::string decimal(int128_t x);
int128_t    fromDecimal(const std::string& s);
const std::set<std::string>& modelOperators1();
const std::set<std::string>& modelOperators2();
std::string term(const ExprPtr& e, Scope& s);
std::string function(const Fn* f, const MonoTypePtr& fty, Scope& s, std::string* argTy, std::string* resTy);
bool        zeroable(const MonoTypePtr& t);
bool        indexIsChecked();
bool        constantTable(const std::string& name);

// the compiler whose function is being written, and the definitions it has
// generated (each compiler numbers its own)
const cc*&                        exporting();
std::map<std::string, Generated>& generated();

// take the definitions a compiler has generated since the last call for it,
// and make it the one that is being written: [*first, *end) are the places
// of the new ones in its generatedDefinitions()
void takeGenerated(const cc* c, size_t* first, size_t* end);

// a compiled function as a term and its type, with the names it takes from
// outside. Throws Outside where the model has no counterpart for part of it
struct Written {
  bool        thunk = false; // a function of no arguments, which is its body
  std::string source;
  std::string term;
  std::string type;
  GlobalNames     globals;
};
Written writeFunction(const cc::CompiledFunction& cf);

// the line for a compiled function that the model's type check reads, with
// no value (the code is not run): (case SRC TERM TYPE (none)),
// (open SRC (TYPE ...) TERM TYPE) or (skip SRC WHY)
std::string lineFor(const cc::CompiledFunction& cf);

} // namespace writer
} // namespace hobbes_lean

#endif
