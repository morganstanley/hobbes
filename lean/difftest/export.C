/*
 * hobbes-lean-export: hands the compiler's own view of test expressions to
 * the Lean model in lean/.
 *
 * usage: hobbes-lean-export <test source files> > cases.sexp
 *
 * Reads the expressions that the tests pass to cc::compileFn<T()>, and for
 * each one asks the compiler for the typed tree it would generate code from
 * (after closure conversion, type inference, constraint resolution and macro
 * expansion). Where that tree stays inside what the model covers, writes it
 * in the model's terms, with the type the compiler gave it and, for a result
 * of primitive type, the value the compiled code returns:
 *
 *   (case "source" TERM TYPE VALUE)
 *
 * and otherwise says why not:
 *
 *   (skip "source" "reason")
 *
 * lean/DiffTest.lean reads this and checks each case against the model.
 *
 * What this file does is not verified, and the comparison is only as good as
 * the translation here, so it is kept mechanical:
 *
 *   - a function of n arguments becomes a function of one record with
 *     members .f0 .. .f(n-1), and a reference to argument i a projection;
 *   - a record or array literal becomes a chain of single extensions;
 *   - a case over a variant becomes a chain of single-constructor tests in
 *     the order of the variant type's constructors, with the default branch,
 *     if there is one, at each constructor the case does not name;
 *   - a switch becomes its value bound once and a chain of equality tests;
 *   - newArray(n) becomes a new array at its element type, and an assignment
 *     to an array element a write; any other assignment is outside the model;
 *   - a function the compiler wrote for a type class instance becomes a
 *     recursive function, written out at each place that refers to it;
 *   - a variable becomes the number of binders between it and its own.
 */
#include <hobbes/hobbes.H>

#include <cctype>
#include <cstdint>
#include <cstring>
#include <fstream>
#include <iostream>
#include <map>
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
    static const std::set<std::string> prims = {"unit", "bool", "char", "byte", "short", "int", "long", "float", "double"};
    if (!p->representation() && prims.count(p->name()) != 0) {
      return p->name();
    }
    throw Outside("the type " + show(t));
  }
  if (isUnpackedWitness(t)) {
    return tyVar(tenv, "", show(t));
  }
  if (const TVar* v = is<TVar>(t)) {
    return tyVar(tenv, v->name(), show(t));
  }
  if (const Array* a = is<Array>(t)) {
    return "(arr " + modelType(a->type(), tenv) + ")";
  }
  if (const Record* r = is<Record>(t)) {
    std::string s = "(rec";
    for (const auto& m : r->members()) {
      s += " (" + quote(m.field) + " " + modelType(m.type, tenv) + ")";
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

struct Scope {
  Env   env;
  TyEnv tenv;
};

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

// the built-in operators the model has, by the names the compiler binds them
// to (DiffTest.lean gives each its meaning). every other global is outside
// the model, which matters beyond the translation: an expression is only run
// here once all of it is known to be inside the model, where nothing has an
// effect
const std::set<std::string>& modelOperators1() {
  static const std::set<std::string> ops = {
    "not", "sneg", "ineg", "lneg", "fneg", "dneg",
    "b2i", "b2l", "i2d", "i2f", "i2l", "l2d", "l2f", "s2i", "f2d", "tl2i", "ti2s", "ti2b", "tl2b"};
  return ops;
}

const std::set<std::string>& modelOperators2() {
  static const std::set<std::string> ops = [] {
    std::set<std::string> r = {"fdiv", "ddiv"};
    for (const char* p : {"c", "b", "s", "i", "l", "f", "d"}) {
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
 * in place: a definition is closed, so it reads the same wherever it is put
 */
struct Generated {
  ExprPtr     tree;
  enum { Untranslated, InProgress, Inside, Excluded } state = Untranslated;
  std::string term;   // when Inside
  std::string reason; // when Excluded
};
std::map<std::string, Generated>& generated() {
  static std::map<std::string, Generated> defs;
  return defs;
}

bool generatedTerm(const std::string& name, std::string* out) {
  auto d = generated().find(name);
  if (d == generated().end()) {
    return false;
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
  static const std::map<std::string, std::string> eqs = {{"char", "ceq"}, {"byte", "beq"}, {"short", "seq"}, {"int", "ieq"}, {"long", "leq"}};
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
            return "(unroll " + term(args[0], s) + ")";
          }
        }
        throw Outside("a cast other than roll or unroll");
      }
      if (name == "length" && args.size() == 1 && is<Array>(typeOf(args[0])) != nullptr) {
        return "(alen " + term(args[0], s) + ")";
      }
      if (name == "newArray" && args.size() == 1) {
        const Func*  ft = is<Func>(typeOf(fn));
        const Array* at = (ft == nullptr) ? nullptr : is<Array>(ft->result());
        if (at == nullptr) {
          throw Outside("a new array at a type that is not an array type");
        }
        return "(anew " + modelType(at->type(), s.tenv) + " " + term(args[0], s) + ")";
      }
      if ((name == "newPrim" || name == "newPrimZ") && args.size() == 1) {
        // a new value of the type with one value is that value
        const Func* ft = is<Func>(typeOf(fn));
        const Prim* pt = (ft == nullptr) ? nullptr : is<Prim>(ft->result());
        if (pt != nullptr && pt->name() == "unit" && !pt->representation()) {
          return "(let " + term(args[0], s) + " (unit))";
        }
        throw Outside("the global " + name);
      }
      if (name == "packLong" && args.size() == 8) {
        // eight characters as the bytes of a long, first character highest:
        // each is shifted into place and the results are or-ed together. with
        // every character in bits of its own, that is the same number as
        // multiplying by 256 and adding, which is what the model has
        std::string packed = "(op1 \"c2l\" " + term(args[0], s) + ")";
        for (size_t i = 1; i < args.size(); ++i) {
          packed = "(op2 \"ladd\" (op2 \"lmul\" " + packed + " (long 256)) (op1 \"c2l\" " + term(args[i], s) + "))";
        }
        return packed;
      }
      if (args.size() == 1 && modelOperators1().count(name) != 0) {
        return "(op1 " + quote(name) + " " + term(args[0], s) + ")";
      }
      if (args.size() == 2 && modelOperators2().count(name) != 0) {
        return "(op2 " + quote(name) + " " + term(args[0], s) + " " + term(args[1], s) + ")";
      }
      if (generated().count(name) == 0) {
        if (name.compare(0, 5, ".rfn.") == 0) {
          throw Outside("a function a type class instance stands for");
        }
        throw Outside("the global " + name);
      }
    }
  }

  std::string args = "(rnil)";
  for (size_t i = a->args().size(); i > 0; --i) {
    args = "(rcons " + quote(".f" + std::to_string(i - 1)) + " " + term(a->args()[i - 1], s) + " " + args + ")";
  }
  return "(app " + term(fn, s) + " " + args + ")";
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
  if (const Float*  x = is<Float>(e))  { return "(float " + bits<float, uint32_t>(x->value()) + ")"; }
  if (const Double* x = is<Double>(e)) { return "(double " + bits<double, uint64_t>(x->value()) + ")"; }

  if (const Var* v = is<Var>(e)) {
    std::string ref;
    if (local(s.env, v->value(), &ref) || generatedTerm(v->value(), &ref)) {
      return ref;
    }
    if (v->value().compare(0, 5, ".rfn.") == 0) {
      throw Outside("a function a type class instance stands for");
    }
    throw Outside("the global " + v->value());
  }
  if (const Let* l = is<Let>(e)) {
    std::string bound = term(l->varExpr(), s);
    Bind        var(s.env, Binder{l->var(), {}});
    return "(let " + bound + " " + term(l->bodyExpr(), s) + ")";
  }
  if (const LetRec* l = is<LetRec>(e)) {
    if (l->bindings().size() != 1) {
      throw Outside("a letrec of several functions");
    }
    const auto& b  = l->bindings()[0];
    ExprPtr     be = stripAssumptions(b.second);
    const Fn*   f  = is<Fn>(be);
    if (f == nullptr) {
      throw Outside("a letrec of something other than a function");
    }
    Bind        self(s.env, Binder{b.first, {}});
    std::string argTy;
    std::string resTy;
    std::string body = function(f, typeOf(be), s, &argTy, &resTy);
    return "(let (fix " + argTy + " " + resTy + " " + body + ") " + term(l->bodyExpr(), s) + ")";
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
    return "(aidx " + term(a->array(), s) + " " + term(a->index(), s) + ")";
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
    const AIndex* cell = is<AIndex>(stripAssumptions(as->left()));
    if (cell == nullptr) {
      throw Outside("assignment to something other than an array element");
    }
    return "(aset " + term(cell->array(), s) + " " + term(cell->index(), s) + " " + term(as->right(), s) + ")";
  }
  if (const Switch* sw = is<Switch>(e)) {
    return switchChain(sw, s);
  }
  throw Outside("an expression form the model does not have");
}

/*
 * the value the compiled code returns, for results of primitive type
 */
std::string run(cc& c, const std::string& src, const MonoTypePtr& t) {
  const Prim* p = is<Prim>(t);
  if (p == nullptr || p->representation()) {
    return "(none)";
  }
  const std::string& n = p->name();
  if (n == "unit")   { c.compileFn<void()>(src)(); return "(unit)"; }
  if (n == "bool")   { return std::string("(bool ") + (c.compileFn<bool()>(src)() ? "true" : "false") + ")"; }
  if (n == "char")   { return "(char " + std::to_string(static_cast<unsigned int>(static_cast<unsigned char>(c.compileFn<char()>(src)()))) + ")"; }
  if (n == "byte")   { return "(byte " + std::to_string(static_cast<unsigned int>(c.compileFn<unsigned char()>(src)())) + ")"; }
  if (n == "short")  { return "(short " + std::to_string(c.compileFn<short()>(src)()) + ")"; }
  if (n == "int")    { return "(int " + std::to_string(c.compileFn<int()>(src)()) + ")"; }
  if (n == "long")   { return "(long " + std::to_string(c.compileFn<long()>(src)()) + ")"; }
  if (n == "float")  { return "(float " + bits<float, uint32_t>(c.compileFn<float()>(src)()) + ")"; }
  if (n == "double") { return "(double " + bits<double, uint64_t>(c.compileFn<double()>(src)()) + ")"; }
  return "(none)";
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

} // namespace

int main(int argc, char** argv) {
  if (argc < 2) {
    std::cerr << "usage: " << argv[0] << " test-source...\n";
    return 2;
  }

  std::vector<std::string> sources;
  std::set<std::string>    seen;
  for (int i = 1; i < argc; ++i) {
    std::ifstream in(argv[i]);
    if (!in) {
      std::cerr << argv[i] << ": cannot read\n";
      return 2;
    }
    std::stringstream text;
    text << in.rdbuf();
    for (const auto& src : testExpressions(text.str())) {
      if (seen.insert(src).second) {
        sources.push_back(src);
      }
    }
  }

  // a compiler that keeps the definitions it generates, the prelude's among
  // them, so that every one an expression calls can be read
  cc     c(cc::KeepGeneratedDefinitions);
  size_t read = 0;
  for (const auto& src : sources) {
    ExprPtr tree;
    bool    compiles = true;
    try {
      tree = c.unsweetenExpression(c.readExpr(src));
    } catch (std::exception&) {
      // most often the expression uses something its test binds first
      compiles = false;
    }
    for (const auto& gds = c.generatedDefinitions(); read < gds.size(); ++read) {
      generated()[gds[read].first].tree = gds[read].second;
    }
    if (!compiles) {
      std::cout << "(skip " << quote(src) << " " << quote("does not compile on its own") << ")\n";
      continue;
    }

    try {
      Scope       s;
      std::string t    = term(tree, s);
      std::string tty  = modelType(typeOf(tree), s.tenv);
      std::string line = "(case " + quote(src) + " " + t + " " + tty + " ";
      // only run what is known to be inside the model, which has no effects
      line += run(c, src, typeOf(tree));
      std::cout << line << ")\n";
    } catch (Outside& o) {
      std::cout << "(skip " << quote(src) << " " << quote(o.what()) << ")\n";
    } catch (std::exception& ex) {
      std::cout << "(skip " << quote(src) << " " << quote(std::string("stops with an error when run: ") + ex.what()) << ")\n";
    }
  }
  return 0;
}
