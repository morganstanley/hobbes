/*
 * termwriter: see termwriter.H, and the head of export.C for what the
 * translation is.
 */
#include "termwriter.H"

#include <hobbes/eval/func.H>
#include <hobbes/lang/preds/class.H>
#include <hobbes/util/stream.H>

#include <algorithm>
#include <cctype>
#include <cstdint>
#include <functional>
#include <memory>
#include <set>
#include <sstream>

namespace hobbes_lean {
namespace writer {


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
    // the variant of no constructors, which is what is left of a variant when its
    // constructors have been taken one at a time (Variant::tailType in lang/type.C)
    if (!p->representation() && p->name() == "void") {
      return "(variant)";
    }
    throw Outside("the type " + show(t));
  }
  if (const TApp* ap = is<TApp>(t)) {
    const Prim* f = is<Prim>(ap->fn());
    // a storage file is what a C++ object is to the model: a name, here the whole type
    if (f != nullptr && f->name() == "file") {
      return "(ptr " + quote(show(t)) + ")";
    }
    // a type that a name with arguments was given to is the type it names
    MonoTypePtr r = repTypeStep(t);
    if (!(*r == *t)) {
      return modelType(r, tenv);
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
  // a fixed-length array carries its length in its type
  if (const FixedArray* fa = is<FixedArray>(t)) {
    const TLong* n = is<TLong>(fa->length());
    if (n == nullptr) {
      throw Outside("a fixed-length array whose length is not a number");
    }
    if (n->value() < 0) {
      throw Outside("a fixed-length array of fewer than no elements");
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
    // (a variant without its first constructors is typed as the variant with those
    // hidden, under names that begin '.p': Variant::tailType in lang/type.C. Nothing
    // makes a value with a hidden constructor, and the model's type has the ones left)
    //
    // (a compiled value has only the number of its constructor, so it is a value of each
    // constructor with that number, and in the model it is a value of the one it was made with)
    std::string s      = "(variant";
    bool        hidden = true;
    std::set<unsigned int> ids;
    for (const auto& m : v->members()) {
      hidden = hidden && m.selector.substr(0, 2) == ".p";
      if (!hidden) {
        if (!ids.insert(m.id).second) {
          throw Outside("a variant with constructors that share a number");
        }
        s += " (" + quote(m.selector) + " " + modelType(m.type, tenv) + ")";
      }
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

// whether a type is a record, or a name for one. A reference into a storage file has
// members to the compiler too (its file, 'r.t'), and is a number to the model
bool isRecord(MonoTypePtr t) {
  for (size_t steps = 0; steps < 64; ++steps) {
    if (is<Record>(t) != nullptr) {
      return true;
    }
    const Prim* p = is<Prim>(t);
    if (p != nullptr && p->representation() && is<TAbs>(p->representation()) == nullptr) {
      t = p->representation();
    } else if (is<TApp>(t) != nullptr) {
      MonoTypePtr r = repTypeStep(t);
      if (*r == *t) {
        return false;
      }
      t = r;
    } else {
      return false;
    }
  }
  return false;
}

// whether the constructors of 'from' that are not hidden are constructors of 'to', in
// the same places with the same payloads: a value of the one is then a value of the other
bool liftsTo(const Variant& from, const Variant& to) {
  if (from.members().size() != to.members().size()) {
    return false;
  }
  bool hidden = true;
  for (size_t i = 0; i < from.members().size(); ++i) {
    const auto& f = from.members()[i];
    const auto& t = to.members()[i];
    hidden = hidden && f.selector.substr(0, 2) == ".p";
    if (f.id != t.id || !(*f.type == *t.type)) {
      return false;
    }
    if (!hidden && f.selector != t.selector) {
      return false;
    }
  }
  return true;
}

/*
 * terms
 */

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


std::string term(const ExprPtr& e, Scope& s);
bool zeroable(const MonoTypePtr& t);
bool indexIsChecked();

// While a definition is written (generatedTerm), whether it was compiled with
// its indexes compared: a definition is compiled once, as the compiler was set
// then, which need not be as it is set when an expression that uses it is
// written. The functions the compiler generates and those of the boot scripts
// always were (cc::checkArrayBounds). -1 outside a definition.
int& definitionCompares() {
  static int d = -1;
  return d;
}
struct InDefinition {
  int was;
  explicit InDefinition(bool compared) : was(definitionCompares()) { definitionCompares() = compared ? 1 : 0; }
  ~InDefinition() { definitionCompares() = this->was; }
  InDefinition(const InDefinition&) = delete;
  InDefinition& operator=(const InDefinition&) = delete;
};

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
      const InDefinition def(exporting() == nullptr || !exporting()->definedWithoutIndexChecks(name));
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
      // (the first, if it is named more than once)
      name = b.vname;
      body = b.exp;
      break;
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
  if (p != nullptr && !p->representation() && p->name() == "bool") {
    // a switch over a truth value tests the value itself, or its negation
    std::string value = term(sw->expr(), s);
    Bind        var(s.env, Binder{"", {}});
    std::string out   = term(sw->defaultExpr(), s);
    for (size_t i = sw->bindings().size(); i > 0; --i) {
      const auto& b  = sw->bindings()[i - 1];
      const Bool* bv = dynamic_cast<const Bool*>(b.value.get());
      if (bv == nullptr) {
        throw Outside("a switch over the type bool on something other than a constant");
      }
      out = std::string("(if ") + (bv->value() ? "(v 0)" : "(op1 \"not\" (v 0))") + " " + term(b.exp, s) + " " + out + ")";
    }
    return "(let " + value + " " + out + ")";
  }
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
        // a variant without its first constructors, taken as the whole variant
        // (variantLiftTail): the constructor and its payload are what they were
        if (ft != nullptr && ft->parameters().size() == 1) {
          const Variant* from = is<Variant>(ft->parameters()[0]);
          const Variant* to   = is<Variant>(ft->result());
          if (from != nullptr && to != nullptr && liftsTo(*from, *to)) {
            return "(vlift " + modelType(ft->result(), s.tenv) + " " + term(args[0], s) + ")";
          }
        }
        throw Outside("a cast other than roll, unroll or a variant as one of more constructors");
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
        // (but elements of no size are read without having been written: there is one value
        // such an element can be, and the model's array has it in every element)
        if (fat != nullptr && isUnit(fat->type())) {
          return "(let " + term(args[0], s) + " (rzero " + modelType(ft->result(), s.tenv) + "))";
        }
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
      if (name == "invalidBitvec" && args.size() == 2) {
        // what bvLength calls to refuse a vector stops with an error, whatever it is given. The
        // model has no operator that only does that, and a division by zero is one that always
        // does at the type this has, a long
        return "(op2 \"ldiv\" " + term(args[0], s) + " (long 0))";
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
// index, aidx and aset that do and aidxU and asetU that do not. An index in a
// definition is as the definition was compiled (definitionCompares)
//
// An assignment written under option Safe carries the option's marker
// (safeAssignMarker), and every index on the way to the place it assigns is
// compared whatever the compiler was told (cexpr.C): while such a place is
// written, the indexes in it are the checked ones
size_t& checkedPlaces() {
  static size_t n = 0;
  return n;
}
struct InCheckedPlace {
  bool on;
  explicit InCheckedPlace(bool on) : on(on) { if (on) { ++checkedPlaces(); } }
  ~InCheckedPlace() { if (this->on) { --checkedPlaces(); } }
  InCheckedPlace(const InCheckedPlace&) = delete;
  InCheckedPlace& operator=(const InCheckedPlace&) = delete;
};

struct OutsideCheckedPlace {
  size_t was;
  OutsideCheckedPlace() : was(checkedPlaces()) { checkedPlaces() = 0; }
  ~OutsideCheckedPlace() { checkedPlaces() = this->was; }
  OutsideCheckedPlace(const OutsideCheckedPlace&) = delete;
  OutsideCheckedPlace& operator=(const OutsideCheckedPlace&) = delete;
};

bool indexIsChecked() {
  if (checkedPlaces() != 0 || exporting() == nullptr) {
    return true;
  }
  return definitionCompares() >= 0 ? definitionCompares() == 1 : exporting()->checkArrayBounds();
}

// what an assignment assigns: under option Safe it is given through the
// option's marker, which is the identity
ExprPtr assignedValue(const Assign* as, bool* marked) {
  ExprPtr right = stripAssumptions(as->right());
  if (const App* ap = is<App>(right)) {
    const Var* f = is<Var>(stripAssumptions(ap->fn()));
    if (f != nullptr && f->value() == safeAssignMarker() && ap->args().size() == 1) {
      *marked = true;
      return ap->args()[0];
    }
  }
  *marked = false;
  return as->right();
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
  // (an array of a primitive type is one term of the model's whatever its length; at
  // another type the model writes each element's zero out, so not an array of very many)
  if (const FixedArray* fa = is<FixedArray>(t)) {
    const TLong* n = is<TLong>(fa->length());
    if (n != nullptr && n->value() == 0) { return true; }   // (nothing to have a zero of)
    return n != nullptr && n->value() > 0 && zeroable(fa->type()) &&
           (is<Prim>(fa->type()) != nullptr || n->value() <= 8192);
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
    if (!isRecord(typeOf(p->record()))) {
      throw Outside("a member of something that is not a record");
    }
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
    // (the value is outside the place: an index in it is as the compiler has
    // indexes)
    bool           marked = false;
    const ExprPtr  value  = assignedValue(as, &marked);
    InCheckedPlace place(marked);
    auto right = [&]() {
      OutsideCheckedPlace outside;
      return term(value, s);
    };
    if (const Proj* member = is<Proj>(left)) {
      // (a member of an array's element, xs[i].f <- v: the element is the array's own memory,
      // there to be written to whether or not anything was written to it before; acell says
      // so, with the element's type)
      ExprPtr rec = stripAssumptions(member->record());
      if (const AIndex* cell = is<AIndex>(rec)) {
        if (is<Record>(typeOf(rec)) != nullptr) {
          return std::string("(rset (") + (indexIsChecked() ? "acell " : "acellU ") + modelType(typeOf(rec), s.tenv) + " " +
                 term(cell->array(), s) + " " + term(cell->index(), s) + ") " + quote(member->field()) + " " + right() + ")";
        }
      }
      if (!isRecord(typeOf(member->record()))) {
        throw Outside("a member of something that is not a record");
      }
      return "(rset " + term(member->record(), s) + " " + quote(member->field()) + " " + right() + ")";
    }
    if (const App* elem = is<App>(left)) {
      const Var* f = is<Var>(stripAssumptions(elem->fn()));
      std::string ignored;
      if (f != nullptr && f->value() == "saelem" && elem->args().size() == 2 && !local(s.env, f->value(), &ignored)) {
        return std::string(indexIsChecked() ? "(fset " : "(fsetU ") + term(elem->args()[0], s) + " " + term(elem->args()[1], s) + " " + right() + ")";
      }
    }
    const AIndex* cell = is<AIndex>(left);
    if (cell == nullptr) {
      throw Outside("assignment to something other than an array element or a record member");
    }
    return std::string(indexIsChecked() ? "(aset " : "(asetU ") + term(cell->array(), s) + " " + term(cell->index(), s) + " " + right() + ")";
  }
  if (const Switch* sw = is<Switch>(e)) {
    return switchChain(sw, s);
  }
  throw Outside("an expression form the model does not have");
}

void takeGenerated(const cc* c, size_t* first, size_t* end) {
  static std::map<const cc*, size_t> taken; // how many of each compiler's have been
  exporting() = c;
  size_t& read = taken[c];
  *first = read;
  for (const auto& gds = c->generatedDefinitions(); read < gds.size(); ++read) {
    generated()[gds[read].first].tree = gds[read].second;
  }
  *end = read;
}

Written writeFunction(const cc::CompiledFunction& cf) {
  Written w;
  w.thunk  = cf.argTypes.size() == 1 && isUnit(cf.argTypes[0]);
  w.source = show(cf.source);
  if (!w.thunk) {
    w.source = "\\" + str::cdelim(cf.argNames, " ") + "." + w.source;
  }
  Scope s;
  s.globals = &w.globals;
  if (w.thunk) {
    w.term = term(cf.typed, s);
    w.type = modelType(cf.resultType, s.tenv);
  } else {
    std::string argTy = argumentRow(cf.argTypes, s.tenv);
    w.type = "(fn " + argTy + " " + modelType(cf.resultType, s.tenv) + ")";
    Bind args(s.env, Binder{"", cf.argNames});
    w.term = "(lam " + argTy + " " + term(cf.typed, s) + ")";
  }
  return w;
}

std::string lineFor(const cc::CompiledFunction& cf) {
  size_t first = 0;
  size_t end   = 0;
  takeGenerated(cf.compiler, &first, &end);
  std::string src = show(cf.source);
  try {
    Written w = writeFunction(cf);
    src       = w.source;
    if (!w.globals.empty()) {
      std::string gtys;
      for (const auto& g : w.globals) {
        gtys += (gtys.empty() ? "" : " ") + g.second;
      }
      return "(open " + quote(src) + " (" + gtys + ") " + w.term + " " + w.type + ")";
    }
    return "(case " + quote(src) + " " + w.term + " " + w.type + " (none))";
  } catch (Outside& o) {
    return "(skip " + quote(src) + " " + quote(o.what()) + ")";
  }
}

} // namespace writer
} // namespace hobbes_lean
