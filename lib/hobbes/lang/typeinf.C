#include <hobbes/hobbes.H>
#include <hobbes/lang/constraints.H>
#include <hobbes/lang/typeinf.H>
#include <hobbes/lang/typepreds.H>
#include <hobbes/lang/preds/class.H>
#include <hobbes/util/array.H>
#include <hobbes/util/perf.H>
#include <atomic>
#include <map>
#include <memory>
#include <mutex>
#include <set>
#include <string>
#include <unordered_map>

namespace hobbes {

// define type substitution and unification
UTypeRec LiftUType::apply(const MonoTypePtr& t) {
  UTypeRec r;
  r.ty      = t;
  r.visited = false;
  r.donebc  = 0;
  return r;
}

const UTypeRec& MoreDefinedType::apply(const UTypeRec& lhs, const UTypeRec& rhs) {
  if (const TVar* lv = is<TVar>(lhs.ty)) {
    if (const TVar* rv = is<TVar>(rhs.ty)) {
      return (lv->name() < rv->name()) ? lhs : rhs;
    } else {
      return rhs;
    }
  } else {
    if (is<TVar>(rhs.ty) != nullptr) {
      return lhs;
    } else {
      return (tvarNames(lhs.ty).size() < tvarNames(rhs.ty).size()) ? lhs : rhs;
    }
  }
}

static std::atomic<uint64_t> unifierIdCtr(1);

MonoTypeUnifier::MonoTypeUnifier(const TEnvPtr& tenv) : uid(unifierIdCtr++), tenv(tenv), bcount(0) {
}

MonoTypeUnifier::MonoTypeUnifier(const MonoTypeUnifier& u) : uid(unifierIdCtr++), tenv(u.tenv), bcount(u.bcount) {
  this->merge(u);
}

MonoTypeUnifier& MonoTypeUnifier::operator=(const MonoTypeUnifier& u) {
  // (another unifier from here on, as far as anything that remembers this one can tell)
  this->uid            = unifierIdCtr++;
  this->localTypes      = LocalTypesWatched();
  this->wholeExpression = false;
  this->rebound.clear();

  this->tenv   = u.tenv;
  this->bcount = u.bcount;
  this->m      = M();

  this->merge(u);
  return *this;
}

const TEnvPtr& MonoTypeUnifier::typeEnv() const {
  return this->tenv;
}

size_t MonoTypeUnifier::size() const {
  return this->bcount;
}

void MonoTypeUnifier::suppress(const std::string& vn) {
  ++this->suppressVarCounts[vn];
}

void MonoTypeUnifier::suppress(const str::seq& vns) {
  for (const auto &vn : vns) {
    suppress(vn);
  }
}

void MonoTypeUnifier::unsuppress(const std::string& vn) {
  auto vnc = this->suppressVarCounts.find(vn);

  if (vnc != this->suppressVarCounts.end()) {
    if (--vnc->second == 0) {
      this->suppressVarCounts.erase(vnc);
    }
  }
}

void MonoTypeUnifier::unsuppress(const str::seq& vns) {
  for (const auto &vn : vns) {
    unsuppress(vn);
  }
}

bool MonoTypeUnifier::suppressed(const std::string& vn) const {
  auto vnc = this->suppressVarCounts.find(vn);
  return vnc != this->suppressVarCounts.end() && vnc->second > 0;
}

bool MonoTypeUnifier::suppressed(const MonoTypePtr& ty) const {
  if (const TVar* tv = is<TVar>(ty)) {
    return suppressed(tv->name());
  } else {
    return false;
  }
}

// record a var-name/type association
void MonoTypeUnifier::bind(const std::string& vn, const MonoTypePtr& t) {
  unify(MonoTypePtr(TVar::make(vn)), t);
}

MonoTypePtr MonoTypeUnifier::binding(const std::string& vn) {
  return binding(MonoTypePtr(TVar::make(vn)));
}

MonoTypePtr MonoTypeUnifier::binding(const MonoTypePtr& tv) {
  return this->m.find(tv).ty;
}

// deconstruct a type into generic constructor form
//   (this might be better done in the type representation itself!)
struct encodeCtorForm : public switchType<std::string> {
  const MonoTypePtr& forTy;
  MonoTypes*         targs;
  str::seq*          ignvs;

  encodeCtorForm(const MonoTypePtr& forTy, MonoTypes* targs, str::seq* ignvs) : forTy(forTy), targs(targs), ignvs(ignvs) { }

  static std::string name(const std::string& x) {
    return str::from(x.size()) + ":" + x;
  }

  static bool intrinsicPrimitive(const std::string& x) {
    return x == "unit" || x == "bool" || x == "char" || x == "byte" ||
           x == "short" || x == "int" || x == "long" || x == "int128" ||
           x == "float" || x == "double" || x == "void";
  }

  std::string with(const Prim* v) const override {
    return "prim:" + name(v->name());
  }

  std::string with(const OpaquePtr* v) const override {
    return "ptr" + std::string(v->storedContiguously() ? "c" : "p") + ":" +
           str::from(v->size()) + ":" + name(v->name());
  }

  std::string with(const TVar* v) const override {
    return "var:" + v->name();
  }

  std::string with(const TGen* v) const override {
    return "tgen:" + str::from(v->id());
  }

  std::string with(const TAbs* v) const override {
    return "tabs:" + show(v);
  }

  std::string with(const TApp* v) const override {
    this->targs->push_back(v->fn());
    for (const auto& arg : v->args()) {
      this->targs->push_back(arg);
    }
    return "tapp";
  }

  std::string with(const FixedArray* v) const override {
    this->targs->push_back(v->type());
    this->targs->push_back(v->length());
    return "farray";
  }

  std::string with(const Array* v) const override {
    this->targs->push_back(v->type());
    return "array";
  }

  std::string with(const Variant* v) const override {
    std::ostringstream vn;
    vn << "variant:";
    for (const auto &c : v->members()) {
      vn << name(c.selector) << "=" << c.id << ";";
      this->targs->push_back(c.type);
    }
    return vn.str();
  }

  std::string with(const Record* v) const override {
    std::ostringstream rn;
    rn << "record:";
    for (const auto &f : v->members()) {
      rn << name(f.field) << "=;";
      this->targs->push_back(f.type);
    }
    return rn.str();
  }

  std::string with(const Func* v) const override {
    this->targs->push_back(v->argument());
    this->targs->push_back(v->result());
    return "->";
  }

  std::string with(const Exists* v) const override {
    this->ignvs->push_back(v->absTypeName());
    this->targs->push_back(v->absType());
    return "exists";
  }
  
  std::string with(const Recursive* v) const override {
    this->ignvs->push_back(v->recTypeName());
    this->targs->push_back(v->recType());
    return "recur";
  }

  std::string with(const TString* v) const override {
    return "string:" + v->value();
  }

  std::string with(const TLong* v) const override {
    return "long:" + str::from(v->value());
  }

  std::string with(const TExpr* v) const override {
    // two of these unify only if they are the same type, and what they print
    // as does not say that they are (see TExpr::make): this form has to be
    // different for different expressions, which the type's address is for
    // the types held while they are unified
    return "expr:" + str::from(reinterpret_cast<uintptr_t>(v));
  }
};

void typeCtorForm(const MonoTypePtr& ty, std::string* cname, MonoTypes* targs, str::seq* ignvs) {
  *cname = switchOf(ty, encodeCtorForm(ty, targs, ignvs));
}

namespace {

// unify recurses once per type constituent and substitute once per type node,
// over type structure an untrusted peer can shape: a deeply nested type reaches
// these before anything is evaluated -- as a type written in an annotation
// (which the parse-time expression-depth check does not walk), as a decoded
// wire type, or as the type a flat let-binding chain infers. The recursion is
// native C++, so running the stack out is an uncatchable SIGSEGV, not an error
// the compile path's try/catch can turn into a reply (STRFR-433979). Bound the
// depth and raise a recoverable error first.
//
// One shared counter covers both, because unify's error path substitutes the
// mismatched types to render them (unify -> substitute), so the two recursions
// stack on the same native call chain; counting them together bounds the real
// frame count rather than letting each reach the limit independently. The limit
// sits well above any legitimate type's nesting (and matches the wire-decode
// nesting cap, so a decoded type that was accepted still substitutes) and well
// below the tens of thousands of these frames the finding measured exhausting
// the stack. It can be changed: see maxInferenceRecursionDepth in hobbes.H.
std::atomic<size_t> inferenceRecursionLimit{2000};
thread_local unsigned int inferenceDepth = 0;

struct inferenceDepthGuard {
  inferenceDepthGuard(const char* what) {
    const size_t limit = maxInferenceRecursionDepth();
    if (inferenceDepth >= limit) {
      throw std::runtime_error(
        std::string("Type ") + what + " recurses past the limit of " +
        std::to_string(limit) + " levels");
    }
    ++inferenceDepth;
  }
  // (not below zero: abandonThreadWork may have put the depth back since)
  ~inferenceDepthGuard() { if (inferenceDepth > 0) { --inferenceDepth; } }
  inferenceDepthGuard(const inferenceDepthGuard&) = delete;
  inferenceDepthGuard& operator=(const inferenceDepthGuard&) = delete;
};

// substituteInto marks a node visited while it descends into it, to catch a
// genuinely infinite (cyclic) type, and clears the mark on the way back up.
// That clear has to happen even when the descent throws -- the depth guard
// above now makes a throw mid-descent reachable for any deep type, and the
// pre-existing "Cannot infer infinite type" throw already did -- or the mark
// is left set and a later substitution on the same unifier mistakes a finite
// type for an infinite one. Tie the mark to the scope so it is always cleared.
struct markVisited {
  UTypeRec& uty;
  markVisited(UTypeRec& uty) : uty(uty) { this->uty.visited = true; }
  ~markVisited() { this->uty.visited = false; }
  markVisited(const markVisited&) = delete;
  markVisited& operator=(const markVisited&) = delete;
};

}

size_t maxInferenceRecursionDepth() { return inferenceRecursionLimit.load(std::memory_order_relaxed); }
void setMaxInferenceRecursionDepth(size_t n) { inferenceRecursionLimit.store(n, std::memory_order_relaxed); }

// what a unify_type_mismatch and its copies share: the types to render, then
// the rendered message
struct unify_type_mismatch::Message {
  Message(const char* prefix, const MonoTypePtr& lhs, const MonoTypePtr& rhs) : prefix(prefix), lhs(lhs), rhs(rhs) { }

  const char* const prefix;

  std::mutex  mtx;      // guards all that follows
  MonoTypePtr lhs, rhs; // released once rendered
  bool        done   = false;
  bool        failed = false;
  std::string text;
};

static std::atomic<size_t> unifyMismatchesRaised(0);
static std::atomic<size_t> unifyMismatchMessagesRendered(0);

size_t unify_type_mismatch::raised()   { return unifyMismatchesRaised.load(std::memory_order_relaxed); }
size_t unify_type_mismatch::rendered() { return unifyMismatchMessagesRendered.load(std::memory_order_relaxed); }

// the base class carries what is reported if the types cannot be rendered
unify_type_mismatch::unify_type_mismatch(const char* prefix, const MonoTypePtr& lhs, const MonoTypePtr& rhs)
  : std::runtime_error("Cannot unify types (the types involved could not be shown)"),
    msg(std::make_shared<Message>(prefix, lhs, rhs)) {
  unifyMismatchesRaised.fetch_add(1, std::memory_order_relaxed);
}

const char* unify_type_mismatch::what() const noexcept {
  try {
    if (!this->msg) {
      // not reachable through the declared operations; fail soft regardless
      return std::runtime_error::what();
    }
    Message& m = *this->msg;
    std::lock_guard<std::mutex> lk(m.mtx);
    if (!m.done) {
      // one attempt, whose result every later call and every copy reports
      m.done = true;
      try {
        const std::string lhs = show(m.lhs);
        const std::string rhs = show(m.rhs);
        m.text = std::string(m.prefix) + lhs + " != " + rhs;
        if (lhs == rhs && is<TExpr>(m.lhs) != nullptr && is<TExpr>(m.rhs) != nullptr) {
          // (two expressions in types: '1' and '1.0', a variable named 'a.b'
          // and the field 'b' of 'a')
          m.text += " (different types that print alike)";
        }
        unifyMismatchMessagesRendered.fetch_add(1, std::memory_order_relaxed);
      } catch (...) {
        m.failed = true;
      }
      m.lhs.reset();
      m.rhs.reset();
    }
    if (!m.failed) {
      // stable for as long as any copy of this exception lives
      return m.text.c_str();
    }
  } catch (...) {
  }
  return std::runtime_error::what();
}

// specify that two types should be equal
void MonoTypeUnifier::unify(const MonoTypePtr& lhs, const MonoTypePtr& rhs) {
  inferenceDepthGuard depthGuard("unification");

  if (suppressed(lhs) || suppressed(rhs)) {
    return;
  }

  const MonoTypePtr& lhsv = this->m.find(lhs).ty;
  const MonoTypePtr& rhsv = this->m.find(rhs).ty;

  if (lhsv != rhsv) {
    // unify the constituents of these types (if applicable)
    if ((is<TVar>(lhsv) == nullptr) && (is<TVar>(rhsv) == nullptr)) {
      str::seq ignvs;

      std::string lhscn;
      MonoTypes lhsts;
      typeCtorForm(lhsv, &lhscn, &lhsts, &ignvs);

      std::string rhscn;
      MonoTypes rhsts;
      typeCtorForm(rhsv, &rhscn, &rhsts, &ignvs);

      // A primitive alias is often mentioned by name before its representation
      // is available, and parameterized aliases can carry alpha-equivalent
      // abstractions with different binder names.  Intrinsic primitives are
      // never aliases, however: attaching any representation to one changes
      // its fixed language-defined layout and must always be rejected.
      if (const Prim* lp = is<Prim>(lhsv)) {
        if (const Prim* rp = is<Prim>(rhsv)) {
          const MonoTypePtr& lr = lp->representation();
          const MonoTypePtr& rr = rp->representation();
          if ((lr || rr) && encodeCtorForm::intrinsicPrimitive(lp->name())) {
            throw unify_type_mismatch(
              "Cannot unify an intrinsic primitive type carrying a representation: ",
              substitute(lhsv), substitute(rhsv));
          }
        }
      }

      // Record offsets remain unresolved (-1) while a member contains type
      // variables.  Compare concrete offsets without making an unresolved
      // inference-time record incompatible with its resolved form.
      if (const Record* lr = is<Record>(lhsv)) {
        if (const Record* rr = is<Record>(rhsv)) {
          const auto& lms = lr->members();
          const auto& rms = rr->members();
          for (size_t i = 0; i < lms.size() && i < rms.size(); ++i) {
            if (lms[i].offset >= 0 && rms[i].offset >= 0 && lms[i].offset != rms[i].offset) {
              throw unify_type_mismatch(
                "Cannot unify record types with distinct member offsets: ",
                substitute(lhsv), substitute(rhsv));
            }
          }
        }
      }

      if (lhsts.size() != rhsts.size() || lhscn != rhscn) {
        throw unify_type_mismatch("Cannot unify types: ", substitute(lhsv), substitute(rhsv));
      }

      suppress(ignvs);
      try {
        for (size_t i = 0; i < lhsts.size(); ++i) {
          unify(lhsts[i], rhsts[i]);
        }
        unsuppress(ignvs);
      } catch (...) {
        unsuppress(ignvs);
        throw;
      }

      // Two types of the same form that differ in more than what their constituents are (or
      // that have the same constituents and yet are not the same type) are written
      // differently in some way that the form doesn't tell: a record's offsets, what a named
      // type stands for, the name that a type binds. Whichever is kept, a type that had the
      // other in it is not as it would be substituted now.
      bool reform = lhsts.empty();
      if (!reform) {
        reform = true;
        for (size_t i = 0; i < lhsts.size() && reform; ++i) {
          reform = lhsts[i] == rhsts[i];
        }
      }
      if (!reform) {
        if (const Record* lr = is<Record>(lhsv)) {
          if (const Record* rr = is<Record>(rhsv)) {
            for (size_t i = 0; i < lr->members().size() && i < rr->members().size() && !reform; ++i) {
              reform = lr->members()[i].offset != rr->members()[i].offset;
            }
          }
        } else if (const Exists* le = is<Exists>(lhsv)) {
          if (const Exists* re = is<Exists>(rhsv)) {
            reform = le->absTypeName() != re->absTypeName();
          }
        } else if (const Recursive* lc = is<Recursive>(lhsv)) {
          if (const Recursive* rc = is<Recursive>(rhsv)) {
            reform = lc->recTypeName() != rc->recTypeName();
          }
        } else if (is<Prim>(lhsv) != nullptr || is<OpaquePtr>(lhsv) != nullptr || is<TAbs>(lhsv) != nullptr) {
          reform = true;
        }
      }
      if (this->wholeExpression) {
        // (and so it is where the constituents were not all made equal: one of them is a
        // variable that the other type binds, or that something has unification leave alone)
        for (size_t i = 0; i < lhsts.size() && !reform; ++i) {
          reform = this->m.find(lhsts[i]).ty != this->m.find(rhsts[i]).ty;
        }
        if (reform) {
          this->rebound.push_back(lhsv);
        }
      }

      // and the types themselves are the same
      this->m.join(lhsv, rhsv);
    } else {
      // one of the values is a variable -- let's increase our binding count
      ++this->bcount;

      // and the types themselves are the same
      // (which may be the end of one variable or the other standing for itself)
      const MonoTypePtr lhsk = lhsv;
      const MonoTypePtr rhsk = rhsv;
      this->m.join(lhsv, rhsv);

      if (this->wholeExpression) {
        if (is<TVar>(lhsk) != nullptr && this->m.find(lhsk).ty != lhsk) {
          this->rebound.push_back(lhsk);
        }
        if (is<TVar>(rhsk) != nullptr && this->m.find(rhsk).ty != rhsk) {
          this->rebound.push_back(rhsk);
        }
      }
    }
  }
}

// resolve the input type against the local mapping
struct substituteInto : public switchTyFn {
  MonoTypeUnifier* s;
  UTypeRec&        uty;
  substituteInto(MonoTypeUnifier* s, UTypeRec& uty) : s(s), uty(uty) { }

  MonoTypePtr with(const TVar* v) const override {
    // the variable is nearly always the type being substituted (see substitute(), which
    // is all that makes one of these): what it is bound to is then found by that type as
    // it is, where finding it by name would intern the name over again, for every variable
    // of every constraint that inference refines. It is not where the type substituted is
    // a type abstraction, whose body is gone into with this same function.
    if (v == this->uty.ty.get()) {
      return this->s->binding(this->uty.ty);
    }
    return this->s->binding(v->name());
  }

  MonoTypePtr with(const TApp* v) const override {
    markVisited mv(this->uty);
    MonoTypePtr f = this->s->substitute(v->fn());
    MonoTypes args;
    for (const auto& arg : v->args()) {
      args.push_back(this->s->substitute(arg));
    }
    return MonoTypePtr(TApp::make(f, args));
  }

  MonoTypePtr with(const FixedArray* v) const override {
    markVisited mv(this->uty);
    MonoTypePtr t = this->s->substitute(v->type());
    MonoTypePtr l = this->s->substitute(v->length());
    return MonoTypePtr(FixedArray::make(t, l));
  }

  MonoTypePtr with(const Array* v) const override {
    markVisited mv(this->uty);
    MonoTypePtr e = this->s->substitute(v->type());
    return MonoTypePtr(Array::make(e));
  }

  MonoTypePtr with(const Variant* v) const override {
    markVisited mv(this->uty);
    Variant::Members vms;
    for (const auto& c : v->members()) {
      vms.push_back(Variant::Member(c.selector, this->s->substitute(c.type), c.id));
    }
    return MonoTypePtr(Variant::make(vms));
  }

  MonoTypePtr with(const Record* v) const override {
    markVisited mv(this->uty);
    Record::Members rms;
    for (const auto& f : v->members()) {
      rms.push_back(Record::Member(f.field, this->s->substitute(f.type), f.offset));
    }
    return MonoTypePtr(Record::make(rms));
  }

  MonoTypePtr with(const Func* v) const override {
    markVisited mv(this->uty);
    MonoTypePtr a = this->s->substitute(v->argument());
    MonoTypePtr r = this->s->substitute(v->result());
    return MonoTypePtr(Func::make(a, r));
  }

  MonoTypePtr with(const Exists* v) const override {
    markVisited mv(this->uty);
    MonoTypePtr at = this->s->substitute(v->absType());
    return MonoTypePtr(Exists::make(v->absTypeName(), at));
  }

  MonoTypePtr with(const Recursive* v) const override {
    markVisited mv(this->uty);
    MonoTypePtr rt = this->s->substitute(v->recType());
    return MonoTypePtr(Recursive::make(v->recTypeName(), rt));
  }

  MonoTypePtr with(const TExpr* v) const override {
    markVisited mv(this->uty);

    // (Not reached: such a type has no free variables as far as substitution
    // is concerned, whatever types its expression ascribes, so substitute()
    // returns it as it is before getting here. If it were reached, there
    // would be nothing to do but that -- the expression belongs to the type,
    // and to everyone who has that type, and is not to be written into.)
    return TExpr::make(v->expr());
  }
};

MonoTypePtr MonoTypeUnifier::substitute(const MonoTypePtr& ty) {
  inferenceDepthGuard depthGuard("substitution");

  if (isMonoSingular(ty)) {
    return ty;
  }

  UTypeRec& uty = this->m.find(ty);
  if (uty.donebc > 0 && uty.donebc == this->bcount) {
    return uty.ty;
  } else if (uty.visited) {
    throw std::runtime_error("Cannot infer infinite type");
  } else {
    uty.ty     = switchOf(uty.ty, substituteInto(this, uty));
    uty.donebc = this->bcount;
    return uty.ty;
  }
}

namespace {
struct typeVariablesF : public walkTy {
  std::vector<const MonoType*>* out;
  typeVariablesF(std::vector<const MonoType*>* out) : out(out) { }
  UnitV with(const TVar* v) const override {
    this->out->push_back(v);
    return unitv;
  }
};
}

void MonoTypeUnifier::watchLocalType(uint64_t scope, const MonoTypePtr& ty) {
  // (a type that can't be substituted is an error for whoever needs the type, at the place
  // that needs it: not for this, which only wants to know when it changes)
  std::vector<const MonoType*> tvs;
  try {
    switchOf(substitute(ty), typeVariablesF(&tvs));
  } catch (std::exception&) {
    this->localTypes.unknown = true;
    return;
  }
  for (const MonoType* tv : tvs) {
    std::vector<uint64_t>& scopes = this->localTypes.tvars[tv];
    if (std::find(scopes.begin(), scopes.end(), scope) == scopes.end()) {
      scopes.push_back(scope);
    }
  }
}

uint64_t MonoTypeUnifier::localTypesKnown(const TEnvPtr& tenv) {
  if (!tenv->local()) {
    return 0;
  }
  LocalTypesWatched& w = this->localTypes;
  if (w.unknown) {
    // (never the same answer twice)
    return static_cast<uint64_t>(1) << 62 | ++w.changes;
  }

  // what has been learned since the last time, and of which scopes' variables
  for (; w.rebindingsSeen < this->rebound.size(); ++w.rebindingsSeen) {
    const MonoTypePtr tv = this->rebound[w.rebindingsSeen];
    if (!tv) {
      // (anything, of any of them: look at them all again as they come up)
      for (auto& scope : w.scopes) {
        ++scope.second.learned;
        scope.second.binds = static_cast<uint64_t>(-1);
      }
      ++w.changes;
    } else if (is<TVar>(tv) == nullptr) {
      // (a type changed form, and might be in any of them: the type variables are as they were)
      for (auto& scope : w.scopes) {
        ++scope.second.learned;
      }
      ++w.changes;
    } else {
      auto wtv = w.tvars.find(tv.get());
      if (wtv != w.tvars.end()) {
        std::vector<uint64_t> scopes;
        scopes.swap(wtv->second);
        w.tvars.erase(wtv);
        for (uint64_t scope : scopes) {
          ++w.scopes[scope].learned;
          // (and what it stands for now is what there is to learn about next)
          watchLocalType(scope, tv);
        }
        ++w.changes;
      }
    }
  }

  const uint64_t envChanges = localEnvChanges();
  if (w.tenv == tenv->id() && w.envChanges == envChanges && w.atChanges == w.changes) {
    return w.known;
  }

  uint64_t known = 1;
  for (const TEnv* e = tenv.get(); e != nullptr && e->local(); e = e->outer()) {
    LocalTypesWatched::Scope& scope = w.scopes[e->id()];
    if (scope.learned == 0 || scope.binds != e->bindCount()) {
      scope.binds = e->bindCount();
      ++scope.learned;

      MonoTypes tys;
      e->ownTypes(&tys);
      for (const auto& ty : tys) {
        watchLocalType(e->id(), ty);
      }
    }
    known += scope.learned;
  }

  if (w.unknown) {
    return static_cast<uint64_t>(1) << 62 | ++w.changes;
  }

  w.tenv       = tenv->id();
  w.envChanges = envChanges;
  w.atChanges  = w.changes;
  w.known      = known;
  return known;
}

MonoTypes MonoTypeUnifier::substitute(const MonoTypes& ts) {
  MonoTypes result;
  for (const auto &t : ts) {
    result.push_back(substitute(t));
  }
  return result;
}

size_t MonoTypeUnifier::merge(const MonoTypeUnifier& u) {
  // (joined without a record of what each join does)
  if (this->wholeExpression) {
    this->rebound.push_back(MonoTypePtr());
  }
  return this->m.merge(u.m);
}

MonoTypeSubst MonoTypeUnifier::substitution() {
  MonoTypeSubst result;
  for (const MonoTypePtr& bt : this->m.values()) {
    if (const TVar* vn = is<TVar>(bt)) {
      MonoTypePtr bv = substitute(bt);
      if (bv != bt) {
        result[vn->name()] = bv;
      }
    }
  }
  return result;
}

scoped_unification_suppression::scoped_unification_suppression(MonoTypeUnifier* u, const std::string& sv) : u(u), sv(sv) {
  this->u->suppress(this->sv);
}

scoped_unification_suppression::~scoped_unification_suppression() {
  this->u->unsuppress(this->sv);
}

// in-place substitutions for qualified types
MonoTypePtr substitute(MonoTypeUnifier* u, const MonoTypePtr& ty) {
  return u->substitute(ty);
}

MonoTypes substitute(MonoTypeUnifier* u, const MonoTypes& tys) {
  MonoTypes r;
  for (const auto &ty : tys) {
    r.push_back(u->substitute(ty));
  }
  return r;
}

ConstraintPtr substitute(MonoTypeUnifier* u, const ConstraintPtr& cst) {
  cst->update(u);
  return cst;
}

Constraints substitute(MonoTypeUnifier* u, const Constraints& cs) {
  for (const auto &c : cs) {
    substitute(u, c);
  }
  return cs;
}

QualTypePtr substitute(MonoTypeUnifier* u, const QualTypePtr& qty) {
  qty->constraints() = substitute(u, qty->constraints());
  qty->monoType(substitute(u, qty->monoType()));
  return qty;
}

struct exprTypeSubst : public switchExprTyFnM {
  MonoTypeUnifier* u;
  exprTypeSubst(MonoTypeUnifier* u) : u(u) { }

  QualTypePtr withTy(const QualTypePtr& qt) const override {
    return substitute(this->u, qt);
  }
};

ExprPtr substitute(MonoTypeUnifier* u, const ExprPtr& e) {
  switchOf(e, exprTypeSubst(u));
  return e;
}

// a simple test to determine if two types _can_ be unified
bool unifiable(const TEnvPtr& tenv, const MonoTypePtr& t0, const MonoTypePtr& t1) {
  if (*t0 == *t1) {
    return true;
  }

  try {
    MonoTypeUnifier s(tenv);
    mgu(t0, t1, &s);
    s.substitute(t0);
    return true;
  } catch (std::exception&) {
    return false;
  }
}

bool unifiable(const TEnvPtr& tenv, const MonoTypes& ts0, const MonoTypes& ts1) {
  if (ts0.size() != ts1.size()) {
    return false;
  } else if (ts0.empty()) {
    return true;
  } else {
    try {
      MonoTypeUnifier s(tenv);
      for (size_t i = 0; i < ts0.size(); ++i) {
        if (!(ts0[i] == ts1[i])) {
          mgu(ts0[i], ts1[i], &s);
        }
      }
      s.substitute(ts0[0]);
      return true;
    } catch (std::exception&) {
      return false;
    }
  }
}

bool unifiable(const TEnvPtr& tenv, const ConstraintPtr& c0, const ConstraintPtr& c1) {
  MonoTypes ts0;
  typeSeqForm(c0, &ts0);

  MonoTypes ts1;
  typeSeqForm(c1, &ts1);

  return unifiable(tenv, ts0, ts1);
}

// allow unqualifiers to fill in any implied type variables in a constraint
//   (e.g.: multi-parameter type classes with functional dependencies)
bool refine(const TEnvPtr& tenv, const ConstraintPtr& c, MonoTypeUnifier* s, Definitions* ds) {
  if (c->state != Constraint::Unresolved) {
    return false;
  } else {
    if (tenv->debugConstraintRefine()) {
      std::cout << "  == refine ==> " << c << std::endl;
    }

    c->update(s);
    if (!s->isForWholeExpression()) {
      if (tenv->lookupUnqualifier(c)->refine(tenv, c, s, ds)) {
        c->update(s);
        return true;
      }
      return false;
    }

    // Refining a constraint that was refined before to no effect can only have one now if
    // there is something else to go on: its arguments (which is to say, something learned
    // about a type variable in them), the scope or the types of the local variables in it,
    // what is defined outside of any scope, or what the classes know. Inference refines
    // every unresolved constraint beneath a node at each node, so without this an expression
    // that leaves many unresolved does all of that work over at every node (OSS-Fuzz issue
    // 598735857).
    Constraint::Unrefined& was = c->unrefined;

    Constraint::Unrefined now;
    now.unifier = s->id();
    now.tenv    = tenv->id();
    now.roots   = rootEnvChanges();
    now.classes = classResolutionKnowledge();
    now.locals  = s->localTypesKnown(tenv);

    if (was.unifier == now.unifier && was.tenv == now.tenv && was.roots == now.roots && was.locals == now.locals && was.classes == now.classes && was.args == c->arguments()) {
      return false;
    }

    // (as things are before it is refined: what refining it learns may be what the next try needs)
    now.args = c->arguments();

    if (tenv->lookupUnqualifier(c)->refine(tenv, c, s, ds)) {
      c->update(s);
      was = Constraint::Unrefined();
      return true;
    } else {
      was = std::move(now);
      return false;
    }
  }
}

bool refine(const TEnvPtr& tenv, const Constraints& cs, MonoTypeUnifier* s, Definitions* ds) {
  // this fixpoint runs until a whole pass refines nothing. A convergent set
  // reaches that quickly, but a pathological one can keep reporting an update
  // without ever converging, spinning here forever and pinning the inference
  // thread (STRFR-433979). Cap the passes and raise a recoverable error. The
  // worst case for a well-founded set is one pass per constraint (information
  // propagating one constraint at a time), so the bound scales with the set
  // size -- generously, so a large machine-generated set that legitimately
  // needs many passes is not refused -- with a floor for small sets.
  const size_t maxRefinePasses = 100000 + 8 * cs.size();
  size_t passes = 0;

  bool upd = true;
  while (upd) {
    if (++passes > maxRefinePasses) {
      throw std::runtime_error("Constraint refinement did not converge within " + std::to_string(maxRefinePasses) + " passes");
    }
    upd = false;
    for (const auto &c : cs) {
      upd |= refine(tenv, c, s, ds);
    }
  }
  return false;
}

bool refine(const TEnvPtr& tenv, const QualTypePtr& qty, MonoTypeUnifier* s, Definitions* ds) {
  // first reduce this set of constraints as much as possible
  ConstraintSet cs;
  for (const auto& c : qty->constraints()) {
    cs.insert(tenv, c, s);
  }

  // then refine the remaining constraints after reduction
  Constraints qtr = cs.constraints();
  bool result = refine(tenv, qtr, s, ds);

  // and the input type should reflect this refined constraint set
  qty->constraints() = qtr;
  return result;
}

bool refine(const TEnvPtr& tenv, const ExprPtr& e, MonoTypeUnifier* s, Definitions* ds) {
  return refine(tenv, e->type(), s, ds);
}

// type inference refines the constraints of each node's type as it makes it, and
// a node's constraints are all of those of the nodes under it that are not yet
// resolved. That is usually a handful, but an expression can carry many that only
// unqualifying it will decide (each 'x ~ y' in a long chain of them leaves an
// ApproxEquiv for a type not yet known, for instance), and then every node above
// them refines them all again: the work grows with the square of the expression.
// So the constraints refined are counted against a budget, shared by the
// inferences nested under it (checking one constraint can infer the type of
// another expression), and inference fails when it runs out.
//
// The most any inference across the test suite refines is about 150,000
// constraints, for the large match table in test/Matching.C; the largest table of
// that shape that the match compiler accepts at all (about 100 rows) refines about
// 290,000. The bound is well above both, and spending it takes about five seconds
// in an optimized build.
static const size_t maxInferenceRefineWork = 1000000;

// what is left of the budget, and whether it has run out (which it does once, and for good)
namespace {
struct InferenceWork {
  size_t left;
  bool   spent;
};
}
static thread_local InferenceWork* inferenceRefineWork = nullptr;

// the work budget of the outermost inference on this thread, while it runs
namespace {
class inferenceWorkBudget {
public:
  inferenceWorkBudget() : work{maxInferenceRefineWork, false}, outermost(inferenceRefineWork == nullptr) {
    if (this->outermost) {
      inferenceRefineWork = &this->work;
    }
  }
  ~inferenceWorkBudget() {
    if (this->outermost) {
      inferenceRefineWork = nullptr;
    }
  }
  inferenceWorkBudget(const inferenceWorkBudget&) = delete;
  inferenceWorkBudget& operator=(const inferenceWorkBudget&) = delete;
private:
  InferenceWork work;
  bool          outermost;
};
}

// (see abandonThreadWork, in lang/threadwork.H)
void abandonInferenceWork(AbandonedThreadWork* was) {
  was->inferenceWork    = inferenceRefineWork != nullptr;
  was->inferenceNesting = inferenceDepth;

  inferenceRefineWork = nullptr;
  inferenceDepth      = 0;
}

// An inference that runs out of work has to fail, and all of it: the budget is
// shared with the inferences nested in it, and those run beneath code that takes
// a failure for an answer (a class asked whether a type has an instance answers
// "no" if finding out throws, and remembers that; an instance generator gives up
// on the instance and leaves the definitions it had started). So
//  * the error is a type of its own, which those places let through as they do
//    the limit on instance resolution -- and it stays that type out of the
//    outermost inference too, since an instance that an expression needs may be
//    made after the expression is inferred (with an inference of its own, beneath
//    the same kind of code);
//  * once the budget has run out it stays that way, and whoever refines for
//    inference asks afterwards whether it did -- in case some place did take the
//    error for an answer;
//  * what the classes remember is forgotten, since an answer memoized on the way
//    out may be one that the error gave.
[[noreturn]] static void inferenceRefineWorkSpent() {
  // (whatever the classes were asked while this unwinds, and since it first did, is no answer)
  forgetClassResolutions();
  throw inference_work_error(
    "Type inference refines more than " + str::from(maxInferenceRefineWork) + " constraints, "
    "with the inferences it is nested in (an expression whose unresolved constraints accumulate at every node?)"
  );
}

static void spendInferenceRefineWork(size_t n) {
  if (inferenceRefineWork == nullptr) {
    return;
  }
  if (inferenceRefineWork->spent) {
    inferenceRefineWorkSpent();
  }
  if (n > inferenceRefineWork->left) {
    inferenceRefineWork->spent = true;
    inferenceRefineWorkSpent();
  }
  inferenceRefineWork->left -= n;
}

static void checkInferenceRefineWork() {
  if (inferenceRefineWork != nullptr && inferenceRefineWork->spent) {
    inferenceRefineWorkSpent();
  }
}

// utilities for working with some basic types
Record::Members makeRecordMembers(const MkRecord::FieldDefs& fds, const MonoTypes& mts) {
  Record::Members r;
  int i = 0;
  for (auto f = fds.begin(); f != fds.end(); ++f, ++i) {
    r.push_back(Record::Member(f->first, mts[i]));
  }
  return r;
}

// A local variable bound by 'let' or 'unpack' is given the whole qualified type of its value, so
// each use of it states the value's constraints again. Inference relies on that (an annotation on
// such a use can refine those constraints), but nothing after inference does: the constraints are
// stated by the value, and by the binding expression that merges them in.
//
// What comes after inference reads a constraint on a variable's type as "this is the symbol that
// the constraint was introduced for", and replaces the variable by its name: an overloaded
// function by its instance, 'fieldValue' by a projection. A local that repeats its value's
// constraints, and happens to be named like such a symbol, was taken for it. A regex capture
// group can name one: '(?<slice>.*)' binds 'slice' to a call of the overloaded 'slice', and
// '(?<fieldValue>.*)' binds 'fieldValue' in an expression that reads fields (OSS-Fuzz 597426287).
//
// So the uses of local variables that have constraints are noted as they are typed, and when
// inference is done their types are left with no constraints.
using LocalUses = std::vector<Var*>;

static void unqualifyLocalUses(const LocalUses& uses) {
  for (Var* v : uses) {
    v->type(qualtype(v->type()->monoType()));
  }
}

// 'unpack x = p in e' opens a package 'p :: exists E.T': 'x' has the type 'T' in 'e', where 'E'
// is a type that nothing is known about except that it is the one 'p' hides. So each 'unpack' is
// typed with a hidden type of its own (freshHiddenType), which unifies only with itself: what one
// package hides can't be taken for what another hides, nor for a type that can be written.
//
// The hidden type means something only where 'x' does. If it were the type of anything outside of
// 'e' -- of the 'unpack' itself, or of a variable bound around it that 'e' passes a hidden value
// to -- then a value of it could be kept after 'e' is done, and met again by an 'unpack' of a
// different package at the same place in the program (the same hidden type, hiding another type).
// So the packages opened are noted as they are typed, and when inference is done a hidden type
// may be mentioned only by the types of the terms within the 'e' that it was made for.
//
// (This reads the types of terms and not their constraints. Each term repeats the constraints of
// the terms within it until they are eliminated, which is after inference, so the constraints of
// a term outside of 'e' mention the hidden type whenever 'e' reads a field of 'x'.)
//
// Nor is the size of a hidden value known where 'x' is used. A hidden value is laid out as one
// char (unpackedType), which is right for all that can be done to it by reference -- it stays
// where it is in its package, and its address is passed on -- and wrong for anything that copies
// it or makes room for it, which would copy or make one byte: a record, an array or a variant
// made with it inside, a function that captures it (and so stores it in a record), an assignment,
// or a function that it is the argument or the result of, since a function is free to copy what
// it is given. So a term whose type mentions a hidden type has to be one that only refers to a
// value where it already is:
//
//   * the unpacked variable, or a variable that 'let' binds to such a term
//   * a field of such a term
//   * a 'let', an 'unpack' or a type annotation that such a term is the result of
//
// The package's own function is a field of the unpacked variable, and the one thing that can be
// done with it is to apply it: its type mentions the hidden type, so nothing else may take it,
// and nothing but what the package hides can be passed to it. Which is to say that what this
// leaves is the use that packages are made for, 'x.0(x.1, ...)'.
using OpenedPackages = std::map<const Unpack*, MonoTypePtr>;
using HiddenTypes    = std::set<const MonoType*>; // (a type is identified by its address)

struct hiddenTypesOfF : public walkTy {
  HiddenTypes* out;
  explicit hiddenTypesOfF(HiddenTypes* out) : out(out) { }

  UnitV with(const Prim* v) const override {
    if (isHiddenType(v)) {
      this->out->insert(v);
    }
    return unitv;
  }
};

struct hiddenTypeScopeF : public switchExprTyFnM {
  const OpenedPackages& opened;

  std::map<const MonoType*, std::string> made;    // the hidden types of this inference, and the variables they were made for
  HiddenTypes                            inScope; // the ones made for an 'unpack' whose body is being read
  std::map<std::string, size_t>          refs;    // the variables bound, where this is reading, to a value that is or holds a hidden one

  // the hidden types that a type mentions (asked once per type: many terms share a type)
  mutable std::unordered_map<const MonoType*, HiddenTypes> mentions;

  explicit hiddenTypeScopeF(const OpenedPackages& opened) : opened(opened) {
    for (const auto& o : opened) {
      this->made[o.second.get()] = o.first->varName();
    }
  }

  const HiddenTypes& hiddenTypesOf(const QualTypePtr& qty) const {
    static const HiddenTypes none;
    if (qty == QualTypePtr()) {
      return none;
    }
    const MonoTypePtr& ty = qty->monoType();

    auto m = this->mentions.find(ty.get());
    if (m == this->mentions.end()) {
      m = this->mentions.insert(std::make_pair(ty.get(), HiddenTypes())).first;
      switchOf(ty, hiddenTypesOfF(&m->second));
    }
    return m->second;
  }

  bool mentionsHiddenType(const ExprPtr& e) const {
    return !hiddenTypesOf(e->type()).empty();
  }

  // a term that may refer to a hidden value: is it where that value means something?
  void checkScope(const Expr* e) const {
    for (const MonoType* h : hiddenTypesOf(e->type())) {
      auto v = this->made.find(h);
      if (v != this->made.end() && this->inScope.count(h) == 0) {
        throw std::runtime_error(
          "The type hidden by the package that 'unpack " + v->second + "' opens can't be used outside of that 'unpack', but is in the type: " + show(e->type()->monoType())
        );
      }
    }
  }

  [[noreturn]] static void failOnCopy(const QualTypePtr& qty) {
    throw std::runtime_error(
      "A value of a type that a package hides has no known size, so it can only be passed to that package's own function "
      "(as in 'unpack x = p in x.0(x.1, ...)'): it can't be copied, stored, captured, returned or passed to anything else, but is in the type: " + show(qty->monoType())
    );
  }

  // every other term than the ones below: it may not mention a hidden type at all
  QualTypePtr withTy(const QualTypePtr& qty) const override {
    if (!hiddenTypesOf(qty).empty()) {
      failOnCopy(qty);
    }
    return qty;
  }

  using switchExprTyFnM::with;

  void bindRef(const std::string& vn)   { ++this->refs[vn]; }
  void unbindRef(const std::string& vn) { if (--this->refs[vn] == 0) { this->refs.erase(vn); } }

  UnitV with(Var* v) override {
    // (a variable that isn't bound to a reference here is a function's argument, or a function
    // defined elsewhere that would be used at a hidden type)
    if (!hiddenTypesOf(v->type()).empty() && this->refs.count(v->value()) == 0) {
      failOnCopy(v->type());
    }
    checkScope(v);
    return unitv;
  }

  UnitV with(Proj* v) override {
    switchOf(v->record(), *this);
    checkScope(v);
    return unitv;
  }

  UnitV with(Assump* v) override {
    switchOf(v->expr(), *this);
    checkScope(v);
    return unitv;
  }

  UnitV with(Let* v) override {
    switchOf(v->varExpr(), *this);

    bool ref = mentionsHiddenType(v->varExpr());
    if (ref) { bindRef(v->var()); }
    switchOf(v->bodyExpr(), *this);
    if (ref) { unbindRef(v->var()); }

    checkScope(v);
    return unitv;
  }

  UnitV with(Unpack* v) override {
    switchOf(v->package(), *this);

    auto o = this->opened.find(v);
    if (o == this->opened.end()) {
      // (not opened: the variable is the package itself, which may be one made where a hidden
      // type is in scope)
      bool ref = mentionsHiddenType(v->package());
      if (ref) { bindRef(v->varName()); }
      switchOf(v->expr(), *this);
      if (ref) { unbindRef(v->varName()); }
    } else {
      this->inScope.insert(o->second.get());
      bindRef(v->varName());
      switchOf(v->expr(), *this);
      unbindRef(v->varName());
      this->inScope.erase(o->second.get());
    }

    // (the type of the 'unpack' is the type of its body, and is read out of scope here)
    checkScope(v);
    return unitv;
  }

  UnitV with(Assign* v) override {
    switchOf(v->left(), *this);
    switchOf(v->right(), *this);

    // (an assignment has no type to speak of, but copies a value of the type of its sides)
    if (mentionsHiddenType(v->left()))  { failOnCopy(v->left()->type()); }
    if (mentionsHiddenType(v->right())) { failOnCopy(v->right()->type()); }
    return unitv;
  }
};

static void checkHiddenTypeScopes(const ExprPtr& e, const OpenedPackages& opened) {
  if (!opened.empty()) {
    hiddenTypeScopeF check(opened);
    switchOf(e, check);
  }
}

// type inference
struct expTypeInfF : public switchExprM<UnitV> {
  const TEnvPtr& tenv;
  MonoTypeUnifier* u;
  Definitions* ds;

  // the type environment that inference started in, and the uses of qualified local variables
  // found since (see unqualifyLocalUses)
  const TEnv* root;
  LocalUses*  localUses;

  // the packages opened since inference started (see checkHiddenTypeScopes)
  OpenedPackages* opened;

  expTypeInfF(const TEnvPtr& tenv, MonoTypeUnifier* u, Definitions* ds, const TEnv* root, LocalUses* localUses, OpenedPackages* opened) : tenv(tenv), u(u), ds(ds), root(root), localUses(localUses), opened(opened) { }

  const QualTypePtr& qt(const QualTypePtr& qty) {
    spendInferenceRefineWork(qty->constraints().size());
    refine(this->tenv, qty, this->u, this->ds);
    checkInferenceRefineWork();
    return qty;
  }

  QualTypePtr qt(const Constraints& csts, const MonoTypePtr& mt) {
    return qt(qualtype(csts, mt));
  }

  UnitV mkprim(Expr* e, const std::string& pn) const {
    e->type(qualtype(MonoTypePtr(Prim::make(pn))));
    return unitv;
  }

  UnitV with(Unit* v) override   { return mkprim(v, "unit"); }
  UnitV with(Bool* v) override   { return mkprim(v, "bool"); }
  UnitV with(Char* v) override   { return mkprim(v, "char"); }
  UnitV with(Byte* v) override   { return mkprim(v, "byte"); }
  UnitV with(Short* v) override  { return mkprim(v, "short"); }
  UnitV with(Int* v) override    { return mkprim(v, "int"); }
  UnitV with(Long* v) override   { return mkprim(v, "long"); }
  UnitV with(Int128* v) override { return mkprim(v, "int128"); }
  UnitV with(Float* v) override  { return mkprim(v, "float"); }
  UnitV with(Double* v) override { return mkprim(v, "double"); }

  UnitV with(Var* v) override {
    v->type(this->tenv->lookup(v->value())->instantiate());

    // is this a local variable with a qualified type?  (bound since inference started)
    if (!v->type()->constraints().empty()) {
      for (const TEnv* f = this->tenv.get(); f != nullptr && f != this->root; f = f->parentTypeEnv().get()) {
        if (f->hasImmediateBinding(v->value())) {
          this->localUses->push_back(v);
          break;
        }
      }
    }
    return unitv;
  }

  UnitV with(Let* v) override {
    switchOf(v->varExpr(), *this);
    switchOf(v->bodyExpr(), expTypeInfF(bindFrame(this->tenv, v->var(), v->varExpr()->type()), this->u, this->ds, this->root, this->localUses, this->opened));

    Constraints cs = mergeConstraints(v->varExpr()->type()->constraints(), v->bodyExpr()->type()->constraints());
    v->type(qt(cs, v->bodyExpr()->type()->monoType()));
    return unitv;
  }

  static TEnvPtr letRecFrame(const TEnvPtr& ptenv, const LetRec::Bindings& bs) {
    // assume that letrec bindings must be functions
    TEnvPtr r(new TEnv(ptenv));
    for (const auto& b : bs) {
      r->bind(b.first, polytype(MonoTypePtr(Func::make(freshTypeVar(), freshTypeVar()))));
    }
    return r;
  }

  UnitV with(LetRec* v) override {
    TEnvPtr lrtenv = letRecFrame(this->tenv, v->bindings());

    Constraints cs;
    for (auto& b : v->bindings()) {
      switchOf(b.second, expTypeInfF(lrtenv, this->u, this->ds, this->root, this->localUses, this->opened));
      mgu(b.second, lrtenv->lookup(b.first)->instantiate(), this->u);
      mergeConstraints(b.second->type()->constraints(), &cs);
    }

    switchOf(v->bodyExpr(), expTypeInfF(lrtenv, this->u, this->ds, this->root, this->localUses, this->opened));
    mergeConstraints(v->bodyExpr()->type()->constraints(), &cs);

    v->type(qt(cs, v->bodyExpr()->type()->monoType()));
    return unitv;
  }

  UnitV with(Fn* v) override {
    MonoTypes argl = freshTypeVars(v->varNames().size());
    switchOf(v->body(), expTypeInfF(fnFrame(this->tenv, v->varNames(), argl), this->u, this->ds, this->root, this->localUses, this->opened));

    v->type(qt(v->body()->type()->constraints(), MonoTypePtr(Func::make(tuplety(argl), v->body()->type()->monoType()))));
    return unitv;
  }

  UnitV with(App* v) override {
    switchOf(v->fn(), *this);

    Constraints csts;
    mergeConstraints(v->fn()->type()->constraints(), &csts);

    MonoTypes atys;
    for (auto &a : v->args()) {
      switchOf(a, *this);
      mergeConstraints(a->type()->constraints(), &csts);
      atys.push_back(a->type()->monoType());
    }

    MonoTypePtr irty = freshTypeVar();
    mgu(v->fn(), qt(csts, functy(atys, irty)), this->u);
    v->type(qt(csts, irty));
    return unitv;
  }

  UnitV with(Assign* v) override {
    switchOf(v->left(),  *this);
    switchOf(v->right(), *this);

    // for now, we have a special-case for assignment into records
    if (Proj* p = is<Proj>(v->left())) {
      // try to patch the constraint for the left read to instead become a write
      // there should always be such a constraint, given the definition of type inference on record projections
      bool foundcst = false;
      for (const auto& cst : v->left()->type()->constraints()) {
        HasField hf;
        if (dec(cst, &hf)) {
          if (const TString* lbl = is<TString>(hf.fieldName)) {
            MonoTypePtr trecty = this->u->substitute(hf.recordType);
            MonoTypePtr arecty = this->u->substitute(p->record()->type()->monoType());

            if (lbl->value() == p->field() && *trecty == *arecty) {
              hf.direction  = HasField::Write;
              hf.recordType = arecty;
              hf.fieldType  = v->right()->type()->monoType();
              upd(cst, hf);

              p->record()->type()->monoType(arecty);
              foundcst = true;
            }
          }
        }
      }

      if (!foundcst) {
        throw annotated_error(*v, "Internal error, type inference on record assignment is internally inconsistent");
      }

      Constraints cs;
      mergeConstraints(v->left()->type()->constraints(), &cs);
      mergeConstraints(v->right()->type()->constraints(), &cs);

      v->type(qt(cs, MonoTypePtr(Prim::make("unit"))));
      return unitv;
    } else {
      mgu(v->left(), v->right(), this->u);

      Constraints cs = mergeConstraints(v->left()->type()->constraints(), v->right()->type()->constraints());
      v->type(qt(cs, MonoTypePtr(Prim::make("unit"))));
      return unitv;
    }
  }

  UnitV with(MkArray* v) override {
    Constraints cs;
    MonoTypePtr ety  = freshTypeVar();
    QualTypePtr qety = qualtype(ety);

    for (auto &e : v->values()) {
      switchOf(e, *this);
      mgu(e, qety, this->u);
      cs = mergeConstraints(e->type()->constraints(), cs);
    }

    v->type(qt(cs, arrayty(ety)));
    return unitv;
  }

  // V hasfield x:T => <:x:T:> :: V
  UnitV with(MkVariant* v) override {
    switchOf(v->value(), *this);

    MonoTypePtr   vty  = freshTypeVar();
    ConstraintPtr c    = std::make_shared<Constraint>(CtorVerifier::constraintName(), list(vty, MonoTypePtr(TString::make(v->label())), v->value()->type()->monoType()));
    Constraints   cs   = mergeConstraints(v->value()->type()->constraints(), list(c));

    v->type(qt(cs, vty));
    return unitv;
  }

  UnitV with(MkRecord* v) override {
    QualTypes ftys;
    str::set fnames;

    for (MkRecord::FieldDefs::const_iterator f = v->fields().begin(); f != v->fields().end(); ++f) {
      if (!fnames.insert(f->first).second) {
        throw annotated_error(*v, "Duplicate field name introduction: " + f->first);
      }

      switchOf(f->second, *this);
      ftys.push_back(f->second->type());
    }

    QualLiftedMonoTypes qmt = liftQualifiers(ftys);
    v->type(qt(qmt.first, MonoTypePtr(Record::make(makeRecordMembers(v->fields(), qmt.second)))));
    return unitv;
  }

  UnitV with(AIndex* v) override {
    v->index(assume(fncall(var("convert", v->index()->la()), list(v->index()), v->index()->la()), primty("long"), v->index()->la()));

    switchOf(v->array(), *this);
    switchOf(v->index(), *this);

    MonoTypePtr elemTy = freshTypeVar();
    mgu(v->array(), qualtype(arrayty(elemTy)), this->u);
    mgu(v->index(), qualtype(Prim::make("long")), this->u);

    Constraints cs = mergeConstraints(v->array()->type()->constraints(), v->index()->type()->constraints());
    v->type(qt(cs, elemTy));
    return unitv;
  }

  // infer a qualified or unqualified type for variant case analysis
  // (depending on whether or not a default case is specified)
  UnitV withGenericMeaning(Case* v) {
    switchOf(v->variant(), *this);

    MonoTypePtr    rty = freshTypeVar();
    Case::Bindings cbs;
    Constraints    cs;
    Constraints    vcs;

    for (Case::Bindings::const_iterator b = v->bindings().begin(); b != v->bindings().end(); ++b) {
      MonoTypePtr bty = freshTypeVar();
      switchOf(b->exp, expTypeInfF(bindFrame(this->tenv, b->vname, bty), this->u, this->ds, this->root, this->localUses, this->opened));

      mgu(b->exp, qualtype(rty), this->u);

      cbs.push_back(Case::Binding(b->selector, b->vname, b->exp));
      cs = mergeConstraints(cs, b->exp->type()->constraints());
      vcs.push_back(std::make_shared<Constraint>(CtorVerifier::constraintName(), list(v->variant()->type()->monoType(), MonoTypePtr(TString::make(b->selector)), bty)));
    }
    v->variant()->type(qt(mergeConstraints(vcs, v->variant()->type()->constraints()), v->variant()->type()->monoType()));

    if (v->defaultExpr()) {
      switchOf(v->defaultExpr(), *this);
      mgu(v->defaultExpr(), qualtype(rty), this->u);
      cs = mergeConstraints(cs, v->defaultExpr()->type()->constraints());
    }
    cs = mergeConstraints(cs, v->variant()->type()->constraints());
    v->type(qt(cs, rty));

    return unitv;
  }

  UnitV with(Case* v) override {
    // if a default case is specified, the set of variant constructors is open
    if (v->defaultExpr().get() != nullptr) {
      return withGenericMeaning(v);
    }

    // no default case, assume that this 'case' term fully contains the constructor set
    Case::Bindings   cbs;
    Variant::Members vms;
    MonoTypePtr      rty = freshTypeVar();
    Constraints      cs;
    int              cidx = 0;

    for (auto &b : v->bindings()) {
      MonoTypePtr bty = freshTypeVar();
      switchOf(b.exp, expTypeInfF(bindFrame(this->tenv, b.vname, bty), this->u, this->ds, this->root, this->localUses, this->opened));

      mgu(b.exp, qualtype(rty), this->u);

      cbs.push_back(Case::Binding(b.selector, b.vname, b.exp));
      vms.push_back(Variant::Member(b.selector, bty, cidx++));
      cs = mergeConstraints(cs, b.exp->type()->constraints());
    }

    switchOf(v->variant(), *this);

    // now we need to infer the variant type, but as a bit of a hack, let's see if the lhs actually has a type on it
    // and if so then we can patch up the inferred constructor IDs
    if (const Variant* vty = is<Variant>(v->variant()->type()->monoType())) {
      for (auto &vm : vms) {
        try {
          vm.id = vty->id(vm.selector);
        } catch (...) {
        }
      }
    }
    mgu(v->variant(), qualtype(Variant::make(vms)), this->u);

    // finally the type of this case analysis merges constraints across all cases and all branches have the same result type
    cs = mergeConstraints(cs, v->variant()->type()->constraints());
    v->type(qt(cs, rty));
    return unitv;
  }

  UnitV with(Switch* v) override {
    if (v->bindings().empty()) {
      throw annotated_error(*v, "switch expression requires at least one binding");
    }
    switchOf(v->expr(), *this);
    mgu(v->expr(), qualtype(v->bindings()[0].value->primType()), this->u);

    Constraints cs = v->expr()->type()->constraints();

    Switch::Bindings& bs = v->bindings();
    switchOf(bs[0].exp, *this);
    QualTypePtr bty = bs[0].exp->type();
    cs = mergeConstraints(cs, bty->constraints());

    for (size_t i = 1; i < bs.size(); ++i) {
      switchOf(bs[i].exp, *this);
      mgu(bs[i].exp, bty, this->u);
      cs = mergeConstraints(cs, bs[i].exp->type()->constraints());
    }

    if (v->defaultExpr()) {
      switchOf(v->defaultExpr(), *this);
      mgu(v->defaultExpr(), bty, this->u);
      cs = mergeConstraints(cs, v->defaultExpr()->type()->constraints());
    }

    v->type(qt(cs, bty->monoType()));
    return unitv;
  }

  // E.f => (E::R).f :: R hasfield f:t => t
  UnitV with(Proj* v) override {
    switchOf(v->record(), *this);

    MonoTypePtr   fty  = freshTypeVar();
    ConstraintPtr fcst = HasField::constraint(HasField::Read, v->record()->type()->monoType(), MonoTypePtr(TString::make(v->field())), fty, v->record());
    Constraints   cs   = mergeConstraints(v->record()->type()->constraints(), list(fcst));

    v->type(qt(cs, fty));
    return unitv;
  }

  UnitV with(Assump* v) override {
    switchOf(v->expr(), *this);
    mgu(v->expr(), v->ty(), this->u);

    // hack?  allow user refinement of type predicates
    // this works by unifying user constraints with inferred constraints IFF there's just one unifiable constraint inferred for each user constraint
    QualTypePtr eqty = qt(v->expr()->type()->constraints(), v->expr()->type()->monoType());
    QualTypePtr uqty = qt(v->ty()->constraints(), v->ty()->monoType());

    for (const ConstraintPtr& uc : uqty->constraints()) {
      ConstraintPtr cec; // the one plausible constraint to unify with (if just one can be found)

      for (const ConstraintPtr& ec : eqty->constraints()) {
        ec->update(this->u);
        // (asked without recording the answer: a constraint marked as satisfied is never refined,
        // and nothing has refined this one with what was just unified)
        const bool isSatisfied =
          ec->state == Constraint::Satisfied ||
          (ec->state == Constraint::Unresolved && this->tenv->lookupUnqualifier(ec)->satisfied(this->tenv, ec, this->ds));
        if (!isSatisfied) {
          if (ec->name() == uc->name() && unifiable(this->tenv, uc, ec)) {
            if (cec) {
              // ambiguous, do nothing
              cec = ConstraintPtr();
              break;
            } else {
              cec = ec;
            }
          }
        }
      }

      if (cec) {
        mgu(cec, uc, this->u);
      }
    }
    v->type(qt(mergeConstraints(uqty->constraints(), eqty->constraints()), eqty->monoType()));
    return unitv;
  }

  UnitV with(Pack* v) override {
    switchOf(v->expr(), *this);

    MonoTypePtr   packedType = freshTypeVar();
    ConstraintPtr pcst       = std::make_shared<Constraint>(Existentials::constraintName(), list(v->expr()->type()->monoType(), packedType));

    Constraints cs = mergeConstraints(v->expr()->type()->constraints(), list(pcst));
    v->type(qt(cs, packedType));
    return unitv;
  }

  UnitV with(Unpack* v) override {
    switchOf(v->package(), *this);

    // open the package at a hidden type of its own (if it isn't known to be a package here, the
    // variable is the unopened value, and nothing can be projected out of it)
    QualTypePtr pty = substitute(this->u, v->package()->type());
    if (const Exists* ety = is<Exists>(pty->monoType())) {
      MonoTypePtr hty = freshHiddenType(ety);
      (*this->opened)[v] = hty;
      pty = qualtype(pty->constraints(), openedType(ety, hty));
    }
    switchOf(v->expr(), expTypeInfF(bindFrame(this->tenv, v->varName(), pty), this->u, this->ds, this->root, this->localUses, this->opened));

    Constraints cs = mergeConstraints(v->package()->type()->constraints(), v->expr()->type()->constraints());

    v->type(qt(cs, v->expr()->type()->monoType()));
    return unitv;
  }
};

// apply a substitution across all type references in a term
struct applySubstitutionF : public switchExprTyFnM {
  MonoTypeUnifier* s;
  applySubstitutionF(MonoTypeUnifier* s) : s(s) { }

  QualTypePtr withTy(const QualTypePtr& qt) const override {
    return substitute(this->s, qt);
  }
};

// perform type inference, explicit annotation and substitution
ExprPtr validateType(const TEnvPtr& tenv, const ExprPtr& e, Definitions* ds) {
  inferenceWorkBudget work;
  try {
    MonoTypeUnifier u(tenv);
    u.forWholeExpression();
    LocalUses localUses;
    OpenedPackages opened;
    switchOf(e, expTypeInfF(tenv, &u, ds, tenv.get(), &localUses, &opened));
    refine(tenv, e, &u, ds);
    checkInferenceRefineWork();
    switchOf(e, applySubstitutionF(&u));
    checkHiddenTypeScopes(e, opened);
    unqualifyLocalUses(localUses);
    return e;
  } catch (inference_work_error& ex) {
    // (it stays the error that it is, for the places above that tell it by its type)
    if (ex.placed()) {
      throw;
    }
    throw inference_work_error(*e, ex.message());
  } catch (annotated_error&) {
    throw;
  } catch (std::exception& ex) {
    throw annotated_error(*e, ex.what());
  }
}

ExprPtr validateType(const TEnvPtr& tenv, const std::string& vname, const ExprPtr& e, Definitions* ds) {
  inferenceWorkBudget work;
  try {
    MonoTypeUnifier u(tenv);
    u.forWholeExpression();

    TEnvPtr rtenv(new TEnv(tenv));
    MonoTypePtr defTy = freshTypeVar();
    rtenv->bind(vname, polytype(defTy));

    ExprPtr result(new Assump(e, qualtype(defTy), e->la()));
    LocalUses localUses;
    OpenedPackages opened;
    switchOf(result, expTypeInfF(rtenv, &u, ds, rtenv.get(), &localUses, &opened));
    switchOf(result, applySubstitutionF(&u));
    checkHiddenTypeScopes(result, opened);
    unqualifyLocalUses(localUses);
    return result;
  } catch (inference_work_error& ex) {
    // (it stays the error that it is, for the places above that tell it by its type)
    if (ex.placed()) {
      throw;
    }
    throw inference_work_error(*e, ex.message());
  } catch (annotated_error&) {
    throw;
  } catch (std::exception& ex) {
    throw annotated_error(*e, ex.what());
  }
}

// find the most general unifier between two types
void mgu(const ExprPtr& e0, const ExprPtr& e1, MonoTypeUnifier* u) {
  try {
    mgu(e0->type(), e1->type(), u);
  } catch (std::runtime_error& ex) {
    throw annotated_error(list(annmsg(ex.what(), e0->la()), annmsg("while unifying with:", e1->la())));
  }
}

void mgu(const ExprPtr& e, const QualTypePtr& t, MonoTypeUnifier* u) {
  try {
    mgu(e->type(), t, u);
  } catch (std::runtime_error& ex) {
    throw annotated_error(list(annmsg(ex.what(), e->la())));
  }
}

void mgu(const ExprPtr& e, const MonoTypePtr& t, MonoTypeUnifier* u) {
  mgu(e, qualtype(t), u);
}

void mgu(const QualTypePtr& t0, const QualTypePtr& t1, MonoTypeUnifier* u) {
  mgu(t0->monoType(), t1->monoType(), u);
}

void mgu(const MonoTypePtr& t0, const MonoTypePtr& t1, MonoTypeUnifier* u) {
  u->unify(t0, t1);
}

void mgu(const MonoTypes& t0s, const MonoTypes& t1s, MonoTypeUnifier* u) {
  if (t0s.size() == t1s.size()) {
    for (size_t i = 0; i < t0s.size(); ++i) {
      mgu(t0s[i], t1s[i], u);
    }
  } else {
    throw std::runtime_error("Cannot unify parameter lists (length mismatch).");
  }
}

void mgu(const ConstraintPtr& c0, const ConstraintPtr& c1, MonoTypeUnifier* u) {
  MonoTypes c0ts;
  typeSeqForm(c0, &c0ts);

  MonoTypes c1ts;
  typeSeqForm(c1, &c1ts);

  mgu(c0ts, c1ts, u);
}

// utilities for dealing with qualified types
QualLiftedMonoTypes liftQualifiers(const QualTypes& qts) {
  QualLiftedMonoTypes r;
  for (const auto &qt : qts) {
    mergeConstraints(qt->constraints(), &r.first);
    r.second.push_back(qt->monoType());
  }
  return r;
}

}

