
#include <algorithm>
#include <atomic>
#include <cstring>
#include <hobbes/eval/hlock.H>
#include <hobbes/lang/constraints.H>
#include <hobbes/lang/expr.H>
#include <hobbes/lang/tylift.H>
#include <hobbes/lang/type.H>
#include <hobbes/lang/typepreds.H>
#include <hobbes/util/array.H>
#include <hobbes/util/codec.H>
#include <hobbes/util/perf.H>
#include <hobbes/util/str.H>
#include <limits>
#include <memory>
#include <set>
#include <sstream>
#include <stdexcept>
#include <streambuf>
#include <unordered_map>
#include <vector>

namespace hobbes {

template <typename T>
  std::string showT(const T& t) {
    std::ostringstream ss;
    t.show(ss);
    return ss.str();
  }

std::string show(const PolyType& e)   { return showT(*simplifyVarNames(e)); }
std::string show(const QualType& e)   { return showT(*simplifyVarNames(e)); }
std::string show(const Constraint& e) { return showT(*simplifyVarNames(e)); }
std::string show(const MonoType& e)   { return showT(*simplifyVarNames(e)); }

std::string show(const PolyType* e)      { return show(*e); }
std::string show(const PolyTypePtr& e)   { return show(*e); }
std::string show(const QualType* e)      { return show(*e); }
std::string show(const QualTypePtr& e)   { return show(*e); }
std::string show(const Constraint* e)    { return show(*e); }
std::string show(const ConstraintPtr& e) { return show(*e); }
std::string show(const MonoType* e)      { return show(*e); }
std::string show(const MonoTypePtr& e)   { return show(*e); }

template <typename T>
  std::string show(const std::set<T>& ts) {
    if (ts.size() == 0) {
      return "{}";
    } else {
      using TCIter = typename std::set<T>::const_iterator;
      TCIter t = ts.begin();
      std::string r = "{" + str::from(*t);
      ++t;
      for (; t != ts.end(); ++t) {
        r += ", ";
        r += str::from(*t);
      }
      return r + "}";
    }
  }

std::string showNoSimpl(const PolyType& e)      { return showT(e); }
std::string showNoSimpl(const QualType& e)      { return showT(e); }
std::string showNoSimpl(const Constraint& e)    { return showT(e); }
std::string showNoSimpl(const MonoType& e)      { return showT(e); }

std::string showNoSimpl(const PolyType* e)      { return showNoSimpl(*e); }
std::string showNoSimpl(const PolyTypePtr& e)   { return showNoSimpl(*e); }
std::string showNoSimpl(const QualType* e)      { return showNoSimpl(*e); }
std::string showNoSimpl(const QualTypePtr& e)   { return showNoSimpl(*e); }
std::string showNoSimpl(const Constraint* e)    { return showNoSimpl(*e); }
std::string showNoSimpl(const ConstraintPtr& e) { return showNoSimpl(*e); }
std::string showNoSimpl(const MonoType* e)      { return showNoSimpl(*e); }
std::string showNoSimpl(const MonoTypePtr& e)   { return showNoSimpl(*e); }

str::seq showNoSimpl(const MonoTypes& ts) {
  str::seq r;
  for (const auto& t : ts) {
    r.push_back(showNoSimpl(t));
  }
  return r;
}

str::seq showNoSimpl(const Constraints& cs) {
  str::seq r;
  for (const auto& c : cs) {
    r.push_back(showNoSimpl(c));
  }
  return r;
}

// type environments
static std::atomic<uint64_t> tenvIdCtr(1);
static std::atomic<uint64_t> rootEnvChangeCtr(1);
static std::atomic<uint64_t> localEnvChangeCtr(1);

uint64_t rootEnvChanges()  { return rootEnvChangeCtr.load(); }
uint64_t localEnvChanges() { return localEnvChangeCtr.load(); }

TEnv::TEnv(const TEnvPtr& parent) : uid(tenvIdCtr++), parent(parent), dbgCstRefine(false) {
}

TEnv::TEnv() : uid(tenvIdCtr++), unquals(new UnqualifierSet()), dbgCstRefine(false)  {
}

void TEnv::changed() {
  ++this->binds;
  if (this->parent) {
    ++localEnvChangeCtr;
  } else {
    ++rootEnvChangeCtr;
  }
}

void TEnv::ownTypes(MonoTypes* out) const {
  for (const auto& b : this->ptenv) {
    const QualTypePtr& qt = b.second->qualtype();
    out->push_back(qt->monoType());
    for (const auto& c : qt->constraints()) {
      out->insert(out->end(), c->arguments().begin(), c->arguments().end());
    }
  }
}
bool TEnv::debugConstraintRefine() const { return this->dbgCstRefine || (parent && parent->debugConstraintRefine()); }
void TEnv::debugConstraintRefine(bool f) { this->dbgCstRefine = f; }

bool TEnv::hasBinding(const std::string& vname) const {
  return hasImmediateBinding(vname) || (this->parent && this->parent->hasBinding(vname));
}

bool TEnv::hasImmediateBinding(const std::string& vname) const {
  return (this->ptenv.find(vname) != this->ptenv.end()) || (this->unquals && this->unquals->lookup(vname) != PolyTypePtr());
}

void TEnv::bind(const std::string& vname, const PolyTypePtr& pt) {
  if (hasImmediateBinding(vname)) {
    throw std::runtime_error("Variable already defined: " + writtenVarName(vname));
  } else {
    this->ptenv[vname] = pt;
    changed();
  }
}

void TEnv::bind(const std::string& vname, const QualTypePtr& t) {
  bind(vname, polytype(t));
}

void TEnv::bind(const std::string& vname, const MonoTypePtr& t) {
  bind(vname, polytype(t));
}

void TEnv::unbind(const std::string& vname) {
  auto b = this->ptenv.find(vname);
  if (b != this->ptenv.end()) {
    this->ptenv.erase(b);
    changed();
  }
}

PolyTypePtr TEnv::lookup(const std::string& vname) const {
  auto t = this->ptenv.find(vname);
  if (t != this->ptenv.end()) {
    return t->second;
  } else if (this->parent) {
    return this->parent->lookup(vname);
  } else {
    PolyTypePtr pt = this->unquals->lookup(vname);
    if (pt != PolyTypePtr()) {
      return pt;
    } else {
      std::ostringstream ss;
      // (by the names that the program was written with: see hiddenVarName)
      const std::string wname = writtenVarName(vname);
      ss << "Undefined variable: '" << wname << "'";

      SymSet bound;
      for (const auto& bn : boundVariables()) {
        bound.insert(writtenVarName(bn));
      }
      str::seq suggestions = str::closestMatches(wname, bound, 3);
      if (suggestions.size() == 1) {
        ss << " (did you mean '" << suggestions[0] << "'?)";
      } else if (!suggestions.empty()) {
        ss << " (did you mean one of: '" << suggestions[0] << "'";
        for (size_t i = 1; i < suggestions.size(); ++i) {
          ss << ", '" << suggestions[i] << "'";
        }
        ss << ")";
      }

      throw std::runtime_error(ss.str());
    }
  }
}

void TEnv::bind(const std::string& predName, const UnqualifierPtr& uq) {
  if (this->parent) {
    this->parent->bind(predName, uq);
  } else {
    // add this unqualifier only if it doesn't introduce conflicting variable definitions
    for (const auto& vn : uq->bindings()) {
      if (hasBinding(vn)) {
        throw std::runtime_error("Variable already defined: " + vn);
      }
    }

    this->unquals->add(predName, uq);
    changed();
  }
}

UnqualifierPtr TEnv::lookupUnqualifier(const std::string& predName) const {
  if (this->parent) {
    return this->parent->lookupUnqualifier(predName);
  } else {
    return this->unquals->findUnqualifier(predName);
  }
}

UnqualifierPtr TEnv::lookupUnqualifier(const ConstraintPtr& cst) const {
  return lookupUnqualifier(cst->name());
}

SymSet TEnv::boundVariables() const {
  SymSet r;
  if (this->unquals) {
    r = this->unquals->bindings();
  }
  for (const auto& ptb : this->ptenv) {
    r.insert(ptb.first);
  }
  if (this->parent) {
    SymSet pr = this->parent->boundVariables();
    r.insert(pr.begin(), pr.end());
  }
  return r;
}

TEnv::PolyTypeEnv TEnv::typeEnvTable(std::function<std::string const&(std::string const&)> const& reWriteFn) const {
  if (this->parent) {
    return this->parent->typeEnvTable(reWriteFn);
  } else {
    PolyTypeEnv pte       = this->ptenv;
    SymSet      overloads = this->unquals->bindings();
    for (const auto &overload : overloads) {
      pte[overload] = this->unquals->lookup(reWriteFn(overload));
    }
    return pte;
  }
}

const TEnv::Unqualifiers& TEnv::unqualifiers() const {
  if (this->parent) {
    return this->parent->unqualifiers();
  } else {
    return this->unquals->unqualifiers();
  }
}

const TEnvPtr& TEnv::parentTypeEnv() const {
  return this->parent;
}

TEnv* TEnv::root() {
  if (this->parent) {
    return this->parent->root();
  } else {
    return this;
  }
}

void TEnv::alias(const std::string& tn, const MonoTypePtr& t) {
  if (this->parent) {
    this->parent->alias(tn, t);
  } else {
    auto ta = this->typeAliases.find(tn);
    if (ta != this->typeAliases.end()) {
      if (!(*ta->second == *t)) {
        throw std::runtime_error("Can't redefine type alias " + tn + "=" + showBounded(ta->second) + " to incompatible " + showBounded(t));
      }
    } else {
      this->typeAliases[tn] = t;
    }
  }
}

MonoTypePtr TEnv::unalias(const std::string& tn) const {
  auto ta = this->typeAliases.find(tn);
  if (ta != this->typeAliases.end()) {
    return ta->second;
  } else {
    if (this->parent) {
      return this->parent->unalias(tn);
    } else {
      throw std::runtime_error("Internal error, not a type alias: " + tn);
    }
  }
}

bool TEnv::isOpaqueTypeAlias(const std::string& tn) const {
  return
    (this->typeAliases.find(tn) != this->typeAliases.end()) ||
    (this->parent && this->parent->isOpaqueTypeAlias(tn));
}

TEnvPtr fnFrame(const TEnvPtr& p, const str::seq& vs, const MonoTypes& atys) {
  TEnvPtr r(new TEnv(p));
  unsigned int n = std::min<unsigned int>(vs.size(), atys.size());
  for (unsigned int i = 0; i < n; ++i) {
    r->bind(vs[i], polytype(atys[i]));
  }
  return r;
}

TEnvPtr bindFrame(const TEnvPtr& p, const std::string& vn, const MonoTypePtr& vty) {
  TEnvPtr r(new TEnv(p));
  r->bind(vn, polytype(vty));
  return r;
}

TEnvPtr bindFrame(const TEnvPtr& p, const std::string& vn, const QualTypePtr& qty) {
  TEnvPtr r(new TEnv(p));
  r->bind(vn, polytype(qty));
  return r;
}

bool satisfied(const UnqualifierPtr& uq, const TEnvPtr& tenv, const ConstraintPtr& c, Definitions* ds) {
  switch (c->state) {
  case Constraint::Satisfied:
    return true;
  case Constraint::Unsatisfiable:
    return false;
  default:
    if (uq->satisfied(tenv, c, ds)) {
      c->state = Constraint::Satisfied;
      return true;
    } else {
      return false;
    }
  }
}

bool satisfied(const TEnvPtr& tenv, const ConstraintPtr& c, Definitions* ds) {
  return satisfied(tenv->lookupUnqualifier(c), tenv, c, ds);
}

bool satisfied(const TEnvPtr& tenv, const Constraints& cs, Definitions* ds) {
  for (const auto &c : cs) {
    if (!satisfied(tenv, c, ds)) {
      return false;
    }
  }
  return true;
}

bool satisfiable(const UnqualifierPtr& uq, const TEnvPtr& tenv, const ConstraintPtr& c, Definitions* ds) {
  switch (c->state) {
  case Constraint::Satisfied:
    return true;
  case Constraint::Unsatisfiable:
    return false;
  default:
    if (!uq->satisfiable(tenv, c, ds)) {
      c->state = Constraint::Unsatisfiable;
      return false;
    } else {
      return true;
    }
  }
}

bool satisfiable(const TEnvPtr& tenv, const ConstraintPtr& c, Definitions* ds) {
  return satisfiable(tenv->lookupUnqualifier(c), tenv, c, ds);
}

bool satisfiable(const TEnvPtr& tenv, const Constraints& cs, Definitions* ds) {
  for (const auto &c : cs) {
    if (!satisfiable(tenv, c, ds)) {
      return false;
    }
  }
  return true;
}

////////
// polytypes
////////
PolyType::PolyType(size_t vs, const QualTypePtr& qt) : vs(vs), qt(qt) {
}

PolyType::PolyType(const QualTypePtr& qt) : vs(0), qt(qt) {
}

size_t PolyType::typeVariables() const {
  return this->vs;
}

QualTypePtr PolyType::instantiate() const {
  return hobbes::instantiate(this->vs, this->qt);
}

void PolyType::show(std::ostream& out) const {
  simplifyVarNames(instantiate())->show(out);
}

bool PolyType::operator==(const PolyType& rhs) const {
  return this->vs == rhs.vs && *this->qt == *rhs.qt;
}

const QualTypePtr& PolyType::qualtype() const {
  return this->qt;
}

////////
// qualified types
////////
QualType::QualType(const Constraints& cs, const MonoTypePtr& mt) : cs(cs), mt(mt) {
}

QualType::QualType(const MonoTypePtr& mt) : mt(mt) {
}

const Constraints& QualType::constraints() const { return this->cs; }
const MonoTypePtr& QualType::monoType() const { return this->mt; }
Constraints& QualType::constraints() { return this->cs; }
void QualType::monoType(const MonoTypePtr& nt) { this->mt = nt; }

void QualType::show(std::ostream& out) const {
  if (this->cs.empty()) {
    this->mt->show(out);
  } else if (this->cs.size() == 1) {
    this->cs[0]->show(out);
    out << " => ";
    this->mt->show(out);
  } else {
    out << "(";
    this->cs[0]->show(out);
    for (size_t i = 1; i < this->cs.size(); ++i) {
      out << ", ";
      this->cs[i]->show(out);
    }
    out << ") => ";
    this->mt->show(out);
  }
}

bool QualType::operator==(const QualType& rhs) const {
  return this->cs == rhs.cs && *this->mt == *rhs.mt;
}

////////
// the 'contained' constraint for type classes
////////
Constraint::Constraint(const std::string& cat, const MonoTypes& mts) :
  cat(cat), mts(mts), state(Unresolved)
{
}

std::string        Constraint::name()      const { return this->cat; }
const MonoTypes&   Constraint::arguments() const { return this->mts; }

ConstraintPtr Constraint::instantiate(const MonoTypes& ts) const {
  return std::make_shared<Constraint>(this->name(), hobbes::instantiate(ts, this->arguments()));
}

NameSet Constraint::tvarNames() const {
  NameSet result;
  hobbes::tvarNames(this->arguments(), &result);
  return result;
}

bool Constraint::hasFreeVariables() const {
  return hobbes::hasFreeVariables(this->arguments());
}

ConstraintPtr Constraint::substitute(const MonoTypeSubst& s) const {
  return std::make_shared<Constraint>(this->name(), hobbes::substitute(s, this->arguments()));
}

void Constraint::update(MonoTypeUnifier* u) {
  this->mts = u->substitute(this->mts);
}

void Constraint::show(std::ostream& out) const {
  if (this->cat == CtorVerifier::constraintName() && this->mts.size() >= 3) {
    if (const TString* lbl = is<TString>(this->mts[1])) {
      out << "|" << lbl->value() << ":";
    } else {
      out << "|";
      this->mts[1]->show(out);
      out << ":";
    }
    this->mts[2]->show(out);
    out << "|::";
    this->mts[0]->show(out);
  } else if (this->cat == FieldVerifier::constraintName() && this->mts.size() >= 4) {
    this->mts[1]->show(out);
    if (const TString* lbl = is<TString>(this->mts[2])) {
      out << "." << lbl->value();
    } else {
      out << "/";
      this->mts[2]->show(out);
    }
    out << "::";
    this->mts[3]->show(out);
  } else {
    out << this->cat;
    for (const auto &mt : this->mts) {
      out << " ";
      mt->show(out);
    }
  }
}

bool Constraint::operator==(const Constraint& rhs) const {
  if (this->cat != rhs.cat || this->mts.size() != rhs.mts.size()) {
    return false;
  } else {
    for (size_t i = 0; i < this->mts.size(); ++i) {
      if (!(*this->mts[i] == *rhs.mts[i])) {
        return false;
      }
    }
    return true;
  }
}

////////
// monotypes
////////
using TypeVarNamesPtr = std::shared_ptr<const MonoType::TypeVarNames>;

// the set of every type without type variables (which is most types)
static const TypeVarNamesPtr& noFreeTVars() {
  static const TypeVarNamesPtr* x = new TypeVarNamesPtr(new MonoType::TypeVarNames());
  return *x;
}

MonoType::FreeTypeVarNames::FreeTypeVarNames() : ns(noFreeTVars()) { }

// Types share their sets of free variable names where they can (see
// MonoType::freeTVars), but a type whose parts each have a name the others lack
// needs a set of its own, and so does a type that binds one of its body's names.
// Those sets can still add up to far more than the bytes that describe the type:
// 'w0 -> (w1 -> (w2 -> ...))' has one more name at each level than at the level
// inside it, so no two levels can share, and the names copied are the product of
// the levels and the names where the description is their sum.
//
// So the sets built while one type description is decoded, or while one
// type-level application is reduced (which substitutes into such a type and so
// builds it again), are charged to a budget, and the type is refused when it is
// spent. The budget is a constant: one in proportion to the size of the
// description could be had for nothing, by padding it. Each name copied into a
// set is charged roughly what the copy takes (typeVarSetNameCharge and its
// length); the set of a type variable itself is not charged, as a description
// has to spell each of those out.
//
// Types made any other way (by the parser, by type inference) are not charged
// -- unless they are made inside a layout or a translation to LLVM types, which
// holds the budget for the reductions it makes (TypeReductionWork) and makes
// little else: an application whose head was reduced, as its size is asked for.
// Neither is a type without type variables, which is every type of a stored or
// sent value.
static const size_t typeVarSetNameCharge = 64;

// (counted per thread, so that what one thread reads is what it built)
static thread_local TypeVarSetStats typeVarSetsBuilt = {0, 0, 0};

TypeVarSetStats typeVarSetStats() {
  return typeVarSetsBuilt;
}

static thread_local size_t* typeVarSetBudget = nullptr;

// (the budget is held by TypeReductionWork, with the budget for the work of
// reductions: see below)

// a set of names that no part of a type has already
static TypeVarNamesPtr newFreeTVars(MonoType::TypeVarNames&& ns) {
  if (ns.empty()) {
    return noFreeTVars();
  }
  if (typeVarSetBudget != nullptr) {
    size_t c = 0;
    for (const auto& n : ns) {
      c += typeVarSetNameCharge + n.size();
    }
    if (c > *typeVarSetBudget) {
      *typeVarSetBudget = 0;
      throw std::runtime_error(
        "Type needs more than " + str::from(maxTypeVarSetBytes) + " bytes for the sets of type variable names "
        "that its nested types can't share (a type that adds or binds a type variable at each of many levels?)"
      );
    }
    *typeVarSetBudget -= c;
  }
  typeVarSetsBuilt.sets  += 1;
  typeVarSetsBuilt.names += ns.size();
  return TypeVarNamesPtr(new MonoType::TypeVarNames(std::move(ns)));
}

// does 'big' have every name of 'small'?
static bool hasAllNames(const MonoType::TypeVarNames& big, const MonoType::TypeVarNames& small) {
  if (small.size() > big.size()) {
    return false;
  }
  // a lookup per name where 'small' is much the smaller, else one pass over both
  size_t lg = 1;
  for (size_t n = big.size(); n > 1; n >>= 1) { ++lg; }
  if (small.size() * lg < big.size()) {
    for (const auto& n : small) {
      if (big.find(n) == big.end()) {
        return false;
      }
    }
    return true;
  }
  return std::includes(big.begin(), big.end(), small.begin(), small.end());
}

// the names free in any part of a type: the set of the part that has all of them
// if there is one (only a largest part can), else a new set. Finding out costs no
// more than the copies that every type used to make of its parts' sets.
namespace {
class freeTVarsIn {
public:
  freeTVarsIn& part(const MonoTypePtr& t) {
    const TypeVarNamesPtr& ns = t->freeTVars.shared();
    if (!ns->empty() && (this->sets.empty() || this->sets.back() != ns.get())) {
      if (this->largest == nullptr || ns->size() > this->largest->size()) {
        this->largest = ns;
      }
      this->sets.push_back(ns.get());
    }
    return *this;
  }

  freeTVarsIn& parts(const MonoTypes& ts) {
    for (const auto& t : ts) {
      part(t);
    }
    return *this;
  }

  MonoType::FreeTypeVarNames names() {
    if (this->largest == nullptr) {
      return MonoType::FreeTypeVarNames();
    }

    // (each distinct set is looked at once, however many parts hold it)
    std::sort(this->sets.begin(), this->sets.end());
    this->sets.erase(std::unique(this->sets.begin(), this->sets.end()), this->sets.end());

    for (const MonoType::TypeVarNames* p : this->sets) {
      if (p != this->largest.get() && !hasAllNames(*this->largest, *p)) {
        MonoType::TypeVarNames ns(*this->largest);
        for (const MonoType::TypeVarNames* q : this->sets) {
          if (q != this->largest.get()) {
            ns.insert(q->begin(), q->end());
          }
        }
        return MonoType::FreeTypeVarNames(newFreeTVars(std::move(ns)));
      }
    }
    return MonoType::FreeTypeVarNames(this->largest);
  }
private:
  // (the parts outlive this, and they hold their sets)
  std::vector<const MonoType::TypeVarNames*> sets;
  TypeVarNamesPtr                            largest;
};
}

// the names free in a type that binds one
static MonoType::FreeTypeVarNames freeTVarsWithout(const MonoTypePtr& ty, const std::string& bound) {
  if (ty->freeTVars.count(bound) == 0) {
    return ty->freeTVars;
  }
  MonoType::TypeVarNames ns(ty->freeTVars.names());
  ns.erase(bound);
  return MonoType::FreeTypeVarNames(newFreeTVars(std::move(ns)));
}

MonoType::MonoType(int cid) : cid(cid), tgenCount(0), memorySize(-1), memoryAlignment(-1), llvmTypeMemo{nullptr, nullptr} { }
int MonoType::case_id() const { return this->cid; }
MonoType::~MonoType() = default;

bool MonoType::operator==(const MonoType& rhs) const {
  return this == &rhs;
}

// a convenient shorthand to determine if we've got a fileref
bool isFileRef(const MonoTypePtr& mt) {
  if (const TApp* ap = is<TApp>(mt)) {
    if (const Prim* fn = is<Prim>(ap->fn())) {
      return fn->name() == "fileref";
    }
  }
  return false;
}

// types are shared (each distinct type is made once), so the term a type stands
// for -- what show() prints, and what substitution and the type-level reductions
// built on it walk -- can be exponentially larger than the type itself: each
// reduction of '(\x.x x) t' doubles the term and adds a node. Measures of the term
// are memoized per shared type, so that they cost what the type does, and the
// size is counted only up to a limit.
namespace {
class typeTermMeasure {
public:
  explicit typeTermMeasure(size_t sizeLimit) : sizeLimit(sizeLimit) { }

  // the number of nodes in the term, or sizeLimit if it has at least that many
  size_t size(const MonoTypePtr& t) { return measure(t.get()).size; }

  // the depth of the term, as substitution recurs into it
  unsigned int depth(const MonoTypePtr& t) { return measure(t.get()).depth; }

  unsigned int deepest(const MonoTypes& ts) {
    unsigned int d = 0;
    for (const auto& t : ts) {
      d = std::max(d, depth(t));
    }
    return d;
  }

  // how many times a type has been looked at to take these measures: what
  // measuring cost, for a caller that has to account for it. A type is measured
  // once, but it is looked up again from each type that holds it, and the types
  // that a type holds are listed to be looked up -- so what a measure costs goes
  // with the edges of the type and not with its distinct nodes: a record of
  // 10,000 ints is two distinct types, and 10,001 looks.
  size_t walked() const { return this->looked; }

  // the number of nodes in the term, counted only until there are more than
  // 'limit' of them (the answer is then limit + 1). Nothing is remembered, so
  // that it can stop: it lists the types held by at most 'limit' nodes -- and
  // counts them as it lists them, so one list more than fits -- and recurs no
  // deeper than 'limit', whatever the size of the type.
  static size_t sizeWithin(const MonoType* t, size_t limit) {
    size_t n = 1;
    countWithin(t, limit, &n);
    return std::min(n, limit + 1);
  }
private:
  struct termMeasure { size_t size; unsigned int depth; };

  size_t sizeLimit;
  size_t looked = 0;
  std::unordered_map<const MonoType*, termMeasure> memo;

  // the types a type holds, as substitution visits them
  struct childrenF : public switchType<MonoTypes> {
    MonoTypes with(const Prim*        ) const override { return {}; }
    MonoTypes with(const OpaquePtr*   ) const override { return {}; }
    MonoTypes with(const TVar*        ) const override { return {}; }
    MonoTypes with(const TGen*        ) const override { return {}; }
    MonoTypes with(const TAbs*       v) const override { return {v->body()}; }
    MonoTypes with(const TApp*       v) const override { MonoTypes r{v->fn()}; r.insert(r.end(), v->args().begin(), v->args().end()); return r; }
    MonoTypes with(const FixedArray* v) const override { return {v->type(), v->length()}; }
    MonoTypes with(const Array*      v) const override { return {v->type()}; }
    MonoTypes with(const Variant*    v) const override { MonoTypes r; for (const auto& m : v->members()) { r.push_back(m.type); } return r; }
    MonoTypes with(const Record*     v) const override { MonoTypes r; for (const auto& m : v->members()) { r.push_back(m.type); } return r; }
    MonoTypes with(const Func*       v) const override { return {v->argument(), v->result()}; }
    MonoTypes with(const Exists*     v) const override { return {v->absType()}; }
    MonoTypes with(const Recursive*  v) const override { return {v->recType()}; }
    MonoTypes with(const TString*     ) const override { return {}; }
    MonoTypes with(const TLong*       ) const override { return {}; }
    MonoTypes with(const TExpr*       ) const override { return {}; }
  };

  // ('t' has been counted, by whoever listed it)
  static void countWithin(const MonoType* t, size_t limit, size_t* n) {
    const MonoTypes cs = switchOf(*t, childrenF());
    *n += cs.size();
    for (auto c = cs.begin(); c != cs.end() && *n <= limit; ++c) {
      countWithin(c->get(), limit, n);
    }
  }

  termMeasure measure(const MonoType* t) {
    ++this->looked;
    auto m = this->memo.find(t);
    if (m != this->memo.end()) {
      return m->second;
    }
    termMeasure r{1, 1};
    for (const auto& c : switchOf(*t, childrenF())) {
      termMeasure cm = measure(c.get());
      r.size  = std::min(this->sizeLimit, r.size + cm.size);
      r.depth = std::max(r.depth, 1 + cm.depth);
    }
    this->memo[t] = r;
    return r;
  }
};

// keeps the start of what is written to a stream, and fails the stream at the rest
class textPrefixBuf : public std::streambuf {
public:
  explicit textPrefixBuf(size_t limit) : limit(limit) { }
  const std::string& str() const { return this->text; }
protected:
  std::streamsize xsputn(const char* s, std::streamsize n) override {
    const size_t k = std::min(this->limit - this->text.size(), static_cast<size_t>(n));
    this->text.append(s, k);
    return static_cast<std::streamsize>(k);
  }
  int_type overflow(int_type c) override {
    if (traits_type::eq_int_type(c, traits_type::eof())) {
      return traits_type::not_eof(c);
    }
    if (this->text.size() >= this->limit) {
      return traits_type::eof();
    }
    this->text.push_back(traits_type::to_char_type(c));
    return c;
  }
private:
  size_t      limit;
  std::string text;
};
}

size_t typeTermSize(const MonoTypePtr& ty, size_t limit) {
  return typeTermMeasure(limit).size(ty);
}

// a type to show in an error message, unless its term is too large to print.
//
// The errors about the size and the layout of a type are raised for what a
// type-level application reduced to as well as for what was described, and
// types are shared: 16 applications that each double a record make 17 records
// that print at 65,536 leaves. So no such error can show a type unconditionally,
// and a term of more than maxShownTypeSize nodes is described rather than shown.
//
// A term of few nodes can still be long as text, where a type with a long name
// is repeated in it (one 2,000,000-character field name, in 400 fields of a
// record that an application made, is about 800 nodes), so only the first
// maxShownTypeText characters are shown of a longer text, and "..." after them.
// That is 64 characters for every node of the largest term shown; ordinary
// types print at about a tenth of that.
static const size_t maxShownTypeSize = 1000;
static const size_t maxShownTypeText = 64 * 1024;

template <typename ShowF>
  static std::string showBoundedText(size_t termSize, const ShowF& showF) {
    if (termSize > maxShownTypeSize) {
      return "a type whose term has more than " + str::from(maxShownTypeSize) + " nodes";
    }
    textPrefixBuf text(maxShownTypeText);
    std::ostream  out(&text);
    showF(out);
    if (out.good()) {
      return text.str();
    }

    // the text is cut at a byte, which may be inside a character of a name in
    // UTF-8 (a lead byte says how many bytes follow it): leave out the part of
    // a character that the cut left behind
    std::string r = text.str();
    for (size_t k = 1; k <= 4 && k <= r.size(); ++k) {
      const auto c = static_cast<unsigned char>(r[r.size() - k]);
      if ((c & 0xC0) != 0x80) {
        const size_t len = c >= 0xF0 ? 4 : c >= 0xE0 ? 3 : c >= 0xC0 ? 2 : 1;
        if (len > k) {
          r.resize(r.size() - k);
        }
        break;
      }
    }
    return r + "...";
  }

// the size of the term that the members of a record or variant make (up to one
// past the largest that is shown)
template <typename Members>
  static size_t termSize(const Members& ms) {
    typeTermMeasure term(maxShownTypeSize + 1);
    size_t n = 1;
    for (const auto& m : ms) {
      n = std::min(maxShownTypeSize + 1, n + term.size(m.type));
    }
    return n;
  }

std::string showBounded(const MonoType* ty) {
  // (the size is counted only as far as it matters: this is how the refusals
  // of the bounds on types say what was refused, and what is refused can be a
  // type that it took the whole of a budget to walk once)
  return showBoundedText(
    typeTermMeasure::sizeWithin(ty, maxShownTypeSize),
    [ty](std::ostream& out) { simplifyVarNames(*ty)->show(out); }
  );
}

std::string showBounded(const MonoTypePtr& ty) {
  return showBounded(ty.get());
}

std::string showBounded(const ConstraintPtr& c) {
  typeTermMeasure term(maxShownTypeSize + 1);
  size_t n = 1;
  for (const auto& ty : c->arguments()) {
    n = std::min(maxShownTypeSize + 1, n + term.size(ty));
  }
  if (n > maxShownTypeSize) {
    // (the constraint's name is still worth saying)
    return c->name() + " over types whose terms have more than " + str::from(maxShownTypeSize) + " nodes";
  }
  return showBoundedText(n, [&c](std::ostream& out) { simplifyVarNames(c)->show(out); });
}

// laying out a type recurs into the types it holds inline, and those are reduced
// (repType) only as they are reached. Each reduction is bounded, but a type-level
// application can reduce to a type that holds the application again -- the
// type-level reading of '(\x.[x x]) (\x.[x x])' is an array of itself -- so its
// layout unfolds without end, one bounded reduction per level, until the stack
// runs out. Type descriptions are read from files and from network peers, so the
// depth of a layout is bounded and such a type rejected.
//
// A type built bottom-up has its components laid out (and memoized) before it is
// itself laid out, so ordinary layouts nest only a few levels deep at a time (no
// more than 4 across the test suite); the bound is far above that, and low enough
// that each level's frames -- a reduction, and the construction of the record it
// substitutes into -- fit a 1MB stack even under ASan.
static const unsigned int maxLayoutNesting = 200;

static thread_local unsigned int layoutNestingDepth = 0;

namespace {
// levels of nesting counted against a thread-local depth, refused past a bound
class nestingGuard {
public:
  nestingGuard(unsigned int* depth, unsigned int maxDepth, const char* what, const MonoType* ty, unsigned int levels = 1) : depth(depth), levels(levels) {
    if (levels > maxDepth || *depth > maxDepth - levels) {
      throw std::runtime_error(
        std::string(what) + " nests more than " + str::from(maxDepth) + " levels deep "
        "(a type-level application that unfolds without end?): " + showBounded(ty)
      );
    }
    *depth += levels;
  }
  // (not below zero: abandonThreadWork may have put the depth back since)
  ~nestingGuard() { *depth = *depth > levels ? *depth - levels : 0; }

  nestingGuard(const nestingGuard&) = delete;
  nestingGuard& operator=(const nestingGuard&) = delete;
private:
  unsigned int* depth;
  unsigned int  levels;
};

class layoutNesting : public nestingGuard {
public:
  explicit layoutNesting(const MonoTypePtr& ty) : nestingGuard(&layoutNestingDepth, maxLayoutNesting, "Type layout", ty.get()) { }
};
}

// memory alignment for monotypes -- this may need to be looked at more closely and factored out of this module
static unsigned int computeAlignment(const MonoTypePtr& pty) {
  layoutNesting nesting(pty);

  MonoTypePtr ty = repType(pty);

  if (is<Prim>(ty) != nullptr) {
    if (isUnit(ty)) {
      return 1;
    } else {
      return sizeOf(ty);
    }
  } else if (const Variant* vf = is<Variant>(ty)) {
    if (vf->payloadOffset() == sizeof(int)) {
      return sizeof(int);
    } else {
      return sizeof(void*);
    }
  } else if (const FixedArray* farr = is<FixedArray>(ty)) {
    return alignment(farr->type());
  } else if ((is<OpaquePtr>(ty) != nullptr) || (is<Array>(ty) != nullptr) || (is<Func>(ty) != nullptr)) {
    return sizeof(void*);
  } else if (const Record* rty = is<Record>(ty)) {
    size_t a = 1;
    for (const auto& f : rty->members()) {
      a = std::max<unsigned int>(a, alignment(f.type));
    }
    return a;
  } else if (is<Recursive>(ty) != nullptr) {
    return sizeof(void*);
  } else if (isFileRef(ty)) {
    return sizeof(uint64_t);
  } else {
    return 1;
  }
}

// memoized on the type, as sizeOf() and unaliasType() are: a type's alignment
// is a function of that type alone, and record layout asks for it once per
// member at every level of a nested type. Without the memo a shared subterm is
// measured once per path that reaches it, so the cost of laying out a decoded
// description grows with its paths rather than its size.
unsigned int alignment(const MonoTypePtr& pty) {
  if (pty->memoryAlignment == static_cast<unsigned int>(-1)) {
    // (one budget for the reductions of the whole layout: see maxReductionWork)
    TypeReductionWork work;
    pty->memoryAlignment = computeAlignment(pty);
  }
  return pty->memoryAlignment;
}

////////////
// manage allocation of mono types so that type pointers are uniquely determined by constructor arguments
////////////
using PrimMem = unique_refc_map<const Prim, std::string, MonoTypePtr>;
using OpaquePtrMem = unique_refc_map<const OpaquePtr, std::string, unsigned int, bool>;
using TVarMem = unique_refc_map<const TVar, std::string>;
using TGenMem = unique_refc_map<const TGen, int>;
using TAbsMem = unique_refc_map<const TAbs, str::seq, MonoTypePtr>;
using TAppMem = unique_refc_map<const TApp, MonoTypePtr, MonoTypes>;
using FixedArrayMem = unique_refc_map<const FixedArray, MonoTypePtr, MonoTypePtr>;
using ArrayMem = unique_refc_map<const Array, MonoTypePtr>;
using VariantMem = unique_refc_map<const Variant, Variant::Members>;
using RecordMem = unique_refc_map<const Record, Record::Members>;
using FuncMem = unique_refc_map<const Func, MonoTypePtr, MonoTypePtr>;
using ExistsMem = unique_refc_map<const Exists, std::string, MonoTypePtr>;
using RecursiveMem = unique_refc_map<const Recursive, std::string, MonoTypePtr>;

using TStringMem = unique_refc_map<const TString, std::string>;
using TLongMem = unique_refc_map<const TLong, long>;
using TExprMem = unique_refc_map<const TExpr, std::string>;

using MTypeCtorMaps = unique_refc_maps<PrimMem, OpaquePtrMem, TVarMem, TGenMem, TAbsMem, TAppMem, FixedArrayMem, ArrayMem, VariantMem, RecordMem, FuncMem, ExistsMem, RecursiveMem, TStringMem, TLongMem, TExprMem>;

MTypeCtorMaps* tctorMaps() {
  static MTypeCtorMaps* x = nullptr;
  if (x == nullptr) {
    x = new MTypeCtorMaps();
  }
  return x;
}

// an entry the memo alone holds is garbage only if no thread is reading
// through a plain pointer or reference into it, and type inference does that
// routinely (is<Func>(t->instantiate()->monoType()) and then the parameters
// of what it points to, say). Those readers all run under the compiler lock,
// so take it here too: a compaction from another thread (a net REPL request
// finishing, some other compiler going away) then waits for a compile in
// progress to finish rather than freeing types out from under it. The maps'
// own locks cannot do this; the reader holds none of them between lookups.
void compactMTypeMemory() {
  hlock _;
  tctorMaps()->compact();
}

template <typename Class, typename T, typename ... Args>
  MonoTypePtr MonoType::makeType(const Args&... args) {
    return
      std::const_pointer_cast<MonoType>(std::static_pointer_cast<const MonoType>(
        tctorMaps()->at<Class>().get(
          [](const Args&... nargs) { return new T(nargs...); },
          args...
        )
      ));
  }

////////
// primitive monotypes
////////
MonoTypePtr Prim::make(const std::string& nm, const MonoTypePtr& t) {
  return makeType<PrimMem, Prim>(nm, t);
}

Prim::Prim(const std::string& nm, const MonoTypePtr& t) : nm(nm), t(t) {
  if (t) {
    this->freeTVars = t->freeTVars; // (shared, as below)
    this->tgenCount = t->tgenCount;
  }
}

void Prim::show(std::ostream& out) const { out << (this->nm == "unit" ? "()" : this->nm); }
const std::string& Prim::name() const { return this->nm; }
const MonoTypePtr& Prim::representation() const { return this->t; }

MonoTypePtr OpaquePtr::make(const std::string& nm, unsigned int sz, bool scontig) {
  return makeType<OpaquePtrMem, OpaquePtr>(nm, scontig ? sz : 0, scontig);
}

OpaquePtr::OpaquePtr(const std::string& nm, unsigned int sz, bool scontig) : nm(nm), sz(sz), scontig(scontig) {
}

const std::string& OpaquePtr::name() const { return this->nm; }
unsigned int OpaquePtr::size() const { return this->sz; }
bool OpaquePtr::storedContiguously() const { return this->scontig; }
void OpaquePtr::show(std::ostream& out) const { out << "<" << str::replace<char>(this->nm, "::", ".") << ">"; }

MonoTypePtr normIfOpaquePtr(const MonoTypePtr& ty) {
  if (const OpaquePtr* op = is<OpaquePtr>(ty)) {
    return OpaquePtr::make(op->name(), op->size(), false);
  } else {
    return ty;
  }
}

MonoTypePtr TVar::make(const std::string& nm) {
  return makeType<TVarMem, TVar>(nm);
}

TVar::TVar(const std::string& nm) : nm(nm) {
  this->freeTVars = FreeTypeVarNames(TypeVarNamesPtr(new TypeVarNames({nm})));
}

const std::string& TVar::name() const { return this->nm; }
void TVar::show(std::ostream& out) const { out << this->nm; }

MonoTypePtr TGen::make(int x) {
  // a TGen is an index into the type variables quantified by the enclosing
  // polytype, so it is always non-negative, and the constructor derives a
  // count of 'x + 1' from it -- that increment overflows at INT_MAX. Reject
  // both out-of-domain cases here rather than in the decoder alone, since
  // every path that can carry an attacker-supplied index (the binary type
  // decoder in particular) funnels through this constructor.
  if (x < 0 || x == std::numeric_limits<int>::max()) {
    throw std::runtime_error("Invalid type variable index: " + str::from(x));
  }
  return makeType<TGenMem, TGen>(x);
}

TGen::TGen(int x) : x(x) {
  this->tgenCount = x + 1;
}
int TGen::id() const { return this->x; }
void TGen::show(std::ostream& out) const { out << "#" << this->x; }

// a type-level abstraction
MonoTypePtr TAbs::make(const str::seq& targns, const MonoTypePtr& b) {
  return makeType<TAbsMem, TAbs>(targns, b);
}

TAbs::TAbs(const str::seq& targns, const MonoTypePtr& b) : targns(targns), b(b) {
}

// The body is printed in place, as every other type prints its parts. It used to
// be printed with hobbes::show() into a string of its own and copied from there,
// so n nested abstractions copied the body's text n times, and each such show
// renamed the body's free variables but not the argument names in front of it:
// '\x.[x]' printed as '\x.[a]'.
void TAbs::show(std::ostream& out) const {
  out << "\\" << (this->targns.empty() ? "()" : str::cdelim(this->targns, " ")) << ".";
  this->b->show(out);
}

const str::seq&    TAbs::args() const { return this->targns; }
const MonoTypePtr& TAbs::body() const { return this->b; }

// TODO: come up with a nicer way to generically print types in constructor form
bool showFileRef(const MonoTypePtr& f, const MonoTypes& targs, std::ostream& out) {
  if (const Prim* fn = is<Prim>(f)) {
    // a decoded type description can apply "fileref" to any number of
    // arguments, not just the one or two this spelling has slots for
    if (fn->name() == "fileref" && (targs.size() == 1 || targs.size() == 2)) {
      targs[0]->show(out);
      out << "@";
      if (targs.size() == 1) {
        out << "?";
      } else {
        targs[1]->show(out);
      }
      return true;
    }
  }
  return false;
}

MonoTypePtr TApp::make(const MonoTypePtr& f, const MonoTypes& targs) {
  return makeType<TAppMem, TApp>(f, targs);
}

TApp::TApp(const MonoTypePtr& f, const MonoTypes& targs) : f(f), targs(targs) {
  this->freeTVars = freeTVarsIn().part(f).parts(targs).names();
  this->tgenCount = std::max<int>(f->tgenCount, tgenSize(targs));
}

void TApp::show(std::ostream& out) const {
  if (showFileRef(this->f, this->targs, out)) return;

  out << "(";
  this->f->show(out);
  if (!this->targs.empty()) {
    for (const auto &targ : this->targs) {
      out << " ";
      targ->show(out);
    }
  }
  out << ")";
}
const MonoTypePtr& TApp::fn() const { return this->f; }
const MonoTypes&   TApp::args() const { return this->targs; }

MonoTypePtr FixedArray::make(const MonoTypePtr& ty, const MonoTypePtr& len) {
  return makeType<FixedArrayMem, FixedArray>(ty, len);
}

FixedArray::FixedArray(const MonoTypePtr& ty, const MonoTypePtr& len) : ty(normIfOpaquePtr(ty)), len(len) {
  this->freeTVars = freeTVarsIn().part(ty).part(len).names();
  this->tgenCount = std::max<int>(ty->tgenCount, len->tgenCount);
}

void FixedArray::show(std::ostream& out) const { out << "[:"; this->ty->show(out); out << "|"; this->len->show(out); out << ":]"; }
const MonoTypePtr& FixedArray::type() const { return this->ty; }
const MonoTypePtr& FixedArray::length() const { return this->len; }

long FixedArray::requireLength() const {
  if (const TLong* sz = is<TLong>(this->len)) {
    return sz->value();
  } else {
    throw std::runtime_error("Cannot determine length of array from non-fixed length: " + showBounded(this->len));
  }
}

MonoTypePtr Array::make(const MonoTypePtr& t) {
  return makeType<ArrayMem, Array>(t);
}

Array::Array(const MonoTypePtr& ty) : ty(normIfOpaquePtr(ty)) {
  this->freeTVars = ty->freeTVars;
  this->tgenCount = ty->tgenCount;
}

void Array::show(std::ostream& out) const { out << "["; this->ty->show(out); out << "]"; }
const MonoTypePtr& Array::type() const { return this->ty; }

// variant types
MonoTypePtr Variant::make(const Members& ms) {
  return makeType<VariantMem, Variant>(ms);
}

static void resetCtorIDs(Variant::Members* ms) {
  size_t id = 0;
  for (auto &m : *ms) {
    m.id = id++;
  }
}

inline bool isHiddenCtorName(const std::string& n) {
  return n.substr(0,2) == ".p";
}
inline bool isHiddenCtor(const Variant::Member& m) {
  return isHiddenCtorName(m.selector);
}

int findHiddenMember(const std::string& lbl, const Variant::Members& ms) {
  const auto it = std::find_if(
      ms.crbegin(), ms.crend(),
      [hlbl = ".p" + lbl](const auto &m) { return m.selector == hlbl; });
  return std::distance(it, ms.crend()) - 1;
}

Variant::Members consMember(const std::string& lbl, const MonoTypePtr& hty, const Variant::Members& tty) {
  // try to find a place to insert this type, otherwise insert it at the head
  const int slot = findHiddenMember(lbl, tty);

  Variant::Members r;
  if (slot < 0) {
    r.push_back(Variant::Member(lbl, hty, 0));
    r.insert(r.end(), tty.begin(), tty.end());
    resetCtorIDs(&r);
  } else {
    r = tty;
    r[slot] = Variant::Member(lbl, hty, r[slot].id);
  }
  return r;
}

static void normalizeSumFields(Variant::Members* ms) {
  size_t i = 0;
  for (auto& m : *ms) {
    if (!isHiddenCtor(m)) {
      m.selector = ".f" + str::from(i++);
    }
  }
}

MonoTypePtr Variant::make(const MonoTypePtr& hty, const Members& tty) {
  Members ms = consMember(".f0", hty, tty);
  normalizeSumFields(&ms);
  return make(ms);
}

MonoTypePtr Variant::make(const std::string& lbl, const MonoTypePtr& hty, const Members& tty) {
  Members ms = consMember(lbl, hty, tty);
  return make(ms);
}

Variant::Member::Member(const std::string& selector, const MonoTypePtr& type, unsigned int id) : selector(selector), type(type), id(id) { }
Variant::Member::Member() :   id(0) { }
bool Variant::Member::operator==(const Variant::Member& rhs) const { return this->selector == rhs.selector && *this->type == *rhs.type && this->id == rhs.id; }

bool Variant::Member::operator<(const Variant::Member& rhs) const {
  if (this->selector < rhs.selector) {
    return true;
  } else if (rhs.selector < this->selector) {
    return false;
  } else if (this->type < rhs.type) {
    return true;
  } else if (rhs.type < this->type) {
    return false;
  } else if (this->id < rhs.id) {
    return true;
  } else {
    return false;
  }
}

size_t nextVisibleMember(size_t i, const Variant::Members& ms) {
  while (i < ms.size() && isHiddenCtor(ms[i])) {
    ++i;
  }
  return i;
}

void showFullVarPayloadSuffix(const MonoTypePtr& t, std::ostream& out) {
  if (const Prim* p = is<Prim>(t)) {
    if (p->name() == "unit") {
      return;
    }
  }
  out << ":";
  t->show(out);
}

void showFull(const Variant::Members& ms, std::ostream& out) {
  out << "|";
  size_t i = nextVisibleMember(0, ms);
  if (i < ms.size()) {
    const bool discrete = [s = std::next(ms.cbegin(), i), e = ms.cend()] {
      // not start from zero or not continous
      return s->id != 0 ||
             std::adjacent_find(s, e, [](const auto &a, const auto &b) {
               return !((a.id < b.id) && (a.id + 1 == b.id));
             }) != e;
    }();
    const auto showPayload = [&out, discrete](const Variant::Member &m) {
      out << m.selector;
      if (discrete) {
        out << '(' << m.id << ')';
      }
      showFullVarPayloadSuffix(m.type, out);
    };

    showPayload(ms[i]);
    for (size_t j = i + 1; j < ms.size(); ++j) {
      out << ", ";
      showPayload(ms[j]);
    }
  }
  out << "|";
}

void showSum(const Variant::Members& ms, std::ostream& out) {
  out << "(";
  size_t i = nextVisibleMember(0, ms);
  if (i < ms.size()) {
    ms[i].type->show(out);
    for (size_t j = i + 1; j < ms.size(); ++j) {
      out << " + ";
      ms[j].type->show(out);
    }
  }
  out << ")";
}

bool looksLikeSum(const Variant::Members& ms) {
  for (const auto &m : ms) {
    if (m.selector.size() > 1 && m.selector[0] == '.' && m.selector[1] == 'f') {
      return true;
    }
  }
  return false;
}

bool Variant::isSum() const {
  return looksLikeSum(this->ms);
}

Variant::Variant(const Members& ms) : payloadSizeM(-1), ms(ms) {
  std::set<std::string> cnames;

  // (the members' type variables are gathered once, as in Record::Record)
  freeTVarsIn ftvs;
  for (const Member& m : ms) {
    ftvs.part(m.type);
    this->tgenCount = std::max<int>(this->tgenCount, m.type->tgenCount);
    
    if (!isHiddenCtorName(m.selector) && !cnames.insert(m.selector).second) {
      throw std::runtime_error(
        "Can't construct variant with duplicate constructor name '" + m.selector + "': " +
        showBoundedText(termSize(ms), [&ms](std::ostream& out) { showFull(ms, out); })
      );
    }
  }
  this->freeTVars = ftvs.names();
}

void Variant::show(std::ostream& out) const {
  if (looksLikeSum(this->ms)) {
    showSum(this->ms, out);
  } else {
    showFull(this->ms, out);
  }
}

const Variant::Members& Variant::members() const {
  return this->ms;
}

const MonoTypePtr& Variant::payload(const std::string& selector) const {
  if (const Member* m = mmember(selector)) {
    return m->type;
  } else {
    throw std::runtime_error("No selector named '" + selector + "' in the variant '" + showBounded(this) + "'.");
  }
}

unsigned int Variant::index(const std::string& selector) const {
  int i = 0;
  for (auto m = this->ms.begin(); m != this->ms.end(); ++m, ++i) {
    if (m->selector == selector) {
      return i;
    }
  }
  throw std::runtime_error("No selector named '" + selector + "' in the variant '" + showBounded(this) + "'.");
}
unsigned int Variant::id(const std::string& selector) const {
  for (const auto &m : this->ms) {
    if (m.selector == selector) {
      return m.id;
    }
  }
  throw std::runtime_error("No selector named '" + selector + "' in the variant '" + showBounded(this) + "'.");
}

const Variant::Member* Variant::mmember(const std::string& selector) const {
  for (const auto &m : this->ms) {
    if (m.selector == selector) {
      return &m;
    }
  }
  return nullptr;
}

Variant::Members tailMembers(const Variant::Members& ms) {
  // copy the remaining fields
  Variant::Members tms = ms;
  unsigned int h = nextVisibleMember(0, tms);
  if (h >= tms.size()) {
    throw std::runtime_error("Variant has no tail members");
  }
  tms[h].selector = ".p" + tms[h].selector;
  return tms;
}

Variant::Member Variant::headMember() const {
  unsigned int h = nextVisibleMember(0, this->ms);
  if (h >= this->ms.size()) {
    throw std::runtime_error("Variant has no head member");
  }

  Variant::Member m = this->ms[h];
  m.type = normIfOpaquePtr(m.type);
  return m;
}

MonoTypePtr Variant::tailType() const {
  // bottom out at the void type (ie: X = X+0)
  Members tms = tailMembers(this->ms);
  if (nextVisibleMember(0, tms) >= tms.size()) {
    return Prim::make("void");
  } else {
    return Variant::make(tms);
  }
}

// possibly too simplistic to account for alignment rules
// we should try to unify this logic with record alignment-determination logic
unsigned int Variant::payloadOffset() const {
  TypeReductionWork work; // (the constructors are laid out on one budget)
  unsigned int o = sizeof(int);
  for (const auto& m : this->ms) {
    o = std::max<unsigned int>(o, align<unsigned int>(sizeof(int), alignment(m.type)));
  }
  return o;
}

unsigned int Variant::payloadSize() const {
  if (this->payloadSizeM == static_cast<unsigned int>(-1)) {
    TypeReductionWork work; // (the constructors are laid out on one budget)

    // the memo is written once, with the finished maximum: sizing a member can
    // throw (and variants are interned, so this one outlives the failure), and
    // a running maximum kept in the memo would then be taken for the answer
    unsigned int sz = 0;
    for (const auto& m : this->ms) {
      sz = std::max(sz, sizeOf(m.type));
    }
    this->payloadSizeM = sz;
  }
  return this->payloadSizeM;
}

unsigned int Variant::size() const {
  TypeReductionWork work; // (the constructors are laid out on one budget)

  // align to strictest field
  unsigned int malign = sizeof(int);
  for (const auto& m : this->ms) {
    malign = std::max<unsigned int>(malign, alignment(m.type));
  }

  // The payload size can use the full unsigned-int range, but the variant also
  // stores a tag before it. Compute the complete aligned size in a wider type
  // so a hostile type description cannot wrap that addition into a small
  // allocation while retaining its original payload layout.
  const unsigned long sz =
    align<unsigned long>(
      static_cast<unsigned long>(payloadOffset()) + static_cast<unsigned long>(payloadSize()),
      static_cast<unsigned long>(malign));
  if (sz > std::numeric_limits<unsigned int>::max()) {
    throw
      std::runtime_error(
        "Variant size is out of range (" + str::from(sz) + " is greater than " +
        str::from(std::numeric_limits<unsigned int>::max()) + "): " +
        showBounded(this)
      );
  }
  return static_cast<unsigned int>(sz);
}

// record types
Record::Member::Member(const std::string& field, const MonoTypePtr& type, int offset) : field(field), type(type), offset(offset) { }
Record::Member::Member() :   offset(0) { }
bool Record::Member::operator==(const Record::Member& rhs) const { return this->field == rhs.field && *this->type == *rhs.type && this->offset == rhs.offset; }

bool Record::Member::operator<(const Record::Member& rhs) const {
  if (this->field < rhs.field) {
    return true;
  } else if (rhs.field < this->field) {
    return false;
  } else if (this->type < rhs.type) {
    return true;
  } else if (rhs.type < this->type) {
    return false;
  } else if (this->offset < rhs.offset) {
    return true;
  } else {
    return false;
  }
}

inline Record::Member addoffset(const Record::Member& m, int o) {
  return Record::Member(m.field, m.type, o);
}

inline bool isHiddenFieldName(const std::string& fn) {
  return fn.substr(0,2) == ".p";
}

MonoTypePtr Record::make(const Members& ms) {
  // The members are laid out on one budget. The record itself is made outside
  // of it: the budget bounds the sets of type variable names that reductions
  // build, and a record of type variables made while types are inferred (a
  // wide tuple pattern) builds a set of its own that is no reduction's.
  Members lms;
  {
    TypeReductionWork work;
    lms = Record::withResolvedMemoryLayout(ms);
  }
  return makeType<RecordMem, Record>(lms);
}

Record::Record(const Record::Members& tms) : ms(tms), maxFieldAlignmentM(-1) {
  std::set<std::string> fnames;
  freeTVarsIn ftvs;

  for (const Member& m : ms) {
    if (!isHiddenFieldName(m.field) && !fnames.insert(m.field).second) {
      throw std::runtime_error("Can't construct record with duplicate field name '" + m.field + "': " + showRecord(tms));
    }

    // gathered once, below: a union into a fresh set per member copies
    // everything gathered so far, so a record of n members with a type variable
    // each (a tuple pattern of n variables) took time quadratic in n --
    // OSS-Fuzz 585817239, a 126,800-wide tuple pattern, ran for minutes
    ftvs.part(m.type);
    this->tgenCount = std::max<int>(this->tgenCount, m.type->tgenCount);
  }
  this->freeTVars = ftvs.names();

  if (isMonoSingular(this)) {
    this->ams = withExplicitPadding(this->ms);
  }
}

unsigned int nextVisibleMember(unsigned int i, const Record::Members& ms) {
  while (i < ms.size() && isHiddenFieldName(ms[i].field)) {
    ++i;
  }
  return i;
}

int findHiddenMember(const std::string& lbl, const Record::Members& ms) {
  const auto it = std::find_if(
      ms.crbegin(), ms.crend(),
      [hlbl = ".p" + lbl](const auto &m) { return m.field == hlbl; });
  return std::distance(it, ms.crend()) - 1;
}

static void resetFieldOffsets(Record::Members* ms) {
  for (auto &m : *ms) {
    m.offset = -1;
  }
}

Record::Members consMember(const std::string& lbl, const MonoTypePtr& hty, const Record::Members& tty) {
  // try to find a place to insert this type, otherwise insert it at the head
  const int slot = findHiddenMember(lbl, tty);

  Record::Members r;
  if (slot < 0) {
    r.push_back(Record::Member(lbl, hty));
    r.insert(r.end(), tty.begin(), tty.end());
  } else {
    r = tty;
    r[slot].field = lbl;
    r[slot].type  = hty;
  }
  resetFieldOffsets(&r);
  return r;
}

static void normalizeTupleFields(Record::Members* ms) {
  size_t i = 0;
  for (auto &m : *ms) {
    if (m.field.substr(0, 2) != ".p") {
      m.field = ".f" + str::from(i++);
    }
  }
}

MonoTypePtr Record::make(const MonoTypePtr& hty, const Members& tty) {
  Members ms = consMember(".f0", hty, tty);
  normalizeTupleFields(&ms);
  return make(ms);
}

MonoTypePtr Record::make(const std::string& lbl, const MonoTypePtr& hty, const Members& tty) {
  Members ms = consMember(lbl, hty, tty);
  return make(ms);
}

Record::Members tailMembers(bool tup, const Record::Members& ms) {
  // copy the remaining fields, take care to shift tuple field names if necessary
  Record::Members tms = ms;
  unsigned int h = nextVisibleMember(0, tms);
  if (h >= tms.size()) {
    throw std::runtime_error("Record has no tail members");
  }
  tms[h].field = ".p" + tms[h].field;

  if (tup) {
    int i = 0;
    for (unsigned int k = h + 1; k < tms.size(); ++k) {
      tms[k].field = ".f" + str::from(i++);
    }
  }
  return tms;
}

Record::Member Record::headMember() const {
  unsigned int h = nextVisibleMember(0, this->ms);
  if (h >= this->ms.size()) {
    throw std::runtime_error("Record has no head member");
  }

  Record::Member m = this->ms[h];
  m.type = normIfOpaquePtr(m.type);
  return m;
}

MonoTypePtr Record::tailType() const {
  // bottom out at the unit type (ie: X = X*1)
  Members tms = tailMembers(isTuple(), this->ms);
  if (nextVisibleMember(0, tms) >= tms.size()) {
    return prim<void>();
  } else {
    return Record::make(tms);
  }
}

// a type description can be read from a file or handed over by an untrusted
// peer, naming member sizes that no value in memory could have. A member offset
// is held in an 'int' (with -1 reserved for 'not yet determined'), so a layout
// running past INT_MAX has no representation here: determine it in a 'long' and
// reject it at that bound, rather than wrapping around into a nonsensical one.
static const long maxRecordOffset = static_cast<long>(std::numeric_limits<int>::max());

static bool representableOffset(long o) { return o >= 0 && o <= maxRecordOffset; }

Record::Members Record::withResolvedMemoryLayout(const Members& ms) {
  Members r;

  // infer offsets and/or insert padding as necessary
  long o = 0;
  for (auto m = ms.begin(); m != ms.end(); ++m) {
    if (!isMonoSingular(m->type)) {
      return ms;
    }

    o = align<long>(o, static_cast<long>(alignment(m->type)));
    if (!representableOffset(o)) {
      throw
        std::runtime_error(
          "Member offset is out of range at field '" + m->field + "' "
          "(" + str::from(o) + " is not within [0, " + str::from(maxRecordOffset) + "]) in record: " +
          showRecord(ms)
        );
    }

    // determine the 'in-memory' layout of this structure
    //   (must be consistent with GCC so that we can interoperate)
    if (m->offset == -1) {
      r.push_back(addoffset(*m, static_cast<int>(o)));
    } else if (m->offset > o) {
      throw
        std::runtime_error(
          "Actual/calculated member offset mismatch "
          "at field '" + m->field + "':" + str::from(sizeOf(m->type)) +
          " (" + str::from(m->offset) + " > " + str::from(o) + ") in record: " +
          showRecord(ms)
        );
    } else if (m->offset == o) {
      r.push_back(*m);
    } else {
      throw std::runtime_error(
        "Invalid record structure defined with misaligned offsets found at field "
        "'" + m->field + "':" + str::from(sizeOf(m->type)) +
        " (" + str::from(m->offset) + " < " + str::from(o) + ") in record: " +
        showRecord(ms)
      );
    }

    o += sizeOf(m->type);
    if (!representableOffset(o)) {
      throw
        std::runtime_error(
          "Record extends past the end of the memory layout at field '" + m->field + "' "
          "(" + str::from(o) + " is not within [0, " + str::from(maxRecordOffset) + "]) in record: " +
          showRecord(ms)
        );
    }
  }

  return r;
}

unsigned int maxFieldAlignmentF(const Record::Members& ms) {
  unsigned int result = 1;
  for (const auto& m : ms) {
    result = std::max<unsigned int>(result, alignment(m.type));
  }
  return result;
}

unsigned int Record::maxFieldAlignment() const {
  if (this->maxFieldAlignmentM == static_cast<unsigned int>(-1)) {
    TypeReductionWork work; // (the members are laid out on one budget)
    this->maxFieldAlignmentM = maxFieldAlignmentF(this->ms);
  }
  return this->maxFieldAlignmentM;
}

unsigned int Record::size() const {
  // a record with no members is equivalent to unit
  if (this->ms.empty()) {
    return 0;
  }

  // A record whose offsets have not been determined has no layout, and so no
  // size: withResolvedMemoryLayout leaves them undetermined where a member's
  // type has a type variable in it (unless the record was made with its
  // offsets given, as a decoded one can be: that one is sized by them, as it
  // was). Worked out from undetermined offsets it had a size all the same, of
  // 0 for '(a * bool)' and for '(a * ())', which made those records unit while
  // types were inferred, as the first can never become.
  //
  // (asked on every "not unit yet" while types are inferred, so the message
  // does not show the record: that walks every member)
  for (const auto& m : this->ms) {
    if (m.offset < 0) {
      throw type_has_no_size("Can't determine size of a record before its layout is known (a member's type is not known yet)");
    }
  }

  TypeReductionWork work; // (the members are laid out on one budget)

  // align to strictest field
  unsigned int malign = maxFieldAlignment();

  // align from last non-unit member offset
  for (auto m = this->ms.rbegin(); m != this->ms.rend(); ++m) {
    size_t fsz = sizeOf(m->type);

    if (fsz > 0) {
      const long sz =
        align<long>(static_cast<long>(m->offset) + static_cast<long>(fsz), static_cast<long>(malign));
      if (!representableOffset(sz)) {
        throw
          std::runtime_error(
            "Record size is out of range "
            "(" + str::from(sz) + " is not within [0, " + str::from(maxRecordOffset) + "]) in record: " +
            showRecord(this->ms)
          );
      }
      return static_cast<unsigned int>(sz);
    }
  }

  // if we got here, we must be all unit
  return 0;
}

Record::Members Record::withExplicitPadding(const Members& ms, const std::string& pfx) {
  Members r;
  long    o = 0; // the active determined offset in memory
  int     p = 0; // unique names for pad fields

  // as in withResolvedMemoryLayout, the offset is tracked in a 'long': an
  // offset and a size taken from a decoded type description are added and
  // differenced here, and neither the sum nor the gap need fit in an 'int'
  for (const auto &m : ms) {
    if (m.offset > o) {
      r.push_back(Member(pfx + str::from(p++), arrayty(prim<char>(), static_cast<size_t>(m.offset - o))));
    }
    size_t msz = sizeOf(m.type);
    o = static_cast<long>(m.offset) + static_cast<long>(msz);

    if (msz > 0) {
      r.push_back(m);
    }
  }

  // account for trailing padding
  unsigned int talign = maxFieldAlignmentF(ms);

  if (talign > 0) {
    // a record that ends exactly at the last representable offset is within
    // range until it is aligned, and aligning it here is what would carry it
    // past: reject it rather than describing a padded layout whose extent no
    // offset or size can hold (Record::size() refuses to size such a record, so
    // without this it exists only to throw the first time anything asks)
    const long asz = align<long>(o, static_cast<long>(talign));
    if (!representableOffset(asz)) {
      throw
        std::runtime_error(
          "Record with trailing padding is out of range "
          "(" + str::from(asz) + " is not within [0, " + str::from(maxRecordOffset) + "]) in record: " +
          showRecord(ms)
        );
    }
    if (asz > o) {
      r.push_back(Member(pfx + str::from(p++), arrayty(prim<char>(), static_cast<size_t>(asz - o))));
    }
  }

  return r;
}

bool isTupleDesc(const Record::Members& ms) {
  for (const auto &m : ms) {
    if (m.field.substr(0, 2) == ".f") {
      return true;
    }
  }
  return false;
}

void showAsTuple(std::ostream& out, const Record::Members& ms) {
  bool once = false;

  out << "(";
  for (const auto &m : ms) {
    if (once) { out << " * "; }
    if (m.field.size() > 2 && m.field[1] != 'p') {
      m.type->show(out);
      once = true;
    }
  }
  out << ")";
}

void showAsRecord(std::ostream& out, const Record::Members& ms) {
  if (ms.empty()) {
    out << "{}";
  } else {
    out << "{ ";
    out << ms[0].field << ":";
    ms[0].type->show(out);
    for (size_t i = 1; i < ms.size(); ++i) {
      out << ", " << ms[i].field << ":";
      ms[i].type->show(out);
    }
    out << " }";
  }
}

void Record::showRecord(std::ostream& out, const Record::Members& ms) {
  if (isTupleDesc(ms)) {
    showAsTuple(out, ms);
  } else {
    showAsRecord(out, ms);
  }
}

// (for error messages, about members that needn't make a record yet: bounded as
// showBounded() bounds a type)
std::string Record::showRecord(const Members& ms) {
  return showBoundedText(termSize(ms), [&ms](std::ostream& out) { showRecord(out, ms); });
}

void Record::show(std::ostream& out) const {
  showRecord(out, this->ms);
}

bool Record::isTuple() const {
  return isTupleDesc(this->ms);
}

const MonoTypePtr& Record::member(const std::string& mn) const {
  if (const auto *m = mmember(mn)) {
    return m->type;
  }

  // try to make a helpful error message out of this
  std::string tdesc = showBounded(this);
  static const size_t truncTyLen = 40;
  if (tdesc.size() < truncTyLen) {
    throw std::runtime_error("Field '" + mn + "' does not exist in type: " + tdesc);
  }

  str::seq suggestions = str::closestMatches(mn, selectNames(this->ms), 3);
  if (suggestions.size() == 1) {
    throw std::runtime_error("Field '" + mn + "' (did you mean '" + suggestions[0] + "'?) does not exist in type: " + tdesc.substr(0, truncTyLen) + "...");
  } else if (!suggestions.empty()) {
    std::ostringstream ss;
    ss << "Field '" << mn << "' (did you mean one of: '" << suggestions[0] << "'";
    for (size_t i = 1; i < suggestions.size(); ++i) {
      ss << ", '" << suggestions[i] << "'";
    }
    ss << "?) does not exist in type: " << tdesc.substr(0, truncTyLen) << "...";
    throw std::runtime_error(ss.str());
  } else {
    throw std::runtime_error("Field '" + mn + "' does not exist in type: " + tdesc.substr(0, truncTyLen) + "...");
  }
}

unsigned int Record::index(const std::string& mn) const {
  return index(this->ms, mn);
}

const Record::Member* Record::mmember(const std::string& mn) const {
  for (const auto &m : this->ms) {
    if (m.field == mn) {
      return &m;
    }
  }
  return nullptr;
}

const Record::Members& Record::members() const {
  return this->ms;
}

const Record::Members& Record::alignedMembers() const {
  return this->ams;
}

unsigned int Record::alignedIndex(const std::string& mn) const {
  return index(this->ams, mn);
}

unsigned int Record::index(const Members& ms, const std::string& mn) const {
  unsigned int k = 0;
  for (const auto &m : ms) {
    // pretend that we don't see fields with unit type
    //   (they don't make it into the final compiled record anyway)
    if (m.field == mn) {
      return k;
    }
    if (!isUnit(m.type)) {
      ++k;
    }
  }

  throw std::runtime_error("Struct member '" + mn + "' does not exist in " + showRecord(ms));
}

MonoTypePtr Func::make(const MonoTypePtr& aty, const MonoTypePtr& rty) {
  return makeType<FuncMem, Func>(aty, rty);
}

Func::Func(const MonoTypePtr& aty, const MonoTypePtr& rty) : aty(aty), rty(rty) {
  this->freeTVars = freeTVarsIn().part(aty).part(rty).names();
  this->tgenCount = std::max<int>(aty->tgenCount, rty->tgenCount);
}

const MonoTypePtr& Func::argument() const { return this->aty; }
const MonoTypePtr& Func::result() const { return this->rty; }

MonoTypes Func::parameters() const {
  // simplify multi-argument lookup
  const Record* arty = is<Record>(this->aty);
  if ((arty != nullptr) && arty->isTuple()) {
    return selectTypes(arty->members());
  } else {
    return list(this->aty);
  }
}

void Func::show(std::ostream& out) const {
  this->aty->show(out);
  out << " -> ";
  this->rty->show(out);
}

MonoTypePtr Exists::make(const std::string& tname, const MonoTypePtr& bty) {
  return makeType<ExistsMem, Exists>(tname, bty);
}

Exists::Exists(const std::string& tname, const MonoTypePtr& bty) : tname(tname), bty(bty) {
  this->freeTVars = freeTVarsWithout(bty, tname);
  this->tgenCount = bty->tgenCount;
}

void Exists::show(std::ostream& out) const {
  out << "exists " << this->tname << ".";
  this->bty->show(out);
}

const std::string& Exists::absTypeName() const { return this->tname; }
const MonoTypePtr& Exists::absType() const { return this->bty; }

// recursive types
MonoTypePtr Recursive::make(const std::string& tname, const MonoTypePtr& bty) {
  return makeType<RecursiveMem, Recursive>(tname, bty);
}

Recursive::Recursive(const std::string& tname, const MonoTypePtr& bty) : tname(tname), bty(bty) {
  this->freeTVars = freeTVarsWithout(bty, tname);
  this->tgenCount = bty->tgenCount;
}

void Recursive::show(std::ostream& out) const {
  out << "^" << this->tname << ".";
  this->bty->show(out);
}

const std::string& Recursive::recTypeName() const { return this->tname; }
const MonoTypePtr& Recursive::recType() const { return this->bty; }

// type-level values
MonoTypePtr TString::make(const std::string& x) {
  return makeType<TStringMem, TString>(x);
}

TString::TString(const std::string& val) : val(val) {
}

void TString::show(std::ostream& out) const { out << "'" << this->val << "'"; }
const std::string& TString::value() const { return this->val; }

MonoTypePtr TLong::make(long x) {
  return makeType<TLongMem, TLong>(x);
}

TLong::TLong(long x) : x(x) {
}

void TLong::show(std::ostream& out) const { out << this->x << "L"; }
long TLong::value() const { return this->x; }

// type-level expressions (which should soon consume the type-level 'long' and 'string' constructions above
//
// Two expressions are the same type if they are the same expression: made of
// the same nodes, names and constants, ascribing the same types. They need not
// be the same object (or there would be a lot of equivalent types
// unintentionally interpreted as distinct), and what inference has annotated
// on either does not come into it, nor where it was written.
//
// They used to be the same type if they printed the same, and the type held
// whichever expression was made into one first. Printing does not determine an
// expression (see exprIdentity in lang/expr.C), and a type description decoded
// from a file or a peer is made into types like anything else, so a
// description could put an expression of its own choosing where a program
// that came later wrote one that merely printed like it -- and a program
// could do the same to another, with '1' and '1.0'.
//
// The type keeps a copy of the expression for itself, without annotations,
// made when the type is: the expression that a type starts with is then a
// function of the key alone, and not of who made the type first or of what
// they have inferred for their own.
//
// It does not stay that. TypeOf (lang/preds/typeof.C) infers the type of the
// copy in place, as it did of the expression that a type used to share. That
// annotates every node of it with one compiler's types, which every other
// compiler in the process then sees, whether the inference succeeded or
// stopped part-way; nothing may be laid out by them. And inference
// substitutes into the types that the expression ascribes, so an ascription
// with a type variable in it ('e :: a') can be rewritten where it stands
// ('e :: int'). The type is still found by the expression as it was written
// (the entry stays under its key), but the expression that the type then
// holds is a different one, and making a type of that gives a different
// type. This is as it was before, and is not settled here.
//
// The key names the types that the
// expression ascribes by address, so the type holds those too. An entry in
// the memo then keeps alive everything that its key points to, and a lookup
// is made with a key whose types the caller holds: an address that matches is
// a type that both hold, not one that was freed and its storage used again.
MonoTypePtr TExpr::make(const ExprPtr& e) {
  std::string key;
  MonoTypes   ascribed;
  bool        constrained = false;
  exprIdentity(e, &key, &ascribed, &constrained);

  // The type that is found by a key has to be the type that is found by the
  // expression it holds, which is a copy. A copy has the same key as what it
  // was copied from unless an ascribed type has constraints (a copy leaves
  // out the ones that such a type repeats), so for those -- which source can
  // write in a quoted expression ('`e :: (TypeOf `f` x) => x`'), though a
  // description cannot encode them -- the copy is made first, and the key
  // taken from it.
  ExprPtr own;
  if (constrained) {
    own = ExprPtr(e->clone());
    key.clear();
    ascribed.clear();
    exprIdentity(own, &key, &ascribed, &constrained);
  }

  return
    std::const_pointer_cast<MonoType>(std::static_pointer_cast<const MonoType>(
      tctorMaps()->at<TExprMem>().get(
        [&e, &own, &ascribed](const std::string&) {
          return new TExpr(own ? own : (e ? ExprPtr(e->clone()) : e), ascribed);
        },
        key
      )
    ));
}

TExpr::TExpr(const ExprPtr& e, const MonoTypes& ascribed) : e(e), ascribed(ascribed) {
}

void TExpr::show(std::ostream& out) const { this->e->show(out); }
const ExprPtr& TExpr::expr() const { return this->e; }

/////////////////////
// type visitor utilities
/////////////////////
UnitV walkTy::with(const Prim*        ) const { return unitv; }
UnitV walkTy::with(const OpaquePtr*   ) const { return unitv; }
UnitV walkTy::with(const TVar*        ) const { return unitv; }
UnitV walkTy::with(const TGen*        ) const { return unitv; }
UnitV walkTy::with(const TAbs*       v) const { switchOf(v->body(), *this); return unitv; }
UnitV walkTy::with(const TApp*       v) const { switchOf(v->fn(), *this); for (const auto& a : v->args()) { switchOf(a, *this); } return unitv; }
UnitV walkTy::with(const FixedArray* v) const { switchOf(v->type(), *this); switchOf(v->length(), *this); return unitv; }
UnitV walkTy::with(const Array*      v) const { switchOf(v->type(), *this); return unitv; }
UnitV walkTy::with(const Variant*    v) const { for (const auto& c : v->members()) { switchOf(c.type, *this); } return unitv; }
UnitV walkTy::with(const Record*     v) const { for (const auto& f : v->members()) { switchOf(f.type, *this); } return unitv; }
UnitV walkTy::with(const Func*       v) const { switchOf(v->argument(), *this); switchOf(v->result(), *this); return unitv; }
UnitV walkTy::with(const Exists*     v) const { switchOf(v->absType(), *this); return unitv; }
UnitV walkTy::with(const Recursive*  v) const { switchOf(v->recType(), *this); return unitv; }
UnitV walkTy::with(const TString*     ) const { return unitv; }
UnitV walkTy::with(const TLong*       ) const { return unitv; }
UnitV walkTy::with(const TExpr*       ) const { return unitv; }

MonoTypePtr switchTyFn::with(const Prim*       v) const { return Prim::make(v->name(), v->representation()); }
MonoTypePtr switchTyFn::with(const OpaquePtr*  v) const { return OpaquePtr::make(v->name(), v->size(), v->storedContiguously()); }
MonoTypePtr switchTyFn::with(const TVar*       v) const { return TVar::make(v->name()); }
MonoTypePtr switchTyFn::with(const TGen*       v) const { return TGen::make(v->id()); }
MonoTypePtr switchTyFn::with(const TAbs*       v) const { return TAbs::make(v->args(), switchOf(v->body(), *this)); }
MonoTypePtr switchTyFn::with(const TApp*       v) const { return TApp::make(switchOf(v->fn(), *this), switchOf(v->args(), *this)); }
MonoTypePtr switchTyFn::with(const FixedArray* v) const { return FixedArray::make(switchOf(v->type(), *this), switchOf(v->length(), *this)); }
MonoTypePtr switchTyFn::with(const Array*      v) const { return Array::make(switchOf(v->type(), *this)); }
MonoTypePtr switchTyFn::with(const Variant*    v) const { return Variant::make(switchOf(v->members(), *this)); }
MonoTypePtr switchTyFn::with(const Record*     v) const { return Record::make(switchOf(v->members(), *this)); }
MonoTypePtr switchTyFn::with(const Func*       v) const { return Func::make(switchOf(v->argument(), *this), switchOf(v->result(), *this)); }
MonoTypePtr switchTyFn::with(const Exists*     v) const { return Exists::make(v->absTypeName(), switchOf(v->absType(), *this)); }
MonoTypePtr switchTyFn::with(const Recursive*  v) const { return Recursive::make(v->recTypeName(), switchOf(v->recType(), *this)); }

MonoTypePtr switchTyFn::with(const TString* v) const { return TString::make(v->value()); }
MonoTypePtr switchTyFn::with(const TLong*   v) const { return TLong::make(v->value()); }

MonoTypePtr switchTyFn::with(const TExpr* v) const {
  // to avoid infinite regress, just leave type-level expressions alone for now
  // we might need to revisit this at some point ...
  return TExpr::make(v->expr());
}

MonoTypePtr clone(const MonoTypePtr& t) { return t; }
MonoTypePtr clone(const MonoType*    t) { return clone(*t); }

struct cloneF : public switchType<MonoTypePtr> {
  MonoTypePtr with(const Prim*       v) const override { return Prim::make(v->name(), v->representation()); }
  MonoTypePtr with(const OpaquePtr*  v) const override { return OpaquePtr::make(v->name(), v->size(), v->storedContiguously()); }
  MonoTypePtr with(const TVar*       v) const override { return TVar::make(v->name()); }
  MonoTypePtr with(const TGen*       v) const override { return TGen::make(v->id()); }
  MonoTypePtr with(const TAbs*       v) const override { return TAbs::make(v->args(), v->body()); }
  MonoTypePtr with(const TApp*       v) const override { return TApp::make(v->fn(), v->args()); }
  MonoTypePtr with(const FixedArray* v) const override { return FixedArray::make(v->type(), v->length()); }
  MonoTypePtr with(const Array*      v) const override { return Array::make(v->type()); }
  MonoTypePtr with(const Variant*    v) const override { return Variant::make(v->members()); }
  MonoTypePtr with(const Record*     v) const override { return Record::make(v->members()); }
  MonoTypePtr with(const Func*       v) const override { return Func::make(v->argument(), v->result()); }
  MonoTypePtr with(const Exists*     v) const override { return Exists::make(v->absTypeName(), v->absType()); }
  MonoTypePtr with(const Recursive*  v) const override { return Recursive::make(v->recTypeName(), v->recType()); }
  
  MonoTypePtr with(const TString* v) const override { return TString::make(v->value()); }
  MonoTypePtr with(const TLong*   v) const override { return TLong::make(v->value()); }
  MonoTypePtr with(const TExpr*   v) const override { return TExpr::make(v->expr()); }
};
MonoTypePtr clone(const MonoType& t) { return switchOf(t, cloneF()); }

QualTypePtr cloneP(const QualTypePtr& p) {
  return substitute(MonoTypeSubst(), p);
}

MonoTypePtr cloneP(const MonoTypePtr& p) {
  return substitute(MonoTypeSubst(), p);
}

///////////////////
// record type analysis utilities
///////////////////
QualTypePtr lookupFieldType(const QualTypePtr& qt, const std::string& fieldName) {
  MonoTypePtr mt = lookupFieldType(qt->monoType(), fieldName);
  return std::make_shared<QualType>(qt->constraints(), mt);
}

MonoTypePtr lookupFieldType(const MonoTypePtr& mt, const std::string& fieldName) {
  if (auto* rt = is<Record>(mt)) {
    return rt->member(fieldName);
  } else {
    throw std::runtime_error("Cannot index field '" + fieldName + "' in non-record type: " + showBounded(mt));
  }
}

///////////////////
// constraint set utilities
///////////////////
Constraints mergeConstraints(const Constraints& lhs, const Constraints& rhs) {
  Constraints r;
  mergeConstraints(lhs, &r);
  mergeConstraints(rhs, &r);
  return r;
}

void mergeConstraints(const Constraints& fcs, Constraints* tcs) {
  for (const auto &fc : fcs) {
    tcs->push_back(fc);
  }
}

///////////////////
// polytype / gen utilities
///////////////////

static std::atomic<std::size_t> uidCtr(0); // used to generate fresh symbols

TVName freshName() {
  return ".t" + str::from(uidCtr++);
}

// (no identifier has a ':' in it, and no name that the compiler makes up does)
static const char   hiddenVarPrefix[]  = ".local:";
static const size_t hiddenVarPrefixLen = sizeof(hiddenVarPrefix) - 1;

std::string hiddenVarName(const std::string& vn) {
  return hiddenVarPrefix + vn;
}

std::string writtenVarName(const std::string& vn) {
  return (vn.compare(0, hiddenVarPrefixLen, hiddenVarPrefix) == 0) ? vn.substr(hiddenVarPrefixLen) : vn;
}

bool isWrittenVarName(const std::string& vn) {
  return !vn.empty() && vn[0] != '.' && vn != "_";
}

Names freshNames(int vs) {
  Names r;
  for (int i = 0; i < vs; ++i) {
    r.push_back(freshName());
  }
  return r;
}

MonoTypePtr freshTypeVar() {
  return TVar::make(freshName());
}

MonoTypes freshTypeVars(int vs) {
  MonoTypes r;
  for (int i = 0; i < vs; ++i) {
    r.push_back(freshTypeVar());
  }
  return r;
}

MonoTypes freshen(const MonoTypes& ts) {
  MonoTypeSubst s;

  NameSet tvns = tvarNames(ts);
  for (const auto &tvn : tvns) {
    s[tvn] = freshTypeVar();
  }

  return substitute(s, ts);
}

ConstraintPtr freshen(const ConstraintPtr& cst) {
  NameSet cvns = tvarNames(cst);
  MonoTypeSubst s;
  for (const auto &cvn : cvns) {
    s[cvn] = freshTypeVar();
  }
  return substitute(s, cst);
}

Constraints freshen(const Constraints& cs) {
  NameSet cvns = tvarNames(cs);
  MonoTypeSubst s;
  for (const auto &cvn : cvns) {
    s[cvn] = freshTypeVar();
  }
  return substitute(s, cs);
}

MonoTypes typeVars(const Names& ns) {
  MonoTypes r;
  for (const auto &n : ns) {
    r.push_back(TVar::make(n));
  }
  return r;
}

MonoTypes tgens(int c) {
  MonoTypes r;
  for (int i = 0; i < c; ++i) {
    r.push_back(TGen::make(i));
  }
  return r;
}

// determine whether or not a monotype actually contains references to any type variables or variable generator points
bool isMonoSingular(const MonoType& mt)    { return mt.freeTVars.empty() && mt.tgenCount == 0; }
bool isMonoSingular(const MonoType* mt)    { return isMonoSingular(*mt); }
bool isMonoSingular(const MonoTypePtr& mt) { return isMonoSingular(*mt); }

bool isMonoSingular(const QualTypePtr& qt) {
  return qt->constraints().empty() && isMonoSingular(qt->monoType());
}

// find the highest TGen reference (useful for deducing the number of type variables required to generalize a mono type)
int tgenSize(const MonoTypePtr& mt) {
  return mt->tgenCount;
}

int tgenSize(const MonoTypes& mts) {
  int x = 0;
  for (const auto &mt : mts) {
    x = std::max<int>(x, tgenSize(mt));
  }
  return x;
}

[[noreturn]] int tgenSize(const Constraints&) {
  throw std::runtime_error("tgenSize on constraints NYI");
}

[[noreturn]] int tgenSize(const QualTypePtr&) {
  throw std::runtime_error("tgenSize on constraints NYI");
}

// find the set of tgen variables in a type expression
struct tgenVarsF : public walkTy {
  TGenVarSet* s;
  tgenVarsF(TGenVarSet* s) : s(s) { }

  UnitV with(const TGen* v) const override {
    this->s->insert(v->id());
    return unitv;
  }
};

TGenVarSet tgenVars(const MonoTypePtr& mt) {
  if (isMonoSingular(mt)) {
    return TGenVarSet();
  } else {
    TGenVarSet result;
    switchOf(mt, tgenVarsF(&result));
    return result;
  }
}


// type instantiation
QualTypePtr   instantiate(int vs, const QualTypePtr& scheme) { if (vs == 0)                       { return scheme; } else { return instantiate(freshTypeVars(vs), scheme); } }
Constraints   instantiate(int vs, const Constraints& cs)     { if (vs == 0)                       { return cs;     } else { return instantiate(freshTypeVars(vs), cs);     } }
ConstraintPtr instantiate(int vs, const ConstraintPtr& c)    { if (vs == 0)                       { return c;      } else { return instantiate(freshTypeVars(vs), c);      } }
MonoTypePtr   instantiate(int vs, const MonoTypePtr& mt)     { if (vs == 0 || isMonoSingular(mt)) { return mt;     } else { return instantiate(freshTypeVars(vs), mt);     } }
MonoTypes     instantiate(int vs, const MonoTypes& ts)       { if (vs == 0)                       { return ts;     } else { return instantiate(freshTypeVars(vs), ts);     } }

QualTypePtr instantiate(const MonoTypes& ts, const QualTypePtr& scheme) {
  return std::make_shared<QualType>(instantiate(ts, scheme->constraints()), instantiate(ts, scheme->monoType()));
}

Constraints instantiate(const MonoTypes& ts, const Constraints& cs) {
  Constraints r;
  for (const auto &c : cs) {
    r.push_back(instantiate(ts, c));
  }
  return r;
}

ConstraintPtr instantiate(const MonoTypes& ts, const ConstraintPtr& c) {
  return c->instantiate(ts);
}

class instantiateF : public switchTyFn {
public:
  instantiateF(const MonoTypes& ts) : ts(ts) { }

  MonoTypePtr with(const TGen* v) const override {
    const int id = v->id();
    if (id < 0 || static_cast<size_t>(id) >= this->ts.size()) {
      throw std::runtime_error("Type variable index is outside its quantified type: " + str::from(id));
    }
    return this->ts[static_cast<size_t>(id)];
  }
private:
  const MonoTypes& ts;
};

MonoTypePtr instantiate(const MonoTypes& ts, const MonoTypePtr& mt) {
  if (isMonoSingular(mt)) {
    return mt;
  } else {
    return switchOf(mt, instantiateF(ts));
  }
}

MonoTypes instantiate(const MonoTypes& ts, const MonoTypes& sts) {
  MonoTypes result;
  for (const auto& st : sts) {
    result.push_back(instantiate(ts, st));
  }
  return result;
}

QualTypePtr   instantiate(const Names& ns, const QualTypePtr& scheme) { return instantiate(typeVars(ns), scheme); }
Constraints   instantiate(const Names& ns, const Constraints& cs)     { return instantiate(typeVars(ns), cs); }
ConstraintPtr instantiate(const Names& ns, const ConstraintPtr& c)    { return instantiate(typeVars(ns), c); }
MonoTypePtr   instantiate(const Names& ns, const MonoTypePtr& mt)     { return instantiate(typeVars(ns), mt); }
MonoTypes     instantiate(const Names& ns, const MonoTypes& ts)       { return instantiate(typeVars(ns), ts); }

// type variable reference analysis
NameSet tvarNames(const QualTypePtr& qt) {
  NameSet r;
  tvarNames(qt, &r);
  return r;
}

NameSet tvarNames(const Constraints& cs) {
  NameSet r;
  tvarNames(cs, &r);
  return r;
}

NameSet tvarNames(const ConstraintPtr& c) {
  NameSet r;
  tvarNames(c, &r);
  return r;
}

NameSet tvarNames(const MonoTypePtr& mt) {
  NameSet r;
  tvarNames(mt, &r);
  return r;
}

NameSet tvarNames(const MonoType& mt) {
  NameSet r;
  tvarNames(mt, &r);
  return r;
}

NameSet tvarNames(const MonoTypes& mts) {
  NameSet r;
  tvarNames(mts, &r);
  return r;
}

void tvarNames(const QualTypePtr& qt, NameSet* out) {
  tvarNames(qt->constraints(), out);
  tvarNames(qt->monoType(), out);
}

void tvarNames(const Constraints& cs, NameSet* out) {
  for (const auto &c : cs) {
    tvarNames(c, out);
  }
}

void tvarNames(const ConstraintPtr& c, NameSet* out) {
  NameSet ctvns = c->tvarNames();
  out->insert(ctvns.begin(), ctvns.end());
}

void tvarNames(const MonoTypePtr& mt, NameSet* out) {
  tvarNames(*mt, out);
}

void tvarNames(const MonoType& mt, NameSet* out) {
  out->insert(mt.freeTVars.begin(), mt.freeTVars.end());
}

void tvarNames(const MonoTypes& mts, NameSet* out) {
  for (const auto& mt : mts) {
    tvarNames(mt, out);
  }
}

bool isFreeVarNameIn(const TVName& n, const MonoTypePtr& t) {
  return t->freeTVars.find(n) != t->freeTVars.end();
}

bool isFreeVarNameIn(const TVName& n, const MonoTypes& ts) {
  for (const auto& t : ts) {
    if (isFreeVarNameIn(n, t)) {
      return true;
    }
  }
  return false;
}

// are there free variables in a type?
bool hasFreeVariables(const QualTypePtr& qt) {
  return hasFreeVariables(qt->constraints()) || hasFreeVariables(qt->monoType());
}

bool hasFreeVariables(const Constraints& cs) {
  for (const auto &c : cs) {
    if (hasFreeVariables(c)) {
      return true;
    }
  }
  return false;
}

bool hasFreeVariables(const ConstraintPtr& c) {
  return c->hasFreeVariables();
}

bool hasFreeVariables(const MonoTypePtr& mt) {
  return !isMonoSingular(mt);
}

namespace {
// records whether the walk saw a TExpr; walkTy is the side-effect visitor
// (it descends every child position without rebuilding the type)
struct findEmbeddedExpr : public walkTy {
  mutable bool found = false;
  UnitV with(const TExpr* v) const override {
    this->found = true;
    return walkTy::with(v);
  }

  // walkTy stops at a primitive, but a decoded primitive brings its own
  // representation, which is a type like any other and is what the compiler
  // sees once the primitive is unrolled. Each is looked at once
  mutable std::set<const Prim*> prims;
  UnitV with(const Prim* v) const override {
    if (v->representation() && this->prims.insert(v).second) {
      switchOf(v->representation(), *this);
    }
    return unitv;
  }
};
}

bool embedsExpression(const MonoTypePtr& t) {
  findEmbeddedExpr f;
  switchOf(t, f);
  return f.found;
}

namespace {
// looks for what a description of plain data has no use for (see
// whyNotPlainData in lang/type.H), and remembers the first thing it finds
struct findNotPlainData : public walkTy {
  mutable std::string found;
  void note(const std::string& what) const {
    if (this->found.empty()) {
      this->found = what;
    }
  }

  // a named type is laid out as its representation, so that is looked at too
  // (each one once, as findEmbeddedExpr does and for the same reason)
  mutable std::set<const Prim*> prims;
  UnitV with(const Prim* v) const override {
    if (v->name() == "fileref") {
      note("a file reference");
    }
    if (v->representation()) {
      // (a named type function that is applied is looked at where it is
      // applied, below; one that is met here is not applied)
      if (is<TAbs>(v->representation()) != nullptr) {
        note("a type function");
      }
      // (reduction never substitutes inside a named type's representation, so
      // no argument name of a function it is mentioned in stands for a type
      // there: it is looked at with none bound, wherever it is first met)
      if (this->prims.insert(v).second) {
        std::set<std::string> none;
        this->bound.swap(none);
        switchOf(v->representation(), *this);
        this->bound.swap(none);
      }
    }
    return unitv;
  }

  // A type variable has no values, and neither has a type function, which also
  // counts as having no type variables whatever its body says (so the question
  // can't be put to the type as a whole). The one use that data has for either
  // is a named type function applied to all of its arguments -- 'penum', or
  // the 'darray' of db/file.C -- which is laid out as what it reduces to: its
  // body is looked at, with its argument names standing for types there.
  // Only its own: reduction substitutes for them in the body and never inside
  // the representation of another named type that the body mentions, so in
  // the body of a function applied in there, this one's argument names are
  // type variables like any other.
  mutable std::set<std::string> bound;
  UnitV with(const TVar* v) const override {
    if (this->bound.find(v->name()) == this->bound.end()) {
      note("a type variable");
    }
    return unitv;
  }
  UnitV with(const TGen*) const override {
    note("a type variable");
    return unitv;
  }
  UnitV with(const TAbs* v) const override {
    note("a type function");
    return walkTy::with(v);
  }
  UnitV with(const TApp* v) const override {
    const Prim* fn = is<Prim>(v->fn());
    const TAbs* f  = (fn != nullptr && fn->representation()) ? is<TAbs>(fn->representation()) : nullptr;
    if (fn != nullptr && fn->name() == "fileref") {
      note("a file reference");
    }
    if (f == nullptr || f->args().size() != v->args().size()) {
      note("an application of something other than a named type function to its arguments");
      return walkTy::with(v);
    }

    if (this->prims.insert(fn).second) {
      std::set<std::string> own(f->args().begin(), f->args().end());
      this->bound.swap(own);
      switchOf(f->body(), *this);
      this->bound.swap(own);
    }
    for (const auto& a : v->args()) {
      switchOf(a, *this);
    }
    return unitv;
  }
  UnitV with(const OpaquePtr* v) const override {
    note("the opaque type <" + v->name() + ">");
    return walkTy::with(v);
  }
  UnitV with(const Func* v) const override {
    note("a function");
    return walkTy::with(v);
  }
  UnitV with(const Exists* v) const override {
    note("an existential type");
    return walkTy::with(v);
  }
  UnitV with(const Recursive* v) const override {
    note("a recursive type");
    return walkTy::with(v);
  }
  UnitV with(const Variant* v) const override {
    for (const auto& m : v->members()) {
      if (isHiddenCtorName(m.selector)) {
        note("the hidden constructor '" + m.selector + "'");
      }
    }
    return walkTy::with(v);
  }
  UnitV with(const Record* v) const override {
    for (const auto& m : v->members()) {
      if (isHiddenFieldName(m.field)) {
        note("the hidden field '" + m.field + "'");
      }
    }
    return walkTy::with(v);
  }
};
}

std::string whyNotPlainData(const MonoTypePtr& t) {
  // (asked first, as it costs nothing to ask: what follows walks the type, and
  // finds the type variables that a type function's body hides from this)
  if (hasFreeVariables(t)) {
    return "a type variable";
  }

  findNotPlainData f;
  switchOf(t, f);
  return f.found;
}

bool hasFreeVariables(const MonoTypes& mts) {
  for (const auto &mt : mts) {
    if (hasFreeVariables(mt)) {
      return true;
    }
  }
  return false;
}

// show a substitution
std::string show(const MonoTypeSubst& s) {
  str::seqs stbl;
  stbl.resize(3);
  stbl[0].push_back("Variable");
  stbl[1].push_back("");
  stbl[2].push_back("Type");

  for (const auto &si : s) {
    stbl[0].push_back(si.first);
    stbl[1].push_back(" = ");
    stbl[2].push_back(show(si.second));
  }

  return str::showLeftAlignedTable(stbl);
}

void show(const MonoTypeSubst& s, std::ostream& out) {
  for (const auto &si : s) {
    out << si.first << " = " << std::flush;
    si.second->show(out);
    out << std::endl;
  }
}

// simplifying substitution from free type variables
QualTypePtr substitute(const MonoTypeSubst& s, const QualTypePtr& qt) {
  return std::make_shared<QualType>(substitute(s, qt->constraints()), substitute(s, qt->monoType()));
}

inline bool in(const ConstraintPtr& c, const Constraints& cs) {
  for (const auto &ci : cs) {
    if (*c == *ci) {
      return true;
    }
  }
  return false;
}

Constraints substitute(const MonoTypeSubst& s, const Constraints& cs) {
  Constraints r;
  for (const auto &c : cs) {
    ConstraintPtr sc = substitute(s, c);
    if (!in(sc, r)) {
      r.push_back(substitute(s, c));
    }
  }
  return r;
}

ConstraintPtr substitute(const MonoTypeSubst& s, const ConstraintPtr& p) {
  return p->substitute(s);
}

// thrown by a substitution that runs out of the work it was given
struct substitutionWorkExhausted { };

// the nesting that the expansions of a transitive substitution are counted
// against (as nestingGuard counts it). What replaces a variable is walked on top
// of the frames that reached the variable, and can name another variable of the
// substitution in turn ('a' |-> [b], 'b' |-> [c], ...), so a substitution recurs
// as deep as its replacements chain: as deep as all of them together, where no
// one of the terms it is made of is deep at all. How they chain is only known
// as the substitution runs, so each replacement that is reached from inside
// another one is counted there, on top of what was counted for the
// substitution before it started (see applyTypeFnWithinBounds).
namespace {
struct expansionNesting {
  unsigned int*    depth;
  unsigned int     maxDepth;
  const char*      what;
  const MonoType*  ty;
  typeTermMeasure* term;
};
}

class substituteF : public switchTyFn {
public:
  // with 'work', what the substitution does is counted against it (see 'visit'),
  // and the substitution stops (substitutionWorkExhausted) when it runs out;
  // with 'nesting', each replacement that is substituted into in turn is counted
  // against it, at its depth, for as long as it is walked
  substituteF(bool transitive, const MonoTypeSubst& s, size_t* work = nullptr, expansionNesting* nesting = nullptr) : transitive(transitive), s(s), work(work), nesting(nesting) {
    // (making the substitution took an entry, and a copy of its name, for each
    // variable in it)
    if (this->work != nullptr) {
      size_t b = 0;
      for (const auto& e : s) {
        b += e.first.size();
      }
      spend(s.size() + b / nameBytesPerWork);
    }
  }

  MonoTypePtr with(const Prim*       v) const override { visit(v->name());    return switchTyFn::with(v); }
  MonoTypePtr with(const OpaquePtr*  v) const override { visit(v->name());    return switchTyFn::with(v); }
  MonoTypePtr with(const TGen*       v) const override { visit();             return switchTyFn::with(v); }
  MonoTypePtr with(const TApp*       v) const override { visit();             return switchTyFn::with(v); }
  MonoTypePtr with(const FixedArray* v) const override { visit();             return switchTyFn::with(v); }
  MonoTypePtr with(const Array*      v) const override { visit();             return switchTyFn::with(v); }
  MonoTypePtr with(const Variant*    v) const override { visit(v->members()); return switchTyFn::with(v); }
  MonoTypePtr with(const Record*     v) const override { visit(v->members()); return switchTyFn::with(v); }
  MonoTypePtr with(const Func*       v) const override { visit();             return switchTyFn::with(v); }
  MonoTypePtr with(const TString*    v) const override { visit(v->value());   return switchTyFn::with(v); }
  MonoTypePtr with(const TLong*      v) const override { visit();             return switchTyFn::with(v); }

  // A type-level expression is named by its structure, and all of it is walked
  // to make its type again (TExpr::make). How much there is of it is measured
  // here by how long it prints, so under a budget it is printed to be counted
  // -- and that costs more for each byte than copying a name does, so it is
  // counted in smaller pieces.
  MonoTypePtr with(const TExpr* v) const override {
    if (this->work != nullptr) {
      spend(1 + hobbes::show(v->expr()).size() / exprTextBytesPerWork);
    }
    return switchTyFn::with(v);
  }

  MonoTypePtr with(const TVar* v) const override {
    visit(v->name());
    auto si = this->s.find(v->name());
    if (si != this->s.end() && !shadowed(v->name())) {
      if (this->transitive) {
        // a substitution can be cyclic ('a' |-> 'a', or 'a' |-> 'b' with 'b' |-> 'a'),
        // in which case it has no fixed point to reach -- unification avoids producing
        // one, but a substitution derived from decoded type data can be cyclic, and
        // expanding a variable already under expansion would never terminate
        if (expanding(v->name())) {
          return TVar::make(v->name());
        }
        const bool nested = this->expansions != nullptr;
        expansion e(this, v->name());
        return expand(si->second, nested);
      } else {
        return si->second;
      }
    } else {
      return TVar::make(v->name());
    }
  }

  // a type function binds its argument names in its body, so there they are not the
  // variables this substitution replaces -- applying '\x.(x -> \x.x)' substitutes
  // for the outer 'x', and must leave the inner one alone
  MonoTypePtr with(const TAbs* v) const override {
    // (each of its names is looked up, perhaps bound, and copied and hashed to
    // make the function again, however short the names are)
    visit(v->args());
    spend(v->args().size());
    binding b(this);
    for (const auto& arg : v->args()) {
      b.bind(arg);
    }
    return TAbs::make(v->args(), switchOf(v->body(), *this));
  }

  MonoTypePtr with(const Exists* v) const override {
    visit(v->absTypeName());
    binding b(this);
    b.bind(v->absTypeName());
    return Exists::make(v->absTypeName(), switchOf(v->absType(), *this));
  }

  MonoTypePtr with(const Recursive* v) const override {
    visit(v->recTypeName());
    binding b(this);
    b.bind(v->recTypeName());
    return Recursive::make(v->recTypeName(), switchOf(v->recType(), *this));
  }
private:
  bool transitive;
  const MonoTypeSubst& s;
  size_t* work;
  expansionNesting* nesting;

  // A node is made again as it is visited, which copies the names in it (and
  // hashes and compares them, to find the type already made for them). A name
  // in a decoded type description is as long as the description says, so if a
  // visit counted as one whatever its names, a single long name visited as often
  // as the budget allows would cost the budget times its length. So a visit
  // counts one, and one more for each so many bytes of the names copied for it
  // (ordinary names are far shorter, and count nothing).
  static const size_t nameBytesPerWork     = 64;
  static const size_t exprTextBytesPerWork = 8;

  static size_t nameBytes(const std::string& n) { return n.size(); }
  static size_t nameBytes(const str::seq& ns) {
    size_t b = 0;
    for (const auto& n : ns) { b += n.size(); }
    return b;
  }
  static size_t nameBytes(const Variant::Members& ms) {
    size_t b = 0;
    for (const auto& m : ms) { b += m.selector.size(); }
    return b;
  }
  static size_t nameBytes(const Record::Members& ms) {
    size_t b = 0;
    for (const auto& m : ms) { b += m.field.size(); }
    return b;
  }

  void spend(size_t cost) const {
    if (this->work != nullptr) {
      if (*this->work < cost) {
        throw substitutionWorkExhausted();
      }
      *this->work -= cost;
    }
  }

  void visit() const { spend(1); }

  template <typename Names>
    void visit(const Names& names) const {
      if (this->work != nullptr) {
        spend(1 + nameBytes(names) / nameBytesPerWork);
      }
    }

  // The names that the binders being visited bind, of those that this
  // substitution replaces: inside such a binder its name is not the variable
  // being replaced, there or in what replaces another variable there.
  //
  // They are kept here, and not taken out of a copy of the substitution made at
  // each such binder: the copies for binders nested in one another were all live
  // at once, so a type function of n arguments around n nested binders of them
  // (a description of about that many names) took n*n entries. Keeping to one
  // visitor also keeps the chain of expansions below, so that a cyclic
  // substitution does not unfold once more at every shadowing binder.
  mutable NameSet shadowedNames;

  bool shadowed(const std::string& n) const {
    return !this->shadowedNames.empty() && this->shadowedNames.find(n) != this->shadowedNames.end();
  }

  struct binding {
    explicit binding(const substituteF* f) : f(f) { }
    ~binding() {
      for (const std::string* n : this->bound) {
        this->f->shadowedNames.erase(*n);
      }
    }
    binding(const binding&) = delete;
    binding& operator=(const binding&) = delete;

    // (a name already bound further out stays bound when this binder is left)
    void bind(const std::string& n) {
      if (this->f->s.find(n) != this->f->s.end() && this->f->shadowedNames.insert(n).second) {
        this->bound.push_back(&n);
      }
    }

    const substituteF*              f;
    std::vector<const std::string*> bound;
  };

  // substitute into what replaces a variable. A replacement reached from the
  // term that is substituted into has been counted, by whoever started the
  // substitution (the deepest of them, on top of that term); one reached from
  // inside another replacement is walked on top of that one, and is counted
  // here for as long as it is.
  MonoTypePtr expand(const MonoTypePtr& t, bool nested) const {
    if (this->nesting == nullptr || !nested) {
      return switchOf(t, *this);
    }
    nestingGuard deeper(this->nesting->depth, this->nesting->maxDepth, this->nesting->what, this->nesting->ty, this->nesting->term->depth(t));
    return switchOf(t, *this);
  }

  // the chain of type variables currently being expanded, held as stack frames
  // linked through the visitor so that a cycle can be detected without allocating
  struct expansion {
    expansion(const substituteF* f, const std::string& n) : f(f), n(n), next(f->expansions) { f->expansions = this; }
    ~expansion() { this->f->expansions = this->next; }
    expansion(const expansion&) = delete;
    expansion& operator=(const expansion&) = delete;

    const substituteF* f;
    const std::string& n;
    const expansion*   next;
  };
  mutable const expansion* expansions = nullptr;

  // (each link looked at is work as well, or a long chain that is walked from
  // each of many variables would cost the product of the two in few visits)
  bool expanding(const std::string& n) const {
    // (a link costs a comparison of two names, which are as long as a
    //  description says they are)
    for (const expansion* e = this->expansions; e != nullptr; e = e->next) {
      spend(1 + std::min(e->n.size(), n.size()) / nameBytesPerWork);
      if (e->n == n) {
        return true;
      }
    }
    return false;
  }
};

MonoTypePtr substituteStep(const MonoTypeSubst& s, const MonoTypePtr& mt) {
  if (isMonoSingular(mt)) {
    return mt;
  } else {
    return switchOf(mt, substituteF(false, s));
  }
}

MonoTypePtr substituteStep(const MonoTypeSubst& s, const MonoType& mt) {
  if (isMonoSingular(mt)) {
    return clone(mt);
  } else {
    return switchOf(mt, substituteF(false, s));
  }
}

MonoTypes substituteStep(const MonoTypeSubst& s, const MonoTypes& ts) {
  MonoTypes r;
  for (const auto &t : ts) {
    r.push_back(substituteStep(s, t));
  }
  return r;
}

ConstraintPtr substituteStep(const MonoTypeSubst& s, const ConstraintPtr& p) {
  return std::make_shared<Constraint>(p->name(), substituteStep(s, p->arguments()));
}

Constraints substituteStep(const MonoTypeSubst& s, const Constraints& cs) {
  Constraints r;
  for (const auto &c : cs) {
    ConstraintPtr sc = substituteStep(s, c);
    if (!in(sc, r)) {
      r.push_back(sc);
    }
  }
  return r;
}

QualTypePtr substituteStep(const MonoTypeSubst& s, const QualTypePtr& qt) {
  return std::make_shared<QualType>(substituteStep(s, qt->constraints()), substituteStep(s, qt->monoType()));
}

MonoTypePtr substitute(const MonoTypeSubst& s, const MonoTypePtr& mt) {
  if (isMonoSingular(mt)) {
    return mt;
  } else {
    return switchOf(mt, substituteF(true, s));
  }
}

MonoTypePtr substitute(const MonoTypeSubst& s, const MonoType& mt) {
  if (isMonoSingular(mt)) {
    return clone(mt);
  } else {
    return switchOf(mt, substituteF(true, s));
  }
}

MonoTypes substitute(const MonoTypeSubst& s, const MonoTypes& ts) {
  MonoTypes r;
  for (const auto &t : ts) {
    r.push_back(substitute(s, t));
  }
  return r;
}

// introduce a quantifier for all free type variables
PolyTypePtr generalize(const QualTypePtr& qt) {
  // these are the free types
  NameSet fnames = tvarNames(qt);

  // [(v, TGen i) | (v, i) <- zip vnames [0..]]
  MonoTypeSubst s;
  int i = 0;
  for (const auto &fname : fnames) {
    s[fname] = TGen::make(i);
    ++i;
  }

  return std::make_shared<PolyType>(fnames.size(), substitute(s, qt));
}

// simplify ugly generated variable names
TVName canonicalName(int v) {
  if (v >= 26) {
    return "t" + str::from(v - 26);
  } else {
    static const char cs[] = "abcdefghijklmnopqrstuvwxyz";
    return TVName(1, cs[v]);
  }
}

// The i-th of the names (in their order) is renamed to the i-th canonical name.
// A canonical name can itself be one of the names -- a type description read
// from a file or from a network peer chooses its own names -- so this renaming
// has to be applied in ONE simultaneous step (substituteStep, as the
// simplifyVarNames functions do), never to its fixed point with substitute():
// with 'c' renamed 'b' and 'b' renamed 'a', the fixed point takes both to 'a'
// ('{x:b, y:c, z:d}' printed as '{x:a, y:a, z:a}'), and it follows a run of such
// names ('t3' to 't2' to 't1' ...) once per name, from each name on it.
//
// Names that are already the first canonical names are left as they are, so
// that simplifying a simplified type changes nothing (the names sort as text,
// with 't10' before 't2', where the canonical names count).
MonoTypeSubst canonicalNameSubst(const NameSet& ns) {
  MonoTypeSubst r;

  bool canonical = true;
  for (size_t i = 0; canonical && i < ns.size(); ++i) {
    canonical = ns.find(canonicalName(static_cast<int>(i))) != ns.end();
  }
  if (canonical) {
    return r;
  }

  int v = 0;
  for (const auto &n : ns) {
    TVName cn = canonicalName(v);
    if (n != cn) {
      r[n] = TVar::make(cn);
    }
    ++v;
  }
  return r;
}

QualTypePtr   simplifyVarNames(const PolyType&      t) { return simplifyVarNames(t.instantiate()); }
QualTypePtr   simplifyVarNames(const PolyTypePtr&   t) { return simplifyVarNames(*t); }
ConstraintPtr simplifyVarNames(const Constraint&    c) { return simplifyVarNames(std::make_shared<Constraint>(c)); }
ConstraintPtr simplifyVarNames(const ConstraintPtr& c) { return substituteStep(canonicalNameSubst(tvarNames(c)), c); }
QualTypePtr   simplifyVarNames(const QualType&      t) { return simplifyVarNames(std::make_shared<QualType>(t.constraints(), t.monoType())); }
QualTypePtr   simplifyVarNames(const QualTypePtr&   t) { return substituteStep(canonicalNameSubst(tvarNames(t)), t); }
MonoTypePtr   simplifyVarNames(const MonoType&      t) { return substituteStep(canonicalNameSubst(tvarNames(t)), t); }
MonoTypePtr   simplifyVarNames(const MonoTypePtr&   t) { return substituteStep(canonicalNameSubst(tvarNames(t)), t); }

MonoTypes simplifyVarNames(const MonoTypes& mts) {
  return substituteStep(canonicalNameSubst(tvarNames(mts)), mts);
}

// reduce types to their ultimate primitive representation
// type-level application is untyped, so a type description can describe a reduction
// with no normal form (the type-level reading of '(\x.x x) (\x.x x)'). Type
// descriptions are read from files and from network peers, so reduction is bounded
// and the type rejected, rather than reduced until the stack runs out.
static const size_t maxRepTypeSteps = 1000;

// a reduction recurs into the function position of an application, and substitutes
// into the body of the function it finds there, and both are still on the stack if
// what the substitution builds is laid out (a record is laid out as it is
// constructed) -- a layout that starts reductions of its own, each with a fresh
// step budget. So that a layout that unfolds without end can't stack up a whole
// reduction's worth of frames at each of its levels before the layout bound is
// reached, the frames live at once are bounded across all of the reductions on the
// stack: a level per call into a function position, and the depth of the terms
// being substituted for as long as the substitution runs -- the body and the
// deepest argument, whichever arguments the body uses, and on top of those each
// argument that is reached from inside another one, while it is substituted
// into (an argument can name another of the function's variables, and is then
// walked under the argument that named it, so these add up: see
// expansionNesting).
//
// The bound leaves room for a whole step budget of calls together with a
// substitution into terms twice as deep as the decoder accepts, while a reduction
// nested under the layout of another one finds only what the outer one left.
static const unsigned int maxReductionNesting = maxRepTypeSteps + 2 * maxDecodeNesting;

static thread_local unsigned int reductionNestingDepth = 0;

// a bounded number of steps can still take unbounded time: each substitution walks
// the term it substitutes into, and the term can double at every step while the
// type stays small (the type-level reading of '(\x.x x) t', with 't' applying
// it again, shares the doubled term rather than copying it). So the work of a
// reduction's substitutions is bounded as well (maxReductionWork, in type.H):
// the nodes they visit, what a visit copies that the description sizes -- the
// names in a node, the text of an embedded expression, the entries of the
// substitution (see substituteF) -- and each look at a type in the body and the
// arguments, which are measured before a substitution starts (see
// applyTypeFnWithinBounds).
//
// The budget is shared by the reductions nested under one, as the nesting above
// is; by all of the reductions that decoding one type description makes; and by
// all of the reductions that one layout or one translation to LLVM types makes
// one after another (TypeReductionWork, in type.H).
static thread_local size_t* reductionWork = nullptr;

static thread_local ReductionWorkStats reductionWorkCharged = {0, 0};

ReductionWorkStats reductionWorkStats() {
  return reductionWorkCharged;
}

// the budgets of the outermost decode, layout, translation or reduction on this
// thread, while it runs
TypeReductionWork::TypeReductionWork() :
  work(maxReductionWork), typeVarSetBytes(maxTypeVarSetBytes),
  outermostWork(reductionWork == nullptr), outermostTypeVarSets(typeVarSetBudget == nullptr)
{
  if (this->outermostWork) {
    reductionWork = &this->work;
  }
  // (what is built is bounded along with what is visited)
  if (this->outermostTypeVarSets) {
    typeVarSetBudget = &this->typeVarSetBytes;
  }
}

TypeReductionWork::~TypeReductionWork() {
  if (this->outermostTypeVarSets) {
    typeVarSetBudget = nullptr;

    typeVarSetsBuilt.maxBytesCharged = std::max(typeVarSetsBuilt.maxBytesCharged, maxTypeVarSetBytes - this->typeVarSetBytes);
  }
  if (this->outermostWork) {
    reductionWork = nullptr;

    reductionWorkCharged.lastCharged = maxReductionWork - this->work;
    reductionWorkCharged.maxCharged  = std::max(reductionWorkCharged.maxCharged, reductionWorkCharged.lastCharged);
  }
}

// (see abandonThreadWork, in lang/threadwork.H)
void abandonTypeWork(AbandonedThreadWork* was) {
  was->reductionWork    = reductionWork != nullptr;
  was->typeVarSets      = typeVarSetBudget != nullptr;
  was->reductionNesting = reductionNestingDepth;
  was->layoutNesting    = layoutNestingDepth;

  reductionWork         = nullptr;
  typeVarSetBudget      = nullptr;
  reductionNestingDepth = 0;
  layoutNestingDepth    = 0;
}

[[noreturn]] static void throwReductionWorkExhausted(const MonoType* app) {
  throw std::runtime_error(
    "Type-level reduction visits more than " + str::from(maxReductionWork) + " nodes (counting the names copied at each), "
    "with the reductions that share its budget (a type-level application whose term grows at each step?): " + showBounded(app)
  );
}

MonoTypePtr applyTypeFnWithinBounds(const TAbs* tf, const MonoTypes& args, const MonoType* app, bool transitive) {
  if (tf == nullptr || app == nullptr) {
    throw std::runtime_error("Internal error: a type function applied without the function or the application it is applied in");
  }

  // a mono-singular body is what it reduces to
  if (isMonoSingular(tf->body())) {
    return tf->body();
  }

  // (a caller with no budgets of its own gets them for this step: repTypeStep,
  // and a translation to LLVM types)
  TypeReductionWork budgets;

  // The body and the arguments are measured here, before the substitution has
  // stacked up the frames that the measure is there to bound (measuring recurs
  // as well). That looks at every type in the body, and in every argument
  // whether or not the body uses it, and looks again at a type for each type
  // that holds it (typeTermMeasure::walked): work like any other. Uncounted,
  // an argument that a function ignores could be measured for nothing once
  // for each of many applications that it is handed on to; and counted by its
  // distinct types alone, a wide argument (a record of 10,000 ints is two of
  // those) could be, at the cost of its width each time.
  //
  // The measure has been taken by the time it is charged for, so a reduction
  // can do that much more than its budget before it is refused: one walk of
  // the function and arguments of the application it is refused at.
  typeTermMeasure term(1);
  const unsigned int argsDepth = transitive ? term.deepest(args) : 0;
  const unsigned int bodyDepth = term.depth(tf->body());
  if (*reductionWork < term.walked()) {
    throwReductionWorkExhausted(app);
  }
  *reductionWork -= term.walked();

  // The substitution recurs as deep as the body, and from each variable in it
  // as deep as what replaces the variable: the body and the deepest argument
  // are counted for as long as the substitution runs, whichever arguments it
  // comes to. An argument that is reached from inside another one is counted
  // on top of that as it is reached (expansionNesting), so what is counted is
  // never less than the frames that are live.
  expansionNesting expansions{&reductionNestingDepth, maxReductionNesting, "Type-level reduction", app, &term};
  nestingGuard substituting(&reductionNestingDepth, maxReductionNesting, "Type-level reduction", app, bodyDepth + argsDepth);

  try {
    const MonoTypeSubst s = substitution(tf->args(), args);
    return switchOf(tf->body(), substituteF(transitive, s, reductionWork, &expansions));
  } catch (const substitutionWorkExhausted&) {
    throwReductionWorkExhausted(app);
  }
}

// the step budget is shared with the reduction of the applied type function, so that
// the whole reduction is bounded rather than each nested one starting over
static MonoTypePtr repTypeWithin(const MonoTypePtr& ty, size_t* steps) {
  nestingGuard nesting(&reductionNestingDepth, maxReductionNesting, "Type-level reduction", ty.get());

  MonoTypePtr t = ty;

  while (true) {
    if (*steps == 0) {
      throw std::runtime_error("Type-level application does not reduce: " + showBounded(ty));
    }
    --*steps;

    if (const Prim* pt = is<Prim>(t)) {
      if (pt->representation()) {
        t = pt->representation();
        continue;
      }
    } else if (const TApp* a = is<TApp>(t)) {
      if (const TAbs* tf = is<TAbs>(repTypeWithin(a->fn(), steps))) {
        t = applyTypeFnWithinBounds(tf, a->args(), ty.get());
        continue;
      }
    }
    return t;
  }
}

// memoized for the same reason alignment() is, and it is the reduction that
// dominates: laying out a record reduces each member's type, at every level of
// a nested description, and each of those reductions substitutes over the term
// it reduces.
//
// The memo does not weaken the bound above. A reduction that fails to reach a
// normal form throws with nothing memoized, and one that reduces to itself is
// over in one case-check, so only completed reductions to a different type are
// stored -- and re-serving one of those is what the memo is for. The work of one
// decode is bounded; a decode that runs out of budget may still have memoized
// the members it reduced before it did, so sending the same description again
// gets further. Each attempt is still bounded, which is what the budget is for.
MonoTypePtr repType(const MonoTypePtr& t) {
  if (t->repTypeMemo) {
    return t->repTypeMemo;
  }
  size_t steps = maxRepTypeSteps;
  TypeReductionWork work;
  MonoTypePtr r = repTypeWithin(t, &steps);
  if (r.get() != t.get()) {
    t->repTypeMemo = r;
  }
  return r;
}

// one step of unrolling the representation type
// (a step of an application is bounded as it is within repType, in its work, its
// nesting and the sets of type variable names it builds: this is asked of a type
// that the Data constraint is resolved for while types are inferred, and that
// can be a type that a data file described)
MonoTypePtr repTypeStep(const MonoTypePtr& t) {
  if (const Prim* pt = is<Prim>(t)) {
    if (pt->representation()) {
      return pt->representation();
    }
  } else if (const TApp* a = is<TApp>(t)) {
    if (const TAbs* tf = is<TAbs>(repType(a->fn()))) {
      return applyTypeFnWithinBounds(tf, a->args(), t.get());
    }
  }
  return t;
}

// compute the size of a monotype (in bytes)
using nat = unsigned int;
nat nadd(nat lhs, nat rhs) { return lhs + rhs; }
nat nmax(nat lhs, nat rhs) { return std::max<nat>(lhs, rhs); }

class sizeOfF : public switchType<nat> {
public:
  nat with(const Prim* v) const override {
    if (v->representation()) {
      return r(v->representation());
    } else {
      return withPrim(v->name());
    }
  }

  nat with(const OpaquePtr*  v) const override { return v->storedContiguously() ? v->size() : sizeof(void*); }
  [[noreturn]] nat with(const TVar*       v) const override { throw type_has_no_size("Can't determine size of type variable '" + v->name() + "'"); }
  [[noreturn]] nat with(const TGen*       v) const override { throw type_has_no_size("Can't determine size of polytype argument #" + str::from(v->id())); }
  nat with(const FixedArray* v) const override {
    // the length is part of a type description that can be read from a file or
    // handed over by an untrusted peer, and the size is returned as a 'nat', so
    // a length that cannot describe a value in memory has to be rejected rather
    // than multiplied out into a wrapped-around answer
    //
    // (a length that is not a number yet is not that: the array has no size
    // until it is)
    if (is<TLong>(v->length()) == nullptr) {
      throw type_has_no_size("Can't determine size of array from non-fixed length: " + showBounded(v->length()));
    }
    const long len = v->requireLength();
    if (len < 0) {
      throw std::runtime_error("Can't determine size of array of negative length: " + showBounded(v));
    }

    const nat esz = r(v->type());
    if (esz != 0 && static_cast<unsigned long>(len) > (std::numeric_limits<nat>::max() / esz)) {
      throw std::runtime_error("Array size exceeds the maximum representable type size: " + showBounded(v));
    }
    return static_cast<nat>(esz * static_cast<unsigned long>(len));
  }
  nat with(const Array*       ) const override { return sizeof(void*); }
  nat with(const Variant*    v) const override { return rv(v); }
  nat with(const Record*     v) const override { return rv(v); }
  nat with(const Func*        ) const override { return sizeof(void*); }
  nat with(const Exists*      ) const override { return sizeof(void*); }
  nat with(const Recursive*   ) const override { return sizeof(void*); }

  [[noreturn]] nat with(const TAbs* v) const override {
    throw type_has_no_size("Can't determine size of type abstraction: " + showBounded(v));
  }

  nat with(const TApp* v) const override {
    // the applications a size is decided by, before any arguments: for the named
    // type constructors below the size doesn't depend on the arguments, so a
    // curried application is sized by its head, but anything else is sized by
    // what the whole application reduces to
    const TApp* whole = v;

    // uncurry type function applications
    while (const TApp* lv = is<TApp>(v->fn())) {
      v = lv;
    }

    // TODO: replace this with TApp/TFn application
    if (const Prim* f = is<Prim>(v->fn())) {
      if (f->name() == "->") {
        return sizeof(void*);
      } else if (f->name() == "closure") {
        return sizeof(void*);
      } else if (f->name() == "[]") {
        return sizeof(void*);
      } else if (f->name() == "list") {
        return sizeof(void*);
      } else if (f->name() == "fseq") {
        return sizeof(long);
      } else if (f->name() == "lseq") {
        return sizeof(void*);
      } else if (f->name() == "file") {
        return sizeof(long);
      } else if (f->name() == "process") {
        return sizeof(long);
      } else if (f->name() == "connection") {
        return 0;
      } else if (f->name() == "quote") {
        return 0;
      } else if (f->name() == "promise") {
        return sizeof(long);
      }
    }

    // reduce the whole application (as alignment() does) to a normal form first:
    // recurring on a single reduction step would not terminate for an application
    // that has no normal form, and reducing only the innermost application would
    // drop the arguments of the ones around it -- '(k char) long' with
    // 'k = \x.\y.{a:y}' was sized as '\y.{a:y}', which has no size
    MonoTypePtr app = clone(whole);
    MonoTypePtr rty = repType(app);
    if (rty != app) {
      return r(rty);
    }

    // the head can still reduce to an application that isn't an abstraction, a
    // named type constructor applied to some of its arguments -- '(k int) long'
    // with 'k = \x.(-> x)' -- and that is sized by its own head
    MonoTypePtr hd = repType(whole->fn());
    if (hd != whole->fn()) {
      return r(tapp(hd, whole->args()));
    }
    throw type_has_no_size("Can't determine size of monotype: " + showBounded(whole));
  }

  // type-level values/expressions have no runtime content (they're equivalent to unit)
  nat with(const TString* ) const override { return 0; }
  nat with(const TLong*   ) const override { return 0; }
  nat with(const TExpr*   ) const override { return 0; }
private:
  nat withPrim(const std::string& pn) const {
    if (pn == "unit") {
      return 0;
    } else if (pn == "bool") {
      return 1;
    } else if (pn == "char") {
      return 1;
    } else if (pn == "byte") {
      return 1;
    } else if (pn == "short") {
      return sizeof(short);
    } else if (pn == "int") {
      return sizeof(int);
    } else if (pn == "long") {
      return sizeof(long);
    } else if (pn == "int128") {
      return sizeof(int128_t);
    } else if (pn == "float") {
      return sizeof(float);
    } else if (pn == "double") {
      return sizeof(double);
    } else if (pn == "void") {
      return 0; // <-- this should be harmless since you can't make one of these anyway
    } else {
      throw type_has_no_size("Can't determine size of unknown primitive type: " + pn);
    }
  }

  unsigned int r(const MonoTypePtr& t) const {
    if (t->memorySize == static_cast<unsigned int>(-1)) {
      layoutNesting nesting(t);
      t->memorySize = switchOf(t, *this);
    }
    return t->memorySize;
  }

  unsigned int rv(const Record* t) const {
    if (t->memorySize == static_cast<unsigned int>(-1)) {
      t->memorySize = t->size();
    }
    return t->memorySize;
  }

  unsigned int rv(const Variant* t) const {
    if (t->memorySize == static_cast<unsigned int>(-1)) {
      t->memorySize = t->size();
    }
    return t->memorySize;
  }
};

unsigned int sizeOf(const MonoTypePtr& mt) {
  if (mt->memorySize == static_cast<unsigned int>(-1)) {
    // (one budget for the reductions of the whole layout: see maxReductionWork)
    TypeReductionWork work;
    layoutNesting nesting(mt);
    mt->memorySize = switchOf(mt, sizeOfF());
  }
  return mt->memorySize;
}

bool isPrimName(const std::string& tn) {
  static const char* prims[] = {
    /* ::: Set */
    "unit", "void", "bool", "char", "byte", "short", "int", "long", "int128", "float", "double",

    /* ::: Set -> Set */
    "[]", "list", "lseq", "process", "quote", "promise", "connection", "wpipe", "rpipe",

    /* ::: Set -> Set -> Set */
    "->", "closure", "fseq", "file"
  };
  
  for (const auto &prim : prims) {
    if (tn == prim) {
      return true;
    }
  }
  return false;
}

MonoTypePtr unroll(const MonoTypePtr& rty) {
  if (const Recursive* x = is<Recursive>(rty)) {
    MonoTypeSubst s;
    s[x->recTypeName()] = rty;
    return substituteStep(s, x->recType());
  } else {
    throw std::runtime_error("Can't unroll non-recursive type: " + showBounded(rty));
  }
}

#define ntdbthrow(x, ti) \
   throw std::runtime_error("Internal compiler error, " x " on null type db for '" + str::demangle((ti).name()) + "'.")

MonoTypePtr nulltypedb::defineNamedType(const std::string&, const str::seq&, const MonoTypePtr& ty) { return ty; }
bool        nulltypedb::isTypeName(const std::string&) const { return false; }
[[noreturn]] MonoTypePtr nulltypedb::namedTypeRepresentation(const std::string&) const {throw std::runtime_error("Can't unalias types in a null type database"); }
[[noreturn]] void        nulltypedb::defineTypeAlias(const std::string&, const str::seq&, const MonoTypePtr&) { throw std::runtime_error("Can't define transparent type aliases through a null type database."); }
bool        nulltypedb::isTypeAliasName(const std::string&) const { return false; }
MonoTypePtr nulltypedb::replaceTypeAliases(const MonoTypePtr& ty) const { return ty; }
[[noreturn]] PolyTypePtr nulltypedb::opaquePtrPolyType(const std::type_info& ti, unsigned int, bool) { ntdbthrow("opaquePtrPolyType", ti); }
[[noreturn]] MonoTypePtr nulltypedb::opaquePtrMonoType(const std::type_info& ti, unsigned int, bool) { ntdbthrow("opaquePtrMonoType", ti); }
PolyTypePtr nulltypedb::generalize(const MonoTypePtr& mt) const { return polytype(mt); }
nulltypedb nulltdb;

bool isMonotype(const QualTypePtr& qt) {
  return qt->constraints().empty();
}

bool isMonotype(const PolyTypePtr& pt) {
  return pt->typeVariables() == 0 && isMonotype(pt->qualtype());
}

MonoTypePtr requireMonotype(const QualTypePtr& qt) {
  if (isMonotype(qt)) {
    return qt->monoType();
  } else {
    throw std::runtime_error("Required monotype but encountered qualified type: " + show(qt));
  }
}

MonoTypePtr requireMonotype(const PolyTypePtr& pt) {
  if (isMonotype(pt)) {
    return requireMonotype(pt->instantiate());
  } else {
    throw std::runtime_error("Required monotype but encountered polymorphic type: " + show(pt));
  }
}

MonoTypes requireMonotype(const PolyTypes& pts) {
  MonoTypes r;
  for (const auto &pt : pts) {
    r.push_back(requireMonotype(pt));
  }
  return r;
}

// project out of existential types
//
// A value of a hidden type is stored in place and passed by reference, as a fixed
// array is, and nothing may be assumed about its size. The stand-in for a hidden
// type in a layout is therefore an array of one char.
static MonoTypePtr hiddenTypeRepresentation() {
  return arrayty(primty("char"), 1);
}

MonoTypePtr openedType(const Exists* ety, const MonoTypePtr& hiddenTy) {
  MonoTypeSubst s;
  s[ety->absTypeName()] = hiddenTy;
  return substitute(s, ety->absType());
}

MonoTypePtr unpackedType(const Exists* ety) {
  return openedType(ety, hiddenTypeRepresentation());
}

// the type that one 'unpack' gives to what its package hides: a type with a name
// that nothing else has (and that can't be written), so that it unifies only with
// itself, and with the representation of the stand-in, so that it is compiled as
// the stand-in is
static const char hiddenTypePrefix[] = ".hidden.";

MonoTypePtr freshHiddenType(const Exists* ety) {
  return Prim::make(hiddenTypePrefix + ety->absTypeName() + freshName(), hiddenTypeRepresentation());
}

bool isHiddenType(const Prim* p) {
  return p->representation() && p->name().compare(0, sizeof(hiddenTypePrefix) - 1, hiddenTypePrefix) == 0;
}

MonoTypePtr unpackedType(const MonoTypePtr& mty) {
  if (const Exists* ety = is<Exists>(mty)) {
    return unpackedType(ety);
  } else {
    return mty;
  }
}

QualTypePtr unpackedType(const QualTypePtr& qty) {
  return qualtype(qty->constraints(), unpackedType(qty->monoType()));
}

// support an efficient binary codec for type descriptions
using bytes = std::vector<unsigned char>;

void write(bool b,               bytes* out) { out->push_back(b ? 0x01 : 0x00); }
void write(char c,               bytes* out) { out->push_back(c); }
void write(unsigned char c,      bytes* out) { out->push_back(c); }
void write(int x,                bytes* out) { out->insert(out->end(), reinterpret_cast<unsigned char*>(&x), reinterpret_cast<unsigned char*>(&x) + sizeof(x)); }
void write(long x,               bytes* out) { out->insert(out->end(), reinterpret_cast<unsigned char*>(&x), reinterpret_cast<unsigned char*>(&x) + sizeof(x)); }
void write(size_t x,             bytes* out) { out->insert(out->end(), reinterpret_cast<unsigned char*>(&x), reinterpret_cast<unsigned char*>(&x) + sizeof(x)); }
void write(unsigned int x,       bytes* out) { out->insert(out->end(), reinterpret_cast<unsigned char*>(&x), reinterpret_cast<unsigned char*>(&x) + sizeof(x)); }
void write(const std::string& s, bytes* out) { write(s.size(), out); out->insert(out->end(), s.begin(), s.end()); }

template <typename T>
  void write(const std::vector<T>& xs, bytes* out) {
    size_t n = xs.size();
    write(n, out);
    for (size_t i = 0; i < n; ++i) {
      write(xs[i], out);
    }
  }

// the type decoders below consume a byte buffer that may be malformed or
// truncated (it can originate from a file or an untrusted network peer), so
// every read must confirm the requested span is present before touching it --
// checked overflow-safely, since 'in.size() - *n' underflows once the cursor
// has been advanced past the end.
static void ensureAvail(const bytes& in, unsigned int n, size_t sz) {
  if (n > in.size() || (in.size() - n) < sz) {
    throw std::runtime_error(
      "Encoded type information is truncated (need " + str::from(sz) +
      " bytes at offset " + str::from(n) + " but only " + str::from(in.size()) + " available)");
  }
}

template <typename T>
  struct readF {
    static T read(const bytes& in, unsigned int* n) {
      ensureAvail(in, *n, sizeof(T));
      T r;
      std::memcpy(&r, &in[*n], sizeof(T));
      *n += sizeof(T);
      return r;
    }
  };

template <>
  struct readF<bool> {
    static bool read(const bytes& in, unsigned int* n) {
      return readF<unsigned char>::read(in, n) != 0;
    }
  };

template <>
  struct readF<std::string> {
    static std::string read(const bytes& in, unsigned int* n) {
      size_t sz = readF<size_t>::read(in, n);
      ensureAvail(in, *n, sz);
      std::string r(reinterpret_cast<const char*>(&(in[*n])), sz);
      *n += sz;
      return r;
    }
  };

template <typename T>
  struct readF<std::vector<T>> {
    static std::vector<T> read(const bytes& in, unsigned int* n) {
      std::vector<T> rs;
      size_t sz = readF<size_t>::read(in, n);
      for (size_t i = 0; i < sz; ++i) {
        rs.push_back(readF<T>::read(in, n));
      }
      return rs;
    }
  };

template <typename T>
  T read(const bytes& in, unsigned int* n) {
    return readF<T>::read(in, n);
  }

#define TCODE_PRIM      ((char)0)
#define TCODE_OPAQUEPTR ((char)1)
#define TCODE_TGEN      ((char)2)
#define TCODE_TVAR      ((char)3)
#define TCODE_FIXEDARR  ((char)4)
#define TCODE_ARR       ((char)5)
#define TCODE_VARIANT   ((char)6)
#define TCODE_RECORD    ((char)7)
#define TCODE_FUNC      ((char)8)
#define TCODE_EXISTS    ((char)9)
#define TCODE_TSTRING   ((char)10)
#define TCODE_TLONG     ((char)11)

class encodeMonoTypeF : public switchType<UnitV> {
public:
  encodeMonoTypeF(bytes* out) : out(out) { }

  UnitV with(const Prim* v) const override {
    write(Prim::type_case_id, this->out);
    write(v->name(),          this->out);
    if (v->representation()) {
      write(true, this->out);
      switchOf(v->representation(), *this);
    } else {
      write(false, this->out);
    }
    return unitv;
  }

  UnitV with(const OpaquePtr* v) const override {
    write(OpaquePtr::type_case_id, this->out);
    write(v->name(),               this->out);
    write(v->size(),               this->out);
    write(v->storedContiguously(), this->out);
    return unitv;
  }

  UnitV with(const TGen* v) const override {
    write(TGen::type_case_id, this->out);
    write(v->id(),            this->out);
    return unitv;
  }

  UnitV with(const TVar* v) const override {
    write(TVar::type_case_id, this->out);
    write(v->name(),          this->out);
    return unitv;
  }

  UnitV with(const TAbs* v) const override {
    write(TAbs::type_case_id, this->out);
    write(v->args(), this->out);
    switchOf(v->body(), *this);
    return unitv;
  }

  UnitV with(const TApp* v) const override {
    write(TApp::type_case_id, this->out);

    switchOf(v->fn(), *this);
    write(v->args().size(), this->out);
    for (const auto& arg : v->args()) {
      switchOf(arg, *this);
    }
    return unitv;
  }

  UnitV with(const FixedArray* v) const override {
    write(FixedArray::type_case_id, this->out);

    switchOf(v->type(),   *this);
    switchOf(v->length(), *this);
    return unitv;
  }

  UnitV with(const Array* v) const override {
    write(Array::type_case_id, this->out);

    switchOf(v->type(), *this);
    return unitv;
  }

  UnitV with(const Variant* v) const override {
    write(Variant::type_case_id, this->out);

    const Variant::Members& ms = v->members();
    write(ms.size(), this->out);

    for (const auto &m : ms) {
      write(m.selector, this->out);
      write(m.id,       this->out);

      switchOf(m.type, *this);
    }

    return unitv;
  }

  UnitV with(const Record* v) const override {
    write(Record::type_case_id, this->out);

    const Record::Members& ms = v->members();
    write(ms.size(), this->out);

    for (const auto &m : ms) {
      write(m.field,  this->out);
      write(m.offset, this->out);

      switchOf(m.type, *this);
    }

    return unitv;
  }

  UnitV with(const Func* v) const override {
    write(Func::type_case_id, this->out);
    switchOf(v->argument(), *this);
    switchOf(v->result(),   *this);
    return unitv;
  }

  UnitV with(const Exists* v) const override {
    write(Exists::type_case_id, this->out);
    write(v->absTypeName(),     this->out);

    switchOf(v->absType(), *this);
    return unitv;
  }

  UnitV with(const Recursive* v) const override {
    write(Recursive::type_case_id, this->out);
    write(v->recTypeName(),        this->out);

    switchOf(v->recType(), *this);
    return unitv;
  }

  UnitV with(const TString* v) const override {
    write(TString::type_case_id, this->out);
    write(v->value(),            this->out);
    return unitv;
  }

  UnitV with(const TLong* v) const override {
    write(TLong::type_case_id, this->out);
    write(v->value(),          this->out);
    return unitv;
  }

  UnitV with(const TExpr* v) const override {
    write(TExpr::type_case_id, this->out);
    std::vector<uint8_t> ebs;
    encode(stripAssumpHead(v->expr()), &ebs);
    write(ebs, this->out);
    return unitv;
  }
private:
  bytes* out;
};

void encode(const MonoTypePtr& mt, std::vector<unsigned char>* out) {
  switchOf(mt, encodeMonoTypeF(out));
}

void encode(const QualTypePtr& qty, std::vector<unsigned char>* out) {
  if (isMonotype(qty)) {
    write(static_cast<size_t>(0), out);
    encode(qty->monoType(), out);
  } else {
    throw std::runtime_error("Qualified type serialization, NYI\n\t" + show(qty));
  }
}

MonoTypePtr decodeFrom(const bytes& in, unsigned int* n, bool applied = false);

// the layout of a built-in type is decided by its name -- by sizeOfF above and by
// translateTypeF (eval/ctype.C), which don't go by name for the same set of type
// constructors -- so a description that gives one of them a representation of its
// own describes two layouts: what is allocated for it by name is then loaded and
// stored by representation (or the reverse). Type descriptions are read from files
// and from network peers, so such a description is rejected here, where it is read.
//
// Only two of these types are ever written with a representation, and it is the one
// that their name already stands for: a file reference is a type function to 'long'
// (fileRefTy) and a stored sequence is a type function to a file reference
// (storedStreamOf).
//
// Three types that the prelude defines are held to the same rule, because the
// instances that are found for them by name cast a value to what the prelude says
// it is, whatever the description that came with it says:
//  * 'vector' is how a std::vector is lifted (liftVector, lang/tylift.H). It is laid
//    out as the bytes of the object itself -- its begin and end pointers -- and its
//    Array instance (boot/amapping.hob) follows them. Such a value only means
//    something in the process that lifted it, but a description decoded here comes
//    from a file or a peer together with the bytes that it lays out, so a
//    description that lays out a 'vector' at all is refused. (Named without a
//    representation it has no size, and no value of it is read.)
//  * 'bitvec' (boot/farrfilt.hob) is an array of bytes, and is used as one.
//  * 'darray' (boot/storage.hob, and darrayty in db/file.C) is a type function to an
//    array of its argument, and 'Array (darray a) a' casts a value to an array of
//    the argument whatever the function's body says its elements are. The prelude
//    writes the body as an array of the argument's name, which is an array of the
//    argument however the function comes to be applied. darrayty used to write it
//    as an array of the element type itself, applied to the same type, and a file
//    that unsafeDefineDArray wrote has that form in it, so it is accepted only
//    where it is applied
//    ('applied'), and decodeTApp then checks what it is applied to and reads it as
//    the prelude's form (validDArrayApplication).
//  * 'penum' (boot/show.hob; lifted enums in lang/tylift.H and reflect.H) is a
//    type function to its first argument, a number, and its second argument is
//    the variant of constructors without payloads that the number is the ID
//    of. 'UnpackEnum (penum t v) v' casts a value to the first and what it
//    converts that to, to the second, and penumShow (eval/func.C) compares the
//    value with the second's IDs. So it is accepted only where it is applied,
//    to such a number and such a variant (validPEnumApplication).
//  * 'cseq' (boot/zstorage.hob; cfregion.H) is a type function of three arguments
//    to a file reference, and its instances cast a value to the reference it is.
//
// The other named types of the prelude ('carray', 'mseq', 'slmap') are not held to
// what the prelude says: their instances get to a value's fields through its
// representation, so they are checked against whatever a description says it is.
static const Array* darrayBody(const MonoTypePtr& hrep) {
  const TAbs* f = is<TAbs>(hrep);
  return (f != nullptr && f->args().size() == 1) ? is<Array>(f->body()) : nullptr;
}
static bool isTVarNamed(const MonoTypePtr& t, const std::string& vn) {
  const TVar* v = is<TVar>(t);
  return v != nullptr && v->name() == vn;
}

static bool validPrimRepresentation(const std::string& pname, const MonoTypePtr& hrep, bool applied) {
  if (pname == "fileref") {
    const TAbs* f = is<TAbs>(hrep);
    return f != nullptr && f->body() == primty("long");
  } else if (pname == "fseq") {
    const TAbs* f = is<TAbs>(hrep);
    return f != nullptr && isFileRef(f->body());
  } else if (pname == "vector") {
    return false;
  } else if (pname == "bitvec") {
    const Array* a = is<Array>(hrep);
    return a != nullptr && a->type() == primty("byte");
  } else if (pname == "darray") {
    const Array* a = darrayBody(hrep);
    return a != nullptr && (applied || isTVarNamed(a->type(), is<TAbs>(hrep)->args()[0]));
  } else if (pname == "penum") {
    const TAbs* f = is<TAbs>(hrep);
    return applied && f != nullptr && f->args().size() == 2 && f->args()[0] != f->args()[1] && isTVarNamed(f->body(), f->args()[0]);
  } else if (pname == "cseq") {
    const TAbs* f = is<TAbs>(hrep);
    return f != nullptr && f->args().size() == 3 && isFileRef(f->body());
  } else {
    return !isPrimName(pname);
  }
}

// the 'darray' of the prelude: a type function to an array of its argument's name,
// which is an array of whatever it is applied to, whatever that later becomes
static MonoTypePtr preludeDArrayFn() {
  return Prim::make("darray", TAbs::make(str::strings("a"), Array::make(TVar::make("a"))));
}

// what a 'darray' with a representation is applied to: one type, and its body has
// to reduce to an array of that type (see validPrimRepresentation)
//
// Written as an array of the element type itself (darrayty's old form), the body
// and the argument agree only as they were written: substitution, instantiation
// and the unifier (which takes the head of an application as a part like any
// other, so can apply it to something else) reach the argument and not the
// representation of a named type. So that form is not kept: decodeTApp reads it
// as the prelude's function applied to the same argument, which is what the
// instance casts a value to and can't come to disagree. (An array holds an opaque
// C++ type in its one normal form, so the argument is compared in that form.)
static bool validDArrayApplication(const Prim* fn, const MonoTypes& args) {
  const Array* a = darrayBody(fn->representation());
  if (a == nullptr || args.size() != 1) {
    return false;
  }
  const std::string& vn = is<TAbs>(fn->representation())->args()[0];
  if (isTVarNamed(a->type(), vn)) {
    return true;
  }
  return *a->type() == *normIfOpaquePtr(args[0]);
}

// what a 'penum' is applied to: the number that a value is, and the variant
// of the constructors that it may be the ID of (see validPrimRepresentation)
static bool validPEnumApplication(const MonoTypes& args) {
  if (args.size() != 2) {
    return false;
  }
  const Prim* n = is<Prim>(args[0]);
  if (n == nullptr || n->representation()) {
    return false;
  }
  static const char* numbers[] = { "bool", "char", "byte", "short", "int", "long" };
  bool isNumber = false;
  for (const char* number : numbers) {
    isNumber = isNumber || n->name() == number;
  }
  const Variant* v = is<Variant>(args[1]);
  if (!isNumber || v == nullptr || v->members().empty()) {
    return false;
  }
  for (const auto& m : v->members()) {
    const Prim* p = is<Prim>(m.type);
    if (p == nullptr || p->name() != "unit" || p->representation()) {
      return false;
    }
  }
  return true;
}

MonoTypePtr decodePrim(const bytes& in, unsigned int* n, bool applied) {
  std::string pname   = read<std::string>(in, n);
  bool        hasHRep = read<bool>(in, n);
  MonoTypePtr hrep    = hasHRep ? decodeFrom(in, n) : MonoTypePtr();

  if (hrep && !validPrimRepresentation(pname, hrep, applied)) {
    throw std::runtime_error("Decoded type description redefines the type '" + pname + "' with the representation: " + showBounded(hrep));
  }

  // special case decoding logic for old files that don't provide the representation for fileref types
  if (pname == "fileref" && !hrep) {
    return Prim::make(pname, tabs(str::strings("x"), Prim::make("long")));
  }

  // a 'darray' is read as the prelude writes it, whatever it calls its argument
  // (and where it is applied, decodeTApp does the same once it has checked it)
  if (pname == "darray" && hrep && !applied) {
    return preludeDArrayFn();
  }

  return Prim::make(pname, hrep);
}

MonoTypePtr decodeOpaquePtr(const bytes& in, unsigned int* n) {
  std::string  s  = read<std::string>(in, n);
  auto sz = read<unsigned int>(in, n);
  bool         sc = read<bool>(in, n);

  return OpaquePtr::make(s, sz, sc);
}

MonoTypePtr decodeTGen(const bytes& in, unsigned int* n) {
  int i = read<int>(in, n);

  return TGen::make(i);
}

MonoTypePtr decodeTAbs(const bytes& in, unsigned int* n) {
  str::seq    ns = read<str::seq>(in, n);
  MonoTypePtr b  = decodeFrom(in, n);

  return TAbs::make(ns, b);
}

MonoTypePtr decodeTApp(const bytes& in, unsigned int* n) {
  MonoTypePtr f = decodeFrom(in, n, true);

  MonoTypes args;
  auto sz = read<size_t>(in, n);
  for (size_t i = 0; i < sz; ++i) {
    args.push_back(decodeFrom(in, n));
  }

  if (const Prim* fn = is<Prim>(f)) {
    if (fn->name() == "penum" && fn->representation() && !validPEnumApplication(args)) {
      throw std::runtime_error("Decoded type description applies the type 'penum' to something other than a number and a variant of constructors without payloads");
    }
    if (fn->name() == "darray" && fn->representation()) {
      if (!validDArrayApplication(fn, args)) {
        throw std::runtime_error("Decoded type description applies the type 'darray' to something other than the element type of the array that it stands for");
      }
      // ('fn' is not used after this: it points into what 'f' held)
      f = preludeDArrayFn();
    }
  }

  return TApp::make(f, args);
}

MonoTypePtr decodeTVar(const bytes& in, unsigned int* n) {
  std::string v = read<std::string>(in, n);

  return TVar::make(v);
}

MonoTypePtr decodeFixedArr(const bytes& in, unsigned int* n) {
  MonoTypePtr ty  = decodeFrom(in, n);
  MonoTypePtr len = decodeFrom(in, n);

  // These bytes arrive before the peer is trusted -- a net REPL prepare()
  // sends a binary type description, and this is where it is read. A length
  // that cannot describe a value in memory is refused here, where it enters,
  // rather than left for whichever consumer happens to compute a size from
  // it first. sizeOf() rejects the same thing (type.C, "Can't determine size
  // of array of negative length"), but only once something asks for a
  // layout; a type that is merely decoded, shown or unified travels further
  // than that.
  //
  // Only the sign is checked. The magnitude is bounded where it has to be --
  // sizeOf refuses a length whose product with the element size is not
  // representable -- and any cap chosen here would be an arbitrary limit on
  // a type that may never be laid out at all.
  if (const TLong* l = is<TLong>(len)) {
    if (l->value() < 0) {
      throw std::runtime_error(
        "Fixed array length is negative in a decoded type description: " + str::from(l->value()));
    }
  }

  return FixedArray::make(ty, len);
}

MonoTypePtr decodeArr(const bytes& in, unsigned int* n) {
  MonoTypePtr ty = decodeFrom(in, n);

  return Array::make(ty);
}

// The members of a tuple, and the constructors of a sum, are named ".f0",
// ".f1", ... in the order they are laid out, and code that takes one apart
// counts on it: 'p=(h*t)' gives 'h' the type of the first member by position,
// while 'p.0' is the member *named* ".f0" (and likewise for the record of
// handlers that 'variantApp' takes, whose fields are named after a sum's
// constructors). Every tuple and sum made in this library is named that way,
// but a description read from a file or handed over by a peer names its
// members as it likes, and for '(.f1:a, .f0:b)' position and name disagree --
// one member is handled twice and the other never (a width summed for one
// member and bytes read into another, a handler that is never assigned and
// then called). So a description that uses these names at all has to use them
// in order, and one that doesn't is refused here, where the names enter,
// rather than left to each instance that walks a tuple.
//
// In a tuple, members hidden by deconstruction (".p...") may only lead, as they
// do in its tail: the tail of a tuple renumbers everything after its head, and
// would bring a hidden member found there back into view. And that renumbering
// is why the visible members of a tuple's tail count from 0 again
// ('tailRenumbers'). The tail of a sum keeps its constructors' numbers, so in a
// sum only the positional names are checked, each against the position it is at.
static bool isTupleMemberName(const std::string& n) {
  return n.size() > 2 && n[0] == '.' && n[1] == 'f' && n[2] >= '0' && n[2] <= '9';
}

static void requireTupleNamesInOrder(const str::seq& names, bool tailRenumbers) {
  if (std::none_of(names.begin(), names.end(), isTupleMemberName)) {
    return;
  }

  size_t hidden = 0;
  while (hidden < names.size() && isHiddenFieldName(names[hidden])) {
    ++hidden;
  }
  for (size_t i = hidden; i < names.size(); ++i) {
    // a sum lifted from C++ can label some constructors and leave the rest positional
    // ('|x:int, .f1:double|', liftVarCtors in tylift.H): the labelled ones have no order to
    // keep, and a positional one still has to be named for the position it is at
    if (!tailRenumbers && !isTupleMemberName(names[i])) {
      continue;
    }
    const std::string expected = ".f" + str::from(tailRenumbers ? i - hidden : i);
    if (names[i] != expected) {
      throw std::runtime_error(
        "Tuple or sum member '" + names[i] + "' is out of order in a decoded type description ('" + expected + "' expected)");
    }
  }
}

MonoTypePtr decodeVariant(const bytes& in, unsigned int* n) {
  Variant::Members ms;
  str::seq         names;

  // A variant value records which constructor made it by that constructor's
  // ID and nothing else, and whoever takes the value apart picks the payload
  // type by that ID (variantSplit takes the first constructor that has it).
  // The IDs here arrive with the rest of the description, before the peer is
  // trusted -- hog compiles a reader and a store function out of each
  // statement type a producer sends, and reads by position what it stores by
  // ID -- so an ID given to two constructors with different payloads is
  // refused here, where it enters: a value made by one of them would be taken
  // apart as the other. Source text has no way to say this (makeVarType
  // numbers the constructors, makePVarType refuses a repeated value).
  //
  // Constructors that share an ID and a payload type are two names for one
  // value, as in an enumeration with aliases, and are left alone.
  std::map<unsigned int, MonoTypePtr> payloads;

  auto c = read<size_t>(in, n);
  for (size_t i = 0; i < c; ++i) {
    std::string  ctor = read<std::string>(in, n);
    auto id   = read<unsigned int>(in, n);
    MonoTypePtr  ty   = decodeFrom(in, n);

    auto known = payloads.emplace(id, ty);
    if (!known.second && !(*known.first->second == *ty)) {
      throw std::runtime_error(
        "Variant constructor ID is shared by constructors with different payloads in a decoded type description: " + str::from(id));
    }

    names.push_back(ctor);
    ms.push_back(Variant::Member(ctor, ty, id));
  }
  requireTupleNamesInOrder(names, false);

  return Variant::make(ms);
}

MonoTypePtr decodeRecord(const bytes& in, unsigned int* n) {
  Record::Members ms;
  str::seq        names;

  auto c = read<size_t>(in, n);
  for (size_t i = 0; i < c; ++i) {
    std::string  field  = read<std::string>(in, n);
    auto offset = read<unsigned int>(in, n);
    MonoTypePtr  ty     = decodeFrom(in, n);

    names.push_back(field);
    ms.push_back(Record::Member(field, ty, offset));
  }
  requireTupleNamesInOrder(names, true);

  return Record::make(ms);
}

MonoTypePtr decodeFunc(const bytes& in, unsigned int* n) {
  MonoTypePtr aty = decodeFrom(in, n);
  MonoTypePtr rty = decodeFrom(in, n);

  return Func::make(aty, rty);
}

MonoTypePtr decodeExists(const bytes& in, unsigned int* n) {
  std::string tn  = read<std::string>(in, n);
  MonoTypePtr aty = decodeFrom(in, n);

  return Exists::make(tn, aty);
}

MonoTypePtr decodeRecursive(const bytes& in, unsigned int* n) {
  std::string tn  = read<std::string>(in, n);
  MonoTypePtr rty = decodeFrom(in, n);

  return Recursive::make(tn, rty);
}

MonoTypePtr decodeTString(const bytes& in, unsigned int* n) {
  return TString::make(read<std::string>(in, n));
}

MonoTypePtr decodeTLong(const bytes& in, unsigned int* n) {
  return TLong::make(read<long>(in, n));
}

// lets go of an expression one level at a time on the way out of a scope,
// however the scope is left (see releaseNesting)
namespace {
struct releasedOnExit {
  ExprPtr& e;
  explicit releasedOnExit(ExprPtr& e) : e(e) { }
  ~releasedOnExit() {
    try {
      releaseNesting(this->e);
    } catch (...) {
      // (out of memory for the list of levels: the expression's own destructor has it)
    }
  }
  releasedOnExit(const releasedOnExit&) = delete;
  releasedOnExit& operator=(const releasedOnExit&) = delete;
};
}

MonoTypePtr decodeTExpr(const bytes& in, unsigned int* n) {
  // the expression may hold types that hold expressions in turn (in an
  // assumption, or annotated on a node), each decoded through here, so this is
  // where that nesting is bounded
  decodeQuoteNesting quoteNesting;

  // (the expression's bytes are taken in one piece, not a byte at a time)
  auto esz = read<size_t>(in, n);
  ensureAvail(in, *n, esz);
  std::vector<uint8_t> ebs(in.begin() + *n, in.begin() + *n + static_cast<std::ptrdiff_t>(esz));
  *n += static_cast<unsigned int>(esz);

  // Once decoded, the expression is not left to its destructor here, which
  // recurs once per level of an expression that may be as deep as the decoder
  // allows -- whether this returns or throws. (That is not so of what a
  // decode that fails part-way had already built: the decoder lets go of that
  // itself as it unwinds, level by level of its own recursion.)
  ExprPtr e;
  releasedOnExit releaseDecoded(e);
  decode(ebs, &e);

  // An encoded expression can be annotated with a type at every node, and here
  // those are whatever the description says they are. None of that reaches
  // the type: TExpr::make identifies the expression by its structure and
  // keeps a copy of its own without annotations (as it does of an expression
  // that a program writes), so the type made here is the one that anybody
  // gets who writes this same expression, holding nothing that this
  // description chose besides. A type that the expression ascribes, 'e :: T',
  // is part of it and stays. It is typed where it is used, like a quoted one.
  return TExpr::make(e);
}

MonoTypePtr decodeFrom(const bytes& in, unsigned int* n, bool applied) {
  // every nested type is decoded through here, so this is where the nesting a
  // description describes is bounded
  decodeNesting nesting;

  switch (read<int>(in, n)) {
  case Prim::type_case_id:       return decodePrim(in, n, applied);
  case OpaquePtr::type_case_id:  return decodeOpaquePtr(in, n);
  case TVar::type_case_id:       return decodeTVar(in, n);
  case TGen::type_case_id:       return decodeTGen(in, n);
  case TAbs::type_case_id:       return decodeTAbs(in, n);
  case TApp::type_case_id:       return decodeTApp(in, n);
  case FixedArray::type_case_id: return decodeFixedArr(in, n);
  case Array::type_case_id:      return decodeArr(in, n);
  case Variant::type_case_id:    return decodeVariant(in, n);
  case Record::type_case_id:     return decodeRecord(in, n);
  case Func::type_case_id:       return decodeFunc(in, n);
  case Exists::type_case_id:     return decodeExists(in, n);
  case Recursive::type_case_id:  return decodeRecursive(in, n);
  case TString::type_case_id:    return decodeTString(in, n);
  case TLong::type_case_id:      return decodeTLong(in, n);
  case TExpr::type_case_id:      return decodeTExpr(in, n);

  default:
    throw std::runtime_error("Malformed monotype encoding");
  }
}

MonoTypePtr decode(const std::vector<unsigned char>& in) {
  // laying out each record and variant in a description reduces its members' types,
  // and those reductions share one work budget, so that a description with many
  // members that each reduce just within the budget is still bounded as a whole
  TypeReductionWork work;
  unsigned int n = 0;
  return decodeFrom(in, &n);
}

MonoTypePtr decode(const unsigned char* b, const unsigned char* e) {
  return decode(bytes(b, e));
}

void encode(const QualTypePtr& qty, std::ostream& out) {
  if (isMonotype(qty)) {
    encode(static_cast<size_t>(0), out);
    encode(qty->monoType(), out);
  } else {
    throw std::runtime_error("Qualified type serialization, NYI\n\t" + show(qty));
  }
}

void encode(const MonoTypePtr& mty, std::ostream& out) {
  std::vector<unsigned char> cs;
  encode(mty, &cs);
  encode(cs, out);
}

void decode(QualTypePtr* qty, std::istream& in) {
  size_t x = 0;
  decode(&x, in);

  MonoTypePtr mty;
  decode(&mty, in);

  *qty = qualtype(mty);
}

void decode(MonoTypePtr* mty, std::istream& in) {
  std::vector<unsigned char> cs;
  decode(&cs, in);

  if (cs.empty()) {
    throw std::runtime_error("Type data corrupted in source file");
  }

  *mty = decode(cs);
}

// open opaque type aliases not defined by this library
struct unaliasPrimTypesF : public switchTyFn {
  MonoTypePtr with(const Prim* t) const override {
    if (t->representation()) {
      // well this is awkward ...
      if (t->name() != "time" && t->name() != "datetime" && t->name() != "timespan") {
        return switchOf(t->representation(), *this);
      }
    }
    return clone(t);
  }
};

MonoTypePtr unalias(const MonoTypePtr& ty) {
  if (isMonoSingular(ty)) {
    return switchOf(ty, unaliasPrimTypesF());
  } else {
    if (ty->unaliasedType.get() == nullptr) {
      ty->unaliasedType = switchOf(ty, unaliasPrimTypesF());
    }
    return ty->unaliasedType;
  }
}

MonoTypePtr fileRefTy(const MonoTypePtr& ty, const MonoTypePtr& f) {
  return TApp::make(primty("fileref", tabs(str::strings("x", "f"), Prim::make("long"))), list(ty, f));
}

MonoTypePtr fileRefTy(const MonoTypePtr& ty) {
  return TApp::make(primty("fileref", tabs(str::strings("x"), Prim::make("long"))), list(ty));
}

}

