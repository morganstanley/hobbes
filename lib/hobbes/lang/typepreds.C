
#include <hobbes/lang/typepreds.H>
#include <hobbes/lang/expr.H>
#include <hobbes/lang/typeinf.H>

namespace hobbes {

void UnqualifierSet::add(const std::string& name, const UnqualifierPtr& uq) {
  if (this->uqs.find(name) != this->uqs.end()) {
    throw std::runtime_error("Redefinition of the '" + name + "' type predicate.");
  } else {
    this->uqs[name] = uq;

    // a class has its members from when it is made, so they are indexed here
    // (see lookup). Any other predicate may come to overload more names after
    // it is bound, as eliminators are added to it, and is asked each time.
    if (dynamic_cast<const TClass*>(uq.get()) != nullptr) {
      for (const auto& vn : uq->bindings()) {
        // (TEnv::bind refuses a class with a member that is bound already. If
        // two are added here all the same, the one found is the one that was:
        // the first in the order of their names)
        auto c = this->classOfMember.find(vn);
        if (c == this->classOfMember.end()) {
          this->classOfMember[vn] = ClassByName(name, uq);
        } else if (name < c->second.first) {
          c->second = ClassByName(name, uq);
        }
      }
    } else {
      this->nonClassUqs[name] = uq;
    }
  }
}

UnqualifierPtr UnqualifierSet::findUnqualifier(const std::string& name) {
  Unqualifiers::const_iterator uq = this->uqs.find(name);
  if (uq == this->uqs.end()) {
    throw std::runtime_error("Undefined predicate: " + name);
  } else {
    return uq->second;
  }
}

const UnqualifierSet::Unqualifiers& UnqualifierSet::unqualifiers() const {
  return this->uqs;
}

bool UnqualifierSet::refine(const TEnvPtr& tenv, const ConstraintPtr& cst, MonoTypeUnifier* u, Definitions* ds) {
  bool upd = false;
  Unqualifiers::const_iterator uq = this->uqs.find(cst->name());
  if (uq != this->uqs.end()) {
    upd |= uq->second->refine(tenv, cst, u, ds);
  }
  return upd;
}

bool UnqualifierSet::satisfied(const TEnvPtr& tenv, const ConstraintPtr& cst, Definitions* ds) const {
  auto uq = this->uqs.find(cst->name());
  if (uq == this->uqs.end()) {
    return false;
  } else {
    return uq->second->satisfied(tenv, cst, ds);
  }
}

bool UnqualifierSet::satisfiable(const TEnvPtr& tenv, const ConstraintPtr& cst, Definitions* ds) const {
  auto uq = this->uqs.find(cst->name());
  if (uq == this->uqs.end()) {
    return false;
  } else {
    return uq->second->satisfiable(tenv, cst, ds);
  }
}

void UnqualifierSet::explain(const TEnvPtr& tenv, const ConstraintPtr& cst, const ExprPtr& e, Definitions* ds, annmsgs* msgs) {
  auto uq = this->uqs.find(cst->name());
  if (uq != this->uqs.end()) {
    uq->second->explain(tenv, cst, e, ds, msgs);
  }
}

bool Unqualifier::batchable(const TEnvPtr&, const ConstraintPtr&, Definitions*) const {
  return false;
}

ExprPtr Unqualifier::unqualifyBatch(const TEnvPtr& tenv, const Constraints& csts, const ExprPtr& e, Definitions* ds) const {
  ExprPtr result = e;
  for (const auto& cst : csts) {
    result = unqualify(tenv, cst, result, ds);
  }
  return result;
}

ExprPtr UnqualifierSet::unqualify(const TEnvPtr& tenv, const ConstraintPtr& cst, const ExprPtr& e, Definitions* ds) const {
  auto uq = this->uqs.find(cst->name());
  if (uq == this->uqs.end()) {
    throw annotated_error(*e, "Unknown predicate '" + cst->name() + "' can't be unqualified.");
  } else {
    return uq->second->unqualify(tenv, cst, e, ds);
  }
}

// This is asked for every name that is not an ordinary binding, and again to
// decide that a new name is free, so it can't cost a step for each class there
// is: every generic definition is a class of its own ('.genc...', see
// definePrivateClass), and that includes the matcher made for each distinct
// regex literal in a text as it is read, whether or not the text is accepted.
// Asking each class in turn made reading N such literals quadratic in N, and
// every later read and compile in the same compiler slower for them.
//
// So the members of classes are found by name, and only the predicates that
// are not classes (a few dozen, however much has been compiled) are asked in
// turn. A class is asked before they are, where it used to be whichever came
// first by name; a name has one meaning unless a predicate is given an
// eliminator for a name that a class already has.
PolyTypePtr UnqualifierSet::lookup(const std::string& vn) const {
  auto c = this->classOfMember.find(vn);
  if (c != this->classOfMember.end()) {
    PolyTypePtr pt = c->second.second->lookup(vn);
    if (pt != PolyTypePtr()) {
      return pt;
    }
  }

  for (const auto &uq : this->nonClassUqs) {
    PolyTypePtr pt = uq.second->lookup(vn);
    if (pt != PolyTypePtr()) {
      return pt;
    }
  }
  return PolyTypePtr();
}

SymSet UnqualifierSet::bindings() const {
  SymSet r;
  for (const auto &uq : this->uqs) {
    SymSet qr = uq.second->bindings();
    r.insert(qr.begin(), qr.end());
  }
  return r;
}

FunDeps UnqualifierSet::dependencies(const ConstraintPtr& cst) const {
  auto uq = this->uqs.find(cst->name());
  if (uq == this->uqs.end()) {
    return FunDeps();
  } else {
    return uq->second->dependencies(cst);
  }
}

bool hasConstraint(const ConstraintPtr& c, const Constraints& cs) {
  Constraints r;
  for (const auto &ci : cs) {
    if (*c == *ci) {
      return true;
    }
  }
  return false;
}

bool hasConstraint(const ConstraintPtr& c, const QualTypePtr& qt) {
  return hasConstraint(c, qt->constraints());
}

Constraints removeConstraint(const ConstraintPtr& c, const Constraints& cs) {
  Constraints r;
  for (const auto &ci : cs) {
    if (!(*c == *ci)) {
      r.push_back(ci);
    }
  }
  return r;
}

QualTypePtr removeConstraint(const ConstraintPtr& c, const QualTypePtr& qt) {
  return qualtype(removeConstraint(c, qt->constraints()), qt->monoType());
}

// consistent with Constraint::operator==, which compares the arguments (types, so unique by address) and the name
size_t ConstraintHash::operator()(const ConstraintPtr& c) const {
  size_t h = c->arguments().size();
  for (const auto& a : c->arguments()) {
    h = (h * 1099511628211ULL) ^ std::hash<const MonoType*>()(a.get());
  }
  return h;
}

bool ConstraintEq::operator()(const ConstraintPtr& lhs, const ConstraintPtr& rhs) const {
  return *lhs == *rhs;
}

EliminatedConstraints::EliminatedConstraints(const Constraints& cs) : cs(cs.begin(), cs.end()) {
}

void EliminatedConstraints::insert(const ConstraintPtr& c) {
  this->cs.insert(c);
}

bool EliminatedConstraints::has(const ConstraintPtr& c) const {
  return this->cs.find(c) != this->cs.end();
}

bool EliminatedConstraints::hasAny(const QualTypePtr& qt) const {
  for (const auto& c : qt->constraints()) {
    if (has(c)) {
      return true;
    }
  }
  return false;
}

QualTypePtr removeConstraints(const EliminatedConstraints& cs, const QualTypePtr& qt) {
  Constraints r;
  for (const auto& c : qt->constraints()) {
    if (!cs.has(c)) {
      r.push_back(c);
    }
  }
  if (r.size() == qt->constraints().size()) {
    return qt;
  }
  return qualtype(r, qt->monoType());
}

}

