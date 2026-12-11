
#include <hobbes/lang/preds/typeof.H>
#include <hobbes/lang/preds/class.H>
#include <hobbes/lang/tyunqualify.H>
#include <atomic>

namespace hobbes {

std::string TypeofP::constraintName() {
  return "TypeOf";
}

static bool decodeTO(const ConstraintPtr& c, ExprPtr* e, MonoTypePtr* t) {
  if (c->arguments().size() == 2) {
    if (const TApp* etapp = is<TApp>(c->arguments()[0])) {
      if (const Prim* etan = is<Prim>(etapp->fn())) {
        if (etapp->args().size() == 1 && etan->name() == "quote") {
          if (const TExpr* te = is<TExpr>(etapp->args()[0])) {
            *e = te->expr();
            *t = c->arguments()[1];
            return true;
          }
        }
      }
    }
  }
  
  return false;
}

static std::atomic<size_t> typeofInferences(0);

static bool decideTO(const TEnvPtr& tenv, Definitions* ds, const ConstraintPtr& c, MonoTypePtr* t0, MonoTypePtr* t1) {
  ExprPtr e;
  if (!decodeTO(c, &e, t1)) {
    return false;
  }

  // The expression comes out of a type, where it is the same object for
  // everyone who quotes this expression: in another scope, in another program,
  // in another compiler in this process. So its type is not kept on it. A copy
  // is typed for this environment each time, and the answer is the type of
  // the expression here rather than wherever it was asked about first.
  ExprPtr te(e->clone());
  typeofInferences.fetch_add(1, std::memory_order_relaxed);
  *t0 = requireMonotype(unqualifyTypes(tenv, validateType(tenv, te, ds), ds)->type());
  return true;
}

size_t TypeofP::inferences() { return typeofInferences.load(std::memory_order_relaxed); }

bool TypeofP::refine(const TEnvPtr& tenv, const ConstraintPtr& cst, MonoTypeUnifier* u, Definitions* ds) {
  MonoTypePtr t0, t1;

  size_t z = u->size();
  try {
    // An expression whose type is not closed ('[]', a function of any argument) is typed with
    // new variables each time that it is typed here, so there is nothing in
    // its type to settle on: unifying would add those variables to the
    // unifier and report progress on every pass, without end. The constraint
    // says nothing until the type is closed (and is not satisfied by an open
    // one either, below), so this reports no progress and the constraint is
    // found unsatisfiable at once.
    if (decideTO(tenv, ds, cst, &t0, &t1) && hasFreeVariables(t1) && !hasFreeVariables(t0)) {
      mgu(t0, t1, u);
    }
  } catch (std::exception&) {
    return false;
  }
  return z != u->size();
}

bool TypeofP::satisfied(const TEnvPtr& tenv, const ConstraintPtr& cst, Definitions* ds) const {
  MonoTypePtr t0, t1;

  if (decideTO(tenv, ds, cst, &t0, &t1) && !hasFreeVariables(t1)) {
    return *t0 == *t1;
  }
  return false;
}

bool TypeofP::satisfiable(const TEnvPtr& tenv, const ConstraintPtr& c, Definitions* ds) const {
  if (c->name() != TypeofP::constraintName() || c->arguments().size() != 2) {
    return false;
  } else {
    return hasFreeVariables(c->arguments()[0]) || satisfied(tenv, c, ds);
  }
}

void TypeofP::explain(const TEnvPtr&, const ConstraintPtr&, const ExprPtr&, Definitions*, annmsgs*) {
}

struct StripCst : public switchExprTyFn {
  const ConstraintPtr& constraint;
  StripCst(const ConstraintPtr& cst) : constraint(cst) {
  }

  ExprPtr wrapWithTy(const QualTypePtr& qty, Expr* e) const override {
    ExprPtr result(e);
    result->type(removeConstraint(this->constraint, qty));
    return result;
  }
};

ExprPtr TypeofP::unqualify(const TEnvPtr&, const ConstraintPtr& cst, const ExprPtr& e, Definitions*) const {
  return switchOf(e, StripCst(cst));
}

PolyTypePtr TypeofP::lookup(const std::string&) const {
  return PolyTypePtr();
}

SymSet TypeofP::bindings() const {
  return SymSet();
}

FunDeps TypeofP::dependencies(const ConstraintPtr&) const {
  return list(FunDep(list(0), 1));
}

}

