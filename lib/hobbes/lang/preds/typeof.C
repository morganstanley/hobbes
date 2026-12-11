
#include <hobbes/lang/preds/typeof.H>
#include <hobbes/lang/preds/class.H>
#include <hobbes/lang/tyunqualify.H>
#include <hobbes/util/str.H>
#include <atomic>
#include <map>
#include <stdexcept>
#include <utility>
#include <vector>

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

// Typing a quoted expression can come back here: the expression may mention
// something whose own type has a TypeOf constraint, and deciding that one
// types its expression in turn. Nothing kept that finite. A definition whose
// signature quotes itself
//   f :: (TypeOf `f` x) => x
// (or two that quote each other) types 'f' to decide the type of 'f', without
// end, until the stack runs out. So the expressions being typed on this thread
// are kept, an expression that is already being typed is refused, and so is a
// chain of them past any depth that a program has a use for (each level is a
// whole inference, with its own frames on the stack).
//
// What was found is also kept for as long as the outermost of them is being
// typed, and no longer: an expression quoted inside a quoted expression was
// otherwise typed again every time that the one around it was looked at,
// which is several times at each level, so the count multiplied with every
// level of quoting. It is kept for the environment that it was typed in, and
// here rather than with the expression (which every compiler in the process
// shares), and is dropped when the outermost returns or throws.
namespace {
const size_t maxTypeofDepth = 32;

struct TypeofTyping {
  struct Known {
    TEnvPtr     tenv; // (held, so that an address found here is of this environment
    ExprPtr     e;    //  and this expression)
    MonoTypePtr ty;
  };
  using Key = std::pair<const TEnv*, const Expr*>;

  std::vector<const Expr*> typing;
  std::map<Key, Known>     known;
};

TypeofTyping& typeofTyping() {
  thread_local TypeofTyping x;
  return x;
}

class typingQuoted {
public:
  typingQuoted(const ExprPtr& e) : st(typeofTyping()) {
    for (const Expr* t : this->st.typing) {
      if (t == e.get()) {
        throw std::runtime_error("The type of `" + show(e) + "` depends on itself (TypeOf)");
      }
    }
    if (this->st.typing.size() >= maxTypeofDepth) {
      throw std::runtime_error(
        "TypeOf constraints depend on each other more than " + str::from(maxTypeofDepth) + " deep, at `" + show(e) + "`"
      );
    }
    this->st.typing.push_back(e.get());
  }
  ~typingQuoted() {
    this->st.typing.pop_back();
    if (this->st.typing.empty()) {
      this->st.known.clear();
    }
  }
  typingQuoted(const typingQuoted&) = delete;
  typingQuoted& operator=(const typingQuoted&) = delete;
private:
  TypeofTyping& st;
};
}

static bool decideTO(const TEnvPtr& tenv, Definitions* ds, const ExprPtr& e, MonoTypePtr* t0) {
  TypeofTyping& st = typeofTyping();
  const TypeofTyping::Key k(tenv.get(), e.get());
  auto known = st.known.find(k);
  if (known != st.known.end()) {
    *t0 = known->second.ty;
    return true;
  }

  typingQuoted typing(e);

  // The expression comes out of a type, where it is the same object for
  // everyone who quotes this expression: in another scope, in another program,
  // in another compiler in this process. So its type is not kept on it. A copy
  // is typed for this environment, and the answer is the type of the
  // expression here rather than wherever it was asked about first.
  ExprPtr te(e->clone());
  typeofInferences.fetch_add(1, std::memory_order_relaxed);
  *t0 = requireMonotype(unqualifyTypes(tenv, validateType(tenv, te, ds), ds)->type());

  // (an open type has new variables each time it is inferred, and is not an
  // answer to keep; nor is anything kept past the outermost expression, which
  // is this one if nothing else is being typed)
  if (st.typing.size() > 1 && !hasFreeVariables(*t0)) {
    TypeofTyping::Known& kn = st.known[k];
    kn.tenv = tenv;
    kn.e    = e;
    kn.ty   = *t0;
  }
  return true;
}

size_t TypeofP::inferences() { return typeofInferences.load(std::memory_order_relaxed); }

bool TypeofP::refine(const TEnvPtr& tenv, const ConstraintPtr& cst, MonoTypeUnifier* u, Definitions* ds) {
  ExprPtr     e;
  MonoTypePtr t0, t1;

  // (there is nothing to find out for a constraint whose type is known, and
  // the expression is not typed to find that out)
  if (!decodeTO(cst, &e, &t1) || !hasFreeVariables(t1)) {
    return false;
  }

  size_t z = u->size();
  try {
    // An expression whose type is not closed ('[]', a function of any
    // argument) is typed with new variables each time that it is typed here,
    // so there is nothing in its type to settle on: unifying would add those
    // variables to the unifier and report progress on every pass, without
    // end. The constraint says nothing until the type is closed (and is not
    // satisfied by an open one either, below), so this reports no progress,
    // and the constraint is refused when it comes to be resolved.
    if (decideTO(tenv, ds, e, &t0) && !hasFreeVariables(t0)) {
      mgu(t0, t1, u);
    }
  } catch (std::exception&) {
    return false;
  }
  return z != u->size();
}

bool TypeofP::satisfied(const TEnvPtr& tenv, const ConstraintPtr& cst, Definitions* ds) const {
  ExprPtr     e;
  MonoTypePtr t0, t1;

  // (nor is it typed to find that a constraint whose type is not known yet
  // is not satisfied yet)
  if (!decodeTO(cst, &e, &t1) || hasFreeVariables(t1)) {
    return false;
  }
  return decideTO(tenv, ds, e, &t0) && *t0 == *t1;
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

