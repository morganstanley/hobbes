
#include <hobbes/lang/preds/hasfield/tenvlookup.H>
#include <hobbes/lang/tyunqualify.H>
#include <hobbes/lang/typeinf.H>
#include <hobbes/util/array.H>

namespace hobbes {

// from "object-view" function type to "flat-view" function type
MonoTypePtr objViewToFlatView(const MonoTypePtr& obj, const Func* fty) {
  MonoTypes targl = fty->parameters();
  if (targl.size() == 1 && isUnit(targl[0])) {
    return functy(list(obj), fty->result());
  } else {
    return functy(cons(obj, targl), fty->result());
  }
}

// account for empty parameter lists represented as a single-element parameter list on the unit type
MonoTypes trCons(const MonoTypePtr& hty, const MonoTypes& ttys) {
  if (ttys.size() == 1 && isUnit(ttys[0])) {
    return list(hty);
  } else {
    return cons(hty, ttys);
  }
}

Exprs trCons(const ExprPtr& hexp, const Exprs& texps) {
  if (texps.size() == 1 && (is<Unit>(texps[0]) != nullptr)) {
    return list(hexp);
  } else {
    return cons(hexp, texps);
  }
}

QualTypePtr underlyingFnType(const TEnvPtr& tenv, const MonoTypePtr& rty, const std::string& fieldName, const MonoTypePtr& fty, MonoTypeUnifier* s) {
  const Func* ffty = is<Func>(fty);
  if (ffty == nullptr) return QualTypePtr();

  try {
    QualTypePtr vfty = tenv->lookup(fieldName)->instantiate();
    MonoTypePtr ifty(Func::make(tuplety(trCons(rty, ffty->parameters())), ffty->result()));
    mgu(qualtype(ifty), vfty, s);
    return substitute(s, vfty);
  } catch (std::exception&) {
    return QualTypePtr();
  }
}

QualTypePtr underlyingFnType(const TEnvPtr& tenv, const ConstraintPtr& c) {
  HasField hf;
  if (dec(c, &hf)) {
    if (const TString* fname = is<TString>(hf.fieldName)) {
      MonoTypeUnifier s(tenv);
      return underlyingFnType(tenv, hf.recordType, fname->value(), hf.fieldType, &s);
    }
  }

  return QualTypePtr();
}

bool HFTEnvLookupEliminator::satisfied(const TEnvPtr& tenv, const HasField& hf, Definitions*) const {
  const auto& rty    = hf.recordType;
  const auto& fnamet = hf.fieldName;
  const auto& fty    = hf.fieldType;

  const Func* ffnty = is<Func>(fty);
  if (ffnty == nullptr) { return false; }
  const TString* fname = is<TString>(fnamet);
  if (fname == nullptr) { return false; }
  if (!isMonoSingular(rty) || !isMonoSingular(fty)) { return false; }
  if (!tenv->hasBinding(fname->value())) { return false; }

  return unifiable(tenv, objViewToFlatView(rty, ffnty), tenv->lookup(fname->value())->instantiate()->monoType());
}

bool HFTEnvLookupEliminator::satisfiable(const TEnvPtr& tenv, const HasField& hf, Definitions*) const {
  auto rty    = hf.recordType;
  auto fnamet = hf.fieldName;
  auto fty    = hf.fieldType;

  if (const TString* fname = is<TString>(fnamet)) {
    const Func* ffnty = is<Func>(fty);
    if (ffnty == nullptr) {
      return is<TVar>(fty) != nullptr;
    }
    if (!tenv->hasBinding(fname->value())) {
      return false;
    }
    return unifiable(tenv, objViewToFlatView(rty, ffnty), tenv->lookup(fname->value())->instantiate()->monoType());
  } else {
    return is<TVar>(fnamet) != nullptr;
  }
}

bool HFTEnvLookupEliminator::refine(const TEnvPtr& tenv, const HasField& hf, MonoTypeUnifier* s, Definitions*) {
  auto rty    = hf.recordType;
  auto fnamet = hf.fieldName;
  auto fty    = hf.fieldType;

  // short-circuit refinement -- no need to do anything if there's no information to add
  if (is<Func>(fty) == nullptr) { return false; }

  auto invars = tvarNames(rty).size() + tvarNames(fty).size();
  if (invars == 0) { return false; }

  if (const TString* fname = is<TString>(fnamet)) {
    if (tenv->hasBinding(fname->value())) {
      const Func* ufty = is<Func>(tenv->lookup(fname->value())->instantiate()->monoType());
      if ((ufty == nullptr) || ufty->parameters().empty()) return false;

      MonoTypePtr uobj     = ufty->parameters()[0];
      MonoTypePtr ufieldty = functy(drop(ufty->parameters(), 1), ufty->result());

      if (unifiable(tenv, rty, uobj) && unifiable(tenv, fty, ufieldty)) {
        mgu(rty, uobj,     s);
        mgu(fty, ufieldty, s);
        return (tvarNames(substitute(s, rty)).size() + tvarNames(substitute(s, fty)).size()) < invars;
      }
    }
  }
  return false;
}

// rewrite funny-looking function calls
//
// the constraint is satisfied by the function named for the field in the type environment of the whole expression,
// and the call that replaces the field access is made by that name, so we keep track of whether a local variable
// has that name where the call is made (the variable is what the name means there)
//
// (just that is tracked, and the type environment is left as it is: a constraint is decided in the type environment
//  of the whole expression, where no local variable can be taken for the function that it's named like)
struct HFTEnvLookupUnqualify : public switchExprTyFn {
  const TEnvPtr&       tenv;
  const ConstraintPtr& constraint;
  Definitions*         defs;
  HasField             hf;
  std::string          fname;      // the field's name
  bool                 hidden;     // does a local variable of this term's scope have the field's name?
  bool                 hiddenByArg;//   ... and is it a function argument?
  MonoTypePtr          hiddenBy;   //   ... and what's its type (if known)?

  HFTEnvLookupUnqualify(const TEnvPtr& tenv, const ConstraintPtr& cst, Definitions* defs) : tenv(tenv), constraint(cst), defs(defs), hidden(false), hiddenByArg(false) {
    if (dec(cst, &this->hf)) {
      if (const TString* fn = is<TString>(this->hf.fieldName)) {
        this->fname = fn->value();
      }
    }
  }

  // in the scope of a local variable with the field's name
  HFTEnvLookupUnqualify(const HFTEnvLookupUnqualify& outer, bool arg, const MonoTypePtr& vty) :
    tenv(outer.tenv), constraint(outer.constraint), defs(outer.defs), hf(outer.hf), fname(outer.fname), hidden(true), hiddenByArg(arg), hiddenBy(vty)
  {
  }

  ExprPtr wrapWithTy(const QualTypePtr& qty, Expr* e) const override {
    ExprPtr result(e);
    result->type(removeConstraint(this->constraint, qty));
    return result;
  }

  ExprPtr with(const Fn* v) const override {
    const Func* fty = is<Func>(v->type()->monoType());
    if (fty == nullptr) {
      throw annotated_error(*v, "Internal error, expected annotated function type");
    }

    const str::seq& vns = v->varNames();
    for (size_t i = vns.size(); i > 0; --i) {
      if (vns[i-1] == this->fname) {
        const MonoTypes& atys = fty->parameters();
        HFTEnvLookupUnqualify scope(*this, true, (i-1) < atys.size() ? atys[i-1] : MonoTypePtr());
        return wrapWithTy(v->type(), new Fn(vns, switchOf(v->body(), scope), v->la()));
      }
    }
    return wrapWithTy(v->type(), new Fn(vns, switchOf(v->body(), *this), v->la()));
  }

  ExprPtr with(const Let* v) const override {
    if (v->var() != this->fname) {
      return switchExprTyFn::with(v);
    }
    HFTEnvLookupUnqualify scope(*this, false, v->varExpr()->type()->monoType());
    return wrapWithTy(v->type(), new Let(v->var(), switchOf(v->varExpr(), *this), switchOf(v->bodyExpr(), scope), v->la()));
  }

  ExprPtr with(const LetRec* v) const override {
    for (const auto& b : v->bindings()) {
      if (b.first == this->fname) {
        HFTEnvLookupUnqualify scope(*this, false, b.second->type()->monoType());
        return scope.switchExprTyFn::with(v);
      }
    }
    return switchExprTyFn::with(v);
  }

  ExprPtr with(const Case* v) const override {
    bool binds = false;
    for (const auto& b : v->bindings()) {
      if (b.vname == this->fname) { binds = true; break; }
    }
    if (!binds) {
      return switchExprTyFn::with(v);
    }

    const Variant* vty = is<Variant>(v->variant()->type()->monoType());

    Case::Bindings bs;
    for (const auto& b : v->bindings()) {
      if (b.vname == this->fname) {
        const Variant::Member* m = (vty != nullptr) ? vty->mmember(b.selector) : nullptr;
        HFTEnvLookupUnqualify scope(*this, false, (m != nullptr) ? m->type : MonoTypePtr());
        bs.push_back(Case::Binding(b.selector, b.vname, switchOf(b.exp, scope)));
      } else {
        bs.push_back(Case::Binding(b.selector, b.vname, switchOf(b.exp, *this)));
      }
    }

    ExprPtr de = v->defaultExpr();
    if (de.get() != nullptr) { de = switchOf(de, *this); }
    return wrapWithTy(v->type(), new Case(switchOf(v->variant(), *this), bs, de, v->la()));
  }

  ExprPtr with(const Unpack* v) const override {
    if (v->varName() != this->fname) {
      return switchExprTyFn::with(v);
    }
    HFTEnvLookupUnqualify scope(*this, false, unpackedType(v->package()->type()->monoType()));
    return wrapWithTy(v->type(), new Unpack(v->varName(), switchOf(v->package(), *this), switchOf(v->expr(), scope), v->la()));
  }

  // the type that the local variable with the field's name is called at, if it can be called as the field's function would be
  QualTypePtr localFnType() const {
    const Func* ffty = is<Func>(this->hf.fieldType);
    if (ffty == nullptr || this->hiddenBy == MonoTypePtr()) return QualTypePtr();

    try {
      MonoTypeUnifier s(this->tenv);
      MonoTypePtr ifty(Func::make(tuplety(trCons(this->hf.recordType, ffty->parameters())), ffty->result()));
      mgu(ifty, this->hiddenBy, &s);
      return qualtype(s.substitute(this->hiddenBy));
    } catch (std::exception&) {
      return QualTypePtr();
    }
  }

  // call the function named for the field at a given type, with arguments that are already rewritten
  //
  // the constraints of the function are eliminated here, where they're introduced
  // (every other constraint of the arguments is left to the pass over the whole expression that eliminates it, as
  //  for any other term: eliminated from here, it'd be without the local variables in scope around this call)
  ExprPtr call(const Proj* p, const App* v, const Exprs& args, const QualTypePtr& nfty) const {
    ExprPtr f(new Var(p->field(), p->la()));
    f->type(nfty);

    Constraints cs   = removeConstraint(this->constraint, v->type())->constraints();
    ExprPtr     napp(new App(f, args, v->la()));

    if (nfty->constraints().empty()) {
      napp->type(qualtype(cs, v->type()->monoType()));
      return napp;
    } else {
      napp->type(qualtype(nfty->constraints(), v->type()->monoType()));
      ExprPtr r = unqualifyTypes(this->tenv, napp, this->defs);
      r->type(qualtype(append(cs, r->type()->constraints()), r->type()->monoType()));
      return r;
    }
  }

  // is this a call made by the field's name, with nothing left to decide what's called?
  bool callsByName(const ExprPtr& e) const {
    if (const App* ap = is<App>(stripAssumpHead(e))) {
      if (const Var* f = is<Var>(stripAssumpHead(ap->fn()))) {
        return f->value() == this->fname && f->type()->constraints().empty();
      }
      return false;
    }
    return true; // (not known to be anything else)
  }

  [[noreturn]] void raiseHidden(const Proj* p) const {
    throw hidden_field_function(*p, "Can't call '" + p->field() + "' as a method here, a local variable named '" + p->field() + "' hides the function");
  }

  ExprPtr with(const App* v) const override {
    // fixup in application position (the preferred position)
    if (const Proj* p = is<Proj>(stripAssumpHead(v->fn()))) {
      if (hasConstraint(this->constraint, p->type())) {
        const Func* fty = is<Func>(p->type()->monoType());
        if (fty == nullptr) {
          throw annotated_error(*p, "Internal error, expected annotated function type");
        }

        QualTypePtr nfty = underlyingFnType(this->tenv, this->constraint);
        if (nfty == QualTypePtr()) {
          throw annotated_error(*p, "Internal error, no function to call for the field '" + p->field() + "'");
        }
        Exprs args = switchOf(trCons(p->record(), v->args()), *this);

        if (!this->hidden) {
          return call(p, v, args, nfty);
        }

        // a local variable has the field's name here
        QualTypePtr lfty = localFnType();

        // a function argument that can be called as the function would be, is called
        if (this->hiddenByArg && lfty != QualTypePtr()) {
          return call(p, v, args, lfty);
        }

        // if the function has constraints that select what's called (as for a type class method, replaced by an instance
        // function), the call isn't made by the field's name and the variable isn't in the way of it
        //
        // if they can't be eliminated, that's the error to report, and if they can be and leave the name as it is (as for
        // a C++ member function, which just has its object adjusted), the function is hidden
        if (!nfty->constraints().empty()) {
          ExprPtr r = call(p, v, args, nfty);
          if (!callsByName(r)) {
            return r;
          }
        }

        // the call is made by name, so to the variable (if it can be called this way)
        if (lfty == QualTypePtr()) {
          raiseHidden(p);
        }
        return call(p, v, args, lfty);
      }
    }

    return wrapWithTy(v->type(), new App(switchOf(v->fn(), *this), switchOf(v->args(), *this), v->la()));
  }

  ExprPtr with(const Proj* v) const override {
    // this should create a closure
    if (hasConstraint(this->constraint, v->type())) {
      throw annotated_error(*v, "Closure creation from tenv-lookup as record lookup, NYI.");
    }

    return wrapWithTy(v->type(), new Proj(switchOf(v->record(), *this), v->field(), v->la()));
  }
};

ExprPtr HFTEnvLookupEliminator::unqualify(const TEnvPtr& tenv, const ConstraintPtr& cst, const ExprPtr& e, Definitions* ds) const {
  return switchOf(e, HFTEnvLookupUnqualify(tenv, cst, ds));
}

std::string HFTEnvLookupEliminator::name() const { return "type environment lookup"; }

}

