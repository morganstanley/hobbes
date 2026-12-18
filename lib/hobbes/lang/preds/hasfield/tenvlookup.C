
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
// and the call that replaces the field access is made by that name, so we keep track of the local variables that
// are in scope where the call is made (a local variable is what its name means there)
struct HFTEnvLookupUnqualify : public switchExprTyFn {
  const TEnvPtr&       tenv;   // the type environment at this term
  const TEnvPtr&       root;   // the type environment of the whole expression
  bool                 hidden; // does a local variable of this term's scope have the field's name?
  const ConstraintPtr& constraint;
  Definitions*         defs;
  std::string          fname;

  HFTEnvLookupUnqualify(const TEnvPtr& tenv, const ConstraintPtr& cst, Definitions* defs) : tenv(tenv), root(tenv), hidden(false), constraint(cst), defs(defs) {
    HasField hf;
    if (dec(cst, &hf)) {
      if (const TString* fn = is<TString>(hf.fieldName)) {
        this->fname = fn->value();
      }
    }
  }

  HFTEnvLookupUnqualify(const HFTEnvLookupUnqualify& outer, const TEnvPtr& tenv, const str::seq& vns) :
    tenv(tenv), root(outer.root), hidden(outer.hidden || in(outer.fname, vns)), constraint(outer.constraint), defs(outer.defs), fname(outer.fname)
  {
  }

  ExprPtr wrapWithTy(const QualTypePtr& qty, Expr* e) const override {
    ExprPtr result(e);
    result->type(removeConstraint(this->constraint, qty));
    return result;
  }

  // rewrite a term in the scope of local variables
  ExprPtr inScope(const str::seq& vns, const MonoTypes& vtys, const ExprPtr& e) const {
    TEnvPtr frame = fnFrame(this->tenv, vns, vtys);
    return switchOf(e, HFTEnvLookupUnqualify(*this, frame, vns));
  }
  ExprPtr inScope(const std::string& vn, const MonoTypePtr& vty, const ExprPtr& e) const {
    return inScope(list(vn), list(vty), e);
  }

  ExprPtr with(const Fn* v) const override {
    const Func* fty = is<Func>(v->type()->monoType());
    if (fty == nullptr) {
      throw annotated_error(*v, "Internal error, expected annotated function type");
    }
    return wrapWithTy(v->type(), new Fn(v->varNames(), inScope(v->varNames(), fty->parameters(), v->body()), v->la()));
  }

  ExprPtr with(const Let* v) const override {
    return wrapWithTy(v->type(),
      new Let(v->var(), switchOf(v->varExpr(), *this), inScope(v->var(), v->varExpr()->type()->monoType(), v->bodyExpr()), v->la())
    );
  }

  ExprPtr with(const LetRec* v) const override {
    str::seq  vns;
    MonoTypes vtys;
    for (const auto& b : v->bindings()) {
      vns.push_back(b.first);
      vtys.push_back(b.second->type()->monoType());
    }

    LetRec::Bindings bs;
    for (const auto& b : v->bindings()) {
      bs.push_back(LetRec::Binding(b.first, inScope(vns, vtys, b.second)));
    }
    return wrapWithTy(v->type(), new LetRec(bs, inScope(vns, vtys, v->bodyExpr()), v->la()));
  }

  ExprPtr with(const Case* v) const override {
    const Variant* vty = is<Variant>(v->variant()->type()->monoType());

    Case::Bindings bs;
    for (const auto& b : v->bindings()) {
      // (if the constructor's type can't be read here, the variable still hides the function)
      const Variant::Member* m = (vty != nullptr) ? vty->mmember(b.selector) : nullptr;
      bs.push_back(Case::Binding(b.selector, b.vname, inScope(b.vname, (m != nullptr) ? m->type : primty("unit"), b.exp)));
    }

    ExprPtr de = v->defaultExpr();
    if (de.get() != nullptr) { de = switchOf(de, *this); }
    return wrapWithTy(v->type(), new Case(switchOf(v->variant(), *this), bs, de, v->la()));
  }

  ExprPtr with(const Unpack* v) const override {
    return wrapWithTy(v->type(),
      new Unpack(v->varName(), switchOf(v->package(), *this), inScope(v->varName(), unpackedType(v->package()->type()->monoType()), v->expr()), v->la())
    );
  }

  // call the function named for a field, at a given type
  ExprPtr call(const Proj* p, const App* v, const QualTypePtr& nfty) const {
    ExprPtr f(new Var(p->field(), p->la()));
    f->type(nfty);

    ExprPtr napp(new App(f, switchOf(trCons(p->record(), v->args()), *this), v->la()));
    napp->type(qualtype(append(removeConstraint(this->constraint, v->type())->constraints(), nfty->constraints()), v->type()->monoType()));

    if (!napp->type()->constraints().empty()) {
      return unqualifyTypes(this->tenv, napp, this->defs);
    } else {
      return napp;
    }
  }

  // is this a call made by the field's name?
  bool callsByName(const ExprPtr& e) const {
    if (const App* ap = is<App>(stripAssumpHead(e))) {
      if (const Var* f = is<Var>(stripAssumpHead(ap->fn()))) {
        return f->value() == this->fname;
      }
      return false;
    }
    return true; // (not known to be anything else)
  }

  ExprPtr with(const App* v) const override {
    // fixup in application position (the preferred position)
    if (const Proj* p = is<Proj>(stripAssumpHead(v->fn()))) {
      if (hasConstraint(this->constraint, p->type())) {
        const Func* fty = is<Func>(p->type()->monoType());
        if (fty == nullptr) {
          throw annotated_error(*p, "Internal error, expected annotated function type");
        }

        if (this->hidden) {
          // a local variable has the field's name here
          //
          // if the function named for the field is overloaded and its constraints can be eliminated here, they select
          // the function that's called and the call isn't made by the field's name, so the variable isn't in the way
          // (a function with constraints that leave the name as it is, like a C++ member function, is still hidden)
          QualTypePtr gfty = underlyingFnType(this->root, this->constraint);
          if (gfty != QualTypePtr() && !gfty->constraints().empty()) {
            ExprPtr r = call(p, v, gfty);
            if (!callsByName(r)) {
              return r;
            }
          }
        }

        // the call is made by name, to what the name means here (a local variable, if it can be called this way)
        QualTypePtr nfty = underlyingFnType(this->tenv, this->constraint);
        if (nfty == QualTypePtr()) {
          throw hidden_field_function(*p, "Can't call '" + p->field() + "' as a method here, a local variable named '" + p->field() + "' hides the function");
        }
        return call(p, v, nfty);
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

