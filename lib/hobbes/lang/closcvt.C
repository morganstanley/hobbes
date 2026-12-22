
#include <hobbes/lang/closcvt.H>
#include <hobbes/lang/type.H>
#include <hobbes/lang/expr.H>
#include <hobbes/lang/pat/dfa.H>
#include <hobbes/util/array.H>

namespace hobbes {

ExprPtr makeTuple(const Exprs& exprs, const LexicalAnnotation& la) {
  MkRecord::FieldDefs fds;
  for (size_t i = 0; i < exprs.size(); ++i) {
    fds.push_back(MkRecord::FieldDef(".f" + str::from(i), exprs[i]));
  }
  return ExprPtr(new MkRecord(fds, la));
}

QualTypePtr concreteClosureMethodType(const MonoTypePtr& envty, const MonoTypes& fargtys, const MonoTypePtr& rty) {
  return qualtype(MonoTypePtr(Func::make(tuplety(cons(envty, fargtys)), rty)));
}

QualTypePtr abstractClosureType(const Fn*, const MonoTypes& fargtys, const MonoTypePtr& rty) {
  MonoTypes fargs = cons(MonoTypePtr(TVar::make("E")), fargtys);

  return qualtype(MonoTypePtr(Exists::make("E", tuplety(list(MonoTypePtr(Func::make(tuplety(fargs), rty)), MonoTypePtr(TVar::make("E")))))));
}

ExprPtr closLookup(const std::string& envVarName, const VarSet& vs, const MonoTypePtr& envty, const ExprPtr& fbody, const LexicalAnnotation& la) {
  ExprPtr result = fbody;
  int i = 0;
  for (const auto& v : vs) {
    result = ExprPtr(new Let(v, ExprPtr(new Proj(assume(var(envVarName, la), envty, la), ".f" + str::from(i++), la)), result, la));
  }
  return result;
}

ExprPtr closureMethod(const Fn* f, const VarSet& vs, const MonoTypePtr& envty, const MonoTypes& fargtys, const MonoTypePtr& rty, const LexicalAnnotation& la) {
  return assume(ExprPtr(new Fn(cons(std::string(".env"), f->varNames()), closLookup(".env", vs, envty, f->body(), la), la)), concreteClosureMethodType(envty, fargtys, rty), la);
}

ExprPtr closureEnv(const VarSet& vs, const MonoTypePtr& envty, const LexicalAnnotation& la) {
  Exprs es;
  for (const auto& v : vs) {
    es.push_back(var(v, la));
  }
  return assume(makeTuple(es, la), envty, la);
}

MonoTypePtr concreteClosureEnvType(unsigned int size) {
  return tuplety(freshTypeVars(size));
}

ExprPtr makeClosureOver(const Fn* f, const VarSet& vs) {
  if (vs.empty()) {
    return ExprPtr(f->clone());
  } else {
    MonoTypePtr              envty   = concreteClosureEnvType(vs.size());
    MonoTypes                fargtys = freshTypeVars(f->varNames().size());
    MonoTypePtr              fret    = freshTypeVar();
    const LexicalAnnotation& la      = f->la();

    return assume(ExprPtr(new Pack(makeTuple(list(closureMethod(f, vs, envty, fargtys, fret, la), closureEnv(vs, envty, la)), la), la)), abstractClosureType(f, fargtys, fret), la);
  }
}

using TEnvs = std::set<TEnvPtr>;

static bool hasRootBinding(const std::string& vn, const TEnvPtr& tenv, const TEnvs& roots) {
  if (!tenv) {
    return true;
  } else if (tenv->hasImmediateBinding(vn)) {
    return in(tenv, roots);
  } else {
    return hasRootBinding(vn, tenv->parentTypeEnv(), roots);
  }
}

// The state functions of a compiled match
//
// A match with states that several others lead to binds each of those states
// as a function ('.patfs.N', in a letrec around the match), and gives it for
// parameters the variables that it uses. The match is compiled as it is read,
// before anything knows which names are local variables, so a variable named
// like a global ('size', or a definition of the program's) is taken for the
// global and left out of the parameters (liftDFAExpr in pat/dfa.C). Where it
// is a local variable after all, the state function has a free local variable:
// as a closure it could not be called the way the match calls it, and every
// such match was a type error.
//
// Here the local variables are known. A state function is only ever called,
// by name, from the match and from the other states, so the local variables
// that it uses (and those of the states that it calls) are made parameters of
// it, and every call of it passes them. They are in scope at each call, which
// is inside the match and so inside whatever bound them.
//
// (A table of the match that is interpreted is bound with the states, as
// '.pm.gen.N': a function of its own parameters alone, called the same way.)
//
// The match compiler charges each variable that a state is passed to the
// budget of its match, where it is written out as a parameter or as an
// argument of a call (chargePassedVars in pat/dfa.C, which says why: states x
// variables is a product that the size of the match does not bound). The ones
// added here are written out the same way and are charged the same way. What
// the match was charged for is not known here, so the budget is counted again
// from what can be seen: every parameter of the states and every argument of a
// call to one, those that the match compiler wrote and those added, at the
// weight and up to the limit that it uses. That leaves out the cells of the
// match's tables, which this adds nothing to. A match that needs nothing
// added is not counted at all: the match compiler has charged all there is.
static bool isMatchStateFn(const std::string& vn) {
  return vn.compare(0, 7, ".patfs.") == 0 || vn.compare(0, 8, ".pm.gen.") == 0;
}

struct PassedVarBudget {
  const LexicalAnnotation* la;
  size_t                   charged = 0;

  void charge(size_t vars) {
    if (this->charged > maxMatchTableCells || vars > (maxMatchTableCells - this->charged) / matchPassedVarCells) {
      throw annotated_error(*this->la, "match expression is too complex to compile (needs more than " + str::from(maxMatchTableCells) + " pattern table cells, counting the local variables that its shared states have to be passed; use fewer different variables in the results and guards of its rows, or split it into several smaller matches)");
    }
    this->charged += vars * matchPassedVarCells;
  }
};

using LiftedVars = std::map<std::string, str::seq>;

struct PassLiftedVarsF : public switchExprTyFn {
  const LiftedVars* lifted;
  const VarSet*     states; // every state bound with them (a call to any is charged)
  PassedVarBudget*  budget;
  bool*             escapes;
  PassLiftedVarsF(const LiftedVars* lifted, const VarSet* states, PassedVarBudget* budget, bool* escapes) : lifted(lifted), states(states), budget(budget), escapes(escapes) { }

  ExprPtr with(const Var* v) const override {
    // (a use that is not a call can't be given the variables)
    if (this->lifted->count(v->value()) != 0) { *this->escapes = true; }
    return ExprPtr(v->clone());
  }

  ExprPtr with(const App* v) const override {
    Exprs args = switchOf(v->args(), *this);
    if (const Var* f = is<Var>(v->fn())) {
      auto lf = this->lifted->find(f->value());
      if (this->states->count(f->value()) != 0) {
        this->budget->charge(args.size() + (lf != this->lifted->end() ? lf->second.size() : 0));
      }
      if (lf != this->lifted->end()) {
        for (const auto& vn : lf->second) {
          args.push_back(var(vn, v->la()));
        }
        return ExprPtr(new App(ExprPtr(f->clone()), args, v->la()));
      }
    }
    return ExprPtr(new App(switchOf(v->fn(), *this), args, v->la()));
  }

  ExprPtr with(const LetRec* v) const override {
    // a match inside this one names its states as this one does
    LiftedVars inner       = *this->lifted;
    VarSet     innerStates = *this->states;
    for (const auto& b : v->bindings()) {
      inner.erase(b.first);
      innerStates.erase(b.first);
    }
    if (inner.empty()) {
      return ExprPtr(v->clone());
    }

    PassLiftedVarsF innerF(&inner, &innerStates, this->budget, this->escapes);
    LetRec::Bindings bs;
    for (const auto& b : v->bindings()) {
      bs.push_back(LetRec::Binding(b.first, switchOf(b.second, innerF)));
    }
    return ExprPtr(new LetRec(bs, switchOf(v->bodyExpr(), innerF), v->la()));
  }
};

struct ClosureConvertF : public switchExprTyFn {
  TEnvPtr tenv;
  TEnvs   roots;
  ClosureConvertF(const TEnvPtr& tenv, const TEnvs& roots) : tenv(tenv), roots(roots) { }
  
  VarSet excludeRootVars(const VarSet& vs) const {
    VarSet r;
    for (const auto& v : vs) {
      if (!hasRootBinding(v, this->tenv, this->roots)) {
        r.insert(v);
      }
    }
    return r;
  }

  static TEnvPtr fnFrame(const TEnvPtr& ptenv, const std::vector<std::string>& vns) {
    TEnvPtr r(new TEnv(ptenv));
    for (const auto& vn : vns) {
      r->bind(vn, tgen(0));
    }
    return r;
  }

  ExprPtr with(const Fn* v) const override {
    ExprPtr nbody = switchOf(v->body(), ClosureConvertF(fnFrame(this->tenv, v->varNames()), this->roots));
    const Fn fn(v->varNames(), nbody, v->la());
    return makeClosureOver(&fn, excludeRootVars(setDifference(freeVars(nbody), toSet(v->varNames()))));
  }

  ExprPtr with(const Let* v) const override {
    return ExprPtr(new Let(v->var(), switchOf(v->varExpr(), *this), switchOf(v->bodyExpr(), ClosureConvertF(bindFrame(this->tenv, v->var(), tgen(0)), this->roots)), v->la()));
  }

  ExprPtr with(const Unpack* v) const override {
    return ExprPtr(new Unpack(v->varName(), switchOf(v->package(), *this), switchOf(v->expr(), ClosureConvertF(bindFrame(this->tenv, v->varName(), tgen(0)), this->roots)), v->la()));
  }

  ExprPtr with(const Case* v) const override {
    Case::Bindings cbs;
    for (const auto& b : v->bindings()) {
      cbs.push_back(Case::Binding(b.selector, b.vname, switchOf(b.exp, ClosureConvertF(bindFrame(this->tenv, b.vname, tgen(0)), this->roots))));
    }

    if (v->defaultExpr()) {
      return ExprPtr(new Case(switchOf(v->variant(), *this), cbs, switchOf(v->defaultExpr(), *this), v->la()));
    } else {
      return ExprPtr(new Case(switchOf(v->variant(), *this), cbs, v->la()));
    }
  }

  static TEnvPtr letRecFrame(const TEnvPtr& ptenv, const LetRec::Bindings& bs) {
    // assume that letrec bindings must be functions
    TEnvPtr r(new TEnv(ptenv));
    for (const auto& b : bs) {
      r->bind(b.first, tgen(0));
    }
    return r;
  }

  // the state functions of a match, with the local variables that they use
  // for parameters (null if these are not the state functions of a match, or
  // one that uses a local variable is used other than by a call)
  ExprPtr liftMatchStateFns(const LetRec* v, const ClosureConvertF& recF) const {
    struct StateFn {
      const Fn* f;
      ExprPtr   body;
      VarSet    locals; // the local variables that it needs passed to it
      VarSet    calls;  // the states that it calls
    };
    std::vector<StateFn> sfs;
    VarSet               names = toSet(v->varNames());

    for (const auto& b : v->bindings()) {
      if (is<Fn>(b.second) == nullptr || !isMatchStateFn(b.first)) {
        return ExprPtr();
      }
    }

    for (const auto& b : v->bindings()) {
      const Fn* f = is<Fn>(b.second);
      StateFn sf;
      sf.f    = f;
      sf.body = switchOf(f->body(), ClosureConvertF(fnFrame(recF.tenv, f->varNames()), recF.roots));

      VarSet fvs = setDifference(freeVars(sf.body), toSet(f->varNames()));
      sf.locals  = recF.excludeRootVars(fvs);
      for (const auto& fv : fvs) {
        if (names.count(fv) != 0) { sf.calls.insert(fv); }
      }
      sfs.push_back(sf);
    }

    // a state passes on what the states that it calls need
    // (but for what is a parameter of its own, which it has to pass already)
    std::map<std::string, size_t> idx;
    for (size_t i = 0; i < sfs.size(); ++i) {
      idx[v->bindings()[i].first] = i;
    }
    // (each variable that a state is given is a parameter of it and an
    // argument of at least one call, which is refused here, before any of it
    // is written, if that alone is more than a match may pass)
    PassedVarBudget added{&v->la()};
    bool            any = false;
    for (const auto& sf : sfs) {
      added.charge(2 * sf.locals.size());
      any = any || !sf.locals.empty();
    }
    for (bool changed = any; changed;) {
      changed = false;
      for (auto& sf : sfs) {
        VarSet params = toSet(sf.f->varNames());
        for (const auto& c : sf.calls) {
          for (const auto& l : sfs[idx[c]].locals) {
            if (params.count(l) == 0 && sf.locals.insert(l).second) {
              added.charge(2);
              changed = true;
            }
          }
        }
      }
    }
    if (!any) {
      // (the usual case, and what there was to do before this was done)
      LetRec::Bindings bs;
      for (size_t i = 0; i < sfs.size(); ++i) {
        bs.push_back(LetRec::Binding(v->bindings()[i].first, ExprPtr(new Fn(sfs[i].f->varNames(), sfs[i].body, sfs[i].f->la()))));
      }
      return ExprPtr(new LetRec(bs, switchOf(v->bodyExpr(), recF), v->la()));
    }

    LiftedVars lifted;
    for (size_t i = 0; i < sfs.size(); ++i) {
      if (!sfs[i].locals.empty()) {
        lifted[v->bindings()[i].first] = str::seq(sfs[i].locals.begin(), sfs[i].locals.end());
      }
    }

    PassedVarBudget  budget{&v->la()};
    bool             escapes = false;
    PassLiftedVarsF  passF(&lifted, &names, &budget, &escapes);
    LetRec::Bindings bs;
    for (size_t i = 0; i < sfs.size(); ++i) {
      str::seq params = sfs[i].f->varNames();
      auto     lf     = lifted.find(v->bindings()[i].first);
      if (lf != lifted.end()) {
        params.insert(params.end(), lf->second.begin(), lf->second.end());
      }
      budget.charge(params.size());
      bs.push_back(LetRec::Binding(v->bindings()[i].first, ExprPtr(new Fn(params, switchOf(sfs[i].body, passF), sfs[i].f->la()))));
    }
    ExprPtr body = switchOf(switchOf(v->bodyExpr(), recF), passF);

    return escapes ? ExprPtr() : ExprPtr(new LetRec(bs, body, v->la()));
  }

  ExprPtr with(const LetRec* v) const override {
    TEnvPtr lrtenv = letRecFrame(this->tenv, v->bindings());
    TEnvs   recRVS = this->roots;
    recRVS.insert(lrtenv);
    ClosureConvertF recF(lrtenv, recRVS);

    if (ExprPtr lifted = liftMatchStateFns(v, recF)) {
      return lifted;
    }

    LetRec::Bindings bs;
    for (const auto& b : v->bindings()) {
      bs.push_back(LetRec::Binding(b.first, switchOf(b.second, recF)));
    }

    return ExprPtr(new LetRec(bs, switchOf(v->bodyExpr(), recF), v->la()));
  }
};

template <typename T>
  std::set<T> set() {
    return std::set<T>();
  }

template <typename T, typename ... Ts>
  std::set<T> set(const T& x, const Ts& ... xs) {
    std::set<T> r = {x,xs...};
    return r;
  }

ExprPtr closureConvert(const TEnvPtr& rootTEnv, const ExprPtr& e) {
  return switchOf(e, ClosureConvertF(rootTEnv, set(rootTEnv)));
}

ExprPtr closureConvert(const TEnvPtr& rootTEnv, const std::string& vn, const ExprPtr& e) {
  return closureConvert(rootTEnv, rootTEnv, vn, e);
}

// A variable is left out of a closure only if it is global, which is to say
// bound in 'rootTEnv' or above it (or bound nowhere, to be reported by type
// inference). The frames between 'localTEnv' and 'rootTEnv' hold variables
// that are local to the function that 'e' is the body of (its arguments):
// a nested function that uses one has to capture it, as it would a variable
// bound inside 'e'.
ExprPtr closureConvert(const TEnvPtr& rootTEnv, const TEnvPtr& localTEnv, const std::string& vn, const ExprPtr& e) {
  TEnvPtr rectenv = bindFrame(localTEnv, vn, tgen(0));
  return switchOf(e, ClosureConvertF(rectenv, set(rootTEnv, rectenv)));
}

}

