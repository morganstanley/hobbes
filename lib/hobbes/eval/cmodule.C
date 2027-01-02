
#include <algorithm>
#include <deque>
#include <dlfcn.h>
#include <glob.h>
#include <hobbes/eval/cc.H>
#include <hobbes/eval/cmodule.H>
#include <hobbes/lang/module.H>
#include <hobbes/lang/preds/class.H>
#include <hobbes/lang/type.H>
#include <hobbes/lang/typeinf.H>
#include <hobbes/util/array.H>
#include <hobbes/util/str.H>
#include <memory>
#include <stdexcept>

namespace hobbes {

bool fileExists(const std::string &fname) {
  // not the most elegant, but it does the job
  FILE *f = fopen(fname.c_str(), "r");
  if (f == nullptr)
    return false;
  fclose(f);
  return true;
}

bool importObject(cc *e, const std::string &sopath) {
  if (!fileExists(sopath)) {
    return false;
  } else {
    void *h = dlopen(sopath.c_str(), RTLD_NOW);
    if (h == nullptr) {
      throw std::runtime_error(std::string("Failed to load .so file: ") +
                               dlerror());
    }

    using InitF = void (*)(cc *);
    auto initF = reinterpret_cast<InitF>(dlsym(h, "initialize"));

    if (initF == nullptr) {
      dlclose(h);
      throw std::runtime_error(std::string("Failed to load .so file init: ") +
                               dlerror());
    }

    initF(e);
    return true;
  }
}

bool importScript(cc *e, const std::string &fname) {
  if (!fileExists(fname)) {
    return false;
  } else {
    compile(e, e->readModuleFile(fname));
    return true;
  }
}

using ModulePaths = std::vector<std::string>;
static ModulePaths &modulePaths() {
  static thread_local ModulePaths mps;
  if (mps.empty()) {
    mps.push_back(".");
  }
  return mps;
}
void pushModuleDir(const std::string &d) { modulePaths().push_back(d); }
void popModuleDir() {
  if (!modulePaths().empty())
    modulePaths().resize(modulePaths().size() - 1);
}

// how many of the directories at the end of that list are there for an import
// that is under way on this thread (see 'compile' for an import, below): the
// rest are the ones that the program put there, to stay
static thread_local size_t importDirsUnderWay = 0;

// (see abandonThreadWork, in lang/threadwork.H: an import that was abandoned
// left the directory of the file that made it in front of every other, and
// every later import on the thread was looked for there first. The count is of
// directories and does not say which: if the program pushes one of its own
// while an import is under way, that one is at the end and is what is taken
// out. And an import abandoned after its directory was pushed and before it
// was counted, two statements apart in 'compile' below, leaves it.)
void abandonImports(AbandonedThreadWork* was) {
  was->importDirectories = importDirsUnderWay;

  ModulePaths& mps = modulePaths();
  mps.resize(mps.size() - std::min(mps.size(), importDirsUnderWay));
  importDirsUnderWay = 0;
}

// import a "module" from a path spec (A.B.C => [.|$MODULEPATH]/A/B/C.*)
void import(cc *e, const std::string &mname) {
  for (size_t p = modulePaths().size(); p > 0; --p) {
    std::string path = modulePaths()[p - 1];
    std::string mpath =
        (path.empty() ? "." : path) + "/" + str::replace<char>(mname, ".", "/");

    if (importObject(e, mpath + ".so")) {
      return;
    } else {
      for (const auto &p : str::paths(mpath + ".*")) {
        if (importScript(e, p)) {
          return;
        }
      }
    }
  }
  throw std::runtime_error("No such module to load: " + mname);
}

// replace type variable references with expanded aliases or opaque definitions
// as necessary
//
// Expanding an alias can make a type far deeper than anything written: an
// alias stands for a type of any depth within the nesting limit, and one with
// parameters multiplies ('type W a = a@?@?...' applied to itself eight times
// is eight times as deep as W). The parser bounded what was written, and
// everything after this walks what it expands to by recursion. So the same
// limit is applied here (see checkNestingDepth in lang/expr.H): to what an
// alias is applied to, before it is expanded, since expanding walks that; to
// what it expands to; and to each type and expression as a whole once its
// definitions have been applied.
//
// A module names the same types over and over, so the depths measured are
// remembered while it is compiled (the NestingDepthScope in compile, below),
// and a check walks only what is new to it.
ExprPtr applyTypeDefns(const ModulePtr &, cc *, const ExprPtr &);

static const MonoTypePtr &boundedAppliedType(const MonoTypePtr &t) {
  checkNestingDepth(t);
  return t;
}

static const ExprPtr &boundedAppliedExpr(const ExprPtr &x) {
  checkNestingDepth(x);
  return x;
}

struct appTyDefnF : public switchTyFn {
  ModulePtr m;
  cc *e;
  appTyDefnF(const ModulePtr &m, cc *e) : m(m), e(e) {}
  MonoTypePtr with(const TVar *v) const override {
    const auto &tn = v->name();

    if (isPrimName(tn)) {
      return e->replaceTypeAliases(Prim::make(tn));
    } else if (e->isTypeAliasName(tn)) {
      // an alias with parameters only means something applied to arguments
      // (the applied form is resolved by with(TApp)); bare, it would survive
      // as an opaque primitive that nothing can satisfy
      size_t n = e->typeAliasArity(tn);
      if (n > 0) {
        throw std::runtime_error(
            "The type alias '" + tn + "' takes " + str::from(n) + " type argument" +
            (n == 1 ? "" : "s") + " but is used here without any (apply it in "
            "parentheses, as '(" + tn + " t)')");
      }
      return e->replaceTypeAliases(Prim::make(tn));
    } else if (e->isTypeName(tn)) {
      return Prim::make(tn, e->namedTypeRepresentation(tn));
    } else {
      return TVar::make(tn);
    }
  }

  MonoTypePtr with(const TApp *ap) const override {
    // the constructor of an application that names an alias is expanded
    // together with its arguments below, so it is not a bare use
    MonoTypePtr f;
    if (const TVar *fv = is<TVar>(ap->fn())) {
      if (e->isTypeAliasName(fv->name())) {
        f = Prim::make(fv->name());
      }
    }
    if (!f) {
      f = switchOf(ap->fn(), *this);
    }
    MonoTypes args = switchOf(ap->args(), *this);
    for (const auto &arg : args) {
      boundedAppliedType(arg);
    }
    return boundedAppliedType(e->replaceTypeAliases(TApp::make(f, args)));
  }

  MonoTypePtr with(const TExpr *x) const override {
    return TExpr::make(applyTypeDefns(
        this->m, this->e, translateExprWithOpts(m->options(), x->expr())));
  }
};
MonoTypePtr applyTypeDefns(const ModulePtr &m, cc *e, const MonoTypePtr &t) {
  auto ua = e->unappTyDefns.find(t);
  if (ua != e->unappTyDefns.end())
    return ua->second;

  MonoTypePtr r = boundedAppliedType(switchOf(t, appTyDefnF(m, e)));
  e->unappTyDefns[t] = r;
  return r;
}

MonoTypes applyTypeDefns(const ModulePtr &m, cc *e, const MonoTypes &ts) {
  MonoTypes r;
  for (const auto &t : ts) {
    r.push_back(applyTypeDefns(m, e, t));
  }
  return r;
}

QualTypePtr applyTypeDefns(const ModulePtr &m, cc *e, const QualTypePtr &t) {
  Constraints cs;
  for (const auto &c : t->constraints()) {
    cs.push_back(std::make_shared<Constraint>(
        c->name(), applyTypeDefns(m, e, c->arguments())));
  }
  return std::make_shared<QualType>(cs, applyTypeDefns(m, e, t->monoType()));
}

struct appTyDefnEF : public switchExprTyFn {
  ModulePtr m;
  cc *e;
  appTyDefnEF(const ModulePtr &m, cc *e) : m(m), e(e) {}
  QualTypePtr withTy(const QualTypePtr &t) const override {
    if (t)
      return applyTypeDefns(this->m, this->e, t);
    else
      return t;
  }
};
ExprPtr applyTypeDefns(const ModulePtr &m, cc *e, const ExprPtr &x) {
  // (the types ascribed in an expression count with its own levels)
  return boundedAppliedExpr(switchOf(x, appTyDefnEF(m, e)));
}

struct appTyDefnMF : public switchMDefTyFn {
  ModulePtr m;
  cc *e;
  appTyDefnMF(const ModulePtr &m, cc *e) : m(m), e(e) {}
  QualTypePtr withTy(const QualTypePtr &t) const override {
    if (t)
      return applyTypeDefns(this->m, this->e, t);
    else
      return t;
  }
};
ModuleDefPtr applyTypeDefns(const ModulePtr &m, cc *e, const ModuleDefPtr &md) {
  return switchOf(md, appTyDefnMF(m, e));
}

ModuleDefs applyTypeDefns(const ModulePtr &m, cc *e, const ModuleDefs &mds) {
  ModuleDefs r;
  for (const auto &md : mds) {
    r.push_back(applyTypeDefns(m, e, md));
  }
  return r;
}

ModulePtr applyTypeDefns(cc *e, const ModulePtr &m) {
  return std::make_shared<Module>(
      m->name(), applyTypeDefns(m, e, m->definitions()));
}

// index type variables and sanity check names to ensure no duplicates
using NameIndexing = std::map<std::string, int>;

NameIndexing nameIndexing(const str::seq &ns) {
  NameIndexing r;
  for (size_t i = 0; i < ns.size(); ++i) {
    if (r.find(ns[i]) != r.end()) {
      throw std::runtime_error("Duplicate name '" + ns[i] + "'");
    } else {
      r[ns[i]] = i;
    }
  }
  return r;
}

NameIndexing nameIndexing(const std::set<std::string> &ns) {
  return nameIndexing(str::seq(ns.begin(), ns.end()));
}

int nameIndex(const NameIndexing &ns, const std::string &vn) {
  auto ni = ns.find(vn);
  if (ni == ns.end()) {
    throw std::runtime_error("Undefined type name, '" + vn + "'");
  } else {
    return ni->second;
  }
}

std::vector<int> nameIndex(const NameIndexing &ns, const str::seq &vns) {
  std::vector<int> r;
  for (const auto &vn : vns) {
    r.push_back(nameIndex(ns, vn));
  }
  return r;
}

MonoTypeSubst substitution(const NameIndexing &ns) {
  MonoTypeSubst s;
  for (const auto &n : ns) {
    s[n.first] = MonoTypePtr(TGen::make(n.second));
  }
  return s;
}

MonoTypeSubst uvarSubstitution(const NameIndexing &ns) {
  MonoTypeSubst s;
  for (const auto &n : ns) {
    s[n.first] = freshTypeVar();
  }
  return s;
}

// convert functional dependencies into index form
void resolveNames(const NameIndexing &ns, const CFunDepDef &nfdep,
                  FunDeps *out) {
  VarIDs lhs = nameIndex(ns, nfdep.first);
  for (const auto &vn : nfdep.second) {
    out->push_back(FunDep(lhs, nameIndex(ns, vn)));
  }
}

FunDeps resolveNames(const NameIndexing &ns, const CFunDepDefs &nfdeps) {
  FunDeps r;
  for (const auto &nfdep : nfdeps) {
    resolveNames(ns, nfdep, &r);
  }
  return r;
}

// convert member definitions
TClass::Members resolveMembers(const MonoTypeSubst &s,
                               const MVarTypeDefs &mvtds) {
  TClass::Members r;
  for (const auto &mvtd : mvtds) {
    if (r.find(mvtd->varName()) != r.end()) {
      throw annotated_error(*mvtd, "Duplicate class member name, '" +
                                       mvtd->varName() + "'");
    } else {
      r[mvtd->varName()] = requireMonotype(substitute(s, mvtd->varType()));
    }
  }
  return r;
}

// make a type class
void compile(const ModulePtr &, cc *e, const ClassDef *cd) {
  try {
    NameIndexing tns = nameIndexing(cd->vars());
    MonoTypeSubst s = substitution(tns);
    Constraints reqs = substitute(s, cd->constraints());
    FunDeps fds = resolveNames(tns, cd->fundeps());
    TClass::Members mems = resolveMembers(s, cd->members());

    e->typeEnv()->bind(
        cd->name(),
        UnqualifierPtr(new TClass(
            reqs, cd->name(), tns.size(), mems,
            mergeFundeps(inferFundeps(e->typeEnv(), reqs), fds), cd->la())));
  } catch (std::exception &ex) {
    throw annotated_error(*cd, ex.what());
  }
}

// compile class instance member definitions
MemberMapping compileMembers(const ModulePtr &m, MonoTypeUnifier *u,
                             const TClassPtr &c, const MonoTypes &targs, cc *e,
                             const MVarDefs &ds, bool asfn) {
  // Class X => Instance Y, X unify Y applied to class member types should yield
  // instance member types
  MonoTypes cargs = freshTypeVars(c->typeVars());
  mgu(targs, cargs, u);

  // compile each member symbol binding
  MemberMapping ms;
  for (const auto &d : ds) {
    std::string n = d->varWithArgs()[0];

    if (ms.find(n) != ms.end()) {
      throw annotated_error(*d, "Duplicate instance member name, '" + n + "'");
    }

    // generate the expression for the member definition
    bool gendef = d->varWithArgs().size() > 1;
    ExprPtr mexp;
    if (gendef) {
      Fn::VarNames vns(d->varWithArgs().begin() + 1, d->varWithArgs().end());
      mexp = ExprPtr(new Fn(vns, d->varExpr(), d->la()));
    } else {
      mexp = d->varExpr();
    }
    mexp = translateExprWithOpts(m, mexp);

    // determine how to store this member depending on whether we're making an
    // instance function, or if we're generating a new function for a ground
    // instance
    if (asfn) {
      ms[n] = mexp;
    } else {
      MonoTypePtr expectedMemberType =
          instantiate(u->substitute(cargs), c->memberType(n));

      if (!gendef) {
        ms[n] = e->normalize(assume(mexp, expectedMemberType, mexp->la()));
      } else {
        std::string fn = "." + n + freshName();
        e->define(fn, assume(mexp, expectedMemberType, mexp->la()));
        ms[n] = e->normalize(ExprPtr(new Var(fn, mexp->la())));
      }
    }
  }
  return ms;
}

// make a type class instance
void compile(const ModulePtr &m, cc *e, const InstanceDef *id) {
  try {
    UnqualifierPtr tyc = e->typeEnv()->lookupUnqualifier(id->className());
    TClassPtr c = std::dynamic_pointer_cast<TClass>(tyc);

    if (c.get() == nullptr) {
      throw std::runtime_error("Cannot define overload in '" + id->className() +
                               "', class does not exist.");
    }

    MonoTypeUnifier u(e->typeEnv());

    NameIndexing tns = nameIndexing(tvarNames(id->args()));
    MonoTypes targs = id->args();
    bool asfn = !id->constraints().empty() || !tvarNames(targs).empty();
    MemberMapping ms = compileMembers(m, &u, c, targs, e, id->members(), asfn);

    // is this a ground instance or an instance function?
    if (!asfn) {
      Definitions ds;
      try {
        c->insert(
            e->typeEnv(),
            std::make_shared<TCInstance>(id->className(), targs, ms, id->la()),
            &ds);
        e->drainUnqualifyDefs(ds);
      } catch (...) {
        e->drainUnqualifyDefs(ds);
        throw;
      }
    } else {
      c->insert(std::make_shared<TCInstanceFn>(
          id->className(), id->constraints(), targs, ms, id->la()));
    }
  } catch (annotated_error &) {
    throw;
  } catch (std::exception &ex) {
    throw annotated_error(*id, ex.what());
  }
}

// compile import statements
void compile(const ModulePtr &, cc *e, const MImport *mimp) {
  // (popped only if it is still counted: abandonThreadWork takes the
  // directories of the imports under way off the list itself)
  const auto done = []() {
    if (importDirsUnderWay > 0) {
      --importDirsUnderWay;
      popModuleDir();
    }
  };
  pushModuleDir(mimp->path());
  ++importDirsUnderWay;
  try {
    import(e, mimp->name());
    done();
  } catch (std::exception &) {
    done();
    throw;
  }
}

// compile type definitions
MonoTypePtr forceMonotype(cc *e, const QualTypePtr &qt,
                          const LexicalAnnotation &la) {
  MonoTypeUnifier u(e->typeEnv());
  e->refineFully(qt->constraints(), &u);

  // make sure that the output type exists and is realizable
  Definitions ds;
  try {
    if (!hobbes::satisfied(e->typeEnv(), qt->constraints(), &ds)) {
      throw annotated_error(la, "Cannot resolve qualifications in type");
    }
  } catch (...) {
    // (what was generated on the way is needed still: see cc::refineFully)
    try {
      e->drainUnqualifyDefs(ds);
    } catch (...) {
    }
    throw;
  }
  e->drainUnqualifyDefs(ds);
  return u.substitute(qt->monoType());
}

void compile(const ModulePtr &, cc *e, const MTypeDef *mtd) {
  switch (mtd->visibility()) {
  case MTypeDef::Transparent:
    e->defineTypeAlias(mtd->name(), mtd->arguments(),
                       forceMonotype(e, mtd->type(), mtd->la()));
    break;
  case MTypeDef::Opaque:
    e->defineNamedType(mtd->name(), mtd->arguments(),
                       forceMonotype(e, mtd->type(), mtd->la()));
    break;
  default:
    break;
  }
}

// compile regular variable definitions
void compile(const ModulePtr &m, cc *e, const MVarDef *mvd) {
  ExprPtr vde = translateExprWithOpts(
      m, (mvd->varWithArgs().size() == 1)
             ? mvd->varExpr()
             : ExprPtr(new Fn(Fn::VarNames(mvd->varWithArgs().begin() + 1,
                                           mvd->varWithArgs().end()),
                              mvd->varExpr(), mvd->la())));

  // make sure that globals with inaccessible names (evaluated for side-effects)
  // have monomorphic type (otherwise they'll quietly fail to run)
  if (!mvd->varWithArgs().empty() && !mvd->varWithArgs()[0].empty() &&
      mvd->varWithArgs()[0][0] == '.') {
    requireMonotype(e->typeEnv(),
                    e->unsweetenExpression(mvd->varWithArgs()[0], vde));
  }

  // ok we're fine, define this variable
  e->define(mvd->varWithArgs()[0], vde);
}

// compile forward-declarations
void compile(const ModulePtr &, cc *e, const MVarTypeDef *vtd) {
  try {
    e->forwardDeclare(vtd->varName(), vtd->varType());
  } catch (std::exception &ex) {
    throw annotated_error(*vtd, ex.what());
  }
}

// keep unsafe function symbols
struct SafeExpr {
  using Status = SafeSet::Status;
  struct UnsafeDefs {
    UnsafeDefs() = default;
    UnsafeDefs(std::string const &var, std::string const &fn_)
        : var(var), fn(fn_), status(Status::UnSafe) {}

    const std::string &varName() const { return var; }
    const std::string &safeFn() const { return fn; }
    const std::set<std::string> &unSafeRefs() const { return closure; }
    const Status &varStatus() const { return status; }
    const LexicalAnnotation &la() const { return lexAnno; }
    const std::string &exprDef() const { return typeDesc; }

    std::string &varName() { return var; }
    std::set<std::string> &unSafeRefs() { return closure; }
    Status &varStatus() { return status; }
    LexicalAnnotation &la() { return lexAnno; }
    std::string &exprDef() { return typeDesc; }

    friend std::ostream &operator<<(std::ostream &os, const UnsafeDefs &s) {
      os << s.var << "  " << s.status << "  " << str::show(s.closure) << ". "
         << s.typeDesc;
      return os;
    }

    std::string desc() const {
      std::stringstream ss;
      ss << *this;
      return ss.str();
    }

  private:
    std::string var;
    std::string fn;
    Status status{Status::Undefined};
    std::set<std::string> closure;
    LexicalAnnotation lexAnno;
    std::string typeDesc;
  };

  using Map = std::map<std::string, UnsafeDefs>;

  static auto with(std::function<void(Map &)> const &mapModifier) -> void {
    instance()._with(mapModifier);
  };

  template <class R>
  static auto with(std::string const &n,
                   std::function<R(const SafeExpr::UnsafeDefs &)> const &hit,
                   std::function<R(void)> const &miss) -> R {
    return instance()._with(n, hit, miss);
  }

private:
  auto _with(std::function<void(Map &)> const &mapModifier) -> void {
    mapModifier(map);
  }

  template <class R>
  auto _with(std::string const &n,
             std::function<R(const SafeExpr::UnsafeDefs &)> const &hit,
             std::function<R(void)> const &miss) -> R {
    auto it = map.find(n);
    if (it != std::end(map) && it->second.varStatus() != SafeExpr::Status::Safe)
      return hit(it->second);
    else
      return miss();
  }

  static auto instance() -> SafeExpr & {
    // pexec/writefile/removefile/openfd/readfile/fdReadLine (bin/hi/funcdefs.C)
    // and linkTarget/slurpFile (bin/hi/www.C) are process/filesystem
    // primitives meant for "local evaluations" (funcdefs.C's own comment)
    // but bound into the same compiler context handed to hi's
    // unauthenticated net REPL and web server; deny-listing them here is
    // what makes 'option Safe' (on by default, bin/hi/evaluator.H) actually
    // withhold them from those remote surfaces (STRFR-433924).
    //
    // fdReadLine reads a caller-chosen fd number rather than a path, so
    // denying openfd doesn't make it inert on its own: a guessed low fd in
    // an event-driven server can already be open for something else (e.g.
    // another client's in-flight connection socket), letting one request
    // read bytes that belong to a different connection.
    thread_local SafeExpr ms{Map{{"element", {"element", "elementM"}},
                                 {"newArray", {"newArray", {}}},
                                 {"newArrayZ", {"newArrayZ", {}}},
                                 {"newPrim", {"newPrim", {}}},
                                 {"newPrimZ", {"newPrimZ", {}}},
                                 {"unsafeCast", {"unsafeCast", {}}},
                                 // how many digits of a float the whole
                                 // process shows (boot/show.hob), in a record
                                 // that whoever can name can write to
                                 {"floatFormatConfig", {"floatFormatConfig", {}}},
                                 // what finds a regex's capture groups reads
                                 // a table that the compiler made, wherever
                                 // the table says to, and writes where its
                                 // program says to: handed a table that a
                                 // program made instead, it reads and writes
                                 // anywhere
                                 {"regexCaptureSpans", {"regexCaptureSpans", {}}},
                                 {"regexCaptureSpansOf", {"regexCaptureSpansOf", {}}},
                                 // 'element' above is rewritten to elementM,
                                 // which bounds the index (boot/amapping.hob:
                                 // elementM x i = getElementByIndex(x, saelem,
                                 // i, size(x))). saelem and saacopy are the
                                 // raw accessors that rewrite is built out of:
                                 // saelem emits a bare GEP+load at a
                                 // caller-chosen index, and saacopy memCopy's
                                 // a caller-chosen number of bytes into the
                                 // fixed array, neither with any bound. Naming
                                 // them directly walks around the checked
                                 // wrapper, so they cannot pass Safe either.
                                 // ('salength' is not here: it returns the
                                 // static length and touches no memory.)
                                 {"saelem", {"saelem", {}}},
                                 {"saacopy", {"saacopy", {}}},
                                 // these assign to each member of a record
                                 // they are given, whatever its type, from
                                 // code that the check on assigning over a
                                 // variant (cexpr.C) does not see: 'convert'
                                 // and 'select', which give them a record
                                 // nothing else refers to, are how to reach
                                 // them
                                 {"convertInto", {"convertInto", {}}},
                                 {"selectInto", {"selectInto", {}}},
                                 // stdstrelem is the same shape for the
                                 // <std.string> Array instance: a bare GEP+load
                                 // at a caller-chosen index (func.C,
                                 // stdstrelemF), wrapped by that instance's
                                 // bounds-checking elementM (amapping.hob:
                                 // elementM x i = getElementByIndex(x,
                                 // stdstrelem, i, stdstrsize(x))). Naming it
                                 // directly walks around the check, the same
                                 // way saelem does for [:a|n:] (STRFR-434029).
                                 // stdstrsize, like salength, only reads the
                                 // size and is left alone.
                                 {"stdstrelem", {"stdstrelem", {}}},
                                 // cstrelem is the same shape again for the
                                 // <char> C-string Array instance: a bare
                                 // x[i] load at a caller-chosen index
                                 // (funcdefs.C, cstrelem), wrapped by that instance's
                                 // bounds-checking elementM (amapping.hob:
                                 // elementM x i = getElementByIndex(x,
                                 // cstrelem, i, cstrlen(x))). C strings are an
                                 // ordinary Safe-visible type, so its raw
                                 // accessor is denied too.
                                 {"cstrelem", {"cstrelem", {}}},
                                 // and so are the two for a pointer and a
                                 // length, the (<char>*long)/(long*<char>)
                                 // Array instances: cptrrefby compares its
                                 // index with nothing, and cptrelem with a
                                 // length that its caller chooses. (Those
                                 // instances are themselves not there under
                                 // Safe: see cc::trustPointerLengthPairs.)
                                 {"cptrrefby", {"cptrrefby", {}}},
                                 {"cptrelem", {"cptrelem", {}}},
                                 // and 'unsafeSetLength' writes a
                                 // caller-chosen long into a variable-length
                                 // array's length field (func.C, asetlen),
                                 // which is the very bound elementM checks
                                 // against for [a] (size = length). Leaving it
                                 // reachable makes the rewrite of 'element'
                                 // decoration too: set the length, then index
                                 // within the length you just claimed.
                                 {"unsafeSetLength", {"unsafeSetLength", {}}},
                                 // raw-pointer Client bridges (generated-code
                                 // only; both current dot-prefixed and legacy
                                 // plain names) must never pass Safe mode
                                 {"unsafeClientRead", {"unsafeClientRead", {}}},
                                 {"unsafeAppendClientReadFn", {"unsafeAppendClientReadFn", {}}},
                                 {".unsafeClientRead", {".unsafeClientRead", {}}},
                                 {".unsafeAppendClientReadFn", {".unsafeAppendClientReadFn", {}}},
                                 {".unsafeRequireUsableClient", {".unsafeRequireUsableClient", {}}},
                                 {".printConnection", {".printConnection", {}}},
                                 {"pexec", {"pexec", {}}},
                                 {"writefile", {"writefile", {}}},
                                 {"removefile", {"removefile", {}}},
                                 {"openfd", {"openfd", {}}},
                                 {"readfile", {"readfile", {}}},
                                 {"fdReadLine", {"fdReadLine", {}}},
                                 {"linkTarget", {"linkTarget", {}}},
                                 {"slurpFile", {"slurpFile", {}}},
                                 // where hi was started from says something
                                 // about the host, which is no business of a
                                 // remote expression's
                                 {"runPath", {"runPath", {}}},
                                 // closefd is openfd's twin and closes a
                                 // caller-chosen descriptor number. Denying
                                 // openfd but not this one leaves the same
                                 // fd-guessing problem fdReadLine is denied
                                 // for, in the other direction: closefd(5)
                                 // can shut another in-flight client's
                                 // socket, the listener itself, or a storage
                                 // descriptor whose number the next open then
                                 // reuses.
                                 {"closefd", {"closefd", {}}},
                                 // the structured-storage entry points open a
                                 // caller-named path too: writeFileRT does
                                 // 'new writer(fname)' on whatever string it
                                 // is handed (db/bindings.C), and both are
                                 // bound as ordinary user-nameable functions.
                                 // The content an untrusted caller controls
                                 // is weaker than writefile's -- the bytes
                                 // are hobbes storage format, not arbitrary
                                 // text -- but creating or clobbering a file
                                 // at a chosen path is the same capability
                                 // the names above are denied for. Both the
                                 // plain names and the dot-prefixed bridges
                                 // they compile down to have to be listed.
                                 //
                                 // Note this does not close off learning
                                 // whether a path exists: a (LoadFile "path"
                                 // t) annotation still opens an input file
                                 // during constraint resolution, and only the
                                 // write side of that is gated
                                 // (cc::enableFileWrites). What it closes is
                                 // creating and clobbering by name.
                                 {"writeFile", {"writeFile", {}}},
                                 {"readFile", {"readFile", {}}},
                                 {".writeFileRT", {".writeFileRT", {}}},
                                 {".readFileRT", {".readFileRT", {}}},
                                 // what compressed series are read and written
                                 // with (db/cbindings.C, boot/zstorage.hob). The
                                 // makers, and ucSeqLength, take a file as a
                                 // 'long' that they use as the address of the
                                 // C++ object for it, so a program that could
                                 // name one would pick what memory it reads and
                                 // writes. The rest take what the makers return,
                                 // and a destroyer given one twice frees it
                                 // twice. Reading and writing a 'cseq' does not
                                 // name any of them.
                                 {"ddmMake", {"ddmMake", {}}},
                                 {"ddmInit", {"ddmInit", {}}},
                                 {"ddmDestroy", {"ddmDestroy", {}}},
                                 {"ucReaderMake", {"ucReaderMake", {}}},
                                 {"ucReaderStep", {"ucReaderStep", {}}},
                                 {"ucReaderSeek", {"ucReaderSeek", {}}},
                                 {"ucReaderEOF", {"ucReaderEOF", {}}},
                                 {"ucReaderFileRef", {"ucReaderFileRef", {}}},
                                 {"ucReaderModel", {"ucReaderModel", {}}},
                                 {"ucReaderRead", {"ucReaderRead", {}}},
                                 {"ucReaderDestroy", {"ucReaderDestroy", {}}},
                                 {"ucFixedArrayLength", {"ucFixedArrayLength", {}}},
                                 {"ucArrayLength", {"ucArrayLength", {}}},
                                 {"ucArrayCapacity", {"ucArrayCapacity", {}}},
                                 {"ucSeqLength", {"ucSeqLength", {}}},
                                 {"ucBatchSize", {"ucBatchSize", {}}},
                                 {"ucWriterMake", {"ucWriterMake", {}}},
                                 {"ucWriterStep", {"ucWriterStep", {}}},
                                 {"ucWriterModel", {"ucWriterModel", {}}},
                                 {"ucWriterModelData", {"ucWriterModelData", {}}},
                                 {"ucWriterWrite", {"ucWriterWrite", {}}},
                                 {"ucWriterWriteTag", {"ucWriterWriteTag", {}}},
                                 {"ucWriterDestroy", {"ucWriterDestroy", {}}},
                                 {"ucAllocModel", {"ucAllocModel", {}}},
                                 {"ucPrepModel", {"ucPrepModel", {}}},
                                 {"ucPrepModelTop", {"ucPrepModelTop", {}}},
                                 {"ucDeallocModel", {"ucDeallocModel", {}}},
                                 {"ucRead", {"ucRead", {}}},
                                 {"ucWrite", {"ucWrite", {}}},
                                 {"ucTupAllocModel", {"ucTupAllocModel", {}}},
                                 {"ucTupPrepModel", {"ucTupPrepModel", {}}},
                                 {"ucTupDeallocModel", {"ucTupDeallocModel", {}}},
                                 {"ucTupRead", {"ucTupRead", {}}},
                                 {"ucTupWrite", {"ucTupWrite", {}}},
                                 {"ucInitVarAppRF", {"ucInitVarAppRF", {}}},
                                 {"ucInitVarAppWF", {"ucInitVarAppWF", {}}},
                                 // these read and write whatever descriptor has
                                 // the number they are given, which can be
                                 // another client's connection or a file that the
                                 // process has open, as with fdReadLine above
                                 {"fdReadBool", {"fdReadBool", {}}},
                                 {"fdReadByte", {"fdReadByte", {}}},
                                 {"fdReadChar", {"fdReadChar", {}}},
                                 {"fdReadShort", {"fdReadShort", {}}},
                                 {"fdReadInt", {"fdReadInt", {}}},
                                 {"fdReadLong", {"fdReadLong", {}}},
                                 {"fdReadInt128", {"fdReadInt128", {}}},
                                 {"fdReadFloat", {"fdReadFloat", {}}},
                                 {"fdReadDouble", {"fdReadDouble", {}}},
                                 {"fdReadBlockLen", {"fdReadBlockLen", {}}},
                                 {"fdReadBlockLenOf", {"fdReadBlockLenOf", {}}},
                                 {"fdRejectBlockTag", {"fdRejectBlockTag", {}}},
                                 {"fdWriteBool", {"fdWriteBool", {}}},
                                 {"fdWriteByte", {"fdWriteByte", {}}},
                                 {"fdWriteChar", {"fdWriteChar", {}}},
                                 {"fdWriteShort", {"fdWriteShort", {}}},
                                 {"fdWriteInt", {"fdWriteInt", {}}},
                                 {"fdWriteLong", {"fdWriteLong", {}}},
                                 {"fdWriteInt128", {"fdWriteInt128", {}}},
                                 {"fdWriteFloat", {"fdWriteFloat", {}}},
                                 {"fdWriteDouble", {"fdWriteDouble", {}}},
                                 {"fdWriteBytes", {"fdWriteBytes", {}}},
                                 {"fdWriteChars", {"fdWriteChars", {}}},
                                 {"readFrom", {"readFrom", {}}},
                                 {"readFromInto", {"readFromInto", {}}},
                                 {"writeTo", {"writeTo", {}}},
                                 {"readEnumByTag", {"readEnumByTag", {}}},
                                 {"readVarByTag", {"readVarByTag", {}}},
                                 {"writeVarWithTag", {"writeVarWithTag", {}}},
                                 // these free, or swap for another, the memory
                                 // that the values of a running program are in,
                                 // or hand out memory that nothing was written
                                 // to
                                 {"unsafeClearMemoryPool", {"unsafeClearMemoryPool", {}}},
                                 {"unsafeSetRegion", {"unsafeSetRegion", {}}},
                                 {"unsafeMakeMemRegion", {"unsafeMakeMemRegion", {}}},
                                 {"unsafeAbortAtMemUsage", {"unsafeAbortAtMemUsage", {}}},
                                 {"malloc", {"malloc", {}}},
                                 {"mallocz", {"mallocz", {}}}}};
    return ms;
  }

  SafeExpr() = default;
  SafeExpr(Map const &map) : map(map) {}
  Map map;
};

struct UnsafeRefs : public SafeExpr::UnsafeDefs {
  friend auto operator<(SafeExpr::UnsafeDefs const &l,
                        SafeExpr::UnsafeDefs const &r) -> bool {
    return l.varName() < r.varName();
  }

  auto stepFn(std::pair<std::deque<std::string>, std::set<std::string> &> &v)
      -> void {
    if (v.first.empty())
      return;
    auto e = v.first.front();
    SafeExpr::template with<void>(
        e,
        [&](const SafeExpr::UnsafeDefs &unsafeDef) {
          for (const auto &f : unsafeDef.unSafeRefs()) {
            if (v.second.find(f) == v.second.end()) {
              v.first.push_back(f);
            }
          }
        },
        []() {});

    v.first.pop_front();
    v.second.insert(e);
  }

  void stepAll() {
    auto &var = varName();
    std::pair<std::deque<std::string>, std::set<std::string> &> r = {
        {var}, unSafeRefs()};
    while (not r.first.empty())
      stepFn(r);
    unSafeRefs().erase(var);
    SafeExpr::template with<void>(
        var,
        [&](const SafeExpr::UnsafeDefs &unsafeDef) {
          la() = unsafeDef.la();
          exprDef() = unsafeDef.exprDef();
        },
        []() {});
  }

  auto show(std::ostream &os) -> void {
    os << la().filename() << ", " << la().lineDesc() << ": " << varName()
       << " is not allowed";
    if (!unSafeRefs().empty())
      os << ", its transitive closure has disabled expressions: "
         << str::show(unSafeRefs());
    os << "." << exprDef() << std::endl;
  }
};

void SafeSet::setUnsafeFn(std::string const &varName) {
  SafeExpr::with([varName](SafeExpr::Map &m) {
    auto &v = m[varName];
    v.varName() = varName;
    v.varStatus() = SafeExpr::Status::UnSafe;
  });
}

void SafeSet::setSafeFn(std::string const &varName) {
  SafeExpr::with([varName](SafeExpr::Map &m) {
    auto &v = m[varName];
    v.varName() = varName;
    v.varStatus() = SafeExpr::Status::Safe;
  });
}

void SafeSet::forEach(
    std::function<void(std::string const & /*var*/, Status const & /*status*/,
                       std::string const & /*desc*/)> const &fn) {
  SafeExpr::with([&](SafeExpr::Map &m) {
    for (auto &d : m) {
      fn(d.second.varName(), d.second.varStatus(), d.second.desc());
    }
  });
}
std::string const &SafeSet::get(std::string const &binding) {
  return SafeExpr::with<std::string const &>(
      binding,
      [&binding](SafeExpr::UnsafeDefs const &udefs) -> std::string const & {
        return udefs.safeFn().empty() ? binding : udefs.safeFn();
      },
      [&binding]() -> std::string const & { return binding; });
}
namespace details {
struct Bool {
  static auto mkF() -> Bool { return Bool(0); }
  static auto mkT() -> Bool { return Bool(1); }
  Bool(Bool const &) = default;
  Bool(bool v) : i(v ? 1 : 0) {}
  auto operator=(Bool const &) -> Bool & = default;
  auto operator=(bool v) -> Bool & { return (*this = Bool(v)); }
  operator bool() const { return (i != 0); }

private:
  Bool(int i) : i(i) {}
  int i = 0;
};
} // namespace details

struct buildTransitiveUnsafePragmaClosure : public switchExprC<details::Bool> {
  buildTransitiveUnsafePragmaClosure(MVarDef const &mvd) : mvd(mvd) {}

  ~buildTransitiveUnsafePragmaClosure() {
    SafeExpr::with([&](SafeExpr::Map &m) {
      auto iter = m.find(mvd.varWithArgs()[0]);
      if (iter != m.end()) {
        auto &var = iter->second;
        std::stringstream ss;
        mvd.show(ss);
        var.exprDef() = ss.str();
      }
    });
  }
  MVarDef const &mvd;

  details::Bool withConst(const Expr *) const override { return true; };
  details::Bool with(const Var *v) const override {
    return SafeExpr::with<bool>(
        v->value(),
        [&](const SafeExpr::UnsafeDefs &) {
          SafeExpr::with([&](SafeExpr::Map &m) {
            auto varName = mvd.varWithArgs()[0];
            auto r = m.insert({varName, {}});
            auto &var = r.first->second;
            if (r.second) {
              var.varName() = varName;
              var.la() = mvd.la();
            }
            auto &status = var.varStatus();
            if (status != SafeExpr::Status::Safe) {
              status = SafeExpr::Status::UnSafe;
              var.unSafeRefs().insert(v->value());
            }
          });
          return true;
        },
        []() { return false; });
  }
  details::Bool with(const Let *v) const override {
    switchOf(v->varExpr(), *this);
    switchOf(v->bodyExpr(), *this);
    return true;
  }
  details::Bool with(const LetRec *v) const override {
    str::set vns = toSet(v->varNames());
    LetRec::Bindings bs;
    for (const auto &b : v->bindings()) {
      switchOf(b.second, *this);
    }
    switchOf(v->bodyExpr(), *this);
    return true;
  }
  details::Bool with(const Fn *v) const override {
    switchOf(v->body(), *this);
    return true;
  }
  details::Bool with(const App *v) const override {
    switchOf(v->fn(), *this);
    switchOf(v->args(), *this);
    return true;
  }
  details::Bool with(const Assign *v) const override {
    switchOf(v->left(), *this);
    switchOf(v->right(), *this);
    return true;
  }
  details::Bool with(const MkArray *v) const override {
    switchOf(v->values(), *this);
    return true;
  }
  details::Bool with(const MkVariant *v) const override {
    switchOf(v->value(), *this);
    return true;
  }
  details::Bool with(const MkRecord *v) const override {
    switchOf(v->fields(), *this);
    return true;
  }
  details::Bool with(const AIndex *) const override { return true; }
  details::Bool with(const Case *v) const override {
    const Case::Bindings &cbs = v->bindings();
    Case::Bindings rcbs;
    for (const auto &cb : cbs) {
      switchOf(cb.exp, *this);
    }
    ExprPtr de = v->defaultExpr();
    if (de.get() != nullptr) {
      switchOf(de, *this);
    }
    switchOf(v->variant(), *this);
    return true;
  }
  details::Bool with(const Switch *v) const override {
    Switch::Bindings rsbs;
    for (const auto& sb : v->bindings()) {
      switchOf(sb.exp, *this);
    }
    ExprPtr de = v->defaultExpr();
    if (de) {
      switchOf(de, *this);
    }
    switchOf(v->expr(), *this);
    return true;
  }
  details::Bool with(const Proj *v) const override {
    switchOf(v->record(), *this);
    return true;
  }
  details::Bool with(const Assump *v) const override {
    switchOf(v->expr(), *this);
    return true;
  }
  details::Bool with(const Pack *v) const override {
    switchOf(v->expr(), *this);
    return true;
  }
  details::Bool with(const Unpack *v) const override {
    switchOf(v->package(), *this);
    switchOf(v->expr(), *this);
    return true;
  }
};

// compile pragma defines
void compile(const ModulePtr &, cc *, const MUnsafePragmaDef *mpd) {
  SafeSet::setUnsafeFn(mpd->symbolValue());
  SafeExpr::with([&](SafeExpr::Map &m) {
    auto &v = m[mpd->symbolValue()];
    v.la() = mpd->la();
  });
}

static bool safeInEffect(const ModulePtr&);

void compile(const ModulePtr &m, cc *, const MSafePragmaDef *mpd) {
  // SafeSet::setSafeFn marks the name Safe in process-wide state, and the
  // deny check treats a Safe entry as not deny-listed at all -- so a module
  // consisting of nothing but {-# SAFE pexec #-} used to lift the denial for
  // the rest of the process, at the prompt and in every module loaded after
  // it. Pragmas are applied after the definition loop, so the module itself
  // never had to name the primitive to do it. A module cannot be allowed to
  // do that while it is itself being compiled under Safe (STRFR-434028).
  if (safeInEffect(m)) {
    throw annotated_error(mpd->la(),
      "{-# SAFE " + mpd->symbolValue() + " #-} is not allowed while 'option Safe' is in effect: "
      "a module cannot lift a Safe-mode denial for the process that loaded it");
  }
  SafeSet::setSafeFn(mpd->symbolValue());
  SafeExpr::with([&](SafeExpr::Map &m) {
    auto &v = m[mpd->symbolValue()];
    v.la() = mpd->la();
  });
}

// for now, just treat each definition independently and stick it in the input
// environment
//   (this disallows things like mutual recursion)
// A module's definitions are translated with that module's own options, and a
// module almost never declares 'option Safe' of its own -- so an application
// compiling expressions under Safe used to get no filtering at all on the
// modules it loaded (STRFR-434027), nor on the modules those imported
// (STRFR-434017, STRFR-434009). A Safe session could be walked out of simply
// by putting the work in a file and loading it.
//
// Seeding here rather than at the call site is deliberate: import() reaches
// compile() again for each imported script, so the options follow scripts
// through the whole chain without every caller threading them. It does not
// follow an object import: import() tries <name>.so first and dlopen's it,
// which runs native code no option can filter (STRFR-434018, still open).
//
// The module is put back as it was found. A ModulePtr is a shared handle the
// caller keeps, and may be compiled again into a different cc.
namespace {
struct ScopedModuleOptions {
  ModulePtr m;
  std::vector<std::string> saved;

  ScopedModuleOptions(cc *e, ModulePtr m) : m(std::move(m)), saved(this->m->options()) {
    std::vector<std::string> merged = this->saved;
    for (const auto& o : e->moduleOptions()) {
      if (std::find(merged.begin(), merged.end(), o) == merged.end()) {
        merged.push_back(o);
      }
    }
    this->m->setOptions(merged);
  }
  ~ScopedModuleOptions() { this->m->setOptions(this->saved); }

  ScopedModuleOptions(const ScopedModuleOptions&) = delete;
  ScopedModuleOptions& operator=(const ScopedModuleOptions&) = delete;
};
}

static bool safeInEffect(const ModulePtr& m) {
  const auto& os = m->options();
  return std::find(os.begin(), os.end(), std::string("Safe")) != os.end();
}

// a module under Safe is compiled without the arrays that a pointer and a
// length make (see cc::trustPointerLengthPairs)
namespace {
struct ScopedPointerLengthPairs {
  cc*  e;
  bool was;

  ScopedPointerLengthPairs(cc* e, bool safe) : e(e), was(e->trustPointerLengthPairs()) {
    if (safe && this->was) {
      this->e->trustPointerLengthPairs(false);
    }
  }
  ~ScopedPointerLengthPairs() {
    if (this->e->trustPointerLengthPairs() != this->was) {
      this->e->trustPointerLengthPairs(this->was);
    }
  }

  ScopedPointerLengthPairs(const ScopedPointerLengthPairs&) = delete;
  ScopedPointerLengthPairs& operator=(const ScopedPointerLengthPairs&) = delete;
};
}

void compile(cc *e, const ModulePtr &m, std::function<bool()> stopFn) {
  ScopedModuleOptions _opts(e, m);
  ScopedPointerLengthPairs _pairs(e, safeInEffect(m));
  NestingDepthScope depthsKnown;

  for (const auto& tmd : m->definitions()) {
    if (stopFn()) {
      return;
    }
    ModuleDefPtr md;
    try {
      md = applyTypeDefns(m, e, tmd);
    } catch (const annotated_error &) {
      throw;
    } catch (const std::exception &ex) {
      throw annotated_error(*tmd, ex.what());
    }

    if (const MImport *imp = is<MImport>(md)) {
      compile(m, e, imp);
    } else if (const ClassDef *cd = is<ClassDef>(md)) {
      compile(m, e, cd);
    } else if (const InstanceDef *id = is<InstanceDef>(md)) {
      compile(m, e, id);
    } else if (const MTypeDef *td = is<MTypeDef>(md)) {
      compile(m, e, td);
    } else if (const MVarDef *vd = is<MVarDef>(md)) {
      compile(m, e, vd);
    } else if (const MVarTypeDef *vtd = is<MVarTypeDef>(md)) {
      compile(m, e, vtd);
    } else if (const MUnsafePragmaDef *vpd = is<MUnsafePragmaDef>(md)) {
      (void)vpd;
    } else if (const MSafePragmaDef *vpd = is<MSafePragmaDef>(md)) {
      (void)vpd;
    } else {
      throw std::runtime_error("Cannot compile module definition: " + show(md));
    }
  }

  // compile unsafe pragma
  for (const auto& tmd : m->definitions()) {
    if (stopFn()) {
      return;
    }
    if (const MUnsafePragmaDef *vpd = is<MUnsafePragmaDef>(tmd)) {
      compile(m, e, vpd);
    }
  }

  // compile safe pragma
  for (const auto& tmd : m->definitions()) {
    if (stopFn()) {
      return;
    }
    if (const MSafePragmaDef *vpd = is<MSafePragmaDef>(tmd)) {
      compile(m, e, vpd);
    }
  }

  // generate unsafe transitive closure
  for (const auto& tmd : m->definitions()) {
    if (stopFn()) {
      return;
    }
    if (const MVarDef *vd = is<MVarDef>(tmd)) {
      switchOf(vd->varExpr(), buildTransitiveUnsafePragmaClosure(*vd));
    }
  }
}

std::vector<std::string> getDefaultOptions() { return str::strings(); }

// make hobbes run in "safe" mode
struct makeSafe : public switchExprC<ExprPtr> {
  std::map<std::string, UnsafeRefs> collectUnsafes;

  makeSafe() = default;

  auto show() -> std::string {
    std::stringstream ss;
    for (auto &kv : collectUnsafes) {
      kv.second.show(ss);
    }
    return ss.str();
  }

  ExprPtr withConst(const Expr *v) const override { return ExprPtr(v->clone()); }

  ExprPtr with(const Var *v) const override {
    return SafeExpr::template with<ExprPtr>(
        v->value(),
        [&, this](const SafeExpr::UnsafeDefs &unsafeDef) {
          ExprPtr vc(v->clone());
          if (const auto *vcc = is<Var>(vc.get())) {
            if (not unsafeDef.safeFn().empty()) {
              const_cast<Var *>(vcc)->value(unsafeDef.safeFn());
            } else {
              auto &entry =
                  const_cast<makeSafe *>(this)->collectUnsafes[v->value()];
              if (not v->value().empty()) {
                entry.varName() = v->value();
                entry.stepAll();
              }
            }
          }
          return vc;
        },
        [&]() { return ExprPtr(v->clone()); });
  }

  ExprPtr with(const Let *v) const override {
    return ExprPtr(new Let(v->var(), switchOf(v->varExpr(), *this),
                           switchOf(v->bodyExpr(), *this), v->la()));
  }

  ExprPtr with(const LetRec *v) const override {
    str::set vns = toSet(v->varNames());
    LetRec::Bindings bs;
    for (const auto &b : v->bindings()) {
      bs.push_back(LetRec::Binding(b.first, switchOf(b.second, *this)));
    }
    return ExprPtr(new LetRec(bs, switchOf(v->bodyExpr(), *this), v->la()));
  }

  ExprPtr with(const Fn *v) const override {
    return ExprPtr(new Fn(v->varNames(), switchOf(v->body(), *this), v->la()));
  }

  ExprPtr with(const App *v) const override {
    return ExprPtr(
        new App(switchOf(v->fn(), *this), switchOf(v->args(), *this), v->la()));
  }

  // (marked, so that what may not be assigned over under Safe is refused when
  //  the assignment is compiled and its type is known: see func.H)
  //
  // The place assigned to is kept a place. An index read under Safe gives an
  // optional value (atm, below), which is nothing to assign to: 'xs[i] <- v'
  // did not type, and so no array could be written to under Safe at all. On
  // the way to the place assigned, an index stays the index the compiler
  // checks against the array's length, which stops with an error when it is
  // out of range, and a field stays a field. What the array, the record and
  // the index are worked out from is translated as any other expression is.
  ExprPtr assignedPlace(const ExprPtr &e) const {
    if (const AIndex *ai = is<AIndex>(e)) {
      return ExprPtr(new AIndex(assignedPlace(ai->array()),
                                switchOf(ai->index(), *this), ai->la()));
    } else if (const Proj *pj = is<Proj>(e)) {
      return ExprPtr(
          new Proj(assignedPlace(pj->record()), pj->field(), pj->la()));
    }
    return switchOf(e, *this);
  }

  ExprPtr with(const Assign *v) const override {
    return ExprPtr(new Assign(assignedPlace(v->left()),
                              fncall(var(safeAssignMarker(), v->la()),
                                     list(switchOf(v->right(), *this)),
                                     v->la()),
                              v->la()));
  }

  ExprPtr with(const MkArray *v) const override {
    return ExprPtr(new MkArray(switchOf(v->values(), *this), v->la()));
  }

  ExprPtr with(const MkVariant *v) const override {
    return ExprPtr(
        new MkVariant(v->label(), switchOf(v->value(), *this), v->la()));
  }

  ExprPtr with(const MkRecord *v) const override {
    return ExprPtr(new MkRecord(switchOf(v->fields(), *this), v->la()));
  }

  ExprPtr with(const AIndex *v) const override {
    return fncall(
        var("atm", v->la()),
        list(switchOf(v->array(), *this), switchOf(v->index(), *this)),
        v->la());
  }

  ExprPtr with(const Case *v) const override {
    const Case::Bindings &cbs = v->bindings();
    Case::Bindings rcbs;
    for (const auto &cb : cbs) {
      rcbs.push_back(
          Case::Binding(cb.selector, cb.vname, switchOf(cb.exp, *this)));
    }
    ExprPtr de = v->defaultExpr();
    if (de.get() != nullptr) {
      de = switchOf(de, *this);
    }
    return ExprPtr(new Case(switchOf(v->variant(), *this), rcbs, de, v->la()));
  }

  ExprPtr with(const Switch *v) const override {
    Switch::Bindings rsbs;
    for (const auto& sb : v->bindings()) {
      rsbs.push_back(Switch::Binding(sb.value, switchOf(sb.exp, *this)));
    }
    ExprPtr de = v->defaultExpr();
    if (de) {
      de = switchOf(de, *this);
    }
    return ExprPtr(new Switch(switchOf(v->expr(), *this), rsbs, de, v->la()));
  }

  ExprPtr with(const Proj *v) const override {
    return ExprPtr(new Proj(switchOf(v->record(), *this), v->field(), v->la()));
  }

  ExprPtr with(const Assump *v) const override {
    return ExprPtr(new Assump(switchOf(v->expr(), *this), v->ty(), v->la()));
  }

  ExprPtr with(const Pack *v) const override {
    return ExprPtr(new Pack(switchOf(v->expr(), *this), v->la()));
  }

  ExprPtr with(const Unpack *v) const override {
    return ExprPtr(new Unpack(v->varName(), switchOf(v->package(), *this),
                              switchOf(v->expr(), *this), v->la()));
  }
};

struct makeSafeArrays : public makeSafe {
  struct SafeArray {
    using Map = SafeExpr::Map;

    static auto with(const Var *v) -> ExprPtr {
      thread_local Map safeArrayTable{
          Map{{{"element", {"element", "elementM"}}}}};
      ExprPtr vc(v->clone());
      if (const auto *vcc = is<Var>(vc.get())) {
        auto iter = safeArrayTable.find(v->value());
        if (iter != std::end(safeArrayTable)) {
          const_cast<Var *>(vcc)->value(iter->second.safeFn());
        }
      }
      return vc;
    }
  };

  ExprPtr with(const Var *v) const override { return SafeArray::with(v); }
};

OptDescs getAllOptions() {
  OptDescs d;
  d["Safe"] = "Interpret hobbes in safe mode";
  d["SafeArrays"] =
      "Interpret array indexing 'safely' (always bounds-checked and mapped to "
      "an optional type in case of out-of-bounds access)";
  d["IgnoreUnreachableMatches"] = "Ignore unreachable pattern match rows";
  return d;
}

ExprPtr translateExprWithOpts(const ModulePtr &m, const ExprPtr &e) {
  return translateExprWithOpts(m->options(), e);
}

ExprPtr translateExprWithOpts(
    const std::vector<std::string> &opts, const ExprPtr &e,
    std::function<void(std::string const &)> const &exceptionFn) {
  auto dispatch =
      std::map<std::string,
               std::function<ExprPtr(std::string const &, const ExprPtr &)>>{
          {"Safe",
           [&exceptionFn](std::string const &, const ExprPtr &e) -> ExprPtr {
             auto ms = makeSafe();
             auto r = switchOf(e, ms);
             if (!ms.collectUnsafes.empty()) {
               exceptionFn(ms.show());
             };
             return r;
           }},
          {"SafeArrays",
           [](std::string const &, const ExprPtr &e) -> ExprPtr {
             return switchOf(e, makeSafeArrays());
           }},
          {"IgnoreUnreachableMatches",
           [](std::string const &, const ExprPtr &e) -> ExprPtr {
             return e;
           }},
      };
  thread_local auto ignoreFn = [](std::string const &optName,
                                  const ExprPtr &e) -> ExprPtr {
    throw std::runtime_error("unsupported option, " + optName);
    return e;
  };

  ExprPtr r = e;
  for (const auto &opt : opts) {
    r = dispatch.insert(std::make_pair(opt, ignoreFn)).first->second(opt, r);
  }
  return r;
}

} // namespace hobbes
