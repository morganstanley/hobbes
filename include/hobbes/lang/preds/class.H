
#ifndef HOBBES_LANG_TYPEPREDS_CLASS_HPP_INCLUDED
#define HOBBES_LANG_TYPEPREDS_CLASS_HPP_INCLUDED

#include <hobbes/lang/tyunqualify.H>
#include <functional>
#include <hobbes/lang/expr.H>
#include <hobbes/lang/typemap.H>
#include <memory>
#include <set>
#include <string>

namespace hobbes {

// given a set of constraints in TGen form, we can find the implied set of fundeps among them
// (this may be more specific than the union of fundeps between constraint types since the
// type forms in constraints may add additional structure)
FunDeps inferFundeps(const TEnvPtr& tenv, const Constraints& cs);

// fundeps union
FunDeps mergeFundeps(const FunDeps& lhs, const FunDeps& rhs);

// a 'member mapping' is a set of named overloaded definitions
using MemberMapping = std::map<std::string, ExprPtr>;

// a 'type class' is a scheme for overloading terms
class TCInstance;
using TCInstancePtr = std::shared_ptr<TCInstance>;
using TCInstances = std::vector<TCInstancePtr>;

class TCInstanceFn;
using TCInstanceFnPtr = std::shared_ptr<TCInstanceFn>;
using TCInstanceFns = std::vector<TCInstanceFnPtr>;

class TClass : public Unqualifier, public LexicallyAnnotated {
public:
  using Members = std::map<std::string, MonoTypePtr>;

  TClass(const Constraints& reqs, const std::string& tcname, size_t tvs, const Members& tcmembers, const LexicalAnnotation&);
  TClass(const Constraints& reqs, const std::string& tcname, size_t tvs, const Members& tcmembers, const FunDeps& fundeps, const LexicalAnnotation&);
  TClass(const std::string& tcname, size_t tvs, const Members& tcmembers, const LexicalAnnotation&);
  TClass(const std::string& tcname, size_t tvs, const Members& tcmembers, const FunDeps& fundeps, const LexicalAnnotation&);

  const std::string& name() const;
  const Constraints& constraints() const;
  size_t typeVars() const;
  const Members& members() const;
  const FunDeps& deps() const;

  // allow any number of instances and instance functions (they'll be checked in insertion order)
  void insert(const TEnvPtr& tenv, const TCInstancePtr& ip, Definitions* ds);
  void insert(const TCInstanceFnPtr& ifp);

  // find the set of instances that match a given constraint
  TCInstances matches(const TEnvPtr& tenv, const ConstraintPtr& c, MonoTypeUnifier*, Definitions* ds) const;
  TCInstances matches(const TEnvPtr& tenv, const MonoTypes& mts, MonoTypeUnifier*, Definitions* ds) const;

  // how 'matches' answered for some types without variables: the instances it found
  struct Resolution {
    const TClass* cls;
    TEnvPtr       tenv;
    MonoTypes     types;
    TCInstances   found;
  };
  using ResolutionObserver = std::function<void(const Resolution&)>;

  // have every class report each such answer, for a tool that checks how
  // instances are chosen (an empty observer stops the reports). Returns the
  // observer this one replaces, for a caller that means to put it back
  static ResolutionObserver observeResolutions(const ResolutionObserver&);

  // the instance that matches a given constraint, iff exactly one does
  TCInstancePtr uniqueInstance(const TEnvPtr& tenv, const ConstraintPtr& c, Definitions* ds) const;

  // unqualifier interface
  bool        refine     (const TEnvPtr& tenv, const ConstraintPtr& cst, MonoTypeUnifier* s, Definitions* ds) override;
  bool        satisfied  (const TEnvPtr& tenv, const ConstraintPtr& cst, Definitions* ds)                   const override;
  bool        satisfiable(const TEnvPtr& tenv, const ConstraintPtr& cst, Definitions* ds)                   const override;
  void        explain    (const TEnvPtr& tenv, const ConstraintPtr& cst, const ExprPtr& e, Definitions* ds, annmsgs* msgs) override;
  ExprPtr     unqualify  (const TEnvPtr& tenv, const ConstraintPtr& cst, const ExprPtr& e, Definitions* ds) const override;
  PolyTypePtr lookup     (const std::string& vn)                                                            const override;
  SymSet      bindings   ()                                                                                 const override;
  FunDeps     dependencies(const ConstraintPtr&)                                                            const override;

  // the member type in the implied context of this class's qua[nt|l]ification
  //   (normally you should use 'lookup' to get fully qualified types)
  MonoTypePtr memberType(const std::string& vn) const;

  // show this class definition
  void show(std::ostream&) const;
public:
  const TCInstances& instances() const;
  bool hasGroundInstanceAt(const MonoTypes&) const;

  // let go of what this class remembers about the types it has been asked
  // about (and so of those types): it derives any of it again when asked.
  // Does nothing while a resolution is in progress on this thread.
  // Call it with the compiler lock held (see cc::forgetResolutions).
  void releaseResolutions() const;
  const TCInstanceFns& instanceFns() const;

  // withdraw the instances whose members refer to any of these names (see
  // forgetInstancesUsing, below); returns how many there were
  size_t forgetInstancesUsing(const std::set<std::string>&);

  // answer as if the instances at the types that this accepts were not
  // defined, until this is called again with another function (or none, to
  // have them all back). Nothing is withdrawn: the instances answer again as
  // soon as their types are no longer withheld. See cc::trustPointerLengthPairs.
  using WithheldTypes = std::function<bool(const MonoTypes&)>;
  void withholdInstancesAt(const WithheldTypes&);
private:
  friend class TCInstanceFn;

  using TCMonoInstDB = type_map<TCInstancePtr>;
  using TCInstFnDB = type_map<TCInstanceFns>;

  std::string   tcname;
  size_t        tvs;
  Constraints   reqs;
  Members       tcmembers;
  FunDeps       fundeps;
  TCInstances   tcinstances;
  TCMonoInstDB  tcinstdb;
  TCInstanceFns tcinstancefns;
  TCInstFnDB    tcinstfndb;

  WithheldTypes withheldTypes; // see withholdInstancesAt

  void candidateTCInstFns(const TEnvPtr&, const MonoTypes&, TCInstanceFns*) const;

  bool refine(const TEnvPtr& tenv, const ConstraintPtr& c, const FunDep& fd, MonoTypeUnifier* s, Definitions* ds) const;

  // to support recursive types, track recursive invocations and assume they're satisfiable
  using TestedInstances = type_map<bool>;
  mutable TestedInstances testedInstances;

  // cache satisfiability tests
  mutable TestedInstances satfInstances;

  // both memos are void once an instance is added to any class
  mutable uint64_t memoGeneration = 0;
  void forgetResolutions();

  // take back an instance whose members could not be made ready (see insert)
  void withdraw(const TCInstancePtr&);
  void refreshResolutions() const;
};
using TClassPtr = std::shared_ptr<TClass>;
using TClassEnv = std::map<std::string, TClassPtr>;

class TCInstance : public LexicallyAnnotated {
public:
  using ExprPtr = std::shared_ptr<Expr>;

  TCInstance(const std::string& tcname, const MonoTypes& itys, const MemberMapping& mmap, const LexicalAnnotation&);

  size_t arity() const;
  const MonoTypes& types() const;
  const MemberMapping& memberMapping() const;
  bool hasMapping(const std::string& oname) const;
  const ExprPtr& memberMapping(const std::string& oname) const;

  void bind(const TEnvPtr&, const TClass*, Definitions*);

  bool matches(const TEnvPtr&, const MonoTypes&) const;

  ExprPtr unqualify(Definitions* ds, const TEnvPtr& tenv, const ConstraintPtr& cst, const ExprPtr& e) const;

  // show this instance definition
  void show(std::ostream&) const;

  // where the instance generator that made this instance is in its class
  // ('TCInstanceFn::order'), or -1 for an instance that was declared
  long generatedBy = -1;
private:
  std::string   tcname;
  MonoTypes     itys;
  MemberMapping mmap;
};

class TCInstanceFn : public LexicallyAnnotated {
public:
  TCInstanceFn(const std::string& tcname, const Constraints& reqs, const MonoTypes& itys, const MemberMapping& mmap, const LexicalAnnotation&);

  size_t arity() const;

  // can we immediately exclude this instance generator for this type list?
  bool satisfiable(const TEnvPtr&, const MonoTypes&, Definitions*) const;

  // assuming we're not satisfiable, what are the constraints that aren't satisfiable?
  void explainSatisfiability(const TEnvPtr&, const MonoTypes&, Definitions*, Constraints*, Constraints*) const;

  // (possibly) produce a type class instance from this generator
  bool apply(const TEnvPtr& tenv, const MonoTypes& tys, const TClass* c, MonoTypeUnifier*, Definitions* rdefs, TCInstancePtr* out) const;

  // assuming that the input conditions are satisfied, what are the output args and member mapping?
  MonoTypes instantiatedArgs(MonoTypeUnifier* s, const MonoTypes& tys) const;
  MemberMapping members(const MonoTypeSubst&) const;

  // constraints that this generator depends on
  const Constraints& constraints() const;

  // show this instance-generator definition
  void show(std::ostream&) const;

  // produce a sequence of type variables and constraints unique to this invocation
  using IFnDef = std::pair<Constraints, MonoTypes>;
  IFnDef freshDef(MonoTypeSubst* s) const;
private:
  std::string   tcname;
  Constraints   reqs;
  MemberMapping mmap;
public:
  MonoTypes     itys;
  size_t order; // where does this instance function belong in its family?
};

// withdraw the instances, of any class, whose members refer to any of these
// names; returns how many there were. For the functions of generated instances
// that turned out not to compile (see cc::drainUnqualifyDefs): an instance is
// in its class before the functions that its members name are compiled.
size_t forgetInstancesUsing(const TEnvPtr&, const std::set<std::string>&);

// have every class forget what it has memoized about which types have instances (as
// defining an instance does): the answers may have come from a failure that was not one
void forgetClassResolutions();

// identifies what the classes can answer from on this thread (it is different whenever an
// instance has been added or taken away, or the types assumed to have one are not the same)
using ClassKnowledge = std::pair<uint64_t, uint64_t>;
ClassKnowledge classResolutionKnowledge();

// utilities for testing satisfiability of arbitrary class constraints
bool isClassSatisfied(const TEnvPtr&, const std::string&, const MonoTypes&, Definitions*);
bool isClassSatisfiable(const TEnvPtr&, const std::string&, const MonoTypes&, Definitions*);

ExprPtr unqualifyClass(const TEnvPtr&, const std::string&, const MonoTypes&, const ExprPtr&, Definitions*);

// eliminate a batch of class constraints (each paired with its uniquely-matching instance)
// in a single traversal of the input expression, rather than one full rewrite per constraint
using TCInstConstraints = std::vector<std::pair<ConstraintPtr, TCInstancePtr>>;
ExprPtr unqualifyClassConstraints(const TEnvPtr&, const TCInstConstraints&, const ExprPtr&, Definitions*);

// utility for generating new classes from existing ones
void definePrivateClass(const TEnvPtr& tenv, const std::string& memberName, const ExprPtr& expr);
bool isClassMember(const TEnvPtr& tenv, const std::string& memberName);

// reverse private class constraints to find the leaf public constraints
Constraints expandHiddenTCs(const TEnvPtr&, const Constraints&);

// temporarily support serialization of ground type class instances to avoid recomputation at startup
void serializeGroundClasses(const TEnvPtr&, std::ostream&);
void deserializeGroundClasses(const TEnvPtr&, std::istream&, Definitions*);

// show class, instance, and instance-generator definitions
std::string show(const TClassPtr&);
std::string show(const TCInstancePtr&);
std::string show(const TCInstanceFnPtr&);

}

#endif

