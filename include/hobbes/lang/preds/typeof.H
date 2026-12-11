
#ifndef HOBBES_LANG_TYPEPREDS_TYPEOF_HPP_INCLUDED
#define HOBBES_LANG_TYPEPREDS_TYPEOF_HPP_INCLUDED

#include <hobbes/lang/tyunqualify.H>
#include <string>

namespace hobbes {

// associate a type variable with the inferred type of an expression
class TypeofP : public Unqualifier {
public:
  static std::string constraintName();

  // unqualifier interface
  bool        refine(const TEnvPtr&,const ConstraintPtr&,MonoTypeUnifier*,Definitions*) override;
  bool        satisfied(const TEnvPtr&,const ConstraintPtr&,Definitions*)                const override;
  bool        satisfiable(const TEnvPtr&,const ConstraintPtr&,Definitions*)              const override;
  void        explain(const TEnvPtr& tenv, const ConstraintPtr& cst, const ExprPtr& e, Definitions* ds, annmsgs* msgs) override;
  ExprPtr     unqualify(const TEnvPtr&,const ConstraintPtr&,const ExprPtr&,Definitions*) const override;
  PolyTypePtr lookup   (const std::string& vn)                                           const override;
  SymSet      bindings ()                                                                const override;
  FunDeps     dependencies(const ConstraintPtr&)                                         const override;

  // Diagnostics, not a stable interface: how many times a quoted expression
  // has been typed to decide one of these constraints, in the whole process.
  // Tests use the difference to check that deciding one takes a few
  // inferences and not one for every pass of refinement.
  static size_t inferences();
};

}

#endif

