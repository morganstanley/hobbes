
#ifndef HOBBES_LANG_TYPEPREDS_HASFIELD_TENVLOOKUP_HPP_INCLUDED
#define HOBBES_LANG_TYPEPREDS_HASFIELD_TENVLOOKUP_HPP_INCLUDED

#include <hobbes/lang/preds/hasfield.H>

namespace hobbes {

// a field can't be read as a function call because a local variable has the function's name
// (this is reported as it is, rather than as a failure to eliminate the field constraint)
struct hidden_field_function : public annotated_error {
  using annotated_error::annotated_error;
};

struct HFTEnvLookupEliminator : public HFEliminator {
  bool satisfied(const TEnvPtr& tenv, const HasField&, Definitions*) const override;
  bool satisfiable(const TEnvPtr& tenv, const HasField&, Definitions*) const override;
  bool refine(const TEnvPtr& tenv, const HasField&, MonoTypeUnifier* s, Definitions*) override;
  ExprPtr unqualify(const TEnvPtr&, const ConstraintPtr&, const ExprPtr&, Definitions*) const override;
  std::string name() const override;
};

}

#endif

