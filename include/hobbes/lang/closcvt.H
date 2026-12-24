
#ifndef HOBBES_LANG_CLOSCVT_HPP_INCLUDED
#define HOBBES_LANG_CLOSCVT_HPP_INCLUDED

#include <hobbes/lang/type.H>
#include <hobbes/lang/expr.H>

namespace hobbes {

// translate uses of lexically-scoped nested functions to explicit closures
ExprPtr closureConvert(const TEnvPtr& rootTEnv, const ExprPtr& e);

// closure-convert recursive definitions
ExprPtr closureConvert(const TEnvPtr& rootTEnv, const std::string& vn, const ExprPtr& e);

// closure-convert the body of a function whose arguments are bound in the
// frames that 'localTEnv' adds to 'rootTEnv' (they are captured where a nested
// function uses them, the variables of 'rootTEnv' are globals and are not)
ExprPtr closureConvert(const TEnvPtr& rootTEnv, const TEnvPtr& localTEnv, const std::string& vn, const ExprPtr& e);

}

#endif

