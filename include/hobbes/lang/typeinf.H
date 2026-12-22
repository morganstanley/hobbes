
#ifndef HOBBES_LANG_TYPEINF_HPP_INCLUDED
#define HOBBES_LANG_TYPEINF_HPP_INCLUDED

#include <hobbes/lang/type.H>
#include <hobbes/lang/expr.H>
#include <hobbes/util/unionfind.H>
#include <cstddef>
#include <unordered_map>
#include <map>
#include <memory>
#include <set>
#include <stdexcept>

namespace hobbes {

// raised when two types cannot be unified
//
// Type checking unifies speculatively a great deal (matching a constraint
// against each candidate instance, say), and most of those failures are caught
// and discarded.  Each one used to render both types into its message, so a
// failure against a large type (a file with many series, say) cost in
// proportion to that type's size even when nobody read the message.  The
// message is now built only if what() is called.  The types are substituted
// when the failure is raised, so the message is the same as if it had been
// rendered then.  The prefix is kept by pointer, so it must be a string
// literal.
//
// Not every failure goes unread: validateType and the mgu overloads that take
// an expression catch the failure and read what() at once to annotate it with
// a source location, so those render as eagerly as before.
//
// The types and the message are held in state that copies share, so a copy
// allocates nothing and cannot throw, and the message is rendered at most once
// however many copies or threads ask for it.  Only copy operations are
// declared, so a move is a copy and no object is left without that state.
// what() takes that state's lock; it does not take the compiler lock (hlock).
// If the types cannot be rendered (out of memory, say) what() says so rather
// than returning a partial message.
class unify_type_mismatch : public std::runtime_error {
public:
  unify_type_mismatch(const char* prefix, const MonoTypePtr& lhs, const MonoTypePtr& rhs);
  unify_type_mismatch(const unify_type_mismatch&) noexcept = default;
  unify_type_mismatch& operator=(const unify_type_mismatch&) noexcept = default;
  const char* what() const noexcept override;

  // Diagnostics, not a stable interface: how many failures have been raised
  // and how many messages rendered, in the whole process (every thread and
  // every compiler).  The counts are relaxed atomics, exact once the threads
  // that raise have stopped and approximate while they run.  Tests use the
  // difference to check that discarded failures are not rendered.
  static size_t raised();
  static size_t rendered();
private:
  struct Message;
  std::shared_ptr<Message> msg;
};

// type equivalence data
struct UTypeRec {
  MonoTypePtr ty;
  bool        visited;
  size_t      donebc;
};

// represent a type substitution abstractly as disjoint sets of equivalent types ordered by 'definedness'
struct LiftUType {
  static UTypeRec apply(const MonoTypePtr&);
};

struct MoreDefinedType {
  static const UTypeRec& apply(const UTypeRec&, const UTypeRec&);
};

// thrown when an inference has refined as many constraints as it may (see inferenceWorkBudget,
// in typeinf.C). It is not an answer to whatever was being asked when it ran out: code that
// takes other failures for one (a constraint that "does not apply", a type with "no instance")
// lets this through, whether it is met inside the inference or after it (when the instances
// that an expression needs are made, each with inferences of its own).
//
// It is raised without a place in the source, and the innermost inference that it leaves
// gives it one (the expression that it was inferring).
class inference_work_error : public annotated_error {
public:
  explicit inference_work_error(const std::string& m) : annotated_error(annmsgs()), msg(m) { }
  inference_work_error(const LexicallyAnnotated& la, const std::string& m) : annotated_error(la, m), msg(m) { }

  bool placed() const { return !messages().empty(); }
  const std::string& message() const { return this->msg; }
private:
  std::string msg;
};

class MonoTypeUnifier {
public:
  MonoTypeUnifier(const TEnvPtr&);
  MonoTypeUnifier(const MonoTypeUnifier&);
  MonoTypeUnifier& operator=(const MonoTypeUnifier&);

  // what type environment are we unifying in?
  const TEnvPtr& typeEnv() const;

  // how many unifications have we made?
  size_t size() const;

  // suppress/unsuppress bindings to a particularly-named variable
  void suppress(const std::string&);
  void suppress(const str::seq&);
  void unsuppress(const std::string&);
  void unsuppress(const str::seq&);

  // read/write a var-name/type association
  void bind(const std::string&, const MonoTypePtr&);
  MonoTypePtr binding(const std::string&);
  MonoTypePtr binding(const MonoTypePtr& tvar); // (the same, of the variable itself)

  // specify that two types should be equal
  void unify(const MonoTypePtr&, const MonoTypePtr&);

  // resolve the input type against the local mapping
  MonoTypePtr substitute(const MonoTypePtr&);
  MonoTypes   substitute(const MonoTypes&);

  // merge another unifier's equivalence set with this one
  size_t merge(const MonoTypeUnifier&);

  // represent this unification set as a type substitution
  MonoTypeSubst substitution();

  // a number that no other unifier has (a copy is another unifier)
  uint64_t id() const { return this->uid; }

  // Is this the unifier of an inference over a whole expression?  Refining constraints
  // with one that is remembers what came of it, for the next node of the expression that
  // has the same constraints (see refine, in typeinf.C). That is not worth the keeping for
  // a unifier that tries one thing and is thrown away (and a copy is not one of these).
  void forWholeExpression() { this->wholeExpression = true; }
  bool isForWholeExpression() const { return this->wholeExpression; }

  // A number for what this unifier knows of the types of the local variables in scope in a
  // type environment (0 if it has none): it is the same when asked again of the same scope
  // only if none of the type variables in those types has stopped standing for itself, and
  // the same variables are in scope.
  uint64_t localTypesKnown(const TEnvPtr&);

  // The type variables that have stopped standing for themselves, in the order that they
  // did: each was given a type or made equal to another variable that stands for both now.
  // A type that was substituted before then, with that variable in it, would be substituted
  // differently now, and no other type would be. (But an entry that is not a type variable
  // is a type made equal to one written differently: any type with that in it would be substituted
  // differently. And a null entry says that any type at all might be.)
  size_t rebindings() const { return this->rebound.size(); }
  const MonoTypePtr& rebinding(size_t i) const { return this->rebound[i]; }
private:
  uint64_t uid;
  bool     wholeExpression = false;

  std::vector<MonoTypePtr> rebound;

  // (for localTypesKnown: each scope asked about with how many times it had been bound in
  // and a count of what has been learned about its variables' types, the scopes that each
  // type variable in those types matters to, how much of 'rebound' has been taken account
  // of, and the last answer with what it was an answer to)
  struct LocalTypesWatched {
    struct Scope {
      uint64_t binds   = 0;
      uint64_t learned = 0;
    };
    std::unordered_map<uint64_t, Scope> scopes;
    std::unordered_map<const MonoType*, std::vector<uint64_t>> tvars;
    size_t   rebindingsSeen = 0;
    uint64_t changes        = 1;

    uint64_t tenv       = 0;
    uint64_t envChanges = 0;
    uint64_t atChanges  = 0;
    uint64_t known      = 0;

    // (a type of theirs could not be substituted: nothing is known from here on)
    bool     unknown    = false;
  };
  LocalTypesWatched localTypes;
  void watchLocalType(uint64_t scope, const MonoTypePtr&);

  TEnvPtr tenv;
  size_t bcount;

  // avoid binding to certain type variables
  using SuppressVarCounts = std::map<std::string, size_t>;
  SuppressVarCounts suppressVarCounts;

  bool suppressed(const std::string&) const;
  bool suppressed(const MonoTypePtr&) const;

  // equivalences between types
  using M = equivalence_mapping<MonoTypePtr, UTypeRec, LiftUType, MoreDefinedType>;
  M m;
};

// simplify safe suppression of type variables
class scoped_unification_suppression {
public:
  scoped_unification_suppression(MonoTypeUnifier*, const std::string&);
  ~scoped_unification_suppression();
private:
  MonoTypeUnifier* u;
  std::string      sv;
};

// recursively apply unification substitution in-place
MonoTypePtr   substitute(MonoTypeUnifier*, const MonoTypePtr&);
MonoTypes     substitute(MonoTypeUnifier*, const MonoTypes&);
ConstraintPtr substitute(MonoTypeUnifier*, const ConstraintPtr&);
Constraints   substitute(MonoTypeUnifier*, const Constraints&);
QualTypePtr   substitute(MonoTypeUnifier*, const QualTypePtr&);
ExprPtr       substitute(MonoTypeUnifier*, const ExprPtr&);

// a simple test to determine if two types _can_ be unified
bool unifiable(const TEnvPtr&, const MonoTypePtr&, const MonoTypePtr&);
bool unifiable(const TEnvPtr&, const MonoTypes&, const MonoTypes&);
bool unifiable(const TEnvPtr&, const ConstraintPtr&, const ConstraintPtr&);

// allow constraint refinement according to implied type membership
bool refine(const TEnvPtr& tenv, const ConstraintPtr& c, MonoTypeUnifier* s, Definitions*);
bool refine(const TEnvPtr& tenv, const Constraints& cs, MonoTypeUnifier* s, Definitions*);

// when we infer/validate types, this can produce a modified expression (for explicit resolution of implicit qualifiers, and explicit type annotations)
ExprPtr validateType(const TEnvPtr& tenv, const ExprPtr& e, Definitions*);

// extend type inference to definitions, which can be generally recursive
ExprPtr validateType(const TEnvPtr& tenv, const std::string& vname, const ExprPtr& e, Definitions*);

// type unification
void mgu(const ExprPtr&, const ExprPtr&, MonoTypeUnifier*);
void mgu(const ExprPtr&, const QualTypePtr&, MonoTypeUnifier*);
void mgu(const ExprPtr&, const MonoTypePtr&, MonoTypeUnifier*);

void mgu(const QualTypePtr& t0, const QualTypePtr& t1, MonoTypeUnifier* u);
void mgu(const MonoTypePtr& t0, const MonoTypePtr& t1, MonoTypeUnifier* u);
void mgu(const MonoTypes& ts0, const MonoTypes& ts1, MonoTypeUnifier* u);

void mgu(const ConstraintPtr&, const ConstraintPtr&, MonoTypeUnifier*);

// some utilities for dealing with qualified types
using QualLiftedMonoTypes = std::pair<Constraints, MonoTypes>;
QualLiftedMonoTypes liftQualifiers(const QualTypes& qts);

using QualLiftedMonoType = std::pair<Constraints, MonoTypePtr>;

}

#endif

