/*
 * dfa : constructs a DFA for pattern match translation
 */

#ifndef HOBBES_LANG_PAT_DFA_HPP_INCLUDED
#define HOBBES_LANG_PAT_DFA_HPP_INCLUDED

#include <hobbes/lang/pat/pattern.H>
#include <hobbes/lang/pat/regex.H>
#include <hobbes/util/str.H>
#include <hobbes/util/lannotation.H>
#include <map>
#include <unordered_map>
#include <set>

namespace hobbes {

using stateidx_t = size_t;
using stateidxset = std::set<stateidx_t>;

using PrimFArg = std::pair<std::string, MonoTypePtr>;
using PrimFArgs = std::vector<PrimFArg>;

// the various states of pattern matching
class MState {
public:
  virtual ~MState() = default;
  virtual std::string stamp() = 0;

  // how many times is this state referenced?
  //  (if 0, we can cull the state, if >1 we may want to fold the state into a function)
  size_t refs;

  // does this state represent the start of a primitive match?
  // if so, we may be able to translate it to an efficient low-level matching function directly
  bool      isPrimMatchRoot;
  PrimFArgs primFArgs;

  // improves performance of case-analysis over instances (to avoid 'dynamic_cast')
public:
  int case_id() const;
protected:
  MState(int cid);
private:
  int cid;
};

template <typename Case>
  class MStateCase : public MState {
  public:
    MStateCase();
  };

class LoadVars : public MStateCase<LoadVars> {
public:
  using Def = std::pair<std::string, ExprPtr>;
  using Defs = std::vector<Def>;

  LoadVars(const Defs&, stateidx_t);
  const Defs& defs() const;
  stateidx_t nextState() const;

  std::string stamp() override;

  static const int type_case_id = 0;
private:
  Defs ds;
  stateidx_t next;
};

class SwitchVal : public MStateCase<SwitchVal> {
public:
  using Jump = std::pair<PrimitivePtr, stateidx_t>;
  using Jumps = std::vector<Jump>;

  SwitchVal(const std::string&, const Jumps&, stateidx_t);
  const std::string& switchVar() const;
  const Jumps& jumps() const;
  stateidx_t defaultState() const;

  std::string stamp() override;

  static const int type_case_id = 1;
private:
  std::string var;
  Jumps       jmps;
  stateidx_t  def;
};

class SwitchVariant : public MStateCase<SwitchVariant> {
public:
  using CtorJump = std::pair<std::string, stateidx_t>;
  using CtorJumps = std::vector<CtorJump>;

  SwitchVariant(const std::string&, const CtorJumps&, stateidx_t);
  const std::string& switchVar() const;
  const CtorJumps& jumps() const;
  stateidx_t defaultState() const;

  std::string stamp() override;

  static const int type_case_id = 2;
private:
  std::string var;
  CtorJumps   jmps;
  stateidx_t  def;
};

class FinishExpr : public MStateCase<FinishExpr> {
public:
  FinishExpr(const ExprPtr&);

  const ExprPtr& expr() const;

  std::string stamp() override;

  static const int type_case_id = 3;
private:
  ExprPtr exp;
};

extern stateidx_t nullState;

template <typename Case>
  MStateCase<Case>::MStateCase() : MState(Case::type_case_id) {
  }

using MStatePtr = std::shared_ptr<MState>;
using MStates = std::vector<MStatePtr>;

// destruction-side for high-level pattern representations
template <typename T>
struct switchMState {
    virtual ~switchMState() = default;
    virtual T with(const LoadVars*)      const = 0;
    virtual T with(const SwitchVal*)     const = 0;
    virtual T with(const SwitchVariant*) const = 0;
    virtual T with(const FinishExpr*)    const = 0;
  };

template <typename T>
  T switchOf(const MState& s, const switchMState<T>& f) {
    switch (s.case_id()) {
    case LoadVars::type_case_id:
      return f.with(reinterpret_cast<const LoadVars*>(&s));
    case SwitchVal::type_case_id:
      return f.with(reinterpret_cast<const SwitchVal*>(&s));
    case SwitchVariant::type_case_id:
      return f.with(reinterpret_cast<const SwitchVariant*>(&s));
    case FinishExpr::type_case_id:
      return f.with(reinterpret_cast<const FinishExpr*>(&s));
    default:
      throw std::runtime_error("Internal error, cannot switch on unknown match state");
    }
  }

template <typename T>
  T switchOf(const MStatePtr& s, const switchMState<T>& f) {
    return switchOf(*s, f);
  }

// DFA construction from annotated/normalized pattern match tables
using StatesIdx = std::unordered_map<std::string, stateidx_t>;

using VarNames = std::unordered_map<std::string, ExprPtr>;       // memoize usage of variable names
using ArrayElem = std::map<size_t, ExprPtr>;
using VarArrayElem = std::unordered_map<std::string, ArrayElem>;   // memoize array 'element' access in match variables
using VarArrayLen = std::unordered_map<std::string, ExprPtr>;    // memoize array 'size' access in match variables
using StructField = std::unordered_map<std::string, ExprPtr>;
using VarStructField = std::unordered_map<std::string, StructField>; // memoize struct field access in match variables

using FoldedState = std::pair<std::string, ExprPtr>;
using FoldedStates = std::vector<FoldedState>;     // local functions for states that should be lifted out
using FoldedStateCalls = std::unordered_map<stateidx_t, ExprPtr>; // call expressions into states that have been folded into local functions

using TableCfgStates = std::unordered_map<PatternRows, stateidx_t, hobbes::genHash<PatternRows>>; // map distinct pattern table configs to their corresponding states (avoid reconstructing the whole state description)

using ExprIdxs = std::unordered_map<Expr *, size_t>; // map back from result expressions to row IDs
using GuardStates = std::unordered_map<Expr *, stateidx_t>; // map row guards to the states that stand for them (for guards that have one)
using StateUses = std::unordered_map<stateidx_t, size_t>; // how many places lead to each state when a DFA is lifted

// the function that matches every regex of a column, and for each of those
// regexes (by its position in the column) the results of the function that
// say it matched
struct ColumnRegexFn {
  CRegexes                         fn;
  std::vector<std::vector<size_t>> resultsOf;
};

// the regexes that a column of a match table can test, in the order they
// first appear down the column, with each regex's position in that order
// keyed by the encoding that regexKey gives it
struct ColumnRegexes {
  Regexes regexes;
  std::unordered_map<std::string, size_t> index;

  // the position of each regex that has been placed in the column, by its
  // address, so that a regex is encoded once and not at each state that
  // tests it (and the regexes themselves, so that no address is used twice)
  std::unordered_map<const Regex*, size_t> placed;
  Regexes                                  held;

  // the column's function, made when the first state needs it and made again
  // only if the column has gained a regex since
  std::shared_ptr<const ColumnRegexFn> fn;
};
using ColumnRegexTables = std::unordered_map<std::string, ColumnRegexes>;

struct MDFA {
  // the lexical extent of the whole match in the original source program
  LexicalAnnotation rootLA;

  // dfa state
  MStates        states;
  StatesIdx      statesIdx;
  TableCfgStates tableCfgStates;
  ExprIdxs       exprIdxs;
  bool           inPrimSel;

  // the guards that are large enough to be shared between the states that
  // test them, each with a state of its own whose reference count is the
  // number of states that test it in the finished DFA (given by
  // countStateUses; see maxUnsharedTerms in dfa.C)
  GuardStates guardStates;

  // how many places lead to each state as the DFA is lifted to an expression,
  // filled in by countStateUses once the DFA is made
  StateUses stateUses;

  // the native row-finding function made for each primitive match root, so
  // that one led to from several states is compiled once (liftPrimMatchExpr)
  std::unordered_map<stateidx_t, std::string> primMatchFns;

  // the state functions lifted out of this match so far. Together with the
  // compiler's global environment these are the names a folded state must not
  // take as parameters (see liftDFAExpr)
  str::set liftedStateFns;
  cc*      c;

  // the variables that folded states of this match have taken as parameters
  // so far: names that are known not to be global, which the environment need
  // not be asked about again (see liftDFAExpr)
  str::set stateFnParams;

  // every regex a column of the match can test, keyed by the column's
  // variable name (see collectColumnRegexes)
  ColumnRegexTables columnRegexes;

  // the regex that each array-of-chars pattern is matched as where its column
  // also holds regexes, translated once for the match (with the pattern, so
  // that no address is used twice)
  std::unordered_map<const Pattern*, std::pair<PatternPtr, RegexPtr>> arrayRegexes;

  // how much of the pattern table this match has cost to compile so far, and
  // how deep the construction is currently recursing. both are bounded --
  // see makeDFAState -- and both belong to the match being compiled rather
  // than to the process, because matches compile concurrently. (rows with no
  // columns are charged a fraction of a cell, so those not yet charged are
  // counted beside the cells.)
  size_t tableCells   = 0;
  size_t emptyRows    = 0;
  size_t stateDepth   = 0;

  // memo expressions
  VarNames       varExps;
  VarArrayElem   elementExps;
  VarArrayLen    sizeExps;
  VarStructField fieldExps;

  // fold states with multiple references into local functions
  FoldedStates     foldedStates;
  FoldedStateCalls foldedStateCalls;

  // how many states have been inlined into the function currently being lifted
  size_t inlinedStates = 0;
};

stateidx_t makeDFA(MDFA*, const PatternRows&, const LexicalAnnotation&);
stateidx_t makeDFAState(MDFA* dfa, const PatternRows& ps);

ExprPtr liftDFAExpr(cc*, const PatternRows&, const LexicalAnnotation&);

// the same, for a match that has been charged for something already: the DFA
// starts from what the MatchCost holds, and what it is charged is left there
// (whether this returns or throws)
ExprPtr liftDFAExpr(cc*, const PatternRows&, const LexicalAnnotation&, MatchCost*);

// the most pattern table cells that one match may be charged, and what a
// value loaded by a state (an array element, a record field, eight
// characters of a packed string) is charged as. The comment on these in dfa.C
// says what is charged, what is not, and what the numbers were measured from.
extern const size_t maxMatchTableCells;
extern const size_t matchLoadCells;

// what a variable passed between the folded states of a match is charged as,
// each time it is written out as a parameter or as an argument
extern const size_t matchPassedVarCells;

// what a regex pattern is charged as for each term it expands to
// (expandedRegexSize), and what a state that tests a regex column is charged
// for each result of the column's function that it has a case for
extern const size_t matchRegexTermCells;
extern const size_t matchRegexCaseCells;

// the rows that a state can finish in (each row's result, by the index of
// the state that finishes in it), found by walking each state reachable from
// the given one once; 'visits', if given, is set to the number of states
// walked
using RowResults = std::map<size_t, ExprPtr>;
RowResults findRowResults(MDFA*, stateidx_t, size_t* visits = nullptr);

// count the places that lead to each state reachable from the given one when
// the DFA is lifted to an expression (into MDFA::stateUses)
void countStateUses(MDFA*, stateidx_t);

// charge cells to a match, or throw (naming the limit) if that would take it
// past maxMatchTableCells. Nothing is charged when it throws.
void chargeMatchTableCells(size_t* charged, size_t cells, const LexicalAnnotation&);

}

#endif

