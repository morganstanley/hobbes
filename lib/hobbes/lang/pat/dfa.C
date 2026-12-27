#include <hobbes/hobbes.H>
#include <hobbes/util/llvm.H>
#include <hobbes/lang/pat/dfa.H>
#include <hobbes/lang/pat/regex.H>
#include <hobbes/lang/pat/print.H>
#include <hobbes/util/perf.H>
#include <cstddef>
#include <limits>
#include <sstream>
#include <fstream>

#include <hobbes/eval/cc.H>
#include <hobbes/eval/cexpr.H>

namespace hobbes {

stateidx_t nullState = static_cast<stateidx_t>(-1);

// what things that are not table cells are charged to a match as (the comment
// on maxMatchTableCells, below, says what they are and why these numbers)
static const size_t matchEmptyRowsPerCell = 4;
static const size_t matchNameCharsPerCell = 64;

// match DFA state defs
MState::MState(int cid) : refs(0), isPrimMatchRoot(false), cid(cid) { }
int MState::case_id() const { return this->cid; }

LoadVars::LoadVars(const Defs& ds, stateidx_t next) : ds(ds), next(next) { }
const LoadVars::Defs& LoadVars::defs() const { return this->ds; }
stateidx_t LoadVars::nextState() const { return this->next; }

std::string LoadVars::stamp() {
  std::ostringstream ss;
  ss << "l";
  for (const auto& d : this->ds) {
    ss << "." << d.first << "=" << reinterpret_cast<void*>(d.second.get()); // assumes that we deliberately share equivalent expressions
  }
  ss << "." << this->next;
  return ss.str();
}

SwitchVal::SwitchVal(const std::string& var, const Jumps& jmps, stateidx_t def) : var(var), jmps(jmps), def(def) { }
const std::string& SwitchVal::switchVar() const { return this->var; }
const SwitchVal::Jumps& SwitchVal::jumps() const { return this->jmps; }
stateidx_t SwitchVal::defaultState() const { return this->def; }

std::string SwitchVal::stamp() {
  std::ostringstream ss;
  ss << "s." << this->var;
  for (const auto& j : this->jmps) {
    ss << ".";
    j.first->show(ss);
    ss << ":" << j.second;
  }
  ss << "." << this->def;
  return ss.str();
}

SwitchVariant::SwitchVariant(const std::string& var, const CtorJumps& jmps, stateidx_t def) : var(var), jmps(jmps), def(def) { }
const std::string& SwitchVariant::switchVar() const { return this->var; }
const SwitchVariant::CtorJumps& SwitchVariant::jumps() const { return this->jmps; }
stateidx_t SwitchVariant::defaultState() const { return this->def; }

std::string SwitchVariant::stamp() {
  std::ostringstream ss;
  ss << "c." << this->var;
  for (const auto& j : this->jmps) {
    ss << "." << j.first << "=" << j.second;
  }
  ss << "." << this->def;
  return ss.str();
}

FinishExpr::FinishExpr(const ExprPtr& exp) : exp(exp) { }
const ExprPtr& FinishExpr::expr() const { return this->exp; }

std::string FinishExpr::stamp() {
  std::ostringstream ss;
  ss << "e." << reinterpret_cast<void*>(this->exp.get());
  return ss.str();
}

// make a trivial state that performs a single action and continues
MStatePtr actAndThen(const ExprPtr& e, stateidx_t s) {
  LoadVars::Defs ds;
  ds.push_back(LoadVars::Def(freshName(), e));
  return MStatePtr(new LoadVars(ds, s));
}

// make a primitive value switch, validating exhaustiveness
MStatePtr makeSwitch(const MDFA* dfa, const std::string& switchVar, const SwitchVal::Jumps& jmps, stateidx_t defState) {
  if (defState != nullState) {
    // if we've only got a default switch and no cases, just use the default case
    // otherwise if this would be a 'switch' on unit, don't bother (just pass the type equality through)
    //  -- only the first option can match for unit (or default if there's only a default)
    if (jmps.empty()) {
      return dfa->states[defState];
    } else if (isUnit(jmps[0].first->primType())) {
      if (dfa->inPrimSel) {
        return dfa->states[jmps[0].second];
      }
      return actAndThen(assume(var(switchVar, dfa->rootLA), primty("unit"), dfa->rootLA), jmps[0].second);
    } else {
      return MStatePtr(new SwitchVal(switchVar, jmps, defState));
    }
  } else {
    if (!jmps.empty()) {
      MonoTypePtr sty = jmps[0].first->primType();

      if (const Prim* pty = is<Prim>(sty)) {
        if (pty->name() == "bool" && jmps.size() == 2) {
          return MStatePtr(new SwitchVal(switchVar, list(jmps[0]), jmps[1].second));
        } else if ((pty->name() == "char" || pty->name() == "byte") && jmps.size() == 256) {
          return MStatePtr(new SwitchVal(switchVar, SwitchVal::Jumps(jmps.begin(), jmps.end() - 1), jmps[jmps.size() - 1].second));
        } else if (pty->name() == "unit") {
          return actAndThen(assume(var(switchVar, dfa->rootLA), primty("unit"), dfa->rootLA), jmps[0].second);
        }
      }
    }
    throw annotated_error(dfa->rootLA, "Inexhaustive patterns in match expression");
  }
}

// increment the ref count for a given state in the DFA
void addRef(MDFA* dfa, stateidx_t s) {
  dfa->states[s]->refs += 1;
}

// add a state to the DFA and return its index
// (if the state already exists in the DFA, increment its reference count and return it)
stateidx_t addState(MDFA* dfa, const MStatePtr& state, bool addref = true) {
  StatesIdx::const_iterator si = dfa->statesIdx.find(state->stamp());
  if (si != dfa->statesIdx.end()) {
    dfa->states[si->second]->refs += addref ? 1 : 0;
    return si->second;
  }

  // create a new state, give it a ref count, determine which states it leads to
  stateidx_t s = dfa->states.size();
  dfa->states.push_back(state);
  dfa->statesIdx[state->stamp()] = s;
  state->refs += addref ? 1 : 0;
  return s;
}

// memoize common expressions
ExprPtr varName(MDFA* dfa, const std::string& vn) {
  VarNames::const_iterator ve = dfa->varExps.find(vn);
  if (ve != dfa->varExps.end()) {
    return ve->second;
  }

  ExprPtr r = var(vn, dfa->rootLA);
  dfa->varExps[vn] = r;
  return r;
}

ExprPtr arrayElement(MDFA* dfa, const std::string& vn, size_t i) {
  VarArrayElem::const_iterator ae = dfa->elementExps.find(vn);
  if (ae != dfa->elementExps.end()) {
    auto ie = ae->second.find(i);
    if (ie != ae->second.end()) {
      return ie->second;
    }
  }

  ExprPtr r = fncall(var("element", dfa->rootLA), list(varName(dfa, vn), ExprPtr(new Long(i, dfa->rootLA))), dfa->rootLA);
  dfa->elementExps[vn][i] = r;
  return r;
}

ExprPtr charArrElement(MDFA* dfa, const std::string& packFn, const std::string& vn, size_t i) {
  VarArrayElem::const_iterator ae = dfa->elementExps.find(vn);
  if (ae != dfa->elementExps.end()) {
    auto ie = ae->second.find(i);
    if (ie != ae->second.end()) {
      return ie->second;
    }
  }

  ExprPtr r = fncall(var(packFn, dfa->rootLA), list(varName(dfa, vn), ExprPtr(new Long(i, dfa->rootLA))), dfa->rootLA);
  dfa->elementExps[vn][i] = r;
  return r;
}

ExprPtr openArray(MDFA* dfa, const std::string& vn) {
  return fncall(var("openArrayView", dfa->rootLA), list(varName(dfa, vn)), dfa->rootLA);
}

ExprPtr arraySize(MDFA* dfa, const std::string& vn) {
  VarArrayLen::const_iterator al = dfa->sizeExps.find(vn);
  if (al != dfa->sizeExps.end()) {
    return al->second;
  }

  ExprPtr r = fncall(var("size", dfa->rootLA), list(varName(dfa, vn)), dfa->rootLA);
  dfa->sizeExps[vn] = r;
  return r;
}

ExprPtr field(MDFA* dfa, const std::string& vn, const std::string& fn) {
  VarStructField::const_iterator vsf = dfa->fieldExps.find(vn);
  if (vsf != dfa->fieldExps.end()) {
    auto sf = vsf->second.find(fn);
    if (sf != vsf->second.end()) {
      return sf->second;
    }
  }

  ExprPtr r = proj(varName(dfa, vn), fn, dfa->rootLA);
  dfa->fieldExps[vn][fn] = r;
  return r;
}

// charge the match being compiled for a table that a state is about to build
// (or for a row that it has just added to one: see makeSplitState). A row is a
// cell for each of its columns.
//
// A row with no columns is not nothing -- it still has a guard and a result,
// is still copied wherever its table is, and is still kept as part of a memo
// key: charged nothing, a thousand guarded wildcard rows beside two hundred
// literals were 100 million row copies from 1,202 cells. But it is much less
// than a cell: 56 bytes for each copy of the row, where a cell was sized at
// ~600 bytes for everything that comes with it. So matchEmptyRowsPerCell of
// them are charged as one cell (the remainder is carried in the DFA).
void chargeTable(MDFA* dfa, size_t rows, size_t columns) {
  size_t cells = 0;
  if (columns == 0) {
    dfa->emptyRows += rows;
    cells = dfa->emptyRows / matchEmptyRowsPerCell;
    dfa->emptyRows %= matchEmptyRowsPerCell;
  } else {
    cells = (rows > std::numeric_limits<size_t>::max() / columns) ? std::numeric_limits<size_t>::max() : (rows * columns);
  }
  chargeMatchTableCells(&dfa->tableCells, cells, dfa->rootLA);
}
// charge for a row that a split has just added to one of its branches. Every
// branch of a split is filled before any of them becomes a state, so L literal
// rows beside A wildcard rows in a one-column table are L*A rows with no
// columns all held at once, and nothing has been kept yet that would have
// been charged a second time. At a quarter cell each that table was refused
// only after ~8 million rows; such a row is charged a whole cell here, which
// refuses it at 1.6 million (the branches are charged a quarter each again
// when they are kept).
void chargeSplitRow(MDFA* dfa, const PatternRow& r) {
  chargeTable(dfa, 1, std::max<size_t>(1, r.patterns.size()));
}

// charge the match being compiled for the values that a state is about to
// load, one for each element of an array pattern, field of a record pattern
// or eight characters of a packed string, whether or not anything tests it.
// A load is no part of a table, but it outlives the table that came with it:
// in its state, in the stamp the state is indexed by, and as a 'let' in the
// expression the match becomes. It is charged as matchLoadCells cells (see
// maxMatchTableCells).
//
// Each of those lets is a level of nesting, so a state that loads more values
// than an expression may nest levels makes a match that compileMatch is going
// to refuse when it is finished (120,000 lets and all, for one array pattern
// of 120,000 wildcards, which is inside the cell budget). It is refused here
// instead, before the loads are made.
void chargeLoads(MDFA* dfa, size_t loads) {
  if (loads > maxExprNestingDepth) {
    throw annotated_error(dfa->rootLA, "match expression is too complex to compile (a pattern of " + str::from(loads) + " elements or fields is loaded as that many nested levels, past the limit of " + str::from(maxExprNestingDepth) + ")");
  }
  chargeMatchTableCells(&dfa->tableCells, loads * matchLoadCells, dfa->rootLA);
}

// charge the match being compiled for source text that a state is about to
// copy: the name of a record field (into the projection that loads it) or of
// a variant constructor (into the switch on it, and the stamp the switch is
// indexed by). Names are not table cells either, and the same state can be
// made many times over, so a long name beside many rows is copied once for
// each. A name is charged a cell for each matchNameCharsPerCell characters,
// which leaves the names that programs use free.
void chargeName(MDFA* dfa, const std::string& name) {
  chargeMatchTableCells(&dfa->tableCells, name.size() / matchNameCharsPerCell, dfa->rootLA);
}

// produce a copy of a pattern table, without the head row
void tableTail(PatternRows* out, const PatternRows& in) {
  out->resize(in.size() - 1);
  for (size_t r = 1; r < in.size(); ++r) {
    (*out)[r - 1] = in[r];
  }
}

// eliminate unused columns from a table
void dropUnusedColumns(PatternRows* out, const PatternRows& in) {
  if (in.empty()) {
    return;
  }

  std::set<size_t> usedColumns;
  for (size_t c = 0; c < in[0].patterns.size(); ++c) {
    bool hasUse = false;
    for (const auto &r : in) {
      if (is<MatchAny>(r.patterns[c]) == nullptr) {
        hasUse = true;
        break;
      }
    }
    if (hasUse) {
      usedColumns.insert(c);
    }
  }

  if (usedColumns.size() == in[0].patterns.size()) {
    *out = in;
  } else {
    for (const auto &r : in) {
      Patterns ps;
      for (const auto c : usedColumns) {
        ps.push_back(r.patterns[c]);
      }
      out->push_back(PatternRow(ps, r.guard, r.result));
    }
  }
}

// split a row on a column written into an output table
void copyRowWithoutColumn(PatternRows* out, const PatternRow& row, size_t c) {
  Patterns ps;
  for (size_t ci = 0; ci < row.patterns.size(); ++ci) {
    if (ci != c) {
      ps.push_back(row.patterns[ci]);
    }
  }
  out->push_back(PatternRow(ps, row.guard, row.result));
}

// stick some patterns on the front of a pattern row
void prependPatterns(PatternRow* row, const Patterns& ps) {
  row->patterns.insert(row->patterns.begin(), ps.begin(), ps.end());
}

// get the sub-patterns in an array match
Patterns arrayPatterns(const MatchArray& ma) {
  Patterns r;
  r.reserve(ma.size());
  for (size_t i = 0; i < ma.size(); ++i) {
    r.push_back(ma.pattern(i));
  }
  return r;
}

// create an array of dummy "match anything" patterns
Patterns arrayAnyMatches(size_t n) {
  static PatternPtr pany(new MatchAny("_", LexicalAnnotation::null()));
  Patterns r;
  r.resize(n);
  for (size_t i = 0; i < n; ++i) { r[i] = pany; }
  return r;
}

// pull out the patterns from a record match
Patterns recordFieldPatterns(const MatchRecord& mr) {
  Patterns r;
  r.resize(mr.size());
  for (size_t i = 0; i < mr.size(); ++i) {
    r[i] = mr.pattern(i).second;
  }
  return r;
}

///////////////////////////////////////////////////
// makeSplitState
//
//   Purpose:
//     Creates a DFA state by splitting a pattern table on a given column generically
//
//   Inputs:
//     MType  ::: * - the match type split on
//     SValue ::: * - the primitive value type to switch on
//     svalueF :: MType -> SValue - extracts a primitive switch value from a match value
//     makeMatchRow :: MType*Row*Column -> [Row] | Produce a new row after having matched with the match value in the given row/column
//     makeMatchAnyRow :: SValue*Row*Column -> [Row] | Produce a new row from the given row/column after having switched on the given primitive value
//     makeNextState   :: Var*DFA*[Row] -> State     | Produce a successor state for a match on the given variable with a given DFA and successor match table
//     makeSwitchState :: Var*DFA*[(SValue,State)]*State | Produce a switch state on the given variable with the given set of value/state pairs and a default state
//
//   Outputs:
//     A DFA state description performing the required split
///////////////////////////////////////////////////
template <
  typename MType,
  typename SValue,
  SValue (*svalueF)(const MType&),
  void (*makeMatchRow)(const MType&, PatternRows*, const PatternRow&, size_t),
  void (*makeMatchAnyRow)(SValue, PatternRows*, const PatternRow&, size_t),
  stateidx_t (*makeNextState)(const std::string&, SValue, MDFA*, const PatternRows&),
  MStatePtr (*makeSwitchState)(const std::string&, MDFA*, const std::vector< std::pair<SValue, stateidx_t> >&, stateidx_t),
  typename SVLT = std::less<SValue>
>
MStatePtr makeSplitState(MDFA* dfa, const PatternRows& ps, size_t c) {
  using Branches = std::map<SValue, PatternRows, SVLT>;
  using BranchOrder = std::map<SValue, size_t>;

  Branches    bs;
  BranchOrder bos;
  Idxs        anys;
  PatternRows def;

  // accumulate branches for fixed cases
  for (size_t r = 0; r < ps.size(); ++r) {
    if (const MType* mt = is<MType>(ps[r].patterns[c])) {
      SValue sv = svalueF(*mt);
      if (bs.find(sv) == bs.end()) {
        bos[sv] = bs.size(); // remember branch introduction order (this is important for variants)
      }
      PatternRows& outrs = bs[sv];

      // the first time through this branch, we need to make sure that prior match-any rows are prepended
      if (outrs.empty()) {
        for (auto i : anys) {
          makeMatchAnyRow(sv, &outrs, ps[i], c);
          chargeSplitRow(dfa, outrs.back()); // (as soon as it exists: its width is the row maker's to say)
        }
      }

      // add this row to the fixed branch
      makeMatchRow(*mt, &outrs, ps[r], c);
      chargeSplitRow(dfa, outrs.back());
    } else if (is<MatchAny>(ps[r].patterns[c])) {
      // record where this match-any came from, then append it to all states recorded so far
      anys.push_back(r);

      for (auto b = bs.begin(); b != bs.end(); ++b) {
        makeMatchAnyRow(b->first, &b->second, ps[r], c);
        chargeSplitRow(dfa, b->second.back());
      }
    } else {
      throw annotated_error(dfa->rootLA, "Internal error, invalid pattern table received");
    }
  }

  // now accumulate 'catch-all' rows into the default state
  chargeTable(dfa, anys.size(), ps[0].patterns.size() - 1);
  for (auto i : anys) {
    copyRowWithoutColumn(&def, ps[i], c);
  }

  // finally, pull the branch and default jumps together (in introduction order) and make the new state
  using Jump = std::pair<SValue, stateidx_t>;
  using Jumps = std::vector<Jump>;
  Jumps jmps;

  jmps.resize(bs.size());
  for (const auto& b : bs) {
    jmps[bos[b.first]] = Jump(b.first, makeNextState(ps[0].patterns[c]->name(), b.first, dfa, b.second));
  }

  stateidx_t defState = !def.empty() ? makeDFAState(dfa, def) : nullState;

  return makeSwitchState(ps[0].patterns[c]->name(), dfa, jmps, defState);
}

// split on a primitive column into a switch state
PrimitivePtr litValue(const MatchLiteral& ml) { return ml.equivConstant(); }
void makeLitSplitRow(const MatchLiteral&, PatternRows* out, const PatternRow& r, size_t c) { copyRowWithoutColumn(out, r, c); }
void makeLSAnyRow(PrimitivePtr, PatternRows* out, const PatternRow& r, size_t c) { copyRowWithoutColumn(out, r, c); }
stateidx_t makeLSSuccState(const std::string&, PrimitivePtr, MDFA* dfa, const PatternRows& nps) { return makeDFAState(dfa, nps); }

MStatePtr makeLSSwitch(const std::string& switchVar, MDFA* dfa, const SwitchVal::Jumps& jmps, stateidx_t defState) {
  return makeSwitch(dfa, switchVar, jmps, defState);
}

MStatePtr makeLSCvtSwitch(const std::string& switchVar, MDFA* dfa, const SwitchVal::Jumps& jmps, stateidx_t defState) {
  std::string cvn = switchVar + ".cvt";
  LoadVars::Defs ds;
  ds.push_back(LoadVars::Def(cvn, fncall(var("convert", dfa->rootLA), list(var(switchVar, dfa->rootLA)), dfa->rootLA)));
  return MStatePtr(new LoadVars(ds, addState(dfa, makeLSSwitch(cvn, dfa, jmps, defState))));
}

bool forConvertibility(const PatternPtr& p) {
  if (const MatchLiteral* ml = is<MatchLiteral>(p)) {
    return ml->expression() != ExprPtr();
  } else {
    return false;
  }
}

MStatePtr makeLiteralState(MDFA* dfa, const PatternRows& ps, size_t c) {
  if (forConvertibility(ps[0].patterns[c])) {
    return
      makeSplitState<
        MatchLiteral,
        PrimitivePtr,
        &litValue,
        &makeLitSplitRow,
        &makeLSAnyRow,
        &makeLSSuccState,
        &makeLSCvtSwitch,
        PrimPtrLT
      >
      (dfa, ps, c);
  } else {
    return
      makeSplitState<
        MatchLiteral,
        PrimitivePtr,
        &litValue,
        &makeLitSplitRow,
        &makeLSAnyRow,
        &makeLSSuccState,
        &makeLSSwitch,
        PrimPtrLT
      >
      (dfa, ps, c);
  }
}

// split on array match columns into a length load and switch
size_t maSize(const MatchArray& ma) { return ma.size(); }

void makeASplitRow(const MatchArray& ma, PatternRows* out, const PatternRow& r, size_t c) {
  copyRowWithoutColumn(out, r, c);
  prependPatterns(&out->back(), arrayPatterns(ma));
}

void makeASAnyRow(size_t len, PatternRows* out, const PatternRow& r, size_t c) {
  copyRowWithoutColumn(out, r, c);
  prependPatterns(&out->back(), arrayAnyMatches(len));
}

stateidx_t makeASSuccState(const std::string& arrayVar, size_t len, MDFA* dfa, const PatternRows& nps) {
  chargeLoads(dfa, len);

  LoadVars::Defs ds;
  for (size_t i = 0; i < len; ++i) {
    ds.push_back(LoadVars::Def(arrayVar + "." + str::from(i + 1), arrayElement(dfa, arrayVar, i)));
  }
  return addState(dfa, MStatePtr(new LoadVars(ds, makeDFAState(dfa, nps))));
}

MStatePtr makeASSwitch(const std::string& arrayVar, MDFA* dfa, const std::vector< std::pair<size_t, stateidx_t> >& lenjmps, stateidx_t defState) {
  // switch on array length, then load that many elements and continue
  std::string switchVar = arrayVar + ".0";
  SwitchVal::Jumps jmps;
  for (const auto& lj : lenjmps) {
    jmps.push_back(SwitchVal::Jump(PrimitivePtr(new Long(lj.first, dfa->rootLA)), lj.second));
  }

  // open an array view out of this value (for most types this should be a no-op)
  // load array length
  // and then perform the switch
  std::string oarrayVar = arrayVar + ".a";

  stateidx_t switchState = addState(dfa, makeSwitch(dfa, switchVar, jmps, defState));
  LoadVars::Defs ds;
  ds.push_back(LoadVars::Def(oarrayVar, openArray(dfa, arrayVar)));
  ds.push_back(LoadVars::Def(switchVar, arraySize(dfa, oarrayVar)));

  return MStatePtr(new LoadVars(ds, switchState));
}

MStatePtr makeArrayState(MDFA* dfa, const PatternRows& ps, size_t c) {
  return
    makeSplitState<
      MatchArray,
      size_t,
      &maSize,
      &makeASplitRow,
      &makeASAnyRow,
      &makeASSuccState,
      &makeASSwitch
    >
    (dfa, ps, c);
}

// split on string matching
size_t maxStringLen(const PatternRows& ps, size_t c) {
  size_t mlen = 0;
  for (const auto &p : ps) {
    if (const MatchArray* ma = is<MatchArray>(p.patterns[c])) {
      mlen = std::max<size_t>(ma->size(), mlen);
    }
  }
  return mlen;
}

size_t packedSValues(size_t cs) {
  assert(cs % 8 == 0);
  return cs / 8;
}

inline unsigned char spatChar(const MatchArray& ma, size_t i) {
  if (i >= ma.size()) {
    return 0;
  } else if (const MatchLiteral* ml = is<MatchLiteral>(ma.pattern(i))) {
    if (const Char* c = is<Char>(ml->equivConstant())) {
      return static_cast<unsigned char>(c->value());
    } else {
      throw annotated_error(*ml, "Internal error, can't unpack non-char as char");
    }
  } else {
    throw annotated_error(ma, "Internal error, can't unpack non-string as string");
  }
}

template <typename T>
  T translatep(const MatchArray& ma, size_t i) {
    T x = 0;
    for (size_t j = 0; j < sizeof(T); ++j) {
      x |= static_cast<T>(spatChar(ma, i + (sizeof(T) - 1 - j))) << (8 * j);
    }
    return x;
  }

// The columns a text pattern becomes: its length, and its characters eight
// at a time, padded with zeros. The length has to be one of them. Without it
// a value matches when the characters loaded do, and those are padded with
// zeros too, and stop at the longest pattern: "ab" would match any text that
// goes on from "ab" with a zero character.
Patterns sarrayPatterns(const std::string& svarName, size_t cs, const MatchArray& ma) {
  Patterns r;
  PatternPtr lenp(new MatchLiteral(PrimitivePtr(new Long(static_cast<long>(ma.size()), ma.la())), ma.la()));
  lenp->name(svarName + ".n");
  r.push_back(lenp);

  size_t i  = 0;
  while (cs >= 8) {
    PatternPtr qwp(new MatchLiteral(PrimitivePtr(new Long(translatep<unsigned long>(ma, i), ma.la())), ma.la()));
    qwp->name(svarName + ".l" + str::from(i));
    r.push_back(qwp);

    cs -= 8;
    i  += 8;
  }
  assert(cs == 0);
  return r;
}

void addSATableRow(size_t len, const PatternRow& r, size_t c, PatternRows* out) {
  copyRowWithoutColumn(out, r, c);
  if (const MatchArray* ma = is<MatchArray>(r.patterns[c])) {
    prependPatterns(&out->back(), sarrayPatterns(r.patterns[c]->name(), len, *ma));
  } else {
    assert(is<MatchAny>(r.patterns[c]));
    prependPatterns(&out->back(), arrayAnyMatches(1 + packedSValues(len)));
  }
}

MStatePtr makeCharArrayState(MDFA* dfa, const PatternRows& ps, size_t c) {
  static MonoTypePtr longTy(Prim::make("long"));

  // The text is named by a row that matches on it. A row that takes anything
  // here may not name it: where the column is what a variant holds, such a
  // row has its pattern for the whole variant in it (makeVSAnyRow), and the
  // first row may be one of those.
  std::string arrayVar = ps[0].patterns[c]->name();
  for (const auto& p : ps) {
    if (is<MatchArray>(p.patterns[c]) != nullptr) {
      arrayVar = p.patterns[c]->name();
      break;
    }
  }
  auto      mlen     = align<size_t>(maxStringLen(ps, c) + 1, 8);
  size_t      cs       = mlen;
  
  // every row gets a column for each 8 characters of the longest string, and
  // the state a load for each, so that is charged before any of it is made
  // (and one of each for the length)
  chargeLoads(dfa, 2 + packedSValues(mlen));
  chargeTable(dfa, ps.size(), ps[0].patterns.size() + packedSValues(mlen));

  LoadVars::Defs ds;

  // open this array (usually a no-op)
  std::string oarrayVar = arrayVar + ".a";
  ds.push_back(LoadVars::Def(oarrayVar, openArray(dfa, arrayVar)));

  // load its length
  ds.push_back(LoadVars::Def(arrayVar + ".n", arraySize(dfa, oarrayVar)));

  // load string values
  size_t i = 0;
  while (cs >= 8) {
    ds.push_back(LoadVars::Def(arrayVar + ".l" + str::from(i), assume(charArrElement(dfa, "packCArrLong", oarrayVar, i), longTy, dfa->rootLA)));
    cs -= 8;
    i  += 8;
  }
  assert(cs == 0);

  // generate the successor table
  PatternRows nps;
  for (const auto &p : ps) {
    addSATableRow(mlen, p, c, &nps);
  }

  // and that's it!
  return MStatePtr(new LoadVars(ds, makeDFAState(dfa, nps)));
}

bool canMakeCharArrayState(const PatternRows& ps, size_t c) {
  bool seemsLegit = false;
  for (const auto &p : ps) {
    if (const MatchArray* ma = is<MatchArray>(p.patterns[c])) {
      for (size_t i = 0; i < ma->size(); ++i) {
        if (const MatchLiteral* ml = is<MatchLiteral>(ma->pattern(i))) {
          if (is<Char>(ml->equivConstant()) != nullptr) {
            seemsLegit = true;
          }
        } else {
          return false;
        }
      }
    } else if (is<MatchAny>(p.patterns[c]) == nullptr) {
      return false;
    }
  }
  return seemsLegit;
}

size_t canMakeCharArrStateAtColumn(MDFA* dfa, const PatternRows& ps) {
  if (dfa->c->buildColumnwiseMatches()) {
    return ps[0].patterns.size(); // don't bother packing strings if we're compiling columnwise
  }

  for (size_t c = 0; c < ps[0].patterns.size(); ++c) {
    if (canMakeCharArrayState(ps, c)) {
      return c;
    }
  }
  return ps[0].patterns.size();
}

// split on record load/matches
MStatePtr makeRecordState(MDFA* dfa, const PatternRows& ps, size_t c) {
  // get the fields to load
  LoadVars::Defs defs;

  const MatchRecord* r0 = is<MatchRecord>(ps[0].patterns[c]);
  if (r0 != nullptr) {
    chargeLoads(dfa, r0->size());
    for (size_t fi = 0; fi < r0->size(); ++fi) {
      const MatchRecord::Field& f = r0->pattern(fi);
      chargeName(dfa, f.first);
      defs.push_back(LoadVars::Def(f.second->name(), field(dfa, r0->name(), f.first)));
    }
  } else {
    throw annotated_error(*ps[0].patterns[c], "Internal error, can't make record state from non-record pattern");
  }

  // eliminate this column and add new columns for field patterns
  // (a column for each field in every row, charged before the rows are made)
  chargeTable(dfa, ps.size(), ps[0].patterns.size() - 1 + defs.size());
  PatternRows cdef;

  for (const auto &p : ps) {
    if (const MatchRecord* mr = is<MatchRecord>(p.patterns[c])) {
      // each row's field patterns become columns tested against the fields loaded for the
      // first row, so every record here has to have those fields, in that order
      // (validation pads and type-checks them to agree: this is a backstop, since rows
      //  of different widths would be read out of bounds from here on)
      bool sameFields = mr->size() == r0->size();
      for (size_t fi = 0; sameFields && fi < mr->size(); ++fi) {
        sameFields = mr->pattern(fi).first == r0->pattern(fi).first;
      }
      if (!sameFields) {
        throw annotated_error(*p.patterns[c], "Internal error, record patterns in one column have different fields");
      }

      copyRowWithoutColumn(&cdef, p, c);
      prependPatterns(&cdef.back(), recordFieldPatterns(*mr));
    } else if (is<MatchAny>(p.patterns[c]) != nullptr) {
      copyRowWithoutColumn(&cdef, p, c);
      prependPatterns(&cdef.back(), arrayAnyMatches(defs.size()));
    } else {
      throw annotated_error(*p.patterns[c], "Internal error, invalid pattern table received");
    }
  }

  // now just load and continue
  return MStatePtr(new LoadVars(defs, makeDFAState(dfa, cdef)));
}

// split on variant switch/matches
std::string varCtor(const MatchVariant& mv) { return mv.label(); }

void makeVariantSplitRow(const MatchVariant& mv, PatternRows* out, const PatternRow& r, size_t c) {
  copyRowWithoutColumn(out, r, c);
  out->back().patterns.insert(out->back().patterns.begin(), mv.value());
}

void makeVSAnyRow(std::string, PatternRows* out, const PatternRow& r, size_t c) {
  copyRowWithoutColumn(out, r, c);
  out->back().patterns.insert(out->back().patterns.begin(), r.patterns[c]);
}

stateidx_t makeVSSuccState(const std::string&, std::string, MDFA* dfa, const PatternRows& nps) {
  return makeDFAState(dfa, nps);
}

MStatePtr makeVSSwitch(const std::string& switchVar, MDFA* dfa, const SwitchVariant::CtorJumps& jmps, stateidx_t defState) {
  for (const auto& jmp : jmps) {
    chargeName(dfa, jmp.first);
  }
  return MStatePtr(new SwitchVariant(switchVar, jmps, defState));
}

MStatePtr makeVariantState(MDFA* dfa, const PatternRows& ps, size_t c) {
  return
    makeSplitState<
      MatchVariant,
      std::string,
      &varCtor,
      &makeVariantSplitRow,
      &makeVSAnyRow,
      &makeVSSuccState,
      &makeVSSwitch
    >
    (dfa, ps, c);
}

// split on regex switch/matches
// Regex columns are matched by one function per column rather than one per
// DFA state. A split on any other column hands each branch a subset of the
// rows, so as the table is deconstructed the same column is tested at many
// states, each with its own subset of the column's regexes -- and a function
// compiled for each subset would repeat the NFA/DFA construction, definition,
// type inference and machine code generation once per state. Since a state
// needs to know only which of *its* rows a string matches, the function
// compiled for every regex the column can test answers at every state: the
// result it returns is a set of matched column regexes, and the rows to
// follow are those of the state whose regex lies in that set.
//
// Measured on the test suite's 70x12 table (Matching/largeMatchTableCompileTime)
// this replaces 888 regex functions with six.

// gather every regex a column can test, walking nested patterns in the same
// order that deconstruction later assigns them names. Arrays of chars are
// counted too, since a column that mixes them with real regexes matches them
// as regexes; those that cannot be so translated are left out here (the
// column will fail the same way it does now if it comes to one).
//
// A regex is worked on as a tree -- encoded as the key it is found by here,
// and translated to states of the NFA that its column's function is made
// from -- and as a tree it has as many terms as expandedRegexSize says, which
// can be thousands for each character written ('E+' is 'E E*', so every '+'
// around a group doubles it). rejectOversizedRegex bounds that for one regex.
// Nothing bounded it for the regexes of a table together: 200 rows of 50
// characters that each expand to 90,108 terms, just inside that bound, were an
// NFA of 8 million states, and 2.8GB before the regex budgets had anything to
// measure (ANT-2026-GXWPF3KL; one row of 2,000 such columns was 885MB of
// keys). So each regex pattern written in a table is charged to the match
// for the terms it expands to, matchRegexTermCells cells each, where it is
// first met and before it is encoded. An array of chars is not: it expands to
// two terms for each character and no more.

// the regex that an array-of-chars pattern is matched as in a column that
// also holds regexes. It is translated once for the match and not at every
// state that tests the column, so that every state has the same regex for it
// and finds its place in the column by address (columnRegexIndex)
static RegexPtr arrayRegex(MDFA* dfa, const PatternPtr& p) {
  auto ar = dfa->arrayRegexes.find(p.get());
  if (ar != dfa->arrayRegexes.end()) {
    return ar->second.second;
  }

  const MatchArray* ma = is<MatchArray>(p);
  if (ma == nullptr) {
    throw annotated_error(*p, "Internal error, can't normalize non-array match to regex");
  }
  PatternPtr rp = MatchRegex::toRegex(*ma);
  RegexPtr   r  = is<MatchRegex>(rp)->value();

  dfa->arrayRegexes[p.get()] = std::make_pair(p, r);
  return r;
}

// The variables that the capture groups of a regex are bound to
//
// A capture group is written with a name, '(?<x>.*)', and that name is a
// variable in its row's guard and result. It used to be the variable that
// the state testing the regex bound, too, with a 'let' around the states that
// follow. But those states are code written here, which refers to functions
// by name: the next group of the same regex is loaded with 'slice', the next
// regex column is run over the 'size' of its string, a column of strings is
// opened with 'openArrayView'. A group named like one of those hid it from
// the code that came after: '(?<slice>a)(?<x>b)' was a type error wherever
// 'slice' was not the last group loaded. And one name is one variable, so
// where a string matched two regexes of a column that each had a group of
// the same name, the first row read what the second row's regex captured.
//
// So a group is bound to a variable that no program can write and that only
// the regex's own rows read: the column's variable, the position of the regex
// among those the column tests (rows that write the same regex share what it
// captures, as before), and the name of the group. The rows of the regex have
// the group's name replaced by that variable in their guard and result, as
// the variables of every other kind of pattern are replaced (assignNames in
// pattern.C). That is done once for the match, before any state is made
// (bindRegexCaptures).
//
// What this does not change: a name bound around a match by the program
// itself -- by 'let', a function, or the pattern of an enclosing match, a
// capture group included -- still hides the functions that the match inside
// it is written with.
static std::string regexCaptureVarPrefix(const std::string& colVar, size_t regexIdx) {
  return colVar + ".cap" + str::from(regexIdx) + ".";
}

// the position of a regex among those its column can test, adding it to them
// if it is not there (after collectColumnRegexes it should be, but
// correctness only asks that every regex a state tests be among them).
//
// A regex is encoded the first time it is seen and found by its address from
// then on. It used to be encoded at every state that tested it -- once here,
// once more to find its row, and once again with every other regex of the
// column when the column's function was asked for -- so that 250 states
// testing a column of ten regexes that expand to 42,000 terms each spent 68
// seconds on 4KB of text (ANT-2026-G97OGA1H).
static size_t columnRegexIndex(MDFA* dfa, const std::string& colVar, const RegexPtr& r, bool written) {
  ColumnRegexes& crs = dfa->columnRegexes[colVar];

  auto placed = crs.placed.find(r.get());
  if (placed != crs.placed.end()) {
    return placed->second;
  }

  rejectOversizedRegex(r);
  if (written) {
    chargeTable(dfa, expandedRegexSize(r), matchRegexTermCells);
  }

  const std::string k = regexKey(r);
  auto ki = crs.index.find(k);
  size_t i = 0;
  if (ki != crs.index.end()) {
    i = ki->second;
  } else {
    i = crs.regexes.size();
    crs.index[k] = i;
    crs.regexes.push_back(r);
    crs.fn.reset();
  }

  crs.placed[r.get()] = i;
  crs.held.push_back(r);
  return i;
}

// (each regex pattern is told here, too, which variables its capture groups
//  are bound to where it matches: see regexCaptureVarPrefix)
static void collectColumnRegexes(MDFA* dfa, const PatternPtr& p) {
  if (MatchRegex* mr = is<MatchRegex>(p)) {
    mr->captureVarPrefix(regexCaptureVarPrefix(mr->name(), columnRegexIndex(dfa, mr->name(), mr->value(), true)));
  } else if (const MatchArray* ma = is<MatchArray>(p)) {
    try {
      columnRegexIndex(dfa, ma->name(), arrayRegex(dfa, p), false);
    } catch (std::exception&) {
    }
    for (size_t i = 0; i < ma->size(); ++i) {
      collectColumnRegexes(dfa, ma->pattern(i));
    }
  } else if (const MatchRecord* mrec = is<MatchRecord>(p)) {
    for (size_t i = 0; i < mrec->size(); ++i) {
      collectColumnRegexes(dfa, mrec->pattern(i).second);
    }
  } else if (const MatchVariant* mv = is<MatchVariant>(p)) {
    collectColumnRegexes(dfa, mv->value());
  }
}

void collectColumnRegexes(MDFA* dfa, const PatternRows& ps) {
  for (const auto& r : ps) {
    for (const auto& p : r.patterns) {
      collectColumnRegexes(dfa, p);
    }
  }
}

// the rows of a table, with the capture groups of each row's regexes replaced
// in its guard and result by the variables they are bound to
// (regexCaptureVarPrefix; a row without capture groups is left as it is)
static PatternRows bindRegexCaptures(const PatternRows& ps) {
  PatternRows rows = ps;
  for (auto& row : rows) {
    const VarMapping cvm = regexCaptureMapping(row.patterns);
    if (!cvm.empty()) {
      bool renamed = false;
      if (row.guard) {
        ExprPtr g = substitute(cvm, row.guard, &renamed);
        if (renamed) { row.guard = g; }
      }
      renamed = false;
      ExprPtr r = substitute(cvm, row.result, &renamed);
      if (renamed) { row.result = r; }
    }
  }
  return rows;
}

// the function that matches every regex of a column: made once for the
// match, when the first state that tests the column asks for it, with the
// results that say each regex matched
static std::shared_ptr<const ColumnRegexFn> columnRegexFn(MDFA* dfa, const std::string& colVar) {
  ColumnRegexes& crs = dfa->columnRegexes[colVar];

  if (!crs.fn) {
    auto crf = std::make_shared<ColumnRegexFn>();
    crf->fn = makeRegexFn(dfa->c, crs.regexes, dfa->rootLA);

    crf->resultsOf.resize(crs.regexes.size());
    for (const auto& rstate : crf->fn.rstates) {
      for (auto rgx : rstate.second) {
        if (rgx < crf->resultsOf.size()) {
          crf->resultsOf[rgx].push_back(rstate.first);
        }
      }
    }
    crs.fn = crf;
  }
  return crs.fn;
}

// charge the match being compiled for the captured values that a state is
// about to load for the rows a regex result selects (as any other load is
// charged: see chargeLoads). Each is a 'let' in the expression the match
// becomes, so more of them at once than an expression may nest levels are
// refused here, before they are made, rather than when the match is finished.
static void chargeCaptureLoads(MDFA* dfa, size_t loads) {
  if (loads > maxExprNestingDepth) {
    throw annotated_error(dfa->rootLA, "match expression is too complex to compile (" + str::from(loads) + " regex capture groups are bound at once, as that many nested levels, past the limit of " + str::from(maxExprNestingDepth) + ")");
  }
  chargeMatchTableCells(&dfa->tableCells, loads * matchLoadCells, dfa->rootLA);
}

MStatePtr makeRegexState(MDFA* dfa, const PatternRows& ps, size_t c) {
  std::string switchVar = ps[0].patterns[c]->name();

  // remember the match-any rows, and which column regex each other row tests
  // (an array of chars beside the regexes is tested as the regex it spells)
  std::set<size_t>    matchAnyRows;
  std::vector<bool>   testsRegex(ps.size(), false);
  std::vector<size_t> rowRegexIdx(ps.size(), 0);
  for (size_t r = 0; r < ps.size(); ++r) {
    const PatternPtr& p = ps[r].patterns[c];

    if (const MatchRegex* mr = is<MatchRegex>(p)) {
      testsRegex[r]  = true;
      rowRegexIdx[r] = columnRegexIndex(dfa, switchVar, mr->value(), true);
    } else if (is<MatchArray>(p) != nullptr) {
      testsRegex[r]  = true;
      rowRegexIdx[r] = columnRegexIndex(dfa, switchVar, arrayRegex(dfa, p), false);
    } else if (is<MatchAny>(p) != nullptr) {
      matchAnyRows.insert(r);
    } else {
      throw annotated_error(*p, "Internal error, invalid pattern table received");
    }
  }

  // make (or reuse) the function that matches every regex in this column
  // (held here: the states made below can come back to the column)
  const std::shared_ptr<const ColumnRegexFn> colFn   = columnRegexFn(dfa, switchVar);
  const CRegexes&                            regexFn = colFn->fn;

  // open a char array on the match value (usually this will be a no-op)
  // then call the regex function to get the set of continuation rows to follow
  std::string oarrayVar   = switchVar + ".a";
  std::string rcheckVar   = switchVar + ".rgxcheck";

  LoadVars::Defs ds;
  ds.push_back(LoadVars::Def(oarrayVar, openArray(dfa, switchVar)));
  ds.push_back(LoadVars::Def(rcheckVar,
    fncall(
      var(regexFn.fname, dfa->rootLA), list(
        var(oarrayVar, dfa->rootLA),
        constant(static_cast<long>(0), dfa->rootLA),
        fncall(var("size", dfa->rootLA), list(var(oarrayVar, dfa->rootLA)), dfa->rootLA),
        constant(static_cast<int>(0), dfa->rootLA)),
      dfa->rootLA
    )
  ));

  // each result of the column function selects the rows here whose regex it
  // matched; results that select the same rows lead to the same state, and a
  // result that selects none of them is the same as no match at all.
  //
  // The results are those of every regex in the column, not of the rows that
  // are here, and regexes that can match together have a result for each
  // combination of them that does: eleven of the form '.*a.*' have 2,048,
  // and 1,024 of those select a row that tests one of the eleven. So what is
  // made here is not bounded by the rows of the state, and none of it was
  // charged: 1,600 states with one such row each made 1.6 million switch
  // cases, for 6,402 cells, and took 1.5GB to read from 42KB of text
  // (ANT-2026-GMV9SUBQ). Each row that a result selects is charged before it
  // is noted, as a row with no columns is (a quarter of a cell), and each
  // result that selects any is charged matchRegexCaseCells before a case is
  // made for it. Only the results that select a row here are visited: a row
  // brings the results of its own regex (ColumnRegexFn::resultsOf).
  using MatchedRows = std::vector<size_t>;

  size_t selections = 0;
  for (size_t r = 0; r < ps.size(); ++r) {
    if (testsRegex[r]) {
      selections += colFn->resultsOf[rowRegexIdx[r]].size();
    }
  }
  chargeTable(dfa, selections, 0);

  std::map<size_t, MatchedRows> rowsByResult;
  for (size_t r = 0; r < ps.size(); ++r) {
    if (testsRegex[r]) {
      for (auto result : colFn->resultsOf[rowRegexIdx[r]]) {
        rowsByResult[result].push_back(r);
      }
    }
  }
  chargeTable(dfa, rowsByResult.size(), matchRegexCaseCells);

  std::map<MatchedRows, std::vector<size_t>> resultsByRows;
  for (auto& rr : rowsByResult) {
    resultsByRows[rr.second].push_back(rr.first);
  }

  // based on the match result, branch to a reduced table
  SwitchVal::Jumps sjmps;
  for (const auto& rr : resultsByRows) {
    // the rows this result matched and every match-any row, charged before they are copied
    chargeTable(dfa, rr.first.size() + matchAnyRows.size(), ps[0].patterns.size() - 1);

    // the captured data to load: that of every regex matched here, in row
    // order (charged before it is unpacked, with each name that is copied)
    std::vector<size_t> unpack;
    std::set<size_t>    unpacked;
    size_t              loads = 0;
    for (const auto& r : rr.first) {
      if (unpacked.insert(rowRegexIdx[r]).second) {
        unpack.push_back(rowRegexIdx[r]);

        auto cvars = regexFn.captureVarsAt.find(rowRegexIdx[r]);
        if (cvars != regexFn.captureVarsAt.end() && !cvars->second.empty()) {
          // (and one more for what the groups are found in)
          loads += cvars->second.size() + 1;
          for (const auto& vn : cvars->second) {
            chargeName(dfa, vn);
          }
        }
      }
    }
    chargeCaptureLoads(dfa, loads);

    CVarDefs cvds;
    for (auto rgx : unpack) {
      CVarDefs rcvds = unpackCaptureVars(switchVar, oarrayVar, switchVar + ".spans" + str::from(rgx), regexFn, rgx, dfa->rootLA, regexCaptureVarPrefix(switchVar, rgx));
      cvds.insert(cvds.end(), rcvds.begin(), rcvds.end());
    }

    PatternRows ktbl;
    auto anyr = matchAnyRows.begin();

    for (const auto& r : rr.first) {
      // all match-any values prior to this row must take priority
      for (; anyr != matchAnyRows.end() && *anyr < r; ++anyr) {
        copyRowWithoutColumn(&ktbl, ps[*anyr], c);
      }

      // then we've matched this row at this column
      copyRowWithoutColumn(&ktbl, ps[r], c);
    }

    // include all trailing match-any rows at the end of this reduced table
    for (; anyr != matchAnyRows.end(); ++anyr) {
      copyRowWithoutColumn(&ktbl, ps[*anyr], c);
    }

    // in this case, follow this continuation and load variables for it
    stateidx_t nextState = makeDFAState(dfa, ktbl);

    // A state that several results lead to is written once, as a function
    // they call -- except a table lowered to a primitive match, whose switch
    // is written where it is led to from (see liftDFAExpr), on the ground
    // that whatever leads to it was charged for a table of its rows. The
    // results past the first here were not, so each is charged for that
    // table now, as built and as kept.
    const bool   rewritten = cvds.empty() && dfa->states[nextState]->isPrimMatchRoot;
    const size_t ktblCols  = std::max<size_t>(1, ps[0].patterns.size() - 1);

    if (!cvds.empty()) {
      nextState = addState(dfa, MStatePtr(new LoadVars(cvds, nextState)));
    }
    // (the state was made with one reference; each further result that
    // jumps to it is another)
    for (size_t i = 0; i < rr.second.size(); ++i) {
      if (i > 0 && rewritten) {
        chargeTable(dfa, ktbl.size(), ktblCols);
        chargeTable(dfa, ktbl.size(), ktblCols);
      }
      sjmps.push_back(SwitchVal::Jump(PrimitivePtr(new Int(static_cast<int>(rr.second[i]), dfa->rootLA)), nextState));
      if (i > 0) {
        addRef(dfa, nextState);
      }
    }
  }

  // otherwise if we didn't match anything, branch to a default table containing just the match-any states (if applicable)
  // (charged before it is made, like the tables above)
  chargeTable(dfa, matchAnyRows.size(), ps[0].patterns.size() - 1);
  PatternRows def;
  for (auto r : matchAnyRows) {
    copyRowWithoutColumn(&def, ps[r], c);
  }
  stateidx_t defState = !def.empty() ? makeDFAState(dfa, def) : nullState;

  // and that's our state ... a load for the regex call and a branch on its result
  return MStatePtr(new LoadVars(ds, addState(dfa, makeLSSwitch(rcheckVar, dfa, sjmps, defState))));
}

// there are five ways that we can deconstruct a pattern table:
//   literal -- a switch on literal values branching to other states
//   array   -- a switch on array sizes, branching to other states (with corresponding element loads)
//              (in the case of char arrays, we do something a little different for fast compile times)
//   regex   -- a switch on regular expressions, branching to states where matched
//   record  -- load the fields of a record and branch to other states
//   variant -- switch on the constructors of a variant and branch to other states
struct makeSuccStateF : public switchPattern<MStatePtr> {
  MDFA* dfa;
  const PatternRows& ps;
  size_t c;
  makeSuccStateF(MDFA* dfa, const PatternRows& ps, size_t c) : dfa(dfa), ps(ps), c(c) { }

  [[noreturn]] MStatePtr with(const MatchAny* ma) const override {
    throw annotated_error(*ma, "Internal error, can't deconstruct wildcard columns in match expression");
  }

  MStatePtr with(const MatchLiteral*) const override { return makeLiteralState(dfa, ps, c); }
  MStatePtr with(const MatchRegex*)   const override { return makeRegexState(dfa, ps, c); }
  MStatePtr with(const MatchRecord*)  const override { return makeRecordState(dfa, ps, c); }
  MStatePtr with(const MatchVariant*) const override { return makeVariantState(dfa, ps, c); }

  // if we have a 'match array' column but it's got a regex somewhere, then we actually
  // need to apply regex match logic (otherwise we can match as an array)
  // (makeRegexState reads an array of chars in the column as the regex that
  // spells it, which is what allows literal matches and regex matches to be
  // mixed in a single column; it does that row by row, without a copy of the
  // table made for it)
  MStatePtr with(const MatchArray*) const override {
    for (const auto &p : ps) {
      if (is<MatchRegex>(p.patterns[c]) != nullptr) {
        return makeRegexState(dfa, ps, c);
      }
    }
    return makeArrayState(dfa, ps, c);
  }
};

MStatePtr makeSuccState(MDFA* dfa, const PatternRows& ps, size_t c) {
  return switchOf(ps[0].patterns[c], makeSuccStateF(dfa, ps, c));
}

// choose which column to deconstruct
// the current scoring function just gives a rough measurement of how many matches are done in a given column
struct scorePatternF : public switchPattern<size_t> {
  // don't count the same primitive twice
  mutable PrimitiveSet recprims;

  size_t with(const MatchAny*) const override {
    return 0;
  }

  size_t with(const MatchLiteral* ml) const override {
    return this->recprims.insert(ml->equivConstant()).second ? 1 : 0;
  }

  size_t with(const MatchArray* ma) const override {
    size_t s = 1;
    for (size_t i = 0; i < ma->size(); ++i) {
      s += switchOf(ma->pattern(i), *this);
    }
    return s;
  }

  size_t with(const MatchRegex*) const override {
    return 1;
  }

  size_t with(const MatchRecord* mr) const override {
    size_t s = 0;
    for (size_t i = 0; i < mr->size(); ++i) {
      s += switchOf(mr->pattern(i).second, *this);
    }
    return s;
  }

  size_t with(const MatchVariant* mv) const override {
    return 1 + switchOf(mv->value(), *this);
  }
};

size_t columnScore(const PatternRows& ps, size_t c) {
  size_t s = 0;
  scorePatternF matchCounter;
  for (const auto& p : ps) {
    s += switchOf(p.patterns[c], matchCounter);
  }
  return s;
}

size_t choosePivotColumn(const PatternRows& ps) {
  size_t chosenColumn = ps[0].patterns.size();
  size_t currentScore = std::numeric_limits<size_t>::max();

  size_t bestArrayColumn = ps[0].patterns.size();
  size_t bestArrayScore  = std::numeric_limits<size_t>::max();

  for (size_t c = 0; c < ps[0].patterns.size(); ++c) {
    if (is<MatchAny>(ps[0].patterns[c]) == nullptr) {
      size_t csc = 1 + columnScore(ps, c);
      if (csc < currentScore) {
        chosenColumn = c;
        currentScore = csc;
      }

      if ((is<MatchArray>(ps[0].patterns[c]) != nullptr) && csc < bestArrayScore) {
        bestArrayColumn = c;
        bestArrayScore  = csc;
      }
    }
  }

  // prefer array selection (for GLM)
  if (bestArrayColumn < ps[0].patterns.size()) {
    return bestArrayColumn;
  } else {
    return chosenColumn;
  }
}

// is a pattern table just a set of primitive selection rules?
bool isPrimSelection(bool alwaysLowerPrimMatchTables, const PatternRows& ps) {
  // heuristically avoid prim selection derivation for "small tables"
  if (!alwaysLowerPrimMatchTables && ps.size() < 500) {
    return false;
  }

  // there can't be any guards in a primitive selection
  for (const auto &p : ps) {
    if (p.guard) {
      return false;
    }
  }

  // any match on a composite value (record, array, variant) doesn't count as primitive
  // we also can't (currently) have convertible values in primitive tests
  bool seemsLegit = false;

  for (size_t c = 0; c < ps[0].patterns.size(); ++c) {
    for (const auto &p : ps) {
      if (const MatchLiteral* ml = is<MatchLiteral>(p.patterns[c])) {
        if (ml->expression()) {
          return false;
        } else {
          // one constant is as good as all constants
          seemsLegit = true;
          break;
        }
      } else if (is<MatchAny>(p.patterns[c]) == nullptr) {
        return false;
      }
    }
  }

  return seemsLegit;
}

// assuming that a pattern table represents a primitive selection, determine its argument sequence
PrimFArgs makePrimFArgs(const PatternRows& ps) {
  PrimFArgs args;
  for (size_t c = 0; c < ps[0].patterns.size(); ++c) {
    for (const auto & p : ps) {
      if (const MatchLiteral* ml = is<MatchLiteral>(p.patterns[c])) {
        args.push_back(PrimFArg(ml->name(), ml->equivConstant()->primType()));
        break;
      }
    }
  }
  return args;
}

// does it make sense and is it worthwhile to decompose this table column-wise?
bool shouldDecomposeColumnwise(MDFA* dfa, const PatternRows& ps) {
  // it only makes sense to decompose columnwise if the table has at least one row, at least two columns
  if (ps.empty() || ps[0].patterns.size() <= 1) {
    return false;
  }

  // there's some overhead with this method, so only do it if the user asks for it
  if (!dfa->c->buildColumnwiseMatches()) {
    return false;
  }

  // don't bother doing this for small tables
  if (ps.size() * ps[0].patterns.size() < 100) {
    return false;
  }

  // the logic in makeColRowsetCalcExpr assumes column counts fit in a byte
  if (ps[0].patterns.size() > 256) {
    return false;
  }

  // OK let's do it!
  return true;
}

// calculate a set of implied rows from a single column of a match table
ExprPtr makeColRowsetCalcExpr(MDFA* dfa, const PatternRows& ps, size_t c, const std::string& rcVarName, std::vector<uint8_t>* skipCounts) {
  bool isFinal = c == ps[0].patterns.size() - 1;

  PatternRows cps;
  for (size_t r = 0; r < ps.size(); ++r) {
    auto rcVar = fncall(var("saelem", dfa->rootLA), list(var(rcVarName, dfa->rootLA), constant(static_cast<size_t>(r), dfa->rootLA)), dfa->rootLA);

    if (!isFinal) {
      if (refutable(ps[r].patterns[c])) {
        auto markRowExpr = assign(rcVar, fncall(var("badd", dfa->rootLA), list(rcVar, constant(static_cast<uint8_t>(1), dfa->rootLA)), dfa->rootLA), dfa->rootLA);
        cps.push_back(PatternRow(list(ps[r].patterns[c]), let("_", markRowExpr, constant(false, dfa->rootLA), dfa->rootLA), mktunit(dfa->rootLA)));
      } else {
        ++(*skipCounts)[r];
      }
    } else {
      if (r < ps.size()-1) {
        auto checkCount = fncall(var("beq", dfa->rootLA), list(rcVar, constant(static_cast<uint8_t>(ps[0].patterns.size()-(1+(*skipCounts)[r])), dfa->rootLA)), dfa->rootLA);
        cps.push_back(PatternRow(list(ps[r].patterns[c]), ps[r].guard ? fncall(var("and",dfa->rootLA), list(checkCount, ps[r].guard), dfa->rootLA) : checkCount, ps[r].result));
      } else {
        if (ps[r].guard != ExprPtr()) {
          throw annotated_error(*ps[r].guard, "Inexhaustive patterns in match expression after guard");
        }
        cps.push_back(PatternRow(list(ps[r].patterns[c]), ps[r].result));
      }

      // always ref the row result (may leave unreachable rows undetected)
      addState(dfa, MStatePtr(new FinishExpr(ps[r].result)));
    }
  }
  if (!isFinal) {
    cps.push_back(PatternRow(list(PatternPtr(new MatchAny("_", dfa->rootLA))), mktunit(dfa->rootLA)));
  }

  return liftDFAExpr(dfa->c, cps, dfa->rootLA);
}

// convert a pattern table to a DFA state by aggregating test results for each column
stateidx_t makeColAggrDFAState(MDFA* dfa, const PatternRows& ps) {
  // make an expr for each column to compute its implied rowset
  LoadVars::Defs       sdefs;
  std::string          rcname = ".rc." + freshName();
  std::vector<uint8_t> skipCounts(ps.size(), 0);
  
  sdefs.push_back(LoadVars::Def(rcname, assume(fncall(var("newPrimZ", dfa->rootLA), list(mktunit(dfa->rootLA)), dfa->rootLA), arrayty(primty("byte"), ps.size()), dfa->rootLA)));
  for (size_t c = 0; c < ps[0].patterns.size()-1; ++c) {
    sdefs.push_back(LoadVars::Def("_", makeColRowsetCalcExpr(dfa, ps, c, rcname, &skipCounts)));
  }

  return
    addState(dfa, MStatePtr(
      new LoadVars(
        sdefs,
        addState(dfa, MStatePtr(new FinishExpr(makeColRowsetCalcExpr(dfa, ps, ps[0].patterns.size()-1, rcname, &skipCounts))))
      )
    ));
}

// whether an expression is made of more than n terms (walked with an explicit
// stack, and only as far as it takes to tell)
static bool hasMoreTermsThan(const ExprPtr& e, size_t n) {
  Exprs  pending = list(e);
  size_t terms   = 0;

  while (!pending.empty()) {
    const ExprPtr x = pending.back();
    pending.pop_back();

    if (x) {
      if (++terms > n) {
        return true;
      }
      const Exprs xs = subExprs(x);
      pending.insert(pending.end(), xs.begin(), xs.end());
    }
  }
  return false;
}

// A row's guard is tested by a state that also says where to go when the
// guard fails, so a guarded row that is reached with several different
// remainders of the table (a row that does not test the column the rows
// around it are split on) has its guard in as many states, and each of them
// was lowered with the whole guard written out in it. That compounds where
// guards nest: a four-row match that tests its guard in three states, nested
// 16 deep in that guard, is 1,060 bytes of text and 3^16 copies of the
// innermost guard, and ran out of memory while it was read
// (ANT-2026-ZOIUYONI).
//
// A row's result does not have this problem because it is a state of its
// own, which every branch that ends in the row refers to and which is folded
// into one function when several do. So a guard gets such a state too, and
// when more than one state tests it they call the one function made for it
// (see guardExpr, below).
//
// Only a guard of more than maxUnsharedTerms terms, though, and only when
// more than one state of the finished DFA tests it. A folded state cannot be
// passed a variable whose name is also a global's (liftDFAExpr leaves out
// every name the environment knows), so a guard that is folded and uses such
// a variable no longer type-checks:
//
//   (\a b max. match a b with | 0 0 -> 1 | _ y where y > max -> 2 | 1 2 -> 3 | 2 _ -> 5 | _ _ -> 4)(1,2,10)
//
// is 3 with its guard written out in four states, and "Cannot unify types"
// with the guard folded (max is a global). It is always that error and never
// a wrong value: the function made for the guard still refers to the local,
// which makes it a closure where a plain function is called. Row results that
// ordinary states share have always had that restriction; guards had not, and
// guards as programs write them keep it that way: the largest guard in the
// prelude and the test suite before this was 7 terms.
//
// So who is affected is exactly this: a match with a guard of more than 64
// terms that more than one state tests, where the guard uses a variable of
// an enclosing scope that has the name of a global -- a lambda parameter, a
// let, or a variable bound by a pattern of an enclosing match (the variables
// of the match's own patterns are renamed before this, and are passed). That
// compiled before and is a type error now.
//
// What a nested match compiles to is past the bound after a level or two, so
// the growth by nesting is stopped all the same, and what is small enough to
// be written out costs at most this many terms for each state that it is
// written into, and each of those states has been charged for.
//
// The same bound decides which results of a primitive match are shared
// (liftPrimMatchExpr), with the same consequence for a result over the bound
// that uses such a variable. A result of 64 terms or fewer is never moved
// into a function by any of this: it is written where it was before.
static const size_t maxUnsharedTerms = 64;

// convert a pattern table to a DFA state by picking a column to discriminate on, branching to subtables on that column value
stateidx_t makeColPivotDFAState(MDFA* dfa, const PatternRows& ps) {
  stateidx_t result = nullState;

  // choose a column to deconstruct
  // if no column can be chosen, there is only one path -- the immediate return expression
  size_t c = choosePivotColumn(ps);
  if (c < ps[0].patterns.size()) {
    if (dfa->inPrimSel || !isPrimSelection(dfa->c->alwaysLowerPrimMatchTables(), ps)) {
      result = addState(dfa, makeSuccState(dfa, ps, c));
    } else {
      dfa->inPrimSel = true;
      MStatePtr succState = makeSuccState(dfa, ps, c);
      dfa->inPrimSel = false;

      succState->isPrimMatchRoot = true;
      succState->primFArgs       = makePrimFArgs(ps);
      result = addState(dfa, succState);
    }
  } else if (ps[0].guard) {
    SwitchVal::Jumps jmps;
    jmps.push_back(SwitchVal::Jump(PrimitivePtr(new Bool(true, dfa->rootLA)), addState(dfa, MStatePtr(new FinishExpr(ps[0].result)))));

    // the rest of the table is copied for the state that follows a failed
    // guard, so a run of guarded rows copies what is left of it once per row
    // (rows with no column left to test, as a rule: see chargeTable)
    chargeTable(dfa, ps.size() - 1, ps[0].patterns.size());

    PatternRows tail;
    tableTail(&tail, ps);
    if (tail.empty()) {
      throw annotated_error(*ps[0].guard, "Inexhaustive patterns in match expression after guard");
    }

    size_t guardS = addState(dfa, MStatePtr(new SwitchVal(".guardcheck", jmps, makeDFAState(dfa, tail))));

    LoadVars::Defs ds;
    ds.push_back(LoadVars::Def(".guardcheck", ps[0].guard));
    result = addState(dfa, MStatePtr(new LoadVars(ds, guardS)));

    // a large guard gets a state of its own, with no references yet: it is
    // given one for each state that tests it and is still part of the match
    // when the DFA is finished (countStateUses), so that lifting can tell a
    // guard that several states test from one that a single state does
    if (hasMoreTermsThan(ps[0].guard, maxUnsharedTerms)) {
      dfa->guardStates[ps[0].guard.get()] = addState(dfa, MStatePtr(new FinishExpr(ps[0].guard)), false);
    }
  } else {
    result = addState(dfa, MStatePtr(new FinishExpr(ps[0].result)));
  }

  // next time we come through, just use the state implied by the table config
  dfa->tableCfgStates[ps] = result;

  // and that's it
  return result;
}

// Compiling a pattern-match table is worst-case exponential in general, and
// this construction pays for it in two currencies at once. Splitting a column
// hands every match-any row to every branch it did not name, so a table can
// come out of a split barely smaller than it went in -- and each such state
// holds a copy of its table, keyed by the whole table again in
// tableCfgStates. Where the rows leave nothing to share, the recursion is a
// straight chain, one state and one full table copy per row: 7,483 rows of
// wildcard cost 4,000 states and 75M table cells before the process ran out
// of memory at 2560MB (OSS-Fuzz 557561539, whose 90KB of input is ~7,500
// repetitions of one row shape).
//
// So both currencies are budgeted. The margins are measured, not guessed.
// Over 11,495 match tables compiled by the test suite the costliest holds
// 236,011 cells and none recurses deeper than 22, while the report above is
// past both by orders of magnitude -- a chain thousands of states deep and
// tens of millions of cells.
//
// The cell budget is set by what a cell costs rather than by that ratio
// alone. Measured on a match of N rows over three columns with wildcards
// scattered through them -- the shape that keeps tables from shrinking as
// they split -- the resident cost past a bare compiler's ~780MB runs 72MB at
// 46,609 cells, 316MB at 333,190, 657MB at 1,081,804 and 1,415MB at
// 2,515,309, converging on ~600 bytes a cell. A million cells is therefore
// about 600MB on that shape, which leaves the whole read inside half of the
// 2560MB the report was filed against.
//
// What is counted is every table this walk builds, not only the ones a new
// state keeps: the count is taken above the memoisation check, so a table
// that turns out to have been seen before is charged for too. That is
// deliberate. By the time the check can say so, dropUnusedColumns has already
// copied the whole table and the probe has hashed and compared it, so a
// repeat costs the same transient memory and very nearly the same time as a
// first sight -- and it is peak and time, not what survives, that took the
// process out. It does make the budget conservative wherever a table shares
// sub-tables, and measurably so: over the 13,391 matches the test suite
// compiles, 9.7% of counted cells are repeats, and in the largest single
// table (Matching/largeMatchTableCompileTime) it is 51%. Charged at that
// worst rate a legitimate table still reaches only 236,011 of the million.
//
// Depth is held much looser, and deliberately, because the tables that cost
// the most cells are not the ones that recurse deepest. A production match
// big enough to be worth compiling columnwise (buildColumnwiseMatches -- the
// only way a table of a few hundred rows compiles at all, the row-pivot path
// below does not finish on one) recurses about 0.78 states per row while
// holding almost no table at once: a 400-row, 13-column limit table measures
// 312 deep and 5,213 cells, and a 200-row one 171 deep and 2,613. Rows are
// in turn capped near 600 by the parser's nesting limit, so ~470 is about as
// deep as a table of many flat rows can legitimately go, and a bound that
// merely looked generous against the row-pivot suite maximum of 22 would sit
// right on top of real code. For such tables depth is a backstop against
// runaway recursion eating the C stack, not a second opinion on size: to
// reach a chain deep enough to trip it the cells above are long since spent,
// since a chain of D states starts from a table of D rows and sums ~D^2/2
// cells.
//
// None of that holds for a row that tests many things, and such a row can
// come from source text as well as from the C++ API (compileMatch takes
// PatternRows as given). One level of depth is one test on the way to a row's
// result: a literal compared, an array's length checked, a record, tuple or
// variant taken apart. So a nested pattern costs one state per level of
// nesting and only one cell for each, and rows of nested patterns reach depth
// cheaply: k columns each nested P deep make a chain about k*P states deep
// from about k^2*P/2 cells, which the cell budget allows up to ~22,000 states
// deep at the pattern nesting bound (maxPatternNestingDepth in pattern.C).
// For these the depth bound is the only one in the way, and it has to be set
// by what the stack holds.
//
// Measured on a release x86-64 build, one state of that chain (makeDFAState
// through makeColPivotDFAState and makeRecordState) takes ~760 bytes of
// stack: a 512KB stack overflowed at ~670 states and a 1MB one at ~1,360, so
// 8MB runs out near 11,000 and 4MB -- the headroom ClusterFuzz leaves -- near
// 5,500. The bound this replaced, 10,000, was past the first and twice the
// second. At that measured rate 1,000 states are ~760KB, which leaves room in
// a few MB for the pattern walks each state makes on top of it (bounded
// separately in pattern.C) and for frames several times larger in a sanitized
// build. It does not fit a 512KB stack, and is not meant to.
//
// The price is that matches which used to compile are now turned away, ones
// written as source text among them. Matching a tuple of N pairs against
// ((1, _), (1, _), ...) with a fall-through row takes one state to open the
// tuple, two for each pair (open it, compare the literal) and one for the
// row's result, 2N+2 in all: 499 pairs are 1,000 states and compile, 500 are
// 1,002 and do not (Matching/matchDFADepthBoundaryFromOneRow holds these
// numbers to the code). Under the old bound 700 pairs, 1,402 states, compiled
// and ran -- on an arm64 release build with an 8MB stack, which is all that
// observation covers. A tuple of 500 [1]s is turned away the same way. That
// is the shape of generated code more than of anything written by hand, and
// the answer for it is to split the match (the error says so): a rejection
// that names the limit, rather than a stack that may or may not hold.
//
// The cell budget above was first counted in one place: on entry to
// makeDFAState, for the table a state keeps, once dropUnusedColumns had
// stripped it. Four ways of spending memory by the square of the text went
// around that (ANT-2026-UXZL808Z, -CL3ZL28J, -QA9VKLSI, -E92ZJ5OR), all while
// source text is only being read:
//
//   * the tables a state builds for its successors were not counted until
//     the next state was entered, with the columns that hold only wildcards
//     already gone -- and a split builds the tables of all its branches
//     first, each widened by a wildcard per array element or record field.
//     One array pattern of 16,000 wildcards beside 8,000 rows was 128 million
//     cells (2GB) and was charged for 8,001;
//   * the values a state loads, one per element or field whether anything
//     tests it or not, were never counted. 250 states that each reach one
//     array pattern of 900 wildcards make 225,000 loads, which measured 580MB
//     for 12,000 cells charged;
//   * a row that matches anything and has a guard has no columns, so a table
//     of such rows cost nothing, however many of them there were and however
//     often it was copied (once per row, down a run of guards);
//   * record patterns are padded with wildcards for the fields they leave
//     out before there is any table to count: N rows naming N fields are N*N;
//   * source text was copied once per pattern or per state: a record field's
//     name into the name of every pattern under it, and again into the
//     projection of every state that loads the field, and a variant
//     constructor's name into every switch on it.
//
// So one count is kept for a whole compileMatch, from validation on
// (MatchCost, which the DFA carries as MDFA::tableCells), and these are
// charged to it:
//
//   * every row of every table the DFA construction builds: the table handed
//     in, the tables each state builds for its successors (in makeSplitState,
//     makeRecordState, makeCharArrayState, makeRegexState and the guard branch
//     of makeColPivotDFAState) and, as before, the stripped copy each state
//     keeps. A row is a cell for each column, and a row with no columns a
//     quarter of one (chargeTable). A table is charged before it is built
//     where its size is known beforehand; the rows of a split are charged one
//     at a time as each is added, so at most one row is ever ahead of its
//     charge;
//   * every load made for an array element, a record field or eight
//     characters of a packed string, as matchLoadCells cells (chargeLoads);
//   * every wildcard that pads a record pattern (normalizeRecPatterns in
//     pattern.C), as matchPaddingCells cells;
//   * every copy of a field's or constructor's name that a state or a padding
//     wildcard makes, as a cell for each 64 characters (chargeName);
//   * every variable that a state folded into a function takes as a
//     parameter, and that a call to one passes as an argument, as
//     matchPassedVarCells cells (chargePassedVars), when the finished DFA is
//     lifted to an expression;
//   * every term that a regex pattern written in the table expands to, as
//     matchRegexTermCells cells, before the regex is encoded
//     (columnRegexIndex);
//   * what a state that tests a regex column makes besides its successor
//     tables (makeRegexState): each row that a result of the column's
//     function selects, as a row with no columns; each result that selects
//     any, as matchRegexCaseCells cells for the switch case it becomes; each
//     captured value loaded for the rows a result selects, as any other load
//     (and its name, as any other name); and, where several results lead to
//     one table that is lowered to a primitive match, that table again for
//     each result past the first.
//
// And these are not, so the count is not of everything a match costs:
//
//   * the two values every state that tests a regex column loads (the
//     string as an array and the result of the column's function): the
//     state was charged for its table, of at least a cell;
//   * an array of chars in a column that it shares with regexes, which is
//     matched as a regex of two terms for each of its characters;
//   * what the column's function costs to make. That is the business of the
//     regex budgets in regex.C; what this count adds to them is that the
//     regexes of one match cannot expand to more than a million terms between
//     them (maxMatchTableCells / matchRegexTermCells), so that the NFA those
//     budgets measure is no larger than that when they first see it;
//   * the sub-matches of a table compiled columnwise (below);
//   * the rest of lifting the DFA to an expression. That is not charged
//     because it is held to writing each state once, and each row's guard
//     and result with it, so that it is linear in the states (which the
//     tables charged for them bound) and in the text of the rows. Four
//     places broke that rule and are closed: a guard was written into every
//     state that tests it (see maxUnsharedTerms: a guard of up to 64 terms
//     still is, which is at most that for each charged state); a switch that
//     several states lead to was merged into the 'if' of each
//     (compressToIfCheck); a primitive match wrote its first row's result
//     twice and shared results once per use, and made its native function
//     again for each state that led to it (liftPrimMatchExpr,
//     countStateUses); and the walk that finds a primitive match's rows
//     followed every path (findRowResults). What is still written once per
//     reference, by design, is a result that is a constant or a variable
//     (shouldInlineState), and the switch of a primitive match that several
//     states lead to, with those of its results that are no larger than
//     maxUnsharedTerms (each such state was charged for a table of the rows).
//
// Every table a state keeps was first built, at no fewer cells, by whoever
// handed it over, so tables are now charged twice over, and the budget is
// twice what it was so that the same tables fit: the kept tables -- all that
// used to be counted -- can come to no more than half of it, which is the old
// million. Nothing the old budget refused is accepted by this one, and the
// measurements above (which are of kept cells) stand as they are.
//
// The weights are what those things measured against the ~600 bytes a kept
// cell stands for, on arm64 release builds:
//
//   * a load, ~2.3KB of peak memory (the 580MB above, over 225,000 loads;
//     most of it is spent when the state is lifted to an expression and the
//     parser copies that), so 8 cells is on the generous side of even;
//   * a padding wildcard, ~0.9KB (965MB for the 999,000 that pad 1,000 rows
//     naming one field each: the pattern, its name, and the type variable and
//     record member it becomes when the rows are typed) and ~2 microseconds:
//     N rows naming N fields took 17ms at N=100, 166ms at 300, 497ms at 500
//     and 1.02s at 700, which is linear in the N*N wildcards. It is charged 8
//     cells, more than its memory asks, so that the padding stops at 250,000
//     wildcards (N=500, half a second) rather than at a second or more;
//   * a row with no columns, ~90 bytes for each time a run of guards copies
//     and keeps it (472MB for the 4.5 million that 300 guarded rows beside
//     100 literals make), so four of them to a cell is again generous.
//     The exception is a split, which holds a copy of such a row in every
//     branch at once before any branch is kept, and is charged a whole cell
//     for each (see chargeSplitRow). At those rates L literals beside A
//     guarded wildcard rows cost about L*A*(A+4)/4 cells, and no more than
//     L*(A+4)*(A+8)/4 (Matching/guardedWildcardRowsAreCharged pins 20 beside
//     30 at 6,142): 100 x 150, 500 x 64 and 5,000 x 20 are under 610,000,
//     620,000 and 840,000, and it is L*A*A past ~8 million that is refused
//     -- 1,000 guarded rows beside 8 literals, 300 beside 88, 100 beside 780;
//   * a variable passed to a folded state, ~200 bytes each time it is
//     written: a name in a parameter list or a variable in an argument list,
//     and the same again in the copy of the match that the parser makes. (625
//     rows over two columns that all fall through to a result naming 625
//     variables write 1.11 million of them; the report of that shape,
//     ANT-2026-MGOR67HS, measured 235MB for it over the same rows naming one
//     variable, which has not been measured again here.) It is charged a
//     whole cell, so that a match that spends its budget on these costs about
//     what one that spends it on tables does (~400MB) and not three times
//     that, and takes a second or two to read: the 625 rows take 0.7s (2.0s
//     before, when the environment was asked about each name at every fold),
//     and 830 rows, the most that fit, 1.4s (3.9s before).
//
//   * a term of a regex, by count rather than by measurement: the key a
//     regex is found by is 4 to 8 bytes a term, kept twice, and the NFA of
//     its column up to a state for each term, of ~200 bytes and the sets it
//     holds -- 150 to 500 bytes, so the two cells it is charged are generous.
//     They are chosen for what they stop: the regexes of one match at a
//     million terms, where the report that asked for the bound
//     (ANT-2026-GXWPF3KL) measured ~290MB at half a million terms and ~530MB
//     at a million for the costliest shape it found, columns of wide
//     character classes. (Not measured again here. Eleven rows of the
//     report's own shape, 991,188 terms, are read in 0.6s and then refused
//     for the epsilon closure of their NFA; a twelfth is refused here.)
//     A table of 1,000 rows of 65-character regexes is 262,000 cells;
//   * a switch case made for a result of a regex column's function, ~0.9KB
//     by the report of them (ANT-2026-GMV9SUBQ: 1,507MB for 1.64 million
//     cases, with the copy the parser makes; not measured again here), and
//     each is charged a quarter cell more for the row it selects and a cell
//     for each variable passed to the state it calls. It is charged eight
//     cells, as a load is, which is more than that memory asks: 300 rows of
//     the report's shape (307,200 cases) took 3.1s to read at four, and a
//     match is meant to be refused before it has taken that long. At eight a
//     match that spends its budget on these makes about 215,000 of them: 210
//     such rows are read in 1.2s, most of it making the column's function,
//     and 215 are refused;
//
// With loads at 8 and padding at 4 the shapes of the reports stopped at a few
// hundred MB wherever they were refused: generated at sizes from 4KB to 120KB
// of text, the worst peaked at 410MB before its refusal (3,000 literals
// beside 3,000 wildcard rows, which took 1,078MB to be refused before) and
// the costliest that still compiled at 467MB (190 states x 900 loads), where
// a bare `hi` is 64MB. Those have not been measured again since padding went
// to 8 and empty rows to a quarter (a whole cell in a split, which refuses
// that 3,000 x 3,000 table after 1.6 million of its 9 million rows; at a
// quarter throughout it would have been 8 million); by the rates above, a
// match of guarded rows that only just fits is ~360MB.
//
// Against what programs do (counted before regexes were charged, for which
// see below): booting `hi` compiles 655 matches, the costliest 143 cells. The
// test suite compiles 101,234, and all but two cost under
// 10,000. Those two are Matching/largeMatchTableCompileTime at ~445,000 (it
// kept 216,525 of the old million, so it stands where it did, at 22% of the
// budget) and Matching/matchDFADepthBoundaryFromOneRow, which is built to sit
// on the depth bound, at ~1,136,000 (57%; it kept 499,503).
//
// Variables passed to folded states are a small part of that. No match that
// booting `hi` compiles passes more than 3 (10 between all 655). Of 101,409
// matches the test suite compiled, all but ten pass fewer than 100:
// largeMatchTableCompileTime passes 93,784 (536,525 cells with its tables,
// 27% of the budget) and matchDFADepthBoundaryFromOneRow 4,460, and the rest
// are the tests of this charge. What the charge refuses that used to compile
// is a match whose shared states are many and whose rows name many different
// variables at once: the 830 rows above are the most of that shape (840 are
// refused), and one table of 60 rows and 12 columns of literals and wildcards
// scattered at random (1,254,614 cells for its tables, and 4,684 folded
// states; another of that shape will differ) cost about 28,000 cells for
// each variable that its last row's result named, so that it compiled with
// 21 and was refused with 22 (which took 1.7s to read before).
//
// What regexes are charged is smaller again. Booting `hi` compiles one match
// that tests them, now its costliest at 153 cells: 104 for the terms of its
// regexes, 16 for two cases. Of the 251 such matches the test suite compiles,
// the costliest for its terms is 77,112 cells (a regex written to be refused
// for the epsilon closure of its NFA), and all but one are charged under
// 2,600 for cases and selected rows together: largeMatchTableCompileTime,
// whose 200 regexes are charged 5,916 for their terms, 73,352 for 9,169 cases
// and 2,352 for the rows those select, and so stands at 618,145 cells, 31% of
// the budget.
//
// The budget belongs to one match, and a table compiled columnwise
// (buildColumnwiseMatches, which is off unless the host turns it on) is not
// one match: makeColRowsetCalcExpr compiles a match for each column and one
// to combine them, through liftDFAExpr, and each of those has a budget of its
// own, as it had before. So such a table can cost up to a budget for each of
// its (at most 256) columns, and if a column's patterns open into a table
// wide enough to be compiled columnwise in turn, a budget for each of those.
// They are kept apart because the guard chains such columns are made of are
// charged now: measured at a cell for each empty row, a 550-row, 13-column
// table of ints cost ~130,000 cells a column, 1.67 million in all.
const size_t maxMatchTableCells = 2000000;
const size_t matchLoadCells     = 8;
const size_t matchPassedVarCells = 1;
const size_t matchRegexTermCells = 2;
const size_t matchRegexCaseCells = 8;
static const size_t maxMatchDFADepth   = 1000;

void chargeMatchTableCells(size_t* charged, size_t cells, const LexicalAnnotation& la) {
  // compared against what is left of the budget, so the sum cannot wrap
  if (*charged > maxMatchTableCells || cells > maxMatchTableCells - *charged) {
    throw annotated_error(la, "match expression is too complex to compile (needs more than " + str::from(maxMatchTableCells) + " pattern table cells)");
  }
  *charged += cells;
}

// count a state's recursion into the match being compiled, and back out again
// however the state is left -- the budgets below are reported by throwing.
struct MatchDepth {
  MDFA* dfa;
  explicit MatchDepth(MDFA* dfa) : dfa(dfa) { ++this->dfa->stateDepth; }
  ~MatchDepth() { --this->dfa->stateDepth; }
  MatchDepth(const MatchDepth&) = delete;
  MatchDepth& operator=(const MatchDepth&) = delete;
};

// make a state out of the input pattern table (recursively constructing sub-states as necessary)
stateidx_t makeDFAState(MDFA* dfa, const PatternRows& xps) {
  MatchDepth depth(dfa);
  if (dfa->stateDepth > maxMatchDFADepth) {
    throw annotated_error(dfa->rootLA, "match expression is too complex to compile (nests more than " + str::from(maxMatchDFADepth) + " states deep; match fewer values at once, or split it into several smaller matches)");
  }

  // every row is indexed by the columns of the first from here on (starting with
  // dropUnusedColumns), so a table that is not rectangular must not get any further
  for (const auto& r : xps) {
    if (r.patterns.size() != xps[0].patterns.size()) {
      throw annotated_error(dfa->rootLA, "Internal error, pattern table rows have different numbers of columns");
    }
  }

  PatternRows ps;
  dropUnusedColumns(&ps, xps);

  if (!ps.empty()) {
    chargeTable(dfa, ps.size(), ps[0].patterns.size());
  }

  // if we can deconstruct strings here, do it before anything else
  // (it has a potential runtime performance impact and should only be done to reduce compilation time for large schemas)
  size_t strc = canMakeCharArrStateAtColumn(dfa, ps);
  if (strc < ps[0].patterns.size()) {
    return addState(dfa, makeCharArrayState(dfa, ps, strc));
  }

  // did we already produce this state?  if so, just add to its ref-count and return it
  auto tcfg = dfa->tableCfgStates.find(ps);
  if (tcfg != dfa->tableCfgStates.end()) {
    addRef(dfa, tcfg->second);
    return tcfg->second;
  }

  // for very large tables, we can avoid giant DFAs and long compile times by column-wise decomposition
  // otherwise, create a branch point with sub-tables based on a chosen column
  if (shouldDecomposeColumnwise(dfa, ps)) {
    return makeColAggrDFAState(dfa, ps);
  } else {
    return makeColPivotDFAState(dfa, ps);
  }
}

// deconstruct the pattern match table to produce the equivalent DFA
stateidx_t makeDFA(MDFA* dfa, const PatternRows& written, const LexicalAnnotation& la) {
  dfa->rootLA = la;

  // every regex column is matched by one function, over all of its regexes
  collectColumnRegexes(dfa, written);

  // and what its regexes capture is bound to variables of the match's own
  const PatternRows ps = bindRegexCaptures(written);

  // start by adding 0-ref states and placeholder parameters for each final expression
  std::vector<stateidx_t> finalStates;
  for (const auto& pr : ps) {
    stateidx_t fst = addState(dfa, MStatePtr(new FinishExpr(pr.result)), false);
    finalStates.push_back(fst);
    dfa->exprIdxs[pr.result.get()] = fst;
  }

  // the table handed in was built for this as much as the ones made from it
  if (!ps.empty()) {
    chargeTable(dfa, ps.size(), ps[0].patterns.size());
  }

  // recursively add states for each step of deconstruction of the match table
  stateidx_t rootS = makeDFAState(dfa, ps);

  // make sure that every provided final state is reachable
  if (dfa->c->requireMatchReachability()) {
    std::vector<size_t> unreachableRows;
    for (size_t r = 0; r < ps.size(); ++r) {
      size_t fs = finalStates[r];

      if (dfa->states[fs]->refs == 0) {
        unreachableRows.push_back(r);
      }
    }

    if (!unreachableRows.empty()) {
      std::ostringstream fss;
      fss << "Unreachable row" << (unreachableRows.size() > 1 ? "s" : "") << " in match expression:\n";
      for (size_t ur : unreachableRows) {
        fss << "  " << show(written[ur]) << std::endl;
      }
      if (dfa->c->ignoreUnreachableMatches()) {
        dfa->c->gatherUnreachableMatches({.la = la, .lines = fss.str()});
      } else {
        throw annotated_error(la, fss.str());
      }
    }
  }

  if (dfa->c->unreachableMatchRowsPtr) {
    dfa->c->unreachableMatchRowsPtr->reserve(ps.size());
    for (size_t r = 0; r < ps.size(); ++r) {
      size_t fs = finalStates[r];

      if (dfa->states[fs]->refs == 0) {
        dfa->c->unreachableMatchRowsPtr->emplace_back(r, written[r]);
      }
    }
  }

  // OK, this is a good DFA
  return rootS;
}

// translate a pattern match table to an equivalent low level matching expression
ExprPtr liftDFAExpr(MDFA* dfa, stateidx_t state);

struct liftDFAExprF : public switchMState<ExprPtr> {
  MDFA* dfa;
  liftDFAExprF(MDFA* dfa) : dfa(dfa) { }

  ExprPtr with(const LoadVars* x) const override {
    const LoadVars::Defs& ds = x->defs();
    ExprPtr b = liftDFAExpr(this->dfa, x->nextState());

    for (auto d = ds.rbegin(); d != ds.rend(); ++d) {
      b = let(d->first, guardExpr(d->second), b, dfa->rootLA);
    }

    return b;
  }

  // what a state loads is written into it, except for a guard that more than
  // one state tests: that is lifted once, through the state it was given, as
  // a function that each of them calls (see maxUnsharedTerms)
  ExprPtr guardExpr(const ExprPtr& e) const {
    auto gs = this->dfa->guardStates.find(e.get());
    if (gs != this->dfa->guardStates.end() && this->dfa->states[gs->second]->refs > 1) {
      return liftDFAExpr(this->dfa, gs->second);
    } else {
      return e;
    }
  }

  ExprPtr with(const SwitchVal* x) const override {
    ExprPtr def = x->defaultState() == nullState ? ExprPtr() : liftDFAExpr(this->dfa, x->defaultState());

    const SwitchVal::Jumps& jmps = x->jumps();
    Switch::Bindings bs;
    for (const auto& jmp : jmps) {
      bs.push_back(Switch::Binding(jmp.first, liftDFAExpr(this->dfa, jmp.second)));
    }

    return ExprPtr(new Switch(varName(this->dfa, x->switchVar()), bs, def, dfa->rootLA));
  }

  ExprPtr with(const SwitchVariant* x) const override {
    ExprPtr def = x->defaultState() == nullState ? ExprPtr() : liftDFAExpr(this->dfa, x->defaultState());

    const SwitchVariant::CtorJumps& jmps = x->jumps();
    Case::Bindings bs;
    for (const auto& jmp : jmps) {
      bs.push_back(Case::Binding(jmp.first, x->switchVar() + ".1", liftDFAExpr(this->dfa, jmp.second)));
    }

    return ExprPtr(new Case(varName(this->dfa, x->switchVar()), bs, def, dfa->rootLA));
  }

  ExprPtr with(const FinishExpr* x) const override {
    return x->expr();
  }
};

using ExprCheck = std::pair<ExprPtr, PrimitivePtr>;
using ExprChecks = std::vector<ExprCheck>;

ExprPtr checkExpr(const ExprChecks& cs, const LexicalAnnotation& la) {
  if (cs.empty()) {
    throw annotated_error(la, "Internal error, can't produce empty check expression");
  } else {
    ExprPtr v = fncall(var("===", la), list(cs[0].first, std::dynamic_pointer_cast<Expr>(cs[0].second)), la);

    for (size_t i = 1; i < cs.size(); ++i) {
      v = fncall(var("and", la), list(v, fncall(var("===", la), list(cs[i].first, std::dynamic_pointer_cast<Expr>(cs[i].second)), la)), la);
    }

    return v;
  }
}

struct IfCheck {
  IfCheck() : trueb(nullState), falseb(nullState) { }

  ExprChecks check;
  stateidx_t trueb;
  stateidx_t falseb;
};

bool compressToIfCheck(MDFA* dfa, const SwitchVal& sv, IfCheck* out) {
  if (sv.jumps().size() == 1) {
    if (out->falseb == nullState || out->falseb == sv.defaultState()) {
      out->check.push_back(ExprCheck(varName(dfa, sv.switchVar()), sv.jumps()[0].first));
      out->trueb  = sv.jumps()[0].second;
      out->falseb = sv.defaultState();

      // The next test is merged into this one only if this is all that leads
      // to it, which is the rule that shouldInlineState writes a state in
      // place by. A test that other states lead to as well is folded into a
      // function and called, and the states behind it are referenced once,
      // from it: merged here, they were written in place again in every 'if'
      // that the shared test was merged into, so the result of the row behind
      // it was written twice and a match nested in that result doubled at
      // each level (ANT-2026-N4H0D9ZW: 22 levels, 1.2KB of text, ran to
      // gigabytes while being read). The root of a primitive match is never
      // written in place either, so it is not merged.
      const MStatePtr& next = dfa->states[out->trueb];
      if (next->refs <= 1 && !next->isPrimMatchRoot) {
        if (const SwitchVal* nsv = is<SwitchVal>(next)) {
          compressToIfCheck(dfa, *nsv, out);
        }
      }
      return true;
    } else {
      return false;
    }
  } else {
    return false;
  }
}

ExprPtr liftDFAExprWithSwitchCompression(MDFA* dfa, stateidx_t state) {
  const MStatePtr& s = dfa->states[state];

  if (const SwitchVal* sv = is<SwitchVal>(s)) {
    IfCheck ifc;
    if (compressToIfCheck(dfa, *sv, &ifc)) {
      return fncall(var("if", dfa->rootLA), list(checkExpr(ifc.check, dfa->rootLA), liftDFAExpr(dfa, ifc.trueb), liftDFAExpr(dfa, ifc.falseb)), dfa->rootLA);
    }
  }

  return switchOf(s, liftDFAExprF(dfa));
}

// A state referenced once is written into the function that references it,
// up to a bound on how many states one function may accumulate, past which
// further states are folded into functions of their own. The bound keeps any
// one function small enough for LLVM to compile in reasonable time (its
// codegen has passes superlinear in function size). It is a bound per
// function, not on how many states a match may inline in total: folding every
// state past the first N into a function of its own -- which is what a total
// bound amounts to -- leaves a large match as thousands of two-instruction
// functions, and the JIT pays per function (symbol resolution, inlining them
// back) far more than it pays per instruction.
//
// The default is from the test suite's 70x12 table (Matching/
// largeMatchTableCompileTime, ~6,800 states) on a release build: a bound of
// 2,000 compiles it in 34s, 500 in 19s, 200 in 18.4s, 100 in 17s, 50 in
// 18.5s, and no bound at all in 51s. The curve is flat from 75 to 200, so a
// smaller table is not hurt by picking the low end of it.
//
// HOBBES_DFA_INLINE_THRESHOLD sets the bound; 0 removes it.
size_t dfaInlineThreshold() {
  static const size_t inlineThreshold = [] {
    const char* v = std::getenv("HOBBES_DFA_INLINE_THRESHOLD");
    if (v == nullptr) {
      return static_cast<size_t>(100);
    }
    const auto i = strtoul(v, nullptr, 10);
    return i == 0 ? std::numeric_limits<size_t>::max() : static_cast<size_t>(i);
  }();
  return inlineThreshold;
}

bool shouldInlineState(const MDFA* dfa, stateidx_t state) {
  const MStatePtr& s = dfa->states[state];

  if (dfa->states[state]->isPrimMatchRoot) {
    return false;
  } else if (s->refs <= 1 && dfa->inlinedStates < dfaInlineThreshold()) {
    return true;
  } else if (const FinishExpr* fe = is<FinishExpr>(s)) {
    return isConst(fe->expr()) || (is<Var>(fe->expr()) != nullptr);
  } else {
    return false;
  }
}

ExprPtr liftPrimMatchExpr(MDFA* dfa, stateidx_t state);

// how many places lead to a state when the DFA is lifted (see countStateUses)
static size_t usesOfState(const MDFA* dfa, stateidx_t state) {
  auto u = dfa->stateUses.find(state);
  return u == dfa->stateUses.end() ? 0 : u->second;
}

// A folded state takes every variable it uses as a parameter and a call to it
// passes them all -- which makes them variables that the caller uses, and so
// parameters of the caller where that is folded too. What folding writes out
// is therefore (folded states and the calls to them) x (variables in use
// across them), and neither factor is a pattern table cell: the names in a
// row's result are not, and a call to a state that exists already builds no
// table. A match of 2,500 rows over two columns whose last result names 2,500
// variables is 45KB of text and about 10,000 cells; it made 2,452 functions
// of 2,500 parameters each, and took 43 seconds and 4GB to read
// (ANT-2026-MGOR67HS).
//
// So each such variable is charged to the match, as matchPassedVarCells
// cells, where it is written out: as a parameter and as an argument of the
// first call when a state is folded, and as an argument again at each later
// call (the calls share one expression here, but what compileMatch returns
// is cloned by the parser, and they are separate copies from then on). See
// maxMatchTableCells for the weight.
void chargePassedVars(MDFA* dfa, size_t vars) {
  // (compared against what is left of the budget, so the product cannot wrap)
  if (dfa->tableCells > maxMatchTableCells || vars > (maxMatchTableCells - dfa->tableCells) / matchPassedVarCells) {
    throw annotated_error(dfa->rootLA, "match expression is too complex to compile (needs more than " + str::from(maxMatchTableCells) + " pattern table cells, counting the variables that its shared states pass to each other; use fewer different variables in the results and guards of its rows, or split it into several smaller matches)");
  }
  dfa->tableCells += vars * matchPassedVarCells;
}

// whether a primitive match is nothing but one row's result, and that result
// is large and led to from several states (see liftDFAExpr)
static bool isLargeSharedOneRowPrimMatch(const MDFA* dfa, stateidx_t state) {
  if (usesOfState(dfa, state) <= 1) {
    return false;
  }
  const FinishExpr* fe = is<FinishExpr>(dfa->states[state]);
  return fe != nullptr && hasMoreTermsThan(fe->expr(), maxUnsharedTerms);
}

// refuse a state that has been lifted to an expression nested more deeply
// than an expression may be (measured without recursion: see nestingDepth)
static void checkStateNestingDepth(const MDFA* dfa, const ExprPtr& def) {
  const size_t d = nestingDepth(def);
  if (d > maxExprNestingDepth) {
    throw annotated_error(dfa->rootLA, "match expression is too complex to compile (one of its states nests " + str::from(d) + " levels deep, past the limit of " + str::from(maxExprNestingDepth) + "; match fewer values at once, or split it into several smaller matches)");
  }
}

ExprPtr liftDFAExpr(MDFA* dfa, stateidx_t state) {
  if (shouldInlineState(dfa, state)) {
    ++dfa->inlinedStates;
    return liftDFAExprWithSwitchCompression(dfa, state);
  } else {
    FoldedStateCalls::const_iterator fsc = dfa->foldedStateCalls.find(state);
    const bool isPrimMatch = dfa->states[state]->isPrimMatchRoot;

    if (fsc != dfa->foldedStateCalls.end()) {
      // one more call to this state, and one more copy of its arguments
      if (const App* call = is<App>(fsc->second)) {
        chargePassedVars(dfa, call->args().size());
      }
      return fsc->second;
    } else if (isPrimMatch && !isLargeSharedOneRowPrimMatch(dfa, state)) {
      // A primitive match is written where it is led to from, as it always
      // was, and never as a function of its own: its switch holds the results
      // of its rows, and a result that is moved into a function can no longer
      // use a local variable named like a global (see maxUnsharedTerms). When
      // several states lead to it the switch is written for each of them, but
      // the native function behind it is made once and the large results in
      // it are shared (liftPrimMatchExpr), so what is repeated is a case for
      // each row with a result of at most maxUnsharedTerms terms -- and each
      // state that leads here was charged for a table holding those rows.
      //
      // The exception is a primitive match that is only one row's result (a
      // table of unit patterns comes down to its first row), which has no
      // state but itself to share that result through: where the result is
      // large and several states lead to it, the whole of it is folded.
      return liftPrimMatchExpr(dfa, state);
    } else {
      // a folded state starts a function of its own, with its own room to inline into
      size_t   outerInlined = dfa->inlinedStates;
      dfa->inlinedStates = 0;
      ExprPtr  def   = isPrimMatch ? liftPrimMatchExpr(dfa, state) : liftDFAExprWithSwitchCompression(dfa, state);
      dfa->inlinedStates = outerInlined;

      // What a state lifts to can nest far more deeply than anything the
      // match was given: a state that loads values lifts to a 'let' for each
      // of them, around what the next state lifts to, so a run of states that
      // each load up to the 1,000 values chargeLoads allows makes a chain of
      // lets as long as all of them together. 60 array patterns of 999
      // wildcards inside one array pattern are 120KB of text and a quarter of
      // the cell budget, and one state of that match is 28,055 levels.
      // freeVars below recurs through every level, here in the grammar
      // action, before compileMatch or the parser can apply the nesting bound
      // to the finished match (ANT-2026-A7QTTM1X, which reports the stack of
      // an optimized build running out from about 20,000 levels). So the
      // bound is applied to the state before it is walked. Nothing is refused
      // by this that was not refused already: the state is a part of the
      // match that compileMatch measures when it is finished.
      checkStateNestingDepth(dfa, def);

      // the state function takes the variables it uses as arguments, except
      // those it can reach anyway: globals, and the state functions lifted
      // before it. Asking the environment about each free variable is much
      // cheaper than enumerating every global for every fold (boot alone
      // folds over six hundred states against thousands of globals). For a
      // name that is not bound it is still a search of every type class,
      // though, and what a state passes on to the states it calls are
      // parameters of those already, so a name found to be a parameter is
      // remembered for the rest of the match and the environment is asked
      // about it once rather than once per fold
      str::seq fvns;
      for (const auto& fvn : freeVars(def)) {
        if (dfa->stateFnParams.count(fvn) != 0) {
          fvns.push_back(fvn);
        } else if (dfa->liftedStateFns.count(fvn) == 0 && !dfa->c->typeEnv()->hasBinding(fvn)) {
          dfa->stateFnParams.insert(fvn);
          fvns.push_back(fvn);
        }
      }

      // (its parameters, and the arguments of the call made below)
      chargePassedVars(dfa, fvns.size());
      chargePassedVars(dfa, fvns.size());

      std::string stateFn = ".patfs." + str::from(state);
      ExprPtr callexp = fncall(varName(dfa, stateFn), vars(fvns, dfa->rootLA), dfa->rootLA);

      dfa->foldedStates.push_back(FoldedState(stateFn, ExprPtr(new Fn(fvns, def, dfa->rootLA))));
      dfa->foldedStateCalls[state] = callexp;
      dfa->liftedStateFns.insert(stateFn);

      return callexp;
    }
  }
}

// count the places that lead to each state when a DFA is lifted
//
// A state that several others lead to is folded into a function that they
// share, and its reference count is what says that they do. That count
// cannot say it for a primitive match or for the rows that one selects: the
// states inside a primitive match become one native function and are not
// lifted, and its results are written out by the switch on the row that the
// function returns -- once, however many of those inner states refer to a
// row, and once more for every other primitive match that can select the same
// row (which takes no reference at all if the two share an inner state).
//
// So uses are counted here as they will be lifted: a use of a state for each
// state that leads to it, without looking inside a primitive match, and a use
// of a row's result for each primitive match that can select the row. A
// result that a primitive match selects is given a reference for it as well,
// if it is large enough to be shared (maxUnsharedTerms), so that liftDFAExpr
// folds one with several uses rather than writing it in place
// (shouldInlineState goes by references). A small one is left as it was.
struct countStateUsesF : public switchMState<UnitV> {
  MDFA* dfa;
  std::set<stateidx_t>* seen;

  countStateUsesF(MDFA* dfa, std::set<stateidx_t>* seen) : dfa(dfa), seen(seen) { }

  void use(stateidx_t s) const {
    ++this->dfa->stateUses[s];

    if (this->seen->insert(s).second) {
      const MStatePtr& ms = this->dfa->states[s];

      if (ms->isPrimMatchRoot) {
        for (const auto& r : findRowResults(this->dfa, s)) {
          // (a table that comes down to one row can have that row's result
          //  as its root: it does not use itself)
          if (r.first != s) {
            ++this->dfa->stateUses[r.first];
            if (hasMoreTermsThan(r.second, maxUnsharedTerms)) {
              addRef(this->dfa, r.first);
            }
          }
        }
      } else {
        switchOf(ms, *this);
      }
    }
  }

  UnitV with(const SwitchVal* x) const override {
    if (x->defaultState() != nullState) {
      use(x->defaultState());
    }
    for (const auto& jmp : x->jumps()) {
      use(jmp.second);
    }
    return unitv;
  }

  UnitV with(const FinishExpr*) const override {
    return unitv;
  }

  UnitV with(const LoadVars* x) const override {
    // (this state is walked once however many lead to it, and is written
    //  once: it is one test of each guard it loads)
    for (const auto& d : x->defs()) {
      auto gs = this->dfa->guardStates.find(d.second.get());
      if (gs != this->dfa->guardStates.end()) {
        addRef(this->dfa, gs->second);
      }
    }
    use(x->nextState());
    return unitv;
  }

  UnitV with(const SwitchVariant* x) const override {
    if (x->defaultState() != nullState) {
      use(x->defaultState());
    }
    for (const auto& jmp : x->jumps()) {
      use(jmp.second);
    }
    return unitv;
  }
};

void countStateUses(MDFA* dfa, stateidx_t state) {
  std::set<stateidx_t> seen;
  countStateUsesF(dfa, &seen).use(state);
}

ExprPtr liftDFAExpr(cc* c, const PatternRows& ps, const LexicalAnnotation& rootLA) {
  MatchCost cost;
  return liftDFAExpr(c, ps, rootLA, &cost);
}

ExprPtr liftDFAExpr(cc* c, const PatternRows& ps, const LexicalAnnotation& rootLA, MatchCost* cost) {
  MDFA pdfa;
  pdfa.c          = c;
  pdfa.inPrimSel  = false;
  pdfa.tableCells = cost->tableCells;

  // the DFA goes on from what the match has been charged already, and what
  // it is charged goes back however this is left
  struct ReportCost {
    const MDFA* dfa;
    MatchCost*  cost;
    ~ReportCost() { this->cost->tableCells = this->dfa->tableCells; }
  } reportCost{&pdfa, cost};

  stateidx_t initState = makeDFA(&pdfa, ps, rootLA);
  countStateUses(&pdfa, initState);
  ExprPtr    me        = liftDFAExpr(&pdfa, initState);

  if (pdfa.foldedStates.empty()) {
    return me;
  } else {
    LetRec::Bindings bs;
    for (const auto& fs : pdfa.foldedStates) {
      bs.push_back(LetRec::Binding(fs.first, fs.second));
    }
    return ExprPtr(new LetRec(bs, me, rootLA));
  }
}

// determine the row/expr set reachable from a DFA state
//
// States are shared (a table that comes up twice is one state: see
// tableCfgStates), so the states are a DAG and there can be many more paths
// through them than there are states: p pairs of columns that are each tested
// for the same three values leave one state per pair and 4^p paths to the
// last. Each state is therefore walked once, as the other walks over a
// primitive match are (blockForState, mapStatesFrom, copyStateDef). Walking
// each path instead took 14 seconds for 12 such pairs in a table of 500 rows,
// and ten days by extrapolation for 20 (ANT-2026-FFPP883W).
struct reachableRowExprsF : public switchMState<UnitV> {
  const MDFA* dfa;
  RowResults* results;
  std::set<stateidx_t>* seen;
  size_t* visits;

  reachableRowExprsF(const MDFA* dfa, RowResults* results, std::set<stateidx_t>* seen, size_t* visits) : dfa(dfa), results(results), seen(seen), visits(visits) { }

  void visit(stateidx_t s) const {
    if (this->seen->insert(s).second) {
      ++*this->visits;
      switchOf(this->dfa->states[s], *this);
    }
  }

  UnitV with(const SwitchVal* x) const override {
    if (x->defaultState() != nullState) {
      visit(x->defaultState());
    }
    for (const auto& jmp : x->jumps()) {
      visit(jmp.second);
    }
    return unitv;
  }

  UnitV with(const FinishExpr* x) const override {
    auto ei = this->dfa->exprIdxs.find(x->expr().get());
    if (ei == this->dfa->exprIdxs.end()) {
      throw std::runtime_error("Internal error, match DFA returns non-indexed expression");
    } else {
      (*this->results)[ei->second] = x->expr();
    }
    return unitv;
  }
  
  UnitV with(const LoadVars* x) const override {
    visit(x->nextState());
    return unitv;
  }

  UnitV with(const SwitchVariant* x) const override {
    if (x->defaultState() != nullState) {
      visit(x->defaultState());
    }
    for (const auto& jmp : x->jumps()) {
      visit(jmp.second);
    }
    return unitv;
  }
};

RowResults findRowResults(MDFA* dfa, stateidx_t s, size_t* visits) {
  RowResults result;
  std::set<stateidx_t> seen;
  size_t visited = 0;
  reachableRowExprsF(dfa, &result, &seen, &visited).visit(s);
  if (visits != nullptr) {
    *visits = visited;
  }
  return result;
}

long asLongRep(long*  x) { return *x; }
long asLongRep(double x) { return asLongRep(reinterpret_cast<long*>(&x)); }

// derive a primitive search function from a DFA (or sub-DFA) that contains _only_ primitive tests
//
// The function used to be written as LLVM code where the match was read: in
// the grammar action, straight into the module that the next compilation
// hands to the JIT whoever asks for it. Most text that is read is compiled
// at once, but it need not be, and it need not even parse -- the action has
// run by the time a syntax error is found further on. So a match that was
// read and refused left its function behind for the next, unrelated
// compilation to optimize and emit (601 rows over two columns, 7.6KB of
// text, are 90,300 switch cases and stalled it for half a minute), and a
// table that turned out not to be a primitive one after all left a function
// that was half written, which crashed LLVM in that next compilation
// (ANT-2026-W2M2LJ62). The function also belonged to whichever module was
// current when the match was read, and a match compiled after something else
// called it through a pointer into a module that had been handed over.
//
// So reading a match only derives what the function is generated from (a
// PrimMatchTable: the tests and the rows they lead to, with nothing of the
// DFA or of LLVM's module in it), and every way that a table can fail to be a
// primitive one is still found then, as it was, by the walk that derives it.
// The code is generated where a call to the function is compiled
// (primdfafunc::apply), into the module being compiled, once for each module
// that calls it.
struct PrimMatchTable {
  using Jump = std::pair<llvm::ConstantInt*, size_t>;

  struct Node {
    // either a row that the match has come to ...
    bool   finish = false;
    int    row    = 0;

    // ... or a test of one argument: where to go on for each value tested
    // for, and for any other value
    size_t            arg        = 0;     // (its position among the function's PrimFArgs)
    bool              asLongBits = false; // (a double is told apart by its bits)
    std::vector<Jump> jumps;
    size_t            def        = 0;
  };

  // (constants belong to the LLVM context, which outlives every module)
  std::vector<Node> nodes;
  size_t            root = 0;
};

using PrimArgPos     = std::unordered_map<std::string, size_t>;
using PrimStateNodes = std::unordered_map<stateidx_t, size_t>;

// add the node for a state (and for every state it leads to) to a table, or
// throw if the state is not one that a primitive match can have
size_t makePrimMatchNode(const MDFA* dfa, stateidx_t s, const PrimArgPos& argpos, PrimStateNodes* done, PrimMatchTable* table) {
  auto d = done->find(s);
  if (d != done->end()) {
    return d->second;
  }
  const MStatePtr& ms = dfa->states[s];

  PrimMatchTable::Node node;
  if (const FinishExpr* fe = is<FinishExpr>(ms)) {
    auto ei = dfa->exprIdxs.find(fe->expr().get());
    if (ei == dfa->exprIdxs.end()) {
      throw std::runtime_error("Internal error, primitive match DFA returns non-indexed expression");
    }
    node.finish = true;
    node.row    = static_cast<int>(ei->second);
  } else if (const SwitchVal* x = is<SwitchVal>(ms)) {
    if (x->defaultState() == nullState) {
      if (x->jumps().empty()) {
        throw std::runtime_error("Internal error, empty switch statement in primitive match compilation");
      } else {
        throw std::runtime_error("Internal error, switches without default states not supported for primitive match compilation (on switch for " + x->switchVar() + " :: " + show(x->jumps()[0].first->primType()) + " with " + str::from(x->jumps().size()) + " cases)");
      }
    }

    auto a = argpos.find(x->switchVar());
    if (a == argpos.end()) {
      throw std::runtime_error("Internal error, reference to undefined variable in primitive match: " + x->switchVar());
    }
    node.arg = a->second;
    node.def = makePrimMatchNode(dfa, x->defaultState(), argpos, done, table);
    node.jumps.reserve(x->jumps().size());

    if (!x->jumps().empty() && (is<Double>(x->jumps().begin()->first) != nullptr)) {
      node.asLongBits = true;
      for (const auto& jmp : x->jumps()) {
        if (const Double* dv = is<Double>(jmp.first)) {
          node.jumps.push_back(PrimMatchTable::Jump(civalue(asLongRep(dv->value())), makePrimMatchNode(dfa, jmp.second, argpos, done, table)));
        }
      }
    } else {
      for (const auto& jmp : x->jumps()) {
        // (this is what refuses a test of a value that is not integral)
        llvm::ConstantInt* v = toLLVMConstantInt(jmp.first);
        node.jumps.push_back(PrimMatchTable::Jump(v, makePrimMatchNode(dfa, jmp.second, argpos, done, table)));
      }
    }
  } else if (is<LoadVars>(ms) != nullptr) {
    throw std::runtime_error("Internal error, not a primitive match table (load vars)");
  } else {
    throw std::runtime_error("Internal error, not a primitive match table (switch variant)");
  }

  const size_t n = table->nodes.size();
  table->nodes.push_back(std::move(node));
  (*done)[s] = n;
  return n;
}

// write the search function of a primitive match into a module that is being
// compiled. It is local to that module (as the functions made for folded
// states are), because a match that is called out of a later module gets a
// function of its own there.
llvm::Function* makePrimMatchDFAFunc(jitcc* c, llvm::Module* m, const std::string& fname, const PrimMatchTable& table, const PrimFArgs& args) {
  Types atys;
  for (const auto& arg : args) {
    if (!isUnit(arg.second)) {
      atys.push_back(toLLVM(arg.second, true));
    }
  }

  return withContext([&](llvm::LLVMContext& ctx) {
    // this is written in the middle of writing the function that calls it,
    // which goes on from where it was
    llvm::BasicBlock* ibb = c->builder()->GetInsertBlock();
    const auto goOn = [c, ibb]() {
      if (ibb != nullptr) {
        c->builder()->SetInsertPoint(ibb);
      } else {
        c->builder()->ClearInsertionPoint();
      }
    };

    llvm::Function* result = llvm::Function::Create(llvm::FunctionType::get(intType(), atys, false), llvm::Function::InternalLinkage, fname, m);

    try {
      Values fargs;
      llvm::Function::arg_iterator a = result->arg_begin();
      for (const auto& arg : args) {
        if (isUnit(arg.second)) {
          fargs.push_back(cvalue(true));
        } else {
          a->setName(arg.first);
          fargs.push_back(&*a);
          ++a;
        }
      }

      // a block for each node, starting in the root's (the nodes can be very
      // many, and lead to each other every which way: no recursion here)
      std::vector<llvm::BasicBlock*> blocks(table.nodes.size(), nullptr);
      blocks[table.root] = llvm::BasicBlock::Create(ctx, "entry", result);
      for (size_t n = 0; n < table.nodes.size(); ++n) {
        if (n != table.root) {
          blocks[n] = llvm::BasicBlock::Create(ctx, ".pmst" + str::from(n), result);
        }
      }

      for (size_t n = 0; n < table.nodes.size(); ++n) {
        const PrimMatchTable::Node& node = table.nodes[n];
        c->builder()->SetInsertPoint(blocks[n]);

        if (node.finish) {
          c->builder()->CreateRet(cvalue(node.row));
        } else {
          llvm::Value*      v = node.asLongBits ? c->builder()->CreateBitCast(fargs[node.arg], longType()) : fargs[node.arg];
          llvm::SwitchInst* s = c->builder()->CreateSwitch(v, blocks[node.def], static_cast<unsigned>(node.jumps.size()));
          for (const auto& jmp : node.jumps) {
            s->addCase(jmp.first, blocks[jmp.second]);
          }
        }
      }
    } catch (...) {
      // a half-written function cannot stay in a module that is going to be
      // compiled (nothing refers to it yet)
      goOn();
      result->eraseFromParent();
      throw;
    }

    goOn();
    return result;
  });
}

class primdfafunc : public op {
public:
  primdfafunc(const std::string& fname, const PrimMatchTable& table, const PrimFArgs& args) : fname(fname), table(table), args(args) {
    MonoTypes atys;
    if (args.empty()) {
      atys.push_back(MonoTypePtr(Prim::make("unit")));
    } else {
      for (const auto& arg : args) {
        atys.push_back(arg.second);
      }
    }
    this->ftype = polytype(functy(atys, primty("int")));
  }

  // the search function is made here, where a call to it is compiled, if the
  // module being compiled does not have it yet (see PrimMatchTable)
  llvm::Value* apply(jitcc* c, const MonoTypes&, const MonoTypePtr&, const Exprs& es) override {
    return withContext([&](auto&) {
      Values vargs = compileArgs(c, es);

      // (the module that the call is written into)
      llvm::BasicBlock* ibb = c->builder()->GetInsertBlock();
      llvm::Module*     m   = (ibb != nullptr && ibb->getParent() != nullptr) ? ibb->getParent()->getParent() : c->module();

      llvm::Function* vfn = m->getFunction(this->fname);
      if (vfn == nullptr) {
        vfn = makePrimMatchDFAFunc(c, m, this->fname, this->table, this->args);
      }
      return fncall(c->builder(), vfn, vfn->getFunctionType(), vargs);
    });
  }

  PolyTypePtr type(typedb&) const override {
    return this->ftype;
  }
private:
  std::string    fname;
  PrimMatchTable table;
  PrimFArgs      args;
  PolyTypePtr    ftype;
};

void makeCompiledPrimMatchFunction(const std::string& fname, MDFA* dfa, stateidx_t state) {
  const MStatePtr& mstate = dfa->states[state];

  PrimArgPos argpos;
  for (size_t i = 0; i < mstate->primFArgs.size(); ++i) {
    argpos[mstate->primFArgs[i].first] = i;
  }

  // nothing is put in the module here, and nothing is bound if the table
  // turns out not to be a primitive one
  PrimMatchTable table;
  PrimStateNodes done;
  table.root = makePrimMatchNode(dfa, state, argpos, &done, &table);

  dfa->c->bindLLFunc(fname, new primdfafunc(fname, table, mstate->primFArgs));
}

// derive a primitive match DFA to run in an interpreted mode, to minimize compilation overhead
using IDFATransition = variant<int, long>;
using IDFATransitions = array<std::pair<long, IDFATransition>>;

struct IDFAState {
  long             reads;
  IDFATransitions* transitions;
  IDFATransition   def;
};

MonoTypePtr dfaStateType() {
  Variant::Members tcns;
  tcns.push_back(Variant::Member("done", MonoTypePtr(Prim::make("int")),  0));
  tcns.push_back(Variant::Member("step", MonoTypePtr(Prim::make("long")), 1));
  MonoTypePtr tty(Variant::make(tcns));

  Record::Members dtfns;
  dtfns.push_back(Record::Member(".f0", MonoTypePtr(Prim::make("long"))));
  dtfns.push_back(Record::Member(".f1", tty));
  MonoTypePtr dtty(Record::make(dtfns));

  Record::Members dfafns;
  dfafns.push_back(Record::Member("reads",       MonoTypePtr(Prim::make("long"))));
  dfafns.push_back(Record::Member("transitions", arrayty(dtty)));
  dfafns.push_back(Record::Member("def",         tty));
  return arrayty(MonoTypePtr(Record::make(dfafns)));
}

using ArgPos = std::unordered_map<std::string, size_t>;
using GlobalToLocalState = std::unordered_map<size_t, size_t>;

void mapStatesFrom(MDFA* dfa, stateidx_t state, GlobalToLocalState* localstate) {
  if (localstate->find(state) == localstate->end()) {
    if (state > dfa->states.size()) {
      throw std::runtime_error("Internal error, invalid state produced for primitive DFA interpretation");
    } else if (const SwitchVal* sv = is<SwitchVal>(dfa->states[state])) {
      size_t lc = localstate->size();
      (*localstate)[state] = lc;
      for (const auto& jmp : sv->jumps()) {
        mapStatesFrom(dfa, jmp.second, localstate);
      }

      if (sv->defaultState() == nullState) {
        throw std::runtime_error("Internal error, primitive DFAs without default states not supported for interpretation");
      }
      mapStatesFrom(dfa, sv->defaultState(), localstate);
    } else if (is<FinishExpr>(dfa->states[state]) == nullptr) {
      throw std::runtime_error("Internal error, invalid primitive DFA for interpretation");
    }
  }
}

size_t localState(const GlobalToLocalState& localstate, stateidx_t state) {
  auto ls = localstate.find(state);
  if (ls == localstate.end()) {
    throw std::runtime_error("Internal error, incorrectly determined local state index");
  } else {
    return ls->second;
  }
}

size_t reads(const ArgPos& argpos, const std::string& a) {
  auto ai = argpos.find(a);
  if (ai == argpos.end()) {
    throw std::runtime_error("Internal error, undefined argument: " + a);
  } else {
    return ai->second;
  }
}

IDFATransitions* transitions(const ArgPos&, MDFA*, const SwitchVal::Jumps&, const GlobalToLocalState&, std::set<stateidx_t>*, array<IDFAState>*);
IDFATransition transitionDef(const ArgPos&, MDFA*, stateidx_t, const GlobalToLocalState&, std::set<stateidx_t>*, array<IDFAState>*);

void copyStateDef(const ArgPos& argpos, MDFA* dfa, stateidx_t state, const GlobalToLocalState& localstate, std::set<stateidx_t>* dones, array<IDFAState>* dfaStates) {
  // don't copy the same state twice
  if (dones->find(state) != dones->end()) {
    return;
  }
  dones->insert(state);

  // expect a primitive switch state at a predetermined output index
  const SwitchVal* sv     = is<SwitchVal>(dfa->states[state]);
  size_t           statei = localState(localstate, state);

  if (sv == nullptr) {
    throw std::runtime_error("Internal error, expected primitive switch for interpreted DFA");
  }

  // encode this particular state structure
  IDFAState& staterec = dfaStates->data[statei];

  staterec.reads       = reads(argpos, sv->switchVar());
  staterec.transitions = transitions(argpos, dfa, sv->jumps(), localstate, dones, dfaStates);
  staterec.def         = transitionDef(argpos, dfa, sv->defaultState(), localstate, dones, dfaStates);
}

IDFATransitions* transitions(const ArgPos& argpos, MDFA* dfa, const SwitchVal::Jumps& jmps, const GlobalToLocalState& localstate, std::set<stateidx_t>* dones, array<IDFAState>* dfaStates) {
  using SortedSVJumps = std::map<long, IDFATransition>;

  SortedSVJumps ssvj;
  for (const auto& jmp : jmps) {
    if (const Long* lv = is<Long>(jmp.first)) {
      ssvj[lv->value()] = transitionDef(argpos, dfa, jmp.second, localstate, dones, dfaStates);
    } else {
      throw std::runtime_error("Internal error, expected long value in DFA transition data");
    }
  }

  size_t msz = offsetof(IDFATransitions, data) + (ssvj.size() * sizeof(std::pair<long, IDFATransition>));
  auto* result = reinterpret_cast<IDFATransitions*>(malloc(msz));
  memset(reinterpret_cast<void*>(result), 0, msz);
  result->size = ssvj.size();
  size_t i = 0;
  for (const auto& svj : ssvj) {
    new (&result->data[i]) std::pair<long, IDFATransition>();
    result->data[i].first  = svj.first;
    result->data[i].second = svj.second;
    ++i;
  }
  return result;
}

IDFATransition transitionDef(const ArgPos& argpos, MDFA* dfa, stateidx_t s, const GlobalToLocalState& localstate, std::set<stateidx_t>* dones, array<IDFAState>* dfaStates) {
  if (const FinishExpr* fe = is<FinishExpr>(dfa->states[s])) {
    auto ei = dfa->exprIdxs.find(fe->expr().get());
    if (ei == dfa->exprIdxs.end()) {
      throw std::runtime_error("Internal error, unexpected result expression");
    }
    return IDFATransition(static_cast<int>(ei->second));
  } else {
    long nextState = localState(localstate, s);
    copyStateDef(argpos, dfa, s, localstate, dones, dfaStates);
    return IDFATransition(static_cast<long>(nextState));
  }
}

void makeInterpretedPrimMatchFunction(const std::string& fname, MDFA* dfa, stateidx_t state) {
  const MStatePtr& mstate = dfa->states[state];

  // figure out what our arguments are
  str::seq vnames;
  Exprs    vargs;
  ArgPos   argpos;
  for (const auto& arg : mstate->primFArgs) {
    argpos[arg.first] = vargs.size();
    vnames.push_back(arg.first);
    vargs.push_back(varName(dfa, arg.first));
  }

  // map global states to local positions
  GlobalToLocalState localstate;
  mapStatesFrom(dfa, state, &localstate);

  // construct the DFA description in a consumable format
  size_t msz = offsetof(array<IDFAState>, data) + (localstate.size() * sizeof(IDFAState));
  auto* dfaStates = reinterpret_cast<array<IDFAState>*>(malloc(msz));
  memset(reinterpret_cast<void*>(dfaStates), 0, msz);
  dfaStates->size = localstate.size();

  std::set<stateidx_t> dones;
  copyStateDef(argpos, dfa, state, localstate, &dones, dfaStates);

  // bind this DFA def to the global data set for this evaluator
  std::string dfavar = fname + "_data";
  dfa->c->bind(polytype(dfaStateType()), dfavar, dfaStates);

  // then we can interpret this DFA by filling in a fresh argument vector and then running our generic DFA evaluation function over the definition
  ExprPtr runDFADef =
    ExprPtr(
      new Fn(
        vnames,
        fncall(varName(dfa, "runLongDFA"), list(var(dfavar, dfa->rootLA), ExprPtr(new Long(0, dfa->rootLA)), ExprPtr(new MkArray(vargs, dfa->rootLA))), dfa->rootLA),
        dfa->rootLA
      )
    );

  dfa->foldedStates.push_back(FoldedState(fname, runDFADef));
}

bool canMakeInterpretedPrimMatchFunction(MDFA* dfa, stateidx_t state) {
  const MStatePtr& mstate = dfa->states[state];
  for (const auto& arg : mstate->primFArgs) {
    if (const Prim* pty = is<Prim>(arg.second)) {
      if (pty->name() != "long") {
        return false;
      }
    } else {
      return false;
    }
  }
  return true;
}

// given that we want to compile a primitive DFA, decide how best to do it
ExprPtr liftPrimMatchExpr(MDFA* dfa, stateidx_t state) {
  static size_t    c      = 0;
  const MStatePtr& mstate = dfa->states[state];

  // the function from the matched values to a row is made once, however many
  // states lead here (it used to be made again for each of them)
  std::string fname;
  auto pmf = dfa->primMatchFns.find(state);
  if (pmf != dfa->primMatchFns.end()) {
    fname = pmf->second;
  } else {
    fname = ".pm.gen." + str::from(c++);
    if (dfa->c->buildInterpretedMatches() && canMakeInterpretedPrimMatchFunction(dfa, state)) {
      makeInterpretedPrimMatchFunction(fname, dfa, state);
    } else {
      makeCompiledPrimMatchFunction(fname, dfa, state);
    }
    dfa->primMatchFns[state] = fname;
  }

  Exprs findEndStateArgs;
  for (const auto& arg : mstate->primFArgs) {
    findEndStateArgs.push_back(varName(dfa, arg.first));
  }

  // defer to the primitive match, switch on the determined row
  //
  // Each row's result is to be written once, here as everywhere else, because
  // the parser clones what a match compiles to and a match nested in a result
  // that is written twice is two matches from then on, each with its own
  // copies inside (ANT-2026-O8SL7OHM). So a result that only this primitive
  // match leads to is written into the switch, and one that other states or
  // other primitive matches lead to as well -- or any result, when several
  // states lead to this primitive match and its switch is written for each
  // -- is lifted the way a state with several references is: into a function
  // that all of them call. Unless it is small (maxUnsharedTerms), which is
  // written into each switch as it always was: a table of 500 rows behind 40
  // guarded ones is led to from 81 states and written 81 times, as before,
  // but a table nested in one of its rows is written once and not 81 times,
  // so three of them nested are not 81^3.
  const bool writtenAgain = usesOfState(dfa, state) > 1;
  Switch::Bindings bs;
  for (const auto& r : findRowResults(dfa, state)) {
    const bool shared = r.first != state && (writtenAgain || usesOfState(dfa, r.first) > 1) && hasMoreTermsThan(r.second, maxUnsharedTerms) && !shouldInlineState(dfa, r.first);
    bs.push_back(Switch::Binding(PrimitivePtr(new Int(static_cast<int>(r.first), dfa->rootLA)), shared ? liftDFAExpr(dfa, r.first) : r.second));
  }
  if (bs.empty()) {
    throw annotated_error(dfa->rootLA, "Internal error, primitive match selects no row");
  }

  // The primitive match returns no row but the ones found above, so the
  // switch has a case for each and its default is never taken. The first
  // row's result fills the default, and used to be a case as well, which
  // wrote it twice: it is the default only now, and means the same.
  ExprPtr row = fncall(var(fname, dfa->rootLA), findEndStateArgs, dfa->rootLA);
  ExprPtr def = bs[0].exp;
  bs.erase(bs.begin());
  if (bs.empty()) {
    // with one row there is nothing to switch on, but the primitive match is
    // still applied: its arguments get their types from it (it is what makes
    // 'match 42 with | () -> 1 | _ -> 2' a type error when such a table is
    // lowered this way)
    return let(freshName(), row, def, dfa->rootLA);
  }
  return ExprPtr(new Switch(row, bs, def, dfa->rootLA));
}

}

