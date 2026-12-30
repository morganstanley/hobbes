
#include <hobbes/eval/cc.H>
#include <hobbes/lang/pat/regex.H>
#include <hobbes/util/array.H>
#include <hobbes/util/str.H>
#include <hobbes/util/rmap.H>

#include <algorithm>
#include <limits>
#include <memory>
#include <tuple>
#include <unordered_map>
#include <unordered_set>

namespace hobbes {

/******************
 * parse regular expressions into an AST
 ******************/

using rchar_t = uint8_t;

// epsilon / the empty string
struct REps : public Regex {
  void show(std::ostream& out) const override { out << "`"; }
};

// a range of chars [b,e] (inclusive)
struct RCharRange : public Regex {
  rchar_t b, e;
  RCharRange(rchar_t b, rchar_t e) : b(b), e(e) { }

  void show(std::ostream& out) const override {
    if (this->b == this->e) {
      out << this->b;
    } else if (this->b == rchar_t(0) && this->e == rchar_t(255)) {
      out << ".";
    } else {
      out << this->b << "-" << this->e;
    }
  }
};

// E* (zero or more instances of the regex E)
struct RStar : public Regex {
  RegexPtr v;
  RStar(const RegexPtr& v) : v(v) { }

  void show(std::ostream& out) const override { this->v->show(out); out << "*"; }
};

// A|B (either match A, or match B)
struct REither : public Regex {
  RegexPtr lhs;
  RegexPtr rhs;
  REither(const RegexPtr& lhs, const RegexPtr& rhs) : lhs(lhs), rhs(rhs) { }

  void show(std::ostream& out) const override { this->lhs->show(out); out << "|"; this->rhs->show(out); }
};

// AB (match A, then match B)
struct RSeq : public Regex {
  RegexPtr lhs;
  RegexPtr rhs;
  RSeq(const RegexPtr& lhs, const RegexPtr& rhs) : lhs(lhs), rhs(rhs) { }

  void show(std::ostream& out) const override { this->lhs->show(out); this->rhs->show(out); }
};

// (?<x>E) (match E, bind the substring to a variable "x")
struct RBind : public Regex {
  std::string var;
  RegexPtr    def;
  RBind(const std::string& var, const RegexPtr& def) : var(var), def(def) { }

  void show(std::ostream& out) const override {
    out << "(?<" << this->var << ">";
    this->def->show(out);
    out << ")";
  }
};

template <typename T>
  struct switchRegex {
    virtual T with(const REps*)       const = 0;
    virtual T with(const RCharRange*) const = 0;
    virtual T with(const RStar*)      const = 0;
    virtual T with(const REither*)    const = 0;
    virtual T with(const RSeq*)       const = 0;
    virtual T with(const RBind*)      const = 0;
  };

template <typename T>
  T switchOf(const RegexPtr& p, const switchRegex<T>& f) {
    if (const REps* x = dynamic_cast<REps*>(p.get())) {
      return f.with(x);
    } else if (const RCharRange* x = dynamic_cast<RCharRange*>(p.get())) {
      return f.with(x);
    } else if (const RStar* x = dynamic_cast<RStar*>(p.get())) {
      return f.with(x);
    } else if (const REither* x = dynamic_cast<REither*>(p.get())) {
      return f.with(x);
    } else if (const RSeq* x = dynamic_cast<RSeq*>(p.get())) {
      return f.with(x);
    } else if (const RBind* x = dynamic_cast<RBind*>(p.get())) {
      return f.with(x);
    } else {
      throw std::runtime_error("Internal error, not a valid regex case");
    }
  }

std::string show(const Regex& rgx) {
  std::ostringstream ss;
  rgx.show(ss);
  return ss.str();
}
std::string show(const RegexPtr& rgx) { return show(*rgx); }

// shorthand constructors for regex AST forms
RegexPtr epsilon() {
  return RegexPtr(new REps());
}

RegexPtr charLit(rchar_t c) {
  return RegexPtr(new RCharRange(c, c));
}

RegexPtr charRange(rchar_t b, rchar_t e) {
  return RegexPtr(new RCharRange(b, e));
}

RegexPtr zeroOrMore(const RegexPtr& p) {
  return RegexPtr(new RStar(p));
}

RegexPtr either(const RegexPtr& p0, const RegexPtr& p1) {
  return RegexPtr(new REither(p0, p1));
}

RegexPtr bindTo(const std::string& name, const RegexPtr& p) {
  if (name.empty()) {
    return p;
  } else {
    return RegexPtr(new RBind(name, p));
  }
}

RegexPtr sequence(const RegexPtr& p0, const RegexPtr& p1) {
  return RegexPtr(new RSeq(p0, p1));
}

RegexPtr anyOf(const Regexes& rs) {
  if (rs.empty()) {
    return epsilon();
  } else {
    RegexPtr a = rs[0];
    for (size_t i = 1; i < rs.size(); ++i) {
      a = either(a, rs[i]);
    }
    return a;
  }
}

using CharRange = std::pair<rchar_t, rchar_t>;
using CharRanges = std::vector<CharRange>;

CharRanges toRanges(const std::set<rchar_t>& cs) {
  if (cs.empty()) {
    return CharRanges();
  } else {
    auto ci = cs.begin();
    rchar_t b = *ci;
    rchar_t e = b;

    CharRanges r;
    do {
      ++ci;
      if (ci == cs.end()) {
        r.push_back(std::make_pair(b, e));
      } else if (e+1 == *ci) {
        e = *ci;
      } else {
        r.push_back(std::make_pair(b, e));
        b = e = *ci;
      }
    } while (ci != cs.end());
    return r;
  }
}

RegexPtr anyOf(const std::set<rchar_t>& cs) {
  Regexes rs;
  for (const auto& p : toRanges(cs)) {
    rs.push_back(charRange(p.first, p.second));
  }
  return anyOf(rs);
}

void unescapeInto(rchar_t e, std::set<rchar_t>* out) {
  switch (e) {
  case 't': out->insert('\t'); break;
  case 'r': out->insert('\r'); break;
  case 'n': out->insert('\n'); break;
  default:  out->insert(e);    break;
  }
}

RegexPtr unescapePatChar(rchar_t x) {
  std::set<rchar_t> cs;
  unescapeInto(x, &cs);
  return anyOf(cs);
}

// read char sets
using DCharset = std::pair<size_t, std::set<rchar_t>>;

void charRange(rchar_t i, rchar_t e, std::set<rchar_t>* out) {
  for (auto x = static_cast<size_t>(i); x <= static_cast<size_t>(e); ++x) {
    out->insert(static_cast<rchar_t>(x));
  }
}

const std::set<rchar_t>& anyChars() {
  static std::set<rchar_t> r;
  if (r.empty()) {
    charRange(0x00, 0xff, &r);
  }
  return r;
}

DCharset readCharset(const std::string& x, size_t i) {
  DCharset r;
  r.first = i;

  // lookahead by one char so that we can catch ranges and escapes
  while (r.first < x.size()) {
    rchar_t c0 = x[r.first];
    ++r.first;

    rchar_t c1 = (r.first == x.size()) ? '\0' : x[r.first];
    if (c0 == ']') {
      return r;
    } else if (c0 == '\\') {
      // c1 is the escaped character, and the increment below steps over it --
      // but when the backslash is the last character there is no c1 (the read
      // above substituted a nul for it), and stepping over it lands one past
      // the end. diffRegex rejects a trailing escape outside a charset; do the
      // same within one rather than returning a position that cannot be read.
      if (r.first == x.size()) {
        throw std::runtime_error("Unexpected end in regex (expecting escape code)");
      }
      unescapeInto(c1, &r.second);
      ++r.first;
    } else if (c1 == '-' && (r.first+1) < x.size()) {
      charRange(c0, x[r.first+1], &r.second);
      ++r.first;
      ++r.first;
    } else {
      r.second.insert(c0);
    }
  }
  return r;
}

// parse a complete regex
using DRegex = std::pair<size_t, RegexPtr>;

// every term in a regex is a level of nesting in the tree it parses to, and
// that tree is built and consumed by recursive functions -- the parser here,
// the NFA translation in linkStateF, bindingNames, and the tree's own
// destructor. so the term count of a regex literal is stack depth several
// times over, and a regex only as exotic as a few thousand characters can run
// the stack out where it is read. bound it once, here, where every regex has
// to pass, rather than in each of those walks.
const size_t maxRegexTerms = 1000;

// the term budget above counts the distinct nodes a regex parses to, but a
// quantified group shares its sub-tree rather than copying it: 'E+' desugars
// to 'E E*', and the two E's are one node pointed at twice (see returnR). So a
// literal with quantifiers nested k deep has a term count linear in k while the
// tree those terms stand for, walked as a tree, has 2^k nodes -- and every walk
// here (bindingNames, the cache key in regexFnKey, the NFA translation in
// linkStateF) does walk it as a tree. The term budget is the wrong quantity to
// stop that: it is comfortably under 1000 while the walks take exponential time.
// Bound the size of the tree once it is unshared instead -- the count of nodes
// counting each shared node once per path to it, which is what those walks cost
// and what the NFA state count comes to. A regex a person writes is a small
// multiple of its term count here (a group is expanded at most once per '+'
// applied to it); nothing legitimate approaches this bound, and a regex that
// does could not compile in reasonable time even if it were allowed to.
//
// A capture group's name is part of that size. The name is written out again
// wherever the group is: into the cache key once for each path to the group,
// so that a 99,000 character name under 13 nested '+' was one term of 81,916
// and an 811MB key (ANT-2026-4B3H57QG). A group therefore counts as a term
// and one more for each regexNameCharsPerTerm characters of its name -- the
// key spends about that many bytes on a term anyway -- which leaves a name of
// ordinary length free and holds the key to a few bytes for each term
// counted, whatever the names.
const size_t maxRegexExpandedSize = 100000;
static const size_t regexNameCharsPerTerm = 8;

struct TermBudget {
  size_t taken = 0;

  void take() {
    if (++this->taken > maxRegexTerms) {
      throw std::runtime_error("regex is too complex to compile (more than " + str::from(maxRegexTerms) + " terms)");
    }
  }
};

DRegex diffRegex(const RegexPtr& lhs, const std::string& x, size_t i, TermBudget* tb);

DRegex returnR(const std::string& x, size_t k, const RegexPtr& r) {
  switch (k==x.size() ? '\0' : x[k]) {
  // (r is written first: which regex matches does not depend on the order,
  // but a group binds what the preferred side of an alternative leaves it,
  // and 'r?' prefers to match r)
  case '?': return DRegex(k+1, either(r, epsilon()));
  case '*': return DRegex(k+1, zeroOrMore(r));
  case '+': return DRegex(k+1, sequence(r, zeroOrMore(r)));
  default:  return DRegex(k, r);
  }
}

DRegex seqR(const RegexPtr& lhs, const RegexPtr& c, const std::string& x, size_t k, TermBudget* tb) {
  DRegex cm = returnR(x, k, c);
  return diffRegex(sequence(lhs, cm.second), x, cm.first, tb);
}

DRegex diffRegex(const RegexPtr& lhs, const std::string& x, size_t i, TermBudget* tb) {
  // a position past the end is a step this function's own cases got wrong, not
  // something an input can ask for -- each of them advances at most one past
  // the character it consumed. Nothing downstream rechecks, though: reading
  // from out there does not stop, it walks further off the end for as many
  // terms as the budget allows (OSS-Fuzz testcase 4831270021693440 read ~1,000
  // bytes past a 3-byte buffer that way). Two steps did get it wrong -- an
  // unterminated capturing group name below, and a trailing escape in
  // readCharset -- and both now reject instead. This is what keeps a third
  // from being an out-of-bounds read rather than an error.
  if (i > x.size()) {
    throw std::runtime_error("Internal error: regex read position is past the end of the regex");
  }

  if (i == x.size()) {
    return DRegex(i, lhs);
  } else {
    // one term of the regex is read below, whichever case it takes
    tb->take();

    rchar_t n = (i+1==x.size()) ? '\0' : x[i+1];

    switch (x[i]) {
    // a group ends here; a quantifier after it belongs to the whole group, and
    // the '(' case applies it once the body has been read (reading it here
    // would attach it to the alternative being read at the time, so that
    // '(a|b)*' meant 'a|b*')
    case ')': return DRegex(i+1, lhs);
    case '(': {
      // maybe read a binding name for this group
      // (according to typical accepted regex syntax)
      std::string b;
      if (n == '?') {
        size_t k = i+2;
        if (k < x.size() && x[k] == 'P') ++k;
        rchar_t gd = (k < x.size() ? x[k] : '\0');
        ++k;
        rchar_t ed;
        if (gd == '<') {
          ed = '>';
        } else if (gd == '\'') {
          ed = '\'';
        } else {
          throw std::runtime_error("Expected capturing group name delimited as 'name' or <name>");
        }
        size_t j = k;
        while (j < x.size() && x[j] != ed) { ++j; }

        // the scan above stops either on the closing delimiter or on the end of
        // the regex. Only the first is a group name: the second means there is
        // no delimiter to resume after, and reading on from it steps past the
        // end (`i` becomes x.size(), and the recursion below starts at i+1).
        if (j == x.size()) {
          throw std::runtime_error(std::string("Unexpected end in regex (expecting '") + static_cast<char>(ed) + "' to close a capturing group name)");
        }

        b = x.substr(k, j-k);
        i = j;
      }

      // now the group body just matches as if inline, with any quantifier
      // after the group applied to the body as a whole
      // (but we may bind to the group match result)
      DRegex g = diffRegex(epsilon(), x, i+1, tb);
      DRegex q = returnR(x, g.first, g.second);
      return diffRegex(sequence(lhs, bindTo(b, q.second)), x, q.first, tb);
    }
    case '|': {
      DRegex n = diffRegex(epsilon(), x, i+1, tb);
      return DRegex(n.first, either(lhs, n.second));
    }
    case '.': {
      return seqR(lhs, anyOf(anyChars()), x, i+1, tb);
    }
    case '[': {
      if (i+1 < x.size()) {
        bool invert = x[i+1] == '^';
        auto p      = readCharset(x, invert ? (i+2) : (i+1));
        auto cs     = invert ? setDifference(anyChars(), p.second) : p.second;

        return seqR(lhs, anyOf(cs), x, p.first, tb);
      } else {
        throw std::runtime_error("Unexpected end in regex (expecting ']')");
      }
    }
    case '\\': {
      if (i+1 < x.size()) {
        return seqR(lhs, unescapePatChar(x[i+1]), x, i+2, tb);
      } else {
        throw std::runtime_error("Unexpected end in regex (expecting escape code)");
      }
    }
    default: {
      return seqR(lhs, charLit(x[i]), x, i+1, tb);
    }}
  }
}

RegexPtr parseRegex(const std::string& x) {
  TermBudget tb;
  DRegex dr = diffRegex(epsilon(), x, 0, &tb);
  while (dr.first < x.size()) {
    // only an unmatched ')' stops the read early; it closes an implicit group
    // around everything read so far, so a quantifier after it applies to all
    // of that (as it did when the ')' case read the quantifier itself)
    dr = returnR(x, dr.first, dr.second);
    dr = diffRegex(dr.second, x, dr.first, &tb);
  }
  return dr.second;
}

// the set of names a regex binds. A quantified group shares its sub-tree
// between two parents (see the note on maxRegexExpandedSize), so a plain
// recursion over it visits shared nodes once per path -- exponentially often
// when groups nest. The names are a set, and a node contributes the same names
// however many paths reach it, so each distinct node is visited once here: the
// walk skips a node it has already seen. This is what keeps bindingNames linear
// in the distinct nodes rather than in the unshared tree.
struct bnamesF : public switchRegex<UnitV> {
  str::set* bnames;
  std::unordered_set<const Regex*>* seen;

  bnamesF(str::set* bnames, std::unordered_set<const Regex*>* seen) : bnames(bnames), seen(seen) { }

  UnitV visit(const RegexPtr& p) const {
    if (this->seen->insert(p.get()).second) {
      switchOf(p, *this);
    }
    return unitv;
  }

  UnitV with(const REps*) const override { return unitv; }
  UnitV with(const RCharRange*) const override { return unitv; }
  UnitV with(const RStar* x) const override { return visit(x->v); }

  UnitV with(const REither* x) const override {
    visit(x->lhs);
    return visit(x->rhs);
  }

  UnitV with(const RSeq* x) const override {
    visit(x->lhs);
    return visit(x->rhs);
  }

  UnitV with(const RBind* x) const override {
    this->bnames->insert(x->var);
    return visit(x->def);
  }
};

str::seq bindingNames(const RegexPtr& rgx) {
  str::set ns;
  std::unordered_set<const Regex*> seen;
  bnamesF(&ns, &seen).visit(rgx);
  return str::seq(ns.begin(), ns.end());
}

// the number of nodes in a regex's tree once its shared sub-trees are unshared
// -- the size the tree-walking passes over it (bindingNames, regexFnKey, the
// NFA translation) actually see. A quantified group shares one sub-tree between
// its two uses, so this can be exponentially larger than the term count; it is
// computed here in one pass over the distinct nodes by remembering each node's
// size the first time it is reached, and saturated at size_t's max so the sum
// cannot itself overflow on the way to being rejected. (The characters of a
// capture group's name are counted with the group: see maxRegexExpandedSize.)
struct expandedSizeF : public switchRegex<size_t> {
  std::unordered_map<const Regex*, size_t>* memo;
  explicit expandedSizeF(std::unordered_map<const Regex*, size_t>* memo) : memo(memo) { }

  static size_t satAdd(size_t a, size_t b) {
    size_t s = a + b;
    return s < a ? std::numeric_limits<size_t>::max() : s;
  }

  size_t sizeOf(const RegexPtr& p) const {
    auto i = this->memo->find(p.get());
    if (i != this->memo->end()) {
      return i->second;
    }
    size_t r = switchOf(p, *this);
    (*this->memo)[p.get()] = r;
    return r;
  }

  size_t with(const REps*)            const override { return 1; }
  size_t with(const RCharRange*)      const override { return 1; }
  size_t with(const RStar* x)         const override { return satAdd(1, sizeOf(x->v)); }
  size_t with(const REither* x)       const override { return satAdd(1, satAdd(sizeOf(x->lhs), sizeOf(x->rhs))); }
  size_t with(const RSeq* x)          const override { return satAdd(1, satAdd(sizeOf(x->lhs), sizeOf(x->rhs))); }
  size_t with(const RBind* x)         const override { return satAdd(1 + (x->var.size() / regexNameCharsPerTerm), sizeOf(x->def)); }
};

static size_t satMul(size_t a, size_t b) {
  return (b != 0 && a > std::numeric_limits<size_t>::max() / b) ? std::numeric_limits<size_t>::max() : (a * b);
}

size_t expandedRegexSize(const RegexPtr& rgx) {
  std::unordered_map<const Regex*, size_t> memo;
  return expandedSizeF(&memo).sizeOf(rgx);
}

void rejectOversizedRegex(const RegexPtr& rgx) {
  if (expandedRegexSize(rgx) > maxRegexExpandedSize) {
    throw std::runtime_error("regex is too complex to compile (expands to more than " + str::from(maxRegexExpandedSize) + " terms)");
  }
}

/******************************
 * translate the regex AST to an NFA
 ******************************/
using state = uint32_t;
using stateset = std::set<state>;

using result = uint32_t;
static const result nullResult = static_cast<result>(-1);

struct char_range_ord {
  static bool lt(rchar_t lhs, rchar_t rhs) {
    return lhs < rhs;
  }
  static rchar_t pred(rchar_t x) {
    return x-1;
  }
  static rchar_t succ(rchar_t x) {
    return x+1;
  }
  static void copyRange(rchar_t t0, rchar_t t1, std::set<rchar_t>* out) {
    auto t = t0;
    auto e = t1;
    while (true) {
      out->insert(t);
      if (t == e) {
        break;
      } else {
        ++t;
      }
    }
  }
};

using ntransitions = range_map<rchar_t, stateset, char_range_ord>;

struct NFAState {
  // transitions to successor states
  stateset     eps;
  ntransitions chars;

  // if defined, the accept value for this state
  result acc = nullResult;
};
using NFA = std::vector<NFAState>;

// for a given set of NFA states, find the set of non-overlapping char ranges
CharRanges usedCharRanges(const NFA& nfa, const stateset& ss) {
  CharRanges rs;
  for (auto s : ss) {
    rs = nfa[s].chars.disjointRanges(rs);
  }
  return rs;
}

// accumulate a regex match into an NFA
state regexBefore(const RegexPtr&, state cont, result, NFA*);

struct linkStateF : public switchRegex<UnitV> {
  NFA*   nfa;
  state  self;
  state  succ;
  result id;

  linkStateF(NFA* nfa, state self, state succ, result id) : nfa(nfa), self(self), succ(succ), id(id) {
  }

  NFAState& s(state k) const { return (*this->nfa)[k]; }
  NFAState& s()        const { return s(this->self); }

  state ins(const RegexPtr& p) const { return regexBefore(p, this->succ, this->id, this->nfa); }

  UnitV with(const REps*) const override {
    s().eps.insert(this->succ);
    return unitv;
  }

  UnitV with(const RCharRange* x) const override {
    s().chars.mergeRange(x->b, x->e, [&](stateset& ss){ ss.insert(this->succ); });
    return unitv;
  }

  // a loop has a state of its own to come back to. Coming back to `self`
  // instead is wrong where `self` is also the state another loop comes back
  // to, which is what it is when the body of that loop begins with this one:
  // in '((a)*b)*' written with its opening parentheses left off, 'a)*b)*',
  // the two loops met at one state, and from it the inner loop could be taken
  // and then the outer one left, so that "a" matched.
  UnitV with(const RStar* x) const override {
    state loop = this->nfa->size();
    this->nfa->resize(loop+1);
    switchOf(x->v, linkStateF(this->nfa, loop, loop, this->id));
    s(loop).eps.insert(this->succ);
    s().eps.insert(loop);
    return unitv;
  }

  UnitV with(const REither* x) const override {
    state lstate = ins(x->lhs);
    state rstate = ins(x->rhs);
    s().eps.insert(lstate);
    s().eps.insert(rstate);
    return unitv;
  }

  UnitV with(const RSeq* x) const override {
    state rstate = ins(x->rhs);
    switchOf(x->lhs, linkStateF(this->nfa, this->self, rstate, this->id));
    return unitv;
  }

  // which regex matches does not depend on what its groups capture: where a
  // group begins and ends is found afterwards, by the walk further down
  // (see CaptureProgram)
  UnitV with(const RBind* x) const override {
    switchOf(x->def, *this);
    return unitv;
  }
};

state regexBefore(const RegexPtr& p, state cont, result x, NFA* nfa) {
  state rstate = nfa->size();
  nfa->resize(rstate+1);
  switchOf(p, linkStateF(nfa, rstate, cont, x));
  return rstate;
}

state accumRegex(const RegexPtr& p, result x, NFA* nfa) {
  state rstate = nfa->size();
  nfa->resize(rstate+1);
  (*nfa)[rstate].acc = x;

  return regexBefore(p, rstate, x, nfa);
}

std::set<rchar_t> usedChars(const NFA& nfa) {
  std::set<rchar_t> cs;
  for (const auto& s : nfa) {
    s.chars.keys(&cs);
  }
  return cs;
}

/*****************************
 * print an NFA
 *****************************/
std::string descStates(const stateset& ss) {
  std::ostringstream out;
  if (!ss.empty()) {
    auto s = ss.begin();
    out << *s;
    ++s;
    for (; s != ss.end(); ++s) {
      out << "/" << *s;
    }
  }
  return out.str();
}

void print(std::ostream& out, const NFA& nfa) {
  // make columns for state, eps, and acc
  str::seq state;
  state.push_back("");

  str::seq eps;
  eps.push_back("eps");

  str::seq acc;
  acc.push_back("acc");

  size_t si = 0;
  for (const auto& s : nfa) {
    state.push_back(str::from(si++) + ":");
    eps.push_back(descStates(s.eps));
    acc.push_back(s.acc == nullResult ? "" : str::from(s.acc));
  }

  // make columns for used chars
  str::seqs ccols;
  for (auto c : usedChars(nfa)) {
    ccols.push_back(str::seq());
    str::seq& ccol = ccols.back();

    ccol.push_back(str::from(c));
    for (const auto& s : nfa) {
      if (const auto* ts = s.chars.lookup(c)) {
        ccol.push_back(descStates(*ts));
      } else {
        ccol.push_back("");
      }
    }
  }

  // print a table out of all of this
  str::seqs tbl;
  tbl.push_back(state);
  tbl.push_back(eps);
  tbl.insert(tbl.end(), ccols.begin(), ccols.end());
  tbl.push_back(acc);
  str::printRightAlignedTable(out, tbl);
}

/**********************
 * find eps* for an NFA
 **********************/
// eps*(s) is every state reachable from s by eps edges alone, s included.
// States that reach each other that way -- the states of an eps cycle, which
// is what a loop makes when its body can match nothing, as in '(a*)*' -- have
// the same closure, so they share one set rather than each holding a copy.
using EpsClosure = std::vector<std::shared_ptr<const stateset>>;

// eps* is kept as a set for each NFA state that is on no eps cycle (and one
// for each cycle), so what it costs is the sum of those sets' sizes -- and
// that is the square of the NFA's size for a regex whose
// eps edges make a chain, because then every state's closure is the whole
// chain below it. `(a?a?...a?)+` is exactly that regex: 300 of the `a?` under
// five nested '+' expand to 28,867 NFA states, every one of them closing over
// all the others, for 83M states held at once and ~4.9GB (OSS-Fuzz 557561539
// reported it as an out-of-memory against a 2560MB limit; the same shape one
// '+' shallower reaches 2.7GB).
//
// None of the bounds around this one reaches it. maxRegexTerms bounds the
// regex as parsed and maxRegexExpandedSize the tree it expands to, but a tree
// of 100,000 terms is a hundredth of what its closures can cost; the DFA
// state cap and maxDisambiguationSteps bound the subset construction, which
// runs after eps* is already built. So the states carried into closures are
// counted here and the regex rejected past a budget, the same way an
// oversized DFA or an overlong determinization is. What is counted is every
// state put into a closure as it is built: the states of the cycle (or the
// one state) the closure is for, and each successor's closure unioned into
// it. That is the work done as well as the memory held, since a set unioned
// in is counted whether or not it adds anything. Ordinary regexes count
// tens to thousands this way. Of the regexes the Matching tests compile, the
// deliberately huge one (hugeRegexDFACompilesWithoutQuadraticBlowup, a
// 4,909-state NFA) counts 6,100 and the costliest
// (manyCaptureGroupsAtOnePositionBind, 1,213 states) 184,225, so a
// budget of two million leaves legitimate regexes -- including wide
// alternations, whose closures really are large -- a factor of ten of room
// at the least while holding this phase to a couple of hundred MB.
static const size_t maxEpsClosureStates = 2000000;

// eps edges can form cycles, and a closure built by combining a state's
// successors after visiting them is wrong over one: a state on the cycle is
// combined while the state that led to it is still in progress, so it is given
// whatever that state's closure holds so far, which is nothing. '(a*)*' is the
// smallest regex to show it -- the inner loop's state closed back to the outer
// loop's but missed the accept state the outer loop goes on to, and so the
// regex matched nothing but the empty string.
//
// So the states are grouped into strongly connected components first (Tarjan's
// algorithm), and a closure is made per component rather than per state: every
// state of a component reaches exactly the same states. A component is
// finished only after every component it has an eps edge into, so its closure
// is its own states and the finished closures of those successors, and it is
// complete when it is made.
//
// The walk is iterative rather than one frame per eps edge: the NFA can have
// as many states as the regexes of a column expand to terms -- up to
// maxRegexExpandedSize for each of them, and for all of them together what
// the match they are written in can be charged for (matchRegexTermCells in
// dfa.C) -- and a chain of eps edges that long is far more than a stack holds.
// (The DFA walk in disambiguate() is iterative for the same reason.)
void findEpsClosure(const NFA& nfa, EpsClosure* ec) {
  static const uint32_t unvisited = static_cast<uint32_t>(-1);
  const size_t n = nfa.size();

  ec->assign(n, std::shared_ptr<const stateset>());

  // index[s] is the order s was first reached in, and low[s] the earliest
  // index reachable from s among the states still open. A state is open from
  // when it is reached until its component is finished: it has an index but no
  // closure yet.
  std::vector<uint32_t> index(n, unvisited);
  std::vector<uint32_t> low(n, 0);
  std::vector<state>    open;
  uint32_t              reached = 0;
  size_t                held    = 0;

  // the states being visited, each with the next of its eps edges to follow
  std::vector<std::pair<state, stateset::const_iterator>> walk;

  auto enter = [&](state s) {
    index[s] = low[s] = reached++;
    open.push_back(s);
    walk.push_back(std::make_pair(s, nfa[s].eps.begin()));
  };

  auto take = [&](size_t k) {
    held += k;
    if (held > maxEpsClosureStates) {
      throw std::runtime_error("regex is too complex to compile (needs more than " + str::from(maxEpsClosureStates) + " epsilon-closure states)");
    }
  };

  for (state s0 = 0; s0 < n; ++s0) {
    if (index[s0] != unvisited) {
      continue;
    }
    enter(s0);

    while (!walk.empty()) {
      const state s = walk.back().first;

      if (walk.back().second != nfa[s].eps.end()) {
        const state t = *walk.back().second;
        ++walk.back().second;

        if (index[t] == unvisited) {
          enter(t);
        } else if (!(*ec)[t]) {
          low[s] = std::min(low[s], index[t]);
        }
        continue;
      }

      walk.pop_back();
      if (!walk.empty()) {
        const state p = walk.back().first;
        low[p] = std::min(low[p], low[s]);
      }
      if (low[s] != index[s]) {
        continue;
      }

      // s was the first state of its component to be reached, and the rest of
      // the component is every state opened since. An eps edge out of one of
      // them goes either to another of them or to a finished component (an
      // open state outside the component would have been reached before s,
      // and then s would not be the first of its component).
      auto first = open.end();
      do { --first; } while (*first != s);

      auto closure = std::make_shared<stateset>(first, open.end());
      take(closure->size());

      std::unordered_set<const stateset*> merged;
      for (auto m = first; m != open.end(); ++m) {
        for (state t : nfa[*m].eps) {
          const std::shared_ptr<const stateset>& tc = (*ec)[t];
          if (tc && merged.insert(tc.get()).second) {
            take(tc->size());
            closure->insert(tc->begin(), tc->end());
          }
        }
      }

      for (auto m = first; m != open.end(); ++m) {
        (*ec)[*m] = closure;
      }
      open.erase(first, open.end());
    }
  }
}

const stateset& epsState(const EpsClosure& ec, state s) {
  if (s < ec.size() && ec[s]) {
    return *ec[s];
  } else {
    throw std::runtime_error("Internal error, NFA state not in eps*");
  }
}

stateset epsState(const EpsClosure& ec, const stateset& ss) {
  stateset r;
  for (state s : ss) {
    auto nss = epsState(ec, s);
    r.insert(nss.begin(), nss.end());
  }
  return r;
}

std::vector<std::set<uint32_t>> epsClosureOf(const std::vector<std::set<uint32_t>>& eps) {
  NFA nfa(eps.size());
  for (size_t s = 0; s < eps.size(); ++s) {
    for (uint32_t t : eps[s]) {
      if (t >= eps.size()) {
        throw std::runtime_error("eps edge to a state that is not in the graph");
      }
    }
    nfa[s].eps = eps[s];
  }

  EpsClosure ec;
  findEpsClosure(nfa, &ec);

  std::vector<std::set<uint32_t>> r;
  r.reserve(eps.size());
  for (state s = 0; s < eps.size(); ++s) {
    r.push_back(epsState(ec, s));
  }
  return r;
}

void print(std::ostream& out, const stateset& ss) {
  out << "{";
  auto s = ss.begin();
  if (s != ss.end()) {
    out << *s;
    ++s;
    for (; s != ss.end(); ++s) {
      out << ", " << *s;
    }
  }
  out << "}";
}

void print(std::ostream& out, const EpsClosure& ec) {
  for (state s = 0; s < ec.size(); ++s) {
    out << s << " -> ";
    print(out, epsState(ec, s));
    out << std::endl;
  }
}

/**********************
 * convert an NFA to a DFA
 **********************/
using dtransitions = range_map<rchar_t, state, char_range_ord>;
struct DFAState {
  dtransitions chars;

  // if defined, the accept value for this state
  result acc = nullResult;
};
using DFA = std::vector<DFAState>;

void insert(stateset* o, const stateset& i) {
  o->insert(i.begin(), i.end());
}

// (defined with the budget itself, below)
static void checkDisambiguationSteps(size_t steps);

// find the set of NFA states we'd transition to from a char from within a set of states.
// *steps counts every state carried into the union, and the count is held to
// the budget each time it grows: one DFA state can take most of the budget by
// itself (its NFA states, times the char ranges they use, times the closures
// of what they lead to), so a check made only between DFA states would let
// the last one run as far past the budget as it liked.
stateset nfaTransition(const NFA& nfa, const EpsClosure& ec, const stateset& ss, const CharRange& cr, size_t* steps) {
  stateset result;
  for (state s : ss) {
    if (const auto* tss = nfa[s].chars.lookupRangeSubset(cr)) {
      for (state t : *tss) {
        const stateset& cts = epsState(ec, t);
        *steps += cts.size();
        checkDisambiguationSteps(*steps);
        insert(&result, cts);
      }
    }
  }
  return result;
}

// sets of NFA states are mapped to distinct DFA states
using Nss2Ds = std::map<stateset, state>;

// the DFA state for a set of NFA states: the one already made for it, or a
// new one, allocated here and left on the worklist for its transitions to be
// filled in
state dfaState(const cc* c, const NFA& nfa, Nss2Ds* nss2ds, DFA* dfa, std::vector<std::pair<state, stateset>>* pending, const stateset& ss) {
  // did we already make this state?  if so, just return it
  auto didIt = nss2ds->find(ss);
  if (didIt != nss2ds->end()) {
    return didIt->second;
  }

  // we need to make this state -- allocate it and remember it
  state result = dfa->size();
  dfa->resize(dfa->size() + 1);

  // determinizing is exponential in the worst case, and it doesn't take an
  // exotic regex to hit it: ' *...........,...............' is 29 characters
  // that determinize to over 50k states. cap the construction so that a regex
  // literal can't hang the compiler (or the parser -- regex literals are
  // compiled where they're read).
  if (dfa->size() > c->regexMaxDFAStates()) {
    throw std::runtime_error("regex is too complex to compile (needs more than " + str::from(c->regexMaxDFAStates()) + " DFA states)");
  }

  if (c->throwOnHugeRegexDFA() and c->regexDFAOverNFAMaxRatio() > 0 and (dfa->size() / nfa.size() > size_t(c->regexDFAOverNFAMaxRatio()))) {
    throw std::runtime_error("regexes DFA over NFA Max ratio was breached");
  }

  (*nss2ds)[ss] = result;
  pending->push_back(std::make_pair(result, ss));
  return result;
}

// the walk over the DFA costs a product per state made -- the NFA states in
// its set, the char ranges they use, and the eps-closed successors unioned
// per range -- and the state cap in dfaState() bounds only how many states
// there are. 143 bytes of regex (OSS-Fuzz 554287846) held every other factor
// high at once: ~35M of the steps counted below and minutes of instrumented
// time before the state cap finally spoke, a minute and a half in. So the
// steps are counted where they are taken and the regex is rejected past a
// budget, the same way an oversized DFA is, while the answer still costs
// seconds rather than a fuzzer's whole time budget. The margin is measured, not guessed: the largest
// deliberately-huge regex in the test suite (Matching/
// hugeRegexDFACompilesWithoutQuadraticBlowup) costs 1.32M steps and ordinary
// regexes cost thousands, so triple the former still rejects the reported
// input at an eighth of its budgeted run.
static const size_t maxDisambiguationSteps = 4000000;

static void checkDisambiguationSteps(size_t steps) {
  if (steps > maxDisambiguationSteps) {
    throw std::runtime_error("regex is too complex to compile (needs more than " + str::from(maxDisambiguationSteps) + " determinization steps)");
  }
}

void disambiguate(const cc* c, const NFA& nfa, DFA* dfa, RStates* rstates) {
  // determine eps* for this NFA
  EpsClosure ec;
  findEpsClosure(nfa, &ec);

  // starting from the eps* start state, follow non-eps transitions to eps*
  // successor states, making a DFA state for each set of NFA states reached.
  //
  // this is a walk over the DFA as it is built, and it is done with an
  // explicit worklist rather than by recursing into each successor as it is
  // found: the walk can be as deep as the DFA has states -- a chain of
  // transitions with no repeats is one frame per state -- and the cap on
  // state count above bounds how many there are, not how deep a chain of them
  // goes. A regex well inside that cap ran the stack out this way once its
  // frames were made large by instrumentation (each carried the sets of NFA
  // states it was visiting). The order states are made in is not significant
  // to anything downstream, only that each set of NFA states gets one.
  Nss2Ds nss2ds;
  std::vector<std::pair<state, stateset>> pending;
  dfaState(c, nfa, &nss2ds, dfa, &pending, epsState(ec, 0));

  size_t steps = 0;

  while (!pending.empty()) {
    const state    result = pending.back().first;
    const stateset ss     = pending.back().second;
    pending.pop_back();

    // ok, how can we transition out of here?
    // for each case, we'll go to a set of NFA states
    const CharRanges crs = usedCharRanges(nfa, ss);
    steps += ss.size() * (crs.size() + 1);
    checkDisambiguationSteps(steps);
    for (const auto& cr : crs) {
      stateset nss = nfaTransition(nfa, ec, ss, cr, &steps);
      auto ns = dfaState(c, nfa, &nss2ds, dfa, &pending, nss);
      (*dfa)[result].chars.insert(cr, ns);
    }

    // our DFA state accepts if any of its NFA states accept
    // we may have multiple potential matches here, so we should
    // keep track of every such set so that outer match compilation
    // can choose the right one
    for (state s : ss) {
      auto nr = nfa[s].acc;
      if (nr != nullResult) {
        (*dfa)[result].acc = result;
        (*rstates)[result].insert(nr);
      }
    }
  }
}

/*****************************
 * print a DFA
 *****************************/
std::set<rchar_t> usedChars(const DFA& dfa) {
  std::set<rchar_t> cs;
  for (const auto& s : dfa) {
    s.chars.keys(&cs);
  }
  return cs;
}

void print(std::ostream& out, const DFA& dfa) {
  // make columns for state, eps, and acc
  str::seq state;
  state.push_back("");

  str::seq acc;
  acc.push_back("acc");

  size_t si = 0;
  for (const auto& s : dfa) {
    state.push_back(str::from(si++) + ":");
    acc.push_back(s.acc == nullResult ? "" : str::from(s.acc));
  }

  // make columns for used chars
  str::seqs ccols;
  for (auto c : usedChars(dfa)) {
    ccols.push_back(str::seq());
    str::seq& ccol = ccols.back();

    ccol.push_back(str::from(c));
    for (const auto& s : dfa) {
      if (const auto* st = s.chars.lookup(c)) {
        ccol.push_back(str::from(*st));
      } else {
        ccol.push_back("");
      }
    }
  }

  // print a table out of all of this
  str::seqs tbl;
  tbl.push_back(state);
  tbl.insert(tbl.end(), ccols.begin(), ccols.end());
  tbl.push_back(acc);
  str::printRightAlignedTable(out, tbl);
}

/**********************
 * convert a DFA to an equivalent function
 **********************/
static ExprPtr transitionToState(const std::string& fname, int s, const LexicalAnnotation& rootLA) {
  // produce an expression fragment to jump to the given state
  return fncall(var(fname, rootLA), list(var("cs", rootLA), var("n", rootLA), var("e", rootLA), constant(s, rootLA)), rootLA);
}

static ExprPtr transitionAsCharSwitch(const std::string& fname, const DFAState& s, const ExprPtr& charExpr, const ExprPtr& defaultResult, const LexicalAnnotation& rootLA) {
  Switch::Bindings cs;
  std::set<rchar_t> tcs;
  s.chars.keys(&tcs);
  for (auto tc : tcs) {
    cs.push_back(Switch::Binding(PrimitivePtr(new Char(tc, rootLA)),
      transitionToState(fname, *s.chars.lookup(tc), rootLA)
    ));
  }
  return
    switchE(
      charExpr,
      cs,
      defaultResult,
      rootLA
    );
}

static ExprPtr charInRange(const ExprPtr& c, const std::pair<rchar_t, rchar_t>& crange, const LexicalAnnotation& rootLA) {
  if (crange.first == 0 && crange.second == 255) {
    return constant(true, rootLA);
  } else if (crange.first == 0) {
    return fncall(var("blte", rootLA), list(c, constant(static_cast<uint8_t>(crange.second), rootLA)), rootLA);
  } else if (crange.first == crange.second) {
    return fncall(var("beq", rootLA), list(c, constant(static_cast<uint8_t>(crange.first), rootLA)), rootLA);
  } else {
    return
      fncall(
        var("and", rootLA),
        list(
          fncall(var("blte", rootLA), list(constant(static_cast<uint8_t>(crange.first), rootLA), c), rootLA),
          fncall(var("blte", rootLA), list(c, constant(static_cast<uint8_t>(crange.second), rootLA)), rootLA)
        ),
        rootLA
      );
  }
}

static ExprPtr transitionAsRangeChecks(const std::string& fname, const std::vector<std::pair<std::pair<rchar_t,rchar_t>, state>>& ranges, const ExprPtr& charExpr, const ExprPtr& defaultResult, const LexicalAnnotation& rootLA) {
  std::string n = freshName();
  ExprPtr cvar = var(n, rootLA);

  ExprPtr ifvn = var("if", rootLA);

  ExprPtr result = defaultResult;
  for (auto r = ranges.rbegin(); r != ranges.rend(); ++r) {
    result =
      fncall(
        ifvn,
        list(
          charInRange(cvar, r->first, rootLA),
          transitionToState(fname, r->second, rootLA),
          result
        ),
        rootLA
      );
  }
  return
    let(n, assume(fncall(var("unsafeCast", rootLA), list(charExpr), rootLA), primty("byte"), rootLA),
      result,
      rootLA
    );
}

static ExprPtr transitionMapping(const std::string& fname, const DFAState& s, const ExprPtr& charExpr, const ExprPtr& defaultResult, const LexicalAnnotation& rootLA) {
  // for the full 'range -> state' transition map at this state
  //   are we mostly looking at single character transitions?
  //   if so, we're better off using a switch
  //   else use a sequence of range tests
  auto rtns = s.chars.mapping();

  if (rtns.empty()) {
    // shouldn't happen, but it's the right thing to do
    return defaultResult;
  } else if (rtns.size() == 1 && rtns[0].first.first == 0 && rtns[0].first.second == 255) {
    // a catch-all case, don't need any special logic
    return transitionToState(fname, rtns[0].second, rootLA);
  }

  double sd = 0.0;
  for (const auto& rtn : rtns) {
    sd += 1 + rtn.first.second - rtn.first.first;
  }
  double avgs = sd / static_cast<double>(rtns.size());

  if (avgs <= 2.0) {
    return transitionAsCharSwitch(fname, s, charExpr, defaultResult, rootLA);
  } else {
    return transitionAsRangeChecks(fname, rtns, charExpr, defaultResult, rootLA);
  }
}

void makeExprDFAFunc(cc* c, const std::string& fname, const DFA& dfa, const LexicalAnnotation& rootLA) {
  // F(cs,i,e,s) =
  //   switch (s) {
  //   ...
  //   case S:
  //     if (i == e) then
  //       ACC(S)
  //     else
  //       switch (c) {
  //       ...
  //       case C:
  //         F(cs, i+1, e, SUCC(S,C))
  //       ...
  //   ...
  Switch::Bindings bs;
  MonoTypePtr arrT = freshTypeVar();
  QualTypePtr qarrElemTy = qualtype(list(std::make_shared<Constraint>("Array", list(arrT, primty("char")))), functy(list(arrT, primty("long")), primty("char")));
  QualTypePtr qarrT = qualtype(list(std::make_shared<Constraint>("Array", list(arrT, primty("char")))), arrT);

  for (size_t s = 0; s < dfa.size(); ++s) {
    // all transitions out of this state
    ExprPtr dispatchExpr =
      transitionMapping(
        fname,
        dfa[s],
        fncall(var("elem", rootLA), list(var("cs", rootLA), var("i", rootLA)), rootLA),
        constant(static_cast<int>(-1), rootLA),
        rootLA
      );

    // evaluate the input char and transition
    ExprPtr evalChar =
      fncall(
        var("if", rootLA),
        list(
          fncall(var("leq", rootLA), list(var("i", rootLA), var("e", rootLA)), rootLA),
          constant(static_cast<int>(dfa[s].acc), rootLA),
          dispatchExpr
        ),
        rootLA
      );

    // do all of this when in this state
    bs.push_back(Switch::Binding(PrimitivePtr(new Int(static_cast<int>(s), rootLA)), evalChar));
  }

  ExprPtr fndef =
    fn(str::strings("cs", "i", "e", "s"),
      let("n", fncall(var("ladd", rootLA), list(var("i", rootLA), constant(static_cast<long>(1), rootLA)), rootLA),
      let("elem", assume(var("element", rootLA), qarrElemTy, rootLA),
        switchE(
          var("s", rootLA),
          bs,
          constant(static_cast<int>(-1), rootLA),
          rootLA
        ),
      rootLA),rootLA),
      rootLA
    );

  // nothing between here and the compiler measures this function: it is not
  // what the parser returns, and no grammar action is handed it. Everything
  // that handles it recurs through its levels all the same (the range tests of
  // a state are one inside the other), so it is held to the depth any
  // expression is, before it is defined
  const size_t depth = nestingDepth(fndef);
  if (depth > maxExprNestingDepth) {
    throw std::runtime_error("regex is too complex to compile (the expression its DFA is compiled as nests " + str::from(depth) + " levels deep, past the limit of " + str::from(maxExprNestingDepth) + ")");
  }

  c->define(fname, assume(fndef, qualtype(qarrT->constraints(), functy(list(arrT, primty("long"), primty("long"), primty("int")), primty("int"))), rootLA));
}

using CRange = std::pair<char, char>;
using CTransition = std::pair<CRange, int>;
using CTransitions = array<CTransition>;

DEFINE_STRUCT(
  DFAStateRep,
  (CTransitions*, transitions),
  (int,           acc)
);

array<DFAStateRep>* makeDFARep(cc* c, const DFA& dfa) {
  auto *result = c->makeArray<DFAStateRep>(dfa.size());
  for (size_t i = 0; i < dfa.size(); ++i) {
    DFAStateRep& s = result->data[i];
    auto ctnm = dfa[i].chars.mapping();
    s.transitions = c->makeArray<CTransition>(ctnm.size());
    for (size_t j = 0; j < ctnm.size(); ++j) {
      s.transitions->data[j] = ctnm[j];
    }
    s.transitions->size = ctnm.size();
    s.acc = dfa[i].acc;
  }
  result->size = dfa.size();
  return result;
}

void makeInterpDFAFunc(cc* c, const std::string& fname, const DFA& dfa, const LexicalAnnotation& rootLA) {
  MonoTypePtr arrT = freshTypeVar();
  QualTypePtr qarrElemTy = qualtype(list(std::make_shared<Constraint>("Array", list(arrT, primty("char")))), functy(list(arrT, primty("long")), primty("char")));
  QualTypePtr qarrT = qualtype(list(std::make_shared<Constraint>("Array", list(arrT, primty("char")))), arrT);

  std::string regexDFADef = ".regexDFA." + freshName();
  c->bind(regexDFADef, makeDFARep(c, dfa));

  ExprPtr fndef =
    fn(str::strings("cs", "i", "e", "s"),
      fncall(var("runRegexDFA", rootLA), list(var("cs", rootLA), var("i", rootLA), var("e", rootLA), var("s", rootLA), var(regexDFADef, rootLA)), rootLA),
      rootLA
    );

  c->define(fname, assume(fndef, qualtype(qarrT->constraints(), functy(list(arrT, primty("long"), primty("long"), primty("int")), primty("int"))), rootLA));
}

// how many range tests the expression form of a DFA would spell out
static size_t dfaTransitions(const DFA& dfa) {
  size_t n = 0;
  for (const auto& s : dfa) {
    n += s.chars.size();
  }
  return n;
}

// The expression form of a DFA (makeExprDFAFunc) is a switch with a case per
// state and a range test per transition, and the compiler types and compiles
// it like any other expression: measured in an optimized build, that costs
// about 270us per state and 50-100us per transition, so a DFA of a few
// thousand states and a few tens of thousands of transitions is seconds of
// compile time for one regex literal. The interpreter (makeInterpDFAFunc) is
// free of that, since its table is built directly. OSS-Fuzz 557846266 is a
// 709 byte regex that determinizes to 4,906 states and 38,354 transitions:
// 4-6s of type inference in an optimized build, and past the fuzzer's minute
// under ASan.
//
// Both figures are budgeted, because the DFA state cap alone does not bound
// the expression: a state can carry up to 256 disjoint byte ranges, and a
// 257-state DFA with 63 per state (16,191 transitions) took longer to type
// than one with 2,049 states and three each. Past either budget a regex is
// interpreted. The bounds are cc settings, so a caller that wants a larger
// regex compiled, and will wait for it, can raise them.
//
// Capture groups make no difference to any of this. They used to: the
// function recorded where each group began and ended as it went, in every
// state a group could be in, which an interpreted table could not do (so a
// captured regex past these budgets was refused) and which was wrong besides
// (see CaptureProgram). The function now only says which regexes matched.
void makeDFAFunc(cc* c, const std::string& fname, const DFA& dfa, const LexicalAnnotation& rootLA) {
  if (dfa.size() < c->regexMaxExprDFASize() && dfaTransitions(dfa) < c->regexMaxExprDFATransitions()) {
    makeExprDFAFunc(c, fname, dfa, rootLA);
  } else {
    makeInterpDFAFunc(c, fname, dfa, rootLA);
  }
}

void defineRegexDFAFn(cc* c, const std::string& fname, const RegexDFATable& table, bool asExpression, const LexicalAnnotation& rootLA) {
  DFA dfa(table.size());
  for (size_t s = 0; s < table.size(); ++s) {
    int last = -1;
    for (const auto& t : table[s].transitions) {
      if (static_cast<int>(t.first.first) <= last || t.first.second < t.first.first) {
        throw std::runtime_error("the ranges of a DFA state are not in order and apart");
      }
      if (t.second >= table.size()) {
        throw std::runtime_error("a DFA state leads to a state that is not in the table");
      }
      last = t.first.second;
      dfa[s].chars.insert(t.first, t.second);
    }
    dfa[s].acc = table[s].acc < 0 ? nullResult : static_cast<result>(table[s].acc);
  }

  if (asExpression) {
    makeExprDFAFunc(c, fname, dfa, rootLA);
  } else {
    makeInterpDFAFunc(c, fname, dfa, rootLA);
  }
}

// merge char-range mappings where possible and conflate duplicate result states
void mergeCharRangesAndEqResults(DFA* dfa, const RStates& fstates, RStates* rstates) {
  std::map<RegexIdxs, size_t> results;

  for (auto& s : *dfa) {
    s.chars.compact();

    if (s.acc != nullResult) {
      auto fsi = fstates.find(s.acc);
      if (fsi == fstates.end()) { throw std::runtime_error("Internal error, invalid regex state mapping determined"); }

      auto si = results.find(fsi->second);
      if (si != results.end()) {
        s.acc = si->second;
      } else {
        size_t ns = results.size();

        results[fsi->second] = ns;
        (*rstates)[ns]       = fsi->second;
        s.acc                = ns;
      }
    }
  }
}

/**************************
 * compress a DFA by merging equivalent states
 **************************/
using EqStates = std::map<state, state>;

// a union-find over DFA states where a class is always named by its least
// member (removeEquivStates relies on a representative never being merged away
// itself, and on state 0 staying the start state)
class StatePartition {
public:
  explicit StatePartition(size_t states) : reps(states) {
    for (size_t s = 0; s < states; ++s) {
      this->reps[s] = static_cast<state>(s);
    }
  }

  state find(state s) {
    while (this->reps[s] != s) {
      this->reps[s] = this->reps[this->reps[s]];
      s = this->reps[s];
    }
    return s;
  }

  bool merge(state s0, state s1) {
    state r0 = find(s0);
    state r1 = find(s1);
    if (r0 == r1) {
      return false;
    }
    this->reps[std::max(r0, r1)] = std::min(r0, r1);
    return true;
  }
private:
  std::vector<state> reps;
};

// everything about a state that merging can never change
using Observation = result;

void appendKey(std::string* k, uint64_t x) {
  for (size_t b = 0; b < sizeof(x); ++b) {
    k->push_back(static_cast<char>((x >> (8 * b)) & 0xff));
  }
}

// how a state behaves: what it observes, plus the class each of its char ranges
// leads to (which shifts as states are merged, so this must be recomputed)
std::string stateKey(size_t obs, const dtransitions::Mapping& ts, StatePartition* p) {
  std::string k;
  k.reserve(sizeof(uint64_t) * (1 + (3 * ts.size())));
  appendKey(&k, obs);
  for (const auto& t : ts) {
    appendKey(&k, t.first.first);
    appendKey(&k, t.first.second);
    appendKey(&k, p->find(t.second));
  }
  return k;
}

EqStates findEquivStates(const DFA& dfa) {
  StatePartition p(dfa.size());

  // acceptance is fixed for the life of a state, so reduce it to a single
  // comparable number once rather than per pass
  std::map<Observation, size_t> obsIdx;
  std::vector<size_t> obs(dfa.size());
  std::vector<dtransitions::Mapping> mappings(dfa.size());
  for (size_t s = 0; s < dfa.size(); ++s) {
    size_t nid = obsIdx.size();
    obs[s]      = obsIdx.insert(std::make_pair(Observation(dfa[s].acc), nid)).first->second;
    mappings[s] = dfa[s].chars.mapping();
  }

  // two states are equivalent when they observe the same thing and their
  // transitions agree on the classes established so far. merging states can
  // bring more states into agreement, so keep refining until a pass finds
  // nothing new -- a pass that stops short only leaves the DFA larger, never
  // wrong, so the states left unmerged in a cycle are safe to keep.
  bool merging = true;
  while (merging) {
    merging = false;

    std::unordered_map<std::string, state> keys;
    std::vector<std::pair<state, state>> merges;
    for (state s = 0; s < dfa.size(); ++s) {
      if (p.find(s) != s) continue; // one key per class, not per state

      auto k = keys.insert(std::make_pair(stateKey(obs[s], mappings[s], &p), s));
      if (!k.second) {
        merges.push_back(std::make_pair(k.first->second, s));
      }
    }

    // deferred so that every key in a pass is read against the same classes
    for (const auto& m : merges) {
      merging = p.merge(m.first, m.second) || merging;
    }
  }

  EqStates result;
  for (state s = 0; s < dfa.size(); ++s) {
    state r = p.find(s);
    if (r != s) {
      result[s] = r;
    }
  }
  return result;
}

DFA removeEquivStates(const DFA& dfa, const EqStates& eqs) {
  // after removing states, some states will need to be renumbered
  // we can infer this mapping from the eqstate mapping
  std::map<state, state> shifted;
  size_t accShift = 0;
  for (auto eq = eqs.begin(); eq != eqs.end();) {
    state s0 = eq->first+1;
    ++eq;
    state s1 = (eq == eqs.end()) ? dfa.size() : eq->first;
    ++accShift;

    for (state s = s0; s < s1; ++s) {
      shifted[s] = s - accShift;
    }
  }

  // now make a new DFA with eq states removed
  // all references to states need to be
  // patched up to account for merging/shifting
  DFA result;
  result.reserve(dfa.size()-eqs.size());

  for (size_t s = 0; s < dfa.size(); ++s) {
    const auto& sd = dfa[s];

    // don't include eliminated states
    if (eqs.find(s) != eqs.end()) continue;

    // bring this state over to the result
    result.push_back(dfa[s]);
    auto& rsd = result.back();

    // patch its transitions to account for merged and shifted states
    for (const auto& m : sd.chars.mapping()) {
      auto  eq    = eqs.find(m.second);
      state tgt   = (eq == eqs.end()) ? m.second : eq->second;
      auto  shift = shifted.find(tgt);
      state stgt  = (shift == shifted.end()) ? tgt : shift->second;

      if (stgt != m.second) {
        rsd.chars.insert(m.first, stgt);
      }
    }
  }
  return result;
}

/**************************
 * find where the capture groups of a regex begin and end
 **************************/
// The function above says which regexes a string matches. It used to say where
// their groups were as well: each state of the DFA wrote the position it was
// entered at into every group that could begin or end in one of the NFA states
// collapsed into it. A DFA state does not know which of those NFA states the
// match is going to come through, so the last write won whether or not it was
// on the path that matched. 'f(?<os>o*)obar' bound "oo" from "foobar" -- the
// second 'o' might still have been one of the group's, and nothing took the
// write back when it turned out to be the one after it -- and
// '(?<p>.*)_(?<m>CDF|SWP)_PS_.*' bound "_SP_" from a string with neither of
// those in it (#367, #141).
//
// Where groups are is a property of one path through one regex, so it is found
// from that regex once the string is known to match it, in two passes:
//
//   * backward over the string, a DFA of the regex reversed says, at each
//     position, which of the regex's character tests can be taken there and
//     still reach the end of the regex at the end of the string
//     (regexCaptureTrace in the prelude, which records the state at each
//     position);
//   * forward, the regex is walked as a backtracking matcher would walk it --
//     the left side of an alternative before the right, another turn of a loop
//     before leaving it -- except that it never has to go back over a
//     character: of the tests it can reach without consuming one, in the order
//     it would have tried them, it takes the first that the backward pass says
//     leads to a match, and writes the positions of the groups it went through
//     on the way (regexCaptureSpans in funcdefs.C).
//
// That is the path a backtracking matcher settles on, so a group binds what it
// would in one: 'f(?<os>o*)obar' binds "o". Both passes are linear in the
// string, and the walk is linear in the regex for each character of it.
//
// What the walk follows is a program (CaptureProgram): the regex as tests and
// branches, numbered so that 0 is the end of the regex. It is laid out in one
// array of ints with the reversed DFA beside it (see CaptureTableHeader in
// regex.H), bound in the compiler for the two functions to read. (A regex
// whose reversed DFA would be too large does without one: see
// makeCaptureTable.)
struct CaptureInstr {
  int     op = CaptureMatch;
  int     a  = -1;       // CaptureChar: the next instruction; CaptureSplit: the preferred branch; CaptureSave: the slot
  int     b  = -1;       // CaptureSplit: the other branch; CaptureSave: the next instruction
  rchar_t lo = 0;        // CaptureChar: the range of characters tested
  rchar_t hi = 0;
};
using CaptureProgram = std::vector<CaptureInstr>;

// the program for a regex, read from its end: each term is laid out knowing
// where to go once it has matched, and says where it starts
struct captureCodeF : public switchRegex<int> {
  CaptureProgram*                   code;
  int                               next;
  const std::map<std::string, int>* slots;

  captureCodeF(CaptureProgram* code, int next, const std::map<std::string, int>* slots) : code(code), next(next), slots(slots) { }

  int emit(int op, int a, int b, rchar_t lo = 0, rchar_t hi = 0) const {
    CaptureInstr i;
    i.op = op;
    i.a  = a;
    i.b  = b;
    i.lo = lo;
    i.hi = hi;
    this->code->push_back(i);
    return static_cast<int>(this->code->size() - 1);
  }
  int before(const RegexPtr& p, int k) const { return switchOf(p, captureCodeF(this->code, k, this->slots)); }

  int with(const REps*) const override {
    return this->next;
  }
  int with(const RCharRange* x) const override {
    return emit(CaptureChar, this->next, -1, x->b, x->e);
  }
  int with(const RStar* x) const override {
    // another turn of the loop is preferred to leaving it
    int loop = emit(CaptureSplit, -1, this->next);
    int body = before(x->v, loop);
    (*this->code)[loop].a = body;
    return loop;
  }
  int with(const REither* x) const override {
    int lhs = before(x->lhs, this->next);
    int rhs = before(x->rhs, this->next);
    return emit(CaptureSplit, lhs, rhs);
  }
  int with(const RSeq* x) const override {
    return before(x->lhs, before(x->rhs, this->next));
  }
  int with(const RBind* x) const override {
    int slot  = this->slots->find(x->var)->second;
    int end   = emit(CaptureSave, slot + 1, this->next);
    int begin = before(x->def, end);
    return emit(CaptureSave, slot, begin);
  }
};

// what making capture tables may cost, for all the regexes of one column
// together: the determinization steps one DFA may take and the states one may
// have, for the reversed DFAs; and for the regexes that do without one (see
// makeCaptureTable), as many steps again and a bound on what their tables hold
struct CaptureDFATooLarge { };

static const size_t maxCaptureSimulationInts = 4000000;

struct CaptureBudget {
  size_t steps    = 0;
  size_t states   = 0;
  size_t simSteps = 0;
  size_t simInts  = 0;

  bool dfaSpent(const cc* c) const {
    return this->steps > maxDisambiguationSteps || this->states > c->regexMaxDFAStates();
  }
  void step(size_t n) {
    this->steps = expandedSizeF::satAdd(this->steps, n);
    if (this->steps > maxDisambiguationSteps) {
      throw CaptureDFATooLarge();
    }
  }
  void state(const cc* c) {
    if (++this->states > c->regexMaxDFAStates()) {
      throw CaptureDFATooLarge();
    }
  }
  void simStep(size_t n) {
    this->simSteps = expandedSizeF::satAdd(this->simSteps, n);
    if (this->simSteps > maxDisambiguationSteps) {
      throw std::runtime_error("regex is too complex to compile (finding its capture groups needs more than " + str::from(maxDisambiguationSteps) + " steps to prepare for)");
    }
  }
  void simTable(size_t ints) {
    this->simInts = expandedSizeF::satAdd(this->simInts, ints);
    if (this->simInts > maxCaptureSimulationInts) {
      throw std::runtime_error("regex is too complex to compile (finding its capture groups needs tables of more than " + str::from(maxCaptureSimulationInts) + " entries)");
    }
  }
};

// the instructions that can reach one of 'seeds' without consuming a character
// (and those themselves), in order
static std::vector<int> captureReaching(const std::vector<std::vector<int>>& epsPreds, const std::vector<int>& seeds, std::vector<bool>* in) {
  std::vector<int> r;
  for (int s : seeds) {
    if (!(*in)[s]) {
      (*in)[s] = true;
      r.push_back(s);
    }
  }
  for (size_t k = 0; k < r.size(); ++k) {
    for (int p : epsPreds[r[k]]) {
      if (!(*in)[p]) {
        (*in)[p] = true;
        r.push_back(p);
      }
    }
  }
  for (int s : r) {
    (*in)[s] = false;
  }
  std::sort(r.begin(), r.end());
  return r;
}

// the DFA of a regex reversed: a state is the set of instructions that the
// rest of the string can be matched from, and reading the character before
// goes to the set that can be matched from there
struct CaptureRState {
  std::vector<int> live;  // the character tests of the set
  std::vector<int> trans; // (lo, hi, next state) for each range of characters that leads anywhere
};
using CaptureRStates = std::vector<CaptureRState>;

static CaptureRStates makeCaptureDFA(const cc* c, const CaptureProgram& code, const std::vector<std::vector<int>>& epsPreds, const std::vector<std::vector<int>>& charPreds, CaptureBudget* budget) {
  CaptureRStates                  rstates;
  std::map<std::vector<int>, int> stateOf;
  std::vector<std::vector<int>>   pending;
  std::vector<bool>               in(code.size(), false);

  auto stateFor = [&](const std::vector<int>& seeds) -> int {
    std::vector<int> set = captureReaching(epsPreds, seeds, &in);
    budget->step(set.size());

    auto had = stateOf.find(set);
    if (had != stateOf.end()) {
      return had->second;
    }
    budget->state(c);
    budget->step(set.size());

    const int id = static_cast<int>(rstates.size());
    rstates.push_back(CaptureRState());
    for (int pc : set) {
      if (code[pc].op == CaptureChar) {
        rstates.back().live.push_back(pc);
      }
    }
    stateOf[set] = id;
    pending.push_back(set);
    return id;
  };

  stateFor(std::vector<int>(1, 0));
  for (size_t done = 0; done < pending.size(); ++done) {
    // (copied: making a state grows the list this one is in)
    const std::vector<int> set = pending[done];

    // the tests that lead into this set, and where the ranges they test begin and end
    std::vector<int> tests;
    std::set<int>    cuts;
    for (int pc : set) {
      for (int t : charPreds[pc]) {
        tests.push_back(t);
        cuts.insert(code[t].lo);
        cuts.insert(static_cast<int>(code[t].hi) + 1);
      }
    }
    budget->step(expandedSizeF::satAdd(set.size(), satMul(tests.size(), cuts.size())));

    std::vector<int> trans;
    for (auto cut = cuts.begin(); cut != cuts.end(); ++cut) {
      auto ncut = cut;
      ++ncut;
      if (ncut == cuts.end()) {
        break;
      }
      const int lo = *cut;
      const int hi = *ncut - 1;

      std::vector<int> seeds;
      for (int t : tests) {
        if (code[t].lo <= lo && hi <= code[t].hi) {
          seeds.push_back(t);
        }
      }
      if (seeds.empty()) {
        continue;
      }

      const int    to = stateFor(seeds);
      const size_t n  = trans.size();
      if (n >= 3 && trans[n - 1] == to && trans[n - 2] + 1 == lo) {
        trans[n - 2] = hi;
      } else {
        trans.push_back(lo);
        trans.push_back(hi);
        trans.push_back(to);
      }
    }
    budget->step(trans.size());
    rstates[done].trans = trans;
  }
  return rstates;
}

// lay out the capture tables of one regex (see CaptureTableHeader).
//
// The reversed DFA can be large where the regex's own is small: a field of a
// fixed width before a delimiter, '(?<a>.............),(?<b>.*)', is a state
// for each character read forward, and read backward a state for each set of
// places the ',' might have been -- 2^14 of them. Such a regex is not refused
// for that. Past what the column's regexes may spend on these DFAs between
// them, a regex gets tables to do the backward pass without one instead: for
// each character test, the tests that can come right before it, as a set, and
// for each byte the tests that take it, so that the set of tests that lead to
// a match is kept for each position as bits (regexCaptureSpansOf). That costs
// the string's length times the tests alive at once, rather than the string's
// length, which is why it is not what every regex gets.
static std::vector<int> makeCaptureTable(const cc* c, const RegexPtr& rgx, const str::seq& names, CaptureBudget* budget) {
  // the program, with the end of the regex first
  std::map<std::string, int> slots;
  for (size_t i = 0; i < names.size(); ++i) {
    slots[names[i]] = static_cast<int>(2 * i);
  }

  CaptureProgram code;
  code.push_back(CaptureInstr());
  const int entry = switchOf(rgx, captureCodeF(&code, 0, &slots));

  // its edges, backward
  std::vector<std::vector<int>> epsPreds(code.size());
  std::vector<std::vector<int>> charPreds(code.size());
  std::vector<int>              chars;
  for (size_t pc = 0; pc < code.size(); ++pc) {
    const CaptureInstr& i = code[pc];
    switch (i.op) {
    case CaptureChar:
      charPreds[i.a].push_back(static_cast<int>(pc));
      chars.push_back(static_cast<int>(pc));
      break;
    case CaptureSplit:
      epsPreds[i.a].push_back(static_cast<int>(pc));
      epsPreds[i.b].push_back(static_cast<int>(pc));
      break;
    case CaptureSave:
      epsPreds[i.b].push_back(static_cast<int>(pc));
      break;
    default:
      break;
    }
  }

  // the reversed DFA, if the column can still afford one. (What an attempt
  // took stays spent if it fails, so that a column of such regexes makes one
  // attempt's worth of them; the states it made are not kept, so not counted.)
  CaptureRStates rstates;
  bool           simulated = budget->dfaSpent(c);
  if (!simulated) {
    const size_t statesBefore = budget->states;
    try {
      budget->step(code.size());
      rstates = makeCaptureDFA(c, code, epsPreds, charPreds, budget);
    } catch (CaptureDFATooLarge&) {
      budget->states = statesBefore;
      rstates.clear();
      simulated = true;
    }
  }

  // all of it in one array
  std::vector<int> t(CaptureTableHeaderSize, 0);
  t[CaptureTableEntry]     = entry;
  t[CaptureTableSlots]     = static_cast<int>(2 * names.size());
  t[CaptureTableInstrs]    = static_cast<int>(code.size());
  t[CaptureTableSimulated] = simulated ? 1 : 0;
  t[CaptureTableChars]     = static_cast<int>(chars.size());

  t[CaptureTableProgram] = static_cast<int>(t.size());
  for (const auto& i : code) {
    t.push_back(i.op);
    t.push_back(i.a);
    t.push_back(i.b);
  }

  if (!simulated) {
    // (offsets are from the start of what they index, and there is one more of
    // them than there are states, so that each state's entries end where the
    // next one's begin)
    t[CaptureTableTransOffsets] = static_cast<int>(t.size());
    int off = 0;
    for (const auto& rs : rstates) {
      t.push_back(off);
      off += static_cast<int>(rs.trans.size());
    }
    t.push_back(off);

    t[CaptureTableTrans] = static_cast<int>(t.size());
    for (const auto& rs : rstates) {
      t.insert(t.end(), rs.trans.begin(), rs.trans.end());
    }

    t[CaptureTableLiveOffsets] = static_cast<int>(t.size());
    off = 0;
    for (const auto& rs : rstates) {
      t.push_back(off);
      off += static_cast<int>(rs.live.size());
    }
    t.push_back(off);

    t[CaptureTableLive] = static_cast<int>(t.size());
    for (const auto& rs : rstates) {
      t.insert(t.end(), rs.live.begin(), rs.live.end());
    }
  } else {
    // the character tests are numbered, and a set of them is a bit for each,
    // 32 to an int
    const size_t k     = chars.size();
    const size_t words = (k + 31) / 32;
    budget->simTable(expandedSizeF::satAdd(code.size(), satMul(words, k + 1 + 256)));
    budget->simStep(satMul(k + 1, code.size()));

    std::vector<int> charIndex(code.size(), -1);
    for (size_t i = 0; i < k; ++i) {
      charIndex[chars[i]] = static_cast<int>(i);
    }
    auto setBit = [words](std::vector<int>* out, size_t row, size_t bit) {
      uint32_t w = static_cast<uint32_t>((*out)[(row * words) + (bit / 32)]);
      w |= (static_cast<uint32_t>(1) << (bit % 32));
      (*out)[(row * words) + (bit / 32)] = static_cast<int>(w);
    };

    t[CaptureTableCharIndex] = static_cast<int>(t.size());
    t.insert(t.end(), charIndex.begin(), charIndex.end());

    // for each test, and last for the end of the regex: the tests that can be
    // taken right before it
    std::vector<int>  preds((k + 1) * words, 0);
    std::vector<bool> in(code.size(), false);
    for (size_t i = 0; i <= k; ++i) {
      const int to = (i < k) ? chars[i] : 0;
      for (int pc : captureReaching(epsPreds, std::vector<int>(1, to), &in)) {
        for (int before : charPreds[pc]) {
          setBit(&preds, i, static_cast<size_t>(charIndex[before]));
        }
      }
    }
    t[CaptureTablePreds] = static_cast<int>(t.size());
    t.insert(t.end(), preds.begin(), preds.end());

    // for each byte, the tests that take it
    std::vector<int> bytes(256 * words, 0);
    for (size_t i = 0; i < k; ++i) {
      for (size_t b = code[chars[i]].lo; b <= code[chars[i]].hi; ++b) {
        setBit(&bytes, b, i);
      }
    }
    t[CaptureTableByteSets] = static_cast<int>(t.size());
    t.insert(t.end(), bytes.begin(), bytes.end());
  }
  return t;
}

// make the capture tables of a regex and bind them in the compiler
static CaptureTable bindCaptureTable(cc* c, const RegexPtr& rgx, const str::seq& names, CaptureBudget* budget) {
  const std::vector<int> t = makeCaptureTable(c, rgx, names, budget);

  array<int>* bound = c->makeArray<int>(t.size());
  std::copy(t.begin(), t.end(), bound->data);

  CaptureTable r;
  r.name      = ".regexCaptures." + freshName();
  r.simulated = t[CaptureTableSimulated] != 0;
  c->bind(r.name, bound);
  return r;
}

/**************************
 * make a function to determine which among the input regexes here a later string matches
 **************************/
// an encoding of a regex that two regexes share only if they are the same
// regex: every node is tagged, and every name is length-prefixed, so the
// encodings of different trees cannot run together. (show() is not that: it
// prints characters raw, so 'a|b' and the three literals a, |, b look alike.)
struct regexKeyF : public switchRegex<UnitV> {
  std::string* out;
  explicit regexKeyF(std::string* out) : out(out) { }

  UnitV with(const REps*) const override { *this->out += "e;"; return unitv; }
  UnitV with(const RCharRange* x) const override {
    *this->out += "r" + str::from(static_cast<int>(x->b)) + "," + str::from(static_cast<int>(x->e)) + ";";
    return unitv;
  }
  UnitV with(const RStar* x) const override {
    *this->out += "*(";
    switchOf(x->v, *this);
    *this->out += ")";
    return unitv;
  }
  UnitV with(const REither* x) const override {
    *this->out += "|(";
    switchOf(x->lhs, *this);
    *this->out += ",";
    switchOf(x->rhs, *this);
    *this->out += ")";
    return unitv;
  }
  UnitV with(const RSeq* x) const override {
    *this->out += ".(";
    switchOf(x->lhs, *this);
    *this->out += ",";
    switchOf(x->rhs, *this);
    *this->out += ")";
    return unitv;
  }
  UnitV with(const RBind* x) const override {
    *this->out += "b" + str::from(x->var.size()) + ":" + x->var + "(";
    switchOf(x->def, *this);
    *this->out += ")";
    return unitv;
  }
};

std::string regexKey(const RegexPtr& r) {
  std::string k;
  switchOf(r, regexKeyF(&k));
  return k;
}

std::string regexFnKey(const Regexes& regexes) {
  std::string k;
  for (const auto& r : regexes) {
    k += regexKey(r);
    k += "\n";
  }
  return k;
}

// the DFA that a column of regexes is matched by (each already passed by
// rejectOversizedRegex), and which regexes each of its results stands for
static DFA regexDFA(cc* c, const Regexes& regexes, RStates* rstates) {
  // our NFA will non-deterministically jump to every possible start state
  NFA nfa;
  nfa.resize(1);
  for (size_t i = 0; i < regexes.size(); ++i) {
    auto s = accumRegex(regexes[i], i, &nfa);
    nfa[0].eps.insert(s);
  }

  // now map this NFA to a DFA
  DFA dfa;
  RStates fstates;
  disambiguate(c, nfa, &dfa, &fstates);

  // make all char ranges compact and minimize the results to avoid redundant work in the caller
  mergeCharRangesAndEqResults(&dfa, fstates, rstates);

  // in case of blowup, minimize the size of this DFA
  return removeEquivStates(dfa, findEquivStates(dfa));
}

RegexDFATable regexDFATableOf(cc* c, const Regexes& regexes) {
  for (const auto& r : regexes) {
    rejectOversizedRegex(r);
  }
  RStates rstates;
  const DFA dfa = regexDFA(c, regexes, &rstates);

  RegexDFATable table(dfa.size());
  for (size_t s = 0; s < dfa.size(); ++s) {
    for (const auto& t : dfa[s].chars.mapping()) {
      table[s].transitions.push_back(std::make_pair(t.first, static_cast<uint32_t>(t.second)));
    }
    table[s].acc = dfa[s].acc == nullResult ? -1 : static_cast<int>(dfa[s].acc);
  }
  return table;
}

CRegexes makeRegexFn(cc* c, const Regexes& regexes, const LexicalAnnotation& rootLA) {
  CRegexes result;

  // reject a regex whose tree is too large before anything walks it: every pass
  // below (the capture groups' bindingNames, the cache key, the NFA build) is
  // linear in the unshared tree size, which a quantified group can blow up far
  // past the term count. Checked here, once, ahead of the first of those walks.
  for (const auto& r : regexes) {
    rejectOversizedRegex(r);
  }

  // save capturing-group settings
  for (size_t i = 0; i < regexes.size(); ++i) {
    result.captureVarsAt[i] = bindingNames(regexes[i]);
  }

  // if these regexes have been compiled into this compiler before, the
  // function, the result mapping and the capture tables made then serve now:
  // the function is pure in its input and the rest are properties of the
  // regexes, so none of it depends on where the match that uses them is.
  // (The binding names are recomputed because they are cheap.)
  const std::string key = regexFnKey(regexes);
  auto cached = c->regexFnCache.find(key);
  if (cached != c->regexFnCache.end()) {
    result.fname          = cached->second.fname;
    result.rstates        = cached->second.rstates;
    result.captureTableAt = cached->second.captureTableAt;
    return result;
  }

  // the DFA of these regexes, minimized
  const DFA dfa = regexDFA(c, regexes, &result.rstates);

  // translate this DFA to a function
  std::string fname = ".regex." + freshName();
  makeDFAFunc(c, fname, dfa, rootLA);

  // and that's the function that the outer match logic should use
  result.fname = fname;

  // the regexes that capture anything each get the tables their groups are
  // found with
  CaptureBudget captureBudget;
  for (size_t i = 0; i < regexes.size(); ++i) {
    const str::seq& names = result.captureVarsAt[i];
    if (!names.empty()) {
      result.captureTableAt[i] = bindCaptureTable(c, regexes[i], names, &captureBudget);
    }
  }

  // remember all of that for the next match on these regexes
  CRegexes& kept = c->regexFnCache[key];
  kept.fname          = result.fname;
  kept.rstates        = result.rstates;
  kept.captureTableAt = result.captureTableAt;
  return result;
}

/**************************
 * produce code to find the capture groups of a regex in a string that matched it, and load each into a variable
 **************************/
CVarDefs unpackCaptureVars(const std::string& strVar, const std::string& arrayVar, const std::string& spansVar, const CRegexes& crgxs, size_t regex, const LexicalAnnotation& rootLA, const std::string& varPrefix) {
  CVarDefs result;
  auto cvars = crgxs.captureVarsAt.find(regex);
  auto table = crgxs.captureTableAt.find(regex);
  if (cvars == crgxs.captureVarsAt.end() || cvars->second.empty() || table == crgxs.captureTableAt.end()) return result;

  ExprPtr tbl = var(table->second.name, rootLA);
  ExprPtr len = fncall(var("size", rootLA), list(var(arrayVar, rootLA)), rootLA);

  if (table->second.simulated) {
    // SPANS = regexCaptureSpansOf(T, regexCaptureChars(cs, 0, size(cs), newArray(size(cs))))
    // (the array is not filled with zeros first: regexCaptureChars writes each
    // of its size(cs) elements before it returns it, which is proved of this
    // call in lean/HobbesCore/FillCaptureChars.lean)
    result.push_back(CVarDef(spansVar,
      fncall(
        var("regexCaptureSpansOf", rootLA),
        list(
          tbl,
          fncall(
            var("regexCaptureChars", rootLA),
            list(
              var(arrayVar, rootLA),
              constant(static_cast<long>(0), rootLA),
              len,
              assume(fncall(var("newArray", rootLA), list(len), rootLA), arrayty(primty("char")), rootLA)
            ),
            rootLA
          )
        ),
        rootLA
      )
    ));
  } else {
  // SPANS = regexCaptureSpans(T, regexCaptureTrace(cs, size(cs), 0, T, newArrayZ(size(cs)+1)))
  result.push_back(CVarDef(spansVar,
    fncall(
      var("regexCaptureSpans", rootLA),
      list(
        tbl,
        fncall(
          var("regexCaptureTrace", rootLA),
          list(
            var(arrayVar, rootLA),
            len,
            constant(static_cast<int>(0), rootLA),
            tbl,
            assume(
              fncall(var("newArrayZ", rootLA), list(fncall(var("ladd", rootLA), list(len, constant(static_cast<long>(1), rootLA)), rootLA)), rootLA),
              arrayty(primty("int")),
              rootLA
            )
          ),
          rootLA
        )
      ),
      rootLA
    )
  ));
  }

  for (size_t k = 0; k < cvars->second.size(); ++k) {
    const std::string& vn = cvars->second[k];
    result.push_back(CVarDef(varPrefix + vn,
      fncall(
        var("slice", rootLA),
        list(
          var(strVar, rootLA),
          fncall(var("element", rootLA), list(var(spansVar, rootLA), constant(static_cast<long>(2 * k),     rootLA)), rootLA),
          fncall(var("element", rootLA), list(var(spansVar, rootLA), constant(static_cast<long>(2 * k + 1), rootLA)), rootLA)
        ),
        rootLA
      )
    ));
  }
  return result;
}

}
