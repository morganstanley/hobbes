
#include <hobbes/parse/parser.H>
#include <hobbes/parse/lalr.H>
#include <hobbes/eval/cc.H>
#include <hobbes/lang/pat/pattern.H>

// useful for debugging generated expressions
#include <hobbes/lang/pat/print.H>
#include <memory>
#include <vector>

namespace hobbes {

// convert a user-defined parser definition to a CFG that can be used to derive LR parse tables
terminals extractGrammarRule(const ParseRule::Bindings& bs) {
  terminals r;
  for (const auto& b : bs) {
    r.push_back(b.second);
  }
  return r;
}

grammar extractGrammar(const Parser& p) {
  grammar g;
  for (const auto& r : p) {
    g[r.symbol].push_back(extractGrammarRule(r.bindings));
  }
  return g;
}

std::string constructorName(terminal* t) {
  std::ostringstream ss;
  t->show(ss);
  return ss.str();
}

// differentiate terminals and non-terminals, map rules to corresponding expressions
struct ParserEvalInfo {
  cc*               c;
  LexicalAnnotation la;
  MonoTypePtr       arrty;

  parserdef   pdef;
  lrtable     table;

  using ReduceExprs = std::map<terminal *, Exprs>;
  ReduceExprs reduceExprs;

  // the type of a parse stack's values, with a case for each nonterminal (see parseVariant)
  MonoTypePtr variantTy;

  // the parse stack depth at each state (see parseDepth)
  std::vector<size_t> depths;
};

// Each state becomes a function taking the values on the parse stack below
// it as arguments, so the code generated for a grammar grows with the sum of
// its states' stack depths rather than with the number of states. That is
// quadratic in the length of a rule: every character of a string literal is
// a terminal of its own, and a rule of n of them has n states of depths
// 1..n. A rule with a literal of a few thousand characters -- a few KB of
// `parse {}` source, read by readExpr before anything is type checked --
// generated some 3GB of expression (OSS-Fuzz 566458274), at about 1.2KB of
// memory per unit of this sum. So it is bounded before any code is made.
//
// The sum is counted as the LR(0) states are made, and they stop being made
// once it is past the limit, ahead of the LALR(1) lookahead and table (whose
// cost grows with the same states). The depths are kept, as code is made for
// each state's transitions from them.
static std::string parserTooLarge(const std::string& why, const char* limit, bool together) {
  return std::string("grammar is too large to generate a parser for (") +
         (together ? "with the grammars read before it, " : "") + why + "; see cc::" + limit + ")";
}
static std::string parserTooLarge(cc* c) {
  return parserTooLarge("its states' stack depths sum to more than " + str::from(c->parserMaxStackDepthSum()), "parserMaxStackDepthSum", false);
}

// The stack depth sum doesn't bound the LR(0) parser itself, though: a state
// holds an item for each rule of each nonterminal it can expect next, so M
// rules S -> b_i A over N rules A -> x_j make M states of N items each, with
// a stack depth sum of only about 3M+N. The parser's items are bounded too.
//
// Nor do those two bound its lookahead, a set of terminals for each of its
// transitions and completed items, merged along each edge of the lookahead
// relations: a grammar within both bounds can make that gigabytes, or
// minutes. The steps taken to find it (each terminal copied or merged, each
// step along a rule and each edge of the relations) are bounded too.
static std::string parserTooLarge(cc* c, const parser_too_large& e, bool together) {
  switch (e.which()) {
  case parser_too_large::limit::items:
    return parserTooLarge("its LR(0) states hold more than " + str::from(c->parserMaxItems()) + " items", "parserMaxItems", together);
  case parser_too_large::limit::lookahead:
    return parserTooLarge("its lookahead takes more than " + str::from(c->parserMaxLookahead()) + " steps", "parserMaxLookahead", together);
  default:
    return parserTooLarge(c);
  }
}

static void checkParserSize(cc* c, ParserEvalInfo* pei, const LexicalAnnotation& la) {
  size_t depthSum = 0;
  pei->depths.clear();
  for (const auto& sd : pei->pdef.state_defs) {
    if (sd.first != pei->depths.size() || sd.second.empty()) {
      throw std::runtime_error("Internal error, can't find depth for invalid state #" + str::from(sd.first));
    }
    size_t d = 0;
    for (const auto& itm : sd.second) {
      d = std::max<size_t>(d, itm.p);
    }
    pei->depths.push_back(d);
    depthSum += d;
    if (depthSum > c->parserMaxStackDepthSum()) {
      throw annotated_error(la, parserTooLarge(c));
    }
  }
}

// The stack depth sum counts a state's stack once, which is what the code
// for it comes to when the state has one way on, as a state inside a string
// literal has. But the code is made from the table, an entry at a time, and
// a state has an entry for each terminal and nonterminal it can go on by:
//
//  * a shift or a goto passes the stack of the state it enters, and of the
//    state it leaves too if that one has gotos (it then goes through the
//    state's output function), so 440 symbols X in a row, where X is one of
//    90 characters, pass 8.7 million stack values where the depth sum counts
//    97,000 -- 1.5KB of source that took gigabytes to read;
//
//  * a reduction holds its rule's reduce expression, once for each terminal
//    the rule can be reduced before in each state where it can be, and the
//    reader copies the parser that comes back. A reduce expression can be
//    large, and it can be a `parse {}` block in turn: a rule reduced before 8
//    characters, nested in itself 6 deep, is 560 bytes of source and 8^6
//    copies of the innermost parser.
//
// So the expression that will be generated is measured from the table,
// before any of it is made, in the nodes it will have: the stack values each
// entry passes, the nodes of each reduce expression where it is held, and a
// fixed number for each state and entry (below), which are what the generator
// and the match compiler were counted to make of them on grammars of each
// shape: long literals, and wide and deep rows of shifts, of gotos and of
// reductions. The measure is within 2% of the nodes generated for most of
// those, and up to a third under where a state has more than a few dozen
// gotos: the match compiler folds the rows of a large match into functions,
// which are passed the stack again (so it can be under by half, at most).
//
// The bound is on what one read generates, not on one grammar (see
// ParserSizeScope, below). The README's calculator comes to 6,600 nodes, and
// the largest grammar that the tests accepted before there was this bound to
// 29,000 (a literal of 200 characters; one of 400, near the stack depth
// bound, comes to 98,000; a 15-line grammar for JSON-like text, with a 90-way
// alternative for the characters of a string, to 111,000). The default of
// 4,000,000 is set for a module that defines a few dozen grammars of that
// size, about 35 of them. At it the parsers of a read hold about 720MB by the
// count (a node of a parser that has been read holds 165 to 185 bytes) and
// take five to seven seconds to generate: forty literals of 400 characters,
// 3.9 million nodes, were read in 6.5s and one grammar of 400 x 42 in 5.3s.
static const size_t parserStateSize  = 25; // a state's input function: its test for the end of input and its failure row
static const size_t parserShiftSize  = 20; // a shift entry's match row and call, without the stack values it passes
static const size_t parserGotoSize   = 45; // a goto entry's match row, guard and calls, without the stack values it passes
static const size_t parserReduceSize = 10; // a reduce entry's match row and the value it makes, without its reduce expression

// the nodes of an expression as a copy of it has them (a sub-expression
// reached along two paths is two), counted no further than a limit
static size_t copiedSize(const ExprPtr& e, size_t limit) {
  size_t n = 0;
  Exprs  es = list(e);
  while (!es.empty() && n <= limit) {
    const ExprPtr x = es.back();
    es.pop_back();
    if (x) {
      ++n;
      for (const auto& sx : subExprs(x)) {
        es.push_back(sx);
      }
    }
  }
  return n;
}

// what is left of a limit that `used` has been counted against
static size_t leftOf(size_t limit, size_t used) {
  return used < limit ? limit - used : 0;
}

ExprPtr evalExpr(const ParserEvalInfo& pei, terminal* s, size_t rule);
bool needsOutputFunction(const ParserEvalInfo& pei, size_t i);
size_t parseDepth(const ParserEvalInfo& pei, size_t i);

// the size of the expression that makeParserStates will generate for a table,
// added to what has been `used`, or an error once that is past the limit
static size_t checkParserExprSize(cc* c, const ParserEvalInfo& pei, size_t used, bool together, const LexicalAnnotation& la) {
  const size_t limit = c->parserMaxExprSize();
  size_t       n     = used;

  auto count = [&](size_t k) {
    n = (k > static_cast<size_t>(-1) - n) ? static_cast<size_t>(-1) : (n + k);
    if (n > limit) {
      throw annotated_error(la, parserTooLarge("the expression generated for it has more than " + str::from(limit) + " nodes", "parserMaxExprSize", together));
    }
  };

  // a rule's reduce expression is measured once, and no further than what is left of the limit
  std::map<std::pair<terminal*, size_t>, size_t> reduceSizes;

  for (size_t i = 0; i < pei.table.size(); ++i) {
    const bool out = needsOutputFunction(pei, i);

    count(parserStateSize);
    for (const auto& te : pei.table[i]) {
      const action& act = te.second;

      if (act.isGoTo()) {
        count(parserGotoSize);
        count(parseDepth(pei, i) + parseDepth(pei, act.goToState()));
      } else if (act.isShift()) {
        count(parserShiftSize);
        count((out ? parseDepth(pei, i) : 0) + parseDepth(pei, act.shiftState()));
      } else if (act.isReduce()) {
        const auto by = std::make_pair(act.reduceSym(), static_cast<size_t>(act.reduceRule()));
        auto       rs = reduceSizes.find(by);
        if (rs == reduceSizes.end()) {
          rs = reduceSizes.insert(std::make_pair(by, copiedSize(evalExpr(pei, by.first, by.second), leftOf(limit, n)))).first;
        }
        count(parserReduceSize);
        count(rs->second);
      }
    }
  }
  return n;
}

// None of these bounds is on one grammar alone, as each of them was at first:
// a read can hold any number of `parse {}` blocks, and one that passes costs
// what it costs however many came before it. 60 copies of a grammar just
// inside the stack depth bound, 28KB of source in one array, took 2GB and 13
// seconds to read, and a block's time to find its lookahead adds up the same
// way. So the items, the lookahead steps and the generated expression's size
// are counted over all of the grammars of a read together (the stack depth
// sum is not: it stands in for the expression's size, early, for one
// grammar). The reader opens the scope that holds the totals around each
// read (ParseScope, in read/parser.C), which makes this a bound on a read
// and not on a cc: the memory is the caller's to release when a read is done
// with, and a compiler that reads small grammars for as long as it lives is
// never refused for the ones it read before. A parser made outside of any
// read is counted alone.
static thread_local ParserSizeScope::Size* parserSizeTotal = nullptr;

// (see abandonThreadWork, in lang/threadwork.H)
void abandonParserWork(AbandonedThreadWork* was) {
  was->parserSize = parserSizeTotal != nullptr;
  parserSizeTotal = nullptr;
}

ParserSizeScope::ParserSizeScope() : outermost(parserSizeTotal == nullptr) {
  if (this->outermost) {
    parserSizeTotal = &this->size;
  }
}

ParserSizeScope::~ParserSizeScope() {
  if (this->outermost) {
    parserSizeTotal = nullptr;
  }
}

static MonoTypePtr makeParseVariant(const ParserEvalInfo& pei);

void prepareEvalInfo(cc* c, const Parser& p, terminal* root, const precedence& prec, ParserEvalInfo* pei, const LexicalAnnotation& la) {
  pei->c     = c;
  pei->la    = la;
  pei->arrty = freshTypeVar();

  // remember reduce expressions (translating bound names to canonical names)
  //
  // a reduce expression comes straight from a `parse` block's grammar action,
  // mid-parse, and the substitution below walks all of it -- so it is bounded
  // here first, as the parser bounds what it returns (see lang/expr.H)
  for (const ParseRule& pr : p) {
    checkNestingDepth(pr.reducer);

    VarMapping vm;
    for (size_t i = 0; i < pr.bindings.size(); ++i) {
      if (pr.bindings[i].first != "_") {
        vm[pr.bindings[i].first] = var(".v" + str::from(i), la);
      }
    }
    pei->reduceExprs[pr.symbol].push_back(substitute(vm, pr.reducer));
  }

  // compile an LALR(1) parser and table from this parser definition
  //   (bounding its size first, from its LR(0) states, before the more costly steps that follow,
  //    and the size of the code for its table before any of that is made; each on top of what
  //    the grammars read before this one have used)
  ParserSizeScope::Size  alone;
  ParserSizeScope::Size* total    = parserSizeTotal != nullptr ? parserSizeTotal : &alone;
  const bool             together = total->expr != 0 || total->items != 0 || total->lookahead != 0;

  parserlimits limits;
  limits.maxStackDepthSum = c->parserMaxStackDepthSum();
  limits.maxItems         = leftOf(c->parserMaxItems(),     total->items);
  limits.maxLookahead     = leftOf(c->parserMaxLookahead(), total->lookahead);
  try {
    pei->pdef = lr0parser(extractGrammar(p), root, limits);
    checkParserSize(c, pei, la);
    for (const auto& sd : pei->pdef.state_defs) {
      total->items += sd.second.size();
    }

    size_t steps = 0;
    lalr1lookahead(&pei->pdef, limits, &steps);
    total->lookahead += steps;
  } catch (const parser_too_large& e) {
    throw annotated_error(la, parserTooLarge(c, e, together));
  }
  pei->table = lalrTable(pei->pdef, prec);
  total->expr = checkParserExprSize(c, *pei, total->expr, together, la);
  pei->variantTy = makeParseVariant(*pei);
}

ExprPtr evalExpr(const ParserEvalInfo& pei, terminal* s, size_t rule) {
  auto re = pei.reduceExprs.find(s);
  if (re == pei.reduceExprs.end() || rule >= re->second.size()) {
    throw std::runtime_error("Internal error, reduce expr doesn't exist for " + constructorName(s) + "/" + str::from(rule));
  } else {
    return re->second[rule];
  }
}

// every reduction states this type, and it has a case for each nonterminal,
// so it is made once for a parser (making it for each reduction took time
// quadratic in the number of nonterminals)
static MonoTypePtr makeParseVariant(const ParserEvalInfo& pei) {
  Variant::Members ms;
  ms.push_back(Variant::Member(".failure", primty("unit"), 0));
  ms.push_back(Variant::Member(".success", TVar::make("..r"), 1));
  size_t i = 2;
  for (const auto& re : pei.reduceExprs) {
    ms.push_back(Variant::Member(constructorName(re.first), TVar::make("." + constructorName(re.first)), i++));
  }
  return MonoTypePtr(Variant::make(ms));
}

MonoTypePtr parseVariant(const ParserEvalInfo& pei) {
  return pei.variantTy;
}

MonoTypePtr parseResultType(const ParserEvalInfo&) {
  Variant::Members ms;
  ms.push_back(Variant::Member(".f0", primty("unit"), 0));
  ms.push_back(Variant::Member(".f1", TVar::make("..r"), 1));
  return MonoTypePtr(Variant::make(ms));
}

ExprPtr lengthOf(const ExprPtr& arr, const LexicalAnnotation& la) {
  return fncall(var("size", la), list(arr), la);
}

ExprPtr elementOf(const ExprPtr& arr, const ExprPtr& i, const LexicalAnnotation& la) {
  return fncall(var("element", la), list(arr, i), la);
}

size_t stateCount(const ParserEvalInfo& pei) {
  return pei.table.size();
}

bool isNonTerminal(const ParserEvalInfo& pei, terminal* t) {
  return pei.pdef.g.find(t) != pei.pdef.g.end();
}

bool needsOutputFunction(const ParserEvalInfo& pei, size_t i) {
  for (const auto& td : pei.table[i]) {
    if (td.second.isGoTo()) {
      return true;
    }
  }
  return false;
}

str::seq varNames(size_t n) {
  str::seq r;
  for (size_t i = 0; i < n; ++i) {
    r.push_back(".v" + str::from(i));
  }
  return r;
}

size_t parseDepth(const ParserEvalInfo& pei, size_t i) {
  if (i >= pei.depths.size()) {
    throw std::runtime_error("Internal error, can't find depth for invalid state #" + str::from(i));
  } else {
    return pei.depths[i];
  }
}

str::seq shiftVarNames(const ParserEvalInfo& pei, size_t fromS, size_t toS) {
  str::seq r;
  size_t m = parseDepth(pei, fromS) + 1;
  size_t n = parseDepth(pei, toS);
  for (size_t i = 0; i < n ;++i) {
    r.push_back(".v" + str::from((m - n) + i));
  }
  return r;
}

ExprPtr parseFailure(const ParserEvalInfo& pei, size_t) {
  return assume(ExprPtr(new MkVariant(".failure", mktunit(pei.la), pei.la)), parseVariant(pei), pei.la);
}

// generate local function definitions for each parser state
ExprPtr makeOutputParserState(const ParserEvalInfo& pei, size_t i) {
  PatternRows prs;
  for (const auto& sp : pei.table[i]) {
    if (isNonTerminal(pei, sp.first)) {
      if (!sp.second.isGoTo()) {
        throw std::runtime_error("Internal error, non-goto non-terminal transition");
      }
      size_t j = sp.second.goToState();

      // |S=(i, vN)| -> sIo(arr, i, v0..vN, sJi(arr, i, v0..vN))
      prs.push_back(PatternRow(
        list(PatternPtr(
          new MatchVariant(
            constructorName(sp.first),
            PatternPtr(
              new MatchRecord(
                list(
                  MatchRecord::Field(".f0", PatternPtr(new MatchAny(".i", pei.la))),
                  MatchRecord::Field(".f1", PatternPtr(new MatchAny(".sdp", pei.la))),
                  MatchRecord::Field(".f2", PatternPtr(new MatchAny(".v" + str::from(parseDepth(pei, i)), pei.la)))
                ),
                pei.la
              )
            ),
            pei.la
          )
        )),

        fncall(var("ieq", pei.la), list(var(".sd", pei.la), var(".sdp", pei.la)), pei.la),

        fncall(
          var(".s" + str::from(i) + "o", pei.la),
          append(
            vars(append(str::strings(".arr", ".sd"), varNames(parseDepth(pei, i))), pei.la),
            list(fncall(var(".s" + str::from(j) + "i", pei.la), append(vars(str::strings(".arr", ".i"), pei.la), append(list(fncall(var("iadd", pei.la), list(var(".sd", pei.la), constant(static_cast<int>(1), pei.la)), pei.la)), vars(shiftVarNames(pei, i, j), pei.la))), pei.la))
          ),
          pei.la
        )
      ));
    }
  }
  prs.push_back(PatternRow(list(PatternPtr(new MatchAny("z", pei.la))), var("z", pei.la)));

  // \a i v0..vi r.match r with | |S0=(j, vi+1)| -> ... | _ -> fail
  return
    fn(append(str::strings(".arr", ".sd"), append(varNames(parseDepth(pei, i)), str::strings(".x"))),
      compileMatch(pei.c, list(var(".x", pei.la)), prs, pei.la),
      pei.la
    );
}

ExprPtr makeReduction(const ParserEvalInfo& pei, size_t i, terminal* sym, size_t rule) {
  return
    assume(
      ExprPtr(
        new MkVariant(
          constructorName(sym),
          ExprPtr(new MkRecord(
            list(
              MkRecord::FieldDef(".f0", var(".i", pei.la)),
              MkRecord::FieldDef(".f1", fncall(var("isub", pei.la), list(var(".sd", pei.la), constant(static_cast<int>(parseDepth(pei, i)), pei.la)), pei.la)),
              MkRecord::FieldDef(".f2", evalExpr(pei, sym, rule))
            ),
            pei.la
          )),
          pei.la
      )),
      parseVariant(pei),
      pei.la
    );
}

ExprPtr doAction(const ParserEvalInfo& pei, size_t i, const action& act) {
  if (act.isShift()) {
    // S -> E0 ... Ei #Ei+1 ... EN to S -> E0 ... Ei Ei+1 #... EN
    // becomes:
    // let
    //   j = i+1;
    //   sd' = sd+1
    // in
    //   sIo(arr, sd, v0..vN, sSi(arr, j, sd', v0..vN))
    ExprPtr shiftExpr =
      let(".j", fncall(var("ladd", pei.la), list(var(".i", pei.la), constant(static_cast<size_t>(1), pei.la)), pei.la),
        let(".sdp", fncall(var("iadd", pei.la), list(var(".sd", pei.la), constant(static_cast<int>(1), pei.la)), pei.la),
          fncall(var(".s" + str::from(act.shiftState()) + "i", pei.la), vars(append(str::strings(".arr", ".j", ".sdp"), shiftVarNames(pei, i, act.shiftState())), pei.la), pei.la),
          pei.la
        ),
        pei.la
      );

    if (needsOutputFunction(pei, i)) {
      return fncall(var(".s" + str::from(i) + "o", pei.la), append(vars(append(str::strings(".arr", ".sd"), varNames(parseDepth(pei, i))), pei.la), list(shiftExpr)), pei.la);
    } else {
      return shiftExpr;
    }
  } else if (act.isReduce()) {
    // S -> E0 E1 ... EN#
    // becomes:
    // |S=f(E0, E1, ..., EN)|
    return makeReduction(pei, i, act.reduceSym(), act.reduceRule());
  } else if (act.isAccept()) {
    // S -> E $#
    // becomes:
    // E
    return assume(ExprPtr(new MkVariant(".success", var(".v0", pei.la), pei.la)), parseVariant(pei), pei.la);
  } else {
    throw std::runtime_error("Internal error, can't perform unexpected parse action");
  }
}

ExprPtr makeInputParserState(const ParserEvalInfo& pei, size_t i) {
  const action* eofAct = nullptr;
  PatternRows prs;
  for (const auto& sp : pei.table[i]) {
    if (sp.first == endOfFile::value()) {
      eofAct = &sp.second;
    } else if (!isNonTerminal(pei, sp.first)) {
      prs.push_back(PatternRow(list(sp.first->matchPattern()), let(".v" + str::from(parseDepth(pei, i)), sp.first->matchRefExpr(), doAction(pei, i, sp.second), pei.la)));
    }
  }
  prs.push_back(PatternRow(list(PatternPtr(new MatchAny("_", pei.la))), parseFailure(pei, i)));

  // \a i sd ... match arr[i] with | $ -> ... | c0 -> ... | _ -> fail
  return
    fn(append(str::strings(".arr", ".i", ".sd"), varNames(parseDepth(pei, i))),
      // if (i == size(arr)) then eval-$ else eval-char
      fncall(var("if", pei.la), list(fncall(var("leq", pei.la), list(var(".i", pei.la), lengthOf(assume(var(".arr", pei.la), pei.arrty, pei.la), pei.la)), pei.la),
        eofAct != nullptr ? doAction(pei, i, *eofAct) : parseFailure(pei, i),
        compileMatch(pei.c, list(elementOf(var(".arr", pei.la), var(".i", pei.la), pei.la)), prs, pei.la)
      ), pei.la),
      pei.la
    );
}

LetRec::Bindings makeParserStates(const ParserEvalInfo& pei) {
  LetRec::Bindings bs;
  for (size_t i = 0; i < stateCount(pei); ++i) {
    if (needsOutputFunction(pei, i)) {
      bs.push_back(LetRec::Binding(".s" + str::from(i) + "o", makeOutputParserState(pei, i)));
    }
    bs.push_back(LetRec::Binding(".s" + str::from(i) + "i", makeInputParserState(pei, i)));
  }
  return bs;
}

// generate parser code from a parser definition
ExprPtr makeParser(cc* c, const Parser& p, terminal* root, const precedence& prec, const LexicalAnnotation& la) {
  // first we need to derive the LALR(1) parse table
  // and derive secondary indexes for producing expressions for this table
  ParserEvalInfo pei;
  prepareEvalInfo(c, p, root, prec, &pei, la);

  // then we translate the parse table to an equivalent expression
  LetRec::Bindings sbs = makeParserStates(pei);

  // and a parser is just a function that takes a terminal array and evaluates the parse table expression
  ExprPtr e(
    new LetRec(sbs,
      compileMatch(
        pei.c,
        list(fncall(var(".s0o", la), list(var(".arr", la), constant(static_cast<int>(0), la), fncall(var(".s0i", la), list(assume(var(".arr", la), pei.arrty, la), constant(static_cast<size_t>(0), la), constant(static_cast<int>(0), la)), la)), la)),
        list(
          PatternRow(list(PatternPtr(new MatchVariant(".success", PatternPtr(new MatchAny("r", la)), la))), assume(ExprPtr(new MkVariant(".f1", ExprPtr(new Var("r", la)), la)), parseResultType(pei), la)),
          PatternRow(list(PatternPtr(new MatchAny("_", la))), assume(ExprPtr(new MkVariant(".f0", ExprPtr(new Unit(la)), la)), parseResultType(pei), la))
        ),
        pei.la
      ),
      pei.la
    )
  );

  return
    assume(
      fn(str::strings(".arr"), e, la),
      qualtype(list(std::make_shared<Constraint>("Array", list(pei.arrty, primty("char")))), functy(list(pei.arrty), parseResultType(pei))),
      la
    );
}

ExprPtr makeParser(cc* c, const Parser& p, const precedence& prec, const LexicalAnnotation& la) {
  if (!p.empty()) {
    return makeParser(c, p, p[0].symbol, prec, la);
  } else {
    throw std::runtime_error("Internal error, cannot produce parser from empty definition");
  }
}

void show(std::ostream& out, const Parser& p) {
  for (const auto& pr : p) {
    out << show(pr.symbol) << " ->";
    for (const auto& bv : pr.bindings) {
      out << " ";
      if (bv.first != "_") {
        out << bv.first << ":";
      }
      out << show(bv.second);
    }
    out << " { " << show(pr.reducer) << " }";
    out << std::endl;
  }
}

}

