/*
 * parser : a module for deriving code to parse context-free grammars
 */

#ifndef HOBBES_PARSE_PARSER_HPP_INCLUDED
#define HOBBES_PARSE_PARSER_HPP_INCLUDED

#include <hobbes/parse/terminal.H>
#include <hobbes/lang/expr.H>
#include <hobbes/util/lannotation.H>
#include <map>
#include <vector>

namespace hobbes {

// a parser rule looks like:
//   S -> x0:C0 ... xn:Cn { R(x0..xn) }
// where:
//   S is the name of a non-terminal symbol
//   xi is a variable name fresh for this rule
//   Ci is the name of a terminal or non-terminal symbol
//   R is an arbitrary user expression that may involve values bound by the xi
// such that:
//   the type of R matches the type of R for all other definitions of S
struct ParseRule {
  using Binding = std::pair<std::string, terminal *>;
  using Bindings = std::vector<Binding>;

  inline ParseRule(terminal* s, const Bindings& bs, const ExprPtr& r) : symbol(s), bindings(bs), reducer(r) { }

  terminal* symbol;
  Bindings  bindings;
  ExprPtr   reducer;
};

// and a parser is a set of such rules
using Parser = std::vector<ParseRule>;

// consume a grammar to produce a parser for that grammar
class cc;

ExprPtr makeParser(cc*, const Parser&, const precedence& prec, const LexicalAnnotation&);
ExprPtr makeParser(cc*, const Parser&, terminal* root, const precedence& prec, const LexicalAnnotation&);

// The limits on a generated parser's size (cc::parserMaxExprSize, parserMaxItems
// and parserMaxLookahead; not parserMaxStackDepthSum, which stays a limit on
// each grammar) bound all of the parsers made while one of these is
// open on a thread, together, rather than each one alone: the reader opens one
// around each read, as a text of many grammars that each pass costs the sum of
// them (see parse/parser.C). The outermost one counts, so a read made inside
// another shares its total; a parser made with none open is counted alone.
class ParserSizeScope {
public:
  ParserSizeScope();
  ~ParserSizeScope();

  ParserSizeScope(const ParserSizeScope&) = delete;
  ParserSizeScope& operator=(const ParserSizeScope&) = delete;

  // what the parsers made so far in this scope come to, as each limit measures it
  struct Size {
    size_t expr      = 0; // against cc::parserMaxExprSize
    size_t items     = 0; // against cc::parserMaxItems
    size_t lookahead = 0; // against cc::parserMaxLookahead
  };
private:
  Size size;
  bool outermost;
};

// show a parser (for convenient debugging)
void show(std::ostream&, const Parser&);

}

#endif

