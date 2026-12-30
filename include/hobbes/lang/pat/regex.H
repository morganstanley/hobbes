/*
 * regex : constructs functions to perform regex matches in match expressions
 */

#ifndef HOBBES_LANG_PAT_REGEX_HPP_INCLUDED
#define HOBBES_LANG_PAT_REGEX_HPP_INCLUDED

#include <hobbes/util/lannotation.H>
#include <hobbes/util/str.H>
#include <cstdint>
#include <map>
#include <memory>
#include <vector>
#include <string>
#include <set>

namespace hobbes {

class cc;

/*
 * makeRegexFn - generate a function that performs an 'ordered regex match'
 *
 *   This generated function F will be defined:
 *     F :: (Array cs char) => cs -> int
 *
 *   Such that a 'string' (e.g. [char], <std.string>, ...) can be tested to determine which regexes
 *   it matches (the 'int' result represents an index into a table determined here that classifies
 *   states representing one or more regex matches).
 *
 *   inputs:
 *     cc*     : a compiler context within which to generate this regex function
 *     regexes : a sequences of regexes in priority order to match against later input
 *
 *   outputs:
 *     result  : the name of the generated function
 *     rstates : a mapping of F return codes to input regex indexes
 */
struct Regex {
  virtual ~Regex() = default;
  virtual void show(std::ostream&) const = 0;
};
using RegexPtr = std::shared_ptr<Regex>;
using Regexes = std::vector<RegexPtr>;
RegexPtr parseRegex(const std::string&);
str::seq bindingNames(const RegexPtr&);

using RegexIdx = size_t;
using RegexIdxs = std::set<RegexIdx>;
using RStates = std::map<size_t, RegexIdxs>;

using CaptureVarsAt = std::map<size_t, str::seq>;

struct CaptureTable {
  std::string name;              // what the table is bound to
  bool        simulated = false; // whether it does without a DFA (CaptureTableSimulated)
};
using CaptureTableAt = std::map<size_t, CaptureTable>;

struct CRegexes {
  std::string    fname;          // the low-level function that evaluates a set of regular expressions against an input
  CaptureVarsAt  captureVarsAt;  // capture variable names by regex index
  CaptureTableAt captureTableAt; // for each regex that has capture groups, its capture table (see CaptureTableHeader)
  RStates        rstates;        // regex result state -> set of input regex ids (to determine which outer match rows to select for a given regex match)
};

// Where the capture groups of a regex are in a string that matched it is found
// from a table made for the regex: one array of ints that holds the regex as a
// program and a DFA of the regex reversed (regex.C says how they are used).
// It starts with this header; the rest is where the header says it is.
enum CaptureTableHeader {
  CaptureTableEntry        = 0, // the instruction the program starts at
  CaptureTableSlots        = 1, // how many positions the program records: a begin and an end for each group, in the order of the group names
  CaptureTableInstrs       = 2, // how many instructions the program has
  CaptureTableProgram      = 3, // where the instructions are: (op, a, b) for each
  CaptureTableTransOffsets = 4, // where each state's transitions begin among the transitions, and after the last, where they end
  CaptureTableTrans        = 5, // where the transitions are: (lo, hi, next state) for each range of characters that leads anywhere
  CaptureTableLiveOffsets  = 6, // where each state's character tests begin among those listed, and after the last, where they end
  CaptureTableLive         = 7, // where they are listed: the character tests that can be taken at a position the state was recorded for

  // a table may do without the DFA (the four entries above are then 0), and
  // have these in its place. Sets of character tests are a bit for each test,
  // 32 to an int, in the order the tests are numbered.
  CaptureTableSimulated    = 8,  // 1 if it does
  CaptureTableChars        = 9,  // how many character tests the program has
  CaptureTableCharIndex    = 10, // where each instruction's number as a character test is (-1 if it is not one)
  CaptureTablePreds        = 11, // where, for each character test and then for the end of the regex, the set of tests that can be taken right before it is
  CaptureTableByteSets     = 12, // where, for each byte, the set of tests that take it is
  CaptureTableHeaderSize   = 13
};

// the instructions of the program
enum CaptureOp {
  CaptureMatch = 0, // the end of the regex
  CaptureChar  = 1, // test a character and go to a
  CaptureSplit = 2, // go to a if the match can be finished from there, and to b otherwise
  CaptureSave  = 3  // record the position in slot a and go to b
};

CRegexes makeRegexFn(cc*, const Regexes&, const LexicalAnnotation&);

// an encoding of a regex that two regexes share only if they are the same regex
// (a walk of the regex as a tree, so only for one that rejectOversizedRegex
// has passed)
std::string regexKey(const RegexPtr&);
void rejectOversizedRegex(const RegexPtr&);

// the number of terms in a regex once its shared sub-trees are unshared (what
// rejectOversizedRegex bounds, and what a walk of the regex as a tree costs),
// found without walking it that way
size_t expandedRegexSize(const RegexPtr&);

// the closure over eps edges that the automaton of a regex is given, for a
// graph of eps edges alone: eps[s] is the states that s has an eps edge to
// (each less than eps.size()), and the result has, for each state, every
// state it reaches by eps edges, itself among them. A regex is not needed to
// call it, so that the walk that finds the closures can be checked by itself
// (lean/difftest/epswalk.C does).
std::vector<std::set<uint32_t>> epsClosureOf(const std::vector<std::set<uint32_t>>& eps);

// the DFA of a column of regexes as a table: for each state the ranges of
// characters that lead anywhere, in order and apart, each with the state it
// leads to, and what the state accepts (-1 for nothing)
struct RegexDFAState {
  std::vector<std::pair<std::pair<uint8_t, uint8_t>, uint32_t>> transitions;
  int acc = -1;
};
using RegexDFATable = std::vector<RegexDFAState>;

// the DFA that makeRegexFn compiles for these regexes, as a table (what a
// state accepts is the result the function gives, which makeRegexFn's
// 'rstates' maps to regexes). Here so that the table can be checked by itself
// (lean/difftest/dfafn.C does).
RegexDFATable regexDFATableOf(cc*, const Regexes&);

// define 'fname' as the function the DFA of a regex is compiled to, for a
// table given rather than one made of a regex: as an expression, or as a call
// of runRegexDFA on the table (which is otherwise chosen by the size of the
// DFA). A table whose ranges are not in order and apart, or that leads to a
// state it does not have, is refused. A regex is not needed to call it, so
// that the function can be checked by itself (lean/difftest/dfafn.C does).
void defineRegexDFAFn(cc*, const std::string& fname, const RegexDFATable&, bool asExpression, const LexicalAnnotation&);

using CVarDef = std::pair<std::string, ExprPtr>;
using CVarDefs = std::vector<CVarDef>;

// find the capture groups of one regex in a string that matched it and load each into the variable
// named by 'varPrefix' and then the group's own name. 'strVar' is the string, 'arrayVar' the char
// array it was opened as, and 'spansVar' a variable to hold what was found (defined first).
CVarDefs unpackCaptureVars(const std::string& strVar, const std::string& arrayVar, const std::string& spansVar, const CRegexes&, size_t regex, const LexicalAnnotation&, const std::string& varPrefix = "");

}

#endif

