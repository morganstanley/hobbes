/*
 * typecost : estimate what it takes to prepare a log session for the types its statements declare
 */

#ifndef HOG_TYPECOST_H_INCLUDED
#define HOG_TYPECOST_H_INCLUDED

#include <cstdint>
#include <string>
#include <unordered_map>

#include <hobbes/lang/type.H>

#include "limits.H"

namespace hog {

// Before a session stores anything, hog compiles a reader and a store function
// for each statement's type, one session at a time. What that takes depends on
// the types, which a network producer declares in a few bytes: a 30,000-way enum
// or an array nested 1,000 deep is minutes of compiling, during which no other
// producer can start a session.
//
// This adds up an estimate of that work, a statement at a time, and throws once
// it passes a limit. It is an estimate and not a measure, in units of about 3ms
// on the machine it was fitted on (an Apple M-series, optimized build):
//
//   * a part of a type that appears in it many times is compiled once, so it is
//     charged once: what counts is the distinct parts of a type, not how large
//     it is written out. (Nine arguments of one 30-field struct cost what one
//     does, and a little.)
//   * a record or variant costs about a unit for each member, and then more than
//     that as it gets wide (the square of its width)
//   * a variant's payloads cost more than a record's fields as it gets wide
//   * an enumeration has no payloads to compile and costs less, in the same way
//   * names count too, as each step through a type's members copies the names of
//     the rest: a thousand long names take minutes, and compress to nothing
//   * a level of nesting costs about two units, and more the deeper it is
//   * every statement costs a unit, and as they are also the constructors of one
//     variant (what 'log' is a series of) they cost more when there are many
//
// What statements have in common is compiled once as well, so it is charged once
// for all of them.
//
// The body of a type function is charged for each distinct application of it.
//
// A compressed series also has a model of its values, which is allocated with
// the session: about 2KB in memory and 4KB in the log file for each byte that the
// type has as it is written out (an array counts as its length and one element).
// What a type has many of counts each time here, since each gets a model. That is
// charged at one unit for four of those bytes, so the default limit is also one
// of some 80,000 modelled bytes, or 160MB of memory.
class CompileCost {
public:
  explicit CompileCost(uint64_t limit = defaultMaxSessionCost, bool compressed = false) : total(0), statements(0), limit(limit), compressed(compressed) { }

  // start on a statement whose type has a description of 'n' bytes, or throw
  // std::runtime_error (asked before that is decoded, as it is work too)
  void addDescription(const std::string& name, size_t n);

  // then add the type itself, or throw std::runtime_error
  void addStatement(const std::string& name, const hobbes::MonoTypePtr& t);

  uint64_t units() const { return this->total; }
private:
  uint64_t total;
  uint64_t statements;
  uint64_t limit;
  bool     compressed;

  // what has been charged for, and how deep each part nests. This keeps the types
  // it has, so that another can't be made at the address of one that is gone
  std::unordered_map<hobbes::MonoTypePtr, uint64_t> depths;

  [[noreturn]] void refuse(const std::string& name) const;
};

}

#endif
