# Road map for verifying Hobbes

What to prove next, in order, and why. `README.md` in this directory says
what is proved today and what the model leaves out; this says where the
work goes from there. A change that finishes a step updates its line here.

The order is by what a bug costs and what a proof adds that a test cannot.
First come the places where a bug is memory that is read or written and
should not be, or wrong data taken from bytes that came from outside; then
the places where it is a wrong answer.

Issue #900 follows the goals. What to check of the C++ runtime beneath the
language is a road map of its own, #1042: see [Lean or ESBMC](#lean-or-esbmc).

| | Goal | What could then be said | Size |
|---|---|---|---|
| 1 | Memory safety of safe Hobbes | A program that uses no unsafe function never reads or writes memory outside its own objects. | Large, in steps |
| 2 | Decoders of bytes from outside | Reading a storage file's description of a type, or a message from the network, never reads past its buffer, and decoding what was encoded gives it back. | Medium, each |
| 3 | Layout agrees with C++ | Every member of a record is at an offset its alignment divides, no two overlap, and the record's size covers them all. | Medium |
| 4 | Checking each program | For a program the model has, the type the compiler inferred has been derived again by the checker that is proved sound. | Medium |
| 5 | Compiling a match | The code compiled for a match takes the first row that matches, as the language says. | Large |
| 6 | What the prelude does | Chosen functions of the prelude do what they say: an equality is an equivalence, what a codec writes it reads back. | Open |
| 7 | Type inference | The type `typeinf.C` finds for a program is one the typing rules give it, and the most general one. | Large, in steps |

Goals 2 and 3 are done for what they list, and goals 5 and 6 for most of it.
The effort goes next to the language itself: what is left of goal 1, then
goals 4 and 7.

## Lean or ESBMC

A proof here is of a model, for inputs of any size. That the C++ is the model
is by reading and by comparing the two on many inputs. ESBMC checks the C++
itself, for inputs up to a bound.

- What a program, a type or a format means, or a claim for any size, is
  proved here.
- Pointers, lifetimes, error paths, and memory that another thread or process
  can change are checked with ESBMC (#1042).
- The decoders of goal 2 stay here. ESBMC does not check a function that is
  modelled here again, except for something the model leaves out.

## 1. Memory safety of safe Hobbes

`checked_never_outOfBounds` says that a program whose indexes are all
checked never reads or writes outside an array. It covers `a[i]` and
`a[i] <- v`. For "a safe program is memory safe" the rest of what touches
memory has to be covered too, and "safe" has to be defined, from the
functions `option Safe` withholds (`test/Safe.C`).

- [x] The index of a fixed-length array, `saelem(a, i)`, is compared with
      the length in the array's type (#901).
- [x] The length `saacopy` is given is compared with both arrays (#903).
- [x] An element of a `<std.string>` and of a C string is read with a check.
- [x] No program of the safe subset (below) reads memory with nothing written to it. `Safe`
      withholds `newArray` and `newPrim`; `newArrayZ` and `newPrimZ` zero
      what they make; and the functions of the prelude in the registry
      (`Filling`) are proved to write what they allocate.
- [x] An operator used where it is undefined (a division by zero, a shift
      by more bits than the type has) stops the program with an error.
- [x] A definition of the safe subset in the model, and the theorem for it
      (`safe_type_safety`, `filling_safe_type_safety`), with a check of a
      term that is proved to imply it (`checked_program_memory_safe`).
- [ ] What `option Safe` accepts is in that subset. It is checked on the
      test expressions. Left are the definitions of the boot scripts marked
      `SAFE` and the members of their instances, which `Safe` does not look
      inside: list each one, and hold it to the registry or to code with no
      refused term in it, whether or not a test calls it.
- [ ] A string the host made is in the model, with the checked read of it.

The steps that changed the compiler each came with its tests and a small
proof, as the check on array indexes did.

## 2. Decoders of bytes from outside

Most of what the fuzzers found was in code that reads bytes it was handed.
`HobbesCore/StringLiteral.lean` is the pattern: a Lean function that
follows the C++ line by line, and theorems about it.

- [x] The decoder of a type's description (`decodeFrom` in `lang/type.C`), which
      reads every storage file and every network session: it stays inside
      its buffer, it ends, and `decode (encode t) = t`.
- [x] The messages of the network protocol (`ipc/`): the finding of a request in a buffer (`NetFrame.lean`), the handshake before the first request, from both ends (`NetHandshake.lean`), and the records of a protected session (`NetRecord.lean`).
- [x] The replies a client reads, whole or as they arrive (`NetReply.lean`).
- [x] Expressions on the wire (`ExprCodec.lean`).
- [x] The page table and the bindings of a storage file (`fregion.H`), and
      the values, arrays and series stored in it (`FRegionValues.lean`).
- [x] Compressed bytes, with zlib as any function that keeps to its room
      (`Uncompress.lean`, `UncompressLen.lean`), and that the coder of
      compressed series never divides by 0 (`ArithRange.lean`).

These take the bytes as fixed. A file or a segment that another process
changes while it is read is for #1042.

## 3. Layout agrees with C++

The driver's size and alignment of a type agree with the compiler's on
every type the tests size, but they are definitions and not theorems. A
layout that disagrees with a C++ struct a program binds is memory read as
the wrong thing, with no error.

- [x] Size and alignment as total functions of the model, with the theorems
      above.
- [x] The layout the compiler gives a struct that `DEFINE_STRUCT` reflects
      is the one the C++ compiler gave it, checked for each struct a test
      binds.

## 4. Checking each program

`difftest.sh` has the model derive again the type of each expression the
tests compile. The same check, made where a program is compiled, gives a
program the model has a proved guarantee without the checker being what
compiles it.

- [x] The checker built as a library the exporter calls in its own process,
      with what one expression costs measured (`HOBBES_LEAN_CHECK`).
- [x] A switch that makes the check for a program that is being compiled: in
      `hi`, in the differential test in CI, and in a fuzzer
      (`fuzz-lean-check`).
- [ ] The model has more of the language. The README's table of the
      comparison counts the test expressions still outside it, and why.
      `unsafeCast`, the functions of a connection and those of a storage
      file are typed as names from outside, and not run.
- [ ] The search for an instance finds one whenever there is one. As stated
      that is false, and `ClassesComplete.lean` has four worlds that show
      it. It is proved among classes whose instances are all plain, for a
      search that ends (`resolve?_complete`). Left are the instances over
      every record and variant type, and that a search ends.
- [x] The evaluator takes every step `Step` allows, given calls enough
      for the copy a step makes (`stepIn_complete`), and `Step` allows one
      (`progress`). That the number of calls `step?` allows is enough for
      every store a well-typed program makes is not proved.

## 5. Compiling a match

A match is compiled to tests and jumps, and a match on text to an
automaton. A bug here is a wrong answer and not memory, which is why it
comes after the others.

- [x] A match in the model, with what it means stated row by row.
- [x] The tests a match is compiled to, proved to choose the first row that
      matches.
- [x] The same for a match on an array, element by element.
- [x] The sharing of a state between equal tables, where the first
      comparison found a bug: when two tables may share one
      (`MatchShare.lean`).
- [x] The same for text, matched by its length and eight characters at a
      time (`TextMatch.lean`).
- [x] What a match by a regular expression means: which texts an
      expression matches, a function that decides it, proved right, and the
      compiler compared with it (`Regex.lean`).
- [x] The automaton the compiler makes of the expressions of a match,
      proved to accept for a row what the row's expression matches
      (`RegexNfa.lean`). Writing it found a loop the compiler joined wrongly.
- [x] The cutting of character ranges the subset construction follows, and
      the map from ranges to states a join is merged into
      (`RangeCut.lean`), compared with `range_map`.
- [x] The merging of equal states: whatever its passes merge, the automaton
      does with each text what it did (`DfaMerge.lean`).
- [x] The closure over joins by nothing made a component at a time, given
      components and an order as the compiler's walk is meant to find
      (`closure_by_components`).
- [x] The compiler's walk stops and gives every state its closure
      (`EpsWalk.lean`).
- [x] The function the automaton is compiled to does what the automaton
      does, and reads nothing outside the text or the table (`DfaFn.lean`).
- [x] The readers of a capture table stay inside it and give the slots the
      matcher gives, for a table that is well formed and a backward pass
      that is exact (`CaptureWf.lean`, `CaptureWalk.lean`).
- [ ] The table the compiler makes is such a table, and the matcher finishes
      a match of exactly the texts the expression means. Both are only
      compared today.

## 6. What the prelude does

The model gives the functions of the prelude their types, and says of a few
what they compute.

- [x] Equality at a record or a variant is reflexive, symmetric and
      transitive when its members' are.
- [x] A function of the prelude that is not a member of an instance is
      given its type as a statement of its own (`PreludeTypes.lean`).
- [x] What `repeat`, `range`, `reverse` and `map` return
      (`PreludeValues.lean`).
- [ ] The same for the other functions of the registry, and for elements
      that are copied into their cells (a record, a variant).
- [x] What a codec writes, it reads back.

## 7. Type inference

The rules say which typings are valid, and not how `typeinf.C` finds one.
Goal 4 catches a wrong type for a program the model has, when that program
is checked. This is about every program, and says also that a program with a
type is not refused. Nothing of it is modelled yet.

- [ ] Substitution and unification as functions of the model: a unifier that
      is found makes the two types equal, and the search for one ends.
- [ ] The unifier found is the most general one, and one is found whenever
      there is one.
- [ ] The model's unifier is compared with the compiler's on pairs of types
      made at random, as the other models are.
- [ ] Inference over the terms of the calculus: the type found is one the
      rules give, and is principal. Without constraints first.
- [ ] The same with qualified types, where the choice of an instance
      (goal 4) and functional dependencies decide what a type is.

## Not planned

That the code LLVM is given, or the machine code it makes, does what the
model's rules say. That is a project of another size. What stands in for it
is the comparison of compiled code with the model on the tests' expressions
and on the terms the model makes each night.
