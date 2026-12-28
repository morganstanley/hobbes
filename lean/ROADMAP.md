# Road map for verifying Hobbes

What to prove next, in order, and why. `README.md` in this directory says
what is proved today and what the model leaves out; this says where the
work goes from there. A change that finishes a step updates its line here.

The order is by what a bug costs and what a proof adds that a test cannot.
First come the places where a bug is memory that is read or written and
should not be, or wrong data taken from bytes that came from outside; then
the places where it is a wrong answer.

| | Goal | What could then be said | Size |
|---|---|---|---|
| 1 | Memory safety of safe Hobbes | A program that uses no unsafe function never reads or writes memory outside its own objects. | Large, in steps |
| 2 | Decoders of bytes from outside | Reading a storage file's description of a type, or a message from the network, never reads past its buffer, and decoding what was encoded gives it back. | Medium, each |
| 3 | Layout agrees with C++ | Every member of a record is at an offset its alignment divides, no two overlap, and the record's size covers them all. | Medium |
| 4 | Checking each program | For a program the model has, the type the compiler inferred has been derived again by the checker that is proved sound. | Medium |
| 5 | Compiling a match | The code compiled for a match takes the first row that matches, as the language says. | Large |
| 6 | What the prelude does | Chosen functions of the prelude do what they say: an equality is an equivalence, what a codec writes it reads back. | Open |

Goals 1 to 3 do not depend on one another.

## 1. Memory safety of safe Hobbes

`checked_never_outOfBounds` says that a program whose indexes are all
checked never reads or writes outside an array. It covers `a[i]` and
`a[i] <- v`. For "a safe program is memory safe" the rest of what touches
memory has to be covered too, and "safe" has to be defined: the functions
`option Safe` withholds (`test/Safe.C`) are the place to start.

- [ ] The index of a fixed-length array, `saelem(a, i)`, is compared with
      the length in the array's type (in progress).
- [ ] The length `saacopy` is given is compared with both arrays.
- [ ] An element of a `<std.string>` and of a C string is read with a check,
      or the functions that read one are among the unsafe ones.
- [ ] `newArray` and `newPrim` hand back memory with nothing written to it,
      which the model lists as a failure (`Fault.unwritten`). Either they
      zero it, or a read is shown to follow a write.
- [ ] An operator used where it is undefined (a division by zero, a shift
      by more bits than the type has) stops the program with an error, so
      that `Fault.undefinedOp` is one too.
- [ ] A definition of the safe subset in the model, and the theorem for it.

Each of these is a change to the compiler with its tests and a small proof,
as the check on array indexes was.

## 2. Decoders of bytes from outside

Most of what the fuzzers found was in code that reads bytes it was handed.
`HobbesCore/StringLiteral.lean` is the pattern: a Lean function that
follows the C++ line by line, and theorems about it.

- [x] The decoder of a type's description (`decodeFrom` in `lang/type.C`), which
      reads every storage file and every network session: it stays inside
      its buffer, it ends, and `decode (encode t) = t`.
- [x] The messages of the network protocol (`ipc/`): the finding of a request in a buffer (`NetFrame.lean`), the handshake before the first request, from both ends (`NetHandshake.lean`), and the records of a protected session (`NetRecord.lean`).
- [x] The page table and the bindings of a storage file (`fregion.H`).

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

- [ ] The checker built as a library the exporter calls in its own process,
      with what one expression costs measured.
- [ ] A switch that makes the check for a program that is being compiled
      (in CI and under the fuzzers first).
- [ ] The model has more of the language. The largest gaps by count are
      `unsafeCast`, the functions that read a connection, and a storage
      file's type. (`newPrim` at a record and `.recordTail` are in: `rnew`,
      `rtail`.)
- [ ] The search for an instance finds one whenever there is one
      (`resolve?` is proved to find only instances that hold).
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
- [ ] The rest of that construction: that the walk finds such components,
      the function the automaton is compiled to, and what a group captures.

## 6. What the prelude does

The model gives the functions the compiler writes for the members of
instances their types. Nothing says what any of them computes.

- [x] Equality at a record or a variant is reflexive, symmetric and
      transitive when its members' are.
- [ ] A function of the prelude that is not a member of an instance is
      given its type as a definition of its own.
- [x] What a codec writes, it reads back.

## Not planned

That the code LLVM is given, or the machine code it makes, does what the
model's rules say. That is a project of another size. What stands in for it
is the comparison of compiled code with the model on the tests' expressions
and on the terms the model makes each night.
