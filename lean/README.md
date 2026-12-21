# A formal model of the Hobbes core type system

This directory holds a Lean 4 model of the core of the Hobbes language: its
types, its typing rules, how its terms evaluate, and a proof that the typing
rules are sound for that evaluation.

Every proof here is checked by Lean: `lake build` succeeds with no `sorry`,
and the theorems rest only on Lean's three standard axioms (`propext`,
`Classical.choice`, `Quot.sound`).

The model is also checked against the compiler. For every expression in the
test suite that the model covers, the model's rules give the type the
compiler gave, and the model's evaluation gives the value the compiled code
returned. See [Checking the compiler against the model](#checking-the-compiler-against-the-model).

## Checking it

```bash
# install elan (the Lean toolchain manager); on Ubuntu 24.04:
sudo apt-get install -y elan

cd lean
lake build
```

`lean-toolchain` pins the Lean version, and `elan` fetches it on first use.
The model uses only the Lean core library, so there is nothing else to
download. `lake build` prints nothing but progress when every proof checks.

## What is proved

About the calculus (`HobbesCore/Soundness.lean`):

| Theorem | Statement |
|---|---|
| `progress` | A closed, well-typed term, with a store that agrees with its typing, is a value, or takes a step, or fails in one of the ways `Fault` lists. |
| `preservation` | A step leaves a term's type unchanged, and leaves a store that agrees with its typing, which may have grown by the arrays the step made. |
| `type_safety` | However long a closed, well-typed program runs, starting with an empty store, it is a value, or takes another step, or fails in one of the ways `Fault` lists. |

Arrays can be written to, so they live in a store, and a term refers to one
by its address. A store agrees with its typing (`StoreOk`) when every cell
that has been written holds a value of its array's element type; that is
what keeps a read well typed after any number of writes through any number
of references.

The type system does not rule out every failure, and the theorems name the
ones it leaves (`Fault` in `HobbesCore/Semantics.lean`):

- reading or writing an array at an index it does not have, which Hobbes does
  not check;
- reading an element of a new array before anything was written to it, which
  Hobbes does not check either: `newArray` hands back memory as it finds it;
- asking for an array of negative length, which Hobbes stops with an error.

About the two programs that make the model something you can run:

| Theorem | Statement |
|---|---|
| `infer_sound` | A type the checker `infer` computes for a term is a type the rules give it. |
| `step?_sound` | A step the evaluator `step?` takes is a step of the calculus. |
| `checked_run_safe`, `checked_run_typed` | A term the checker accepts, run for any number of steps, still has its type and is a value, takes another step, or fails in one of the ways `Fault` lists. |

Nothing is proved in the other direction: the checker may refuse a term the
rules accept, and the evaluator may stop where the calculus could go on.

## The calculus

| File | Contents |
|---|---|
| `HobbesCore/Syntax.lean` | Primitive types, constants and operators; types, terms, renaming and substitution |
| `HobbesCore/Typing.lean` | The typing rules (`HasType`) |
| `HobbesCore/Store.lean` | The store that arrays live in |
| `HobbesCore/Semantics.lean` | Values, single steps against a store, and the failures the types allow |
| `HobbesCore/TypeSubst.lean` | How substitutions of type variables compose |
| `HobbesCore/Soundness.lean` | Progress, preservation, type safety |
| `HobbesCore/Check.lean` | A type checker that runs (`infer`), proved sound |
| `HobbesCore/Eval.lean` | An evaluator that runs (`step?`, `run`), proved sound |
| `HobbesCore/Checked.lean` | The two together |
| `HobbesCore/Examples.lean` | A few closed terms |
| `HobbesCore/StringLiteral.lean` | Writing a string as a literal and reading it back; apart from the calculus (see [String literals](#string-literals)) |
| `docgen/Rules.lean`, `gen-doc.sh` | Generate `doc/en/language/typerules.rst` from the rules |
| `DiffTest.lean`, `difftest/`, `difftest.sh` | Check the compiler against the model |

Each typing rule is the declarative reading of one case of `expTypeInfF` in
`lib/hobbes/lang/typeinf.C`:

| Rule | Hobbes | Case in `typeinf.C` |
|---|---|---|
| `lit` | literals | `with(Unit*)`, `with(Bool*)`, `with(Int*)` and the rest |
| `op1`, `op2` | `iadd(a, b)`, `not(a)` | `with(App*)` on a built-in from `eval/func.C` |
| `var` | `x` | `with(Var*)` |
| `lam` | `\x.b` | `with(Fn*)` |
| `fixfn` | `letrec f = \x.b` | `with(LetRec*)` |
| `app` | `f(a)` | `with(App*)` |
| `let_` | `let x = e in b` | `with(Let*)` |
| `recNil`, `recCons` | `{l = e, ...}` | `with(MkRecord*)` |
| `proj` | `e.l` | `with(Proj*)` and the `HasField` constraint |
| `inj` | `\|l=e\|` | `with(MkVariant*)` and the constructor constraint |
| `vcase`, `absurd` | `case e of ...` with no default | `with(Case*)` |
| `arrNil`, `arrCons` | `[e, ...]` | `with(MkArray*)` |
| `aidx` | `a[i]` | `with(AIndex*)` |
| `alen` | `length(a)` | the type of the built-in `length` |
| `anew` | `newArray(n)` | the type of the built-in `newArray` |
| `aset` | `a[i] <- v` | `with(Assign*)`, where the left side is an array element |
| `roll`, `unroll` | `roll`, `unroll` | the constraint in `preds/recty.C` |
| `pack`, `unpack` | `pack`, `unpack` | `with(Pack*)`, `with(Unpack*)` |
| `ite` | `if c then t else e` | none: an application of the built-in function `if` |

Three things the implementation does are read off directly:

- **`let` does not generalise.** `with(Let*)` binds the variable at the one
  type inferred for its definition. Polymorphism in Hobbes comes from
  top-level definitions, which the model does not have.
- **`letrec` binds functions.** `letRecFrame` gives every binding a function
  type.
- **A function takes one argument.** `with(Fn*)` builds `Func(tuple(args), result)`,
  so a function of several arguments is a function of one record.

## The page of typing rules

`doc/en/language/typerules.rst` states every typing and evaluation rule as an
inference rule. It is generated: `gen-doc.sh` elaborates `docgen/Rules.lean`,
which reads the rules out of the model, so the page is always what the proofs
are about. After changing a rule, run `lean/gen-doc.sh` and commit the page.
CI fails if the checked-in page is out of date.

## Checking the compiler against the model

```bash
cmake -B build -DCMAKE_BUILD_TYPE=Release -DLLVM_DIR=/usr/lib/llvm-18/lib/cmake/llvm
lean/difftest.sh build
```

`difftest.sh` ties the model to the implementation by running both on the
same expressions:

1. `hobbes-lean-export` (`difftest/export.C`) finds every expression the
   tests pass to `compileFn<T()>`, and asks the compiler for the typed tree it
   generates code from: after closure conversion, type inference, constraint
   resolution and macro expansion. If the tree stays inside the model, it
   writes the tree in the model's terms with the compiler's type, runs the
   compiled code, and writes the result.
2. `lake exe difftest` (`DiffTest.lean`) checks each one. `infer` has to
   compute the compiler's type, and `run` has to reach the compiled code's
   result. By `infer_sound` and `run_steps`, each agreement is a typing
   derivation and an evaluation in the model.

Because the tree is taken after constraint resolution, an overloaded name
has already become a built-in operator (`1 + 2` is `iadd(1, 2)`), and a
nested function has already become a packed pair of code and environment.
This checks the core rules on real compiler output. It does not check
constraint resolution itself.

Today the tests hold 556 distinct expressions of this form:

| | Expressions |
|---|---|
| Agree on type and value | 155 |
| Agree on type; the result is not a primitive value to compare | 4 |
| Differ | 0 |
| Outside the model | 397 |

Of the 397 outside the model, 247 do not compile on their own and 132 use a
global the model has nothing for. The rest use a `letrec` of several
functions or a type the model does not have, and one stops with an error
when it is run, as it is meant to: it asks for an array of negative length.
Nearly all of the 247 use a storage file or a value their test binds from
C++. The 132 are spread thinly: regular expressions with capture groups,
`int128`, bit vectors, `show`, and the functions that take records and
variants apart by their types.

The compiler writes a function for each type class instance member that an
expression uses. The exporter makes its compiler with
`cc::KeepGeneratedDefinitions`, which has it keep those functions as it
types them, from the prelude's on, and writes a call to one as a call to its
definition. So the model checks the instance's code along with the
expression.
`lake exe difftest <file> --verbose` lists each one with its
reason.

The exporter is not verified, so an agreement is only as good as its
translation, which is kept mechanical for that reason: a function of several
arguments becomes a function of one record, a literal becomes a chain of
single extensions, and a variable becomes a count of binders. A `case` with a
default branch becomes one with that branch at each constructor it does not
name, and a `switch` becomes its value bound once and a chain of equality
tests. A function the compiler wrote for a type class instance becomes a
recursive function of the model, written out where it is used.

One translation is not a rewording. A match on a string literal compares
eight characters at a time through `packLong`, which shifts each character
into its own byte of a `long` and ors them together. The model has no shifts
or bitwise operators, so the exporter writes it as multiplying by 256 and
adding, with each character read as a number from 0 to 255 (the model's
`c2l`, which is not a Hobbes operator). The two give the same `long` because
no two characters share a bit, but that argument is made here and not in
Lean.

### A disagreement the model found

`difftest/divergences.txt` lists expressions the compiler accepts and the
model's rules reject, and `difftest.sh` checks that each still does. The list
is empty now. It held one:

```
unpack a = ((\x.\y.x+y)(10)) in
unpack b = ((\x.\y.x*2L+(y::long))(7L)) in
a.0(b.1, 5)
```

`a` and `b` are closures: packages of code and an environment whose type is
hidden. This applies `a`'s code to `b`'s environment. The compiler accepted
it, and the compiled code read the `long` in `b`'s environment as the `int`
`a`'s code expects, returning 12. The cause was that the compiler typed the
variable an `unpack` binds by putting one fixed stand-in type where the
hidden type goes, so every unpacked package appeared to hide the same type.
The model's `unpack` rule gives each package a fresh type variable, which is
what keeps `preservation` true, and rejects the expression. The compiler now
gives each `unpack` a hidden type of its own and rejects it too
(`Existentials` in `test/`).

## String literals

`HobbesCore/StringLiteral.lean` is separate from the calculus. It is about
`hobbesStringLiteral`, which writes a string as a double-quoted Hobbes
literal, and about the parser reading that literal back.

The file transcribes three C++ functions onto lists of bytes:

| Lean | C++ |
|---|---|
| `escape`, with `escapeByte`, `hex`, `nyb` | `hobbesStringLiteral` in `lib/hobbes/eval/funcdefs.C`, and `str::hex`, `nyb` in `lib/hobbes/util/str.C` |
| `trimq` | `str::trimq` in `include/hobbes/util/str.H`, with its default quote character |
| `unescape`, with `denyb` | `str::unescape` and `denyb` in `lib/hobbes/util/str.C` |

`readLiteral tok` is `unescape (trimq tok)`, which is what each `"stringV"`
production in `lib/hobbes/read/pgen/hexpr.y` does with a string token.
`unescape` has every case of `str::unescape`, including the ones
`hobbesStringLiteral` never writes: `\0`, a backslash before any other
character, `\x` with fewer than two characters after it, and a backslash at
the end.

| Theorem | Statement |
|---|---|
| `unescape_escapeBody` | For every list of bytes `s`, `unescape (escapeBody s) = s`: undoing the escapes in what `hobbesStringLiteral` writes between the quotes gives `s`. |
| `readLiteral_escape` | For every `s`, `readLiteral (escape s) = s`: taking the quotes off the whole literal and undoing the escapes gives `s`. |
| `splitBody_escapeBody` | For every `s` and `r`, `splitBody (escapeBody s ++ '"' :: r) = some (escapeBody s, r)`: reading on from the opening quote, with a backslash taken to escape the one character after it, the first quote outside an escape is the literal's closing quote, whatever text `r` follows. |

The first two depend on `str::hex` always writing two digits. `str::unescape`
takes the two characters after `\x` as digits whatever they are, so an escape
of one digit would take the next character of the string with it. The
lemma `hexByte_nyb` checks all 256 bytes: the two digits written for a byte
are read back as that byte.

These are proofs about the transcription, not about the C++. What ties the
two together is `TEST(Str, HobbesStringLiteralRoundTrip)` in `test/Str.C`,
which runs the C++ on the inputs the proofs turn on: an escaped byte followed
by hex digits, a backslash followed by `x41`, by `n` and by a quote, strings
that end in a backslash, quotes in each position, every string of one byte,
and every string of two bytes. For each it checks what the theorems say:
`str::unescape(str::trimq(literal))` is the string, and the literal's body
ends at its closing quote. The named cases, the one-byte strings, and 256
longer strings that between them put every ordered pair of bytes side by
side are also compiled as Hobbes expressions and compared with the original
bytes. Compiling each of the 65536 two-byte strings separately would take
several minutes, so those are read back with the two functions only.

The transcription leaves out two things. A C++ `char` may be signed, and the
Lean bytes are not; `denyb`'s comparisons and the sum `str::unescape` stores
in a `char` come out the same either way. And `splitBody` is not the lexer.
The lexer's rule for a string token is the regular expression
`\"(\\.|[^"])*\"` in `lib/hobbes/read/pgen/hexpr.l`, of which flex takes the
longest match, and `[^"]` matches a backslash too. A literal standing alone
is its own longest match, which is the case the test compiles.
`splitBody_escapeBody` says more, for text after the literal, than the lexer
delivers: a literal whose string ends in a backslash ends in `\\"`, and when
another quote comes later in the same source text the longest match runs on
past the closing quote. `"a\\" ++ "b"` does not parse today for this reason.

## How the model differs from Hobbes

The model is shaped so that every term former has a fixed number of subterms,
which keeps the proofs to plain structural induction:

- A record or array literal is built one member at a time, from `recNil` and
  `recCons`, or `arrNil` and `arrCons`.
- A `case` is taken apart one constructor at a time: `vcase e l b r` runs `b`
  if `e` was built with `l`, and otherwise runs `r` on `e` at a variant type
  with `l` struck off. `absurd` closes the chain.
- Record member lists and variant constructor lists are rows inside the one
  inductive of types, so `record unit` can be written. No rule gives a term
  such a type.

The model is a superset in two ways: a row may repeat a label (the first
wins), which Hobbes rejects, and `recCons` and `arrCons` accept any term as
the tail, not only a literal.

An array literal is built from the back: `[]` makes an empty array, and each
element put in front makes a new array one longer. Hobbes makes the array
once. Nothing can tell the two apart, because nothing holds a reference to
the arrays made on the way.

## What is left out

- **Assignment to anything but an array element.** A record member can be
  assigned to in Hobbes; the model's records are values and cannot be.
- **Type inference.** The rules say which typings are valid, not how
  `typeinf.C` finds one. Unification and principal types are not modelled.
- **Qualified types.** Type classes, functional dependencies, and every
  constraint other than the member and constructor lookups in `proj` and
  `inj`. The model describes a program after its constraints are resolved.
- **Top-level polymorphism**, and with it `TGen`.
- **`case` with a default branch**, `switch` on literals, and pattern
  matching, which Hobbes compiles to these. The differential test writes the
  first two in the model's terms, as above.
- **Integer division, remainder, shifts and bitwise operators.** Dividing an
  integer by zero is undefined in Hobbes, and the model has no rule for it.
- **`int128`**, fixed-length arrays, opaque pointers, and type-level numbers,
  strings and functions.
- **Mutually recursive `letrec`.** The model binds one function.
