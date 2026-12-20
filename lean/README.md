# A formal model of the Hobbes core type system

This directory holds a Lean 4 model of the core of the Hobbes language: its
types, its typing rules, how its terms evaluate, and a proof that the typing
rules are sound for that evaluation.

Every proof here is checked by Lean: `lake build` succeeds with no `sorry`.
`preservation` uses no axioms; `progress` and `type_safety` use only
`propext` and `Quot.sound`, which are part of Lean's standard logic.

## Checking it

```bash
# install elan (the Lean toolchain manager); on Ubuntu 24.04:
sudo apt-get install -y elan

cd lean
lake build
```

`lean-toolchain` pins the Lean version, and `elan` fetches it on first use.
The model uses only the Lean core library, so there is nothing else to
download. `lake build` prints nothing but warnings when every proof checks.

## What is proved

For the calculus described below (`HobbesCore/Soundness.lean`):

| Theorem | Statement |
|---|---|
| `progress` | A closed, well-typed term is a value, or takes a step, or is about to read an array out of bounds. |
| `preservation` | A step leaves a term's type unchanged. |
| `type_safety` | However long a closed, well-typed term runs, it is a value, or takes another step, or is about to read an array out of bounds. |

Hobbes does not check array indices, so an out-of-bounds read is the one
failure the type system does not rule out, and the theorems say so explicitly
(`OutOfBounds` in `HobbesCore/Semantics.lean`).

These theorems are about the model. They say nothing about
`lib/hobbes/lang/typeinf.C` unless the model and the implementation agree,
which nothing here checks yet.

## The calculus

| File | Contents |
|---|---|
| `HobbesCore/Syntax.lean` | Types, terms, renaming and substitution |
| `HobbesCore/Typing.lean` | The typing rules (`HasType`) |
| `HobbesCore/Semantics.lean` | Values, single steps, out-of-bounds reads |
| `HobbesCore/TypeSubst.lean` | How substitutions of type variables compose |
| `HobbesCore/Soundness.lean` | The theorems above |
| `HobbesCore/Examples.lean` | A few closed terms |

Each typing rule is the declarative reading of one case of `expTypeInfF` in
`lib/hobbes/lang/typeinf.C`:

| Rule | Hobbes | Case in `typeinf.C` |
|---|---|---|
| `unit`, `bool`, `long` | literals | `with(Unit*)`, `with(Bool*)`, `with(Long*)` |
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

## What is left out

- **Mutation.** Assignment (`<-`) needs a store, and the theorems change shape
  with one.
- **Type inference.** The rules say which typings are valid, not how
  `typeinf.C` finds one. Unification and principal types are not modelled.
- **Qualified types.** Type classes, functional dependencies, and every
  constraint other than the member and constructor lookups in `proj` and
  `inj`.
- **Top-level polymorphism**, and with it `TGen`.
- **`case` with a default branch**, `switch` on literals, and pattern
  matching, which Hobbes compiles to these.
- **The other primitive types** (`char`, `byte`, `short`, `int`, `int128`,
  `float`, `double`), fixed-length arrays, opaque pointers, and type-level
  numbers, strings and functions.
- **Mutually recursive `letrec`.** The model binds one function.
