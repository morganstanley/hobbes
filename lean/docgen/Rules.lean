/-
Writes doc/en/language/typerules.rst from the model.

Run through `lean/gen-doc.sh`. Elaborating this file reads the constructors of
the model's inductive relations out of the environment and prints each as an
inference rule, so the page is always what the proofs are about. The "Lean
model" workflow regenerates the page and fails if it differs from the
checked-in copy.
-/
import Lean
import HobbesCore

open Lean Meta

namespace HobbesCore.DocGen

/-- The names the page gives to the term variables a context adds, innermost first. -/
def binderNames : Array String := #["x", "f"]

/-- Wrap in parentheses unless the text is already a single token or bracketed. -/
def atom (s : String) : String :=
  let closed := (s.startsWith "(" && s.endsWith ")") || (s.startsWith "[" && s.endsWith "]")
    || (s.startsWith "{" && s.endsWith "}") || (s.startsWith "|" && s.endsWith "|")
  if closed || s.all (fun c => c.isAlphanum || c == '\'' || c == '_' || c == '#') then s else s!"({s})"

/-- Text for anything the page has no notation for. -/
def fallback (e : Expr) : MetaM String := do
  -- an index is a 64-bit integer in the model and `toInt` its value as a number
  return ((← ppExpr e).pretty).replace ".toInt" ""

/-- A number: an index, a length or an address. -/
partial def num (e : Expr) : MetaM String := do
  match_expr e with
  | Int64.ofNat k => num k
  | Int64.toInt n => num n
  | Int.toNat i => num i
  | List.length _ xs => return s!"length({← fallback xs})"
  | _ => fallback e

/-- A primitive type. -/
def prim (e : Expr) : MetaM String := do
  match_expr e with
  | Prim.unit => return "()"
  | Prim.bool => return "bool"
  | Prim.char => return "char"
  | Prim.byte => return "byte"
  | Prim.short => return "short"
  | Prim.int => return "int"
  | Prim.long => return "long"
  | Prim.int128 => return "int128"
  | Prim.float => return "float"
  | Prim.double => return "double"
  | Const.prim c => return s!"typeof({← fallback c})"
  | _ => fallback e

mutual

/-- The members of a row, without the brackets around them. -/
partial def row (e : Expr) : MetaM String := do
  match_expr e with
  | Ty.rowNil => return ""
  | Ty.rowCons l t r =>
    let rest ← row r
    let head := s!"{← ty l}:{← ty t}"
    return if rest.isEmpty then head else s!"{head}, {rest}"
  | _ => ty e

partial def ty (e : Expr) : MetaM String := do
  match_expr e with
  | Ty.prim p => prim p
  | Ty.var n => return s!"t{← fallback n}"
  | Ty.fn a b =>
    let sa ← ty a
    let sa := if (sa.splitOn " -> ").length > 1 then s!"({sa})" else sa
    return s!"{sa} -> {← ty b}"
  | Ty.arr t => return s!"[{← ty t}]"
  | Ty.farr t n => return s!"[:{← ty t}|{← fallback n}:]"
  | Ty.record r => return "{" ++ (← row r) ++ "}"
  | Ty.variant r => return s!"|{← row r}|"
  | Ty.mu t => return s!"^t.{← ty t}"
  | Ty.ex t => return s!"exists t.{← ty t}"
  | Ty.subst0 t w => return s!"{atom (← ty t)}[{← ty w}/t]"
  | Ty.shift t => ty t
  | Ty.tailRow r => return s!"tail({← row r})"
  | Ty.rowNil => return ""
  | Ty.rowCons _ _ _ => row e
  | _ => fallback e

end

/-- A context, with names for the variables it adds to the nearest context variable. -/
partial def ctx (e : Expr) : MetaM String := do
  let rec entries (e : Expr) (acc : Array Expr) : Array Expr × Expr :=
    match_expr e with
    | List.cons _ a g => entries g (acc.push a)
    | _ => (acc, e)
  let (added, base) := entries e #[]
  let baseText ← match_expr base with
    | List.nil _ => pure "·"
    | shiftCtx g => fallback g
    | _ => fallback base
  let mut out := baseText
  -- the outermost addition is written first
  for i in [0:added.size] do
    let j := added.size - 1 - i
    out := s!"{out}, {binderNames[j]!} : {← ty added[j]!}"
  return out

partial def term (e : Expr) : MetaM String := do
  match_expr e with
  | Term.var x => fallback x
  | Term.lit c =>
    match_expr c with
    | Const.unit => return "()"
    | Const.bool b =>
      match_expr b with
      | Bool.true => return "true"
      | Bool.false => return "false"
      | _ => fallback b
    | Const.long n => num n
    | _ => fallback c
  | Term.op1 o a => return s!"{← fallback o}({← term a})"
  | Term.op2 o a b =>
    -- the one rule that names an operator adds two longs
    match_expr o with
    | Op2.arith f p =>
      if f.isConstOf ``Arith.add && p.isConstOf ``Prim.long then
        return s!"{← term a} + {← term b}"
      else
        return s!"{← fallback o}({← term a}, {← term b})"
    | _ => return s!"{← fallback o}({← term a}, {← term b})"
  | Term.ite c t f => return s!"if {← term c} then {← term t} else {← term f}"
  | Term.lam b => return s!"\\x.{← term b}"
  | Term.fixfn b => return s!"fix f.\\x.{← term b}"
  | Term.app f a => return s!"{atom (← term f)}({← term a})"
  | Term.let_ a b => return s!"let x = {← term a} in {← term b}"
  | Term.recNil => return "{}"
  | Term.recCons l a r => return "{" ++ s!"{← fallback l} = {← term a}, ..{← term r}" ++ "}"
  | Term.argCons l a r => return s!"({← fallback l} = {← term a}, ..{← term r})"
  | Term.proj a l => return s!"{atom (← term a)}.{← fallback l}"
  | Term.rset a l v => return s!"{atom (← term a)}.{← fallback l} <- {← term v}"
  | Term.inj l a => return s!"|{← fallback l} = {← term a}|"
  | Term.vcase a l b r =>
    return s!"case {← term a} of |{← fallback l} = x| {← term b} else x. {← term r}"
  | Term.absurd a => return s!"case {← term a} of nothing"
  | Term.arrNil => return "[]"
  | Term.arrCons a r => return s!"[{← term a}, ..{← term r}]"
  | Term.aidx _ a i => return s!"{atom (← term a)}[{← term i}]"
  | Term.alen a => return s!"length({← term a})"
  | Term.anew n => return s!"newArray({← term n})"
  | Term.anewz _ n => return s!"newArrayZ({← term n})"
  | Term.acell _ _ a i => return s!"{atom (← term a)}[{← term i}]"
  | Term.acut a n => return s!"unsafeSetLength({← term a}, {← term n})"
  | Term.aset _ a i v => return s!"{atom (← term a)}[{← term i}] <- {← term v}"
  | Term.fnew _ => return "newPrim()"
  | Term.fnewz _ _ => return "newPrimZ()"
  | Term.rnew _ => return "newPrim()"
  | Term.flen a => return s!"salength({← term a})"
  | Term.fidx _ a i => return s!"saelem({← term a}, {← term i})"
  | Term.fset _ a i v => return s!"saelem({← term a}, {← term i}) <- {← term v}"
  | Term.fcopy _ a s n => return s!"saacopy({← term a}, {← term s}, {← term n})"
  | copyTm l r _ n =>
    -- (what `saacopy` unfolds to: an assignment for each element, in order)
    return s!"saelem(#{← fallback l}, 0) <- #{← fallback r}[0]; ...; " ++
      s!"saelem(#{← fallback l}, {← num n} - 1) <- #{← fallback r}[{← num n} - 1]"
  | Term.loc l =>
    -- the address a new object gets is the number of objects there were
    match_expr l with
    | List.length _ m => return s!"#next({← fallback m})"
    | _ => return s!"#{← fallback l}"
  | Term.roll a => return s!"roll({← term a})"
  | Term.unroll a => return s!"unroll({← term a})"
  | Term.vlift a => return s!"variantLiftTail({← term a})"
  | Term.rtail a => return s!"recordTail({← term a})"
  | Term.pack a => return s!"pack {← term a}"
  | Term.unpack a b => return s!"unpack x = {← term a} in {← term b}"
  | Term.subst0 b v => return s!"{atom (← term b)}[{← term v}/x]"
  | Term.subst b s =>
    match_expr s with
    | instTm2 v f => return s!"{atom (← term b)}[{← term v}/x, {← term f}/f]"
    | _ => fallback e
  | _ => fallback e

/-- One cell: a value, or `_` for a cell nothing was written to. -/
def cell (e : Expr) : MetaM String := do
  match_expr e with
  | Option.some _ v => term v
  | Option.none _ => return "_"
  | _ => fallback e

/-- A row of cells. -/
partial def cells (e : Expr) : MetaM String := do
  let rec go (e : Expr) (acc : Array String) : MetaM String := do
    match_expr e with
    | List.nil _ => return "[" ++ ", ".intercalate acc.toList ++ "]"
    | List.cons _ c cs => go cs (acc.push (← cell c))
    | _ => return "[" ++ ", ".intercalate (acc.push s!"..{← cells e}").toList ++ "]"
  match_expr e with
  | List.nil _ => return "[]"
  | List.cons _ _ _ => go e #[]
  | List.replicate _ k _ => return s!"[{← num k} unwritten]"
  | blank cs => return s!"unwritten({← cells cs})"
  | List.drop _ k cs => return s!"{← cells cs} from {← num k}"
  | List.take _ k cs => return s!"{← cells cs} up to {← num k}"
  | HAppend.hAppend _ _ _ _ a b => return s!"{← cells a} ++ {← cells b}"
  | setNth _ cs k c => return s!"{← cells cs}[{← num k} := {← cell c}]"
  | _ => fallback e

/-- A list of labels. -/
partial def labels (e : Expr) : MetaM String := do
  match_expr e with
  | List.nil _ => return "[]"
  | List.cons _ l ls => return s!"[{← fallback l}, ..{← labels ls}]"
  | viewLabels ls j => return s!"{← labels ls} from {← num j}"
  | _ => fallback e

/-- An object of the store. -/
def obj (e : Expr) : MetaM String := do
  match_expr e with
  | Obj.array cs => return s!"array {← cells cs}"
  | Obj.farray cs => return s!"fixed {← cells cs}"
  | Obj.record ls cs => return s!"record {← labels ls} {← cells cs}"
  | Obj.variant l v => return s!"|{← fallback l} = {← term v}|"
  | _ => fallback e

/-- A store. -/
partial def store (e : Expr) : MetaM String := do
  match_expr e with
  | HAppend.hAppend _ _ _ _ m x =>
    match_expr x with
    | List.cons _ o _ => return s!"{← store m}, {← obj o}"
    | _ => fallback e
  | setNth _ m l o => return s!"{← store m}[#{← fallback l} := {← obj o}]"
  | setCell m l k c => return s!"{← store m}[#{← fallback l}.{← num k} := {← cell c}]"
  | _ => fallback e

/-- One premise or conclusion. -/
partial def judgment (e : Expr) : MetaM String := do
  match_expr e with
  | HasType _ g a t => return s!"{← ctx g} ⊢ {← term a} : {← ty t}"
  | Step m a m' b =>
    -- a step that leaves the store alone is written without it
    if m == m' then return s!"{← term a}  ⟶  {← term b}"
    else return s!"{← store m} | {← term a}  ⟶  {← store m'} | {← term b}"
  | Value a => return s!"{← term a} is a value"
  | RecRef v a k => return s!"{← term v} is #{← num a} from member {← num k} on"
  | Shared _ a => return s!"{← term a} is shared"
  | CopyAll m ds ss m' rs =>
    if m == m' then return s!"{← cells ds} <- {← cells ss}  ⟶  {← cells rs}"
    else return s!"{← store m} | {← cells ds} <- {← cells ss}  ⟶  {← store m'} | {← cells rs}"
  | Fault q _ a =>
    -- how it fails, where the rule says; the rules that find a failure inside
    -- a term pass on whichever it is
    let how :=
      if q.isConstOf ``FaultKind.error then "stops with an error"
      else if q.isConstOf ``FaultKind.unwritten then "reads what was never written"
      else if q.isAppOf ``Bounds.fault then "is outside the array"
      else "fails"
    return s!"{← term a} {how}"
  | LE.le _ _ a b => return s!"{← num a} <= {← num b}"
  | LT.lt _ _ a b => return s!"{← num a} < {← num b}"
  | Or a b => return s!"{← judgment a} or {← judgment b}"
  | Eq _ lhs rhs =>
    if let some r := (match_expr rhs with | Ty.labels r => some r | _ => none) then
      return s!"{← fallback lhs} are the labels of {← ty r}"
    match_expr lhs with
    | nth? _ xs k =>
      match_expr rhs with
      | Option.some _ r =>
        match_expr r with
        | Option.some _ v => return s!"{← fallback xs}({← num k}) = {← term v}"
        | Option.none _ => return s!"{← fallback xs}({← num k}) is unwritten"
        | Obj.array _ => return s!"{← fallback xs}(#{← num k}) = {← obj r}"
        | Obj.farray _ => return s!"{← fallback xs}(#{← num k}) = {← obj r}"
        | Obj.record _ _ => return s!"{← fallback xs}(#{← num k}) = {← obj r}"
        | Obj.variant _ _ => return s!"{← fallback xs}(#{← num k}) = {← obj r}"
        | _ => return s!"{← fallback xs}({← num k}) = {← fallback r}"
      | _ => fallback e
    | idx? ls l =>
      match_expr rhs with
      | Option.some _ k => return s!"{← fallback l} is member {← fallback k} of {← labels ls}"
      | _ => fallback e
    | Ty.isRow r => return s!"{← ty r} is a list of members"
    | Ty.rowSub r r' => return s!"every member of {← ty r} is in {← ty r'}"
    | lookup g x =>
      match_expr rhs with
      | Option.some _ a => return s!"{← fallback g}({← fallback x}) = {← ty a}"
      | _ => fallback e
    | Ty.field? r l =>
      match_expr rhs with
      | Option.some _ a => return s!"({← fallback l}:{← ty a}) in {← ty r}"
      | _ => fallback e
    | Op1.sig o =>
      match_expr rhs with
      | Option.some _ pr =>
        match_expr pr with
        | Prod.mk _ _ p r => return s!"{← fallback o} : {← prim p} -> {← prim r}"
        | _ => fallback e
      | _ => fallback e
    | Op2.sig o =>
      match_expr rhs with
      | Option.some _ pr =>
        match_expr pr with
        | Prod.mk _ _ p r => return s!"{← fallback o} : ({← prim p} * {← prim p}) -> {← prim r}"
        | _ => fallback e
      | _ => fallback e
    | Op1.eval o c =>
      match_expr rhs with
      | Option.some _ r => return s!"{← fallback o}({← fallback c}) = {← fallback r}"
      | _ => fallback e
    | Op2.eval o c1 c2 =>
      match_expr rhs with
      | Option.some _ r =>
        return s!"{← fallback o}({← fallback c1}, {← fallback c2}) = {← fallback r}"
      | Option.none _ =>
        return s!"{← fallback o}({← fallback c1}, {← fallback c2}) is undefined"
      | _ => fallback e
    | _ => fallback e
  | _ => fallback e

/-- The rule a constructor states: its premises and its conclusion. -/
def rule (ctor : Name) : MetaM (Array String × String) := do
  let info ← getConstInfoCtor ctor
  forallTelescope info.type fun xs concl => do
    let mut premises := #[]
    for x in xs do
      let decl ← x.fvarId!.getDecl
      if decl.binderInfo.isExplicit && (← isProp decl.type) then
        premises := premises.push (← judgment decl.type)
    return (premises, ← judgment concl)

/-- A rule laid out with its premises over a line and its conclusion under it. -/
def ruleBlock (ctor : Name) : MetaM String := do
  let (premises, concl) ← rule ctor
  let top := "     ".intercalate premises.toList
  let width := max top.length concl.length
  let bar := "".pushn '-' width
  let body := if premises.isEmpty then s!"   {bar}\n   {concl}" else s!"   {top}\n   {bar}\n   {concl}"
  let doc := match ← findDocString? (← getEnv) ctor with
    | some d =>
      -- the docstrings mark code with one backquote, reStructuredText with two
      "\n" ++ (" ".intercalate ((d.trim.splitOn "\n").map String.trim)).replace "`" "``" ++ "\n"
    | none => ""
  return s!"``{ctor.getString!}``\n{doc}\n.. code-block:: text\n\n{body}\n"

/-- Every rule of an inductive relation, in declaration order. -/
def rules (ind : Name) (keep : Name → Bool := fun _ => true) : MetaM String := do
  let info ← getConstInfoInduct ind
  let blocks ← (info.ctors.filter keep).mapM ruleBlock
  return "\n".intercalate blocks

def heading (title : String) (underline : Char) : String :=
  s!"{title}\n{"".pushn underline title.length}\n"

/-- The constructors of `Step` that compute; the rest evaluate inside a term. -/
def computes (ctor : Name) : Bool :=
  [``Step.op1Eval, ``Step.op2Eval, ``Step.iteTrue, ``Step.iteFalse, ``Step.beta, ``Step.betaFix, ``Step.letV, ``Step.mkRecNil, ``Step.mkRecCons, ``Step.mkArgCons,
   ``Step.projRead, ``Step.projWrite, ``Step.mkInj, ``Step.caseHere, ``Step.caseThere,
   ``Step.mkNil, ``Step.mkCons,
   ``Step.newArray, ``Step.read, ``Step.cell, ``Step.cellNew, ``Step.length, ``Step.write,
   ``Step.newFarray, ``Step.newRecord, ``Step.fread, ``Step.flength, ``Step.fwrite, ``Step.fcopy,
   ``Step.unrollRoll, ``Step.vliftV, ``Step.unpackPack].contains ctor

def page : MetaM String := do
  let mut out := ".. This page is generated from lean/ by lean/gen-doc.sh. Do not edit it.\n\n"
  out := out ++ heading "Typing Rules" '*' ++ "
This page states the typing rules for the core of the language, and how the
terms of that core evaluate. It is generated from the Lean model in ``lean/``,
where the rules are proved sound: a closed, well-typed term never reaches a
state the rules give no meaning to. The failures the types do not rule out
are listed under \"Failures the types allow\".

The model covers part of the language. Type classes and every other
constraint, type inference, assignment to anything but an array element or a
record member, and polymorphic top-level definitions are outside it; ``lean/README.md`` lists what is covered and how the model's
terms relate to the syntax you write.

The rules describe a program after the compiler has resolved its overloaded
names. Where you write ``1 + 2``, the rules see the built-in operator the
``Add`` instance for ``int`` stands for, applied to two constants.

" ++ heading "Reading the rules" '=' ++ "
A rule says that the judgment under the line holds when every judgment over
it does. ``Γ ⊢ e : T`` reads \"in context ``Γ``, the term ``e`` has type
``T``\"; a context lists the types of the variables in scope, and ``·`` is
the empty one. ``e ⟶ e'`` reads \"``e`` evaluates to ``e'`` in one step\".

Arrays and records can be written to, and Hobbes passes them and variants
around by reference. So they live in a store, ``μ``, and a term refers to one
by its address, ``#l``. ``μ(#l) = array cs`` says that the object at ``#l`` is
an array with the cells ``cs``, ``μ(#l) = fixed cs`` that it is a
fixed-length array with them, ``μ(#l) = record ls cs`` that it is a record
whose members have the labels ``ls`` and the cells ``cs``, and
``μ(#l) = |l = v|`` that it is a variant made with constructor ``l`` and
payload ``v``. ``cs(n) = v`` says that cell ``n`` holds ``v``; a cell of a new
array is unwritten until something is assigned to it, and is written ``_``. A
step that reads or changes the store is written ``μ | e ⟶ μ' | e'``, with the
store before and after; a step written without one leaves the store as it
was. ``μ, o`` is ``μ`` with one more object, whose address is ``#next(μ)``,
``μ[#l := o]`` is ``μ`` with the object at ``#l`` replaced, and
``μ[#l.k := c]`` is ``μ`` with cell ``k`` of that object replaced. In a typing
rule, ``S`` gives the type of the object at each address; a program as you
write it has no addresses in it.

The model has no variable names: a variable is the number of binders between
it and the one that binds it. The page writes ``x`` for the variable the
nearest binder introduces and ``f`` for the next one out, and ``t`` for the
type variable that ``^t.T`` and ``exists t.T`` bind. ``e[v/x]`` is ``e`` with
``v`` in place of ``x``, and ``T[W/t]`` is ``T`` with ``W`` in place of
``t``.

The model builds records and arrays one member at a time and takes variants
apart one constructor at a time. ``{l = e, ..r}`` is the record ``r`` with
member ``l`` added in front, ``(l = e, ..r)`` is the same for the arguments of
a call, which a function takes as one record, ``[e, ..a]`` is the array ``a`` with ``e`` added
in front, and ``case e of |l = x| b else x. r`` runs ``b`` when ``e`` was
built with ``l`` and otherwise runs ``r`` with ``x`` bound to ``e``. The
record, array and ``case`` forms you write are nestings of these.

``c`` is a constant of a primitive type and ``typeof(c)`` is that type. ``o``
is a built-in operator on constants: arithmetic and comparison at each of
``char``, ``byte``, ``short``, ``int``, ``long``, ``int128``, ``float`` and
``double`` (division at every one of those but ``char`` and ``byte``, and
remainder at ``short``, ``int``, ``long`` and ``int128``), the bitwise
operators and shifts at ``byte``, ``int``, ``long`` and ``int128``, negation, ``not``, and the conversions between
primitive types. ``o : p -> r`` gives an operator's argument and result types,
and ``o(c) = c'`` what it computes. An operator is *undefined* at some
constants: dividing an integer by zero, or the least integer of a type by -1,
and shifting by a distance that is negative or not less than the width of the
type.

" ++ heading "Typing" '=' ++ "\n" ++ (← rules ``HasType) ++ "\n"
    ++ heading "Values" '=' ++ "
A value is a term that is fully evaluated.\n\n" ++ (← rules ``Value) ++ "\n"
    ++ heading "Storing a value" '=' ++ "
A record, a variant or a fixed-length array that is put in an array, a record
or a variant is stored there by value: what is stored is a copy. Compiled code keeps such a
member inside the object it is a member of. Here the member is an object of
its own that only that one cell refers to, which comes to the same thing.
Everything else is *shared*: it is stored as it is.

``ds <- ss ⟶ rs`` reads \"storing the values ``ss`` in cells that hold ``ds``
leaves them holding ``rs``\". A cell that already holds a record has the new
record written over it member by member, so a reference to that member taken
earlier sees what was stored. A cell that holds a variant keeps its variant
when the one stored has the same constructor.\n\n"
    ++ (← rules ``Shared) ++ "\n" ++ (← rules ``CopyAll) ++ "\n"
    ++ heading "Evaluation" '=' ++ "
Evaluation is call-by-value and left to right.\n\n"
    ++ heading "Computation" '-' ++ "\n" ++ (← rules ``Step computes) ++ "\n"
    ++ heading "Evaluation inside a term" '-' ++ "\n"
    ++ (← rules ``Step (fun c => !computes c)) ++ "\n"
    ++ heading "Failures the types allow" '=' ++ "
A term fails when the next thing it would do is one of these.

An index that is outside its array is the first. Hobbes compares the index of
``a[i]`` and of ``a[i] <- v`` with the length of ``a`` and stops the program
with an error. A compiler that was told to leave the comparison out
(``cc::checkArrayBounds``) does not: the index is then *unchecked*, and the
compiled code reads or writes memory that is not the array's. The model has
both kinds of index, with the same typing and evaluation rules.

The length of a fixed-length array, ``[:a|n:]``, is part of its type, and
that is what the index of ``saelem(a, i)`` and of ``saelem(a, i) <- v`` is
compared with, under the same setting.

Hobbes also stops a program that asks for an array of negative length, and
one that uses an operator where it is undefined: the compiled code tests the
divisor and the shift distance first (unless ``cc::checkArithmetic`` told the
compiler to leave the tests out). It does not check for a read of a new
array's element before anything was written to it; what the compiled code
does then is not defined.\n\n"
    ++ (← rules ``Fault) ++ "\n"
    ++ heading "What is proved" '=' ++ "
A store *agrees with* ``S`` when it has an object at every address ``S`` gives
a type to, and the object is what the type says: an array whose written cells
hold values of its element type, a record with a member of the right type for
each member of its type, or a variant with a payload of its constructor's
type.

**Progress.** If ``· ⊢ e : T`` and the store agrees with ``S``, then ``e`` is
a value, or takes a step, or fails.

**Preservation.** If ``· ⊢ e : T``, the store agrees with ``S``, and ``e``
takes a step, then the result has type ``T`` and the new store agrees with
``S`` extended by the types of the objects the step made.

**Type safety.** If ``· ⊢ e : T`` and ``e``, starting with an empty store,
evaluates to ``e'`` in any number of steps, then ``e'`` is a value, or takes
another step, or fails.

**No index outside an array.** If every index in ``e`` is checked and ``e``,
starting with an empty store, evaluates to ``e'`` in any number of steps, then
``e'`` is not about to read or write an array at an index the array does not
have: where an index is outside its array, the program stops with an error.
This needs no typing of ``e``.
"
  return out

end HobbesCore.DocGen

open HobbesCore.DocGen in
#eval show MetaM Unit from do
  let some path ← IO.getEnv "HOBBES_TYPERULES_OUT"
    | throwError "set HOBBES_TYPERULES_OUT to the file to write"
  IO.FS.writeFile path (← page)
