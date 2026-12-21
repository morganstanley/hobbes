/-
difftest: checks what the Hobbes compiler did with its test expressions
against the model.

usage: lake exe difftest cases.sexp [--verbose] [--min-agree N] [--expect-differ]

Reads the file hobbes-lean-export writes (lean/difftest/export.C). For every
expression the compiler's typed tree could be written in the model's terms:

  * `infer` has to give the tree the type the compiler gave it. `infer_sound`
    then makes that a typing derivation in the model;
  * where the compiled code returned a value of primitive type, `run` has to
    reach the same constant. `run_steps` makes that an evaluation in the
    model.

Exits with status 1 if any expression disagrees, or if fewer than
`--min-agree` agree (so that an exporter that stops recognising expressions
does not pass by checking nothing). With `--expect-differ` the file is a list
of known disagreements, and status 1 means one of them no longer disagrees.
-/
import Std.Data.HashMap
import HobbesCore

open HobbesCore

/-! ## Reading the file -/

inductive Sexp where
  | atom (s : String)
  | str (s : String)
  | list (xs : List Sexp)
  deriving Inhabited

def skipWs : List Char → List Char
  | c :: cs => if c.isWhitespace then skipWs cs else c :: cs
  | [] => []

partial def parseStr (acc : String) : List Char → Except String (String × List Char)
  | '\\' :: c :: cs => parseStr (acc.push c) cs
  | '"' :: cs => .ok (acc, cs)
  | c :: cs => parseStr (acc.push c) cs
  | [] => .error "a string that does not end"

mutual

partial def parseSexp (cs : List Char) : Except String (Sexp × List Char) :=
  match skipWs cs with
  | '(' :: rest => do
    let (xs, rest) ← parseList #[] rest
    pure (.list xs.toList, rest)
  | '"' :: rest => do
    let (s, rest) ← parseStr "" rest
    pure (.str s, rest)
  | ')' :: _ => .error "a ) with nothing open"
  | [] => .error "the end of the line inside an expression"
  | cs =>
    let (a, rest) := cs.span (fun c => !c.isWhitespace && c != '(' && c != ')')
    pure (.atom (String.mk a), rest)

partial def parseList (acc : Array Sexp) (cs : List Char) :
    Except String (Array Sexp × List Char) :=
  match skipWs cs with
  | ')' :: rest => pure (acc, rest)
  | [] => .error "a ( that is never closed"
  | cs => do
    let (x, rest) ← parseSexp cs
    parseList (acc.push x) rest

end

/-! ## From the file's notation to the model -/

def toNat (s : String) : Except String Nat :=
  match s.toNat? with
  | some n => pure n
  | none => .error s!"expected a number, not {s}"

def toInt (s : String) : Except String Int :=
  match s.toInt? with
  | some n => pure n
  | none => .error s!"expected a number, not {s}"

def toPrim : String → Option Prim
  | "unit" => some .unit
  | "bool" => some .bool
  | "char" => some .char
  | "byte" => some .byte
  | "short" => some .short
  | "int" => some .int
  | "long" => some .long
  | "float" => some .float
  | "double" => some .double
  | _ => none

mutual

partial def toTy : Sexp → Except String Ty
  | .atom a =>
    match toPrim a with
    | some p => pure (.prim p)
    | none => .error s!"unknown type {a}"
  | .list [.atom "tv", .atom n] => return .var (← toNat n)
  | .list [.atom "fn", a, b] => return .fn (← toTy a) (← toTy b)
  | .list [.atom "arr", a] => return .arr (← toTy a)
  | .list (.atom "rec" :: ms) => return .record (← toRow ms)
  | .list (.atom "variant" :: ms) => return .variant (← toRow ms)
  | .list [.atom "mu", t] => return .mu (← toTy t)
  | .list [.atom "ex", t] => return .ex (← toTy t)
  | _ => .error "a type the model does not have"

partial def toRow : List Sexp → Except String Ty
  | [] => pure .rowNil
  | .list [.str l, t] :: rest => return .rowCons l (← toTy t) (← toRow rest)
  | _ => .error "a malformed row"

end

/-- The type prefix of a built-in operator's name, as in `iadd` or `dlt`. -/
def opPrims : List (String × Prim) :=
  [("c", .char), ("b", .byte), ("s", .short), ("i", .int), ("l", .long),
   ("f", .float), ("d", .double)]

/--
The model's operator for a built-in the compiler binds under `name`
(lib/hobbes/eval/func.C). An operator the model does not have at a type
(division at `char`, say, or a shift at `short`) gets no signature from
`Op2.sig`, and the model's checker then rejects the term.
-/
def toOp2 (name : String) : Option Op2 :=
  opPrims.findSome? fun (pre, p) =>
    if name.startsWith pre then
      match name.drop pre.length with
      | "add" => some (.arith .add p)
      | "sub" => some (.arith .sub p)
      | "mul" => some (.arith .mul p)
      | "div" => some (.arith .div p)
      | "rem" => some (.arith .rem p)
      | "and" => some (.bit .and p)
      | "or" => some (.bit .or p)
      | "xor" => some (.bit .xor p)
      | "shl" => some (.bit .shl p)
      | "lshr" => some (.bit .lshr p)
      | "ashr" => some (.bit .ashr p)
      | "eq" => some (.cmp .eq p)
      | "neq" => some (.cmp .neq p)
      | "lt" => some (.cmp .lt p)
      | "lte" => some (.cmp .lte p)
      | "gt" => some (.cmp .gt p)
      | "gte" => some (.cmp .gte p)
      | _ => none
    else none

def toOp1 : String → Option Op1
  | "not" => some .not
  | "sneg" => some (.neg .short)
  | "ineg" => some (.neg .int)
  | "lneg" => some (.neg .long)
  | "fneg" => some (.neg .float)
  | "dneg" => some (.neg .double)
  | "b2i" => some (.conv .b2i)
  | "b2l" => some (.conv .b2l)
  | "i2d" => some (.conv .i2d)
  | "i2f" => some (.conv .i2f)
  | "i2l" => some (.conv .i2l)
  | "l2d" => some (.conv .l2d)
  | "l2f" => some (.conv .l2f)
  | "s2i" => some (.conv .s2i)
  | "f2d" => some (.conv .f2d)
  | "tl2i" => some (.conv .tl2i)
  | "ti2s" => some (.conv .ti2s)
  | "ti2b" => some (.conv .ti2b)
  | "tl2b" => some (.conv .tl2b)
  | "c2l" => some (.conv .c2l)
  | _ => none

def toConst : Sexp → Except String (Option Const)
  | .list [.atom "unit"] => pure (some .unit)
  | .list [.atom "bool", .atom "true"] => pure (some (.bool true))
  | .list [.atom "bool", .atom "false"] => pure (some (.bool false))
  | .list [.atom "char", .atom n] => return some (.char (UInt8.ofNat (← toNat n)))
  | .list [.atom "byte", .atom n] => return some (.byte (UInt8.ofNat (← toNat n)))
  | .list [.atom "short", .atom n] => return some (.short (Int16.ofInt (← toInt n)))
  | .list [.atom "int", .atom n] => return some (.int (Int32.ofInt (← toInt n)))
  | .list [.atom "long", .atom n] => return some (.long (Int64.ofInt (← toInt n)))
  | .list [.atom "float", .atom n] => return some (.float (Float32.ofBits (UInt32.ofNat (← toNat n))))
  | .list [.atom "double", .atom n] => return some (.double (Float.ofBits (UInt64.ofNat (← toNat n))))
  | _ => pure none

partial def toTerm (s : Sexp) : Except String ATerm := do
  if let some c ← toConst s then
    return .lit c
  match s with
  | .list [.atom "v", .atom n] => return .var (← toNat n)
  | .list [.atom "op1", .str name, a] =>
    match toOp1 name with
    | some o => return .op1 o (← toTerm a)
    | none => .error s!"no operator {name} in the model"
  | .list [.atom "op2", .str name, a, b] =>
    match toOp2 name with
    | some o => return .op2 o (← toTerm a) (← toTerm b)
    | none => .error s!"no operator {name} in the model"
  | .list [.atom "if", c, t, e] => return .ite (← toTerm c) (← toTerm t) (← toTerm e)
  | .list [.atom "lam", a, b] => return .lam (← toTy a) (← toTerm b)
  | .list [.atom "fix", a, r, b] => return .fixfn (← toTy a) (← toTy r) (← toTerm b)
  | .list [.atom "app", f, a] => return .app (← toTerm f) (← toTerm a)
  | .list [.atom "let", e, b] => return .let_ (← toTerm e) (← toTerm b)
  | .list [.atom "rnil"] => return .recNil
  | .list [.atom "rcons", .str l, e, r] => return .recCons l (← toTerm e) (← toTerm r)
  | .list [.atom "proj", e, .str l] => return .proj (← toTerm e) l
  | .list [.atom "inj", t, .str l, e] =>
    match ← toTy t with
    | .variant r => return .inj r l (← toTerm e)
    | _ => .error "a constructor at a type that is not a variant"
  | .list [.atom "vcase", e, .str l, b, r] =>
    return .vcase (← toTerm e) l (← toTerm b) (← toTerm r)
  | .list [.atom "absurd", t, e] => return .absurd (← toTy t) (← toTerm e)
  | .list [.atom "anil", t] => return .arrNil (← toTy t)
  | .list [.atom "acons", e, a] => return .arrCons (← toTerm e) (← toTerm a)
  | .list [.atom "aidx", a, i] => return .aidx (← toTerm a) (← toTerm i)
  | .list [.atom "alen", a] => return .alen (← toTerm a)
  | .list [.atom "anew", t, n] => return .anew (← toTy t) (← toTerm n)
  | .list [.atom "aset", a, i, v] => return .aset (← toTerm a) (← toTerm i) (← toTerm v)
  | .list [.atom "roll", t, e] =>
    match ← toTy t with
    | .mu b => return .roll b (← toTerm e)
    | _ => .error "a roll at a type that is not recursive"
  -- (the type is the recursive type unrolled, which the model's rule finds for itself)
  | .list [.atom "unroll", _, e] => return .unroll (← toTerm e)
  | .list [.atom "pack", t, e] =>
    match ← toTy t with
    | .ex b => return .pack b (← toTerm e)
    | _ => .error "a pack at a type that is not existential"
  | .list [.atom "unpack", e, b] => return .unpack (← toTerm e) (← toTerm b)
  | _ => .error "a term the model does not have"

/-! ## Checking a case -/

/-- Whether two constants are the same, bit for bit. -/
def sameConst : Const → Const → Bool
  | .unit, .unit => true
  | .bool a, .bool b => a == b
  | .char a, .char b => a == b
  | .byte a, .byte b => a == b
  | .short a, .short b => a == b
  | .int a, .int b => a == b
  | .long a, .long b => a == b
  | .float a, .float b => a.toBits == b.toBits
  | .double a, .double b => a.toBits == b.toBits
  | _, _ => false

def showConst : Const → String
  | .unit => "()"
  | .bool b => toString b
  | .char c => s!"char {c}"
  | .byte b => s!"byte {b}"
  | .short n => toString n
  | .int n => toString n
  | .long n => s!"{n}L"
  | .float x => toString x
  | .double x => toString x

inductive Outcome where
  /-- The model gives the compiler's type and the compiled code's value. -/
  | agree
  /-- The model gives the compiler's type; the result is not a constant to compare. -/
  | agreeType
  /-- The model gives the compiler's type to an expression that uses names its
  test bound, taking each at the type the compiler has for it. -/
  | agreeOpen
  /-- The exporter or the model has no counterpart for part of the expression. -/
  | outside (why : String)
  /-- The model and the compiler disagree. -/
  | differ (why : String)

/-- More steps than any test expression needs. -/
def fuel : Nat := 1000000

def check (term type value : Sexp) : Outcome :=
  match toTerm term, toTy type with
  | .error why, _ => .outside why
  | _, .error why => .outside why
  | .ok a, .ok t =>
    match infer [] a with
    | none => .differ "the compiler typed it, the model's rules do not"
    | some t' =>
      if t' ≠ t then .differ s!"the compiler's type is {repr t}, the model's is {repr t'}"
      else
        match toConst value with
        | .ok (some expected) =>
          match run fuel [] a.erase with
          | (_, .lit got) =>
            if sameConst got expected then .agree
            else .differ s!"the compiled code returned {showConst expected}, the model {showConst got}"
          | (store, stopped) =>
            if (step? store stopped).isSome then .differ "the model did not finish evaluating it"
            else .differ "the model's evaluation stops before reaching a constant"
        | _ => .agreeType

/--
An expression with free variables: the names it takes from its test, at the
types in `globals`. There is nothing to run, so only the type is checked.
-/
def checkOpen (globals : List Sexp) (term type : Sexp) : Outcome :=
  match globals.mapM toTy, toTerm term, toTy type with
  | .error why, _, _ => .outside why
  | _, .error why, _ => .outside why
  | _, _, .error why => .outside why
  | .ok Γ, .ok a, .ok t =>
    match infer Γ a with
    | none => .differ "the compiler typed it, the model's rules do not"
    | some t' =>
      if t' ≠ t then .differ s!"the compiler's type is {repr t}, the model's is {repr t'}"
      else .agreeOpen

def checkLine (line : String) : Except String (String × Outcome) := do
  let (s, _) ← parseSexp line.toList
  match s with
  | .list [.atom "case", .str src, term, type, value] => pure (src, check term type value)
  | .list [.atom "open", .str src, .list globals, term, type] => pure (src, checkOpen globals term type)
  | .list [.atom "skip", .str src, .str why] => pure (src, .outside why)
  | _ => .error "expected (case ...), (open ...) or (skip ...)"

/-! ## Mutants

The check above is only worth something if it notices a wrong translation: an
exporter that wrote the wrong operator, constant or variable for a compiler
term. `--mutate` measures that. It takes each expression that agrees on type
and value, makes every term that differs from the exported one in one place,
and counts how many of them the check tells apart from the original.
-/

def bumpConst : Const → Option Const
  | .unit => none
  | .bool b => some (.bool !b)
  | .char c => some (.char (c + 1))
  | .byte b => some (.byte (b + 1))
  | .short n => some (.short (n + 1))
  | .int n => some (.int (n + 1))
  | .long n => some (.long (n + 1))
  | .float x => some (.float (x + 1))
  | .double x => some (.double (x + 1))

/-- Another operator with the same signature. -/
def swapOp2 : Op2 → Op2
  | .arith .add p => .arith .sub p
  | .arith .sub p => .arith .add p
  | .arith .mul p => .arith .add p
  | .arith .div p => .arith .mul p
  | .arith .rem p => .arith .div p
  | .cmp .eq p => .cmp .neq p
  | .cmp .neq p => .cmp .eq p
  | .cmp .lt p => .cmp .lte p
  | .cmp .lte p => .cmp .lt p
  | .cmp .gt p => .cmp .gte p
  | .cmp .gte p => .cmp .gt p
  | .bit .and p => .bit .or p
  | .bit .or p => .bit .and p
  | .bit .xor p => .bit .or p
  | .bit .shl p => .bit .lshr p
  | .bit .lshr p => .bit .ashr p
  | .bit .ashr p => .bit .lshr p

/-- Operators that give the same result with their arguments in the other order. -/
def commutes : Op2 → Bool
  | .arith .add _ | .arith .mul _ => true
  | .cmp .eq _ | .cmp .neq _ => true
  | .bit .and _ | .bit .or _ | .bit .xor _ => true
  | _ => false

/--
Whether a term is what the exporter writes for `packLong`: eight characters,
each widened, shifted and combined with `or`. That expansion is the exporter's
own and not a translation of a compiler term, and the strings the tests match
are short, so most changes to it change nothing. It is left as it is.
-/
def isPackLong : ATerm → Bool
  | .op2 (.bit .or .long) (.op2 (.bit .shl .long) (.op1 (.conv .c2l) _) (.lit _)) _ => true
  | _ => false

/--
Every term that differs from the given one in one place, with the kind of
change. Changes that cannot matter are left out: the arguments of an operator
that commutes, and the inside of a `packLong`.
-/
partial def mutants : ATerm → List (String × ATerm)
  | .var x =>
    ("another variable", .var (x + 1)) :: (if x > 0 then [("another variable", .var (x - 1))] else [])
  | .lit c => (bumpConst c).toList.map fun c' => ("another constant", .lit c')
  | .op1 o a => ("an operator left out", a) :: sub a (.op1 o ·)
  | .op2 o a b =>
    if isPackLong (.op2 o a b) then []
    else
      ("another operator", .op2 (swapOp2 o) a b)
        :: (if commutes o then [] else [("arguments in the other order", .op2 o b a)])
        ++ sub a (.op2 o · b) ++ sub b (.op2 o a ·)
  | .ite c t e =>
    ("branches in the other order", .ite c e t)
      :: sub c (.ite · t e) ++ sub t (.ite c · e) ++ sub e (.ite c t ·)
  | .lam A b => sub b (.lam A ·)
  | .fixfn A B b => sub b (.fixfn A B ·)
  | .app f a => sub f (.app · a) ++ sub a (.app f ·)
  | .let_ e b => sub e (.let_ · b) ++ sub b (.let_ e ·)
  | .recNil => []
  | .recCons l e r => sub e (.recCons l · r) ++ sub r (.recCons l e ·)
  | .proj e l => sub e (.proj · l)
  | .inj R l e => sub e (.inj R l ·)
  | .vcase e l b r => sub e (.vcase · l b r) ++ sub b (.vcase e l · r) ++ sub r (.vcase e l b ·)
  | .absurd T e => sub e (.absurd T ·)
  | .arrNil _ => []
  | .arrCons e a => sub e (.arrCons · a) ++ sub a (.arrCons e ·)
  | .aidx a i => sub a (.aidx · i) ++ sub i (.aidx a ·)
  | .alen a => sub a (.alen ·)
  | .anew A n => sub n (.anew A ·)
  | .aset a i v => sub a (.aset · i v) ++ sub i (.aset a · v) ++ sub v (.aset a i ·)
  | .roll T e => sub e (.roll T ·)
  | .unroll e => sub e (.unroll ·)
  | .pack T e => sub e (.pack T ·)
  | .unpack e b => sub e (.unpack · b) ++ sub b (.unpack e ·)
where
  sub (a : ATerm) (wrap : ATerm → ATerm) : List (String × ATerm) :=
    (mutants a).map fun (kind, a') => (kind, wrap a')

inductive Caught where
  /-- The model gives the changed term no type, or another type. -/
  | byType
  /-- The model evaluates the changed term to another value, or to none. -/
  | byValue
  /-- The changed term has the original's type and value. -/
  | notCaught

/-- Fewer steps than `fuel`: a changed term may well not stop. -/
def mutantFuel : Nat := 20000

def checkMutant (a : ATerm) (t : Ty) (expected : Const) : Caught :=
  match infer [] a with
  | none => .byType
  | some t' =>
    if t' ≠ t then .byType
    else match run mutantFuel [] a.erase with
      | (_, .lit got) => if sameConst got expected then .notCaught else .byValue
      | _ => .byValue

structure Tally where
  byType : Nat := 0
  byValue : Nat := 0
  notCaught : Nat := 0

def Tally.total (t : Tally) : Nat := t.byType + t.byValue + t.notCaught

def Tally.add (t : Tally) : Caught → Tally
  | .byType => { t with byType := t.byType + 1 }
  | .byValue => { t with byValue := t.byValue + 1 }
  | .notCaught => { t with notCaught := t.notCaught + 1 }

def percent (n total : Nat) : Nat := if total == 0 then 100 else n * 100 / total

/-- The `--mutate` mode: how many one-place changes to the exported terms the check notices. -/
def mutate (path : String) (lines : Array String) (verbose : Bool) (minCaught : Nat) : IO UInt32 := do
  let mut kinds : Std.HashMap String Tally := {}
  let mut all : Tally := {}
  let mut sources := 0
  for line in lines do
    let .ok (s, _) := parseSexp line.toList
      | IO.eprintln s!"cannot read a line of {path}\n  {line}"
        return 2
    let .list [.atom "case", .str src, term, type, value] := s | continue
    let (.ok a, .ok t, .ok (some expected)) := (toTerm term, toTy type, toConst value) | continue
    let .agree := check term type value | continue
    sources := sources + 1
    for (kind, a') in mutants a do
      let caught := checkMutant a' t expected
      kinds := kinds.insert kind ((kinds.getD kind {}).add caught)
      all := all.add caught
      if verbose then
        if let .notCaught := caught then IO.println s!"not caught  {src}\n              {kind}"
  IO.println s!"{all.total} changed terms, from {sources} expressions that agree on type and value"
  IO.println s!"  {all.byType} caught by the type"
  IO.println s!"  {all.byValue} caught by the value"
  IO.println s!"  {all.notCaught} not caught"
  IO.println s!"by the kind of change (caught of all):"
  for (kind, t) in kinds.toArray.qsort (fun a b => a.1 < b.1) do
    IO.println s!"  {t.byType + t.byValue} of {t.total}  {kind}"
  let caught := percent (all.byType + all.byValue) all.total
  if caught < minCaught then
    IO.println s!"expected the check to catch at least {minCaught}% of the changed terms, it caught {caught}%"
    return 1
  return 0

/-- Group reasons that differ only in the name or type they mention. -/
def reasonKind (why : String) : String :=
  let kinds := ["the global ", "the type ", "no operator ",
    "a variant constructor at the type ", "a case over the type ", "failed to compile"]
  match kinds.find? (fun k => why.startsWith k) with
  | some k => k.trimRight ++ (if k.endsWith " " then " ..." else "")
  | none => why

/-- The number after `flag` on the command line, or 0. -/
def flagValue (flag : String) : List String → Nat
  | f :: v :: rest => if f == flag then v.toNat?.getD 0 else flagValue flag (v :: rest)
  | _ => 0

def main (args : List String) : IO UInt32 := do
  let verbose := args.contains "--verbose"
  let expectDiffer := args.contains "--expect-differ"
  let minAgree := flagValue "--min-agree" args
  let some path := args.head?
    | IO.eprintln "usage: difftest cases.sexp [--verbose] [--min-agree N] [--expect-differ] [--mutate [--min-caught PERCENT]]"
      return 2
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  if args.contains "--mutate" then
    return ← mutate path lines verbose (flagValue "--min-caught" args)
  let mut agree := 0
  let mut agreeType := 0
  let mut agreeOpen := 0
  let mut differ := 0
  let mut outside : Std.HashMap String Nat := {}
  let mut outsideCount := 0
  for line in lines do
    match checkLine line with
    | .error why =>
      IO.eprintln s!"cannot read a line of {path}: {why}\n  {line}"
      return 2
    | .ok (src, .agree) =>
      agree := agree + 1
      if verbose || expectDiffer then IO.println s!"agree       {src}"
    | .ok (src, .agreeType) =>
      agreeType := agreeType + 1
      if verbose || expectDiffer then IO.println s!"agree(type) {src}"
    | .ok (src, .agreeOpen) =>
      agreeOpen := agreeOpen + 1
      if verbose || expectDiffer then IO.println s!"agree(open) {src}"
    | .ok (src, .outside why) =>
      outsideCount := outsideCount + 1
      outside := outside.insert (reasonKind why) (outside.getD (reasonKind why) 0 + 1)
      if verbose || expectDiffer then IO.println s!"outside     {src}\n              {why}"
    | .ok (src, .differ why) =>
      differ := differ + 1
      if verbose || !expectDiffer then IO.println s!"DIFFER      {src}\n              {why}"
  IO.println s!"{lines.size} expressions"
  IO.println s!"  {agree} agree on type and value"
  IO.println s!"  {agreeType} agree on type (no primitive result to compare)"
  IO.println s!"  {agreeOpen} agree on type (uses names its test binds, so nothing to run)"
  IO.println s!"  {differ} differ"
  IO.println s!"  {outsideCount} outside the model{if outsideCount == 0 then "" else ":"}"
  for (why, n) in outside.toArray.qsort (fun a b => a.2 > b.2 || (a.2 == b.2 && a.1 < b.1)) do
    IO.println s!"    {n}  {why}"
  if expectDiffer then
    -- a list of known disagreements: one that stops disagreeing has to come off the list
    if differ != lines.size then
      IO.println "expected every expression here to differ from the model"
      return 1
    return 0
  if agree + agreeType + agreeOpen < minAgree then
    IO.println s!"expected at least {minAgree} expressions inside the model to agree"
    return 1
  return if differ == 0 then 0 else 1
