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
(lib/hobbes/eval/func.C). Integer division is not in the model.
-/
def toOp2 (name : String) : Option Op2 :=
  opPrims.findSome? fun (pre, p) =>
    if name.startsWith pre then
      match name.drop pre.length with
      | "add" => some (.arith .add p)
      | "sub" => some (.arith .sub p)
      | "mul" => some (.arith .mul p)
      | "div" => if p = .float ∨ p = .double then some (.arith .div p) else none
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
  | .list [.atom "unroll", e] => return .unroll (← toTerm e)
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

def checkLine (line : String) : Except String (String × Outcome) := do
  let (s, _) ← parseSexp line.toList
  match s with
  | .list [.atom "case", .str src, term, type, value] => pure (src, check term type value)
  | .list [.atom "skip", .str src, .str why] => pure (src, .outside why)
  | _ => .error "expected (case ...) or (skip ...)"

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
    | IO.eprintln "usage: difftest cases.sexp [--verbose] [--min-agree N] [--expect-differ]"
      return 2
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  let mut agree := 0
  let mut agreeType := 0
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
  if agree + agreeType < minAgree then
    IO.println s!"expected at least {minAgree} expressions inside the model to agree"
    return 1
  return if differ == 0 then 0 else 1
