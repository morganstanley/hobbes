/-
The model's type check of one expression the compiler has typed, as a library:
what `lake exe difftest` reads of the file hobbes-lean-export writes
(lean/difftest/export.C), and `infer` on it. `infer_sound` makes a type that
`infer` gives a typing derivation in the model.

`hobbes_lean_check` is the entry point for a C or C++ program that has this
library linked in (lean/difftest/leancheck.C): it takes one line of that file
and answers with one line.
-/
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
  | "int128" => some .int128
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
  | .list [.atom "farr", a, .atom n] => return .farr (← toTy a) (← toNat n)
  | .list [.atom "ptr", .str n] => return .ptr n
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
   ("i16", .int128), ("f", .float), ("d", .double)]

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
  | "i16neg" => some (.neg .int128)
  | "fneg" => some (.neg .float)
  | "dneg" => some (.neg .double)
  | "b2i" => some (.conv .b2i)
  | "b2l" => some (.conv .b2l)
  | "i2d" => some (.conv .i2d)
  | "i2f" => some (.conv .i2f)
  | "i2l" => some (.conv .i2l)
  | "l2d" => some (.conv .l2d)
  | "l2f" => some (.conv .l2f)
  | "l2i16" => some (.conv .l2i16)
  | "ti162l" => some (.conv .ti162l)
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
  | .list [.atom "int128", .atom n] => return some (.int128 (BitVec.ofInt 128 (← toInt n)))
  | .list [.atom "float", .atom n] => return some (.float (Float32.ofBits (UInt32.ofNat (← toNat n))))
  | .list [.atom "double", .atom n] => return some (.double (Float.ofBits (UInt64.ofNat (← toNat n))))
  | _ => pure none

/-- What `newPrimZ` gives at a type: a zero, or a record of zeros. -/
partial def zeroTerm : Ty → Except String ATerm
  | .prim .unit => pure (.lit .unit)
  | .prim .bool => pure (.lit (.bool false))
  | .prim .char => pure (.lit (.char 0))
  | .prim .byte => pure (.lit (.byte 0))
  | .prim .short => pure (.lit (.short 0))
  | .prim .int => pure (.lit (.int 0))
  | .prim .long => pure (.lit (.long 0))
  | .prim .int128 => pure (.lit (.int128 0))
  | .prim .float => pure (.lit (.float (Float32.ofBits 0)))
  | .prim .double => pure (.lit (.double (Float.ofBits 0)))
  | .record R => zeroRow R
  -- a zeroed fixed-length array of a primitive type is the model's own term for one
  | .farr (.prim p) n => pure (.fnewz p n)
  -- one of no elements has none to zero
  | .farr A 0 => pure (.fnew A 0)
  -- at another element type, a new fixed-length array with a zero written to each element
  | .farr A n => do
    let z ← zeroTerm A
    let writes := (List.range n).foldr
      (fun i (rest : Nat → ATerm) (d : Nat) =>
        .let_ (.fset .checked (.var d) (.lit (.long (Int64.ofNat i))) z) (rest (d + 1)))
      (fun d => .var d)
    return .let_ (.fnew A n) (writes 0)
  | _ => .error "a zeroed value at a type that is not primitive, a record or a fixed-length array of such"
where
  zeroRow : Ty → Except String ATerm
    | .rowCons l t r => return .recCons l (← zeroTerm t) (← zeroRow r)
    | _ => pure .recNil

/--
`repeat` (`farray.hob`) at the element type `A`, with its types: the term
`repeatFn` of `HobbesCore/FillLoops.lean` is this one without them.
-/
def repeatA (A : Ty) : ATerm :=
  let args : Ty := .record (.rowCons ".f0" A (.rowCons ".f1" (.prim .long) .rowNil))
  let loop : Ty := .record (.rowCons ".f0" A (.rowCons ".f1" (.prim .long)
    (.rowCons ".f2" (.arr A) .rowNil)))
  .fixfn args (.arr A) (.app (.fixfn loop (.arr A)
    (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f1") (.alen (.proj (.var 0) ".f2")))
      (.proj (.var 0) ".f2")
      (.let_ (.aset .checked (.proj (.var 0) ".f2") (.proj (.var 0) ".f1") (.proj (.var 0) ".f0"))
        (.app (.var 2) (.argCons ".f0" (.proj (.var 1) ".f0") (.argCons ".f1"
          (.op2 (.arith .add .long) (.proj (.var 1) ".f1") (.lit (.long 1)))
          (.argCons ".f2" (.proj (.var 1) ".f2") .recNil)))))))
    (.argCons ".f0" (.proj (.var 0) ".f0") (.argCons ".f1" (.lit (.long 0))
      (.argCons ".f2" (.anew A (.proj (.var 0) ".f1")) .recNil))))

/--
What `newArrayZ(n)` gives at an element type that is a record of zeros `z`:
`repeat(z, n)`, an array with a copy of the record of zeros in each cell.
(The model's own term for a zeroed array, `Term.anewz`, is for primitive
element types. `repeat` is one of the functions proved to fill what they
allocate, so a program that makes a zeroed array of records is one the
theorems about allocation cover; it used to be read as a `newArray` and a
loop written out here, which they do not.)
-/
def zeroFilled (A : Ty) (z n : ATerm) : ATerm :=
  .app (repeatA A) (.argCons ".f0" z (.argCons ".f1" n .recNil))

/-- The members of a row, in order. -/
def rowMembers : Ty → List (String × Ty)
  | .rowCons l t r => (l, t) :: rowMembers r
  | _ => []

/--
What `newPrimZ` gives at a record with a member that has no zero in the model
(an array, whose zero is not an array at all): a new record with a zero
written to each member that has one, and the others not written.
-/
def zeroWhereKnown (R : Ty) : ATerm :=
  let writes := (rowMembers R).foldr
    (fun (l, t) (rest : Nat → ATerm) (d : Nat) =>
      match zeroTerm t with
      | .ok z => .let_ (.rset (.var d) l z) (rest (d + 1))
      | .error _ => rest d)
    (fun d => .var d)
  .let_ (.rnew R) (writes 0)

instance : Inhabited ATerm := ⟨.recNil⟩

/--
What makes a new record ready where it has records inside it, a function for
each member: `initN` of `FillNested.lean`, with its types. A member that is a
record is part of the record, so it is there to be written to before anything
is stored in it.
-/
partial def initA (R : Ty) : ATerm :=
  match R with
  | .rowCons l (.record Ri) _ =>
    .lam (.record R) (.let_ (.rset (.var 0) l (.rnew Ri))
      (.let_ (.app (initA Ri) (.proj (.var 1) l)) (.app (initA (Ty.tailRow R)) (.rtail (.var 2)))))
  | .rowCons _ _ _ => .lam (.record R) (.app (initA (Ty.tailRow R)) (.rtail (.var 0)))
  | _ => .lam (.record R) (.lit .unit)

/-- `newPrim()` at a record: nothing written to it, and the records inside it there. -/
def blankA (R : Ty) : ATerm :=
  if (rowMembers R).any (fun (_, t) => match t with | .record _ => true | _ => false) then
    .let_ (.rnew R) (.let_ (.app (initA R) (.var 0)) (.var 1))
  else .rnew R

partial def toTerm (s : Sexp) : Except String ATerm := do
  if let some c ← toConst s then
    return .lit c
  if let .list [.atom "rzero", t] := s then
    return ← zeroTerm (← toTy t)
  if let .list [.atom "rzerou", t] := s then
    match ← toTy t with
    | .record R => return zeroWhereKnown R
    | _ => throw "a zeroed record at a type that is not a record"
  if let .list [.atom "rnew", t] := s then
    match ← toTy t with
    | .record R => return blankA R
    | _ => throw "a new record at a type that is not a record"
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
  | .list [.atom "arg", .str l, e, r] => return .argCons l (← toTerm e) (← toTerm r)
  | .list [.atom "proj", e, .str l] => return .proj (← toTerm e) l
  | .list [.atom "rset", e, .str l, v] => return .rset (← toTerm e) l (← toTerm v)
  | .list [.atom "inj", t, .str l, e] =>
    match ← toTy t with
    | .variant r => return .inj r l (← toTerm e)
    | _ => .error "a constructor at a type that is not a variant"
  | .list [.atom "vcase", e, .str l, b, r] =>
    return .vcase (← toTerm e) l (← toTerm b) (← toTerm r)
  | .list [.atom "absurd", t, e] => return .absurd (← toTy t) (← toTerm e)
  | .list [.atom "anil", t] => return .arrNil (← toTy t)
  | .list [.atom "acons", e, a] => return .arrCons (← toTerm e) (← toTerm a)
  | .list [.atom "aidx", a, i] => return .aidx .checked (← toTerm a) (← toTerm i)
  | .list [.atom "aidxU", a, i] => return .aidx .unchecked (← toTerm a) (← toTerm i)
  | .list [.atom "acell", t, a, i] =>
    match ← toTy t with
    | .record R => return .acell .checked R (← toTerm a) (← toTerm i)
    | _ => .error "a member of an array's element that is not a record"
  | .list [.atom "acellU", t, a, i] =>
    match ← toTy t with
    | .record R => return .acell .unchecked R (← toTerm a) (← toTerm i)
    | _ => .error "a member of an array's element that is not a record"
  | .list [.atom "alen", a] => return .alen (← toTerm a)
  | .list [.atom "anew", t, n] => return .anew (← toTy t) (← toTerm n)
  -- (a zeroed array of a primitive type has that type's zero in each cell; at another
  -- element type the model has no zero to put there, and the cells are not written)
  | .list [.atom "anewz", t, n] =>
    match ← toTy t with
    | .prim p => return .anewz p (← toTerm n)
    | A =>
      match zeroTerm A with
      | .ok z => return zeroFilled A z (← toTerm n)
      | .error _ => return .anew A (← toTerm n)
  | .list [.atom "aset", a, i, v] =>
    return .aset .checked (← toTerm a) (← toTerm i) (← toTerm v)
  | .list [.atom "asetU", a, i, v] =>
    return .aset .unchecked (← toTerm a) (← toTerm i) (← toTerm v)
  | .list [.atom "acut", a, n] => return .acut (← toTerm a) (← toTerm n)
  | .list [.atom "fnew", t, .atom n] => return .fnew (← toTy t) (← toNat n)
  | .list [.atom "flen", a] => return .flen (← toTerm a)
  | .list [.atom "fidx", a, i] => return .fidx .checked (← toTerm a) (← toTerm i)
  | .list [.atom "fidxU", a, i] => return .fidx .unchecked (← toTerm a) (← toTerm i)
  | .list [.atom "fset", a, i, v] =>
    return .fset .checked (← toTerm a) (← toTerm i) (← toTerm v)
  | .list [.atom "fsetU", a, i, v] =>
    return .fset .unchecked (← toTerm a) (← toTerm i) (← toTerm v)
  | .list [.atom "fcopy", a, s, n] =>
    return .fcopy .checked (← toTerm a) (← toTerm s) (← toTerm n)
  | .list [.atom "fcopyU", a, s, n] =>
    return .fcopy .unchecked (← toTerm a) (← toTerm s) (← toTerm n)
  | .list [.atom "roll", t, e] =>
    match ← toTy t with
    | .mu b => return .roll b (← toTerm e)
    | _ => .error "a roll at a type that is not recursive"
  -- (the type is the recursive type unrolled, which the model's rule finds for itself)
  | .list [.atom "unroll", _, e] => return .unroll (← toTerm e)
  | .list [.atom "rtail", e] => return .rtail (← toTerm e)
  | .list [.atom "vlift", t, e] =>
    match ← toTy t with
    | .variant r => return .vlift r (← toTerm e)
    | _ => .error "a variant lifted to a type that is not a variant"
  | .list [.atom "pack", t, e] =>
    match ← toTy t with
    | .ex b => return .pack b (← toTerm e)
    | _ => .error "a pack at a type that is not existential"
  | .list [.atom "unpack", e, b] => return .unpack (← toTerm e) (← toTerm b)
  | _ => .error "a term the model does not have"

/-! ## The type check of a line -/

/-- What the model's type check says of one expression. -/
inductive TypeVerdict where
  /-- `infer` gives the expression the type the compiler gave it. -/
  | typed
  /-- `infer` gives it another type, the one here. -/
  | mistyped (model : Ty)
  /-- `infer` gives it no type. -/
  | untyped
  /-- The exporter or the model has no counterpart for part of the expression. -/
  | outside (why : String)
  /-- The line is not one the exporter writes. -/
  | malformed (why : String)

/-- The type check of a term, with the types of the names it takes from outside. -/
def typeCheck (globals : List Sexp) (term type : Sexp) : TypeVerdict :=
  match globals.mapM toTy, toTerm term, toTy type with
  | .error why, _, _ => .outside why
  | _, .error why, _ => .outside why
  | _, _, .error why => .outside why
  | .ok Γ, .ok a, .ok t =>
    match infer Γ a with
    | none => .untyped
    | some t' => if t' = t then .typed else .mistyped t'

/--
The type check of a line of the exporter's file: `(case SRC TERM TYPE VALUE)`,
`(open SRC (TYPE ...) TERM TYPE)` or `(skip SRC WHY)`.
-/
def typeCheckLine (line : String) : TypeVerdict :=
  match parseSexp line.toList with
  | .error why => .malformed why
  | .ok (s, _) =>
    match s with
    | .list [.atom "case", .str _, term, type, _] => typeCheck [] term type
    | .list [.atom "open", .str _, .list globals, term, type] => typeCheck globals term type
    | .list [.atom "skip", .str _, .str why] => .outside why
    | _ => .malformed "expected (case ...), (open ...) or (skip ...)"

/-- The verdict as one line of text: its first word says which it is. -/
def TypeVerdict.show : TypeVerdict → String
  | .typed => "typed"
  | .mistyped t => s!"mistyped {(repr t).pretty 1000000}"
  | .untyped => "untyped"
  | .outside why => s!"outside {why}"
  | .malformed why => s!"malformed {why}"

/--
The entry point from C: the verdict on one line of the exporter's file.
-/
@[export hobbes_lean_check]
def hobbesLeanCheck (line : String) : String := (typeCheckLine line).show

/-! The answers, on lines as the exporter writes them. -/

#guard hobbesLeanCheck "(case \"1+2\" (op2 \"iadd\" (int 1) (int 2)) int (int 3))" == "typed"
#guard (hobbesLeanCheck "(case \"1+2\" (op2 \"iadd\" (int 1) (int 2)) long (int 3))").startsWith
  "mistyped "
#guard hobbesLeanCheck "(case \"1+2L\" (op2 \"iadd\" (int 1) (long 2)) int (int 3))" == "untyped"
#guard hobbesLeanCheck "(open \"x\" (int) (v 0) int)" == "typed"
#guard hobbesLeanCheck "(open \"x\" (int) (v 1) int)" == "untyped"
#guard hobbesLeanCheck "(skip \"f(x)\" \"a call of a C++ function\")" ==
  "outside a call of a C++ function"
#guard hobbesLeanCheck "(case \"x\" (nonesuch) int (int 3))" == "outside a term the model does not have"
#guard (hobbesLeanCheck "(case \"x\"").startsWith "malformed "
#guard (hobbesLeanCheck "(other)").startsWith "malformed "
