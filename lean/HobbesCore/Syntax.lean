/-
The syntax of the Hobbes core calculus: types, terms, and the renaming and
substitution operations on both.

Binders are de Bruijn indices: variable `0` is the nearest enclosing binder.
Types bind a variable under `mu` (recursive types, written `^x.T` in Hobbes)
and `ex` (existential types, written `exists x.T`). Terms bind a variable in
`lam`, `let_`, both branches of `vcase` and the body of `unpack`, and two in
`fixfn` (the argument is `0`, the function itself is `1`).
-/
namespace HobbesCore

/-! ## Primitive types, constants and operators -/

/-- The primitive types. -/
inductive Prim where
  | unit | bool | char | byte | short | int | long | int128 | float | double
  deriving DecidableEq, Repr

/--
Constants of the primitive types, at the width Hobbes stores them. `char` and
`byte` are both eight bits and compare as unsigned numbers. (Hobbes takes the
remainder of a `char` as a signed number; the model has no division at eight
bits.) An `int128` is its 128 bits, read as a signed number where that
matters: Lean has no machine type of that width.
-/
inductive Const where
  | unit
  | bool (b : Bool)
  | char (c : UInt8)
  | byte (b : UInt8)
  | short (n : Int16)
  | int (n : Int32)
  | long (n : Int64)
  | int128 (n : BitVec 128)
  | float (x : Float32)
  | double (x : Float)

/-- The type of a constant. -/
def Const.prim : Const → Prim
  | .unit => .unit
  | .bool _ => .bool
  | .char _ => .char
  | .byte _ => .byte
  | .short _ => .short
  | .int _ => .int
  | .long _ => .long
  | .int128 _ => .int128
  | .float _ => .float
  | .double _ => .double

/--
The zero of a primitive type: what `newArrayZ` and `newPrimZ` leave in memory
they have filled with zero bytes, read at that type.
-/
def Prim.zero : Prim → Const
  | .unit => .unit
  | .bool => .bool false
  | .char => .char 0
  | .byte => .byte 0
  | .short => .short 0
  | .int => .int 0
  | .long => .long 0
  | .int128 => .int128 0
  | .float => .float (Float32.ofBits 0)
  | .double => .double (Float.ofBits 0)

theorem Prim.zero_prim (p : Prim) : p.zero.prim = p := by cases p <;> rfl

/--
Arithmetic. Division and remainder of integers have no result when the
divisor is zero, or when the quotient does not fit (the least number divided
by -1): Hobbes stops with an error there, and the model gives the term no
step (see `Fault`). Remainder is for integers only. Division and remainder are
left out at `char` and `byte`, where Hobbes computes them as if the number were
signed.
-/
inductive Arith where
  | add | sub | mul | div | rem
  deriving DecidableEq, Repr

/--
Operations on the bits of an integer. A shift has no result unless the
distance is at least zero and less than the width of the type: Hobbes stops
with an error there. `lshr` fills with zeros and `ashr` with the sign bit.
-/
inductive Bit where
  | and | or | xor | shl | lshr | ashr
  deriving DecidableEq, Repr

inductive Cmp where
  | eq | neq | lt | lte | gt | gte
  deriving DecidableEq, Repr

/-- The built-in conversions, under the names Hobbes binds them to. -/
inductive Conv where
  | b2i | b2l | i2d | i2f | i2l | l2d | l2f | l2i16 | s2i | f2d | tl2i | ti162l | ti2s | ti2b
  | tl2b
  /-- A character read as a number from 0 to 255. Hobbes has no operator of
  this name: it is the step `packLong` takes with each of its characters. -/
  | c2l
  deriving DecidableEq, Repr

/-- Operators of one argument. -/
inductive Op1 where
  | neg (p : Prim)
  | not
  | conv (c : Conv)
  deriving DecidableEq, Repr

/-- Operators of two arguments, both of primitive type `p`. -/
inductive Op2 where
  | arith (o : Arith) (p : Prim)
  | cmp (o : Cmp) (p : Prim)
  | bit (o : Bit) (p : Prim)
  deriving DecidableEq, Repr

/-- The primitive types that have arithmetic and comparison. -/
def Prim.isArith : Prim → Bool
  | .unit | .bool => false
  | _ => true

def Conv.sig : Conv → Prim × Prim
  | .b2i => (.byte, .int)
  | .b2l => (.byte, .long)
  | .i2d => (.int, .double)
  | .i2f => (.int, .float)
  | .i2l => (.int, .long)
  | .l2d => (.long, .double)
  | .l2f => (.long, .float)
  | .l2i16 => (.long, .int128)
  | .ti162l => (.int128, .long)
  | .s2i => (.short, .int)
  | .f2d => (.float, .double)
  | .tl2i => (.long, .int)
  | .ti2s => (.int, .short)
  | .ti2b => (.int, .byte)
  | .tl2b => (.long, .byte)
  | .c2l => (.char, .long)

/-- The argument and result types of an operator, if it exists at its type. -/
def Op1.sig : Op1 → Option (Prim × Prim)
  | .neg .short => some (.short, .short)
  | .neg .int => some (.int, .int)
  | .neg .long => some (.long, .long)
  | .neg .int128 => some (.int128, .int128)
  | .neg .float => some (.float, .float)
  | .neg .double => some (.double, .double)
  | .neg _ => none
  | .not => some (.bool, .bool)
  | .conv c => some c.sig

/-- The type of both arguments and the result type, if the operator exists at its type. -/
def Op2.sig : Op2 → Option (Prim × Prim)
  | .arith .div .short => some (.short, .short)
  | .arith .div .int => some (.int, .int)
  | .arith .div .long => some (.long, .long)
  | .arith .div .int128 => some (.int128, .int128)
  | .arith .div .float => some (.float, .float)
  | .arith .div .double => some (.double, .double)
  | .arith .div _ => none
  | .arith .rem .short => some (.short, .short)
  | .arith .rem .int => some (.int, .int)
  | .arith .rem .long => some (.long, .long)
  | .arith .rem .int128 => some (.int128, .int128)
  | .arith .rem _ => none
  | .arith _ p => if p.isArith then some (p, p) else none
  | .cmp _ p => if p.isArith then some (p, .bool) else none
  | .bit _ .byte => some (.byte, .byte)
  | .bit _ .int => some (.int, .int)
  | .bit _ .long => some (.long, .long)
  | .bit _ .int128 => some (.int128, .int128)
  | .bit _ _ => none

/-- Integer arithmetic, which wraps around. No division or remainder. -/
def Arith.int {α : Type} [Add α] [Sub α] [Mul α] : Arith → α → α → Option α
  | .add, a, b => some (a + b)
  | .sub, a, b => some (a - b)
  | .mul, a, b => some (a * b)
  | .div, _, _ => none
  | .rem, _, _ => none

/--
Arithmetic on a signed integer type whose least number is `least`. Division
rounds toward zero and the remainder has the sign of the dividend, as the
machine's do. Neither has a result when the divisor is zero or when the least
number is divided by -1.
-/
def Arith.sint {α : Type} [Add α] [Sub α] [Mul α] [Div α] [Mod α] [Neg α] [OfNat α 0] [OfNat α 1]
    [BEq α] (least : α) : Arith → α → α → Option α
  | .div, a, b => if b == 0 || (a == least && b == -1) then none else some (a / b)
  | .rem, a, b => if b == 0 || (a == least && b == -1) then none else some (a % b)
  | o, a, b => o.int a b

/--
Arithmetic on an `int128`, as a signed number: the same as `Arith.sint` does
for the narrower types.
-/
def Arith.i128 : Arith → BitVec 128 → BitVec 128 → Option (BitVec 128)
  | .add, a, b => some (a + b)
  | .sub, a, b => some (a - b)
  | .mul, a, b => some (a * b)
  | .div, a, b => if b == 0 || (a == BitVec.intMin 128 && b == -1) then none else some (a.sdiv b)
  | .rem, a, b => if b == 0 || (a == BitVec.intMin 128 && b == -1) then none else some (a.srem b)

/-- Comparison of two `int128`s as signed numbers. -/
def Cmp.i128 : Cmp → BitVec 128 → BitVec 128 → Bool
  | .eq, a, b => a == b
  | .neq, a, b => a != b
  | .lt, a, b => a.slt b
  | .lte, a, b => a.sle b
  | .gt, a, b => b.slt a
  | .gte, a, b => b.sle a

/-- Floating point arithmetic. (There is no floating point remainder: `sig` has none.) -/
def Arith.flt {α : Type} [Add α] [Sub α] [Mul α] [Div α] : Arith → α → α → α
  | .add, a, b => a + b
  | .sub, a, b => a - b
  | .mul, a, b => a * b
  | .div, a, b => a / b
  | .rem, a, _ => a

/--
A bit operation, given the three shifts of its type. `inRange b` says that
`b` is a distance the type can be shifted by.
-/
def Bit.app {α : Type} [AndOp α] [OrOp α] [Xor α] (inRange : α → Bool) (shl lshr ashr : α → α → α) :
    Bit → α → α → Option α
  | .and, a, b => some (a &&& b)
  | .or, a, b => some (a ||| b)
  | .xor, a, b => some (a ^^^ b)
  | .shl, a, b => if inRange b then some (shl a b) else none
  | .lshr, a, b => if inRange b then some (lshr a b) else none
  | .ashr, a, b => if inRange b then some (ashr a b) else none

/--
Comparison. Every case is built from `<` and `==` so that the floating point
ones are the ordered comparisons Hobbes compiles to: all of them, `neq`
included, are false when either side is not a number.
-/
def Cmp.app {α : Type} [BEq α] [LT α] [∀ a b : α, Decidable (a < b)] : Cmp → α → α → Bool
  | .eq, a, b => a == b
  | .neq, a, b => decide (a < b) || decide (b < a)
  | .lt, a, b => decide (a < b)
  | .lte, a, b => decide (a < b) || a == b
  | .gt, a, b => decide (b < a)
  | .gte, a, b => decide (b < a) || a == b

def Conv.eval : Conv → Const → Option Const
  | .b2i, .byte a => some (.int (Int32.ofNat a.toNat))
  | .b2l, .byte a => some (.long (Int64.ofNat a.toNat))
  | .i2d, .int a => some (.double (Float.ofInt a.toInt))
  | .i2f, .int a => some (.float (Float32.ofInt a.toInt))
  | .i2l, .int a => some (.long a.toInt64)
  | .l2d, .long a => some (.double (Float.ofInt a.toInt))
  | .l2f, .long a => some (.float (Float32.ofInt a.toInt))
  | .l2i16, .long a => some (.int128 (BitVec.ofInt 128 a.toInt))
  | .ti162l, .int128 a => some (.long (Int64.ofInt a.toInt))
  | .s2i, .short a => some (.int a.toInt32)
  | .f2d, .float a => some (.double a.toFloat)
  | .tl2i, .long a => some (.int a.toInt32)
  | .ti2s, .int a => some (.short a.toInt16)
  | .ti2b, .int a => some (.byte a.toInt8.toUInt8)
  | .tl2b, .long a => some (.byte a.toInt8.toUInt8)
  | .c2l, .char a => some (.long (Int64.ofNat a.toNat))
  | _, _ => none

/-- What an operator computes from a constant; `none` when the constant is of the wrong type. -/
def Op1.eval : Op1 → Const → Option Const
  | .neg _, .short a => some (.short (-a))
  | .neg _, .int a => some (.int (-a))
  | .neg _, .long a => some (.long (-a))
  | .neg _, .int128 a => some (.int128 (-a))
  | .neg _, .float a => some (.float (-a))
  | .neg _, .double a => some (.double (-a))
  | .not, .bool a => some (.bool (!a))
  | .conv c, a => c.eval a
  | _, _ => none

/--
What an operator computes from two constants. `none` when the constants are
of the wrong type, and also where the operator is undefined at them: an
integer division or remainder by zero or of the least number by -1, and a
shift by a distance outside its type.
-/
def Op2.eval : Op2 → Const → Const → Option Const
  | .arith o _, .char a, .char b => (o.int a b).map .char
  | .arith o _, .byte a, .byte b => (o.int a b).map .byte
  | .arith o _, .short a, .short b => (o.sint Int16.minValue a b).map .short
  | .arith o _, .int a, .int b => (o.sint Int32.minValue a b).map .int
  | .arith o _, .long a, .long b => (o.sint Int64.minValue a b).map .long
  | .arith o _, .int128 a, .int128 b => (o.i128 a b).map .int128
  | .arith o _, .float a, .float b => some (.float (o.flt a b))
  | .arith o _, .double a, .double b => some (.double (o.flt a b))
  | .cmp o _, .char a, .char b => some (.bool (o.app a b))
  | .cmp o _, .byte a, .byte b => some (.bool (o.app a b))
  | .cmp o _, .short a, .short b => some (.bool (o.app a b))
  | .cmp o _, .int a, .int b => some (.bool (o.app a b))
  | .cmp o _, .long a, .long b => some (.bool (o.app a b))
  | .cmp o _, .int128 a, .int128 b => some (.bool (o.i128 a b))
  | .cmp o _, .float a, .float b => some (.bool (o.app a b))
  | .cmp o _, .double a, .double b => some (.bool (o.app a b))
  | .bit o _, .byte a, .byte b =>
    (o.app (α := UInt8) (fun n => decide (n < 8)) (· <<< ·) (· >>> ·)
      (fun x n => (x.toInt8 >>> n.toInt8).toUInt8) a b).map .byte
  | .bit o _, .int a, .int b =>
    (o.app (α := Int32) (fun n => decide (0 ≤ n) && decide (n < 32)) (· <<< ·)
      (fun x n => (x.toUInt32 >>> n.toUInt32).toInt32) (· >>> ·) a b).map .int
  | .bit o _, .long a, .long b =>
    (o.app (α := Int64) (fun n => decide (0 ≤ n) && decide (n < 64)) (· <<< ·)
      (fun x n => (x.toUInt64 >>> n.toUInt64).toInt64) (· >>> ·) a b).map .long
  | .bit o _, .int128 a, .int128 b =>
    (o.app (α := BitVec 128) (fun n => decide (n < 128)) (fun x n => x <<< n.toNat)
      (fun x n => x >>> n.toNat) (fun x n => x.sshiftRight n.toNat) a b).map .int128
  | _, _, _ => none

/-! ## Types -/

/--
Types of the core calculus.

Rows (`rowNil`, `rowCons`) are the member lists of record and variant types.
They share this one inductive with ordinary types so that plain structural
induction covers both; nothing stops `record (prim unit)` from being written,
but no term has such a type other than through a rule that would equally
accept a well-formed row, so the junk is harmless.
-/
inductive Ty where
  | prim (p : Prim)
  | var (n : Nat)
  | fn (a b : Ty)
  | arr (t : Ty)
  /-- An array of exactly `n` elements, `[:t|n:]` in Hobbes. -/
  | farr (t : Ty) (n : Nat)
  | rowNil
  | rowCons (l : String) (t r : Ty)
  | record (r : Ty)
  | variant (r : Ty)
  | mu (t : Ty)
  | ex (t : Ty)
  | ptr (name : String)
  deriving DecidableEq, Repr

/-- Lift a renaming under one binder. -/
def upRen (ξ : Nat → Nat) : Nat → Nat
  | 0 => 0
  | n + 1 => ξ n + 1

/-- Rename the free type variables of a type. -/
def Ty.rename : Ty → (Nat → Nat) → Ty
  | .prim p, _ => .prim p
  | .var n, ξ => .var (ξ n)
  | .fn a b, ξ => .fn (a.rename ξ) (b.rename ξ)
  | .arr t, ξ => .arr (t.rename ξ)
  | .farr t n, ξ => .farr (t.rename ξ) n
  | .rowNil, _ => .rowNil
  | .rowCons l t r, ξ => .rowCons l (t.rename ξ) (r.rename ξ)
  | .record r, ξ => .record (r.rename ξ)
  | .variant r, ξ => .variant (r.rename ξ)
  | .mu t, ξ => .mu (t.rename (upRen ξ))
  | .ex t, ξ => .ex (t.rename (upRen ξ))
  | .ptr n, _ => .ptr n

/-- Make room for one new type variable: every free variable moves up by one. -/
def Ty.shift (t : Ty) : Ty := t.rename Nat.succ

/-- Lift a type substitution under one binder. -/
def upTy (σ : Nat → Ty) : Nat → Ty
  | 0 => .var 0
  | n + 1 => (σ n).shift

/-- Apply a substitution to the free type variables of a type. -/
def Ty.subst : Ty → (Nat → Ty) → Ty
  | .prim p, _ => .prim p
  | .var n, σ => σ n
  | .fn a b, σ => .fn (a.subst σ) (b.subst σ)
  | .arr t, σ => .arr (t.subst σ)
  | .farr t n, σ => .farr (t.subst σ) n
  | .rowNil, _ => .rowNil
  | .rowCons l t r, σ => .rowCons l (t.subst σ) (r.subst σ)
  | .record r, σ => .record (r.subst σ)
  | .variant r, σ => .variant (r.subst σ)
  | .mu t, σ => .mu (t.subst (upTy σ))
  | .ex t, σ => .ex (t.subst (upTy σ))
  | .ptr n, _ => .ptr n

/-- The substitution that replaces variable `0` with `w` and lowers the rest. -/
def instTy (w : Ty) : Nat → Ty
  | 0 => w
  | n + 1 => .var n

/-- `t.subst0 w` is `t` with its outermost bound variable replaced by `w`. -/
def Ty.subst0 (t w : Ty) : Ty := t.subst (instTy w)

/--
The type of member `l` in a row, if it has one. The first member with the
label wins; Hobbes itself rejects a record with a repeated label.
-/
def Ty.field? : Ty → String → Option Ty
  | .rowCons l' t r, l => if l = l' then some t else r.field? l
  | _, _ => none

/-- Whether a type is a row: a list of members that ends. -/
def Ty.isRow : Ty → Bool
  | .rowNil => true
  | .rowCons _ _ r => r.isRow
  | _ => false

/-- Every member of the row `R` is a member of `R'`, at the same type. -/
def Ty.rowSub : Ty → Ty → Bool
  | .rowNil, _ => true
  | .rowCons l t r, R' => decide (R'.field? l = some t) && r.rowSub R'
  | _, _ => false

/-- The labels of a row's members, in order. -/
def Ty.labels : Ty → List String
  | .rowCons l _ r => l :: r.labels
  | _ => []

/-- The labels of a tuple of `n` members. -/
def tupLabels (n : Nat) : List String := (List.range n).map (fun i => ".f" ++ toString i)

/--
The labels of a record's members after the first. A tuple's are numbered from
zero again, as `Record::tailType` numbers them (`lib/hobbes/lang/type.C`): a
record is a tuple there when a member's name begins `.f`.
-/
def tailLabels (ls : List String) : List String :=
  if ls.any (fun l => l.startsWith ".f") then tupLabels (ls.length - 1) else ls.tail

/-- The labels of a record's members from member `j` on. -/
def viewLabels (ls : List String) : Nat → List String
  | 0 => ls
  | j + 1 => tailLabels (viewLabels ls j)

@[simp] theorem viewLabels_zero (ls : List String) : viewLabels ls 0 = ls := rfl

/-- A row with its members labelled by `ls`, in order. -/
def Ty.relabel : Ty → List String → Ty
  | .rowCons _ t r, l :: ls => .rowCons l t (r.relabel ls)
  | r, _ => r

/-- A row without its first member. -/
def Ty.tailRow : Ty → Ty
  | .rowCons l _ r => r.relabel (tailLabels (l :: r.labels))
  | r => r

/-- A row without its first `k` members. -/
def Ty.dropRow : Nat → Ty → Ty
  | 0, r => r
  | k + 1, r => (r.dropRow k).tailRow

/-- The types of a row's members, in order. -/
def Ty.tys : Ty → List Ty
  | .rowCons _ t r => t :: r.tys
  | _ => []

/-! ## Terms -/

/--
Whether an array index is compared with the length of the array before it is
used. Hobbes compiles `a[i]` and `a[i] <- v` with the comparison unless the
compiler was told to leave it out (`cc::checkArrayBounds`).
-/
inductive Bounds where
  | checked
  | unchecked
  deriving DecidableEq, Repr

/--
Terms of the core calculus. They carry no type annotations: `roll`, `unroll`,
`pack` and `unpack` mark where a recursive or existential type is introduced
or eliminated, and the typing rules pick the type.

Records and arrays are built one member at a time (`recCons`, `arrCons`), and
variants are taken apart one constructor at a time (`vcase`), so that every
term former has a fixed number of subterms. The Hobbes forms with many
members are nestings of these.
-/
inductive Term where
  | var (x : Nat)
  /-- A constant. -/
  | lit (c : Const)
  /-- A built-in operator applied to its argument. -/
  | op1 (o : Op1) (a : Term)
  | op2 (o : Op2) (a b : Term)
  /-- `if c then t else e`. -/
  | ite (c t e : Term)
  /-- `\x.b`. -/
  | lam (b : Term)
  /-- A recursive function, as bound by `letrec f = \x.b`. -/
  | fixfn (b : Term)
  | app (f a : Term)
  /-- `let x = e in b`. -/
  | let_ (e b : Term)
  /-- The empty record. -/
  | recNil
  /-- The record `r` extended at the front with member `l = e`. -/
  | recCons (l : String) (e r : Term)
  /-- The arguments `r` of a call with the argument `l = e` in front. A
  function of several arguments is a function of one record, and this makes
  that record: unlike `recCons` it has `e` itself, and not a copy. -/
  | argCons (l : String) (e r : Term)
  /-- `e.l`. -/
  | proj (e : Term) (l : String)
  /-- `e.l <- v`: write `v` as member `l` of the record `e`. -/
  | rset (e : Term) (l : String) (v : Term)
  /-- The variant value `|l=e|`. -/
  | inj (l : String) (e : Term)
  /--
  `vcase e l b r`: if `e` was built with constructor `l`, run `b` on its
  payload; otherwise run `r` on `e`, which then has one constructor fewer.
  -/
  | vcase (e : Term) (l : String) (b r : Term)
  /-- Case analysis on a variant with no constructors left. -/
  | absurd (e : Term)
  /-- The empty array. -/
  | arrNil
  /-- The array `a` with element `e` put in front. -/
  | arrCons (e a : Term)
  /-- `a[i]`. `k` says whether `i` is compared with the length of `a` first. -/
  | aidx (k : Bounds) (a i : Term)
  /-- The number of elements of an array. -/
  | alen (a : Term)
  /-- A new array of `n` elements, none of them written yet. -/
  | anew (n : Term)
  /-- A new array of `n` elements of the primitive type `p`, each of them its
  zero (`newArrayZ` at an element type that is primitive). -/
  | anewz (p : Prim) (n : Term)
  /-- Element `i` of the array `a` as the record whose member is about to be
  written, `a[i].f <- v`: where nothing has been written to the cell yet, it
  is given a new record with the members `ls`, none of them written. -/
  | acell (k : Bounds) (ls : List String) (a i : Term)
  /-- Write `v` as element `i` of the array `a`. `k` says whether `i` is
  compared with the length of `a` first. -/
  | aset (k : Bounds) (a i v : Term)
  /-- Make `n` the number of elements of the array `a` (`unsafeSetLength`).
  Nothing is compared: the compiled code writes `n` where the array keeps its
  length. -/
  | acut (a n : Term)
  /-- A new fixed-length array of `n` elements, none of them written yet
  (`newPrim` at the type `[:t|n:]`). -/
  | fnew (n : Nat)
  /-- A new fixed-length array of `n` elements of the primitive type `p`, each
  of them its zero (`newPrimZ` at the type `[:p|n:]`). -/
  | fnewz (p : Prim) (n : Nat)
  /-- A new record with the members `ls`, none of them written yet
  (`newPrim` at a record type). -/
  | rnew (ls : List String)
  /-- The number of elements of a fixed-length array (`salength`). -/
  | flen (a : Term)
  /-- Element `i` of the fixed-length array `a` (`saelem`). `k` says whether
  `i` is compared with the length of `a` first; Hobbes does not compare it. -/
  | fidx (k : Bounds) (a i : Term)
  /-- Write `v` as element `i` of the fixed-length array `a`. -/
  | fset (k : Bounds) (a i v : Term)
  /-- Copy the first `n` elements of the array `s` to the fixed-length array
  `a` (`saacopy`). `k` says whether `n` is compared with the length of each
  first; Hobbes compares it. -/
  | fcopy (k : Bounds) (a s n : Term)
  /-- The array, record or variant at address `l` of the store. No program is
  written with one; they appear as a program runs. -/
  | loc (l : Nat)
  | roll (e : Term)
  | unroll (e : Term)
  /-- The variant `e` as a variant of more constructors (`variantLiftTail`):
  the same value. -/
  | vlift (e : Term)
  /-- The record `e` without its first member (`recordTail`, `tupleTail`):
  the same record, from its second member on. -/
  | rtail (e : Term)
  | pack (e : Term)
  /-- `unpack x = e in b`. -/
  | unpack (e b : Term)

/-- Rename the free variables of a term. -/
def Term.rename : Term → (Nat → Nat) → Term
  | .var x, ξ => .var (ξ x)
  | .lit c, _ => .lit c
  | .op1 o a, ξ => .op1 o (a.rename ξ)
  | .op2 o a b, ξ => .op2 o (a.rename ξ) (b.rename ξ)
  | .ite c t e, ξ => .ite (c.rename ξ) (t.rename ξ) (e.rename ξ)
  | .lam b, ξ => .lam (b.rename (upRen ξ))
  | .fixfn b, ξ => .fixfn (b.rename (upRen (upRen ξ)))
  | .app f a, ξ => .app (f.rename ξ) (a.rename ξ)
  | .let_ e b, ξ => .let_ (e.rename ξ) (b.rename (upRen ξ))
  | .recNil, _ => .recNil
  | .recCons l e r, ξ => .recCons l (e.rename ξ) (r.rename ξ)
  | .argCons l e r, ξ => .argCons l (e.rename ξ) (r.rename ξ)
  | .proj e l, ξ => .proj (e.rename ξ) l
  | .rset e l v, ξ => .rset (e.rename ξ) l (v.rename ξ)
  | .inj l e, ξ => .inj l (e.rename ξ)
  | .vcase e l b r, ξ => .vcase (e.rename ξ) l (b.rename (upRen ξ)) (r.rename (upRen ξ))
  | .absurd e, ξ => .absurd (e.rename ξ)
  | .arrNil, _ => .arrNil
  | .arrCons e a, ξ => .arrCons (e.rename ξ) (a.rename ξ)
  | .aidx k a i, ξ => .aidx k (a.rename ξ) (i.rename ξ)
  | .alen a, ξ => .alen (a.rename ξ)
  | .anew n, ξ => .anew (n.rename ξ)
  | .anewz p n, ξ => .anewz p (n.rename ξ)
  | .acell k ls a i, ξ => .acell k ls (a.rename ξ) (i.rename ξ)
  | .aset k a i v, ξ => .aset k (a.rename ξ) (i.rename ξ) (v.rename ξ)
  | .acut a n, ξ => .acut (a.rename ξ) (n.rename ξ)
  | .fnew n, _ => .fnew n
  | .fnewz p n, _ => .fnewz p n
  | .rnew ls, _ => .rnew ls
  | .flen a, ξ => .flen (a.rename ξ)
  | .fidx k a i, ξ => .fidx k (a.rename ξ) (i.rename ξ)
  | .fset k a i v, ξ => .fset k (a.rename ξ) (i.rename ξ) (v.rename ξ)
  | .fcopy k a s n, ξ => .fcopy k (a.rename ξ) (s.rename ξ) (n.rename ξ)
  | .loc l, _ => .loc l
  | .roll e, ξ => .roll (e.rename ξ)
  | .unroll e, ξ => .unroll (e.rename ξ)
  | .vlift e, ξ => .vlift (e.rename ξ)
  | .rtail e, ξ => .rtail (e.rename ξ)
  | .pack e, ξ => .pack (e.rename ξ)
  | .unpack e b, ξ => .unpack (e.rename ξ) (b.rename (upRen ξ))

/-- Lift a term substitution under one binder. -/
def upTm (σ : Nat → Term) : Nat → Term
  | 0 => .var 0
  | n + 1 => (σ n).rename Nat.succ

/-- Apply a substitution to the free variables of a term. -/
def Term.subst : Term → (Nat → Term) → Term
  | .var x, σ => σ x
  | .lit c, _ => .lit c
  | .op1 o a, σ => .op1 o (a.subst σ)
  | .op2 o a b, σ => .op2 o (a.subst σ) (b.subst σ)
  | .ite c t e, σ => .ite (c.subst σ) (t.subst σ) (e.subst σ)
  | .lam b, σ => .lam (b.subst (upTm σ))
  | .fixfn b, σ => .fixfn (b.subst (upTm (upTm σ)))
  | .app f a, σ => .app (f.subst σ) (a.subst σ)
  | .let_ e b, σ => .let_ (e.subst σ) (b.subst (upTm σ))
  | .recNil, _ => .recNil
  | .recCons l e r, σ => .recCons l (e.subst σ) (r.subst σ)
  | .argCons l e r, σ => .argCons l (e.subst σ) (r.subst σ)
  | .proj e l, σ => .proj (e.subst σ) l
  | .rset e l v, σ => .rset (e.subst σ) l (v.subst σ)
  | .inj l e, σ => .inj l (e.subst σ)
  | .vcase e l b r, σ => .vcase (e.subst σ) l (b.subst (upTm σ)) (r.subst (upTm σ))
  | .absurd e, σ => .absurd (e.subst σ)
  | .arrNil, _ => .arrNil
  | .arrCons e a, σ => .arrCons (e.subst σ) (a.subst σ)
  | .aidx k a i, σ => .aidx k (a.subst σ) (i.subst σ)
  | .alen a, σ => .alen (a.subst σ)
  | .anew n, σ => .anew (n.subst σ)
  | .anewz p n, σ => .anewz p (n.subst σ)
  | .acell k ls a i, σ => .acell k ls (a.subst σ) (i.subst σ)
  | .aset k a i v, σ => .aset k (a.subst σ) (i.subst σ) (v.subst σ)
  | .acut a n, σ => .acut (a.subst σ) (n.subst σ)
  | .fnew n, _ => .fnew n
  | .fnewz p n, _ => .fnewz p n
  | .rnew ls, _ => .rnew ls
  | .flen a, σ => .flen (a.subst σ)
  | .fidx k a i, σ => .fidx k (a.subst σ) (i.subst σ)
  | .fset k a i v, σ => .fset k (a.subst σ) (i.subst σ) (v.subst σ)
  | .fcopy k a s n, σ => .fcopy k (a.subst σ) (s.subst σ) (n.subst σ)
  | .loc l, _ => .loc l
  | .roll e, σ => .roll (e.subst σ)
  | .unroll e, σ => .unroll (e.subst σ)
  | .vlift e, σ => .vlift (e.subst σ)
  | .rtail e, σ => .rtail (e.subst σ)
  | .pack e, σ => .pack (e.subst σ)
  | .unpack e b, σ => .unpack (e.subst σ) (b.subst (upTm σ))

/-- The substitution that replaces variable `0` with `v` and lowers the rest. -/
def instTm (v : Term) : Nat → Term
  | 0 => v
  | n + 1 => .var n

/-- Replaces variable `0` with `v` and variable `1` with `f`, and lowers the rest. -/
def instTm2 (v f : Term) : Nat → Term
  | 0 => v
  | 1 => f
  | n + 2 => .var n

/-- `b.subst0 v` is `b` with its outermost bound variable replaced by `v`. -/
def Term.subst0 (b v : Term) : Term := b.subst (instTm v)

/--
What `saacopy` does once the count has been compared with both lengths: `m`
elements from place `i` on, each read from the array at `r` and written to the
fixed-length array at `l`, in order.
-/
def copyTm (l r : Nat) : Nat → Nat → Term
  | _, 0 => .lit .unit
  | i, m + 1 =>
    .let_ (.fset .checked (.loc l) (.lit (.long (Int64.ofNat i)))
        (.aidx .checked (.loc r) (.lit (.long (Int64.ofNat i)))))
      (copyTm l r (i + 1) m)

end HobbesCore
