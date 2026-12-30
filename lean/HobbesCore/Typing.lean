/-
The typing rules of the core calculus.

`HasType S Γ e T` says that term `e` has type `T` when its free variables have
the types listed in `Γ`. There is exactly one rule for each term former, and
no rule applies to more than one, so a derivation follows the shape of the
term. The rules are the declarative reading of what `expTypeInfF` in
`lib/hobbes/lang/typeinf.C` infers; `lean/README.md` lists which rule
corresponds to which case there.
-/
import HobbesCore.Syntax

namespace HobbesCore

/-- A typing context: the type of variable `i` is the `i`th entry. -/
abbrev Ctx := List Ty

/-- The type of variable `x` in a context, if it is bound there. -/
def lookup : Ctx → Nat → Option Ty
  | [], _ => none
  | A :: _, 0 => some A
  | _ :: Γ, n + 1 => lookup Γ n

/-- Apply a type substitution to every entry of a context. -/
def substCtx (σ : Nat → Ty) : Ctx → Ctx
  | [] => []
  | A :: Γ => A.subst σ :: substCtx σ Γ

/-- Make room for one new type variable in every entry of a context. -/
def shiftCtx : Ctx → Ctx
  | [] => []
  | A :: Γ => A.shift :: shiftCtx Γ

inductive HasType : Ctx → Ctx → Term → Ty → Prop
  | var {S Γ : Ctx} {x : Nat} {A : Ty} :
      lookup Γ x = some A → HasType S Γ (.var x) A
  | lit {S Γ : Ctx} {c : Const} : HasType S Γ (.lit c) (.prim c.prim)
  /-- A built-in operator takes and returns the primitive types of its signature. -/
  | op1 {S Γ : Ctx} {o : Op1} {a : Term} {p r : Prim} :
      o.sig = some (p, r) → HasType S Γ a (.prim p) → HasType S Γ (.op1 o a) (.prim r)
  | op2 {S Γ : Ctx} {o : Op2} {a b : Term} {p r : Prim} :
      o.sig = some (p, r) → HasType S Γ a (.prim p) → HasType S Γ b (.prim p) →
      HasType S Γ (.op2 o a b) (.prim r)
  | ite {S Γ : Ctx} {c t e : Term} {A : Ty} :
      HasType S Γ c (.prim .bool) → HasType S Γ t A → HasType S Γ e A → HasType S Γ (.ite c t e) A
  | lam {S Γ : Ctx} {b : Term} {A B : Ty} :
      HasType S (A :: Γ) b B → HasType S Γ (.lam b) (.fn A B)
  /-- Inside its own body a recursive function has the type it is given. -/
  | fixfn {S Γ : Ctx} {b : Term} {A B : Ty} :
      HasType S (A :: .fn A B :: Γ) b B → HasType S Γ (.fixfn b) (.fn A B)
  | app {S Γ : Ctx} {f a : Term} {A B : Ty} :
      HasType S Γ f (.fn A B) → HasType S Γ a A → HasType S Γ (.app f a) B
  /-- `let` does not generalise: the bound variable has one type in the body. -/
  | let_ {S Γ : Ctx} {e b : Term} {A B : Ty} :
      HasType S Γ e A → HasType S (A :: Γ) b B → HasType S Γ (.let_ e b) B
  | recNil {S Γ : Ctx} : HasType S Γ .recNil (.record .rowNil)
  | recCons {S Γ : Ctx} {l : String} {e r : Term} {A R : Ty} :
      HasType S Γ e A → HasType S Γ r (.record R) →
      HasType S Γ (.recCons l e r) (.record (.rowCons l A R))
  | argCons {S Γ : Ctx} {l : String} {e r : Term} {A R : Ty} :
      HasType S Γ e A → HasType S Γ r (.record R) →
      HasType S Γ (.argCons l e r) (.record (.rowCons l A R))
  | proj {S Γ : Ctx} {e : Term} {l : String} {R A : Ty} :
      HasType S Γ e (.record R) → R.field? l = some A → HasType S Γ (.proj e l) A
  /-- A record without its first member is a record of the rest. A tuple's
  members are numbered from zero again. -/
  | rtail {S Γ : Ctx} {e : Term} {l : String} {A R : Ty} :
      R.isRow = true → HasType S Γ e (.record (.rowCons l A R)) →
      HasType S Γ (.rtail e) (.record (Ty.tailRow (.rowCons l A R)))
  /-- A member is written with a value of the member's type. -/
  | rset {S Γ : Ctx} {e : Term} {l : String} {v : Term} {R A : Ty} :
      HasType S Γ e (.record R) → R.field? l = some A → HasType S Γ v A →
      HasType S Γ (.rset e l v) (.prim .unit)
  /-- A variant value has any variant type that gives its constructor its payload type. -/
  | inj {S Γ : Ctx} {l : String} {e : Term} {R A : Ty} :
      HasType S Γ e A → R.field? l = some A → HasType S Γ (.inj l e) (.variant R)
  /--
  The branch for `l` sees the payload; the fallback sees the same variant
  with `l` struck off.
  -/
  | vcase {S Γ : Ctx} {e : Term} {l : String} {b r : Term} {A R T : Ty} :
      HasType S Γ e (.variant (.rowCons l A R)) →
      HasType S (A :: Γ) b T → HasType S (.variant R :: Γ) r T →
      HasType S Γ (.vcase e l b r) T
  | absurd {S Γ : Ctx} {e : Term} {T : Ty} :
      HasType S Γ e (.variant .rowNil) → HasType S Γ (.absurd e) T
  | arrNil {S Γ : Ctx} {A : Ty} : HasType S Γ .arrNil (.arr A)
  | arrCons {S Γ : Ctx} {e a : Term} {A : Ty} :
      HasType S Γ e A → HasType S Γ a (.arr A) → HasType S Γ (.arrCons e a) (.arr A)
  | aidx {S Γ : Ctx} {k : Bounds} {a i : Term} {A : Ty} :
      HasType S Γ a (.arr A) → HasType S Γ i (.prim .long) → HasType S Γ (.aidx k a i) A
  /-- An array's length is a `long`, whatever its elements are. -/
  | alen {S Γ : Ctx} {a : Term} {A : Ty} :
      HasType S Γ a (.arr A) → HasType S Γ (.alen a) (.prim .long)
  /-- A new array can be of any element type; nothing is in it yet. -/
  | anew {S Γ : Ctx} {n : Term} {A : Ty} :
      HasType S Γ n (.prim .long) → HasType S Γ (.anew n) (.arr A)
  /-- A new zeroed array is of a primitive element type, and holds that type's zero. -/
  | anewz {S Γ : Ctx} {p : Prim} {n : Term} :
      HasType S Γ n (.prim .long) → HasType S Γ (.anewz p n) (.arr (.prim p))
  /-- An element of an array of records, as the record to write a member of. -/
  | acell {S Γ : Ctx} {k : Bounds} {ls : List String} {a i : Term} {R : Ty} :
      R.isRow = true → ls = R.labels → HasType S Γ a (.arr (.record R)) →
      HasType S Γ i (.prim .long) → HasType S Γ (.acell k ls a i) (.record R)
  | aset {S Γ : Ctx} {k : Bounds} {a i v : Term} {A : Ty} :
      HasType S Γ a (.arr A) → HasType S Γ i (.prim .long) → HasType S Γ v A →
      HasType S Γ (.aset k a i v) (.prim .unit)
  /-- `unsafeSetLength`: an array of any element type and a `long`. -/
  | acut {S Γ : Ctx} {a n : Term} {A : Ty} :
      HasType S Γ a (.arr A) → HasType S Γ n (.prim .long) → HasType S Γ (.acut a n) (.prim .unit)
  /-- A new fixed-length array can be of any element type; nothing is in it yet. -/
  | fnew {S Γ : Ctx} {n : Nat} {A : Ty} : HasType S Γ (.fnew n) (.farr A n)
  /-- A new zeroed fixed-length array is of a primitive element type. -/
  | fnewz {S Γ : Ctx} {p : Prim} {n : Nat} : HasType S Γ (.fnewz p n) (.farr (.prim p) n)
  /-- A new record can be of any record type with those members; none is written yet. -/
  | rnew {S Γ : Ctx} {ls : List String} {R : Ty} :
      R.isRow = true → ls = R.labels → HasType S Γ (.rnew ls) (.record R)
  | flen {S Γ : Ctx} {a : Term} {A : Ty} {n : Nat} :
      HasType S Γ a (.farr A n) → HasType S Γ (.flen a) (.prim .long)
  | fidx {S Γ : Ctx} {k : Bounds} {a i : Term} {A : Ty} {n : Nat} :
      HasType S Γ a (.farr A n) → HasType S Γ i (.prim .long) → HasType S Γ (.fidx k a i) A
  | fset {S Γ : Ctx} {k : Bounds} {a i v : Term} {A : Ty} {n : Nat} :
      HasType S Γ a (.farr A n) → HasType S Γ i (.prim .long) → HasType S Γ v A →
      HasType S Γ (.fset k a i v) (.prim .unit)
  /-- `saacopy`: the two arrays have the same element type, and the count is a `long`. -/
  | fcopy {S Γ : Ctx} {k : Bounds} {a s c : Term} {A : Ty} {n : Nat} :
      HasType S Γ a (.farr A n) → HasType S Γ s (.arr A) → HasType S Γ c (.prim .long) →
      HasType S Γ (.fcopy k a s c) (.prim .unit)
  | locFarr {S Γ : Ctx} {l : Nat} {A : Ty} {n : Nat} :
      lookup S l = some (.farr A n) → HasType S Γ (.loc l) (.farr A n)
  /-- The store typing `S` gives the type of the array or record at each address. -/
  | locArr {S Γ : Ctx} {l : Nat} {A : Ty} :
      lookup S l = some (.arr A) → HasType S Γ (.loc l) (.arr A)
  | locRec {S Γ : Ctx} {l : Nat} {R : Ty} :
      lookup S l = some (.record R) → HasType S Γ (.loc l) (.record R)
  /-- For a variant, `S` gives the type with the one constructor it was made
  with. It has any variant type that gives that constructor its payload type. -/
  | locVar {S Γ : Ctx} {p : Nat} {l : String} {A R : Ty} :
      lookup S p = some (.variant (.rowCons l A .rowNil)) → R.field? l = some A →
      HasType S Γ (.loc p) (.variant R)
  | roll {S Γ : Ctx} {e : Term} {T : Ty} :
      HasType S Γ e (T.subst0 (.mu T)) → HasType S Γ (.roll e) (.mu T)
  | unroll {S Γ : Ctx} {e : Term} {T : Ty} :
      HasType S Γ e (.mu T) → HasType S Γ (.unroll e) (T.subst0 (.mu T))
  /-- A variant is a variant of any constructors that include its own, each
  with the payload type it had (`variantLiftTail`). -/
  | vlift {S Γ : Ctx} {e : Term} {R R' : Ty} :
      R.rowSub R' = true → HasType S Γ e (.variant R) → HasType S Γ (.vlift e) (.variant R')
  /-- `W` is the hidden witness type. -/
  | pack {S Γ : Ctx} {e : Term} {T W : Ty} :
      HasType S Γ e (T.subst0 W) → HasType S Γ (.pack e) (.ex T)
  /--
  The body is checked with the witness as a fresh type variable, which the
  result type `B` cannot mention.
  -/
  | unpack {S Γ : Ctx} {e b : Term} {T B : Ty} :
      HasType S Γ e (.ex T) → HasType (shiftCtx S) (T :: shiftCtx Γ) b B.shift →
      HasType S Γ (.unpack e b) B

end HobbesCore
