/-
The typing rules of the core calculus.

`HasType Γ e T` says that term `e` has type `T` when its free variables have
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

inductive HasType : Ctx → Term → Ty → Prop
  | var {Γ : Ctx} {x : Nat} {A : Ty} :
      lookup Γ x = some A → HasType Γ (.var x) A
  | lit {Γ : Ctx} {c : Const} : HasType Γ (.lit c) (.prim c.prim)
  /-- A built-in operator takes and returns the primitive types of its signature. -/
  | op1 {Γ : Ctx} {o : Op1} {a : Term} {p r : Prim} :
      o.sig = some (p, r) → HasType Γ a (.prim p) → HasType Γ (.op1 o a) (.prim r)
  | op2 {Γ : Ctx} {o : Op2} {a b : Term} {p r : Prim} :
      o.sig = some (p, r) → HasType Γ a (.prim p) → HasType Γ b (.prim p) →
      HasType Γ (.op2 o a b) (.prim r)
  | ite {Γ : Ctx} {c t e : Term} {A : Ty} :
      HasType Γ c (.prim .bool) → HasType Γ t A → HasType Γ e A → HasType Γ (.ite c t e) A
  | lam {Γ : Ctx} {b : Term} {A B : Ty} :
      HasType (A :: Γ) b B → HasType Γ (.lam b) (.fn A B)
  /-- Inside its own body a recursive function has the type it is given. -/
  | fixfn {Γ : Ctx} {b : Term} {A B : Ty} :
      HasType (A :: .fn A B :: Γ) b B → HasType Γ (.fixfn b) (.fn A B)
  | app {Γ : Ctx} {f a : Term} {A B : Ty} :
      HasType Γ f (.fn A B) → HasType Γ a A → HasType Γ (.app f a) B
  /-- `let` does not generalise: the bound variable has one type in the body. -/
  | let_ {Γ : Ctx} {e b : Term} {A B : Ty} :
      HasType Γ e A → HasType (A :: Γ) b B → HasType Γ (.let_ e b) B
  | recNil {Γ : Ctx} : HasType Γ .recNil (.record .rowNil)
  | recCons {Γ : Ctx} {l : String} {e r : Term} {A R : Ty} :
      HasType Γ e A → HasType Γ r (.record R) →
      HasType Γ (.recCons l e r) (.record (.rowCons l A R))
  | proj {Γ : Ctx} {e : Term} {l : String} {R A : Ty} :
      HasType Γ e (.record R) → R.field? l = some A → HasType Γ (.proj e l) A
  /-- A variant value has any variant type that gives its constructor its payload type. -/
  | inj {Γ : Ctx} {l : String} {e : Term} {R A : Ty} :
      HasType Γ e A → R.field? l = some A → HasType Γ (.inj l e) (.variant R)
  /--
  The branch for `l` sees the payload; the fallback sees the same variant
  with `l` struck off.
  -/
  | vcase {Γ : Ctx} {e : Term} {l : String} {b r : Term} {A R T : Ty} :
      HasType Γ e (.variant (.rowCons l A R)) →
      HasType (A :: Γ) b T → HasType (.variant R :: Γ) r T →
      HasType Γ (.vcase e l b r) T
  | absurd {Γ : Ctx} {e : Term} {T : Ty} :
      HasType Γ e (.variant .rowNil) → HasType Γ (.absurd e) T
  | arrNil {Γ : Ctx} {A : Ty} : HasType Γ .arrNil (.arr A)
  | arrCons {Γ : Ctx} {e a : Term} {A : Ty} :
      HasType Γ e A → HasType Γ a (.arr A) → HasType Γ (.arrCons e a) (.arr A)
  | aidx {Γ : Ctx} {a i : Term} {A : Ty} :
      HasType Γ a (.arr A) → HasType Γ i (.prim .long) → HasType Γ (.aidx a i) A
  /-- An array's length is a `long`, whatever its elements are. -/
  | alen {Γ : Ctx} {a : Term} {A : Ty} :
      HasType Γ a (.arr A) → HasType Γ (.alen a) (.prim .long)
  | roll {Γ : Ctx} {e : Term} {T : Ty} :
      HasType Γ e (T.subst0 (.mu T)) → HasType Γ (.roll e) (.mu T)
  | unroll {Γ : Ctx} {e : Term} {T : Ty} :
      HasType Γ e (.mu T) → HasType Γ (.unroll e) (T.subst0 (.mu T))
  /-- `W` is the hidden witness type. -/
  | pack {Γ : Ctx} {e : Term} {T W : Ty} :
      HasType Γ e (T.subst0 W) → HasType Γ (.pack e) (.ex T)
  /--
  The body is checked with the witness as a fresh type variable, which the
  result type `B` cannot mention.
  -/
  | unpack {Γ : Ctx} {e b : Term} {T B : Ty} :
      HasType Γ e (.ex T) → HasType (T :: shiftCtx Γ) b B.shift →
      HasType Γ (.unpack e b) B

end HobbesCore
