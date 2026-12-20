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

/-! ## Types -/

/--
Types of the core calculus.

Rows (`rowNil`, `rowCons`) are the member lists of record and variant types.
They share this one inductive with ordinary types so that plain structural
induction covers both; nothing stops `record unit` from being written, but no
term has such a type other than through a rule that would equally accept a
well-formed row, so the junk is harmless.
-/
inductive Ty where
  | unit | bool | long
  | var (n : Nat)
  | fn (a b : Ty)
  | arr (t : Ty)
  | rowNil
  | rowCons (l : String) (t r : Ty)
  | record (r : Ty)
  | variant (r : Ty)
  | mu (t : Ty)
  | ex (t : Ty)

/-- Lift a renaming under one binder. -/
def upRen (ξ : Nat → Nat) : Nat → Nat
  | 0 => 0
  | n + 1 => ξ n + 1

/-- Rename the free type variables of a type. -/
def Ty.rename : Ty → (Nat → Nat) → Ty
  | .unit, _ => .unit
  | .bool, _ => .bool
  | .long, _ => .long
  | .var n, ξ => .var (ξ n)
  | .fn a b, ξ => .fn (a.rename ξ) (b.rename ξ)
  | .arr t, ξ => .arr (t.rename ξ)
  | .rowNil, _ => .rowNil
  | .rowCons l t r, ξ => .rowCons l (t.rename ξ) (r.rename ξ)
  | .record r, ξ => .record (r.rename ξ)
  | .variant r, ξ => .variant (r.rename ξ)
  | .mu t, ξ => .mu (t.rename (upRen ξ))
  | .ex t, ξ => .ex (t.rename (upRen ξ))

/-- Make room for one new type variable: every free variable moves up by one. -/
def Ty.shift (t : Ty) : Ty := t.rename Nat.succ

/-- Lift a type substitution under one binder. -/
def upTy (σ : Nat → Ty) : Nat → Ty
  | 0 => .var 0
  | n + 1 => (σ n).shift

/-- Apply a substitution to the free type variables of a type. -/
def Ty.subst : Ty → (Nat → Ty) → Ty
  | .unit, _ => .unit
  | .bool, _ => .bool
  | .long, _ => .long
  | .var n, σ => σ n
  | .fn a b, σ => .fn (a.subst σ) (b.subst σ)
  | .arr t, σ => .arr (t.subst σ)
  | .rowNil, _ => .rowNil
  | .rowCons l t r, σ => .rowCons l (t.subst σ) (r.subst σ)
  | .record r, σ => .record (r.subst σ)
  | .variant r, σ => .variant (r.subst σ)
  | .mu t, σ => .mu (t.subst (upTy σ))
  | .ex t, σ => .ex (t.subst (upTy σ))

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

/-! ## Terms -/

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
  | unit
  | bool (b : Bool)
  | long (n : Int)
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
  /-- `e.l`. -/
  | proj (e : Term) (l : String)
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
  /-- `a[i]`. -/
  | aidx (a i : Term)
  | roll (e : Term)
  | unroll (e : Term)
  | pack (e : Term)
  /-- `unpack x = e in b`. -/
  | unpack (e b : Term)

/-- Rename the free variables of a term. -/
def Term.rename : Term → (Nat → Nat) → Term
  | .var x, ξ => .var (ξ x)
  | .unit, _ => .unit
  | .bool b, _ => .bool b
  | .long n, _ => .long n
  | .ite c t e, ξ => .ite (c.rename ξ) (t.rename ξ) (e.rename ξ)
  | .lam b, ξ => .lam (b.rename (upRen ξ))
  | .fixfn b, ξ => .fixfn (b.rename (upRen (upRen ξ)))
  | .app f a, ξ => .app (f.rename ξ) (a.rename ξ)
  | .let_ e b, ξ => .let_ (e.rename ξ) (b.rename (upRen ξ))
  | .recNil, _ => .recNil
  | .recCons l e r, ξ => .recCons l (e.rename ξ) (r.rename ξ)
  | .proj e l, ξ => .proj (e.rename ξ) l
  | .inj l e, ξ => .inj l (e.rename ξ)
  | .vcase e l b r, ξ => .vcase (e.rename ξ) l (b.rename (upRen ξ)) (r.rename (upRen ξ))
  | .absurd e, ξ => .absurd (e.rename ξ)
  | .arrNil, _ => .arrNil
  | .arrCons e a, ξ => .arrCons (e.rename ξ) (a.rename ξ)
  | .aidx a i, ξ => .aidx (a.rename ξ) (i.rename ξ)
  | .roll e, ξ => .roll (e.rename ξ)
  | .unroll e, ξ => .unroll (e.rename ξ)
  | .pack e, ξ => .pack (e.rename ξ)
  | .unpack e b, ξ => .unpack (e.rename ξ) (b.rename (upRen ξ))

/-- Lift a term substitution under one binder. -/
def upTm (σ : Nat → Term) : Nat → Term
  | 0 => .var 0
  | n + 1 => (σ n).rename Nat.succ

/-- Apply a substitution to the free variables of a term. -/
def Term.subst : Term → (Nat → Term) → Term
  | .var x, σ => σ x
  | .unit, _ => .unit
  | .bool b, _ => .bool b
  | .long n, _ => .long n
  | .ite c t e, σ => .ite (c.subst σ) (t.subst σ) (e.subst σ)
  | .lam b, σ => .lam (b.subst (upTm σ))
  | .fixfn b, σ => .fixfn (b.subst (upTm (upTm σ)))
  | .app f a, σ => .app (f.subst σ) (a.subst σ)
  | .let_ e b, σ => .let_ (e.subst σ) (b.subst (upTm σ))
  | .recNil, _ => .recNil
  | .recCons l e r, σ => .recCons l (e.subst σ) (r.subst σ)
  | .proj e l, σ => .proj (e.subst σ) l
  | .inj l e, σ => .inj l (e.subst σ)
  | .vcase e l b r, σ => .vcase (e.subst σ) l (b.subst (upTm σ)) (r.subst (upTm σ))
  | .absurd e, σ => .absurd (e.subst σ)
  | .arrNil, _ => .arrNil
  | .arrCons e a, σ => .arrCons (e.subst σ) (a.subst σ)
  | .aidx a i, σ => .aidx (a.subst σ) (i.subst σ)
  | .roll e, σ => .roll (e.subst σ)
  | .unroll e, σ => .unroll (e.subst σ)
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

end HobbesCore
