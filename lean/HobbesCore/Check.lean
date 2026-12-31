/-
A type checker for the core calculus that can be run.

`HasType` says which typings are valid but is not a program. `infer` is one:
given a term that carries the types a derivation would otherwise have to
guess (`ATerm`), it computes the term's type or fails. `infer_sound` proves
that whatever it accepts, `HasType` accepts for the term with the annotations
erased, so a "yes" from `infer` is a typing derivation in the model.

Nothing is proved in the other direction. `infer` may refuse a term that has
a typing, and where it has to find a type it is not given (the witness of a
`pack`, the result of an `unpack`) it guesses and then checks the guess.
-/
import HobbesCore.Typing

namespace HobbesCore

/-- Terms with the type annotations `infer` needs. -/
inductive ATerm where
  | var (x : Nat)
  | lit (c : Const)
  | op1 (o : Op1) (a : ATerm)
  | op2 (o : Op2) (a b : ATerm)
  | ite (c t e : ATerm)
  /-- `A` is the argument type. -/
  | lam (A : Ty) (b : ATerm)
  /-- `A` is the argument type and `B` the result type. -/
  | fixfn (A B : Ty) (b : ATerm)
  | app (f a : ATerm)
  | let_ (e b : ATerm)
  | recNil
  | recCons (l : String) (e r : ATerm)
  | argCons (l : String) (e r : ATerm)
  | proj (e : ATerm) (l : String)
  | rset (e : ATerm) (l : String) (v : ATerm)
  /-- `R` is the row of the variant type. -/
  | inj (R : Ty) (l : String) (e : ATerm)
  | vcase (e : ATerm) (l : String) (b r : ATerm)
  /-- `T` is the result type. -/
  | absurd (T : Ty) (e : ATerm)
  /-- `A` is the element type. -/
  | arrNil (A : Ty)
  | arrCons (e a : ATerm)
  | aidx (k : Bounds) (a i : ATerm)
  | alen (a : ATerm)
  /-- A new array, with its element type. -/
  | anew (A : Ty) (n : ATerm)
  /-- A new zeroed array, at a primitive element type. -/
  | anewz (p : Prim) (n : ATerm)
  /-- An element of an array of records as the record to write a member of,
  with the row of the record's members. -/
  | acell (k : Bounds) (R : Ty) (a i : ATerm)
  | aset (k : Bounds) (a i v : ATerm)
  | acut (a n : ATerm)
  /-- A new fixed-length array, with its element type. -/
  | fnew (A : Ty) (n : Nat)
  /-- A new zeroed fixed-length array, at a primitive element type. -/
  | fnewz (p : Prim) (n : Nat)
  /-- A new record, with the row of its members. -/
  | rnew (R : Ty)
  | flen (a : ATerm)
  | fidx (k : Bounds) (a i : ATerm)
  | fset (k : Bounds) (a i v : ATerm)
  | fcopy (k : Bounds) (a s n : ATerm)
  /-- The result has type `mu T`. -/
  | roll (T : Ty) (e : ATerm)
  | unroll (e : ATerm)
  | vlift (R : Ty) (e : ATerm)
  | rtail (e : ATerm)
  /-- The result has type `ex T`. -/
  | pack (T : Ty) (e : ATerm)
  | unpack (e b : ATerm)

/-- The term of the calculus an annotated term stands for. -/
def ATerm.erase : ATerm → Term
  | .var x => .var x
  | .lit c => .lit c
  | .op1 o a => .op1 o a.erase
  | .op2 o a b => .op2 o a.erase b.erase
  | .ite c t e => .ite c.erase t.erase e.erase
  | .lam _ b => .lam b.erase
  | .fixfn _ _ b => .fixfn b.erase
  | .app f a => .app f.erase a.erase
  | .let_ e b => .let_ e.erase b.erase
  | .recNil => .recNil
  | .recCons l e r => .recCons l e.erase r.erase
  | .argCons l e r => .argCons l e.erase r.erase
  | .proj e l => .proj e.erase l
  | .rset e l v => .rset e.erase l v.erase
  | .inj _ l e => .inj l e.erase
  | .vcase e l b r => .vcase e.erase l b.erase r.erase
  | .absurd _ e => .absurd e.erase
  | .arrNil _ => .arrNil
  | .arrCons e a => .arrCons e.erase a.erase
  | .aidx k a i => .aidx k a.erase i.erase
  | .alen a => .alen a.erase
  | .anew _ n => .anew n.erase
  | .anewz p n => .anewz p n.erase
  | .acell k R a i => .acell k R.labels a.erase i.erase
  | .aset k a i v => .aset k a.erase i.erase v.erase
  | .acut a n => .acut a.erase n.erase
  | .fnew _ n => .fnew n
  | .fnewz p n => .fnewz p n
  | .rnew R => .rnew R.labels
  | .flen a => .flen a.erase
  | .fidx k a i => .fidx k a.erase i.erase
  | .fset k a i v => .fset k a.erase i.erase v.erase
  | .fcopy k a s n => .fcopy k a.erase s.erase n.erase
  | .roll _ e => .roll e.erase
  | .unroll e => .unroll e.erase
  | .vlift _ e => .vlift e.erase
  | .rtail e => .rtail e.erase
  | .pack _ e => .pack e.erase
  | .unpack e b => .unpack e.erase b.erase

/-! ## Guesses

These two functions propose a type. Nothing is proved about them: `infer`
checks each proposal by comparing types before it relies on one.
-/

/-- `t` with type variable `k` removed and the ones above it lowered, if `k` is not used. -/
def Ty.lower? : Ty → Nat → Option Ty
  | .prim p, _ => some (.prim p)
  | .ptr n, _ => some (.ptr n)
  | .var n, k => if n < k then some (.var n) else if n = k then none else some (.var (n - 1))
  | .fn a b, k => do some (.fn (← a.lower? k) (← b.lower? k))
  | .arr t, k => do some (.arr (← t.lower? k))
  | .farr t n, k => do some (.farr (← t.lower? k) n)
  | .rowNil, _ => some .rowNil
  | .rowCons l t r, k => do some (.rowCons l (← t.lower? k) (← r.lower? k))
  | .record r, k => do some (.record (← r.lower? k))
  | .variant r, k => do some (.variant (← r.lower? k))
  | .mu t, k => do some (.mu (← t.lower? (k + 1)))
  | .ex t, k => do some (.ex (← t.lower? (k + 1)))

/-- Lower a type out of `d` binders. -/
def Ty.lowerN? : Ty → Nat → Option Ty
  | t, 0 => some t
  | t, d + 1 => do (← t.lower? 0).lowerN? d

/--
Find what type variable `d` of the pattern `t` stands for in `u`, where `u`
is `t` with that variable filled in.
-/
def Ty.witness? : Ty → Ty → Nat → Option Ty
  | .var n, u, d => if n = d then u.lowerN? d else none
  | .fn a b, .fn a' b', d => (a.witness? a' d).orElse fun _ => b.witness? b' d
  | .arr t, .arr t', d => t.witness? t' d
  | .farr t _, .farr t' _, d => t.witness? t' d
  | .rowCons _ t r, .rowCons _ t' r', d => (t.witness? t' d).orElse fun _ => r.witness? r' d
  | .record r, .record r', d => r.witness? r' d
  | .variant r, .variant r', d => r.witness? r' d
  | .mu t, .mu t', d => t.witness? t' (d + 1)
  | .ex t, .ex t', d => t.witness? t' (d + 1)
  | _, _, _ => none

/-- A witness for packing a term of type `u` at `ex t`. Any type will do if `t` ignores it. -/
def Ty.witness (t u : Ty) : Ty := (t.witness? u 0).getD (.prim .unit)

/-- `t` moved out of the scope of type variable `0`, checked. -/
def Ty.unshift? (t : Ty) : Option Ty :=
  match t.lower? 0 with
  | some b => if b.shift = t then some b else none
  | none => none

theorem Ty.unshift?_sound {t b : Ty} (h : t.unshift? = some b) : b.shift = t := by
  unfold Ty.unshift? at h
  split at h
  · split at h
    · next hb => cases h; exact hb
    · cases h
  · cases h

/-! ## The checker -/

/-- The type of an annotated term in a context, if it has one. -/
def infer : Ctx → ATerm → Option Ty
  | Γ, .var x => lookup Γ x
  | _, .lit c => some (.prim c.prim)
  | Γ, .op1 o a =>
    match o.sig, infer Γ a with
    | some (p, r), some ta => if ta = .prim p then some (.prim r) else none
    | _, _ => none
  | Γ, .op2 o a b =>
    match o.sig, infer Γ a, infer Γ b with
    | some (p, r), some ta, some tb =>
      if ta = .prim p ∧ tb = .prim p then some (.prim r) else none
    | _, _, _ => none
  | Γ, .ite c t e =>
    match infer Γ c, infer Γ t, infer Γ e with
    | some tc, some tt, some te => if tc = .prim .bool ∧ te = tt then some tt else none
    | _, _, _ => none
  | Γ, .lam A b =>
    match infer (A :: Γ) b with
    | some B => some (.fn A B)
    | none => none
  | Γ, .fixfn A B b =>
    match infer (A :: .fn A B :: Γ) b with
    | some tb => if tb = B then some (.fn A B) else none
    | none => none
  | Γ, .app f a =>
    match infer Γ f, infer Γ a with
    | some (.fn A B), some ta => if ta = A then some B else none
    | _, _ => none
  | Γ, .let_ e b =>
    match infer Γ e with
    | some A => infer (A :: Γ) b
    | none => none
  | _, .recNil => some (.record .rowNil)
  | Γ, .recCons l e r =>
    match infer Γ e, infer Γ r with
    | some A, some (.record R) => some (.record (.rowCons l A R))
    | _, _ => none
  | Γ, .argCons l e r =>
    match infer Γ e, infer Γ r with
    | some A, some (.record R) => some (.record (.rowCons l A R))
    | _, _ => none
  | Γ, .proj e l =>
    match infer Γ e with
    | some (.record R) => R.field? l
    | _ => none
  | Γ, .rset e l v =>
    match infer Γ e, infer Γ v with
    | some (.record R), some A => if R.field? l = some A then some (.prim .unit) else none
    | _, _ => none
  | Γ, .inj R l e =>
    match infer Γ e with
    | some A => if R.field? l = some A then some (.variant R) else none
    | none => none
  | Γ, .vcase e l b r =>
    match infer Γ e with
    | some (.variant (.rowCons l' A R)) =>
      match infer (A :: Γ) b, infer (.variant R :: Γ) r with
      | some tb, some tr => if l' = l ∧ tr = tb then some tb else none
      | _, _ => none
    | _ => none
  | Γ, .absurd T e =>
    match infer Γ e with
    | some te => if te = .variant .rowNil then some T else none
    | none => none
  | _, .arrNil A => some (.arr A)
  | Γ, .arrCons e a =>
    match infer Γ e, infer Γ a with
    | some A, some ta => if ta = .arr A then some (.arr A) else none
    | _, _ => none
  | Γ, .aidx _ a i =>
    match infer Γ a, infer Γ i with
    | some (.arr A), some ti => if ti = .prim .long then some A else none
    | _, _ => none
  | Γ, .alen a =>
    match infer Γ a with
    | some (.arr _) => some (.prim .long)
    | _ => none
  | Γ, .anew A n =>
    match infer Γ n with
    | some tn => if tn = .prim .long then some (.arr A) else none
    | none => none
  | Γ, .anewz p n =>
    match infer Γ n with
    | some tn => if tn = .prim .long then some (.arr (.prim p)) else none
    | none => none
  | Γ, .acell _ R a i =>
    match infer Γ a, infer Γ i with
    | some ta, some ti =>
      if R.isRow ∧ ta = .arr (.record R) ∧ ti = .prim .long then some (.record R) else none
    | _, _ => none
  | Γ, .aset _ a i v =>
    match infer Γ a, infer Γ i, infer Γ v with
    | some (.arr A), some ti, some tv =>
      if ti = .prim .long ∧ tv = A then some (.prim .unit) else none
    | _, _, _ => none
  | Γ, .acut a n =>
    match infer Γ a, infer Γ n with
    | some (.arr _), some tn => if tn = .prim .long then some (.prim .unit) else none
    | _, _ => none
  | _, .fnew A n => some (.farr A n)
  | _, .fnewz p n => some (.farr (.prim p) n)
  | _, .rnew R => if R.isRow then some (.record R) else none
  | Γ, .flen a =>
    match infer Γ a with
    | some (.farr _ _) => some (.prim .long)
    | _ => none
  | Γ, .fidx _ a i =>
    match infer Γ a, infer Γ i with
    | some (.farr A _), some ti => if ti = .prim .long then some A else none
    | _, _ => none
  | Γ, .fset _ a i v =>
    match infer Γ a, infer Γ i, infer Γ v with
    | some (.farr A _), some ti, some tv =>
      if ti = .prim .long ∧ tv = A then some (.prim .unit) else none
    | _, _, _ => none
  | Γ, .fcopy _ a s n =>
    match infer Γ a, infer Γ s, infer Γ n with
    | some (.farr A _), some ts, some tn =>
      if ts = .arr A ∧ tn = .prim .long then some (.prim .unit) else none
    | _, _, _ => none
  | Γ, .roll T e =>
    match infer Γ e with
    | some te => if te = T.subst0 (.mu T) then some (.mu T) else none
    | none => none
  | Γ, .unroll e =>
    match infer Γ e with
    | some (.mu T) => some (T.subst0 (.mu T))
    | _ => none
  | Γ, .vlift R' e =>
    match infer Γ e with
    | some (.variant R) => if R.rowSub R' then some (.variant R') else none
    | _ => none
  | Γ, .rtail e =>
    match infer Γ e with
    | some (.record (.rowCons l A R)) =>
      if R.isRow then some (.record (Ty.tailRow (.rowCons l A R))) else none
    | _ => none
  | Γ, .pack T e =>
    match infer Γ e with
    | some te => if te = T.subst0 (T.witness te) then some (.ex T) else none
    | none => none
  | Γ, .unpack e b =>
    match infer Γ e with
    | some (.ex T) =>
      match infer (T :: shiftCtx Γ) b with
      | some tb => tb.unshift?
      | none => none
    | _ => none

/-- **The checker is sound.** A type `infer` computes is a type the rules give. -/
theorem infer_sound (a : ATerm) :
    ∀ (Γ : Ctx) (T : Ty), infer Γ a = some T → HasType [] Γ a.erase T := by
  induction a with
  | var x => intro Γ T h; exact .var h
  | lit c => intro Γ T h; simp only [infer] at h; cases h; exact .lit
  | op1 o a ih =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next p r ta hs ha =>
      split at h
      · next hta => cases h; subst hta; exact .op1 hs (ih _ _ ha)
      · cases h
    · cases h
  | op2 o a b iha ihb =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next p r ta tb hs ha hb =>
      split at h
      · next hab =>
        obtain ⟨hta, htb⟩ := hab
        cases h; subst hta; subst htb
        exact .op2 hs (iha _ _ ha) (ihb _ _ hb)
      · cases h
    · cases h
  | ite c t e ihc iht ihe =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next tc tt te hc ht he =>
      split at h
      · next hab =>
        obtain ⟨htc, hte⟩ := hab
        cases h; subst htc; subst hte
        exact .ite (ihc _ _ hc) (iht _ _ ht) (ihe _ _ he)
      · cases h
    · cases h
  | lam A b ih =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next B hb => cases h; exact .lam (ih _ _ hb)
    · cases h
  | fixfn A B b ih =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next tb hb =>
      split at h
      · next htb => cases h; subst htb; exact .fixfn (ih _ _ hb)
      · cases h
    · cases h
  | app f a ihf iha =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next A B ta hf ha =>
      split at h
      · next hta => cases h; subst hta; exact .app (ihf _ _ hf) (iha _ _ ha)
      · cases h
    · cases h
  | let_ e b ihe ihb =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next A he => exact .let_ (ihe _ _ he) (ihb _ _ h)
    · cases h
  | recNil => intro Γ T h; simp only [infer] at h; cases h; exact .recNil
  | recCons l e r ihe ihr =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next A R he hr => cases h; exact .recCons (ihe _ _ he) (ihr _ _ hr)
    · cases h
  | argCons l e r ihe ihr =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next A R he hr => cases h; exact .argCons (ihe _ _ he) (ihr _ _ hr)
    · cases h
  | proj e l ih =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next R he => exact .proj (ih _ _ he) h
    · cases h
  | rset e l v ihe ihv =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next R A he hv =>
      split at h
      · next hf => cases h; exact .rset (ihe _ _ he) hf (ihv _ _ hv)
      · cases h
    · cases h
  | inj R l e ih =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next A he =>
      split at h
      · next hf => cases h; exact .inj (ih _ _ he) hf
      · cases h
    · cases h
  | vcase e l b r ihe ihb ihr =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next l' A R he =>
      split at h
      · next tb tr hb hr =>
        split at h
        · next hab =>
          obtain ⟨hl, htr⟩ := hab
          cases h; subst hl; subst htr
          exact .vcase (ihe _ _ he) (ihb _ _ hb) (ihr _ _ hr)
        · cases h
      · cases h
    · cases h
  | absurd T' e ih =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next te he =>
      split at h
      · next hte => cases h; subst hte; exact .absurd (ih _ _ he)
      · cases h
    · cases h
  | arrNil A => intro Γ T h; simp only [infer] at h; cases h; exact .arrNil
  | arrCons e a ihe iha =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next A ta he ha =>
      split at h
      · next hta => cases h; subst hta; exact .arrCons (ihe _ _ he) (iha _ _ ha)
      · cases h
    · cases h
  | aidx k a i iha ihi =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next A ti ha hi =>
      split at h
      · next hti => cases h; subst hti; exact .aidx (iha _ _ ha) (ihi _ _ hi)
      · cases h
    · cases h
  | alen a ih =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next A ha => cases h; exact .alen (ih _ _ ha)
    · cases h
  | anew A n ih =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next tn hn =>
      split at h
      · next htn => cases h; subst htn; exact .anew (ih _ _ hn)
      · cases h
    · cases h
  | anewz A n ih =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next tn hn =>
      split at h
      · next htn => cases h; subst htn; exact .anewz (ih _ _ hn)
      · cases h
    · cases h
  | acell k R a i iha ihi =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next ta ti ha hi =>
      split at h
      · next hc =>
        cases h
        obtain ⟨hr, hta, hti⟩ := hc
        subst hta
        subst hti
        exact .acell hr rfl (iha _ _ ha) (ihi _ _ hi)
      · cases h
    · cases h
  | aset k a i v iha ihi ihv =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next A ti tv ha hi hv =>
      split at h
      · next hc =>
        cases h
        obtain ⟨hti, htv⟩ := hc
        subst hti
        subst htv
        exact .aset (iha _ _ ha) (ihi _ _ hi) (ihv _ _ hv)
      · cases h
    · cases h
  | acut a n iha ihn =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next A tn ha hn =>
      split at h
      · next htn => cases h; subst htn; exact .acut (iha _ _ ha) (ihn _ _ hn)
      · cases h
    · cases h
  | fnew A n => intro Γ T h; simp only [infer] at h; cases h; exact .fnew
  | fnewz A n => intro Γ T h; simp only [infer] at h; cases h; exact .fnewz
  | rnew R =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · cases h; exact .rnew (by assumption) rfl
    · cases h
  | flen a ih =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next A n ha => cases h; exact .flen (ih _ _ ha)
    · cases h
  | fidx k a i iha ihi =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next A n ti ha hi =>
      split at h
      · next hti => cases h; subst hti; exact .fidx (iha _ _ ha) (ihi _ _ hi)
      · cases h
    · cases h
  | fset k a i v iha ihi ihv =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next A n ti tv ha hi hv =>
      split at h
      · next hc =>
        cases h
        obtain ⟨hti, htv⟩ := hc
        subst hti
        subst htv
        exact .fset (iha _ _ ha) (ihi _ _ hi) (ihv _ _ hv)
      · cases h
    · cases h
  | fcopy k a s n iha ihs ihn =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next A m ts tn ha hs hn =>
      split at h
      · next hc =>
        cases h
        obtain ⟨hts, htn⟩ := hc
        subst hts
        subst htn
        exact .fcopy (iha _ _ ha) (ihs _ _ hs) (ihn _ _ hn)
      · cases h
    · cases h
  | roll T' e ih =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next te he =>
      split at h
      · next hte => cases h; subst hte; exact .roll (ih _ _ he)
      · cases h
    · cases h
  | unroll e ih =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next T' he => cases h; exact .unroll (ih _ _ he)
    · cases h
  | vlift R' e ih =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next R he =>
      split at h
      · next hr => cases h; exact .vlift hr (ih _ _ he)
      · cases h
    · cases h
  | rtail e ih =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next l A R he =>
      split at h
      · next hr => cases h; exact .rtail hr (ih _ _ he)
      · cases h
    · cases h
  | pack T' e ih =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next te he =>
      split at h
      · next hte =>
        cases h
        have he' := ih _ _ he
        rw [hte] at he'
        exact .pack he'
      · cases h
    · cases h
  | unpack e b ihe ihb =>
    intro Γ T h
    simp only [infer] at h
    split at h
    · next T' he =>
      split at h
      · next tb hb =>
        have hb' := ihb _ _ hb
        rw [← Ty.unshift?_sound h] at hb'
        exact .unpack (ihe _ _ he) hb'
      · cases h
    · cases h

end HobbesCore
