/-
How renaming and substitution of type variables compose. These are the usual
de Bruijn bookkeeping lemmas; the typing rules for `roll`, `unroll`, `pack`
and `unpack` substitute into types, so the proof that typing survives a type
substitution needs them.

Each composition law is first proved for any function that agrees pointwise
with the composite (the primed lemmas), which is the form the induction under
a binder needs, and then specialised.
-/
import HobbesCore.Syntax

namespace HobbesCore

universe u v w

theorem congr2 {α : Sort u} {β : Sort v} {γ : Sort w} (f : α → β → γ) {a a' : α} {b b' : β}
    (h1 : a = a') (h2 : b = b') : f a b = f a' b' := by
  subst h1; subst h2; rfl

/-! ## Renaming after renaming -/

theorem upRen_comp' {ξ ζ θ : Nat → Nat} (h : ∀ n, ζ (ξ n) = θ n) :
    ∀ n, upRen ζ (upRen ξ n) = upRen θ n := by
  intro n
  cases n with
  | zero => rfl
  | succ n => exact congrArg Nat.succ (h n)

theorem Ty.rename_rename' (t : Ty) :
    ∀ (ξ ζ θ : Nat → Nat), (∀ n, ζ (ξ n) = θ n) →
      (t.rename ξ).rename ζ = t.rename θ := by
  induction t with
  | prim p => intro _ _ _ _; rfl
  | ptr n => intro _ _ _ _; rfl
  | var n => intro ξ ζ θ h; exact congrArg Ty.var (h n)
  | fn a b iha ihb => intro ξ ζ θ h; exact congr2 Ty.fn (iha ξ ζ θ h) (ihb ξ ζ θ h)
  | arr t ih => intro ξ ζ θ h; exact congrArg Ty.arr (ih ξ ζ θ h)
  | farr t n ih => intro ξ ζ θ h; exact congrArg (Ty.farr · n) (ih ξ ζ θ h)
  | rowNil => intro _ _ _ _; rfl
  | rowCons l t r iht ihr =>
    intro ξ ζ θ h; exact congr2 (Ty.rowCons l) (iht ξ ζ θ h) (ihr ξ ζ θ h)
  | record r ih => intro ξ ζ θ h; exact congrArg Ty.record (ih ξ ζ θ h)
  | variant r ih => intro ξ ζ θ h; exact congrArg Ty.variant (ih ξ ζ θ h)
  | mu t ih =>
    intro ξ ζ θ h
    exact congrArg Ty.mu (ih (upRen ξ) (upRen ζ) (upRen θ) (upRen_comp' h))
  | ex t ih =>
    intro ξ ζ θ h
    exact congrArg Ty.ex (ih (upRen ξ) (upRen ζ) (upRen θ) (upRen_comp' h))

theorem Ty.rename_rename (t : Ty) (ξ ζ : Nat → Nat) :
    (t.rename ξ).rename ζ = t.rename (fun n => ζ (ξ n)) :=
  Ty.rename_rename' t ξ ζ (fun n => ζ (ξ n)) (fun _ => rfl)

/-! ## Substitution after renaming -/

theorem upTy_ren' {ξ : Nat → Nat} {σ τ : Nat → Ty} (h : ∀ n, σ (ξ n) = τ n) :
    ∀ n, upTy σ (upRen ξ n) = upTy τ n := by
  intro n
  cases n with
  | zero => rfl
  | succ n => exact congrArg Ty.shift (h n)

theorem Ty.rename_subst' (t : Ty) :
    ∀ (ξ : Nat → Nat) (σ τ : Nat → Ty), (∀ n, σ (ξ n) = τ n) →
      (t.rename ξ).subst σ = t.subst τ := by
  induction t with
  | prim p => intro _ _ _ _; rfl
  | ptr n => intro _ _ _ _; rfl
  | var n => intro ξ σ τ h; exact h n
  | fn a b iha ihb => intro ξ σ τ h; exact congr2 Ty.fn (iha ξ σ τ h) (ihb ξ σ τ h)
  | arr t ih => intro ξ σ τ h; exact congrArg Ty.arr (ih ξ σ τ h)
  | farr t n ih => intro ξ σ τ h; exact congrArg (Ty.farr · n) (ih ξ σ τ h)
  | rowNil => intro _ _ _ _; rfl
  | rowCons l t r iht ihr =>
    intro ξ σ τ h; exact congr2 (Ty.rowCons l) (iht ξ σ τ h) (ihr ξ σ τ h)
  | record r ih => intro ξ σ τ h; exact congrArg Ty.record (ih ξ σ τ h)
  | variant r ih => intro ξ σ τ h; exact congrArg Ty.variant (ih ξ σ τ h)
  | mu t ih =>
    intro ξ σ τ h
    exact congrArg Ty.mu (ih (upRen ξ) (upTy σ) (upTy τ) (upTy_ren' h))
  | ex t ih =>
    intro ξ σ τ h
    exact congrArg Ty.ex (ih (upRen ξ) (upTy σ) (upTy τ) (upTy_ren' h))

theorem Ty.rename_subst (t : Ty) (ξ : Nat → Nat) (σ : Nat → Ty) :
    (t.rename ξ).subst σ = t.subst (fun n => σ (ξ n)) :=
  Ty.rename_subst' t ξ σ (fun n => σ (ξ n)) (fun _ => rfl)

/-! ## Renaming after substitution -/

theorem upTy_rename' {σ τ : Nat → Ty} {ξ : Nat → Nat}
    (h : ∀ n, (σ n).rename ξ = τ n) :
    ∀ n, (upTy σ n).rename (upRen ξ) = upTy τ n := by
  intro n
  cases n with
  | zero => rfl
  | succ n =>
    exact ((Ty.rename_rename (σ n) Nat.succ (upRen ξ)).trans
      (Ty.rename_rename (σ n) ξ Nat.succ).symm).trans (congrArg Ty.shift (h n))

theorem Ty.subst_rename' (t : Ty) :
    ∀ (σ : Nat → Ty) (ξ : Nat → Nat) (τ : Nat → Ty), (∀ n, (σ n).rename ξ = τ n) →
      (t.subst σ).rename ξ = t.subst τ := by
  induction t with
  | prim p => intro _ _ _ _; rfl
  | ptr n => intro _ _ _ _; rfl
  | var n => intro σ ξ τ h; exact h n
  | fn a b iha ihb => intro σ ξ τ h; exact congr2 Ty.fn (iha σ ξ τ h) (ihb σ ξ τ h)
  | arr t ih => intro σ ξ τ h; exact congrArg Ty.arr (ih σ ξ τ h)
  | farr t n ih => intro σ ξ τ h; exact congrArg (Ty.farr · n) (ih σ ξ τ h)
  | rowNil => intro _ _ _ _; rfl
  | rowCons l t r iht ihr =>
    intro σ ξ τ h; exact congr2 (Ty.rowCons l) (iht σ ξ τ h) (ihr σ ξ τ h)
  | record r ih => intro σ ξ τ h; exact congrArg Ty.record (ih σ ξ τ h)
  | variant r ih => intro σ ξ τ h; exact congrArg Ty.variant (ih σ ξ τ h)
  | mu t ih =>
    intro σ ξ τ h
    exact congrArg Ty.mu (ih (upTy σ) (upRen ξ) (upTy τ) (upTy_rename' h))
  | ex t ih =>
    intro σ ξ τ h
    exact congrArg Ty.ex (ih (upTy σ) (upRen ξ) (upTy τ) (upTy_rename' h))

theorem Ty.subst_rename (t : Ty) (σ : Nat → Ty) (ξ : Nat → Nat) :
    (t.subst σ).rename ξ = t.subst (fun n => (σ n).rename ξ) :=
  Ty.subst_rename' t σ ξ (fun n => (σ n).rename ξ) (fun _ => rfl)

/-! ## Substitution after substitution -/

theorem upTy_subst' {σ τ θ : Nat → Ty} (h : ∀ n, (σ n).subst τ = θ n) :
    ∀ n, (upTy σ n).subst (upTy τ) = upTy θ n := by
  intro n
  cases n with
  | zero => rfl
  | succ n =>
    exact ((Ty.rename_subst (σ n) Nat.succ (upTy τ)).trans
      (Ty.subst_rename (σ n) τ Nat.succ).symm).trans (congrArg Ty.shift (h n))

theorem Ty.subst_subst' (t : Ty) :
    ∀ (σ τ θ : Nat → Ty), (∀ n, (σ n).subst τ = θ n) →
      (t.subst σ).subst τ = t.subst θ := by
  induction t with
  | prim p => intro _ _ _ _; rfl
  | ptr n => intro _ _ _ _; rfl
  | var n => intro σ τ θ h; exact h n
  | fn a b iha ihb => intro σ τ θ h; exact congr2 Ty.fn (iha σ τ θ h) (ihb σ τ θ h)
  | arr t ih => intro σ τ θ h; exact congrArg Ty.arr (ih σ τ θ h)
  | farr t n ih => intro σ τ θ h; exact congrArg (Ty.farr · n) (ih σ τ θ h)
  | rowNil => intro _ _ _ _; rfl
  | rowCons l t r iht ihr =>
    intro σ τ θ h; exact congr2 (Ty.rowCons l) (iht σ τ θ h) (ihr σ τ θ h)
  | record r ih => intro σ τ θ h; exact congrArg Ty.record (ih σ τ θ h)
  | variant r ih => intro σ τ θ h; exact congrArg Ty.variant (ih σ τ θ h)
  | mu t ih =>
    intro σ τ θ h
    exact congrArg Ty.mu (ih (upTy σ) (upTy τ) (upTy θ) (upTy_subst' h))
  | ex t ih =>
    intro σ τ θ h
    exact congrArg Ty.ex (ih (upTy σ) (upTy τ) (upTy θ) (upTy_subst' h))

theorem Ty.subst_subst (t : Ty) (σ τ : Nat → Ty) :
    (t.subst σ).subst τ = t.subst (fun n => (σ n).subst τ) :=
  Ty.subst_subst' t σ τ (fun n => (σ n).subst τ) (fun _ => rfl)

/-! ## The identity substitution, and renaming as a substitution -/

theorem upTy_id' {σ : Nat → Ty} (h : ∀ n, σ n = .var n) :
    ∀ n, upTy σ n = .var n := by
  intro n
  cases n with
  | zero => rfl
  | succ n => exact congrArg Ty.shift (h n)

theorem Ty.subst_id' (t : Ty) :
    ∀ (σ : Nat → Ty), (∀ n, σ n = .var n) → t.subst σ = t := by
  induction t with
  | prim p => intro _ _; rfl
  | ptr n => intro _ _; rfl
  | var n => intro σ h; exact h n
  | fn a b iha ihb => intro σ h; exact congr2 Ty.fn (iha σ h) (ihb σ h)
  | arr t ih => intro σ h; exact congrArg Ty.arr (ih σ h)
  | farr t n ih => intro σ h; exact congrArg (Ty.farr · n) (ih σ h)
  | rowNil => intro _ _; rfl
  | rowCons l t r iht ihr => intro σ h; exact congr2 (Ty.rowCons l) (iht σ h) (ihr σ h)
  | record r ih => intro σ h; exact congrArg Ty.record (ih σ h)
  | variant r ih => intro σ h; exact congrArg Ty.variant (ih σ h)
  | mu t ih => intro σ h; exact congrArg Ty.mu (ih (upTy σ) (upTy_id' h))
  | ex t ih => intro σ h; exact congrArg Ty.ex (ih (upTy σ) (upTy_id' h))

theorem upTy_var' {ξ : Nat → Nat} {σ : Nat → Ty} (h : ∀ n, σ n = .var (ξ n)) :
    ∀ n, upTy σ n = .var (upRen ξ n) := by
  intro n
  cases n with
  | zero => rfl
  | succ n => exact congrArg Ty.shift (h n)

theorem Ty.rename_eq_subst' (t : Ty) :
    ∀ (ξ : Nat → Nat) (σ : Nat → Ty), (∀ n, σ n = .var (ξ n)) →
      t.rename ξ = t.subst σ := by
  induction t with
  | prim p => intro _ _ _; rfl
  | ptr n => intro _ _ _; rfl
  | var n => intro ξ σ h; exact (h n).symm
  | fn a b iha ihb => intro ξ σ h; exact congr2 Ty.fn (iha ξ σ h) (ihb ξ σ h)
  | arr t ih => intro ξ σ h; exact congrArg Ty.arr (ih ξ σ h)
  | farr t n ih => intro ξ σ h; exact congrArg (Ty.farr · n) (ih ξ σ h)
  | rowNil => intro _ _ _; rfl
  | rowCons l t r iht ihr =>
    intro ξ σ h; exact congr2 (Ty.rowCons l) (iht ξ σ h) (ihr ξ σ h)
  | record r ih => intro ξ σ h; exact congrArg Ty.record (ih ξ σ h)
  | variant r ih => intro ξ σ h; exact congrArg Ty.variant (ih ξ σ h)
  | mu t ih => intro ξ σ h; exact congrArg Ty.mu (ih (upRen ξ) (upTy σ) (upTy_var' h))
  | ex t ih => intro ξ σ h; exact congrArg Ty.ex (ih (upRen ξ) (upTy σ) (upTy_var' h))

/-! ## The laws the typing proofs use -/

/-- Shifting is the substitution that sends each variable to the next. -/
theorem Ty.shift_eq_subst (t : Ty) : t.shift = t.subst (fun n => .var (n + 1)) :=
  Ty.rename_eq_subst' t Nat.succ (fun n => .var (n + 1)) (fun _ => rfl)

/-- Substituting under a binder commutes with shifting past it. -/
theorem Ty.shift_subst_up (t : Ty) (σ : Nat → Ty) :
    t.shift.subst (upTy σ) = (t.subst σ).shift :=
  (Ty.rename_subst t Nat.succ (upTy σ)).trans (Ty.subst_rename t σ Nat.succ).symm

/-- Filling in a variable that a shift has just made room for changes nothing. -/
theorem Ty.shift_subst_inst (t w : Ty) : t.shift.subst (instTy w) = t :=
  (Ty.rename_subst' t Nat.succ (instTy w) Ty.var (fun _ => rfl)).trans
    (Ty.subst_id' t Ty.var (fun _ => rfl))

/-- Substitution distributes over filling in the outermost bound variable. -/
theorem Ty.subst0_subst (t w : Ty) (σ : Nat → Ty) :
    (t.subst0 w).subst σ = (t.subst (upTy σ)).subst0 (w.subst σ) := by
  have h : ∀ n, (upTy σ n).subst (instTy (w.subst σ)) = (instTy w n).subst σ := by
    intro n
    cases n with
    | zero => rfl
    | succ n => exact Ty.shift_subst_inst (σ n) (w.subst σ)
  exact (Ty.subst_subst t (instTy w) σ).trans
    (Ty.subst_subst' t (upTy σ) (instTy (w.subst σ)) _ h).symm

/-! ## Rows -/

theorem Ty.field?_cons_eq (l : String) (t r : Ty) :
    (Ty.rowCons l t r).field? l = some t := by
  show (if l = l then some t else r.field? l) = some t
  exact if_pos rfl

theorem Ty.field?_cons_ne {l l' : String} (t r : Ty) (h : l ≠ l') :
    (Ty.rowCons l' t r).field? l = r.field? l := by
  show (if l = l' then some t else r.field? l) = r.field? l
  exact if_neg h

/-- The empty row has no members. -/
theorem Ty.rowNil_field? {l : String} {A : Ty} (h : Ty.rowNil.field? l = some A) : False := by
  have h' : (none : Option Ty) = some A := h
  cases h'

/-- A member of a row is still a member, at the substituted type, after substitution. -/
theorem Ty.field?_subst (σ : Nat → Ty) {l : String} {A : Ty} (r : Ty)
    (h : r.field? l = some A) : (r.subst σ).field? l = some (A.subst σ) := by
  induction r with
  | rowCons l' t r _ ih =>
    by_cases hl : l = l'
    · subst hl
      rw [Ty.field?_cons_eq] at h
      have ht : t = A := Option.some.inj h
      subst ht
      exact Ty.field?_cons_eq l (t.subst σ) (r.subst σ)
    · rw [Ty.field?_cons_ne t r hl] at h
      exact (Ty.field?_cons_ne (t.subst σ) (r.subst σ) hl).trans (ih h)
  | _ =>
    have h' : (none : Option Ty) = some A := h
    cases h'

/-- A member of a row is a member, at the same type, of a row that has every member of it. -/
theorem Ty.rowSub_field : ∀ (R : Ty) {R' : Ty} {l : String} {A : Ty},
    R.rowSub R' = true → R.field? l = some A → R'.field? l = some A
  | .rowCons l' t r, R', l, A, h, hf => by
    have h' : (decide (R'.field? l' = some t) && r.rowSub R') = true := h
    rw [Bool.and_eq_true, decide_eq_true_eq] at h'
    by_cases hl : l = l'
    · subst hl
      rw [Ty.field?_cons_eq] at hf
      cases hf
      exact h'.1
    · rw [Ty.field?_cons_ne t r hl] at hf
      exact Ty.rowSub_field r h'.2 hf
  | .rowNil, _, _, _, _, hf => (Ty.rowNil_field? hf).elim
  | .prim _, _, _, _, h, _ | .var _, _, _, _, h, _ | .fn _ _, _, _, _, h, _
  | .arr _, _, _, _, h, _ | .farr _ _, _, _, _, h, _ | .record _, _, _, _, h, _
  | .variant _, _, _, _, h, _ | .mu _, _, _, _, h, _ | .ex _, _, _, _, h, _
  | .ptr _, _, _, _, h, _ => by cases h

/-- A row that has every member of another still has after substitution. -/
theorem Ty.rowSub_subst (σ : Nat → Ty) : ∀ (R R' : Ty),
    R.rowSub R' = true → (R.subst σ).rowSub (R'.subst σ) = true
  | .rowCons l t r, R', h => by
    have h' : (decide (R'.field? l = some t) && r.rowSub R') = true := h
    rw [Bool.and_eq_true, decide_eq_true_eq] at h'
    show (decide ((R'.subst σ).field? l = some (t.subst σ)) && (r.subst σ).rowSub (R'.subst σ)) = true
    rw [Bool.and_eq_true, decide_eq_true_eq]
    exact ⟨Ty.field?_subst σ R' h'.1, Ty.rowSub_subst σ r R' h'.2⟩
  | .rowNil, _, _ => rfl
  | .prim _, _, h | .var _, _, h | .fn _ _, _, h | .arr _, _, h | .farr _ _, _, h
  | .record _, _, h | .variant _, _, h | .mu _, _, h | .ex _, _, h | .ptr _, _, h => by cases h

/-- A row is still a row after substitution, with the same labels. -/
theorem Ty.isRow_subst (σ : Nat → Ty) (r : Ty) (h : r.isRow = true) :
    (r.subst σ).isRow = true ∧ (r.subst σ).labels = r.labels := by
  induction r with
  | rowNil => exact ⟨rfl, rfl⟩
  | rowCons l t r _ ih =>
    obtain ⟨h1, h2⟩ := ih h
    exact ⟨h1, by show l :: _ = l :: _; rw [h2]⟩
  | _ => cases h

theorem Ty.relabel_subst (σ : Nat → Ty) (r : Ty) (h : r.isRow = true) :
    ∀ (ls : List String), (r.relabel ls).subst σ = (r.subst σ).relabel ls := by
  induction r with
  | rowNil => intro ls; cases ls <;> rfl
  | rowCons l t r _ ih =>
    intro ls
    cases ls with
    | nil => rfl
    | cons l' ls =>
      show Ty.rowCons l' (t.subst σ) ((r.relabel ls).subst σ) = _
      rw [ih h ls]
      rfl
  | _ => cases h

/-- The tail of a record's members is the same tail under a substitution of types. -/
theorem Ty.tailRow_subst (σ : Nat → Ty) (l : String) (t r : Ty) (h : r.isRow = true) :
    (Ty.tailRow (.rowCons l t r)).subst σ = Ty.tailRow ((Ty.rowCons l t r).subst σ) := by
  show (r.relabel (tailLabels (l :: r.labels))).subst σ =
    (r.subst σ).relabel (tailLabels (l :: (r.subst σ).labels))
  rw [(Ty.isRow_subst σ r h).2, Ty.relabel_subst σ r h]

end HobbesCore
