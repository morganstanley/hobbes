/-
Type soundness for the core calculus.

* `progress`: a closed, well-typed term is a value, or takes a step, or is
  about to read an array out of bounds.
* `preservation`: a step leaves a term's type unchanged.
* `type_safety`: the two together, over any number of steps.
-/
import HobbesCore.TypeSubst
import HobbesCore.Typing
import HobbesCore.Semantics

namespace HobbesCore

/-! ## Contexts -/

theorem lookup_nil {x : Nat} {A : Ty} (h : lookup [] x = some A) : False := by
  have h' : (none : Option Ty) = some A := h
  cases h'

theorem lookup_substCtx (σ : Nat → Ty) :
    ∀ (Γ : Ctx) (x : Nat) (A : Ty), lookup Γ x = some A →
      lookup (substCtx σ Γ) x = some (A.subst σ)
  | [], _, _, h => (lookup_nil h).elim
  | B :: _, 0, A, h => by
    have hBA : B = A := Option.some.inj h
    subst hBA
    rfl
  | _ :: Γ, x + 1, A, h => lookup_substCtx σ Γ x A h

theorem lookup_shiftCtx :
    ∀ (Γ : Ctx) (x : Nat) (A : Ty), lookup Γ x = some A →
      lookup (shiftCtx Γ) x = some A.shift
  | [], _, _, h => (lookup_nil h).elim
  | B :: _, 0, A, h => by
    have hBA : B = A := Option.some.inj h
    subst hBA
    rfl
  | _ :: Γ, x + 1, A, h => lookup_shiftCtx Γ x A h

theorem lookup_shiftCtx_inv :
    ∀ (Γ : Ctx) (x : Nat) (A : Ty), lookup (shiftCtx Γ) x = some A →
      ∃ A', lookup Γ x = some A' ∧ A = A'.shift
  | [], _, _, h => (lookup_nil h).elim
  | B :: _, 0, _, h => ⟨B, rfl, (Option.some.inj h).symm⟩
  | _ :: Γ, x + 1, A, h => lookup_shiftCtx_inv Γ x A h

theorem shiftCtx_eq_substCtx :
    ∀ (Γ : Ctx), shiftCtx Γ = substCtx (fun n => .var (n + 1)) Γ
  | [] => rfl
  | A :: Γ => congr2 List.cons (Ty.shift_eq_subst A) (shiftCtx_eq_substCtx Γ)

theorem shiftCtx_substCtx_up (σ : Nat → Ty) :
    ∀ (Γ : Ctx), substCtx (upTy σ) (shiftCtx Γ) = shiftCtx (substCtx σ Γ)
  | [] => rfl
  | A :: Γ => congr2 List.cons (Ty.shift_subst_up A σ) (shiftCtx_substCtx_up σ Γ)

theorem shiftCtx_substCtx_inst (w : Ty) :
    ∀ (Γ : Ctx), substCtx (instTy w) (shiftCtx Γ) = Γ
  | [] => rfl
  | A :: Γ => congr2 List.cons (Ty.shift_subst_inst A w) (shiftCtx_substCtx_inst w Γ)

/-! ## Typing survives a substitution of type variables -/

theorem tsubst_unpack_aux {Γ : Ctx} {T B : Ty} {b : Term} {σ : Nat → Ty}
    (h : HasType (substCtx (upTy σ) (T :: shiftCtx Γ)) b (B.shift.subst (upTy σ))) :
    HasType (T.subst (upTy σ) :: shiftCtx (substCtx σ Γ)) b (B.subst σ).shift := by
  have h' : HasType (T.subst (upTy σ) :: substCtx (upTy σ) (shiftCtx Γ)) b
      (B.shift.subst (upTy σ)) := h
  rw [shiftCtx_substCtx_up, Ty.shift_subst_up] at h'
  exact h'

theorem HasType.tsubst {Γ : Ctx} {e : Term} {T : Ty} (h : HasType Γ e T) :
    ∀ (σ : Nat → Ty), HasType (substCtx σ Γ) e (T.subst σ) := by
  induction h with
  | var hx => intro σ; exact .var (lookup_substCtx σ _ _ _ hx)
  | lit => intro σ; exact .lit
  | op1 hs _ ih => intro σ; exact .op1 hs (ih σ)
  | op2 hs _ _ iha ihb => intro σ; exact .op2 hs (iha σ) (ihb σ)
  | ite _ _ _ ihc iht ihe => intro σ; exact .ite (ihc σ) (iht σ) (ihe σ)
  | lam _ ih => intro σ; exact .lam (ih σ)
  | fixfn _ ih => intro σ; exact .fixfn (ih σ)
  | app _ _ ihf iha => intro σ; exact .app (ihf σ) (iha σ)
  | let_ _ _ ihe ihb => intro σ; exact .let_ (ihe σ) (ihb σ)
  | recNil => intro σ; exact .recNil
  | recCons _ _ ihe ihr => intro σ; exact .recCons (ihe σ) (ihr σ)
  | proj _ hf ih => intro σ; exact .proj (ih σ) (Ty.field?_subst σ _ hf)
  | inj _ hf ih => intro σ; exact .inj (ih σ) (Ty.field?_subst σ _ hf)
  | vcase _ _ _ ihe ihb ihr => intro σ; exact .vcase (ihe σ) (ihb σ) (ihr σ)
  | absurd _ ih => intro σ; exact .absurd (ih σ)
  | arrNil => intro σ; exact .arrNil
  | arrCons _ _ ihe iha => intro σ; exact .arrCons (ihe σ) (iha σ)
  | aidx _ _ iha ihi => intro σ; exact .aidx (iha σ) (ihi σ)
  | alen _ ih => intro σ; exact .alen (ih σ)
  | roll _ ih =>
    intro σ
    have h := ih σ
    rw [Ty.subst0_subst] at h
    exact .roll h
  | unroll _ ih =>
    intro σ
    rw [Ty.subst0_subst]
    exact .unroll (ih σ)
  | pack _ ih =>
    intro σ
    have h := ih σ
    rw [Ty.subst0_subst] at h
    exact .pack h
  | unpack _ _ ihe ihb =>
    intro σ
    exact .unpack (ihe σ) (tsubst_unpack_aux (ihb (upTy σ)))

/-- Typing survives making room for a new type variable. -/
theorem HasType.tshift {Γ : Ctx} {e : Term} {T : Ty} (h : HasType Γ e T) :
    HasType (shiftCtx Γ) e T.shift := by
  rw [shiftCtx_eq_substCtx, Ty.shift_eq_subst]
  exact h.tsubst _

/-- Opening an `unpack` body at the witness type `W`. -/
theorem HasType.unpack_inst {Γ : Ctx} {T B : Ty} {b : Term} (W : Ty)
    (hb : HasType (T :: shiftCtx Γ) b B.shift) : HasType (T.subst0 W :: Γ) b B := by
  have h : HasType (T.subst (instTy W) :: substCtx (instTy W) (shiftCtx Γ)) b
      (B.shift.subst (instTy W)) := hb.tsubst (instTy W)
  rw [shiftCtx_substCtx_inst, Ty.shift_subst_inst] at h
  exact h

/-! ## Typing survives a renaming of term variables -/

theorem ren_cons {Γ Δ : Ctx} {ξ : Nat → Nat} (B : Ty)
    (hξ : ∀ x A, lookup Γ x = some A → lookup Δ (ξ x) = some A) :
    ∀ x A, lookup (B :: Γ) x = some A → lookup (B :: Δ) (upRen ξ x) = some A := by
  intro x A h
  cases x with
  | zero => exact h
  | succ n => exact hξ n A h

theorem ren_shift {Γ Δ : Ctx} {ξ : Nat → Nat}
    (hξ : ∀ x A, lookup Γ x = some A → lookup Δ (ξ x) = some A) :
    ∀ x A, lookup (shiftCtx Γ) x = some A → lookup (shiftCtx Δ) (ξ x) = some A := by
  intro x A h
  obtain ⟨A', h', rfl⟩ := lookup_shiftCtx_inv Γ x A h
  exact lookup_shiftCtx Δ (ξ x) A' (hξ x A' h')

theorem HasType.rename {Γ : Ctx} {e : Term} {T : Ty} (h : HasType Γ e T) :
    ∀ {Δ : Ctx} (ξ : Nat → Nat),
      (∀ x A, lookup Γ x = some A → lookup Δ (ξ x) = some A) →
      HasType Δ (e.rename ξ) T := by
  induction h with
  | var hx => intro Δ ξ hξ; exact .var (hξ _ _ hx)
  | lit => intro Δ ξ hξ; exact .lit
  | op1 hs _ ih => intro Δ ξ hξ; exact .op1 hs (ih ξ hξ)
  | op2 hs _ _ iha ihb => intro Δ ξ hξ; exact .op2 hs (iha ξ hξ) (ihb ξ hξ)
  | ite _ _ _ ihc iht ihe => intro Δ ξ hξ; exact .ite (ihc ξ hξ) (iht ξ hξ) (ihe ξ hξ)
  | lam _ ih => intro Δ ξ hξ; exact .lam (ih (upRen ξ) (ren_cons _ hξ))
  | fixfn _ ih =>
    intro Δ ξ hξ
    exact .fixfn (ih (upRen (upRen ξ)) (ren_cons _ (ren_cons _ hξ)))
  | app _ _ ihf iha => intro Δ ξ hξ; exact .app (ihf ξ hξ) (iha ξ hξ)
  | let_ _ _ ihe ihb =>
    intro Δ ξ hξ; exact .let_ (ihe ξ hξ) (ihb (upRen ξ) (ren_cons _ hξ))
  | recNil => intro Δ ξ hξ; exact .recNil
  | recCons _ _ ihe ihr => intro Δ ξ hξ; exact .recCons (ihe ξ hξ) (ihr ξ hξ)
  | proj _ hf ih => intro Δ ξ hξ; exact .proj (ih ξ hξ) hf
  | inj _ hf ih => intro Δ ξ hξ; exact .inj (ih ξ hξ) hf
  | vcase _ _ _ ihe ihb ihr =>
    intro Δ ξ hξ
    exact .vcase (ihe ξ hξ) (ihb (upRen ξ) (ren_cons _ hξ)) (ihr (upRen ξ) (ren_cons _ hξ))
  | absurd _ ih => intro Δ ξ hξ; exact .absurd (ih ξ hξ)
  | arrNil => intro Δ ξ hξ; exact .arrNil
  | arrCons _ _ ihe iha => intro Δ ξ hξ; exact .arrCons (ihe ξ hξ) (iha ξ hξ)
  | aidx _ _ iha ihi => intro Δ ξ hξ; exact .aidx (iha ξ hξ) (ihi ξ hξ)
  | alen _ ih => intro Δ ξ hξ; exact .alen (ih ξ hξ)
  | roll _ ih => intro Δ ξ hξ; exact .roll (ih ξ hξ)
  | unroll _ ih => intro Δ ξ hξ; exact .unroll (ih ξ hξ)
  | pack _ ih => intro Δ ξ hξ; exact .pack (ih ξ hξ)
  | unpack _ _ ihe ihb =>
    intro Δ ξ hξ
    exact .unpack (ihe ξ hξ) (ihb (upRen ξ) (ren_cons _ (ren_shift hξ)))

/-! ## Typing survives a substitution of term variables -/

theorem sub_cons {Γ Δ : Ctx} {σ : Nat → Term} (B : Ty)
    (hσ : ∀ x A, lookup Γ x = some A → HasType Δ (σ x) A) :
    ∀ x A, lookup (B :: Γ) x = some A → HasType (B :: Δ) (upTm σ x) A := by
  intro x A h
  cases x with
  | zero =>
    have hBA : B = A := Option.some.inj h
    subst hBA
    exact .var rfl
  | succ n => exact (hσ n A h).rename Nat.succ (fun _ _ hx => hx)

theorem sub_shift {Γ Δ : Ctx} {σ : Nat → Term}
    (hσ : ∀ x A, lookup Γ x = some A → HasType Δ (σ x) A) :
    ∀ x A, lookup (shiftCtx Γ) x = some A → HasType (shiftCtx Δ) (σ x) A := by
  intro x A h
  obtain ⟨A', h', rfl⟩ := lookup_shiftCtx_inv Γ x A h
  exact (hσ x A' h').tshift

theorem HasType.subst {Γ : Ctx} {e : Term} {T : Ty} (h : HasType Γ e T) :
    ∀ {Δ : Ctx} (σ : Nat → Term),
      (∀ x A, lookup Γ x = some A → HasType Δ (σ x) A) →
      HasType Δ (e.subst σ) T := by
  induction h with
  | var hx => intro Δ σ hσ; exact hσ _ _ hx
  | lit => intro Δ σ hσ; exact .lit
  | op1 hs _ ih => intro Δ σ hσ; exact .op1 hs (ih σ hσ)
  | op2 hs _ _ iha ihb => intro Δ σ hσ; exact .op2 hs (iha σ hσ) (ihb σ hσ)
  | ite _ _ _ ihc iht ihe => intro Δ σ hσ; exact .ite (ihc σ hσ) (iht σ hσ) (ihe σ hσ)
  | lam _ ih => intro Δ σ hσ; exact .lam (ih (upTm σ) (sub_cons _ hσ))
  | fixfn _ ih =>
    intro Δ σ hσ
    exact .fixfn (ih (upTm (upTm σ)) (sub_cons _ (sub_cons _ hσ)))
  | app _ _ ihf iha => intro Δ σ hσ; exact .app (ihf σ hσ) (iha σ hσ)
  | let_ _ _ ihe ihb =>
    intro Δ σ hσ; exact .let_ (ihe σ hσ) (ihb (upTm σ) (sub_cons _ hσ))
  | recNil => intro Δ σ hσ; exact .recNil
  | recCons _ _ ihe ihr => intro Δ σ hσ; exact .recCons (ihe σ hσ) (ihr σ hσ)
  | proj _ hf ih => intro Δ σ hσ; exact .proj (ih σ hσ) hf
  | inj _ hf ih => intro Δ σ hσ; exact .inj (ih σ hσ) hf
  | vcase _ _ _ ihe ihb ihr =>
    intro Δ σ hσ
    exact .vcase (ihe σ hσ) (ihb (upTm σ) (sub_cons _ hσ)) (ihr (upTm σ) (sub_cons _ hσ))
  | absurd _ ih => intro Δ σ hσ; exact .absurd (ih σ hσ)
  | arrNil => intro Δ σ hσ; exact .arrNil
  | arrCons _ _ ihe iha => intro Δ σ hσ; exact .arrCons (ihe σ hσ) (iha σ hσ)
  | aidx _ _ iha ihi => intro Δ σ hσ; exact .aidx (iha σ hσ) (ihi σ hσ)
  | alen _ ih => intro Δ σ hσ; exact .alen (ih σ hσ)
  | roll _ ih => intro Δ σ hσ; exact .roll (ih σ hσ)
  | unroll _ ih => intro Δ σ hσ; exact .unroll (ih σ hσ)
  | pack _ ih => intro Δ σ hσ; exact .pack (ih σ hσ)
  | unpack _ _ ihe ihb =>
    intro Δ σ hσ
    exact .unpack (ihe σ hσ) (ihb (upTm σ) (sub_cons _ (sub_shift hσ)))

/-- Replacing the variable a binder introduced with a term of its type. -/
theorem HasType.subst0 {Γ : Ctx} {b v : Term} {A B : Ty}
    (hb : HasType (A :: Γ) b B) (hv : HasType Γ v A) : HasType Γ (b.subst0 v) B := by
  refine hb.subst (instTm v) ?_
  intro x C h
  cases x with
  | zero =>
    have hAC : A = C := Option.some.inj h
    subst hAC
    exact hv
  | succ n => exact .var h

/-- The same for the two variables a recursive function binds. -/
theorem HasType.subst2 {Γ : Ctx} {b v f : Term} {A F B : Ty}
    (hb : HasType (A :: F :: Γ) b B) (hv : HasType Γ v A) (hf : HasType Γ f F) :
    HasType Γ (b.subst (instTm2 v f)) B := by
  refine hb.subst (instTm2 v f) ?_
  intro x C h
  cases x with
  | zero =>
    have hAC : A = C := Option.some.inj h
    subst hAC
    exact hv
  | succ n =>
    cases n with
    | zero =>
      have hFC : F = C := Option.some.inj h
      subst hFC
      exact hf
    | succ n => exact .var h

/-! ## Reading a typing derivation backwards -/

theorem lam_inv {Γ : Ctx} {b : Term} {A B : Ty} (h : HasType Γ (.lam b) (.fn A B)) :
    HasType (A :: Γ) b B := by
  cases h with
  | lam hb => exact hb

theorem fixfn_inv {Γ : Ctx} {b : Term} {A B : Ty} (h : HasType Γ (.fixfn b) (.fn A B)) :
    HasType (A :: .fn A B :: Γ) b B := by
  cases h with
  | fixfn hb => exact hb

theorem recCons_inv {Γ : Ctx} {l : String} {e r : Term} {R : Ty}
    (h : HasType Γ (.recCons l e r) (.record R)) :
    ∃ A R', R = .rowCons l A R' ∧ HasType Γ e A ∧ HasType Γ r (.record R') := by
  cases h with
  | recCons he hr => exact ⟨_, _, rfl, he, hr⟩

theorem inj_inv {Γ : Ctx} {l : String} {e : Term} {R : Ty}
    (h : HasType Γ (.inj l e) (.variant R)) :
    ∃ A, HasType Γ e A ∧ R.field? l = some A := by
  cases h with
  | inj he hf => exact ⟨_, he, hf⟩

theorem arrCons_inv {Γ : Ctx} {e a : Term} {A : Ty}
    (h : HasType Γ (.arrCons e a) (.arr A)) : HasType Γ e A ∧ HasType Γ a (.arr A) := by
  cases h with
  | arrCons he ha => exact ⟨he, ha⟩

theorem roll_inv {Γ : Ctx} {e : Term} {T : Ty} (h : HasType Γ (.roll e) (.mu T)) :
    HasType Γ e (T.subst0 (.mu T)) := by
  cases h with
  | roll he => exact he

theorem pack_inv {Γ : Ctx} {e : Term} {T : Ty} (h : HasType Γ (.pack e) (.ex T)) :
    ∃ W, HasType Γ e (T.subst0 W) := by
  cases h with
  | pack he => exact ⟨_, he⟩

/-! ## The shape of a value follows from its type -/

theorem lit_inv {Γ : Ctx} {c : Const} {T : Ty} (h : HasType Γ (.lit c) T) :
    T = .prim c.prim := by
  cases h with
  | lit => rfl

/-- A value of primitive type is a constant of that type. -/
theorem canon_prim {Γ : Ctx} {v : Term} {p : Prim} (hv : Value v)
    (ht : HasType Γ v (.prim p)) : ∃ c, v = .lit c ∧ c.prim = p := by
  cases hv with
  | lit =>
    have h := lit_inv ht
    injection h with h
    exact ⟨_, rfl, h.symm⟩
  | _ => cases ht

theorem canon_bool {Γ : Ctx} {v : Term} (hv : Value v) (ht : HasType Γ v (.prim .bool)) :
    ∃ b, v = .lit (.bool b) := by
  obtain ⟨c, rfl, hc⟩ := canon_prim hv ht
  cases c <;> first | exact ⟨_, rfl⟩ | cases hc

theorem canon_long {Γ : Ctx} {v : Term} (hv : Value v) (ht : HasType Γ v (.prim .long)) :
    ∃ n, v = .lit (.long n) := by
  obtain ⟨c, rfl, hc⟩ := canon_prim hv ht
  cases c <;> first | exact ⟨_, rfl⟩ | cases hc

/-! ## Operators compute on constants of their argument types -/

theorem Op1.eval_total {o : Op1} {p r : Prim} {c : Const} (hs : o.sig = some (p, r))
    (hc : c.prim = p) : ∃ c', o.eval c = some c' ∧ c'.prim = r := by
  subst hc
  cases o with
  | neg q => cases q <;> cases c <;> simp_all [Op1.sig, Op1.eval, Const.prim]
  | not => cases c <;> simp_all [Op1.sig, Op1.eval, Const.prim]
  | conv k =>
    cases k <;> cases c <;> simp_all [Op1.sig, Op1.eval, Conv.sig, Conv.eval, Const.prim]

theorem Op2.eval_total {o : Op2} {p r : Prim} {c1 c2 : Const} (hs : o.sig = some (p, r))
    (h1 : c1.prim = p) (h2 : c2.prim = p) :
    ∃ c', o.eval c1 c2 = some c' ∧ c'.prim = r := by
  subst h1
  -- the two constants are of the same type, which leaves one case for each type
  cases c1 <;> cases c2 <;> simp [Const.prim] at h2 <;> cases o with
  | arith k q =>
    cases k <;> cases q <;>
      simp_all [Op2.sig, Op2.eval, Arith.int, Prim.isArith, Const.prim]
  | cmp k q =>
    cases q <;> simp_all [Op2.sig, Op2.eval, Prim.isArith, Const.prim]

theorem canon_fn {Γ : Ctx} {v : Term} {A B : Ty} (hv : Value v)
    (ht : HasType Γ v (.fn A B)) : (∃ b, v = .lam b) ∨ (∃ b, v = .fixfn b) := by
  cases hv with
  | lam => exact .inl ⟨_, rfl⟩
  | fixfn => exact .inr ⟨_, rfl⟩
  | _ => cases ht

theorem canon_mu {Γ : Ctx} {v : Term} {T : Ty} (hv : Value v)
    (ht : HasType Γ v (.mu T)) : ∃ e, v = .roll e ∧ Value e := by
  cases hv with
  | roll h => exact ⟨_, rfl, h⟩
  | _ => cases ht

theorem canon_ex {Γ : Ctx} {v : Term} {T : Ty} (hv : Value v)
    (ht : HasType Γ v (.ex T)) : ∃ e, v = .pack e ∧ Value e := by
  cases hv with
  | pack h => exact ⟨_, rfl, h⟩
  | _ => cases ht

/-- A record value that has member `l` can be projected at `l`. -/
theorem proj_step {Γ : Ctx} {v : Term} {R A : Ty} {l : String} (hv : Value v)
    (ht : HasType Γ v (.record R)) (hf : R.field? l = some A) :
    ∃ e', Step (.proj v l) e' := by
  cases hv with
  | recNil =>
    cases ht with
    | recNil => exact (Ty.rowNil_field? hf).elim
  | @recCons l' e r hv1 hv2 =>
    by_cases hl : l = l'
    · subst hl
      exact ⟨_, .projHere hv1 hv2⟩
    · exact ⟨_, .projThere hl hv1 hv2⟩
  | _ => cases ht

/-- A variant value can be matched against any constructor. -/
theorem vcase_step {Γ : Ctx} {v : Term} {R : Ty} {l : String} {b r : Term}
    (hv : Value v) (ht : HasType Γ v (.variant R)) :
    ∃ e', Step (.vcase v l b r) e' := by
  cases hv with
  | @inj l' e hv1 =>
    by_cases hl : l' = l
    · subst hl
      exact ⟨_, .caseHere hv1⟩
    · exact ⟨_, .caseThere hl hv1⟩
  | _ => cases ht

/-- No value has the variant type with no constructors. -/
theorem no_empty_variant {Γ : Ctx} {v : Term} (hv : Value v)
    (ht : HasType Γ v (.variant .rowNil)) : False := by
  cases hv with
  | inj _ =>
    obtain ⟨_, _, hf⟩ := inj_inv ht
    exact Ty.rowNil_field? hf
  | _ => cases ht

/-- Reading an array value at an integer value either works or is out of bounds. -/
theorem aidx_step {Γ : Ctx} {a i : Term} {A : Ty} (hva : Value a) (hvi : Value i)
    (hta : HasType Γ a (.arr A)) (hti : HasType Γ i (.prim .long)) :
    (∃ e', Step (.aidx a i) e') ∨ OutOfBounds (.aidx a i) := by
  obtain ⟨n, rfl⟩ := canon_long hvi hti
  cases hva with
  | arrNil => exact .inr .nil
  | arrCons hv1 hv2 =>
    by_cases h0 : n.toInt = 0
    · exact .inl ⟨_, .idxHere h0 hv1 hv2⟩
    · by_cases hneg : n.toInt < 0
      · exact .inr (.neg hneg hv1 hv2)
      · exact .inl ⟨_, .idxThere (by omega) hv1 hv2⟩
  | _ => cases hta

/-! ## Progress -/

theorem progress_aux {Γ : Ctx} {e : Term} {T : Ty} (ht : HasType Γ e T) :
    Γ = [] → Value e ∨ (∃ e', Step e e') ∨ OutOfBounds e := by
  induction ht with
  | var hx => intro hΓ; subst hΓ; exact (lookup_nil hx).elim
  | lit => intro _; exact .inl .lit
  | op1 hsig ha ih =>
    intro hΓ
    rcases ih hΓ with hv | ⟨_, hs⟩ | hb
    · obtain ⟨c, rfl, hc⟩ := canon_prim hv ha
      obtain ⟨_, he, _⟩ := Op1.eval_total hsig hc
      exact .inr (.inl ⟨_, .op1Eval he⟩)
    · exact .inr (.inl ⟨_, .op1 hs⟩)
    · exact .inr (.inr (.op1 hb))
  | op2 hsig ha hb iha ihb =>
    intro hΓ
    rcases iha hΓ with hva | ⟨_, hs⟩ | ho
    · rcases ihb hΓ with hvb | ⟨_, hs⟩ | ho
      · obtain ⟨c1, rfl, hc1⟩ := canon_prim hva ha
        obtain ⟨c2, rfl, hc2⟩ := canon_prim hvb hb
        obtain ⟨_, he, _⟩ := Op2.eval_total hsig hc1 hc2
        exact .inr (.inl ⟨_, .op2Eval he⟩)
      · exact .inr (.inl ⟨_, .op2R hva hs⟩)
      · exact .inr (.inr (.op2R hva ho))
    · exact .inr (.inl ⟨_, .op2L hs⟩)
    · exact .inr (.inr (.op2L ho))
  | ite hc _ _ ihc _ _ =>
    intro hΓ
    rcases ihc hΓ with hv | ⟨_, hs⟩ | hb
    · obtain ⟨b, rfl⟩ := canon_bool hv hc
      cases b
      · exact .inr (.inl ⟨_, .iteFalse⟩)
      · exact .inr (.inl ⟨_, .iteTrue⟩)
    · exact .inr (.inl ⟨_, .ite hs⟩)
    · exact .inr (.inr (.ite hb))
  | lam _ _ => intro _; exact .inl .lam
  | fixfn _ _ => intro _; exact .inl .fixfn
  | app hf _ ihf iha =>
    intro hΓ
    rcases ihf hΓ with hvf | ⟨_, hs⟩ | hb
    · rcases iha hΓ with hva | ⟨_, hs⟩ | hb
      · rcases canon_fn hvf hf with ⟨_, rfl⟩ | ⟨_, rfl⟩
        · exact .inr (.inl ⟨_, .beta hva⟩)
        · exact .inr (.inl ⟨_, .betaFix hva⟩)
      · exact .inr (.inl ⟨_, .appR hvf hs⟩)
      · exact .inr (.inr (.appR hvf hb))
    · exact .inr (.inl ⟨_, .appL hs⟩)
    · exact .inr (.inr (.appL hb))
  | let_ _ _ ihe _ =>
    intro hΓ
    rcases ihe hΓ with hv | ⟨_, hs⟩ | hb
    · exact .inr (.inl ⟨_, .letV hv⟩)
    · exact .inr (.inl ⟨_, .let_ hs⟩)
    · exact .inr (.inr (.let_ hb))
  | recNil => intro _; exact .inl .recNil
  | recCons _ _ ihe ihr =>
    intro hΓ
    rcases ihe hΓ with hv | ⟨_, hs⟩ | hb
    · rcases ihr hΓ with hvr | ⟨_, hs⟩ | hb
      · exact .inl (.recCons hv hvr)
      · exact .inr (.inl ⟨_, .recConsR hv hs⟩)
      · exact .inr (.inr (.recConsR hv hb))
    · exact .inr (.inl ⟨_, .recConsL hs⟩)
    · exact .inr (.inr (.recConsL hb))
  | proj he hf ihe =>
    intro hΓ
    rcases ihe hΓ with hv | ⟨_, hs⟩ | hb
    · exact .inr (.inl (proj_step hv he hf))
    · exact .inr (.inl ⟨_, .proj hs⟩)
    · exact .inr (.inr (.proj hb))
  | inj _ _ ih =>
    intro hΓ
    rcases ih hΓ with hv | ⟨_, hs⟩ | hb
    · exact .inl (.inj hv)
    · exact .inr (.inl ⟨_, .inj hs⟩)
    · exact .inr (.inr (.inj hb))
  | vcase he _ _ ihe _ _ =>
    intro hΓ
    rcases ihe hΓ with hv | ⟨_, hs⟩ | hb
    · exact .inr (.inl (vcase_step hv he))
    · exact .inr (.inl ⟨_, .vcase hs⟩)
    · exact .inr (.inr (.vcase hb))
  | absurd he ih =>
    intro hΓ
    rcases ih hΓ with hv | ⟨_, hs⟩ | hb
    · exact (no_empty_variant hv he).elim
    · exact .inr (.inl ⟨_, .absurd hs⟩)
    · exact .inr (.inr (.absurd hb))
  | arrNil => intro _; exact .inl .arrNil
  | arrCons _ _ ihe iha =>
    intro hΓ
    rcases ihe hΓ with hv | ⟨_, hs⟩ | hb
    · rcases iha hΓ with hva | ⟨_, hs⟩ | hb
      · exact .inl (.arrCons hv hva)
      · exact .inr (.inl ⟨_, .arrConsR hv hs⟩)
      · exact .inr (.inr (.arrConsR hv hb))
    · exact .inr (.inl ⟨_, .arrConsL hs⟩)
    · exact .inr (.inr (.arrConsL hb))
  | aidx ha hi iha ihi =>
    intro hΓ
    rcases iha hΓ with hva | ⟨_, hs⟩ | hb
    · rcases ihi hΓ with hvi | ⟨_, hs⟩ | hb
      · rcases aidx_step hva hvi ha hi with hs | hb
        · exact .inr (.inl hs)
        · exact .inr (.inr hb)
      · exact .inr (.inl ⟨_, .aidxR hva hs⟩)
      · exact .inr (.inr (.aidxR hva hb))
    · exact .inr (.inl ⟨_, .aidxL hs⟩)
    · exact .inr (.inr (.aidxL hb))
  | roll _ ih =>
    intro hΓ
    rcases ih hΓ with hv | ⟨_, hs⟩ | hb
    · exact .inl (.roll hv)
    · exact .inr (.inl ⟨_, .roll hs⟩)
    · exact .inr (.inr (.roll hb))
  | alen ha ih =>
    intro hΓ
    rcases ih hΓ with hv | ⟨_, hs⟩ | hb
    · cases hv with
      | arrNil => exact .inr (.inl ⟨_, .lenNil⟩)
      | arrCons hv1 hv2 => exact .inr (.inl ⟨_, .lenCons hv1 hv2⟩)
      | _ => cases ha
    · exact .inr (.inl ⟨_, .alen hs⟩)
    · exact .inr (.inr (.alen hb))
  | unroll he ih =>
    intro hΓ
    rcases ih hΓ with hv | ⟨_, hs⟩ | hb
    · obtain ⟨_, rfl, hv'⟩ := canon_mu hv he
      exact .inr (.inl ⟨_, .unrollRoll hv'⟩)
    · exact .inr (.inl ⟨_, .unroll hs⟩)
    · exact .inr (.inr (.unroll hb))
  | pack _ ih =>
    intro hΓ
    rcases ih hΓ with hv | ⟨_, hs⟩ | hb
    · exact .inl (.pack hv)
    · exact .inr (.inl ⟨_, .pack hs⟩)
    · exact .inr (.inr (.pack hb))
  | unpack he _ ihe _ =>
    intro hΓ
    rcases ihe hΓ with hv | ⟨_, hs⟩ | hb
    · obtain ⟨_, rfl, hv'⟩ := canon_ex hv he
      exact .inr (.inl ⟨_, .unpackPack hv'⟩)
    · exact .inr (.inl ⟨_, .unpack hs⟩)
    · exact .inr (.inr (.unpack hb))

/--
**Progress.** A closed, well-typed term is a value, or takes a step, or is
about to read an array out of bounds.
-/
theorem progress {e : Term} {T : Ty} (ht : HasType [] e T) :
    Value e ∨ (∃ e', Step e e') ∨ OutOfBounds e :=
  progress_aux ht rfl

/-! ## Preservation -/

/-- **Preservation.** A step leaves a term's type unchanged. -/
theorem preservation {e e' : Term} (hs : Step e e') :
    ∀ {Γ : Ctx} {T : Ty}, HasType Γ e T → HasType Γ e' T := by
  induction hs with
  | op1Eval he =>
    intro Γ T ht
    cases ht with
    | op1 hsig ha =>
      have h := lit_inv ha
      injection h with h
      obtain ⟨c'', he', hr⟩ := Op1.eval_total hsig h.symm
      rw [he] at he'
      cases he'
      rw [← hr]
      exact .lit
  | op2Eval he =>
    intro Γ T ht
    cases ht with
    | op2 hsig ha hb =>
      have h1 := lit_inv ha
      have h2 := lit_inv hb
      injection h1 with h1
      injection h2 with h2
      obtain ⟨c'', he', hr⟩ := Op2.eval_total hsig h1.symm h2.symm
      rw [he] at he'
      cases he'
      rw [← hr]
      exact .lit
  | op1 _ ih =>
    intro Γ T ht
    cases ht with
    | op1 hsig ha => exact .op1 hsig (ih ha)
  | op2L _ ih =>
    intro Γ T ht
    cases ht with
    | op2 hsig ha hb => exact .op2 hsig (ih ha) hb
  | op2R _ _ ih =>
    intro Γ T ht
    cases ht with
    | op2 hsig ha hb => exact .op2 hsig ha (ih hb)
  | iteTrue =>
    intro Γ T ht
    cases ht with
    | ite _ h _ => exact h
  | iteFalse =>
    intro Γ T ht
    cases ht with
    | ite _ _ h => exact h
  | beta _ =>
    intro Γ T ht
    cases ht with
    | app hf ha => exact (lam_inv hf).subst0 ha
  | betaFix _ =>
    intro Γ T ht
    cases ht with
    | app hf ha => exact (fixfn_inv hf).subst2 ha hf
  | letV _ =>
    intro Γ T ht
    cases ht with
    | let_ he hb => exact hb.subst0 he
  | projHere _ _ =>
    intro Γ T ht
    cases ht with
    | proj he hf =>
      obtain ⟨A, R', rfl, hv, _⟩ := recCons_inv he
      rw [Ty.field?_cons_eq] at hf
      cases hf
      exact hv
  | projThere hl _ _ =>
    intro Γ T ht
    cases ht with
    | proj he hf =>
      obtain ⟨A, R', rfl, _, hr⟩ := recCons_inv he
      rw [Ty.field?_cons_ne _ _ hl] at hf
      exact .proj hr hf
  | caseHere _ =>
    intro Γ T ht
    cases ht with
    | vcase he hb _ =>
      obtain ⟨A', hv, hf⟩ := inj_inv he
      rw [Ty.field?_cons_eq] at hf
      cases hf
      exact hb.subst0 hv
  | caseThere hl _ =>
    intro Γ T ht
    cases ht with
    | vcase he _ hr =>
      obtain ⟨A', hv, hf⟩ := inj_inv he
      rw [Ty.field?_cons_ne _ _ hl] at hf
      exact hr.subst0 (.inj hv hf)
  | idxHere _ _ =>
    intro Γ T ht
    cases ht with
    | aidx h _ => exact (arrCons_inv h).1
  | idxThere _ _ _ =>
    intro Γ T ht
    cases ht with
    | aidx h _ => exact .aidx (arrCons_inv h).2 .lit
  | lenNil =>
    intro Γ T ht
    cases ht with
    | alen _ => exact .lit
  | lenCons _ _ =>
    intro Γ T ht
    cases ht with
    | alen h => exact .op2 rfl .lit (.alen (arrCons_inv h).2)
  | unrollRoll _ =>
    intro Γ T ht
    cases ht with
    | unroll h => exact roll_inv h
  | unpackPack _ =>
    intro Γ T ht
    cases ht with
    | unpack he hb =>
      obtain ⟨W, hv⟩ := pack_inv he
      exact (HasType.unpack_inst W hb).subst0 hv
  | ite _ ih =>
    intro Γ T ht
    cases ht with
    | ite hc h1 h2 => exact .ite (ih hc) h1 h2
  | appL _ ih =>
    intro Γ T ht
    cases ht with
    | app hf ha => exact .app (ih hf) ha
  | appR _ _ ih =>
    intro Γ T ht
    cases ht with
    | app hf ha => exact .app hf (ih ha)
  | let_ _ ih =>
    intro Γ T ht
    cases ht with
    | let_ he hb => exact .let_ (ih he) hb
  | recConsL _ ih =>
    intro Γ T ht
    cases ht with
    | recCons he hr => exact .recCons (ih he) hr
  | recConsR _ _ ih =>
    intro Γ T ht
    cases ht with
    | recCons he hr => exact .recCons he (ih hr)
  | proj _ ih =>
    intro Γ T ht
    cases ht with
    | proj he hf => exact .proj (ih he) hf
  | inj _ ih =>
    intro Γ T ht
    cases ht with
    | inj he hf => exact .inj (ih he) hf
  | vcase _ ih =>
    intro Γ T ht
    cases ht with
    | vcase he hb hr => exact .vcase (ih he) hb hr
  | absurd _ ih =>
    intro Γ T ht
    cases ht with
    | absurd he => exact .absurd (ih he)
  | arrConsL _ ih =>
    intro Γ T ht
    cases ht with
    | arrCons he ha => exact .arrCons (ih he) ha
  | arrConsR _ _ ih =>
    intro Γ T ht
    cases ht with
    | arrCons he ha => exact .arrCons he (ih ha)
  | aidxL _ ih =>
    intro Γ T ht
    cases ht with
    | aidx ha hi => exact .aidx (ih ha) hi
  | aidxR _ _ ih =>
    intro Γ T ht
    cases ht with
    | aidx ha hi => exact .aidx ha (ih hi)
  | roll _ ih =>
    intro Γ T ht
    cases ht with
    | roll he => exact .roll (ih he)
  | alen _ ih =>
    intro Γ T ht
    cases ht with
    | alen ha => exact .alen (ih ha)
  | unroll _ ih =>
    intro Γ T ht
    cases ht with
    | unroll he => exact .unroll (ih he)
  | pack _ ih =>
    intro Γ T ht
    cases ht with
    | pack he => exact .pack (ih he)
  | unpack _ ih =>
    intro Γ T ht
    cases ht with
    | unpack he hb => exact .unpack (ih he) hb

/-! ## Type safety -/

/--
**Type safety.** However long a closed, well-typed term runs, what it has
become is a value, or takes another step, or is about to read an array out
of bounds. It never reaches a state the rules give no meaning to, such as
calling a number or projecting a member a record does not have.
-/
theorem type_safety {e e' : Term} {T : Ty} (hs : Steps e e') :
    HasType [] e T → Value e' ∨ (∃ e'', Step e' e'') ∨ OutOfBounds e' := by
  induction hs with
  | refl => intro ht; exact progress ht
  | step h _ ih => intro ht; exact ih (preservation h ht)

end HobbesCore
