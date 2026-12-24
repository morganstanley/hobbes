/-
Type soundness for the core calculus.

* `progress`: a closed, well-typed term is a value, or takes a step, or is
  about to do one of the things `Fault` lists, which Hobbes does not check
  for.
* `preservation`: a step leaves a term's type unchanged, and leaves a store
  whose arrays hold what their types say.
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

theorem lookup_eq_nth? : ∀ (Γ : Ctx) (x : Nat), lookup Γ x = nth? Γ x
  | [], _ => rfl
  | _ :: _, 0 => rfl
  | _ :: Γ, x + 1 => lookup_eq_nth? Γ x

theorem lookup_append_left {S : Ctx} {l : Nat} {A : Ty} (X : Ctx)
    (h : lookup S l = some A) : lookup (S ++ X) l = some A := by
  rw [lookup_eq_nth?] at h ⊢
  exact nth?_append_left _ _ _ _ h

theorem lookup_append_length (S : Ctx) (A : Ty) : lookup (S ++ [A]) S.length = some A := by
  rw [lookup_eq_nth?]
  exact nth?_append_length _ _

theorem lookup_lt {S : Ctx} {l : Nat} {A : Ty} (h : lookup S l = some A) : l < S.length := by
  rw [lookup_eq_nth?] at h
  exact nth?_lt _ _ _ h

theorem shiftCtx_append : ∀ (S X : Ctx), shiftCtx (S ++ X) = shiftCtx S ++ shiftCtx X
  | [], _ => rfl
  | A :: S, X => congrArg (List.cons A.shift) (shiftCtx_append S X)

/-! ## Typing survives a substitution of type variables -/

theorem tsubst_unpack_aux {S Γ : Ctx} {T B : Ty} {b : Term} {σ : Nat → Ty}
    (h : HasType (substCtx (upTy σ) (shiftCtx S)) (substCtx (upTy σ) (T :: shiftCtx Γ)) b
      (B.shift.subst (upTy σ))) :
    HasType (shiftCtx (substCtx σ S)) (T.subst (upTy σ) :: shiftCtx (substCtx σ Γ)) b
      (B.subst σ).shift := by
  have h' : HasType (substCtx (upTy σ) (shiftCtx S))
      (T.subst (upTy σ) :: substCtx (upTy σ) (shiftCtx Γ)) b (B.shift.subst (upTy σ)) := h
  rw [shiftCtx_substCtx_up σ S, shiftCtx_substCtx_up σ Γ, Ty.shift_subst_up] at h'
  exact h'

theorem HasType.tsubst {S Γ : Ctx} {e : Term} {T : Ty} (h : HasType S Γ e T) :
    ∀ (σ : Nat → Ty), HasType (substCtx σ S) (substCtx σ Γ) e (T.subst σ) := by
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
  | anew _ ih => intro σ; exact .anew (ih σ)
  | aset _ _ _ iha ihi ihv => intro σ; exact .aset (iha σ) (ihi σ) (ihv σ)
  | loc hl => intro σ; exact .loc (lookup_substCtx σ _ _ _ hl)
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
theorem HasType.tshift {S Γ : Ctx} {e : Term} {T : Ty} (h : HasType S Γ e T) :
    HasType (shiftCtx S) (shiftCtx Γ) e T.shift := by
  rw [shiftCtx_eq_substCtx S, shiftCtx_eq_substCtx Γ, Ty.shift_eq_subst]
  exact h.tsubst _

/-- Opening an `unpack` body at the witness type `W`. -/
theorem HasType.unpack_inst {S Γ : Ctx} {T B : Ty} {b : Term} (W : Ty)
    (hb : HasType (shiftCtx S) (T :: shiftCtx Γ) b B.shift) :
    HasType S (T.subst0 W :: Γ) b B := by
  have h : HasType (substCtx (instTy W) (shiftCtx S))
      (T.subst (instTy W) :: substCtx (instTy W) (shiftCtx Γ)) b
      (B.shift.subst (instTy W)) := hb.tsubst (instTy W)
  rw [shiftCtx_substCtx_inst W S, shiftCtx_substCtx_inst W Γ, Ty.shift_subst_inst] at h
  exact h

/-! ## Typing survives the store growing -/

theorem HasType.weakenStore {S Γ : Ctx} {e : Term} {T : Ty} (h : HasType S Γ e T) :
    ∀ (X : Ctx), HasType (S ++ X) Γ e T := by
  induction h with
  | var hx => intro X; exact .var hx
  | lit => intro X; exact .lit
  | op1 hs _ ih => intro X; exact .op1 hs (ih X)
  | op2 hs _ _ iha ihb => intro X; exact .op2 hs (iha X) (ihb X)
  | ite _ _ _ ihc iht ihe => intro X; exact .ite (ihc X) (iht X) (ihe X)
  | lam _ ih => intro X; exact .lam (ih X)
  | fixfn _ ih => intro X; exact .fixfn (ih X)
  | app _ _ ihf iha => intro X; exact .app (ihf X) (iha X)
  | let_ _ _ ihe ihb => intro X; exact .let_ (ihe X) (ihb X)
  | recNil => intro X; exact .recNil
  | recCons _ _ ihe ihr => intro X; exact .recCons (ihe X) (ihr X)
  | proj _ hf ih => intro X; exact .proj (ih X) hf
  | inj _ hf ih => intro X; exact .inj (ih X) hf
  | vcase _ _ _ ihe ihb ihr => intro X; exact .vcase (ihe X) (ihb X) (ihr X)
  | absurd _ ih => intro X; exact .absurd (ih X)
  | arrNil => intro X; exact .arrNil
  | arrCons _ _ ihe iha => intro X; exact .arrCons (ihe X) (iha X)
  | aidx _ _ iha ihi => intro X; exact .aidx (iha X) (ihi X)
  | alen _ ih => intro X; exact .alen (ih X)
  | anew _ ih => intro X; exact .anew (ih X)
  | aset _ _ _ iha ihi ihv => intro X; exact .aset (iha X) (ihi X) (ihv X)
  | loc hl => intro X; exact .loc (lookup_append_left X hl)
  | roll _ ih => intro X; exact .roll (ih X)
  | unroll _ ih => intro X; exact .unroll (ih X)
  | pack _ ih => intro X; exact .pack (ih X)
  | unpack _ _ ihe ihb =>
    intro X
    have hb := ihb (shiftCtx X)
    rw [← shiftCtx_append] at hb
    exact .unpack (ihe X) hb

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

theorem HasType.rename {S Γ : Ctx} {e : Term} {T : Ty} (h : HasType S Γ e T) :
    ∀ {Δ : Ctx} (ξ : Nat → Nat),
      (∀ x A, lookup Γ x = some A → lookup Δ (ξ x) = some A) →
      HasType S Δ (e.rename ξ) T := by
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
  | anew _ ih => intro Δ ξ hξ; exact .anew (ih ξ hξ)
  | aset _ _ _ iha ihi ihv => intro Δ ξ hξ; exact .aset (iha ξ hξ) (ihi ξ hξ) (ihv ξ hξ)
  | loc hl => intro Δ ξ hξ; exact .loc hl
  | roll _ ih => intro Δ ξ hξ; exact .roll (ih ξ hξ)
  | unroll _ ih => intro Δ ξ hξ; exact .unroll (ih ξ hξ)
  | pack _ ih => intro Δ ξ hξ; exact .pack (ih ξ hξ)
  | unpack _ _ ihe ihb =>
    intro Δ ξ hξ
    exact .unpack (ihe ξ hξ) (ihb (upRen ξ) (ren_cons _ (ren_shift hξ)))

/-! ## Typing survives a substitution of term variables -/

theorem sub_cons {S Γ Δ : Ctx} {σ : Nat → Term} (B : Ty)
    (hσ : ∀ x A, lookup Γ x = some A → HasType S Δ (σ x) A) :
    ∀ x A, lookup (B :: Γ) x = some A → HasType S (B :: Δ) (upTm σ x) A := by
  intro x A h
  cases x with
  | zero =>
    have hBA : B = A := Option.some.inj h
    subst hBA
    exact .var rfl
  | succ n => exact (hσ n A h).rename Nat.succ (fun _ _ hx => hx)

theorem sub_shift {S Γ Δ : Ctx} {σ : Nat → Term}
    (hσ : ∀ x A, lookup Γ x = some A → HasType S Δ (σ x) A) :
    ∀ x A, lookup (shiftCtx Γ) x = some A → HasType (shiftCtx S) (shiftCtx Δ) (σ x) A := by
  intro x A h
  obtain ⟨A', h', rfl⟩ := lookup_shiftCtx_inv Γ x A h
  exact (hσ x A' h').tshift

theorem HasType.subst {S Γ : Ctx} {e : Term} {T : Ty} (h : HasType S Γ e T) :
    ∀ {Δ : Ctx} (σ : Nat → Term),
      (∀ x A, lookup Γ x = some A → HasType S Δ (σ x) A) →
      HasType S Δ (e.subst σ) T := by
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
  | anew _ ih => intro Δ σ hσ; exact .anew (ih σ hσ)
  | aset _ _ _ iha ihi ihv => intro Δ σ hσ; exact .aset (iha σ hσ) (ihi σ hσ) (ihv σ hσ)
  | loc hl => intro Δ σ hσ; exact .loc hl
  | roll _ ih => intro Δ σ hσ; exact .roll (ih σ hσ)
  | unroll _ ih => intro Δ σ hσ; exact .unroll (ih σ hσ)
  | pack _ ih => intro Δ σ hσ; exact .pack (ih σ hσ)
  | unpack _ _ ihe ihb =>
    intro Δ σ hσ
    exact .unpack (ihe σ hσ) (ihb (upTm σ) (sub_cons _ (sub_shift hσ)))

/-- Replacing the variable a binder introduced with a term of its type. -/
theorem HasType.subst0 {S Γ : Ctx} {b v : Term} {A B : Ty}
    (hb : HasType S (A :: Γ) b B) (hv : HasType S Γ v A) : HasType S Γ (b.subst0 v) B := by
  refine hb.subst (instTm v) ?_
  intro x C h
  cases x with
  | zero =>
    have hAC : A = C := Option.some.inj h
    subst hAC
    exact hv
  | succ n => exact .var h

/-- The same for the two variables a recursive function binds. -/
theorem HasType.subst2 {S Γ : Ctx} {b v f : Term} {A F B : Ty}
    (hb : HasType S (A :: F :: Γ) b B) (hv : HasType S Γ v A) (hf : HasType S Γ f F) :
    HasType S Γ (b.subst (instTm2 v f)) B := by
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

theorem lam_inv {S Γ : Ctx} {b : Term} {A B : Ty} (h : HasType S Γ (.lam b) (.fn A B)) :
    HasType S (A :: Γ) b B := by
  cases h with
  | lam hb => exact hb

theorem fixfn_inv {S Γ : Ctx} {b : Term} {A B : Ty} (h : HasType S Γ (.fixfn b) (.fn A B)) :
    HasType S (A :: .fn A B :: Γ) b B := by
  cases h with
  | fixfn hb => exact hb

theorem recCons_inv {S Γ : Ctx} {l : String} {e r : Term} {R : Ty}
    (h : HasType S Γ (.recCons l e r) (.record R)) :
    ∃ A R', R = .rowCons l A R' ∧ HasType S Γ e A ∧ HasType S Γ r (.record R') := by
  cases h with
  | recCons he hr => exact ⟨_, _, rfl, he, hr⟩

theorem inj_inv {S Γ : Ctx} {l : String} {e : Term} {R : Ty}
    (h : HasType S Γ (.inj l e) (.variant R)) :
    ∃ A, HasType S Γ e A ∧ R.field? l = some A := by
  cases h with
  | inj he hf => exact ⟨_, he, hf⟩

theorem arrCons_inv {S Γ : Ctx} {e a : Term} {A : Ty}
    (h : HasType S Γ (.arrCons e a) (.arr A)) : HasType S Γ e A ∧ HasType S Γ a (.arr A) := by
  cases h with
  | arrCons he ha => exact ⟨he, ha⟩

theorem loc_inv {S Γ : Ctx} {l : Nat} {A : Ty} (h : HasType S Γ (.loc l) (.arr A)) :
    lookup S l = some A := by
  cases h with
  | loc hl => exact hl

theorem roll_inv {S Γ : Ctx} {e : Term} {T : Ty} (h : HasType S Γ (.roll e) (.mu T)) :
    HasType S Γ e (T.subst0 (.mu T)) := by
  cases h with
  | roll he => exact he

theorem pack_inv {S Γ : Ctx} {e : Term} {T : Ty} (h : HasType S Γ (.pack e) (.ex T)) :
    ∃ W, HasType S Γ e (T.subst0 W) := by
  cases h with
  | pack he => exact ⟨_, he⟩

/-! ## The shape of a value follows from its type -/

theorem lit_inv {S Γ : Ctx} {c : Const} {T : Ty} (h : HasType S Γ (.lit c) T) :
    T = .prim c.prim := by
  cases h with
  | lit => rfl

/-- A value of primitive type is a constant of that type. -/
theorem canon_prim {S Γ : Ctx} {v : Term} {p : Prim} (hv : Value v)
    (ht : HasType S Γ v (.prim p)) : ∃ c, v = .lit c ∧ c.prim = p := by
  cases hv with
  | lit =>
    have h := lit_inv ht
    injection h with h
    exact ⟨_, rfl, h.symm⟩
  | _ => cases ht

theorem canon_bool {S Γ : Ctx} {v : Term} (hv : Value v) (ht : HasType S Γ v (.prim .bool)) :
    ∃ b, v = .lit (.bool b) := by
  obtain ⟨c, rfl, hc⟩ := canon_prim hv ht
  cases c <;> first | exact ⟨_, rfl⟩ | cases hc

theorem canon_long {S Γ : Ctx} {v : Term} (hv : Value v) (ht : HasType S Γ v (.prim .long)) :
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

/--
An operator of two arguments gives a constant of its result type whenever it
gives one at all. It gives none where it is undefined (`Fault.op2Undefined`).
-/
theorem Op2.eval_typed {o : Op2} {p r : Prim} {c1 c2 c' : Const} (hs : o.sig = some (p, r))
    (h1 : c1.prim = p) (h2 : c2.prim = p) (he : o.eval c1 c2 = some c') : c'.prim = r := by
  subst h1
  -- the two constants are of the same type, which leaves one case for each type
  cases c1 <;> cases c2 <;> simp [Const.prim] at h2 <;> cases o with
  | arith k q =>
    cases k <;> cases q <;>
      simp_all [Op2.sig, Op2.eval, Arith.int, Arith.sint, Arith.i128, Prim.isArith, Const.prim] <;>
      (try (obtain ⟨_, _, rfl⟩ := he; rfl)) <;> (try (subst he; rfl)) <;> (try (cases he; rfl))
  | cmp k q =>
    cases q <;> simp_all [Op2.sig, Op2.eval, Prim.isArith, Const.prim] <;>
      (try (subst he; rfl)) <;> (try (cases he; rfl))
  | bit k q =>
    cases k <;> cases q <;>
      simp_all [Op2.sig, Op2.eval, Bit.app, Const.prim] <;>
      (try (obtain ⟨_, _, rfl⟩ := he; rfl)) <;> (try (subst he; rfl)) <;> (try (cases he; rfl))

theorem canon_fn {S Γ : Ctx} {v : Term} {A B : Ty} (hv : Value v)
    (ht : HasType S Γ v (.fn A B)) : (∃ b, v = .lam b) ∨ (∃ b, v = .fixfn b) := by
  cases hv with
  | lam => exact .inl ⟨_, rfl⟩
  | fixfn => exact .inr ⟨_, rfl⟩
  | _ => cases ht

theorem canon_mu {S Γ : Ctx} {v : Term} {T : Ty} (hv : Value v)
    (ht : HasType S Γ v (.mu T)) : ∃ e, v = .roll e ∧ Value e := by
  cases hv with
  | roll h => exact ⟨_, rfl, h⟩
  | _ => cases ht

theorem canon_ex {S Γ : Ctx} {v : Term} {T : Ty} (hv : Value v)
    (ht : HasType S Γ v (.ex T)) : ∃ e, v = .pack e ∧ Value e := by
  cases hv with
  | pack h => exact ⟨_, rfl, h⟩
  | _ => cases ht

/-- A value of array type is the address of an array of that type. -/
theorem canon_arr {S Γ : Ctx} {v : Term} {A : Ty} (hv : Value v)
    (ht : HasType S Γ v (.arr A)) : ∃ l, v = .loc l ∧ lookup S l = some A := by
  cases hv with
  | loc => exact ⟨_, rfl, loc_inv ht⟩
  | _ => cases ht

/-- A record value that has member `l` can be projected at `l`. -/
theorem proj_step {μ : Store} {S Γ : Ctx} {v : Term} {R A : Ty} {l : String} (hv : Value v)
    (ht : HasType S Γ v (.record R)) (hf : R.field? l = some A) :
    ∃ μ' e', Step μ (.proj v l) μ' e' := by
  cases hv with
  | recNil =>
    cases ht with
    | recNil => exact (Ty.rowNil_field? hf).elim
  | @recCons l' e r hv1 hv2 =>
    by_cases hl : l = l'
    · subst hl
      exact ⟨_, _, .projHere hv1 hv2⟩
    · exact ⟨_, _, .projThere hl hv1 hv2⟩
  | _ => cases ht

/-- A variant value can be matched against any constructor. -/
theorem vcase_step {μ : Store} {S Γ : Ctx} {v : Term} {R : Ty} {l : String} {b r : Term}
    (hv : Value v) (ht : HasType S Γ v (.variant R)) :
    ∃ μ' e', Step μ (.vcase v l b r) μ' e' := by
  cases hv with
  | @inj l' e hv1 =>
    by_cases hl : l' = l
    · subst hl
      exact ⟨_, _, .caseHere hv1⟩
    · exact ⟨_, _, .caseThere hl hv1⟩
  | _ => cases ht

/-- No value has the variant type with no constructors. -/
theorem no_empty_variant {S Γ : Ctx} {v : Term} (hv : Value v)
    (ht : HasType S Γ v (.variant .rowNil)) : False := by
  cases hv with
  | inj _ =>
    obtain ⟨_, _, hf⟩ := inj_inv ht
    exact Ty.rowNil_field? hf
  | _ => cases ht

/-! ## A store that holds what its typing says -/

/--
`StoreOk S μ`: the store `μ` has an array for every address `S` gives a type
to, and every cell that has been written holds a value of its array's element
type.
-/
def StoreOk (S : Ctx) (μ : Store) : Prop :=
  μ.length = S.length ∧
  ∀ (l : Nat) (cs : Cells) (A : Ty) (k : Nat) (v : Term),
    nth? μ l = some cs → lookup S l = some A → nth? cs k = some (some v) →
    Value v ∧ HasType S [] v A

theorem storeOk_empty : StoreOk [] [] :=
  ⟨rfl, fun _ _ _ _ _ h _ _ => (nth?_nil h).elim⟩

/-- An address that has a type has an array. -/
theorem StoreOk.cells {S : Ctx} {μ : Store} {l : Nat} {A : Ty} (hok : StoreOk S μ)
    (hl : lookup S l = some A) : ∃ cs, nth? μ l = some cs :=
  nth?_of_lt μ l (by rw [hok.1]; exact lookup_lt hl)

/-- Adding an array whose written cells are of its element type. -/
theorem StoreOk.alloc {S : Ctx} {μ : Store} {cs : Cells} {A : Ty} (hok : StoreOk S μ)
    (hcs : ∀ k v, nth? cs k = some (some v) → Value v ∧ HasType S [] v A) :
    StoreOk (S ++ [A]) (μ ++ [cs]) := by
  refine ⟨by simp [hok.1], ?_⟩
  intro l cs' A' k v hl hA hk
  by_cases hlt : l < μ.length
  · obtain ⟨cs0, h0⟩ := nth?_of_lt μ l hlt
    have h1 := nth?_append_left μ [cs] l cs0 h0
    rw [h1] at hl
    cases hl
    obtain ⟨A0, hA0⟩ : ∃ A0, lookup S l = some A0 := by
      rw [lookup_eq_nth?]
      exact nth?_of_lt S l (by rw [← hok.1]; exact hlt)
    have h2 := lookup_append_left [A] hA0
    rw [h2] at hA
    cases hA
    obtain ⟨hv, ht⟩ := hok.2 l _ _ k v h0 hA0 hk
    exact ⟨hv, ht.weakenStore [A]⟩
  · have hlen := nth?_lt _ _ _ hl
    have hl' : l = μ.length := by
      simp at hlen
      omega
    subst hl'
    rw [nth?_append_length] at hl
    cases hl
    rw [hok.1, lookup_append_length] at hA
    cases hA
    obtain ⟨hv, ht⟩ := hcs k v hk
    exact ⟨hv, ht.weakenStore [A]⟩

/-- Writing a value of the element type to a cell. -/
theorem StoreOk.write {S : Ctx} {μ : Store} {l : Nat} {cs : Cells} {A : Ty} {k : Nat}
    {v : Term} (hok : StoreOk S μ) (hl : nth? μ l = some cs) (hA : lookup S l = some A)
    (hv : Value v) (ht : HasType S [] v A) :
    StoreOk S (setNth μ l (setNth cs k (some v))) := by
  refine ⟨by rw [length_setNth]; exact hok.1, ?_⟩
  intro l' cs' A' k' v' hl' hA' hk'
  rcases nth?_setNth μ l _ l' cs' hl' with ⟨h1, h2⟩ | hold
  · subst h1
    subst h2
    rw [hA] at hA'
    cases hA'
    rcases nth?_setNth cs k _ k' _ hk' with ⟨_, hv'⟩ | hold
    · cases hv'
      exact ⟨hv, ht⟩
    · exact hok.2 _ _ _ _ _ hl hA hold
  · exact hok.2 _ _ _ _ _ hold hA' hk'

/-! ## Progress -/

theorem progress_aux {S Γ : Ctx} {e : Term} {T : Ty} (ht : HasType S Γ e T) :
    ∀ (μ : Store), Γ = [] → StoreOk S μ →
      Value e ∨ (∃ μ' e', Step μ e μ' e') ∨ ∃ f, Fault f μ e := by
  induction ht with
  | var hx => intro μ hΓ hok; subst hΓ; exact (lookup_nil hx).elim
  | lit => intro μ _ _; exact .inl .lit
  | op1 hsig ha ih =>
    intro μ hΓ hok
    rcases ih μ hΓ hok with hv | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · obtain ⟨c, rfl, hc⟩ := canon_prim hv ha
      obtain ⟨_, he, _⟩ := Op1.eval_total hsig hc
      exact .inr (.inl ⟨_, _, .op1Eval he⟩)
    · exact .inr (.inl ⟨_, _, .op1 hs⟩)
    · exact .inr (.inr ⟨_, .op1 hb⟩)
  | @op2 _ _ o _ _ _ _ hsig ha hb iha ihb =>
    intro μ hΓ hok
    rcases iha μ hΓ hok with hva | ⟨_, _, hs⟩ | ⟨_, ho⟩
    · rcases ihb μ hΓ hok with hvb | ⟨_, _, hs⟩ | ⟨_, ho⟩
      · obtain ⟨c1, rfl, hc1⟩ := canon_prim hva ha
        obtain ⟨c2, rfl, hc2⟩ := canon_prim hvb hb
        cases he : o.eval c1 c2 with
        | some c' => exact .inr (.inl ⟨_, _, .op2Eval he⟩)
        | none => exact .inr (.inr ⟨_, .op2Undefined he⟩)
      · exact .inr (.inl ⟨_, _, .op2R hva hs⟩)
      · exact .inr (.inr ⟨_, .op2R hva ho⟩)
    · exact .inr (.inl ⟨_, _, .op2L hs⟩)
    · exact .inr (.inr ⟨_, .op2L ho⟩)
  | ite hc _ _ ihc _ _ =>
    intro μ hΓ hok
    rcases ihc μ hΓ hok with hv | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · obtain ⟨b, rfl⟩ := canon_bool hv hc
      cases b
      · exact .inr (.inl ⟨_, _, .iteFalse⟩)
      · exact .inr (.inl ⟨_, _, .iteTrue⟩)
    · exact .inr (.inl ⟨_, _, .ite hs⟩)
    · exact .inr (.inr ⟨_, .ite hb⟩)
  | lam _ _ => intro μ _ _; exact .inl .lam
  | fixfn _ _ => intro μ _ _; exact .inl .fixfn
  | app hf _ ihf iha =>
    intro μ hΓ hok
    rcases ihf μ hΓ hok with hvf | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · rcases iha μ hΓ hok with hva | ⟨_, _, hs⟩ | ⟨_, hb⟩
      · rcases canon_fn hvf hf with ⟨_, rfl⟩ | ⟨_, rfl⟩
        · exact .inr (.inl ⟨_, _, .beta hva⟩)
        · exact .inr (.inl ⟨_, _, .betaFix hva⟩)
      · exact .inr (.inl ⟨_, _, .appR hvf hs⟩)
      · exact .inr (.inr ⟨_, .appR hvf hb⟩)
    · exact .inr (.inl ⟨_, _, .appL hs⟩)
    · exact .inr (.inr ⟨_, .appL hb⟩)
  | let_ _ _ ihe _ =>
    intro μ hΓ hok
    rcases ihe μ hΓ hok with hv | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · exact .inr (.inl ⟨_, _, .letV hv⟩)
    · exact .inr (.inl ⟨_, _, .let_ hs⟩)
    · exact .inr (.inr ⟨_, .let_ hb⟩)
  | recNil => intro μ _ _; exact .inl .recNil
  | recCons _ _ ihe ihr =>
    intro μ hΓ hok
    rcases ihe μ hΓ hok with hv | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · rcases ihr μ hΓ hok with hvr | ⟨_, _, hs⟩ | ⟨_, hb⟩
      · exact .inl (.recCons hv hvr)
      · exact .inr (.inl ⟨_, _, .recConsR hv hs⟩)
      · exact .inr (.inr ⟨_, .recConsR hv hb⟩)
    · exact .inr (.inl ⟨_, _, .recConsL hs⟩)
    · exact .inr (.inr ⟨_, .recConsL hb⟩)
  | proj he hf ihe =>
    intro μ hΓ hok
    rcases ihe μ hΓ hok with hv | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · exact .inr (.inl (proj_step hv he hf))
    · exact .inr (.inl ⟨_, _, .proj hs⟩)
    · exact .inr (.inr ⟨_, .proj hb⟩)
  | inj _ _ ih =>
    intro μ hΓ hok
    rcases ih μ hΓ hok with hv | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · exact .inl (.inj hv)
    · exact .inr (.inl ⟨_, _, .inj hs⟩)
    · exact .inr (.inr ⟨_, .inj hb⟩)
  | vcase he _ _ ihe _ _ =>
    intro μ hΓ hok
    rcases ihe μ hΓ hok with hv | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · exact .inr (.inl (vcase_step hv he))
    · exact .inr (.inl ⟨_, _, .vcase hs⟩)
    · exact .inr (.inr ⟨_, .vcase hb⟩)
  | absurd he ih =>
    intro μ hΓ hok
    rcases ih μ hΓ hok with hv | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · exact (no_empty_variant hv he).elim
    · exact .inr (.inl ⟨_, _, .absurd hs⟩)
    · exact .inr (.inr ⟨_, .absurd hb⟩)
  | arrNil => intro μ _ _; exact .inr (.inl ⟨_, _, .mkNil⟩)
  | arrCons _ ha ihe iha =>
    intro μ hΓ hok
    rcases ihe μ hΓ hok with hv | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · rcases iha μ hΓ hok with hva | ⟨_, _, hs⟩ | ⟨_, hb⟩
      · obtain ⟨l, rfl, hl⟩ := canon_arr hva ha
        obtain ⟨cs, hcs⟩ := hok.cells hl
        exact .inr (.inl ⟨_, _, .mkCons hv hcs⟩)
      · exact .inr (.inl ⟨_, _, .arrConsR hv hs⟩)
      · exact .inr (.inr ⟨_, .arrConsR hv hb⟩)
    · exact .inr (.inl ⟨_, _, .arrConsL hs⟩)
    · exact .inr (.inr ⟨_, .arrConsL hb⟩)
  | aidx ha hi iha ihi =>
    intro μ hΓ hok
    rcases iha μ hΓ hok with hva | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · rcases ihi μ hΓ hok with hvi | ⟨_, _, hs⟩ | ⟨_, hb⟩
      · obtain ⟨l, rfl, hl⟩ := canon_arr hva ha
        obtain ⟨n, rfl⟩ := canon_long hvi hi
        obtain ⟨cs, hcs⟩ := hok.cells hl
        by_cases hneg : n.toInt < 0
        · exact .inr (.inr ⟨_, .readIndex hcs (.inl hneg)⟩)
        · by_cases hlt : n.toInt.toNat < cs.length
          · obtain ⟨c, hc⟩ := nth?_of_lt cs _ hlt
            cases c with
            | none => exact .inr (.inr ⟨_, .readUnwritten hcs (by omega) hc⟩)
            | some v => exact .inr (.inl ⟨_, _, .read hcs (by omega) hc⟩)
          · exact .inr (.inr ⟨_, .readIndex hcs (.inr (by omega))⟩)
      · exact .inr (.inl ⟨_, _, .aidxR hva hs⟩)
      · exact .inr (.inr ⟨_, .aidxR hva hb⟩)
    · exact .inr (.inl ⟨_, _, .aidxL hs⟩)
    · exact .inr (.inr ⟨_, .aidxL hb⟩)
  | roll _ ih =>
    intro μ hΓ hok
    rcases ih μ hΓ hok with hv | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · exact .inl (.roll hv)
    · exact .inr (.inl ⟨_, _, .roll hs⟩)
    · exact .inr (.inr ⟨_, .roll hb⟩)
  | alen ha ih =>
    intro μ hΓ hok
    rcases ih μ hΓ hok with hv | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · obtain ⟨l, rfl, hl⟩ := canon_arr hv ha
      obtain ⟨cs, hcs⟩ := hok.cells hl
      exact .inr (.inl ⟨_, _, .length hcs⟩)
    · exact .inr (.inl ⟨_, _, .alen hs⟩)
    · exact .inr (.inr ⟨_, .alen hb⟩)
  | anew hn ih =>
    intro μ hΓ hok
    rcases ih μ hΓ hok with hv | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · obtain ⟨n, rfl⟩ := canon_long hv hn
      by_cases hneg : n.toInt < 0
      · exact .inr (.inr ⟨_, .newNegative hneg⟩)
      · exact .inr (.inl ⟨_, _, .newArray (by omega)⟩)
    · exact .inr (.inl ⟨_, _, .anew hs⟩)
    · exact .inr (.inr ⟨_, .anew hb⟩)
  | aset ha hi _ iha ihi ihv =>
    intro μ hΓ hok
    rcases iha μ hΓ hok with hva | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · rcases ihi μ hΓ hok with hvi | ⟨_, _, hs⟩ | ⟨_, hb⟩
      · rcases ihv μ hΓ hok with hvv | ⟨_, _, hs⟩ | ⟨_, hb⟩
        · obtain ⟨l, rfl, hl⟩ := canon_arr hva ha
          obtain ⟨n, rfl⟩ := canon_long hvi hi
          obtain ⟨cs, hcs⟩ := hok.cells hl
          by_cases hneg : n.toInt < 0
          · exact .inr (.inr ⟨_, .writeIndex hvv hcs (.inl hneg)⟩)
          · by_cases hlt : n.toInt.toNat < cs.length
            · exact .inr (.inl ⟨_, _, .write hvv hcs (by omega) hlt⟩)
            · exact .inr (.inr ⟨_, .writeIndex hvv hcs (.inr (by omega))⟩)
        · exact .inr (.inl ⟨_, _, .asetV hva hvi hs⟩)
        · exact .inr (.inr ⟨_, .asetV hva hvi hb⟩)
      · exact .inr (.inl ⟨_, _, .asetI hva hs⟩)
      · exact .inr (.inr ⟨_, .asetI hva hb⟩)
    · exact .inr (.inl ⟨_, _, .asetA hs⟩)
    · exact .inr (.inr ⟨_, .asetA hb⟩)
  | loc _ => intro μ _ _; exact .inl .loc
  | unroll he ih =>
    intro μ hΓ hok
    rcases ih μ hΓ hok with hv | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · obtain ⟨_, rfl, hv'⟩ := canon_mu hv he
      exact .inr (.inl ⟨_, _, .unrollRoll hv'⟩)
    · exact .inr (.inl ⟨_, _, .unroll hs⟩)
    · exact .inr (.inr ⟨_, .unroll hb⟩)
  | pack _ ih =>
    intro μ hΓ hok
    rcases ih μ hΓ hok with hv | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · exact .inl (.pack hv)
    · exact .inr (.inl ⟨_, _, .pack hs⟩)
    · exact .inr (.inr ⟨_, .pack hb⟩)
  | unpack he _ ihe _ =>
    intro μ hΓ hok
    rcases ihe μ hΓ hok with hv | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · obtain ⟨_, rfl, hv'⟩ := canon_ex hv he
      exact .inr (.inl ⟨_, _, .unpackPack hv'⟩)
    · exact .inr (.inl ⟨_, _, .unpack hs⟩)
    · exact .inr (.inr ⟨_, .unpack hb⟩)


/--
**Progress.** A closed, well-typed term, with a store that holds what its
typing says, is a value, or takes a step, or is about to do one of the things
`Fault` lists.
-/
theorem progress {S : Ctx} {μ : Store} {e : Term} {T : Ty} (hok : StoreOk S μ)
    (ht : HasType S [] e T) : Value e ∨ (∃ μ' e', Step μ e μ' e') ∨ ∃ f, Fault f μ e :=
  progress_aux ht μ rfl hok

/-! ## Preservation -/

/-- A step that leaves the store alone. -/
theorem pres_same {S : Ctx} {μ : Store} {e : Term} {T : Ty} (hok : StoreOk S μ)
    (ht : HasType S [] e T) : ∃ X, StoreOk (S ++ X) μ ∧ HasType (S ++ X) [] e T :=
  ⟨[], by rw [List.append_nil]; exact hok, by rw [List.append_nil]; exact ht⟩

/--
**Preservation.** A step leaves a term's type unchanged. The store typing may
grow, by the types of the arrays the step made, and the store still holds
what its typing says.
-/
theorem preservation {μ μ' : Store} {e e' : Term} (hs : Step μ e μ' e') :
    ∀ {S : Ctx} {T : Ty}, StoreOk S μ → HasType S [] e T →
      ∃ X, StoreOk (S ++ X) μ' ∧ HasType (S ++ X) [] e' T := by
  induction hs with
  | op1Eval he =>
    intro S T hok ht
    cases ht with
    | op1 hsig ha =>
      have h := lit_inv ha
      injection h with h
      obtain ⟨c'', he', hr⟩ := Op1.eval_total hsig h.symm
      rw [he] at he'
      cases he'
      rw [← hr]
      exact pres_same hok .lit
  | op2Eval he =>
    intro S T hok ht
    cases ht with
    | op2 hsig ha hb =>
      have h1 := lit_inv ha
      have h2 := lit_inv hb
      injection h1 with h1
      injection h2 with h2
      rw [← Op2.eval_typed hsig h1.symm h2.symm he]
      exact pres_same hok .lit
  | iteTrue =>
    intro S T hok ht
    cases ht with
    | ite _ h _ =>
      exact pres_same hok (h)
  | iteFalse =>
    intro S T hok ht
    cases ht with
    | ite _ _ h =>
      exact pres_same hok (h)
  | beta _ =>
    intro S T hok ht
    cases ht with
    | app hf ha =>
      exact pres_same hok ((lam_inv hf).subst0 ha)
  | betaFix _ =>
    intro S T hok ht
    cases ht with
    | app hf ha =>
      exact pres_same hok ((fixfn_inv hf).subst2 ha hf)
  | letV _ =>
    intro S T hok ht
    cases ht with
    | let_ he hb =>
      exact pres_same hok (hb.subst0 he)
  | projHere _ _ =>
    intro S T hok ht
    cases ht with
    | proj he hf =>
      obtain ⟨A, R', rfl, hv, _⟩ := recCons_inv he
      rw [Ty.field?_cons_eq] at hf
      cases hf
      exact pres_same hok hv
  | projThere hl _ _ =>
    intro S T hok ht
    cases ht with
    | proj he hf =>
      obtain ⟨A, R', rfl, _, hr⟩ := recCons_inv he
      rw [Ty.field?_cons_ne _ _ hl] at hf
      exact pres_same hok (.proj hr hf)
  | caseHere _ =>
    intro S T hok ht
    cases ht with
    | vcase he hb _ =>
      obtain ⟨A', hv, hf⟩ := inj_inv he
      rw [Ty.field?_cons_eq] at hf
      cases hf
      exact pres_same hok (hb.subst0 hv)
  | caseThere hl _ =>
    intro S T hok ht
    cases ht with
    | vcase he _ hr =>
      obtain ⟨A', hv, hf⟩ := inj_inv he
      rw [Ty.field?_cons_ne _ _ hl] at hf
      exact pres_same hok (hr.subst0 (.inj hv hf))
  | mkNil =>
    intro S T hok ht
    cases ht with
    | @arrNil _ _ A =>
      refine ⟨[A], hok.alloc (fun _ _ h => (nth?_nil h).elim), ?_⟩
      rw [hok.1]
      exact .loc (lookup_append_length S A)
  | mkCons hv hcs =>
    intro S T hok ht
    cases ht with
    | @arrCons _ _ _ _ A he ha =>
      have hl := loc_inv ha
      refine ⟨[A], hok.alloc ?_, ?_⟩
      · intro k w hk
        cases k with
        | zero =>
          have hk' : some (some _) = some (some w) := hk
          cases hk'
          exact ⟨hv, he⟩
        | succ k => exact hok.2 _ _ _ _ _ hcs hl hk
      · rw [hok.1]
        exact .loc (lookup_append_length S A)
  | newArray _ =>
    intro S T hok ht
    cases ht with
    | @anew _ _ _ A _ =>
      refine ⟨[A], hok.alloc (fun _ _ h => (nth?_replicate_none _ _ _ h).elim), ?_⟩
      rw [hok.1]
      exact .loc (lookup_append_length S A)
  | read hcs _ hk =>
    intro S T hok ht
    cases ht with
    | aidx ha _ => exact pres_same hok (hok.2 _ _ _ _ _ hcs (loc_inv ha) hk).2
  | length _ =>
    intro S T hok ht
    cases ht with
    | alen _ => exact pres_same hok .lit
  | write hv hcs _ _ =>
    intro S T hok ht
    cases ht with
    | aset ha _ hvt => exact pres_same (hok.write hcs (loc_inv ha) hv hvt) .lit
  | unrollRoll _ =>
    intro S T hok ht
    cases ht with
    | unroll h =>
      exact pres_same hok (roll_inv h)
  | unpackPack _ =>
    intro S T hok ht
    cases ht with
    | unpack he hb =>
      obtain ⟨W, hv⟩ := pack_inv he
      exact pres_same hok ((HasType.unpack_inst W hb).subst0 hv)
  | op1 _ ih =>
    intro S T hok ht
    cases ht with
    | op1 hsig ha =>
      obtain ⟨X, hok', h'⟩ := ih hok ha
      exact ⟨X, hok', .op1 hsig h'⟩
  | op2L _ ih =>
    intro S T hok ht
    cases ht with
    | op2 hsig ha hb =>
      obtain ⟨X, hok', h'⟩ := ih hok ha
      exact ⟨X, hok', .op2 hsig h' (hb.weakenStore X)⟩
  | op2R _ _ ih =>
    intro S T hok ht
    cases ht with
    | op2 hsig ha hb =>
      obtain ⟨X, hok', h'⟩ := ih hok hb
      exact ⟨X, hok', .op2 hsig (ha.weakenStore X) h'⟩
  | ite _ ih =>
    intro S T hok ht
    cases ht with
    | ite hc h1 h2 =>
      obtain ⟨X, hok', h'⟩ := ih hok hc
      exact ⟨X, hok', .ite h' (h1.weakenStore X) (h2.weakenStore X)⟩
  | appL _ ih =>
    intro S T hok ht
    cases ht with
    | app hf ha =>
      obtain ⟨X, hok', h'⟩ := ih hok hf
      exact ⟨X, hok', .app h' (ha.weakenStore X)⟩
  | appR _ _ ih =>
    intro S T hok ht
    cases ht with
    | app hf ha =>
      obtain ⟨X, hok', h'⟩ := ih hok ha
      exact ⟨X, hok', .app (hf.weakenStore X) h'⟩
  | let_ _ ih =>
    intro S T hok ht
    cases ht with
    | let_ he hb =>
      obtain ⟨X, hok', h'⟩ := ih hok he
      exact ⟨X, hok', .let_ h' (hb.weakenStore X)⟩
  | recConsL _ ih =>
    intro S T hok ht
    cases ht with
    | recCons he hr =>
      obtain ⟨X, hok', h'⟩ := ih hok he
      exact ⟨X, hok', .recCons h' (hr.weakenStore X)⟩
  | recConsR _ _ ih =>
    intro S T hok ht
    cases ht with
    | recCons he hr =>
      obtain ⟨X, hok', h'⟩ := ih hok hr
      exact ⟨X, hok', .recCons (he.weakenStore X) h'⟩
  | proj _ ih =>
    intro S T hok ht
    cases ht with
    | proj he hf =>
      obtain ⟨X, hok', h'⟩ := ih hok he
      exact ⟨X, hok', .proj h' hf⟩
  | inj _ ih =>
    intro S T hok ht
    cases ht with
    | inj he hf =>
      obtain ⟨X, hok', h'⟩ := ih hok he
      exact ⟨X, hok', .inj h' hf⟩
  | vcase _ ih =>
    intro S T hok ht
    cases ht with
    | vcase he hb hr =>
      obtain ⟨X, hok', h'⟩ := ih hok he
      exact ⟨X, hok', .vcase h' (hb.weakenStore X) (hr.weakenStore X)⟩
  | absurd _ ih =>
    intro S T hok ht
    cases ht with
    | absurd he =>
      obtain ⟨X, hok', h'⟩ := ih hok he
      exact ⟨X, hok', .absurd h'⟩
  | arrConsL _ ih =>
    intro S T hok ht
    cases ht with
    | arrCons he ha =>
      obtain ⟨X, hok', h'⟩ := ih hok he
      exact ⟨X, hok', .arrCons h' (ha.weakenStore X)⟩
  | arrConsR _ _ ih =>
    intro S T hok ht
    cases ht with
    | arrCons he ha =>
      obtain ⟨X, hok', h'⟩ := ih hok ha
      exact ⟨X, hok', .arrCons (he.weakenStore X) h'⟩
  | aidxL _ ih =>
    intro S T hok ht
    cases ht with
    | aidx ha hi =>
      obtain ⟨X, hok', h'⟩ := ih hok ha
      exact ⟨X, hok', .aidx h' (hi.weakenStore X)⟩
  | aidxR _ _ ih =>
    intro S T hok ht
    cases ht with
    | aidx ha hi =>
      obtain ⟨X, hok', h'⟩ := ih hok hi
      exact ⟨X, hok', .aidx (ha.weakenStore X) h'⟩
  | alen _ ih =>
    intro S T hok ht
    cases ht with
    | alen ha =>
      obtain ⟨X, hok', h'⟩ := ih hok ha
      exact ⟨X, hok', .alen h'⟩
  | anew _ ih =>
    intro S T hok ht
    cases ht with
    | anew hn =>
      obtain ⟨X, hok', h'⟩ := ih hok hn
      exact ⟨X, hok', .anew h'⟩
  | asetA _ ih =>
    intro S T hok ht
    cases ht with
    | aset ha hi hv =>
      obtain ⟨X, hok', h'⟩ := ih hok ha
      exact ⟨X, hok', .aset h' (hi.weakenStore X) (hv.weakenStore X)⟩
  | asetI _ _ ih =>
    intro S T hok ht
    cases ht with
    | aset ha hi hv =>
      obtain ⟨X, hok', h'⟩ := ih hok hi
      exact ⟨X, hok', .aset (ha.weakenStore X) h' (hv.weakenStore X)⟩
  | asetV _ _ _ ih =>
    intro S T hok ht
    cases ht with
    | aset ha hi hv =>
      obtain ⟨X, hok', h'⟩ := ih hok hv
      exact ⟨X, hok', .aset (ha.weakenStore X) (hi.weakenStore X) h'⟩
  | roll _ ih =>
    intro S T hok ht
    cases ht with
    | roll he =>
      obtain ⟨X, hok', h'⟩ := ih hok he
      exact ⟨X, hok', .roll h'⟩
  | unroll _ ih =>
    intro S T hok ht
    cases ht with
    | unroll he =>
      obtain ⟨X, hok', h'⟩ := ih hok he
      exact ⟨X, hok', .unroll h'⟩
  | pack _ ih =>
    intro S T hok ht
    cases ht with
    | pack he =>
      obtain ⟨X, hok', h'⟩ := ih hok he
      exact ⟨X, hok', .pack h'⟩
  | unpack _ ih =>
    intro S T hok ht
    cases ht with
    | unpack he hb =>
      obtain ⟨X, hok', h'⟩ := ih hok he
      have hb' := hb.weakenStore (shiftCtx X)
      rw [← shiftCtx_append] at hb'
      exact ⟨X, hok', .unpack h' hb'⟩

/-! ## Type safety -/

theorem type_safety_aux {μ μ' : Store} {e e' : Term} (hs : Steps μ e μ' e') :
    ∀ {S : Ctx} {T : Ty}, StoreOk S μ → HasType S [] e T →
      Value e' ∨ (∃ μ'' e'', Step μ' e' μ'' e'') ∨ ∃ f, Fault f μ' e' := by
  induction hs with
  | refl => intro S T hok ht; exact progress hok ht
  | step h _ ih =>
    intro S T hok ht
    obtain ⟨X, hok', ht'⟩ := preservation h hok ht
    exact ih hok' ht'

/--
**Type safety.** However long a closed, well-typed program runs, starting
with nothing in the store, what it has become is a value, or takes another
step, or is about to do one of the things `Fault` lists. It never reaches a
state the rules give no meaning to, such as calling a number, projecting a
member a record does not have, or finding a value of the wrong type in an
array.
-/
theorem type_safety {μ' : Store} {e e' : Term} {T : Ty} (hs : Steps [] e μ' e')
    (ht : HasType [] [] e T) : Value e' ∨ (∃ μ'' e'', Step μ' e' μ'' e'') ∨ ∃ f, Fault f μ' e' :=
  type_safety_aux hs storeOk_empty ht

end HobbesCore
