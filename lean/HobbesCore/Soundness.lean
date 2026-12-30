/-
Type soundness for the core calculus.

* `progress`: a closed, well-typed term is a value, or takes a step, or is
  about to do one of the things `Fault` lists, which Hobbes does not check
  for.
* `preservation`: a step leaves a term's type unchanged, and leaves a store
  whose arrays, records and variants are what their types say.
* `CopyAll.typed`, `copyAll_total`: storing a value in an array, a record or
  a variant, which copies a record or a variant, keeps the store so and can
  always be done.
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
  | argCons _ _ ihe ihr => intro σ; exact .argCons (ihe σ) (ihr σ)
  | proj _ hf ih => intro σ; exact .proj (ih σ) (Ty.field?_subst σ _ hf)
  | rset _ hf _ ihe ihv => intro σ; exact .rset (ihe σ) (Ty.field?_subst σ _ hf) (ihv σ)
  | inj _ hf ih => intro σ; exact .inj (ih σ) (Ty.field?_subst σ _ hf)
  | vcase _ _ _ ihe ihb ihr => intro σ; exact .vcase (ihe σ) (ihb σ) (ihr σ)
  | absurd _ ih => intro σ; exact .absurd (ih σ)
  | arrNil => intro σ; exact .arrNil
  | arrCons _ _ ihe iha => intro σ; exact .arrCons (ihe σ) (iha σ)
  | aidx _ _ iha ihi => intro σ; exact .aidx (iha σ) (ihi σ)
  | fidx _ _ iha ihi => intro σ; exact .fidx (iha σ) (ihi σ)
  | alen _ ih => intro σ; exact .alen (ih σ)
  | flen _ ih => intro σ; exact .flen (ih σ)
  | anew _ ih => intro σ; exact .anew (ih σ)
  | anewz _ ih => intro σ; exact .anewz (ih σ)
  | acell hr hl _ _ iha ihi =>
    intro σ
    obtain ⟨h1, h2⟩ := Ty.isRow_subst σ _ hr
    exact .acell h1 (hl.trans h2.symm) (iha σ) (ihi σ)
  | fnew => intro σ; exact .fnew
  | fnewz => intro σ; exact .fnewz
  | @rtail _ _ _ l A R hr _ ih =>
    intro σ
    have h := HasType.rtail (Ty.isRow_subst σ R hr).1 (ih σ)
    have e := Ty.tailRow_subst σ l A R hr
    show HasType _ _ _ (.record ((Ty.tailRow (.rowCons l A R)).subst σ))
    rw [e]
    exact h
  | rnew hr hl =>
    intro σ
    obtain ⟨h1, h2⟩ := Ty.isRow_subst σ _ hr
    exact .rnew h1 (hl.trans h2.symm)
  | aset _ _ _ iha ihi ihv => intro σ; exact .aset (iha σ) (ihi σ) (ihv σ)
  | acut _ _ iha ihn => intro σ; exact .acut (iha σ) (ihn σ)
  | fset _ _ _ iha ihi ihv => intro σ; exact .fset (iha σ) (ihi σ) (ihv σ)
  | fcopy _ _ _ iha ihi ihv => intro σ; exact .fcopy (iha σ) (ihi σ) (ihv σ)
  | locArr hl => intro σ; exact .locArr (lookup_substCtx σ _ _ _ hl)
  | locFarr hl => intro σ; exact .locFarr (lookup_substCtx σ _ _ _ hl)
  | locRec hl => intro σ; exact .locRec (lookup_substCtx σ _ _ _ hl)
  | locVar hl hf => intro σ; exact .locVar (lookup_substCtx σ _ _ _ hl) (Ty.field?_subst σ _ hf)
  | roll _ ih =>
    intro σ
    have h := ih σ
    rw [Ty.subst0_subst] at h
    exact .roll h
  | unroll _ ih =>
    intro σ
    rw [Ty.subst0_subst]
    exact .unroll (ih σ)
  | vlift hr _ ih => intro σ; exact .vlift (Ty.rowSub_subst σ _ _ hr) (ih σ)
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
  | argCons _ _ ihe ihr => intro X; exact .argCons (ihe X) (ihr X)
  | proj _ hf ih => intro X; exact .proj (ih X) hf
  | rset _ hf _ ihe ihv => intro X; exact .rset (ihe X) hf (ihv X)
  | inj _ hf ih => intro X; exact .inj (ih X) hf
  | vcase _ _ _ ihe ihb ihr => intro X; exact .vcase (ihe X) (ihb X) (ihr X)
  | absurd _ ih => intro X; exact .absurd (ih X)
  | arrNil => intro X; exact .arrNil
  | arrCons _ _ ihe iha => intro X; exact .arrCons (ihe X) (iha X)
  | aidx _ _ iha ihi => intro X; exact .aidx (iha X) (ihi X)
  | fidx _ _ iha ihi => intro X; exact .fidx (iha X) (ihi X)
  | alen _ ih => intro X; exact .alen (ih X)
  | flen _ ih => intro X; exact .flen (ih X)
  | anew _ ih => intro X; exact .anew (ih X)
  | anewz _ ih => intro X; exact .anewz (ih X)
  | acell hr hl _ _ iha ihi => intro X; exact .acell hr hl (iha X) (ihi X)
  | fnew => intro X; exact .fnew
  | fnewz => intro X; exact .fnewz
  | rnew hr hl => intro X; exact .rnew hr hl
  | aset _ _ _ iha ihi ihv => intro X; exact .aset (iha X) (ihi X) (ihv X)
  | acut _ _ iha ihn => intro X; exact .acut (iha X) (ihn X)
  | fset _ _ _ iha ihi ihv => intro X; exact .fset (iha X) (ihi X) (ihv X)
  | fcopy _ _ _ iha ihi ihv => intro X; exact .fcopy (iha X) (ihi X) (ihv X)
  | locArr hl => intro X; exact .locArr (lookup_append_left X hl)
  | locFarr hl => intro X; exact .locFarr (lookup_append_left X hl)
  | locRec hl => intro X; exact .locRec (lookup_append_left X hl)
  | locVar hl hf => intro X; exact .locVar (lookup_append_left X hl) hf
  | roll _ ih => intro X; exact .roll (ih X)
  | unroll _ ih => intro X; exact .unroll (ih X)
  | vlift hr _ ih => intro X; exact .vlift hr (ih X)
  | rtail hr _ ih => intro X; exact .rtail hr (ih X)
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
  | argCons _ _ ihe ihr => intro Δ ξ hξ; exact .argCons (ihe ξ hξ) (ihr ξ hξ)
  | proj _ hf ih => intro Δ ξ hξ; exact .proj (ih ξ hξ) hf
  | rset _ hf _ ihe ihv => intro Δ ξ hξ; exact .rset (ihe ξ hξ) hf (ihv ξ hξ)
  | inj _ hf ih => intro Δ ξ hξ; exact .inj (ih ξ hξ) hf
  | vcase _ _ _ ihe ihb ihr =>
    intro Δ ξ hξ
    exact .vcase (ihe ξ hξ) (ihb (upRen ξ) (ren_cons _ hξ)) (ihr (upRen ξ) (ren_cons _ hξ))
  | absurd _ ih => intro Δ ξ hξ; exact .absurd (ih ξ hξ)
  | arrNil => intro Δ ξ hξ; exact .arrNil
  | arrCons _ _ ihe iha => intro Δ ξ hξ; exact .arrCons (ihe ξ hξ) (iha ξ hξ)
  | aidx _ _ iha ihi => intro Δ ξ hξ; exact .aidx (iha ξ hξ) (ihi ξ hξ)
  | fidx _ _ iha ihi => intro Δ ξ hξ; exact .fidx (iha ξ hξ) (ihi ξ hξ)
  | alen _ ih => intro Δ ξ hξ; exact .alen (ih ξ hξ)
  | flen _ ih => intro Δ ξ hξ; exact .flen (ih ξ hξ)
  | anew _ ih => intro Δ ξ hξ; exact .anew (ih ξ hξ)
  | anewz _ ih => intro Δ ξ hξ; exact .anewz (ih ξ hξ)
  | acell hr hl _ _ iha ihi => intro Δ ξ hξ; exact .acell hr hl (iha ξ hξ) (ihi ξ hξ)
  | fnew => intro Δ ξ hξ; exact .fnew
  | fnewz => intro Δ ξ hξ; exact .fnewz
  | rnew hr hl => intro Δ ξ hξ; exact .rnew hr hl
  | aset _ _ _ iha ihi ihv => intro Δ ξ hξ; exact .aset (iha ξ hξ) (ihi ξ hξ) (ihv ξ hξ)
  | acut _ _ iha ihn => intro Δ ξ hξ; exact .acut (iha ξ hξ) (ihn ξ hξ)
  | fset _ _ _ iha ihi ihv => intro Δ ξ hξ; exact .fset (iha ξ hξ) (ihi ξ hξ) (ihv ξ hξ)
  | fcopy _ _ _ iha ihi ihv => intro Δ ξ hξ; exact .fcopy (iha ξ hξ) (ihi ξ hξ) (ihv ξ hξ)
  | locArr hl => intro Δ ξ hξ; exact .locArr hl
  | locFarr hl => intro Δ ξ hξ; exact .locFarr hl
  | locRec hl => intro Δ ξ hξ; exact .locRec hl
  | locVar hl hf => intro Δ ξ hξ; exact .locVar hl hf
  | roll _ ih => intro Δ ξ hξ; exact .roll (ih ξ hξ)
  | unroll _ ih => intro Δ ξ hξ; exact .unroll (ih ξ hξ)
  | vlift hr _ ih => intro Δ ξ hξ; exact .vlift hr (ih ξ hξ)
  | rtail hr _ ih => intro Δ ξ hξ; exact .rtail hr (ih ξ hξ)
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
  | argCons _ _ ihe ihr => intro Δ σ hσ; exact .argCons (ihe σ hσ) (ihr σ hσ)
  | proj _ hf ih => intro Δ σ hσ; exact .proj (ih σ hσ) hf
  | rset _ hf _ ihe ihv => intro Δ σ hσ; exact .rset (ihe σ hσ) hf (ihv σ hσ)
  | inj _ hf ih => intro Δ σ hσ; exact .inj (ih σ hσ) hf
  | vcase _ _ _ ihe ihb ihr =>
    intro Δ σ hσ
    exact .vcase (ihe σ hσ) (ihb (upTm σ) (sub_cons _ hσ)) (ihr (upTm σ) (sub_cons _ hσ))
  | absurd _ ih => intro Δ σ hσ; exact .absurd (ih σ hσ)
  | arrNil => intro Δ σ hσ; exact .arrNil
  | arrCons _ _ ihe iha => intro Δ σ hσ; exact .arrCons (ihe σ hσ) (iha σ hσ)
  | aidx _ _ iha ihi => intro Δ σ hσ; exact .aidx (iha σ hσ) (ihi σ hσ)
  | fidx _ _ iha ihi => intro Δ σ hσ; exact .fidx (iha σ hσ) (ihi σ hσ)
  | alen _ ih => intro Δ σ hσ; exact .alen (ih σ hσ)
  | flen _ ih => intro Δ σ hσ; exact .flen (ih σ hσ)
  | anew _ ih => intro Δ σ hσ; exact .anew (ih σ hσ)
  | anewz _ ih => intro Δ σ hσ; exact .anewz (ih σ hσ)
  | acell hr hl _ _ iha ihi => intro Δ σ hσ; exact .acell hr hl (iha σ hσ) (ihi σ hσ)
  | fnew => intro Δ σ hσ; exact .fnew
  | fnewz => intro Δ σ hσ; exact .fnewz
  | rnew hr hl => intro Δ σ hσ; exact .rnew hr hl
  | aset _ _ _ iha ihi ihv => intro Δ σ hσ; exact .aset (iha σ hσ) (ihi σ hσ) (ihv σ hσ)
  | acut _ _ iha ihn => intro Δ σ hσ; exact .acut (iha σ hσ) (ihn σ hσ)
  | fset _ _ _ iha ihi ihv => intro Δ σ hσ; exact .fset (iha σ hσ) (ihi σ hσ) (ihv σ hσ)
  | fcopy _ _ _ iha ihi ihv => intro Δ σ hσ; exact .fcopy (iha σ hσ) (ihi σ hσ) (ihv σ hσ)
  | locArr hl => intro Δ σ hσ; exact .locArr hl
  | locFarr hl => intro Δ σ hσ; exact .locFarr hl
  | locRec hl => intro Δ σ hσ; exact .locRec hl
  | locVar hl hf => intro Δ σ hσ; exact .locVar hl hf
  | roll _ ih => intro Δ σ hσ; exact .roll (ih σ hσ)
  | unroll _ ih => intro Δ σ hσ; exact .unroll (ih σ hσ)
  | vlift hr _ ih => intro Δ σ hσ; exact .vlift hr (ih σ hσ)
  | rtail hr _ ih => intro Δ σ hσ; exact .rtail hr (ih σ hσ)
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
    (ht : HasType S Γ v (.arr A)) : ∃ l, v = .loc l ∧ lookup S l = some (.arr A) := by
  cases hv with
  | loc =>
    cases ht with
    | locArr hl => exact ⟨_, rfl, hl⟩
  | _ => cases ht

/-- A value of fixed-length array type is the address of one of that type. -/
theorem canon_farr {S Γ : Ctx} {v : Term} {A : Ty} {n : Nat} (hv : Value v)
    (ht : HasType S Γ v (.farr A n)) : ∃ l, v = .loc l ∧ lookup S l = some (.farr A n) := by
  cases hv with
  | loc =>
    cases ht with
    | locFarr hl => exact ⟨_, rfl, hl⟩
  | _ => cases ht

/-- Dropping one member more of a row drops the next member. -/
theorem Ty.dropRow_succ (k : Nat) (R0 : Ty) {T : Ty} (h : R0.dropRow k = T) :
    R0.dropRow (k + 1) = T.tailRow := by
  show (R0.dropRow k).tailRow = _
  rw [h]

/--
A value of record type refers to a record, from some member on, and its type
is the record's from that member on.
-/
theorem canon_rec {S Γ : Ctx} {v : Term} (hv : Value v) : ∀ {R : Ty},
    HasType S Γ v (.record R) →
    ∃ a k R0, RecRef v a k ∧ lookup S a = some (.record R0) ∧ R = R0.dropRow k := by
  induction hv with
  | loc =>
    intro R ht
    cases ht with
    | locRec hl => exact ⟨_, 0, R, .loc, hl, rfl⟩
  | rtail _ ih =>
    intro R ht
    cases ht with
    | rtail _ he =>
      obtain ⟨a, k, R0, hr, hl, hR⟩ := ih he
      exact ⟨a, k + 1, R0, .tail hr, hl, (Ty.dropRow_succ k R0 hR.symm).symm⟩
  | lit => intro R ht; cases ht
  | lam => intro R ht; cases ht
  | fixfn => intro R ht; cases ht
  | roll _ _ => intro R ht; cases ht
  | pack _ _ => intro R ht; cases ht

/-- A value of variant type is the address of a variant made with one of the
type's constructors. -/
theorem canon_var {S Γ : Ctx} {v : Term} {R : Ty} (hv : Value v)
    (ht : HasType S Γ v (.variant R)) :
    ∃ p l A, v = .loc p ∧ lookup S p = some (.variant (.rowCons l A .rowNil)) ∧
      R.field? l = some A := by
  cases hv with
  | loc =>
    cases ht with
    | locVar hl hf => exact ⟨_, _, _, rfl, hl, hf⟩
  | _ => cases ht

/-- A value of variant type has every variant type with the constructors of that one. -/
theorem value_vlift {S Γ : Ctx} {v : Term} {R R' : Ty} (hv : Value v) (hr : R.rowSub R' = true)
    (ht : HasType S Γ v (.variant R)) : HasType S Γ v (.variant R') := by
  obtain ⟨_, _, _, rfl, hl, hf⟩ := canon_var hv ht
  exact .locVar hl (Ty.rowSub_field R hr hf)

/-- No value has the variant type with no constructors. -/
theorem no_empty_variant {S Γ : Ctx} {v : Term} (hv : Value v)
    (ht : HasType S Γ v (.variant .rowNil)) : False := by
  obtain ⟨_, _, _, _, _, hf⟩ := canon_var hv ht
  exact Ty.rowNil_field? hf

/-! ## Rows -/

/-- A member of a row is at one position in its labels and in its types. -/
theorem Ty.field?_idx : ∀ (R : Ty) {l : String} {A : Ty}, R.field? l = some A →
    ∃ k, idx? R.labels l = some k ∧ nth? R.tys k = some A := by
  intro R
  induction R with
  | rowCons l' t r _ ihr =>
    intro l A h
    by_cases hl : l = l'
    · subst hl
      rw [Ty.field?_cons_eq] at h
      cases h
      exact ⟨0, by simp [Ty.labels, idx?], rfl⟩
    · rw [Ty.field?_cons_ne t r hl] at h
      obtain ⟨k, hk, hn⟩ := ihr h
      exact ⟨k + 1, by simp [Ty.labels, idx?, hl, hk], hn⟩
  | _ => intro l A h; simp [Ty.field?] at h

/-- The size of a type: one for each type former in it. -/
def Ty.size : Ty → Nat
  | .prim _ => 1
  | .ptr _ => 1
  | .var _ => 1
  | .fn a b => a.size + b.size + 1
  | .arr t => t.size + 1
  | .farr t n => n * (t.size + 1) + 1
  | .rowNil => 1
  | .rowCons _ t r => t.size + r.size + 1
  | .record r => r.size + 1
  | .variant r => r.size + 1
  | .mu t => t.size + 1
  | .ex t => t.size + 1

/-- The size of a list of types, and one more for each. -/
def sizes : List Ty → Nat
  | [] => 0
  | T :: Ts => T.size + 1 + sizes Ts

theorem sizes_replicate (A : Ty) : ∀ (n : Nat), sizes (List.replicate n A) = n * (A.size + 1)
  | 0 => by simp [sizes]
  | n + 1 => by
    simp [List.replicate_succ, sizes, sizes_replicate A n]
    rw [Nat.add_mul]
    omega

theorem Ty.sizes_tys : ∀ (R : Ty), sizes R.tys < R.size := by
  intro R
  induction R with
  | rowCons l t r _ ihr => simp [Ty.tys, sizes, Ty.size]; omega
  | _ => simp [Ty.tys, sizes, Ty.size]

theorem Ty.field?_size : ∀ (R : Ty) {l : String} {A : Ty}, R.field? l = some A →
    A.size < R.size := by
  intro R
  induction R with
  | rowCons l' t r _ ihr =>
    intro l A h
    by_cases hl : l = l'
    · subst hl
      rw [Ty.field?_cons_eq] at h
      cases h
      simp [Ty.size]
      omega
    · rw [Ty.field?_cons_ne t r hl] at h
      have := ihr h
      simp [Ty.size]
      omega
  | _ => intro l A h; simp [Ty.field?] at h

theorem nth?_replicate {α : Type} :
    ∀ (n k : Nat) (a b : α), nth? (List.replicate n a) k = some b → b = a
  | 0, _, _, _, h => (nth?_nil h).elim
  | _ + 1, 0, _, _, h => (Option.some.inj h).symm
  | n + 1, k + 1, a, b, h => nth?_replicate n k a b h

/-! ## A store that holds what its typing says -/

/-- `CellsOk S cs Ts`: there is a cell for each type, and a cell that has been
written holds a value of its type. -/
inductive CellsOk (S : Ctx) : Cells → List Ty → Prop
  | nil : CellsOk S [] []
  | unwritten {cs : Cells} {T : Ty} {Ts : List Ty} :
      CellsOk S cs Ts → CellsOk S (none :: cs) (T :: Ts)
  | written {v : Term} {cs : Cells} {T : Ty} {Ts : List Ty} :
      Value v → HasType S [] v T → CellsOk S cs Ts → CellsOk S (some v :: cs) (T :: Ts)

/--
`ObjOk S o T`: the object `o` is what the store typing means by `T`. An array
holds elements of its element type, and a record a member for each member of
its type. A variant's type in the store typing has just the constructor it
was made with.
-/
inductive ObjOk (S : Ctx) : Obj → Ty → Prop
  | array {cs : Cells} {A : Ty} :
      CellsOk S cs (List.replicate cs.length A) → cs.length < 2 ^ 63 →
      ObjOk S (.array cs) (.arr A)
  | farray {cs : Cells} {A : Ty} {n : Nat} :
      cs.length = n → CellsOk S cs (List.replicate n A) → ObjOk S (.farray cs) (.farr A n)
  | record {ls : List String} {cs : Cells} {R : Ty} :
      ls = R.labels → CellsOk S cs R.tys → ObjOk S (.record ls cs) (.record R)
  | variant {l : String} {v : Term} {A : Ty} :
      Value v → HasType S [] v A → ObjOk S (.variant l v) (.variant (.rowCons l A .rowNil))

/--
`StoreOk S μ`: the store `μ` has an object for every address `S` gives a type
to, and it is what `S` says is there.
-/
def StoreOk (S : Ctx) (μ : Store) : Prop :=
  μ.length = S.length ∧
  ∀ (l : Nat) (o : Obj) (T : Ty), nth? μ l = some o → lookup S l = some T → ObjOk S o T

theorem storeOk_empty : StoreOk [] [] :=
  ⟨rfl, fun _ _ _ h _ => (nth?_nil h).elim⟩

theorem CellsOk.weaken {S : Ctx} {cs : Cells} {Ts : List Ty} (h : CellsOk S cs Ts) (X : Ctx) :
    CellsOk (S ++ X) cs Ts := by
  induction h with
  | nil => exact .nil
  | unwritten _ ih => exact .unwritten ih
  | written hv ht _ ih => exact .written hv (ht.weakenStore X) ih

theorem CellsOk.length {S : Ctx} {cs : Cells} {Ts : List Ty} (h : CellsOk S cs Ts) :
    cs.length = Ts.length := by
  induction h with
  | nil => rfl
  | unwritten _ ih => simp [ih]
  | written _ _ _ ih => simp [ih]

theorem CellsOk.blank {S : Ctx} {cs : Cells} {Ts : List Ty} (h : CellsOk S cs Ts) :
    CellsOk S (blank cs) Ts := by
  induction h with
  | nil => exact .nil
  | unwritten _ ih => exact .unwritten ih
  | written _ _ _ ih => exact .unwritten ih

/-- The first cell and the rest. -/
theorem CellsOk.cons_inv {S : Ctx} {cs : Cells} {T : Ty} {Ts : List Ty}
    (h : CellsOk S cs (T :: Ts)) :
    ∃ c cs', cs = c :: cs' ∧ CellsOk S [c] [T] ∧ CellsOk S cs' Ts := by
  cases h with
  | unwritten h => exact ⟨_, _, rfl, .unwritten .nil, h⟩
  | written hv ht h => exact ⟨_, _, rfl, .written hv ht .nil, h⟩

theorem CellsOk.one {S : Ctx} {v : Term} {T : Ty} (h : CellsOk S [some v] [T]) :
    Value v ∧ HasType S [] v T := by
  cases h with
  | written hv ht _ => exact ⟨hv, ht⟩

theorem CellsOk.cons {S : Ctx} {c : Option Term} {cs : Cells} {T : Ty} {Ts : List Ty}
    (h1 : CellsOk S [c] [T]) (h2 : CellsOk S cs Ts) : CellsOk S (c :: cs) (T :: Ts) := by
  cases h1 with
  | unwritten _ => exact .unwritten h2
  | written hv ht _ => exact .written hv ht h2

/-- The cell at the position of a type. -/
theorem CellsOk.cell {S : Ctx} {cs : Cells} {Ts : List Ty} (h : CellsOk S cs Ts) :
    ∀ {k : Nat} {T : Ty}, nth? Ts k = some T → ∃ c, nth? cs k = some c ∧ CellsOk S [c] [T] := by
  induction h with
  | nil => intro k T hk; exact (nth?_nil hk).elim
  | unwritten _ ih =>
    intro k T hk
    cases k with
    | zero => cases hk; exact ⟨_, rfl, .unwritten .nil⟩
    | succ k => exact ih hk
  | written hv ht _ ih =>
    intro k T hk
    cases k with
    | zero => cases hk; exact ⟨_, rfl, .written hv ht .nil⟩
    | succ k => exact ih hk

/-- A cell that has been written holds a value of the type at its position. -/
theorem CellsOk.nth {S : Ctx} {cs : Cells} {Ts : List Ty} (h : CellsOk S cs Ts) :
    ∀ {k : Nat} {v : Term}, nth? cs k = some (some v) →
      ∃ T, nth? Ts k = some T ∧ Value v ∧ HasType S [] v T := by
  induction h with
  | nil => intro k v hk; exact (nth?_nil hk).elim
  | unwritten _ ih =>
    intro k v hk
    cases k with
    | zero => cases hk
    | succ k => exact ih hk
  | written hv ht _ ih =>
    intro k v hk
    cases k with
    | zero => cases hk; exact ⟨_, rfl, hv, ht⟩
    | succ k => exact ih hk

/-- Replacing a cell with one that is right for the type at its position. -/
theorem CellsOk.set {S : Ctx} {cs : Cells} {Ts : List Ty} (h : CellsOk S cs Ts) :
    ∀ {k : Nat} {c : Option Term}, (∀ T, nth? Ts k = some T → CellsOk S [c] [T]) →
      CellsOk S (setNth cs k c) Ts := by
  induction h with
  | nil => intro k c _; exact .nil
  | unwritten h ih =>
    intro k c hc
    cases k with
    | zero => exact (hc _ rfl).cons h
    | succ k => exact .unwritten (ih hc)
  | written hv ht h ih =>
    intro k c hc
    cases k with
    | zero => exact (hc _ rfl).cons h
    | succ k => exact .written hv ht (ih hc)

/-- A cell for each member of a row, none of them written. -/
theorem CellsOk.blank_row (S : Ctx) : ∀ (R : Ty),
    CellsOk S (List.replicate R.labels.length none) R.tys
  | .rowCons _ _ r => .unwritten (CellsOk.blank_row S r)
  | .rowNil => .nil
  | .prim _ => .nil | .fn _ _ => .nil | .var _ => .nil | .record _ => .nil
  | .variant _ => .nil | .arr _ => .nil | .farr _ _ => .nil | .mu _ => .nil | .ex _ => .nil
  | .ptr _ => .nil

theorem CellsOk.replicate_zero (S : Ctx) (p : Prim) :
    ∀ (n : Nat), CellsOk S (List.replicate n (some (.lit p.zero))) (List.replicate n (.prim p))
  | 0 => .nil
  | n + 1 =>
    .written .lit (by simpa [Prim.zero_prim] using (HasType.lit (S := S) (Γ := []) (c := p.zero)))
      (CellsOk.replicate_zero S p n)

theorem CellsOk.replicate_none (S : Ctx) (A : Ty) :
    ∀ (n : Nat), CellsOk S (List.replicate n none) (List.replicate n A)
  | 0 => .nil
  | n + 1 => .unwritten (CellsOk.replicate_none S A n)

theorem ObjOk.weaken {S : Ctx} {o : Obj} {T : Ty} (h : ObjOk S o T) (X : Ctx) :
    ObjOk (S ++ X) o T := by
  cases h with
  | array h hlt => exact .array (h.weaken X) hlt
  | farray hn h => exact .farray hn (h.weaken X)
  | record hl h => exact .record hl (h.weaken X)
  | variant hv ht => exact .variant hv (ht.weakenStore X)

/-- An address that has a type has the object the type says. -/
theorem StoreOk.obj {S : Ctx} {μ : Store} {l : Nat} {T : Ty} (hok : StoreOk S μ)
    (hl : lookup S l = some T) : ∃ o, nth? μ l = some o ∧ ObjOk S o T := by
  obtain ⟨o, ho⟩ := nth?_of_lt μ l (by rw [hok.1]; exact lookup_lt hl)
  exact ⟨o, ho, hok.2 _ _ _ ho hl⟩

/-- Adding an object that is what its type says. -/
theorem StoreOk.alloc {S : Ctx} {μ : Store} {o : Obj} {T : Ty} (hok : StoreOk S μ)
    (ho : ObjOk S o T) : StoreOk (S ++ [T]) (μ ++ [o]) := by
  refine ⟨by simp [hok.1], ?_⟩
  intro l o' T' hl hT
  by_cases hlt : l < μ.length
  · obtain ⟨o0, h0⟩ := nth?_of_lt μ l hlt
    have h1 := nth?_append_left μ [o] l o0 h0
    rw [h1] at hl
    cases hl
    obtain ⟨T0, hT0⟩ : ∃ T0, lookup S l = some T0 := by
      rw [lookup_eq_nth?]
      exact nth?_of_lt S l (by rw [← hok.1]; exact hlt)
    have h2 := lookup_append_left [T] hT0
    rw [h2] at hT
    cases hT
    exact (hok.2 _ _ _ h0 hT0).weaken [T]
  · have hlen := nth?_lt _ _ _ hl
    have hl' : l = μ.length := by
      simp at hlen
      omega
    subst hl'
    rw [nth?_append_length] at hl
    cases hl
    rw [hok.1, lookup_append_length] at hT
    cases hT
    exact ho.weaken [T]

/-- Replacing an object with one of the same type. -/
theorem StoreOk.set {S : Ctx} {μ : Store} {l : Nat} {o : Obj} {T : Ty} (hok : StoreOk S μ)
    (hT : lookup S l = some T) (ho : ObjOk S o T) : StoreOk S (setNth μ l o) := by
  refine ⟨by rw [length_setNth]; exact hok.1, ?_⟩
  intro l' o' T' hl' hT'
  rcases nth?_setNth μ l _ l' o' hl' with ⟨h1, h2⟩ | hold
  · subst h1
    subst h2
    rw [hT] at hT'
    cases hT'
    exact ho
  · exact hok.2 _ _ _ hold hT'

/-- Replacing a cell of an object with one that is right for its position. -/
theorem StoreOk.setCell {S : Ctx} {μ : Store} {l k : Nat} {c : Option Term} {T : Ty}
    (hok : StoreOk S μ) (hT : lookup S l = some T)
    (h : ∀ o, ObjOk S o T → ObjOk S (o.setCell k c) T) :
    StoreOk S (_root_.HobbesCore.setCell μ l k c) := by
  obtain ⟨o, ho, hobj⟩ := hok.obj hT
  have : _root_.HobbesCore.setCell μ l k c = setNth μ l (o.setCell k c) := by
    simp [_root_.HobbesCore.setCell, ho]
  rw [this]
  exact hok.set hT (h o hobj)

/-- What the address of an array in the store has for a type. -/
theorem StoreOk.arrAt {S : Ctx} {μ : Store} {l : Nat} {cs : Cells} {T : Ty} (hok : StoreOk S μ)
    (hl : nth? μ l = some (.array cs)) (ht : HasType S [] (.loc l) T) :
    ∃ A, T = .arr A ∧ lookup S l = some (.arr A) ∧
      CellsOk S cs (List.replicate cs.length A) := by
  cases ht with
  | locArr h =>
    cases hok.2 _ _ _ hl h with
    | array hcs => exact ⟨_, rfl, h, hcs⟩
  | locFarr h => cases hok.2 _ _ _ hl h
  | locRec h => cases hok.2 _ _ _ hl h
  | locVar h _ => cases hok.2 _ _ _ hl h

/-- What the address of a fixed-length array in the store has for a type. -/
theorem StoreOk.farrAt {S : Ctx} {μ : Store} {l : Nat} {cs : Cells} {T : Ty} (hok : StoreOk S μ)
    (hl : nth? μ l = some (.farray cs)) (ht : HasType S [] (.loc l) T) :
    ∃ A, T = .farr A cs.length ∧ lookup S l = some (.farr A cs.length) ∧
      CellsOk S cs (List.replicate cs.length A) := by
  cases ht with
  | locArr h => cases hok.2 _ _ _ hl h
  | locFarr h =>
    cases hok.2 _ _ _ hl h with
    | farray hn hcs => subst hn; exact ⟨_, rfl, h, hcs⟩
  | locRec h => cases hok.2 _ _ _ hl h
  | locVar h _ => cases hok.2 _ _ _ hl h

/-- What the address of a record in the store has for a type. -/
theorem StoreOk.recAt {S : Ctx} {μ : Store} {l : Nat} {ls : List String} {cs : Cells} {T : Ty}
    (hok : StoreOk S μ) (hl : nth? μ l = some (.record ls cs))
    (ht : HasType S [] (.loc l) T) :
    ∃ R, T = .record R ∧ lookup S l = some (.record R) ∧ ls = R.labels ∧
      CellsOk S cs R.tys := by
  cases ht with
  | locArr h => cases hok.2 _ _ _ hl h
  | locFarr h => cases hok.2 _ _ _ hl h
  | locRec h =>
    cases hok.2 _ _ _ hl h with
    | record hls hcs => exact ⟨_, rfl, h, hls, hcs⟩
  | locVar h _ => cases hok.2 _ _ _ hl h

/-- What the address of a variant in the store has for a type. -/
theorem StoreOk.varAt {S : Ctx} {μ : Store} {p : Nat} {l : String} {v : Term} {T : Ty}
    (hok : StoreOk S μ) (hp : nth? μ p = some (.variant l v))
    (ht : HasType S [] (.loc p) T) :
    ∃ R A, T = .variant R ∧ lookup S p = some (.variant (.rowCons l A .rowNil)) ∧
      R.field? l = some A ∧ Value v ∧ HasType S [] v A := by
  cases ht with
  | locArr h => cases hok.2 _ _ _ hp h
  | locFarr h => cases hok.2 _ _ _ hp h
  | locRec h => cases hok.2 _ _ _ hp h
  | locVar h hf =>
    cases hok.2 _ _ _ hp h with
    | variant hv hvt => exact ⟨_, _, rfl, h, hf, hv, hvt⟩

/-! ## A record from a later member on -/

theorem tupLabels_length (n : Nat) : (tupLabels n).length = n := by simp [tupLabels]

theorem tailLabels_length (ls : List String) : (tailLabels ls).length = ls.length - 1 := by
  unfold tailLabels
  split
  · exact tupLabels_length _
  · simp

theorem Ty.labels_relabel (R : Ty) :
    ∀ (ls : List String), ls.length = R.labels.length → (R.relabel ls).labels = ls := by
  induction R with
  | rowCons l t r _ ih =>
    intro ls h
    cases ls with
    | nil => simp [Ty.labels] at h
    | cons l' ls =>
      show l' :: (r.relabel ls).labels = _
      rw [ih ls (by simpa [Ty.labels] using h)]
  | _ =>
    intro ls h
    cases ls with
    | nil => rfl
    | cons _ _ => simp [Ty.labels] at h

theorem Ty.tys_relabel (R : Ty) : ∀ (ls : List String), (R.relabel ls).tys = R.tys := by
  induction R with
  | rowCons l t r _ ih =>
    intro ls
    cases ls with
    | nil => rfl
    | cons l' ls =>
      show t :: (r.relabel ls).tys = t :: r.tys
      rw [ih ls]
  | _ => intro ls; cases ls <;> rfl

theorem Ty.labels_tailRow (R : Ty) : R.tailRow.labels = tailLabels R.labels := by
  cases R with
  | rowCons l t r =>
    exact Ty.labels_relabel r _ (by rw [tailLabels_length]; simp)
  | _ => simp [Ty.tailRow, Ty.labels, tailLabels]

theorem Ty.tys_tailRow (R : Ty) : R.tailRow.tys = R.tys.tail := by
  cases R with
  | rowCons l t r => exact Ty.tys_relabel r _
  | _ => rfl

theorem Ty.labels_dropRow : ∀ (k : Nat) (R : Ty), (R.dropRow k).labels = viewLabels R.labels k
  | 0, _ => rfl
  | k + 1, R => by
    show (R.dropRow k).tailRow.labels = tailLabels (viewLabels R.labels k)
    rw [Ty.labels_tailRow, Ty.labels_dropRow k R]

theorem Ty.tys_dropRow : ∀ (k : Nat) (R : Ty), (R.dropRow k).tys = R.tys.drop k
  | 0, _ => rfl
  | k + 1, R => by
    show (R.dropRow k).tailRow.tys = _
    rw [Ty.tys_tailRow, Ty.tys_dropRow k R, List.tail_drop]

theorem nth?_drop {α : Type} : ∀ (xs : List α) (k j : Nat), nth? (xs.drop k) j = nth? xs (j + k)
  | _, 0, _ => rfl
  | [], _ + 1, _ => rfl
  | _ :: xs, k + 1, j => nth?_drop xs k j

theorem CellsOk.drop {S : Ctx} {cs : Cells} {Ts : List Ty} (h : CellsOk S cs Ts) :
    ∀ (k : Nat), CellsOk S (cs.drop k) (Ts.drop k) := by
  induction h with
  | nil => intro k; cases k <;> exact .nil
  | unwritten h ih => intro k; cases k with
    | zero => exact .unwritten h
    | succ k => exact ih k
  | written hv ht h ih => intro k; cases k with
    | zero => exact .written hv ht h
    | succ k => exact ih k

/-- The first cells of a row of cells are right for the first of the types. -/
theorem CellsOk.take {S : Ctx} {cs : Cells} {Ts : List Ty} (h : CellsOk S cs Ts) :
    ∀ (k : Nat), CellsOk S (cs.take k) (Ts.take k) := by
  induction h with
  | nil => intro k; cases k <;> exact .nil
  | unwritten h ih => intro k; cases k with
    | zero => exact .nil
    | succ k => exact .unwritten (ih k)
  | written hv ht h ih => intro k; cases k with
    | zero => exact .nil
    | succ k => exact .written hv ht (ih k)

/-- The first cells of a row of cells, and then cells for the rest of the types. -/
theorem CellsOk.take_append {S : Ctx} {cs : Cells} {Ts : List Ty} (h : CellsOk S cs Ts) :
    ∀ (j : Nat) {cs1 : Cells}, CellsOk S cs1 (Ts.drop j) → CellsOk S (cs.take j ++ cs1) Ts := by
  induction h with
  | nil => intro j cs1 h1; cases j <;> exact h1
  | unwritten h ih => intro j cs1 h1; cases j with
    | zero => exact h1
    | succ j => exact .unwritten (ih j h1)
  | written hv ht h ih => intro j cs1 h1; cases j with
    | zero => exact h1
    | succ j => exact .written hv ht (ih j h1)

/-- The members a reference to a record is to are the members its type has. -/
theorem CellsOk.dropRow {S : Ctx} {cs : Cells} {R0 : Ty} (h : CellsOk S cs R0.tys) (k : Nat) :
    CellsOk S (cs.drop k) (R0.dropRow k).tys := by
  rw [Ty.tys_dropRow]; exact h.drop k

/-- What a reference to a record in the store has for a type. -/
theorem StoreOk.refAt {S : Ctx} {μ : Store} {v : Term} {l k : Nat} (hr : RecRef v l k) :
    ∀ {ls : List String} {cs : Cells} {T : Ty}, StoreOk S μ → nth? μ l = some (.record ls cs) →
      HasType S [] v T →
      ∃ R0, T = .record (R0.dropRow k) ∧ lookup S l = some (.record R0) ∧ ls = R0.labels ∧
        CellsOk S cs R0.tys := by
  induction hr with
  | loc =>
    intro ls cs T hok hl ht
    obtain ⟨R, rfl, h, hls, hcs⟩ := hok.recAt hl ht
    exact ⟨R, rfl, h, hls, hcs⟩
  | @tail v a k _ ih =>
    intro ls cs T hok hl ht
    cases ht with
    | rtail _ he =>
      obtain ⟨R0, hT, h, hls, hcs⟩ := ih hok hl he
      exact ⟨R0, by rw [Ty.dropRow_succ k R0 (Ty.record.inj hT).symm], h, hls, hcs⟩

/-- A member of a record's type from member `k` on is a member of the record. -/
theorem Ty.field?_drop_idx (R0 : Ty) (k : Nat) {l : String} {A : Ty}
    (h : (R0.dropRow k).field? l = some A) :
    ∃ j, idx? (viewLabels R0.labels k) l = some j ∧ nth? R0.tys (j + k) = some A := by
  obtain ⟨j, hj, hn⟩ := Ty.field?_idx _ h
  rw [Ty.labels_dropRow] at hj
  rw [Ty.tys_dropRow, nth?_drop] at hn
  exact ⟨j, hj, hn⟩

/-! ## Storing a value keeps the store what its typing says -/

/--
Storing values of the cells' types leaves cells of those types. The store
typing may grow, by the types of the copies that were made.
-/
theorem CopyAll.typed {μ μ' : Store} {ds ss rs : Cells} (h : CopyAll μ ds ss μ' rs) :
    ∀ {S : Ctx} {Ts : List Ty}, StoreOk S μ → CellsOk S ds Ts → CellsOk S ss Ts →
      ∃ X, StoreOk (S ++ X) μ' ∧ CellsOk (S ++ X) rs Ts := by
  induction h with
  | nil =>
    intro S Ts hok _ hss
    cases hss
    exact ⟨[], by rw [List.append_nil]; exact hok, .nil⟩
  | unwritten _ ih =>
    intro S Ts hok hds hss
    cases hss with
    | unwritten hss =>
      obtain ⟨_, _, hd, _, hds'⟩ := hds.cons_inv
      cases hd
      obtain ⟨X, hok', hrs⟩ := ih hok hds' hss
      exact ⟨X, hok', .unwritten hrs⟩
  | shared _ _ ih =>
    intro S Ts hok hds hss
    cases hss with
    | written hv ht hss =>
      obtain ⟨_, _, hd, _, hds'⟩ := hds.cons_inv
      cases hd
      obtain ⟨X, hok', hrs⟩ := ih hok hds' hss
      exact ⟨X, hok', .written hv (ht.weakenStore X) hrs⟩
  | @recNew μ μ1 μ' v s k ls cs cs1 ds ss rs hr hs _ _ ih1 ih2 =>
    intro S Ts hok hds hss
    cases hss with
    | written hv ht hss =>
      obtain ⟨_, _, hd, _, hds'⟩ := hds.cons_inv
      cases hd
      obtain ⟨R0, rfl, _, hls, hcs⟩ := hok.refAt hr hs ht
      have hcsk := hcs.dropRow k
      obtain ⟨X1, hok1, hcs1⟩ := ih1 hok hcsk.blank hcsk
      have hlk : viewLabels ls k = (R0.dropRow k).labels := by rw [Ty.labels_dropRow, hls]
      have hok1' := hok1.alloc (.record hlk hcs1)
      obtain ⟨X2, hok2, hrs⟩ :=
        ih2 hok1' ((hds'.weaken X1).weaken [_]) ((hss.weaken X1).weaken [_])
      refine ⟨X1 ++ ([.record (R0.dropRow k)] ++ X2), ?_, ?_⟩
      · rw [← List.append_assoc, ← List.append_assoc]
        exact hok2
      · rw [← List.append_assoc, ← List.append_assoc]
        refine .written .loc (.locRec (lookup_append_left X2 ?_)) hrs
        rw [hok1.1]
        exact lookup_append_length _ _
  | @recInto μ μ1 μ' v d s k c j ls ls0 cs cs0 cs1 ds ss rs hr hrd hs hc _ _ ih1 ih2 =>
    intro S Ts hok hds hss
    cases hss with
    | written hv ht hss =>
      obtain ⟨_, _, hd, hd1, hds'⟩ := hds.cons_inv
      cases hd
      obtain ⟨R0, rfl, _, hls, hcs⟩ := hok.refAt hr hs ht
      obtain ⟨Rc, hRc, hlc, hlsc, hcs0⟩ := hok.refAt hrd hc hd1.one.2
      have hRc' : R0.dropRow k = Rc.dropRow j := Ty.record.inj hRc
      have hcsk := hcs.dropRow k
      have hcs0j := hcs0.dropRow j
      rw [← hRc'] at hcs0j
      obtain ⟨X1, hok1, hcs1⟩ := ih1 hok hcs0j hcsk
      have hcs1' : CellsOk (S ++ X1) cs1 (Rc.tys.drop j) := by
        rw [← Ty.tys_dropRow, ← hRc']; exact hcs1
      have hok1' := hok1.set (lookup_append_left X1 hlc)
        (.record hlsc ((hcs0.weaken X1).take_append j hcs1'))
      obtain ⟨X2, hok2, hrs⟩ := ih2 hok1' (hds'.weaken X1) (hss.weaken X1)
      refine ⟨X1 ++ X2, ?_, ?_⟩
      · rw [← List.append_assoc]
        exact hok2
      · rw [← List.append_assoc]
        exact .written hd1.one.1 ((hd1.one.2.weakenStore X1).weakenStore X2) hrs
  | @farrNew μ μ1 μ' s cs cs1 ds ss rs hs _ _ ih1 ih2 =>
    intro S Ts hok hds hss
    cases hss with
    | written hv ht hss =>
      obtain ⟨_, _, hd, _, hds'⟩ := hds.cons_inv
      cases hd
      obtain ⟨A, rfl, _, hcs⟩ := hok.farrAt hs ht
      obtain ⟨X1, hok1, hcs1⟩ := ih1 hok hcs.blank hcs
      have hok1' := hok1.alloc (.farray (by simpa using hcs1.length) hcs1)
      obtain ⟨X2, hok2, hrs⟩ :=
        ih2 hok1' ((hds'.weaken X1).weaken [_]) ((hss.weaken X1).weaken [_])
      refine ⟨X1 ++ ([.farr A cs.length] ++ X2), ?_, ?_⟩
      · rw [← List.append_assoc, ← List.append_assoc]
        exact hok2
      · rw [← List.append_assoc, ← List.append_assoc]
        refine .written .loc (.locFarr (lookup_append_left X2 ?_)) hrs
        rw [hok1.1]
        exact lookup_append_length _ _
  | @farrInto μ μ1 μ' s c cs cs0 cs1 ds ss rs hs hc _ _ ih1 ih2 =>
    intro S Ts hok hds hss
    cases hss with
    | written hv ht hss =>
      obtain ⟨_, _, hd, hd1, hds'⟩ := hds.cons_inv
      cases hd
      obtain ⟨A, rfl, _, hcs⟩ := hok.farrAt hs ht
      obtain ⟨A0, hA0, hlc, hcs0⟩ := hok.farrAt hc hd1.one.2
      injection hA0 with hA hn
      subst hA
      rw [← hn] at hcs0 hlc
      obtain ⟨X1, hok1, hcs1⟩ := ih1 hok hcs0 hcs
      have hok1' := hok1.set (lookup_append_left X1 hlc)
        (.farray (by simpa using hcs1.length) hcs1)
      obtain ⟨X2, hok2, hrs⟩ := ih2 hok1' (hds'.weaken X1) (hss.weaken X1)
      refine ⟨X1 ++ X2, ?_, ?_⟩
      · rw [← List.append_assoc]
        exact hok2
      · rw [← List.append_assoc]
        exact .written .loc
          (.locFarr (lookup_append_left X2 (lookup_append_left X1 hlc))) hrs
  | @varNew μ μ1 μ' s l v v1 ds ss rs hs _ _ ih1 ih2 =>
    intro S Ts hok hds hss
    cases hss with
    | written hv ht hss =>
      obtain ⟨_, _, hd, _, hds'⟩ := hds.cons_inv
      cases hd
      obtain ⟨R, A, rfl, _, hf, hvv, hvt⟩ := hok.varAt hs ht
      obtain ⟨X1, hok1, hr1⟩ := ih1 hok (.unwritten .nil) (.written hvv hvt .nil)
      have hok1' := hok1.alloc (.variant (l := l) hr1.one.1 hr1.one.2)
      obtain ⟨X2, hok2, hrs⟩ :=
        ih2 hok1' ((hds'.weaken X1).weaken [_]) ((hss.weaken X1).weaken [_])
      refine ⟨X1 ++ ([.variant (.rowCons l A .rowNil)] ++ X2), ?_, ?_⟩
      · rw [← List.append_assoc, ← List.append_assoc]
        exact hok2
      · rw [← List.append_assoc, ← List.append_assoc]
        refine .written .loc (.locVar (lookup_append_left X2 ?_) hf) hrs
        rw [hok1.1]
        exact lookup_append_length _ _
  | @varInto μ μ1 μ' s c l v v0 v1 ds ss rs hs hc _ _ ih1 ih2 =>
    intro S Ts hok hds hss
    cases hss with
    | written hv ht hss =>
      obtain ⟨_, _, hd, hd1, hds'⟩ := hds.cons_inv
      cases hd
      obtain ⟨R, A, rfl, _, hf, hvv, hvt⟩ := hok.varAt hs ht
      obtain ⟨R0, A0, hR0, hlc, hf0, hvv0, hvt0⟩ := hok.varAt hc hd1.one.2
      cases hR0
      rw [hf] at hf0
      cases hf0
      obtain ⟨X1, hok1, hr1⟩ := ih1 hok (.written hvv0 hvt0 .nil) (.written hvv hvt .nil)
      have hok1' := hok1.set (lookup_append_left X1 hlc) (.variant (l := l) hr1.one.1 hr1.one.2)
      obtain ⟨X2, hok2, hrs⟩ := ih2 hok1' (hds'.weaken X1) (hss.weaken X1)
      refine ⟨X1 ++ X2, ?_, ?_⟩
      · rw [← List.append_assoc]
        exact hok2
      · rw [← List.append_assoc]
        exact .written .loc
          (.locVar (lookup_append_left X2 (lookup_append_left X1 hlc)) hf) hrs
  | @varOver μ μ1 μ' s c l l0 v v0 v1 ds ss rs hs _ _ _ _ ih1 ih2 =>
    intro S Ts hok hds hss
    cases hss with
    | written hv ht hss =>
      obtain ⟨_, _, hd, _, hds'⟩ := hds.cons_inv
      cases hd
      obtain ⟨R, A, rfl, _, hf, hvv, hvt⟩ := hok.varAt hs ht
      obtain ⟨X1, hok1, hr1⟩ := ih1 hok (.unwritten .nil) (.written hvv hvt .nil)
      have hok1' := hok1.alloc (.variant (l := l) hr1.one.1 hr1.one.2)
      obtain ⟨X2, hok2, hrs⟩ :=
        ih2 hok1' ((hds'.weaken X1).weaken [_]) ((hss.weaken X1).weaken [_])
      refine ⟨X1 ++ ([.variant (.rowCons l A .rowNil)] ++ X2), ?_, ?_⟩
      · rw [← List.append_assoc, ← List.append_assoc]
        exact hok2
      · rw [← List.append_assoc, ← List.append_assoc]
        refine .written .loc (.locVar (lookup_append_left X2 ?_) hf) hrs
        rw [hok1.1]
        exact lookup_append_length _ _

/-- Storing one value and then the rest is storing them all. -/
theorem CopyAll.cons {μ μ1 μ' : Store} {d s r : Option Term} {ds ss rs : Cells}
    (h1 : CopyAll μ [d] [s] μ1 [r]) (h2 : CopyAll μ1 ds ss μ' rs) :
    CopyAll μ (d :: ds) (s :: ss) μ' (r :: rs) := by
  cases h1 with
  | unwritten h => cases h; exact .unwritten h2
  | shared hsh h => cases h; exact .shared hsh h2
  | recNew hr hs hc h => cases h; exact .recNew hr hs hc h2
  | recInto hr hd hs hc hcp h => cases h; exact .recInto hr hd hs hc hcp h2
  | farrNew hs hc h => cases h; exact .farrNew hs hc h2
  | farrInto hs hc hcp h => cases h; exact .farrInto hs hc hcp h2
  | varNew hs hc h => cases h; exact .varNew hs hc h2
  | varInto hs hc hcp h => cases h; exact .varInto hs hc hcp h2
  | varOver hs hc hne hcp h => cases h; exact .varOver hs hc hne hcp h2

/-- What is stored for a value is a value. -/
theorem CopyAll.some_out {μ μ' : Store} {d : Option Term} {v : Term} {rs : Cells}
    (h : CopyAll μ [d] [some v] μ' rs) : ∃ v', rs = [some v'] := by
  cases h with
  | shared _ h => cases h; exact ⟨_, rfl⟩
  | recNew _ _ _ h => cases h; exact ⟨_, rfl⟩
  | recInto _ _ _ _ _ h => cases h; exact ⟨_, rfl⟩
  | farrNew _ _ h => cases h; exact ⟨_, rfl⟩
  | farrInto _ _ _ h => cases h; exact ⟨_, rfl⟩
  | varNew _ _ h => cases h; exact ⟨_, rfl⟩
  | varInto _ _ _ h => cases h; exact ⟨_, rfl⟩
  | varOver _ _ _ _ h => cases h; exact ⟨_, rfl⟩

/-- A reference to a record can be stored in a cell of its type. -/
theorem copyRec_total (n : Nat)
    (ih : ∀ {S : Ctx} {μ : Store} {ds ss : Cells} {Ts : List Ty}, sizes Ts ≤ n →
      StoreOk S μ → CellsOk S ds Ts → CellsOk S ss Ts → ∃ μ' rs, CopyAll μ ds ss μ' rs)
    {S : Ctx} {μ : Store} {d : Option Term} {v : Term} {R : Ty}
    (hn : (Ty.record R).size ≤ n + 1) (hok : StoreOk S μ) (hd : CellsOk S [d] [.record R])
    (hv : Value v) (ht : HasType S [] v (.record R)) :
    ∃ μ' r, CopyAll μ [d] [some v] μ' [r] := by
  obtain ⟨s, k, R0, hr, hl, hR⟩ := canon_rec hv ht
  obtain ⟨o, ho, hobj⟩ := hok.obj hl
  cases hobj with
  | @record ls cs _ hls hcs =>
    have hsz : sizes R.tys ≤ n := by
      have := Ty.sizes_tys R
      simp [Ty.size] at hn
      omega
    have hcsk : CellsOk S (cs.drop k) R.tys := by rw [hR]; exact hcs.dropRow k
    cases hd with
    | unwritten _ =>
      obtain ⟨μ1, cs1, h1⟩ := ih hsz hok hcsk.blank hcsk
      exact ⟨_, _, .recNew hr ho h1 .nil⟩
    | written hdv hdt _ =>
      obtain ⟨c, j, Rc, hrc, hlc, hRc⟩ := canon_rec hdv hdt
      obtain ⟨o0, ho0, hobj0⟩ := hok.obj hlc
      cases hobj0 with
      | @record ls0 cs0 _ _ hcs0 =>
        have hcs0j : CellsOk S (cs0.drop j) R.tys := by rw [hRc]; exact hcs0.dropRow j
        obtain ⟨μ1, cs1, h1⟩ := ih hsz hok hcs0j hcsk
        exact ⟨_, _, .recInto hr hrc ho ho0 h1 .nil⟩

/-- A value of a cell's type can be stored in the cell. -/
theorem copyOne_total (n : Nat)
    (ih : ∀ {S : Ctx} {μ : Store} {ds ss : Cells} {Ts : List Ty}, sizes Ts ≤ n →
      StoreOk S μ → CellsOk S ds Ts → CellsOk S ss Ts → ∃ μ' rs, CopyAll μ ds ss μ' rs)
    {S : Ctx} {μ : Store} {d : Option Term} {v : Term} {T : Ty} (hn : T.size ≤ n + 1)
    (hok : StoreOk S μ) (hd : CellsOk S [d] [T]) (hv : Value v) (ht : HasType S [] v T) :
    ∃ μ' r, CopyAll μ [d] [some v] μ' [r] := by
  cases hv with
  | lit => exact ⟨_, _, .shared .lit .nil⟩
  | lam => exact ⟨_, _, .shared .lam .nil⟩
  | fixfn => exact ⟨_, _, .shared .fixfn .nil⟩
  | roll _ => exact ⟨_, _, .shared .roll .nil⟩
  | pack _ => exact ⟨_, _, .shared .pack .nil⟩
  | rtail hv' =>
    cases ht with
    | rtail hr he => exact copyRec_total n @ih hn hok hd (.rtail hv') (.rtail hr he)
  | @loc s =>
    cases ht with
    | locArr hl =>
      obtain ⟨o, ho, hobj⟩ := hok.obj hl
      cases hobj with
      | array _ => exact ⟨_, _, .shared (.arr ho) .nil⟩
    | @locFarr _ _ _ A m hl =>
      obtain ⟨o, ho, hobj⟩ := hok.obj hl
      cases hobj with
      | @farray cs _ _ hm hcs =>
        have hsz : sizes (List.replicate m A) ≤ n := by
          rw [sizes_replicate]
          simp [Ty.size] at hn
          omega
        cases hd with
        | unwritten _ =>
          obtain ⟨μ1, cs1, h1⟩ := ih hsz hok hcs.blank hcs
          exact ⟨_, _, .farrNew ho h1 .nil⟩
        | written hdv hdt _ =>
          obtain ⟨c, rfl, hlc⟩ := canon_farr hdv hdt
          obtain ⟨o0, ho0, hobj0⟩ := hok.obj hlc
          cases hobj0 with
          | farray _ hcs0 =>
            obtain ⟨μ1, cs1, h1⟩ := ih hsz hok hcs0 hcs
            exact ⟨_, _, .farrInto ho ho0 h1 .nil⟩
    | @locRec _ _ _ R hl => exact copyRec_total n @ih hn hok hd .loc (.locRec hl)
    | @locVar _ _ _ l A R hl hf =>
      obtain ⟨o, ho, hobj⟩ := hok.obj hl
      cases hobj with
      | variant hvv hvt =>
        have hsz : sizes [A] ≤ n := by
          have := Ty.field?_size R hf
          simp [Ty.size] at hn
          simp [sizes]
          omega
        cases hd with
        | unwritten _ =>
          obtain ⟨μ1, rs1, h1⟩ := ih hsz hok (.unwritten .nil) (.written hvv hvt .nil)
          obtain ⟨v1, rfl⟩ := h1.some_out
          exact ⟨_, _, .varNew ho h1 .nil⟩
        | written hdv hdt _ =>
          obtain ⟨c, l0, A0, rfl, hlc, hf0⟩ := canon_var hdv hdt
          obtain ⟨o0, ho0, hobj0⟩ := hok.obj hlc
          cases hobj0 with
          | variant hvv0 hvt0 =>
            by_cases hl0 : l0 = l
            · subst hl0
              rw [hf] at hf0
              cases hf0
              obtain ⟨μ1, rs1, h1⟩ :=
                ih hsz hok (.written hvv0 hvt0 .nil) (.written hvv hvt .nil)
              obtain ⟨v1, rfl⟩ := h1.some_out
              exact ⟨_, _, .varInto ho ho0 h1 .nil⟩
            · obtain ⟨μ1, rs1, h1⟩ := ih hsz hok (.unwritten .nil) (.written hvv hvt .nil)
              obtain ⟨v1, rfl⟩ := h1.some_out
              exact ⟨_, _, .varOver ho ho0 hl0 h1 .nil⟩

/--
Values of the cells' types can be stored in the cells: a copy goes no deeper
than the types do.
-/
theorem copyAll_total : ∀ (n : Nat) {S : Ctx} {μ : Store} {ds ss : Cells} {Ts : List Ty},
    sizes Ts ≤ n → StoreOk S μ → CellsOk S ds Ts → CellsOk S ss Ts →
    ∃ μ' rs, CopyAll μ ds ss μ' rs := by
  intro n
  induction n with
  | zero =>
    intro S μ ds ss Ts hn hok hds hss
    cases hss with
    | nil => cases hds; exact ⟨_, _, .nil⟩
    | unwritten _ => simp [sizes] at hn
    | written _ _ _ => simp [sizes] at hn
  | succ n ih =>
    intro S μ ds ss Ts
    induction ss generalizing S μ ds Ts with
    | nil =>
      intro hn hok hds hss
      cases hss
      cases hds
      exact ⟨_, _, .nil⟩
    | cons s ss ihs =>
      intro hn hok hds hss
      cases hss with
      | unwritten hss =>
        obtain ⟨_, _, rfl, _, hds⟩ := hds.cons_inv
        obtain ⟨_, _, h⟩ := ihs (by simp [sizes] at hn; omega) hok hds hss
        exact ⟨_, _, .unwritten h⟩
      | written hv ht hss =>
        obtain ⟨_, _, rfl, hd1, hds⟩ := hds.cons_inv
        obtain ⟨μ1, r, h1⟩ :=
          copyOne_total n ih (by simp [sizes] at hn; omega) hok hd1 hv ht
        obtain ⟨X, hok1, _⟩ := h1.typed hok hd1 (.written hv ht .nil)
        obtain ⟨_, _, h2⟩ :=
          ihs (by simp [sizes] at hn; omega) hok1 (hds.weaken X) (hss.weaken X)
        exact ⟨_, _, h1.cons h2⟩

/-- A value of a cell's type can be stored in the cell. -/
theorem copy_total {S : Ctx} {μ : Store} {d : Option Term} {v : Term} {T : Ty}
    (hok : StoreOk S μ) (hd : CellsOk S [d] [T]) (hv : Value v) (ht : HasType S [] v T) :
    ∃ μ' v', CopyAll μ [d] [some v] μ' [some v'] := by
  obtain ⟨_, _, h⟩ := copyAll_total (sizes [T]) (Nat.le_refl _) hok hd (.written hv ht .nil)
  obtain ⟨_, rfl⟩ := h.some_out
  exact ⟨_, _, h⟩

/-- A cell of an array is right for the array's element type. -/
theorem CellsOk.cell_replicate {S : Ctx} {cs : Cells} {A : Ty} {k : Nat} {d : Option Term}
    (h : CellsOk S cs (List.replicate cs.length A)) (hd : nth? cs k = some d) :
    CellsOk S [d] [A] := by
  obtain ⟨T, hT⟩ := nth?_of_lt (List.replicate cs.length A) k
    (by simpa using nth?_lt _ _ _ hd)
  obtain ⟨d', hd', hok⟩ := h.cell hT
  rw [hd] at hd'
  cases hd'
  rw [nth?_replicate _ _ _ _ hT] at hok
  exact hok

/-- A written cell of an array holds a value of the array's element type. -/
theorem CellsOk.nth_replicate {S : Ctx} {cs : Cells} {A : Ty} {k : Nat} {v : Term}
    (h : CellsOk S cs (List.replicate cs.length A)) (hk : nth? cs k = some (some v)) :
    Value v ∧ HasType S [] v A :=
  (h.cell_replicate hk).one

/-- An address of array type has an array. -/
theorem StoreOk.arr {S : Ctx} {μ : Store} {l : Nat} {A : Ty} (hok : StoreOk S μ)
    (hl : lookup S l = some (.arr A)) :
    ∃ cs, nth? μ l = some (.array cs) ∧ CellsOk S cs (List.replicate cs.length A) := by
  obtain ⟨o, ho, hobj⟩ := hok.obj hl
  cases hobj with
  | array h => exact ⟨_, ho, h⟩

/-- An array of the store has a length that is a `long`. -/
theorem StoreOk.arr_lt {S : Ctx} {μ : Store} {l : Nat} {cs : Cells} (hok : StoreOk S μ)
    (hl : nth? μ l = some (.array cs)) : cs.length < 2 ^ 63 := by
  obtain ⟨T, hT⟩ : ∃ T, lookup S l = some T := by
    rw [lookup_eq_nth?]; exact nth?_of_lt S l (by rw [← hok.1]; exact nth?_lt _ _ _ hl)
  cases hok.2 _ _ _ hl hT with
  | array _ hlt => exact hlt

/-- An address of fixed-length array type has one, of that length. -/
theorem StoreOk.farr {S : Ctx} {μ : Store} {l : Nat} {A : Ty} {n : Nat} (hok : StoreOk S μ)
    (hl : lookup S l = some (.farr A n)) :
    ∃ cs, nth? μ l = some (.farray cs) ∧ cs.length = n ∧
      CellsOk S cs (List.replicate cs.length A) := by
  obtain ⟨o, ho, hobj⟩ := hok.obj hl
  cases hobj with
  | farray hn h => subst hn; exact ⟨_, ho, rfl, h⟩

/-- An address of record type has a record. -/
theorem StoreOk.rcd {S : Ctx} {μ : Store} {l : Nat} {R : Ty} (hok : StoreOk S μ)
    (hl : lookup S l = some (.record R)) :
    ∃ ls cs, nth? μ l = some (.record ls cs) ∧ ls = R.labels ∧ CellsOk S cs R.tys := by
  obtain ⟨o, ho, hobj⟩ := hok.obj hl
  cases hobj with
  | record hls h => exact ⟨_, _, ho, hls, h⟩

/-- An address of variant type has a variant. -/
theorem StoreOk.vnt {S : Ctx} {μ : Store} {p : Nat} {l : String} {A : Ty} (hok : StoreOk S μ)
    (hl : lookup S p = some (.variant (.rowCons l A .rowNil))) :
    ∃ v, nth? μ p = some (.variant l v) ∧ Value v ∧ HasType S [] v A := by
  obtain ⟨o, ho, hobj⟩ := hok.obj hl
  cases hobj with
  | variant hv ht => exact ⟨_, ho, hv, ht⟩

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
  | recNil => intro μ _ _; exact .inr (.inl ⟨_, _, .mkRecNil⟩)
  | recCons he hr ihe ihr =>
    intro μ hΓ hok
    subst hΓ
    rcases ihe μ rfl hok with hv | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · rcases ihr μ rfl hok with hvr | ⟨_, _, hs⟩ | ⟨_, hb⟩
      · obtain ⟨r, j, R0, hrr, hl, hR⟩ := canon_rec hvr hr
        obtain ⟨ls, cs, hcs, _, hcok⟩ := hok.rcd hl
        have hck := hcok.dropRow j
        rw [← hR] at hck
        obtain ⟨_, _, hc⟩ := copyAll_total _ (Nat.le_refl _) hok (.unwritten hck.blank)
          (.written hv he hck)
        exact .inr (.inl ⟨_, _, .mkRecCons hv hrr hcs hc⟩)
      · exact .inr (.inl ⟨_, _, .recConsR hv hs⟩)
      · exact .inr (.inr ⟨_, .recConsR hv hb⟩)
    · exact .inr (.inl ⟨_, _, .recConsL hs⟩)
    · exact .inr (.inr ⟨_, .recConsL hb⟩)
  | argCons he hr ihe ihr =>
    intro μ hΓ hok
    rcases ihe μ hΓ hok with hv | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · rcases ihr μ hΓ hok with hvr | ⟨_, _, hs⟩ | ⟨_, hb⟩
      · obtain ⟨r, j, R0, hrr, hl, _⟩ := canon_rec hvr hr
        obtain ⟨ls, cs, hcs, _, _⟩ := hok.rcd hl
        exact .inr (.inl ⟨_, _, .mkArgCons hv hrr hcs⟩)
      · exact .inr (.inl ⟨_, _, .argConsR hv hs⟩)
      · exact .inr (.inr ⟨_, .argConsR hv hb⟩)
    · exact .inr (.inl ⟨_, _, .argConsL hs⟩)
    · exact .inr (.inr ⟨_, .argConsL hb⟩)
  | proj he hf ihe =>
    intro μ hΓ hok
    rcases ihe μ hΓ hok with hv | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · obtain ⟨r, j, R0, hrr, hl, hR⟩ := canon_rec hv he
      obtain ⟨ls, cs, hcs, hls, hcok⟩ := hok.rcd hl
      rw [hR] at hf
      obtain ⟨k, hk, hT⟩ := Ty.field?_drop_idx R0 j hf
      obtain ⟨c, hc, _⟩ := hcok.cell hT
      rw [← hls] at hk
      cases c with
      | none => exact .inr (.inr ⟨_, .projUnwritten hrr hcs hk hc⟩)
      | some v => exact .inr (.inl ⟨_, _, .projRead hrr hcs hk hc⟩)
    · exact .inr (.inl ⟨_, _, .proj hs⟩)
    · exact .inr (.inr ⟨_, .proj hb⟩)
  | rset he hf hvt ihe ihv =>
    intro μ hΓ hok
    subst hΓ
    rcases ihe μ rfl hok with hv | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · rcases ihv μ rfl hok with hvv | ⟨_, _, hs⟩ | ⟨_, hb⟩
      · obtain ⟨r, j, R0, hrr, hl, hR⟩ := canon_rec hv he
        obtain ⟨ls, cs, hcs, hls, hcok⟩ := hok.rcd hl
        rw [hR] at hf
        obtain ⟨k, hk, hT⟩ := Ty.field?_drop_idx R0 j hf
        obtain ⟨d, hd, hdok⟩ := hcok.cell hT
        rw [← hls] at hk
        obtain ⟨_, _, hc⟩ := copy_total hok hdok hvv hvt
        exact .inr (.inl ⟨_, _, .projWrite hvv hrr hcs hk hd hc⟩)
      · exact .inr (.inl ⟨_, _, .rsetV hv hs⟩)
      · exact .inr (.inr ⟨_, .rsetV hv hb⟩)
    · exact .inr (.inl ⟨_, _, .rsetE hs⟩)
    · exact .inr (.inr ⟨_, .rsetE hb⟩)
  | inj he _ ih =>
    intro μ hΓ hok
    subst hΓ
    rcases ih μ rfl hok with hv | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · obtain ⟨_, _, hc⟩ := copy_total hok (.unwritten .nil) hv he
      exact .inr (.inl ⟨_, _, .mkInj hv hc⟩)
    · exact .inr (.inl ⟨_, _, .inj hs⟩)
    · exact .inr (.inr ⟨_, .inj hb⟩)
  | @vcase _ _ _ l _ _ _ _ _ he _ _ ihe _ _ =>
    intro μ hΓ hok
    rcases ihe μ hΓ hok with hv | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · obtain ⟨p, l', A', rfl, hl, _⟩ := canon_var hv he
      obtain ⟨w, hp, _, _⟩ := hok.vnt hl
      by_cases hll : l' = l
      · subst hll
        exact .inr (.inl ⟨_, _, .caseHere hp⟩)
      · exact .inr (.inl ⟨_, _, .caseThere hp hll⟩)
    · exact .inr (.inl ⟨_, _, .vcase hs⟩)
    · exact .inr (.inr ⟨_, .vcase hb⟩)
  | absurd he ih =>
    intro μ hΓ hok
    rcases ih μ hΓ hok with hv | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · exact (no_empty_variant hv he).elim
    · exact .inr (.inl ⟨_, _, .absurd hs⟩)
    · exact .inr (.inr ⟨_, .absurd hb⟩)
  | arrNil => intro μ _ _; exact .inr (.inl ⟨_, _, .mkNil⟩)
  | arrCons he ha ihe iha =>
    intro μ hΓ hok
    subst hΓ
    rcases ihe μ rfl hok with hv | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · rcases iha μ rfl hok with hva | ⟨_, _, hs⟩ | ⟨_, hb⟩
      · obtain ⟨l, rfl, hl⟩ := canon_arr hva ha
        obtain ⟨cs, hcs, hcok⟩ := hok.arr hl
        obtain ⟨_, _, hc⟩ := copyAll_total _ (Nat.le_refl _) hok (.unwritten hcok.blank)
          (.written hv he hcok)
        by_cases hfull : cs.length + 1 < 2 ^ 63
        · exact .inr (.inl ⟨_, _, .mkCons hv hcs hc hfull⟩)
        · exact .inr (.inr ⟨_, .consFull hv hcs (by omega)⟩)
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
        obtain ⟨cs, hcs, hcok⟩ := hok.arr hl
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
  | fidx ha hi iha ihi =>
    intro μ hΓ hok
    rcases iha μ hΓ hok with hva | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · rcases ihi μ hΓ hok with hvi | ⟨_, _, hs⟩ | ⟨_, hb⟩
      · obtain ⟨l, rfl, hl⟩ := canon_farr hva ha
        obtain ⟨n, rfl⟩ := canon_long hvi hi
        obtain ⟨cs, hcs, _, hcok⟩ := hok.farr hl
        by_cases hneg : n.toInt < 0
        · exact .inr (.inr ⟨_, .freadIndex hcs (.inl hneg)⟩)
        · by_cases hlt : n.toInt.toNat < cs.length
          · obtain ⟨c, hc⟩ := nth?_of_lt cs _ hlt
            cases c with
            | none => exact .inr (.inr ⟨_, .freadUnwritten hcs (by omega) hc⟩)
            | some v => exact .inr (.inl ⟨_, _, .fread hcs (by omega) hc⟩)
          · exact .inr (.inr ⟨_, .freadIndex hcs (.inr (by omega))⟩)
      · exact .inr (.inl ⟨_, _, .fidxR hva hs⟩)
      · exact .inr (.inr ⟨_, .fidxR hva hb⟩)
    · exact .inr (.inl ⟨_, _, .fidxL hs⟩)
    · exact .inr (.inr ⟨_, .fidxL hb⟩)
  | fnew => intro μ _ _; exact .inr (.inl ⟨_, _, .newFarray⟩)
  | fnewz => intro μ _ _; exact .inr (.inl ⟨_, _, .newFarrayZ⟩)
  | rnew _ _ => intro μ _ _; exact .inr (.inl ⟨_, _, .newRecord⟩)
  | flen ha ih =>
    intro μ hΓ hok
    rcases ih μ hΓ hok with hv | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · obtain ⟨l, rfl, hl⟩ := canon_farr hv ha
      obtain ⟨cs, hcs, _, hcok⟩ := hok.farr hl
      exact .inr (.inl ⟨_, _, .flength hcs⟩)
    · exact .inr (.inl ⟨_, _, .flen hs⟩)
    · exact .inr (.inr ⟨_, .flen hb⟩)
  | fset ha hi hvt iha ihi ihv =>
    intro μ hΓ hok
    subst hΓ
    rcases iha μ rfl hok with hva | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · rcases ihi μ rfl hok with hvi | ⟨_, _, hs⟩ | ⟨_, hb⟩
      · rcases ihv μ rfl hok with hvv | ⟨_, _, hs⟩ | ⟨_, hb⟩
        · obtain ⟨l, rfl, hl⟩ := canon_farr hva ha
          obtain ⟨n, rfl⟩ := canon_long hvi hi
          obtain ⟨cs, hcs, _, hcok⟩ := hok.farr hl
          by_cases hneg : n.toInt < 0
          · exact .inr (.inr ⟨_, .fwriteIndex hvv hcs (.inl hneg)⟩)
          · by_cases hlt : n.toInt.toNat < cs.length
            · obtain ⟨d, hd⟩ := nth?_of_lt cs _ hlt
              obtain ⟨_, _, hc⟩ := copy_total hok (hcok.cell_replicate hd) hvv hvt
              exact .inr (.inl ⟨_, _, .fwrite hvv hcs (by omega) hd hc⟩)
            · exact .inr (.inr ⟨_, .fwriteIndex hvv hcs (.inr (by omega))⟩)
        · exact .inr (.inl ⟨_, _, .fsetV hva hvi hs⟩)
        · exact .inr (.inr ⟨_, .fsetV hva hvi hb⟩)
      · exact .inr (.inl ⟨_, _, .fsetI hva hs⟩)
      · exact .inr (.inr ⟨_, .fsetI hva hb⟩)
    · exact .inr (.inl ⟨_, _, .fsetA hs⟩)
    · exact .inr (.inr ⟨_, .fsetA hb⟩)
  | fcopy ha hs hn iha ihs ihn =>
    intro μ hΓ hok
    subst hΓ
    rcases iha μ rfl hok with hva | ⟨_, _, hst⟩ | ⟨_, hb⟩
    · rcases ihs μ rfl hok with hvs | ⟨_, _, hst⟩ | ⟨_, hb⟩
      · rcases ihn μ rfl hok with hvn | ⟨_, _, hst⟩ | ⟨_, hb⟩
        · obtain ⟨l, rfl, hl⟩ := canon_farr hva ha
          obtain ⟨r, rfl, hr⟩ := canon_arr hvs hs
          obtain ⟨n, rfl⟩ := canon_long hvn hn
          obtain ⟨ds, hds, _, _⟩ := hok.farr hl
          obtain ⟨ss, hss, _⟩ := hok.arr hr
          by_cases hc : n.toInt < 0 ∨ ds.length < n.toInt.toNat ∨ ss.length < n.toInt.toNat
          · exact .inr (.inr ⟨_, .fcopyCount hds hss hc⟩)
          · exact .inr (.inl ⟨_, _, .fcopy hds hss (by omega) (by omega) (by omega)⟩)
        · exact .inr (.inl ⟨_, _, .fcopyN hva hvs hst⟩)
        · exact .inr (.inr ⟨_, .fcopyN hva hvs hb⟩)
      · exact .inr (.inl ⟨_, _, .fcopyS hva hst⟩)
      · exact .inr (.inr ⟨_, .fcopyS hva hb⟩)
    · exact .inr (.inl ⟨_, _, .fcopyA hst⟩)
    · exact .inr (.inr ⟨_, .fcopyA hb⟩)
  | locFarr _ => intro μ _ _; exact .inl .loc
  | alen ha ih =>
    intro μ hΓ hok
    rcases ih μ hΓ hok with hv | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · obtain ⟨l, rfl, hl⟩ := canon_arr hv ha
      obtain ⟨cs, hcs, hcok⟩ := hok.arr hl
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
  | anewz hn ih =>
    intro μ hΓ hok
    rcases ih μ hΓ hok with hv | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · obtain ⟨n, rfl⟩ := canon_long hv hn
      by_cases hneg : n.toInt < 0
      · exact .inr (.inr ⟨_, .newNegativeZ hneg⟩)
      · exact .inr (.inl ⟨_, _, .newArrayZ (by omega)⟩)
    · exact .inr (.inl ⟨_, _, .anewz hs⟩)
    · exact .inr (.inr ⟨_, .anewz hb⟩)
  | acell _ _ ha hi iha ihi =>
    intro μ hΓ hok
    rcases iha μ hΓ hok with hva | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · rcases ihi μ hΓ hok with hvi | ⟨_, _, hs⟩ | ⟨_, hb⟩
      · obtain ⟨l, rfl, hl⟩ := canon_arr hva ha
        obtain ⟨n, rfl⟩ := canon_long hvi hi
        obtain ⟨cs, hcs, hcok⟩ := hok.arr hl
        by_cases hneg : n.toInt < 0
        · exact .inr (.inr ⟨_, .cellIndex hcs (.inl hneg)⟩)
        · by_cases hlt : n.toInt.toNat < cs.length
          · obtain ⟨c, hc⟩ := nth?_of_lt cs _ hlt
            cases c with
            | none => exact .inr (.inl ⟨_, _, .cellNew hcs (by omega) hc⟩)
            | some v => exact .inr (.inl ⟨_, _, .cell hcs (by omega) hc⟩)
          · exact .inr (.inr ⟨_, .cellIndex hcs (.inr (by omega))⟩)
      · exact .inr (.inl ⟨_, _, .acellR hva hs⟩)
      · exact .inr (.inr ⟨_, .acellR hva hb⟩)
    · exact .inr (.inl ⟨_, _, .acellL hs⟩)
    · exact .inr (.inr ⟨_, .acellL hb⟩)
  | aset ha hi hvt iha ihi ihv =>
    intro μ hΓ hok
    subst hΓ
    rcases iha μ rfl hok with hva | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · rcases ihi μ rfl hok with hvi | ⟨_, _, hs⟩ | ⟨_, hb⟩
      · rcases ihv μ rfl hok with hvv | ⟨_, _, hs⟩ | ⟨_, hb⟩
        · obtain ⟨l, rfl, hl⟩ := canon_arr hva ha
          obtain ⟨n, rfl⟩ := canon_long hvi hi
          obtain ⟨cs, hcs, hcok⟩ := hok.arr hl
          by_cases hneg : n.toInt < 0
          · exact .inr (.inr ⟨_, .writeIndex hvv hcs (.inl hneg)⟩)
          · by_cases hlt : n.toInt.toNat < cs.length
            · obtain ⟨d, hd⟩ := nth?_of_lt cs _ hlt
              obtain ⟨_, _, hc⟩ := copy_total hok (hcok.cell_replicate hd) hvv hvt
              exact .inr (.inl ⟨_, _, .write hvv hcs (by omega) hd hc⟩)
            · exact .inr (.inr ⟨_, .writeIndex hvv hcs (.inr (by omega))⟩)
        · exact .inr (.inl ⟨_, _, .asetV hva hvi hs⟩)
        · exact .inr (.inr ⟨_, .asetV hva hvi hb⟩)
      · exact .inr (.inl ⟨_, _, .asetI hva hs⟩)
      · exact .inr (.inr ⟨_, .asetI hva hb⟩)
    · exact .inr (.inl ⟨_, _, .asetA hs⟩)
    · exact .inr (.inr ⟨_, .asetA hb⟩)
  | acut ha hn iha ihn =>
    intro μ hΓ hok
    subst hΓ
    rcases iha μ rfl hok with hva | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · rcases ihn μ rfl hok with hvn | ⟨_, _, hs⟩ | ⟨_, hb⟩
      · obtain ⟨l, rfl, hl⟩ := canon_arr hva ha
        obtain ⟨n, rfl⟩ := canon_long hvn hn
        obtain ⟨cs, hcs, hcok⟩ := hok.arr hl
        by_cases hneg : n.toInt < 0
        · exact .inr (.inr ⟨_, .cutLength hcs (.inl hneg)⟩)
        · by_cases hle : n.toInt.toNat ≤ cs.length
          · exact .inr (.inl ⟨_, _, .cut hcs (by omega) hle⟩)
          · exact .inr (.inr ⟨_, .cutLength hcs (.inr (by omega))⟩)
      · exact .inr (.inl ⟨_, _, .acutN hva hs⟩)
      · exact .inr (.inr ⟨_, .acutN hva hb⟩)
    · exact .inr (.inl ⟨_, _, .acutA hs⟩)
    · exact .inr (.inr ⟨_, .acutA hb⟩)
  | locArr _ => intro μ _ _; exact .inl .loc
  | locRec _ => intro μ _ _; exact .inl .loc
  | locVar _ _ => intro μ _ _; exact .inl .loc
  | unroll he ih =>
    intro μ hΓ hok
    rcases ih μ hΓ hok with hv | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · obtain ⟨_, rfl, hv'⟩ := canon_mu hv he
      exact .inr (.inl ⟨_, _, .unrollRoll hv'⟩)
    · exact .inr (.inl ⟨_, _, .unroll hs⟩)
    · exact .inr (.inr ⟨_, .unroll hb⟩)
  | vlift _ _ ih =>
    intro μ hΓ hok
    rcases ih μ hΓ hok with hv | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · exact .inr (.inl ⟨_, _, .vliftV hv⟩)
    · exact .inr (.inl ⟨_, _, .vlift hs⟩)
    · exact .inr (.inr ⟨_, .vlift hb⟩)
  | pack _ ih =>
    intro μ hΓ hok
    rcases ih μ hΓ hok with hv | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · exact .inl (.pack hv)
    · exact .inr (.inl ⟨_, _, .pack hs⟩)
    · exact .inr (.inr ⟨_, .pack hb⟩)
  | rtail _ _ ih =>
    intro μ hΓ hok
    rcases ih μ hΓ hok with hv | ⟨_, _, hs⟩ | ⟨_, hb⟩
    · exact .inl (.rtail hv)
    · exact .inr (.inl ⟨_, _, .rtail hs⟩)
    · exact .inr (.inr ⟨_, .rtail hb⟩)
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

/-- What `saacopy` unfolds to has the type `saacopy` has. -/
theorem copyTm_typed {S : Ctx} {l r : Nat} {A : Ty} {n : Nat} (hl : lookup S l = some (.farr A n))
    (hr : lookup S r = some (.arr A)) :
    ∀ (m i : Nat) (Γ : Ctx), HasType S Γ (copyTm l r i m) (.prim .unit)
  | 0, _, _ => .lit
  | m + 1, i, _ =>
    .let_ (.fset (.locFarr hl) .lit (.aidx (.locArr hr) .lit)) (copyTm_typed hl hr m (i + 1) _)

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
  | mkRecNil =>
    intro S T hok ht
    cases ht with
    | recNil =>
      refine ⟨[.record .rowNil], hok.alloc (.record rfl .nil), ?_⟩
      rw [hok.1]
      exact .locRec (lookup_append_length S _)
  | @mkRecCons _ l _ _ j ls _ _ _ hv hf hr hc =>
    intro S T hok ht
    cases ht with
    | @recCons _ _ _ _ _ A R he hrt =>
      obtain ⟨R0, hR', _, hls, hcs⟩ := hok.refAt hf hr hrt
      have hR : R = R0.dropRow j := Ty.record.inj hR'
      have hck := hcs.dropRow j
      rw [← hR] at hck
      have hlk : l :: viewLabels ls j = (Ty.rowCons l A R).labels := by
        show l :: viewLabels ls j = l :: R.labels
        rw [hR, Ty.labels_dropRow, hls]
      obtain ⟨X, hok', hcs'⟩ := hc.typed hok (.unwritten hck.blank) (.written hv he hck)
      refine ⟨X ++ [.record (.rowCons l A R)], ?_, ?_⟩
      · rw [← List.append_assoc]
        exact hok'.alloc (.record hlk hcs')
      · rw [← List.append_assoc, hok'.1]
        exact .locRec (lookup_append_length _ _)
  | @mkArgCons l _ _ j ls _ _ hv hf hr =>
    intro S T hok ht
    cases ht with
    | @argCons _ _ _ _ _ A R he hrt =>
      obtain ⟨R0, hR', _, hls, hcs⟩ := hok.refAt hf hr hrt
      have hR : R = R0.dropRow j := Ty.record.inj hR'
      have hck := hcs.dropRow j
      rw [← hR] at hck
      have hlk : l :: viewLabels ls j = (Ty.rowCons l A R).labels := by
        show l :: viewLabels ls j = l :: R.labels
        rw [hR, Ty.labels_dropRow, hls]
      refine ⟨[.record (.rowCons l A R)], hok.alloc (.record hlk (.written hv he hck)), ?_⟩
      rw [hok.1]
      exact .locRec (lookup_append_length _ _)
  | @projRead _ _ _ j _ _ _ _ hf hr hk hc =>
    intro S T hok ht
    cases ht with
    | proj he hfld =>
      obtain ⟨R0, hR', _, hls, hcs⟩ := hok.refAt hf hr he
      rw [Ty.record.inj hR'] at hfld
      obtain ⟨k', hk', hT⟩ := Ty.field?_drop_idx R0 j hfld
      rw [hls, hk'] at hk
      cases hk
      obtain ⟨T', hT', _, hvt⟩ := hcs.nth hc
      rw [hT] at hT'
      cases hT'
      exact pres_same hok hvt
  | @projWrite _ _ _ _ j _ _ _ _ _ _ hv hf hr hk hd hc =>
    intro S T hok ht
    cases ht with
    | rset he hfld hvt =>
      obtain ⟨R0, hR', hl, hls, hcs⟩ := hok.refAt hf hr he
      rw [Ty.record.inj hR'] at hfld
      obtain ⟨k', hk', hT⟩ := Ty.field?_drop_idx R0 j hfld
      rw [hls, hk'] at hk
      cases hk
      obtain ⟨d', hd', hdok⟩ := hcs.cell hT
      rw [hd] at hd'
      cases hd'
      obtain ⟨X, hok', hcok⟩ := hc.typed hok hdok (.written hv hvt .nil)
      refine ⟨X, hok'.setCell (lookup_append_left X hl) ?_, .lit⟩
      intro o ho
      cases ho with
      | record hls' hcs' =>
        refine .record hls' (hcs'.set ?_)
        intro T' hT'
        rw [hT] at hT'
        cases hT'
        exact hcok
  | @mkInj _ l _ _ hv hc =>
    intro S T hok ht
    cases ht with
    | @inj _ _ _ _ R A he hf =>
      obtain ⟨X, hok', hr⟩ := hc.typed hok (.unwritten .nil) (.written hv he .nil)
      refine ⟨X ++ [.variant (.rowCons l A .rowNil)], ?_, ?_⟩
      · rw [← List.append_assoc]
        exact hok'.alloc (.variant hr.one.1 hr.one.2)
      · rw [← List.append_assoc, hok'.1]
        exact .locVar (lookup_append_length _ _) hf
  | caseHere hp =>
    intro S T hok ht
    cases ht with
    | vcase he hb _ =>
      obtain ⟨R', A', hR', _, hf, _, hvt⟩ := hok.varAt hp he
      cases hR'
      rw [Ty.field?_cons_eq] at hf
      cases hf
      exact pres_same hok (hb.subst0 hvt)
  | caseThere hp hne =>
    intro S T hok ht
    cases ht with
    | vcase he _ hr =>
      obtain ⟨R', A', hR', hl, hf, _, _⟩ := hok.varAt hp he
      cases hR'
      rw [Ty.field?_cons_ne _ _ hne] at hf
      exact pres_same hok (hr.subst0 (.locVar hl hf))
  | mkNil =>
    intro S T hok ht
    cases ht with
    | @arrNil _ _ A =>
      refine ⟨[.arr A], hok.alloc (.array .nil (by simp)), ?_⟩
      rw [hok.1]
      exact .locArr (lookup_append_length S _)
  | @mkCons _ _ cs cs' _ hv hl hc hfull =>
    intro S T hok ht
    cases ht with
    | @arrCons _ _ _ _ A he ha =>
      obtain ⟨A', hA', _, hcs⟩ := hok.arrAt hl ha
      cases hA'
      obtain ⟨X, hok', hcs'⟩ := hc.typed hok (.unwritten hcs.blank) (.written hv he hcs)
      refine ⟨X ++ [.arr A], ?_, ?_⟩
      · rw [← List.append_assoc]
        have hlen' : cs'.length = cs.length + 1 := by
          rw [hcs'.length]
          simp
        refine hok'.alloc (.array ?_ (by omega))
        have hlen : List.replicate cs'.length A = A :: List.replicate cs.length A := by
          rw [hcs'.length]
          simp [List.replicate_succ]
        rw [hlen]
        exact hcs'
      · rw [← List.append_assoc, hok'.1]
        exact .locArr (lookup_append_length _ _)
  | @newArray n _ =>
    intro S T hok ht
    cases ht with
    | @anew _ _ _ A _ =>
      refine ⟨[.arr A], hok.alloc (.array ?_ ?_), ?_⟩
      · simpa using CellsOk.replicate_none S A n.toInt.toNat
      · have := Int64.toInt_lt n
        rw [List.length_replicate]
        omega
      · rw [hok.1]
        exact .locArr (lookup_append_length S _)
  | @newArrayZ p n _ =>
    intro S T hok ht
    cases ht with
    | @anewz _ _ p _ _ =>
      refine ⟨[.arr (.prim p)], hok.alloc (.array ?_ ?_), ?_⟩
      · simpa using CellsOk.replicate_zero S p n.toInt.toNat
      · have := Int64.toInt_lt n
        rw [List.length_replicate]
        omega
      · rw [hok.1]
        exact .locArr (lookup_append_length S _)
  | cell hcs _ hk =>
    intro S T hok ht
    cases ht with
    | acell _ _ ha _ =>
      obtain ⟨A', hA', _, hcok⟩ := hok.arrAt hcs ha
      cases hA'
      exact pres_same hok (hcok.nth_replicate hk).2
  | cellNew hl _ hc =>
    intro S T hok ht
    cases ht with
    | @acell _ _ _ _ _ _ R hr hls ha _ =>
      obtain ⟨A', hA', hlk, hcok⟩ := hok.arrAt hl ha
      cases hA'
      subst hls
      have hrec : lookup (S ++ [Ty.record R]) S.length = some (.record R) :=
        lookup_append_length S _
      have hok1 := hok.alloc (T := .record R) (.record rfl (CellsOk.blank_row _ R))
      refine ⟨[.record R], hok1.setCell (lookup_append_left _ hlk) ?_, ?_⟩
      · intro o ho
        cases ho with
        | array hcs' hlt' =>
          refine .array ?_ (by rw [length_setNth]; exact hlt')
          show CellsOk _ (setNth _ _ _) (List.replicate (setNth _ _ _).length _)
          rw [length_setNth]
          refine hcs'.set ?_
          intro T' hT'
          rw [nth?_replicate _ _ _ _ hT']
          rw [hok.1]
          exact .written .loc (.locRec hrec) .nil
      · rw [hok.1]
        exact .locRec hrec
  | read hcs _ hk =>
    intro S T hok ht
    cases ht with
    | aidx ha _ =>
      obtain ⟨A', hA', _, hcok⟩ := hok.arrAt hcs ha
      cases hA'
      exact pres_same hok (hcok.nth_replicate hk).2
  | length _ =>
    intro S T hok ht
    cases ht with
    | alen _ => exact pres_same hok .lit
  | write hv hl _ hd hc =>
    intro S T hok ht
    cases ht with
    | aset ha _ hvt =>
      obtain ⟨A', hA', hlk, hcok⟩ := hok.arrAt hl ha
      cases hA'
      obtain ⟨X, hok', hcok'⟩ :=
        hc.typed hok (hcok.cell_replicate hd) (.written hv hvt .nil)
      refine ⟨X, hok'.setCell (lookup_append_left X hlk) ?_, .lit⟩
      intro o ho
      cases ho with
      | array hcs' hlt' =>
        refine .array ?_ (by rw [length_setNth]; exact hlt')
        show CellsOk _ (setNth _ _ _) (List.replicate (setNth _ _ _).length _)
        rw [length_setNth]
        refine hcs'.set ?_
        intro T' hT'
        rw [nth?_replicate _ _ _ _ hT']
        exact hcok'
  | @cut _ _ n hl _ hle =>
    intro S T hok ht
    cases ht with
    | acut ha _ =>
      obtain ⟨A', hA', hlk, hcok⟩ := hok.arrAt hl ha
      cases hA'
      have hlt := hok.arr_lt hl
      refine ⟨[], ?_, .lit⟩
      rw [List.append_nil]
      refine hok.set hlk (.array ?_ (by rw [List.length_take]; omega))
      have h := hcok.take n.toInt.toNat
      rw [List.take_replicate] at h
      rw [List.length_take]
      exact h
  | newFarray =>
    intro S T hok ht
    cases ht with
    | fnew =>
      rename_i n A
      refine ⟨[.farr A n], hok.alloc (.farray List.length_replicate ?_), ?_⟩
      · exact CellsOk.replicate_none S A n
      · rw [hok.1]
        exact .locFarr (lookup_append_length S _)
  | newFarrayZ =>
    intro S T hok ht
    cases ht with
    | fnewz =>
      rename_i p n
      refine ⟨[.farr (.prim p) n], hok.alloc (.farray List.length_replicate ?_), ?_⟩
      · exact CellsOk.replicate_zero S p n
      · rw [hok.1]
        exact .locFarr (lookup_append_length S _)
  | newRecord =>
    intro S T hok ht
    cases ht with
    | rnew hr hl =>
      rename_i R
      subst hl
      refine ⟨[.record R], hok.alloc (.record rfl (CellsOk.blank_row S R)), ?_⟩
      rw [hok.1]
      exact .locRec (lookup_append_length S _)
  | fread hcs _ hk =>
    intro S T hok ht
    cases ht with
    | fidx ha _ =>
      obtain ⟨A', hA', _, hcok⟩ := hok.farrAt hcs ha
      cases hA'
      exact pres_same hok (hcok.nth_replicate hk).2
  | flength _ =>
    intro S T hok ht
    cases ht with
    | flen _ => exact pres_same hok .lit
  | fwrite hv hl _ hd hc =>
    intro S T hok ht
    cases ht with
    | fset ha _ hvt =>
      obtain ⟨A', hA', hlk, hcok⟩ := hok.farrAt hl ha
      cases hA'
      obtain ⟨X, hok', hcok'⟩ :=
        hc.typed hok (hcok.cell_replicate hd) (.written hv hvt .nil)
      refine ⟨X, hok'.setCell (lookup_append_left X hlk) ?_, .lit⟩
      intro o ho
      cases ho with
      | farray hn hcs' =>
        refine .farray (by rw [length_setNth]; exact hn) (hcs'.set ?_)
        intro T' hT'
        rw [nth?_replicate _ _ _ _ hT']
        exact hcok'
  | fidxL _ ih =>
    intro S T hok ht
    cases ht with
    | fidx ha hi =>
      obtain ⟨X, hok', h'⟩ := ih hok ha
      exact ⟨X, hok', .fidx h' (hi.weakenStore X)⟩
  | fidxR _ _ ih =>
    intro S T hok ht
    cases ht with
    | fidx ha hi =>
      obtain ⟨X, hok', h'⟩ := ih hok hi
      exact ⟨X, hok', .fidx (ha.weakenStore X) h'⟩
  | flen _ ih =>
    intro S T hok ht
    cases ht with
    | flen ha =>
      obtain ⟨X, hok', h'⟩ := ih hok ha
      exact ⟨X, hok', .flen h'⟩
  | fsetA _ ih =>
    intro S T hok ht
    cases ht with
    | fset ha hi hv =>
      obtain ⟨X, hok', h'⟩ := ih hok ha
      exact ⟨X, hok', .fset h' (hi.weakenStore X) (hv.weakenStore X)⟩
  | fsetI _ _ ih =>
    intro S T hok ht
    cases ht with
    | fset ha hi hv =>
      obtain ⟨X, hok', h'⟩ := ih hok hi
      exact ⟨X, hok', .fset (ha.weakenStore X) h' (hv.weakenStore X)⟩
  | fsetV _ _ _ ih =>
    intro S T hok ht
    cases ht with
    | fset ha hi hv =>
      obtain ⟨X, hok', h'⟩ := ih hok hv
      exact ⟨X, hok', .fset (ha.weakenStore X) (hi.weakenStore X) h'⟩
  | fcopy _ _ _ _ _ =>
    intro S T hok ht
    cases ht with
    | fcopy ha hs _ =>
      cases ha with
      | locFarr hl =>
        cases hs with
        | locArr hr => exact pres_same hok (copyTm_typed hl hr _ _ _)
  | fcopyA _ ih =>
    intro S T hok ht
    cases ht with
    | fcopy ha hs hn =>
      obtain ⟨X, hok', h'⟩ := ih hok ha
      exact ⟨X, hok', .fcopy h' (hs.weakenStore X) (hn.weakenStore X)⟩
  | fcopyS _ _ ih =>
    intro S T hok ht
    cases ht with
    | fcopy ha hs hn =>
      obtain ⟨X, hok', h'⟩ := ih hok hs
      exact ⟨X, hok', .fcopy (ha.weakenStore X) h' (hn.weakenStore X)⟩
  | fcopyN _ _ _ ih =>
    intro S T hok ht
    cases ht with
    | fcopy ha hs hn =>
      obtain ⟨X, hok', h'⟩ := ih hok hn
      exact ⟨X, hok', .fcopy (ha.weakenStore X) (hs.weakenStore X) h'⟩
  | unrollRoll _ =>
    intro S T hok ht
    cases ht with
    | unroll h =>
      exact pres_same hok (roll_inv h)
  | vliftV hv =>
    intro S T hok ht
    cases ht with
    | vlift hr h =>
      exact pres_same hok (value_vlift hv hr h)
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
  | argConsL _ ih =>
    intro S T hok ht
    cases ht with
    | argCons he hr =>
      obtain ⟨X, hok', h'⟩ := ih hok he
      exact ⟨X, hok', .argCons h' (hr.weakenStore X)⟩
  | argConsR _ _ ih =>
    intro S T hok ht
    cases ht with
    | argCons he hr =>
      obtain ⟨X, hok', h'⟩ := ih hok hr
      exact ⟨X, hok', .argCons (he.weakenStore X) h'⟩
  | proj _ ih =>
    intro S T hok ht
    cases ht with
    | proj he hf =>
      obtain ⟨X, hok', h'⟩ := ih hok he
      exact ⟨X, hok', .proj h' hf⟩
  | rsetE _ ih =>
    intro S T hok ht
    cases ht with
    | rset he hf hv =>
      obtain ⟨X, hok', h'⟩ := ih hok he
      exact ⟨X, hok', .rset h' hf (hv.weakenStore X)⟩
  | rsetV _ _ ih =>
    intro S T hok ht
    cases ht with
    | rset he hf hv =>
      obtain ⟨X, hok', h'⟩ := ih hok hv
      exact ⟨X, hok', .rset (he.weakenStore X) hf h'⟩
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
  | anewz _ ih =>
    intro S T hok ht
    cases ht with
    | anewz hn =>
      obtain ⟨X, hok', h'⟩ := ih hok hn
      exact ⟨X, hok', .anewz h'⟩
  | acellL _ ih =>
    intro S T hok ht
    cases ht with
    | acell hr hl ha hi =>
      obtain ⟨X, hok', h'⟩ := ih hok ha
      exact ⟨X, hok', .acell hr hl h' (hi.weakenStore X)⟩
  | acellR _ _ ih =>
    intro S T hok ht
    cases ht with
    | acell hr hl ha hi =>
      obtain ⟨X, hok', h'⟩ := ih hok hi
      exact ⟨X, hok', .acell hr hl (ha.weakenStore X) h'⟩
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
  | acutA _ ih =>
    intro S T hok ht
    cases ht with
    | acut ha hn =>
      obtain ⟨X, hok', h'⟩ := ih hok ha
      exact ⟨X, hok', .acut h' (hn.weakenStore X)⟩
  | acutN _ _ ih =>
    intro S T hok ht
    cases ht with
    | acut ha hn =>
      obtain ⟨X, hok', h'⟩ := ih hok hn
      exact ⟨X, hok', .acut (ha.weakenStore X) h'⟩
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
  | vlift _ ih =>
    intro S T hok ht
    cases ht with
    | vlift hr he =>
      obtain ⟨X, hok', h'⟩ := ih hok he
      exact ⟨X, hok', .vlift hr h'⟩
  | rtail _ ih =>
    intro S T hok ht
    cases ht with
    | rtail hr he =>
      obtain ⟨X, hok', h'⟩ := ih hok he
      exact ⟨X, hok', .rtail hr h'⟩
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
