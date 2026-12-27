/-
Calls a loop of the boot scripts makes to code that is not its own: a function
it was handed, or a class's method (`apply`, `element`, `size`) at whatever
instance the loop is used with. Nothing is known of what such a call does.
What is known is what it is given, and so what it cannot reach
(`Frame.lean`).

This file has what the proofs of those loops share:

- `Code`: a term that is the same wherever it is put, as a compiled function is;
- `EvalCtx`: the part of a term around the call that is evaluated next;
- `foreign_call`: a run of a term that is at such a call either stops in the
  call, about to fail, or goes on from a value the call came back with, in a
  store where every marked object is as it was;
- `ForeignFault`, `FillsOrForeign`: what the theorems of the loops conclude.
-/
import HobbesCore.FillCalls

namespace HobbesCore

/-! ## Terms with no free variable -/

theorem upTm_fixed {σ : Nat → Term} {n : Nat} (h : ∀ x, x < n → σ x = .var x) :
    ∀ x, x < n + 1 → upTm σ x = .var x
  | 0, _ => rfl
  | x + 1, hx => by
    show (σ x).rename Nat.succ = .var (x + 1)
    rw [h x (Nat.lt_of_succ_lt_succ hx)]; rfl

theorem upRen_fixed {ξ : Nat → Nat} {n : Nat} (h : ∀ x, x < n → ξ x = x) :
    ∀ x, x < n + 1 → upRen ξ x = x
  | 0, _ => rfl
  | x + 1, hx => by
    show ξ x + 1 = x + 1
    rw [h x (Nat.lt_of_succ_lt_succ hx)]

/-- A substitution that leaves the variables of the context alone leaves a term typed in it alone. -/
theorem HasType.subst_fixed {S Γ : Ctx} {e : Term} {A : Ty} (h : HasType S Γ e A) :
    ∀ σ : Nat → Term, (∀ x, x < Γ.length → σ x = .var x) → e.subst σ = e := by
  induction h with
  | var hx => intro σ hσ; exact hσ _ (lookup_lt hx)
  | lam _ ih => intro σ hσ; simp only [Term.subst]; rw [ih _ (upTm_fixed hσ)]
  | fixfn _ ih => intro σ hσ; simp only [Term.subst]; rw [ih _ (upTm_fixed (upTm_fixed hσ))]
  | let_ _ _ ih1 ih2 =>
    intro σ hσ; simp only [Term.subst]; rw [ih1 _ hσ, ih2 _ (upTm_fixed hσ)]
  | vcase _ _ _ ih1 ih2 ih3 =>
    intro σ hσ; simp only [Term.subst]
    rw [ih1 _ hσ, ih2 _ (upTm_fixed hσ), ih3 _ (upTm_fixed hσ)]
  | unpack _ _ ih1 ih2 =>
    intro σ hσ; simp only [Term.subst]
    rw [ih1 _ hσ, ih2 _ (upTm_fixed (by rw [length_shiftCtx]; exact hσ))]
  | _ => intro σ hσ; simp_all [Term.subst]

theorem HasType.rename_fixed {S Γ : Ctx} {e : Term} {A : Ty} (h : HasType S Γ e A) :
    ∀ ξ : Nat → Nat, (∀ x, x < Γ.length → ξ x = x) → e.rename ξ = e := by
  induction h with
  | var hx => intro ξ hξ; simp only [Term.rename]; rw [hξ _ (lookup_lt hx)]
  | lam _ ih => intro ξ hξ; simp only [Term.rename]; rw [ih _ (upRen_fixed hξ)]
  | fixfn _ ih => intro ξ hξ; simp only [Term.rename]; rw [ih _ (upRen_fixed (upRen_fixed hξ))]
  | let_ _ _ ih1 ih2 =>
    intro ξ hξ; simp only [Term.rename]; rw [ih1 _ hξ, ih2 _ (upRen_fixed hξ)]
  | vcase _ _ _ ih1 ih2 ih3 =>
    intro ξ hξ; simp only [Term.rename]
    rw [ih1 _ hξ, ih2 _ (upRen_fixed hξ), ih3 _ (upRen_fixed hξ)]
  | unpack _ _ ih1 ih2 =>
    intro ξ hξ; simp only [Term.rename]
    rw [ih1 _ hξ, ih2 _ (upRen_fixed (by rw [length_shiftCtx]; exact hξ))]
  | _ => intro ξ hξ; simp_all [Term.rename]

/-- A term the substitutions of a run leave alone: a value of a type is one. -/
class Closed (t : Term) : Prop where
  subst : ∀ σ : Nat → Term, t.subst σ = t
  rename : ∀ ξ : Nat → Nat, t.rename ξ = t

@[unfolds] theorem Closed.subst_eq (t : Term) [Closed t] (σ : Nat → Term) : t.subst σ = t :=
  Closed.subst σ

@[unfolds] theorem Closed.rename_eq (t : Term) [Closed t] (ξ : Nat → Nat) : t.rename ξ = t :=
  Closed.rename ξ

theorem HasType.closedTm {S : Ctx} {e : Term} {A : Ty} (h : HasType S [] e A) : Closed e :=
  ⟨fun σ => h.subst_fixed σ (fun _ hx => (Nat.not_lt_zero _ hx).elim),
    fun ξ => h.rename_fixed ξ (fun _ hx => (Nat.not_lt_zero _ hx).elim)⟩

/--
A term with no free variable and no address in it: a function as the compiler
writes it. Substitution leaves it alone, and it names nothing in any store.
-/
class Code (t : Term) : Prop where
  subst : ∀ σ : Nat → Term, t.subst σ = t
  rename : ∀ ξ : Nat → Nat, t.rename ξ = t
  clean : t.Clean (fun _ => True)
  value : Value t

@[unfolds] theorem Code.subst_eq (t : Term) [Code t] (σ : Nat → Term) : t.subst σ = t :=
  Code.subst σ

@[unfolds] theorem Code.rename_eq (t : Term) [Code t] (ξ : Nat → Nat) : t.rename ξ = t :=
  Code.rename ξ

theorem Code.clean_any (t : Term) [Code t] (T : Nat → Prop) : t.Clean T :=
  Term.Clean.mono (fun _ _ => trivial) t Code.clean

/-! ## The term around a call -/

/--
`C` puts a term where it is evaluated next: a step of the term is a step of
the whole, a failure of it is a failure of the whole, and the whole has a type
only if it has.
-/
structure EvalCtx (C : Term → Term) : Prop where
  step : ∀ {μ μ' : Store} {a a' : Term}, Step μ a μ' a' → Step μ (C a) μ' (C a')
  fault : ∀ {q : FaultKind} {μ : Store} {a : Term}, Fault q μ a → Fault q μ (C a)
  typed : ∀ {S : Ctx} {a : Term} {A : Ty}, HasType S [] (C a) A → ∃ B, HasType S [] a B

theorem EvalCtx.id : EvalCtx (fun t => t) := ⟨fun h => h, fun h => h, fun h => ⟨_, h⟩⟩

theorem EvalCtx.comp {C D : Term → Term} (hC : EvalCtx C) (hD : EvalCtx D) :
    EvalCtx (fun t => C (D t)) :=
  ⟨fun h => hC.step (hD.step h), fun h => hC.fault (hD.fault h), fun h => by
    obtain ⟨_, h1⟩ := hC.typed h
    exact hD.typed h1⟩

theorem EvalCtx.let_ (b : Term) : EvalCtx (fun t => .let_ t b) :=
  ⟨.let_, .let_, fun h => by cases h; exact ⟨_, by assumption⟩⟩

theorem EvalCtx.asetV {k : Bounds} {a i : Term} (ha : Value a) (hi : Value i) :
    EvalCtx (fun t => .aset k a i t) :=
  ⟨.asetV ha hi, .asetV ha hi, fun h => by cases h; exact ⟨_, by assumption⟩⟩

theorem EvalCtx.appR {f : Term} (hf : Value f) : EvalCtx (fun t => .app f t) :=
  ⟨.appR hf, .appR hf, fun h => by cases h; exact ⟨_, by assumption⟩⟩

theorem EvalCtx.argConsL (l : String) (r : Term) : EvalCtx (fun t => .argCons l t r) :=
  ⟨.argConsL, .argConsL, fun h => by cases h; exact ⟨_, by assumption⟩⟩

theorem EvalCtx.argConsR (l : String) {e : Term} (he : Value e) :
    EvalCtx (fun t => .argCons l e t) :=
  ⟨.argConsR he, .argConsR he, fun h => by cases h; exact ⟨_, by assumption⟩⟩

theorem EvalCtx.steps {C : Term → Term} (hC : EvalCtx C) {μ μ' : Store} {a a' : Term}
    (h : Steps μ a μ' a') : Steps μ (C a) μ' (C a') := Steps.lift hC.step h

/--
A run of `C t` that has stopped went by way of a run of `t` that has stopped.
-/
theorem Steps.focus {C : Term → Term} (hC : EvalCtx C) {μ μ' : Store} {x u : Term}
    (h : Steps μ x μ' u) (hst : Stuck μ' u) :
    ∀ {t : Term}, x = C t → ∃ μs ts, Steps μ t μs ts ∧ Stuck μs ts ∧ Steps μs (C ts) μ' u := by
  induction h with
  | refl =>
    intro t hx
    subst hx
    exact ⟨_, t, .refl, fun μ1 t1 hs => hst _ _ (hC.step hs), .refl⟩
  | @step μa _ _ _ _ _ hs rest ih =>
    intro t hx
    subst hx
    by_cases hstep : ∃ μ1 t1, Step μa t μ1 t1
    · obtain ⟨μ1, t1, ht⟩ := hstep
      obtain ⟨rfl, rfl⟩ := hs.det (hC.step ht)
      obtain ⟨μs, ts, hr, hs', hk⟩ := ih hst rfl
      exact ⟨μs, ts, .step ht hr, hs', hk⟩
    · exact ⟨_, t, .refl, fun μ1 t1 ht => hstep ⟨μ1, t1, ht⟩, .step hs rest⟩

/-! ## What the loops' theorems conclude -/

/--
A term that names no marked address, in a store where nothing unmarked names
one, has a run to where it is about to fail in the way `q`; and `r` is marked.
So the failure is not the doing of whoever owns `r`: the term could not reach it.
-/
def ForeignFault (r : Nat) (q : FaultKind) : Prop :=
  ∃ (T : Nat → Prop) (μ0 μ' : Store) (t0 t : Term), T r ∧ Framed T μ0 ∧ t0.Clean T ∧
    Steps μ0 t0 μ' t ∧ Fault q μ' t

theorem CallFault.foreign {f : Term} {r : Nat} {q : FaultKind} (h : CallFault f r q) :
    ForeignFault r q := by
  obtain ⟨T, μ0, μ', v, t, hT, hfr, hcl, _, hs, hq⟩ := h
  exact ⟨T, μ0, μ', _, t, hT, hfr, hcl, hs, hq⟩

/--
Where a loop that fills the new array `r` has stopped: about to fail in code
that is not the loop's and could not reach `r`, or at `r` with every cell written.
-/
def FillsOrForeign (r : Nat) (μ' : Store) (u : Term) : Prop :=
  (∀ q, Fault q μ' u → ForeignFault r q) ∧
  (Value u → u = .loc r ∧ ∃ cs, nth? μ' r = some (.array cs) ∧ Written cs)

theorem FillsOrForeign.of_fault {r : Nat} {μ' : Store} {u : Term} {q0 : FaultKind}
    (hq0 : Fault q0 μ' u) (hf : ForeignFault r q0) : FillsOrForeign r μ' u :=
  ⟨fun q hq => by rw [← hq0.kind_unique hq]; exact hf, fun hv => (hv.no_fault hq0).elim⟩

theorem FillsOrForeign.of_value {r : Nat} {μ' : Store} {cs : Cells}
    (hr : nth? μ' r = some (.array cs)) (hw : Written cs) : FillsOrForeign r μ' (.loc r) :=
  ⟨fun _ hq => (Value.loc.no_fault hq).elim, fun _ => ⟨rfl, cs, hr, hw⟩⟩

/--
A run of `C t0` that has stopped, where it has a type: it stopped in `t0`,
about to fail, or `t0` came to a value and the run went on from there.
-/
theorem ctx_call {C : Term → Term} (hC : EvalCtx C) {μc μ' : Store} {S : Ctx} {A : Ty}
    {t0 u : Term} (hok : StoreOk S μc) (ht : HasType S [] (C t0) A)
    (h : Steps μc (C t0) μ' u) (hst : Stuck μ' u) :
    (∃ q0 ts, Steps μc t0 μ' ts ∧ Fault q0 μ' ts ∧ Fault q0 μ' u) ∨
    (∃ μv w, Value w ∧ Steps μc t0 μv w ∧ Steps μv (C w) μ' u) := by
  obtain ⟨μs, ts, hcb, hsts, hrest⟩ := h.focus hC hst rfl
  obtain ⟨B, ht0⟩ := hC.typed ht
  rcases type_safety_aux hcb hok ht0 with hv | ⟨_, _, hs⟩ | ⟨q0, hq0⟩
  · exact .inr ⟨μs, ts, hv, hcb, hrest⟩
  · exact (hsts _ _ hs).elim
  · have hq : Fault q0 μs (C ts) := hC.fault hq0
    cases hrest with
    | refl => exact .inl ⟨q0, ts, hcb, hq0, hq⟩
    | step hs _ => exact (hq.no_step hs).elim

/--
A run of `C t0` that has stopped, where `t0` names no marked address. Either
it stopped in `t0`, about to fail; or `t0` came to a value, with every marked
object as it was, and the run went on from there.
-/
theorem foreign_call {C : Term → Term} (hC : EvalCtx C) {T : Nat → Prop} {μc μ' : Store}
    {S : Ctx} {A : Ty} {t0 u : Term} (hfr : Framed T μc) (hcl : t0.Clean T)
    (hok : StoreOk S μc) (ht : HasType S [] (C t0) A)
    (h : Steps μc (C t0) μ' u) (hst : Stuck μ' u) :
    (∃ q0, Fault q0 μ' u ∧ ∀ r, T r → ForeignFault r q0) ∨
    (∃ μv w Sv, Value w ∧ Steps μc t0 μv w ∧ Steps μv (C w) μ' u ∧ w.Clean T ∧ Framed T μv ∧
      (∀ l, T l → nth? μv l = nth? μc l) ∧ StoreOk Sv μv ∧ HasType Sv [] (C w) A) := by
  obtain ⟨μs, ts, hcb, hsts, hrest⟩ := h.focus hC hst rfl
  obtain ⟨B, ht0⟩ := hC.typed ht
  rcases type_safety_aux hcb hok ht0 with hv | ⟨_, _, hs⟩ | ⟨q0, hq0⟩
  · obtain ⟨hwc, hfrv, heq⟩ := hcb.framed hcl hfr
    obtain ⟨Sv, hokv, htv⟩ := (hC.steps hcb).preserves hok ht
    exact .inr ⟨μs, ts, Sv, hv, hcb, hrest, hwc, hfrv, heq, hokv, htv⟩
  · exact (hsts _ _ hs).elim
  · have hq : Fault q0 μs (C ts) := hC.fault hq0
    cases hrest with
    | refl => exact .inl ⟨q0, hq, fun r hr => ⟨T, μc, _, t0, ts, hr, hfr, hcl, hcb, hq0⟩⟩
    | step hs _ => exact (hq.no_step hs).elim

/--
Writing a value of a type to a cell of an array that nothing has been written to.
-/
theorem write_blank {μv : Store} {Sv : Ctx} {A : Ty} {w rest : Term} {ys : Nat} {i : Int64}
    {dcs : Cells} (hokv : StoreOk Sv μv)
    (htv : HasType Sv [] (.let_ (.aset .checked (.loc ys) (.lit (.long i)) w) rest) A)
    (hw : Value w) (hys : nth? μv ys = some (.array dcs)) (hi0 : 0 ≤ i.toInt)
    (hblank : nth? dcs i.toInt.toNat = some none) :
    ∃ μ1 w', Ext μv μ1 ∧
      Step μv (.let_ (.aset .checked (.loc ys) (.lit (.long i)) w) rest)
        (setCell μ1 ys i.toInt.toNat (some w')) (.let_ (.lit .unit) rest) := by
  obtain ⟨B, hwB⟩ : ∃ B, HasType Sv [] w B := by
    cases htv with
    | let_ he _ => cases he with
      | aset _ _ hv => exact ⟨_, hv⟩
  obtain ⟨μ1, w', hcopy, hext⟩ := copy_blank hokv hw hwB
  exact ⟨μ1, w', hext, .let_ (.write hw hys hi0 hblank hcopy)⟩

end HobbesCore
