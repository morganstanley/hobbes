/-
`fixedRange` among what the registry holds.

    initFixedRange ns i = if (i == salength(ns)) then ns else
      do { saelem(ns,i) <- i; return initFixedRange(ns, i+1L) }
    fixedRange = initFixedRange(newPrim(), 0L)

`fixedRange` is not a function that allocates in its own code. At the type
`[:long|n:]` the compiler writes it out as the call above, with `newPrim()`
where the argument is (`fixedRangeTm n`, `HobbesCore/FillFixed.lean`). So
what is in the registry is that call, a closed term, and what is shown of it
is `RunsOwn`: run as it stands, from a store where everything is written, it
comes to a new fixed-length array with every cell written, and leaves
everything else as it was.

`SoundM` has marks for arrays that are being filled and none for a
fixed-length array, so the loop's invariant is said of the store but for that
one object (`SoundBut`). `HobbesCore/RegistryInto.lean` says the same of a
record that is being filled.
-/
import HobbesCore.Registry
import HobbesCore.FillFixed
import HobbesCore.InBounds

namespace HobbesCore

variable {R : Term → Prop} {T : Nat → Prop}

/-- Everything in the store but the object at `r` is as `SoundM` asks. -/
def SoundBut (R : Term → Prop) (T : Nat → Prop) (r : Nat) (μ : Store) : Prop :=
  (∀ (l : Nat) (o : Obj), nth? μ l = some o → l ≠ r →
    (¬ T l → o.ok R) ∧ (T l → o.ok R ∨ ∃ cs, o = .array cs ∧ cellsOpt R cs)) ∧
  ∀ l, T l → l < μ.length

/-- A store where everything is written, and one more object. -/
theorem SoundBut.new {μ : Store} (hμ : SoundM R T μ) (o : Obj) :
    SoundBut R T μ.length (μ ++ [o]) := by
  refine ⟨fun l o' hl hne => ?_, fun l h => by
    rw [List.length_append]; exact Nat.lt_add_right _ (hμ.2 l h)⟩
  have hlen := nth?_lt _ _ _ hl
  simp at hlen
  have hlt : l < μ.length := by omega
  obtain ⟨c, hc⟩ := nth?_of_lt μ l hlt
  rw [nth?_append_left μ [o] l c hc] at hl
  cases hl
  exact hμ.1 l _ hc

theorem SoundBut.alloc {μ : Store} {r : Nat} {o : Obj} (hμ : SoundBut R T r μ) (ho : o.ok R) :
    SoundBut R T r (μ ++ [o]) := by
  refine ⟨fun l o' hl hne => ?_, fun l h => by
    rw [List.length_append]; exact Nat.lt_add_right _ (hμ.2 l h)⟩
  by_cases hlt : l < μ.length
  · obtain ⟨c, hc⟩ := nth?_of_lt μ l hlt
    rw [nth?_append_left μ [o] l c hc] at hl
    cases hl
    exact hμ.1 l _ hc hne
  · have hlen := nth?_lt _ _ _ hl
    simp at hlen
    have : l = μ.length := by omega
    subst this
    rw [nth?_append_length] at hl
    cases hl
    exact ⟨fun _ => ho, fun _ => .inl ho⟩

/-- A write to the object left out. -/
theorem SoundBut.setCell {μ : Store} {r k : Nat} {c : Option Term} (hμ : SoundBut R T r μ) :
    SoundBut R T r (setCell μ r k c) := by
  refine ⟨fun l o hl hne => ?_, fun l h => by rw [length_setCell_eq]; exact hμ.2 l h⟩
  rw [nth?_setCell_ne hne] at hl
  exact hμ.1 l o hl hne

/-- With that object written too, everything is. -/
theorem SoundBut.done {μ : Store} {r : Nat} {o : Obj} (hμ : SoundBut R T r μ)
    (hr : nth? μ r = some o) (ho : o.ok R) : SoundM R T μ := by
  refine ⟨fun l o' hl => ?_, hμ.2⟩
  by_cases h : l = r
  · subst h
    rw [hr] at hl
    cases hl
    exact ⟨fun _ => ho, fun _ => .inl ho⟩
  · exact hμ.1 l o' hl h

/-- The rest of the store is as it should be, through the writes to the object left out and
the additions. -/
syntax "sbut" : tactic
macro_rules | `(tactic| sbut) => `(tactic| first
  | with_reducible assumption
  | (with_reducible apply SoundBut.alloc; sbut; okk)
  | (with_reducible apply SoundBut.setCell; sbut))

set_option maxHeartbeats 2000000 in
/--
`initFixedRange(ns, i)` runs to `ns` with every cell written, each with a
number, and leaves the rest of the store as it should be.
-/
theorem initFixedRange_sound {r : Nat} :
    ∀ (k i : Nat) (μ : Store) (a : Nat) (cs : Cells),
      nth? μ a = some (.record [".f0", ".f1"]
        [some (.loc r), some (.lit (.long (Int64.ofNat i)))]) →
      nth? μ r = some (.farray cs) → i + k = cs.length → cs.length < 2 ^ 63 → FilledTo i cs →
      cellsOpt R cs →
      Reaches μ (.app initFixedRangeFn (.loc a)) (fun μ' e' => e' = .loc r ∧
        ∃ cs', nth? μ' r = some (.farray cs') ∧ cellsOk R cs' ∧
          ∀ M, SoundBut R M r μ → SoundBut R M r μ')
  | 0, i, μ, a, cs, ha, hr, hik, hlt, hf, hc => by
    have hi : i = cs.length := by omega
    subst hi
    apply Reaches.step initFixedRangeFn_call
    adv
    exact Reaches.done ⟨rfl, cs, hr, cellsOk_of_written cs hc hf.written, fun _ h => h⟩
  | k + 1, i, μ, a, cs, ha, hr, hik, hlt, hf, hc => by
    have hi63 : i < 2 ^ 63 := by omega
    obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
    have hne : ¬ Int64.ofNat i = Int64.ofNat cs.length := by
      intro h
      have := int64_ofNat_inj hi63 hlt h
      omega
    have hblank : nth? cs i = some none := hf.2 i (Nat.le_refl _) (by omega)
    rw [← hin] at hblank
    have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
    apply Reaches.step initFixedRangeFn_call
    adv
    refine (initFixedRange_sound (r := r) k (i + 1) _ _
      (setNth cs (Int64.ofNat i).toInt.toNat (some (.lit (.long (Int64.ofNat i)))))
      ?_ ?_ ?_ ?_ ?_ ?_).imp ?_
    · rw [int64_ofNat_succ']; sto
    · sto
    · rw [length_setNth]; omega
    · rw [length_setNth]; exact hlt
    · rw [hin]; exact hf.set (by omega) _
    · exact cellsOpt_setNth cs _ _ hc trivial
    · intro μ' e' hq
      obtain ⟨rfl, cs', h1, h2, h3⟩ := hq
      exact ⟨rfl, cs', h1, h2, fun M h => h3 M (by sbut)⟩

set_option maxHeartbeats 2000000 in
/--
`fixedRange` runs to a new fixed-length array with every cell written, and
leaves everything else in the store written.
-/
theorem fixedRange_sound {μ : Store} {n : Nat} (hn : n < 2 ^ 63) :
    Reaches μ (fixedRangeTm n) (fun μ' e' => ∃ r, e' = .loc r ∧
      ∀ M, SoundM R M μ → SoundM R M μ') := by
  unfold fixedRangeTm
  adv
  refine (initFixedRange_sound (R := R) (r := μ.length) n 0 _ _ (List.replicate n none)
    ?_ ?_ ?_ ?_ (FilledTo.new n) (cellsOpt_replicate n)).imp ?_
  · sto
  · sto
  · rw [List.length_replicate]; omega
  · rw [List.length_replicate]; exact hn
  · intro μ' e' hq
    obtain ⟨rfl, cs', h1, h2, h3⟩ := hq
    exact ⟨_, rfl, fun M hμ => (h3 M (by
      have h0 := SoundBut.new hμ (.farray (List.replicate n none))
      sbut)).done h1 h2⟩

/-- **`fixedRange` fills what it allocates.** -/
theorem fixedRange_RunsOwn {n : Nat} (hn : n < 2 ^ 63) : RunsOwn R (fixedRangeTm n) := by
  intro T μ S A hμ hok ht
  obtain ⟨μf, ef, hrun, r, rfl, hsnd⟩ := fixedRange_sound (R := R) hn S A hok ht
  exact fills_of_run hrun (.inl ⟨.loc, trivial, hsnd T hμ⟩)

/-- `fixedRange` is an array and not a function: a call of it has no type. -/
theorem fixedRangeTm_not_fn {S : Ctx} {n : Nat} {v : Term} {A : Ty} :
    ¬ HasType S [] (.app (fixedRangeTm n) v) A := by
  intro ht
  cases ht with
  | app hf _ =>
    cases hf with
    | app hg ha =>
      cases hg with
      | fixfn hb =>
        cases hb with
        | ite _ ht _ =>
          cases ht with
          | proj hv hfld =>
            cases hv with
            | var hl =>
              cases ha with
              | argCons h0 _ =>
                cases h0 with
                | let_ _ hnew =>
                  cases hnew
                  simp [lookup] at hl
                  rw [← hl] at hfld
                  simp [Ty.field?] at hfld

@[unfolds] theorem fixedRangeTm_subst (n : Nat) (σ : Nat → Term) :
    (fixedRangeTm n).subst σ = fixedRangeTm n := rfl

@[unfolds] theorem fixedRangeTm_rename (n : Nat) (ξ : Nat → Nat) :
    (fixedRangeTm n).rename ξ = fixedRangeTm n := rfl

/-- As a function it is called nowhere, so these say nothing. -/
theorem fixedRangeTm_FillsOwn {n : Nat} : FillsOwn R (fixedRangeTm n) :=
  fun _ _ _ _ _ _ _ _ _ _ _ ht => (fixedRangeTm_not_fn ht).elim

theorem fixedRangeTm_Keeps {n : Nat} : Keeps R (fixedRangeTm n) :=
  fun _ _ _ _ _ _ _ _ ht => (fixedRangeTm_not_fn ht).elim

theorem fixedRangeTm_InBounds {n : Nat} : InBounds R (fixedRangeTm n) :=
  fun _ _ _ _ _ _ _ _ ht => (fixedRangeTm_not_fn ht).elim

theorem fixedRangeTm_cutOk (n : Nat) : (fixedRangeTm n).cutOk R = true :=
  cutOk_of_noCut _ rfl

theorem fixedRangeTm_idxOk (n : Nat) : (fixedRangeTm n).idxOk = true := rfl

end HobbesCore
