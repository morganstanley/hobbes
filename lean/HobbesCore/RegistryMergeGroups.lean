/-
`mergeGroups` in the registry of functions that fill what they allocate.

`HobbesCore/FillMergeGroups.lean` shows what one run of the loop does. Here
the call of `mergeGroups` is taken to the loop: from the type of its argument,
each of the two arrays holds groups whose key is a `long` and whose members
are an array, so a cell, a key or a group that is read is there unless it was
not written. Then come the two things the registry asks of a function: it
fills the array it allocates, and it leaves every array that was in the store
as long as it was.
-/
import HobbesCore.InBounds
import HobbesCore.FillMergeGroups
import HobbesCore.RegistrySelectKeys

namespace HobbesCore

variable {R : Term → Prop} {K : Prim}

/-! ## What the loop's type says of its arguments -/

theorem inv_arrNil {S Γ : Ctx} {T : Ty} (h : HasType S Γ .arrNil T) : ∃ X, T = .arr X := by
  cases h
  exact ⟨_, rfl⟩

/-- A member of a cell of an array that is a member of a variable. -/
theorem inv_proj_aidx {S Γ : Ctx} {k : Bounds} {n : Nat} {l1 l2 : String} {i : Term}
    {T Rarg : Ty} (h : HasType S Γ (.proj (.aidx k (.proj (.var n) l1) i) l2) T)
    (hΓ : lookup Γ n = some (.record Rarg)) :
    ∃ Rr, Rarg.field? l1 = some (.arr (.record Rr)) ∧ Rr.field? l2 = some T := by
  cases h with
  | proj haid hf =>
    cases haid with
    | aidx ha _ =>
      cases ha with
      | proj hv hfl =>
        cases hv with
        | var hl =>
          rw [hΓ] at hl
          cases hl
          exact ⟨_, hfl, hf⟩

/-- A record of three members written to a cell of an array that is a member of a variable. -/
theorem inv_aset3 {S Γ : Ctx} {k : Bounds} {n : Nat} {l a b c : String} {i v0 v1 v2 : Term}
    {T Rarg : Ty}
    (h : HasType S Γ (.aset k (.proj (.var n) l) i
      (.recCons a v0 (.recCons b v1 (.recCons c v2 .recNil)))) T)
    (hΓ : lookup Γ n = some (.record Rarg)) :
    ∃ A0 A1 A2, Rarg.field? l = some (.arr (.record (.rowCons a A0 (.rowCons b A1
      (.rowCons c A2 .rowNil))))) ∧ HasType S Γ v1 A1 ∧ HasType S Γ v2 A2 := by
  cases h with
  | aset har _ hval =>
    cases hval with
    | recCons _ hr1 =>
      cases hr1 with
      | recCons h1 hr2 =>
        cases hr2 with
        | recCons h2 hr3 =>
          cases hr3
          cases har with
          | proj hv hfl =>
            cases hv with
            | var hl =>
              rw [hΓ] at hl
              cases hl
              exact ⟨_, _, _, hfl, h1, h2⟩

/--
The loop has a type only where each of its two arrays holds records with a
`long` for a key and an array for the members.
-/
theorem mergeGroupsStep_arg {S Γ : Ctx} {A B C D E F G : Ty}
    (h : HasType S Γ (mergeGroupsStep K) (.fn (.record (.rowCons ".f0" A (.rowCons ".f1" B
      (.rowCons ".f2" C (.rowCons ".f3" D (.rowCons ".f4" E (.rowCons ".f5" F .rowNil))))))) G)) :
    K.isArith = true ∧ ∃ Rx Ry X Y, A = .arr (.record Rx) ∧ Rx.field? ".f0" = some (.prim K) ∧
      Rx.field? ".f1" = some (.arr X) ∧ C = .arr (.record Ry) ∧
      Ry.field? ".f0" = some (.prim K) ∧ Ry.field? ".f1" = some (.arr Y) := by
  unfold mergeGroupsStep at h
  cases h with
  | fixfn hb =>
    cases hb with
    | let_ _ hb1 =>
      cases hb1 with
      | let_ _ hb2 =>
        cases hb2 with
        | ite _ _ he =>
          cases he with
          | ite _ ht2 he2 =>
            cases ht2 with
            | let_ hset2 _ =>
              cases he2 with
              | ite _ ht3 he3 =>
                cases ht3 with
                | let_ hset3 _ =>
                  cases he3 with
                  | ite hc _ _ =>
                    cases hc with
                    | op2 hsig hl hr =>
                      obtain ⟨hKa, rfl, -⟩ := cmp_sig hsig
                      obtain ⟨A0, A1, A2, hE2, h21, h22⟩ := inv_aset3 hset2 rfl
                      obtain ⟨B0, B1, B2, hE3, h31, h32⟩ := inv_aset3 hset3 rfl
                      obtain ⟨X, rfl⟩ := inv_arrNil h21
                      obtain ⟨Y, rfl⟩ := inv_arrNil h32
                      obtain ⟨Rx, hA, hkx⟩ := inv_proj_aidx hl rfl
                      obtain ⟨Ry, hC, hky⟩ := inv_proj_aidx hr rfl
                      obtain ⟨Rx', hA', hgx⟩ := inv_proj_aidx h31 rfl
                      obtain ⟨Ry', hC', hgy⟩ := inv_proj_aidx h22 rfl
                      simp [Ty.field?] at hE2 hE3 hA hC hA' hC'
                      subst hA
                      subst hC
                      subst hE2
                      cases hA'
                      cases hC'
                      cases hE3
                      exact ⟨hKa, _, _, _, _, rfl, hkx, hgx, rfl, hky, hgy⟩

/-- The cells of an array of groups, from the type of the groups. -/
theorem groupCells_of_typed {S1 : Ctx} {μ : Store} {scs : Cells} {Rx X : Ty}
    (hok1 : StoreOk S1 μ) (h0 : Rx.field? ".f0" = some (.prim K))
    (h1 : Rx.field? ".f1" = some (.arr X))
    (hct : ∀ m y, nth? scs m = some (some y) → Value y ∧ HasType S1 [] y (.record Rx)) :
    GroupCells K μ μ.length scs := by
  intro m x hx
  obtain ⟨hxv, hxt⟩ := hct m x hx
  obtain ⟨b, jb, ls, cs, k0, hr, hb, hi0, hc0⟩ := proj_shape hok1 hxv (.proj hxt h0)
  obtain ⟨b', jb', ls', cs', k1, hr', hb', hi1, hc1⟩ := proj_shape hok1 hxv (.proj hxt h1)
  obtain ⟨rfl, rfl⟩ := hr.same hr'
  rw [hb] at hb'
  cases hb'
  refine ⟨b, jb, ls, cs, k0, k1, hr, nth?_lt _ _ _ hb, hb, hi0, ?_, hi1, ?_⟩
  · rcases hc0 with hc0 | ⟨y, hc0, hy, S2, _, hyt⟩
    · exact .inl hc0
    · obtain ⟨c, rfl, hcp⟩ := canon_prim hy hyt
      exact .inr ⟨c, hc0, hcp⟩
  · rcases hc1 with hc1 | ⟨y, hc1, hy, S2, hok2, hyt⟩
    · exact .inl hc1
    · obtain ⟨g, gcs, rfl, hg, _⟩ := arr_shape hok2 hy hyt
      exact .inr ⟨g, gcs, hc1, nth?_lt _ _ _ hg, hg⟩

/-- The sum of the lengths of two arrays, where it is a length an array can have. -/
theorem int64_ofNat_add_toNat {a b : Nat} (ha : a < 2 ^ 63) (hb : b < 2 ^ 63)
    (h : 0 ≤ (Int64.ofNat a + Int64.ofNat b).toInt) :
    (Int64.ofNat a + Int64.ofNat b).toInt.toNat = a + b := by
  rw [Int64.toInt_add, Int64.toInt_ofNat_of_lt ha, Int64.toInt_ofNat_of_lt hb] at h ⊢
  simp only [Int.bmod] at h ⊢
  split at h <;> (split <;> omega)

/-! ## One run of `mergeGroups` -/

set_option maxHeartbeats 16000000 in
/--
`mergeGroups(gxs, gys)`, where it has a type: it runs to a new array with
every cell written, to an error, or to a read of what was not written, and
that only from a store where not everything its argument reaches is written.
Where it comes to the array, nothing that was in the store is changed.
-/
theorem mergeGroups_reaches {S : Ctx} {μ : Store} {v : Term} {A : Ty} (hok : StoreOk S μ)
    (hv : Value v) (ht : HasType S [] (.app (mergeGroupsG K) v) A) :
    ∃ μf ef, Steps μ (.app (mergeGroupsG K) v) μf ef ∧
      ((∃ dcs, ef = .loc μ.length ∧ nth? μf μ.length = some (.array dcs) ∧ Written dcs ∧
          (∀ T, SoundM R T μ → SoundM R T μf) ∧ (StoreCutOk R μ → StoreCutOk R μf) ∧
          (∀ l, l < μ.length → nth? μf l = nth? μ l)) ∨
        Fault .error μf ef ∨
        (Fault .unwritten μf ef ∧ ∀ T, SoundM R T μ → Framed T μ → v.Clean T → False)) := by
  have ht0 := ht
  cases ht with
  | app hf ha =>
    haveI : Closed v := ha.closedTm
    obtain ⟨hKa, Rx, Ry, X, Y, hRx0, hRx1, hRy0, hRy1, hp0, hp1⟩ : K.isArith = true ∧ ∃ Rx Ry X Y,
        Rx.field? ".f0" = some (.prim K) ∧ Rx.field? ".f1" = some (.arr X) ∧
        Ry.field? ".f0" = some (.prim K) ∧ Ry.field? ".f1" = some (.arr Y) ∧
        HasType S [] (.proj v ".f0") (.arr (.record Rx)) ∧
        HasType S [] (.proj v ".f1") (.arr (.record Ry)) := by
      have hf' := hf
      unfold mergeGroupsG at hf'
      cases hf' with
      | fixfn hbody =>
        cases hbody with
        | app hstep harg =>
          cases harg with
          | argCons h0 hr1 =>
            cases hr1 with
            | argCons _ hr2 =>
              cases hr2 with
              | argCons h2 hr3 =>
                cases hr3 with
                | argCons _ hr4 =>
                  cases hr4 with
                  | argCons _ hr5 =>
                    cases hr5 with
                    | argCons _ hnil =>
                      cases hnil
                      obtain ⟨hKa, Rx, Ry, X, Y, rfl, hx0, hx1, rfl, hy0, hy1⟩ :=
                        mergeGroupsStep_arg hstep
                      cases h0 with
                      | proj hvar0 hfld0 =>
                        cases hvar0 with
                        | var hl0 =>
                          cases hl0
                          cases h2 with
                          | proj hvar2 hfld2 =>
                            cases hvar2 with
                            | var hl2 =>
                              cases hl2
                              exact ⟨hKa, Rx, Ry, X, Y, hx0, hx1, hy0, hy1, .proj ha hfld0,
                                .proj ha hfld2⟩
    obtain ⟨b, j, ls, cs0, k0, hr, hb, hi0, hc0⟩ := proj_shape hok hv hp0
    obtain ⟨b', j', ls', cs0', k1, hr', hb', hi1, hc1⟩ := proj_shape hok hv hp1
    obtain ⟨rfl, rfl⟩ := hr.same hr'
    rw [hb] at hb'
    cases hb'
    refine (?_ : Reaches μ (.app (mergeGroupsG K) v) _) S A hok ht0
    apply Reaches.step (mergeGroupsFn_callv hv)
    rcases hc0 with hc0 | ⟨x0, hc0, hx0, S0, hok0, hx0t⟩
    · -- the first array was not written to the argument
      exact Reaches.done (.inr (.inr ⟨by flt (Fault.projUnwritten hr hb hi0 hc0),
        fun T hμ _ _ => cellsOk_no_blank _ _ (hμ.ok_rec hb (fun _ h => by cases h)) hc0⟩))
    obtain ⟨xs, scs, rfl, hxs, hsct⟩ := arr_shape hok0 hx0 hx0t
    rcases hc1 with hc1 | ⟨x1, hc1, hx1, S1, hok1, hx1t⟩
    · -- the second array was not written to the argument
      adv
      exact Reaches.done (.inr (.inr ⟨by flt (Fault.projUnwritten hr hb hi1 hc1),
        fun T hμ _ _ => cellsOk_no_blank _ _ (hμ.ok_rec hb (fun _ h => by cases h)) hc1⟩))
    obtain ⟨ys, ycs, rfl, hys, hyct⟩ := arr_shape hok1 hx1 hx1t
    have hx63 := hok.arr_lt hxs
    have hy63 := hok.arr_lt hys
    by_cases hn : 0 ≤ (Int64.ofNat scs.length + Int64.ofNat ycs.length).toInt
    case neg =>
      adv
      exact Reaches.done (.inr (.inl (by flt (Fault.newNegative (by omega)))))
    have hgx : GroupCells K μ μ.length scs := groupCells_of_typed hok0 hRx0 hRx1 hsct
    have hgy : GroupCells K μ μ.length ycs := groupCells_of_typed hok1 hRy0 hRy1 hyct
    adv
    refine (mergeGroupsStep_runs (R := R) (r := μ.length) (μ0 := μ) (xs := xs) (ys := ys)
      (scs := scs) (ycs := ycs) hKa (nth?_lt _ _ _ hxs) (nth?_lt _ _ _ hys) hgx hgy _ 0 0 0 _ _
      (List.replicate (Int64.ofNat scs.length + Int64.ofNat ycs.length).toInt.toNat none)
      ?ha ?hxs ?hys ?hr ?hsame ?hrl (Nat.zero_le _) (Nat.zero_le _) (Nat.le_refl _) ?hlen
      (FilledTo.new _) (Nat.le_refl _)).imp ?post
    case ha => sto
    case hxs => sto
    case hys => sto
    case hr => sto
    case hsame => exact fun l hl => (by grows : Ext μ _).nth_eq hl
    case hrl => exact (by grows : Ext μ _).length_le
    case hlen => rw [List.length_replicate]; exact int64_ofNat_add_toNat hx63 hy63 hn
    case post =>
      intro μ' e' hq
      rcases hq with ⟨rfl, ⟨dcs', hr', hw'⟩, htr⟩ | hq | ⟨hq, hnw⟩
      · exact .inl ⟨dcs', rfl, hr', hw',
          fun T hμ => (htr.1 (Marked T μ.length) (by snd)).done hr' hw',
          fun hc => htr.2.1 (by cok),
          fun l hl => (htr.2.2.1 l hl).trans ((by grows : Ext μ _).nth_eq hl)⟩
      · exact .inr (.inl hq)
      · refine .inr (.inr ⟨hq, fun T hμ hfr hcl => hnw ⟨⟨?_, ?_⟩, ⟨?_, ?_⟩⟩⟩)
        · have hnT : ¬ T xs := hfr.clean b _ (hr.clean hcl) hb _ (nth?_mem _ _ _ hc0)
          exact cellsOk_written _ (hμ.ok_of hxs hnT)
        · intro m x b1 jb ls1 cs1 l k hx hr1 hb1 hi hblank
          exact cellsOk_no_blank _ _ (hμ.ok_rec hb1 (fun _ h => by cases h)) hblank
        · have hnT : ¬ T ys := hfr.clean b _ (hr.clean hcl) hb _ (nth?_mem _ _ _ hc1)
          exact cellsOk_written _ (hμ.ok_of hys hnT)
        · intro m x b1 jb ls1 cs1 l k hx hr1 hb1 hi hblank
          exact cellsOk_no_blank _ _ (hμ.ok_rec hb1 (fun _ h => by cases h)) hblank

/-! ## The two proofs -/

/-- `mergeGroups` fills what it allocates. -/
theorem mergeGroups_FillsOwn : FillsOwn R (mergeGroupsG K) := by
  intro T μ v S A hμ hfr _ hcl hv hok ht
  obtain ⟨μf, ef, hrun, hq⟩ := mergeGroups_reaches (R := R) hok hv ht
  rcases hq with ⟨dcs, rfl, _, _, hs, _, _⟩ | hq | ⟨_, hno⟩
  · exact fills_of_run hrun (.inl ⟨.loc, trivial, hs T hμ⟩)
  · exact fills_of_run hrun (.inr ⟨_, hq, fun e => by cases e⟩)
  · exact (hno T hμ hfr hcl).elim

/--
`mergeGroups` leaves every array that was in the store as long as it was: the
array whose length it sets is the one it made.
-/
theorem mergeGroups_Keeps : Keeps R (mergeGroupsG K) := by
  intro μ v S A hμ _ hv hok ht μ' w hs hw
  obtain ⟨μf, ef, hrun, hq⟩ := mergeGroups_reaches (R := R) hok hv ht
  have hrest := hrun.past_value hs hw
  rcases hq with ⟨dcs, rfl, _, _, _, hc, hsame⟩ | hq | ⟨hq, _⟩
  · cases hrest with
    | refl =>
      exact ⟨fun l cs hl => ⟨cs, by rw [hsame l (nth?_lt _ _ _ hl)]; exact hl, .refl cs⟩, rfl,
        hc hμ⟩
    | step h _ => exact (Value.loc.no_step h).elim
  · cases hrest with
    | refl => exact (hw.no_fault hq).elim
    | step h _ => exact (hq.no_step h).elim
  · cases hrest with
    | refl => exact (hw.no_fault hq).elim
    | step h _ => exact (hq.no_step h).elim

/--
`mergeGroups` is never about to go outside an array: its run from a call is the one
that `mergeGroups_reaches` follows, to the new array, an error, or a read of what was
not written, and the length it sets is no more than the array it made holds.
-/
theorem mergeGroups_InBounds : InBounds R (mergeGroupsG K) :=
  inBounds_of_reaches (fun μ v S A hok hv ht => by
    obtain ⟨μf, ef, hrun, hq⟩ := mergeGroups_reaches (R := R) hok hv ht
    refine ⟨μf, ef, hrun, ?_⟩
    rcases hq with ⟨_, rfl, _⟩ | hq | ⟨hq, _⟩
    · exact .inl .loc
    · exact .inr (.inl hq)
    · exact .inr (.inr hq))

end HobbesCore
