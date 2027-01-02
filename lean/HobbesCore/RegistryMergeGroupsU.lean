/-
`mergeGroups` at keys compared by a function that answers `false` whatever it
is called with (`HobbesCore/FillMergeGroupsU.lean`): it fills what it
allocates, it keeps the store sound and its cuts in bounds, and it reads and
writes in bounds. The proofs are those of `HobbesCore/RegistryMergeGroups.lean`
with the loop of `mergeGroupsStepU_runs` in them, and they are for keys of any
type.
-/
import HobbesCore.RegistryMergeGroups
import HobbesCore.FillMergeGroupsU

namespace HobbesCore

variable {R : Term → Prop}

/--
The loop has a type only where each of its two arrays holds records with a
key and an array for the members.
-/
theorem mergeGroupsStepU_arg {S Γ : Ctx} {A B C D E F G : Ty}
    (h : HasType S Γ mergeGroupsStepU (.fn (.record (.rowCons ".f0" A (.rowCons ".f1" B
      (.rowCons ".f2" C (.rowCons ".f3" D (.rowCons ".f4" E (.rowCons ".f5" F .rowNil))))))) G)) :
    ∃ Rx Ry X Y KA KB, A = .arr (.record Rx) ∧ Rx.field? ".f0" = some KA ∧
      Rx.field? ".f1" = some (.arr X) ∧ C = .arr (.record Ry) ∧
      Ry.field? ".f0" = some KB ∧ Ry.field? ".f1" = some (.arr Y) := by
  unfold mergeGroupsStepU at h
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
                    | app _ harg =>
                      cases harg with
                      | argCons hl hr1 =>
                      cases hr1 with
                      | argCons hr _ =>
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
                      exact ⟨_, _, _, _, _, _, rfl, hkx, hgx, rfl, hky, hgy⟩

/-- The cells of an array of groups, from the type of the groups. -/
theorem groupCellsU_of_typed {S1 : Ctx} {μ : Store} {scs : Cells} {Rx X KA : Ty}
    (hok1 : StoreOk S1 μ) (h0 : Rx.field? ".f0" = some KA)
    (h1 : Rx.field? ".f1" = some (.arr X))
    (hct : ∀ m y, nth? scs m = some (some y) → Value y ∧ HasType S1 [] y (.record Rx)) :
    GroupCellsU μ μ.length scs := by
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
    · exact .inr ⟨y, hc0, hy⟩
  · rcases hc1 with hc1 | ⟨y, hc1, hy, S2, hok2, hyt⟩
    · exact .inl hc1
    · obtain ⟨g, gcs, rfl, hg, _⟩ := arr_shape hok2 hy hyt
      exact .inr ⟨g, gcs, hc1, nth?_lt _ _ _ hg, hg⟩

set_option maxHeartbeats 16000000 in
/--
`mergeGroups(gxs, gys)` at keys compared by a function that answers `false`,
where it has a type: it runs to a new array with
every cell written, to an error, or to a read of what was not written, and
that only from a store where not everything its argument reaches is written.
Where it comes to the array, nothing that was in the store is changed.
-/
theorem mergeGroupsU_reaches {S : Ctx} {μ : Store} {v : Term} {A : Ty} (hok : StoreOk S μ)
    (hv : Value v) (ht : HasType S [] (.app mergeGroupsUFn v) A) :
    ∃ μf ef, Steps μ (.app mergeGroupsUFn v) μf ef ∧
      ((∃ dcs, ef = .loc μ.length ∧ nth? μf μ.length = some (.array dcs) ∧ Written dcs ∧
          (∀ T, SoundM R T μ → SoundM R T μf) ∧ (StoreCutOk R μ → StoreCutOk R μf) ∧
          (∀ l, l < μ.length → nth? μf l = nth? μ l)) ∨
        Fault .error μf ef ∨
        (Fault .unwritten μf ef ∧ ∀ T, SoundM R T μ → Framed T μ → v.Clean T → False)) := by
  have ht0 := ht
  cases ht with
  | app hf ha =>
    haveI : Closed v := ha.closedTm
    obtain ⟨Rx, Ry, X, Y, KA, KB, hRx0, hRx1, hRy0, hRy1, hp0, hp1⟩ : ∃ Rx Ry X Y KA KB,
        Rx.field? ".f0" = some KA ∧ Rx.field? ".f1" = some (.arr X) ∧
        Ry.field? ".f0" = some KB ∧ Ry.field? ".f1" = some (.arr Y) ∧
        HasType S [] (.proj v ".f0") (.arr (.record Rx)) ∧
        HasType S [] (.proj v ".f1") (.arr (.record Ry)) := by
      have hf' := hf
      unfold mergeGroupsUFn at hf'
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
                      obtain ⟨Rx, Ry, X, Y, KA, KB, rfl, hx0, hx1, rfl, hy0, hy1⟩ :=
                        mergeGroupsStepU_arg hstep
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
                              exact ⟨Rx, Ry, X, Y, KA, KB, hx0, hx1, hy0, hy1, .proj ha hfld0,
                                .proj ha hfld2⟩
    obtain ⟨b, j, ls, cs0, k0, hr, hb, hi0, hc0⟩ := proj_shape hok hv hp0
    obtain ⟨b', j', ls', cs0', k1, hr', hb', hi1, hc1⟩ := proj_shape hok hv hp1
    obtain ⟨rfl, rfl⟩ := hr.same hr'
    rw [hb] at hb'
    cases hb'
    refine (?_ : Reaches μ (.app mergeGroupsUFn v) _) S A hok ht0
    apply Reaches.step (mergeGroupsUFn_callv hv)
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
    have hgx : GroupCellsU μ μ.length scs := groupCellsU_of_typed hok0 hRx0 hRx1 hsct
    have hgy : GroupCellsU μ μ.length ycs := groupCellsU_of_typed hok1 hRy0 hRy1 hyct
    adv
    refine (mergeGroupsStepU_runs (R := R) (r := μ.length) (μ0 := μ) (xs := xs) (ys := ys)
      (scs := scs) (ycs := ycs) (nth?_lt _ _ _ hxs) (nth?_lt _ _ _ hys) hgx hgy _ 0 0 0 _ _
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

/-- `mergeGroups` at such keys fills what it allocates. -/
theorem mergeGroupsU_FillsOwn : FillsOwn R mergeGroupsUFn := by
  intro T μ v S A hμ hfr _ hcl hv hok ht
  obtain ⟨μf, ef, hrun, hq⟩ := mergeGroupsU_reaches (R := R) hok hv ht
  rcases hq with ⟨dcs, rfl, _, _, hs, _, _⟩ | hq | ⟨_, hno⟩
  · exact fills_of_run hrun (.inl ⟨.loc, trivial, hs T hμ⟩)
  · exact fills_of_run hrun (.inr ⟨_, hq, fun e => by cases e⟩)
  · exact (hno T hμ hfr hcl).elim

/--
`mergeGroups` leaves every array that was in the store as long as it was: the
array whose length it sets is the one it made.
-/
theorem mergeGroupsU_Keeps : Keeps R mergeGroupsUFn := by
  intro μ v S A hμ _ hv hok ht μ' w hs hw
  obtain ⟨μf, ef, hrun, hq⟩ := mergeGroupsU_reaches (R := R) hok hv ht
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
that `mergeGroupsU_reaches` follows, to the new array, an error, or a read of what was
not written, and the length it sets is no more than the array it made holds.
-/
theorem mergeGroupsU_InBounds : InBounds R mergeGroupsUFn :=
  inBounds_of_reaches (fun μ v S A hok hv ht => by
    obtain ⟨μf, ef, hrun, hq⟩ := mergeGroupsU_reaches (R := R) hok hv ht
    refine ⟨μf, ef, hrun, ?_⟩
    rcases hq with ⟨_, rfl, _⟩ | hq | ⟨hq, _⟩
    · exact .inl .loc
    · exact .inr (.inl hq)
    · exact .inr (.inr hq))

end HobbesCore
