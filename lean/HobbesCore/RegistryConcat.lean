/-
`concat` fills what it allocates, in the sense of `HobbesCore/Programs.lean`.

It sizes its array by the sum of the lengths it read of the arrays it is
given, and writes a cell for each of their cells
(`HobbesCore/FillConcat.lean`). Where the sum is not a `long` it is made a
negative number, and the run stops with an error at `newArray`. No array has
2^63 cells (`StoreOk.arr_lt`), so each length is read as it is.
-/
import HobbesCore.RegistryFilter
import HobbesCore.FillConcat

namespace HobbesCore

variable {R : Term → Prop} {T : Nat → Prop}

/-- What `copyRange` copies out of is an array. -/
theorem copyRange_arg {S Γ : Ctx} {X F : Ty} (h : HasType S Γ copyRangeFn (.fn X F)) :
    ∃ A0 Rw, X = .record Rw ∧ Rw.field? ".f2" = some (.arr A0) := by
  unfold copyRangeFn at h
  cases h with
  | fixfn hb =>
    cases hb with
    | ite _ _ he =>
      cases he with
      | let_ hset _ =>
        cases hset with
        | aset _ _ hv =>
          cases hv with
          | aidx hx _ =>
            cases hx with
            | proj hv0 hf0 =>
              cases hv0 with
              | var hl0 =>
                cases hl0
                exact ⟨_, _, rfl, hf0⟩

/-- What `concatInto` copies the arrays out of is an array of arrays. -/
theorem concatInto_arg {S Γ : Ctx} {A B C D E F : Ty}
    (h : HasType S Γ concatIntoFn (.fn (.record (.rowCons ".f0" A (.rowCons ".f1" B
      (.rowCons ".f2" C (.rowCons ".f3" D (.rowCons ".f4" E .rowNil)))))) F)) :
    ∃ A0, A = .arr (.arr A0) := by
  unfold concatIntoFn at h
  cases h with
  | fixfn hb =>
    cases hb with
    | ite _ _ he =>
      cases he with
      | let_ hidx hrest =>
        cases hidx with
        | aidx hxs _ =>
          cases hxs with
          | proj hv0 hf0 =>
            cases hv0 with
            | var hl0 =>
              cases hl0
              cases hrest with
              | let_ _ hrest =>
                cases hrest with
                | let_ hcopy _ =>
                  cases hcopy with
                  | app hcr harg =>
                    obtain ⟨A0, Rw, hR, hf2⟩ := copyRange_arg hcr
                    cases harg with
                    | argCons _ ha1 =>
                      cases ha1 with
                      | argCons _ ha2 =>
                        cases ha2 with
                        | argCons hv1 _ =>
                          cases hv1 with
                          | var hl1 =>
                            cases hl1
                            cases hR
                            simp [Ty.field?] at hf0 hf2
                            subst hf0
                            subst hf2
                            exact ⟨_, rfl⟩

/-- `concat` fills what it allocates, or stops with an error. -/
theorem concat_FillsOwn : FillsOwn R concatFn := by
  intro T μ v S A hμ hfr _ hcl hv hok ht
  cases ht with
  | app hf ha =>
    haveI : Closed v := ha.closedTm
    have hp : ∃ A0, HasType S [] (.proj v ".f0") (.arr (.arr A0)) := by
      have hf' := hf
      unfold concatFn at hf'
      cases hf' with
      | fixfn hbody =>
        cases hbody with
        | let_ _ hrest =>
          cases hrest with
          | app hinto harg =>
            cases harg with
            | argCons h0 ha1 =>
              cases ha1 with
              | argCons _ ha2 =>
                cases ha2 with
                | argCons _ ha3 =>
                  cases ha3 with
                  | argCons _ ha4 =>
                    cases ha4 with
                    | argCons _ hnil =>
                      cases hnil
                      obtain ⟨A0, rfl⟩ := concatInto_arg hinto
                      cases h0 with
                      | proj hvar0 hfld0 =>
                        cases hvar0 with
                        | var hl0 =>
                          cases hl0
                          exact ⟨A0, .proj ha hfld0⟩
    obtain ⟨A0, hp0⟩ := hp
    obtain ⟨b, j, ls, cs0, k0, xss, xcs, hr, hb, hi0, hc0, hxs, hxw, hnT, S', hok', hcellT⟩ :=
      proj_reads_array hok hv hp0 hμ hfr hcl
    let len : Nat → Nat := fun k => match nth? xcs k with
      | some (some (.loc x)) => (match nth? μ x with
        | some (.array c) => c.length
        | _ => 0)
      | _ => 0
    have hrows : Rows μ xcs len μ.length := fun k hk => by
      obtain ⟨x, hx⟩ := hxw k hk
      obtain ⟨hxv, hxt⟩ := hcellT k x hx
      obtain ⟨l, rfl, hl⟩ := canon_arr hxv hxt
      have hlt : l < μ.length := by
        rw [hok'.1]; rw [lookup_eq_nth?] at hl; exact nth?_lt _ _ _ hl
      obtain ⟨o, ho⟩ := nth?_of_lt μ l hlt
      have hnl : ¬ T l := hfr.clean xss _ hnT hxs _ (nth?_mem _ _ _ hx)
      cases hok'.2 _ _ _ ho hl with
      | array hcells =>
        exact ⟨l, _, hx, ho, cellsOk_written _ (hμ.ok_of ho hnl), by simp [len, hx, ho], hlt⟩
    have hN := hok.arr_lt hxs
    have hlen63 : ∀ k, k < xcs.length → len k < 2 ^ 63 := fun k hk => by
      obtain ⟨x, c, _, hxc, _, hcl', _⟩ := hrows k hk
      rw [← hcl']; exact hok.arr_lt hxc
    obtain ⟨μf, ef, hrun, hq⟩ :=
      concat_fills (R := R) hv hr hb hi0 hc0 hxs hrows hN hlen63 S A hok (.app hf ha)
    rcases hq with ⟨r, cs, rfl, _, _, hsnd⟩ | ⟨hq, _⟩
    · exact fills_of_run hrun (.inl ⟨.loc, trivial, hsnd T hμ⟩)
    · exact fills_of_run hrun (.inr ⟨.error, hq, by simp⟩)

end HobbesCore
