/-
The functions that are shown to fill what they allocate, in the sense of
`HobbesCore/Programs.lean`, and the theorem of that file for them.

So far: `repeat`, `range`, `newBitvec`, `reverse` and `selectRange`.
-/
import HobbesCore.Programs
import HobbesCore.FillBitvec

namespace HobbesCore

variable {R : Term → Prop} {T : Nat → Prop}

theorem CellsOk.nth_value {S : Ctx} {cs : Cells} {Ts : List Ty} (h : CellsOk S cs Ts) :
    ∀ {k : Nat} {v : Term}, nth? cs k = some (some v) → Value v := by
  induction h with
  | nil => intro k v hk; exact (nth?_nil hk).elim
  | unwritten _ ih =>
    intro k v hk
    cases k with
    | zero => cases hk
    | succ k => exact ih hk
  | written hv _ _ ih =>
    intro k v hk
    cases k with
    | zero => cases hk; exact hv
    | succ k => exact ih hk

theorem RecRef.same {v : Term} {a k : Nat} (h : RecRef v a k) :
    ∀ {a' k' : Nat}, RecRef v a' k' → a = a' ∧ k = k' := by
  induction h with
  | loc => intro _ _ h'; cases h'; exact ⟨rfl, rfl⟩
  | tail _ ih =>
    intro _ _ h'
    cases h' with
    | tail h'' =>
      obtain ⟨rfl, rfl⟩ := ih h''
      exact ⟨rfl, rfl⟩

/--
A member of a record that has a type, in a store where everything is written,
is read: the record is there, it has the member, and the member is a value.
-/
theorem proj_reads {S : Ctx} {μ : Store} {v : Term} {l : String} {A : Ty} (hok : StoreOk S μ)
    (hv : Value v) (ht : HasType S [] (.proj v l) A) (hμ : SoundM R T μ) :
    ∃ (r j : Nat) (ls : List String) (cs : Cells) (k : Nat) (x : Term),
      RecRef v r j ∧ nth? μ r = some (.record ls cs) ∧ idx? (viewLabels ls j) l = some k ∧
      nth? cs (k + j) = some (some x) ∧ Value x ∧ ∃ S', StoreOk S' μ ∧ HasType S' [] x A := by
  rcases progress hok ht with hval | ⟨μ2, t2, hst⟩ | ⟨q, hq⟩
  · cases hval
  · cases hst with
    | projRead hr hb hi hc =>
      obtain ⟨X, hok', ht'⟩ := preservation (.projRead hr hb hi hc) hok ht
      cases ht with
      | proj hv' _ =>
        obtain ⟨a, k0, R0, hr0, hl0, _⟩ := canon_rec hv hv'
        obtain ⟨rfl, rfl⟩ := hr.same hr0
        have hobj := hok.2 _ _ _ hb hl0
        cases hobj with
        | record _ hcells =>
          exact ⟨_, _, _, _, _, _, hr, hb, hi, hc, hcells.nth_value hc, _, hok', ht'⟩
    | proj hs' => exact (hv.no_step hs').elim
  · cases hq with
    | projUnwritten hr hb hi hc =>
      exact (cellsOk_no_blank _ _ (hμ.ok_rec hb (fun _ h => by cases h)) hc).elim
    | proj hq' => exact (hv.no_fault hq').elim

/--
A term that runs to a value with everything in the store written, or to a
failure that is not a read of what was not written, is never about to read
what was not written, wherever a run of it has got to.
-/
theorem fills_of_run {μ μf : Store} {e ef : Term} (hrun : Steps μ e μf ef)
    (hend : (Value ef ∧ ef.Ok R ∧ SoundM R T μf) ∨ ∃ q, Fault q μf ef ∧ q ≠ .unwritten) :
    ∀ (μ' : Store) (e' : Term), Steps μ e μ' e' →
      ¬ Fault .unwritten μ' e' ∧ (Value e' → e'.Ok R ∧ SoundM R T μ') := by
  have hstuck : ∀ μ'' e'', ¬ Step μf ef μ'' e'' := by
    intro μ'' e'' hs
    rcases hend with ⟨hv, _⟩ | ⟨q, hq, _⟩
    · exact hv.no_step hs
    · exact hq.no_step hs
  intro μ' e' h'
  refine ⟨fun hq => ?_, fun hv' => ?_⟩
  · cases hrun.past h' hq with
    | refl =>
      rcases hend with ⟨hv, _⟩ | ⟨q, hq0, hne⟩
      · exact hv.no_fault hq
      · exact hne (hq0.kind_unique hq)
    | step hs _ => exact hstuck _ _ hs
  · cases Steps.toward hv' h' hrun with
    | refl =>
      rcases hend with ⟨_, h2⟩ | ⟨q, hq0, _⟩
      · exact h2
      · exact (hv'.no_fault hq0).elim
    | step hs _ => exact (hstuck _ _ hs).elim

/-- `repeat` fills what it allocates. -/
theorem repeat_FillsOwn : FillsOwn R repeatFn := by
  intro T μ v S A hμ hfr _ hcl hv hok ht
  obtain ⟨X, hok1, ht1⟩ := preservation (Step.betaFix hv) hok ht
  change HasType _ [] (Term.app arepeat (.argCons ".f0" (.proj v ".f0")
    (.argCons ".f1" (.lit (.long 0)) (.argCons ".f2" (.anew (.proj v ".f1")) .recNil)))) A at ht1
  cases ht1 with
  | app _ ha =>
    cases ha with
    | argCons h0 hr1 =>
      cases hr1 with
      | argCons _ hr2 =>
        cases hr2 with
        | argCons hnew _ =>
          cases hnew with
          | anew hn1 =>
            obtain ⟨b, j0, ls, cs0, k0, x, hr, hb, hi0, hc0, hx, _⟩ := proj_reads hok1 hv h0 hμ
            obtain ⟨b', j0', ls', cs0', k1, x1, hr', hb', hi1, hc1, hx1, S1, _, hx1t⟩ :=
              proj_reads hok1 hv hn1 hμ
            obtain ⟨rfl, rfl⟩ := hr.same hr'
            rw [hb] at hb'
            cases hb'
            obtain ⟨n, rfl⟩ := canon_long hx1 hx1t
            have hxo : x.Ok R :=
              cellsOk_nth _ _ _ (hμ.ok_rec hb (fun _ h => by cases h)) hc0
            by_cases hn : 0 ≤ n.toInt
            · obtain ⟨μf, l, cs, hrun, _, _, _, hsnd⟩ :=
                repeat_fills hx hok ht hv hr hb hi0 hc0 hi1 hc1 hn
              exact fills_of_run hrun (.inl ⟨.loc, trivial, hsnd R T hμ hxo⟩)
            · refine fills_of_run (μf := μ)
                (ef := .app arepeat (.argCons ".f0" x (.argCons ".f1" (.lit (.long 0))
                  (.argCons ".f2" (.anew (.lit (.long n))) .recNil)))) ?_
                (.inr ⟨.error, .appR .fixfn (.argConsR hx (.argConsR .lit
                  (.argConsL (.newNegative (by omega))))), by simp⟩)
              apply Steps.step (.betaFix hv)
              show Steps μ ((Term.app arepeat _).subst (instTm2 v repeatFn)) _ _
              rw [repeat_unfold]
              apply Steps.step (.appR .fixfn (.argConsL (.projRead hr hb hi0 hc0)))
              exact .step (.appR .fixfn (.argConsR hx (.argConsR .lit
                (.argConsL (.anew (.projRead hr hb hi1 hc1)))))) .refl

/-- `range` fills what it allocates. -/
theorem range_FillsOwn : FillsOwn R rangeFn := by
  intro T μ v S A hμ hfr _ hcl hv hok ht
  have hvt : Closed v := by
    cases ht with
    | app _ ha => exact ha.closedTm
  obtain ⟨X, hok1, ht1⟩ := preservation (rangeFn_callv hv) hok ht
  cases ht1 with
  | ite hc _ _ =>
    cases hc with
    | op2 hsig h0 h1 =>
      cases hsig
      obtain ⟨b, j, ls, cs0, k0, x0, hr, hb, hi0, hc0, hx0, S0, _, hx0t⟩ := proj_reads hok1 hv h0 hμ
      obtain ⟨b', j', ls', cs0', k1, x1, hr', hb', hi1, hc1, hx1, S1, _, hx1t⟩ :=
        proj_reads hok1 hv h1 hμ
      obtain ⟨rfl, rfl⟩ := hr.same hr'
      rw [hb] at hb'
      cases hb'
      obtain ⟨lo, rfl⟩ := canon_long hx0 hx0t
      obtain ⟨hi, rfl⟩ := canon_long hx1 hx1t
      obtain ⟨μf, ef, hrun, r, cs, rfl, _, _, hsnd⟩ :=
        range_fills (R := R) hv hr hb hi0 hc0 hi1 hc1 S A hok ht
      exact fills_of_run hrun (.inl ⟨.loc, trivial, hsnd T hμ⟩)

/-- `newBitvec` fills what it allocates; for a negative size it stops instead. -/
theorem newBitvec_FillsOwn : FillsOwn R newBitvecFn := by
  intro T μ v S A hμ hfr _ hcl hv hok ht
  cases ht with
  | app hf ha =>
    haveI : Closed v := ha.closedTm
    have hp : HasType S [] (.proj v ".f0") (.prim .long) := by
      have hf' := hf
      unfold newBitvecFn at hf'
      cases hf' with
      | fixfn hbody =>
        cases hbody with
        | let_ _ h2 =>
          cases h2 with
          | let_ hnew _ =>
            cases hnew with
            | anew hite =>
              cases hite with
              | ite hc _ _ =>
                cases hc with
                | op2 hsig hpj _ =>
                  cases hsig
                  cases hpj with
                  | proj hvar hfld =>
                    cases hvar with
                    | var hl =>
                      cases hl
                      exact .proj ha hfld
    obtain ⟨b, j, ls, cs0, k0, x0, hr, hb, hi0, hc0, hx0, S0, _, hx0t⟩ := proj_reads hok hv hp hμ
    obtain ⟨n, rfl⟩ := canon_long hx0 hx0t
    by_cases hn : 0 ≤ n.toInt
    · obtain ⟨μf, ef, hrun, r, cs, rfl, _, _, hsnd⟩ :=
        newBitvec_fills (R := R) hv hr hb hi0 hc0 hn S A hok (.app hf ha)
      exact fills_of_run hrun (.inl ⟨.loc, trivial, hsnd T hμ⟩)
    · obtain ⟨μf, ef, hrun, hq⟩ :=
        newBitvec_negative hv hr hb hi0 hc0 (by omega) S A hok (.app hf ha)
      exact fills_of_run hrun (.inr ⟨.error, hq, by simp⟩)

theorem cellsOk_written : ∀ (cs : Cells), cellsOk R cs →
    ∀ m, m < cs.length → ∃ v, nth? cs m = some (some v)
  | [], _, m, hm => absurd hm (Nat.not_lt_zero m)
  | none :: _, h, _, _ => h.elim
  | some v :: cs, h, m, hm => by
    cases m with
    | zero => exact ⟨v, rfl⟩
    | succ m => exact cellsOk_written cs h.2 m (Nat.lt_of_succ_lt_succ hm)

/--
A member of a record that is an array, in a store where everything is
written, is read as an array there with every cell written.
-/
theorem proj_reads_array {S : Ctx} {μ : Store} {v : Term} {l : String} {A : Ty}
    (hok : StoreOk S μ) (hv : Value v) (ht : HasType S [] (.proj v l) (.arr A))
    (hμ : SoundM R T μ) (hfr : Framed T μ) (hcl : v.Clean T) :
    ∃ (r j : Nat) (ls : List String) (cs : Cells) (k xs : Nat) (scs : Cells),
      RecRef v r j ∧ nth? μ r = some (.record ls cs) ∧ idx? (viewLabels ls j) l = some k ∧
      nth? cs (k + j) = some (some (.loc xs)) ∧ nth? μ xs = some (.array scs) ∧ Written scs := by
  obtain ⟨r, j, ls, cs, k, x, hr, hb, hi, hc, hx, S0, hok0, hxt⟩ := proj_reads hok hv ht hμ
  obtain ⟨xs, rfl, hl⟩ := canon_arr hx hxt
  have hlt : xs < μ.length := by
    rw [hok0.1]; rw [lookup_eq_nth?] at hl; exact nth?_lt _ _ _ hl
  obtain ⟨o, ho⟩ := nth?_of_lt μ xs hlt
  have hnT : ¬ T xs := hfr.clean r _ (hr.clean hcl) hb _ (nth?_mem _ _ _ hc)
  cases hok0.2 _ _ _ ho hl with
  | array _ =>
    exact ⟨r, j, ls, cs, k, xs, _, hr, hb, hi, hc, ho, cellsOk_written _ (hμ.ok_of ho hnT)⟩

/-- `reverse` fills what it allocates. -/
theorem reverse_FillsOwn : FillsOwn R reverseFn := by
  intro T μ v S A hμ hfr _ hcl hv hok ht
  cases ht with
  | app hf ha =>
    haveI : Closed v := ha.closedTm
    have hp : ∃ A0, HasType S [] (.proj v ".f0") (.arr A0) := by
      have hf' := hf
      unfold reverseFn at hf'
      cases hf' with
      | fixfn hbody =>
        cases hbody with
        | let_ hlen _ =>
          cases hlen with
          | alen hpj =>
            cases hpj with
            | proj hvar hfld =>
              cases hvar with
              | var hl =>
                cases hl
                exact ⟨_, .proj ha hfld⟩
    obtain ⟨A0, hp⟩ := hp
    obtain ⟨b, j, ls, cs0, k0, xs, scs, hr, hb, hi0, hc0, hxs, hsw⟩ := proj_reads_array hok hv hp hμ hfr hcl
    by_cases hn : 0 ≤ (Int64.ofNat scs.length).toInt
    · obtain ⟨μf, ef, hrun, r, cs, rfl, _, _, hsnd⟩ :=
        reverse_fills (R := R) hv hr hb hi0 hc0 hxs hsw hn S A hok (.app hf ha)
      exact fills_of_run hrun (.inl ⟨.loc, trivial, hsnd T hμ⟩)
    · obtain ⟨μf, ef, hrun, hq⟩ :=
        reverse_negative hv hr hb hi0 hc0 hxs (by omega) S A hok (.app hf ha)
      exact fills_of_run hrun (.inr ⟨.error, hq, by simp⟩)

theorem minL_arg {S Γ : Ctx} {A B C : Ty}
    (h : HasType S Γ minL (.fn (.record (.rowCons ".f0" A (.rowCons ".f1" B .rowNil))) C)) :
    A = .prim .long ∧ B = .prim .long := by
  unfold minL at h
  cases h with
  | fixfn hb =>
    cases hb with
    | ite hc _ _ =>
      cases hc with
      | op2 hsig h0 h1 =>
        cases hsig
        cases h0 with
        | proj hv0 hf0 =>
          cases hv0 with
          | var hl0 =>
            cases hl0
            cases h1 with
            | proj hv1 hf1 =>
              cases hv1 with
              | var hl1 =>
                cases hl1
                simp [Ty.field?] at hf0 hf1
                exact ⟨hf0, hf1⟩

theorem maxL_arg {S Γ : Ctx} {A B C : Ty}
    (h : HasType S Γ maxL (.fn (.record (.rowCons ".f0" A (.rowCons ".f1" B .rowNil))) C)) :
    A = .prim .long ∧ B = .prim .long := by
  unfold maxL at h
  cases h with
  | fixfn hb =>
    cases hb with
    | ite hc _ _ =>
      cases hc with
      | op2 hsig h0 h1 =>
        cases hsig
        cases h0 with
        | proj hv0 hf0 =>
          cases hv0 with
          | var hl0 =>
            cases hl0
            cases h1 with
            | proj hv1 hf1 =>
              cases hv1 with
              | var hl1 =>
                cases hl1
                simp [Ty.field?] at hf0 hf1
                exact ⟨hf0, hf1⟩

/-- `selectRange` fills what it allocates. -/
theorem selectRange_FillsOwn : FillsOwn R selectRangeFn := by
  intro T μ v S A hμ hfr _ hcl hv hok ht
  cases ht with
  | app hf ha =>
    haveI : Closed v := ha.closedTm
    have hp : (∃ A0, HasType S [] (.proj v ".f0") (.arr A0)) ∧
        HasType S [] (.proj v ".f1") (.prim .long) ∧
        HasType S [] (.proj v ".f2") (.prim .long) := by
      have hf' := hf
      unfold selectRangeFn at hf'
      cases hf' with
      | fixfn hbody =>
        cases hbody with
        | let_ h1 h2 =>
          cases h1 with
          | app hmin harg =>
            cases harg with
            | argCons ha0 hrest =>
              cases hrest with
              | argCons hpj2 hnil =>
                cases hnil
                obtain ⟨-, rfl⟩ := minL_arg hmin
                cases ha0 with
                | alen hpj0 =>
                  cases hpj0 with
                  | proj hvar0 hfld0 =>
                    cases hvar0 with
                    | var hl0 =>
                      cases hl0
                      cases hpj2 with
                      | proj hvar2 hfld2 =>
                        cases hvar2 with
                        | var hl2 =>
                          cases hl2
                          cases h2 with
                          | let_ h3 _ =>
                            cases h3 with
                            | app hmin' harg' =>
                              cases harg' with
                              | argCons hmx _ =>
                                cases hmx with
                                | app hmax hargm =>
                                  cases hargm with
                                  | argCons _ hrm =>
                                    cases hrm with
                                    | argCons hpj1 hnil' =>
                                      cases hnil'
                                      obtain ⟨-, rfl⟩ := maxL_arg hmax
                                      cases hpj1 with
                                      | proj hvar1 hfld1 =>
                                        cases hvar1 with
                                        | var hl1 =>
                                          cases hl1
                                          exact ⟨⟨_, .proj ha hfld0⟩, .proj ha hfld1, .proj ha hfld2⟩
    obtain ⟨⟨A0, hp0⟩, hp1, hp2⟩ := hp
    obtain ⟨b, j, ls, cs0, k0, xs, scs, hr, hb, hi0, hc0, hxs, hsw⟩ :=
      proj_reads_array hok hv hp0 hμ hfr hcl
    obtain ⟨b1, j1, ls1, cs1, k1, x1, hr1, hb1, hi1, hc1, hx1, S1, _, hx1t⟩ :=
      proj_reads hok hv hp1 hμ
    obtain ⟨rfl, rfl⟩ := hr.same hr1
    rw [hb] at hb1
    cases hb1
    obtain ⟨b2, j2, ls2, cs2, k2, x2, hr2, hb2, hi2, hc2, hx2, S2, _, hx2t⟩ :=
      proj_reads hok hv hp2 hμ
    obtain ⟨rfl, rfl⟩ := hr.same hr2
    rw [hb] at hb2
    cases hb2
    obtain ⟨iv, rfl⟩ := canon_long hx1 hx1t
    obtain ⟨ev, rfl⟩ := canon_long hx2 hx2t
    obtain ⟨μf, ef, hrun, r, cs, rfl, _, _, hsnd⟩ :=
      selectRange_fills (R := R) hv hr hb hi0 hc0 hi1 hc1 hi2 hc2 hxs hsw S A hok (.app hf ha)
    exact fills_of_run hrun (.inl ⟨.loc, trivial, hsnd T hμ⟩)

/-- The functions that are shown here to fill what they allocate. -/
def Filling (F : Term) : Prop :=
  F = repeatFn ∨ F = rangeFn ∨ F = newBitvecFn ∨ F = reverseFn ∨ F = selectRangeFn

/--
**A program whose only allocations are by `repeat`, `range`, `newBitvec`,
`reverse` and `selectRange` never reads what was not written.** A closed,
well-typed program with no `newArray` and no `newPrim` but those inside these
functions, however long it runs, is never about to read a cell or a member
that was not written.
-/
theorem filling_programs_never_unwritten {μ' : Store} {e e' : Term} {T : Ty}
    (hs : Steps [] e μ' e') (ht : HasType [] [] e T) (he : e.Ok Filling) :
    ¬ Fault .unwritten μ' e' :=
  ok_never_unwritten (R := Filling)
    (fun F h => by
      rcases h with rfl | rfl | rfl | rfl | rfl <;> exact ⟨fun _ => rfl, fun _ => rfl⟩)
    (fun F h => by
      rcases h with rfl | rfl | rfl | rfl | rfl
      · exact repeat_FillsOwn
      · exact range_FillsOwn
      · exact newBitvec_FillsOwn
      · exact reverse_FillsOwn
      · exact selectRange_FillsOwn) hs ht he

end HobbesCore
