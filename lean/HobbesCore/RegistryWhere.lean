/-
`whereB` and `selectB` among the functions that fill what they allocate, and
among those that leave the arrays they were handed as long as they were.

`HobbesCore/FillWhere.lean` has the functions they call and
`HobbesCore/FillWhereLoop.lean` their loops. Here the hypotheses of the loops
are taken from the type of the call alone: a store that has the argument's
type has an array of bytes where the bit vector is looked for (and, for
`selectB`, an array where the elements are), each cell written or not. So
there is one run of each from any such store (`whereB_reaches`,
`selectB_reaches`), and it ends at the new array, at an error, or at a read
of what was not written, which no store where everything is written has.

The array is made with as many cells as `counts` says, which is whatever the
table of bit counts makes it. Nothing here is about how many that is: every
write is a checked one to the cell after the last one written, and the array
is cut to the cells that were written. A table that counted too few would
make the functions stop with an error; it would not make them hand back a
cell that was not written.
-/
import HobbesCore.FillWhereLoop

namespace HobbesCore

variable {R : Term → Prop} {T : Nat → Prop}

/-- `bvLength` is of an array of bytes. -/
theorem bvLength_arg {S Γ : Ctx} {A G : Ty}
    (h : HasType S Γ bvLengthFn (.fn (.record (.rowCons ".f0" A .rowNil)) G)) :
    A = .arr (.prim .byte) := by
  unfold bvLengthFn at h
  cases h with
  | fixfn hb =>
    cases hb with
    | let_ h1 h2 =>
      cases h2 with
      | app _ ha =>
        cases ha with
        | argCons _ hr =>
          cases hr with
          | argCons hite _ =>
            cases hite with
            | ite hc _ _ =>
              cases hc with
              | op2 hsig hl _ =>
                cases hsig
                cases hl with
                | aidx harr _ =>
                  cases harr with
                  | var hl0 =>
                    cases hl0
                    cases h1 with
                    | proj hv hf =>
                      cases hv with
                      | var hl1 =>
                        cases hl1
                        simp [Ty.field?] at hf
                        exact hf

/-- `selectBStep` is of an array to take the elements from. -/
theorem selectBStep_arg {S Γ : Ctx} {A B C D E F G : Ty}
    (h : HasType S Γ selectBStepFn (.fn (.record (.rowCons ".f0" A (.rowCons ".f1" B
      (.rowCons ".f2" C (.rowCons ".f3" D (.rowCons ".f4" E (.rowCons ".f5" F .rowNil))))))) G)) :
    ∃ A0, A = .arr A0 := by
  unfold selectBStepFn at h
  cases h with
  | fixfn hb =>
    cases hb with
    | ite _ _ he =>
      cases he with
      | ite _ ht _ =>
        cases ht with
        | ite _ _ ht =>
          cases ht with
          | let_ hset _ =>
            cases hset with
            | aset _ _ hv =>
              cases hv with
              | app hel harg =>
                cases harg with
                | argCons h0 hr1 =>
                  cases hr1 with
                  | argCons _ hnil =>
                    cases hnil
                    unfold elementFn at hel
                    cases hel with
                    | fixfn hb2 =>
                      cases hb2 with
                      | aidx harr _ =>
                        cases harr with
                        | proj hv2 hf2 =>
                          cases hv2 with
                          | var hl2 =>
                            cases hl2
                            simp [Ty.field?] at hf2
                            cases h0 with
                            | proj hv0 hf0 =>
                              cases hv0 with
                              | var hl0 =>
                                cases hl0
                                simp [Ty.field?] at hf0
                                exact ⟨_, hf0.trans hf2⟩

/-- The registry's ending of a run, from the ending of the loop that filled the array at `r`. -/
theorem fill_ends {μ μ2 μ' : Store} {e' : Term} {n : Nat} {N : Prop}
    (h2 : Tr R μ.length μ μ2)
    (hq : Outc (fun μ' e' => e' = .loc μ2.length ∧
        (∃ dcs', nth? μ' μ2.length = some (.array dcs') ∧ Written dcs') ∧
        Tr R μ2.length (μ2 ++ [.array (List.replicate n none)]) μ') N μ' e') :
    Outc (fun μf ef => ∃ a, ef = .loc a ∧
        (∀ T, SoundM R T μ → SoundM R T μf) ∧ (StoreCutOk R μ → StoreCutOk R μf) ∧
        (∀ l, l < μ.length → nth? μf l = nth? μ l)) N μ' e' := by
  rcases hq with ⟨rfl, ⟨dcs', hr', hw'⟩, htr⟩ | hq | hq
  · refine .inl ⟨_, rfl, fun T hμ => (htr.1 (Marked T μ2.length) ((h2.1 T hμ).new n)).done hr' hw',
      fun hc => htr.2.1 ((h2.2.1 hc).alloc (cellsCutOk_replicate n)), fun l hl => ?_⟩
    have hl2 : l < μ2.length := Nat.lt_of_lt_of_le hl h2.2.2.2
    exact ((htr.2.2.1 l hl2).trans (nth?_append_lt μ2 _ hl2)).trans (h2.2.2.1 l hl)
  · exact .inr (.inl hq)
  · exact .inr (.inr hq)

set_option maxHeartbeats 4000000 in
/--
`whereB(bv)`, where it has a type: it runs to a new array with every cell
written, to an error, or to a read of what was not written, and that only
from a store where not everything its argument reaches is written. Where it
comes to the array, nothing that was in the store is changed. The table of
bit counts is any array of bytes that is written out.
-/
theorem whereB_reaches {bs : List UInt8} (hbs : bs.length < 2 ^ 63) {S : Ctx} {μ : Store}
    {v : Term} {A : Ty} (hok : StoreOk S μ) (hv : Value v)
    (ht : HasType S [] (.app (whereBG (byteLit bs)) v) A) :
    ∃ μf ef, Steps μ (.app (whereBG (byteLit bs)) v) μf ef ∧
      ((∃ a, ef = .loc a ∧
          (∀ T, SoundM R T μ → SoundM R T μf) ∧ (StoreCutOk R μ → StoreCutOk R μf) ∧
          (∀ l, l < μ.length → nth? μf l = nth? μ l)) ∨
        Fault .error μf ef ∨
        (Fault .unwritten μf ef ∧ ∀ T, SoundM R T μ → Framed T μ → v.Clean T → False)) := by
  have ht0 := ht
  cases ht with
  | app hf ha =>
    haveI : Closed v := ha.closedTm
    have hp0 : HasType S [] (.proj v ".f0") (.arr (.prim .byte)) := by
      have hf' := hf
      unfold whereBG at hf'
      cases hf' with
      | fixfn hbody =>
        cases hbody with
        | app hstep harg =>
          cases harg with
          | argCons h0 hr1 =>
            cases hr1 with
            | argCons _ hr2 =>
              cases hr2 with
              | argCons h2 _ =>
                cases h2 with
                | app hbl hbarg =>
                  cases hbarg with
                  | argCons hp hnil =>
                    cases hnil
                    have hA := bvLength_arg hbl
                    subst hA
                    cases hp with
                    | proj hvar hfld =>
                      cases hvar with
                      | var hl =>
                        cases hl
                        exact .proj ha hfld
    obtain ⟨b, j, ls, cs0, k0, hr, hb, hi0, hc0⟩ := proj_shape hok hv hp0
    refine (?_ : Reaches μ (.app (whereBG (byteLit bs)) v) (Outc (fun μf ef => ∃ a, ef = .loc a ∧
          (∀ T, SoundM R T μ → SoundM R T μf) ∧ (StoreCutOk R μ → StoreCutOk R μf) ∧
          (∀ l, l < μ.length → nth? μf l = nth? μ l))
        (∀ T, SoundM R T μ → Framed T μ → v.Clean T → False))) S A hok ht0
    advcall
    rcases hc0 with hc0 | ⟨x0, hc0, hx0, S0, hok0, hx0t⟩
    · -- the bit vector was not written to the argument
      exact Reaches.done (.inr (.inr ⟨.appR .fixfn (.argConsL
        (Fault.projUnwritten hr hb hi0 hc0)),
        fun T hμ _ _ => cellsOk_no_blank _ _ (hμ.ok_rec hb (fun _ h => by cases h)) hc0⟩))
    obtain ⟨bv, bcs, rfl, hbv, hbt⟩ := arr_shape hok0 hx0 hx0t
    have hlit : LitCells bcs := fun m x hx => by
      obtain ⟨hxv, hxt⟩ := hbt m x hx
      obtain ⟨c, rfl, _⟩ := canon_prim hxv hxt
      exact ⟨c, rfl⟩
    have hN : ¬ Written bcs → ∀ T, SoundM R T μ → Framed T μ → v.Clean T → False :=
      fun hnw T hμ hfr hcl => hnw (cellsOk_written _ (hμ.ok_of hbv
        (hfr.clean b _ (hr.clean hcl) hb _ (nth?_mem _ _ _ hc0))))
    have hr0 : μ.length ≤ μ.length := Nat.le_refl _
    adv
    fo (apply Foc.sub (bvLength_runs (R := R) (r := μ.length) (μ0 := μ) ?ha ?hbv hlit hN ?h0 hr0))
    case ha => sto
    case hbv => sto
    case h0 => trb
    intro μ1 e1 hq
    obtain ⟨⟨ev, rfl⟩, h1, hext⟩ := hq
    bt
    have hext1 : Ext μ μ1 := Ext.trans (by grows) hext
    have hb1 := hext1.nth hb
    have hbv1 := hext1.nth hbv
    adv
    fo (apply Foc.sub (counts_runs (R := R) (r := μ.length) (μ0 := μ) hbs hlit hN hr0
      (gap (Int64.ofNat bcs.length) 1) 1 ?cnew _ _ ?ha ?hbv ?h0 (Nat.le_refl _)))
    case ha => sto
    case hbv => sto
    case h0 => trb
    intro μ2 e2 hq
    obtain ⟨⟨cn, rfl⟩, h2, hext2⟩ := hq
    bt
    fo (apply Foc.anewC; val)
    intro n hn
    bt
    have hle2 : μ.length ≤ μ2.length := h2.2.2.2
    have hbr : bv ≠ μ2.length := Nat.ne_of_lt (Nat.lt_of_lt_of_le (nth?_lt _ _ _ hbv) hle2)
    have hra : μ2.length ≤ (μ2 ++ [Obj.array (List.replicate n.toInt.toNat none)]).length := by
      simp
    have h0z : (0 : Int64).toInt.toNat = 0 := by decide
    adv
    refine (whereBs_runs (R := R) (r := μ2.length) (bv := bv) (bcs := bcs) (ev := ev)
      (μ0 := μ2 ++ [.array (List.replicate n.toInt.toNat none)]) hbr hN hra (gap ev 0) 0 0 _ _
      (List.replicate n.toInt.toNat none) ?ha ?hbv ?hr ?hlt (by decide) ?hwl ?hf ?h0
      (Nat.le_refl _)).imp ?post
    case ha => sto
    case hbv => sto
    case hr => sto
    case hlt =>
      rw [List.length_replicate]
      have := Int64.toInt_lt n
      omega
    case hwl => rw [h0z]; exact Nat.zero_le _
    case hf => rw [h0z]; exact FilledTo.new _
    case h0 => trb
    case post => exact fun μ' e' hq => fill_ends h2 hq

set_option maxHeartbeats 4000000 in
/--
`selectB(xs, idxs)`, where it has a type: it runs to a new array with every
cell written, to an error, or to a read of what was not written, and that
only from a store where not everything its argument reaches is written.
Where it comes to the array, nothing that was in the store is changed.
-/
theorem selectB_reaches {bs : List UInt8} (hbs : bs.length < 2 ^ 63) {S : Ctx} {μ : Store}
    {v : Term} {A : Ty} (hok : StoreOk S μ) (hv : Value v)
    (ht : HasType S [] (.app (selectBG (byteLit bs)) v) A) :
    ∃ μf ef, Steps μ (.app (selectBG (byteLit bs)) v) μf ef ∧
      ((∃ a, ef = .loc a ∧
          (∀ T, SoundM R T μ → SoundM R T μf) ∧ (StoreCutOk R μ → StoreCutOk R μf) ∧
          (∀ l, l < μ.length → nth? μf l = nth? μ l)) ∨
        Fault .error μf ef ∨
        (Fault .unwritten μf ef ∧ ∀ T, SoundM R T μ → Framed T μ → v.Clean T → False)) := by
  have ht0 := ht
  cases ht with
  | app hf ha =>
    haveI : Closed v := ha.closedTm
    obtain ⟨A0, hp0, hp1⟩ : ∃ A0, HasType S [] (.proj v ".f0") (.arr A0) ∧
        HasType S [] (.proj v ".f1") (.arr (.prim .byte)) := by
      have hf' := hf
      unfold selectBG at hf'
      cases hf' with
      | fixfn hbody =>
        cases hbody with
        | app hstep harg =>
          cases harg with
          | argCons h0 hr1 =>
            cases hr1 with
            | argCons _ hr2 =>
              cases hr2 with
              | argCons _ hr3 =>
                cases hr3 with
                | argCons h3 hr4 =>
                  cases hr4 with
                  | argCons _ hr5 =>
                    cases hr5 with
                    | argCons _ hnil =>
                      cases hnil
                      obtain ⟨A0, rfl⟩ := selectBStep_arg hstep
                      cases h3 with
                      | app hbl hbarg =>
                        cases hbarg with
                        | argCons hp hnil2 =>
                          cases hnil2
                          have hA := bvLength_arg hbl
                          subst hA
                          cases h0 with
                          | proj hvar0 hfld0 =>
                            cases hvar0 with
                            | var hl0 =>
                              cases hl0
                              cases hp with
                              | proj hvar1 hfld1 =>
                                cases hvar1 with
                                | var hl1 =>
                                  cases hl1
                                  exact ⟨A0, .proj ha hfld0, .proj ha hfld1⟩
    obtain ⟨b, j, ls, cs0, k0, hr, hb, hi0, hc0⟩ := proj_shape hok hv hp0
    obtain ⟨b', j', ls', cs0', k1, hr', hb', hi1, hc1⟩ := proj_shape hok hv hp1
    obtain ⟨rfl, rfl⟩ := hr.same hr'
    rw [hb] at hb'
    cases hb'
    refine (?_ : Reaches μ (.app (selectBG (byteLit bs)) v) (Outc (fun μf ef => ∃ a, ef = .loc a ∧
          (∀ T, SoundM R T μ → SoundM R T μf) ∧ (StoreCutOk R μ → StoreCutOk R μf) ∧
          (∀ l, l < μ.length → nth? μf l = nth? μ l))
        (∀ T, SoundM R T μ → Framed T μ → v.Clean T → False))) S A hok ht0
    advcall
    rcases hc0 with hc0 | ⟨x0, hc0, hx0, S0, hok0, hx0t⟩
    · -- the array was not written to the argument
      exact Reaches.done (.inr (.inr ⟨.appR .fixfn (.argConsL
        (Fault.projUnwritten hr hb hi0 hc0)),
        fun T hμ _ _ => cellsOk_no_blank _ _ (hμ.ok_rec hb (fun _ h => by cases h)) hc0⟩))
    obtain ⟨xs, xcs, rfl, hxs, _⟩ := arr_shape hok0 hx0 hx0t
    rcases hc1 with hc1 | ⟨x1, hc1, hx1, S1, hok1, hx1t⟩
    · -- the bit vector was not written to the argument
      adv
      exact Reaches.done (.inr (.inr ⟨.appR .fixfn (.argConsR .loc (.argConsL
        (Fault.projUnwritten hr hb hi1 hc1))),
        fun T hμ _ _ => cellsOk_no_blank _ _ (hμ.ok_rec hb (fun _ h => by cases h)) hc1⟩))
    obtain ⟨bv, bcs, rfl, hbv, hbt⟩ := arr_shape hok1 hx1 hx1t
    have hlit : LitCells bcs := fun m x hx => by
      obtain ⟨hxv, hxt⟩ := hbt m x hx
      obtain ⟨c, rfl, _⟩ := canon_prim hxv hxt
      exact ⟨c, rfl⟩
    have hN : ¬ Written bcs → ∀ T, SoundM R T μ → Framed T μ → v.Clean T → False :=
      fun hnw T hμ hfr hcl => hnw (cellsOk_written _ (hμ.ok_of hbv
        (hfr.clean b _ (hr.clean hcl) hb _ (nth?_mem _ _ _ hc1))))
    have hNx : ¬ Written xcs → ∀ T, SoundM R T μ → Framed T μ → v.Clean T → False :=
      fun hnw T hμ hfr hcl => hnw (cellsOk_written _ (hμ.ok_of hxs
        (hfr.clean b _ (hr.clean hcl) hb _ (nth?_mem _ _ _ hc0))))
    have hr0 : μ.length ≤ μ.length := Nat.le_refl _
    adv
    fo (apply Foc.sub (bvLength_runs (R := R) (r := μ.length) (μ0 := μ) ?ha ?hbv hlit hN ?h0 hr0))
    case ha => sto
    case hbv => sto
    case h0 => trb
    intro μ1 e1 hq
    obtain ⟨⟨ev, rfl⟩, h1, hext⟩ := hq
    bt
    have hext1 : Ext μ μ1 := Ext.trans (by grows) hext
    have hb1 := hext1.nth hb
    have hbv1 := hext1.nth hbv
    have hxs1 := hext1.nth hxs
    adv
    fo (apply Foc.sub (counts_runs (R := R) (r := μ.length) (μ0 := μ) hbs hlit hN hr0
      (gap (Int64.ofNat bcs.length) 1) 1 ?cnew _ _ ?ha ?hbv ?h0 (Nat.le_refl _)))
    case ha => sto
    case hbv => sto
    case h0 => trb
    intro μ2 e2 hq
    obtain ⟨⟨cn, rfl⟩, h2, hext2⟩ := hq
    bt
    fo (apply Foc.anewC; val)
    intro n hn
    bt
    have hle2 : μ.length ≤ μ2.length := h2.2.2.2
    have hbr : bv ≠ μ2.length := Nat.ne_of_lt (Nat.lt_of_lt_of_le (nth?_lt _ _ _ hbv) hle2)
    have hxr : xs ≠ μ2.length := Nat.ne_of_lt (Nat.lt_of_lt_of_le (nth?_lt _ _ _ hxs) hle2)
    have hra : μ2.length ≤ (μ2 ++ [Obj.array (List.replicate n.toInt.toNat none)]).length := by
      simp
    have h0z : (0 : Int64).toInt.toNat = 0 := by decide
    adv
    refine (selectBStep_runs (R := R) (r := μ2.length) (xs := xs) (bv := bv) (xcs := xcs)
      (bcs := bcs) (ev := ev) (μ0 := μ2 ++ [.array (List.replicate n.toInt.toNat none)])
      hxr hbr hNx hN hra (gap ev 0) 0 0 _ _
      (List.replicate n.toInt.toNat none) ?ha ?hxs ?hbv ?hr ?hlt (by decide) ?hwl ?hf ?h0
      (Nat.le_refl _)).imp ?post
    case ha => sto
    case hxs => sto
    case hbv => sto
    case hr => sto
    case hlt =>
      rw [List.length_replicate]
      have := Int64.toInt_lt n
      omega
    case hwl => rw [h0z]; exact Nat.zero_le _
    case hf => rw [h0z]; exact FilledTo.new _
    case h0 => trb
    case post => exact fun μ' e' hq => fill_ends h2 hq

section
variable {bs : List UInt8}

/-- `whereB` fills what it allocates. -/
theorem whereB_FillsOwn (hbs : bs.length < 2 ^ 63) : FillsOwn R (whereBG (byteLit bs)) := by
  intro T μ v S A hμ hfr _ hcl hv hok ht
  obtain ⟨μf, ef, hrun, hq⟩ := whereB_reaches (R := R) hbs hok hv ht
  rcases hq with ⟨a, rfl, hs, _, _⟩ | hq | ⟨_, hno⟩
  · exact fills_of_run hrun (.inl ⟨.loc, trivial, hs T hμ⟩)
  · exact fills_of_run hrun (.inr ⟨_, hq, fun e => by cases e⟩)
  · exact (hno T hμ hfr hcl).elim

/--
`whereB` leaves every array that was in the store as long as it was: the
array whose length it sets is the one it made.
-/
theorem whereB_Keeps (hbs : bs.length < 2 ^ 63) : Keeps R (whereBG (byteLit bs)) := by
  intro μ v S A hμ _ hv hok ht μ' w hs hw
  obtain ⟨μf, ef, hrun, hq⟩ := whereB_reaches (R := R) hbs hok hv ht
  have hrest := hrun.past_value hs hw
  rcases hq with ⟨a, rfl, _, hc, hsame⟩ | hq | ⟨hq, _⟩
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
`whereB` is never about to go outside an array: its run from a call is the
one that `whereB_reaches` follows, to the new array, an error, or a read of
what was not written, and the length it sets is no more than the array it
made holds.
-/
theorem whereB_InBounds (hbs : bs.length < 2 ^ 63) : InBounds R (whereBG (byteLit bs)) :=
  inBounds_of_reaches (fun μ v S A hok hv ht => by
    obtain ⟨μf, ef, hrun, hq⟩ := whereB_reaches (R := R) hbs hok hv ht
    refine ⟨μf, ef, hrun, ?_⟩
    rcases hq with ⟨_, rfl, _⟩ | hq | ⟨hq, _⟩
    · exact .inl .loc
    · exact .inr (.inl hq)
    · exact .inr (.inr hq))

/-- `selectB` fills what it allocates. -/
theorem selectB_FillsOwn (hbs : bs.length < 2 ^ 63) : FillsOwn R (selectBG (byteLit bs)) := by
  intro T μ v S A hμ hfr _ hcl hv hok ht
  obtain ⟨μf, ef, hrun, hq⟩ := selectB_reaches (R := R) hbs hok hv ht
  rcases hq with ⟨a, rfl, hs, _, _⟩ | hq | ⟨_, hno⟩
  · exact fills_of_run hrun (.inl ⟨.loc, trivial, hs T hμ⟩)
  · exact fills_of_run hrun (.inr ⟨_, hq, fun e => by cases e⟩)
  · exact (hno T hμ hfr hcl).elim

/--
`selectB` leaves every array that was in the store as long as it was: the
array whose length it sets is the one it made.
-/
theorem selectB_Keeps (hbs : bs.length < 2 ^ 63) : Keeps R (selectBG (byteLit bs)) := by
  intro μ v S A hμ _ hv hok ht μ' w hs hw
  obtain ⟨μf, ef, hrun, hq⟩ := selectB_reaches (R := R) hbs hok hv ht
  have hrest := hrun.past_value hs hw
  rcases hq with ⟨a, rfl, _, hc, hsame⟩ | hq | ⟨hq, _⟩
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
`selectB` is never about to go outside an array, as `whereB` is not: every
read and write is a checked one, and the length it sets is no more than the
array it made holds.
-/
theorem selectB_InBounds (hbs : bs.length < 2 ^ 63) : InBounds R (selectBG (byteLit bs)) :=
  inBounds_of_reaches (fun μ v S A hok hv ht => by
    obtain ⟨μf, ef, hrun, hq⟩ := selectB_reaches (R := R) hbs hok hv ht
    refine ⟨μf, ef, hrun, ?_⟩
    rcases hq with ⟨_, rfl, _⟩ | hq | ⟨hq, _⟩
    · exact .inl .loc
    · exact .inr (.inl hq)
    · exact .inr (.inr hq))
end

/-! ## The two functions as the boot scripts have them -/

/--
`nybBCounts` of `farrfilt.hob`: the number of bits set in each byte, four
bits to a count. (Nothing that is shown here is about these numbers.)
-/
def nybBCounts : List UInt8 := [
  0x01, 0x12, 0x12, 0x23, 0x12, 0x23, 0x23, 0x34, 0x12, 0x23, 0x23, 0x34, 0x23, 0x34, 0x34, 0x45,
  0x12, 0x23, 0x23, 0x34, 0x23, 0x34, 0x34, 0x45, 0x23, 0x34, 0x34, 0x45, 0x34, 0x45, 0x45, 0x56,
  0x12, 0x23, 0x23, 0x34, 0x23, 0x34, 0x34, 0x45, 0x23, 0x34, 0x34, 0x45, 0x34, 0x45, 0x45, 0x56,
  0x23, 0x34, 0x34, 0x45, 0x34, 0x45, 0x45, 0x56, 0x34, 0x45, 0x45, 0x56, 0x45, 0x56, 0x56, 0x67,
  0x12, 0x23, 0x23, 0x34, 0x23, 0x34, 0x34, 0x45, 0x23, 0x34, 0x34, 0x45, 0x34, 0x45, 0x45, 0x56,
  0x23, 0x34, 0x34, 0x45, 0x34, 0x45, 0x45, 0x56, 0x34, 0x45, 0x45, 0x56, 0x45, 0x56, 0x56, 0x67,
  0x23, 0x34, 0x34, 0x45, 0x34, 0x45, 0x45, 0x56, 0x34, 0x45, 0x45, 0x56, 0x45, 0x56, 0x56, 0x67,
  0x34, 0x45, 0x45, 0x56, 0x45, 0x56, 0x56, 0x67, 0x45, 0x56, 0x56, 0x67, 0x56, 0x67, 0x67, 0x78]

theorem nybBCounts_length : nybBCounts.length < 2 ^ 63 := by
  have h : nybBCounts.length = 128 := rfl
  omega

/-- `whereB`, with the table written out where `bvCount8` reads it. -/
def whereBFn : Term := whereBG (byteLit nybBCounts)

/-- `selectB` at an array, with the table written out where `bvCount8` reads it. -/
def selectBFn : Term := selectBG (byteLit nybBCounts)

@[unfolds] theorem whereBFn_subst (σ : Nat → Term) : whereBFn.subst σ = whereBFn :=
  whereBG_subst _ σ

@[unfolds] theorem whereBFn_rename (ξ : Nat → Nat) : whereBFn.rename ξ = whereBFn :=
  whereBG_rename _ ξ

@[unfolds] theorem selectBFn_subst (σ : Nat → Term) : selectBFn.subst σ = selectBFn :=
  selectBG_subst _ σ

@[unfolds] theorem selectBFn_rename (ξ : Nat → Nat) : selectBFn.rename ξ = selectBFn :=
  selectBG_rename _ ξ

theorem whereBFn_FillsOwn : FillsOwn R whereBFn := whereB_FillsOwn nybBCounts_length

theorem whereBFn_Keeps : Keeps R whereBFn := whereB_Keeps nybBCounts_length

theorem whereBFn_InBounds : InBounds R whereBFn := whereB_InBounds nybBCounts_length

theorem selectBFn_FillsOwn : FillsOwn R selectBFn := selectB_FillsOwn nybBCounts_length

theorem selectBFn_Keeps : Keeps R selectBFn := selectB_Keeps nybBCounts_length

theorem selectBFn_InBounds : InBounds R selectBFn := selectB_InBounds nybBCounts_length

theorem byteLit_idxOk : ∀ bs, (byteLit bs).idxOk = true
  | [] => rfl
  | _ :: bs => by simp [byteLit, Term.idxOk, byteLit_idxOk bs]

theorem whereBFn_idxOk : whereBFn.idxOk = true := by
  simp [whereBFn, whereBG, bvCount8G, whereBsFn, bvIsSetFn, bvLengthFn, countsFn, subLIFn, mulILFn,
    subIBFn, eqLIFn, addLI, addILFn, divLIFn, remLIFn, Term.idxOk, byteLit_idxOk]

theorem selectBFn_idxOk : selectBFn.idxOk = true := by
  simp [selectBFn, selectBG, bvCount8G, selectBStepFn, bvIsSetFn, bvLengthFn, countsFn, subLIFn,
    mulILFn, subIBFn, eqLIFn, addLI, addILFn, divLIFn, remLIFn, elementFn, Term.idxOk,
    byteLit_idxOk]

end HobbesCore
