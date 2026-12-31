/-
`selectKeys` among the functions that fill what they allocate, and among
those that leave the arrays they were handed as long as they were.

`HobbesCore/FillSelectKeys.lean` has the loop. Here its hypotheses are taken
from the type of the call alone: a store that has the argument's type has an
array of pairs and an array of keys where the loop looks for them, each cell
written or not. So there is one run of `selectKeys(kvs, ks)` from any such
store (`selectKeys_reaches`), and it ends at the new array, at an error, or at
a read of what was not written, which no store where everything is written
has. That it fills what it allocates and that it keeps the arrays it was
handed are both read off that run.
-/
import HobbesCore.InBounds
import HobbesCore.Registry
import HobbesCore.FillSelectKeys

namespace HobbesCore

variable {R : Term → Prop} {T : Nat → Prop}

/--
A member of a record that has a type: the record is there and has the member,
which is a value of its type or was not written.
-/
theorem proj_shape {S : Ctx} {μ : Store} {v : Term} {l : String} {A : Ty} (hok : StoreOk S μ)
    (hv : Value v) (ht : HasType S [] (.proj v l) A) :
    ∃ (r j : Nat) (ls : List String) (cs : Cells) (k : Nat),
      RecRef v r j ∧ nth? μ r = some (.record ls cs) ∧ idx? (viewLabels ls j) l = some k ∧
      (nth? cs (k + j) = some none ∨
        ∃ x, nth? cs (k + j) = some (some x) ∧ Value x ∧ ∃ S', StoreOk S' μ ∧ HasType S' [] x A) := by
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
          exact ⟨_, _, _, _, _, hr, hb, hi, .inr ⟨_, hc, hcells.nth_value hc, _, hok', ht'⟩⟩
    | proj hs' => exact (hv.no_step hs').elim
  · cases hq with
    | projUnwritten hr hb hi hc => exact ⟨_, _, _, _, _, hr, hb, hi, .inl hc⟩
    | proj hq' => exact (hv.no_fault hq').elim

/-- An array that has a type: it is in the store, and its written cells are values of the type. -/
theorem arr_shape {S : Ctx} {μ : Store} {x : Term} {A : Ty} (hok : StoreOk S μ) (hx : Value x)
    (ht : HasType S [] x (.arr A)) :
    ∃ (xs : Nat) (scs : Cells), x = .loc xs ∧ nth? μ xs = some (.array scs) ∧
      ∀ m y, nth? scs m = some (some y) → Value y ∧ HasType S [] y A := by
  obtain ⟨xs, rfl, hl⟩ := canon_arr hx ht
  have hlt : xs < μ.length := by
    rw [hok.1]; rw [lookup_eq_nth?] at hl; exact nth?_lt _ _ _ hl
  obtain ⟨o, ho⟩ := nth?_of_lt μ xs hlt
  cases hok.2 _ _ _ ho hl with
  | array hcells =>
    exact ⟨xs, _, rfl, ho,
      fun m y hy => hcells.all_typed (fun _ h => List.eq_of_mem_replicate h) hy⟩

/-- A comparison that has a type is at a type that has an order, and of two of that type. -/
theorem cmp_sig {o : Cmp} {P p r : Prim} (h : (Op2.cmp o P).sig = some (p, r)) :
    P.isArith = true ∧ p = P ∧ r = .bool := by
  cases hP : P.isArith <;> simp [Op2.sig, hP] at h
  exact ⟨rfl, h.1.symm, h.2.symm⟩

theorem selectKeyStep_arg {P : Prim} {S Γ : Ctx} {A B C D E F G : Ty}
    (h : HasType S Γ (selectKeyStepG P) (.fn (.record (.rowCons ".f0" A (.rowCons ".f1" B
      (.rowCons ".f2" C (.rowCons ".f3" D (.rowCons ".f4" E (.rowCons ".f5" F .rowNil))))))) G)) :
    P.isArith = true ∧ (∃ Rk, A = .arr (.record Rk) ∧ Rk.field? ".f0" = some (.prim P)) ∧
      C = .arr (.prim P) := by
  unfold selectKeyStepG at h
  cases h with
  | fixfn hb =>
    cases hb with
    | ite _ _ he =>
      cases he with
      | ite hc _ _ =>
        cases hc with
        | op2 hsig hl hr =>
          obtain ⟨hP, rfl, _⟩ := cmp_sig hsig
          cases hr with
          | aidx hks _ =>
            cases hks with
            | proj hv2 hf2 =>
              cases hv2 with
              | var hl2 =>
                cases hl2
                cases hl with
                | proj haid hfld =>
                  cases haid with
                  | aidx hkv _ =>
                    cases hkv with
                    | proj hv0 hf0 =>
                      cases hv0 with
                      | var hl0 =>
                        cases hl0
                        simp [Ty.field?] at hf0 hf2
                        exact ⟨hP, ⟨_, hf0, hfld⟩, hf2⟩

/-- An object that is put in the store has no `unsafeSetLength` in it. -/
syntax "cokobj" : tactic
macro_rules | `(tactic| cokobj) => `(tactic| first
  | rfl
  | exact cellsCutOk_replicate _
  | (simp [Obj.cutOk, cellsCutOk, Term.cutOk]; done))

/-- A store through the objects added to it has no `unsafeSetLength` that was not there. -/
syntax "cok" : tactic
macro_rules | `(tactic| cok) => `(tactic| first
  | assumption
  | (apply StoreCutOk.alloc; cok; cokobj))

set_option maxHeartbeats 4000000 in
/--
`selectKeys(kvs, ks)`, where it has a type: it runs to a new array with every
cell written, to an error, or to a read of what was not written, and that
only from a store where not everything its argument reaches is written.
Where it comes to the array, nothing that was in the store is changed.
-/
theorem selectKeysG_reaches {P : Prim} {S : Ctx} {μ : Store} {v : Term} {A : Ty}
    (hok : StoreOk S μ)
    (hv : Value v) (ht : HasType S [] (.app (selectKeysG P) v) A) :
    ∃ μf ef, Steps μ (.app (selectKeysG P) v) μf ef ∧
      ((∃ dcs, ef = .loc μ.length ∧ nth? μf μ.length = some (.array dcs) ∧ Written dcs ∧
          (∀ T, SoundM R T μ → SoundM R T μf) ∧ (StoreCutOk R μ → StoreCutOk R μf) ∧
          (∀ l, l < μ.length → nth? μf l = nth? μ l)) ∨
        Fault .error μf ef ∨
        (Fault .unwritten μf ef ∧ ∀ T, SoundM R T μ → Framed T μ → v.Clean T → False)) := by
  have ht0 := ht
  cases ht with
  | app hf ha =>
    haveI : Closed v := ha.closedTm
    obtain ⟨Rk, hP, hRk, hp0, hp1⟩ : ∃ Rk, P.isArith = true ∧
        Rk.field? ".f0" = some (.prim P) ∧
        HasType S [] (.proj v ".f0") (.arr (.record Rk)) ∧
        HasType S [] (.proj v ".f1") (.arr (.prim P)) := by
      have hf' := hf
      unfold selectKeysG at hf'
      cases hf' with
      | fixfn hbody =>
        cases hbody with
        | let_ _ hrest =>
          cases hrest with
          | let_ happ _ =>
            cases happ with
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
                          obtain ⟨hP, ⟨Rk, rfl, hRk⟩, rfl⟩ := selectKeyStep_arg hstep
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
                                  exact ⟨Rk, hP, hRk, .proj ha hfld0, .proj ha hfld2⟩
    obtain ⟨b, j, ls, cs0, k1, hr, hb, hi1, hc1⟩ := proj_shape hok hv hp1
    obtain ⟨b', j', ls', cs0', k0, hr', hb', hi0, hc0⟩ := proj_shape hok hv hp0
    obtain ⟨rfl, rfl⟩ := hr.same hr'
    rw [hb] at hb'
    cases hb'
    refine (?_ : Reaches μ (.app (selectKeysG P) v) _) S A hok ht0
    apply Reaches.step (selectKeysFn_callv hv)
    rcases hc1 with hc1 | ⟨x1, hc1, hx1, S1, hok1, hx1t⟩
    · -- the array of keys was not written to the argument
      exact Reaches.done (.inr (.inr ⟨.let_ (.anew (.alen (Fault.projUnwritten hr hb hi1 hc1))),
        fun T hμ _ _ => cellsOk_no_blank _ _ (hμ.ok_rec hb (fun _ h => by cases h)) hc1⟩))
    obtain ⟨ks, ics, rfl, hkss, hict⟩ := arr_shape hok1 hx1 hx1t
    by_cases hn : 0 ≤ (Int64.ofNat ics.length).toInt
    case neg =>
      adv
      exact Reaches.done (.inr (.inl (.let_ (.newNegative (by omega)))))
    have hks : PrimCells P ics := by
      intro m hm
      obtain ⟨c, hc⟩ := nth?_of_lt ics m hm
      cases c with
      | none => exact .inl hc
      | some y =>
        obtain ⟨hy, hyt⟩ := hict m y hc
        obtain ⟨n, rfl, hnP⟩ := canon_prim hy hyt
        exact .inr ⟨n, hc, hnP⟩
    rcases hc0 with hc0 | ⟨x0, hc0, hx0, S0, hok0, hx0t⟩
    · -- the array of pairs was not written to the argument
      adv
      exact Reaches.done (.inr (.inr ⟨.let_ (.appR .fixfn (.argConsL
        (Fault.projUnwritten hr (by sto) hi0 hc0))),
        fun T hμ _ _ => cellsOk_no_blank _ _ (hμ.ok_rec hb (fun _ h => by cases h)) hc0⟩))
    obtain ⟨kvs, scs, rfl, hkvs, hsct⟩ := arr_shape hok0 hx0 hx0t
    have hkl := nth?_lt _ _ _ hkvs
    have hsl := nth?_lt _ _ _ hkss
    have hkv : KeyCells P μ μ.length scs := by
      intro m x hx
      obtain ⟨hxv, hxt⟩ := hsct m x hx
      obtain ⟨b1, j1, ls1, cs1, k1', hr1, hb1, hi1', hc1'⟩ :=
        proj_shape hok0 hxv (.proj hxt hRk)
      refine ⟨b1, j1, ls1, cs1, k1', hr1, nth?_lt _ _ _ hb1, hb1, hi1', ?_⟩
      rcases hc1' with hc1' | ⟨y, hc1', hy, S2, _, hyt⟩
      · exact .inl hc1'
      · obtain ⟨n, rfl, hnP⟩ := canon_prim hy hyt
        exact .inr ⟨n, hc1', hnP⟩
    have h0 : (0 : Int64).toInt = 0 := by decide
    adv
    apply Reaches.let_
    · refine selectKeyStep_runs (R := R) (r := μ.length) (μ0 := μ) (kvs := kvs) (ks := ks)
        (scs := scs) (ics := ics) hP hkl hsl hkv hks hn _ 0 0 0 _ _
        (List.replicate (Int64.ofNat ics.length).toInt.toNat none) ?ha ?hk ?hs ?hr ?hlen ?hsame
        ?hrl (by decide) (by rw [h0]; exact hn) (fun _ _ => by decide) ?hf (Nat.le_refl _)
      case ha => sto
      case hk => sto
      case hs => sto
      case hr => sto
      case hlen => rw [List.length_replicate]
      case hsame => exact fun l hl => (by grows : Ext μ _).nth_eq hl
      case hrl => exact (by grows : Ext μ _).length_le
      case hf => rw [h0]; exact FilledTo.new _
    · intro μ' e' hq
      rcases hq with ⟨⟨jf, rfl⟩, ⟨dcs', hr', hw'⟩, htr⟩ | hq | ⟨hq, hnw⟩
      · adv
        exact Reaches.done (.inl ⟨dcs', rfl, hr', hw',
          fun T hμ => (htr.1 (Marked T μ.length) (by snd)).done hr' hw',
          fun hc => htr.2.1 (by cok),
          fun l hl => (htr.2.2.1 l hl).trans ((by grows : Ext μ _).nth_eq hl)⟩)
      · exact Reaches.done (.inr (.inl (.let_ hq)))
      · refine Reaches.done (.inr (.inr ⟨.let_ hq, fun T hμ hfr hcl => hnw ⟨?_, ?_, ?_⟩⟩))
        · have hnT : ¬ T kvs := hfr.clean b _ (hr.clean hcl) hb _ (nth?_mem _ _ _ hc0)
          exact cellsOk_written _ (hμ.ok_of hkvs hnT)
        · have hnT : ¬ T ks := hfr.clean b _ (hr.clean hcl) hb _ (nth?_mem _ _ _ hc1)
          exact cellsOk_written _ (hμ.ok_of hkss hnT)
        · intro m x b1 jb ls1 cs1 k hx hr1 hb1 hi hblank
          exact cellsOk_no_blank _ _ (hμ.ok_rec hb1 (fun _ h => by cases h)) hblank

/-- `selectKeys` fills what it allocates. -/
theorem selectKeysG_FillsOwn (P : Prim) : FillsOwn R (selectKeysG P) := by
  intro T μ v S A hμ hfr _ hcl hv hok ht
  obtain ⟨μf, ef, hrun, hq⟩ := selectKeysG_reaches (R := R) hok hv ht
  rcases hq with ⟨dcs, rfl, _, _, hs, _, _⟩ | hq | ⟨_, hno⟩
  · exact fills_of_run hrun (.inl ⟨.loc, trivial, hs T hμ⟩)
  · exact fills_of_run hrun (.inr ⟨_, hq, fun e => by cases e⟩)
  · exact (hno T hμ hfr hcl).elim

/--
`selectKeys` leaves every array that was in the store as long as it was: the
array whose length it sets is the one it made.
-/
theorem selectKeysG_Keeps (P : Prim) : Keeps R (selectKeysG P) := by
  intro μ v S A hμ _ hv hok ht μ' w hs hw
  obtain ⟨μf, ef, hrun, hq⟩ := selectKeysG_reaches (R := R) hok hv ht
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

theorem selectKeyStep_argJ {P : Prim} {S Γ : Ctx} {A B C D E F G : Ty}
    (h : HasType S Γ (selectKeyStepG P) (.fn (.record (.rowCons ".f0" A (.rowCons ".f1" B
      (.rowCons ".f2" C (.rowCons ".f3" D (.rowCons ".f4" E (.rowCons ".f5" F .rowNil))))))) G)) :
    D = .prim .long := by
  unfold selectKeyStepG at h
  cases h with
  | fixfn hb =>
    cases hb with
    | ite hc _ _ =>
      cases hc with
      | ite _ _ hc2 =>
        cases hc2 with
        | op2 hsig hl _ =>
          cases hsig
          cases hl with
          | proj hv3 hf3 =>
            cases hv3 with
            | var hl3 =>
              cases hl3
              simp [Ty.field?] at hf3
              exact hf3

set_option maxHeartbeats 4000000 in
/--
`selectKeysFrom(kvs, ks, i)`, where it has a type: it runs to a pair of the
place in `ks` it came to and a new array with every cell written, to an
error, or to a read of what was not written, and that only from a store where
not everything its argument reaches is written. Where it comes to the pair,
nothing that was in the store is changed. The place `i` is any number: the
loop stops at once at one past the keys, and with an error at one before them
unless there are no pairs.
-/
theorem selectKeysFromG_reaches {P : Prim} {S : Ctx} {μ : Store} {v : Term} {A : Ty}
    (hok : StoreOk S μ)
    (hv : Value v) (ht : HasType S [] (.app (selectKeysFromG P) v) A) :
    ∃ μf ef, Steps μ (.app (selectKeysFromG P) v) μf ef ∧
      ((∃ a, ef = .loc a ∧
          (∀ T, SoundM R T μ → SoundM R T μf) ∧ (StoreCutOk R μ → StoreCutOk R μf) ∧
          (∀ l, l < μ.length → nth? μf l = nth? μ l)) ∨
        Fault .error μf ef ∨
        (Fault .unwritten μf ef ∧ ∀ T, SoundM R T μ → Framed T μ → v.Clean T → False)) := by
  have ht0 := ht
  cases ht with
  | app hf ha =>
    haveI : Closed v := ha.closedTm
    obtain ⟨Rk, hP, hRk, hp0, hp1, hp2⟩ : ∃ Rk, P.isArith = true ∧
        Rk.field? ".f0" = some (.prim P) ∧
        HasType S [] (.proj v ".f0") (.arr (.record Rk)) ∧
        HasType S [] (.proj v ".f1") (.arr (.prim P)) ∧
        HasType S [] (.proj v ".f2") (.prim .long) := by
      have hf' := hf
      unfold selectKeysFromG at hf'
      cases hf' with
      | fixfn hbody =>
        cases hbody with
        | let_ _ hrest =>
          cases hrest with
          | let_ happ _ =>
            cases happ with
            | app hstep harg =>
              cases harg with
              | argCons h0 hr1 =>
                cases hr1 with
                | argCons _ hr2 =>
                  cases hr2 with
                  | argCons h2 hr3 =>
                    cases hr3 with
                    | argCons h3 hr4 =>
                      cases hr4 with
                      | argCons _ hr5 =>
                        cases hr5 with
                        | argCons _ hnil =>
                          cases hnil
                          obtain ⟨hP, ⟨Rk, rfl, hRk⟩, rfl⟩ := selectKeyStep_arg hstep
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
                                  have hD := selectKeyStep_argJ hstep
                                  subst hD
                                  cases h3 with
                                  | proj hvar3 hfld3 =>
                                    cases hvar3 with
                                    | var hl3 =>
                                      cases hl3
                                      exact ⟨Rk, hP, hRk, .proj ha hfld0, .proj ha hfld2,
                                        .proj ha hfld3⟩
    obtain ⟨b, j, ls, cs0, k1, hr, hb, hi1, hc1⟩ := proj_shape hok hv hp1
    obtain ⟨b', j', ls', cs0', k0, hr', hb', hi0, hc0⟩ := proj_shape hok hv hp0
    obtain ⟨rfl, rfl⟩ := hr.same hr'
    rw [hb] at hb'
    cases hb'
    refine (?_ : Reaches μ (.app (selectKeysFromG P) v) _) S A hok ht0
    obtain ⟨b2, j2, ls2, cs2, k2, hr2, hb2, hi2, hc2⟩ := proj_shape hok hv hp2
    obtain ⟨rfl, rfl⟩ := hr.same hr2
    rw [hb] at hb2
    cases hb2
    apply Reaches.step (selectKeysFromFn_callv hv)
    rcases hc1 with hc1 | ⟨x1, hc1, hx1, S1, hok1, hx1t⟩
    · -- the array of keys was not written to the argument
      exact Reaches.done (.inr (.inr ⟨.let_ (.anew (.alen (Fault.projUnwritten hr hb hi1 hc1))),
        fun T hμ _ _ => cellsOk_no_blank _ _ (hμ.ok_rec hb (fun _ h => by cases h)) hc1⟩))
    obtain ⟨ks, ics, rfl, hkss, hict⟩ := arr_shape hok1 hx1 hx1t
    by_cases hn : 0 ≤ (Int64.ofNat ics.length).toInt
    case neg =>
      adv
      exact Reaches.done (.inr (.inl (.let_ (.newNegative (by omega)))))
    have hks : PrimCells P ics := by
      intro m hm
      obtain ⟨c, hc⟩ := nth?_of_lt ics m hm
      cases c with
      | none => exact .inl hc
      | some y =>
        obtain ⟨hy, hyt⟩ := hict m y hc
        obtain ⟨n, rfl, hnP⟩ := canon_prim hy hyt
        exact .inr ⟨n, hc, hnP⟩
    rcases hc0 with hc0 | ⟨x0, hc0, hx0, S0, hok0, hx0t⟩
    · -- the array of pairs was not written to the argument
      adv
      exact Reaches.done (.inr (.inr ⟨.let_ (.appR .fixfn (.argConsL
        (Fault.projUnwritten hr (by sto) hi0 hc0))),
        fun T hμ _ _ => cellsOk_no_blank _ _ (hμ.ok_rec hb (fun _ h => by cases h)) hc0⟩))
    obtain ⟨kvs, scs, rfl, hkvs, hsct⟩ := arr_shape hok0 hx0 hx0t
    have hkl := nth?_lt _ _ _ hkvs
    have hsl := nth?_lt _ _ _ hkss
    have hkv : KeyCells P μ μ.length scs := by
      intro m x hx
      obtain ⟨hxv, hxt⟩ := hsct m x hx
      obtain ⟨b1, j1, ls1, cs1, k1', hr1, hb1, hi1', hc1'⟩ :=
        proj_shape hok0 hxv (.proj hxt hRk)
      refine ⟨b1, j1, ls1, cs1, k1', hr1, nth?_lt _ _ _ hb1, hb1, hi1', ?_⟩
      rcases hc1' with hc1' | ⟨y, hc1', hy, S2, _, hyt⟩
      · exact .inl hc1'
      · obtain ⟨n, rfl, hnP⟩ := canon_prim hy hyt
        exact .inr ⟨n, hc1', hnP⟩
    have h0 : (0 : Int64).toInt = 0 := by decide
    rcases hc2 with hc2 | ⟨x2, hc2, hx2, S2, hok2, hx2t⟩
    · -- the place in the keys was not written to the argument
      adv
      exact Reaches.done (.inr (.inr ⟨.let_ (.appR .fixfn (.argConsR .loc (.argConsR .lit
        (.argConsR .loc (.argConsL (Fault.projUnwritten hr (by sto) hi2 hc2)))))),
        fun T hμ _ _ => cellsOk_no_blank _ _ (hμ.ok_rec hb (fun _ h => by cases h)) hc2⟩))
    obtain ⟨i0, rfl⟩ := canon_long hx2 hx2t
    adv
    apply Reaches.let_
    · refine selectKeyStep_runs (R := R) (r := μ.length) (μ0 := μ) (kvs := kvs) (ks := ks)
        (scs := scs) (ics := ics) hP hkl hsl hkv hks hn _ 0 i0 0 _ _
        (List.replicate (Int64.ofNat ics.length).toInt.toNat none) ?ha ?hk ?hs ?hr ?hlen ?hsame
        ?hrl (by decide) (by rw [h0]; exact hn) (fun h _ => by rw [h0]; exact h) ?hf (Nat.le_refl _)
      case ha => sto
      case hk => sto
      case hs => sto
      case hr => sto
      case hlen => rw [List.length_replicate]
      case hsame => exact fun l hl => (by grows : Ext μ _).nth_eq hl
      case hrl => exact (by grows : Ext μ _).length_le
      case hf => rw [h0]; exact FilledTo.new _
    · intro μ' e' hq
      rcases hq with ⟨⟨jf, rfl⟩, ⟨dcs', hr', hw'⟩, htr⟩ | hq | ⟨hq, hnw⟩
      · adv
        have hs1 : ∀ T, SoundM R T μ → SoundM R T μ' := fun T hμ =>
          (htr.1 (Marked T μ.length) (by snd)).done hr' hw'
        have hc1 : StoreCutOk R μ → StoreCutOk R μ' := fun hc => htr.2.1 (by cok)
        have he1 : ∀ l, l < μ.length → nth? μ' l = nth? μ l := fun l hl =>
          (htr.2.2.1 l hl).trans ((by grows : Ext μ _).nth_eq hl)
        have hlen1 : μ.length ≤ μ'.length :=
          Nat.le_trans (by grows : Ext μ _).length_le htr.2.2.2
        exact Reaches.done (.inl ⟨_, rfl, fun T hμ => by have := hs1 T hμ; snd,
          fun hc => by have := hc1 hc; cok,
          fun l hl => ((by grows : Ext μ' _).nth_eq (Nat.lt_of_lt_of_le hl hlen1)).trans
            (he1 l hl)⟩)
      · exact Reaches.done (.inr (.inl (.let_ hq)))
      · refine Reaches.done (.inr (.inr ⟨.let_ hq, fun T hμ hfr hcl => hnw ⟨?_, ?_, ?_⟩⟩))
        · have hnT : ¬ T kvs := hfr.clean b _ (hr.clean hcl) hb _ (nth?_mem _ _ _ hc0)
          exact cellsOk_written _ (hμ.ok_of hkvs hnT)
        · have hnT : ¬ T ks := hfr.clean b _ (hr.clean hcl) hb _ (nth?_mem _ _ _ hc1)
          exact cellsOk_written _ (hμ.ok_of hkss hnT)
        · intro m x b1 jb ls1 cs1 k hx hr1 hb1 hi hblank
          exact cellsOk_no_blank _ _ (hμ.ok_rec hb1 (fun _ h => by cases h)) hblank

/-- `selectKeysFrom` fills what it allocates. -/
theorem selectKeysFromG_FillsOwn (P : Prim) : FillsOwn R (selectKeysFromG P) := by
  intro T μ v S A hμ hfr _ hcl hv hok ht
  obtain ⟨μf, ef, hrun, hq⟩ := selectKeysFromG_reaches (R := R) hok hv ht
  rcases hq with ⟨a, rfl, hs, _, _⟩ | hq | ⟨_, hno⟩
  · exact fills_of_run hrun (.inl ⟨.loc, trivial, hs T hμ⟩)
  · exact fills_of_run hrun (.inr ⟨_, hq, fun e => by cases e⟩)
  · exact (hno T hμ hfr hcl).elim

/--
`selectKeysFrom` leaves every array that was in the store as long as it was:
the array whose length it sets is the one it made.
-/
theorem selectKeysFromG_Keeps (P : Prim) : Keeps R (selectKeysFromG P) := by
  intro μ v S A hμ _ hv hok ht μ' w hs hw
  obtain ⟨μf, ef, hrun, hq⟩ := selectKeysFromG_reaches (R := R) hok hv ht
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
`selectKeys` is never about to go outside an array: its run from a call is the one
that `selectKeys_reaches` follows, to the new array, an error, or a read of what was
not written, and the length it sets is no more than the array it made holds.
-/
theorem selectKeysG_InBounds (P : Prim) : InBounds R (selectKeysG P) :=
  inBounds_of_reaches (fun μ v S A hok hv ht => by
    obtain ⟨μf, ef, hrun, hq⟩ := selectKeysG_reaches (R := R) hok hv ht
    refine ⟨μf, ef, hrun, ?_⟩
    rcases hq with ⟨_, rfl, _⟩ | hq | ⟨hq, _⟩
    · exact .inl .loc
    · exact .inr (.inl hq)
    · exact .inr (.inr hq))

/--
`selectKeysFrom` is never about to go outside an array: its run from a call is the one
that `selectKeysFrom_reaches` follows, to the new array, an error, or a read of what was
not written, and the length it sets is no more than the array it made holds.
-/
theorem selectKeysFromG_InBounds (P : Prim) : InBounds R (selectKeysFromG P) :=
  inBounds_of_reaches (fun μ v S A hok hv ht => by
    obtain ⟨μf, ef, hrun, hq⟩ := selectKeysFromG_reaches (R := R) hok hv ht
    refine ⟨μf, ef, hrun, ?_⟩
    rcases hq with ⟨_, rfl, _⟩ | hq | ⟨hq, _⟩
    · exact .inl .loc
    · exact .inr (.inl hq)
    · exact .inr (.inr hq))

/-! ## At keys that are `long`

The theorems above are for keys of any type that has an order. These are
the ones for `long`, under the names they had when they were proved for that
type alone.
-/

theorem selectKeys_reaches {S : Ctx} {μ : Store} {v : Term} {A : Ty} (hok : StoreOk S μ)
    (hv : Value v) (ht : HasType S [] (.app selectKeysFn v) A) :
    ∃ μf ef, Steps μ (.app selectKeysFn v) μf ef ∧
      ((∃ dcs, ef = .loc μ.length ∧ nth? μf μ.length = some (.array dcs) ∧ Written dcs ∧
          (∀ T, SoundM R T μ → SoundM R T μf) ∧ (StoreCutOk R μ → StoreCutOk R μf) ∧
          (∀ l, l < μ.length → nth? μf l = nth? μ l)) ∨
        Fault .error μf ef ∨
        (Fault .unwritten μf ef ∧ ∀ T, SoundM R T μ → Framed T μ → v.Clean T → False)) :=
  selectKeysG_reaches hok hv ht

theorem selectKeys_FillsOwn : FillsOwn R selectKeysFn := selectKeysG_FillsOwn .long

theorem selectKeys_Keeps : Keeps R selectKeysFn := selectKeysG_Keeps .long

theorem selectKeys_InBounds : InBounds R selectKeysFn := selectKeysG_InBounds .long

theorem selectKeysFrom_reaches {S : Ctx} {μ : Store} {v : Term} {A : Ty} (hok : StoreOk S μ)
    (hv : Value v) (ht : HasType S [] (.app selectKeysFromFn v) A) :
    ∃ μf ef, Steps μ (.app selectKeysFromFn v) μf ef ∧
      ((∃ a, ef = .loc a ∧
          (∀ T, SoundM R T μ → SoundM R T μf) ∧ (StoreCutOk R μ → StoreCutOk R μf) ∧
          (∀ l, l < μ.length → nth? μf l = nth? μ l)) ∨
        Fault .error μf ef ∨
        (Fault .unwritten μf ef ∧ ∀ T, SoundM R T μ → Framed T μ → v.Clean T → False)) :=
  selectKeysFromG_reaches hok hv ht

theorem selectKeysFrom_FillsOwn : FillsOwn R selectKeysFromFn := selectKeysFromG_FillsOwn .long

theorem selectKeysFrom_Keeps : Keeps R selectKeysFromFn := selectKeysFromG_Keeps .long

theorem selectKeysFrom_InBounds : InBounds R selectKeysFromFn := selectKeysFromG_InBounds .long

end HobbesCore
