/-
`cmergeWith` fills what it allocates and keeps the arrays that were in the
store, whatever two functions it is handed: the loop of
`HobbesCore/FillCMerge.lean`, gone round as `mergeWith`'s is in
`HobbesCore/RegistryMerge.lean`, with what is known of a call of each of the
two functions.
-/
import HobbesCore.InBounds
import HobbesCore.FillCMerge

namespace HobbesCore

variable {R : Term → Prop} {r : Nat} {f g : Term} {NN : Nat} {Base : Nat → Prop} {μ0 : Store}
  {P : Store → Prop} {Q : Store → Term → Prop}

/-- The last turn of the loop. -/
theorem cm_loop_end (spec : MwSpec R r f NN Base μ0 P Q) {xs ys xi yi ri : Nat} {la lb : Term}
    {μ : Store} {a : Nat} {S : Ctx} {A : Ty} {scs ycs dcs : Cells}
    (ha : nth? μ a = some (cmRec f xs xi scs.length la g ys yi ycs.length lb r ri))
    (hxs : nth? μ xs = some (.array scs)) (hys : nth? μ ys = some (.array ycs))
    (hr : nth? μ r = some (.array dcs)) (hx : xi = scs.length) (hy : yi = ycs.length)
    (hri : ri ≤ dcs.length) (hf : FilledTo ri dcs) (hP : P μ) (hK : KeptBelow r μ0 μ)
    (hok : StoreOk S μ) (ht : HasType S [] (.app cmergeWithStep (.loc a)) A) {m : Nat}
    {μ' : Store} {e' : Term} (h' : StepsN m μ (.app cmergeWithStep (.loc a)) μ' e') :
    Q μ' e' := by
  obtain ⟨μf, ef, hrun, rfl, ⟨dcs', hr', hw'⟩, htr⟩ :=
    cm_end (R := R) ha hxs hys hr hx hy hri hf S A hok ht
  rcases StepsN.past hrun h' with ⟨μ2, e2, hst⟩ | ⟨m', _, h2⟩
  · exact spec.step _ _ _ _ hst
  · obtain ⟨rfl, rfl⟩ := h2.of_value .loc
    exact spec.final _ _ (spec.tr _ _ htr hP) hr' hw' (hK.tr htr)

set_option maxHeartbeats 16000000 in
/--
`cmergeWithStep(f, xs, xi, la, g, ys, yi, lb, r, ri)`, where `r` is the array
being filled, its cells below `ri` are written and nothing is written to the
rest, and `f` and `g` cannot reach `r` or the loop's arguments: every run of
fewer than `NN` steps is where the proof says a run should be.
-/
theorem cm_loop (specF : MwSpec R r f NN Base μ0 P Q) (specG : MwSpec R r g NN Base μ0 P Q)
    {xs ys : Nat} (hxr : xs ≠ r) (hyr : ys ≠ r) (hBx : ¬ Base xs) (hBy : ¬ Base ys) :
    ∀ (k xi yi ri : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty)
      (scs ycs dcs : Cells) (la lb : Term),
      nth? μ a = some (cmRec f xs xi scs.length la g ys yi ycs.length lb r ri) →
      nth? μ xs = some (.array scs) → nth? μ ys = some (.array ycs) →
      nth? μ r = some (.array dcs) → (scs.length - xi) + (ycs.length - yi) ≤ k →
      xi ≤ scs.length → yi ≤ ycs.length → ri ≤ dcs.length → FilledTo ri dcs →
      Framed T μ → T r → T a → ¬ T xs → ¬ T ys → f.Clean T → g.Clean T → (∀ l, Base l → T l) →
      P μ → KeptBelow r μ0 μ → StoreOk S μ → HasType S [] (.app cmergeWithStep (.loc a)) A →
      ∀ (m : Nat) (μ' : Store) (e' : Term), m < NN →
        StepsN m μ (.app cmergeWithStep (.loc a)) μ' e' → Q μ' e' := by
  intro k
  induction k with
  | zero =>
    intro xi yi ri T μ a S A scs ycs dcs la lb ha hxs hys hr hk hxi hyi hri hf hfr hTr hTa hTxs
      hTys hfc hgc hbase hP hK hok ht m μ' e' hm h'
    exact cm_loop_end specF ha hxs hys hr (by omega) (by omega) hri hf hP hK hok ht h'
  | succ k ih =>
    intro xi yi ri T μ a S A scs ycs dcs la lb ha hxs hys hr hk hxi hyi hri hf hfr hTr hTa hTxs
      hTys hfc hgc hbase hP hK hok ht m μ' e' hm h'
    have hd63 := hok.arr_lt hr
    have hrl : r ≤ μ.length := Nat.le_of_lt (nth?_lt _ _ _ hr)
    -- from the end of a turn to the next one
    have next : ∀ (C : Nat → Nat → Prop) (μb : Store) (Sb : Ctx) (scsb ycsb : Cells) (mb : Nat)
        (eb : Term) (μ3 : Store) (e3 : Term), Steps μb eb μ3 e3 →
        CmNext R r f g xs scs.length ys ycs.length C ri dcs μb μ3 e3 → StepsN mb μb eb μ' e' → mb ≤ m →
        StoreOk Sb μb → HasType Sb [] eb A → Framed T μb →
        nth? μb a = some (cmRec f xs xi scs.length la g ys yi ycs.length lb r ri) →
        nth? μb xs = some (.array scsb) → nth? μb ys = some (.array ycsb) →
        scsb.length = scs.length → ycsb.length = ycs.length →
        (∀ xi' yi', C xi' yi' → (scsb.length - xi') + (ycsb.length - yi') ≤ k ∧
          xi' ≤ scsb.length ∧ yi' ≤ ycsb.length) →
        P μb → KeptBelow r μ0 μb → Q μ' e' := by
      intro C μb Sb scsb ycsb mb eb μ3 e3 hrun3 hq3 hrest hmb hokb htb hfrb hab hxsb hysb hxl hyl hC
        hPb hKb
      rcases hq3 with ⟨a', xi', yi', la', lb', μc, v', rfl, ha', hr', htr, hsame, hlo, hhi, hext,
        hext2, hcase, hrlt⟩ | ⟨q, hq, rfl⟩
      · rcases StepsN.past hrun3 hrest with ⟨μ4, e4, hst⟩ | ⟨m3, hm3, h3⟩
        · exact specF.step _ _ _ _ hst
        obtain ⟨S3, hok3, ht3⟩ := hrun3.preserves hokb htb
        have hfr3 := Framed.mark_written hfrb hokb hTr hext hext2
        have hcl : CellsClean (fun l => μb.length ≤ l) _ := hokb.closed hab
        have hfcl : f.Clean (fun l => μb.length ≤ l) := hcl f List.mem_cons_self
        have hgcl : g.Clean (fun l => μb.length ≤ l) := hcl g (by simp)
        obtain ⟨hm1, hm2, hm3'⟩ := hC xi' yi' hcase
        exact ih xi' yi' (ri + 1) _ μ3 a' S3 A scsb ycsb (setNth dcs ri (some v')) la' lb'
          (by rw [hxl, hyl]; exact ha')
          (hsame xs _ hxr hxsb) (hsame ys _ hyr hysb) hr' hm1 hm2 hm3'
          (by rw [length_setNth]; omega) (hf.set hrlt v') hfr3 (.inl hTr) (.inr ⟨hlo, hhi⟩)
          (fun h => h.elim hTxs (fun h => Nat.not_le.mpr (nth?_lt _ _ _ hxsb) h.1))
          (fun h => h.elim hTys (fun h => Nat.not_le.mpr (nth?_lt _ _ _ hysb) h.1))
          (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl))
          (Term.Clean.or g hgc (Term.Clean.mono (fun _ h => h.1) g hgcl))
          (fun l h => .inl (hbase l h)) (specF.tr _ _ htr hPb) (hKb.tr htr) hok3 ht3
          m3 μ' e' (by omega) h3
      · exact specF.at_fault hrun3 hq hrest
    by_cases hxe : xi = scs.length
    · by_cases hye : yi = ycs.length
      · exact cm_loop_end specF ha hxs hys hr hxe hye hri hf hP hK hok ht h'
      -- the first array is at its end
      have hy : yi < ycs.length := by omega
      obtain ⟨cy, hcy⟩ := nth?_of_lt ycs yi hy
      cases cy with
      | none =>
        obtain ⟨e1, hrun, hq⟩ := cm_blankB (r := r) hok ha hxs hys hxe hy hcy
        rcases specF.written _ _ _ hP hys hBy with hW | hQ
        · obtain ⟨v, hv⟩ := hW yi hy
          rw [hcy] at hv
          cases hv
        · exact specF.at_unwritten hrun hq hQ h'
      | some y =>
        obtain ⟨μ3, e3, hrun3, hq3⟩ :=
          cm_onlyB (R := R) ha hxs hys hr hxe hy (by omega) hcy hf S A hok ht
        exact next _ μ S scs ycs m _ μ3 e3 hrun3 hq3 h' (Nat.le_refl _) hok ht hfr ha hxs hys rfl rfl
          (fun xi' yi' h => by obtain ⟨rfl, rfl⟩ := h; omega) hP hK
    have hx : xi < scs.length := by omega
    obtain ⟨cx, hcx⟩ := nth?_of_lt scs xi hx
    cases cx with
    | none =>
      obtain ⟨e1, hrun, hq⟩ := cm_blankA (r := r) hok ha hxs hys hx hyi hcx
      rcases specF.written _ _ _ hP hxs hBx with hW | hQ
      · obtain ⟨v, hv⟩ := hW xi hx
        rw [hcx] at hv
        cases hv
      · exact specF.at_unwritten hrun hq hQ h'
    | some x =>
      by_cases hye : yi = ycs.length
      · -- the second array is at its end
        obtain ⟨μ3, e3, hrun3, hq3⟩ :=
          cm_onlyA (R := R) ha hxs hys hr hx hye (by omega) hcx hf S A hok ht
        exact next _ μ S scs ycs m _ μ3 e3 hrun3 hq3 h' (Nat.le_refl _) hok ht hfr ha hxs hys rfl rfl
          (fun xi' yi' h => by obtain ⟨rfl, rfl⟩ := h; omega) hP hK
      have hy : yi < ycs.length := by omega
      obtain ⟨rest1, hrun1, hlong1, hblank2, hnext⟩ :=
        cm_turn (R := R) hok ha hxs hys hx hy (by omega : ri < 2 ^ 63) hcx
      rcases StepsN.past hrun1 h' with ⟨μ2, e2, hst⟩ | ⟨m1, hm1, h1⟩
      · exact specF.step _ _ _ _ hst
      -- the call of the first function with the cell of the first array
      have hxc : x.Clean T := (hfr.clean xs _ hTxs hxs : CellsClean T scs) x (nth?_mem _ _ _ hcx)
      obtain ⟨hfr1, hnar, _⟩ := Framed.append hfr (o := .record [] []) CellsClean.nil
      obtain ⟨hfrc, hnarg, _⟩ := Framed.append hfr1 (o := .record [".f0"] [some x])
        (CellsClean.cons_some hxc .nil)
      have hclean : (Term.app f (.loc (μ ++ [Obj.record [] []]).length)).Clean T := ⟨hfc, hnarg⟩
      obtain ⟨S1, hok1, ht1⟩ := hrun1.preserves hok ht
      have htr1 : Tr R r μ (μ ++ [.record [] []] ++ [.record [".f0"] [some x]]) :=
        Tr.arg hxs hcx hrl
      rcases specF.call m1 T (fun t => .let_ t rest1) _ _ S1 A _ _ (by omega) (EvalCtx.let_ rest1)
          hfrc hclean hbase (specF.tr _ _ htr1 hP) hok1 ht1 h1 with
        hQ | ⟨j, μv, w, Sv, hj, hw, hrest, hPv, hfrv, heq, hkept, hokv, htv⟩
      · exact hQ
      obtain ⟨n1, rfl⟩ := hlong1 Sv A w htv hw
      have hav : nth? μv a = some (cmRec f xs xi scs.length la g ys yi ycs.length lb r ri) := by rw [heq a hTa]; sto
      have hrv : nth? μv r = some (.array dcs) := by rw [heq r hTr]; sto
      obtain ⟨scs1, hxsv, hle1⟩ := hkept xs scs (by sto)
      obtain ⟨ycs1, hysv, hley1⟩ := hkept ys ycs (by sto)
      obtain ⟨x1, hcx1⟩ := hle1.2 xi x hcx
      have hrlv : r ≤ μv.length := Nat.le_of_lt (nth?_lt _ _ _ hrv)
      have hKv : KeptBelow r μ0 μv := (hK.tr htr1).kept hkept
      obtain ⟨cy, hcy⟩ := nth?_of_lt ycs1 yi (by rw [hley1.1]; exact hy)
      cases cy with
      | none =>
        obtain ⟨e2, hrun, hq⟩ := hblank2 μv n1 ycs1 hav hysv hcy
        rcases specF.written _ _ _ hPv hysv hBy with hW | hQ
        · obtain ⟨v, hv⟩ := hW yi (by rw [hley1.1]; exact hy)
          rw [hcy] at hv
          cases hv
        · exact specF.at_unwritten hrun hq hQ hrest
      | some y =>
        obtain ⟨hyv, _, _⟩ := hokv.arrCell hysv hcy
        obtain ⟨rest2, hrun2, hlong2, hfin⟩ := hnext μv n1 ycs1 y hav hysv hcy hyv
        rcases StepsN.past hrun2 hrest with ⟨μ2, e2, hst⟩ | ⟨m2, hm2, h2⟩
        · exact specF.step _ _ _ _ hst
        -- the call of the second function with the cell of the second array
        have hyc : y.Clean T :=
          (hfrv.clean ys _ hTys hysv : CellsClean T ycs1) y (nth?_mem _ _ _ hcy)
        obtain ⟨hfr2, _, _⟩ := Framed.append hfrv (o := .record [] []) CellsClean.nil
        obtain ⟨hfrc2, hnarg2, _⟩ := Framed.append hfr2 (o := .record [".f0"] [some y])
          (CellsClean.cons_some hyc .nil)
        have hclean2 : (Term.app g (.loc (μv ++ [Obj.record [] []]).length)).Clean T :=
          ⟨hgc, hnarg2⟩
        obtain ⟨S2, hok2, ht2⟩ := hrun2.preserves hokv htv
        have htr2 : Tr R r μv (μv ++ [.record [] []] ++ [.record [".f0"] [some y]]) :=
          Tr.arg hysv hcy hrlv
        rcases specG.call m2 T (fun t => .let_ t rest2) _ _ S2 A _ _ (by omega)
            (EvalCtx.let_ rest2) hfrc2 hclean2 hbase (specG.tr _ _ htr2 hPv) hok2 ht2 h2 with
          hQ | ⟨j2, μw, w2, Sw, hj2, hw2, hrest2, hPw, hfrw, heq2, hkept2, hokw, htw⟩
        · exact hQ
        obtain ⟨n2, rfl⟩ := hlong2 Sw A w2 htw hw2
        have haw : nth? μw a = some (cmRec f xs xi scs.length la g ys yi ycs.length lb r ri) := by
          rw [heq2 a hTa]; sto
        have hrw : nth? μw r = some (.array dcs) := by rw [heq2 r hTr]; sto
        obtain ⟨scs2, hxsw, hle2⟩ := hkept2 xs scs1 (by sto)
        obtain ⟨ycs2, hysw, hley2⟩ := hkept2 ys ycs1 (by sto)
        obtain ⟨x2, hcx2⟩ := hle2.2 xi x1 hcx1
        obtain ⟨y2, hcy2⟩ := hley2.2 yi y hcy
        have hKw : KeptBelow r μ0 μw := (hKv.tr htr2).kept hkept2
        obtain ⟨μ3, e3, hrun3, hq3⟩ :=
          hfin μw n2 scs2 ycs2 dcs x2 y2 haw hxsw hcx2 hysw hcy2 hrw hf Sw A hokw htw
        have hxl : scs2.length = scs.length := hle2.1.trans hle1.1
        have hyl : ycs2.length = ycs.length := hley2.1.trans hley1.1
        exact next _ μw Sw scs2 ycs2 _ _ μ3 e3 hrun3 hq3 hrest2 (by omega) hokw htw hfrw haw
          hxsw hysw hxl hyl (fun xi' yi' h => by
            rcases h with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ <;> omega) hPw hKw

/-! ## From the call of `cmergeWith` to the loop -/

/-- `cmergeWith`'s own code, called on `v`. -/
abbrev cmStart (v : Term) : Term :=
  .let_ (.alen (.proj v ".f1"))
    (.let_ (.alen (.proj v ".f3"))
      (.app cmergeWithStep
        (.argCons ".f0" (.proj v ".f0")
          (.argCons ".f1" (.proj v ".f1")
            (.argCons ".f2" (.lit (.long 0))
              (.argCons ".f3" (.var 1)
                (.argCons ".f4" (.inj ".f0" (.lit .unit))
                  (.argCons ".f5" (.proj v ".f2")
                    (.argCons ".f6" (.proj v ".f3")
                      (.argCons ".f7" (.lit (.long 0))
                        (.argCons ".f8" (.var 0)
                          (.argCons ".f9" (.inj ".f0" (.lit .unit))
                            (.argCons ".f10" (.anew (.app addLensFn
                                (.argCons ".f0" (.var 1) (.argCons ".f1" (.var 0) .recNil))))
                              (.argCons ".f11" (.lit (.long 0))
                                .recNil))))))))))))))

theorem cmergeWithFn_callv {μ : Store} {v : Term} (hv : Value v) [Closed v] :
    Step μ (.app cmergeWithFn v) μ (cmStart v) := by
  have h : Step μ (.app cmergeWithFn v) μ _ := Step.betaFix hv
  simp only [unfolds] at h
  exact h

set_option maxHeartbeats 16000000 in
/--
`cmergeWith(f, xs, g, ys)`, where it has a type, up to its loop: the two
"nothing yet" values and the new array are made, the array as long as the two
arrays together, and nothing that was in the store is changed; or the sum of
the lengths is not a `long` that an array can be as long as, which is an
error; or a member of its argument was not written.
-/
theorem cmergeWith_enter {S : Ctx} {μ : Store} {v : Term} {A : Ty} (hok : StoreOk S μ)
    (hv : Value v) (ht : HasType S [] (.app cmergeWithFn v) A) :
    ∃ μf ef, Steps μ (cmStart v) μf ef ∧
      ((∃ (b j : Nat) (ls : List String) (cs0 : Cells) (f g la lb : Term)
          (xs ys a r n i0 i1 i2 i3 : Nat) (scs ycs : Cells),
          RecRef v b j ∧ nth? μ b = some (.record ls cs0) ∧ nth? cs0 i0 = some (some f) ∧
          nth? cs0 i1 = some (some (.loc xs)) ∧ nth? cs0 i2 = some (some g) ∧
          nth? cs0 i3 = some (some (.loc ys)) ∧
          nth? μ xs = some (.array scs) ∧ nth? μ ys = some (.array ycs) ∧
          ef = .app cmergeWithStep (.loc a) ∧
          nth? μf a = some (cmRec f xs 0 scs.length la g ys 0 ycs.length lb r 0) ∧
          nth? μf r = some (.array (List.replicate n none)) ∧
          (∀ l, l < μ.length → nth? μf l = nth? μ l) ∧ μ.length ≤ r ∧ r < a ∧ a < μf.length ∧
          (∀ M, SoundM R M μ → SoundM R (Marked M r) μf) ∧
          (StoreCutOk R μ → StoreCutOk R μf)) ∨
        (∃ q, Fault q μf ef ∧ q = .error) ∨
        (Fault .unwritten μf ef ∧ ∀ M, ¬ SoundM R M μ)) := by
  have ht0 := ht
  cases ht with
  | app hf ha =>
    haveI : Closed v := ha.closedTm
    obtain ⟨A0, X1, A2, X2, hp0, hp1, hp2, hp3⟩ : ∃ A0 X1 A2 X2,
        HasType S [] (.proj v ".f0") A0 ∧ HasType S [] (.proj v ".f1") (.arr X1) ∧
        HasType S [] (.proj v ".f2") A2 ∧ HasType S [] (.proj v ".f3") (.arr X2) := by
      have hf' := hf
      unfold cmergeWithFn at hf'
      cases hf' with
      | fixfn hbody =>
        cases hbody with
        | let_ hx1 hrest =>
          cases hrest with
          | let_ hx2 hrest =>
            cases hrest with
            | app _ harg =>
              cases harg with
              | argCons h0 hr1 =>
                cases hr1 with
                | argCons _ hr2 =>
                  cases hr2 with
                  | argCons _ hr3 =>
                    cases hr3 with
                    | argCons _ hr4 =>
                      cases hr4 with
                      | argCons _ hr5 =>
                        cases hr5 with
                        | argCons h5 _ =>
                          cases h0 with
                          | proj hv0 hf0 =>
                            cases hv0 with
                            | var hl0 =>
                              cases hl0
                              cases h5 with
                              | proj hv5 hf5 =>
                                cases hv5 with
                                | var hl5 =>
                                  cases hl5
                                  cases hx1 with
                                  | alen hq1 =>
                                    cases hq1 with
                                    | proj hv1 hf1 =>
                                      cases hv1 with
                                      | var hl1 =>
                                        cases hl1
                                        cases hx2 with
                                        | alen hq2 =>
                                          cases hq2 with
                                          | proj hv2 hf2 =>
                                            cases hv2 with
                                            | var hl2 =>
                                              cases hl2
                                              exact ⟨_, _, _, _, .proj ha hf0, .proj ha hf1,
                                                .proj ha hf5, .proj ha hf2⟩
    obtain ⟨b, j, ls, cs0, k0, hr, hb, hi0, hc0⟩ := proj_shape hok hv hp0
    obtain ⟨b1, j1, ls1, cs1, k1, hr1, hb1, hi1, hc1⟩ := proj_shape hok hv hp1
    obtain ⟨b2, j2, ls2, cs2, k2, hr2, hb2, hi2, hc2⟩ := proj_shape hok hv hp2
    obtain ⟨b3, j3, ls3, cs3, k3, hr3, hb3, hi3, hc3⟩ := proj_shape hok hv hp3
    obtain ⟨rfl, rfl⟩ := hr.same hr1
    rw [hb] at hb1
    cases hb1
    obtain ⟨rfl, rfl⟩ := hr.same hr2
    rw [hb] at hb2
    cases hb2
    obtain ⟨rfl, rfl⟩ := hr.same hr3
    rw [hb] at hb3
    cases hb3
    obtain ⟨X, hokX, htX⟩ := preservation (cmergeWithFn_callv hv) hok ht0
    refine (?_ : Reaches μ (cmStart v) _) (S ++ X) A hokX htX
    rcases hc1 with hc1 | ⟨x1, hc1, hx1, S1, hok1, hx1t⟩
    · exact Reaches.done (.inr (.inr ⟨by flt (Fault.projUnwritten hr hb hi1 hc1),
        fun M hM => cellsOk_no_blank _ _ (hM.ok_rec hb (fun _ h => by cases h)) hc1⟩))
    obtain ⟨xs, scs, rfl, hxs, _⟩ := arr_shape hok1 hx1 hx1t
    rcases hc3 with hc3 | ⟨x3, hc3, hx3, S3, hok3, hx3t⟩
    · adv
      exact Reaches.done (.inr (.inr ⟨by flt (Fault.projUnwritten hr hb hi3 hc3),
        fun M hM => cellsOk_no_blank _ _ (hM.ok_rec hb (fun _ h => by cases h)) hc3⟩))
    obtain ⟨ys, ycs, rfl, hys, _⟩ := arr_shape hok3 hx3 hx3t
    rcases hc0 with hc0 | ⟨f, hc0, hfv, _⟩
    · adv
      exact Reaches.done (.inr (.inr ⟨by flt (Fault.projUnwritten hr hb hi0 hc0),
        fun M hM => cellsOk_no_blank _ _ (hM.ok_rec hb (fun _ h => by cases h)) hc0⟩))
    have hb' : nth? (μ ++ [Obj.variant ".f0" (.lit .unit)]) b = some (.record ls cs0) := by sto
    rcases hc2 with hc2 | ⟨g, hc2, hgv, _⟩
    · adv
      exact Reaches.done (.inr (.inr ⟨by flt (Fault.projUnwritten hr hb' hi2 hc2),
        fun M hM => cellsOk_no_blank _ _ (hM.ok_rec hb (fun _ h => by cases h)) hc2⟩))
    have hx0 := ofNat_not_neg (hok.arr_lt hxs)
    have hy0 := ofNat_not_neg (hok.arr_lt hys)
    adv
    advcall
    by_cases hn : 0 ≤ (Int64.ofNat scs.length + Int64.ofNat ycs.length).toInt
    case neg =>
      adv
      exact Reaches.done (.inr (.inl ⟨_, by flt (Fault.newNegative (by omega)),
        rfl⟩))
    adv
    refine Reaches.done (.inl ⟨b, j, ls, cs0, f, g, .loc μ.length,
      .loc (μ ++ [Obj.variant ".f0" (.lit .unit)]).length, xs, ys, _, ?ar,
      (Int64.ofNat scs.length + Int64.ofNat ycs.length).toInt.toNat, _, _, _, _, scs, ycs, hr, hb,
      hc0, hc1, hc2, hc3, hxs, hys, rfl, ?ha, ?hr, ?same, ?rlo, ?ra, ?hi, ?snd, ?cut⟩)
    case ha => sto
    case hr => sto
    case same => exact fun l hl => Ext.nth_eq (by grows) hl
    case rlo => simp only [List.length_append, List.length_cons, List.length_nil]; omega
    case ra => simp only [List.length_append, List.length_cons, List.length_nil]; omega
    case hi => simp only [List.length_append, List.length_cons, List.length_nil]; omega
    case snd =>
      intro M hM
      have hcs := hM.ok_rec hb (fun _ h => by cases h)
      have hfok : f.Ok R := cellsOk_nth _ _ _ hcs hc0
      have hgok : g.Ok R := cellsOk_nth _ _ _ hcs hc2
      snd
    case cut =>
      intro hC
      have hfc : f.cutOk R = true := cellsCutOk_nth cs0 _ f (hC b _ hb) hc0
      have hgc : g.cutOk R = true := cellsCutOk_nth cs0 _ g (hC b _ hb) hc2
      iterate 19 apply StoreCutOk.alloc
      exact hC
      all_goals first
        | exact cellsCutOk_replicate _
        | (simp [Obj.cutOk, cellsCutOk, Term.cutOk, hfc, hgc]; done)

/-! ## The two proofs -/

set_option maxHeartbeats 8000000 in
/--
`cmergeWith` fills what it allocates, whatever it is handed: given that every
function of the registry does on shorter runs, which is what is known of the
runs of the two functions it calls.
-/
theorem cmergeWith_FillsOwnRec (hR : ClosedFns R) : FillsOwnRec R cmergeWithFn := by
  intro NN hrec T μ v S A hμ hfr _ hcl hv hok ht m μ' e' hm h'
  haveI : Closed v := by
    cases ht with
    | app _ ha => exact ha.closedTm
  cases h' with
  | refl => exact ⟨fun hq => hq.no_step (cmergeWithFn_callv hv), fun hv' => by cases hv'⟩
  | @step m0 _ _ _ _ _ _ hs0 rest =>
    obtain ⟨rfl, rfl⟩ := (cmergeWithFn_callv hv).det hs0
    obtain ⟨X, hokX, htX⟩ := preservation (cmergeWithFn_callv hv) hok ht
    obtain ⟨μf, ef, hrun, hq⟩ := cmergeWith_enter (R := R) hok hv ht
    rcases hq with ⟨b, j, ls, cs0, f, g, la, lb, xs, ys, a, r, n, i0, i1, i2, i3, scs, ycs, hr,
      hb, hc0, hc1, hc2, hc3, hxs, hys, rfl, ha, hnew, hsame, hrlo, hra, hhi, hsnd, _⟩ |
      ⟨q, hq, rfl⟩ | ⟨_, hno⟩
    · have hcc : CellsClean T cs0 := hfr.clean b _ (hr.clean hcl) hb
      have hcs := hμ.ok_rec hb (fun _ h => by cases h)
      have hfok : f.Ok R := cellsOk_nth _ _ _ hcs hc0
      have hgok : g.Ok R := cellsOk_nth _ _ _ hcs hc2
      have hfc : f.Clean T := hcc f (nth?_mem _ _ _ hc0)
      have hgc : g.Clean T := hcc g (nth?_mem _ _ _ hc2)
      have hTxs : ¬ T xs := hcc (.loc xs) (nth?_mem _ _ _ hc1)
      have hTys : ¬ T ys := hcc (.loc ys) (nth?_mem _ _ _ hc3)
      have hcl0 : CellsClean (fun l => μ.length ≤ l) cs0 := hok.closed hb
      have hfcl : f.Clean (fun l => μ.length ≤ l) := hcl0 f (nth?_mem _ _ _ hc0)
      have hgcl : g.Clean (fun l => μ.length ≤ l) := hcl0 g (nth?_mem _ _ _ hc2)
      have hxlt := nth?_lt _ _ _ hxs
      have hylt := nth?_lt _ _ _ hys
      rcases StepsN.past hrun rest with ⟨μ2, e2, hst⟩ | ⟨m2, hm2, h2⟩
      · exact ⟨fun hq => hq.no_step hst, fun hv' => (hv'.no_step hst).elim⟩
      obtain ⟨S2, hok2, ht2⟩ := hrun.preserves hokX htX
      have hfr2 := Framed.mark (μ2 := μf) hfr hok (by omega) (fun l hl _ => hsame l hl)
      have specF := mwSpec_fills (r := r) hR hrec (T := T) hfok μ
      have specG := mwSpec_fills (r := r) hR hrec (T := T) hgok μ
      exact cm_loop specF specG (by omega) (by omega)
        (fun h => h.elim hTxs (by omega)) (fun h => h.elim hTys (by omega))
        (scs.length + ycs.length) 0 0 0 _ μf a S2 A scs ycs (List.replicate n none) la lb ha
        (by rw [hsame xs hxlt]; exact hxs) (by rw [hsame ys hylt]; exact hys) hnew (by omega)
        (Nat.zero_le _) (Nat.zero_le _) (Nat.zero_le _) (FilledTo.new _) hfr2
        (.inr ⟨hrlo, by omega⟩) (.inr ⟨by omega, hhi⟩)
        (fun h => h.elim hTxs (fun h => Nat.not_le.mpr hxlt h.1))
        (fun h => h.elim hTys (fun h => Nat.not_le.mpr hylt h.1))
        (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl))
        (Term.Clean.or g hgc (Term.Clean.mono (fun _ h => h.1) g hgcl))
        (fun l h => h.elim .inl (fun e => e ▸ .inr ⟨hrlo, by omega⟩))
        (hsnd T hμ)
        (fun l cs hl h0 => ⟨cs, by rw [hsame l (nth?_lt _ _ _ h0)]; exact h0, .refl cs⟩)
        hok2 ht2 m2 μ' e' (by omega) h2
    · exact fills_of_run hrun (.inr ⟨_, hq, fun e => by cases e⟩) μ' e' rest.steps
    · exact (hno T hμ).elim

set_option maxHeartbeats 8000000 in
/--
`cmergeWith` keeps the arrays that were in the store, whatever it is handed:
the array whose length it sets is the one it made, and the two functions it
calls keep them, given that every function of the registry does on shorter
runs.
-/
theorem cmergeWith_KeepsRec (hT : ClosedTerms R) : KeepsRec R cmergeWithFn := by
  intro n ih μ v S A hμ _ hv hok ht k μ' w hk hs hw
  haveI : Closed v := by
    cases ht with
    | app _ ha => exact ha.closedTm
  cases hs with
  | refl => cases hw
  | @step k0 _ _ _ _ _ _ hs0 rest =>
    obtain ⟨rfl, rfl⟩ := (cmergeWithFn_callv hv).det hs0
    obtain ⟨X, hokX, htX⟩ := preservation (cmergeWithFn_callv hv) hok ht
    obtain ⟨μf, ef, hrun, hq⟩ := cmergeWith_enter (R := R) hok hv ht
    rcases hq with ⟨b, j, ls, cs0, f, g, la, lb, xs, ys, a, r, n', i0, i1, i2, i3, scs, ycs, hr,
      hb, hc0, hc1, hc2, hc3, hxs, hys, rfl, ha, hnew, hsame, hrlo, hra, hhi, _, hcut⟩ |
      ⟨q, hq, rfl⟩ | ⟨hq, _⟩
    · have hfcut : f.cutOk R = true := cellsCutOk_nth cs0 _ f (hμ b _ hb) hc0
      have hgcut : g.cutOk R = true := cellsCutOk_nth cs0 _ g (hμ b _ hb) hc2
      have hcl0 : CellsClean (fun l => μ.length ≤ l) cs0 := hok.closed hb
      have hfcl : f.Clean (fun l => μ.length ≤ l) := hcl0 f (nth?_mem _ _ _ hc0)
      have hgcl : g.Clean (fun l => μ.length ≤ l) := hcl0 g (nth?_mem _ _ _ hc2)
      have hxlt := nth?_lt _ _ _ hxs
      have hylt := nth?_lt _ _ _ hys
      rcases StepsN.past hrun rest with ⟨μ2, e2, hst⟩ | ⟨m2, hm2, h2⟩
      · exact (hw.no_step hst).elim
      obtain ⟨S2, hok2, ht2⟩ := hrun.preserves hokX htX
      have hfr0 : Framed (fun _ => False) μ :=
        ⟨fun l o _ h => Obj.Clean.mono (fun _ h => h.elim) (hok.closed h), fun _ h => h.elim⟩
      have hfr2 := Framed.mark (μ2 := μf) hfr0 hok (by omega) (fun l hl _ => hsame l hl)
      have specF := mwSpec_keeps (r := r) hT (NN := k0 + 1) ih hk hfcut hrlo
      have specG := mwSpec_keeps (r := r) hT (NN := k0 + 1) ih hk hgcut hrlo
      exact cm_loop specF specG (by omega) (by omega) (by omega) (by omega)
        (scs.length + ycs.length) 0 0 0 _ μf a S2 A scs ycs (List.replicate n' none) la lb ha
        (by rw [hsame xs hxlt]; exact hxs) (by rw [hsame ys hylt]; exact hys) hnew (by omega)
        (Nat.zero_le _) (Nat.zero_le _) (Nat.zero_le _) (FilledTo.new _) hfr2
        (.inr ⟨hrlo, by omega⟩) (.inr ⟨by omega, hhi⟩)
        (fun h => h.elim id (fun h => Nat.not_le.mpr hxlt h.1))
        (fun h => h.elim id (fun h => Nat.not_le.mpr hylt h.1))
        (Term.Clean.or f (Term.Clean.mono (fun _ h => h.elim) f hfcl)
          (Term.Clean.mono (fun _ h => h.1) f hfcl))
        (Term.Clean.or g (Term.Clean.mono (fun _ h => h.elim) g hgcl)
          (Term.Clean.mono (fun _ h => h.1) g hgcl))
        (fun l e => e ▸ .inr ⟨hrlo, by omega⟩) (hcut hμ)
        (fun l cs hl h0 => ⟨cs, by rw [hsame l (nth?_lt _ _ _ h0)]; exact h0, .refl cs⟩)
        hok2 ht2 m2 μ' w (by omega) h2 hw
    · rcases StepsN.past hrun rest with ⟨μ2, e2, hst⟩ | ⟨m2, _, h2⟩
      · exact (hw.no_step hst).elim
      · cases h2 with
        | refl => exact (hw.no_fault hq).elim
        | step hs1 _ => exact (hq.no_step hs1).elim
    · rcases StepsN.past hrun rest with ⟨μ2, e2, hst⟩ | ⟨m2, _, h2⟩
      · exact (hw.no_step hst).elim
      · cases h2 with
        | refl => exact (hw.no_fault hq).elim
        | step hs1 _ => exact (hq.no_step hs1).elim

set_option maxHeartbeats 8000000 in
/--
`cmergeWith` is never about to go outside an array, whatever it is handed, where its
run has only checked indexes: the length it sets is no more than the array it
made holds, and the two functions it calls stay inside their arrays, given that every function of the registry does on shorter
runs.
-/
theorem cmergeWith_InBoundsRec (hT : ClosedTerms R) (hK : ∀ F, R F → Keeps R F) :
    InBoundsRec R cmergeWithFn := by
  intro n ih μ v S A hμ _ hv hok ht k μ' w hk hs hw hq'
  haveI : Closed v := by
    cases ht with
    | app _ ha => exact ha.closedTm
  cases hs with
  | refl => exact hq'.no_step (cmergeWithFn_callv hv)
  | @step k0 _ _ _ _ _ _ hs0 rest =>
    obtain ⟨rfl, rfl⟩ := (cmergeWithFn_callv hv).det hs0
    obtain ⟨X, hokX, htX⟩ := preservation (cmergeWithFn_callv hv) hok ht
    obtain ⟨μf, ef, hrun, hq⟩ := cmergeWith_enter (R := R) hok hv ht
    rcases hq with ⟨b, j, ls, cs0, f, g, la, lb, xs, ys, a, r, n', i0, i1, i2, i3, scs, ycs, hr,
      hb, hc0, hc1, hc2, hc3, hxs, hys, rfl, ha, hnew, hsame, hrlo, hra, hhi, _, hcut⟩ |
      ⟨q, hq, rfl⟩ | ⟨hq, _⟩
    · have hfcut : f.cutOk R = true := cellsCutOk_nth cs0 _ f (hμ b _ hb) hc0
      have hgcut : g.cutOk R = true := cellsCutOk_nth cs0 _ g (hμ b _ hb) hc2
      have hcl0 : CellsClean (fun l => μ.length ≤ l) cs0 := hok.closed hb
      have hfcl : f.Clean (fun l => μ.length ≤ l) := hcl0 f (nth?_mem _ _ _ hc0)
      have hgcl : g.Clean (fun l => μ.length ≤ l) := hcl0 g (nth?_mem _ _ _ hc2)
      have hxlt := nth?_lt _ _ _ hxs
      have hylt := nth?_lt _ _ _ hys
      rcases StepsN.past hrun rest with ⟨μ2, e2, hst⟩ | ⟨m2, hm2, h2⟩
      · exact (hq'.no_step hst).elim
      obtain ⟨S2, hok2, ht2⟩ := hrun.preserves hokX htX
      have hfr0 : Framed (fun _ => False) μ :=
        ⟨fun l o _ h => Obj.Clean.mono (fun _ h => h.elim) (hok.closed h), fun _ h => h.elim⟩
      have hfr2 := Framed.mark (μ2 := μf) hfr0 hok (by omega) (fun l hl _ => hsame l hl)
      have specF := mwSpec_inBounds (r := r) (μ := μ) hT hK (NN := k0 + 1) ih hk hfcut
      have specG := mwSpec_inBounds (r := r) (μ := μ) hT hK (NN := k0 + 1) ih hk hgcut
      exact cm_loop specF specG (by omega) (by omega) (by omega) (by omega)
        (scs.length + ycs.length) 0 0 0 _ μf a S2 A scs ycs (List.replicate n' none) la lb ha
        (by rw [hsame xs hxlt]; exact hxs) (by rw [hsame ys hylt]; exact hys) hnew (by omega)
        (Nat.zero_le _) (Nat.zero_le _) (Nat.zero_le _) (FilledTo.new _) hfr2
        (.inr ⟨hrlo, by omega⟩) (.inr ⟨by omega, hhi⟩)
        (fun h => h.elim id (fun h => Nat.not_le.mpr hxlt h.1))
        (fun h => h.elim id (fun h => Nat.not_le.mpr hylt h.1))
        (Term.Clean.or f (Term.Clean.mono (fun _ h => h.elim) f hfcl)
          (Term.Clean.mono (fun _ h => h.1) f hfcl))
        (Term.Clean.or g (Term.Clean.mono (fun _ h => h.elim) g hgcl)
          (Term.Clean.mono (fun _ h => h.1) g hgcl))
        (fun l e => e ▸ .inr ⟨hrlo, by omega⟩) (hcut hμ)
        (fun l cs hl h0 => ⟨cs, by rw [hsame l (nth?_lt _ _ _ h0)]; exact h0, .refl cs⟩)
        hok2 ht2 m2 μ' w (by omega) h2 hw hq'
    · rcases StepsN.past hrun rest with ⟨μ2, e2, hst⟩ | ⟨m2, _, h2⟩
      · exact (hq'.no_step hst).elim
      · cases h2 with
        | refl => cases hq.kind_unique hq'
        | step hs1 _ => exact (hq.no_step hs1).elim
    · rcases StepsN.past hrun rest with ⟨μ2, e2, hst⟩ | ⟨m2, _, h2⟩
      · exact (hq'.no_step hst).elim
      · cases h2 with
        | refl => cases hq.kind_unique hq'
        | step hs1 _ => exact (hq.no_step hs1).elim

end HobbesCore
