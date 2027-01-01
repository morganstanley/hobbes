/-
`mergeWith` fills what it allocates and keeps the arrays that were in the
store, the two things `HobbesCore/Programs.lean` and `HobbesCore/Keeps.lean`
ask of a function of the registry, whatever function it is handed.

The loop calls that function twice a turn, while its array is part written
and before it sets the array's length. The two proofs go round the loop the
same way (`mw_loop`) and differ in what is known of a call: for the first,
that a run of code that is `Ok R` from a store that is written but for the
array being filled is never about to read what was not written (`ok_call`);
for the second, that a run of code with no `unsafeSetLength` of its own keeps
every array (`keeps_runN`). In both the call cannot reach the new array or
the loop's arguments, which were made after the function was (`Frame.lean`).
-/
import HobbesCore.InBounds
import HobbesCore.FillMerge

namespace HobbesCore

variable {R : Term → Prop} {r : Nat}

/-- The arrays that were below `r` in one store are in the other, as long, with the cells written. -/
def KeptBelow (r : Nat) (μ0 μ : Store) : Prop :=
  ∀ (l : Nat) (cs : Cells), l < r → nth? μ0 l = some (.array cs) →
    ∃ cs', nth? μ l = some (.array cs') ∧ ArrLe cs cs'

theorem KeptBelow.tr {μ0 μ μ' : Store} (h : KeptBelow r μ0 μ) (t : Tr R r μ μ') :
    KeptBelow r μ0 μ' := by
  intro l cs hl h0
  obtain ⟨cs', h1, h2⟩ := h l cs hl h0
  exact ⟨cs', (t.2.2.1 l hl).trans h1, h2⟩

theorem KeptBelow.kept {μ0 μ μ' : Store} (h : KeptBelow r μ0 μ) (k : Kept μ μ') :
    KeptBelow r μ0 μ' := by
  intro l cs hl h0
  obtain ⟨cs1, h1, le1⟩ := h l cs hl h0
  obtain ⟨cs2, h2, le2⟩ := k l cs1 h1
  exact ⟨cs2, h2, le1.trans le2⟩

/--
What a proof about the loop has to say of where a run of it can have got to,
`Q`, and of the store, `P`: a run that can take a step, or that has stopped at
an error, is where it should be;
the arrays the loop reads are written, or a read of what was not written is
where it should be; the store stays as it should through what the loop does
to it; a call of the function either leaves the run where it should be or
comes back, having changed nothing that is marked and kept every array; and a
run that ends with the new array written is where it should be.
-/
structure MwSpec (R : Term → Prop) (r : Nat) (f : Term) (NN : Nat) (Base : Nat → Prop)
    (μ0 : Store) (P : Store → Prop) (Q : Store → Term → Prop) : Prop where
  step : ∀ μ e μ2 e2, Step μ e μ2 e2 → Q μ e
  fault : ∀ μ e, Fault .error μ e → Q μ e
  written : ∀ μ l cs, P μ → nth? μ l = some (.array cs) → ¬ Base l →
    Written cs ∨ ∀ μ' e', Fault .unwritten μ' e' → Q μ' e'
  tr : ∀ μ μ', Tr R r μ μ' → P μ → P μ'
  call : ∀ (m : Nat) (T : Nat → Prop) (C : Term → Term) (μc μ' : Store) (S : Ctx) (A : Ty)
      (n : Nat) (e' : Term), m < NN → EvalCtx C → Framed T μc → (Term.app f (.loc n)).Clean T →
      (∀ l, Base l → T l) → P μc → StoreOk S μc → HasType S [] (C (.app f (.loc n))) A →
      StepsN m μc (C (.app f (.loc n))) μ' e' →
      Q μ' e' ∨ ∃ j μv w Sv, j ≤ m ∧ Value w ∧ StepsN (m - j) μv (C w) μ' e' ∧ P μv ∧
        Framed T μv ∧ (∀ l, T l → nth? μv l = nth? μc l) ∧ Kept μc μv ∧ StoreOk Sv μv ∧
        HasType Sv [] (C w) A
  final : ∀ μ' dcs', P μ' → nth? μ' r = some (.array dcs') → Written dcs' → KeptBelow r μ0 μ' →
    Q μ' (.loc r)

variable {f : Term} {NN : Nat} {Base : Nat → Prop} {μ0 : Store} {P : Store → Prop}
  {Q : Store → Term → Prop}

/-- A run that goes by way of a run to an error. -/
theorem MwSpec.at_fault (spec : MwSpec R r f NN Base μ0 P Q) {μ μf μ' : Store} {e ef e' : Term}
    {m : Nat} (hrun : Steps μ e μf ef) (hq : Fault .error μf ef)
    (h' : StepsN m μ e μ' e') : Q μ' e' := by
  rcases StepsN.past hrun h' with ⟨μ2, e2, hst⟩ | ⟨m', _, h2⟩
  · exact spec.step _ _ _ _ hst
  · cases h2 with
    | refl => exact spec.fault _ _ hq
    | step hs _ => exact (hq.no_step hs).elim

/-- A run that goes by way of a run to a read of what was not written. -/
theorem MwSpec.at_unwritten (spec : MwSpec R r f NN Base μ0 P Q) {μ μf μ' : Store}
    {e ef e' : Term} {m : Nat} (hrun : Steps μ e μf ef) (hq : Fault .unwritten μf ef)
    (hQ : ∀ μ' e', Fault .unwritten μ' e' → Q μ' e') (h' : StepsN m μ e μ' e') : Q μ' e' := by
  rcases StepsN.past hrun h' with ⟨μ2, e2, hst⟩ | ⟨m', _, h2⟩
  · exact spec.step _ _ _ _ hst
  · cases h2 with
    | refl => exact hQ _ _ hq
    | step hs _ => exact (hq.no_step hs).elim

/-- The last turn of the loop. -/
theorem mw_loop_end (spec : MwSpec R r f NN Base μ0 P Q) {xs ys : Nat}
    (hxr : xs ≠ r) (hyr : ys ≠ r) (hBx : ¬ Base xs) (hBy : ¬ Base ys)
    {xi yi ri : Nat} {μ : Store} {a : Nat} {S : Ctx} {A : Ty} {scs ycs dcs : Cells}
    (ha : nth? μ a = some (mwRec f xs xi scs.length ys yi ycs.length r ri))
    (hxs : nth? μ xs = some (.array scs)) (hys : nth? μ ys = some (.array ycs))
    (hr : nth? μ r = some (.array dcs)) (hxi : xi ≤ scs.length) (hyi : yi ≤ ycs.length)
    (hri : ri ≤ dcs.length) (hf : FilledTo ri dcs) (hP : P μ) (hK : KeptBelow r μ0 μ)
    (hok : StoreOk S μ) (ht : HasType S [] (.app mergeWithStep (.loc a)) A)
    (hend : xi = scs.length ∨ yi = ycs.length) {m : Nat} {μ' : Store} {e' : Term}
    (h' : StepsN m μ (.app mergeWithStep (.loc a)) μ' e') : Q μ' e' := by
  obtain ⟨μf, ef, hrun, hq⟩ := mw_end (R := R) ha hxs hys hr hxr hyr hxi hyi hri hf hend S A hok ht
  rcases hq with ⟨rfl, ⟨dcs', hr', hw'⟩, htr⟩ | ⟨q, hq, rfl⟩ | ⟨hq, hnw⟩
  · rcases StepsN.past hrun h' with ⟨μ2, e2, hst⟩ | ⟨m', _, h2⟩
    · exact spec.step _ _ _ _ hst
    · obtain ⟨rfl, rfl⟩ := h2.of_value .loc
      exact spec.final _ _ (spec.tr _ _ htr hP) hr' hw' (hK.tr htr)
  · exact spec.at_fault hrun hq h'
  · rcases spec.written _ _ _ hP hxs hBx with hWx | hQ
    · rcases spec.written _ _ _ hP hys hBy with hWy | hQ
      · exact (hnw.elim (fun h => h hWx) (fun h => h hWy)).elim
      · exact spec.at_unwritten hrun hq hQ h'
    · exact spec.at_unwritten hrun hq hQ h'

set_option maxHeartbeats 8000000 in
/--
`mergeWithStep(f, xs, xi, ys, yi, r, ri)`, where `r` is the array being
filled, its cells below `ri` are written and nothing is written to the rest,
and `f` cannot reach `r` or the loop's arguments: every run of fewer than
`NN` steps is where the proof says a run should be.
-/
theorem mw_loop (spec : MwSpec R r f NN Base μ0 P Q) (hfv : Value f) {xs ys : Nat}
    (hxr : xs ≠ r) (hyr : ys ≠ r) (hBx : ¬ Base xs) (hBy : ¬ Base ys) :
    ∀ (k xi yi ri : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty)
      (scs ycs dcs : Cells),
      nth? μ a = some (mwRec f xs xi scs.length ys yi ycs.length r ri) →
      nth? μ xs = some (.array scs) → nth? μ ys = some (.array ycs) →
      nth? μ r = some (.array dcs) → (scs.length - xi) + (ycs.length - yi) ≤ k →
      xi ≤ scs.length → yi ≤ ycs.length → ri ≤ dcs.length → FilledTo ri dcs →
      Framed T μ → T r → T a → ¬ T xs → ¬ T ys → f.Clean T → (∀ l, Base l → T l) → P μ →
      KeptBelow r μ0 μ → StoreOk S μ → HasType S [] (.app mergeWithStep (.loc a)) A →
      ∀ (m : Nat) (μ' : Store) (e' : Term), m < NN →
        StepsN m μ (.app mergeWithStep (.loc a)) μ' e' → Q μ' e' := by
  intro k
  induction k with
  | zero =>
    intro xi yi ri T μ a S A scs ycs dcs ha hxs hys hr hk hxi hyi hri hf hfr hTr hTa hTxs hTys
      hfc hbase hP hK hok ht m μ' e' hm h'
    exact mw_loop_end spec hxr hyr hBx hBy ha hxs hys hr hxi hyi hri hf hP hK hok ht
      (.inl (by omega)) h'
  | succ k ih =>
    intro xi yi ri T μ a S A scs ycs dcs ha hxs hys hr hk hxi hyi hri hf hfr hTr hTa hTxs hTys
      hfc hbase hP hK hok ht m μ' e' hm h'
    by_cases hend : xi = scs.length ∨ yi = ycs.length
    · exact mw_loop_end spec hxr hyr hBx hBy ha hxs hys hr hxi hyi hri hf hP hK hok ht hend h'
    have hx : xi < scs.length := by omega
    have hy : yi < ycs.length := by omega
    have hd63 := hok.arr_lt hr
    have hrl : r ≤ μ.length := Nat.le_of_lt (nth?_lt _ _ _ hr)
    obtain ⟨cx, hcx⟩ := nth?_of_lt scs xi hx
    cases cx with
    | none =>
      obtain ⟨e1, hrun, hq⟩ := mw_blank (r := r) hfv hok ha hxs hys hx hy hcx
      rcases spec.written _ _ _ hP hxs hBx with hW | hQ
      · obtain ⟨v, hv⟩ := hW xi hx
        rw [hcx] at hv
        cases hv
      · exact spec.at_unwritten hrun hq hQ h'
    | some x =>
      obtain ⟨rest1, hrun1, hlong1, hblank2, hnext⟩ :=
        mw_turn (R := R) hfv hok ha hxs hys hx hy (by omega : ri < 2 ^ 63) hcx
      rcases StepsN.past hrun1 h' with ⟨μ2, e2, hst⟩ | ⟨m1, hm1, h1⟩
      · exact spec.step _ _ _ _ hst
      -- the call with the cell of the first array
      have hxc : x.Clean T := (hfr.clean xs _ hTxs hxs : CellsClean T scs) x (nth?_mem _ _ _ hcx)
      obtain ⟨hfr1, hnar, _⟩ := Framed.append hfr (o := .record [] []) CellsClean.nil
      obtain ⟨hfrc, hnarg, _⟩ := Framed.append hfr1 (o := .record [".f0"] [some x])
        (CellsClean.cons_some hxc .nil)
      have hclean : (Term.app f (.loc (μ ++ [Obj.record [] []]).length)).Clean T := ⟨hfc, hnarg⟩
      obtain ⟨S1, hok1, ht1⟩ := hrun1.preserves hok ht
      have htr1 : Tr R r μ (μ ++ [.record [] []] ++ [.record [".f0"] [some x]]) :=
        Tr.arg hxs hcx hrl
      rcases spec.call m1 T (fun t => .let_ t rest1) _ _ S1 A _ _ (by omega) (EvalCtx.let_ rest1)
          hfrc hclean hbase (spec.tr _ _ htr1 hP) hok1 ht1 h1 with
        hQ | ⟨j, μv, w, Sv, hj, hw, hrest, hPv, hfrv, heq, hkept, hokv, htv⟩
      · exact hQ
      obtain ⟨n1, rfl⟩ := hlong1 Sv A w htv hw
      have hav : nth? μv a = some (mwRec f xs xi scs.length ys yi ycs.length r ri) := by rw [heq a hTa]; sto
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
        rcases spec.written _ _ _ hPv hysv hBy with hW | hQ
        · obtain ⟨v, hv⟩ := hW yi (by rw [hley1.1]; exact hy)
          rw [hcy] at hv
          cases hv
        · exact spec.at_unwritten hrun hq hQ hrest
      | some y =>
        obtain ⟨hyv, _, _⟩ := hokv.arrCell hysv hcy
        obtain ⟨rest2, hrun2, hlong2, hfin⟩ := hnext μv n1 ycs1 y hav hysv hcy hyv
        rcases StepsN.past hrun2 hrest with ⟨μ2, e2, hst⟩ | ⟨m2, hm2, h2⟩
        · exact spec.step _ _ _ _ hst
        -- the call with the cell of the second array
        have hyc : y.Clean T :=
          (hfrv.clean ys _ hTys hysv : CellsClean T ycs1) y (nth?_mem _ _ _ hcy)
        obtain ⟨hfr2, _, _⟩ := Framed.append hfrv (o := .record [] []) CellsClean.nil
        obtain ⟨hfrc2, hnarg2, _⟩ := Framed.append hfr2 (o := .record [".f0"] [some y])
          (CellsClean.cons_some hyc .nil)
        have hclean2 : (Term.app f (.loc (μv ++ [Obj.record [] []]).length)).Clean T :=
          ⟨hfc, hnarg2⟩
        obtain ⟨S2, hok2, ht2⟩ := hrun2.preserves hokv htv
        have htr2 : Tr R r μv (μv ++ [.record [] []] ++ [.record [".f0"] [some y]]) :=
          Tr.arg hysv hcy hrlv
        rcases spec.call m2 T (fun t => .let_ t rest2) _ _ S2 A _ _ (by omega)
            (EvalCtx.let_ rest2) hfrc2 hclean2 hbase (spec.tr _ _ htr2 hPv) hok2 ht2 h2 with
          hQ | ⟨j2, μw, w2, Sw, hj2, hw2, hrest2, hPw, hfrw, heq2, hkept2, hokw, htw⟩
        · exact hQ
        obtain ⟨n2, rfl⟩ := hlong2 Sw A w2 htw hw2
        have haw : nth? μw a = some (mwRec f xs xi scs.length ys yi ycs.length r ri) := by rw [heq2 a hTa]; sto
        have hrw : nth? μw r = some (.array dcs) := by rw [heq2 r hTr]; sto
        obtain ⟨scs2, hxsw, hle2⟩ := hkept2 xs scs1 (by sto)
        obtain ⟨ycs2, hysw, hley2⟩ := hkept2 ys ycs1 (by sto)
        obtain ⟨x2, hcx2⟩ := hle2.2 xi x1 hcx1
        obtain ⟨y2, hcy2⟩ := hley2.2 yi y hcy
        have hKw : KeptBelow r μ0 μw := (hKv.tr htr2).kept hkept2
        obtain ⟨μ3, e3, hrun3, hq3⟩ :=
          hfin μw n2 scs2 ycs2 dcs x2 y2 haw hxsw hcx2 hysw hcy2 hrw hf Sw A hokw htw
        rcases hq3 with ⟨a', xi', yi', μc, v', rfl, ha', hr', htr, hsame, hlo, hhi, hext, hext2,
          hcase, hrlt⟩ | ⟨q, hq, rfl⟩
        · rcases StepsN.past hrun3 hrest2 with ⟨μ4, e4, hst⟩ | ⟨m3, hm3, h3⟩
          · exact spec.step _ _ _ _ hst
          obtain ⟨S3, hok3, ht3⟩ := hrun3.preserves hokw htw
          have hfr3 := Framed.mark_written hfrw hokw hTr hext hext2
          have hfcl : f.Clean (fun l => μw.length ≤ l) :=
            (hokw.closed haw : CellsClean _ _) f List.mem_cons_self
          have hxl : scs2.length = scs.length := hle2.1.trans hle1.1
          have hyl : ycs2.length = ycs.length := hley2.1.trans hley1.1
          have hmeas : (scs2.length - xi') + (ycs2.length - yi') ≤ k ∧ xi' ≤ scs2.length ∧
              yi' ≤ ycs2.length := by
            rcases hcase with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ <;> omega
          exact ih xi' yi' (ri + 1) _ μ3 a' S3 A scs2 ycs2 (setNth dcs ri (some v'))
            (by rw [hxl, hyl]; exact ha')
            (hsame xs _ hxr hxsw) (hsame ys _ hyr hysw) hr' hmeas.1 hmeas.2.1 hmeas.2.2
            (by rw [length_setNth]; omega) (hf.set hrlt v') hfr3 (.inl hTr) (.inr ⟨hlo, hhi⟩)
            (fun h => h.elim hTxs (fun h => Nat.not_le.mpr (nth?_lt _ _ _ hxsw) h.1))
            (fun h => h.elim hTys (fun h => Nat.not_le.mpr (nth?_lt _ _ _ hysw) h.1))
            (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl))
            (fun l h => .inl (hbase l h)) (spec.tr _ _ htr hPw) (hKw.tr htr) hok3 ht3
            m3 μ' e' (by omega) h3
        · exact spec.at_fault hrun3 hq hrest2

/-! ## What is known of a call, for each of the two proofs -/

/--
For the proof that the loop fills its array: a call of `f` is a run of code
that is `Ok R` from a store that is written but for the array being filled.
-/
theorem mwSpec_fills (hR : ClosedFns R) {NN : Nat}
    (hrec : ∀ m, m < NN → ∀ G, R G → FillsOwnN R m G) {T : Nat → Prop} {f : Term}
    (hfok : f.Ok R) (μ0 : Store) :
    MwSpec R r f NN (Marked T r) μ0 (fun μ1 => SoundM R (Marked T r) μ1)
      (fun μ1 e1 => ¬ Fault .unwritten μ1 e1 ∧ (Value e1 → e1.Ok R ∧ SoundM R T μ1)) :=
  { step := fun _ _ _ _ hst => ⟨fun hq => hq.no_step hst, fun hv' => (hv'.no_step hst).elim⟩
    fault := fun _ _ hq =>
      ⟨fun hq' => (by cases hq.kind_unique hq'), fun hv' => (hv'.no_fault hq).elim⟩
    written := fun _ _ _ hP hl hB => .inl (cellsOk_written _ (hP.ok_of hl hB))
    tr := fun _ _ htr hP => htr.1 _ hP
    call := by
      intro m1 T1 C μc μ1 S1 A1 n1 e1 hm1 hC hfr1 hcl1 hbase hP hok1 ht1 h1
      have hsT : SoundM R T1 μc :=
        hP.grow hbase hfr1.bound (fun l o _ hn hl => (hP.1 l o hl).1 hn)
      rcases ok_call hR (fun G hG => hrec m1 (by omega) G hG) hC hfr1 hcl1 (.inl ⟨hfok, trivial⟩)
          hsT hok1 ht1 h1 with
        ⟨hnf, hnv⟩ | ⟨j1, μv, w, Sv, hj, hw, hcb, hrest, _, hwok, hsv, hfrv, heq, hokv, htv⟩
      · exact .inl ⟨hnf, fun hv' => (hnv hv').elim⟩
      · exact .inr ⟨j1, μv, w, Sv, hj, hw, hrest, hsv.restore hP hbase heq, hfrv, heq,
          ok_kept hR hcb hw (.inl ⟨hfok, trivial⟩) hsT hok1 (hC.typed ht1).choose_spec, hokv, htv⟩
    final := fun _ _ hP hr' hw' _ =>
      ⟨Value.loc.no_fault, fun _ => ⟨trivial, hP.done hr' hw'⟩⟩ }

/--
For the proof that the loop keeps the arrays that were there: a call of `f`
is a run of code with no `unsafeSetLength` outside the functions of `R`.
-/
theorem mwSpec_keeps (hT : ClosedTerms R) {n NN : Nat}
    (ih : ∀ m, m < n → ∀ G, R G → KeepsN R m G) (hNN : NN ≤ n) {f : Term}
    (hfcut : f.cutOk R = true) {μ : Store} (hr : μ.length ≤ r) :
    MwSpec R r f NN (fun l => l = r) μ (StoreCutOk R)
      (fun μ1 e1 => Value e1 → Kept μ μ1 ∧ e1.cutOk R = true ∧ StoreCutOk R μ1) :=
  { step := fun _ _ _ _ hst hv' => (hv'.no_step hst).elim
    fault := fun _ _ hq hv' => (hv'.no_fault hq).elim
    written := fun _ _ _ _ _ _ => .inr (fun _ _ hq hv' => (hv'.no_fault hq).elim)
    tr := fun _ _ htr hP => htr.2.1 hP
    call := by
      intro m1 T1 C μc μ1 S1 A1 n1 e1 hm1 hC hfr1 hcl1 hbase hP hok1 ht1 h1
      obtain ⟨B, ht0⟩ := hC.typed ht1
      rcases StepsN.focus hC hok1 ht1 h1 with ⟨t', rfl, hrun', hnv⟩ |
        ⟨j1, μv, w1, hj, hw1, hcb, hrest⟩
      · refine .inl (fun hv' => ?_)
        obtain ⟨Sx, hokx, htx⟩ := hrun'.steps.preserves hok1 ht0
        rcases progress hokx htx with hval | ⟨μ3, t3, hst⟩ | ⟨q, hq⟩
        · exact (hnv hval).elim
        · exact (hv'.no_step (hC.step hst)).elim
        · exact (hv'.no_fault (hC.fault hq)).elim
      · obtain ⟨hk1, hwc, hsv⟩ := keeps_runN hT (n := j1)
          (fun F hF => ih j1 (by omega) F hF) hcb (Nat.le_refl _) hok1 ht0
          (by simp [Term.cutOk, hfcut]) hP hw1
        obtain ⟨_, hfrv, heq⟩ := hcb.steps.framed hcl1 hfr1
        obtain ⟨Sv, hokv, htv⟩ := (hC.steps hcb.steps).preserves hok1 ht1
        exact .inr ⟨j1, μv, w1, Sv, hj, hw1, hrest, hsv, hfrv, heq, hk1, hokv, htv⟩
    final := fun _ _ hP _ _ hK _ =>
      ⟨fun l cs hl => hK l cs (Nat.lt_of_lt_of_le (nth?_lt _ _ _ hl) hr) hl, rfl, hP⟩ }

/-! ## From the call of `mergeWith` to the loop -/

/-- `mergeWith`'s own code, called on `v`. -/
abbrev mwStart (v : Term) : Term :=
  .let_ (.alen (.proj v ".f1"))
    (.let_ (.alen (.proj v ".f2"))
      (.app mergeWithStep
        (.argCons ".f0" (.proj v ".f0")
          (.argCons ".f1" (.proj v ".f1")
            (.argCons ".f2" (.lit (.long 0))
              (.argCons ".f3" (.var 1)
                (.argCons ".f4" (.proj v ".f2")
                  (.argCons ".f5" (.lit (.long 0))
                    (.argCons ".f6" (.var 0)
                      (.argCons ".f7" (.anew (.app addLensFn
                          (.argCons ".f0" (.var 1) (.argCons ".f1" (.var 0) .recNil))))
                        (.argCons ".f8" (.lit (.long 0))
                          .recNil)))))))))))

/-- The length of an array is not a negative number. -/
theorem ofNat_not_neg {n : Nat} (hn : n < 2 ^ 63) : ¬ Int64.ofNat n < 0 := by
  rw [Int64.lt_iff_toInt_lt, Int64.toInt_ofNat_of_lt hn, Int64.toInt_zero]
  omega

theorem mergeWithFn_callv {μ : Store} {v : Term} (hv : Value v) [Closed v] :
    Step μ (.app mergeWithFn v) μ (mwStart v) := by
  have h : Step μ (.app mergeWithFn v) μ _ := Step.betaFix hv
  simp only [unfolds] at h
  exact h

set_option maxHeartbeats 8000000 in
/--
`mergeWith(f, xs, ys)`, where it has a type, up to its loop: the new array is
made, as long as the two arrays together, and nothing that was in the store
is changed; or the sum of the lengths is not a `long` that an array can be as
long as, which is an error; or a member of its argument was not written.
-/
theorem mergeWith_enter {S : Ctx} {μ : Store} {v : Term} {A : Ty} (hok : StoreOk S μ)
    (hv : Value v) (ht : HasType S [] (.app mergeWithFn v) A) :
    ∃ μf ef, Steps μ (mwStart v) μf ef ∧
      ((∃ (b j : Nat) (ls : List String) (cs0 : Cells) (f : Term) (xs ys a r n i0 i1 i2 : Nat)
          (scs ycs : Cells),
          RecRef v b j ∧ nth? μ b = some (.record ls cs0) ∧ nth? cs0 i0 = some (some f) ∧
          nth? cs0 i1 = some (some (.loc xs)) ∧ nth? cs0 i2 = some (some (.loc ys)) ∧ Value f ∧
          nth? μ xs = some (.array scs) ∧ nth? μ ys = some (.array ycs) ∧
          ef = .app mergeWithStep (.loc a) ∧
          nth? μf a = some (mwRec f xs 0 scs.length ys 0 ycs.length r 0) ∧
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
    obtain ⟨A0, X1, X2, hp0, hp1, hp2⟩ : ∃ A0 X1 X2, HasType S [] (.proj v ".f0") A0 ∧
        HasType S [] (.proj v ".f1") (.arr X1) ∧ HasType S [] (.proj v ".f2") (.arr X2) := by
      have hf' := hf
      unfold mergeWithFn at hf'
      cases hf' with
      | fixfn hbody =>
        cases hbody with
        | let_ hx1 hrest =>
          cases hrest with
          | let_ hx2 hrest =>
            cases hrest with
            | app _ harg =>
              cases harg with
              | argCons h0 _ =>
                cases h0 with
                | proj hv0 hf0 =>
                  cases hv0 with
                  | var hl0 =>
                    cases hl0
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
                                exact ⟨_, _, _, .proj ha hf0, .proj ha hf1, .proj ha hf2⟩
    obtain ⟨b, j, ls, cs0, k0, hr, hb, hi0, hc0⟩ := proj_shape hok hv hp0
    obtain ⟨b1, j1, ls1, cs1, k1, hr1, hb1, hi1, hc1⟩ := proj_shape hok hv hp1
    obtain ⟨b2, j2, ls2, cs2, k2, hr2, hb2, hi2, hc2⟩ := proj_shape hok hv hp2
    obtain ⟨rfl, rfl⟩ := hr.same hr1
    rw [hb] at hb1
    cases hb1
    obtain ⟨rfl, rfl⟩ := hr.same hr2
    rw [hb] at hb2
    cases hb2
    obtain ⟨X, hokX, htX⟩ := preservation (mergeWithFn_callv hv) hok ht0
    refine (?_ : Reaches μ (mwStart v) _) (S ++ X) A hokX htX
    rcases hc1 with hc1 | ⟨x1, hc1, hx1, S1, hok1, hx1t⟩
    · exact Reaches.done (.inr (.inr ⟨by flt (Fault.projUnwritten hr hb hi1 hc1),
        fun M hM => cellsOk_no_blank _ _ (hM.ok_rec hb (fun _ h => by cases h)) hc1⟩))
    obtain ⟨xs, scs, rfl, hxs, _⟩ := arr_shape hok1 hx1 hx1t
    rcases hc2 with hc2 | ⟨x2, hc2, hx2, S2, hok2, hx2t⟩
    · adv
      exact Reaches.done (.inr (.inr ⟨by flt (Fault.projUnwritten hr hb hi2 hc2),
        fun M hM => cellsOk_no_blank _ _ (hM.ok_rec hb (fun _ h => by cases h)) hc2⟩))
    obtain ⟨ys, ycs, rfl, hys, _⟩ := arr_shape hok2 hx2 hx2t
    rcases hc0 with hc0 | ⟨f, hc0, hfv, _⟩
    · adv
      exact Reaches.done (.inr (.inr ⟨by flt (Fault.projUnwritten hr hb hi0 hc0),
        fun M hM => cellsOk_no_blank _ _ (hM.ok_rec hb (fun _ h => by cases h)) hc0⟩))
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
    refine Reaches.done (.inl ⟨b, j, ls, cs0, f, xs, ys, _, ?ar,
      (Int64.ofNat scs.length + Int64.ofNat ycs.length).toInt.toNat, _, _, _, scs, ycs, hr, hb, hc0, hc1,
      hc2, hfv, hxs, hys, rfl, ?ha, ?hr, ?same, ?rlo, ?ra, ?hi, ?snd, ?cut⟩)
    case ha => sto
    case hr => sto
    case same => exact fun l hl => Ext.nth_eq (by grows) hl
    case rlo => simp only [List.length_append, List.length_cons, List.length_nil]; omega
    case ra => simp only [List.length_append, List.length_cons, List.length_nil]; omega
    case hi => simp only [List.length_append, List.length_cons, List.length_nil]; omega
    case snd =>
      intro M hM
      have hfok : f.Ok R := cellsOk_nth _ _ _ (hM.ok_rec hb (fun _ h => by cases h)) hc0
      snd
    case cut =>
      intro hC
      have hfc : f.cutOk R = true := cellsCutOk_nth cs0 _ f (hC b _ hb) hc0
      iterate 14 apply StoreCutOk.alloc
      exact hC
      all_goals first
        | exact cellsCutOk_replicate _
        | (simp [Obj.cutOk, cellsCutOk, Term.cutOk, hfc]; done)

/-! ## The two proofs -/

set_option maxHeartbeats 8000000 in
/--
`mergeWith` fills what it allocates, whatever it is handed: given that every
function of the registry does on shorter runs, which is what is known of the
runs of the function it calls.
-/
theorem mergeWith_FillsOwnRec (hR : ClosedFns R) : FillsOwnRec R mergeWithFn := by
  intro NN hrec T μ v S A hμ hfr _ hcl hv hok ht m μ' e' hm h'
  haveI : Closed v := by
    cases ht with
    | app _ ha => exact ha.closedTm
  cases h' with
  | refl => exact ⟨fun hq => hq.no_step (mergeWithFn_callv hv), fun hv' => by cases hv'⟩
  | @step m0 _ _ _ _ _ _ hs0 rest =>
    obtain ⟨rfl, rfl⟩ := (mergeWithFn_callv hv).det hs0
    obtain ⟨X, hokX, htX⟩ := preservation (mergeWithFn_callv hv) hok ht
    obtain ⟨μf, ef, hrun, hq⟩ := mergeWith_enter (R := R) hok hv ht
    rcases hq with ⟨b, j, ls, cs0, f, xs, ys, a, r, n, i0, i1, i2, scs, ycs, hr, hb, hc0, hc1, hc2,
      hfv, hxs, hys, rfl, ha, hnew, hsame, hrlo, hra, hhi, hsnd, _⟩ | ⟨q, hq, rfl⟩ | ⟨_, hno⟩
    · have hcc : CellsClean T cs0 := hfr.clean b _ (hr.clean hcl) hb
      have hfok : f.Ok R := cellsOk_nth _ _ _ (hμ.ok_rec hb (fun _ h => by cases h)) hc0
      have hfc : f.Clean T := hcc f (nth?_mem _ _ _ hc0)
      have hTxs : ¬ T xs := hcc (.loc xs) (nth?_mem _ _ _ hc1)
      have hTys : ¬ T ys := hcc (.loc ys) (nth?_mem _ _ _ hc2)
      have hfcl : f.Clean (fun l => μ.length ≤ l) :=
        (hok.closed hb : CellsClean _ _) f (nth?_mem _ _ _ hc0)
      have hxlt := nth?_lt _ _ _ hxs
      have hylt := nth?_lt _ _ _ hys
      rcases StepsN.past hrun rest with ⟨μ2, e2, hst⟩ | ⟨m2, hm2, h2⟩
      · exact ⟨fun hq => hq.no_step hst, fun hv' => (hv'.no_step hst).elim⟩
      obtain ⟨S2, hok2, ht2⟩ := hrun.preserves hokX htX
      have hfr2 := Framed.mark (μ2 := μf) hfr hok (by omega) (fun l hl _ => hsame l hl)
      have spec := mwSpec_fills (r := r) hR hrec (T := T) hfok μ
      exact mw_loop spec hfv (by omega) (by omega)
        (fun h => h.elim hTxs (by omega)) (fun h => h.elim hTys (by omega))
        (scs.length + ycs.length) 0 0 0 _ μf a S2 A scs ycs (List.replicate n none) ha
        (by rw [hsame xs hxlt]; exact hxs) (by rw [hsame ys hylt]; exact hys) hnew (by omega)
        (Nat.zero_le _) (Nat.zero_le _) (Nat.zero_le _) (FilledTo.new _) hfr2
        (.inr ⟨hrlo, by omega⟩) (.inr ⟨by omega, hhi⟩)
        (fun h => h.elim hTxs (fun h => Nat.not_le.mpr hxlt h.1))
        (fun h => h.elim hTys (fun h => Nat.not_le.mpr hylt h.1))
        (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl))
        (fun l h => h.elim .inl (fun e => e ▸ .inr ⟨hrlo, by omega⟩))
        (hsnd T hμ) (fun l cs hl h0 => ⟨cs, by rw [hsame l (nth?_lt _ _ _ h0)]; exact h0, .refl cs⟩)
        hok2 ht2 m2 μ' e' (by omega) h2
    · exact fills_of_run hrun (.inr ⟨_, hq, fun e => by cases e⟩) μ' e' rest.steps
    · exact (hno T hμ).elim

set_option maxHeartbeats 8000000 in
/--
`mergeWith` keeps the arrays that were in the store, whatever it is handed:
the array whose length it sets is the one it made, and the function it calls
keeps them, given that every function of the registry does on shorter runs.
-/
theorem mergeWith_KeepsRec (hT : ClosedTerms R) : KeepsRec R mergeWithFn := by
  intro n ih μ v S A hμ _ hv hok ht k μ' w hk hs hw
  haveI : Closed v := by
    cases ht with
    | app _ ha => exact ha.closedTm
  cases hs with
  | refl => cases hw
  | @step k0 _ _ _ _ _ _ hs0 rest =>
    obtain ⟨rfl, rfl⟩ := (mergeWithFn_callv hv).det hs0
    obtain ⟨X, hokX, htX⟩ := preservation (mergeWithFn_callv hv) hok ht
    obtain ⟨μf, ef, hrun, hq⟩ := mergeWith_enter (R := R) hok hv ht
    rcases hq with ⟨b, j, ls, cs0, f, xs, ys, a, r, n', i0, i1, i2, scs, ycs, hr, hb, hc0, hc1, hc2,
      hfv, hxs, hys, rfl, ha, hnew, hsame, hrlo, hra, hhi, _, hcut⟩ | ⟨q, hq, rfl⟩ | ⟨hq, _⟩
    · have hfcut : f.cutOk R = true := cellsCutOk_nth cs0 _ f (hμ b _ hb) hc0
      have hfcl : f.Clean (fun l => μ.length ≤ l) :=
        (hok.closed hb : CellsClean _ _) f (nth?_mem _ _ _ hc0)
      have hxlt := nth?_lt _ _ _ hxs
      have hylt := nth?_lt _ _ _ hys
      rcases StepsN.past hrun rest with ⟨μ2, e2, hst⟩ | ⟨m2, hm2, h2⟩
      · exact (hw.no_step hst).elim
      obtain ⟨S2, hok2, ht2⟩ := hrun.preserves hokX htX
      have hfr0 : Framed (fun _ => False) μ :=
        ⟨fun l o _ h => Obj.Clean.mono (fun _ h => h.elim) (hok.closed h), fun _ h => h.elim⟩
      have hfr2 := Framed.mark (μ2 := μf) hfr0 hok (by omega) (fun l hl _ => hsame l hl)
      have spec := mwSpec_keeps (r := r) hT (NN := k0 + 1) ih hk hfcut hrlo
      exact mw_loop spec hfv (by omega) (by omega) (by omega)
        (by omega) (scs.length + ycs.length) 0 0 0 _ μf a S2 A scs ycs
        (List.replicate n' none) ha (by rw [hsame xs hxlt]; exact hxs)
        (by rw [hsame ys hylt]; exact hys) hnew (by omega) (Nat.zero_le _) (Nat.zero_le _)
        (Nat.zero_le _) (FilledTo.new _) hfr2 (.inr ⟨hrlo, by omega⟩)
        (.inr ⟨by omega, hhi⟩) (fun h => h.elim id (fun h => Nat.not_le.mpr hxlt h.1))
        (fun h => h.elim id (fun h => Nat.not_le.mpr hylt h.1))
        (Term.Clean.or f (Term.Clean.mono (fun _ h => h.elim) f hfcl)
          (Term.Clean.mono (fun _ h => h.1) f hfcl))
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

/--
For the proof that the loop is never about to go outside an array: a call of
`f` is a run of code with no `unsafeSetLength` outside the functions of `R`,
and where it has only checked indexes it stays inside its arrays, given that
every function of `R` does on shorter runs.
-/
theorem mwSpec_inBounds (hT : ClosedTerms R) (hK : ∀ F, R F → Keeps R F) {n NN : Nat}
    (ih : ∀ m, m < n → ∀ G, R G → InBoundsN R m G) (hNN : NN ≤ n) {f : Term}
    (hfcut : f.cutOk R = true) {μ : Store} :
    MwSpec R r f NN (fun l => l = r) μ (StoreCutOk R)
      (fun μ1 e1 => e1.idxOk = true → ¬ Fault .outOfBounds μ1 e1) :=
  { step := fun _ _ _ _ hst _ hq' => hq'.no_step hst
    fault := fun _ _ hq _ hq' => by cases hq.kind_unique hq'
    written := fun _ _ _ _ _ _ => .inr (fun _ _ hq _ hq' => by cases hq.kind_unique hq')
    tr := fun _ _ htr hP => htr.2.1 hP
    call := by
      intro m1 T1 C μc μ1 S1 A1 n1 e1 hm1 hC hfr1 hcl1 hbase hP hok1 ht1 h1
      obtain ⟨B, ht0⟩ := hC.typed ht1
      rcases StepsN.focus hC hok1 ht1 h1 with ⟨t', rfl, hrun', hnv⟩ |
        ⟨j1, μv, w1, hj, hw1, hcb, hrest⟩
      · refine .inl (fun hi hq' => ?_)
        have hno := inBounds_runN hT (n := m1) (fun F hF => (hK F hF).upTo m1)
          (fun F hF => ih m1 (by omega) F hF) hrun' (Nat.le_refl _) hok1 ht0
          (by simp [Term.cutOk, hfcut]) hP (hC.idx _ hi)
        obtain ⟨Sx, hokx, htx⟩ := hrun'.steps.preserves hok1 ht0
        rcases progress hokx htx with hval | ⟨μ3, t3, hst⟩ | ⟨q, hq⟩
        · exact hnv hval
        · exact hq'.no_step (hC.step hst)
        · cases (hC.fault hq).kind_unique hq'
          exact hno hq
      · obtain ⟨hk1, hwc, hsv⟩ := keeps_run hT hK hcb.steps hok1 ht0
          (by simp [Term.cutOk, hfcut]) hP hw1
        obtain ⟨_, hfrv, heq⟩ := hcb.steps.framed hcl1 hfr1
        obtain ⟨Sv, hokv, htv⟩ := (hC.steps hcb.steps).preserves hok1 ht1
        exact .inr ⟨j1, μv, w1, Sv, hj, hw1, hrest, hsv, hfrv, heq, hk1, hokv, htv⟩
    final := fun _ _ _ _ _ _ _ hq' => Value.loc.no_fault hq' }

set_option maxHeartbeats 8000000 in
/--
`mergeWith` is never about to go outside an array, whatever it is handed, where its
run has only checked indexes: the length it sets is no more than the array it
made holds, and the function it calls stays inside its arrays, given that every function of the registry does on shorter
runs.
-/
theorem mergeWith_InBoundsRec (hT : ClosedTerms R) (hK : ∀ F, R F → Keeps R F) :
    InBoundsRec R mergeWithFn := by
  intro n ih μ v S A hμ _ hv hok ht k μ' w hk hs hw hq'
  haveI : Closed v := by
    cases ht with
    | app _ ha => exact ha.closedTm
  cases hs with
  | refl => exact hq'.no_step (mergeWithFn_callv hv)
  | @step k0 _ _ _ _ _ _ hs0 rest =>
    obtain ⟨rfl, rfl⟩ := (mergeWithFn_callv hv).det hs0
    obtain ⟨X, hokX, htX⟩ := preservation (mergeWithFn_callv hv) hok ht
    obtain ⟨μf, ef, hrun, hq⟩ := mergeWith_enter (R := R) hok hv ht
    rcases hq with ⟨b, j, ls, cs0, f, xs, ys, a, r, n', i0, i1, i2, scs, ycs, hr, hb, hc0, hc1, hc2,
      hfv, hxs, hys, rfl, ha, hnew, hsame, hrlo, hra, hhi, _, hcut⟩ | ⟨q, hq, rfl⟩ | ⟨hq, _⟩
    · have hfcut : f.cutOk R = true := cellsCutOk_nth cs0 _ f (hμ b _ hb) hc0
      have hfcl : f.Clean (fun l => μ.length ≤ l) :=
        (hok.closed hb : CellsClean _ _) f (nth?_mem _ _ _ hc0)
      have hxlt := nth?_lt _ _ _ hxs
      have hylt := nth?_lt _ _ _ hys
      rcases StepsN.past hrun rest with ⟨μ2, e2, hst⟩ | ⟨m2, hm2, h2⟩
      · exact (hq'.no_step hst).elim
      obtain ⟨S2, hok2, ht2⟩ := hrun.preserves hokX htX
      have hfr0 : Framed (fun _ => False) μ :=
        ⟨fun l o _ h => Obj.Clean.mono (fun _ h => h.elim) (hok.closed h), fun _ h => h.elim⟩
      have hfr2 := Framed.mark (μ2 := μf) hfr0 hok (by omega) (fun l hl _ => hsame l hl)
      have spec := mwSpec_inBounds (r := r) (μ := μ) hT hK (NN := k0 + 1) ih hk hfcut
      exact mw_loop spec hfv (by omega) (by omega) (by omega)
        (by omega) (scs.length + ycs.length) 0 0 0 _ μf a S2 A scs ycs
        (List.replicate n' none) ha (by rw [hsame xs hxlt]; exact hxs)
        (by rw [hsame ys hylt]; exact hys) hnew (by omega) (Nat.zero_le _) (Nat.zero_le _)
        (Nat.zero_le _) (FilledTo.new _) hfr2 (.inr ⟨hrlo, by omega⟩)
        (.inr ⟨by omega, hhi⟩) (fun h => h.elim id (fun h => Nat.not_le.mpr hxlt h.1))
        (fun h => h.elim id (fun h => Nat.not_le.mpr hylt h.1))
        (Term.Clean.or f (Term.Clean.mono (fun _ h => h.elim) f hfcl)
          (Term.Clean.mono (fun _ h => h.1) f hfcl))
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
