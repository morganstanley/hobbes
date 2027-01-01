/-
The loops that go by a class's methods fill what they allocate, in the sense
of `HobbesCore/Programs.lean`: `fmap` at arrays, which is what a comprehension
compiles to, for any `apply` and `element` that are `Ok R`.

Each turn of the loop runs `apply(f, element(xs, i))` and writes what comes
back. That term names the function and the argument, which cannot reach the
new array or the loop's own records, so it is a program's run from a store
with an array being filled (`ok_call`), whatever `apply` and `element` are.
-/
import HobbesCore.RegistryZip

namespace HobbesCore

variable {R : Term → Prop} {T : Nat → Prop}

set_option maxHeartbeats 8000000 in
/--
`fmapArrStep(f, xs, i, ys)`, where `ys` is the array being filled, its cells
below `i` are written, and neither `f` nor `xs` names `ys` or the loop's own
arguments. Given that every function of the registry fills what it allocates
on the runs of fewer than `NN` steps, a run of fewer than `NN` steps is never
about to read what was not written, and if it has come to a value everything
in the store is written, `ys` too.
-/
theorem fmapStepG_fillsOwn (hR : ClosedFns R) {ap el : Term} [Code ap] [Code el]
    (hapok : ap.Ok R) (helok : el.Ok R) {ys n NN : Nat} {T0 : Nat → Prop}
    (hrec : ∀ m, m < NN → ∀ G, R G → FillsOwnN R m G) (hn : n < 2 ^ 63) :
    ∀ (k i : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty) (f xv : Term)
      (dcs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some xv, some (.lit (.long (Int64.ofNat i))), some (.loc ys)]) →
      nth? μ ys = some (.array dcs) → dcs.length = n → i + k = n → FilledTo i dcs →
      Framed T μ → T ys → T a → f.Clean T → xv.Clean T → Value f → Value xv →
      (∀ l, T0 l → T l) → (∀ l, T l → l < μ.length) → SoundM R (Marked T0 ys) μ →
      StoreOk S μ → HasType S [] (.app (fmapStepG ap el) (.loc a)) A →
      ∀ (m : Nat) (μ' : Store) (e' : Term), m < NN →
        StepsN m μ (.app (fmapStepG ap el) (.loc a)) μ' e' →
        ¬ Fault .unwritten μ' e' ∧ (Value e' → e'.Ok R ∧ SoundM R T0 μ')
  | 0, i, T, μ, a, S, A, f, xv, dcs, ha, hys, hdl, hik, hfill, hfr, hTys, hTa, hfc, hxc, hfv, hxv,
      hbase, hbd, hsnd, hok, ht => by
    intro m μ' e' hm h'
    have hi : Int64.ofNat i = Int64.ofNat dcs.length := by
      have : i = n := by omega
      rw [hdl, this]
    have hseg : Steps μ (.app (fmapStepG ap el) (.loc a)) μ (.loc ys) := by
      apply Steps.step fmapStepG_call
      stps
      exact .refl
    have hid : i = dcs.length := by omega
    subst hid
    rcases StepsN.past hseg h' with ⟨μ2, e2, hst⟩ | ⟨m', _, h2⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    · obtain ⟨rfl, rfl⟩ := h2.of_value .loc
      exact ⟨fun hq => Value.loc.no_fault hq, fun _ => ⟨trivial, hsnd.done hys hfill.written⟩⟩
  | k + 1, i, T, μ, a, S, A, f, xv, dcs, ha, hys, hdl, hik, hfill, hfr, hTys, hTa, hfc, hxc, hfv,
      hxv, hbase, hbd, hsnd, hok, ht => by
    intro m μ' e' hm h'
    have hap : Value ap := Code.value
    have hel : Value el := Code.value
    have hcs : cellsOk R [some f, some xv, some (.lit (.long (Int64.ofNat i))), some (.loc ys)] :=
      hsnd.ok_rec ha (fun _ e => by cases e)
    have hfok : f.Ok R := hcs.1
    have hxok : xv.Ok R := hcs.2.1
    have hi63 : i < 2 ^ 63 := by omega
    obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
    have hne : ¬ Int64.ofNat i = Int64.ofNat dcs.length := by
      intro h
      have := int64_ofNat_inj hi63 (by omega) h
      omega
    have hne' : ¬ Int64.ofNat i = Int64.ofNat n := hdl ▸ hne
    have hblank : nth? dcs i = some none := hfill.2 i (Nat.le_refl _) (by omega)
    rw [← hin] at hblank
    have hlit : (Term.lit (.long (Int64.ofNat i))).Clean T := trivial
    -- up to the call of `element`
    have hseg1 : ∃ μc c, Steps μ (.app (fmapStepG ap el) (.loc a)) μc
          (fmapAtG ap el ys (Int64.ofNat i) a (.app ap (.argCons ".f0" f
            (.argCons ".f1" (.app el (.loc c)) .recNil)))) ∧ Framed T μc ∧ ¬ T c ∧
        nth? μc ys = some (.array dcs) ∧
        nth? μc a = some (.record [".f0", ".f1", ".f2", ".f3"]
          [some f, some xv, some (.lit (.long (Int64.ofNat i))), some (.loc ys)]) ∧
        SoundM R (Marked T0 ys) μc ∧ μ.length ≤ μc.length := by
      refine ⟨?st, ?cb, ?run, ?fr, ?nc, ?g1, ?g2, ?g3, ?g4⟩
      case run =>
        apply Steps.step fmapStepG_call
        stps
        exact .refl
      case g1 => sto
      case g2 => sto
      case g3 => snd
      case g4 => simp only [List.length_append, List.length_cons, List.length_nil]; omega
      all_goals
        have h1 := hfr.push (o := .record [] []) CellsClean.nil
        have h2 := h1.push (o := .record [".f1"] [some (.lit (.long (Int64.ofNat i)))])
          (CellsClean.cons_some hlit .nil)
        have h3 := Framed.append h2
          (o := .record [".f0", ".f1"] [some xv, some (.lit (.long (Int64.ofNat i)))])
          (CellsClean.cons_some hxc (.cons_some hlit .nil))
      case fr => exact h3.1
      case nc => exact h3.2.1
    obtain ⟨μc, c, hseg1, hfrc, hnc, hysc, hac, hsc, hlenc⟩ := hseg1
    obtain ⟨S1, hok1, ht1⟩ := hseg1.preserves hok ht
    have EC := (EvalCtx.let_ (fmapRestG ap el a)).comp
      (EvalCtx.asetV (k := .checked) (a := .loc ys) (i := .lit (.long (Int64.ofNat i))) .loc .lit)
    have hsub : ∀ l, Marked T0 ys l → T l := fun l h => h.elim (hbase l) (fun e => e ▸ hTys)
    have hsT : SoundM R T μc :=
      hsc.grow hsub (fun l h => by have := hbd l h; omega)
        (fun l o _ hn hl => (hsc.1 l o hl).1 hn)
    rcases StepsN.past hseg1 h' with ⟨μ2, e2, hst⟩ | ⟨m1, hm1, h1⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    rcases ok_call hR (fun G hG => hrec m1 (by omega) G hG) EC hfrc
        (t0 := .app ap (.argCons ".f0" f (.argCons ".f1" (.app el (.loc c)) .recNil)))
        ⟨Code.clean_any ap T, hfc, ⟨Code.clean_any el T, hnc⟩, trivial⟩
        (.inl ⟨hapok, hfok, (.inl ⟨helok, trivial⟩), trivial⟩) hsT hok1 ht1 h1
      with ⟨hnf, hnv⟩ | ⟨j, μv, w, Sv, hj, hw, hcb, hrest, _, hwok, hsv, hfrv, heq, hokv, htv⟩
    · -- the run is in `element`, `apply` or `f`
      exact ⟨hnf, fun hv => (hnv hv).elim⟩
    -- the call has come back with a value
    have hysv : nth? μv ys = some (.array dcs) := by rw [heq ys hTys]; exact hysc
    have hav : nth? μv a = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some xv, some (.lit (.long (Int64.ofNat i))), some (.loc ys)]) := by
      rw [heq a hTa]; exact hac
    have hay : a ≠ ys := ne_of_obj hav hysv (fun e => by cases e)
    obtain ⟨μ1, w', hext, hwr⟩ := write_blank hokv htv hw hysv hi0 hblank
    have hsv0 : SoundM R (Marked T0 ys) μv := hsv.restore hsc hsub heq
    have hs1 : SoundM R (Marked T0 ys) (setCell μ1 ys (Int64.ofNat i).toInt.toNat (some w')) :=
      aset_step_sound hw hwr hsv0 hwok
    have hseg3 : ∃ μ2 a2, Steps μv (fmapAtG ap el ys (Int64.ofNat i) a w) μ2
          (.app (fmapStepG ap el) (.loc a2)) ∧
        nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3"]
          [some f, some xv, some (.lit (.long (Int64.ofNat i + Int32.toInt64 1))),
            some (.loc ys)]) ∧
        nth? μ2 ys = some (.array (setNth dcs (Int64.ofNat i).toInt.toNat (some w'))) ∧
        Ext (setCell μ1 ys (Int64.ofNat i).toInt.toNat (some w')) μ2 ∧
        μv.length ≤ a2 ∧ a2 < μ2.length ∧ SoundM R (Marked T0 ys) μ2 := by
      refine ⟨?store2, ?args2, ?run2, ?g1C, ?g2C, ?g4C, ?g5C, ?g6C, ?g7C⟩
      case run2 =>
        apply Steps.step hwr
        unfold fmapRestG
        stps
        call
        stps
        exact .refl
      case g1C => sto
      case g2C => sto
      case g4C => grows
      case g7C => snd
      case g5C =>
        have := hext.length_le
        simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
        omega
      case g6C =>
        simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
        omega
    obtain ⟨μ2, a2, hseg3, ha2, hys2, hext2, hale, halt, hs2⟩ := hseg3
    obtain ⟨S3, hok3, ht3⟩ := hseg3.preserves hokv htv
    have hfr2 := Framed.mark_written hfrv hokv hTys hext hext2
    have hcl := (hokv.closed hav : CellsClean _ _)
    have hfcl : f.Clean (fun l => μv.length ≤ l) := hcl f List.mem_cons_self
    have hxcl : xv.Clean (fun l => μv.length ≤ l) :=
      hcl xv (List.mem_cons_of_mem _ List.mem_cons_self)
    rw [← int64_ofNat_succ] at ha2
    have hlen2 : μv.length ≤ μ2.length := by
      have h1 := hext.length_le
      have h2 := hext2.length_le
      rw [length_setCell] at h2
      omega
    rcases StepsN.past hseg3 hrest with ⟨μ3, e3, hst⟩ | ⟨m2, hm2, h2⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    refine fmapStepG_fillsOwn hR hapok helok hrec hn k (i + 1) _ μ2 a2 S3 A f xv
      (setNth dcs (Int64.ofNat i).toInt.toNat (some w')) ha2 hys2
      (by rw [length_setNth]; exact hdl) (by omega) ?_ hfr2 (.inl hTys) (.inr ⟨hale, halt⟩)
      (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl))
      (Term.Clean.or xv hxc (Term.Clean.mono (fun _ h => h.1) xv hxcl)) hfv hxv
      (fun l h => .inl (hbase l h)) ?_ hs2 hok3 ht3 m2 μ' e' (by omega) h2
    · rw [hin]; exact hfill.set (by omega) w'
    · intro l h
      rcases h with h | h
      · have := hsv.2 l h
        omega
      · exact h.2

theorem fmapG_callv {ap el : Term} [Code ap] [Code el] {μ : Store} {v : Term} (hv : Value v)
    [Closed v] :
    Step μ (.app (fmapG ap el) v) μ
  (.app (fmapStepG ap el)
    (.argCons ".f0" (.proj v ".f0")
      (.argCons ".f1" (.proj v ".f1")
        (.argCons ".f2" (.lit (.long 0))
          (.argCons ".f3" (.anew (.alen (.proj v ".f1")))
            .recNil))))) := by
  have h : Step μ (.app (fmapG ap el) v) μ _ := Step.betaFix (b := _) hv
  simp only [unfolds] at h
  exact h

set_option maxHeartbeats 8000000 in
/--
`fmap` at arrays fills what it allocates, whatever it is handed and whatever
`apply` and `element` it goes by: given that every function of the registry
does on shorter runs.
-/
theorem fmap_FillsOwnRec (hR : ClosedFns R) {ap el : Term} [Code ap] [Code el]
    (hapok : ap.Ok R) (helok : el.Ok R) : FillsOwnRec R (fmapG ap el) := by
  intro NN hrec T μ v S A hμ hfr _ hcl hv hok ht m μ' e' hm h'
  cases ht with
  | app hf ha =>
    haveI : Closed v := ha.closedTm
    have hp : ∃ A0 B0, HasType S [] (.proj v ".f0") A0 ∧
        HasType S [] (.proj v ".f1") (.arr B0) := by
      have hf' := hf
      unfold fmapG at hf'
      cases hf' with
      | fixfn hbody =>
        cases hbody with
        | app _ harg =>
          cases harg with
          | argCons h0 hr1 =>
            cases hr1 with
            | argCons _ hr2 =>
              cases hr2 with
              | argCons _ hr3 =>
                cases hr3 with
                | argCons hnew _ =>
                  cases hnew with
                  | anew hlen =>
                    cases hlen with
                    | alen hpj =>
                      cases h0 with
                      | proj hvar0 hfld0 =>
                        cases hvar0 with
                        | var hl0 =>
                          cases hl0
                          cases hpj with
                          | proj hvar hfld =>
                            cases hvar with
                            | var hl =>
                              cases hl
                              exact ⟨_, _, .proj ha hfld0, .proj ha hfld⟩
    obtain ⟨A0, B0, hp0, hp1⟩ := hp
    obtain ⟨b, j, ls, cs0, k0, f, hr, hb, hi0, hc0, hfv, _⟩ := proj_reads hok hv hp0 hμ
    obtain ⟨b', j', ls', cs0', k1, xs, scs, hr', hb', hi1, hc1, hxs, hsw, hTxs, _⟩ :=
      proj_reads_array hok hv hp1 hμ hfr hcl
    obtain ⟨rfl, rfl⟩ := hr.same hr'
    rw [hb] at hb'
    cases hb'
    have hbT : ¬ T b := hr.clean hcl
    have hfc : f.Clean T := (hfr.clean b _ hbT hb : CellsClean T cs0) f (nth?_mem _ _ _ hc0)
    have hfcl : f.Clean (fun l => μ.length ≤ l) :=
      (hok.closed hb : CellsClean _ _) f (nth?_mem _ _ _ hc0)
    have hfok : f.Ok R :=
      cellsOk_nth _ _ _ (hμ.ok_rec hb (fun _ h => by cases h)) hc0
    have hxlt := nth?_lt _ _ _ hxs
    have hlt := hok.arr_lt hxs
    obtain ⟨hL0, hLn⟩ := int64_ofNat_toInt hlt
    cases h' with
    | refl =>
      exact ⟨fun hq => hq.no_step (fmapG_callv hv), fun hv' => by cases hv'⟩
    | @step m0 _ _ _ _ _ _ hs0 rest =>
      obtain ⟨rfl, rfl⟩ := (fmapG_callv hv).det hs0
      have hseg : ∃ μ2 a2, Steps μ (.app (fmapStepG ap el)
            (.argCons ".f0" (.proj v ".f0")
              (.argCons ".f1" (.proj v ".f1")
                (.argCons ".f2" (.lit (.long 0))
                  (.argCons ".f3" (.anew (.alen (.proj v ".f1")))
                    .recNil))))) μ2 (.app (fmapStepG ap el) (.loc a2)) ∧
          nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3"]
            [some f, some (.loc xs), some (.lit (.long (Int64.ofNat 0))),
              some (.loc μ.length)]) ∧
          nth? μ2 μ.length = some (.array
            (List.replicate (Int64.ofNat scs.length).toInt.toNat none)) ∧
          (∀ l, l < μ.length → nth? μ2 l = nth? μ l) ∧ μ.length < a2 ∧ a2 < μ2.length ∧
          SoundM R (Marked T μ.length) μ2 := by
        refine ⟨?store, ?args, ?run, ?g1, ?g2, ?g4, ?g5, ?g6, ?g7⟩
        case run =>
          stps
          exact .refl
        case g1 => sto
        case g2 => sto
        case g4 => exact fun l hl => Ext.nth_eq (by grows) hl
        case g5 => simp only [List.length_append, List.length_cons, List.length_nil]; omega
        case g6 => simp only [List.length_append, List.length_cons, List.length_nil]; omega
        case g7 => snd
      obtain ⟨μ2, a2, hseg, ha2, hys2, hsame, hlo, hhi, hs2⟩ := hseg
      rw [hLn] at hys2
      obtain ⟨S2, hok2, ht2⟩ :=
        (Steps.step (fmapG_callv hv) hseg).preserves hok (.app hf ha)
      have hfr2 := Framed.mark (μ2 := μ2) hfr hok (by omega) (fun l hl _ => hsame l hl)
      rcases StepsN.past hseg rest with ⟨μ3, e3, hst⟩ | ⟨m2, hm2, h2⟩
      · exact ⟨fun hq => hq.no_step hst, fun hv' => (hv'.no_step hst).elim⟩
      exact fmapStepG_fillsOwn hR hapok helok hrec hlt scs.length 0 _ μ2 a2 S2 A f (.loc xs)
        (List.replicate scs.length none) ha2 hys2 List.length_replicate (by omega)
        (FilledTo.new _) hfr2 (.inr ⟨Nat.le_refl _, by omega⟩) (.inr ⟨by omega, hhi⟩)
        (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl))
        (fun h => h.elim hTxs (fun h => Nat.not_le.mpr hxlt h.1)) hfv .loc
        (fun l h => .inl h)
        (fun l h => h.elim (fun h => by have := hμ.2 l h; omega) (fun h => h.2))
        hs2 hok2 ht2 m2 μ' e' (by omega) h2

/-! ## `ffilterMMap` -/

set_option maxHeartbeats 16000000 in
set_option maxRecDepth 8000 in
/--
`ffilterMMapStep(f, xs, i, mys, j)`, where `mys` is the array being filled,
its cells below `i` hold answers of which `j` are values, and neither `f` nor
`xs` names `mys`, the answers in it or the loop's own arguments. Given that
every function of the registry fills what it allocates on the runs of fewer
than `NN` steps, a run of fewer than `NN` steps is never about to read what
was not written, and if it has come to a value that is the count of the
values among the answers, with an answer in every cell of `mys` and everything
in the store written.
-/
theorem ffStepG_fillsOwn (hR : ClosedFns R) {ap el : Term} [Code ap] [Code el]
    (hapok : ap.Ok R) (helok : el.Ok R) {mys N NN : Nat}
    {T0 : Nat → Prop} (hrec : ∀ m, m < NN → ∀ G, R G → FillsOwnN R m G)
    (hN : N < 2 ^ 63)
    (k i j : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty) (f xv : Term)
    (dcs : Cells) (t : Nat → Bool)
    (ha : nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
          [some f, some xv, some (.lit (.long (Int64.ofNat i))), some (.loc mys),
            some (.lit (.long (Int64.ofNat j)))]))
    (hmys : nth? μ mys = some (.array dcs)) (hdl : dcs.length = N) (hik : i + k = N)
    (hfill : FilledTo i dcs) (htag : TaggedT T μ dcs t i) (hj : j = cnt t i)
    (hfr : Framed T μ) (hTm : T mys) (hTa : T a) (hfc : f.Clean T) (hxc : xv.Clean T)
    (hfv : Value f) (hxv : Value xv)
    (hbase : ∀ l, T0 l → T l) (hbd : ∀ l, T l → l < μ.length)
    (hsnd : SoundM R (Marked T0 mys) μ)
    (hok : StoreOk S μ) (ht : HasType S [] (.app (ffStepG ap el) (.loc a)) A)
    (m : Nat) (μ' : Store) (e' : Term) (hm : m < NN)
    (h' : StepsN m μ (.app (ffStepG ap el) (.loc a)) μ' e') :
    ¬ Fault .unwritten μ' e' ∧ (Value e' → ∃ t' dcs', e' = .lit (.long (Int64.ofNat (cnt t' N))) ∧
      nth? μ' mys = some (.array dcs') ∧ dcs'.length = N ∧ Tagged μ' dcs' t' N ∧
      SoundM R T0 μ') := by
  have hi63 : i < 2 ^ 63 := by omega
  obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
  by_cases hk : k = 0
  · have hi : Int64.ofNat i = Int64.ofNat dcs.length := by
      have : i = N := by omega
      rw [hdl, this]
    have hi' : Int64.ofNat i = Int64.ofNat N := hdl ▸ hi
    have hseg : Steps μ (.app (ffStepG ap el) (.loc a)) μ (.lit (.long (Int64.ofNat j))) := by
      apply Steps.step ffStepG_call
      stps
      exact .refl
    have hid : i = N := by omega
    subst hid
    rcases StepsN.past hseg h' with ⟨μ2, e2, hst⟩ | ⟨m', _, h2⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    · obtain ⟨rfl, rfl⟩ := h2.of_value .lit
      refine ⟨fun hq => Value.lit.no_fault hq, fun _ => ⟨t, dcs, by rw [hj], hmys, hdl,
        fun k hk => ?_, hsnd.done hmys (hdl ▸ hfill).written⟩⟩
      obtain ⟨c, v, h1, _, h2⟩ := htag k hk
      exact ⟨c, v, h1, h2⟩
  obtain ⟨k', rfl⟩ : ∃ k', k = k' + 1 := ⟨k - 1, by omega⟩
  have hap : Value ap := Code.value
  have hel : Value el := Code.value
  have hcs : cellsOk R [some f, some xv, some (.lit (.long (Int64.ofNat i))), some (.loc mys),
      some (.lit (.long (Int64.ofNat j)))] := hsnd.ok_rec ha (fun _ e => by cases e)
  have hfok : f.Ok R := hcs.1
  have hxok : xv.Ok R := hcs.2.1
  have hne : ¬ Int64.ofNat i = Int64.ofNat dcs.length := by
    intro h
    have := int64_ofNat_inj hi63 (by omega) h
    omega
  have hne' : ¬ Int64.ofNat i = Int64.ofNat N := hdl ▸ hne
  have hblank : nth? dcs i = some none := hfill.2 i (Nat.le_refl _) (by omega)
  rw [← hin] at hblank
  have hlit : (Term.lit (.long (Int64.ofNat i))).Clean T := trivial
  have ham : a ≠ mys := ne_of_obj ha hmys (fun e => by cases e)
  -- up to the call of `element`
  have hseg1 : ∃ μc c, Steps μ (.app (ffStepG ap el) (.loc a)) μc
        (.let_ (.app ap (.argCons ".f0" f (.argCons ".f1" (.app el (.loc c)) .recNil)))
          (ffBody ap el a)) ∧ Framed T μc ∧ ¬ T c ∧
      (∀ l o, nth? μ l = some o → nth? μc l = some o) ∧
      SoundM R (Marked T0 mys) μc ∧ μ.length ≤ μc.length := by
    refine ⟨?st, ?cb, ?run, ?fr, ?nc, ?keep, ?snd1, ?len1⟩
    case run =>
      apply Steps.step ffStepG_call
      stps
      exact .refl
    case keep => intro l o h; sto
    case snd1 => snd
    case len1 => simp only [List.length_append, List.length_cons, List.length_nil]; omega
    all_goals
      have h1 := hfr.push (o := .record [] []) CellsClean.nil
      have h2 := h1.push (o := .record [".f1"] [some (.lit (.long (Int64.ofNat i)))])
        (CellsClean.cons_some hlit .nil)
      have h3 := Framed.append h2
        (o := .record [".f0", ".f1"] [some xv, some (.lit (.long (Int64.ofNat i)))])
        (CellsClean.cons_some hxc (.cons_some hlit .nil))
    case fr => exact h3.1
    case nc => exact h3.2.1
  obtain ⟨μc, c0, hseg1, hfrc, hnc, keep0, hsc, hlenc⟩ := hseg1
  obtain ⟨S1, hok1, ht1⟩ := hseg1.preserves hok ht
  have hsub : ∀ l, Marked T0 mys l → T l := fun l h => h.elim (hbase l) (fun e => e ▸ hTm)
  have hsT : SoundM R T μc :=
    hsc.grow hsub (fun l h => by have := hbd l h; omega)
      (fun l o _ hn hl => (hsc.1 l o hl).1 hn)
  rcases StepsN.past hseg1 h' with ⟨μ2, e2, hst⟩ | ⟨m1, hm1, h1⟩
  · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
  rcases ok_call hR (fun G hG => hrec m1 (by omega) G hG) (EvalCtx.let_ (ffBody ap el a)) hfrc
      (t0 := .app ap (.argCons ".f0" f (.argCons ".f1" (.app el (.loc c0)) .recNil)))
      ⟨Code.clean_any ap T, hfc, ⟨Code.clean_any el T, hnc⟩, trivial⟩
      (.inl ⟨hapok, hfok, (.inl ⟨helok, trivial⟩), trivial⟩) hsT hok1 ht1
      h1 with ⟨hnf, hnv⟩ | ⟨jj, μv, w, Sv, hjj, hw, hcb, hrest, _, hwok, hsv, hfrv, heq, hokv,
        htv⟩
  · exact ⟨hnf, fun hv => (hnv hv).elim⟩
  -- what came back is an answer: a variant with one of the two constructors
  have htv0 : HasType Sv [] (.let_ w (ffBody ap el a)) A := htv
  have hrest0 : StepsN (m1 - jj) μv (.let_ w (ffBody ap el a)) μ' e' := hrest
  cases htv0 with
  | let_ hwB hbody =>
  obtain ⟨A0, A1, rfl⟩ := ffBody_variant hbody
  obtain ⟨p, b, pv, rfl, hpv⟩ := answer_tag hokv hw hwB
  have hav : nth? μv a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
          [some f, some xv, some (.lit (.long (Int64.ofNat i))), some (.loc mys),
            some (.lit (.long (Int64.ofNat j)))]) := by
    rw [heq a hTa]; exact keep0 a _ ha
  have hmv : nth? μv mys = some (.array dcs) := by rw [heq mys hTm]; exact keep0 mys _ hmys
  have hpm : p ≠ mys := ne_of_obj hpv hmv (fun e => by cases e)
  have hseg2 : Steps μv (.let_ (.loc p) (ffBody ap el a)) μv
      (.let_ (.aset .checked (.loc mys) (.lit (.long (Int64.ofNat i))) (.loc p)) (ffRest ap el a)) := by
    unfold ffBody
    stps
    exact .refl
  obtain ⟨S2, hok2, ht2⟩ := hseg2.preserves hokv htv
  obtain ⟨μ1, c, v1, hext, hc1, hcle, hwr⟩ := write_blank_var hok2 ht2 hmv hi0 hblank hpv
  have hcm : c ≠ mys := ne_of_obj hc1 (hext.nth hmv) (fun e => by cases e)
  have hnew : nth? (setNth dcs (Int64.ofNat i).toInt.toNat (some (.loc c)))
      (Int64.ofNat i).toInt.toNat = some (some (.loc c)) :=
    nth?_setNth_eq dcs _ _ (by omega)
  have hfcl : f.Clean (fun l => μv.length ≤ l) :=
    (hokv.closed hav : CellsClean _ _) f List.mem_cons_self
  have hxcl : xv.Clean (fun l => μv.length ≤ l) :=
    (hokv.closed hav : CellsClean _ _) xv (List.mem_cons_of_mem _ List.mem_cons_self)
  have hsv0 : SoundM R (Marked T0 mys) μv := hsv.restore hsc hsub heq
  have hs1 : SoundM R (Marked T0 mys)
      (setCell μ1 mys (Int64.ofNat i).toInt.toNat (some (.loc c))) :=
    aset_step_sound .loc hwr hsv0 trivial
  rcases StepsN.past hseg2 hrest0 with ⟨μ3, e3, hst⟩ | ⟨m2, hm2, h2⟩
  · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
  -- the answers in `mys`, with the new one
  have htag' : ∀ (b' : Bool) (μ2 : Store),
      Ext (setCell μ1 mys (Int64.ofNat i).toInt.toNat (some (.loc c))) μ2 → c < μ2.length →
      tagName b' = tagName b →
      TaggedT (fun l => T l ∨ (μv.length ≤ l ∧ l < μ2.length)) μ2
        (setNth dcs (Int64.ofNat i).toInt.toNat (some (.loc c))) (setTag t i b') (i + 1) := by
    intro b' μ2 hext2 hclt hbb k hk
    by_cases hki : k = i
    · subst hki
      refine ⟨c, v1, by rw [hin]; exact nth?_setNth_eq dcs k _ (by omega), .inr ⟨hcle, hclt⟩,
        hext2.nth ?_⟩
      rw [nth?_setCell_ne hcm, setTag_eq, hbb]
      exact hc1
    · obtain ⟨c0, v0, h1, hT0, h2⟩ := htag k (by omega)
      have h2v : nth? μv c0 = some (.variant (tagName (t k)) v0) := by
        rw [heq c0 hT0]; exact keep0 c0 _ h2
      refine ⟨c0, v0, by rw [hin, nth?_setNth_ne _ _ _ _ hki]; exact h1, .inl hT0, hext2.nth ?_⟩
      rw [nth?_setCell_ne (ne_of_obj h2v hmv (fun e => by cases e)), setTag_ne t b' hki]
      exact hext.nth h2v
  have hbd' : ∀ (μ2 : Store), μv.length ≤ μ2.length →
      ∀ l, (T l ∨ (μv.length ≤ l ∧ l < μ2.length)) → l < μ2.length := by
    intro μ2 hl2 l h
    rcases h with h | h
    · have := hsv.2 l h
      omega
    · exact h.2
  cases b with
  | false =>
    have hp1 : nth? μ1 c = some (.variant ".f0" v1) := hc1
    have hseg3 : ∃ μ2 a2, Steps μv
          (.let_ (.aset .checked (.loc mys) (.lit (.long (Int64.ofNat i))) (.loc p)) (ffRest ap el a))
          μ2 (.app (ffStepG ap el) (.loc a2)) ∧
        nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
          [some f, some xv, some (.lit (.long (Int64.ofNat i + Int32.toInt64 1))), some (.loc mys),
            some (.lit (.long (Int64.ofNat j)))]) ∧
        nth? μ2 mys = some (.array (setNth dcs (Int64.ofNat i).toInt.toNat (some (.loc c)))) ∧
        Ext (setCell μ1 mys (Int64.ofNat i).toInt.toNat (some (.loc c))) μ2 ∧
        μv.length ≤ a2 ∧ a2 < μ2.length ∧ SoundM R (Marked T0 mys) μ2 := by
      refine ⟨?storeF, ?argsF, ?runF, ?g1F, ?g2F, ?g4F, ?g5F, ?g6F, ?g7F⟩
      case runF =>
        apply Steps.step hwr
        unfold ffRest
        stps
        call
        stps
        exact .refl
      case g1F => sto
      case g2F => sto
      case g4F => grows
      case g5F =>
        have := hext.length_le
        simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
        omega
      case g6F =>
        simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
        omega
      case g7F => snd
    obtain ⟨μ2, a2, hseg3, ha2, hmys2, hext2, hale, halt, hs2⟩ := hseg3
    obtain ⟨S3, hok3, ht3⟩ := hseg3.preserves hok2 ht2
    have hfr2 := Framed.mark_written hfrv hokv hTm hext hext2
    rw [← int64_ofNat_succ] at ha2
    rcases StepsN.past hseg3 h2 with ⟨μ3, e3, hst⟩ | ⟨m3, hm3, h3⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    exact ffStepG_fillsOwn hR hapok helok hrec hN k' (i + 1) (j) _ μ2 a2 S3 A f xv
      (setNth dcs (Int64.ofNat i).toInt.toNat (some (.loc c))) (setTag t i false) ha2 hmys2
      (by rw [length_setNth]; exact hdl) (by omega)
      (by rw [hin]; exact hfill.set (by omega) _)
      (htag' _ μ2 hext2 (nth?_lt _ _ _ (hext2.nth (by rw [nth?_setCell_ne hcm]; exact hc1))) rfl)
      (by rw [cnt_setTag, hj]; simp) hfr2 (.inl hTm)
      (.inr ⟨hale, halt⟩)
      (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl))
      (Term.Clean.or xv hxc (Term.Clean.mono (fun _ h => h.1) xv hxcl)) hfv hxv
      (fun l h => .inl (hbase l h)) (hbd' μ2 (by omega)) hs2
      hok3 ht3 m3 μ' e' (by omega) h3
  | true =>
    have hp1 : nth? μ1 c = some (.variant ".f1" v1) := hc1
    have hseg3 : ∃ μ2 a2, Steps μv
          (.let_ (.aset .checked (.loc mys) (.lit (.long (Int64.ofNat i))) (.loc p)) (ffRest ap el a))
          μ2 (.app (ffStepG ap el) (.loc a2)) ∧
        nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
          [some f, some xv, some (.lit (.long (Int64.ofNat i + Int32.toInt64 1))), some (.loc mys),
            some (.lit (.long (Int64.ofNat j + Int32.toInt64 1)))]) ∧
        nth? μ2 mys = some (.array (setNth dcs (Int64.ofNat i).toInt.toNat (some (.loc c)))) ∧
        Ext (setCell μ1 mys (Int64.ofNat i).toInt.toNat (some (.loc c))) μ2 ∧
        μv.length ≤ a2 ∧ a2 < μ2.length ∧ SoundM R (Marked T0 mys) μ2 := by
      refine ⟨?storeT, ?argsT, ?runT, ?g1T, ?g2T, ?g4T, ?g5T, ?g6T, ?g7T⟩
      case runT =>
        apply Steps.step hwr
        unfold ffRest
        stps
        call
        stps
        call
        stps
        exact .refl
      case g1T => sto
      case g2T => sto
      case g4T => grows
      case g5T =>
        have := hext.length_le
        simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
        omega
      case g6T =>
        simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
        omega
      case g7T => snd
    obtain ⟨μ2, a2, hseg3, ha2, hmys2, hext2, hale, halt, hs2⟩ := hseg3
    obtain ⟨S3, hok3, ht3⟩ := hseg3.preserves hok2 ht2
    have hfr2 := Framed.mark_written hfrv hokv hTm hext hext2
    rw [← int64_ofNat_succ, ← int64_ofNat_succ] at ha2
    rcases StepsN.past hseg3 h2 with ⟨μ3, e3, hst⟩ | ⟨m3, hm3, h3⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    exact ffStepG_fillsOwn hR hapok helok hrec hN k' (i + 1) (j + 1) _ μ2 a2 S3 A f xv
      (setNth dcs (Int64.ofNat i).toInt.toNat (some (.loc c))) (setTag t i true) ha2 hmys2
      (by rw [length_setNth]; exact hdl) (by omega)
      (by rw [hin]; exact hfill.set (by omega) _)
      (htag' _ μ2 hext2 (nth?_lt _ _ _ (hext2.nth (by rw [nth?_setCell_ne hcm]; exact hc1))) rfl)
      (by rw [cnt_setTag, hj]; simp) hfr2 (.inl hTm)
      (.inr ⟨hale, halt⟩)
      (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl))
      (Term.Clean.or xv hxc (Term.Clean.mono (fun _ h => h.1) xv hxcl)) hfv hxv
      (fun l h => .inl (hbase l h)) (hbd' μ2 (by omega)) hs2
      hok3 ht3 m3 μ' e' (by omega) h3
termination_by k

theorem ffilterMMapG_callv {ap el : Term} [Code ap] [Code el] {μ : Store} {v : Term}
    (hv : Value v) [Closed v] :
    Step μ (.app (ffilterMMapG ap el) v) μ
  (.let_ (.anew (.alen (.proj v ".f1")))
    (.let_ (.app (ffStepG ap el)
        (.argCons ".f0" (.proj v ".f0")
          (.argCons ".f1" (.proj v ".f1")
            (.argCons ".f2" (.lit (.long 0))
              (.argCons ".f3" (.var 0)
                (.argCons ".f4" (.lit (.long 0))
                  .recNil))))))
      (.app selectJustFn
        (.argCons ".f0" (.var 1)
          (.argCons ".f1" (.lit (.long 0))
            (.argCons ".f2" (.anew (.var 0))
              (.argCons ".f3" (.lit (.long 0))
                .recNil))))))) := by
  have h : Step μ (.app (ffilterMMapG ap el) v) μ _ := Step.betaFix (b := _) hv
  simp only [unfolds] at h
  exact h

set_option maxHeartbeats 8000000 in
/--
`ffilterMMap` at arrays, which is what a comprehension with a pattern that can
fail compiles to, fills what it allocates, whatever it is handed and whatever
`apply` and `element` it goes by: given that every function of the registry
does on shorter runs.
-/
theorem ffilterMMap_FillsOwnRec (hR : ClosedFns R) {ap el : Term} [Code ap] [Code el]
    (hapok : ap.Ok R) (helok : el.Ok R) : FillsOwnRec R (ffilterMMapG ap el) := by
  intro NN hrec T μ v S A hμ hfr _ hcl hv hok ht m μ' e' hm h'
  cases ht with
  | app hf ha =>
    haveI : Closed v := ha.closedTm
    have hp : ∃ A0 B0, HasType S [] (.proj v ".f0") A0 ∧
        HasType S [] (.proj v ".f1") (.arr B0) := by
      have hf' := hf
      unfold ffilterMMapG at hf'
      cases hf' with
      | fixfn hbody =>
        cases hbody with
        | let_ hnew hrest =>
          cases hnew with
          | anew hlen =>
            cases hlen with
            | alen hpj =>
              cases hrest with
              | let_ happ _ =>
                cases happ with
                | app _ harg =>
                  cases harg with
                  | argCons h0 _ =>
                    cases h0 with
                    | proj hvar0 hfld0 =>
                      cases hvar0 with
                      | var hl0 =>
                        cases hl0
                        cases hpj with
                        | proj hvar hfld =>
                          cases hvar with
                          | var hl =>
                            cases hl
                            exact ⟨_, _, .proj ha hfld0, .proj ha hfld⟩
    obtain ⟨A0, B0, hp0, hp1⟩ := hp
    obtain ⟨b, j, ls, cs0, k0, f, hr, hb, hi0, hc0, hfv, _⟩ := proj_reads hok hv hp0 hμ
    obtain ⟨b', j', ls', cs0', k1, xs, scs, hr', hb', hi1, hc1, hxs, hsw, hTxs, _⟩ :=
      proj_reads_array hok hv hp1 hμ hfr hcl
    obtain ⟨rfl, rfl⟩ := hr.same hr'
    rw [hb] at hb'
    cases hb'
    have hbT : ¬ T b := hr.clean hcl
    have hfok : f.Ok R :=
      cellsOk_nth _ _ _ (hμ.ok_rec hb (fun _ h => by cases h)) hc0
    have hfc : f.Clean T := (hfr.clean b _ hbT hb : CellsClean T cs0) f (nth?_mem _ _ _ hc0)
    have hfcl : f.Clean (fun l => μ.length ≤ l) :=
      (hok.closed hb : CellsClean _ _) f (nth?_mem _ _ _ hc0)
    have hxlt := nth?_lt _ _ _ hxs
    cases h' with
    | refl =>
      exact ⟨fun hq => hq.no_step (ffilterMMapG_callv hv), fun hv' => by cases hv'⟩
    | @step m0 _ _ _ _ _ _ hs0 rest =>
      obtain ⟨rfl, rfl⟩ := (ffilterMMapG_callv hv).det hs0
      by_cases hn : 0 ≤ (Int64.ofNat scs.length).toInt
      · have hNle := int64_ofNat_le scs.length hn
        have hN63 : (Int64.ofNat scs.length).toInt.toNat < 2 ^ 63 := by
          have := Int64.toInt_lt (Int64.ofNat scs.length); omega
        have hsegA : ∃ μ2 a2, Steps μ
              (.let_ (.anew (.alen (.proj v ".f1")))
                (.let_ (.app (ffStepG ap el)
                    (.argCons ".f0" (.proj v ".f0")
                      (.argCons ".f1" (.proj v ".f1")
                        (.argCons ".f2" (.lit (.long 0))
                          (.argCons ".f3" (.var 0)
                            (.argCons ".f4" (.lit (.long 0))
                              .recNil))))))
                  (.app selectJustFn
                    (.argCons ".f0" (.var 1)
                      (.argCons ".f1" (.lit (.long 0))
                        (.argCons ".f2" (.anew (.var 0))
                          (.argCons ".f3" (.lit (.long 0))
                            .recNil)))))))
              μ2 (.let_ (.app (ffStepG ap el) (.loc a2)) (selCall μ.length)) ∧
            nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
              [some f, some (.loc xs), some (.lit (.long (Int64.ofNat 0))), some (.loc μ.length),
                some (.lit (.long (Int64.ofNat 0)))]) ∧
            nth? μ2 μ.length = some (.array
              (List.replicate (Int64.ofNat scs.length).toInt.toNat none)) ∧
            nth? μ2 xs = some (.array scs) ∧
            (∀ l, l < μ.length → nth? μ2 l = nth? μ l) ∧ μ.length < a2 ∧ a2 < μ2.length ∧
            SoundM R (Marked T μ.length) μ2 := by
          refine ⟨?store, ?args, ?run, ?g1, ?g2, ?g3, ?g4, ?g5, ?g6, ?g7⟩
          case run =>
            stps
            exact .refl
          case g1 => sto
          case g2 => sto
          case g3 => sto
          case g4 => exact fun l hl => Ext.nth_eq (by grows) hl
          case g5 => simp only [List.length_append, List.length_cons, List.length_nil]; omega
          case g6 => simp only [List.length_append, List.length_cons, List.length_nil]; omega
          case g7 => snd
        obtain ⟨μ2, a2, hsegA, ha2, hmys2, hxs2, hsame, hlo, hhi, hs2⟩ := hsegA
        obtain ⟨S2, hok2, ht2⟩ :=
          (Steps.step (ffilterMMapG_callv hv) hsegA).preserves hok (.app hf ha)
        obtain ⟨A1, ht0⟩ := (EvalCtx.let_ (selCall μ.length)).typed ht2
        have hfr2 := Framed.mark (μ2 := μ2) hfr hok (by omega) (fun l hl _ => hsame l hl)
        rcases StepsN.past hsegA rest with ⟨μ3, e3, hst⟩ | ⟨m2, hm2, h2⟩
        · exact ⟨fun hq => hq.no_step hst, fun hv' => (hv'.no_step hst).elim⟩
        have loop := fun (mm : Nat) (μq : Store) (eq : Term) (hmm : mm < NN) =>
          ffStepG_fillsOwn hR hapok helok hrec hN63
            (Int64.ofNat scs.length).toInt.toNat 0 0 _ μ2 a2 S2 A1 f (.loc xs)
            (List.replicate (Int64.ofNat scs.length).toInt.toNat none) (fun _ => false)
            ha2 hmys2 (by rw [List.length_replicate])
            (by omega) (FilledTo.new _) (fun k hk => absurd hk (Nat.not_lt_zero k)) rfl hfr2
            (.inr ⟨Nat.le_refl _, by omega⟩) (.inr ⟨by omega, hhi⟩)
            (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl))
            (fun h => h.elim hTxs (fun h => Nat.not_le.mpr hxlt h.1)) hfv .loc
            (fun l h => .inl h)
            (fun l h => h.elim (fun h => by have := hμ.2 l h; omega) (fun h => h.2))
            hs2 hok2 ht0 mm μq eq hmm
        rcases StepsN.focus (EvalCtx.let_ (selCall μ.length)) hok2 ht2 h2 with
          ⟨t', rfl, hrun, hnv⟩ | ⟨jj, μv, w, hjj, hw, hcb, hrest⟩
        · obtain ⟨S3, hok3, ht3⟩ := hrun.steps.preserves hok2 ht0
          obtain ⟨h1, h2'⟩ := ctx_not_unwritten (EvalCtx.let_ (selCall μ.length)) hok3 ht3 hnv
            (loop m2 μ' t' (by omega) hrun).1
          exact ⟨h1, fun hv' => (h2' hv').elim⟩
        · obtain ⟨t, dcs, rfl, hmv, hdl, htag, hsT⟩ := (loop jj μv w (by omega) hcb).2 hw
          obtain ⟨Sv, hokv, htv⟩ :=
            (Steps.let_ (b := selCall μ.length) hcb.steps).preserves hok2 ht2
          have hN63' : cnt t (Int64.ofNat scs.length).toInt.toNat < 2 ^ 63 := by
            have := cnt_le t (Int64.ofNat scs.length).toInt.toNat; omega
          obtain ⟨hN0, hNn⟩ := int64_ofNat_toInt hN63'
          have hmlt := nth?_lt _ _ _ hmv
          have hsegB : ∃ μ3 a3, Steps μv
                (.let_ (.lit (.long (Int64.ofNat (cnt t (Int64.ofNat scs.length).toInt.toNat))))
                  (selCall μ.length)) μ3
                (.app selectJustFn (.loc a3)) ∧
              nth? μ3 a3 = some (.record [".f0", ".f1", ".f2", ".f3"]
                [some (.loc μ.length), some (.lit (.long (Int64.ofNat 0))), some (.loc μv.length),
                  some (.lit (.long (Int64.ofNat 0)))]) ∧
              nth? μ3 μv.length = some (.array (List.replicate
                (Int64.ofNat (cnt t (Int64.ofNat scs.length).toInt.toNat)).toInt.toNat none)) ∧
              Ext μv μ3 ∧ SoundM R (Marked T μv.length) μ3 := by
            refine ⟨?storeB, ?argsB, ?runB, ?g1B, ?g2B, ?g3B, ?g4B⟩
            case runB =>
              unfold selCall
              stps
              exact .refl
            case g1B => sto
            case g2B => sto
            case g3B => grows
            case g4B => snd
          obtain ⟨μ3, a3, hsegB, ha3, hys3, hext3, hs3⟩ := hsegB
          obtain ⟨S3, hok3, ht3⟩ := hsegB.preserves hokv htv
          rw [hNn] at hys3
          obtain ⟨μ4, cs', hrun, hr4, hwr, hs4⟩ := selectJust_fillsOwn (R := R)
            (mys := μ.length) (ys := μv.length) (t := t) hN63 (Nat.ne_of_lt hmlt)
            (Int64.ofNat scs.length).toInt.toNat 0 0 μ3 a3 S3 A dcs
            (List.replicate (cnt t (Int64.ofNat scs.length).toInt.toNat) none)
            (Marked T μv.length) ha3 (hext3.nth hmv) hdl (htag.ext hext3) hys3
            List.length_replicate rfl (FilledTo.new _) (by omega) hs3 hok3 ht3
          exact fills_of_run (hsegB.trans hrun) (.inl ⟨.loc, trivial, hs4.done hr4 hwr⟩)
            μ' e' hrest.steps
      · have hrun : ∃ ef, Steps μ
              (.let_ (.anew (.alen (.proj v ".f1")))
                (.let_ (.app (ffStepG ap el)
                    (.argCons ".f0" (.proj v ".f0")
                      (.argCons ".f1" (.proj v ".f1")
                        (.argCons ".f2" (.lit (.long 0))
                          (.argCons ".f3" (.var 0)
                            (.argCons ".f4" (.lit (.long 0))
                              .recNil))))))
                  (.app selectJustFn
                    (.argCons ".f0" (.var 1)
                      (.argCons ".f1" (.lit (.long 0))
                        (.argCons ".f2" (.anew (.var 0))
                          (.argCons ".f3" (.lit (.long 0))
                            .recNil)))))))
              μ ef ∧ Fault .error μ ef := by
          refine ⟨?_, ?run, ?flt⟩
          case run =>
            stps
            exact .refl
          case flt => exact .let_ (.newNegative (by omega))
        obtain ⟨ef, hrun, hq⟩ := hrun
        exact fills_of_run hrun (.inr ⟨.error, hq, by simp⟩) μ' e' rest.steps

end HobbesCore
