/-
`map`, `mapIdx`, `scanl` and `mapRange` fill what they allocate, in the sense of
`HobbesCore/Programs.lean`, whatever function they are handed, as long as
that function is itself `Ok R`: it allocates only through functions of the
registry.

The function runs while the loop's array is part filled. It cannot reach the
array (`Frame.lean`), and its run is a program's run from a store with an
array that is being filled, which `ok_call` is about. That needs the functions
of the registry to fill what they allocate, these among them, but only
for runs shorter than this one: hence `FillsOwnRec`.

The theorem of `HobbesCore/Programs.lean` for every function shown so far is in
`HobbesCore/Filling.lean`.
-/
import HobbesCore.Registry
import HobbesCore.FillMapRange

namespace HobbesCore

variable {R : Term → Prop} {T : Nat → Prop}

/-- The write of a value that is `Ok R` to a cell of an array, being filled or not. -/
theorem aset_step_sound {μ μ2 : Store} {k : Bounds} {a : Nat} {c : Const} {w rest e2 : Term}
    (hw : Value w) (hs : Step μ (.let_ (.aset k (.loc a) (.lit c) w) rest) μ2 e2)
    (hμ : SoundM R T μ) (hwok : w.Ok R) : SoundM R T μ2 := by
  cases hs with
  | letV hval => cases hval
  | let_ hs1 =>
    cases hs1 with
    | asetA h1 => exact (Value.loc.no_step h1).elim
    | asetI _ h1 => exact (Value.lit.no_step h1).elim
    | asetV _ _ h1 => exact (hw.no_step h1).elim
    | write _ _ _ _ hcp =>
      obtain ⟨h1, h2⟩ := hcp.ok hμ ⟨hwok, trivial⟩
      exact h1.setCell h2

set_option maxHeartbeats 2000000 in
/--
`amap(f, i, ys, xs)`, where `f` is `Ok R`, `ys` is the array being filled,
its cells below `i` are written, and `f` cannot reach `ys` or the loop's own
arguments. Given that every function of the registry fills what it allocates
on the runs of fewer than `NN` steps, a run of fewer than `NN` steps is never
about to read what was not written, and if it has come to a value everything
in the store is written, `ys` too.
-/
theorem amap_fillsOwn (hR : ClosedFns R) {f : Term} {xs ys N NN : Nat} {T0 : Nat → Prop}
    (hrec : ∀ m, m < NN → ∀ G, R G → FillsOwnN R m G)
    (hfv : Value f) (hfok : f.Ok R) (hN : N < 2 ^ 63) (hxy : xs ≠ ys) :
    ∀ (k i : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty) (scs dcs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some (.lit (.long (Int64.ofNat i))), some (.loc ys), some (.loc xs)]) →
      nth? μ xs = some (.array scs) → N ≤ scs.length →
      Int64.ofNat scs.length = Int64.ofNat N → Written scs →
      nth? μ ys = some (.array dcs) → dcs.length = N → i + k = N → FilledTo i dcs →
      Framed T μ → T ys → T a → ¬ T xs → f.Clean T →
      (∀ l, T0 l → T l) → (∀ l, T l → l < μ.length) → SoundM R (Marked T0 ys) μ →
      StoreOk S μ → HasType S [] (.app amapFn (.loc a)) A →
      ∀ (m : Nat) (μ' : Store) (e' : Term), m < NN → StepsN m μ (.app amapFn (.loc a)) μ' e' →
        ¬ Fault .unwritten μ' e' ∧ (Value e' → e'.Ok R ∧ SoundM R T0 μ')
  | 0, i, T, μ, a, S, A, scs, dcs, ha, hxs, hNle, hlen, hsw, hys, hdl, hik, hfill, hfr, hTys, hTa,
      hTxs, hfc, hbase, hbd, hsnd, hok, ht => by
    intro m μ' e' hm h'
    have hi : Int64.ofNat i = Int64.ofNat dcs.length := by
      have : i = N := by omega
      rw [hdl, this]
    have hseg : Steps μ (.app amapFn (.loc a)) μ (.loc ys) := by
      apply Steps.step amapFn_call
      stps
      exact .refl
    rcases StepsN.past hseg h' with ⟨μ2, e2, hst⟩ | ⟨m', _, h2⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    · obtain ⟨rfl, rfl⟩ := h2.of_value .loc
      have hid : i = dcs.length := by omega
      subst hid
      exact ⟨fun hq => Value.loc.no_fault hq, fun _ => ⟨trivial, hsnd.done hys hfill.written⟩⟩
  | k + 1, i, T, μ, a, S, A, scs, dcs, ha, hxs, hNle, hlen, hsw, hys, hdl, hik, hfill, hfr, hTys,
      hTa, hTxs, hfc, hbase, hbd, hsnd, hok, ht => by
    intro m μ' e' hm h'
    have hi63 : i < 2 ^ 63 := by omega
    obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
    have hne : ¬ Int64.ofNat i = Int64.ofNat dcs.length := by
      intro h
      rw [hdl] at h
      have := int64_ofNat_inj hi63 hN h
      omega
    have hne' : ¬ Int64.ofNat i = Int64.ofNat N := hdl ▸ hne
    obtain ⟨x, hcell⟩ := hsw i (by omega)
    have hblank : nth? dcs i = some none := hfill.2 i (Nat.le_refl _) (by omega)
    rw [← hin] at hcell hblank
    have hxok : x.Ok R := hsnd.cell_ok hxs hcell
    obtain ⟨hxv, _, _⟩ := hok.arrCell hxs hcell
    have hxc : x.Clean T := (hfr.clean xs _ hTxs hxs : CellsClean T scs) x (nth?_mem _ _ _ hcell)
    have hay : a ≠ ys := ne_of_obj ha hys (fun e => by cases e)
    -- up to the call of `f`
    have hseg1 : Steps μ (.app amapFn (.loc a))
        (μ ++ [Obj.record [] []] ++ [Obj.record [".f0"] [some x]])
        (amapAt ys (Int64.ofNat i) a (.app f (.loc (μ ++ [Obj.record [] []]).length))) := by
      apply Steps.step amapFn_call
      stps
      exact .refl
    obtain ⟨hfr1, hnar, _⟩ := Framed.append hfr (o := .record [] []) CellsClean.nil
    obtain ⟨hfrc, hnarg, _⟩ := Framed.append hfr1 (o := .record [".f0"] [some x])
      (CellsClean.cons_some hxc .nil)
    have hclean : (Term.app f (.loc (μ ++ [Obj.record [] []]).length)).Clean T := ⟨hfc, hnarg⟩
    obtain ⟨S1, hok1, ht1⟩ := hseg1.preserves hok ht
    have EC := (EvalCtx.let_ (amapRest a)).comp
      (EvalCtx.asetV (k := .checked) (a := .loc ys) (i := .lit (.long (Int64.ofNat i))) .loc .lit)
    -- the store where `f` is called: `ys` is being filled, and what else is marked is written
    have hsc : SoundM R (Marked T0 ys)
        (μ ++ [Obj.record [] []] ++ [Obj.record [".f0"] [some x]]) := by snd
    have hsub : ∀ l, Marked T0 ys l → T l := fun l h => h.elim (hbase l) (fun e => e ▸ hTys)
    have hsT : SoundM R T (μ ++ [Obj.record [] []] ++ [Obj.record [".f0"] [some x]]) :=
      hsc.grow hsub
        (fun l h => by
          have := hbd l h
          simp only [List.length_append, List.length_cons, List.length_nil]
          omega)
        (fun l o _ hn hl => (hsc.1 l o hl).1 hn)
    rcases StepsN.past hseg1 h' with ⟨μ2, e2, hst⟩ | ⟨m1, hm1, h1⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    rcases ok_call hR (fun G hG => hrec m1 (by omega) G hG) EC hfrc
        (t0 := .app f (.loc (μ ++ [Obj.record [] []]).length)) hclean (.inl ⟨hfok, trivial⟩) hsT hok1 ht1
        h1 with ⟨hnf, hnv⟩ | ⟨j, μv, w, Sv, hj, hw, hcb, hrest, _, hwok, hsv, hfrv, heq, hokv,
          htv⟩
    · -- the run is in the call of `f`
      exact ⟨hnf, fun hv => (hnv hv).elim⟩
    · -- the call has come back with a value
      have hysv : nth? μv ys = some (.array dcs) := by rw [heq ys hTys]; sto
      have hav : nth? μv a = some (.record [".f0", ".f1", ".f2", ".f3"]
          [some f, some (.lit (.long (Int64.ofNat i))), some (.loc ys), some (.loc xs)]) := by
        rw [heq a hTa]; sto
      obtain ⟨scs', hxsv, hle⟩ := ok_kept hR hcb hw (.inl ⟨hfok, trivial⟩) hsT hok1 (EC.typed ht1).choose_spec
        xs scs (by sto)
      obtain ⟨μ1, w', hext, hwr⟩ := write_blank hokv htv hw hysv hi0 hblank
      have hsv0 : SoundM R (Marked T0 ys) μv := hsv.restore hsc hsub heq
      have hs1 : SoundM R (Marked T0 ys)
          (setCell μ1 ys (Int64.ofNat i).toInt.toNat (some w')) :=
        aset_step_sound hw hwr hsv0 hwok
      have hseg2 : ∃ μ2 a2, Steps μv (amapAt ys (Int64.ofNat i) a w) μ2 (.app amapFn (.loc a2)) ∧
          nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3"]
            [some f, some (.lit (.long (Int64.ofNat i + 1))), some (.loc ys), some (.loc xs)]) ∧
          nth? μ2 ys = some (.array (setNth dcs (Int64.ofNat i).toInt.toNat (some w'))) ∧
          nth? μ2 xs = some (.array scs') ∧
          Ext (setCell μ1 ys (Int64.ofNat i).toInt.toNat (some w')) μ2 ∧
          μv.length ≤ a2 ∧ a2 < μ2.length ∧ SoundM R (Marked T0 ys) μ2 := by
        refine ⟨?store2, ?args2, ?run2, ?g1, ?g2, ?g3, ?g4, ?g5, ?g6, ?g7⟩
        case run2 =>
          apply Steps.step hwr
          unfold amapRest
          stps
          exact .refl
        case g1 => sto
        case g2 => sto
        case g3 => sto
        case g4 => grows
        case g5 =>
          have := hext.length_le
          simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
          omega
        case g6 =>
          simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
          omega
        case g7 => snd
      obtain ⟨μ2, a2, hseg2, ha2, hys2, hxs2, hext2, hale, halt, hs2⟩ := hseg2
      obtain ⟨S2, hok2, ht2⟩ := hseg2.preserves hokv htv
      have hfr2 := Framed.mark_written hfrv hokv hTys hext hext2
      have hfcl : f.Clean (fun l => μv.length ≤ l) :=
        (hokv.closed hav : CellsClean _ _) f List.mem_cons_self
      rw [← int64_ofNat_succ'] at ha2
      have hlen2 : μv.length ≤ μ2.length := by
        have h1 := hext.length_le
        have h2 := hext2.length_le
        rw [length_setCell] at h2
        omega
      rcases StepsN.past hseg2 hrest with ⟨μ3, e3, hst⟩ | ⟨m2, hm2, h2⟩
      · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
      refine amap_fillsOwn hR hrec hfv hfok hN hxy k (i + 1) _ μ2 a2 S2 A scs'
        (setNth dcs (Int64.ofNat i).toInt.toNat (some w')) ha2 hxs2 (by rw [hle.1]; exact hNle)
        (by rw [hle.1]; exact hlen) (hle.written hsw) hys2 (by rw [length_setNth]; exact hdl)
        (by omega) ?_ hfr2 (.inl hTys) (.inr ⟨hale, halt⟩) ?_
        (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl))
        (fun l h => .inl (hbase l h)) ?_ hs2 hok2 ht2 m2 μ' e' (by omega) h2
      · rw [hin]; exact hfill.set (by omega) w'
      · exact fun h => h.elim hTxs (fun h => Nat.not_le.mpr (nth?_lt _ _ _ hxsv) h.1)
      · intro l h
        rcases h with h | h
        · have := hsv.2 l h
          omega
        · exact h.2

theorem mapFn_callv {μ : Store} {v : Term} (hv : Value v) [Closed v] :
    Step μ (.app mapFn v) μ
  (.app amapFn
    (.argCons ".f0" (.proj v ".f0")
      (.argCons ".f1" (.lit (.long 0))
        (.argCons ".f2" (.anew (.alen (.proj v ".f1")))
          (.argCons ".f3" (.proj v ".f1")
            .recNil))))) := by
  have h : Step μ (.app mapFn v) μ _ := Step.betaFix hv
  simp only [unfolds] at h
  exact h

set_option maxHeartbeats 2000000 in
/--
`map` fills what it allocates, whatever it is handed: given that every
function of the registry does on shorter runs, which is what is known of the
runs of the function it calls.
-/
theorem map_FillsOwnRec (hR : ClosedFns R) : FillsOwnRec R mapFn := by
  intro NN hrec T μ v S A hμ hfr _ hcl hv hok ht m μ' e' hm h'
  cases ht with
  | app hf ha =>
    haveI : Closed v := ha.closedTm
    have hp : ∃ A0 B0, HasType S [] (.proj v ".f0") A0 ∧
        HasType S [] (.proj v ".f1") (.arr B0) := by
      have hf' := hf
      unfold mapFn at hf'
      cases hf' with
      | fixfn hbody =>
        cases hbody with
        | app _ harg =>
          cases harg with
          | argCons h0 hr1 =>
            cases hr1 with
            | argCons _ hr2 =>
              cases hr2 with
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
    have hfok : f.Ok R :=
      cellsOk_nth _ _ _ (hμ.ok_rec hb (fun _ h => by cases h)) hc0
    have hfc : f.Clean T := (hfr.clean b _ hbT hb : CellsClean T cs0) f (nth?_mem _ _ _ hc0)
    have hfcl : f.Clean (fun l => μ.length ≤ l) :=
      (hok.closed hb : CellsClean _ _) f (nth?_mem _ _ _ hc0)
    have hxlt := nth?_lt _ _ _ hxs
    cases h' with
    | refl =>
      exact ⟨fun hq => hq.no_step (mapFn_callv hv), fun hv' => by cases hv'⟩
    | @step m0 _ _ _ _ _ _ hs0 rest =>
      obtain ⟨rfl, rfl⟩ := (mapFn_callv hv).det hs0
      by_cases hn : 0 ≤ (Int64.ofNat scs.length).toInt
      · have hNle := int64_ofNat_le scs.length hn
        have hN63 : (Int64.ofNat scs.length).toInt.toNat < 2 ^ 63 := by
          have := Int64.toInt_lt (Int64.ofNat scs.length); omega
        have hseg : ∃ μ2 a2, Steps μ (.app amapFn
              (.argCons ".f0" (.proj v ".f0")
                (.argCons ".f1" (.lit (.long 0))
                  (.argCons ".f2" (.anew (.alen (.proj v ".f1")))
                    (.argCons ".f3" (.proj v ".f1")
                      .recNil))))) μ2 (.app amapFn (.loc a2)) ∧
            nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3"]
              [some f, some (.lit (.long (Int64.ofNat 0))), some (.loc μ.length),
                some (.loc xs)]) ∧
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
        obtain ⟨μ2, a2, hseg, ha2, hys2, hxs2, hsame, hlo, hhi, hs2⟩ := hseg
        obtain ⟨S2, hok2, ht2⟩ :=
          (Steps.step (mapFn_callv hv) hseg).preserves hok (.app hf ha)
        have hfr2 := Framed.mark (μ2 := μ2) hfr hok (by omega) (fun l hl _ => hsame l hl)
        rcases StepsN.past hseg rest with ⟨μ3, e3, hst⟩ | ⟨m2, hm2, h2⟩
        · exact ⟨fun hq => hq.no_step hst, fun hv' => (hv'.no_step hst).elim⟩
        exact amap_fillsOwn hR hrec hfv hfok hN63 (Nat.ne_of_lt hxlt)
          (Int64.ofNat scs.length).toInt.toNat 0 _ μ2 a2 S2 A scs
          (List.replicate (Int64.ofNat scs.length).toInt.toNat none)
          ha2 hxs2 hNle (int64_eq_ofNat _ hn).symm hsw hys2 (by rw [List.length_replicate])
          (by omega) (FilledTo.new _) hfr2 (.inr ⟨Nat.le_refl _, by omega⟩)
          (.inr ⟨by omega, hhi⟩) (fun h => h.elim hTxs (fun h => Nat.not_le.mpr hxlt h.1))
          (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl))
          (fun l h => .inl h)
          (fun l h => h.elim (fun h => by have := hμ.2 l h; omega) (fun h => h.2))
          hs2 hok2 ht2 m2 μ' e' (by omega) h2
      · have hrun : ∃ ef, Steps μ (.app amapFn
              (.argCons ".f0" (.proj v ".f0")
                (.argCons ".f1" (.lit (.long 0))
                  (.argCons ".f2" (.anew (.alen (.proj v ".f1")))
                    (.argCons ".f3" (.proj v ".f1")
                      .recNil))))) μ ef ∧ Fault .error μ ef := by
          refine ⟨?_, ?run, ?flt⟩
          case run =>
            stps
            exact .refl
          case flt =>
            exact .appR .fixfn (.argConsR hfv (.argConsR .lit
              (.argConsL (.newNegative (by omega)))))
        obtain ⟨ef, hrun, hq⟩ := hrun
        exact fills_of_run hrun (.inr ⟨.error, hq, by simp⟩) μ' e' rest.steps

/-!
## `mapC`

`map` for a closure. The loop calls `apply`, which unpacks the closure and
calls its function: code with no `newArray` of its own, that is given the
closure and `xs[i]` and so cannot reach the new array.
-/

set_option maxHeartbeats 4000000 in
/--
`mapiC(f, i, ys, xs)`, where `f` is `Ok R`, `ys` is the array being filled,
its cells below `i` are written, and `f` cannot reach `ys` or the loop's own
arguments. Given that every function of the registry fills what it allocates
on the runs of fewer than `NN` steps, a run of fewer than `NN` steps is never
about to read what was not written, and if it has come to a value everything
in the store is written, `ys` too.
-/
theorem mapiC_fillsOwn (hR : ClosedFns R) {f : Term} {xs ys N NN : Nat} {T0 : Nat → Prop}
    (hrec : ∀ m, m < NN → ∀ G, R G → FillsOwnN R m G)
    (hfv : Value f) (hfok : f.Ok R) (hN : N < 2 ^ 63) (hxy : xs ≠ ys) :
    ∀ (k i : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty) (scs dcs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some (.lit (.long (Int64.ofNat i))), some (.loc ys), some (.loc xs)]) →
      nth? μ xs = some (.array scs) → N ≤ scs.length →
      Int64.ofNat scs.length = Int64.ofNat N → Written scs →
      nth? μ ys = some (.array dcs) → dcs.length = N → i + k = N → FilledTo i dcs →
      Framed T μ → T ys → T a → ¬ T xs → f.Clean T →
      (∀ l, T0 l → T l) → (∀ l, T l → l < μ.length) → SoundM R (Marked T0 ys) μ →
      StoreOk S μ → HasType S [] (.app mapiCFn (.loc a)) A →
      ∀ (m : Nat) (μ' : Store) (e' : Term), m < NN → StepsN m μ (.app mapiCFn (.loc a)) μ' e' →
        ¬ Fault .unwritten μ' e' ∧ (Value e' → e'.Ok R ∧ SoundM R T0 μ')
  | 0, i, T, μ, a, S, A, scs, dcs, ha, hxs, hNle, hlen, hsw, hys, hdl, hik, hfill, hfr, hTys, hTa,
      hTxs, hfc, hbase, hbd, hsnd, hok, ht => by
    intro m μ' e' hm h'
    have hi : Int64.ofNat i = Int64.ofNat dcs.length := by
      have : i = N := by omega
      rw [hdl, this]
    have hseg : Steps μ (.app mapiCFn (.loc a)) μ (.loc ys) := by
      apply Steps.step mapiCFn_call
      stps
      exact .refl
    rcases StepsN.past hseg h' with ⟨μ2, e2, hst⟩ | ⟨m', _, h2⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    · obtain ⟨rfl, rfl⟩ := h2.of_value .loc
      have hid : i = dcs.length := by omega
      subst hid
      exact ⟨fun hq => Value.loc.no_fault hq, fun _ => ⟨trivial, hsnd.done hys hfill.written⟩⟩
  | k + 1, i, T, μ, a, S, A, scs, dcs, ha, hxs, hNle, hlen, hsw, hys, hdl, hik, hfill, hfr, hTys,
      hTa, hTxs, hfc, hbase, hbd, hsnd, hok, ht => by
    intro m μ' e' hm h'
    have hi63 : i < 2 ^ 63 := by omega
    obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
    have hne : ¬ Int64.ofNat i = Int64.ofNat dcs.length := by
      intro h
      rw [hdl] at h
      have := int64_ofNat_inj hi63 hN h
      omega
    have hne' : ¬ Int64.ofNat i = Int64.ofNat N := hdl ▸ hne
    obtain ⟨x, hcell⟩ := hsw i (by omega)
    have hblank : nth? dcs i = some none := hfill.2 i (Nat.le_refl _) (by omega)
    rw [← hin] at hcell hblank
    have hxok : x.Ok R := hsnd.cell_ok hxs hcell
    obtain ⟨hxv, _, _⟩ := hok.arrCell hxs hcell
    have hxc : x.Clean T := (hfr.clean xs _ hTxs hxs : CellsClean T scs) x (nth?_mem _ _ _ hcell)
    have hay : a ≠ ys := ne_of_obj ha hys (fun e => by cases e)
    -- up to the call of `f`
    have hseg1 : Steps μ (.app mapiCFn (.loc a))
        (μ ++ [Obj.record [] []] ++ [Obj.record [".f1"] [some x]] ++
          [Obj.record [".f0", ".f1"] [some f, some x]])
        (mapiCFnAt ys (Int64.ofNat i) a (.app applyCFn
          (.loc (μ ++ [Obj.record [] []] ++ [Obj.record [".f1"] [some x]]).length))) := by
      apply Steps.step mapiCFn_call
      stps
      exact .refl
    obtain ⟨hfr1, hnar, _⟩ := Framed.append hfr (o := .record [] []) CellsClean.nil
    obtain ⟨hfr2', _, _⟩ := Framed.append hfr1 (o := .record [".f1"] [some x])
      (CellsClean.cons_some hxc .nil)
    obtain ⟨hfrc, hnarg, _⟩ := Framed.append hfr2' (o := .record [".f0", ".f1"] [some f, some x])
      (CellsClean.cons_some hfc (CellsClean.cons_some hxc .nil))
    have hclean : (Term.app applyCFn
        (.loc (μ ++ [Obj.record [] []] ++ [Obj.record [".f1"] [some x]]).length)).Clean T :=
      ⟨Code.clean_any applyCFn T, hnarg⟩
    obtain ⟨S1, hok1, ht1⟩ := hseg1.preserves hok ht
    have EC := (EvalCtx.let_ (mapiCFnRest a)).comp
      (EvalCtx.asetV (k := .checked) (a := .loc ys) (i := .lit (.long (Int64.ofNat i))) .loc .lit)
    -- the store where `f` is called: `ys` is being filled, and what else is marked is written
    have hsc : SoundM R (Marked T0 ys)
        (μ ++ [Obj.record [] []] ++ [Obj.record [".f1"] [some x]] ++
          [Obj.record [".f0", ".f1"] [some f, some x]]) := by snd
    have hsub : ∀ l, Marked T0 ys l → T l := fun l h => h.elim (hbase l) (fun e => e ▸ hTys)
    have hsT : SoundM R T
        (μ ++ [Obj.record [] []] ++ [Obj.record [".f1"] [some x]] ++
          [Obj.record [".f0", ".f1"] [some f, some x]]) :=
      hsc.grow hsub
        (fun l h => by
          have := hbd l h
          simp only [List.length_append, List.length_cons, List.length_nil]
          omega)
        (fun l o _ hn hl => (hsc.1 l o hl).1 hn)
    rcases StepsN.past hseg1 h' with ⟨μ2, e2, hst⟩ | ⟨m1, hm1, h1⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    rcases ok_call hR (fun G hG => hrec m1 (by omega) G hG) EC hfrc
        (t0 := .app applyCFn
          (.loc (μ ++ [Obj.record [] []] ++ [Obj.record [".f1"] [some x]]).length)) hclean
        (.inl ⟨.inr (by simp [Term.Ok]), trivial⟩) hsT hok1 ht1
        h1 with ⟨hnf, hnv⟩ | ⟨j, μv, w, Sv, hj, hw, hcb, hrest, _, hwok, hsv, hfrv, heq, hokv,
          htv⟩
    · -- the run is in the call of `f`
      exact ⟨hnf, fun hv => (hnv hv).elim⟩
    · -- the call has come back with a value
      have hysv : nth? μv ys = some (.array dcs) := by rw [heq ys hTys]; sto
      have hav : nth? μv a = some (.record [".f0", ".f1", ".f2", ".f3"]
          [some f, some (.lit (.long (Int64.ofNat i))), some (.loc ys), some (.loc xs)]) := by
        rw [heq a hTa]; sto
      obtain ⟨scs', hxsv, hle⟩ := ok_kept hR hcb hw (.inl ⟨.inr (by simp [Term.Ok]), trivial⟩) hsT hok1
        (EC.typed ht1).choose_spec
        xs scs (by sto)
      obtain ⟨μ1, w', hext, hwr⟩ := write_blank hokv htv hw hysv hi0 hblank
      have hsv0 : SoundM R (Marked T0 ys) μv := hsv.restore hsc hsub heq
      have hs1 : SoundM R (Marked T0 ys)
          (setCell μ1 ys (Int64.ofNat i).toInt.toNat (some w')) :=
        aset_step_sound hw hwr hsv0 hwok
      have hseg2 : ∃ μ2 a2, Steps μv (mapiCFnAt ys (Int64.ofNat i) a w) μ2 (.app mapiCFn (.loc a2)) ∧
          nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3"]
            [some f, some (.lit (.long (Int64.ofNat i + 1))), some (.loc ys), some (.loc xs)]) ∧
          nth? μ2 ys = some (.array (setNth dcs (Int64.ofNat i).toInt.toNat (some w'))) ∧
          nth? μ2 xs = some (.array scs') ∧
          Ext (setCell μ1 ys (Int64.ofNat i).toInt.toNat (some w')) μ2 ∧
          μv.length ≤ a2 ∧ a2 < μ2.length ∧ SoundM R (Marked T0 ys) μ2 := by
        refine ⟨?store2, ?args2, ?run2, ?g1, ?g2, ?g3, ?g4, ?g5, ?g6, ?g7⟩
        case run2 =>
          apply Steps.step hwr
          unfold mapiCFnRest
          stps
          exact .refl
        case g1 => sto
        case g2 => sto
        case g3 => sto
        case g4 => grows
        case g5 =>
          have := hext.length_le
          simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
          omega
        case g6 =>
          simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
          omega
        case g7 => snd
      obtain ⟨μ2, a2, hseg2, ha2, hys2, hxs2, hext2, hale, halt, hs2⟩ := hseg2
      obtain ⟨S2, hok2, ht2⟩ := hseg2.preserves hokv htv
      have hfr2 := Framed.mark_written hfrv hokv hTys hext hext2
      have hfcl : f.Clean (fun l => μv.length ≤ l) :=
        (hokv.closed hav : CellsClean _ _) f List.mem_cons_self
      rw [← int64_ofNat_succ'] at ha2
      have hlen2 : μv.length ≤ μ2.length := by
        have h1 := hext.length_le
        have h2 := hext2.length_le
        rw [length_setCell] at h2
        omega
      rcases StepsN.past hseg2 hrest with ⟨μ3, e3, hst⟩ | ⟨m2, hm2, h2⟩
      · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
      refine mapiC_fillsOwn hR hrec hfv hfok hN hxy k (i + 1) _ μ2 a2 S2 A scs'
        (setNth dcs (Int64.ofNat i).toInt.toNat (some w')) ha2 hxs2 (by rw [hle.1]; exact hNle)
        (by rw [hle.1]; exact hlen) (hle.written hsw) hys2 (by rw [length_setNth]; exact hdl)
        (by omega) ?_ hfr2 (.inl hTys) (.inr ⟨hale, halt⟩) ?_
        (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl))
        (fun l h => .inl (hbase l h)) ?_ hs2 hok2 ht2 m2 μ' e' (by omega) h2
      · rw [hin]; exact hfill.set (by omega) w'
      · exact fun h => h.elim hTxs (fun h => Nat.not_le.mpr (nth?_lt _ _ _ hxsv) h.1)
      · intro l h
        rcases h with h | h
        · have := hsv.2 l h
          omega
        · exact h.2

theorem mapCFn_callv {μ : Store} {v : Term} (hv : Value v) [Closed v] :
    Step μ (.app mapCFn v) μ
  (.app mapiCFn
    (.argCons ".f0" (.proj v ".f0")
      (.argCons ".f1" (.lit (.long 0))
        (.argCons ".f2" (.anew (.alen (.proj v ".f1")))
          (.argCons ".f3" (.proj v ".f1")
            .recNil))))) := by
  have h : Step μ (.app mapCFn v) μ _ := Step.betaFix hv
  simp only [unfolds] at h
  exact h

set_option maxHeartbeats 4000000 in
/--
`map` fills what it allocates, whatever it is handed: given that every
function of the registry does on shorter runs, which is what is known of the
runs of the function it calls.
-/
theorem mapC_FillsOwnRec (hR : ClosedFns R) : FillsOwnRec R mapCFn := by
  intro NN hrec T μ v S A hμ hfr _ hcl hv hok ht m μ' e' hm h'
  cases ht with
  | app hf ha =>
    haveI : Closed v := ha.closedTm
    have hp : ∃ A0 B0, HasType S [] (.proj v ".f0") A0 ∧
        HasType S [] (.proj v ".f1") (.arr B0) := by
      have hf' := hf
      unfold mapCFn at hf'
      cases hf' with
      | fixfn hbody =>
        cases hbody with
        | app _ harg =>
          cases harg with
          | argCons h0 hr1 =>
            cases hr1 with
            | argCons _ hr2 =>
              cases hr2 with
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
    have hfok : f.Ok R :=
      cellsOk_nth _ _ _ (hμ.ok_rec hb (fun _ h => by cases h)) hc0
    have hfc : f.Clean T := (hfr.clean b _ hbT hb : CellsClean T cs0) f (nth?_mem _ _ _ hc0)
    have hfcl : f.Clean (fun l => μ.length ≤ l) :=
      (hok.closed hb : CellsClean _ _) f (nth?_mem _ _ _ hc0)
    have hxlt := nth?_lt _ _ _ hxs
    cases h' with
    | refl =>
      exact ⟨fun hq => hq.no_step (mapCFn_callv hv), fun hv' => by cases hv'⟩
    | @step m0 _ _ _ _ _ _ hs0 rest =>
      obtain ⟨rfl, rfl⟩ := (mapCFn_callv hv).det hs0
      by_cases hn : 0 ≤ (Int64.ofNat scs.length).toInt
      · have hNle := int64_ofNat_le scs.length hn
        have hN63 : (Int64.ofNat scs.length).toInt.toNat < 2 ^ 63 := by
          have := Int64.toInt_lt (Int64.ofNat scs.length); omega
        have hseg : ∃ μ2 a2, Steps μ (.app mapiCFn
              (.argCons ".f0" (.proj v ".f0")
                (.argCons ".f1" (.lit (.long 0))
                  (.argCons ".f2" (.anew (.alen (.proj v ".f1")))
                    (.argCons ".f3" (.proj v ".f1")
                      .recNil))))) μ2 (.app mapiCFn (.loc a2)) ∧
            nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3"]
              [some f, some (.lit (.long (Int64.ofNat 0))), some (.loc μ.length),
                some (.loc xs)]) ∧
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
        obtain ⟨μ2, a2, hseg, ha2, hys2, hxs2, hsame, hlo, hhi, hs2⟩ := hseg
        obtain ⟨S2, hok2, ht2⟩ :=
          (Steps.step (mapCFn_callv hv) hseg).preserves hok (.app hf ha)
        have hfr2 := Framed.mark (μ2 := μ2) hfr hok (by omega) (fun l hl _ => hsame l hl)
        rcases StepsN.past hseg rest with ⟨μ3, e3, hst⟩ | ⟨m2, hm2, h2⟩
        · exact ⟨fun hq => hq.no_step hst, fun hv' => (hv'.no_step hst).elim⟩
        exact mapiC_fillsOwn hR hrec hfv hfok hN63 (Nat.ne_of_lt hxlt)
          (Int64.ofNat scs.length).toInt.toNat 0 _ μ2 a2 S2 A scs
          (List.replicate (Int64.ofNat scs.length).toInt.toNat none)
          ha2 hxs2 hNle (int64_eq_ofNat _ hn).symm hsw hys2 (by rw [List.length_replicate])
          (by omega) (FilledTo.new _) hfr2 (.inr ⟨Nat.le_refl _, by omega⟩)
          (.inr ⟨by omega, hhi⟩) (fun h => h.elim hTxs (fun h => Nat.not_le.mpr hxlt h.1))
          (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl))
          (fun l h => .inl h)
          (fun l h => h.elim (fun h => by have := hμ.2 l h; omega) (fun h => h.2))
          hs2 hok2 ht2 m2 μ' e' (by omega) h2
      · have hrun : ∃ ef, Steps μ (.app mapiCFn
              (.argCons ".f0" (.proj v ".f0")
                (.argCons ".f1" (.lit (.long 0))
                  (.argCons ".f2" (.anew (.alen (.proj v ".f1")))
                    (.argCons ".f3" (.proj v ".f1")
                      .recNil))))) μ ef ∧ Fault .error μ ef := by
          refine ⟨?_, ?run, ?flt⟩
          case run =>
            stps
            exact .refl
          case flt =>
            exact .appR .fixfn (.argConsR hfv (.argConsR .lit
              (.argConsL (.newNegative (by omega)))))
        obtain ⟨ef, hrun, hq⟩ := hrun
        exact fills_of_run hrun (.inr ⟨.error, hq, by simp⟩) μ' e' rest.steps

/-!
## `mapIdx`
-/

set_option maxHeartbeats 4000000 in
/-- `mapIdxStep(f, xs, i, ys)`, as `amap_fillsOwn`: `f` is given `xs` and the index. -/
theorem mapIdxStep_fillsOwn (hR : ClosedFns R) {f : Term} {xs ys N NN : Nat} {T0 : Nat → Prop}
    (hrec : ∀ m, m < NN → ∀ G, R G → FillsOwnN R m G)
    (hfv : Value f) (hfok : f.Ok R) (hN : N < 2 ^ 63) (hxy : xs ≠ ys) :
    ∀ (k i : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty) (scs dcs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some (.loc xs), some (.lit (.long (Int64.ofNat i))), some (.loc ys)]) →
      nth? μ xs = some (.array scs) → Int64.ofNat scs.length = Int64.ofNat N →
      nth? μ ys = some (.array dcs) → dcs.length = N → i + k = N → FilledTo i dcs →
      Framed T μ → T ys → T a → ¬ T xs → f.Clean T →
      (∀ l, T0 l → T l) → (∀ l, T l → l < μ.length) → SoundM R (Marked T0 ys) μ →
      StoreOk S μ → HasType S [] (.app mapIdxStepFn (.loc a)) A →
      ∀ (m : Nat) (μ' : Store) (e' : Term), m < NN →
        StepsN m μ (.app mapIdxStepFn (.loc a)) μ' e' →
        ¬ Fault .unwritten μ' e' ∧ (Value e' → e'.Ok R ∧ SoundM R T0 μ')
  | 0, i, T, μ, a, S, A, scs, dcs, ha, hxs, hlen, hys, hdl, hik, hfill, hfr, hTys, hTa,
      hTxs, hfc, hbase, hbd, hsnd, hok, ht => by
    intro m μ' e' hm h'
    have hi : Int64.ofNat i = Int64.ofNat dcs.length := by
      have : i = N := by omega
      rw [hdl, this]
    have hseg : Steps μ (.app mapIdxStepFn (.loc a)) μ (.loc ys) := by
      apply Steps.step mapIdxStepFn_call
      stps
      exact .refl
    rcases StepsN.past hseg h' with ⟨μ2, e2, hst⟩ | ⟨m', _, h2⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    · obtain ⟨rfl, rfl⟩ := h2.of_value .loc
      have hid : i = dcs.length := by omega
      subst hid
      exact ⟨fun hq => Value.loc.no_fault hq, fun _ => ⟨trivial, hsnd.done hys hfill.written⟩⟩
  | k + 1, i, T, μ, a, S, A, scs, dcs, ha, hxs, hlen, hys, hdl, hik, hfill, hfr, hTys, hTa,
      hTxs, hfc, hbase, hbd, hsnd, hok, ht => by
    intro m μ' e' hm h'
    have hi63 : i < 2 ^ 63 := by omega
    obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
    have hne : ¬ Int64.ofNat i = Int64.ofNat dcs.length := by
      intro h
      rw [hdl] at h
      have := int64_ofNat_inj hi63 hN h
      omega
    have hne' : ¬ Int64.ofNat i = Int64.ofNat N := hdl ▸ hne
    have hblank : nth? dcs i = some none := hfill.2 i (Nat.le_refl _) (by omega)
    rw [← hin] at hblank
    have hlit : (Term.lit (.long (Int64.ofNat i))).Clean T := trivial
    have hxsc : (Term.loc xs).Clean T := hTxs
    have hay : a ≠ ys := ne_of_obj ha hys (fun e => by cases e)
    -- up to the call
    have hseg1 : ∃ μc c, Steps μ (.app mapIdxStepFn (.loc a)) μc
          (mapIdxStepFnAt ys (Int64.ofNat i) a (.app f (.loc c))) ∧ Framed T μc ∧ ¬ T c ∧
        nth? μc ys = some (.array dcs) ∧ nth? μc xs = some (.array scs) ∧
        nth? μc a = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some (.loc xs), some (.lit (.long (Int64.ofNat i))), some (.loc ys)]) ∧
        Ext μ μc ∧ SoundM R (Marked T0 ys) μc := by
      refine ⟨?st, ?cb, ?run, ?fr, ?nc, ?g1, ?g2, ?g3, ?g4, ?g5⟩
      case run =>
        apply Steps.step mapIdxStepFn_call
        stps
        exact .refl
      case g1 => sto
      case g2 => sto
      case g3 => sto
      case g4 => grows
      case g5 => snd
      all_goals
        have h0 := hfr
        have h1 := h0.push (o := .record [] []) (CellsClean.nil)
        have h2 := h1.push (o := .record [".f1"] [some (.lit (.long (Int64.ofNat i)))])
          (CellsClean.cons_some hlit .nil)
        have hlast := Framed.append h2 (o := .record [".f0", ".f1"]
          [some (.loc xs), some (.lit (.long (Int64.ofNat i)))])
          (CellsClean.cons_some hxsc (.cons_some hlit .nil))
      case fr => exact hlast.1
      case nc => exact hlast.2.1
    obtain ⟨μc, c, hseg1, hfrc, hnc, hysc, hxsc', hac, hextc, hsc⟩ := hseg1
    obtain ⟨S1, hok1, ht1⟩ := hseg1.preserves hok ht
    have EC := (EvalCtx.let_ (mapIdxStepFnRest a)).comp
      (EvalCtx.asetV (k := .checked) (a := .loc ys) (i := .lit (.long (Int64.ofNat i))) .loc .lit)
    have hsub : ∀ l, Marked T0 ys l → T l := fun l h => h.elim (hbase l) (fun e => e ▸ hTys)
    have hsT : SoundM R T μc :=
      hsc.grow hsub (fun l h => Nat.lt_of_lt_of_le (hbd l h) hextc.length_le)
        (fun l o _ hn hl => (hsc.1 l o hl).1 hn)
    rcases StepsN.past hseg1 h' with ⟨μ2, e2, hst⟩ | ⟨m1, hm1, h1⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    rcases ok_call hR (fun G hG => hrec m1 (by omega) G hG) EC hfrc (t0 := .app f (.loc c))
        ⟨hfc, hnc⟩ (.inl ⟨hfok, trivial⟩) hsT hok1 ht1 h1 with ⟨hnf, hnv⟩ | ⟨j, μv, w, Sv, hj, hw, hcb,
          hrest, _, hwok, hsv, hfrv, heq, hokv, htv⟩
    · exact ⟨hnf, fun hv => (hnv hv).elim⟩
    have hysv : nth? μv ys = some (.array dcs) := by rw [heq ys hTys]; exact hysc
    have hav : nth? μv a = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some (.loc xs), some (.lit (.long (Int64.ofNat i))), some (.loc ys)]) := by
      rw [heq a hTa]; exact hac
    obtain ⟨scs', hxsv, hle⟩ := ok_kept hR hcb hw (.inl ⟨hfok, trivial⟩) hsT hok1 (EC.typed ht1).choose_spec
      xs scs hxsc'
    obtain ⟨μ1, w', hext, hwr⟩ := write_blank hokv htv hw hysv hi0 hblank
    have hsv0 : SoundM R (Marked T0 ys) μv := hsv.restore hsc hsub heq
    have hs1 : SoundM R (Marked T0 ys) (setCell μ1 ys (Int64.ofNat i).toInt.toNat (some w')) :=
      aset_step_sound hw hwr hsv0 hwok
    have hseg3 : ∃ μ2 a2, Steps μv (mapIdxStepFnAt ys (Int64.ofNat i) a w) μ2
          (.app mapIdxStepFn (.loc a2)) ∧
        nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some (.loc xs), some (.lit (.long (Int64.ofNat i + Int32.toInt64 1))),
          some (.loc ys)]) ∧
        nth? μ2 ys = some (.array (setNth dcs (Int64.ofNat i).toInt.toNat (some w'))) ∧
        nth? μ2 xs = some (.array scs') ∧
        Ext (setCell μ1 ys (Int64.ofNat i).toInt.toNat (some w')) μ2 ∧
        μv.length ≤ a2 ∧ a2 < μ2.length ∧ SoundM R (Marked T0 ys) μ2 := by
      refine ⟨?store2, ?args2, ?run2, ?g1C, ?g2C, ?g3C, ?g4C, ?g5C, ?g6C, ?g7C⟩
      case run2 =>
        apply Steps.step hwr
        unfold mapIdxStepFnRest
        stps
        call
        stps
        exact .refl
      case g1C => sto
      case g2C => sto
      case g3C => sto
      case g4C => grows
      case g5C =>
        have := hext.length_le
        simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
        omega
      case g6C =>
        simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
        omega
      case g7C => snd
    obtain ⟨μ2, a2, hseg3, ha2, hys2, hxs2, hext2, hale, halt, hs2⟩ := hseg3
    obtain ⟨S3, hok3, ht3⟩ := hseg3.preserves hokv htv
    have hfr2 := Framed.mark_written hfrv hokv hTys hext hext2
    have hfcl : f.Clean (fun l => μv.length ≤ l) :=
      (hokv.closed hav : CellsClean _ _) f List.mem_cons_self
    rw [← int64_ofNat_succ] at ha2
    have hlen2 : μv.length ≤ μ2.length := by
      have h1 := hext.length_le
      have h2 := hext2.length_le
      rw [length_setCell] at h2
      omega
    rcases StepsN.past hseg3 hrest with ⟨μ3, e3, hst⟩ | ⟨m2, hm2, h2⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    refine mapIdxStep_fillsOwn hR hrec hfv hfok hN hxy k (i + 1) _ μ2 a2 S3 A scs'
      (setNth dcs (Int64.ofNat i).toInt.toNat (some w')) ha2 hxs2 (by rw [hle.1]; exact hlen)
      hys2 (by rw [length_setNth]; exact hdl) (by omega) ?_ hfr2 (.inl hTys)
      (.inr ⟨hale, halt⟩) ?_ (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl))
      (fun l h => .inl (hbase l h)) ?_ hs2 hok3 ht3 m2 μ' e' (by omega) h2
    · rw [hin]; exact hfill.set (by omega) w'
    · exact fun h => h.elim hTxs (fun h => Nat.not_le.mpr (nth?_lt _ _ _ hxsv) h.1)
    · intro l h
      rcases h with h | h
      · have := hsv.2 l h
        omega
      · exact h.2

theorem mapIdxFn_callv {μ : Store} {v : Term} (hv : Value v) [Closed v] :
    Step μ (.app mapIdxFn v) μ
  (.app mapIdxStepFn
    (.argCons ".f0" (.proj v ".f0")
      (.argCons ".f1" (.proj v ".f1")
        (.argCons ".f2" (.lit (.long 0))
          (.argCons ".f3" (.anew (.alen (.proj v ".f1")))
            .recNil))))) := by
  have h : Step μ (.app mapIdxFn v) μ _ := Step.betaFix hv
  simp only [unfolds] at h
  exact h

set_option maxHeartbeats 2000000 in
/-- `mapIdx` fills what it allocates, whatever it is handed, as `map_FillsOwnRec`. -/
theorem mapIdx_FillsOwnRec (hR : ClosedFns R) : FillsOwnRec R mapIdxFn := by
  intro NN hrec T μ v S A hμ hfr _ hcl hv hok ht m μ' e' hm h'
  cases ht with
  | app hf ha =>
    haveI : Closed v := ha.closedTm
    have hp : ∃ A0 B0, HasType S [] (.proj v ".f0") A0 ∧
        HasType S [] (.proj v ".f1") (.arr B0) := by
      have hf' := hf
      unfold mapIdxFn at hf'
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
    have hfok : f.Ok R :=
      cellsOk_nth _ _ _ (hμ.ok_rec hb (fun _ h => by cases h)) hc0
    have hfc : f.Clean T := (hfr.clean b _ hbT hb : CellsClean T cs0) f (nth?_mem _ _ _ hc0)
    have hfcl : f.Clean (fun l => μ.length ≤ l) :=
      (hok.closed hb : CellsClean _ _) f (nth?_mem _ _ _ hc0)
    have hxlt := nth?_lt _ _ _ hxs
    cases h' with
    | refl =>
      exact ⟨fun hq => hq.no_step (mapIdxFn_callv hv), fun hv' => by cases hv'⟩
    | @step m0 _ _ _ _ _ _ hs0 rest =>
      obtain ⟨rfl, rfl⟩ := (mapIdxFn_callv hv).det hs0
      by_cases hn : 0 ≤ (Int64.ofNat scs.length).toInt
      · have hN63 : (Int64.ofNat scs.length).toInt.toNat < 2 ^ 63 := by
          have := Int64.toInt_lt (Int64.ofNat scs.length); omega
        have hseg : ∃ μ2 a2, Steps μ (.app mapIdxStepFn
              (.argCons ".f0" (.proj v ".f0")
                (.argCons ".f1" (.proj v ".f1")
                  (.argCons ".f2" (.lit (.long 0))
                    (.argCons ".f3" (.anew (.alen (.proj v ".f1")))
                      .recNil))))) μ2 (.app mapIdxStepFn (.loc a2)) ∧
            nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3"]
              [some f, some (.loc xs), some (.lit (.long (Int64.ofNat 0))),
                some (.loc μ.length)]) ∧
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
        obtain ⟨μ2, a2, hseg, ha2, hys2, hxs2, hsame, hlo, hhi, hs2⟩ := hseg
        obtain ⟨S2, hok2, ht2⟩ :=
          (Steps.step (mapIdxFn_callv hv) hseg).preserves hok (.app hf ha)
        have hfr2 := Framed.mark (μ2 := μ2) hfr hok (by omega) (fun l hl _ => hsame l hl)
        rcases StepsN.past hseg rest with ⟨μ3, e3, hst⟩ | ⟨m2, hm2, h2⟩
        · exact ⟨fun hq => hq.no_step hst, fun hv' => (hv'.no_step hst).elim⟩
        exact mapIdxStep_fillsOwn hR hrec hfv hfok hN63 (Nat.ne_of_lt hxlt)
          (Int64.ofNat scs.length).toInt.toNat 0 _ μ2 a2 S2 A scs
          (List.replicate (Int64.ofNat scs.length).toInt.toNat none)
          ha2 hxs2 (int64_eq_ofNat _ hn).symm hys2 (by rw [List.length_replicate])
          (by omega) (FilledTo.new _) hfr2 (.inr ⟨Nat.le_refl _, by omega⟩)
          (.inr ⟨by omega, hhi⟩) (fun h => h.elim hTxs (fun h => Nat.not_le.mpr hxlt h.1))
          (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl))
          (fun l h => .inl h)
          (fun l h => h.elim (fun h => by have := hμ.2 l h; omega) (fun h => h.2))
          hs2 hok2 ht2 m2 μ' e' (by omega) h2
      · have hrun : ∃ ef, Steps μ (.app mapIdxStepFn
              (.argCons ".f0" (.proj v ".f0")
                (.argCons ".f1" (.proj v ".f1")
                  (.argCons ".f2" (.lit (.long 0))
                    (.argCons ".f3" (.anew (.alen (.proj v ".f1")))
                      .recNil))))) μ ef ∧ Fault .error μ ef := by
          refine ⟨?_, ?run, ?flt⟩
          case run =>
            stps
            exact .refl
          case flt =>
            exact .appR .fixfn (.argConsR hfv (.argConsR .loc (.argConsR .lit
              (.argConsL (.newNegative (by omega))))))
        obtain ⟨ef, hrun, hq⟩ := hrun
        exact fills_of_run hrun (.inr ⟨.error, hq, by simp⟩) μ' e' rest.steps

/-!
## `scanl`
-/

/-- One more than a number that is not negative, where that is not negative either. -/
theorem int64_succ_toInt (x : Int64) (h0 : 0 ≤ x.toInt) (h : 0 ≤ (x + 1).toInt) :
    x.toInt.toNat + 1 < 2 ^ 63 ∧ (x + 1).toInt.toNat = x.toInt.toNat + 1 := by
  have h1 : (1 : Int64).toInt = 1 := by decide
  have hlt := Int64.toInt_lt x
  rw [Int64.toInt_add, h1] at h ⊢
  simp only [Int.bmod] at h ⊢
  split at h
  · next hc => rw [if_pos hc]; omega
  · next hc => rw [if_neg hc]; omega

/-- One more than a negative number, where that is not negative: zero. -/
theorem int64_succ_zero (x : Int64) (h0 : x.toInt < 0) (h : 0 ≤ (x + 1).toInt) :
    (x + 1).toInt.toNat = 0 := by
  have h1 : (1 : Int64).toInt = 1 := by decide
  have hge := Int64.le_toInt x
  rw [Int64.toInt_add, h1] at h ⊢
  simp only [Int.bmod] at h ⊢
  split at h
  · next hc => rw [if_pos hc]; omega
  · next hc => rw [if_neg hc]; omega

set_option maxHeartbeats 4000000 in
/--
`scanlStep(f, s, xs, i, ys)`, as `amap_fillsOwn`: `ys` has one cell more than
the loop reads of `xs`, and `s`, what the last call of `f` came back with, is
written before the next call.
-/
theorem scanlStep_fillsOwn (hR : ClosedFns R) {xs ys N NN : Nat} {T0 : Nat → Prop}
    (hrec : ∀ m, m < NN → ∀ G, R G → FillsOwnN R m G) (hN : N + 1 < 2 ^ 63) (hxy : xs ≠ ys)
    (k i : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty) (f s : Term)
    (scs dcs : Cells)
    (ha : nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
      [some f, some s, some (.loc xs), some (.lit (.long (Int64.ofNat i))), some (.loc ys)]))
    (hxs : nth? μ xs = some (.array scs)) (hNle : N ≤ scs.length)
    (hlen : Int64.ofNat scs.length = Int64.ofNat N) (hsw : Written scs)
    (hys : nth? μ ys = some (.array dcs)) (hdl : dcs.length = N + 1) (hik : i + k = N)
    (hfill : FilledTo i dcs) (hfr : Framed T μ) (hTys : T ys) (hTa : T a) (hTxs : ¬ T xs)
    (hfc : f.Clean T) (hsc : s.Clean T) (hfv : Value f) (hsv : Value s) (hfok : f.Ok R)
    (hsok : s.Ok R) (hbase : ∀ l, T0 l → T l) (hbd : ∀ l, T l → l < μ.length)
    (hsnd : SoundM R (Marked T0 ys) μ)
    (hok : StoreOk S μ) (ht : HasType S [] (.app scanlStepFn (.loc a)) A)
    (m : Nat) (μ' : Store) (e' : Term) (hm : m < NN)
    (h' : StepsN m μ (.app scanlStepFn (.loc a)) μ' e') :
    ¬ Fault .unwritten μ' e' ∧ (Value e' → e'.Ok R ∧ SoundM R T0 μ') := by
  have hi63 : i < 2 ^ 63 := by omega
  obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
  have hblank : nth? dcs i = some none := hfill.2 i (Nat.le_refl _) (by omega)
  rw [← hin] at hblank
  have hay : a ≠ ys := ne_of_obj ha hys (fun e => by cases e)
  have hax : a ≠ xs := ne_of_obj ha hxs (fun e => by cases e)
  -- the write of `s`
  have hsegA : Steps μ (.app scanlStepFn (.loc a)) μ
      (.let_ (.aset .checked (.loc ys) (.lit (.long (Int64.ofNat i))) s) (scanlBody a)) := by
    apply Steps.step scanlStepFn_call
    stps
    exact .refl
  obtain ⟨SA, hokA, htA⟩ := hsegA.preserves hok ht
  obtain ⟨μ1, s', hext, hwr⟩ := write_blank hokA htA hsv hys hi0 hblank
  have hsA : SoundM R (Marked T0 ys) (setCell μ1 ys (Int64.ofNat i).toInt.toNat (some s')) :=
    aset_step_sound hsv hwr hsnd hsok
  have hfr1 := Framed.mark_written (c := some s') (k := (Int64.ofNat i).toInt.toNat) hfr hokA hTys
    hext Ext.refl
  have hfillw : FilledTo (i + 1) (setNth dcs (Int64.ofNat i).toInt.toNat (some s')) := by
    rw [hin]; exact hfill.set (by omega) s'
  by_cases hk : k = 0
  · -- the last cell
    have hi : Int64.ofNat i + 1 = Int64.ofNat
        (setNth dcs (Int64.ofNat i).toInt.toNat (some s')).length := by
      have : i = N := by omega
      rw [length_setNth, hdl, ← int64_ofNat_succ', this]
    have hseg : Steps μ (.app scanlStepFn (.loc a))
        (setCell μ1 ys (Int64.ofNat i).toInt.toNat (some s')) (.loc ys) := by
      refine hsegA.trans (.step hwr ?_)
      unfold scanlBody
      stps
      exact .refl
    rcases StepsN.past hseg h' with ⟨μ2, e2, hst⟩ | ⟨m', _, h2⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    · obtain ⟨rfl, rfl⟩ := h2.of_value .loc
      refine ⟨fun hq => Value.loc.no_fault hq, fun _ => ⟨trivial, ?_⟩⟩
      refine hsA.done (cs := setNth dcs (Int64.ofNat i).toInt.toNat (some s')) (by sto) ?_
      apply FilledTo.written
      rw [length_setNth, hdl]
      have : i = N := by omega
      rw [← this]; exact hfillw
  obtain ⟨k', rfl⟩ : ∃ k', k = k' + 1 := ⟨k - 1, by omega⟩
  have hne : ¬ Int64.ofNat i + 1 = Int64.ofNat
      (setNth dcs (Int64.ofNat i).toInt.toNat (some s')).length := by
    intro h
    rw [length_setNth, ← int64_ofNat_succ'] at h
    have := int64_ofNat_inj (by omega) (by omega) h
    omega
  have hls : ∀ k c, (setNth dcs k c).length = N + 1 := fun k c => by rw [length_setNth, hdl]
  have hne1 : ¬ Int64.ofNat i + 1 = Int64.ofNat (N + 1) := by rw [← hdl, ← length_setNth]; exact hne
  have hne2 : ¬ Int64.ofNat i + 1 = Int64.ofNat N + 1 := by rw [← int64_ofNat_succ' N]; exact hne1
  have hne3 : ¬ Int64.ofNat i = Int64.ofNat N := fun h => hne2 (by rw [h])
  obtain ⟨x, hcell⟩ := hsw i (by omega)
  rw [← hin] at hcell
  obtain ⟨hxv, _, _⟩ := hok.arrCell hxs hcell
  have hxok : x.Ok R := hsnd.cell_ok hxs hcell
  -- what the loop was given names nothing past the end of the store
  have hcla := (hokA.closed ha : CellsClean _ _)
  have mk : ∀ (t : Term), t.Clean T → t.Clean (fun l => μ.length ≤ l) →
      t.Clean (fun l => T l ∨ (μ.length ≤ l ∧
        l < (setCell μ1 ys (Int64.ofNat i).toInt.toNat (some s')).length)) :=
    fun t h1 h2 => Term.Clean.or t h1 (Term.Clean.mono (fun _ h => h.1) t h2)
  have hfc1 := mk f hfc (hcla f List.mem_cons_self)
  have hsc1 := mk s hsc (hcla s (List.mem_cons_of_mem _ List.mem_cons_self))
  have hxc1 := mk x ((hfr.clean xs _ hTxs hxs : CellsClean T scs) x (nth?_mem _ _ _ hcell))
    ((hokA.closed hxs : CellsClean _ _) x (nth?_mem _ _ _ hcell))
  -- up to the call of `f`
  have hseg1 : ∃ μc c, Steps (setCell μ1 ys (Int64.ofNat i).toInt.toNat (some s'))
        (.let_ (.lit .unit) (scanlBody a)) μc (scanlNext a f (.app f (.loc c))) ∧
      Framed (fun l => T l ∨ (μ.length ≤ l ∧
        l < (setCell μ1 ys (Int64.ofNat i).toInt.toNat (some s')).length)) μc ∧
      ¬ (T c ∨ (μ.length ≤ c ∧
        c < (setCell μ1 ys (Int64.ofNat i).toInt.toNat (some s')).length)) ∧
      nth? μc ys = some (.array (setNth dcs (Int64.ofNat i).toInt.toNat (some s'))) ∧
      nth? μc xs = some (.array scs) ∧
      nth? μc a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
        [some f, some s, some (.loc xs), some (.lit (.long (Int64.ofNat i))), some (.loc ys)]) ∧
      Ext (setCell μ1 ys (Int64.ofNat i).toInt.toNat (some s')) μc ∧
      SoundM R (Marked T0 ys) μc := by
    refine ⟨?st, ?cb, ?run, ?fr, ?nc, ?g1, ?g2, ?g3, ?g4, ?g5⟩
    case run =>
      unfold scanlBody
      stps
      exact .refl
    case g1 => sto
    case g2 => sto
    case g3 => sto
    case g4 => grows
    case g5 => snd
    all_goals
      have h1 := hfr1.push (o := .record [] []) CellsClean.nil
      have h2 := h1.push (o := .record [".f1"] [some x]) (CellsClean.cons_some hxc1 .nil)
      have h3 := Framed.append h2 (o := .record [".f0", ".f1"] [some s, some x])
        (CellsClean.cons_some hsc1 (.cons_some hxc1 .nil))
    case fr => exact h3.1
    case nc => exact h3.2.1
  obtain ⟨μc, c, hseg1, hfrc, hnc, hysc, hxsc, hac, hextc, hscc⟩ := hseg1
  have hfull1 := hsegA.trans (.step hwr hseg1)
  obtain ⟨S1, hok1, ht1⟩ := hfull1.preserves hok ht
  have EC := (EvalCtx.appR (f := scanlStepFn) .fixfn).comp
    ((EvalCtx.argConsR ".f0" hfv).comp (EvalCtx.argConsL ".f1" (scanlTail a)))
  have hl1 : μ.length ≤ (setCell μ1 ys (Int64.ofNat i).toInt.toNat (some s')).length := by
    rw [length_setCell]; exact hext.length_le
  have hsub : ∀ l, Marked T0 ys l → (T l ∨ (μ.length ≤ l ∧
      l < (setCell μ1 ys (Int64.ofNat i).toInt.toNat (some s')).length)) :=
    fun l h => .inl (h.elim (hbase l) (fun e => e ▸ hTys))
  have hsT := hscc.grow hsub
    (fun l h => by
      have h2 := hextc.length_le
      rcases h with h | h
      · have := hbd l h
        omega
      · omega)
    (fun l o _ hn hl => (hscc.1 l o hl).1 hn)
  rcases StepsN.past hfull1 h' with ⟨μ2, e2, hst⟩ | ⟨m1, hm1, h1⟩
  · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
  rcases ok_call hR (fun G hG => hrec m1 (by omega) G hG) EC hfrc (t0 := .app f (.loc c))
      ⟨hfc1, hnc⟩ (.inl ⟨hfok, trivial⟩) hsT hok1 ht1 h1 with ⟨hnf, hnv⟩ | ⟨j, μv, w, Sv, hj, hw, hcb,
        hrest, hwc, hwok, hsv', hfrv, heq, hokv, htv⟩
  · exact ⟨hnf, fun hv => (hnv hv).elim⟩
  have hysv : nth? μv ys = some (.array (setNth dcs (Int64.ofNat i).toInt.toNat (some s'))) := by
    rw [heq ys (.inl hTys)]; exact hysc
  have hav : nth? μv a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
      [some f, some s, some (.loc xs), some (.lit (.long (Int64.ofNat i))), some (.loc ys)]) := by
    rw [heq a (.inl hTa)]; exact hac
  obtain ⟨scs', hxsv, hle⟩ := ok_kept hR hcb hw (.inl ⟨hfok, trivial⟩) hsT hok1 (EC.typed ht1).choose_spec
    xs scs hxsc
  have hsv0 : SoundM R (Marked T0 ys) μv := hsv'.restore hscc hsub heq
  have hseg3 : ∃ μ2 a2, Steps μv (scanlNext a f w) μ2 (.app scanlStepFn (.loc a2)) ∧
      nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
        [some f, some w, some (.loc xs), some (.lit (.long (Int64.ofNat i + 1))),
          some (.loc ys)]) ∧
      nth? μ2 ys = some (.array (setNth dcs (Int64.ofNat i).toInt.toNat (some s'))) ∧
      nth? μ2 xs = some (.array scs') ∧ Ext μv μ2 ∧ μv.length ≤ a2 ∧ a2 < μ2.length ∧
      SoundM R (Marked T0 ys) μ2 := by
    refine ⟨?store2, ?args2, ?run2, ?g1C, ?g2C, ?g3C, ?g4C, ?g5C, ?g6C, ?g7C⟩
    case run2 =>
      unfold scanlNext scanlTail
      stps
      exact .refl
    case g1C => sto
    case g2C => sto
    case g3C => sto
    case g4C => grows
    case g5C => simp only [List.length_append, List.length_cons, List.length_nil]; omega
    case g6C => simp only [List.length_append, List.length_cons, List.length_nil]; omega
    case g7C => snd
  obtain ⟨μ2, a2, hseg3, ha2, hys2, hxs2, hext2, hale, halt, hs2⟩ := hseg3
  obtain ⟨S3, hok3, ht3⟩ := hseg3.preserves hokv htv
  have hfr2 := Framed.mark hfrv hokv hext2.length_le (fun l hl _ => hext2.nth_eq hl)
  obtain ⟨B, hwB⟩ := EC.typed htv
  have hwcl : w.Clean (fun l => μv.length ≤ l) := by rw [hokv.1]; exact hwB.closed
  have hfcl : f.Clean (fun l => μv.length ≤ l) :=
    (hokv.closed hav : CellsClean _ _) f List.mem_cons_self
  rw [← int64_ofNat_succ'] at ha2
  rcases StepsN.past hseg3 hrest with ⟨μ3, e3, hst⟩ | ⟨m2, hm2, h2⟩
  · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
  exact scanlStep_fillsOwn hR hrec hN hxy k' (i + 1) _ μ2 a2 S3 A f w scs'
    (setNth dcs (Int64.ofNat i).toInt.toNat (some s')) ha2 hxs2 (by rw [hle.1]; exact hNle)
    (by rw [hle.1]; exact hlen)
    (hle.written hsw) hys2 (by rw [length_setNth]; exact hdl) (by omega) hfillw hfr2
    (.inl (.inl hTys)) (.inr ⟨hale, halt⟩)
    (fun h => h.elim (fun h => h.elim hTxs (fun h => Nat.not_le.mpr (nth?_lt _ _ _ hxs) h.1))
      (fun h => Nat.not_le.mpr (nth?_lt _ _ _ hxsv) h.1))
    (Term.Clean.or f hfc1 (Term.Clean.mono (fun _ h => h.1) f hfcl))
    (Term.Clean.or w hwc (Term.Clean.mono (fun _ h => h.1) w hwcl)) hfv hw hfok hwok
    (fun l h => .inl (.inl (hbase l h)))
    (fun l h => h.elim (fun h => by have := hsv'.2 l h; have := hext2.length_le; omega)
      (fun h => h.2))
    hs2 hok3 ht3 m2 μ' e' (by omega) h2
termination_by k

theorem scanlFn_callv {μ : Store} {v : Term} (hv : Value v) [Closed v] :
    Step μ (.app scanlFn v) μ
  (.app scanlStepFn
    (.argCons ".f0" (.proj v ".f0")
      (.argCons ".f1" (.proj v ".f1")
        (.argCons ".f2" (.proj v ".f2")
          (.argCons ".f3" (.lit (.long 0))
            (.argCons ".f4"
              (.anew (.op2 (.arith .add .long) (.alen (.proj v ".f2")) (.lit (.long 1))))
              .recNil)))))) := by
  have h : Step μ (.app scanlFn v) μ _ := Step.betaFix hv
  simp only [unfolds] at h
  exact h

set_option maxHeartbeats 4000000 in
/-- `scanl` fills what it allocates, whatever it is handed, as `map_FillsOwnRec`. -/
theorem scanl_FillsOwnRec (hR : ClosedFns R) : FillsOwnRec R scanlFn := by
  intro NN hrec T μ v S A hμ hfr _ hcl hv hok ht m μ' e' hm h'
  cases ht with
  | app hf ha =>
    haveI : Closed v := ha.closedTm
    have hp : ∃ A0 A1 B0, HasType S [] (.proj v ".f0") A0 ∧ HasType S [] (.proj v ".f1") A1 ∧
        HasType S [] (.proj v ".f2") (.arr B0) := by
      have hf' := hf
      unfold scanlFn at hf'
      cases hf' with
      | fixfn hbody =>
        cases hbody with
        | app _ harg =>
          cases harg with
          | argCons h0 hr1 =>
            cases hr1 with
            | argCons h1 hr2 =>
              cases hr2 with
              | argCons _ hr3 =>
                cases hr3 with
                | argCons _ hr4 =>
                  cases hr4 with
                  | argCons hnew _ =>
                    cases hnew with
                    | anew hop =>
                      cases hop with
                      | op2 hsig hlen _ =>
                        cases hlen with
                        | alen hpj =>
                          cases h0 with
                          | proj hvar0 hfld0 =>
                            cases hvar0 with
                            | var hl0 =>
                              cases hl0
                              cases h1 with
                              | proj hvar1 hfld1 =>
                                cases hvar1 with
                                | var hl1 =>
                                  cases hl1
                                  cases hpj with
                                  | proj hvar hfld =>
                                    cases hvar with
                                    | var hl =>
                                      cases hl
                                      exact ⟨_, _, _, .proj ha hfld0, .proj ha hfld1,
                                        .proj ha hfld⟩
    obtain ⟨A0, A1, B0, hp0, hp1, hp2⟩ := hp
    obtain ⟨b, j, ls, cs0, k0, f, hr, hb, hi0, hc0, hfv, _⟩ := proj_reads hok hv hp0 hμ
    obtain ⟨b1, j1, ls1, cs1, k1, s, hr1, hb1, hi1, hc1, hsv, _⟩ := proj_reads hok hv hp1 hμ
    obtain ⟨rfl, rfl⟩ := hr.same hr1
    rw [hb] at hb1
    cases hb1
    obtain ⟨b', j', ls', cs0', k2, xs, scs, hr', hb', hi2, hc2, hxs, hsw, hTxs, _⟩ :=
      proj_reads_array hok hv hp2 hμ hfr hcl
    obtain ⟨rfl, rfl⟩ := hr.same hr'
    rw [hb] at hb'
    cases hb'
    have hbT : ¬ T b := hr.clean hcl
    have hcok := hμ.ok_rec hb (fun _ h => by cases h)
    have hfok : f.Ok R := cellsOk_nth _ _ _ hcok hc0
    have hsok : s.Ok R := cellsOk_nth _ _ _ hcok hc1
    have hcc : CellsClean T cs0 := hfr.clean b _ hbT hb
    have hfc : f.Clean T := hcc f (nth?_mem _ _ _ hc0)
    have hsc : s.Clean T := hcc s (nth?_mem _ _ _ hc1)
    have hccl : CellsClean (fun l => μ.length ≤ l) cs0 := hok.closed hb
    have hxlt := nth?_lt _ _ _ hxs
    cases h' with
    | refl =>
      exact ⟨fun hq => hq.no_step (scanlFn_callv hv), fun hv' => by cases hv'⟩
    | @step m0 _ _ _ _ _ _ hs0 rest =>
      obtain ⟨rfl, rfl⟩ := (scanlFn_callv hv).det hs0
      by_cases hn : 0 ≤ (Int64.ofNat scs.length + 1).toInt
      · have hseg : ∃ μ2 a2, Steps μ (.app scanlStepFn
              (.argCons ".f0" (.proj v ".f0")
                (.argCons ".f1" (.proj v ".f1")
                  (.argCons ".f2" (.proj v ".f2")
                    (.argCons ".f3" (.lit (.long 0))
                      (.argCons ".f4"
                        (.anew (.op2 (.arith .add .long) (.alen (.proj v ".f2"))
                          (.lit (.long 1))))
                        .recNil)))))) μ2 (.app scanlStepFn (.loc a2)) ∧
            nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
              [some f, some s, some (.loc xs), some (.lit (.long (Int64.ofNat 0))),
                some (.loc μ.length)]) ∧
            nth? μ2 μ.length = some (.array
              (List.replicate (Int64.ofNat scs.length + 1).toInt.toNat none)) ∧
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
        obtain ⟨μ2, a2, hseg, ha2, hys2, hxs2, hsame, hlo, hhi, hs2⟩ := hseg
        obtain ⟨S2, hok2, ht2⟩ :=
          (Steps.step (scanlFn_callv hv) hseg).preserves hok (.app hf ha)
        have hfr2 := Framed.mark (μ2 := μ2) hfr hok (by omega) (fun l hl _ => hsame l hl)
        have mk : ∀ (t : Term), t.Clean T → t.Clean (fun l => μ.length ≤ l) →
            t.Clean (fun l => T l ∨ (μ.length ≤ l ∧ l < μ2.length)) :=
          fun t h1 h2 => Term.Clean.or t h1 (Term.Clean.mono (fun _ h => h.1) t h2)
        by_cases hn0 : 0 ≤ (Int64.ofNat scs.length).toInt
        · obtain ⟨hN, hNl⟩ := int64_succ_toInt _ hn0 hn
          rcases StepsN.past hseg rest with ⟨μ3, e3, hst⟩ | ⟨m2, hm2, h2⟩
          · exact ⟨fun hq => hq.no_step hst, fun hv' => (hv'.no_step hst).elim⟩
          exact scanlStep_fillsOwn hR hrec hN (Nat.ne_of_lt hxlt)
            (Int64.ofNat scs.length).toInt.toNat 0 _ μ2 a2 S2 A f s scs
            (List.replicate (Int64.ofNat scs.length + 1).toInt.toNat none)
            ha2 hxs2 (int64_ofNat_le scs.length hn0) (int64_eq_ofNat _ hn0).symm hsw hys2
            (by rw [List.length_replicate, hNl]) (by omega) (FilledTo.new _) hfr2
            (.inr ⟨Nat.le_refl _, by omega⟩) (.inr ⟨by omega, hhi⟩)
            (fun h => h.elim hTxs (fun h => Nat.not_le.mpr hxlt h.1))
            (mk f hfc (hccl f (nth?_mem _ _ _ hc0))) (mk s hsc (hccl s (nth?_mem _ _ _ hc1)))
            hfv hsv hfok hsok (fun l h => .inl h)
            (fun l h => h.elim (fun h => by have := hμ.2 l h; omega) (fun h => h.2))
            hs2 hok2 ht2 m2 μ' e' (by omega) h2
        · -- the array has no cell, and the first write stops the program
          have hz := int64_succ_zero _ (by omega) hn
          have hrun : Steps μ2 (.app scanlStepFn (.loc a2)) μ2
              (.let_ (.aset .checked (.loc μ.length) (.lit (.long (Int64.ofNat 0))) s)
                (scanlBody a2)) := by
            apply Steps.step scanlStepFn_call
            stps
            exact .refl
          have hq : Fault .error μ2
              (.let_ (.aset .checked (.loc μ.length) (.lit (.long (Int64.ofNat 0))) s)
                (scanlBody a2)) :=
            .let_ (Fault.writeIndex (k := .checked) hsv hys2
              (.inr (by rw [List.length_replicate, hz]; exact Nat.zero_le _)))
          exact fills_of_run (hseg.trans hrun) (.inr ⟨.error, hq, by simp⟩) μ' e' rest.steps
      · have hrun : ∃ ef, Steps μ (.app scanlStepFn
              (.argCons ".f0" (.proj v ".f0")
                (.argCons ".f1" (.proj v ".f1")
                  (.argCons ".f2" (.proj v ".f2")
                    (.argCons ".f3" (.lit (.long 0))
                      (.argCons ".f4"
                        (.anew (.op2 (.arith .add .long) (.alen (.proj v ".f2"))
                          (.lit (.long 1))))
                        .recNil)))))) μ ef ∧ Fault .error μ ef := by
          refine ⟨?_, ?run, ?flt⟩
          case run =>
            stps
            exact .refl
          case flt =>
            exact .appR .fixfn (.argConsR hfv (.argConsR hsv (.argConsR .loc (.argConsR .lit
              (.argConsL (.newNegative (by omega)))))))
        obtain ⟨ef, hrun, hq⟩ := hrun
        exact fills_of_run hrun (.inr ⟨.error, hq, by simp⟩) μ' e' rest.steps

/-!
## `mapRange`

For any two ends of the range, and an array of any length. The loop counts up
from the first end to the second, and the new array has a cell for each step
between them, so the loop cannot return before the last cell is written; an
end that is outside `xs` is stopped by the checked read.
-/

theorem int64_add_self {a x : Int64} (h : a = a + x) : x = 0 := by
  have h2 : (a + x) - a = a - a := by rw [← h]
  rw [Int64.add_comm, Int64.add_sub_cancel, Int64.sub_self] at h2
  exact h2

theorem int64_add_sub (a b : Int64) : a + (b - a) = b := by
  rw [Int64.sub_eq_add_neg, Int64.add_comm b, ← Int64.add_assoc, Int64.add_right_neg,
    Int64.zero_add]

theorem int64_succ_add (a : Int64) (r : Nat) :
    (a + 1) + Int64.ofNat r = a + Int64.ofNat (r + 1) := by
  rw [Int64.ofNat_add, Int64.add_assoc, Int64.add_comm 1]; rfl

set_option maxHeartbeats 4000000 in
/--
`amapRange(f, xs, i, e, ys, k)`, where `f` is `Ok R`, `ys` is the array being
filled, its cells below `k` are written, it has as many cells left as there
are steps from `i` to `e`, and `f` cannot reach `ys` or the loop's own
arguments. Given that every function of the registry fills what it allocates
on the runs of fewer than `NN` steps, a run of fewer than `NN` steps is never
about to read what was not written, and if it has come to a value everything
in the store is written, `ys` too.
-/
theorem amapRange_fillsOwn (hR : ClosedFns R) {f : Term} {xs ys N NN : Nat} {T0 : Nat → Prop}
    {ev : Int64} (hrec : ∀ m, m < NN → ∀ G, R G → FillsOwnN R m G)
    (hfv : Value f) (hfok : f.Ok R) (hN : N < 2 ^ 63) (hxy : xs ≠ ys) :
    ∀ (r k : Nat) (iv : Int64) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty)
      (scs dcs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5"]
        [some f, some (.loc xs), some (.lit (.long iv)), some (.lit (.long ev)), some (.loc ys),
          some (.lit (.long (Int64.ofNat k)))]) →
      nth? μ xs = some (.array scs) → Written scs →
      nth? μ ys = some (.array dcs) → dcs.length = N → k + r = N →
      iv + Int64.ofNat r = ev → FilledTo k dcs →
      Framed T μ → T ys → T a → ¬ T xs → f.Clean T →
      (∀ l, T0 l → T l) → (∀ l, T l → l < μ.length) → SoundM R (Marked T0 ys) μ →
      StoreOk S μ → HasType S [] (.app amapRangeFn (.loc a)) A →
      ∀ (m : Nat) (μ' : Store) (e' : Term), m < NN →
        StepsN m μ (.app amapRangeFn (.loc a)) μ' e' →
        ¬ Fault .unwritten μ' e' ∧ (Value e' → e'.Ok R ∧ SoundM R T0 μ')
  | 0, k, iv, T, μ, a, S, A, scs, dcs, ha, hxs, hsw, hys, hdl, hkr, hev, hfill, hfr, hTys, hTa,
      hTxs, hfc, hbase, hbd, hsnd, hok, ht => by
    intro m μ' e' hm h'
    have hi : iv = ev := hev ▸ (show iv = iv + Int64.ofNat 0 from (Int64.add_zero iv).symm)
    clear hev
    have hseg : Steps μ (.app amapRangeFn (.loc a)) μ (.loc ys) := by
      apply Steps.step amapRangeFn_call
      stps
      exact .refl
    rcases StepsN.past hseg h' with ⟨μ2, e2, hst⟩ | ⟨m', _, h2⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    · obtain ⟨rfl, rfl⟩ := h2.of_value .loc
      have hid : k = dcs.length := by omega
      subst hid
      exact ⟨fun hq => Value.loc.no_fault hq, fun _ => ⟨trivial, hsnd.done hys hfill.written⟩⟩
  | r + 1, k, iv, T, μ, a, S, A, scs, dcs, ha, hxs, hsw, hys, hdl, hkr, hev, hfill, hfr, hTys,
      hTa, hTxs, hfc, hbase, hbd, hsnd, hok, ht => by
    intro m μ' e' hm h'
    have hk63 : k < 2 ^ 63 := by omega
    obtain ⟨hk0, hkn⟩ := int64_ofNat_toInt hk63
    have hne : ¬ iv = ev := by
      intro h
      have h0 : Int64.ofNat (r + 1) = Int64.ofNat 0 := int64_add_self (h.trans hev.symm)
      have := int64_ofNat_inj (j := r + 1) (n := 0) (by omega) (by omega) h0
      omega
    have hev' : (iv + 1) + Int64.ofNat r = ev := by rw [int64_succ_add]; exact hev
    clear hev
    have hblank : nth? dcs k = some none := hfill.2 k (Nat.le_refl _) (by omega)
    rw [← hkn] at hblank
    have hay : a ≠ ys := ne_of_obj ha hys (fun e => by cases e)
    by_cases hin : 0 ≤ iv.toInt ∧ iv.toInt.toNat < scs.length
    case neg =>
      have hrun : ∃ ef, Steps μ (.app amapRangeFn (.loc a)) μ ef ∧ Fault .error μ ef := by
        refine ⟨?_, ?run, ?flt⟩
        case run =>
          apply Steps.step amapRangeFn_call
          stps
          exact .refl
        case flt =>
          exact .let_ (.asetV .loc .lit (.appR hfv (.argConsL
            (Fault.readIndex (k := .checked) hxs (by omega)))))
      obtain ⟨ef, hrun, hq⟩ := hrun
      exact fills_of_run hrun (.inr ⟨.error, hq, by simp⟩) μ' e' h'.steps
    case pos =>
    obtain ⟨hi0, hil⟩ := hin
    obtain ⟨x, hcell⟩ := hsw _ hil
    have hxok : x.Ok R := hsnd.cell_ok hxs hcell
    obtain ⟨hxv, _, _⟩ := hok.arrCell hxs hcell
    have hxc : x.Clean T := (hfr.clean xs _ hTxs hxs : CellsClean T scs) x (nth?_mem _ _ _ hcell)
    -- up to the call of `f`
    have hseg1 : Steps μ (.app amapRangeFn (.loc a))
        (μ ++ [Obj.record [] []] ++ [Obj.record [".f0"] [some x]])
        (amapRangeAt ys (Int64.ofNat k) a (.app f (.loc (μ ++ [Obj.record [] []]).length))) := by
      apply Steps.step amapRangeFn_call
      stps
      exact .refl
    obtain ⟨hfr1, hnar, _⟩ := Framed.append hfr (o := .record [] []) CellsClean.nil
    obtain ⟨hfrc, hnarg, _⟩ := Framed.append hfr1 (o := .record [".f0"] [some x])
      (CellsClean.cons_some hxc .nil)
    have hclean : (Term.app f (.loc (μ ++ [Obj.record [] []]).length)).Clean T := ⟨hfc, hnarg⟩
    obtain ⟨S1, hok1, ht1⟩ := hseg1.preserves hok ht
    have EC := (EvalCtx.let_ (amapRangeRest a)).comp
      (EvalCtx.asetV (k := .checked) (a := .loc ys) (i := .lit (.long (Int64.ofNat k))) .loc .lit)
    have hsc : SoundM R (Marked T0 ys)
        (μ ++ [Obj.record [] []] ++ [Obj.record [".f0"] [some x]]) := by snd
    have hsub : ∀ l, Marked T0 ys l → T l := fun l h => h.elim (hbase l) (fun e => e ▸ hTys)
    have hsT : SoundM R T (μ ++ [Obj.record [] []] ++ [Obj.record [".f0"] [some x]]) :=
      hsc.grow hsub
        (fun l h => by
          have := hbd l h
          simp only [List.length_append, List.length_cons, List.length_nil]
          omega)
        (fun l o _ hn hl => (hsc.1 l o hl).1 hn)
    rcases StepsN.past hseg1 h' with ⟨μ2, e2, hst⟩ | ⟨m1, hm1, h1⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    rcases ok_call hR (fun G hG => hrec m1 (by omega) G hG) EC hfrc
        (t0 := .app f (.loc (μ ++ [Obj.record [] []]).length)) hclean (.inl ⟨hfok, trivial⟩) hsT hok1 ht1
        h1 with ⟨hnf, hnv⟩ | ⟨j, μv, w, Sv, hj, hw, hcb, hrest, _, hwok, hsv, hfrv, heq, hokv,
          htv⟩
    · exact ⟨hnf, fun hv => (hnv hv).elim⟩
    · have hysv : nth? μv ys = some (.array dcs) := by rw [heq ys hTys]; sto
      have hav : nth? μv a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5"]
          [some f, some (.loc xs), some (.lit (.long iv)), some (.lit (.long ev)),
            some (.loc ys), some (.lit (.long (Int64.ofNat k)))]) := by
        rw [heq a hTa]; sto
      obtain ⟨scs', hxsv, hle⟩ := ok_kept hR hcb hw (.inl ⟨hfok, trivial⟩) hsT hok1 (EC.typed ht1).choose_spec
        xs scs (by sto)
      obtain ⟨μ1, w', hext, hwr⟩ := write_blank hokv htv hw hysv hk0 hblank
      have hsv0 : SoundM R (Marked T0 ys) μv := hsv.restore hsc hsub heq
      have hs1 : SoundM R (Marked T0 ys)
          (setCell μ1 ys (Int64.ofNat k).toInt.toNat (some w')) :=
        aset_step_sound hw hwr hsv0 hwok
      have hseg2 : ∃ μ2 a2, Steps μv (amapRangeAt ys (Int64.ofNat k) a w) μ2
            (.app amapRangeFn (.loc a2)) ∧
          nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5"]
            [some f, some (.loc xs), some (.lit (.long (iv + 1))), some (.lit (.long ev)),
              some (.loc ys), some (.lit (.long (Int64.ofNat k + 1)))]) ∧
          nth? μ2 ys = some (.array (setNth dcs (Int64.ofNat k).toInt.toNat (some w'))) ∧
          nth? μ2 xs = some (.array scs') ∧
          Ext (setCell μ1 ys (Int64.ofNat k).toInt.toNat (some w')) μ2 ∧
          μv.length ≤ a2 ∧ a2 < μ2.length ∧ SoundM R (Marked T0 ys) μ2 := by
        refine ⟨?store2, ?args2, ?run2, ?g1, ?g2, ?g3, ?g4, ?g5, ?g6, ?g7⟩
        case run2 =>
          apply Steps.step hwr
          unfold amapRangeRest
          stps
          exact .refl
        case g1 => sto
        case g2 => sto
        case g3 => sto
        case g4 => grows
        case g5 =>
          have := hext.length_le
          simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
          omega
        case g6 =>
          simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
          omega
        case g7 => snd
      obtain ⟨μ2, a2, hseg2, ha2, hys2, hxs2, hext2, hale, halt, hs2⟩ := hseg2
      obtain ⟨S2, hok2, ht2⟩ := hseg2.preserves hokv htv
      have hfr2 := Framed.mark_written hfrv hokv hTys hext hext2
      have hfcl : f.Clean (fun l => μv.length ≤ l) :=
        (hokv.closed hav : CellsClean _ _) f List.mem_cons_self
      rw [← int64_ofNat_succ'] at ha2
      have hlen2 : μv.length ≤ μ2.length := by
        have h1 := hext.length_le
        have h2 := hext2.length_le
        rw [length_setCell] at h2
        omega
      rcases StepsN.past hseg2 hrest with ⟨μ3, e3, hst⟩ | ⟨m2, hm2, h2⟩
      · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
      refine amapRange_fillsOwn hR hrec hfv hfok hN hxy r (k + 1) (iv + 1) _ μ2 a2 S2 A scs'
        (setNth dcs (Int64.ofNat k).toInt.toNat (some w')) ha2 hxs2 (hle.written hsw) hys2
        (by rw [length_setNth]; exact hdl) (by omega) hev' ?_ hfr2 (.inl hTys)
        (.inr ⟨hale, halt⟩) ?_
        (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl))
        (fun l h => .inl (hbase l h)) ?_ hs2 hok2 ht2 m2 μ' e' (by omega) h2
      · rw [hkn]; exact hfill.set (by omega) w'
      · exact fun h => h.elim hTxs (fun h => Nat.not_le.mpr (nth?_lt _ _ _ hxsv) h.1)
      · intro l h
        rcases h with h | h
        · have := hsv.2 l h
          omega
        · exact h.2

theorem mapRangeFn_callv {μ : Store} {v : Term} (hv : Value v) [Closed v] :
    Step μ (.app mapRangeFn v) μ
  (.let_ (.app minLFn
      (.argCons ".f0" (.proj v ".f1")
        (.argCons ".f1" (.alen (.proj v ".f3"))
          .recNil)))
    (.let_ (.app minLFn
        (.argCons ".f0" (.proj v ".f2")
          (.argCons ".f1" (.alen (.proj v ".f3"))
            .recNil)))
      (.app amapRangeFn
        (.argCons ".f0" (.proj v ".f0")
          (.argCons ".f1" (.proj v ".f3")
            (.argCons ".f2" (.var 1)
              (.argCons ".f3" (.var 0)
                (.argCons ".f4" (.anew (.op2 (.arith .sub .long) (.var 0) (.var 1)))
                  (.argCons ".f5" (.lit (.long 0))
                    .recNil))))))))) := by
  have h : Step μ (.app mapRangeFn v) μ _ := Step.betaFix hv
  simp only [unfolds] at h
  exact h

theorem minLFn_arg {S Γ : Ctx} {A B C : Ty}
    (h : HasType S Γ minLFn (.fn (.record (.rowCons ".f0" A (.rowCons ".f1" B .rowNil))) C)) :
    A = .prim .long := by
  unfold minLFn at h
  cases h with
  | fixfn hb =>
    cases hb with
    | ite hc _ _ =>
      cases hc with
      | op2 hsig h1 _ =>
        simp [Op2.sig] at hsig
        obtain ⟨_, rfl⟩ := hsig
        cases h1 with
        | proj hv0 hf0 =>
          cases hv0 with
          | var hl0 =>
            cases hl0
            simp [Ty.field?] at hf0
            exact hf0

set_option maxHeartbeats 8000000 in
/--
`mapRange` fills what it allocates, whatever it is handed, or stops with an
error: given that every function of the registry does on shorter runs.
-/
theorem mapRange_FillsOwnRec (hR : ClosedFns R) : FillsOwnRec R mapRangeFn := by
  intro NN hrec T μ v S A hμ hfr _ hcl hv hok ht m μ' e' hm h'
  cases ht with
  | app hf ha =>
    haveI : Closed v := ha.closedTm
    have hp : ∃ A0 B0, HasType S [] (.proj v ".f0") A0 ∧
        HasType S [] (.proj v ".f1") (.prim .long) ∧
        HasType S [] (.proj v ".f2") (.prim .long) ∧
        HasType S [] (.proj v ".f3") (.arr B0) := by
      have hf' := hf
      unfold mapRangeFn at hf'
      cases hf' with
      | fixfn hbody =>
        cases hbody with
        | let_ hmin1 hr1 =>
          cases hmin1 with
          | app hminf harg =>
            cases harg with
            | argCons h0 hrr =>
              cases hrr with
              | argCons hlen hnil =>
                cases hnil
                cases hlen with
                | alen hpj =>
                  have hA := minLFn_arg hminf
                  subst hA
                  cases hr1 with
                  | let_ hmin2 hr2 =>
                    cases hmin2 with
                    | app hminf2 harg2 =>
                      cases harg2 with
                      | argCons h0' hrr' =>
                        cases hrr' with
                        | argCons _ hnil' =>
                          cases hnil'
                          have hA' := minLFn_arg hminf2
                          subst hA'
                          cases hr2 with
                          | app _ harg3 =>
                            cases harg3 with
                            | argCons h00 _ =>
                              cases h0 with
                              | proj hvar1 hfld1 =>
                                cases hvar1 with
                                | var hl1 =>
                                  cases hl1
                                  cases hpj with
                                  | proj hvar3 hfld3 =>
                                    cases hvar3 with
                                    | var hl3 =>
                                      cases hl3
                                      cases h0' with
                                      | proj hvar2 hfld2 =>
                                        cases hvar2 with
                                        | var hl2 =>
                                          cases hl2
                                          cases h00 with
                                          | proj hvar0 hfld0 =>
                                            cases hvar0 with
                                            | var hl0 =>
                                              cases hl0
                                              exact ⟨_, _, .proj ha hfld0, .proj ha hfld1,
                                                .proj ha hfld2, .proj ha hfld3⟩
    obtain ⟨A0, B0, hp0, hp1, hp2, hp3⟩ := hp
    obtain ⟨b, j, ls, cs0, k0, f, hr, hb, hi0, hc0, hfv, _⟩ := proj_reads hok hv hp0 hμ
    obtain ⟨b1, j1, ls1, cs1, k1, x1, hr1, hb1, hi1, hc1, hx1v, S1, _, hx1t⟩ :=
      proj_reads hok hv hp1 hμ
    obtain ⟨b2, j2, ls2, cs2, k2, x2, hr2, hb2, hi2, hc2, hx2v, S2, _, hx2t⟩ :=
      proj_reads hok hv hp2 hμ
    obtain ⟨b3, j3, ls3, cs3, k3, xs, scs, hr3, hb3, hi3, hc3, hxs, hsw, hTxs, _⟩ :=
      proj_reads_array hok hv hp3 hμ hfr hcl
    obtain ⟨rfl, rfl⟩ := hr.same hr1
    obtain ⟨rfl, rfl⟩ := hr.same hr2
    obtain ⟨rfl, rfl⟩ := hr.same hr3
    rw [hb] at hb1 hb2 hb3
    cases hb1
    cases hb2
    cases hb3
    obtain ⟨iv, rfl⟩ := canon_long hx1v hx1t
    obtain ⟨ev, rfl⟩ := canon_long hx2v hx2t
    have hbT : ¬ T b := hr.clean hcl
    have hfok : f.Ok R :=
      cellsOk_nth _ _ _ (hμ.ok_rec hb (fun _ h => by cases h)) hc0
    have hfc : f.Clean T := (hfr.clean b _ hbT hb : CellsClean T cs0) f (nth?_mem _ _ _ hc0)
    have hfcl : f.Clean (fun l => μ.length ≤ l) :=
      (hok.closed hb : CellsClean _ _) f (nth?_mem _ _ _ hc0)
    have hxlt := nth?_lt _ _ _ hxs
    cases h' with
    | refl =>
      exact ⟨fun hq => hq.no_step (mapRangeFn_callv hv), fun hv' => by cases hv'⟩
    | @step m0 _ _ _ _ _ _ hs0 rest =>
      obtain ⟨rfl, rfl⟩ := (mapRangeFn_callv hv).det hs0
      have key : ∀ ni ne : Int64,
          ((iv < Int64.ofNat scs.length ∧ ni = iv) ∨
            (¬ iv < Int64.ofNat scs.length ∧ ni = Int64.ofNat scs.length)) →
          ((ev < Int64.ofNat scs.length ∧ ne = ev) ∨
            (¬ ev < Int64.ofNat scs.length ∧ ne = Int64.ofNat scs.length)) →
          ¬ Fault .unwritten μ' e' ∧ (Value e' → e'.Ok R ∧ SoundM R T μ') := by
        intro ni ne h1 h2
        by_cases hn : 0 ≤ (ne - ni).toInt
        · have hN63 : (ne - ni).toInt.toNat < 2 ^ 63 := by
            have := Int64.toInt_lt (ne - ni); omega
          have hseg : ∃ μ2 a2 ys, Steps μ (.let_ (.app minLFn
                (.argCons ".f0" (.proj v ".f1")
                  (.argCons ".f1" (.alen (.proj v ".f3"))
                    .recNil)))
              (.let_ (.app minLFn
                  (.argCons ".f0" (.proj v ".f2")
                    (.argCons ".f1" (.alen (.proj v ".f3"))
                      .recNil)))
                (.app amapRangeFn
                  (.argCons ".f0" (.proj v ".f0")
                    (.argCons ".f1" (.proj v ".f3")
                      (.argCons ".f2" (.var 1)
                        (.argCons ".f3" (.var 0)
                          (.argCons ".f4" (.anew (.op2 (.arith .sub .long) (.var 0) (.var 1)))
                            (.argCons ".f5" (.lit (.long 0))
                              .recNil)))))))))
              μ2 (.app amapRangeFn (.loc a2)) ∧
              nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5"]
                [some f, some (.loc xs), some (.lit (.long ni)), some (.lit (.long ne)),
                  some (.loc ys), some (.lit (.long (Int64.ofNat 0)))]) ∧
              nth? μ2 ys = some (.array (List.replicate (ne - ni).toInt.toNat none)) ∧
              nth? μ2 xs = some (.array scs) ∧
              (∀ l, l < μ.length → nth? μ2 l = nth? μ l) ∧ μ.length ≤ ys ∧ ys < a2 ∧
              a2 < μ2.length ∧ SoundM R (Marked T ys) μ2 := by
            rcases h1 with ⟨h1, rfl⟩ | ⟨h1, rfl⟩ <;> rcases h2 with ⟨h2, rfl⟩ | ⟨h2, rfl⟩ <;>
            · refine ⟨?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩
              rotate_left 3
              · stps
                call
                stps
                call
                stps
                exact .refl
              · sto
              · sto
              · sto
              · exact fun l hl => Ext.nth_eq (by grows) hl
              · simp only [List.length_append, List.length_cons, List.length_nil]; omega
              · simp only [List.length_append, List.length_cons, List.length_nil]; omega
              · simp only [List.length_append, List.length_cons, List.length_nil]; omega
              · snd
          obtain ⟨μ2, a2, ys, hseg, ha2, hys2, hxs2, hsame, hylo, hya, hhi, hs2⟩ := hseg
          obtain ⟨S2, hok2, ht2⟩ :=
            (Steps.step (mapRangeFn_callv hv) hseg).preserves hok (.app hf ha)
          have hfr2 := Framed.mark (μ2 := μ2) hfr hok (by omega) (fun l hl _ => hsame l hl)
          rcases StepsN.past hseg rest with ⟨μ3, e3, hst⟩ | ⟨m2, hm2, h2'⟩
          · exact ⟨fun hq => hq.no_step hst, fun hv' => (hv'.no_step hst).elim⟩
          exact amapRange_fillsOwn hR hrec hfv hfok hN63
            (Nat.ne_of_lt (Nat.lt_of_lt_of_le hxlt hylo))
            (ne - ni).toInt.toNat 0 ni _ μ2 a2 S2 A scs
            (List.replicate (ne - ni).toInt.toNat none)
            ha2 hxs2 hsw hys2 (by rw [List.length_replicate]) (by omega)
            (by rw [int64_eq_ofNat _ hn]; exact int64_add_sub ni ne)
            (FilledTo.new _) hfr2 (.inr ⟨hylo, by omega⟩)
            (.inr ⟨by omega, hhi⟩) (fun h => h.elim hTxs (fun h => Nat.not_le.mpr hxlt h.1))
            (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl))
            (fun l h => .inl h)
            (fun l h => h.elim (fun h => by have := hμ.2 l h; omega) (fun h => h.2))
            hs2 hok2 ht2 m2 μ' e' (by omega) h2'
        · have hrun : ∃ μf ef, Steps μ (.let_ (.app minLFn
                (.argCons ".f0" (.proj v ".f1")
                  (.argCons ".f1" (.alen (.proj v ".f3"))
                    .recNil)))
              (.let_ (.app minLFn
                  (.argCons ".f0" (.proj v ".f2")
                    (.argCons ".f1" (.alen (.proj v ".f3"))
                      .recNil)))
                (.app amapRangeFn
                  (.argCons ".f0" (.proj v ".f0")
                    (.argCons ".f1" (.proj v ".f3")
                      (.argCons ".f2" (.var 1)
                        (.argCons ".f3" (.var 0)
                          (.argCons ".f4" (.anew (.op2 (.arith .sub .long) (.var 0) (.var 1)))
                            (.argCons ".f5" (.lit (.long 0))
                              .recNil)))))))))
              μf ef ∧ Fault .error μf ef := by
            rcases h1 with ⟨h1, rfl⟩ | ⟨h1, rfl⟩ <;> rcases h2 with ⟨h2, rfl⟩ | ⟨h2, rfl⟩ <;>
            · refine ⟨?_, ?_, ?_, ?_⟩
              rotate_left 2
              · stps
                call
                stps
                call
                stps
                exact .refl
              · exact .appR .fixfn (.argConsR hfv (.argConsR .loc (.argConsR .lit
                  (.argConsR .lit (.argConsL (.newNegative (by omega)))))))
          obtain ⟨μf, ef, hrun, hq⟩ := hrun
          exact fills_of_run hrun (.inr ⟨.error, hq, by simp⟩) μ' e' rest.steps
      by_cases c1 : iv < Int64.ofNat scs.length <;> by_cases c2 : ev < Int64.ofNat scs.length
      · exact key _ _ (.inl ⟨c1, rfl⟩) (.inl ⟨c2, rfl⟩)
      · exact key _ _ (.inl ⟨c1, rfl⟩) (.inr ⟨c2, rfl⟩)
      · exact key _ _ (.inr ⟨c1, rfl⟩) (.inl ⟨c2, rfl⟩)
      · exact key _ _ (.inr ⟨c1, rfl⟩) (.inr ⟨c2, rfl⟩)

end HobbesCore
