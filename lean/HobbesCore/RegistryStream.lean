/-
A prefix of a stream, `takeS(n, s)`, fills what it allocates, in the sense of
`HobbesCore/Programs.lean`.

The loop depends on the stream in three places (`HobbesCore/FillStream.lean`):
the call that opens it, and the reads of the two members of the pair that
comes back. Each is the run of a term that is `Ok R` and cannot reach the
array being filled, so each is taken with `ok_call`, and everything that is
not that array stays written through all three.
-/
import HobbesCore.RegistrySlice
import HobbesCore.FillStream

namespace HobbesCore

variable {R : Term → Prop} {T : Nat → Prop}

theorem openSFn_ok : openSFn.Ok R := .inr (by simp [applyCFn, Term.Ok])

set_option maxHeartbeats 16000000 in
/--
`takeSInto(k, s, ys, m)`, where the stream `s` is `Ok R`, `ys` is the array
being filled and has `m + k` cells, those below `m` are written, and `s`
cannot reach `ys` or the loop's own arguments. Given that every function of
the registry fills what it allocates on the runs of fewer than `NN` steps, a
run of fewer than `NN` steps is never about to read what was not written, and
if it has come to a value everything in the store is written, `ys` too.
-/
theorem takeSInto_fillsOwn (hR : ClosedFns R) {ys NN : Nat} {T0 : Nat → Prop}
    (hrec : ∀ m, m < NN → ∀ G, R G → FillsOwnN R m G) :
    ∀ (k m : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty) (sv : Term)
      (dcs : Cells), k < 2 ^ 31 → m + k < 2 ^ 63 →
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3"]
          [some (.lit (.int (Int32.ofNat k))), some sv, some (.loc ys),
            some (.lit (.long (Int64.ofNat m)))]) →
      nth? μ ys = some (.array dcs) → dcs.length = m + k → FilledTo m dcs →
      Framed T μ → T ys → T a → sv.Clean T → Value sv → sv.Ok R →
      (∀ l, T0 l → T l) → (∀ l, T l → l < μ.length) → SoundM R (Marked T0 ys) μ →
      StoreOk S μ → HasType S [] (.app takeSIntoFn (.loc a)) A →
      ∀ (n : Nat) (μ' : Store) (e' : Term), n < NN →
        StepsN n μ (.app takeSIntoFn (.loc a)) μ' e' →
        ¬ Fault .unwritten μ' e' ∧ (Value e' → e'.Ok R ∧ SoundM R T0 μ')
  | 0, m, T, μ, a, S, A, sv, dcs, hk31, hN, ha, hys, hdl, hfill, hfr, hTy, hTa, hsc, hsv, hsok,
      hbase, hbd, hsnd, hok, ht => by
    intro n μ' e' hn h'
    have hz : Int32.ofNat 0 = 0 := rfl
    have hseg : Steps μ (.app takeSIntoFn (.loc a)) μ (.loc ys) := by
      apply Steps.step takeSIntoFn_call
      stps
      exact .refl
    rcases StepsN.past hseg h' with ⟨μ2, e2, hst⟩ | ⟨m', _, h2⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    · obtain ⟨rfl, rfl⟩ := h2.of_value .loc
      have hid : m = dcs.length := by omega
      subst hid
      exact ⟨fun hq => Value.loc.no_fault hq, fun _ => ⟨trivial, hsnd.done hys hfill.written⟩⟩
  | k' + 1, m, T, μ, a, S, A, sv, dcs, hk31, hN, ha, hys, hdl, hfill, hfr, hTy, hTa, hsc, hsv,
      hsok, hbase, hbd, hsnd, hok, ht => by
    intro n μ' e' hn h'
    have hm63 : m < 2 ^ 63 := by omega
    obtain ⟨hm0, hmn⟩ := int64_ofNat_toInt hm63
    have hne : ¬ Int32.ofNat (k' + 1) = 0 := by
      intro h
      have h1 := congrArg Int32.toInt h
      rw [Int32.toInt_ofNat_of_lt hk31, Int32.toInt_zero] at h1
      omega
    have hne' : ¬ Int32.ofNat k' + 1 = 0 := by simpa using hne
    have hblank : nth? dcs m = some none := hfill.2 m (Nat.le_refl _) (by omega)
    rw [← hmn] at hblank
    have hsub : ∀ l, Marked T0 ys l → T l := fun l h => h.elim (hbase l) (fun e => e ▸ hTy)
    -- up to the call that opens the stream
    have hseg1 : ∃ μc c, Steps μ (.app takeSIntoFn (.loc a)) μc
          (.let_ (.app openSFn (.loc c)) (tsBody a)) ∧ Framed T μc ∧ ¬ T c ∧
        (∀ l o, nth? μ l = some o → nth? μc l = some o) ∧ μ.length ≤ μc.length ∧
        SoundM R (Marked T0 ys) μc := by
      refine ⟨?st, ?cb, ?run, ?fr, ?nc, ?keep, ?len, ?snd⟩
      case run =>
        apply Steps.step takeSIntoFn_call
        stps
        exact .refl
      case keep => intro l o h; sto
      case len => simp only [List.length_append, List.length_cons, List.length_nil]; omega
      case snd => snd
      all_goals
        have h1 := hfr.push (o := .record [] []) CellsClean.nil
        have h3 := Framed.append h1 (o := .record [".f0"] [some sv])
          (CellsClean.cons_some hsc .nil)
      case fr => exact h3.1
      case nc => exact h3.2.1
    obtain ⟨μc, c, hseg1, hfrc, hnc, keep0, hlenc, hscc⟩ := hseg1
    obtain ⟨S1, hok1, ht1⟩ := hseg1.preserves hok ht
    have hsT : SoundM R T μc :=
      hscc.grow hsub (fun l h => by have := hbd l h; omega)
        (fun l o _ hn hl => (hscc.1 l o hl).1 hn)
    rcases StepsN.past hseg1 h' with ⟨μ2, e2, hst⟩ | ⟨m1, hm1, h1⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    rcases ok_call hR (fun G hG => hrec m1 (by omega) G hG) (EvalCtx.let_ (tsBody a)) hfrc
        (t0 := .app openSFn (.loc c)) ⟨Code.clean_any openSFn T, hnc⟩ (.inl ⟨openSFn_ok, trivial⟩) hsT
        hok1 ht1 h1 with ⟨hnf, hnv⟩ | ⟨j1, μv, w, Sv, hj1, hw, _, hrest, hwc, hwok, hsvv, hfrv,
          heq, hokv, htv⟩
    · exact ⟨hnf, fun hv => (hnv hv).elim⟩
    have keep1 : ∀ l o, T l → nth? μ l = some o → nth? μv l = some o :=
      fun l o hT h => by rw [heq l hT]; exact keep0 l o h
    have hav := keep1 a _ hTa ha
    have hyv := keep1 ys _ hTy hys
    have hay : a ≠ ys := ne_of_obj hav hyv (fun e => by cases e)
    have hsv0 : SoundM R (Marked T0 ys) μv := hsvv.restore hscc hsub heq
    obtain ⟨B, hwB⟩ : ∃ B, HasType Sv [] w B := by
      cases htv with
      | let_ h _ => exact ⟨_, h⟩
    haveI := hwB.closedTm
    -- the pair is read for its first member
    have hseg2 : Steps μv (.let_ w (tsBody a)) μv
        (.let_ (.aset .checked (.loc ys) (.lit (.long (Int64.ofNat m))) (.proj w ".f0"))
          (tsRest a w)) := by
      unfold tsBody
      stps
      exact .refl
    obtain ⟨S2, hok2, ht2⟩ := hseg2.preserves hokv htv
    have hwp0 : (Term.proj w ".f0").Clean T := by simp only [Term.Clean]; exact hwc
    have hwo0 : (Term.proj w ".f0").Ok R := by simp only [Term.Ok]; exact hwok
    rcases StepsN.past hseg2 hrest with ⟨μ3, e3, hst⟩ | ⟨mA, hmA, hA⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    rcases ok_call hR (fun G hG => hrec mA (by omega) G hG)
        ((EvalCtx.let_ (tsRest a w)).comp
          (EvalCtx.asetV (k := .checked) (a := .loc ys) (i := .lit (.long (Int64.ofNat m)))
            .loc .lit))
        hfrv (t0 := .proj w ".f0") hwp0 hwo0 hsvv hok2 ht2 hA with
      ⟨hnf, hnv⟩ | ⟨j2, μw, w0, Sw, hj2, hw0, _, hrest2, _, hw0ok, hsw, hfrw, heqw, hokw, htw⟩
    · exact ⟨hnf, fun hv => (hnv hv).elim⟩
    have haw := (heqw a hTa).trans hav
    have hyw := (heqw ys hTy).trans hyv
    have hsw0 : SoundM R (Marked T0 ys) μw := hsw.restore hsv0 hsub heqw
    obtain ⟨μ1, w', hext, hwr⟩ := write_blank hokw htw hw0 hyw hm0 hblank
    have hs1 : SoundM R (Marked T0 ys)
        (setCell μ1 ys (Int64.ofNat m).toInt.toNat (some w')) :=
      aset_step_sound hw0 hwr hsw0 hw0ok
    have hwcw : (Term.proj w ".f1").Clean (fun l => μw.length ≤ l) := by
      rw [hokw.1]
      unfold tsRest at htw
      cases htw with
      | let_ _ h => cases h with
        | app _ h => cases h with
          | argCons _ h => cases h with
            | argCons h _ => exact h.closed
    -- the write, and on to where the pair is read for the rest of the stream
    have hseg3 : Steps μw
        (.let_ (.aset .checked (.loc ys) (.lit (.long (Int64.ofNat m))) w0) (tsRest a w))
        (setCell μ1 ys (Int64.ofNat m).toInt.toNat (some w'))
        (.app takeSIntoFn (.argCons ".f0" (.lit (.int (Int32.ofNat (k' + 1) - 1)))
          (.argCons ".f1" (.proj w ".f1") (tsTail a)))) := by
      apply Steps.step hwr
      unfold tsRest
      stps
      exact .refl
    obtain ⟨S3, hok3, ht3⟩ := hseg3.preserves hokw htw
    have hfr3 := Framed.mark_written (k := (Int64.ofNat m).toInt.toNat) (c := some w') hfrw hokw
      hTy hext .refl
    have hwp1 : (Term.proj w ".f1").Clean T := by simp only [Term.Clean]; exact hwc
    have hwo1 : (Term.proj w ".f1").Ok R := by simp only [Term.Ok]; exact hwok
    have hlen1 := hext.length_le
    have hs3 : SoundM R (fun l => T l ∨ (μw.length ≤ l ∧
        l < (setCell μ1 ys (Int64.ofNat m).toInt.toNat (some w')).length))
        (setCell μ1 ys (Int64.ofNat m).toInt.toNat (some w')) :=
      hs1.grow (fun l h => .inl (hsub l h))
        (fun l h => h.elim (fun h => by
          have := hsw.2 l h
          rw [length_setCell]
          omega) (fun h => h.2))
        (fun l o _ hn hl => (hs1.1 l o hl).1 hn)
    rcases StepsN.past hseg3 hrest2 with ⟨μ4, e4, hst⟩ | ⟨mB, hmB, hB⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    rcases ok_call hR (fun G hG => hrec mB (by omega) G hG)
        ((EvalCtx.appR (f := takeSIntoFn) .fixfn).comp
          ((EvalCtx.argConsR ".f0" (e := .lit (.int (Int32.ofNat (k' + 1) - 1))) .lit).comp
            (EvalCtx.argConsL ".f1" (tsTail a))))
        hfr3 (t0 := .proj w ".f1")
        (Term.Clean.or (.proj w ".f1") hwp1 (Term.Clean.mono (fun _ h => h.1) _ hwcw))
        hwo1 hs3 hok3 ht3 hB with
      ⟨hnf, hnv⟩ | ⟨j3, μx, w1, Sx, hj3, hw1, _, hrest3, hw1c, hw1ok, hsx, hfrx, heqx, hokx,
        htx⟩
    · exact ⟨hnf, fun hv => (hnv hv).elim⟩
    have hsx0 : SoundM R (Marked T0 ys) μx :=
      hsx.restore hs1 (fun l h => .inl (hsub l h)) heqx
    have hax : nth? μx a = some (.record [".f0", ".f1", ".f2", ".f3"]
            [some (.lit (.int (Int32.ofNat (k' + 1)))), some sv, some (.loc ys),
              some (.lit (.long (Int64.ofNat m)))]) := by
      rw [heqx a (.inl hTa)]; sto
    have hyx : nth? μx ys = some (.array (setNth dcs (Int64.ofNat m).toInt.toNat (some w'))) := by
      rw [heqx ys (.inl hTy)]; sto
    have hseg4 : ∃ μ4 a2, Steps μx (.app takeSIntoFn
          (.argCons ".f0" (.lit (.int (Int32.ofNat (k' + 1) - 1)))
            (.argCons ".f1" w1 (tsTail a)))) μ4 (.app takeSIntoFn (.loc a2)) ∧
        nth? μ4 a2 = some (.record [".f0", ".f1", ".f2", ".f3"]
          [some (.lit (.int (Int32.ofNat (k' + 1) - 1))), some w1, some (.loc ys),
            some (.lit (.long (Int64.ofNat m + 1)))]) ∧
        Ext μx μ4 ∧ μx.length ≤ a2 ∧ a2 < μ4.length ∧ SoundM R (Marked T0 ys) μ4 := by
      refine ⟨?store4, ?args4, ?run4, ?g1, ?g2, ?g3, ?g4, ?g5⟩
      case run4 =>
        unfold tsTail
        stps
        exact .refl
      case g1 => sto
      case g2 => grows
      case g3 => (try simp only [List.length_append, List.length_cons, List.length_nil]); omega
      case g4 => (try simp only [List.length_append, List.length_cons, List.length_nil]); omega
      case g5 => snd
    obtain ⟨μ4, a2, hseg4, ha2, hext4, hale, halt, hs4⟩ := hseg4
    obtain ⟨S4, hok4, ht4⟩ := hseg4.preserves hokx htx
    have hfr4 := Framed.mark (μ2 := μ4) hfrx hokx hext4.length_le (fun l hl _ => hext4.nth_eq hl)
    have hw1x : w1.Clean (fun l => μx.length ≤ l) := by
      rw [hokx.1]
      cases htx with
      | app _ h => cases h with
        | argCons _ h => cases h with
          | argCons h _ => exact h.closed
    have hlen4 := hext4.length_le
    rw [int32_ofNat_succ_sub, ← int64_ofNat_succ'] at ha2
    rcases StepsN.past hseg4 hrest3 with ⟨μ5, e5, hst⟩ | ⟨mC, hmC, hC⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    exact takeSInto_fillsOwn hR hrec k' (m + 1) _ μ4 a2 S4 A w1
      (setNth dcs (Int64.ofNat m).toInt.toNat (some w')) (by omega) (by omega) ha2
      (hext4.nth hyx) (by rw [length_setNth]; omega)
      (by rw [hmn]; exact hfill.set (by omega) w') hfr4 (.inl (.inl hTy)) (.inr ⟨hale, halt⟩)
      (Term.Clean.or w1 hw1c (Term.Clean.mono (fun _ h => h.1) w1 hw1x)) hw1 hw1ok
      (fun l h => .inl (.inl (hbase l h)))
      (fun l h => h.elim (fun h => by have := hsx.2 l h; omega) (fun h => h.2))
      hs4 hok4 ht4 mC μ' e' (by omega) hC

theorem takeSFn_callv {μ : Store} {v : Term} (hv : Value v) [Closed v] :
    Step μ (.app takeSFn v) μ
  (.app takeSIntoFn
    (.argCons ".f0" (.proj v ".f0")
      (.argCons ".f1" (.proj v ".f1")
        (.argCons ".f2" (.anew (.op1 (.conv .i2l) (.proj v ".f0")))
          (.argCons ".f3" (.lit (.long 0))
            .recNil))))) := by
  have h : Step μ (.app takeSFn v) μ _ := Step.betaFix hv
  simp only [unfolds] at h
  exact h

set_option maxHeartbeats 8000000 in
/--
`takeS` fills what it allocates, whatever stream it is handed: given that
every function of the registry does on shorter runs, which is what is known
of the runs of the stream's code. Where `n` is negative it stops with the
error of a new array of a negative length.
-/
theorem takeS_FillsOwnRec (hR : ClosedFns R) : FillsOwnRec R takeSFn := by
  intro NN hrec T μ v S A hμ hfr _ hcl hv hok ht m μ' e' hm h'
  cases ht with
  | app hf ha =>
    haveI : Closed v := ha.closedTm
    have hp : HasType S [] (.proj v ".f0") (.prim .int) ∧
        ∃ B0, HasType S [] (.proj v ".f1") B0 := by
      have hf' := hf
      unfold takeSFn at hf'
      cases hf' with
      | fixfn hbody =>
        cases hbody with
        | app _ harg =>
          cases harg with
          | argCons _ hr1 =>
            cases hr1 with
            | argCons h1 hr2 =>
              cases hr2 with
              | argCons hnew _ =>
                cases hnew with
                | anew hconv =>
                  cases hconv with
                  | op1 hsig hpj =>
                    cases hsig
                    cases hpj with
                    | proj hvar0 hfld0 =>
                      cases hvar0 with
                      | var hl0 =>
                        cases hl0
                        cases h1 with
                        | proj hvar1 hfld1 =>
                          cases hvar1 with
                          | var hl1 =>
                            cases hl1
                            exact ⟨.proj ha hfld0, _, .proj ha hfld1⟩
    obtain ⟨hp0, B0, hp1⟩ := hp
    obtain ⟨b, j, ls, cs0, k0, x0, hr, hb, hi0, hc0, hx0, S0, _, hx0t⟩ := proj_reads hok hv hp0 hμ
    obtain ⟨b1, j1, ls1, cs1, k1, sv, hr1, hb1, hi1, hc1, hsv, _⟩ := proj_reads hok hv hp1 hμ
    obtain ⟨rfl, rfl⟩ := hr.same hr1
    rw [hb] at hb1
    cases hb1
    obtain ⟨nv, rfl⟩ : ∃ nv, x0 = .lit (.int nv) := by
      obtain ⟨c, rfl, hc⟩ := canon_prim hx0 hx0t
      cases c <;> first | exact ⟨_, rfl⟩ | cases hc
    have hbT : ¬ T b := hr.clean hcl
    have hsok : sv.Ok R :=
      cellsOk_nth _ _ _ (hμ.ok_rec hb (fun _ h => by cases h)) hc1
    have hsc : sv.Clean T := (hfr.clean b _ hbT hb : CellsClean T cs0) sv (nth?_mem _ _ _ hc1)
    have hscl : sv.Clean (fun l => μ.length ≤ l) :=
      (hok.closed hb : CellsClean _ _) sv (nth?_mem _ _ _ hc1)
    cases h' with
    | refl =>
      exact ⟨fun hq => hq.no_step (takeSFn_callv hv), fun hv' => by cases hv'⟩
    | @step m0 _ _ _ _ _ _ hs0 rest =>
      obtain ⟨rfl, rfl⟩ := (takeSFn_callv hv).det hs0
      by_cases hneg : nv.toInt < 0
      · have hneg' : nv.toInt64.toInt < 0 := by rw [Int32.toInt_toInt64]; exact hneg
        have hrun : ∃ ef, Steps μ (.app takeSIntoFn
              (.argCons ".f0" (.proj v ".f0")
                (.argCons ".f1" (.proj v ".f1")
                  (.argCons ".f2" (.anew (.op1 (.conv .i2l) (.proj v ".f0")))
                    (.argCons ".f3" (.lit (.long 0))
                      .recNil))))) μ ef ∧ Fault .error μ ef := by
          refine ⟨?_, ?run, ?flt⟩
          case run =>
            stps
            exact .refl
          case flt =>
            exact .appR .fixfn (.argConsR .lit (.argConsR hsv
              (.argConsL (.newNegative hneg'))))
        obtain ⟨ef, hrun, hq⟩ := hrun
        exact fills_of_run hrun (.inr ⟨.error, hq, by simp⟩) μ' e' rest.steps
      obtain ⟨k, rfl, hk31⟩ : ∃ k, nv = Int32.ofNat k ∧ k < 2 ^ 31 :=
        ⟨nv.toInt.toNat, (int32_eq_ofNat nv (by omega)).symm, by
          have := Int32.toInt_lt nv; omega⟩
      have hconv := int32_ofNat_toInt64 hk31
      have hn0 : 0 ≤ (Int32.ofNat k).toInt64.toInt := by
        rw [Int32.toInt_toInt64, Int32.toInt_ofNat_of_lt hk31]; omega
      have hseg : ∃ μ2 a2, Steps μ (.app takeSIntoFn
            (.argCons ".f0" (.proj v ".f0")
              (.argCons ".f1" (.proj v ".f1")
                (.argCons ".f2" (.anew (.op1 (.conv .i2l) (.proj v ".f0")))
                  (.argCons ".f3" (.lit (.long 0))
                    .recNil))))) μ2 (.app takeSIntoFn (.loc a2)) ∧
          nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3"]
            [some (.lit (.int (Int32.ofNat k))), some sv, some (.loc μ.length),
              some (.lit (.long (Int64.ofNat 0)))]) ∧
          nth? μ2 μ.length = some (.array
            (List.replicate (Int32.ofNat k).toInt64.toInt.toNat none)) ∧
          (∀ l, l < μ.length → nth? μ2 l = nth? μ l) ∧ μ.length < a2 ∧ a2 < μ2.length ∧
          SoundM R (Marked T μ.length) μ2 := by
        refine ⟨?store, ?args, ?run, ?g1, ?g2, ?g3, ?g4, ?g5, ?g6⟩
        case run =>
          stps
          exact .refl
        case g1 => sto
        case g2 => sto
        case g3 => exact fun l hl => Ext.nth_eq (by grows) hl
        case g4 => simp only [List.length_append, List.length_cons, List.length_nil]; omega
        case g5 => simp only [List.length_append, List.length_cons, List.length_nil]; omega
        case g6 => snd
      obtain ⟨μ2, a2, hseg, ha2, hys2, hsame, hlo, hhi, hs2⟩ := hseg
      obtain ⟨S2, hok2, ht2⟩ :=
        (Steps.step (takeSFn_callv hv) hseg).preserves hok (.app hf ha)
      have hfr2 := Framed.mark (μ2 := μ2) hfr hok (by omega) (fun l hl _ => hsame l hl)
      rcases StepsN.past hseg rest with ⟨μ3, e3, hst⟩ | ⟨m2, hm2, h2⟩
      · exact ⟨fun hq => hq.no_step hst, fun hv' => (hv'.no_step hst).elim⟩
      exact takeSInto_fillsOwn hR hrec k 0 _ μ2 a2 S2 A sv
        (List.replicate (Int32.ofNat k).toInt64.toInt.toNat none) hk31 (by omega) ha2 hys2
        (by rw [List.length_replicate, hconv, (int64_ofNat_toInt (by omega)).2]; omega)
        (FilledTo.new _) hfr2 (.inr ⟨Nat.le_refl _, by omega⟩) (.inr ⟨by omega, hhi⟩)
        (Term.Clean.or sv hsc (Term.Clean.mono (fun _ h => h.1) sv hscl)) hsv hsok
        (fun l h => .inl h)
        (fun l h => h.elim (fun h => by have := hμ.2 l h; omega) (fun h => h.2))
        hs2 hok2 ht2 m2 μ' e' (by omega) h2

end HobbesCore
