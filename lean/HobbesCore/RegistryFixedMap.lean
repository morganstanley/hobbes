/-
`fmap` over a fixed-length array fills what it allocates, in the sense of
`HobbesCore/Programs.lean`.

    fixedArrMap f i xs rs = if (i == salength(rs)) then rs else
      do { saelem(rs,i) <- apply(f, saelem(xs,i)); return fixedArrMap(f, i+1L, xs, rs) }
    fmap f xs = fixedArrMap(f, 0L, xs, newPrim()::[:r|n:])

The loop runs to the length of the array it fills, so it stops with every
cell of that array written whatever it reads from. `apply(f, saelem(xs,i))`
is a term that names the function and the array that is read, neither of
which can reach the new array or the loop's own records, so its run is a
program's from a store that is written but for what it cannot reach
(`ok_call_out`). The read in it is a checked one: where the array that is
read is shorter than the one that is filled, the run stops with an error.
-/
import HobbesCore.RegistryInto
import HobbesCore.RegistryClass

namespace HobbesCore

variable {R : Term → Prop} {T : Nat → Prop}

set_option maxHeartbeats 8000000 in
/--
`fixedArrMap(f, i, xs, ys)`, where `ys` is the array being filled, its cells
below `i` are written, and neither `f` nor `xs` names `ys` or the loop's own
arguments. Given that every function of the registry fills what it allocates
on the runs of fewer than `NN` steps, a run of fewer than `NN` steps is never
about to read what was not written, and if it has come to a value everything
in the store is written, `ys` too.
-/
theorem fixedArrMapG_fillsOwn (hR : ClosedFns R) {ap : Term} [Code ap] (hapok : ap.Ok R)
    {ys n NN : Nat} {T0 : Nat → Prop}
    (hrec : ∀ m, m < NN → ∀ G, R G → FillsOwnN R m G) (hn : n < 2 ^ 63) :
    ∀ (k i : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty) (f xv : Term)
      (dcs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some (.lit (.long (Int64.ofNat i))), some xv, some (.loc ys)]) →
      nth? μ ys = some (.farray dcs) → dcs.length = n → i + k = n → FilledTo i dcs →
      Framed T μ → T ys → T a → f.Clean T → xv.Clean T → f.Ok R → xv.Ok R → Value f → Value xv →
      (∀ l, T0 l → T l) → SoundBut R T0 ys μ → cellsOpt R dcs →
      StoreOk S μ → HasType S [] (.app (fixedArrMapG ap) (.loc a)) A →
      ∀ (m : Nat) (μ' : Store) (e' : Term), m < NN →
        StepsN m μ (.app (fixedArrMapG ap) (.loc a)) μ' e' →
        ¬ Fault .unwritten μ' e' ∧ (Value e' → e'.Ok R ∧ SoundM R T0 μ')
  | 0, i, T, μ, a, S, A, f, xv, dcs, ha, hys, hdl, hik, hfill, hfr, hTys, hTa, hfc, hxc, hfok,
      hxok, hfv, hxv, hbase, hsb, hopt, hok, ht => by
    intro m μ' e' hm h'
    have hi : Int64.ofNat i = Int64.ofNat dcs.length := by
      have : i = n := by omega
      rw [hdl, this]
    have hseg : Steps μ (.app (fixedArrMapG ap) (.loc a)) μ (.loc ys) := by
      apply Steps.step fixedArrMapG_call
      stps
      exact .refl
    have hid : i = dcs.length := by omega
    subst hid
    rcases StepsN.past hseg h' with ⟨μ2, e2, hst⟩ | ⟨m', _, h2⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    · obtain ⟨rfl, rfl⟩ := h2.of_value .loc
      exact ⟨fun hq => Value.loc.no_fault hq, fun _ => ⟨trivial,
        hsb.done hys (cellsOk_of_written dcs hopt hfill.written)⟩⟩
  | k + 1, i, T, μ, a, S, A, f, xv, dcs, ha, hys, hdl, hik, hfill, hfr, hTys, hTa, hfc, hxc, hfok,
      hxok, hfv, hxv, hbase, hsb, hopt, hok, ht => by
    intro m μ' e' hm h'
    have hap : Value ap := Code.value
    have hi63 : i < 2 ^ 63 := by omega
    obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
    have hne : ¬ Int64.ofNat i = Int64.ofNat dcs.length := by
      intro h
      have := int64_ofNat_inj hi63 (by omega) h
      omega
    have hne' : ¬ Int64.ofNat i = Int64.ofNat n := hdl ▸ hne
    have hblank : nth? dcs i = some none := hfill.2 i (Nat.le_refl _) (by omega)
    rw [← hin] at hblank
    have hay : a ≠ ys := ne_of_obj ha hys (fun e => by cases e)
    -- up to `apply(f, saelem(xs, i))`
    have hseg1 : Steps μ (.app (fixedArrMapG ap) (.loc a)) μ
        (fixedAtG ap ys (Int64.ofNat i) a (.app ap (.argCons ".f0" f
          (.argCons ".f1" (.fidx .checked xv (.lit (.long (Int64.ofNat i)))) .recNil)))) := by
      apply Steps.step fixedArrMapG_call
      stps
      exact .refl
    obtain ⟨S1, hok1, ht1⟩ := hseg1.preserves hok ht
    have EC := (EvalCtx.let_ (fixedRestG ap a)).comp
      (EvalCtx.fsetV (k := .checked) (a := .loc ys) (i := .lit (.long (Int64.ofNat i))) .loc .lit)
    obtain ⟨B0, ht0⟩ := EC.typed ht1
    rcases StepsN.past hseg1 h' with ⟨μ2, e2, hst⟩ | ⟨m1, hm1, h1⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    rcases ok_call_out hR (fun G hG => hrec m1 (by omega) G hG) EC hfr
        (t0 := .app ap (.argCons ".f0" f
          (.argCons ".f1" (.fidx .checked xv (.lit (.long (Int64.ofNat i)))) .recNil)))
        ⟨Code.clean_any ap T, hfc, ⟨hxc, trivial⟩, trivial⟩
        (.inl ⟨hapok, hfok, ⟨hxok, trivial⟩, trivial⟩) (hsb.okOut hbase hTys) hok1 ht1 h1 with
      ⟨hnf, hnv⟩ | ⟨j, μv, w, Sv, hj, hw, hcb, hrest, hwc, hwok, hsv, hfrv, heq, hokv, htv⟩
    · exact ⟨hnf, fun hv => (hnv hv).elim⟩
    -- the call has come back with a value
    have hysv : nth? μv ys = some (.farray dcs) := by rw [heq ys hTys]; exact hys
    have hav : nth? μv a = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some (.lit (.long (Int64.ofNat i))), some xv, some (.loc ys)]) := by
      rw [heq a hTa]; exact ha
    obtain ⟨B, hwB⟩ : ∃ B, HasType Sv [] w B := by
      cases htv with
      | let_ he _ => cases he with
        | fset _ _ hv => exact ⟨_, hv⟩
    obtain ⟨μ1, w', hcopy, hext⟩ := copy_blank hokv hw hwB
    have hwr : Step μv (fixedAtG ap ys (Int64.ofNat i) a w)
        (setCell μ1 ys (Int64.ofNat i).toInt.toNat (some w')) (.let_ (.lit .unit) (fixedRestG ap a)) :=
      .let_ (.fwrite hw hysv hi0 hblank hcopy)
    have hsbv : SoundBut R T0 ys μv := hsb.restore hsv heq (hcb.length_le hok1 ht0)
    obtain ⟨hout1, hw'ok⟩ :=
      hcopy.out hsv hfrv (.cons_none .nil) (.cons_some hwc .nil) ⟨hwok, trivial⟩
    have hsb1 : SoundBut R T0 ys μ1 :=
      hsbv.restore hout1 (fun l hl => hext.nth_eq (hfrv.bound l hl)) hext.length_le
    have hsb3 : SoundBut R T0 ys (setCell μ1 ys (Int64.ofNat i).toInt.toNat (some w')) :=
      hsb1.setCell
    have hseg3 : ∃ μ2 a2, Steps μv (fixedAtG ap ys (Int64.ofNat i) a w) μ2
          (.app (fixedArrMapG ap) (.loc a2)) ∧
        nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3"]
          [some f, some (.lit (.long (Int64.ofNat i + 1))), some xv, some (.loc ys)]) ∧
        nth? μ2 ys = some (.farray (setNth dcs (Int64.ofNat i).toInt.toNat (some w'))) ∧
        Ext (setCell μ1 ys (Int64.ofNat i).toInt.toNat (some w')) μ2 ∧
        μv.length ≤ a2 ∧ a2 < μ2.length ∧ SoundBut R T0 ys μ2 := by
      refine ⟨?store2, ?args2, ?run2, ?g1C, ?g2C, ?g4C, ?g5C, ?g6C, ?g7C⟩
      case run2 =>
        apply Steps.step hwr
        unfold fixedRestG
        stps
        exact .refl
      case g1C => sto
      case g2C => sto
      case g4C => grows
      case g5C =>
        have := hext.length_le
        simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
        omega
      case g6C =>
        simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
        omega
      case g7C =>
        repeat (first | exact hsb3 | apply SoundBut.alloc)
        all_goals simp [Obj.ok, cellsOk, Term.Ok, hfok, hxok]
    obtain ⟨μ2, a2, hseg3, ha2, hys2, hext2, hale, halt, hsb2⟩ := hseg3
    obtain ⟨S3, hok3, ht3⟩ := hseg3.preserves hokv htv
    have hfr2 := Framed.mark_written hfrv hokv hTys hext hext2
    have hcl := (hokv.closed hav : CellsClean _ _)
    have hfcl : f.Clean (fun l => μv.length ≤ l) := hcl f List.mem_cons_self
    have hxcl : xv.Clean (fun l => μv.length ≤ l) :=
      hcl xv (List.mem_cons_of_mem _ (List.mem_cons_of_mem _ List.mem_cons_self))
    rw [← int64_ofNat_succ'] at ha2
    rcases StepsN.past hseg3 hrest with ⟨μ3, e3, hst⟩ | ⟨m2, hm2, h2⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    refine fixedArrMapG_fillsOwn hR hapok hrec hn k (i + 1) _ μ2 a2 S3 A f xv
      (setNth dcs (Int64.ofNat i).toInt.toNat (some w')) ha2 hys2
      (by rw [length_setNth]; exact hdl) (by omega) ?_ hfr2 (.inl hTys) (.inr ⟨hale, halt⟩)
      (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl))
      (Term.Clean.or xv hxc (Term.Clean.mono (fun _ h => h.1) xv hxcl)) hfok hxok hfv hxv
      (fun l h => .inl (hbase l h)) hsb2
      (cellsOpt_setNth dcs _ w' hopt hw'ok.1) hok3 ht3 m2 μ' e' (by omega) h2
    rw [hin]; exact hfill.set (by omega) w'

theorem fixedFmapG_callv {ap : Term} [Code ap] {n : Nat} {μ : Store} {v : Term} (hv : Value v)
    [Closed v] :
    Step μ (.app (fixedFmapG ap n) v) μ
  (.app (fixedArrMapG ap)
    (.argCons ".f0" (.proj v ".f0")
      (.argCons ".f1" (.lit (.long 0))
        (.argCons ".f2" (.proj v ".f1")
          (.argCons ".f3" (.let_ (.lit .unit) (.fnew n))
            .recNil))))) := by
  have h : Step μ (.app (fixedFmapG ap n) v) μ _ := Step.betaFix (b := _) hv
  simp only [unfolds] at h
  exact h

set_option maxHeartbeats 8000000 in
/--
`fmap` at a fixed-length array of `n` elements fills what it allocates,
whatever it is handed and whatever `apply` it goes by: given that every
function of the registry does on shorter runs.
-/
theorem fixedFmap_FillsOwnRec (hR : ClosedFns R) {ap : Term} [Code ap] (hapok : ap.Ok R)
    {n : Nat} (hn : n < 2 ^ 63) : FillsOwnRec R (fixedFmapG ap n) := by
  intro NN hrec T μ v S A hμ hfr _ hcl hv hok ht m μ' e' hm h'
  cases ht with
  | app hf ha =>
    haveI : Closed v := ha.closedTm
    have hp : ∃ A0 A1, HasType S [] (.proj v ".f0") A0 ∧ HasType S [] (.proj v ".f1") A1 := by
      have hf' := hf
      unfold fixedFmapG at hf'
      cases hf' with
      | fixfn hbody =>
        cases hbody with
        | app _ harg =>
          cases harg with
          | argCons h0 hr1 =>
            cases hr1 with
            | argCons _ hr2 =>
              cases hr2 with
              | argCons h2 _ =>
                cases h0 with
                | proj hvar0 hfld0 =>
                  cases hvar0 with
                  | var hl0 =>
                    cases hl0
                    cases h2 with
                    | proj hvar hfld =>
                      cases hvar with
                      | var hl =>
                        cases hl
                        exact ⟨_, _, .proj ha hfld0, .proj ha hfld⟩
    obtain ⟨A0, A1, hp0, hp1⟩ := hp
    obtain ⟨b, j, ls, cs0, k0, f, hr, hb, hi0, hc0, hfv, _⟩ := proj_reads hok hv hp0 hμ
    obtain ⟨b', j', ls', cs0', k1, xv, hr', hb', hi1, hc1, hxv, _⟩ := proj_reads hok hv hp1 hμ
    obtain ⟨rfl, rfl⟩ := hr.same hr'
    rw [hb] at hb'
    cases hb'
    have hbT : ¬ T b := hr.clean hcl
    have hcc : CellsClean T cs0 := hfr.clean b _ hbT hb
    have hfc : f.Clean T := hcc f (nth?_mem _ _ _ hc0)
    have hxc : xv.Clean T := hcc xv (nth?_mem _ _ _ hc1)
    have hcn : CellsClean (fun l => μ.length ≤ l) cs0 := hok.closed hb
    have hfcl : f.Clean (fun l => μ.length ≤ l) := hcn f (nth?_mem _ _ _ hc0)
    have hxcl : xv.Clean (fun l => μ.length ≤ l) := hcn xv (nth?_mem _ _ _ hc1)
    have hcok := hμ.ok_rec hb (fun _ h => by cases h)
    have hfok : f.Ok R := cellsOk_nth _ _ _ hcok hc0
    have hxok : xv.Ok R := cellsOk_nth _ _ _ hcok hc1
    cases h' with
    | refl =>
      exact ⟨fun hq => hq.no_step (fixedFmapG_callv hv), fun hv' => by cases hv'⟩
    | @step m0 _ _ _ _ _ _ hs0 rest =>
      obtain ⟨rfl, rfl⟩ := (fixedFmapG_callv hv).det hs0
      have hseg : ∃ μ2 a2, Steps μ (.app (fixedArrMapG ap)
            (.argCons ".f0" (.proj v ".f0")
              (.argCons ".f1" (.lit (.long 0))
                (.argCons ".f2" (.proj v ".f1")
                  (.argCons ".f3" (.let_ (.lit .unit) (.fnew n))
                    .recNil))))) μ2 (.app (fixedArrMapG ap) (.loc a2)) ∧
          nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3"]
            [some f, some (.lit (.long (Int64.ofNat 0))), some xv, some (.loc μ.length)]) ∧
          nth? μ2 μ.length = some (.farray (List.replicate n none)) ∧
          (∀ l, l < μ.length → nth? μ2 l = nth? μ l) ∧ μ.length < a2 ∧ a2 < μ2.length ∧
          SoundBut R T μ.length μ2 := by
        refine ⟨?store, ?args, ?run, ?g1, ?g2, ?g4, ?g5, ?g6, ?g7⟩
        case run =>
          stps
          exact .refl
        case g1 => sto
        case g2 => sto
        case g4 => exact fun l hl => Ext.nth_eq (by grows) hl
        case g5 => simp only [List.length_append, List.length_cons, List.length_nil]; omega
        case g6 => simp only [List.length_append, List.length_cons, List.length_nil]; omega
        case g7 =>
          repeat (first | exact SoundBut.new hμ _ | apply SoundBut.alloc)
          all_goals simp [Obj.ok, cellsOk, Term.Ok, hfok, hxok]
      obtain ⟨μ2, a2, hseg, ha2, hys2, hsame, hlo, hhi, hsb2⟩ := hseg
      obtain ⟨S2, hok2, ht2⟩ :=
        (Steps.step (fixedFmapG_callv hv) hseg).preserves hok (.app hf ha)
      have hfr2 := Framed.mark (μ2 := μ2) hfr hok (by omega) (fun l hl _ => hsame l hl)
      rcases StepsN.past hseg rest with ⟨μ3, e3, hst⟩ | ⟨m2, hm2, h2⟩
      · exact ⟨fun hq => hq.no_step hst, fun hv' => (hv'.no_step hst).elim⟩
      exact fixedArrMapG_fillsOwn hR hapok hrec hn n 0 _ μ2 a2 S2 A f xv
        (List.replicate n none) ha2 hys2 List.length_replicate (by omega)
        (FilledTo.new _) hfr2 (.inr ⟨Nat.le_refl _, by omega⟩) (.inr ⟨by omega, hhi⟩)
        (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl))
        (Term.Clean.or xv hxc (Term.Clean.mono (fun _ h => h.1) xv hxcl)) hfok hxok hfv hxv
        (fun l h => .inl h) hsb2 (cellsOpt_replicate _) hok2 ht2 m2 μ' e' (by omega) h2

end HobbesCore
