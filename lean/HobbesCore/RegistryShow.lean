/-
`showFA` (`show.hob`): the loops that show part of a fixed-length array.

    showSARange showf xs i e r j =
      if (i == e) then r
      else do { r[j] <- showf(saelem(xs, i)); return showSARange(showf, xs, i+1L, e, r, j+1L) }
    showSAElems showf xs i e = showSARange(showf, xs, i, e, newArray(e - i), 0L)

    fixedCAToStr cs i e r j =
      if (i == e) then r
      else if (saelem(cs, i) == '\0') then do { unsafeSetLength(r, j); return r }
      else do { r[j] <- saelem(cs, i); return fixedCAToStr(cs, i+1L, e, r, j+1L) }
    fixedCAStr cs i e = fixedCAToStr(cs, i, e, newArray(e - i), 0L)

`showFA(xs, i, e)` at `byte` and at any type with a `show` is made of what
`showSAElems` answers, and at `char` of what `fixedCAStr` answers. Each makes
an array as long as the steps from `i` to `e` and writes a cell a step, from
the first; the second stops at a `'\0'` and sets the array's length to what
it wrote. The ends are the caller's and are any two numbers: the read of the
fixed-length array is checked, and an `e` before `i` is refused by `newArray`.
-/
import HobbesCore.InBounds
import HobbesCore.RegistryCalls
import HobbesCore.FillFixed
import HobbesCore.RegistrySelectKeys
import HobbesCore.FillNested

namespace HobbesCore

variable {R : Term → Prop}

/-! ## `showSAElems` -/

def showSARangeFn : Term :=
  .fixfn (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f2") (.proj (.var 0) ".f3"))
    (.proj (.var 0) ".f4")
    (.let_ (.aset .checked (.proj (.var 0) ".f4") (.proj (.var 0) ".f5") (.app (.proj (.var 0) ".f0")
          (.argCons ".f0" (.fidx .checked (.proj (.var 0) ".f1") (.proj (.var 0) ".f2"))
            .recNil)))
      (.app (.var 2)
        (.argCons ".f0" (.proj (.var 1) ".f0")
          (.argCons ".f1" (.proj (.var 1) ".f1")
            (.argCons ".f2" (.op2 (.arith .add .long) (.proj (.var 1) ".f2") (.lit (.long 1)))
              (.argCons ".f3" (.proj (.var 1) ".f3")
                (.argCons ".f4" (.proj (.var 1) ".f4")
                  (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.var 1) ".f5") (.lit (.long 1)))
                    .recNil)))))))))

@[unfolds] theorem showSARangeFn_subst (σ : Nat → Term) : showSARangeFn.subst σ = showSARangeFn :=
  rfl

@[unfolds] theorem showSARangeFn_rename (ξ : Nat → Nat) :
    showSARangeFn.rename ξ = showSARangeFn := rfl

theorem showSARangeFn_call {μ : Store} {a : Nat} : Step μ (.app showSARangeFn (.loc a)) μ
  (.ite (.op2 (.cmp .eq .long) (.proj (.loc a) ".f2") (.proj (.loc a) ".f3"))
    (.proj (.loc a) ".f4")
    (.let_ (.aset .checked (.proj (.loc a) ".f4") (.proj (.loc a) ".f5") (.app (.proj (.loc a) ".f0")
          (.argCons ".f0" (.fidx .checked (.proj (.loc a) ".f1") (.proj (.loc a) ".f2"))
            .recNil)))
      (.app showSARangeFn
        (.argCons ".f0" (.proj (.loc a) ".f0")
          (.argCons ".f1" (.proj (.loc a) ".f1")
            (.argCons ".f2" (.op2 (.arith .add .long) (.proj (.loc a) ".f2") (.lit (.long 1)))
              (.argCons ".f3" (.proj (.loc a) ".f3")
                (.argCons ".f4" (.proj (.loc a) ".f4")
                  (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.loc a) ".f5") (.lit (.long 1)))
                    .recNil))))))))) :=
  Step.betaFix .loc

def showSAElemsFn : Term :=
  .fixfn (.app showSARangeFn
    (.argCons ".f0" (.proj (.var 0) ".f0")
      (.argCons ".f1" (.proj (.var 0) ".f1")
        (.argCons ".f2" (.proj (.var 0) ".f2")
          (.argCons ".f3" (.proj (.var 0) ".f3")
            (.argCons ".f4" (.anew (.op2 (.arith .sub .long) (.proj (.var 0) ".f3")
                (.proj (.var 0) ".f2")))
              (.argCons ".f5" (.lit (.long 0))
                .recNil)))))))

@[unfolds] theorem showSAElemsFn_subst (σ : Nat → Term) : showSAElemsFn.subst σ = showSAElemsFn :=
  rfl

@[unfolds] theorem showSAElemsFn_rename (ξ : Nat → Nat) :
    showSAElemsFn.rename ξ = showSAElemsFn := rfl

/-- `showSAElems`'s own code, called on `v`. -/
abbrev showSAStart (v : Term) : Term :=
  .app showSARangeFn
    (.argCons ".f0" (.proj v ".f0")
      (.argCons ".f1" (.proj v ".f1")
        (.argCons ".f2" (.proj v ".f2")
          (.argCons ".f3" (.proj v ".f3")
            (.argCons ".f4" (.anew (.op2 (.arith .sub .long) (.proj v ".f3") (.proj v ".f2")))
              (.argCons ".f5" (.lit (.long 0))
                .recNil))))))

theorem showSAElemsFn_callv {μ : Store} {v : Term} (hv : Value v) [Closed v] :
    Step μ (.app showSAElemsFn v) μ (showSAStart v) := by
  have h : Step μ (.app showSAElemsFn v) μ _ := Step.betaFix hv
  simp only [unfolds] at h
  exact h

/-- What is left of the loop once this turn's write is done. -/
def showSARest (a : Nat) : Term :=
  .app showSARangeFn
    (.argCons ".f0" (.proj (.loc a) ".f0")
      (.argCons ".f1" (.proj (.loc a) ".f1")
        (.argCons ".f2" (.op2 (.arith .add .long) (.proj (.loc a) ".f2") (.lit (.long 1)))
          (.argCons ".f3" (.proj (.loc a) ".f3")
            (.argCons ".f4" (.proj (.loc a) ".f4")
              (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.loc a) ".f5") (.lit (.long 1)))
                .recNil))))))

/-- `showSARange` where it has `t` left to run for the value of `ys[j]`. -/
def showSAAt (ys : Nat) (j : Int64) (a : Nat) (t : Term) : Term :=
  .let_ (.aset .checked (.loc ys) (.lit (.long j)) t) (showSARest a)

/--
The loop has a type only where what it reads is a fixed-length array: the
second of its arguments is the address of one.
-/
theorem showSARange_src {S : Ctx} {μ : Store} {a : Nat} {A : Ty} {xv : Term} {c0 c2 c3 c4 c5 : Option Term}
    (hok : StoreOk S μ) (ht : HasType S [] (.app showSARangeFn (.loc a)) A) (hxv : Value xv)
    (ha : nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5"]
      [c0, some xv, c2, c3, c4, c5])) :
    ∃ xs scs, xv = .loc xs ∧ nth? μ xs = some (.farray scs) := by
  cases ht with
  | app hf harg =>
    unfold showSARangeFn at hf
    cases hf with
    | fixfn hb =>
      cases hb with
      | ite _ _ he =>
        cases he with
        | let_ hset _ =>
          cases hset with
          | aset _ _ hval =>
            cases hval with
            | app _ hargs =>
              cases hargs with
              | argCons hx _ =>
                cases hx with
                | fidx hxa _ =>
                  cases hxa with
                  | proj hvar hfl =>
                    cases hvar with
                    | var hl =>
                      cases hl
                      have hp := HasType.proj harg hfl
                      have hst : Step μ (.proj (.loc a) ".f1") μ xv := .projRead .loc ha rfl rfl
                      obtain ⟨X, hok', ht'⟩ := preservation hst hok hp
                      cases hxv with
                      | loc =>
                        cases ht' with
                        | locFarr h =>
                          obtain ⟨cs, hcs, _⟩ := hok'.farr h
                          exact ⟨_, cs, rfl, hcs⟩
                      | _ => cases ht'


set_option maxHeartbeats 4000000 in
/--
`showSARange(f, xs, i, e, ys, k)`, where `f` is `Ok R`, `ys` is the array being
filled, its cells below `k` are written, it has as many cells left as there
are steps from `i` to `e`, and neither `f` nor `xs` can reach `ys` or the
loop's own arguments. What `xs` is, a fixed-length array, is got again from
the type each turn: `f` may write to it, and what it finds there the next turn
is written whatever `f` did. Given that every function of the registry fills what it allocates
on the runs of fewer than `NN` steps, a run of fewer than `NN` steps is never
about to read what was not written, and if it has come to a value everything
in the store is written, `ys` too.
-/
theorem showSARange_fillsOwn (hR : ClosedFns R) {f xv : Term} {ys N NN : Nat} {T0 : Nat → Prop}
    {ev : Int64} (hrec : ∀ m, m < NN → ∀ G, R G → FillsOwnN R m G)
    (hfv : Value f) (hfok : f.Ok R) (hxvv : Value xv) (hN : N < 2 ^ 63) :
    ∀ (r k : Nat) (iv : Int64) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty)
      (dcs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5"]
        [some f, some xv, some (.lit (.long iv)), some (.lit (.long ev)), some (.loc ys),
          some (.lit (.long (Int64.ofNat k)))]) →
      nth? μ ys = some (.array dcs) → dcs.length = N → k + r = N →
      iv + Int64.ofNat r = ev → FilledTo k dcs →
      Framed T μ → T ys → T a → xv.Clean T → f.Clean T →
      (∀ l, T0 l → T l) → (∀ l, T l → l < μ.length) → SoundM R (Marked T0 ys) μ →
      StoreOk S μ → HasType S [] (.app showSARangeFn (.loc a)) A →
      ∀ (m : Nat) (μ' : Store) (e' : Term), m < NN →
        StepsN m μ (.app showSARangeFn (.loc a)) μ' e' →
        ¬ Fault .unwritten μ' e' ∧ (Value e' → e'.Ok R ∧ SoundM R T0 μ')
  | 0, k, iv, T, μ, a, S, A, dcs, ha, hys, hdl, hkr, hev, hfill, hfr, hTys, hTa,
      hTxs, hfc, hbase, hbd, hsnd, hok, ht => by
    intro m μ' e' hm h'
    have hi : iv = ev := hev ▸ (show iv = iv + Int64.ofNat 0 from (Int64.add_zero iv).symm)
    clear hev
    have hseg : Steps μ (.app showSARangeFn (.loc a)) μ (.loc ys) := by
      apply Steps.step showSARangeFn_call
      stps
      exact .refl
    rcases StepsN.past hseg h' with ⟨μ2, e2, hst⟩ | ⟨m', _, h2⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    · obtain ⟨rfl, rfl⟩ := h2.of_value .loc
      have hid : k = dcs.length := by omega
      subst hid
      exact ⟨fun hq => Value.loc.no_fault hq, fun _ => ⟨trivial, hsnd.done hys hfill.written⟩⟩
  | r + 1, k, iv, T, μ, a, S, A, dcs, ha, hys, hdl, hkr, hev, hfill, hfr, hTys,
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
    obtain ⟨xs, scs, rfl, hxs⟩ := showSARange_src hok ht hxvv ha
    have hTxs : ¬ T xs := hTxs
    have hsw : Written scs := cellsOk_written _ (hsnd.ok_of hxs
      (fun h => h.elim (fun h => hTxs (hbase _ h)) (fun e => hTxs (e ▸ hTys))))
    by_cases hin : 0 ≤ iv.toInt ∧ iv.toInt.toNat < scs.length
    case neg =>
      have hrun : ∃ ef, Steps μ (.app showSARangeFn (.loc a)) μ ef ∧ Fault .error μ ef := by
        refine ⟨?_, ?run, ?flt⟩
        case run =>
          apply Steps.step showSARangeFn_call
          stps
          exact .refl
        case flt =>
          exact .let_ (.asetV .loc .lit (.appR hfv (.argConsL
            (Fault.freadIndex (k := .checked) hxs (by omega)))))
      obtain ⟨ef, hrun, hq⟩ := hrun
      exact fills_of_run hrun (.inr ⟨.error, hq, by simp⟩) μ' e' h'.steps
    case pos =>
    obtain ⟨hi0, hil⟩ := hin
    obtain ⟨x, hcell⟩ := hsw _ hil
    have hxok : x.Ok R := cellsOk_nth _ _ _ (hsnd.ok_of hxs
      (fun h => h.elim (fun h => hTxs (hbase _ h)) (fun e => hTxs (e ▸ hTys)))) hcell
    obtain ⟨hxv, _, _⟩ := hok.farrCell hxs hcell
    have hxc : x.Clean T := (hfr.clean xs _ hTxs hxs : CellsClean T scs) x (nth?_mem _ _ _ hcell)
    -- up to the call of `f`
    have hseg1 : Steps μ (.app showSARangeFn (.loc a))
        (μ ++ [Obj.record [] []] ++ [Obj.record [".f0"] [some x]])
        (showSAAt ys (Int64.ofNat k) a (.app f (.loc (μ ++ [Obj.record [] []]).length))) := by
      apply Steps.step showSARangeFn_call
      stps
      exact .refl
    obtain ⟨hfr1, hnar, _⟩ := Framed.append hfr (o := .record [] []) CellsClean.nil
    obtain ⟨hfrc, hnarg, _⟩ := Framed.append hfr1 (o := .record [".f0"] [some x])
      (CellsClean.cons_some hxc .nil)
    have hclean : (Term.app f (.loc (μ ++ [Obj.record [] []]).length)).Clean T := ⟨hfc, hnarg⟩
    obtain ⟨S1, hok1, ht1⟩ := hseg1.preserves hok ht
    have EC := (EvalCtx.let_ (showSARest a)).comp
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
      have hlenv := hcb.length_le hok1 (EC.typed ht1).choose_spec
      simp only [List.length_append, List.length_cons, List.length_nil] at hlenv
      have hxlt := nth?_lt _ _ _ hxs
      obtain ⟨μ1, w', hext, hwr⟩ := write_blank hokv htv hw hysv hk0 hblank
      have hsv0 : SoundM R (Marked T0 ys) μv := hsv.restore hsc hsub heq
      have hs1 : SoundM R (Marked T0 ys)
          (setCell μ1 ys (Int64.ofNat k).toInt.toNat (some w')) :=
        aset_step_sound hw hwr hsv0 hwok
      have hseg2 : ∃ μ2 a2, Steps μv (showSAAt ys (Int64.ofNat k) a w) μ2
            (.app showSARangeFn (.loc a2)) ∧
          nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5"]
            [some f, some (.loc xs), some (.lit (.long (iv + 1))), some (.lit (.long ev)),
              some (.loc ys), some (.lit (.long (Int64.ofNat k + 1)))]) ∧
          nth? μ2 ys = some (.array (setNth dcs (Int64.ofNat k).toInt.toNat (some w'))) ∧
          Ext (setCell μ1 ys (Int64.ofNat k).toInt.toNat (some w')) μ2 ∧
          μv.length ≤ a2 ∧ a2 < μ2.length ∧ SoundM R (Marked T0 ys) μ2 := by
        refine ⟨?store2, ?args2, ?run2, ?g1, ?g2, ?g4, ?g5, ?g6, ?g7⟩
        case run2 =>
          apply Steps.step hwr
          unfold showSARest
          stps
          exact .refl
        case g1 => sto
        case g2 => sto
        case g4 => grows
        case g5 =>
          have := hext.length_le
          simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
          omega
        case g6 =>
          simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
          omega
        case g7 => snd
      obtain ⟨μ2, a2, hseg2, ha2, hys2, hext2, hale, halt, hs2⟩ := hseg2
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
      refine showSARange_fillsOwn hR hrec hfv hfok .loc hN r (k + 1) (iv + 1) _ μ2 a2 S2 A
        (setNth dcs (Int64.ofNat k).toInt.toNat (some w')) ha2 hys2
        (by rw [length_setNth]; exact hdl) (by omega) hev' ?_ hfr2 (.inl hTys)
        (.inr ⟨hale, halt⟩) ?_
        (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl))
        (fun l h => .inl (hbase l h)) ?_ hs2 hok2 ht2 m2 μ' e' (by omega) h2
      · rw [hkn]; exact hfill.set (by omega) w'
      · exact fun h => h.elim hTxs (fun h => by have := h.1; omega)
      · intro l h
        rcases h with h | h
        · have := hsv.2 l h
          omega
        · exact h.2
set_option maxHeartbeats 4000000 in
/--
`showSAElems(f, xs, i, e)` fills what it allocates, whatever it is handed:
given that every function of the registry does on shorter runs, which is what
is known of the runs of `f`. Its array has a cell for each step from `i` to
`e`; where `e` is before `i` there is none to make and `newArray` stops the
run with an error.
-/
theorem showSAElems_FillsOwnRec (hR : ClosedFns R) : FillsOwnRec R showSAElemsFn := by
  intro NN hrec T μ v S A hμ hfr _ hcl hv hok ht m μ' e' hm h'
  cases ht with
  | app hf ha =>
    haveI : Closed v := ha.closedTm
    have hp : ∃ A0 A1, HasType S [] (.proj v ".f0") A0 ∧ HasType S [] (.proj v ".f1") A1 ∧
        HasType S [] (.proj v ".f2") (.prim .long) ∧
        HasType S [] (.proj v ".f3") (.prim .long) := by
      have hf' := hf
      unfold showSAElemsFn at hf'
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
                    | anew hsub =>
                      cases hsub with
                      | op2 hsig h3 h2 =>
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
                                cases h2 with
                                | proj hv2 hf2 =>
                                  cases hv2 with
                                  | var hl2 =>
                                    cases hl2
                                    cases h3 with
                                    | proj hv3 hf3 =>
                                      cases hv3 with
                                      | var hl3 =>
                                        cases hl3
                                        exact ⟨_, _, .proj ha hf0, .proj ha hf1, .proj ha hf2,
                                          .proj ha hf3⟩
    obtain ⟨A0, A1, hp0, hp1, hp2, hp3⟩ := hp
    obtain ⟨b, j, ls, cs0, k0, f, hr, hb, hi0, hc0, hfv, _⟩ := proj_reads hok hv hp0 hμ
    obtain ⟨b1, j1, ls1, cs1, k1, xv, hr1, hb1, hi1, hc1, hxv, _⟩ := proj_reads hok hv hp1 hμ
    obtain ⟨b2, j2, ls2, cs2, k2, x2, hr2, hb2, hi2, hc2, hx2v, S2, _, hx2t⟩ :=
      proj_reads hok hv hp2 hμ
    obtain ⟨b3, j3, ls3, cs3, k3, x3, hr3, hb3, hi3, hc3, hx3v, S3, _, hx3t⟩ :=
      proj_reads hok hv hp3 hμ
    obtain ⟨rfl, rfl⟩ := hr.same hr1
    obtain ⟨rfl, rfl⟩ := hr.same hr2
    obtain ⟨rfl, rfl⟩ := hr.same hr3
    rw [hb] at hb1 hb2 hb3
    cases hb1
    cases hb2
    cases hb3
    obtain ⟨iv, rfl⟩ := canon_long hx2v hx2t
    obtain ⟨ev, rfl⟩ := canon_long hx3v hx3t
    have hbT : ¬ T b := hr.clean hcl
    have hrec0 := hμ.ok_rec hb (fun _ h => by cases h)
    have hfok : f.Ok R := cellsOk_nth _ _ _ hrec0 hc0
    have hxok : xv.Ok R := cellsOk_nth _ _ _ hrec0 hc1
    have hcc : CellsClean T cs0 := hfr.clean b _ hbT hb
    have hcl0 : CellsClean (fun l => μ.length ≤ l) cs0 := hok.closed hb
    cases h' with
    | refl =>
      exact ⟨fun hq => hq.no_step (showSAElemsFn_callv hv), fun hv' => by cases hv'⟩
    | @step m0 _ _ _ _ _ _ hs0 rest =>
      obtain ⟨rfl, rfl⟩ := (showSAElemsFn_callv hv).det hs0
      by_cases hn : 0 ≤ (ev - iv).toInt
      · have hN63 : (ev - iv).toInt.toNat < 2 ^ 63 := by
          have := Int64.toInt_lt (ev - iv); omega
        have hseg : ∃ μ2 a2 ys, Steps μ (showSAStart v) μ2 (.app showSARangeFn (.loc a2)) ∧
            nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5"]
              [some f, some xv, some (.lit (.long iv)), some (.lit (.long ev)),
                some (.loc ys), some (.lit (.long (Int64.ofNat 0)))]) ∧
            nth? μ2 ys = some (.array (List.replicate (ev - iv).toInt.toNat none)) ∧
            (∀ l, l < μ.length → nth? μ2 l = nth? μ l) ∧ μ.length ≤ ys ∧ ys < a2 ∧
            a2 < μ2.length ∧ SoundM R (Marked T ys) μ2 := by
          refine ⟨?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩
          rotate_left 3
          · stps
            exact .refl
          · sto
          · sto
          · exact fun l hl => Ext.nth_eq (by grows) hl
          · first
              | (simp only [List.length_append, List.length_cons, List.length_nil]; omega)
              | omega
          · first
              | (simp only [List.length_append, List.length_cons, List.length_nil]; omega)
              | omega
          · first
              | (simp only [List.length_append, List.length_cons, List.length_nil]; omega)
              | omega
          · snd
        obtain ⟨μ2, a2, ys, hseg, ha2, hys2, hsame, hylo, hya, hhi, hs2⟩ := hseg
        obtain ⟨S2, hok2, ht2⟩ :=
          (Steps.step (showSAElemsFn_callv hv) hseg).preserves hok (.app hf ha)
        have hfr2 := Framed.mark (μ2 := μ2) hfr hok (by omega) (fun l hl _ => hsame l hl)
        rcases StepsN.past hseg rest with ⟨μ3, e3, hst⟩ | ⟨m2, hm2, h2'⟩
        · exact ⟨fun hq => hq.no_step hst, fun hv' => (hv'.no_step hst).elim⟩
        exact showSARange_fillsOwn hR hrec hfv hfok hxv hN63
          (ev - iv).toInt.toNat 0 iv _ μ2 a2 S2 A
          (List.replicate (ev - iv).toInt.toNat none)
          ha2 hys2 (by rw [List.length_replicate]) (by omega)
          (by rw [int64_eq_ofNat _ hn]; exact int64_add_sub iv ev)
          (FilledTo.new _) hfr2 (.inr ⟨hylo, by omega⟩)
          (.inr ⟨by omega, hhi⟩)
          (Term.Clean.or xv (hcc xv (nth?_mem _ _ _ hc1))
            (Term.Clean.mono (fun _ h => h.1) xv (hcl0 xv (nth?_mem _ _ _ hc1))))
          (Term.Clean.or f (hcc f (nth?_mem _ _ _ hc0))
            (Term.Clean.mono (fun _ h => h.1) f (hcl0 f (nth?_mem _ _ _ hc0))))
          (fun l h => .inl h)
          (fun l h => h.elim (fun h => by have := hμ.2 l h; omega) (fun h => h.2))
          hs2 hok2 ht2 m2 μ' e' (by omega) h2'
      · have hrun : ∃ μf ef, Steps μ (showSAStart v) μf ef ∧ Fault .error μf ef := by
          refine ⟨?_, ?_, ?_, ?_⟩
          rotate_left 2
          · stps
            exact .refl
          · exact .appR .fixfn (.argConsR hfv (.argConsR hxv (.argConsR .lit
              (.argConsR .lit (.argConsL (.newNegative (by omega)))))))
        obtain ⟨μf, ef, hrun, hq⟩ := hrun
        exact fills_of_run hrun (.inr ⟨.error, hq, by simp⟩) μ' e' rest.steps


/-! ## `fixedCAStr` -/

def fixedCAToStrFn : Term :=
  .fixfn (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f1") (.proj (.var 0) ".f2"))
    (.proj (.var 0) ".f3")
    (.ite (.op2 (.cmp .eq .char) (.fidx .checked (.proj (.var 0) ".f0") (.proj (.var 0) ".f1"))
        (.lit (.char 0)))
      (.let_ (.acut (.proj (.var 0) ".f3") (.proj (.var 0) ".f4")) (.proj (.var 1) ".f3"))
      (.let_ (.aset .checked (.proj (.var 0) ".f3") (.proj (.var 0) ".f4")
          (.fidx .checked (.proj (.var 0) ".f0") (.proj (.var 0) ".f1")))
        (.app (.var 2)
          (.argCons ".f0" (.proj (.var 1) ".f0")
            (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.var 1) ".f1") (.lit (.long 1)))
              (.argCons ".f2" (.proj (.var 1) ".f2")
                (.argCons ".f3" (.proj (.var 1) ".f3")
                  (.argCons ".f4"
                    (.op2 (.arith .add .long) (.proj (.var 1) ".f4") (.lit (.long 1)))
                    .recNil)))))))))

@[unfolds] theorem fixedCAToStrFn_subst (σ : Nat → Term) :
    fixedCAToStrFn.subst σ = fixedCAToStrFn := rfl

@[unfolds] theorem fixedCAToStrFn_rename (ξ : Nat → Nat) :
    fixedCAToStrFn.rename ξ = fixedCAToStrFn := rfl

theorem fixedCAToStrFn_call {μ : Store} {a : Nat} : Step μ (.app fixedCAToStrFn (.loc a)) μ
  (.ite (.op2 (.cmp .eq .long) (.proj (.loc a) ".f1") (.proj (.loc a) ".f2"))
    (.proj (.loc a) ".f3")
    (.ite (.op2 (.cmp .eq .char) (.fidx .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f1"))
        (.lit (.char 0)))
      (.let_ (.acut (.proj (.loc a) ".f3") (.proj (.loc a) ".f4")) (.proj (.loc a) ".f3"))
      (.let_ (.aset .checked (.proj (.loc a) ".f3") (.proj (.loc a) ".f4")
          (.fidx .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f1")))
        (.app fixedCAToStrFn
          (.argCons ".f0" (.proj (.loc a) ".f0")
            (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.loc a) ".f1") (.lit (.long 1)))
              (.argCons ".f2" (.proj (.loc a) ".f2")
                (.argCons ".f3" (.proj (.loc a) ".f3")
                  (.argCons ".f4"
                    (.op2 (.arith .add .long) (.proj (.loc a) ".f4") (.lit (.long 1)))
                    .recNil))))))))) :=
  Step.betaFix .loc

def fixedCAStrFn : Term :=
  .fixfn (.app fixedCAToStrFn
    (.argCons ".f0" (.proj (.var 0) ".f0")
      (.argCons ".f1" (.proj (.var 0) ".f1")
        (.argCons ".f2" (.proj (.var 0) ".f2")
          (.argCons ".f3" (.anew (.op2 (.arith .sub .long) (.proj (.var 0) ".f2")
              (.proj (.var 0) ".f1")))
            (.argCons ".f4" (.lit (.long 0))
              .recNil))))))

@[unfolds] theorem fixedCAStrFn_subst (σ : Nat → Term) : fixedCAStrFn.subst σ = fixedCAStrFn :=
  rfl

@[unfolds] theorem fixedCAStrFn_rename (ξ : Nat → Nat) :
    fixedCAStrFn.rename ξ = fixedCAStrFn := rfl

/-- `fixedCAStr`'s own code, called on `v`. -/
abbrev fixedCAStart (v : Term) : Term :=
  .app fixedCAToStrFn
    (.argCons ".f0" (.proj v ".f0")
      (.argCons ".f1" (.proj v ".f1")
        (.argCons ".f2" (.proj v ".f2")
          (.argCons ".f3" (.anew (.op2 (.arith .sub .long) (.proj v ".f2") (.proj v ".f1")))
            (.argCons ".f4" (.lit (.long 0))
              .recNil)))))

theorem fixedCAStrFn_callv {μ : Store} {v : Term} (hv : Value v) [Closed v] :
    Step μ (.app fixedCAStrFn v) μ (fixedCAStart v) := by
  have h : Step μ (.app fixedCAStrFn v) μ _ := Step.betaFix hv
  simp only [unfolds] at h
  exact h

/-- Each written cell is a `char`. -/
def CharCells (ccs : Cells) : Prop :=
  ∀ m v, nth? ccs m = some (some v) → ∃ c, v = .lit (.char c)

/-- A value of a type of fixed-length arrays of `char` is the address of one. -/
theorem farr_chars {S : Ctx} {μ : Store} {x : Term} {n : Nat} (hok : StoreOk S μ) (hx : Value x)
    (ht : HasType S [] x (.farr (.prim .char) n)) :
    ∃ (xs : Nat) (ccs : Cells), x = .loc xs ∧ nth? μ xs = some (.farray ccs) ∧ CharCells ccs := by
  obtain ⟨xs, rfl, hl⟩ := canon_farr hx ht
  obtain ⟨ccs, hcs, _, hcells⟩ := hok.farr hl
  refine ⟨xs, ccs, rfl, hcs, fun m y hy => ?_⟩
  obtain ⟨hyv, hyt⟩ := hcells.all_typed (fun _ h => List.eq_of_mem_replicate h) hy
  obtain ⟨c, rfl, hc⟩ := canon_prim hyv hyt
  cases c <;> first | exact ⟨_, rfl⟩ | cases hc

/-- The loop has a type only where it reads `char`s and its ends are `long`s. -/
theorem fixedCAToStr_arg {S Γ : Ctx} {A B C D E G : Ty}
    (h : HasType S Γ fixedCAToStrFn (.fn (.record (.rowCons ".f0" A (.rowCons ".f1" B
      (.rowCons ".f2" C (.rowCons ".f3" D (.rowCons ".f4" E .rowNil)))))) G)) :
    (∃ n, A = .farr (.prim .char) n) ∧ B = .prim .long ∧ C = .prim .long := by
  unfold fixedCAToStrFn at h
  cases h with
  | fixfn hb =>
    cases hb with
    | ite hc _ he =>
      cases hc with
      | op2 hsig h1 h2 =>
        cases hsig
        cases h1 with
        | proj hv1 hf1 =>
          cases hv1 with
          | var hl1 =>
            cases hl1
            cases h2 with
            | proj hv2 hf2 =>
              cases hv2 with
              | var hl2 =>
                cases hl2
                cases he with
                | ite hc2 _ _ =>
                  cases hc2 with
                  | op2 hsig2 hx _ =>
                    cases hsig2
                    cases hx with
                    | fidx hxa _ =>
                      cases hxa with
                      | proj hv0 hf0 =>
                        cases hv0 with
                        | var hl0 =>
                          cases hl0
                          simp [Ty.field?] at hf0 hf1 hf2
                          exact ⟨⟨_, hf0⟩, hf1, hf2⟩

/-- A cell of the array at `r` written with a constant. -/
theorem Tr.writeLit {r : Nat} {μ : Store} {k : Nat} {c : Const} :
    Tr R r μ (setCell μ r k (some (.lit c))) :=
  ⟨fun _ h => h.setCell ⟨trivial, trivial⟩, fun h => h.setCell rfl,
    fun l hl => by rw [nth?_setCell_ne (Nat.ne_of_lt hl)],
    by rw [length_setCell]; exact Nat.le_refl _⟩

set_option maxHeartbeats 4000000 in
/--
`fixedCAToStr(cs, i, e, r, k)`, where `r` is the array being filled, its cells
below `k` are written and nothing is written to the rest, and it has as many
cells left as there are steps from `i` to `e`: it runs to `r` with every cell
written, either at `e` with all of them or at a `'\0'` with the array made
its first `k` cells, or to an error, or to a read of a cell of `cs` that was
not written. Nothing below `r` in the store is changed.
-/
theorem fixedCAToStr_runs {r cs N : Nat} {ccs : Cells} {ev : Int64}
    (hcl : cs < r) (hch : CharCells ccs) (hN : N < 2 ^ 63) :
    ∀ (n k : Nat) (iv : Int64) (μ : Store) (a : Nat) (dcs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
        [some (.loc cs), some (.lit (.long iv)), some (.lit (.long ev)), some (.loc r),
          some (.lit (.long (Int64.ofNat k)))]) →
      nth? μ cs = some (.farray ccs) → nth? μ r = some (.array dcs) → dcs.length = N →
      k + n = N → iv + Int64.ofNat n = ev → FilledTo k dcs → r ≤ μ.length →
      Reaches μ (.app fixedCAToStrFn (.loc a)) (fun μ' e' =>
        (e' = .loc r ∧ (∃ dcs', nth? μ' r = some (.array dcs') ∧ Written dcs') ∧ Tr R r μ μ') ∨
        Fault .error μ' e' ∨ (Fault .unwritten μ' e' ∧ ¬ Written ccs))
  | 0, k, iv, μ, a, dcs, ha, hcs, hr, hdl, hkn, hev, hf, hrl => by
    have hi : iv = ev := hev ▸ (show iv = iv + Int64.ofNat 0 from (Int64.add_zero iv).symm)
    clear hev
    subst hi
    have hid : k = dcs.length := by omega
    subst hid
    apply Reaches.step fixedCAToStrFn_call
    adv
    exact Reaches.done (.inl ⟨rfl, ⟨_, hr, hf.written⟩, Tr.refl _⟩)
  | n + 1, k, iv, μ, a, dcs, ha, hcs, hr, hdl, hkn, hev, hf, hrl => by
    have hk63 : k < 2 ^ 63 := by omega
    obtain ⟨hk0, hkt⟩ := int64_ofNat_toInt hk63
    have hne : ¬ iv = ev := by
      intro h
      have h0 : Int64.ofNat (n + 1) = Int64.ofNat 0 := int64_add_self (h.trans hev.symm)
      have := int64_ofNat_inj (j := n + 1) (n := 0) (by omega) (by omega) h0
      omega
    have hev' : (iv + 1) + Int64.ofNat n = ev := by rw [int64_succ_add]; exact hev
    clear hev
    have hblank : nth? dcs (Int64.ofNat k).toInt.toNat = some none := by
      rw [hkt]; exact hf.2 k (Nat.le_refl _) (by omega)
    have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
    have hcr : cs ≠ r := Nat.ne_of_lt hcl
    apply Reaches.step fixedCAToStrFn_call
    by_cases hin : 0 ≤ iv.toInt ∧ iv.toInt.toNat < ccs.length
    case neg =>
      adv
      exact Reaches.done (.inr (.inl (.ite (.op2L
        (Fault.freadIndex (k := .checked) hcs (by omega))))))
    obtain ⟨hi0, hil⟩ := hin
    obtain ⟨c, hcell⟩ := nth?_of_lt ccs _ hil
    cases c with
    | none =>
      adv
      refine Reaches.done (.inr (.inr ⟨.ite (.op2L (Fault.freadUnwritten hcs hi0 hcell)),
        fun hW => ?_⟩))
      obtain ⟨v, hv⟩ := hW _ hil
      rw [hcell] at hv
      cases hv
    | some x =>
      obtain ⟨c, rfl⟩ := hch _ x hcell
      by_cases hz : c = 0
      · -- a `'\0'`: the array is made what was written
        subst hz
        have hkl : (Int64.ofNat k).toInt.toNat ≤ dcs.length := by omega
        have hW : Written (dcs.take (Int64.ofNat k).toInt.toNat) := by
          rw [hkt]; exact hf.take (by omega)
        have ha' : nth? (setNth μ r (.array (dcs.take (Int64.ofNat k).toInt.toNat))) a =
            some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
              [some (.loc cs), some (.lit (.long iv)), some (.lit (.long ev)), some (.loc r),
                some (.lit (.long (Int64.ofNat k)))]) := by
          rw [nth?_setNth_ne μ r a _ har]; exact ha
        adv
        apply Reaches.step (.let_ (.cut hr hk0 hkl))
        adv
        exact Reaches.done (.inl ⟨rfl, ⟨_, nth?_setNth_eq _ _ _ (nth?_lt _ _ _ hr), hW⟩,
          Tr.cut hr _⟩)
      · -- `r[k] <- cs[i]`, and the next
        have hwr : Tr R r μ (setCell μ r (Int64.ofNat k).toInt.toNat (some (.lit (.char c)))) :=
          Tr.writeLit
        adv
        refine (fixedCAToStr_runs hcl hch hN n (k + 1) (iv + 1) _ _
          (setNth dcs (Int64.ofNat k).toInt.toNat (some (.lit (.char c)))) ?ha ?hc ?hr ?hlen
          (by omega) hev' ?hf ?hrl).imp ?post
        case ha => rw [int64_ofNat_succ']; sto
        case hc => sto
        case hr => sto
        case hlen => rw [length_setNth]; exact hdl
        case hf => rw [hkt]; exact hf.set (by omega) _
        case hrl => exact Nat.le_trans hrl (by trs : Tr R r μ _).2.2.2
        case post =>
          intro μ' e' hq
          rcases hq with ⟨h1, h2, h3⟩ | hq | hq
          · exact .inl ⟨h1, h2, (by trs : Tr R r μ _).trans h3⟩
          · exact .inr (.inl hq)
          · exact .inr (.inr hq)

set_option maxHeartbeats 4000000 in
/--
`fixedCAStr(cs, i, e)`, where it has a type: it runs to a new array with
every cell written, to an error, or to a read of what was not written, and
that only from a store where not everything its argument reaches is written.
Where it comes to the array, nothing that was in the store is changed. The
ends are any two numbers: an `e` before `i` is an error, and so is an `i`
that is not a place in `cs` unless it is `e`.
-/
theorem fixedCAStr_reaches {S : Ctx} {μ : Store} {v : Term} {A : Ty} (hok : StoreOk S μ)
    (hv : Value v) (ht : HasType S [] (.app fixedCAStrFn v) A) :
    ∃ μf ef, Steps μ (.app fixedCAStrFn v) μf ef ∧
      ((∃ a, ef = .loc a ∧
          (∀ T, SoundM R T μ → SoundM R T μf) ∧ (StoreCutOk R μ → StoreCutOk R μf) ∧
          (∀ l, l < μ.length → nth? μf l = nth? μ l)) ∨
        Fault .error μf ef ∨
        (Fault .unwritten μf ef ∧ ∀ T, SoundM R T μ → Framed T μ → v.Clean T → False)) := by
  have ht0 := ht
  cases ht with
  | app hf ha =>
    haveI : Closed v := ha.closedTm
    obtain ⟨n, hp0, hp1, hp2⟩ : ∃ n, HasType S [] (.proj v ".f0") (.farr (.prim .char) n) ∧
        HasType S [] (.proj v ".f1") (.prim .long) ∧
        HasType S [] (.proj v ".f2") (.prim .long) := by
      have hf' := hf
      unfold fixedCAStrFn at hf'
      cases hf' with
      | fixfn hbody =>
        cases hbody with
        | app hstep harg =>
          cases harg with
          | argCons h0 hr1 =>
            cases hr1 with
            | argCons h1 hr2 =>
              cases hr2 with
              | argCons h2 hr3 =>
                cases hr3 with
                | argCons _ hr4 =>
                  cases hr4 with
                  | argCons _ hnil =>
                    cases hnil
                    obtain ⟨⟨n, rfl⟩, rfl, rfl⟩ := fixedCAToStr_arg hstep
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
                            cases h2 with
                            | proj hvar2 hfld2 =>
                              cases hvar2 with
                              | var hl2 =>
                                cases hl2
                                exact ⟨n, .proj ha hfld0, .proj ha hfld1, .proj ha hfld2⟩
    obtain ⟨b, j, ls, cs0, k0, hr, hb, hi0, hc0⟩ := proj_shape hok hv hp0
    obtain ⟨b1, j1, ls1, cs1, k1, hr1, hb1, hi1, hc1⟩ := proj_shape hok hv hp1
    obtain ⟨b2, j2, ls2, cs2, k2, hr2, hb2, hi2, hc2⟩ := proj_shape hok hv hp2
    obtain ⟨rfl, rfl⟩ := hr.same hr1
    obtain ⟨rfl, rfl⟩ := hr.same hr2
    rw [hb] at hb1 hb2
    cases hb1
    cases hb2
    refine (?_ : Reaches μ (.app fixedCAStrFn v) _) S A hok ht0
    apply Reaches.step (fixedCAStrFn_callv hv)
    rcases hc0 with hc0 | ⟨x0, hc0, hx0, S0, hok0, hx0t⟩
    · -- the array to show was not written to the argument
      exact Reaches.done (.inr (.inr ⟨.appR .fixfn (.argConsL
        (Fault.projUnwritten hr hb hi0 hc0)),
        fun T hμ _ _ => cellsOk_no_blank _ _ (hμ.ok_rec hb (fun _ h => by cases h)) hc0⟩))
    obtain ⟨cs, ccs, rfl, hcs, hch⟩ := farr_chars hok0 hx0 hx0t
    rcases hc1 with hc1 | ⟨x1, hc1, hx1, S1, hok1, hx1t⟩
    · -- the first place was not written to the argument
      adv
      exact Reaches.done (.inr (.inr ⟨.appR .fixfn (.argConsR .loc (.argConsL
        (Fault.projUnwritten hr hb hi1 hc1))),
        fun T hμ _ _ => cellsOk_no_blank _ _ (hμ.ok_rec hb (fun _ h => by cases h)) hc1⟩))
    obtain ⟨iv, rfl⟩ := canon_long hx1 hx1t
    rcases hc2 with hc2 | ⟨x2, hc2, hx2, S2, hok2, hx2t⟩
    · -- the end was not written to the argument
      adv
      exact Reaches.done (.inr (.inr ⟨.appR .fixfn (.argConsR .loc (.argConsR .lit (.argConsL
        (Fault.projUnwritten hr hb hi2 hc2)))),
        fun T hμ _ _ => cellsOk_no_blank _ _ (hμ.ok_rec hb (fun _ h => by cases h)) hc2⟩))
    obtain ⟨ev, rfl⟩ := canon_long hx2 hx2t
    by_cases hn : 0 ≤ (ev - iv).toInt
    case neg =>
      adv
      exact Reaches.done (.inr (.inl (.appR .fixfn (.argConsR .loc (.argConsR .lit
        (.argConsR .lit (.argConsL (.newNegative (by omega)))))))))
    have hN63 : (ev - iv).toInt.toNat < 2 ^ 63 := by
      have := Int64.toInt_lt (ev - iv); omega
    have hcl : cs < μ.length := nth?_lt _ _ _ hcs
    adv
    refine (fixedCAToStr_runs (R := R) (r := μ.length) (cs := cs) (ccs := ccs)
      (N := (ev - iv).toInt.toNat) (ev := ev) hcl hch hN63 (ev - iv).toInt.toNat 0 iv _ _
      (List.replicate (ev - iv).toInt.toNat none) ?ha ?hc ?hr ?hlen (by omega) ?hev ?hf
      ?hrl).imp ?post
    case ha => sto
    case hc => sto
    case hr => sto
    case hlen => rw [List.length_replicate]
    case hev => rw [int64_eq_ofNat _ hn]; exact int64_add_sub iv ev
    case hf => exact FilledTo.new _
    case hrl => exact (by grows : Ext μ _).length_le
    case post =>
      intro μ' e' hq
      rcases hq with ⟨rfl, ⟨dcs', hr', hw'⟩, htr⟩ | hq | ⟨hq, hnw⟩
      · exact .inl ⟨_, rfl, fun T hμ => (htr.1 (Marked T μ.length) (by snd)).done hr' hw',
          fun hc => htr.2.1 (by cok),
          fun l hl => (htr.2.2.1 l hl).trans ((by grows : Ext μ _).nth_eq hl)⟩
      · exact .inr (.inl hq)
      · refine .inr (.inr ⟨hq, fun T hμ hfr hcl' => hnw ?_⟩)
        have hnT : ¬ T cs := hfr.clean b _ (hr.clean hcl') hb _ (nth?_mem _ _ _ hc0)
        exact cellsOk_written _ (hμ.ok_of hcs hnT)

/-- `fixedCAStr` fills what it allocates. -/
theorem fixedCAStr_FillsOwn : FillsOwn R fixedCAStrFn := by
  intro T μ v S A hμ hfr _ hcl hv hok ht
  obtain ⟨μf, ef, hrun, hq⟩ := fixedCAStr_reaches (R := R) hok hv ht
  rcases hq with ⟨a, rfl, hs, _, _⟩ | hq | ⟨_, hno⟩
  · exact fills_of_run hrun (.inl ⟨.loc, trivial, hs T hμ⟩)
  · exact fills_of_run hrun (.inr ⟨_, hq, fun e => by cases e⟩)
  · exact (hno T hμ hfr hcl).elim

/--
`fixedCAStr` leaves every array that was in the store as long as it was: the
array whose length it sets is the one it made.
-/
theorem fixedCAStr_Keeps : Keeps R fixedCAStrFn := by
  intro μ v S A hμ _ hv hok ht μ' w hs hw
  obtain ⟨μf, ef, hrun, hq⟩ := fixedCAStr_reaches (R := R) hok hv ht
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
`fixedCAStr` is never about to go outside an array: its run from a call is the one
that `fixedCAStr_reaches` follows, to the new array, an error, or a read of what was
not written, and the length it sets is no more than the array it made holds.
-/
theorem fixedCAStr_InBounds : InBounds R fixedCAStrFn :=
  inBounds_of_reaches (fun μ v S A hok hv ht => by
    obtain ⟨μf, ef, hrun, hq⟩ := fixedCAStr_reaches (R := R) hok hv ht
    refine ⟨μf, ef, hrun, ?_⟩
    rcases hq with ⟨_, rfl, _⟩ | hq | ⟨hq, _⟩
    · exact .inl .loc
    · exact .inr (.inl hq)
    · exact .inr (.inr hq))

end HobbesCore
