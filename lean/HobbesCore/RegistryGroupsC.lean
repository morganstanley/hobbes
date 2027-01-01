/-
`foldGroupsC`: `foldGroups` with a closure for the function that gives an
element's key, as `countByC`, `groupByC` and `partitionC` call it.

    foldGroupsCInt gby f xs i z gs ge =
      if (i == length(xs)) then do { unsafeSetLength(gs, ge); return gs }
      else
        let x = xs[i]; g = apply(gby, x); j = lowerBoundFi(gs, .0, g, 0L, ge) in
          ... (as `foldGroupsInt` from here)
    foldGroupsC gby f xs z = foldGroupsCInt(gby, f, xs, 0L, z, newArray(length(xs)), 0L)

A turn differs from one of `foldGroups` in how the key is come by, and the
rest of the turn is the proof of `HobbesCore/RegistryGroups.lean`
(`fg_keyed`), which is of either loop. The key is what `apply` answers; that
is a call of code of the registry's kind with the closure and the element,
and what is known of it is what is known of a call of a function the loop
was handed.
-/
import HobbesCore.InBounds
import HobbesCore.RegistryGroups

namespace HobbesCore

variable {R : Term → Prop} {r : Nat} {K : Prim}

def foldGroupsCInt (K : Prim) : Term :=
  (.fixfn (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f3") (.alen (.proj (.var 0) ".f2"))) (.let_ (.acut (.proj (.var 0) ".f5") (.proj (.var 0) ".f6")) (.proj (.var 1) ".f5")) (.let_ (.aidx .checked (.proj (.var 0) ".f2") (.proj (.var 0) ".f3")) (.let_ (.app applyCFn (.argCons ".f0" (.proj (.var 1) ".f0") (.argCons ".f1" (.var 0) .recNil))) (.let_ (.app (lowerBoundFi K) (.argCons ".f0" (.proj (.var 2) ".f5") (.argCons ".f1" keyLam (.argCons ".f2" (.var 0) (.argCons ".f3" (.lit (.long 0)) (.argCons ".f4" (.proj (.var 2) ".f6") .recNil)))))) (.ite (.op2 (.cmp .eq .long) (.var 0) (.proj (.var 3) ".f6")) (.let_ (.app (.proj (.var 3) ".f1") (.argCons ".f0" (.var 2) (.argCons ".f1" (.proj (.var 3) ".f4") .recNil))) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.var 4) ".f5") (.var 1)) ".f0" (.var 2)) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.var 5) ".f5") (.var 2)) ".f1" (.var 1)) (.app (.var 7) (.argCons ".f0" (.proj (.var 6) ".f0") (.argCons ".f1" (.proj (.var 6) ".f1") (.argCons ".f2" (.proj (.var 6) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.var 6) ".f3") (.lit (.long 1))) (.argCons ".f4" (.proj (.var 6) ".f4") (.argCons ".f5" (.proj (.var 6) ".f5") (.argCons ".f6" (.op2 (.arith .add .long) (.proj (.var 6) ".f6") (.lit (.long 1))) .recNil))))))))))) (.ite (.op2 (.cmp .eq K) (.proj (.aidx .checked (.proj (.var 3) ".f5") (.var 0)) ".f0") (.var 1)) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.var 3) ".f5") (.var 0)) ".f1" (.app (.proj (.var 3) ".f1") (.argCons ".f0" (.var 2) (.argCons ".f1" (.proj (.aidx .checked (.proj (.var 3) ".f5") (.var 0)) ".f1") .recNil)))) (.app (.var 5) (.argCons ".f0" (.proj (.var 4) ".f0") (.argCons ".f1" (.proj (.var 4) ".f1") (.argCons ".f2" (.proj (.var 4) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.var 4) ".f3") (.lit (.long 1))) (.argCons ".f4" (.proj (.var 4) ".f4") (.argCons ".f5" (.proj (.var 4) ".f5") (.argCons ".f6" (.proj (.var 4) ".f6") .recNil))))))))) (.let_ (.app (.proj (.var 3) ".f1") (.argCons ".f0" (.var 2) (.argCons ".f1" (.proj (.var 3) ".f4") .recNil))) (.let_ (.app pushDownFromTo (.argCons ".f0" (.proj (.var 4) ".f5") (.argCons ".f1" (.var 1) (.argCons ".f2" (.proj (.var 4) ".f6") .recNil)))) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.var 5) ".f5") (.var 2)) ".f0" (.var 3)) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.var 6) ".f5") (.var 3)) ".f1" (.var 2)) (.app (.var 8) (.argCons ".f0" (.proj (.var 7) ".f0") (.argCons ".f1" (.proj (.var 7) ".f1") (.argCons ".f2" (.proj (.var 7) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.var 7) ".f3") (.lit (.long 1))) (.argCons ".f4" (.proj (.var 7) ".f4") (.argCons ".f5" (.proj (.var 7) ".f5") (.argCons ".f6" (.op2 (.arith .add .long) (.proj (.var 7) ".f6") (.lit (.long 1))) .recNil)))))))))))))))))))

@[unfolds] theorem foldGroupsCInt_subst (σ : Nat → Term) :
    (foldGroupsCInt K).subst σ = foldGroupsCInt K := rfl

@[unfolds] theorem foldGroupsCInt_rename (ξ : Nat → Nat) :
    (foldGroupsCInt K).rename ξ = foldGroupsCInt K := rfl

instance (K : Prim) : Closed (foldGroupsCInt K) := ⟨fun _ => rfl, fun _ => rfl⟩

theorem foldGroupsCInt_call {μ : Store} {a : Nat} : Step μ (.app (foldGroupsCInt K) (.loc a)) μ
    (.ite (.op2 (.cmp .eq .long) (.proj (.loc a) ".f3") (.alen (.proj (.loc a) ".f2"))) (.let_ (.acut (.proj (.loc a) ".f5") (.proj (.loc a) ".f6")) (.proj (.loc a) ".f5")) (.let_ (.aidx .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f3")) (.let_ (.app applyCFn (.argCons ".f0" (.proj (.loc a) ".f0") (.argCons ".f1" (.var 0) .recNil))) (.let_ (.app (lowerBoundFi K) (.argCons ".f0" (.proj (.loc a) ".f5") (.argCons ".f1" keyLam (.argCons ".f2" (.var 0) (.argCons ".f3" (.lit (.long 0)) (.argCons ".f4" (.proj (.loc a) ".f6") .recNil)))))) (.ite (.op2 (.cmp .eq .long) (.var 0) (.proj (.loc a) ".f6")) (.let_ (.app (.proj (.loc a) ".f1") (.argCons ".f0" (.var 2) (.argCons ".f1" (.proj (.loc a) ".f4") .recNil))) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.loc a) ".f5") (.var 1)) ".f0" (.var 2)) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.loc a) ".f5") (.var 2)) ".f1" (.var 1)) (.app (foldGroupsCInt K) (.argCons ".f0" (.proj (.loc a) ".f0") (.argCons ".f1" (.proj (.loc a) ".f1") (.argCons ".f2" (.proj (.loc a) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1))) (.argCons ".f4" (.proj (.loc a) ".f4") (.argCons ".f5" (.proj (.loc a) ".f5") (.argCons ".f6" (.op2 (.arith .add .long) (.proj (.loc a) ".f6") (.lit (.long 1))) .recNil))))))))))) (.ite (.op2 (.cmp .eq K) (.proj (.aidx .checked (.proj (.loc a) ".f5") (.var 0)) ".f0") (.var 1)) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.loc a) ".f5") (.var 0)) ".f1" (.app (.proj (.loc a) ".f1") (.argCons ".f0" (.var 2) (.argCons ".f1" (.proj (.aidx .checked (.proj (.loc a) ".f5") (.var 0)) ".f1") .recNil)))) (.app (foldGroupsCInt K) (.argCons ".f0" (.proj (.loc a) ".f0") (.argCons ".f1" (.proj (.loc a) ".f1") (.argCons ".f2" (.proj (.loc a) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1))) (.argCons ".f4" (.proj (.loc a) ".f4") (.argCons ".f5" (.proj (.loc a) ".f5") (.argCons ".f6" (.proj (.loc a) ".f6") .recNil))))))))) (.let_ (.app (.proj (.loc a) ".f1") (.argCons ".f0" (.var 2) (.argCons ".f1" (.proj (.loc a) ".f4") .recNil))) (.let_ (.app pushDownFromTo (.argCons ".f0" (.proj (.loc a) ".f5") (.argCons ".f1" (.var 1) (.argCons ".f2" (.proj (.loc a) ".f6") .recNil)))) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.loc a) ".f5") (.var 2)) ".f0" (.var 3)) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.loc a) ".f5") (.var 3)) ".f1" (.var 2)) (.app (foldGroupsCInt K) (.argCons ".f0" (.proj (.loc a) ".f0") (.argCons ".f1" (.proj (.loc a) ".f1") (.argCons ".f2" (.proj (.loc a) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1))) (.argCons ".f4" (.proj (.loc a) ".f4") (.argCons ".f5" (.proj (.loc a) ".f5") (.argCons ".f6" (.op2 (.arith .add .long) (.proj (.loc a) ".f6") (.lit (.long 1))) .recNil)))))))))))))))))) :=
  Step.betaFix .loc

/-- `foldGroupsC` at keys of the primitive type `K`. -/
def foldGroupsCG (K : Prim) : Term :=
  (.fixfn (.app (foldGroupsCInt K) (.argCons ".f0" (.proj (.var 0) ".f0") (.argCons ".f1" (.proj (.var 0) ".f1") (.argCons ".f2" (.proj (.var 0) ".f2") (.argCons ".f3" (.lit (.long 0)) (.argCons ".f4" (.proj (.var 0) ".f3") (.argCons ".f5" (.anew (.alen (.proj (.var 0) ".f2"))) (.argCons ".f6" (.lit (.long 0)) .recNil)))))))))

/-- `foldGroupsC` at keys that are `long`. -/
def foldGroupsCFn : Term := foldGroupsCG .long

/-- `foldGroupsC`'s own code, called on `v`. -/
abbrev fgcStart (K : Prim) (v : Term) : Term :=
  (.app (foldGroupsCInt K) (.argCons ".f0" (.proj v ".f0") (.argCons ".f1" (.proj v ".f1") (.argCons ".f2" (.proj v ".f2") (.argCons ".f3" (.lit (.long 0)) (.argCons ".f4" (.proj v ".f3") (.argCons ".f5" (.anew (.alen (.proj v ".f2"))) (.argCons ".f6" (.lit (.long 0)) .recNil))))))))

theorem foldGroupsCFn_callv {μ : Store} {v : Term} (hv : Value v) [Closed v] :
    Step μ (.app (foldGroupsCG K) v) μ (fgcStart K v) := by
  have h : Step μ (.app (foldGroupsCG K) v) μ _ := Step.betaFix hv
  simp only [unfolds] at h
  exact h

variable {gby f : Term} {NN : Nat} {Base : Nat → Prop} {μ0 : Store} {V : Term → Prop}
  {P : Store → Prop} {Q : Store → Term → Prop}

/-- The last turn: the array's length is set to the number of groups. -/
theorem fgc_end {gk : Term} (spec : FgSpec R r gk f NN Base μ0 V P Q) {z : Term} {xs i ge a m : Nat}
    {μ : Store} {S : Ctx} {A : Ty} {scs dcs : Cells}
    (ha : nth? μ a = some (fgRec gby f xs i z r ge)) (hxs : nth? μ xs = some (.array scs))
    (hr : nth? μ r = some (.array dcs)) (hend : i = scs.length) (hge : ge ≤ dcs.length)
    (hf : FilledTo ge dcs) (hP : P μ) (hK : KeptBelow r μ0 μ) (hok : StoreOk S μ)
    (ht : HasType S [] (.app (foldGroupsCInt K) (.loc a)) A) :
    Good Q m μ (.app (foldGroupsCInt K) (.loc a)) := by
  have hd63 := hok.arr_lt hr
  have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
  obtain ⟨hg0, hgn⟩ := int64_ofNat_toInt (by omega : ge < 2 ^ 63)
  subst hend
  apply spec.to (μ1 := setNth μ r (.array (dcs.take ge))) (e1 := .loc r) (hok := hok) (ht := ht)
  · have har' : nth? (setNth μ r (.array (dcs.take ge))) a =
        some (fgRec gby f xs scs.length z r ge) := by
      rw [nth?_setNth_ne μ r a _ har]; exact ha
    apply Reaches.step foldGroupsCInt_call
    adv
    apply Reaches.step (.let_ (.cut hr hg0 (by rw [hgn]; omega)))
    rw [hgn]
    adv
    exact Reaches.done ⟨rfl, rfl⟩
  · rintro _ rfl S1 hok1 ht1
    have htr : Tr R r μ (setNth μ r (.array (dcs.take ge))) := Tr.cut hr _
    exact Good.value .loc (spec.final _ _ (spec.g.tr _ _ htr hP)
      (nth?_setNth_eq _ _ _ (nth?_lt _ _ _ hr)) (hf.take hge) (hK.tr htr))

set_option maxHeartbeats 8000000 in
/--
A turn of the loop that is not the last, where the cells of the new array
below `ge` are written and nothing is written to the rest: every run of it
is where the proof says a run should be, given that every run of the loop
from the next turn is.
-/
theorem fgc_turn (spec : FgSpec R r applyCFn f NN Base μ0 V P Q) (hgv : Value gby) (hfv : Value f)
    {z : Term} (hzv : Value z) (hVg : V gby) (hVf : V f) (hVz : V z) {xs : Nat} (hxr : xs ≠ r)
    (hBx : ¬ Base xs) {m : Nat} (hm : m < NN) {k : Nat}
    (ih : ∀ (i ge : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty)
      (scs dcs : Cells),
      nth? μ a = some (fgRec gby f xs i z r ge) → nth? μ xs = some (.array scs) →
      nth? μ r = some (.array dcs) → scs.length - i ≤ k → i ≤ scs.length → ge ≤ i →
      scs.length ≤ dcs.length → FilledTo ge dcs → Framed T μ → T r → T a → ¬ T xs →
      gby.Clean T → f.Clean T → z.Clean T → CellsClean T dcs → (∀ l, Base l → T l) → P μ →
      KeptBelow r μ0 μ → StoreOk S μ → HasType S [] (.app (foldGroupsCInt K) (.loc a)) A →
      Good Q m μ (.app (foldGroupsCInt K) (.loc a)))
    {i ge : Nat} {T : Nat → Prop} {μ : Store} {a : Nat} {S : Ctx} {A : Ty} {scs dcs : Cells}
    (ha : nth? μ a = some (fgRec gby f xs i z r ge)) (hxs : nth? μ xs = some (.array scs))
    (hr : nth? μ r = some (.array dcs)) (hk : scs.length - i ≤ k + 1) (hx : i < scs.length)
    (hge : ge ≤ i) (hlen : scs.length ≤ dcs.length) (hf : FilledTo ge dcs) (hfr : Framed T μ)
    (hTr : T r) (hTa : T a) (hTxs : ¬ T xs) (hgc : gby.Clean T) (hfc : f.Clean T)
    (hzc : z.Clean T) (hcc : CellsClean T dcs) (hbase : ∀ l, Base l → T l) (hP : P μ)
    (hK : KeptBelow r μ0 μ) (hok : StoreOk S μ)
    (ht : HasType S [] (.app (foldGroupsCInt K) (.loc a)) A) :
    Good Q m μ (.app (foldGroupsCInt K) (.loc a)) := by
  have hx63 := hok.arr_lt hxs
  have hd63 := hok.arr_lt hr
  have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
  obtain ⟨hi0, hin⟩ := int64_ofNat_toInt (by omega : i < 2 ^ 63)
  obtain ⟨hg0, hgn⟩ := int64_ofNat_toInt (by omega : ge < 2 ^ 63)
  have hnex : ¬ Int64.ofNat i = Int64.ofNat scs.length :=
    fun h => by have := int64_ofNat_inj (by omega) hx63 h; omega
  obtain ⟨cx, hcx⟩ := nth?_of_lt scs i hx
  cases cx with
  | none =>
    rw [← hin] at hcx
    refine spec.reaches (Φ := fun μ1 e1 => Fault .unwritten μ1 e1) ?_ hok ht ?_
    · apply Reaches.step foldGroupsCInt_call
      adv
      exact Reaches.done (by flt (Fault.readUnwritten (k := .checked) hxs hi0 hcx))
    · intro μ1 e1 S1 hq hok1 ht1
      rcases spec.written _ _ _ hP hxs hBx with hW | hQ
      · obtain ⟨v, hv⟩ := hW i hx
        rw [← hin, hcx] at hv
        cases hv
      · exact spec.at_unwritten hq hQ
  | some x =>
    obtain ⟨hxv, Ax, hxt⟩ := hok.arrCell hxs hcx
    haveI : Closed x := hxt.closedTm
    have hVx : V x := spec.cell _ _ _ _ _ hP hxs hcx
    have hxc : x.Clean T := (hfr.clean xs _ hTxs hxs : CellsClean T scs) x (nth?_mem _ _ _ hcx)
    rw [← hin] at hcx
    -- the key of the element: `apply` is called with the closure and the element
    apply spec.to (μ1 := μ ++ [.record [] []] ++ [.record [".f1"] [some x]] ++
      [.record [".f0", ".f1"] [some gby, some x]]) (hok := hok) (ht := ht)
    · apply Reaches.step foldGroupsCInt_call
      adv
      exact Reaches.done ⟨rfl, rfl⟩
    rintro _ rfl S1 hok1 ht1
    obtain ⟨hfr1, hnar, _⟩ := Framed.append hfr (o := .record [] []) CellsClean.nil
    obtain ⟨hfr2, hnar2, _⟩ := Framed.append hfr1 (o := .record [".f1"] [some x])
      (CellsClean.cons_some hxc .nil)
    obtain ⟨hfrc, hnarg, _⟩ := Framed.append hfr2
      (o := .record [".f0", ".f1"] [some gby, some x])
      (CellsClean.cons_some hgc (CellsClean.cons_some hxc .nil))
    have hP1 : P (μ ++ [.record [] []] ++ [.record [".f1"] [some x]] ++
        [.record [".f0", ".f1"] [some gby, some x]]) :=
      spec.alloc _ _ _ (spec.alloc _ _ _ (spec.alloc _ _ _ hP (by vals spec)) (by vals spec))
        (by vals spec)
    refine spec.good_call (.inl rfl) (C := fun t => .let_ t _) hm (EvalCtx.let_ _) hfrc
      ⟨by simp [applyCFn, Term.Clean], hnarg⟩ hbase hP1 hok1 ht1 ?_
    intro μv w Sv hw hPv hfrv heq hkept hlenv hokv htv hwc hVw
    exact fg_keyed (L := foldGroupsCInt K) spec .fixfn hgv hfv hzv hVg hVf hVz hxr hm ih ha hxs hr
      hk hx hge hlen hf hTr hTa hTxs hgc hfc hzc hcc hbase hK hok hxv hxt hVx hxc (by grows) hw
      hPv hfrv heq hkept hlenv hokv htv hwc hVw

/--
`foldGroupsCInt(gby, f, xs, i, z, gs, ge)`, where `gs` is the array being
filled, its cells below `ge` are written and nothing is written to the rest,
and the functions cannot reach `gs` or the loop's arguments: every run of
`m` steps or fewer is where the proof says a run should be.
-/
theorem fgc_loop (spec : FgSpec R r applyCFn f NN Base μ0 V P Q) (hgv : Value gby) (hfv : Value f)
    {z : Term} (hzv : Value z) (hVg : V gby) (hVf : V f) (hVz : V z) {xs : Nat} (hxr : xs ≠ r)
    (hBx : ¬ Base xs) {m : Nat} (hm : m < NN) :
    ∀ (k i ge : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty)
      (scs dcs : Cells),
      nth? μ a = some (fgRec gby f xs i z r ge) → nth? μ xs = some (.array scs) →
      nth? μ r = some (.array dcs) → scs.length - i ≤ k → i ≤ scs.length → ge ≤ i →
      scs.length ≤ dcs.length → FilledTo ge dcs → Framed T μ → T r → T a → ¬ T xs →
      gby.Clean T → f.Clean T → z.Clean T → CellsClean T dcs → (∀ l, Base l → T l) → P μ →
      KeptBelow r μ0 μ → StoreOk S μ → HasType S [] (.app (foldGroupsCInt K) (.loc a)) A →
      Good Q m μ (.app (foldGroupsCInt K) (.loc a)) := by
  intro k
  induction k with
  | zero =>
    intro i ge T μ a S A scs dcs ha hxs hr hk hi hge hlen hf hfr hTr hTa hTxs hgc hfc hzc hcc
      hbase hP hK hok ht
    exact fgc_end spec ha hxs hr (by omega) (by omega) hf hP hK hok ht
  | succ k ih =>
    intro i ge T μ a S A scs dcs ha hxs hr hk hi hge hlen hf hfr hTr hTa hTxs hgc hfc hzc hcc
      hbase hP hK hok ht
    by_cases hend : i = scs.length
    · exact fgc_end spec ha hxs hr hend (by omega) hf hP hK hok ht
    · exact fgc_turn spec hgv hfv hzv hVg hVf hVz hxr hBx hm ih ha hxs hr hk (by omega) hge hlen
        hf hfr hTr hTa hTxs hgc hfc hzc hcc hbase hP hK hok ht


/-! ## From the call of `foldGroupsC` to the loop -/

set_option maxHeartbeats 8000000 in
/--
`foldGroupsC(gby, f, xs, z)`, where it has a type, up to its loop: the new
array is made, as long as the sequence, and nothing that was in the store is
changed; or a member of its argument was not written.
-/
theorem foldGroupsC_enter {S : Ctx} {μ : Store} {v : Term} {A : Ty} (hok : StoreOk S μ)
    (hv : Value v) (ht : HasType S [] (.app (foldGroupsCG K) v) A) :
    ∃ μf ef, Steps μ (fgcStart K v) μf ef ∧
      ((∃ (b j : Nat) (ls : List String) (cs0 : Cells) (gby f z : Term) (xs a i0 i1 i2 i3 : Nat)
          (scs : Cells),
          RecRef v b j ∧ nth? μ b = some (.record ls cs0) ∧ nth? cs0 i0 = some (some gby) ∧
          nth? cs0 i1 = some (some f) ∧ nth? cs0 i2 = some (some (.loc xs)) ∧
          nth? cs0 i3 = some (some z) ∧ Value gby ∧ Value f ∧ Value z ∧
          nth? μ xs = some (.array scs) ∧
          ef = .app (foldGroupsCInt K) (.loc a) ∧
          nth? μf a = some (fgRec gby f xs 0 z μ.length 0) ∧
          nth? μf μ.length = some (.array (List.replicate scs.length none)) ∧
          (∀ l, l < μ.length → nth? μf l = nth? μ l) ∧ μ.length < a ∧ a < μf.length ∧
          (∀ M, SoundM R M μ → SoundM R (Marked M μ.length) μf) ∧
          (StoreCutOk R μ → StoreCutOk R μf)) ∨
        (∃ q, Fault q μf ef ∧ q = .error) ∨
        (Fault .unwritten μf ef ∧ ∀ M, ¬ SoundM R M μ)) := by
  have ht0 := ht
  cases ht with
  | app hf ha =>
    haveI : Closed v := ha.closedTm
    obtain ⟨A0, A1, X2, A3, hp0, hp1, hp2, hp3⟩ : ∃ A0 A1 X2 A3,
        HasType S [] (.proj v ".f0") A0 ∧ HasType S [] (.proj v ".f1") A1 ∧
        HasType S [] (.proj v ".f2") (.arr X2) ∧ HasType S [] (.proj v ".f3") A3 := by
      have hf' := hf
      unfold foldGroupsCG at hf'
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
                  | argCons h4 hr5 =>
                    cases hr5 with
                    | argCons hnew _ =>
                      cases hnew with
                      | anew hlen =>
                        cases hlen with
                        | alen hq2 =>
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
                                  cases hq2 with
                                  | proj hv2 hf2 =>
                                    cases hv2 with
                                    | var hl2 =>
                                      cases hl2
                                      cases h4 with
                                      | proj hv4 hf4 =>
                                        cases hv4 with
                                        | var hl4 =>
                                          cases hl4
                                          exact ⟨_, _, _, _, .proj ha hf0, .proj ha hf1,
                                            .proj ha hf2, .proj ha hf4⟩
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
    obtain ⟨X, hokX, htX⟩ := preservation (foldGroupsCFn_callv hv) hok ht0
    refine (?_ : Reaches μ (fgcStart K v) _) (S ++ X) A hokX htX
    rcases hc0 with hc0 | ⟨gby, hc0, hgv, _⟩
    · exact Reaches.done (.inr (.inr ⟨by flt (Fault.projUnwritten hr hb hi0 hc0),
        fun M hM => cellsOk_no_blank _ _ (hM.ok_rec hb (fun _ h => by cases h)) hc0⟩))
    rcases hc1 with hc1 | ⟨f, hc1, hfv, _⟩
    · adv
      exact Reaches.done (.inr (.inr ⟨by flt (Fault.projUnwritten hr hb hi1 hc1),
        fun M hM => cellsOk_no_blank _ _ (hM.ok_rec hb (fun _ h => by cases h)) hc1⟩))
    rcases hc2 with hc2 | ⟨x2, hc2, hx2, S2, hok2, hx2t⟩
    · adv
      exact Reaches.done (.inr (.inr ⟨by flt (Fault.projUnwritten hr hb hi2 hc2),
        fun M hM => cellsOk_no_blank _ _ (hM.ok_rec hb (fun _ h => by cases h)) hc2⟩))
    obtain ⟨xs, scs, rfl, hxs, _⟩ := arr_shape hok2 hx2 hx2t
    rcases hc3 with hc3 | ⟨z, hc3, hzv, _⟩
    · adv
      exact Reaches.done (.inr (.inr ⟨by flt (Fault.projUnwritten hr hb hi3 hc3),
        fun M hM => cellsOk_no_blank _ _ (hM.ok_rec hb (fun _ h => by cases h)) hc3⟩))
    obtain ⟨hn0, hnn⟩ := int64_ofNat_toInt (hok.arr_lt hxs)
    adv
    rw [hnn]
    refine Reaches.done (.inl ⟨b, j, ls, cs0, gby, f, z, xs, _, _, _, _, _, scs, hr, hb, hc0, hc1,
      hc2, hc3, hgv, hfv, hzv, hxs, rfl, ?ha, ?hr, ?same, ?lo, ?hi, ?snd, ?cut⟩)
    case ha => sto
    case hr => sto
    case same => exact fun l hl => Ext.nth_eq (by grows) hl
    case lo => simp only [List.length_append, List.length_cons, List.length_nil]; omega
    case hi => simp only [List.length_append, List.length_cons, List.length_nil]; omega
    case snd =>
      intro M hM
      have hrec := hM.ok_rec hb (fun _ h => by cases h)
      have hgok : gby.Ok R := cellsOk_nth _ _ _ hrec hc0
      have hfok : f.Ok R := cellsOk_nth _ _ _ hrec hc1
      have hzok : z.Ok R := cellsOk_nth _ _ _ hrec hc3
      snd
    case cut =>
      intro hC
      have hgc : gby.cutOk R = true := cellsCutOk_nth cs0 _ gby (hC b _ hb) hc0
      have hfc : f.cutOk R = true := cellsCutOk_nth cs0 _ f (hC b _ hb) hc1
      have hzc : z.cutOk R = true := cellsCutOk_nth cs0 _ z (hC b _ hb) hc3
      iterate 9 apply StoreCutOk.alloc
      exact hC
      all_goals first
        | exact cellsCutOk_replicate _
        | (simp [Obj.cutOk, cellsCutOk, Term.cutOk, hgc, hfc, hzc]; done)


/-! ## The two proofs -/

set_option maxHeartbeats 8000000 in
/--
`foldGroupsC` fills what it allocates, whatever it is handed: given that every
function of the registry does on shorter runs, which is what is known of the
runs of the two functions it calls.
-/
theorem foldGroupsC_FillsOwnRec (hR : ClosedFns R) : FillsOwnRec R (foldGroupsCG K) := by
  intro NN hrec T μ v S A hμ hfr _ hcl hv hok ht m μ' e' hm h'
  haveI : Closed v := by
    cases ht with
    | app _ ha => exact ha.closedTm
  cases h' with
  | refl => exact ⟨fun hq => hq.no_step (foldGroupsCFn_callv hv), fun hv' => by cases hv'⟩
  | @step m0 _ _ _ _ _ _ hs0 rest =>
    obtain ⟨rfl, rfl⟩ := (foldGroupsCFn_callv hv).det hs0
    obtain ⟨X, hokX, htX⟩ := preservation (foldGroupsCFn_callv hv) hok ht
    obtain ⟨μf, ef, hrun, hq⟩ := foldGroupsC_enter (R := R) hok hv ht
    rcases hq with ⟨b, j, ls, cs0, gby, f, z, xs, a, i0, i1, i2, i3, scs, hr, hb, hc0, hc1, hc2,
      hc3, hgv, hfv, hzv, hxs, rfl, ha, hnew, hsame, hlo, hhi, hsnd, _⟩ | ⟨q, hq, rfl⟩ | ⟨_, hno⟩
    · have hcc : CellsClean T cs0 := hfr.clean b _ (hr.clean hcl) hb
      have hrec0 := hμ.ok_rec hb (fun _ h => by cases h)
      have hgok : gby.Ok R := cellsOk_nth _ _ _ hrec0 hc0
      have hfok : f.Ok R := cellsOk_nth _ _ _ hrec0 hc1
      have hzok : z.Ok R := cellsOk_nth _ _ _ hrec0 hc3
      have hTxs : ¬ T xs := hcc (.loc xs) (nth?_mem _ _ _ hc2)
      have hcl0 : CellsClean (fun l => μ.length ≤ l) cs0 := hok.closed hb
      have hxlt := nth?_lt _ _ _ hxs
      rcases StepsN.past hrun rest with ⟨μ2, e2, hst⟩ | ⟨m2, hm2, h2⟩
      · exact ⟨fun hq => hq.no_step hst, fun hv' => (hv'.no_step hst).elim⟩
      obtain ⟨S2, hok2, ht2⟩ := hrun.preserves hokX htX
      have hfr2 := Framed.mark (μ2 := μf) hfr hok (by omega) (fun l hl _ => hsame l hl)
      have hapc : applyCFn.Ok R := .inr (by simp [Term.Ok])
      have spec := fgSpec_fills (r := μ.length) hR hrec (T := T) hapc hfok μ
      exact fgc_loop spec hgv hfv hzv hgok hfok hzok (Nat.ne_of_lt hxlt)
        (fun h => h.elim hTxs (Nat.ne_of_lt hxlt)) (m := m2) (by omega) scs.length 0 0 _ μf a
        S2 A scs (List.replicate scs.length none) ha (by rw [hsame xs hxlt]; exact hxs) hnew
        (by omega) (Nat.zero_le _) (Nat.zero_le _) (by rw [List.length_replicate]; omega)
        (FilledTo.new _) hfr2 (.inr ⟨Nat.le_refl _, by omega⟩) (.inr ⟨by omega, hhi⟩)
        (fun h => h.elim hTxs (fun h => Nat.not_le.mpr hxlt h.1))
        (Term.Clean.or gby (hcc gby (nth?_mem _ _ _ hc0))
          (Term.Clean.mono (fun _ h => h.1) gby (hcl0 gby (nth?_mem _ _ _ hc0))))
        (Term.Clean.or f (hcc f (nth?_mem _ _ _ hc1))
          (Term.Clean.mono (fun _ h => h.1) f (hcl0 f (nth?_mem _ _ _ hc1))))
        (Term.Clean.or z (hcc z (nth?_mem _ _ _ hc3))
          (Term.Clean.mono (fun _ h => h.1) z (hcl0 z (nth?_mem _ _ _ hc3))))
        (fun u hu => by simp [List.mem_replicate] at hu)
        (fun l h => h.elim .inl (fun e => e ▸ .inr ⟨Nat.le_refl _, by omega⟩))
        (hsnd T hμ) (fun l cs hl h0 => ⟨cs, by rw [hsame l hl]; exact h0, .refl cs⟩)
        hok2 ht2 m2 μ' e' (Nat.le_refl _) h2
    · exact fills_of_run hrun (.inr ⟨_, hq, fun e => by cases e⟩) μ' e' rest.steps
    · exact (hno T hμ).elim

set_option maxHeartbeats 8000000 in
/--
`foldGroupsC` keeps the arrays that were in the store, whatever it is handed:
the array whose length it sets is the one it made, and the functions it calls
keep them, given that every function of the registry does on shorter runs.
-/
theorem foldGroupsC_KeepsRec (hT : ClosedTerms R) : KeepsRec R (foldGroupsCG K) := by
  intro n ih μ v S A hμ _ hv hok ht k μ' w hk hs hw
  haveI : Closed v := by
    cases ht with
    | app _ ha => exact ha.closedTm
  cases hs with
  | refl => cases hw
  | @step k0 _ _ _ _ _ _ hs0 rest =>
    obtain ⟨rfl, rfl⟩ := (foldGroupsCFn_callv hv).det hs0
    obtain ⟨X, hokX, htX⟩ := preservation (foldGroupsCFn_callv hv) hok ht
    obtain ⟨μf, ef, hrun, hq⟩ := foldGroupsC_enter (R := R) hok hv ht
    rcases hq with ⟨b, j, ls, cs0, gby, f, z, xs, a, i0, i1, i2, i3, scs, hr, hb, hc0, hc1, hc2,
      hc3, hgv, hfv, hzv, hxs, rfl, ha, hnew, hsame, hlo, hhi, _, hcut⟩ | ⟨q, hq, rfl⟩ | ⟨hq, _⟩
    · have hgcut : gby.cutOk R = true := cellsCutOk_nth cs0 _ gby (hμ b _ hb) hc0
      have hfcut : f.cutOk R = true := cellsCutOk_nth cs0 _ f (hμ b _ hb) hc1
      have hzcut : z.cutOk R = true := cellsCutOk_nth cs0 _ z (hμ b _ hb) hc3
      have hcl0 : CellsClean (fun l => μ.length ≤ l) cs0 := hok.closed hb
      have hxlt := nth?_lt _ _ _ hxs
      rcases StepsN.past hrun rest with ⟨μ2, e2, hst⟩ | ⟨m2, hm2, h2⟩
      · exact (hw.no_step hst).elim
      obtain ⟨S2, hok2, ht2⟩ := hrun.preserves hokX htX
      have hfr0 : Framed (fun _ => False) μ :=
        ⟨fun l o _ h => Obj.Clean.mono (fun _ h => h.elim) (hok.closed h), fun _ h => h.elim⟩
      have hfr2 := Framed.mark (μ2 := μf) hfr0 hok (by omega) (fun l hl _ => hsame l hl)
      have hapc : applyCFn.cutOk R = true := by simp [applyCFn, Term.cutOk]
      have spec := fgSpec_keeps (r := μ.length) hT (NN := k0 + 1) ih hk hapc hfcut
        (Nat.le_refl _)
      have hcln : ∀ (t : Term), t.Clean (fun l => μ.length ≤ l) →
          t.Clean (fun l => False ∨ (μ.length ≤ l ∧ l < μf.length)) := fun t h =>
        Term.Clean.or t (Term.Clean.mono (fun _ h => h.elim) t h)
          (Term.Clean.mono (fun _ h => h.1) t h)
      exact fgc_loop spec hgv hfv hzv hgcut hfcut hzcut (Nat.ne_of_lt hxlt) (Nat.ne_of_lt hxlt)
        (m := m2) (by omega) scs.length 0 0 _ μf a S2 A scs (List.replicate scs.length none) ha
        (by rw [hsame xs hxlt]; exact hxs) hnew (by omega) (Nat.zero_le _) (Nat.zero_le _)
        (by rw [List.length_replicate]; omega) (FilledTo.new _) hfr2
        (.inr ⟨Nat.le_refl _, by omega⟩) (.inr ⟨by omega, hhi⟩)
        (fun h => h.elim id (fun h => Nat.not_le.mpr hxlt h.1))
        (hcln gby (hcl0 gby (nth?_mem _ _ _ hc0))) (hcln f (hcl0 f (nth?_mem _ _ _ hc1)))
        (hcln z (hcl0 z (nth?_mem _ _ _ hc3)))
        (fun u hu => by simp [List.mem_replicate] at hu)
        (fun l e => e ▸ .inr ⟨Nat.le_refl _, by omega⟩) (hcut hμ)
        (fun l cs hl h0 => ⟨cs, by rw [hsame l hl]; exact h0, .refl cs⟩)
        hok2 ht2 m2 μ' w (Nat.le_refl _) h2 hw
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
`foldGroupsC` is never about to go outside an array, whatever it is handed, where its
run has only checked indexes: the length it sets is no more than the array it
made holds, and the functions it calls stay inside their arrays, given that every function of the registry does on shorter
runs.
-/
theorem foldGroupsC_InBoundsRec (hT : ClosedTerms R) (hK : ∀ F, R F → Keeps R F) :
    InBoundsRec R (foldGroupsCG K) := by
  intro n ih μ v S A hμ _ hv hok ht k μ' w hk hs hw hq'
  haveI : Closed v := by
    cases ht with
    | app _ ha => exact ha.closedTm
  cases hs with
  | refl => exact hq'.no_step (foldGroupsCFn_callv hv)
  | @step k0 _ _ _ _ _ _ hs0 rest =>
    obtain ⟨rfl, rfl⟩ := (foldGroupsCFn_callv hv).det hs0
    obtain ⟨X, hokX, htX⟩ := preservation (foldGroupsCFn_callv hv) hok ht
    obtain ⟨μf, ef, hrun, hq⟩ := foldGroupsC_enter (R := R) hok hv ht
    rcases hq with ⟨b, j, ls, cs0, gby, f, z, xs, a, i0, i1, i2, i3, scs, hr, hb, hc0, hc1, hc2,
      hc3, hgv, hfv, hzv, hxs, rfl, ha, hnew, hsame, hlo, hhi, _, hcut⟩ | ⟨q, hq, rfl⟩ | ⟨hq, _⟩
    · have hgcut : gby.cutOk R = true := cellsCutOk_nth cs0 _ gby (hμ b _ hb) hc0
      have hfcut : f.cutOk R = true := cellsCutOk_nth cs0 _ f (hμ b _ hb) hc1
      have hzcut : z.cutOk R = true := cellsCutOk_nth cs0 _ z (hμ b _ hb) hc3
      have hcl0 : CellsClean (fun l => μ.length ≤ l) cs0 := hok.closed hb
      have hxlt := nth?_lt _ _ _ hxs
      rcases StepsN.past hrun rest with ⟨μ2, e2, hst⟩ | ⟨m2, hm2, h2⟩
      · exact (hq'.no_step hst).elim
      obtain ⟨S2, hok2, ht2⟩ := hrun.preserves hokX htX
      have hfr0 : Framed (fun _ => False) μ :=
        ⟨fun l o _ h => Obj.Clean.mono (fun _ h => h.elim) (hok.closed h), fun _ h => h.elim⟩
      have hfr2 := Framed.mark (μ2 := μf) hfr0 hok (by omega) (fun l hl _ => hsame l hl)
      have hapc : applyCFn.cutOk R = true := by simp [applyCFn, Term.cutOk]
      have spec := fgSpec_inBounds (r := μ.length) (μ := μ) hT hK (NN := k0 + 1) ih hk hapc hfcut
      have hcln : ∀ (t : Term), t.Clean (fun l => μ.length ≤ l) →
          t.Clean (fun l => False ∨ (μ.length ≤ l ∧ l < μf.length)) := fun t h =>
        Term.Clean.or t (Term.Clean.mono (fun _ h => h.elim) t h)
          (Term.Clean.mono (fun _ h => h.1) t h)
      exact fgc_loop spec hgv hfv hzv hgcut hfcut hzcut (Nat.ne_of_lt hxlt) (Nat.ne_of_lt hxlt)
        (m := m2) (by omega) scs.length 0 0 _ μf a S2 A scs (List.replicate scs.length none) ha
        (by rw [hsame xs hxlt]; exact hxs) hnew (by omega) (Nat.zero_le _) (Nat.zero_le _)
        (by rw [List.length_replicate]; omega) (FilledTo.new _) hfr2
        (.inr ⟨Nat.le_refl _, by omega⟩) (.inr ⟨by omega, hhi⟩)
        (fun h => h.elim id (fun h => Nat.not_le.mpr hxlt h.1))
        (hcln gby (hcl0 gby (nth?_mem _ _ _ hc0))) (hcln f (hcl0 f (nth?_mem _ _ _ hc1)))
        (hcln z (hcl0 z (nth?_mem _ _ _ hc3)))
        (fun u hu => by simp [List.mem_replicate] at hu)
        (fun l e => e ▸ .inr ⟨Nat.le_refl _, by omega⟩) (hcut hμ)
        (fun l cs hl h0 => ⟨cs, by rw [hsame l hl]; exact h0, .refl cs⟩)
        hok2 ht2 m2 μ' w (Nat.le_refl _) h2 hw hq'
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
