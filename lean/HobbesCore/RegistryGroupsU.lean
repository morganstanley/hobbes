/-
`foldGroups` where the keys are compared by functions that give the same
answer whatever they are called with, which is what the compiler makes of it
at keys of type `()`: `groupBy`, `countBy` and the like over a sequence whose
elements all have the key `()`.

The term is `foldGroupsG` with a call of `constFn false` where the search
compares two keys and a call of `constFn true` where the loop asks whether
the group it found has the key. Neither function looks at the keys, so the
term has a type at keys of any type, and the proof is for keys of any type: a
key is a value, it is stored in a new group as a copy (a key that is a record
is copied member by member), and nothing is asked of it but that the function
that gave it returned it.

The loop is gone through as `fg_loop` goes through `foldGroupsInt`
(`HobbesCore/RegistryGroups.lean`), for the same accounts of what a call does
(`FgSpec`). The turn that makes room for a new group before one that is there
is not reached: a group that is found has the key.
-/
import HobbesCore.RegistryGroups
import HobbesCore.FillGroupsU

namespace HobbesCore

variable {R : Term → Prop} {r : Nat}

def foldGroupsIntU : Term :=
  (.fixfn (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f3") (.alen (.proj (.var 0) ".f5"))) (.let_ (.acut (.proj (.var 0) ".f5") (.proj (.var 0) ".f6")) (.proj (.var 1) ".f5")) (.let_ (.aidx .checked (.proj (.var 0) ".f2") (.proj (.var 0) ".f3")) (.let_ (.app (.proj (.var 1) ".f0") (.argCons ".f0" (.var 0) .recNil)) (.let_ (.app (lowerBoundFiU) (.argCons ".f0" (.proj (.var 2) ".f5") (.argCons ".f1" keyLam (.argCons ".f2" (.var 0) (.argCons ".f3" (.lit (.long 0)) (.argCons ".f4" (.proj (.var 2) ".f6") .recNil)))))) (.ite (.op2 (.cmp .eq .long) (.var 0) (.proj (.var 3) ".f6")) (.let_ (.app (.proj (.var 3) ".f1") (.argCons ".f0" (.var 2) (.argCons ".f1" (.proj (.var 3) ".f4") .recNil))) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.var 4) ".f5") (.var 1)) ".f0" (.var 2)) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.var 5) ".f5") (.var 2)) ".f1" (.var 1)) (.app (.var 7) (.argCons ".f0" (.proj (.var 6) ".f0") (.argCons ".f1" (.proj (.var 6) ".f1") (.argCons ".f2" (.proj (.var 6) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.var 6) ".f3") (.lit (.long 1))) (.argCons ".f4" (.proj (.var 6) ".f4") (.argCons ".f5" (.proj (.var 6) ".f5") (.argCons ".f6" (.op2 (.arith .add .long) (.proj (.var 6) ".f6") (.lit (.long 1))) .recNil))))))))))) (.ite (.app (constFn true) (.argCons ".f0" (.proj (.aidx .checked (.proj (.var 3) ".f5") (.var 0)) ".f0") (.argCons ".f1" (.var 1) .recNil))) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.var 3) ".f5") (.var 0)) ".f1" (.app (.proj (.var 3) ".f1") (.argCons ".f0" (.var 2) (.argCons ".f1" (.proj (.aidx .checked (.proj (.var 3) ".f5") (.var 0)) ".f1") .recNil)))) (.app (.var 5) (.argCons ".f0" (.proj (.var 4) ".f0") (.argCons ".f1" (.proj (.var 4) ".f1") (.argCons ".f2" (.proj (.var 4) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.var 4) ".f3") (.lit (.long 1))) (.argCons ".f4" (.proj (.var 4) ".f4") (.argCons ".f5" (.proj (.var 4) ".f5") (.argCons ".f6" (.proj (.var 4) ".f6") .recNil))))))))) (.let_ (.app (.proj (.var 3) ".f1") (.argCons ".f0" (.var 2) (.argCons ".f1" (.proj (.var 3) ".f4") .recNil))) (.let_ (.app pushDownFromTo (.argCons ".f0" (.proj (.var 4) ".f5") (.argCons ".f1" (.var 1) (.argCons ".f2" (.proj (.var 4) ".f6") .recNil)))) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.var 5) ".f5") (.var 2)) ".f0" (.var 3)) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.var 6) ".f5") (.var 3)) ".f1" (.var 2)) (.app (.var 8) (.argCons ".f0" (.proj (.var 7) ".f0") (.argCons ".f1" (.proj (.var 7) ".f1") (.argCons ".f2" (.proj (.var 7) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.var 7) ".f3") (.lit (.long 1))) (.argCons ".f4" (.proj (.var 7) ".f4") (.argCons ".f5" (.proj (.var 7) ".f5") (.argCons ".f6" (.op2 (.arith .add .long) (.proj (.var 7) ".f6") (.lit (.long 1))) .recNil)))))))))))))))))))

@[unfolds] theorem foldGroupsIntU_subst (σ : Nat → Term) :
    (foldGroupsIntU).subst σ = foldGroupsIntU := rfl

@[unfolds] theorem foldGroupsIntU_rename (ξ : Nat → Nat) :
    (foldGroupsIntU).rename ξ = foldGroupsIntU := rfl

instance : Closed (foldGroupsIntU) := ⟨fun _ => rfl, fun _ => rfl⟩

theorem foldGroupsIntU_call {μ : Store} {a : Nat} : Step μ (.app (foldGroupsIntU) (.loc a)) μ
    (.ite (.op2 (.cmp .eq .long) (.proj (.loc a) ".f3") (.alen (.proj (.loc a) ".f5"))) (.let_ (.acut (.proj (.loc a) ".f5") (.proj (.loc a) ".f6")) (.proj (.loc a) ".f5")) (.let_ (.aidx .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f3")) (.let_ (.app (.proj (.loc a) ".f0") (.argCons ".f0" (.var 0) .recNil)) (.let_ (.app (lowerBoundFiU) (.argCons ".f0" (.proj (.loc a) ".f5") (.argCons ".f1" keyLam (.argCons ".f2" (.var 0) (.argCons ".f3" (.lit (.long 0)) (.argCons ".f4" (.proj (.loc a) ".f6") .recNil)))))) (.ite (.op2 (.cmp .eq .long) (.var 0) (.proj (.loc a) ".f6")) (.let_ (.app (.proj (.loc a) ".f1") (.argCons ".f0" (.var 2) (.argCons ".f1" (.proj (.loc a) ".f4") .recNil))) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.loc a) ".f5") (.var 1)) ".f0" (.var 2)) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.loc a) ".f5") (.var 2)) ".f1" (.var 1)) (.app (foldGroupsIntU) (.argCons ".f0" (.proj (.loc a) ".f0") (.argCons ".f1" (.proj (.loc a) ".f1") (.argCons ".f2" (.proj (.loc a) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1))) (.argCons ".f4" (.proj (.loc a) ".f4") (.argCons ".f5" (.proj (.loc a) ".f5") (.argCons ".f6" (.op2 (.arith .add .long) (.proj (.loc a) ".f6") (.lit (.long 1))) .recNil))))))))))) (.ite (.app (constFn true) (.argCons ".f0" (.proj (.aidx .checked (.proj (.loc a) ".f5") (.var 0)) ".f0") (.argCons ".f1" (.var 1) .recNil))) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.loc a) ".f5") (.var 0)) ".f1" (.app (.proj (.loc a) ".f1") (.argCons ".f0" (.var 2) (.argCons ".f1" (.proj (.aidx .checked (.proj (.loc a) ".f5") (.var 0)) ".f1") .recNil)))) (.app (foldGroupsIntU) (.argCons ".f0" (.proj (.loc a) ".f0") (.argCons ".f1" (.proj (.loc a) ".f1") (.argCons ".f2" (.proj (.loc a) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1))) (.argCons ".f4" (.proj (.loc a) ".f4") (.argCons ".f5" (.proj (.loc a) ".f5") (.argCons ".f6" (.proj (.loc a) ".f6") .recNil))))))))) (.let_ (.app (.proj (.loc a) ".f1") (.argCons ".f0" (.var 2) (.argCons ".f1" (.proj (.loc a) ".f4") .recNil))) (.let_ (.app pushDownFromTo (.argCons ".f0" (.proj (.loc a) ".f5") (.argCons ".f1" (.var 1) (.argCons ".f2" (.proj (.loc a) ".f6") .recNil)))) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.loc a) ".f5") (.var 2)) ".f0" (.var 3)) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.loc a) ".f5") (.var 3)) ".f1" (.var 2)) (.app (foldGroupsIntU) (.argCons ".f0" (.proj (.loc a) ".f0") (.argCons ".f1" (.proj (.loc a) ".f1") (.argCons ".f2" (.proj (.loc a) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1))) (.argCons ".f4" (.proj (.loc a) ".f4") (.argCons ".f5" (.proj (.loc a) ".f5") (.argCons ".f6" (.op2 (.arith .add .long) (.proj (.loc a) ".f6") (.lit (.long 1))) .recNil)))))))))))))))))) :=
  Step.betaFix .loc

/--
`foldGroups` at keys that are compared by functions that give the same answer
whatever they are called with: what the compiler makes of it at keys of type `()`.
-/
def foldGroupsUFn : Term :=
  (.fixfn (.app (foldGroupsIntU) (.argCons ".f0" (.proj (.var 0) ".f0") (.argCons ".f1" (.proj (.var 0) ".f1") (.argCons ".f2" (.proj (.var 0) ".f2") (.argCons ".f3" (.lit (.long 0)) (.argCons ".f4" (.proj (.var 0) ".f3") (.argCons ".f5" (.anew (.alen (.proj (.var 0) ".f2"))) (.argCons ".f6" (.lit (.long 0)) .recNil)))))))))

/-- `foldGroups`'s own code, called on `v`. -/
abbrev fgStartU (v : Term) : Term :=
  (.app (foldGroupsIntU) (.argCons ".f0" (.proj v ".f0") (.argCons ".f1" (.proj v ".f1") (.argCons ".f2" (.proj v ".f2") (.argCons ".f3" (.lit (.long 0)) (.argCons ".f4" (.proj v ".f3") (.argCons ".f5" (.anew (.alen (.proj v ".f2"))) (.argCons ".f6" (.lit (.long 0)) .recNil))))))))

theorem foldGroupsUFn_callv {μ : Store} {v : Term} (hv : Value v) [Closed v] :
    Step μ (.app (foldGroupsUFn) v) μ (fgStartU v) := by
  have h : Step μ (.app (foldGroupsUFn) v) μ _ := Step.betaFix hv
  simp only [unfolds] at h
  exact h

variable {gby f : Term} {NN : Nat} {Base : Nat → Prop} {μ0 : Store} {V : Term → Prop}
  {P : Store → Prop} {Q : Store → Term → Prop}

/--
A turn of the loop `L` from where the key `w` of the element `x` is known:
it finds the key's place in the groups there are, and writes a new group or
the new value of the one that is there.
-/
abbrev fgKontU (L : Term) (a : Nat) (x w : Term) : Term :=
  (.let_ w (.let_ (.app (lowerBoundFiU) (.argCons ".f0" (.proj (.loc a) ".f5") (.argCons ".f1" keyLam (.argCons ".f2" (.var 0) (.argCons ".f3" (.lit (.long 0)) (.argCons ".f4" (.proj (.loc a) ".f6") .recNil)))))) (.ite (.op2 (.cmp .eq .long) (.var 0) (.proj (.loc a) ".f6")) (.let_ (.app (.proj (.loc a) ".f1") (.argCons ".f0" x (.argCons ".f1" (.proj (.loc a) ".f4") .recNil))) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.loc a) ".f5") (.var 1)) ".f0" (.var 2)) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.loc a) ".f5") (.var 2)) ".f1" (.var 1)) (.app L (.argCons ".f0" (.proj (.loc a) ".f0") (.argCons ".f1" (.proj (.loc a) ".f1") (.argCons ".f2" (.proj (.loc a) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1))) (.argCons ".f4" (.proj (.loc a) ".f4") (.argCons ".f5" (.proj (.loc a) ".f5") (.argCons ".f6" (.op2 (.arith .add .long) (.proj (.loc a) ".f6") (.lit (.long 1))) .recNil))))))))))) (.ite (.app (constFn true) (.argCons ".f0" (.proj (.aidx .checked (.proj (.loc a) ".f5") (.var 0)) ".f0") (.argCons ".f1" (.var 1) .recNil))) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.loc a) ".f5") (.var 0)) ".f1" (.app (.proj (.loc a) ".f1") (.argCons ".f0" x (.argCons ".f1" (.proj (.aidx .checked (.proj (.loc a) ".f5") (.var 0)) ".f1") .recNil)))) (.app L (.argCons ".f0" (.proj (.loc a) ".f0") (.argCons ".f1" (.proj (.loc a) ".f1") (.argCons ".f2" (.proj (.loc a) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1))) (.argCons ".f4" (.proj (.loc a) ".f4") (.argCons ".f5" (.proj (.loc a) ".f5") (.argCons ".f6" (.proj (.loc a) ".f6") .recNil))))))))) (.let_ (.app (.proj (.loc a) ".f1") (.argCons ".f0" x (.argCons ".f1" (.proj (.loc a) ".f4") .recNil))) (.let_ (.app pushDownFromTo (.argCons ".f0" (.proj (.loc a) ".f5") (.argCons ".f1" (.var 1) (.argCons ".f2" (.proj (.loc a) ".f6") .recNil)))) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.loc a) ".f5") (.var 2)) ".f0" (.var 3)) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.loc a) ".f5") (.var 3)) ".f1" (.var 2)) (.app L (.argCons ".f0" (.proj (.loc a) ".f0") (.argCons ".f1" (.proj (.loc a) ".f1") (.argCons ".f2" (.proj (.loc a) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1))) (.argCons ".f4" (.proj (.loc a) ".f4") (.argCons ".f5" (.proj (.loc a) ".f5") (.argCons ".f6" (.op2 (.arith .add .long) (.proj (.loc a) ".f6") (.lit (.long 1))) .recNil))))))))))))))))

/-- The last turn: the array's length is set to the number of groups. -/
theorem fg_endU (spec : FgSpec R r gby f NN Base μ0 V P Q) {z : Term} {xs i ge a m : Nat}
    {μ : Store} {S : Ctx} {A : Ty} {scs dcs : Cells}
    (ha : nth? μ a = some (fgRec gby f xs i z r ge)) (_hxs : nth? μ xs = some (.array scs))
    (hr : nth? μ r = some (.array dcs)) (hend : i = dcs.length) (hge : ge ≤ dcs.length)
    (hf : FilledTo ge dcs) (hP : P μ) (hK : KeptBelow r μ0 μ) (hok : StoreOk S μ)
    (ht : HasType S [] (.app (foldGroupsIntU) (.loc a)) A) :
    Good Q m μ (.app (foldGroupsIntU) (.loc a)) := by
  have hd63 := hok.arr_lt hr
  have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
  obtain ⟨hg0, hgn⟩ := int64_ofNat_toInt (by omega : ge < 2 ^ 63)
  subst hend
  apply spec.to (μ1 := setNth μ r (.array (dcs.take ge))) (e1 := .loc r) (hok := hok) (ht := ht)
  · have har' : nth? (setNth μ r (.array (dcs.take ge))) a =
        some (fgRec gby f xs dcs.length z r ge) := by
      rw [nth?_setNth_ne μ r a _ har]; exact ha
    apply Reaches.step foldGroupsIntU_call
    adv
    apply Reaches.step (.let_ (.cut hr hg0 (by rw [hgn]; omega)))
    rw [hgn]
    adv
    exact Reaches.done ⟨rfl, rfl⟩
  · rintro _ rfl S1 hok1 ht1
    have htr : Tr R r μ (setNth μ r (.array (dcs.take ge))) := Tr.cut hr _
    exact Good.value .loc (spec.final _ _ (spec.g.tr _ _ htr hP)
      (nth?_setNth_eq _ _ _ (nth?_lt _ _ _ hr)) (hf.take hge) (hK.tr htr))

set_option maxHeartbeats 64000000 in
/--
A turn of the loop `L` from where the key of its element is known, a value
of any type. The key is what a call that was made in the store `μc` answered, and `μv` is the
store it left: every run from there is where the proof says a run should be,
given that every run of the loop from the next turn is.
-/
theorem fg_keyedU {gk L : Term} (spec : FgSpec R r gk f NN Base μ0 V P Q) (hLv : Value L)
    [Closed L] (hgv : Value gby) (hfv : Value f)
    {z : Term} (hzv : Value z) (hVg : V gby) (hVf : V f) (hVz : V z) {xs : Nat} (hxr : xs ≠ r)
    {m : Nat} (hm : m < NN) {k : Nat}
    (ih : ∀ (i ge : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty)
      (scs dcs : Cells),
      nth? μ a = some (fgRec gby f xs i z r ge) → nth? μ xs = some (.array scs) →
      nth? μ r = some (.array dcs) → scs.length - i ≤ k → i ≤ scs.length → ge ≤ i →
      scs.length = dcs.length → FilledTo ge dcs → Framed T μ → T r → T a → ¬ T xs →
      gby.Clean T → f.Clean T → z.Clean T → CellsClean T dcs → (∀ l, Base l → T l) → P μ →
      KeptBelow r μ0 μ → StoreOk S μ → HasType S [] (.app L (.loc a)) A →
      Good Q m μ (.app L (.loc a)))
    {i ge : Nat} {T : Nat → Prop} {μ μc μv : Store} {a : Nat} {S Sv : Ctx} {A : Ty}
    {scs dcs : Cells} {x w : Term}
    (ha : nth? μ a = some (fgRec gby f xs i z r ge)) (hxs : nth? μ xs = some (.array scs))
    (hr : nth? μ r = some (.array dcs)) (hk : scs.length - i ≤ k + 1) (hx : i < scs.length)
    (hge : ge ≤ i) (hlen : scs.length = dcs.length) (hf : FilledTo ge dcs)
    (hTr : T r) (hTa : T a) (hTxs : ¬ T xs) (hgc : gby.Clean T) (hfc : f.Clean T)
    (hzc : z.Clean T) (hcc : CellsClean T dcs) (hbase : ∀ l, Base l → T l)
    (hK : KeptBelow r μ0 μ) (hok : StoreOk S μ) (hxv : Value x) [Closed x] {Ax : Ty}
    (hxt : HasType S [] x Ax) (hVx : V x) (hxc : x.Clean T) (hext : Ext μ μc)
    (hw : Value w) (hPv : P μv) (hfrv : Framed T μv) (heq : ∀ l, T l → nth? μv l = nth? μc l)
    (hkept : Kept μc μv) (hlenv : μc.length ≤ μv.length) (hokv : StoreOk Sv μv)
    (htv : HasType Sv [] (fgKontU L a x w) A) (hwc : w.Clean T) (hVw : V w) :
    Good Q m μv (fgKontU L a x w) := by
  have hx63 := hok.arr_lt hxs
  have hd63 := hok.arr_lt hr
  have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
  obtain ⟨hi0, hin⟩ := int64_ofNat_toInt (by omega : i < 2 ^ 63)
  obtain ⟨hg0, hgn⟩ := int64_ofNat_toInt (by omega : ge < 2 ^ 63)
  obtain ⟨Aw, hwt⟩ : ∃ Aw, HasType Sv [] w Aw := by
    cases htv with
    | let_ h _ => exact ⟨_, h⟩
  haveI : Closed w := hwt.closedTm
  have hwcl : w.Clean (fun l => μv.length ≤ l) := by rw [hokv.1]; exact hwt.closed
  have hav : nth? μv a = some (fgRec gby f xs i z r ge) := by rw [heq a hTa]; exact hext.nth ha
  have hrv : nth? μv r = some (.array dcs) := by rw [heq r hTr]; exact hext.nth hr
  obtain ⟨scs1, hxsv, hle1⟩ := hkept xs scs (hext.nth hxs)
  have hKv : KeptBelow r μ0 μv := (hK.ext hext).kept hkept
  have hlv : μ.length ≤ μv.length := by
    have := hext.length_le
    omega
  have hgi : (Int64.ofNat ge).toInt = ge := by omega
  have hz0 : (0 : Int64).toInt = 0 := by decide
  -- the store with the key in a record of it, which the search begins in
  have hPs : P (μv ++ [Obj.record [] []] ++ [Obj.record [".f4"] [some (.lit (.long (Int64.ofNat ge)))]] ++
      [Obj.record [".f3", ".f4"] [some (.lit (.long 0)), some (.lit (.long (Int64.ofNat ge)))]] ++
      [Obj.record [".f2", ".f3", ".f4"]
      [some w, some (.lit (.long 0)), some (.lit (.long (Int64.ofNat ge)))]]) := by
    refine spec.alloc _ _ _ (spec.alloc _ _ _ (spec.alloc _ _ _ (spec.alloc _ _ _ hPv
      ?_) ?_) ?_) ?_
    all_goals vals spec
  have hexts : Ext μv (μv ++ [Obj.record [] []] ++ [Obj.record [".f4"] [some (.lit (.long (Int64.ofNat ge)))]] ++
      [Obj.record [".f3", ".f4"] [some (.lit (.long 0)), some (.lit (.long (Int64.ofNat ge)))]] ++
      [Obj.record [".f2", ".f3", ".f4"]
      [some w, some (.lit (.long 0)), some (.lit (.long (Int64.ofNat ge)))]]) := by grows
  have hrs : nth? (μv ++ [Obj.record [] []] ++ [Obj.record [".f4"] [some (.lit (.long (Int64.ofNat ge)))]] ++
      [Obj.record [".f3", ".f4"] [some (.lit (.long 0)), some (.lit (.long (Int64.ofNat ge)))]] ++
      [Obj.record [".f2", ".f3", ".f4"]
      [some w, some (.lit (.long 0)), some (.lit (.long (Int64.ofNat ge)))]]) r = some (.array dcs) := hexts.nth hrv
  have hgs : nth? (μv ++ [Obj.record [] []] ++ [Obj.record [".f4"] [some (.lit (.long (Int64.ofNat ge)))]] ++
      [Obj.record [".f3", ".f4"] [some (.lit (.long 0)), some (.lit (.long (Int64.ofNat ge)))]] ++
      [Obj.record [".f2", ".f3", ".f4"]
      [some w, some (.lit (.long 0)), some (.lit (.long (Int64.ofNat ge)))]]) (μv ++ [Obj.record [] []] ++ [Obj.record [".f4"] [some (.lit (.long (Int64.ofNat ge)))]] ++
      [Obj.record [".f3", ".f4"] [some (.lit (.long 0)), some (.lit (.long (Int64.ofNat ge)))]]).length = some (Obj.record [".f2", ".f3", ".f4"]
      [some w, some (.lit (.long 0)), some (.lit (.long (Int64.ofNat ge)))]) :=
    nth?_append_length _ _
  have hrls : r ≤ (μv ++ [Obj.record [] []] ++ [Obj.record [".f4"] [some (.lit (.long (Int64.ofNat ge)))]] ++
      [Obj.record [".f3", ".f4"] [some (.lit (.long 0)), some (.lit (.long (Int64.ofNat ge)))]] ++
      [Obj.record [".f2", ".f3", ".f4"]
      [some w, some (.lit (.long 0)), some (.lit (.long (Int64.ofNat ge)))]]).length :=
    Nat.le_of_lt (nth?_lt _ _ _ hrs)
  have hcls : CellsClean (fun l => (μv ++ [Obj.record [] []] ++ [Obj.record [".f4"] [some (.lit (.long (Int64.ofNat ge)))]] ++
      [Obj.record [".f3", ".f4"] [some (.lit (.long 0)), some (.lit (.long (Int64.ofNat ge)))]] ++
      [Obj.record [".f2", ".f3", ".f4"]
      [some w, some (.lit (.long 0)), some (.lit (.long (Int64.ofNat ge)))]]).length ≤ l) dcs :=
    CellsClean.mono (fun l h => by
      simp only [List.length_append, List.length_cons, List.length_nil] at h
      show μv.length ≤ l
      omega) (hokv.closed hrv)
  -- the place of the key
  apply spec.to_let (hok := hokv) (ht := htv)
  · adv
    refine Reaches.let_ (lowerBoundU_runs (R := R) (r := r) hw hrs hgs
      (rfl : nth? [some w, some (.lit (.long 0)), some (.lit (.long (Int64.ofNat ge)))] 0 =
        some (some w)) hf.1 hcls (by omega) hd63 ge 0
      (Int64.ofNat ge) _ _ (by sta) (by grows) ?tr (by omega) (fun _ => by omega) (by omega))
      (fun μ' e' hq => Reaches.done ⟨e', hq, rfl⟩)
    refine Tr.snoc' (Tr.snoc' (Tr.refl _) ?_ ?_ hrls) ?_ ?_ hrls
    all_goals first
      | (intro M hM
         have hgo := cellsOk_nth _ _ _ (SoundM.ok_rec hM hgs (fun _ h => by cases h))
           (rfl : nth? [some w, some (.lit (.long 0)), some (.lit (.long (Int64.ofNat ge)))] 0 =
             some (some w))
         okk)
      | (intro hC
         have hgo := cellsCutOk_nth _ _ _ (hC _ _ hgs)
           (rfl : nth? [some w, some (.lit (.long 0)), some (.lit (.long (Int64.ofNat ge)))] 0 =
             some (some w))
         simp [Obj.cutOk, cellsCutOk, Term.cutOk, hgo]; done)
  intro μ2 e0 S2 hq hok2 ht2
  rcases hq with ⟨jv, rfl, hj1, hj2, hj3, hext2s, htr2⟩ | ⟨hq, bq, lsq, csq, kq, hbq, hnq⟩
  rotate_left
  · exact spec.at_unwritten (.let_ hq) (spec.recw _ _ _ _ _ hPs hbq hnq)
  have hext2 : Ext μv μ2 := hexts.trans hext2s
  have hP2 : P μ2 := spec.g.tr _ _ htr2 hPs
  obtain ⟨T2, hsub2, hnew2, hfr2⟩ : ∃ T2 : Nat → Prop, (∀ l, T l → T2 l) ∧
      (∀ l, T2 l → T l ∨ μv.length ≤ l) ∧ Framed T2 μ2 :=
    ⟨_, fun _ h => .inl h, fun _ h => h.imp id (·.1), hfrv.tail hokv hext2⟩
  have ha2 := hext2.nth hav
  have hr2 := hext2.nth hrv
  have hxs2 := hext2.nth hxsv
  have hK2 := hKv.ext hext2
  have hacl : CellsClean (fun l => μv.length ≤ l) _ := hokv.closed hav
  have hgc2 : gby.Clean T2 := (hgc.ext (hacl gby (by simp)) hnew2)
  have hfc2 : f.Clean T2 := (hfc.ext (hacl f (by simp)) hnew2)
  have hzc2 : z.Clean T2 := (hzc.ext (hacl z (by simp)) hnew2)
  have hcc2 : CellsClean T2 dcs := hcc.ext (hokv.closed hrv) hnew2
  have hxc2 : x.Clean T2 := hxc.ext (Term.Clean.mono (fun l (h : μv.length ≤ l) =>
    (by have := hok.1; omega : S.length ≤ l)) x hxt.closed) hnew2
  have hwc2 : w.Clean T2 := hwc.ext hwcl hnew2
  have hbase2 : ∀ l, Base l → T2 l := fun l h => hsub2 l (hbase l h)
  have hTxs2 : ¬ T2 xs := fun h => (hnew2 xs h).elim hTxs
    (fun h => by have := nth?_lt _ _ _ hxsv; omega)
  have hj0 : 0 ≤ jv.toInt := by omega
  have hsl : scs1.length = scs.length := hle1.1
  have hTr2 := hsub2 r hTr
  have hTa2 := hsub2 a hTa
  by_cases hje : jv = Int64.ofNat ge
  · -- a new group, after the others
    subst hje
    apply spec.to (μ1 := μ2 ++ [.record [] []] ++ [.record [".f1"] [some z]] ++
      [.record [".f0", ".f1"] [some x, some z]]) (hok := hok2) (ht := ht2)
    · adv
      exact Reaches.done ⟨rfl, rfl⟩
    rintro _ rfl S3 hok3 ht3
    refine spec.call_xy hVx hVz hm (C := fun t => .let_ t _) (EvalCtx.let_ _) hfr2 hfc2 hxc2
      hzc2 hbase2 hP2 hok3 ht3 ?_
    intro μ4 v S4 hv hP4 hfr4 heq4 hkept4 hlen4 hok4 ht4 hvc hVv
    obtain ⟨Av, hvt⟩ : ∃ Av, HasType S4 [] v Av := by
      cases ht4 with
      | let_ h _ => exact ⟨_, h⟩
    haveI : Closed v := hvt.closedTm
    have hvb : v.Clean (fun l => μ4.length ≤ l) := by rw [hok4.1]; exact hvt.closed
    have hwb : w.Clean (fun l => μ4.length ≤ l) :=
      Term.Clean.mono (fun l (h : μ4.length ≤ l) =>
        (by have := hext2.length_le; omega : μv.length ≤ l)) w hwcl
    have ha4 : nth? μ4 a = some (fgRec gby f xs i z r ge) := by
      rw [heq4 a hTa2]; exact ha2
    have hr4 : nth? μ4 r = some (.array dcs) := by rw [heq4 r hTr2]; exact hr2
    obtain ⟨scs4, hxs4, hle4⟩ := hkept4 xs scs1 hxs2
    have hK4 := hK2.kept hkept4
    have hgl : ge < dcs.length := by omega
    have hblank : nth? dcs (Int64.ofNat ge).toInt.toNat = some none := by
      rw [hgn]; exact hf.2 ge (Nat.le_refl _) hgl
    have hab : a ≠ μ4.length := Nat.ne_of_lt (nth?_lt _ _ _ ha4)
    have hrb : r ≠ μ4.length := Nat.ne_of_lt (nth?_lt _ _ _ hr4)
    apply spec.to (μ1 := μ4) (hok := hok4) (ht := ht4)
    · adv
      exact Reaches.done ⟨rfl, rfl⟩
    rintro _ rfl S5 hok5 ht5
    apply spec.by_step (.let_ (.rsetE (Step.cellNew (k := .checked) (ls := [".f0", ".f1"])
      hr4 hg0 hblank))) hok5 ht5
    rintro _ rfl S6 hok6 ht6
    have hb6 : nth? (setCell (μ4 ++ [.record [".f0", ".f1"] [none, none]]) r
        (Int64.ofNat ge).toInt.toNat (some (.loc μ4.length))) μ4.length =
        some (.record [".f0", ".f1"] [none, none]) :=
      (nth?_setCell_ne (Ne.symm hrb)).trans (nth?_append_length _ _)
    -- the key, a copy of it
    obtain ⟨B6, hrs6⟩ : ∃ B, HasType S6 [] (.rset (.loc μ4.length) ".f0" w) B := by
      cases ht6 with
      | let_ h _ => exact ⟨_, h⟩
    obtain ⟨b7, jb7, ls7, cs7, k7, d7, μ7, c7, hrr7, hb7, hi7, hd7, hcopy7, hst7⟩ :=
      rset_step hok6 hrs6 .loc hw
    cases hrr7
    obtain ⟨rfl, rfl⟩ : ls7 = [".f0", ".f1"] ∧ cs7 = [none, none] := by
      have h := Option.some.inj (hb7.symm.trans hb6)
      cases h
      exact ⟨rfl, rfl⟩
    obtain rfl : k7 = 0 := Option.some.inj (hi7.symm.trans
      (rfl : idx? (viewLabels [".f0", ".f1"] 0) ".f0" = some 0))
    obtain rfl : d7 = none := Option.some.inj (hd7.symm.trans rfl)
    have hext7 : Ext (setCell (μ4 ++ [.record [".f0", ".f1"] [none, none]]) r
        (Int64.ofNat ge).toInt.toNat (some (.loc μ4.length))) μ7 :=
      hcopy7.grows (fun d hd => by
        cases hd with
        | head => rfl
        | tail _ h => cases h)
    have hb7 : nth? μ7 μ4.length = some (.record [".f0", ".f1"] [none, none]) := hext7.nth hb6
    have ha7 : nth? μ7 a = some (fgRec gby f xs i z r ge) :=
      hext7.nth ((nth?_setCell_ne har).trans (nth?_append_left _ _ _ _ ha4))
    have hr7 : nth? μ7 r = some (.array (setNth dcs (Int64.ofNat ge).toInt.toNat
        (some (.loc μ4.length)))) :=
      hext7.nth (nth?_setCell_array (nth?_append_left _ _ _ _ hr4))
    apply spec.by_step (.let_ hst7) hok6 ht6
    rintro _ rfl S7 hok7 ht7
    have hcj : nth? (setNth dcs (Int64.ofNat ge).toInt.toNat (some (.loc μ4.length)))
        (Int64.ofNat ge).toInt.toNat = some (some (.loc μ4.length)) :=
      nth?_setNth_eq _ _ _ (by rw [hgn]; exact hgl)
    apply spec.to (hok := hok7) (ht := ht7)
    · adv
      exact Reaches.done ⟨rfl, rfl⟩
    rintro _ rfl S8 hok8 ht8
    obtain ⟨B8, hrs⟩ : ∃ B, HasType S8 [] (.rset (.loc μ4.length) ".f1" v) B := by
      cases ht8 with
      | let_ h _ => exact ⟨_, h⟩
    obtain ⟨b9, jb9, ls9, cs9, k9, d9, μ9, c9, hrr9, hb9, hi9, hd9, hcopy9, hst9⟩ :=
      rset_step hok8 hrs .loc hv
    cases hrr9
    rw [nth?_setCell_record hb7] at hb9
    cases hb9
    obtain rfl : k9 = 1 := Option.some.inj (hi9.symm.trans
      (rfl : idx? (viewLabels [".f0", ".f1"] 0) ".f1" = some 1))
    obtain rfl : d9 = none := Option.some.inj (hd9.symm.trans rfl)
    apply spec.by_step (.let_ hst9) hok8 ht8
    intro μ10 hμ10 S10 hok10 ht10
    have hP10 : P μ10 := by
      rw [← hμ10]
      exact spec.pair T2 S4 μ4 μ7 μ9 dcs _ w v c7 c9 hP4 hfr4 hok4 hbase2 hTr2 hr4 hVw hwc2 hwb
        hVv hvc hvb hcopy7 hcopy9
    obtain ⟨hfrA, hnb, hsA⟩ := Framed.append hfr4 (o := .record [".f0", ".f1"] [none, none])
      (CellsClean.cons_none (CellsClean.cons_none .nil))
    have hfrB := hfrA.setCell_marked (k := (Int64.ofNat ge).toInt.toNat)
      (c := some (.loc μ4.length)) hTr2
    obtain ⟨hfrC, hcC, hsC⟩ := hcopy7.framed hfrB (CellsClean.cons_none .nil)
      (CellsClean.cons_some hwc2 .nil)
    obtain ⟨hfrC', hsC'⟩ := hfrC.setCell (k := 0) (c := c7) hnb
      (fun u hu => by subst hu; exact hcC.head)
    obtain ⟨hfrD, hcD, hsD⟩ := hcopy9.framed hfrC' (CellsClean.cons_none .nil)
      (CellsClean.cons_some hvc .nil)
    obtain ⟨hfrE, hsE⟩ := hfrD.setCell (k := 1) (c := c9) hnb
      (fun u hu => by subst hu; exact hcD.head)
    have hfr10 : Framed T2 μ10 := hμ10 ▸ hfrE
    have hsame10 : ∀ l, T2 l → l ≠ r → nth? μ10 l = nth? μ4 l := by
      intro l hl hne
      rw [← hμ10]
      exact (hsE l hl).trans ((hsD l hl).trans ((hsC' l hl).trans ((hsC l hl).trans
        ((nth?_setCell_ne hne).trans (hsA l hl)))))
    have ha10 : nth? μ10 a = some (fgRec gby f xs i z r ge) := by
      rw [hsame10 a hTa2 har]; exact ha4
    have hr10 : nth? μ10 r = some (.array (setNth dcs ge (some (.loc μ4.length)))) := by
      rw [← hμ10]
      exact (hsE r hTr2).trans ((hsD r hTr2).trans ((hsC' r hTr2).trans ((hsC r hTr2).trans
        ((nth?_setCell_array (nth?_append_left _ _ _ _ hr4)).trans (by rw [hgn])))))
    have harr : ∀ l cs, l ≠ r → nth? μ4 l = some (.array cs) →
        nth? μ10 l = some (.array cs) := by
      intro l cs hne hl
      have hlb : l ≠ μ4.length := Nat.ne_of_lt (nth?_lt _ _ _ hl)
      rw [← hμ10, nth?_setCell_ne hlb]
      apply hcopy9.arrays
      rw [nth?_setCell_ne hlb]
      apply hcopy7.arrays
      rw [nth?_setCell_ne hne]
      exact nth?_append_left _ _ _ _ hl
    have hcc10 : CellsClean T2 (setNth dcs ge (some (.loc μ4.length))) :=
      Obj.Clean.setCell (o := .array dcs) (k := ge) hcc2 (fun u hu => by cases hu; exact hnb)
    exact fg_next spec hLv hgv hfv hzv hVg hVf hVz ih (.inr ⟨rfl, rfl⟩) ha10
      (harr xs scs4 hxr hxs4) hr10 (by have := hle4.1; omega) (by have := hle4.1; omega)
      (by omega) (by rw [length_setNth]; have := hle4.1; omega) (hf.set hgl _) hfr10 hTr2
      hTxs2 hgc2 hfc2 hzc2 hcc10 hbase2 hP10 (hK4.arrays harr) hok10 ht10
  · -- the group is there: one that is found has the key
    have hne : jv.toInt ≠ (Int64.ofNat ge).toInt := fun e => hje (Int64.toInt_inj.mp e)
    have hjlt : jv.toInt < ge := by
      by_cases hp : 0 < (Int64.ofNat ge).toInt
      · have := hj2 hp; omega
      · have := hj3 hp; subst this; omega
    obtain ⟨xj, hcj⟩ := hf.1 jv.toInt.toNat (by omega)
    have hxjv : Value xj := (hok2.arrCell hr2 hcj).1
    apply spec.to (μ1 := μ2) (hok := hok2) (ht := ht2)
    · adv
      exact Reaches.done ⟨rfl, rfl⟩
    rintro _ rfl S3 hok3 ht3
    obtain ⟨Ak, hpt⟩ : ∃ Ak, HasType S3 [] (.proj xj ".f0") Ak := by
      cases ht3 with
      | ite hc _ _ =>
        cases hc with
        | app _ harg =>
          cases harg with
          | argCons h0 _ => exact ⟨_, h0⟩
    obtain ⟨bj, jbj, lsj, csj, kj, hrrj, hbj2, hidj, hkeyj⟩ := proj_shape hok3 hxjv hpt
    rcases hkeyj with hnone | ⟨nk, hkj, hnkv, _⟩
    · exact spec.at_unwritten (by flt (Fault.projUnwritten hrrj hbj2 hidj hnone))
        (spec.recw _ _ _ _ _ hP2 hbj2 hnone)
    have hVnk : V nk := spec.rcell _ _ _ _ _ _ hP2 hbj2 hkj
    apply spec.to (hok := hok3) (ht := ht3)
    · adv
      apply Reaches.step (Step.ite (constFn_call .loc))
      adv
      exact Reaches.done ⟨rfl, rfl⟩
    intro μ3 hμ3 S4 hok4 ht4
    have hext3 : Ext μ2 μ3 := by rw [← hμ3]; grows
    have hP3 : P μ3 := by
      rw [← hμ3]
      refine spec.alloc _ _ _ (spec.alloc _ _ _ (spec.alloc _ _ _ hP2 ?_) ?_) ?_
      all_goals vals spec
    obtain ⟨T3, hsub3, hnew3, hfr3⟩ : ∃ T3 : Nat → Prop, (∀ l, T2 l → T3 l) ∧
        (∀ l, T3 l → T2 l ∨ μ2.length ≤ l) ∧ Framed T3 μ3 :=
      ⟨_, fun _ h => .inl h, fun _ h => h.imp id (·.1), hfr2.tail hok2 hext3⟩
    have hbj3 := hext3.nth hbj2
    have ha3 := hext3.nth ha2
    have hr3 := hext3.nth hr2
    have hxs3 := hext3.nth hxs2
    have hK3 := hK2.ext hext3
    have hacl2 : CellsClean (fun l => μ2.length ≤ l) _ := hok2.closed ha2
    have hgc3 : gby.Clean T3 := hgc2.ext (hacl2 gby (by simp)) hnew3
    have hfc3 : f.Clean T3 := hfc2.ext (hacl2 f (by simp)) hnew3
    have hzc3 : z.Clean T3 := hzc2.ext (hacl2 z (by simp)) hnew3
    have hcc3 : CellsClean T3 dcs := hcc2.ext (hok2.closed hr2) hnew3
    have hxc3 : x.Clean T3 := hxc2.ext (Term.Clean.mono (fun l (h : μ2.length ≤ l) =>
      (by have := hok.1; have := hext2.length_le; omega : S.length ≤ l)) x hxt.closed) hnew3
    have hbase3 : ∀ l, Base l → T3 l := fun l h => hsub3 l (hbase2 l h)
    have hTxs3 : ¬ T3 xs := fun h => (hnew3 xs h).elim hTxs2
      (fun h => by have := nth?_lt _ _ _ hxs2; omega)
    have hTr3 := hsub3 r hTr2
    have hTa3 := hsub3 a hTa2
    have EC := (EvalCtx.let_ (fgTail L a (.proj (.loc a) ".f6"))).comp
      ((EvalCtx.rsetV ".f1" hxjv).comp ((EvalCtx.appR hfv).comp
        ((EvalCtx.argConsR ".f0" hxv).comp (EvalCtx.argConsL ".f1" .recNil))))
    obtain ⟨B3, hpt3⟩ := EC.typed ht4
    obtain ⟨b3, jb3, ls3, cs3, k3, hrr3, hb3, hid3, hc3⟩ := proj_shape hok4 hxjv hpt3
    obtain ⟨rfl, rfl⟩ := hrrj.same hrr3
    rw [hbj3] at hb3
    cases hb3
    rcases hc3 with hc3 | ⟨old, hc3, holdv, S3', hok3', holdt⟩
    · exact spec.at_unwritten (EC.fault (Fault.projUnwritten hrrj hbj3 hid3 hc3))
        (spec.recw _ _ _ _ _ hP3 hbj3 hc3)
    apply spec.by_step (EC.step (Step.projRead hrrj hbj3 hid3 hc3)) hok4 ht4
    rintro _ rfl S5 hok5 ht5
    have hnbj : ¬ T3 bj := hrrj.clean (hcc3 xj (nth?_mem _ _ _ hcj))
    have holdc : old.Clean T3 :=
      (hfr3.clean bj _ hnbj hbj3 : CellsClean T3 csj) old (nth?_mem _ _ _ hc3)
    have hVold : V old := spec.rcell _ _ _ _ _ _ hP3 hbj3 hc3
    apply spec.to (μ1 := μ3 ++ [.record [] []] ++ [.record [".f1"] [some old]] ++
      [.record [".f0", ".f1"] [some x, some old]]) (hok := hok5) (ht := ht5)
    · adv
      exact Reaches.done ⟨rfl, rfl⟩
    rintro _ rfl S6 hok6 ht6
    refine spec.call_xy hVx hVold hm
      (C := fun t => .let_ (.rset xj ".f1" t) (fgTail L a (.proj (.loc a) ".f6")))
      ((EvalCtx.let_ _).comp (EvalCtx.rsetV ".f1" hxjv)) hfr3 hfc3 hxc3 holdc hbase3 hP3 hok6
      ht6 ?_
    intro μ6 v S7 hv hP6 hfr6 heq6 hkept6 hlen6 hok7 ht7 hvc hVv
    obtain ⟨B6, hrs⟩ : ∃ B, HasType S7 [] (.rset xj ".f1" v) B := by
      cases ht7 with
      | let_ h _ => exact ⟨_, h⟩
    obtain ⟨b7, jb7, ls7, cs7, k7, d7, μ7, c7, hrr7, hb7, hi7, hd7, hcopy7, hst7⟩ :=
      rset_step hok7 hrs hxjv hv
    obtain ⟨rfl, rfl⟩ := hrrj.same hrr7
    apply spec.by_step (.let_ hst7) hok7 ht7
    intro μ8 hμ8 S8 hok8 ht8
    have hP8 : P μ8 := hμ8 ▸ spec.upd _ _ _ _ _ _ _ hP6 hVv hcopy7
    have hd7c : CellsClean T3 [d7] := by
      intro u hu
      rw [List.mem_singleton] at hu
      exact (hfr6.clean bj _ hnbj hb7 : CellsClean T3 cs7) u (hu ▸ nth?_mem _ _ _ hd7)
    obtain ⟨hfr7, hc7c, hs7⟩ := hcopy7.framed hfr6 hd7c (CellsClean.cons_some hvc .nil)
    obtain ⟨hfr8, hs8⟩ := hfr7.setCell (k := k7 + jbj) (c := c7) hnbj
      (fun u hu => by subst hu; exact hc7c.head)
    have hsame8 : ∀ l, T3 l → nth? μ8 l = nth? μ3 l := fun l hl => by
      rw [← hμ8, hs8 l hl, hs7 l hl, heq6 l hl]
    have harr : ∀ l cs, nth? μ6 l = some (.array cs) → nth? μ8 l = some (.array cs) := by
      intro l cs hl
      rw [← hμ8, nth?_setCell_ne (ne_of_obj hl hb7 (fun e => by cases e))]
      exact hcopy7.arrays l cs hl
    obtain ⟨scs6, hxs6, hle6⟩ := hkept6 xs scs1 hxs3
    exact fg_next spec hLv hgv hfv hzv hVg hVf hVz ih (.inl ⟨rfl, rfl⟩)
      (by rw [hsame8 a hTa3]; exact ha3) (harr xs scs6 hxs6)
      (by rw [hsame8 r hTr3]; exact hr3) (by have := hle6.1; omega)
      (by have := hle6.1; omega) (by omega) (by have := hle6.1; omega) hf (hμ8 ▸ hfr8) hTr3
      hTxs3 hgc3 hfc3 hzc3 hcc3 hbase3 hP8
      ((hK3.kept hkept6).arrays (fun l cs _ h => harr l cs h)) hok8 ht8

set_option maxHeartbeats 8000000 in
/--
A turn of the loop that is not the last, where the cells of the new array
below `ge` are written and nothing is written to the rest: every run of it
is where the proof says a run should be, given that every run of the loop
from the next turn is.
-/
theorem fg_turnU (spec : FgSpec R r gby f NN Base μ0 V P Q) (hgv : Value gby) (hfv : Value f)
    {z : Term} (hzv : Value z) (hVg : V gby) (hVf : V f) (hVz : V z) {xs : Nat} (hxr : xs ≠ r)
    (hBx : ¬ Base xs) {m : Nat} (hm : m < NN) {k : Nat}
    (ih : ∀ (i ge : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty)
      (scs dcs : Cells),
      nth? μ a = some (fgRec gby f xs i z r ge) → nth? μ xs = some (.array scs) →
      nth? μ r = some (.array dcs) → scs.length - i ≤ k → i ≤ scs.length → ge ≤ i →
      scs.length = dcs.length → FilledTo ge dcs → Framed T μ → T r → T a → ¬ T xs →
      gby.Clean T → f.Clean T → z.Clean T → CellsClean T dcs → (∀ l, Base l → T l) → P μ →
      KeptBelow r μ0 μ → StoreOk S μ → HasType S [] (.app (foldGroupsIntU) (.loc a)) A →
      Good Q m μ (.app (foldGroupsIntU) (.loc a)))
    {i ge : Nat} {T : Nat → Prop} {μ : Store} {a : Nat} {S : Ctx} {A : Ty} {scs dcs : Cells}
    (ha : nth? μ a = some (fgRec gby f xs i z r ge)) (hxs : nth? μ xs = some (.array scs))
    (hr : nth? μ r = some (.array dcs)) (hk : scs.length - i ≤ k + 1) (hx : i < scs.length)
    (hge : ge ≤ i) (hlen : scs.length = dcs.length) (hf : FilledTo ge dcs) (hfr : Framed T μ)
    (hTr : T r) (hTa : T a) (hTxs : ¬ T xs) (hgc : gby.Clean T) (hfc : f.Clean T)
    (hzc : z.Clean T) (hcc : CellsClean T dcs) (hbase : ∀ l, Base l → T l) (hP : P μ)
    (hK : KeptBelow r μ0 μ) (hok : StoreOk S μ)
    (ht : HasType S [] (.app (foldGroupsIntU) (.loc a)) A) :
    Good Q m μ (.app (foldGroupsIntU) (.loc a)) := by
  have hx63 := hok.arr_lt hxs
  have hd63 := hok.arr_lt hr
  have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
  obtain ⟨hi0, hin⟩ := int64_ofNat_toInt (by omega : i < 2 ^ 63)
  obtain ⟨hg0, hgn⟩ := int64_ofNat_toInt (by omega : ge < 2 ^ 63)
  have hnex : ¬ Int64.ofNat i = Int64.ofNat dcs.length :=
    fun h => by have := int64_ofNat_inj (by omega) hd63 h; omega
  obtain ⟨cx, hcx⟩ := nth?_of_lt scs i hx
  cases cx with
  | none =>
    rw [← hin] at hcx
    refine spec.reaches (Φ := fun μ1 e1 => Fault .unwritten μ1 e1) ?_ hok ht ?_
    · apply Reaches.step foldGroupsIntU_call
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
    -- the key of the element
    apply spec.to (μ1 := μ ++ [.record [] []] ++ [.record [".f0"] [some x]]) (hok := hok)
      (ht := ht)
    · apply Reaches.step foldGroupsIntU_call
      adv
      exact Reaches.done ⟨rfl, rfl⟩
    rintro _ rfl S1 hok1 ht1
    obtain ⟨hfr1, hnar, _⟩ := Framed.append hfr (o := .record [] []) CellsClean.nil
    obtain ⟨hfrc, hnarg, _⟩ := Framed.append hfr1 (o := .record [".f0"] [some x])
      (CellsClean.cons_some hxc .nil)
    have hP1 : P (μ ++ [.record [] []] ++ [.record [".f0"] [some x]]) :=
      spec.alloc _ _ _ (spec.alloc _ _ _ hP (by vals spec)) (by vals spec)
    refine spec.good_call (.inl rfl) (C := fun t => .let_ t _) hm (EvalCtx.let_ _) hfrc
      ⟨hgc, hnarg⟩ hbase hP1 hok1 ht1 ?_
    intro μv w Sv hw hPv hfrv heq hkept hlenv hokv htv hwc hVw
    exact fg_keyedU (L := foldGroupsIntU) spec .fixfn hgv hfv hzv hVg hVf hVz hxr hm ih ha hxs hr
      hk hx hge hlen hf hTr hTa hTxs hgc hfc hzc hcc hbase hK hok hxv hxt hVx hxc (by grows) hw
      hPv hfrv heq hkept hlenv hokv htv hwc hVw

/--
`foldGroupsInt(gby, f, xs, i, z, gs, ge)`, where `gs` is the array being
filled, its cells below `ge` are written and nothing is written to the rest,
and the functions cannot reach `gs` or the loop's arguments: every run of
`m` steps or fewer is where the proof says a run should be.
-/
theorem fg_loopU (spec : FgSpec R r gby f NN Base μ0 V P Q) (hgv : Value gby) (hfv : Value f)
    {z : Term} (hzv : Value z) (hVg : V gby) (hVf : V f) (hVz : V z) {xs : Nat} (hxr : xs ≠ r)
    (hBx : ¬ Base xs) {m : Nat} (hm : m < NN) :
    ∀ (k i ge : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty)
      (scs dcs : Cells),
      nth? μ a = some (fgRec gby f xs i z r ge) → nth? μ xs = some (.array scs) →
      nth? μ r = some (.array dcs) → scs.length - i ≤ k → i ≤ scs.length → ge ≤ i →
      scs.length = dcs.length → FilledTo ge dcs → Framed T μ → T r → T a → ¬ T xs →
      gby.Clean T → f.Clean T → z.Clean T → CellsClean T dcs → (∀ l, Base l → T l) → P μ →
      KeptBelow r μ0 μ → StoreOk S μ → HasType S [] (.app (foldGroupsIntU) (.loc a)) A →
      Good Q m μ (.app (foldGroupsIntU) (.loc a)) := by
  intro k
  induction k with
  | zero =>
    intro i ge T μ a S A scs dcs ha hxs hr hk hi hge hlen hf hfr hTr hTa hTxs hgc hfc hzc hcc
      hbase hP hK hok ht
    exact fg_endU spec ha hxs hr (by omega) (by omega) hf hP hK hok ht
  | succ k ih =>
    intro i ge T μ a S A scs dcs ha hxs hr hk hi hge hlen hf hfr hTr hTa hTxs hgc hfc hzc hcc
      hbase hP hK hok ht
    by_cases hend : i = scs.length
    · exact fg_endU spec ha hxs hr (by omega) (by omega) hf hP hK hok ht
    · exact fg_turnU spec hgv hfv hzv hVg hVf hVz hxr hBx hm ih ha hxs hr hk (by omega) hge hlen
        hf hfr hTr hTa hTxs hgc hfc hzc hcc hbase hP hK hok ht

/-! ## From the call of `foldGroups` to the loop -/

set_option maxHeartbeats 8000000 in
/--
`foldGroups(gby, f, xs, z)`, where it has a type, up to its loop: the new
array is made, as long as the sequence, and nothing that was in the store is
changed; or a member of its argument was not written.
-/
theorem foldGroupsU_enter {S : Ctx} {μ : Store} {v : Term} {A : Ty} (hok : StoreOk S μ)
    (hv : Value v) (ht : HasType S [] (.app (foldGroupsUFn) v) A) :
    ∃ μf ef, Steps μ (fgStartU v) μf ef ∧
      ((∃ (b j : Nat) (ls : List String) (cs0 : Cells) (gby f z : Term) (xs a i0 i1 i2 i3 : Nat)
          (scs : Cells),
          RecRef v b j ∧ nth? μ b = some (.record ls cs0) ∧ nth? cs0 i0 = some (some gby) ∧
          nth? cs0 i1 = some (some f) ∧ nth? cs0 i2 = some (some (.loc xs)) ∧
          nth? cs0 i3 = some (some z) ∧ Value gby ∧ Value f ∧ Value z ∧
          nth? μ xs = some (.array scs) ∧
          ef = .app (foldGroupsIntU) (.loc a) ∧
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
      unfold foldGroupsUFn at hf'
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
    obtain ⟨X, hokX, htX⟩ := preservation (foldGroupsUFn_callv hv) hok ht0
    refine (?_ : Reaches μ (fgStartU v) _) (S ++ X) A hokX htX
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
`foldGroups` fills what it allocates, whatever it is handed: given that every
function of the registry does on shorter runs, which is what is known of the
runs of the two functions it calls.
-/
theorem foldGroupsU_FillsOwnRec (hR : ClosedFns R) : FillsOwnRec R (foldGroupsUFn) := by
  intro NN hrec T μ v S A hμ hfr _ hcl hv hok ht m μ' e' hm h'
  haveI : Closed v := by
    cases ht with
    | app _ ha => exact ha.closedTm
  cases h' with
  | refl => exact ⟨fun hq => hq.no_step (foldGroupsUFn_callv hv), fun hv' => by cases hv'⟩
  | @step m0 _ _ _ _ _ _ hs0 rest =>
    obtain ⟨rfl, rfl⟩ := (foldGroupsUFn_callv hv).det hs0
    obtain ⟨X, hokX, htX⟩ := preservation (foldGroupsUFn_callv hv) hok ht
    obtain ⟨μf, ef, hrun, hq⟩ := foldGroupsU_enter (R := R) hok hv ht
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
      have spec := fgSpec_fills (r := μ.length) hR hrec (T := T) hgok hfok μ
      exact fg_loopU spec hgv hfv hzv hgok hfok hzok (Nat.ne_of_lt hxlt)
        (fun h => h.elim hTxs (Nat.ne_of_lt hxlt)) (m := m2) (by omega) scs.length 0 0 _ μf a
        S2 A scs (List.replicate scs.length none) ha (by rw [hsame xs hxlt]; exact hxs) hnew
        (by omega) (Nat.zero_le _) (Nat.zero_le _) (by rw [List.length_replicate])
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
`foldGroups` keeps the arrays that were in the store, whatever it is handed:
the array whose length it sets is the one it made, and the functions it calls
keep them, given that every function of the registry does on shorter runs.
-/
theorem foldGroupsU_KeepsRec (hT : ClosedTerms R) : KeepsRec R (foldGroupsUFn) := by
  intro n ih μ v S A hμ _ hv hok ht k μ' w hk hs hw
  haveI : Closed v := by
    cases ht with
    | app _ ha => exact ha.closedTm
  cases hs with
  | refl => cases hw
  | @step k0 _ _ _ _ _ _ hs0 rest =>
    obtain ⟨rfl, rfl⟩ := (foldGroupsUFn_callv hv).det hs0
    obtain ⟨X, hokX, htX⟩ := preservation (foldGroupsUFn_callv hv) hok ht
    obtain ⟨μf, ef, hrun, hq⟩ := foldGroupsU_enter (R := R) hok hv ht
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
      have spec := fgSpec_keeps (r := μ.length) hT (NN := k0 + 1) ih hk hgcut hfcut
        (Nat.le_refl _)
      have hcln : ∀ (t : Term), t.Clean (fun l => μ.length ≤ l) →
          t.Clean (fun l => False ∨ (μ.length ≤ l ∧ l < μf.length)) := fun t h =>
        Term.Clean.or t (Term.Clean.mono (fun _ h => h.elim) t h)
          (Term.Clean.mono (fun _ h => h.1) t h)
      exact fg_loopU spec hgv hfv hzv hgcut hfcut hzcut (Nat.ne_of_lt hxlt) (Nat.ne_of_lt hxlt)
        (m := m2) (by omega) scs.length 0 0 _ μf a S2 A scs (List.replicate scs.length none) ha
        (by rw [hsame xs hxlt]; exact hxs) hnew (by omega) (Nat.zero_le _) (Nat.zero_le _)
        (by rw [List.length_replicate]) (FilledTo.new _) hfr2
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
`foldGroups` is never about to go outside an array, whatever it is handed, where its
run has only checked indexes: the length it sets is no more than the array it
made holds, and the functions it calls stay inside their arrays, given that every function of the registry does on shorter
runs.
-/
theorem foldGroupsU_InBoundsRec (hT : ClosedTerms R) (hK : ∀ F, R F → Keeps R F) :
    InBoundsRec R (foldGroupsUFn) := by
  intro n ih μ v S A hμ _ hv hok ht k μ' w hk hs hw hq'
  haveI : Closed v := by
    cases ht with
    | app _ ha => exact ha.closedTm
  cases hs with
  | refl => exact hq'.no_step (foldGroupsUFn_callv hv)
  | @step k0 _ _ _ _ _ _ hs0 rest =>
    obtain ⟨rfl, rfl⟩ := (foldGroupsUFn_callv hv).det hs0
    obtain ⟨X, hokX, htX⟩ := preservation (foldGroupsUFn_callv hv) hok ht
    obtain ⟨μf, ef, hrun, hq⟩ := foldGroupsU_enter (R := R) hok hv ht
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
      have spec := fgSpec_inBounds (r := μ.length) (μ := μ) hT hK (NN := k0 + 1) ih hk hgcut hfcut
      have hcln : ∀ (t : Term), t.Clean (fun l => μ.length ≤ l) →
          t.Clean (fun l => False ∨ (μ.length ≤ l ∧ l < μf.length)) := fun t h =>
        Term.Clean.or t (Term.Clean.mono (fun _ h => h.elim) t h)
          (Term.Clean.mono (fun _ h => h.1) t h)
      exact fg_loopU spec hgv hfv hzv hgcut hfcut hzcut (Nat.ne_of_lt hxlt) (Nat.ne_of_lt hxlt)
        (m := m2) (by omega) scs.length 0 0 _ μf a S2 A scs (List.replicate scs.length none) ha
        (by rw [hsame xs hxlt]; exact hxs) hnew (by omega) (Nat.zero_le _) (Nat.zero_le _)
        (by rw [List.length_replicate]) (FilledTo.new _) hfr2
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
