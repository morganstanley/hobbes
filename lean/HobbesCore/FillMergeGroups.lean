/-
`mergeGroups`: the loop that `preJoinBy` merges two sequences of groups with.
It writes the front of a new array and then sets the array's length to what
it wrote.

    mergeGroupsStep gxs i gys j r ri =
      if (i == length(gxs) and j == length(gys)) then
        do { unsafeSetLength(r, ri); return r }
      else if (i == length(gxs)) then
        do { r[ri] <- (gys[j].0, [], gys[j].1); return mergeGroupsStep(gxs, i, gys, j+1L, r, ri+1L) }
      else if (j == length(gys)) then
        do { r[ri] <- (gxs[i].0, gxs[i].1, []); return mergeGroupsStep(gxs, i+1L, gys, j, r, ri+1L) }
      else if (gxs[i].0 < gys[j].0) then (as where `j == length(gys)`)
      else if (gys[j].0 < gxs[i].0) then (as where `i == length(gxs)`)
      else
        do { r[ri] <- (gxs[i].0, gxs[i].1, gys[j].1);
             return mergeGroupsStep(gxs, i+1L, gys, j+1L, r, ri+1L) }
    mergeGroups gxs gys =
      mergeGroupsStep(gxs, 0L, gys, 0L, newArray(length(gxs)+length(gys)), 0L)

A cell of the new array is written whole: the key and the two groups are put
in a record, and the record is stored in the cell. What is shown is one run
of the loop: to the new array with every cell written, or to an error, or to
a read of what was not written, and that only where a cell of `gxs` or `gys`,
or a key or a group in one, was not written when the loop was called. The
run changes nothing that was in the store, and the array whose length it
sets is the new one.

`HobbesCore/RegistryMergeGroups.lean` takes the two things a function of the
registry has to be shown to do from it.
-/
import HobbesCore.FillSelectKeys
import HobbesCore.FillMerge

namespace HobbesCore

def mergeGroupsStep (K : Prim) : Term :=
  .fixfn (.let_ (.op2 (.cmp .eq .long) (.proj (.var 0) ".f1") (.alen (.proj (.var 0) ".f0")))
    (.let_ (.op2 (.cmp .eq .long) (.proj (.var 1) ".f3") (.alen (.proj (.var 1) ".f2")))
      (.ite (.ite (.var 1)
          (.var 0)
          (.lit (.bool false)))
        (.let_ (.acut (.proj (.var 2) ".f4") (.proj (.var 2) ".f5"))
          (.proj (.var 3) ".f4"))
        (.ite (.var 1)
          (.let_ (.aset .checked (.proj (.var 2) ".f4") (.proj (.var 2) ".f5") (.recCons ".f0" (.proj (.aidx .checked (.proj (.var 2) ".f2") (.proj (.var 2) ".f3")) ".f0") (.recCons ".f1" .arrNil (.recCons ".f2" (.proj (.aidx .checked (.proj (.var 2) ".f2") (.proj (.var 2) ".f3")) ".f1") .recNil))))
            (.app (.var 4)
              (.argCons ".f0" (.proj (.var 3) ".f0")
                (.argCons ".f1" (.proj (.var 3) ".f1")
                  (.argCons ".f2" (.proj (.var 3) ".f2")
                    (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.var 3) ".f3") (.lit (.long 1)))
                      (.argCons ".f4" (.proj (.var 3) ".f4")
                        (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.var 3) ".f5") (.lit (.long 1)))
                          .recNil))))))))
          (.ite (.var 0)
            (.let_ (.aset .checked (.proj (.var 2) ".f4") (.proj (.var 2) ".f5") (.recCons ".f0" (.proj (.aidx .checked (.proj (.var 2) ".f0") (.proj (.var 2) ".f1")) ".f0") (.recCons ".f1" (.proj (.aidx .checked (.proj (.var 2) ".f0") (.proj (.var 2) ".f1")) ".f1") (.recCons ".f2" .arrNil .recNil))))
              (.app (.var 4)
                (.argCons ".f0" (.proj (.var 3) ".f0")
                  (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.var 3) ".f1") (.lit (.long 1)))
                    (.argCons ".f2" (.proj (.var 3) ".f2")
                      (.argCons ".f3" (.proj (.var 3) ".f3")
                        (.argCons ".f4" (.proj (.var 3) ".f4")
                          (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.var 3) ".f5") (.lit (.long 1)))
                          .recNil))))))))
            (.ite (.op2 (.cmp .lt K) (.proj (.aidx .checked (.proj (.var 2) ".f0") (.proj (.var 2) ".f1")) ".f0") (.proj (.aidx .checked (.proj (.var 2) ".f2") (.proj (.var 2) ".f3")) ".f0"))
              (.let_ (.aset .checked (.proj (.var 2) ".f4") (.proj (.var 2) ".f5") (.recCons ".f0" (.proj (.aidx .checked (.proj (.var 2) ".f0") (.proj (.var 2) ".f1")) ".f0") (.recCons ".f1" (.proj (.aidx .checked (.proj (.var 2) ".f0") (.proj (.var 2) ".f1")) ".f1") (.recCons ".f2" .arrNil .recNil))))
                (.app (.var 4)
                  (.argCons ".f0" (.proj (.var 3) ".f0")
                    (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.var 3) ".f1") (.lit (.long 1)))
                      (.argCons ".f2" (.proj (.var 3) ".f2")
                        (.argCons ".f3" (.proj (.var 3) ".f3")
                          (.argCons ".f4" (.proj (.var 3) ".f4")
                          (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.var 3) ".f5") (.lit (.long 1)))
                          .recNil))))))))
              (.ite (.op2 (.cmp .lt K) (.proj (.aidx .checked (.proj (.var 2) ".f2") (.proj (.var 2) ".f3")) ".f0") (.proj (.aidx .checked (.proj (.var 2) ".f0") (.proj (.var 2) ".f1")) ".f0"))
                (.let_ (.aset .checked (.proj (.var 2) ".f4") (.proj (.var 2) ".f5") (.recCons ".f0" (.proj (.aidx .checked (.proj (.var 2) ".f2") (.proj (.var 2) ".f3")) ".f0") (.recCons ".f1" .arrNil (.recCons ".f2" (.proj (.aidx .checked (.proj (.var 2) ".f2") (.proj (.var 2) ".f3")) ".f1") .recNil))))
                  (.app (.var 4)
                    (.argCons ".f0" (.proj (.var 3) ".f0")
                      (.argCons ".f1" (.proj (.var 3) ".f1")
                        (.argCons ".f2" (.proj (.var 3) ".f2")
                          (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.var 3) ".f3") (.lit (.long 1)))
                          (.argCons ".f4" (.proj (.var 3) ".f4")
                          (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.var 3) ".f5") (.lit (.long 1)))
                          .recNil))))))))
                (.let_ (.aset .checked (.proj (.var 2) ".f4") (.proj (.var 2) ".f5") (.recCons ".f0" (.proj (.aidx .checked (.proj (.var 2) ".f0") (.proj (.var 2) ".f1")) ".f0") (.recCons ".f1" (.proj (.aidx .checked (.proj (.var 2) ".f0") (.proj (.var 2) ".f1")) ".f1") (.recCons ".f2" (.proj (.aidx .checked (.proj (.var 2) ".f2") (.proj (.var 2) ".f3")) ".f1") .recNil))))
                  (.app (.var 4)
                    (.argCons ".f0" (.proj (.var 3) ".f0")
                      (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.var 3) ".f1") (.lit (.long 1)))
                        (.argCons ".f2" (.proj (.var 3) ".f2")
                          (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.var 3) ".f3") (.lit (.long 1)))
                          (.argCons ".f4" (.proj (.var 3) ".f4")
                          (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.var 3) ".f5") (.lit (.long 1)))
                          .recNil)))))))))))))))

@[unfolds] theorem mergeGroupsStep_subst (K : Prim) (σ : Nat → Term) :
    (mergeGroupsStep K).subst σ = mergeGroupsStep K := rfl

@[unfolds] theorem mergeGroupsStep_rename (K : Prim) (ξ : Nat → Nat) :
    (mergeGroupsStep K).rename ξ = mergeGroupsStep K := rfl

theorem mergeGroupsStep_call {K : Prim} {μ : Store} {a : Nat} :
    Step μ (.app (mergeGroupsStep K) (.loc a)) μ
  (.let_ (.op2 (.cmp .eq .long) (.proj (.loc a) ".f1") (.alen (.proj (.loc a) ".f0")))
    (.let_ (.op2 (.cmp .eq .long) (.proj (.loc a) ".f3") (.alen (.proj (.loc a) ".f2")))
      (.ite (.ite (.var 1)
          (.var 0)
          (.lit (.bool false)))
        (.let_ (.acut (.proj (.loc a) ".f4") (.proj (.loc a) ".f5"))
          (.proj (.loc a) ".f4"))
        (.ite (.var 1)
          (.let_ (.aset .checked (.proj (.loc a) ".f4") (.proj (.loc a) ".f5") (.recCons ".f0" (.proj (.aidx .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f3")) ".f0") (.recCons ".f1" .arrNil (.recCons ".f2" (.proj (.aidx .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f3")) ".f1") .recNil))))
            (.app (mergeGroupsStep K)
              (.argCons ".f0" (.proj (.loc a) ".f0")
                (.argCons ".f1" (.proj (.loc a) ".f1")
                  (.argCons ".f2" (.proj (.loc a) ".f2")
                    (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1)))
                      (.argCons ".f4" (.proj (.loc a) ".f4")
                        (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.loc a) ".f5") (.lit (.long 1)))
                          .recNil))))))))
          (.ite (.var 0)
            (.let_ (.aset .checked (.proj (.loc a) ".f4") (.proj (.loc a) ".f5") (.recCons ".f0" (.proj (.aidx .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f1")) ".f0") (.recCons ".f1" (.proj (.aidx .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f1")) ".f1") (.recCons ".f2" .arrNil .recNil))))
              (.app (mergeGroupsStep K)
                (.argCons ".f0" (.proj (.loc a) ".f0")
                  (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.loc a) ".f1") (.lit (.long 1)))
                    (.argCons ".f2" (.proj (.loc a) ".f2")
                      (.argCons ".f3" (.proj (.loc a) ".f3")
                        (.argCons ".f4" (.proj (.loc a) ".f4")
                          (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.loc a) ".f5") (.lit (.long 1)))
                          .recNil))))))))
            (.ite (.op2 (.cmp .lt K) (.proj (.aidx .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f1")) ".f0") (.proj (.aidx .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f3")) ".f0"))
              (.let_ (.aset .checked (.proj (.loc a) ".f4") (.proj (.loc a) ".f5") (.recCons ".f0" (.proj (.aidx .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f1")) ".f0") (.recCons ".f1" (.proj (.aidx .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f1")) ".f1") (.recCons ".f2" .arrNil .recNil))))
                (.app (mergeGroupsStep K)
                  (.argCons ".f0" (.proj (.loc a) ".f0")
                    (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.loc a) ".f1") (.lit (.long 1)))
                      (.argCons ".f2" (.proj (.loc a) ".f2")
                        (.argCons ".f3" (.proj (.loc a) ".f3")
                          (.argCons ".f4" (.proj (.loc a) ".f4")
                          (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.loc a) ".f5") (.lit (.long 1)))
                          .recNil))))))))
              (.ite (.op2 (.cmp .lt K) (.proj (.aidx .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f3")) ".f0") (.proj (.aidx .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f1")) ".f0"))
                (.let_ (.aset .checked (.proj (.loc a) ".f4") (.proj (.loc a) ".f5") (.recCons ".f0" (.proj (.aidx .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f3")) ".f0") (.recCons ".f1" .arrNil (.recCons ".f2" (.proj (.aidx .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f3")) ".f1") .recNil))))
                  (.app (mergeGroupsStep K)
                    (.argCons ".f0" (.proj (.loc a) ".f0")
                      (.argCons ".f1" (.proj (.loc a) ".f1")
                        (.argCons ".f2" (.proj (.loc a) ".f2")
                          (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1)))
                          (.argCons ".f4" (.proj (.loc a) ".f4")
                          (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.loc a) ".f5") (.lit (.long 1)))
                          .recNil))))))))
                (.let_ (.aset .checked (.proj (.loc a) ".f4") (.proj (.loc a) ".f5") (.recCons ".f0" (.proj (.aidx .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f1")) ".f0") (.recCons ".f1" (.proj (.aidx .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f1")) ".f1") (.recCons ".f2" (.proj (.aidx .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f3")) ".f1") .recNil))))
                  (.app (mergeGroupsStep K)
                    (.argCons ".f0" (.proj (.loc a) ".f0")
                      (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.loc a) ".f1") (.lit (.long 1)))
                        (.argCons ".f2" (.proj (.loc a) ".f2")
                          (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1)))
                          (.argCons ".f4" (.proj (.loc a) ".f4")
                          (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.loc a) ".f5") (.lit (.long 1)))
                          .recNil))))))))))))))) :=
  Step.betaFix .loc

/-- `mergeGroups` at keys of the primitive type `K`. -/
def mergeGroupsG (K : Prim) : Term :=
  .fixfn (.app (mergeGroupsStep K)
    (.argCons ".f0" (.proj (.var 0) ".f0")
      (.argCons ".f1" (.lit (.long 0))
        (.argCons ".f2" (.proj (.var 0) ".f1")
          (.argCons ".f3" (.lit (.long 0))
            (.argCons ".f4" (.anew (.op2 (.arith .add .long) (.alen (.proj (.var 0) ".f0")) (.alen (.proj (.var 0) ".f1"))))
              (.argCons ".f5" (.lit (.long 0))
                .recNil)))))))

/-- `mergeGroups` at keys that are `long`. -/
def mergeGroupsFn : Term := mergeGroupsG .long

@[unfolds] theorem mergeGroupsG_subst (K : Prim) (σ : Nat → Term) :
    (mergeGroupsG K).subst σ = mergeGroupsG K := rfl

@[unfolds] theorem mergeGroupsG_rename (K : Prim) (ξ : Nat → Nat) :
    (mergeGroupsG K).rename ξ = mergeGroupsG K := rfl

theorem mergeGroupsFn_call {K : Prim} {μ : Store} {a : Nat} :
    Step μ (.app (mergeGroupsG K) (.loc a)) μ
  (.app (mergeGroupsStep K)
    (.argCons ".f0" (.proj (.loc a) ".f0")
      (.argCons ".f1" (.lit (.long 0))
        (.argCons ".f2" (.proj (.loc a) ".f1")
          (.argCons ".f3" (.lit (.long 0))
            (.argCons ".f4" (.anew (.op2 (.arith .add .long) (.alen (.proj (.loc a) ".f0")) (.alen (.proj (.loc a) ".f1"))))
              (.argCons ".f5" (.lit (.long 0))
                .recNil))))))) :=
  Step.betaFix .loc

theorem mergeGroupsFn_callv {K : Prim} {μ : Store} {v : Term} (hv : Value v) [Closed v] :
    Step μ (.app (mergeGroupsG K) v) μ
  (.app (mergeGroupsStep K)
    (.argCons ".f0" (.proj v ".f0")
      (.argCons ".f1" (.lit (.long 0))
        (.argCons ".f2" (.proj v ".f1")
          (.argCons ".f3" (.lit (.long 0))
            (.argCons ".f4" (.anew (.op2 (.arith .add .long) (.alen (.proj v ".f0")) (.alen (.proj v ".f1"))))
              (.argCons ".f5" (.lit (.long 0))
                .recNil))))))) := by
  have h : Step μ (.app (mergeGroupsG K) v) μ _ := Step.betaFix hv
  simp only [unfolds] at h
  exact h

variable {R : Term → Prop} {r : Nat} {K : Prim}

/-- The record of the loop's arguments. -/
abbrev mgRec (xs xi ys yi r ri : Nat) : Obj :=
  .record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5"]
    [some (.loc xs), some (.lit (.long (Int64.ofNat xi))), some (.loc ys),
      some (.lit (.long (Int64.ofNat yi))), some (.loc r), some (.lit (.long (Int64.ofNat ri)))]

/-- A cell of the array at `r` written with a value that is written. -/
theorem Tr.cell {μ μ1 : Store} {k : Nat} {v : Term} (h : Tr R r μ μ1) (hv : v.Ok R)
    (hc : v.cutOk R = true) : Tr R r μ (setCell μ1 r k (some v)) :=
  ⟨fun M hM => (h.1 M hM).setCell ⟨hv, trivial⟩,
    fun hC => (h.2.1 hC).setCell (by simp [cellsCutOk, hc]),
    fun l hl => (nth?_setCell_ne (Nat.ne_of_lt hl)).trans (h.2.2.1 l hl),
    by rw [length_setCell]; exact h.2.2.2⟩

/-- The store through the objects added to it and the writes to the array at `r`. -/
syntax "trw" : tactic
macro_rules | `(tactic| trw) => `(tactic| first
  | exact Tr.refl _
  | (apply Tr.snoc; trw; okk; (first | rfl | (simp [Obj.cutOk, cellsCutOk, Term.cutOk]; done));
     assumption)
  | (apply Tr.cell; trw; (first | trivial | okk); rfl))

/--
Each written cell is a group that was in the store below `r`: its key is a
`long` or was not written, and its members are an array that was in the
store below `r` or were not written.
-/
def GroupCells (K : Prim) (μ0 : Store) (r : Nat) (scs : Cells) : Prop :=
  ∀ m x, nth? scs m = some (some x) →
    ∃ (b jb : Nat) (ls : List String) (cs : Cells) (k0 k1 : Nat),
      RecRef x b jb ∧ b < r ∧ nth? μ0 b = some (.record ls cs) ∧
      idx? (viewLabels ls jb) ".f0" = some k0 ∧
      (nth? cs (k0 + jb) = some none ∨ ∃ c, nth? cs (k0 + jb) = some (some (.lit c)) ∧ c.prim = K) ∧
      idx? (viewLabels ls jb) ".f1" = some k1 ∧
      (nth? cs (k1 + jb) = some none ∨
        ∃ g gcs, nth? cs (k1 + jb) = some (some (.loc g)) ∧ g < r ∧
          nth? μ0 g = some (.array gcs))

/-- Every cell of the array is written, and every member of each group. -/
def GroupsWritten (μ0 : Store) (scs : Cells) : Prop :=
  Written scs ∧
    ∀ m x b jb ls cs l k, nth? scs m = some (some x) → RecRef x b jb →
      nth? μ0 b = some (.record ls cs) → idx? (viewLabels ls jb) l = some k →
      nth? cs (k + jb) ≠ some none

set_option maxHeartbeats 16000000 in
/--
`mergeGroupsStep(gxs, i, gys, j, r, ri)`, where `r` is as long as the two
arrays together, its cells below `ri` are written and nothing is written to
the rest, and `ri` is no more than `i + j`: it runs to the end with `r` made
its first cells, every one written, or to an error, or to a read of a cell,
a key or a group that was not written. Nothing below `r` in the store is
changed.
-/
theorem mergeGroupsStep_runs {xs ys : Nat} {scs ycs : Cells} {μ0 : Store}
    (hK : K.isArith = true)
    (hxr : xs < r) (hyr : ys < r) (hgxs : GroupCells K μ0 r scs) (hgys : GroupCells K μ0 r ycs) :
    ∀ (k xi yi ri : Nat) (μ : Store) (a : Nat) (dcs : Cells),
      nth? μ a = some (mgRec xs xi ys yi r ri) →
      nth? μ xs = some (.array scs) → nth? μ ys = some (.array ycs) →
      nth? μ r = some (.array dcs) →
      (∀ l, l < r → nth? μ l = nth? μ0 l) → r ≤ μ.length →
      xi ≤ scs.length → yi ≤ ycs.length → ri ≤ xi + yi →
      dcs.length = scs.length + ycs.length → FilledTo ri dcs →
      (scs.length - xi) + (ycs.length - yi) ≤ k →
      Reaches μ (.app (mergeGroupsStep K) (.loc a)) (fun μ' e' =>
        (e' = .loc r ∧ (∃ dcs', nth? μ' r = some (.array dcs') ∧ Written dcs') ∧ Tr R r μ μ') ∨
        Fault .error μ' e' ∨
        (Fault .unwritten μ' e' ∧ ¬ (GroupsWritten μ0 scs ∧ GroupsWritten μ0 ycs))) := by
  intro k
  induction k using Nat.strongRecOn with
  | _ k ih =>
    intro xi yi ri μ a dcs ha hxs hys hr hsame hrl hxi hyi hri hlen hf hm
    apply Reaches.typed; intro S hok
    have hx63 := hok.arr_lt hxs
    have hy63 := hok.arr_lt hys
    have hd63 := hok.arr_lt hr
    obtain ⟨hx0, hxn⟩ := int64_ofNat_toInt (by omega : xi < 2 ^ 63)
    obtain ⟨hy0, hyn⟩ := int64_ofNat_toInt (by omega : yi < 2 ^ 63)
    obtain ⟨hr0, hrn⟩ := int64_ofNat_toInt (by omega : ri < 2 ^ 63)
    have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
    have hxsr : xs ≠ r := Nat.ne_of_lt hxr
    have hysr : ys ≠ r := Nat.ne_of_lt hyr
    apply Reaches.step mergeGroupsStep_call
    by_cases hxe : xi = scs.length
    · by_cases hye : yi = ycs.length
      · -- both read to their ends: the array is made the cells that were written
        have hri' : ri ≤ dcs.length := by omega
        have har' : nth? (setNth μ r (.array (dcs.take ri))) a = some (mgRec xs xi ys yi r ri) := by
          rw [nth?_setNth_ne μ r a _ har]; exact ha
        adv
        apply Reaches.step (.let_ (.cut hr hr0 (by rw [hrn]; exact hri')))
        rw [hrn]
        adv
        exact Reaches.done (.inl ⟨rfl, ⟨_, nth?_setNth_eq _ _ _ (nth?_lt _ _ _ hr), hf.take hri'⟩,
          Tr.cut hr _⟩)
      · -- the first is read to its end: the group of the second, with none of the first
        have hyl : yi < ycs.length := by omega
        have hney : ¬ Int64.ofNat yi = Int64.ofNat ycs.length :=
          fun h => hye (int64_ofNat_inj (by omega) hy63 h)
        obtain ⟨cy, hcy0⟩ := nth?_of_lt ycs yi hyl
        rcases cy with _ | y
        · have hcy : nth? ycs (Int64.ofNat yi).toInt.toNat = some none := by
            rw [hyn]; exact hcy0
          adv
          refine Reaches.done (.inr (.inr ⟨by flt (Fault.readUnwritten (k := .checked) hys hy0 hcy),
            fun hW => ?_⟩))
          obtain ⟨w, hw⟩ := hW.2.1 _ hyl
          rw [hcy0] at hw
          cases hw
        have hcy : nth? ycs (Int64.ofNat yi).toInt.toNat = some (some y) := by
          rw [hyn]; exact hcy0
        obtain ⟨py, jy, lsy, csy, ky0, ky1, hry, hpyr, hpy0, hiy0, hky, hiy1, hgy⟩ :=
          hgys _ y hcy0
        have hpy : nth? μ py = some (.record lsy csy) := (hsame py hpyr).trans hpy0
        rcases hky with hky | ⟨ny, hky, hnyp⟩
        · adv
          exact Reaches.done (.inr (.inr ⟨by flt (Fault.projUnwritten hry hpy hiy0 hky),
            fun hW => hW.2.2 _ _ _ _ _ _ _ _ hcy0 hry hpy0 hiy0 hky⟩))

        rcases hgy with hgy | ⟨gy, gcsy, hgy, hgyr, hgya0⟩
        · have hpy' : nth? (μ ++ [Obj.array []]) py = some (.record lsy csy) := by sto
          adv
          exact Reaches.done (.inr (.inr ⟨by flt (Fault.projUnwritten hry hpy' hiy1 hgy),
            fun hW => hW.2.2 _ _ _ _ _ _ _ _ hcy0 hry hpy0 hiy1 hgy⟩))
        have hgya : nth? μ gy = some (.array gcsy) := (hsame gy hgyr).trans hgya0

        have hrlt : ri < dcs.length := by omega
        have hblank : nth? dcs (Int64.ofNat ri).toInt.toNat = some none := by
          rw [hrn]; exact hf.2 ri (Nat.le_refl _) hrlt
        adv
        refine (ih (k - 1) (by omega) (xi) (yi + 1) (ri + 1) _ _
          _ ?ha ?hxs ?hys (by sto) ?hsame ?hrl
          (by omega) (by omega) (by omega) ?hlen ?hf (by omega)).imp ?post
        case ha => simp only [mgRec, int64_ofNat_succ']; sto
        case hxs => sto
        case hys => sto
        case hsame =>
          intro l hl
          exact ((by trw : Tr R r μ _).2.2.1 l hl).trans (hsame l hl)
        case hrl => exact Nat.le_trans hrl (by trw : Tr R r μ _).2.2.2
        case hlen => rw [length_setNth]; exact hlen
        case hf => rw [hrn]; exact hf.set hrlt _
        case post =>
          intro μ' e' hq
          rcases hq with ⟨h1, h2, h3⟩ | hq | hq
          · exact .inl ⟨h1, h2, (by trw : Tr R r μ _).trans h3⟩
          · exact .inr (.inl hq)
          · exact .inr (.inr hq)
    · have hxl : xi < scs.length := by omega
      have hnex : ¬ Int64.ofNat xi = Int64.ofNat scs.length :=
        fun h => hxe (int64_ofNat_inj (by omega) hx63 h)
      by_cases hye : yi = ycs.length
      · -- the second is read to its end: the group of the first, with none of the second
        obtain ⟨cx, hcx0⟩ := nth?_of_lt scs xi hxl
        rcases cx with _ | x
        · have hcx : nth? scs (Int64.ofNat xi).toInt.toNat = some none := by
            rw [hxn]; exact hcx0
          adv
          refine Reaches.done (.inr (.inr ⟨by flt (Fault.readUnwritten (k := .checked) hxs hx0 hcx),
            fun hW => ?_⟩))
          obtain ⟨w, hw⟩ := hW.1.1 _ hxl
          rw [hcx0] at hw
          cases hw
        have hcx : nth? scs (Int64.ofNat xi).toInt.toNat = some (some x) := by
          rw [hxn]; exact hcx0
        obtain ⟨px, jx, lsx, csx, kx0, kx1, hrx, hpxr, hpx0, hix0, hkx, hix1, hgx⟩ :=
          hgxs _ x hcx0
        have hpx : nth? μ px = some (.record lsx csx) := (hsame px hpxr).trans hpx0
        rcases hkx with hkx | ⟨nx, hkx, hnxp⟩
        · adv
          exact Reaches.done (.inr (.inr ⟨by flt (Fault.projUnwritten hrx hpx hix0 hkx),
            fun hW => hW.1.2 _ _ _ _ _ _ _ _ hcx0 hrx hpx0 hix0 hkx⟩))

        rcases hgx with hgx | ⟨gx, gcsx, hgx, hgxr, hgxa0⟩
        · adv
          exact Reaches.done (.inr (.inr ⟨by flt (Fault.projUnwritten hrx hpx hix1 hgx),
            fun hW => hW.1.2 _ _ _ _ _ _ _ _ hcx0 hrx hpx0 hix1 hgx⟩))
        have hgxa : nth? μ gx = some (.array gcsx) := (hsame gx hgxr).trans hgxa0

        have hrlt : ri < dcs.length := by omega
        have hblank : nth? dcs (Int64.ofNat ri).toInt.toNat = some none := by
          rw [hrn]; exact hf.2 ri (Nat.le_refl _) hrlt
        adv
        refine (ih (k - 1) (by omega) (xi + 1) (yi) (ri + 1) _ _
          _ ?ha ?hxs ?hys (by sto) ?hsame ?hrl
          (by omega) (by omega) (by omega) ?hlen ?hf (by omega)).imp ?post
        case ha => simp only [mgRec, int64_ofNat_succ']; sto
        case hxs => sto
        case hys => sto
        case hsame =>
          intro l hl
          exact ((by trw : Tr R r μ _).2.2.1 l hl).trans (hsame l hl)
        case hrl => exact Nat.le_trans hrl (by trw : Tr R r μ _).2.2.2
        case hlen => rw [length_setNth]; exact hlen
        case hf => rw [hrn]; exact hf.set hrlt _
        case post =>
          intro μ' e' hq
          rcases hq with ⟨h1, h2, h3⟩ | hq | hq
          · exact .inl ⟨h1, h2, (by trw : Tr R r μ _).trans h3⟩
          · exact .inr (.inl hq)
          · exact .inr (.inr hq)
      · have hyl : yi < ycs.length := by omega
        have hney : ¬ Int64.ofNat yi = Int64.ofNat ycs.length :=
          fun h => hye (int64_ofNat_inj (by omega) hy63 h)
        obtain ⟨cx, hcx0⟩ := nth?_of_lt scs xi hxl
        rcases cx with _ | x
        · have hcx : nth? scs (Int64.ofNat xi).toInt.toNat = some none := by
            rw [hxn]; exact hcx0
          adv
          refine Reaches.done (.inr (.inr ⟨by flt (Fault.readUnwritten (k := .checked) hxs hx0 hcx),
            fun hW => ?_⟩))
          obtain ⟨w, hw⟩ := hW.1.1 _ hxl
          rw [hcx0] at hw
          cases hw
        have hcx : nth? scs (Int64.ofNat xi).toInt.toNat = some (some x) := by
          rw [hxn]; exact hcx0
        obtain ⟨px, jx, lsx, csx, kx0, kx1, hrx, hpxr, hpx0, hix0, hkx, hix1, hgx⟩ :=
          hgxs _ x hcx0
        have hpx : nth? μ px = some (.record lsx csx) := (hsame px hpxr).trans hpx0
        rcases hkx with hkx | ⟨nx, hkx, hnxp⟩
        · adv
          exact Reaches.done (.inr (.inr ⟨by flt (Fault.projUnwritten hrx hpx hix0 hkx),
            fun hW => hW.1.2 _ _ _ _ _ _ _ _ hcx0 hrx hpx0 hix0 hkx⟩))

        obtain ⟨cy, hcy0⟩ := nth?_of_lt ycs yi hyl
        rcases cy with _ | y
        · have hcy : nth? ycs (Int64.ofNat yi).toInt.toNat = some none := by
            rw [hyn]; exact hcy0
          adv
          refine Reaches.done (.inr (.inr ⟨by flt (Fault.readUnwritten (k := .checked) hys hy0 hcy),
            fun hW => ?_⟩))
          obtain ⟨w, hw⟩ := hW.2.1 _ hyl
          rw [hcy0] at hw
          cases hw
        have hcy : nth? ycs (Int64.ofNat yi).toInt.toNat = some (some y) := by
          rw [hyn]; exact hcy0
        obtain ⟨py, jy, lsy, csy, ky0, ky1, hry, hpyr, hpy0, hiy0, hky, hiy1, hgy⟩ :=
          hgys _ y hcy0
        have hpy : nth? μ py = some (.record lsy csy) := (hsame py hpyr).trans hpy0
        rcases hky with hky | ⟨ny, hky, hnyp⟩
        · adv
          exact Reaches.done (.inr (.inr ⟨by flt (Fault.projUnwritten hry hpy hiy0 hky),
            fun hW => hW.2.2 _ _ _ _ _ _ _ _ hcy0 hry hpy0 hiy0 hky⟩))
        obtain ⟨b1, hb1⟩ := cmp_defined .lt hK hnxp hnyp
        obtain ⟨b2, hb2⟩ := cmp_defined .lt hK hnyp hnxp
        by_cases hlt1 : b1 = true
        · -- the key of the first is less
          subst hlt1
          rcases hgx with hgx | ⟨gx, gcsx, hgx, hgxr, hgxa0⟩
          · adv
            exact Reaches.done (.inr (.inr ⟨by flt (Fault.projUnwritten hrx hpx hix1 hgx),
              fun hW => hW.1.2 _ _ _ _ _ _ _ _ hcx0 hrx hpx0 hix1 hgx⟩))
          have hgxa : nth? μ gx = some (.array gcsx) := (hsame gx hgxr).trans hgxa0

          have hrlt : ri < dcs.length := by omega
          have hblank : nth? dcs (Int64.ofNat ri).toInt.toNat = some none := by
            rw [hrn]; exact hf.2 ri (Nat.le_refl _) hrlt
          adv
          refine (ih (k - 1) (by omega) (xi + 1) (yi) (ri + 1) _ _
            _ ?ha ?hxs ?hys (by sto) ?hsame ?hrl
            (by omega) (by omega) (by omega) ?hlen ?hf (by omega)).imp ?post
          case ha => simp only [mgRec, int64_ofNat_succ']; sto
          case hxs => sto
          case hys => sto
          case hsame =>
            intro l hl
            exact ((by trw : Tr R r μ _).2.2.1 l hl).trans (hsame l hl)
          case hrl => exact Nat.le_trans hrl (by trw : Tr R r μ _).2.2.2
          case hlen => rw [length_setNth]; exact hlen
          case hf => rw [hrn]; exact hf.set hrlt _
          case post =>
            intro μ' e' hq
            rcases hq with ⟨h1, h2, h3⟩ | hq | hq
            · exact .inl ⟨h1, h2, (by trw : Tr R r μ _).trans h3⟩
            · exact .inr (.inl hq)
            · exact .inr (.inr hq)
        · rw [Bool.not_eq_true] at hlt1
          subst hlt1
          by_cases hlt2 : b2 = true
          · -- the key of the second is less
            subst hlt2
            rcases hgy with hgy | ⟨gy, gcsy, hgy, hgyr, hgya0⟩
            · have hpy' : nth? (μ ++ [Obj.array []]) py = some (.record lsy csy) := by sto
              adv
              exact Reaches.done (.inr (.inr ⟨by flt (Fault.projUnwritten hry hpy' hiy1 hgy),
                fun hW => hW.2.2 _ _ _ _ _ _ _ _ hcy0 hry hpy0 hiy1 hgy⟩))
            have hgya : nth? μ gy = some (.array gcsy) := (hsame gy hgyr).trans hgya0

            have hrlt : ri < dcs.length := by omega
            have hblank : nth? dcs (Int64.ofNat ri).toInt.toNat = some none := by
              rw [hrn]; exact hf.2 ri (Nat.le_refl _) hrlt
            adv
            refine (ih (k - 1) (by omega) (xi) (yi + 1) (ri + 1) _ _
              _ ?ha ?hxs ?hys (by sto) ?hsame ?hrl
              (by omega) (by omega) (by omega) ?hlen ?hf (by omega)).imp ?post
            case ha => simp only [mgRec, int64_ofNat_succ']; sto
            case hxs => sto
            case hys => sto
            case hsame =>
              intro l hl
              exact ((by trw : Tr R r μ _).2.2.1 l hl).trans (hsame l hl)
            case hrl => exact Nat.le_trans hrl (by trw : Tr R r μ _).2.2.2
            case hlen => rw [length_setNth]; exact hlen
            case hf => rw [hrn]; exact hf.set hrlt _
            case post =>
              intro μ' e' hq
              rcases hq with ⟨h1, h2, h3⟩ | hq | hq
              · exact .inl ⟨h1, h2, (by trw : Tr R r μ _).trans h3⟩
              · exact .inr (.inl hq)
              · exact .inr (.inr hq)
          · -- the same key: the two groups together
            rw [Bool.not_eq_true] at hlt2
            subst hlt2
            rcases hgx with hgx | ⟨gx, gcsx, hgx, hgxr, hgxa0⟩
            · adv
              exact Reaches.done (.inr (.inr ⟨by flt (Fault.projUnwritten hrx hpx hix1 hgx),
                fun hW => hW.1.2 _ _ _ _ _ _ _ _ hcx0 hrx hpx0 hix1 hgx⟩))
            have hgxa : nth? μ gx = some (.array gcsx) := (hsame gx hgxr).trans hgxa0

            rcases hgy with hgy | ⟨gy, gcsy, hgy, hgyr, hgya0⟩
            · adv
              exact Reaches.done (.inr (.inr ⟨by flt (Fault.projUnwritten hry hpy hiy1 hgy),
                fun hW => hW.2.2 _ _ _ _ _ _ _ _ hcy0 hry hpy0 hiy1 hgy⟩))
            have hgya : nth? μ gy = some (.array gcsy) := (hsame gy hgyr).trans hgya0

            have hrlt : ri < dcs.length := by omega
            have hblank : nth? dcs (Int64.ofNat ri).toInt.toNat = some none := by
              rw [hrn]; exact hf.2 ri (Nat.le_refl _) hrlt
            adv
            refine (ih (k - 1) (by omega) (xi + 1) (yi + 1) (ri + 1) _ _
              _ ?ha ?hxs ?hys (by sto) ?hsame ?hrl
              (by omega) (by omega) (by omega) ?hlen ?hf (by omega)).imp ?post
            case ha => simp only [mgRec, int64_ofNat_succ']; sto
            case hxs => sto
            case hys => sto
            case hsame =>
              intro l hl
              exact ((by trw : Tr R r μ _).2.2.1 l hl).trans (hsame l hl)
            case hrl => exact Nat.le_trans hrl (by trw : Tr R r μ _).2.2.2
            case hlen => rw [length_setNth]; exact hlen
            case hf => rw [hrn]; exact hf.set hrlt _
            case post =>
              intro μ' e' hq
              rcases hq with ⟨h1, h2, h3⟩ | hq | hq
              · exact .inl ⟨h1, h2, (by trw : Tr R r μ _).trans h3⟩
              · exact .inr (.inl hq)
              · exact .inr (.inr hq)

end HobbesCore
