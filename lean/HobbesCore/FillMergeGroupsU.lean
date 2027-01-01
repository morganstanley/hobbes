/-
`mergeGroups` where the keys are compared by a function that answers `false`
whatever it is called with, which is what the compiler makes of it at keys of
type `()`: the merge of two sequences of groups that `preJoinBy` ends with,
where every element of both sides has the key `()`.

The term is `mergeGroupsG` with a call of `constFn false` in each of the two
places where the loop asks whether one key is less than the other. The
function does not look at the keys, so the term has a type at keys of any
type, and the proof is for keys of any type: a key is a value, and it is
stored in the record of a new cell as a copy.

The loop is followed as `mergeGroupsStep_runs` follows `mergeGroupsStep`
(`HobbesCore/FillMergeGroups.lean`). Where neither sequence is at its end the
turn is the one for two groups with the same key: neither call answers that
its first key is the less.
-/
import HobbesCore.FillMergeGroups
import HobbesCore.FillCMerge
import HobbesCore.FillGroupsU

namespace HobbesCore

def mergeGroupsStepU : Term :=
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
            (.ite (.app (constFn false) (.argCons ".f0" (.proj (.aidx .checked (.proj (.var 2) ".f0") (.proj (.var 2) ".f1")) ".f0") (.argCons ".f1" (.proj (.aidx .checked (.proj (.var 2) ".f2") (.proj (.var 2) ".f3")) ".f0") .recNil)))
              (.let_ (.aset .checked (.proj (.var 2) ".f4") (.proj (.var 2) ".f5") (.recCons ".f0" (.proj (.aidx .checked (.proj (.var 2) ".f0") (.proj (.var 2) ".f1")) ".f0") (.recCons ".f1" (.proj (.aidx .checked (.proj (.var 2) ".f0") (.proj (.var 2) ".f1")) ".f1") (.recCons ".f2" .arrNil .recNil))))
                (.app (.var 4)
                  (.argCons ".f0" (.proj (.var 3) ".f0")
                    (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.var 3) ".f1") (.lit (.long 1)))
                      (.argCons ".f2" (.proj (.var 3) ".f2")
                        (.argCons ".f3" (.proj (.var 3) ".f3")
                          (.argCons ".f4" (.proj (.var 3) ".f4")
                          (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.var 3) ".f5") (.lit (.long 1)))
                          .recNil))))))))
              (.ite (.app (constFn false) (.argCons ".f0" (.proj (.aidx .checked (.proj (.var 2) ".f2") (.proj (.var 2) ".f3")) ".f0") (.argCons ".f1" (.proj (.aidx .checked (.proj (.var 2) ".f0") (.proj (.var 2) ".f1")) ".f0") .recNil)))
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

@[unfolds] theorem mergeGroupsStepU_subst (σ : Nat → Term) :
    (mergeGroupsStepU).subst σ = mergeGroupsStepU := rfl

@[unfolds] theorem mergeGroupsStepU_rename (ξ : Nat → Nat) :
    (mergeGroupsStepU).rename ξ = mergeGroupsStepU := rfl

theorem mergeGroupsStepU_call {μ : Store} {a : Nat} :
    Step μ (.app (mergeGroupsStepU) (.loc a)) μ
  (.let_ (.op2 (.cmp .eq .long) (.proj (.loc a) ".f1") (.alen (.proj (.loc a) ".f0")))
    (.let_ (.op2 (.cmp .eq .long) (.proj (.loc a) ".f3") (.alen (.proj (.loc a) ".f2")))
      (.ite (.ite (.var 1)
          (.var 0)
          (.lit (.bool false)))
        (.let_ (.acut (.proj (.loc a) ".f4") (.proj (.loc a) ".f5"))
          (.proj (.loc a) ".f4"))
        (.ite (.var 1)
          (.let_ (.aset .checked (.proj (.loc a) ".f4") (.proj (.loc a) ".f5") (.recCons ".f0" (.proj (.aidx .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f3")) ".f0") (.recCons ".f1" .arrNil (.recCons ".f2" (.proj (.aidx .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f3")) ".f1") .recNil))))
            (.app (mergeGroupsStepU)
              (.argCons ".f0" (.proj (.loc a) ".f0")
                (.argCons ".f1" (.proj (.loc a) ".f1")
                  (.argCons ".f2" (.proj (.loc a) ".f2")
                    (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1)))
                      (.argCons ".f4" (.proj (.loc a) ".f4")
                        (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.loc a) ".f5") (.lit (.long 1)))
                          .recNil))))))))
          (.ite (.var 0)
            (.let_ (.aset .checked (.proj (.loc a) ".f4") (.proj (.loc a) ".f5") (.recCons ".f0" (.proj (.aidx .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f1")) ".f0") (.recCons ".f1" (.proj (.aidx .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f1")) ".f1") (.recCons ".f2" .arrNil .recNil))))
              (.app (mergeGroupsStepU)
                (.argCons ".f0" (.proj (.loc a) ".f0")
                  (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.loc a) ".f1") (.lit (.long 1)))
                    (.argCons ".f2" (.proj (.loc a) ".f2")
                      (.argCons ".f3" (.proj (.loc a) ".f3")
                        (.argCons ".f4" (.proj (.loc a) ".f4")
                          (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.loc a) ".f5") (.lit (.long 1)))
                          .recNil))))))))
            (.ite (.app (constFn false) (.argCons ".f0" (.proj (.aidx .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f1")) ".f0") (.argCons ".f1" (.proj (.aidx .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f3")) ".f0") .recNil)))
              (.let_ (.aset .checked (.proj (.loc a) ".f4") (.proj (.loc a) ".f5") (.recCons ".f0" (.proj (.aidx .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f1")) ".f0") (.recCons ".f1" (.proj (.aidx .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f1")) ".f1") (.recCons ".f2" .arrNil .recNil))))
                (.app (mergeGroupsStepU)
                  (.argCons ".f0" (.proj (.loc a) ".f0")
                    (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.loc a) ".f1") (.lit (.long 1)))
                      (.argCons ".f2" (.proj (.loc a) ".f2")
                        (.argCons ".f3" (.proj (.loc a) ".f3")
                          (.argCons ".f4" (.proj (.loc a) ".f4")
                          (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.loc a) ".f5") (.lit (.long 1)))
                          .recNil))))))))
              (.ite (.app (constFn false) (.argCons ".f0" (.proj (.aidx .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f3")) ".f0") (.argCons ".f1" (.proj (.aidx .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f1")) ".f0") .recNil)))
                (.let_ (.aset .checked (.proj (.loc a) ".f4") (.proj (.loc a) ".f5") (.recCons ".f0" (.proj (.aidx .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f3")) ".f0") (.recCons ".f1" .arrNil (.recCons ".f2" (.proj (.aidx .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f3")) ".f1") .recNil))))
                  (.app (mergeGroupsStepU)
                    (.argCons ".f0" (.proj (.loc a) ".f0")
                      (.argCons ".f1" (.proj (.loc a) ".f1")
                        (.argCons ".f2" (.proj (.loc a) ".f2")
                          (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1)))
                          (.argCons ".f4" (.proj (.loc a) ".f4")
                          (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.loc a) ".f5") (.lit (.long 1)))
                          .recNil))))))))
                (.let_ (.aset .checked (.proj (.loc a) ".f4") (.proj (.loc a) ".f5") (.recCons ".f0" (.proj (.aidx .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f1")) ".f0") (.recCons ".f1" (.proj (.aidx .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f1")) ".f1") (.recCons ".f2" (.proj (.aidx .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f3")) ".f1") .recNil))))
                  (.app (mergeGroupsStepU)
                    (.argCons ".f0" (.proj (.loc a) ".f0")
                      (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.loc a) ".f1") (.lit (.long 1)))
                        (.argCons ".f2" (.proj (.loc a) ".f2")
                          (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1)))
                          (.argCons ".f4" (.proj (.loc a) ".f4")
                          (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.loc a) ".f5") (.lit (.long 1)))
                          .recNil))))))))))))))) :=
  Step.betaFix .loc

/--
`mergeGroups` at keys that are compared by a function that answers `false`
whatever it is called with: what the compiler makes of it at keys of type `()`.
-/
def mergeGroupsUFn : Term :=
  .fixfn (.app (mergeGroupsStepU)
    (.argCons ".f0" (.proj (.var 0) ".f0")
      (.argCons ".f1" (.lit (.long 0))
        (.argCons ".f2" (.proj (.var 0) ".f1")
          (.argCons ".f3" (.lit (.long 0))
            (.argCons ".f4" (.anew (.op2 (.arith .add .long) (.alen (.proj (.var 0) ".f0")) (.alen (.proj (.var 0) ".f1"))))
              (.argCons ".f5" (.lit (.long 0))
                .recNil)))))))

@[unfolds] theorem mergeGroupsUFn_subst (σ : Nat → Term) :
    (mergeGroupsUFn).subst σ = mergeGroupsUFn := rfl

@[unfolds] theorem mergeGroupsUFn_rename (ξ : Nat → Nat) :
    (mergeGroupsUFn).rename ξ = mergeGroupsUFn := rfl

theorem mergeGroupsUFn_call {μ : Store} {a : Nat} :
    Step μ (.app (mergeGroupsUFn) (.loc a)) μ
  (.app (mergeGroupsStepU)
    (.argCons ".f0" (.proj (.loc a) ".f0")
      (.argCons ".f1" (.lit (.long 0))
        (.argCons ".f2" (.proj (.loc a) ".f1")
          (.argCons ".f3" (.lit (.long 0))
            (.argCons ".f4" (.anew (.op2 (.arith .add .long) (.alen (.proj (.loc a) ".f0")) (.alen (.proj (.loc a) ".f1"))))
              (.argCons ".f5" (.lit (.long 0))
                .recNil))))))) :=
  Step.betaFix .loc

theorem mergeGroupsUFn_callv {μ : Store} {v : Term} (hv : Value v) [Closed v] :
    Step μ (.app (mergeGroupsUFn) v) μ
  (.app (mergeGroupsStepU)
    (.argCons ".f0" (.proj v ".f0")
      (.argCons ".f1" (.lit (.long 0))
        (.argCons ".f2" (.proj v ".f1")
          (.argCons ".f3" (.lit (.long 0))
            (.argCons ".f4" (.anew (.op2 (.arith .add .long) (.alen (.proj v ".f0")) (.alen (.proj v ".f1"))))
              (.argCons ".f5" (.lit (.long 0))
                .recNil))))))) := by
  have h : Step μ (.app (mergeGroupsUFn) v) μ _ := Step.betaFix hv
  simp only [unfolds] at h
  exact h

variable {R : Term → Prop} {r : Nat}

/--
A record with a value for its first member, where the record of the other
members is made: it is a step, and the record it makes holds a copy of the
value and of each of the others.
-/
theorem recCons_step {S : Ctx} {μ : Store} {l : String} {v rv : Term} {A : Ty}
    (hok : StoreOk S μ) (ht : HasType S [] (.recCons l v rv) A) (hv : Value v)
    (hrv : Value rv) :
    ∃ (b j : Nat) (ls : List String) (cs cs' : Cells) (μ' : Store),
      RecRef rv b j ∧ nth? μ b = some (.record ls cs) ∧
      CopyAll μ (none :: blank (cs.drop j)) (some v :: cs.drop j) μ' cs' ∧
      Step μ (.recCons l v rv) (μ' ++ [.record (l :: viewLabels ls j) cs']) (.loc μ'.length) := by
  rcases progress hok ht with hval | ⟨μ2, t2, hst⟩ | ⟨q, hq⟩
  · cases hval
  · cases hst with
    | mkRecCons _ hr hb hcopy =>
      exact ⟨_, _, _, _, _, _, hr, hb, hcopy, .mkRecCons hv hr hb hcopy⟩
    | recConsL h => exact (hv.no_step h).elim
    | recConsR _ h => exact (hrv.no_step h).elim
  · cases hq with
    | recConsL h => exact (hv.no_fault h).elim
    | recConsR _ h => exact (hrv.no_fault h).elim

/--
The write of a new cell of the array at `r`, from where the key `kv` and the
record of the two groups are made: the record of the three is made, with a
copy of the key, and a copy of it is stored in the cell. Objects are added to
the store, and nothing in it is changed but the cell.
-/
theorem mgCell_runs {μ : Store} {dcs : Cells} {n : Int64} {kv rv rest : Term}
    (hrl : r ≤ μ.length) (hr : nth? μ r = some (.array dcs)) (hn0 : 0 ≤ n.toInt)
    (hblank : nth? dcs n.toInt.toNat = some none) (hkv : Value kv) (hrv : Value rv)
    (hko : ∀ M, SoundM R M μ → kv.Ok R) (hkc : StoreCutOk R μ → kv.cutOk R = true) :
    Reaches μ (.let_ (.aset .checked (.loc r) (.lit (.long n)) (.recCons ".f0" kv rv)) rest)
      (fun μ' e' => ∃ v', e' = .let_ (.lit .unit) rest ∧
        nth? μ' r = some (.array (setNth dcs n.toInt.toNat (some v'))) ∧ Tr R r μ μ' ∧
        ∀ l o, l ≠ r → nth? μ l = some o → nth? μ' l = some o) := by
  apply Reaches.typedAt
  intro S A hok ht
  obtain ⟨B, hrt⟩ : ∃ B, HasType S [] (.recCons ".f0" kv rv) B := by
    cases ht with
    | let_ ha _ =>
      cases ha with
      | aset _ _ hv => exact ⟨_, hv⟩
  obtain ⟨b, j, ls, cs, cs1, μ1, hrr, hb, hcopy1, hst1⟩ := recCons_step hok hrt hkv hrv
  have hext1 : Ext μ μ1 := hcopy1.grows (fun d hd => by
    cases hd with
    | head => rfl
    | tail _ h => exact blank_none _ _ h)
  apply Reaches.step (.let_ (.asetV .loc .lit hst1))
  apply Reaches.typedAt
  intro S2 A2 hok2 ht2
  have hr2 : nth? (μ1 ++ [.record (".f0" :: viewLabels ls j) cs1]) r = some (.array dcs) :=
    nth?_append_left _ _ _ _ (hext1.nth hr)
  obtain ⟨μ3, c, hcopy3, hst3⟩ := write_step hok2 ht2 .loc hr2 hn0 hblank
  obtain ⟨v', hc⟩ := hcopy3.some_out
  cases hc
  have hext3 : Ext (μ1 ++ [.record (".f0" :: viewLabels ls j) cs1]) μ3 :=
    hcopy3.grows (fun d hd => by
      cases hd with
      | head => rfl
      | tail _ h => cases h)
  apply Reaches.step hst3
  have t1 : Tr R r μ (μ1 ++ [.record (".f0" :: viewLabels ls j) cs1]) :=
    (Tr.refl μ).pushCopy hcopy1 hext1
      (fun M hM _ => ⟨hko M hM, cellsOk_drop cs j (hM.ok_rec hb (fun _ h => by cases h))⟩)
      (fun hC _ => by simp [cellsCutOk, hkc hC, cellsCutOk_drop cs j (hC b _ hb)])
      (fun h => h) (fun h => h) hrl
  refine Reaches.done ⟨v', rfl, nth?_setCell_array (hext3.nth hr2),
    t1.pushWrite hcopy3 hext3 (fun _ _ _ => trivial) (fun _ _ => rfl) hrl, fun l o hl h => ?_⟩
  exact (nth?_setCell_ne hl).trans (hext3.nth (nth?_append_left _ _ _ _ (hext1.nth h)))

/--
Each written cell is a group that was in the store below `r`: its key is a
value or was not written, and its members are an array that was in the store
below `r` or were not written.
-/
def GroupCellsU (μ0 : Store) (r : Nat) (scs : Cells) : Prop :=
  ∀ m x, nth? scs m = some (some x) →
    ∃ (b jb : Nat) (ls : List String) (cs : Cells) (k0 k1 : Nat),
      RecRef x b jb ∧ b < r ∧ nth? μ0 b = some (.record ls cs) ∧
      idx? (viewLabels ls jb) ".f0" = some k0 ∧
      (nth? cs (k0 + jb) = some none ∨ ∃ kv, nth? cs (k0 + jb) = some (some kv) ∧ Value kv) ∧
      idx? (viewLabels ls jb) ".f1" = some k1 ∧
      (nth? cs (k1 + jb) = some none ∨
        ∃ g gcs, nth? cs (k1 + jb) = some (some (.loc g)) ∧ g < r ∧
          nth? μ0 g = some (.array gcs))

/--
The store through the objects a turn adds to it before it writes its cell:
records of the keys of the two groups, which are written where the store the
turn began in is.
-/
syntax "trk " term:max term:max term:max term:max : tactic
macro_rules | `(tactic| trk $hpx $hkx $hpy $hky) => `(tactic| first
  | exact Tr.refl _
  | (apply Tr.snoc'
     · trk $hpx $hkx $hpy $hky
     · intro M hM
       have hnxo := cellsOk_nth _ _ _ (SoundM.ok_rec hM $hpx (fun _ h => by cases h)) $hkx
       have hnyo := cellsOk_nth _ _ _ (SoundM.ok_rec hM $hpy (fun _ h => by cases h)) $hky
       okk
     · intro hC
       have hnxo := cellsCutOk_nth _ _ _ (hC _ _ $hpx) $hkx
       have hnyo := cellsCutOk_nth _ _ _ (hC _ _ $hpy) $hky
       simp [Obj.cutOk, cellsCutOk, Term.cutOk, hnxo, hnyo]
     · assumption))

set_option maxHeartbeats 16000000 in
/--
`mergeGroupsStep(gxs, i, gys, j, r, ri)`, where `r` is as long as the two
arrays together, its cells below `ri` are written and nothing is written to
the rest, and `ri` is no more than `i + j`: it runs to the end with `r` made
its first cells, every one written, or to an error, or to a read of a cell,
a key or a group that was not written. Nothing below `r` in the store is
changed. The keys are values of any type, and a key is stored as a copy.
-/
theorem mergeGroupsStepU_runs {xs ys : Nat} {scs ycs : Cells} {μ0 : Store}
    (hxr : xs < r) (hyr : ys < r) (hgxs : GroupCellsU μ0 r scs) (hgys : GroupCellsU μ0 r ycs) :
    ∀ (k xi yi ri : Nat) (μ : Store) (a : Nat) (dcs : Cells),
      nth? μ a = some (mgRec xs xi ys yi r ri) →
      nth? μ xs = some (.array scs) → nth? μ ys = some (.array ycs) →
      nth? μ r = some (.array dcs) →
      (∀ l, l < r → nth? μ l = nth? μ0 l) → r ≤ μ.length →
      xi ≤ scs.length → yi ≤ ycs.length → ri ≤ xi + yi →
      dcs.length = scs.length + ycs.length → FilledTo ri dcs →
      (scs.length - xi) + (ycs.length - yi) ≤ k →
      Reaches μ (.app (mergeGroupsStepU) (.loc a)) (fun μ' e' =>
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
    apply Reaches.step mergeGroupsStepU_call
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
        refine Reaches.bind (mgCell_runs (R := R) (r := r) (dcs := dcs) (kv := ny) ?hrl ?hr hr0 hblank
          hnyp .loc ?hko ?hkc) ?_
        case hrl => exact Nat.le_trans hrl (by trk hpy hky hpy hky : Tr R r μ _).2.2.2
        case hr => sto
        case hko =>
          intro M hM
          refine cellsOk_nth _ _ _ (hM.ok_rec (l := py) (o := .record lsy csy) ?_ (fun _ h => by cases h)) hky
          sto
        case hkc =>
          intro hC
          refine cellsCutOk_nth _ _ _ (hC py (.record lsy csy) ?_) hky
          sto
        rintro μc ec ⟨v', rfl, hrc, htrc, hpres⟩
        have hac := hpres a _ har (by sto)
        have hxsc := hpres xs _ hxsr (by sto)
        have hysc := hpres ys _ hysr (by sto)
        have htrc' : Tr R r μ μc := (by trk hpy hky hpy hky : Tr R r μ _).trans htrc
        have hrlc : r ≤ μc.length := Nat.le_trans hrl htrc'.2.2.2
        adv
        refine (ih (k - 1) (by omega) (xi) (yi + 1) (ri + 1) _ _
          _ ?ha ?hxs ?hys (by sto) ?hsame ?hrl
          (by omega) (by omega) (by omega) ?hlen ?hf (by omega)).imp ?post
        case ha => simp only [mgRec, int64_ofNat_succ']; sto
        case hxs => sto
        case hys => sto
        case hsame =>
          intro l hl
          exact ((htrc'.trans (by trw) : Tr R r μ _).2.2.1 l hl).trans (hsame l hl)
        case hrl => exact Nat.le_trans hrl (htrc'.trans (by trw) : Tr R r μ _).2.2.2
        case hlen => rw [length_setNth]; exact hlen
        case hf => rw [hrn]; exact hf.set hrlt _
        case post =>
          intro μ' e' hq
          rcases hq with ⟨h1, h2, h3⟩ | hq | hq
          · exact .inl ⟨h1, h2, (htrc'.trans (by trw) : Tr R r μ _).trans h3⟩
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
        refine Reaches.bind (mgCell_runs (R := R) (r := r) (dcs := dcs) (kv := nx) ?hrl ?hr hr0 hblank
          hnxp .loc ?hko ?hkc) ?_
        case hrl => exact Nat.le_trans hrl (by trk hpx hkx hpx hkx : Tr R r μ _).2.2.2
        case hr => sto
        case hko =>
          intro M hM
          refine cellsOk_nth _ _ _ (hM.ok_rec (l := px) (o := .record lsx csx) ?_ (fun _ h => by cases h)) hkx
          sto
        case hkc =>
          intro hC
          refine cellsCutOk_nth _ _ _ (hC px (.record lsx csx) ?_) hkx
          sto
        rintro μc ec ⟨v', rfl, hrc, htrc, hpres⟩
        have hac := hpres a _ har (by sto)
        have hxsc := hpres xs _ hxsr (by sto)
        have hysc := hpres ys _ hysr (by sto)
        have htrc' : Tr R r μ μc := (by trk hpx hkx hpx hkx : Tr R r μ _).trans htrc
        have hrlc : r ≤ μc.length := Nat.le_trans hrl htrc'.2.2.2
        adv
        refine (ih (k - 1) (by omega) (xi + 1) (yi) (ri + 1) _ _
          _ ?ha ?hxs ?hys (by sto) ?hsame ?hrl
          (by omega) (by omega) (by omega) ?hlen ?hf (by omega)).imp ?post
        case ha => simp only [mgRec, int64_ofNat_succ']; sto
        case hxs => sto
        case hys => sto
        case hsame =>
          intro l hl
          exact ((htrc'.trans (by trw) : Tr R r μ _).2.2.1 l hl).trans (hsame l hl)
        case hrl => exact Nat.le_trans hrl (htrc'.trans (by trw) : Tr R r μ _).2.2.2
        case hlen => rw [length_setNth]; exact hlen
        case hf => rw [hrn]; exact hf.set hrlt _
        case post =>
          intro μ' e' hq
          rcases hq with ⟨h1, h2, h3⟩ | hq | hq
          · exact .inl ⟨h1, h2, (htrc'.trans (by trw) : Tr R r μ _).trans h3⟩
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
        rcases hgx with hgx | ⟨gx, gcsx, hgx, hgxr, hgxa0⟩
        · adv
          apply Reaches.step (Step.ite (constFn_call .loc))
          adv
          apply Reaches.step (Step.ite (constFn_call .loc))
          adv
          refine Reaches.done (.inr (.inr ⟨?_, fun hW => hW.1.2 _ _ _ _ _ _ _ _ hcx0 hrx hpx0 hix1 hgx⟩))
          have hpz : ∀ o1 o2 o3 o4 o5 o6 : Obj, nth? (μ ++ [o1] ++ [o2] ++ [o3] ++ [o4] ++ [o5] ++ [o6]) px =
              some (Obj.record lsx csx) := by intros; sto
          flt (Fault.projUnwritten hrx (hpz _ _ _ _ _ _) hix1 hgx)
        have hgxa : nth? μ gx = some (.array gcsx) := (hsame gx hgxr).trans hgxa0
        rcases hgy with hgy | ⟨gy, gcsy, hgy, hgyr, hgya0⟩
        · adv
          apply Reaches.step (Step.ite (constFn_call .loc))
          adv
          apply Reaches.step (Step.ite (constFn_call .loc))
          adv
          refine Reaches.done (.inr (.inr ⟨?_, fun hW => hW.2.2 _ _ _ _ _ _ _ _ hcy0 hry hpy0 hiy1 hgy⟩))
          have hpz : ∀ o1 o2 o3 o4 o5 o6 : Obj, nth? (μ ++ [o1] ++ [o2] ++ [o3] ++ [o4] ++ [o5] ++ [o6]) py =
              some (Obj.record lsy csy) := by intros; sto
          flt (Fault.projUnwritten hry (hpz _ _ _ _ _ _) hiy1 hgy)
        have hgya : nth? μ gy = some (.array gcsy) := (hsame gy hgyr).trans hgya0
        have hrlt : ri < dcs.length := by omega
        have hblank : nth? dcs (Int64.ofNat ri).toInt.toNat = some none := by
          rw [hrn]; exact hf.2 ri (Nat.le_refl _) hrlt
        -- neither key is less than the other: the two groups together
        adv
        apply Reaches.step (Step.ite (constFn_call .loc))
        adv
        apply Reaches.step (Step.ite (constFn_call .loc))
        adv
        refine Reaches.bind (mgCell_runs (R := R) (r := r) (dcs := dcs) (kv := nx) ?hrl ?hr hr0 hblank
          hnxp .loc ?hko ?hkc) ?_
        case hrl => exact Nat.le_trans hrl (by trk hpx hkx hpy hky : Tr R r μ _).2.2.2
        case hr => sto
        case hko =>
          intro M hM
          refine cellsOk_nth _ _ _ (hM.ok_rec (l := px) (o := .record lsx csx) ?_ (fun _ h => by cases h)) hkx
          sto
        case hkc =>
          intro hC
          refine cellsCutOk_nth _ _ _ (hC px (.record lsx csx) ?_) hkx
          sto
        rintro μc ec ⟨v', rfl, hrc, htrc, hpres⟩
        have hac := hpres a _ har (by sto)
        have hxsc := hpres xs _ hxsr (by sto)
        have hysc := hpres ys _ hysr (by sto)
        have htrc' : Tr R r μ μc := (by trk hpx hkx hpy hky : Tr R r μ _).trans htrc
        have hrlc : r ≤ μc.length := Nat.le_trans hrl htrc'.2.2.2
        adv
        refine (ih (k - 1) (by omega) (xi + 1) (yi + 1) (ri + 1) _ _
          _ ?ha ?hxs ?hys (by sto) ?hsame ?hrl
          (by omega) (by omega) (by omega) ?hlen ?hf (by omega)).imp ?post
        case ha => simp only [mgRec, int64_ofNat_succ']; sto
        case hxs => sto
        case hys => sto
        case hsame =>
          intro l hl
          exact ((htrc'.trans (by trw) : Tr R r μ _).2.2.1 l hl).trans (hsame l hl)
        case hrl => exact Nat.le_trans hrl (htrc'.trans (by trw) : Tr R r μ _).2.2.2
        case hlen => rw [length_setNth]; exact hlen
        case hf => rw [hrn]; exact hf.set hrlt _
        case post =>
          intro μ' e' hq
          rcases hq with ⟨h1, h2, h3⟩ | hq | hq
          · exact .inl ⟨h1, h2, (htrc'.trans (by trw) : Tr R r μ _).trans h3⟩
          · exact .inr (.inl hq)
          · exact .inr (.inr hq)

end HobbesCore
