/-
`cmergeWith`: a loop that calls two functions it was handed, writes a pair to
a new array each turn, and then sets the array's length to what it wrote.

    cmergeWithStep ak as ai ae la bk bs bi be lb rs ri =
      let aend = (ai == ae); bend = (bi == be) in
      if (aend and bend) then do { unsafeSetLength(rs, ri); return rs }
      else if bend then do { rs[ri] <- (just(as[ai]), lb); return cmergeWithStep(.., ai+1L, .., ri+1L) }
      else if aend then do { rs[ri] <- (la, just(bs[bi])); return cmergeWithStep(.., bi+1L, .., ri+1L) }
      else (let ap = ak(as[ai]); bp = bk(bs[bi]) in
        if (ap < bp) then do { nla = just(as[ai]); rs[ri] <- (nla, lb); ... }
        else if (ap > bp) then do { nlb = just(bs[bi]); rs[ri] <- (la, nlb); ... }
        else do { nla = just(as[ai]); nlb = just(bs[bi]); rs[ri] <- (nla, nlb); ... })
    cmergeWith ak as bk bs =
      let ae = length(as); be = length(bs) in
        cmergeWithStep(ak, as, 0L, ae, nothing, bk, bs, 0L, be, nothing, newArray(addArrayLengths(ae, be)), 0L)

Each cell written is a record of two variants, so a turn makes a variant, a
record of each member, and a copy of the record in the cell (`cm_pair`). The
turns are taken as `mergeWith`'s are in `HobbesCore/FillMerge.lean`, with
nothing said of what the two functions do; `HobbesCore/RegistryCMerge.lean`
puts them together.
-/
import HobbesCore.RegistryMerge

namespace HobbesCore

def justFn : Term :=
  .fixfn (.inj ".f1" (.proj (.var 0) ".f0"))

@[unfolds] theorem justFn_subst (σ : Nat → Term) : justFn.subst σ = justFn := rfl

@[unfolds] theorem justFn_rename (ξ : Nat → Nat) : justFn.rename ξ = justFn := rfl

theorem justFn_call {μ : Store} {a : Nat} : Step μ (.app justFn (.loc a)) μ
  (.inj ".f1" (.proj (.loc a) ".f0")) :=
  Step.betaFix .loc

def cmergeWithStep : Term :=
  .fixfn (.let_ (.op2 (.cmp .eq .long) (.proj (.var 0) ".f2") (.proj (.var 0) ".f3"))
    (.let_ (.op2 (.cmp .eq .long) (.proj (.var 1) ".f7") (.proj (.var 1) ".f8"))
      (.ite (.ite (.var 1)
          (.var 0)
          (.lit (.bool false)))
        (.let_ (.acut (.proj (.var 2) ".f10") (.proj (.var 2) ".f11"))
          (.proj (.var 3) ".f10"))
        (.ite (.var 0)
          (.let_ (.aset .checked (.proj (.var 2) ".f10") (.proj (.var 2) ".f11") (.recCons ".f0" (.app justFn
                  (.argCons ".f0" (.aidx .checked (.proj (.var 2) ".f1") (.proj (.var 2) ".f2"))
                    .recNil)) (.recCons ".f1" (.proj (.var 2) ".f9") .recNil)))
            (.app (.var 4)
              (.argCons ".f0" (.proj (.var 3) ".f0")
                (.argCons ".f1" (.proj (.var 3) ".f1")
                  (.argCons ".f2" (.op2 (.arith .add .long) (.proj (.var 3) ".f2") (.lit (.long 1)))
                  (.argCons ".f3" (.proj (.var 3) ".f3")
                    (.argCons ".f4" (.proj (.var 3) ".f4")
                      (.argCons ".f5" (.proj (.var 3) ".f5")
                        (.argCons ".f6" (.proj (.var 3) ".f6")
                          (.argCons ".f7" (.proj (.var 3) ".f7")
                          (.argCons ".f8" (.proj (.var 3) ".f8")
                          (.argCons ".f9" (.proj (.var 3) ".f9")
                          (.argCons ".f10" (.proj (.var 3) ".f10")
                          (.argCons ".f11" (.op2 (.arith .add .long) (.proj (.var 3) ".f11") (.lit (.long 1)))
                          .recNil))))))))))))))
          (.ite (.var 1)
            (.let_ (.aset .checked (.proj (.var 2) ".f10") (.proj (.var 2) ".f11") (.recCons ".f0" (.proj (.var 2) ".f4") (.recCons ".f1" (.app justFn
                      (.argCons ".f0" (.aidx .checked (.proj (.var 2) ".f6") (.proj (.var 2) ".f7"))
                        .recNil)) .recNil)))
              (.app (.var 4)
                (.argCons ".f0" (.proj (.var 3) ".f0")
                  (.argCons ".f1" (.proj (.var 3) ".f1")
                    (.argCons ".f2" (.proj (.var 3) ".f2")
                    (.argCons ".f3" (.proj (.var 3) ".f3")
                      (.argCons ".f4" (.proj (.var 3) ".f4")
                        (.argCons ".f5" (.proj (.var 3) ".f5")
                          (.argCons ".f6" (.proj (.var 3) ".f6")
                          (.argCons ".f7" (.op2 (.arith .add .long) (.proj (.var 3) ".f7") (.lit (.long 1)))
                          (.argCons ".f8" (.proj (.var 3) ".f8")
                          (.argCons ".f9" (.proj (.var 3) ".f9")
                          (.argCons ".f10" (.proj (.var 3) ".f10")
                          (.argCons ".f11" (.op2 (.arith .add .long) (.proj (.var 3) ".f11") (.lit (.long 1)))
                          .recNil))))))))))))))
            (.let_ (.app (.proj (.var 2) ".f0")
                (.argCons ".f0" (.aidx .checked (.proj (.var 2) ".f1") (.proj (.var 2) ".f2"))
                  .recNil))
              (.let_ (.app (.proj (.var 3) ".f5")
                  (.argCons ".f0" (.aidx .checked (.proj (.var 3) ".f6") (.proj (.var 3) ".f7"))
                    .recNil))
                (.ite (.op2 (.cmp .lt .long) (.var 1) (.var 0))
                  (.let_ (.app justFn
                      (.argCons ".f0" (.aidx .checked (.proj (.var 4) ".f1") (.proj (.var 4) ".f2"))
                        .recNil))
                    (.let_ (.aset .checked (.proj (.var 5) ".f10") (.proj (.var 5) ".f11") (.recCons ".f0" (.var 0) (.recCons ".f1" (.proj (.var 5) ".f9") .recNil)))
                      (.app (.var 7)
                        (.argCons ".f0" (.proj (.var 6) ".f0")
                          (.argCons ".f1" (.proj (.var 6) ".f1")
                          (.argCons ".f2" (.op2 (.arith .add .long) (.proj (.var 6) ".f2") (.lit (.long 1)))
                          (.argCons ".f3" (.proj (.var 6) ".f3")
                          (.argCons ".f4" (.var 1)
                          (.argCons ".f5" (.proj (.var 6) ".f5")
                          (.argCons ".f6" (.proj (.var 6) ".f6")
                          (.argCons ".f7" (.proj (.var 6) ".f7")
                          (.argCons ".f8" (.proj (.var 6) ".f8")
                          (.argCons ".f9" (.proj (.var 6) ".f9")
                          (.argCons ".f10" (.proj (.var 6) ".f10")
                          (.argCons ".f11" (.op2 (.arith .add .long) (.proj (.var 6) ".f11") (.lit (.long 1)))
                          .recNil)))))))))))))))
                  (.ite (.op2 (.cmp .gt .long) (.var 1) (.var 0))
                    (.let_ (.app justFn
                        (.argCons ".f0" (.aidx .checked (.proj (.var 4) ".f6") (.proj (.var 4) ".f7"))
                          .recNil))
                      (.let_ (.aset .checked (.proj (.var 5) ".f10") (.proj (.var 5) ".f11") (.recCons ".f0" (.proj (.var 5) ".f4") (.recCons ".f1" (.var 0) .recNil)))
                        (.app (.var 7)
                          (.argCons ".f0" (.proj (.var 6) ".f0")
                          (.argCons ".f1" (.proj (.var 6) ".f1")
                          (.argCons ".f2" (.proj (.var 6) ".f2")
                          (.argCons ".f3" (.proj (.var 6) ".f3")
                          (.argCons ".f4" (.proj (.var 6) ".f4")
                          (.argCons ".f5" (.proj (.var 6) ".f5")
                          (.argCons ".f6" (.proj (.var 6) ".f6")
                          (.argCons ".f7" (.op2 (.arith .add .long) (.proj (.var 6) ".f7") (.lit (.long 1)))
                          (.argCons ".f8" (.proj (.var 6) ".f8")
                          (.argCons ".f9" (.var 1)
                          (.argCons ".f10" (.proj (.var 6) ".f10")
                          (.argCons ".f11" (.op2 (.arith .add .long) (.proj (.var 6) ".f11") (.lit (.long 1)))
                          .recNil)))))))))))))))
                    (.let_ (.app justFn
                        (.argCons ".f0" (.aidx .checked (.proj (.var 4) ".f1") (.proj (.var 4) ".f2"))
                          .recNil))
                      (.let_ (.app justFn
                          (.argCons ".f0" (.aidx .checked (.proj (.var 5) ".f6") (.proj (.var 5) ".f7"))
                          .recNil))
                        (.let_ (.aset .checked (.proj (.var 6) ".f10") (.proj (.var 6) ".f11") (.recCons ".f0" (.var 1) (.recCons ".f1" (.var 0) .recNil)))
                          (.app (.var 8)
                          (.argCons ".f0" (.proj (.var 7) ".f0")
                          (.argCons ".f1" (.proj (.var 7) ".f1")
                          (.argCons ".f2" (.op2 (.arith .add .long) (.proj (.var 7) ".f2") (.lit (.long 1)))
                          (.argCons ".f3" (.proj (.var 7) ".f3")
                          (.argCons ".f4" (.var 2)
                          (.argCons ".f5" (.proj (.var 7) ".f5")
                          (.argCons ".f6" (.proj (.var 7) ".f6")
                          (.argCons ".f7" (.op2 (.arith .add .long) (.proj (.var 7) ".f7") (.lit (.long 1)))
                          (.argCons ".f8" (.proj (.var 7) ".f8")
                          (.argCons ".f9" (.var 1)
                          (.argCons ".f10" (.proj (.var 7) ".f10")
                          (.argCons ".f11" (.op2 (.arith .add .long) (.proj (.var 7) ".f11") (.lit (.long 1)))
                          .recNil)))))))))))))))))))))))))

@[unfolds] theorem cmergeWithStep_subst (σ : Nat → Term) : cmergeWithStep.subst σ = cmergeWithStep := rfl

@[unfolds] theorem cmergeWithStep_rename (ξ : Nat → Nat) : cmergeWithStep.rename ξ = cmergeWithStep := rfl

theorem cmergeWithStep_call {μ : Store} {a : Nat} : Step μ (.app cmergeWithStep (.loc a)) μ
  (.let_ (.op2 (.cmp .eq .long) (.proj (.loc a) ".f2") (.proj (.loc a) ".f3"))
    (.let_ (.op2 (.cmp .eq .long) (.proj (.loc a) ".f7") (.proj (.loc a) ".f8"))
      (.ite (.ite (.var 1)
          (.var 0)
          (.lit (.bool false)))
        (.let_ (.acut (.proj (.loc a) ".f10") (.proj (.loc a) ".f11"))
          (.proj (.loc a) ".f10"))
        (.ite (.var 0)
          (.let_ (.aset .checked (.proj (.loc a) ".f10") (.proj (.loc a) ".f11") (.recCons ".f0" (.app justFn
                  (.argCons ".f0" (.aidx .checked (.proj (.loc a) ".f1") (.proj (.loc a) ".f2"))
                    .recNil)) (.recCons ".f1" (.proj (.loc a) ".f9") .recNil)))
            (.app cmergeWithStep
              (.argCons ".f0" (.proj (.loc a) ".f0")
                (.argCons ".f1" (.proj (.loc a) ".f1")
                  (.argCons ".f2" (.op2 (.arith .add .long) (.proj (.loc a) ".f2") (.lit (.long 1)))
                  (.argCons ".f3" (.proj (.loc a) ".f3")
                    (.argCons ".f4" (.proj (.loc a) ".f4")
                      (.argCons ".f5" (.proj (.loc a) ".f5")
                        (.argCons ".f6" (.proj (.loc a) ".f6")
                          (.argCons ".f7" (.proj (.loc a) ".f7")
                          (.argCons ".f8" (.proj (.loc a) ".f8")
                          (.argCons ".f9" (.proj (.loc a) ".f9")
                          (.argCons ".f10" (.proj (.loc a) ".f10")
                          (.argCons ".f11" (.op2 (.arith .add .long) (.proj (.loc a) ".f11") (.lit (.long 1)))
                          .recNil))))))))))))))
          (.ite (.var 1)
            (.let_ (.aset .checked (.proj (.loc a) ".f10") (.proj (.loc a) ".f11") (.recCons ".f0" (.proj (.loc a) ".f4") (.recCons ".f1" (.app justFn
                      (.argCons ".f0" (.aidx .checked (.proj (.loc a) ".f6") (.proj (.loc a) ".f7"))
                        .recNil)) .recNil)))
              (.app cmergeWithStep
                (.argCons ".f0" (.proj (.loc a) ".f0")
                  (.argCons ".f1" (.proj (.loc a) ".f1")
                    (.argCons ".f2" (.proj (.loc a) ".f2")
                    (.argCons ".f3" (.proj (.loc a) ".f3")
                      (.argCons ".f4" (.proj (.loc a) ".f4")
                        (.argCons ".f5" (.proj (.loc a) ".f5")
                          (.argCons ".f6" (.proj (.loc a) ".f6")
                          (.argCons ".f7" (.op2 (.arith .add .long) (.proj (.loc a) ".f7") (.lit (.long 1)))
                          (.argCons ".f8" (.proj (.loc a) ".f8")
                          (.argCons ".f9" (.proj (.loc a) ".f9")
                          (.argCons ".f10" (.proj (.loc a) ".f10")
                          (.argCons ".f11" (.op2 (.arith .add .long) (.proj (.loc a) ".f11") (.lit (.long 1)))
                          .recNil))))))))))))))
            (.let_ (.app (.proj (.loc a) ".f0")
                (.argCons ".f0" (.aidx .checked (.proj (.loc a) ".f1") (.proj (.loc a) ".f2"))
                  .recNil))
              (.let_ (.app (.proj (.loc a) ".f5")
                  (.argCons ".f0" (.aidx .checked (.proj (.loc a) ".f6") (.proj (.loc a) ".f7"))
                    .recNil))
                (.ite (.op2 (.cmp .lt .long) (.var 1) (.var 0))
                  (.let_ (.app justFn
                      (.argCons ".f0" (.aidx .checked (.proj (.loc a) ".f1") (.proj (.loc a) ".f2"))
                        .recNil))
                    (.let_ (.aset .checked (.proj (.loc a) ".f10") (.proj (.loc a) ".f11") (.recCons ".f0" (.var 0) (.recCons ".f1" (.proj (.loc a) ".f9") .recNil)))
                      (.app cmergeWithStep
                        (.argCons ".f0" (.proj (.loc a) ".f0")
                          (.argCons ".f1" (.proj (.loc a) ".f1")
                          (.argCons ".f2" (.op2 (.arith .add .long) (.proj (.loc a) ".f2") (.lit (.long 1)))
                          (.argCons ".f3" (.proj (.loc a) ".f3")
                          (.argCons ".f4" (.var 1)
                          (.argCons ".f5" (.proj (.loc a) ".f5")
                          (.argCons ".f6" (.proj (.loc a) ".f6")
                          (.argCons ".f7" (.proj (.loc a) ".f7")
                          (.argCons ".f8" (.proj (.loc a) ".f8")
                          (.argCons ".f9" (.proj (.loc a) ".f9")
                          (.argCons ".f10" (.proj (.loc a) ".f10")
                          (.argCons ".f11" (.op2 (.arith .add .long) (.proj (.loc a) ".f11") (.lit (.long 1)))
                          .recNil)))))))))))))))
                  (.ite (.op2 (.cmp .gt .long) (.var 1) (.var 0))
                    (.let_ (.app justFn
                        (.argCons ".f0" (.aidx .checked (.proj (.loc a) ".f6") (.proj (.loc a) ".f7"))
                          .recNil))
                      (.let_ (.aset .checked (.proj (.loc a) ".f10") (.proj (.loc a) ".f11") (.recCons ".f0" (.proj (.loc a) ".f4") (.recCons ".f1" (.var 0) .recNil)))
                        (.app cmergeWithStep
                          (.argCons ".f0" (.proj (.loc a) ".f0")
                          (.argCons ".f1" (.proj (.loc a) ".f1")
                          (.argCons ".f2" (.proj (.loc a) ".f2")
                          (.argCons ".f3" (.proj (.loc a) ".f3")
                          (.argCons ".f4" (.proj (.loc a) ".f4")
                          (.argCons ".f5" (.proj (.loc a) ".f5")
                          (.argCons ".f6" (.proj (.loc a) ".f6")
                          (.argCons ".f7" (.op2 (.arith .add .long) (.proj (.loc a) ".f7") (.lit (.long 1)))
                          (.argCons ".f8" (.proj (.loc a) ".f8")
                          (.argCons ".f9" (.var 1)
                          (.argCons ".f10" (.proj (.loc a) ".f10")
                          (.argCons ".f11" (.op2 (.arith .add .long) (.proj (.loc a) ".f11") (.lit (.long 1)))
                          .recNil)))))))))))))))
                    (.let_ (.app justFn
                        (.argCons ".f0" (.aidx .checked (.proj (.loc a) ".f1") (.proj (.loc a) ".f2"))
                          .recNil))
                      (.let_ (.app justFn
                          (.argCons ".f0" (.aidx .checked (.proj (.loc a) ".f6") (.proj (.loc a) ".f7"))
                          .recNil))
                        (.let_ (.aset .checked (.proj (.loc a) ".f10") (.proj (.loc a) ".f11") (.recCons ".f0" (.var 1) (.recCons ".f1" (.var 0) .recNil)))
                          (.app cmergeWithStep
                          (.argCons ".f0" (.proj (.loc a) ".f0")
                          (.argCons ".f1" (.proj (.loc a) ".f1")
                          (.argCons ".f2" (.op2 (.arith .add .long) (.proj (.loc a) ".f2") (.lit (.long 1)))
                          (.argCons ".f3" (.proj (.loc a) ".f3")
                          (.argCons ".f4" (.var 2)
                          (.argCons ".f5" (.proj (.loc a) ".f5")
                          (.argCons ".f6" (.proj (.loc a) ".f6")
                          (.argCons ".f7" (.op2 (.arith .add .long) (.proj (.loc a) ".f7") (.lit (.long 1)))
                          (.argCons ".f8" (.proj (.loc a) ".f8")
                          (.argCons ".f9" (.var 1)
                          (.argCons ".f10" (.proj (.loc a) ".f10")
                          (.argCons ".f11" (.op2 (.arith .add .long) (.proj (.loc a) ".f11") (.lit (.long 1)))
                          .recNil))))))))))))))))))))))))) :=
  Step.betaFix .loc

def cmergeWithFn : Term :=
  .fixfn (.let_ (.alen (.proj (.var 0) ".f1"))
    (.let_ (.alen (.proj (.var 1) ".f3"))
      (.app cmergeWithStep
        (.argCons ".f0" (.proj (.var 2) ".f0")
          (.argCons ".f1" (.proj (.var 2) ".f1")
            (.argCons ".f2" (.lit (.long 0))
              (.argCons ".f3" (.var 1)
                (.argCons ".f4" (.inj ".f0" (.lit .unit))
                  (.argCons ".f5" (.proj (.var 2) ".f2")
                    (.argCons ".f6" (.proj (.var 2) ".f3")
                      (.argCons ".f7" (.lit (.long 0))
                        (.argCons ".f8" (.var 0)
                          (.argCons ".f9" (.inj ".f0" (.lit .unit))
                            (.argCons ".f10" (.anew (.app addLensFn
                                (.argCons ".f0" (.var 1) (.argCons ".f1" (.var 0) .recNil))))
                              (.argCons ".f11" (.lit (.long 0))
                                .recNil)))))))))))))))

@[unfolds] theorem cmergeWithFn_subst (σ : Nat → Term) : cmergeWithFn.subst σ = cmergeWithFn := rfl

@[unfolds] theorem cmergeWithFn_rename (ξ : Nat → Nat) : cmergeWithFn.rename ξ = cmergeWithFn := rfl

theorem cmergeWithFn_call {μ : Store} {a : Nat} : Step μ (.app cmergeWithFn (.loc a)) μ
  (.let_ (.alen (.proj (.loc a) ".f1"))
    (.let_ (.alen (.proj (.loc a) ".f3"))
      (.app cmergeWithStep
        (.argCons ".f0" (.proj (.loc a) ".f0")
          (.argCons ".f1" (.proj (.loc a) ".f1")
            (.argCons ".f2" (.lit (.long 0))
              (.argCons ".f3" (.var 1)
                (.argCons ".f4" (.inj ".f0" (.lit .unit))
                  (.argCons ".f5" (.proj (.loc a) ".f2")
                    (.argCons ".f6" (.proj (.loc a) ".f3")
                      (.argCons ".f7" (.lit (.long 0))
                        (.argCons ".f8" (.var 0)
                          (.argCons ".f9" (.inj ".f0" (.lit .unit))
                            (.argCons ".f10" (.anew (.app addLensFn
                                (.argCons ".f0" (.var 1) (.argCons ".f1" (.var 0) .recNil))))
                              (.argCons ".f11" (.lit (.long 0))
                                .recNil))))))))))))))) :=
  Step.betaFix .loc

variable {R : Term → Prop} {r : Nat}

/-- The record of the loop's arguments. -/
abbrev cmRec (f : Term) (xs xi xe : Nat) (la g : Term) (ys yi ye : Nat) (lb : Term)
    (r ri : Nat) : Obj :=
  .record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5", ".f6", ".f7", ".f8", ".f9", ".f10", ".f11"]
    [some f, some (.loc xs), some (.lit (.long (Int64.ofNat xi))),
      some (.lit (.long (Int64.ofNat xe))), some la, some g, some (.loc ys),
      some (.lit (.long (Int64.ofNat yi))), some (.lit (.long (Int64.ofNat ye))), some lb,
      some (.loc r), some (.lit (.long (Int64.ofNat ri)))]

/-- An address of the store has a type. -/
theorem loc_typed {S : Ctx} {μ : Store} {l : Nat} (hok : StoreOk S μ) (hl : l < μ.length) :
    ∃ T, HasType S [] (.loc l) T := by
  obtain ⟨T, hT⟩ : ∃ T, lookup S l = some T := by
    rw [lookup_eq_nth?]; exact nth?_of_lt S l (by rw [← hok.1]; exact hl)
  obtain ⟨o, ho, hobj⟩ := hok.obj hT
  cases hobj with
  | array _ _ => exact ⟨_, .locArr hT⟩
  | farray hn _ => subst hn; exact ⟨_, .locFarr hT⟩
  | record _ _ => exact ⟨_, .locRec hT⟩
  | @variant l v A _ _ =>
    exact ⟨.variant (.rowCons l A .rowNil), .locVar hT (by simp [Ty.field?])⟩

/-- Two values of types can be stored as the members of a new record. -/
theorem copy_pair {S : Ctx} {μ : Store} {v w : Term} {A B : Ty} (hok : StoreOk S μ)
    (hv : Value v) (hvt : HasType S [] v A) (hw : Value w) (hwt : HasType S [] w B) :
    ∃ μ' rs, CopyAll μ [none, none] [some v, some w] μ' rs ∧ Ext μ μ' := by
  obtain ⟨μ', rs, h⟩ := copyAll_total (sizes [A, B]) (Nat.le_refl _) hok
    (.unwritten (.unwritten .nil)) (.written hv hvt (.written hw hwt .nil))
  exact ⟨μ', rs, h, h.grows (fun d hd => by
    cases hd with
    | head => rfl
    | tail _ h => cases h with
      | head => rfl
      | tail _ h => cases h)⟩

/-- An object added, where what it is made of is written in the store the run began in or
in the one it is added to. -/
theorem Tr.push {μ μi : Store} {o : Obj} (h : Tr R r μ μi)
    (ho : ∀ M, SoundM R M μ → SoundM R M μi → o.ok R)
    (hc : StoreCutOk R μ → StoreCutOk R μi → o.cutOk R = true) (hr : r ≤ μ.length) :
    Tr R r μ (μi ++ [o]) :=
  ⟨fun M hM => (h.1 M hM).alloc (ho M hM (h.1 M hM)),
    fun hC => (h.2.1 hC).alloc (hc hC (h.2.1 hC)),
    fun l hl => (nth?_append_lt μi [o] (Nat.lt_of_lt_of_le hl (Nat.le_trans hr h.2.2.2))).trans
      (h.2.2.1 l hl), by
      rw [List.length_append]; exact Nat.le_trans h.2.2.2 (Nat.le_add_right _ _)⟩

/-- An object added that is made of copies of values. -/
theorem Tr.pushCopy {μ μi μj : Store} {ds ss rs : Cells} {o : Obj} (h : Tr R r μ μi)
    (hcopy : CopyAll μi ds ss μj rs) (hext : Ext μi μj)
    (hss : ∀ M, SoundM R M μ → SoundM R M μi → cellsOk R ss)
    (hsc : StoreCutOk R μ → StoreCutOk R μi → cellsCutOk R ss = true)
    (ho : cellsOk R rs → o.ok R) (hoc : cellsCutOk R rs = true → o.cutOk R = true)
    (hr : r ≤ μ.length) : Tr R r μ (μj ++ [o]) := by
  have hri : r ≤ μi.length := Nat.le_trans hr h.2.2.2
  refine ⟨fun M hM => ?_, fun hC => ?_, fun l hl => ?_, ?_⟩
  · obtain ⟨h1, hcs⟩ := hcopy.ok (h.1 M hM) (hss M hM (h.1 M hM))
    exact h1.alloc (ho hcs)
  · obtain ⟨h1, hcs⟩ := hcopy.cutOk (h.2.1 hC) (hsc hC (h.2.1 hC))
    exact h1.alloc (hoc hcs)
  · rw [nth?_append_lt μj [o] (Nat.lt_of_lt_of_le hl (Nat.le_trans hri hext.length_le)),
      hext.nth_eq (Nat.lt_of_lt_of_le hl hri)]
    exact h.2.2.1 l hl
  · rw [List.length_append]
    exact Nat.le_trans h.2.2.2 (Nat.le_trans hext.length_le (Nat.le_add_right _ _))

/-- A cell of the array at `r` written with a copy of a value. -/
theorem Tr.pushWrite {μ μi μj : Store} {k : Nat} {v v' : Term} (h : Tr R r μ μi)
    (hcopy : CopyAll μi [none] [some v] μj [some v']) (hext : Ext μi μj)
    (hv : ∀ M, SoundM R M μ → SoundM R M μi → v.Ok R)
    (hvc : StoreCutOk R μ → StoreCutOk R μi → v.cutOk R = true) (hr : r ≤ μ.length) :
    Tr R r μ (setCell μj r k (some v')) := by
  have hri : r ≤ μi.length := Nat.le_trans hr h.2.2.2
  refine ⟨fun M hM => ?_, fun hC => ?_, fun l hl => ?_, ?_⟩
  · obtain ⟨h1, hcs⟩ := hcopy.ok (h.1 M hM) ⟨hv M hM (h.1 M hM), trivial⟩
    exact h1.setCell ⟨hcs.1, trivial⟩
  · obtain ⟨h1, hcs⟩ := hcopy.cutOk (h.2.1 hC)
      (by simp [cellsCutOk, hvc hC (h.2.1 hC)])
    exact h1.setCell hcs
  · rw [nth?_setCell_ne (Nat.ne_of_lt hl), hext.nth_eq (Nat.lt_of_lt_of_le hl hri)]
    exact h.2.2.1 l hl
  · rw [length_setCell]; exact Nat.le_trans h.2.2.2 hext.length_le

/-- What the loop was handed is written, where the loop's arguments are in the store. -/
theorem cmRec_ok {μ : Store} {a : Nat} {f g la lb : Term} {xs xi xe ys yi ye ri : Nat}
    (ha : nth? μ a = some (cmRec f xs xi xe la g ys yi ye lb r ri)) :
    (∀ M, SoundM R M μ → f.Ok R ∧ la.Ok R ∧ g.Ok R ∧ lb.Ok R) ∧
      (StoreCutOk R μ → f.cutOk R = true ∧ la.cutOk R = true ∧ g.cutOk R = true ∧
        lb.cutOk R = true) := by
  refine ⟨fun M h => ?_, fun h => ?_⟩
  · have := h.ok_rec ha (fun _ e => by cases e)
    simp only [Obj.ok, cellsOk] at this
    exact ⟨this.1, this.2.2.2.2.1, this.2.2.2.2.2.1, this.2.2.2.2.2.2.2.2.2.1⟩
  · have := h a _ ha
    simp [Obj.cutOk, cellsCutOk] at this
    exact ⟨this.1, this.2.2.2.2.1, this.2.2.2.2.2.1, this.2.2.2.2.2.2.2.2.2.1⟩

/-- One step that stores a copy that is in hand, wherever in the term it is the next one. -/
syntax "stepc" : tactic
macro_rules | `(tactic| stepc) => `(tactic| first
  | (apply Step.mkInj; val; assumption)
  | (apply Step.mkRecCons; val; exact .loc; sto; assumption)
  | (apply Step.let_; stepc)
  | (apply Step.appR; val; stepc)
  | (apply Step.argConsL; stepc) | (apply Step.argConsR; val; stepc)
  | (apply Step.recConsL; stepc) | (apply Step.recConsR; val; stepc)
  | (apply Step.asetV; val; val; stepc))

/-- The store through the objects the loop adds to it. -/
syntax "trc " term : tactic
macro_rules | `(tactic| trc $h) => `(tactic| first
  | assumption
  | (intro M hM _; have hfo := ($h).1 M hM; okk)
  | (intro hC _; have hfc := ($h).2 hC; simp [Obj.cutOk, cellsCutOk, Term.cutOk, hfc]; done))

/-- Where a turn of the loop that goes round again has got to. -/
def CmNext (R : Term → Prop) (r : Nat) (f g : Term) (xs xe ys ye : Nat) (C : Nat → Nat → Prop)
    (ri : Nat) (dcs : Cells)
    (μ2 : Store) : Store → Term → Prop := fun μ' e' =>
  (∃ a' xi' yi' la' lb' μw v', e' = .app cmergeWithStep (.loc a') ∧
    nth? μ' a' = some (cmRec f xs xi' xe la' g ys yi' ye lb' r (ri + 1)) ∧
    nth? μ' r = some (.array (setNth dcs ri (some v'))) ∧ Tr R r μ2 μ' ∧
    (∀ l o, l ≠ r → nth? μ2 l = some o → nth? μ' l = some o) ∧ μ2.length ≤ a' ∧
    a' < μ'.length ∧ Ext μ2 μw ∧ Ext (setCell μw r ri (some v')) μ' ∧
    C xi' yi' ∧ ri < dcs.length) ∨
  (∃ q, Fault q μ' e' ∧ q = .error)

/-- A run to where one thing holds, and from there to where another does. -/
theorem Reaches.bind {μ : Store} {e : Term} {Q1 Q : Store → Term → Prop} (h : Reaches μ e Q1)
    (k : ∀ μ' e', Q1 μ' e' → Reaches μ' e' Q) : Reaches μ e Q := by
  intro S T hok ht
  obtain ⟨μ1, e1, hs, hq⟩ := h S T hok ht
  obtain ⟨S1, hok1, ht1⟩ := hs.preserves hok ht
  obtain ⟨μ2, e2, hs2, hq2⟩ := k μ1 e1 hq S1 T hok1 ht1
  exact ⟨μ2, e2, hs.trans hs2, hq2⟩

/-- The store through `just(x)`: the record of the argument, and the variant with a copy of it. -/
theorem Tr.just {μ0 μ μ1 : Store} {x v1 : Term} (t : Tr R r μ0 μ)
    (hcp : CopyAll (μ ++ [Obj.record [] []] ++
      [Obj.record (".f0" :: viewLabels [] 0) (some x :: List.drop 0 [])]) [none] [some x] μ1
      [some v1])
    (hext : Ext (μ ++ [Obj.record [] []] ++
      [Obj.record (".f0" :: viewLabels [] 0) (some x :: List.drop 0 [])]) μ1)
    (hxo : ∀ M, SoundM R M μ0 → SoundM R M μ → x.Ok R)
    (hxc : StoreCutOk R μ0 → StoreCutOk R μ → x.cutOk R = true) (hrl : r ≤ μ0.length) :
    Tr R r μ0 (μ1 ++ [.variant ".f1" v1]) := by
  have t0 : Tr R r μ0 (μ ++ [Obj.record [] []] ++
      [Obj.record (".f0" :: viewLabels [] 0) (some x :: List.drop 0 [])]) := by
    refine Tr.push (Tr.push t (fun _ _ _ => by okk) (fun _ _ => rfl) hrl)
      (fun M hM _ => ?_) (fun hC _ => ?_) hrl
    · have := hxo M hM (t.1 M hM)
      okk
    · simp [Obj.cutOk, cellsCutOk, hxc hC (t.2.1 hC)]
  exact t0.pushCopy (o := .variant ".f1" v1) hcp hext
    (fun M hM _ => ⟨hxo M hM (t.1 M hM), trivial⟩)
    (fun hC _ => by simp [cellsCutOk, hxc hC (t.2.1 hC)])
    (fun h => h.1) (fun h => by simpa [Obj.cutOk, cellsCutOk] using h) hrl

/-- Where the write of a pair to the new array has got to. -/
def CmPair (R : Term → Prop) (r ri : Nat) (dcs : Cells) (μ0 μ : Store) (body : Term) :
    Store → Term → Prop := fun μ' e' =>
  (∃ μ4 v', μ' = setCell μ4 r ri (some v') ∧ e' = .let_ (.lit .unit) body ∧ Ext μ μ4 ∧
    Tr R r μ0 μ' ∧ ri < dcs.length) ∨
  (∃ q, Fault q μ' e' ∧ q = .error)

set_option maxHeartbeats 8000000 in
/--
The write of a pair of two values to the next cell of the new array: a record
of the second, a record of both, and a copy of that in the cell. The values
have types in every store this one grows to.
-/
theorem cm_pair {μ0 μp : Store} {va vb body : Term} {ri : Nat} {dcs : Cells}
    (hva : Value va) (hvb : Value vb)
    (hta : ∀ μ' S, Ext (μp ++ [Obj.record [] []]) μ' → StoreOk S μ' → ∃ A, HasType S [] va A)
    (htb : ∀ μ' S, Ext (μp ++ [Obj.record [] []]) μ' → StoreOk S μ' → ∃ A, HasType S [] vb A)
    (hr : nth? (μp ++ [Obj.record [] []]) r = some (.array dcs)) (hd : ri < 2 ^ 63)
    (hf : FilledTo ri dcs) (t : Tr R r μ0 (μp ++ [Obj.record [] []])) (hrl : r ≤ μ0.length)
    (hao : ∀ M, SoundM R M μ0 → va.Ok R) (hac : StoreCutOk R μ0 → va.cutOk R = true)
    (hbo : ∀ M, SoundM R M μ0 → vb.Ok R) (hbc : StoreCutOk R μ0 → vb.cutOk R = true) :
    Reaches (μp ++ [Obj.record [] []])
      (.let_ (.aset .checked (.loc r) (.lit (.long (Int64.ofNat ri)))
        (.recCons ".f0" va (.recCons ".f1" vb (.loc μp.length)))) body)
      (CmPair R r ri dcs μ0 (μp ++ [Obj.record [] []]) body) := by
  obtain ⟨hr0, hrn⟩ := int64_ofNat_toInt hd
  -- the record of the second member
  apply Reaches.typed; intro S2 hok2
  obtain ⟨B2, hbt2⟩ := htb _ S2 .refl hok2
  obtain ⟨μ2, vb1, hcp2, hext2⟩ := copy_blank hok2 hvb hbt2
  apply Reaches.step (by stepc)
  -- the pair
  apply Reaches.typed; intro S3 hok3
  obtain ⟨A3, hat3⟩ := hta _ S3 (hext2.append _) hok3
  obtain ⟨hvb1, B3, hbt3⟩ := hok3.recCell (nth?_append_length μ2 _) (k := 0) rfl
  obtain ⟨μ3, rs, hcp3, hext3⟩ := copy_pair hok3 hva hat3 hvb1 hbt3
  apply Reaches.step (by stepc)
  -- the write
  apply Reaches.typed; intro S4 hok4
  obtain ⟨TP, hpt4⟩ := loc_typed (l := μ3.length) hok4 (by
    simp only [List.length_append, List.length_cons, List.length_nil]
    omega)
  obtain ⟨μ4, v', hcp4, hext4⟩ := copy_blank hok4 .loc hpt4
  have hr4 : nth? (μ3 ++ [Obj.record (".f0" :: viewLabels (".f1" :: viewLabels [] 0) 0) rs]) r =
      some (.array dcs) := by sto
  by_cases hrlt : ri < dcs.length
  case neg =>
    exact Reaches.done (.inr ⟨_, by flt (Fault.writeIndex (k := .checked) .loc hr4
      (.inr (by rw [hrn]; omega))), rfl⟩)
  have hblank : nth? dcs (Int64.ofNat ri).toInt.toNat = some none := by
    rw [hrn]; exact hf.2 ri (Nat.le_refl _) hrlt
  apply Reaches.step (.let_ (.write .loc hr4 hr0 hblank hcp4))
  rw [hrn]
  have t2 := t.pushCopy (o := .record (".f1" :: viewLabels [] 0) [some vb1]) hcp2 hext2
    (fun M hM _ => ⟨hbo M hM, trivial⟩) (fun hC _ => by simp [cellsCutOk, hbc hC])
    (fun h => h) (fun h => h) hrl
  have t3 := t2.pushCopy
    (o := .record (".f0" :: viewLabels (".f1" :: viewLabels [] 0) 0) rs) hcp3 hext3
    (fun M hM hMi => by
      have h := hMi.ok_rec (nth?_append_length μ2 _) (fun _ e => by cases e)
      simp only [Obj.ok, cellsOk] at h
      exact ⟨hao M hM, h.1, trivial⟩)
    (fun hC hCi => by
      have h := hCi _ _ (nth?_append_length μ2 _)
      simp [Obj.cutOk, cellsCutOk] at h
      simp [cellsCutOk, hac hC, h])
    (fun h => h) (fun h => h) hrl
  have t4 := t3.pushWrite (k := ri) hcp4 hext4 (fun _ _ _ => by simp [Term.Ok])
    (fun _ _ => by simp [Term.cutOk]) hrl
  exact Reaches.done (.inl ⟨μ4, v', rfl, rfl,
    (hext2.trans (Ext.trans (by grows) hext3)).trans (Ext.trans (by grows) hext4), t4, hrlt⟩)

set_option maxHeartbeats 16000000 in
/--
A turn where the second array has been read to its end and the first has not:
the cell of the first is paired with the last of the second.
-/
theorem cm_onlyA {f g la lb : Term} {xs ys a xi yi ri : Nat} {μ : Store} {scs ycs dcs : Cells}
    {x : Term}
    (ha : nth? μ a = some (cmRec f xs xi scs.length la g ys yi ycs.length lb r ri))
    (hxs : nth? μ xs = some (.array scs)) (hys : nth? μ ys = some (.array ycs))
    (hr : nth? μ r = some (.array dcs))
    (hx : xi < scs.length) (hy : yi = ycs.length) (hd : ri < 2 ^ 63)
    (hcx : nth? scs xi = some (some x)) (hf : FilledTo ri dcs) :
    Reaches μ (.app cmergeWithStep (.loc a)) (CmNext R r f g xs scs.length ys ycs.length (fun a b => a = xi + 1 ∧ b = yi) ri dcs μ) := by
  apply Reaches.typed; intro S hok
  have hx63 := hok.arr_lt hxs
  have hy63 := hok.arr_lt hys
  obtain ⟨hx0, hxn⟩ := int64_ofNat_toInt (by omega : xi < 2 ^ 63)
  have hnex : ¬ Int64.ofNat xi = Int64.ofNat scs.length :=
    fun h => by have := int64_ofNat_inj (by omega) hx63 h; omega
  obtain ⟨hxv, _, _⟩ := hok.arrCell hxs hcx
  obtain ⟨hfv, _⟩ := hok.recCell ha (k := 0) rfl
  obtain ⟨hlav, _⟩ := hok.recCell ha (k := 4) rfl
  obtain ⟨hgv, _⟩ := hok.recCell ha (k := 5) rfl
  obtain ⟨hlbv, _⟩ := hok.recCell ha (k := 9) rfl
  have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
  have hrl : r ≤ μ.length := Nat.le_of_lt (nth?_lt _ _ _ hr)
  have hfok := cmRec_ok (R := R) ha
  have hcx0 := hcx
  rw [← hxn] at hcx
  subst hy
  apply Reaches.step cmergeWithStep_call
  adv
  advcall
  adv
  -- the variant
  apply Reaches.typed; intro S1 hok1
  obtain ⟨_, A1, hxt1⟩ := hok1.arrCell (by sto : nth? _ xs = _) hcx0
  obtain ⟨μ1, v1, hcp1, hext1⟩ := copy_blank hok1 hxv hxt1
  apply Reaches.step (by stepc)
  adv
  have t1 := (Tr.just (R := R) (Tr.refl μ) hcp1 hext1 (fun M hM _ => hM.cell_ok hxs hcx0)
    (fun hC _ => cellsCutOk_nth scs xi x (hC xs _ hxs) hcx0) hrl).push
    (o := .record [] []) (fun _ _ _ => by okk) (fun _ _ => rfl) hrl
  refine Reaches.bind (cm_pair (μp := μ1 ++ [Obj.variant ".f1" v1]) .loc hlbv
    (fun μ' S' he hok' => loc_typed hok' (by
      have := he.length_le
      simp only [List.length_append, List.length_cons, List.length_nil] at this
      omega))
    (fun μ' S' he hok' => (hok'.recCell (k := 9) (he.nth (by sto : nth? _ a = _)) rfl).2)
    (by sto) hd hf t1 hrl (fun _ _ => by simp [Term.Ok]) (fun _ => by simp [Term.cutOk])
    (fun M hM => (hfok.1 M hM).2.2.2) (fun hC => (hfok.2 hC).2.2.2)) ?_
  rintro μ' e' (⟨μ4, v', rfl, rfl, hext4, t4, hrlt⟩ | hq)
  case inr => exact Reaches.done (.inr hq)
  adv
  have e4 : Ext μ μ4 := (Ext.trans (by grows) hext1).trans (Ext.trans (by grows) hext4)
  refine Reaches.done (.inl ⟨_, xi + 1, _, la, lb, μ4, v', rfl, ?ha', ?hr', ?tr, ?same, ?lo,
    ?hi, e4, ?ext2, ⟨rfl, rfl⟩, hrlt⟩)
  case ha' =>
    simp only [cmRec]
    rw [int64_ofNat_succ', int64_ofNat_succ']
    sto
  case hr' => sto
  case tr =>
    refine (Tr.push (Tr.push (Tr.push (Tr.push (Tr.push (Tr.push (Tr.push (Tr.push (Tr.push (Tr.push
      (Tr.push (Tr.push (Tr.push t4 ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_
      ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_)
      <;> trc hfok
  case same => exact fun l o hl h => by sto
  case lo =>
    have := e4.length_le
    simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
    omega
  case hi =>
    simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
    omega
  case ext2 => grows

set_option maxHeartbeats 16000000 in
/--
A turn where the first array has been read to its end and the second has not:
the last of the first is paired with the cell of the second.
-/
theorem cm_onlyB {f g la lb : Term} {xs ys a xi yi ri : Nat} {μ : Store} {scs ycs dcs : Cells}
    {y : Term}
    (ha : nth? μ a = some (cmRec f xs xi scs.length la g ys yi ycs.length lb r ri))
    (hxs : nth? μ xs = some (.array scs)) (hys : nth? μ ys = some (.array ycs))
    (hr : nth? μ r = some (.array dcs))
    (hx : xi = scs.length) (hy : yi < ycs.length) (hd : ri < 2 ^ 63)
    (hcy : nth? ycs yi = some (some y)) (hf : FilledTo ri dcs) :
    Reaches μ (.app cmergeWithStep (.loc a)) (CmNext R r f g xs scs.length ys ycs.length (fun a b => a = xi ∧ b = yi + 1) ri dcs μ) := by
  apply Reaches.typed; intro S hok
  have hx63 := hok.arr_lt hxs
  have hy63 := hok.arr_lt hys
  obtain ⟨hfv, _⟩ := hok.recCell ha (k := 0) rfl
  obtain ⟨hlav, _⟩ := hok.recCell ha (k := 4) rfl
  obtain ⟨hgv, _⟩ := hok.recCell ha (k := 5) rfl
  obtain ⟨hlbv, _⟩ := hok.recCell ha (k := 9) rfl
  obtain ⟨hy0, hyn⟩ := int64_ofNat_toInt (by omega : yi < 2 ^ 63)
  have hney : ¬ Int64.ofNat yi = Int64.ofNat ycs.length :=
    fun h => by have := int64_ofNat_inj (by omega) hy63 h; omega
  obtain ⟨hyv, _, _⟩ := hok.arrCell hys hcy
  have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
  have hrl : r ≤ μ.length := Nat.le_of_lt (nth?_lt _ _ _ hr)
  have hfok := cmRec_ok (R := R) ha
  have hcy0 := hcy
  rw [← hyn] at hcy
  subst hx
  apply Reaches.step cmergeWithStep_call
  adv
  advcall
  adv
  -- the variant
  apply Reaches.typed; intro S1 hok1
  obtain ⟨_, A1, hyt1⟩ := hok1.arrCell (by sto : nth? _ ys = _) hcy0
  obtain ⟨μ1, v1, hcp1, hext1⟩ := copy_blank hok1 hyv hyt1
  apply Reaches.step (by stepc)
  adv
  have t1 := (Tr.just (R := R) (Tr.refl μ) hcp1 hext1 (fun M hM _ => hM.cell_ok hys hcy0)
    (fun hC _ => cellsCutOk_nth ycs yi y (hC ys _ hys) hcy0) hrl).push
    (o := .record [] []) (fun _ _ _ => by okk) (fun _ _ => rfl) hrl
  refine Reaches.bind (cm_pair (μp := μ1 ++ [Obj.variant ".f1" v1]) hlav .loc
    (fun μ' S' he hok' => (hok'.recCell (k := 4) (he.nth (by sto : nth? _ a = _)) rfl).2)
    (fun μ' S' he hok' => loc_typed hok' (by
      have := he.length_le
      simp only [List.length_append, List.length_cons, List.length_nil] at this
      omega))
    (by sto) hd hf t1 hrl (fun M hM => (hfok.1 M hM).2.1) (fun hC => (hfok.2 hC).2.1)
    (fun _ _ => by simp [Term.Ok]) (fun _ => by simp [Term.cutOk])) ?_
  rintro μ' e' (⟨μ4, v', rfl, rfl, hext4, t4, hrlt⟩ | hq)
  case inr => exact Reaches.done (.inr hq)
  adv
  have e4 : Ext μ μ4 := (Ext.trans (by grows) hext1).trans (Ext.trans (by grows) hext4)
  refine Reaches.done (.inl ⟨_, _, yi + 1, la, lb, μ4, v', rfl, ?ha', ?hr', ?tr, ?same, ?lo,
    ?hi, e4, ?ext2, ⟨rfl, rfl⟩, hrlt⟩)
  case ha' =>
    simp only [cmRec]
    rw [int64_ofNat_succ', int64_ofNat_succ']
    sto
  case hr' => sto
  case tr =>
    refine (Tr.push (Tr.push (Tr.push (Tr.push (Tr.push (Tr.push (Tr.push (Tr.push (Tr.push (Tr.push
      (Tr.push (Tr.push (Tr.push t4 ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_
      ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_)
      <;> trc hfok
  case same => exact fun l o hl h => by sto
  case lo =>
    have := e4.length_le
    simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
    omega
  case hi =>
    simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
    omega
  case ext2 => grows

/-- The last turn, where both arrays have been read to their ends: the new array is made
the cells that were written. -/
theorem cm_end {f g la lb : Term} {xs ys a xi yi ri : Nat} {μ : Store} {scs ycs dcs : Cells}
    (ha : nth? μ a = some (cmRec f xs xi scs.length la g ys yi ycs.length lb r ri))
    (hxs : nth? μ xs = some (.array scs)) (hys : nth? μ ys = some (.array ycs))
    (hr : nth? μ r = some (.array dcs)) (hx : xi = scs.length) (hy : yi = ycs.length)
    (hri : ri ≤ dcs.length) (hf : FilledTo ri dcs) :
    Reaches μ (.app cmergeWithStep (.loc a)) (fun μ' e' =>
      e' = .loc r ∧ (∃ dcs', nth? μ' r = some (.array dcs') ∧ Written dcs') ∧ Tr R r μ μ') := by
  apply Reaches.typed; intro S hok
  have hx63 := hok.arr_lt hxs
  have hy63 := hok.arr_lt hys
  obtain ⟨hfv, _⟩ := hok.recCell ha (k := 0) rfl
  obtain ⟨hlav, _⟩ := hok.recCell ha (k := 4) rfl
  obtain ⟨hgv, _⟩ := hok.recCell ha (k := 5) rfl
  obtain ⟨hlbv, _⟩ := hok.recCell ha (k := 9) rfl
  have hd63 := hok.arr_lt hr
  have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
  subst hx
  subst hy
  obtain ⟨hr0, hrn⟩ := int64_ofNat_toInt (by omega : ri < 2 ^ 63)
  have har' : nth? (setNth μ r (.array (dcs.take ri))) a =
      some (cmRec f xs scs.length scs.length la g ys ycs.length ycs.length lb r ri) := by
    rw [nth?_setNth_ne μ r a _ har]; exact ha
  apply Reaches.step cmergeWithStep_call
  adv
  apply Reaches.step (.let_ (.cut hr hr0 (by rw [hrn]; exact hri)))
  rw [hrn]
  adv
  exact Reaches.done ⟨rfl, ⟨_, nth?_setNth_eq _ _ _ (nth?_lt _ _ _ hr), hf.take hri⟩,
    Tr.cut hr _⟩

/-- A turn that comes to a cell of the first array that was not written. -/
theorem cm_blankA {f g la lb : Term} {xs ys a xi yi ri : Nat} {μ : Store} {scs ycs : Cells}
    {S : Ctx} (hok : StoreOk S μ) (ha : nth? μ a = some (cmRec f xs xi scs.length la g ys yi ycs.length lb r ri))
    (hxs : nth? μ xs = some (.array scs)) (hys : nth? μ ys = some (.array ycs))
    (hx : xi < scs.length) (hy : yi ≤ ycs.length) (hcx : nth? scs xi = some none) :
    ∃ e', Steps μ (.app cmergeWithStep (.loc a)) μ e' ∧ Fault .unwritten μ e' := by
  have hx63 := hok.arr_lt hxs
  have hy63 := hok.arr_lt hys
  obtain ⟨hfv, _⟩ := hok.recCell ha (k := 0) rfl
  obtain ⟨hlav, _⟩ := hok.recCell ha (k := 4) rfl
  obtain ⟨hgv, _⟩ := hok.recCell ha (k := 5) rfl
  obtain ⟨hlbv, _⟩ := hok.recCell ha (k := 9) rfl
  obtain ⟨hx0, hxn⟩ := int64_ofNat_toInt (by omega : xi < 2 ^ 63)
  have hnex : ¬ Int64.ofNat xi = Int64.ofNat scs.length :=
    fun h => by have := int64_ofNat_inj (by omega) hx63 h; omega
  rw [← hxn] at hcx
  by_cases hyend : yi = ycs.length
  · subst hyend
    refine ⟨?efault, ?runfault, ?isfault⟩
    case runfault =>
      apply Steps.step cmergeWithStep_call
      stps
      exact .refl
    case isfault => flt (Fault.readUnwritten (k := .checked) hxs hx0 hcx)
  · have hney : ¬ Int64.ofNat yi = Int64.ofNat ycs.length :=
      fun h => hyend (int64_ofNat_inj (by omega) hy63 h)
    refine ⟨?efault2, ?runfault2, ?isfault2⟩
    case runfault2 =>
      apply Steps.step cmergeWithStep_call
      stps
      exact .refl
    case isfault2 => flt (Fault.readUnwritten (k := .checked) hxs hx0 hcx)

/-- A turn that comes to a cell of the second array that was not written, the first
having been read to its end. -/
theorem cm_blankB {f g la lb : Term} {xs ys a xi yi ri : Nat} {μ : Store} {scs ycs : Cells}
    {S : Ctx} (hok : StoreOk S μ) (ha : nth? μ a = some (cmRec f xs xi scs.length la g ys yi ycs.length lb r ri))
    (hxs : nth? μ xs = some (.array scs)) (hys : nth? μ ys = some (.array ycs))
    (hx : xi = scs.length) (hy : yi < ycs.length) (hcy : nth? ycs yi = some none) :
    ∃ e', Steps μ (.app cmergeWithStep (.loc a)) μ e' ∧ Fault .unwritten μ e' := by
  have hx63 := hok.arr_lt hxs
  have hy63 := hok.arr_lt hys
  obtain ⟨hfv, _⟩ := hok.recCell ha (k := 0) rfl
  obtain ⟨hlav, _⟩ := hok.recCell ha (k := 4) rfl
  obtain ⟨hgv, _⟩ := hok.recCell ha (k := 5) rfl
  obtain ⟨hlbv, _⟩ := hok.recCell ha (k := 9) rfl
  obtain ⟨hy0, hyn⟩ := int64_ofNat_toInt (by omega : yi < 2 ^ 63)
  have hney : ¬ Int64.ofNat yi = Int64.ofNat ycs.length :=
    fun h => by have := int64_ofNat_inj (by omega) hy63 h; omega
  rw [← hyn] at hcy
  subst hx
  refine ⟨?efault, ?runfault, ?isfault⟩
  case runfault =>
    apply Steps.step cmergeWithStep_call
    stps
    exact .refl
  case isfault => flt (Fault.readUnwritten (k := .checked) hys hy0 hcy)

set_option maxHeartbeats 32000000 in
/--
A turn of the loop where neither array has been read to its end, in three
parts: up to the call of the first function with a cell of the first array;
from what that call came back with, in whatever store it left, up to the call
of the second function with a cell of the second array; and from what that
came back with to the next turn, with a pair written to one more cell of the
new array. What is asked of the stores the calls leave is that the loop's
arguments, the cells and the new array are still there.
-/
theorem cm_turn {f g la lb : Term} {xs ys a xi yi ri : Nat} {μ : Store}
    {scs ycs : Cells} {S : Ctx} (hok : StoreOk S μ)
    (ha : nth? μ a = some (cmRec f xs xi scs.length la g ys yi ycs.length lb r ri))
    (hxs : nth? μ xs = some (.array scs)) (hys : nth? μ ys = some (.array ycs))
    (hx : xi < scs.length) (hy : yi < ycs.length) (hd : ri < 2 ^ 63) {x : Term}
    (hcx : nth? scs xi = some (some x)) :
    ∃ rest1, Steps μ (.app cmergeWithStep (.loc a))
        (μ ++ [.record [] []] ++ [.record [".f0"] [some x]])
        (.let_ (.app f (.loc (μ ++ [Obj.record [] []]).length)) rest1) ∧
      (∀ S A w, HasType S [] (.let_ w rest1) A → Value w → ∃ n, w = .lit (.long n)) ∧
      (∀ (μ1 : Store) (n1 : Int64) (ycs1 : Cells),
        nth? μ1 a = some (cmRec f xs xi scs.length la g ys yi ycs.length lb r ri) → nth? μ1 ys = some (.array ycs1) →
        nth? ycs1 yi = some none →
        ∃ e', Steps μ1 (.let_ (.lit (.long n1)) rest1) μ1 e' ∧ Fault .unwritten μ1 e') ∧
      ∀ (μ1 : Store) (n1 : Int64) (ycs1 : Cells) (y : Term),
        nth? μ1 a = some (cmRec f xs xi scs.length la g ys yi ycs.length lb r ri) → nth? μ1 ys = some (.array ycs1) →
        nth? ycs1 yi = some (some y) → Value y →
        ∃ rest2, Steps μ1 (.let_ (.lit (.long n1)) rest1)
            (μ1 ++ [.record [] []] ++ [.record [".f0"] [some y]])
            (.let_ (.app g (.loc (μ1 ++ [Obj.record [] []]).length)) rest2) ∧
          (∀ S A w, HasType S [] (.let_ w rest2) A → Value w → ∃ n, w = .lit (.long n)) ∧
          ∀ (μ2 : Store) (n2 : Int64) (scs2 ycs2 dcs : Cells) (x2 y2 : Term),
            nth? μ2 a = some (cmRec f xs xi scs.length la g ys yi ycs.length lb r ri) →
            nth? μ2 xs = some (.array scs2) → nth? scs2 xi = some (some x2) →
            nth? μ2 ys = some (.array ycs2) → nth? ycs2 yi = some (some y2) →
            nth? μ2 r = some (.array dcs) → FilledTo ri dcs →
            Reaches μ2 (.let_ (.lit (.long n2)) rest2) (CmNext R r f g xs scs.length ys ycs.length
              (fun a b => (a = xi + 1 ∧ b = yi) ∨ (a = xi ∧ b = yi + 1) ∨ (a = xi + 1 ∧ b = yi + 1))
              ri dcs μ2) := by
  have hx63 := hok.arr_lt hxs
  have hy63 := hok.arr_lt hys
  obtain ⟨hfv, _⟩ := hok.recCell ha (k := 0) rfl
  obtain ⟨hlav, _⟩ := hok.recCell ha (k := 4) rfl
  obtain ⟨hgv, _⟩ := hok.recCell ha (k := 5) rfl
  obtain ⟨hlbv, _⟩ := hok.recCell ha (k := 9) rfl
  obtain ⟨hx0, hxn⟩ := int64_ofNat_toInt (by omega : xi < 2 ^ 63)
  obtain ⟨hy0, hyn⟩ := int64_ofNat_toInt (by omega : yi < 2 ^ 63)
  have hnex : ¬ Int64.ofNat xi = Int64.ofNat scs.length :=
    fun h => by have := int64_ofNat_inj (by omega) hx63 h; omega
  have hney : ¬ Int64.ofNat yi = Int64.ofNat ycs.length :=
    fun h => by have := int64_ofNat_inj (by omega) hy63 h; omega
  obtain ⟨hxv, _, _⟩ := hok.arrCell hxs hcx
  rw [← hxn] at hcx
  refine ⟨?rest1, ?run1, ?long1, ?blank2, ?next⟩
  case run1 =>
    apply Steps.step cmergeWithStep_call
    stps
    exact .refl
  case long1 =>
    intro S A w ht hv
    cases ht with
    | let_ hw hb =>
      cases hb with
      | let_ _ hb2 =>
        cases hb2 with
        | ite hc _ _ =>
          cases hc with
          | op2 hsig h1 h2 =>
            cases hsig
            cases h1 with
            | var hl =>
              cases hl
              exact canon_long hv hw
  case blank2 =>
    intro μ1 n1 ycs1 ha1 hys1 hcy1
    rw [← hyn] at hcy1
    refine ⟨?efault, ?runfault, ?isfault⟩
    case runfault =>
      stps
      exact .refl
    case isfault => flt (Fault.readUnwritten (k := .checked) hys1 hy0 hcy1)
  case next =>
    intro μ1 n1 ycs1 y ha1 hys1 hcy1 hyv
    rw [← hyn] at hcy1
    refine ⟨?rest2, ?run2, ?long2, ?fin⟩
    case run2 =>
      stps
      exact .refl
    case long2 =>
      intro S A w ht hv
      cases ht with
      | let_ hw hb =>
        cases hb with
        | ite hc _ _ =>
          cases hc with
          | op2 hsig h1 h2 =>
            cases hsig
            cases h2 with
            | var hl =>
              cases hl
              exact canon_long hv hw
    case fin =>
      intro μ2 n2 scs2 ycs2 dcs x2 y2 ha2 hxs2 hcx2 hys2 hcy2 hr2 hf
      apply Reaches.typed; intro S2 hok2
      obtain ⟨hxv2, _, _⟩ := hok2.arrCell hxs2 hcx2
      obtain ⟨hyv2, _, _⟩ := hok2.arrCell hys2 hcy2
      have hcx20 := hcx2
      have hcy20 := hcy2
      rw [← hxn] at hcx2
      rw [← hyn] at hcy2
      have har : a ≠ r := ne_of_obj ha2 hr2 (fun e => by cases e)
      have hrl : r ≤ μ2.length := Nat.le_of_lt (nth?_lt _ _ _ hr2)
      have hfok := cmRec_ok (R := R) ha2
      by_cases hlt1 : n1 < n2
      · -- the cell of the first array is the lesser
        adv
        advcall
        adv
        apply Reaches.typed; intro S1 hok1
        obtain ⟨_, A1, hxt1⟩ := hok1.arrCell (by sto : nth? _ xs = _) hcx20
        obtain ⟨μ1, v1, hcp1, hext1⟩ := copy_blank hok1 hxv2 hxt1
        apply Reaches.step (by stepc)
        adv
        have t1 := (Tr.just (R := R) (Tr.refl μ2) hcp1 hext1 (fun M hM _ => hM.cell_ok hxs2 hcx20)
          (fun hC _ => cellsCutOk_nth scs2 xi x2 (hC xs _ hxs2) hcx20) hrl).push
          (o := .record [] []) (fun _ _ _ => by okk) (fun _ _ => rfl) hrl
        refine Reaches.bind (cm_pair (μp := μ1 ++ [Obj.variant ".f1" v1]) .loc hlbv
          (fun μ' S' he hok' => loc_typed hok' (by
            have := he.length_le
            simp only [List.length_append, List.length_cons, List.length_nil] at this
            omega))
          (fun μ' S' he hok' => (hok'.recCell (k := 9) (he.nth (by sto : nth? _ a = _)) rfl).2)
          (by sto) hd hf t1 hrl (fun _ _ => by simp [Term.Ok]) (fun _ => by simp [Term.cutOk])
          (fun M hM => (hfok.1 M hM).2.2.2) (fun hC => (hfok.2 hC).2.2.2)) ?_
        rintro μ' e' (⟨μ4, v', rfl, rfl, hext4, t4, hrlt⟩ | hq)
        rotate_left
        · exact Reaches.done (.inr hq)
        adv
        have e4 : Ext μ2 μ4 := (Ext.trans (by grows) hext1).trans (Ext.trans (by grows) hext4)
        refine Reaches.done (.inl ⟨_, xi + 1, yi, .loc μ1.length, lb, μ4, v', rfl, ?ha', ?hr', ?tr, ?same, ?lo,
          ?hi, e4, ?ext2, .inl ⟨rfl, rfl⟩, hrlt⟩)
        case ha' =>
          simp only [cmRec]
          rw [int64_ofNat_succ', int64_ofNat_succ']
          sto
        case hr' => sto
        case tr =>
          refine (Tr.push (Tr.push (Tr.push (Tr.push (Tr.push (Tr.push (Tr.push (Tr.push (Tr.push
            (Tr.push (Tr.push (Tr.push (Tr.push t4 ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_)
            ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_)
            <;> trc hfok
        case same => exact fun l o hl h => by sto
        case lo =>
          have := e4.length_le
          simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
          omega
        case hi =>
          simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
          omega
        case ext2 => grows

      · by_cases hgt1 : n1 > n2
        · -- the cell of the second array is the lesser
          adv
          advcall
          adv
          apply Reaches.typed; intro S1 hok1
          obtain ⟨_, A1, hyt1⟩ := hok1.arrCell (by sto : nth? _ ys = _) hcy20
          obtain ⟨μ1, v1, hcp1, hext1⟩ := copy_blank hok1 hyv2 hyt1
          apply Reaches.step (by stepc)
          adv
          have t1 := (Tr.just (R := R) (Tr.refl μ2) hcp1 hext1 (fun M hM _ => hM.cell_ok hys2 hcy20)
            (fun hC _ => cellsCutOk_nth ycs2 yi y2 (hC ys _ hys2) hcy20) hrl).push
            (o := .record [] []) (fun _ _ _ => by okk) (fun _ _ => rfl) hrl
          refine Reaches.bind (cm_pair (μp := μ1 ++ [Obj.variant ".f1" v1]) hlav .loc
            (fun μ' S' he hok' => (hok'.recCell (k := 4) (he.nth (by sto : nth? _ a = _)) rfl).2)
            (fun μ' S' he hok' => loc_typed hok' (by
              have := he.length_le
              simp only [List.length_append, List.length_cons, List.length_nil] at this
              omega))
            (by sto) hd hf t1 hrl (fun M hM => (hfok.1 M hM).2.1) (fun hC => (hfok.2 hC).2.1)
            (fun _ _ => by simp [Term.Ok]) (fun _ => by simp [Term.cutOk])) ?_
          rintro μ' e' (⟨μ4, v', rfl, rfl, hext4, t4, hrlt⟩ | hq)
          rotate_left
          · exact Reaches.done (.inr hq)
          adv
          have e4 : Ext μ2 μ4 := (Ext.trans (by grows) hext1).trans (Ext.trans (by grows) hext4)
          refine Reaches.done (.inl ⟨_, xi, yi + 1, la, .loc μ1.length, μ4, v', rfl, ?ha', ?hr', ?tr, ?same, ?lo,
            ?hi, e4, ?ext2, .inr (.inl ⟨rfl, rfl⟩), hrlt⟩)
          case ha' =>
            simp only [cmRec]
            rw [int64_ofNat_succ', int64_ofNat_succ']
            sto
          case hr' => sto
          case tr =>
            refine (Tr.push (Tr.push (Tr.push (Tr.push (Tr.push (Tr.push (Tr.push (Tr.push (Tr.push
              (Tr.push (Tr.push (Tr.push (Tr.push t4 ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_
              ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_)
              <;> trc hfok
          case same => exact fun l o hl h => by sto
          case lo =>
            have := e4.length_le
            simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
            omega
          case hi =>
            simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
            omega
          case ext2 => grows

        · -- neither is: both go on
          adv
          advcall
          adv
          apply Reaches.typed; intro S1 hok1
          obtain ⟨_, A1, hxt1⟩ := hok1.arrCell (by sto : nth? _ xs = _) hcx20
          obtain ⟨μ1, v1, hcp1, hext1⟩ := copy_blank hok1 hxv2 hxt1
          apply Reaches.step (by stepc)
          adv
          advcall
          adv
          apply Reaches.typed; intro S1b hok1b
          obtain ⟨_, A1b, hyt1⟩ := hok1b.arrCell (by sto : nth? _ ys = _) hcy20
          obtain ⟨μ1b, v1b, hcp1b, hext1b⟩ := copy_blank hok1b hyv2 hyt1
          apply Reaches.step (by stepc)
          adv
          have t1a := Tr.just (R := R) (Tr.refl μ2) hcp1 hext1 (fun M hM _ => hM.cell_ok hxs2 hcx20)
            (fun hC _ => cellsCutOk_nth scs2 xi x2 (hC xs _ hxs2) hcx20) hrl
          have t1 := (Tr.just (R := R) t1a hcp1b hext1b (fun M hM _ => hM.cell_ok hys2 hcy20)
            (fun hC _ => cellsCutOk_nth ycs2 yi y2 (hC ys _ hys2) hcy20) hrl).push
            (o := .record [] []) (fun _ _ _ => by okk) (fun _ _ => rfl) hrl
          have hl1b := hext1b.length_le
          simp only [List.length_append, List.length_cons, List.length_nil] at hl1b
          refine Reaches.bind (cm_pair (μp := μ1b ++ [Obj.variant ".f1" v1b]) .loc .loc
            (fun μ' S' he hok' => loc_typed hok' (by
              have := he.length_le
              simp only [List.length_append, List.length_cons, List.length_nil] at this
              omega))
            (fun μ' S' he hok' => loc_typed hok' (by
              have := he.length_le
              simp only [List.length_append, List.length_cons, List.length_nil] at this
              omega))
            (by sto) hd hf t1 hrl (fun _ _ => by simp [Term.Ok]) (fun _ => by simp [Term.cutOk])
            (fun _ _ => by simp [Term.Ok]) (fun _ => by simp [Term.cutOk])) ?_
          rintro μ' e' (⟨μ4, v', rfl, rfl, hext4, t4, hrlt⟩ | hq)
          rotate_left
          · exact Reaches.done (.inr hq)
          adv
          have e4 : Ext μ2 μ4 := ((Ext.trans (by grows) hext1).trans (Ext.trans (by grows) hext1b)).trans
            (Ext.trans (by grows) hext4)
          refine Reaches.done (.inl ⟨_, xi + 1, yi + 1, .loc μ1.length, .loc μ1b.length, μ4, v', rfl, ?ha', ?hr', ?tr, ?same, ?lo,
            ?hi, e4, ?ext2, .inr (.inr ⟨rfl, rfl⟩), hrlt⟩)
          case ha' =>
            simp only [cmRec]
            rw [int64_ofNat_succ', int64_ofNat_succ', int64_ofNat_succ']
            sto
          case hr' => sto
          case tr =>
            refine (Tr.push (Tr.push (Tr.push (Tr.push (Tr.push (Tr.push (Tr.push (Tr.push (Tr.push
              (Tr.push (Tr.push (Tr.push (Tr.push t4 ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_
              ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_)
              <;> trc hfok
          case same => exact fun l o hl h => by sto
          case lo =>
            have := e4.length_le
            simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
            omega
          case hi =>
            simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
            omega
          case ext2 => grows

end HobbesCore
