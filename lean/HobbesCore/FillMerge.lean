/-
`mergeWith`: a loop that calls a function it was handed, writes the front of a
new array, and then sets the array's length to what it wrote.

    mergeWithStep p xs xi xe ys yi ye r ri =
      let xend = (xi == xe); yend = (yi == ye) in
      if (xend and yend) then do { unsafeSetLength(r, ri); return r }
      else if yend then
        do { copyRange(r, ri, xs, xi, xe); unsafeSetLength(r, ri+(xe-xi)); return r }
      else if xend then
        do { copyRange(r, ri, ys, yi, ye); unsafeSetLength(r, ri+(ye-yi)); return r }
      else (let xp = p(xs[xi]); yp = p(ys[yi]) in
        if (xp < yp) then
          do { r[ri] <- xs[xi]; return mergeWithStep(p, xs, xi+1L, xe, ys, yi, ye, r, ri+1L) }
        else if (yp < xp) then
          do { r[ri] <- ys[yi]; return mergeWithStep(p, xs, xi, xe, ys, yi+1L, ye, r, ri+1L) }
        else
          do { r[ri] <- ys[yi]; return mergeWithStep(p, xs, xi+1L, xe, ys, yi+1L, ye, r, ri+1L) })
    mergeWith p xs ys =
      let xe = length(xs); ye = length(ys) in
        mergeWithStep(p, xs, 0L, xe, ys, 0L, ye, newArray(addArrayLengths(xe, ye)), 0L)

The loop is taken a turn at a time, with nothing said of what `p` does: what a
turn does up to each call of `p`, and from what the call came back with.
`HobbesCore/RegistryMerge.lean` puts the turns together twice, for the two
things a function of the registry has to be shown to do.
-/
import HobbesCore.RegistrySelectKeys
import HobbesCore.RegistryConcat

namespace HobbesCore

/-- The fault of the part of a term that is evaluated next, as a fault of the term. -/
syntax "flt " term : tactic
macro_rules | `(tactic| flt $h) => `(tactic| first
  | exact $h
  | (apply Fault.let_; flt $h) | (apply Fault.ite; flt $h) | (apply Fault.proj; flt $h)
  | (apply Fault.op2L; flt $h) | (apply Fault.op2R; val; flt $h)
  | (apply Fault.appR; val; flt $h) | (apply Fault.argConsL; flt $h)
  | (apply Fault.argConsR; val; flt $h)
  | (apply Fault.recConsL; flt $h) | (apply Fault.recConsR; val; flt $h)
  | (apply Fault.inj; flt $h)
  | (apply Fault.aidxL; flt $h) | (apply Fault.aidxR; val; flt $h)
  | (apply Fault.asetA; flt $h) | (apply Fault.asetI; val; flt $h)
  | (apply Fault.asetV; val; val; flt $h)
  | (apply Fault.acutA; flt $h) | (apply Fault.acutN; val; flt $h)
  | (apply Fault.alen; flt $h) | (apply Fault.anew; flt $h))

def mergeWithStep : Term :=
  .fixfn (.let_ (.op2 (.cmp .eq .long) (.proj (.var 0) ".f2") (.proj (.var 0) ".f3"))
    (.let_ (.op2 (.cmp .eq .long) (.proj (.var 1) ".f5") (.proj (.var 1) ".f6"))
      (.ite (.ite (.var 1)
          (.var 0)
          (.lit (.bool false)))
        (.let_ (.acut (.proj (.var 2) ".f7") (.proj (.var 2) ".f8"))
          (.proj (.var 3) ".f7"))
        (.ite (.var 0)
          (.let_ (.app copyRangeFn
              (.argCons ".f0" (.proj (.var 2) ".f7")
                (.argCons ".f1" (.proj (.var 2) ".f8")
                  (.argCons ".f2" (.proj (.var 2) ".f1")
                    (.argCons ".f3" (.proj (.var 2) ".f2")
                      (.argCons ".f4" (.proj (.var 2) ".f3")
                        .recNil))))))
            (.let_ (.acut (.proj (.var 3) ".f7") (.op2 (.arith .add .long) (.proj (.var 3) ".f8") (.op2 (.arith .sub .long) (.proj (.var 3) ".f3") (.proj (.var 3) ".f2"))))
              (.proj (.var 4) ".f7")))
          (.ite (.var 1)
            (.let_ (.app copyRangeFn
                (.argCons ".f0" (.proj (.var 2) ".f7")
                  (.argCons ".f1" (.proj (.var 2) ".f8")
                    (.argCons ".f2" (.proj (.var 2) ".f4")
                      (.argCons ".f3" (.proj (.var 2) ".f5")
                        (.argCons ".f4" (.proj (.var 2) ".f6")
                          .recNil))))))
              (.let_ (.acut (.proj (.var 3) ".f7") (.op2 (.arith .add .long) (.proj (.var 3) ".f8") (.op2 (.arith .sub .long) (.proj (.var 3) ".f6") (.proj (.var 3) ".f5"))))
                (.proj (.var 4) ".f7")))
            (.let_ (.app (.proj (.var 2) ".f0")
                (.argCons ".f0" (.aidx .checked (.proj (.var 2) ".f1") (.proj (.var 2) ".f2"))
                  .recNil))
              (.let_ (.app (.proj (.var 3) ".f0")
                  (.argCons ".f0" (.aidx .checked (.proj (.var 3) ".f4") (.proj (.var 3) ".f5"))
                    .recNil))
                (.ite (.op2 (.cmp .lt .long) (.var 1) (.var 0))
                  (.let_ (.aset .checked (.proj (.var 4) ".f7") (.proj (.var 4) ".f8") (.aidx .checked (.proj (.var 4) ".f1") (.proj (.var 4) ".f2")))
                    (.app (.var 6)
                      (.argCons ".f0" (.proj (.var 5) ".f0")
                        (.argCons ".f1" (.proj (.var 5) ".f1")
                          (.argCons ".f2" (.op2 (.arith .add .long) (.proj (.var 5) ".f2") (.lit (.long 1)))
                          (.argCons ".f3" (.proj (.var 5) ".f3")
                          (.argCons ".f4" (.proj (.var 5) ".f4")
                          (.argCons ".f5" (.proj (.var 5) ".f5")
                          (.argCons ".f6" (.proj (.var 5) ".f6")
                          (.argCons ".f7" (.proj (.var 5) ".f7")
                          (.argCons ".f8" (.op2 (.arith .add .long) (.proj (.var 5) ".f8") (.lit (.long 1)))
                          .recNil)))))))))))
                  (.ite (.op2 (.cmp .lt .long) (.var 0) (.var 1))
                    (.let_ (.aset .checked (.proj (.var 4) ".f7") (.proj (.var 4) ".f8") (.aidx .checked (.proj (.var 4) ".f4") (.proj (.var 4) ".f5")))
                      (.app (.var 6)
                        (.argCons ".f0" (.proj (.var 5) ".f0")
                          (.argCons ".f1" (.proj (.var 5) ".f1")
                          (.argCons ".f2" (.proj (.var 5) ".f2")
                          (.argCons ".f3" (.proj (.var 5) ".f3")
                          (.argCons ".f4" (.proj (.var 5) ".f4")
                          (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.var 5) ".f5") (.lit (.long 1)))
                          (.argCons ".f6" (.proj (.var 5) ".f6")
                          (.argCons ".f7" (.proj (.var 5) ".f7")
                          (.argCons ".f8" (.op2 (.arith .add .long) (.proj (.var 5) ".f8") (.lit (.long 1)))
                          .recNil)))))))))))
                    (.let_ (.aset .checked (.proj (.var 4) ".f7") (.proj (.var 4) ".f8") (.aidx .checked (.proj (.var 4) ".f4") (.proj (.var 4) ".f5")))
                      (.app (.var 6)
                        (.argCons ".f0" (.proj (.var 5) ".f0")
                          (.argCons ".f1" (.proj (.var 5) ".f1")
                          (.argCons ".f2" (.op2 (.arith .add .long) (.proj (.var 5) ".f2") (.lit (.long 1)))
                          (.argCons ".f3" (.proj (.var 5) ".f3")
                          (.argCons ".f4" (.proj (.var 5) ".f4")
                          (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.var 5) ".f5") (.lit (.long 1)))
                          (.argCons ".f6" (.proj (.var 5) ".f6")
                          (.argCons ".f7" (.proj (.var 5) ".f7")
                          (.argCons ".f8" (.op2 (.arith .add .long) (.proj (.var 5) ".f8") (.lit (.long 1)))
                          .recNil))))))))))))))))))))

@[unfolds] theorem mergeWithStep_subst (σ : Nat → Term) : mergeWithStep.subst σ = mergeWithStep := rfl

@[unfolds] theorem mergeWithStep_rename (ξ : Nat → Nat) : mergeWithStep.rename ξ = mergeWithStep := rfl

theorem mergeWithStep_call {μ : Store} {a : Nat} : Step μ (.app mergeWithStep (.loc a)) μ
  (.let_ (.op2 (.cmp .eq .long) (.proj (.loc a) ".f2") (.proj (.loc a) ".f3"))
    (.let_ (.op2 (.cmp .eq .long) (.proj (.loc a) ".f5") (.proj (.loc a) ".f6"))
      (.ite (.ite (.var 1)
          (.var 0)
          (.lit (.bool false)))
        (.let_ (.acut (.proj (.loc a) ".f7") (.proj (.loc a) ".f8"))
          (.proj (.loc a) ".f7"))
        (.ite (.var 0)
          (.let_ (.app copyRangeFn
              (.argCons ".f0" (.proj (.loc a) ".f7")
                (.argCons ".f1" (.proj (.loc a) ".f8")
                  (.argCons ".f2" (.proj (.loc a) ".f1")
                    (.argCons ".f3" (.proj (.loc a) ".f2")
                      (.argCons ".f4" (.proj (.loc a) ".f3")
                        .recNil))))))
            (.let_ (.acut (.proj (.loc a) ".f7") (.op2 (.arith .add .long) (.proj (.loc a) ".f8") (.op2 (.arith .sub .long) (.proj (.loc a) ".f3") (.proj (.loc a) ".f2"))))
              (.proj (.loc a) ".f7")))
          (.ite (.var 1)
            (.let_ (.app copyRangeFn
                (.argCons ".f0" (.proj (.loc a) ".f7")
                  (.argCons ".f1" (.proj (.loc a) ".f8")
                    (.argCons ".f2" (.proj (.loc a) ".f4")
                      (.argCons ".f3" (.proj (.loc a) ".f5")
                        (.argCons ".f4" (.proj (.loc a) ".f6")
                          .recNil))))))
              (.let_ (.acut (.proj (.loc a) ".f7") (.op2 (.arith .add .long) (.proj (.loc a) ".f8") (.op2 (.arith .sub .long) (.proj (.loc a) ".f6") (.proj (.loc a) ".f5"))))
                (.proj (.loc a) ".f7")))
            (.let_ (.app (.proj (.loc a) ".f0")
                (.argCons ".f0" (.aidx .checked (.proj (.loc a) ".f1") (.proj (.loc a) ".f2"))
                  .recNil))
              (.let_ (.app (.proj (.loc a) ".f0")
                  (.argCons ".f0" (.aidx .checked (.proj (.loc a) ".f4") (.proj (.loc a) ".f5"))
                    .recNil))
                (.ite (.op2 (.cmp .lt .long) (.var 1) (.var 0))
                  (.let_ (.aset .checked (.proj (.loc a) ".f7") (.proj (.loc a) ".f8") (.aidx .checked (.proj (.loc a) ".f1") (.proj (.loc a) ".f2")))
                    (.app mergeWithStep
                      (.argCons ".f0" (.proj (.loc a) ".f0")
                        (.argCons ".f1" (.proj (.loc a) ".f1")
                          (.argCons ".f2" (.op2 (.arith .add .long) (.proj (.loc a) ".f2") (.lit (.long 1)))
                          (.argCons ".f3" (.proj (.loc a) ".f3")
                          (.argCons ".f4" (.proj (.loc a) ".f4")
                          (.argCons ".f5" (.proj (.loc a) ".f5")
                          (.argCons ".f6" (.proj (.loc a) ".f6")
                          (.argCons ".f7" (.proj (.loc a) ".f7")
                          (.argCons ".f8" (.op2 (.arith .add .long) (.proj (.loc a) ".f8") (.lit (.long 1)))
                          .recNil)))))))))))
                  (.ite (.op2 (.cmp .lt .long) (.var 0) (.var 1))
                    (.let_ (.aset .checked (.proj (.loc a) ".f7") (.proj (.loc a) ".f8") (.aidx .checked (.proj (.loc a) ".f4") (.proj (.loc a) ".f5")))
                      (.app mergeWithStep
                        (.argCons ".f0" (.proj (.loc a) ".f0")
                          (.argCons ".f1" (.proj (.loc a) ".f1")
                          (.argCons ".f2" (.proj (.loc a) ".f2")
                          (.argCons ".f3" (.proj (.loc a) ".f3")
                          (.argCons ".f4" (.proj (.loc a) ".f4")
                          (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.loc a) ".f5") (.lit (.long 1)))
                          (.argCons ".f6" (.proj (.loc a) ".f6")
                          (.argCons ".f7" (.proj (.loc a) ".f7")
                          (.argCons ".f8" (.op2 (.arith .add .long) (.proj (.loc a) ".f8") (.lit (.long 1)))
                          .recNil)))))))))))
                    (.let_ (.aset .checked (.proj (.loc a) ".f7") (.proj (.loc a) ".f8") (.aidx .checked (.proj (.loc a) ".f4") (.proj (.loc a) ".f5")))
                      (.app mergeWithStep
                        (.argCons ".f0" (.proj (.loc a) ".f0")
                          (.argCons ".f1" (.proj (.loc a) ".f1")
                          (.argCons ".f2" (.op2 (.arith .add .long) (.proj (.loc a) ".f2") (.lit (.long 1)))
                          (.argCons ".f3" (.proj (.loc a) ".f3")
                          (.argCons ".f4" (.proj (.loc a) ".f4")
                          (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.loc a) ".f5") (.lit (.long 1)))
                          (.argCons ".f6" (.proj (.loc a) ".f6")
                          (.argCons ".f7" (.proj (.loc a) ".f7")
                          (.argCons ".f8" (.op2 (.arith .add .long) (.proj (.loc a) ".f8") (.lit (.long 1)))
                          .recNil)))))))))))))))))))) :=
  Step.betaFix .loc

def mergeWithFn : Term :=
  .fixfn (.let_ (.alen (.proj (.var 0) ".f1"))
    (.let_ (.alen (.proj (.var 1) ".f2"))
      (.app mergeWithStep
        (.argCons ".f0" (.proj (.var 2) ".f0")
          (.argCons ".f1" (.proj (.var 2) ".f1")
            (.argCons ".f2" (.lit (.long 0))
              (.argCons ".f3" (.var 1)
                (.argCons ".f4" (.proj (.var 2) ".f2")
                  (.argCons ".f5" (.lit (.long 0))
                    (.argCons ".f6" (.var 0)
                      (.argCons ".f7" (.anew (.app addLensFn
                          (.argCons ".f0" (.var 1) (.argCons ".f1" (.var 0) .recNil))))
                        (.argCons ".f8" (.lit (.long 0))
                          .recNil))))))))))))

@[unfolds] theorem mergeWithFn_subst (σ : Nat → Term) : mergeWithFn.subst σ = mergeWithFn := rfl

@[unfolds] theorem mergeWithFn_rename (ξ : Nat → Nat) : mergeWithFn.rename ξ = mergeWithFn := rfl


variable {R : Term → Prop} {r : Nat}

theorem int64_ofNat_add_sub (a b c : Nat) (hc : c ≤ b) :
    Int64.ofNat a + (Int64.ofNat b - Int64.ofNat c) = Int64.ofNat (a + (b - c)) := by
  rw [Int64.ofNat_add, Int64.ofNat_sub _ _ hc]

set_option maxHeartbeats 4000000 in
/--
`copyRange(ys, j, x, si, n)` for `x` an array of `n` cells: it writes the cells
of `ys` from `j`, one for each cell of `x` from `si`, and changes nothing else
that was in the store; or it stops with an error at the first write past the
end of `ys`; or it reads a cell of `x` that was not written.
-/
theorem copyRange_reaches {ys x : Nat} (hxy : x ≠ ys) :
    ∀ (k si j : Nat) (μ : Store) (a : Nat) (c cs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
        [some (.loc ys), some (.lit (.long (Int64.ofNat j))), some (.loc x),
          some (.lit (.long (Int64.ofNat si))), some (.lit (.long (Int64.ofNat c.length)))]) →
      nth? μ x = some (.array c) → nth? μ ys = some (.array cs) →
      si + k = c.length → j ≤ cs.length → FilledTo j cs →
      Reaches μ (.app copyRangeFn (.loc a)) (fun μ' e' =>
        (e' = .lit .unit ∧ j + k ≤ cs.length ∧
          (∃ cs', nth? μ' ys = some (.array cs') ∧ cs'.length = cs.length ∧
            FilledTo (j + k) cs') ∧
          Tr R ys μ μ' ∧ (∀ l o, l ≠ ys → nth? μ l = some o → nth? μ' l = some o)) ∨
        (∃ q, Fault q μ' e' ∧ q = .error) ∨ (Fault .unwritten μ' e' ∧ ¬ Written c))
  | 0, si, j, μ, a, c, cs, ha, hx, hys, hsk, hjk, hfill => by
    have hs : si = c.length := by omega
    subst hs
    have hge : Int64.ofNat c.length ≤ Int64.ofNat c.length := Int64.le_refl _
    apply Reaches.step copyRangeFn_call
    adv
    exact Reaches.done (.inl ⟨rfl, by omega, ⟨cs, hys, rfl, hfill⟩, Tr.refl _, fun l o _ h => h⟩)
  | k + 1, si, j, μ, a, c, cs, ha, hx, hys, hsk, hjk, hfill => by
    apply Reaches.typed; intro S0 hok0
    have hc63 := hok0.arr_lt hx
    have hlt := hok0.arr_lt hys
    have hyl : ys ≤ μ.length := Nat.le_of_lt (nth?_lt _ _ _ hys)
    have hs63 : si < 2 ^ 63 := by omega
    have hj63 : j < 2 ^ 63 := by omega
    obtain ⟨hs0, hsn⟩ := int64_ofNat_toInt hs63
    obtain ⟨hj0, hjn⟩ := int64_ofNat_toInt hj63
    have hle' : Int64.ofNat si ≤ Int64.ofNat c.length := by
      rw [Int64.le_iff_toInt_le, Int64.toInt_ofNat_of_lt hs63, Int64.toInt_ofNat_of_lt hc63]
      omega
    have hne : ¬ Int64.ofNat si = Int64.ofNat c.length := by
      intro h
      have := int64_ofNat_inj hs63 hc63 h
      omega
    obtain ⟨cell, hcell⟩ := nth?_of_lt c si (by omega)
    rw [← hsn] at hcell
    have hay : a ≠ ys := ne_of_obj ha hys (fun e => by cases e)
    apply Reaches.step copyRangeFn_call
    adv
    cases cell with
    | none =>
      refine Reaches.done (.inr (.inr ⟨by flt (Fault.readUnwritten (k := .checked) hx hs0 hcell),
        fun hW => ?_⟩))
      obtain ⟨v, hv⟩ := hW si (by omega)
      rw [hsn] at hcell
      rw [hcell] at hv
      cases hv
    | some v =>
      adv
      -- `ys[j] <- x[si]`
      apply Reaches.typed; intro S1 hok1
      obtain ⟨hv, A, hvA⟩ := hok1.arrCell (l := x) (cs := c) (by sto) hcell
      by_cases hjl : j < cs.length
      · have hblank : nth? cs j = some none := hfill.2 j (Nat.le_refl _) hjl
        rw [← hjn] at hblank
        obtain ⟨μ1, v', hcopy, hext⟩ := copy_blank hok1 hv hvA
        refine Reaches.step (.let_ (.write hv (cs := cs) ?_ hj0 hblank hcopy)) ?_
        · sto
        have hwr : Tr R ys μ (setCell μ1 ys (Int64.ofNat j).toInt.toNat (some v')) :=
          Tr.write hcopy hext hx hcell hyl
        adv
        refine Reaches.let_ (copyRange_reaches hxy k (si + 1) (j + 1) _ _ c
          (setNth cs (Int64.ofNat j).toInt.toNat (some v')) ?_ ?_ ?_ ?_ ?_ ?_) ?_
        · rw [int64_ofNat_succ', int64_ofNat_succ']; sto
        · sto
        · sto
        · omega
        · rw [length_setNth]; omega
        · rw [hjn]; exact hfill.set hjl _
        · intro μ' e' hq
          rcases hq with ⟨rfl, hle2, ⟨cs', hys', hlen', hfill'⟩, htr, hfr⟩ | ⟨q, hq, hqn⟩ |
            ⟨hq, hnw⟩
          · rw [length_setNth] at hle2
            adv
            refine Reaches.done (.inl ⟨rfl, by omega, ⟨cs', hys', ?_, ?_⟩,
              (by trs : Tr R ys μ _).trans htr, fun l o hl h => hfr l o hl (by sto)⟩)
            · rw [hlen', length_setNth]
            · have hjk' : j + 1 + k = j + (k + 1) := by omega
              rw [← hjk']; exact hfill'
          · exact Reaches.done (.inr (.inl ⟨q, .let_ hq, hqn⟩))
          · exact Reaches.done (.inr (.inr ⟨.let_ hq, hnw⟩))
      · refine Reaches.done (.inr (.inl ⟨_, .let_ (Fault.writeIndex (k := .checked) hv (cs := cs) ?_
          (.inr ?_)), rfl⟩))
        · sto
        · rw [hjn]; omega

/-- Where a run of the loop ends when it does not go round again. -/
def MwEnd (R : Term → Prop) (r : Nat) (scs ycs : Cells) (μ : Store) : Store → Term → Prop :=
  fun μ' e' =>
    (e' = .loc r ∧ (∃ dcs', nth? μ' r = some (.array dcs') ∧ Written dcs') ∧ Tr R r μ μ') ∨
    (∃ q, Fault q μ' e' ∧ q = .error) ∨
    (Fault .unwritten μ' e' ∧ (¬ Written scs ∨ ¬ Written ycs))

set_option maxHeartbeats 8000000 in
/--
The last turn, where one of the two arrays has been read to its end: what is
left of the other is copied, and the new array is made the cells that were
written.
-/
theorem mw_end {f : Term} {xs ys a xi yi ri : Nat} {μ : Store} {scs ycs dcs : Cells}
    (ha : nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5", ".f6", ".f7", ".f8"]
      [some f, some (.loc xs), some (.lit (.long (Int64.ofNat xi))), some (.lit (.long (Int64.ofNat scs.length))),
      some (.loc ys),
        some (.lit (.long (Int64.ofNat yi))), some (.lit (.long (Int64.ofNat ycs.length))),
      some (.loc r), some (.lit (.long (Int64.ofNat ri)))]))
    (hxs : nth? μ xs = some (.array scs)) (hys : nth? μ ys = some (.array ycs))
    (hr : nth? μ r = some (.array dcs)) (hxr : xs ≠ r) (hyr : ys ≠ r)
    (hxi : xi ≤ scs.length) (hyi : yi ≤ ycs.length) (hri : ri ≤ dcs.length)
    (hf : FilledTo ri dcs) (hend : xi = scs.length ∨ yi = ycs.length) :
    Reaches μ (.app mergeWithStep (.loc a)) (MwEnd R r scs ycs μ) := by
  apply Reaches.typed; intro S hok
  have hx63 := hok.arr_lt hxs
  have hy63 := hok.arr_lt hys
  have hd63 := hok.arr_lt hr
  have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
  have hrl : r ≤ μ.length := Nat.le_of_lt (nth?_lt _ _ _ hr)
  apply Reaches.step mergeWithStep_call
  by_cases hx : xi = scs.length
  · subst hx
    by_cases hy : yi = ycs.length
    · subst hy
      obtain ⟨hr0, hrn⟩ := int64_ofNat_toInt (by omega : ri < 2 ^ 63)
      have har' : nth? (setNth μ r (.array (dcs.take ri))) a =
          some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5", ".f6", ".f7", ".f8"]
          [some f, some (.loc xs), some (.lit (.long (Int64.ofNat scs.length))), some (.lit (.long (Int64.ofNat scs.length))),
      some (.loc ys),
            some (.lit (.long (Int64.ofNat ycs.length))), some (.lit (.long (Int64.ofNat ycs.length))),
      some (.loc r),
            some (.lit (.long (Int64.ofNat ri)))]) := by
        rw [nth?_setNth_ne μ r a _ har]; exact ha
      adv
      apply Reaches.step (.let_ (.cut hr hr0 (by rw [hrn]; exact hri)))
      rw [hrn]
      adv
      exact Reaches.done (.inl ⟨rfl, ⟨_, nth?_setNth_eq _ _ _ (nth?_lt _ _ _ hr), hf.take hri⟩,
        Tr.cut hr _⟩)
    · have hney : ¬ Int64.ofNat yi = Int64.ofNat ycs.length :=
        fun h => hy (int64_ofNat_inj (by omega) hy63 h)
      adv
      refine Reaches.let_ (copyRange_reaches (R := R) hyr (ycs.length - yi) yi ri _ _ ycs dcs
        ?_ ?_ ?_ ?_ hri hf) ?_
      · sto
      · sto
      · sto
      · omega
      · intro μ' e' hq
        rcases hq with ⟨rfl, hle, ⟨cs', hr', hlen', hfill'⟩, htr, hsame⟩ | ⟨q, hq, hqn⟩ |
          ⟨hq, hnw⟩
        · have ha1 := hsame a _ har (by sto : nth? _ a = _)
          have hN := int64_ofNat_add_sub ri ycs.length yi hyi
          obtain ⟨hn0, hnn⟩ := int64_ofNat_toInt (by omega : ri + (ycs.length - yi) < 2 ^ 63)
          have har' : nth? (setNth μ' r (.array (cs'.take (ri + (ycs.length - yi))))) a =
          some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5", ".f6", ".f7", ".f8"]
          [some f, some (.loc xs), some (.lit (.long (Int64.ofNat scs.length))), some (.lit (.long (Int64.ofNat scs.length))),
      some (.loc ys),
            some (.lit (.long (Int64.ofNat yi))), some (.lit (.long (Int64.ofNat ycs.length))),
      some (.loc r),
            some (.lit (.long (Int64.ofNat ri)))]) := by
            rw [nth?_setNth_ne μ' r a _ har]; exact ha1
          adv
          rw [hN]
          apply Reaches.step (.let_ (.cut hr' hn0 (by rw [hnn, hlen']; exact hle)))
          rw [hnn]
          adv
          exact Reaches.done (.inl ⟨rfl, ⟨_, nth?_setNth_eq _ _ _ (nth?_lt _ _ _ hr'),
            hfill'.take (by rw [hlen']; exact hle)⟩,
            ((by trs : Tr R r μ _).trans htr).trans (Tr.cut hr' _)⟩)
        · exact Reaches.done (.inr (.inl ⟨q, .let_ hq, hqn⟩))
        · exact Reaches.done (.inr (.inr ⟨.let_ hq, .inr hnw⟩))
  · have hnex : ¬ Int64.ofNat xi = Int64.ofNat scs.length :=
      fun h => hx (int64_ofNat_inj (by omega) hx63 h)
    have hy : yi = ycs.length := hend.resolve_left hx
    subst hy
    adv
    refine Reaches.let_ (copyRange_reaches (R := R) hxr (scs.length - xi) xi ri _ _ scs dcs
      ?_ ?_ ?_ ?_ hri hf) ?_
    · sto
    · sto
    · sto
    · omega
    · intro μ' e' hq
      rcases hq with ⟨rfl, hle, ⟨cs', hr', hlen', hfill'⟩, htr, hsame⟩ | ⟨q, hq, hqn⟩ |
        ⟨hq, hnw⟩
      · have ha1 := hsame a _ har (by sto : nth? _ a = _)
        have hN := int64_ofNat_add_sub ri scs.length xi hxi
        obtain ⟨hn0, hnn⟩ := int64_ofNat_toInt (by omega : ri + (scs.length - xi) < 2 ^ 63)
        have har' : nth? (setNth μ' r (.array (cs'.take (ri + (scs.length - xi))))) a =
          some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5", ".f6", ".f7", ".f8"]
          [some f, some (.loc xs), some (.lit (.long (Int64.ofNat xi))), some (.lit (.long (Int64.ofNat scs.length))),
      some (.loc ys),
            some (.lit (.long (Int64.ofNat ycs.length))), some (.lit (.long (Int64.ofNat ycs.length))),
      some (.loc r),
            some (.lit (.long (Int64.ofNat ri)))]) := by
          rw [nth?_setNth_ne μ' r a _ har]; exact ha1
        adv
        rw [hN]
        apply Reaches.step (.let_ (.cut hr' hn0 (by rw [hnn, hlen']; exact hle)))
        rw [hnn]
        adv
        exact Reaches.done (.inl ⟨rfl, ⟨_, nth?_setNth_eq _ _ _ (nth?_lt _ _ _ hr'),
          hfill'.take (by rw [hlen']; exact hle)⟩,
          ((by trs : Tr R r μ _).trans htr).trans (Tr.cut hr' _)⟩)
      · exact Reaches.done (.inr (.inl ⟨q, .let_ hq, hqn⟩))
      · exact Reaches.done (.inr (.inr ⟨.let_ hq, .inl hnw⟩))

/-- The record of the loop's arguments. -/
abbrev mwRec (f : Term) (xs xi xe ys yi ye r ri : Nat) : Obj :=
  .record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5", ".f6", ".f7", ".f8"]
    [some f, some (.loc xs), some (.lit (.long (Int64.ofNat xi))),
      some (.lit (.long (Int64.ofNat xe))), some (.loc ys), some (.lit (.long (Int64.ofNat yi))),
      some (.lit (.long (Int64.ofNat ye))), some (.loc r), some (.lit (.long (Int64.ofNat ri)))]

/-- An object added that is written wherever the store it is added to was. -/
theorem Tr.snoc' {μ μ' : Store} {o : Obj} (h : Tr R r μ μ') (ho : ∀ M, SoundM R M μ → o.ok R)
    (hc : StoreCutOk R μ → o.cutOk R = true) (hr : r ≤ μ.length) : Tr R r μ (μ' ++ [o]) :=
  ⟨fun M hM => (h.1 M hM).alloc (ho M hM), fun hC => (h.2.1 hC).alloc (hc hC),
    fun l hl => (nth?_append_lt μ' [o] (Nat.lt_of_lt_of_le hl (Nat.le_trans hr h.2.2.2))).trans
      (h.2.2.1 l hl), by
      rw [List.length_append]; exact Nat.le_trans h.2.2.2 (Nat.le_add_right _ _)⟩

/-- The record of one argument that is a cell of an array of the store. -/
theorem Tr.arg {μ : Store} {xs i : Nat} {scs : Cells} {x : Term}
    (hxs : nth? μ xs = some (.array scs)) (hc : nth? scs i = some (some x)) (hr : r ≤ μ.length) :
    Tr R r μ (μ ++ [.record [] []] ++ [.record [".f0"] [some x]]) := by
  refine Tr.snoc' (Tr.snoc' (Tr.refl μ) (fun _ _ => by okk) (fun _ => rfl) hr) (fun M h => ?_)
    (fun h => ?_) hr
  · have hx := h.cell_ok hxs hc
    okk
  · have hx := cellsCutOk_nth scs i x (h xs _ hxs) hc
    simp [Obj.cutOk, cellsCutOk, hx]

/-- What the function a loop was handed is, where the loop's arguments are in the store. -/
theorem mwRec_ok {μ : Store} {a : Nat} {f : Term} {xs xi xe ys yi ye ri : Nat}
    (ha : nth? μ a = some (mwRec f xs xi xe ys yi ye r ri)) :
    (∀ M, SoundM R M μ → f.Ok R) ∧ (StoreCutOk R μ → f.cutOk R = true) := by
  refine ⟨fun M h => ?_, fun h => ?_⟩
  · have := h.ok_rec ha (fun _ e => by cases e)
    exact this.1
  · have := h a _ ha
    simp [Obj.cutOk, cellsCutOk] at this
    exact this.1

/-- The store through the objects the loop adds to it. -/
syntax "trside " term : tactic
macro_rules | `(tactic| trside $h) => `(tactic| first
  | assumption
  | (intro M hM; have hfo := ($h).1 M hM; okk)
  | (intro hC; have hfc := ($h).2 hC; simp [Obj.cutOk, cellsCutOk, Term.cutOk, hfc]; done))

/-- Where a turn of the loop that goes round again has got to. -/
def MwNext (R : Term → Prop) (r : Nat) (f : Term) (xs xe ys ye xi yi ri : Nat) (dcs : Cells)
    (μ2 : Store) : Store → Term → Prop := fun μ' e' =>
  (∃ a' xi' yi' μw v', e' = .app mergeWithStep (.loc a') ∧
    nth? μ' a' = some (mwRec f xs xi' xe ys yi' ye r (ri + 1)) ∧
    nth? μ' r = some (.array (setNth dcs ri (some v'))) ∧ Tr R r μ2 μ' ∧
    (∀ l o, l ≠ r → nth? μ2 l = some o → nth? μ' l = some o) ∧ μ2.length ≤ a' ∧
    a' < μ'.length ∧ Ext μ2 μw ∧ Ext (setCell μw r ri (some v')) μ' ∧
    ((xi' = xi + 1 ∧ yi' = yi) ∨ (xi' = xi ∧ yi' = yi + 1) ∨ (xi' = xi + 1 ∧ yi' = yi + 1)) ∧
    ri < dcs.length) ∨
  (∃ q, Fault q μ' e' ∧ q = .error)

set_option maxHeartbeats 16000000 in
/--
A turn of the loop where neither array has been read to its end, in three
parts: up to the call of the function with a cell of the first array; from
what that call came back with, in whatever store it left, up to the call with
a cell of the second; and from what that came back with to the next turn,
with one more cell of the new array written. What is asked of the stores the
calls leave is that the loop's arguments, the cells and the new array are
still there.
-/
theorem mw_turn {f : Term} (hfv : Value f) {xs ys a xi yi ri : Nat} {μ : Store}
    {scs ycs : Cells} {S : Ctx} (hok : StoreOk S μ)
    (ha : nth? μ a = some (mwRec f xs xi scs.length ys yi ycs.length r ri))
    (hxs : nth? μ xs = some (.array scs)) (hys : nth? μ ys = some (.array ycs))
    (hx : xi < scs.length) (hy : yi < ycs.length) (hd : ri < 2 ^ 63) {x : Term}
    (hcx : nth? scs xi = some (some x)) :
    ∃ rest1, Steps μ (.app mergeWithStep (.loc a))
        (μ ++ [.record [] []] ++ [.record [".f0"] [some x]])
        (.let_ (.app f (.loc (μ ++ [Obj.record [] []]).length)) rest1) ∧
      (∀ S A w, HasType S [] (.let_ w rest1) A → Value w → ∃ n, w = .lit (.long n)) ∧
      (∀ (μ1 : Store) (n1 : Int64) (ycs1 : Cells),
        nth? μ1 a = some (mwRec f xs xi scs.length ys yi ycs.length r ri) → nth? μ1 ys = some (.array ycs1) →
        nth? ycs1 yi = some none →
        ∃ e', Steps μ1 (.let_ (.lit (.long n1)) rest1) μ1 e' ∧ Fault .unwritten μ1 e') ∧
      ∀ (μ1 : Store) (n1 : Int64) (ycs1 : Cells) (y : Term),
        nth? μ1 a = some (mwRec f xs xi scs.length ys yi ycs.length r ri) → nth? μ1 ys = some (.array ycs1) →
        nth? ycs1 yi = some (some y) → Value y →
        ∃ rest2, Steps μ1 (.let_ (.lit (.long n1)) rest1)
            (μ1 ++ [.record [] []] ++ [.record [".f0"] [some y]])
            (.let_ (.app f (.loc (μ1 ++ [Obj.record [] []]).length)) rest2) ∧
          (∀ S A w, HasType S [] (.let_ w rest2) A → Value w → ∃ n, w = .lit (.long n)) ∧
          ∀ (μ2 : Store) (n2 : Int64) (scs2 ycs2 dcs : Cells) (x2 y2 : Term),
            nth? μ2 a = some (mwRec f xs xi scs.length ys yi ycs.length r ri) →
            nth? μ2 xs = some (.array scs2) → nth? scs2 xi = some (some x2) →
            nth? μ2 ys = some (.array ycs2) → nth? ycs2 yi = some (some y2) →
            nth? μ2 r = some (.array dcs) → FilledTo ri dcs →
            Reaches μ2 (.let_ (.lit (.long n2)) rest2) (MwNext R r f xs scs.length ys ycs.length xi yi ri dcs μ2) := by
  have hx63 := hok.arr_lt hxs
  have hy63 := hok.arr_lt hys
  obtain ⟨hx0, hxn⟩ := int64_ofNat_toInt (by omega : xi < 2 ^ 63)
  obtain ⟨hy0, hyn⟩ := int64_ofNat_toInt (by omega : yi < 2 ^ 63)
  obtain ⟨hr0, hrn⟩ := int64_ofNat_toInt hd
  have hnex : ¬ Int64.ofNat xi = Int64.ofNat scs.length :=
    fun h => by have := int64_ofNat_inj (by omega) hx63 h; omega
  have hney : ¬ Int64.ofNat yi = Int64.ofNat ycs.length :=
    fun h => by have := int64_ofNat_inj (by omega) hy63 h; omega
  obtain ⟨hxv, _, _⟩ := hok.arrCell hxs hcx
  rw [← hxn] at hcx
  refine ⟨?rest1, ?run1, ?long1, ?blank2, ?next⟩
  case run1 =>
    apply Steps.step mergeWithStep_call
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
      rw [← hxn] at hcx2
      rw [← hyn] at hcy2
      have har : a ≠ r := ne_of_obj ha2 hr2 (fun e => by cases e)
      have hrl2 : r ≤ μ2.length := Nat.le_of_lt (nth?_lt _ _ _ hr2)
      have hfok := mwRec_ok (R := R) ha2
      by_cases hlt1 : n1 < n2
      · -- the cell of the first array is the lesser
        adv
        apply Reaches.typed; intro S2 hok2
        obtain ⟨hsv, A2, hsA⟩ := hok2.arrCell hxs2 hcx2
        by_cases hrlt : ri < dcs.length
        · have hblank : nth? dcs (Int64.ofNat ri).toInt.toNat = some none := by
            rw [hrn]; exact hf.2 ri (Nat.le_refl _) hrlt
          obtain ⟨μw, v', hcopy, hext⟩ := copy_blank hok2 hsv hsA
          apply Reaches.step (.let_ (.write hsv hr2 hr0 hblank hcopy))
          have hwr : Tr R r μ2 (setCell μw r (Int64.ofNat ri).toInt.toNat (some v')) :=
            Tr.write hcopy hext hxs2 hcx2 hrl2
          rw [hrn] at hwr ⊢
          adv
          refine Reaches.done (.inl ⟨_, xi + 1, yi, μw, v', rfl, ?ha', ?hr', ?tr, ?same, ?lo, ?hi, hext,
            ?ext2, .inl ⟨rfl, rfl⟩, hrlt⟩)
          case ha' =>
            simp only [mwRec]
            rw [int64_ofNat_succ', int64_ofNat_succ']
            sto
          case hr' => sto
          case tr =>
            refine (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' hwr
              ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_)
              <;> trside hfok
          case same => exact fun l o hl h => by sto
          case lo =>
            have := hext.length_le
            simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
            omega
          case hi =>
            simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
            omega
          case ext2 => grows
        · refine Reaches.done (.inr ⟨_, by flt (Fault.writeIndex (k := .checked) hsv hr2
            (.inr (by rw [hrn]; omega))), rfl⟩)
      · by_cases hlt2 : n2 < n1
        · -- the cell of the second array is the lesser
          adv
          apply Reaches.typed; intro S2 hok2
          obtain ⟨hsv, A2, hsA⟩ := hok2.arrCell hys2 hcy2
          by_cases hrlt : ri < dcs.length
          · have hblank : nth? dcs (Int64.ofNat ri).toInt.toNat = some none := by
              rw [hrn]; exact hf.2 ri (Nat.le_refl _) hrlt
            obtain ⟨μw, v', hcopy, hext⟩ := copy_blank hok2 hsv hsA
            apply Reaches.step (.let_ (.write hsv hr2 hr0 hblank hcopy))
            have hwr : Tr R r μ2 (setCell μw r (Int64.ofNat ri).toInt.toNat (some v')) :=
              Tr.write hcopy hext hys2 hcy2 hrl2
            rw [hrn] at hwr ⊢
            adv
            refine Reaches.done (.inl ⟨_, xi, yi + 1, μw, v', rfl, ?ha', ?hr', ?tr, ?same, ?lo, ?hi, hext,
              ?ext2, .inr (.inl ⟨rfl, rfl⟩), hrlt⟩)
            case ha' =>
              simp only [mwRec]
              rw [int64_ofNat_succ', int64_ofNat_succ']
              sto
            case hr' => sto
            case tr =>
              refine (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' hwr
                ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_)
                <;> trside hfok
            case same => exact fun l o hl h => by sto
            case lo =>
              have := hext.length_le
              simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
              omega
            case hi =>
              simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
              omega
            case ext2 => grows
          · refine Reaches.done (.inr ⟨_, by flt (Fault.writeIndex (k := .checked) hsv hr2
              (.inr (by rw [hrn]; omega))), rfl⟩)
        · -- neither is: the cell of the second array is the one kept
          adv
          apply Reaches.typed; intro S2 hok2
          obtain ⟨hsv, A2, hsA⟩ := hok2.arrCell hys2 hcy2
          by_cases hrlt : ri < dcs.length
          · have hblank : nth? dcs (Int64.ofNat ri).toInt.toNat = some none := by
              rw [hrn]; exact hf.2 ri (Nat.le_refl _) hrlt
            obtain ⟨μw, v', hcopy, hext⟩ := copy_blank hok2 hsv hsA
            apply Reaches.step (.let_ (.write hsv hr2 hr0 hblank hcopy))
            have hwr : Tr R r μ2 (setCell μw r (Int64.ofNat ri).toInt.toNat (some v')) :=
              Tr.write hcopy hext hys2 hcy2 hrl2
            rw [hrn] at hwr ⊢
            adv
            refine Reaches.done (.inl ⟨_, xi + 1, yi + 1, μw, v', rfl, ?ha', ?hr', ?tr, ?same, ?lo, ?hi, hext,
              ?ext2, .inr (.inr ⟨rfl, rfl⟩), hrlt⟩)
            case ha' =>
              simp only [mwRec]
              rw [int64_ofNat_succ', int64_ofNat_succ', int64_ofNat_succ']
              sto
            case hr' => sto
            case tr =>
              refine (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' hwr
                ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_) ?_ ?_ ?_)
                <;> trside hfok
            case same => exact fun l o hl h => by sto
            case lo =>
              have := hext.length_le
              simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
              omega
            case hi =>
              simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
              omega
            case ext2 => grows
          · refine Reaches.done (.inr ⟨_, by flt (Fault.writeIndex (k := .checked) hsv hr2
              (.inr (by rw [hrn]; omega))), rfl⟩)

/-- A turn that comes to a cell of the first array that was not written. -/
theorem mw_blank {f : Term} (hfv : Value f) {xs ys a xi yi ri : Nat} {μ : Store} {scs ycs : Cells} {S : Ctx}
    (hok : StoreOk S μ) (ha : nth? μ a = some (mwRec f xs xi scs.length ys yi ycs.length r ri))
    (hxs : nth? μ xs = some (.array scs)) (hys : nth? μ ys = some (.array ycs))
    (hx : xi < scs.length) (hy : yi < ycs.length) (hcx : nth? scs xi = some none) :
    ∃ e', Steps μ (.app mergeWithStep (.loc a)) μ e' ∧ Fault .unwritten μ e' := by
  have hx63 := hok.arr_lt hxs
  have hy63 := hok.arr_lt hys
  obtain ⟨hx0, hxn⟩ := int64_ofNat_toInt (by omega : xi < 2 ^ 63)
  have hnex : ¬ Int64.ofNat xi = Int64.ofNat scs.length :=
    fun h => by have := int64_ofNat_inj (by omega) hx63 h; omega
  have hney : ¬ Int64.ofNat yi = Int64.ofNat ycs.length :=
    fun h => by have := int64_ofNat_inj (by omega) hy63 h; omega
  rw [← hxn] at hcx
  refine ⟨?efault, ?runfault, ?isfault⟩
  case runfault =>
    apply Steps.step mergeWithStep_call
    stps
    exact .refl
  case isfault => flt (Fault.readUnwritten (k := .checked) hxs hx0 hcx)

end HobbesCore
