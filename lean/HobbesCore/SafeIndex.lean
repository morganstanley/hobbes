/-
The array index of `option Safe`.

Under the option the compiler does not compile `xs[i]` as the checked read
the model has for it (`aidx .checked`, which stops the program at a place the
array does not have). It rewrites the index to `elementM(xs, i)`, the member
of the class `Array` that answers an optional value (`makeSafe` in
`lib/hobbes/eval/cmodule.C`), and at `[a]` that member is

  elementM x i = getElementByIndex(x, \x i.x[i], i, size(x))
  getElementByIndex xs fun i len = if (i >= 0 and i < len) then |1=fun(xs, i)| else |0=()|

(`lib/hobbes/boot/amapping.hob`). Both are code of the boot scripts made of
terms the model already has, so nothing is added to the calculus for them:
`elementMFn` below is the term the exporter writes for the member, and
`lake exe difftest ... --safe-subset --safe-accepted` checks that the
expressions the option translates still index through that term, and runs
each against the compiled code.

What is proved of it: it has the type `([a], long) -> (() + a)` at every `a`
(`elementMFn_typed`); it is in the safe subset (`elementMFn_safe`); and a
call of it never stops a program (`elementM_reaches`), where a checked read
alone does at a place outside the array. The read inside it is still a
checked one, and its check never fails, because the comparison comes first.
-/
import HobbesCore.FillWhere

namespace HobbesCore

/-- `getElementByIndex(xs, fun, i, len)` (`amapping.hob`), as the exporter writes it. -/
def getElementByIndexFn : Term :=
  .fixfn (.ite (.ite (.op2 (.cmp .gte .long) (.proj (.var 0) ".f2") (.lit (.long 0)))
      (.op2 (.cmp .lt .long) (.proj (.var 0) ".f2") (.proj (.var 0) ".f3")) (.lit (.bool false)))
    (.inj ".f1" (.app (.proj (.var 0) ".f1") (.argCons ".f0" (.proj (.var 0) ".f0")
      (.argCons ".f1" (.proj (.var 0) ".f2") .recNil))))
    (.inj ".f0" (.lit .unit)))

@[unfolds] theorem getElementByIndexFn_subst (σ : Nat → Term) :
    getElementByIndexFn.subst σ = getElementByIndexFn := rfl

@[unfolds] theorem getElementByIndexFn_rename (ξ : Nat → Nat) :
    getElementByIndexFn.rename ξ = getElementByIndexFn := rfl

/-- The function `elementM` hands `getElementByIndex` at `[a]`: `\x i.x[i]`. -/
def indexFn : Term :=
  .lam (.let_ (.proj (.var 0) ".f0") (.let_ (.proj (.var 1) ".f1")
    (.aidx .checked (.var 1) (.var 0))))

@[unfolds] theorem indexFn_subst (σ : Nat → Term) : indexFn.subst σ = indexFn := rfl

@[unfolds] theorem indexFn_rename (ξ : Nat → Nat) : indexFn.rename ξ = indexFn := rfl

/-- `elementM` of the instance `Array [a] a` (`amapping.hob`), as the exporter writes it. -/
def elementMFn : Term :=
  .fixfn (.app getElementByIndexFn (.argCons ".f0" (.proj (.var 0) ".f0")
    (.argCons ".f1" indexFn (.argCons ".f2" (.proj (.var 0) ".f1")
      (.argCons ".f3" (.alen (.proj (.var 0) ".f0")) .recNil)))))

@[unfolds] theorem elementMFn_subst (σ : Nat → Term) : elementMFn.subst σ = elementMFn := rfl

@[unfolds] theorem elementMFn_rename (ξ : Nat → Nat) : elementMFn.rename ξ = elementMFn := rfl

/-! ## The two comparisons, on `long`s -/

theorem gte_zero_true {i : Int64} (h : 0 ≤ i.toInt) :
    (decide ((0 : Int64) < i) || i == 0) = true := by
  by_cases h0 : i = 0
  · simp [h0]
  · have : (0 : Int64) < i := by
      rw [Int64.lt_iff_toInt_lt]
      have h1 : i.toInt ≠ (0 : Int64).toInt := fun h' => h0 (Int64.toInt_inj.mp h')
      have h2 : (0 : Int64).toInt = 0 := rfl
      omega
    simp [this]

theorem gte_zero_false {i : Int64} (h : i.toInt < 0) :
    (decide ((0 : Int64) < i) || i == 0) = false := by
  have h2 : (0 : Int64).toInt = 0 := rfl
  have h1 : ¬ (0 : Int64) < i := by
    rw [Int64.lt_iff_toInt_lt]
    omega
  have h0 : i ≠ 0 := fun h' => by rw [h'] at h; omega
  simp [h1, h0]

/-- A length is a `long` that compares as the number it is. -/
theorem lt_length {i : Int64} {n : Nat} (hn : n < 2 ^ 63) :
    decide (i < Int64.ofNat n) = decide (i.toInt < (n : Int)) := by
  have h : (Int64.ofNat n).toInt = n := Int64.toInt_ofNat_of_lt (by omega)
  simp [Int64.lt_iff_toInt_lt, h]

/-- A place the array does not have: the variant with nothing in it. -/
theorem elementM_none {μ : Store} {a xs : Nat} {i : Int64} {cs : Cells}
    (ha : nth? μ a = some (.record [".f0", ".f1"] [some (.loc xs), some (.lit (.long i))]))
    (hxs : nth? μ xs = some (.array cs)) (hlen : cs.length < 2 ^ 63)
    (hout : i.toInt < 0 ∨ (cs.length : Int) ≤ i.toInt) :
    ∃ μ' p, Steps μ (.app elementMFn (.loc a)) μ' (.loc p) ∧
      nth? μ' p = some (.variant ".f0" (.lit .unit)) ∧ Ext μ μ' := by
  refine ⟨?_, ?_, ?_, ?_, ?_⟩
  rotate_left 2
  · call
    stps
    call
    by_cases h0 : 0 ≤ i.toInt
    · have h1 := gte_zero_true h0
      have h2 : decide (i < Int64.ofNat cs.length) = false := by
        rw [lt_length hlen]
        simp
        omega
      stps
      exact .refl
    · have h1 := gte_zero_false (Int.not_le.mp h0)
      stps
      exact .refl
  · sto
  · grows

/-- A place the array has: the run comes to the read of that cell, inside the variant. -/
theorem elementM_to_read {μ : Store} {a xs : Nat} {i : Int64} {cs : Cells}
    (ha : nth? μ a = some (.record [".f0", ".f1"] [some (.loc xs), some (.lit (.long i))]))
    (hxs : nth? μ xs = some (.array cs)) (hlen : cs.length < 2 ^ 63)
    (h0 : 0 ≤ i.toInt) (hin : i.toInt < (cs.length : Int)) :
    ∃ μ', Steps μ (.app elementMFn (.loc a)) μ'
      (.inj ".f1" (.aidx .checked (.loc xs) (.lit (.long i)))) ∧ Ext μ μ' := by
  refine ⟨?_, ?_, ?_⟩
  rotate_left 1
  · call
    stps
    call
    have h1 := gte_zero_true h0
    have h2 : decide (i < Int64.ofNat cs.length) = true := by
      rw [lt_length hlen]
      simp
      omega
    stps
    exact .refl
  · grows

/-- The type of the optional element: `() + A`. -/
def optionTy (A : Ty) : Ty :=
  .variant (.rowCons ".f0" (.prim .unit) (.rowCons ".f1" A .rowNil))

/-- `elementM :: ([a], long) -> (() + a)`, at every `a`. -/
theorem elementMFn_typed (S Γ : Ctx) (A : Ty) :
    HasType S Γ elementMFn
      (.fn (.record (.rowCons ".f0" (.arr A) (.rowCons ".f1" (.prim .long) .rowNil)))
        (optionTy A)) := by
  refine .fixfn (.app (A := .record (.rowCons ".f0" (.arr A) (.rowCons ".f1"
    (.fn (.record (.rowCons ".f0" (.arr A) (.rowCons ".f1" (.prim .long) .rowNil))) A)
    (.rowCons ".f2" (.prim .long) (.rowCons ".f3" (.prim .long) .rowNil))))) ?_ ?_)
  · refine .fixfn (.ite (.ite (.op2 (p := .long) rfl (.proj (.var rfl) rfl) .lit)
      (.op2 (p := .long) rfl (.proj (.var rfl) rfl) (.proj (.var rfl) rfl)) .lit)
      (.inj (.app (.proj (.var rfl) rfl) (.argCons (.proj (.var rfl) rfl)
        (.argCons (.proj (.var rfl) rfl) .recNil))) rfl)
      (.inj .lit rfl))
  · exact .argCons (.proj (.var rfl) rfl) (.argCons
      (.lam (.let_ (.proj (.var rfl) rfl) (.let_ (.proj (.var rfl) rfl)
        (.aidx (.var rfl) (.var rfl)))))
      (.argCons (.proj (.var rfl) rfl) (.argCons (.alen (.proj (.var rfl) rfl)) .recNil)))

/-- Every index in it is a checked one, and it allocates no array. -/
theorem elementMFn_safe (R : Term → Prop) : elementMFn.idxOk = true ∧ elementMFn.Ok R := by
  refine ⟨rfl, ?_⟩
  simp [elementMFn, getElementByIndexFn, indexFn, Term.Ok]

/--
**The index of option Safe never stops a program.** A call of `elementM` on
an array and a place, in a store that is what a typing says, runs to a
variant: the one with nothing in it where the place is not one the array
has, and otherwise the one with a copy of the element. The only other end is
a read of a cell that nothing was written to, and that only where the cell at
that place is such a cell. There is no end at an error and none at a read
outside the array: the comparison with the length is made before the read,
so the read's own check never fails.
-/
theorem elementM_reaches {μ : Store} {a xs : Nat} {i : Int64} {cs : Cells}
    (ha : nth? μ a = some (.record [".f0", ".f1"] [some (.loc xs), some (.lit (.long i))]))
    (hxs : nth? μ xs = some (.array cs)) (hlen : cs.length < 2 ^ 63) :
    Reaches μ (.app elementMFn (.loc a)) (fun μ' e' =>
      (∃ p, e' = .loc p ∧ Ext μ μ' ∧
        ((nth? μ' p = some (.variant ".f0" (.lit .unit)) ∧
            (i.toInt < 0 ∨ (cs.length : Int) ≤ i.toInt)) ∨
          (∃ x x' μ1, nth? μ' p = some (.variant ".f1" x') ∧ 0 ≤ i.toInt ∧
            nth? cs i.toInt.toNat = some (some x) ∧ Ext μ μ1 ∧
            CopyAll μ1 [none] [some x] (μ'.take p) [some x']))) ∨
      (Fault .unwritten μ' e' ∧ 0 ≤ i.toInt ∧ nth? cs i.toInt.toNat = some none)) := by
  by_cases hin : 0 ≤ i.toInt ∧ i.toInt < (cs.length : Int)
  · obtain ⟨h0, h1⟩ := hin
    obtain ⟨μ1, hs, hext⟩ := elementM_to_read ha hxs hlen h0 h1
    have hxs1 : nth? μ1 xs = some (.array cs) := hext.nth hxs
    obtain ⟨c, hc⟩ : ∃ c, nth? cs i.toInt.toNat = some c := nth?_of_lt cs _ (by omega)
    refine Reaches.steps hs ?_
    cases c with
    | none => exact Reaches.done (.inr ⟨.inj (.readUnwritten hxs1 h0 hc), h0, hc⟩)
    | some x =>
      refine Reaches.step (.inj (.read hxs1 h0 hc)) ?_
      intro S T hok ht
      obtain ⟨hv, B, hB⟩ := hok.arrCell hxs1 hc
      obtain ⟨μ2, x', hcp, hext2⟩ := copy_blank hok hv hB
      refine ⟨μ2 ++ [.variant ".f1" x'], .loc μ2.length, .step (.mkInj hv hcp) .refl,
        .inl ⟨_, rfl, (hext.trans hext2).append _, .inr ⟨x, x', μ1, ?_, h0, hc, hext, ?_⟩⟩⟩
      · exact nth?_append_length _ _
      · simpa using hcp
  · have hout : i.toInt < 0 ∨ (cs.length : Int) ≤ i.toInt := by omega
    obtain ⟨μ', p, hs, hp, hext⟩ := elementM_none ha hxs hlen hout
    exact Reaches.steps hs (.done (.inl ⟨p, rfl, hext, .inl ⟨hp, hout⟩⟩))

end HobbesCore
