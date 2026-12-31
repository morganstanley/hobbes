/-
# Programs of the safe subset with the registry

`filling_safe_type_safety` is of a closed, well-typed program whose indexes
are all checked and whose only `newArray`, `newPrim` and `unsafeSetLength` are
inside the functions of `Filling`. These are three such programs, one
that allocates a zeroed array in its own code, and one as `option Safe`
translates it, so that the
theorem is not about nothing: each is a test expression as the compiler
compiles it (`DiffTest.lean` holds the exported term to the one here), given
its type by the model's checker, and shown to be in the subset.
-/
import HobbesCore.Filling
import HobbesCore.Check
import HobbesCore.Eval
import HobbesCore.Safe
import HobbesCore.SafeIndex

namespace HobbesCore

/-- `size(repeat(7L, 5L))`, as the compiler compiles it, with its types. -/
def repeatExA : ATerm :=
  (.alen (.app (.fixfn (.record (.rowCons ".f0" (.prim .long) (.rowCons ".f1" (.prim .long)
    .rowNil))) (.arr (.prim .long)) (.app (.fixfn (.record (.rowCons ".f0" (.prim .long)
    (.rowCons ".f1" (.prim .long) (.rowCons ".f2" (.arr (.prim .long)) .rowNil)))) (.arr (.prim
    .long)) (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f1") (.alen (.proj (.var 0) ".f2")))
    (.proj (.var 0) ".f2") (.let_ (.aset .checked (.proj (.var 0) ".f2") (.proj (.var 0) ".f1")
    (.proj (.var 0) ".f0")) (.app (.var 2) (.argCons ".f0" (.proj (.var 1) ".f0") (.argCons ".f1"
    (.op2 (.arith .add .long) (.proj (.var 1) ".f1") (.lit (.long 1))) (.argCons ".f2" (.proj
    (.var 1) ".f2") .recNil))))))) (.argCons ".f0" (.proj (.var 0) ".f0") (.argCons ".f1" (.lit
    (.long 0)) (.argCons ".f2" (.anew (.prim .long) (.proj (.var 0) ".f1")) .recNil)))))
    (.argCons ".f0" (.lit (.long 7)) (.argCons ".f1" (.lit (.long 5)) .recNil))))

/-- The same without its types: a call of `repeat`, which has no `unsafeSetLength`. -/
def repeatEx : Term :=
  .alen (.app repeatFn
    (.argCons ".f0" (.lit (.long 7)) (.argCons ".f1" (.lit (.long 5)) .recNil)))

theorem repeatEx_erase : repeatExA.erase = repeatEx := rfl

theorem repeatEx_typed : HasType [] [] repeatEx (.prim .long) :=
  repeatEx_erase ▸ infer_sound repeatExA [] _ (by decide)

theorem repeatEx_safe : repeatEx.SafeWith Filling :=
  ⟨by decide, .inl ⟨.inl (show Filling repeatFn by simp [Filling, Filling0]), by simp [Term.Ok]⟩⟩

/-- So wherever it has run to, it is a value, steps, or has stopped with an error. -/
theorem repeatEx_runs {μ' : Store} {e' : Term} (hs : Steps [] repeatEx μ' e') :
    (Value e' ∨ (∃ μ'' e'', Step μ' e' μ'' e'') ∨ Fault .error μ' e') ∧
      ¬ Fault .outOfBounds μ' e' ∧ ¬ Fault .unwritten μ' e' :=
  filling_safe_type_safety hs repeatEx_typed repeatEx_safe

/-- `size(selectKeys([(1L, 10L), (3L, 30L), (5L, 50L)], [3L, 4L, 5L]))`, as the compiler compiles it, with its types. -/
def selectKeysExA : ATerm :=
  (.alen (.app (.fixfn (.record (.rowCons ".f0" (.arr (.record (.rowCons ".f0" (.prim .long)
    (.rowCons ".f1" (.prim .long) .rowNil)))) (.rowCons ".f1" (.arr (.prim .long)) .rowNil)))
    (.arr (.record (.rowCons ".f0" (.prim .long) (.rowCons ".f1" (.prim .long) .rowNil)))) (.let_
    (.anew (.record (.rowCons ".f0" (.prim .long) (.rowCons ".f1" (.prim .long) .rowNil))) (.alen
    (.proj (.var 0) ".f1"))) (.let_ (.app (.fixfn (.record (.rowCons ".f0" (.arr (.record
    (.rowCons ".f0" (.prim .long) (.rowCons ".f1" (.prim .long) .rowNil)))) (.rowCons ".f1"
    (.prim .long) (.rowCons ".f2" (.arr (.prim .long)) (.rowCons ".f3" (.prim .long) (.rowCons
    ".f4" (.arr (.record (.rowCons ".f0" (.prim .long) (.rowCons ".f1" (.prim .long) .rowNil))))
    (.rowCons ".f5" (.prim .long) .rowNil))))))) (.prim .long) (.ite (.ite (.op2 (.cmp .gte
    .long) (.proj (.var 0) ".f1") (.alen (.proj (.var 0) ".f0"))) (.lit (.bool true)) (.op2 (.cmp
    .gte .long) (.proj (.var 0) ".f3") (.alen (.proj (.var 0) ".f4")))) (.let_ (.acut (.proj
    (.var 0) ".f4") (.proj (.var 0) ".f5")) (.proj (.var 1) ".f3")) (.ite (.op2 (.cmp .lt .long)
    (.proj (.aidx .checked (.proj (.var 0) ".f0") (.proj (.var 0) ".f1")) ".f0") (.aidx .checked
    (.proj (.var 0) ".f2") (.proj (.var 0) ".f3"))) (.app (.var 1) (.argCons ".f0" (.proj (.var
    0) ".f0") (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.var 0) ".f1") (.lit (.long 1)))
    (.argCons ".f2" (.proj (.var 0) ".f2") (.argCons ".f3" (.proj (.var 0) ".f3") (.argCons ".f4"
    (.proj (.var 0) ".f4") (.argCons ".f5" (.proj (.var 0) ".f5") .recNil))))))) (.ite (.op2
    (.cmp .lt .long) (.aidx .checked (.proj (.var 0) ".f2") (.proj (.var 0) ".f3")) (.proj (.aidx
    .checked (.proj (.var 0) ".f0") (.proj (.var 0) ".f1")) ".f0")) (.app (.var 1) (.argCons
    ".f0" (.proj (.var 0) ".f0") (.argCons ".f1" (.proj (.var 0) ".f1") (.argCons ".f2" (.proj
    (.var 0) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.var 0) ".f3") (.lit (.long
    1))) (.argCons ".f4" (.proj (.var 0) ".f4") (.argCons ".f5" (.proj (.var 0) ".f5")
    .recNil))))))) (.let_ (.aset .checked (.proj (.var 0) ".f4") (.proj (.var 0) ".f5") (.aidx
    .checked (.proj (.var 0) ".f0") (.proj (.var 0) ".f1"))) (.app (.var 2) (.argCons ".f0"
    (.proj (.var 1) ".f0") (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.var 1) ".f1") (.lit
    (.long 1))) (.argCons ".f2" (.proj (.var 1) ".f2") (.argCons ".f3" (.op2 (.arith .add .long)
    (.proj (.var 1) ".f3") (.lit (.long 1))) (.argCons ".f4" (.proj (.var 1) ".f4") (.argCons
    ".f5" (.op2 (.arith .add .long) (.proj (.var 1) ".f5") (.lit (.long 1))) .recNil))))))))))))
    (.argCons ".f0" (.proj (.var 1) ".f0") (.argCons ".f1" (.lit (.long 0)) (.argCons ".f2"
    (.proj (.var 1) ".f1") (.argCons ".f3" (.lit (.long 0)) (.argCons ".f4" (.var 0) (.argCons
    ".f5" (.lit (.long 0)) .recNil))))))) (.var 1)))) (.argCons ".f0" (.arrCons (.recCons ".f0"
    (.lit (.long 1)) (.recCons ".f1" (.lit (.long 10)) .recNil)) (.arrCons (.recCons ".f0" (.lit
    (.long 3)) (.recCons ".f1" (.lit (.long 30)) .recNil)) (.arrCons (.recCons ".f0" (.lit (.long
    5)) (.recCons ".f1" (.lit (.long 50)) .recNil)) (.arrNil (.record (.rowCons ".f0" (.prim
    .long) (.rowCons ".f1" (.prim .long) .rowNil))))))) (.argCons ".f1" (.arrCons (.lit (.long
    3)) (.arrCons (.lit (.long 4)) (.arrCons (.lit (.long 5)) (.arrNil (.prim .long)))))
    .recNil))))

/-- The same without its types: a call of `selectKeys`, which cuts its array to the keys it found. -/
def selectKeysEx : Term :=
  .alen (.app selectKeysFn
    (.argCons ".f0" (.arrCons (.recCons ".f0" (.lit (.long 1)) (.recCons ".f1" (.lit (.long 10))
      .recNil)) (.arrCons (.recCons ".f0" (.lit (.long 3)) (.recCons ".f1" (.lit (.long 30))
      .recNil)) (.arrCons (.recCons ".f0" (.lit (.long 5)) (.recCons ".f1" (.lit (.long 50))
      .recNil)) .arrNil))) (.argCons ".f1" (.arrCons (.lit (.long 3)) (.arrCons (.lit (.long 4))
      (.arrCons (.lit (.long 5)) .arrNil))) .recNil)))

theorem selectKeysEx_erase : selectKeysExA.erase = selectKeysEx := rfl

theorem selectKeysEx_typed : HasType [] [] selectKeysEx (.prim .long) :=
  selectKeysEx_erase ▸ infer_sound selectKeysExA [] _ (by decide)

theorem selectKeysEx_safe : selectKeysEx.SafeWith Filling :=
  ⟨by decide, .inl ⟨.inl (show Filling selectKeysFn by simp [Filling, Filling0]), by simp [Term.Ok]⟩⟩

/-- So wherever it has run to, it is a value, steps, or has stopped with an error. -/
theorem selectKeysEx_runs {μ' : Store} {e' : Term} (hs : Steps [] selectKeysEx μ' e') :
    (Value e' ∨ (∃ μ'' e'', Step μ' e' μ'' e'') ∨ Fault .error μ' e') ∧
      ¬ Fault .outOfBounds μ' e' ∧ ¬ Fault .unwritten μ' e' :=
  filling_safe_type_safety hs selectKeysEx_typed selectKeysEx_safe

/-- `size(mergeWith(\(.arg0).(let .t.rv0 = .arg0 in +(.t.rv0, 1L)), [1L, 3L, 5L], [2L, 3L, 6L, 7L]))`, as the compiler compiles it, with its types. -/
def mergeWithExA : ATerm :=
  (.alen (.app (.fixfn (.record (.rowCons ".f0" (.fn (.record (.rowCons ".f0" (.prim .long)
    .rowNil)) (.prim .long)) (.rowCons ".f1" (.arr (.prim .long)) (.rowCons ".f2" (.arr (.prim
    .long)) .rowNil)))) (.arr (.prim .long)) (.let_ (.alen (.proj (.var 0) ".f1")) (.let_ (.alen
    (.proj (.var 1) ".f2")) (.app (.fixfn (.record (.rowCons ".f0" (.fn (.record (.rowCons ".f0"
    (.prim .long) .rowNil)) (.prim .long)) (.rowCons ".f1" (.arr (.prim .long)) (.rowCons ".f2"
    (.prim .long) (.rowCons ".f3" (.prim .long) (.rowCons ".f4" (.arr (.prim .long)) (.rowCons
    ".f5" (.prim .long) (.rowCons ".f6" (.prim .long) (.rowCons ".f7" (.arr (.prim .long))
    (.rowCons ".f8" (.prim .long) .rowNil)))))))))) (.arr (.prim .long)) (.let_ (.op2 (.cmp .eq
    .long) (.proj (.var 0) ".f2") (.proj (.var 0) ".f3")) (.let_ (.op2 (.cmp .eq .long) (.proj
    (.var 1) ".f5") (.proj (.var 1) ".f6")) (.ite (.ite (.var 1) (.var 0) (.lit (.bool false)))
    (.let_ (.acut (.proj (.var 2) ".f7") (.proj (.var 2) ".f8")) (.proj (.var 3) ".f7")) (.ite
    (.var 0) (.let_ (.app (.fixfn (.record (.rowCons ".f0" (.arr (.prim .long)) (.rowCons ".f1"
    (.prim .long) (.rowCons ".f2" (.arr (.prim .long)) (.rowCons ".f3" (.prim .long) (.rowCons
    ".f4" (.prim .long) .rowNil)))))) (.prim .unit) (.ite (.op2 (.cmp .gte .long) (.proj (.var 0)
    ".f3") (.proj (.var 0) ".f4")) (.lit .unit) (.let_ (.aset .checked (.proj (.var 0) ".f0")
    (.proj (.var 0) ".f1") (.aidx .checked (.proj (.var 0) ".f2") (.proj (.var 0) ".f3"))) (.let_
    (.app (.var 2) (.argCons ".f0" (.proj (.var 1) ".f0") (.argCons ".f1" (.op2 (.arith .add
    .long) (.proj (.var 1) ".f1") (.lit (.long 1))) (.argCons ".f2" (.proj (.var 1) ".f2")
    (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.var 1) ".f3") (.lit (.long 1))) (.argCons
    ".f4" (.proj (.var 1) ".f4") .recNil)))))) (.lit .unit))))) (.argCons ".f0" (.proj (.var 2)
    ".f7") (.argCons ".f1" (.proj (.var 2) ".f8") (.argCons ".f2" (.proj (.var 2) ".f1")
    (.argCons ".f3" (.proj (.var 2) ".f2") (.argCons ".f4" (.proj (.var 2) ".f3") .recNil))))))
    (.let_ (.acut (.proj (.var 3) ".f7") (.op2 (.arith .add .long) (.proj (.var 3) ".f8") (.op2
    (.arith .sub .long) (.proj (.var 3) ".f3") (.proj (.var 3) ".f2")))) (.proj (.var 4) ".f7")))
    (.ite (.var 1) (.let_ (.app (.fixfn (.record (.rowCons ".f0" (.arr (.prim .long)) (.rowCons
    ".f1" (.prim .long) (.rowCons ".f2" (.arr (.prim .long)) (.rowCons ".f3" (.prim .long)
    (.rowCons ".f4" (.prim .long) .rowNil)))))) (.prim .unit) (.ite (.op2 (.cmp .gte .long)
    (.proj (.var 0) ".f3") (.proj (.var 0) ".f4")) (.lit .unit) (.let_ (.aset .checked (.proj
    (.var 0) ".f0") (.proj (.var 0) ".f1") (.aidx .checked (.proj (.var 0) ".f2") (.proj (.var 0)
    ".f3"))) (.let_ (.app (.var 2) (.argCons ".f0" (.proj (.var 1) ".f0") (.argCons ".f1" (.op2
    (.arith .add .long) (.proj (.var 1) ".f1") (.lit (.long 1))) (.argCons ".f2" (.proj (.var 1)
    ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.var 1) ".f3") (.lit (.long 1)))
    (.argCons ".f4" (.proj (.var 1) ".f4") .recNil)))))) (.lit .unit))))) (.argCons ".f0" (.proj
    (.var 2) ".f7") (.argCons ".f1" (.proj (.var 2) ".f8") (.argCons ".f2" (.proj (.var 2) ".f4")
    (.argCons ".f3" (.proj (.var 2) ".f5") (.argCons ".f4" (.proj (.var 2) ".f6") .recNil))))))
    (.let_ (.acut (.proj (.var 3) ".f7") (.op2 (.arith .add .long) (.proj (.var 3) ".f8") (.op2
    (.arith .sub .long) (.proj (.var 3) ".f6") (.proj (.var 3) ".f5")))) (.proj (.var 4) ".f7")))
    (.let_ (.app (.proj (.var 2) ".f0") (.argCons ".f0" (.aidx .checked (.proj (.var 2) ".f1")
    (.proj (.var 2) ".f2")) .recNil)) (.let_ (.app (.proj (.var 3) ".f0") (.argCons ".f0" (.aidx
    .checked (.proj (.var 3) ".f4") (.proj (.var 3) ".f5")) .recNil)) (.ite (.op2 (.cmp .lt
    .long) (.var 1) (.var 0)) (.let_ (.aset .checked (.proj (.var 4) ".f7") (.proj (.var 4)
    ".f8") (.aidx .checked (.proj (.var 4) ".f1") (.proj (.var 4) ".f2"))) (.app (.var 6)
    (.argCons ".f0" (.proj (.var 5) ".f0") (.argCons ".f1" (.proj (.var 5) ".f1") (.argCons ".f2"
    (.op2 (.arith .add .long) (.proj (.var 5) ".f2") (.lit (.long 1))) (.argCons ".f3" (.proj
    (.var 5) ".f3") (.argCons ".f4" (.proj (.var 5) ".f4") (.argCons ".f5" (.proj (.var 5) ".f5")
    (.argCons ".f6" (.proj (.var 5) ".f6") (.argCons ".f7" (.proj (.var 5) ".f7") (.argCons ".f8"
    (.op2 (.arith .add .long) (.proj (.var 5) ".f8") (.lit (.long 1))) .recNil))))))))))) (.ite
    (.op2 (.cmp .lt .long) (.var 0) (.var 1)) (.let_ (.aset .checked (.proj (.var 4) ".f7")
    (.proj (.var 4) ".f8") (.aidx .checked (.proj (.var 4) ".f4") (.proj (.var 4) ".f5"))) (.app
    (.var 6) (.argCons ".f0" (.proj (.var 5) ".f0") (.argCons ".f1" (.proj (.var 5) ".f1")
    (.argCons ".f2" (.proj (.var 5) ".f2") (.argCons ".f3" (.proj (.var 5) ".f3") (.argCons ".f4"
    (.proj (.var 5) ".f4") (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.var 5) ".f5") (.lit
    (.long 1))) (.argCons ".f6" (.proj (.var 5) ".f6") (.argCons ".f7" (.proj (.var 5) ".f7")
    (.argCons ".f8" (.op2 (.arith .add .long) (.proj (.var 5) ".f8") (.lit (.long 1)))
    .recNil))))))))))) (.let_ (.aset .checked (.proj (.var 4) ".f7") (.proj (.var 4) ".f8")
    (.aidx .checked (.proj (.var 4) ".f4") (.proj (.var 4) ".f5"))) (.app (.var 6) (.argCons
    ".f0" (.proj (.var 5) ".f0") (.argCons ".f1" (.proj (.var 5) ".f1") (.argCons ".f2" (.op2
    (.arith .add .long) (.proj (.var 5) ".f2") (.lit (.long 1))) (.argCons ".f3" (.proj (.var 5)
    ".f3") (.argCons ".f4" (.proj (.var 5) ".f4") (.argCons ".f5" (.op2 (.arith .add .long)
    (.proj (.var 5) ".f5") (.lit (.long 1))) (.argCons ".f6" (.proj (.var 5) ".f6") (.argCons
    ".f7" (.proj (.var 5) ".f7") (.argCons ".f8" (.op2 (.arith .add .long) (.proj (.var 5) ".f8")
    (.lit (.long 1))) .recNil))))))))))))))))))))) (.argCons ".f0" (.proj (.var 2) ".f0")
    (.argCons ".f1" (.proj (.var 2) ".f1") (.argCons ".f2" (.lit (.long 0)) (.argCons ".f3" (.var
    1) (.argCons ".f4" (.proj (.var 2) ".f2") (.argCons ".f5" (.lit (.long 0)) (.argCons ".f6"
    (.var 0) (.argCons ".f7" (.anew (.prim .long) (.app (.fixfn (.record (.rowCons ".f0" (.prim
    .long) (.rowCons ".f1" (.prim .long) .rowNil))) (.prim .long) (.ite (.op2 (.cmp .lt .long)
    (.proj (.var 0) ".f0") (.lit (.long 0))) (.proj (.var 0) ".f0") (.ite (.op2 (.cmp .lt .long)
    (.proj (.var 0) ".f1") (.lit (.long 0))) (.proj (.var 0) ".f1") (.op2 (.arith .add .long)
    (.proj (.var 0) ".f0") (.proj (.var 0) ".f1"))))) (.argCons ".f0" (.var 1) (.argCons ".f1"
    (.var 0) .recNil)))) (.argCons ".f8" (.lit (.long 0)) .recNil))))))))))))) (.argCons ".f0"
    (.lam (.record (.rowCons ".f0" (.prim .long) .rowNil)) (.let_ (.proj (.var 0) ".f0") (.op2
    (.arith .add .long) (.var 0) (.lit (.long 1))))) (.argCons ".f1" (.arrCons (.lit (.long 1))
    (.arrCons (.lit (.long 3)) (.arrCons (.lit (.long 5)) (.arrNil (.prim .long))))) (.argCons
    ".f2" (.arrCons (.lit (.long 2)) (.arrCons (.lit (.long 3)) (.arrCons (.lit (.long 6))
    (.arrCons (.lit (.long 7)) (.arrNil (.prim .long)))))) .recNil)))))

/-- The same without its types: a call of `mergeWith`, which cuts its array and calls the function it was handed. -/
def mergeWithEx : Term :=
  .alen (.app mergeWithFn
    (.argCons ".f0" (.lam (.let_ (.proj (.var 0) ".f0") (.op2 (.arith .add .long) (.var 0) (.lit
      (.long 1))))) (.argCons ".f1" (.arrCons (.lit (.long 1)) (.arrCons (.lit (.long 3))
      (.arrCons (.lit (.long 5)) .arrNil))) (.argCons ".f2" (.arrCons (.lit (.long 2)) (.arrCons
      (.lit (.long 3)) (.arrCons (.lit (.long 6)) (.arrCons (.lit (.long 7)) .arrNil))))
      .recNil))))

theorem mergeWithEx_erase : mergeWithExA.erase = mergeWithEx := rfl

theorem mergeWithEx_typed : HasType [] [] mergeWithEx (.prim .long) :=
  mergeWithEx_erase ▸ infer_sound mergeWithExA [] _ (by decide)

theorem mergeWithEx_safe : mergeWithEx.SafeWith Filling :=
  ⟨by decide, .inl ⟨.inl (show Filling mergeWithFn by simp [Filling, Filling0]), by simp [Term.Ok]⟩⟩

/-- So wherever it has run to, it is a value, steps, or has stopped with an error. -/
theorem mergeWithEx_runs {μ' : Store} {e' : Term} (hs : Steps [] mergeWithEx μ' e') :
    (Value e' ∨ (∃ μ'' e'', Step μ' e' μ'' e'') ∨ Fault .error μ' e') ∧
      ¬ Fault .outOfBounds μ' e' ∧ ¬ Fault .unwritten μ' e' :=
  filling_safe_type_safety hs mergeWithEx_typed mergeWithEx_safe

/--
`do { xs = newArrayZ(3L)::[int]; xs[1] <- 7; return xs[0] + xs[1] + xs[2] }`,
as the compiler compiles it, with its types: a program that allocates in its
own code, with the zeroing form.
-/
def zeroedExA : ATerm :=
  .let_ (.anewz .int (.lit (.long 3)))
    (.let_ (.aset .checked (.var 0) (.op1 (.conv .i2l) (.lit (.int 1))) (.lit (.int 7)))
      (.op2 (.arith .add .int)
        (.op2 (.arith .add .int)
          (.aidx .checked (.var 1) (.op1 (.conv .i2l) (.lit (.int 0))))
          (.aidx .checked (.var 1) (.op1 (.conv .i2l) (.lit (.int 1)))))
        (.aidx .checked (.var 1) (.op1 (.conv .i2l) (.lit (.int 2))))))

/-- The same without its types. -/
def zeroedEx : Term := zeroedExA.erase

theorem zeroedEx_typed : HasType [] [] zeroedEx (.prim .int) :=
  infer_sound zeroedExA [] _ (by decide)

/--
It is in the safe subset as it stands, with no function of the registry: a
zeroed array has nothing unwritten, so `newArrayZ` is no allocation that
`Term.allocFree` has to refuse.
-/
theorem zeroedEx_safe : zeroedEx.safe = true := by decide

/-- So is it with the registry. -/
theorem zeroedEx_safeWith : zeroedEx.SafeWith Filling :=
  ⟨by decide, by simp [zeroedEx, zeroedExA, ATerm.erase, Term.Ok]⟩

/-- So wherever it has run to, it is a value, steps, or has stopped with an error. -/
theorem zeroedEx_runs {μ' : Store} {e' : Term} (hs : Steps [] zeroedEx μ' e') :
    Value e' ∨ (∃ μ'' e'', Step μ' e' μ'' e'') ∨ Fault .error μ' e' :=
  safe_type_safety hs zeroedEx_typed zeroedEx_safe

/-- The cells it did not write read as zero: it runs to 7. -/
theorem zeroedEx_value : ∃ μ, Steps [] zeroedEx μ (.lit (.int 7)) :=
  ⟨(run 40 [] zeroedEx).1, by
    have h := run_steps 40 [] zeroedEx
    have hv : (run 40 [] zeroedEx).2 = .lit (.int 7) := by rfl
    rw [hv] at h
    exact h⟩

/-!
## A program as option Safe accepts it

Under `option Safe` the compiler writes `elementM` for an array index
(`HobbesCore/SafeIndex.lean`), so `[1, 2, 3][3]` is not the checked read that
stops the program: it is a call that answers an optional value, and has the
type `(() + int)`. `DiffTest.lean` holds what the exporter writes for the
option's translation of that expression to the term here, and its value to
what the compiled code returns.
-/

/-- `atm`, which the option's translation calls: `elementM` of the instance for `[a]`. -/
def atmFn : Term :=
  .fixfn (.app elementMFn (.argCons ".f0" (.proj (.var 0) ".f0")
    (.argCons ".f1" (.proj (.var 0) ".f1") .recNil)))

/-- `[1, 2, 3]`. -/
def threeInts : Term :=
  .arrCons (.lit (.int 1)) (.arrCons (.lit (.int 2)) (.arrCons (.lit (.int 3)) .arrNil))

/-- `[1, 2, 3][3]`, as the compiler compiles it under `option Safe`. -/
def safeIndexEx : Term :=
  .app atmFn (.argCons ".f0" threeInts
    (.argCons ".f1" (.op1 (.conv .i2l) (.lit (.int 3))) .recNil))

/-- The same expression as the compiler compiles it without the option. -/
def indexEx : Term := .aidx .checked threeInts (.op1 (.conv .i2l) (.lit (.int 3)))

theorem safeIndexEx_typed : HasType [] [] safeIndexEx (optionTy (.prim .int)) :=
  .app (.fixfn (.app (elementMFn_typed _ _ (.prim .int))
      (.argCons (.proj (.var rfl) rfl) (.argCons (.proj (.var rfl) rfl) .recNil))))
    (.argCons (.arrCons .lit (.arrCons .lit (.arrCons .lit .arrNil)))
      (.argCons (.op1 rfl .lit) .recNil))

theorem safeIndexEx_safeWith : safeIndexEx.SafeWith Filling :=
  ⟨by decide, by
    simp [safeIndexEx, atmFn, threeInts, elementMFn, getElementByIndexFn, indexFn, Term.Ok]⟩

/-- So wherever it has run to, it is a value, steps, or has stopped with an error. -/
theorem safeIndexEx_runs {μ' : Store} {e' : Term} (hs : Steps [] safeIndexEx μ' e') :
    (Value e' ∨ (∃ μ'' e'', Step μ' e' μ'' e'') ∨ Fault .error μ' e') ∧
      ¬ Fault .outOfBounds μ' e' ∧ ¬ Fault .unwritten μ' e' :=
  filling_safe_type_safety hs safeIndexEx_typed safeIndexEx_safeWith

/-- And it does not stop: the place is not one the array has, and it runs to no value. -/
theorem safeIndexEx_value :
    ∃ μ p, Steps [] safeIndexEx μ (.loc p) ∧ nth? μ p = some (.variant ".f0" (.lit .unit)) := by
  refine ⟨(run 80 [] safeIndexEx).1, 15, ?_, ?_⟩
  · have h := run_steps 80 [] safeIndexEx
    have hv : (run 80 [] safeIndexEx).2 = .loc 15 := by rfl
    rw [hv] at h
    exact h
  · rfl

/-- Without the option the same index stops the program with an error. -/
theorem indexEx_stops : ∃ μ e, Steps [] indexEx μ e ∧ Fault .error μ e := by
  refine ⟨(run 80 [] indexEx).1, (run 80 [] indexEx).2, run_steps 80 [] indexEx, ?_⟩
  have hv : (run 80 [] indexEx).2 = .aidx .checked (.loc 3) (.lit (.long 3)) := by rfl
  rw [hv]
  exact Fault.readIndex (k := .checked) (cs := [some (.lit (.int 1)), some (.lit (.int 2)),
    some (.lit (.int 3))]) (by rfl) (.inr (by decide))

/-!
## A variant's tail taken as the variant

`variantLiftTail` takes a value of a variant without its first constructors
as a value of the variant. The compiler leaves a cast for it; here it is
`Term.vlift`, which is the value it was. `DiffTest.lean` holds what the
exporter writes for the expression below to this term, and its value to what
the compiled code returns.
-/

/-- `case (variantLiftTail(|b=5|)::|a:char,b:int|) of |a=0,b=b+1|`, with its types. -/
def vliftExA : ATerm :=
  .vcase
    (.vlift (.rowCons "a" (.prim .char) (.rowCons "b" (.prim .int) .rowNil))
      (.inj (.rowCons "b" (.prim .int) .rowNil) "b" (.lit (.int 5))))
    "a" (.lit (.int 0))
    (.vcase (.var 0) "b" (.op2 (.arith .add .int) (.var 0) (.lit (.int 1)))
      (.absurd (.prim .int) (.var 0)))

/-- The same without its types. -/
def vliftEx : Term := vliftExA.erase

theorem vliftEx_typed : HasType [] [] vliftEx (.prim .int) :=
  infer_sound vliftExA [] _ (by decide)

/-- It is in the safe subset: taking a variant as one of more constructors
reads and writes nothing. -/
theorem vliftEx_safe : vliftEx.safe = true := by decide

theorem vliftEx_safeWith : vliftEx.SafeWith Filling :=
  ⟨by decide, by simp [vliftEx, vliftExA, ATerm.erase, Term.Ok]⟩

/-- So wherever it has run to, it is a value, steps, or has stopped with an error. -/
theorem vliftEx_runs {μ' : Store} {e' : Term} (hs : Steps [] vliftEx μ' e') :
    Value e' ∨ (∃ μ'' e'', Step μ' e' μ'' e'') ∨ Fault .error μ' e' :=
  safe_type_safety hs vliftEx_typed vliftEx_safe

/-- The constructor is the one it was made with, and its payload is there: it runs to 6. -/
theorem vliftEx_value : ∃ μ, Steps [] vliftEx μ (.lit (.int 6)) :=
  ⟨(run 40 [] vliftEx).1, by
    have h := run_steps 40 [] vliftEx
    have hv : (run 40 [] vliftEx).2 = .lit (.int 6) := by rfl
    rw [hv] at h
    exact h⟩

end HobbesCore
