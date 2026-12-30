/-
A few closed terms, to show the rules are usable and what they do not promise.
-/
import HobbesCore.Soundness

namespace HobbesCore

/-- `(\x.x) ()` has type `unit`. -/
example : HasType [] [] (.app (.lam (.var 0)) (.lit .unit)) (.prim .unit) :=
  .app (.lam (.var rfl)) .lit

/-- It evaluates to `()` in one step, and leaves the store as it was. -/
example (μ : Store) : Step μ (.app (.lam (.var 0)) (.lit .unit)) μ (.lit .unit) :=
  .beta .lit

/-- `{x = 1}.x` has type `long`. -/
example : HasType [] [] (.proj (.recCons "x" (.lit (.long 1)) .recNil) "x") (.prim .long) :=
  .proj (.recCons .lit .recNil) (Ty.field?_cons_eq _ _ _)

/-- `1 + 2` on `int` evaluates to `3`. -/
example (μ : Store) :
    Step μ (.op2 (.arith .add .int) (.lit (.int 1)) (.lit (.int 2))) μ (.lit (.int 3)) :=
  .op2Eval rfl

/-- Integer division rounds toward zero: `-7 / 2` is `-3`. -/
example (μ : Store) :
    Step μ (.op2 (.arith .div .int) (.lit (.int (-7))) (.lit (.int 2))) μ (.lit (.int (-3))) :=
  .op2Eval rfl

/-- `1 / 0` is well typed. -/
example : HasType [] [] (.op2 (.arith .div .int) (.lit (.int 1)) (.lit (.int 0))) (.prim .int) :=
  .op2 rfl .lit .lit

/-- It takes no step: Hobbes stops it with an error, and the types do not rule that out. -/
example (μ : Store) : Fault .error μ (.op2 (.arith .div .int) (.lit (.int 1)) (.lit (.int 0))) :=
  .op2Undefined rfl

/-- So does a shift of an `int` by 32 places. -/
example (μ : Store) : Fault .error μ (.op2 (.bit .shl .int) (.lit (.int 1)) (.lit (.int 32))) :=
  .op2Undefined rfl

/-- Reading the empty array is well typed, at any element type. -/
example : HasType [] [] (.aidx .checked .arrNil (.lit (.long 0))) (.prim .unit) :=
  .aidx .arrNil .lit

/-- The empty array is made first: it is the array at the store's next address. -/
example : Step [] .arrNil [.array []] (.loc 0) :=
  .mkNil

/-- Reading it then is one of the failures that `progress` allows for: Hobbes
stops with an error. -/
example : Fault .error [.array []] (.aidx .checked (.loc 0) (.lit (.long 0))) :=
  .readIndex (k := .checked) (cs := []) rfl (.inr (Nat.le_refl 0))

/-- With the comparison left out, it reads memory that is not the array's. -/
example : Fault .outOfBounds [.array []] (.aidx .unchecked (.loc 0) (.lit (.long 0))) :=
  .readIndex (k := .unchecked) (cs := []) rfl (.inr (Nat.le_refl 0))

/-- So is reading an element of a new array before anything is written to it. -/
example : Fault .unwritten [.array [none]] (.aidx .checked (.loc 0) (.lit (.long 0))) :=
  .readUnwritten (cs := [none]) rfl (by decide) rfl

/-- A write is seen through every reference to the array. -/
example :
    Step [.array [none]] (.aset .checked (.loc 0) (.lit (.long 0)) (.lit (.int 7)))
      [.array [some (.lit (.int 7))]]
      (.lit .unit) :=
  .write (cs := [none]) (d := none) .lit rfl (by decide) rfl (.shared .lit .nil)

/-- A record is made in the store, and a value of record type is its address. -/
example : Step [] .recNil [.record [] []] (.loc 0) :=
  .mkRecNil

/-- A write to a member is seen through every reference to the record. -/
example :
    Step [.record ["x"] [some (.lit (.int 1))]] (.rset (.loc 0) "x" (.lit (.int 7)))
      [.record ["x"] [some (.lit (.int 7))]]
      (.lit .unit) :=
  .projWrite (k := 0) (cs := [some (.lit (.int 1))]) .lit .loc rfl rfl rfl (.shared .lit .nil)

/-- A record that is made a member of another is copied: the new record's
member is at address `2`, not `0`. -/
example :
    Step [.record [] [], .record [] []] (.recCons "a" (.loc 0) (.loc 1))
      [.record [] [], .record [] [], .record [] [], .record ["a"] [some (.loc 2)]]
      (.loc 3) :=
  .mkRecCons (cs := []) .loc .loc rfl (.recNew (cs := []) .loc rfl .nil .nil)

/-- The length of an array is a `long`, whatever its elements are. -/
example : HasType [] [] (.alen (.arrCons (.lit (.int 7)) .arrNil)) (.prim .long) :=
  .alen (.arrCons .lit .arrNil)

/-- A variant of some constructors is a variant of those and more (`variantLiftTail`). -/
example :
    HasType [] [] (.vlift (.inj "b" (.lit (.int 5))))
      (.variant (.rowCons "a" (.prim .char) (.rowCons "b" (.prim .int) .rowNil))) :=
  .vlift (R := .rowCons "b" (.prim .int) .rowNil) (by decide) (.inj .lit rfl)

/-- Taken as one, it is the variant it was: nothing is made and nothing is written. -/
example :
    Step [.variant "b" (.lit (.int 5))] (.vlift (.loc 0)) [.variant "b" (.lit (.int 5))] (.loc 0) :=
  .vliftV .loc

/-- A constructor the wider type does not have, or has with another payload, is not lifted to it. -/
example : (Ty.rowCons "b" (.prim .int) .rowNil).rowSub (.rowCons "b" (.prim .long) .rowNil) = false := by
  decide

end HobbesCore
