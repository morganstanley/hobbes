/-
A few closed terms, to show the rules are usable and what they do not promise.
-/
import HobbesCore.Soundness

namespace HobbesCore

/-- `(\x.x) ()` has type `unit`. -/
example : HasType [] (.app (.lam (.var 0)) (.lit .unit)) (.prim .unit) :=
  .app (.lam (.var rfl)) .lit

/-- It evaluates to `()` in one step. -/
example : Step (.app (.lam (.var 0)) (.lit .unit)) (.lit .unit) :=
  .beta .lit

/-- `{x = 1}.x` has type `long`. -/
example : HasType [] (.proj (.recCons "x" (.lit (.long 1)) .recNil) "x") (.prim .long) :=
  .proj (.recCons .lit .recNil) (Ty.field?_cons_eq _ _ _)

/-- Reading the empty array is well typed, at any element type. -/
example : HasType [] (.aidx .arrNil (.lit (.long 0))) (.prim .unit) :=
  .aidx .arrNil .lit

/-- It is the failure that `progress` allows for. -/
example : OutOfBounds (.aidx .arrNil (.lit (.long 0))) :=
  .nil

/-- `1 + 2` on `int` evaluates to `3`. -/
example : Step (.op2 (.arith .add .int) (.lit (.int 1)) (.lit (.int 2))) (.lit (.int 3)) :=
  .op2Eval rfl

end HobbesCore
