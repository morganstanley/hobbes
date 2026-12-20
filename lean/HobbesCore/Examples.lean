/-
A few closed terms, to show the rules are usable and what they do not promise.
-/
import HobbesCore.Soundness

namespace HobbesCore

/-- `(\x.x) ()` has type `unit`. -/
example : HasType [] (.app (.lam (.var 0)) .unit) .unit :=
  .app (.lam (.var rfl)) .unit

/-- It evaluates to `()` in one step. -/
example : Step (.app (.lam (.var 0)) .unit) .unit :=
  .beta .unit

/-- `{x = 1}.x` has type `long`. -/
example : HasType [] (.proj (.recCons "x" (.long 1) .recNil) "x") .long :=
  .proj (.recCons .long .recNil) (Ty.field?_cons_eq _ _ _)

/-- Reading the empty array is well typed, at any element type. -/
example : HasType [] (.aidx .arrNil (.long 0)) .unit :=
  .aidx .arrNil .long

/-- It is the failure that `progress` allows for. -/
example : OutOfBounds (.aidx .arrNil (.long 0)) :=
  .nil

end HobbesCore
