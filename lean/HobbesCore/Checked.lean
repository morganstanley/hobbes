/-
What a "yes" from the runnable checker means for the runnable evaluator.
-/
import HobbesCore.Soundness
import HobbesCore.Check
import HobbesCore.Eval

namespace HobbesCore

/--
If `infer` accepts a closed term, then however many steps `run` takes on it,
what is left is a value, or takes another step, or is about to read an array
out of bounds.
-/
theorem checked_run_safe {a : ATerm} {T : Ty} (h : infer [] a = some T) (n : Nat) :
    Value (run n a.erase) ∨ (∃ e, Step (run n a.erase) e) ∨ OutOfBounds (run n a.erase) :=
  type_safety (run_steps n a.erase) (infer_sound a [] T h)

/-- And it still has the type `infer` gave it. -/
theorem checked_run_typed {a : ATerm} {T : Ty} (h : infer [] a = some T) (n : Nat) :
    HasType [] (run n a.erase) T := by
  have ht := infer_sound a [] T h
  generalize a.erase = e at ht
  induction n generalizing e with
  | zero => exact ht
  | succ n ih =>
    simp only [run]
    split
    · next e' hs => exact ih e' (preservation (step?_sound e e' hs) ht)
    · exact ht

end HobbesCore
