/-
What a "yes" from the runnable checker means for the runnable evaluator.
-/
import HobbesCore.Soundness
import HobbesCore.Check
import HobbesCore.Eval

namespace HobbesCore

/--
If `infer` accepts a closed term, then however many steps `run` takes on it,
starting with nothing in the store, what is left is a value, or takes another
step, or is at a `Fault`.
-/
theorem checked_run_safe {a : ATerm} {T : Ty} (h : infer [] a = some T) (n : Nat) :
    Value (run n [] a.erase).2 ∨
      (∃ μ' e, Step (run n [] a.erase).1 (run n [] a.erase).2 μ' e) ∨
      ∃ f, Fault f (run n [] a.erase).1 (run n [] a.erase).2 :=
  type_safety (run_steps n [] a.erase) (infer_sound a [] T h)

/--
And it still has the type `infer` gave it, with a store that holds what its
typing says.
-/
theorem checked_run_typed {a : ATerm} {T : Ty} (h : infer [] a = some T) (n : Nat) :
    ∃ S, StoreOk S (run n [] a.erase).1 ∧ HasType S [] (run n [] a.erase).2 T := by
  have ht := infer_sound a [] T h
  generalize a.erase = e at ht
  suffices hgen : ∀ (n : Nat) (μ : Store) (e : Term) (S : Ctx), StoreOk S μ → HasType S [] e T →
      ∃ S', StoreOk S' (run n μ e).1 ∧ HasType S' [] (run n μ e).2 T from
    hgen n [] e [] storeOk_empty ht
  intro n
  induction n with
  | zero => intro μ e S hok ht; exact ⟨S, hok, ht⟩
  | succ n ih =>
    intro μ e S hok ht
    simp only [run]
    split
    · next μ' e' hs =>
      obtain ⟨X, hok', ht'⟩ := preservation (step?_sound e μ (μ', e') hs) hok ht
      exact ih μ' e' _ hok' ht'
    · exact ⟨S, hok, ht⟩

end HobbesCore
