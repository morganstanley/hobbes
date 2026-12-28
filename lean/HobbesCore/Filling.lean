/-
The theorem of `HobbesCore/Programs.lean` for every function of the boot
scripts shown so far to fill what it allocates (`HobbesCore/Registry.lean`,
`HobbesCore/RegistryCalls.lean`, `HobbesCore/RegistryFilter.lean`,
`HobbesCore/RegistryConcat.lean`).
-/
import HobbesCore.RegistryConcat

namespace HobbesCore

/-- The functions that are shown to fill what they allocate. -/
def Filling (F : Term) : Prop :=
  F = repeatFn ∨ F = rangeFn ∨ F = newBitvecFn ∨ F = reverseFn ∨ F = selectRangeFn ∨
    F = mapFn ∨ F = mapIdxFn ∨ F = scanlFn ∨ F = selectFn ∨ F = unzipFn ∨
    F = mapRangeFn ∨ F = mapCFn ∨ F = filterMapFn ∨ F = concatFn

/--
**A program whose only allocations are by `repeat`, `range`, `newBitvec`,
`reverse`, `selectRange`, `map`, `mapIdx`, `scanl`, `select`, `unzip`,
`mapRange`, `mapC`, `filterMap` and `concat` never reads what was not written.** A
closed, well-typed program with no `newArray` and no `newPrim` but those
inside these functions, however long it runs, is never about to read a cell
or a member that was not written. The functions it hands to `map`, `mapIdx`,
`scanl`, `mapRange`, `mapC` and `filterMap` are its own, and so under the same
condition.
-/
theorem filling_programs_never_unwritten {μ' : Store} {e e' : Term} {T : Ty}
    (hs : Steps [] e μ' e') (ht : HasType [] [] e T) (he : e.Ok Filling) :
    ¬ Fault .unwritten μ' e' := by
  have hR : ClosedFns Filling := fun F h => by
    rcases h with rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl <;>
      exact ⟨fun _ => rfl, fun _ => rfl⟩
  refine ok_never_unwritten (R := Filling) hR (fillsOwn_of_rec (fun F h => ?_)) hs ht he
  rcases h with rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl
  · exact repeat_FillsOwn.rec
  · exact range_FillsOwn.rec
  · exact newBitvec_FillsOwn.rec
  · exact reverse_FillsOwn.rec
  · exact selectRange_FillsOwn.rec
  · exact map_FillsOwnRec hR
  · exact mapIdx_FillsOwnRec hR
  · exact scanl_FillsOwnRec hR
  · exact select_FillsOwn.rec
  · exact unzip_FillsOwn.rec
  · exact mapRange_FillsOwnRec hR
  · exact mapC_FillsOwnRec hR
  · exact filterMap_FillsOwnRec hR
  · exact concat_FillsOwn.rec

end HobbesCore
