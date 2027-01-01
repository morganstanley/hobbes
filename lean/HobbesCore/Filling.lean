/-
The theorem of `HobbesCore/Programs.lean` for every function of the boot
scripts shown so far to fill what it allocates (`HobbesCore/Registry.lean`,
`HobbesCore/RegistryCalls.lean`, `HobbesCore/RegistryFilter.lean`,
`HobbesCore/RegistryConcat.lean`, `HobbesCore/RegistryZip.lean`,
`HobbesCore/RegistryClass.lean`, `HobbesCore/RegistrySlice.lean`,
`HobbesCore/RegistryStream.lean`, `HobbesCore/RegistryList.lean`,
`HobbesCore/RegistrySelectKeys.lean`,
`HobbesCore/RegistryMerge.lean`, `HobbesCore/RegistryCMerge.lean`,
`HobbesCore/RegistryMergeGroups.lean`, `HobbesCore/RegistryMembers.lean`,
`HobbesCore/RegistryGroups.lean`, `HobbesCore/RegistryGroupsC.lean`,
`HobbesCore/RegistryShow.lean`, `HobbesCore/RegistryWhere.lean`,
`HobbesCore/RegistryRangeInt.lean`, `HobbesCore/RegistryFixed.lean`,
`HobbesCore/RegistryInto.lean`,
`HobbesCore/RegistryFixedMap.lean`).
-/
import HobbesCore.RegistryList
import HobbesCore.RegistryFixedMap
import HobbesCore.RegistrySelectKeys
import HobbesCore.RegistryMerge
import HobbesCore.RegistryCMerge
import HobbesCore.RegistryMergeGroups
import HobbesCore.RegistryMembers
import HobbesCore.RegistryGroups
import HobbesCore.RegistryGroupsC
import HobbesCore.RegistryGroupsU
import HobbesCore.RegistryMergeGroupsU
import HobbesCore.RegistryShow
import HobbesCore.RegistryWhere
import HobbesCore.RegistryRangeInt
import HobbesCore.RegistryFixed
import HobbesCore.RegistryInto

namespace HobbesCore

/--
The functions that are shown to fill what they allocate. `zipWith`, `fmap` and
`ffilterMMap` go by a class's methods: they are here at arrays, where
`element` is a checked read, and for `apply` at a function and at a closure.
The slice is the one of an array. `selectKeys`, `selectKeysFrom`, `mergeWith`, `cmergeWith` and
`mergeGroups` are the ones that cut their array to what they wrote (`unsafeSetLength`), the
last three at keys that are `long`. `zip` is the one of two arrays; its array is one of
pairs, and it writes each cell a member at a time. `foldGroups` and `foldGroupsC`
(the one whose key function is a closure) are at keys that are `long`; they write their pairs a
member at a time and cut their array to the groups they found. `showSAElems` and
`fixedCAStr` are what `showFA` shows part of a fixed-length array with: the first
is handed the function that shows an element, and the second, at `char`, cuts its
array at a `'\0'`. `whereB` and `selectB` (the one of an array) make their array
by a count of the bits set in a bit vector and cut it to what they wrote; the
table of bit counts they count with is written out in them. `selectKeys` and
`selectKeysFrom` are in it at keys of every type that has an order (`selectKeysG P`,
`selectKeysFromG P`), the ones at `long` under their own names as well. `range` is in
it at `long` and at `int` (`rangeFn`, `rangeIFn`). One is not a function: `fixedRange`
at a type `[:long|n:]` is the call `fixedRangeTm n`, of `initFixedRange` with `newPrim()`
where its argument is, and it is that call that is in the registry. `foldGroups`,
`foldGroupsC` and `mergeGroups` are in it at keys of every primitive type that has an order
as well (`foldGroupsG K`, `foldGroupsCG K`, `mergeGroupsG K`). `fmap` over a fixed-length
array is in it at each length, with either `apply` (`fixedFmapG applyFn n`,
`fixedFmapG applyCFn n`). `foldGroups` and `mergeGroups` are in it as well where the
keys are compared by functions that do not look at them, as keys of type `()` are
(`foldGroupsUFn`, `mergeGroupsUFn`).
-/
def Filling0 (F : Term) : Prop :=
  F = repeatFn ∨ F = rangeFn ∨ F = newBitvecFn ∨ F = reverseFn ∨ F = selectRangeFn ∨
    F = mapFn ∨ F = mapIdxFn ∨ F = scanlFn ∨ F = selectFn ∨ F = unzipFn ∨
    F = mapRangeFn ∨ F = mapCFn ∨ F = filterMapFn ∨ F = concatFn ∨
    F = zipWithG elementFn elementFn ∨
    F = fmapG applyFn elementFn ∨ F = fmapG applyCFn elementFn ∨
    F = ffilterMMapG applyFn elementFn ∨ F = ffilterMMapG applyCFn elementFn ∨
    F = sliceFn ∨ F = takeSFn ∨ F = toArrayFn ∨
    F = selectKeysFn ∨ F = mergeWithFn ∨ F = cmergeWithFn ∨ F = mergeGroupsFn ∨
    F = zipFn ∨ F = selectKeysFromFn ∨ F = foldGroupsFn ∨
    F = foldGroupsCFn ∨ F = showSAElemsFn ∨ F = fixedCAStrFn ∨ F = whereBFn ∨ F = selectBFn ∨
    (∃ P, F = selectKeysG P) ∨ (∃ P, F = selectKeysFromG P) ∨ F = rangeIFn ∨
    (∃ n, n < 2 ^ 63 ∧ F = fixedRangeTm n) ∨
    (∃ K, F = foldGroupsG K) ∨ (∃ K, F = foldGroupsCG K) ∨ (∃ K, F = mergeGroupsG K) ∨
    (∃ n, n < 2 ^ 63 ∧ F = fixedFmapG applyFn n) ∨ (∃ n, n < 2 ^ 63 ∧ F = fixedFmapG applyCFn n) ∨
    F = foldGroupsUFn ∨ F = mergeGroupsUFn

/--
The registry: the functions above, and the family of
`HobbesCore/RegistryInto.lean`, which is `convert` and `flip` at a record
(`newInto`) where the code for each member's value is an operator, a member,
or a call of a closed function that is `Ok` with the functions above and has
only checked indexes.
-/
def Filling (F : Term) : Prop := Filling0 F ∨ IntoFam (FnOk Filling0) F

theorem Filling.of0 {F : Term} (h : Filling0 F) : Filling F := .inl h

/-- The functions of the registry have no free variable. -/
theorem filling_closedTerms : ClosedTerms Filling := fun F h => by
  rcases h with h | hf
  case inr =>
    exact hf.closed (fun _ h => h.code)
  rcases h with rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl |
    rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl |
    rfl | rfl | rfl | rfl | rfl | rfl | rfl | ⟨P, rfl⟩ | ⟨P, rfl⟩ | rfl | ⟨n, hn, rfl⟩ |
      ⟨K, rfl⟩ | ⟨K, rfl⟩ | ⟨K, rfl⟩ | ⟨n, hn, rfl⟩ | ⟨n, hn, rfl⟩ | rfl | rfl
  all_goals first
    | exact ⟨fun _ => rfl, fun _ => rfl⟩
    | exact ⟨selectKeysG_subst P, selectKeysG_rename P⟩
    | exact ⟨selectKeysFromG_subst P, selectKeysFromG_rename P⟩
    | exact ⟨fun σ => by simp only [zipWithG, zipClo, unfolds],
        fun ξ => by simp only [zipWithG, zipClo, unfolds]⟩
    | exact ⟨fun σ => by simp only [zipFn, unfolds], fun ξ => by simp only [zipFn, unfolds]⟩
    | exact ⟨whereBFn_subst, whereBFn_rename⟩
    | exact ⟨selectBFn_subst, selectBFn_rename⟩
    | exact ⟨fun σ => by simp only [fixedFmapG, unfolds], fun ξ => by simp only [fixedFmapG, unfolds]⟩

/-- What is in the registry has no `unsafeSetLength` outside its functions. -/
theorem filling_cuts : ∀ F, Filling F → F.cutOk Filling = true := fun F h => by
  have h0 := h
  rcases h with h | hf
  case inr =>
    obtain ⟨tup, ls, ws, _, _, _, rfl⟩ := hf
    exact cutOk_of_fix h0
  rcases h with rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl |
    rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl |
    rfl | rfl | rfl | rfl | rfl | rfl | rfl | ⟨P, rfl⟩ | ⟨P, rfl⟩ | rfl | ⟨n, hn, rfl⟩ |
      ⟨K, rfl⟩ | ⟨K, rfl⟩ | ⟨K, rfl⟩ | ⟨n, hn, rfl⟩ | ⟨n, hn, rfl⟩ | rfl | rfl
  all_goals first
    | exact fixedRangeTm_cutOk n
    | exact cutOk_of_fix h0

/-- So a function in the code for a member's value has none outside the registry's. -/
theorem fnOk_cutOk (f : Term) (h : FnOk Filling0 f) : f.cutOk Filling = true :=
  Term.Ok.cutOk filling_cuts f (Term.Ok.mono (fun _ => Filling.of0) f h.ok)

/--
Each function of the registry leaves the arrays that were in the store as long
as they were: the ten that set a length (`unsafeSetLength`) set the one of
the array they made, and the others have none.
-/
theorem filling_keeps : ∀ F, Filling F → Keeps Filling F :=
  have hT := filling_closedTerms
  keeps_of_rec (fun F h => by
    rcases h with h | hf
    case inr =>
      obtain ⟨b, rfl, hb⟩ := hf.body fnOk_cutOk
      exact keepsRec_of_body hT hb
    rcases h with rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl |
      rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl |
      rfl | rfl | rfl | rfl | rfl | rfl | rfl | ⟨P, rfl⟩ | ⟨P, rfl⟩ | rfl | ⟨n, hn, rfl⟩ |
      ⟨K, rfl⟩ | ⟨K, rfl⟩ | ⟨K, rfl⟩ | ⟨n, hn, rfl⟩ | ⟨n, hn, rfl⟩ | rfl | rfl
    all_goals first
      | exact fun m _ => fixedRangeTm_Keeps.upTo m
      | exact fun n _ => (selectKeysG_Keeps P).upTo n
      | exact fun n _ => (selectKeysFromG_Keeps P).upTo n
      | exact fun n _ => selectKeys_Keeps.upTo n
      | exact fun n _ => selectKeysFrom_Keeps.upTo n
      | exact fun n _ => fixedCAStr_Keeps.upTo n
      | exact fun n _ => whereBFn_Keeps.upTo n
      | exact fun n _ => selectBFn_Keeps.upTo n
      | exact fun n _ => mergeGroups_Keeps.upTo n
      | exact fun n _ => mergeGroupsU_Keeps.upTo n
      | exact mergeWith_KeepsRec hT
      | exact cmergeWith_KeepsRec hT
      | exact foldGroups_KeepsRec hT
      | exact foldGroupsU_KeepsRec hT
      | exact foldGroupsC_KeepsRec hT
      | exact keepsRec_of_body hT (cutOk_of_noCut _
          (by first | rfl | decide | (simp [Term.noCut, zipWithG, zipClo, unfolds] <;> decide)
                    | exact zipFn_noCut)))

/--
Each function of the registry, wherever its run has only checked indexes, is
never about to go outside an array. The ten that set a length never set one
past what the array holds: `selectKeys`, `selectKeysFrom`, `mergeGroups`,
`fixedCAStr`, `whereB` and `selectB` by the one run they have, and `mergeWith`, `cmergeWith`,
`foldGroups` and `foldGroupsC` by their loops' invariant, through the calls of
the functions they were handed. The other twenty-five have no
`unsafeSetLength`.
-/
theorem filling_inBounds : ∀ F, Filling F → InBounds Filling F :=
  have hT := filling_closedTerms
  have hK := filling_keeps
  inBounds_of_rec (fun F h => by
    rcases h with h | hf
    case inr =>
      obtain ⟨b, rfl, hb⟩ := hf.body fnOk_cutOk
      exact inBoundsRec_of_body hT hK hb
    rcases h with rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl |
      rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl |
      rfl | rfl | rfl | rfl | rfl | rfl | rfl | ⟨P, rfl⟩ | ⟨P, rfl⟩ | rfl | ⟨n, hn, rfl⟩ |
      ⟨K, rfl⟩ | ⟨K, rfl⟩ | ⟨K, rfl⟩ | ⟨n, hn, rfl⟩ | ⟨n, hn, rfl⟩ | rfl | rfl
    all_goals first
      | exact fun m _ => fixedRangeTm_InBounds.upTo m
      | exact fun n _ => (selectKeysG_InBounds P).upTo n
      | exact fun n _ => (selectKeysFromG_InBounds P).upTo n
      | exact fun n _ => selectKeys_InBounds.upTo n
      | exact fun n _ => selectKeysFrom_InBounds.upTo n
      | exact fun n _ => fixedCAStr_InBounds.upTo n
      | exact fun n _ => whereBFn_InBounds.upTo n
      | exact fun n _ => selectBFn_InBounds.upTo n
      | exact fun n _ => mergeGroups_InBounds.upTo n
      | exact fun n _ => mergeGroupsU_InBounds.upTo n
      | exact mergeWith_InBoundsRec hT hK
      | exact cmergeWith_InBoundsRec hT hK
      | exact foldGroups_InBoundsRec hT hK
      | exact foldGroupsU_InBoundsRec hT hK
      | exact foldGroupsC_InBoundsRec hT hK
      | exact inBoundsRec_of_body hT hK (cutOk_of_noCut _
          (by first | rfl | decide | (simp [Term.noCut, zipWithG, zipClo, unfolds] <;> decide)
                    | exact zipFn_noCut)))

/--
The one call in the registry, `fixedRange`, run as it stands, fills what it
allocates. The rest are functions, which are values.
-/
theorem filling_runsOwn : ∀ F, Filling F → RunsOwn Filling F := fun F h => by
  have h0 := h
  rcases h with h | hf
  case inr =>
    obtain ⟨b, rfl, _⟩ := hf.body fnOk_cutOk
    exact runsOwn_of_value .fixfn (.inl h0)
  rcases h with rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl |
    rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl |
    rfl | rfl | rfl | rfl | rfl | rfl | rfl | ⟨P, rfl⟩ | ⟨P, rfl⟩ | rfl | ⟨n, hn, rfl⟩ |
      ⟨K, rfl⟩ | ⟨K, rfl⟩ | ⟨K, rfl⟩ | ⟨n, hn, rfl⟩ | ⟨n, hn, rfl⟩ | rfl | rfl
  all_goals first
    | exact fixedRange_RunsOwn hn
    | exact runsOwn_of_value .fixfn (.inl h0)

/-- The registry is closed, and each thing in it is what `ClosedFns` asks. -/
theorem filling_closedFns : ClosedFns Filling := fun F h =>
  ⟨(filling_closedTerms F h).1, (filling_closedTerms F h).2, filling_keeps F h,
    filling_cuts F h, filling_runsOwn F h⟩

/-- Each function of the registry fills what it allocates. -/
theorem filling_fillsOwn : ∀ F, Filling F → FillsOwn Filling F := by
  have hT : ClosedTerms Filling := filling_closedTerms
  have hK : ∀ F, Filling F → Keeps Filling F := filling_keeps
  have hR : ClosedFns Filling := filling_closedFns
  have hap : applyFn.Ok Filling := .inr (by simp [Term.Ok])
  have hapc : applyCFn.Ok Filling := .inr (by simp [Term.Ok])
  have hel : elementFn.Ok Filling := .inr (by simp [Term.Ok])
  refine fillsOwn_of_rec (fun F h => ?_)
  rcases h with h | hf
  case inr =>
    exact hf.fillsOwnRec hR (fun _ h => h.code)
      (fun f h => Term.Ok.mono (fun _ => Filling.of0) f h.ok)
  rcases h with rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl |
    rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl |
      rfl | rfl | rfl | rfl | rfl | rfl | ⟨P, rfl⟩ | ⟨P, rfl⟩ | rfl | ⟨n, hn, rfl⟩ |
      ⟨K, rfl⟩ | ⟨K, rfl⟩ | ⟨K, rfl⟩ | ⟨n, hn, rfl⟩ | ⟨n, hn, rfl⟩ | rfl | rfl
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
  · exact zipWith_FillsOwnRec hR hel hel
  · exact fmap_FillsOwnRec hR hap hel
  · exact fmap_FillsOwnRec hR hapc hel
  · exact ffilterMMap_FillsOwnRec hR hap hel
  · exact ffilterMMap_FillsOwnRec hR hapc hel
  · exact slice_FillsOwnRec hR
  · exact takeS_FillsOwnRec hR
  · exact toArray_FillsOwnRec hR
  · exact selectKeys_FillsOwn.rec
  · exact mergeWith_FillsOwnRec hR
  · exact cmergeWith_FillsOwnRec hR
  · exact mergeGroups_FillsOwn.rec
  · exact zip_FillsOwn.rec
  · exact selectKeysFrom_FillsOwn.rec
  · exact foldGroups_FillsOwnRec hR
  · exact foldGroupsC_FillsOwnRec hR
  · exact showSAElems_FillsOwnRec hR
  · exact fixedCAStr_FillsOwn.rec
  · exact whereBFn_FillsOwn.rec
  · exact selectBFn_FillsOwn.rec
  · exact (selectKeysG_FillsOwn P).rec
  · exact (selectKeysFromG_FillsOwn P).rec
  · exact rangeI_FillsOwn.rec
  · exact fixedRangeTm_FillsOwn.rec
  · exact foldGroups_FillsOwnRec hR
  · exact foldGroupsC_FillsOwnRec hR
  · exact mergeGroups_FillsOwn.rec
  · exact fixedFmap_FillsOwnRec hR hap hn
  · exact fixedFmap_FillsOwnRec hR hapc hn
  · exact foldGroupsU_FillsOwnRec hR
  · exact mergeGroupsU_FillsOwn.rec

/--
**A program whose only allocations are by `repeat`, `range`, `newBitvec`,
`reverse`, `selectRange`, `map`, `mapIdx`, `scanl`, `select`, `unzip`,
`mapRange`, `mapC`, `filterMap`, `concat`, `zipWith` of two arrays, a
comprehension over an array, the slice of an array, `takeS`, `toArray`,
`selectKeys`, `selectKeysFrom`, `mergeWith`, `cmergeWith`,
`mergeGroups`, `foldGroups`, `foldGroupsC`, `showSAElems`, `fixedCAStr`, `whereB`,
`selectB` of an array, `zip` of two arrays, `fixedRange`, and `convert` and `flip` at a
record with no record inside it never reads what was not written.** A closed, well-typed program with no `newArray` and no
`newPrim` but those inside these functions, however long it runs, is never about to read a cell or a member
that was not written. The functions it hands to them are its own, and so
under the same condition.
-/
theorem filling_programs_never_unwritten {μ' : Store} {e e' : Term} {T : Ty}
    (hs : Steps [] e μ' e') (ht : HasType [] [] e T) (he : e.Ok Filling) :
    ¬ Fault .unwritten μ' e' :=
  ok_never_unwritten (R := Filling) filling_closedFns filling_fillsOwn hs ht he

/-- Every index in the functions of the registry is a checked one. -/
theorem filling_idxOk : ∀ F, Filling F → F.idxOk = true := fun F h => by
  rcases h with h | hf
  case inr =>
    exact hf.idxOk (fun _ h => h.idx)
  rcases h with rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl |
    rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl |
    rfl | rfl | rfl | rfl | rfl | rfl | rfl | ⟨P, rfl⟩ | ⟨P, rfl⟩ | rfl | ⟨n, hn, rfl⟩ |
      ⟨K, rfl⟩ | ⟨K, rfl⟩ | ⟨K, rfl⟩ | ⟨n, hn, rfl⟩ | ⟨n, hn, rfl⟩ | rfl | rfl
  all_goals first
    | rfl
    | exact fixedRangeTm_idxOk n
    | decide
    | (unfold zipFn zipRClo; rfl)
    | exact whereBFn_idxOk
    | exact selectBFn_idxOk
    | (simp [Term.idxOk, zipWithG, zipClo, unfolds] <;> decide)

/--
**A program with only checked indexes, whose `unsafeSetLength` are all inside
the functions of the registry, never reads or writes outside an array.** A
closed, well-typed program, however long it runs, is never about to read or
write a cell outside an array, nor to set an array's length past what the
array holds.
-/
theorem filling_programs_never_outOfBounds {μ' : Store} {e e' : Term} {T : Ty}
    (hs : Steps [] e μ' e') (ht : HasType [] [] e T) (hi : e.idxOk = true)
    (hc : e.cutOk Filling = true) : ¬ Fault .outOfBounds μ' e' :=
  inBounds_run filling_closedTerms filling_keeps filling_inBounds hs storeOk_empty ht hc
    storeCutOk_empty (hs.idxOk hi storeIdxOk_empty).1

/--
The safe subset with the registry: every index is checked, and the only
`newArray`, `newPrim` and `unsafeSetLength` are inside the functions of
`Filling`.
-/
def Term.SafeWith (R : Term → Prop) (e : Term) : Prop := e.idxOk = true ∧ e.Ok R

/--
**A program of the safe subset with the registry is memory safe.** A closed,
well-typed program whose indexes are all checked, and whose only `newArray`,
`newPrim` and `unsafeSetLength` are inside the functions of `Filling`, however
long it runs, is a value, or takes another step, or Hobbes stops it with an
error. It never reads or writes outside an array and never reads what was not
written, which are the two ways the model has for a program to touch memory
that is not its own. (`safe_type_safety` is the same of a program that
allocates nothing unwritten at all.)
-/
theorem filling_safe_type_safety {μ' : Store} {e e' : Term} {T : Ty} (hs : Steps [] e μ' e')
    (ht : HasType [] [] e T) (hsafe : e.SafeWith Filling) :
    (Value e' ∨ (∃ μ'' e'', Step μ' e' μ'' e'') ∨ Fault .error μ' e') ∧
      ¬ Fault .outOfBounds μ' e' ∧ ¬ Fault .unwritten μ' e' := by
  have hb := filling_programs_never_outOfBounds hs ht hsafe.1 (Term.Ok.cutOk filling_cuts e hsafe.2)
  have hu := filling_programs_never_unwritten hs ht hsafe.2
  refine ⟨?_, hb, hu⟩
  rcases type_safety hs ht with hv | hstep | ⟨q, hq⟩
  · exact .inl hv
  · exact .inr (.inl hstep)
  · cases q with
    | error => exact .inr (.inr hq)
    | outOfBounds => exact (hb hq).elim
    | unwritten => exact (hu hq).elim

end HobbesCore
