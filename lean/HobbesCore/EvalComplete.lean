/-
The evaluator takes every step the calculus allows.

`step?_sound` (`Eval.lean`) says that a step the evaluator takes is a
`Step`. This file has the other direction: where a term has a `Step`, the
evaluator takes it, given calls enough to make the copy the step makes.
With `Step.det` that is the same step, and with `progress` a well-typed
term that the evaluator stops on is a value or at a `Fault`, or its copy
ran out of calls.
-/
import HobbesCore.Eval
import HobbesCore.Determinism
import HobbesCore.Soundness

namespace HobbesCore

theorem isValue_complete {v : Term} (hv : Value v) : v.isValue = true := by
  induction hv with
  | roll _ ih => simpa [Term.isValue] using ih
  | pack _ ih => simpa [Term.isValue] using ih
  | rtail _ ih => simpa [Term.isValue] using ih
  | _ => rfl

/-- A term that takes a step is not a value. -/
theorem Step.not_isValue {μ μ' : Store} {e e' : Term} (h : Step μ e μ' e') :
    e.isValue = false := by
  cases hv : e.isValue with
  | false => rfl
  | true => exact ((isValue_sound e hv).no_step h).elim

/--
**The copy is complete.** What `CopyAll` stores, `copyAll?` stores, once it
may go as many calls deep as the copy takes.
-/
theorem copyAll?_complete {μ μ' : Store} {ds ss rs : Cells} (h : CopyAll μ ds ss μ' rs) :
    ∃ n, ∀ m, n ≤ m → copyAll? m μ ds ss = some (μ', rs) := by
  induction h with
  | nil => exact ⟨1, fun m hm => by obtain ⟨k, rfl⟩ := Nat.exists_eq_add_of_le hm; simp [Nat.add_comm 1 k, copyAll?]⟩
  | unwritten _ ih =>
    obtain ⟨n, hn⟩ := ih
    refine ⟨n + 1, fun m hm => ?_⟩
    obtain ⟨k, rfl⟩ := Nat.exists_eq_add_of_le hm
    have e : n + 1 + k = (n + k) + 1 := by omega
    rw [e]
    simp [copyAll?, hn (n + k) (by omega), push]
  | shared hs _ ih =>
    obtain ⟨n, hn⟩ := ih
    refine ⟨n + 1, fun m hm => ?_⟩
    obtain ⟨k, rfl⟩ := Nat.exists_eq_add_of_le hm
    have e : n + 1 + k = (n + k) + 1 := by omega
    rw [e]
    cases hs with
    | arr ha => simp [copyAll?, ha, hn (n + k) (by omega), push]
    | _ => simp [copyAll?, hn (n + k) (by omega), push]
  | recNew hf hs _ _ ih1 ih2 =>
    obtain ⟨n1, hn1⟩ := ih1
    obtain ⟨n2, hn2⟩ := ih2
    refine ⟨n1 + n2 + 1, fun m hm => ?_⟩
    obtain ⟨k, rfl⟩ := Nat.exists_eq_add_of_le hm
    have e : n1 + n2 + 1 + k = (n1 + n2 + k) + 1 := by omega
    rw [e]
    have h1 := hn1 (n1 + n2 + k) (by omega)
    have h2 := hn2 (n1 + n2 + k) (by omega)
    have hrr := recRef?_complete hf
    cases hf with
    | loc =>
      simp only [List.drop_zero, viewLabels_zero] at h1 h2
      simp [copyAll?, copyRec, hs, h1, h2, push]
    | tail _ => simp [copyAll?, copyRec, hrr, hs, h1, h2, push]
  | recInto hf hd hs hc _ _ ih1 ih2 =>
    obtain ⟨n1, hn1⟩ := ih1
    obtain ⟨n2, hn2⟩ := ih2
    refine ⟨n1 + n2 + 1, fun m hm => ?_⟩
    obtain ⟨k, rfl⟩ := Nat.exists_eq_add_of_le hm
    have e : n1 + n2 + 1 + k = (n1 + n2 + k) + 1 := by omega
    rw [e]
    have h1 := hn1 (n1 + n2 + k) (by omega)
    have h2 := hn2 (n1 + n2 + k) (by omega)
    have hrr := recRef?_complete hf
    have hdr := recRef?_complete hd
    cases hf with
    | loc =>
      simp only [List.drop_zero] at h1 h2
      simp [copyAll?, copyRec, hdr, hs, hc, h1, h2, push]
    | tail _ => simp [copyAll?, copyRec, hrr, hdr, hs, hc, h1, h2, push]
  | farrNew hs _ _ ih1 ih2 =>
    obtain ⟨n1, hn1⟩ := ih1
    obtain ⟨n2, hn2⟩ := ih2
    refine ⟨n1 + n2 + 1, fun m hm => ?_⟩
    obtain ⟨k, rfl⟩ := Nat.exists_eq_add_of_le hm
    have e : n1 + n2 + 1 + k = (n1 + n2 + k) + 1 := by omega
    rw [e]
    simp [copyAll?, hs, hn1 (n1 + n2 + k) (by omega), hn2 (n1 + n2 + k) (by omega), push]
  | farrInto hs hc _ _ ih1 ih2 =>
    obtain ⟨n1, hn1⟩ := ih1
    obtain ⟨n2, hn2⟩ := ih2
    refine ⟨n1 + n2 + 1, fun m hm => ?_⟩
    obtain ⟨k, rfl⟩ := Nat.exists_eq_add_of_le hm
    have e : n1 + n2 + 1 + k = (n1 + n2 + k) + 1 := by omega
    rw [e]
    simp [copyAll?, hs, hc, hn1 (n1 + n2 + k) (by omega), hn2 (n1 + n2 + k) (by omega), push]
  | varNew hs _ _ ih1 ih2 =>
    obtain ⟨n1, hn1⟩ := ih1
    obtain ⟨n2, hn2⟩ := ih2
    refine ⟨n1 + n2 + 1, fun m hm => ?_⟩
    obtain ⟨k, rfl⟩ := Nat.exists_eq_add_of_le hm
    have e : n1 + n2 + 1 + k = (n1 + n2 + k) + 1 := by omega
    rw [e]
    simp [copyAll?, hs, hn1 (n1 + n2 + k) (by omega), hn2 (n1 + n2 + k) (by omega), push]
  | varInto hs hc _ _ ih1 ih2 =>
    obtain ⟨n1, hn1⟩ := ih1
    obtain ⟨n2, hn2⟩ := ih2
    refine ⟨n1 + n2 + 1, fun m hm => ?_⟩
    obtain ⟨k, rfl⟩ := Nat.exists_eq_add_of_le hm
    have e : n1 + n2 + 1 + k = (n1 + n2 + k) + 1 := by omega
    rw [e]
    simp [copyAll?, hs, hc, hn1 (n1 + n2 + k) (by omega), hn2 (n1 + n2 + k) (by omega), push]
  | varOver hs hc hne _ _ ih1 ih2 =>
    obtain ⟨n1, hn1⟩ := ih1
    obtain ⟨n2, hn2⟩ := ih2
    refine ⟨n1 + n2 + 1, fun m hm => ?_⟩
    obtain ⟨k, rfl⟩ := Nat.exists_eq_add_of_le hm
    have e : n1 + n2 + 1 + k = (n1 + n2 + k) + 1 := by omega
    rw [e]
    simp [copyAll?, hs, hc, hne, hn1 (n1 + n2 + k) (by omega), hn2 (n1 + n2 + k) (by omega), push]

/-- The evaluator whose copy may go `m` calls deep. -/
def stepIn (m : Nat) : Store → Term → Option (Store × Term) := stepWith (copyAll? m)

/--
**The evaluator is complete.** Where a term has a step, the evaluator takes
that step, once its copy may go as many calls deep as the step's copy takes.
-/
theorem stepIn_complete {μ μ' : Store} {e e' : Term} (h : Step μ e μ' e') :
    ∃ n, ∀ m, n ≤ m → stepIn m μ e = some (μ', e') := by
  unfold stepIn
  induction h with
  | op1Eval hc => exact ⟨0, fun m _ => by simp [stepWith, hc]⟩
  | op2Eval hc => exact ⟨0, fun m _ => by simp [stepWith, hc]⟩
  | iteTrue => exact ⟨0, fun m _ => by simp [stepWith]⟩
  | iteFalse => exact ⟨0, fun m _ => by simp [stepWith]⟩
  | beta hv => exact ⟨0, fun m _ => by simp [stepWith, isValue_complete hv, Term.isValue]⟩
  | betaFix hv => exact ⟨0, fun m _ => by simp [stepWith, isValue_complete hv, Term.isValue]⟩
  | letV hv => exact ⟨0, fun m _ => by simp [stepWith, isValue_complete hv]⟩
  | mkRecNil => exact ⟨0, fun m _ => by simp [stepWith]⟩
  | mkRecCons hv hf hr hc =>
    obtain ⟨n, hn⟩ := copyAll?_complete hc
    exact ⟨n, fun m hm => by
      simp [stepWith, isValue_complete hv, isValue_complete hf.value, recRef?_complete hf, hr,
        hn m hm]⟩
  | mkArgCons hv hf hr =>
    exact ⟨0, fun m _ => by
      simp [stepWith, isValue_complete hv, isValue_complete hf.value, recRef?_complete hf, hr]⟩
  | projRead hf hr hk hc =>
    exact ⟨0, fun m _ => by
      simp [stepWith, isValue_complete hf.value, recRef?_complete hf, hr, hk, hc]⟩
  | projWrite hv hf hr hk hd hc =>
    obtain ⟨n, hn⟩ := copyAll?_complete hc
    exact ⟨n, fun m hm => by
      simp [stepWith, isValue_complete hv, isValue_complete hf.value, recRef?_complete hf, hr, hk,
        hd, hn m hm]⟩
  | mkInj hv hc =>
    obtain ⟨n, hn⟩ := copyAll?_complete hc
    exact ⟨n, fun m hm => by simp [stepWith, isValue_complete hv, hn m hm]⟩
  | caseHere hp => exact ⟨0, fun m _ => by simp [stepWith, Term.isValue, hp]⟩
  | caseThere hp hne => exact ⟨0, fun m _ => by simp [stepWith, Term.isValue, hp, hne]⟩
  | mkNil => exact ⟨0, fun m _ => by simp [stepWith]⟩
  | mkCons hv hl hc hfull =>
    obtain ⟨n, hn⟩ := copyAll?_complete hc
    exact ⟨n, fun m hm => by
      simp [stepWith, isValue_complete hv, Term.isValue, hl, hfull, hn m hm]⟩
  | newArray h0 => exact ⟨0, fun m _ => by simp [stepWith, h0]⟩
  | newArrayZ h0 => exact ⟨0, fun m _ => by simp [stepWith, h0]⟩
  | cell hl h0 hc =>
    simp only [Int64.toNat_toInt] at hc
    exact ⟨0, fun m _ => by simp [stepWith, Term.isValue, hl, h0, hc]⟩
  | cellNew hl h0 hc =>
    simp only [Int64.toNat_toInt] at hc
    exact ⟨0, fun m _ => by simp [stepWith, Term.isValue, hl, h0, hc]⟩
  | read hl h0 hc =>
    simp only [Int64.toNat_toInt] at hc
    exact ⟨0, fun m _ => by simp [stepWith, Term.isValue, hl, h0, hc]⟩
  | length hl => exact ⟨0, fun m _ => by simp [stepWith, Term.isValue, hl]⟩
  | cut hl h0 hle =>
    simp only [Int64.toNat_toInt] at hle
    exact ⟨0, fun m _ => by simp [stepWith, Term.isValue, hl, h0, hle]⟩
  | write hv hl h0 hd hc =>
    simp only [Int64.toNat_toInt] at hd
    obtain ⟨n, hn⟩ := copyAll?_complete hc
    exact ⟨n, fun m hm => by simp [stepWith, isValue_complete hv, Term.isValue, hl, h0, hd, hn m hm]⟩
  | newFarray => exact ⟨0, fun m _ => by simp [stepWith]⟩
  | newFarrayZ => exact ⟨0, fun m _ => by simp [stepWith]⟩
  | newRecord => exact ⟨0, fun m _ => by simp [stepWith]⟩
  | fread hl h0 hc =>
    simp only [Int64.toNat_toInt] at hc
    exact ⟨0, fun m _ => by simp [stepWith, Term.isValue, hl, h0, hc]⟩
  | flength hl => exact ⟨0, fun m _ => by simp [stepWith, Term.isValue, hl]⟩
  | fwrite hv hl h0 hd hc =>
    simp only [Int64.toNat_toInt] at hd
    obtain ⟨n, hn⟩ := copyAll?_complete hc
    exact ⟨n, fun m hm => by simp [stepWith, isValue_complete hv, Term.isValue, hl, h0, hd, hn m hm]⟩
  | unrollRoll hv => exact ⟨0, fun m _ => by simp [stepWith, isValue_complete hv, Term.isValue]⟩
  | vliftV hv => exact ⟨0, fun m _ => by simp [stepWith, isValue_complete hv]⟩
  | unpackPack hv => exact ⟨0, fun m _ => by simp [stepWith, isValue_complete hv, Term.isValue]⟩
  | absurd _ ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, hn m hm, inside]⟩
  | roll _ ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, hn m hm, inside]⟩
  | rtail _ ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, hn m hm, inside]⟩
  | pack _ ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, hn m hm, inside]⟩
  | let_ hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, hs.not_isValue, hn m hm, inside]⟩
  | proj hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, hs.not_isValue, hn m hm, inside]⟩
  | inj hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, hs.not_isValue, hn m hm, inside]⟩
  | vcase hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, hs.not_isValue, hn m hm, inside]⟩
  | alen hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, hs.not_isValue, hn m hm, inside]⟩
  | flen hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, hs.not_isValue, hn m hm, inside]⟩
  | unroll hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, hs.not_isValue, hn m hm, inside]⟩
  | vlift hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, hs.not_isValue, hn m hm, inside]⟩
  | unpack hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, hs.not_isValue, hn m hm, inside]⟩
  | appL hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, hs.not_isValue, hn m hm, inside]⟩
  | recConsL hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, hs.not_isValue, hn m hm, inside]⟩
  | argConsL hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, hs.not_isValue, hn m hm, inside]⟩
  | rsetE hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, hs.not_isValue, hn m hm, inside]⟩
  | arrConsL hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, hs.not_isValue, hn m hm, inside]⟩
  | aidxL hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, hs.not_isValue, hn m hm, inside]⟩
  | acellL hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, hs.not_isValue, hn m hm, inside]⟩
  | asetA hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, hs.not_isValue, hn m hm, inside]⟩
  | acutA hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, hs.not_isValue, hn m hm, inside]⟩
  | fidxL hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, hs.not_isValue, hn m hm, inside]⟩
  | fsetA hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, hs.not_isValue, hn m hm, inside]⟩
  | appR hv hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, isValue_complete hv, hs.not_isValue, hn m hm, inside]⟩
  | recConsR hv hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, isValue_complete hv, hs.not_isValue, hn m hm, inside]⟩
  | argConsR hv hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, isValue_complete hv, hs.not_isValue, hn m hm, inside]⟩
  | rsetV hv hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, isValue_complete hv, hs.not_isValue, hn m hm, inside]⟩
  | arrConsR hv hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, isValue_complete hv, hs.not_isValue, hn m hm, inside]⟩
  | asetI hv hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, isValue_complete hv, hs.not_isValue, hn m hm, inside]⟩
  | fsetI hv hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, isValue_complete hv, hs.not_isValue, hn m hm, inside]⟩
  | asetV hva hvi hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by
      simp [stepWith, isValue_complete hva, isValue_complete hvi, hs.not_isValue, hn m hm, inside]⟩
  | fsetV hva hvi hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by
      simp [stepWith, isValue_complete hva, isValue_complete hvi, hs.not_isValue, hn m hm, inside]⟩
  | fcopy hl hr h0 h1 h2 =>
    simp only [Int64.toNat_toInt] at h1 h2
    exact ⟨0, fun m _ => by simp [stepWith, Term.isValue, hl, hr, h0, h1, h2]⟩
  | fcopyA hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, hs.not_isValue, hn m hm, inside]⟩
  | fcopyS hv hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by simp [stepWith, isValue_complete hv, hs.not_isValue, hn m hm, inside]⟩
  | fcopyN hva hvi hs ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n, fun m hm => by
      simp [stepWith, isValue_complete hva, isValue_complete hvi, hs.not_isValue, hn m hm, inside]⟩
  | op1 hs ih =>
    obtain ⟨n, hn⟩ := ih
    refine ⟨n, fun m hm => ?_⟩
    have hv := hs.not_isValue
    simp only [stepWith]
    split
    · simp [Term.isValue] at hv
    · simp [hn m hm, inside]
  | anew hs ih =>
    obtain ⟨n, hn⟩ := ih
    refine ⟨n, fun m hm => ?_⟩
    have hv := hs.not_isValue
    simp only [stepWith]
    split
    · simp [Term.isValue] at hv
    · simp [hn m hm, inside]
  | anewz hs ih =>
    obtain ⟨n, hn⟩ := ih
    refine ⟨n, fun m hm => ?_⟩
    have hv := hs.not_isValue
    simp only [stepWith]
    split
    · simp [Term.isValue] at hv
    · simp [hn m hm, inside]
  | op2L hs ih =>
    obtain ⟨n, hn⟩ := ih
    refine ⟨n, fun m hm => ?_⟩
    have hv := hs.not_isValue
    simp only [stepWith]
    split
    · simp [Term.isValue] at hv
    · simp [hv, hn m hm, inside]
  | op2R hva hs ih =>
    obtain ⟨n, hn⟩ := ih
    refine ⟨n, fun m hm => ?_⟩
    have hv := hs.not_isValue
    simp only [stepWith]
    split
    · simp [Term.isValue] at hv
    · simp [isValue_complete hva, hn m hm, inside]
  | ite hs ih =>
    obtain ⟨n, hn⟩ := ih
    refine ⟨n, fun m hm => ?_⟩
    have hv := hs.not_isValue
    simp only [stepWith]
    split
    · simp [Term.isValue] at hv
    · simp [Term.isValue] at hv
    · simp [hn m hm, inside]
  | aidxR hva hs ih =>
    obtain ⟨n, hn⟩ := ih
    refine ⟨n, fun m hm => ?_⟩
    have hv := hs.not_isValue
    simp only [stepWith]
    rw [if_pos (isValue_complete hva)]
    split
    · simp [Term.isValue] at hv
    · simp [hn m hm, inside]
  | acellR hva hs ih =>
    obtain ⟨n, hn⟩ := ih
    refine ⟨n, fun m hm => ?_⟩
    have hv := hs.not_isValue
    simp only [stepWith]
    rw [if_pos (isValue_complete hva)]
    split
    · simp [Term.isValue] at hv
    · simp [hn m hm, inside]
  | acutN hva hs ih =>
    obtain ⟨n, hn⟩ := ih
    refine ⟨n, fun m hm => ?_⟩
    have hv := hs.not_isValue
    simp only [stepWith]
    rw [if_pos (isValue_complete hva)]
    split
    · simp [Term.isValue] at hv
    · simp [hn m hm, inside]
  | fidxR hva hs ih =>
    obtain ⟨n, hn⟩ := ih
    refine ⟨n, fun m hm => ?_⟩
    have hv := hs.not_isValue
    simp only [stepWith]
    rw [if_pos (isValue_complete hva)]
    split
    · simp [Term.isValue] at hv
    · simp [hn m hm, inside]

/-- With `Step.det`: where a term has a step, any step the evaluator takes
with any copy that is sound is that step. -/
theorem step?_agrees {μ μ' : Store} {e e' : Term} {r : Store × Term} (h : Step μ e μ' e')
    (hr : step? μ e = some r) : r = (μ', e') := by
  obtain ⟨rfl, rfl⟩ := (step?_sound e μ r hr).det h
  rfl

/--
**Where the evaluator stops.** A closed, well-typed term that the evaluator
takes no step from, however deep its copy may go, is a value or is about to
do one of the things `Fault` lists: the evaluator does not stop short of
where the calculus does.
-/
theorem stops_value_or_fault {S : Ctx} {μ : Store} {e : Term} {T : Ty} (hok : StoreOk S μ)
    (ht : HasType S [] e T) (hstop : ∀ m, stepIn m μ e = none) : Value e ∨ ∃ f, Fault f μ e := by
  rcases progress hok ht with hv | ⟨μ', e', hs⟩ | hf
  · exact .inl hv
  · obtain ⟨n, hn⟩ := stepIn_complete hs
    have := hn n (Nat.le_refl n)
    rw [hstop n] at this
    cases this
  · exact .inr hf

end HobbesCore
