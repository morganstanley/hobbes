/-
What a term cannot reach does not matter to how it runs.

`Frame.lean` has that a term which names no marked address, in a store where
nothing outside the marked addresses names one, leaves the objects there as
they were. Here is the other half: such a term runs the same way whatever is
at the marked addresses. A step it takes in one store it takes in any store
that is the same outside them (`Step.sameOut`), and where it is about to fail
in one it is about to fail the same way in the other (`Fault.sameOut`).

So the objects at the marked addresses need not be written for the run to
read nothing that was not written: put a record with no members at each of
them, and the store is one where everything is written, of which
`HobbesCore/Programs.lean` has the theorem; the run in the store as it is
takes the same steps. That is `ok_runN_out` and `ok_call_out`: the theorems
`ok_runN` and `ok_call`, asking of the store only that what is outside the
marked addresses is written (`OkOut`).

This is what a function that fills a record, or a fixed-length array, a
member at a time needs where the code for a member's value is not its own:
the record is marked while that code runs, part written as it is.
-/
import HobbesCore.Programs

namespace HobbesCore

variable {R : Term → Prop} {T : Nat → Prop}

/-! ## Stores that are the same outside the marked addresses -/

/-- As long, and the same at every address that is not marked. -/
def SameOut (T : Nat → Prop) (μ ν : Store) : Prop :=
  μ.length = ν.length ∧ ∀ l, ¬ T l → nth? μ l = nth? ν l

theorem nth?_past {α : Type} : ∀ (xs : List α) (n : Nat), xs.length ≤ n → nth? xs n = none
  | [], _, _ => rfl
  | _ :: _, 0, h => absurd h (Nat.not_succ_le_zero _)
  | _ :: xs, n + 1, h => nth?_past xs n (Nat.le_of_succ_le_succ h)

theorem SameOut.get {μ ν : Store} {l : Nat} {o : Obj} (h : SameOut T μ ν) (hl : ¬ T l)
    (hx : nth? μ l = some o) : nth? ν l = some o := by
  rw [← h.2 l hl]; exact hx

theorem SameOut.append {μ ν : Store} (h : SameOut T μ ν) (o : Obj) :
    SameOut T (μ ++ [o]) (ν ++ [o]) := by
  refine ⟨by simp [h.1], fun l hl => ?_⟩
  by_cases hlt : l < μ.length
  · rw [nth?_append_lt _ _ hlt, nth?_append_lt _ _ (h.1 ▸ hlt)]
    exact h.2 l hl
  · obtain ⟨i, rfl⟩ : ∃ i, l = μ.length + i := ⟨l - μ.length, by omega⟩
    rw [nth?_append_right]
    rw [h.1, nth?_append_right]

theorem SameOut.setNth {μ ν : Store} (h : SameOut T μ ν) (l : Nat) (o : Obj) :
    SameOut T (setNth μ l o) (setNth ν l o) := by
  refine ⟨by rw [length_setNth, length_setNth, h.1], fun m hm => ?_⟩
  by_cases hml : m = l
  · subst hml
    by_cases hlt : m < μ.length
    · rw [nth?_setNth_eq _ _ _ hlt, nth?_setNth_eq _ _ _ (h.1 ▸ hlt)]
    · rw [nth?_past _ _ (by rw [length_setNth]; omega),
        nth?_past _ _ (by rw [length_setNth, ← h.1]; omega)]
  · rw [nth?_setNth_ne _ _ _ _ hml, nth?_setNth_ne _ _ _ _ hml]
    exact h.2 m hm

theorem SameOut.setCell {μ ν : Store} {l : Nat} (h : SameOut T μ ν) (hl : ¬ T l) (k : Nat)
    (c : Option Term) : SameOut T (setCell μ l k c) (setCell ν l k c) := by
  unfold HobbesCore.setCell
  rw [← h.2 l hl]
  cases nth? μ l with
  | none => exact h
  | some o => exact h.setNth l _

theorem Shared.sameOut {μ ν : Store} {v : Term} (h : Shared μ v) (hc : v.Clean T)
    (hν : SameOut T μ ν) : Shared ν v := by
  cases h with
  | lit => exact .lit
  | lam => exact .lam
  | fixfn => exact .fixfn
  | roll => exact .roll
  | pack => exact .pack
  | arr hl => exact .arr (hν.get hc hl)

/-- Storing values that name no marked address goes the same way in both. -/
theorem CopyAll.sameOut {μ μ' : Store} {ds ss rs : Cells} (h : CopyAll μ ds ss μ' rs) :
    Framed T μ → CellsClean T ds → CellsClean T ss → ∀ ν, SameOut T μ ν →
    ∃ ν', CopyAll ν ds ss ν' rs ∧ SameOut T μ' ν' := by
  induction h with
  | nil => exact fun _ _ _ ν hν => ⟨ν, .nil, hν⟩
  | unwritten _ ih =>
    intro hf hd hs ν hν
    obtain ⟨ν', h1, h2⟩ := ih hf hd.tail hs.tail ν hν
    exact ⟨ν', .unwritten h1, h2⟩
  | shared hsh _ ih =>
    intro hf hd hs ν hν
    obtain ⟨ν', h1, h2⟩ := ih hf hd.tail hs.tail ν hν
    exact ⟨ν', .shared (hsh.sameOut hs.head hν) h1, h2⟩
  | recNew hr hsrc hc1 _ ih1 ih2 =>
    intro hf hd hs ν hν
    have hsq := hr.clean hs.head
    have hsc := fun k => CellsClean.drop (hf.clean _ _ hsq hsrc : CellsClean T _) k
    obtain ⟨ν1, c1, s1⟩ := ih1 hf (.blank _) (hsc _) ν hν
    obtain ⟨f1, cc1, _⟩ := hc1.framed hf (.blank _) (hsc _)
    obtain ⟨f1', _, _⟩ := f1.append (o := .record _ _) cc1
    obtain ⟨ν2, c2, s2⟩ := ih2 f1' hd.tail hs.tail _ (s1.append _)
    refine ⟨ν2, ?_, s2⟩
    rw [s1.1]
    exact .recNew hr (hν.get hsq hsrc) c1 c2
  | recInto hr hrd hsrc hdst hc1 _ ih1 ih2 =>
    intro hf hd hs ν hν
    have hsq := hr.clean hs.head
    have hdq := hrd.clean hd.head
    have hdc : CellsClean T _ := hf.clean _ _ hdq hdst
    have hsc := fun k => CellsClean.drop (hf.clean _ _ hsq hsrc : CellsClean T _) k
    obtain ⟨ν1, c1, s1⟩ := ih1 hf (hdc.drop _) (hsc _) ν hν
    obtain ⟨f1, cc1, _⟩ := hc1.framed hf (hdc.drop _) (hsc _)
    obtain ⟨f1', _⟩ := f1.setNth (o := .record _ _) hdq (hdc.take_append _ cc1)
    obtain ⟨ν2, c2, s2⟩ := ih2 f1' hd.tail hs.tail _ (s1.setNth _ _)
    exact ⟨ν2, .recInto hr hrd (hν.get hsq hsrc) (hν.get hdq hdst) c1 c2, s2⟩
  | farrNew hsrc hc1 _ ih1 ih2 =>
    intro hf hd hs ν hν
    have hsc : CellsClean T _ := hf.clean _ _ hs.head hsrc
    obtain ⟨ν1, c1, s1⟩ := ih1 hf (.blank _) hsc ν hν
    obtain ⟨f1, cc1, _⟩ := hc1.framed hf (.blank _) hsc
    obtain ⟨f1', _, _⟩ := f1.append (o := .farray _) cc1
    obtain ⟨ν2, c2, s2⟩ := ih2 f1' hd.tail hs.tail _ (s1.append _)
    refine ⟨ν2, ?_, s2⟩
    rw [s1.1]
    exact .farrNew (hν.get hs.head hsrc) c1 c2
  | farrInto hsrc hdst hc1 _ ih1 ih2 =>
    intro hf hd hs ν hν
    have hsc : CellsClean T _ := hf.clean _ _ hs.head hsrc
    have hdc : CellsClean T _ := hf.clean _ _ hd.head hdst
    obtain ⟨ν1, c1, s1⟩ := ih1 hf hdc hsc ν hν
    obtain ⟨f1, cc1, _⟩ := hc1.framed hf hdc hsc
    obtain ⟨f1', _⟩ := f1.setNth (o := .farray _) hd.head cc1
    obtain ⟨ν2, c2, s2⟩ := ih2 f1' hd.tail hs.tail _ (s1.setNth _ _)
    exact ⟨ν2, .farrInto (hν.get hs.head hsrc) (hν.get hd.head hdst) c1 c2, s2⟩
  | varNew hsrc hc1 _ ih1 ih2 =>
    intro hf hd hs ν hν
    have hsc : CellsClean T [some _] := .cons_some (hf.clean _ _ hs.head hsrc) .nil
    obtain ⟨ν1, c1, s1⟩ := ih1 hf (.cons_none .nil) hsc ν hν
    obtain ⟨f1, cc1, _⟩ := hc1.framed hf (.cons_none .nil) hsc
    obtain ⟨f1', _, _⟩ := f1.append (o := .variant _ _) cc1.head
    obtain ⟨ν2, c2, s2⟩ := ih2 f1' hd.tail hs.tail _ (s1.append _)
    refine ⟨ν2, ?_, s2⟩
    rw [s1.1]
    exact .varNew (hν.get hs.head hsrc) c1 c2
  | varInto hsrc hdst hc1 _ ih1 ih2 =>
    intro hf hd hs ν hν
    have hsc : CellsClean T [some _] := .cons_some (hf.clean _ _ hs.head hsrc) .nil
    have hdc : CellsClean T [some _] := .cons_some (hf.clean _ _ hd.head hdst) .nil
    obtain ⟨ν1, c1, s1⟩ := ih1 hf hdc hsc ν hν
    obtain ⟨f1, cc1, _⟩ := hc1.framed hf hdc hsc
    obtain ⟨f1', _⟩ := f1.setNth (o := .variant _ _) hd.head cc1.head
    obtain ⟨ν2, c2, s2⟩ := ih2 f1' hd.tail hs.tail _ (s1.setNth _ _)
    exact ⟨ν2, .varInto (hν.get hs.head hsrc) (hν.get hd.head hdst) c1 c2, s2⟩
  | varOver hsrc hdst hne hc1 _ ih1 ih2 =>
    intro hf hd hs ν hν
    have hsc : CellsClean T [some _] := .cons_some (hf.clean _ _ hs.head hsrc) .nil
    obtain ⟨ν1, c1, s1⟩ := ih1 hf (.cons_none .nil) hsc ν hν
    obtain ⟨f1, cc1, _⟩ := hc1.framed hf (.cons_none .nil) hsc
    obtain ⟨f1', _, _⟩ := f1.append (o := .variant _ _) cc1.head
    obtain ⟨ν2, c2, s2⟩ := ih2 f1' hd.tail hs.tail _ (s1.append _)
    refine ⟨ν2, ?_, s2⟩
    rw [s1.1]
    exact .varOver (hν.get hs.head hsrc) (hν.get hd.head hdst) hne c1 c2

/--
A step of a term that names no marked address, in a store where no object
outside them names one, is a step of it in any store that is the same outside
them, and the two stores are the same outside them afterwards.
-/
theorem Step.sameOut {μ μ' : Store} {e e' : Term} (h : Step μ e μ' e') :
    e.Clean T → Framed T μ → ∀ ν, SameOut T μ ν → ∃ ν', Step ν e ν' e' ∧ SameOut T μ' ν' := by
  induction h with
  | op1Eval he => exact fun _ _ ν hν => ⟨ν, .op1Eval he, hν⟩
  | op2Eval he => exact fun _ _ ν hν => ⟨ν, .op2Eval he, hν⟩
  | iteTrue => exact fun _ _ ν hν => ⟨ν, .iteTrue, hν⟩
  | iteFalse => exact fun _ _ ν hν => ⟨ν, .iteFalse, hν⟩
  | beta hv => exact fun _ _ ν hν => ⟨ν, .beta hv, hν⟩
  | betaFix hv => exact fun _ _ ν hν => ⟨ν, .betaFix hv, hν⟩
  | letV hv => exact fun _ _ ν hν => ⟨ν, .letV hv, hν⟩
  | mkRecNil =>
    intro _ _ ν hν
    refine ⟨_, ?_, hν.append _⟩
    rw [hν.1]; exact .mkRecNil
  | mkRecCons hv hrr hr hcopy =>
    intro hc hf ν hν
    have hrq := hrr.clean hc.2
    obtain ⟨ν1, c1, s1⟩ := hcopy.sameOut hf (CellsClean.blank _).cons_none
      (.cons_some hc.1 ((hf.clean _ _ hrq hr : CellsClean T _).drop _)) ν hν
    refine ⟨_, ?_, s1.append _⟩
    rw [s1.1]; exact .mkRecCons hv hrr (hν.get hrq hr) c1
  | mkArgCons hv hrr hr =>
    intro hc hf ν hν
    refine ⟨_, ?_, hν.append _⟩
    rw [hν.1]; exact .mkArgCons hv hrr (hν.get (hrr.clean hc.2) hr)
  | projRead hrr hr hi hk =>
    exact fun hc _ ν hν => ⟨ν, .projRead hrr (hν.get (hrr.clean hc) hr) hi hk, hν⟩
  | projWrite hv hrr hr hi hd hcopy =>
    intro hc hf ν hν
    have hrq := hrr.clean hc.1
    obtain ⟨ν1, c1, s1⟩ := hcopy.sameOut hf
      ((hf.clean _ _ hrq hr : CellsClean T _).cell hd) (.cons_some hc.2 .nil) ν hν
    exact ⟨_, .projWrite hv hrr (hν.get hrq hr) hi hd c1, s1.setCell hrq _ _⟩
  | mkInj hv hcopy =>
    intro hc hf ν hν
    obtain ⟨ν1, c1, s1⟩ := hcopy.sameOut hf (.cons_none .nil) (.cons_some hc .nil) ν hν
    refine ⟨_, ?_, s1.append _⟩
    rw [s1.1]; exact .mkInj hv c1
  | caseHere hp => exact fun hc _ ν hν => ⟨ν, .caseHere (hν.get hc.1 hp), hν⟩
  | caseThere hp hne => exact fun hc _ ν hν => ⟨ν, .caseThere (hν.get hc.1 hp) hne, hν⟩
  | mkNil =>
    intro _ _ ν hν
    refine ⟨_, ?_, hν.append _⟩
    rw [hν.1]; exact .mkNil
  | mkCons hv hl hcopy hlen =>
    intro hc hf ν hν
    obtain ⟨ν1, c1, s1⟩ := hcopy.sameOut hf (CellsClean.blank _).cons_none
      (.cons_some hc.1 (hf.clean _ _ hc.2 hl)) ν hν
    refine ⟨_, ?_, s1.append _⟩
    rw [s1.1]; exact .mkCons hv (hν.get hc.2 hl) c1 hlen
  | newArray h0 =>
    intro _ _ ν hν
    refine ⟨_, ?_, hν.append _⟩
    rw [hν.1]; exact .newArray h0
  | newArrayZ h0 =>
    intro _ _ ν hν
    refine ⟨_, ?_, hν.append _⟩
    rw [hν.1]; exact .newArrayZ h0
  | cell hl h0 hk => exact fun hc _ ν hν => ⟨ν, .cell (hν.get hc.1 hl) h0 hk, hν⟩
  | @cellNew k ls l cs n hl h0 hk =>
    intro hc _ ν hν
    refine ⟨setCell (ν ++ [.record ls (List.replicate ls.length none)]) l n.toInt.toNat
      (some (.loc ν.length)), ?_, ?_⟩
    · rw [hν.1]; exact .cellNew (hν.get hc.1 hl) h0 hk
    · rw [hν.1]; exact (hν.append _).setCell hc.1 _ _
  | read hl h0 hk => exact fun hc _ ν hν => ⟨ν, .read (hν.get hc.1 hl) h0 hk, hν⟩
  | length hl => exact fun hc _ ν hν => ⟨ν, .length (hν.get hc hl), hν⟩
  | write hv hl h0 hd hcopy =>
    intro hc hf ν hν
    obtain ⟨ν1, c1, s1⟩ := hcopy.sameOut hf
      ((hf.clean _ _ hc.1 hl : CellsClean T _).cell hd) (.cons_some hc.2.2 .nil) ν hν
    exact ⟨_, .write hv (hν.get hc.1 hl) h0 hd c1, s1.setCell hc.1 _ _⟩
  | cut hl h0 hle =>
    exact fun hc _ ν hν => ⟨_, .cut (hν.get hc.1 hl) h0 hle, hν.setNth _ _⟩
  | newFarray =>
    intro _ _ ν hν
    refine ⟨_, ?_, hν.append _⟩
    rw [hν.1]; exact .newFarray
  | newFarrayZ =>
    intro _ _ ν hν
    refine ⟨_, ?_, hν.append _⟩
    rw [hν.1]; exact .newFarrayZ
  | newRecord =>
    intro _ _ ν hν
    refine ⟨_, ?_, hν.append _⟩
    rw [hν.1]; exact .newRecord
  | fread hl h0 hk => exact fun hc _ ν hν => ⟨ν, .fread (hν.get hc.1 hl) h0 hk, hν⟩
  | flength hl => exact fun hc _ ν hν => ⟨ν, .flength (hν.get hc hl), hν⟩
  | fwrite hv hl h0 hd hcopy =>
    intro hc hf ν hν
    obtain ⟨ν1, c1, s1⟩ := hcopy.sameOut hf
      ((hf.clean _ _ hc.1 hl : CellsClean T _).cell hd) (.cons_some hc.2.2 .nil) ν hν
    exact ⟨_, .fwrite hv (hν.get hc.1 hl) h0 hd c1, s1.setCell hc.1 _ _⟩
  | unrollRoll hv => exact fun _ _ ν hν => ⟨ν, .unrollRoll hv, hν⟩
  | vliftV hv => exact fun _ _ ν hν => ⟨ν, .vliftV hv, hν⟩
  | unpackPack hv => exact fun _ _ ν hν => ⟨ν, .unpackPack hv, hν⟩
  | op1 _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc hf ν hν
    exact ⟨ν', .op1 h1, h2⟩
  | op2L _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.1 hf ν hν
    exact ⟨ν', .op2L h1, h2⟩
  | op2R v1 _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.2 hf ν hν
    exact ⟨ν', .op2R v1 h1, h2⟩
  | ite _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.1 hf ν hν
    exact ⟨ν', .ite h1, h2⟩
  | appL _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.1 hf ν hν
    exact ⟨ν', .appL h1, h2⟩
  | appR v1 _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.2 hf ν hν
    exact ⟨ν', .appR v1 h1, h2⟩
  | let_ _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.1 hf ν hν
    exact ⟨ν', .let_ h1, h2⟩
  | recConsL _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.1 hf ν hν
    exact ⟨ν', .recConsL h1, h2⟩
  | recConsR v1 _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.2 hf ν hν
    exact ⟨ν', .recConsR v1 h1, h2⟩
  | argConsL _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.1 hf ν hν
    exact ⟨ν', .argConsL h1, h2⟩
  | argConsR v1 _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.2 hf ν hν
    exact ⟨ν', .argConsR v1 h1, h2⟩
  | proj _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc hf ν hν
    exact ⟨ν', .proj h1, h2⟩
  | rsetE _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.1 hf ν hν
    exact ⟨ν', .rsetE h1, h2⟩
  | rsetV v1 _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.2 hf ν hν
    exact ⟨ν', .rsetV v1 h1, h2⟩
  | inj _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc hf ν hν
    exact ⟨ν', .inj h1, h2⟩
  | vcase _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.1 hf ν hν
    exact ⟨ν', .vcase h1, h2⟩
  | absurd _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc hf ν hν
    exact ⟨ν', .absurd h1, h2⟩
  | arrConsL _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.1 hf ν hν
    exact ⟨ν', .arrConsL h1, h2⟩
  | arrConsR v1 _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.2 hf ν hν
    exact ⟨ν', .arrConsR v1 h1, h2⟩
  | aidxL _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.1 hf ν hν
    exact ⟨ν', .aidxL h1, h2⟩
  | aidxR v1 _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.2 hf ν hν
    exact ⟨ν', .aidxR v1 h1, h2⟩
  | alen _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc hf ν hν
    exact ⟨ν', .alen h1, h2⟩
  | anew _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc hf ν hν
    exact ⟨ν', .anew h1, h2⟩
  | anewz _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc hf ν hν
    exact ⟨ν', .anewz h1, h2⟩
  | acellL _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.1 hf ν hν
    exact ⟨ν', .acellL h1, h2⟩
  | acellR v1 _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.2 hf ν hν
    exact ⟨ν', .acellR v1 h1, h2⟩
  | asetA _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.1 hf ν hν
    exact ⟨ν', .asetA h1, h2⟩
  | asetI v1 _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.2.1 hf ν hν
    exact ⟨ν', .asetI v1 h1, h2⟩
  | asetV v1 v2 _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.2.2 hf ν hν
    exact ⟨ν', .asetV v1 v2 h1, h2⟩
  | acutA _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.1 hf ν hν
    exact ⟨ν', .acutA h1, h2⟩
  | acutN v1 _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.2 hf ν hν
    exact ⟨ν', .acutN v1 h1, h2⟩
  | fidxL _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.1 hf ν hν
    exact ⟨ν', .fidxL h1, h2⟩
  | fidxR v1 _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.2 hf ν hν
    exact ⟨ν', .fidxR v1 h1, h2⟩
  | flen _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc hf ν hν
    exact ⟨ν', .flen h1, h2⟩
  | fsetA _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.1 hf ν hν
    exact ⟨ν', .fsetA h1, h2⟩
  | fsetI v1 _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.2.1 hf ν hν
    exact ⟨ν', .fsetI v1 h1, h2⟩
  | fsetV v1 v2 _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.2.2 hf ν hν
    exact ⟨ν', .fsetV v1 v2 h1, h2⟩
  | fcopy hl hr h0 h1 h2 =>
    exact fun hc _ ν hν => ⟨ν, .fcopy (hν.get hc.1 hl) (hν.get hc.2.1 hr) h0 h1 h2, hν⟩
  | fcopyA _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.1 hf ν hν
    exact ⟨ν', .fcopyA h1, h2⟩
  | fcopyS v1 _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.2.1 hf ν hν
    exact ⟨ν', .fcopyS v1 h1, h2⟩
  | fcopyN v1 v2 _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.2.2 hf ν hν
    exact ⟨ν', .fcopyN v1 v2 h1, h2⟩
  | roll _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc hf ν hν
    exact ⟨ν', .roll h1, h2⟩
  | unroll _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc hf ν hν
    exact ⟨ν', .unroll h1, h2⟩
  | vlift _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc hf ν hν
    exact ⟨ν', .vlift h1, h2⟩
  | rtail _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc hf ν hν
    exact ⟨ν', .rtail h1, h2⟩
  | pack _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc hf ν hν
    exact ⟨ν', .pack h1, h2⟩
  | unpack _ ih =>
    intro hc hf ν hν
    obtain ⟨ν', h1, h2⟩ := ih hc.1 hf ν hν
    exact ⟨ν', .unpack h1, h2⟩

/-- The same of a run. -/
theorem StepsN.sameOut {k : Nat} {μ μ' : Store} {e e' : Term} (h : StepsN k μ e μ' e') :
    e.Clean T → Framed T μ → ∀ ν, SameOut T μ ν →
    ∃ ν', StepsN k ν e ν' e' ∧ SameOut T μ' ν' := by
  induction h with
  | refl => exact fun _ _ ν hν => ⟨ν, .refl, hν⟩
  | step hs _ ih =>
    intro hc hf ν hν
    obtain ⟨ν1, h1, s1⟩ := hs.sameOut hc hf ν hν
    obtain ⟨c1, f1, _⟩ := hs.framed hc hf
    obtain ⟨ν2, h2, s2⟩ := ih c1 f1 ν1 s1
    exact ⟨ν2, .step h1 h2, s2⟩

/--
Where a term that names no marked address is about to fail, it is about to
fail the same way in any store that is the same outside them.
-/
theorem Fault.sameOut {q : FaultKind} {μ : Store} {e : Term} (h : Fault q μ e) :
    e.Clean T → ∀ ν, SameOut T μ ν → Fault q ν e := by
  induction h with
  | readIndex hl hn => exact fun hc ν hν => .readIndex (hν.get hc.1 hl) hn
  | readUnwritten hl h0 hk => exact fun hc ν hν => .readUnwritten (hν.get hc.1 hl) h0 hk
  | writeIndex hv hl hn => exact fun hc ν hν => .writeIndex hv (hν.get hc.1 hl) hn
  | cutLength hl hn => exact fun hc ν hν => .cutLength (hν.get hc.1 hl) hn
  | freadIndex hl hn => exact fun hc ν hν => .freadIndex (hν.get hc.1 hl) hn
  | freadUnwritten hl h0 hk => exact fun hc ν hν => .freadUnwritten (hν.get hc.1 hl) h0 hk
  | fwriteIndex hv hl hn => exact fun hc ν hν => .fwriteIndex hv (hν.get hc.1 hl) hn
  | fcopyCount hl hr hn =>
    exact fun hc ν hν => .fcopyCount (hν.get hc.1 hl) (hν.get hc.2.1 hr) hn
  | projUnwritten hrr hl hi hk =>
    exact fun hc ν hν => .projUnwritten hrr (hν.get (hrr.clean hc) hl) hi hk
  | newNegative hn => exact fun _ _ _ => .newNegative hn
  | newNegativeZ hn => exact fun _ _ _ => .newNegativeZ hn
  | cellIndex hl hn => exact fun hc ν hν => .cellIndex (hν.get hc.1 hl) hn
  | consFull hv hl hn => exact fun hc ν hν => .consFull hv (hν.get hc.2 hl) hn
  | op2Undefined he => exact fun _ _ _ => .op2Undefined he
  | op1 _ ih => exact fun hc ν hν => .op1 (ih hc ν hν)
  | op2L _ ih => exact fun hc ν hν => .op2L (ih hc.1 ν hν)
  | op2R v1 _ ih => exact fun hc ν hν => .op2R v1 (ih hc.2 ν hν)
  | ite _ ih => exact fun hc ν hν => .ite (ih hc.1 ν hν)
  | appL _ ih => exact fun hc ν hν => .appL (ih hc.1 ν hν)
  | appR v1 _ ih => exact fun hc ν hν => .appR v1 (ih hc.2 ν hν)
  | let_ _ ih => exact fun hc ν hν => .let_ (ih hc.1 ν hν)
  | recConsL _ ih => exact fun hc ν hν => .recConsL (ih hc.1 ν hν)
  | recConsR v1 _ ih => exact fun hc ν hν => .recConsR v1 (ih hc.2 ν hν)
  | argConsL _ ih => exact fun hc ν hν => .argConsL (ih hc.1 ν hν)
  | argConsR v1 _ ih => exact fun hc ν hν => .argConsR v1 (ih hc.2 ν hν)
  | proj _ ih => exact fun hc ν hν => .proj (ih hc ν hν)
  | rsetE _ ih => exact fun hc ν hν => .rsetE (ih hc.1 ν hν)
  | rsetV v1 _ ih => exact fun hc ν hν => .rsetV v1 (ih hc.2 ν hν)
  | inj _ ih => exact fun hc ν hν => .inj (ih hc ν hν)
  | vcase _ ih => exact fun hc ν hν => .vcase (ih hc.1 ν hν)
  | absurd _ ih => exact fun hc ν hν => .absurd (ih hc ν hν)
  | arrConsL _ ih => exact fun hc ν hν => .arrConsL (ih hc.1 ν hν)
  | arrConsR v1 _ ih => exact fun hc ν hν => .arrConsR v1 (ih hc.2 ν hν)
  | aidxL _ ih => exact fun hc ν hν => .aidxL (ih hc.1 ν hν)
  | aidxR v1 _ ih => exact fun hc ν hν => .aidxR v1 (ih hc.2 ν hν)
  | alen _ ih => exact fun hc ν hν => .alen (ih hc ν hν)
  | anew _ ih => exact fun hc ν hν => .anew (ih hc ν hν)
  | anewz _ ih => exact fun hc ν hν => .anewz (ih hc ν hν)
  | acellL _ ih => exact fun hc ν hν => .acellL (ih hc.1 ν hν)
  | acellR v1 _ ih => exact fun hc ν hν => .acellR v1 (ih hc.2 ν hν)
  | asetA _ ih => exact fun hc ν hν => .asetA (ih hc.1 ν hν)
  | asetI v1 _ ih => exact fun hc ν hν => .asetI v1 (ih hc.2.1 ν hν)
  | asetV v1 v2 _ ih => exact fun hc ν hν => .asetV v1 v2 (ih hc.2.2 ν hν)
  | acutA _ ih => exact fun hc ν hν => .acutA (ih hc.1 ν hν)
  | acutN v1 _ ih => exact fun hc ν hν => .acutN v1 (ih hc.2 ν hν)
  | fidxL _ ih => exact fun hc ν hν => .fidxL (ih hc.1 ν hν)
  | fidxR v1 _ ih => exact fun hc ν hν => .fidxR v1 (ih hc.2 ν hν)
  | flen _ ih => exact fun hc ν hν => .flen (ih hc ν hν)
  | fsetA _ ih => exact fun hc ν hν => .fsetA (ih hc.1 ν hν)
  | fsetI v1 _ ih => exact fun hc ν hν => .fsetI v1 (ih hc.2.1 ν hν)
  | fsetV v1 v2 _ ih => exact fun hc ν hν => .fsetV v1 v2 (ih hc.2.2 ν hν)
  | fcopyA _ ih => exact fun hc ν hν => .fcopyA (ih hc.1 ν hν)
  | fcopyS v1 _ ih => exact fun hc ν hν => .fcopyS v1 (ih hc.2.1 ν hν)
  | fcopyN v1 v2 _ ih => exact fun hc ν hν => .fcopyN v1 v2 (ih hc.2.2 ν hν)
  | roll _ ih => exact fun hc ν hν => .roll (ih hc ν hν)
  | unroll _ ih => exact fun hc ν hν => .unroll (ih hc ν hν)
  | vlift _ ih => exact fun hc ν hν => .vlift (ih hc ν hν)
  | rtail _ ih => exact fun hc ν hν => .rtail (ih hc ν hν)
  | pack _ ih => exact fun hc ν hν => .pack (ih hc ν hν)
  | unpack _ ih => exact fun hc ν hν => .unpack (ih hc.1 ν hν)

/-! ## A store with the marked addresses written over -/

theorem exists_mask {α : Type} (T : Nat → Prop) (d : α) : ∀ (xs : List α) (i : Nat),
    ∃ ys : List α, ys.length = xs.length ∧ (∀ l, ¬ T (i + l) → nth? ys l = nth? xs l) ∧
      ∀ l, T (i + l) → l < xs.length → nth? ys l = some d
  | [], _ => ⟨[], rfl, fun _ _ => rfl, fun _ _ h => absurd h (Nat.not_lt_zero _)⟩
  | x :: xs, i => by
    obtain ⟨ys, h1, h2, h3⟩ := exists_mask T d xs (i + 1)
    have e : ∀ l, i + 1 + l = i + (l + 1) := fun l => by omega
    by_cases h0 : T i
    · refine ⟨d :: ys, by simp [h1], fun l hl => ?_, fun l hl hlt => ?_⟩
      · cases l with
        | zero => exact (hl h0).elim
        | succ l => exact h2 l (by rw [e]; exact hl)
      · cases l with
        | zero => rfl
        | succ l => exact h3 l (by rw [e]; exact hl) (Nat.lt_of_succ_lt_succ hlt)
    · refine ⟨x :: ys, by simp [h1], fun l hl => ?_, fun l hl hlt => ?_⟩
      · cases l with
        | zero => rfl
        | succ l => exact h2 l (by rw [e]; exact hl)
      · cases l with
        | zero => exact (h0 hl).elim
        | succ l => exact h3 l (by rw [e]; exact hl) (Nat.lt_of_succ_lt_succ hlt)

/-- A list with `d` at each marked position, and as it was at the others. -/
theorem exists_masked {α : Type} (T : Nat → Prop) (d : α) (xs : List α) :
    ∃ ys : List α, ys.length = xs.length ∧ (∀ l, ¬ T l → nth? ys l = nth? xs l) ∧
      ∀ l, T l → l < xs.length → nth? ys l = some d := by
  obtain ⟨ys, h1, h2, h3⟩ := exists_mask T d xs 0
  exact ⟨ys, h1, fun l hl => h2 l (by rw [Nat.zero_add]; exact hl),
    fun l hl => h3 l (by rw [Nat.zero_add]; exact hl)⟩

theorem lookup_shiftCtx_eq : ∀ (S : Ctx) (l : Nat), lookup (shiftCtx S) l = (lookup S l).map Ty.shift
  | [], _ => rfl
  | _ :: _, 0 => rfl
  | _ :: S, l + 1 => lookup_shiftCtx_eq S l

/--
A term that names no marked address has its type whatever the store typing
says of the marked addresses.
-/
theorem HasType.retype {S Γ : Ctx} {e : Term} {A : Ty} (h : HasType S Γ e A) :
    ∀ {S' : Ctx}, e.Clean T → (∀ l, ¬ T l → lookup S' l = lookup S l) → HasType S' Γ e A := by
  induction h with
  | var hx => intro S' _ _; exact .var hx
  | lit => intro S' _ _; exact .lit
  | op1 hs _ ih => intro S' hc hS; exact .op1 hs (ih hc hS)
  | op2 hs _ _ iha ihb => intro S' hc hS; exact .op2 hs (iha hc.1 hS) (ihb hc.2 hS)
  | ite _ _ _ ihc iht ihe =>
    intro S' hc hS; exact .ite (ihc hc.1 hS) (iht hc.2.1 hS) (ihe hc.2.2 hS)
  | lam _ ih => intro S' hc hS; exact .lam (ih hc hS)
  | fixfn _ ih => intro S' hc hS; exact .fixfn (ih hc hS)
  | app _ _ ihf iha => intro S' hc hS; exact .app (ihf hc.1 hS) (iha hc.2 hS)
  | let_ _ _ ihe ihb => intro S' hc hS; exact .let_ (ihe hc.1 hS) (ihb hc.2 hS)
  | recNil => intro S' _ _; exact .recNil
  | recCons _ _ ihe ihr => intro S' hc hS; exact .recCons (ihe hc.1 hS) (ihr hc.2 hS)
  | argCons _ _ ihe ihr => intro S' hc hS; exact .argCons (ihe hc.1 hS) (ihr hc.2 hS)
  | proj _ hf ih => intro S' hc hS; exact .proj (ih hc hS) hf
  | rset _ hf _ ihe ihv => intro S' hc hS; exact .rset (ihe hc.1 hS) hf (ihv hc.2 hS)
  | inj _ hf ih => intro S' hc hS; exact .inj (ih hc hS) hf
  | vcase _ _ _ ihe ihb ihr =>
    intro S' hc hS; exact .vcase (ihe hc.1 hS) (ihb hc.2.1 hS) (ihr hc.2.2 hS)
  | absurd _ ih => intro S' hc hS; exact .absurd (ih hc hS)
  | arrNil => intro S' _ _; exact .arrNil
  | arrCons _ _ ihe iha => intro S' hc hS; exact .arrCons (ihe hc.1 hS) (iha hc.2 hS)
  | aidx _ _ iha ihi => intro S' hc hS; exact .aidx (iha hc.1 hS) (ihi hc.2 hS)
  | fidx _ _ iha ihi => intro S' hc hS; exact .fidx (iha hc.1 hS) (ihi hc.2 hS)
  | alen _ ih => intro S' hc hS; exact .alen (ih hc hS)
  | flen _ ih => intro S' hc hS; exact .flen (ih hc hS)
  | anew _ ih => intro S' hc hS; exact .anew (ih hc hS)
  | anewz _ ih => intro S' hc hS; exact .anewz (ih hc hS)
  | acell hr hl _ _ iha ihi => intro S' hc hS; exact .acell hr hl (iha hc.1 hS) (ihi hc.2 hS)
  | fnew => intro S' _ _; exact .fnew
  | fnewz => intro S' _ _; exact .fnewz
  | rnew hr hl => intro S' _ _; exact .rnew hr hl
  | aset _ _ _ iha ihi ihv =>
    intro S' hc hS; exact .aset (iha hc.1 hS) (ihi hc.2.1 hS) (ihv hc.2.2 hS)
  | acut _ _ iha ihn => intro S' hc hS; exact .acut (iha hc.1 hS) (ihn hc.2 hS)
  | fset _ _ _ iha ihi ihv =>
    intro S' hc hS; exact .fset (iha hc.1 hS) (ihi hc.2.1 hS) (ihv hc.2.2 hS)
  | fcopy _ _ _ iha ihs ihn =>
    intro S' hc hS; exact .fcopy (iha hc.1 hS) (ihs hc.2.1 hS) (ihn hc.2.2 hS)
  | locArr hl => intro S' hc hS; exact .locArr ((hS _ hc).trans hl)
  | locFarr hl => intro S' hc hS; exact .locFarr ((hS _ hc).trans hl)
  | locRec hl => intro S' hc hS; exact .locRec ((hS _ hc).trans hl)
  | locVar hl hf => intro S' hc hS; exact .locVar ((hS _ hc).trans hl) hf
  | roll _ ih => intro S' hc hS; exact .roll (ih hc hS)
  | unroll _ ih => intro S' hc hS; exact .unroll (ih hc hS)
  | vlift hr _ ih => intro S' hc hS; exact .vlift hr (ih hc hS)
  | rtail hr _ ih => intro S' hc hS; exact .rtail hr (ih hc hS)
  | pack _ ih => intro S' hc hS; exact .pack (ih hc hS)
  | unpack _ _ ihe ihb =>
    intro S' hc hS
    exact .unpack (ihe hc.1 hS) (ihb hc.2 (fun l hl => by
      rw [lookup_shiftCtx_eq, lookup_shiftCtx_eq, hS l hl]))

theorem CellsOk.retype {S S' : Ctx} {cs : Cells} {Ts : List Ty} (h : CellsOk S cs Ts)
    (hc : CellsClean T cs) (hS : ∀ l, ¬ T l → lookup S' l = lookup S l) : CellsOk S' cs Ts := by
  induction h with
  | nil => exact .nil
  | unwritten _ ih => exact .unwritten (ih hc.tail)
  | written hv ht _ ih => exact .written hv (ht.retype hc.head hS) (ih hc.tail)

theorem ObjOk.retype {S S' : Ctx} {o : Obj} {A : Ty} (h : ObjOk S o A) (hc : o.Clean T)
    (hS : ∀ l, ¬ T l → lookup S' l = lookup S l) : ObjOk S' o A := by
  cases h with
  | array h hl => exact .array (h.retype hc hS) hl
  | farray hn h => exact .farray hn (h.retype hc hS)
  | record hl h => exact .record hl (h.retype hc hS)
  | variant hv ht => exact .variant hv (ht.retype hc hS)

/--
A store that has its types, with nothing outside the marked addresses naming
one: there is a store that is the same outside them, has its types, and has a
record with no members at each of them.
-/
theorem masked_ok {S : Ctx} {μ : Store} (hok : StoreOk S μ) (hfr : Framed T μ) :
    ∃ (ν : Store) (S' : Ctx), SameOut T μ ν ∧ StoreOk S' ν ∧
      (∀ l, ¬ T l → lookup S' l = lookup S l) ∧
      ∀ l o, T l → nth? ν l = some o → o = .record [] [] := by
  obtain ⟨ν, hν1, hν2, hν3⟩ := exists_masked T (Obj.record [] []) μ
  obtain ⟨S', hS1, hS2, hS3⟩ := exists_masked T (Ty.record .rowNil) S
  have hS : ∀ l, ¬ T l → lookup S' l = lookup S l := fun l hl => by
    rw [lookup_eq_nth?, lookup_eq_nth?]; exact hS2 l hl
  have hrec : ∀ l o, T l → nth? ν l = some o → o = .record [] [] := by
    intro l o hT hl
    have hlt : l < μ.length := hν1 ▸ nth?_lt _ _ _ hl
    rw [hν3 l hT hlt] at hl
    exact (Option.some.inj hl).symm
  refine ⟨ν, S', ⟨hν1.symm, fun l hl => (hν2 l hl).symm⟩, ⟨by rw [hν1, hS1, hok.1], ?_⟩, hS, hrec⟩
  intro l o A hl hA
  by_cases hT : T l
  · have ho := hrec l o hT hl
    subst ho
    have hlt : l < S.length := hS1 ▸ lookup_lt hA
    rw [lookup_eq_nth?, hS3 l hT hlt] at hA
    cases hA
    exact .record rfl .nil
  · rw [hν2 l hT] at hl
    rw [hS l hT] at hA
    exact (hok.2 l o A hl hA).retype (hfr.clean l o hT hl) hS

/-! ## A run from a store that is written outside the marked addresses -/

/--
Every object outside the marked addresses is written. Nothing is said of the
objects at them: a record or an array there can have members that are not
written.
-/
def OkOut (R : Term → Prop) (T : Nat → Prop) (μ : Store) : Prop :=
  ∀ (l : Nat) (o : Obj), ¬ T l → nth? μ l = some o → o.ok R

theorem SoundM.okOut {μ : Store} (hμ : SoundM R T μ) : OkOut R T μ :=
  fun _ _ hT hl => hμ.ok_of hl hT

theorem OkOut.mono {T' : Nat → Prop} {μ : Store} (hμ : OkOut R T μ) (h : ∀ l, T l → T' l) :
    OkOut R T' μ := fun l o hT hl => hμ l o (fun ht => hT (h l ht)) hl

theorem OkOut.alloc {μ : Store} {o : Obj} (hμ : OkOut R T μ) (ho : o.ok R) :
    OkOut R T (μ ++ [o]) := by
  intro l o' hT hl
  rcases nth?_append_cases μ o l o' hl with h | ⟨_, rfl⟩
  · exact hμ l o' hT h
  · exact ho

/-- An object added at an address that is marked, written or not. -/
theorem OkOut.allocMarked {μ : Store} {o : Obj} (hμ : OkOut R T μ) (hT : T μ.length) :
    OkOut R T (μ ++ [o]) := by
  intro l o' hT' hl
  rcases nth?_append_cases μ o l o' hl with h | ⟨rfl, _⟩
  · exact hμ l o' hT' h
  · exact (hT' hT).elim

theorem OkOut.set {μ : Store} {l : Nat} {o : Obj} (hμ : OkOut R T μ) (ho : o.ok R) :
    OkOut R T (setNth μ l o) := by
  intro l' o' hT hl'
  rcases nth?_setNth _ _ _ l' o' hl' with ⟨_, rfl⟩ | hold
  · exact ho
  · exact hμ _ _ hT hold

/-- A write to an object at a marked address. -/
theorem OkOut.setMarked {μ : Store} {l : Nat} {o : Obj} (hμ : OkOut R T μ) (hl : T l) :
    OkOut R T (setNth μ l o) := by
  intro l' o' hT hl'
  rcases nth?_setNth _ _ _ l' o' hl' with ⟨rfl, _⟩ | hold
  · exact (hT hl).elim
  · exact hμ _ _ hT hold

theorem OkOut.setCellMarked {μ : Store} {l k : Nat} {c : Option Term} (hμ : OkOut R T μ)
    (hl : T l) : OkOut R T (setCell μ l k c) := by
  unfold HobbesCore.setCell
  cases nth? μ l with
  | none => exact hμ
  | some o => exact hμ.setMarked hl

/--
A store where what is outside the marked addresses is written, the objects
at the addresses marked before are as they were when everything but arrays
being filled was written, and the one more that was marked is now written:
everything is written again, but for those arrays.
-/
theorem OkOut.sound {T' : Nat → Prop} {μ0 μ : Store} (hμ : OkOut R T' μ)
    (h0 : SoundM R T μ0) (hsame : ∀ l, T l → nth? μ l = nth? μ0 l) (hlen : μ0.length ≤ μ.length)
    (hnew : ∀ l o, T' l → ¬ T l → nth? μ l = some o → o.ok R) : SoundM R T μ := by
  refine ⟨fun l o hl => ⟨fun hT => ?_, fun hT => ?_⟩, fun l h => Nat.lt_of_lt_of_le (h0.2 l h) hlen⟩
  · by_cases hT' : T' l
    · exact hnew l o hT' hT hl
    · exact hμ l o hT' hl
  · rw [hsame l hT] at hl
    exact (h0.1 l o hl).2 hT

/--
Storing written values, where neither they nor the cells they go to name a
marked address, and nothing outside the marked addresses does: what is outside
them is written afterwards as it was before, and so is what was stored.
-/
theorem CopyAll.out {μ μ' : Store} {ds ss rs : Cells} (h : CopyAll μ ds ss μ' rs) :
    OkOut R T μ → Framed T μ → CellsClean T ds → CellsClean T ss → cellsOk R ss →
    OkOut R T μ' ∧ cellsOk R rs := by
  induction h with
  | nil => intro hμ _ _ _ _; exact ⟨hμ, trivial⟩
  | unwritten _ _ => intro _ _ _ _ hc; exact hc.elim
  | shared _ _ ih =>
    intro hμ hf hd hs hc
    obtain ⟨h1, h2⟩ := ih hμ hf hd.tail hs.tail hc.2
    exact ⟨h1, hc.1, h2⟩
  | recNew hr hsrc hc1 _ ih1 ih2 =>
    intro hμ hf hd hs hc
    have hsq := hr.clean hs.head
    have hsc := fun k => CellsClean.drop (hf.clean _ _ hsq hsrc : CellsClean T _) k
    obtain ⟨h1, h2⟩ := ih1 hμ hf (.blank _) (hsc _) (cellsOk_drop _ _ (hμ _ _ hsq hsrc))
    obtain ⟨f1, c1, _⟩ := hc1.framed hf (.blank _) (hsc _)
    obtain ⟨f1', _, _⟩ := f1.append (o := .record _ _) c1
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc h2) f1' hd.tail hs.tail hc.2
    exact ⟨h3, trivial, h4⟩
  | recInto hr hrd hsrc hdst hc1 _ ih1 ih2 =>
    intro hμ hf hd hs hc
    have hsq := hr.clean hs.head
    have hdq := hrd.clean hd.head
    have hdc : CellsClean T _ := hf.clean _ _ hdq hdst
    have hsc := fun k => CellsClean.drop (hf.clean _ _ hsq hsrc : CellsClean T _) k
    obtain ⟨h1, h2⟩ := ih1 hμ hf (hdc.drop _) (hsc _) (cellsOk_drop _ _ (hμ _ _ hsq hsrc))
    obtain ⟨f1, c1, _⟩ := hc1.framed hf (hdc.drop _) (hsc _)
    obtain ⟨f1', _⟩ := f1.setNth (o := .record _ _) hdq (hdc.take_append _ c1)
    obtain ⟨h3, h4⟩ := ih2
      (h1.set (cellsOk_take_append _ _ _ (hμ _ _ hdq hdst) h2)) f1' hd.tail hs.tail hc.2
    exact ⟨h3, hrd.ok, h4⟩
  | farrNew hsrc hc1 _ ih1 ih2 =>
    intro hμ hf hd hs hc
    have hsc : CellsClean T _ := hf.clean _ _ hs.head hsrc
    obtain ⟨h1, h2⟩ := ih1 hμ hf (.blank _) hsc (hμ _ _ hs.head hsrc)
    obtain ⟨f1, c1, _⟩ := hc1.framed hf (.blank _) hsc
    obtain ⟨f1', _, _⟩ := f1.append (o := .farray _) c1
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc h2) f1' hd.tail hs.tail hc.2
    exact ⟨h3, trivial, h4⟩
  | farrInto hsrc hdst hc1 _ ih1 ih2 =>
    intro hμ hf hd hs hc
    have hsc : CellsClean T _ := hf.clean _ _ hs.head hsrc
    have hdc : CellsClean T _ := hf.clean _ _ hd.head hdst
    obtain ⟨h1, h2⟩ := ih1 hμ hf hdc hsc (hμ _ _ hs.head hsrc)
    obtain ⟨f1, c1, _⟩ := hc1.framed hf hdc hsc
    obtain ⟨f1', _⟩ := f1.setNth (o := .farray _) hd.head c1
    obtain ⟨h3, h4⟩ := ih2 (h1.set h2) f1' hd.tail hs.tail hc.2
    exact ⟨h3, trivial, h4⟩
  | varNew hsrc hc1 _ ih1 ih2 =>
    intro hμ hf hd hs hc
    have hv : Term.Ok R _ := hμ _ _ hs.head hsrc
    have hsc : CellsClean T [some _] := .cons_some (hf.clean _ _ hs.head hsrc) .nil
    obtain ⟨h1, h2⟩ := ih1 hμ hf (.cons_none .nil) hsc ⟨hv, trivial⟩
    obtain ⟨f1, c1, _⟩ := hc1.framed hf (.cons_none .nil) hsc
    obtain ⟨f1', _, _⟩ := f1.append (o := .variant _ _) c1.head
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc h2.1) f1' hd.tail hs.tail hc.2
    exact ⟨h3, trivial, h4⟩
  | varInto hsrc hdst hc1 _ ih1 ih2 =>
    intro hμ hf hd hs hc
    have hv : Term.Ok R _ := hμ _ _ hs.head hsrc
    have hsc : CellsClean T [some _] := .cons_some (hf.clean _ _ hs.head hsrc) .nil
    have hdc : CellsClean T [some _] := .cons_some (hf.clean _ _ hd.head hdst) .nil
    obtain ⟨h1, h2⟩ := ih1 hμ hf hdc hsc ⟨hv, trivial⟩
    obtain ⟨f1, c1, _⟩ := hc1.framed hf hdc hsc
    obtain ⟨f1', _⟩ := f1.setNth (o := .variant _ _) hd.head c1.head
    obtain ⟨h3, h4⟩ := ih2 (h1.set h2.1) f1' hd.tail hs.tail hc.2
    exact ⟨h3, trivial, h4⟩
  | varOver hsrc _ _ hc1 _ ih1 ih2 =>
    intro hμ hf hd hs hc
    have hv : Term.Ok R _ := hμ _ _ hs.head hsrc
    have hsc : CellsClean T [some _] := .cons_some (hf.clean _ _ hs.head hsrc) .nil
    obtain ⟨h1, h2⟩ := ih1 hμ hf (.cons_none .nil) hsc ⟨hv, trivial⟩
    obtain ⟨f1, c1, _⟩ := hc1.framed hf (.cons_none .nil) hsc
    obtain ⟨f1', _, _⟩ := f1.append (o := .variant _ _) c1.head
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc h2.1) f1' hd.tail hs.tail hc.2
    exact ⟨h3, trivial, h4⟩

/--
`ok_runN`, asking of the store only that what is outside the marked
addresses is written: a term that is `Ok R` and names none of them, in a
store where nothing outside them names one. A run of at most `n` steps is
never about to read what was not written, and if it comes to a value, the
value is `Ok R` and what is outside the marked addresses is written.
-/
theorem ok_runN_out (hR : ClosedFns R) {n : Nat} (hF : ∀ F, R F → FillsOwnN R n F) {k : Nat}
    {μ μ' : Store} {e e' : Term} {S : Ctx} {A : Ty} (hs : StepsN k μ e μ' e') (hk : k ≤ n)
    (hok : StoreOk S μ) (ht : HasType S [] e A) (he : e.Ok R) (hcl : e.Clean T)
    (hfr : Framed T μ) (hμ : OkOut R T μ) :
    ¬ Fault .unwritten μ' e' ∧ (Value e' → e'.Ok R ∧ OkOut R T μ') := by
  obtain ⟨ν, S', hsame, hok', hS, hrec⟩ := masked_ok hok hfr
  have hbd : ∀ l, T l → l < ν.length := fun l h => hsame.1 ▸ hfr.bound l h
  have hfr' : Framed T ν :=
    ⟨fun l o hT hl => hfr.clean l o hT (by rw [hsame.2 l hT]; exact hl), hbd⟩
  have hμ' : SoundM R T ν := by
    refine ⟨fun l o hl => ?_, hbd⟩
    by_cases hT : T l
    · have ho := hrec l o hT hl
      subst ho
      exact ⟨fun _ => trivial, fun _ => .inl trivial⟩
    · have := hμ l o hT (by rw [hsame.2 l hT]; exact hl)
      exact ⟨fun _ => this, fun h => (hT h).elim⟩
  obtain ⟨ν', hs', hsame'⟩ := hs.sameOut hcl hfr ν hsame
  have hres := ok_runN hR hF hs' hk hok' (ht.retype hcl hS) he hcl hfr' hμ'
  obtain ⟨hcl', _, _⟩ := hs.steps.framed hcl hfr
  refine ⟨fun hq => hres.1 (hq.sameOut hcl' ν' hsame'), fun hv => ?_⟩
  obtain ⟨h1, h2⟩ := hres.2 hv
  exact ⟨h1, fun l o hT hl => h2.ok_of (hsame'.get hT hl) hT⟩

/--
`ok_call`, asking of the store only that what is outside the marked addresses
is written: a call, inside a function that is filling an object, of a term
that is `Ok R` and names no marked address. A run of `m` steps of the whole is
in the call, not about to read what was not written and not at a value; or
the call came back with a value that is `Ok R`, with what is outside the
marked addresses written, every marked object as it was, and the run went on
from there.
-/
theorem ok_call_out (hR : ClosedFns R) {m : Nat} (hF : ∀ F, R F → FillsOwnN R m F)
    {C : Term → Term} (hC : EvalCtx C) {μc μ' : Store} {S : Ctx} {A : Ty} {t0 u : Term}
    (hfr : Framed T μc) (hcl : t0.Clean T) (he : t0.Ok R) (hμ : OkOut R T μc)
    (hok : StoreOk S μc) (ht : HasType S [] (C t0) A) (h : StepsN m μc (C t0) μ' u) :
    (¬ Fault .unwritten μ' u ∧ ¬ Value u) ∨
    (∃ j μv w Sv, j ≤ m ∧ Value w ∧ Steps μc t0 μv w ∧ StepsN (m - j) μv (C w) μ' u ∧
      w.Clean T ∧ w.Ok R ∧ OkOut R T μv ∧ Framed T μv ∧
      (∀ l, T l → nth? μv l = nth? μc l) ∧ StoreOk Sv μv ∧ HasType Sv [] (C w) A) := by
  obtain ⟨B, ht0⟩ := hC.typed ht
  rcases StepsN.focus hC hok ht h with ⟨t', rfl, hrun, hnv⟩ | ⟨j, μv, w, hj, hw, hcb, hrest⟩
  · left
    have hcal := ok_runN_out hR hF hrun (Nat.le_refl _) hok ht0 he hcl hfr hμ
    obtain ⟨S1, hok1, ht1⟩ := hrun.steps.preserves hok ht0
    rcases progress hok1 ht1 with hv | ⟨μ1, t1, hst⟩ | ⟨q, hq⟩
    · exact (hnv hv).elim
    · exact ⟨fun hq => hq.no_step (hC.step hst), fun hv => hv.no_step (hC.step hst)⟩
    · refine ⟨fun hq' => ?_, fun hv => hv.no_fault (hC.fault hq)⟩
      have := (hC.fault hq).kind_unique hq'
      subst this
      exact hcal.1 hq
  · right
    have hcal := ok_runN_out hR (fun F hRF => (hF F hRF).mono hj) hcb (Nat.le_refl _) hok ht0 he
      hcl hfr hμ
    obtain ⟨hwok, hsv⟩ := hcal.2 hw
    obtain ⟨hwc, hfrv, heq⟩ := hcb.steps.framed hcl hfr
    obtain ⟨Sv, hokv, htv⟩ := (hC.steps hcb.steps).preserves hok ht
    exact ⟨j, μv, w, Sv, hj, hw, hcb.steps, hrest, hwc, hwok, hsv, hfrv, heq, hokv, htv⟩

end HobbesCore
