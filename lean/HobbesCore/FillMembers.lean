/-
An array of records that is filled a member at a time.

`zip` makes its array with `newArray` and then writes each cell in two
assignments, `r[i].0 <- ..` and `r[i].1 <- ..`. In compiled code the records
of an array's cells are the array's own memory, so `r[i]` is a place to write
to before anything was written there. The model has that in the write
(`Term.acell`): the first write to a member of a cell that nothing was written
to gives the cell a record with none of its members written
(`Step.cellNew`). Between the two assignments that record has one member
written and one not.

So while the array is being filled the store is not one where everything is
written (`SoundM`), and not one where the only things unwritten are cells of
an array. What is said of it here instead is `RecFill`: the store the
function was called in is as it was; the cells of the array below `i` are
written; and every other object made since the call is written, but for the
record of the cell that is being written. Once `i` is the array's length that
is a store where everything is written again (`RecFill.sound`).

A member's value is copied into its record, and what a copy leaves in the
store was shown for a store where everything is written (`CopyAll.ok`). Here
it is shown for one where that is so outside a set of addresses that neither
the value nor anything outside the set names (`CopyAll.okOut`): the copy
cannot reach the part-written record, so it does not matter to it.
-/
import HobbesCore.RegistryMergeGroups

namespace HobbesCore

variable {R : Term → Prop} {T Q : Nat → Prop}

/-! ## A store that is written outside some addresses -/

/--
Every object outside the addresses `Q` is written, but for the arrays at the
marked addresses `T`, of which what is written is `Ok R`. Nothing is said of
the objects at `Q`: a record there can have members that are not written.
-/
def SoundOut (R : Term → Prop) (T Q : Nat → Prop) (μ : Store) : Prop :=
  ∀ (l : Nat) (o : Obj), ¬ Q l → nth? μ l = some o →
    (¬ T l → o.ok R) ∧ (T l → o.ok R ∨ ∃ cs, o = .array cs ∧ cellsOpt R cs)

theorem SoundM.out {μ : Store} (hμ : SoundM R T μ) : SoundOut R T Q μ :=
  fun l o _ h => hμ.1 l o h

/-- An object outside `Q` that is not an array is written. -/
theorem SoundOut.ok_rec {μ : Store} {l : Nat} {o : Obj} (hμ : SoundOut R T Q μ) (hq : ¬ Q l)
    (hl : nth? μ l = some o) (ho : ∀ cs, o ≠ .array cs) : o.ok R := by
  by_cases h : T l
  · rcases (hμ l o hq hl).2 h with h1 | ⟨cs, rfl, _⟩
    · exact h1
    · exact (ho cs rfl).elim
  · exact (hμ l o hq hl).1 h

theorem SoundOut.alloc {μ : Store} {o : Obj} (hμ : SoundOut R T Q μ) (ho : o.ok R) :
    SoundOut R T Q (μ ++ [o]) := by
  intro l o' hq hl
  rcases nth?_append_cases μ o l o' hl with h | ⟨_, rfl⟩
  · exact hμ l o' hq h
  · exact ⟨fun _ => ho, fun _ => .inl ho⟩

theorem SoundOut.set {μ : Store} {l : Nat} {o : Obj} (hμ : SoundOut R T Q μ) (ho : o.ok R) :
    SoundOut R T Q (setNth μ l o) := by
  intro l' o' hq hl'
  rcases nth?_setNth _ _ _ l' o' hl' with ⟨_, rfl⟩ | hold
  · exact ⟨fun _ => ho, fun _ => .inl ho⟩
  · exact hμ _ _ hq hold

/--
Storing written values, where neither they nor the cells they go to name an
address of `Q`, and nothing outside `Q` does: what is outside `Q` is written
afterwards as it was before, and so is what was stored. The objects at `Q`
are not looked at: `CopyAll.framed` says they are not changed.
-/
theorem CopyAll.okOut {μ μ' : Store} {ds ss rs : Cells} (h : CopyAll μ ds ss μ' rs) :
    SoundOut R T Q μ → Framed Q μ → CellsClean Q ds → CellsClean Q ss → cellsOk R ss →
    SoundOut R T Q μ' ∧ cellsOk R rs := by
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
    have hsc := fun k => CellsClean.drop (hf.clean _ _ hsq hsrc : CellsClean Q _) k
    obtain ⟨h1, h2⟩ := ih1 hμ hf (.blank _) (hsc _)
      (cellsOk_drop _ _ (hμ.ok_rec hsq hsrc (fun _ h => by cases h)))
    obtain ⟨f1, c1, _⟩ := hc1.framed hf (.blank _) (hsc _)
    obtain ⟨f1', _, _⟩ := f1.append (o := .record _ _) c1
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc h2) f1' hd.tail hs.tail hc.2
    exact ⟨h3, trivial, h4⟩
  | recInto hr hrd hsrc hdst hc1 _ ih1 ih2 =>
    intro hμ hf hd hs hc
    have hsq := hr.clean hs.head
    have hdq := hrd.clean hd.head
    have hdc : CellsClean Q _ := hf.clean _ _ hdq hdst
    have hsc := fun k => CellsClean.drop (hf.clean _ _ hsq hsrc : CellsClean Q _) k
    obtain ⟨h1, h2⟩ := ih1 hμ hf (hdc.drop _) (hsc _)
      (cellsOk_drop _ _ (hμ.ok_rec hsq hsrc (fun _ h => by cases h)))
    obtain ⟨f1, c1, _⟩ := hc1.framed hf (hdc.drop _) (hsc _)
    obtain ⟨f1', _⟩ := f1.setNth (o := .record _ _) hdq (hdc.take_append _ c1)
    obtain ⟨h3, h4⟩ := ih2
      (h1.set (cellsOk_take_append _ _ _ (hμ.ok_rec hdq hdst (fun _ h => by cases h)) h2))
      f1' hd.tail hs.tail hc.2
    exact ⟨h3, hrd.ok, h4⟩
  | farrNew hsrc hc1 _ ih1 ih2 =>
    intro hμ hf hd hs hc
    have hsc : CellsClean Q _ := hf.clean _ _ hs.head hsrc
    obtain ⟨h1, h2⟩ := ih1 hμ hf (.blank _) hsc (hμ.ok_rec hs.head hsrc (fun _ h => by cases h))
    obtain ⟨f1, c1, _⟩ := hc1.framed hf (.blank _) hsc
    obtain ⟨f1', _, _⟩ := f1.append (o := .farray _) c1
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc h2) f1' hd.tail hs.tail hc.2
    exact ⟨h3, trivial, h4⟩
  | farrInto hsrc hdst hc1 _ ih1 ih2 =>
    intro hμ hf hd hs hc
    have hsc : CellsClean Q _ := hf.clean _ _ hs.head hsrc
    have hdc : CellsClean Q _ := hf.clean _ _ hd.head hdst
    obtain ⟨h1, h2⟩ := ih1 hμ hf hdc hsc (hμ.ok_rec hs.head hsrc (fun _ h => by cases h))
    obtain ⟨f1, c1, _⟩ := hc1.framed hf hdc hsc
    obtain ⟨f1', _⟩ := f1.setNth (o := .farray _) hd.head c1
    obtain ⟨h3, h4⟩ := ih2 (h1.set h2) f1' hd.tail hs.tail hc.2
    exact ⟨h3, trivial, h4⟩
  | varNew hsrc hc1 _ ih1 ih2 =>
    intro hμ hf hd hs hc
    have hv := hμ.ok_rec hs.head hsrc (fun _ h => by cases h)
    have hsc : CellsClean Q [some _] := .cons_some (hf.clean _ _ hs.head hsrc) .nil
    obtain ⟨h1, h2⟩ := ih1 hμ hf (.cons_none .nil) hsc ⟨hv, trivial⟩
    obtain ⟨f1, c1, _⟩ := hc1.framed hf (.cons_none .nil) hsc
    obtain ⟨f1', _, _⟩ := f1.append (o := .variant _ _) c1.head
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc h2.1) f1' hd.tail hs.tail hc.2
    exact ⟨h3, trivial, h4⟩
  | varInto hsrc hdst hc1 _ ih1 ih2 =>
    intro hμ hf hd hs hc
    have hv := hμ.ok_rec hs.head hsrc (fun _ h => by cases h)
    have hsc : CellsClean Q [some _] := .cons_some (hf.clean _ _ hs.head hsrc) .nil
    have hdc : CellsClean Q [some _] := .cons_some (hf.clean _ _ hd.head hdst) .nil
    obtain ⟨h1, h2⟩ := ih1 hμ hf hdc hsc ⟨hv, trivial⟩
    obtain ⟨f1, c1, _⟩ := hc1.framed hf hdc hsc
    obtain ⟨f1', _⟩ := f1.setNth (o := .variant _ _) hd.head c1.head
    obtain ⟨h3, h4⟩ := ih2 (h1.set h2.1) f1' hd.tail hs.tail hc.2
    exact ⟨h3, trivial, h4⟩
  | varOver hsrc _ _ hc1 _ ih1 ih2 =>
    intro hμ hf hd hs hc
    have hv := hμ.ok_rec hs.head hsrc (fun _ h => by cases h)
    have hsc : CellsClean Q [some _] := .cons_some (hf.clean _ _ hs.head hsrc) .nil
    obtain ⟨h1, h2⟩ := ih1 hμ hf (.cons_none .nil) hsc ⟨hv, trivial⟩
    obtain ⟨f1, c1, _⟩ := hc1.framed hf (.cons_none .nil) hsc
    obtain ⟨f1', _, _⟩ := f1.append (o := .variant _ _) c1.head
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc h2.1) f1' hd.tail hs.tail hc.2
    exact ⟨h3, trivial, h4⟩

/-! ## An array of records that is being filled a member at a time -/

/-- Writing a member of a record changes that member. -/
theorem nth?_setCell_record {μ : Store} {l k : Nat} {ls : List String} {cs : Cells}
    {c : Option Term} (hl : nth? μ l = some (.record ls cs)) :
    nth? (setCell μ l k c) l = some (.record ls (setNth cs k c)) := by
  simp only [setCell, hl]
  exact nth?_setNth_eq μ l _ (nth?_lt _ _ _ hl)

/-- Cells that are each written with a value that is `Ok R`. -/
theorem cellsOk_of_nth : ∀ (cs : Cells),
    (∀ j, j < cs.length → ∃ v, nth? cs j = some (some v) ∧ v.Ok R) → cellsOk R cs
  | [], _ => trivial
  | c :: cs, h => by
    obtain ⟨v, hv, hvo⟩ := h 0 (Nat.succ_pos _)
    cases hv
    exact ⟨hvo, cellsOk_of_nth cs (fun j hj => h (j + 1) (Nat.succ_lt_succ hj))⟩

/--
`RecFill R μ0 r i cs H μ`: the store `μ`, while the array at `r` that was made
in the store `μ0` is filled, with `cs` its cells now. What was in `μ0` is as
it was. The cells below `i` are written. Every other object made since is
written, but for those at the addresses `H`: the record of the cell that is
being written a member at a time is there.
-/
structure RecFill (R : Term → Prop) (μ0 : Store) (r i : Nat) (cs : Cells) (H : Nat → Prop)
    (μ : Store) : Prop where
  old : ∀ l, l < μ0.length → nth? μ l = nth? μ0 l
  arr : nth? μ r = some (.array cs)
  done : ∀ j, j < i → ∃ v, nth? cs j = some (some v) ∧ v.Ok R
  rest : ∀ l o, μ0.length ≤ l → l ≠ r → ¬ H l → nth? μ l = some o → o.ok R
  lo : μ0.length ≤ r

variable {μ0 μ : Store} {r i : Nat} {cs : Cells} {H : Nat → Prop}

/-- The store as `newArray` leaves it. -/
theorem RecFill.new (μ1 : Store) (cs : Cells) :
    RecFill R μ1 μ1.length 0 cs (fun _ => False) (μ1 ++ [.array cs]) := by
  refine ⟨fun l hl => nth?_append_lt _ _ hl, nth?_append_length μ1 _,
    fun j hj => absurd hj (Nat.not_lt_zero j), fun l o h1 h2 _ h3 => ?_, Nat.le_refl _⟩
  have := nth?_lt _ _ _ h3
  simp at this
  omega

/-- A new object that is written. -/
theorem RecFill.push {o : Obj} (h : RecFill R μ0 r i cs H μ) (ho : o.ok R) :
    RecFill R μ0 r i cs H (μ ++ [o]) := by
  have hr := nth?_lt _ _ _ h.arr
  have hlo := h.lo
  refine ⟨fun l hl => ?_, nth?_append_left _ _ _ _ h.arr, h.done, fun l o' h1 h2 h3 h4 => ?_, h.lo⟩
  · rw [nth?_append_lt μ [o] (by omega)]; exact h.old l hl
  · rcases nth?_append_cases μ o l o' h4 with h' | ⟨_, rfl⟩
    · exact h.rest l o' h1 h2 h3 h'
    · exact ho

/-- New objects that are written. -/
theorem RecFill.ext {μ' : Store} (h : RecFill R μ0 r i cs H μ) (hext : Ext μ μ')
    (hnew : ∀ l o, μ.length ≤ l → nth? μ' l = some o → o.ok R) : RecFill R μ0 r i cs H μ' := by
  have hr := nth?_lt _ _ _ h.arr
  have hlo := h.lo
  refine ⟨fun l hl => ?_, hext.nth h.arr, h.done, fun l o' h1 h2 h3 h4 => ?_, h.lo⟩
  · rw [hext.nth_eq (by omega)]; exact h.old l hl
  · by_cases hl : l < μ.length
    · rw [hext.nth_eq hl] at h4
      exact h.rest l o' h1 h2 h3 h4
    · exact hnew l o' (by omega) h4

/--
The first write to a member of cell `i`, where nothing has been written to the
cell: it is given a new record with no member written (`Step.cellNew`), and
that record is the one object that is not written.
-/
theorem RecFill.cellNew {ls : List String} (h : RecFill R μ0 r i cs (fun _ => False) μ) :
    RecFill R μ0 r i (setNth cs i (some (.loc μ.length))) (fun l => l = μ.length)
      (setCell (μ ++ [.record ls (List.replicate ls.length none)]) r i
        (some (.loc μ.length))) := by
  have hr := nth?_lt _ _ _ h.arr
  have hlo := h.lo
  refine ⟨fun l hl => ?_, nth?_setCell_array (nth?_append_left _ _ _ _ h.arr), fun j hj => ?_,
    fun l o h1 h2 h3 h4 => ?_, h.lo⟩
  · rw [nth?_setCell_ne (by omega), nth?_append_lt μ _ (by omega)]; exact h.old l hl
  · obtain ⟨v, hv, hvo⟩ := h.done j hj
    exact ⟨v, by rw [nth?_setNth_ne _ _ _ _ (by omega)]; exact hv, hvo⟩
  · rw [nth?_setCell_ne h2] at h4
    rcases nth?_append_cases μ _ l o h4 with h' | ⟨hl, _⟩
    · exact h.rest l o h1 h2 (fun hf => hf) h'
    · exact (h3 hl).elim

/-- A member of the record that is being written. -/
theorem RecFill.setCur {b : Nat} (h : RecFill R μ0 r i cs (fun l => l = b) μ)
    (hb0 : μ0.length ≤ b) (hbr : b ≠ r) (k : Nat) (v : Option Term) :
    RecFill R μ0 r i cs (fun l => l = b) (setCell μ b k v) := by
  refine ⟨fun l hl => ?_, ?_, h.done, fun l o h1 h2 h3 h4 => ?_, h.lo⟩
  · rw [nth?_setCell_ne (by omega)]; exact h.old l hl
  · rw [nth?_setCell_ne (fun e => hbr e.symm)]; exact h.arr
  · rw [nth?_setCell_ne h3] at h4; exact h.rest l o h1 h2 h3 h4

/-- With every member of the cell's record written, the cell is written. -/
theorem RecFill.next {b : Nat} {o : Obj} (h : RecFill R μ0 r i cs (fun l => l = b) μ)
    (hc : nth? cs i = some (some (.loc b))) (hb : nth? μ b = some o) (ho : o.ok R) :
    RecFill R μ0 r (i + 1) cs (fun _ => False) μ :=
  ⟨h.old, h.arr, fun j hj => by
      by_cases hji : j = i
      · subst hji; exact ⟨_, hc, trivial⟩
      · exact h.done j (by omega),
    fun l o' h1 h2 _ h4 => by
      by_cases hlb : l = b
      · subst hlb; rw [hb] at h4; cases h4; exact ho
      · exact h.rest l o' h1 h2 hlb h4,
    h.lo⟩

/--
**With every cell written, everything in the store is written again**, if it
was in the store the array was made in.
-/
theorem RecFill.sound (h : RecFill R μ0 r cs.length cs (fun _ => False) μ)
    (hμ0 : SoundM R T μ0) : SoundM R T μ := by
  have hlo := h.lo
  refine ⟨fun l o hl => ?_, fun l hT => by
    have := hμ0.2 l hT
    have := nth?_lt _ _ _ h.arr
    omega⟩
  by_cases hlt : l < μ0.length
  · rw [h.old l hlt] at hl
    exact hμ0.1 l o hl
  · have hnT : ¬ T l := fun hT => hlt (hμ0.2 l hT)
    refine ⟨fun _ => ?_, fun hT => (hnT hT).elim⟩
    by_cases hr : l = r
    · subst hr
      rw [h.arr] at hl
      cases hl
      exact cellsOk_of_nth cs h.done
    · exact h.rest l o (by omega) hr (fun hf => hf) hl

/--
A value from the store the array was made in, copied to be stored in a
member: the objects the copy makes are written, and so is the copy. The
value names nothing made since, so the copy does not read the record that is
part written.
-/
theorem RecFill.copy {S0 : Ctx} {x x' : Term} {μ' : Store} (h : RecFill R μ0 r i cs H μ)
    (hμ0 : SoundM R T μ0) (hok0 : StoreOk S0 μ0) (hxo : x.Ok R)
    (hxc : x.Clean (fun l => μ0.length ≤ l))
    (hcopy : CopyAll μ [none] [some x] μ' [some x']) (hext : Ext μ μ') :
    RecFill R μ0 r i cs H μ' ∧ x'.Ok R := by
  have hr := nth?_lt _ _ _ h.arr
  have hlo := h.lo
  have hfr : Framed (fun l => False ∨ (μ0.length ≤ l ∧ l < μ.length)) μ :=
    Framed.mark (Framed.none μ0) hok0 (by omega) (fun l hl _ => h.old l hl)
  have hso : SoundOut R T (fun l => False ∨ (μ0.length ≤ l ∧ l < μ.length)) μ := by
    intro l o hq hl
    have hlt : l < μ0.length := by
      apply Nat.lt_of_not_le
      intro hge
      exact hq (.inr ⟨hge, nth?_lt _ _ _ hl⟩)
    rw [h.old l hlt] at hl
    exact hμ0.1 l o hl
  obtain ⟨hso', hc⟩ := hcopy.okOut hso hfr (.cons_none .nil)
    (.cons_some (Term.Clean.mono (fun _ h => h.elim False.elim (fun h => h.1)) x hxc) .nil)
    ⟨hxo, trivial⟩
  refine ⟨h.ext hext (fun l o hl hlo' => ?_), hc.1⟩
  have hq : ¬ (False ∨ (μ0.length ≤ l ∧ l < μ.length)) := by
    intro hq
    rcases hq with hq | hq
    · exact hq
    · omega
  have hnT : ¬ T l := fun hT => by have := hμ0.2 l hT; omega
  exact (hso' l o hq hlo').1 hnT

/-- `RecFill` through the objects a run adds that are written. -/
syntax "rcf" : tactic
macro_rules | `(tactic| rcf) => `(tactic| first
  | assumption
  | (apply RecFill.push; rcf; okk))

end HobbesCore
