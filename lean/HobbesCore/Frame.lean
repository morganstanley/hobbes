/-
What a term cannot reach, it cannot change. `T` marks some addresses of the
store. A term that names none of them, run in a store where no object outside
them names one, never names one later, and leaves the objects at them as they
were.

This is what the loops that call a function they were handed need: the new
array, and the records of the loop's own arguments that hold it, are marked,
and the function and its argument name none of them. So however the call
runs, it does not read or write the new array.
-/
import HobbesCore.FillLoops
import HobbesCore.CutOk

namespace HobbesCore

/-- The term names no marked address. -/
def Term.Clean (T : Nat → Prop) : Term → Prop
  | .var _ => True
  | .lit _ => True
  | .recNil => True
  | .arrNil => True
  | .fnew _ => True
  | .fnewz _ _ => True
  | .rnew _ => True
  | .loc l => ¬ T l
  | .op1 _ a => a.Clean T
  | .lam a => a.Clean T
  | .fixfn a => a.Clean T
  | .proj a _ => a.Clean T
  | .inj _ a => a.Clean T
  | .absurd a => a.Clean T
  | .alen a => a.Clean T
  | .anew a => a.Clean T
  | .anewz _ a => a.Clean T
  | .acell _ _ a i => a.Clean T ∧ i.Clean T
  | .flen a => a.Clean T
  | .roll a => a.Clean T
  | .unroll a => a.Clean T
  | .vlift a => a.Clean T
  | .rtail a => a.Clean T
  | .pack a => a.Clean T
  | .op2 _ a b => a.Clean T ∧ b.Clean T
  | .app a b => a.Clean T ∧ b.Clean T
  | .let_ a b => a.Clean T ∧ b.Clean T
  | .recCons _ a b => a.Clean T ∧ b.Clean T
  | .argCons _ a b => a.Clean T ∧ b.Clean T
  | .rset a _ b => a.Clean T ∧ b.Clean T
  | .arrCons a b => a.Clean T ∧ b.Clean T
  | .acut a b => a.Clean T ∧ b.Clean T
  | .aidx _ a b => a.Clean T ∧ b.Clean T
  | .fidx _ a b => a.Clean T ∧ b.Clean T
  | .unpack a b => a.Clean T ∧ b.Clean T
  | .ite a b c => a.Clean T ∧ b.Clean T ∧ c.Clean T
  | .aset _ a b c => a.Clean T ∧ b.Clean T ∧ c.Clean T
  | .fset _ a b c => a.Clean T ∧ b.Clean T ∧ c.Clean T
  | .fcopy _ a b c => a.Clean T ∧ b.Clean T ∧ c.Clean T
  | .vcase a _ b c => a.Clean T ∧ b.Clean T ∧ c.Clean T

/-- No written cell names a marked address. -/
def CellsClean (T : Nat → Prop) (cs : Cells) : Prop := ∀ v, some v ∈ cs → v.Clean T

def Obj.Clean (T : Nat → Prop) : Obj → Prop
  | .array cs => CellsClean T cs
  | .farray cs => CellsClean T cs
  | .record _ cs => CellsClean T cs
  | .variant _ v => v.Clean T

/-- The marked addresses are in the store, and no object outside them names one. -/
structure Framed (T : Nat → Prop) (μ : Store) : Prop where
  clean : ∀ l o, ¬ T l → nth? μ l = some o → o.Clean T
  bound : ∀ l, T l → l < μ.length

variable {T : Nat → Prop}

theorem Term.Clean.rename : ∀ (e : Term) (ξ : Nat → Nat), e.Clean T → (e.rename ξ).Clean T := by
  intro e
  induction e <;> intro ξ h <;> simp only [Term.rename, Term.Clean] at h ⊢ <;> simp_all

theorem upTm_clean {σ : Nat → Term} (h : ∀ x, (σ x).Clean T) : ∀ x, (upTm σ x).Clean T
  | 0 => trivial
  | n + 1 => Term.Clean.rename _ _ (h n)

theorem Term.Clean.subst : ∀ (e : Term) (σ : Nat → Term), (∀ x, (σ x).Clean T) → e.Clean T →
    (e.subst σ).Clean T := by
  intro e
  induction e <;> intro σ hσ h <;> simp only [Term.subst, Term.Clean] at h ⊢ <;>
    first
    | exact hσ _
    | (have h1 := upTm_clean hσ
       have h2 := upTm_clean h1
       simp_all)

theorem Term.Clean.subst0 {b v : Term} (hb : b.Clean T) (hv : v.Clean T) : (b.subst0 v).Clean T :=
  Term.Clean.subst b _ (fun x => by cases x <;> simp [instTm, Term.Clean, hv]) hb

theorem Term.Clean.subst2 {b v f : Term} (hb : b.Clean T) (hv : v.Clean T) (hf : f.Clean T) :
    (b.subst (instTm2 v f)).Clean T :=
  Term.Clean.subst b _ (fun x => by
    match x with
    | 0 => exact hv
    | 1 => exact hf
    | n + 2 => trivial) hb

theorem mem_setNth {α : Type} : ∀ (xs : List α) (n : Nat) (a b : α), b ∈ setNth xs n a →
    b = a ∨ b ∈ xs
  | [], _, _, _, h => by cases h
  | _ :: _, 0, _, _, h => by
    cases List.mem_cons.mp h with
    | inl h => exact .inl h
    | inr h => exact .inr (List.mem_cons_of_mem _ h)
  | _ :: xs, n + 1, a, b, h => by
    cases List.mem_cons.mp h with
    | inl h => exact .inr (h ▸ List.mem_cons_self)
    | inr h =>
      cases mem_setNth xs n a b h with
      | inl h => exact .inl h
      | inr h => exact .inr (List.mem_cons_of_mem _ h)

theorem nth?_append_cases {α : Type} : ∀ (xs : List α) (y : α) (n : Nat) (a : α),
    nth? (xs ++ [y]) n = some a → nth? xs n = some a ∨ (n = xs.length ∧ a = y)
  | [], _, 0, _, h => by cases h; exact .inr ⟨rfl, rfl⟩
  | [], _, n + 1, a, h => (nth?_nil (show nth? ([] : List α) n = some a from h)).elim
  | _ :: _, _, 0, _, h => .inl h
  | _ :: xs, y, n + 1, a, h => by
    cases nth?_append_cases xs y n a h with
    | inl h => exact .inl h
    | inr h => exact .inr ⟨congrArg Nat.succ h.1, h.2⟩

theorem CellsClean.nil : CellsClean T [] := fun _ h => by cases h

theorem CellsClean.cons_none {cs : Cells} (h : CellsClean T cs) : CellsClean T (none :: cs) := by
  intro v hv
  cases List.mem_cons.mp hv with
  | inl h' => cases h'
  | inr h' => exact h v h'

theorem CellsClean.cons_some {v : Term} {cs : Cells} (hv : v.Clean T) (h : CellsClean T cs) :
    CellsClean T (some v :: cs) := by
  intro w hw
  cases List.mem_cons.mp hw with
  | inl h' => cases h'; exact hv
  | inr h' => exact h w h'

theorem CellsClean.tail {c : Option Term} {cs : Cells} (h : CellsClean T (c :: cs)) :
    CellsClean T cs := fun v hv => h v (List.mem_cons_of_mem _ hv)

theorem CellsClean.head {v : Term} {cs : Cells} (h : CellsClean T (some v :: cs)) : v.Clean T :=
  h v List.mem_cons_self

theorem CellsClean.blank (cs : Cells) : CellsClean T (blank cs) := by
  intro v hv
  cases blank_none cs _ hv

theorem CellsClean.replicate_lit (n : Nat) (c : Const) :
    CellsClean T (List.replicate n (some (.lit c))) := by
  intro v hv
  cases (List.mem_replicate.mp hv).2
  trivial

theorem CellsClean.replicate (n : Nat) : CellsClean T (List.replicate n none) := by
  intro v hv
  cases (List.mem_replicate.mp hv).2

theorem CellsClean.setNth {cs : Cells} {k : Nat} {c : Option Term} (h : CellsClean T cs)
    (hc : ∀ v, c = some v → v.Clean T) : CellsClean T (setNth cs k c) := by
  intro v hv
  cases mem_setNth cs k c _ hv with
  | inl h' => exact hc v h'.symm
  | inr h' => exact h v h'

theorem CellsClean.cell {cs : Cells} {k : Nat} {c : Option Term} (h : CellsClean T cs)
    (hk : nth? cs k = some c) : CellsClean T [c] := by
  intro v hv
  cases List.mem_cons.mp hv with
  | inl h' => exact h v (h' ▸ nth?_mem cs k c hk)
  | inr h' => cases h'

theorem Obj.Clean.setCell {o : Obj} {k : Nat} {c : Option Term} (h : o.Clean T)
    (hc : ∀ v, c = some v → v.Clean T) : (o.setCell k c).Clean T := by
  cases o with
  | array cs => exact CellsClean.setNth h hc
  | farray cs => exact CellsClean.setNth h hc
  | record ls cs => exact CellsClean.setNth h hc
  | variant l v => exact h

/-- A new object that names no marked address. -/
theorem Framed.append {μ : Store} {o : Obj} (hf : Framed T μ) (ho : o.Clean T) :
    Framed T (μ ++ [o]) ∧ ¬ T μ.length ∧ ∀ l, T l → nth? (μ ++ [o]) l = nth? μ l := by
  refine ⟨⟨fun l o' hl h => ?_, fun l hl => ?_⟩, fun h => Nat.lt_irrefl _ (hf.bound _ h),
    fun l hl => nth?_append_lt μ [o] (hf.bound l hl)⟩
  · cases nth?_append_cases μ o l o' h with
    | inl h => exact hf.clean l o' hl h
    | inr h => rw [h.2]; exact ho
  · rw [List.length_append]; exact Nat.lt_succ_of_lt (hf.bound l hl)

theorem Framed.setNth {μ : Store} {c : Nat} {o : Obj} (hf : Framed T μ) (hc : ¬ T c)
    (ho : o.Clean T) :
    Framed T (setNth μ c o) ∧ ∀ l, T l → nth? (setNth μ c o) l = nth? μ l := by
  refine ⟨⟨fun l o' hl h => ?_, fun l hl => ?_⟩, fun l hl => ?_⟩
  · cases nth?_setNth μ c o l o' h with
    | inl h => rw [h.2]; exact ho
    | inr h => exact hf.clean l o' hl h
  · rw [length_setNth]; exact hf.bound l hl
  · exact nth?_setNth_ne μ c l o (fun e => hc (e ▸ hl))

theorem Framed.setCell {μ : Store} {l k : Nat} {c : Option Term} (hf : Framed T μ) (hl : ¬ T l)
    (hc : ∀ v, c = some v → v.Clean T) :
    Framed T (setCell μ l k c) ∧ ∀ t, T t → nth? (setCell μ l k c) t = nth? μ t := by
  unfold HobbesCore.setCell
  cases h : nth? μ l with
  | none => exact ⟨hf, fun _ _ => rfl⟩
  | some o => exact hf.setNth hl ((hf.clean l o hl h).setCell hc)

/-- A reference that names no marked address is to a record that is not marked. -/
theorem RecRef.clean {v : Term} {a k : Nat} (h : RecRef v a k) : v.Clean T → ¬ T a := by
  induction h with
  | loc => exact fun hc => hc
  | tail _ ih => exact fun hc => ih hc

theorem CellsClean.drop {cs : Cells} (h : CellsClean T cs) (k : Nat) : CellsClean T (cs.drop k) :=
  fun v hv => h v (List.mem_of_mem_drop hv)

theorem CellsClean.take_append {cs cs1 : Cells} (h : CellsClean T cs) (k : Nat)
    (h1 : CellsClean T cs1) : CellsClean T (cs.take k ++ cs1) := by
  intro v hv
  rcases List.mem_append.mp hv with h' | h'
  · exact h v (List.mem_of_mem_take h')
  · exact h1 v h'

/-- Storing values leaves the marked addresses as they were. -/
theorem CopyAll.framed {μ μ' : Store} {ds ss rs : Cells} (h : CopyAll μ ds ss μ' rs) :
    Framed T μ → CellsClean T ds → CellsClean T ss →
    Framed T μ' ∧ CellsClean T rs ∧ ∀ l, T l → nth? μ' l = nth? μ l := by
  induction h with
  | nil => exact fun hf _ _ => ⟨hf, .nil, fun _ _ => rfl⟩
  | unwritten _ ih =>
    intro hf hd hs
    obtain ⟨h1, h2, h3⟩ := ih hf hd.tail hs.tail
    exact ⟨h1, h2.cons_none, h3⟩
  | shared _ _ ih =>
    intro hf hd hs
    obtain ⟨h1, h2, h3⟩ := ih hf hd.tail hs.tail
    exact ⟨h1, h2.cons_some hs.head, h3⟩
  | recNew hr hsrc _ _ ih1 ih2 =>
    intro hf hd hs
    obtain ⟨f1, c1, e1⟩ := ih1 hf (.blank _)
      ((hf.clean _ _ (hr.clean hs.head) hsrc : CellsClean T _).drop _)
    obtain ⟨f1', n1, e1'⟩ := f1.append (o := .record _ _) c1
    obtain ⟨f2, c2, e2⟩ := ih2 f1' hd.tail hs.tail
    exact ⟨f2, c2.cons_some n1, fun l hl => by rw [e2 l hl, e1' l hl, e1 l hl]⟩
  | recInto hr hrd hsrc hdst _ _ ih1 ih2 =>
    intro hf hd hs
    have hdc : CellsClean T _ := hf.clean _ _ (hrd.clean hd.head) hdst
    obtain ⟨f1, c1, e1⟩ := ih1 hf (hdc.drop _)
      ((hf.clean _ _ (hr.clean hs.head) hsrc : CellsClean T _).drop _)
    obtain ⟨f1', e1'⟩ := f1.setNth (o := .record _ _) (hrd.clean hd.head)
      (hdc.take_append _ c1)
    obtain ⟨f2, c2, e2⟩ := ih2 f1' hd.tail hs.tail
    exact ⟨f2, c2.cons_some hd.head, fun l hl => by rw [e2 l hl, e1' l hl, e1 l hl]⟩
  | farrNew hsrc _ _ ih1 ih2 =>
    intro hf hd hs
    obtain ⟨f1, c1, e1⟩ := ih1 hf (.blank _) (hf.clean _ _ hs.head hsrc)
    obtain ⟨f1', n1, e1'⟩ := f1.append (o := .farray _) c1
    obtain ⟨f2, c2, e2⟩ := ih2 f1' hd.tail hs.tail
    exact ⟨f2, c2.cons_some n1, fun l hl => by rw [e2 l hl, e1' l hl, e1 l hl]⟩
  | farrInto hsrc hdst _ _ ih1 ih2 =>
    intro hf hd hs
    obtain ⟨f1, c1, e1⟩ := ih1 hf (hf.clean _ _ hd.head hdst) (hf.clean _ _ hs.head hsrc)
    obtain ⟨f1', e1'⟩ := f1.setNth (o := .farray _) hd.head c1
    obtain ⟨f2, c2, e2⟩ := ih2 f1' hd.tail hs.tail
    exact ⟨f2, c2.cons_some hd.head, fun l hl => by rw [e2 l hl, e1' l hl, e1 l hl]⟩
  | varNew hsrc _ _ ih1 ih2 =>
    intro hf hd hs
    obtain ⟨f1, c1, e1⟩ := ih1 hf (.cons_none .nil)
      (.cons_some (hf.clean _ _ hs.head hsrc) .nil)
    obtain ⟨f1', n1, e1'⟩ := f1.append (o := .variant _ _) c1.head
    obtain ⟨f2, c2, e2⟩ := ih2 f1' hd.tail hs.tail
    exact ⟨f2, c2.cons_some n1, fun l hl => by rw [e2 l hl, e1' l hl, e1 l hl]⟩
  | varInto hsrc hdst _ _ ih1 ih2 =>
    intro hf hd hs
    obtain ⟨f1, c1, e1⟩ := ih1 hf (.cons_some (hf.clean _ _ hd.head hdst) .nil)
      (.cons_some (hf.clean _ _ hs.head hsrc) .nil)
    obtain ⟨f1', e1'⟩ := f1.setNth (o := .variant _ _) hd.head c1.head
    obtain ⟨f2, c2, e2⟩ := ih2 f1' hd.tail hs.tail
    exact ⟨f2, c2.cons_some hd.head, fun l hl => by rw [e2 l hl, e1' l hl, e1 l hl]⟩
  | varOver hsrc _ _ _ _ ih1 ih2 =>
    intro hf hd hs
    obtain ⟨f1, c1, e1⟩ := ih1 hf (.cons_none .nil)
      (.cons_some (hf.clean _ _ hs.head hsrc) .nil)
    obtain ⟨f1', n1, e1'⟩ := f1.append (o := .variant _ _) c1.head
    obtain ⟨f2, c2, e2⟩ := ih2 f1' hd.tail hs.tail
    exact ⟨f2, c2.cons_some n1, fun l hl => by rw [e2 l hl, e1' l hl, e1 l hl]⟩

theorem CellsClean.single {c : Option Term} (h : CellsClean T [c]) : ∀ v, c = some v → v.Clean T :=
  fun v hv => h v (hv ▸ List.mem_cons_self)

theorem copyTm_clean {l r : Nat} (hl : ¬ T l) (hr : ¬ T r) :
    ∀ (m i : Nat), (copyTm l r i m).Clean T
  | 0, _ => trivial
  | m + 1, i => ⟨⟨hl, trivial, hr, trivial⟩, copyTm_clean hl hr m (i + 1)⟩

/--
A step of a term that names no marked address, in a store where no object
outside them names one: the same holds after it, and the objects at the
marked addresses are as they were.
-/
theorem Step.framed {μ μ' : Store} {e e' : Term} (h : Step μ e μ' e') :
    e.Clean T → Framed T μ → e'.Clean T ∧ Framed T μ' ∧ ∀ l, T l → nth? μ' l = nth? μ l := by
  induction h with
  | op1Eval _ => exact fun _ hf => ⟨trivial, hf, fun _ _ => rfl⟩
  | op2Eval _ => exact fun _ hf => ⟨trivial, hf, fun _ _ => rfl⟩
  | iteTrue => exact fun hc hf => ⟨hc.2.1, hf, fun _ _ => rfl⟩
  | iteFalse => exact fun hc hf => ⟨hc.2.2, hf, fun _ _ => rfl⟩
  | beta _ => exact fun hc hf => ⟨Term.Clean.subst0 hc.1 hc.2, hf, fun _ _ => rfl⟩
  | betaFix _ => exact fun hc hf => ⟨Term.Clean.subst2 hc.1 hc.2 hc.1, hf, fun _ _ => rfl⟩
  | letV _ => exact fun hc hf => ⟨Term.Clean.subst0 hc.2 hc.1, hf, fun _ _ => rfl⟩
  | mkRecNil =>
    intro _ hf
    obtain ⟨f1, n1, e1⟩ := hf.append (o := .record [] []) CellsClean.nil
    exact ⟨n1, f1, e1⟩
  | mkRecCons _ hrr hr hcopy =>
    intro hc hf
    obtain ⟨f1, c1, e1⟩ := hcopy.framed hf (CellsClean.blank _).cons_none
      (.cons_some hc.1 ((hf.clean _ _ (hrr.clean hc.2) hr : CellsClean T _).drop _))
    obtain ⟨f2, n2, e2⟩ := f1.append (o := .record _ _) c1
    exact ⟨n2, f2, fun l hl => by rw [e2 l hl, e1 l hl]⟩
  | mkArgCons _ hrr hr =>
    intro hc hf
    obtain ⟨f1, n1, e1⟩ := hf.append (o := .record _ _)
      (CellsClean.cons_some hc.1 ((hf.clean _ _ (hrr.clean hc.2) hr : CellsClean T _).drop _))
    exact ⟨n1, f1, e1⟩
  | projRead hrr hr _ hk =>
    exact fun hc hf =>
      ⟨hf.clean _ _ (hrr.clean hc) hr _ (nth?_mem _ _ _ hk), hf, fun _ _ => rfl⟩
  | projWrite _ hrr hr _ hd hcopy =>
    intro hc hf
    obtain ⟨f1, c1, e1⟩ := hcopy.framed hf
      ((hf.clean _ _ (hrr.clean hc.1) hr : CellsClean T _).cell hd) (.cons_some hc.2 .nil)
    obtain ⟨f2, e2⟩ := f1.setCell (hrr.clean hc.1) c1.single
    exact ⟨trivial, f2, fun l hl => by rw [e2 l hl, e1 l hl]⟩
  | mkInj _ hcopy =>
    intro hc hf
    obtain ⟨f1, c1, e1⟩ := hcopy.framed hf (.cons_none .nil) (.cons_some hc .nil)
    obtain ⟨f2, n2, e2⟩ := f1.append (o := .variant _ _) c1.head
    exact ⟨n2, f2, fun l hl => by rw [e2 l hl, e1 l hl]⟩
  | caseHere hp =>
    exact fun hc hf => ⟨Term.Clean.subst0 hc.2.1 (hf.clean _ _ hc.1 hp), hf, fun _ _ => rfl⟩
  | caseThere _ _ =>
    exact fun hc hf => ⟨Term.Clean.subst0 hc.2.2 hc.1, hf, fun _ _ => rfl⟩
  | mkNil =>
    intro _ hf
    obtain ⟨f1, n1, e1⟩ := hf.append (o := .array []) CellsClean.nil
    exact ⟨n1, f1, e1⟩
  | mkCons _ hl hcopy =>
    intro hc hf
    obtain ⟨f1, c1, e1⟩ := hcopy.framed hf (CellsClean.blank _).cons_none
      (.cons_some hc.1 (hf.clean _ _ hc.2 hl))
    obtain ⟨f2, n2, e2⟩ := f1.append (o := .array _) c1
    exact ⟨n2, f2, fun l hl => by rw [e2 l hl, e1 l hl]⟩
  | newArray _ =>
    intro _ hf
    obtain ⟨f1, n1, e1⟩ := hf.append (o := .array _) (CellsClean.replicate _)
    exact ⟨n1, f1, e1⟩
  | newArrayZ _ =>
    intro _ hf
    obtain ⟨f1, n1, e1⟩ := hf.append (o := .array _) (CellsClean.replicate_lit _ _)
    exact ⟨n1, f1, e1⟩
  | read hl _ hk =>
    exact fun hc hf => ⟨hf.clean _ _ hc.1 hl _ (nth?_mem _ _ _ hk), hf, fun _ _ => rfl⟩
  | length _ => exact fun _ hf => ⟨trivial, hf, fun _ _ => rfl⟩
  | write _ hl _ hd hcopy =>
    intro hc hf
    obtain ⟨f1, c1, e1⟩ := hcopy.framed hf ((hf.clean _ _ hc.1 hl : CellsClean T _).cell hd)
      (.cons_some hc.2.2 .nil)
    obtain ⟨f2, e2⟩ := f1.setCell hc.1 c1.single
    exact ⟨trivial, f2, fun l hl => by rw [e2 l hl, e1 l hl]⟩
  | cut hl _ _ =>
    intro hc hf
    obtain ⟨f1, e1⟩ := hf.setNth (o := .array _) hc.1
      (fun v hv => (hf.clean _ _ hc.1 hl : CellsClean T _) v (List.mem_of_mem_take hv))
    exact ⟨trivial, f1, e1⟩
  | newFarray =>
    intro _ hf
    obtain ⟨f1, n1, e1⟩ := hf.append (o := .farray _) (CellsClean.replicate _)
    exact ⟨n1, f1, e1⟩
  | newFarrayZ =>
    intro _ hf
    obtain ⟨f1, n1, e1⟩ := hf.append (o := .farray _) (CellsClean.replicate_lit _ _)
    exact ⟨n1, f1, e1⟩
  | newRecord =>
    intro _ hf
    obtain ⟨f1, n1, e1⟩ := hf.append (o := .record _ _) (CellsClean.replicate _)
    exact ⟨n1, f1, e1⟩
  | fread hl _ hk =>
    exact fun hc hf => ⟨hf.clean _ _ hc.1 hl _ (nth?_mem _ _ _ hk), hf, fun _ _ => rfl⟩
  | flength _ => exact fun _ hf => ⟨trivial, hf, fun _ _ => rfl⟩
  | fwrite _ hl _ hd hcopy =>
    intro hc hf
    obtain ⟨f1, c1, e1⟩ := hcopy.framed hf ((hf.clean _ _ hc.1 hl : CellsClean T _).cell hd)
      (.cons_some hc.2.2 .nil)
    obtain ⟨f2, e2⟩ := f1.setCell hc.1 c1.single
    exact ⟨trivial, f2, fun l hl => by rw [e2 l hl, e1 l hl]⟩
  | unrollRoll _ => exact fun hc hf => ⟨hc, hf, fun _ _ => rfl⟩
  | vliftV _ => exact fun hc hf => ⟨hc, hf, fun _ _ => rfl⟩
  | unpackPack _ => exact fun hc hf => ⟨Term.Clean.subst0 hc.2 hc.1, hf, fun _ _ => rfl⟩
  | op1 _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc hf
    exact ⟨h1, h2, h3⟩
  | op2L _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.1 hf
    exact ⟨⟨h1, hc.2⟩, h2, h3⟩
  | op2R _ _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.2 hf
    exact ⟨⟨hc.1, h1⟩, h2, h3⟩
  | ite _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.1 hf
    exact ⟨⟨h1, hc.2.1, hc.2.2⟩, h2, h3⟩
  | appL _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.1 hf
    exact ⟨⟨h1, hc.2⟩, h2, h3⟩
  | appR _ _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.2 hf
    exact ⟨⟨hc.1, h1⟩, h2, h3⟩
  | let_ _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.1 hf
    exact ⟨⟨h1, hc.2⟩, h2, h3⟩
  | recConsL _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.1 hf
    exact ⟨⟨h1, hc.2⟩, h2, h3⟩
  | recConsR _ _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.2 hf
    exact ⟨⟨hc.1, h1⟩, h2, h3⟩
  | argConsL _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.1 hf
    exact ⟨⟨h1, hc.2⟩, h2, h3⟩
  | argConsR _ _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.2 hf
    exact ⟨⟨hc.1, h1⟩, h2, h3⟩
  | proj _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc hf
    exact ⟨h1, h2, h3⟩
  | rsetE _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.1 hf
    exact ⟨⟨h1, hc.2⟩, h2, h3⟩
  | rsetV _ _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.2 hf
    exact ⟨⟨hc.1, h1⟩, h2, h3⟩
  | inj _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc hf
    exact ⟨h1, h2, h3⟩
  | vcase _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.1 hf
    exact ⟨⟨h1, hc.2.1, hc.2.2⟩, h2, h3⟩
  | absurd _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc hf
    exact ⟨h1, h2, h3⟩
  | arrConsL _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.1 hf
    exact ⟨⟨h1, hc.2⟩, h2, h3⟩
  | arrConsR _ _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.2 hf
    exact ⟨⟨hc.1, h1⟩, h2, h3⟩
  | aidxL _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.1 hf
    exact ⟨⟨h1, hc.2⟩, h2, h3⟩
  | aidxR _ _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.2 hf
    exact ⟨⟨hc.1, h1⟩, h2, h3⟩
  | alen _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc hf
    exact ⟨h1, h2, h3⟩
  | anew _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc hf
    exact ⟨h1, h2, h3⟩
  | anewz _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc hf
    exact ⟨h1, h2, h3⟩
  | acellL _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.1 hf
    exact ⟨⟨h1, hc.2⟩, h2, h3⟩
  | acellR _ _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.2 hf
    exact ⟨⟨hc.1, h1⟩, h2, h3⟩
  | cell hl _ hk =>
    exact fun hc hf => ⟨hf.clean _ _ hc.1 hl _ (nth?_mem _ _ _ hk), hf, fun _ _ => rfl⟩
  | @cellNew _ ls _ _ n _ _ _ =>
    intro hc hf
    obtain ⟨f1, n1, e1⟩ := hf.append (o := .record ls (List.replicate ls.length none))
      (CellsClean.replicate _)
    obtain ⟨f2, e2⟩ := f1.setCell (k := n.toInt.toNat) (c := some (.loc μ.length)) hc.1
      (fun v hv => by
        have hv' : Term.loc μ.length = v := Option.some.inj hv
        subst hv'
        exact n1)
    exact ⟨n1, f2, fun l hl => by rw [e2 l hl, e1 l hl]⟩
  | asetA _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.1 hf
    exact ⟨⟨h1, hc.2.1, hc.2.2⟩, h2, h3⟩
  | asetI _ _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.2.1 hf
    exact ⟨⟨hc.1, h1, hc.2.2⟩, h2, h3⟩
  | asetV _ _ _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.2.2 hf
    exact ⟨⟨hc.1, hc.2.1, h1⟩, h2, h3⟩
  | acutA _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.1 hf
    exact ⟨⟨h1, hc.2⟩, h2, h3⟩
  | acutN _ _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.2 hf
    exact ⟨⟨hc.1, h1⟩, h2, h3⟩
  | fidxL _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.1 hf
    exact ⟨⟨h1, hc.2⟩, h2, h3⟩
  | fidxR _ _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.2 hf
    exact ⟨⟨hc.1, h1⟩, h2, h3⟩
  | flen _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc hf
    exact ⟨h1, h2, h3⟩
  | fsetA _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.1 hf
    exact ⟨⟨h1, hc.2.1, hc.2.2⟩, h2, h3⟩
  | fsetI _ _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.2.1 hf
    exact ⟨⟨hc.1, h1, hc.2.2⟩, h2, h3⟩
  | fsetV _ _ _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.2.2 hf
    exact ⟨⟨hc.1, hc.2.1, h1⟩, h2, h3⟩
  | fcopy _ _ _ _ _ => exact fun hc hf => ⟨copyTm_clean hc.1 hc.2.1 _ _, hf, fun _ _ => rfl⟩
  | fcopyA _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.1 hf
    exact ⟨⟨h1, hc.2.1, hc.2.2⟩, h2, h3⟩
  | fcopyS _ _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.2.1 hf
    exact ⟨⟨hc.1, h1, hc.2.2⟩, h2, h3⟩
  | fcopyN _ _ _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.2.2 hf
    exact ⟨⟨hc.1, hc.2.1, h1⟩, h2, h3⟩
  | roll _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc hf
    exact ⟨h1, h2, h3⟩
  | unroll _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc hf
    exact ⟨h1, h2, h3⟩
  | vlift _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc hf
    exact ⟨h1, h2, h3⟩
  | rtail _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc hf
    exact ⟨h1, h2, h3⟩
  | pack _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc hf
    exact ⟨h1, h2, h3⟩
  | unpack _ ih =>
    intro hc hf
    obtain ⟨h1, h2, h3⟩ := ih hc.1 hf
    exact ⟨⟨h1, hc.2⟩, h2, h3⟩

/-- The same of a run. -/
theorem Steps.framed {μ μ' : Store} {e e' : Term} (h : Steps μ e μ' e') :
    e.Clean T → Framed T μ → e'.Clean T ∧ Framed T μ' ∧ ∀ l, T l → nth? μ' l = nth? μ l := by
  induction h with
  | refl => exact fun hc hf => ⟨hc, hf, fun _ _ => rfl⟩
  | step hs _ ih =>
    intro hc hf
    obtain ⟨c1, f1, e1⟩ := hs.framed hc hf
    obtain ⟨c2, f2, e2⟩ := ih c1 f1
    exact ⟨c2, f2, fun l hl => by rw [e2 l hl, e1 l hl]⟩

/-! ## Marking more addresses -/

theorem Term.Clean.mono {T' : Nat → Prop} (h : ∀ l, T' l → T l) :
    ∀ (e : Term), e.Clean T → e.Clean T' := by
  intro e
  induction e <;> intro hc <;> simp only [Term.Clean] at hc ⊢ <;>
    first
    | exact fun h' => hc (h _ h')
    | simp_all

theorem Term.Clean.or {P : Nat → Prop} :
    ∀ (e : Term), e.Clean T → e.Clean P → e.Clean (fun l => T l ∨ P l) := by
  intro e
  induction e <;> intro hc hp <;> simp only [Term.Clean] at hc hp ⊢ <;>
    first
    | exact fun h' => h'.elim hc hp
    | simp_all

theorem CellsClean.mono {T' : Nat → Prop} (h : ∀ l, T' l → T l) {cs : Cells}
    (hc : CellsClean T cs) : CellsClean T' cs := fun v hv => (hc v hv).mono h

theorem CellsClean.or {P : Nat → Prop} {cs : Cells} (hc : CellsClean T cs)
    (hp : CellsClean P cs) : CellsClean (fun l => T l ∨ P l) cs :=
  fun v hv => Term.Clean.or v (hc v hv) (hp v hv)

theorem Obj.Clean.mono {T' : Nat → Prop} (h : ∀ l, T' l → T l) {o : Obj} (hc : o.Clean T) :
    o.Clean T' := by
  cases o with
  | array cs => exact CellsClean.mono h hc
  | farray cs => exact CellsClean.mono h hc
  | record ls cs => exact CellsClean.mono h hc
  | variant l v => exact Term.Clean.mono h v hc

theorem Obj.Clean.or {P : Nat → Prop} {o : Obj} (hc : o.Clean T) (hp : o.Clean P) :
    o.Clean (fun l => T l ∨ P l) := by
  cases o with
  | array cs => exact CellsClean.or hc hp
  | farray cs => exact CellsClean.or hc hp
  | record ls cs => exact CellsClean.or hc hp
  | variant l v => exact Term.Clean.or v hc hp

theorem length_shiftCtx : ∀ (S : Ctx), (shiftCtx S).length = S.length
  | [] => rfl
  | _ :: S => congrArg Nat.succ (length_shiftCtx S)

/-- A term that has a type names only addresses the store typing has. -/
theorem HasType.closed {S Γ : Ctx} {e : Term} {A : Ty} (h : HasType S Γ e A) :
    e.Clean (fun l => S.length ≤ l) := by
  induction h <;>
    first
    | exact Nat.not_le.mpr (lookup_lt ‹_›)
    | simp_all [Term.Clean, length_shiftCtx]

theorem CellsOk.closed {S : Ctx} {cs : Cells} {Ts : List Ty} (h : CellsOk S cs Ts) :
    CellsClean (fun l => S.length ≤ l) cs := by
  induction h with
  | nil => exact .nil
  | unwritten _ ih => exact ih.cons_none
  | written _ ht _ ih => exact ih.cons_some ht.closed

/-- An object of a store that is what its typing says names only addresses of the store. -/
theorem StoreOk.closed {S : Ctx} {μ : Store} {l : Nat} {o : Obj} (hok : StoreOk S μ)
    (hl : nth? μ l = some o) : o.Clean (fun l => μ.length ≤ l) := by
  obtain ⟨A, hA⟩ : ∃ A, lookup S l = some A := by
    rw [lookup_eq_nth?]; exact nth?_of_lt S l (by rw [← hok.1]; exact nth?_lt _ _ _ hl)
  rw [hok.1]
  cases hok.2 _ _ _ hl hA with
  | array h => exact h.closed
  | farray _ h => exact h.closed
  | record _ h => exact h.closed
  | variant _ h => exact h.closed

/--
Marking the objects a run has added: where the objects that were there and
are not marked are as they were, in a store that was what its typing said,
none of them names a new one.
-/
theorem Framed.mark {S : Ctx} {μ μ2 : Store} (hf : Framed T μ) (hok : StoreOk S μ)
    (hlen : μ.length ≤ μ2.length)
    (hsame : ∀ l, l < μ.length → ¬ T l → nth? μ2 l = nth? μ l) :
    Framed (fun l => T l ∨ (μ.length ≤ l ∧ l < μ2.length)) μ2 := by
  refine ⟨fun l o hl h => ?_, fun l hl => ?_⟩
  · have hT : ¬ T l := fun h' => hl (.inl h')
    have hlt : l < μ.length := by
      apply Nat.lt_of_not_le
      intro h'
      exact hl (.inr ⟨h', nth?_lt _ _ _ h⟩)
    rw [hsame l hlt hT] at h
    exact (hf.clean l o hT h).or ((hok.closed h).mono (fun _ h' => h'.1))
  · cases hl with
    | inl h => exact Nat.lt_of_lt_of_le (hf.bound l h) hlen
    | inr h => exact h.2

theorem Term.clean_none : ∀ (e : Term), e.Clean (fun _ => False) := by
  intro e
  induction e <;> simp only [Term.Clean] <;> simp_all

/-- With nothing marked. -/
theorem Framed.none (μ : Store) : Framed (fun _ => False) μ := by
  refine ⟨fun l o _ _ => ?_, fun _ h => h.elim⟩
  cases o with
  | array cs => exact fun v _ => Term.clean_none v
  | farray cs => exact fun v _ => Term.clean_none v
  | record ls cs => exact fun v _ => Term.clean_none v
  | variant l v => exact Term.clean_none v

/-- Writing a cell of a marked object. -/
theorem Framed.setCell_marked {μ : Store} {l k : Nat} {c : Option Term} (hf : Framed T μ)
    (hl : T l) : Framed T (HobbesCore.setCell μ l k c) := by
  unfold HobbesCore.setCell
  cases h : nth? μ l with
  | none => exact hf
  | some o =>
    refine ⟨fun l' o' hl' h' => ?_, fun l' hl' => by rw [length_setNth]; exact hf.bound l' hl'⟩
    rw [nth?_setNth_ne μ l l' _ (fun e => hl' (e ▸ hl))] at h'
    exact hf.clean l' o' hl' h'

/-! ## Where a run has got to -/

/-- Two runs of a term: one is the start of the other. -/
theorem Steps.split {μ μ1 : Store} {e e1 : Term} (h : Steps μ e μ1 e1) :
    ∀ {μ' : Store} {e' : Term}, Steps μ e μ' e' → Steps μ' e' μ1 e1 ∨ Steps μ1 e1 μ' e' := by
  induction h with
  | refl => exact fun h' => .inr h'
  | step hs rest ih =>
    intro _ _ h'
    cases h' with
    | refl => exact .inl (.step hs rest)
    | step hs' rest' => obtain ⟨rfl, rfl⟩ := hs.det hs'; exact ih rest'

/-- A run that has got to where the term is about to fail has passed every point of a run of it. -/
theorem Steps.past {μ μ1 μ' : Store} {e e1 e' : Term} {q : FaultKind} (h : Steps μ e μ1 e1)
    (h' : Steps μ e μ' e') (hf : Fault q μ' e') : Steps μ1 e1 μ' e' := by
  cases h.split h' with
  | inl h2 =>
    cases h2 with
    | refl => exact .refl
    | step hs _ => exact (hf.no_step hs).elim
  | inr h2 => exact h2

/-- And so has one that has got to a value. -/
theorem Steps.past_value {μ μ1 μ' : Store} {e e1 e' : Term} (h : Steps μ e μ1 e1)
    (h' : Steps μ e μ' e') (hv : Value e') : Steps μ1 e1 μ' e' := by
  cases h.split h' with
  | inl h2 =>
    cases h2 with
    | refl => exact .refl
    | step hs _ => exact (hv.no_step hs).elim
  | inr h2 => exact h2

/-- A run of `let x = e in b` is a run of `e`, or one of `e` to a value and then the rest. -/
theorem Steps.inv_let {μ μ' : Store} {e b u : Term} (h : Steps μ (.let_ e b) μ' u) :
    (∃ e', u = .let_ e' b ∧ Steps μ e μ' e') ∨
    (∃ μv v, Value v ∧ Steps μ e μv v ∧ Steps μv (.let_ v b) μ' u) := by
  generalize hx : Term.let_ e b = x at h
  induction h generalizing e with
  | refl => subst hx; exact .inl ⟨e, rfl, .refl⟩
  | step hs rest ih =>
    subst hx
    cases hs with
    | letV hv => exact .inr ⟨_, e, hv, .refl, .step (.letV hv) rest⟩
    | let_ hs' =>
      cases ih rfl with
      | inl h =>
        obtain ⟨e'', rfl, hr⟩ := h
        exact .inl ⟨e'', rfl, .step hs' hr⟩
      | inr h =>
        obtain ⟨μv, v, hv, hr, hk⟩ := h
        exact .inr ⟨μv, v, hv, .step hs' hr, hk⟩

/-- The same of the value an array's cell is written with. -/
theorem Steps.inv_asetV {μ μ' : Store} {k : Bounds} {a i t u : Term} (ha : Value a)
    (hi : Value i) (h : Steps μ (.aset k a i t) μ' u) :
    (∃ t', u = .aset k a i t' ∧ Steps μ t μ' t') ∨
    (∃ μv v, Value v ∧ Steps μ t μv v ∧ Steps μv (.aset k a i v) μ' u) := by
  generalize hx : Term.aset k a i t = x at h
  induction h generalizing t with
  | refl => subst hx; exact .inl ⟨t, rfl, .refl⟩
  | step hs rest ih =>
    subst hx
    cases hs with
    | write hv _ _ _ _ => exact .inr ⟨_, t, hv, .refl, .step (.write hv ‹_› ‹_› ‹_› ‹_›) rest⟩
    | asetA hs' => exact (ha.no_step hs').elim
    | asetI _ hs' => exact (hi.no_step hs').elim
    | asetV _ _ hs' =>
      cases ih rfl with
      | inl h =>
        obtain ⟨t'', rfl, hr⟩ := h
        exact .inl ⟨t'', rfl, .step hs' hr⟩
      | inr h =>
        obtain ⟨μv, v, hv, hr, hk⟩ := h
        exact .inr ⟨μv, v, hv, .step hs' hr, hk⟩

/-! ## What no run undoes -/

theorem ArrLe.written {cs cs' : Cells} (h : ArrLe cs cs') (hw : Written cs) : Written cs' := by
  intro m hm
  obtain ⟨v, hv⟩ := hw m (by rw [← h.1]; exact hm)
  exact h.2 m v hv

theorem arr_ne {μ : Store} {l c : Nat} {cs : Cells} {o : Obj} (hl : nth? μ l = some (.array cs))
    (hc : nth? μ c = some o) (ho : ∀ cs', o ≠ .array cs') : l ≠ c := by
  intro e
  subst e
  rw [hl] at hc
  exact ho cs (Option.some.inj hc).symm

/-- Storing values changes no array. -/
theorem CopyAll.arrays {μ μ' : Store} {ds ss rs : Cells} (h : CopyAll μ ds ss μ' rs) :
    ∀ (l : Nat) (cs : Cells), nth? μ l = some (.array cs) → nth? μ' l = some (.array cs) := by
  induction h with
  | nil => exact fun _ _ h => h
  | unwritten _ ih => exact ih
  | shared _ _ ih => exact ih
  | recNew _ _ _ _ ih1 ih2 =>
    exact fun l cs hl => ih2 l cs (nth?_append_left _ _ _ _ (ih1 l cs hl))
  | recInto _ _ _ hdst _ _ ih1 ih2 =>
    intro l cs hl
    have hne := arr_ne hl hdst (fun _ h => by cases h)
    exact ih2 l cs (by rw [nth?_setNth_ne _ _ l _ hne]; exact ih1 l cs hl)
  | farrNew _ _ _ ih1 ih2 =>
    exact fun l cs hl => ih2 l cs (nth?_append_left _ _ _ _ (ih1 l cs hl))
  | farrInto _ hdst _ _ ih1 ih2 =>
    intro l cs hl
    have hne := arr_ne hl hdst (fun _ h => by cases h)
    exact ih2 l cs (by rw [nth?_setNth_ne _ _ l _ hne]; exact ih1 l cs hl)
  | varNew _ _ _ ih1 ih2 =>
    exact fun l cs hl => ih2 l cs (nth?_append_left _ _ _ _ (ih1 l cs hl))
  | varInto _ hdst _ _ ih1 ih2 =>
    intro l cs hl
    have hne := arr_ne hl hdst (fun _ h => by cases h)
    exact ih2 l cs (by rw [nth?_setNth_ne _ _ l _ hne]; exact ih1 l cs hl)
  | varOver _ _ _ _ _ ih1 ih2 =>
    exact fun l cs hl => ih2 l cs (nth?_append_left _ _ _ _ (ih1 l cs hl))

/-- What is stored in a cell is there after. -/
theorem CopyAll.written_cell {μ μ' : Store} {d c : Option Term} {v : Term}
    (h : CopyAll μ [d] [some v] μ' [c]) : ∃ v', c = some v' := by
  cases h <;> exact ⟨_, rfl⟩

theorem ArrLe.setNth {cs : Cells} {k : Nat} {v : Term} : ArrLe cs (setNth cs k (some v)) := by
  refine ⟨length_setNth cs k _, fun m w h => ?_⟩
  by_cases hm : m = k
  · subst hm; exact ⟨v, nth?_setNth_eq cs m _ (nth?_lt _ _ _ h)⟩
  · rw [nth?_setNth_ne cs k m _ hm]; exact ⟨w, h⟩

/--
No step but an `unsafeSetLength` shortens an array or leaves a cell of one
unwritten that was written: every array of the store is still there after it,
as long, with at least the cells written.
-/
theorem Step.kept_or_cut (R : Term → Prop) {μ μ' : Store} {e e' : Term} (h : Step μ e μ' e') :
    Kept μ μ' ∨ e.cutOk R = false := by
  induction h with
  | op1Eval _ => exact .inl fun l cs hl => ⟨cs, hl, .refl cs⟩
  | op2Eval _ => exact .inl fun l cs hl => ⟨cs, hl, .refl cs⟩
  | iteTrue => exact .inl fun l cs hl => ⟨cs, hl, .refl cs⟩
  | iteFalse => exact .inl fun l cs hl => ⟨cs, hl, .refl cs⟩
  | beta _ => exact .inl fun l cs hl => ⟨cs, hl, .refl cs⟩
  | betaFix _ => exact .inl fun l cs hl => ⟨cs, hl, .refl cs⟩
  | letV _ => exact .inl fun l cs hl => ⟨cs, hl, .refl cs⟩
  | projRead _ _ _ => exact .inl fun l cs hl => ⟨cs, hl, .refl cs⟩
  | caseHere _ => exact .inl fun l cs hl => ⟨cs, hl, .refl cs⟩
  | caseThere _ _ => exact .inl fun l cs hl => ⟨cs, hl, .refl cs⟩
  | read _ _ _ => exact .inl fun l cs hl => ⟨cs, hl, .refl cs⟩
  | length _ => exact .inl fun l cs hl => ⟨cs, hl, .refl cs⟩
  | fread _ _ _ => exact .inl fun l cs hl => ⟨cs, hl, .refl cs⟩
  | flength _ => exact .inl fun l cs hl => ⟨cs, hl, .refl cs⟩
  | unrollRoll _ => exact .inl fun l cs hl => ⟨cs, hl, .refl cs⟩
  | vliftV _ => exact .inl fun l cs hl => ⟨cs, hl, .refl cs⟩
  | unpackPack _ => exact .inl fun l cs hl => ⟨cs, hl, .refl cs⟩
  | mkRecNil => exact .inl fun l cs hl => ⟨cs, nth?_append_left _ _ _ _ hl, .refl cs⟩
  | mkArgCons _ _ _ => exact .inl fun l cs hl => ⟨cs, nth?_append_left _ _ _ _ hl, .refl cs⟩
  | mkNil => exact .inl fun l cs hl => ⟨cs, nth?_append_left _ _ _ _ hl, .refl cs⟩
  | newArray _ => exact .inl fun l cs hl => ⟨cs, nth?_append_left _ _ _ _ hl, .refl cs⟩
  | newArrayZ _ => exact .inl fun l cs hl => ⟨cs, nth?_append_left _ _ _ _ hl, .refl cs⟩
  | cell _ _ _ => exact .inl fun l cs hl => ⟨cs, hl, .refl cs⟩
  | @cellNew _ _ l0 cs0 _ hl0 _ _ =>
    refine .inl fun l cs hl => ?_
    by_cases hne : l = l0
    · subst hne
      rw [hl0] at hl; cases hl
      exact ⟨_, nth?_setCell_array (nth?_append_left _ _ _ _ hl0), ArrLe.setNth⟩
    · exact ⟨cs, by rw [nth?_setCell_ne hne]; exact nth?_append_left _ _ _ _ hl, .refl cs⟩
  | newFarray => exact .inl fun l cs hl => ⟨cs, nth?_append_left _ _ _ _ hl, .refl cs⟩
  | newFarrayZ => exact .inl fun l cs hl => ⟨cs, nth?_append_left _ _ _ _ hl, .refl cs⟩
  | newRecord => exact .inl fun l cs hl => ⟨cs, nth?_append_left _ _ _ _ hl, .refl cs⟩
  | mkRecCons _ _ _ hcopy =>
    exact .inl fun l cs hl => ⟨cs, nth?_append_left _ _ _ _ (hcopy.arrays l cs hl), .refl cs⟩
  | mkInj _ hcopy =>
    exact .inl fun l cs hl => ⟨cs, nth?_append_left _ _ _ _ (hcopy.arrays l cs hl), .refl cs⟩
  | mkCons _ _ hcopy =>
    exact .inl fun l cs hl => ⟨cs, nth?_append_left _ _ _ _ (hcopy.arrays l cs hl), .refl cs⟩
  | projWrite _ _ hr _ _ hcopy =>
    refine .inl fun l cs hl => ?_
    have hne := arr_ne hl hr (fun _ h => by cases h)
    exact ⟨cs, by rw [nth?_setCell_ne hne]; exact hcopy.arrays l cs hl, .refl cs⟩
  | fwrite _ hr _ _ hcopy =>
    refine .inl fun l cs hl => ?_
    have hne := arr_ne hl hr (fun _ h => by cases h)
    exact ⟨cs, by rw [nth?_setCell_ne hne]; exact hcopy.arrays l cs hl, .refl cs⟩
  | @write _ _ l0 cs0 _ _ _ _ _ hl0 _ _ hcopy =>
    refine .inl fun l cs hl => ?_
    by_cases hne : l = l0
    · subst hne
      rw [hl0] at hl; cases hl
      obtain ⟨v', rfl⟩ := hcopy.written_cell
      exact ⟨_, nth?_setCell_array (hcopy.arrays l _ hl0), ArrLe.setNth⟩
    · exact ⟨cs, by rw [nth?_setCell_ne hne]; exact hcopy.arrays l cs hl, .refl cs⟩
  | op1 _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | op2L _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | ite _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | appL _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | let_ _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | recConsL _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | argConsL _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | proj _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | rsetE _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | inj _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | vcase _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | absurd _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | arrConsL _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | aidxL _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | alen _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | anew _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | anewz _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | acellL _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | acellR _ _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | asetA _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | fidxL _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | flen _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | fsetA _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | roll _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | unroll _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | vlift _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | rtail _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | pack _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | unpack _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | op2R _ _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | appR _ _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | recConsR _ _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | argConsR _ _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | rsetV _ _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | arrConsR _ _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | aidxR _ _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | asetI _ _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | fidxR _ _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | fsetI _ _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | asetV _ _ _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | fsetV _ _ _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | fcopy _ _ _ _ _ => exact .inl fun l cs hl => ⟨cs, hl, .refl cs⟩
  | fcopyA _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | fcopyS _ _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | fcopyN _ _ _ ih => exact ih.imp id (fun h => by simp [Term.cutOk, h])
  | cut _ _ _ => exact .inr rfl
  | acutA _ _ => exact .inr rfl
  | acutN _ _ _ => exact .inr rfl

theorem Step.arrays_or_cut {μ μ' : Store} {e e' : Term} (h : Step μ e μ' e') :
    (∀ (l : Nat) (cs : Cells), nth? μ l = some (.array cs) →
      ∃ cs', nth? μ' l = some (.array cs') ∧ ArrLe cs cs') ∨ e.noCut = false := by
  rcases h.kept_or_cut (fun _ => False) with h | h
  · exact .inl h
  · right
    cases hn : e.noCut
    · rfl
    · rw [cutOk_of_noCut e hn] at h; cases h

/-- A term that is written out has no `unsafeSetLength` in it. -/
syntax "nocut" : tactic
macro_rules | `(tactic| nocut) => `(tactic| first
  | rfl
  | (simp [Term.noCut, unfolds]; done)
  | (simp_all [Term.noCut, unfolds]; done))

/-- What a store that holds no `unsafeSetLength` has in a record's cell has none. -/
theorem StoreNoCut.recCell {μ : Store} {a k : Nat} {ls : List String} {cs : Cells} {v : Term}
    (h : StoreNoCut μ) (ha : nth? μ a = some (.record ls cs)) (hk : nth? cs k = some (some v)) :
    v.noCut = true :=
  cellsNoCut_nth cs k v (h a _ ha) hk

/-- So no step of a term with no `unsafeSetLength` in it does. -/
theorem Step.arrays {μ μ' : Store} {e e' : Term} (h : Step μ e μ' e') (hn : e.noCut = true) :
    ∀ (l : Nat) (cs : Cells), nth? μ l = some (.array cs) →
      ∃ cs', nth? μ' l = some (.array cs') ∧ ArrLe cs cs' := by
  rcases h.arrays_or_cut with h | h
  · exact h
  · rw [hn] at h; cases h

/-- Nor does a run of one, in a store that holds no such term. -/
theorem Steps.arrays {μ μ' : Store} {e e' : Term} (h : Steps μ e μ' e') :
    e.noCut = true → StoreNoCut μ → ∀ (l : Nat) (cs : Cells), nth? μ l = some (.array cs) →
      ∃ cs', nth? μ' l = some (.array cs') ∧ ArrLe cs cs' := by
  induction h with
  | refl => exact fun _ _ l cs hl => ⟨cs, hl, .refl cs⟩
  | step hs _ ih =>
    intro hn hμ l cs hl
    obtain ⟨cs1, h1, le1⟩ := hs.arrays hn l cs hl
    obtain ⟨hn', hμ'⟩ := hs.noCut hn hμ
    obtain ⟨cs2, h2, le2⟩ := ih hn' hμ' l cs1 h1
    exact ⟨cs2, h2, le1.trans le2⟩

/-! ## Runs that have stopped -/

/-- The term takes no step: it is a value, or about to fail. -/
def Stuck (μ : Store) (e : Term) : Prop := ∀ μ' e', ¬ Step μ e μ' e'

theorem Fault.stuck {q : FaultKind} {μ : Store} {e : Term} (h : Fault q μ e) : Stuck μ e :=
  fun _ _ => h.no_step

theorem Value.stuck {μ : Store} {v : Term} (h : Value v) : Stuck μ v := fun _ _ => h.no_step

/-- A run that has stopped has passed every point of a run of the term. -/
theorem Steps.past_stuck {μ μ1 μ' : Store} {e e1 e' : Term} (h : Steps μ e μ1 e1)
    (h' : Steps μ e μ' e') (hs : Stuck μ' e') : Steps μ1 e1 μ' e' := by
  cases h.split h' with
  | inl h2 =>
    cases h2 with
    | refl => exact .refl
    | step hs' _ => exact (hs _ _ hs').elim
  | inr h2 => exact h2

/--
A run of `let _ = (r[n] <- t) in b` is a run of `t`, or `t` has a run to a
value.
-/
theorem Steps.inv_let_aset {μ μ' : Store} {k : Bounds} {r : Nat} {n : Const} {t b u : Term}
    (h : Steps μ (.let_ (.aset k (.loc r) (.lit n) t) b) μ' u) :
    (∃ t', u = .let_ (.aset k (.loc r) (.lit n) t') b ∧ Steps μ t μ' t') ∨
    (∃ μv w, Value w ∧ Steps μ t μv w) := by
  cases h.inv_let with
  | inl h1 =>
    obtain ⟨e', rfl, hr⟩ := h1
    cases hr.inv_asetV .loc .lit with
    | inl h2 =>
      obtain ⟨t', rfl, ht⟩ := h2
      exact .inl ⟨t', rfl, ht⟩
    | inr h2 =>
      obtain ⟨μv, w, hw, hcb, _⟩ := h2
      exact .inr ⟨μv, w, hw, hcb⟩
  | inr h1 =>
    obtain ⟨μv, v, hv, hr, _⟩ := h1
    cases hr.inv_asetV .loc .lit with
    | inl h2 =>
      obtain ⟨t', rfl, _⟩ := h2
      cases hv
    | inr h2 =>
      obtain ⟨μw, w, hw, hcb, _⟩ := h2
      exact .inr ⟨μw, w, hw, hcb⟩

theorem Ext.nth_eq {μ μ' : Store} (h : Ext μ μ') {l : Nat} (hl : l < μ.length) :
    nth? μ' l = nth? μ l := by
  obtain ⟨ys, rfl⟩ := h
  exact nth?_append_lt μ ys hl

theorem Ext.length_le {μ μ' : Store} (h : Ext μ μ') : μ.length ≤ μ'.length := by
  obtain ⟨ys, rfl⟩ := h
  rw [List.length_append]; exact Nat.le_add_right _ _

theorem length_setCell (μ : Store) (l k : Nat) (c : Option Term) :
    (setCell μ l k c).length = μ.length := by
  unfold setCell
  split
  · exact length_setNth _ _ _
  · rfl

end HobbesCore
