/-
What comparing every index with the length of its array buys: a program
whose indexes are all checked never reads or writes outside an array.
-/
import HobbesCore.Soundness

namespace HobbesCore

/-- Every index in the term is a checked one. -/
def Term.boundsChecked : Term → Bool
  | .var _ => true
  | .lit _ => true
  | .op1 _ a => a.boundsChecked
  | .op2 _ a b => a.boundsChecked && b.boundsChecked
  | .ite c t e => c.boundsChecked && t.boundsChecked && e.boundsChecked
  | .lam b => b.boundsChecked
  | .fixfn b => b.boundsChecked
  | .app f a => f.boundsChecked && a.boundsChecked
  | .let_ e b => e.boundsChecked && b.boundsChecked
  | .recNil => true
  | .recCons _ e r => e.boundsChecked && r.boundsChecked
  | .argCons _ e r => e.boundsChecked && r.boundsChecked
  | .proj e _ => e.boundsChecked
  | .rset e _ v => e.boundsChecked && v.boundsChecked
  | .inj _ e => e.boundsChecked
  | .vcase e _ b r => e.boundsChecked && b.boundsChecked && r.boundsChecked
  | .absurd e => e.boundsChecked
  | .arrNil => true
  | .arrCons e a => e.boundsChecked && a.boundsChecked
  | .aidx k a i => k = .checked && a.boundsChecked && i.boundsChecked
  | .alen a => a.boundsChecked
  | .anew n => n.boundsChecked
  | .anewz _ n => n.boundsChecked
  | .acell k _ a i => k = .checked && a.boundsChecked && i.boundsChecked
  | .aset k a i v => k = .checked && a.boundsChecked && i.boundsChecked && v.boundsChecked
  | .acut _ _ => false
  | .fnew _ => true
  | .fnewz _ _ => true
  | .rnew _ => true
  | .flen a => a.boundsChecked
  | .fidx k a i => k = .checked && a.boundsChecked && i.boundsChecked
  | .fset k a i v => k = .checked && a.boundsChecked && i.boundsChecked && v.boundsChecked
  | .fcopy k a s n => k = .checked && a.boundsChecked && s.boundsChecked && n.boundsChecked
  | .loc _ => true
  | .roll e => e.boundsChecked
  | .unroll e => e.boundsChecked
  | .vlift e => e.boundsChecked
  | .rtail e => e.boundsChecked
  | .pack e => e.boundsChecked
  | .unpack e b => e.boundsChecked && b.boundsChecked

/-- Every value written to the cells has only checked indexes. -/
def cellsChecked : Cells → Bool
  | [] => true
  | none :: cs => cellsChecked cs
  | some v :: cs => v.boundsChecked && cellsChecked cs

/-- Every value in the object has only checked indexes. -/
def Obj.checked : Obj → Bool
  | .array cs => cellsChecked cs
  | .farray cs => cellsChecked cs
  | .record _ cs => cellsChecked cs
  | .variant _ v => v.boundsChecked

/-- Every value in the store has only checked indexes. -/
def StoreChecked (μ : Store) : Prop :=
  ∀ (l : Nat) (o : Obj), nth? μ l = some o → o.checked = true

theorem storeChecked_empty : StoreChecked [] :=
  fun _ _ h => (nth?_nil h).elim

theorem cellsChecked_nth : ∀ (cs : Cells) (k : Nat) (v : Term),
    cellsChecked cs = true → nth? cs k = some (some v) → v.boundsChecked = true
  | [], _, _, _, h => (nth?_nil h).elim
  | none :: _, 0, _, _, h => by cases h
  | some _ :: _, 0, _, hc, h => by
    cases h
    simp [cellsChecked] at hc
    exact hc.1
  | none :: cs, k + 1, v, hc, h => cellsChecked_nth cs k v hc h
  | some _ :: cs, k + 1, v, hc, h => by
    simp [cellsChecked] at hc
    exact cellsChecked_nth cs k v hc.2 h

theorem cellsChecked_setNth : ∀ (cs : Cells) (k : Nat) (c : Option Term),
    cellsChecked cs = true → cellsChecked [c] = true → cellsChecked (setNth cs k c) = true
  | [], _, _, _, _ => rfl
  | d :: cs, 0, c, hc, h => by
    cases d <;> cases c <;> simp_all [cellsChecked, setNth]
  | d :: cs, k + 1, c, hc, h => by
    have ih := cellsChecked_setNth cs k c
    cases d <;> simp_all [cellsChecked, setNth]

theorem cellsChecked_replicate : ∀ (n : Nat), cellsChecked (List.replicate n none) = true
  | 0 => rfl
  | n + 1 => cellsChecked_replicate n

theorem cellsChecked_replicate_lit (c : Const) : ∀ (n : Nat),
    cellsChecked (List.replicate n (some (.lit c))) = true
  | 0 => rfl
  | n + 1 => by simp [List.replicate_succ, cellsChecked, Term.boundsChecked, cellsChecked_replicate_lit c n]

/--
A term with only checked indexes is not about to read or write outside an
array, whatever the store holds.
-/
theorem boundsChecked_no_outOfBounds {q : FaultKind} {μ : Store} {e : Term} (h : Fault q μ e) :
    e.boundsChecked = true → q ≠ .outOfBounds := by
  induction h with
  | @readIndex _ k _ _ _ _ _ =>
    intro hc; cases k
    · simp [Bounds.fault]
    · simp [Term.boundsChecked] at hc
  | @writeIndex _ k _ _ _ _ _ _ _ =>
    intro hc; cases k
    · simp [Bounds.fault]
    · simp [Term.boundsChecked] at hc
  | @freadIndex _ k _ _ _ _ _ =>
    intro hc; cases k
    · simp [Bounds.fault]
    · simp [Term.boundsChecked] at hc
  | @fwriteIndex _ k _ _ _ _ _ _ _ =>
    intro hc; cases k
    · simp [Bounds.fault]
    · simp [Term.boundsChecked] at hc
  | @fcopyCount _ k _ _ _ _ _ _ _ _ =>
    intro hc; cases k
    · simp [Bounds.fault]
    · simp [Term.boundsChecked] at hc
  | cutLength _ _ => intro hc; simp [Term.boundsChecked] at hc
  | acutA _ _ => intro hc; simp [Term.boundsChecked] at hc
  | acutN _ _ _ => intro hc; simp [Term.boundsChecked] at hc
  | readUnwritten _ _ _ => intro _; simp
  | freadUnwritten _ _ _ => intro _; simp
  | projUnwritten _ _ _ => intro _; simp
  | newNegative _ => intro _; simp
  | newNegativeZ _ => intro _; simp
  | @cellIndex _ k _ _ _ _ _ _ =>
    intro hc; cases k
    · simp [Bounds.fault]
    · simp [Term.boundsChecked] at hc
  | consFull _ _ _ => intro _; simp
  | op2Undefined _ => intro _; simp
  | _ => intro hc; simp [Term.boundsChecked] at hc; simp_all

theorem cellsChecked_drop : ∀ (cs : Cells) (k : Nat),
    cellsChecked cs = true → cellsChecked (cs.drop k) = true
  | _, 0, h => h
  | [], _ + 1, _ => rfl
  | none :: cs, k + 1, h => cellsChecked_drop cs k (by simpa [cellsChecked] using h)
  | some v :: cs, k + 1, h => cellsChecked_drop cs k (by simp [cellsChecked] at h; exact h.2)

theorem cellsChecked_take_append : ∀ (cs cs1 : Cells) (j : Nat),
    cellsChecked cs = true → cellsChecked cs1 = true → cellsChecked (cs.take j ++ cs1) = true
  | _, _, 0, _, h1 => by simpa using h1
  | [], _, _ + 1, _, h1 => by simpa using h1
  | none :: cs, cs1, j + 1, h, h1 => by simpa [cellsChecked] using cellsChecked_take_append cs cs1 j (by simpa [cellsChecked] using h) h1
  | some v :: cs, cs1, j + 1, h, h1 => by
    simp [cellsChecked] at h
    simpa [cellsChecked, h.1] using cellsChecked_take_append cs cs1 j h.2 h1

theorem RecRef.checked {v : Term} {a k : Nat} (h : RecRef v a k) : v.boundsChecked = true := by
  induction h with
  | loc => rfl
  | tail _ ih => simpa [Term.boundsChecked] using ih

theorem copyTm_boundsChecked (l r : Nat) : ∀ (m i : Nat), (copyTm l r i m).boundsChecked = true
  | 0, _ => rfl
  | m + 1, i => by simp [copyTm, Term.boundsChecked, copyTm_boundsChecked l r m (i + 1)]

theorem boundsChecked_rename (e : Term) :
    ∀ (ξ : Nat → Nat), (e.rename ξ).boundsChecked = e.boundsChecked := by
  induction e <;> intro ξ <;> simp_all [Term.rename, Term.boundsChecked]

theorem boundsChecked_upTm {σ : Nat → Term} (h : ∀ x, (σ x).boundsChecked = true) :
    ∀ x, (upTm σ x).boundsChecked = true := by
  intro x
  cases x with
  | zero => rfl
  | succ n => simp [upTm, boundsChecked_rename, h n]

theorem boundsChecked_subst (e : Term) :
    ∀ (σ : Nat → Term), (∀ x, (σ x).boundsChecked = true) → e.boundsChecked = true →
      (e.subst σ).boundsChecked = true := by
  induction e with
  | var x => intro σ hσ _; exact hσ x
  | fixfn b ih =>
    intro σ hσ hc; exact ih _ (boundsChecked_upTm (boundsChecked_upTm hσ)) hc
  | _ =>
    intro σ hσ hc
    (try simp [Term.subst, Term.boundsChecked] at hc ⊢) <;> (try simp_all [boundsChecked_upTm])

theorem boundsChecked_subst0 {b v : Term} (hb : b.boundsChecked = true)
    (hv : v.boundsChecked = true) : (b.subst0 v).boundsChecked = true :=
  boundsChecked_subst b _ (fun x => by cases x <;> simp [instTm, Term.boundsChecked, hv]) hb

theorem StoreChecked.alloc {μ : Store} {o : Obj} (hμ : StoreChecked μ)
    (ho : o.checked = true) : StoreChecked (μ ++ [o]) := by
  intro l o' hl
  by_cases hlt : l < μ.length
  · obtain ⟨c, hc⟩ := nth?_of_lt μ l hlt
    rw [nth?_append_left μ [o] l c hc] at hl
    cases hl
    exact hμ l _ hc
  · have hlen := nth?_lt _ _ _ hl
    simp at hlen
    have : l = μ.length := by omega
    subst this
    rw [nth?_append_length] at hl
    cases hl
    exact ho

theorem StoreChecked.set {μ : Store} {l : Nat} {o : Obj} (hμ : StoreChecked μ)
    (ho : o.checked = true) : StoreChecked (setNth μ l o) := by
  intro l' o' hl'
  rcases nth?_setNth _ _ _ l' o' hl' with ⟨_, h2⟩ | hold
  · subst h2
    exact ho
  · exact hμ _ _ hold

theorem StoreChecked.setCell {μ : Store} {l k : Nat} {c : Option Term} (hμ : StoreChecked μ)
    (hc : cellsChecked [c] = true) : StoreChecked (setCell μ l k c) := by
  unfold HobbesCore.setCell
  split
  · next o ho =>
    refine hμ.set ?_
    have := hμ _ _ ho
    cases o with
    | array cs => exact cellsChecked_setNth cs k c this hc
    | farray cs => exact cellsChecked_setNth cs k c this hc
    | record ls cs => exact cellsChecked_setNth cs k c this hc
    | variant l v => exact this
  · exact hμ

/-- Storing values with only checked indexes leaves a store of such values. -/
theorem CopyAll.checked {μ μ' : Store} {ds ss rs : Cells} (h : CopyAll μ ds ss μ' rs) :
    StoreChecked μ → cellsChecked ss = true → StoreChecked μ' ∧ cellsChecked rs = true := by
  induction h with
  | nil => intro hμ _; exact ⟨hμ, rfl⟩
  | unwritten _ ih => intro hμ hc; exact ih hμ hc
  | shared _ _ ih =>
    intro hμ hc
    simp [cellsChecked] at hc
    obtain ⟨h1, h2⟩ := ih hμ hc.2
    exact ⟨h1, by simp [cellsChecked, hc.1, h2]⟩
  | recNew _ hs _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsChecked] at hc
    obtain ⟨h1, h2⟩ := ih1 hμ (cellsChecked_drop _ _ (hμ _ _ hs))
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc h2) hc.2
    exact ⟨h3, by simp [cellsChecked, Term.boundsChecked, h4]⟩
  | recInto _ hd hs hc0 _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsChecked] at hc
    obtain ⟨h1, h2⟩ := ih1 hμ (cellsChecked_drop _ _ (hμ _ _ hs))
    obtain ⟨h3, h4⟩ := ih2 (h1.set (cellsChecked_take_append _ _ _ (hμ _ _ hc0) h2)) hc.2
    exact ⟨h3, by simp [cellsChecked, hd.checked, h4]⟩
  | farrNew hs _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsChecked] at hc
    obtain ⟨h1, h2⟩ := ih1 hμ (hμ _ _ hs)
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc h2) hc.2
    exact ⟨h3, by simp [cellsChecked, Term.boundsChecked, h4]⟩
  | farrInto hs _ _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsChecked] at hc
    obtain ⟨h1, h2⟩ := ih1 hμ (hμ _ _ hs)
    obtain ⟨h3, h4⟩ := ih2 (h1.set h2) hc.2
    exact ⟨h3, by simp [cellsChecked, Term.boundsChecked, h4]⟩
  | varNew hs _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsChecked] at hc
    have hv := hμ _ _ hs
    obtain ⟨h1, h2⟩ := ih1 hμ (by simpa [cellsChecked, Obj.checked] using hv)
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc (by simpa [cellsChecked, Obj.checked] using h2)) hc.2
    exact ⟨h3, by simp [cellsChecked, Term.boundsChecked, h4]⟩
  | varInto hs _ _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsChecked] at hc
    have hv := hμ _ _ hs
    obtain ⟨h1, h2⟩ := ih1 hμ (by simpa [cellsChecked, Obj.checked] using hv)
    obtain ⟨h3, h4⟩ := ih2 (h1.set (by simpa [cellsChecked, Obj.checked] using h2)) hc.2
    exact ⟨h3, by simp [cellsChecked, Term.boundsChecked, h4]⟩
  | varOver hs _ _ _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsChecked] at hc
    have hv := hμ _ _ hs
    obtain ⟨h1, h2⟩ := ih1 hμ (by simpa [cellsChecked, Obj.checked] using hv)
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc (by simpa [cellsChecked, Obj.checked] using h2)) hc.2
    exact ⟨h3, by simp [cellsChecked, Term.boundsChecked, h4]⟩

/--
One step keeps it so: it leaves a term with only checked indexes, and a store
that holds only such values.
-/
theorem Step.boundsChecked {μ μ' : Store} {e e' : Term} (hs : Step μ e μ' e') :
    e.boundsChecked = true → StoreChecked μ → e'.boundsChecked = true ∧ StoreChecked μ' := by
  induction hs with
  | op1Eval _ => intro _ hμ; exact ⟨rfl, hμ⟩
  | op2Eval _ => intro _ hμ; exact ⟨rfl, hμ⟩
  | iteTrue => intro hc hμ; simp [Term.boundsChecked] at hc; exact ⟨hc.1, hμ⟩
  | iteFalse => intro hc hμ; simp [Term.boundsChecked] at hc; exact ⟨hc.2, hμ⟩
  | beta _ =>
    intro hc hμ; simp [Term.boundsChecked] at hc
    exact ⟨boundsChecked_subst0 hc.1 hc.2, hμ⟩
  | betaFix _ =>
    intro hc hμ; simp [Term.boundsChecked] at hc
    refine ⟨boundsChecked_subst _ _ (fun x => ?_) hc.1, hμ⟩
    match x with
    | 0 => exact hc.2
    | 1 => exact hc.1
    | n + 2 => rfl
  | letV _ =>
    intro hc hμ; simp [Term.boundsChecked] at hc
    exact ⟨boundsChecked_subst0 hc.2 hc.1, hμ⟩
  | mkRecNil => intro _ hμ; exact ⟨rfl, hμ.alloc rfl⟩
  | mkRecCons _ _ hr hcp =>
    intro hc hμ; simp [Term.boundsChecked] at hc
    have hcs := fun k => cellsChecked_drop _ k (hμ _ _ hr)
    obtain ⟨h1, h2⟩ := hcp.checked hμ (by simp [cellsChecked, hc, hcs])
    exact ⟨rfl, h1.alloc h2⟩
  | mkArgCons _ _ hr =>
    intro hc hμ; simp [Term.boundsChecked] at hc
    have hcs := fun k => cellsChecked_drop _ k (hμ _ _ hr)
    exact ⟨rfl, hμ.alloc (by simp [cellsChecked, Obj.checked, hc, hcs])⟩
  | projRead _ hr _ hk => intro _ hμ; exact ⟨cellsChecked_nth _ _ _ (hμ _ _ hr) hk, hμ⟩
  | projWrite _ _ _ _ _ hcp =>
    intro hc hμ; simp [Term.boundsChecked] at hc
    obtain ⟨h1, h2⟩ := hcp.checked hμ (by simp [cellsChecked, hc])
    exact ⟨rfl, h1.setCell h2⟩
  | mkInj _ hcp =>
    intro hc hμ; simp [Term.boundsChecked] at hc
    obtain ⟨h1, h2⟩ := hcp.checked hμ (by simp [cellsChecked, hc])
    exact ⟨rfl, h1.alloc (by simpa [cellsChecked, Obj.checked] using h2)⟩
  | caseHere hp =>
    intro hc hμ; simp [Term.boundsChecked] at hc
    exact ⟨boundsChecked_subst0 hc.1 (hμ _ _ hp), hμ⟩
  | caseThere _ _ =>
    intro hc hμ; simp [Term.boundsChecked] at hc
    exact ⟨boundsChecked_subst0 hc.2 rfl, hμ⟩
  | mkNil => intro _ hμ; exact ⟨rfl, hμ.alloc rfl⟩
  | mkCons _ hl hcp =>
    intro hc hμ; simp [Term.boundsChecked] at hc
    have hcs := hμ _ _ hl
    obtain ⟨h1, h2⟩ := hcp.checked hμ (by simpa [cellsChecked, Obj.checked, hc] using hcs)
    exact ⟨rfl, h1.alloc h2⟩
  | newArray _ => intro _ hμ; exact ⟨rfl, hμ.alloc (cellsChecked_replicate _)⟩
  | newArrayZ _ => intro _ hμ; exact ⟨rfl, hμ.alloc (cellsChecked_replicate_lit _ _)⟩
  | cell hcs _ hk => intro _ hμ; exact ⟨cellsChecked_nth _ _ _ (hμ _ _ hcs) hk, hμ⟩
  | cellNew _ _ _ =>
    intro _ hμ; exact ⟨rfl, (hμ.alloc (o := .record _ _) (cellsChecked_replicate _)).setCell rfl⟩
  | read hcs _ hk => intro _ hμ; exact ⟨cellsChecked_nth _ _ _ (hμ _ _ hcs) hk, hμ⟩
  | length _ => intro _ hμ; exact ⟨rfl, hμ⟩
  | write _ _ _ _ hcp =>
    intro hc hμ; simp [Term.boundsChecked] at hc
    obtain ⟨h1, h2⟩ := hcp.checked hμ (by simp [cellsChecked, hc])
    exact ⟨rfl, h1.setCell h2⟩
  | newFarray => intro _ hμ; exact ⟨rfl, hμ.alloc (cellsChecked_replicate _)⟩
  | newFarrayZ => intro _ hμ; exact ⟨rfl, hμ.alloc (cellsChecked_replicate_lit _ _)⟩
  | newRecord => intro _ hμ; exact ⟨rfl, hμ.alloc (cellsChecked_replicate _)⟩
  | fread hcs _ hk => intro _ hμ; exact ⟨cellsChecked_nth _ _ _ (hμ _ _ hcs) hk, hμ⟩
  | flength _ => intro _ hμ; exact ⟨rfl, hμ⟩
  | fwrite _ _ _ _ hcp =>
    intro hc hμ; simp [Term.boundsChecked] at hc
    obtain ⟨h1, h2⟩ := hcp.checked hμ (by simp [cellsChecked, hc])
    exact ⟨rfl, h1.setCell h2⟩
  | fcopy _ _ _ _ _ => intro _ hμ; exact ⟨copyTm_boundsChecked _ _ _ _, hμ⟩
  | cut _ _ _ => intro hc; simp [Term.boundsChecked] at hc
  | acutA _ _ => intro hc; simp [Term.boundsChecked] at hc
  | acutN _ _ _ => intro hc; simp [Term.boundsChecked] at hc
  | unrollRoll _ => intro hc hμ; simp [Term.boundsChecked] at hc; exact ⟨hc, hμ⟩
  | vliftV _ => intro hc hμ; simp [Term.boundsChecked] at hc; exact ⟨hc, hμ⟩
  | unpackPack _ =>
    intro hc hμ; simp [Term.boundsChecked] at hc
    exact ⟨boundsChecked_subst0 hc.2 hc.1, hμ⟩
  | _ =>
    intro hc hμ
    simp [Term.boundsChecked] at hc ⊢
    rename_i ih
    first
      | exact ih hc hμ
      | (obtain ⟨h1, h2⟩ := ih (by simp_all) hμ; exact ⟨by simp_all, h2⟩)

theorem Steps.boundsChecked {μ μ' : Store} {e e' : Term} (hs : Steps μ e μ' e') :
    e.boundsChecked = true → StoreChecked μ → e'.boundsChecked = true ∧ StoreChecked μ' := by
  induction hs with
  | refl => intro hc hμ; exact ⟨hc, hμ⟩
  | step h _ ih =>
    intro hc hμ
    obtain ⟨hc', hμ'⟩ := h.boundsChecked hc hμ
    exact ih hc' hμ'

/--
**No index outside an array.** However long a program whose indexes are all
checked runs, starting with nothing in the store, it is never about to read
or write an array at an index the array does not have. This needs no typing:
it holds of every such program.
-/
theorem checked_never_outOfBounds {μ' : Store} {e e' : Term} (hs : Steps [] e μ' e')
    (hc : e.boundsChecked = true) : ¬ Fault .outOfBounds μ' e' :=
  fun h => boundsChecked_no_outOfBounds h (hs.boundsChecked hc storeChecked_empty).1 rfl

/--
**Type safety with checked indexes.** A closed, well-typed program whose
indexes are all checked, however long it runs, is a value, or takes another
step, or fails in one of the ways `Fault` lists other than an index outside
an array: Hobbes stops it with an error, or it reads an element of a new
array that was never written.
-/
theorem checked_type_safety {μ' : Store} {e e' : Term} {T : Ty} (hs : Steps [] e μ' e')
    (ht : HasType [] [] e T) (hc : e.boundsChecked = true) :
    Value e' ∨ (∃ μ'' e'', Step μ' e' μ'' e'') ∨
      ∃ q, q ≠ .outOfBounds ∧ Fault q μ' e' := by
  rcases type_safety hs ht with hv | hstep | ⟨q, hq⟩
  · exact .inl hv
  · exact .inr (.inl hstep)
  · exact .inr (.inr ⟨q, fun h => checked_never_outOfBounds hs hc (h ▸ hq), hq⟩)

/--
So such a program fails in one of two ways only: Hobbes stops it with an
error (an index outside an array, an array of negative length, a division or
a shift that has no result), or it reads an element that was never written.
-/
theorem checked_fails_only_with_an_error_or_unwritten {μ' : Store} {e e' : Term} {T : Ty}
    (hs : Steps [] e μ' e') (ht : HasType [] [] e T) (hc : e.boundsChecked = true) :
    Value e' ∨ (∃ μ'' e'', Step μ' e' μ'' e'') ∨ Fault .error μ' e' ∨ Fault .unwritten μ' e' := by
  rcases checked_type_safety hs ht hc with hv | hstep | ⟨q, hq, hf⟩
  · exact .inl hv
  · exact .inr (.inl hstep)
  · cases q with
    | error => exact .inr (.inr (.inl hf))
    | outOfBounds => exact (hq rfl).elim
    | unwritten => exact .inr (.inr (.inr hf))

end HobbesCore
