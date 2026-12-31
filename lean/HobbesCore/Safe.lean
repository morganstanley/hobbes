/-
The safe subset, as far as the model has it, and what holds of it.

`option Safe` withholds the functions that hand a program memory or let it
reach memory that is not its own (`test/Safe.C`). Of those the model has two:
an index that is not compared with its array's length, and `newArray` and
`newPrim`, which hand back memory with nothing written to it. A term with
neither is safe here. Such a program makes its arrays, records and variants
by writing every member of them, so nothing in its store is ever unwritten,
and with every index checked the only way it fails is the way Hobbes reports:
it is stopped with an error.

The functions of the boot scripts that allocate are not terms of this subset:
they call `newArray`. Each is covered by its own theorem instead
(`HobbesCore/Fill*.lean`), that its array has every element written before
anything can read one.
-/
import HobbesCore.BoundsChecked

namespace HobbesCore

/-- The term has no `newArray` and no `newPrim` in it. -/
def Term.allocFree : Term → Bool
  | .var _ => true
  | .lit _ => true
  | .op1 _ a => a.allocFree
  | .op2 _ a b => a.allocFree && b.allocFree
  | .ite c t e => c.allocFree && t.allocFree && e.allocFree
  | .lam b => b.allocFree
  | .fixfn b => b.allocFree
  | .app f a => f.allocFree && a.allocFree
  | .let_ e b => e.allocFree && b.allocFree
  | .recNil => true
  | .recCons _ e r => e.allocFree && r.allocFree
  | .argCons _ e r => e.allocFree && r.allocFree
  | .proj e _ => e.allocFree
  | .rset e _ v => e.allocFree && v.allocFree
  | .inj _ e => e.allocFree
  | .vcase e _ b r => e.allocFree && b.allocFree && r.allocFree
  | .absurd e => e.allocFree
  | .arrNil => true
  | .arrCons e a => e.allocFree && a.allocFree
  | .aidx _ a i => a.allocFree && i.allocFree
  | .alen a => a.allocFree
  | .anew _ => false
  | .anewz _ n => n.allocFree
  | .acell _ _ a i => a.allocFree && i.allocFree
  | .aset _ a i v => a.allocFree && i.allocFree && v.allocFree
  | .acut a n => a.allocFree && n.allocFree
  | .fnew _ => false
  | .fnewz _ _ => true
  | .rnew _ => false
  | .flen a => a.allocFree
  | .fidx _ a i => a.allocFree && i.allocFree
  | .fset _ a i v => a.allocFree && i.allocFree && v.allocFree
  | .fcopy _ a s n => a.allocFree && s.allocFree && n.allocFree
  | .loc _ => true
  | .roll e => e.allocFree
  | .unroll e => e.allocFree
  | .vlift e => e.allocFree
  | .rtail e => e.allocFree
  | .pack e => e.allocFree
  | .unpack e b => e.allocFree && b.allocFree

/-- Every cell is written, with a value that allocates nothing unwritten. -/
def cellsFull : Cells → Bool
  | [] => true
  | none :: _ => false
  | some v :: cs => v.allocFree && cellsFull cs

/-- Every member of the object is written. -/
def Obj.full : Obj → Bool
  | .array cs => cellsFull cs
  | .farray cs => cellsFull cs
  | .record _ cs => cellsFull cs
  | .variant _ v => v.allocFree

/-- Every member of every object in the store is written. -/
def StoreFull (μ : Store) : Prop :=
  ∀ (l : Nat) (o : Obj), nth? μ l = some o → o.full = true

theorem storeFull_empty : StoreFull [] :=
  fun _ _ h => (nth?_nil h).elim

theorem cellsFull_replicate_lit (c : Const) : ∀ (n : Nat),
    cellsFull (List.replicate n (some (.lit c))) = true
  | 0 => rfl
  | n + 1 => by simp [List.replicate_succ, cellsFull, Term.allocFree, cellsFull_replicate_lit c n]

theorem cellsFull_nth : ∀ (cs : Cells) (k : Nat) (v : Term),
    cellsFull cs = true → nth? cs k = some (some v) → v.allocFree = true
  | [], _, _, _, h => (nth?_nil h).elim
  | none :: _, _, _, hc, _ => by simp [cellsFull] at hc
  | some _ :: _, 0, _, hc, h => by
    cases h
    simp [cellsFull] at hc
    exact hc.1
  | some _ :: cs, k + 1, v, hc, h => by
    simp [cellsFull] at hc
    exact cellsFull_nth cs k v hc.2 h

/-- No cell of them is unwritten. -/
theorem cellsFull_no_blank : ∀ (cs : Cells) (k : Nat),
    cellsFull cs = true → nth? cs k ≠ some none
  | [], _, _, h => (nth?_nil h).elim
  | none :: _, _, hc, _ => by simp [cellsFull] at hc
  | some _ :: _, 0, _, h => by cases h
  | some _ :: cs, k + 1, hc, h => by
    simp [cellsFull] at hc
    exact cellsFull_no_blank cs k hc.2 h

theorem cellsFull_take : ∀ (cs : Cells) (k : Nat),
    cellsFull cs = true → cellsFull (cs.take k) = true
  | _, 0, _ => by simp [cellsFull]
  | [], _ + 1, _ => rfl
  | none :: _, _ + 1, h => by simp [cellsFull] at h
  | some v :: cs, k + 1, h => by
    simp [cellsFull] at h ⊢
    exact ⟨h.1, cellsFull_take cs k h.2⟩

theorem cellsFull_setNth : ∀ (cs : Cells) (k : Nat) (c : Option Term),
    cellsFull cs = true → cellsFull [c] = true → cellsFull (setNth cs k c) = true
  | [], _, _, _, _ => rfl
  | d :: cs, 0, c, hc, h => by
    cases d <;> cases c <;> simp_all [cellsFull, setNth]
  | d :: cs, k + 1, c, hc, h => by
    have ih := cellsFull_setNth cs k c
    cases d <;> simp_all [cellsFull, setNth]

theorem cellsFull_drop : ∀ (cs : Cells) (k : Nat),
    cellsFull cs = true → cellsFull (cs.drop k) = true
  | _, 0, h => h
  | [], _ + 1, _ => rfl
  | none :: cs, k + 1, h => by simp [cellsFull] at h
  | some v :: cs, k + 1, h => cellsFull_drop cs k (by simp [cellsFull] at h; exact h.2)

theorem cellsFull_take_append : ∀ (cs cs1 : Cells) (j : Nat),
    cellsFull cs = true → cellsFull cs1 = true → cellsFull (cs.take j ++ cs1) = true
  | _, _, 0, _, h1 => by simpa using h1
  | [], _, _ + 1, _, h1 => by simpa using h1
  | none :: cs, cs1, j + 1, h, h1 => by simp [cellsFull] at h
  | some v :: cs, cs1, j + 1, h, h1 => by
    simp [cellsFull] at h
    simpa [cellsFull, h.1] using cellsFull_take_append cs cs1 j h.2 h1

theorem RecRef.full {v : Term} {a k : Nat} (h : RecRef v a k) : v.allocFree = true := by
  induction h with
  | loc => rfl
  | tail _ ih => simpa [Term.allocFree] using ih

theorem copyTm_allocFree (l r : Nat) : ∀ (m i : Nat), (copyTm l r i m).allocFree = true
  | 0, _ => rfl
  | m + 1, i => by simp [copyTm, Term.allocFree, copyTm_allocFree l r m (i + 1)]

theorem allocFree_rename (e : Term) :
    ∀ (ξ : Nat → Nat), (e.rename ξ).allocFree = e.allocFree := by
  induction e <;> intro ξ <;> simp_all [Term.rename, Term.allocFree]

theorem allocFree_upTm {σ : Nat → Term} (h : ∀ x, (σ x).allocFree = true) :
    ∀ x, (upTm σ x).allocFree = true := by
  intro x
  cases x with
  | zero => rfl
  | succ n => simp [upTm, allocFree_rename, h n]

theorem allocFree_subst (e : Term) :
    ∀ (σ : Nat → Term), (∀ x, (σ x).allocFree = true) → e.allocFree = true →
      (e.subst σ).allocFree = true := by
  induction e with
  | var x => intro σ hσ _; exact hσ x
  | fixfn b ih =>
    intro σ hσ hc; exact ih _ (allocFree_upTm (allocFree_upTm hσ)) hc
  | _ =>
    intro σ hσ hc
    (try simp [Term.subst, Term.allocFree] at hc ⊢) <;> (try simp_all [allocFree_upTm])

theorem allocFree_subst0 {b v : Term} (hb : b.allocFree = true)
    (hv : v.allocFree = true) : (b.subst0 v).allocFree = true :=
  allocFree_subst b _ (fun x => by cases x <;> simp [instTm, Term.allocFree, hv]) hb

theorem StoreFull.alloc {μ : Store} {o : Obj} (hμ : StoreFull μ)
    (ho : o.full = true) : StoreFull (μ ++ [o]) := by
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

theorem StoreFull.set {μ : Store} {l : Nat} {o : Obj} (hμ : StoreFull μ)
    (ho : o.full = true) : StoreFull (setNth μ l o) := by
  intro l' o' hl'
  rcases nth?_setNth _ _ _ l' o' hl' with ⟨_, h2⟩ | hold
  · subst h2
    exact ho
  · exact hμ _ _ hold

theorem StoreFull.setCell {μ : Store} {l k : Nat} {c : Option Term} (hμ : StoreFull μ)
    (hc : cellsFull [c] = true) : StoreFull (setCell μ l k c) := by
  unfold HobbesCore.setCell
  split
  · next o ho =>
    refine hμ.set ?_
    have := hμ _ _ ho
    cases o with
    | array cs => exact cellsFull_setNth cs k c this hc
    | farray cs => exact cellsFull_setNth cs k c this hc
    | record ls cs => exact cellsFull_setNth cs k c this hc
    | variant l v => exact this
  · exact hμ

/-- Storing written values in a store where everything is written leaves one. -/
theorem CopyAll.full {μ μ' : Store} {ds ss rs : Cells} (h : CopyAll μ ds ss μ' rs) :
    StoreFull μ → cellsFull ss = true → StoreFull μ' ∧ cellsFull rs = true := by
  induction h with
  | nil => intro hμ _; exact ⟨hμ, rfl⟩
  | unwritten _ _ => intro _ hc; simp [cellsFull] at hc
  | shared _ _ ih =>
    intro hμ hc
    simp [cellsFull] at hc
    obtain ⟨h1, h2⟩ := ih hμ hc.2
    exact ⟨h1, by simp [cellsFull, hc.1, h2]⟩
  | recNew _ hs _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsFull] at hc
    obtain ⟨h1, h2⟩ := ih1 hμ (cellsFull_drop _ _ (hμ _ _ hs))
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc h2) hc.2
    exact ⟨h3, by simp [cellsFull, Term.allocFree, h4]⟩
  | recInto _ hd hs hc0 _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsFull] at hc
    obtain ⟨h1, h2⟩ := ih1 hμ (cellsFull_drop _ _ (hμ _ _ hs))
    obtain ⟨h3, h4⟩ := ih2 (h1.set (cellsFull_take_append _ _ _ (hμ _ _ hc0) h2)) hc.2
    exact ⟨h3, by simp [cellsFull, hd.full, h4]⟩
  | farrNew hs _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsFull] at hc
    obtain ⟨h1, h2⟩ := ih1 hμ (hμ _ _ hs)
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc h2) hc.2
    exact ⟨h3, by simp [cellsFull, Term.allocFree, h4]⟩
  | farrInto hs _ _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsFull] at hc
    obtain ⟨h1, h2⟩ := ih1 hμ (hμ _ _ hs)
    obtain ⟨h3, h4⟩ := ih2 (h1.set h2) hc.2
    exact ⟨h3, by simp [cellsFull, Term.allocFree, h4]⟩
  | varNew hs _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsFull] at hc
    have hv := hμ _ _ hs
    obtain ⟨h1, h2⟩ := ih1 hμ (by simpa [cellsFull, Obj.full] using hv)
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc (by simpa [cellsFull, Obj.full] using h2)) hc.2
    exact ⟨h3, by simp [cellsFull, Term.allocFree, h4]⟩
  | varInto hs _ _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsFull] at hc
    have hv := hμ _ _ hs
    obtain ⟨h1, h2⟩ := ih1 hμ (by simpa [cellsFull, Obj.full] using hv)
    obtain ⟨h3, h4⟩ := ih2 (h1.set (by simpa [cellsFull, Obj.full] using h2)) hc.2
    exact ⟨h3, by simp [cellsFull, Term.allocFree, h4]⟩
  | varOver hs _ _ _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsFull] at hc
    have hv := hμ _ _ hs
    obtain ⟨h1, h2⟩ := ih1 hμ (by simpa [cellsFull, Obj.full] using hv)
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc (by simpa [cellsFull, Obj.full] using h2)) hc.2
    exact ⟨h3, by simp [cellsFull, Term.allocFree, h4]⟩

/--
One step keeps it so: it leaves a term that allocates nothing unwritten, and
a store where everything is written.
-/
theorem Step.allocFree {μ μ' : Store} {e e' : Term} (hs : Step μ e μ' e') :
    e.allocFree = true → StoreFull μ → e'.allocFree = true ∧ StoreFull μ' := by
  induction hs with
  | op1Eval _ => intro _ hμ; exact ⟨rfl, hμ⟩
  | op2Eval _ => intro _ hμ; exact ⟨rfl, hμ⟩
  | iteTrue => intro hc hμ; simp [Term.allocFree] at hc; exact ⟨hc.1, hμ⟩
  | iteFalse => intro hc hμ; simp [Term.allocFree] at hc; exact ⟨hc.2, hμ⟩
  | beta _ =>
    intro hc hμ; simp [Term.allocFree] at hc
    exact ⟨allocFree_subst0 hc.1 hc.2, hμ⟩
  | betaFix _ =>
    intro hc hμ; simp [Term.allocFree] at hc
    refine ⟨allocFree_subst _ _ (fun x => ?_) hc.1, hμ⟩
    match x with
    | 0 => exact hc.2
    | 1 => exact hc.1
    | n + 2 => rfl
  | letV _ =>
    intro hc hμ; simp [Term.allocFree] at hc
    exact ⟨allocFree_subst0 hc.2 hc.1, hμ⟩
  | mkRecNil => intro _ hμ; exact ⟨rfl, hμ.alloc rfl⟩
  | mkRecCons _ _ hr hcp =>
    intro hc hμ; simp [Term.allocFree] at hc
    have hcs := fun k => cellsFull_drop _ k (hμ _ _ hr)
    obtain ⟨h1, h2⟩ := hcp.full hμ (by simp [cellsFull, hc, hcs])
    exact ⟨rfl, h1.alloc h2⟩
  | mkArgCons _ _ hr =>
    intro hc hμ; simp [Term.allocFree] at hc
    have hcs := fun k => cellsFull_drop _ k (hμ _ _ hr)
    exact ⟨rfl, hμ.alloc (by simp [cellsFull, Obj.full, hc, hcs])⟩
  | projRead _ hr _ hk => intro _ hμ; exact ⟨cellsFull_nth _ _ _ (hμ _ _ hr) hk, hμ⟩
  | projWrite _ _ _ _ _ hcp =>
    intro hc hμ; simp [Term.allocFree] at hc
    obtain ⟨h1, h2⟩ := hcp.full hμ (by simp [cellsFull, hc])
    exact ⟨rfl, h1.setCell h2⟩
  | mkInj _ hcp =>
    intro hc hμ; simp [Term.allocFree] at hc
    obtain ⟨h1, h2⟩ := hcp.full hμ (by simp [cellsFull, hc])
    exact ⟨rfl, h1.alloc (by simpa [cellsFull, Obj.full] using h2)⟩
  | caseHere hp =>
    intro hc hμ; simp [Term.allocFree] at hc
    exact ⟨allocFree_subst0 hc.1 (hμ _ _ hp), hμ⟩
  | caseThere _ _ =>
    intro hc hμ; simp [Term.allocFree] at hc
    exact ⟨allocFree_subst0 hc.2 rfl, hμ⟩
  | mkNil => intro _ hμ; exact ⟨rfl, hμ.alloc rfl⟩
  | mkCons _ hl hcp =>
    intro hc hμ; simp [Term.allocFree] at hc
    have hcs := hμ _ _ hl
    obtain ⟨h1, h2⟩ := hcp.full hμ (by simpa [cellsFull, Obj.full, hc] using hcs)
    exact ⟨rfl, h1.alloc h2⟩
  | newArray _ => intro hc _; simp [Term.allocFree] at hc
  | newArrayZ _ => intro _ hμ; exact ⟨rfl, hμ.alloc (cellsFull_replicate_lit _ _)⟩
  | cell hcs _ hk => intro _ hμ; exact ⟨cellsFull_nth _ _ _ (hμ _ _ hcs) hk, hμ⟩
  | cellNew hl _ hk => intro _ hμ; exact (cellsFull_no_blank _ _ (hμ _ _ hl) hk).elim
  | read hcs _ hk => intro _ hμ; exact ⟨cellsFull_nth _ _ _ (hμ _ _ hcs) hk, hμ⟩
  | length _ => intro _ hμ; exact ⟨rfl, hμ⟩
  | write _ _ _ _ hcp =>
    intro hc hμ; simp [Term.allocFree] at hc
    obtain ⟨h1, h2⟩ := hcp.full hμ (by simp [cellsFull, hc])
    exact ⟨rfl, h1.setCell h2⟩
  | cut hl _ _ =>
    intro _ hμ
    exact ⟨rfl, hμ.set (by simpa [Obj.full] using cellsFull_take _ _ (hμ _ _ hl))⟩
  | newFarray => intro hc _; simp [Term.allocFree] at hc
  | newFarrayZ => intro _ hμ; exact ⟨rfl, hμ.alloc (cellsFull_replicate_lit _ _)⟩
  | newRecord => intro hc _; simp [Term.allocFree] at hc
  | fread hcs _ hk => intro _ hμ; exact ⟨cellsFull_nth _ _ _ (hμ _ _ hcs) hk, hμ⟩
  | flength _ => intro _ hμ; exact ⟨rfl, hμ⟩
  | fwrite _ _ _ _ hcp =>
    intro hc hμ; simp [Term.allocFree] at hc
    obtain ⟨h1, h2⟩ := hcp.full hμ (by simp [cellsFull, hc])
    exact ⟨rfl, h1.setCell h2⟩
  | fcopy _ _ _ _ _ => intro _ hμ; exact ⟨copyTm_allocFree _ _ _ _, hμ⟩
  | unrollRoll _ => intro hc hμ; simp [Term.allocFree] at hc; exact ⟨hc, hμ⟩
  | vliftV _ => intro hc hμ; simp [Term.allocFree] at hc; exact ⟨hc, hμ⟩
  | unpackPack _ =>
    intro hc hμ; simp [Term.allocFree] at hc
    exact ⟨allocFree_subst0 hc.2 hc.1, hμ⟩
  | anew _ _ => intro hc _; simp [Term.allocFree] at hc
  | _ =>
    intro hc hμ
    simp [Term.allocFree] at hc ⊢
    rename_i ih
    first
      | exact ih hc hμ
      | (obtain ⟨h1, h2⟩ := ih (by simp_all) hμ; exact ⟨by simp_all, h2⟩)

theorem Steps.allocFree {μ μ' : Store} {e e' : Term} (hs : Steps μ e μ' e') :
    e.allocFree = true → StoreFull μ → e'.allocFree = true ∧ StoreFull μ' := by
  induction hs with
  | refl => intro hc hμ; exact ⟨hc, hμ⟩
  | step h _ ih =>
    intro hc hμ
    obtain ⟨hc', hμ'⟩ := h.allocFree hc hμ
    exact ih hc' hμ'

/-- Where everything in the store is written, no term is about to read what was not. -/
theorem storeFull_no_unwritten {q : FaultKind} {μ : Store} {e : Term} (h : Fault q μ e) :
    StoreFull μ → q ≠ .unwritten := by
  induction h with
  | @readIndex _ k _ _ _ _ _ => intro _; cases k <;> simp [Bounds.fault]
  | @writeIndex _ k _ _ _ _ _ _ _ => intro _; cases k <;> simp [Bounds.fault]
  | @freadIndex _ k _ _ _ _ _ => intro _; cases k <;> simp [Bounds.fault]
  | @fwriteIndex _ k _ _ _ _ _ _ _ => intro _; cases k <;> simp [Bounds.fault]
  | @fcopyCount _ k _ _ _ _ _ _ _ _ => intro _; cases k <;> simp [Bounds.fault]
  | readUnwritten hl _ hk => intro hμ; exact (cellsFull_no_blank _ _ (hμ _ _ hl) hk).elim
  | freadUnwritten hl _ hk => intro hμ; exact (cellsFull_no_blank _ _ (hμ _ _ hl) hk).elim
  | projUnwritten _ hl _ hk => intro hμ; exact (cellsFull_no_blank _ _ (hμ _ _ hl) hk).elim
  | newNegative _ => intro _; simp
  | newNegativeZ _ => intro _; simp
  | @cellIndex _ k _ _ _ _ _ _ => intro _; cases k <;> simp [Bounds.fault]
  | consFull _ _ _ => intro _; simp
  | op2Undefined _ => intro _; simp
  | _ => intro hμ; simp_all

/--
**Nothing unwritten is read.** However long a program with no `newArray` and
no `newPrim` in it runs, starting with nothing in the store, it is never
about to read a member that was not written. This needs no typing.
-/
theorem allocFree_never_unwritten {μ' : Store} {e e' : Term} (hs : Steps [] e μ' e')
    (hc : e.allocFree = true) : ¬ Fault .unwritten μ' e' :=
  fun hq => storeFull_no_unwritten hq (hs.allocFree hc storeFull_empty).2 rfl

/-- The safe subset: every index is checked, and nothing unwritten is allocated. -/
def Term.safe (e : Term) : Bool := e.boundsChecked && e.allocFree

/--
**A safe program is memory safe.** A closed, well-typed program of the safe
subset, however long it runs, is a value, or takes another step, or Hobbes
stops it with an error. It never reads or writes outside an array and never
reads what was not written, which are the two ways the model has for a
program to touch memory that is not its own.
-/
theorem safe_type_safety {μ' : Store} {e e' : Term} {T : Ty} (hs : Steps [] e μ' e')
    (ht : HasType [] [] e T) (hsafe : e.safe = true) :
    Value e' ∨ (∃ μ'' e'', Step μ' e' μ'' e'') ∨ Fault .error μ' e' := by
  simp only [Term.safe, Bool.and_eq_true] at hsafe
  rcases checked_fails_only_with_an_error_or_unwritten hs ht hsafe.1 with hv | hstep | he | hu
  · exact .inl hv
  · exact .inr (.inl hstep)
  · exact .inr (.inr he)
  · exact (allocFree_never_unwritten hs hsafe.2 hu).elim

end HobbesCore
