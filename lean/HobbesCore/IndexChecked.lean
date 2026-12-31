/-
A term whose indexes are all checked, with `unsafeSetLength` allowed: what
`HobbesCore/BoundsChecked.lean` says of a term with neither an unchecked index
nor an `unsafeSetLength`, less the second. Every step keeps it, and a term of
the kind that is about to read or write outside an array is about to set an
array's length to more than it has. `HobbesCore/InBounds.lean` shows that the
functions of the registry never do.
-/
import HobbesCore.NoCut
namespace HobbesCore

/-- Every index in the term is a checked one. (`unsafeSetLength` is not an index: see `Term.cutOk`.) -/
def Term.idxOk : Term → Bool
  | .var _ => true
  | .lit _ => true
  | .op1 _ a => a.idxOk
  | .op2 _ a b => a.idxOk && b.idxOk
  | .ite c t e => c.idxOk && t.idxOk && e.idxOk
  | .lam b => b.idxOk
  | .fixfn b => b.idxOk
  | .app f a => f.idxOk && a.idxOk
  | .let_ e b => e.idxOk && b.idxOk
  | .recNil => true
  | .recCons _ e r => e.idxOk && r.idxOk
  | .argCons _ e r => e.idxOk && r.idxOk
  | .proj e _ => e.idxOk
  | .rset e _ v => e.idxOk && v.idxOk
  | .inj _ e => e.idxOk
  | .vcase e _ b r => e.idxOk && b.idxOk && r.idxOk
  | .absurd e => e.idxOk
  | .arrNil => true
  | .arrCons e a => e.idxOk && a.idxOk
  | .aidx k a i => k = .checked && a.idxOk && i.idxOk
  | .alen a => a.idxOk
  | .anew n => n.idxOk
  | .anewz _ n => n.idxOk
  | .acell k _ a i => k = .checked && a.idxOk && i.idxOk
  | .aset k a i v => k = .checked && a.idxOk && i.idxOk && v.idxOk
  | .acut a n => a.idxOk && n.idxOk
  | .fnew _ => true
  | .fnewz _ _ => true
  | .rnew _ => true
  | .flen a => a.idxOk
  | .fidx k a i => k = .checked && a.idxOk && i.idxOk
  | .fset k a i v => k = .checked && a.idxOk && i.idxOk && v.idxOk
  | .fcopy k a s n => k = .checked && a.idxOk && s.idxOk && n.idxOk
  | .loc _ => true
  | .roll e => e.idxOk
  | .unroll e => e.idxOk
  | .vlift e => e.idxOk
  | .rtail e => e.idxOk
  | .pack e => e.idxOk
  | .unpack e b => e.idxOk && b.idxOk

/-- Every value written to the cells has only checked indexes. -/
def cellsIdxOk : Cells → Bool
  | [] => true
  | none :: cs => cellsIdxOk cs
  | some v :: cs => v.idxOk && cellsIdxOk cs

/-- Every value in the object has only checked indexes. -/
def Obj.idxOk : Obj → Bool
  | .array cs => cellsIdxOk cs
  | .farray cs => cellsIdxOk cs
  | .record _ cs => cellsIdxOk cs
  | .variant _ v => v.idxOk

/-- Every value in the store has only checked indexes. -/
def StoreIdxOk (μ : Store) : Prop :=
  ∀ (l : Nat) (o : Obj), nth? μ l = some o → o.idxOk = true

theorem storeIdxOk_empty : StoreIdxOk [] :=
  fun _ _ h => (nth?_nil h).elim

theorem cellsIdxOk_nth : ∀ (cs : Cells) (k : Nat) (v : Term),
    cellsIdxOk cs = true → nth? cs k = some (some v) → v.idxOk = true
  | [], _, _, _, h => (nth?_nil h).elim
  | none :: _, 0, _, _, h => by cases h
  | some _ :: _, 0, _, hc, h => by
    cases h
    simp [cellsIdxOk] at hc
    exact hc.1
  | none :: cs, k + 1, v, hc, h => cellsIdxOk_nth cs k v hc h
  | some _ :: cs, k + 1, v, hc, h => by
    simp [cellsIdxOk] at hc
    exact cellsIdxOk_nth cs k v hc.2 h

theorem cellsIdxOk_setNth : ∀ (cs : Cells) (k : Nat) (c : Option Term),
    cellsIdxOk cs = true → cellsIdxOk [c] = true → cellsIdxOk (setNth cs k c) = true
  | [], _, _, _, _ => rfl
  | d :: cs, 0, c, hc, h => by
    cases d <;> cases c <;> simp_all [cellsIdxOk, setNth]
  | d :: cs, k + 1, c, hc, h => by
    have ih := cellsIdxOk_setNth cs k c
    cases d <;> simp_all [cellsIdxOk, setNth]

theorem cellsIdxOk_replicate : ∀ (n : Nat), cellsIdxOk (List.replicate n none) = true
  | 0 => rfl
  | n + 1 => cellsIdxOk_replicate n

theorem cellsIdxOk_replicate_lit (c : Const) : ∀ (n : Nat),
    cellsIdxOk (List.replicate n (some (.lit c))) = true
  | 0 => rfl
  | n + 1 => by simp [List.replicate_succ, cellsIdxOk, Term.idxOk, cellsIdxOk_replicate_lit c n]
theorem cellsIdxOk_take : ∀ (cs : Cells) (k : Nat),
    cellsIdxOk cs = true → cellsIdxOk (cs.take k) = true
  | _, 0, _ => by simp [cellsIdxOk]
  | [], _ + 1, _ => rfl
  | none :: cs, k + 1, h => by
    simp [cellsIdxOk] at h ⊢
    exact cellsIdxOk_take cs k h
  | some v :: cs, k + 1, h => by
    simp [cellsIdxOk] at h ⊢
    exact ⟨h.1, cellsIdxOk_take cs k h.2⟩

/--
A term with only checked indexes that is about to read or write outside an
array is about to set an array's length (`unsafeSetLength`): it has one where
it is evaluated next, so it is not a term with none (`Term.noCut`).
-/
theorem idxOk_outOfBounds_cut {q : FaultKind} {μ : Store} {e : Term} (h : Fault q μ e) :
    e.idxOk = true → q = .outOfBounds → e.noCut = false := by
  induction h with
  | @readIndex _ k _ _ _ _ _ =>
    intro hc; cases k
    · simp [Bounds.fault]
    · simp [Term.idxOk] at hc
  | @writeIndex _ k _ _ _ _ _ _ _ =>
    intro hc; cases k
    · simp [Bounds.fault]
    · simp [Term.idxOk] at hc
  | @freadIndex _ k _ _ _ _ _ =>
    intro hc; cases k
    · simp [Bounds.fault]
    · simp [Term.idxOk] at hc
  | @fwriteIndex _ k _ _ _ _ _ _ _ =>
    intro hc; cases k
    · simp [Bounds.fault]
    · simp [Term.idxOk] at hc
  | @fcopyCount _ k _ _ _ _ _ _ _ _ =>
    intro hc; cases k
    · simp [Bounds.fault]
    · simp [Term.idxOk] at hc
  | cutLength _ _ => intro _ _; simp [Term.noCut]
  | readUnwritten _ _ _ => intro _ h; cases h
  | freadUnwritten _ _ _ => intro _ h; cases h
  | projUnwritten _ _ _ => intro _ h; cases h
  | newNegative _ => intro _ h; cases h
  | newNegativeZ _ => intro _ h; cases h
  | @cellIndex _ k _ _ _ _ _ _ =>
    intro hc; cases k
    · simp [Bounds.fault]
    · simp [Term.idxOk] at hc
  | consFull _ _ _ => intro _ h; cases h
  | op2Undefined _ => intro _ h; cases h
  | _ => intro hc hq; simp [Term.idxOk] at hc; simp_all [Term.noCut]

theorem cellsIdxOk_drop : ∀ (cs : Cells) (k : Nat),
    cellsIdxOk cs = true → cellsIdxOk (cs.drop k) = true
  | _, 0, h => h
  | [], _ + 1, _ => rfl
  | none :: cs, k + 1, h => cellsIdxOk_drop cs k (by simpa [cellsIdxOk] using h)
  | some v :: cs, k + 1, h => cellsIdxOk_drop cs k (by simp [cellsIdxOk] at h; exact h.2)

theorem cellsIdxOk_take_append : ∀ (cs cs1 : Cells) (j : Nat),
    cellsIdxOk cs = true → cellsIdxOk cs1 = true → cellsIdxOk (cs.take j ++ cs1) = true
  | _, _, 0, _, h1 => by simpa using h1
  | [], _, _ + 1, _, h1 => by simpa using h1
  | none :: cs, cs1, j + 1, h, h1 => by simpa [cellsIdxOk] using cellsIdxOk_take_append cs cs1 j (by simpa [cellsIdxOk] using h) h1
  | some v :: cs, cs1, j + 1, h, h1 => by
    simp [cellsIdxOk] at h
    simpa [cellsIdxOk, h.1] using cellsIdxOk_take_append cs cs1 j h.2 h1

theorem RecRef.idxOk {v : Term} {a k : Nat} (h : RecRef v a k) : v.idxOk = true := by
  induction h with
  | loc => rfl
  | tail _ ih => simpa [Term.idxOk] using ih

theorem copyTm_idxOk (l r : Nat) : ∀ (m i : Nat), (copyTm l r i m).idxOk = true
  | 0, _ => rfl
  | m + 1, i => by simp [copyTm, Term.idxOk, copyTm_idxOk l r m (i + 1)]

theorem idxOk_rename (e : Term) :
    ∀ (ξ : Nat → Nat), (e.rename ξ).idxOk = e.idxOk := by
  induction e <;> intro ξ <;> simp_all [Term.rename, Term.idxOk]

theorem idxOk_upTm {σ : Nat → Term} (h : ∀ x, (σ x).idxOk = true) :
    ∀ x, (upTm σ x).idxOk = true := by
  intro x
  cases x with
  | zero => rfl
  | succ n => simp [upTm, idxOk_rename, h n]

theorem idxOk_subst (e : Term) :
    ∀ (σ : Nat → Term), (∀ x, (σ x).idxOk = true) → e.idxOk = true →
      (e.subst σ).idxOk = true := by
  induction e with
  | var x => intro σ hσ _; exact hσ x
  | fixfn b ih =>
    intro σ hσ hc; exact ih _ (idxOk_upTm (idxOk_upTm hσ)) hc
  | _ =>
    intro σ hσ hc
    (try simp [Term.subst, Term.idxOk] at hc ⊢) <;> (try simp_all [idxOk_upTm])

theorem idxOk_subst0 {b v : Term} (hb : b.idxOk = true)
    (hv : v.idxOk = true) : (b.subst0 v).idxOk = true :=
  idxOk_subst b _ (fun x => by cases x <;> simp [instTm, Term.idxOk, hv]) hb

theorem StoreIdxOk.alloc {μ : Store} {o : Obj} (hμ : StoreIdxOk μ)
    (ho : o.idxOk = true) : StoreIdxOk (μ ++ [o]) := by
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

theorem StoreIdxOk.set {μ : Store} {l : Nat} {o : Obj} (hμ : StoreIdxOk μ)
    (ho : o.idxOk = true) : StoreIdxOk (setNth μ l o) := by
  intro l' o' hl'
  rcases nth?_setNth _ _ _ l' o' hl' with ⟨_, h2⟩ | hold
  · subst h2
    exact ho
  · exact hμ _ _ hold

theorem StoreIdxOk.setCell {μ : Store} {l k : Nat} {c : Option Term} (hμ : StoreIdxOk μ)
    (hc : cellsIdxOk [c] = true) : StoreIdxOk (setCell μ l k c) := by
  unfold HobbesCore.setCell
  split
  · next o ho =>
    refine hμ.set ?_
    have := hμ _ _ ho
    cases o with
    | array cs => exact cellsIdxOk_setNth cs k c this hc
    | farray cs => exact cellsIdxOk_setNth cs k c this hc
    | record ls cs => exact cellsIdxOk_setNth cs k c this hc
    | variant l v => exact this
  · exact hμ

/-- Storing values with only checked indexes leaves a store of such values. -/
theorem CopyAll.idxOk {μ μ' : Store} {ds ss rs : Cells} (h : CopyAll μ ds ss μ' rs) :
    StoreIdxOk μ → cellsIdxOk ss = true → StoreIdxOk μ' ∧ cellsIdxOk rs = true := by
  induction h with
  | nil => intro hμ _; exact ⟨hμ, rfl⟩
  | unwritten _ ih => intro hμ hc; exact ih hμ hc
  | shared _ _ ih =>
    intro hμ hc
    simp [cellsIdxOk] at hc
    obtain ⟨h1, h2⟩ := ih hμ hc.2
    exact ⟨h1, by simp [cellsIdxOk, hc.1, h2]⟩
  | recNew _ hs _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsIdxOk] at hc
    obtain ⟨h1, h2⟩ := ih1 hμ (cellsIdxOk_drop _ _ (hμ _ _ hs))
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc h2) hc.2
    exact ⟨h3, by simp [cellsIdxOk, Term.idxOk, h4]⟩
  | recInto _ hd hs hc0 _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsIdxOk] at hc
    obtain ⟨h1, h2⟩ := ih1 hμ (cellsIdxOk_drop _ _ (hμ _ _ hs))
    obtain ⟨h3, h4⟩ := ih2 (h1.set (cellsIdxOk_take_append _ _ _ (hμ _ _ hc0) h2)) hc.2
    exact ⟨h3, by simp [cellsIdxOk, hd.idxOk, h4]⟩
  | farrNew hs _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsIdxOk] at hc
    obtain ⟨h1, h2⟩ := ih1 hμ (hμ _ _ hs)
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc h2) hc.2
    exact ⟨h3, by simp [cellsIdxOk, Term.idxOk, h4]⟩
  | farrInto hs _ _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsIdxOk] at hc
    obtain ⟨h1, h2⟩ := ih1 hμ (hμ _ _ hs)
    obtain ⟨h3, h4⟩ := ih2 (h1.set h2) hc.2
    exact ⟨h3, by simp [cellsIdxOk, Term.idxOk, h4]⟩
  | varNew hs _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsIdxOk] at hc
    have hv := hμ _ _ hs
    obtain ⟨h1, h2⟩ := ih1 hμ (by simpa [cellsIdxOk, Obj.idxOk] using hv)
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc (by simpa [cellsIdxOk, Obj.idxOk] using h2)) hc.2
    exact ⟨h3, by simp [cellsIdxOk, Term.idxOk, h4]⟩
  | varInto hs _ _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsIdxOk] at hc
    have hv := hμ _ _ hs
    obtain ⟨h1, h2⟩ := ih1 hμ (by simpa [cellsIdxOk, Obj.idxOk] using hv)
    obtain ⟨h3, h4⟩ := ih2 (h1.set (by simpa [cellsIdxOk, Obj.idxOk] using h2)) hc.2
    exact ⟨h3, by simp [cellsIdxOk, Term.idxOk, h4]⟩
  | varOver hs _ _ _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsIdxOk] at hc
    have hv := hμ _ _ hs
    obtain ⟨h1, h2⟩ := ih1 hμ (by simpa [cellsIdxOk, Obj.idxOk] using hv)
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc (by simpa [cellsIdxOk, Obj.idxOk] using h2)) hc.2
    exact ⟨h3, by simp [cellsIdxOk, Term.idxOk, h4]⟩

/--
One step keeps it so: it leaves a term with only checked indexes, and a store
that holds only such values.
-/
theorem Step.idxOk {μ μ' : Store} {e e' : Term} (hs : Step μ e μ' e') :
    e.idxOk = true → StoreIdxOk μ → e'.idxOk = true ∧ StoreIdxOk μ' := by
  induction hs with
  | op1Eval _ => intro _ hμ; exact ⟨rfl, hμ⟩
  | op2Eval _ => intro _ hμ; exact ⟨rfl, hμ⟩
  | iteTrue => intro hc hμ; simp [Term.idxOk] at hc; exact ⟨hc.1, hμ⟩
  | iteFalse => intro hc hμ; simp [Term.idxOk] at hc; exact ⟨hc.2, hμ⟩
  | beta _ =>
    intro hc hμ; simp [Term.idxOk] at hc
    exact ⟨idxOk_subst0 hc.1 hc.2, hμ⟩
  | betaFix _ =>
    intro hc hμ; simp [Term.idxOk] at hc
    refine ⟨idxOk_subst _ _ (fun x => ?_) hc.1, hμ⟩
    match x with
    | 0 => exact hc.2
    | 1 => exact hc.1
    | n + 2 => rfl
  | letV _ =>
    intro hc hμ; simp [Term.idxOk] at hc
    exact ⟨idxOk_subst0 hc.2 hc.1, hμ⟩
  | mkRecNil => intro _ hμ; exact ⟨rfl, hμ.alloc rfl⟩
  | mkRecCons _ _ hr hcp =>
    intro hc hμ; simp [Term.idxOk] at hc
    have hcs := fun k => cellsIdxOk_drop _ k (hμ _ _ hr)
    obtain ⟨h1, h2⟩ := hcp.idxOk hμ (by simp [cellsIdxOk, hc, hcs])
    exact ⟨rfl, h1.alloc h2⟩
  | mkArgCons _ _ hr =>
    intro hc hμ; simp [Term.idxOk] at hc
    have hcs := fun k => cellsIdxOk_drop _ k (hμ _ _ hr)
    exact ⟨rfl, hμ.alloc (by simp [cellsIdxOk, Obj.idxOk, hc, hcs])⟩
  | projRead _ hr _ hk => intro _ hμ; exact ⟨cellsIdxOk_nth _ _ _ (hμ _ _ hr) hk, hμ⟩
  | projWrite _ _ _ _ _ hcp =>
    intro hc hμ; simp [Term.idxOk] at hc
    obtain ⟨h1, h2⟩ := hcp.idxOk hμ (by simp [cellsIdxOk, hc])
    exact ⟨rfl, h1.setCell h2⟩
  | mkInj _ hcp =>
    intro hc hμ; simp [Term.idxOk] at hc
    obtain ⟨h1, h2⟩ := hcp.idxOk hμ (by simp [cellsIdxOk, hc])
    exact ⟨rfl, h1.alloc (by simpa [cellsIdxOk, Obj.idxOk] using h2)⟩
  | caseHere hp =>
    intro hc hμ; simp [Term.idxOk] at hc
    exact ⟨idxOk_subst0 hc.1 (hμ _ _ hp), hμ⟩
  | caseThere _ _ =>
    intro hc hμ; simp [Term.idxOk] at hc
    exact ⟨idxOk_subst0 hc.2 rfl, hμ⟩
  | mkNil => intro _ hμ; exact ⟨rfl, hμ.alloc rfl⟩
  | mkCons _ hl hcp =>
    intro hc hμ; simp [Term.idxOk] at hc
    have hcs := hμ _ _ hl
    obtain ⟨h1, h2⟩ := hcp.idxOk hμ (by simpa [cellsIdxOk, Obj.idxOk, hc] using hcs)
    exact ⟨rfl, h1.alloc h2⟩
  | newArray _ => intro _ hμ; exact ⟨rfl, hμ.alloc (cellsIdxOk_replicate _)⟩
  | newArrayZ _ => intro _ hμ; exact ⟨rfl, hμ.alloc (cellsIdxOk_replicate_lit _ _)⟩
  | cell hcs _ hk => intro _ hμ; exact ⟨cellsIdxOk_nth _ _ _ (hμ _ _ hcs) hk, hμ⟩
  | cellNew _ _ _ =>
    intro _ hμ; exact ⟨rfl, (hμ.alloc (o := .record _ _) (cellsIdxOk_replicate _)).setCell rfl⟩
  | read hcs _ hk => intro _ hμ; exact ⟨cellsIdxOk_nth _ _ _ (hμ _ _ hcs) hk, hμ⟩
  | length _ => intro _ hμ; exact ⟨rfl, hμ⟩
  | write _ _ _ _ hcp =>
    intro hc hμ; simp [Term.idxOk] at hc
    obtain ⟨h1, h2⟩ := hcp.idxOk hμ (by simp [cellsIdxOk, hc])
    exact ⟨rfl, h1.setCell h2⟩
  | newFarray => intro _ hμ; exact ⟨rfl, hμ.alloc (cellsIdxOk_replicate _)⟩
  | newFarrayZ => intro _ hμ; exact ⟨rfl, hμ.alloc (cellsIdxOk_replicate_lit _ _)⟩
  | newRecord => intro _ hμ; exact ⟨rfl, hμ.alloc (cellsIdxOk_replicate _)⟩
  | fread hcs _ hk => intro _ hμ; exact ⟨cellsIdxOk_nth _ _ _ (hμ _ _ hcs) hk, hμ⟩
  | flength _ => intro _ hμ; exact ⟨rfl, hμ⟩
  | fwrite _ _ _ _ hcp =>
    intro hc hμ; simp [Term.idxOk] at hc
    obtain ⟨h1, h2⟩ := hcp.idxOk hμ (by simp [cellsIdxOk, hc])
    exact ⟨rfl, h1.setCell h2⟩
  | fcopy _ _ _ _ _ => intro _ hμ; exact ⟨copyTm_idxOk _ _ _ _, hμ⟩
  | cut hl _ _ => intro _ hμ; exact ⟨rfl, hμ.set (cellsIdxOk_take _ _ (hμ _ _ hl))⟩
  | unrollRoll _ => intro hc hμ; simp [Term.idxOk] at hc; exact ⟨hc, hμ⟩
  | vliftV _ => intro hc hμ; simp [Term.idxOk] at hc; exact ⟨hc, hμ⟩
  | unpackPack _ =>
    intro hc hμ; simp [Term.idxOk] at hc
    exact ⟨idxOk_subst0 hc.2 hc.1, hμ⟩
  | _ =>
    intro hc hμ
    simp [Term.idxOk] at hc ⊢
    rename_i ih
    first
      | exact ih hc hμ
      | (obtain ⟨h1, h2⟩ := ih (by simp_all) hμ; exact ⟨by simp_all, h2⟩)

theorem Steps.idxOk {μ μ' : Store} {e e' : Term} (hs : Steps μ e μ' e') :
    e.idxOk = true → StoreIdxOk μ → e'.idxOk = true ∧ StoreIdxOk μ' := by
  induction hs with
  | refl => intro hc hμ; exact ⟨hc, hμ⟩
  | step h _ ih =>
    intro hc hμ
    obtain ⟨hc', hμ'⟩ := h.idxOk hc hμ
    exact ih hc' hμ'

/-- A part of a term with only checked indexes, where the part is one of the term's own. -/
macro "idxctx" : tactic =>
  `(tactic| (intro _ h; first | exact h | (simp [Term.idxOk] at h; simp [h])))

end HobbesCore
