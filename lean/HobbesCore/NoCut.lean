/-
A term with no `unsafeSetLength` in it, in a store that holds no such term,
never shortens an array: what `Step.arrays` in `HobbesCore/Frame.lean` needs
to say that a function a loop is handed leaves the loop's source as long as
it was.
-/
import HobbesCore.Soundness

namespace HobbesCore

/-- No `unsafeSetLength` in the term, wherever. -/
def Term.noCut : Term → Bool
  | .var _ => true
  | .lit _ => true
  | .op1 _ a => a.noCut
  | .op2 _ a b => a.noCut && b.noCut
  | .ite c t e => c.noCut && t.noCut && e.noCut
  | .lam b => b.noCut
  | .fixfn b => b.noCut
  | .app f a => f.noCut && a.noCut
  | .let_ e b => e.noCut && b.noCut
  | .recNil => true
  | .recCons _ e r => e.noCut && r.noCut
  | .argCons _ e r => e.noCut && r.noCut
  | .proj e _ => e.noCut
  | .rset e _ v => e.noCut && v.noCut
  | .inj _ e => e.noCut
  | .vcase e _ b r => e.noCut && b.noCut && r.noCut
  | .absurd e => e.noCut
  | .arrNil => true
  | .arrCons e a => e.noCut && a.noCut
  | .aidx _ a i => a.noCut && i.noCut
  | .alen a => a.noCut
  | .anew n => n.noCut
  | .anewz _ n => n.noCut
  | .acell _ _ a i => a.noCut && i.noCut
  | .aset _ a i v => a.noCut && i.noCut && v.noCut
  | .acut _ _ => false
  | .fnew _ => true
  | .fnewz _ _ => true
  | .rnew _ => true
  | .flen a => a.noCut
  | .fidx _ a i => a.noCut && i.noCut
  | .fset _ a i v => a.noCut && i.noCut && v.noCut
  | .fcopy _ a s n => a.noCut && s.noCut && n.noCut
  | .loc _ => true
  | .roll e => e.noCut
  | .unroll e => e.noCut
  | .vlift e => e.noCut
  | .rtail e => e.noCut
  | .pack e => e.noCut
  | .unpack e b => e.noCut && b.noCut

/-- Every value written to the cells has no `unsafeSetLength` in it. -/
def cellsNoCut : Cells → Bool
  | [] => true
  | none :: cs => cellsNoCut cs
  | some v :: cs => v.noCut && cellsNoCut cs

/-- Every value in the object has no `unsafeSetLength` in it. -/
def Obj.noCut : Obj → Bool
  | .array cs => cellsNoCut cs
  | .farray cs => cellsNoCut cs
  | .record _ cs => cellsNoCut cs
  | .variant _ v => v.noCut

/-- Every value in the store has no `unsafeSetLength` in it. -/
def StoreNoCut (μ : Store) : Prop :=
  ∀ (l : Nat) (o : Obj), nth? μ l = some o → o.noCut = true

theorem storeNoCut_empty : StoreNoCut [] :=
  fun _ _ h => (nth?_nil h).elim

theorem cellsNoCut_nth : ∀ (cs : Cells) (k : Nat) (v : Term),
    cellsNoCut cs = true → nth? cs k = some (some v) → v.noCut = true
  | [], _, _, _, h => (nth?_nil h).elim
  | none :: _, 0, _, _, h => by cases h
  | some _ :: _, 0, _, hc, h => by
    cases h
    simp [cellsNoCut] at hc
    exact hc.1
  | none :: cs, k + 1, v, hc, h => cellsNoCut_nth cs k v hc h
  | some _ :: cs, k + 1, v, hc, h => by
    simp [cellsNoCut] at hc
    exact cellsNoCut_nth cs k v hc.2 h

theorem cellsNoCut_setNth : ∀ (cs : Cells) (k : Nat) (c : Option Term),
    cellsNoCut cs = true → cellsNoCut [c] = true → cellsNoCut (setNth cs k c) = true
  | [], _, _, _, _ => rfl
  | d :: cs, 0, c, hc, h => by
    cases d <;> cases c <;> simp_all [cellsNoCut, setNth]
  | d :: cs, k + 1, c, hc, h => by
    have ih := cellsNoCut_setNth cs k c
    cases d <;> simp_all [cellsNoCut, setNth]

theorem cellsNoCut_replicate : ∀ (n : Nat), cellsNoCut (List.replicate n none) = true
  | 0 => rfl
  | n + 1 => cellsNoCut_replicate n

theorem cellsNoCut_replicate_lit (c : Const) : ∀ (n : Nat),
    cellsNoCut (List.replicate n (some (.lit c))) = true
  | 0 => rfl
  | n + 1 => by simp [List.replicate_succ, cellsNoCut, Term.noCut, cellsNoCut_replicate_lit c n]

theorem cellsNoCut_drop : ∀ (cs : Cells) (k : Nat),
    cellsNoCut cs = true → cellsNoCut (cs.drop k) = true
  | _, 0, h => h
  | [], _ + 1, _ => rfl
  | none :: cs, k + 1, h => cellsNoCut_drop cs k (by simpa [cellsNoCut] using h)
  | some v :: cs, k + 1, h => cellsNoCut_drop cs k (by simp [cellsNoCut] at h; exact h.2)

theorem cellsNoCut_take_append : ∀ (cs cs1 : Cells) (j : Nat),
    cellsNoCut cs = true → cellsNoCut cs1 = true → cellsNoCut (cs.take j ++ cs1) = true
  | _, _, 0, _, h1 => by simpa using h1
  | [], _, _ + 1, _, h1 => by simpa using h1
  | none :: cs, cs1, j + 1, h, h1 => by simpa [cellsNoCut] using cellsNoCut_take_append cs cs1 j (by simpa [cellsNoCut] using h) h1
  | some v :: cs, cs1, j + 1, h, h1 => by
    simp [cellsNoCut] at h
    simpa [cellsNoCut, h.1] using cellsNoCut_take_append cs cs1 j h.2 h1

theorem RecRef.noCut {v : Term} {a k : Nat} (h : RecRef v a k) : v.noCut = true := by
  induction h with
  | loc => rfl
  | tail _ ih => simpa [Term.noCut] using ih

theorem copyTm_noCut (l r : Nat) : ∀ (m i : Nat), (copyTm l r i m).noCut = true
  | 0, _ => rfl
  | m + 1, i => by simp [copyTm, Term.noCut, copyTm_noCut l r m (i + 1)]

theorem noCut_rename (e : Term) :
    ∀ (ξ : Nat → Nat), (e.rename ξ).noCut = e.noCut := by
  induction e <;> intro ξ <;> simp_all [Term.rename, Term.noCut]

theorem noCut_upTm {σ : Nat → Term} (h : ∀ x, (σ x).noCut = true) :
    ∀ x, (upTm σ x).noCut = true := by
  intro x
  cases x with
  | zero => rfl
  | succ n => simp [upTm, noCut_rename, h n]

theorem noCut_subst (e : Term) :
    ∀ (σ : Nat → Term), (∀ x, (σ x).noCut = true) → e.noCut = true →
      (e.subst σ).noCut = true := by
  induction e with
  | var x => intro σ hσ _; exact hσ x
  | fixfn b ih =>
    intro σ hσ hc; exact ih _ (noCut_upTm (noCut_upTm hσ)) hc
  | _ =>
    intro σ hσ hc
    (try simp [Term.subst, Term.noCut] at hc ⊢) <;> (try simp_all [noCut_upTm])

theorem noCut_subst0 {b v : Term} (hb : b.noCut = true)
    (hv : v.noCut = true) : (b.subst0 v).noCut = true :=
  noCut_subst b _ (fun x => by cases x <;> simp [instTm, Term.noCut, hv]) hb

theorem StoreNoCut.alloc {μ : Store} {o : Obj} (hμ : StoreNoCut μ)
    (ho : o.noCut = true) : StoreNoCut (μ ++ [o]) := by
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

theorem StoreNoCut.set {μ : Store} {l : Nat} {o : Obj} (hμ : StoreNoCut μ)
    (ho : o.noCut = true) : StoreNoCut (setNth μ l o) := by
  intro l' o' hl'
  rcases nth?_setNth _ _ _ l' o' hl' with ⟨_, h2⟩ | hold
  · subst h2
    exact ho
  · exact hμ _ _ hold

theorem StoreNoCut.setCell {μ : Store} {l k : Nat} {c : Option Term} (hμ : StoreNoCut μ)
    (hc : cellsNoCut [c] = true) : StoreNoCut (setCell μ l k c) := by
  unfold HobbesCore.setCell
  split
  · next o ho =>
    refine hμ.set ?_
    have := hμ _ _ ho
    cases o with
    | array cs => exact cellsNoCut_setNth cs k c this hc
    | farray cs => exact cellsNoCut_setNth cs k c this hc
    | record ls cs => exact cellsNoCut_setNth cs k c this hc
    | variant l v => exact this
  · exact hμ

/-- Storing values with no `unsafeSetLength` in them leaves a store of such values. -/
theorem CopyAll.noCut {μ μ' : Store} {ds ss rs : Cells} (h : CopyAll μ ds ss μ' rs) :
    StoreNoCut μ → cellsNoCut ss = true → StoreNoCut μ' ∧ cellsNoCut rs = true := by
  induction h with
  | nil => intro hμ _; exact ⟨hμ, rfl⟩
  | unwritten _ ih => intro hμ hc; exact ih hμ hc
  | shared _ _ ih =>
    intro hμ hc
    simp [cellsNoCut] at hc
    obtain ⟨h1, h2⟩ := ih hμ hc.2
    exact ⟨h1, by simp [cellsNoCut, hc.1, h2]⟩
  | recNew _ hs _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsNoCut] at hc
    obtain ⟨h1, h2⟩ := ih1 hμ (cellsNoCut_drop _ _ (hμ _ _ hs))
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc h2) hc.2
    exact ⟨h3, by simp [cellsNoCut, Term.noCut, h4]⟩
  | recInto _ hd hs hc0 _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsNoCut] at hc
    obtain ⟨h1, h2⟩ := ih1 hμ (cellsNoCut_drop _ _ (hμ _ _ hs))
    obtain ⟨h3, h4⟩ := ih2 (h1.set (cellsNoCut_take_append _ _ _ (hμ _ _ hc0) h2)) hc.2
    exact ⟨h3, by simp [cellsNoCut, hd.noCut, h4]⟩
  | farrNew hs _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsNoCut] at hc
    obtain ⟨h1, h2⟩ := ih1 hμ (hμ _ _ hs)
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc h2) hc.2
    exact ⟨h3, by simp [cellsNoCut, Term.noCut, h4]⟩
  | farrInto hs _ _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsNoCut] at hc
    obtain ⟨h1, h2⟩ := ih1 hμ (hμ _ _ hs)
    obtain ⟨h3, h4⟩ := ih2 (h1.set h2) hc.2
    exact ⟨h3, by simp [cellsNoCut, Term.noCut, h4]⟩
  | varNew hs _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsNoCut] at hc
    have hv := hμ _ _ hs
    obtain ⟨h1, h2⟩ := ih1 hμ (by simpa [cellsNoCut, Obj.noCut] using hv)
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc (by simpa [cellsNoCut, Obj.noCut] using h2)) hc.2
    exact ⟨h3, by simp [cellsNoCut, Term.noCut, h4]⟩
  | varInto hs _ _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsNoCut] at hc
    have hv := hμ _ _ hs
    obtain ⟨h1, h2⟩ := ih1 hμ (by simpa [cellsNoCut, Obj.noCut] using hv)
    obtain ⟨h3, h4⟩ := ih2 (h1.set (by simpa [cellsNoCut, Obj.noCut] using h2)) hc.2
    exact ⟨h3, by simp [cellsNoCut, Term.noCut, h4]⟩
  | varOver hs _ _ _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsNoCut] at hc
    have hv := hμ _ _ hs
    obtain ⟨h1, h2⟩ := ih1 hμ (by simpa [cellsNoCut, Obj.noCut] using hv)
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc (by simpa [cellsNoCut, Obj.noCut] using h2)) hc.2
    exact ⟨h3, by simp [cellsNoCut, Term.noCut, h4]⟩

/--
One step keeps it so: it leaves a term with no `unsafeSetLength` in them, and a store
that holds only such values.
-/
theorem Step.noCut {μ μ' : Store} {e e' : Term} (hs : Step μ e μ' e') :
    e.noCut = true → StoreNoCut μ → e'.noCut = true ∧ StoreNoCut μ' := by
  induction hs with
  | op1Eval _ => intro _ hμ; exact ⟨rfl, hμ⟩
  | op2Eval _ => intro _ hμ; exact ⟨rfl, hμ⟩
  | iteTrue => intro hc hμ; simp [Term.noCut] at hc; exact ⟨hc.1, hμ⟩
  | iteFalse => intro hc hμ; simp [Term.noCut] at hc; exact ⟨hc.2, hμ⟩
  | beta _ =>
    intro hc hμ; simp [Term.noCut] at hc
    exact ⟨noCut_subst0 hc.1 hc.2, hμ⟩
  | betaFix _ =>
    intro hc hμ; simp [Term.noCut] at hc
    refine ⟨noCut_subst _ _ (fun x => ?_) hc.1, hμ⟩
    match x with
    | 0 => exact hc.2
    | 1 => exact hc.1
    | n + 2 => rfl
  | letV _ =>
    intro hc hμ; simp [Term.noCut] at hc
    exact ⟨noCut_subst0 hc.2 hc.1, hμ⟩
  | mkRecNil => intro _ hμ; exact ⟨rfl, hμ.alloc rfl⟩
  | mkRecCons _ _ hr hcp =>
    intro hc hμ; simp [Term.noCut] at hc
    have hcs := fun k => cellsNoCut_drop _ k (hμ _ _ hr)
    obtain ⟨h1, h2⟩ := hcp.noCut hμ (by simp [cellsNoCut, hc, hcs])
    exact ⟨rfl, h1.alloc h2⟩
  | mkArgCons _ _ hr =>
    intro hc hμ; simp [Term.noCut] at hc
    have hcs := fun k => cellsNoCut_drop _ k (hμ _ _ hr)
    exact ⟨rfl, hμ.alloc (by simp [cellsNoCut, Obj.noCut, hc, hcs])⟩
  | projRead _ hr _ hk => intro _ hμ; exact ⟨cellsNoCut_nth _ _ _ (hμ _ _ hr) hk, hμ⟩
  | projWrite _ _ _ _ _ hcp =>
    intro hc hμ; simp [Term.noCut] at hc
    obtain ⟨h1, h2⟩ := hcp.noCut hμ (by simp [cellsNoCut, hc])
    exact ⟨rfl, h1.setCell h2⟩
  | mkInj _ hcp =>
    intro hc hμ; simp [Term.noCut] at hc
    obtain ⟨h1, h2⟩ := hcp.noCut hμ (by simp [cellsNoCut, hc])
    exact ⟨rfl, h1.alloc (by simpa [cellsNoCut, Obj.noCut] using h2)⟩
  | caseHere hp =>
    intro hc hμ; simp [Term.noCut] at hc
    exact ⟨noCut_subst0 hc.1 (hμ _ _ hp), hμ⟩
  | caseThere _ _ =>
    intro hc hμ; simp [Term.noCut] at hc
    exact ⟨noCut_subst0 hc.2 rfl, hμ⟩
  | mkNil => intro _ hμ; exact ⟨rfl, hμ.alloc rfl⟩
  | mkCons _ hl hcp =>
    intro hc hμ; simp [Term.noCut] at hc
    have hcs := hμ _ _ hl
    obtain ⟨h1, h2⟩ := hcp.noCut hμ (by simpa [cellsNoCut, Obj.noCut, hc] using hcs)
    exact ⟨rfl, h1.alloc h2⟩
  | newArray _ => intro _ hμ; exact ⟨rfl, hμ.alloc (cellsNoCut_replicate _)⟩
  | newArrayZ _ => intro _ hμ; exact ⟨rfl, hμ.alloc (cellsNoCut_replicate_lit _ _)⟩
  | cell hcs _ hk => intro _ hμ; exact ⟨cellsNoCut_nth _ _ _ (hμ _ _ hcs) hk, hμ⟩
  | cellNew _ _ _ =>
    intro _ hμ; exact ⟨rfl, (hμ.alloc (o := .record _ _) (cellsNoCut_replicate _)).setCell rfl⟩
  | read hcs _ hk => intro _ hμ; exact ⟨cellsNoCut_nth _ _ _ (hμ _ _ hcs) hk, hμ⟩
  | length _ => intro _ hμ; exact ⟨rfl, hμ⟩
  | write _ _ _ _ hcp =>
    intro hc hμ; simp [Term.noCut] at hc
    obtain ⟨h1, h2⟩ := hcp.noCut hμ (by simp [cellsNoCut, hc])
    exact ⟨rfl, h1.setCell h2⟩
  | newFarray => intro _ hμ; exact ⟨rfl, hμ.alloc (cellsNoCut_replicate _)⟩
  | newFarrayZ => intro _ hμ; exact ⟨rfl, hμ.alloc (cellsNoCut_replicate_lit _ _)⟩
  | newRecord => intro _ hμ; exact ⟨rfl, hμ.alloc (cellsNoCut_replicate _)⟩
  | fread hcs _ hk => intro _ hμ; exact ⟨cellsNoCut_nth _ _ _ (hμ _ _ hcs) hk, hμ⟩
  | flength _ => intro _ hμ; exact ⟨rfl, hμ⟩
  | fwrite _ _ _ _ hcp =>
    intro hc hμ; simp [Term.noCut] at hc
    obtain ⟨h1, h2⟩ := hcp.noCut hμ (by simp [cellsNoCut, hc])
    exact ⟨rfl, h1.setCell h2⟩
  | fcopy _ _ _ _ _ => intro _ hμ; exact ⟨copyTm_noCut _ _ _ _, hμ⟩
  | cut _ _ _ => intro hc; simp [Term.noCut] at hc
  | acutA _ _ => intro hc; simp [Term.noCut] at hc
  | acutN _ _ _ => intro hc; simp [Term.noCut] at hc
  | unrollRoll _ => intro hc hμ; simp [Term.noCut] at hc; exact ⟨hc, hμ⟩
  | vliftV _ => intro hc hμ; simp [Term.noCut] at hc; exact ⟨hc, hμ⟩
  | unpackPack _ =>
    intro hc hμ; simp [Term.noCut] at hc
    exact ⟨noCut_subst0 hc.2 hc.1, hμ⟩
  | _ =>
    intro hc hμ
    simp [Term.noCut] at hc ⊢
    rename_i ih
    first
      | exact ih hc hμ
      | (obtain ⟨h1, h2⟩ := ih (by simp_all) hμ; exact ⟨by simp_all, h2⟩)

theorem Steps.noCut {μ μ' : Store} {e e' : Term} (hs : Steps μ e μ' e') :
    e.noCut = true → StoreNoCut μ → e'.noCut = true ∧ StoreNoCut μ' := by
  induction hs with
  | refl => intro hc hμ; exact ⟨hc, hμ⟩
  | step h _ ih =>
    intro hc hμ
    obtain ⟨hc', hμ'⟩ := h.noCut hc hμ
    exact ih hc' hμ'

end HobbesCore
