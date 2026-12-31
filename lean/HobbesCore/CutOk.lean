/-
A term whose only `unsafeSetLength` are inside functions of a given set, and
what such a function has to be shown to do: called, it leaves every array
that was there as long as it was (`Keeps`). `HobbesCore/Keeps.lean` shows
that a program made of such functions then shortens no array a function did
not make itself.

`HobbesCore/NoCut.lean` is the same with no set of functions.
-/
import HobbesCore.NoCut

namespace HobbesCore

/-- An array as long as another, with every cell written that the other has written. -/
def ArrLe (cs cs' : Cells) : Prop :=
  cs'.length = cs.length ∧ ∀ m v, nth? cs m = some (some v) → ∃ v', nth? cs' m = some (some v')

theorem ArrLe.refl (cs : Cells) : ArrLe cs cs := ⟨rfl, fun _ v h => ⟨v, h⟩⟩

theorem ArrLe.trans {a b c : Cells} (h1 : ArrLe a b) (h2 : ArrLe b c) : ArrLe a c :=
  ⟨h2.1.trans h1.1, fun m v h => by
    obtain ⟨v', h'⟩ := h1.2 m v h
    exact h2.2 m v' h'⟩

/-- Every array of the first store is in the second, as long, with at least the cells written. -/
def Kept (μ μ' : Store) : Prop :=
  ∀ (l : Nat) (cs : Cells), nth? μ l = some (.array cs) →
    ∃ cs', nth? μ' l = some (.array cs') ∧ ArrLe cs cs'

theorem Kept.refl (μ : Store) : Kept μ μ := fun _ cs h => ⟨cs, h, .refl cs⟩

theorem Kept.trans {a b c : Store} (h1 : Kept a b) (h2 : Kept b c) : Kept a c := by
  intro l cs hl
  obtain ⟨cs1, hl1, le1⟩ := h1 l cs hl
  obtain ⟨cs2, hl2, le2⟩ := h2 l cs1 hl1
  exact ⟨cs2, hl2, le1.trans le2⟩

open Classical in
/-- The only `unsafeSetLength` in the term are inside functions of `R`. -/
noncomputable def Term.cutOk (R : Term → Prop) : Term → Bool
  | .var _ => true
  | .lit _ => true
  | .op1 _ a => a.cutOk R
  | .op2 _ a b => a.cutOk R && b.cutOk R
  | .ite c t e => c.cutOk R && t.cutOk R && e.cutOk R
  | .lam b => b.cutOk R
  | .fixfn b => decide (R (.fixfn b)) || b.cutOk R
  | .app f a => f.cutOk R && a.cutOk R
  | .let_ e b => e.cutOk R && b.cutOk R
  | .recNil => true
  | .recCons _ e r => e.cutOk R && r.cutOk R
  | .argCons _ e r => e.cutOk R && r.cutOk R
  | .proj e _ => e.cutOk R
  | .rset e _ v => e.cutOk R && v.cutOk R
  | .inj _ e => e.cutOk R
  | .vcase e _ b r => e.cutOk R && b.cutOk R && r.cutOk R
  | .absurd e => e.cutOk R
  | .arrNil => true
  | .arrCons e a => e.cutOk R && a.cutOk R
  | .aidx _ a i => a.cutOk R && i.cutOk R
  | .alen a => a.cutOk R
  | .anew n => n.cutOk R
  | .anewz _ n => n.cutOk R
  | .acell _ _ a i => a.cutOk R && i.cutOk R
  | .aset _ a i v => a.cutOk R && i.cutOk R && v.cutOk R
  | .acut _ _ => false
  | .fnew _ => true
  | .fnewz _ _ => true
  | .rnew _ => true
  | .flen a => a.cutOk R
  | .fidx _ a i => a.cutOk R && i.cutOk R
  | .fset _ a i v => a.cutOk R && i.cutOk R && v.cutOk R
  | .fcopy _ a s n => a.cutOk R && s.cutOk R && n.cutOk R
  | .loc _ => true
  | .roll e => e.cutOk R
  | .unroll e => e.cutOk R
  | .vlift e => e.cutOk R
  | .rtail e => e.cutOk R
  | .pack e => e.cutOk R
  | .unpack e b => e.cutOk R && b.cutOk R

/-- Every value written to the cells has no `unsafeSetLength` outside the functions of `R`. -/
noncomputable def cellsCutOk (R : Term → Prop) : Cells → Bool
  | [] => true
  | none :: cs => cellsCutOk R cs
  | some v :: cs => v.cutOk R && cellsCutOk R cs

/-- Every value in the object has no `unsafeSetLength` outside the functions of `R`. -/
noncomputable def Obj.cutOk (R : Term → Prop) : Obj → Bool
  | .array cs => cellsCutOk R cs
  | .farray cs => cellsCutOk R cs
  | .record _ cs => cellsCutOk R cs
  | .variant _ v => v.cutOk R

/-- Every value in the store has no `unsafeSetLength` outside the functions of `R`. -/
def StoreCutOk (R : Term → Prop) (μ : Store) : Prop :=
  ∀ (l : Nat) (o : Obj), nth? μ l = some o → o.cutOk R = true

variable {R : Term → Prop}

theorem storeCutOk_empty : StoreCutOk R [] :=
  fun _ _ h => (nth?_nil h).elim

theorem cellsCutOk_nth : ∀ (cs : Cells) (k : Nat) (v : Term),
    cellsCutOk R cs = true → nth? cs k = some (some v) → v.cutOk R = true
  | [], _, _, _, h => (nth?_nil h).elim
  | none :: _, 0, _, _, h => by cases h
  | some _ :: _, 0, _, hc, h => by
    cases h
    simp [cellsCutOk] at hc
    exact hc.1
  | none :: cs, k + 1, v, hc, h => cellsCutOk_nth cs k v hc h
  | some _ :: cs, k + 1, v, hc, h => by
    simp [cellsCutOk] at hc
    exact cellsCutOk_nth cs k v hc.2 h

theorem cellsCutOk_setNth : ∀ (cs : Cells) (k : Nat) (c : Option Term),
    cellsCutOk R cs = true → cellsCutOk R [c] = true → cellsCutOk R (setNth cs k c) = true
  | [], _, _, _, _ => rfl
  | d :: cs, 0, c, hc, h => by
    cases d <;> cases c <;> simp_all [cellsCutOk, setNth]
  | d :: cs, k + 1, c, hc, h => by
    have ih := cellsCutOk_setNth cs k c
    cases d <;> simp_all [cellsCutOk, setNth]

theorem cellsCutOk_replicate : ∀ (n : Nat), cellsCutOk R (List.replicate n none) = true
  | 0 => rfl
  | n + 1 => cellsCutOk_replicate n

theorem cellsCutOk_replicate_lit (c : Const) : ∀ (n : Nat),
    cellsCutOk R (List.replicate n (some (.lit c))) = true
  | 0 => rfl
  | n + 1 => by simp [List.replicate_succ, cellsCutOk, Term.cutOk, cellsCutOk_replicate_lit c n]

theorem cellsCutOk_drop : ∀ (cs : Cells) (k : Nat),
    cellsCutOk R cs = true → cellsCutOk R (cs.drop k) = true
  | _, 0, h => h
  | [], _ + 1, _ => rfl
  | none :: cs, k + 1, h => cellsCutOk_drop cs k (by simpa [cellsCutOk] using h)
  | some v :: cs, k + 1, h => cellsCutOk_drop cs k (by simp [cellsCutOk] at h; exact h.2)

theorem cellsCutOk_take_append : ∀ (cs cs1 : Cells) (j : Nat),
    cellsCutOk R cs = true → cellsCutOk R cs1 = true → cellsCutOk R (cs.take j ++ cs1) = true
  | _, _, 0, _, h1 => by simpa using h1
  | [], _, _ + 1, _, h1 => by simpa using h1
  | none :: cs, cs1, j + 1, h, h1 => by simpa [cellsCutOk] using cellsCutOk_take_append cs cs1 j (by simpa [cellsCutOk] using h) h1
  | some v :: cs, cs1, j + 1, h, h1 => by
    simp [cellsCutOk] at h
    simpa [cellsCutOk, h.1] using cellsCutOk_take_append cs cs1 j h.2 h1

theorem RecRef.cutOk {v : Term} {a k : Nat} (h : RecRef v a k) : v.cutOk R = true := by
  induction h with
  | loc => rfl
  | tail _ ih => simpa [Term.cutOk] using ih

/-- A term with no `unsafeSetLength` at all is one. -/
theorem copyTm_cutOk (l r : Nat) : ∀ (m i : Nat), (copyTm l r i m).cutOk R = true
  | 0, _ => rfl
  | m + 1, i => by simp [copyTm, Term.cutOk, copyTm_cutOk l r m (i + 1)]

theorem cutOk_of_noCut (e : Term) : e.noCut = true → e.cutOk R = true := by
  induction e <;> simp_all [Term.noCut, Term.cutOk]

/-- The functions of `R` have no free variable. -/
def ClosedTerms (R : Term → Prop) : Prop :=
  ∀ F, R F → (∀ σ : Nat → Term, F.subst σ = F) ∧ (∀ ξ : Nat → Nat, F.rename ξ = F)

theorem cutOk_rename (hR : ClosedTerms R) (e : Term) :
    ∀ (ξ : Nat → Nat), e.cutOk R = true → (e.rename ξ).cutOk R = true := by
  induction e with
  | fixfn b ih =>
    intro ξ h
    by_cases hF : R (.fixfn b)
    · rw [(hR _ hF).2 ξ]; exact h
    · simp [Term.cutOk, hF] at h
      simp [Term.rename, Term.cutOk, ih _ h]
  | _ => intro ξ h; simp only [Term.rename, Term.cutOk] at h ⊢ <;> simp_all

theorem cutOk_upTm (hR : ClosedTerms R) {σ : Nat → Term} (h : ∀ x, (σ x).cutOk R = true) :
    ∀ x, (upTm σ x).cutOk R = true := by
  intro x
  cases x with
  | zero => rfl
  | succ n => exact cutOk_rename hR _ _ (h n)

theorem cutOk_subst (hR : ClosedTerms R) (e : Term) :
    ∀ (σ : Nat → Term), (∀ x, (σ x).cutOk R = true) → e.cutOk R = true →
      (e.subst σ).cutOk R = true := by
  induction e with
  | var x => intro σ hσ _; exact hσ x
  | fixfn b ih =>
    intro σ hσ h
    by_cases hF : R (.fixfn b)
    · rw [(hR _ hF).1 σ]; exact h
    · simp [Term.cutOk, hF] at h
      simp [Term.subst, Term.cutOk, ih _ (cutOk_upTm hR (cutOk_upTm hR hσ)) h]
  | _ =>
    intro σ hσ hc
    (try simp [Term.subst, Term.cutOk] at hc ⊢) <;> (try simp_all [cutOk_upTm])

theorem cutOk_subst0 (hR : ClosedTerms R) {b v : Term} (hb : b.cutOk R = true)
    (hv : v.cutOk R = true) : (b.subst0 v).cutOk R = true :=
  cutOk_subst hR b _ (fun x => by cases x <;> simp [instTm, Term.cutOk, hv]) hb

theorem StoreCutOk.alloc {μ : Store} {o : Obj} (hμ : StoreCutOk R μ)
    (ho : o.cutOk R = true) : StoreCutOk R (μ ++ [o]) := by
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

theorem StoreCutOk.set {μ : Store} {l : Nat} {o : Obj} (hμ : StoreCutOk R μ)
    (ho : o.cutOk R = true) : StoreCutOk R (setNth μ l o) := by
  intro l' o' hl'
  rcases nth?_setNth _ _ _ l' o' hl' with ⟨_, h2⟩ | hold
  · subst h2
    exact ho
  · exact hμ _ _ hold

theorem StoreCutOk.setCell {μ : Store} {l k : Nat} {c : Option Term} (hμ : StoreCutOk R μ)
    (hc : cellsCutOk R [c] = true) : StoreCutOk R (setCell μ l k c) := by
  unfold HobbesCore.setCell
  split
  · next o ho =>
    refine hμ.set ?_
    have := hμ _ _ ho
    cases o with
    | array cs => exact cellsCutOk_setNth cs k c this hc
    | farray cs => exact cellsCutOk_setNth cs k c this hc
    | record ls cs => exact cellsCutOk_setNth cs k c this hc
    | variant l v => exact this
  · exact hμ

/-- Storing values with no `unsafeSetLength` outside the functions of `R` leaves a store of such values. -/
theorem CopyAll.cutOk {μ μ' : Store} {ds ss rs : Cells} (h : CopyAll μ ds ss μ' rs) :
    StoreCutOk R μ → cellsCutOk R ss = true → StoreCutOk R μ' ∧ cellsCutOk R rs = true := by
  induction h with
  | nil => intro hμ _; exact ⟨hμ, rfl⟩
  | unwritten _ ih => intro hμ hc; exact ih hμ hc
  | shared _ _ ih =>
    intro hμ hc
    simp [cellsCutOk] at hc
    obtain ⟨h1, h2⟩ := ih hμ hc.2
    exact ⟨h1, by simp [cellsCutOk, hc.1, h2]⟩
  | recNew _ hs _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsCutOk] at hc
    obtain ⟨h1, h2⟩ := ih1 hμ (cellsCutOk_drop _ _ (hμ _ _ hs))
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc h2) hc.2
    exact ⟨h3, by simp [cellsCutOk, Term.cutOk, h4]⟩
  | recInto _ hd hs hc0 _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsCutOk] at hc
    obtain ⟨h1, h2⟩ := ih1 hμ (cellsCutOk_drop _ _ (hμ _ _ hs))
    obtain ⟨h3, h4⟩ := ih2 (h1.set (cellsCutOk_take_append _ _ _ (hμ _ _ hc0) h2)) hc.2
    exact ⟨h3, by simp [cellsCutOk, hd.cutOk, h4]⟩
  | farrNew hs _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsCutOk] at hc
    obtain ⟨h1, h2⟩ := ih1 hμ (hμ _ _ hs)
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc h2) hc.2
    exact ⟨h3, by simp [cellsCutOk, Term.cutOk, h4]⟩
  | farrInto hs _ _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsCutOk] at hc
    obtain ⟨h1, h2⟩ := ih1 hμ (hμ _ _ hs)
    obtain ⟨h3, h4⟩ := ih2 (h1.set h2) hc.2
    exact ⟨h3, by simp [cellsCutOk, Term.cutOk, h4]⟩
  | varNew hs _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsCutOk] at hc
    have hv := hμ _ _ hs
    obtain ⟨h1, h2⟩ := ih1 hμ (by simpa [cellsCutOk, Obj.cutOk] using hv)
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc (by simpa [cellsCutOk, Obj.cutOk] using h2)) hc.2
    exact ⟨h3, by simp [cellsCutOk, Term.cutOk, h4]⟩
  | varInto hs _ _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsCutOk] at hc
    have hv := hμ _ _ hs
    obtain ⟨h1, h2⟩ := ih1 hμ (by simpa [cellsCutOk, Obj.cutOk] using hv)
    obtain ⟨h3, h4⟩ := ih2 (h1.set (by simpa [cellsCutOk, Obj.cutOk] using h2)) hc.2
    exact ⟨h3, by simp [cellsCutOk, Term.cutOk, h4]⟩
  | varOver hs _ _ _ _ ih1 ih2 =>
    intro hμ hc
    simp [cellsCutOk] at hc
    have hv := hμ _ _ hs
    obtain ⟨h1, h2⟩ := ih1 hμ (by simpa [cellsCutOk, Obj.cutOk] using hv)
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc (by simpa [cellsCutOk, Obj.cutOk] using h2)) hc.2
    exact ⟨h3, by simp [cellsCutOk, Term.cutOk, h4]⟩

/--
What a function of `R` has to be shown to do: where it is called and comes
back, every array that was in the store is still there, as long, with at
least the cells written; and what it gives back, and the store, have no
`unsafeSetLength` outside the functions of `R`.
-/
def Keeps (R : Term → Prop) (F : Term) : Prop :=
  ∀ (μ : Store) (v : Term) (S : Ctx) (A : Ty), StoreCutOk R μ → v.cutOk R = true → Value v →
    StoreOk S μ → HasType S [] (.app F v) A →
    ∀ (μ' : Store) (w : Term), Steps μ (.app F v) μ' w → Value w →
      Kept μ μ' ∧ w.cutOk R = true ∧ StoreCutOk R μ'

end HobbesCore
