/-
The terms whose only allocations are inside functions of a given set, and the
stores where everything is written, but for arrays that are being filled.

This is what `HobbesCore/Programs.lean` is stated with. It is apart from that
file so that the proofs of the functions that fill an array
(`HobbesCore/Fill*.lean`) can say what they leave in the store.
-/
import HobbesCore.Copy
import HobbesCore.CutOk

namespace HobbesCore

/--
The only `newArray` and `newPrim` in the term are inside functions of `R`, or
inside a call that is itself in `R`: a closed call, as `fixedRange` is of
`initFixedRange` with `newPrim()` for its argument.
-/
def Term.Ok (R : Term → Prop) : Term → Prop
  | .var _ => True
  | .lit _ => True
  | .op1 _ a => a.Ok R
  | .op2 _ a b => a.Ok R ∧ b.Ok R
  | .ite c t e => c.Ok R ∧ t.Ok R ∧ e.Ok R
  | .lam b => b.Ok R
  | .fixfn b => R (.fixfn b) ∨ b.Ok R
  | .app f a => (f.Ok R ∧ a.Ok R) ∨ R (.app f a)
  | .let_ e b => e.Ok R ∧ b.Ok R
  | .recNil => True
  | .recCons _ e r => e.Ok R ∧ r.Ok R
  | .argCons _ e r => e.Ok R ∧ r.Ok R
  | .proj e _ => e.Ok R
  | .rset e _ v => e.Ok R ∧ v.Ok R
  | .inj _ e => e.Ok R
  | .vcase e _ b r => e.Ok R ∧ b.Ok R ∧ r.Ok R
  | .absurd e => e.Ok R
  | .arrNil => True
  | .arrCons e a => e.Ok R ∧ a.Ok R
  | .aidx _ a i => a.Ok R ∧ i.Ok R
  | .alen a => a.Ok R
  | .anew _ => False
  | .anewz _ n => n.Ok R
  | .acell _ _ a i => a.Ok R ∧ i.Ok R
  | .aset _ a i v => a.Ok R ∧ i.Ok R ∧ v.Ok R
  | .acut _ _ => False
  | .fnew _ => False
  | .fnewz _ _ => True
  | .rnew _ => False
  | .flen a => a.Ok R
  | .fidx _ a i => a.Ok R ∧ i.Ok R
  | .fset _ a i v => a.Ok R ∧ i.Ok R ∧ v.Ok R
  | .fcopy _ a s n => a.Ok R ∧ s.Ok R ∧ n.Ok R
  | .loc _ => True
  | .roll e => e.Ok R
  | .unroll e => e.Ok R
  | .vlift e => e.Ok R
  | .rtail e => e.Ok R
  | .pack e => e.Ok R
  | .unpack e b => e.Ok R ∧ b.Ok R

variable {R : Term → Prop}

theorem copyTm_ok (l r : Nat) : ∀ (m i : Nat), (copyTm l r i m).Ok R
  | 0, _ => trivial
  | m + 1, i => ⟨⟨trivial, trivial, trivial, trivial⟩, copyTm_ok l r m (i + 1)⟩

theorem Term.Ok.rename (hR : ClosedTerms R) (e : Term) :
    ∀ (ξ : Nat → Nat), e.Ok R → (e.rename ξ).Ok R := by
  induction e with
  | fixfn b ih =>
    intro ξ h
    rcases h with h | h
    · rw [(hR _ h).2 ξ]; exact .inl h
    · exact .inr (ih _ h)
  | app f a ihf iha =>
    intro ξ h
    rcases h with h | h
    · exact .inl ⟨ihf _ h.1, iha _ h.2⟩
    · rw [(hR _ h).2 ξ]; exact .inr h
  | _ => intro ξ h; simp only [Term.rename, Term.Ok] at h ⊢ <;> simp_all

theorem ok_upTm (hR : ClosedTerms R) {σ : Nat → Term} (h : ∀ x, (σ x).Ok R) :
    ∀ x, (upTm σ x).Ok R := by
  intro x
  cases x with
  | zero => trivial
  | succ n => exact Term.Ok.rename hR _ _ (h n)

theorem Term.Ok.subst (hR : ClosedTerms R) (e : Term) :
    ∀ (σ : Nat → Term), (∀ x, (σ x).Ok R) → e.Ok R → (e.subst σ).Ok R := by
  induction e with
  | var x => intro σ hσ _; exact hσ x
  | app f a ihf iha =>
    intro σ hσ h
    rcases h with h | h
    · exact .inl ⟨ihf _ hσ h.1, iha _ hσ h.2⟩
    · rw [(hR _ h).1 σ]; exact .inr h
  | fixfn b ih =>
    intro σ hσ h
    rcases h with h | h
    · rw [(hR _ h).1 σ]; exact .inl h
    · exact .inr (ih _ (ok_upTm hR (ok_upTm hR hσ)) h)
  | _ =>
    intro σ hσ h
    simp only [Term.subst, Term.Ok] at h ⊢ <;> (try simp_all [ok_upTm])

theorem Term.Ok.subst0 (hR : ClosedTerms R) {b v : Term} (hb : b.Ok R) (hv : v.Ok R) :
    (b.subst0 v).Ok R :=
  Term.Ok.subst hR b _ (fun x => by cases x <;> simp [instTm, Term.Ok, hv]) hb

/-- Every cell is written, with a value that is `Ok R`. -/
def cellsOk (R : Term → Prop) : Cells → Prop
  | [] => True
  | none :: _ => False
  | some v :: cs => v.Ok R ∧ cellsOk R cs

/-- Every member of the object is written. -/
def Obj.ok (R : Term → Prop) : Obj → Prop
  | .array cs => cellsOk R cs
  | .farray cs => cellsOk R cs
  | .record _ cs => cellsOk R cs
  | .variant _ v => v.Ok R

theorem cellsOk_nth : ∀ (cs : Cells) (k : Nat) (v : Term),
    cellsOk R cs → nth? cs k = some (some v) → v.Ok R
  | [], _, _, _, h => (nth?_nil h).elim
  | none :: _, _, _, hc, _ => hc.elim
  | some _ :: _, 0, _, hc, h => by cases h; exact hc.1
  | some _ :: cs, k + 1, v, hc, h => cellsOk_nth cs k v hc.2 h

theorem cellsOk_no_blank : ∀ (cs : Cells) (k : Nat),
    cellsOk R cs → nth? cs k ≠ some none
  | [], _, _, h => (nth?_nil h).elim
  | none :: _, _, hc, _ => hc.elim
  | some _ :: _, 0, _, h => by cases h
  | some _ :: cs, k + 1, hc, h => cellsOk_no_blank cs k hc.2 h

theorem cellsOk_setNth : ∀ (cs : Cells) (k : Nat) (c : Option Term),
    cellsOk R cs → cellsOk R [c] → cellsOk R (setNth cs k c)
  | [], _, _, _, _ => trivial
  | d :: cs, 0, c, hc, h => by
    cases d <;> cases c <;> simp_all [cellsOk, setNth]
  | d :: cs, k + 1, c, hc, h => by
    have ih := cellsOk_setNth cs k c
    cases d <;> simp_all [cellsOk, setNth]

theorem cellsOk_drop : ∀ (cs : Cells) (k : Nat), cellsOk R cs → cellsOk R (cs.drop k)
  | _, 0, h => h
  | [], _ + 1, _ => trivial
  | none :: _, _ + 1, h => h.elim
  | some _ :: cs, k + 1, h => cellsOk_drop cs k h.2

theorem cellsOk_take_append : ∀ (cs cs1 : Cells) (j : Nat),
    cellsOk R cs → cellsOk R cs1 → cellsOk R (cs.take j ++ cs1)
  | _, _, 0, _, h1 => by simpa using h1
  | [], _, _ + 1, _, h1 => by simpa using h1
  | none :: _, _, _ + 1, h, _ => h.elim
  | some v :: cs, cs1, j + 1, h, h1 => by
    simpa [cellsOk, h.1] using cellsOk_take_append cs cs1 j h.2 h1

theorem RecRef.ok {v : Term} {a k : Nat} (h : RecRef v a k) : v.Ok R := by
  induction h with
  | loc => trivial
  | tail _ ih => exact ih

/-- Every cell that is written has a value that is `Ok R`. -/
def cellsOpt (R : Term → Prop) : Cells → Prop
  | [] => True
  | none :: cs => cellsOpt R cs
  | some v :: cs => v.Ok R ∧ cellsOpt R cs

theorem cellsOk_replicate_lit (c : Const) : ∀ (n : Nat),
    cellsOk R (List.replicate n (some (.lit c)))
  | 0 => trivial
  | n + 1 => ⟨trivial, cellsOk_replicate_lit c n⟩

theorem cellsOpt_replicate (n : Nat) : cellsOpt R (List.replicate n none) := by
  induction n with
  | zero => trivial
  | succ n ih => simpa [List.replicate, cellsOpt] using ih

theorem cellsOpt_setNth : ∀ (cs : Cells) (k : Nat) (v : Term),
    cellsOpt R cs → v.Ok R → cellsOpt R (setNth cs k (some v))
  | [], _, _, _, _ => trivial
  | d :: cs, 0, v, hc, h => by
    cases d <;> simp_all [cellsOpt, setNth]
  | d :: cs, k + 1, v, hc, h => by
    have ih := cellsOpt_setNth cs k v
    cases d <;> simp_all [cellsOpt, setNth]

theorem cellsOpt_nth : ∀ (cs : Cells) (k : Nat) (v : Term),
    cellsOpt R cs → nth? cs k = some (some v) → v.Ok R
  | [], _, _, _, h => (nth?_nil h).elim
  | none :: _, 0, _, _, h => by cases h
  | none :: cs, k + 1, v, hc, h => cellsOpt_nth cs k v hc h
  | some _ :: _, 0, _, hc, h => by cases h; exact hc.1
  | some _ :: cs, k + 1, v, hc, h => cellsOpt_nth cs k v hc.2 h

/-- Cells that are all written, of which what is written is `Ok R`. -/
theorem cellsOk_of_written : ∀ (cs : Cells), cellsOpt R cs →
    (∀ m, m < cs.length → ∃ v, nth? cs m = some (some v)) → cellsOk R cs
  | [], _, _ => trivial
  | none :: cs, _, hw => by
    obtain ⟨v, hv⟩ := hw 0 (by simp)
    cases hv
  | some v :: cs, hc, hw =>
    ⟨hc.1, cellsOk_of_written cs hc.2 (fun m hm => hw (m + 1) (by simpa using hm))⟩

theorem length_setCell_eq (μ : Store) (l k : Nat) (c : Option Term) :
    (setCell μ l k c).length = μ.length := by
  unfold HobbesCore.setCell
  split <;> simp [length_setNth]

theorem cellsOk_opt : ∀ (cs : Cells), cellsOk R cs → cellsOpt R cs
  | [], _ => trivial
  | none :: _, h => h.elim
  | some _ :: cs, h => ⟨h.1, cellsOk_opt cs h.2⟩

theorem cellsOpt_setNth' : ∀ (cs : Cells) (k : Nat) (c : Option Term),
    cellsOpt R cs → cellsOk R [c] → cellsOpt R (setNth cs k c)
  | _, _, none, _, h => h.elim
  | cs, k, some v, hc, h => cellsOpt_setNth cs k v hc h.1

/-- A term that is `Ok R` has no `unsafeSetLength` outside the functions of `R`. -/
theorem Term.Ok.cutOk (hC : ∀ c, R c → c.cutOk R = true) (e : Term) :
    e.Ok R → e.cutOk R = true := by
  induction e with
  | app f a ihf iha =>
    intro h
    rcases h with h | h
    · simp [Term.cutOk, ihf h.1, iha h.2]
    · exact hC _ h
  | fixfn b ih =>
    intro h
    rcases h with h | h
    · simp [Term.cutOk, h]
    · simp [Term.cutOk, ih h]
  | _ =>
    intro h
    first
      | (simp only [Term.Ok] at h; done)
      | (simp only [Term.Ok] at h; simp_all [Term.cutOk]; done)
      | simp [Term.cutOk]

theorem cellsOpt_cutOk (hC : ∀ c, R c → c.cutOk R = true) :
    ∀ (cs : Cells), cellsOpt R cs → cellsCutOk R cs = true
  | [], _ => rfl
  | none :: cs, h => cellsOpt_cutOk hC cs h
  | some v :: cs, h => by
    simp [cellsCutOk, Term.Ok.cutOk hC v h.1, cellsOpt_cutOk hC cs h.2]

/--
Every member of every object in the store is written, but for the arrays at
the marked addresses `T`, which are being filled: what is written of those is
`Ok R`. The marked addresses are in the store.
-/
def SoundM (R : Term → Prop) (T : Nat → Prop) (μ : Store) : Prop :=
  (∀ (l : Nat) (o : Obj), nth? μ l = some o →
    (¬ T l → o.ok R) ∧ (T l → o.ok R ∨ ∃ cs, o = .array cs ∧ cellsOpt R cs)) ∧
  ∀ l, T l → l < μ.length

/-- Such a store holds no `unsafeSetLength` outside the functions of `R`. -/
theorem SoundM.cutOk (hC : ∀ c, R c → c.cutOk R = true) {T : Nat → Prop} {μ : Store}
    (hμ : SoundM R T μ) : StoreCutOk R μ := by
  intro l o hl
  have ho : o.ok R ∨ ∃ cs, o = .array cs ∧ cellsOpt R cs := by
    by_cases hT : T l
    · exact (hμ.1 l o hl).2 hT
    · exact .inl ((hμ.1 l o hl).1 hT)
  rcases ho with ho | ⟨cs, rfl, hcs⟩
  · cases o with
    | array cs => exact cellsOpt_cutOk hC cs (cellsOk_opt cs ho)
    | farray cs => exact cellsOpt_cutOk hC cs (cellsOk_opt cs ho)
    | record ls cs => exact cellsOpt_cutOk hC cs (cellsOk_opt cs ho)
    | variant l v => exact Term.Ok.cutOk hC v ho
  · exact cellsOpt_cutOk hC cs hcs

/-- Every member of every object in the store is written. -/
abbrev Sound (R : Term → Prop) (μ : Store) : Prop := SoundM R (fun _ => False) μ

/--
What a call that is in the registry has to be shown to do, run as it stands
from a store where everything is written but for arrays that are being
filled: it is never about to read what was not written, and if it comes to a
value, the value is `Ok R` and everything in the store is written, but for
those arrays. (Of a function of the registry, which is a value, this says
nothing: `runsOwn_of_value`.)
-/
def RunsOwn (R : Term → Prop) (c : Term) : Prop :=
  ∀ (T : Nat → Prop) (μ : Store) (S : Ctx) (A : Ty), SoundM R T μ → StoreOk S μ →
    HasType S [] c A →
    ∀ (μ' : Store) (e' : Term), Steps μ c μ' e' →
      ¬ Fault .unwritten μ' e' ∧ (Value e' → e'.Ok R ∧ SoundM R T μ')

/--
What is in the registry -- functions, and calls -- has no free variable.
Each function leaves the arrays that were there when it was called as long as
they were (`Keeps`). Each has no `unsafeSetLength` outside the functions of
the registry, which a function in it has by being in it, and each call runs
as `RunsOwn` says.
-/
def ClosedFns (R : Term → Prop) : Prop :=
  ∀ F, R F → (∀ σ : Nat → Term, F.subst σ = F) ∧ (∀ ξ : Nat → Nat, F.rename ξ = F) ∧
    Keeps R F ∧ F.cutOk R = true ∧ RunsOwn R F

theorem ClosedFns.terms (hR : ClosedFns R) : ClosedTerms R :=
  fun F h => ⟨(hR F h).1, (hR F h).2.1⟩

theorem ClosedFns.cuts (hR : ClosedFns R) : ∀ c, R c → c.cutOk R = true :=
  fun F h => (hR F h).2.2.2.1

/-- A function of a registry has no `unsafeSetLength` outside it, being in it. -/
theorem cutOk_of_fix {b : Term} (h : R (.fixfn b)) : (Term.fixfn b).cutOk R = true := by
  simp [Term.cutOk, h]

/-- A value of the registry, run, is itself. -/
theorem runsOwn_of_value {F : Term} (hv : Value F) (hF : F.Ok R) : RunsOwn R F := by
  intro T μ S A hμ _ _ μ' e' hs
  cases hs with
  | refl => exact ⟨fun hq => hv.no_fault hq, fun _ => ⟨hF, hμ⟩⟩
  | step h _ => exact (hv.no_step h).elim

/-- The marked addresses and one more: the array that a function is filling. -/
def Marked (T : Nat → Prop) (r : Nat) : Nat → Prop := fun l => T l ∨ l = r

variable {T : Nat → Prop}

theorem sound_empty : Sound R [] :=
  ⟨fun _ _ h => (nth?_nil h).elim, fun _ h => h.elim⟩

/-- Where everything is written, an object is. -/
theorem Sound.ok {μ : Store} {l : Nat} {o : Obj} (hμ : Sound R μ) (hl : nth? μ l = some o) :
    o.ok R := (hμ.1 l o hl).1 id

theorem SoundM.ok_of {μ : Store} {l : Nat} {o : Obj} (hμ : SoundM R T μ)
    (hl : nth? μ l = some o) (hT : ¬ T l) : o.ok R := (hμ.1 l o hl).1 hT

/-- An object that is not an array is written, marked or not. -/
theorem SoundM.ok_rec {μ : Store} {l : Nat} {o : Obj} (hμ : SoundM R T μ)
    (hl : nth? μ l = some o) (ho : ∀ cs, o ≠ .array cs) : o.ok R := by
  by_cases h : T l
  · rcases (hμ.1 l o hl).2 h with h1 | ⟨cs, rfl, _⟩
    · exact h1
    · exact (ho cs rfl).elim
  · exact hμ.ok_of hl h

/-- What is written of an array, being filled or not, is `Ok R`. -/
theorem SoundM.cells {μ : Store} {l : Nat} {cs : Cells} (hμ : SoundM R T μ)
    (hl : nth? μ l = some (.array cs)) : cellsOpt R cs := by
  by_cases h : T l
  · rcases (hμ.1 l _ hl).2 h with h1 | ⟨cs', hcs', hopt⟩
    · exact cellsOk_opt _ h1
    · cases hcs'
      exact hopt
  · exact cellsOk_opt _ ((hμ.1 l _ hl).1 h)

theorem SoundM.cell_ok {μ : Store} {l k : Nat} {cs : Cells} {v : Term} (hμ : SoundM R T μ)
    (hl : nth? μ l = some (.array cs)) (hk : nth? cs k = some (some v)) : v.Ok R :=
  cellsOpt_nth _ _ _ (hμ.cells hl) hk

theorem SoundM.alloc {μ : Store} {o : Obj} (hμ : SoundM R T μ) (ho : o.ok R) :
    SoundM R T (μ ++ [o]) := by
  refine ⟨fun l o' hl => ?_, fun l h => by
    rw [List.length_append]; exact Nat.lt_add_right _ (hμ.2 l h)⟩
  by_cases hlt : l < μ.length
  · obtain ⟨c, hc⟩ := nth?_of_lt μ l hlt
    rw [nth?_append_left μ [o] l c hc] at hl
    cases hl
    exact hμ.1 l _ hc
  · have hlen := nth?_lt _ _ _ hl
    simp at hlen
    have : l = μ.length := by omega
    subst this
    rw [nth?_append_length] at hl
    cases hl
    exact ⟨fun _ => ho, fun _ => .inl ho⟩

theorem SoundM.set {μ : Store} {l : Nat} {o : Obj} (hμ : SoundM R T μ)
    (ho : o.ok R) : SoundM R T (setNth μ l o) := by
  refine ⟨fun l' o' hl' => ?_, fun l' h => by rw [length_setNth]; exact hμ.2 l' h⟩
  rcases nth?_setNth _ _ _ l' o' hl' with ⟨h1, h2⟩ | hold
  · subst h2
    exact ⟨fun _ => ho, fun _ => .inl ho⟩
  · exact hμ.1 _ _ hold

/--
A registry of functions alone, closed, each keeping the arrays that were
there, is as `ClosedFns` asks: the rest of what it asks is of the calls.
-/
theorem ClosedFns.of_fns (hfix : ∀ F, R F → ∃ b, F = .fixfn b)
    (h : ∀ F, R F → (∀ σ : Nat → Term, F.subst σ = F) ∧ (∀ ξ : Nat → Nat, F.rename ξ = F) ∧
      Keeps R F) : ClosedFns R := by
  intro F hF
  obtain ⟨b, rfl⟩ := hfix F hF
  exact ⟨(h _ hF).1, (h _ hF).2.1, (h _ hF).2.2, cutOk_of_fix hF,
    runsOwn_of_value .fixfn (.inl hF)⟩

/-- A written value stored in a cell of an object, an array that is being filled or not. -/
theorem SoundM.setCell {μ : Store} {l k : Nat} {c : Option Term} (hμ : SoundM R T μ)
    (hc : cellsOk R [c]) : SoundM R T (setCell μ l k c) := by
  unfold HobbesCore.setCell
  split
  · next o ho =>
    have hset : ∀ o : Obj, o.ok R → (o.setCell k c).ok R := by
      intro o this
      cases o with
      | array cs => exact cellsOk_setNth cs k c this hc
      | farray cs => exact cellsOk_setNth cs k c this hc
      | record ls cs => exact cellsOk_setNth cs k c this hc
      | variant l v => exact this
    by_cases hT : T l
    · rcases (hμ.1 l o ho).2 hT with hok | ⟨cs, rfl, hopt⟩
      · exact hμ.set (hset o hok)
      · refine ⟨fun l' o' hl' => ?_, fun l' h => by rw [length_setNth]; exact hμ.2 l' h⟩
        rcases nth?_setNth _ _ _ l' o' hl' with ⟨h1, h2⟩ | hold
        · subst h2
          subst h1
          exact ⟨fun h => (h hT).elim, fun _ => .inr ⟨_, rfl, cellsOpt_setNth' _ _ _ hopt hc⟩⟩
        · exact hμ.1 _ _ hold
    · exact hμ.set (hset o (hμ.ok_of ho hT))
  · exact hμ

/-- A new array, with nothing written to it: one more array that is being filled. -/
theorem SoundM.new {μ : Store} (hμ : SoundM R T μ) (n : Nat) :
    SoundM R (Marked T μ.length) (μ ++ [.array (List.replicate n none)]) := by
  refine ⟨fun l o hl => ?_, fun l h => ?_⟩
  · by_cases hlt : l < μ.length
    · obtain ⟨c, hc⟩ := nth?_of_lt μ l hlt
      rw [nth?_append_left μ _ l c hc] at hl
      cases hl
      refine ⟨fun h => (hμ.1 l _ hc).1 (fun ht => h (.inl ht)), fun h => ?_⟩
      rcases h with h | h
      · exact (hμ.1 l _ hc).2 h
      · omega
    · have hlen := nth?_lt _ _ _ hl
      simp at hlen
      have : l = μ.length := by omega
      subst this
      rw [nth?_append_length] at hl
      cases hl
      exact ⟨fun h => (h (.inr rfl)).elim, fun _ => .inr ⟨_, rfl, cellsOpt_replicate n⟩⟩
  · rw [List.length_append]
    rcases h with h | h
    · exact Nat.lt_add_right _ (hμ.2 l h)
    · subst h; simp

/-- When every cell of the array is written, it is no longer one that is being filled. -/
theorem SoundM.done {μ : Store} {r : Nat} {cs : Cells} (hμ : SoundM R (Marked T r) μ)
    (hr : nth? μ r = some (.array cs))
    (hw : ∀ m, m < cs.length → ∃ v, nth? cs m = some (some v)) : SoundM R T μ := by
  refine ⟨fun l o hl => ⟨fun hT => ?_, fun hT => (hμ.1 l o hl).2 (.inl hT)⟩,
    fun l h => hμ.2 l (.inl h)⟩
  by_cases h : l = r
  · subst h
    rw [hr] at hl
    cases hl
    exact cellsOk_of_written _ (hμ.cells hr) hw
  · exact (hμ.1 l o hl).1 (fun hf => hf.elim hT h)

/-- Objects that are written can be marked as well. -/
theorem SoundM.grow {T' : Nat → Prop} {μ : Store} (hμ : SoundM R T μ)
    (hsub : ∀ l, T l → T' l) (hbd : ∀ l, T' l → l < μ.length)
    (hnew : ∀ l o, T' l → ¬ T l → nth? μ l = some o → o.ok R) : SoundM R T' μ := by
  refine ⟨fun l o hl => ⟨fun h => (hμ.1 l o hl).1 (fun ht => h (hsub l ht)), fun h => ?_⟩, hbd⟩
  by_cases ht : T l
  · exact (hμ.1 l o hl).2 ht
  · exact .inl (hnew l o h ht hl)

/--
After a run that left the marked objects as they were, what was known of them
before is known still.
-/
theorem SoundM.restore {T1 : Nat → Prop} {μ μv : Store} (hv : SoundM R T μv)
    (hμ : SoundM R T1 μ) (hsub : ∀ l, T1 l → T l)
    (hsame : ∀ l, T l → nth? μv l = nth? μ l) : SoundM R T1 μv := by
  refine ⟨fun l o hl => ?_, fun l h => hv.2 l (hsub l h)⟩
  by_cases ht : T l
  · rw [hsame l ht] at hl
    exact hμ.1 l o hl
  · exact ⟨fun _ => (hv.1 l o hl).1 ht, fun h => (ht (hsub l h)).elim⟩

/-- Storing written values leaves such a store one. -/
theorem CopyAll.ok {μ μ' : Store} {ds ss rs : Cells} (h : CopyAll μ ds ss μ' rs) :
    SoundM R T μ → cellsOk R ss → SoundM R T μ' ∧ cellsOk R rs := by
  induction h with
  | nil => intro hμ _; exact ⟨hμ, trivial⟩
  | unwritten _ _ => intro _ hc; exact hc.elim
  | shared _ _ ih =>
    intro hμ hc
    obtain ⟨h1, h2⟩ := ih hμ hc.2
    exact ⟨h1, hc.1, h2⟩
  | recNew _ hs _ _ ih1 ih2 =>
    intro hμ hc
    obtain ⟨h1, h2⟩ := ih1 hμ (cellsOk_drop _ _ (hμ.ok_rec hs (fun _ h => by cases h)))
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc h2) hc.2
    exact ⟨h3, trivial, h4⟩
  | recInto _ hd hs hc0 _ _ ih1 ih2 =>
    intro hμ hc
    obtain ⟨h1, h2⟩ := ih1 hμ (cellsOk_drop _ _ (hμ.ok_rec hs (fun _ h => by cases h)))
    obtain ⟨h3, h4⟩ := ih2
      (h1.set
        (cellsOk_take_append _ _ _ (hμ.ok_rec hc0 (fun _ h => by cases h)) h2)) hc.2
    exact ⟨h3, hd.ok, h4⟩
  | farrNew hs _ _ ih1 ih2 =>
    intro hμ hc
    obtain ⟨h1, h2⟩ := ih1 hμ (hμ.ok_rec hs (fun _ h => by cases h))
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc h2) hc.2
    exact ⟨h3, trivial, h4⟩
  | farrInto hs hc0 _ _ ih1 ih2 =>
    intro hμ hc
    obtain ⟨h1, h2⟩ := ih1 hμ (hμ.ok_rec hs (fun _ h => by cases h))
    obtain ⟨h3, h4⟩ := ih2 (h1.set h2) hc.2
    exact ⟨h3, trivial, h4⟩
  | varNew hs _ _ ih1 ih2 =>
    intro hμ hc
    have hv := hμ.ok_rec hs (fun _ h => by cases h)
    obtain ⟨h1, h2⟩ := ih1 hμ ⟨hv, trivial⟩
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc h2.1) hc.2
    exact ⟨h3, trivial, h4⟩
  | varInto hs hc0 _ _ ih1 ih2 =>
    intro hμ hc
    have hv := hμ.ok_rec hs (fun _ h => by cases h)
    obtain ⟨h1, h2⟩ := ih1 hμ ⟨hv, trivial⟩
    obtain ⟨h3, h4⟩ := ih2 (h1.set h2.1) hc.2
    exact ⟨h3, trivial, h4⟩
  | varOver hs _ _ _ _ ih1 ih2 =>
    intro hμ hc
    have hv := hμ.ok_rec hs (fun _ h => by cases h)
    obtain ⟨h1, h2⟩ := ih1 hμ ⟨hv, trivial⟩
    obtain ⟨h3, h4⟩ := ih2 (h1.alloc h2.1) hc.2
    exact ⟨h3, trivial, h4⟩

end HobbesCore
