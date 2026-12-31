/-
# Runs that stay inside their arrays

`checked_never_outOfBounds` is of a term with no unchecked index and no
`unsafeSetLength` at all. The functions of the prelude that make an array
longer than they need and then set its length do have an `unsafeSetLength`,
so a program that calls one is not such a term.

Here the `unsafeSetLength` is allowed inside the functions of a registry `R`
(`Term.cutOk R`), and every index is still checked (`Term.idxOk`). What has
to be shown of each function of `R` is `InBounds`: called on a value, from a
store that holds only such terms, it is never about to read or write outside
an array, nor to set a length past what the array holds. As with `Keeps`, it
may be shown of the runs of at most `n` steps given the same of every function
of `R` on shorter runs (`InBoundsRec`), which is what a function that calls
one it was handed needs.

`inBounds_run` is then of the run of any term that is `cutOk R` and `idxOk`:
it is never about to go outside an array.
-/
import HobbesCore.Keeps

namespace HobbesCore

variable {R : Term → Prop}

/--
A term with only checked indexes, and no `unsafeSetLength` outside the
functions of `R`, is not about to go outside an array: what is evaluated next
is not inside a function.
-/
theorem cutOk_idxOk_not_outOfBounds {q : FaultKind} {μ : Store} {e : Term} (h : Fault q μ e) :
    e.idxOk = true → e.cutOk R = true → q ≠ .outOfBounds := by
  induction h with
  | @readIndex _ k _ _ _ _ _ =>
    intro hc _; cases k
    · simp [Bounds.fault]
    · simp [Term.idxOk] at hc
  | @writeIndex _ k _ _ _ _ _ _ _ =>
    intro hc _; cases k
    · simp [Bounds.fault]
    · simp [Term.idxOk] at hc
  | @freadIndex _ k _ _ _ _ _ =>
    intro hc _; cases k
    · simp [Bounds.fault]
    · simp [Term.idxOk] at hc
  | @fwriteIndex _ k _ _ _ _ _ _ _ =>
    intro hc _; cases k
    · simp [Bounds.fault]
    · simp [Term.idxOk] at hc
  | @fcopyCount _ k _ _ _ _ _ _ _ _ =>
    intro hc _; cases k
    · simp [Bounds.fault]
    · simp [Term.idxOk] at hc
  | cutLength _ _ => intro _ hk; simp [Term.cutOk] at hk
  | readUnwritten _ _ _ => intro _ _ h; cases h
  | freadUnwritten _ _ _ => intro _ _ h; cases h
  | projUnwritten _ _ _ => intro _ _ h; cases h
  | newNegative _ => intro _ _ h; cases h
  | @cellIndex _ k _ _ _ _ _ _ =>
    intro hc _; cases k
    · simp [Bounds.fault]
    · simp [Term.idxOk] at hc
  | consFull _ _ _ => intro _ _ h; cases h
  | op2Undefined _ => intro _ _ h; cases h
  | _ => intro hc hk; simp [Term.idxOk] at hc; simp [Term.cutOk] at hk <;> simp_all

/--
What a function of `R` has to be shown to do: called on a value, from a store
that holds no `unsafeSetLength` outside the functions of `R`, wherever its run
has got to with only checked indexes, it is not about to go outside an array.
-/
def InBounds (R : Term → Prop) (F : Term) : Prop :=
  ∀ (μ : Store) (v : Term) (S : Ctx) (A : Ty), StoreCutOk R μ → v.cutOk R = true → Value v →
    StoreOk S μ → HasType S [] (.app F v) A →
    ∀ (μ' : Store) (e' : Term), Steps μ (.app F v) μ' e' → e'.idxOk = true →
      ¬ Fault .outOfBounds μ' e'

/-- `InBounds` of the runs of at most `n` steps. -/
def InBoundsN (R : Term → Prop) (n : Nat) (F : Term) : Prop :=
  ∀ (μ : Store) (v : Term) (S : Ctx) (A : Ty), StoreCutOk R μ → v.cutOk R = true → Value v →
    StoreOk S μ → HasType S [] (.app F v) A →
    ∀ (k : Nat) (μ' : Store) (e' : Term), k ≤ n → StepsN k μ (.app F v) μ' e' →
      e'.idxOk = true → ¬ Fault .outOfBounds μ' e'

theorem InBounds.upTo {F : Term} (h : InBounds R F) (n : Nat) : InBoundsN R n F :=
  fun μ v S A h1 h2 h3 h4 h5 _ μ' w _ hs hw => h μ v S A h1 h2 h3 h4 h5 μ' w hs.steps hw

theorem InBoundsN.all {F : Term} (h : ∀ n, InBoundsN R n F) : InBounds R F := by
  intro μ v S A h1 h2 h3 h4 h5 μ' w hs hw
  obtain ⟨k, hk⟩ := hs.counted
  exact h k μ v S A h1 h2 h3 h4 h5 k μ' w (Nat.le_refl _) hk hw

theorem InBoundsN.mono {F : Term} {m n : Nat} (hmn : m ≤ n) (h : InBoundsN R n F) :
    InBoundsN R m F :=
  fun μ v S A h1 h2 h3 h4 h5 k μ' w hk hs hw =>
    h μ v S A h1 h2 h3 h4 h5 k μ' w (Nat.le_trans hk hmn) hs hw

/--
What is shown of one function may use that every function of `R` does the
same in fewer steps: a function that calls one it was handed, or itself.
-/
def InBoundsRec (R : Term → Prop) (F : Term) : Prop :=
  ∀ n, (∀ m, m < n → ∀ G, R G → InBoundsN R m G) → InBoundsN R n F

/-- So it is enough to show each function of `R` to be `InBoundsRec`. -/
theorem inBounds_of_rec (hF : ∀ F, R F → InBoundsRec R F) : ∀ F, R F → InBounds R F := by
  have key : ∀ n F, R F → InBoundsN R n F := by
    intro n
    induction n using Nat.strongRecOn with
    | _ n ih => exact fun F h => hF F h n ih
  exact fun F h => InBoundsN.all (fun n => key n F h)

/--
A run of at most `n` steps of a term that is `cutOk R`: where it has got to
with only checked indexes, it is not about to go outside an array. Either the
term is the program's own, and what goes outside an array is an unchecked
index or an `unsafeSetLength`; or it is in a call of a function of `R`, and
that function is `InBoundsN`.
-/
theorem inBounds_runN (hR : ClosedTerms R) {n : Nat} (hK : ∀ F, R F → KeepsN R n F)
    (hW : ∀ F, R F → InBoundsN R n F) {k : Nat} {μ μ' : Store} {e e' : Term} {S : Ctx} {A : Ty}
    (hs : StepsN k μ e μ' e') (hk : k ≤ n) (hok : StoreOk S μ) (ht : HasType S [] e A)
    (he : e.cutOk R = true) (hμ : StoreCutOk R μ) (hi : e'.idxOk = true) :
    ¬ Fault .outOfBounds μ' e' := by
  intro hq
  obtain ⟨S', hinv, hok', ht'⟩ :=
    InvK.steps hR hK hs (j := 0) (by omega) (.inl ⟨he, hμ, .refl μ⟩) hok ht
  rcases hinv with ⟨hc, _, _⟩ | hcall
  · exact cutOk_idxOk_not_outOfBounds hq hi hc rfl
  · obtain ⟨C, F, v, t, μ1, S1, A1, k1, hC, hRF, hv, hce, hμ1, _, hok1, ht1, hk1, hrun, rfl,
      hnv⟩ := hcall.run
    obtain ⟨B1, htB1⟩ := hC.ev.typed ht1
    have hcall := hC.sub _ hce
    simp only [Term.cutOk, Bool.and_eq_true] at hcall
    have hno := hW F hRF μ1 v S1 B1 hμ1 hcall.2 hv hok1 htB1 k1 μ' t (by omega) hrun
      (hC.ev.idx t hi)
    obtain ⟨B, htB⟩ := hC.ev.typed ht'
    rcases progress hok' htB with hval | ⟨μ2, t2, hst⟩ | ⟨q, hq0⟩
    · exact hnv hval
    · exact hq.no_step (hC.ev.step hst)
    · cases (hC.ev.fault hq0).kind_unique hq
      exact hno hq0

/-- The same of any run, given `Keeps` and `InBounds` of every function of `R`. -/
theorem inBounds_run (hR : ClosedTerms R) (hK : ∀ F, R F → Keeps R F)
    (hW : ∀ F, R F → InBounds R F) {μ μ' : Store} {e e' : Term} {S : Ctx} {A : Ty}
    (hs : Steps μ e μ' e') (hok : StoreOk S μ) (ht : HasType S [] e A)
    (he : e.cutOk R = true) (hμ : StoreCutOk R μ) (hi : e'.idxOk = true) :
    ¬ Fault .outOfBounds μ' e' := by
  obtain ⟨k, hk⟩ := hs.counted
  exact inBounds_runN hR (fun F h => (hK F h).upTo k) (fun F h => (hW F h).upTo k) hk
    (Nat.le_refl _) hok ht he hμ hi

/--
A function whose own code has no `unsafeSetLength` outside the functions of
`R` stays inside its arrays wherever its indexes are checked, given that the
functions of `R` do.
-/
theorem inBoundsRec_of_body (hR : ClosedTerms R) (hK : ∀ F, R F → Keeps R F) {b : Term}
    (hb : b.cutOk R = true) : InBoundsRec R (.fixfn b) := by
  intro n ih μ v S A hμ hv hval hok ht k μ' w hk hs hi hq
  cases hs with
  | refl => exact hq.no_step (Step.betaFix hval)
  | @step k' _ _ _ _ _ _ h rest =>
    obtain ⟨X, hok', ht'⟩ := preservation h hok ht
    obtain ⟨rfl, rfl⟩ := (Step.betaFix hval).det h
    refine inBounds_runN hR (n := k') (fun F hF => (hK F hF).upTo k')
      (fun F hF => ih k' (by omega) F hF) rest (Nat.le_refl _)
      hok' ht' (cutOk_subst hR _ _ (fun x => ?_) hb) hμ hi hq
    match x with
    | 0 => exact hv
    | 1 => show (Term.fixfn b).cutOk R = true; simp [Term.cutOk, hb]
    | n + 2 => rfl

/--
A function whose run from a call always comes to a value, to an error, or to
a read of a cell that was not written, is never about to go outside an array:
the run is the only one there is.
-/
theorem inBounds_of_reaches {F : Term}
    (h : ∀ (μ : Store) (v : Term) (S : Ctx) (A : Ty), StoreOk S μ → Value v →
      HasType S [] (.app F v) A →
      ∃ μf ef, Steps μ (.app F v) μf ef ∧
        (Value ef ∨ Fault .error μf ef ∨ Fault .unwritten μf ef)) : InBounds R F := by
  intro μ v S A _ _ hv hok ht μ' e' hs _ hq
  obtain ⟨μf, ef, hrun, hend⟩ := h μ v S A hok hv ht
  obtain ⟨k, hk⟩ := hs.counted
  rcases StepsN.past hrun hk with ⟨μ2, e2, hst⟩ | ⟨m, _, h2⟩
  · exact hq.no_step hst
  · cases h2 with
    | refl =>
      rcases hend with hval | he | hu
      · exact hval.no_fault hq
      · cases he.kind_unique hq
      · cases hu.kind_unique hq
    | step hs1 _ =>
      rcases hend with hval | he | hu
      · exact hval.no_step hs1
      · exact he.no_step hs1
      · exact hu.no_step hs1

end HobbesCore
