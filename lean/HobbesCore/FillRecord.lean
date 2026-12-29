/-
A new record that is written a member at a time.

`newPrim()` at a record type hands back a record with nothing written to any
member (`Term.rnew`). The boot scripts make one and then write each member in
turn, with a value that some other code computes: `readFrom` at a record reads
each member from a descriptor, `convert` converts each member of its source,
`flip` flips each. What is shown here is of that shape, whatever the members
and whatever computes them:

    let z = newPrim() in do { z.l1 <- t1; ...; z.ln <- tn; return z }

where no `t` names `z`. Every run of it that has stopped is at the record with
every member written, or is about to fail in one of the `t`, which could not
reach the record (`newFilled_stops`). So nothing reads a member that was not
written (`newFilled_fails_only_in_the_members`).

The instances in the boot scripts reach the later members through
`recordTail`, which the model does not have; the term here names each member
of the one record by its label.
-/
import HobbesCore.Foreign

namespace HobbesCore

/-- The writes `r.l <- t`, for each `(l, t)` in turn, and then `r`. -/
def writesAt (r : Nat) : List (String × Term) → Term
  | [] => .loc r
  | (l, t) :: rest => .let_ (.rset (.loc r) l t) (writesAt r rest)

/-- The same of the variable `d`, each write bound to a name nothing uses. -/
def writesVar (d : Nat) : List (String × Term) → Term
  | [] => .var d
  | (l, t) :: rest => .let_ (.rset (.var d) l t) (writesVar (d + 1) rest)

/-- `let z = newPrim() in do { z.l1 <- t1; ...; return z }`, at a record with the members `ls`. -/
def newFilled (ls : List String) (ws : List (String × Term)) : Term :=
  .let_ (.rnew ls) (writesVar 0 ws)

/-- Each term is left alone by a substitution: it has no free variable. -/
def AllClosed (ws : List (String × Term)) : Prop :=
  ∀ p, p ∈ ws → ∀ σ : Nat → Term, p.2.subst σ = p.2

theorem writesAt_subst {r : Nat} : ∀ (ws : List (String × Term)), AllClosed ws →
    ∀ σ : Nat → Term, (writesAt r ws).subst σ = writesAt r ws
  | [], _, _ => rfl
  | (l, t) :: rest, hc, σ => by
    show Term.let_ (.rset (.loc r) l (t.subst σ)) ((writesAt r rest).subst (upTm σ)) = _
    rw [hc (l, t) List.mem_cons_self σ,
      writesAt_subst rest (fun p hp => hc p (List.mem_cons_of_mem _ hp))]
    rfl

theorem writesVar_subst {r : Nat} : ∀ (ws : List (String × Term)), AllClosed ws →
    ∀ (d : Nat) (σ : Nat → Term), σ d = .loc r → (writesVar d ws).subst σ = writesAt r ws
  | [], _, _, _, h => h
  | (l, t) :: rest, hc, d, σ, h => by
    show Term.let_ (.rset (σ d) l (t.subst σ)) ((writesVar (d + 1) rest).subst (upTm σ)) = _
    rw [h, hc (l, t) List.mem_cons_self σ,
      writesVar_subst rest (fun p hp => hc p (List.mem_cons_of_mem _ hp)) (d + 1) (upTm σ)
        (by show (σ d).rename Nat.succ = _; rw [h]; rfl)]
    rfl

/-- What the writes name, each of the terms written names. -/
theorem writesAt_clean {r : Nat} {P : Nat → Prop} : ∀ (ws : List (String × Term)),
    (writesAt r ws).Clean P → ∀ p, p ∈ ws → p.2.Clean P
  | [], _, _, hp => by cases hp
  | (l, t) :: rest, h, p, hp => by
    have h' : (¬ P r ∧ t.Clean P) ∧ (writesAt r rest).Clean P := h
    cases hp with
    | head => exact h'.1.2
    | tail _ hp' => exact writesAt_clean rest h'.2 p hp'

/-! ## Labels and their positions -/

theorem idx?_label : ∀ (ls : List String) (l : String) (k : Nat),
    idx? ls l = some k → nth? ls k = some l
  | [], _, _, h => by cases h
  | l' :: ls, l, k, h => by
    by_cases e : l = l'
    · subst e
      simp only [idx?, if_true] at h
      cases h
      rfl
    · simp only [idx?, if_neg e] at h
      cases h' : idx? ls l with
      | none => rw [h'] at h; cases h
      | some j =>
        rw [h'] at h
        cases h
        exact idx?_label ls l j h'

/-- Two labels at one position are one label. -/
theorem idx?_inj {ls : List String} {l l' : String} {k : Nat} (h : idx? ls l = some k)
    (h' : idx? ls l' = some k) : l = l' := by
  have h1 := idx?_label ls l k h
  rw [idx?_label ls l' k h'] at h1
  exact (Option.some.inj h1).symm

theorem nth?_setCell_record {μ : Store} {r k : Nat} {ls : List String} {cs : Cells}
    {c : Option Term} (hr : nth? μ r = some (.record ls cs)) :
    nth? (setCell μ r k c) r = some (.record ls (setNth cs k c)) := by
  simp only [setCell, hr]
  exact nth?_setNth_eq μ r _ (nth?_lt _ _ _ hr)

/-! ## The members left to write -/

/--
The members `ws` is still to write are members of the record, each once, with
nothing written to any of them; and every member with nothing written to it is
one of them.
-/
structure Pending (ls : List String) (cs : Cells) (ws : List (String × Term)) : Prop where
  nodup : (ws.map Prod.fst).Nodup
  blank : ∀ l, l ∈ ws.map Prod.fst → ∃ k, idx? ls l = some k ∧ nth? cs k = some none
  cover : ∀ m, nth? cs m = some none → ∃ l, l ∈ ws.map Prod.fst ∧ idx? ls l = some m

/-- With none left to write, every member is written. -/
theorem Pending.written {ls : List String} {cs : Cells} (h : Pending ls cs []) : Written cs := by
  intro m hm
  obtain ⟨c, hc⟩ := nth?_of_lt cs m hm
  cases c with
  | some v => exact ⟨v, hc⟩
  | none =>
    obtain ⟨_, hl, _⟩ := h.cover m hc
    cases hl

/-- Writing the first of them leaves the rest. -/
theorem Pending.next {ls : List String} {cs : Cells} {l : String} {t v : Term}
    {rest : List (String × Term)} {k : Nat} (h : Pending ls cs ((l, t) :: rest))
    (hk : idx? ls l = some k) : Pending ls (setNth cs k (some v)) rest := by
  have hnd : l ∉ rest.map Prod.fst ∧ (rest.map Prod.fst).Nodup := List.nodup_cons.mp h.nodup
  refine ⟨hnd.2, fun l' hl' => ?_, fun m hm => ?_⟩
  · obtain ⟨k', hk', hn'⟩ := h.blank l' (List.mem_cons_of_mem _ hl')
    refine ⟨k', hk', ?_⟩
    have hne : k' ≠ k := by
      intro e
      subst e
      exact hnd.1 (idx?_inj hk hk' ▸ hl')
    rw [nth?_setNth_ne cs k k' _ hne]
    exact hn'
  · rcases nth?_setNth cs k (some v) m none hm with ⟨_, hc⟩ | hc
    · cases hc
    · obtain ⟨l', hl', hm'⟩ := h.cover m hc
      refine ⟨l', ?_, hm'⟩
      cases hl' with
      | head =>
        -- the member written is `l` itself
        rw [hk] at hm'
        cases hm'
        obtain ⟨_, hc'⟩ : ∃ a, nth? cs k = some a := ⟨_, hc⟩
        rw [nth?_setNth_eq cs k _ (nth?_lt _ _ _ hc)] at hm
        cases hm
      | tail _ h' => exact h'

/-- A new record's members are all still to write. -/
theorem Pending.new {ls : List String} {ws : List (String × Term)}
    (hl : ws.map Prod.fst = ls) (hnd : ls.Nodup) :
    Pending ls (List.replicate ls.length none) ws := by
  have hidx : ∀ (xs : List String), xs.Nodup → ∀ m, m < xs.length →
      ∃ l, l ∈ xs ∧ idx? xs l = some m := by
    intro xs
    induction xs with
    | nil => intro _ m hm; cases hm
    | cons x xs ih =>
      intro hx m hm
      have hx' := List.nodup_cons.mp hx
      cases m with
      | zero => exact ⟨x, List.mem_cons_self, by simp [idx?]⟩
      | succ m =>
        obtain ⟨l, hl, hi⟩ := ih hx'.2 m (Nat.lt_of_succ_lt_succ hm)
        have hne : l ≠ x := fun e => hx'.1 (e ▸ hl)
        exact ⟨l, List.mem_cons_of_mem _ hl, by simp [idx?, hne, hi]⟩
  have hmem : ∀ (xs : List String) (l : String), l ∈ xs → ∃ k, idx? xs l = some k ∧ k < xs.length := by
    intro xs
    induction xs with
    | nil => intro _ h; cases h
    | cons x xs ih =>
      intro l h
      by_cases e : l = x
      · exact ⟨0, by simp [idx?, e], Nat.succ_pos _⟩
      · cases h with
        | head => exact (e rfl).elim
        | tail _ h' =>
          obtain ⟨k, hk, hlt⟩ := ih l h'
          exact ⟨k + 1, by simp [idx?, e, hk], Nat.succ_lt_succ hlt⟩
  have hrep : ∀ (n k : Nat), k < n → nth? (List.replicate n (none : Option Term)) k = some none := by
    intro n
    induction n with
    | zero => intro k h; cases h
    | succ n ih =>
      intro k h
      cases k with
      | zero => rfl
      | succ k => exact ih k (Nat.lt_of_succ_lt_succ h)
  refine ⟨hl ▸ hnd, fun l h => ?_, fun m hm => ?_⟩
  · rw [hl] at h
    obtain ⟨k, hk, hlt⟩ := hmem ls l h
    exact ⟨k, hk, hrep _ _ hlt⟩
  · have hlt : m < ls.length := by
      have := nth?_lt _ _ _ hm
      rwa [List.length_replicate] at this
    obtain ⟨l, hl', hi⟩ := hidx ls hnd m hlt
    exact ⟨l, hl ▸ hl', hi⟩

/-! ## What the theorems conclude -/

/--
Where the writes to the new record `r` have stopped: about to fail in code
that is not theirs and could not reach `r`, or at `r` with every member written.
-/
def MembersOrForeign (r : Nat) (μ' : Store) (u : Term) : Prop :=
  (∀ q, Fault q μ' u → ForeignFault r q) ∧
  (Value u → u = .loc r ∧ ∃ ls cs, nth? μ' r = some (.record ls cs) ∧ Written cs)

theorem EvalCtx.rsetV {e : Term} (l : String) (he : Value e) :
    EvalCtx (fun t => .rset e l t) :=
  ⟨.rsetV he, .rsetV he, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩

/--
The writes to the record `r`, where nothing has been written to the members
they are of and every other member is written, and none of the terms written
names `r`. Every run of them that has stopped is at `r` with every member
written, or is about to fail in one of those terms.
-/
theorem writesAt_stops {r : Nat} {ls : List String} :
    ∀ (ws : List (String × Term)) (T : Nat → Prop) (μ : Store) (S : Ctx) (A : Ty) (cs : Cells),
      nth? μ r = some (.record ls cs) → Pending ls cs ws → AllClosed ws →
      Framed T μ → T r → (∀ p, p ∈ ws → p.2.Clean T) →
      StoreOk S μ → HasType S [] (writesAt r ws) A →
      ∀ (μ' : Store) (e' : Term), Steps μ (writesAt r ws) μ' e' → Stuck μ' e' →
        MembersOrForeign r μ' e'
  | [], _, μ, _, _, cs, hr, hp, _, _, _, _, _, _ => by
    intro μ' e' h' _
    cases h' with
    | refl =>
      exact ⟨fun _ hq => (Value.loc.no_fault hq).elim, fun _ => ⟨rfl, ls, cs, hr, hp.written⟩⟩
    | step hs _ => exact (Value.loc.no_step hs).elim
  | (l, t) :: rest, T, μ, S, A, cs, hr, hp, hc, hfr, hTr, hcl, hok, ht => by
    intro μ' e' h' hstuck
    have hcrest : AllClosed rest := fun p hp' => hc p (List.mem_cons_of_mem _ hp')
    have EC := (EvalCtx.let_ (writesAt r rest)).comp (EvalCtx.rsetV (e := .loc r) l .loc)
    rcases foreign_call EC hfr (t0 := t) (hcl (l, t) List.mem_cons_self) hok ht h' hstuck with
      ⟨q0, hq0, hff⟩ | ⟨μv, w, Sv, hw, _, hrest, _, hfrv, heq, hokv, htv⟩
    · exact ⟨fun q hq => by rw [← hq0.kind_unique hq]; exact hff r hTr,
        fun hv => (hv.no_fault hq0).elim⟩
    have hrv : nth? μv r = some (.record ls cs) := by rw [heq r hTr]; exact hr
    obtain ⟨k, hk, hnone⟩ := hp.blank l List.mem_cons_self
    obtain ⟨B, hwB⟩ : ∃ B, HasType Sv [] w B := by
      cases htv with
      | let_ he _ => cases he with
        | rset _ _ hv => exact ⟨_, hv⟩
    obtain ⟨μ1, w', hcopy, hext⟩ := copy_blank hokv hw hwB
    have hseg : Steps μv (.let_ (.rset (.loc r) l w) (writesAt r rest))
        (setCell μ1 r k (some w')) (writesAt r rest) := by
      refine .step (.let_ (.projWrite hw .loc hrv hk hnone hcopy)) (.step (.letV .lit) ?_)
      rw [Term.subst0, writesAt_subst rest hcrest]
      exact .refl
    obtain ⟨S2, hok2, ht2⟩ := hseg.preserves hokv htv
    have hfr2 := Framed.mark_written (k := k) (c := some w') hfrv hokv hTr hext Ext.refl
    have hr1 : nth? μ1 r = some (.record ls cs) := by
      rw [hext.nth_eq (nth?_lt _ _ _ hrv)]; exact hrv
    have hnew : ∀ p, p ∈ rest → p.2.Clean (fun l => μv.length ≤ l) := by
      have h1 := htv.closed
      rw [← hokv.1] at h1
      have h2 : (¬ μv.length ≤ r ∧ w.Clean _) ∧ (writesAt r rest).Clean (fun l => μv.length ≤ l) := h1
      exact writesAt_clean rest h2.2
    exact writesAt_stops rest _ _ S2 A (setNth cs k (some w')) (nth?_setCell_record hr1)
      (hp.next hk) hcrest hfr2 (.inl hTr)
      (fun p hp' => Term.Clean.or p.2 (hcl p (List.mem_cons_of_mem _ hp'))
        (Term.Clean.mono (fun _ h => h.1) p.2 (hnew p hp')))
      hok2 ht2 μ' e' (hseg.past_stuck hrest hstuck) hstuck

/--
`let z = newPrim() in do { z.l1 <- t1; ...; z.ln <- tn; return z }`, where the
labels are the members of the record, each once, and each `t` has a type with
nothing in scope, so does not name `z`. Every run of it that has stopped is at
the new record with every member written, or is about to fail in one of the
`t`, which could not reach the record.
-/
theorem newFilled_stops {ls : List String} {ws : List (String × Term)} {μ : Store} {S : Ctx}
    {A : Ty} (hl : ws.map Prod.fst = ls) (hnd : ls.Nodup)
    (hts : ∀ p, p ∈ ws → ∃ B, HasType S [] p.2 B)
    (hok : StoreOk S μ) (ht : HasType S [] (newFilled ls ws) A)
    {μ' : Store} {e' : Term} (h' : Steps μ (newFilled ls ws) μ' e') (hstuck : Stuck μ' e') :
    MembersOrForeign μ.length μ' e' := by
  have hc : AllClosed ws := fun p hp σ => by
    obtain ⟨B, hB⟩ := hts p hp
    exact hB.closedTm.subst σ
  have hseg : Steps μ (newFilled ls ws) (μ ++ [.record ls (List.replicate ls.length none)])
      (writesAt μ.length ws) := by
    refine .step (.let_ .newRecord) (.step (.letV .loc) ?_)
    rw [Term.subst0, writesVar_subst ws hc 0 (instTm (.loc μ.length)) rfl]
    exact .refl
  obtain ⟨S1, hok1, ht1⟩ := hseg.preserves hok ht
  have hfr := Framed.mark (μ2 := μ ++ [.record ls (List.replicate ls.length none)])
    (Framed.none μ) hok (by simp) (fun l hl _ => nth?_append_lt μ _ hl)
  refine writesAt_stops ws _ _ S1 A _ (nth?_append_length μ _) (Pending.new hl hnd) hc hfr
    (.inr ⟨Nat.le_refl _, by simp⟩) (fun p hp => ?_) hok1 ht1 μ' e'
    (hseg.past_stuck h' hstuck) hstuck
  obtain ⟨B, hB⟩ := hts p hp
  have h1 := hB.closed
  rw [← hok.1] at h1
  exact Term.Clean.or p.2 (Term.clean_none p.2) (Term.Clean.mono (fun _ h => h.1) p.2 h1)

/--
So the only way a run of it is ever about to fail is in one of the terms
written, which could not reach the record: nothing reads a member of the
record that was not written.
-/
theorem newFilled_fails_only_in_the_members {ls : List String} {ws : List (String × Term)}
    {μ : Store} {S : Ctx} {A : Ty} (hl : ws.map Prod.fst = ls) (hnd : ls.Nodup)
    (hts : ∀ p, p ∈ ws → ∃ B, HasType S [] p.2 B)
    (hok : StoreOk S μ) (ht : HasType S [] (newFilled ls ws) A)
    {μ' : Store} {e' : Term} {q : FaultKind} (h' : Steps μ (newFilled ls ws) μ' e')
    (hq : Fault q μ' e') : ForeignFault μ.length q :=
  (newFilled_stops hl hnd hts hok ht h' hq.stuck).1 q hq

end HobbesCore
