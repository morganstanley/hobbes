/-
That the walk through a capture table gives what the matcher that
backtracks settles on.

`Capture.lean` has the forward pass `walkRegexCaptures` makes over a
capture table (`Capture.walk`), which takes at each position the first
test the backward pass left for it, and what a group captures said without
the table (`Capture.bt`, `Capture.specSpans`): what a matcher settles on
that goes depth first through the program over the whole text and comes
back from where the match cannot be finished.

Here: for a table that holds a program (`Holds`), and a backward pass that
leaves for each position exactly the tests that take its character and
that the matcher can finish the match after (`ExactAt`), the walk gives
the slots the matcher gives (`walk_spec`). On the way: the walk at one
position, which keeps what is left to do on a stack and puts slots back
from it, does what the matcher does at that position by calling itself
(`sim`).

Not here: that the backward passes are exact for the tables
`makeCaptureTable` makes, which is a statement about the automaton of the
expression reversed and about the sets of tests that table has in its
place. `exactB` is that as a test, which the comparison with the compiler
makes of every table and text it has.
-/
import HobbesCore.CaptureWf

namespace HobbesCore.Capture

/-! ### The matcher -/

/-- An answer of the matcher stays its answer given more calls. -/
theorem bt_mono {p : List Instr} {cs : List Nat} :
    ∀ (f g pc i : Nat) (sp : List Int) (vis : List Nat) (x : List Nat × Option (List Int)),
      f ≤ g → bt p cs f pc i sp vis = some x → bt p cs g pc i sp vis = some x
  | 0, _, _, _, _, _, _, _, h => by simp [bt] at h
  | f + 1, 0, _, _, _, _, _, hfg, _ => by omega
  | f + 1, g + 1, pc, i, sp, vis, x, hfg, h => by
    have ih := fun pc i sp vis x => bt_mono (p := p) (cs := cs) f g pc i sp vis x (by omega)
    simp only [bt] at h ⊢
    by_cases hv : pc ∈ vis
    · simp only [if_pos hv] at h ⊢
      exact h
    · simp only [if_neg hv] at h ⊢
      cases hp : p[pc]? with
      | none =>
        simp only [hp] at h ⊢
        exact h
      | some ins =>
        simp only [hp] at h ⊢
        by_cases h0 : ins.op = 0
        · simp only [if_pos h0] at h ⊢
          exact h
        · simp only [if_neg h0] at h ⊢
          by_cases h1 : ins.op = 1
          · simp only [if_pos h1] at h ⊢
            cases hc : cs[i]? with
            | none =>
              simp only [hc] at h ⊢
              exact h
            | some c =>
              simp only [hc] at h ⊢
              by_cases hr : ins.lo ≤ c ∧ c ≤ ins.hi
              · simp only [if_pos hr] at h ⊢
                cases hb : bt p cs f ins.a.toNat (i + 1) sp [] with
                | none => simp [hb] at h
                | some y =>
                  rw [hb] at h
                  rw [ih _ _ _ _ _ hb]
                  exact h
              · simp only [if_neg hr] at h ⊢
                exact h
          · simp only [if_neg h1] at h ⊢
            by_cases h2 : ins.op = 2
            · simp only [if_pos h2] at h ⊢
              cases hb : bt p cs f ins.a.toNat i sp (pc :: vis) with
              | none => simp [hb] at h
              | some y =>
                obtain ⟨v1, r1⟩ := y
                rw [hb] at h
                rw [ih _ _ _ _ _ hb]
                cases r1 with
                | some r => exact h
                | none => exact ih _ _ _ _ _ h
            · simp only [if_neg h2] at h ⊢
              by_cases h3 : ins.op = 3
              · simp only [if_pos h3] at h ⊢
                exact ih _ _ _ _ _ h
              · simp only [if_neg h3] at h ⊢
                exact h

/-- Whether the matcher finishes the match does not depend on the slots
it began with, nor does where it goes. -/
theorem bt_indep {p : List Instr} {cs : List Nat} :
    ∀ (f pc i : Nat) (sp sp' : List Int) (vis v : List Nat) (r : Option (List Int)),
      bt p cs f pc i sp vis = some (v, r) →
      ∃ r', bt p cs f pc i sp' vis = some (v, r') ∧ r'.isSome = r.isSome
  | 0, _, _, _, _, _, _, _, h => by simp [bt] at h
  | f + 1, pc, i, sp, sp', vis, v, r, h => by
    have ih := bt_indep (p := p) (cs := cs) f
    simp only [bt] at h ⊢
    by_cases hv : pc ∈ vis
    · simp only [if_pos hv, Option.some.injEq, Prod.mk.injEq] at h ⊢
      obtain ⟨rfl, rfl⟩ := h
      exact ⟨none, ⟨rfl, rfl⟩, rfl⟩
    · simp only [if_neg hv] at h ⊢
      cases hp : p[pc]? with
      | none =>
        simp only [hp, Option.some.injEq, Prod.mk.injEq] at h ⊢
        obtain ⟨rfl, rfl⟩ := h
        exact ⟨none, ⟨rfl, rfl⟩, rfl⟩
      | some ins =>
        simp only [hp] at h ⊢
        by_cases h0 : ins.op = 0
        · simp only [if_pos h0, Option.some.injEq, Prod.mk.injEq] at h ⊢
          obtain ⟨rfl, rfl⟩ := h
          refine ⟨_, ⟨rfl, rfl⟩, ?_⟩
          by_cases hi : i = cs.length <;> simp [hi]
        · simp only [if_neg h0] at h ⊢
          by_cases h1 : ins.op = 1
          · simp only [if_pos h1] at h ⊢
            cases hc : cs[i]? with
            | none =>
              simp only [hc, Option.some.injEq, Prod.mk.injEq] at h ⊢
              obtain ⟨rfl, rfl⟩ := h
              exact ⟨none, ⟨rfl, rfl⟩, rfl⟩
            | some c =>
              simp only [hc] at h ⊢
              by_cases hr : ins.lo ≤ c ∧ c ≤ ins.hi
              · simp only [if_pos hr] at h ⊢
                cases hb : bt p cs f ins.a.toNat (i + 1) sp [] with
                | none => simp [hb] at h
                | some y =>
                  obtain ⟨v1, r1⟩ := y
                  simp only [hb, Option.some.injEq, Prod.mk.injEq] at h
                  obtain ⟨rfl, rfl⟩ := h
                  obtain ⟨r', h1', h2'⟩ := ih _ _ sp sp' _ _ _ hb
                  exact ⟨r', by simp only [h1'], h2'⟩
              · simp only [if_neg hr, Option.some.injEq, Prod.mk.injEq] at h ⊢
                obtain ⟨rfl, rfl⟩ := h
                exact ⟨none, ⟨rfl, rfl⟩, rfl⟩
          · simp only [if_neg h1] at h ⊢
            by_cases h2 : ins.op = 2
            · simp only [if_pos h2] at h ⊢
              cases hb : bt p cs f ins.a.toNat i sp (pc :: vis) with
              | none => simp [hb] at h
              | some y =>
                obtain ⟨v1, r1⟩ := y
                obtain ⟨r', h1', h2'⟩ := ih _ _ sp sp' _ _ _ hb
                rw [hb] at h
                cases r1 with
                | some r0 =>
                  simp only [Option.some.injEq, Prod.mk.injEq] at h
                  obtain ⟨rfl, rfl⟩ := h
                  cases r' with
                  | none => simp at h2'
                  | some r'' => exact ⟨some r'', by simp only [h1'], rfl⟩
                | none =>
                  cases r' with
                  | some r'' => simp at h2'
                  | none =>
                    obtain ⟨r2, j1, j2⟩ := ih _ _ sp sp' _ _ _ h
                    exact ⟨r2, by simp only [h1']; exact j1, j2⟩
            · simp only [if_neg h2] at h ⊢
              by_cases h3 : ins.op = 3
              · simp only [if_pos h3] at h ⊢
                exact ih _ _ _ _ _ _ _ h
              · simp only [if_neg h3, Option.some.injEq, Prod.mk.injEq] at h ⊢
                obtain ⟨rfl, rfl⟩ := h
                exact ⟨none, ⟨rfl, rfl⟩, rfl⟩

/-- The matcher can finish the match from an instruction at a position,
going into it afresh. -/
def Finishes (p : List Instr) (cs : List Nat) (pc i : Nat) : Prop :=
  ∃ (f : Nat) (sp : List Int) (v : List Nat) (r : List Int), bt p cs f pc i sp [] = some (v, some r)

theorem not_finishes {p : List Instr} {cs : List Nat} {f pc i : Nat} {sp : List Int} {v : List Nat}
    (h : bt p cs f pc i sp [] = some (v, none)) : ¬ Finishes p cs pc i := by
  rintro ⟨f', sp', v', r', h'⟩
  obtain ⟨r'', j1, j2⟩ := bt_indep f' pc i sp' sp [] v' (some r') h'
  have e1 := bt_mono f (f + f') pc i sp [] _ (by omega) h
  have e2 := bt_mono f' (f + f') pc i sp [] _ (by omega) j1
  rw [e1] at e2
  simp only [Option.some.injEq, Prod.mk.injEq] at e2
  rw [← e2.2] at j2
  simp at j2

/-! ### That the matcher gives an answer -/

/-- How many instructions of a program of `n` the matcher has not gone
into at a position. -/
def unseen (n : Nat) (vis : List Nat) : Nat :=
  ((List.range n).filter fun q => !decide (q ∈ vis)).length

theorem filter_len_mono : ∀ (l : List Nat) (f g : Nat → Bool),
    (∀ x, f x = true → g x = true) → (l.filter f).length ≤ (l.filter g).length
  | [], _, _, _ => Nat.le_refl _
  | x :: l, f, g, h => by
    have ih := filter_len_mono l f g h
    cases hf : f x with
    | false =>
      cases hg : g x <;> simp [hf, hg] <;> omega
    | true => simp [hf, h x hf]; omega

theorem filter_len_lt : ∀ (l : List Nat) (f g : Nat → Bool) (x : Nat),
    (∀ y, f y = true → g y = true) → x ∈ l → g x = true → f x = false →
    (l.filter f).length < (l.filter g).length
  | [], _, _, _, _, hx, _, _ => by cases hx
  | y :: l, f, g, x, h, hx, hg, hf => by
    have hm := filter_len_mono l f g h
    by_cases hxy : x = y
    · subst hxy
      simp [hf, hg]
      omega
    · have hx' : x ∈ l := by
        rcases List.mem_cons.mp hx with e | e
        · exact absurd e hxy
        · exact e
      have ih := filter_len_lt l f g x h hx' hg hf
      cases hfy : f y with
      | false =>
        cases hgy : g y <;> simp [hfy, hgy] <;> omega
      | true => simp [hfy, h y hfy]; omega

theorem unseen_le (n : Nat) (vis : List Nat) : unseen n vis ≤ n := by
  have := List.length_filter_le (fun q => !decide (q ∈ vis)) (List.range n)
  simpa [unseen] using this

theorem unseen_anti {n : Nat} {vis vis' : List Nat} (h : ∀ q, q ∈ vis → q ∈ vis') :
    unseen n vis' ≤ unseen n vis :=
  filter_len_mono _ _ _ (by
    intro x hx
    simp only [Bool.not_eq_true', decide_eq_false_iff_not] at hx ⊢
    exact fun e => hx (h x e))

theorem unseen_cons {n pc : Nat} {vis : List Nat} (hpc : pc < n) (hv : pc ∉ vis) :
    unseen n (pc :: vis) < unseen n vis :=
  filter_len_lt _ _ _ pc
    (by
      intro x hx
      simp only [Bool.not_eq_true', decide_eq_false_iff_not, List.mem_cons, not_or] at hx ⊢
      exact hx.2)
    (List.mem_range.mpr hpc) (by simp [hv]) (by simp)

/-- Where the matcher has been, it has still been when it comes back. -/
theorem bt_sub {p : List Instr} {cs : List Nat} :
    ∀ (f pc i : Nat) (sp : List Int) (vis v : List Nat) (r : Option (List Int)),
      bt p cs f pc i sp vis = some (v, r) → ∀ q, q ∈ vis → q ∈ v
  | 0, _, _, _, _, _, _, h => by simp [bt] at h
  | f + 1, pc, i, sp, vis, v, r, h => by
    have ih := bt_sub (p := p) (cs := cs) f
    have key : ∀ X : Option (List Int), some (pc :: vis, X) = some (v, r) →
        ∀ q, q ∈ vis → q ∈ v := by
      intro X hX q hq
      simp only [Option.some.injEq, Prod.mk.injEq] at hX
      rw [← hX.1]
      exact List.mem_cons_of_mem _ hq
    simp only [bt] at h
    by_cases hv : pc ∈ vis
    · simp only [if_pos hv, Option.some.injEq, Prod.mk.injEq] at h
      rw [← h.1]
      exact fun q hq => hq
    · simp only [if_neg hv] at h
      cases hp : p[pc]? with
      | none =>
        simp only [hp] at h
        exact key _ h
      | some ins =>
        simp only [hp] at h
        by_cases h0 : ins.op = 0
        · simp only [if_pos h0] at h
          exact key _ h
        · simp only [if_neg h0] at h
          by_cases h1 : ins.op = 1
          · simp only [if_pos h1] at h
            cases hc : cs[i]? with
            | none =>
              simp only [hc] at h
              exact key _ h
            | some c =>
              simp only [hc] at h
              by_cases hr : ins.lo ≤ c ∧ c ≤ ins.hi
              · simp only [if_pos hr] at h
                cases hb : bt p cs f ins.a.toNat (i + 1) sp [] with
                | none => simp [hb] at h
                | some y =>
                  obtain ⟨v1, r1⟩ := y
                  simp only [hb] at h
                  exact key _ h
              · simp only [if_neg hr] at h
                exact key _ h
          · simp only [if_neg h1] at h
            by_cases h2 : ins.op = 2
            · simp only [if_pos h2] at h
              cases hb : bt p cs f ins.a.toNat i sp (pc :: vis) with
              | none => simp [hb] at h
              | some y =>
                obtain ⟨v1, r1⟩ := y
                have s1 := ih _ _ _ _ _ _ hb
                rw [hb] at h
                cases r1 with
                | some r0 =>
                  simp only [Option.some.injEq, Prod.mk.injEq] at h
                  rw [← h.1]
                  exact fun q hq => s1 q (List.mem_cons_of_mem _ hq)
                | none =>
                  have s2 := ih _ _ _ _ _ _ h
                  exact fun q hq => s2 q (s1 q (List.mem_cons_of_mem _ hq))
            · simp only [if_neg h2] at h
              by_cases h3 : ins.op = 3
              · simp only [if_pos h3] at h
                have s1 := ih _ _ _ _ _ _ h
                exact fun q hq => s1 q (List.mem_cons_of_mem _ hq)
              · simp only [if_neg h3] at h
                exact key _ h

/--
**The matcher gives an answer**, given a call for each instruction it has
not gone into at the position and one more, and as many again as the
program has instructions and one more for each position after.
-/
theorem bt_some {p : List Instr} {cs : List Nat} :
    ∀ (f pc i : Nat) (sp : List Int) (vis : List Nat), i ≤ cs.length →
      unseen p.length vis + 1 + (p.length + 1) * (cs.length - i) ≤ f →
      ∃ x, bt p cs f pc i sp vis = some x
  | 0, _, _, _, _, _, hf => by omega
  | f + 1, pc, i, sp, vis, hi, hf => by
    have ih := bt_some (p := p) (cs := cs) f
    simp only [bt]
    by_cases hv : pc ∈ vis
    · simp only [if_pos hv]
      exact ⟨_, rfl⟩
    · simp only [if_neg hv]
      cases hp : p[pc]? with
      | none => exact ⟨_, rfl⟩
      | some ins =>
        have hpl : pc < p.length := (List.getElem?_eq_some_iff.mp hp).1
        have hlt := unseen_cons hpl hv
        simp only
        by_cases h0 : ins.op = 0
        · simp only [if_pos h0]
          exact ⟨_, rfl⟩
        · simp only [if_neg h0]
          by_cases h1 : ins.op = 1
          · simp only [if_pos h1]
            cases hc : cs[i]? with
            | none => exact ⟨_, rfl⟩
            | some c =>
              simp only
              by_cases hr : ins.lo ≤ c ∧ c ≤ ins.hi
              · simp only [if_pos hr]
                have hilt : i < cs.length := (List.getElem?_eq_some_iff.mp hc).1
                have e : (p.length + 1) * (cs.length - i) =
                    (p.length + 1) * (cs.length - (i + 1)) + (p.length + 1) := by
                  rw [show cs.length - i = (cs.length - (i + 1)) + 1 from by omega, Nat.mul_succ]
                have hu := unseen_le p.length []
                generalize (p.length + 1) * (cs.length - i) = A at e hf
                generalize hB : (p.length + 1) * (cs.length - (i + 1)) = B at e
                obtain ⟨⟨v1, r1⟩, hx⟩ := ih ins.a.toNat (i + 1) sp [] (by omega)
                  (by rw [hB]; omega)
                simp only [hx]
                exact ⟨_, rfl⟩
              · simp only [if_neg hr]
                exact ⟨_, rfl⟩
          · simp only [if_neg h1]
            by_cases h2 : ins.op = 2
            · simp only [if_pos h2]
              obtain ⟨⟨v1, r1⟩, hx⟩ := ih ins.a.toNat i sp (pc :: vis) hi (by omega)
              cases r1 with
              | some r0 =>
                simp only [hx]
                exact ⟨_, rfl⟩
              | none =>
                have hs := unseen_anti (n := p.length) (bt_sub _ _ _ _ _ _ _ hx)
                obtain ⟨y, hy⟩ := ih ins.b.toNat i sp v1 hi (by omega)
                simp only [hx]
                exact ⟨y, hy⟩
            · simp only [if_neg h2]
              by_cases h3 : ins.op = 3
              · simp only [if_pos h3]
                exact ih ins.b.toNat i _ (pc :: vis) hi (by omega)
              · simp only [if_neg h3]
                exact ⟨_, rfl⟩

/-- **`specSpans` is an answer of the matcher**: with the calls it is
given, the matcher does not run out. -/
theorem specSpans_answers (r : CRe) (slots : Nat) (cs : List Nat) :
    specAnswers r slots cs = true := by
  have hu := unseen_le (compile r).2.length []
  have e : ((compile r).2.length + 1) * (cs.length + 1) =
      ((compile r).2.length + 1) * cs.length + ((compile r).2.length + 1) := Nat.mul_succ _ _
  obtain ⟨x, hx⟩ := bt_some (p := (compile r).2) (cs := cs) (btFuel (compile r).2 cs)
    (compile r).1 0 (List.replicate slots 0) [] (Nat.zero_le _)
    (by
      simp only [btFuel, Nat.sub_zero]
      generalize ((compile r).2.length + 1) * (cs.length + 1) = A at e
      generalize ((compile r).2.length + 1) * cs.length = B at e
      omega)
  simp [specAnswers, hx]

/-- So where `specSpans` gives nothing, the matcher cannot finish the
match, however many calls it is given. -/
theorem specSpans_none {r : CRe} {slots : Nat} {cs : List Nat}
    (h : specSpans r slots cs = none) : ¬ Finishes (compile r).2 cs (compile r).1 0 := by
  have ha := specSpans_answers r slots cs
  unfold specAnswers at ha
  unfold specSpans at h
  cases hb : bt (compile r).2 cs (btFuel (compile r).2 cs) (compile r).1 0
      (List.replicate slots 0) [] with
  | none => simp [hb] at ha
  | some y =>
    obtain ⟨v, r'⟩ := y
    simp only [hb] at h
    subst h
    exact not_finishes hb

/-! ### The walk at one position, a turn at a time -/

section Steps

variable {t : List Int} {prog : Int} {i : Nat} {last : Bool} {viable : Int → Option Bool}

theorem search_skip {f pc : Nat} {todo : List Step} {vis : List Bool} {sp : List Int}
    (hv : vis[pc]? = some true) :
    search t prog i last viable (f + 1) (⟨(pc : Int), 0, 0⟩ :: todo) vis sp =
      search t prog i last viable f todo vis sp := by
  simp only [search, if_neg (show ¬ ((pc : Int) < 0) by omega), Int.toNat_natCast, hv]

theorem search_restore {f : Nat} {todo : List Step} {vis : List Bool} {sp : List Int}
    {slot was : Int} (h0 : 0 ≤ slot) (h1 : slot < (sp.length : Int)) :
    search t prog i last viable (f + 1) (⟨-1, slot, was⟩ :: todo) vis sp =
      search t prog i last viable f todo vis (sp.set slot.toNat was) := by
  simp only [search, if_pos (show (-1 : Int) < 0 by omega), wr_some was h0 h1]

theorem search_end {f pc : Nat} {todo : List Step} {vis : List Bool} {sp : List Int}
    (hv : vis[pc]? = some false) (hop : rd t (prog + 3 * (pc : Int)) = some 0)
    (hl : last = true) :
    search t prog i last viable (f + 1) (⟨(pc : Int), 0, 0⟩ :: todo) vis sp = some (sp, -1) := by
  simp [search, show ¬ ((pc : Int) < 0) by omega, hv, hop, hl]

theorem search_notEnd {f pc : Nat} {todo : List Step} {vis : List Bool} {sp : List Int}
    (hv : vis[pc]? = some false) (hop : rd t (prog + 3 * (pc : Int)) = some 0)
    (hl : last = false) :
    search t prog i last viable (f + 1) (⟨(pc : Int), 0, 0⟩ :: todo) vis sp =
      search t prog i last viable f todo (vis.set pc true) sp := by
  simp [search, show ¬ ((pc : Int) < 0) by omega, hv, hop, hl]

theorem search_notViable {f pc : Nat} {todo : List Step} {vis : List Bool} {sp : List Int}
    (hv : vis[pc]? = some false) (hop : rd t (prog + 3 * (pc : Int)) = some 1)
    (hb : viable (pc : Int) = some false) :
    search t prog i last viable (f + 1) (⟨(pc : Int), 0, 0⟩ :: todo) vis sp =
      search t prog i last viable f todo (vis.set pc true) sp := by
  simp [search, show ¬ ((pc : Int) < 0) by omega, hv, hop, hb]

theorem search_take {f pc : Nat} {todo : List Step} {vis : List Bool} {sp : List Int} {a : Int}
    (hv : vis[pc]? = some false) (hop : rd t (prog + 3 * (pc : Int)) = some 1)
    (hb : viable (pc : Int) = some true) (ha : rd t (prog + 3 * (pc : Int) + 1) = some a)
    (h0 : 0 ≤ a) :
    search t prog i last viable (f + 1) (⟨(pc : Int), 0, 0⟩ :: todo) vis sp = some (sp, a) := by
  simp [search, show ¬ ((pc : Int) < 0) by omega, hv, hop, hb, ha, show ¬ a < 0 by omega]

theorem search_split {f pc : Nat} {todo : List Step} {vis : List Bool} {sp : List Int} {a b : Int}
    (hv : vis[pc]? = some false) (hop : rd t (prog + 3 * (pc : Int)) = some 2)
    (ha : rd t (prog + 3 * (pc : Int) + 1) = some a)
    (hb : rd t (prog + 3 * (pc : Int) + 2) = some b) :
    search t prog i last viable (f + 1) (⟨(pc : Int), 0, 0⟩ :: todo) vis sp =
      search t prog i last viable f (⟨a, 0, 0⟩ :: ⟨b, 0, 0⟩ :: todo) (vis.set pc true) sp := by
  simp [search, show ¬ ((pc : Int) < 0) by omega, hv, hop, ha, hb]

theorem search_save {f pc : Nat} {todo : List Step} {vis : List Bool} {sp : List Int}
    {a b was : Int}
    (hv : vis[pc]? = some false) (hop : rd t (prog + 3 * (pc : Int)) = some 3)
    (ha : rd t (prog + 3 * (pc : Int) + 1) = some a)
    (hb : rd t (prog + 3 * (pc : Int) + 2) = some b)
    (hwas : rd sp a = some was) (h0 : 0 ≤ a) (h1 : a < (sp.length : Int)) :
    search t prog i last viable (f + 1) (⟨(pc : Int), 0, 0⟩ :: todo) vis sp =
      search t prog i last viable f (⟨b, 0, 0⟩ :: ⟨-1, a, was⟩ :: todo) (vis.set pc true)
        (sp.set a.toNat (i : Int)) := by
  simp [search, show ¬ ((pc : Int) < 0) by omega, hv, hop, ha, hb, hwas, wr_some (i : Int) h0 h1]

theorem search_other {f pc : Nat} {todo : List Step} {vis : List Bool} {sp : List Int} {op : Int}
    (hv : vis[pc]? = some false) (hop : rd t (prog + 3 * (pc : Int)) = some op)
    (h0 : op ≠ 0) (h1 : op ≠ 1) (h2 : op ≠ 2) (h3 : op ≠ 3) :
    search t prog i last viable (f + 1) (⟨(pc : Int), 0, 0⟩ :: todo) vis sp =
      search t prog i last viable f todo (vis.set pc true) sp := by
  simp [search, show ¬ ((pc : Int) < 0) by omega, hv, hop, h0, h1, h2, h3]

end Steps

/-- An answer of the walk at one position stays its answer given more
turns. -/
theorem search_mono {t : List Int} {prog : Int} {i : Nat} {last : Bool}
    {viable : Int → Option Bool} :
    ∀ (f : Nat) (todo : List Step) (vis : List Bool) (sp : List Int) (x : List Int × Int),
      search t prog i last viable f todo vis sp = some x →
      search t prog i last viable (f + 1) todo vis sp = some x
  | 0, _, _, _, _, h => by simp [search] at h
  | f + 1, [], vis, sp, x, h => by
    simp only [search] at h ⊢
    exact h
  | f + 1, st :: todo, vis, sp, x, h => by
    have ih := search_mono (t := t) (prog := prog) (i := i) (last := last) (viable := viable) f
    rw [search] at h
    rw [search]
    by_cases hneg : st.pc < 0
    · simp only [if_pos hneg] at h ⊢
      cases hw : wr sp st.slot st.was with
      | none => simp [hw] at h
      | some sp' =>
        simp only [hw] at h ⊢
        exact ih _ _ _ _ h
    · simp only [if_neg hneg] at h ⊢
      cases hv : vis[st.pc.toNat]? with
      | none => simp [hv] at h
      | some b =>
        cases b with
        | true =>
          simp only [hv] at h ⊢
          exact ih _ _ _ _ h
        | false =>
          simp only [hv] at h ⊢
          cases hop : rd t (prog + 3 * st.pc) with
          | none => simp [hop] at h
          | some op =>
            simp only [hop] at h ⊢
            by_cases h0 : op = 0
            · simp only [if_pos h0] at h ⊢
              cases last with
              | true => exact h
              | false => exact ih _ _ _ _ h
            · simp only [if_neg h0] at h ⊢
              by_cases h1 : op = 1
              · simp only [if_pos h1] at h ⊢
                cases hvb : viable st.pc with
                | none => simp [hvb] at h
                | some b =>
                  cases b with
                  | false =>
                    simp only [hvb] at h ⊢
                    exact ih _ _ _ _ h
                  | true =>
                    simp only [hvb] at h ⊢
                    cases ha : rd t (prog + 3 * st.pc + 1) with
                    | none => simp [ha] at h
                    | some a =>
                      simp only [ha] at h ⊢
                      by_cases han : a < 0
                      · simp only [if_pos han] at h ⊢
                        exact ih _ _ _ _ h
                      · simp only [if_neg han] at h ⊢
                        exact h
              · simp only [if_neg h1] at h ⊢
                by_cases h2 : op = 2
                · simp only [if_pos h2] at h ⊢
                  cases ha : rd t (prog + 3 * st.pc + 1) with
                  | none => simp [ha] at h
                  | some a =>
                    cases hb : rd t (prog + 3 * st.pc + 2) with
                    | none => simp [ha, hb] at h
                    | some b =>
                      simp only [ha, hb] at h ⊢
                      exact ih _ _ _ _ h
                · simp only [if_neg h2] at h ⊢
                  by_cases h3 : op = 3
                  · simp only [if_pos h3] at h ⊢
                    cases ha : rd t (prog + 3 * st.pc + 1) with
                    | none => simp [ha] at h
                    | some a =>
                      cases hb : rd t (prog + 3 * st.pc + 2) with
                      | none => simp [ha, hb] at h
                      | some b =>
                        simp only [ha, hb] at h ⊢
                        cases hwas : rd sp a with
                        | none => simp [hwas] at h
                        | some was =>
                          cases hw : wr sp a (i : Int) with
                          | none => simp [hwas, hw] at h
                          | some sp' =>
                            simp only [hwas, hw] at h ⊢
                            exact ih _ _ _ _ h
                  · simp only [if_neg h3] at h ⊢
                    exact ih _ _ _ _ h

theorem search_mono' {t : List Int} {prog : Int} {i : Nat} {last : Bool}
    {viable : Int → Option Bool} {f : Nat} {todo : List Step} {vis : List Bool} {sp : List Int}
    {x : List Int × Int} (h : search t prog i last viable f todo vis sp = some x) :
    ∀ d : Nat, search t prog i last viable (f + d) todo vis sp = some x
  | 0 => h
  | d + 1 => search_mono _ _ _ _ _ (search_mono' h d)

/-! ### The table and the program -/

/-- A table holds a program: each instruction's operation and operands are
where the table keeps them. -/
def Holds (t : List Int) (prog : Int) (p : List Instr) : Prop :=
  ∀ (pc : Nat) (ins : Instr), p[pc]? = some ins →
    rd t (prog + 3 * (pc : Int)) = some (ins.op : Int) ∧
    rd t (prog + 3 * (pc : Int) + 1) = some ins.a ∧
    rd t (prog + 3 * (pc : Int) + 2) = some ins.b

/-- What the backward pass says of a position is exact: of each test of
the program, whether it takes the position's character and the matcher can
finish the match from where the test goes on to, at the next position. -/
def ExactAt (p : List Instr) (cs : List Nat) (i : Nat) (vb : Int → Option Bool) : Prop :=
  ∀ (pc : Nat) (ins : Instr), p[pc]? = some ins → ins.op = 1 →
    ∃ b, vb (pc : Int) = some b ∧
      (b = true ↔ ∃ c, cs[i]? = some c ∧ ins.lo ≤ c ∧ c ≤ ins.hi ∧
        Finishes p cs ins.a.toNat (i + 1))

/-- The array of marks of the walk at a position says where the matcher
has been at it. -/
def Rep (visB : List Bool) (vis : List Nat) : Prop :=
  ∀ q, q < visB.length → visB[q]? = some (decide (q ∈ vis))

theorem rep_replicate (n : Nat) : Rep (List.replicate n false) [] := by
  intro q hq
  simp only [List.length_replicate] at hq
  simp [hq]

theorem rep_set {visB : List Bool} {vis : List Nat} {pc : Nat} (h : Rep visB vis)
    (hpc : pc < visB.length) : Rep (visB.set pc true) (pc :: vis) := by
  intro q hq
  simp only [List.length_set] at hq
  by_cases hqp : q = pc
  · subst hqp
    rw [List.getElem?_set_self hpc]
    simp
  · rw [List.getElem?_set_ne (by omega), h q hq]
    simp [hqp]

theorem set_set_back {sp : List Int} {a was : Int} (x : Int) (h : rd sp a = some was) :
    (sp.set a.toNat x).set a.toNat was = sp := by
  unfold rd at h
  by_cases ha : a < 0
  · simp [ha] at h
  · rw [if_neg ha] at h
    apply List.ext_getElem?
    intro j
    have hlt : a.toNat < sp.length := by
      cases hl : sp[a.toNat]? with
      | none => rw [hl] at h; cases h
      | some y => exact (List.getElem?_eq_some_iff.mp hl).1
    by_cases hj : j = a.toNat
    · subst hj
      rw [List.getElem?_set_self (by simp [hlt]), h]
    · rw [List.getElem?_set_ne (by omega), List.getElem?_set_ne (by omega)]

section Walk

variable {V : Type} {t : List Int} {slots : Nat} {prog : Int} {p : List Instr} {cs : List Nat}
  {here : Nat → Option (Option V)} {viable : V → Int → Option Bool}

/-- What is left of the walk once it has taken a test at position `i` (it
goes on at the next from the instruction the test goes on to), or once it
has taken none (it is over). -/
def cont (t : List Int) (prog : Int) (p : List Instr) (cs : List Nat)
    (here : Nat → Option (Option V)) (viable : V → Int → Option Bool)
    (i : Nat) (sp : List Int) (taken : Int) : Option (List Int) :=
  if taken < 0 then some sp
  else walkFrom t prog p.length cs.length here viable (cs.length - i) (i + 1) taken sp

theorem exact_some (hh : Holds t prog p) {i : Nat} {vb : Int → Option Bool}
    (he : ExactAt p cs i vb) (pc : Nat) (hpc : pc < p.length)
    (hop : rd t (prog + 3 * (pc : Int)) = some 1) : ∃ b, vb (pc : Int) = some b := by
  have hins : p[pc]? = some p[pc] := List.getElem?_eq_getElem hpc
  have h1 := (hh pc _ hins).1
  rw [hop] at h1
  simp only [Option.some.injEq] at h1
  obtain ⟨b, hb, _⟩ := he pc _ hins (by omega)
  exact ⟨b, hb⟩

/-- The walk from an instruction at a position, given what the walk at
that position comes to. -/
theorem walk_step (hp : ProgWf t slots p.length prog) (hh : Holds t prog p) {i pc k : Nat}
    {sp sp' : List Int} {taken : Int} {v : V} (hpc : pc < p.length)
    (hsp : sp.length = slots) (hv1 : here i = some (some v)) (hv2 : ExactAt p cs i (viable v))
    (hs : search t prog i (i == cs.length) (viable v) k [⟨(pc : Int), 0, 0⟩]
      (List.replicate p.length false) sp = some (sp', taken)) :
    walkFrom t prog p.length cs.length here viable (cs.length - i + 1) i (pc : Int) sp =
      cont t prog p cs here viable i sp' taken := by
  have hun := unvis_le (List.replicate p.length false)
  simp only [List.length_replicate] at hun
  obtain ⟨sp0, taken0, h1, _, _⟩ := search_some (i := i) (last := i == cs.length) hp
    (exact_some hh hv2) (searchFuel p.length) [⟨(pc : Int), 0, 0⟩] (List.replicate p.length false)
    sp (by simp) hsp
    (by
      intro x hx
      simp only [List.mem_singleton] at hx
      subst hx
      exact .inl ⟨by show (0 : Int) ≤ (pc : Int); omega, by show (pc : Int) < _; omega⟩)
    (by simp only [searchFuel, List.length_singleton]; omega)
  have e1 := search_mono' hs (searchFuel p.length)
  have e2 := search_mono' h1 k
  rw [Nat.add_comm] at e2
  rw [e1] at e2
  simp only [Option.some.injEq, Prod.mk.injEq] at e2
  obtain ⟨rfl, rfl⟩ := e2
  simp only [walkFrom, hv1, h1, cont]

/--
**The walk at one position does what the matcher does there.** Where the
matcher, from an instruction at a position, finds no way to finish the
match, the walk comes to have left to do what it had before the
instruction, with the same slots and the marks of where the matcher has
been. Where the matcher finishes the match, the walk takes a test or comes
to the end, and what is left of the walk gives the slots the matcher
gives.
-/
theorem sim (hp : ProgWf t slots p.length prog) (hh : Holds t prog p)
    (hex : ∀ i, i ≤ cs.length → ∃ v, here i = some (some v) ∧ ExactAt p cs i (viable v)) :
    ∀ (f pc i : Nat) (sp : List Int) (vis : List Nat) (visB : List Bool)
      (vb : Int → Option Bool) (v' : List Nat) (res : Option (List Int)),
      i ≤ cs.length → pc < p.length → sp.length = slots → visB.length = p.length →
      Rep visB vis → ExactAt p cs i vb → bt p cs f pc i sp vis = some (v', res) →
      ∃ (k : Nat) (visB' : List Bool), visB'.length = p.length ∧ Rep visB' v' ∧
        ∀ (g : Nat) (todo : List Step),
          (res = none →
            search t prog i (i == cs.length) vb (g + k + 1) (⟨(pc : Int), 0, 0⟩ :: todo) visB sp =
              search t prog i (i == cs.length) vb g todo visB' sp) ∧
          (∀ r, res = some r → ∃ sp' taken,
            search t prog i (i == cs.length) vb (g + k + 1) (⟨(pc : Int), 0, 0⟩ :: todo) visB sp =
              some (sp', taken) ∧ cont t prog p cs here viable i sp' taken = some r)
  | 0, _, _, _, _, _, _, _, _, _, _, _, _, _, _, h => by simp [bt] at h
  | f + 1, pc, i, sp, vis, visB, vb, v', res, hi, hpc, hsp, hvl, hrep, hexi, h => by
    simp only [bt] at h
    by_cases hv : pc ∈ vis
    · simp only [if_pos hv, Option.some.injEq, Prod.mk.injEq] at h
      obtain ⟨rfl, rfl⟩ := h
      have hb : visB[pc]? = some true := by
        have := hrep pc (by omega)
        simpa [hv] using this
      refine ⟨0, visB, hvl, hrep, fun g todo => ⟨fun _ => ?_, fun r hr => by cases hr⟩⟩
      rw [Nat.add_zero]
      exact search_skip hb
    · have hb : visB[pc]? = some false := by
        have := hrep pc (by omega)
        simpa [hv] using this
      obtain ⟨ins, hins⟩ : ∃ ins, p[pc]? = some ins := ⟨p[pc], List.getElem?_eq_getElem hpc⟩
      obtain ⟨hop, ha, hbb⟩ := hh pc ins hins
      obtain ⟨i1, i2, i3⟩ := hp.instr pc hpc _ _ _ hop ha hbb
      have hrep1 : Rep (visB.set pc true) (pc :: vis) := rep_set hrep (by omega)
      have hvl1 : (visB.set pc true).length = p.length := by simp [hvl]
      simp only [if_neg hv, hins] at h
      by_cases h0 : ins.op = 0
      · simp only [if_pos h0, Option.some.injEq, Prod.mk.injEq] at h
        obtain ⟨rfl, hres⟩ := h
        have hop0 : rd t (prog + 3 * (pc : Int)) = some 0 := by simp [hop, h0]
        by_cases hie : i = cs.length
        · rw [if_pos hie] at hres
          subst hres
          refine ⟨0, visB.set pc true, hvl1, hrep1, fun g todo =>
            ⟨fun hn => (by cases hn), fun r hr => ?_⟩⟩
          cases hr
          exact ⟨sp, -1, search_end hb hop0 (beq_iff_eq.mpr hie), by simp [cont]⟩
        · rw [if_neg hie] at hres
          subst hres
          refine ⟨0, visB.set pc true, hvl1, hrep1, fun g todo =>
            ⟨fun _ => ?_, fun r hr => by cases hr⟩⟩
          rw [Nat.add_zero]
          exact search_notEnd hb hop0 (by simpa using hie)
      · by_cases h1 : ins.op = 1
        · simp only [if_neg h0, if_pos h1] at h
          have hop1 : rd t (prog + 3 * (pc : Int)) = some 1 := by simp [hop, h1]
          obtain ⟨a0, a1⟩ := i1 (by simp [h1])
          obtain ⟨b, hvb, hbiff⟩ := hexi pc ins hins h1
          -- what the walk does where the test cannot be taken
          have hno : b = false → (v', res) = (pc :: vis, none) →
              ∃ (k : Nat) (visB' : List Bool), visB'.length = p.length ∧ Rep visB' v' ∧
                ∀ (g : Nat) (todo : List Step),
                  (res = none →
                    search t prog i (i == cs.length) vb (g + k + 1) (⟨(pc : Int), 0, 0⟩ :: todo)
                        visB sp =
                      search t prog i (i == cs.length) vb g todo visB' sp) ∧
                  (∀ r, res = some r → ∃ sp' taken,
                    search t prog i (i == cs.length) vb (g + k + 1) (⟨(pc : Int), 0, 0⟩ :: todo)
                        visB sp =
                      some (sp', taken) ∧ cont t prog p cs here viable i sp' taken = some r) := by
            intro hbf hx
            simp only [Prod.mk.injEq] at hx
            obtain ⟨rfl, rfl⟩ := hx
            subst hbf
            refine ⟨0, visB.set pc true, hvl1, hrep1, fun g todo =>
              ⟨fun _ => ?_, fun r hr => by cases hr⟩⟩
            rw [Nat.add_zero]
            exact search_notViable hb hop1 hvb
          cases hc : cs[i]? with
          | none =>
            simp only [hc, Option.some.injEq] at h
            refine hno ?_ h.symm
            cases b with
            | false => rfl
            | true =>
              obtain ⟨c, hc', _⟩ := hbiff.mp rfl
              rw [hc] at hc'
              cases hc'
          | some c =>
            simp only [hc] at h
            by_cases hr : ins.lo ≤ c ∧ c ≤ ins.hi
            · simp only [if_pos hr] at h
              cases hbt : bt p cs f ins.a.toNat (i + 1) sp [] with
              | none => simp [hbt] at h
              | some y =>
                obtain ⟨v2, r2⟩ := y
                simp only [hbt, Option.some.injEq] at h
                have hilt : i < cs.length := (List.getElem?_eq_some_iff.mp hc).1
                cases r2 with
                | none =>
                  refine hno ?_ h.symm
                  cases b with
                  | false => rfl
                  | true =>
                    obtain ⟨c', _, _, _, hfin⟩ := hbiff.mp rfl
                    exact absurd hfin (not_finishes hbt)
                | some r =>
                  simp only [Prod.mk.injEq] at h
                  obtain ⟨rfl, rfl⟩ := h
                  have hbt' : b = true := hbiff.mpr ⟨c, hc, hr.1, hr.2, ⟨f, sp, v2, r, hbt⟩⟩
                  subst hbt'
                  -- the walk at the next position
                  obtain ⟨v, hv1, hv2⟩ := hex (i + 1) (by omega)
                  obtain ⟨k2, visB2, _, _, hsim⟩ := sim hp hh hex f ins.a.toNat (i + 1) sp []
                    (List.replicate p.length false) (viable v) v2 (some r) (by omega) (by omega)
                    hsp (by simp) (rep_replicate _) hv2 hbt
                  obtain ⟨sp2, taken2, hs2, hc2⟩ := (hsim 0 []).2 r rfl
                  have hstep := walk_step (here := here) hp hh (i := i + 1) (pc := ins.a.toNat)
                    (by omega) hsp hv1 hv2 hs2
                  rw [Int.toNat_of_nonneg a0] at hstep
                  refine ⟨0, visB.set pc true, hvl1, hrep1, fun g todo =>
                    ⟨fun hn => (by cases hn), fun r' hr' => ?_⟩⟩
                  cases hr'
                  refine ⟨sp, ins.a, ?_, ?_⟩
                  · rw [Nat.add_zero]
                    exact search_take hb hop1 hvb ha a0
                  · have e : cs.length - i = cs.length - (i + 1) + 1 := by omega
                    simp only [cont, if_neg (show ¬ ins.a < 0 by omega)]
                    rw [e, hstep]
                    exact hc2
            · simp only [if_neg hr, Option.some.injEq] at h
              refine hno ?_ h.symm
              cases b with
              | false => rfl
              | true =>
                obtain ⟨c', hc', l1, l2, _⟩ := hbiff.mp rfl
                rw [hc] at hc'
                cases hc'
                exact absurd ⟨l1, l2⟩ hr
        · by_cases h2 : ins.op = 2
          · simp only [if_neg h0, if_neg h1, if_pos h2] at h
            have hop2 : rd t (prog + 3 * (pc : Int)) = some 2 := by simp [hop, h2]
            obtain ⟨a0, a1, b0, b1⟩ := i2 (by simp [h2])
            have ea : ((ins.a.toNat : Nat) : Int) = ins.a := Int.toNat_of_nonneg a0
            have eb : ((ins.b.toNat : Nat) : Int) = ins.b := Int.toNat_of_nonneg b0
            cases hbt : bt p cs f ins.a.toNat i sp (pc :: vis) with
            | none => simp [hbt] at h
            | some y =>
              obtain ⟨v1, r1⟩ := y
              obtain ⟨ka, visBa, hla, hrepa, hsa⟩ := sim hp hh hex f ins.a.toNat i sp (pc :: vis)
                (visB.set pc true) vb v1 r1 hi (by omega) hsp hvl1 hrep1 hexi hbt
              simp only [ea] at hsa
              cases r1 with
              | some r =>
                simp only [hbt, Option.some.injEq, Prod.mk.injEq] at h
                obtain ⟨rfl, rfl⟩ := h
                refine ⟨ka + 1, visBa, hla, hrepa, fun g todo =>
                  ⟨fun hn => (by cases hn), fun r' hr' => ?_⟩⟩
                cases hr'
                obtain ⟨sp', taken, hs, hcn⟩ := (hsa g (⟨ins.b, 0, 0⟩ :: todo)).2 r rfl
                refine ⟨sp', taken, ?_, hcn⟩
                rw [show g + (ka + 1) + 1 = (g + ka + 1) + 1 from by omega,
                  search_split hb hop2 ha hbb]
                exact hs
              | none =>
                simp only [hbt] at h
                obtain ⟨kb, visBb, hlb, hrepb, hsb⟩ := sim hp hh hex f ins.b.toNat i sp v1 visBa vb
                  v' res hi (by omega) hsp hla hrepa hexi h
                simp only [eb] at hsb
                refine ⟨kb + 1 + ka + 1, visBb, hlb, hrepb, fun g todo =>
                  ⟨fun hn => ?_, fun r hr => ?_⟩⟩
                · rw [show g + (kb + 1 + ka + 1) + 1 = ((g + kb + 1) + ka + 1) + 1 from by omega,
                    search_split hb hop2 ha hbb,
                    (hsa (g + kb + 1) (⟨ins.b, 0, 0⟩ :: todo)).1 rfl]
                  exact (hsb g todo).1 hn
                · obtain ⟨sp', taken, hs, hcn⟩ := (hsb g todo).2 r hr
                  refine ⟨sp', taken, ?_, hcn⟩
                  rw [show g + (kb + 1 + ka + 1) + 1 = ((g + kb + 1) + ka + 1) + 1 from by omega,
                    search_split hb hop2 ha hbb,
                    (hsa (g + kb + 1) (⟨ins.b, 0, 0⟩ :: todo)).1 rfl]
                  exact hs
          · by_cases h3 : ins.op = 3
            · simp only [if_neg h0, if_neg h1, if_neg h2, if_pos h3] at h
              have hop3 : rd t (prog + 3 * (pc : Int)) = some 3 := by simp [hop, h3]
              obtain ⟨s0, s1, b0, b1⟩ := i3 (by simp [h3])
              have eb : ((ins.b.toNat : Nat) : Int) = ins.b := Int.toNat_of_nonneg b0
              obtain ⟨was, hwas⟩ := rd_some (t := sp) (k := ins.a) s0 (by omega)
              obtain ⟨kb, visBb, hlb, hrepb, hsb⟩ := sim hp hh hex f ins.b.toNat i
                (sp.set ins.a.toNat (i : Int)) (pc :: vis) (visB.set pc true) vb v' res hi
                (by omega) (by simp [hsp]) hvl1 hrep1 hexi h
              simp only [eb] at hsb
              refine ⟨kb + 1 + 1, visBb, hlb, hrepb, fun g todo => ⟨fun hn => ?_, fun r hr => ?_⟩⟩
              · rw [show g + (kb + 1 + 1) + 1 = ((g + 1) + kb + 1) + 1 from by omega,
                  search_save hb hop3 ha hbb hwas s0 (by omega),
                  (hsb (g + 1) (⟨-1, ins.a, was⟩ :: todo)).1 hn,
                  search_restore s0 (by simp; omega), set_set_back _ hwas]
              · obtain ⟨sp', taken, hs, hcn⟩ := (hsb (g + 1) (⟨-1, ins.a, was⟩ :: todo)).2 r hr
                refine ⟨sp', taken, ?_, hcn⟩
                rw [show g + (kb + 1 + 1) + 1 = ((g + 1) + kb + 1) + 1 from by omega,
                  search_save hb hop3 ha hbb hwas s0 (by omega)]
                exact hs
            · simp only [if_neg h0, if_neg h1, if_neg h2, if_neg h3, Option.some.injEq,
                Prod.mk.injEq] at h
              obtain ⟨rfl, rfl⟩ := h
              refine ⟨0, visB.set pc true, hvl1, hrep1, fun g todo =>
                ⟨fun _ => ?_, fun r hr => by cases hr⟩⟩
              rw [Nat.add_zero]
              exact search_other hb hop (by omega) (by omega) (by omega) (by omega)

/--
**The walk gives what the matcher that backtracks settles on**: for a
table that holds a program, and a backward pass that is exact at every
position of the text, if the matcher finishes the match from the
instruction the table says the program starts at, the walk gives the
matcher's slots.
-/
theorem walk_spec (hp : ProgWf t slots p.length prog) (hh : Holds t prog p)
    (hex : ∀ i, i ≤ cs.length → ∃ v, here i = some (some v) ∧ ExactAt p cs i (viable v))
    {e f : Nat} {v : List Nat} {r : List Int} (he : rd t hEntry = some (e : Int))
    (hel : e < p.length)
    (h : bt p cs f e 0 (List.replicate slots 0) [] = some (v, some r)) :
    walk t cs.length here viable = some r := by
  obtain ⟨v0, hv1, hv2⟩ := hex 0 (by omega)
  obtain ⟨k, visB, _, _, hsim⟩ := sim hp hh hex f e 0 (List.replicate slots 0) []
    (List.replicate p.length false) (viable v0) v (some r) (by omega) hel (by simp) (by simp)
    (rep_replicate _) hv2 h
  obtain ⟨sp', taken, hs, hc⟩ := (hsim 0 []).2 r rfl
  have hstep := walk_step (here := here) hp hh (i := 0) (pc := e) hel (by simp) hv1 hv2 hs
  have hneg : ¬ ((slots : Int) < 0 ∨ ((p.length : Nat) : Int) < 0) := by omega
  simp only [walk, hp.slots_eq, hp.instrs_eq, hp.prog_eq, he, if_neg hneg, Int.toNat_natCast]
  rw [show cs.length + 1 = cs.length - 0 + 1 from by omega, hstep]
  exact hc

end Walk

/-! ### The two readers -/

/-- The trace of the backward pass through the automaton is exact: at
every position the state recorded lists exactly the tests that take the
position's character and that the match can be finished after. -/
def TraceExact (t : List Int) (p : List Instr) (cs : List Nat) (tr : List Int) : Prop :=
  ∀ i, i ≤ cs.length → ∃ live, hereDfa t tr i = some (some live) ∧
    ExactAt p cs i (fun pc => some (live.contains pc))

/-- The sets of the backward pass without an automaton are exact. -/
def SetsExact (t : List Int) (p : List Instr) (cs : List Nat) (ci : Int)
    (sets : List (List Nat)) : Prop :=
  ∀ i, i ≤ cs.length → ExactAt p cs i (viableSim t ci sets i)

theorem entry_lt {t : List Int} {slots instrs e : Nat} {prog : Int}
    (hp : ProgWf t slots instrs prog) (he : rd t hEntry = some (e : Int)) : e < instrs := by
  obtain ⟨e', h1, _, h3⟩ := hp.entry
  rw [he] at h1
  simp only [Option.some.injEq] at h1
  omega

/--
**Through a table with an automaton, the groups are where the matcher that
backtracks puts them**, given a trace of the backward pass that is exact:
for a table that holds the program of an expression, and a text the
matcher finishes a match of, `regexCaptureSpans` of the trace gives the
matcher's slots.
-/
theorem spansDfa_spec {t : List Int} {slots : Nat} {prog : Int} {p : List Instr} {cs : List Nat}
    (hp : ProgWf t slots p.length prog) (hh : Holds t prog p) {tr : List Int}
    (htr : trace t cs = some tr) (hlen : tr.length = cs.length + 1)
    (hex : TraceExact t p cs tr) {e f : Nat} {v : List Nat} {r : List Int}
    (he : rd t hEntry = some (e : Int))
    (h : bt p cs f e 0 (List.replicate slots 0) [] = some (v, some r)) :
    spansDfa t cs = some r := by
  simp only [spansDfa, htr, Option.bind_some, spans]
  rw [show tr.length - 1 = cs.length from by omega]
  exact walk_spec (here := hereDfa t tr) (viable := fun live pc => some (live.contains pc)) hp hh
    hex he (entry_lt hp he) h

/--
**Through a table without an automaton, the groups are where the matcher
that backtracks puts them**, given sets of the backward pass that are
exact.
-/
theorem spansSim_spec {t : List Int} {slots : Nat} {prog : Int} {p : List Instr} {cs : List Nat}
    (hp : ProgWf t slots p.length prog) (hh : Holds t prog p) {tests ci pr bs : Int}
    {sets : List (List Nat)}
    (h9 : rd t hChars = some tests) (h10 : rd t hCharIndex = some ci)
    (h11 : rd t hPreds = some pr) (h12 : rd t hByteSets = some bs) (h0 : 0 ≤ tests)
    (hb : backFrom t cs tests ((tests + 31) / 32).toNat pr bs cs.length
      (List.replicate (cs.length + 1) (List.replicate ((tests + 31) / 32).toNat 0)) = some sets)
    (hex : SetsExact t p cs ci sets) {e f : Nat} {v : List Nat} {r : List Int}
    (he : rd t hEntry = some (e : Int))
    (h : bt p cs f e 0 (List.replicate slots 0) [] = some (v, some r)) :
    spansSim t cs = some r := by
  have hc := charsFrom_eq (cs := cs) (cs.length + 1) 0 (List.replicate cs.length 0) (by simp)
    (by omega) (by omega) (by intro j hj; omega)
  simp only [spansSim, hc, Option.bind_some, spansOf, h9, h10, h11, h12,
    if_neg (show ¬ tests < 0 by omega), hb]
  exact walk_spec (here := fun i => some (some i)) (viable := viableSim t ci sets) hp hh
    (fun i hi => ⟨i, rfl, hex i hi⟩) he (entry_lt hp he) h

/-- What `specSpans` gives is an answer of the matcher. -/
theorem specSpans_bt {r : CRe} {slots : Nat} {cs : List Nat} {res : List Int}
    (h : specSpans r slots cs = some res) :
    ∃ v, bt (compile r).2 cs (btFuel (compile r).2 cs) (compile r).1 0 (List.replicate slots 0) []
      = some (v, some res) := by
  unfold specSpans at h
  cases hb : bt (compile r).2 cs (btFuel (compile r).2 cs) (compile r).1 0
      (List.replicate slots 0) [] with
  | none => simp [hb] at h
  | some y =>
    obtain ⟨v, r'⟩ := y
    simp only [hb] at h
    exact ⟨v, by rw [h]⟩

/-! ### A test of the backward pass -/

/-- What the backward pass of a table leaves for a text: for a position
and an instruction, whether the instruction's test can be taken there. A
position the trace has no state for (one below 0) has no test that can
be. -/
def oracleOf (t : List Int) (cs : List Nat) : Option (Nat → Int → Option Bool) :=
  match rd t hSimulated with
  | none => none
  | some sim =>
    if sim = 0 then
      (trace t cs).map fun tr i pc =>
        match hereDfa t tr i with
        | none => none
        | some none => some false
        | some (some live) => some (live.contains pc)
    else
      match rd t hChars, rd t hCharIndex, rd t hPreds, rd t hByteSets with
      | some tests, some ci, some pr, some bs =>
        (backFrom t cs tests ((tests + 31) / 32).toNat pr bs cs.length
          (List.replicate (cs.length + 1) (List.replicate ((tests + 31) / 32).toNat 0))).map
          fun sets i pc => viableSim t ci sets i pc
      | _, _, _, _ => none

/-- Whether the backward pass of a table is exact for a program and a
text (`ExactAt` at every position, as a test): of each test of the
program at each position, it says that the test can be taken exactly when
the test takes the position's character and the matcher finishes the
match from where the test goes on to. -/
def exactB (t : List Int) (p : List Instr) (cs : List Nat) : Bool :=
  match oracleOf t cs with
  | none => false
  | some o =>
    (List.range (cs.length + 1)).all fun i =>
      (List.range p.length).all fun pc =>
        match p[pc]? with
        | none => false
        | some ins =>
          ins.op != 1 ||
            o i (pc : Int) == some
              (match cs[i]? with
               | none => false
               | some c =>
                 decide (ins.lo ≤ c ∧ c ≤ ins.hi) &&
                   (match bt p cs (btFuel p cs) ins.a.toNat (i + 1) [] [] with
                    | some (_, some _) => true
                    | _ => false))

end HobbesCore.Capture
