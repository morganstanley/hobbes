/-
The cutting of ranges of characters (`range_map::disjointRanges` in
`include/hobbes/util/rmap.H`).

The subset construction for a match's regular expressions asks, of a set of
states, which ranges of characters to follow. The states' joins are by
ranges that may overlap, and `disjointRanges` cuts two lists of ranges where
either has a boundary, so that every range that comes back is inside or
apart from each range that went in. It is a walk down both lists with
eleven cases for how the two ranges at the front lie.

`cut` is that walk. For lists that are in order and apart, it is proved
that what comes back is in order and apart (`cut_chain`), holds the same
characters (`cut_mem`), and has each range inside or apart from each range
that went in (`cut_fine`).

`merge` is `mergeRange`, which adds a join to the map from ranges to sets
of states that a state's joins are kept in. It is proved to change the
value over the range it is given and nowhere else (`merge_val`).
-/
namespace HobbesCore.RangeCut

/-- A range, from its first character to its last. -/
abbrev Rng := Nat × Nat

/-- `disjointRanges`, with the cases of `classifyIntersection` in its
order. -/
def cut : List Rng → List Rng → List Rng
  | [], rs => rs
  | l :: ls, [] => l :: ls
  | (a, b) :: ls, (c, d) :: rs =>
    if b < c then (a, b) :: cut ls ((c, d) :: rs)                       -- LLRR
    else if d < a then (c, d) :: cut ((a, b) :: ls) rs                  -- RRLL
    else if a = c then
      if b = d then (a, b) :: cut ls rs                                 -- EE
      else if b < d then (a, b) :: cut ls ((b + 1, d) :: rs)            -- ELR
      else (c, d) :: cut ((d + 1, b) :: ls) rs                          -- ERL
    else if b = d then
      if a < c then (a, c - 1) :: (c, d) :: cut ls rs                   -- LRE
      else (c, a - 1) :: (a, b) :: cut ls rs                            -- RLE
    else if a < c ∧ d < b then (a, c - 1) :: (c, d) :: cut ((d + 1, b) :: ls) rs   -- LRRL
    else if c < a ∧ b < d then (c, a - 1) :: (a, b) :: cut ls ((b + 1, d) :: rs)   -- RLLR
    else if c < a ∧ d < b then (c, a - 1) :: (a, d) :: cut ((d + 1, b) :: ls) rs   -- RLRL
    else (a, c - 1) :: (c, b) :: cut ls ((b + 1, d) :: rs)              -- LRLR
termination_by ls rs => ls.length + rs.length
decreasing_by all_goals simp_wf <;> omega

/-- Ranges in order and apart, none before `lb`: each has its first
character no later than its last, and starts after the one before ends. -/
def Chain (lb : Nat) : List Rng → Prop
  | [] => True
  | (a, b) :: t => lb ≤ a ∧ a ≤ b ∧ Chain (b + 1) t

/-- A character is in one of the ranges. -/
def In (x : Nat) (l : List Rng) : Prop := ∃ r, r ∈ l ∧ r.1 ≤ x ∧ x ≤ r.2

theorem Chain.weaken : ∀ {l : List Rng} {lb lb' : Nat}, lb' ≤ lb → Chain lb l → Chain lb' l
  | [], _, _, _, _ => trivial
  | (_, _) :: _, _, _, h, ⟨h1, h2, h3⟩ => ⟨Nat.le_trans h h1, h2, h3⟩

theorem Chain.mem : ∀ {l : List Rng} {lb : Nat} {r : Rng}, Chain lb l → r ∈ l → lb ≤ r.1 ∧ r.1 ≤ r.2
  | (a, b) :: t, lb, r, ⟨h1, h2, h3⟩, hr => by
    rcases List.mem_cons.mp hr with hr | hr
    · subst hr; exact ⟨h1, h2⟩
    · have := Chain.mem h3 hr
      exact ⟨by omega, this.2⟩

/-- **What comes back is in order and apart.** -/
theorem cut_chain (ls rs : List Rng) : ∀ lb, Chain lb ls → Chain lb rs → Chain lb (cut ls rs) := by
  fun_induction cut ls rs <;> intro lb hl hr
  case case1 => exact hr
  case case2 => exact hl
  all_goals
    rename_i ih
    simp only [Chain] at hl hr ⊢
    obtain ⟨h1, h2, h3⟩ := hl
    obtain ⟨g1, g2, g3⟩ := hr
    first
      | refine ⟨by omega, by omega, ih _ ?_ ?_⟩
      | refine ⟨by omega, by omega, by omega, by omega, ih _ ?_ ?_⟩
    all_goals
      first
        | exact h3
        | exact g3
        | exact Chain.weaken (by omega) h3
        | exact Chain.weaken (by omega) g3
        | exact ⟨by omega, by omega, h3⟩
        | exact ⟨by omega, by omega, g3⟩
        | exact ⟨by omega, by omega, Chain.weaken (by omega) h3⟩
        | exact ⟨by omega, by omega, Chain.weaken (by omega) g3⟩

theorem in_nil (x : Nat) : In x [] ↔ False := by simp [In]

theorem in_cons (x a b : Nat) (l : List Rng) : In x ((a, b) :: l) ↔ (a ≤ x ∧ x ≤ b) ∨ In x l := by
  simp [In]

set_option hygiene false in
/-- A list is in order and apart from somewhere, by the two facts `h3` and
`g3` about what follows the ranges at the front. -/
macro "chain_tac" : tactic => `(tactic|
  first
    | exact h3
    | exact g3
    | exact Chain.weaken (by omega) h3
    | exact Chain.weaken (by omega) g3
    | exact ⟨by omega, by omega, h3⟩
    | exact ⟨by omega, by omega, g3⟩
    | exact ⟨by omega, by omega, Chain.weaken (by omega) h3⟩
    | exact ⟨by omega, by omega, Chain.weaken (by omega) g3⟩)

/-- **What comes back holds the characters that went in, and no others.** -/
theorem cut_mem (x : Nat) (ls rs : List Rng) :
    ∀ lb, Chain lb ls → Chain lb rs → (In x (cut ls rs) ↔ In x ls ∨ In x rs) := by
  fun_induction cut ls rs <;> intro lb hl hr
  case case1 => simp [in_nil]
  case case2 => simp [in_nil]
  all_goals
    rename_i ih
    simp only [Chain] at hl hr
    obtain ⟨h1, h2, h3⟩ := hl
    obtain ⟨g1, g2, g3⟩ := hr
    have e := ih lb (by chain_tac) (by chain_tac)
    simp only [in_cons] at e ⊢
    rw [e]
    clear e ih h3 g3
    generalize In x _ = P
    generalize In x _ = Q
    by_cases hP : P <;> by_cases hQ : Q <;>
      simp only [hP, hQ, or_true, true_or, or_false, false_or] <;> omega

/-- One range is inside another or apart from it. -/
def Fine (p q : Rng) : Prop := (q.1 ≤ p.1 ∧ p.2 ≤ q.2) ∨ p.2 < q.1 ∨ q.2 < p.1

/-- Two ranges of a list in order and apart are the same range or apart. -/
theorem chain_fine : ∀ {l : List Rng} {lb : Nat} {p q : Rng}, Chain lb l → p ∈ l → q ∈ l → Fine p q
  | (a, b) :: t, lb, p, q, ⟨_, h2, h3⟩, hp, hq => by
    rcases List.mem_cons.mp hp with rfl | hp <;> rcases List.mem_cons.mp hq with rfl | hq
    · simp only [Fine]; omega
    · have := Chain.mem h3 hq
      simp only [Fine]; omega
    · have := Chain.mem h3 hp
      simp only [Fine]; omega
    · exact chain_fine h3 hp hq

theorem cut_fine_aux (ls rs : List Rng) : ∀ lb, Chain lb ls → Chain lb rs →
    ∀ p, p ∈ cut ls rs → (lb ≤ p.1 ∧ p.1 ≤ p.2) ∧ ∀ q, q ∈ ls ∨ q ∈ rs → Fine p q := by
  fun_induction cut ls rs <;> intro lb hl hr p hp
  case case1 =>
    refine ⟨Chain.mem hr hp, ?_⟩
    rintro q (hq | hq)
    · cases hq
    · exact chain_fine hr hp hq
  case case2 =>
    refine ⟨Chain.mem hl hp, ?_⟩
    rintro q (hq | hq)
    · exact chain_fine hl hp hq
    · cases hq
  all_goals
    rename_i ih
    simp only [Chain] at hl hr
    obtain ⟨h1, h2, h3⟩ := hl
    obtain ⟨g1, g2, g3⟩ := hr
    have e := by first | exact ih _ h3 (by chain_tac) | exact ih _ (by chain_tac) g3
    simp only [List.mem_cons] at hp
    repeat' (rcases hp with rfl | hp)
    all_goals
      first
        | (obtain ⟨pb, pf⟩ := e p hp
           try have f1 := pf _ (Or.inl List.mem_cons_self)
           try have f2 := pf _ (Or.inr List.mem_cons_self)
           refine ⟨by omega, ?_⟩
           intro q hq
           simp only [List.mem_cons] at hq
           rcases hq with (rfl | hq) | (rfl | hq)
           · simp only [Fine] at *; omega
           · first
               | exact pf q (Or.inl hq)
               | exact pf q (Or.inl (List.mem_cons_of_mem _ hq))
           · simp only [Fine] at *; omega
           · first
               | exact pf q (Or.inr hq)
               | exact pf q (Or.inr (List.mem_cons_of_mem _ hq)))
        | (refine ⟨by simp only []; omega, ?_⟩
           intro q hq
           simp only [List.mem_cons] at hq
           rcases hq with (rfl | hq) | (rfl | hq)
           · simp only [Fine]; omega
           · have := Chain.mem h3 hq
             simp only [Fine]; omega
           · simp only [Fine]; omega
           · have := Chain.mem g3 hq
             simp only [Fine]; omega)

/-- **Every range that comes back is inside or apart from each range that
went in.** That is what lets the subset construction follow a whole range
at once: no join's range has only a part of it. -/
theorem cut_fine {ls rs : List Rng} {lb : Nat} (hl : Chain lb ls) (hr : Chain lb rs) {p q : Rng}
    (hp : p ∈ cut ls rs) (hq : q ∈ ls ∨ q ∈ rs) : Fine p q :=
  (cut_fine_aux ls rs lb hl hr p hp).2 q hq

/-- So a range that comes back, if it has a character of a range that went
in, is all in that range. -/
theorem cut_within {ls rs : List Rng} {lb : Nat} (hl : Chain lb ls) (hr : Chain lb rs) {p q : Rng}
    (hp : p ∈ cut ls rs) (hq : q ∈ ls ∨ q ∈ rs) {x : Nat} (h1 : p.1 ≤ x ∧ x ≤ p.2)
    (h2 : q.1 ≤ x ∧ x ≤ q.2) : q.1 ≤ p.1 ∧ p.2 ≤ q.2 := by
  have := cut_fine hl hr hp hq
  simp only [Fine] at this
  omega

/-- The cut of several lists, as `usedCharRanges` folds it over the states
of a set. -/
def cutAll : List (List Rng) → List Rng
  | [] => []
  | l :: ls => cut l (cutAll ls)

theorem cutAll_chain : ∀ (ls : List (List Rng)), (∀ l, l ∈ ls → Chain 0 l) → Chain 0 (cutAll ls)
  | [], _ => trivial
  | l :: ls, h =>
    cut_chain l (cutAll ls) 0 (h l List.mem_cons_self)
      (cutAll_chain ls (fun l' hl => h l' (List.mem_cons_of_mem _ hl)))

/-- The cut of several lists holds the characters of them all. -/
theorem cutAll_mem (x : Nat) : ∀ (ls : List (List Rng)), (∀ l, l ∈ ls → Chain 0 l) →
    (In x (cutAll ls) ↔ ∃ l, l ∈ ls ∧ In x l)
  | [], _ => by simp [cutAll, in_nil]
  | l :: ls, h => by
    have hc := cutAll_chain ls (fun l' hl => h l' (List.mem_cons_of_mem _ hl))
    show In x (cut l (cutAll ls)) ↔ _
    rw [cut_mem x l (cutAll ls) 0 (h l List.mem_cons_self) hc,
      cutAll_mem x ls (fun l' hl => h l' (List.mem_cons_of_mem _ hl))]
    simp

/-- A range inside one that is inside or apart from a third is inside or
apart from the third. -/
theorem fine_trans {p m q : Rng} (hpm : m.1 ≤ p.1 ∧ p.2 ≤ m.2) (hmq : Fine m q) : Fine p q := by
  simp only [Fine] at *
  omega

/-- **Cut over several lists, every range that comes back is inside or
apart from each range of each list.** -/
theorem cutAll_fine : ∀ (ls : List (List Rng)), (∀ l, l ∈ ls → Chain 0 l) →
    ∀ p, p ∈ cutAll ls → ∀ l q, l ∈ ls → q ∈ l → Fine p q
  | [], _, _, hp, _, _, _, _ => by cases hp
  | l0 :: ls, h, p, hp, l, q, hl, hq => by
    have h0 := h l0 List.mem_cons_self
    have hs : ∀ l', l' ∈ ls → Chain 0 l' := fun l' hl' => h l' (List.mem_cons_of_mem _ hl')
    have hc := cutAll_chain ls hs
    have hp' : p ∈ cut l0 (cutAll ls) := hp
    rcases List.mem_cons.mp hl with rfl | hl
    · exact cut_fine h0 hc hp' (Or.inl hq)
    · -- apart from `q`, or sharing a character with it and so with a range of
      -- the rest's cut, which `p` is then inside
      have pb := (cut_fine_aux l0 (cutAll ls) 0 h0 hc p hp').1
      have qb := Chain.mem (hs l hl) hq
      by_cases hap : p.2 < q.1 ∨ q.2 < p.1
      · exact Or.inr hap
      · have hx : ∃ x, (p.1 ≤ x ∧ x ≤ p.2) ∧ (q.1 ≤ x ∧ x ≤ q.2) := by
          by_cases hpq : p.1 ≤ q.1
          · exact ⟨q.1, by omega, by omega⟩
          · exact ⟨p.1, by omega, by omega⟩
        obtain ⟨x, hxp, hxq⟩ := hx
        obtain ⟨m, hm, hxm⟩ := (cutAll_mem x ls hs).mpr ⟨l, hl, q, hq, hxq⟩
        exact fine_trans (cut_within h0 hc hp' (Or.inr hm) hxp hxm) (cutAll_fine ls hs m hm l q hl hq)

/-! ### A map from ranges to values

A state's joins by characters are kept in a `range_map`: ranges in order
and apart, each with the set of states a character in it leads to. A join
is added by `mergeRange`, which changes the value over one range and leaves
the rest, cutting the ranges there are where the new one begins and ends.
It is the same eleven cases. -/

/-- The value a map has for a character (`lookup`). -/
def val {V : Type} (x : Nat) : List (Rng × V) → Option V
  | [] => none
  | ((a, b), v) :: t => if a ≤ x ∧ x ≤ b then some v else val x t

/-- `mergeRange`: apply `f` to the value over the range `(c, d)`, starting
from `dflt` where the map has no value. -/
def merge {V : Type} (f : V → V) (dflt : V) : Rng → List (Rng × V) → List (Rng × V)
  | rr, [] => [(rr, f dflt)]
  | (c, d), ((a, b), v) :: t =>
    if b < c then ((a, b), v) :: merge f dflt (c, d) t                              -- LLRR
    else if d < a then ((c, d), f dflt) :: ((a, b), v) :: t                         -- RRLL
    else if a = c then
      if b = d then ((a, b), f v) :: t                                              -- EE
      else if b < d then ((a, b), f v) :: merge f dflt (b + 1, d) t                 -- ELR
      else ((c, d), f v) :: ((d + 1, b), v) :: t                                    -- ERL
    else if b = d then
      if a < c then ((a, c - 1), v) :: ((c, d), f v) :: t                           -- LRE
      else ((c, a - 1), f dflt) :: ((a, b), f v) :: t                               -- RLE
    else if a < c ∧ d < b then ((a, c - 1), v) :: ((c, d), f v) :: ((d + 1, b), v) :: t        -- LRRL
    else if c < a ∧ b < d then ((c, a - 1), f dflt) :: ((a, b), f v) :: merge f dflt (b + 1, d) t  -- RLLR
    else if c < a ∧ d < b then ((c, a - 1), f dflt) :: ((a, d), f v) :: ((d + 1, b), v) :: t   -- RLRL
    else ((a, c - 1), v) :: ((c, b), f v) :: merge f dflt (b + 1, d) t              -- LRLR

/-- The ranges of a map. -/
def keys {V : Type} (m : List (Rng × V)) : List Rng := m.map (·.1)

theorem val_none {V : Type} {x : Nat} : ∀ {m : List (Rng × V)} {lb : Nat},
    Chain lb (keys m) → x < lb → val x m = none
  | [], _, _, _ => rfl
  | ((a, b), v) :: t, lb, ⟨h1, h2, h3⟩, hx => by
    simp only [val]
    rw [if_neg (by omega)]
    exact val_none h3 (by omega)

/-- **A map stays in order and apart** when a range is merged into it. -/
theorem merge_chain {V : Type} (f : V → V) (dflt : V) (rr : Rng) (m : List (Rng × V)) :
    ∀ lb, lb ≤ rr.1 → rr.1 ≤ rr.2 → Chain lb (keys m) → Chain lb (keys (merge f dflt rr m)) := by
  fun_induction merge f dflt rr m <;> intro lb hc hcd hm
  case case1 => exact ⟨hc, hcd, trivial⟩
  all_goals
    simp only [keys, List.map_cons, Chain] at hm ⊢
    obtain ⟨h1, h2, h3⟩ := hm
    simp only [] at hc hcd
    first
      | exact ⟨by omega, by omega, h3⟩
      | exact ⟨by omega, by omega, by omega, by omega, h3⟩
      | exact ⟨by omega, by omega, by omega, by omega, by omega, by omega, h3⟩
      | (rename_i ih; exact ⟨by omega, by omega, ih _ (by simp only []; omega) (by simp only []; omega) h3⟩)
      | (rename_i ih
         exact ⟨by omega, by omega, by omega, by omega,
           ih _ (by simp only []; omega) (by simp only []; omega) h3⟩)

/-- **What merging a range does to the value at a character**: in the
range, `f` of the value there was (of `dflt` if there was none); out of it,
the value there was. -/
theorem merge_val {V : Type} (f : V → V) (dflt : V) (x : Nat) (rr : Rng) (m : List (Rng × V)) :
    ∀ lb, rr.1 ≤ rr.2 → Chain lb (keys m) →
      val x (merge f dflt rr m) =
        if rr.1 ≤ x ∧ x ≤ rr.2 then some (f ((val x m).getD dflt)) else val x m := by
  fun_induction merge f dflt rr m <;> intro lb hcd hm
  case case1 => simp [val]
  all_goals
    simp only [keys, List.map_cons, Chain] at hm
    obtain ⟨h1, h2, h3⟩ := hm
    simp only [] at hcd
    have nt := fun (hx : x < _) => val_none (x := x) h3 hx
    first
      | (rename_i ih
         have e := ih _ (by simp only []; omega) h3
         simp only [] at e
         simp only [val]
         rw [e])
      | simp only [val]
    repeat' split
    all_goals
      first
        | rfl
        | omega
        | (rw [nt (by omega)]; rfl)
        | (simp only [Option.getD]; rfl)

/-- `lookupRangeSubset`: the value of the one range of the map that both
ends of `p` are in, if there is one. -/
def lookupR {V : Type} (p : Rng) : List (Rng × V) → Option V
  | [] => none
  | ((a, b), v) :: t =>
    if a ≤ p.1 ∧ p.1 ≤ b then (if a ≤ p.2 ∧ p.2 ≤ b then some v else none)
    else if a ≤ p.2 ∧ p.2 ≤ b then none
    else lookupR p t

/-- **Following a cut range is following any character of it.** For a
range inside or apart from each range of a map, which a range `cut` gives
is, what the map has for the whole range is what it has for each character
in it. -/
theorem lookupR_val {V : Type} {p : Rng} {x : Nat} (h1 : p.1 ≤ x) (h2 : x ≤ p.2) :
    ∀ (m : List (Rng × V)), (∀ q, q ∈ keys m → Fine p q) → lookupR p m = val x m
  | [], _ => rfl
  | ((a, b), v) :: t, h => by
    have hf := h (a, b) (by simp [keys])
    have ht := lookupR_val h1 h2 t (fun q hq => h q (by simp only [keys, List.map_cons]; exact List.mem_cons_of_mem _ hq))
    simp only [Fine] at hf
    simp only [lookupR, val]
    repeat' split
    all_goals first | rfl | omega | exact ht

end HobbesCore.RangeCut
