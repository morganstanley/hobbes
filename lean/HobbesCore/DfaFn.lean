/-
The function `regex.C` compiles an automaton to.

Once the subset construction has made a deterministic automaton of a
column of regular expressions and its equal states are merged, the
automaton is a table: for each state the ranges of characters that lead
anywhere, each with the state it leads to, and what the state accepts.
`makeDFAFunc` makes a function `F(cs, i, e, s)` of it that says what the
state reached from `s` by the characters of `cs` from `i` up to `e`
accepts, or -1 where a character leads nowhere. It makes the function in
one of two ways.

* As an expression (`makeExprDFAFunc`): a switch on the state, and in each
  state a test of each range in turn (`transitionAsRangeChecks`), or, where
  the ranges are short, a switch on the character
  (`transitionAsCharSwitch`). A test of a range is written in one of four
  ways by where the range lies (`charInRange`).
* As a call of the prelude's `runRegexDFA` on the table itself
  (`makeInterpDFAFunc`), for an automaton too large to compile as an
  expression. It looks through a state's ranges in order and stops at the
  first that begins past the character (`nextRegexDFAState`).

`run` is what the automaton does with a text. `exprFn` and `interpFn` are
the two functions, with a read of the text outside it, or of the table
outside it, as `none`. `exprFn_run` and `interpFn_run` say that each gives
what the automaton does and reads nothing outside: the first for any
table, the second for a table whose ranges are in order and apart and
whose states are all in it (`Table.Wf`), which is what its early stop and
its unchecked reads of the table need.

Not here: that the table the compiler makes is the subset construction of
`RegexNfa.lean` renumbered, and that it is `Table.Wf`.
-/
namespace HobbesCore.DfaFn

/-- A state: the ranges of characters that lead anywhere, each with the
state it leads to, and what the state accepts (-1 for nothing). -/
structure St where
  trans : List ((Nat × Nat) × Nat)
  acc : Int

abbrev Table := List St

/-- Where a character leads: the state of the first range that holds it. -/
def look : List ((Nat × Nat) × Nat) → Nat → Option Nat
  | [], _ => none
  | ((lo, hi), t) :: r, c => if lo ≤ c ∧ c ≤ hi then some t else look r c

/-- What the automaton does with a text from a state. -/
def run (d : Table) : Nat → List Nat → Int
  | s, [] =>
    match d[s]? with
    | some st => st.acc
    | none => -1
  | s, c :: cs =>
    match d[s]? with
    | none => -1
    | some st =>
      match look st.trans c with
      | none => -1
      | some t => run d t cs

/-! ### As an expression -/

/-- `charInRange`: the test of a range, written by where the range lies. -/
def inRange (lo hi c : Nat) : Bool :=
  if lo = 0 ∧ hi = 255 then true
  else if lo = 0 then decide (c ≤ hi)
  else if lo = hi then decide (c = lo)
  else decide (lo ≤ c) && decide (c ≤ hi)

/-- `transitionAsRangeChecks`: each range tested in turn. -/
def rangeChecks : List ((Nat × Nat) × Nat) → Nat → Option Nat
  | [], _ => none
  | ((lo, hi), t) :: r, c => if inRange lo hi c then some t else rangeChecks r c

/-- The characters of a range. -/
def span (lo hi : Nat) : List Nat := (List.range (hi + 1 - lo)).map (lo + ·)

/-- The characters the ranges hold (`range_map::keys`). -/
def keys (tr : List ((Nat × Nat) × Nat)) : List Nat := tr.flatMap fun r => span r.1.1 r.1.2

/-- `transitionAsCharSwitch`: a switch with a case for each character the
ranges hold, each going where the table says the character leads. -/
def charSwitch (tr : List ((Nat × Nat) × Nat)) (c : Nat) : Option Nat :=
  if c ∈ keys tr then look tr c else none

/-- How many characters the ranges hold between them. -/
def spanSum : List ((Nat × Nat) × Nat) → Nat
  | [] => 0
  | ((lo, hi), _) :: r => (1 + hi - lo) + spanSum r

/-- `transitionMapping`: one range of every character needs no test;
ranges of two characters or fewer on average are a switch; others are
tested in turn. -/
def dispatch (tr : List ((Nat × Nat) × Nat)) (c : Nat) : Option Nat :=
  match tr with
  | [] => none
  | [((0, 255), t)] => some t
  | _ => if spanSum tr ≤ 2 * tr.length then charSwitch tr c else rangeChecks tr c

/-- `makeExprDFAFunc`: the function as an expression, for so many calls of
itself. A state the switch has no case for gives -1. `none` for a read
outside the text, or where the calls run out. -/
def exprFn (d : Table) (cs : List Nat) (e : Nat) : Nat → Nat → Nat → Option Int
  | 0, _, _ => none
  | f + 1, i, s =>
    match d[s]? with
    | none => some (-1)
    | some st =>
      if i = e then some st.acc
      else
        match cs[i]? with
        | none => none
        | some c =>
          match dispatch st.trans c with
          | none => some (-1)
          | some t => exprFn d cs e f (i + 1) t

/-! ### As a call on the table -/

/-- `nextRegexDFAState`: the ranges looked through in order, stopping at
the first that begins past the character. -/
def scan (c : Nat) : List ((Nat × Nat) × Nat) → Option Nat
  | [] => none
  | ((lo, hi), t) :: r => if c < lo then none else if c ≤ hi then some t else scan c r

/-- `runRegexDFA`. `none` for a read outside the text or outside the table
(it reads `dfa[s]` as it is given `s`), or where the calls run out. -/
def interpFn (d : Table) (cs : List Nat) (e : Nat) : Nat → Nat → Nat → Option Int
  | 0, _, _ => none
  | f + 1, i, s =>
    match d[s]? with
    | none => none
    | some st =>
      if i = e then some st.acc
      else
        match cs[i]? with
        | none => none
        | some c =>
          match scan c st.trans with
          | none => some (-1)
          | some t => interpFn d cs e f (i + 1) t

/-! ### That they are the automaton -/

theorem inRange_iff {lo hi c : Nat} (hc : c ≤ 255) :
    inRange lo hi c = true ↔ lo ≤ c ∧ c ≤ hi := by
  unfold inRange
  split
  · rename_i h; simp; omega
  · split
    · rename_i h; simp; omega
    · split
      · rename_i h; simp; omega
      · simp

theorem rangeChecks_look {c : Nat} (hc : c ≤ 255) :
    ∀ (tr : List ((Nat × Nat) × Nat)), rangeChecks tr c = look tr c
  | [] => rfl
  | ((lo, hi), t) :: r => by
    have ih := rangeChecks_look hc r
    by_cases hin : lo ≤ c ∧ c ≤ hi
    · simp [rangeChecks, look, (inRange_iff hc).mpr hin, hin]
    · have : ¬ inRange lo hi c = true := fun e => hin ((inRange_iff hc).mp e)
      simp [rangeChecks, look, this, hin, ih]

theorem mem_span {lo hi c : Nat} : c ∈ span lo hi ↔ lo ≤ c ∧ c ≤ hi := by
  simp only [span, List.mem_map, List.mem_range]
  constructor
  · rintro ⟨k, hk, rfl⟩; omega
  · intro h; exact ⟨c - lo, by omega, by omega⟩

theorem look_some_keys {c : Nat} : ∀ (tr : List ((Nat × Nat) × Nat)),
    c ∉ keys tr → look tr c = none
  | [], _ => rfl
  | ((lo, hi), t) :: r, h => by
    have h1 : ¬ (lo ≤ c ∧ c ≤ hi) := fun e => h (by
      simp only [keys, List.flatMap_cons, List.mem_append]
      exact .inl (mem_span.mpr e))
    have h2 : c ∉ keys r := fun e => h (by
      simp only [keys, List.flatMap_cons, List.mem_append]
      exact .inr e)
    simp [look, h1, look_some_keys r h2]

theorem charSwitch_look (tr : List ((Nat × Nat) × Nat)) (c : Nat) :
    charSwitch tr c = look tr c := by
  unfold charSwitch
  split
  · rfl
  · rename_i h; exact (look_some_keys tr h).symm

/-- **The tests the expression makes in a state lead where the table
says**, whichever way they are written. -/
theorem dispatch_look {c : Nat} (hc : c ≤ 255) (tr : List ((Nat × Nat) × Nat)) :
    dispatch tr c = look tr c := by
  unfold dispatch
  split
  · rfl
  · simp [look, hc]
  · split
    · exact charSwitch_look tr c
    · exact rangeChecks_look hc tr

theorem slice_cons : ∀ (cs : List Nat) (i e c : Nat), cs[i]? = some c → i < e →
    (cs.drop i).take (e - i) = c :: (cs.drop (i + 1)).take (e - (i + 1))
  | [], i, e, c, h, _ => by simp at h
  | x :: xs, 0, e, c, h, he => by
    cases e with
    | zero => omega
    | succ e => simp at h; simp [h]
  | x :: xs, i + 1, e, c, h, he => by
    cases e with
    | zero => omega
    | succ e =>
      have h' : xs[i]? = some c := by simpa using h
      have := slice_cons xs i e c h' (by omega)
      simpa [Nat.succ_sub_succ] using this

theorem getElem?_of_lt {cs : List Nat} {i : Nat} (h : i < cs.length) : ∃ c, cs[i]? = some c ∧ c ∈ cs :=
  ⟨cs[i], List.getElem?_eq_getElem h, List.getElem_mem h⟩

/--
**The function as an expression gives what the automaton does with the
text from `i` up to `e`, and reads nothing outside the text**, given calls
enough for the characters there are.
-/
theorem exprFn_run {d : Table} {cs : List Nat} {e : Nat}
    (hcs : ∀ c, c ∈ cs → c ≤ 255) (he : e ≤ cs.length) :
    ∀ (f i s : Nat), i ≤ e → e - i < f →
      exprFn d cs e f i s = some (run d s ((cs.drop i).take (e - i)))
  | 0, _, _, _, h => by omega
  | f + 1, i, s, hi, hf => by
    unfold exprFn
    cases hs : d[s]? with
    | none =>
      cases hsl : (cs.drop i).take (e - i) <;> simp [run, hs]
    | some st =>
      by_cases hie : i = e
      · subst hie
        simp [run, hs]
      · obtain ⟨c, hc, hcm⟩ := getElem?_of_lt (cs := cs) (i := i) (by omega)
        have hsl := slice_cons cs i e c hc (by omega)
        simp only [hie, if_false, hc, hsl, run, hs, dispatch_look (hcs c hcm) st.trans]
        cases hl : look st.trans c with
        | none => rfl
        | some t => exact exprFn_run hcs he f (i + 1) t (by omega) (by omega)

/-- Ranges in order and apart, none before `lb`. -/
def Chain : Nat → List ((Nat × Nat) × Nat) → Prop
  | _, [] => True
  | lb, ((lo, hi), _) :: r => lb ≤ lo ∧ lo ≤ hi ∧ Chain (hi + 1) r

theorem look_none_of_lt {c : Nat} : ∀ (tr : List ((Nat × Nat) × Nat)) (lb : Nat),
    Chain lb tr → c < lb → look tr c = none
  | [], _, _, _ => rfl
  | ((lo, hi), t) :: r, lb, h, hc => by
    have ih := look_none_of_lt (c := c) r (hi + 1) h.2.2 (by have := h.1; have := h.2.1; omega)
    have : ¬ (lo ≤ c ∧ c ≤ hi) := by have := h.1; omega
    simp [look, this, ih]

/-- **The look through ranges in order, with its early stop, leads where
the table says.** -/
theorem scan_look {c : Nat} : ∀ (tr : List ((Nat × Nat) × Nat)) (lb : Nat),
    Chain lb tr → scan c tr = look tr c
  | [], _, _ => rfl
  | ((lo, hi), t) :: r, lb, h => by
    by_cases h1 : c < lo
    · have h2 : ¬ (lo ≤ c ∧ c ≤ hi) := by omega
      have := look_none_of_lt (c := c) r (hi + 1) h.2.2 (by have := h.2.1; omega)
      simp [scan, look, h1, h2, this]
    · by_cases h2 : c ≤ hi
      · have : lo ≤ c ∧ c ≤ hi := by omega
        simp [scan, look, h1, h2, this]
      · have : ¬ (lo ≤ c ∧ c ≤ hi) := by omega
        simp [scan, look, h1, h2, scan_look r (hi + 1) h.2.2]

theorem look_mem {c t : Nat} : ∀ (tr : List ((Nat × Nat) × Nat)), look tr c = some t →
    ∃ r, r ∈ tr ∧ r.2 = t
  | [], h => by cases h
  | ((lo, hi), u) :: r, h => by
    simp only [look] at h
    split at h
    · cases h; exact ⟨((lo, hi), t), by simp, rfl⟩
    · obtain ⟨x, hx, e⟩ := look_mem r h
      exact ⟨x, List.mem_cons_of_mem _ hx, e⟩

/-- A table as the compiler makes one: each state's ranges in order and
apart, and every state a range leads to in the table. -/
def Table.Wf (d : Table) : Prop :=
  ∀ st, st ∈ d → Chain 0 st.trans ∧ ∀ r, r ∈ st.trans → r.2 < d.length

/--
**The function as a call on the table gives what the automaton does with
the text from `i` up to `e`, and reads nothing outside the text or the
table**, for a table that is `Wf` and a state in it.
-/
theorem interpFn_run {d : Table} {cs : List Nat} {e : Nat} (hd : d.Wf) (he : e ≤ cs.length) :
    ∀ (f i s : Nat), i ≤ e → e - i < f → s < d.length →
      interpFn d cs e f i s = some (run d s ((cs.drop i).take (e - i)))
  | 0, _, _, _, h, _ => by omega
  | f + 1, i, s, hi, hf, hs => by
    unfold interpFn
    have hs' : d[s]? = some d[s] := List.getElem?_eq_getElem hs
    have hst : d[s] ∈ d := List.getElem_mem hs
    obtain ⟨hch, hnext⟩ := hd d[s] hst
    by_cases hie : i = e
    · subst hie
      simp [run, hs']
    · obtain ⟨c, hc, _⟩ := getElem?_of_lt (cs := cs) (i := i) (by omega)
      have hsl := slice_cons cs i e c hc (by omega)
      simp only [hs', hie, if_false, hc, hsl, run, scan_look d[s].trans 0 hch]
      cases hl : look d[s].trans c with
      | none => rfl
      | some t =>
        obtain ⟨r, hr, rfl⟩ := look_mem _ hl
        exact interpFn_run hd he f (i + 1) r.2 (by omega) (by omega) (hnext r hr)

/-- So the two ways of making the function agree on such a table. -/
theorem exprFn_interpFn {d : Table} {cs : List Nat} {e f i s : Nat} (hd : d.Wf)
    (hcs : ∀ c, c ∈ cs → c ≤ 255) (he : e ≤ cs.length) (hi : i ≤ e) (hf : e - i < f)
    (hs : s < d.length) : exprFn d cs e f i s = interpFn d cs e f i s := by
  rw [exprFn_run hcs he f i s hi hf, interpFn_run hd he f i s hi hf hs]

end HobbesCore.DfaFn
