/-
A match by a regular expression (`lib/hobbes/lang/pat/regex.C`).

A pattern written in single quotes is a regular expression, and a text
matches it if the whole text is in its language. The compiler makes an
automaton of the expressions in a column: every expression becomes states
joined by characters and by nothing, the states are closed over the joins by
nothing, and sets of them become the states of the automaton the match
runs.

This file is not that construction. It has what a regular expression means
(`Matches`), a second way to decide it that is short enough to prove right
(`accepts`, by derivatives), and the proof (`accepts_iff`). The comparison
with the compiler holds the automaton it makes to that: on expressions made
at random, the row a compiled match takes for a text has to be the first
row whose expression `accepts` it.
-/
namespace HobbesCore.Regex

/-- A regular expression as `regex.C` has it once read: nothing (`REps`), a
character in a range (`RCharRange`), repetition (`RStar`), either of two
(`REither`), one then another (`RSeq`). `x+` is read as `x` then `x*`, `x?`
as `x` or nothing, and `.` and `[...]` as ranges. `none` matches no text:
no expression is read as it, and it is here for `deriv`. -/
inductive Re where
  | none
  | eps
  | range (lo hi : Nat)
  | star (r : Re)
  | alt (a b : Re)
  | seq (a b : Re)
  deriving Repr, DecidableEq

/-- **What an expression means**: the texts it matches. -/
inductive Matches : Re → List Nat → Prop where
  | eps : Matches .eps []
  | range {lo hi c : Nat} : lo ≤ c → c ≤ hi → Matches (.range lo hi) [c]
  | starNil {r : Re} : Matches (.star r) []
  | starCons {r : Re} {s t : List Nat} :
      Matches r s → Matches (.star r) t → Matches (.star r) (s ++ t)
  | altL {a b : Re} {s : List Nat} : Matches a s → Matches (.alt a b) s
  | altR {a b : Re} {s : List Nat} : Matches b s → Matches (.alt a b) s
  | seq {a b : Re} {s t : List Nat} : Matches a s → Matches b t → Matches (.seq a b) (s ++ t)

/-- Whether an expression matches the empty text. -/
def nullable : Re → Bool
  | .none => false
  | .eps => true
  | .range _ _ => false
  | .star _ => true
  | .alt a b => nullable a || nullable b
  | .seq a b => nullable a && nullable b

/-- What is left of an expression after the character `c`: it matches a
text exactly when the expression matches `c` and then that text. -/
def deriv (c : Nat) : Re → Re
  | .none => .none
  | .eps => .none
  | .range lo hi => if lo ≤ c ∧ c ≤ hi then .eps else .none
  | .star r => .seq (deriv c r) (.star r)
  | .alt a b => .alt (deriv c a) (deriv c b)
  | .seq a b => if nullable a then .alt (.seq (deriv c a) b) (deriv c b) else .seq (deriv c a) b

/-- Whether an expression matches a text, a character at a time. -/
def accepts : Re → List Nat → Bool
  | r, [] => nullable r
  | r, c :: cs => accepts (deriv c r) cs

theorem nullable_iff : ∀ (r : Re), nullable r = true ↔ Matches r []
  | .none => by
    constructor
    · intro h; cases h
    · intro h; cases h
  | .eps => ⟨fun _ => .eps, fun _ => rfl⟩
  | .range lo hi => by
    constructor
    · intro h; cases h
    · intro h; cases h
  | .star r => ⟨fun _ => .starNil, fun _ => rfl⟩
  | .alt a b => by
    simp only [nullable, Bool.or_eq_true, nullable_iff a, nullable_iff b]
    constructor
    · rintro (h | h)
      · exact .altL h
      · exact .altR h
    · intro h
      cases h with
      | altL h => exact Or.inl h
      | altR h => exact Or.inr h
  | .seq a b => by
    simp only [nullable, Bool.and_eq_true, nullable_iff a, nullable_iff b]
    constructor
    · rintro ⟨h1, h2⟩
      exact Matches.seq h1 h2
    · intro h
      generalize hs : ([] : List Nat) = s at h
      cases h with
      | seq h1 h2 =>
        obtain ⟨e1, e2⟩ := List.append_eq_nil_iff.mp hs.symm
        subst e1; subst e2
        exact ⟨h1, h2⟩

/-- A text that a repetition matches and that starts with `c` is a text
the repeated expression matches, starting with `c`, and then a text the
repetition matches. -/
theorem star_cons_inv {r : Re} {c : Nat} {s : List Nat} (h : Matches (.star r) (c :: s)) :
    ∃ s1 s2, s = s1 ++ s2 ∧ Matches r (c :: s1) ∧ Matches (.star r) s2 := by
  generalize hx : c :: s = x at h
  generalize hre : Re.star r = re at h
  induction h with
  | eps => cases hre
  | range _ _ => cases hre
  | altL _ _ => cases hre
  | altR _ _ => cases hre
  | seq _ _ _ _ => cases hre
  | starNil => cases hx
  | @starCons r' s1 t1 h1 h2 _ ih2 =>
    cases hre
    cases s1 with
    | nil => exact ih2 hx rfl
    | cons d s1 =>
      simp only [List.cons_append, List.cons.injEq] at hx
      obtain ⟨rfl, rfl⟩ := hx
      exact ⟨s1, t1, rfl, h1, h2⟩

/-- **What is left after a character matches what follows the character.** -/
theorem deriv_iff (c : Nat) : ∀ (r : Re) (s : List Nat),
    Matches (deriv c r) s ↔ Matches r (c :: s)
  | .none, s => by
    constructor
    · intro h; cases h
    · intro h; cases h
  | .eps, s => by
    constructor
    · intro h; cases h
    · intro h; cases h
  | .range lo hi, s => by
    simp only [deriv]
    constructor
    · intro h
      split at h
      · rename_i hc
        cases h
        exact .range hc.1 hc.2
      · cases h
    · intro h
      cases h with
      | range h1 h2 =>
        rw [if_pos ⟨h1, h2⟩]
        exact .eps
  | .star r, s => by
    simp only [deriv]
    constructor
    · intro h
      cases h with
      | seq h1 h2 =>
        exact Matches.starCons ((deriv_iff c r _).mp h1) h2
    · intro h
      obtain ⟨s1, s2, rfl, h1, h2⟩ := star_cons_inv h
      exact Matches.seq ((deriv_iff c r _).mpr h1) h2
  | .alt a b, s => by
    simp only [deriv]
    constructor
    · intro h
      cases h with
      | altL h => exact .altL ((deriv_iff c a s).mp h)
      | altR h => exact .altR ((deriv_iff c b s).mp h)
    · intro h
      cases h with
      | altL h => exact .altL ((deriv_iff c a s).mpr h)
      | altR h => exact .altR ((deriv_iff c b s).mpr h)
  | .seq a b, s => by
    simp only [deriv]
    constructor
    · intro h
      split at h
      · rename_i hn
        cases h with
        | altL h =>
          cases h with
          | seq h1 h2 => exact Matches.seq ((deriv_iff c a _).mp h1) h2
        | altR h =>
          have := Matches.seq ((nullable_iff a).mp hn) ((deriv_iff c b s).mp h)
          simpa using this
      · cases h with
        | seq h1 h2 => exact Matches.seq ((deriv_iff c a _).mp h1) h2
    · intro h
      generalize hx : c :: s = x at h
      cases h with
      | seq h1 h2 =>
        rename_i s1 t1
        cases s1 with
        | nil =>
          simp only [List.nil_append] at hx
          subst hx
          rw [if_pos ((nullable_iff a).mpr h1)]
          exact .altR ((deriv_iff c b s).mpr h2)
        | cons d s1 =>
          simp only [List.cons_append, List.cons.injEq] at hx
          obtain ⟨rfl, rfl⟩ := hx
          have hd := Matches.seq ((deriv_iff c a s1).mpr h1) h2
          split
          · exact .altL hd
          · exact hd

/-- **`accepts` decides what an expression means.** -/
theorem accepts_iff : ∀ (s : List Nat) (r : Re), accepts r s = true ↔ Matches r s
  | [], r => nullable_iff r
  | c :: cs, r => by
    simp only [accepts]
    rw [accepts_iff cs (deriv c r), deriv_iff]

/-- The row a match on a column of expressions takes for a text: the first
whose expression matches it. -/
def firstRow : List Re → List Nat → Option Nat
  | [], _ => Option.none
  | r :: rs, s => if accepts r s then some 0 else (firstRow rs s).map (· + 1)

/-- `x+` and `x?` as they are read. -/
def plus (r : Re) : Re := .seq r (.star r)
def opt (r : Re) : Re := .alt r .eps

/-- One or more: a text the expression matches, and then any number
more. -/
theorem plus_iff (r : Re) (s : List Nat) :
    Matches (plus r) s ↔ ∃ a b, s = a ++ b ∧ Matches r a ∧ Matches (.star r) b := by
  constructor
  · intro h
    cases h with
    | seq h1 h2 => exact ⟨_, _, rfl, h1, h2⟩
  · rintro ⟨a, b, rfl, h1, h2⟩
    exact Matches.seq h1 h2

/-- A text a repetition matches and then another is a text it matches. -/
theorem star_append {r : Re} {a b : List Nat} (h1 : Matches (.star r) a)
    (h2 : Matches (.star r) b) : Matches (.star r) (a ++ b) := by
  generalize hq : Re.star r = q at h1
  induction h1 with
  | eps => cases hq
  | range _ _ => cases hq
  | altL _ _ => cases hq
  | altR _ _ => cases hq
  | seq _ _ _ _ => cases hq
  | starNil => cases hq; simpa using h2
  | @starCons r' s t g1 _ _ ih2 =>
    cases hq
    rw [List.append_assoc]
    exact Matches.starCons g1 (ih2 rfl)

/-- A repetition that can match nothing each time round is still the
repetition: `(a*)*` matches what `a*` does. (An automaton made carelessly
of the first matched only the empty text; see the closure over joins by
nothing in `regex.C`.) -/
theorem star_star (r : Re) (s : List Nat) : Matches (.star (.star r)) s ↔ Matches (.star r) s := by
  constructor
  · intro h
    generalize hre : Re.star (Re.star r) = re at h
    induction h with
    | eps => cases hre
    | range _ _ => cases hre
    | altL _ _ => cases hre
    | altR _ _ => cases hre
    | seq _ _ _ _ => cases hre
    | starNil => exact .starNil
    | @starCons r' s1 t1 h1 _ _ ih2 =>
      cases hre
      exact star_append h1 (ih2 rfl)
  · intro h
    have := Matches.starCons h (Matches.starNil (r := .star r))
    simpa using this

end HobbesCore.Regex
