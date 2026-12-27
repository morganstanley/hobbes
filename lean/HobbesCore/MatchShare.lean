/-
The sharing of a state between equal tables (`tableCfgStates` in
`lib/hobbes/lang/pat/dfa.C`, and `operator==` on `PatternRow` in
`pattern.C`).

`Match.lean` runs a table of patterns against the values in its columns. The
compiler does not keep values in columns: every pattern has a name, which
says where in the matched value it reads, and the state made for a table
reads the values its patterns are named for. The state is kept, and used
again for any table equal to it. So two tables that are called equal must
choose the same row whatever the matched value is.

This file says when they do. Tables whose rows have equal patterns, each
pattern that tests anything named for the same value, choose the same row
(`same_firstMatch`). Tables whose rows merely have equal patterns need not
(`old_not_enough`), which is the fault the comparison with the compiler
found in the first matches it made.
-/
import HobbesCore.Match

namespace HobbesCore.MatchShare

open HobbesCore.Match (Val Pat)

/-- A pattern with its name: the place in the matched value that it is
tested against. -/
structure Named where
  name : Nat
  pat : Pat

/-- A row of a table as the compiler has it (`PatternRow`). -/
structure NRow where
  pats : List Named
  guard : Option Nat
  result : Nat

/-- Whether a row is the case to take, where `env` gives the value at each
place and `g` says which guards hold. -/
def NRow.fires (g : Nat → Bool) (env : Nat → Val) (r : NRow) : Bool :=
  r.pats.all (fun p => p.pat.matches (env p.name)) &&
    (match r.guard with
     | none => true
     | some i => g i)

/-- What a table means: the result of the first row that fires. A state
made for the table computes this of the matched value. -/
def firstMatch (g : Nat → Bool) (env : Nat → Val) : List NRow → Option Nat
  | [] => none
  | r :: rs => if r.fires g env then some r.result else firstMatch g env rs

/-- Two patterns in the same column of two rows are the same to
`operator==`: they are equal, and if they test anything they are named for
the same value. (`_` tests nothing, and its name is not looked at.) -/
def samePat (x y : Named) : Prop := x.pat = y.pat ∧ (x.pat ≠ .any → x.name = y.name)

def samePats : List Named → List Named → Prop
  | [], [] => True
  | x :: xs, y :: ys => samePat x y ∧ samePats xs ys
  | _, _ => False

/-- `operator==` on two rows: the same guard, the same result, and the same
pattern in every column. -/
def Same (a b : NRow) : Prop :=
  a.guard = b.guard ∧ a.result = b.result ∧ samePats a.pats b.pats

/-- The tables are equal: the key under which a state is kept. -/
def SameTable : List NRow → List NRow → Prop
  | [], [] => True
  | a :: as, b :: bs => Same a b ∧ SameTable as bs
  | _, _ => False

theorem samePats_all (env : Nat → Val) : ∀ (xs ys : List Named), samePats xs ys →
    xs.all (fun p => p.pat.matches (env p.name)) = ys.all (fun p => p.pat.matches (env p.name))
  | [], [], _ => rfl
  | x :: xs, y :: ys, h => by
    obtain ⟨⟨hp, hn⟩, ht⟩ := h
    have e : x.pat.matches (env x.name) = y.pat.matches (env y.name) := by
      by_cases ha : x.pat = .any
      · rw [← hp, ha]; simp [Pat.matches]
      · rw [← hp, hn ha]
    simp only [List.all_cons, e, samePats_all env xs ys ht]
  | [], _ :: _, h => h.elim
  | _ :: _, [], h => h.elim

/-- Equal rows are taken for the same matched values. -/
theorem same_fires (g : Nat → Bool) (env : Nat → Val) (a b : NRow) (h : Same a b) :
    a.fires g env = b.fires g env := by
  obtain ⟨hg, _, hp⟩ := h
  simp only [NRow.fires, samePats_all env _ _ hp, hg]

/-- **Equal tables choose the same row**, whatever the matched value is: a
state made for one computes what the other means, and can be used for
it. -/
theorem same_firstMatch (g : Nat → Bool) (env : Nat → Val) :
    ∀ (t t' : List NRow), SameTable t t' → firstMatch g env t = firstMatch g env t'
  | [], [], _ => rfl
  | a :: as, b :: bs, h => by
    obtain ⟨hs, ht⟩ := h
    simp only [firstMatch, same_fires g env a b hs, hs.2.1, same_firstMatch g env as bs ht]
  | [], _ :: _, h => h.elim
  | _ :: _, [], h => h.elim

/-- **A state kept for a table is right for every table it is found
under.** `state` is whatever was compiled for `t`; if it computes what `t`
means, it computes what an equal table means. -/
theorem reuse (g : Nat → Bool) (state : (Nat → Val) → Option Nat) (t t' : List NRow)
    (hst : ∀ env, state env = firstMatch g env t) (h : SameTable t t') :
    ∀ env, state env = firstMatch g env t' :=
  fun env => (hst env).trans (same_firstMatch g env t t' h)

/-- `operator==` as it was: the same guard and result and equal patterns,
whichever values the patterns are named for. -/
def SameOld (a b : NRow) : Prop :=
  a.guard = b.guard ∧ a.result = b.result ∧ a.pats.map (·.pat) = b.pats.map (·.pat)

/-- **Equal patterns are not enough.** A table that tests the value at one
place for 2 and a table that tests the value at another have rows that were
equal, and where the first value is 3 and the second 2 they choose
differently: a state made for the first, used for the second, tests the
wrong value. -/
theorem old_not_enough :
    let a : NRow := { pats := [⟨1, .lit 2⟩], guard := none, result := 0 }
    let b : NRow := { pats := [⟨2, .lit 2⟩], guard := none, result := 0 }
    let env : Nat → Val := fun n => if n = 1 then .lit 3 else .lit 2
    SameOld a b ∧ firstMatch (fun _ => true) env [a] ≠ firstMatch (fun _ => true) env [b] := by
  refine ⟨⟨rfl, rfl, rfl⟩, ?_⟩
  simp [firstMatch, NRow.fires, Pat.matches]

end HobbesCore.MatchShare
