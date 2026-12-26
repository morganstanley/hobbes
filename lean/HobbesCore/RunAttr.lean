/-
The rewriting rules that carry out a substitution in a term: `Run.lean` uses
them to keep the terms of a run in the form they are written in.
-/
import Lean

/-- Rules that carry out a substitution in a term. -/
register_simp_attr unfolds
