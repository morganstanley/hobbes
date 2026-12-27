/-
What a match on text compares (`makeCharArrayState` in
`lib/hobbes/lang/pat/dfa.C`, `packCArrLong` in `boot/patterns.hob`).

A text is not compared with a pattern character by character. It is loaded
eight characters at a time, each load padded with zeros past the end of the
text, for as many loads as the longest pattern in the column needs, and
each load is compared with the pattern's. This file says when that is the
same as comparing the texts: when the lengths are compared too, as they are
now, and not otherwise.

A character is a number here, and a load the list of its eight characters:
a `long` holds eight characters exactly, so nothing is lost in packing them.
-/
import HobbesCore.Match

namespace HobbesCore.TextMatch

/-- `packCArrLong(cs, i)`: the eight characters of a text from `i`, with a
zero for each that is past its end. -/
def chunk (cs : List Nat) (i : Nat) : List Nat :=
  (List.range 8).map fun k => (cs[i + k]?).getD 0

/-- The loads made of a text where the longest pattern needs `n` of them. -/
def chunks (cs : List Nat) (n : Nat) : List (List Nat) :=
  (List.range n).map fun j => chunk cs (8 * j)

/-- What the compiled match compares: the lengths, and the loads. -/
def sameText (n : Nat) (v p : List Nat) : Bool :=
  v.length == p.length && chunks v n == chunks p n

/-- What it compared before the length was one of the columns. -/
def sameLoads (n : Nat) (v p : List Nat) : Bool := chunks v n == chunks p n

theorem chunk_at (cs : List Nat) (i k : Nat) (hk : k < 8) :
    (chunk cs i)[k]? = some ((cs[i + k]?).getD 0) := by
  simp [chunk, List.getElem?_map, List.getElem?_range hk]

theorem chunks_at (cs : List Nat) (n j : Nat) (hj : j < n) :
    (chunks cs n)[j]? = some (chunk cs (8 * j)) := by
  simp [chunks, List.getElem?_map, List.getElem?_range hj]

/-- Texts with the same loads have the same character wherever the loads reach. -/
theorem char_of_loads {n : Nat} {v p : List Nat} (h : chunks v n = chunks p n) (j : Nat)
    (hj : j < 8 * n) : (v[j]?).getD 0 = (p[j]?).getD 0 := by
  have hq : j / 8 < n := by omega
  have hr : j % 8 < 8 := Nat.mod_lt _ (by decide)
  have h1 := congrArg (fun l => l[j / 8]?) h
  simp only [chunks_at _ _ _ hq, Option.some.injEq] at h1
  have h2 := congrArg (fun l => l[j % 8]?) h1
  simp only [chunk_at _ _ _ hr, Option.some.injEq] at h2
  have e : 8 * (j / 8) + j % 8 = j := Nat.div_add_mod j 8
  rw [e] at h2
  exact h2

/-- **Comparing the lengths and the loads is comparing the texts**, where
the loads reach the end of the pattern. -/
theorem sameText_iff (n : Nat) (v p : List Nat) (hp : p.length ≤ 8 * n) :
    sameText n v p = true ↔ v = p := by
  constructor
  · intro h
    simp only [sameText, Bool.and_eq_true, beq_iff_eq] at h
    obtain ⟨hl, hc⟩ := h
    apply List.ext_getElem hl
    intro j h1 h2
    have := char_of_loads hc j (by omega)
    simpa [List.getElem?_eq_getElem h1, List.getElem?_eq_getElem h2] using this
  · intro h
    subst h
    simp [sameText]

/-- **The loads alone are not enough.** A text that goes on from the
pattern with a zero character has the pattern's loads. -/
theorem sameLoads_not_enough :
    sameLoads 1 [97, 98, 0] [97, 98] = true ∧ ([97, 98, 0] : List Nat) ≠ [97, 98] := by
  decide

/-- Nor do they see anything past the longest pattern: here eight characters
that the pattern's one load reaches, and one more. -/
theorem sameLoads_stop :
    sameLoads 1 [97, 98, 0, 0, 0, 0, 0, 0, 122] [97, 98] = true := by
  decide

/-! ## A load reads inside the text

`packCArrLong` reads with `element`, which makes no check, and is allowed
under `option Safe` all the same, so that a match on text is. That is sound
if it reads inside the array whatever it is given, and this is the argument:
its arithmetic is on machine `long`s, which wrap, and its index may be any
`long` at all. -/

/-- A `long` after arithmetic: the result wraps into 64 bits. -/
def wrap (x : Int) : Int := (x + 9223372036854775808) % 18446744073709551616 - 9223372036854775808

/-- The `k`th character of the load of `cs` from `i`, as `packCArrLong`
computes it: nothing is read where `i` is below zero; `sd`, the size less
`i`, says how many characters are read otherwise; and a read outside the
array is `none`, the fault the function must not have. -/
def loadChar (cs : List Nat) (i : Int) (k : Nat) : Option Nat :=
  let sd := wrap (cs.length - i)
  if i < 0 then some 0
  else if (k : Int) < sd then
    (if 0 ≤ wrap (i + k) then cs[(wrap (i + k)).toNat]? else none)
  else some 0

/-- **A load reads inside the text**, whatever `long` it is told to start
from, and is the load `chunk` describes where that is not below zero. -/
theorem loadChar_inside (cs : List Nat) (i : Int) (k : Nat) (hk : k < 8)
    (hn : (cs.length : Int) < 9223372036854775808)
    (hi : -9223372036854775808 ≤ i ∧ i < 9223372036854775808) :
    loadChar cs i k = some (if i < 0 then 0 else (cs[i.toNat + k]?).getD 0) := by
  unfold loadChar
  by_cases h0 : i < 0
  · simp [h0]
  · simp only [h0, if_false]
    have e1 : wrap (cs.length - i) = cs.length - i := by unfold wrap; omega
    rw [e1]
    by_cases hs : (k : Int) < cs.length - i
    · have e2 : wrap (i + k) = i + k := by unfold wrap; omega
      have e3 : (i + (k : Int)).toNat = i.toNat + k := by omega
      have hlt : i.toNat + k < cs.length := by omega
      rw [if_pos hs, e2, if_pos (by omega), e3, List.getElem?_eq_getElem hlt]
      rfl
    · have hge : cs.length ≤ i.toNat + k := by omega
      rw [if_neg hs, List.getElem?_eq_none hge]
      rfl

/-- The guard on `i` is needed: without it a text of two characters read
from `-1` has three characters left by the count, and the first of them is
read from before the array. -/
theorem guard_needed :
    (0 : Int) < wrap ((2 : Int) - (-1)) ∧ wrap ((-1 : Int) + (0 : Nat)) < 0 := by decide

/-! ## The columns a text pattern becomes

`makeCharArrayState` does not switch on a text. It replaces the column of
texts by a column for the length and a column for each load, with a constant
in each where the row had a text and `_` in each where it had `_`, and goes
on with a table of constants, which `Match.run` compiles. This part proves
that the table it goes on with means what the table meant. -/

open HobbesCore.Match

/-- The characters of a text value: an array of constants. -/
def valChars : Vals → Option (List Nat)
  | .nil => some []
  | .cons (.lit n) vs => (valChars vs).map (n :: ·)
  | .cons _ _ => none

/-- The characters of a text pattern. -/
def patChars : Pats → Option (List Nat)
  | .nil => some []
  | .cons (.lit n) ps => (patChars ps).map (n :: ·)
  | .cons _ _ => none

/-- `packLong`: eight characters as one number. -/
def pack (cs : List Nat) : Nat := cs.foldr (fun c acc => c + 256 * acc) 0

/-- The constants a text is tested by: its length, and its loads. -/
def textCols (cs : List Nat) (n : Nat) : List Nat := cs.length :: (chunks cs n).map pack

/-- The patterns a pattern in a column of texts becomes (`sarrayPatterns`,
`arrayAnyMatches`). -/
def textPats (n : Nat) : Pat → Option (List Pat)
  | .any => some (List.replicate (n + 1) .any)
  | .arr ps => (patChars ps).map fun cs => (textCols cs n).map .lit
  | _ => none

/-- The values the text in the column is replaced by. -/
def textVals (n : Nat) : Val → Option (List Val)
  | .arr vs => (valChars vs).map fun cs => (textCols cs n).map .lit
  | _ => none

/-- Every character is one a `char` can be. -/
def Small (cs : List Nat) : Prop := ∀ x ∈ cs, x < 256

theorem nat_beq (x y : Nat) : (x == y) = decide (x = y) := by
  by_cases h : x = y <;> simp [h]

theorem matches_chars : ∀ (ps : Pats) (vs : Vals) (p v : List Nat),
    patChars ps = some p → valChars vs = some v → Pats.matches ps vs = decide (p = v)
  | .nil, .nil, p, v, hp, hv => by
    simp only [patChars, valChars, Option.some.injEq] at hp hv
    subst hp; subst hv
    simp [Pats.matches]
  | .nil, .cons w ws, p, v, hp, hv => by
    simp only [patChars, Option.some.injEq] at hp
    subst hp
    cases w <;> simp only [valChars, Option.map_eq_some_iff, reduceCtorEq] at hv
    obtain ⟨v', _, rfl⟩ := hv
    simp [Pats.matches]
  | .cons q qs, .nil, p, v, hp, hv => by
    simp only [valChars, Option.some.injEq] at hv
    subst hv
    cases q <;> simp only [patChars, Option.map_eq_some_iff, reduceCtorEq] at hp
    obtain ⟨p', _, rfl⟩ := hp
    simp [Pats.matches]
  | .cons q qs, .cons w ws, p, v, hp, hv => by
    cases q <;> simp only [patChars, Option.map_eq_some_iff, reduceCtorEq] at hp
    cases w <;> simp only [valChars, Option.map_eq_some_iff, reduceCtorEq] at hv
    obtain ⟨p', hp', rfl⟩ := hp
    obtain ⟨v', hv', rfl⟩ := hv
    simp [Pats.matches, Pat.matches, matches_chars qs ws p' v' hp' hv', nat_beq]

theorem matchesAll_lits : ∀ (a b : List Nat),
    matchesAll (a.map .lit) (b.map .lit) = decide (a = b)
  | [], [] => by simp [matchesAll]
  | [], _ :: _ => by simp [matchesAll]
  | _ :: _, [] => by simp [matchesAll]
  | x :: a, y :: b => by simp [matchesAll, Pat.matches, matchesAll_lits a b, nat_beq]

theorem pack_inj : ∀ (a b : List Nat), a.length = b.length → Small a → Small b →
    pack a = pack b → a = b
  | [], [], _, _, _, _ => rfl
  | [], _ :: _, h, _, _, _ => by simp at h
  | _ :: _, [], h, _, _, _ => by simp at h
  | x :: a, y :: b, h, ha, hb, he => by
    simp only [List.length_cons, Nat.add_right_cancel_iff] at h
    have hx : x < 256 := ha x (by simp)
    have hy : y < 256 := hb y (by simp)
    simp only [pack, List.foldr_cons] at he
    have e1 : x = y := by omega
    have e2 : pack a = pack b := by simp only [pack]; omega
    rw [e1, pack_inj a b h (fun z hz => ha z (by simp [hz])) (fun z hz => hb z (by simp [hz])) e2]

theorem chunk_small (cs : List Nat) (i : Nat) (h : Small cs) : Small (chunk cs i) := by
  intro x hx
  simp only [chunk, List.mem_map, List.mem_range] at hx
  obtain ⟨k, _, rfl⟩ := hx
  cases hc : cs[i + k]? with
  | none => simp
  | some y => exact h y (List.mem_of_getElem? hc)

theorem chunk_length (cs : List Nat) (i : Nat) : (chunk cs i).length = 8 := by
  simp [chunk]

/-- The constants are the same exactly when the texts are, where the loads
reach the end of the pattern. -/
theorem textCols_eq (n : Nat) (p v : List Nat) (hp : Small p) (hv : Small v)
    (hl : p.length ≤ 8 * n) : textCols p n = textCols v n ↔ p = v := by
  constructor
  · intro h
    simp only [textCols, List.cons.injEq] at h
    obtain ⟨h1, h2⟩ := h
    have hc : chunks v n = chunks p n := by
      simp only [chunks, List.map_map] at h2 ⊢
      apply List.map_congr_left
      intro j hj
      have := List.map_inj_left.mp h2 j hj
      simp only [Function.comp] at this
      exact (pack_inj _ _ (by simp [chunk_length]) (chunk_small p _ hp) (chunk_small v _ hv)
        this).symm
    have := (sameText_iff n v p hl).mp (by simp [sameText, h1, hc])
    exact this.symm
  · intro h; rw [h]

/-- **The constants a text pattern becomes match the constants the text
becomes exactly when the pattern matches the text.** -/
theorem text_matches (n : Nat) (ps : Pats) (vs : Vals) (p v : List Nat)
    (hp : patChars ps = some p) (hv : valChars vs = some v) (sp : Small p) (sv : Small v)
    (hl : p.length ≤ 8 * n) :
    matchesAll ((textCols p n).map .lit) ((textCols v n).map .lit) =
      (Pat.arr ps).matches (.arr vs) := by
  rw [matchesAll_lits]
  simp only [Pat.matches, matches_chars ps vs p v hp hv]
  by_cases h : p = v
  · simp [h]
  · have : ¬ textCols p n = textCols v n := fun e => h ((textCols_eq n p v sp sv hl).mp e)
    simp [h, this]

/-- A pattern a column of texts can have: `_`, or a text of characters, no
longer than the loads reach. -/
def TextPat (n : Nat) (p : Pat) : Prop :=
  p = .any ∨ ∃ ps cs, p = .arr ps ∧ patChars ps = some cs ∧ Small cs ∧ cs.length ≤ 8 * n

/-- The row a row becomes where the text in column `c` is replaced by its
length and its `n` loads. -/
def textRow (c n : Nat) (r : Row) : Option Row :=
  match r.pats[c]? with
  | some p => (textPats n p).map fun tp => r.sub (tp ++ dropAt c r.pats)
  | none => none

theorem textCols_length (cs : List Nat) (n : Nat) : (textCols cs n).length = n + 1 := by
  simp [textCols, chunks]

theorem textRow_keeps (g : Nat → Bool) (c n : Nat) (vs : List Val) (ws : Vals) (v : List Nat)
    (r : Row) (p : Pat) (hv : vs[c]? = some (.arr ws)) (hc : valChars ws = some v)
    (sv : Small v) (hp : r.pats[c]? = some p) (ht : TextPat n p) :
    Keeps g (textRow c n) vs ((textCols v n).map .lit ++ dropAt c vs) r := by
  unfold Keeps textRow
  rw [hp]
  rcases ht with rfl | ⟨ps, cs, rfl, hcs, scs, hl⟩
  · simp only [textPats, Option.map_some]
    refine ⟨?_, rfl⟩
    rw [fires_sub, fires_eq, matchesAll_append _ _ _ _ (by simp [textCols_length]),
      matchesAll_replicate _ _ (by simp [textCols_length]),
      matchesAll_dropAt r.pats vs c .any (.arr ws) hp hv]
    simp [Pat.matches]
  · simp only [textPats, hcs, Option.map_some]
    refine ⟨?_, rfl⟩
    rw [fires_sub, fires_eq, matchesAll_append _ _ _ _ (by simp [textCols_length]),
      text_matches n ps ws cs v hcs hc scs sv hl,
      matchesAll_dropAt r.pats vs c (.arr ps) (.arr ws) hp hv]

/-- **The table a column of texts leaves means what the table meant**: with
the text replaced by its length and loads, and each row's pattern by the
constants for them, the first row that matches is the same row. -/
theorem text_table (g : Nat → Bool) (c n : Nat) (rows : List Row) (vs : List Val) (ws : Vals)
    (v : List Nat) (hv : vs[c]? = some (.arr ws)) (hc : valChars ws = some v) (sv : Small v)
    (hrows : ∀ r ∈ rows, ∃ p, r.pats[c]? = some p ∧ TextPat n p) :
    firstMatch g (rows.filterMap (textRow c n)) ((textCols v n).map .lit ++ dropAt c vs) =
      firstMatch g rows vs := by
  apply firstMatch_filterMap
  intro r hr
  obtain ⟨p, hp, ht⟩ := hrows r hr
  exact textRow_keeps g c n vs ws v r p hv hc sv hp ht

theorem textPats_length (n : Nat) (p : Pat) (tp : List Pat) (h : textPats n p = some tp) :
    tp.length = n + 1 := by
  cases p <;> simp only [textPats, Option.some.injEq, Option.map_eq_some_iff, reduceCtorEq] at h
  · subst h; simp
  · obtain ⟨cs, _, rfl⟩ := h
    simp [textCols_length]

/-- **A match on text, compiled, takes the first row that matches**: the
tests `Match.run` makes of the table of lengths and loads choose the row
the texts do. -/
theorem text_compiled (g : Nat → Bool) (c n : Nat) (rows : List Row) (vs : List Val) (ws : Vals)
    (v : List Nat) (hv : vs[c]? = some (.arr ws)) (hc : valChars ws = some v) (sv : Small v)
    (hrows : ∀ r ∈ rows, ∃ p, r.pats[c]? = some p ∧ TextPat n p)
    (hrect : Rect vs.length rows) :
    compiled g (rows.filterMap (textRow c n)) ((textCols v n).map .lit ++ dropAt c vs) =
      firstMatch g rows vs := by
  have hcl : c < vs.length := (List.getElem?_eq_some_iff.mp hv).1
  have hd := dropAt_length c vs hcl
  rw [compiled_eq_firstMatch, text_table g c n rows vs ws v hv hc sv hrows]
  intro r' hr'
  obtain ⟨r, hr, hf⟩ := List.mem_filterMap.mp hr'
  have hlen : r.pats.length = vs.length := hrect r hr
  unfold textRow at hf
  cases hp : r.pats[c]? with
  | none => rw [hp] at hf; cases hf
  | some p =>
    rw [hp] at hf
    simp only [Option.map_eq_some_iff] at hf
    obtain ⟨tp, htp, rfl⟩ := hf
    have h1 := textPats_length n p tp htp
    have h2 := dropAt_length c r.pats (by omega)
    simp only [Row.sub, List.length_append, List.length_map, textCols_length]
    omega

end HobbesCore.TextMatch
