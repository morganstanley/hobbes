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

end HobbesCore.TextMatch
