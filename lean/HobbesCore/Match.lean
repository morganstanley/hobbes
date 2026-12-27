/-
A match, and the tests it is compiled to (`lib/hobbes/lang/pat/dfa.C`).

A match is a table: a row of patterns for each case, one pattern for each
value matched, with perhaps a guard, and what the case gives. What it means
is `firstMatch`: the first row whose patterns all match and whose guard
holds. The compiler does not test row by row. It picks a column, tests the
value there once, and goes on with a smaller table made of the rows that
test could not rule out (`makeSplitState`, `makeRecordState`), until the
first row left has nothing more to test. `run` is that, and
`run_eq_firstMatch` says the two agree.
-/
namespace HobbesCore.Match

mutual
/-- A value matched: a number (any primitive value), a variant's
constructor with its value, a record's fields (a tuple is a record), or an
array's elements. -/
inductive Val where
  | lit (n : Nat)
  | con (c : Nat) (v : Val)
  | recd (fs : Vals)
  | arr (xs : Vals)
inductive Vals where
  | nil
  | cons (v : Val) (vs : Vals)
end

mutual
/-- A pattern: `_` or a name (`MatchAny`), a constant (`MatchLiteral`), a
constructor (`MatchVariant`), a record (`MatchRecord`), or an array of a
length, with a pattern for each element (`MatchArray`). -/
inductive Pat where
  | any
  | lit (n : Nat)
  | con (c : Nat) (p : Pat)
  | recd (fs : Pats)
  | arr (xs : Pats)
inductive Pats where
  | nil
  | cons (p : Pat) (ps : Pats)
end

def Vals.toList : Vals → List Val
  | .nil => []
  | .cons v vs => v :: vs.toList

def Pats.toList : Pats → List Pat
  | .nil => []
  | .cons p ps => p :: ps.toList

mutual
/-- Whether a value is what a pattern describes. -/
def Pat.matches : Pat → Val → Bool
  | .any, _ => true
  | .lit n, .lit m => n == m
  | .con c p, .con d v => c == d && p.matches v
  | .recd ps, .recd vs => Pats.matches ps vs
  | .arr ps, .arr vs => Pats.matches ps vs
  | _, _ => false
def Pats.matches : Pats → Vals → Bool
  | .nil, .nil => true
  | .cons p ps, .cons v vs => p.matches v && Pats.matches ps vs
  | _, _ => false
end

/-- Whether each value is what the pattern in its column describes. -/
def matchesAll : List Pat → List Val → Bool
  | [], [] => true
  | p :: ps, v :: vs => p.matches v && matchesAll ps vs
  | _, _ => false

/-- A row of a match (`PatternRow`): the guard is the number of a condition,
which holds or not for the values matched. -/
structure Row where
  pats : List Pat
  guard : Option Nat
  result : Nat

/-- Whether a row is the case to take, given which guards hold. -/
def Row.fires (g : Nat → Bool) (r : Row) (vs : List Val) : Bool :=
  matchesAll r.pats vs &&
    (match r.guard with
     | none => true
     | some i => g i)

/-- **What a match means**: the result of the first row that fires. -/
def firstMatch (g : Nat → Bool) : List Row → List Val → Option Nat
  | [], _ => none
  | r :: rs, vs => if r.fires g vs then some r.result else firstMatch g rs vs

/-! ## The tests a match is compiled to -/

/-- A list without the entry at `c` (`copyRowWithoutColumn`). -/
def dropAt : Nat → List α → List α
  | _, [] => []
  | 0, _ :: xs => xs
  | c + 1, x :: xs => x :: dropAt c xs

/-- A row with other patterns. -/
def Row.sub (r : Row) (ps : List Pat) : Row := { r with pats := ps }

/-- The row a row becomes where column `c` was found to be the constant
`m` (`makeLitSplitRow`, `makeLSAnyRow`): the column is done with. A row
that wants another value there is not in the table that follows. -/
def litRow (c m : Nat) (r : Row) : Option Row :=
  match r.pats[c]? with
  | some (.lit n) => if n = m then some (r.sub (dropAt c r.pats)) else none
  | some .any => some (r.sub (dropAt c r.pats))
  | _ => none

/-- The row a row becomes where column `c` was found to be something no row
tests for: the default of a switch, which only the rows that take anything
there reach. -/
def anyRow (c : Nat) (r : Row) : Option Row :=
  match r.pats[c]? with
  | some .any => some (r.sub (dropAt c r.pats))
  | _ => none

/-- The row a row becomes where column `c` was found to be made with the
constructor `d` (`makeVariantSplitRow`, `makeVSAnyRow`): the column is
replaced by one for the constructor's value. -/
def conRow (c d : Nat) (r : Row) : Option Row :=
  match r.pats[c]? with
  | some (.con e p) => if e = d then some (r.sub (p :: dropAt c r.pats)) else none
  | some .any => some (r.sub (.any :: dropAt c r.pats))
  | _ => none

/-- The row a row becomes where the record in column `c` is taken apart
into its `k` fields (`makeRecordState`): the column is replaced by one for
each field. -/
def recRow (c k : Nat) (r : Row) : Option Row :=
  match r.pats[c]? with
  | some (.recd fs) =>
    if fs.toList.length = k then some (r.sub (fs.toList ++ dropAt c r.pats)) else none
  | some .any => some (r.sub (List.replicate k .any ++ dropAt c r.pats))
  | _ => none

/-- The row a row becomes where the array in column `c` was found to have
`k` elements (`makeASplitRow`, `makeASAnyRow`): the column is replaced by
one for each element. A row that wants an array of another length there is
not in the table that follows. -/
def arrRow (c k : Nat) (r : Row) : Option Row :=
  match r.pats[c]? with
  | some (.arr fs) =>
    if fs.toList.length = k then some (r.sub (fs.toList ++ dropAt c r.pats)) else none
  | some .any => some (r.sub (List.replicate k .any ++ dropAt c r.pats))
  | _ => none

/-- Whether some row has in column `c` a pattern that `q` holds of: whether
a switch has a jump for a value. -/
def tests (c : Nat) (q : Pat → Bool) (rows : List Row) : Bool :=
  rows.any (fun r =>
    match r.pats[c]? with
    | some p => q p
    | none => false)

def isLit (m : Nat) : Pat → Bool
  | .lit n => n == m
  | _ => false

def isCon (d : Nat) : Pat → Bool
  | .con e _ => e == d
  | _ => false

def isArr (k : Nat) : Pat → Bool
  | .arr fs => fs.toList.length == k
  | _ => false

/-- One state of the compiled match: the test of column `c`, and the table
and the values that the state it jumps to goes on with. -/
def step (c : Nat) (rows : List Row) (vs : List Val) : Option (List Row × List Val) :=
  match vs[c]? with
  | none => none
  | some (.lit m) =>
    if tests c (isLit m) rows then some (rows.filterMap (litRow c m), dropAt c vs)
    else some (rows.filterMap (anyRow c), dropAt c vs)
  | some (.con d x) =>
    if tests c (isCon d) rows then some (rows.filterMap (conRow c d), x :: dropAt c vs)
    else some (rows.filterMap (anyRow c), dropAt c vs)
  | some (.recd ws) =>
    some (rows.filterMap (recRow c ws.toList.length), ws.toList ++ dropAt c vs)
  | some (.arr ws) =>
    if tests c (isArr ws.toList.length) rows then
      some (rows.filterMap (arrRow c ws.toList.length), ws.toList ++ dropAt c vs)
    else some (rows.filterMap (anyRow c), dropAt c vs)

/-- **The compiled match**, run on some values (`makeColPivotDFAState`).
`choose` picks the column of the first row to test next
(`choosePivotColumn`), or none if the first row has nothing left to test:
then its guard is tried, if it has one, and the match is its result or goes
on with the rows after it. `none` is a match that no row takes. -/
def run (choose : List Pat → Option Nat) (g : Nat → Bool) :
    Nat → List Row → List Val → Option Nat
  | 0, _, _ => none
  | _ + 1, [], _ => none
  | fuel + 1, r0 :: rs, vs =>
    match choose r0.pats with
    | none =>
      match r0.guard with
      | none => some r0.result
      | some i => if g i then some r0.result else run choose g fuel rs vs
    | some c =>
      match step c (r0 :: rs) vs with
      | none => none
      | some (rows', vs') => run choose g fuel rows' vs'

/-! ## Sizes, for the number of states a run goes through -/

mutual
def Pat.size : Pat → Nat
  | .any => 0
  | .lit _ => 1
  | .con _ p => 1 + p.size
  | .recd fs => 1 + Pats.size fs
  | .arr fs => 1 + Pats.size fs
def Pats.size : Pats → Nat
  | .nil => 0
  | .cons p ps => p.size + Pats.size ps
end

def sizeL : List Pat → Nat
  | [] => 0
  | p :: ps => p.size + sizeL ps

/-- What is left to test in a table, and a row. -/
def measure : List Row → Nat
  | [] => 0
  | r :: rs => sizeL r.pats + 1 + measure rs

/-! ## Lists of patterns against lists of values -/

theorem matchesAll_length : ∀ (ps : List Pat) (vs : List Val),
    matchesAll ps vs = true → ps.length = vs.length
  | [], [], _ => rfl
  | [], _ :: _, h => by simp [matchesAll] at h
  | _ :: _, [], h => by simp [matchesAll] at h
  | p :: ps, v :: vs, h => by
    simp only [matchesAll, Bool.and_eq_true] at h
    simp [matchesAll_length ps vs h.2]

/-- A column can be looked at on its own: the patterns match the values
exactly when the one in column `c` does and the rest do. -/
theorem matchesAll_dropAt : ∀ (ps : List Pat) (vs : List Val) (c : Nat) (p : Pat) (v : Val),
    ps[c]? = some p → vs[c]? = some v →
    matchesAll ps vs = (p.matches v && matchesAll (dropAt c ps) (dropAt c vs))
  | [], _, _, _, _, hp, _ => by simp at hp
  | _ :: _, [], _, _, _, _, hv => by simp at hv
  | q :: ps, w :: vs, 0, p, v, hp, hv => by
    simp only [List.getElem?_cons_zero, Option.some.injEq] at hp hv
    subst hp; subst hv
    simp [matchesAll, dropAt]
  | q :: ps, w :: vs, c + 1, p, v, hp, hv => by
    simp only [List.getElem?_cons_succ] at hp hv
    simp only [matchesAll, dropAt, matchesAll_dropAt ps vs c p v hp hv]
    cases q.matches w <;> cases p.matches v <;> simp

theorem matchesAll_append : ∀ (a : List Pat) (x : List Val) (b : List Pat) (y : List Val),
    a.length = x.length → matchesAll (a ++ b) (x ++ y) = (matchesAll a x && matchesAll b y)
  | [], [], _, _, _ => by simp [matchesAll]
  | [], _ :: _, _, _, h => by simp at h
  | _ :: _, [], _, _, h => by simp at h
  | p :: a, v :: x, b, y, h => by
    simp only [List.length_cons, Nat.add_right_cancel_iff] at h
    simp [matchesAll, matchesAll_append a x b y h, Bool.and_assoc]

theorem matchesAll_replicate : ∀ (k : Nat) (xs : List Val), xs.length = k →
    matchesAll (List.replicate k .any) xs = true
  | 0, [], _ => rfl
  | 0, _ :: _, h => by simp at h
  | _ + 1, [], h => by simp at h
  | k + 1, _ :: xs, h => by
    simp only [List.length_cons, Nat.add_right_cancel_iff] at h
    simp [List.replicate_succ, matchesAll, Pat.matches, matchesAll_replicate k xs h]

theorem matchesAll_any : ∀ (ps : List Pat) (vs : List Val), (∀ p ∈ ps, p = .any) →
    ps.length = vs.length → matchesAll ps vs = true
  | [], [], _, _ => rfl
  | [], _ :: _, _, h => by simp at h
  | _ :: _, [], _, h => by simp at h
  | p :: ps, v :: vs, ha, h => by
    simp only [List.length_cons, Nat.add_right_cancel_iff] at h
    have hp : p = .any := ha p (by simp)
    subst hp
    simp [matchesAll, Pat.matches,
      matchesAll_any ps vs (fun q hq => ha q (by simp [hq])) h]

theorem pats_matches_toList : ∀ (fs : Pats) (ws : Vals),
    Pats.matches fs ws = matchesAll fs.toList ws.toList
  | .nil, .nil => by simp [Pats.matches, Pats.toList, Vals.toList, matchesAll]
  | .nil, .cons _ _ => by simp [Pats.matches, Pats.toList, Vals.toList, matchesAll]
  | .cons _ _, .nil => by simp [Pats.matches, Pats.toList, Vals.toList, matchesAll]
  | .cons p ps, .cons v vs => by
    simp [Pats.matches, Pats.toList, Vals.toList, matchesAll, pats_matches_toList ps vs]

theorem dropAt_length : ∀ (c : Nat) (xs : List α), c < xs.length →
    (dropAt c xs).length + 1 = xs.length
  | _, [], h => by simp at h
  | 0, _ :: _, _ => by simp [dropAt]
  | c + 1, _ :: xs, h => by
    simp only [List.length_cons, Nat.add_lt_add_iff_right] at h
    simp [dropAt, dropAt_length c xs h]

theorem sizeL_dropAt : ∀ (ps : List Pat) (c : Nat) (p : Pat), ps[c]? = some p →
    sizeL (dropAt c ps) + p.size = sizeL ps
  | [], _, _, h => by simp at h
  | q :: ps, 0, p, h => by
    simp only [List.getElem?_cons_zero, Option.some.injEq] at h
    subst h
    simp [dropAt, sizeL, Nat.add_comm]
  | q :: ps, c + 1, p, h => by
    simp only [List.getElem?_cons_succ] at h
    have := sizeL_dropAt ps c p h
    simp only [dropAt, sizeL]
    omega

theorem sizeL_append : ∀ (a b : List Pat), sizeL (a ++ b) = sizeL a + sizeL b
  | [], _ => by simp [sizeL]
  | p :: a, b => by simp [sizeL, sizeL_append a b, Nat.add_assoc]

theorem sizeL_replicate : ∀ k : Nat, sizeL (List.replicate k .any) = 0
  | 0 => rfl
  | k + 1 => by simp [List.replicate_succ, sizeL, Pat.size, sizeL_replicate k]

theorem sizeL_toList : ∀ fs : Pats, sizeL fs.toList = Pats.size fs
  | .nil => by simp [Pats.toList, sizeL, Pats.size]
  | .cons p ps => by simp [Pats.toList, sizeL, Pats.size, sizeL_toList ps]

/-! ## A table and the smaller table a test leaves -/

/-- What a row maker has to do for the table it makes to mean the same: a
row it leaves out does not fire, and a row it keeps fires on the values that
are left exactly when it fired before, with the same result. -/
def Keeps (g : Nat → Bool) (f : Row → Option Row) (vs vs' : List Val) (r : Row) : Prop :=
  match f r with
  | none => r.fires g vs = false
  | some r' => r'.fires g vs' = r.fires g vs ∧ r'.result = r.result

theorem firstMatch_filterMap (g : Nat → Bool) (f : Row → Option Row) (vs vs' : List Val) :
    ∀ rows : List Row, (∀ r ∈ rows, Keeps g f vs vs' r) →
    firstMatch g (rows.filterMap f) vs' = firstMatch g rows vs
  | [], _ => rfl
  | r :: rs, h => by
    have hr := h r (by simp)
    have ih := firstMatch_filterMap g f vs vs' rs (fun x hx => h x (by simp [hx]))
    unfold Keeps at hr
    cases hf : f r with
    | none =>
      rw [hf] at hr
      simp [hf, firstMatch, hr, ih]
    | some r' =>
      rw [hf] at hr
      simp [hf, firstMatch, hr.1, hr.2, ih]

theorem fires_sub (g : Nat → Bool) (r : Row) (ps : List Pat) (vs : List Val) :
    (r.sub ps).fires g vs =
      (matchesAll ps vs && (match r.guard with | none => true | some i => g i)) := rfl

theorem fires_eq (g : Nat → Bool) (r : Row) (vs : List Val) :
    r.fires g vs =
      (matchesAll r.pats vs && (match r.guard with | none => true | some i => g i)) := rfl

theorem litRow_keeps (g : Nat → Bool) (c m : Nat) (vs : List Val) (r : Row)
    (hv : vs[c]? = some (.lit m)) (hl : r.pats.length = vs.length) :
    Keeps g (litRow c m) vs (dropAt c vs) r := by
  have hc : c < r.pats.length := by
    rw [hl]; exact (List.getElem?_eq_some_iff.mp hv).1
  have hp : r.pats[c]? = some r.pats[c] := List.getElem?_eq_getElem hc
  generalize r.pats[c] = p at hp
  have hm := matchesAll_dropAt r.pats vs c p (.lit m) hp hv
  unfold Keeps litRow
  rw [hp]
  cases p with
  | any => simp [fires_eq, hm, Pat.matches, Row.sub]
  | lit n =>
    by_cases hn : n = m
    · simp [hn, fires_eq, hm, Pat.matches, Row.sub]
    · simp [hn, fires_eq, hm, Pat.matches]
  | con e q => simp [fires_eq, hm, Pat.matches]
  | recd fs => simp [fires_eq, hm, Pat.matches]
  | arr fs => simp [fires_eq, hm, Pat.matches]

/-- The default of a switch: right when no pattern in the column but `_`
matches the value found there. -/
theorem anyRow_keeps (g : Nat → Bool) (c : Nat) (vs : List Val) (v : Val) (r : Row)
    (hv : vs[c]? = some v) (hl : r.pats.length = vs.length)
    (hno : ∀ p, r.pats[c]? = some p → p ≠ .any → p.matches v = false) :
    Keeps g (anyRow c) vs (dropAt c vs) r := by
  have hc : c < r.pats.length := by
    rw [hl]; exact (List.getElem?_eq_some_iff.mp hv).1
  have hp : r.pats[c]? = some r.pats[c] := List.getElem?_eq_getElem hc
  generalize r.pats[c] = p at hp
  have hm := matchesAll_dropAt r.pats vs c p v hp hv
  have hno := hno p hp
  unfold Keeps anyRow
  rw [hp]
  cases p with
  | any => simp [fires_eq, hm, Pat.matches, Row.sub]
  | lit n => simp [fires_eq, hm, hno (by simp)]
  | con e q => simp [fires_eq, hm, hno (by simp)]
  | recd fs => simp [fires_eq, hm, hno (by simp)]
  | arr fs => simp [fires_eq, hm, hno (by simp)]

theorem conRow_keeps (g : Nat → Bool) (c d : Nat) (x : Val) (vs : List Val) (r : Row)
    (hv : vs[c]? = some (.con d x)) (hl : r.pats.length = vs.length) :
    Keeps g (conRow c d) vs (x :: dropAt c vs) r := by
  have hc : c < r.pats.length := by
    rw [hl]; exact (List.getElem?_eq_some_iff.mp hv).1
  have hp : r.pats[c]? = some r.pats[c] := List.getElem?_eq_getElem hc
  generalize r.pats[c] = p at hp
  have hm := matchesAll_dropAt r.pats vs c p (.con d x) hp hv
  unfold Keeps conRow
  rw [hp]
  cases p with
  | any => simp [fires_eq, hm, Pat.matches, Row.sub, matchesAll]
  | lit n => simp [fires_eq, hm, Pat.matches]
  | con e q =>
    by_cases he : e = d
    · simp [he, fires_eq, hm, Pat.matches, Row.sub, matchesAll]
    · simp [he, fires_eq, hm, Pat.matches]
  | recd fs => simp [fires_eq, hm, Pat.matches]
  | arr fs => simp [fires_eq, hm, Pat.matches]

theorem recRow_keeps (g : Nat → Bool) (c : Nat) (ws : Vals) (vs : List Val) (r : Row)
    (hv : vs[c]? = some (.recd ws)) (hl : r.pats.length = vs.length) :
    Keeps g (recRow c ws.toList.length) vs (ws.toList ++ dropAt c vs) r := by
  have hc : c < r.pats.length := by
    rw [hl]; exact (List.getElem?_eq_some_iff.mp hv).1
  have hp : r.pats[c]? = some r.pats[c] := List.getElem?_eq_getElem hc
  generalize r.pats[c] = p at hp
  have hm := matchesAll_dropAt r.pats vs c p (.recd ws) hp hv
  unfold Keeps recRow
  rw [hp]
  cases p with
  | any =>
    simp [fires_eq, hm, Pat.matches, Row.sub,
      matchesAll_append _ _ _ _ (List.length_replicate ..), matchesAll_replicate]
  | lit n => simp [fires_eq, hm, Pat.matches]
  | con e q => simp [fires_eq, hm, Pat.matches]
  | recd fs =>
    by_cases hk : fs.toList.length = ws.toList.length
    · simp [hk, fires_eq, hm, Pat.matches, Row.sub,
        matchesAll_append _ _ _ _ hk, pats_matches_toList]
    · have : matchesAll fs.toList ws.toList = false := by
        cases h : matchesAll fs.toList ws.toList with
        | false => rfl
        | true => exact absurd (matchesAll_length _ _ h) hk
      simp [hk, fires_eq, hm, Pat.matches, pats_matches_toList, this]
  | arr fs => simp [fires_eq, hm, Pat.matches]

theorem arrRow_keeps (g : Nat → Bool) (c : Nat) (ws : Vals) (vs : List Val) (r : Row)
    (hv : vs[c]? = some (.arr ws)) (hl : r.pats.length = vs.length) :
    Keeps g (arrRow c ws.toList.length) vs (ws.toList ++ dropAt c vs) r := by
  have hc : c < r.pats.length := by
    rw [hl]; exact (List.getElem?_eq_some_iff.mp hv).1
  have hp : r.pats[c]? = some r.pats[c] := List.getElem?_eq_getElem hc
  generalize r.pats[c] = p at hp
  have hm := matchesAll_dropAt r.pats vs c p (.arr ws) hp hv
  unfold Keeps arrRow
  rw [hp]
  cases p with
  | any =>
    simp [fires_eq, hm, Pat.matches, Row.sub,
      matchesAll_append _ _ _ _ (List.length_replicate ..), matchesAll_replicate]
  | lit n => simp [fires_eq, hm, Pat.matches]
  | con e q => simp [fires_eq, hm, Pat.matches]
  | arr fs =>
    by_cases hk : fs.toList.length = ws.toList.length
    · simp [hk, fires_eq, hm, Pat.matches, Row.sub,
        matchesAll_append _ _ _ _ hk, pats_matches_toList]
    · have : matchesAll fs.toList ws.toList = false := by
        cases h : matchesAll fs.toList ws.toList with
        | false => rfl
        | true => exact absurd (matchesAll_length _ _ h) hk
      simp [hk, fires_eq, hm, Pat.matches, pats_matches_toList, this]
  | recd fs => simp [fires_eq, hm, Pat.matches]

/-! ## What a test leaves is smaller -/

theorem measure_filterMap_le (f : Row → Option Row) : ∀ rows : List Row,
    (∀ r ∈ rows, ∀ r', f r = some r' → sizeL r'.pats ≤ sizeL r.pats) →
    measure (rows.filterMap f) ≤ measure rows
  | [], _ => Nat.le_refl _
  | r :: rs, h => by
    have ih := measure_filterMap_le f rs (fun x hx => h x (by simp [hx]))
    cases hf : f r with
    | none => simp only [List.filterMap_cons, hf, measure]; omega
    | some r' =>
      have := h r (by simp) r' hf
      simp only [List.filterMap_cons, hf, measure]; omega

theorem measure_filterMap_lt_of_mem (f : Row → Option Row) (rows : List Row) (r0 : Row)
    (rs : List Row) (he : rows = r0 :: rs)
    (h : ∀ r r', r ∈ rows → f r = some r' → sizeL r'.pats ≤ sizeL r.pats)
    (h0 : ∀ r', f r0 = some r' → sizeL r'.pats < sizeL r0.pats) :
    measure (rows.filterMap f) < measure rows := by
  subst he
  have ih := measure_filterMap_le f rs (fun x hx r' hf => h x r' (by simp [hx]) hf)
  cases hf : f r0 with
  | none => simp only [List.filterMap_cons, hf, measure]; omega
  | some r' =>
    have := h0 r' hf
    simp only [List.filterMap_cons, hf, measure]; omega

/-- What each row maker does to a row's size and width, given the pattern
`p` the row has in the column: the row gets no larger, gets smaller if `p`
is not `_`, and comes out `w` columns wide in place of the one. -/
structure Shrinks (f : Row → Option Row) (c w : Nat) : Prop where
  size : ∀ r r' p, r.pats[c]? = some p → f r = some r' →
    sizeL r'.pats ≤ sizeL r.pats ∧ (p ≠ .any → sizeL r'.pats < sizeL r.pats)
  width : ∀ r r' p, r.pats[c]? = some p → f r = some r' →
    r'.pats.length + 1 = r.pats.length + w

theorem dropAt_size (ps : List Pat) (c : Nat) (p : Pat) (hp : ps[c]? = some p) :
    sizeL (dropAt c ps) ≤ sizeL ps ∧ (p ≠ .any → sizeL (dropAt c ps) < sizeL ps) := by
  have := sizeL_dropAt ps c p hp
  refine ⟨by omega, fun hne => ?_⟩
  cases p with
  | any => exact absurd rfl hne
  | lit n => simp only [Pat.size] at this; omega
  | con e q => simp only [Pat.size] at this; omega
  | recd fs => simp only [Pat.size] at this; omega
  | arr fs => simp only [Pat.size] at this; omega

theorem litRow_shrinks (c m : Nat) : Shrinks (litRow c m) c 0 := by
  constructor
  · intro r r' p hp hf
    unfold litRow at hf
    rw [hp] at hf
    cases p with
    | any => cases hf; exact dropAt_size r.pats c _ hp
    | lit n =>
      dsimp only at hf
      split at hf
      · cases hf; exact dropAt_size r.pats c _ hp
      · cases hf
    | con e q => simp at hf
    | recd fs => simp at hf
    | arr fs => simp at hf
  · intro r r' p hp hf
    have hc := (List.getElem?_eq_some_iff.mp hp).1
    have hl := dropAt_length c r.pats hc
    unfold litRow at hf
    rw [hp] at hf
    cases p with
    | any => cases hf; simpa [Row.sub] using hl
    | lit n =>
      dsimp only at hf
      split at hf
      · cases hf; simpa [Row.sub] using hl
      · cases hf
    | con e q => simp at hf
    | recd fs => simp at hf
    | arr fs => simp at hf

theorem anyRow_shrinks (c : Nat) : Shrinks (anyRow c) c 0 := by
  constructor
  · intro r r' p hp hf
    unfold anyRow at hf
    rw [hp] at hf
    cases p with
    | any => cases hf; exact dropAt_size r.pats c _ hp
    | lit n => simp at hf
    | con e q => simp at hf
    | recd fs => simp at hf
    | arr fs => simp at hf
  · intro r r' p hp hf
    have hc := (List.getElem?_eq_some_iff.mp hp).1
    have hl := dropAt_length c r.pats hc
    unfold anyRow at hf
    rw [hp] at hf
    cases p with
    | any => cases hf; simpa [Row.sub] using hl
    | lit n => simp at hf
    | con e q => simp at hf
    | recd fs => simp at hf
    | arr fs => simp at hf

theorem conRow_shrinks (c d : Nat) : Shrinks (conRow c d) c 1 := by
  constructor
  · intro r r' p hp hf
    have hs := sizeL_dropAt r.pats c p hp
    unfold conRow at hf
    rw [hp] at hf
    cases p with
    | any =>
      cases hf
      simp only [Row.sub, sizeL, Pat.size] at hs ⊢
      exact ⟨by omega, fun h => absurd rfl h⟩
    | lit n => simp at hf
    | con e q =>
      dsimp only at hf
      split at hf
      · cases hf
        simp only [Row.sub, sizeL, Pat.size] at hs ⊢
        exact ⟨by omega, fun _ => by omega⟩
      · cases hf
    | recd fs => simp at hf
    | arr fs => simp at hf
  · intro r r' p hp hf
    have hc := (List.getElem?_eq_some_iff.mp hp).1
    have hl := dropAt_length c r.pats hc
    unfold conRow at hf
    rw [hp] at hf
    cases p with
    | any => cases hf; simp only [Row.sub, List.length_cons]; omega
    | lit n => simp at hf
    | con e q =>
      dsimp only at hf
      split at hf
      · cases hf; simp only [Row.sub, List.length_cons]; omega
      · cases hf
    | recd fs => simp at hf
    | arr fs => simp at hf

theorem recRow_shrinks (c k : Nat) : Shrinks (recRow c k) c k := by
  constructor
  · intro r r' p hp hf
    have hs := sizeL_dropAt r.pats c p hp
    unfold recRow at hf
    rw [hp] at hf
    cases p with
    | any =>
      cases hf
      simp only [Row.sub, sizeL_append, sizeL_replicate, Pat.size] at hs ⊢
      exact ⟨by omega, fun h => absurd rfl h⟩
    | lit n => simp at hf
    | con e q => simp at hf
    | recd fs =>
      dsimp only at hf
      split at hf
      · cases hf
        simp only [Row.sub, sizeL_append, sizeL_toList, Pat.size] at hs ⊢
        exact ⟨by omega, fun _ => by omega⟩
      · cases hf
    | arr fs => simp at hf
  · intro r r' p hp hf
    have hc := (List.getElem?_eq_some_iff.mp hp).1
    have hl := dropAt_length c r.pats hc
    unfold recRow at hf
    rw [hp] at hf
    cases p with
    | any => cases hf; simp only [Row.sub, List.length_append, List.length_replicate]; omega
    | lit n => simp at hf
    | con e q => simp at hf
    | recd fs =>
      dsimp only at hf
      split at hf
      · rename_i hk
        cases hf; simp only [Row.sub, List.length_append, hk]; omega
      · cases hf
    | arr fs => simp at hf

theorem arrRow_shrinks (c k : Nat) : Shrinks (arrRow c k) c k := by
  constructor
  · intro r r' p hp hf
    have hs := sizeL_dropAt r.pats c p hp
    unfold arrRow at hf
    rw [hp] at hf
    cases p with
    | any =>
      cases hf
      simp only [Row.sub, sizeL_append, sizeL_replicate, Pat.size] at hs ⊢
      exact ⟨by omega, fun h => absurd rfl h⟩
    | lit n => simp at hf
    | con e q => simp at hf
    | arr fs =>
      dsimp only at hf
      split at hf
      · cases hf
        simp only [Row.sub, sizeL_append, sizeL_toList, Pat.size] at hs ⊢
        exact ⟨by omega, fun _ => by omega⟩
      · cases hf
    | recd fs => simp at hf
  · intro r r' p hp hf
    have hc := (List.getElem?_eq_some_iff.mp hp).1
    have hl := dropAt_length c r.pats hc
    unfold arrRow at hf
    rw [hp] at hf
    cases p with
    | any => cases hf; simp only [Row.sub, List.length_append, List.length_replicate]; omega
    | lit n => simp at hf
    | con e q => simp at hf
    | arr fs =>
      dsimp only at hf
      split at hf
      · rename_i hk
        cases hf; simp only [Row.sub, List.length_append, hk]; omega
      · cases hf
    | recd fs => simp at hf

/-- A table whose rows all have a pattern for each of `n` values. -/
def Rect (n : Nat) (rows : List Row) : Prop := ∀ r ∈ rows, r.pats.length = n

/-- One state, whatever it tests: the table it goes on with means what the
table meant, has a pattern for each value left, and is smaller if the first
row had something other than `_` in the column tested. -/
theorem split_spec (g : Nat → Bool) (f : Row → Option Row) (c w : Nat)
    (rows : List Row) (vs vs' : List Val) (hrect : Rect vs.length rows) (hc : c < vs.length)
    (hk : ∀ r ∈ rows, Keeps g f vs vs' r) (hs : Shrinks f c w)
    (hw : vs'.length + 1 = vs.length + w) :
    firstMatch g (rows.filterMap f) vs' = firstMatch g rows vs ∧
    Rect vs'.length (rows.filterMap f) ∧
    (∀ r0 rs p0, rows = r0 :: rs → r0.pats[c]? = some p0 → p0 ≠ .any →
      measure (rows.filterMap f) < measure rows) := by
  have col : ∀ r ∈ rows, ∃ p, r.pats[c]? = some p := by
    intro r hr
    have : c < r.pats.length := by rw [hrect r hr]; exact hc
    exact ⟨_, List.getElem?_eq_getElem this⟩
  refine ⟨firstMatch_filterMap g f vs vs' rows hk, ?_, ?_⟩
  · intro r' hr'
    obtain ⟨r, hr, hf⟩ := List.mem_filterMap.mp hr'
    obtain ⟨p, hp⟩ := col r hr
    have := hs.width r r' p hp hf
    have := hrect r hr
    omega
  · intro r0 rs p0 he hp0 hne
    apply measure_filterMap_lt_of_mem f rows r0 rs he
    · intro r r' hr hf
      obtain ⟨p, hp⟩ := col r hr
      exact (hs.size r r' p hp hf).1
    · intro r' hf
      exact (hs.size r0 r' p0 hp0 hf).2 hne

theorem tests_false (c : Nat) (q : Pat → Bool) (rows : List Row)
    (h : tests c q rows = false) (r : Row) (hr : r ∈ rows) (p : Pat)
    (hp : r.pats[c]? = some p) : q p = false := by
  unfold tests at h
  have := List.any_eq_false.mp h r hr
  simpa [hp] using this

/-- **A state of the compiled match loses nothing.** Whatever value is in
the column it tests, the table it goes on with gives the result the table
it had gives; and that table is smaller, so a run ends. -/
theorem step_spec (g : Nat → Bool) (c : Nat) (rows : List Row) (vs : List Val)
    (hrect : Rect vs.length rows) (hc : c < vs.length) :
    ∃ rows' vs', step c rows vs = some (rows', vs') ∧
      firstMatch g rows' vs' = firstMatch g rows vs ∧
      Rect vs'.length rows' ∧
      (∀ r0 rs p0, rows = r0 :: rs → r0.pats[c]? = some p0 → p0 ≠ .any →
        measure rows' < measure rows) := by
  have hv : vs[c]? = some vs[c] := List.getElem?_eq_getElem hc
  have hd := dropAt_length c vs hc
  generalize vs[c] = v at hv
  unfold step
  rw [hv]
  cases v with
  | lit m =>
    dsimp only
    split
    · exact ⟨_, _, rfl, split_spec g (litRow c m) c 0 rows vs _ hrect hc
        (fun r hr => litRow_keeps g c m vs r hv (hrect r hr)) (litRow_shrinks c m) (by omega)⟩
    · rename_i ht
      refine ⟨_, _, rfl, split_spec g (anyRow c) c 0 rows vs _ hrect hc
        (fun r hr => anyRow_keeps g c vs _ r hv (hrect r hr) ?_) (anyRow_shrinks c) (by omega)⟩
      intro p hp hne
      have := tests_false c (isLit m) rows (by simpa using ht) r hr p hp
      cases p with
      | any => exact absurd rfl hne
      | lit n => simpa [isLit, Pat.matches] using this
      | con e q => simp [Pat.matches]
      | recd fs => simp [Pat.matches]
      | arr fs => simp [Pat.matches]
  | con d x =>
    dsimp only
    split
    · exact ⟨_, _, rfl, split_spec g (conRow c d) c 1 rows vs _ hrect hc
        (fun r hr => conRow_keeps g c d x vs r hv (hrect r hr)) (conRow_shrinks c d)
        (by simp only [List.length_cons]; omega)⟩
    · rename_i ht
      refine ⟨_, _, rfl, split_spec g (anyRow c) c 0 rows vs _ hrect hc
        (fun r hr => anyRow_keeps g c vs _ r hv (hrect r hr) ?_) (anyRow_shrinks c) (by omega)⟩
      intro p hp hne
      have := tests_false c (isCon d) rows (by simpa using ht) r hr p hp
      cases p with
      | any => exact absurd rfl hne
      | lit n => simp [Pat.matches]
      | con e q =>
        have he : (e == d) = false := by simpa [isCon] using this
        simp [Pat.matches, he]
      | recd fs => simp [Pat.matches]
      | arr fs => simp [Pat.matches]
  | recd ws =>
    exact ⟨_, _, rfl, split_spec g (recRow c ws.toList.length) c ws.toList.length rows vs _
      hrect hc (fun r hr => recRow_keeps g c ws vs r hv (hrect r hr)) (recRow_shrinks c _)
      (by simp only [List.length_append]; omega)⟩
  | arr ws =>
    dsimp only
    split
    · exact ⟨_, _, rfl, split_spec g (arrRow c ws.toList.length) c ws.toList.length rows vs _
        hrect hc (fun r hr => arrRow_keeps g c ws vs r hv (hrect r hr)) (arrRow_shrinks c _)
        (by simp only [List.length_append]; omega)⟩
    · rename_i ht
      refine ⟨_, _, rfl, split_spec g (anyRow c) c 0 rows vs _ hrect hc
        (fun r hr => anyRow_keeps g c vs _ r hv (hrect r hr) ?_) (anyRow_shrinks c) (by omega)⟩
      intro p hp hne
      have := tests_false c (isArr ws.toList.length) rows (by simpa using ht) r hr p hp
      cases p with
      | any => exact absurd rfl hne
      | lit n => simp [Pat.matches]
      | con e q => simp [Pat.matches]
      | recd fs => simp [Pat.matches]
      | arr fs =>
        have hk : ¬ fs.toList.length = ws.toList.length := by simpa [isArr] using this
        cases h : matchesAll fs.toList ws.toList with
        | false => simp [Pat.matches, pats_matches_toList, h]
        | true => exact absurd (matchesAll_length _ _ h) hk

/-! ## The compiled match chooses the first row that matches -/

/-- What `run` needs of the choice of a column to test: it is a column where
the first row has something other than `_`, and there is none only when the
first row has nothing but `_`. Which such column is chosen changes how many
tests are made, and not the result. -/
structure GoodChoice (choose : List Pat → Option Nat) : Prop where
  some : ∀ ps c, choose ps = some c → ∃ p, ps[c]? = some p ∧ p ≠ .any
  none : ∀ ps, choose ps = none → ∀ p ∈ ps, p = .any

/-- **The tests a match is compiled to choose the first row that matches.**
For a table with a pattern in every row for every value, and whichever
columns are chosen to test, the compiled match gives the result of the
first row whose patterns all match and whose guard holds, and takes no row
when there is none. It goes through no more states than `measure` counts:
what the table has to test, and its rows. -/
theorem run_eq_firstMatch (choose : List Pat → Option Nat) (hch : GoodChoice choose)
    (g : Nat → Bool) : ∀ (fuel : Nat) (rows : List Row) (vs : List Val),
    measure rows < fuel → Rect vs.length rows →
    run choose g fuel rows vs = firstMatch g rows vs
  | 0, _, _, h, _ => by omega
  | _ + 1, [], _, _, _ => rfl
  | fuel + 1, r0 :: rs, vs, hm, hrect => by
    have hl : r0.pats.length = vs.length := hrect r0 (by simp)
    have hrs : Rect vs.length rs := fun r hr => hrect r (by simp [hr])
    have hms : measure rs < fuel := by simp only [measure] at hm; omega
    simp only [run]
    cases hc : choose r0.pats with
    | none =>
      have hall := matchesAll_any r0.pats vs (hch.none _ hc) hl
      cases hg : r0.guard with
      | none => simp [firstMatch, fires_eq, hall, hg]
      | some i =>
        by_cases hgi : g i = true
        · simp [firstMatch, fires_eq, hall, hg, hgi]
        · simp [firstMatch, fires_eq, hall, hg, hgi,
            run_eq_firstMatch choose hch g fuel rs vs hms hrs]
    | some c =>
      obtain ⟨p0, hp0, hne⟩ := hch.some _ _ hc
      have hcl : c < vs.length := by
        rw [← hl]; exact (List.getElem?_eq_some_iff.mp hp0).1
      obtain ⟨rows', vs', hstep, hsame, hrect', hlt⟩ := step_spec g c (r0 :: rs) vs hrect hcl
      have := hlt r0 rs p0 rfl hp0 hne
      simp only [hstep]
      rw [run_eq_firstMatch choose hch g fuel rows' vs' (by omega) hrect', hsame]

/-- The first column that is not `_`. (`choosePivotColumn` scores the
columns and takes the best; it is a `GoodChoice` too.) -/
def firstTest : List Pat → Option Nat
  | [] => none
  | .any :: ps => (firstTest ps).map (· + 1)
  | _ :: _ => some 0

theorem firstTest_good : GoodChoice firstTest := by
  constructor
  · intro ps
    induction ps with
    | nil => intro c h; simp [firstTest] at h
    | cons p ps ih =>
      intro c h
      cases p with
      | any =>
        simp only [firstTest, Option.map_eq_some_iff] at h
        obtain ⟨c', hc', rfl⟩ := h
        simpa using ih c' hc'
      | lit n => simp only [firstTest, Option.some.injEq] at h; subst h; simp
      | con e q => simp only [firstTest, Option.some.injEq] at h; subst h; simp
      | recd fs => simp only [firstTest, Option.some.injEq] at h; subst h; simp
      | arr fs => simp only [firstTest, Option.some.injEq] at h; subst h; simp
  · intro ps
    induction ps with
    | nil => intro _ p hp; simp at hp
    | cons p ps ih =>
      intro h q hq
      cases p with
      | any =>
        simp only [firstTest, Option.map_eq_none_iff] at h
        simp only [List.mem_cons] at hq
        rcases hq with rfl | hq
        · rfl
        · exact ih h q hq
      | lit n => simp [firstTest] at h
      | con e q => simp [firstTest] at h
      | recd fs => simp [firstTest] at h
      | arr fs => simp [firstTest] at h

/-- The compiled match, with all the states it can need. -/
def compiled (g : Nat → Bool) (rows : List Row) (vs : List Val) : Option Nat :=
  run firstTest g (measure rows + 1) rows vs

theorem compiled_eq_firstMatch (g : Nat → Bool) (rows : List Row) (vs : List Val)
    (h : Rect vs.length rows) : compiled g rows vs = firstMatch g rows vs :=
  run_eq_firstMatch firstTest firstTest_good g _ rows vs (Nat.lt_succ_self _) h

end HobbesCore.Match
