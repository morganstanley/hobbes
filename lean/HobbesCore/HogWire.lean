/-
What hog asks of the type a network session declares for a statement, before
it reads any value of that type: `checkStatementType` and `checkWireType`
(`bin/hog/session.C`, the second with its `WireBytes`), and what the types of
a session cost to prepare for (`CompileCost` in `bin/hog/typecost.C`, used by
`checkStatementTypes` in `bin/hog/batchrecv.C`).

`checkWireType` works out the fewest bytes a value of the type has in a
transaction and refuses a type with a value that takes more memory than
`maxMemoryFor` of those bytes (`bin/hog/limits.H`): a reader makes room for a
value before it has read all of it. The model is of the types these checks
tell apart (`WTy`): the primitive types, a type-level number (which is the
type of no value), arrays, fixed-length arrays, records and variants. The
size of a type in memory is the size `HobbesCore.Layout` gives its shape.

Named types and applied type functions are not here, nor a type the compiler
gives no layout to (one of more than 2^32 - 1 bytes).
-/
import HobbesCore.Layout

namespace HobbesCore.HogWire

open HobbesCore.Layout (LTy LTys)

mutual
/-- The types the checks tell apart. -/
inductive WTy where
  /-- `()` -/
  | unit
  /-- `bool`, `char`, `byte`, `short`, `int`, `float`, `long`, `double`,
  `int128`, in that order. -/
  | prim (p : Fin 9)
  /-- A type-level number, as the length of a fixed-length array is. -/
  | lit (n : Nat)
  | arr (e : WTy)
  /-- `[:e|n:]` -/
  | farr (e : WTy) (n : Nat)
  | record (ms : WTys)
  | variant (ms : WTys)
  deriving DecidableEq
/-- The fields of a record or the constructors of a variant, with their names. -/
inductive WTys where
  | nil
  | cons (name : String) (t : WTy) (ts : WTys)
  deriving DecidableEq
end

/-- The size of a primitive type is `2 ^ plog p` bytes. -/
def plog (p : Fin 9) : Nat :=
  match p.val with
  | 0 | 1 | 2 => 0
  | 3 => 1
  | 4 | 5 => 2
  | 6 | 7 => 3
  | _ => 4

theorem plog_le (p : Fin 9) : 2 ^ plog p ≤ 16 := by revert p; decide

mutual
/-- The shape that the layout of a type depends on. -/
def toL : WTy → LTy
  | .unit => .unit
  | .prim p => .prim (plog p)
  | .lit _ => .unit
  | .arr _ => .ptr
  | .farr e n => .fixedArr (toL e) n
  | .record ms => .record (toLs ms)
  | .variant ms => .variant (toLs ms)
def toLs : WTys → LTys
  | .nil => .nil
  | .cons _ t ts => .cons (toL t) (toLs ts)
end

/-- `sizeOf`. -/
def size (t : WTy) : Nat := Layout.size (toL t)

def WTys.count : WTys → Nat
  | .nil => 0
  | .cons _ _ ts => 1 + ts.count

def WTys.nth : WTys → Nat → Option WTy
  | .nil, _ => none
  | .cons _ t _, 0 => some t
  | .cons _ _ ts, i + 1 => ts.nth i

/-! ## The fewest bytes of a value in a transaction -/

/-- `WireBytes::most`, 2^40: a count past it is held to it. -/
def most : Nat := 1099511627776

/-- `WireBytes::add`. -/
def addC (x y : Nat) : Nat := if x + y ≤ most then x + y else most

/-- `WireBytes::mul`: the product, or `most` where it is more (as it is where
it does not fit in 64 bits). -/
def mulC (x y : Nat) : Nat := if x * y ≤ most then x * y else most

/-- `maxMemoryFor` (`bin/hog/limits.H`). -/
def maxMemoryFor (wire : Nat) : Nat := wire * 16 + 65536

mutual
/-- `WireBytes::least`. -/
def least : WTy → Nat
  | .unit => 0
  | .prim p => 2 ^ plog p
  | .lit _ => most
  | .arr _ => 8
  | .farr e n => mulC (least e) n
  | .record ms => leastSum ms 0
  | .variant ms => addC (leastMin ms (match ms with | .nil => 0 | _ => most)) 4
/-- The loop over a record's fields, from the sum so far. -/
def leastSum : WTys → Nat → Nat
  | .nil, r => r
  | .cons _ t ts, r => leastSum ts (addC r (least t))
/-- The loop over a variant's constructors, from the least so far. -/
def leastMin : WTys → Nat → Nat
  | .nil, r => r
  | .cons _ t ts, r => leastMin ts (min r (least t))
end

/-- `tooLargeFor`: a value of the type can take more memory than is allowed
for the fewest bytes it has. -/
def bad (t : WTy) : Bool := decide (size t > maxMemoryFor (least t))

mutual
/-- `noValues`: a part is not the type of any value. -/
def noVal : WTy → Bool
  | .lit _ => true
  | .arr e => noVal e
  | .farr e _ => noVal e
  | .record ms => noVals ms
  | .variant ms => noVals ms
  | _ => false
def noVals : WTys → Bool
  | .nil => false
  | .cons _ t ts => noVal t || noVals ts
end

mutual
/-- `arrayOfNothing`: an array, of either kind, whose elements have no data. -/
def nothing : WTy → Bool
  | .arr e => least e == 0 || nothing e
  | .farr e _ => least e == 0 || nothing e
  | .record ms => nothings ms
  | .variant ms => nothings ms
  | _ => false
def nothings : WTys → Bool
  | .nil => false
  | .cons _ t ts => nothing t || nothings ts
end

mutual
/-- `tooLarge`, for the parts of a type: `tooLargeFor` is asked of the
element of an array, of a fixed-length array and of a record. -/
def large : WTy → Bool
  | .arr e => bad e || large e
  | .farr e n => bad e || large e || bad (.farr e n)
  | .record ms => larges ms || bad (.record ms)
  | .variant ms => larges ms
  | _ => false
def larges : WTys → Bool
  | .nil => false
  | .cons _ t ts => large t || larges ts
end

mutual
/-- How deep a type nests as it is written, a type with no parts being 1. -/
def height : WTy → Nat
  | .arr e => 1 + height e
  | .farr e _ => 1 + height e
  | .record ms => 1 + heights ms
  | .variant ms => 1 + heights ms
  | _ => 1
def heights : WTys → Nat
  | .nil => 0
  | .cons _ t ts => max (height t) (heights ts)
end

/-- `maxDecodeNesting` (`include/hobbes/util/codec.H`). -/
def maxNesting : Nat := 2000

/-- What `checkWireType` says of a type. -/
inductive Verdict where
  | ok | deep | noValue | nothing | large
  deriving DecidableEq, Repr

/-- `checkWireType`. `WireBytes` counts how deep it is in a type and stops
past `maxNesting`, which is what bounds its recursion; here that is the
depth of the type as written. (The code looks at a part once however often it
appears, so the depth it counts can be less for a type that has a part more
than once. No type the decoder gives is deeper than `maxNesting` as written.) -/
def checkWire (t : WTy) : Verdict :=
  if height t > maxNesting then .deep
  else if noVal t then .noValue
  else if nothing t then .nothing
  else if bad t || large t then .large
  else .ok

mutual
/-- What `checkStatementType` accepts, of these types: no field or
constructor has a name that hides it (one that starts with `.p`). -/
def plain : WTy → Bool
  | .arr e => plain e
  | .farr e _ => plain e
  | .record ms => plains ms
  | .variant ms => plains ms
  | _ => true
def plains : WTys → Bool
  | .nil => true
  | .cons n t ts => !n.startsWith ".p" && plain t && plains ts
end

/-! ## Values, and the bytes each has in a transaction -/

mutual
inductive Val where
  | unit
  | prim (p : Fin 9)
  | arr (vs : Vals)
  | farr (vs : Vals)
  | record (vs : Vals)
  /-- The constructor at a place in the variant, and its value. -/
  | variant (i : Nat) (v : Val)
inductive Vals where
  | nil
  | cons (v : Val) (vs : Vals)
end

def Vals.len : Vals → Nat
  | .nil => 0
  | .cons _ vs => 1 + vs.len

mutual
/-- The bytes of a value in a transaction: an array has its length in eight
bytes and then its elements, a variant its constructor in four and then the
constructor's value, and the rest are their parts one after another. -/
def wire : Val → Nat
  | .unit => 0
  | .prim p => 2 ^ plog p
  | .arr vs => 8 + wires vs
  | .farr vs => wires vs
  | .record vs => wires vs
  | .variant _ v => 4 + wire v
def wires : Vals → Nat
  | .nil => 0
  | .cons v vs => wire v + wires vs
end

mutual
/-- A value is of a type. -/
def HasTy : Val → WTy → Prop
  | .unit, .unit => True
  | .prim p, .prim q => p = q
  | .arr vs, .arr e => AllTy vs e
  | .farr vs, .farr e n => AllTy vs e ∧ vs.len = n
  | .record vs, .record ms => MemTy vs ms
  | .variant i v, .variant ms => ∃ t, ms.nth i = some t ∧ HasTy v t
  | _, _ => False
def AllTy : Vals → WTy → Prop
  | .nil, _ => True
  | .cons v vs, e => HasTy v e ∧ AllTy vs e
def MemTy : Vals → WTys → Prop
  | .nil, .nil => True
  | .cons v vs, .cons _ t ts => HasTy v t ∧ MemTy vs ts
  | _, _ => False
end

/-! ## The counts stay within 64 bits -/

theorem addC_le_most (x y : Nat) : addC x y ≤ most := by
  unfold addC; split <;> omega

theorem addC_le (x y : Nat) : addC x y ≤ x + y := by
  unfold addC; split <;> omega

theorem mulC_le_most (x y : Nat) : mulC x y ≤ most := by
  unfold mulC; split <;> omega

theorem mulC_le (x y : Nat) : mulC x y ≤ x * y := by
  unfold mulC; split <;> omega

theorem leastSum_le_most : ∀ (ms : WTys) (r : Nat), r ≤ most → leastSum ms r ≤ most
  | .nil, _, h => h
  | .cons _ t ts, r, _ => by
    simp only [leastSum]
    exact leastSum_le_most ts _ (addC_le_most _ _)

/-- **Every count of bytes is at most `most`.** -/
theorem least_le_most (t : WTy) : least t ≤ most := by
  cases t with
  | unit => simp [least]
  | prim p => have := plog_le p; simp only [least, most]; omega
  | lit n => simp [least]
  | arr e => simp [least, most]
  | farr e n => simp only [least]; exact mulC_le_most _ _
  | record ms => simp only [least]; exact leastSum_le_most ms 0 (Nat.zero_le _)
  | variant ms => simp only [least]; exact addC_le_most _ _

/-- **The sums `WireBytes::add` makes do not wrap**: each is of two counts
that are at most `most`. (`add` is asked for counts `least` gave, for sums it
gave itself, and for 4.) -/
theorem add_no_wrap (x y : Nat) (hx : x ≤ most) (hy : y ≤ most) : x + y < 2 ^ 64 := by
  simp only [most] at hx hy; omega

/-- **`maxMemoryFor` of a count does not wrap.** -/
theorem maxMemoryFor_no_wrap (t : WTy) : maxMemoryFor (least t) < 2 ^ 64 := by
  have := least_le_most t
  simp only [most] at this
  unfold maxMemoryFor; omega

/-! ## `least` is a lower bound -/

theorem leastMin_le : ∀ (ms : WTys) (r : Nat), leastMin ms r ≤ r
  | .nil, _ => Nat.le_refl _
  | .cons _ t ts, r => by
    simp only [leastMin]
    exact Nat.le_trans (leastMin_le ts _) (Nat.min_le_left _ _)

theorem leastMin_le_nth : ∀ (ms : WTys) (r i : Nat) (t : WTy),
    ms.nth i = some t → leastMin ms r ≤ least t
  | .nil, _, _, _, h => by simp [WTys.nth] at h
  | .cons _ u us, r, 0, t, h => by
    simp only [WTys.nth, Option.some.injEq] at h
    subst h
    simp only [leastMin]
    exact Nat.le_trans (leastMin_le us _) (Nat.min_le_right _ _)
  | .cons _ u us, r, i + 1, t, h => by
    simp only [WTys.nth] at h
    simp only [leastMin]
    exact leastMin_le_nth us _ i t h

mutual
/-- **No value of a type has fewer bytes in a transaction than `least` says.** -/
theorem least_le_wire : ∀ (v : Val) (t : WTy), HasTy v t → least t ≤ wire v
  | .unit, t, h => by cases t <;> simp [HasTy] at h; simp [least]
  | .prim p, t, h => by
    cases t <;> simp [HasTy] at h
    subst h; simp [least, wire]
  | .arr vs, t, h => by
    cases t <;> simp [HasTy] at h
    simp only [least, wire]; omega
  | .farr vs, t, h => by
    cases t <;> simp [HasTy] at h
    rename_i e n
    have h1 := all_le_wires vs e h.1
    have h2 := mulC_le (least e) n
    rw [h.2, Nat.mul_comm] at h1
    simp only [least, wire]; omega
  | .record vs, t, h => by
    cases t <;> simp [HasTy] at h
    rename_i ms
    have := mem_le_wires vs ms 0 h
    simp only [least, wire]; omega
  | .variant i v, t, h => by
    cases t <;> simp [HasTy] at h
    rename_i ms
    obtain ⟨u, hu, hv⟩ := h
    have h1 := least_le_wire v u hv
    simp only [least, wire]
    exact Nat.le_trans (addC_le _ _)
      (Nat.le_trans (Nat.add_le_add_right (Nat.le_trans (leastMin_le_nth ms _ i u hu) h1) 4) (by omega))
/-- An array of `n` elements has `n` times the fewest bytes of one. -/
theorem all_le_wires : ∀ (vs : Vals) (e : WTy), AllTy vs e → vs.len * least e ≤ wires vs
  | .nil, _, _ => by simp [Vals.len, wires]
  | .cons v vs, e, h => by
    simp only [AllTy] at h
    have h1 := least_le_wire v e h.1
    have h2 := all_le_wires vs e h.2
    simp only [Vals.len, wires, Nat.add_mul, Nat.one_mul]; omega
theorem mem_le_wires : ∀ (vs : Vals) (ms : WTys) (r : Nat), MemTy vs ms → leastSum ms r ≤ r + wires vs
  | .nil, ms, r, h => by cases ms <;> simp [MemTy] at h; simp [leastSum, wires]
  | .cons v vs, ms, r, h => by
    cases ms with
    | nil => simp [MemTy] at h
    | cons n t ts =>
      simp only [MemTy] at h
      have h1 := least_le_wire v t h.1
      have h2 := mem_le_wires vs ts (addC r (least t)) h.2
      have h3 := addC_le r (least t)
      simp only [leastSum, wires]; omega
end

/-! ## What an accepted type promises -/

theorem checkWire_ok (t : WTy) :
    checkWire t = .ok ↔
      height t ≤ maxNesting ∧ noVal t = false ∧ nothing t = false ∧ bad t = false ∧ large t = false := by
  unfold checkWire
  by_cases h1 : height t > maxNesting <;> cases h2 : noVal t <;> cases h3 : nothing t <;>
    cases h4 : bad t <;> cases h5 : large t <;> simp [h1] <;> omega

/-- **A value of an accepted type takes no more memory than `maxMemoryFor`
allows for the bytes it has in a transaction**, which is what `limits.H`
says of `checkWireType`. -/
theorem accepted_memory (t : WTy) (v : Val) (hok : checkWire t = .ok) (hv : HasTy v t) :
    size t ≤ maxMemoryFor (wire v) := by
  have hb := ((checkWire_ok t).1 hok).2.2.2.1
  have hl := least_le_wire v t hv
  simp only [bad, decide_eq_false_iff_not] at hb
  unfold maxMemoryFor at hb ⊢
  omega

/-- **The element of an accepted array is accepted, and has data**: memory
for an element is within `maxMemoryFor` of its bytes as well. -/
theorem accepted_arr (e : WTy) (hok : checkWire (.arr e) = .ok) :
    checkWire e = .ok ∧ 0 < least e := by
  rw [checkWire_ok] at hok ⊢
  simp only [height, noVal, nothing, large, Bool.or_eq_false_iff, beq_eq_false_iff_ne] at hok
  obtain ⟨h1, h2, ⟨h3, h4⟩, _, h5, h6⟩ := hok
  exact ⟨⟨by omega, h2, h4, h5, h6⟩, by omega⟩

/-- The same of a fixed-length array. -/
theorem accepted_farr (e : WTy) (n : Nat) (hok : checkWire (.farr e n) = .ok) :
    checkWire e = .ok ∧ 0 < least e := by
  rw [checkWire_ok] at hok ⊢
  simp only [height, noVal, nothing, large, Bool.or_eq_false_iff, beq_eq_false_iff_ne] at hok
  obtain ⟨h1, h2, ⟨h3, h4⟩, _, ⟨h5, h6⟩, _⟩ := hok
  exact ⟨⟨by omega, h2, h4, h5, h6⟩, by omega⟩

/-- **An array whose elements have data has no more elements than bytes**,
so the length a reader is given can be held to the bytes that are left. -/
theorem arr_len_le_wire (vs : Vals) (e : WTy) (hv : AllTy vs e) (he : 0 < least e) :
    vs.len ≤ wires vs := by
  have h := all_le_wires vs e hv
  exact Nat.le_trans (Nat.le_mul_of_pos_right _ he) h

/-! ## The cost of a session's types -/

/-- The total so far, and each type charged for with how deep it nests
(`CompileCost::total` and `depths`). -/
structure CSt where
  total : Nat
  memo : List (WTy × Nat)

def find (t : WTy) : List (WTy × Nat) → Option Nat
  | [] => none
  | (u, d) :: r => if u = t then some d else find t r

/-- `chargeType::add`: refuses once the total passes the limit. -/
def add (limit n : Nat) (st : CSt) : Option CSt :=
  if st.total + n > limit then none else some { st with total := st.total + n }

/-- `chargeType::level`. -/
def level (limit d : Nat) (st : CSt) : Option (Nat × CSt) :=
  match add limit (2 + d / 8) st with
  | none => none
  | some st => some (d + 1, st)

/-- `chargeType::charge`: a type charged for before costs nothing more. -/
def withMemo (t : WTy) (st : CSt) (k : CSt → Option (Nat × CSt)) : Option (Nat × CSt) :=
  match find t st.memo with
  | some d => some (d, st)
  | none =>
    match k st with
    | none => none
    | some r => some (r.1, { r.2 with memo := (t, r.1) :: r.2.memo })

/-- A type with no parts. -/
def leaf (limit : Nat) (t : WTy) (st : CSt) : Option (Nat × CSt) :=
  withMemo t st fun st =>
    match add limit 1 st with
    | none => none
    | some st => some (1, st)

def WTys.nameBytes : WTys → Nat
  | .nil => 0
  | .cons n _ ts => n.utf8ByteSize + ts.nameBytes

/-- `ofNames`. -/
def ofNames (ms : WTys) : Nat := ms.count * ms.nameBytes / 16384

/-- What `members` adds before it looks at them. -/
def membersCost (ms : WTys) : Nat := ms.count + ms.count * ms.count / 128 + ofNames ms

/-- What a variant with no payloads adds. -/
def enumCost (ms : WTys) : Nat := ms.count / 4 + ms.count * ms.count / 512 + ofNames ms

/-- Every constructor is `isUnit`. -/
def allUnit : WTys → Bool
  | .nil => true
  | .cons _ t ts => size t == 0 && allUnit ts

mutual
/-- `chargeType`: adds the cost of a type to the total and gives how deep it
nests, or refuses. (Where the code asks for two parts in one expression, this
takes the left one first; the total is the same either way.) -/
def charge (limit : Nat) : WTy → CSt → Option (Nat × CSt)
  | .unit, st => leaf limit .unit st
  | .prim p, st => leaf limit (.prim p) st
  | .lit n, st => leaf limit (.lit n) st
  | .arr e, st => withMemo (.arr e) st fun st =>
    match charge limit e st with
    | none => none
    | some r => level limit r.1 r.2
  | .farr e n, st => withMemo (.farr e n) st fun st =>
    match charge limit e st with
    | none => none
    | some r =>
      match leaf limit (.lit n) r.2 with
      | none => none
      | some r2 => level limit (max r.1 r2.1) r2.2
  | .record ms, st => withMemo (.record ms) st fun st =>
    match add limit (membersCost ms) st with
    | none => none
    | some st =>
      match chargeMs limit ms 0 st with
      | none => none
      | some r => level limit r.1 r.2
  | .variant ms, st => withMemo (.variant ms) st fun st =>
    if allUnit ms then
      match add limit (enumCost ms) st with
      | none => none
      | some st => level limit 0 st
    else
      match add limit (ms.count * ms.count / 64 + membersCost ms) st with
      | none => none
      | some st =>
        match chargeMs limit ms 0 st with
        | none => none
        | some r => level limit r.1 r.2
def chargeMs (limit : Nat) : WTys → Nat → CSt → Option (Nat × CSt)
  | .nil, d, st => some (d, st)
  | .cons _ t ts, d, st =>
    match charge limit t st with
    | none => none
    | some r => chargeMs limit ts (max d r.1) r.2
end

/-- `ModelledBytes::most`. -/
def mostM : Nat := (2 ^ 64 - 1) / 2

def addM (x y : Nat) : Nat := if x + y > mostM then mostM else x + y

mutual
/-- `ModelledBytes::in`: the bytes of a value that a compressed series has a
model for. -/
def modelled : WTy → Nat
  | .unit => 0
  | .prim p => 2 ^ plog p
  | .lit _ => 0
  | .arr e => addM 8 (modelled e)
  | .farr e _ => addM 8 (modelled e)
  | .record ms => modelledSum ms 0
  | .variant ms => modelledSum ms (1 + ms.count / 256)
def modelledSum : WTys → Nat → Nat
  | .nil, r => r
  | .cons _ t ts, r => modelledSum ts (addM r (modelled t))
end

/-- `CompileCost`: the statements so far and what they have cost. -/
structure Sess where
  statements : Nat
  st : CSt

/-- `CompileCost::addDescription`, for a description of `n` bytes. -/
def addDescription (limit n : Nat) (s : Sess) : Option Sess :=
  let k := s.statements + 1
  match add limit (1 + (k * k / 1024 - (k - 1) * (k - 1) / 1024) + n / 1024) s.st with
  | none => none
  | some st => some { statements := k, st := st }

/-- `CompileCost::addStatement`. -/
def addStatement (limit : Nat) (compressed : Bool) (t : WTy) (s : Sess) : Option Sess :=
  match charge limit t s.st with
  | none => none
  | some r =>
    if compressed then
      if modelled t / 4 > limit - r.2.total then none
      else some { s with st := { r.2 with total := r.2.total + modelled t / 4 } }
    else some { s with st := r.2 }

/-- The loop of `checkStatementTypes`, for what it costs: each statement's
description and then its type. The second number is the statement that was
refused, and whether for its description. -/
def session (limit : Nat) (compressed : Bool) : List (Nat × WTy) → Nat → Sess → Sess ⊕ (Nat × Bool)
  | [], _, s => .inl s
  | (n, t) :: r, k, s =>
    match addDescription limit n s with
    | none => .inr (k, true)
    | some s =>
      match addStatement limit compressed t s with
      | none => .inr (k, false)
      | some s => session limit compressed r (k + 1) s

/-- The total went up, and is within the limit if it was. -/
def Within (limit : Nat) (a b : CSt) : Prop :=
  a.total ≤ b.total ∧ (a.total ≤ limit → b.total ≤ limit)

theorem Within.refl (limit : Nat) (a : CSt) : Within limit a a := ⟨Nat.le_refl _, id⟩

theorem Within.trans {limit : Nat} {a b c : CSt} (h1 : Within limit a b) (h2 : Within limit b c) :
    Within limit a c := ⟨Nat.le_trans h1.1 h2.1, fun h => h2.2 (h1.2 h)⟩

theorem add_within {limit n : Nat} {st st' : CSt} (h : add limit n st = some st') :
    Within limit st st' := by
  unfold add at h
  split at h
  · cases h
  · cases h; exact ⟨by simp, fun _ => by simp; omega⟩

theorem level_within {limit d : Nat} {st : CSt} {r : Nat × CSt} (h : level limit d st = some r) :
    Within limit st r.2 := by
  unfold level at h
  cases ha : add limit (2 + d / 8) st with
  | none => simp [ha] at h
  | some s => simp [ha] at h; subst h; exact add_within ha

theorem withMemo_within {limit : Nat} {t : WTy} {st : CSt} {k : CSt → Option (Nat × CSt)}
    {r : Nat × CSt} (hk : ∀ r', k st = some r' → Within limit st r'.2)
    (h : withMemo t st k = some r) : Within limit st r.2 := by
  unfold withMemo at h
  cases hf : find t st.memo with
  | some d => simp [hf] at h; subst h; exact Within.refl _ _
  | none =>
    cases hr : k st with
    | none => simp [hf, hr] at h
    | some r' => simp [hf, hr] at h; subst h; exact hk r' hr

theorem leaf_within {limit : Nat} {t : WTy} {st : CSt} {r : Nat × CSt}
    (h : leaf limit t st = some r) : Within limit st r.2 := by
  refine withMemo_within (fun r' hr' => ?_) h
  cases ha : add limit 1 st with
  | none => simp [ha] at hr'
  | some s => simp [ha] at hr'; subst hr'; exact add_within ha

mutual
/-- **Charging for a type never lowers the total, and leaves it within the
limit.** -/
theorem charge_within (limit : Nat) : ∀ (t : WTy) (st : CSt) (r : Nat × CSt),
    charge limit t st = some r → Within limit st r.2
  | .unit, _, _, h => by simp only [charge] at h; exact leaf_within h
  | .prim _, _, _, h => by simp only [charge] at h; exact leaf_within h
  | .lit _, _, _, h => by simp only [charge] at h; exact leaf_within h
  | .arr e, st, r, h => by
    simp only [charge] at h
    refine withMemo_within (fun r' hr' => ?_) h
    cases hc : charge limit e st with
    | none => simp [hc] at hr'
    | some a =>
      simp only [hc] at hr'
      exact (charge_within limit e st a hc).trans (level_within hr')
  | .farr e n, st, r, h => by
    simp only [charge] at h
    refine withMemo_within (fun r' hr' => ?_) h
    cases hc : charge limit e st with
    | none => simp [hc] at hr'
    | some a =>
      simp only [hc] at hr'
      cases hl : leaf limit (.lit n) a.2 with
      | none => simp [hl] at hr'
      | some b =>
        simp only [hl] at hr'
        exact ((charge_within limit e st a hc).trans (leaf_within hl)).trans (level_within hr')
  | .record ms, st, r, h => by
    simp only [charge] at h
    refine withMemo_within (fun r' hr' => ?_) h
    cases ha : add limit (membersCost ms) st with
    | none => simp [ha] at hr'
    | some s =>
      simp only [ha] at hr'
      cases hc : chargeMs limit ms 0 s with
      | none => simp [hc] at hr'
      | some a =>
        simp only [hc] at hr'
        exact ((add_within ha).trans (chargeMs_within limit ms 0 s a hc)).trans (level_within hr')
  | .variant ms, st, r, h => by
    simp only [charge] at h
    refine withMemo_within (fun r' hr' => ?_) h
    split at hr'
    · cases ha : add limit (enumCost ms) st with
      | none => simp [ha] at hr'
      | some s => simp only [ha] at hr'; exact (add_within ha).trans (level_within hr')
    · cases ha : add limit (ms.count * ms.count / 64 + membersCost ms) st with
      | none => simp [ha] at hr'
      | some s =>
        simp only [ha] at hr'
        cases hc : chargeMs limit ms 0 s with
        | none => simp [hc] at hr'
        | some a =>
          simp only [hc] at hr'
          exact ((add_within ha).trans (chargeMs_within limit ms 0 s a hc)).trans (level_within hr')
theorem chargeMs_within (limit : Nat) : ∀ (ms : WTys) (d : Nat) (st : CSt) (r : Nat × CSt),
    chargeMs limit ms d st = some r → Within limit st r.2
  | .nil, _, st, _, h => by simp only [chargeMs, Option.some.injEq] at h; subst h; exact Within.refl _ _
  | .cons _ t ts, d, st, r, h => by
    simp only [chargeMs] at h
    cases hc : charge limit t st with
    | none => simp [hc] at h
    | some a =>
      simp only [hc] at h
      exact (charge_within limit t st a hc).trans (chargeMs_within limit ts _ a.2 r h)
end

theorem withMemo_find {t : WTy} {st : CSt} {k : CSt → Option (Nat × CSt)} {r : Nat × CSt}
    (h : withMemo t st k = some r) : find t r.2.memo = some r.1 := by
  unfold withMemo at h
  cases hf : find t st.memo with
  | some d => simp [hf] at h; subst h; exact hf
  | none =>
    cases hr : k st with
    | none => simp [hf, hr] at h
    | some r' => simp [hf, hr] at h; subst h; simp [find]

/-- **A type that has been charged for is charged nothing more**: asked
again, the total is as it was. -/
theorem charge_again (limit : Nat) (t : WTy) (st : CSt) (r : Nat × CSt)
    (h : charge limit t st = some r) : charge limit t r.2 = some r := by
  have hf : find t r.2.memo = some r.1 := by
    cases t <;> simp only [charge, leaf] at h <;> exact withMemo_find h
  cases t <;> simp [charge, leaf, withMemo, hf]

/-- **A session whose statements are accepted has cost no more than the
limit.** -/
theorem session_within (limit : Nat) (compressed : Bool) :
    ∀ (stmts : List (Nat × WTy)) (k : Nat) (s s' : Sess),
      session limit compressed stmts k s = .inl s' → s.st.total ≤ limit → s'.st.total ≤ limit
  | [], _, s, s', h, hl => by simp only [session, Sum.inl.injEq] at h; subst h; exact hl
  | (n, t) :: rest, k, s, s', h, hl => by
    simp only [session] at h
    cases hd : addDescription limit n s with
    | none => simp [hd] at h
    | some s1 =>
      simp only [hd] at h
      cases hs : addStatement limit compressed t s1 with
      | none => simp [hs] at h
      | some s2 =>
        simp only [hs] at h
        refine session_within limit compressed rest (k + 1) s2 s' h ?_
        have h1 : s1.st.total ≤ limit := by
          unfold addDescription at hd
          simp only at hd
          split at hd
          · cases hd
          · rename_i st ha; cases hd; exact (add_within ha).2 hl
        unfold addStatement at hs
        cases hc : charge limit t s1.st with
        | none => simp [hc] at hs
        | some r =>
          have h2 := (charge_within limit t s1.st r hc).2 h1
          simp only [hc] at hs
          split at hs
          · split at hs
            · cases hs
            · cases hs; simp; omega
          · cases hs; exact h2

/-- **What is added to the total at one time is under 2^62** for a record
or a variant of fewer than 2^31 members with fewer than 2^31 bytes of names
between them, as any that a description of under 2^31 bytes declares has. The
total is at most the limit before each addition (`charge_within`), so with a
limit under 2^62 no sum wraps in 64 bits. -/
theorem addend_lt (n b : Nat) (hn : n < 2 ^ 31) (hb : b < 2 ^ 31) :
    n * n / 64 + (n + n * n / 128 + n * b / 16384) < 2 ^ 62 ∧
    n / 4 + n * n / 512 + n * b / 16384 < 2 ^ 62 := by
  have h1 : n * n ≤ 2147483647 * 2147483647 := Nat.mul_le_mul (by omega) (by omega)
  have h2 : n * b ≤ 2147483647 * 2147483647 := Nat.mul_le_mul (by omega) (by omega)
  omega

end HobbesCore.HogWire
