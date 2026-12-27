/-
What `writeTo` writes, `readFrom` reads back (`lib/hobbes/boot/proccodec.hob`).

The class `BlockCodec` is how a value crosses a pipe or a socket: an
argument to an expression another process evaluates, and its result. The
prelude defines the two functions once for each shape of type. This file
has the same definitions over values and bytes, and proves that reading
what was written gives the value back and leaves what followed it.
-/
import HobbesCore.TypeCodec

namespace HobbesCore.BlockCodec

open HobbesCore.TypeCodec (Bytes toLE fromLE)

mutual
/-- The types the model has a codec for: `()`, a primitive type of some
number of bytes, an array, a tuple or record, a variant. -/
inductive Ty where
  | unit
  | prim (k : Nat)
  | arr (e : Ty)
  | tup (ts : Tys)
  | var (ts : Tys)
inductive Tys where
  | nil
  | cons (t : Ty) (ts : Tys)
end

mutual
/-- A value: a primitive value is its bytes, a variant's the position of
its constructor and what it holds. -/
inductive V where
  | unit
  | prim (bs : Bytes)
  | arr (xs : Vs)
  | tup (xs : Vs)
  | con (c : Nat) (v : V)
inductive Vs where
  | nil
  | cons (v : V) (vs : Vs)
end

def Vs.length : Vs → Nat
  | .nil => 0
  | .cons _ vs => vs.length + 1

def Vs.replicate (v : V) : Nat → Vs
  | 0 => .nil
  | n + 1 => .cons v (Vs.replicate v n)

mutual
/-- Whether a value of the type takes no memory: `()`, and a tuple or
record of such. An array of them is sent as its length alone. -/
def Ty.empty : Ty → Bool
  | .unit => true
  | .tup ts => Tys.empty ts
  | _ => false
def Tys.empty : Tys → Bool
  | .nil => true
  | .cons t ts => t.empty && Tys.empty ts
end

mutual
/-- The one value of a type that takes no memory (`newArrayZ` makes an
array of them). -/
def Ty.blank : Ty → V
  | .tup ts => .tup (Tys.blank ts)
  | _ => .unit
def Tys.blank : Tys → Vs
  | .nil => .nil
  | .cons t ts => .cons t.blank (Tys.blank ts)
end

/-- The constructor at a position, if the variant has that many. -/
def Tys.nth : Tys → Nat → Option Ty
  | .nil, _ => none
  | .cons t _, 0 => some t
  | .cons _ ts, c + 1 => ts.nth c

/-- One more than the largest `long`: a length with the top bit set is
negative, and refused. -/
def longLimit : Nat := 2 ^ 63

/-- One more than the largest `int`: a tag with the top bit set is negative,
and is no position. -/
def intLimit : Nat := 2 ^ 31

theorem longLimit_le : longLimit ≤ 256 ^ 8 := by decide
theorem intLimit_le : intLimit ≤ 256 ^ 4 := by decide
attribute [irreducible] longLimit intLimit

mutual
/-- Whether a value is a value of a type that can be sent: its arrays are no
longer than `maxLen` allows for their elements (`maxBlockCodecArrayBytes`
over the size of an element) or than a `long` can say, and its constructors
are ones the variant has. -/
def V.has (maxLen : Ty → Nat) : V → Ty → Bool
  | .unit, .unit => true
  | .prim bs, .prim k => bs.length == k
  | .arr xs, .arr e =>
    Vs.allHas maxLen xs e && decide (xs.length ≤ maxLen e ∧ xs.length < longLimit)
  | .tup xs, .tup ts => Vs.has maxLen xs ts
  | .con c v, .var ts =>
    decide (c < intLimit) &&
      (match ts.nth c with
       | some t => V.has maxLen v t
       | none => false)
  | _, _ => false
/-- Each a value of the one type. -/
def Vs.allHas (maxLen : Ty → Nat) : Vs → Ty → Bool
  | .nil, _ => true
  | .cons v vs, e => V.has maxLen v e && Vs.allHas maxLen vs e
/-- Each a value of the type in its place. -/
def Vs.has (maxLen : Ty → Nat) : Vs → Tys → Bool
  | .nil, .nil => true
  | .cons v vs, .cons t ts => V.has maxLen v t && Vs.has maxLen vs ts
  | _, _ => false
end

mutual
/-- `writeTo`: the bytes a value is sent as. A primitive value is its
bytes; an array is its length in eight bytes and then its elements; a tuple
or record is its members one after another; a variant is the position of
its constructor in four bytes and then what it holds. -/
def enc : V → Bytes
  | .unit => []
  | .prim bs => bs
  | .arr xs => toLE 8 xs.length ++ encAll xs
  | .tup xs => encAll xs
  | .con c v => toLE 4 c ++ enc v
def encAll : Vs → Bytes
  | .nil => []
  | .cons v vs => enc v ++ encAll vs
end

/-- `readFromIntoArr`: `n` values, each read by `f`. -/
def readN (f : Bytes → Option (V × Bytes)) : Nat → Bytes → Option (Vs × Bytes)
  | 0, inp => some (.nil, inp)
  | n + 1, inp =>
    match f inp with
    | none => none
    | some (v, rest) =>
      match readN f n rest with
      | none => none
      | some (vs, rest) => some (.cons v vs, rest)

/-- `variantLiftTail`: a value of the rest of a variant, as a value of the
variant. -/
def liftTail : V → V
  | .con c v => .con (c + 1) v
  | v => v

mutual
/-- `readFrom`: the value at the front of some bytes, and the bytes after
it. `none` is a read that fails: the bytes run out, an array claims more
elements than `maxLen` allows (`fdReadBlockLen`), or a variant's tag is not
the position of one of its constructors (`fdRejectBlockTag`). -/
def dec (maxLen : Ty → Nat) : Ty → Bytes → Option (V × Bytes)
  | .unit, inp => some (.unit, inp)
  | .prim k, inp => if k ≤ inp.length then some (.prim (inp.take k), inp.drop k) else none
  | .arr e, inp =>
    if 8 ≤ inp.length then
      let n := fromLE (inp.take 8)
      if n < longLimit ∧ n ≤ maxLen e then
        if e.empty then some (.arr (Vs.replicate e.blank n), inp.drop 8)
        else
          match readN (dec maxLen e) n (inp.drop 8) with
          | none => none
          | some (xs, rest) => some (.arr xs, rest)
      else none
    else none
  | .tup ts, inp =>
    match decAll maxLen ts inp with
    | none => none
    | some (xs, rest) => some (.tup xs, rest)
  | .var ts, inp =>
    if 4 ≤ inp.length then
      let tg := fromLE (inp.take 4)
      if tg < intLimit then decVar maxLen ts tg (inp.drop 4) else none
    else none
/-- `readFromInto`, member by member. -/
def decAll (maxLen : Ty → Nat) : Tys → Bytes → Option (Vs × Bytes)
  | .nil, inp => some (.nil, inp)
  | .cons t ts, inp =>
    match dec maxLen t inp with
    | none => none
    | some (v, rest) =>
      match decAll maxLen ts rest with
      | none => none
      | some (vs, rest) => some (.cons v vs, rest)
/-- `readVarByTag`: the tag counts down the constructors to the one it is
the position of. -/
def decVar (maxLen : Ty → Nat) : Tys → Nat → Bytes → Option (V × Bytes)
  | .nil, _, _ => none
  | .cons t _, 0, inp =>
    match dec maxLen t inp with
    | none => none
    | some (v, rest) => some (.con 0 v, rest)
  | .cons _ ts, tg + 1, inp =>
    match decVar maxLen ts tg inp with
    | none => none
    | some (v, rest) => some (liftTail v, rest)
end

/-! ## Values that take no memory -/

variable (maxLen : Ty → Nat)

mutual
/-- A type that takes no memory has one value, and it is sent as no bytes. -/
theorem empty_v : ∀ (v : V) (t : Ty), t.empty = true → V.has maxLen v t = true →
    v = t.blank ∧ enc v = []
  | .unit, .unit, _, _ => ⟨rfl, rfl⟩
  | .tup xs, .tup ts, he, hh => by
    simp only [Ty.empty] at he
    simp only [V.has] at hh
    have ⟨a, b⟩ := empty_vs xs ts he hh
    exact ⟨by rw [a]; rfl, by simp [enc, b]⟩
  | .unit, .prim _, he, _ | .unit, .arr _, he, _ | .unit, .var _, he, _ => by
    simp [Ty.empty] at he
  | .unit, .tup _, _, hh => by simp [V.has] at hh
  | .prim _, .unit, _, hh | .prim _, .arr _, _, hh | .prim _, .tup _, _, hh
  | .prim _, .var _, _, hh => by simp [V.has] at hh
  | .prim _, .prim _, he, _ => by simp [Ty.empty] at he
  | .arr _, .unit, _, hh | .arr _, .prim _, _, hh | .arr _, .tup _, _, hh
  | .arr _, .var _, _, hh => by simp [V.has] at hh
  | .arr _, .arr _, he, _ => by simp [Ty.empty] at he
  | .tup _, .unit, _, hh | .tup _, .prim _, _, hh | .tup _, .arr _, _, hh
  | .tup _, .var _, _, hh => by simp [V.has] at hh
  | .con _ _, .unit, _, hh | .con _ _, .prim _, _, hh | .con _ _, .arr _, _, hh
  | .con _ _, .tup _, _, hh => by simp [V.has] at hh
  | .con _ _, .var _, he, _ => by simp [Ty.empty] at he
theorem empty_vs : ∀ (xs : Vs) (ts : Tys), Tys.empty ts = true → Vs.has maxLen xs ts = true →
    xs = Tys.blank ts ∧ encAll xs = []
  | .nil, .nil, _, _ => ⟨rfl, rfl⟩
  | .cons v vs, .cons t ts, he, hh => by
    simp only [Tys.empty, Bool.and_eq_true] at he
    simp only [Vs.has, Bool.and_eq_true] at hh
    have ⟨a, b⟩ := empty_v v t he.1 hh.1
    have ⟨c, d⟩ := empty_vs vs ts he.2 hh.2
    simp [Tys.blank, encAll, ← a, ← c, b, d]
  | .nil, .cons _ _, _, hh => by simp [Vs.has] at hh
  | .cons _ _, .nil, _, hh => by simp [Vs.has] at hh
end

theorem empty_all (e : Ty) (he : e.empty = true) : ∀ xs : Vs, Vs.allHas maxLen xs e = true →
    xs = Vs.replicate e.blank xs.length ∧ encAll xs = []
  | .nil, _ => ⟨rfl, rfl⟩
  | .cons v vs, hh => by
    simp only [Vs.allHas, Bool.and_eq_true] at hh
    have ⟨a, b⟩ := empty_v maxLen v e he hh.1
    have ⟨c, d⟩ := empty_all e he vs hh.2
    refine ⟨?_, by simp [encAll, b, d]⟩
    simp only [Vs.length, Vs.replicate]
    rw [← c, ← a]

/-! ## Reading what was written -/

theorem take_enc (a b : Bytes) (k : Nat) (h : a.length = k) :
    (a ++ b).take k = a ∧ (a ++ b).drop k = b ∧ k ≤ (a ++ b).length := by
  subst h
  simp

/-- The tag counts down to the constructor it was written for. -/
theorem decVar_enc : ∀ (ts : Tys) (c : Nat) (t : Ty) (v : V) (rest : Bytes),
    ts.nth c = some t → dec maxLen t (enc v ++ rest) = some (v, rest) →
    decVar maxLen ts c (enc v ++ rest) = some (.con c v, rest)
  | .nil, _, _, _, _, h, _ => by simp [Tys.nth] at h
  | .cons t' _, 0, t, v, rest, h, hd => by
    simp only [Tys.nth, Option.some.injEq] at h
    subst h
    simp only [decVar, hd]
  | .cons _ ts, c + 1, t, v, rest, h, hd => by
    simp only [Tys.nth] at h
    simp only [decVar, decVar_enc ts c t v rest h hd, liftTail]

mutual
/-- **What `writeTo` writes, `readFrom` reads back.** For a value of a type
that can be sent, reading at that type the bytes written for it, with
anything after them, gives the value and leaves what was after. -/
theorem dec_enc : ∀ (v : V) (t : Ty) (rest : Bytes), V.has maxLen v t = true →
    dec maxLen t (enc v ++ rest) = some (v, rest)
  | .unit, .unit, rest, _ => by simp [dec, enc]
  | .prim bs, .prim k, rest, hh => by
    simp only [V.has, beq_iff_eq] at hh
    have ⟨a, b, c⟩ := take_enc bs rest k hh
    simp only [dec, enc, a, b, if_pos c]
  | .arr xs, .arr e, rest, hh => by
    simp only [V.has, Bool.and_eq_true, decide_eq_true_eq] at hh
    have hl : fromLE (toLE 8 xs.length) = xs.length :=
      TypeCodec.fromLE_toLE 8 _ (Nat.lt_of_lt_of_le hh.2.2 longLimit_le)
    have ⟨a, b, c⟩ := take_enc (toLE 8 xs.length) (encAll xs ++ rest) 8 (by simp)
    rw [enc, List.append_assoc, dec, if_pos c]
    dsimp only
    rw [a, b, hl, if_pos ⟨hh.2.2, hh.2.1⟩]
    cases he : e.empty with
    | true =>
      have ⟨p, q⟩ := empty_all maxLen e he xs hh.1
      rw [if_pos rfl, q, List.nil_append, ← p]
    | false =>
      rw [if_neg (by simp), readN_enc xs e rest hh.1]
  | .tup xs, .tup ts, rest, hh => by
    simp only [V.has] at hh
    simp only [dec, enc, decAll_enc xs ts rest hh]
  | .con c v, .var ts, rest, hh => by
    simp only [V.has, Bool.and_eq_true, decide_eq_true_eq] at hh
    have hl : fromLE (toLE 4 c) = c := TypeCodec.fromLE_toLE 4 _ (Nat.lt_of_lt_of_le hh.1 intLimit_le)
    have ⟨a, b, d⟩ := take_enc (toLE 4 c) (enc v ++ rest) 4 (by simp)
    cases ht : ts.nth c with
    | none => simp [ht] at hh
    | some t =>
      have hv : V.has maxLen v t = true := by simpa [ht] using hh.2
      rw [enc, List.append_assoc, dec, if_pos d]
      dsimp only
      rw [a, b, hl, if_pos hh.1]
      exact decVar_enc maxLen ts c t v rest ht (dec_enc v t rest hv)
  | .unit, .prim _, _, hh | .unit, .arr _, _, hh | .unit, .tup _, _, hh
  | .unit, .var _, _, hh => by simp [V.has] at hh
  | .prim _, .unit, _, hh | .prim _, .arr _, _, hh | .prim _, .tup _, _, hh
  | .prim _, .var _, _, hh => by simp [V.has] at hh
  | .arr _, .unit, _, hh | .arr _, .prim _, _, hh | .arr _, .tup _, _, hh
  | .arr _, .var _, _, hh => by simp [V.has] at hh
  | .tup _, .unit, _, hh | .tup _, .prim _, _, hh | .tup _, .arr _, _, hh
  | .tup _, .var _, _, hh => by simp [V.has] at hh
  | .con _ _, .unit, _, hh | .con _ _, .prim _, _, hh | .con _ _, .arr _, _, hh
  | .con _ _, .tup _, _, hh => by simp [V.has] at hh
theorem decAll_enc : ∀ (xs : Vs) (ts : Tys) (rest : Bytes), Vs.has maxLen xs ts = true →
    decAll maxLen ts (encAll xs ++ rest) = some (xs, rest)
  | .nil, .nil, rest, _ => by simp [decAll, encAll]
  | .cons v vs, .cons t ts, rest, hh => by
    simp only [Vs.has, Bool.and_eq_true] at hh
    simp only [decAll, encAll, List.append_assoc, dec_enc v t _ hh.1, decAll_enc vs ts rest hh.2]
  | .nil, .cons _ _, _, hh => by simp [Vs.has] at hh
  | .cons _ _, .nil, _, hh => by simp [Vs.has] at hh
theorem readN_enc : ∀ (xs : Vs) (e : Ty) (rest : Bytes), Vs.allHas maxLen xs e = true →
    readN (dec maxLen e) xs.length (encAll xs ++ rest) = some (xs, rest)
  | .nil, _, rest, _ => by simp [readN, encAll, Vs.length]
  | .cons v vs, e, rest, hh => by
    simp only [Vs.allHas, Bool.and_eq_true] at hh
    simp only [readN, encAll, Vs.length, List.append_assoc, dec_enc v e _ hh.1,
      readN_enc vs e rest hh.2]
end

/-- Reading the bytes of one value leaves none. -/
theorem dec_enc_all (v : V) (t : Ty) (h : V.has maxLen v t = true) :
    dec maxLen t (enc v) = some (v, []) := by
  have := dec_enc maxLen v t [] h
  simpa using this

/-! ## What is read

The other direction: bytes that are read as a value are that value's bytes,
and the value is one of the type, with no array longer than the reader
allows. So no two runs of bytes are read as the same value, and nothing is
read that could not have been written. -/

theorem toLE_fromLE : ∀ bs : Bytes, toLE bs.length (fromLE bs) = bs
  | [] => rfl
  | b :: bs => by
    have hb : b.toNat < 256 := b.toNat_lt
    have h1 : (b.toNat + 256 * fromLE bs) % 256 = b.toNat := by omega
    have h2 : (b.toNat + 256 * fromLE bs) / 256 = fromLE bs := by omega
    simp only [List.length_cons, toLE, fromLE, h1, h2, toLE_fromLE bs, UInt8.ofNat_toNat]

mutual
/-- The one value of a type that takes no memory is a value of the type,
and is written as no bytes. -/
theorem blank_v : ∀ t : Ty, t.empty = true → V.has maxLen t.blank t = true ∧ enc t.blank = []
  | .unit, _ => ⟨rfl, rfl⟩
  | .tup ts, he => by
    simp only [Ty.empty] at he
    have ⟨a, b⟩ := blank_vs ts he
    exact ⟨by simpa [Ty.blank, V.has] using a, by simp [Ty.blank, enc, b]⟩
  | .prim _, he | .arr _, he | .var _, he => by simp [Ty.empty] at he
theorem blank_vs : ∀ ts : Tys, Tys.empty ts = true →
    Vs.has maxLen (Tys.blank ts) ts = true ∧ encAll (Tys.blank ts) = []
  | .nil, _ => ⟨rfl, rfl⟩
  | .cons t ts, he => by
    simp only [Tys.empty, Bool.and_eq_true] at he
    have ⟨a, b⟩ := blank_v t he.1
    have ⟨c, d⟩ := blank_vs ts he.2
    exact ⟨by simp [Tys.blank, Vs.has, a, c], by simp [Tys.blank, encAll, b, d]⟩
end

theorem replicate_blank (e : Ty) (he : e.empty = true) : ∀ n : Nat,
    Vs.allHas maxLen (Vs.replicate e.blank n) e = true ∧ (Vs.replicate e.blank n).length = n ∧
      encAll (Vs.replicate e.blank n) = []
  | 0 => ⟨rfl, rfl, rfl⟩
  | n + 1 => by
    have ⟨a, b⟩ := blank_v maxLen e he
    have ⟨c, d, f⟩ := replicate_blank e he n
    exact ⟨by simp [Vs.replicate, Vs.allHas, a, c], by simp [Vs.replicate, Vs.length, d],
      by simp [Vs.replicate, encAll, b, f]⟩

/-- Elements read one after another, by a reader that reads values of a
type from their bytes, are values of the type read from theirs. -/
theorem readN_spec {f : Bytes → Option (V × Bytes)} {e : Ty}
    (hf : ∀ (inp : Bytes) (v : V) (rest : Bytes), f inp = some (v, rest) →
      V.has maxLen v e = true ∧ inp = enc v ++ rest) :
    ∀ (n : Nat) (inp : Bytes) (xs : Vs) (rest : Bytes), readN f n inp = some (xs, rest) →
      Vs.allHas maxLen xs e = true ∧ xs.length = n ∧ inp = encAll xs ++ rest
  | 0, inp, xs, rest, h => by
    simp only [readN, Option.some.injEq, Prod.mk.injEq] at h
    obtain ⟨rfl, rfl⟩ := h
    exact ⟨rfl, rfl, rfl⟩
  | n + 1, inp, xs, rest, h => by
    simp only [readN] at h
    split at h
    · cases h
    · next v r1 hv =>
      split at h
      · cases h
      · next vs r2 hvs =>
        simp only [Option.some.injEq, Prod.mk.injEq] at h
        obtain ⟨rfl, rfl⟩ := h
        have ⟨a, b⟩ := hf inp v r1 hv
        have ⟨c, d, g⟩ := readN_spec hf n r1 vs r2 hvs
        exact ⟨by simp [Vs.allHas, a, c], by simp [Vs.length, d],
          by rw [b, g]; simp [encAll]⟩

mutual
/-- **What `readFrom` reads was written by `writeTo`.** Bytes that are read
as a value of a type are the bytes written for that value, followed by what
the read left; and the value is one of the type that can be sent, so none
of its arrays is longer than the reader allows. -/
theorem dec_spec : ∀ (t : Ty) (inp : Bytes) (v : V) (rest : Bytes),
    dec maxLen t inp = some (v, rest) → V.has maxLen v t = true ∧ inp = enc v ++ rest
  | .unit, inp, v, rest, h => by
    simp only [dec, Option.some.injEq, Prod.mk.injEq] at h
    obtain ⟨rfl, rfl⟩ := h
    exact ⟨rfl, rfl⟩
  | .prim k, inp, v, rest, h => by
    simp only [dec] at h
    split at h
    · next hk =>
      simp only [Option.some.injEq, Prod.mk.injEq] at h
      obtain ⟨rfl, rfl⟩ := h
      exact ⟨by simp [V.has, List.length_take, Nat.min_eq_left hk], by simp [enc]⟩
    · cases h
  | .arr e, inp, v, rest, h => by
    rw [dec] at h
    split at h
    · next h8 =>
      dsimp only at h
      have hlen : (inp.take 8).length = 8 := by simp [List.length_take, Nat.min_eq_left h8]
      have hpre : toLE 8 (fromLE (inp.take 8)) = inp.take 8 := by
        have := toLE_fromLE (inp.take 8)
        rw [hlen] at this
        exact this
      have hinp : inp = inp.take 8 ++ inp.drop 8 := (List.take_append_drop 8 inp).symm
      generalize fromLE (inp.take 8) = n at h hpre
      split at h
      · next hn =>
        split at h
        · next he =>
          simp only [Option.some.injEq, Prod.mk.injEq] at h
          obtain ⟨rfl, rfl⟩ := h
          have ⟨a, b, c⟩ := replicate_blank maxLen e he n
          refine ⟨?_, ?_⟩
          · simp only [V.has, a, b, Bool.true_and, decide_eq_true_eq]
            exact ⟨hn.2, hn.1⟩
          · rw [enc, b, c, hpre, List.append_nil]
            exact hinp
        · split at h
          · cases h
          · next xs r hr =>
            simp only [Option.some.injEq, Prod.mk.injEq] at h
            obtain ⟨rfl, rfl⟩ := h
            have ⟨a, b, c⟩ := readN_spec maxLen (fun i v r => dec_spec e i v r) n _ _ _ hr
            refine ⟨?_, ?_⟩
            · simp only [V.has, a, b, Bool.true_and, decide_eq_true_eq]
              exact ⟨hn.2, hn.1⟩
            · rw [enc, b, hpre, List.append_assoc, ← c]
              exact hinp
      · cases h
    · cases h
  | .tup ts, inp, v, rest, h => by
    simp only [dec] at h
    split at h
    · cases h
    · next xs r hr =>
      simp only [Option.some.injEq, Prod.mk.injEq] at h
      obtain ⟨rfl, rfl⟩ := h
      have ⟨a, b⟩ := decAll_spec ts inp _ _ hr
      exact ⟨by simpa [V.has] using a, by simpa [enc] using b⟩
  | .var ts, inp, v, rest, h => by
    rw [dec] at h
    split at h
    · next h4 =>
      dsimp only at h
      have hlen : (inp.take 4).length = 4 := by simp [List.length_take, Nat.min_eq_left h4]
      have hpre : toLE 4 (fromLE (inp.take 4)) = inp.take 4 := by
        have := toLE_fromLE (inp.take 4)
        rw [hlen] at this
        exact this
      have hinp : inp = inp.take 4 ++ inp.drop 4 := (List.take_append_drop 4 inp).symm
      generalize fromLE (inp.take 4) = tg at h hpre
      split at h
      · next htg =>
        obtain ⟨w, t, rfl, hnth, hw, hb⟩ := decVar_spec ts tg _ v rest h
        refine ⟨?_, ?_⟩
        · simp only [V.has, hnth, hw, Bool.and_true, decide_eq_true_eq]
          exact htg
        · rw [enc, hpre, List.append_assoc, ← hb]
          exact hinp
      · cases h
    · cases h
theorem decAll_spec : ∀ (ts : Tys) (inp : Bytes) (xs : Vs) (rest : Bytes),
    decAll maxLen ts inp = some (xs, rest) → Vs.has maxLen xs ts = true ∧ inp = encAll xs ++ rest
  | .nil, inp, xs, rest, h => by
    simp only [decAll, Option.some.injEq, Prod.mk.injEq] at h
    obtain ⟨rfl, rfl⟩ := h
    exact ⟨rfl, rfl⟩
  | .cons t ts, inp, xs, rest, h => by
    simp only [decAll] at h
    split at h
    · cases h
    · next v r1 hv =>
      split at h
      · cases h
      · next vs r2 hvs =>
        simp only [Option.some.injEq, Prod.mk.injEq] at h
        obtain ⟨rfl, rfl⟩ := h
        have ⟨a, b⟩ := dec_spec t inp v r1 hv
        have ⟨c, d⟩ := decAll_spec ts r1 vs r2 hvs
        exact ⟨by simp [Vs.has, a, c], by rw [b, d]; simp [encAll]⟩
theorem decVar_spec : ∀ (ts : Tys) (tg : Nat) (inp : Bytes) (v : V) (rest : Bytes),
    decVar maxLen ts tg inp = some (v, rest) →
      ∃ w t, v = .con tg w ∧ ts.nth tg = some t ∧ V.has maxLen w t = true ∧ inp = enc w ++ rest
  | .nil, _, _, _, _, h => by simp [decVar] at h
  | .cons t ts, 0, inp, v, rest, h => by
    simp only [decVar] at h
    split at h
    · cases h
    · next w r hw =>
      simp only [Option.some.injEq, Prod.mk.injEq] at h
      obtain ⟨rfl, rfl⟩ := h
      have ⟨a, b⟩ := dec_spec t inp w r hw
      exact ⟨w, t, rfl, rfl, a, b⟩
  | .cons t ts, tg + 1, inp, v, rest, h => by
    simp only [decVar] at h
    split at h
    · cases h
    · next u r hu =>
      simp only [Option.some.injEq, Prod.mk.injEq] at h
      obtain ⟨rfl, rfl⟩ := h
      obtain ⟨w, t', rfl, hnth, hw, hb⟩ := decVar_spec ts tg inp u r hu
      exact ⟨w, t', rfl, by simpa [Tys.nth] using hnth, hw, hb⟩
end

/-- Two runs of bytes that are read whole as the same value are the same
bytes: a value has one encoding. -/
theorem dec_inj {t : Ty} {a b : Bytes} {v : V} (ha : dec maxLen t a = some (v, []))
    (hb : dec maxLen t b = some (v, [])) : a = b := by
  rw [(dec_spec maxLen t a v [] ha).2, (dec_spec maxLen t b v [] hb).2]

/-- A read takes bytes from the front and leaves the rest as they were. -/
theorem dec_suffix {t : Ty} {inp rest : Bytes} {v : V} (h : dec maxLen t inp = some (v, rest)) :
    ∃ pre, inp = pre ++ rest :=
  ⟨enc v, (dec_spec maxLen t inp v rest h).2⟩

/-! ## No more elements than bytes

An array that is read holds no more elements than the bytes it was read
from, unless its elements take no memory: each element is at least a byte.
So what a read builds is bounded by what it was sent, as well as by the
limit. -/

mutual
/-- A type whose primitive types have a size. -/
def Ty.ok : Ty → Bool
  | .unit => true
  | .prim k => decide (0 < k)
  | .arr e => e.ok
  | .tup ts => Tys.ok ts
  | .var ts => Tys.ok ts
def Tys.ok : Tys → Bool
  | .nil => true
  | .cons t ts => t.ok && Tys.ok ts
end

mutual
/-- A value of a type that takes memory is written as at least one byte. -/
theorem enc_pos : ∀ (v : V) (t : Ty), V.has maxLen v t = true → t.ok = true →
    t.empty = false → 0 < (enc v).length
  | .unit, .unit, _, _, he => by simp [Ty.empty] at he
  | .prim bs, .prim k, hh, hk, _ => by
    simp only [V.has, beq_iff_eq] at hh
    simp only [Ty.ok, decide_eq_true_eq] at hk
    simp only [enc, hh]
    exact hk
  | .arr xs, .arr e, _, _, _ => by
    rw [enc, List.length_append, TypeCodec.toLE_length]
    omega
  | .tup xs, .tup ts, hh, hk, he => by
    simp only [V.has] at hh
    simp only [Ty.ok] at hk
    simp only [Ty.empty] at he
    simpa [enc] using encAll_pos xs ts hh hk he
  | .con c v, .var ts, _, _, _ => by
    rw [enc, List.length_append, TypeCodec.toLE_length]
    omega
  | .unit, .prim _, hh, _, _ | .unit, .arr _, hh, _, _ | .unit, .tup _, hh, _, _
  | .unit, .var _, hh, _, _ => by simp [V.has] at hh
  | .prim _, .unit, hh, _, _ | .prim _, .arr _, hh, _, _ | .prim _, .tup _, hh, _, _
  | .prim _, .var _, hh, _, _ => by simp [V.has] at hh
  | .arr _, .unit, hh, _, _ | .arr _, .prim _, hh, _, _ | .arr _, .tup _, hh, _, _
  | .arr _, .var _, hh, _, _ => by simp [V.has] at hh
  | .tup _, .unit, hh, _, _ | .tup _, .prim _, hh, _, _ | .tup _, .arr _, hh, _, _
  | .tup _, .var _, hh, _, _ => by simp [V.has] at hh
  | .con _ _, .unit, hh, _, _ | .con _ _, .prim _, hh, _, _ | .con _ _, .arr _, hh, _, _
  | .con _ _, .tup _, hh, _, _ => by simp [V.has] at hh
theorem encAll_pos : ∀ (xs : Vs) (ts : Tys), Vs.has maxLen xs ts = true → Tys.ok ts = true →
    Tys.empty ts = false → 0 < (encAll xs).length
  | .nil, .nil, _, _, he => by simp [Tys.empty] at he
  | .cons v vs, .cons t ts, hh, hk, he => by
    simp only [Vs.has, Bool.and_eq_true] at hh
    simp only [Tys.ok, Bool.and_eq_true] at hk
    simp only [encAll, List.length_append]
    cases h1 : t.empty with
    | false =>
      have := enc_pos v t hh.1 hk.1 h1
      omega
    | true =>
      have h2 : Tys.empty ts = false := by simpa [Tys.empty, h1] using he
      have := encAll_pos vs ts hh.2 hk.2 h2
      omega
  | .nil, .cons _ _, hh, _, _ => by simp [Vs.has] at hh
  | .cons _ _, .nil, hh, _, _ => by simp [Vs.has] at hh
end

theorem encAll_length_ge (e : Ty) (hk : e.ok = true) (he : e.empty = false) : ∀ xs : Vs,
    Vs.allHas maxLen xs e = true → xs.length ≤ (encAll xs).length
  | .nil, _ => Nat.zero_le _
  | .cons v vs, hh => by
    simp only [Vs.allHas, Bool.and_eq_true] at hh
    have := enc_pos maxLen v e hh.1 hk he
    have := encAll_length_ge e hk he vs hh.2
    simp only [Vs.length, encAll, List.length_append]
    omega

/-- **An array that is read has no more elements than the bytes it was read
from**, less the eight of its length, where its elements take memory. -/
theorem dec_arr_bound {e : Ty} {inp rest : Bytes} {xs : Vs} (hk : e.ok = true)
    (he : e.empty = false) (h : dec maxLen (.arr e) inp = some (.arr xs, rest)) :
    xs.length + 8 + rest.length ≤ inp.length := by
  have ⟨a, b⟩ := dec_spec maxLen (.arr e) inp (.arr xs) rest h
  simp only [V.has, Bool.and_eq_true] at a
  have := encAll_length_ge maxLen e hk he xs a.1
  rw [b, enc, List.length_append, List.length_append, TypeCodec.toLE_length]
  omega

end HobbesCore.BlockCodec
