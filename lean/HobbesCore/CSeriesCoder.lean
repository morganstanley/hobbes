/-
The arithmetic coder of compressed series (`include/hobbes/cfregion.H`) as a
coder of symbols to bits and back: the encoder `cwbitstream::write` and
`flush`, the decoder `crbitstream::reset`, `svalue` and `shift`, the tables
of `cumFreqState` and `dmodel0`, and how `compressFixedSet` codes a symbol
with them. The range arithmetic is that of `ArithRange.lean`, in the coder's
own `UInt32`.

Shown here: the key step, that a `value` inside the range the encoder
narrowed to gives a point that the table's lookup finds as the same symbol
(`svalue_finds`, `lookup_of_entry`); that the loops of `shift` and `write`
keep the same range and count the same bits (`loop_same_range`); the round
trip for any number of symbols and any model whose tables can be used
(`roundtrip`, flushed or not: `roundtrip_flushed`, `roundtrip_unflushed`);
and that the tables of the model of bytes can always be used, so that its
round trip holds, escapes included (`inv_check`, `initTable_valid`,
`dmodel0_roundtrip_flushed`, `dmodel0_roundtrip_unflushed`).

What is not shown is that the C++ is this model: that is by reading, and by
`difftest --cseriescoder`, which has the model code what the C++ coded and
decode what it decoded. `lean/README.md` lists what was read.
-/
import HobbesCore.ArithRange

namespace HobbesCore
namespace CSeries
open Arith

/-! ## The encoder -/

/-- `add0roll` and `add1roll`: a bit, and after it the opposite bit for each
turn that the range was inside the middle half. -/
def emit (b : Bool) (roll : Nat) : List Bool := b :: List.replicate roll (!b)

/-- The loop of `cwbitstream::write`, a bit in a turn (the C++ takes as many
turns at once as `high` has 0s at its top, or `low` 1s): the bits put, the
range and the count of bits owed that it leaves. -/
def encLoop : Nat → Coder → Nat → List Bool × Coder × Nat
  | 0, s, r => ([], s, r)
  | f + 1, s, r =>
    match settles s with
    | none => ([], s, r)
    | some d =>
      if d = cfourth then encLoop f (take (settle s d) false) (r + 1)
      else
        let x := encLoop f (take (settle s d) false) 0
        (emit (decide (d = chalf)) r ++ x.1, x.2)

/-- A symbol's part of an interval: `clow`, `chigh` and `cinterval`. -/
abbrev Part := UInt32 × UInt32 × UInt32

/-- The state stored with a batch: the range, and `roll`. -/
abbrev Enc := Coder × Nat

/-- `cwbitstream::write`. -/
def encPart (e : Enc) (p : Part) : List Bool × Enc :=
  encLoop 18 (narrow e.1 p.1 p.2.1 p.2.2) e.2

def encParts : Enc → List Part → List Bool × Enc
  | e, [] => ([], e)
  | e, p :: ps =>
    let x := encPart e p
    let y := encParts x.2 ps
    (x.1 ++ y.1, y.2)

/-- `cwbitstream::flush`: one more bit than is owed. -/
def flush (e : Enc) : List Bool := emit (decide (cfourth ≤ e.1.low)) (e.2 + 1)

/-- The state of a new batch. -/
def start : Enc := (⟨0, cmax, 0⟩, 0)

/-! ## The decoder -/

/-- The loop of `crbitstream::shift`, reading from a place in a stream of
bits: the state and the place that it leaves. -/
def decLoop : Nat → Coder → (Nat → Bool) → Nat → Coder × Nat
  | 0, s, _, p => (s, p)
  | f + 1, s, bits, p =>
    match settles s with
    | none => (s, p)
    | some d => decLoop f (take (settle s d) (bits p)) bits (p + 1)

/-- The loop of `crbitstream::reset`: `k` bits are shifted into `value`. -/
def load (bits : Nat → Bool) : Nat → Nat → UInt32 → UInt32
  | _, 0, v => v
  | p, k + 1, v => load bits (p + 1) k (((v <<< 1) ||| (if bits p then 1 else 0)) &&& cmax)

/-- The state that `reset` leaves. -/
def reset (bits : Nat → Bool) : Coder := ⟨0, cmax, load bits 0 16 0⟩

/-! ## Tables and symbols -/

/-- A `CModel`: its symbols in order, each with its frequency (the entries of
`cfreqs` are the sums of these). -/
abbrev Table := List (Nat × Nat)

/-- `cumFreqState::interval`. -/
def total : Table → Nat
  | [] => 0
  | p :: t => p.2 + total t

/-- `cumFreqState::find` for a symbol. -/
def entryOf (c : Nat) : Nat → Table → Option (Nat × Nat)
  | _, [] => none
  | acc, p :: t => if p.1 = c then some (acc, acc + p.2) else entryOf c (acc + p.2) t

/-- `cumFreqState::find` for a code point; `none` is where it throws. -/
def lookup (k : Nat) : Nat → Table → Option (Nat × Nat × Nat)
  | _, [] => none
  | acc, p :: t => if k < acc + p.2 then some (p.1, acc, acc + p.2) else lookup k (acc + p.2) t

/-- What `compressFixedSet::write` gives the coder for a symbol `c` of
`nsym` (`escRange`; the escape symbol is `nsym` itself). -/
def parts (nsym : Nat) (T : Table) (c : Nat) : List Part :=
  match entryOf c 0 T with
  | some (lo, hi) => [(UInt32.ofNat lo, UInt32.ofNat hi, UInt32.ofNat (total T))]
  | none =>
    match entryOf nsym 0 T with
    | some (lo, hi) =>
      [(UInt32.ofNat lo, UInt32.ofNat hi, UInt32.ofNat (total T)),
       (UInt32.ofNat c, UInt32.ofNat c + 1, UInt32.ofNat nsym)]
    | none => [(UInt32.ofNat c, UInt32.ofNat c + 1, UInt32.ofNat nsym)]

/-- A model: its state, the table it codes the next symbol with, and what a
coded symbol makes of it. -/
structure Model where
  σ : Type
  nsym : Nat
  table : σ → Table
  add : σ → Nat → σ

def encSyms (M : Model) : M.σ → Enc → List Nat → List Bool × Enc × M.σ
  | m, e, [] => ([], e, m)
  | m, e, c :: cs =>
    let x := encParts e (parts M.nsym (M.table m) c)
    let y := encSyms M (M.add m c) x.2 cs
    (x.1 ++ y.1, y.2)

/-- `compressFixedSet::read`, without the change to the model: the symbol,
and the state and place that are left. `none` is where it throws. -/
def decSym (M : Model) (m : M.σ) (d : Coder) (bits : Nat → Bool) (p : Nat) :
    Option (Nat × Coder × Nat) :=
  match lookup (svalue d (UInt32.ofNat (total (M.table m)))).toNat 0 (M.table m) with
  | none => none
  | some (s, lo, hi) =>
    let x := decLoop 18
      (narrow d (UInt32.ofNat lo) (UInt32.ofNat hi) (UInt32.ofNat (total (M.table m)))) bits p
    if s = M.nsym then
      let nc := svalue x.1 (UInt32.ofNat M.nsym)
      if M.nsym ≤ nc.toNat then none
      else some (nc.toNat, decLoop 18 (narrow x.1 nc (nc + 1) (UInt32.ofNat M.nsym)) bits x.2)
    else some (s, x)

/-- As many symbols as asked for, or those before the one that is refused. -/
def decSyms (M : Model) : Nat → M.σ → Coder → (Nat → Bool) → Nat →
    List Nat × Option (Coder × Nat × M.σ)
  | 0, m, d, _, p => ([], some (d, p, m))
  | k + 1, m, d, bits, p =>
    match decSym M m d bits p with
    | none => ([], none)
    | some (c, d', p') =>
      let r := decSyms M k (M.add m c) d' bits p'
      (c :: r.1, r.2)

/-- All of the bits of a batch that is flushed. -/
def encode (M : Model) (m : M.σ) (syms : List Nat) : List Bool :=
  (encSyms M m start syms).1 ++ flush (encSyms M m start syms).2.1

def decode (M : Model) (k : Nat) (m : M.σ) (bits : Nat → Bool) :
    List Nat × Option (Coder × Nat × M.σ) :=
  decSyms M k m (reset bits) bits 16

/-! ## The two loops keep the same range -/

theorem settles_cases {s : Coder} {d : UInt32} (h : settles s = some d) :
    d = 0 ∨ d = chalf ∨ d = cfourth := by
  unfold settles at h
  split at h
  · exact Or.inl (Option.some.inj h).symm
  · split at h
    · exact Or.inr (Or.inl (Option.some.inj h).symm)
    · split at h
      · exact Or.inr (Or.inr (Option.some.inj h).symm)
      · cases h

theorem settles_bit {s : Coder} {d : UInt32} (h : settles s = some d) (hm : d ≠ cfourth) :
    d.toNat = (decide (d = chalf)).toNat * 32768 := by
  rcases settles_cases h with rfl | rfl | rfl
  · decide
  · decide
  · exact absurd rfl hm

theorem encLoop_none {f : Nat} {s : Coder} {r : Nat} (h : settles s = none) :
    encLoop (f + 1) s r = ([], s, r) := by
  simp only [encLoop, h]

theorem encLoop_mid {f : Nat} {s : Coder} {r : Nat} (h : settles s = some cfourth) :
    encLoop (f + 1) s r = encLoop f (take (settle s cfourth) false) (r + 1) := by
  simp only [encLoop, h, if_true]

theorem encLoop_bit {f : Nat} {s : Coder} {r : Nat} {d : UInt32} (h : settles s = some d)
    (hm : d ≠ cfourth) :
    encLoop (f + 1) s r = (emit (decide (d = chalf)) r ++ (encLoop f (take (settle s d) false) 0).1,
      (encLoop f (take (settle s d) false) 0).2) := by
  simp only [encLoop, h, if_neg hm]

theorem decLoop_none {f : Nat} {s : Coder} {bits : Nat → Bool} {p : Nat} (h : settles s = none) :
    decLoop (f + 1) s bits p = (s, p) := by
  simp only [decLoop, h]

theorem decLoop_some {f : Nat} {s : Coder} {bits : Nat → Bool} {p : Nat} {d : UInt32}
    (h : settles s = some d) :
    decLoop (f + 1) s bits p = decLoop f (take (settle s d) (bits p)) bits (p + 1) := by
  simp only [decLoop, h]

theorem emit_length (b : Bool) (r : Nat) : (emit b r).length = r + 1 := by
  simp [emit]

theorem settles_with (s : Coder) (v : UInt32) : settles { s with value := v } = settles s := rfl

theorem narrow_with (s : Coder) (v cl ch ci : UInt32) :
    narrow { s with value := v } cl ch ci = { narrow s cl ch ci with value := v } := rfl

/-- Whatever bits the decoder reads and whatever its `value` is, the loop of
`shift` leaves the range that the loop of `write` leaves from the same range,
and has read as many bits as the encoder has put, counting those it owes. -/
theorem loop_same_range (bits : Nat → Bool) : ∀ (f : Nat) (s e : Coder) (r p : Nat),
    s.low = e.low → s.high = e.high →
    (decLoop f s bits p).1.low = (encLoop f e r).2.1.low ∧
    (decLoop f s bits p).1.high = (encLoop f e r).2.1.high ∧
    (decLoop f s bits p).2 + r = p + (encLoop f e r).1.length + (encLoop f e r).2.2 := by
  intro f
  induction f with
  | zero => intro s e r p hl hh; simp [decLoop, encLoop, hl, hh]
  | succ f ih =>
    intro s e r p hl hh
    have hset : settles s = settles e := by unfold settles; rw [hl, hh]
    cases hd : settles e with
    | none =>
      rw [decLoop_none (hset.trans hd), encLoop_none hd]
      simp [hl, hh]
    | some d =>
      rw [decLoop_some (hset.trans hd)]
      have hl' : (take (settle s d) (bits p)).low = (take (settle e d) false).low := by
        simp only [take, settle, hl]
      have hh' : (take (settle s d) (bits p)).high = (take (settle e d) false).high := by
        simp only [take, settle, hh]
      by_cases hm : d = cfourth
      · subst hm
        rw [encLoop_mid hd]
        obtain ⟨a, b, c⟩ := ih _ _ (r + 1) (p + 1) hl' hh'
        exact ⟨a, b, by omega⟩
      · rw [encLoop_bit hd hm]
        obtain ⟨a, b, c⟩ := ih _ _ 0 (p + 1) hl' hh'
        refine ⟨a, b, ?_⟩
        simp only [List.length_append, emit_length]
        omega

/-- The loop of `write` ends within 17 turns, and where it ends the range is
settled. -/
theorem encLoop_ends : ∀ (f : Nat) (s : Coder) (r : Nat), Ordered s →
    65536 < (s.high.toNat - s.low.toNat + 1) * 2 ^ f →
    settles (encLoop (f + 1) s r).2.1 = none ∧ Ordered (encLoop (f + 1) s r).2.1 := by
  intro f
  induction f with
  | zero => intro s r ho hw; unfold Ordered at ho; omega
  | succ n ih =>
    intro s r ho hw
    cases hd : settles s with
    | none => rw [encLoop_none hd]; exact ⟨hd, ho⟩
    | some d =>
      obtain ⟨o, hh, _, hdl, hl, hh2⟩ := settle_ok ho hd
      obtain ⟨o2, _, tl, th⟩ := take_ordered o hh false
      have hw2 : 65536 < ((take (settle s d) false).high.toNat -
          (take (settle s d) false).low.toNat + 1) * 2 ^ n := by
        rw [tl, th, hl, hh2]
        unfold Ordered at ho
        have e : 2 * (s.high.toNat - d.toNat) + 1 - 2 * (s.low.toNat - d.toNat) + 1 =
            (s.high.toNat - s.low.toNat + 1) * 2 := by omega
        rw [e, Nat.mul_assoc, ← Nat.pow_succ']
        exact hw
      by_cases hm : d = cfourth
      · subst hm
        rw [encLoop_mid hd]
        exact ih _ _ o2 hw2
      · rw [encLoop_bit hd hm]
        exact ih _ _ o2 hw2

theorem encPart_settled {s : Coder} {r : Nat} {cl ch ci : UInt32} (hs : Settled s)
    (hp : Sym cl ch ci) : Settled (encLoop 18 (narrow s cl ch ci) r).2.1 := by
  obtain ⟨on, _⟩ := narrow_settled hs hp
  have hw : 65536 < ((narrow s cl ch ci).high.toNat - (narrow s cl ch ci).low.toNat + 1) * 2 ^ 17 := by
    have : (2 : Nat) ^ 17 = 131072 := rfl
    rw [this]
    unfold Ordered at on
    omega
  obtain ⟨a, b⟩ := encLoop_ends 17 _ r on hw
  exact settled_of_none b a

/-! ## The bits of a stream as numbers -/

/-- `k` bits from a place, as a number. -/
def num (bits : Nat → Bool) : Nat → Nat → Nat
  | _, 0 => 0
  | p, k + 1 => (bits p).toNat * 2 ^ k + num bits (p + 1) k

theorem num_lt (bits : Nat → Bool) : ∀ (k p : Nat), num bits p k < 2 ^ k
  | 0, _ => by simp [num]
  | k + 1, p => by
    have h := num_lt bits k (p + 1)
    have hb : (bits p).toNat ≤ 1 := Bool.toNat_le _
    have hm : (bits p).toNat * 2 ^ k ≤ 1 * 2 ^ k := Nat.mul_le_mul hb (Nat.le_refl _)
    simp only [num, Nat.pow_succ]
    omega

theorem num_snoc (bits : Nat → Bool) : ∀ (k p : Nat),
    num bits p (k + 1) = 2 * num bits p k + (bits (p + k)).toNat
  | 0, p => by simp [num]
  | k + 1, p => by
    have h := num_snoc bits k (p + 1)
    have e : p + 1 + k = p + (k + 1) := by omega
    rw [e] at h
    show (bits p).toNat * 2 ^ (k + 1) + num bits (p + 1) (k + 1) =
      2 * ((bits p).toNat * 2 ^ k + num bits (p + 1) k) + (bits (p + (k + 1))).toNat
    rw [h, Nat.pow_succ, Nat.mul_add, ← Nat.mul_assoc, Nat.mul_comm 2 ((bits p).toNat * 2 ^ k)]
    omega

theorem num_zero (bits : Nat → Bool) : ∀ (k p : Nat), (∀ j, bits (p + j) = false) →
    num bits p k = 0
  | 0, _, _ => rfl
  | k + 1, p, h => by
    have h0 : bits p = false := h 0
    have := num_zero bits k (p + 1) (fun j => by have := h (1 + j); rwa [← Nat.add_assoc] at this)
    simp [num, h0, this]

theorem num15_head (bits : Nat → Bool) (p : Nat) :
    num bits p 15 = (bits p).toNat * 16384 + num bits (p + 1) 14 := rfl

theorem num15_last (bits : Nat → Bool) (p : Nat) :
    num bits p 15 = 2 * num bits p 14 + (bits (p + 14)).toNat := num_snoc bits 14 p

theorem num14_lt (bits : Nat → Bool) (p : Nat) : num bits p 14 < 16384 := num_lt bits 14 p

/-- What `reset` loads is the first 16 bits. -/
theorem load_toNat (bits : Nat → Bool) : ∀ (k p j : Nat) (v : UInt32), v.toNat < 2 ^ j →
    j + k ≤ 16 → (load bits p k v).toNat = v.toNat * 2 ^ k + num bits p k
  | 0, _, _, _, _, _ => by simp [load, num]
  | k + 1, p, j, v, hv, hj => by
    have hb : (if bits p then (1 : UInt32) else 0).toNat = (bits p).toNat := by
      cases bits p <;> rfl
    have hb1 : (bits p).toNat ≤ 1 := Bool.toNat_le _
    have hp : 2 ^ (j + 1) ≤ 2 ^ 16 := Nat.pow_le_pow_right (by omega) (by omega)
    have hs := shl1_toNat v (if bits p then 1 else 0) (by rw [hb]; exact hb1)
    rw [hb] at hs
    rw [Nat.pow_succ] at hp
    have hs' : (((v <<< 1) ||| (if bits p then 1 else 0)) &&& cmax).toNat =
        2 * v.toNat + (bits p).toNat := by rw [hs]; omega
    have ih := load_toNat bits k (p + 1) (j + 1)
      (((v <<< 1) ||| (if bits p then 1 else 0)) &&& cmax)
      (by rw [hs', Nat.pow_succ]; omega) (by omega)
    show (load bits (p + 1) k (((v <<< 1) ||| (if bits p then 1 else 0)) &&& cmax)).toNat =
      v.toNat * 2 ^ (k + 1) + ((bits p).toNat * 2 ^ k + num bits (p + 1) k)
    rw [ih, hs', Nat.add_mul, Nat.pow_succ, Nat.mul_comm 2 v.toNat, Nat.mul_assoc,
      Nat.mul_comm 2 (2 ^ k)]
    omega

/-- The stream goes on with the bits of a list. -/
def Agrees (bits : Nat → Bool) : Nat → List Bool → Prop
  | _, [] => True
  | n, b :: o => bits n = b ∧ Agrees bits (n + 1) o

/-- The bit at `n` is followed by `roll` of its opposite. -/
def Owed (bits : Nat → Bool) (n roll : Nat) : Prop :=
  ∀ j, j < roll → bits (n + 1 + j) = !bits n

/-- The `value` of a decoder whose encoder has put the bits before `n` and
owes `roll` more: the bit at `n`, and the 15 after those that are owed. -/
def dval (bits : Nat → Bool) (n roll : Nat) : Nat :=
  (bits n).toNat * 32768 + num bits (n + roll + 1) 15

theorem dval_lt (bits : Nat → Bool) (n r : Nat) : dval bits n r < 65536 := by
  have := num_lt bits 15 (n + r + 1)
  have hb : (bits n).toNat ≤ 1 := Bool.toNat_le _
  have h2 : (2 : Nat) ^ 15 = 32768 := rfl
  unfold dval
  omega

theorem agrees_append (bits : Nat → Bool) : ∀ (a b : List Bool) (n : Nat),
    Agrees bits n (a ++ b) ↔ Agrees bits n a ∧ Agrees bits (n + a.length) b
  | [], b, n => by simp [Agrees]
  | x :: a, b, n => by
    have := agrees_append bits a b (n + 1)
    have e : n + (a.length + 1) = n + 1 + a.length := by omega
    simp only [List.cons_append, Agrees, List.length_cons, this, e, and_assoc]

theorem agrees_replicate (bits : Nat → Bool) (b : Bool) : ∀ (r n : Nat),
    Agrees bits n (List.replicate r b) → ∀ j, j < r → bits (n + j) = b
  | 0, _, _, _, hj => by omega
  | r + 1, n, h, j, hj => by
    rw [List.replicate_succ] at h
    cases j with
    | zero => exact h.1
    | succ j =>
      have := agrees_replicate bits b r (n + 1) h.2 j (by omega)
      have e : n + (j + 1) = n + 1 + j := by omega
      rw [e]; exact this

theorem agrees_emit {bits : Nat → Bool} {n r : Nat} {b : Bool} (h : Agrees bits n (emit b r)) :
    bits n = b ∧ Owed bits n r := by
  refine ⟨h.1, fun j hj => ?_⟩
  rw [h.1]
  exact agrees_replicate bits (!b) r (n + 1) h.2 j hj

/-- A turn that the range is inside the middle half for. -/
theorem dval_mid {bits : Nat → Bool} {n r : Nat} (h : bits (n + 1 + r) = !bits n) :
    16384 ≤ dval bits n r ∧
      dval bits n (r + 1) = 2 * (dval bits n r - 16384) + (bits (n + r + 16)).toNat := by
  have e1 : n + (r + 1) + 1 = n + r + 1 + 1 := by omega
  have e2 : n + r + 1 + 1 + 14 = n + r + 16 := by omega
  have e3 : n + 1 + r = n + r + 1 := by omega
  have a := num15_head bits (n + r + 1)
  have b := num15_last bits (n + r + 1 + 1)
  have c := num14_lt bits (n + r + 1 + 1)
  rw [e2] at b
  rw [e3] at h
  unfold dval
  rw [e1, a, b, h]
  cases bits n <;> simp <;> omega

/-- A turn that settles a bit `b`, the bit at `n`. -/
theorem dval_bit {bits : Nat → Bool} {n r : Nat} :
    (bits n).toNat * 32768 ≤ dval bits n r ∧
      dval bits (n + (r + 1)) 0 =
        2 * (dval bits n r - (bits n).toNat * 32768) + (bits (n + r + 16)).toNat := by
  have e1 : n + (r + 1) + 0 + 1 = n + r + 1 + 1 := by omega
  have e2 : n + r + 1 + 1 + 14 = n + r + 16 := by omega
  have e3 : n + (r + 1) = n + r + 1 := by omega
  have a := num15_head bits (n + r + 1)
  have b := num15_last bits (n + r + 1 + 1)
  have c := num14_lt bits (n + r + 1 + 1)
  rw [e2] at b
  unfold dval
  rw [e1, e3, a, b]
  omega

/-- A turn of the loop of `shift`, on a `value` that the turn does not wrap. -/
theorem turn_value (s : Coder) (d : UInt32) (v v' : Nat) (bit : Bool)
    (hd : d.toNat ≤ v) (hv : v < 65536) (hv' : v' < 65536)
    (he : v' = 2 * (v - d.toNat) + bit.toNat) :
    take (settle { s with value := UInt32.ofNat v } d) bit =
      { take (settle s d) false with value := UInt32.ofNat v' } := by
  have hb : (if bit then (1 : UInt32) else 0).toNat = bit.toNat := by cases bit <;> rfl
  have hb1 : bit.toNat ≤ 1 := Bool.toNat_le _
  have hx : (((UInt32.ofNat v - d) <<< 1) ||| (if bit then 1 else 0)) &&& cmax =
      UInt32.ofNat v' := by
    apply UInt32.toNat_inj.mp
    rw [shl1_toNat _ _ (by rw [hb]; exact hb1), hb, UInt32.toNat_sub, UInt32.toNat_ofNat',
      UInt32.toNat_ofNat']
    have := d.toNat_lt
    omega
  show Coder.mk _ _ ((((UInt32.ofNat v - d) <<< 1) ||| (if bit then 1 else 0)) &&& cmax) = _
  rw [hx]
  rfl

/-- The loops of `write` and `shift`, side by side. If the stream goes on
with the bits that the loop of `write` puts, and after them is as an encoder
with the state it leaves needs (the bits it owes follow the next one), then
the same is true before the loop, the loop of `shift` goes from the one
`value` to the other and reads to where the encoder is, and a `value` inside
the range after the loop was inside it before. -/
theorem loop_sync (bits : Nat → Bool) : ∀ (f : Nat) (s : Coder) (r n : Nat) (o : List Bool)
    (t : Coder) (r' : Nat), Ordered s → encLoop f s r = (o, t, r') → Agrees bits n o →
    Owed bits (n + o.length) r' →
    Owed bits n r ∧
    decLoop f { s with value := UInt32.ofNat (dval bits n r) } bits (n + r + 16) =
      ({ t with value := UInt32.ofNat (dval bits (n + o.length) r') }, n + o.length + r' + 16) ∧
    (t.low.toNat ≤ dval bits (n + o.length) r' ∧ dval bits (n + o.length) r' ≤ t.high.toNat →
      s.low.toNat ≤ dval bits n r ∧ dval bits n r ≤ s.high.toNat) := by
  intro f
  induction f with
  | zero =>
    intro s r n o t r' _ he ha ho
    simp only [encLoop, Prod.mk.injEq] at he
    obtain ⟨rfl, rfl, rfl⟩ := he
    simp only [List.length_nil, Nat.add_zero] at ho ⊢
    exact ⟨ho, rfl, id⟩
  | succ f ih =>
    intro s r n o t r' hs he ha ho
    cases hd : settles s with
    | none =>
      rw [encLoop_none hd] at he
      simp only [Prod.mk.injEq] at he
      obtain ⟨rfl, rfl, rfl⟩ := he
      simp only [List.length_nil, Nat.add_zero] at ho ⊢
      exact ⟨ho, decLoop_none ((settles_with s _).trans hd), id⟩
    | some d =>
      obtain ⟨o1, hh, _, hdl, hl, hh2⟩ := settle_ok hs hd
      obtain ⟨o2, _, tl, th⟩ := take_ordered o1 hh false
      have hd' := (settles_with s (UInt32.ofNat (dval bits n r))).trans hd
      have hbit : (bits (n + r + 16)).toNat ≤ 1 := Bool.toNat_le _
      have hs' := hs
      unfold Ordered at hs'
      rw [decLoop_some hd']
      by_cases hm : d = cfourth
      · subst hm
        rw [encLoop_mid hd] at he
        obtain ⟨ow, dl, vi⟩ := ih _ (r + 1) n o t r' o2 he ha ho
        obtain ⟨m1, m2⟩ := dval_mid (ow r (by omega))
        have hc : cfourth.toNat = 16384 := rfl
        refine ⟨fun j hj => ow j (by omega), ?_, ?_⟩
        · rw [turn_value s cfourth (dval bits n r) (dval bits n (r + 1)) (bits (n + r + 16))
            (by rw [hc]; exact m1) (dval_lt _ _ _) (dval_lt _ _ _) (by rw [hc]; exact m2)]
          have e : n + (r + 1) + 16 = n + r + 16 + 1 := by omega
          rw [← e]
          exact dl
        · intro hpost
          have := vi hpost
          rw [tl, th, hl, hh2, hc] at this
          rw [hc] at hdl
          omega
      · rw [encLoop_bit hd hm] at he
        simp only [Prod.mk.injEq] at he
        obtain ⟨rfl, hx⟩ := he
        have hdn := settles_bit hd hm
        rw [agrees_append, emit_length] at ha
        obtain ⟨hb0, how⟩ := agrees_emit ha.1
        simp only [List.length_append, emit_length] at ho ⊢
        have ea : n + (r + 1 + (encLoop f (take (settle s d) false) 0).1.length) =
            n + (r + 1) + (encLoop f (take (settle s d) false) 0).1.length := by omega
        rw [ea] at ho ⊢
        obtain ⟨_, dl, vi⟩ := ih _ 0 (n + (r + 1)) _ t r' o2
          (by rw [← hx]) ha.2 ho
        obtain ⟨m1, m2⟩ := @dval_bit bits n r
        rw [hb0, ← hdn] at m1 m2
        refine ⟨how, ?_, ?_⟩
        · rw [turn_value s d (dval bits n r) (dval bits (n + (r + 1)) 0) (bits (n + r + 16))
            m1 (dval_lt _ _ _) (dval_lt _ _ _) m2]
          have e : n + (r + 1) + 0 + 16 = n + r + 16 + 1 := by omega
          rw [← e]
          exact dl
        · intro hpost
          have := vi hpost
          rw [tl, th, hl, hh2] at this
          omega

/-! ## The key step -/

/-- If the encoder narrows a settled range to a symbol's part of an interval,
then for every `value` inside the narrowed range, `svalue` gives a point of
the interval inside that part. -/
theorem svalue_finds {s : Coder} {cl ch ci : UInt32} (hs : Settled s) (hp : Sym cl ch ci)
    (v : UInt32) (hlo : (narrow s cl ch ci).low.toNat ≤ v.toNat)
    (hhi : v.toNat ≤ (narrow s cl ch ci).high.toNat) :
    cl.toNat ≤ (svalue { s with value := v } ci).toNat ∧
      (svalue { s with value := v } ci).toNat < ch.toNat := by
  have ho := hs.ordered
  obtain ⟨_, h1, h2, _, _⟩ := narrow_settled hs hp
  have hc1 : 1 ≤ ci.toNat := by have := hp.1; have := hp.2.1; omega
  have hwide : ci.toNat ≤ s.high.toNat - s.low.toNat + 1 := by
    have := settled_width hs; rw [width_toNat ho] at this; have := hp.2.2; omega
  have p1 := part_lt (s.high.toNat - s.low.toNat + 1) ci.toNat cl.toNat ch.toNat
    (by omega) hwide hp.1
  have hl := narrow_low_toNat ho hp
  have hh := narrow_high_toNat ho hp (Nat.le_trans (Nat.le_add_left 1 _) p1)
  have hoD : Ordered { s with value := v } := ho
  have hvD : ValueIn { s with value := v } := by
    unfold ValueIn
    show s.low.toNat ≤ v.toNat ∧ v.toNat ≤ s.high.toNat
    omega
  obtain ⟨_, he, _⟩ := svalue_exact hoD hvD hc1 hp.2.2
  rw [he]
  show cl.toNat ≤ ((v.toNat - s.low.toNat + 1) * ci.toNat - 1) / (s.high.toNat - s.low.toNat + 1) ∧
    ((v.toNat - s.low.toNat + 1) * ci.toNat - 1) / (s.high.toNat - s.low.toNat + 1) < ch.toNat
  rw [hl] at hlo
  rw [hh] at hhi
  unfold Ordered at ho
  have hR : 0 < s.high.toNat - s.low.toNat + 1 := by omega
  have ht1 : (s.high.toNat - s.low.toNat + 1) * cl.toNat / ci.toNat < v.toNat - s.low.toNat + 1 := by
    omega
  have ht2 : v.toNat - s.low.toNat + 1 ≤ (s.high.toNat - s.low.toNat + 1) * ch.toNat / ci.toNat := by
    omega
  have a1 := (Nat.div_lt_iff_lt_mul (by omega)).1 ht1
  have a2 := (Nat.le_div_iff_mul_le (by omega)).1 ht2
  constructor
  · rw [Nat.le_div_iff_mul_le hR, Nat.mul_comm cl.toNat]
    omega
  · rw [Nat.div_lt_iff_lt_mul hR, Nat.mul_comm ch.toNat]
    omega

/-- `write` and `shift` for a part, side by side: as `loop_sync`, and the
point that `svalue` gives before `shift` is inside the part. -/
theorem part_sync (bits : Nat → Bool) {s : Coder} {r n : Nat} {cl ch ci : UInt32}
    {o : List Bool} {t : Coder} {r' : Nat} (hs : Settled s) (hp : Sym cl ch ci)
    (he : encLoop 18 (narrow s cl ch ci) r = (o, t, r')) (ha : Agrees bits n o)
    (ho : Owed bits (n + o.length) r')
    (hv : t.low.toNat ≤ dval bits (n + o.length) r' ∧ dval bits (n + o.length) r' ≤ t.high.toNat) :
    Owed bits n r ∧
    (s.low.toNat ≤ dval bits n r ∧ dval bits n r ≤ s.high.toNat) ∧
    (cl.toNat ≤ (svalue { s with value := UInt32.ofNat (dval bits n r) } ci).toNat ∧
      (svalue { s with value := UInt32.ofNat (dval bits n r) } ci).toNat < ch.toNat) ∧
    decLoop 18 (narrow { s with value := UInt32.ofNat (dval bits n r) } cl ch ci) bits
        (n + r + 16) =
      ({ t with value := UInt32.ofNat (dval bits (n + o.length) r') }, n + o.length + r' + 16) := by
  obtain ⟨on, h1, h2, _, _⟩ := narrow_settled hs hp
  obtain ⟨ow, dl, vi⟩ := loop_sync bits 18 _ r n o t r' on he ha ho
  have hin := vi hv
  have hlt := dval_lt bits n r
  have hof : (UInt32.ofNat (dval bits n r)).toNat = dval bits n r := by
    rw [UInt32.toNat_ofNat']; omega
  rw [narrow_with]
  refine ⟨ow, by omega, ?_, dl⟩
  exact svalue_finds hs hp _ (by rw [hof]; exact hin.1) (by rw [hof]; exact hin.2)

/-! ## Tables -/

/-- A table that the coder can use for the symbols below `nsym`: no entry
is empty, the interval is no more than a fourth of the code space, and a
symbol that has no entry can be escaped. -/
def Valid (nsym : Nat) (T : Table) : Prop :=
  (∀ p ∈ T, 0 < p.2) ∧ total T ≤ 16384 ∧
    (∀ c, c < nsym → entryOf c 0 T = none → entryOf nsym 0 T ≠ none)

theorem entryOf_spec (c : Nat) : ∀ (T : Table) (acc lo hi : Nat), (∀ p ∈ T, 0 < p.2) →
    entryOf c acc T = some (lo, hi) → acc ≤ lo ∧ lo < hi ∧ hi ≤ acc + total T
  | [], _, _, _, _, h => by simp [entryOf] at h
  | p :: T, acc, lo, hi, hw, h => by
    have hw0 : 0 < p.2 := hw p (List.mem_cons_self ..)
    simp only [entryOf] at h
    simp only [total]
    split at h
    · simp only [Option.some.injEq, Prod.mk.injEq] at h
      omega
    · have := entryOf_spec c T (acc + p.2) lo hi (fun q hq => hw q (List.mem_cons_of_mem _ hq)) h
      omega

/-- The lookup of a point inside a symbol's part finds that symbol. -/
theorem lookup_of_entry (c k : Nat) : ∀ (T : Table) (acc lo hi : Nat), (∀ p ∈ T, 0 < p.2) →
    entryOf c acc T = some (lo, hi) → lo ≤ k → k < hi → lookup k acc T = some (c, lo, hi)
  | [], _, _, _, _, h, _, _ => by simp [entryOf] at h
  | p :: T, acc, lo, hi, hw, h, h1, h2 => by
    simp only [entryOf] at h
    simp only [lookup]
    split at h
    · rename_i hpc
      simp only [Option.some.injEq, Prod.mk.injEq] at h
      obtain ⟨rfl, rfl⟩ := h
      rw [if_pos h2, hpc]
    · have hw' : ∀ q ∈ T, 0 < q.2 := fun q hq => hw q (List.mem_cons_of_mem _ hq)
      have := (entryOf_spec c T (acc + p.2) lo hi hw' h).1
      rw [if_neg (by omega)]
      exact lookup_of_entry c k T (acc + p.2) lo hi hw' h h1 h2

theorem entryOf_of_mem (c : Nat) : ∀ (T : Table) (acc : Nat), (∃ p ∈ T, p.1 = c) →
    entryOf c acc T ≠ none
  | [], _, ⟨_, hp, _⟩ => by simp at hp
  | q :: T, acc, ⟨p, hp, hc⟩ => by
    simp only [entryOf]
    split
    · simp
    · rename_i hq
      rcases List.mem_cons.1 hp with rfl | hp
      · exact absurd hc hq
      · exact entryOf_of_mem c T _ ⟨p, hp, hc⟩

theorem ofNat_toNat {x : Nat} (h : x ≤ 16384) : (UInt32.ofNat x).toNat = x := by
  rw [UInt32.toNat_ofNat']; omega

/-- Each part that a symbol is coded with is one that the coder can take. -/
theorem parts_sym {nsym : Nat} {T : Table} {c : Nat} (hT : Valid nsym T) (hc : c < nsym)
    (hn : nsym ≤ 256) : ∀ p ∈ parts nsym T c, Sym p.1 p.2.1 p.2.2 := by
  have hE : Sym (UInt32.ofNat c) (UInt32.ofNat c + 1) (UInt32.ofNat nsym) :=
    sym_escape (by rw [ofNat_toNat (by omega), ofNat_toNat (by omega)]; exact hc)
      (by rw [ofNat_toNat (by omega)]; exact hn)
  have hP : ∀ x lo hi, entryOf x 0 T = some (lo, hi) →
      Sym (UInt32.ofNat lo) (UInt32.ofNat hi) (UInt32.ofNat (total T)) := by
    intro x lo hi h
    obtain ⟨_, a, b⟩ := entryOf_spec x T 0 lo hi hT.1 h
    exact sym_of_bounds a (by omega) hT.2.1
  intro p hp
  unfold parts at hp
  split at hp
  · rename_i lo hi h1
    rw [List.mem_singleton] at hp
    subst hp
    exact hP _ _ _ h1
  · split at hp
    · rename_i lo hi h2
      simp only [List.mem_cons, List.not_mem_nil, or_false] at hp
      rcases hp with rfl | rfl
      · exact hP _ _ _ h2
      · exact hE
    · rw [List.mem_singleton] at hp
      subst hp
      exact hE

theorem encParts_settled : ∀ (ps : List Part) (s : Coder) (r : Nat),
    (∀ p ∈ ps, Sym p.1 p.2.1 p.2.2) → Settled s → Settled (encParts (s, r) ps).2.1
  | [], _, _, _, hs => hs
  | p :: ps, s, r, hp, hs => by
    have h1 : Settled (encLoop 18 (narrow s p.1 p.2.1 p.2.2) r).2.1 :=
      encPart_settled hs (hp p (List.mem_cons_self ..))
    exact encParts_settled ps _ _ (fun q hq => hp q (List.mem_cons_of_mem _ hq)) h1

/-! ## The round trip -/

/-- A symbol, side by side: `compressFixedSet::read` gives the symbol that
`compressFixedSet::write` was given, through the escape if it has no entry. -/
theorem sym_sync (M : Model) (bits : Nat → Bool) {m : M.σ} {s : Coder} {r n c : Nat}
    {o : List Bool} {t : Coder} {r' : Nat} (hn : M.nsym ≤ 256)
    (hT : Valid M.nsym (M.table m)) (hc : c < M.nsym) (hs : Settled s)
    (he : encParts (s, r) (parts M.nsym (M.table m) c) = (o, (t, r')))
    (ha : Agrees bits n o) (ho : Owed bits (n + o.length) r')
    (hv : t.low.toNat ≤ dval bits (n + o.length) r' ∧ dval bits (n + o.length) r' ≤ t.high.toNat) :
    Owed bits n r ∧
    (s.low.toNat ≤ dval bits n r ∧ dval bits n r ≤ s.high.toNat) ∧
    decSym M m { s with value := UInt32.ofNat (dval bits n r) } bits (n + r + 16) =
      some (c, { t with value := UInt32.ofNat (dval bits (n + o.length) r') },
        n + o.length + r' + 16) := by
  have hsym := parts_sym hT hc hn
  have h16 := hT.2.1
  cases h1 : entryOf c 0 (M.table m) with
  | some lh =>
    obtain ⟨lo, hi⟩ := lh
    obtain ⟨_, hlh, hhi⟩ := entryOf_spec c _ 0 lo hi hT.1 h1
    have hp : parts M.nsym (M.table m) c =
        [(UInt32.ofNat lo, UInt32.ofNat hi, UInt32.ofNat (total (M.table m)))] := by
      simp only [parts, h1]
    rw [hp] at he hsym
    have hS : Sym (UInt32.ofNat lo) (UInt32.ofNat hi) (UInt32.ofNat (total (M.table m))) :=
      hsym _ (List.mem_singleton.2 rfl)
    simp only [encParts, encPart, List.append_nil] at he
    obtain ⟨ow, hin, ⟨k1, k2⟩, dl⟩ := part_sync bits hs hS he ha ho hv
    rw [ofNat_toNat (by omega)] at k1 k2
    refine ⟨ow, hin, ?_⟩
    unfold decSym
    rw [lookup_of_entry c _ _ 0 lo hi hT.1 h1 k1 k2]
    simp only [if_neg (Nat.ne_of_lt hc)]
    rw [dl]
  | none =>
    cases h2 : entryOf M.nsym 0 (M.table m) with
    | none => exact absurd h2 (hT.2.2 c hc h1)
    | some lh =>
      obtain ⟨lo, hi⟩ := lh
      obtain ⟨_, hlh, hhi⟩ := entryOf_spec M.nsym _ 0 lo hi hT.1 h2
      have hp : parts M.nsym (M.table m) c =
          [(UInt32.ofNat lo, UInt32.ofNat hi, UInt32.ofNat (total (M.table m))),
           (UInt32.ofNat c, UInt32.ofNat c + 1, UInt32.ofNat M.nsym)] := by
        simp only [parts, h1, h2]
      rw [hp] at he hsym
      have hS1 : Sym (UInt32.ofNat lo) (UInt32.ofNat hi) (UInt32.ofNat (total (M.table m))) :=
        hsym _ (List.mem_cons_self ..)
      have hS2 : Sym (UInt32.ofNat c) (UInt32.ofNat c + 1) (UInt32.ofNat M.nsym) :=
        hsym _ (List.mem_cons_of_mem _ (List.mem_singleton.2 rfl))
      simp only [encParts, encPart, List.append_nil] at he
      cases hx : encLoop 18 (narrow s (UInt32.ofNat lo) (UInt32.ofNat hi)
          (UInt32.ofNat (total (M.table m)))) r with
      | mk o1 e1 =>
        obtain ⟨t1, r1⟩ := e1
        rw [hx] at he
        cases hy : encLoop 18 (narrow t1 (UInt32.ofNat c) (UInt32.ofNat c + 1)
            (UInt32.ofNat M.nsym)) r1 with
        | mk o2 e2 =>
          obtain ⟨t2, r2⟩ := e2
          rw [hy] at he
          simp only [Prod.mk.injEq] at he
          obtain ⟨rfl, rfl, rfl⟩ := he
          have hs1 : Settled t1 := by
            have := encPart_settled (r := r) hs hS1
            rw [hx] at this
            exact this
          rw [agrees_append] at ha
          simp only [List.length_append] at ho hv ⊢
          rw [← Nat.add_assoc] at ho hv ⊢
          obtain ⟨ow2, hin2, ⟨j1, j2⟩, dl2⟩ := part_sync bits hs1 hS2 hy ha.2 ho hv
          obtain ⟨ow1, hin1, ⟨k1, k2⟩, dl1⟩ := part_sync bits hs hS1 hx ha.1 ow2 hin2
          rw [ofNat_toNat (by omega)] at k1 k2
          have hc1 : (UInt32.ofNat c + 1).toNat = c + 1 := by
            rw [UInt32.toNat_add, ofNat_toNat (by omega)]
            have : (1 : UInt32).toNat = 1 := rfl
            omega
          rw [ofNat_toNat (by omega)] at j1
          rw [hc1] at j2
          have hnc : svalue { t1 with value := UInt32.ofNat (dval bits (n + o1.length) r1) }
              (UInt32.ofNat M.nsym) = UInt32.ofNat c := by
            apply UInt32.toNat_inj.mp
            rw [ofNat_toNat (by omega)]
            omega
          refine ⟨ow1, hin1, ?_⟩
          unfold decSym
          rw [lookup_of_entry M.nsym _ _ 0 lo hi hT.1 h2 k1 k2]
          simp only [if_true]
          rw [dl1]
          simp only [hnc]
          rw [ofNat_toNat (by omega), if_neg (by omega), dl2]

/-- Any number of symbols, side by side. `I` is what is true of every state
of the model that coding reaches. -/
theorem syms_sync (M : Model) (I : M.σ → Prop) (hn : M.nsym ≤ 256)
    (hadd : ∀ m c, I m → c < M.nsym → I (M.add m c))
    (hval : ∀ m, I m → Valid M.nsym (M.table m)) (bits : Nat → Bool) :
    ∀ (syms : List Nat) (m : M.σ) (s : Coder) (r n : Nat) (o : List Bool) (t : Coder) (r' : Nat)
      (m' : M.σ), I m → (∀ c ∈ syms, c < M.nsym) → Settled s →
      encSyms M m (s, r) syms = (o, (t, r'), m') → Agrees bits n o →
      Owed bits (n + o.length) r' →
      (t.low.toNat ≤ dval bits (n + o.length) r' ∧ dval bits (n + o.length) r' ≤ t.high.toNat) →
      decSyms M syms.length m { s with value := UInt32.ofNat (dval bits n r) } bits (n + r + 16) =
        (syms, some ({ t with value := UInt32.ofNat (dval bits (n + o.length) r') },
          n + o.length + r' + 16, m')) ∧
      Owed bits n r ∧ (s.low.toNat ≤ dval bits n r ∧ dval bits n r ≤ s.high.toNat) := by
  intro syms
  induction syms with
  | nil =>
    intro m s r n o t r' m' _ _ _ he _ ho hv
    simp only [encSyms, Prod.mk.injEq] at he
    obtain ⟨rfl, ⟨rfl, rfl⟩, rfl⟩ := he
    simp only [List.length_nil, Nat.add_zero] at ho hv ⊢
    exact ⟨rfl, ho, hv⟩
  | cons c cs ih =>
    intro m s r n o t r' m' hI hc hs he ha ho hv
    have hcn : c < M.nsym := hc c (List.mem_cons_self ..)
    have hT := hval m hI
    simp only [encSyms] at he
    cases hx : encParts (s, r) (parts M.nsym (M.table m) c) with
    | mk o1 e1 =>
      obtain ⟨t1, r1⟩ := e1
      rw [hx] at he
      cases hy : encSyms M (M.add m c) (t1, r1) cs with
      | mk o2 e2 =>
        obtain ⟨⟨t2, r2⟩, m2⟩ := e2
        rw [hy] at he
        simp only [Prod.mk.injEq] at he
        obtain ⟨rfl, ⟨rfl, rfl⟩, rfl⟩ := he
        have hs1 : Settled t1 := by
          have := encParts_settled _ s r (parts_sym hT hcn hn) hs
          rw [hx] at this
          exact this
        rw [agrees_append] at ha
        simp only [List.length_append] at ho hv ⊢
        rw [← Nat.add_assoc] at ho hv ⊢
        obtain ⟨d2, ow2, hin2⟩ := ih (M.add m c) t1 r1 (n + o1.length) o2 t2 r2 m2
          (hadd m c hI hcn) (fun x hx => hc x (List.mem_cons_of_mem _ hx)) hs1 hy ha.2 ho hv
        obtain ⟨ow1, hin1, d1⟩ := sym_sync M bits hn hT hcn hs hx ha.1 ow2 hin2
        refine ⟨?_, ow1, hin1⟩
        simp only [List.length_cons, decSyms, d1, d2]

theorem start_dval (bits : Nat → Bool) :
    reset bits = { start.1 with value := UInt32.ofNat (dval bits 0 0) } := by
  have h := load_toNat bits 16 0 0 0 (by decide) (by omega)
  have h0 : (0 : UInt32).toNat = 0 := rfl
  rw [h0, Nat.zero_mul, Nat.zero_add] at h
  have e : load bits 0 16 0 = UInt32.ofNat (dval bits 0 0) := by
    apply UInt32.toNat_inj.mp
    have hl := dval_lt bits 0 0
    have hd : num bits 0 16 = dval bits 0 0 := rfl
    rw [h, UInt32.toNat_ofNat', hd]
    omega
  unfold reset
  rw [e]
  rfl

theorem start_settled : Settled start.1 := reset_settled 0

/-- The round trip. If a stream starts with the bits that the encoder puts
for some symbols, and goes on as an encoder with the state they leave needs
(the bit at the end is followed by as many of its opposite as are owed, and
the 16 bits that the decoder then holds are inside the range), then the
decoder reads those symbols from it, and ends with the encoder's range, at
the encoder's place and with the encoder's model. -/
theorem roundtrip (M : Model) (I : M.σ → Prop) (hn : M.nsym ≤ 256)
    (hadd : ∀ m c, I m → c < M.nsym → I (M.add m c))
    (hval : ∀ m, I m → Valid M.nsym (M.table m)) (m : M.σ) (hI : I m) (syms : List Nat)
    (hc : ∀ c ∈ syms, c < M.nsym) (bits : Nat → Bool)
    (ha : Agrees bits 0 (encSyms M m start syms).1)
    (ho : Owed bits (encSyms M m start syms).1.length (encSyms M m start syms).2.1.2)
    (hv : (encSyms M m start syms).2.1.1.low.toNat ≤
        dval bits (encSyms M m start syms).1.length (encSyms M m start syms).2.1.2 ∧
      dval bits (encSyms M m start syms).1.length (encSyms M m start syms).2.1.2 ≤
        (encSyms M m start syms).2.1.1.high.toNat) :
    decode M syms.length m bits =
      (syms, some ({ (encSyms M m start syms).2.1.1 with
          value := UInt32.ofNat (dval bits (encSyms M m start syms).1.length
            (encSyms M m start syms).2.1.2) },
        (encSyms M m start syms).1.length + (encSyms M m start syms).2.1.2 + 16,
        (encSyms M m start syms).2.2)) := by
  have h := (syms_sync M I hn hadd hval bits syms m start.1 0 0 _ _ _ _ hI hc start_settled rfl
    (by simpa using ha) (by simpa using ho) (by simpa using hv)).1
  unfold decode
  rw [start_dval]
  simpa using h

/-- What `flush` puts is enough, whatever follows it. -/
theorem flush_post {bits : Nat → Bool} {t : Coder} {r n : Nat} (hs : Settled t)
    (ha : Agrees bits n (flush (t, r))) :
    Owed bits n r ∧ (t.low.toNat ≤ dval bits n r ∧ dval bits n r ≤ t.high.toNat) := by
  obtain ⟨hb, ow⟩ := agrees_emit ha
  have h1 := ow r (by omega)
  have e : n + 1 + r = n + r + 1 := by omega
  rw [e] at h1
  have a := num15_head bits (n + r + 1)
  have c := num14_lt bits (n + r + 1 + 1)
  refine ⟨fun j hj => ow j (by omega), ?_⟩
  unfold dval
  rw [a, h1, hb]
  unfold Settled at hs
  by_cases hl : cfourth ≤ t.low
  · have hl' := hl
    rw [UInt32.le_iff_toNat_le, cfourth_toNat] at hl'
    simp only [hl, decide_true, Bool.toNat_true, Bool.not_true, Bool.toNat_false]
    omega
  · have hl' := hl
    rw [UInt32.le_iff_toNat_le, cfourth_toNat] at hl'
    simp only [hl, decide_false, Bool.toNat_true, Bool.not_false, Bool.toNat_false]
    omega

/-- So is a 1 and then only 0s. -/
theorem middle_post {bits : Nat → Bool} {t : Coder} {r n : Nat} (hs : Settled t)
    (h1 : bits n = true) (h0 : ∀ j, bits (n + 1 + j) = false) :
    Owed bits n r ∧ (t.low.toNat ≤ dval bits n r ∧ dval bits n r ≤ t.high.toNat) := by
  have z := num_zero bits 15 (n + r + 1) (fun j => by
    have := h0 (r + j)
    have e : n + 1 + (r + j) = n + r + 1 + j := by omega
    rwa [e] at this)
  refine ⟨fun j _ => by rw [h0 j, h1]; rfl, ?_⟩
  unfold dval
  rw [z, h1]
  unfold Settled at hs
  simp only [Bool.toNat_true]
  omega

theorem encSyms_settled (M : Model) (I : M.σ → Prop) (hn : M.nsym ≤ 256)
    (hadd : ∀ m c, I m → c < M.nsym → I (M.add m c))
    (hval : ∀ m, I m → Valid M.nsym (M.table m)) :
    ∀ (syms : List Nat) (m : M.σ) (s : Coder) (r : Nat), I m → (∀ c ∈ syms, c < M.nsym) →
      Settled s → Settled (encSyms M m (s, r) syms).2.1.1
  | [], _, _, _, _, _, hs => hs
  | c :: cs, m, s, r, hI, hc, hs => by
    have hcn : c < M.nsym := hc c (List.mem_cons_self ..)
    have h1 := encParts_settled _ s r (parts_sym (hval m hI) hcn hn) hs
    exact encSyms_settled M I hn hadd hval cs (M.add m c) _ _ (hadd m c hI hcn)
      (fun x hx => hc x (List.mem_cons_of_mem _ hx)) h1

/-- The round trip of a batch that is flushed: whatever follows its bits,
the decoder reads the symbols that were coded. -/
theorem roundtrip_flushed (M : Model) (I : M.σ → Prop) (hn : M.nsym ≤ 256)
    (hadd : ∀ m c, I m → c < M.nsym → I (M.add m c))
    (hval : ∀ m, I m → Valid M.nsym (M.table m)) (m : M.σ) (hI : I m) (syms : List Nat)
    (hc : ∀ c ∈ syms, c < M.nsym) (bits : Nat → Bool) (ha : Agrees bits 0 (encode M m syms)) :
    (decode M syms.length m bits).1 = syms ∧
      ((decode M syms.length m bits).2.map (fun x => x.2.2)) =
        some (encSyms M m start syms).2.2 := by
  unfold encode at ha
  rw [agrees_append] at ha
  have hs := encSyms_settled M I hn hadd hval syms m start.1 0 hI hc start_settled
  obtain ⟨ow, hv⟩ := flush_post (r := (encSyms M m start syms).2.1.2) hs ha.2
  simp only [Nat.zero_add] at ow hv
  rw [roundtrip M I hn hadd hval m hI syms hc bits ha.1 ow hv]
  exact ⟨rfl, rfl⟩

/-- The round trip of a batch that is not flushed, as a reader takes it:
after the bits that were put, a 1 and then only 0s. -/
theorem roundtrip_unflushed (M : Model) (I : M.σ → Prop) (hn : M.nsym ≤ 256)
    (hadd : ∀ m c, I m → c < M.nsym → I (M.add m c))
    (hval : ∀ m, I m → Valid M.nsym (M.table m)) (m : M.σ) (hI : I m) (syms : List Nat)
    (hc : ∀ c ∈ syms, c < M.nsym) (bits : Nat → Bool)
    (ha : Agrees bits 0 (encSyms M m start syms).1)
    (h1 : bits (encSyms M m start syms).1.length = true)
    (h0 : ∀ j, bits ((encSyms M m start syms).1.length + 1 + j) = false) :
    (decode M syms.length m bits).1 = syms ∧
      ((decode M syms.length m bits).2.map (fun x => x.2.2)) =
        some (encSyms M m start syms).2.2 := by
  have hs := encSyms_settled M I hn hadd hval syms m start.1 0 hI hc start_settled
  obtain ⟨ow, hv⟩ := middle_post (r := (encSyms M m start syms).2.1.2) hs h1 h0
  rw [roundtrip M I hn hadd hval m hI syms hc bits ha ow hv]
  exact ⟨rfl, rfl⟩

/-- A table that does not change (`Model` with a state of one value). -/
def fixed (nsym : Nat) (T : Table) : Model :=
  { σ := Unit, nsym := nsym, table := fun _ => T, add := fun _ _ => () }

theorem fixed_roundtrip (nsym : Nat) (T : Table) (hn : nsym ≤ 256) (hT : Valid nsym T)
    (syms : List Nat) (hc : ∀ c ∈ syms, c < nsym) (bits : Nat → Bool)
    (ha : Agrees bits 0 (encode (fixed nsym T) () syms)) :
    (decode (fixed nsym T) syms.length () bits).1 = syms :=
  (roundtrip_flushed (fixed nsym T) (fun _ => True) hn (fun _ _ _ _ => trivial)
    (fun _ _ => hT) () trivial syms hc bits ha).1

/-! ## The model of bytes (`dmodel0`) -/

/-- A `PModel` (the counts since the table was made, the counts that the
table was made of, and how many symbols were counted), and its `CModel`. -/
structure PModel where
  freqs : List Nat
  active : List Nat
  c : Nat
  cm : Table

/-- `++freqs[s]`. -/
def bump : List Nat → Nat → List Nat
  | [], _ => []
  | f :: fs, 0 => (f + 1) :: fs
  | f :: fs, i + 1 => f :: bump fs i

/-- Each frequency with its symbol. -/
def tag : Nat → List Nat → Table
  | _, [] => []
  | i, f :: fs => (i, f) :: tag (i + 1) fs

/-- The order of `dmodel0::init`: the larger frequency first, and of two
that are equal the larger symbol. -/
def before (a b : Nat × Nat) : Bool :=
  decide (a.2 > b.2) || (a.2 == b.2 && decide (a.1 > b.1))

/-- `dmodel0::init`, after `checkActiveFreqs`: the symbols with a frequency,
in order, and the escape symbol if there is a symbol without one. -/
def initTable (active : List Nat) : Table :=
  let sorted := ((tag 0 active).filter (fun p => decide (0 < p.2))).mergeSort before
  if sorted.length < active.length then sorted ++ [(active.length, 1)] else sorted

/-- A model as a new series has it: no counts. -/
def blank (nsym : Nat) : PModel :=
  { freqs := List.replicate nsym 0, active := List.replicate nsym 0, c := 0,
    cm := initTable (List.replicate nsym 0) }

/-- `dmodel0::add`. -/
def PModel.add (pm : PModel) (s : Nat) : PModel :=
  if pm.c = fmax then
    { freqs := bump (pm.freqs.map (fun _ => 0)) s, active := pm.freqs, c := 1,
      cm := initTable pm.freqs }
  else { pm with freqs := bump pm.freqs s, c := pm.c + 1 }

def dmodel0 (nsym : Nat) : Model :=
  { σ := PModel, nsym := nsym, table := fun pm => pm.cm, add := PModel.add }

/-- What is true of every model that `add` makes of a blank one. -/
def Inv (nsym : Nat) (pm : PModel) : Prop :=
  pm.freqs.length = nsym ∧ pm.active.length = nsym ∧ pm.freqs.sum = pm.c ∧ pm.c ≤ fmax ∧
    pm.active.sum ≤ fmax ∧ pm.cm = initTable pm.active

theorem bump_length : ∀ (l : List Nat) (s : Nat), (bump l s).length = l.length
  | [], _ => rfl
  | _ :: _, 0 => rfl
  | f :: fs, i + 1 => by simp [bump, bump_length fs i]

theorem bump_sum : ∀ (l : List Nat) (s : Nat), s < l.length → (bump l s).sum = l.sum + 1
  | [], _, h => by simp at h
  | f :: fs, 0, _ => by simp [bump]; omega
  | f :: fs, i + 1, h => by
    have := bump_sum fs i (by simpa using h)
    simp [bump, this]; omega

theorem zeros_sum : ∀ (l : List Nat), (l.map (fun _ => 0)).sum = 0
  | [] => rfl
  | _ :: l => by simp [zeros_sum l]

theorem replicate_sum : ∀ (n : Nat), (List.replicate n 0).sum = 0
  | 0 => rfl
  | n + 1 => by simp [List.replicate_succ, replicate_sum n]

theorem check_of_sum : ∀ (fs : List Nat) (acc : Nat), acc + fs.sum ≤ fmax →
    checkActiveFreqs fs acc = true
  | [], _, _ => rfl
  | f :: fs, acc, h => by
    simp only [List.sum_cons] at h
    unfold checkActiveFreqs
    rw [if_neg (by omega)]
    exact check_of_sum fs (acc + f) (by omega)

theorem blank_inv (nsym : Nat) : Inv nsym (blank nsym) := by
  refine ⟨by simp [blank], by simp [blank], ?_, ?_, ?_, rfl⟩
  · exact replicate_sum nsym
  · exact Nat.zero_le _
  · show (List.replicate nsym 0).sum ≤ fmax
    rw [replicate_sum]; exact Nat.zero_le _

/-- `add` keeps the counts within `fmax`: the counts that a table is made of
are all 0, or add up to `fmax`. -/
theorem add_inv {nsym : Nat} {pm : PModel} {s : Nat} (h : Inv nsym pm) (hs : s < nsym) :
    Inv nsym (pm.add s) := by
  obtain ⟨h1, h2, h3, h4, h5, h6⟩ := h
  unfold PModel.add
  split
  · rename_i hc
    refine ⟨?_, h1, ?_, ?_, ?_, rfl⟩
    · show (bump (pm.freqs.map (fun _ => 0)) s).length = nsym
      rw [bump_length, List.length_map, h1]
    · show (bump (pm.freqs.map (fun _ => 0)) s).sum = 1
      rw [bump_sum _ _ (by rw [List.length_map, h1]; exact hs), zeros_sum]
    · show 1 ≤ fmax
      decide
    · show pm.freqs.sum ≤ fmax
      omega
  · rename_i hc
    refine ⟨?_, h2, ?_, ?_, h5, h6⟩
    · show (bump pm.freqs s).length = nsym
      rw [bump_length, h1]
    · show (bump pm.freqs s).sum = pm.c + 1
      rw [bump_sum _ _ (by rw [h1]; exact hs), h3]
    · show pm.c + 1 ≤ fmax
      omega

/-- So `checkActiveFreqs`, which `init` starts with, accepts the counts of
every table. -/
theorem inv_check {nsym : Nat} {pm : PModel} (h : Inv nsym pm) :
    checkActiveFreqs pm.active 0 = true :=
  check_of_sum pm.active 0 (by have := h.2.2.2.2.1; omega)

theorem total_perm {a b : Table} (h : a.Perm b) : total a = total b := by
  induction h with
  | nil => rfl
  | cons x _ ih => simp only [total, ih]
  | swap x y l => simp only [total]; omega
  | trans _ _ ih1 ih2 => omega

theorem total_snoc : ∀ (l : Table) (x : Nat × Nat), total (l ++ [x]) = total l + x.2
  | [], x => by simp [total]
  | a :: l, x => by
    have := total_snoc l x
    simp only [List.cons_append, total, this]
    omega

theorem total_filter_le (p : Nat × Nat → Bool) : ∀ (l : Table), total (l.filter p) ≤ total l
  | [] => Nat.le_refl _
  | a :: l => by
    have := total_filter_le p l
    simp only [List.filter_cons]
    split <;> simp only [total] <;> omega

theorem total_tag : ∀ (l : List Nat) (i : Nat), total (tag i l) = l.sum
  | [], _ => rfl
  | f :: fs, i => by simp [tag, total, total_tag fs (i + 1)]

theorem tag_length : ∀ (l : List Nat) (i : Nat), (tag i l).length = l.length
  | [], _ => rfl
  | f :: fs, i => by simp [tag, tag_length fs (i + 1)]

theorem tag_mem : ∀ (l : List Nat) (i c : Nat), i ≤ c → c < i + l.length →
    ∃ f, (c, f) ∈ tag i l
  | [], i, c, h1, h2 => by simp at h2; omega
  | f :: fs, i, c, h1, h2 => by
    by_cases e : c = i
    · exact ⟨f, by simp [tag, e]⟩
    · obtain ⟨g, hg⟩ := tag_mem fs (i + 1) c (by omega) (by simp at h2; omega)
      exact ⟨g, List.mem_cons_of_mem _ hg⟩

theorem filter_length_lt {α : Type} (p : α → Bool) : ∀ (l : List α) (x : α), x ∈ l →
    p x = false → (l.filter p).length < l.length
  | [], _, h, _ => by simp at h
  | a :: l, x, h, hx => by
    have hle := List.length_filter_le p l
    rcases List.mem_cons.1 h with rfl | h
    · simp only [List.filter_cons, hx, List.length_cons]
      simp
      omega
    · have := filter_length_lt p l x h hx
      simp only [List.filter_cons]
      split <;> simp only [List.length_cons] <;> omega

/-- A table that `init` makes of counts that `checkActiveFreqs` accepts is
one that the coder can use. -/
theorem initTable_valid (active : List Nat) (h : active.sum ≤ fmax) :
    Valid active.length (initTable active) := by
  have hp := List.mergeSort_perm ((tag 0 active).filter (fun p => decide (0 < p.2))) before
  have hpos : ∀ p ∈ ((tag 0 active).filter (fun p => decide (0 < p.2))).mergeSort before,
      0 < p.2 := by
    intro p hm
    have := (List.mem_filter.1 (hp.mem_iff.1 hm)).2
    simpa using this
  have htot : total (((tag 0 active).filter (fun p => decide (0 < p.2))).mergeSort before) ≤
      active.sum := by
    rw [total_perm hp, ← total_tag active 0]
    exact total_filter_le _ _
  unfold fmax at h
  unfold initTable
  simp only []
  split
  · refine ⟨?_, ?_, ?_⟩
    · intro p hm
      rcases List.mem_append.1 hm with hm | hm
      · exact hpos p hm
      · rw [List.mem_singleton.1 hm]; exact Nat.one_pos
    · rw [total_snoc]; show _ + 1 ≤ 16384; omega
    · intro c _ _
      exact entryOf_of_mem _ _ _ ⟨(active.length, 1), by simp, rfl⟩
  · rename_i hlen
    refine ⟨hpos, by omega, ?_⟩
    intro c hc hnone
    exfalso
    obtain ⟨f, hf⟩ := tag_mem active 0 c (Nat.zero_le _) (by omega)
    have hnot : (c, f) ∉ (tag 0 active).filter (fun p => decide (0 < p.2)) := by
      intro hm
      exact entryOf_of_mem c _ 0 ⟨(c, f), hp.mem_iff.2 hm, rfl⟩ hnone
    have hfz : (fun p : Nat × Nat => decide (0 < p.2)) (c, f) = false := by
      cases hq : (fun p : Nat × Nat => decide (0 < p.2)) (c, f) with
      | false => rfl
      | true => exact absurd (List.mem_filter.2 ⟨hf, hq⟩) hnot
    have := filter_length_lt (fun p : Nat × Nat => decide (0 < p.2)) _ _ hf hfz
    rw [tag_length] at this
    rw [hp.length_eq] at hlen
    omega

theorem inv_valid {nsym : Nat} {pm : PModel} (h : Inv nsym pm) : Valid nsym pm.cm := by
  obtain ⟨_, h2, _, _, h5, h6⟩ := h
  rw [h6, ← h2]
  exact initTable_valid pm.active h5

/-- The round trip of the model of bytes, from a new series, flushed: every
table on the way is one that `checkActiveFreqs` accepts, the reader makes
the tables that the writer made, and symbols with no entry are escaped and
read back. -/
theorem dmodel0_roundtrip_flushed (nsym : Nat) (hn : nsym ≤ 256) (syms : List Nat)
    (hc : ∀ c ∈ syms, c < nsym) (bits : Nat → Bool)
    (ha : Agrees bits 0 (encode (dmodel0 nsym) (blank nsym) syms)) :
    (decode (dmodel0 nsym) syms.length (blank nsym) bits).1 = syms ∧
      ((decode (dmodel0 nsym) syms.length (blank nsym) bits).2.map (fun x => x.2.2)) =
        some (encSyms (dmodel0 nsym) (blank nsym) start syms).2.2 :=
  roundtrip_flushed (dmodel0 nsym) (Inv nsym) hn (fun _ _ h hs => add_inv h hs)
    (fun _ h => inv_valid h) (blank nsym) (blank_inv nsym) syms hc bits ha

/-- And not flushed, as a reader takes a batch that is not full. -/
theorem dmodel0_roundtrip_unflushed (nsym : Nat) (hn : nsym ≤ 256) (syms : List Nat)
    (hc : ∀ c ∈ syms, c < nsym) (bits : Nat → Bool)
    (ha : Agrees bits 0 (encSyms (dmodel0 nsym) (blank nsym) start syms).1)
    (h1 : bits (encSyms (dmodel0 nsym) (blank nsym) start syms).1.length = true)
    (h0 : ∀ j, bits ((encSyms (dmodel0 nsym) (blank nsym) start syms).1.length + 1 + j) = false) :
    (decode (dmodel0 nsym) syms.length (blank nsym) bits).1 = syms ∧
      ((decode (dmodel0 nsym) syms.length (blank nsym) bits).2.map (fun x => x.2.2)) =
        some (encSyms (dmodel0 nsym) (blank nsym) start syms).2.2 :=
  roundtrip_unflushed (dmodel0 nsym) (Inv nsym) hn (fun _ _ h hs => add_inv h hs)
    (fun _ h => inv_valid h) (blank nsym) (blank_inv nsym) syms hc bits ha h1 h0

end CSeries
end HobbesCore
