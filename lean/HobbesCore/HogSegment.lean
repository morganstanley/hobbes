/-
A segment of a batch, as `hog`'s receiver reads it.

A producer's `hog` sends a session's description and then segments of
transactions, each a frame of gzip data (`bin/hog/batchsend.C`). The
receiver (`bin/hog/batchrecv.C`) inflates a frame a buffer at a time
(`gzbuffer::decompressChunk`), counts what it has inflated against the
limit on a segment (`InflatedByteCounter`, `bin/hog/limits.H`), and reads
from the inflated bytes: numbers, strings and arrays that begin with their
length (`readSized`), the statements of the description, and in a segment
the transactions, each a length and that many bytes, until the data ends.

zlib is not modelled. A frame is taken as the buffers of bytes that
`decompressChunk` gets from it in turn: a buffer of no bytes says the data
has ended, and when there are no more buffers zlib has refused the data,
or the data stops before its end, which the receiver refuses too.
Nothing is assumed of them. What is written is read back when they are the
written bytes cut into buffers of a byte or more, with one of none after.

`difftest.sh` has the receiver read frames of gzip data and the model read
what zlib inflates each to (`difftest/hogsegment.C`).
-/
import HobbesCore.NetFrame

namespace HobbesCore.HogSegment

open HobbesCore.TypeCodec (Bytes fromLE toLE fromLE_toLE toLE_length)
open HobbesCore.NetFrame (maxStepBytes claimedLengthStep claimedLengthStep_pos claimedLengthStep_le)

/-! ## The count of inflated bytes -/

/-- `InflatedByteCounter::add`, as it is computed: the new total, or nothing
when it throws. -/
def counterAdd64 (max total bytes : UInt64) : Option UInt64 :=
  if max - total < bytes then none else some (total + bytes)

/-- `InflatedByteCounter::add` over numbers that do not wrap. -/
def counterAdd (limit total bytes : Nat) : Option Nat :=
  if limit < total + bytes then none else some (total + bytes)

/-- **The count does not wrap**: with a total within the limit, which every
total the counter has had is, what is computed is the count of the model. -/
theorem counterAdd64_eq (max total bytes : UInt64) (h : total ≤ max) :
    (counterAdd64 max total bytes).map UInt64.toNat
      = counterAdd max.toNat total.toNat bytes.toNat := by
  have h' := UInt64.le_iff_toNat_le.mp h
  have hs := UInt64.toNat_sub_of_le max total h
  have hm := UInt64.toNat_lt max
  unfold counterAdd64 counterAdd
  by_cases hb : max - total < bytes
  · have := UInt64.lt_iff_toNat_lt.mp hb
    rw [if_pos hb, if_pos (by omega)]; rfl
  · have : ¬ (max - total).toNat < bytes.toNat := fun c => hb (UInt64.lt_iff_toNat_lt.mpr c)
    rw [if_neg hb, if_neg (by omega)]
    show some (total + bytes).toNat = some (total.toNat + bytes.toNat)
    rw [UInt64.toNat_add, Nat.mod_eq_of_lt (by omega)]

/-- **A total the counter takes is within the limit.** -/
theorem counterAdd_some {limit total bytes t : Nat} (h : counterAdd limit total bytes = some t) :
    t = total + bytes ∧ t ≤ limit := by
  unfold counterAdd at h
  split at h
  · cases h
  · cases h; omega

/-! ## Reading inflated bytes -/

/-- A `gzbuffer`: the bytes inflated and not yet read (`off`, `avail`), the
buffers `decompressChunk` gets next, and the count of bytes inflated. -/
structure Rd where
  cur : Bytes
  rest : List Bytes
  total : Nat

/-- The bytes in some buffers. -/
def size : List Bytes → Nat
  | [] => 0
  | c :: cs => c.length + size cs

/-- The bytes not yet read. -/
def Rd.left (s : Rd) : Nat := s.cur.length + size s.rest

/-- The most bytes that can yet be read: no more than are left, and no more
than the limit lets be inflated. -/
def Rd.reach (limit : Nat) (s : Rd) : Nat := min s.left (s.cur.length + (limit - s.total))

/-- A `gzbuffer` as it is made, with nothing inflated. -/
def start (chunks : List Bytes) : Rd := ⟨[], chunks, 0⟩

/-- `gzbuffer::read` of `n` bytes: what is inflated is taken, and while more
are wanted another buffer is inflated and counted. It fails when zlib does,
when the count passes the limit, and when a buffer comes with nothing. -/
def readFrom (limit : Nat) : List Bytes → Bytes → Nat → Nat → Option (Bytes × Rd)
  | [], cur, total, n =>
    if n ≤ cur.length then some (cur.take n, ⟨cur.drop n, [], total⟩) else none
  | c :: cs, cur, total, n =>
    if n ≤ cur.length then some (cur.take n, ⟨cur.drop n, c :: cs, total⟩)
    else
      match counterAdd limit total c.length with
      | none => none
      | some t =>
        if c.length = 0 then none
        else
          match readFrom limit cs c t (n - cur.length) with
          | none => none
          | some (b, s) => some (cur ++ b, s)

def read (limit n : Nat) (s : Rd) : Option (Bytes × Rd) := readFrom limit s.rest s.cur s.total n

/-- `gzbuffer::eof`: with nothing inflated and unread, another buffer is
inflated, and the data has ended if that has nothing. -/
def eof (limit : Nat) (s : Rd) : Option (Bool × Rd) :=
  if s.cur.length ≠ 0 then some (false, s)
  else
    match s.rest with
    | [] => none
    | c :: cs =>
      match counterAdd limit s.total c.length with
      | none => none
      | some t => some (decide (c.length = 0), ⟨c, cs, t⟩)

/-- What reading `n` bytes does to a `gzbuffer`: that many fewer are left,
the count is of the buffers inflated, and it is within the limit if it
was. -/
def Moved (limit : Nat) (s s' : Rd) (n : Nat) : Prop :=
  s'.left + n = s.left ∧ s'.total + size s'.rest = s.total + size s.rest ∧
    (s.total ≤ limit → s'.total ≤ limit)

theorem Moved.trans {limit : Nat} {a b c : Rd} {n m : Nat} (h1 : Moved limit a b n)
    (h2 : Moved limit b c m) : Moved limit a c (n + m) := by
  obtain ⟨x1, y1, z1⟩ := h1
  obtain ⟨x2, y2, z2⟩ := h2
  exact ⟨by omega, by omega, fun h => z2 (z1 h)⟩

theorem reach_moved {limit : Nat} {s s' : Rd} {n : Nat} (h : Moved limit s s' n)
    (ht : s.total ≤ limit) : s'.reach limit + n = s.reach limit := by
  obtain ⟨x, y, z⟩ := h
  have := z ht
  unfold Rd.reach
  unfold Rd.left at x ⊢
  omega

theorem readFrom_moved (limit : Nat) : ∀ (rest : List Bytes) (cur : Bytes) (total n : Nat)
    (b : Bytes) (s : Rd), readFrom limit rest cur total n = some (b, s) →
    b.length = n ∧ Moved limit ⟨cur, rest, total⟩ s n
  | [], cur, total, n, b, s, h => by
    simp only [readFrom] at h
    split at h
    · cases h
      refine ⟨by rw [List.length_take]; omega, ?_, rfl, id⟩
      simp only [Rd.left, size, List.length_drop]; omega
    · cases h
  | c :: cs, cur, total, n, b, s, h => by
    simp only [readFrom] at h
    split at h
    · cases h
      refine ⟨by rw [List.length_take]; omega, ?_, rfl, id⟩
      simp only [Rd.left, size, List.length_drop]; omega
    · split at h
      · cases h
      · rename_i t hc
        obtain ⟨ht, htl⟩ := counterAdd_some hc
        split at h
        · cases h
        · split at h
          · cases h
          · rename_i b' s' hr
            cases h
            obtain ⟨hl, x, y, z⟩ := readFrom_moved limit cs c t (n - cur.length) b' s hr
            refine ⟨by rw [List.length_append]; omega, ?_, ?_, fun _ => z htl⟩
            · simp only [Rd.left, size] at x ⊢; omega
            · simp only [size] at y ⊢; omega

/-- **A read takes the bytes it was asked for**, and leaves the count within
the limit. -/
theorem read_moved {limit n : Nat} {s s' : Rd} {b : Bytes} (h : read limit n s = some (b, s')) :
    b.length = n ∧ Moved limit s s' n :=
  readFrom_moved limit s.rest s.cur s.total n b s' h

theorem eof_moved {limit : Nat} {s s' : Rd} {e : Bool} (h : eof limit s = some (e, s')) :
    Moved limit s s' 0 := by
  unfold eof at h
  split at h
  · cases h; exact ⟨rfl, rfl, id⟩
  · split at h
    · cases h
    · rename_i hc c cs hr
      split at h
      · cases h
      · rename_i t hca
        obtain ⟨ht, htl⟩ := counterAdd_some hca
        cases h
        refine ⟨?_, ?_, fun _ => htl⟩
        · simp only [Rd.left, hr, size]; omega
        · simp only [hr, size]; omega

/-! ## A value that begins with its length -/

/-- The loop of `readSized`, and of a transaction: `k` of the `n` bytes
claimed have been read. The container is given room for a step more, which
is read, until it has `n`. With the bytes read, the sizes the container was
given in turn, `off` being what it held before. -/
def sizedFrom (limit n off : Nat) (k : Nat) (acc : Bytes) (s : Rd) :
    List Nat × Option (Bytes × Rd) :=
  if h : k < n then
    match read limit (claimedLengthStep 1 k n) s with
    | none => ([off + k + claimedLengthStep 1 k n], none)
    | some (b, s') =>
      let r := sizedFrom limit n off (k + claimedLengthStep 1 k n) (acc ++ b) s'
      ((off + k + claimedLengthStep 1 k n) :: r.1, r.2)
  else ([], some (acc, s))
termination_by n - k
decreasing_by
  have := claimedLengthStep_pos 1 k n h
  omega

/-- `readSized`: eight bytes of length, and the bytes. -/
def readSized (limit : Nat) (s : Rd) : List Nat × Option (Bytes × Rd) :=
  match read limit 8 s with
  | none => ([], none)
  | some (l, s') => sizedFrom limit (fromLE l) 0 0 [] s'

theorem sizedFrom_spec (limit n off : Nat) : ∀ (d k : Nat) (acc : Bytes) (s : Rd)
    (rooms : List Nat) (res : Option (Bytes × Rd)), n - k = d → k ≤ n →
    sizedFrom limit n off k acc s = (rooms, res) →
    (s.total ≤ limit → ∀ r ∈ rooms, r ≤ off + k + s.reach limit + maxStepBytes) ∧
    ∀ out s', res = some (out, s') → out.length = acc.length + (n - k) ∧ Moved limit s s' (n - k) := by
  intro d
  induction d using Nat.strongRecOn with
  | _ d ih =>
    intro k acc s rooms res hd hk h
    rw [sizedFrom] at h
    by_cases hlt : k < n
    · rw [dif_pos hlt] at h
      have hp := claimedLengthStep_pos 1 k n hlt
      have hle := claimedLengthStep_le 1 k n (Nat.le_of_lt hlt)
      have hb : claimedLengthStep 1 k n ≤ maxStepBytes := by
        unfold claimedLengthStep maxStepBytes
        omega
      cases hr : read limit (claimedLengthStep 1 k n) s with
      | none =>
        simp only [hr, Prod.mk.injEq] at h
        obtain ⟨rfl, rfl⟩ := h
        refine ⟨fun _ r hm => ?_, fun out s' e => by cases e⟩
        simp only [List.mem_singleton] at hm
        omega
      | some p =>
        obtain ⟨b, s1⟩ := p
        obtain ⟨hbl, hm⟩ := read_moved hr
        simp only [hr] at h
        generalize hrec : sizedFrom limit n off (k + claimedLengthStep 1 k n) (acc ++ b) s1 = r at h
        obtain ⟨rooms', res'⟩ := r
        simp only [Prod.mk.injEq] at h
        obtain ⟨rfl, rfl⟩ := h
        obtain ⟨i1, i2⟩ := ih (n - (k + claimedLengthStep 1 k n)) (by omega) _ _ _ _ _ rfl (by omega) hrec
        refine ⟨fun ht r hmem => ?_, fun out s' e => ?_⟩
        · have hre := reach_moved hm ht
          rcases List.mem_cons.mp hmem with e | hmem
          · omega
          · have := i1 (hm.2.2 ht) r hmem
            omega
        · obtain ⟨o1, o2⟩ := i2 out s' e
          have := hm.trans o2
          rw [List.length_append] at o1
          refine ⟨by omega, ?_⟩
          have e2 : claimedLengthStep 1 k n + (n - (k + claimedLengthStep 1 k n)) = n - k := by omega
          rw [e2] at this
          exact this
    · rw [dif_neg hlt, Prod.mk.injEq] at h
      obtain ⟨rfl, rfl⟩ := h
      refine ⟨fun _ r hm => (by cases hm), fun out s' e => ?_⟩
      cases e
      have e0 : n - k = 0 := by omega
      rw [e0]
      exact ⟨rfl, rfl, rfl, id⟩

/-- **The room made for a value is in proportion to what was read of it**:
whatever length is claimed, a string or an array is never given room for
more than the bytes that can be read and one step of 64K. A value that is
read has the length that was claimed. -/
theorem readSized_room {limit : Nat} {s : Rd} {rooms : List Nat} {res : Option (Bytes × Rd)}
    (h : readSized limit s = (rooms, res)) (ht : s.total ≤ limit) :
    (∀ r ∈ rooms, r ≤ s.reach limit + maxStepBytes) ∧
    ∀ out s', res = some (out, s') → Moved limit s s' (out.length + 8) := by
  unfold readSized at h
  cases hr : read limit 8 s with
  | none =>
    simp only [hr, Prod.mk.injEq] at h
    obtain ⟨rfl, rfl⟩ := h
    exact ⟨fun r hm => (by cases hm), fun out s' e => (by cases e)⟩
  | some p =>
    obtain ⟨l, s1⟩ := p
    simp only [hr] at h
    obtain ⟨_, hm⟩ := read_moved hr
    obtain ⟨i1, i2⟩ := sizedFrom_spec limit (fromLE l) 0 _ 0 [] s1 rooms res rfl (Nat.zero_le _) h
    have hre := reach_moved hm ht
    refine ⟨fun r hmem => ?_, fun out s' e => ?_⟩
    · have := i1 (hm.2.2 ht) r hmem
      omega
    · obtain ⟨o1, o2⟩ := i2 out s' e
      have := hm.trans o2
      simp only [List.length_nil, Nat.sub_zero, Nat.zero_add] at o1
      rw [o1, Nat.add_comm]
      exact this

/-! ## Names -/

/-- `isValidGroupName` (`bin/hog/path.H`): a name that can be one part of a
path. -/
def groupNameOk : Bytes → Bool
  | [] => false
  | c :: cs => c != 46 && (c :: cs).all fun b => b != 47 && b != 0

/-- **A group name that is accepted is one part of a path**: it is not
empty, does not begin with `.` (so it is neither `.` nor `..`), and has no
`/` and no zero byte in it. -/
theorem groupNameOk_sound {g : Bytes} (h : groupNameOk g = true) :
    g ≠ [] ∧ g.head? ≠ some 46 ∧ 47 ∉ g ∧ 0 ∉ g ∧ g ≠ [46] ∧ g ≠ [46, 46] := by
  cases g with
  | nil => simp [groupNameOk] at h
  | cons c cs =>
    simp only [groupNameOk, Bool.and_eq_true, bne_iff_ne, ne_eq, List.all_eq_true] at h
    obtain ⟨hc, ha⟩ := h
    refine ⟨by simp, by simpa using hc, fun m => (ha _ m).1 rfl, fun m => (ha _ m).2 rfl, ?_, ?_⟩
    · intro e; injection e with e1 _; exact hc e1
    · intro e; injection e with e1 _; exact hc e1

/-- A letter or `_`, and those or a digit (`str::isIdentifier`). -/
def alpha (c : UInt8) : Bool := (97 ≤ c && c ≤ 122) || (65 ≤ c && c ≤ 90) || c == 95
def alnum (c : UInt8) : Bool := alpha c || (48 ≤ c && c ≤ 57)

/-- `str::isIdentifier`. -/
def isIdentifier : Bytes → Bool
  | [] => false
  | c :: cs => alpha c && (c :: cs).all alnum

/-- The names `hog` stores under itself in a log file: `log`, `transactions`
and `statements`. -/
def reserved : List Bytes :=
  [[108, 111, 103], [116, 114, 97, 110, 115, 97, 99, 116, 105, 111, 110, 115],
   [115, 116, 97, 116, 101, 109, 101, 110, 116, 115]]

/-- `checkStatementName` (`bin/hog/session.C`): whether it lets the name by. -/
def statementNameOk (n : Bytes) : Bool := isIdentifier n && !reserved.contains n

/-- **A statement name that is accepted is an identifier and none of hog's
own names**: it begins with a letter or `_`, every byte of it is a letter, a
digit or `_`, and it is not `log`, `transactions` or `statements`. -/
theorem statementNameOk_sound {n : Bytes} (h : statementNameOk n = true) :
    (∃ c cs, n = c :: cs ∧ alpha c = true) ∧ (∀ c ∈ n, alnum c = true) ∧ n ∉ reserved := by
  unfold statementNameOk at h
  rw [Bool.and_eq_true] at h
  obtain ⟨hi, hr⟩ := h
  have hnr : n ∉ reserved := by
    simpa using hr
  cases n with
  | nil => simp [isIdentifier] at hi
  | cons c cs =>
    simp only [isIdentifier, Bool.and_eq_true, List.all_eq_true] at hi
    exact ⟨⟨c, cs, rfl, hi.1⟩, hi.2, hnr⟩

/-! ## The description of a session -/

/-- A `storage::statement`. -/
structure Stmt where
  name : Bytes
  flags : Nat
  fmtstr : Bytes
  file : Bytes
  line : Nat
  id : Nat
  type : Bytes
  deriving Repr, BEq

/-- A string or an array read, without the room made for it. -/
def sized (limit : Nat) (s : Rd) : Option (Bytes × Rd) := (readSized limit s).2

/-- A number of `k` bytes read. -/
def num (limit k : Nat) (s : Rd) : Option (Nat × Rd) :=
  match read limit k s with
  | none => none
  | some (b, s') => some (fromLE b, s')

/-- One statement, as `read(gzbuffer*, storage::statements*)` reads it: its
fields in turn, and then its name is checked. -/
def readStmt (limit : Nat) (s : Rd) : Option (Stmt × Rd) := do
  let (name, s) ← sized limit s
  let (flags, s) ← num limit 8 s
  let (fmtstr, s) ← sized limit s
  let (file, s) ← sized limit s
  let (line, s) ← num limit 4 s
  let (id, s) ← num limit 4 s
  let (type, s) ← sized limit s
  if statementNameOk name then some (⟨name, flags, fmtstr, file, line, id, type⟩, s) else none

/-- The loop over the statements claimed: each is read and then kept, so no
more are kept than were read. -/
def readStmts (limit : Nat) : Nat → Rd → Option (List Stmt × Rd)
  | 0, s => some ([], s)
  | n + 1, s => do
    let (x, s) ← readStmt limit s
    let (xs, s) ← readStmts limit n s
    some (x :: xs, s)

/-- The first frame of a session, as `runRecvConnection` reads it: the two
settings, which have to be 0 or 1, and the statements. What comes after the
statements is not read. -/
def initMessage (limit : Nat) (chunks : List Bytes) : Option (Nat × Nat × List Stmt) := do
  let (qos, s) ← num limit 4 (start chunks)
  let (cm, s) ← num limit 4 s
  if 1 < qos ∨ 1 < cm then none
  else
    let (n, s) ← num limit 8 s
    let (xs, _) ← readStmts limit n s
    some (qos, cm, xs)

/-! ## The transactions of a segment -/

/-- One turn of the loop in `runRecvConnection`. -/
inductive Step where
  /-- The data has ended. -/
  | stop (s : Rd)
  /-- A read failed, after the buffer was given these sizes. -/
  | fail (rooms : List Nat)
  /-- A transaction of `n` bytes was read onto the buffer. -/
  | more (rooms : List Nat) (n : Nat) (txn : Bytes) (s : Rd)

def txnStep (limit : Nat) (s : Rd) (txn : Bytes) : Step :=
  match eof limit s with
  | none => .fail []
  | some (true, s1) => .stop s1
  | some (false, s1) =>
    match read limit 8 s1 with
    | none => .fail []
    | some (l, s2) =>
      match sizedFrom limit (fromLE l) txn.length 0 txn s2 with
      | (rooms, none) => .fail rooms
      | (rooms, some (txn', s3)) => .more rooms (fromLE l) txn' s3

theorem txnStep_spec (limit : Nat) (s : Rd) (txn : Bytes) :
    match txnStep limit s txn with
    | .stop s' => Moved limit s s' 0
    | .fail rooms => s.total ≤ limit → ∀ r ∈ rooms, r ≤ txn.length + s.reach limit + maxStepBytes
    | .more rooms n txn' s' => txn'.length = txn.length + n ∧ Moved limit s s' (n + 8) ∧
        (s.total ≤ limit → ∀ r ∈ rooms, r ≤ txn.length + s.reach limit + maxStepBytes) := by
  unfold txnStep
  cases he : eof limit s with
  | none => dsimp only; exact fun _ r hm => (by cases hm)
  | some p =>
    obtain ⟨e, s1⟩ := p
    have m1 := eof_moved he
    cases e with
    | true => dsimp only; exact m1
    | false =>
      dsimp only
      cases hr : read limit 8 s1 with
      | none => dsimp only; exact fun _ r hm => (by cases hm)
      | some q =>
        obtain ⟨l, s2⟩ := q
        obtain ⟨_, m2⟩ := read_moved hr
        have m12 := m1.trans m2
        dsimp only
        cases hz : sizedFrom limit (fromLE l) txn.length 0 txn s2 with
        | mk rooms res =>
          obtain ⟨i1, i2⟩ := sizedFrom_spec limit (fromLE l) txn.length _ 0 txn s2 rooms res rfl
            (Nat.zero_le _) hz
          have hroom : s.total ≤ limit → ∀ r ∈ rooms, r ≤ txn.length + s.reach limit + maxStepBytes := by
            intro ht r hm
            have := i1 (m12.2.2 ht) r hm
            have := reach_moved m12 ht
            omega
          cases res with
          | none => dsimp only; exact hroom
          | some o =>
            obtain ⟨txn', s3⟩ := o
            dsimp only
            obtain ⟨o1, o2⟩ := i2 txn' s3 rfl
            have := m12.trans o2
            rw [Nat.sub_zero] at o1 this
            rw [Nat.add_comm] at this
            exact ⟨o1, this, hroom⟩

/-- The loop in `runRecvConnection` that reads a segment: until the data
ends, a length is read and that many bytes are read onto the end of `txn`.
With the buffer and the lengths (`txnLens`), the sizes the buffer was given
in turn. -/
def txnsFrom (limit : Nat) (s : Rd) (txn : Bytes) :
    List Nat × Option (Bytes × List Nat × Rd) :=
  match h : txnStep limit s txn with
  | .stop s' => ([], some (txn, [], s'))
  | .fail rooms => (rooms, none)
  | .more rooms n txn' s' =>
    let r := txnsFrom limit s' txn'
    (rooms ++ r.1,
      match r.2 with
      | none => none
      | some (t, ls, sf) => some (t, n :: ls, sf))
termination_by s.left
decreasing_by
  have := txnStep_spec limit s txn
  rw [h] at this
  have := this.2.1.1
  omega

/-- A segment: the frame is inflated from its start, into an empty buffer. -/
def segment (limit : Nat) (chunks : List Bytes) : List Nat × Option (Bytes × List Nat × Rd) :=
  txnsFrom limit (start chunks) []

theorem txnsFrom_eq (limit : Nat) (s : Rd) (txn : Bytes) :
    txnsFrom limit s txn =
      match txnStep limit s txn with
      | .stop s' => ([], some (txn, [], s'))
      | .fail rooms => (rooms, none)
      | .more rooms n txn' s' =>
        ((rooms ++ (txnsFrom limit s' txn').1),
          match (txnsFrom limit s' txn').2 with
          | none => none
          | some (t, ls, sf) => some (t, n :: ls, sf)) := by
  rw [txnsFrom]
  split <;> rename_i h <;> simp only [h]

theorem txnsFrom_spec (limit : Nat) : ∀ (d : Nat) (s : Rd) (txn : Bytes) (rooms : List Nat)
    (res : Option (Bytes × List Nat × Rd)), s.left = d → s.total ≤ limit →
    txnsFrom limit s txn = (rooms, res) →
    (∀ r ∈ rooms, r ≤ txn.length + s.reach limit + maxStepBytes) ∧
    ∀ t ls sf, res = some (t, ls, sf) →
      t.length = txn.length + ls.sum ∧ Moved limit s sf (ls.sum + 8 * ls.length) := by
  intro d
  induction d using Nat.strongRecOn with
  | _ d ih =>
    intro s txn rooms res hd ht h
    rw [txnsFrom_eq] at h
    have sp := txnStep_spec limit s txn
    cases hs : txnStep limit s txn with
    | stop s1 =>
      rw [hs] at h sp
      simp only [Prod.mk.injEq] at h
      obtain ⟨rfl, rfl⟩ := h
      refine ⟨fun r hm => (by cases hm), fun t ls sf e => ?_⟩
      cases e
      exact ⟨rfl, sp⟩
    | fail rs =>
      rw [hs] at h sp
      simp only [Prod.mk.injEq] at h
      obtain ⟨rfl, rfl⟩ := h
      exact ⟨sp ht, fun t ls sf e => (by cases e)⟩
    | more rs n txn' s1 =>
      rw [hs] at h sp
      dsimp only at h sp
      obtain ⟨hl, hm, hroom⟩ := sp
      generalize hrec : txnsFrom limit s1 txn' = r at h
      obtain ⟨rooms', res'⟩ := r
      simp only [Prod.mk.injEq] at h
      obtain ⟨rfl, hres⟩ := h
      subst hres
      obtain ⟨i1, i2⟩ := ih s1.left (by have := hm.1; omega) s1 txn' rooms' res' rfl (hm.2.2 ht) hrec
      have hre := reach_moved hm ht
      refine ⟨fun r hmem => ?_, fun t ls sf e => ?_⟩
      · rcases List.mem_append.mp hmem with hmem | hmem
        · exact hroom ht r hmem
        · have := i1 r hmem
          omega
      · cases res' with
        | none => cases e
        | some o =>
          obtain ⟨t', ls', sf'⟩ := o
          dsimp only at e
          cases e
          obtain ⟨o1, o2⟩ := i2 t ls' sf rfl
          have := hm.trans o2
          simp only [List.sum_cons, List.length_cons]
          refine ⟨by omega, ?_⟩
          have e2 : n + 8 + (ls'.sum + 8 * ls'.length) = n + ls'.sum + 8 * (ls'.length + 1) := by omega
          rw [e2] at this
          exact this

/-- **A segment that is read stays within the limit, and its transactions
are the buffer.** Whatever a frame inflates to: the lengths kept add up to
the size of the buffer; the bytes read, a length of eight bytes and the
bytes of each transaction, are no more than the limit; and the count of
inflated bytes is the bytes of the buffers inflated, and within the limit.
And whether it is read or not, the buffer is never given room for more than
the bytes the frame inflates to, or the limit if that is less, and one step
of 64K, whatever lengths the data claims. -/
theorem segment_sound (limit : Nat) (chunks : List Bytes) (rooms : List Nat)
    (res : Option (Bytes × List Nat × Rd)) (h : segment limit chunks = (rooms, res)) :
    (∀ r ∈ rooms, r ≤ min (size chunks) limit + maxStepBytes) ∧
    ∀ txn lens s, res = some (txn, lens, s) →
      lens.sum = txn.length ∧ txn.length + 8 * lens.length ≤ limit ∧
      s.total ≤ limit ∧ s.total + size s.rest = size chunks := by
  obtain ⟨i1, i2⟩ := txnsFrom_spec limit _ (start chunks) [] rooms res rfl (Nat.zero_le _) h
  refine ⟨fun r hm => ?_, fun txn lens s e => ?_⟩
  · have := i1 r hm
    simp only [Rd.reach, Rd.left, start, List.length_nil] at this
    omega
  · obtain ⟨o1, x, y, z⟩ := i2 txn lens s e
    have := z (Nat.zero_le _)
    simp only [Rd.left, start, List.length_nil] at x y o1
    omega

theorem sum_append (a b : List Nat) : (a ++ b).sum = a.sum + b.sum := by
  induction a with
  | nil => simp
  | cons x xs ih => simp only [List.cons_append, List.sum_cons, ih]; omega

/-- **Each transaction handed on is inside the buffer**: where the lengths
add up to the buffer's size, as `segment_sound` says they do, the bytes of
each start and end within it. -/
theorem handed_inside {txn : Bytes} {lens pre post : List Nat} {n : Nat}
    (h : lens.sum = txn.length) (e : lens = pre ++ n :: post) : pre.sum + n ≤ txn.length := by
  rw [e, sum_append, List.sum_cons] at h
  omega

/-! ## What is written is read back -/

/-- The inflated bytes from here on are `bs`, in buffers of a byte or more
with one of none after, and inflating them all stays within the limit. -/
def Holds (limit : Nat) (s : Rd) (bs : Bytes) : Prop :=
  ∃ cs, s.rest = cs ++ [[]] ∧ (∀ c ∈ cs, c ≠ []) ∧ s.cur ++ cs.flatten = bs ∧
    s.total + size cs ≤ limit

theorem readFrom_holds (limit : Nat) : ∀ (cs : List Bytes) (cur : Bytes) (total n : Nat),
    (∀ c ∈ cs, c ≠ []) → total + size cs ≤ limit → n ≤ (cur ++ cs.flatten).length →
    ∃ s', readFrom limit (cs ++ [[]]) cur total n = some ((cur ++ cs.flatten).take n, s') ∧
      Holds limit s' ((cur ++ cs.flatten).drop n)
  | [], cur, total, n, _, ht, hn => by
    simp only [List.flatten_nil, List.append_nil] at hn ⊢
    refine ⟨⟨cur.drop n, [[]], total⟩, ?_, [], rfl, by simp, by simp, ht⟩
    simp only [List.nil_append, readFrom, if_pos hn]
  | c :: cs, cur, total, n, hne, ht, hn => by
    have hcl : c.length ≠ 0 := fun h => hne c (by simp) (List.length_eq_zero_iff.mp h)
    simp only [size] at ht
    by_cases h : n ≤ cur.length
    · refine ⟨⟨cur.drop n, c :: (cs ++ [[]]), total⟩, ?_, c :: cs, rfl, hne, ?_, by
        simp only [size]; exact ht⟩
      · simp only [List.cons_append, readFrom, if_pos h, List.take_append_of_le_length h]
      · rw [List.drop_append_of_le_length h]
    · simp only [List.length_append, List.flatten_cons] at hn
      obtain ⟨s', hr, hh⟩ := readFrom_holds limit cs c (total + c.length) (n - cur.length)
        (fun x hx => hne x (List.mem_cons_of_mem _ hx)) (by omega)
        (by rw [List.length_append]; omega)
      have hca : counterAdd limit total c.length = some (total + c.length) := by
        unfold counterAdd
        rw [if_neg (by omega)]
      refine ⟨s', ?_, ?_⟩
      · simp only [List.cons_append, readFrom, if_neg h, hca, if_neg hcl, hr, List.flatten_cons]
        rw [List.take_append (l₁ := cur), List.take_of_length_le (by omega : cur.length ≤ n)]
      · rw [List.flatten_cons, List.drop_append (l₁ := cur), List.drop_of_length_le (by omega : cur.length ≤ n), List.nil_append]
        exact hh

theorem read_holds {limit : Nat} {s : Rd} {a rest : Bytes} (h : Holds limit s (a ++ rest)) :
    ∃ s', read limit a.length s = some (a, s') ∧ Holds limit s' rest := by
  obtain ⟨cs, hr, hne, hb, ht⟩ := h
  have := readFrom_holds limit cs s.cur s.total a.length hne ht (by rw [hb, List.length_append]; omega)
  rw [hb, List.take_left, List.drop_left] at this
  unfold read
  rw [hr]
  exact this

theorem sizedFrom_holds (limit n off : Nat) : ∀ (d k : Nat) (acc y rest : Bytes) (s : Rd),
    n - k = d → y.length = n - k → Holds limit s (y ++ rest) →
    ∃ rooms s', sizedFrom limit n off k acc s = (rooms, some (acc ++ y, s')) ∧ Holds limit s' rest := by
  intro d
  induction d using Nat.strongRecOn with
  | _ d ih =>
    intro k acc y rest s hd hy hh
    rw [sizedFrom]
    by_cases hlt : k < n
    · have hp := claimedLengthStep_pos 1 k n hlt
      have hle := claimedLengthStep_le 1 k n (Nat.le_of_lt hlt)
      have hj : (y.take (claimedLengthStep 1 k n)).length = claimedLengthStep 1 k n := by
        rw [List.length_take]; omega
      have hh0 : Holds limit s (y.take (claimedLengthStep 1 k n) ++ (y.drop (claimedLengthStep 1 k n) ++ rest)) := by
        rw [← List.append_assoc, List.take_append_drop]; exact hh
      obtain ⟨s1, hr, hh1⟩ := read_holds hh0
      rw [hj] at hr
      obtain ⟨rooms, s', he, hh'⟩ := ih (n - (k + claimedLengthStep 1 k n)) (by omega)
        (k + claimedLengthStep 1 k n) (acc ++ y.take (claimedLengthStep 1 k n))
        (y.drop (claimedLengthStep 1 k n)) rest s1 rfl (by rw [List.length_drop]; omega) hh1
      refine ⟨(off + k + claimedLengthStep 1 k n) :: rooms, s', ?_, hh'⟩
      simp only [dif_pos hlt, hr, he, List.append_assoc, List.take_append_drop]
    · have hy0 : y = [] := List.length_eq_zero_iff.mp (by omega)
      subst hy0
      exact ⟨[], s, by simp only [dif_neg hlt, List.append_nil], by simpa using hh⟩

/-- **A string or an array that is written is read back**: from its length
in eight bytes and its bytes, however zlib cuts them into buffers, with what
was written after it left to read. -/
theorem readSized_written {limit : Nat} {s : Rd} {x rest : Bytes} (hx : x.length < 256 ^ 8)
    (h : Holds limit s (toLE 8 x.length ++ (x ++ rest))) :
    ∃ rooms s', readSized limit s = (rooms, some (x, s')) ∧ Holds limit s' rest := by
  obtain ⟨s1, hr, h1⟩ := read_holds h
  rw [toLE_length] at hr
  obtain ⟨rooms, s', hz, h2⟩ := sizedFrom_holds limit x.length 0 _ 0 [] x rest s1 rfl rfl h1
  refine ⟨rooms, s', ?_, h2⟩
  simp only [readSized, hr, fromLE_toLE 8 x.length hx]
  simpa using hz

theorem eof_more {limit : Nat} {s : Rd} {bs : Bytes} (h : Holds limit s bs) (hb : bs ≠ []) :
    ∃ s', eof limit s = some (false, s') ∧ Holds limit s' bs := by
  obtain ⟨cs, hr, hne, he, ht⟩ := h
  unfold eof
  by_cases hc : s.cur.length ≠ 0
  · exact ⟨s, by rw [if_pos hc], cs, hr, hne, he, ht⟩
  · have hc0 : s.cur = [] := List.length_eq_zero_iff.mp (by omega)
    rw [hc0, List.nil_append] at he
    cases cs with
    | nil => exact absurd he.symm hb
    | cons c cs' =>
      have hcl : c.length ≠ 0 := fun h => hne c (by simp) (List.length_eq_zero_iff.mp h)
      simp only [size] at ht
      have hca : counterAdd limit s.total c.length = some (s.total + c.length) := by
        unfold counterAdd
        rw [if_neg (by omega)]
      refine ⟨⟨c, cs' ++ [[]], s.total + c.length⟩, ?_, cs', rfl,
        fun x hx => hne x (List.mem_cons_of_mem _ hx), he, (by show s.total + c.length + size cs' ≤ limit; omega)⟩
      simp [hc, hr, hca, hcl]

theorem eof_done {limit : Nat} {s : Rd} (h : Holds limit s []) : ∃ s', eof limit s = some (true, s') := by
  obtain ⟨cs, hr, hne, he, ht⟩ := h
  have hc0 : s.cur = [] := (List.append_eq_nil_iff.mp he).1
  have hcs : cs = [] := by
    cases cs with
    | nil => rfl
    | cons c cs' =>
      have := (List.append_eq_nil_iff.mp he).2
      rw [List.flatten_cons] at this
      exact absurd (List.append_eq_nil_iff.mp this).1 (hne c (by simp))
  subst hcs
  have hca : counterAdd limit s.total 0 = some (s.total + 0) := by
    unfold counterAdd
    simp only [size] at ht
    rw [if_neg (by omega)]
  exact ⟨⟨[], [], s.total + 0⟩, by simp [eof, hc0, hr, hca]⟩

/-- What a sender writes for some transactions (`BatchSendSession`, at the
end of `bin/hog/batchsend.C`): for each its size in eight bytes and its
bytes. -/
def written : List Bytes → Bytes
  | [] => []
  | t :: ts => toLE 8 t.length ++ (t ++ written ts)

theorem txnsFrom_written (limit : Nat) : ∀ (ts : List Bytes) (s : Rd) (txn : Bytes),
    (∀ t ∈ ts, t.length < 256 ^ 8) → Holds limit s (written ts) →
    ∃ rooms sf, txnsFrom limit s txn = (rooms, some (txn ++ ts.flatten, ts.map List.length, sf))
  | [], s, txn, _, hh => by
    obtain ⟨s', he⟩ := eof_done hh
    have hs : txnStep limit s txn = .stop s' := by simp only [txnStep, he]
    exact ⟨[], s', by rw [txnsFrom_eq, hs]; simp⟩
  | t :: ts, s, txn, hl, hh => by
    have hne : written (t :: ts) ≠ [] := by
      intro e
      have := congrArg List.length e
      simp [written] at this
    obtain ⟨s1, he, h1⟩ := eof_more hh hne
    obtain ⟨s2, hr, h2⟩ := read_holds h1
    rw [toLE_length] at hr
    obtain ⟨rs, s3, hz, h3⟩ := sizedFrom_holds limit t.length txn.length _ 0 txn t (written ts) s2
      rfl rfl h2
    obtain ⟨rooms, sf, hrec⟩ := txnsFrom_written limit ts s3 (txn ++ t)
      (fun x hx => hl x (List.mem_cons_of_mem _ hx)) h3
    have hs : txnStep limit s txn = .more rs t.length (txn ++ t) s3 := by
      simp only [txnStep, he, hr, fromLE_toLE 8 t.length (hl t (by simp)), hz]
    exact ⟨rs ++ rooms, sf, by rw [txnsFrom_eq, hs]; simp [hrec]⟩

/-- **The transactions a sender writes are the ones handed on**: where a
frame inflates to what was written for some transactions, in buffers of a
byte or more and within the limit, the segment is read, the buffer is the
transactions one after another, and the lengths are theirs. -/
theorem segment_written (limit : Nat) (ts cs : List Bytes) (hl : ∀ t ∈ ts, t.length < 256 ^ 8)
    (hne : ∀ c ∈ cs, c ≠ []) (hw : cs.flatten = written ts) (hlim : size cs ≤ limit) :
    ∃ rooms sf, segment limit (cs ++ [[]]) = (rooms, some (ts.flatten, ts.map List.length, sf)) := by
  have hh : Holds limit (start (cs ++ [[]])) (written ts) :=
    ⟨cs, rfl, hne, by simpa [start] using hw, by simpa [start] using hlim⟩
  obtain ⟨rooms, sf, h⟩ := txnsFrom_written limit ts _ [] hl hh
  exact ⟨rooms, sf, by simpa [segment] using h⟩

end HobbesCore.HogSegment
