/-
The header of a request to a network server: `scanRequestFrame` and the
cursor of `processNetREPLRequest` in `lib/hobbes/ipc/net.C`.

A server reads what a client sends into a buffer, and `scanRequestFrame`
says whether the buffer starts with a whole request, how long it is, or how
many more bytes to read. `processNetREPLRequest` then takes the request
apart with a cursor of its own, which checks each read again. This file has
both, and proves that they cannot drift: a request the first calls whole,
the second reads to its last byte without a check failing.
-/
import HobbesCore.TypeCodec

namespace HobbesCore.NetFrame

open HobbesCore.TypeCodec (Bytes fromLE)

/-- What `scanRequestFrame` says of a buffer (`FrameScan`, with `*want` and
`*frameLen`). -/
inductive Scan where
  /-- The request is not all here; `want` more bytes can be read without
  reading past the field that came up short. -/
  | needMore (want : Nat)
  /-- A whole request, of `frameLen` bytes. -/
  | complete (frameLen : Nat)
  /-- The first byte is not a command. -/
  | invalid
  deriving Repr, DecidableEq

/-- A field of a request: some number of bytes, or eight bytes of length and
then that many bytes. -/
inductive Field where
  | fixed (k : Nat)
  | sized
  deriving Repr, DecidableEq

/-- The fields after the command byte: the `switch` of `scanRequestFrame`.
Command 0 is an expression to compile, with its types; command 1 an
expression already parsed; command 2 an invocation, whose argument is not
part of the header. Each starts with four bytes that number the
expression. -/
def layout (cmd : UInt8) : Option (List Field) :=
  if cmd = 0 then some [.fixed 4, .sized, .sized, .sized]
  else if cmd = 1 then some [.fixed 4, .sized, .sized]
  else if cmd = 2 then some [.fixed 4]
  else none

/-- The bytes of `b` from `off`, `k` of them (fewer if `b` ends first). -/
def bytesAt (b : Bytes) (off k : Nat) : Bytes := (b.drop off).take k

/-- The lambdas `fixed` and `sized` of `scanRequestFrame`: the offset after
the field, or how many bytes it is short of. -/
def scanField (b : Bytes) : Field → Nat → Except Nat Nat
  | .fixed k, off =>
    if b.length - off < k then .error (k - (b.length - off)) else .ok (off + k)
  | .sized, off =>
    if b.length - off < 8 then .error (8 - (b.length - off))
    else
      let len := fromLE (bytesAt b off 8)
      if b.length - off - 8 < len then .error (len - (b.length - off - 8))
      else .ok (off + 8 + len)

/-- The fields in turn, stopping at the first that is short. -/
def scanFields (b : Bytes) : List Field → Nat → Except Nat Nat
  | [], off => .ok off
  | f :: fs, off =>
    match scanField b f off with
    | .ok off' => scanFields b fs off'
    | .error w => .error w

/-- `scanRequestFrame`. -/
def scan (b : Bytes) : Scan :=
  match b with
  | [] => .needMore 1
  | cmd :: _ =>
    match layout cmd with
    | none => .invalid
    | some fs =>
      match scanFields b fs 1 with
      | .ok off => .complete off
      | .error w => .needMore w

/-- The cursor of `processNetREPLRequest` reading a field of the request
`f`: `readPrim`, `readStr` and `readBlob`, with `need` before each copy.
`none` is the exception `need` throws. -/
def parseField (f : Bytes) : Field → Nat → Option (Bytes × Nat)
  | .fixed k, off =>
    if k ≤ f.length - off then some (bytesAt f off k, off + k) else none
  | .sized, off =>
    if 8 ≤ f.length - off then
      let l := fromLE (bytesAt f off 8)
      if l ≤ f.length - (off + 8) then some (bytesAt f (off + 8) l, off + 8 + l) else none
    else none

def parseFields (f : Bytes) : List Field → Nat → Option (List Bytes × Nat)
  | [], off => some ([], off)
  | fld :: fs, off =>
    match parseField f fld off with
    | none => none
    | some (x, off') =>
      match parseFields f fs off' with
      | none => none
      | some (xs, off'') => some (x :: xs, off'')

/-- What `processNetREPLRequest` takes out of a request: the command, the
fields, and where its cursor stopped. -/
def parse (f : Bytes) : Option (UInt8 × List Bytes × Nat) :=
  match f with
  | [] => none
  | cmd :: _ =>
    match layout cmd with
    | none => none
    | some fs =>
      match parseFields f fs 1 with
      | none => none
      | some (xs, off) => some (cmd, xs, off)

/-! ## Bytes of a buffer that more is appended to -/

theorem bytesAt_append (b e : Bytes) (off k : Nat) (h : off + k ≤ b.length) :
    bytesAt (b ++ e) off k = bytesAt b off k := by
  unfold bytesAt
  rw [List.drop_append_of_le_length (by omega)]
  rw [List.take_append_of_le_length (by simp; omega)]

theorem bytesAt_length (b : Bytes) (off k : Nat) (h : off + k ≤ b.length) :
    (bytesAt b off k).length = k := by
  unfold bytesAt
  simp
  omega

/-! ## A field -/

/-- A field that is all there ends inside the buffer, after where it
started, and is the same field whatever comes after it. -/
theorem scanField_ok (b : Bytes) (fld : Field) (off off' : Nat)
    (h : scanField b fld off = .ok off') (ho : off ≤ b.length) :
    off ≤ off' ∧ off' ≤ b.length ∧ ∀ e, scanField (b ++ e) fld off = .ok off' := by
  cases fld with
  | fixed k =>
    simp only [scanField] at h
    split at h
    · cases h
    · cases h
      refine ⟨by omega, by omega, ?_⟩
      intro e
      simp only [scanField, List.length_append]
      rw [if_neg (by omega)]
  | sized =>
    simp only [scanField] at h
    split at h
    · cases h
    · split at h
      · cases h
      · cases h
        refine ⟨by omega, by omega, ?_⟩
        intro e
        simp only [scanField, List.length_append]
        rw [if_neg (by omega), bytesAt_append b e off 8 (by omega), if_neg (by omega)]

/-- A field that is short is short by more than nothing; it is still short,
by that much less, when fewer bytes than that arrive; and when it is all
there it ends no sooner than those bytes. -/
theorem scanField_error (b : Bytes) (fld : Field) (off w : Nat)
    (h : scanField b fld off = .error w) (ho : off ≤ b.length) :
    0 < w ∧
    (∀ e : Bytes, e.length < w → scanField (b ++ e) fld off = .error (w - e.length)) ∧
    (∀ (e : Bytes) off', scanField (b ++ e) fld off = .ok off' → b.length + w ≤ off') := by
  cases fld with
  | fixed k =>
    simp only [scanField] at h
    split at h
    · cases h
      refine ⟨by omega, ?_, ?_⟩
      · intro e he
        simp only [scanField, List.length_append]
        rw [if_pos (by omega)]
        congr 1
        omega
      · intro e off' h'
        simp only [scanField, List.length_append] at h'
        split at h'
        · cases h'
        · cases h'
          omega
    · cases h
  | sized =>
    simp only [scanField] at h
    split at h
    · cases h
      refine ⟨by omega, ?_, ?_⟩
      · intro e he
        simp only [scanField, List.length_append]
        rw [if_pos (by omega)]
        congr 1
        omega
      · intro e off' h'
        simp only [scanField, List.length_append] at h'
        split at h'
        · cases h'
        · split at h'
          · cases h'
          · cases h'
            omega
    · split at h
      · cases h
        refine ⟨by omega, ?_, ?_⟩
        · intro e he
          simp only [scanField, List.length_append]
          rw [if_neg (by omega), bytesAt_append b e off 8 (by omega), if_pos (by omega)]
          congr 1
          omega
        · intro e off' h'
          simp only [scanField, List.length_append] at h'
          rw [if_neg (by omega), bytesAt_append b e off 8 (by omega)] at h'
          split at h'
          · cases h'
          · cases h'
            omega
      · cases h

/-! ## The fields of a request -/

theorem scanFields_ok (b : Bytes) : ∀ (fs : List Field) (off off' : Nat),
    scanFields b fs off = .ok off' → off ≤ b.length →
    off ≤ off' ∧ off' ≤ b.length ∧ ∀ e, scanFields (b ++ e) fs off = .ok off'
  | [], off, off', h, ho => by
    simp only [scanFields] at h
    cases h
    exact ⟨Nat.le_refl _, ho, fun e => rfl⟩
  | fld :: fs, off, off', h, ho => by
    simp only [scanFields] at h
    split at h
    · rename_i o1 h1
      have ⟨a1, a2, a3⟩ := scanField_ok b fld off o1 h1 ho
      have ⟨c1, c2, c3⟩ := scanFields_ok b fs o1 off' h a2
      refine ⟨by omega, c2, ?_⟩
      intro e
      simp only [scanFields, a3 e, c3 e]
    · cases h

theorem scanFields_error (b : Bytes) : ∀ (fs : List Field) (off w : Nat),
    scanFields b fs off = .error w → off ≤ b.length →
    0 < w ∧
    (∀ e : Bytes, e.length < w → scanFields (b ++ e) fs off = .error (w - e.length)) ∧
    (∀ (e : Bytes) off', scanFields (b ++ e) fs off = .ok off' → b.length + w ≤ off')
  | [], off, w, h, _ => by simp [scanFields] at h
  | fld :: fs, off, w, h, ho => by
    simp only [scanFields] at h
    split at h
    · rename_i o1 h1
      have ⟨a1, a2, a3⟩ := scanField_ok b fld off o1 h1 ho
      have ⟨c1, c2, c3⟩ := scanFields_error b fs o1 w h a2
      refine ⟨c1, ?_, ?_⟩
      · intro e he
        simp only [scanFields, a3 e, c2 e he]
      · intro e off' h'
        simp only [scanFields, a3 e] at h'
        exact c3 e off' h'
    · rename_i w1 h1
      cases h
      have ⟨a1, a2, a3⟩ := scanField_error b fld off w h1 ho
      refine ⟨a1, ?_, ?_⟩
      · intro e he
        simp only [scanFields, a2 e he]
      · intro e off' h'
        simp only [scanFields] at h'
        split at h'
        · rename_i o1 h1'
          have := a3 e o1 h1'
          have ⟨d1, _, _⟩ := scanFields_ok (b ++ e) fs o1 off' h'
            (by
              have := (scanField_ok (b ++ e) fld off o1 h1' (by simp; omega)).2.1
              exact this)
          omega
        · cases h'

/-! ## What `scanRequestFrame` promises -/

/-- **A whole request is inside the buffer**, and is more than its command
byte. -/
theorem scan_complete_le (b : Bytes) (n : Nat) (h : scan b = .complete n) :
    1 ≤ n ∧ n ≤ b.length := by
  unfold scan at h
  split at h
  · cases h
  · rename_i cmd rest
    split at h
    · cases h
    · split at h
      · rename_i off hs
        cases h
        have := scanFields_ok (cmd :: rest) _ 1 _ hs (by simp)
        exact ⟨this.1, this.2.1⟩
      · cases h

/-- **A whole request stays the request it is**, whatever arrives after it:
the bytes of the next request do not change where this one ends. -/
theorem scan_complete_append (b e : Bytes) (n : Nat) (h : scan b = .complete n) :
    scan (b ++ e) = .complete n := by
  unfold scan at h
  split at h
  · cases h
  · rename_i cmd rest
    split at h
    · cases h
    · rename_i fs hl
      split at h
      · rename_i off hs
        cases h
        have := (scanFields_ok (cmd :: rest) fs 1 _ hs (by simp)).2.2 e
        simp only [scan, List.cons_append, hl]
        rw [List.cons_append] at this
        rw [this]
      · cases h

/-- A buffer that does not start with a command never will. -/
theorem scan_invalid_append (b e : Bytes) (h : scan b = .invalid) :
    scan (b ++ e) = .invalid := by
  unfold scan at h
  split at h
  · cases h
  · rename_i cmd rest
    split at h
    · rename_i hl
      simp only [scan, List.cons_append, hl]
    · split at h <;> cases h

/-- **`want` is never nothing**: a server that reads as many bytes as it is
told to is never told to read none, which would be read as the end of the
connection. -/
theorem scan_needMore_pos (b : Bytes) (w : Nat) (h : scan b = .needMore w) : 0 < w := by
  unfold scan at h
  split at h
  · cases h
    decide
  · rename_i cmd rest
    split at h
    · cases h
    · split at h
      · cases h
      · rename_i w' hs
        cases h
        exact (scanFields_error (cmd :: rest) _ 1 _ hs (by simp)).1

/-- **Reading `want` bytes never reads past the request.** When the request
is at last whole, it is at least as long as the buffer was plus the `want`
it was given, so those bytes were all its own: none belonged to the request
after it, or to the argument of an invocation, which the compiled code
reads from the socket for itself. -/
theorem scan_needMore_within (b e : Bytes) (w n : Nat) (h : scan b = .needMore w)
    (hc : scan (b ++ e) = .complete n) : b.length + w ≤ n := by
  unfold scan at h
  split at h
  · cases h
    have := (scan_complete_le _ _ hc).1
    simp
    omega
  · rename_i cmd rest
    split at h
    · cases h
    · rename_i fs hl
      split at h
      · cases h
      · rename_i w' hs
        cases h
        simp only [scan, List.cons_append, hl] at hc
        split at hc
        · rename_i off hs'
          cases hc
          have := (scanFields_error (cmd :: rest) fs 1 _ hs (by simp)).2.2 e n
          rw [List.cons_append] at this
          exact this hs'
        · cases hc

/-- Fewer bytes than `want` leave the request short, by that many fewer. -/
theorem scan_needMore_append (b e : Bytes) (w : Nat) (h : scan b = .needMore w)
    (hb : b ≠ []) (he : e.length < w) : scan (b ++ e) = .needMore (w - e.length) := by
  unfold scan at h
  split at h
  · exact absurd rfl hb
  · rename_i cmd rest
    split at h
    · cases h
    · rename_i fs hl
      split at h
      · cases h
      · rename_i w' hs
        cases h
        have := (scanFields_error (cmd :: rest) fs 1 _ hs (by simp)).2.1 e he
        simp only [scan, List.cons_append, hl]
        rw [List.cons_append] at this
        rw [this]

/-! ## The two readers of a request agree -/

theorem bytesAt_take (b : Bytes) (n off k : Nat) (h : off + k ≤ n) (hn : n ≤ b.length) :
    bytesAt (b.take n) off k = bytesAt b off k := by
  have : bytesAt (b.take n ++ b.drop n) off k = bytesAt (b.take n) off k :=
    bytesAt_append _ _ _ _ (by simp; omega)
  rw [List.take_append_drop] at this
  exact this.symm

/-- A field the scan found whole, the cursor reads from the request alone,
to the same end. -/
theorem parseField_of_scanField (b : Bytes) (n : Nat) (fld : Field) (off off' : Nat)
    (h : scanField b fld off = .ok off') (hn : off' ≤ n) (hnb : n ≤ b.length) :
    ∃ x, parseField (b.take n) fld off = some (x, off') := by
  cases fld with
  | fixed k =>
    simp only [scanField] at h
    split at h
    · cases h
    · cases h
      refine ⟨bytesAt (b.take n) off k, ?_⟩
      simp only [parseField, List.length_take]
      rw [if_pos (by omega)]
  | sized =>
    simp only [scanField] at h
    split at h
    · cases h
    · split at h
      · cases h
      · cases h
        refine ⟨bytesAt (b.take n) (off + 8) (fromLE (bytesAt b off 8)), ?_⟩
        simp only [parseField, List.length_take]
        rw [if_pos (by omega), bytesAt_take b n off 8 (by omega) hnb, if_pos (by omega)]

theorem parseFields_of_scanFields (b : Bytes) (n : Nat) (hnb : n ≤ b.length) :
    ∀ (fs : List Field) (off : Nat), scanFields b fs off = .ok n → off ≤ b.length →
    ∃ xs, parseFields (b.take n) fs off = some (xs, n) ∧ xs.length = fs.length
  | [], off, h, _ => by
    simp only [scanFields] at h
    cases h
    exact ⟨[], rfl, rfl⟩
  | fld :: fs, off, h, ho => by
    simp only [scanFields] at h
    split at h
    · rename_i o1 h1
      have ⟨_, a2, _⟩ := scanField_ok b fld off o1 h1 ho
      have ⟨c1, _, _⟩ := scanFields_ok b fs o1 n h a2
      have ⟨x, hx⟩ := parseField_of_scanField b n fld off o1 h1 c1 hnb
      have ⟨xs, hxs, hl⟩ := parseFields_of_scanFields b n hnb fs o1 h a2
      exact ⟨x :: xs, by simp only [parseFields, hx, hxs], by simp [hl]⟩
    · cases h

/-- **The two readers cannot drift.** A request `scanRequestFrame` calls
whole, of `n` bytes, the cursor of `processNetREPLRequest` reads from those
`n` bytes without `need` ever failing, takes out a value for every field,
and stops at the last byte. The check in `need` is there in case the two
are ever changed apart; as they are written, it never fails. -/
theorem parse_of_scan (b : Bytes) (n : Nat) (h : scan b = .complete n) :
    ∃ cmd xs fs, parse (b.take n) = some (cmd, xs, n) ∧ layout cmd = some fs ∧
      xs.length = fs.length := by
  have hle := scan_complete_le b n h
  unfold scan at h
  split at h
  · cases h
  · rename_i cmd rest
    split at h
    · cases h
    · rename_i fs hl
      split at h
      · rename_i off hs
        cases h
        have ⟨xs, hxs, hlen⟩ := parseFields_of_scanFields (cmd :: rest) n hle.2 fs 1 hs (by simp)
        refine ⟨cmd, xs, fs, ?_, hl, hlen⟩
        obtain ⟨m, rfl⟩ : ∃ m, n = m + 1 := ⟨n - 1, by omega⟩
        simp only [List.take_succ_cons] at hxs ⊢
        simp only [parse, hl, hxs]
      · cases h

/-! ## A length a peer claims

`recvSized` in `include/hobbes/net.H` reads a string or an array whose
length came first. The length is the peer's word, so room is made for the
values as they arrive and not for the length. -/

/-- `maxClaimedLengthStepBytes`. -/
def maxStepBytes : Nat := 64 * 1024

/-- `claimedLengthStep<T>(have, n)`, for values of `elem` bytes: how many
more to make room for. -/
def claimedLengthStep (elem got n : Nat) : Nat :=
  min (n - got) (max 1 (maxStepBytes / elem))

/-- The loop of `recvSized`: the sizes the container is given in turn, from
`got` values up to the `n` claimed. Each is filled from the socket before
the next is made, or the read fails and the loop is left. -/
def recvSizes (elem n : Nat) : Nat → Nat → List Nat
  | 0, _ => []
  | fuel + 1, got =>
    if got < n then
      (got + claimedLengthStep elem got n) :: recvSizes elem n fuel (got + claimedLengthStep elem got n)
    else []

/-- **Room is made for at least one value more**, while there are values to
come, so the loop moves on. -/
theorem claimedLengthStep_pos (elem got n : Nat) (h : got < n) :
    0 < claimedLengthStep elem got n := by
  unfold claimedLengthStep
  omega

/-- **Room is never made past the length claimed.** -/
theorem claimedLengthStep_le (elem got n : Nat) (h : got ≤ n) :
    got + claimedLengthStep elem got n ≤ n := by
  unfold claimedLengthStep
  omega

/-- **Room is made for no more than 64K at a time** (or for one value, if
one is larger than that): a peer that claims a length and sends nothing has
that much held for it and no more. -/
theorem claimedLengthStep_bytes (elem got n : Nat) :
    elem * claimedLengthStep elem got n ≤ max elem maxStepBytes := by
  unfold claimedLengthStep
  rcases Nat.le_total 1 (maxStepBytes / elem) with h | h
  · rw [Nat.max_eq_right h]
    have h2 : elem * min (n - got) (maxStepBytes / elem) ≤ elem * (maxStepBytes / elem) :=
      Nat.mul_le_mul_left _ (Nat.min_le_right _ _)
    have h1 := Nat.mul_div_le maxStepBytes elem
    have h3 : maxStepBytes ≤ max elem maxStepBytes := Nat.le_max_right _ _
    omega
  · rw [Nat.max_eq_left h]
    have h2 : elem * min (n - got) 1 ≤ elem * 1 := Nat.mul_le_mul_left _ (Nat.min_le_right _ _)
    have h3 : elem ≤ max elem maxStepBytes := Nat.le_max_left _ _
    omega

/-- **The loop ends at the length claimed**, in no more turns than there
are values to come: the last size it makes is `n`, and every size before it
is less. -/
theorem recvSizes_ends (elem n : Nat) : ∀ (fuel got : Nat), got < n → n - got ≤ fuel →
    (recvSizes elem n fuel got).getLast? = some n ∧
    ∀ s ∈ recvSizes elem n fuel got, got < s ∧ s ≤ n
  | 0, got, h, hf => by omega
  | fuel + 1, got, h, hf => by
    have hp := claimedLengthStep_pos elem got n h
    have hl := claimedLengthStep_le elem got n (Nat.le_of_lt h)
    simp only [recvSizes, if_pos h]
    rcases Nat.lt_or_ge (got + claimedLengthStep elem got n) n with hlt | hge
    · have ⟨a, b⟩ := recvSizes_ends elem n fuel _ hlt (by omega)
      refine ⟨?_, ?_⟩
      · rw [List.getLast?_cons]
        simp [a]
      · intro s hs
        simp only [List.mem_cons] at hs
        rcases hs with rfl | hs
        · omega
        · have := b s hs
          omega
    · have hnil : recvSizes elem n fuel (got + claimedLengthStep elem got n) = [] := by
        cases fuel with
        | zero => rfl
        | succ f => simp only [recvSizes, if_neg (by omega : ¬ got + claimedLengthStep elem got n < n)]
      rw [hnil]
      refine ⟨?_, ?_⟩
      · simp
        omega
      · intro s hs
        simp only [List.mem_cons, List.not_mem_nil, or_false] at hs
        omega

/-! ### A frame sent to `hog`

`receiveFrame` in `bin/hog/netconnection.C` reads a frame the same way: eight
bytes of length, which is refused above a limit, and then that many bytes. -/

/-- The loop of `receiveFrame`: the sizes the buffer is given in turn, from
`got` bytes up to the `n` claimed, where the peer sends `sent` bytes after the
length and then no more. The read that runs out is the last. -/
def frameSizes (sent n : Nat) : Nat → Nat → List Nat
  | 0, _ => []
  | fuel + 1, got =>
    if got < n then
      (got + claimedLengthStep 1 got n) ::
        (if got + claimedLengthStep 1 got n ≤ sent then
          frameSizes sent n fuel (got + claimedLengthStep 1 got n)
        else [])
    else []

/-- `receiveFrame`: nothing if the length is refused, or the sizes the buffer
is given. -/
def frame (limit sent n : Nat) : Option (List Nat) :=
  if n ≤ limit then some (frameSizes sent n n 0) else none

/-- The buffer is never larger than what was sent and one step more. -/
theorem frameSizes_held (sent n : Nat) : ∀ (fuel got : Nat), got ≤ sent →
    ∀ s ∈ frameSizes sent n fuel got, s ≤ sent + maxStepBytes
  | 0, _, _, s, hs => by simp [frameSizes] at hs
  | fuel + 1, got, h, s, hs => by
    have hb : claimedLengthStep 1 got n ≤ maxStepBytes := by
      unfold claimedLengthStep maxStepBytes
      omega
    by_cases hlt : got < n
    · simp only [frameSizes, if_pos hlt, List.mem_cons] at hs
      rcases hs with hs | hs
      · omega
      · by_cases hd : got + claimedLengthStep 1 got n ≤ sent
        · rw [if_pos hd] at hs
          exact frameSizes_held sent n fuel _ hd s hs
        · rw [if_neg hd] at hs
          cases hs
    · simp only [frameSizes, if_neg hlt] at hs
      cases hs

/-- **What is held for a frame is in proportion to what was sent of it**: no
more than that and 64K, whatever length was claimed. -/
theorem frame_held (limit sent n : Nat) (ss : List Nat) (h : frame limit sent n = some ss) :
    ∀ s ∈ ss, s ≤ sent + maxStepBytes := by
  unfold frame at h
  split at h
  · cases h
    exact frameSizes_held sent n n 0 (Nat.zero_le _)
  · cases h

/-- Where all of the bytes claimed are sent, the loop is that of `recvSized`. -/
theorem frameSizes_whole (sent n : Nat) (hn : n ≤ sent) : ∀ (fuel got : Nat),
    frameSizes sent n fuel got = recvSizes 1 n fuel got
  | 0, _ => rfl
  | fuel + 1, got => by
    by_cases hlt : got < n
    · have hl := claimedLengthStep_le 1 got n (Nat.le_of_lt hlt)
      simp only [frameSizes, recvSizes, if_pos hlt, if_pos (Nat.le_trans hl hn)]
      rw [frameSizes_whole sent n hn fuel _]
    · simp only [frameSizes, recvSizes, if_neg hlt]

/-- **A frame that is sent whole is read whole**: the last size the buffer is
given is the length claimed. -/
theorem frame_whole (limit sent n : Nat) (hpos : 0 < n) (hl : n ≤ limit) (hn : n ≤ sent) :
    ∃ ss, frame limit sent n = some ss ∧ ss.getLast? = some n := by
  refine ⟨frameSizes sent n n 0, ?_, ?_⟩
  · unfold frame
    rw [if_pos hl]
  · rw [frameSizes_whole sent n hn]
    exact (recvSizes_ends 1 n n 0 hpos (Nat.le_refl _)).1

/-! ## Reads that cannot leave the buffer

`scan` and `parse` above take bytes with `bytesAt`, which gives fewer bytes
when the buffer ends and so cannot say that a read was outside it. Here the
two are written again with every read made by `readAt`, which asks for each
byte by its place and is nothing when one is not there, and every read
written down. They are then proved to be `scan` and `parse` on every buffer:
no read is ever outside it. -/

/-- A read of `k` bytes at `off`: each is asked for by its place, and the
read is nothing if the buffer has no such byte. -/
def readAt (b : Bytes) (off : Nat) : Nat → Option Bytes
  | 0 => some []
  | k + 1 =>
    match b[off]? with
    | none => none
    | some x =>
      match readAt b (off + 1) k with
      | none => none
      | some xs => some (x :: xs)

/-- **A read that gives bytes was inside the buffer.** -/
theorem readAt_inside (b : Bytes) : ∀ (k off : Nat) (x : Bytes),
    readAt b off k = some x → k = 0 ∨ off + k ≤ b.length
  | 0, _, _, _ => Or.inl rfl
  | k + 1, off, x, h => by
    by_cases hlt : off < b.length
    · cases hr : readAt b (off + 1) k with
      | none => simp [readAt, hr, List.getElem?_eq_getElem hlt] at h
      | some xs =>
        have := readAt_inside b k (off + 1) xs hr
        omega
    · have hn : b[off]? = none := List.getElem?_eq_none (by omega)
      simp [readAt, hn] at h

/-- A read inside the buffer gives the bytes `bytesAt` does. -/
theorem readAt_some (b : Bytes) : ∀ (k off : Nat), off + k ≤ b.length →
    readAt b off k = some (bytesAt b off k)
  | 0, off, _ => by simp [readAt, bytesAt]
  | k + 1, off, h => by
    have hlt : off < b.length := by omega
    have ih := readAt_some b k (off + 1) (by omega)
    simp only [readAt, List.getElem?_eq_getElem hlt, ih]
    simp only [bytesAt]
    rw [List.drop_eq_getElem_cons hlt, List.take_succ_cons]

/-- The reads a reader made: where each started and how many bytes. -/
abbrev Reads := List (Nat × Nat)

/-- Every read is inside the buffer. -/
def Within (b : Bytes) : Reads → Prop
  | [] => True
  | (off, k) :: r => off + k ≤ b.length ∧ Within b r

/-- The bytes read in all. -/
def bytesRead : Reads → Nat
  | [] => 0
  | (_, k) :: r => k + bytesRead r

theorem Within_append (b : Bytes) : ∀ (r r' : Reads), Within b r → Within b r' → Within b (r ++ r')
  | [], _, _, h => h
  | (_, _) :: r, r', h, h' => ⟨h.1, Within_append b r r' h.2 h'⟩

theorem Within_mem (b : Bytes) : ∀ (r : Reads), Within b r → ∀ p ∈ r, p.1 + p.2 ≤ b.length
  | [], _, p, hp => by cases hp
  | (off, k) :: r, h, p, hp => by
    rcases List.mem_cons.mp hp with rfl | hp
    · exact h.1
    · exact Within_mem b r h.2 p hp

theorem bytesRead_append : ∀ (r r' : Reads), bytesRead (r ++ r') = bytesRead r + bytesRead r'
  | [], r' => by simp [bytesRead]
  | (_, k) :: r, r' => by
    simp only [List.cons_append, bytesRead, bytesRead_append r r']
    omega

/-- `scanField`, with its reads. A field of a fixed size is counted and not
read; of a field with a length, the eight bytes of length are read. `none`
is a read outside the buffer. -/
def scanFieldC (b : Bytes) : Field → Nat → Option (Except Nat Nat × Reads)
  | .fixed k, off =>
    some (if b.length - off < k then .error (k - (b.length - off)) else .ok (off + k), [])
  | .sized, off =>
    if b.length - off < 8 then some (.error (8 - (b.length - off)), [])
    else
      match readAt b off 8 with
      | none => none
      | some l =>
        some (if b.length - off - 8 < fromLE l then .error (fromLE l - (b.length - off - 8))
              else .ok (off + 8 + fromLE l), [(off, 8)])

def scanFieldsC (b : Bytes) : List Field → Nat → Option (Except Nat Nat × Reads)
  | [], off => some (.ok off, [])
  | f :: fs, off =>
    match scanFieldC b f off with
    | none => none
    | some (.error w, r) => some (.error w, r)
    | some (.ok off', r) =>
      match scanFieldsC b fs off' with
      | none => none
      | some (x, r') => some (x, r ++ r')

/-- `scanRequestFrame`, with its reads. -/
def scanC (b : Bytes) : Option (Scan × Reads) :=
  if b.length = 0 then some (.needMore 1, [])
  else
    match readAt b 0 1 with
    | some [cmd] =>
      match layout cmd with
      | none => some (.invalid, [(0, 1)])
      | some fs =>
        match scanFieldsC b fs 1 with
        | none => none
        | some (.ok off, r) => some (.complete off, (0, 1) :: r)
        | some (.error w, r) => some (.needMore w, (0, 1) :: r)
    | _ => none

theorem scanFieldC_eq (b : Bytes) (fld : Field) (off : Nat) :
    ∃ r, scanFieldC b fld off = some (scanField b fld off, r) ∧ Within b r ∧
      r.length ≤ 1 ∧ bytesRead r ≤ 8 := by
  cases fld with
  | fixed k => exact ⟨[], rfl, trivial, by simp, by simp [bytesRead]⟩
  | sized =>
    by_cases h8 : b.length - off < 8
    · exact ⟨[], by simp only [scanFieldC, scanField, if_pos h8], trivial, by simp, by simp [bytesRead]⟩
    · exact ⟨[(off, 8)],
        by simp only [scanFieldC, scanField, if_neg h8, readAt_some b 8 off (by omega)],
        ⟨by omega, trivial⟩, by simp, by simp [bytesRead]⟩

theorem scanFieldsC_eq (b : Bytes) : ∀ (fs : List Field) (off : Nat),
    ∃ r, scanFieldsC b fs off = some (scanFields b fs off, r) ∧ Within b r ∧
      r.length ≤ fs.length ∧ bytesRead r ≤ 8 * fs.length
  | [], off => ⟨[], rfl, trivial, by simp, by simp [bytesRead]⟩
  | fld :: fs, off => by
    obtain ⟨r, h1, w1, l1, s1⟩ := scanFieldC_eq b fld off
    cases hs : scanField b fld off with
    | error w =>
      rw [hs] at h1
      refine ⟨r, by simp only [scanFieldsC, h1, scanFields, hs], w1, ?_, ?_⟩
      · simp only [List.length_cons]; omega
      · simp only [List.length_cons]; omega
    | ok o1 =>
      rw [hs] at h1
      obtain ⟨r', h2, w2, l2, s2⟩ := scanFieldsC_eq b fs o1
      refine ⟨r ++ r', by simp only [scanFieldsC, h1, h2, scanFields, hs],
        Within_append b r r' w1 w2, ?_, ?_⟩
      · simp only [List.length_append, List.length_cons]; omega
      · rw [bytesRead_append]; simp only [List.length_cons]; omega

theorem layout_length (cmd : UInt8) (fs : List Field) (h : layout cmd = some fs) :
    fs.length ≤ 4 := by
  unfold layout at h
  split at h
  · cases h; decide
  · split at h
    · cases h; decide
    · split at h
      · cases h; decide
      · cases h

/-- **The scan reads nothing outside the buffer, whatever the buffer is**,
and is done in a number of reads that does not grow with it. Written with
reads that are nothing outside the buffer, it is `scan` on every buffer, so
no such read is made; each of its reads is inside the buffer; and there are
at most five of them, of 33 bytes in all (the command byte, and eight bytes
of length for a field that has one: the scan has no loop, and counts the
bytes of a field without reading them). -/
theorem scanC_total (b : Bytes) :
    ∃ r, scanC b = some (scan b, r) ∧ Within b r ∧ r.length ≤ 5 ∧ bytesRead r ≤ 33 := by
  cases b with
  | nil => exact ⟨[], rfl, trivial, by simp, by simp [bytesRead]⟩
  | cons cmd rest =>
    have hr : readAt (cmd :: rest) 0 1 = some [cmd] := by simp [readAt]
    have hn : ¬ (cmd :: rest).length = 0 := by simp
    cases hl : layout cmd with
    | none =>
      exact ⟨[(0, 1)], by simp only [scanC, if_neg hn, hr, hl, scan],
        ⟨by simp, trivial⟩, by simp, by simp [bytesRead]⟩
    | some fs =>
      obtain ⟨r, h1, w1, l1, s1⟩ := scanFieldsC_eq (cmd :: rest) fs 1
      have hfs := layout_length cmd fs hl
      cases hs : scanFields (cmd :: rest) fs 1 with
      | error w =>
        rw [hs] at h1
        refine ⟨(0, 1) :: r, by simp only [scanC, if_neg hn, hr, hl, h1, scan, hs],
          ⟨by simp, w1⟩, ?_, ?_⟩
        · simp only [List.length_cons]; omega
        · simp only [bytesRead]; omega
      | ok o1 =>
        rw [hs] at h1
        refine ⟨(0, 1) :: r, by simp only [scanC, if_neg hn, hr, hl, h1, scan, hs],
          ⟨by simp, w1⟩, ?_, ?_⟩
        · simp only [List.length_cons]; omega
        · simp only [bytesRead]; omega

/-- `parseField`, with its reads: the bytes of a field of a fixed size, or
the eight bytes of length and then the bytes they count, each after the
check `need` makes. The outer `none` is a read outside the frame; the inner
is `need` failing. -/
def parseFieldC (f : Bytes) : Field → Nat → Option (Option (Bytes × Nat) × Reads)
  | .fixed k, off =>
    if k ≤ f.length - off then
      match readAt f off k with
      | none => none
      | some x => some (some (x, off + k), [(off, k)])
    else some (none, [])
  | .sized, off =>
    if 8 ≤ f.length - off then
      match readAt f off 8 with
      | none => none
      | some lb =>
        if fromLE lb ≤ f.length - (off + 8) then
          match readAt f (off + 8) (fromLE lb) with
          | none => none
          | some x => some (some (x, off + 8 + fromLE lb), [(off, 8), (off + 8, fromLE lb)])
        else some (none, [(off, 8)])
    else some (none, [])

def parseFieldsC (f : Bytes) : List Field → Nat → Option (Option (List Bytes × Nat) × Reads)
  | [], off => some (some ([], off), [])
  | fld :: fs, off =>
    match parseFieldC f fld off with
    | none => none
    | some (none, r) => some (none, r)
    | some (some (x, off'), r) =>
      match parseFieldsC f fs off' with
      | none => none
      | some (none, r') => some (none, r ++ r')
      | some (some (xs, off''), r') => some (some (x :: xs, off''), r ++ r')

/-- The cursor of `processNetREPLRequest`, with its reads. -/
def parseC (f : Bytes) : Option (Option (UInt8 × List Bytes × Nat) × Reads) :=
  if 1 ≤ f.length then
    match readAt f 0 1 with
    | some [cmd] =>
      match layout cmd with
      | none => some (none, [(0, 1)])
      | some fs =>
        match parseFieldsC f fs 1 with
        | none => none
        | some (none, r) => some (none, (0, 1) :: r)
        | some (some (xs, off), r) => some (some (cmd, xs, off), (0, 1) :: r)
    | _ => none
  else some (none, [])

/-- A field read by a cursor that is inside the frame: the reads are inside
it, are of bytes after the cursor and before the frame's end, and move the
cursor by as many bytes as they read. -/
theorem parseFieldC_eq (f : Bytes) (fld : Field) (off : Nat) (ho : off ≤ f.length) :
    ∃ r, parseFieldC f fld off = some (parseField f fld off, r) ∧ Within f r ∧
      r.length ≤ 2 ∧ off + bytesRead r ≤ f.length ∧
      ∀ x off', parseField f fld off = some (x, off') → off' = off + bytesRead r := by
  cases fld with
  | fixed k =>
    by_cases h : k ≤ f.length - off
    · refine ⟨[(off, k)],
        by simp only [parseFieldC, parseField, if_pos h, readAt_some f k off (by omega)],
        ⟨by omega, trivial⟩, by simp, by simp only [bytesRead]; omega, ?_⟩
      intro x off' hx
      simp only [parseField, if_pos h, Option.some.injEq, Prod.mk.injEq] at hx
      simp only [bytesRead]
      omega
    · refine ⟨[], by simp only [parseFieldC, parseField, if_neg h], trivial, by simp,
        by simp only [bytesRead]; omega, ?_⟩
      intro x off' hx
      simp only [parseField, if_neg h] at hx
      cases hx
  | sized =>
    by_cases h8 : 8 ≤ f.length - off
    · by_cases hl : fromLE (bytesAt f off 8) ≤ f.length - (off + 8)
      · refine ⟨[(off, 8), (off + 8, fromLE (bytesAt f off 8))],
          by simp only [parseFieldC, parseField, if_pos h8, readAt_some f 8 off (by omega),
              if_pos hl, readAt_some f (fromLE (bytesAt f off 8)) (off + 8) (by omega)],
          ⟨by omega, by omega, trivial⟩, by simp, by simp only [bytesRead]; omega, ?_⟩
        intro x off' hx
        simp only [parseField, if_pos h8, if_pos hl, Option.some.injEq, Prod.mk.injEq] at hx
        simp only [bytesRead]
        omega
      · refine ⟨[(off, 8)],
          by simp only [parseFieldC, parseField, if_pos h8, readAt_some f 8 off (by omega),
              if_neg hl],
          ⟨by omega, trivial⟩, by simp, by simp only [bytesRead]; omega, ?_⟩
        intro x off' hx
        simp only [parseField, if_pos h8, if_neg hl] at hx
        cases hx
    · refine ⟨[], by simp only [parseFieldC, parseField, if_neg h8], trivial, by simp,
        by simp only [bytesRead]; omega, ?_⟩
      intro x off' hx
      simp only [parseField, if_neg h8] at hx
      cases hx

theorem parseFieldsC_eq (f : Bytes) : ∀ (fs : List Field) (off : Nat), off ≤ f.length →
    ∃ r, parseFieldsC f fs off = some (parseFields f fs off, r) ∧ Within f r ∧
      r.length ≤ 2 * fs.length ∧ off + bytesRead r ≤ f.length ∧
      ∀ xs off', parseFields f fs off = some (xs, off') → off' = off + bytesRead r
  | [], off, ho => by
    refine ⟨[], rfl, trivial, by simp, by simp only [bytesRead]; omega, ?_⟩
    intro xs off' hx
    simp only [parseFields, Option.some.injEq, Prod.mk.injEq] at hx
    simp only [bytesRead]
    omega
  | fld :: fs, off, ho => by
    obtain ⟨r, h1, w1, l1, s1, e1⟩ := parseFieldC_eq f fld off ho
    cases hp : parseField f fld off with
    | none =>
      rw [hp] at h1
      refine ⟨r, by simp only [parseFieldsC, h1, parseFields, hp], w1, ?_, s1, ?_⟩
      · simp only [List.length_cons]; omega
      · intro xs off' hx
        simp only [parseFields, hp] at hx
        cases hx
    | some p =>
      obtain ⟨x, o1⟩ := p
      rw [hp] at h1
      have ho1 : o1 = off + bytesRead r := e1 x o1 hp
      obtain ⟨r', h2, w2, l2, s2, e2⟩ := parseFieldsC_eq f fs o1 (by omega)
      cases hq : parseFields f fs o1 with
      | none =>
        rw [hq] at h2
        refine ⟨r ++ r', by simp only [parseFieldsC, h1, h2, parseFields, hp, hq],
          Within_append f r r' w1 w2, ?_, ?_, ?_⟩
        · simp only [List.length_append, List.length_cons]; omega
        · rw [bytesRead_append]; omega
        · intro xs off' hx
          simp only [parseFields, hp, hq] at hx
          cases hx
      | some q =>
        obtain ⟨xs, o2⟩ := q
        rw [hq] at h2
        have ho2 : o2 = o1 + bytesRead r' := e2 xs o2 hq
        refine ⟨r ++ r', by simp only [parseFieldsC, h1, h2, parseFields, hp, hq],
          Within_append f r r' w1 w2, ?_, ?_, ?_⟩
        · simp only [List.length_append, List.length_cons]; omega
        · rw [bytesRead_append]; omega
        · intro xs' off' hx
          simp only [parseFields, hp, hq, Option.some.injEq, Prod.mk.injEq] at hx
          rw [bytesRead_append]
          omega

/-- **The cursor reads nothing outside the frame, whatever the frame is**,
and its work is bounded by the frame's length. Written with reads that are
nothing outside the frame, it is `parse` on every frame (one the scan has
not passed as well), so no such read is made; each of its reads is inside
the frame; there are at most nine of them (the command byte and, for each
of at most four fields, its length and its bytes); and the bytes read in
all are no more than the frame has, since each read starts where the one
before it ended. A frame the cursor refuses, it refuses by the check `need`
and not by a read. -/
theorem parseC_total (f : Bytes) :
    ∃ r, parseC f = some (parse f, r) ∧ Within f r ∧ r.length ≤ 9 ∧
      bytesRead r ≤ f.length := by
  cases f with
  | nil => exact ⟨[], rfl, trivial, by simp, by simp [bytesRead]⟩
  | cons cmd rest =>
    have hr : readAt (cmd :: rest) 0 1 = some [cmd] := by simp [readAt]
    have hn : 1 ≤ (cmd :: rest).length := by simp
    cases hl : layout cmd with
    | none =>
      exact ⟨[(0, 1)], by simp only [parseC, if_pos hn, hr, hl, parse],
        ⟨by simp, trivial⟩, by simp, by simp [bytesRead]⟩
    | some fs =>
      obtain ⟨r, h1, w1, l1, s1, _⟩ := parseFieldsC_eq (cmd :: rest) fs 1 hn
      have hfs := layout_length cmd fs hl
      cases hp : parseFields (cmd :: rest) fs 1 with
      | none =>
        rw [hp] at h1
        refine ⟨(0, 1) :: r, by simp only [parseC, if_pos hn, hr, hl, h1, parse, hp],
          ⟨by simp, w1⟩, ?_, ?_⟩
        · simp only [List.length_cons]; omega
        · simp only [bytesRead]; omega
      | some q =>
        obtain ⟨xs, o2⟩ := q
        rw [hp] at h1
        refine ⟨(0, 1) :: r, by simp only [parseC, if_pos hn, hr, hl, h1, parse, hp],
          ⟨by simp, w1⟩, ?_, ?_⟩
        · simp only [List.length_cons]; omega
        · simp only [bytesRead]; omega

/-! ## The size of a request a connection holds

`readNetREPLRequests` keeps the bytes of a request that has not all arrived
in a buffer of the connection's, and reads into it no more than the scan
asks for, and no more than 64K at a time. A buffer that the next read could
take past `maxBufferedRequestBytes` is not read into: the connection is
closed. -/

/-- `maxBufferedRequestBytes`. -/
def maxBufferedRequestBytes : Nat := 64 * 1024 * 1024

/-- The most `readNetREPLRequests` reads at a time. -/
def maxReadBytes : Nat := 64 * 1024

/-- What a turn of the loop of `readNetREPLRequests` does with the buffer. -/
inductive Turn where
  /-- The connection is closed: the buffer starts with no request, or the
  next read could take it past the cap. -/
  | drop
  /-- The request at the start of the buffer is served and taken off it. -/
  | serve (frameLen : Nat)
  /-- Up to `chunk` bytes are read from the socket. -/
  | read (chunk : Nat)
  deriving Repr, DecidableEq

def turn (b : Bytes) : Turn :=
  match scan b with
  | .invalid => .drop
  | .complete n => .serve n
  | .needMore w =>
    if b.length + min w maxReadBytes > maxBufferedRequestBytes then .drop
    else .read (min w maxReadBytes)

/-- The buffer after a turn in which the socket had `arrive` to give, or
`none` for a connection that is closed. -/
def afterTurn (b arrive : Bytes) : Option Bytes :=
  match turn b with
  | .drop => none
  | .serve n => some (b.drop n)
  | .read chunk => some (b ++ arrive.take chunk)

/-- The buffer after a turn for each of `arrivals`. -/
def afterTurns : Bytes → List Bytes → Option Bytes
  | b, [] => some b
  | b, a :: as =>
    match afterTurn b a with
    | none => none
    | some b' => afterTurns b' as

/-- A read is of at least one byte. -/
theorem turn_read_pos (b : Bytes) (chunk : Nat) (h : turn b = .read chunk) : 0 < chunk := by
  unfold turn at h
  split at h
  · cases h
  · cases h
  · rename_i w hs
    have := scan_needMore_pos b w hs
    split at h
    · cases h
    · cases h
      simp only [maxReadBytes]
      omega

/-- A turn leaves a buffer within the cap within it. -/
theorem afterTurn_le (b arrive b' : Bytes) (h : afterTurn b arrive = some b')
    (hb : b.length ≤ maxBufferedRequestBytes) : b'.length ≤ maxBufferedRequestBytes := by
  unfold afterTurn at h
  split at h
  · cases h
  · cases h
    simp only [List.length_drop]
    omega
  · rename_i chunk ht
    cases h
    unfold turn at ht
    split at ht
    · cases ht
    · cases ht
    · split at ht
      · cases ht
      · cases ht
        simp only [List.length_append, List.length_take]
        omega

/-- **The buffer a connection holds is never longer than the cap**, whatever
the peer sends and however it arrives: from an empty buffer, after any
number of turns, the buffer has at most `maxBufferedRequestBytes` bytes. -/
theorem afterTurns_le : ∀ (arrivals : List Bytes) (b b' : Bytes),
    afterTurns b arrivals = some b' → b.length ≤ maxBufferedRequestBytes →
    b'.length ≤ maxBufferedRequestBytes
  | [], b, b', h, hb => by
    simp only [afterTurns, Option.some.injEq] at h
    rw [← h]
    exact hb
  | a :: as, b, b', h, hb => by
    simp only [afterTurns] at h
    split at h
    · cases h
    · rename_i b1 h1
      exact afterTurns_le as b1 b' h (afterTurn_le b a b1 h1 hb)

theorem afterTurns_nil_le (arrivals : List Bytes) (b' : Bytes)
    (h : afterTurns [] arrivals = some b') : b'.length ≤ maxBufferedRequestBytes :=
  afterTurns_le arrivals [] b' h (by simp [maxBufferedRequestBytes])

/-- `nextRequest`, which serves a connection from memory, as far as the cap
goes: a request that is not all there is waited for only while the bytes
held are within the cap. `none` is the connection closed. -/
def scanCapped (b : Bytes) : Option Scan :=
  match scan b with
  | .invalid => none
  | .complete n => some (.complete n)
  | .needMore w => if b.length > maxBufferedRequestBytes then none else some (.needMore w)

/-- A request still waited for is within the cap. -/
theorem scanCapped_needMore (b : Bytes) (w : Nat) (h : scanCapped b = some (.needMore w)) :
    b.length ≤ maxBufferedRequestBytes := by
  unfold scanCapped at h
  split at h
  · cases h
  · cases h
  · split at h
    · cases h
    · omega

/-! ## Offsets of 64 bits

The offsets above are numbers with no upper end; in the code they are
`size_t`. With a cursor that is inside the frame, the subtractions the
checks make do not wrap, and neither do the additions that follow a check
that passed. -/

/-- `need(k)` of the cursor, as it is computed: `k > n - off` in 64 bits is
the refusal. -/
def need64 (n off k : UInt64) : Bool := decide (k ≤ n - off)

/-- **`n - off` does not wrap** for a cursor inside the frame, so `need` is
the comparison of the model. -/
theorem need64_iff (n off k : UInt64) (h : off ≤ n) :
    need64 n off k = true ↔ k.toNat ≤ n.toNat - off.toNat := by
  have h' : off.toNat ≤ n.toNat := UInt64.le_iff_toNat_le.mp h
  simp only [need64, decide_eq_true_eq, UInt64.le_iff_toNat_le, UInt64.toNat_sub_of_le n off h]

/-- **A cursor that `need` let move stays inside the frame**, and the
addition that moves it does not wrap. -/
theorem need64_advance (n off k : UInt64) (h : off ≤ n) (hk : need64 n off k = true) :
    (off + k).toNat = off.toNat + k.toNat ∧ off + k ≤ n := by
  have h' : off.toNat ≤ n.toNat := UInt64.le_iff_toNat_le.mp h
  have hk' := (need64_iff n off k h).mp hk
  have hn := UInt64.toNat_lt n
  have hs : (off + k).toNat = off.toNat + k.toNat := by
    rw [UInt64.toNat_add, Nat.mod_eq_of_lt (by omega)]
  exact ⟨hs, UInt64.le_iff_toNat_le.mpr (by omega)⟩

/-- The same of `sized` in `scanRequestFrame`: with `off` inside the buffer
and the eight bytes of length there, `n - off - 8` does not wrap, and when
the bytes the length counts are there too, neither does `off + 8 + len`,
which is inside the buffer. -/
theorem sized64 (n off len : UInt64) (h : off ≤ n) (h8 : ¬ n - off < 8) :
    (n - off - 8).toNat = n.toNat - off.toNat - 8 ∧
    (¬ n - off - 8 < len →
      (off + 8 + len).toNat = off.toNat + 8 + len.toNat ∧ off + 8 + len ≤ n) := by
  have h' : off.toNat ≤ n.toNat := UInt64.le_iff_toNat_le.mp h
  have hn := UInt64.toNat_lt n
  have hsub : (n - off).toNat = n.toNat - off.toNat := UInt64.toNat_sub_of_le n off h
  have h8' : 8 ≤ n.toNat - off.toNat := by
    have : ¬ (n - off).toNat < (8 : UInt64).toNat := fun c => h8 (UInt64.lt_iff_toNat_lt.mpr c)
    rw [hsub] at this
    have e8 : (8 : UInt64).toNat = 8 := rfl
    omega
  have hsub8 : (n - off - 8).toNat = n.toNat - off.toNat - 8 := by
    have e8 : (8 : UInt64).toNat = 8 := rfl
    rw [UInt64.toNat_sub_of_le (n - off) 8 (UInt64.le_iff_toNat_le.mpr (by omega)), hsub, e8]
  refine ⟨hsub8, ?_⟩
  intro hl
  have hl' : len.toNat ≤ n.toNat - off.toNat - 8 := by
    have : ¬ (n - off - 8).toNat < len.toNat := fun c => hl (UInt64.lt_iff_toNat_lt.mpr c)
    omega
  have e8 : (8 : UInt64).toNat = 8 := rfl
  have hs8 : (off + 8).toNat = off.toNat + 8 := by
    rw [UInt64.toNat_add, e8, Nat.mod_eq_of_lt (by omega)]
  have hs : (off + 8 + len).toNat = off.toNat + 8 + len.toNat := by
    rw [UInt64.toNat_add, hs8, Nat.mod_eq_of_lt (by omega)]
  exact ⟨hs, UInt64.le_iff_toNat_le.mpr (by omega)⟩

end HobbesCore.NetFrame
