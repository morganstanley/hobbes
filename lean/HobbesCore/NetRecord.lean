/-
The records of a protected session: `NetREPLRecordStream` in
`include/hobbes/netrecord.H`.

After a handshake that asks for it, nothing goes over a connection as it is.
What one side has to send is cut into pieces of no more than 64K, its
authenticator's protector makes a token of each piece (`seal`), and the
token is sent after four bytes that say how long it is. The other side reads
the four bytes and then the token, has its protector open it, and only then
gives the bytes to the code that reads requests or results: nothing of a
record is handed on before all of it is there and the protector has taken it.

A read is like `recv`: it gives what it has, as much as was asked for or
less, and on a connection that does not wait it says "again" when a record
is not all there, keeping what it has of it. This file has that reader
(`read`) and the plainest one, which takes a byte at a time (`parse`), and
proves them the same; and that what is sent protected is what is read.
-/
import HobbesCore.TypeCodec

namespace HobbesCore.NetRecord

open HobbesCore.TypeCodec (Bytes fromLE toLE)

/-- `maxNetREPLRecordPlaintextBytes`. -/
def maxPlain : Nat := 65536
/-- `maxNetREPLRecordTokenBytes`. -/
def maxToken : Nat := 1048576

/-- A number from bytes in network order (`ntohl`). -/
def fromBE (bs : Bytes) : Nat := fromLE bs.reverse
/-- The bytes of a number in network order (`htonl`). -/
def toBE (k n : Nat) : Bytes := (toLE k n).reverse

theorem toBE_length (k n : Nat) : (toBE k n).length = k := by simp [toBE]

theorem fromBE_toBE (k n : Nat) (h : n < 256 ^ k) : fromBE (toBE k n) = n := by
  simp [fromBE, toBE, TypeCodec.fromLE_toLE k n h]

/-- One direction of a `NetREPLRecordStream`, for the reader. `got` is what
has arrived of the record being read (`tokenSize` and `token`, with
`sizeRead` and `tokenRead`); `out` is the plaintext of every record opened
so far; `prot` is the protector's state, and `failed` that it or a check
threw. -/
structure St (υ : Type) where
  got : Bytes
  out : Bytes
  prot : υ
  failed : Bool

/-- A stream as it is made. -/
def start {υ : Type} (u : υ) : St υ := { got := [], out := [], prot := u, failed := false }

/-- The checks after a read. `op` is the protector's `open`, which gives
the plaintext and its next state, or throws (`none`). A length of zero or
over `maxToken` fails when the four bytes are there, before room is made;
a record that is all there is opened, and its plaintext must be between one
byte and `maxPlain`. -/
def settle {υ : Type} (op : υ → Bytes → Option (Bytes × υ)) (s : St υ) : St υ :=
  if s.got.length < 4 then s
  else if fromBE (s.got.take 4) = 0 ∨ maxToken < fromBE (s.got.take 4) then
    { s with failed := true, got := [] }
  else if s.got.length - 4 < fromBE (s.got.take 4) then s
  else
    match op s.prot (s.got.drop 4) with
    | none => { s with failed := true, got := [] }
    | some (p, u) =>
      if p = [] ∨ maxPlain < p.length then { s with failed := true, got := [] }
      else { s with got := [], out := s.out ++ p, prot := u }

/-! ## The plain reader -/

def push {υ : Type} (s : St υ) (b : UInt8) : St υ := { s with got := s.got ++ [b] }

/-- The stream a byte at a time: where it ends, and the bytes it did not
take, which is all that follow a failure. -/
def parse {υ : Type} (op : υ → Bytes → Option (Bytes × υ)) : St υ → Bytes → St υ × Bytes
  | s, [] => (s, [])
  | s, b :: bs => if s.failed = true then (s, b :: bs) else parse op (settle op (push s b)) bs

/-! ## The reader -/

/-- How many bytes `fill` asks for: what is missing of the length, or of
the token. A read never asks for bytes past the record. -/
def want {υ : Type} (s : St υ) : Nat :=
  if s.got.length < 4 then 4 - s.got.length
  else fromBE (s.got.take 4) - (s.got.length - 4)

/-- A `fill`: the `recv`s of what is missing, as far as there are bytes,
and the checks after. -/
def recvStep {υ : Type} (op : υ → Bytes → Option (Bytes × υ)) (s : St υ) (inbox : Bytes) :
    St υ × Bytes :=
  (settle op { s with got := s.got ++ inbox.take (min (want s) inbox.length) },
   inbox.drop (min (want s) inbox.length))

/-- The two fills of a read with no plaintext in hand: the length, if it is
not all there, and then the token, if the length now is. -/
def fills {υ : Type} (op : υ → Bytes → Option (Bytes × υ)) (s : St υ) (inbox : Bytes) :
    St υ × Bytes :=
  let a := if s.got.length < 4 then recvStep op s inbox else (s, inbox)
  if a.1.failed = false ∧ 4 ≤ a.1.got.length then recvStep op a.1 a.2 else a

/-- What a read gives. -/
inductive Got where
  /-- some plaintext -/
  | bytes (bs : Bytes)
  /-- `EAGAIN`: a record is not all there -/
  | again
  /-- an exception -/
  | error
  deriving Repr, DecidableEq

/-- `NetREPLRecordStream::read` on a connection that does not wait, for
`size` bytes (more than none). `handed` is how much of the plaintext the
caller has been given (`pos`, counted from the first record). With
plaintext in hand it gives of that and reads nothing. Otherwise it reads
what there is of one record, and gives of its plaintext if it came whole. -/
def read {υ : Type} (op : υ → Bytes → Option (Bytes × υ)) (size : Nat) (s : St υ) (handed : Nat)
    (inbox : Bytes) : Got × St υ × Nat × Bytes :=
  if s.failed = true then (.error, s, handed, inbox)
  else if handed < s.out.length then
    (.bytes ((s.out.drop handed).take size), s, handed + min size (s.out.length - handed), inbox)
  else if (fills op s inbox).1.failed = true then
    (.error, (fills op s inbox).1, handed, (fills op s inbox).2)
  else if handed < (fills op s inbox).1.out.length then
    (.bytes (((fills op s inbox).1.out.drop handed).take size), (fills op s inbox).1,
      handed + min size ((fills op s inbox).1.out.length - handed), (fills op s inbox).2)
  else (.again, (fills op s inbox).1, handed, (fills op s inbox).2)

/-- A record is not all there, and what there is of it is in order. -/
def Inside {υ : Type} (s : St υ) : Prop :=
  s.got.length < 4 ∨
    (4 ≤ s.got.length ∧ fromBE (s.got.take 4) ≠ 0 ∧ fromBE (s.got.take 4) ≤ maxToken ∧
      s.got.length - 4 < fromBE (s.got.take 4))

theorem start_inside {υ : Type} (u : υ) : Inside (start u) := by
  simp [Inside, start]

theorem settle_inside {υ : Type} (op : υ → Bytes → Option (Bytes × υ)) (s : St υ) :
    Inside (settle op s) := by
  unfold settle
  split
  · rename_i h; exact Or.inl h
  · split
    · exact Or.inl (by simp)
    · rename_i h1 h2
      split
      · rename_i h3
        exact Or.inr ⟨by omega, fun e => h2 (Or.inl e), by omega, h3⟩
      · split
        · exact Or.inl (by simp)
        · split <;> exact Or.inl (by simp)

theorem settle_of_inside {υ : Type} (op : υ → Bytes → Option (Bytes × υ)) (s : St υ)
    (h : Inside s) : settle op s = s := by
  unfold settle
  rcases h with h | ⟨h4, h1, h2, h3⟩
  · rw [if_pos h]
  · rw [if_neg (by omega), if_neg (by omega), if_pos h3]

theorem want_pos {υ : Type} (s : St υ) (h : Inside s) : 1 ≤ want s := by
  unfold want
  rcases h with h | ⟨h4, _, _, h3⟩
  · rw [if_pos h]; omega
  · rw [if_neg (by omega)]; omega

theorem inside_push {υ : Type} (s : St υ) (b : UInt8) (h : Inside s) (hw : 2 ≤ want s) :
    Inside (push s b) ∧ want s - 1 ≤ want (push s b) := by
  unfold want at hw ⊢
  unfold Inside
  simp only [push, List.length_append, List.length_singleton]
  by_cases hl : s.got.length < 4
  · rw [if_pos hl] at hw
    exact ⟨Or.inl (by omega), by rw [if_pos hl, if_pos (by omega)]; omega⟩
  · rw [if_neg hl] at hw
    have ht : (s.got ++ [b]).take 4 = s.got.take 4 := List.take_append_of_le_length (by omega)
    rcases h with h | ⟨h4, h1, h2, h3⟩
    · exact (hl h).elim
    · rw [ht]
      exact ⟨Or.inr ⟨by omega, h1, h2, by omega⟩, by rw [if_neg hl, if_neg (by omega)]; omega⟩

theorem parse_failed {υ : Type} (op : υ → Bytes → Option (Bytes × υ)) (s : St υ) (bs : Bytes)
    (h : s.failed = true) : parse op s bs = (s, bs) := by
  cases bs with
  | nil => rfl
  | cons b bs => simp [parse, h]

/-- Bytes read together are bytes read one at a time. -/
theorem parse_pushes {υ : Type} (op : υ → Bytes → Option (Bytes × υ)) (p : Bytes) :
    ∀ (s : St υ) (rest : Bytes), Inside s → s.failed = false → p.length ≤ want s →
      parse op s (p ++ rest) = parse op (settle op { s with got := s.got ++ p }) rest := by
  induction p with
  | nil =>
    intro s rest h _ _
    have e : ({ s with got := s.got ++ [] } : St υ) = s := by simp
    rw [e, settle_of_inside op s h]
    rfl
  | cons b p ih =>
    intro s rest h hf hl
    have e0 : parse op s (b :: p ++ rest) = parse op (settle op (push s b)) (p ++ rest) := by
      simp [parse, hf]
    rw [e0]
    cases p with
    | nil => rfl
    | cons c p =>
      have hw : 2 ≤ want s := by simp only [List.length_cons] at hl; omega
      obtain ⟨hi, hw'⟩ := inside_push s b h hw
      rw [settle_of_inside op _ hi]
      have := ih (push s b) rest hi hf (by simp only [List.length_cons] at hl ⊢; omega)
      rw [this]
      simp [push]

theorem recvStep_parse {υ : Type} (op : υ → Bytes → Option (Bytes × υ)) (s : St υ)
    (inbox : Bytes) (h : Inside s) (hf : s.failed = false) :
    parse op s inbox = parse op (recvStep op s inbox).1 (recvStep op s inbox).2 ∧
      Inside (recvStep op s inbox).1 := by
  refine ⟨?_, settle_inside op _⟩
  have := parse_pushes op (inbox.take (min (want s) inbox.length)) s
    (inbox.drop (min (want s) inbox.length)) h hf (by simp only [List.length_take]; omega)
  rw [List.take_append_drop] at this
  exact this

/-- What a fill leaves: the stream failed, or a record was opened, or
every byte there was has been taken, or the length is now all there and in
order with the token still to come. -/
theorem recvStep_ends {υ : Type} (op : υ → Bytes → Option (Bytes × υ)) (s : St υ)
    (inbox : Bytes) (h : Inside s) :
    (∃ p, (recvStep op s inbox).1.out = s.out ++ p) ∧
    ((recvStep op s inbox).1.failed = true ∨
      s.out.length < (recvStep op s inbox).1.out.length ∨
      (recvStep op s inbox).2 = [] ∨
      (s.got.length < 4 ∧ 4 ≤ (recvStep op s inbox).1.got.length ∧
        (recvStep op s inbox).1.out = s.out)) := by
  by_cases hs : inbox.length < want s
  · -- not all that was asked for: the record is still not all there
    have hin : Inside ({ s with got := s.got ++ inbox } : St υ) := by
      unfold want at hs
      unfold Inside
      simp only [List.length_append]
      rcases h with h | ⟨h4, h1, h2, h3⟩
      · rw [if_pos h] at hs
        exact Or.inl (by omega)
      · rw [if_neg (by omega)] at hs
        have ht : (s.got ++ inbox).take 4 = s.got.take 4 :=
          List.take_append_of_le_length (by omega)
        rw [ht]
        exact Or.inr ⟨by omega, h1, h2, by omega⟩
    have e : recvStep op s inbox = ({ s with got := s.got ++ inbox }, []) := by
      simp only [recvStep, Nat.min_eq_right (Nat.le_of_lt hs), List.take_length, List.drop_length]
      rw [settle_of_inside op _ hin]
    rw [e]
    exact ⟨⟨[], by simp⟩, Or.inr (Or.inr (Or.inl rfl))⟩
  · have hm : min (want s) inbox.length = want s := Nat.min_eq_left (by omega)
    simp only [recvStep, hm]
    have hlen : (s.got ++ inbox.take (want s)).length = s.got.length + want s := by
      simp only [List.length_append, List.length_take]; omega
    unfold settle
    simp only [hlen]
    rcases h with h | ⟨h4, h1, h2, h3⟩
    · -- the length is all there now
      have hw : want s = 4 - s.got.length := by unfold want; rw [if_pos h]
      rw [if_neg (by omega)]
      split
      · exact ⟨⟨[], by simp⟩, Or.inl rfl⟩
      · rename_i hc
        rw [if_pos (by omega)]
        exact ⟨⟨[], by simp⟩, Or.inr (Or.inr (Or.inr ⟨h, by simp only [hlen]; omega, rfl⟩))⟩
    · -- the token is all there now
      have hw : want s = fromBE (s.got.take 4) - (s.got.length - 4) := by
        unfold want; rw [if_neg (by omega)]
      have ht : (s.got ++ inbox.take (want s)).take 4 = s.got.take 4 :=
        List.take_append_of_le_length (by omega)
      rw [if_neg (by omega), ht, if_neg (by omega), if_neg (by omega)]
      split
      · exact ⟨⟨[], by simp⟩, Or.inl rfl⟩
      · split
        · exact ⟨⟨[], by simp⟩, Or.inl rfl⟩
        · rename_i p u _ hp
          refine ⟨⟨p, rfl⟩, Or.inr (Or.inl ?_)⟩
          have : p ≠ [] := fun e => hp (Or.inl e)
          have := List.length_pos_iff.mpr this
          simp only [List.length_append]; omega

/-- **The fills of a read are some steps of the plain reader.** They leave
the stream failed, or with a record opened, or with every byte taken. -/
theorem fills_spec {υ : Type} (op : υ → Bytes → Option (Bytes × υ)) (s : St υ) (inbox : Bytes)
    (h : Inside s) (hf : s.failed = false) :
    parse op s inbox = parse op (fills op s inbox).1 (fills op s inbox).2 ∧
    Inside (fills op s inbox).1 ∧
    (∃ p, (fills op s inbox).1.out = s.out ++ p) ∧
    ((fills op s inbox).1.failed = true ∨ s.out.length < (fills op s inbox).1.out.length ∨
      (fills op s inbox).2 = []) := by
  unfold fills
  by_cases hl : s.got.length < 4
  · simp only [hl, if_true]
    obtain ⟨a1, a2⟩ := recvStep_parse op s inbox h hf
    obtain ⟨⟨p, a3⟩, a4⟩ := recvStep_ends op s inbox h
    split
    · rename_i hc
      obtain ⟨b1, b2⟩ := recvStep_parse op _ (recvStep op s inbox).2 a2 hc.1
      obtain ⟨⟨q, b3⟩, b4⟩ := recvStep_ends op _ (recvStep op s inbox).2 a2
      refine ⟨a1.trans b1, b2, ⟨p ++ q, by rw [b3, a3, List.append_assoc]⟩, ?_⟩
      rcases b4 with b4 | b4 | b4 | b4
      · exact Or.inl b4
      · have := congrArg List.length a3
        simp only [List.length_append] at this
        exact Or.inr (Or.inl (by omega))
      · exact Or.inr (Or.inr b4)
      · exact absurd b4.1 (by omega)
    · rename_i hc
      refine ⟨a1, a2, ⟨p, a3⟩, ?_⟩
      rcases a4 with a4 | a4 | a4 | a4
      · exact Or.inl a4
      · exact Or.inr (Or.inl a4)
      · exact Or.inr (Or.inr a4)
      · -- the length is there and in order, so the token is read too
        by_cases hff : (recvStep op s inbox).1.failed = true
        · exact Or.inl hff
        · exact absurd ⟨by simpa using hff, a4.2.1⟩ hc
  · simp only [hl, if_false]
    rw [if_pos ⟨hf, by omega⟩]
    obtain ⟨b1, b2⟩ := recvStep_parse op s inbox h hf
    obtain ⟨b3, b4⟩ := recvStep_ends op s inbox h
    refine ⟨b1, b2, b3, ?_⟩
    rcases b4 with b4 | b4 | b4 | b4
    · exact Or.inl b4
    · exact Or.inr (Or.inl b4)
    · exact Or.inr (Or.inr b4)
    · exact absurd b4.1 hl

/-- **A read is some steps of the plain reader, and gives the plaintext
that follows what it gave before.** `handed` moves along `out` and never
past its end; a read that gives bytes gives at least one; and a read says
"again" only when it has given everything opened and taken every byte that
had arrived, so nothing that could be read is left waiting. -/
theorem read_spec {υ : Type} (op : υ → Bytes → Option (Bytes × υ)) (size : Nat) (s : St υ)
    (handed : Nat) (inbox : Bytes) (h : Inside s) (hh : handed ≤ s.out.length) (hsz : 0 < size)
    (g : Got) (s' : St υ) (handed' : Nat) (inbox' : Bytes)
    (hr : read op size s handed inbox = (g, s', handed', inbox')) :
    parse op s inbox = parse op s' inbox' ∧ Inside s' ∧ handed' ≤ s'.out.length ∧
    (match g with
      | .bytes bs => bs = (s'.out.drop handed).take (handed' - handed) ∧ handed < handed'
      | .again => handed' = handed ∧ handed = s'.out.length ∧ inbox' = []
      | .error => handed' = handed ∧ s'.failed = true) := by
  have give : ∀ (t : St υ), handed < t.out.length →
      (t.out.drop handed).take size =
        (t.out.drop handed).take (handed + min size (t.out.length - handed) - handed) ∧
      handed < handed + min size (t.out.length - handed) ∧
      handed + min size (t.out.length - handed) ≤ t.out.length := by
    intro t ht
    refine ⟨?_, by omega, by omega⟩
    rw [Nat.add_sub_cancel_left, List.take_eq_take_iff]
    simp only [List.length_drop]
    omega
  unfold read at hr
  split at hr
  · rename_i hf
    cases hr
    exact ⟨rfl, h, hh, rfl, hf⟩
  · rename_i hf
    have hf' : s.failed = false := by simpa using hf
    split at hr
    · rename_i hp
      cases hr
      obtain ⟨g1, g2, g3⟩ := give s hp
      exact ⟨rfl, h, g3, g1, g2⟩
    · rename_i hp
      obtain ⟨f1, f2, ⟨p, f3⟩, f4⟩ := fills_spec op s inbox h hf'
      split at hr
      · rename_i hbf
        cases hr
        exact ⟨f1, f2, by rw [f3]; simp only [List.length_append]; omega, rfl, hbf⟩
      · rename_i hbf
        split at hr
        · rename_i hq
          cases hr
          obtain ⟨g1, g2, g3⟩ := give _ hq
          exact ⟨f1, f2, g3, g1, g2⟩
        · rename_i hq
          cases hr
          have e : handed = (fills op s inbox).1.out.length := by
            rw [f3] at hq ⊢; simp only [List.length_append] at hq ⊢; omega
          refine ⟨f1, f2, by omega, rfl, e, ?_⟩
          rcases f4 with f4 | f4 | f4
          · exact absurd f4 hbf
          · omega
          · exact f4

/-! ## What is sent protected is what is read -/

/-- A record as `NetREPLRecordStream::seal` sends it: the token's length in
four bytes, and the token. -/
def frame (tok : Bytes) : Bytes := toBE 4 tok.length ++ tok

/-- A whole record, in order, is opened: the plain reader gives its
protector the token and has the plaintext. -/
theorem parse_frame {υ : Type} (op : υ → Bytes → Option (Bytes × υ)) (s : St υ)
    (tok p rest : Bytes) (u : υ) (hg : s.got = []) (hf : s.failed = false)
    (h0 : tok ≠ []) (hl : tok.length ≤ maxToken) (ho : op s.prot tok = some (p, u))
    (hp0 : p ≠ []) (hpl : p.length ≤ maxPlain) :
    parse op s (frame tok ++ rest) = parse op { s with out := s.out ++ p, prot := u } rest := by
  have hpos : 0 < tok.length := List.length_pos_iff.mpr h0
  have h32 : tok.length < 256 ^ 4 := by simp only [maxToken] at hl; omega
  have hin : Inside s := Or.inl (by simp [hg])
  have e : frame tok ++ rest = (toBE 4 tok.length ++ tok) ++ rest := rfl
  have hfull := parse_pushes op (toBE 4 tok.length) s (tok ++ rest) hin hf
    (by simp [want, hg, toBE_length])
  rw [e, List.append_assoc, hfull, hg, List.nil_append]
  have ht4 : (toBE 4 tok.length).take 4 = toBE 4 tok.length :=
    List.take_of_length_le (by simp [toBE_length])
  have hin1 : Inside ({ s with got := toBE 4 tok.length } : St υ) := by
    refine Or.inr ⟨by simp [toBE_length], ?_, ?_, ?_⟩
    · simp only [ht4]; rw [fromBE_toBE 4 _ h32]; omega
    · simp only [ht4]; rw [fromBE_toBE 4 _ h32]; exact hl
    · simp only [ht4, toBE_length]; rw [fromBE_toBE 4 _ h32]; omega
  rw [settle_of_inside op _ hin1]
  have h2 := parse_pushes op tok ({ s with got := toBE 4 tok.length } : St υ) rest hin1 hf
    (by
      simp only [want, toBE_length, Nat.lt_irrefl, if_false, ht4]
      rw [fromBE_toBE 4 _ h32]; omega)
  rw [h2]
  congr 1
  have ht : (toBE 4 tok.length ++ tok).take 4 = toBE 4 tok.length := by
    rw [List.take_append_of_le_length (by simp [toBE_length])]; exact ht4
  have hd : (toBE 4 tok.length ++ tok).drop 4 = tok := by
    rw [List.drop_append_of_le_length (by simp [toBE_length])]
    simp [List.drop_of_length_le, toBE_length]
  simp only [settle, List.length_append, toBE_length, ht, hd]
  rw [fromBE_toBE 4 _ h32, if_neg (by omega), if_neg (by omega), if_neg (by omega), ho]
  simp only
  rw [if_neg (by intro hc; rcases hc with hc | hc; exact hp0 hc; omega)]

/-- The records a sender makes of some pieces of plaintext. `seal` is its
protector's, with its state. -/
def frames {τ : Type} (sealFn : τ → Bytes → Bytes × τ) : τ → List Bytes → Bytes
  | _, [] => []
  | t, p :: ps => frame (sealFn t p).1 ++ frames sealFn (sealFn t p).2 ps

/-- A sender's and a receiver's protectors go together: where their states
correspond, what one seals the other opens to the same plaintext, with a
token the stream takes, and their states correspond again. -/
def Paired {τ υ : Type} (sealFn : τ → Bytes → Bytes × τ) (op : υ → Bytes → Option (Bytes × υ))
    (R : τ → υ → Prop) : Prop :=
  ∀ t u p, R t u → p ≠ [] → p.length ≤ maxPlain →
    (sealFn t p).1 ≠ [] ∧ (sealFn t p).1.length ≤ maxToken ∧
    ∃ u', op u (sealFn t p).1 = some (p, u') ∧ R (sealFn t p).2 u'

/-- **What is sent protected is what is read.** Pieces of plaintext, each
of a length a record may have, sealed and sent one after another, are read
at the other end as those pieces end to end, with no failure and no byte
left over. -/
theorem parse_frames {τ υ : Type} (sealFn : τ → Bytes → Bytes × τ)
    (op : υ → Bytes → Option (Bytes × υ)) (R : τ → υ → Prop) (hpair : Paired sealFn op R)
    (ps : List Bytes) :
    ∀ (t : τ) (s : St υ), R t s.prot → s.got = [] → s.failed = false →
      (∀ p ∈ ps, p ≠ [] ∧ p.length ≤ maxPlain) →
      ∃ u, parse op s (frames sealFn t ps) =
        ({ s with out := s.out ++ ps.flatten, prot := u }, []) := by
  induction ps with
  | nil =>
    intro t s _ _ _ _
    exact ⟨s.prot, by simp [frames, parse]⟩
  | cons p ps ih =>
    intro t s hR hg hf hps
    obtain ⟨hp0, hpl⟩ := hps p List.mem_cons_self
    obtain ⟨k0, kl, u', ko, kR⟩ := hpair t s.prot p hR hp0 hpl
    simp only [frames]
    rw [parse_frame op s _ p _ u' hg hf k0 kl ko hp0 hpl]
    obtain ⟨u, hu⟩ := ih (sealFn t p).2 { s with out := s.out ++ p, prot := u' } kR hg hf
      (fun q hq => hps q (List.mem_cons_of_mem _ hq))
    exact ⟨u, by rw [hu]; simp [List.append_assoc]⟩

/-- The pieces `sendData` cuts what it is given into: `maxPlain` bytes at a
time. -/
def cut : Nat → Bytes → List Bytes
  | 0, _ => []
  | n + 1, bs => if bs = [] then [] else bs.take maxPlain :: cut n (bs.drop maxPlain)

theorem cut_spec (n : Nat) : ∀ (bs : Bytes), bs.length ≤ n →
    (cut n bs).flatten = bs ∧ ∀ p ∈ cut n bs, p ≠ [] ∧ p.length ≤ maxPlain := by
  induction n with
  | zero =>
    intro bs h
    have : bs = [] := List.length_eq_zero_iff.mp (by omega)
    subst this
    simp [cut]
  | succ n ih =>
    intro bs h
    unfold cut
    split
    · rename_i he; subst he; simp
    · rename_i hne
      have hpos : 0 < bs.length := List.length_pos_iff.mpr hne
      obtain ⟨i1, i2⟩ := ih (bs.drop maxPlain) (by simp only [List.length_drop, maxPlain]; omega)
      refine ⟨by simp only [List.flatten_cons, i1, List.take_append_drop], ?_⟩
      intro p hp
      rcases List.mem_cons.mp hp with hp | hp
      · subst hp
        refine ⟨fun e => ?_, by simp only [List.length_take]; omega⟩
        have := congrArg List.length e
        simp only [List.length_take, List.length_nil, maxPlain] at this
        omega
      · exact i2 p hp

/-- **A message of any length arrives as it was sent**: cut into records as
`sendData` cuts it, sealed, and read at the other end. -/
theorem parse_sendData {τ υ : Type} (sealFn : τ → Bytes → Bytes × τ)
    (op : υ → Bytes → Option (Bytes × υ)) (R : τ → υ → Prop) (hpair : Paired sealFn op R)
    (t : τ) (u : υ) (hR : R t u) (data : Bytes) :
    ∃ u', parse op (start u) (frames sealFn t (cut data.length data)) =
      ({ (start u) with out := data, prot := u' }, []) := by
  obtain ⟨c1, c2⟩ := cut_spec data.length data (Nat.le_refl _)
  obtain ⟨u', h⟩ := parse_frames sealFn op R hpair (cut data.length data) t (start u) hR rfl rfl c2
  exact ⟨u', by rw [h, c1]; simp [start]⟩

end HobbesCore.NetRecord
