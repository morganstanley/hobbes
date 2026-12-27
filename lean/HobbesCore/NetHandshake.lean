/-
The handshake of a network listener: `netREPLConnection`, `readVersionWord`,
`readSizedField` and `authenticatePeer` in `lib/hobbes/ipc/net.C`.

A listener that has accepted a connection serves no request from it until
the peer has opened the session: four bytes that say how it means to, and,
for a listener with an authenticator, the name of a mechanism and one token
after another, each answered, until the authenticator accepts or refuses.
None of it is read by waiting. The event loop calls the handler when there
are bytes, the handler takes what there is, and what it has of a word or of
a field is kept until the rest comes.

This file has that handler (`call`), written after the C++ a read at a
time, and beside it the plainest reader there could be, which takes one
byte at a time (`parse`). It proves that they are the same reader: however
the peer's bytes are cut into packets, and however many of them each call
finds, the connection ends where the bytes alone say it does, with the same
answers sent and the same bytes left for the requests that follow. What
gets a connection served is then read off the plain one.
-/
import HobbesCore.TypeCodec

namespace HobbesCore.NetHandshake

open HobbesCore.TypeCodec (Bytes fromLE toLE)

/-- What a session says of a token (`NetREPLAuthSession::Result`). -/
inductive Verdict where
  | cont
  | accept
  | reject
  deriving Repr, DecidableEq

/-- What a listener was installed with (`NetREPLRegistration`). `step` is
its authenticator's session: the verdict on a token, the token to answer
with, and the session after. A session that throws, and an authenticator
that makes no session, refuse; here that is a `step` that says `reject`. -/
structure Reg (σ : Type) where
  /-- whether it has an authenticator -/
  auth : Bool
  /-- the word a client must open with -/
  version : Nat
  /-- whether the mechanism's name follows the word -/
  names : Bool
  mech : Bytes
  maxToken : Nat
  step : σ → Bytes → Verdict × Bytes × σ

/-- Where a connection is in its handshake. -/
inductive Phase where
  /-- reading the version word -/
  | word
  /-- reading the mechanism's name -/
  | name
  /-- reading a token -/
  | token
  /-- the handshake is done: `Server::connect` is called, and what the peer
  sends from here is requests -/
  | served
  /-- `dropConnection` -/
  | dropped
  deriving Repr, DecidableEq

/-- A token as `sendHandshakeReply` sends it. -/
def sized (bs : Bytes) : Bytes := toLE 8 bs.length ++ bs

/-- An answer to a token (`sendHandshakeReply`): a status, and for two of
them a token of the server's. -/
inductive Reply where
  /-- `netREPLAuthRejected` -/
  | rejected
  /-- `netREPLAuthAccepted` -/
  | accepted
  /-- `netREPLAuthContinue` -/
  | cont (tok : Bytes)
  /-- `netREPLAuthWrongMechanism` -/
  | wrongMech
  /-- `netREPLAuthAcceptedWithToken` -/
  | acceptedWith (tok : Bytes)
  deriving Repr, DecidableEq

def Reply.status : Reply → UInt8
  | .rejected => 0
  | .accepted => 1
  | .cont _ => 2
  | .wrongMech => 3
  | .acceptedWith _ => 4

def Reply.tok : Reply → Bytes
  | .cont t => t
  | .acceptedWith t => t
  | _ => []

/-- The answer says the peer is authenticated. -/
def Reply.accepts : Reply → Bool
  | .accepted => true
  | .acceptedWith _ => true
  | _ => false

/-- The bytes of an answer. -/
def Reply.wire : Reply → Bytes
  | .rejected => [0]
  | .accepted => [1]
  | .cont t => 2 :: sized t
  | .wrongMech => [3]
  | .acceptedWith t => 4 :: sized t

/-- The bytes of some answers, as the peer receives them. -/
def wire (out : List Reply) : Bytes := (out.map Reply.wire).flatten

/-- `HandshakeState`, with what has been sent to the peer. `got` is what has
arrived of the word or the field being read: for a field, its eight bytes of
size and then its bytes (`SizedField`, whose `sizeHave` and `dataHave` are
how much of each there is). -/
structure St (σ : Type) where
  phase : Phase
  got : Bytes
  word : Bytes
  mech : Bytes
  sess : σ
  rounds : Nat
  out : List Reply

/-- `net::maxNetREPLMechanismNameBytes`. -/
def nameLimit : Nat := 64
/-- `net::maxNetREPLAuthRounds`. -/
def maxRounds : Nat := 32
/-- The most room `readSizedField` makes for one read. -/
def pieceLimit : Nat := 16384
/-- `net::netREPLVersion`, the word that opens a session with no
authentication. -/
def plainVersion : Nat := 0x00010000

/-- A connection as it is accepted. -/
def start {σ : Type} (s0 : σ) : St σ :=
  { phase := .word, got := [], word := [], mech := [], sess := s0, rounds := 0, out := [] }

/-- What there is of a field (`FieldRead`). -/
inductive Field where
  | incomplete
  | failed
  | complete (data : Bytes)
  deriving Repr, DecidableEq

/-- What `readSizedField` makes of the bytes of a field so far: a size over
the limit fails as soon as the size is all there. -/
def field (limit : Nat) (got : Bytes) : Field :=
  if got.length < 8 then .incomplete
  else if limit < fromLE (got.take 8) then .failed
  else if got.length - 8 < fromLE (got.take 8) then .incomplete
  else .complete (got.drop 8)

/-- The end of `authenticatePeer`: what is done with a whole token. A client
that named another mechanism is told so (3). Otherwise the session has the
token; it may go on (2, and its token), up to `maxRounds` times, accept (1,
or 4 and its token), or refuse (0). -/
def onToken {σ : Type} (r : Reg σ) (s : St σ) (tok : Bytes) : St σ :=
  if r.names = true ∧ s.mech ≠ r.mech then
    { s with phase := .dropped, got := [], out := s.out ++ [.wrongMech] }
  else
    match r.step s.sess tok with
    | (.cont, reply, sess) =>
      if maxRounds ≤ s.rounds + 1 then
        { s with phase := .dropped, got := [], sess := sess, rounds := s.rounds + 1,
                 out := s.out ++ [.rejected] }
      else
        { s with phase := .token, got := [], sess := sess, rounds := s.rounds + 1,
                 out := s.out ++ [.cont reply] }
    | (.accept, reply, sess) =>
      { s with phase := .served, got := [], sess := sess,
               out := s.out ++ [if reply = [] then .accepted else .acceptedWith reply] }
    | (.reject, _, sess) =>
      { s with phase := .dropped, got := [], sess := sess, out := s.out ++ [.rejected] }

/-- What follows a read: the checks the C++ makes once a word or a field is
all there. -/
def settle {σ : Type} (r : Reg σ) (s : St σ) : St σ :=
  match s.phase with
  | .word =>
    if s.got.length < 4 then s
    else if r.auth = true then
      if fromLE s.got = r.version then
        { s with phase := if r.names = true then .name else .token, word := s.got, got := [] }
      else { s with phase := .dropped, word := s.got, got := [] }
    else if fromLE s.got = plainVersion then
      { s with phase := .served, word := s.got, got := [] }
    else { s with phase := .dropped, word := s.got, got := [] }
  | .name =>
    match field nameLimit s.got with
    | .incomplete => s
    | .failed => { s with phase := .dropped, got := [] }
    | .complete d => { s with phase := .token, mech := d, got := [] }
  | .token =>
    match field r.maxToken s.got with
    | .incomplete => s
    | .failed => { s with phase := .dropped, got := [] }
    | .complete tok => onToken r s tok
  | .served => s
  | .dropped => s

/-- The handshake is over, one way or the other. -/
def terminal {σ : Type} (s : St σ) : Bool :=
  match s.phase with
  | .word => false
  | .name => false
  | .token => false
  | .served => true
  | .dropped => true

/-! ## The handler -/

/-- How many bytes the next `recv` asks for: what is missing of the word or
of a field's size, and of a field's bytes no more than `pieceLimit` at a
time. -/
def fieldWant (got : Bytes) : Nat :=
  if got.length < 8 then 8 - got.length
  else min (fromLE (got.take 8) - (got.length - 8)) pieceLimit

@[inherit_doc fieldWant]
def want {σ : Type} (s : St σ) : Nat :=
  match s.phase with
  | .word => 4 - s.got.length
  | .name => fieldWant s.got
  | .token => fieldWant s.got
  | .served => 0
  | .dropped => 0

/-- One `recv` with `MSG_DONTWAIT`, and the checks after it. `inbox` is what
has arrived and not been read; the read takes as much of it as it asked
for, or all there is. -/
def recvStep {σ : Type} (r : Reg σ) (s : St σ) (inbox : Bytes) : St σ × Bytes :=
  (settle r { s with got := s.got ++ inbox.take (min (want s) inbox.length) },
   inbox.drop (min (want s) inbox.length))

/-- `readSizedField` for the field of phase `p`: a read for the size if it
is not all there, and then, if the field is still being read and its size is
there, one read for its bytes. -/
def readField {σ : Type} (r : Reg σ) (p : Phase) (s : St σ) (inbox : Bytes) : St σ × Bytes :=
  let a := if s.got.length < 8 then recvStep r s inbox else (s, inbox)
  if a.1.phase = p ∧ 8 ≤ a.1.got.length then recvStep r a.1 a.2 else a

/-- One call of `netREPLConnection` for a connection still in its
handshake: `readVersionWord`, and then `authenticatePeer`, which reads the
name if it has not been read and then one token. -/
def call {σ : Type} (r : Reg σ) (s : St σ) (inbox : Bytes) : St σ × Bytes :=
  let a := if s.phase = .word then recvStep r s inbox else (s, inbox)
  let b := if a.1.phase = .name then readField r .name a.1 a.2 else a
  if b.1.phase = .token then readField r .token b.1 b.2 else b

/-- The event loop is level triggered: it calls the handler again while
there is something to read and the handshake is not over. -/
def drain {σ : Type} (r : Reg σ) : Nat → St σ → Bytes → St σ × Bytes
  | 0, s, inbox => (s, inbox)
  | n + 1, s, inbox =>
    if terminal s = true ∨ inbox = [] then (s, inbox)
    else drain r n (call r s inbox).1 (call r s inbox).2

/-- A packet arrives: it joins what was not read, and the handler is called
until it has read it all or the handshake is over. -/
def feed {σ : Type} (r : Reg σ) (c : St σ × Bytes) (packet : Bytes) : St σ × Bytes :=
  drain r (c.2 ++ packet).length c.1 (c.2 ++ packet)

/-! ## The plain reader -/

/-- A byte arrives. -/
def push {σ : Type} (s : St σ) (b : UInt8) : St σ := { s with got := s.got ++ [b] }

/-- The handshake a byte at a time: the state it ends in, and the bytes it
did not take. -/
def parse {σ : Type} (r : Reg σ) : St σ → Bytes → St σ × Bytes
  | s, [] => (s, [])
  | s, b :: bs => if terminal s = true then (s, b :: bs) else parse r (settle r (push s b)) bs

/-- The word or field being read is not all there: the state a connection
is in between reads. -/
def Inside {σ : Type} (r : Reg σ) (s : St σ) : Prop :=
  match s.phase with
  | .word => s.got.length < 4
  | .name => field nameLimit s.got = .incomplete
  | .token => field r.maxToken s.got = .incomplete
  | .served => True
  | .dropped => True

theorem field_nil (limit : Nat) : field limit [] = .incomplete := by
  simp [field]

theorem start_inside {σ : Type} (r : Reg σ) (s0 : σ) : Inside r (start s0) := by
  simp [Inside, start]

theorem onToken_inside {σ : Type} (r : Reg σ) (s : St σ) (tok : Bytes) :
    Inside r (onToken r s tok) := by
  unfold onToken
  split
  · simp [Inside]
  · split
    · split <;> simp [Inside, field_nil]
    · simp [Inside]
    · simp [Inside]

/-- After its checks a connection is between reads, or done. -/
theorem settle_inside {σ : Type} (r : Reg σ) (s : St σ) : Inside r (settle r s) := by
  unfold settle
  split
  · rename_i h
    split
    · simpa [Inside, h]
    · split
      · split
        · split <;> simp [Inside, field_nil]
        · simp [Inside]
      · split <;> simp [Inside]
  · rename_i h
    split
    · rename_i hf
      simpa [Inside, h] using hf
    · simp [Inside]
    · simp [Inside, field_nil]
  · rename_i h
    split
    · rename_i hf
      simpa [Inside, h] using hf
    · simp [Inside]
    · exact onToken_inside r s _
  · rename_i h
    simp [Inside, h]
  · rename_i h
    simp [Inside, h]

/-- The checks change nothing while the word or field is not all there. -/
theorem settle_of_inside {σ : Type} (r : Reg σ) (s : St σ) (h : Inside r s) : settle r s = s := by
  unfold settle
  unfold Inside at h
  split <;> rename_i hp <;> simp only [hp] at h
  · simp [h]
  · simp [h]
  · simp [h]
  · rfl
  · rfl

theorem fieldWant_pos (limit : Nat) (got : Bytes) (h : field limit got = .incomplete) :
    1 ≤ fieldWant got := by
  unfold fieldWant
  unfold field at h
  split
  · omega
  · rename_i hl
    rw [if_neg hl] at h
    split at h
    · cases h
    · split at h
      · simp only [pieceLimit]; omega
      · cases h

theorem field_push (limit : Nat) (got : Bytes) (b : UInt8) (h : field limit got = .incomplete)
    (hw : 2 ≤ fieldWant got) :
    field limit (got ++ [b]) = .incomplete ∧ fieldWant got - 1 ≤ fieldWant (got ++ [b]) := by
  unfold fieldWant at hw ⊢
  unfold field at h ⊢
  by_cases hl : got.length < 8
  · rw [if_pos hl] at hw
    simp only [List.length_append, List.length_singleton]
    rw [if_pos hl]
    constructor
    · rw [if_pos (by omega)]
    · rw [if_pos (by omega)]; omega
  · rw [if_neg hl] at hw h
    have ht : (got ++ [b]).take 8 = got.take 8 := List.take_append_of_le_length (by omega)
    simp only [List.length_append, List.length_singleton, ht]
    rw [if_neg hl]
    simp only [pieceLimit] at hw ⊢
    split at h
    · cases h
    · rename_i hlim
      constructor
      · rw [if_neg (by omega), if_neg hlim, if_pos (by omega)]
      · rw [if_neg (by omega)]; omega

/-- While the handshake is not over, the next read asks for something. -/
theorem want_pos {σ : Type} (r : Reg σ) (s : St σ) (h : Inside r s) (ht : terminal s = false) :
    1 ≤ want s := by
  cases hq : s.phase <;> simp only [Inside, want, terminal, hq] at h ht ⊢
  · omega
  · exact fieldWant_pos _ _ h
  · exact fieldWant_pos _ _ h
  · cases ht
  · cases ht

/-- A byte that is not the last one asked for leaves the connection between
reads, asking for what it asked for but that byte. -/
theorem inside_push {σ : Type} (r : Reg σ) (s : St σ) (b : UInt8) (h : Inside r s)
    (hw : 2 ≤ want s) :
    Inside r (push s b) ∧ want s - 1 ≤ want (push s b) ∧ terminal (push s b) = terminal s := by
  refine ⟨?_, ?_, rfl⟩
  · cases hq : s.phase <;> simp only [Inside, want, push, hq] at h hw ⊢
    · simp only [List.length_append, List.length_singleton]; omega
    · exact (field_push _ _ b h hw).1
    · exact (field_push _ _ b h hw).1
  · cases hq : s.phase <;> simp only [Inside, want, push, hq] at h hw ⊢
    · simp only [List.length_append, List.length_singleton]; omega
    · exact (field_push _ _ b h hw).2
    · exact (field_push _ _ b h hw).2
    · omega
    · omega

theorem parse_terminal {σ : Type} (r : Reg σ) (s : St σ) (bs : Bytes) (h : terminal s = true) :
    parse r s bs = (s, bs) := by
  cases bs with
  | nil => rfl
  | cons b bs => simp [parse, h]

/-- **Bytes read together are bytes read one at a time**: a read of no more
than was asked for, and the checks after it, is what the plain reader makes
of the same bytes. -/
theorem parse_pushes {σ : Type} (r : Reg σ) (p : Bytes) :
    ∀ (s : St σ) (rest : Bytes), Inside r s → terminal s = false → p.length ≤ want s →
      parse r s (p ++ rest) = parse r (settle r { s with got := s.got ++ p }) rest := by
  induction p with
  | nil =>
    intro s rest h _ _
    have e : ({ s with got := s.got ++ [] } : St σ) = s := by simp
    rw [e, settle_of_inside r s h]
    rfl
  | cons b p ih =>
    intro s rest h ht hl
    have e0 : parse r s (b :: p ++ rest) = parse r (settle r (push s b)) (p ++ rest) := by
      simp [parse, ht]
    rw [e0]
    cases p with
    | nil => rfl
    | cons c p =>
      have hw : 2 ≤ want s := by simp only [List.length_cons] at hl; omega
      obtain ⟨hi, hw', ht'⟩ := inside_push r s b h hw
      rw [settle_of_inside r _ hi]
      have := ih (push s b) rest hi (by rw [ht', ht])
        (by simp only [List.length_cons] at hl ⊢; omega)
      rw [this]
      simp [push]

/-- What a step of the handler does to the connection: it is where the plain
reader would be, between reads or done, and the inbox is no longer. -/
structure Adv {σ : Type} (r : Reg σ) (s : St σ) (inbox : Bytes) (c : St σ × Bytes) : Prop where
  same : parse r s inbox = parse r c.1 c.2
  inside : Inside r c.1
  le : c.2.length ≤ inbox.length

theorem Adv.refl {σ : Type} (r : Reg σ) (s : St σ) (inbox : Bytes) (h : Inside r s) :
    Adv r s inbox (s, inbox) := ⟨rfl, h, Nat.le_refl _⟩

theorem Adv.trans {σ : Type} {r : Reg σ} {s : St σ} {inbox : Bytes} {c d : St σ × Bytes}
    (h1 : Adv r s inbox c) (h2 : Adv r c.1 c.2 d) : Adv r s inbox d :=
  ⟨h1.same.trans h2.same, h2.inside, Nat.le_trans h2.le h1.le⟩

theorem recvStep_adv {σ : Type} (r : Reg σ) (s : St σ) (inbox : Bytes) (h : Inside r s)
    (ht : terminal s = false) :
    Adv r s inbox (recvStep r s inbox) ∧
      (inbox ≠ [] → (recvStep r s inbox).2.length < inbox.length) := by
  have hw := want_pos r s h ht
  refine ⟨⟨?_, settle_inside r _, ?_⟩, ?_⟩
  · have := parse_pushes r (inbox.take (min (want s) inbox.length)) s
      (inbox.drop (min (want s) inbox.length)) h ht
      (by simp only [List.length_take]; omega)
    rw [List.take_append_drop] at this
    exact this
  · simp only [recvStep, List.length_drop]; omega
  · intro hne
    have : 0 < inbox.length := List.length_pos_iff.mpr hne
    simp only [recvStep, List.length_drop]; omega

theorem terminal_of_phase {σ : Type} (s : St σ) (p : Phase) (h : s.phase = p)
    (hp : p = .word ∨ p = .name ∨ p = .token) : terminal s = false := by
  unfold terminal
  rcases hp with hp | hp | hp <;> simp [h, hp]

theorem readField_adv {σ : Type} (r : Reg σ) (p : Phase) (s : St σ) (inbox : Bytes)
    (h : Inside r s) (hp : s.phase = p) (hpp : p = .name ∨ p = .token) :
    Adv r s inbox (readField r p s inbox) ∧
      (inbox ≠ [] → (readField r p s inbox).2.length < inbox.length) := by
  have ht : terminal s = false := terminal_of_phase s p hp (Or.inr hpp)
  unfold readField
  by_cases hl : s.got.length < 8
  · simp only [hl, if_true]
    obtain ⟨a1, a2⟩ := recvStep_adv r s inbox h ht
    split
    · rename_i hc
      have ht1 : terminal (recvStep r s inbox).1 = false :=
        terminal_of_phase _ p hc.1 (Or.inr hpp)
      obtain ⟨b1, _⟩ := recvStep_adv r _ (recvStep r s inbox).2 a1.inside ht1
      exact ⟨a1.trans b1, fun hne => Nat.lt_of_le_of_lt b1.le (a2 hne)⟩
    · exact ⟨a1, a2⟩
  · simp only [hl, if_false]
    rw [if_pos ⟨hp, by omega⟩]
    exact recvStep_adv r s inbox h ht

/-- **A call of the handler is some steps of the plain reader**, and takes
at least a byte where there is one. -/
theorem call_adv {σ : Type} (r : Reg σ) (s : St σ) (inbox : Bytes) (h : Inside r s)
    (ht : terminal s = false) :
    Adv r s inbox (call r s inbox) ∧ (inbox ≠ [] → (call r s inbox).2.length < inbox.length) := by
  -- the three parts of a call, each of which is some steps or none
  have part3 : ∀ (b : St σ × Bytes), Inside r b.1 →
      Adv r b.1 b.2 (if b.1.phase = .token then readField r .token b.1 b.2 else b) ∧
      (b.1.phase = .token → b.2 ≠ [] →
        (if b.1.phase = .token then readField r .token b.1 b.2 else b).2.length < b.2.length) := by
    intro b hb
    by_cases hq : b.1.phase = .token
    · rw [if_pos hq]
      obtain ⟨x, y⟩ := readField_adv r .token b.1 b.2 hb hq (Or.inr rfl)
      exact ⟨x, fun _ => y⟩
    · rw [if_neg hq]
      exact ⟨Adv.refl r _ _ hb, fun hc => (hq hc).elim⟩
  have part2 : ∀ (a : St σ × Bytes), Inside r a.1 →
      Adv r a.1 a.2 (if a.1.phase = .name then readField r .name a.1 a.2 else a) ∧
      (a.1.phase = .name → a.2 ≠ [] →
        (if a.1.phase = .name then readField r .name a.1 a.2 else a).2.length < a.2.length) := by
    intro a ha
    by_cases hq : a.1.phase = .name
    · rw [if_pos hq]
      obtain ⟨x, y⟩ := readField_adv r .name a.1 a.2 ha hq (Or.inl rfl)
      exact ⟨x, fun _ => y⟩
    · rw [if_neg hq]
      exact ⟨Adv.refl r _ _ ha, fun hc => (hq hc).elim⟩
  unfold call
  by_cases hw : s.phase = .word
  · simp only [hw, if_true]
    obtain ⟨a1, a2⟩ := recvStep_adv r s inbox h ht
    obtain ⟨b1, _⟩ := part2 (recvStep r s inbox) a1.inside
    obtain ⟨c1, _⟩ := part3 _ b1.inside
    exact ⟨a1.trans (b1.trans c1),
      fun hne => Nat.lt_of_le_of_lt (Nat.le_trans c1.le b1.le) (a2 hne)⟩
  · simp only [hw, if_false]
    obtain ⟨b1, b2⟩ := part2 (s, inbox) h
    obtain ⟨c1, c2⟩ := part3 _ b1.inside
    refine ⟨b1.trans c1, fun hne => ?_⟩
    by_cases hn : s.phase = .name
    · exact Nat.lt_of_le_of_lt c1.le (b2 hn hne)
    · have hk : s.phase = .token := by
        unfold terminal at ht
        cases hq : s.phase <;> simp_all
      have e : (if (s, inbox).1.phase = .name then readField r .name (s, inbox).1 (s, inbox).2
          else (s, inbox)) = (s, inbox) := by simp [hn]
      rw [e] at c2 ⊢
      exact c2 hk hne

/-- **The handler is the plain reader.** Called until it has read all there
is or the handshake is over, it leaves the connection where reading the same
bytes one at a time does, with the same bytes not read. -/
theorem drain_eq_parse {σ : Type} (r : Reg σ) :
    ∀ (n : Nat) (s : St σ) (inbox : Bytes), Inside r s → inbox.length ≤ n →
      drain r n s inbox = parse r s inbox := by
  intro n
  induction n with
  | zero =>
    intro s inbox _ hl
    have : inbox = [] := List.length_eq_zero_iff.mp (by omega)
    subst this
    rfl
  | succ n ih =>
    intro s inbox h hl
    unfold drain
    by_cases ht : terminal s = true
    · simp only [ht, true_or, if_true]
      exact (parse_terminal r s inbox ht).symm
    · by_cases he : inbox = []
      · subst he
        simp [parse]
      · have ht' : terminal s = false := by simpa using ht
        rw [if_neg (by simp [ht', he])]
        obtain ⟨a1, a2⟩ := call_adv r s inbox h ht'
        rw [ih _ _ a1.inside (by have := a2 he; omega)]
        exact a1.same.symm

theorem parse_inside {σ : Type} (r : Reg σ) (bs : Bytes) :
    ∀ (s : St σ), Inside r s → Inside r (parse r s bs).1 := by
  induction bs with
  | nil => intro s h; exact h
  | cons b bs ih =>
    intro s h
    unfold parse
    split
    · exact h
    · exact ih _ (settle_inside r _)

/-- Reading some bytes and then more is reading them all. -/
theorem parse_append {σ : Type} (r : Reg σ) (a : Bytes) :
    ∀ (s : St σ) (b : Bytes),
      parse r s (a ++ b) = parse r (parse r s a).1 ((parse r s a).2 ++ b) := by
  induction a with
  | nil => intro s b; rfl
  | cons x a ih =>
    intro s b
    by_cases ht : terminal s = true
    · rw [parse_terminal r s _ ht, parse_terminal r s _ ht]
      exact (parse_terminal r s _ ht).symm
    · have e1 : parse r s (x :: a ++ b) = parse r (settle r (push s x)) (a ++ b) := by
        simp [parse, ht]
      have e2 : parse r s (x :: a) = parse r (settle r (push s x)) a := by
        simp [parse, ht]
      rw [e1, e2]
      exact ih _ b

/-- **However the peer's bytes are cut into packets, the handshake is the
one the bytes make.** A connection fed packets one after another, each read
by as many calls of the handler as it takes, ends in the state, with the
answers sent and the bytes left, that the plain reader gives for the packets
put end to end. -/
theorem feed_packets {σ : Type} (r : Reg σ) (packets : List Bytes) :
    ∀ (s : St σ) (c : St σ × Bytes) (sofar : Bytes), Inside r s → c = parse r s sofar →
      packets.foldl (feed r) c = parse r s (sofar ++ packets.flatten) := by
  induction packets with
  | nil =>
    intro s c sofar _ hc
    simp [hc]
  | cons p ps ih =>
    intro s c sofar h hc
    simp only [List.foldl_cons, List.flatten_cons]
    rw [← List.append_assoc]
    apply ih s _ _ h
    unfold feed
    rw [drain_eq_parse r _ _ _ (by rw [hc]; exact parse_inside r _ _ h) (Nat.le_refl _)]
    rw [hc]
    exact (parse_append r sofar s p).symm

/-- The same, from a connection as it is accepted. -/
theorem feed_start {σ : Type} (r : Reg σ) (s0 : σ) (packets : List Bytes) :
    packets.foldl (feed r) (start s0, []) = parse r (start s0) packets.flatten := by
  have := feed_packets r packets (start s0) (start s0, []) [] (start_inside r s0) rfl
  simpa using this

/-! ## What gets a connection served -/

/-- **A connection is served for one of two reasons.** Where the checks
after a read end the handshake with the connection served, the listener has
no authenticator and the word is the plain one; or it has one, the read
finished a token, the client named the listener's mechanism if it named
one, and the session said `accept` of that token. -/
theorem settle_served {σ : Type} (r : Reg σ) (s : St σ) (hs : s.phase ≠ .served)
    (h : (settle r s).phase = .served) :
    (r.auth = false ∧ s.phase = .word ∧ fromLE s.got = plainVersion) ∨
    (s.phase = .token ∧ ∃ tok, field r.maxToken s.got = .complete tok ∧
      (r.names = true → s.mech = r.mech) ∧ (r.step s.sess tok).1 = .accept) := by
  unfold settle at h
  split at h <;> rename_i hp
  · split at h
    · simp [hp] at h
    · split at h
      · split at h
        · split at h <;> simp at h
        · simp at h
      · rename_i ha
        split at h
        · rename_i hv
          exact Or.inl ⟨by simpa using ha, hp, hv⟩
        · simp at h
  · split at h
    · simp [hp] at h
    · simp at h
    · simp at h
  · split at h
    · simp [hp] at h
    · simp at h
    · rename_i tok hf
      refine Or.inr ⟨hp, tok, hf, ?_⟩
      unfold onToken at h
      split at h
      · simp at h
      · rename_i hm
        split at h
        · split at h <;> simp at h
        · rename_i heq
          refine ⟨fun hn => ?_, by rw [heq]⟩
          exact Classical.byContradiction fun hne => hm ⟨hn, hne⟩
        · simp at h
  · exact (hs hp).elim
  · simp [hp] at h

/-- What holds of every connection, however far its handshake has got. A
name or a token is read only by a listener with an authenticator, and after
the word it requires; a connection is served only after the word its
listener requires; and a session is never given a token past `maxRounds`. -/
def Sound {σ : Type} (r : Reg σ) (s : St σ) : Prop :=
  ((s.phase = .name ∨ s.phase = .token) → r.auth = true ∧ fromLE s.word = r.version) ∧
  (s.phase = .served → fromLE s.word = (if r.auth = true then r.version else plainVersion)) ∧
  (terminal s = false → s.rounds < maxRounds) ∧
  s.rounds ≤ maxRounds

theorem start_sound {σ : Type} (r : Reg σ) (s0 : σ) : Sound r (start s0) := by
  simp [Sound, start, maxRounds, terminal]

theorem settle_sound {σ : Type} (r : Reg σ) (s : St σ) (b : UInt8) (h : Sound r s)
    (ht : terminal s = false) : Sound r (settle r (push s b)) := by
  obtain ⟨h1, h2, h3, h4⟩ := h
  have h3 := h3 ht
  unfold settle
  simp only [push]
  split <;> rename_i hp
  · split
    · exact ⟨by simp [hp], by simp [hp], fun _ => h3, h4⟩
    · split
      · rename_i ha
        split
        · rename_i hv
          refine ⟨fun _ => ⟨ha, hv⟩, ?_, fun _ => h3, h4⟩
          intro hc
          split at hc <;> simp at hc
        · exact ⟨by simp, by simp, by simp [terminal], h4⟩
      · rename_i ha
        split
        · rename_i hv
          exact ⟨by simp, fun _ => by simp [ha, hv], by simp [terminal], h4⟩
        · exact ⟨by simp, by simp, by simp [terminal], h4⟩
  · have hn := h1 (Or.inl hp)
    split
    · exact ⟨fun _ => hn, by simp [hp], fun _ => h3, h4⟩
    · exact ⟨by simp, by simp, by simp [terminal], h4⟩
    · exact ⟨fun _ => hn, by simp, fun _ => h3, h4⟩
  · have hn := h1 (Or.inr hp)
    split
    · exact ⟨fun _ => hn, by simp [hp], fun _ => h3, h4⟩
    · exact ⟨by simp, by simp, by simp [terminal], h4⟩
    · unfold onToken
      split
      · exact ⟨by simp, by simp, by simp [terminal], h4⟩
      · split
        · split
          · rename_i hr
            exact ⟨by simp, by simp, by simp [terminal], by dsimp only at hr ⊢; omega⟩
          · rename_i hr
            exact ⟨fun _ => hn, by simp, fun _ => by dsimp only at hr ⊢; omega, by dsimp only at hr ⊢; omega⟩
        · refine ⟨by simp, fun _ => ?_, by simp [terminal], h4⟩
          simp [hn.1, hn.2]
        · exact ⟨by simp, by simp, by simp [terminal], h4⟩
  · simp [terminal, hp] at ht
  · simp [terminal, hp] at ht

/-- **Every connection is sound**, whatever bytes it was sent. -/
theorem parse_sound {σ : Type} (r : Reg σ) (bs : Bytes) :
    ∀ (s : St σ), Sound r s → Sound r (parse r s bs).1 := by
  induction bs with
  | nil => intro s h; exact h
  | cons b bs ih =>
    intro s h
    unfold parse
    split
    · exact h
    · rename_i ht
      exact ih _ (settle_sound r s b h (by simpa using ht))

/-- **No connection is served that did not open with the listener's word**,
and a listener with an authenticator has had its session accept. -/
theorem served_word {σ : Type} (r : Reg σ) (s0 : σ) (bs : Bytes)
    (h : (parse r (start s0) bs).1.phase = .served) :
    fromLE (parse r (start s0) bs).1.word = (if r.auth = true then r.version else plainVersion) :=
  (parse_sound r bs _ (start_sound r s0)).2.1 h

/-- **A session is given no more than `maxRounds` tokens.** -/
theorem rounds_le {σ : Type} (r : Reg σ) (s0 : σ) (bs : Bytes) :
    (parse r (start s0) bs).1.rounds ≤ maxRounds :=
  (parse_sound r bs _ (start_sound r s0)).2.2.2

/-- **The bytes after the handshake are not touched**: once a connection is
served or dropped, what arrives is left as it came. -/
theorem parse_rest {σ : Type} (r : Reg σ) (s : St σ) (a b : Bytes)
    (h : terminal (parse r s a).1 = true) :
    parse r s (a ++ b) = ((parse r s a).1, (parse r s a).2 ++ b) := by
  rw [parse_append, parse_terminal r _ _ h]

/-- The handshake goes on only while it has taken every byte. -/
theorem parse_takes_all {σ : Type} (r : Reg σ) (bs : Bytes) :
    ∀ (s : St σ), terminal (parse r s bs).1 = false → (parse r s bs).2 = [] := by
  induction bs with
  | nil => intro s _; rfl
  | cons b bs ih =>
    intro s h
    unfold parse at h ⊢
    split
    · rename_i ht
      simp [ht] at h
    · rename_i ht
      simp only [ht] at h
      exact ih _ h

/-! ## The room a field is given -/

/-- The size `readSizedField` makes its buffer before a read of a field's
bytes (`upTo`). -/
def room (got : Bytes) : Nat :=
  (got.length - 8) + min (fromLE (got.take 8) - (got.length - 8)) pieceLimit

/-- **Room is made for bytes as they arrive, not for the size announced**:
never more than the limit, and never more than `pieceLimit` past what has
come. A peer that announces a large field and sends none of it has
`pieceLimit` bytes held for it. -/
theorem room_le (limit : Nat) (got : Bytes) (h : field limit got = .incomplete)
    (hl : 8 ≤ got.length) :
    room got ≤ limit ∧ room got ≤ got.length - 8 + pieceLimit := by
  unfold field at h
  rw [if_neg (by omega)] at h
  split at h
  · cases h
  · split at h
    · unfold room; omega
    · cases h

/-! ## The comparison of a shared secret -/

/-- `sharedSecretsMatch`: the sizes are compared, and every byte of the
secret with the byte of the token in its place, or with zero where the token
has ended; the differences are gathered and looked at once at the end, so
that how long it takes does not say where the first one is. -/
def secretsMatch (actual expected : Bytes) : Bool :=
  (List.range expected.length).foldl
    (fun d i => d || ((actual[i]?).getD 0 != (expected[i]?).getD 0))
    (actual.length != expected.length) == false

theorem foldl_or_false (f : Nat → Bool) (l : List Nat) :
    ∀ (d : Bool), l.foldl (fun d i => d || f i) d = false ↔ d = false ∧ ∀ i ∈ l, f i = false := by
  induction l with
  | nil => intro d; simp
  | cons x l ih =>
    intro d
    simp only [List.foldl_cons, ih, Bool.or_eq_false_iff, List.mem_cons]
    constructor
    · rintro ⟨⟨a, b⟩, c⟩
      exact ⟨a, fun i hi => hi.elim (fun e => e ▸ b) (c i)⟩
    · rintro ⟨a, c⟩
      exact ⟨⟨a, c x (Or.inl rfl)⟩, fun i hi => c i (Or.inr hi)⟩

/-- **A token matches the secret exactly when it is the secret.** -/
theorem secretsMatch_iff (actual expected : Bytes) :
    secretsMatch actual expected = true ↔ actual = expected := by
  unfold secretsMatch
  rw [beq_iff_eq, foldl_or_false]
  constructor
  · rintro ⟨hl, hb⟩
    have hl : actual.length = expected.length := by simpa using hl
    apply List.ext_getElem hl
    intro i h1 h2
    have := hb i (List.mem_range.mpr h2)
    simpa [List.getElem?_eq_getElem h1, List.getElem?_eq_getElem h2] using this
  · intro h
    subst h
    simp

/-! ## The client's half

`authenticateSessionImpl` in `include/hobbes/netauth.H`. The client sends
the word, the mechanism's name if its kind of session names one, and its
first token, and reads an answer; while the answer is "continue" it sends
another token, up to `maxRounds` of them. -/

/-- What holds of the answers a listener has sent: one that says the peer
is authenticated is sent only to a connection that is then served, and a
connection whose handshake is not over has been sent nothing but
"continue". -/
def Answers {σ : Type} (s : St σ) : Prop :=
  (∀ x ∈ s.out, x.accepts = true → s.phase = .served) ∧
  (terminal s = false → ∀ x ∈ s.out, ∃ t, x = .cont t)

theorem start_answers {σ : Type} (s0 : σ) : Answers (start s0) := by
  simp [Answers, start]

theorem answers_same {σ : Type} (s s' : St σ) (ho : s'.out = s.out)
    (hc : ∀ x ∈ s.out, ∃ t, x = .cont t) : Answers s' := by
  refine ⟨fun x hx ha => ?_, fun _ => by rw [ho]; exact hc⟩
  rw [ho] at hx
  obtain ⟨t, rfl⟩ := hc x hx
  cases ha

theorem answers_add {σ : Type} (s s' : St σ) (y : Reply) (ho : s'.out = s.out ++ [y])
    (hc : ∀ x ∈ s.out, ∃ t, x = .cont t) (h1 : y.accepts = true → s'.phase = .served)
    (h2 : terminal s' = false → ∃ t, y = .cont t) : Answers s' := by
  refine ⟨fun x hx ha => ?_, fun ht x hx => ?_⟩
  · rw [ho] at hx
    rcases List.mem_append.mp hx with hx | hx
    · obtain ⟨t, rfl⟩ := hc x hx
      cases ha
    · have := List.mem_singleton.mp hx
      subst this
      exact h1 ha
  · rw [ho] at hx
    rcases List.mem_append.mp hx with hx | hx
    · exact hc x hx
    · have := List.mem_singleton.mp hx
      subst this
      exact h2 ht

theorem settle_answers {σ : Type} (r : Reg σ) (s : St σ) (b : UInt8) (h : Answers s)
    (ht : terminal s = false) : Answers (settle r (push s b)) := by
  have hc := h.2 ht
  unfold settle
  simp only [push]
  split
  · split
    · exact answers_same s _ rfl hc
    · split
      · split <;> exact answers_same s _ rfl hc
      · split <;> exact answers_same s _ rfl hc
  · split <;> exact answers_same s _ rfl hc
  · split
    · exact answers_same s _ rfl hc
    · exact answers_same s _ rfl hc
    · unfold onToken
      split
      · exact answers_add s _ _ rfl hc (by simp [Reply.accepts]) (by simp [terminal])
      · split
        · split
          · exact answers_add s _ _ rfl hc (by simp [Reply.accepts]) (by simp [terminal])
          · exact answers_add s _ _ rfl hc (by simp [Reply.accepts]) (fun _ => ⟨_, rfl⟩)
        · exact answers_add s _ _ rfl hc (fun _ => rfl) (by simp [terminal])
        · exact answers_add s _ _ rfl hc (by simp [Reply.accepts]) (by simp [terminal])
  · exact answers_same s _ rfl hc
  · exact answers_same s _ rfl hc

theorem parse_answers {σ : Type} (r : Reg σ) (bs : Bytes) :
    ∀ (s : St σ), Answers s → Answers (parse r s bs).1 := by
  induction bs with
  | nil => intro s h; exact h
  | cons b bs ih =>
    intro s h
    unfold parse
    split
    · exact h
    · rename_i ht
      exact ih _ (settle_answers r s b h (by simpa using ht))

/-- A client's authenticator (`NetREPLClientAuthenticator`) and its session:
`next` is the token to send, given the server's last. -/
structure Client (τ : Type) where
  version : Nat
  names : Bool
  mech : Bytes
  maxToken : Nat
  next : τ → Bytes → Bytes × τ

/-- What the client makes of the bytes it has from the server. -/
inductive Read where
  /-- the bytes of an answer are not all there, and the connection is closed -/
  | hungUp
  /-- the server's token is larger than this client reads -/
  | tooLarge
  | reply (status : UInt8) (tok : Bytes) (rest : Bytes)
  deriving Repr, DecidableEq

/-- The client's reads of one answer: a status, and after 2 or 4 a size,
which is compared with the client's limit before room is made, and the
token. -/
def readReply (maxToken : Nat) : Bytes → Read
  | [] => .hungUp
  | st :: bs =>
    if st = 2 ∨ st = 4 then
      if bs.length < 8 then .hungUp
      else if maxToken < fromLE (bs.take 8) then .tooLarge
      else if bs.length - 8 < fromLE (bs.take 8) then .hungUp
      else .reply st ((bs.drop 8).take (fromLE (bs.take 8))) ((bs.drop 8).drop (fromLE (bs.take 8)))
    else .reply st [] bs

/-- **The client reads the answer that was sent**, or finds its token too
large: it does not read one answer as another, nor part of the next. -/
theorem readReply_wire (maxToken : Nat) (x : Reply) (rest : Bytes)
    (h64 : x.tok.length < 256 ^ 8) :
    readReply maxToken (x.wire ++ rest) =
      if maxToken < x.tok.length then .tooLarge else .reply x.status x.tok rest := by
  have hs : ∀ (st : UInt8) (t : Bytes), t.length < 256 ^ 8 → (st = 2 ∨ st = 4) →
      readReply maxToken (st :: sized t ++ rest) =
        if maxToken < t.length then .tooLarge else .reply st t rest := by
    intro st t ht hst
    have e8 : (sized t ++ rest).take 8 = toLE 8 t.length := by
      simp [sized]
    have ed : (sized t ++ rest).drop 8 = t ++ rest := by
      simp [sized]
    simp only [readReply, List.cons_append, hst, if_true, e8, ed,
      TypeCodec.fromLE_toLE 8 _ ht]
    rw [if_neg (by simp [sized])]
    split
    · rfl
    · rw [if_neg (by simp [sized])]
      simp
  cases x with
  | rejected => simp [Reply.wire, Reply.tok, Reply.status, readReply]
  | accepted => simp [Reply.wire, Reply.tok, Reply.status, readReply]
  | wrongMech => simp [Reply.wire, Reply.tok, Reply.status, readReply]
  | cont t => exact hs 2 t h64 (Or.inl rfl)
  | acceptedWith t => exact hs 4 t h64 (Or.inr rfl)

/-- The status the client reads is the status of the answer sent. -/
theorem readReply_status (maxToken : Nat) (x : Reply) (rest : Bytes) (st : UInt8)
    (tk rest' : Bytes) (h : readReply maxToken (x.wire ++ rest) = .reply st tk rest') :
    st = x.status := by
  have fin : ∀ (c : UInt8) (A B : Bytes) (p q : Prop) [Decidable p] [Decidable q],
      (if p then Read.tooLarge else if q then Read.hungUp else Read.reply c A B) =
        Read.reply st tk rest' → st = c := by
    intro c A B p q _ _ h
    split at h
    · cases h
    · split at h
      · cases h
      · injection h with h1
        exact h1.symm
  cases x <;> simp only [Reply.wire, List.cons_append, List.nil_append, readReply] at h <;>
    (repeat (split at h)) <;>
    first
      | (simp_all [Reply.status]; done)
      | exact fin _ _ _ _ _ h

/-- How the handshake ends for the client: it returns, with the server's
last token, or it throws. -/
inductive End where
  | accepted (final : Bytes)
  | refused
  deriving Repr, DecidableEq

/-- A client and a listener, with nothing between them but the connection.
Each round the client sends a token (after `pre`, the word and the name,
the first time), the listener reads what was sent, and the client reads
the next answer of those the listener has sent it; `k` is how many it has
read. It gives how the client ends and where the listener is then. -/
def exchange {σ τ : Type} (r : Reg σ) (c : Client τ) :
    Nat → St σ → τ → Bytes → Nat → Bytes → End × St σ
  | 0, s, _, _, _, _ => (.refused, s)
  | n + 1, s, t, pre, k, stok =>
    match readReply c.maxToken
        (wire ((parse r s (pre ++ sized (c.next t stok).1)).1.out.drop k)) with
    | .reply st tk _ =>
      if st = 1 ∨ st = 4 then (.accepted tk, (parse r s (pre ++ sized (c.next t stok).1)).1)
      else if st = 2 then
        exchange r c n (parse r s (pre ++ sized (c.next t stok).1)).1 (c.next t stok).2 [] (k + 1) tk
      else (.refused, (parse r s (pre ++ sized (c.next t stok).1)).1)
    | _ => (.refused, (parse r s (pre ++ sized (c.next t stok).1)).1)

/-- What a client sends before its first token. -/
def Client.opening {τ : Type} (c : Client τ) : Bytes :=
  toLE 4 c.version ++ (if c.names = true then sized c.mech else [])

/-- **A client that takes itself to be authenticated is being served.**
Whatever the two authenticators are and however they are set up, the
client's handshake does not end well with the listener's ended otherwise or
still going on: the two sides do not disagree about a session the client
goes on to use. -/
theorem exchange_accepted {σ τ : Type} (r : Reg σ) (c : Client τ) :
    ∀ (n : Nat) (s : St σ) (t : τ) (pre : Bytes) (k : Nat) (stok tk : Bytes), Answers s →
      (exchange r c n s t pre k stok).1 = .accepted tk →
      (exchange r c n s t pre k stok).2.phase = .served := by
  intro n
  induction n with
  | zero => intro s t pre k stok tk _ h; simp [exchange] at h
  | succ n ih =>
    intro s t pre k stok tk hs h
    have ha := parse_answers r (pre ++ sized (c.next t stok).1) s hs
    unfold exchange at h ⊢
    split at h <;> rename_i hr
    · rename_i st tk' rest'
      split at h
      · rename_i hst
        rw [if_pos hst]
        -- the answer read is one the listener sent, and it accepts
        cases hd : (parse r s (pre ++ sized (c.next t stok).1)).1.out.drop k with
        | nil => rw [hd] at hr; simp [wire, readReply] at hr
        | cons x xs =>
          rw [hd] at hr
          have hx : x ∈ (parse r s (pre ++ sized (c.next t stok).1)).1.out :=
            List.mem_of_mem_drop (by rw [hd]; exact List.mem_cons_self)
          have e := readReply_status c.maxToken x (wire xs) st tk' rest'
            (by simpa [wire] using hr)
          apply ha.1 x hx
          cases x <;> simp_all [Reply.status, Reply.accepts]
      · rename_i hst
        rw [if_neg hst]
        split at h
        · rename_i h2
          rw [if_pos h2]
          exact ih _ _ _ _ _ tk ha h
        · simp at h
    · simp at h

/-! ## A client with the secret, and one without -/

theorem onToken_got {σ : Type} (r : Reg σ) (s : St σ) (g tok : Bytes) :
    onToken r { s with got := g } tok = onToken r s tok := by
  rfl

theorem field_sized (limit : Nat) (tok : Bytes) (hl : tok.length ≤ limit)
    (h64 : tok.length < 256 ^ 8) : field limit (toLE 8 tok.length ++ tok) = .complete tok := by
  have ht8 : (toLE 8 tok.length ++ tok).take 8 = toLE 8 tok.length := by simp
  have hd8 : (toLE 8 tok.length ++ tok).drop 8 = tok := by simp
  simp only [field, List.length_append, TypeCodec.toLE_length, ht8, hd8]
  rw [TypeCodec.fromLE_toLE 8 _ h64, if_neg (by omega), if_neg (by omega), if_neg (by omega)]

theorem field_size_only (limit n : Nat) (hl : n ≤ limit) (h0 : 0 < n) (h64 : n < 256 ^ 8) :
    field limit (toLE 8 n) = .incomplete := by
  have ht8 : (toLE 8 n).take 8 = toLE 8 n := List.take_of_length_le (by simp)
  simp only [field, TypeCodec.toLE_length, ht8]
  rw [TypeCodec.fromLE_toLE 8 _ h64, if_neg (by omega), if_neg (by omega), if_pos (by omega)]

theorem settle_token {σ : Type} (r : Reg σ) (s : St σ) (g d : Bytes) (hp : s.phase = .token)
    (hf : field r.maxToken g = .complete d) : settle r { s with got := g } = onToken r s d := by
  have : settle r { s with got := g } = onToken r { s with got := g } d := by
    simp only [settle, hp, hf]
  rw [this]
  rfl

/-- A whole token, no longer than the listener takes, is read and acted
on. -/
theorem parse_token {σ : Type} (r : Reg σ) (s : St σ) (tok rest : Bytes) (hp : s.phase = .token)
    (hg : s.got = []) (hl : tok.length ≤ r.maxToken) (hpiece : tok.length ≤ pieceLimit) :
    parse r s (sized tok ++ rest) = parse r (onToken r s tok) rest := by
  have h64 : tok.length < 256 ^ 8 := by simp only [pieceLimit] at hpiece; omega
  have hin : Inside r s := by simp [Inside, hp, hg, field_nil]
  have ht : terminal s = false := by simp [terminal, hp]
  have e1 := parse_pushes r (toLE 8 tok.length) s (tok ++ rest) hin ht
    (by simp [want, hp, hg, fieldWant])
  have es : sized tok ++ rest = toLE 8 tok.length ++ (tok ++ rest) := by simp [sized]
  rw [es, e1, hg, List.nil_append]
  by_cases h0 : tok.length = 0
  · have : tok = [] := List.length_eq_zero_iff.mp h0
    subst this
    have hf := field_sized r.maxToken [] hl h64
    rw [List.append_nil] at hf
    rw [settle_token r s _ _ hp hf]
    rfl
  · have hf1 := field_size_only r.maxToken tok.length hl (by omega) h64
    have hin1 : Inside r ({ s with got := toLE 8 tok.length } : St σ) := by
      simp only [Inside, hp]
      exact hf1
    rw [settle_of_inside r _ hin1]
    have e2 := parse_pushes r tok ({ s with got := toLE 8 tok.length } : St σ) rest hin1
      (by simp [terminal, hp])
      (by
        have ht8 : (toLE 8 tok.length).take 8 = toLE 8 tok.length :=
          List.take_of_length_le (by simp)
        simp only [want, hp, fieldWant, TypeCodec.toLE_length, Nat.lt_irrefl, if_false, ht8]
        rw [TypeCodec.fromLE_toLE 8 _ h64]
        omega)
    rw [e2]
    exact congrArg (fun x => parse r x rest)
      (settle_token r s _ tok hp (field_sized r.maxToken tok hl h64))

/-- A listener with a shared secret (`SharedSecretAuthenticator`): a token
is accepted if it is the secret and refused if it is not. -/
def secretReg (version : Nat) (secret : Bytes) : Reg Unit :=
  { auth := true, version := version, names := false, mech := [], maxToken := 4096,
    step := fun _ tok => (if secretsMatch tok secret = true then .accept else .reject, [], ()) }

/-- A client with a shared secret (`NetREPLSharedSecret`): its token is the
secret. -/
def secretClient (version : Nat) (secret : Bytes) : Client Unit :=
  { version := version, names := false, mech := [], maxToken := 65536,
    next := fun _ _ => (secret, ()) }

theorem secret_round (v : Nat) (hv : v < 256 ^ 4) (mine theirs : Bytes) (hl : mine.length ≤ 4096)
    (n : Nat) :
    exchange (secretReg v theirs) (secretClient v mine) (n + 1) (start ()) ()
        (secretClient v mine).opening 0 [] =
      if mine = theirs then
        (.accepted [], { (start ()) with phase := .served, word := toLE 4 v, out := [.accepted] })
      else
        (.refused, { (start ()) with phase := .dropped, word := toLE 4 v, out := [.rejected] }) := by
  have ew : parse (secretReg v theirs) (start ()) ((secretClient v mine).opening ++ sized mine) =
      parse (secretReg v theirs)
        ({ (start ()) with phase := .token, word := toLE 4 v } : St Unit) (sized mine) := by
    have e := parse_pushes (secretReg v theirs) (toLE 4 v) (start ()) (sized mine)
      (start_inside _ _) (by simp [terminal, start]) (by simp [want, start])
    have eo : (secretClient v mine).opening ++ sized mine = toLE 4 v ++ sized mine := by
      simp [Client.opening, secretClient]
    rw [eo, e]
    congr 1
    simp [settle, start, secretReg, TypeCodec.fromLE_toLE 4 v hv]
  have et := parse_token (secretReg v theirs)
    ({ (start ()) with phase := .token, word := toLE 4 v } : St Unit) mine [] rfl rfl
    (by simpa [secretReg] using hl) (by simp only [pieceLimit]; omega)
  rw [List.append_nil] at et
  have ep : (parse (secretReg v theirs) (start ()) ((secretClient v mine).opening ++ sized mine)).1 =
      onToken (secretReg v theirs)
        ({ (start ()) with phase := .token, word := toLE 4 v } : St Unit) mine := by
    rw [ew, et]; rfl
  unfold exchange
  have en : ((secretClient v mine).next () []).1 = mine := rfl
  rw [en, ep]
  by_cases hm : mine = theirs
  · rw [if_pos hm]
    have hsm : secretsMatch mine theirs = true := (secretsMatch_iff _ _).mpr hm
    simp [onToken, secretReg, hsm, start, wire, Reply.wire, readReply]
  · rw [if_neg hm]
    have hsm : ¬ secretsMatch mine theirs = true := fun h => hm ((secretsMatch_iff _ _).mp h)
    simp [onToken, secretReg, hsm, start, wire, Reply.wire, readReply]

/-- **A client is let in by a listener with a shared secret exactly when
it has the secret**: the client's handshake ends well, and the listener
serves the connection, if the two secrets are the same, and otherwise the
client is refused and the connection dropped. -/
theorem secret_exchange (v : Nat) (hv : v < 256 ^ 4) (mine theirs : Bytes)
    (hl : mine.length ≤ 4096) :
    ((exchange (secretReg v theirs) (secretClient v mine) maxRounds (start ()) ()
        (secretClient v mine).opening 0 []).1 = .accepted [] ↔ mine = theirs) ∧
    ((exchange (secretReg v theirs) (secretClient v mine) maxRounds (start ()) ()
        (secretClient v mine).opening 0 []).2.phase = .served ↔ mine = theirs) := by
  have := secret_round v hv mine theirs hl 31
  rw [show maxRounds = 31 + 1 from rfl, this]
  by_cases hm : mine = theirs <;> simp [hm]

end HobbesCore.NetHandshake
