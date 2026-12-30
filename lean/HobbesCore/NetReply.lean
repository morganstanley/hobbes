/-
The replies a client reads: `io<T>::read` and `io<T>::accum` in
`include/hobbes/net.H`.

A client that has asked a server for a value reads the bytes of the reply
from a socket. The server is another process: it may send fewer bytes than
a value has, close the connection, or write a length, a count or a
variant's tag that no value has. A reply is read in one of two ways. The
blocking form, `read`, waits for each part. The partial form, `prepare` and
`accum`, is called when the socket has something, reads what is there, and
keeps the place it reached in a state.

This file has both forms for the sizes of value the readers are written
for: numbers, strings, arrays of numbers, arrays of other values, maps,
pairs (a structure or a tuple is its fields in turn) and variants. For the
blocking form it counts the room made for bytes and the reads, and proves
that both are bounded by the bytes the peer sent, whatever length was
claimed. For the partial form it proves that every call either reads a
byte or finds none to read, so that no stream keeps it going. Those are of
types whose numbers take a byte each. A value that is sent as no bytes
(`unit`, here a number of no bytes) is all count, and of those it proves
that a count past one step of a read is refused.
-/
import HobbesCore.NetFrame

namespace HobbesCore.NetReply

open HobbesCore.TypeCodec (Bytes fromLE toLE)
open HobbesCore.NetFrame (maxStepBytes claimedLengthStep claimedLengthStep_pos
  claimedLengthStep_le claimedLengthStep_bytes)

/-- The type a reply is read as, by what its reader does. A variant is its
constructors in turn: `alt c rest`, ending in `void`. `cap` is the
`max_size()` of the container read into, which `checkClaimedCount` holds a
count to. -/
inductive Ty where
  /-- `k` bytes, copied: a number, a character, an enumeration. -/
  | prim (k : Nat)
  /-- `std::string`: eight bytes of length, and the bytes. -/
  | str (cap : Nat)
  /-- `std::vector<T>` of a copied `T` of `elem` bytes: a count, and the
  values together. -/
  | arr (elem cap : Nat)
  /-- `std::vector<T>` of any other `T`: a count, and each value. -/
  | vec (t : Ty) (cap : Nat)
  /-- `std::map<K,T>`: a count, and each key and value. -/
  | map (k v : Ty)
  | pair (a b : Ty)
  | void
  | alt (c rest : Ty)
  deriving Repr

/-- A value read. A list is `nil` or a value and a list. -/
inductive Val where
  | raw (b : Bytes)
  | nil
  | cons (x xs : Val)
  | pair (a b : Val)
  | ctor (i : Nat) (v : Val)
  deriving Repr

/-- The number some bytes read are (a length, a count or a tag). -/
def Val.num : Val → Nat
  | .raw b => fromLE b
  | _ => 0

def Val.ofList : List Val → Val
  | [] => .nil
  | x :: xs => .cons x (Val.ofList xs)

def Val.items : Val → List Val
  | .cons x xs => x :: xs.items
  | _ => []

/-! ## The blocking form

The peer's stream is the bytes it sends before it closes. A read is given
what is left of the stream. -/

/-- What a read comes to. `room` is the bytes of room made in strings and
arrays of numbers, and `steps` the calls of `recvData` and the values of an
array or a map completed. -/
inductive Out where
  /-- A value, and the bytes after it. -/
  | ok (v : Val) (rest : Bytes) (room steps : Nat)
  /-- The stream ended inside the value ("Remote process closed session
  prematurely"); every byte of it was taken. -/
  | closed (room steps : Nat)
  /-- A count no container can have, or a tag of no constructor. -/
  | refused (rest : Bytes) (room steps : Nat)
  deriving Repr

def Out.add (r s : Nat) : Out → Out
  | .ok v rest r' s' => .ok v rest (r + r') (s + s')
  | .closed r' s' => .closed (r + r') (s + s')
  | .refused rest r' s' => .refused rest (r + r') (s + s')

/-- One read and then another, on what the first left. -/
def Out.andThen (o : Out) (k : Val → Bytes → Out) : Out :=
  match o with
  | .ok v rest r s => (k v rest).add r s
  | .closed r s => .closed r s
  | .refused rest r s => .refused rest r s

def Out.map (f : Val → Val) : Out → Out
  | .ok v rest r s => .ok (f v) rest r s
  | .closed r s => .closed r s
  | .refused rest r s => .refused rest r s

/-- `recvData` of `k` bytes. -/
def recv (k : Nat) (b : Bytes) : Out :=
  if k ≤ b.length then .ok (.raw (b.take k)) (b.drop k) 0 1 else .closed 0 1

/-- The loop of `recvSized` and of `recvSizedBytes`: the container has `got`
values of the `n` claimed. Room is made for a step more, and the step is
read, until there are `n`. (The loop is counted down from `n`, which it
cannot outlast.) -/
def chunks (elem n : Nat) : Nat → Nat → Bytes → Bytes → Out
  | 0, _, _, _ => .closed 0 0
  | fuel + 1, got, acc, b =>
    if got < n then
      if elem * claimedLengthStep elem got n ≤ b.length then
        (chunks elem n fuel (got + claimedLengthStep elem got n)
          (acc ++ b.take (elem * claimedLengthStep elem got n))
          (b.drop (elem * claimedLengthStep elem got n))).add (elem * claimedLengthStep elem got n) 1
      else .closed (elem * claimedLengthStep elem got n) 1
    else .ok (.raw acc) b 0 0

/-- The loop over the values of an array or a map: one is made room for and
read, `n` times, and the loop is left when a read fails. -/
def readN (f : Bytes → Out) : Nat → Bytes → Out
  | 0, b => .ok .nil b 0 0
  | n + 1, b => (f b).andThen fun v rest => ((readN f n rest).map (Val.cons v)).add 0 1

/-- Whether a value of the type is sent as no bytes (`sentAsNoBytes`): a
number of no bytes (`unit`), and two fields in turn that both are. -/
def noBytes : Ty → Bool
  | .prim k => k == 0
  | .pair a b => noBytes a && noBytes b
  | _ => false

/-- The size in memory of a value that is sent as no bytes: one byte for a
`unit`, and the sizes of two fields together. -/
def width : Ty → Nat
  | .pair a b => width a + width b
  | _ => 1

/-- The most values sent as no bytes that a count may name
(`checkClaimedCountOf`): those that one step of a read makes room for. -/
def countStep (t : Ty) : Nat := max 1 (maxStepBytes / width t)

/-- `checkClaimedCountOf`: whether a count of `n` values of the type is
refused. Only a count of values sent as no bytes is. -/
def overCount (t : Ty) (n : Nat) : Bool := noBytes t && decide (countStep t < n)

/-- `io<T>::read`. With `some i`, the payload of constructor `i` of a
variant's constructors (`variantApp::apply`, which refuses a tag past the
last). -/
def rd : Ty → Option Nat → Bytes → Out
  | .prim k, none, b => recv k b
  | .str _, none, b =>
    (recv 8 b).andThen fun l rest => chunks 1 l.num (l.num + 1) 0 [] rest
  | .arr elem cap, none, b =>
    (recv 8 b).andThen fun l rest =>
      if cap < l.num then .refused rest 0 0 else chunks elem l.num (l.num + 1) 0 [] rest
  | .vec t cap, none, b =>
    (recv 8 b).andThen fun l rest =>
      if cap < l.num then .refused rest 0 0
      else if overCount t l.num then .refused rest 0 0
      else readN (fun b' => rd t none b') l.num rest
  | .map k v, none, b =>
    (recv 8 b).andThen fun l rest =>
      if overCount (.pair k v) l.num then .refused rest 0 0
      else readN (fun b' => (rd k none b').andThen fun x r1 => (rd v none r1).map (Val.pair x)) l.num rest
  | .pair x y, none, b =>
    (rd x none b).andThen fun u r1 => (rd y none r1).map (Val.pair u)
  | .void, none, b => (recv 4 b).andThen fun _ rest => .refused rest 0 0
  | .alt c r, none, b =>
    (recv 4 b).andThen fun tg rest =>
      (match tg.num with
       | 0 => rd c none rest
       | i + 1 => rd r (some i) rest).map (Val.ctor tg.num)
  | .alt c _, some 0, b => rd c none b
  | .alt _ r, some (i + 1), b => rd r (some i) b
  | .prim _, some _, b => .refused b 0 0
  | .str _, some _, b => .refused b 0 0
  | .arr _ _, some _, b => .refused b 0 0
  | .vec _ _, some _, b => .refused b 0 0
  | .map _ _, some _, b => .refused b 0 0
  | .pair _ _, some _, b => .refused b 0 0
  | .void, some _, b => .refused b 0 0

def read (t : Ty) (b : Bytes) : Out := rd t none b

/-- The reply to a definition (`defineRPCs`): a byte, and after a 0 the text
of an error. -/
def readDefReply (b : Bytes) : Out :=
  (recv 1 b).andThen fun st rest =>
    if st.num = 0 then (read (.str 0) rest).map (Val.ctor 0) else .ok (.ctor 1 .nil) rest 0 0

/-- What `io<T>::write` writes. -/
def wr : Ty → Option Nat → Val → Bytes
  | .prim _, none, .raw b => b
  | .str _, none, .raw b => toLE 8 b.length ++ b
  | .arr elem _, none, .raw b => toLE 8 (b.length / elem) ++ b
  | .vec t _, none, v => toLE 8 v.items.length ++ (v.items.map fun x => wr t none x).flatten
  | .map k t, none, v =>
    toLE 8 v.items.length ++ (v.items.map fun p =>
      match p with
      | .pair x y => wr k none x ++ wr t none y
      | _ => []).flatten
  | .pair a b, none, .pair x y => wr a none x ++ wr b none y
  | .alt c r, none, .ctor i x =>
    toLE 4 i ++ (match i with
      | 0 => wr c none x
      | j + 1 => wr r (some j) x)
  | .alt c _, some 0, x => wr c none x
  | .alt _ r, some (j + 1), x => wr r (some j) x
  | _, _, _ => []

/-- The most room a reader of the type has that no byte has arrived for. -/
def slack : Ty → Nat
  | .prim _ => 0
  | .str _ => max 1 maxStepBytes
  | .arr elem _ => max elem maxStepBytes
  | .vec t _ => slack t
  | .map k v => max (slack k) (slack v)
  | .pair a b => max (slack a) (slack b)
  | .void => 0
  | .alt c r => max (slack c) (slack r)

/-- Every number of the type has a byte at least. -/
def Solid : Ty → Prop
  | .prim k => 1 ≤ k
  | .str _ => True
  | .arr elem _ => 1 ≤ elem
  | .vec t _ => Solid t
  | .map k v => Solid k ∧ Solid v
  | .pair a b => Solid a ∧ Solid b
  | .void => True
  | .alt c r => Solid c ∧ Solid r

/-- What is proved of every read of a buffer `b`: the room made is within
the bytes taken, or within the bytes sent and `slack` when the stream ended;
and the steps are within twice the bytes. -/
def Good (slack e : Nat) (b : Bytes) : Out → Prop
  | .ok _ rest r s => r + rest.length ≤ b.length ∧ s + e + 2 * rest.length ≤ 2 * b.length
  | .closed r s => r ≤ b.length + slack ∧ s ≤ 2 * b.length + 1
  | .refused rest r s => r + rest.length ≤ b.length ∧ s + 2 * rest.length ≤ 2 * b.length

theorem Good.mono {sl sl' e e' : Nat} {b : Bytes} {o : Out} (h : Good sl e b o)
    (hs : sl ≤ sl') (he : e' ≤ e) : Good sl' e' b o := by
  cases o <;> simp only [Good] at h ⊢ <;> omega

theorem good_recv (sl k : Nat) (b : Bytes) (hk : 1 ≤ k) : Good sl 1 b (recv k b) := by
  unfold recv
  split
  · simp only [Good, List.length_drop]; omega
  · simp only [Good]; omega

theorem good_andThen {sl e1 e2 : Nat} {b : Bytes} {o : Out} {k : Val → Bytes → Out}
    (h1 : Good sl e1 b o) (h2 : ∀ v rest, Good sl e2 rest (k v rest)) :
    Good sl (e1 + e2) b (o.andThen k) := by
  cases o with
  | ok v rest r s =>
    have h := h2 v rest
    simp only [Out.andThen]
    cases hk : k v rest <;> rw [hk] at h <;> simp only [Out.add, Good] at h h1 ⊢ <;> omega
  | closed r s => exact h1
  | refused rest r s => exact h1

theorem good_map {sl e : Nat} {b : Bytes} {o : Out} (f : Val → Val) (h : Good sl e b o) :
    Good sl e b (o.map f) := by
  cases o <;> exact h

theorem good_refused (sl e : Nat) (b : Bytes) : Good sl e b (.refused b 0 0) := by
  simp only [Good]; omega

theorem good_chunks (elem n : Nat) (he : 1 ≤ elem) : ∀ (fuel got : Nat) (acc b : Bytes),
    Good (max elem maxStepBytes) 0 b (chunks elem n fuel got acc b)
  | 0, _, _, _ => by simp only [chunks, Good]; omega
  | fuel + 1, got, acc, b => by
    simp only [chunks]
    split
    · next hlt =>
      have hp := claimedLengthStep_pos elem got n hlt
      have hb := claimedLengthStep_bytes elem got n
      have h1 : 1 ≤ elem * claimedLengthStep elem got n := Nat.mul_pos he hp
      split
      · next hle =>
        have ih := good_chunks elem n he fuel (got + claimedLengthStep elem got n)
          (acc ++ b.take (elem * claimedLengthStep elem got n))
          (b.drop (elem * claimedLengthStep elem got n))
        revert ih
        generalize chunks elem n fuel (got + claimedLengthStep elem got n)
          (acc ++ b.take (elem * claimedLengthStep elem got n))
          (b.drop (elem * claimedLengthStep elem got n)) = o
        intro ih
        cases o <;> simp only [Out.add, Good, List.length_drop] at ih ⊢ <;> omega
      · simp only [Good]; omega
    · simp only [Good]; omega

theorem good_readN {sl : Nat} {f : Bytes → Out} (hf : ∀ b, Good sl 1 b (f b)) :
    ∀ (n : Nat) (b : Bytes), Good sl 0 b (readN f n b)
  | 0, b => by simp only [readN, Good]; omega
  | n + 1, b => by
    have h1 := hf b
    simp only [readN]
    cases hfb : f b with
    | ok v rest r s =>
      rw [hfb] at h1
      have ih := good_readN hf n rest
      simp only [Out.andThen]
      cases hr : readN f n rest <;> rw [hr] at ih <;>
        simp only [Out.map, Out.add, Good] at ih h1 ⊢ <;> omega
    | closed r s => rw [hfb] at h1; exact h1
    | refused rest r s => rw [hfb] at h1; exact h1

/-- **Every read is within what the peer sent.** Of a type whose numbers
have a byte each, on every stream: a value read took at least a byte, the
room made for it is no more than the bytes it took, and the reads and the
values completed are fewer than twice those bytes. When the stream ends
first, or a count or a tag is refused, the room made is no more than the
bytes sent and one step (64K, or one value if that is larger), and the
steps no more than twice the bytes sent and one. A length that is claimed
and not sent has a step's room made for it, and no more. -/
theorem good_rd (t : Ty) : ∀ (m : Option Nat) (b : Bytes), Solid t →
    Good (slack t) 1 b (rd t m b) := by
  induction t with
  | prim k =>
    intro m b hs
    cases m with
    | none => simp only [rd]; exact good_recv _ k b hs
    | some i => simp only [rd]; exact good_refused _ _ b
  | str cap =>
    intro m b _
    cases m with
    | none =>
      simp only [rd, slack]
      exact good_andThen (e1 := 1) (e2 := 0) (good_recv _ 8 b (by omega)) fun l rest =>
        good_chunks 1 l.num (Nat.le_refl 1) _ _ _ _
    | some i => simp only [rd]; exact good_refused _ _ b
  | arr elem cap =>
    intro m b hs
    cases m with
    | none =>
      simp only [rd, slack]
      exact good_andThen (e1 := 1) (e2 := 0) (good_recv _ 8 b (by omega)) fun l rest => by
        split
        · exact good_refused _ _ rest
        · exact good_chunks elem l.num hs _ _ _ _
    | some i => simp only [rd]; exact good_refused _ _ b
  | vec t cap ih =>
    intro m b hs
    cases m with
    | none =>
      simp only [rd, slack]
      exact good_andThen (e1 := 1) (e2 := 0) (good_recv _ 8 b (by omega)) fun l rest => by
        split
        · exact good_refused _ _ rest
        · split
          · exact good_refused _ _ rest
          · exact good_readN (fun b' => ih none b' hs) _ _
    | some i => simp only [rd]; exact good_refused _ _ b
  | map k v ihk ihv =>
    intro m b hs
    cases m with
    | none =>
      simp only [rd, slack]
      exact good_andThen (e1 := 1) (e2 := 0) (good_recv _ 8 b (by omega)) fun l rest => by
        split
        · exact good_refused _ _ rest
        · exact good_readN (fun b' => good_andThen (e1 := 1) (e2 := 0)
            ((ihk none b' hs.1).mono (Nat.le_max_left _ _) (Nat.le_refl _)) fun x r1 =>
              good_map _ ((ihv none r1 hs.2).mono (Nat.le_max_right _ _) (by omega))) _ _
    | some i => simp only [rd]; exact good_refused _ _ b
  | pair x y ihx ihy =>
    intro m b hs
    cases m with
    | none =>
      simp only [rd, slack]
      exact good_andThen (e1 := 1) (e2 := 0)
        ((ihx none b hs.1).mono (Nat.le_max_left _ _) (Nat.le_refl _)) fun u r1 =>
          good_map _ ((ihy none r1 hs.2).mono (Nat.le_max_right _ _) (by omega))
    | some i => simp only [rd]; exact good_refused _ _ b
  | void =>
    intro m b _
    cases m with
    | none =>
      simp only [rd]
      exact good_andThen (e1 := 1) (e2 := 0) (good_recv _ 4 b (by omega)) fun _ rest =>
        good_refused _ _ rest
    | some i => simp only [rd]; exact good_refused _ _ b
  | alt c r ihc ihr =>
    intro m b hs
    cases m with
    | none =>
      simp only [rd, slack]
      exact good_andThen (e1 := 1) (e2 := 0) (good_recv _ 4 b (by omega)) fun tg rest =>
        good_map _ (by
          split
          · exact (ihc none rest hs.1).mono (Nat.le_max_left _ _) (by omega)
          · exact (ihr (some _) rest hs.2).mono (Nat.le_max_right _ _) (by omega))
    | some i =>
      cases i with
      | zero => simp only [rd, slack]; exact (ihc none b hs.1).mono (Nat.le_max_left _ _) (Nat.le_refl _)
      | succ j => simp only [rd, slack]; exact (ihr (some j) b hs.2).mono (Nat.le_max_right _ _) (Nat.le_refl _)

/-- **A value read took bytes the peer sent, and no more room than them**:
at least one byte, room for no more bytes than it took, in fewer steps than
twice as many. -/
theorem read_ok (t : Ty) (b : Bytes) (hs : Solid t) {v : Val} {rest : Bytes} {r s : Nat}
    (h : read t b = .ok v rest r s) :
    rest.length < b.length ∧ r ≤ b.length - rest.length ∧ s < 2 * (b.length - rest.length) := by
  have g := good_rd t none b hs
  unfold read at h
  rw [h] at g
  simp only [Good] at g
  omega

/-- **A read the stream ends in stops, with a step's room at most that no
byte arrived for.** -/
theorem read_closed (t : Ty) (b : Bytes) (hs : Solid t) {r s : Nat} (h : read t b = .closed r s) :
    r ≤ b.length + slack t ∧ s ≤ 2 * b.length + 1 := by
  have g := good_rd t none b hs
  unfold read at h
  rw [h] at g
  exact g

/-- **A read that refuses a count or a tag made room only for bytes it had
taken.** -/
theorem read_refused (t : Ty) (b : Bytes) (hs : Solid t) {rest : Bytes} {r s : Nat}
    (h : read t b = .refused rest r s) :
    rest.length ≤ b.length ∧ r ≤ b.length - rest.length ∧ s ≤ 2 * (b.length - rest.length) := by
  have g := good_rd t none b hs
  unfold read at h
  rw [h] at g
  simp only [Good] at g
  omega

/-! ## A variant's tag -/

/-- A type whose numbers have a byte each is not sent as no bytes, so no
count of its values is refused for being past a step. -/
theorem noBytes_of_solid (t : Ty) : Solid t → noBytes t = false := by
  induction t with
  | prim k => intro h; simp only [Solid] at h; simp only [noBytes]; exact beq_false_of_ne (by omega)
  | pair a b iha _ => intro h; simp only [noBytes, iha h.1, Bool.false_and]
  | _ => intro _; rfl

theorem overCount_of_solid (t : Ty) (n : Nat) (h : Solid t) : overCount t n = false := by
  simp only [overCount, noBytes_of_solid t h, Bool.false_and]

/-- The loop reads as many values as it was told to. -/
theorem readN_items (f : Bytes → Out) : ∀ (n : Nat) (b : Bytes) (v : Val) (rest : Bytes) (r s : Nat),
    readN f n b = .ok v rest r s → v.items.length = n
  | 0, b, v, rest, r, s, h => by
    simp only [readN] at h
    cases h
    rfl
  | n + 1, b, v, rest, r, s, h => by
    simp only [readN] at h
    cases hf : f b with
    | ok x r1 r' s' =>
      rw [hf] at h
      simp only [Out.andThen] at h
      cases hn : readN f n r1 with
      | ok w r2 r'' s'' =>
        have ih := readN_items f n r1 w r2 r'' s'' hn
        rw [hn] at h
        simp only [Out.map, Out.add] at h
        cases h
        simp only [Val.items, List.length_cons, ih]
      | closed r'' s'' => rw [hn] at h; simp [Out.map, Out.add] at h
      | refused r2 r'' s'' => rw [hn] at h; simp [Out.map, Out.add] at h
    | closed r' s' => rw [hf] at h; simp [Out.andThen] at h
    | refused r1 r' s' => rw [hf] at h; simp [Out.andThen] at h

theorem add_readN_items (f : Bytes → Out) (n : Nat) (b : Bytes) {a c : Nat} {v : Val} {rest : Bytes}
    {r s : Nat} (h : (readN f n b).add a c = .ok v rest r s) : v.items.length = n := by
  cases hr : readN f n b with
  | ok w r2 r' s' =>
    rw [hr] at h
    simp only [Out.add] at h
    cases h
    exact readN_items f n b _ _ _ _ hr
  | closed r' s' => rw [hr] at h; simp [Out.add] at h
  | refused r2 r' s' => rw [hr] at h; simp [Out.add] at h

/-- **A count of values that are sent as no bytes is held to one step.** An
array of them that is read has no more of them than one step of a read makes
room for: nothing of such a value has to arrive, so its count is all a peer
sends of it, and a count past a step is refused. -/
theorem read_vec_count (t : Ty) (cap : Nat) (b : Bytes) (hn : noBytes t = true)
    {v : Val} {rest : Bytes} {r s : Nat} (h : read (.vec t cap) b = .ok v rest r s) :
    v.items.length ≤ countStep t := by
  simp only [read, rd, recv] at h
  split at h
  · simp only [Out.andThen] at h
    split at h
    · simp [Out.add] at h
    · split at h
      · simp [Out.add] at h
      · rename_i hov
        simp only [overCount, hn, Bool.true_and, decide_eq_true_eq] at hov
        rw [add_readN_items _ _ _ h]
        omega
  · simp [Out.andThen] at h

/-- The same of a map: it is read from no more pairs sent as no bytes than
one step of a read makes room for. -/
theorem read_map_count (k v : Ty) (b : Bytes) (hn : noBytes (.pair k v) = true)
    {x : Val} {rest : Bytes} {r s : Nat} (h : read (.map k v) b = .ok x rest r s) :
    x.items.length ≤ countStep (.pair k v) := by
  simp only [read, rd, recv] at h
  split at h
  · simp only [Out.andThen] at h
    split at h
    · simp [Out.add] at h
    · rename_i hov
      simp only [overCount, hn, Bool.true_and, decide_eq_true_eq] at hov
      rw [add_readN_items _ _ _ h]
      omega
  · simp [Out.andThen] at h

/-- How many constructors a variant has. -/
def ctors : Ty → Nat
  | .alt _ r => ctors r + 1
  | _ => 0

theorem andThen_ok {o : Out} {k : Val → Bytes → Out} {v : Val} {rest : Bytes} {r s : Nat}
    (h : o.andThen k = .ok v rest r s) :
    ∃ v1 rest1 r1 s1 r2 s2, o = .ok v1 rest1 r1 s1 ∧ k v1 rest1 = .ok v rest r2 s2 := by
  cases o with
  | ok v1 rest1 r1 s1 =>
    simp only [Out.andThen] at h
    cases hk : k v1 rest1 with
    | ok v2 rest2 r2 s2 =>
      rw [hk] at h
      simp only [Out.add, Out.ok.injEq] at h
      obtain ⟨h1, h2, _, _⟩ := h
      subst h1; subst h2
      exact ⟨v1, rest1, r1, s1, r2, s2, rfl, hk⟩
    | closed r2 s2 => rw [hk] at h; simp [Out.add] at h
    | refused rest2 r2 s2 => rw [hk] at h; simp [Out.add] at h
  | closed r1 s1 => simp [Out.andThen] at h
  | refused rest1 r1 s1 => simp [Out.andThen] at h

theorem map_ok {o : Out} {f : Val → Val} {v : Val} {rest : Bytes} {r s : Nat}
    (h : o.map f = .ok v rest r s) : ∃ w, o = .ok w rest r s ∧ v = f w := by
  cases o with
  | ok w rest1 r1 s1 =>
    simp only [Out.map, Out.ok.injEq] at h
    exact ⟨w, by rw [h.2.1, h.2.2.1, h.2.2.2], h.1.symm⟩
  | closed r1 s1 => simp [Out.map] at h
  | refused rest1 r1 s1 => simp [Out.map] at h

/-- A payload is read only for a constructor the variant has. -/
theorem rd_some_lt (t : Ty) : ∀ (i : Nat) (b : Bytes) (v : Val) (rest : Bytes) (r s : Nat),
    rd t (some i) b = .ok v rest r s → i < ctors t := by
  induction t with
  | alt c r _ ihr =>
    intro i b v rest ro s h
    cases i with
    | zero => simp only [ctors]; omega
    | succ j =>
      simp only [rd] at h
      have := ihr j b v rest ro s h
      simp only [ctors]; omega
  | _ => intro i b v rest r s h; simp [rd] at h

/-- **The tag a peer sends selects a constructor the variant has, or the
reply is refused.** A variant read is one of its constructors. -/
theorem read_variant (c r : Ty) (b : Bytes) {v : Val} {rest : Bytes} {ro s : Nat}
    (h : read (.alt c r) b = .ok v rest ro s) :
    ∃ i w, v = .ctor i w ∧ i < ctors (.alt c r) := by
  unfold read at h
  simp only [rd] at h
  obtain ⟨tg, rest1, _, _, r2, s2, _, h2⟩ := andThen_ok h
  obtain ⟨w, hw, hv⟩ := map_ok h2
  refine ⟨tg.num, w, hv, ?_⟩
  cases hn : tg.num with
  | zero => simp only [ctors]; omega
  | succ j =>
    rw [hn] at hw
    have := rd_some_lt r j rest1 w rest r2 s2 hw
    simp only [ctors]; omega

/-- **A variant with no constructor is never read.** -/
theorem read_void (b : Bytes) (v : Val) (rest : Bytes) (r s : Nat) :
    read .void b ≠ .ok v rest r s := by
  intro h
  unfold read at h
  simp only [rd] at h
  obtain ⟨_, _, _, _, _, _, _, h2⟩ := andThen_ok h
  cases h2

/-! ## What a writer wrote is read back

For strings and arrays of numbers. -/

/-- The loop reads the whole of a value that is all there. -/
theorem chunks_whole (elem n : Nat) : ∀ (fuel got : Nat) (acc b : Bytes), got ≤ n → n - got < fuel →
    elem * (n - got) ≤ b.length →
    ∃ r s, chunks elem n fuel got acc b =
      .ok (.raw (acc ++ b.take (elem * (n - got)))) (b.drop (elem * (n - got))) r s
  | 0, _, _, _, _, hf, _ => by omega
  | fuel + 1, got, acc, b, hg, hf, hb => by
    simp only [chunks]
    split
    · next hlt =>
      have hl := claimedLengthStep_le elem got n (Nat.le_of_lt hlt)
      have hp := claimedLengthStep_pos elem got n hlt
      have hsplit : elem * (n - got) = elem * claimedLengthStep elem got n +
          elem * (n - (got + claimedLengthStep elem got n)) := by
        rw [← Nat.mul_add]; congr 1; omega
      rw [if_pos (by omega)]
      obtain ⟨r, s, ih⟩ := chunks_whole elem n fuel (got + claimedLengthStep elem got n)
        (acc ++ b.take (elem * claimedLengthStep elem got n))
        (b.drop (elem * claimedLengthStep elem got n)) hl (by omega)
        (by rw [List.length_drop]; omega)
      rw [ih, hsplit]
      refine ⟨elem * claimedLengthStep elem got n + r, 1 + s, ?_⟩
      simp only [Out.add, List.append_assoc, List.take_add, List.drop_drop]
    · next hge =>
      have h0 : n - got = 0 := by omega
      refine ⟨0, 0, ?_⟩
      simp [h0]

/-- **A string written is the string read**, with the bytes after it left:
`io<std::string>::write` and then `read`. -/
theorem read_str (cap : Nat) (x more : Bytes) (h : x.length < 256 ^ 8) :
    ∃ r s, read (.str cap) (toLE 8 x.length ++ x ++ more) = .ok (.raw x) more r s := by
  have hlen : (toLE 8 x.length ++ x ++ more).take 8 = toLE 8 x.length := by
    rw [List.append_assoc, List.take_left' (by simp)]
  have hdrop : (toLE 8 x.length ++ x ++ more).drop 8 = x ++ more := by
    rw [List.append_assoc, List.drop_left' (by simp)]
  obtain ⟨r, s, hc⟩ := chunks_whole 1 x.length (x.length + 1) 0 [] (x ++ more) (Nat.zero_le _)
    (by omega) (by simp)
  refine ⟨0 + r, 1 + s, ?_⟩
  unfold read
  simp only [rd, recv]
  rw [if_pos (by simp), hlen, hdrop]
  simp only [Out.andThen, Val.num, HobbesCore.TypeCodec.fromLE_toLE 8 x.length h, hc, Out.add]
  simp

/-- **An array of numbers written is the array read**: `n` values of `elem`
bytes each, in `x`. -/
theorem read_arr (elem cap n : Nat) (x more : Bytes) (h : n < 256 ^ 8) (hn : n ≤ cap)
    (hx : x.length = elem * n) :
    ∃ r s, read (.arr elem cap) (toLE 8 n ++ x ++ more) = .ok (.raw x) more r s := by
  have hlen : (toLE 8 n ++ x ++ more).take 8 = toLE 8 n := by
    rw [List.append_assoc, List.take_left' (by simp)]
  have hdrop : (toLE 8 n ++ x ++ more).drop 8 = x ++ more := by
    rw [List.append_assoc, List.drop_left' (by simp)]
  obtain ⟨r, s, hc⟩ := chunks_whole elem n (n + 1) 0 [] (x ++ more) (Nat.zero_le _)
    (by omega) (by simp; omega)
  refine ⟨0 + r, 1 + s, ?_⟩
  unfold read
  simp only [rd, recv]
  rw [if_pos (by simp), hlen, hdrop]
  simp only [Out.andThen, Val.num, HobbesCore.TypeCodec.fromLE_toLE 8 n h, hc, Out.add,
    if_neg (Nat.not_lt.mpr hn)]
  simp [← hx]

/-! ## The partial form

`prepare` leaves a state, and each call of `accum` reads what the socket
has and moves the state on. Here a state says what is still to come, so a
state that has all of something is not a state: where the code tests that
the bytes read are all of them, the model tests that none is still to
come. -/

/-- The state of a read (`async_read_state`). -/
inductive St where
  /-- Some bytes of a number, a length or a tag, with `wait + 1` to come. -/
  | leaf (got : Bytes) (wait : Nat)
  /-- The bytes of a string or an array of numbers, with `wait + 1` to
  come, and room for `spare` of them. -/
  | data (got : Bytes) (wait spare : Nat)
  /-- The values of an array, with `left + 1` to come, the first of them
  in `cur`. -/
  | elems (left : Nat) (done : List Val) (cur : St)
  | key (left : Nat) (done : List Val) (cur : St)
  | value (left : Nat) (done : List Val) (k : Val) (cur : St)
  | fst (cur : St)
  | snd (u : Val) (cur : St)
  | payload (i : Nat) (cur : St)
  deriving Repr

/-- What a call of `accum` comes to. -/
inductive Step where
  /-- The value is whole (`accum` is true). -/
  | done (v : Val) (rest : Bytes)
  /-- More is to come. -/
  | more (st : St) (rest : Bytes)
  /-- The peer has closed; `size` is the size a string or array had been
  given. -/
  | closed (size : Nat)
  | refused (rest : Bytes)
  deriving Repr

def Step.onDone (o : Step) (k : Val → Bytes → Step) (wrap : St → St) : Step :=
  match o with
  | .done v rest => k v rest
  | .more st rest => .more (wrap st) rest
  | .closed z => .closed z
  | .refused rest => .refused rest

/-- `recvDataPartial` into a number: `b` is what the socket has, and `cl`
whether the peer has closed. -/
def leaf (got : Bytes) (wait : Nat) (cl : Bool) (b : Bytes) : Step :=
  if b.length = 0 then
    if cl then .closed 0 else .more (.leaf got wait) []
  else if wait < b.length then .done (.raw (got ++ b.take (wait + 1))) (b.drop (wait + 1))
  else .more (.leaf (got ++ b) (wait - b.length)) []

/-- The bytes of the most values `claimedLengthStep` makes room for. -/
def roomStep (elem : Nat) : Nat := elem * max 1 (maxStepBytes / elem)

/-- The room there is to read into, after `recvSizedPartial` has made more
if there was none. -/
def grown (elem wait spare : Nat) : Nat :=
  if spare = 0 then min (wait + 1) (roomStep elem) else spare

/-- `recvSizedPartial`. -/
def dataStep (elem : Nat) (got : Bytes) (wait spare : Nat) (cl : Bool) (b : Bytes) : Step :=
  if b.length = 0 then
    if cl then .closed ((got.length + grown elem wait spare) / elem)
    else .more (.data got wait (grown elem wait spare)) []
  else if wait < min (grown elem wait spare) b.length then
    .done (.raw (got ++ b.take (min (grown elem wait spare) b.length)))
      (b.drop (min (grown elem wait spare) b.length))
  else
    .more (.data (got ++ b.take (min (grown elem wait spare) b.length))
      (wait - min (grown elem wait spare) b.length)
      (grown elem wait spare - min (grown elem wait spare) b.length))
      (b.drop (min (grown elem wait spare) b.length))

/-- `prepare`. -/
def init : Ty → St
  | .prim k => .leaf [] (k - 1)
  | .str _ => .leaf [] 7
  | .arr _ _ => .leaf [] 7
  | .vec _ _ => .leaf [] 7
  | .map _ _ => .leaf [] 7
  | .pair a _ => .fst (init a)
  | .void => .leaf [] 3
  | .alt _ _ => .leaf [] 3

/-- The state for the payload of constructor `i` (`unsafeReset` of the
state and `variantAsyncInit`): there is none for a tag past the last. -/
def initAt : Ty → Nat → Option St
  | .alt c _, 0 => some (init c)
  | .alt _ r, i + 1 => initAt r i
  | _, _ => none

/-- `accum` of a string or an array of numbers. -/
def bytesAccum (elem cap : Nat) (st : St) (cl : Bool) (b : Bytes) : Step :=
  match st with
  | .leaf got w => (leaf got w cl b).onDone (fun l rest =>
      if cap < l.num then .refused rest
      else if l.num = 0 then .done (.raw []) rest
      else .more (.data [] (elem * l.num - 1) 0) rest) id
  | .data got w spare => dataStep elem got w spare cl b
  | _ => .closed 0

/-- `io<T>::accum`: one call, with `b` in the socket. -/
def accum : Ty → Option Nat → St → Bool → Bytes → Step
  | .prim k, none, st, cl, b =>
    -- (`io<unit>::accum` reads nothing, and is done)
    if k = 0 then .done (.raw []) b
    else match st with
      | .leaf got w => leaf got w cl b
      | _ => .closed 0
  | .str cap, none, st, cl, b => bytesAccum 1 cap st cl b
  | .arr elem cap, none, st, cl, b => bytesAccum elem cap st cl b
  | .vec t cap, none, st, cl, b =>
    match st with
    | .leaf got w => (leaf got w cl b).onDone (fun l rest =>
        if cap < l.num then .refused rest
        else if overCount t l.num then .refused rest
        else match l.num with
          | 0 => .done .nil rest
          | n + 1 => .more (.elems n [] (init t)) rest) id
    | .elems left done cur => (accum t none cur cl b).onDone (fun x rest =>
        match left with
        | 0 => .done (Val.ofList (done ++ [x])) rest
        | l + 1 => .more (.elems l (done ++ [x]) (init t)) rest) (St.elems left done)
    | _ => .closed 0
  | .map k v, none, st, cl, b =>
    match st with
    | .leaf got w => (leaf got w cl b).onDone (fun l rest =>
        if overCount (.pair k v) l.num then .refused rest
        else match l.num with
          | 0 => .done .nil rest
          | n + 1 => .more (.key n [] (init k)) rest) id
    | .key left done cur => (accum k none cur cl b).onDone (fun x rest =>
        .more (.value left done x (init v)) rest) (St.key left done)
    | .value left done x cur => (accum v none cur cl b).onDone (fun y rest =>
        match left with
        | 0 => .done (Val.ofList (done ++ [.pair x y])) rest
        | l + 1 => .more (.key l (done ++ [.pair x y]) (init k)) rest) (St.value left done x)
    | _ => .closed 0
  | .pair x y, none, st, cl, b =>
    match st with
    | .fst cur => (accum x none cur cl b).onDone (fun u rest =>
        (accum y none (init y) cl rest).onDone (fun w r => .done (.pair u w) r) (St.snd u)) St.fst
    | .snd u cur => (accum y none cur cl b).onDone (fun w r => .done (.pair u w) r) (St.snd u)
    | _ => .closed 0
  | .void, none, st, cl, b =>
    match st with
    | .leaf got w => (leaf got w cl b).onDone (fun _ rest => .refused rest) id
    | _ => .closed 0
  | .alt c r, none, st, cl, b =>
    match st with
    | .leaf got w => (leaf got w cl b).onDone (fun tg rest =>
        match initAt (.alt c r) tg.num with
        | none => .refused rest
        | some st0 =>
          (match tg.num with
           | 0 => accum c none st0 cl rest
           | j + 1 => accum r (some j) st0 cl rest).onDone
            (fun w r' => .done (.ctor tg.num w) r') (St.payload tg.num)) id
    | .payload i cur =>
      (match i with
       | 0 => accum c none cur cl b
       | j + 1 => accum r (some j) cur cl b).onDone (fun w r' => .done (.ctor i w) r') (St.payload i)
    | _ => .closed 0
  | .alt c _, some 0, st, cl, b => accum c none st cl b
  | .alt _ r, some (j + 1), st, cl, b => accum r (some j) st cl b
  | .prim _, some _, _, _, _ => .closed 0
  | .str _, some _, _, _, _ => .closed 0
  | .arr _ _, some _, _, _, _ => .closed 0
  | .vec _ _, some _, _, _, _ => .closed 0
  | .map _ _, some _, _, _, _ => .closed 0
  | .pair _ _, some _, _, _, _ => .closed 0
  | .void, some _, _, _, _ => .closed 0

/-- What is proved of every call: it leaves fewer bytes in the socket than
it found, unless it found none and the peer has not closed. -/
def Prog (cl : Bool) (b : Bytes) : Step → Prop
  | .done _ rest => rest.length < b.length
  | .more _ rest => rest.length < b.length ∨ (rest.length = 0 ∧ b.length = 0 ∧ cl = false)
  | .closed _ => True
  | .refused rest => rest.length < b.length

def Within (n : Nat) : Step → Prop
  | .done _ rest => rest.length ≤ n
  | .more _ rest => rest.length ≤ n
  | .closed _ => True
  | .refused rest => rest.length ≤ n

theorem Prog.within {cl : Bool} {b : Bytes} {o : Step} (h : Prog cl b o) : Within b.length o := by
  cases o <;> simp only [Prog, Within] at h ⊢ <;> omega

theorem prog_closed (cl : Bool) (b : Bytes) (z : Nat) : Prog cl b (.closed z) := by
  simp only [Prog]

theorem prog_onDone {cl : Bool} {b : Bytes} {o : Step} {k : Val → Bytes → Step} {wrap : St → St}
    (h : Prog cl b o) (hk : ∀ v rest, rest.length < b.length → Within rest.length (k v rest)) :
    Prog cl b (o.onDone k wrap) := by
  cases o with
  | done v rest =>
    have h' : rest.length < b.length := h
    have hw := hk v rest h'
    simp only [Step.onDone]
    cases hkv : k v rest <;> rw [hkv] at hw <;> simp only [Within, Prog] at hw ⊢ <;> omega
  | more st rest => exact h
  | closed z => exact prog_closed cl b z
  | refused rest => exact h

theorem prog_leaf (got : Bytes) (w : Nat) (cl : Bool) (b : Bytes) : Prog cl b (leaf got w cl b) := by
  unfold leaf
  split
  · next h0 =>
    split
    · exact prog_closed cl b 0
    · next hc =>
      simp only [Prog]
      exact Or.inr ⟨rfl, h0, by simpa using hc⟩
  · split
    · simp only [Prog, List.length_drop]; omega
    · simp only [Prog, List.length_nil]; omega

theorem roomStep_pos (elem : Nat) (he : 1 ≤ elem) : 1 ≤ roomStep elem :=
  Nat.mul_pos he (Nat.lt_of_lt_of_le Nat.zero_lt_one (Nat.le_max_left 1 _))

theorem grown_pos (elem wait spare : Nat) (he : 1 ≤ elem) : 1 ≤ grown elem wait spare := by
  have := roomStep_pos elem he
  unfold grown
  split <;> omega

/-- The room `claimedLengthStep` makes, in bytes, is the bytes still to
come or `roomStep`, whichever is less: `grown` is the code's step when the
state is one the code reaches. -/
theorem claimedLengthStep_room (elem got n : Nat) :
    elem * claimedLengthStep elem got n = min (elem * (n - got)) (roomStep elem) := by
  unfold claimedLengthStep roomStep
  exact (Nat.mul_min_mul_left ..).symm

theorem roomStep_le (elem : Nat) : roomStep elem ≤ max elem maxStepBytes := by
  have := claimedLengthStep_bytes elem 0 (max 1 (maxStepBytes / elem))
  unfold claimedLengthStep at this
  unfold roomStep
  simpa using this

/-- **Room is made as the bytes arrive**: the room a string or an array
has that no byte has arrived for is never more than a step (64K, or one
value). -/
theorem grown_le (elem wait spare : Nat) (h : spare ≤ max elem maxStepBytes) :
    grown elem wait spare ≤ max elem maxStepBytes := by
  have := roomStep_le elem
  unfold grown
  split <;> omega

/-- The same of the state a call leaves, and of the size the container has
when the peer closes. -/
theorem dataStep_room (elem : Nat) (got : Bytes) (wait spare : Nat) (cl : Bool) (b : Bytes)
    (h : spare ≤ max elem maxStepBytes) :
    (∀ st rest, dataStep elem got wait spare cl b = .more st rest →
      ∃ g w s, st = .data g w s ∧ s ≤ max elem maxStepBytes) ∧
    (∀ z, dataStep elem got wait spare cl b = .closed z →
      elem * z ≤ got.length + max elem maxStepBytes) := by
  have hg := grown_le elem wait spare h
  unfold dataStep
  refine ⟨?_, ?_⟩
  · intro st rest heq
    split at heq
    · split at heq
      · cases heq
      · cases heq; exact ⟨_, _, _, rfl, hg⟩
    · split at heq
      · cases heq
      · cases heq; exact ⟨_, _, _, rfl, by omega⟩
  · intro z heq
    split at heq
    · split at heq
      · cases heq
        have := Nat.mul_div_le (got.length + grown elem wait spare) elem
        omega
      · cases heq
    · split at heq <;> cases heq

theorem prog_data (elem : Nat) (he : 1 ≤ elem) (got : Bytes) (wait spare : Nat) (cl : Bool)
    (b : Bytes) : Prog cl b (dataStep elem got wait spare cl b) := by
  have hg := grown_pos elem wait spare he
  unfold dataStep
  split
  · next h0 =>
    split
    · exact prog_closed cl b _
    · next hc =>
      simp only [Prog]
      exact Or.inr ⟨rfl, h0, by simpa using hc⟩
  · split <;> simp only [Prog, List.length_drop] <;> omega

theorem prog_bytes (elem cap : Nat) (he : 1 ≤ elem) (st : St) (cl : Bool) (b : Bytes) :
    Prog cl b (bytesAccum elem cap st cl b) := by
  cases st <;> simp only [bytesAccum] <;> first
    | exact prog_closed cl b _
    | exact prog_data elem he _ _ _ cl b
    | exact prog_onDone (prog_leaf _ _ cl b) (fun l rest _ => by
        repeat' split
        all_goals exact Nat.le_refl _)

/-- **Every call of `accum` reads a byte, or finds none.** Whatever the
state and whatever the socket has: a call that says the value is whole, or
that more is to come, has left fewer bytes in the socket than it found,
unless there were none and the peer has not closed. When the peer has
closed and nothing is left, the call fails. -/
theorem accum_prog (t : Ty) : ∀ (m : Option Nat) (st : St) (cl : Bool) (b : Bytes), Solid t →
    Prog cl b (accum t m st cl b) := by
  induction t with
  | prim k =>
    intro m st cl b hs
    have hk : k ≠ 0 := by simp only [Solid] at hs; omega
    cases m <;> cases st <;> simp only [accum, hk, if_false] <;> first
      | exact prog_closed cl b _
      | exact prog_leaf _ _ cl b
  | str cap =>
    intro m st cl b _
    cases m <;> simp only [accum] <;> first
      | exact prog_closed cl b _
      | exact prog_bytes 1 cap (Nat.le_refl 1) st cl b
  | arr elem cap =>
    intro m st cl b hs
    cases m <;> simp only [accum] <;> first
      | exact prog_closed cl b _
      | exact prog_bytes elem cap hs st cl b
  | vec t cap ih =>
    intro m st cl b hs
    cases m <;> cases st <;> simp only [accum] <;> first
      | exact prog_closed cl b _
      | exact prog_onDone (prog_leaf _ _ cl b) (fun l rest _ => by
          repeat' split
          all_goals exact Nat.le_refl _)
      | exact prog_onDone (ih none _ cl b hs) (fun x rest _ => by
          split <;> exact Nat.le_refl _)
  | map k v ihk ihv =>
    intro m st cl b hs
    cases m <;> cases st <;> simp only [accum] <;> first
      | exact prog_closed cl b _
      | exact prog_onDone (prog_leaf _ _ cl b) (fun l rest _ => by
          repeat' split
          all_goals exact Nat.le_refl _)
      | exact prog_onDone (ihk none _ cl b hs.1) (fun x rest _ => Nat.le_refl _)
      | exact prog_onDone (ihv none _ cl b hs.2) (fun y rest _ => by
          split <;> exact Nat.le_refl _)
  | pair x y ihx ihy =>
    intro m st cl b hs
    cases m <;> cases st <;> simp only [accum] <;> first
      | exact prog_closed cl b _
      | exact prog_onDone (ihx none _ cl b hs.1) (fun u rest _ =>
          (prog_onDone (cl := cl) (ihy none _ cl rest hs.2) (fun w r _ => Nat.le_refl _)).within)
      | exact prog_onDone (ihy none _ cl b hs.2) (fun w r _ => Nat.le_refl _)
  | void =>
    intro m st cl b _
    cases m <;> cases st <;> simp only [accum] <;> first
      | exact prog_closed cl b _
      | exact prog_onDone (prog_leaf _ _ cl b) (fun _ rest _ => Nat.le_refl _)
  | alt c r ihc ihr =>
    intro m st cl b hs
    cases m with
    | some i =>
      cases i with
      | zero => simp only [accum]; exact ihc none st cl b hs.1
      | succ j => simp only [accum]; exact ihr (some j) st cl b hs.2
    | none =>
      cases st <;> simp only [accum] <;> first
        | exact prog_closed cl b _
        | exact prog_onDone (prog_leaf _ _ cl b) (fun tg rest _ => by
            split
            · exact Nat.le_refl _
            · exact (prog_onDone (cl := cl) (by
                split
                · exact ihc none _ cl rest hs.1
                · exact ihr (some _) _ cl rest hs.2) (fun w r' _ => Nat.le_refl _)).within)
        | exact prog_onDone (by
            split
            · exact ihc none _ cl b hs.1
            · exact ihr (some _) _ cl b hs.2) (fun w r' _ => Nat.le_refl _)

/-- A state for a payload is made only for a constructor the variant has:
any other tag is refused before a state or a payload exists for it. -/
theorem initAt_lt (t : Ty) : ∀ (i : Nat) (st : St), initAt t i = some st → i < ctors t := by
  induction t with
  | alt c r _ ihr =>
    intro i st h
    cases i with
    | zero => simp only [ctors]; omega
    | succ j =>
      simp only [initAt] at h
      have := ihr j st h
      simp only [ctors]; omega
  | _ => intro i st h; simp [initAt] at h

/-! ## A reply that arrives in parts -/

/-- The calls of `accum` after the peer has closed, with `buf` unread: the
result and the calls made in all. -/
def drain (t : Ty) : Nat → St → Bytes → Nat → Step × Nat
  | 0, st, buf, n => (.more st buf, n)
  | fuel + 1, st, buf, n =>
    match accum t none st true buf with
    | .more st' rest => drain t fuel st' rest (n + 1)
    | o => (o, n + 1)

/-- The calls allowed for after the peer has closed that read no byte: a
value sent as no bytes takes a call and no byte, and a count names a step of
them at most (twice over, for the keys and the values of a map). -/
def idleCalls : Nat := 2 * (maxStepBytes + 1)

/-- A reply that arrives in the parts `arrivals` and is then closed: one
call of `accum` after each part (an empty part is a call that finds
nothing), and then calls until one is not "more". -/
def run (t : Ty) : List Bytes → St → Bytes → Nat → Step × Nat
  | [], st, buf, n => drain t (buf.length + 1 + idleCalls) st buf n
  | a :: as, st, buf, n =>
    match accum t none st false (buf ++ a) with
    | .more st' rest => run t as st' rest (n + 1)
    | o => (o, n + 1)

def total : List Bytes → Nat
  | [] => 0
  | a :: as => a.length + total as

theorem stop_of (o : Step) (n m : Nat) (h : ∀ st' r, o ≠ .more st' r) (hm : n + 1 ≤ m) :
    (∀ st' r, ((o, n + 1) : Step × Nat).1 ≠ .more st' r) ∧ ((o, n + 1) : Step × Nat).2 ≤ m :=
  ⟨h, hm⟩

theorem drain_stops (t : Ty) (hs : Solid t) : ∀ (fuel : Nat) (st : St) (buf : Bytes) (n : Nat),
    buf.length < fuel →
    (∀ st' r, (drain t fuel st buf n).1 ≠ .more st' r) ∧
      (drain t fuel st buf n).2 ≤ n + buf.length + 1
  | 0, _, _, _, h => by omega
  | fuel + 1, st, buf, n, h => by
    have hp := accum_prog t none st true buf hs
    cases ha : accum t none st true buf with
    | more st' rest =>
      have e : drain t (fuel + 1) st buf n = drain t fuel st' rest (n + 1) := by
        simp only [drain, ha]
      rw [ha] at hp
      simp only [Prog] at hp
      have hlt : rest.length < buf.length := by
        rcases hp with hp | ⟨_, _, hf⟩
        · exact hp
        · cases hf
      have ih := drain_stops t hs fuel st' rest (n + 1) (by omega)
      rw [e]
      exact ⟨ih.1, by have := ih.2; omega⟩
    | done v rest =>
      have e : drain t (fuel + 1) st buf n = (.done v rest, n + 1) := by simp only [drain, ha]
      rw [e]; exact stop_of _ _ _ (fun _ _ hne => by cases hne) (by omega)
    | closed z =>
      have e : drain t (fuel + 1) st buf n = (.closed z, n + 1) := by simp only [drain, ha]
      rw [e]; exact stop_of _ _ _ (fun _ _ hne => by cases hne) (by omega)
    | refused rest =>
      have e : drain t (fuel + 1) st buf n = (.refused rest, n + 1) := by simp only [drain, ha]
      rw [e]; exact stop_of _ _ _ (fun _ _ hne => by cases hne) (by omega)

/-- **A reply read in parts stops.** Whatever the peer sends and however it
arrives, once the peer has closed the calls end with a value, a refusal or
a failure, and never with "more"; and there are no more calls in all than
one for each part, one for each byte left when the peer closed, and one. -/
theorem run_stops (t : Ty) (hs : Solid t) : ∀ (arrivals : List Bytes) (st : St) (buf : Bytes) (n : Nat),
    (∀ st' r, (run t arrivals st buf n).1 ≠ .more st' r) ∧
      (run t arrivals st buf n).2 ≤ n + arrivals.length + buf.length + total arrivals + 1
  | [], st, buf, n => by
    have := drain_stops t hs (buf.length + 1 + idleCalls) st buf n (by omega)
    simp only [run, total, List.length_nil]
    exact ⟨this.1, by have := this.2; omega⟩
  | a :: as, st, buf, n => by
    have hp := accum_prog t none st false (buf ++ a) hs
    cases ha : accum t none st false (buf ++ a) with
    | more st' rest =>
      have e : run t (a :: as) st buf n = run t as st' rest (n + 1) := by simp only [run, ha]
      rw [ha] at hp
      simp only [Prog, List.length_append] at hp
      have ih := run_stops t hs as st' rest (n + 1)
      rw [e]
      refine ⟨ih.1, ?_⟩
      have := ih.2
      simp only [total, List.length_cons]
      omega
    | done v rest =>
      have e : run t (a :: as) st buf n = (.done v rest, n + 1) := by simp only [run, ha]
      rw [e]; exact stop_of _ _ _ (fun _ _ hne => by cases hne) (by simp only [List.length_cons]; omega)
    | closed z =>
      have e : run t (a :: as) st buf n = (.closed z, n + 1) := by simp only [run, ha]
      rw [e]; exact stop_of _ _ _ (fun _ _ hne => by cases hne) (by simp only [List.length_cons]; omega)
    | refused rest =>
      have e : run t (a :: as) st buf n = (.refused rest, n + 1) := by simp only [run, ha]
      rw [e]; exact stop_of _ _ _ (fun _ _ hne => by cases hne) (by simp only [List.length_cons]; omega)

end HobbesCore.NetReply
