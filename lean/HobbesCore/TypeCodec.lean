/-
The bytes a type is written as, and the reading of them.

`encode` and `decodeFrom` in `lib/hobbes/lang/type.C` write a type as bytes
and read it back. Every storage file holds its types that way and every
network session sends them that way, so `decodeFrom` reads bytes that
somebody else chose.

`encode` and `decodeFrom` here follow the C++ line by line, as far as the
reading of bytes goes. What the C++ does to a description once it has read
it is left out: it refuses some (a built-in type given a representation of
its own, a tuple whose members are named out of order, two constructors of a
variant with one number and different payloads, a fixed-length array of
negative length), reads two in another form (`fileref` and `darray`), and
decodes the expression a quoted expression holds. None of that reads a byte
of the buffer, so it has no part in whether a read stays inside it.

`difftest.sh` has `decode` here and `decode` in the C++ read the same
buffers, and compares what each makes of them (`difftest/typecodec.C`).
-/

namespace HobbesCore.TypeCodec

/-- A buffer, a name, or the bytes of anything else. -/
abbrev Bytes := List UInt8

/-! ## Numbers -/

/-- The `k` bytes of a number, least first: how `write(int)`, `write(size_t)`
and the others write one (on the machines Hobbes runs on). -/
def toLE : Nat → Nat → Bytes
  | 0, _ => []
  | k + 1, v => UInt8.ofNat (v % 256) :: toLE k (v / 256)

/-- The number some bytes are, least first: `memcpy` into an integer. -/
def fromLE : Bytes → Nat
  | [] => 0
  | b :: bs => b.toNat + 256 * fromLE bs

@[simp] theorem toLE_length (k v : Nat) : (toLE k v).length = k := by
  induction k generalizing v with
  | zero => rfl
  | succ k ih => simp [toLE, ih]

/-- A number that fits in `k` bytes is read back from them. -/
theorem fromLE_toLE (k v : Nat) (h : v < 256 ^ k) : fromLE (toLE k v) = v := by
  induction k generalizing v with
  | zero => simp [toLE, fromLE]; omega
  | succ k ih =>
    have h' : v / 256 < 256 ^ k := by
      rw [Nat.div_lt_iff_lt_mul (by decide)]; rw [Nat.pow_succ] at h; exact h
    have hb : (UInt8.ofNat (v % 256)).toNat = v % 256 := by
      simp [UInt8.toNat_ofNat']
    simp [toLE, fromLE, ih _ h', hb]
    omega

/-! ## Types as they are written -/

mutual
/-- A type as its description has it. A number is the bytes that were
written, read as a number without a sign. -/
inductive Desc where
  /-- `Prim` with no representation. -/
  | prim (name : Bytes)
  /-- `Prim` with a representation. -/
  | primRep (name : Bytes) (rep : Desc)
  | opaquePtr (name : Bytes) (size : Nat) (contiguous : Bool)
  | tvar (name : Bytes)
  | tgen (i : Nat)
  | tabs (names : List Bytes) (body : Desc)
  | tapp (f : Desc) (args : Descs)
  | fixedArr (ty len : Desc)
  | arr (ty : Desc)
  | variant (ms : Members)
  | record (ms : Members)
  | func (arg res : Desc)
  | exists_ (name : Bytes) (ty : Desc)
  | recursive (name : Bytes) (ty : Desc)
  | tstring (s : Bytes)
  | tlong (v : Nat)
  /-- A quoted expression, as the bytes it is written as. -/
  | texpr (e : Bytes)
/-- The arguments of an application. -/
inductive Descs where
  | nil
  | cons (d : Desc) (ds : Descs)
/-- The constructors of a variant, each with its number, or the members of
a record, each with its offset. -/
inductive Members where
  | nil
  | cons (name : Bytes) (num : Nat) (ty : Desc) (ms : Members)
end

def Descs.length : Descs → Nat
  | .nil => 0
  | .cons _ ds => ds.length + 1

def Members.length : Members → Nat
  | .nil => 0
  | .cons _ _ _ ms => ms.length + 1

/-! ## Writing -/

/-- `write(const std::string&)`: the length, then the bytes. -/
def writeStr (s : Bytes) : Bytes := toLE 8 s.length ++ s

/-- The elements of `write(const std::vector<std::string>&)`. -/
def writeStrs : List Bytes → Bytes
  | [] => []
  | s :: ss => writeStr s ++ writeStrs ss

/-- `write(bool)`. -/
def writeBool (b : Bool) : Bytes := [if b then 1 else 0]

mutual
/-- `encode(const MonoTypePtr&, bytes*)`: `encodeMonoTypeF`. -/
def encode : Desc → Bytes
  | .prim name => toLE 4 0 ++ writeStr name ++ writeBool false
  | .primRep name rep => toLE 4 0 ++ writeStr name ++ writeBool true ++ encode rep
  | .opaquePtr name size sc => toLE 4 1 ++ writeStr name ++ toLE 4 size ++ writeBool sc
  | .tvar name => toLE 4 2 ++ writeStr name
  | .tgen i => toLE 4 3 ++ toLE 4 i
  | .fixedArr ty len => toLE 4 4 ++ encode ty ++ encode len
  | .arr ty => toLE 4 5 ++ encode ty
  | .variant ms => toLE 4 6 ++ toLE 8 ms.length ++ encodeMembers ms
  | .record ms => toLE 4 7 ++ toLE 8 ms.length ++ encodeMembers ms
  | .func a r => toLE 4 8 ++ encode a ++ encode r
  | .exists_ name ty => toLE 4 9 ++ writeStr name ++ encode ty
  | .tstring s => toLE 4 10 ++ writeStr s
  | .tlong v => toLE 4 11 ++ toLE 8 v
  | .tapp f args => toLE 4 12 ++ encode f ++ toLE 8 args.length ++ encodeDescs args
  | .recursive name ty => toLE 4 13 ++ writeStr name ++ encode ty
  | .texpr e => toLE 4 14 ++ writeStr e
  | .tabs names body => toLE 4 15 ++ toLE 8 names.length ++ writeStrs names ++ encode body
def encodeDescs : Descs → Bytes
  | .nil => []
  | .cons d ds => encode d ++ encodeDescs ds
def encodeMembers : Members → Bytes
  | .nil => []
  | .cons name num ty ms => writeStr name ++ toLE 4 num ++ encode ty ++ encodeMembers ms
end

/-! ## Reading -/

/-- Why a description is refused while it is read. -/
inductive Err where
  /-- "Encoded type information is truncated" -/
  | truncated
  /-- "Malformed monotype encoding" -/
  | malformed
  /-- "Encoded data nests more than 2000 levels deep" -/
  | tooDeep
  /-- "Invalid type encoding, element count exceeds available data"
  (`ty::decode` in `reflect.H` only: see `HobbesCore/ReflectCodec.lean`) -/
  | count
  deriving DecidableEq, Repr

/-- The `k` bytes of a buffer from `n` on. It can only be asked for with a
proof that they are all inside the buffer, and it is the only thing here
that looks at what a buffer holds. -/
def slice (inp : Bytes) (n k : Nat) (_ : n + k ≤ inp.length) : Bytes :=
  (inp.drop n).take k

theorem slice_length (inp : Bytes) (n k : Nat) (h : n + k ≤ inp.length) :
    (slice inp n k h).length = k := by
  simp [slice]; omega

/-- `ensureAvail`, the copy out of the buffer, and the step past what was
copied: what `readF<T>::read` does for a `T` of `k` bytes. -/
def readBytes (inp : Bytes) (n k : Nat) : Except Err (Bytes × Nat) :=
  if h : n ≤ inp.length ∧ k ≤ inp.length - n then
    .ok (slice inp n k (by omega), n + k)
  else .error .truncated

/-- `read<T>` for an integer `T` of `k` bytes. -/
def readNum (inp : Bytes) (n k : Nat) : Except Err (Nat × Nat) :=
  match readBytes inp n k with
  | .ok (bs, n) => .ok (fromLE bs, n)
  | .error e => .error e

/-- `read<bool>`: a byte that is not zero. -/
def readBool (inp : Bytes) (n : Nat) : Except Err (Bool × Nat) :=
  match readNum inp n 1 with
  | .ok (v, n) => .ok (v != 0, n)
  | .error e => .error e

/-- `read<std::string>`: a length, then that many bytes. -/
def readStr (inp : Bytes) (n : Nat) : Except Err (Bytes × Nat) :=
  match readNum inp n 8 with
  | .ok (sz, n) => readBytes inp n sz
  | .error e => .error e

/-- The loop of `read<std::vector<std::string>>`. -/
def readStrs (inp : Bytes) : Nat → Nat → Except Err (List Bytes × Nat)
  | 0, n => .ok ([], n)
  | c + 1, n =>
    match readStr inp n with
    | .ok (s, n) =>
      match readStrs inp c n with
      | .ok (ss, n) => .ok (s :: ss, n)
      | .error e => .error e
    | .error e => .error e

/-- The loop of `decodeTApp`, over a reader of one type. -/
def readDescs (rd : Nat → Except Err (Desc × Nat)) : Nat → Nat → Except Err (Descs × Nat)
  | 0, n => .ok (.nil, n)
  | c + 1, n =>
    match rd n with
    | .ok (d, n) =>
      match readDescs rd c n with
      | .ok (ds, n) => .ok (.cons d ds, n)
      | .error e => .error e
    | .error e => .error e

/-- The loop of `decodeVariant` and of `decodeRecord`, over a reader of one
type. -/
def readMembers (inp : Bytes) (rd : Nat → Except Err (Desc × Nat)) :
    Nat → Nat → Except Err (Members × Nat)
  | 0, n => .ok (.nil, n)
  | c + 1, n =>
    match readStr inp n with
    | .ok (name, n) =>
      match readNum inp n 4 with
      | .ok (num, n) =>
        match rd n with
        | .ok (ty, n) =>
          match readMembers inp rd c n with
          | .ok (ms, n) => .ok (.cons name num ty ms, n)
          | .error e => .error e
        | .error e => .error e
      | .error e => .error e
    | .error e => .error e

/-- `decodeFrom`, with the levels of nesting it may still go down
(`decodeNesting`) as its first number and its place in the buffer as its
second. It gives the type and the place after it. -/
def decodeFrom (inp : Bytes) : Nat → Nat → Except Err (Desc × Nat)
  | 0, _ => .error .tooDeep
  | fuel + 1, n =>
    match readNum inp n 4 with
    | .error e => .error e
    | .ok (tag, n) =>
      match tag with
      | 0 =>
        match readStr inp n with
        | .error e => .error e
        | .ok (name, n) =>
          match readBool inp n with
          | .error e => .error e
          | .ok (false, n) => .ok (.prim name, n)
          | .ok (true, n) =>
            match decodeFrom inp fuel n with
            | .error e => .error e
            | .ok (rep, n) => .ok (.primRep name rep, n)
      | 1 =>
        match readStr inp n with
        | .error e => .error e
        | .ok (name, n) =>
          match readNum inp n 4 with
          | .error e => .error e
          | .ok (sz, n) =>
            match readBool inp n with
            | .error e => .error e
            | .ok (sc, n) => .ok (.opaquePtr name sz sc, n)
      | 2 =>
        match readStr inp n with
        | .error e => .error e
        | .ok (name, n) => .ok (.tvar name, n)
      | 3 =>
        match readNum inp n 4 with
        | .error e => .error e
        | .ok (i, n) => .ok (.tgen i, n)
      | 4 =>
        match decodeFrom inp fuel n with
        | .error e => .error e
        | .ok (ty, n) =>
          match decodeFrom inp fuel n with
          | .error e => .error e
          | .ok (len, n) => .ok (.fixedArr ty len, n)
      | 5 =>
        match decodeFrom inp fuel n with
        | .error e => .error e
        | .ok (ty, n) => .ok (.arr ty, n)
      | 6 =>
        match readNum inp n 8 with
        | .error e => .error e
        | .ok (c, n) =>
          match readMembers inp (decodeFrom inp fuel) c n with
          | .error e => .error e
          | .ok (ms, n) => .ok (.variant ms, n)
      | 7 =>
        match readNum inp n 8 with
        | .error e => .error e
        | .ok (c, n) =>
          match readMembers inp (decodeFrom inp fuel) c n with
          | .error e => .error e
          | .ok (ms, n) => .ok (.record ms, n)
      | 8 =>
        match decodeFrom inp fuel n with
        | .error e => .error e
        | .ok (a, n) =>
          match decodeFrom inp fuel n with
          | .error e => .error e
          | .ok (r, n) => .ok (.func a r, n)
      | 9 =>
        match readStr inp n with
        | .error e => .error e
        | .ok (name, n) =>
          match decodeFrom inp fuel n with
          | .error e => .error e
          | .ok (ty, n) => .ok (.exists_ name ty, n)
      | 10 =>
        match readStr inp n with
        | .error e => .error e
        | .ok (s, n) => .ok (.tstring s, n)
      | 11 =>
        match readNum inp n 8 with
        | .error e => .error e
        | .ok (v, n) => .ok (.tlong v, n)
      | 12 =>
        match decodeFrom inp fuel n with
        | .error e => .error e
        | .ok (f, n) =>
          match readNum inp n 8 with
          | .error e => .error e
          | .ok (c, n) =>
            match readDescs (decodeFrom inp fuel) c n with
            | .error e => .error e
            | .ok (args, n) => .ok (.tapp f args, n)
      | 13 =>
        match readStr inp n with
        | .error e => .error e
        | .ok (name, n) =>
          match decodeFrom inp fuel n with
          | .error e => .error e
          | .ok (ty, n) => .ok (.recursive name ty, n)
      | 14 =>
        match readStr inp n with
        | .error e => .error e
        | .ok (e, n) => .ok (.texpr e, n)
      | 15 =>
        match readNum inp n 8 with
        | .error e => .error e
        | .ok (c, n) =>
          match readStrs inp c n with
          | .error e => .error e
          | .ok (names, n) =>
            match decodeFrom inp fuel n with
            | .error e => .error e
            | .ok (body, n) => .ok (.tabs names body, n)
      | _ => .error .malformed

/-- `maxDecodeNesting`. -/
def maxDecodeNesting : Nat := 2000

/-- `decode(const std::vector<unsigned char>&)`: the type at the start of a
buffer. -/
def decode (inp : Bytes) : Except Err Desc :=
  match decodeFrom inp maxDecodeNesting 0 with
  | .ok (t, _) => .ok t
  | .error e => .error e

/-! ## A read stays inside the buffer -/

theorem readBytes_ok {inp : Bytes} {n k : Nat} {bs : Bytes} {n' : Nat}
    (h : readBytes inp n k = .ok (bs, n')) : n' = n + k ∧ n' ≤ inp.length ∧ bs.length = k := by
  unfold readBytes at h
  split at h
  · rename_i hh
    injection h with h; injection h with h1 h2
    subst h1 h2
    exact ⟨rfl, by omega, slice_length ..⟩
  · cases h

theorem readNum_ok {inp : Bytes} {n k v n' : Nat}
    (h : readNum inp n k = .ok (v, n')) : n' = n + k ∧ n' ≤ inp.length := by
  unfold readNum at h
  split at h
  · rename_i bs m hb
    injection h with h; injection h with _ h2
    subst h2
    exact ⟨(readBytes_ok hb).1, (readBytes_ok hb).2.1⟩
  · cases h

theorem readBool_ok {inp : Bytes} {n : Nat} {b : Bool} {n' : Nat}
    (h : readBool inp n = .ok (b, n')) : n' = n + 1 ∧ n' ≤ inp.length := by
  unfold readBool at h
  split at h
  · rename_i v m hb
    injection h with h; injection h with _ h2
    subst h2
    exact readNum_ok hb
  · cases h

theorem readStr_ok {inp : Bytes} {n : Nat} {s : Bytes} {n' : Nat}
    (h : readStr inp n = .ok (s, n')) : n' = n + 8 + s.length ∧ n' ≤ inp.length := by
  unfold readStr at h
  split at h
  · rename_i sz m hb
    have h1 := readNum_ok hb
    have h2 := readBytes_ok h
    exact ⟨by omega, h2.2.1⟩
  · cases h

theorem readStrs_ok {inp : Bytes} {c n : Nat} {ss : List Bytes} {n' : Nat}
    (h : readStrs inp c n = .ok (ss, n')) (hn : n ≤ inp.length) :
    n + 8 * c ≤ n' ∧ n' ≤ inp.length ∧ ss.length = c := by
  induction c generalizing n ss with
  | zero =>
    simp [readStrs] at h
    obtain ⟨h1, h2⟩ := h; subst h1 h2; simp; exact hn
  | succ c ih =>
    unfold readStrs at h
    split at h
    · rename_i s m hs
      split at h
      · rename_i ss' m' hss
        injection h with h; injection h with h1 h2
        subst h1 h2
        have a := readStr_ok hs
        have b := ih hss a.2
        refine ⟨by omega, b.2.1, by simp [b.2.2]⟩
      · cases h
    · cases h

/-- What a reader of one type has to do for the loops over it to stay
inside the buffer: end inside it, at least four bytes on. -/
def Advances (inp : Bytes) (rd : Nat → Except Err (Desc × Nat)) : Prop :=
  ∀ n d n', rd n = .ok (d, n') → n + 4 ≤ n' ∧ n' ≤ inp.length

theorem readDescs_ok {inp : Bytes} {rd : Nat → Except Err (Desc × Nat)} (hrd : Advances inp rd)
    {c n : Nat} {ds : Descs} {n' : Nat}
    (h : readDescs rd c n = .ok (ds, n')) (hn : n ≤ inp.length) :
    n + 4 * c ≤ n' ∧ n' ≤ inp.length ∧ ds.length = c := by
  induction c generalizing n ds with
  | zero =>
    simp [readDescs] at h
    obtain ⟨h1, h2⟩ := h; subst h1 h2; simp [Descs.length]; exact hn
  | succ c ih =>
    unfold readDescs at h
    split at h
    · rename_i d m hd
      split at h
      · rename_i ds' m' hds
        injection h with h; injection h with h1 h2
        subst h1 h2
        have a := hrd _ _ _ hd
        have b := ih hds a.2
        refine ⟨by omega, b.2.1, by simp [Descs.length, b.2.2]⟩
      · cases h
    · cases h

theorem readMembers_ok {inp : Bytes} {rd : Nat → Except Err (Desc × Nat)} (hrd : Advances inp rd)
    {c n : Nat} {ms : Members} {n' : Nat}
    (h : readMembers inp rd c n = .ok (ms, n')) (hn : n ≤ inp.length) :
    n + 16 * c ≤ n' ∧ n' ≤ inp.length ∧ ms.length = c := by
  induction c generalizing n ms with
  | zero =>
    simp [readMembers] at h
    obtain ⟨h1, h2⟩ := h; subst h1 h2; simp [Members.length]; exact hn
  | succ c ih =>
    unfold readMembers at h
    split at h
    · rename_i name m hname
      split at h
      · rename_i num m2 hnum
        split at h
        · rename_i ty m3 hty
          split at h
          · rename_i ms' m4 hms
            injection h with h; injection h with h1 h2
            subst h1 h2
            have a := readStr_ok hname
            have b := readNum_ok hnum
            have c' := hrd _ _ _ hty
            have d := ih hms c'.2
            refine ⟨by omega, d.2.1, by simp [Members.length, d.2.2]⟩
          · cases h
        · cases h
      · cases h
    · cases h

/-- Turns every read that is known to have given something into what that
says about where it ended. -/
local macro "reads" ih:ident : tactic => `(tactic| (
  repeat (first
    | (have h := readStr_ok ‹readStr _ _ = Except.ok _›; clear ‹readStr _ _ = Except.ok _›)
    | (have h := readNum_ok ‹readNum _ _ _ = Except.ok _›; clear ‹readNum _ _ _ = Except.ok _›)
    | (have h := readBool_ok ‹readBool _ _ = Except.ok _›; clear ‹readBool _ _ = Except.ok _›)
    | (have h := $ih _ _ _ ‹decodeFrom _ _ _ = Except.ok _›; clear ‹decodeFrom _ _ _ = Except.ok _›)
    | (have h := fun hn => readStrs_ok ‹readStrs _ _ _ = Except.ok _› hn
       clear ‹readStrs _ _ _ = Except.ok _›)
    | (have h := fun hn => readDescs_ok $ih ‹readDescs _ _ _ = Except.ok _› hn
       clear ‹readDescs _ _ _ = Except.ok _›)
    | (have h := fun hn => readMembers_ok $ih ‹readMembers _ _ _ _ = Except.ok _› hn
       clear ‹readMembers _ _ _ _ = Except.ok _›))))

/-- **Reading a type stays inside the buffer.** Whatever the bytes are and
wherever the reading starts, if it gives a type then it ends inside the
buffer, at least four bytes on from where it started. -/
theorem decodeFrom_advances (inp : Bytes) (fuel : Nat) : Advances inp (decodeFrom inp fuel) := by
  induction fuel with
  | zero => intro n d n' h; cases h
  | succ fuel ih =>
    intro n d n' h
    unfold decodeFrom at h
    split at h
    · cases h
    · repeat' split at h
      all_goals first
        | cases h; done
        | (injection h with h; injection h with _ h2; subst h2
           reads ih
           omega)

/-- **A count that the buffer has no room for is refused.** Each loop of
the reader goes round as many times as a number in the bytes says, and that
number can be anything. If the loop ends with what it read, the buffer held
at least four bytes for each time round, so the loop went round no more
times than a quarter of the bytes that were left. -/
theorem readDescs_count {inp : Bytes} {fuel c n : Nat} {ds : Descs} {n' : Nat}
    (h : readDescs (decodeFrom inp fuel) c n = .ok (ds, n')) (hn : n ≤ inp.length) :
    4 * c ≤ inp.length - n := by
  have := readDescs_ok (decodeFrom_advances inp fuel) h hn
  omega

theorem readMembers_count {inp : Bytes} {fuel c n : Nat} {ms : Members} {n' : Nat}
    (h : readMembers inp (decodeFrom inp fuel) c n = .ok (ms, n')) (hn : n ≤ inp.length) :
    16 * c ≤ inp.length - n := by
  have := readMembers_ok (decodeFrom_advances inp fuel) h hn
  omega

theorem readStrs_count {inp : Bytes} {c n : Nat} {ss : List Bytes} {n' : Nat}
    (h : readStrs inp c n = .ok (ss, n')) (hn : n ≤ inp.length) :
    8 * c ≤ inp.length - n := by
  have := readStrs_ok h hn
  omega

/-! ## What was written is read back -/

mutual
/-- How many levels deep a type nests: how many calls of `decodeFrom`, one
inside another, reading it takes. -/
def Desc.depth : Desc → Nat
  | .prim _ | .opaquePtr _ _ _ | .tvar _ | .tgen _ | .tstring _ | .tlong _ | .texpr _ => 1
  | .primRep _ t | .arr t | .exists_ _ t | .recursive _ t | .tabs _ t => t.depth + 1
  | .fixedArr a b | .func a b => max a.depth b.depth + 1
  | .tapp f args => max f.depth args.depth + 1
  | .variant ms | .record ms => ms.depth + 1
def Descs.depth : Descs → Nat
  | .nil => 0
  | .cons d ds => max d.depth ds.depth
def Members.depth : Members → Nat
  | .nil => 0
  | .cons _ _ t ms => max t.depth ms.depth
end

mutual
/-- Every number in the type fits the bytes it is written in: a length or a
count in eight, the others in four. (In C++ they do: they are a `size_t`, an
`int`, an `unsigned int` and a `long`.) -/
def Desc.Fits : Desc → Prop
  | .prim name | .tvar name | .tstring name | .texpr name => name.length < 256 ^ 8
  | .primRep name t | .exists_ name t | .recursive name t => name.length < 256 ^ 8 ∧ t.Fits
  | .opaquePtr name size _ => name.length < 256 ^ 8 ∧ size < 256 ^ 4
  | .tgen i => i < 256 ^ 4
  | .tlong v => v < 256 ^ 8
  | .arr t => t.Fits
  | .fixedArr a b | .func a b => a.Fits ∧ b.Fits
  | .tapp f args => f.Fits ∧ args.length < 256 ^ 8 ∧ args.Fits
  | .variant ms | .record ms => ms.length < 256 ^ 8 ∧ ms.Fits
  | .tabs names t => names.length < 256 ^ 8 ∧ (∀ s ∈ names, s.length < 256 ^ 8) ∧ t.Fits
def Descs.Fits : Descs → Prop
  | .nil => True
  | .cons d ds => d.Fits ∧ ds.Fits
def Members.Fits : Members → Prop
  | .nil => True
  | .cons name num t ms => name.length < 256 ^ 8 ∧ num < 256 ^ 4 ∧ t.Fits ∧ ms.Fits
end

/-- The buffer holds `s` from `n` on, and nothing after it. -/
structure At (inp : Bytes) (n : Nat) (s : Bytes) : Prop where
  le : n ≤ inp.length
  eq : inp.drop n = s

theorem At.bytes {inp : Bytes} {n : Nat} {bs rest : Bytes} (h : At inp n (bs ++ rest)) :
    ∃ n', readBytes inp n bs.length = .ok (bs, n') ∧ At inp n' rest := by
  have hl : inp.length - n = bs.length + rest.length := by
    have := congrArg List.length h.eq
    simpa using this
  have hle := h.le
  refine ⟨n + bs.length, ?_, ⟨by omega, ?_⟩⟩
  · have hc : n ≤ inp.length ∧ bs.length ≤ inp.length - n := ⟨hle, by omega⟩
    simp [readBytes, hc, slice, h.eq]
  · rw [← List.drop_drop, h.eq]; simp

theorem At.num {inp : Bytes} {n k v : Nat} {rest : Bytes}
    (h : At inp n (toLE k v ++ rest)) (hv : v < 256 ^ k) :
    ∃ n', readNum inp n k = .ok (v, n') ∧ At inp n' rest := by
  obtain ⟨n', e, h'⟩ := h.bytes
  rw [toLE_length] at e
  exact ⟨n', by simp [readNum, e, fromLE_toLE k v hv], h'⟩

theorem At.bool {inp : Bytes} {n : Nat} {b : Bool} {rest : Bytes}
    (h : At inp n (writeBool b ++ rest)) :
    ∃ n', readBool inp n = .ok (b, n') ∧ At inp n' rest := by
  have h1 : At inp n (toLE 1 (if b then 1 else 0) ++ rest) := by
    cases b <;> simpa [writeBool, toLE] using h
  obtain ⟨n', e, h'⟩ := h1.num (by cases b <;> decide)
  exact ⟨n', by cases b <;> simp_all [readBool], h'⟩

theorem At.str {inp : Bytes} {n : Nat} {s rest : Bytes}
    (h : At inp n (writeStr s ++ rest)) (hs : s.length < 256 ^ 8) :
    ∃ n', readStr inp n = .ok (s, n') ∧ At inp n' rest := by
  have h1 : At inp n (toLE 8 s.length ++ (s ++ rest)) := by
    simpa [writeStr, List.append_assoc] using h
  obtain ⟨n1, e1, h2⟩ := h1.num hs
  obtain ⟨n2, e2, h3⟩ := h2.bytes
  exact ⟨n2, by simp [readStr, e1, e2], h3⟩

theorem At.strs {inp : Bytes} : ∀ (ss : List Bytes) {n : Nat} {rest : Bytes},
    At inp n (writeStrs ss ++ rest) → (∀ s ∈ ss, s.length < 256 ^ 8) →
    ∃ n', readStrs inp ss.length n = .ok (ss, n') ∧ At inp n' rest
  | [], n, rest, h, _ => ⟨n, by simp [readStrs], by simpa [writeStrs] using h⟩
  | s :: ss, n, rest, h, hs => by
    have h1 : At inp n (writeStr s ++ (writeStrs ss ++ rest)) := by
      simpa [writeStrs, List.append_assoc] using h
    obtain ⟨n1, e1, h2⟩ := h1.str (hs s (by simp))
    obtain ⟨n2, e2, h3⟩ := At.strs ss h2 (fun t ht => hs t (by simp [ht]))
    exact ⟨n2, by simp [readStrs, e1, e2], h3⟩

mutual
theorem decodeFrom_encode_at {inp : Bytes} : ∀ (t : Desc) (fuel n : Nat) (rest : Bytes),
    t.depth ≤ fuel → t.Fits → At inp n (encode t ++ rest) →
    ∃ n', decodeFrom inp fuel n = .ok (t, n') ∧ At inp n' rest
  | t, 0, _, _, hd, _, _ => by
    cases t <;> simp [Desc.depth] at hd
  | .prim name, fuel + 1, n, rest, _, hf, h => by
    simp only [encode, List.append_assoc] at h
    simp only [Desc.Fits] at hf
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := h.str hf
    obtain ⟨_, e3, h⟩ := h.bool
    exact ⟨_, by simp [decodeFrom, e1, e2, e3], h⟩
  | .primRep name rep, fuel + 1, n, rest, hd, hf, h => by
    simp only [encode, List.append_assoc] at h
    simp only [Desc.Fits] at hf
    simp [Desc.depth] at hd
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := h.str hf.1
    obtain ⟨_, e3, h⟩ := h.bool
    obtain ⟨_, e4, h⟩ := decodeFrom_encode_at rep fuel _ _ hd hf.2 h
    exact ⟨_, by simp [decodeFrom, e1, e2, e3, e4], h⟩
  | .opaquePtr name size sc, fuel + 1, n, rest, _, hf, h => by
    simp only [encode, List.append_assoc] at h
    simp only [Desc.Fits] at hf
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := h.str hf.1
    obtain ⟨_, e3, h⟩ := h.num hf.2
    obtain ⟨_, e4, h⟩ := h.bool
    exact ⟨_, by simp [decodeFrom, e1, e2, e3, e4], h⟩
  | .tvar name, fuel + 1, n, rest, _, hf, h => by
    simp only [encode, List.append_assoc] at h
    simp only [Desc.Fits] at hf
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := h.str hf
    exact ⟨_, by simp [decodeFrom, e1, e2], h⟩
  | .tgen i, fuel + 1, n, rest, _, hf, h => by
    simp only [encode, List.append_assoc] at h
    simp only [Desc.Fits] at hf
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := h.num hf
    exact ⟨_, by simp [decodeFrom, e1, e2], h⟩
  | .tabs names body, fuel + 1, n, rest, hd, hf, h => by
    simp only [encode, List.append_assoc] at h
    simp only [Desc.Fits] at hf
    simp [Desc.depth] at hd
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := h.num hf.1
    obtain ⟨_, e3, h⟩ := At.strs names h hf.2.1
    obtain ⟨_, e4, h⟩ := decodeFrom_encode_at body fuel _ _ hd hf.2.2 h
    exact ⟨_, by simp [decodeFrom, e1, e2, e3, e4], h⟩
  | .tapp f args, fuel + 1, n, rest, hd, hf, h => by
    simp only [encode, List.append_assoc] at h
    simp only [Desc.Fits] at hf
    simp [Desc.depth, Nat.max_le] at hd
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := decodeFrom_encode_at f fuel _ _ hd.1 hf.1 h
    obtain ⟨_, e3, h⟩ := h.num hf.2.1
    obtain ⟨_, e4, h⟩ := readDescs_encode_at args fuel _ _ hd.2 hf.2.2 h
    exact ⟨_, by simp [decodeFrom, e1, e2, e3, e4], h⟩
  | .fixedArr a b, fuel + 1, n, rest, hd, hf, h => by
    simp only [encode, List.append_assoc] at h
    simp only [Desc.Fits] at hf
    simp [Desc.depth, Nat.max_le] at hd
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := decodeFrom_encode_at a fuel _ _ hd.1 hf.1 h
    obtain ⟨_, e3, h⟩ := decodeFrom_encode_at b fuel _ _ hd.2 hf.2 h
    exact ⟨_, by simp [decodeFrom, e1, e2, e3], h⟩
  | .arr a, fuel + 1, n, rest, hd, hf, h => by
    simp only [encode, List.append_assoc] at h
    simp only [Desc.Fits] at hf
    simp [Desc.depth] at hd
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := decodeFrom_encode_at a fuel _ _ hd hf h
    exact ⟨_, by simp [decodeFrom, e1, e2], h⟩
  | .variant ms, fuel + 1, n, rest, hd, hf, h => by
    simp only [encode, List.append_assoc] at h
    simp only [Desc.Fits] at hf
    simp [Desc.depth] at hd
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := h.num hf.1
    obtain ⟨_, e3, h⟩ := readMembers_encode_at ms fuel _ _ hd hf.2 h
    exact ⟨_, by simp [decodeFrom, e1, e2, e3], h⟩
  | .record ms, fuel + 1, n, rest, hd, hf, h => by
    simp only [encode, List.append_assoc] at h
    simp only [Desc.Fits] at hf
    simp [Desc.depth] at hd
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := h.num hf.1
    obtain ⟨_, e3, h⟩ := readMembers_encode_at ms fuel _ _ hd hf.2 h
    exact ⟨_, by simp [decodeFrom, e1, e2, e3], h⟩
  | .func a b, fuel + 1, n, rest, hd, hf, h => by
    simp only [encode, List.append_assoc] at h
    simp only [Desc.Fits] at hf
    simp [Desc.depth, Nat.max_le] at hd
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := decodeFrom_encode_at a fuel _ _ hd.1 hf.1 h
    obtain ⟨_, e3, h⟩ := decodeFrom_encode_at b fuel _ _ hd.2 hf.2 h
    exact ⟨_, by simp [decodeFrom, e1, e2, e3], h⟩
  | .exists_ name a, fuel + 1, n, rest, hd, hf, h => by
    simp only [encode, List.append_assoc] at h
    simp only [Desc.Fits] at hf
    simp [Desc.depth] at hd
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := h.str hf.1
    obtain ⟨_, e3, h⟩ := decodeFrom_encode_at a fuel _ _ hd hf.2 h
    exact ⟨_, by simp [decodeFrom, e1, e2, e3], h⟩
  | .recursive name a, fuel + 1, n, rest, hd, hf, h => by
    simp only [encode, List.append_assoc] at h
    simp only [Desc.Fits] at hf
    simp [Desc.depth] at hd
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := h.str hf.1
    obtain ⟨_, e3, h⟩ := decodeFrom_encode_at a fuel _ _ hd hf.2 h
    exact ⟨_, by simp [decodeFrom, e1, e2, e3], h⟩
  | .tstring s, fuel + 1, n, rest, _, hf, h => by
    simp only [encode, List.append_assoc] at h
    simp only [Desc.Fits] at hf
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := h.str hf
    exact ⟨_, by simp [decodeFrom, e1, e2], h⟩
  | .tlong v, fuel + 1, n, rest, _, hf, h => by
    simp only [encode, List.append_assoc] at h
    simp only [Desc.Fits] at hf
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := h.num hf
    exact ⟨_, by simp [decodeFrom, e1, e2], h⟩
  | .texpr e, fuel + 1, n, rest, _, hf, h => by
    simp only [encode, List.append_assoc] at h
    simp only [Desc.Fits] at hf
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := h.str hf
    exact ⟨_, by simp [decodeFrom, e1, e2], h⟩
theorem readDescs_encode_at {inp : Bytes} : ∀ (ds : Descs) (fuel n : Nat) (rest : Bytes),
    ds.depth ≤ fuel → ds.Fits → At inp n (encodeDescs ds ++ rest) →
    ∃ n', readDescs (decodeFrom inp fuel) ds.length n = .ok (ds, n') ∧ At inp n' rest
  | .nil, fuel, n, rest, _, _, h =>
    ⟨n, by simp [readDescs, Descs.length], by simpa [encodeDescs] using h⟩
  | .cons d ds, fuel, n, rest, hd, hf, h => by
    simp only [encodeDescs, List.append_assoc] at h
    simp only [Descs.Fits] at hf
    simp [Descs.depth, Nat.max_le] at hd
    obtain ⟨_, e1, h⟩ := decodeFrom_encode_at d fuel _ _ hd.1 hf.1 h
    obtain ⟨_, e2, h⟩ := readDescs_encode_at ds fuel _ _ hd.2 hf.2 h
    exact ⟨_, by simp [readDescs, Descs.length, e1, e2], h⟩
theorem readMembers_encode_at {inp : Bytes} : ∀ (ms : Members) (fuel n : Nat) (rest : Bytes),
    ms.depth ≤ fuel → ms.Fits → At inp n (encodeMembers ms ++ rest) →
    ∃ n', readMembers inp (decodeFrom inp fuel) ms.length n = .ok (ms, n') ∧ At inp n' rest
  | .nil, fuel, n, rest, _, _, h =>
    ⟨n, by simp [readMembers, Members.length], by simpa [encodeMembers] using h⟩
  | .cons name num t ms, fuel, n, rest, hd, hf, h => by
    simp only [encodeMembers, List.append_assoc] at h
    simp only [Members.Fits] at hf
    simp [Members.depth, Nat.max_le] at hd
    obtain ⟨_, e1, h⟩ := h.str hf.1
    obtain ⟨_, e2, h⟩ := h.num hf.2.1
    obtain ⟨_, e3, h⟩ := decodeFrom_encode_at t fuel _ _ hd.1 hf.2.2.1 h
    obtain ⟨_, e4, h⟩ := readMembers_encode_at ms fuel _ _ hd.2 hf.2.2.2 h
    exact ⟨_, by simp [readMembers, Members.length, e1, e2, e3, e4], h⟩
end

/-- **Reading what `encode` wrote gives the type back**, wherever in a buffer
it was written and whatever follows it, and the reading ends where the type's
bytes end. The type has to nest no deeper than the reader will go. -/
theorem decodeFrom_encode (pre rest : Bytes) (t : Desc) (fuel : Nat)
    (hd : t.depth ≤ fuel) (hf : t.Fits) :
    decodeFrom (pre ++ encode t ++ rest) fuel pre.length
      = .ok (t, pre.length + (encode t).length) := by
  have h : At (pre ++ encode t ++ rest) pre.length (encode t ++ rest) :=
    ⟨by simp, by simp [List.append_assoc]⟩
  obtain ⟨n', e, h'⟩ := decodeFrom_encode_at t fuel _ _ hd hf h
  have hl := congrArg List.length h'.eq
  have hle := h'.le
  simp at hl hle
  have : n' = pre.length + (encode t).length := by omega
  rw [e, this]

/-- **`decode (encode t) = t`**, for a type that nests no more than 2000
levels deep. Bytes after it make no difference. -/
theorem decode_encode (t : Desc) (rest : Bytes) (hd : t.depth ≤ maxDecodeNesting) (hf : t.Fits) :
    decode (encode t ++ rest) = .ok t := by
  have := decodeFrom_encode [] rest t maxDecodeNesting hd hf
  simp at this
  simp [decode, this]

/-- A type that nests deeper is refused for that and nothing else. -/
theorem decodeFrom_zero (inp : Bytes) (n : Nat) : decodeFrom inp 0 n = .error .tooDeep := rfl

end HobbesCore.TypeCodec
