/-
The readers of the values stored in a storage file: `mapFileDataInFile`,
`mapStoredSeq`, `mapStoredArray` and `rseries` in `include/hobbes/fregion.H`,
and `unsafeLoad`, `unsafeLoadArray` and `unsafeLoadDArray` in
`lib/hobbes/db/file.C`.

`FRegion.lean` has the three checks an offset or a count read from a file
goes through. Here are the readers that make them: each takes a place in the
file that came from a binding or from inside the file, and maps some of the
file's bytes. Each is written as a function of the file's bytes that gives
either the refusal or the ranges it maps, in the order it maps them. The
bytes of a range are asked of the file one by one, and a range with a byte
the file does not have is the refusal `ensureDataInFile` makes: the model
has no other way to a byte. The file's size is the number of its bytes,
taken once.
-/
import HobbesCore.FRegion
import HobbesCore.NetFrame

namespace HobbesCore.FRegion

open TypeCodec (Bytes fromLE)
open NetFrame (Reads Within Within_append)

/-- Why a reader of a stored value refuses. -/
inductive Refusal where
  /-- `ensureDataInFile`: `sz` bytes at `off` are not all in the file. -/
  | data (off sz : Nat)
  /-- `ensureCountInFile`: `n` values of `esz` bytes at `pos`. -/
  | count (pos esz n : Nat)
  /-- A capacity too small to hold its own word and the length. -/
  | capacity (cap : Nat)
  /-- A length past the capacity it is stored in. -/
  | length (len : Nat)
  /-- `batchByteCount`: a batch whose size in bytes does not fit a word. -/
  | batchSize
  /-- A batch that counts more values than a batch holds. -/
  | batchCount (claimed : Nat)
  /-- More nodes walked than the file has room for. -/
  | cycle
  deriving DecidableEq, Repr

/-- The next `k` bytes, each asked for, or nothing if one is not there. -/
def readFrom : Bytes → Nat → Option Bytes
  | _, 0 => some []
  | [], _ + 1 => none
  | x :: xs, k + 1 => (readFrom xs k).map (x :: ·)

theorem readFrom_some : ∀ (l : Bytes) (k : Nat) (bs : Bytes), readFrom l k = some bs → k ≤ l.length
  | _, 0, _, _ => Nat.zero_le _
  | [], k + 1, _, h => by simp [readFrom] at h
  | x :: xs, k + 1, bs, h => by
    cases hr : readFrom xs k with
    | none => simp [readFrom, hr] at h
    | some ys => have := readFrom_some xs k ys hr; simp only [List.length_cons]; omega

theorem readFrom_of_le : ∀ (l : Bytes) (k : Nat), k ≤ l.length → ∃ bs, readFrom l k = some bs
  | l, 0, _ => ⟨[], by cases l <;> rfl⟩
  | [], k + 1, h => by simp at h
  | x :: xs, k + 1, h => by
    obtain ⟨bs, hb⟩ := readFrom_of_le xs k (by simpa using h)
    exact ⟨x :: bs, by simp [readFrom, hb]⟩

/-- `mapFileDataInFile` and what is then read through the pointer: the `sz`
bytes at `off`, or the refusal if the file does not have them all. -/
def mapBytes (fb : Bytes) (off sz : Nat) : Except Refusal Bytes :=
  match readFrom (fb.drop off) sz with
  | some bs => .ok bs
  | none => .error (.data off sz)

theorem mapBytes_ok {fb : Bytes} {off sz : Nat} {bs : Bytes} (h : mapBytes fb off sz = .ok bs)
    (hz : 0 < sz) : off + sz ≤ fb.length := by
  unfold mapBytes at h
  split at h
  · rename_i hr
    have := readFrom_some _ _ _ hr
    simp only [List.length_drop] at this
    omega
  · cases h

/-- **The bytes are all there exactly when `ensureDataInFile` lets the range
by**: the model's read and the code's check refuse the same ranges. -/
theorem mapBytes_iff (fb : Bytes) (off sz : Nat) (hz : 0 < sz) :
    (∃ bs, mapBytes fb off sz = .ok bs) ↔ dataInFile fb.length off sz = true := by
  rw [dataInFile_iff]
  constructor
  · intro ⟨bs, h⟩
    exact mapBytes_ok h hz
  · intro h
    obtain ⟨bs, hb⟩ := readFrom_of_le (fb.drop off) sz (by simp only [List.length_drop]; omega)
    exact ⟨bs, by simp [mapBytes, hb]⟩

/-- A word the file is asked for: mapped, read, and unmapped. -/
def storedWord (fb : Bytes) (pos : Nat) : Except Refusal Nat :=
  match mapBytes fb pos 8 with
  | .error e => .error e
  | .ok bs => .ok (fromLE bs)

theorem storedWord_ok {fb : Bytes} {pos n : Nat} (h : storedWord fb pos = .ok n) :
    pos + 8 ≤ fb.length := by
  unfold storedWord at h
  split at h
  · cases h
  · rename_i hb
    exact mapBytes_ok hb (by omega)

/-! ## A value of a fixed size, and arrays -/

/-- `reader::unsafeLoad(pos, datasz)` and `fileref<T>::load`: a value of
`sz` bytes at `pos` is mapped, and nothing of it is read. -/
def loadValue (fb : Bytes) (pos sz : Nat) : Except Refusal Reads :=
  if dataInFile fb.length pos sz then .ok [(pos, sz)] else .error (.data pos sz)

/-- `mapStoredArray` and `reader::unsafeLoadArray` (`whole`), and
`mapStoredSeq`: the count at `pos` is read and held to what the file has
room for behind it, and then the count and the values are mapped as one
block, or the values alone. -/
def loadCounted (fb : Bytes) (ro whole : Bool) (pos esz : Nat) : Except Refusal Reads :=
  match storedWord fb pos with
  | .error e => .error e
  | .ok n =>
    if countInFile ro fb.length (pos + 8) esz n then
      .ok [(pos, 8), if whole then (pos, 8 + n * esz) else (pos + 8, n * esz)]
    else .error (.count (pos + 8) esz n)

/-- `reader::unsafeLoadDArray`: the capacity at `pos` counts its own word
and the length behind it; what is behind the capacity is mapped, the length
is read out of that, and it is held to what the capacity has room for. -/
def loadDArray (fb : Bytes) (ro : Bool) (pos esz : Nat) : Except Refusal Reads :=
  match storedWord fb pos with
  | .error e => .error e
  | .ok cap =>
    if cap < 16 then .error (.capacity cap)
    else
      match mapBytes fb (pos + 8) (cap - 8) with
      | .error e => .error e
      | .ok bs =>
        if esz = 0 then
          if countInFile ro fb.length (pos + 16) 0 (fromLE (bs.take 8)) then
            .ok [(pos, 8), (pos + 8, cap - 8)]
          else .error (.count (pos + 16) 0 (fromLE (bs.take 8)))
        else if fromLE (bs.take 8) > (cap - 16) / esz then .error (.length (fromLE (bs.take 8)))
        else .ok [(pos, 8), (pos + 8, cap - 8)]

/-- **A value that is mapped is inside the file**, wherever it is said to
be. -/
theorem loadValue_within (fb : Bytes) (pos sz : Nat) (r : Reads)
    (h : loadValue fb pos sz = .ok r) : Within fb r := by
  unfold loadValue at h
  split at h
  · rename_i hd
    injection h with h; subst h
    exact ⟨(dataInFile_iff _ _ _).mp hd, trivial⟩
  · cases h

/-- A count that passes, behind a word that is in the file, has its values
in the file too. -/
theorem count_block (ro : Bool) (fs pos esz n : Nat) (hp : pos + 8 ≤ fs)
    (h : countInFile ro fs (pos + 8) esz n = true) : pos + 8 + n * esz ≤ fs := by
  rcases Nat.eq_zero_or_pos esz with he | he
  · subst he
    simp only [Nat.mul_zero, Nat.add_zero]
    exact hp
  · have he' : esz ≠ 0 := by omega
    simp only [countInFile, he', false_and, if_false, Bool.and_eq_true, decide_eq_true_eq] at h
    have h2 : n * esz ≤ fs - (pos + 8) :=
      Nat.le_trans (Nat.mul_le_mul_right _ h.2) (Nat.div_mul_le_self _ _)
    omega

/-- **An array or a sequence that is mapped is inside the file**: its count,
and its values with or without the count, for every file and every place.
So the check made of the block after the multiplication refuses nothing the
count's check let by. -/
theorem loadCounted_within (fb : Bytes) (ro whole : Bool) (pos esz : Nat) (r : Reads)
    (h : loadCounted fb ro whole pos esz = .ok r) : Within fb r := by
  unfold loadCounted at h
  split at h
  · cases h
  · rename_i n hn
    have hp := storedWord_ok hn
    split at h
    · rename_i hc
      have := count_block ro _ pos esz n hp hc
      injection h with h; subst h
      cases whole
      · show Within fb [(pos, 8), (pos + 8, n * esz)]
        exact ⟨hp, by omega, trivial⟩
      · show Within fb [(pos, 8), (pos, 8 + n * esz)]
        exact ⟨hp, by omega, trivial⟩
    · cases h

/-- **An array with a capacity that is mapped is inside the file**, the
length is read from inside what was mapped, and the values the length counts
(of a size that is not nothing) are inside it too. -/
theorem loadDArray_ok (fb : Bytes) (ro : Bool) (pos esz : Nat) (r : Reads)
    (h : loadDArray fb ro pos esz = .ok r) :
    ∃ cap bs, r = [(pos, 8), (pos + 8, cap - 8)] ∧ Within fb r ∧ 16 ≤ cap ∧
      mapBytes fb (pos + 8) (cap - 8) = .ok bs ∧
      (0 < esz → 8 + fromLE (bs.take 8) * esz ≤ cap - 8) := by
  unfold loadDArray at h
  split at h
  · cases h
  · rename_i cap hcap
    have hp := storedWord_ok hcap
    split at h
    · cases h
    · rename_i h16
      split at h
      · cases h
      · rename_i bs hbs
        have hd := mapBytes_ok hbs (by omega)
        split at h
        · split at h
          · injection h with h; subst h
            exact ⟨cap, bs, rfl, ⟨hp, hd, trivial⟩, by omega, hbs, fun he => by omega⟩
          · cases h
        · split at h
          · cases h
          · rename_i hl
            injection h with h; subst h
            refine ⟨cap, bs, rfl, ⟨hp, hd, trivial⟩, by omega, hbs, fun _ => ?_⟩
            have h1 : fromLE (bs.take 8) ≤ (cap - 16) / esz := by omega
            have h2 := Nat.le_trans (Nat.mul_le_mul_right esz h1) (Nat.div_mul_le_self _ _)
            omega

/-! ## A series

A series is a chain of nodes. Each node is three words: whether it has a
batch (a node that does not ends the chain), where its batch is, and where
the next node is. A batch is a count and room for a fixed number of values.
`rseries` keeps one batch mapped at a time and walks on to the next node
when it has read the values of the one it has. -/

/-- `align(x, 8)`. -/
def align8 (x : Nat) : Nat := if x % 8 = 0 then x else (1 + x / 8) * 8

/-- `batchByteCount`: the bytes of a batch of `bsize` values of `esz`
bytes. -/
def batchBytes (esz bsize : Nat) : Except Refusal Nat :=
  if esz ≠ 0 ∧ bsize > (word - 1 - 16) / esz then .error .batchSize
  else .ok (8 + align8 (esz * bsize))

/-- **The size of a batch does not wrap**: neither the product nor the sum
with the count's word and the padding, and a batch has room for its count
and for as many values as a batch holds. -/
theorem batchBytes_ok (esz bsize bsz : Nat) (h : batchBytes esz bsize = .ok bsz) :
    esz * bsize + 16 < word ∧ bsz < word ∧ 8 ≤ bsz ∧ ∀ c, c ≤ bsize → 8 + c * esz ≤ bsz := by
  have hw : word = 18446744073709551616 := by decide
  unfold batchBytes at h
  split at h
  · cases h
  · rename_i hn
    injection h with h; subst h
    have hx : esz * bsize ≤ word - 17 := by
      rcases Nat.eq_zero_or_pos esz with he | he
      · subst he; simp
      · have hb : bsize ≤ (word - 1 - 16) / esz := by omega
        have := Nat.le_trans (Nat.mul_le_mul_left esz hb) (Nat.mul_div_le _ _)
        omega
    have ha : esz * bsize ≤ align8 (esz * bsize) ∧ align8 (esz * bsize) ≤ esz * bsize + 7 := by
      unfold align8
      split <;> omega
    refine ⟨by omega, by omega, by omega, ?_⟩
    intro c hc
    have := Nat.mul_le_mul_right esz hc
    rw [Nat.mul_comm bsize esz] at this
    omega

/-- The three words of a node, asked of the file. -/
def nodeAt (fb : Bytes) (n : Nat) : Except Refusal (Nat × Nat × Nat) :=
  match mapBytes fb n 24 with
  | .error e => .error e
  | .ok bs => .ok (fromLE (bs.take 8), fromLE ((bs.drop 8).take 8), fromLE (bs.drop 16))

theorem nodeAt_ok {fb : Bytes} {n : Nat} {x : Nat × Nat × Nat} (h : nodeAt fb n = .ok x) :
    n + 24 ≤ fb.length := by
  unfold nodeAt at h
  split at h
  · cases h
  · rename_i hb
    exact mapBytes_ok hb (by omega)

/-- What `rseries` holds: the node it is at, the batch it has mapped (where
it is and the count it has), the node after, how many of the batch's values
it has read, and how many nodes it has gone on to since it was made
(`nodesFollowed`). -/
structure SState where
  cur : Nat
  batch : Option (Nat × Nat)
  next : Nat
  idx : Nat
  followed : Nat := 0
  deriving DecidableEq, Repr

/-- `rseries::loadReadState`, for a batch of `bsz` bytes that holds `bsize`
values: the node is mapped and read, and the batch of a node that has one is
mapped and its count held to what a batch holds. -/
def loadNode (fb : Bytes) (bsz bsize n : Nat) : Except Refusal (Reads × SState) :=
  match nodeAt fb n with
  | .error e => .error e
  | .ok (tag, bref, nxt) =>
    if tag = 0 then .ok ([(n, 24)], ⟨n, none, 0, 0, 0⟩)
    else
      match mapBytes fb bref bsz with
      | .error e => .error e
      | .ok bs =>
        if fromLE (bs.take 8) > bsize then .error (.batchCount (fromLE (bs.take 8)))
        else .ok ([(n, 24), (bref, bsz)], ⟨n, some (bref, fromLE (bs.take 8)), nxt, 0, 0⟩)

/-- `rseries::isNullNode`. -/
def isNull (fb : Bytes) (n : Nat) : Except Refusal Bool :=
  match nodeAt fb n with
  | .error e => .error e
  | .ok (tag, _, _) => .ok (tag == 0)

theorem isNull_ok {fb : Bytes} {n : Nat} {b : Bool} (h : isNull fb n = .ok b) :
    n + 24 ≤ fb.length := by
  unfold isNull at h
  split at h
  · cases h
  · rename_i hn
    exact nodeAt_ok hn

/-- `rseries::canRead`. -/
def canRead (s : SState) : Bool :=
  match s.batch with
  | some (_, c) => decide (s.idx < c)
  | none => false

/-- The loop of `rseries::ensureReadability` that walks on from a batch with
nothing left to read: past nodes whose batches are empty, to a batch with a
value, to a node with no batch or to the end, counting its steps. `steps`
is the nodes the reader has gone on to since it was made, and the state the
walk gives holds that count as it then is: the code counts the steps of one
call as well, which are never more. The model gives the walk a number of
turns, and it is nothing if they run out. -/
def walk (fb : Bytes) (bsz bsize : Nat) :
    Nat → Nat → SState → Option (Except Refusal (Reads × SState))
  | 0, _, _ => none
  | fuel + 1, steps, s =>
    if s.next = 0 then some (.ok ([], { s with followed := steps }))
    else
      match isNull fb s.next with
      | .error e => some (.error e)
      | .ok true => some (.ok ([(s.next, 24)], { s with followed := steps }))
      | .ok false =>
        if linksEndInFile fb.length (steps + 1) 24 then
          match loadNode fb bsz bsize s.next with
          | .error e => some (.error e)
          | .ok (r, s') =>
            if canRead s' then some (.ok ((s.next, 24) :: r, { s' with followed := steps + 1 }))
            else
              match walk fb bsz bsize fuel (steps + 1) s' with
              | none => none
              | some (.error e) => some (.error e)
              | some (.ok (r', s'')) => some (.ok ((s.next, 24) :: r ++ r', s''))
        else some (.error .cycle)

/-- `rseries::next`, in a file nobody is writing: what is mapped to get to
the next value, what the reader then holds, and whether there was a value. -/
def seriesNext (fb : Bytes) (bsz bsize : Nat) (s : SState) :
    Option (Except Refusal (Reads × SState × Bool)) :=
  if canRead s then some (.ok ([], { s with idx := s.idx + 1 }, true))
  else
    match s.batch with
    | none =>
      match loadNode fb bsz bsize s.cur with
      | .error e => some (.error e)
      | .ok (r, s') =>
        some (.ok (r, { s' with idx := s'.idx + (if canRead s' then 1 else 0), followed := s.followed },
          canRead s'))
    | some _ =>
      match walk fb bsz bsize (fb.length / 24 + 3) s.followed s with
      | none => none
      | some (.error e) => some (.error e)
      | some (.ok (r, s')) => some (.ok (r, { s' with idx := s'.idx + (if canRead s' then 1 else 0) }, canRead s'))

/-- The constructor of `rseries`, for values of `esz` bytes in batches of
`bsize`: the word at `pos` says where the first node is. It gives the size of
a batch with what the reader holds. -/
def seriesOpen (fb : Bytes) (pos esz bsize : Nat) : Except Refusal (Reads × SState × Nat) :=
  match storedWord fb pos with
  | .error e => .error e
  | .ok root =>
    match batchBytes esz bsize with
    | .error e => .error e
    | .ok bsz =>
      match loadNode fb bsz bsize root with
      | .error e => .error e
      | .ok (r, s) => .ok ((pos, 8) :: r, s, bsz)

/-- **A node and its batch are mapped inside the file**, and the batch the
reader then holds counts no more values than a batch has room for. -/
theorem loadNode_ok (fb : Bytes) (bsz bsize n : Nat) (r : Reads) (s : SState) (h8 : 8 ≤ bsz)
    (h : loadNode fb bsz bsize n = .ok (r, s)) :
    Within fb r ∧ r.length ≤ 2 ∧
      ∀ b c, s.batch = some (b, c) → b + bsz ≤ fb.length ∧ c ≤ bsize := by
  unfold loadNode at h
  split at h
  · cases h
  · rename_i tag bref nxt hn
    have hin := nodeAt_ok hn
    split at h
    · injection h with h; injection h with h1 h2; subst h1; subst h2
      refine ⟨⟨hin, trivial⟩, by simp, ?_⟩
      intro b c hb
      have hb' : (none : Option (Nat × Nat)) = some (b, c) := hb
      cases hb'
    · split at h
      · cases h
      · rename_i bs hbs
        have hd := mapBytes_ok hbs (by omega)
        split at h
        · cases h
        · rename_i hcb
          injection h with h; injection h with h1 h2; subst h1; subst h2
          refine ⟨⟨hin, hd, trivial⟩, by simp, ?_⟩
          intro b c hb
          have hb' : some (bref, fromLE (bs.take 8)) = some (b, c) := hb
          injection hb' with hb'; injection hb' with hb1 hb2; subst hb1; subst hb2
          exact ⟨hd, by omega⟩

/-- **The walk maps nothing outside the file and is bounded**: from `steps`
steps taken, what it maps is no more than three ranges (the node twice and
its batch) for each step the file's size still allows, and one. -/
theorem walk_ok (fb : Bytes) (bsz bsize : Nat) (h8 : 8 ≤ bsz) :
    ∀ (fuel steps : Nat) (s : SState) (r : Reads) (s' : SState),
      steps ≤ 1 + fb.length / 24 → walk fb bsz bsize fuel steps s = some (.ok (r, s')) →
      Within fb r ∧ r.length + 3 * steps ≤ 3 * (1 + fb.length / 24) + 1 := by
  intro fuel
  induction fuel with
  | zero => intro steps s r s' _ h; cases h
  | succ fuel ih =>
    intro steps s r s' hs h
    unfold walk at h
    split at h
    · injection h with h; injection h with h; injection h with h1 _; subst h1
      exact ⟨trivial, by simp only [List.length_nil]; omega⟩
    · split at h
      · cases h
      · rename_i hnull
        injection h with h; injection h with h; injection h with h1 _; subst h1
        exact ⟨⟨isNull_ok hnull, trivial⟩, by simp only [List.length_cons, List.length_nil]; omega⟩
      · rename_i hnull
        have hin := isNull_ok hnull
        split at h
        · rename_i hl
          have hl' : steps + 1 ≤ 1 + fb.length / 24 := by simpa [linksEndInFile] using hl
          split at h
          · cases h
          · rename_i r1 s1 hload
            have hn := loadNode_ok fb bsz bsize _ r1 s1 h8 hload
            split at h
            · injection h with h; injection h with h; injection h with h1 _; subst h1
              exact ⟨⟨hin, hn.1⟩, by simp only [List.length_cons]; omega⟩
            · split at h
              · cases h
              · cases h
              · rename_i r2 s2 hrec
                injection h with h; injection h with h; injection h with h1 _; subst h1
                have hr := ih (steps + 1) s1 r2 s2 hl' hrec
                refine ⟨⟨hin, Within_append fb r1 r2 hn.1 hr.1⟩, ?_⟩
                simp only [List.length_cons, List.length_append]
                omega
        · cases h

/-- **The walk ends**, whatever the links are, each other and themselves
included: it is refused when it has taken more steps than the file has room
for nodes, so the turns the model gives it are never used up. -/
theorem walk_ends (fb : Bytes) (bsz bsize : Nat) :
    ∀ (fuel steps : Nat) (s : SState),
      steps ≤ 1 + fb.length / 24 → 1 + fb.length / 24 < steps + fuel →
      walk fb bsz bsize fuel steps s ≠ none := by
  intro fuel
  induction fuel with
  | zero => intro steps s hs hf; omega
  | succ fuel ih =>
    intro steps s hs hf
    unfold walk
    split
    · simp
    · split
      · simp
      · simp
      · split
        · rename_i hl
          have hl' : steps + 1 ≤ 1 + fb.length / 24 := by simpa [linksEndInFile] using hl
          split
          · simp
          · split
            · simp
            · rename_i s1 _ _
              split
              · rename_i hnone
                exact absurd hnone (ih (steps + 1) s1 hl' (by omega))
              · simp
              · simp
        · simp

/-- A walk by a reader that has already gone on to as many nodes as the
file has room for goes on to no other: it finds the end, or it is refused. -/
theorem walk_spent (fb : Bytes) (bsz bsize : Nat) (fuel steps : Nat) (s : SState)
    (hs : 1 + fb.length / 24 < steps) :
    walk fb bsz bsize (fuel + 1) steps s ≠ none ∧
      ∀ r s', walk fb bsz bsize (fuel + 1) steps s = some (.ok (r, s')) →
        Within fb r ∧ r.length ≤ 1 ∧ s'.followed = steps := by
  unfold walk
  split
  · refine ⟨by simp, ?_⟩
    intro r s' h
    injection h with h; injection h with h; injection h with h1 h2; subst h1; subst h2
    exact ⟨trivial, by simp, rfl⟩
  · split
    · refine ⟨by simp, ?_⟩
      intro r s' h
      cases h
    · rename_i hnull
      refine ⟨by simp, ?_⟩
      intro r s' h
      injection h with h; injection h with h; injection h with h1 h2; subst h1; subst h2
      exact ⟨⟨isNull_ok hnull, trivial⟩, by simp, rfl⟩
    · split
      · rename_i hl
        have hl' : steps + 1 ≤ 1 + fb.length / 24 := by simpa [linksEndInFile] using hl
        omega
      · refine ⟨by simp, ?_⟩
        intro r s' h
        cases h

/-- **The count of nodes gone on to only grows, and stays within what the
file has room for**: the state a walk gives has gone on to at least as many
nodes as the walk started from, and to no more than one for each node the
file has room for, and one, if it started within that. -/
theorem walk_followed (fb : Bytes) (bsz bsize : Nat) :
    ∀ (fuel steps : Nat) (s : SState) (r : Reads) (s' : SState),
      walk fb bsz bsize fuel steps s = some (.ok (r, s')) →
      steps ≤ s'.followed ∧ (steps ≤ 1 + fb.length / 24 → s'.followed ≤ 1 + fb.length / 24) := by
  intro fuel
  induction fuel with
  | zero => intro steps s r s' h; cases h
  | succ fuel ih =>
    intro steps s r s' h
    unfold walk at h
    split at h
    · injection h with h; injection h with h; injection h with _ h2; subst h2
      exact ⟨Nat.le_refl _, fun hb => hb⟩
    · split at h
      · cases h
      · injection h with h; injection h with h; injection h with _ h2; subst h2
        exact ⟨Nat.le_refl _, fun hb => hb⟩
      · split at h
        · rename_i hl
          have hl' : steps + 1 ≤ 1 + fb.length / 24 := by simpa [linksEndInFile] using hl
          split at h
          · cases h
          · rename_i r1 s1 hload
            split at h
            · injection h with h; injection h with h; injection h with _ h2; subst h2
              exact ⟨by simp, fun _ => hl'⟩
            · split at h
              · cases h
              · cases h
              · rename_i r2 s2 hrec
                have hr := ih (steps + 1) s1 r2 s2 hrec
                injection h with h; injection h with h; injection h with _ h2; subst h2
                exact ⟨by omega, fun _ => hr.2 hl'⟩
        · cases h

/-- **Getting to the next value of a series maps nothing outside the file**
and no more ranges than three for each node the file has room for, and
one. -/
theorem seriesNext_ok (fb : Bytes) (bsz bsize : Nat) (s : SState) (r : Reads) (s' : SState)
    (b : Bool) (h8 : 8 ≤ bsz) (h : seriesNext fb bsz bsize s = some (.ok (r, s', b))) :
    Within fb r ∧ r.length ≤ 3 * (1 + fb.length / 24) + 1 := by
  unfold seriesNext at h
  split at h
  · injection h with h; injection h with h; injection h with h1 _; subst h1
    exact ⟨trivial, by simp⟩
  · split at h
    · split at h
      · cases h
      · rename_i r1 s1 hload
        have hn := loadNode_ok fb bsz bsize _ r1 s1 h8 hload
        injection h with h; injection h with h; injection h with h1 _; subst h1
        exact ⟨hn.1, by omega⟩
    · split at h
      · cases h
      · cases h
      · rename_i r1 s1 hw
        injection h with h; injection h with h; injection h with h1 _; subst h1
        by_cases hf : s.followed ≤ 1 + fb.length / 24
        · have hr := walk_ok fb bsz bsize h8 _ s.followed s r1 s1 hf hw
          exact ⟨hr.1, by omega⟩
        · have hr := (walk_spent fb bsz bsize (fb.length / 24 + 2) s.followed s (by omega)).2 r1 s1 hw
          exact ⟨hr.1, by omega⟩

/-- **Getting to the next value of a series ends**, for every file. -/
theorem seriesNext_ends (fb : Bytes) (bsz bsize : Nat) (s : SState) :
    seriesNext fb bsz bsize s ≠ none := by
  unfold seriesNext
  split
  · simp
  · split
    · split <;> simp
    · split
      · rename_i hnone
        by_cases hf : s.followed ≤ 1 + fb.length / 24
        · exact absurd hnone (walk_ends fb bsz bsize _ s.followed s hf (by omega))
        · exact absurd hnone (walk_spent fb bsz bsize (fb.length / 24 + 2) s.followed s (by omega)).1
      · simp
      · simp

/-- **A reader of a series goes on to no more nodes, over all the values it
is asked for, than the file has room for, and one.** Each call leaves the
count of nodes gone on to where it was or higher, and within that bound if
it was within it; a reader starts with none (`seriesOpen_followed`). So
nodes whose links come back to a node already read, with values in their
batches, are read for a bounded number of nodes and then refused, however
many values are asked for. -/
theorem seriesNext_followed (fb : Bytes) (bsz bsize : Nat) (s : SState) (r : Reads) (s' : SState)
    (b : Bool) (h : seriesNext fb bsz bsize s = some (.ok (r, s', b))) :
    s.followed ≤ s'.followed ∧
      (s.followed ≤ 1 + fb.length / 24 → s'.followed ≤ 1 + fb.length / 24) := by
  unfold seriesNext at h
  split at h
  · injection h with h; injection h with h; injection h with _ h2; injection h2 with h2 _; subst h2
    exact ⟨Nat.le_refl _, fun hb => hb⟩
  · split at h
    · split at h
      · cases h
      · injection h with h; injection h with h; injection h with _ h2; injection h2 with h2 _; subst h2
        exact ⟨Nat.le_refl _, fun hb => hb⟩
    · split at h
      · cases h
      · cases h
      · rename_i r1 s1 hw
        injection h with h; injection h with h; injection h with _ h2; injection h2 with h2 _; subst h2
        exact walk_followed fb bsz bsize _ s.followed s r1 s1 hw

/-- A reader that has just been made has gone on to no node. -/
theorem seriesOpen_followed (fb : Bytes) (pos esz bsize : Nat) (r : Reads) (s : SState) (bsz : Nat)
    (h : seriesOpen fb pos esz bsize = .ok (r, s, bsz)) : s.followed = 0 := by
  unfold seriesOpen at h
  split at h
  · cases h
  · split at h
    · cases h
    · split at h
      · cases h
      · rename_i r1 s1 hload
        injection h with h; injection h with _ h2; injection h2 with h2 _; subst h2
        unfold loadNode at hload
        split at hload
        · cases hload
        · split at hload
          · injection hload with hload; injection hload with _ h2; subst h2; rfl
          · split at hload
            · cases hload
            · split at hload
              · cases hload
              · injection hload with hload; injection hload with _ h2; subst h2; rfl

/-- **Opening a series maps nothing outside the file**: the word that says
where the first node is, the node, and its batch. -/
theorem seriesOpen_ok (fb : Bytes) (pos esz bsize : Nat) (r : Reads) (s : SState) (bsz : Nat)
    (h : seriesOpen fb pos esz bsize = .ok (r, s, bsz)) :
    Within fb r ∧ batchBytes esz bsize = .ok bsz ∧
      ∀ b c, s.batch = some (b, c) → b + bsz ≤ fb.length ∧ c ≤ bsize := by
  unfold seriesOpen at h
  split at h
  · cases h
  · rename_i root hroot
    split at h
    · cases h
    · rename_i bsz' hb
      split at h
      · cases h
      · rename_i r1 s1 hload
        injection h with h; injection h with h1 h2; injection h2 with h2 h3
        subst h1; subst h2; subst h3
        have hn := loadNode_ok fb bsz' bsize _ r1 s1 (batchBytes_ok esz bsize bsz' hb).2.2.1 hload
        exact ⟨⟨storedWord_ok hroot, hn.1⟩, hb, hn.2.2⟩

/-! ## The checks as they are computed

The model's numbers do not wrap; the code's are `size_t`. These are the
checks over `UInt64`, each the model's check of the same numbers, and the
sums and products the readers compute after them, none of which wraps. -/

/-- `ensureDataInFile`, as it is computed. -/
def dataInFile64 (fs fpos sz : UInt64) : Bool := decide (fpos ≤ fs) && decide (sz ≤ fs - fpos)

theorem dataInFile64_iff (fs fpos sz : UInt64) :
    dataInFile64 fs fpos sz = true ↔ dataInFile fs.toNat fpos.toNat sz.toNat = true := by
  simp only [dataInFile64, dataInFile, Bool.and_eq_true, decide_eq_true_eq]
  constructor
  · intro ⟨h1, h2⟩
    refine ⟨UInt64.le_iff_toNat_le.mp h1, ?_⟩
    rw [← UInt64.toNat_sub_of_le fs fpos h1]
    exact UInt64.le_iff_toNat_le.mp h2
  · intro ⟨h1, h2⟩
    have h1' : fpos ≤ fs := UInt64.le_iff_toNat_le.mpr h1
    refine ⟨h1', UInt64.le_iff_toNat_le.mpr ?_⟩
    rw [UInt64.toNat_sub_of_le fs fpos h1']
    exact h2

/-- The comparison of `ensureCountInFile`, as it is computed. -/
def countCore64 (fs start each n : UInt64) : Bool :=
  decide (start ≤ fs) && decide (n ≤ (fs - start) / each)

theorem countCore64_iff (fs start each n : UInt64) :
    countCore64 fs start each n = true ↔
      start.toNat ≤ fs.toNat ∧ n.toNat ≤ (fs.toNat - start.toNat) / each.toNat := by
  simp only [countCore64, Bool.and_eq_true, decide_eq_true_eq]
  constructor
  · intro ⟨h1, h2⟩
    refine ⟨UInt64.le_iff_toNat_le.mp h1, ?_⟩
    have := UInt64.le_iff_toNat_le.mp h2
    rw [UInt64.toNat_div, UInt64.toNat_sub_of_le fs start h1] at this
    exact this
  · intro ⟨h1, h2⟩
    have h1' : start ≤ fs := UInt64.le_iff_toNat_le.mpr h1
    refine ⟨h1', UInt64.le_iff_toNat_le.mpr ?_⟩
    rw [UInt64.toNat_div, UInt64.toNat_sub_of_le fs start h1']
    exact h2

/-- `ensureCountInFile`, as it is computed. -/
def countInFile64 (ro : Bool) (fs pos esz n : UInt64) : Bool :=
  if esz = 0 then (if ro then countCore64 fs 0 1 n else true) else countCore64 fs pos esz n

theorem countInFile64_iff (ro : Bool) (fs pos esz n : UInt64) :
    countInFile64 ro fs pos esz n = true ↔
      countInFile ro fs.toNat pos.toNat esz.toNat n.toNat = true := by
  unfold countInFile64
  by_cases he : esz = 0
  · subst he
    have h0 : (0 : UInt64).toNat = 0 := rfl
    have h1 : (1 : UInt64).toNat = 1 := rfl
    cases ro
    · simp [countInFile, h0]
    · simp only [if_true, countCore64_iff, h0, h1]
      simp [countInFile]
  · have he' : esz.toNat ≠ 0 := fun c => he (UInt64.toNat_inj.mp c)
    simp only [if_neg he, countCore64_iff]
    simp [countInFile, he']

/-- `ensureLinksEndInFile`, as it is computed. -/
def linksEnd64 (fs steps node : UInt64) : Bool := decide (steps ≤ 1 + fs / node)

/-- For nodes of two bytes or more, `1 + file_size / nodeSize` does not
wrap. -/
theorem linksEnd64_iff (fs steps node : UInt64) (h : 2 ≤ node.toNat) :
    linksEnd64 fs steps node = true ↔
      linksEndInFile fs.toNat steps.toNat node.toNat = true := by
  have hn := UInt64.toNat_lt fs
  have hq : fs.toNat / node.toNat * 2 ≤ fs.toNat :=
    Nat.le_trans (Nat.mul_le_mul_left _ h) (Nat.div_mul_le_self _ _)
  have h1 : (1 : UInt64).toNat = 1 := rfl
  have hs : (1 + fs / node).toNat = 1 + fs.toNat / node.toNat := by
    rw [UInt64.toNat_add, UInt64.toNat_div, h1, Nat.mod_eq_of_lt (by omega)]
  simp only [linksEnd64, linksEndInFile, decide_eq_true_eq, UInt64.le_iff_toNat_le, hs]

/-- **What an array's reader computes after its checks does not wrap**: with
the count's word in the file and the count let by, `dloc + 8`, `n * esz` and
`8 + n * esz` are the numbers of the model, and the block ends inside the
file. -/
theorem array64 (ro : Bool) (fs pos esz n : UInt64) (h1 : dataInFile64 fs pos 8 = true)
    (h2 : countInFile64 ro fs (pos + 8) esz n = true) :
    (pos + 8).toNat = pos.toNat + 8 ∧ (n * esz).toNat = n.toNat * esz.toNat ∧
      (8 + n * esz).toNat = 8 + n.toNat * esz.toNat ∧
      pos.toNat + 8 + n.toNat * esz.toNat ≤ fs.toNat := by
  have hn := UInt64.toNat_lt fs
  have e8 : (8 : UInt64).toNat = 8 := rfl
  have h1' := (dataInFile_iff _ _ _).mp ((dataInFile64_iff fs pos 8).mp h1)
  rw [e8] at h1'
  have hs8 : (pos + 8).toNat = pos.toNat + 8 := by
    rw [UInt64.toNat_add, e8, Nat.mod_eq_of_lt (by omega)]
  have h2' := (countInFile64_iff ro fs (pos + 8) esz n).mp h2
  rw [hs8] at h2'
  have hb := count_block ro fs.toNat pos.toNat esz.toNat n.toNat h1' h2'
  have hm : (n * esz).toNat = n.toNat * esz.toNat := by
    rw [UInt64.toNat_mul, Nat.mod_eq_of_lt (by omega)]
  refine ⟨hs8, hm, ?_, hb⟩
  rw [UInt64.toNat_add, hm, e8, Nat.mod_eq_of_lt (by omega)]

/-- **What the reader of an array with a capacity computes does not wrap**:
`capacity - 8`, `capacity - 16`, `pos + 8` and `pos + 16`, for a capacity of
sixteen or more whose bytes are in the file. -/
theorem darray64 (fs pos cap : UInt64) (h1 : dataInFile64 fs pos 8 = true) (hc : ¬ cap < 16)
    (h2 : dataInFile64 fs (pos + 8) (cap - 8) = true) :
    (pos + 8).toNat = pos.toNat + 8 ∧ (cap - 8).toNat = cap.toNat - 8 ∧
      (cap - 16).toNat = cap.toNat - 16 ∧ (pos + 16).toNat = pos.toNat + 16 ∧
      pos.toNat + cap.toNat ≤ fs.toNat := by
  have hn := UInt64.toNat_lt fs
  have e8 : (8 : UInt64).toNat = 8 := rfl
  have e16 : (16 : UInt64).toNat = 16 := rfl
  have hc' : 16 ≤ cap.toNat := by
    have : ¬ cap.toNat < (16 : UInt64).toNat := fun c => hc (UInt64.lt_iff_toNat_lt.mpr c)
    omega
  have h1' := (dataInFile_iff _ _ _).mp ((dataInFile64_iff fs pos 8).mp h1)
  rw [e8] at h1'
  have hs8 : (pos + 8).toNat = pos.toNat + 8 := by
    rw [UInt64.toNat_add, e8, Nat.mod_eq_of_lt (by omega)]
  have hc8 : (cap - 8).toNat = cap.toNat - 8 := by
    rw [UInt64.toNat_sub_of_le cap 8 (UInt64.le_iff_toNat_le.mpr (by omega)), e8]
  have hc16 : (cap - 16).toNat = cap.toNat - 16 := by
    rw [UInt64.toNat_sub_of_le cap 16 (UInt64.le_iff_toNat_le.mpr (by omega)), e16]
  have h2' := (dataInFile_iff _ _ _).mp ((dataInFile64_iff fs (pos + 8) (cap - 8)).mp h2)
  rw [hs8, hc8] at h2'
  refine ⟨hs8, hc8, hc16, ?_, by omega⟩
  rw [UInt64.toNat_add, e16, Nat.mod_eq_of_lt (by omega)]

end HobbesCore.FRegion
