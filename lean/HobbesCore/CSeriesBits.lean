/-
How the reader of a compressed series finds and reads its stored bits:
`mapAlignedInFile`, `mapCBatch`, `mapCSegment`, `isCSeqNode`, the bit reader
`crbitstream` (all but its arithmetic), the walk `crseries::loadReadState`
makes of a series' nodes, and what `cwbitstream::initFromRoot` checks of a
batch it is to go on writing (with `ensureInDataPages`, by which a writer
maps a batch or a segment only in pages the file's table has as data), in
`include/hobbes/cfregion.H`.

A series is a chain of nodes of three words (whether there is a batch, where
it is, where the next node is). A batch is 48 bytes: where its two models
are, the encoder's `low`, `high` and `roll`, the position `bitIndex` of the
next bit in its last segment, a count of values, and where its first segment
is. A segment is 4096 bytes: 4088 bytes of bits and where the next one is.

Each reader is a function of the file's bytes, as in `FRegionValues.lean`:
the only way to a byte is to ask the file for a range, and a range the file
does not have is the refusal `ensureDataInFile` makes. (The bytes are an
array here and not that file's list: a walk along links that come back on
themselves asks for as many ranges as the file has room for nodes, and each
would cost its offset in a list.) The file is fixed bytes here: a field read twice is read the same, and the waiting a reader
does for a writer that is between two segments (`awaitSegment`) is left out,
as it changes nothing a reader of a fixed file ends with. What a reader holds
after it has refused is not modelled either.
-/
import HobbesCore.FRegionValues

namespace HobbesCore.CSeriesBits

open TypeCodec (Bytes fromLE)

/-- Why a reader stops. The last three are the model's own marks, for a bit
asked for outside a segment's bits, a batch looked at where there is none,
and a walk that ran out of the steps the model gave it: the theorems below
say that they are not come to. -/
inductive Refused where
  /-- `ensureDataInFile`: `sz` bytes at `off` are not all in the file. -/
  | data (off sz : Nat)
  /-- `mapAlignedInFile`: an offset that is not a multiple of 8. -/
  | unaligned (off : Nat)
  /-- `ensureLinksEndInFile`: more links followed than the file has room for. -/
  | cycle
  /-- `checkWriteState`: a position past the end of a segment. -/
  | position
  /-- `checkWriteState`: an encoder range the encoder does not leave. -/
  | encoder
  /-- `checkedArrayLength`: a length the bits left could not hold. -/
  | arrayLength (n left : Nat)
  /-- `ensureInDataPages`: a batch or a segment a writer is to store into is
  at 0, or in a page that the file's table does not have as data. -/
  | notData (off : Nat)
  /-- `initFromRoot`: a node whose first word is neither 0 nor 1. -/
  | node (off : Nat)
  | outside (seg idx : Nat)
  | noBatch
  | fuel
  deriving DecidableEq, Repr

/-- A refusal the code makes. -/
def Refused.byCode : Refused → Bool
  | .outside _ _ | .noBatch | .fuel => false
  | _ => true

/-- What is read has the property, or the refusal is one the code makes. -/
def Res {α : Type} (r : Except Refused α) (P : α → Prop) : Prop :=
  match r with
  | .ok a => P a
  | .error e => e.byCode = true

theorem Res.ok {α : Type} {a : α} {P : α → Prop} (h : P a) : Res (.ok a) P := h

theorem Res.bind {α β : Type} {r : Except Refused α} {f : α → Except Refused β} {P : α → Prop}
    {Q : β → Prop} (h : Res r P) (hf : ∀ a, P a → Res (f a) Q) : Res (r.bind f) Q := by
  cases r with
  | error e => exact h
  | ok a => exact hf a h

theorem Res.mono {α : Type} {r : Except Refused α} {P Q : α → Prop} (h : Res r P)
    (hpq : ∀ a, P a → Q a) : Res r Q := by
  cases r with
  | error e => exact h
  | ok a => exact hpq a h

theorem Res.and_eq {α : Type} {r : Except Refused α} {P : α → Prop} (h : Res r P) :
    Res r (fun a => r = .ok a ∧ P a) := by
  cases r with
  | error e => exact h
  | ok a => exact ⟨rfl, h⟩

theorem Res.of_ok {α : Type} {r : Except Refused α} {P : α → Prop} {a : α} (h : Res r P)
    (he : r = .ok a) : P a := by
  rw [he] at h; exact h

theorem ok_bind {α β : Type} (a : α) (f : α → Except Refused β) :
    (Except.ok a : Except Refused α).bind f = f a := by
  simp only [Except.bind]

/-! ## Mapping a batch and a segment -/

/-- `mapFileDataInFile` and what is read through the pointer: the `sz` bytes
at `ref`, or the refusal `ensureDataInFile` makes. -/
def mapIn (fb : Array UInt8) (ref sz : Nat) : Except Refused Bytes :=
  if ref + sz ≤ fb.size then .ok (fb.extract ref (ref + sz)).toList else .error (.data ref sz)

theorem mapIn_res (fb : Array UInt8) (ref sz : Nat) :
    Res (mapIn fb ref sz) (fun bs => ref + sz ≤ fb.size ∧ bs = (fb.extract ref (ref + sz)).toList) := by
  unfold mapIn
  by_cases h : ref + sz ≤ fb.size
  · rw [if_pos h]; exact Res.ok ⟨h, rfl⟩
  · rw [if_neg h]; exact (rfl : (Refused.data ref sz).byCode = true)

/-- The model's read refuses the ranges `ensureDataInFile` refuses
(`FRegion.dataInFile`, which subtracts where a sum could wrap). -/
theorem mapIn_iff (fb : Array UInt8) (ref sz : Nat) :
    (∃ bs, mapIn fb ref sz = .ok bs) ↔ FRegion.dataInFile fb.size ref sz = true := by
  rw [FRegion.dataInFile_iff]
  constructor
  · intro ⟨bs, h⟩; exact ((mapIn_res fb ref sz).of_ok h).1
  · intro h; exact ⟨_, by unfold mapIn; rw [if_pos h]⟩

/-- `mapAlignedInFile`. -/
def mapAligned (fb : Array UInt8) (ref sz : Nat) : Except Refused Bytes :=
  if ref % 8 = 0 then mapIn fb ref sz else .error (.unaligned ref)

/-- **What `mapAlignedInFile` maps is aligned and inside the file**, and is
the file's bytes there. -/
theorem mapAligned_res (fb : Array UInt8) (ref sz : Nat) :
    Res (mapAligned fb ref sz)
      (fun bs => ref % 8 = 0 ∧ ref + sz ≤ fb.size ∧ bs = (fb.extract ref (ref + sz)).toList) := by
  unfold mapAligned
  by_cases ha : ref % 8 = 0
  · rw [if_pos ha]; exact (mapIn_res fb ref sz).mono fun _ h => ⟨ha, h⟩
  · rw [if_neg ha]; exact (rfl : (Refused.unaligned ref).byCode = true)

/-- The fields of a batch (`cbatch`). -/
structure Batch where
  initModel : Nat
  scratchModel : Nat
  low : Nat
  high : Nat
  roll : Nat
  bitIndex : Nat
  count : Nat
  head : Nat
  deriving DecidableEq, Repr

/-- `mapCBatch`, and the fields read through it. -/
def mapBatch (fb : Array UInt8) (ref : Nat) : Except Refused Batch :=
  (mapAligned fb ref 48).bind fun bs => .ok
    { initModel := fromLE (bs.take 8), scratchModel := fromLE ((bs.drop 8).take 8),
      low := fromLE ((bs.drop 16).take 4), high := fromLE ((bs.drop 20).take 4),
      roll := fromLE ((bs.drop 24).take 4), bitIndex := fromLE ((bs.drop 28).take 4),
      count := fromLE ((bs.drop 32).take 8), head := fromLE (bs.drop 40) }

theorem mapBatch_res (fb : Array UInt8) (ref : Nat) :
    Res (mapBatch fb ref) (fun _ => ref % 8 = 0 ∧ ref + 48 ≤ fb.size) :=
  Res.bind (mapAligned_res fb ref 48) fun _ h => Res.ok ⟨h.1, h.2.1⟩

/-- `mapCSegment`: the segment's bytes and its link to the next. -/
def mapSeg (fb : Array UInt8) (ref : Nat) : Except Refused (Array UInt8 × Nat) :=
  (mapAligned fb ref 4096).bind fun bs => .ok (bs.toArray, fromLE (bs.drop 4088))

theorem mapSeg_res (fb : Array UInt8) (ref : Nat) :
    Res (mapSeg fb ref) (fun r => mapSeg fb ref = .ok r ∧ ref % 8 = 0 ∧ ref + 4096 ≤ fb.size ∧
      r.1 = fb.extract ref (ref + 4096)) :=
  Res.and_eq (Res.bind (mapAligned_res fb ref 4096)
    fun _ h => Res.ok ⟨h.1, h.2.1, by rw [h.2.2]⟩)

/-! ## The bit reader -/

/-- What `crbitstream` holds (its range `low`, `high` and the waiting apart):
the batch, the segment it reads (where it is, its bytes and its link), and
its counts. -/
structure RState where
  batch : Option Batch
  seg : Nat
  bits : Array UInt8
  next : Nat
  value : Nat := 0
  bitIndex : Nat := 0
  bitsRead : Nat := 0
  limit : Nat := 0
  limitKnown : Bool := false
  tail : Nat := 0
  full : Nat := 0
  seenCount : Nat := 0
  bitsPut : Nat := 0
  segEnd : Nat := 0

/-- The bit at the reader's place in its segment. -/
def bitOf (s : RState) : Bool :=
  (s.bits.getD (s.bitIndex / 8) 0).toNat / 2 ^ (s.bitIndex % 8) % 2 == 1

/-- `segbit`. The code reads whatever byte the index names; the model marks
an index past the segment's bits. -/
def segbit (s : RState) : Except Refused (Bool × RState) :=
  if s.bitIndex < 32704 then .ok (bitOf s, { s with bitIndex := s.bitIndex + 1 })
  else .error (.outside s.seg s.bitIndex)

theorem segbit_ok {s : RState} (h : s.bitIndex < 32704) :
    segbit s = .ok (bitOf s, { s with bitIndex := s.bitIndex + 1 }) := by
  unfold segbit; rw [if_pos h]

/-- `storedbit`: the next bit of the segments, going on to the next segment
at the end of one. -/
def storedbit (fb : Array UInt8) (s : RState) (pos : Nat) : Except Refused (Bool × RState) :=
  if s.bitIndex = 32704 then
    if s.next = 0 then .ok (false, s)
    else (mapSeg fb s.next).bind fun (bits, nx) =>
      segbit { s with seg := s.next, bits := bits, next := nx, bitIndex := 0,
                      segEnd := if s.batch.isSome = true then min 32704 (s.bitsPut - pos) else s.segEnd }
  else segbit s

/-- The walk of `bitLimit` along a batch's segments, from the segment `tail`
with `full` segments before it, to the one with no link. -/
def tailWalk (fb : Array UInt8) : Nat → Nat → Nat → Except Refused (Nat × Nat)
  | 0, _, _ => .error .fuel
  | fuel + 1, tail, full =>
    (mapSeg fb tail).bind fun (_, next) =>
      if next = 0 then .ok (tail, full)
      else if full + 1 > 1 + fb.size / 4096 then .error .cycle
      else tailWalk fb fuel next (full + 1)

/-- **The walk of a batch's segments stops, by itself**: with a step for
each segment the file has room for and two, the model's steps do not run
out. On links that come back on themselves it is refused, after no more
links than the file has room for segments. Each segment it maps is aligned
and inside the file, and the one it ends at has no link. -/
theorem tailWalk_res (fb : Array UInt8) : ∀ fuel tail full, 0 < fuel → fb.size / 4096 + 2 ≤ fuel + full →
    Res (tailWalk fb fuel tail full) (fun r => (∃ bits, mapSeg fb r.1 = .ok (bits, 0)) ∧
      (r.1 = 0 → tail = 0 ∧ r.2 = full) ∧ (r.2 = full ∨ r.2 ≤ fb.size / 4096 + 1))
  | 0, _, _, h, _ => by omega
  | fuel + 1, tail, full, _, hf => by
    rw [tailWalk]
    refine Res.bind (mapSeg_res fb tail) ?_
    intro ⟨bits, next⟩ ⟨hm, _⟩
    show Res (if next = 0 then _ else _) _
    by_cases hn : next = 0
    · rw [if_pos hn]; subst hn
      exact Res.ok ⟨⟨bits, hm⟩, fun h0 => ⟨h0, rfl⟩, .inl rfl⟩
    · rw [if_neg hn]
      by_cases hc : full + 1 > 1 + fb.size / 4096
      · rw [if_pos hc]; exact (rfl : Refused.cycle.byCode = true)
      · rw [if_neg hc]
        refine Res.mono (tailWalk_res fb fuel next (full + 1) (by omega) (by omega)) ?_
        intro r ⟨a, b, c⟩
        refine ⟨a, fun h0 => absurd (b h0).1 hn, .inr ?_⟩
        rcases c with c | c <;> omega

/-- The loop of `setBitsPut` over the bits that were read past the end. -/
def reread (fb : Array UInt8) (put : Nat) : Nat → Nat → RState → Nat → Except Refused (Nat × RState)
  | 0, _, s, now => .ok (now, s)
  | k + 1, pos, s, now =>
    (if pos < put then storedbit fb s pos else .ok (pos == put, s)).bind fun (bit, s') =>
      reread fb put k (pos + 1) s' ((now * 2 + bit.toNat) % 65536)

/-- `setBitsPut`. -/
def setBitsPut (fb : Array UInt8) (s : RState) (put : Nat) : Except Refused RState :=
  if put ≤ s.bitsPut then .ok s
  else if s.bitsRead ≤ s.bitsPut then
    .ok { s with bitsPut := put, segEnd := min 32704 (s.bitIndex + (put - min s.bitsRead s.bitsPut)) }
  else
    (reread fb put (s.bitsRead - s.bitsPut) s.bitsPut
      { s with bitsPut := put, segEnd := min 32704 (s.bitIndex + (put - min s.bitsRead s.bitsPut)) }
      0).bind fun (now, s') =>
        .ok { s' with value := (s'.value + now + 65536 -
          (if s.bitsRead - s.bitsPut ≤ 16 then 2 ^ (s.bitsRead - s.bitsPut - 1) else 0)) % 65536 }

/-- `bitLimit` where it looks at the batch (`refresh`, or no limit yet). A
`roll` past `maxPendingBits` counts for nothing. -/
def lookAgainB (fb : Array UInt8) (b : Batch) (s : RState) : Except Refused RState :=
  (tailWalk fb (fb.size / 4096 + 2 + 1) (if s.tail = 0 then b.head else s.tail)
      (if s.tail = 0 then 0 else s.full)).bind fun (tail, full) =>
    setBitsPut fb
      { s with tail := tail, full := full, seenCount := b.count, limitKnown := true,
               limit := full * 32704 + min b.bitIndex 32704 + (if b.roll ≤ 32704 then b.roll else 0) + 16 }
      (full * 32704 + min b.bitIndex 32704)

/-- `bitLimit(true)`. It is not asked of a stream that has no batch
(`crseries::next` looks for the batch first). -/
def lookAgain (fb : Array UInt8) (s : RState) : Except Refused RState :=
  match s.batch with
  | none => .error .noBatch
  | some b => lookAgainB fb b s

/-- `look`. -/
def lookB (fb : Array UInt8) (b : Batch) (s : RState) : Except Refused RState :=
  if s.limitKnown = false ∨ b.count ≠ s.seenCount then lookAgainB fb b s else .ok s

def look (fb : Array UInt8) (s : RState) : Except Refused RState :=
  match s.batch with
  | none => .error .noBatch
  | some b => lookB fb b s

/-- `getbitAtEnd`, of a stream with a batch: past the bits that were put it
reads a 1 and then 0s. -/
def getbitEndB (fb : Array UInt8) (b : Batch) (s : RState) : Except Refused (Bool × RState) :=
  (if s.bitsRead = s.bitsPut then lookB fb b s else .ok s).bind fun s =>
    if s.bitsRead < s.bitsPut then storedbit fb { s with bitsRead := s.bitsRead + 1 } s.bitsRead
    else .ok (s.bitsRead == s.bitsPut, { s with bitsRead := s.bitsRead + 1 })

/-- `getbitAtEnd`. -/
def getbitAtEnd (fb : Array UInt8) (s : RState) : Except Refused (Bool × RState) :=
  match s.batch with
  | none => storedbit fb { s with bitsRead := s.bitsRead + 1 } 0
  | some b => getbitEndB fb b s

/-- `getbit`. -/
def getbit (fb : Array UInt8) (s : RState) : Except Refused (Bool × RState) :=
  if s.bitIndex = s.segEnd then getbitAtEnd fb s else segbit { s with bitsRead := s.bitsRead + 1 }

/-- The first sixteen bits of `reset`, shifted into `value`. -/
def readValue (fb : Array UInt8) : Nat → RState → Except Refused RState
  | 0, s => .ok s
  | k + 1, s => (getbit fb s).bind fun (bit, s') =>
    readValue fb k { s' with value := (s'.value * 2 + bit.toNat) % 65536 }

/-- `reset`: the batch's first segment is mapped, whatever its offset is,
and sixteen bits are read. -/
def reset (fb : Array UInt8) (b : Batch) : Except Refused RState :=
  (mapSeg fb b.head).bind fun (bits, nx) =>
    readValue fb 16 { batch := some b, seg := b.head, bits := bits, next := nx }

/-- `finish`. -/
def finish (s : RState) : RState := { s with batch := none, segEnd := 32704 }

/-- `bitLimit()`. -/
def bitLimit (fb : Array UInt8) (s : RState) : Except Refused RState :=
  if s.limitKnown = true then .ok s else lookAgain fb s

/-- `pastEnd`. -/
def pastEnd (fb : Array UInt8) (s : RState) : Except Refused (Bool × RState) :=
  (if s.bitsRead > s.bitsPut ∧ s.batch.isSome = true then look fb s else .ok s).bind fun s =>
    (bitLimit fb s).bind fun s =>
      if s.bitsRead > s.limit then
        (lookAgain fb s).bind fun s => .ok (decide (s.bitsRead > s.limit), s)
      else .ok (false, s)

/-- `bitsLeft`. -/
def bitsLeft (fb : Array UInt8) (refresh : Bool) (s : RState) : Except Refused (Nat × RState) :=
  (if refresh = true then lookAgain fb s else bitLimit fb s).bind fun s => .ok (s.limit - s.bitsRead, s)

/-- `maxArrayLength`, in the code's 64 bits. -/
def maxArrayLength (fb : Array UInt8) (refresh : Bool) (s : RState) : Except Refused (Nat × RState) :=
  (bitsLeft fb refresh s).bind fun (l, s) =>
    .ok (max 1000000 ((l + 1) * 49152 % 18446744073709551616), s)

/-- `checkedArrayLength`. -/
def checkedArrayLength (fb : Array UInt8) (n : Nat) (s : RState) : Except Refused RState :=
  (maxArrayLength fb false s).bind fun (m, s) =>
    if n > m then
      (maxArrayLength fb true s).bind fun (m, s) =>
        if n > m then (bitsLeft fb false s).bind fun (l, _) => .error (.arrayLength n l) else .ok s
    else .ok s

/-- `arrayCapacity`. -/
def arrayCapacity (fb : Array UInt8) (n : Nat) (s : RState) : Except Refused (Nat × RState) :=
  (bitsLeft fb false s).bind fun (l, s) => .ok (min n (l + 1), s)

/-! ## What a reader with a batch keeps true -/

/-- What a reader that has looked at its batch knows of it: the segment its
walk ended at has no link, and the bits put are those of the segments before
it and the batch's position in it, held to a segment's bits. -/
structure Known (fb : Array UInt8) (b : Batch) (s : RState) : Prop where
  seen : s.seenCount = b.count
  tail : ∃ bits, mapSeg fb s.tail = .ok (bits, 0)
  head : s.tail = 0 → b.head = 0 ∧ s.full = 0
  put : s.bitsPut = s.full * 32704 + min b.bitIndex 32704
  limit : s.limit = s.bitsPut + (if b.roll ≤ 32704 then b.roll else 0) + 16
  full : s.full ≤ fb.size / 4096 + 1

theorem Known.of_eq {fb : Array UInt8} {b : Batch} {s s' : RState} (hk : Known fb b s)
    (h1 : s'.seenCount = s.seenCount) (h2 : s'.tail = s.tail) (h3 : s'.full = s.full)
    (h4 : s'.bitsPut = s.bitsPut) (h5 : s'.limit = s.limit) : Known fb b s' :=
  ⟨by rw [h1]; exact hk.seen, by rw [h2]; exact hk.tail, by rw [h2, h3]; exact hk.head,
   by rw [h4, h3]; exact hk.put, by rw [h5, h4]; exact hk.limit, by rw [h3]; exact hk.full⟩

/-- What holds of a reader of the batch `b` from `reset` on: the segment it
holds is one that was mapped, with the file's bytes; its place in it is not
past the segment's bits; and the place where it stops to look is as far on
as there are bits put and not read, or the end of the segment. -/
structure Inv (fb : Array UInt8) (b : Batch) (s : RState) : Prop where
  batch : s.batch = some b
  cur : mapSeg fb s.seg = .ok (s.bits, s.next)
  idx : s.bitIndex ≤ 32704
  segEnd : s.segEnd = min 32704 (s.bitIndex + (s.bitsPut - s.bitsRead))
  fresh : s.limitKnown = false → s.bitsPut = 0 ∧ s.bitsRead = 0 ∧ s.tail = 0
  known : s.limitKnown = true → Known fb b s

theorem Inv.mk' {fb : Array UInt8} {b : Batch} {s : RState} (hb : s.batch = some b)
    (hc : mapSeg fb s.seg = .ok (s.bits, s.next)) (hi : s.bitIndex ≤ 32704)
    (he : s.segEnd = min 32704 (s.bitIndex + (s.bitsPut - s.bitsRead)))
    (hl : s.limitKnown = true) (hk : Known fb b s) : Inv fb b s :=
  ⟨hb, hc, hi, he, fun h => absurd (hl.symm.trans h) (by decide), fun _ => hk⟩

theorem Inv.lk {fb : Array UInt8} {b : Batch} {s : RState} (h : Inv fb b s) (hne : s.bitsRead ≠ s.bitsPut) :
    s.limitKnown = true := by
  cases hl : s.limitKnown with
  | true => rfl
  | false => have := h.fresh hl; omega

theorem Inv.withValue {fb : Array UInt8} {b : Batch} {s : RState} (h : Inv fb b s) (v : Nat) :
    Inv fb b { s with value := v } :=
  ⟨h.batch, h.cur, h.idx, h.segEnd, h.fresh, fun hl => (h.known hl).of_eq rfl rfl rfl rfl rfl⟩

/-- **Every bit a reader takes from a segment is inside one that was
mapped**: the segment is aligned and inside the file, its bytes are the
file's, and the reader's place is not past its 4088 bytes of bits (`segbit`
reads only before that place, see `getbit_res`). -/
theorem Inv.inside {fb : Array UInt8} {b : Batch} {s : RState} (h : Inv fb b s) :
    s.seg % 8 = 0 ∧ s.seg + 4096 ≤ fb.size ∧ s.bits = fb.extract s.seg (s.seg + 4096) ∧
      s.bitIndex ≤ 32704 :=
  have h' := ((mapSeg_res fb s.seg).of_ok h.cur).2
  ⟨h'.1, h'.2.1, h'.2.2, h.idx⟩

theorem RState.same {s : RState} {t f c l : Nat} (h1 : t = s.tail) (h2 : f = s.full)
    (h3 : c = s.seenCount) (h4 : l = s.limit) (h5 : s.limitKnown = true) :
    ({ s with tail := t, full := f, seenCount := c, limitKnown := true, limit := l } : RState) = s := by
  subst h1 h2 h3 h4
  cases s
  simp only at h5
  subst h5
  rfl

/-- A reader that knows its batch finds nothing new in a file that has not
changed. -/
theorem lookAgainB_known {fb : Array UInt8} {b : Batch} {s : RState} (hk : Known fb b s)
    (hl : s.limitKnown = true) : lookAgainB fb b s = .ok s := by
  obtain ⟨bits, ht⟩ := hk.tail
  have h1 : (if s.tail = 0 then b.head else s.tail) = s.tail := by
    by_cases h0 : s.tail = 0
    · rw [if_pos h0, (hk.head h0).1, h0]
    · rw [if_neg h0]
  have h2 : (if s.tail = 0 then 0 else s.full) = s.full := by
    by_cases h0 : s.tail = 0
    · rw [if_pos h0, (hk.head h0).2]
    · rw [if_neg h0]
  unfold lookAgainB
  rw [h1, h2, tailWalk, ht]
  simp only [ok_bind, if_true]
  unfold setBitsPut
  rw [if_pos (by show _ ≤ s.bitsPut; rw [hk.put]; exact Nat.le_refl _)]
  exact congrArg Except.ok (RState.same rfl rfl hk.seen.symm (by rw [hk.limit, hk.put]) hl)

theorem lookAgain_some {fb : Array UInt8} {b : Batch} {s : RState} (hb : s.batch = some b) :
    lookAgain fb s = lookAgainB fb b s := by simp only [lookAgain, hb]

theorem look_some {fb : Array UInt8} {b : Batch} {s : RState} (hb : s.batch = some b) :
    look fb s = lookB fb b s := by simp only [look, hb]

theorem getbitAtEnd_some {fb : Array UInt8} {b : Batch} {s : RState} (hb : s.batch = some b) :
    getbitAtEnd fb s = getbitEndB fb b s := by simp only [getbitAtEnd, hb]

theorem lookB_known {fb : Array UInt8} {b : Batch} {s : RState} (hk : Known fb b s)
    (hl : s.limitKnown = true) : lookB fb b s = .ok s := by
  unfold lookB
  rw [if_neg fun hc => hc.elim (fun h0 => absurd (hl.symm.trans h0) (by decide)) (fun h1 => h1 hk.seen.symm)]

theorem lookAgainB_res {fb : Array UInt8} {b : Batch} {s : RState} (h : Inv fb b s) :
    Res (lookAgainB fb b s) (fun s1 => Inv fb b s1 ∧ s1.limitKnown = true ∧ s1.bitsRead = s.bitsRead ∧
      (s.limitKnown = true → s1 = s)) := by
  by_cases hl : s.limitKnown = true
  · rw [lookAgainB_known (h.known hl) hl]; exact Res.ok ⟨h, hl, rfl, fun _ => rfl⟩
  · have hl' : s.limitKnown = false := by cases hx : s.limitKnown with
      | true => exact absurd hx hl
      | false => rfl
    obtain ⟨hp, hr, ht⟩ := h.fresh hl'
    unfold lookAgainB
    rw [if_pos ht, if_pos ht]
    refine Res.bind (tailWalk_res fb (fb.size / 4096 + 2 + 1) b.head 0 (by omega) (by omega)) ?_
    intro ⟨tail, full⟩ ⟨ha, hb0, hf⟩
    have hfull : full ≤ fb.size / 4096 + 1 := by
      have hf' : full = 0 ∨ full ≤ fb.size / 4096 + 1 := hf
      rcases hf' with hf' | hf' <;> omega
    show Res (setBitsPut fb _ _) _
    unfold setBitsPut
    by_cases hput : full * 32704 + min b.bitIndex 32704 ≤ s.bitsPut
    · rw [if_pos (by exact hput)]
      have hpe : s.bitsPut = full * 32704 + min b.bitIndex 32704 := by omega
      exact Res.ok ⟨Inv.mk' h.batch h.cur h.idx h.segEnd rfl
        ⟨rfl, ha, hb0, hpe, by show _ = s.bitsPut + _ + 16; rw [hpe], hfull⟩, rfl, rfl, fun h' => absurd h' hl⟩
    · rw [if_neg (by exact hput), if_pos (by show s.bitsRead ≤ s.bitsPut; omega)]
      exact Res.ok ⟨Inv.mk' h.batch h.cur h.idx
        (by show min 32704 (s.bitIndex + (_ - min s.bitsRead s.bitsPut)) = min 32704 (s.bitIndex + (_ - s.bitsRead)); rw [hr, hp]; rfl)
        rfl ⟨rfl, ha, hb0, rfl, rfl, hfull⟩, rfl, rfl, fun h' => absurd h' hl⟩

theorem lookB_res {fb : Array UInt8} {b : Batch} {s : RState} (h : Inv fb b s) :
    Res (lookB fb b s) (fun s1 => Inv fb b s1 ∧ s1.limitKnown = true ∧ s1.bitsRead = s.bitsRead ∧
      (s.limitKnown = true → s1 = s)) := by
  unfold lookB
  by_cases hc : s.limitKnown = false ∨ b.count ≠ s.seenCount
  · rw [if_pos hc]; exact lookAgainB_res h
  · rw [if_neg hc]
    have hl : s.limitKnown = true := by cases hx : s.limitKnown with
      | true => rfl
      | false => exact absurd (.inl hx) hc
    exact Res.ok ⟨h, hl, rfl, fun _ => rfl⟩

theorem storedbit_res {fb : Array UInt8} {b : Batch} {s : RState} {pos : Nat} (hb : s.batch = some b)
    (hc : mapSeg fb s.seg = .ok (s.bits, s.next)) (hi : s.bitIndex ≤ 32704)
    (he : s.segEnd = min 32704 (s.bitIndex + (s.bitsPut - pos))) (hat : pos < s.bitsPut)
    (hr : s.bitsRead = pos + 1) (hl : s.limitKnown = true) (hk : Known fb b s) :
    Res (storedbit fb s pos) (fun r => Inv fb b r.2 ∧ r.2.bitsRead = s.bitsRead ∧ r.2.limitKnown = true ∧
      r.2.bitsPut = s.bitsPut ∧ r.2.limit = s.limit) := by
  unfold storedbit
  by_cases h1 : s.bitIndex = 32704
  · rw [if_pos h1]
    by_cases h2 : s.next = 0
    · rw [if_pos h2]
      exact Res.ok ⟨Inv.mk' hb hc hi
        (by show s.segEnd = min 32704 (s.bitIndex + (s.bitsPut - s.bitsRead)); omega) hl hk, rfl, hl, rfl, rfl⟩
    · rw [if_neg h2]
      refine Res.bind (mapSeg_res fb s.next) ?_
      intro ⟨bits, nx⟩ ⟨hm, _⟩
      show Res (segbit _) _
      rw [segbit_ok (by show (0 : Nat) < 32704; decide)]
      have hsome : s.batch.isSome = true := by rw [hb]; rfl
      exact Res.ok ⟨Inv.mk' hb hm (by show (0 + 1 : Nat) ≤ 32704; decide)
        (by show (if s.batch.isSome = true then min 32704 (s.bitsPut - pos) else s.segEnd) =
              min 32704 (0 + 1 + (s.bitsPut - s.bitsRead))
            rw [if_pos hsome]; omega)
        hl (hk.of_eq rfl rfl rfl rfl rfl), rfl, hl, rfl, rfl⟩
  · rw [if_neg h1, segbit_ok (by omega)]
    exact Res.ok ⟨Inv.mk' hb hc (by show s.bitIndex + 1 ≤ 32704; omega)
      (by show s.segEnd = min 32704 (s.bitIndex + 1 + (s.bitsPut - s.bitsRead)); omega)
      hl (hk.of_eq rfl rfl rfl rfl rfl), rfl, hl, rfl, rfl⟩

/-- **A bit is read inside a mapped segment, and the reader goes on as it
was**: from a reader that keeps `Inv`, `getbit` gives a bit and a reader that
keeps it, or a refusal the code makes; never the model's mark for a bit
outside a segment's bits. One bit is counted, and the bits put and the limit
stay what the reader knew them to be. -/
theorem getbit_res {fb : Array UInt8} {b : Batch} {s : RState} (h : Inv fb b s) :
    Res (getbit fb s) (fun r => Inv fb b r.2 ∧ r.2.bitsRead = s.bitsRead + 1 ∧ r.2.limitKnown = true ∧
      (s.limitKnown = true → r.2.bitsPut = s.bitsPut ∧ r.2.limit = s.limit)) := by
  unfold getbit
  by_cases he : s.bitIndex = s.segEnd
  · rw [if_pos he, getbitAtEnd_some h.batch]
    unfold getbitEndB
    refine Res.bind (P := fun s1 => Inv fb b s1 ∧ s1.limitKnown = true ∧ s1.bitsRead = s.bitsRead ∧
      (s.limitKnown = true → s1 = s)) ?_ ?_
    · by_cases hq : s.bitsRead = s.bitsPut
      · rw [if_pos hq]; exact lookB_res h
      · rw [if_neg hq]; exact Res.ok ⟨h, h.lk hq, rfl, fun _ => rfl⟩
    · intro s1 ⟨h1, hl1, hr1, hs1⟩
      have hk1 := h1.known hl1
      have hsame : s.limitKnown = true → s1.bitsPut = s.bitsPut ∧ s1.limit = s.limit :=
        fun hl => by rw [hs1 hl]; exact ⟨rfl, rfl⟩
      show Res (if s1.bitsRead < s1.bitsPut then _ else _) _
      by_cases hlt : s1.bitsRead < s1.bitsPut
      · rw [if_pos hlt]
        refine Res.mono (storedbit_res (s := { s1 with bitsRead := s1.bitsRead + 1 }) h1.batch h1.cur
          h1.idx h1.segEnd hlt rfl hl1 (hk1.of_eq rfl rfl rfl rfl rfl)) ?_
        intro r ⟨hi', hr', hl', hp', hlim'⟩
        have hr'' : r.2.bitsRead = s1.bitsRead + 1 := hr'
        have hp'' : r.2.bitsPut = s1.bitsPut := hp'
        have hlim'' : r.2.limit = s1.limit := hlim'
        refine ⟨hi', by omega, hl', fun hl => ?_⟩
        rw [hp'', hlim'']; exact hsame hl
      · rw [if_neg hlt]
        have hse := h1.segEnd
        exact Res.ok ⟨Inv.mk' h1.batch h1.cur h1.idx
          (by show s1.segEnd = min 32704 (s1.bitIndex + (s1.bitsPut - (s1.bitsRead + 1))); omega)
          hl1 (hk1.of_eq rfl rfl rfl rfl rfl), by show s1.bitsRead + 1 = s.bitsRead + 1; omega, hl1, hsame⟩
  · rw [if_neg he]
    have hse := h.segEnd
    have hix := h.idx
    have hx : s.bitIndex < 32704 ∧ s.bitsRead < s.bitsPut := by omega
    have hl := h.lk (by omega)
    rw [segbit_ok (s := { s with bitsRead := s.bitsRead + 1 }) hx.1]
    exact Res.ok ⟨Inv.mk' h.batch h.cur (by show s.bitIndex + 1 ≤ 32704; omega)
      (by show s.segEnd = min 32704 (s.bitIndex + 1 + (s.bitsPut - (s.bitsRead + 1))); omega)
      hl ((h.known hl).of_eq rfl rfl rfl rfl rfl), rfl, hl, fun _ => ⟨rfl, rfl⟩⟩

/-- **No stored bit is taken past the bits that were put**: a reader that
has read them all takes nothing more from its segments. What it reads is a
1 and then 0s, and its place in its segment stays where it is. -/
theorem getbit_past {fb : Array UInt8} {b : Batch} {s : RState} (h : Inv fb b s) (hl : s.limitKnown = true)
    (hp : s.bitsPut ≤ s.bitsRead) :
    getbit fb s = .ok (s.bitsRead == s.bitsPut, { s with bitsRead := s.bitsRead + 1 }) := by
  have hse := h.segEnd
  have hix := h.idx
  have he : s.bitIndex = s.segEnd := by omega
  unfold getbit
  rw [if_pos he, getbitAtEnd_some h.batch]
  unfold getbitEndB
  by_cases hq : s.bitsRead = s.bitsPut
  · rw [if_pos hq, lookB_known (h.known hl) hl]
    simp only [ok_bind]
    rw [if_neg (by omega)]
  · rw [if_neg hq]
    simp only [ok_bind]
    rw [if_neg (by omega)]

theorem readValue_res {fb : Array UInt8} {b : Batch} : ∀ (k : Nat) (s : RState), Inv fb b s →
    Res (readValue fb k s) (fun s' => Inv fb b s' ∧ s'.bitsRead = s.bitsRead + k ∧
      (s.limitKnown = true ∨ 0 < k → s'.limitKnown = true))
  | 0, s, h => by
    rw [readValue]
    exact Res.ok ⟨h, rfl, fun hk => hk.elim id (fun h0 => absurd h0 (Nat.lt_irrefl 0))⟩
  | k + 1, s, h => by
    rw [readValue]
    refine Res.bind (getbit_res h) ?_
    intro ⟨bit, s1⟩ ⟨h1, hr1, hl1, _⟩
    refine Res.mono (readValue_res k _ (Inv.withValue h1 _)) ?_
    intro s2 ⟨h2, hr2, hl2⟩
    have a : s2.bitsRead = s1.bitsRead + k := hr2
    have c : s1.bitsRead = s.bitsRead + 1 := hr1
    exact ⟨h2, by omega, fun _ => hl2 (.inl hl1)⟩

/-- **A reader that `reset` gives keeps `Inv`**, knows its batch and has
read sixteen bits; or `reset` refuses as the code does. -/
theorem reset_res (fb : Array UInt8) (b : Batch) :
    Res (reset fb b) (fun s => Inv fb b s ∧ s.limitKnown = true ∧ s.bitsRead = 16) := by
  unfold reset
  refine Res.bind (mapSeg_res fb b.head) ?_
  intro ⟨bits, nx⟩ ⟨hm, _⟩
  refine Res.mono (readValue_res 16 _ ⟨rfl, hm, Nat.zero_le _,
    by show (0 : Nat) = min 32704 (0 + (0 - 0)); decide, fun _ => ⟨rfl, rfl, rfl⟩,
    fun hl => absurd hl (by show ¬(false = true); decide)⟩) ?_
  intro s ⟨h, hr, hl⟩
  have a : s.bitsRead = 0 + 16 := hr
  exact ⟨h, hl (.inr (by decide)), by omega⟩

/-! ## The limit, and the lengths of arrays -/

/-- **The bits a reader may take are bounded by what the file holds**: the
bits put are no more than those of one segment for each the file has room
for, and one, and the limit is past them by a `roll` of at most a segment's
bits and the sixteen a decoder reads ahead. -/
theorem limit_le {fb : Array UInt8} {b : Batch} {s : RState} (h : Inv fb b s) (hl : s.limitKnown = true) :
    s.bitsPut ≤ (fb.size / 4096 + 2) * 32704 ∧ s.limit ≤ s.bitsPut + 32704 + 16 := by
  have hk := h.known hl
  have h1 := hk.put
  have h2 := hk.limit
  have h3 := hk.full
  refine ⟨by omega, ?_⟩
  by_cases hr : b.roll ≤ 32704
  · rw [if_pos hr] at h2; omega
  · rw [if_neg hr] at h2; omega

theorem lookAgain_known {fb : Array UInt8} {b : Batch} {s : RState} (h : Inv fb b s)
    (hl : s.limitKnown = true) : lookAgain fb s = .ok s := by
  rw [lookAgain_some h.batch, lookAgainB_known (h.known hl) hl]

theorem bitLimit_known {fb : Array UInt8} {s : RState} (hl : s.limitKnown = true) : bitLimit fb s = .ok s := by
  unfold bitLimit; rw [if_pos hl]

/-- `pastEnd` of a reader that knows its batch: whether it has read past
the limit. -/
theorem pastEnd_known {fb : Array UInt8} {b : Batch} {s : RState} (h : Inv fb b s)
    (hl : s.limitKnown = true) : pastEnd fb s = .ok (decide (s.bitsRead > s.limit), s) := by
  unfold pastEnd
  rw [look_some h.batch, lookB_known (h.known hl) hl]
  simp only [ite_self, ok_bind]
  rw [bitLimit_known hl]
  simp only [ok_bind]
  rw [lookAgain_known h hl]
  by_cases hc : s.bitsRead > s.limit <;> simp [hc, ok_bind]

theorem bitsLeft_known {fb : Array UInt8} {b : Batch} {s : RState} (h : Inv fb b s)
    (hl : s.limitKnown = true) (refresh : Bool) :
    bitsLeft fb refresh s = .ok (s.limit - s.bitsRead, s) := by
  unfold bitsLeft
  cases refresh <;> simp [lookAgain_known h hl, bitLimit_known hl, ok_bind]

theorem maxArrayLength_known {fb : Array UInt8} {b : Batch} {s : RState} (h : Inv fb b s)
    (hl : s.limitKnown = true) (refresh : Bool) : maxArrayLength fb refresh s =
      .ok (max 1000000 ((s.limit - s.bitsRead + 1) * 49152 % 18446744073709551616), s) := by
  unfold maxArrayLength
  rw [bitsLeft_known h hl]
  rfl

/-- `checkedArrayLength` of a reader that knows its batch. -/
theorem checkedArrayLength_known {fb : Array UInt8} {b : Batch} {s : RState} (h : Inv fb b s)
    (hl : s.limitKnown = true) (n : Nat) : checkedArrayLength fb n s =
      if n ≤ max 1000000 ((s.limit - s.bitsRead + 1) * 49152 % 18446744073709551616) then .ok s
      else .error (.arrayLength n (s.limit - s.bitsRead)) := by
  unfold checkedArrayLength
  simp only [maxArrayLength_known h hl, bitsLeft_known h hl, ok_bind]
  by_cases hn : n ≤ max 1000000 ((s.limit - s.bitsRead + 1) * 49152 % 18446744073709551616)
  · rw [if_neg (Nat.not_lt.mpr hn), if_pos hn]
  · rw [if_pos (Nat.lt_of_not_le hn), if_pos (Nat.lt_of_not_le hn), if_neg hn]

/-- **No length is accepted that the bits left could not hold**: a length
that passes is at most a million (what is accepted of elements that take no
bits) or 49152 for each bit left in the batch and one more; the bits left
are those up to the limit of `limit_le`. -/
theorem checkedArrayLength_bound {fb : Array UInt8} {b : Batch} {s s' : RState} {n : Nat} (h : Inv fb b s)
    (hl : s.limitKnown = true) (hc : checkedArrayLength fb n s = .ok s') :
    s' = s ∧ (n ≤ 1000000 ∨ n ≤ (s.limit - s.bitsRead + 1) * 49152) := by
  rw [checkedArrayLength_known h hl] at hc
  by_cases hn : n ≤ max 1000000 ((s.limit - s.bitsRead + 1) * 49152 % 18446744073709551616)
  · rw [if_pos hn] at hc
    injection hc with hc
    have := Nat.mod_le ((s.limit - s.bitsRead + 1) * 49152) 18446744073709551616
    exact ⟨hc.symm, by omega⟩
  · rw [if_neg hn] at hc; cases hc

/-- **Room is made for no more elements than there are bits left, and
one**, whatever length was read. -/
theorem arrayCapacity_known {fb : Array UInt8} {b : Batch} {s : RState} (h : Inv fb b s)
    (hl : s.limitKnown = true) (n : Nat) :
    arrayCapacity fb n s = .ok (min n (s.limit - s.bitsRead + 1), s) := by
  unfold arrayCapacity
  rw [bitsLeft_known h hl]
  rfl

/-! ## The nodes of a series -/

/-- The three words of a node. -/
def nodeAt (fb : Array UInt8) (n : Nat) : Except Refused (Nat × Nat × Nat) :=
  (mapIn fb n 24).bind fun bs =>
    .ok (fromLE (bs.take 8), fromLE ((bs.drop 8).take 8), fromLE (bs.drop 16))

theorem nodeAt_res (fb : Array UInt8) (n : Nat) : Res (nodeAt fb n) (fun _ => n + 24 ≤ fb.size) :=
  Res.bind (mapIn_res fb n 24) fun _ h => Res.ok h.1

/-- The walk of `crseries::loadReadState`: the batch of every node, up to a
node that `isCSeqNode` says is not one (its first word is 0) or a link that
is 0. -/
def nodeWalk (fb : Array UInt8) : Nat → Nat → Nat → List Nat → Except Refused (List Nat)
  | 0, _, _, _ => .error .fuel
  | fuel + 1, root, steps, acc =>
    if root = 0 then .ok acc.reverse
    else if steps + 1 > 1 + fb.size / 24 then .error .cycle
    else (nodeAt fb root).bind fun (tag, bref, nxt) =>
      if tag = 0 then .ok acc.reverse else nodeWalk fb fuel nxt (steps + 1) (bref :: acc)

/-- **The walk of a series' nodes stops, by itself**, and every node it
reads is inside the file. Nodes whose links come back on themselves are
refused once more nodes are read than the file has room for, so no more
batches are remembered than that and one. -/
theorem nodeWalk_res (fb : Array UInt8) : ∀ fuel root steps acc, 0 < fuel → fb.size / 24 + 2 ≤ fuel + steps →
    acc.length = steps → steps ≤ 1 + fb.size / 24 →
    Res (nodeWalk fb fuel root steps acc) (fun q => q.length ≤ 1 + fb.size / 24)
  | 0, _, _, _, h, _, _, _ => by omega
  | fuel + 1, root, steps, acc, _, hf, ha, hs => by
    rw [nodeWalk]
    by_cases h0 : root = 0
    · rw [if_pos h0]; exact Res.ok (by rw [List.length_reverse]; omega)
    · rw [if_neg h0]
      by_cases hc : steps + 1 > 1 + fb.size / 24
      · rw [if_pos hc]; exact (rfl : Refused.cycle.byCode = true)
      · rw [if_neg hc]
        refine Res.bind (nodeAt_res fb root) ?_
        intro ⟨tag, bref, nxt⟩ _
        show Res (if tag = 0 then _ else _) _
        by_cases ht : tag = 0
        · rw [if_pos ht]; exact Res.ok (by rw [List.length_reverse]; omega)
        · rw [if_neg ht]
          exact nodeWalk_res fb fuel nxt (steps + 1) (bref :: acc) (by omega) (by omega)
            (by rw [List.length_cons, ha]) (by omega)

/-- What `crseries` holds: the batches still to read, the bit reader of the
one it is reading (none once it is released), and the values read of it. -/
structure CState where
  queue : List Nat
  rs : Option RState
  count : Nat

/-- `crseries::loadNextNode`, for a model of `msz` bytes: the next batch is
mapped, its bits are reset, and its first model is mapped. -/
def loadNext (fb : Array UInt8) (msz : Nat) (c : CState) : Except Refused (Bool × CState) :=
  match c.queue with
  | [] => .ok (false, { c with rs := none })
  | ref :: rest =>
    (mapBatch fb ref).bind fun b => (reset fb b).bind fun rs => (mapIn fb b.initModel msz).bind fun _ =>
      .ok (true, ⟨rest, some rs, 0⟩)

/-- The constructor of `crseries`, from where the series' root word is. -/
def openSeries (fb : Array UInt8) (msz rootPos : Nat) : Except Refused CState :=
  (mapIn fb rootPos 8).bind fun bs =>
    (nodeWalk fb (fb.size / 24 + 2 + 1) (fromLE bs) 0 []).bind fun q =>
      (loadNext fb msz ⟨q, none, 0⟩).bind fun (_, c) => .ok c

/-- `crseries::next` for values that take no bits (`unit`): whether there is
another value. -/
def seriesNext (fb : Array UInt8) (msz : Nat) : Nat → CState → Except Refused (Bool × CState)
  | 0, _ => .error .fuel
  | fuel + 1, c =>
    match c.rs with
    | none => .ok (false, c)
    | some rs =>
      if c.count ≥ (rs.batch.map (·.count)).getD 0 then
        (loadNext fb msz c).bind fun (more, c') =>
          if more = true then seriesNext fb msz fuel c' else .ok (false, c')
      else (pastEnd fb rs).bind fun (past, rs') =>
        if past = true then .ok (false, { c with rs := some rs' })
        else .ok (true, { c with rs := some rs', count := c.count + 1 })

/-! ## A writer that goes on from a stored batch -/

/-- The walk of `cwbitstream::initFromRoot` to the last node that has a
batch (a first word of 1): that node and where its batch is. The node after
it is the one the next batch is stored with, and is refused unless it is
empty (a first word of 0). -/
def lastNode (fb : Array UInt8) : Nat → Nat → Nat → Nat → Nat → Except Refused (Nat × Nat)
  | 0, _, _, _, _ => .error .fuel
  | fuel + 1, cur, bref, nxt, steps =>
    (nodeAt fb nxt).bind fun (tag, bref', nxt') =>
      if tag = 1 then
        if steps + 1 > 1 + fb.size / 24 then .error .cycle
        else lastNode fb fuel nxt bref' nxt' (steps + 1)
      else if tag > 1 then .error (.node nxt)
      else .ok (cur, bref)

theorem lastNode_res (fb : Array UInt8) : ∀ fuel cur bref nxt steps, 0 < fuel → fb.size / 24 + 2 ≤ fuel + steps →
    Res (lastNode fb fuel cur bref nxt steps) (fun _ => True)
  | 0, _, _, _, _, h, _ => by omega
  | fuel + 1, cur, bref, nxt, steps, _, hf => by
    rw [lastNode]
    refine Res.bind (nodeAt_res fb nxt) ?_
    intro ⟨tag, bref', nxt'⟩ _
    show Res (if tag = 1 then _ else _) _
    by_cases ht : tag = 1
    · rw [if_pos ht]
      by_cases hc : steps + 1 > 1 + fb.size / 24
      · rw [if_pos hc]; exact (rfl : Refused.cycle.byCode = true)
      · rw [if_neg hc]; exact lastNode_res fb fuel nxt bref' nxt' (steps + 1) (by omega) (by omega)
    · rw [if_neg ht]
      by_cases h1 : tag > 1
      · rw [if_pos h1]; exact (rfl : (Refused.node nxt).byCode = true)
      · rw [if_neg h1]; exact Res.ok trivial

/-- `checkWriteState`. -/
def checkWrite (b : Batch) : Except Refused Unit :=
  if b.bitIndex > 32704 then .error .position
  else if b.high > 65535 ∨ b.high < 32768 ∨ b.low ≥ 32768 ∨ (b.low ≥ 16384 ∧ b.high < 49152) then
    .error .encoder
  else .ok ()

theorem checkWrite_res (b : Batch) : Res (checkWrite b) (fun _ => b.bitIndex ≤ 32704 ∧
    32768 ≤ b.high ∧ b.high ≤ 65535 ∧ b.low < 32768 ∧ (b.low < 16384 ∨ 49152 ≤ b.high)) := by
  unfold checkWrite
  by_cases h1 : b.bitIndex > 32704
  · rw [if_pos h1]; exact (rfl : Refused.position.byCode = true)
  · rw [if_neg h1]
    by_cases h2 : b.high > 65535 ∨ b.high < 32768 ∨ b.low ≥ 32768 ∨ (b.low ≥ 16384 ∧ b.high < 49152)
    · rw [if_pos h2]; exact (rfl : Refused.encoder.byCode = true)
    · rw [if_neg h2]; exact Res.ok (by omega)

/-- The file after the bits past the stored position in the last segment
are set to 0: the rest of the position's byte, and the bytes after it. -/
def clearTail (fb : Array UInt8) (tail bitIndex : Nat) : Array UInt8 :=
  if bitIndex < 32704 then
    fb.extract 0 (tail + bitIndex / 8) ++
      (fb.extract (tail + bitIndex / 8) (tail + bitIndex / 8 + 1)).map
        (fun x => UInt8.ofNat (x.toNat % 2 ^ (bitIndex % 8))) ++
      Array.replicate (4087 - bitIndex / 8) 0 ++ fb.extract (tail + 4088) fb.size
  else fb

theorem clearTail_size (fb : Array UInt8) (tail bitIndex : Nat) (h : tail + 4096 ≤ fb.size) :
    (clearTail fb tail bitIndex).size = fb.size := by
  unfold clearTail
  by_cases hb : bitIndex < 32704
  · rw [if_pos hb]
    simp only [Array.size_append, Array.size_extract, Array.size_map, Array.size_replicate]
    omega
  · rw [if_neg hb]

/-- The page size and the table of pages that `openFile` loads for the
file's bytes: `FRegion.readFile` for the one version it takes. A file it
does not load has no pages. -/
def pageTable (fb : Array UInt8) : Nat × List Nat :=
  match FRegion.readFile fb.toList 2 2 with
  | .ok img => (img.pageSize, img.pages)
  | .error _ => (0, [])

/-- The check `ensureInDataPages` adds for `sz` bytes at `ref`: not at 0,
and each page they touch is one the table has, with the type data (3). -/
def dataPages (pt : Nat × List Nat) (ref sz : Nat) : Bool :=
  ref != 0 && (List.range ((ref + sz - 1) / pt.1 - ref / pt.1 + 1)).all fun i =>
    FRegion.ptype (pt.2.getD (ref / pt.1 + i) 0) == 3

/-- `ensureInDataPages`, which `mapCBatchToWrite` and `mapCSegmentToWrite`
call before they map. -/
def inData (fb : Array UInt8) (pt : Nat × List Nat) (ref sz : Nat) : Except Refused Unit :=
  if ref + sz ≤ fb.size then (if dataPages pt ref sz = true then .ok () else .error (.notData ref))
  else .error (.data ref sz)

theorem inData_res (fb : Array UInt8) (pt : Nat × List Nat) (ref sz : Nat) :
    Res (inData fb pt ref sz) (fun _ => dataPages pt ref sz = true) := by
  unfold inData
  by_cases h : ref + sz ≤ fb.size
  · rw [if_pos h]
    by_cases hd : dataPages pt ref sz = true
    · rw [if_pos hd]; exact Res.ok hd
    · rw [if_neg hd]; exact (rfl : (Refused.notData ref).byCode = true)
  · rw [if_neg h]; exact (rfl : (Refused.data ref sz).byCode = true)

/-- What is in data pages is not at 0. -/
theorem dataPages_ne_zero {pt : Nat × List Nat} {ref sz : Nat} (h : dataPages pt ref sz = true) :
    ref ≠ 0 := by
  unfold dataPages at h
  intro h0
  rw [h0] at h
  exact absurd h (by simp)

/-- The writer's walk along a batch's segments, each mapped by
`mapCSegmentToWrite`: the segment with no link, and the segments walked. -/
def tailWalkW (fb : Array UInt8) (pt : Nat × List Nat) : Nat → Nat → List Nat → Except Refused (Nat × List Nat)
  | 0, _, _ => .error .fuel
  | fuel + 1, tail, acc =>
    (inData fb pt tail 4096).bind fun _ => (mapSeg fb tail).bind fun (_, next) =>
      if next = 0 then .ok (tail, tail :: acc)
      else if acc.length + 1 > 1 + fb.size / 4096 then .error .cycle
      else tailWalkW fb pt fuel next (tail :: acc)

/-- **Every segment a writer walks is in data pages**, and the walk stops by
itself as a reader's does (`tailWalk_res`): the segment it ends at was
mapped, aligned and inside the file, and has no link. -/
theorem tailWalkW_res (fb : Array UInt8) (pt : Nat × List Nat) : ∀ fuel tail acc, 0 < fuel →
    fb.size / 4096 + 2 ≤ fuel + acc.length → (∀ g ∈ acc, dataPages pt g 4096 = true) →
    Res (tailWalkW fb pt fuel tail acc) (fun r => (∃ bits, mapSeg fb r.1 = .ok (bits, 0)) ∧
      r.1 ∈ r.2 ∧ ∀ g ∈ r.2, dataPages pt g 4096 = true)
  | 0, _, _, h, _, _ => by omega
  | fuel + 1, tail, acc, _, hf, ha => by
    rw [tailWalkW]
    refine Res.bind (inData_res fb pt tail 4096) ?_
    intro _ hd
    have ha' : ∀ g ∈ tail :: acc, dataPages pt g 4096 = true := by
      intro g hg
      rcases List.mem_cons.mp hg with hg | hg
      · rw [hg]; exact hd
      · exact ha g hg
    refine Res.bind (mapSeg_res fb tail) ?_
    intro ⟨bits, next⟩ ⟨hm, _⟩
    show Res (if next = 0 then _ else _) _
    by_cases hn : next = 0
    · rw [if_pos hn]; subst hn
      exact Res.ok ⟨⟨bits, hm⟩, List.mem_cons_self, ha'⟩
    · rw [if_neg hn]
      by_cases hc : acc.length + 1 > 1 + fb.size / 4096
      · rw [if_pos hc]; exact (rfl : Refused.cycle.byCode = true)
      · rw [if_neg hc]
        exact tailWalkW_res fb pt fuel next (tail :: acc) (by omega)
          (by rw [List.length_cons]; omega) ha'

/-- The clearing stores only into the bits of the segment it is given: every
byte before the segment and from the segment's link on is as it was. -/
theorem clearTail_outside (fb : Array UInt8) (tail bitIndex i : Nat) (h : tail + 4096 ≤ fb.size)
    (hi : i < tail ∨ tail + 4088 ≤ i) : (clearTail fb tail bitIndex)[i]? = fb[i]? := by
  unfold clearTail
  by_cases hb : bitIndex < 32704
  · rw [if_pos hb]
    simp only [Array.getElem?_append, Array.size_append, Array.size_extract, Array.size_map,
      Array.size_replicate, Array.getElem?_extract]
    repeat' split
    all_goals first | omega | (congr 1; omega) | rfl | exact (Array.getElem?_eq_none (by omega)).symm
  · rw [if_neg hb]

/-- What `initFromRoot` leaves a writer with. -/
inductive Opened where
  /-- A root with no batch yet: the writer allocates one (not modelled). -/
  | fresh
  /-- The last node, its batch, the last segment, the batch's `scratchModel`
  and the file with the bits past the position cleared. -/
  | found (node batch tail scratch : Nat) (fb : Array UInt8)

/-- `cwbitstream::initFromRoot`. A root node that is neither empty nor a
batch's is refused. The batch and every segment are mapped as a writer maps
them, in data pages only. The stored state is checked before the
segments are walked and again after the bits are cleared, as the batch read
then is what is in the file after the clearing. The file is changed by the
clearing alone, and the model gives the changed file only where a writer
opens. -/
def openWriter (fb : Array UInt8) (root : Nat) : Except Refused Opened :=
  (nodeAt fb root).bind fun (tag, bref, nxt) =>
    if tag > 1 then .error (.node root)
    else if tag = 1 then
      (lastNode fb (fb.size / 24 + 2 + 1) root bref nxt 0).bind fun (node, bref) =>
        (inData fb (pageTable fb) bref 48).bind fun _ =>
        (mapBatch fb bref).bind fun b => (checkWrite b).bind fun _ =>
          (tailWalkW fb (pageTable fb) (fb.size / 4096 + 2 + 1) b.head []).bind fun (tail, _) =>
            (mapBatch (clearTail fb tail b.bitIndex) bref).bind fun b' => (checkWrite b').bind fun _ =>
              .ok (.found node bref tail b'.scratchModel (clearTail fb tail b.bitIndex))
    else .ok .fresh

/-- **A writer goes on only from a state it could have left**: the walks to
the last node and the last segment stop, the batch and the segment it is
left with are aligned and inside the file, the clearing changes no length,
and the batch as it is after the clearing has a position inside its segment
(or just at its end) and an encoder range the encoder leaves. -/
theorem openWriter_res (fb : Array UInt8) (root : Nat) : Res (openWriter fb root) (fun r =>
    match r with
    | .fresh => True
    | .found _ bref tail _ fb' => bref % 8 = 0 ∧ bref + 48 ≤ fb.size ∧ tail % 8 = 0 ∧
        tail + 4096 ≤ fb.size ∧ fb'.size = fb.size ∧
        ∃ b', mapBatch fb' bref = .ok b' ∧ b'.bitIndex ≤ 32704 ∧ 32768 ≤ b'.high ∧ b'.high ≤ 65535 ∧
          b'.low < 32768 ∧ (b'.low < 16384 ∨ 49152 ≤ b'.high)) := by
  unfold openWriter
  refine Res.bind (nodeAt_res fb root) ?_
  intro ⟨tag, bref, nxt⟩ _
  show Res (if tag > 1 then _ else if tag = 1 then _ else _) _
  by_cases h1 : tag > 1
  · rw [if_pos h1]; exact (rfl : (Refused.node root).byCode = true)
  rw [if_neg h1]
  by_cases ht : tag = 1
  · rw [if_pos ht]
    refine Res.bind (lastNode_res fb _ root bref nxt 0 (by omega) (by omega)) ?_
    intro ⟨node, bref'⟩ _
    refine Res.bind (inData_res fb _ bref' 48) ?_
    intro _ _
    refine Res.bind (mapBatch_res fb bref') ?_
    intro b ⟨hb1, hb2⟩
    refine Res.bind (checkWrite_res b) ?_
    intro _ _
    refine Res.bind (tailWalkW_res fb _ _ b.head [] (by omega) (by simp only [List.length_nil]; omega)
      (fun _ hg => absurd hg List.not_mem_nil)) ?_
    intro ⟨tail, walked⟩ ⟨⟨bits, hm⟩, _, _⟩
    have hs := ((mapSeg_res fb tail).of_ok hm).2
    refine Res.bind (Res.and_eq (mapBatch_res (clearTail fb tail b.bitIndex) bref')) ?_
    intro b' ⟨hb', _⟩
    refine Res.bind (checkWrite_res b') ?_
    intro _ hc
    exact Res.ok ⟨hb1, hb2, hs.1, hs.2.1, clearTail_size fb tail b.bitIndex hs.2.1, b', hb', hc⟩
  · rw [if_neg ht]; exact Res.ok trivial

/-- A step of `Except.bind` that came out ok. -/
theorem bind_ok {α β : Type} {r : Except Refused α} {f : α → Except Refused β} {y : β}
    (h : r.bind f = .ok y) : ∃ a, r = .ok a ∧ f a = .ok y := by
  cases r with
  | error e => cases h
  | ok a => exact ⟨a, rfl, h⟩

/-- **A writer stores only into data pages, and only when it opens**: a
writer that opens found a root node with a batch (a first word of 1); its
batch is in pages of type data and not at 0; so is every segment it walked
from the batch's head, the one it is left with among them; and the file it
leaves is the file with that segment's bits cleared past the stored
position, every byte before the segment and from its link on as it was. The
model gives a file only here: a refusal has none. -/
theorem openWriter_data {fb fb' : Array UInt8} {root node bref tail scratch : Nat}
    (h : openWriter fb root = .ok (.found node bref tail scratch fb')) :
    (∃ w2 w3, nodeAt fb root = .ok (1, w2, w3)) ∧
    dataPages (pageTable fb) bref 48 = true ∧ bref ≠ 0 ∧
    dataPages (pageTable fb) tail 4096 = true ∧ tail ≠ 0 ∧
    ∃ b walked, mapBatch fb bref = .ok b ∧
      tailWalkW fb (pageTable fb) (fb.size / 4096 + 2 + 1) b.head [] = .ok (tail, walked) ∧
      tail ∈ walked ∧ (∀ g ∈ walked, dataPages (pageTable fb) g 4096 = true ∧ g ≠ 0) ∧
      fb' = clearTail fb tail b.bitIndex ∧
      ∀ i, i < tail ∨ tail + 4088 ≤ i → fb'[i]? = fb[i]? := by
  unfold openWriter at h
  obtain ⟨⟨tag, bref0, nxt⟩, hn, h⟩ := bind_ok h
  have h : (if tag > 1 then _ else if tag = 1 then _ else _) = _ := h
  by_cases h1 : tag > 1
  · rw [if_pos h1] at h; cases h
  rw [if_neg h1] at h
  by_cases ht : tag = 1
  · rw [if_pos ht] at h
    subst ht
    obtain ⟨⟨node', bref'⟩, _, h⟩ := bind_ok h
    obtain ⟨_, hd, h⟩ := bind_ok h
    obtain ⟨b, hb, h⟩ := bind_ok h
    obtain ⟨_, _, h⟩ := bind_ok h
    obtain ⟨⟨tail', walked⟩, hw, h⟩ := bind_ok h
    obtain ⟨b', _, h⟩ := bind_ok h
    obtain ⟨_, _, h⟩ := bind_ok h
    injection h with h
    injection h with e1 e2 e3 e4 e5
    subst e2 e3 e5
    have hbd := (inData_res fb (pageTable fb) bref' 48).of_ok hd
    have hwr := (tailWalkW_res fb (pageTable fb) (fb.size / 4096 + 2 + 1) b.head []
      (by omega) (by simp only [List.length_nil]; omega) (fun _ hg => absurd hg List.not_mem_nil)).of_ok hw
    obtain ⟨⟨bits, hm⟩, hmem, hall⟩ := hwr
    have hs := ((mapSeg_res fb tail').of_ok hm).2
    exact ⟨⟨_, _, hn⟩, hbd, dataPages_ne_zero hbd, hall tail' hmem, dataPages_ne_zero (hall tail' hmem),
      b, walked, hb, hw, hmem, fun g hg => ⟨hall g hg, dataPages_ne_zero (hall g hg)⟩, rfl,
      fun i hi => clearTail_outside fb tail' b.bitIndex i hs.2.1 hi⟩
  · rw [if_neg ht] at h; cases h

end HobbesCore.CSeriesBits
