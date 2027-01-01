/-
What `decompress` does with an array of bytes.

`decompress` (`uncompressBytes` in `lib/hobbes/eval/funcdefs.C`) is given an
array that may hold anything. It reads the length the array begins with
(`uncompressLength`, `HobbesCore/UncompressLen.lean`), makes an array of
that length unless the length is refused, has zlib's `uncompress` fill it
from the bytes after the length, and sets the array's size to the number of
bytes zlib says it wrote. It gives the empty array for an empty array, for
a length that is not all there, for a length above `maxDecompressBytes()`
or above `LONG_MAX`, and when zlib does not answer `Z_OK`.

zlib is not modelled. `inflate source room` stands for `uncompress` given
the bytes `source` and an array of `room` bytes: the bytes it wrote, or
nothing when it did not answer `Z_OK`. The one thing assumed of it, where
anything is, is that it writes no more than the room it was given
(`Bounded`). `compress` (`compressBytes`) is over a `deflate` in the same
way, and the round trip assumes of the two only that `inflate` gives back
what `deflate` was given, in room of exactly its length.

`difftest.sh` has the compiler's `uncompressBytes` and the model read the
same arrays, the model with zlib's own answer for each as its `inflate`
(`difftest/uncompress.C`).
-/
import HobbesCore.UncompressLen

namespace HobbesCore.Uncompress

open HobbesCore.TypeCodec (Bytes)
open HobbesCore.UncompressLen

/-- `uncompress`, as far as `uncompressBytes` uses it: from the source bytes
and the room there is, the bytes written, or nothing when the answer is not
`Z_OK`. -/
abbrev Inflate := Bytes → Nat → Option Bytes

/-- What `uncompressBytes` relies on: no more is written than there is room
for. -/
def Bounded (inflate : Inflate) : Prop :=
  ∀ source room out, inflate source room = some out → out.length ≤ room

/-- The largest `uLong`, which the number of source bytes may not pass. -/
def maxULong : Nat := 2 ^ 64 - 1

/-- `LONG_MAX`, which the length may not pass whatever the limit is. -/
def maxLong : Nat := 2 ^ 63 - 1

/-- The tests `uncompressBytes` makes before it makes an array: the length
of the array it goes on to make, or nothing when it gives the empty array
instead. `cap` is `maxDecompressBytes()`. -/
def room (cap : Nat) (bs : Bytes) : Option Nat :=
  if bs.length = 0 then none
  else if (uncompressLength bs).1 = 0 ∨ bs.length < (uncompressLength bs).1 ∨
      bs.length > maxULong ∨ (uncompressLength bs).2 > cap ∨ (uncompressLength bs).2 > maxLong then
    none
  else some (uncompressLength bs).2

/-- The bytes given to zlib: those after the length. -/
def source (bs : Bytes) : Bytes := bs.drop (uncompressLength bs).1

/-- `uncompressBytes`: the array it gives. -/
def uncompressBytes (inflate : Inflate) (cap : Nat) (bs : Bytes) : Bytes :=
  match room cap bs with
  | none => []
  | some r =>
    match inflate (source bs) r with
    | none => []
    | some out => out

/-- `compress`, as far as `compressBytes` uses it: the compressed bytes, or
nothing when the answer is not `Z_OK`. -/
abbrev Deflate := Bytes → Option Bytes

/-- `compressBytes`: the length and then the compressed bytes, or the empty
array when zlib does not answer `Z_OK`. -/
def compressBytes (deflate : Deflate) (bs : Bytes) : Bytes :=
  match deflate bs with
  | none => []
  | some z => compressLength bs.length ++ z

/-- **The array made is the length that was read**, and that length is
within the limit and within `LONG_MAX`, and the length was all in the
array. -/
theorem room_some {cap : Nat} {bs : Bytes} {r : Nat} (h : room cap bs = some r) :
    r = (uncompressLength bs).2 ∧ r ≤ cap ∧ r ≤ maxLong ∧
      0 < (uncompressLength bs).1 ∧ (uncompressLength bs).1 ≤ bs.length := by
  unfold room at h
  split at h
  · cases h
  · split at h
    · cases h
    · cases h
      omega

/-- **No array longer than the limit is made**, whatever the bytes. -/
theorem room_le_cap {cap : Nat} {bs : Bytes} {r : Nat} (h : room cap bs = some r) : r ≤ cap :=
  (room_some h).2.1

/-- **The bytes given to zlib are in the array**: they and the bytes of the
length are all of it, so the count handed to zlib is the count there is. -/
theorem source_length {cap : Nat} {bs : Bytes} {r : Nat} (h : room cap bs = some r) :
    (uncompressLength bs).1 + (source bs).length = bs.length ∧
      bs.take (uncompressLength bs).1 ++ source bs = bs := by
  have := (room_some h).2.2.2.2
  simp [source]
  omega

/-- **The array made depends on the bytes of the length alone**: with other
bytes after them it is the same, where the limits on the whole are met. -/
theorem room_prefix {cap : Nat} {bs : Bytes} {r : Nat} (h : room cap bs = some r) (rest : Bytes)
    (hl : (bs.take (uncompressLength bs).1 ++ rest).length ≤ maxULong) :
    room cap (bs.take (uncompressLength bs).1 ++ rest) = some r := by
  obtain ⟨hr, hc, hm, hp, hi⟩ := room_some h
  have e := uncompressLength_prefix bs rest hp
  have hlen : (bs.take (uncompressLength bs).1 ++ rest).length
      = (uncompressLength bs).1 + rest.length := by
    simp [List.length_take]; omega
  unfold room
  rw [e]
  rw [if_neg (by omega), if_neg (by omega)]
  rw [hr]

/-- **What is given is what zlib wrote, or nothing.** Either the array is
empty, or an array was made and zlib, given the bytes after the length and
that much room, wrote exactly the bytes given: the size is the count
written, not the length that was read. -/
theorem uncompressBytes_written (inflate : Inflate) (cap : Nat) (bs : Bytes) :
    uncompressBytes inflate cap bs = [] ∨
      ∃ r, room cap bs = some r ∧ inflate (source bs) r = some (uncompressBytes inflate cap bs) := by
  unfold uncompressBytes
  cases hr : room cap bs with
  | none => exact Or.inl rfl
  | some r =>
    cases hi : inflate (source bs) r with
    | none => exact Or.inl (by simp [hi])
    | some out => exact Or.inr ⟨r, rfl, by simp [hi]⟩

/-- **What is given is no longer than the array that was made**, so every
byte of it is one zlib wrote in that array. -/
theorem uncompressBytes_length_le_room {inflate : Inflate} (hb : Bounded inflate) {cap : Nat}
    {bs : Bytes} {r : Nat} (h : room cap bs = some r) :
    (uncompressBytes inflate cap bs).length ≤ r := by
  rcases uncompressBytes_written inflate cap bs with e | ⟨r', hr', hi⟩
  · simp [e]
  · rw [h] at hr'
    cases hr'
    exact hb _ _ _ hi

/-- **What is given is no longer than the limit**, whatever the bytes. -/
theorem uncompressBytes_length_le_cap {inflate : Inflate} (hb : Bounded inflate) (cap : Nat)
    (bs : Bytes) : (uncompressBytes inflate cap bs).length ≤ cap := by
  cases h : room cap bs with
  | none => simp [uncompressBytes, h]
  | some r => exact Nat.le_trans (uncompressBytes_length_le_room hb h) (room_le_cap h)

/-- **The length that was read is given only when zlib wrote that many.**
Where the array given has the length read, zlib filled the array made. -/
theorem uncompressBytes_full (inflate : Inflate) (cap : Nat) (bs : Bytes)
    (h : (uncompressBytes inflate cap bs).length = (uncompressLength bs).2) (hn : (uncompressLength bs).2 ≠ 0) :
    ∃ out, inflate (source bs) (uncompressLength bs).2 = some out ∧
      out.length = (uncompressLength bs).2 ∧ uncompressBytes inflate cap bs = out := by
  rcases uncompressBytes_written inflate cap bs with e | ⟨r, hr, hi⟩
  · rw [e] at h
    exact absurd h.symm hn
  · rw [(room_some hr).1] at hi
    exact ⟨_, hi, h, rfl⟩

/-- **The empty array, and an array with a length above the limit, give the
empty array**, whatever zlib would have done. -/
theorem uncompressBytes_refused (inflate : Inflate) (cap : Nat) (bs : Bytes)
    (h : bs = [] ∨ (uncompressLength bs).1 = 0 ∨ cap < (uncompressLength bs).2) :
    uncompressBytes inflate cap bs = [] := by
  have : room cap bs = none := by
    unfold room
    rcases h with h | h | h
    · simp [h]
    · split
      · rfl
      · rw [if_pos (Or.inl h)]
    · split
      · rfl
      · rw [if_pos (by omega)]
  simp [uncompressBytes, this]

/-- The bytes of a length are at least one. -/
theorem compressLength_length_pos (len : Nat) : 0 < (compressLength len).length := by
  unfold compressLength
  repeat' split
  all_goals simp [HobbesCore.TypeCodec.toLE]

/-- The bytes of a length are at most nine. -/
theorem compressLength_length_le (len : Nat) : (compressLength len).length ≤ 9 := by
  unfold compressLength
  repeat' split
  all_goals simp [HobbesCore.TypeCodec.toLE]

/-- **What was compressed is given back.** For bytes no more than the limit
and than `LONG_MAX`, that zlib compressed and, given the compressed bytes
and room of their length, gives back: `uncompressBytes` of what
`compressBytes` made is the bytes. -/
theorem uncompressBytes_compressBytes (inflate : Inflate) (deflate : Deflate) (cap : Nat)
    (bs z : Bytes) (hd : deflate bs = some z) (hi : inflate z bs.length = some bs)
    (hc : bs.length ≤ cap) (hm : bs.length ≤ maxLong) (hz : z.length + 9 ≤ maxULong) :
    uncompressBytes inflate cap (compressBytes deflate bs) = bs := by
  have hlt : bs.length < 2 ^ 64 := by unfold maxLong at hm; omega
  have e := uncompressLength_compressLength bs.length z hlt
  have hp := compressLength_length_pos bs.length
  have h9 := compressLength_length_le bs.length
  have hr : room cap (compressLength bs.length ++ z) = some bs.length := by
    unfold room
    rw [e]
    have hlen : (compressLength bs.length ++ z).length = (compressLength bs.length).length + z.length := by
      simp
    rw [if_neg (by omega), if_neg (by simp only []; omega)]
  have hs : source (compressLength bs.length ++ z) = z := by
    simp [source, e]
  simp [uncompressBytes, compressBytes, hd, hr, hs, hi]

end HobbesCore.Uncompress
