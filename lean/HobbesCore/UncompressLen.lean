/-
The length written before compressed bytes, and the reading of it.

`compress` (`compressBytes` in `lib/hobbes/eval/funcdefs.C`) writes the
length of what it compressed before the compressed bytes, in one, two, four
or nine bytes (`compressLength`), and `decompress` (`uncompressBytes`) reads
it back (`uncompressLength`) from bytes that may have come from anywhere, to
know how much room to make.

`compressLength` and `uncompressLength` here follow the C++. The reading is
written by the bytes it looks at, so that it can look at no others: the
first byte, and the one, three or eight after it that its two low bits call
for, when they are there. `difftest.sh` has both read the same buffers
(`difftest/uncompresslen.C`).
-/
import HobbesCore.TypeCodec

namespace HobbesCore.UncompressLen

open HobbesCore.TypeCodec (Bytes toLE fromLE fromLE_toLE)

/-- `compressLength`: the bytes a length is written as. -/
def compressLength (len : Nat) : Bytes :=
  if len ≤ 0x3f then toLE 1 (len * 4)
  else if len ≤ 0x3fff then toLE 2 (1 + len * 4)
  else if len ≤ 0x3fffffff then toLE 4 (2 + len * 4)
  else 3 :: toLE 8 len

/-- `uncompressLength`: how many bytes of the buffer the length took (none
if the buffer is too short for it), and the length. -/
def uncompressLength : Bytes → Nat × Nat
  | [] => (0, 0)
  | b :: t =>
    if b.toNat % 4 = 0 then (1, b.toNat / 4)
    else if b.toNat % 4 = 1 then
      match t with
      | c :: _ => (2, fromLE [b, c] / 4)
      | _ => (0, 0)
    else if b.toNat % 4 = 2 then
      match t with
      | c :: d :: e :: _ => (4, fromLE [b, c, d, e] / 4)
      | _ => (0, 0)
    else
      match t with
      | c1 :: c2 :: c3 :: c4 :: c5 :: c6 :: c7 :: c8 :: _ =>
        (9, fromLE [c1, c2, c3, c4, c5, c6, c7, c8])
      | _ => (0, 0)

/-- **The bytes a length is said to have taken are in the buffer.** -/
theorem uncompressLength_inside (data : Bytes) : (uncompressLength data).1 ≤ data.length := by
  unfold uncompressLength
  repeat' split
  all_goals simp
  all_goals omega

/-- **A length is read from the bytes it is said to have taken and no
others.** Whatever follows those bytes, the same is read. -/
theorem uncompressLength_prefix (data rest : Bytes) (h : 0 < (uncompressLength data).1) :
    uncompressLength (data.take (uncompressLength data).1 ++ rest) = uncompressLength data := by
  rcases data with _ | ⟨b, t⟩
  · simp [uncompressLength] at h
  · by_cases h0 : b.toNat % 4 = 0
    · simp [uncompressLength, h0]
    · by_cases h1 : b.toNat % 4 = 1
      · rcases t with _ | ⟨c, t⟩ <;> simp [uncompressLength, h1] at h ⊢
      · by_cases h2 : b.toNat % 4 = 2
        · rcases t with _ | ⟨c, _ | ⟨d, _ | ⟨e, t⟩⟩⟩ <;> simp [uncompressLength, h2] at h ⊢
        · rcases t with _ | ⟨c1, _ | ⟨c2, _ | ⟨c3, _ | ⟨c4, _ | ⟨c5, _ | ⟨c6, _ | ⟨c7, _ | ⟨c8, t⟩⟩⟩⟩⟩⟩⟩⟩ <;>
            simp [uncompressLength, h0, h1, h2] at h ⊢

/-- **A length that was written is read back**, whatever follows it, and
the bytes it is said to have taken are the bytes it was written as. -/
theorem uncompressLength_compressLength (len : Nat) (rest : Bytes) (h : len < 2 ^ 64) :
    uncompressLength (compressLength len ++ rest) = ((compressLength len).length, len) := by
  unfold compressLength
  split
  · have e : len * 4 % 256 = len * 4 := by omega
    simp [toLE, uncompressLength, e]
  split
  · have f := fromLE_toLE 2 (1 + len * 4) (by omega)
    simp only [toLE] at f
    have e : (1 + len * 4) % 256 % 4 = 1 := by omega
    simp [toLE, uncompressLength, e, f]
    omega
  split
  · have f := fromLE_toLE 4 (2 + len * 4) (by omega)
    simp only [toLE] at f
    have e : (2 + len * 4) % 256 % 4 = 2 := by omega
    simp [toLE, uncompressLength, e, f]
    omega
  · have f := fromLE_toLE 8 len (by omega)
    simp only [toLE] at f
    simp [toLE, uncompressLength, f]

end HobbesCore.UncompressLen
