/-
How a value is laid out in memory: `sizeOf` and `alignment` in
`lib/hobbes/lang/type.C`, with `Record::withResolvedMemoryLayout`,
`Record::size`, `Variant::payloadOffset` and `Variant::size`.

A record's members are placed one after another, each at the next offset its
alignment divides. A variant is a four-byte number that says which
constructor made it, and then the constructor's value, at the same offset
whichever constructor it is. The functions here follow the C++, on the shape
of a type that its layout depends on (`LTy`).

A layout that puts a member where its alignment does not divide, or two
members over one another, or a member past the end of its record, is memory
read as the wrong thing with no error. The theorems say the layout does
none of those.
-/

namespace HobbesCore.Layout

/-- `align(x, m)` in `util/ptr.H`: `x` rounded up to a multiple of `m`. -/
def alignTo (x m : Nat) : Nat :=
  if m = 0 ∨ x % m = 0 then x else (1 + x / m) * m

mutual
/-- What the layout of a type depends on. -/
inductive LTy where
  /-- `()`, and any type a value has no bytes for. -/
  | unit
  /-- A primitive type of `2 ^ k` bytes: `bool`, `char` and `byte` (0),
  `short` (1), `int` and `float` (2), `long` and `double` (3), `int128` (4). -/
  | prim (k : Nat)
  /-- A pointer: an array, a function, a recursive type, a C++ object held by
  reference. -/
  | ptr
  /-- A C++ object stored in place, of some number of bytes. -/
  | opaque (size : Nat)
  /-- `[:e|n:]` -/
  | fixedArr (e : LTy) (n : Nat)
  | record (ms : LTys)
  | variant (ms : LTys)
/-- The members of a record or the payloads of a variant's constructors. -/
inductive LTys where
  | nil
  | cons (t : LTy) (ts : LTys)
end

mutual
/-- The alignment of a type as a power of two: `alignment t = 2 ^ alog t`. -/
def alog : LTy → Nat
  | .unit => 0
  | .prim k => k
  | .ptr => 3
  | .opaque _ => 3
  | .fixedArr e _ => alog e
  | .record ms => alogMax ms
  -- (`payloadOffset() == sizeof(int) ? sizeof(int) : sizeof(void*)`)
  | .variant ms => if alogMax ms ≤ 2 then 2 else 3
/-- The greatest of the members' alignments. -/
def alogMax : LTys → Nat
  | .nil => 0
  | .cons t ts => max (alog t) (alogMax ts)
end

/-- `alignment`. -/
def align (t : LTy) : Nat := 2 ^ alog t

mutual
/-- `sizeOf`. -/
def size : LTy → Nat
  | .unit => 0
  | .prim k => 2 ^ k
  | .ptr => 8
  | .opaque n => n
  | .fixedArr e n => size e * n
  | .record ms => alignTo (recEnd ms 0 0) (2 ^ alogMax ms)
  | .variant ms => alignTo (2 ^ max 2 (alogMax ms) + sizeMax ms) (2 ^ max 2 (alogMax ms))
/-- The loop of `withResolvedMemoryLayout`, keeping what `Record::size`
looks for: where the last member that takes any room ends. `o` is the offset
after the member before, `last` the end so far. -/
def recEnd : LTys → Nat → Nat → Nat
  | .nil, _, last => last
  | .cons t ts, o, last =>
    recEnd ts (alignTo o (align t) + size t)
      (if size t > 0 then alignTo o (align t) + size t else last)
/-- `Variant::payloadSize`: the largest of the constructors' payloads. -/
def sizeMax : LTys → Nat
  | .nil => 0
  | .cons t ts => max (size t) (sizeMax ts)
end

def LTys.toList : LTys → List LTy
  | .nil => []
  | .cons t ts => t :: ts.toList

/-- `Variant::payloadOffset`: `max(4, align(4, alignment(m)))` over the
constructors, which is the greatest alignment among them and four. -/
def payloadOffset (ms : LTys) : Nat := 2 ^ max 2 (alogMax ms)

/-- Where `withResolvedMemoryLayout` puts each member, from an offset on. -/
def placed : LTys → Nat → List (Nat × LTy)
  | .nil, _ => []
  | .cons t ts, o => (alignTo o (align t), t) :: placed ts (alignTo o (align t) + size t)

/-! ## Rounding up -/

theorem alignTo_dvd (x m : Nat) (hm : 0 < m) : m ∣ alignTo x m := by
  unfold alignTo
  split
  · rename_i h
    rcases h with h | h
    · omega
    · exact Nat.dvd_of_mod_eq_zero h
  · exact Nat.dvd_mul_left _ _

theorem le_alignTo (x m : Nat) : x ≤ alignTo x m := by
  unfold alignTo
  split
  · exact Nat.le_refl _
  · rename_i h
    have hm : 0 < m := by omega
    have := Nat.div_add_mod x m
    have := Nat.mod_lt x hm
    rw [Nat.add_mul, Nat.one_mul, Nat.mul_comm]
    omega

/-- Rounding up to a multiple of `m` goes no further than any multiple of
`m` that is at least as great. -/
theorem alignTo_le (x m y : Nat) (hxy : x ≤ y) (hy : m ∣ y) : alignTo x m ≤ y := by
  unfold alignTo
  split
  · exact hxy
  · rename_i h
    have hm : 0 < m := by omega
    obtain ⟨k, rfl⟩ := hy
    have hlt : x / m < k := by
      rw [Nat.div_lt_iff_lt_mul hm]
      rcases Nat.lt_or_ge x (k * m) with h1 | h1
      · exact h1
      · have : x = m * k := by rw [Nat.mul_comm] at h1; omega
        subst this
        simp at h
    rw [Nat.mul_comm m k]
    exact Nat.mul_le_mul_right m (by omega)

/-! ## Records -/

theorem alog_le_alogMax : ∀ (ms : LTys) (t : LTy), t ∈ ms.toList → alog t ≤ alogMax ms
  | .nil, _, h => by simp [LTys.toList] at h
  | .cons u us, t, h => by
    simp [LTys.toList] at h
    simp only [alogMax]
    rcases h with h | h
    · subst h; exact Nat.le_max_left _ _
    · exact Nat.le_trans (alog_le_alogMax us t h) (Nat.le_max_right _ _)

theorem size_le_sizeMax : ∀ (ms : LTys) (t : LTy), t ∈ ms.toList → size t ≤ sizeMax ms
  | .nil, _, h => by simp [LTys.toList] at h
  | .cons u us, t, h => by
    simp [LTys.toList] at h
    simp only [sizeMax]
    rcases h with h | h
    · subst h; exact Nat.le_max_left _ _
    · exact Nat.le_trans (size_le_sizeMax us t h) (Nat.le_max_right _ _)

theorem align_pos (t : LTy) : 0 < align t := Nat.pow_pos (by decide)

/-- **Each member of a record is at an offset its alignment divides.** -/
theorem placed_aligned : ∀ (ms : LTys) (o : Nat) (p : Nat × LTy),
    p ∈ placed ms o → align p.2 ∣ p.1
  | .nil, _, _, h => by simp [placed] at h
  | .cons t ts, o, p, h => by
    simp only [placed, List.mem_cons] at h
    rcases h with h | h
    · subst h; exact alignTo_dvd _ _ (align_pos t)
    · exact placed_aligned ts _ p h

theorem placed_ge : ∀ (ms : LTys) (o : Nat) (p : Nat × LTy), p ∈ placed ms o → o ≤ p.1
  | .nil, _, _, h => by simp [placed] at h
  | .cons t ts, o, p, h => by
    simp only [placed, List.mem_cons] at h
    rcases h with h | h
    · subst h; exact le_alignTo _ _
    · have := placed_ge ts _ p h
      have := le_alignTo o (align t)
      omega

/-- **No two members of a record overlap**: each ends at or before the
offset of every member after it. -/
theorem placed_disjoint : ∀ (ms : LTys) (o : Nat),
    (placed ms o).Pairwise (fun a b => a.1 + size a.2 ≤ b.1)
  | .nil, _ => by simp [placed]
  | .cons t ts, o => by
    simp only [placed, List.pairwise_cons]
    exact ⟨fun p hp => placed_ge ts _ p hp, placed_disjoint ts _⟩

theorem le_recEnd : ∀ (ms : LTys) (o last : Nat), last ≤ o → last ≤ recEnd ms o last
  | .nil, _, _, _ => Nat.le_refl _
  | .cons t ts, o, last, h => by
    simp only [recEnd]
    have h1 := le_alignTo o (align t)
    split
    · exact Nat.le_trans (by omega) (le_recEnd ts _ _ (Nat.le_refl _))
    · exact le_recEnd ts _ _ (by omega)

/-- Every member placed from `o` on ends at or before `y`, if `y` is a
multiple of each one's alignment that is not before where the last member
that takes any room ends. -/
theorem placed_within : ∀ (ms : LTys) (o last y : Nat), last ≤ o → o ≤ y →
    (∀ t ∈ ms.toList, align t ∣ y) → recEnd ms o last ≤ y →
    ∀ p ∈ placed ms o, p.1 + size p.2 ≤ y
  | .nil, _, _, _, _, _, _, _, _, hp => by simp [placed] at hp
  | .cons t ts, o, last, y, hlast, hoy, hdvd, hend, p, hp => by
    have ha : alignTo o (align t) ≤ y :=
      alignTo_le _ _ _ hoy (hdvd t (by simp [LTys.toList]))
    simp only [recEnd] at hend
    have hrest : ∀ u ∈ ts.toList, align u ∣ y := fun u hu => hdvd u (by simp [LTys.toList, hu])
    have hle := le_alignTo o (align t)
    -- where this member ends is not past `y`
    have hmine : alignTo o (align t) + size t ≤ y := by
      by_cases hs : size t > 0
      · simp only [hs, if_true] at hend
        exact Nat.le_trans (le_recEnd ts _ _ (Nat.le_refl _)) hend
      · have : size t = 0 := by omega
        omega
    simp only [placed, List.mem_cons] at hp
    rcases hp with hp | hp
    · subst hp; exact hmine
    · by_cases hs : size t > 0
      · simp only [hs, if_true] at hend
        exact placed_within ts _ _ y (Nat.le_refl _) hmine hrest hend p hp
      · simp only [hs, if_false] at hend
        exact placed_within ts _ _ y (by omega) hmine hrest hend p hp

/-- A member's alignment divides its record's. -/
theorem member_align_dvd (ms : LTys) (t : LTy) (h : t ∈ ms.toList) :
    align t ∣ align (.record ms) := by
  unfold align
  simp only [alog]
  exact Nat.pow_dvd_pow 2 (alog_le_alogMax ms t h)

/-- A record's size is a multiple of its alignment. -/
theorem record_align_dvd_size (ms : LTys) : align (.record ms) ∣ size (.record ms) := by
  unfold align
  simp only [alog, size]
  exact alignTo_dvd _ _ (Nat.pow_pos (by decide))

/-- **A record's size covers every member**: each member ends at or before
the record does. -/
theorem record_covers (ms : LTys) :
    ∀ p ∈ placed ms 0, p.1 + size p.2 ≤ size (.record ms) := by
  apply placed_within ms 0 0 _ (Nat.le_refl _) (Nat.zero_le _)
  · intro t ht
    exact Nat.dvd_trans (member_align_dvd ms t ht) (record_align_dvd_size ms)
  · simp only [size]
    exact le_alignTo _ _

/-! ## Variants -/

/-- **The number that says which constructor made a variant is clear of the
constructor's value**: the value starts at least four bytes in. -/
theorem variant_tag_fits (ms : LTys) : 4 ≤ payloadOffset ms := by
  unfold payloadOffset
  exact Nat.pow_le_pow_right (by decide) (Nat.le_max_left 2 _) |> Nat.le_trans (by decide)

/-- **A constructor's value is at an offset its alignment divides.** -/
theorem variant_payload_aligned (ms : LTys) (t : LTy) (h : t ∈ ms.toList) :
    align t ∣ payloadOffset ms := by
  unfold align payloadOffset
  exact Nat.pow_dvd_pow 2 (Nat.le_trans (alog_le_alogMax ms t h) (Nat.le_max_right _ _))

/-- **A variant's size covers every constructor's value.** -/
theorem variant_covers (ms : LTys) (t : LTy) (h : t ∈ ms.toList) :
    payloadOffset ms + size t ≤ size (.variant ms) := by
  simp only [size, payloadOffset]
  have := size_le_sizeMax ms t h
  exact Nat.le_trans (by omega) (le_alignTo _ _)

/-! ## Every part of a value is aligned -/

mutual
/-- A type the theorem below is about: a C++ object stored in place has a
size that eight divides, and no constructor of a variant has a value that
has to be at a multiple of sixteen (an `int128`). -/
def Regular : LTy → Prop
  | .unit | .prim _ | .ptr => True
  | .opaque n => 8 ∣ n
  | .fixedArr e _ => Regular e
  | .record ms => RegularAll ms
  | .variant ms => alogMax ms ≤ 3 ∧ RegularAll ms
def RegularAll : LTys → Prop
  | .nil => True
  | .cons t ts => Regular t ∧ RegularAll ts
end

/-- A type's size is a multiple of its alignment, so that the elements of an
array of it are each where its alignment divides. -/
theorem regular_align_dvd_size : ∀ t : LTy, Regular t → align t ∣ size t
  | .unit, _ => by simp [align, alog, size]
  | .prim k, _ => by simp [align, alog, size]
  | .ptr, _ => by simp [align, alog, size]
  | .opaque n, h => by simpa [align, alog, size, Regular] using h
  | .fixedArr e n, h => by
    have := regular_align_dvd_size e (by simpa [Regular] using h)
    simp only [align, alog, size] at this ⊢
    exact Nat.dvd_trans this (Nat.dvd_mul_right _ _)
  | .record ms, _ => record_align_dvd_size ms
  | .variant ms, _ => by
    simp only [align, alog, size]
    apply Nat.dvd_trans _ (alignTo_dvd _ _ (Nat.pow_pos (by decide)))
    apply Nat.pow_dvd_pow
    split <;> omega

mutual
/-- Every primitive value and every pointer inside a value of the type, when
the value is at the address `a`, is at an address its own alignment
divides. -/
def Aligned : LTy → Nat → Prop
  | .unit, _ => True
  | .prim k, a => 2 ^ k ∣ a
  | .ptr, a => 8 ∣ a
  | .opaque _, a => 8 ∣ a
  | .fixedArr e n, a => ∀ i, i < n → Aligned e (a + i * size e)
  | .record ms, a => AlignedFrom ms a 0
  | .variant ms, a => 4 ∣ a ∧ AlignedEach ms (a + payloadOffset ms)
/-- The members of a record at `a`, placed from the offset `o` on. -/
def AlignedFrom : LTys → Nat → Nat → Prop
  | .nil, _, _ => True
  | .cons t ts, a, o =>
    Aligned t (a + alignTo o (align t)) ∧ AlignedFrom ts a (alignTo o (align t) + size t)
/-- Each constructor's value, at the address `b`. -/
def AlignedEach : LTys → Nat → Prop
  | .nil, _ => True
  | .cons t ts, b => Aligned t b ∧ AlignedEach ts b
end

mutual
/-- **A value at an address its type's alignment divides has every part of
it at an address that part's alignment divides**, however deep the part is
inside records, arrays and variants. -/
theorem aligned_of_dvd : ∀ (t : LTy) (a : Nat), Regular t → align t ∣ a → Aligned t a
  | .unit, _, _, _ => by simp [Aligned]
  | .prim k, a, _, h => by simpa [Aligned, align, alog] using h
  | .ptr, a, _, h => by simpa [Aligned, align, alog] using h
  | .opaque n, a, _, h => by simpa [Aligned, align, alog] using h
  | .fixedArr e n, a, hr, h => by
    simp only [Aligned]
    intro i _
    have hr' : Regular e := by simpa [Regular] using hr
    have hs := regular_align_dvd_size e hr'
    have h' : align e ∣ a := by simpa [align, alog] using h
    exact aligned_of_dvd e _ hr' (Nat.dvd_add h' (Nat.dvd_trans hs (Nat.dvd_mul_left _ _)))
  | .record ms, a, hr, h => by
    simp only [Aligned]
    exact alignedFrom_of_dvd ms a 0 (by simpa [Regular] using hr)
      (fun t ht => Nat.dvd_trans (member_align_dvd ms t ht) h)
  | .variant ms, a, hr, h => by
    simp only [Regular] at hr
    simp only [Aligned]
    have h4 : 4 ∣ a := by
      refine Nat.dvd_trans ?_ h
      simp only [align, alog]
      split
      · exact Nat.dvd_refl _
      · exact ⟨2, by decide⟩
    refine ⟨h4, alignedEach_of_dvd ms _ hr.2 ?_⟩
    intro t ht
    refine Nat.dvd_add (Nat.dvd_trans ?_ h) (variant_payload_aligned ms t ht)
    simp only [align, alog]
    apply Nat.pow_dvd_pow
    have := alog_le_alogMax ms t ht
    split <;> omega
theorem alignedFrom_of_dvd : ∀ (ms : LTys) (a o : Nat), RegularAll ms →
    (∀ t ∈ ms.toList, align t ∣ a) → AlignedFrom ms a o
  | .nil, _, _, _, _ => by simp [AlignedFrom]
  | .cons t ts, a, o, hr, h => by
    simp only [RegularAll] at hr
    simp only [AlignedFrom]
    refine ⟨aligned_of_dvd t _ hr.1 ?_, alignedFrom_of_dvd ts a _ hr.2 ?_⟩
    · exact Nat.dvd_add (h t (by simp [LTys.toList])) (alignTo_dvd _ _ (align_pos t))
    · exact fun u hu => h u (by simp [LTys.toList, hu])
theorem alignedEach_of_dvd : ∀ (ms : LTys) (b : Nat), RegularAll ms →
    (∀ t ∈ ms.toList, align t ∣ b) → AlignedEach ms b
  | .nil, _, _, _ => by simp [AlignedEach]
  | .cons t ts, b, hr, h => by
    simp only [RegularAll] at hr
    simp only [AlignedEach]
    exact ⟨aligned_of_dvd t b hr.1 (h t (by simp [LTys.toList])),
      alignedEach_of_dvd ts b hr.2 (fun u hu => h u (by simp [LTys.toList, hu]))⟩
end

/-- Why `Regular` leaves out a variant with an `int128` in a constructor.
The alignment `alignment` gives a variant is four or eight, and the
constructor's value is sixteen bytes in. At the address 8, which eight
divides, the `int128` is at 24, which sixteen does not divide. -/
theorem variant_int128_not_aligned :
    align (.variant (.cons (.prim 4) .nil)) ∣ 8 ∧ ¬ Aligned (.variant (.cons (.prim 4) .nil)) 8 := by
  refine ⟨by decide, ?_⟩
  simp [Aligned, AlignedEach, payloadOffset, alogMax, alog]

end HobbesCore.Layout
