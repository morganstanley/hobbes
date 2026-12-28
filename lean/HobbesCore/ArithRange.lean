/-
The arithmetic coder of compressed series (`include/hobbes/cfregion.H`,
`crbitstream` and `cwbitstream`) divides in two places, and checks neither
divisor:

    // crbitstream::svalue
    r = high - low + 1;
    return ((value - low + 1) * cinterval - 1) / r;

    // crbitstream::shift, cwbitstream::write
    r    = high - low + 1;
    high = low + (r * chigh) / cinterval - 1;
    low  = low + (r * clow)  / cinterval;

`r` is the width of the coder's range and `cinterval` is the sum of a model's
symbol frequencies. Shown here, with the coder's own 32-bit unsigned
arithmetic (`UInt32`, which wraps as `uint32_t` does):

  * `cinterval` is never 0, and is at most 2^14: for a model's own table
    because `checkActiveFreqs` refuses frequencies that add up to more than
    `fmax` (`interval_pos`, `interval_le`, `sym_of_find`), and for an escaped
    symbol because it is the count of symbols (`sym_escape`);

  * `r` is never 0 where the decoder divides by it (`width_ne_zero`,
    `svalue_divisor_ne_zero`), and this does not depend on the bits that are
    decoded, on what a writer stores while a batch is read, or on the decoder
    having finished the step before: a lookup that finds a symbol is itself
    the check that `value` is inside the range (`svalue_guard`), and from
    there the range is never empty (`reach_ok`);

  * after a step that ran to its end, `r` is more than a fourth of the code
    space, so more than any `cinterval` (`shift_settled`, `settled_width`),
    which is what the encoder counts on, as it has no `value` to check
    (`enc_narrow_ok`, `encStep_ok`, `enc_exit`);

  * `r * chigh` does not wrap (`width_mul_lt`), and neither does
    `(value - low + 1) * cinterval - 1` when `value` is inside the range
    (`svalue_exact`). When it is outside (which takes a writer that changes
    bits it already stored) the product can wrap, as unsigned arithmetic
    does, and then the lookup finds no symbol (`svalue_guard` again).

What is not shown is that the C++ is this model: that is by reading the two
side by side. `lean/README.md` lists what was read.
-/

namespace HobbesCore
namespace Arith

/-! ## The coder's constants (`struct arithn`) -/

/-- `arithn::cmax`: the largest code, 16 bits of ones. -/
def cmax : UInt32 := 0xFFFF
/-- `arithn::cfourth`. -/
def cfourth : UInt32 := 0x4000
/-- `arithn::chalf`. -/
def chalf : UInt32 := 0x8000
/-- `arithn::c3fourth`. -/
def c3fourth : UInt32 := 0xC000
/-- `arithn::fmax`: the most that a model's frequencies add up to. -/
def fmax : Nat := 16383

theorem cmax_toNat : cmax.toNat = 65535 := rfl
theorem cfourth_toNat : cfourth.toNat = 16384 := rfl
theorem chalf_toNat : chalf.toNat = 32768 := rfl
theorem c3fourth_toNat : c3fourth.toNat = 49152 := rfl

/-! ## The coder's state and its steps -/

/-- The range of a coder, and the bits that a decoder is looking at (an
encoder has no `value`). All three are `arithn::code`, a `uint32_t`. -/
structure Coder where
  low : UInt32
  high : UInt32
  value : UInt32

/-- `r = high - low + 1`, the first line of `svalue`, `shift` and `write`. -/
def width (s : Coder) : UInt32 := s.high - s.low + 1

/-- `crbitstream::svalue`. -/
def svalue (s : Coder) (cint : UInt32) : UInt32 :=
  ((s.value - s.low + 1) * cint - 1) / width s

/-- The first two assignments of `crbitstream::shift` and of
`cwbitstream::write`: the range becomes the part of it that a symbol has. -/
def narrow (s : Coder) (clow chigh cint : UInt32) : Coder :=
  { low := s.low + (width s * clow) / cint
    high := s.low + (width s * chigh) / cint - 1
    value := s.value }

/-- The test of the loop of `shift`: what is taken away from the state before
the next bit is read, or `none` where the loop ends. -/
def settles (s : Coder) : Option UInt32 :=
  if s.high < chalf then some 0
  else if s.low ≥ chalf then some chalf
  else if s.low ≥ cfourth ∧ s.high < c3fourth then some cfourth
  else none

/-- The first half of a turn of the loop, up to where the next bit is read. -/
def settle (s : Coder) (d : UInt32) : Coder :=
  { low := s.low - d, high := s.high - d, value := s.value - d }

/-- The second half, with the bit that was read. -/
def take (s : Coder) (bit : Bool) : Coder :=
  { low := ((s.low <<< 1) ||| 0) &&& cmax
    high := ((s.high <<< 1) ||| 1) &&& cmax
    value := ((s.value <<< 1) ||| (if bit then 1 else 0)) &&& cmax }

/-! ## What is true of a state -/

/-- The range is not empty and is inside the code space. -/
def Ordered (s : Coder) : Prop :=
  s.low.toNat ≤ s.high.toNat ∧ s.high.toNat ≤ 65535

/-- What the loop of `shift` (and of `write`) leaves: the range has the middle
of the code space in it and is not inside the middle half. This is also what
`cwbitstream::checkWriteState` asks of a stored encoder state. -/
def Settled (s : Coder) : Prop :=
  s.low.toNat < 32768 ∧ 32768 ≤ s.high.toNat ∧ s.high.toNat ≤ 65535 ∧
    ¬ (16384 ≤ s.low.toNat ∧ s.high.toNat < 49152)

/-- The decoder's bits are inside its range. -/
def ValueIn (s : Coder) : Prop :=
  s.low.toNat ≤ s.value.toNat ∧ s.value.toNat ≤ s.high.toNat

/-- The decoder's bits are a code, or are one that the loop took a half or a
fourth away from when it was less than that (the loop stopped there, by an
exception from reading the next bit, before the mask that follows). -/
def ValueNear (s : Coder) : Prop :=
  s.value.toNat ≤ 65535 ∨ 4294967296 - 32768 ≤ s.value.toNat

/-- A symbol's part of a model's interval: not empty, inside the interval,
and the interval no more than a fourth of the code space. -/
def Sym (clow chigh cint : UInt32) : Prop :=
  clow.toNat < chigh.toNat ∧ chigh.toNat ≤ cint.toNat ∧ cint.toNat ≤ 16384

theorem Sym.cint_ne_zero {clow chigh cint : UInt32} (h : Sym clow chigh cint) : cint ≠ 0 := by
  intro e
  have : cint.toNat = 0 := by rw [e]; rfl
  have := h.1; have := h.2.1
  omega

theorem Settled.ordered {s : Coder} (h : Settled s) : Ordered s := by
  unfold Settled at h; unfold Ordered; omega

theorem ValueIn.near {s : Coder} (h : ValueIn s) (ho : Ordered s) : ValueNear s := by
  unfold ValueIn at h; unfold Ordered at ho; unfold ValueNear; omega

/-! ## The arithmetic, without wrapping -/

theorem width_toNat {s : Coder} (h : Ordered s) :
    (width s).toNat = s.high.toNat - s.low.toNat + 1 := by
  unfold Ordered at h
  simp only [width, UInt32.toNat_add, UInt32.toNat_sub]
  have : (1 : UInt32).toNat = 1 := rfl
  omega

/-- The width of a range that is not empty is not 0 (as a `uint32_t`: a whole
code space is 2^16 wide, and that does not wrap to 0 in 32 bits). -/
theorem width_ne_zero {s : Coder} (h : Ordered s) : width s ≠ 0 := by
  intro e
  have h0 : (width s).toNat = 0 := by rw [e]; rfl
  rw [width_toNat h] at h0
  omega

/-- A settled range is wider than a fourth of the code space, so wider than
any model's interval. -/
theorem settled_width {s : Coder} (h : Settled s) : 16384 < (width s).toNat := by
  rw [width_toNat h.ordered]
  unfold Settled at h
  omega

/-- `r * chigh` (and `r * clow`) does not wrap. -/
theorem width_mul_lt {s : Coder} {c cint : UInt32} (h : Ordered s)
    (hc : c.toNat ≤ cint.toNat) (hi : cint.toNat ≤ 16384) :
    (width s).toNat * c.toNat < 4294967296 := by
  have hw := width_toNat h
  unfold Ordered at h
  have : (width s).toNat * c.toNat ≤ 65536 * 16384 :=
    Nat.mul_le_mul (by omega) (by omega)
  omega

theorem width_mul_toNat {s : Coder} {c cint : UInt32} (h : Ordered s)
    (hc : c.toNat ≤ cint.toNat) (hi : cint.toNat ≤ 16384) :
    (width s * c).toNat = (s.high.toNat - s.low.toNat + 1) * c.toNat := by
  rw [UInt32.toNat_mul, Nat.mod_eq_of_lt (width_mul_lt h hc hi), width_toNat h]

/-- A part of the range is no wider than the range. -/
theorem part_le (r c x : Nat) (hx : x ≤ c) : r * x / c ≤ r := by
  apply Nat.div_le_of_le_mul
  rw [Nat.mul_comm c r]
  exact Nat.mul_le_mul (Nat.le_refl r) hx

/-- Two parts of a range that is at least as wide as the interval do not
meet: a symbol with any frequency at all has a code of its own. -/
theorem part_lt (r c x y : Nat) (hc : 0 < c) (hr : c ≤ r) (hxy : x < y) :
    r * x / c + 1 ≤ r * y / c := by
  have h1 : r * x + 1 * c ≤ r * y := by
    have : r * (x + 1) ≤ r * y := Nat.mul_le_mul (Nat.le_refl r) hxy
    rw [Nat.mul_add] at this
    omega
  have h2 := Nat.div_le_div_right (c := c) h1
  rw [Nat.add_mul_div_right _ _ hc] at h2
  exact h2

/-- The last part of a range that is wider than the interval stops short of
the last code but one. -/
theorem part_short (d c x : Nat) (hc : 0 < c) (hd : c ≤ d) (hx : x < c) :
    (d + 1) * x / c < d := by
  rw [Nat.div_lt_iff_lt_mul hc]
  have a : (d + 1) * x ≤ (d + 1) * (c - 1) := Nat.mul_le_mul (Nat.le_refl _) (by omega)
  have e1 : (d + 1) * (c - 1) + (d + 1) = (d + 1) * c := by
    rw [← Nat.mul_succ]
    congr 1
    omega
  have e2 : (d + 1) * c = d * c + c := by rw [Nat.add_mul, Nat.one_mul]
  generalize (d + 1) * x = X at a ⊢
  generalize (d + 1) * (c - 1) = Y at a e1
  generalize (d + 1) * c = W at e1 e2
  generalize d * c = Z at e2 ⊢
  omega

/-- The part of the range of the symbol that `svalue` points into has the
decoder's bits in it: `t` is `value - low + 1`. -/
theorem part_has (r c t x y : Nat) (hc : 0 < c) (hr : 0 < r) (ht : 0 < t)
    (hx : x ≤ (t * c - 1) / r) (hy : (t * c - 1) / r < y) :
    r * x / c < t ∧ t ≤ r * y / c := by
  have htc : 0 < t * c := Nat.mul_pos ht hc
  have h1 := (Nat.le_div_iff_mul_le hr).1 hx
  have h2 := (Nat.div_lt_iff_lt_mul hr).1 hy
  constructor
  · rw [Nat.div_lt_iff_lt_mul hc, Nat.mul_comm r x]; omega
  · rw [Nat.le_div_iff_mul_le hc, Nat.mul_comm r y]; omega

theorem narrow_low_toNat {s : Coder} {clow chigh cint : UInt32} (h : Ordered s)
    (hs : Sym clow chigh cint) :
    (narrow s clow chigh cint).low.toNat =
      s.low.toNat + (s.high.toNat - s.low.toNat + 1) * clow.toNat / cint.toNat := by
  have hp := part_le (s.high.toNat - s.low.toNat + 1) cint.toNat clow.toNat
    (by have := hs.1; have := hs.2.1; omega)
  simp only [narrow, UInt32.toNat_add, UInt32.toNat_div]
  rw [width_mul_toNat h (by have := hs.1; have := hs.2.1; omega) hs.2.2]
  unfold Ordered at h
  generalize (s.high.toNat - s.low.toNat + 1) * clow.toNat / cint.toNat = q at hp ⊢
  omega

theorem narrow_high_toNat {s : Coder} {clow chigh cint : UInt32} (h : Ordered s)
    (hs : Sym clow chigh cint)
    (hq : 1 ≤ (s.high.toNat - s.low.toNat + 1) * chigh.toNat / cint.toNat) :
    (narrow s clow chigh cint).high.toNat =
      s.low.toNat + (s.high.toNat - s.low.toNat + 1) * chigh.toNat / cint.toNat - 1 := by
  have hp := part_le (s.high.toNat - s.low.toNat + 1) cint.toNat chigh.toNat hs.2.1
  simp only [narrow, UInt32.toNat_add, UInt32.toNat_sub, UInt32.toNat_div]
  rw [width_mul_toNat h hs.2.1 hs.2.2]
  have : (1 : UInt32).toNat = 1 := rfl
  unfold Ordered at h
  generalize (s.high.toNat - s.low.toNat + 1) * chigh.toNat / cint.toNat = q at hp hq ⊢
  omega

/-! ## The lookup is the check on `value` -/

/-- With the decoder's bits inside its range, nothing in `svalue` wraps, and
it is a point of the interval. -/
theorem svalue_exact {s : Coder} {cint : UInt32} (ho : Ordered s) (hv : ValueIn s)
    (h1 : 1 ≤ cint.toNat) (hi : cint.toNat ≤ 16384) :
    (s.value.toNat - s.low.toNat + 1) * cint.toNat < 4294967296 ∧
    (svalue s cint).toNat =
      ((s.value.toNat - s.low.toNat + 1) * cint.toNat - 1) / (s.high.toNat - s.low.toNat + 1) ∧
    (svalue s cint).toNat < cint.toNat := by
  unfold Ordered at ho; unfold ValueIn at hv
  have hb : (s.value.toNat - s.low.toNat + 1) * cint.toNat ≤ 65536 * 16384 :=
    Nat.mul_le_mul (by omega) hi
  have hpos : 0 < (s.value.toNat - s.low.toNat + 1) * cint.toNat :=
    Nat.mul_pos (by omega) (by omega)
  have ht : (s.value - s.low + 1).toNat = s.value.toNat - s.low.toNat + 1 := by
    simp only [UInt32.toNat_add, UInt32.toNat_sub]
    have : (1 : UInt32).toNat = 1 := rfl
    omega
  have he : (svalue s cint).toNat =
      ((s.value.toNat - s.low.toNat + 1) * cint.toNat - 1) / (s.high.toNat - s.low.toNat + 1) := by
    simp only [svalue, UInt32.toNat_div, UInt32.toNat_sub, UInt32.toNat_mul]
    rw [ht, width_toNat (by unfold Ordered; omega)]
    have : (1 : UInt32).toNat = 1 := rfl
    rw [this]
    congr 1
    omega
  refine ⟨by omega, he, ?_⟩
  rw [he, Nat.div_lt_iff_lt_mul (by omega)]
  have : (s.value.toNat - s.low.toNat + 1) * cint.toNat ≤
      (s.high.toNat - s.low.toNat + 1) * cint.toNat :=
    Nat.mul_le_mul (by omega) (Nat.le_refl _)
  rw [Nat.mul_comm cint.toNat]
  omega

/-- If `svalue` is a point of the interval, then the decoder's bits are
inside its range. Every use of `svalue` is followed by a lookup that throws
unless the point is in the interval (`cumFreqState::find`, and the test of
an escaped symbol), so `shift` is only reached with `value` in range,
whatever `value` was. -/
theorem svalue_guard {s : Coder} {cint : UInt32} (ho : Ordered s) (hn : ValueNear s)
    (h1 : 1 ≤ cint.toNat) (hi : cint.toNat ≤ 16384)
    (hk : (svalue s cint).toNat < cint.toNat) : ValueIn s := by
  have hw := width_toNat ho
  unfold Ordered at ho; unfold ValueNear at hn; unfold ValueIn
  have h11 : (1 : UInt32).toNat = 1 := rfl
  simp only [svalue, UInt32.toNat_div, UInt32.toNat_sub, UInt32.toNat_mul, UInt32.toNat_add,
    hw, h11] at hk
  have hrc : cint.toNat * (s.high.toNat - s.low.toNat + 1) ≤ 16384 * 65536 :=
    Nat.mul_le_mul hi (by omega)
  rw [Nat.div_lt_iff_lt_mul (by omega)] at hk
  by_cases hin : s.low.toNat ≤ s.value.toNat ∧ s.value.toNat ≤ 65535
  · -- no wrap: the point is in the interval only if value is no more than high
    have ht : ((4294967296 - s.low.toNat + s.value.toNat) % 4294967296 + 1) % 4294967296 =
        s.value.toNat - s.low.toNat + 1 := by omega
    rw [ht] at hk
    have hb : (s.value.toNat - s.low.toNat + 1) * cint.toNat ≤ 65536 * 16384 :=
      Nat.mul_le_mul (by omega) hi
    have hpos : 0 < (s.value.toNat - s.low.toNat + 1) * cint.toNat :=
      Nat.mul_pos (by omega) (by omega)
    refine ⟨hin.1, ?_⟩
    apply Classical.byContradiction
    intro hgt
    have : (s.high.toNat - s.low.toNat + 2) * cint.toNat ≤
        (s.value.toNat - s.low.toNat + 1) * cint.toNat :=
      Nat.mul_le_mul (by omega) (Nat.le_refl _)
    have e1 : cint.toNat * (s.high.toNat - s.low.toNat + 1) =
        (s.high.toNat - s.low.toNat) * cint.toNat + cint.toNat := by
      rw [Nat.mul_comm, Nat.add_mul, Nat.one_mul]
    have e2 : (s.high.toNat - s.low.toNat + 2) * cint.toNat =
        (s.high.toNat - s.low.toNat) * cint.toNat + 2 * cint.toNat := Nat.add_mul _ _ _
    rw [e1] at hk
    rw [e2] at this
    generalize (s.value.toNat - s.low.toNat + 1) * cint.toNat = P at hk hb hpos this
    generalize (s.high.toNat - s.low.toNat) * cint.toNat = Q at hk this
    omega
  · -- value is below low, or wrapped: the product is so large that the
    -- point is past any interval
    exfalso
    have hv := s.value.toNat_lt
    have hd : ∃ d, d ≤ 98302 ∧
        ((4294967296 - s.low.toNat + s.value.toNat) % 4294967296 + 1) % 4294967296 =
          (4294967296 - d) % 4294967296 := by
      refine ⟨4294967296 - ((4294967296 - s.low.toNat + s.value.toNat) % 4294967296 + 1) % 4294967296 - (if ((4294967296 - s.low.toNat + s.value.toNat) % 4294967296 + 1) % 4294967296 = 0 then 4294967296 else 0), ?_, ?_⟩
      · split <;> omega
      · split <;> omega
    obtain ⟨d, hd1, hd2⟩ := hd
    rw [hd2] at hk
    by_cases hd0 : d = 0
    · subst hd0
      simp at hk
      omega
    · have hdc : d * cint.toNat ≤ 98302 * 16384 := Nat.mul_le_mul hd1 hi
      have hdp : 0 < d * cint.toNat := Nat.mul_pos (by omega) (by omega)
      have hm : (4294967296 - d) % 4294967296 = 4294967296 - d := by omega
      rw [hm, Nat.sub_mul] at hk
      omega

/-! ## The decoder -/

/-- With the decoder's bits in range and the point that `svalue` gives inside
a symbol's part of the interval, `shift` leaves a range that is not empty,
is inside the one before, and still has the decoder's bits in it. This needs
nothing of the width of the range. -/
theorem narrow_valueIn {s : Coder} {clow chigh cint : UInt32} (ho : Ordered s) (hv : ValueIn s)
    (hs : Sym clow chigh cint) (hlo : clow.toNat ≤ (svalue s cint).toNat)
    (hhi : (svalue s cint).toNat < chigh.toNat) :
    Ordered (narrow s clow chigh cint) ∧ ValueIn (narrow s clow chigh cint) := by
  have hc1 : 1 ≤ cint.toNat := by have := hs.1; have := hs.2.1; omega
  obtain ⟨_, he, _⟩ := svalue_exact ho hv hc1 hs.2.2
  rw [he] at hlo hhi
  have ho' := ho; have hv' := hv
  unfold Ordered at ho'; unfold ValueIn at hv'
  obtain ⟨p1, p2⟩ := part_has (s.high.toNat - s.low.toNat + 1) cint.toNat
    (s.value.toNat - s.low.toNat + 1) clow.toNat chigh.toNat (by omega) (by omega) (by omega)
    hlo hhi
  have p3 := part_le (s.high.toNat - s.low.toNat + 1) cint.toNat chigh.toNat hs.2.1
  have hl := narrow_low_toNat ho hs
  have hh := narrow_high_toNat ho hs (by omega)
  have hval : (narrow s clow chigh cint).value = s.value := rfl
  unfold Ordered ValueIn
  rw [hl, hh, hval]
  generalize (s.high.toNat - s.low.toNat + 1) * clow.toNat / cint.toNat = ql at p1 ⊢
  generalize (s.high.toNat - s.low.toNat + 1) * chigh.toNat / cint.toNat = qh at p2 p3 ⊢
  omega

/-- From a settled range, `shift` (and `write`) leaves a range that is not
empty and is inside the one before, whatever symbol of the model it is given:
the range is wider than the interval, so every symbol has a code in it. -/
theorem narrow_settled {s : Coder} {clow chigh cint : UInt32} (h : Settled s)
    (hs : Sym clow chigh cint) :
    Ordered (narrow s clow chigh cint) ∧
      s.low.toNat ≤ (narrow s clow chigh cint).low.toNat ∧
      (narrow s clow chigh cint).high.toNat ≤ s.high.toNat ∧
      (narrow s clow chigh cint).low.toNat + 1 ≤ s.high.toNat ∧
      (s.low.toNat = 0 → 1 ≤ (narrow s clow chigh cint).high.toNat) := by
  have ho := h.ordered
  have hc1 : 1 ≤ cint.toNat := by have := hs.1; have := hs.2.1; omega
  have hwide : cint.toNat ≤ s.high.toNat - s.low.toNat + 1 := by
    have := settled_width h; rw [width_toNat ho] at this; have := hs.2.2; omega
  have p1 := part_lt (s.high.toNat - s.low.toNat + 1) cint.toNat clow.toNat chigh.toNat
    (by omega) hwide hs.1
  have p3 := part_le (s.high.toNat - s.low.toNat + 1) cint.toNat chigh.toNat hs.2.1
  have hl := narrow_low_toNat ho hs
  have hh := narrow_high_toNat ho hs (Nat.le_trans (Nat.le_add_left 1 _) p1)
  -- the last symbol's part stops 2 short of the end of a range wider than the interval
  have p5 : (s.high.toNat - s.low.toNat + 1) * clow.toNat / cint.toNat <
      s.high.toNat - s.low.toNat :=
    part_short _ _ _ (by omega)
      (by have := settled_width h; rw [width_toNat ho] at this; have := hs.2.2; omega)
      (by have := hs.1; have := hs.2.1; omega)
  -- the first symbol's part of a range that starts at 0 is at least 2 wide
  have p4 : s.low.toNat = 0 → 2 ≤ (s.high.toNat - s.low.toNat + 1) * chigh.toNat / cint.toNat := by
    intro h0
    rw [Nat.le_div_iff_mul_le (by omega)]
    have : 2 * cint.toNat ≤ (s.high.toNat - s.low.toNat + 1) * chigh.toNat := by
      have hc : cint.toNat ≤ 16384 := hs.2.2
      have h2 : 2 * cint.toNat ≤ s.high.toNat - s.low.toNat + 1 := by
        unfold Settled at h; omega
      have h3 : (s.high.toNat - s.low.toNat + 1) * 1 ≤
          (s.high.toNat - s.low.toNat + 1) * chigh.toNat :=
        Nat.mul_le_mul (Nat.le_refl _) (by have := hs.1; omega)
      omega
    exact this
  unfold Ordered at ho ⊢
  rw [hl, hh]
  generalize (s.high.toNat - s.low.toNat + 1) * clow.toNat / cint.toNat = ql at p1 p5 ⊢
  generalize (s.high.toNat - s.low.toNat + 1) * chigh.toNat / cint.toNat = qh at p1 p3 p4 ⊢
  refine ⟨by omega, by omega, by omega, by omega, ?_⟩
  intro h0; have := p4 h0; omega

theorem shl1_toNat (x b : UInt32) (hb : b.toNat ≤ 1) :
    (((x <<< 1) ||| b) &&& cmax).toNat = (2 * x.toNat + b.toNat) % 65536 := by
  have hc : cmax.toNat = 2 ^ 16 - 1 := rfl
  have h1 : (1 : UInt32).toNat % 32 = 1 := rfl
  rw [UInt32.toNat_and, UInt32.toNat_or, UInt32.toNat_shiftLeft, hc,
    Nat.and_two_pow_sub_one_eq_mod, h1, Nat.shiftLeft_eq]
  have he : x.toNat * 2 ^ 1 % 2 ^ 32 = 2 ^ 1 * (x.toNat * 2 ^ 1 % 2 ^ 32 / 2) := by omega
  rw [he, ← Nat.two_pow_add_eq_or_of_lt (by omega : b.toNat < 2 ^ 1)]
  omega

/-- The first half of a turn of the loop keeps the range, and leaves it in
the lower half of the code space (so that doubling it does not wrap). -/
theorem settle_ok {s : Coder} {d : UInt32} (ho : Ordered s) (hd : settles s = some d) :
    Ordered (settle s d) ∧ (settle s d).high.toNat < 32768 ∧
      (d.toNat = 0 ∨ d.toNat = 32768 ∨ d.toNat = 16384) ∧
      d.toNat ≤ s.low.toNat ∧
      (settle s d).low.toNat = s.low.toNat - d.toNat ∧
      (settle s d).high.toNat = s.high.toNat - d.toNat := by
  unfold Ordered at ho
  have hz : (0 : UInt32).toNat = 0 := rfl
  unfold settles at hd
  simp only [ge_iff_le, UInt32.lt_iff_toNat_lt, UInt32.le_iff_toNat_le, chalf_toNat,
    cfourth_toNat, c3fourth_toNat] at hd
  unfold Ordered
  simp only [settle, UInt32.toNat_sub]
  split at hd
  · cases hd; rw [hz]; omega
  · split at hd
    · cases hd; rw [chalf_toNat]; omega
    · split at hd
      · cases hd; rw [cfourth_toNat]; omega
      · cases hd

/-- A turn of the loop keeps a range that is not empty. -/
theorem take_ordered {s : Coder} (ho : Ordered s) (hh : s.high.toNat < 32768) (bit : Bool) :
    Ordered (take s bit) ∧ (take s bit).value.toNat ≤ 65535 ∧
      (take s bit).low.toNat = 2 * s.low.toNat ∧
      (take s bit).high.toNat = 2 * s.high.toNat + 1 := by
  unfold Ordered at ho
  have hz : (0 : UInt32).toNat = 0 := rfl
  have h1 : (1 : UInt32).toNat = 1 := rfl
  have hl := shl1_toNat s.low 0 (by rw [hz]; omega)
  have hh' := shl1_toNat s.high 1 (by rw [h1]; omega)
  have hv := shl1_toNat s.value (if bit then 1 else 0) (by cases bit <;> simp)
  unfold Ordered
  simp only [take]
  rw [hl, hh', hv, hz, h1]
  omega

/-- And keeps the decoder's bits inside it. -/
theorem take_valueIn {s : Coder} (ho : Ordered s) (hh : s.high.toNat < 32768) (hv : ValueIn s)
    (bit : Bool) : ValueIn (take s bit) := by
  unfold Ordered at ho; unfold ValueIn at hv
  have hz : (0 : UInt32).toNat = 0 := rfl
  have h1 : (1 : UInt32).toNat = 1 := rfl
  have hl := shl1_toNat s.low 0 (by rw [hz]; omega)
  have hh' := shl1_toNat s.high 1 (by rw [h1]; omega)
  have hb : (if bit then (1 : UInt32) else 0).toNat ≤ 1 := by cases bit <;> simp
  have hv' := shl1_toNat s.value (if bit then 1 else 0) hb
  unfold ValueIn
  simp only [take]
  rw [hl, hh', hv', hz, h1]
  omega

theorem settle_valueIn {s : Coder} {d : UInt32} (ho : Ordered s) (hv : ValueIn s)
    (hd : settles s = some d) : ValueIn (settle s d) := by
  obtain ⟨_, _, hdv, hdl, hl, hh⟩ := settle_ok ho hd
  unfold Ordered at ho; unfold ValueIn at hv ⊢
  rw [hl, hh]
  simp only [settle, UInt32.toNat_sub]
  omega

/-- Where a decoder is. -/
inductive Phase where
  /-- Between two calls: after `reset`, after a `shift` that returned, or
  after one that an exception ended. `svalue` and `shift` start here. -/
  | call
  /-- At the test of the loop of `shift`. -/
  | loop

/-- The states that a decoder can be in, whatever the file holds.

Nothing is assumed of the bits that are read (`bit`), of the symbols'
frequencies beyond `Sym`, or of when reading a bit fails. A writer that puts
more bits in the batch while it is read changes `value` to any 16 bits
(`crbitstream::setBitsPut`), between two calls or while a bit is read. -/
inductive Reach : Phase → Coder → Prop where
  /-- `crbitstream::reset`: the whole code space, and 16 bits of the stream. -/
  | reset (v : UInt32) : v.toNat ≤ 65535 → Reach .call ⟨0, cmax, v⟩
  /-- `setBitsPut` between two calls. -/
  | put {s : Coder} (v : UInt32) : Reach .call s → v.toNat ≤ 65535 →
      Reach .call { s with value := v }
  /-- `svalue`, a lookup that did not throw, and the first two lines of
  `shift`: the point is in the part `[clow, chigh)` of the interval. For an
  escaped symbol the part is `[nc, nc+1)`, where `nc` is the point. -/
  | narrow {s : Coder} {clow chigh cint : UInt32} : Reach .call s → Sym clow chigh cint →
      clow.toNat ≤ (svalue s cint).toNat → (svalue s cint).toNat < chigh.toNat →
      Reach .loop (narrow s clow chigh cint)
  /-- A turn of the loop: `v` is what `value` is when the bit has been read,
  which is what it was unless `setBitsPut` ran. -/
  | turn {s : Coder} {d : UInt32} (v : UInt32) (bit : Bool) : Reach .loop s →
      settles s = some d → (v = (settle s d).value ∨ v.toNat ≤ 65535) →
      Reach .loop (take { settle s d with value := v } bit)
  /-- The loop ended (`settles s = none`), or an exception ended it. -/
  | leave {s : Coder} : Reach .loop s → Reach .call s
  /-- Reading the bit threw, in the middle of a turn. -/
  | thrown {s : Coder} {d : UInt32} : Reach .loop s → settles s = some d →
      Reach .call (settle s d)

/-- Every state that a decoder can be in has a range that is not empty, and
bits that the next lookup can check. -/
theorem reach_ok {p : Phase} {s : Coder} (h : Reach p s) :
    Ordered s ∧ (match p with
      | .call => ValueNear s
      | .loop => s.value.toNat ≤ 65535) := by
  induction h with
  | reset v hv =>
    refine ⟨?_, Or.inl hv⟩
    unfold Ordered
    show (0 : UInt32).toNat ≤ cmax.toNat ∧ cmax.toNat ≤ 65535
    rw [cmax_toNat]
    have : (0 : UInt32).toNat = 0 := rfl
    omega
  | put v _ hv ih => exact ⟨ih.1, Or.inl hv⟩
  | @narrow s clow chigh cint _ hs hlo hhi ih =>
    have hc1 : 1 ≤ cint.toNat := by have := hs.1; have := hs.2.1; omega
    have hin := svalue_guard ih.1 ih.2 hc1 hs.2.2 (by have := hs.2.1; omega)
    obtain ⟨o, v⟩ := narrow_valueIn ih.1 hin hs hlo hhi
    refine ⟨o, ?_⟩
    unfold Ordered at o; unfold ValueIn at v
    show (HobbesCore.Arith.narrow s clow chigh cint).value.toNat ≤ 65535
    omega
  | @turn s d v bit _ hd _ ih =>
    obtain ⟨o, hh, _⟩ := settle_ok ih.1 hd
    have o' : Ordered { settle s d with value := v } := o
    obtain ⟨o2, v2, _⟩ := take_ordered o' hh bit
    exact ⟨o2, v2⟩
  | leave _ ih => exact ⟨ih.1, Or.inl ih.2⟩
  | @thrown s d _ hd ih =>
    obtain ⟨o, _, hdv, _⟩ := settle_ok ih.1 hd
    refine ⟨o, ?_⟩
    have hv := ih.2
    unfold ValueNear
    simp only [settle, UInt32.toNat_sub]
    simp only at hv
    omega

/-- `svalue` never divides by 0. -/
theorem svalue_divisor_ne_zero {s : Coder} (h : Reach .call s) : width s ≠ 0 :=
  width_ne_zero (reach_ok h).1

/-- Neither does `shift`: its `cinterval` is a model's interval, and the `r`
that it computes (and multiplies, without wrapping) is the one that `svalue`
divided by. -/
theorem shift_divisors_ne_zero {s : Coder} {clow chigh cint : UInt32} (h : Reach .call s)
    (hs : Sym clow chigh cint) :
    cint ≠ 0 ∧ width s ≠ 0 ∧ (width s).toNat * chigh.toNat < 4294967296 ∧
      (width s).toNat * clow.toNat < 4294967296 :=
  ⟨hs.cint_ne_zero, width_ne_zero (reach_ok h).1,
    width_mul_lt (reach_ok h).1 hs.2.1 hs.2.2,
    width_mul_lt (reach_ok h).1 (by have := hs.1; have := hs.2.1; omega) hs.2.2⟩

/-- Where the loop of `shift` ends, the range is settled: so after a `shift`
that returns, `r` is more than a fourth of the code space. -/
theorem settled_of_none {s : Coder} (ho : Ordered s) (hn : settles s = none) : Settled s := by
  unfold Ordered at ho
  unfold settles at hn
  simp only [ge_iff_le, UInt32.lt_iff_toNat_lt, UInt32.le_iff_toNat_le, chalf_toNat,
    cfourth_toNat, c3fourth_toNat] at hn
  unfold Settled
  split at hn
  · cases hn
  · split at hn
    · cases hn
    · split at hn
      · cases hn
      · omega

theorem shift_settled {s : Coder} (h : Reach .loop s) (hn : settles s = none) :
    Settled s ∧ 16384 < (width s).toNat :=
  ⟨settled_of_none (reach_ok h).1 hn, settled_width (settled_of_none (reach_ok h).1 hn)⟩

/-- The state that `reset` leaves is settled too. -/
theorem reset_settled (v : UInt32) : Settled ⟨0, cmax, v⟩ := by
  unfold Settled
  show (0 : UInt32).toNat < 32768 ∧ 32768 ≤ cmax.toNat ∧ cmax.toNat ≤ 65535 ∧
    ¬ (16384 ≤ (0 : UInt32).toNat ∧ cmax.toNat < 49152)
  rw [cmax_toNat]
  have : (0 : UInt32).toNat = 0 := rfl
  omega

/-- The loop of `shift`, for a stream of bits, for as many turns as `fuel`. -/
def renorm : Nat → (Nat → Bool) → Coder → Option Coder
  | 0, _, _ => none
  | fuel + 1, bits, s =>
    match settles s with
    | none => some s
    | some d => renorm fuel (fun i => bits (i + 1)) (take (settle s d) (bits 0))

theorem renorm_some (fuel : Nat) : ∀ (bits : Nat → Bool) (s : Coder), Ordered s →
    65536 < (s.high.toNat - s.low.toNat + 1) * 2 ^ fuel →
    ∃ t, renorm (fuel + 1) bits s = some t := by
  induction fuel with
  | zero =>
    intro bits s ho hw
    cases hd : settles s with
    | none => exact ⟨s, by simp [renorm, hd]⟩
    | some d =>
      unfold Ordered at ho
      omega
  | succ n ih =>
    intro bits s ho hw
    cases hd : settles s with
    | none => exact ⟨s, by simp [renorm, hd]⟩
    | some d =>
      obtain ⟨o, hh, _, hdl, hl, hh2⟩ := settle_ok ho hd
      obtain ⟨o2, _, tl, th⟩ := take_ordered o hh (bits 0)
      have hw2 : 65536 < ((take (settle s d) (bits 0)).high.toNat -
          (take (settle s d) (bits 0)).low.toNat + 1) * 2 ^ n := by
        rw [tl, th, hl, hh2]
        unfold Ordered at ho
        have e : 2 * (s.high.toNat - d.toNat) + 1 - 2 * (s.low.toNat - d.toNat) + 1 =
            (s.high.toNat - s.low.toNat + 1) * 2 := by omega
        rw [e, Nat.mul_assoc, ← Nat.pow_succ']
        exact hw
      obtain ⟨t, ht⟩ := ih (fun i => bits (i + 1)) _ o2 hw2
      exact ⟨t, by simp only [renorm, hd]; exact ht⟩

/-- The loop of `shift` ends, within 17 turns: each one doubles the width of
the range, which is never more than the code space. -/
theorem renorm_ends (bits : Nat → Bool) (s : Coder) (ho : Ordered s) :
    ∃ t, renorm 18 bits s = some t := by
  apply renorm_some 17 bits s ho
  unfold Ordered at ho
  have : (2 : Nat) ^ 17 = 131072 := rfl
  rw [this]
  omega

/-! ## The encoder

`cwbitstream::write` narrows its range as `shift` does, from the state stored
with the batch, and has no `value`: it counts on the range being wider than
the interval. Its loop puts several bits in a turn, as many as `high` has 0s
at its top or `low` has 1s (`__builtin_clz`, which has no result for 0).
-/

/-- `cwbitstream::checkWriteState`, the test of a stored encoder state. -/
def checkWriteState (s : Coder) : Bool :=
  !(s.high > cmax || s.high < chalf || s.low ≥ chalf ||
    (s.low ≥ cfourth && s.high < c3fourth))

/-- A stored state that `checkWriteState` accepts is settled. -/
theorem settled_of_check {s : Coder} (h : checkWriteState s = true) : Settled s := by
  unfold checkWriteState at h
  simp only [ge_iff_le, gt_iff_lt, Bool.not_eq_true', Bool.or_eq_false_iff,
    Bool.and_eq_false_iff, decide_eq_false_iff_not, UInt32.lt_iff_toNat_lt,
    UInt32.le_iff_toNat_le, chalf_toNat, cfourth_toNat, c3fourth_toNat, cmax_toNat] at h
  unfold Settled
  obtain ⟨⟨⟨h1, h2⟩, h3⟩, h4⟩ := h
  refine ⟨by omega, by omega, by omega, ?_⟩
  intro ⟨a, b⟩
  rcases h4 with h4 | h4 <;> omega

/-- `bc` bits leave the encoder's range. -/
def shiftOut (s : Coder) (bc : Nat) : Coder :=
  { low := (s.low <<< bc.toUInt32) &&& cmax
    high := ((s.high <<< bc.toUInt32) ||| ((1 <<< bc.toUInt32) - 1)) &&& cmax
    value := s.value }

/-- A turn of the loop of `write`. The count of bits is any number up to
what `__builtin_clz` gives. -/
inductive EncStep : Coder → Coder → Prop where
  /-- `high` starts with `bc` 0s. -/
  | zeros {s : Coder} (bc : Nat) : 1 ≤ bc → bc ≤ 16 → s.high.toNat < 2 ^ (16 - bc) →
      EncStep s (shiftOut s bc)
  /-- `high` starts with a 1, and `low` with `bc` 1s. -/
  | ones {s : Coder} (bc : Nat) : 1 ≤ bc → bc ≤ 16 → 32768 ≤ s.high.toNat →
      65536 - 2 ^ (16 - bc) ≤ s.low.toNat → EncStep s (shiftOut s bc)
  /-- The range is inside the middle half. -/
  | mid {s : Coder} : settles s = some cfourth → EncStep s (take (settle s cfourth) false)

/-- What is true at the test of the loop of `write`: the range is not empty,
and the two numbers whose leading 0s are counted are not 0 (`high`, and the
low 16 bits of `~low`). -/
def EncOk (s : Coder) : Prop :=
  Ordered s ∧ s.high.toNat ≠ 0 ∧ s.low.toNat ≠ 65535

theorem or_low (a n m : Nat) (hn : n ≤ 32) (hm : m < 2 ^ n) :
    (a * 2 ^ n % 2 ^ 32) ||| m = a * 2 ^ n % 2 ^ 32 + m := by
  have e : (2 : Nat) ^ 32 = 2 ^ n * 2 ^ (32 - n) := by
    rw [← Nat.pow_add]; congr 1; omega
  rw [e, Nat.mul_comm a (2 ^ n), Nat.mul_mod_mul_left]
  exact (Nat.two_pow_add_eq_or_of_lt hm _).symm

theorem shiftOut_toNat (s : Coder) (bc : Nat) (h1 : 1 ≤ bc) (h16 : bc ≤ 16) :
    (shiftOut s bc).low.toNat = s.low.toNat * 2 ^ bc % 4294967296 % 65536 ∧
    (shiftOut s bc).high.toNat =
      (s.high.toNat * 2 ^ bc % 4294967296 + (2 ^ bc - 1)) % 65536 := by
  have hc : cmax.toNat = 2 ^ 16 - 1 := rfl
  have hb : bc.toUInt32.toNat % 32 = bc := by
    simp only [Nat.toUInt32, UInt32.toNat_ofNat']
    omega
  have hp : 0 < 2 ^ bc := Nat.two_pow_pos bc
  have hp2 : 2 ^ bc ≤ 2 ^ 16 := Nat.pow_le_pow_right (by omega) h16
  have h11 : (1 : UInt32).toNat = 1 := rfl
  have hone : ((1 : UInt32) <<< bc.toUInt32 - 1).toNat = 2 ^ bc - 1 := by
    rw [UInt32.toNat_sub, UInt32.toNat_shiftLeft, hb, h11, Nat.shiftLeft_eq]
    omega
  constructor
  · simp only [shiftOut]
    rw [UInt32.toNat_and, UInt32.toNat_shiftLeft, hc, Nat.and_two_pow_sub_one_eq_mod, hb,
      Nat.shiftLeft_eq]
  · simp only [shiftOut]
    rw [UInt32.toNat_and, UInt32.toNat_or, UInt32.toNat_shiftLeft, hc,
      Nat.and_two_pow_sub_one_eq_mod, hb, Nat.shiftLeft_eq, hone,
      or_low _ _ _ (by omega) (by omega)]

/-- After the range is narrowed, from a settled state, the loop of `write`
starts with a range that is not empty, a `high` that is not 0 and a `low`
that is not all 1s. -/
theorem enc_narrow_ok {s : Coder} {clow chigh cint : UInt32} (h : Settled s)
    (hs : Sym clow chigh cint) : EncOk (narrow s clow chigh cint) := by
  obtain ⟨o, h1, h2, h3, h4⟩ := narrow_settled h hs
  refine ⟨o, ?_, ?_⟩
  · unfold Ordered at o
    intro e
    have : s.low.toNat = 0 := by omega
    have := h4 this
    omega
  · unfold Settled at h
    omega

/-- Each turn of the loop of `write` keeps that. -/
theorem encStep_ok {s t : Coder} (h : EncOk s) (st : EncStep s t) : EncOk t := by
  obtain ⟨ho, hh0, hl1⟩ := h
  cases st with
  | zeros bc h1 h16 hz =>
    obtain ⟨el, eh⟩ := shiftOut_toNat s bc h1 h16
    unfold Ordered at ho
    unfold EncOk Ordered
    rw [el, eh]
    have hbc : bc = 1 ∨ bc = 2 ∨ bc = 3 ∨ bc = 4 ∨ bc = 5 ∨ bc = 6 ∨ bc = 7 ∨ bc = 8 ∨
        bc = 9 ∨ bc = 10 ∨ bc = 11 ∨ bc = 12 ∨ bc = 13 ∨ bc = 14 ∨ bc = 15 ∨ bc = 16 := by
      omega
    rcases hbc with rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl |
      rfl | rfl | rfl | rfl <;> simp at hz ⊢ <;> omega
  | ones bc h1 h16 hhi hones =>
    obtain ⟨el, eh⟩ := shiftOut_toNat s bc h1 h16
    unfold Ordered at ho
    unfold EncOk Ordered
    rw [el, eh]
    have hbc : bc = 1 ∨ bc = 2 ∨ bc = 3 ∨ bc = 4 ∨ bc = 5 ∨ bc = 6 ∨ bc = 7 ∨ bc = 8 ∨
        bc = 9 ∨ bc = 10 ∨ bc = 11 ∨ bc = 12 ∨ bc = 13 ∨ bc = 14 ∨ bc = 15 ∨ bc = 16 := by
      omega
    rcases hbc with rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl |
      rfl | rfl | rfl | rfl <;> simp at hones ⊢ <;> omega
  | mid hd =>
    obtain ⟨o, hh, _, _, _, _⟩ := settle_ok ho hd
    obtain ⟨o2, _, tl, th⟩ := take_ordered o hh false
    refine ⟨o2, ?_, ?_⟩ <;> omega

/-- And where the loop ends, the state that `write` stores is settled again:
one that `checkWriteState` accepts, and that the next symbol can narrow. -/
theorem enc_exit {s : Coder} (h : EncOk s) (hn : settles s = none) : Settled s :=
  settled_of_none h.1 hn

/-! ## A model's interval

`dmodel0::init` (and `DynDModel0::initWithState` in `lib/hobbes/db/cbindings.C`)
makes the table of a model out of its active frequencies: it refuses them
with `checkActiveFreqs`, sorts them, and adds up those that are not 0, with 1
more for the escape symbol unless every symbol has a frequency.
-/

/-- `checkActiveFreqs`, from a total so far. -/
def checkActiveFreqs : List Nat → Nat → Bool
  | [], _ => true
  | f :: fs, total => if f > fmax - total then false else checkActiveFreqs fs (total + f)

theorem sum_le_of_check : ∀ (fs : List Nat) (total : Nat), total ≤ fmax →
    checkActiveFreqs fs total = true → total + fs.sum ≤ fmax
  | [], _, ht, _ => by simpa using ht
  | f :: fs, total, ht, h => by
    unfold checkActiveFreqs at h
    split at h
    · cases h
    · have := sum_le_of_check fs (total + f) (by omega) h
      simp only [List.sum_cons]
      omega

/-- The frequencies that the table is made of: those of `sorted` before the
first 0, and the escape symbol's 1 if that is not all of them. -/
def weights (sorted : List Nat) : List Nat :=
  if (sorted.takeWhile (fun f => decide (0 < f))).length < sorted.length then
    sorted.takeWhile (fun f => decide (0 < f)) ++ [1]
  else sorted.takeWhile (fun f => decide (0 < f))

/-- `cumFreqState::interval`: the last entry of the table. -/
def interval (ws : List Nat) : Nat := ws.sum

/-- `cumFreqState::find` for a code point: the first entry of the table that
the point is below, with the entry before it (`acc`). `none` is where the
C++ throws. -/
def find (k : Nat) : Nat → List Nat → Option (Nat × Nat)
  | _, [] => none
  | acc, w :: ws => if k < acc + w then some (acc, acc + w) else find k (acc + w) ws

/-- `cumFreqState::find` for a symbol, which the encoder uses: the entries at
an index and after it. -/
def entry : Nat → Nat → List Nat → Option (Nat × Nat)
  | _, _, [] => none
  | 0, acc, w :: _ => some (acc, acc + w)
  | i + 1, acc, w :: ws => entry i (acc + w) ws

theorem sum_snoc : ∀ (l : List Nat) (x : Nat), (l ++ [x]).sum = l.sum + x
  | [], x => by simp
  | a :: l, x => by
    have := sum_snoc l x
    simp only [List.cons_append, List.sum_cons, this]
    omega

theorem takeWhile_sum_le : ∀ (fs : List Nat),
    (fs.takeWhile (fun f => decide (0 < f))).sum ≤ fs.sum
  | [] => Nat.le_refl _
  | f :: fs => by
    simp only [List.takeWhile_cons]
    split
    · have := takeWhile_sum_le fs
      simp only [List.sum_cons]
      omega
    · simp

theorem takeWhile_pos : ∀ (fs : List Nat),
    ∀ w ∈ fs.takeWhile (fun f => decide (0 < f)), 0 < w
  | [] => by simp
  | f :: fs => by
    simp only [List.takeWhile_cons]
    split
    · rename_i hf
      intro w hw
      simp only [List.mem_cons] at hw
      rcases hw with rfl | hw
      · simpa using hf
      · exact takeWhile_pos fs w hw
    · simp

theorem weights_pos (sorted : List Nat) : ∀ w ∈ weights sorted, 0 < w := by
  intro w hw
  unfold weights at hw
  split at hw
  · simp only [List.mem_append, List.mem_singleton] at hw
    rcases hw with hw | rfl
    · exact takeWhile_pos sorted w hw
    · omega
  · exact takeWhile_pos sorted w hw

/-- A model's interval is not 0: `cinterval` is never 0. -/
theorem interval_pos (sorted : List Nat) (hne : sorted ≠ []) :
    1 ≤ interval (weights sorted) := by
  unfold interval weights
  split
  · rw [sum_snoc]; omega
  · rename_i hlen
    cases sorted with
    | nil => exact absurd rfl hne
    | cons f fs =>
      simp only [List.takeWhile_cons] at hlen ⊢
      split
      · simp only [List.sum_cons]
        rename_i hf
        have : 0 < f := by simpa using hf
        omega
      · rename_i hf
        simp [hf] at hlen

/-- A model's interval is at most `fmax + 1`, a fourth of the code space, if
`checkActiveFreqs` accepts its frequencies (in any order: `sorted` is a
reordering of them). -/
theorem interval_le (active sorted : List Nat) (hp : sorted.Perm active)
    (hc : checkActiveFreqs active 0 = true) : interval (weights sorted) ≤ 16384 := by
  have h1 := sum_le_of_check active 0 (by unfold fmax; omega) hc
  have h2 := takeWhile_sum_le sorted
  rw [hp.sum_nat] at h2
  unfold fmax at h1
  unfold interval weights
  split
  · rw [sum_snoc]; omega
  · omega

theorem find_spec (k : Nat) : ∀ (ws : List Nat) (acc lo hi : Nat), (∀ w ∈ ws, 0 < w) →
    acc ≤ k → find k acc ws = some (lo, hi) →
    lo ≤ k ∧ k < hi ∧ lo < hi ∧ hi ≤ acc + ws.sum
  | [], _, _, _, _, _, h => by cases h
  | w :: ws, acc, lo, hi, hw, hk, h => by
    unfold find at h
    have hw0 : 0 < w := hw w (by simp)
    simp only [List.sum_cons]
    split at h
    · cases h; omega
    · have := find_spec k ws (acc + w) lo hi (fun x hx => hw x (by simp [hx])) (by omega) h
      omega

theorem entry_spec : ∀ (i : Nat) (ws : List Nat) (acc lo hi : Nat), (∀ w ∈ ws, 0 < w) →
    entry i acc ws = some (lo, hi) → lo < hi ∧ hi ≤ acc + ws.sum
  | i, [], _, _, _, _, h => by cases i <;> simp [entry] at h
  | 0, w :: ws, acc, lo, hi, hw, h => by
    have hw0 : 0 < w := hw w (by simp)
    simp only [entry, Option.some.injEq, Prod.mk.injEq] at h
    simp only [List.sum_cons]
    omega
  | i + 1, w :: ws, acc, lo, hi, hw, h => by
    have := entry_spec i ws (acc + w) lo hi (fun x hx => hw x (by simp [hx])) h
    simp only [List.sum_cons]
    omega

theorem sym_of_bounds {lo hi iv : Nat} (h1 : lo < hi) (h2 : hi ≤ iv) (h3 : iv ≤ 16384) :
    Sym (UInt32.ofNat lo) (UInt32.ofNat hi) (UInt32.ofNat iv) := by
  unfold Sym
  simp only [UInt32.toNat_ofNat']
  omega

/-- What the decoder's lookup finds in a model that `checkActiveFreqs`
accepted is a symbol's part of an interval that `shift` can take, with the
point in it. -/
theorem sym_of_find (active sorted : List Nat) (hp : sorted.Perm active)
    (hc : checkActiveFreqs active 0 = true) (k lo hi : Nat)
    (h : find k 0 (weights sorted) = some (lo, hi)) :
    Sym (UInt32.ofNat lo) (UInt32.ofNat hi) (UInt32.ofNat (interval (weights sorted))) ∧
      lo ≤ k ∧ k < hi := by
  obtain ⟨a, b, c, d⟩ := find_spec k _ 0 lo hi (weights_pos sorted) (Nat.zero_le _) h
  exact ⟨sym_of_bounds c (by unfold interval; omega) (interval_le active sorted hp hc), a, b⟩

/-- And so is what the encoder's lookup finds. -/
theorem sym_of_entry (active sorted : List Nat) (hp : sorted.Perm active)
    (hc : checkActiveFreqs active 0 = true) (i lo hi : Nat)
    (h : entry i 0 (weights sorted) = some (lo, hi)) :
    Sym (UInt32.ofNat lo) (UInt32.ofNat hi) (UInt32.ofNat (interval (weights sorted))) := by
  obtain ⟨c, d⟩ := entry_spec i _ 0 lo hi (weights_pos sorted) h
  exact sym_of_bounds c (by unfold interval; omega) (interval_le active sorted hp hc)

/-- An escaped symbol `nc` is coded as `[nc, nc+1)` of the count of symbols
(`escRange`, 256 at most), once `nc` is known to be one of them. -/
theorem sym_escape {nc escRange : UInt32} (h : nc.toNat < escRange.toNat)
    (he : escRange.toNat ≤ 256) : Sym nc (nc + 1) escRange := by
  unfold Sym
  have : (1 : UInt32).toNat = 1 := rfl
  rw [UInt32.toNat_add, this]
  omega

end Arith
end HobbesCore

