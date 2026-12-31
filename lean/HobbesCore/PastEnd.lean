/-
A test of whether a term has stopped at an index or a count past the end of an
array that the compiler was told not to compare (`Fault .outOfBounds` at an
unchecked `aidx`, `aset`, `acell`, `fidx`, `fset` or `fcopy`). The
differential test uses it to tell that stop, which the compiled code goes
through, from any other stop of the model.
-/
import HobbesCore.Eval

namespace HobbesCore

/-- An index that the array at `a` does not have. -/
def pastArr (μ : Store) (a i : Term) : Bool :=
  match a, i with
  | .loc l, .lit (.long n) =>
    match nth? μ l with
    | some (.array cs) => decide (n.toInt < 0 ∨ cs.length ≤ n.toInt.toNat)
    | _ => false
  | _, _ => false

/-- An index that the fixed-length array at `a` does not have. -/
def pastFarr (μ : Store) (a i : Term) : Bool :=
  match a, i with
  | .loc l, .lit (.long n) =>
    match nth? μ l with
    | some (.farray cs) => decide (n.toInt < 0 ∨ cs.length ≤ n.toInt.toNat)
    | _ => false
  | _, _ => false

/-- A count that is negative, or more than one of the two arrays of a copy has. -/
def pastCopy (μ : Store) (a s n : Term) : Bool :=
  match a, s, n with
  | .loc l, .loc r, .lit (.long n) =>
    match nth? μ l, nth? μ r with
    | some (.farray ds), some (.array ss) =>
      decide (n.toInt < 0 ∨ ds.length < n.toInt.toNat ∨ ss.length < n.toInt.toNat)
    | _, _ => false
  | _, _, _ => false

def Bounds.isUnchecked : Bounds → Bool
  | .unchecked => true
  | .checked => false

/--
Whether the next thing a term would do is to read, write or copy past the end
of an array at an index or a count that is not compared: it goes down the
term as evaluation does, to the part that is next.
-/
def pastUnchecked (μ : Store) : Term → Bool
  | .op1 _ a => pastUnchecked μ a
  | .op2 _ a b => pastUnchecked μ a || (a.isValue && pastUnchecked μ b)
  | .ite c _ _ => pastUnchecked μ c
  | .app f a => pastUnchecked μ f || (f.isValue && pastUnchecked μ a)
  | .let_ e _ => pastUnchecked μ e
  | .recCons _ e r => pastUnchecked μ e || (e.isValue && pastUnchecked μ r)
  | .argCons _ e r => pastUnchecked μ e || (e.isValue && pastUnchecked μ r)
  | .proj e _ => pastUnchecked μ e
  | .rset e _ v => pastUnchecked μ e || (e.isValue && pastUnchecked μ v)
  | .inj _ e => pastUnchecked μ e
  | .vcase e _ _ _ => pastUnchecked μ e
  | .absurd e => pastUnchecked μ e
  | .arrCons e a => pastUnchecked μ e || (e.isValue && pastUnchecked μ a)
  | .aidx k a i =>
    pastUnchecked μ a || (a.isValue && pastUnchecked μ i) || (k.isUnchecked && pastArr μ a i)
  | .alen a => pastUnchecked μ a
  | .anew n => pastUnchecked μ n
  | .anewz _ n => pastUnchecked μ n
  | .acell k _ a i =>
    pastUnchecked μ a || (a.isValue && pastUnchecked μ i) || (k.isUnchecked && pastArr μ a i)
  | .aset k a i v =>
    pastUnchecked μ a || (a.isValue && pastUnchecked μ i) ||
      (a.isValue && (i.isValue && pastUnchecked μ v)) ||
      (k.isUnchecked && (v.isValue && pastArr μ a i))
  | .acut a n => pastUnchecked μ a || (a.isValue && pastUnchecked μ n)
  | .flen a => pastUnchecked μ a
  | .fidx k a i =>
    pastUnchecked μ a || (a.isValue && pastUnchecked μ i) || (k.isUnchecked && pastFarr μ a i)
  | .fset k a i v =>
    pastUnchecked μ a || (a.isValue && pastUnchecked μ i) ||
      (a.isValue && (i.isValue && pastUnchecked μ v)) ||
      (k.isUnchecked && (v.isValue && pastFarr μ a i))
  | .fcopy k a s n =>
    pastUnchecked μ a || (a.isValue && pastUnchecked μ s) ||
      (a.isValue && (s.isValue && pastUnchecked μ n)) ||
      (k.isUnchecked && pastCopy μ a s n)
  | .roll e => pastUnchecked μ e
  | .unroll e => pastUnchecked μ e
  | .vlift e => pastUnchecked μ e
  | .rtail e => pastUnchecked μ e
  | .pack e => pastUnchecked μ e
  | .unpack e _ => pastUnchecked μ e
  | _ => false

theorem pastArr_sound {μ : Store} {a i : Term} (h : pastArr μ a i = true) :
    ∃ l cs n, a = .loc l ∧ i = .lit (.long n) ∧ nth? μ l = some (.array cs) ∧
      (n.toInt < 0 ∨ cs.length ≤ n.toInt.toNat) := by
  unfold pastArr at h
  split at h
  · split at h
    · next l n _ cs hl => exact ⟨l, cs, n, rfl, rfl, hl, of_decide_eq_true h⟩
    · cases h
  · cases h

theorem pastFarr_sound {μ : Store} {a i : Term} (h : pastFarr μ a i = true) :
    ∃ l cs n, a = .loc l ∧ i = .lit (.long n) ∧ nth? μ l = some (.farray cs) ∧
      (n.toInt < 0 ∨ cs.length ≤ n.toInt.toNat) := by
  unfold pastFarr at h
  split at h
  · split at h
    · next l n _ cs hl => exact ⟨l, cs, n, rfl, rfl, hl, of_decide_eq_true h⟩
    · cases h
  · cases h

theorem pastCopy_sound {μ : Store} {a s c : Term} (h : pastCopy μ a s c = true) :
    ∃ l r ds ss n, a = .loc l ∧ s = .loc r ∧ c = .lit (.long n) ∧
      nth? μ l = some (.farray ds) ∧ nth? μ r = some (.array ss) ∧
      (n.toInt < 0 ∨ ds.length < n.toInt.toNat ∨ ss.length < n.toInt.toNat) := by
  unfold pastCopy at h
  split at h
  · split at h
    · next l r n _ _ ds ss hl hr =>
      exact ⟨l, r, ds, ss, n, rfl, rfl, rfl, hl, hr, of_decide_eq_true h⟩
    · cases h
  · cases h

theorem Bounds.isUnchecked_fault {k : Bounds} (h : k.isUnchecked = true) :
    k.fault = .outOfBounds := by
  cases k
  · cases h
  · rfl

/--
What `pastUnchecked` accepts is a term that is about to go past the end of an
array (`Fault .outOfBounds`).
-/
theorem pastUnchecked_sound {μ : Store} (e : Term) :
    pastUnchecked μ e = true → Fault .outOfBounds μ e := by
  induction e with
  | op1 o a ih => intro h; exact .op1 (ih h)
  | op2 o a b iha ihb =>
    intro h
    simp only [pastUnchecked, Bool.or_eq_true, Bool.and_eq_true] at h
    rcases h with h | ⟨hv, h⟩
    · exact .op2L (iha h)
    · exact .op2R (isValue_sound _ hv) (ihb h)
  | ite c t e ih _ _ => intro h; exact .ite (ih h)
  | app f a ihf iha =>
    intro h
    simp only [pastUnchecked, Bool.or_eq_true, Bool.and_eq_true] at h
    rcases h with h | ⟨hv, h⟩
    · exact .appL (ihf h)
    · exact .appR (isValue_sound _ hv) (iha h)
  | let_ e b ih _ => intro h; exact .let_ (ih h)
  | recCons l e r ihe ihr =>
    intro h
    simp only [pastUnchecked, Bool.or_eq_true, Bool.and_eq_true] at h
    rcases h with h | ⟨hv, h⟩
    · exact .recConsL (ihe h)
    · exact .recConsR (isValue_sound _ hv) (ihr h)
  | argCons l e r ihe ihr =>
    intro h
    simp only [pastUnchecked, Bool.or_eq_true, Bool.and_eq_true] at h
    rcases h with h | ⟨hv, h⟩
    · exact .argConsL (ihe h)
    · exact .argConsR (isValue_sound _ hv) (ihr h)
  | proj e l ih => intro h; exact .proj (ih h)
  | rset e l v ihe ihv =>
    intro h
    simp only [pastUnchecked, Bool.or_eq_true, Bool.and_eq_true] at h
    rcases h with h | ⟨hv, h⟩
    · exact .rsetE (ihe h)
    · exact .rsetV (isValue_sound _ hv) (ihv h)
  | inj l e ih => intro h; exact .inj (ih h)
  | vcase e l b r ih _ _ => intro h; exact .vcase (ih h)
  | absurd e ih => intro h; exact .absurd (ih h)
  | arrCons e a ihe iha =>
    intro h
    simp only [pastUnchecked, Bool.or_eq_true, Bool.and_eq_true] at h
    rcases h with h | ⟨hv, h⟩
    · exact .arrConsL (ihe h)
    · exact .arrConsR (isValue_sound _ hv) (iha h)
  | aidx k a i iha ihi =>
    intro h
    simp only [pastUnchecked, Bool.or_eq_true, Bool.and_eq_true] at h
    rcases h with (h | ⟨hv, h⟩) | ⟨hk, h⟩
    · exact .aidxL (iha h)
    · exact .aidxR (isValue_sound _ hv) (ihi h)
    · obtain ⟨l, cs, n, rfl, rfl, hl, hn⟩ := pastArr_sound h
      exact Bounds.isUnchecked_fault hk ▸ .readIndex hl hn
  | alen a ih => intro h; exact .alen (ih h)
  | anew n ih => intro h; exact .anew (ih h)
  | anewz p n ih => intro h; exact .anewz (ih h)
  | acell k ls a i iha ihi =>
    intro h
    simp only [pastUnchecked, Bool.or_eq_true, Bool.and_eq_true] at h
    rcases h with (h | ⟨hv, h⟩) | ⟨hk, h⟩
    · exact .acellL (iha h)
    · exact .acellR (isValue_sound _ hv) (ihi h)
    · obtain ⟨l, cs, n, rfl, rfl, hl, hn⟩ := pastArr_sound h
      exact Bounds.isUnchecked_fault hk ▸ .cellIndex hl hn
  | aset k a i v iha ihi ihv =>
    intro h
    simp only [pastUnchecked, Bool.or_eq_true, Bool.and_eq_true] at h
    rcases h with ((h | ⟨hv, h⟩) | ⟨hva, hvi, h⟩) | ⟨hk, hvv, h⟩
    · exact .asetA (iha h)
    · exact .asetI (isValue_sound _ hv) (ihi h)
    · exact .asetV (isValue_sound _ hva) (isValue_sound _ hvi) (ihv h)
    · obtain ⟨l, cs, n, rfl, rfl, hl, hn⟩ := pastArr_sound h
      exact Bounds.isUnchecked_fault hk ▸ .writeIndex (isValue_sound _ hvv) hl hn
  | acut a n iha ihn =>
    intro h
    simp only [pastUnchecked, Bool.or_eq_true, Bool.and_eq_true] at h
    rcases h with h | ⟨hv, h⟩
    · exact .acutA (iha h)
    · exact .acutN (isValue_sound _ hv) (ihn h)
  | flen a ih => intro h; exact .flen (ih h)
  | fidx k a i iha ihi =>
    intro h
    simp only [pastUnchecked, Bool.or_eq_true, Bool.and_eq_true] at h
    rcases h with (h | ⟨hv, h⟩) | ⟨hk, h⟩
    · exact .fidxL (iha h)
    · exact .fidxR (isValue_sound _ hv) (ihi h)
    · obtain ⟨l, cs, n, rfl, rfl, hl, hn⟩ := pastFarr_sound h
      exact Bounds.isUnchecked_fault hk ▸ .freadIndex hl hn
  | fset k a i v iha ihi ihv =>
    intro h
    simp only [pastUnchecked, Bool.or_eq_true, Bool.and_eq_true] at h
    rcases h with ((h | ⟨hv, h⟩) | ⟨hva, hvi, h⟩) | ⟨hk, hvv, h⟩
    · exact .fsetA (iha h)
    · exact .fsetI (isValue_sound _ hv) (ihi h)
    · exact .fsetV (isValue_sound _ hva) (isValue_sound _ hvi) (ihv h)
    · obtain ⟨l, cs, n, rfl, rfl, hl, hn⟩ := pastFarr_sound h
      exact Bounds.isUnchecked_fault hk ▸ .fwriteIndex (isValue_sound _ hvv) hl hn
  | fcopy k a s n iha ihs ihn =>
    intro h
    simp only [pastUnchecked, Bool.or_eq_true, Bool.and_eq_true] at h
    rcases h with ((h | ⟨hv, h⟩) | ⟨hva, hvs, h⟩) | ⟨hk, h⟩
    · exact .fcopyA (iha h)
    · exact .fcopyS (isValue_sound _ hv) (ihs h)
    · exact .fcopyN (isValue_sound _ hva) (isValue_sound _ hvs) (ihn h)
    · obtain ⟨l, r, ds, ss, n, rfl, rfl, rfl, hl, hr, hn⟩ := pastCopy_sound h
      exact Bounds.isUnchecked_fault hk ▸ .fcopyCount hl hr hn
  | roll e ih => intro h; exact .roll (ih h)
  | unroll e ih => intro h; exact .unroll (ih h)
  | vlift e ih => intro h; exact .vlift (ih h)
  | rtail e ih => intro h; exact .rtail (ih h)
  | pack e ih => intro h; exact .pack (ih h)
  | unpack e b ih _ => intro h; exact .unpack (ih h)
  | _ => intro h; cases h

end HobbesCore
