/-
What some of the prelude's functions return. `Fill.lean`, `FillLoops.lean`
and `FillCalls.lean` say of `repeat`, `range`, `reverse` and `map` that the
array each hands back has every cell written. Here is what is in the cells:
the loop of each is followed again with the cells written so far in its
invariant.

The elements are values that are stored as they are (`Shared`): a constant,
a function, an array. A record, a variant or a fixed-length array is copied
into its cell, and then what the cell holds is the address of the copy, which
these statements do not describe. With nothing to copy, no run here needs its
typing, so each statement is of a run from any store that has the arguments.
-/
import HobbesCore.FillLoops
import HobbesCore.FillCalls
import HobbesCore.SafeExamples

namespace HobbesCore

/-- A list of `n` cells that all hold `a` is `n` copies of `a`. -/
theorem eq_replicate_of_nth? {α : Type} (a : α) :
    ∀ (n : Nat) (xs : List α), xs.length = n → (∀ m, m < n → nth? xs m = some a) →
      xs = List.replicate n a
  | 0, [], _, _ => rfl
  | 0, _ :: _, h, _ => by cases h
  | _ + 1, [], h, _ => by cases h
  | n + 1, y :: ys, h, hall => by
    have hy : y = a := Option.some.inj (hall 0 (Nat.succ_pos n))
    have ih := eq_replicate_of_nth? a n ys (Nat.succ.inj h)
      (fun m hm => hall (m + 1) (Nat.succ_lt_succ hm))
    subst hy
    subst ih
    rfl

/-!
## `repeat`
-/

/--
`arepeat(x, j, r)` runs to `r` with `x` in every cell, when the cells below
`j` hold `x` already and nothing has been written to the rest. Nothing else
that was in the store changes.
-/
theorem arepeat_writes {x : Term} (hx : Value x) {l : Nat} :
    ∀ (k j : Nat) (μ : Store) (a : Nat) (cs : Cells),
      Shared μ x → nth? μ a = some (arepeatArgs x j l) → nth? μ l = some (.array cs) →
      j + k = cs.length → cs.length < 2 ^ 63 →
      (∀ m, m < j → nth? cs m = some (some x)) →
      (∀ m, j ≤ m → m < cs.length → nth? cs m = some none) →
      ∃ μ' cs', Steps μ (.app arepeat (.loc a)) μ' (.loc l) ∧ nth? μ' l = some (.array cs') ∧
        cs'.length = cs.length ∧ (∀ m, m < cs'.length → nth? cs' m = some (some x)) ∧
        ∀ p o, p ≠ l → nth? μ p = some o → nth? μ' p = some o
  | 0, j, μ, a, cs, _, ha, hl, hjk, _, hw, _ => by
    have hj : j = cs.length := by omega
    subst hj
    refine ⟨μ, cs, ?_, hl, rfl, fun m hm => hw m hm, fun _ _ _ h => h⟩
    apply Steps.step (.betaFix .loc)
    rw [arepeat_unfold]
    apply Steps.step (.ite (.op2L (.projRead .loc ha idx_f1 rfl)))
    apply Steps.step (.ite (.op2R .lit (.alen (.projRead .loc ha idx_f2 rfl))))
    apply Steps.step (.ite (.op2R .lit (.length hl)))
    apply Steps.step (.ite (.op2Eval (c' := .bool true) (by simp [Op2.eval, Cmp.app])))
    apply Steps.step .iteTrue
    exact .step (.projRead .loc ha idx_f2 rfl) .refl
  | k + 1, j, μ, a, cs, hsh, ha, hl, hjk, hlt, hw, hb => by
    have hjlt : j < cs.length := by omega
    have hj63 : j < 2 ^ 63 := by omega
    obtain ⟨hj0, hjn⟩ := int64_ofNat_toInt hj63
    have hd : nth? cs j = some none := hb j (Nat.le_refl _) hjlt
    have hal : a ≠ l := by
      intro h; subst h; rw [ha] at hl; cases hl
    have hne : (Int64.ofNat j == Int64.ofNat cs.length) = false := by
      rw [beq_eq_false_iff_ne]
      intro h
      have := int64_ofNat_inj hj63 hlt h
      omega
    have hpre : Steps μ (.app arepeat (.loc a)) μ
        (.let_ (.aset .checked (.loc l) (.lit (.long (Int64.ofNat j))) x)
          ((arepeatNext a).rename Nat.succ)) := by
      apply Steps.step (.betaFix .loc)
      rw [arepeat_unfold]
      apply Steps.step (.ite (.op2L (.projRead .loc ha idx_f1 rfl)))
      apply Steps.step (.ite (.op2R .lit (.alen (.projRead .loc ha idx_f2 rfl))))
      apply Steps.step (.ite (.op2R .lit (.length hl)))
      apply Steps.step (.ite (.op2Eval (c' := .bool false) (by simp [Op2.eval, Cmp.app, hne])))
      apply Steps.step .iteFalse
      apply Steps.step (.let_ (.asetA (.projRead .loc ha idx_f2 rfl)))
      apply Steps.step (.let_ (.asetI .loc (.projRead .loc ha idx_f1 rfl)))
      exact .step (.let_ (.asetV .loc .lit (.projRead .loc ha idx_f0 rfl))) .refl
    -- `x` is stored as it is, so the cell holds `x` itself
    have ha1 : nth? (setCell μ l j (some x)) a = some (arepeatArgs x j l) := by
      rw [nth?_setCell_ne hal]; exact ha
    have hl1 : nth? (setCell μ l j (some x)) l = some (.array (setNth cs j (some x))) :=
      nth?_setCell_array hl
    obtain ⟨μ2, a2, hnext, ha2, hkeep, hshare, _⟩ := arepeatNext_steps hx ha1
    have hstep : Steps μ (.app arepeat (.loc a)) μ2 (.app arepeat (.loc a2)) := by
      refine hpre.trans ?_
      apply Steps.step (.let_ (.write hx hl hj0 (by rw [hjn]; exact hd) (.shared hsh .nil)))
      rw [hjn]
      apply Steps.step (.letV .lit)
      rw [arepeatNext_subst0]
      exact hnext
    have hw' : ∀ m, m < j + 1 → nth? (setNth cs j (some x)) m = some (some x) := by
      intro m hm
      by_cases hmj : m = j
      · subst hmj; exact nth?_setNth_eq cs m _ hjlt
      · rw [nth?_setNth_ne cs j m _ hmj]; exact hw m (by omega)
    have hb' : ∀ m, j + 1 ≤ m → m < (setNth cs j (some x)).length →
        nth? (setNth cs j (some x)) m = some none := by
      intro m hm hlen
      rw [length_setNth] at hlen
      rw [nth?_setNth_ne cs j m _ (by omega)]
      exact hb m (by omega) hlen
    obtain ⟨μ', cs', hrest, hl', hlen, hall, hk⟩ :=
      arepeat_writes hx k (j + 1) μ2 a2 (setNth cs j (some x)) (hshare _ (hsh.setCell hl)) ha2
        (hkeep _ _ hl1) (by rw [length_setNth]; omega) (by rw [length_setNth]; exact hlt) hw' hb'
    exact ⟨μ', cs', hstep.trans hrest, hl', by rw [hlen, length_setNth], hall,
      fun p o hp h => hk p o hp (hkeep _ _ (by rw [nth?_setCell_ne hp]; exact h))⟩

/--
`repeat(x, n)` for an `n` that is not negative runs to a new array of `n`
cells with `x` in every one, and changes nothing that was in the store. `x`
is a value that is stored as it is. The argument is any value that is the
record of the two.
-/
theorem repeat_value {x : Term} (hx : Value x) {μ : Store} {v : Term}
    {b j0 k0 k1 : Nat} {ls : List String} {cs0 : Cells} {n : Int64}
    (hsh : Shared μ x) (hvv : Value v)
    (hr : RecRef v b j0) (hb : nth? μ b = some (.record ls cs0))
    (hi0 : idx? (viewLabels ls j0) ".f0" = some k0) (hc0 : nth? cs0 (k0 + j0) = some (some x))
    (hi1 : idx? (viewLabels ls j0) ".f1" = some k1)
    (hc1 : nth? cs0 (k1 + j0) = some (some (.lit (.long n))))
    (hn : 0 ≤ n.toInt) :
    ∃ μ', Steps μ (.app repeatFn v) μ' (.loc μ.length) ∧
      nth? μ' μ.length = some (.array (List.replicate n.toInt.toNat (some x))) ∧
      ∀ p o, nth? μ p = some o → nth? μ' p = some o := by
  have hN : n.toInt.toNat < 2 ^ 63 := by
    have := Int64.toInt_lt n
    omega
  let μ3 : Store := (((μ ++ [Obj.array (List.replicate n.toInt.toNat none)]) ++ [Obj.record [] []]) ++
      [Obj.record [".f2"] [some (.loc μ.length)]]) ++
      [Obj.record [".f1", ".f2"] [some (.lit (.long 0)), some (.loc μ.length)]]
  have hargs : nth? (μ3 ++ [arepeatArgs x 0 μ.length]) μ3.length =
      some (arepeatArgs x 0 μ.length) := nth?_append_length _ _
  have harr : nth? (μ3 ++ [arepeatArgs x 0 μ.length]) μ.length =
      some (Obj.array (List.replicate n.toInt.toNat none)) :=
    nth?_append_left _ _ _ _ (nth?_append_left _ _ _ _ (nth?_append_left _ _ _ _
      (nth?_append_left _ _ _ _ (nth?_append_length μ _))))
  have hpre : Steps μ (.app repeatFn v) (μ3 ++ [arepeatArgs x 0 μ.length])
      (.app arepeat (.loc μ3.length)) := by
    apply Steps.step (.betaFix hvv)
    show Steps μ ((Term.app arepeat _).subst (instTm2 v repeatFn)) _ _
    rw [repeat_unfold]
    apply Steps.step (.appR .fixfn (.argConsL (.projRead hr hb hi0 hc0)))
    apply Steps.step (.appR .fixfn (.argConsR hx (.argConsR .lit
      (.argConsL (.anew (.projRead hr hb hi1 hc1))))))
    apply Steps.step (.appR .fixfn (.argConsR hx (.argConsR .lit (.argConsL (.newArray hn)))))
    apply Steps.step (.appR .fixfn (.argConsR hx (.argConsR .lit (.argConsR .loc .mkRecNil))))
    apply Steps.step (.appR .fixfn (.argConsR hx (.argConsR .lit
      (.mkArgCons .loc .loc (nth?_append_length _ _)))))
    apply Steps.step (.appR .fixfn (.argConsR hx (.mkArgCons .lit .loc (nth?_append_length _ _))))
    exact .step (.appR .fixfn (.mkArgCons hx .loc (nth?_append_length _ _))) .refl
  obtain ⟨μ', cs', hrun, hl', hlen, hall, hk⟩ :=
    arepeat_writes hx n.toInt.toNat 0 _ _ (List.replicate n.toInt.toNat none)
      (((((hsh.append _).append _).append _).append _).append _) hargs harr (by simp)
      (by simpa using hN) (fun m hm => absurd hm (Nat.not_lt_zero m))
      (fun m _ hm => nth?_replicate_blank _ m (by rw [List.length_replicate] at hm; exact hm))
  have hlen' : cs'.length = n.toInt.toNat := by simpa using hlen
  refine ⟨μ', hpre.trans hrun, ?_, fun p o h => ?_⟩
  · rw [hl', eq_replicate_of_nth? (some x) _ cs' hlen' (fun m hm => hall m (by omega))]
  · exact hk p o (Nat.ne_of_lt (nth?_lt _ _ _ h))
      (nth?_append_left _ _ _ _ (nth?_append_left _ _ _ _ (nth?_append_left _ _ _ _
        (nth?_append_left _ _ _ _ (nth?_append_left _ _ _ _ h)))))

/-- `repeat(x, n)` for a negative `n` stops with an error, at the new array:
the store is as it was. -/
theorem repeat_negative {x : Term} (hx : Value x) {μ : Store} {v : Term}
    {b j0 k0 k1 : Nat} {ls : List String} {cs0 : Cells} {n : Int64} (hvv : Value v)
    (hr : RecRef v b j0) (hb : nth? μ b = some (.record ls cs0))
    (hi0 : idx? (viewLabels ls j0) ".f0" = some k0) (hc0 : nth? cs0 (k0 + j0) = some (some x))
    (hi1 : idx? (viewLabels ls j0) ".f1" = some k1)
    (hc1 : nth? cs0 (k1 + j0) = some (some (.lit (.long n))))
    (hn : n.toInt < 0) :
    ∃ e', Steps μ (.app repeatFn v) μ e' ∧ Fault .error μ e' := by
  refine ⟨.app arepeat (.argCons ".f0" x (.argCons ".f1" (.lit (.long 0))
    (.argCons ".f2" (.anew (.lit (.long n))) .recNil))), ?_,
    .appR .fixfn (.argConsR hx (.argConsR .lit (.argConsL (.newNegative hn))))⟩
  apply Steps.step (.betaFix hvv)
  show Steps μ ((Term.app arepeat _).subst (instTm2 v repeatFn)) _ _
  rw [repeat_unfold]
  apply Steps.step (.appR .fixfn (.argConsL (.projRead hr hb hi0 hc0)))
  exact .step (.appR .fixfn (.argConsR hx (.argConsR .lit
    (.argConsL (.anew (.projRead hr hb hi1 hc1)))))) .refl

/-- `size(repeat(7L, 5L))`, the whole term the compiler compiles that test
expression to, runs to `5`. -/
theorem repeatEx_value : ∃ μ', Steps [] repeatEx μ' (.lit (.long 5)) := by
  have h1 : ∃ μ1 b, Steps [] repeatEx μ1 (.alen (.app repeatFn (.loc b))) ∧
      nth? μ1 b = some (.record [".f0", ".f1"]
        [some (.lit (.long 7)), some (.lit (.long 5))]) := by
    refine ⟨?_, ?_, ?run, ?g⟩
    case run =>
      unfold repeatEx
      stps
      exact .refl
    case g => sto
  obtain ⟨μ1, b, hrun1, hb⟩ := h1
  obtain ⟨μ', hrun, harr, _⟩ := repeat_value (x := .lit (.long 7)) .lit .lit .loc .loc hb
    (k0 := 0) (k1 := 1) rfl rfl rfl rfl (by decide : 0 ≤ (5 : Int64).toInt)
  refine ⟨μ', hrun1.trans ((Steps.lift (C := fun t => .alen t) .alen hrun).trans ?_)⟩
  refine .step (.length harr) ?_
  rw [List.length_replicate, int64_eq_ofNat _ (by decide)]
  exact .refl

/-!
## `range`
-/

set_option maxHeartbeats 1000000 in
/--
`rangeInto(lo + i, r, i)` runs to `r` with `lo + m` in each cell `m`, when the
cells below `i` hold that already and nothing has been written to the rest.
Nothing else that was in the store changes. The sums are of `long`s, as the
loop's are.
-/
theorem rangeInto_writes {r : Nat} {lo : Int64} :
    ∀ (k i : Nat) (μ : Store) (a : Nat) (cs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2"]
        [some (.lit (.long (lo + Int64.ofNat i))), some (.loc r),
          some (.lit (.long (Int64.ofNat i)))]) →
      nth? μ r = some (.array cs) → i + k = cs.length → cs.length < 2 ^ 63 →
      (∀ m, m < i → nth? cs m = some (some (.lit (.long (lo + Int64.ofNat m))))) →
      (∀ m, i ≤ m → m < cs.length → nth? cs m = some none) →
      ∃ μ' cs', Steps μ (.app rangeInto (.loc a)) μ' (.loc r) ∧ nth? μ' r = some (.array cs') ∧
        cs'.length = cs.length ∧
        (∀ m, m < cs'.length → nth? cs' m = some (some (.lit (.long (lo + Int64.ofNat m))))) ∧
        ∀ p o, p ≠ r → nth? μ p = some o → nth? μ' p = some o
  | 0, i, μ, a, cs, ha, hr, hik, _, hw, _ => by
    have hi : i = cs.length := by omega
    subst hi
    refine ⟨μ, cs, ?_, hr, rfl, hw, fun _ _ _ h => h⟩
    apply Steps.step rangeInto_call
    stps
    exact .refl
  | k + 1, i, μ, a, cs, ha, hr, hik, hlt, hw, hb => by
    have hilt : i < cs.length := by omega
    have hi63 : i < 2 ^ 63 := by omega
    obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
    have hne : ¬ Int64.ofNat i = Int64.ofNat cs.length := by
      intro h
      have := int64_ofNat_inj hi63 hlt h
      omega
    have hblank : nth? cs i = some none := hb i (Nat.le_refl _) hilt
    rw [← hin] at hblank
    have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
    have hseg : ∃ μ2 a2, Steps μ (.app rangeInto (.loc a)) μ2 (.app rangeInto (.loc a2)) ∧
        nth? μ2 a2 = some (.record [".f0", ".f1", ".f2"]
          [some (.lit (.long (lo + Int64.ofNat i + Int32.toInt64 1))), some (.loc r),
            some (.lit (.long (Int64.ofNat i + Int32.toInt64 1)))]) ∧
        nth? μ2 r = some (.array (setNth cs (Int64.ofNat i).toInt.toNat
          (some (.lit (.long (lo + Int64.ofNat i)))))) ∧
        ∀ p o, p ≠ r → nth? μ p = some o → nth? μ2 p = some o := by
      refine ⟨?store, ?args, ?run, ?g1, ?g2, ?g3⟩
      case run =>
        apply Steps.step rangeInto_call
        stps
        call
        stps
        call
        stps
        exact .refl
      case g1 => sto
      case g2 => sto
      case g3 => intro p o hp h; sto
    obtain ⟨μ2, a2, hstep, ha2, hr2, hkeep⟩ := hseg
    rw [hin] at hr2
    rw [← int64_ofNat_succ, Int64.add_assoc, ← int64_ofNat_succ] at ha2
    have hw' : ∀ m, m < i + 1 → nth? (setNth cs i (some (.lit (.long (lo + Int64.ofNat i))))) m =
        some (some (.lit (.long (lo + Int64.ofNat m)))) := by
      intro m hm
      by_cases hmi : m = i
      · subst hmi; exact nth?_setNth_eq cs m _ hilt
      · rw [nth?_setNth_ne cs i m _ hmi]; exact hw m (by omega)
    have hb' : ∀ m, i + 1 ≤ m →
        m < (setNth cs i (some (.lit (.long (lo + Int64.ofNat i))))).length →
        nth? (setNth cs i (some (.lit (.long (lo + Int64.ofNat i))))) m = some none := by
      intro m hm hlen
      rw [length_setNth] at hlen
      rw [nth?_setNth_ne cs i m _ (by omega)]
      exact hb m (by omega) hlen
    obtain ⟨μ', cs', hrest, hr', hlen, hall, hk⟩ :=
      rangeInto_writes k (i + 1) μ2 a2 _ ha2 hr2 (by rw [length_setNth]; omega)
        (by rw [length_setNth]; exact hlt) hw' hb'
    exact ⟨μ', cs', hstep.trans hrest, hr', by rw [hlen, length_setNth], hall,
      fun p o hp h => hk p o hp (hkeep p o hp h)⟩

/-- How many elements `range(lo, hi)` has: `hi - lo + 1` as the `long`s give
it, where `lo` is not greater than `hi` and that number is positive, and none
otherwise. -/
def rangeLen (lo hi : Int64) : Nat :=
  if hi < lo then 0 else if 0 < hi - lo + 1 then (hi - lo + 1).toInt.toNat else 0

/-- Where `hi - lo + 1` is a `long`, that is how many. -/
theorem rangeLen_eq {lo hi : Int64} (h : lo.toInt ≤ hi.toInt)
    (hs : hi.toInt - lo.toInt + 1 < 2 ^ 63) :
    rangeLen lo hi = (hi.toInt - lo.toInt + 1).toNat := by
  have h1 : ¬ hi < lo := by rw [Int64.lt_iff_toInt_lt]; omega
  have e1 : (1 : Int64).toInt = 1 := by decide
  have hd : (hi - lo).toInt = hi.toInt - lo.toInt := by
    rw [Int64.toInt_sub]; apply Int.bmod_eq_of_le <;> omega
  have hn : (hi - lo + 1).toInt = hi.toInt - lo.toInt + 1 := by
    rw [Int64.toInt_add, hd, e1]; apply Int.bmod_eq_of_le <;> omega
  have h2 : (0 : Int64) < hi - lo + 1 := by
    rw [Int64.lt_iff_toInt_lt, Int64.toInt_zero, hn]; omega
  simp [rangeLen, h1, h2, hn]

set_option maxHeartbeats 1000000 in
/--
`range(lo, hi)` runs to a new array of `rangeLen lo hi` cells with `lo + m`
in cell `m`, and changes nothing that was in the store: the `long`s from `lo`
to `hi`, and no elements where `lo` is greater than `hi`. The argument is any
value that is the record of the two.
-/
theorem range_value {μ : Store} {v : Term} {b j k0 k1 : Nat}
    {ls : List String} {cs0 : Cells} {lo hi : Int64} (hv : Value v) [Closed v]
    (hr : RecRef v b j) (hb : nth? μ b = some (.record ls cs0))
    (hi0 : idx? (viewLabels ls j) ".f0" = some k0)
    (hc0 : nth? cs0 (k0 + j) = some (some (.lit (.long lo))))
    (hi1 : idx? (viewLabels ls j) ".f1" = some k1)
    (hc1 : nth? cs0 (k1 + j) = some (some (.lit (.long hi)))) :
    ∃ μ' r cs, Steps μ (.app rangeFn v) μ' (.loc r) ∧ nth? μ' r = some (.array cs) ∧
      cs.length = rangeLen lo hi ∧
      (∀ m, m < cs.length → nth? cs m = some (some (.lit (.long (lo + Int64.ofNat m))))) ∧
      ∀ p o, nth? μ p = some o → nth? μ' p = some o := by
  have e1 : Int32.toInt64 1 = (1 : Int64) := by decide
  by_cases hgt : hi < lo
  · refine ⟨?s, ?r, [], ?run, ?g, ?len, ?all, ?keep⟩
    case run =>
      apply Steps.step (rangeFn_callv hv)
      stps
      exact .refl
    case g => sto
    case len => simp [rangeLen, hgt]
    case all => intro m hm; cases hm
    case keep => intro p o h; sto
  · by_cases hn : (0 : Int64) < hi - lo + Int32.toInt64 1
    · have hn0 : 0 ≤ (hi - lo + Int32.toInt64 1).toInt := by
        rw [Int64.lt_iff_toInt_lt, Int64.toInt_zero] at hn; omega
      have hn63 := Int64.toInt_lt (hi - lo + Int32.toInt64 1)
      have hn1 : (0 : Int64) < hi - lo + 1 := e1 ▸ hn
      have hseg : ∃ μ2 a2 r, Steps μ (.app rangeFn v) μ2 (.app rangeInto (.loc a2)) ∧
          nth? μ2 a2 = some (.record [".f0", ".f1", ".f2"]
            [some (.lit (.long lo)), some (.loc r), some (.lit (.long 0))]) ∧
          nth? μ2 r = some (.array
            (List.replicate (hi - lo + Int32.toInt64 1).toInt.toNat none)) ∧
          (∀ p o, nth? μ p = some o → nth? μ2 p = some o) ∧ μ.length ≤ r := by
        refine ⟨?store, ?args, ?rr, ?run, ?g1, ?g2, ?g3, ?g4⟩
        case run =>
          apply Steps.step (rangeFn_callv hv)
          stps
          call
          stps
          exact .refl
        case g1 => sto
        case g2 => sto
        case g3 => intro p o h; sto
        case g4 => simp only [List.length_append, List.length_cons, List.length_nil]; omega
      obtain ⟨μ2, a2, r, hstep, ha2, hr2, hkeep, hle⟩ := hseg
      have e0 : Int64.ofNat 0 = 0 := rfl
      obtain ⟨μ', cs', hrest, hr', hlen, hall, hk⟩ :=
        rangeInto_writes (r := r) (lo := lo) (hi - lo + Int32.toInt64 1).toInt.toNat 0 μ2 a2 _
          (by rw [e0, Int64.add_zero]; exact ha2) hr2 (by rw [List.length_replicate]; omega)
          (by rw [List.length_replicate]; omega) (fun m hm => absurd hm (Nat.not_lt_zero m))
          (fun m _ hm => nth?_replicate_blank _ m (by rw [List.length_replicate] at hm; exact hm))
      refine ⟨μ', r, cs', hstep.trans hrest, hr', ?_, hall, fun p o h =>
        hk p o (by have := nth?_lt _ _ _ h; omega) (hkeep p o h)⟩
      rw [hlen, List.length_replicate, e1]
      simp [rangeLen, hgt, hn1]
    · have hn1 : ¬ (0 : Int64) < hi - lo + 1 := e1 ▸ hn
      refine ⟨?s2, ?r2, [], ?run2, ?g', ?len2, ?all2, ?keep2⟩
      case run2 =>
        apply Steps.step (rangeFn_callv hv)
        stps
        call
        stps
        exact .refl
      case g' => sto
      case len2 => simp [rangeLen, hgt, hn1]
      case all2 => intro m hm; cases hm
      case keep2 => intro p o h; sto

/-!
## `reverse`
-/

set_option maxHeartbeats 2000000 in
/--
`selectElementsInto(xs, element, i, n, r, n-1-i, -1)` runs to `r` with
`xs[n-1-m]` in each cell `m`, when the cells from `n-i` hold that already and
nothing has been written to the rest. `n` is no more than the length of `xs`,
whose elements are values stored as they are. Nothing else that was in the
store changes.
-/
theorem reverseInto_writes {xs r N : Nat} {scs : Cells} {nv : Int64}
    (hxr : xs ≠ r) (hN : N ≤ scs.length) (hlt : N < 2 ^ 63) (hnv : nv = Int64.ofNat N)
    (hsw : Written scs) (hval : ∀ m w, nth? scs m = some (some w) → Value w) :
    ∀ (k i : Nat) (μ : Store) (a : Nat) (jv : Int64) (cs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5", ".f6"]
        [some (.loc xs), some elementFn, some (.lit (.long (Int64.ofNat i))),
          some (.lit (.long nv)), some (.loc r), some (.lit (.long jv)),
          some (.lit (.long (-1)))]) →
      nth? μ xs = some (.array scs) → nth? μ r = some (.array cs) →
      (∀ m w, nth? scs m = some (some w) → Shared μ w) →
      cs.length = N → i + k = N → jv.toInt + 1 + i = N →
      (∀ m, m < N → N ≤ m + i → nth? cs m = nth? scs (N - 1 - m)) →
      (∀ m, m + i < N → nth? cs m = some none) →
      ∃ μ' cs', Steps μ (.app selectElementsInto (.loc a)) μ' (.loc r) ∧
        nth? μ' r = some (.array cs') ∧ cs'.length = N ∧
        (∀ m, m < N → nth? cs' m = nth? scs (N - 1 - m)) ∧
        ∀ p o, p ≠ r → nth? μ p = some o → nth? μ' p = some o
  | 0, i, μ, a, jv, cs, ha, hsrc, hr, _, hlen, hik, hj, hw, _ => by
    subst hnv
    have hi : i = N := by omega
    subst hi
    refine ⟨μ, cs, ?_, hr, hlen, fun m hm => hw m hm (by omega), fun _ _ _ h => h⟩
    apply Steps.step selectElementsInto_call
    stps
    exact .refl
  | k + 1, i, μ, a, jv, cs, ha, hsrc, hr, hsh, hlen, hik, hj, hw, hbl => by
    subst hnv
    have hi63 : i < 2 ^ 63 := by omega
    obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
    have hne : ¬ Int64.ofNat i = Int64.ofNat N := by
      intro h
      have := int64_ofNat_inj hi63 hlt h
      omega
    obtain ⟨v, hcell0⟩ := hsw i (by omega)
    have hvv : Value v := hval i v hcell0
    have hvs : Shared μ v := hsh i v hcell0
    have hcell := hcell0
    have hj0 : 0 ≤ jv.toInt := by omega
    have hblank : nth? cs jv.toInt.toNat = some none := hbl _ (by omega)
    rw [← hin] at hcell
    have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
    have hseg : ∃ μ2 a2, Steps μ (.app selectElementsInto (.loc a)) μ2
          (.app selectElementsInto (.loc a2)) ∧
        nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5", ".f6"]
          [some (.loc xs), some elementFn, some (.lit (.long (Int64.ofNat i + 1))),
            some (.lit (.long (Int64.ofNat N))), some (.loc r), some (.lit (.long (jv + -1))),
            some (.lit (.long (-1)))]) ∧
        nth? μ2 xs = some (.array scs) ∧
        nth? μ2 r = some (.array (setNth cs jv.toInt.toNat (some v))) ∧
        (∀ w, Shared μ w → Shared μ2 w) ∧
        ∀ p o, p ≠ r → nth? μ p = some o → nth? μ2 p = some o := by
      refine ⟨?store, ?args, ?run, ?g1, ?g2, ?g3, ?g4, ?g5⟩
      case run =>
        apply Steps.step selectElementsInto_call
        stps
        call
        stps
        exact .refl
      case g1 => sto
      case g2 => sto
      case g3 => sto
      case g4 => intro w h; shr
      case g5 => intro p o hp h; sto
    obtain ⟨μ2, a2, hstep, ha2, hxs2, hr2, hshare, hkeep⟩ := hseg
    rw [← int64_ofNat_succ'] at ha2
    have hw' : ∀ m, m < N → N ≤ m + (i + 1) →
        nth? (setNth cs jv.toInt.toNat (some v)) m = nth? scs (N - 1 - m) := by
      intro m hm hge
      by_cases hmj : m = jv.toInt.toNat
      · have hi' : N - 1 - m = i := by omega
        rw [hmj, nth?_setNth_eq cs _ _ (by omega), ← hmj, hi', hcell0]
      · rw [nth?_setNth_ne cs _ m _ hmj]; exact hw m hm (by omega)
    have hbl' : ∀ m, m + (i + 1) < N →
        nth? (setNth cs jv.toInt.toNat (some v)) m = some none := by
      intro m hm
      rw [nth?_setNth_ne cs _ m _ (by omega)]
      exact hbl m (by omega)
    obtain ⟨μ', cs', hrest, hr', hlen', hall, hk⟩ :=
      reverseInto_writes (nv := Int64.ofNat N) hxr hN hlt rfl hsw hval k (i + 1) μ2 a2 (jv + -1)
        (setNth cs jv.toInt.toNat (some v)) ha2 hxs2 hr2 (fun m w h => hshare w (hsh m w h))
        (by rw [length_setNth]; exact hlen) (by omega) (by rw [int64_pred jv hj0]; omega) hw' hbl'
    exact ⟨μ', cs', hstep.trans hrest, hr', hlen', hall,
      fun p o hp h => hk p o hp (hkeep p o hp h)⟩

set_option maxHeartbeats 1000000 in
/--
`reverse(xs)`, for `xs` an array of values stored as they are, shorter than
2^63, runs to a new array as long with `xs[n-1-m]` in each cell `m`, and
changes nothing that was in the store. The argument is any value that is the
record of `xs`.
-/
theorem reverse_value {μ : Store} {v : Term} {b j k0 xs : Nat}
    {ls : List String} {cs0 scs : Cells} (hv : Value v) [Closed v]
    (hr : RecRef v b j) (hb : nth? μ b = some (.record ls cs0))
    (hi0 : idx? (viewLabels ls j) ".f0" = some k0)
    (hc0 : nth? cs0 (k0 + j) = some (some (.loc xs)))
    (hxs : nth? μ xs = some (.array scs)) (hsw : Written scs)
    (hval : ∀ m w, nth? scs m = some (some w) → Value w)
    (hsh : ∀ m w, nth? scs m = some (some w) → Shared μ w)
    (hlt : scs.length < 2 ^ 63) :
    ∃ μ' cs, Steps μ (.app reverseFn v) μ' (.loc μ.length) ∧
      nth? μ' μ.length = some (.array cs) ∧ cs.length = scs.length ∧
      (∀ m, m < scs.length → nth? cs m = nth? scs (scs.length - 1 - m)) ∧
      ∀ p o, nth? μ p = some o → nth? μ' p = some o := by
  obtain ⟨hL0, hLn⟩ := int64_ofNat_toInt hlt
  have hxlt := nth?_lt _ _ _ hxs
  have hseg : ∃ μ2 a2, Steps μ (.app reverseFn v) μ2 (.app selectElementsInto (.loc a2)) ∧
      nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5", ".f6"]
        [some (.loc xs), some elementFn, some (.lit (.long 0)),
          some (.lit (.long (Int64.ofNat scs.length))), some (.loc μ.length),
          some (.lit (.long (Int64.ofNat scs.length - 1))), some (.lit (.long (-1)))]) ∧
      nth? μ2 xs = some (.array scs) ∧
      nth? μ2 μ.length = some (.array
        (List.replicate (Int64.ofNat scs.length).toInt.toNat none)) ∧
      (∀ w, Shared μ w → Shared μ2 w) ∧
      ∀ p o, nth? μ p = some o → nth? μ2 p = some o := by
    refine ⟨?store, ?args, ?run, ?g1, ?g2, ?g3, ?g4, ?g5⟩
    case run =>
      apply Steps.step (reverseFn_callv hv)
      stps
      exact .refl
    case g1 => sto
    case g2 => sto
    case g3 => sto
    case g4 => intro w h; shr
    case g5 => intro p o h; sto
  obtain ⟨μ2, a2, hstep, ha2, hxs2, hr2, hshare, hkeep⟩ := hseg
  rw [hLn] at hr2
  rw [Int64.sub_eq_add_neg] at ha2
  have e0 : Int64.ofNat 0 = 0 := rfl
  obtain ⟨μ', cs', hrest, hr', hlen', hall, hk⟩ :=
    reverseInto_writes (nv := Int64.ofNat scs.length) (Nat.ne_of_lt hxlt) (Nat.le_refl _) hlt rfl
      hsw hval scs.length 0 μ2 a2 (Int64.ofNat scs.length + -1) (List.replicate scs.length none)
      (by rw [e0]; exact ha2) hxs2 hr2 (fun m w h => hshare w (hsh m w h))
      (by rw [List.length_replicate]) (by omega) (by rw [int64_pred _ hL0]; omega)
      (fun m hm hge => by omega)
      (fun m hm => nth?_replicate_blank _ m (by omega))
  exact ⟨μ', cs', hstep.trans hrest, hr', hlen', hall,
    fun p o h => hk p o (Nat.ne_of_lt (nth?_lt _ _ _ h)) (hkeep p o h)⟩

/-!
## `map`
-/

set_option maxHeartbeats 2000000 in
/--
`amap(f, i, ys, xs)` runs to `ys` with `g m` in each cell `m`, when the cells
below `i` hold that already and nothing has been written to the rest. `g m`
is what the call of `f` on element `m` of `xs` runs to, from any store, and
that run adds objects to the store and changes none. Nothing else that was in
the store changes.
-/
theorem amap_writes {f : Term} {g : Nat → Term} {xs ys N : Nat} {scs : Cells}
    (hfv : Value f) (hN : scs.length = N) (hlt : N < 2 ^ 63) (hxy : xs ≠ ys)
    (hsw : Written scs) (hval : ∀ m x, nth? scs m = some (some x) → Value x)
    (hf : ∀ m x, nth? scs m = some (some x) → ∀ (ν : Store) (c : Nat),
      nth? ν c = some (.record [".f0"] [some x]) →
      ∃ ν', Steps ν (.app f (.loc c)) ν' (g m) ∧ Ext ν ν' ∧ Value (g m) ∧ Shared ν' (g m)) :
    ∀ (k i : Nat) (μ : Store) (a : Nat) (dcs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some (.lit (.long (Int64.ofNat i))), some (.loc ys), some (.loc xs)]) →
      nth? μ xs = some (.array scs) → nth? μ ys = some (.array dcs) →
      dcs.length = N → i + k = N →
      (∀ m, m < i → nth? dcs m = some (some (g m))) →
      (∀ m, i ≤ m → m < N → nth? dcs m = some none) →
      ∃ μ' cs', Steps μ (.app amapFn (.loc a)) μ' (.loc ys) ∧
        nth? μ' ys = some (.array cs') ∧ cs'.length = N ∧
        (∀ m, m < N → nth? cs' m = some (some (g m))) ∧
        ∀ p o, p ≠ ys → nth? μ p = some o → nth? μ' p = some o
  | 0, i, μ, a, dcs, ha, hxs, hys, hdl, hik, hw, _ => by
    have hi : Int64.ofNat i = Int64.ofNat scs.length := by
      have : i = N := by omega
      rw [hN, this]
    refine ⟨μ, dcs, ?_, hys, hdl, fun m hm => hw m (by omega), fun _ _ _ h => h⟩
    apply Steps.step amapFn_call
    stps
    exact .refl
  | k + 1, i, μ, a, dcs, ha, hxs, hys, hdl, hik, hw, hb => by
    have hi63 : i < 2 ^ 63 := by omega
    obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
    have hne : ¬ Int64.ofNat i = Int64.ofNat scs.length := by
      intro h
      have := int64_ofNat_inj hi63 (by omega) h
      omega
    have hne' : ¬ Int64.ofNat i = Int64.ofNat N := hN ▸ hne
    obtain ⟨x, hcell0⟩ := hsw i (by omega)
    have hxv : Value x := hval i x hcell0
    have hcell := hcell0
    have hblank : nth? dcs i = some none := hb i (Nat.le_refl _) (by omega)
    rw [← hin] at hcell hblank
    have hay : a ≠ ys := ne_of_obj ha hys (fun e => by cases e)
    -- up to the call of `f`
    have hseg1 : Steps μ (.app amapFn (.loc a))
        (μ ++ [Obj.record [] []] ++ [Obj.record [".f0"] [some x]])
        (amapAt ys (Int64.ofNat i) a (.app f (.loc (μ ++ [Obj.record [] []]).length))) := by
      apply Steps.step amapFn_call
      stps
      exact .refl
    obtain ⟨ν', hcall, hext, hgv, hgs⟩ := hf i x hcell0 _ _ (nth?_append_length _ _)
    have hseg2 : Steps μ (.app amapFn (.loc a)) ν' (amapAt ys (Int64.ofNat i) a (g i)) :=
      hseg1.trans (Steps.asetV .loc .lit hcall).let_
    -- the write of what it came back with, and on to the next call of `amap`
    have hseg3 : ∃ μ2 a2, Steps ν' (amapAt ys (Int64.ofNat i) a (g i)) μ2
          (.app amapFn (.loc a2)) ∧
        nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3"]
          [some f, some (.lit (.long (Int64.ofNat i + 1))), some (.loc ys), some (.loc xs)]) ∧
        nth? μ2 xs = some (.array scs) ∧
        nth? μ2 ys = some (.array (setNth dcs (Int64.ofNat i).toInt.toNat (some (g i)))) ∧
        ∀ p o, p ≠ ys → nth? μ p = some o → nth? μ2 p = some o := by
      refine ⟨?store, ?args, ?run, ?g1, ?g2, ?g3, ?g4⟩
      case run =>
        unfold amapAt amapRest
        stps
        exact .refl
      case g1 => sto
      case g2 => sto
      case g3 => sto
      case g4 => intro p o hp h; sto
    obtain ⟨μ2, a2, hstep, ha2, hxs2, hys2, hkeep⟩ := hseg3
    rw [← int64_ofNat_succ'] at ha2
    rw [hin] at hys2
    have hw' : ∀ m, m < i + 1 → nth? (setNth dcs i (some (g i))) m = some (some (g m)) := by
      intro m hm
      by_cases hmi : m = i
      · subst hmi; exact nth?_setNth_eq dcs m _ (by omega)
      · rw [nth?_setNth_ne dcs i m _ hmi]; exact hw m (by omega)
    have hb' : ∀ m, i + 1 ≤ m → m < N → nth? (setNth dcs i (some (g i))) m = some none := by
      intro m hm hlen
      rw [nth?_setNth_ne dcs i m _ (by omega)]
      exact hb m (by omega) hlen
    obtain ⟨μ', cs', hrest, hr', hlen', hall, hk⟩ :=
      amap_writes hfv hN hlt hxy hsw hval hf k (i + 1) μ2 a2 (setNth dcs i (some (g i)))
        ha2 hxs2 hys2 (by rw [length_setNth]; exact hdl) (by omega) hw' hb'
    exact ⟨μ', cs', (hseg2.trans hstep).trans hrest, hr', hlen', hall,
      fun p o hp h => hk p o hp (hkeep p o hp h)⟩

set_option maxHeartbeats 1000000 in
/--
`map(f, xs)`, for `xs` an array shorter than 2^63 with every cell written,
runs to a new array as long with `g m` in each cell `m`, and changes nothing
that was in the store: element `m` of the result is what `f` returns for
element `m` of `xs`. That is said of an `f` whose call on the record of each
element runs, from any store, to a value `g m` that is stored as it is, and
adds objects to the store and changes none.
-/
theorem map_value {f : Term} {g : Nat → Term} {μ : Store} {a xs : Nat} {scs : Cells}
    (hfv : Value f) (ha : nth? μ a = some (.record [".f0", ".f1"] [some f, some (.loc xs)]))
    (hxs : nth? μ xs = some (.array scs)) (hsw : Written scs) (hlt : scs.length < 2 ^ 63)
    (hval : ∀ m x, nth? scs m = some (some x) → Value x)
    (hf : ∀ m x, nth? scs m = some (some x) → ∀ (ν : Store) (c : Nat),
      nth? ν c = some (.record [".f0"] [some x]) →
      ∃ ν', Steps ν (.app f (.loc c)) ν' (g m) ∧ Ext ν ν' ∧ Value (g m) ∧ Shared ν' (g m)) :
    ∃ μ' cs, Steps μ (.app mapFn (.loc a)) μ' (.loc μ.length) ∧
      nth? μ' μ.length = some (.array cs) ∧ cs.length = scs.length ∧
      (∀ m, m < scs.length → nth? cs m = some (some (g m))) ∧
      ∀ p o, nth? μ p = some o → nth? μ' p = some o := by
  obtain ⟨hL0, hLn⟩ := int64_ofNat_toInt hlt
  have hxlt := nth?_lt _ _ _ hxs
  have hseg : ∃ μ2 a2, Steps μ (.app mapFn (.loc a)) μ2 (.app amapFn (.loc a2)) ∧
      nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some (.lit (.long (Int64.ofNat 0))), some (.loc μ.length), some (.loc xs)]) ∧
      nth? μ2 μ.length = some (.array (List.replicate (Int64.ofNat scs.length).toInt.toNat none)) ∧
      nth? μ2 xs = some (.array scs) ∧
      ∀ p o, nth? μ p = some o → nth? μ2 p = some o := by
    refine ⟨?store, ?args, ?run, ?g1, ?g2, ?g3, ?g4⟩
    case run =>
      apply Steps.step mapFn_call
      stps
      exact .refl
    case g1 => sto
    case g2 => sto
    case g3 => sto
    case g4 => intro p o h; sto
  obtain ⟨μ2, a2, hstep, ha2, hys2, hxs2, hkeep⟩ := hseg
  rw [hLn] at hys2
  obtain ⟨μ', cs', hrest, hr', hlen', hall, hk⟩ :=
    amap_writes (N := scs.length) hfv rfl hlt (Nat.ne_of_lt hxlt) hsw hval hf scs.length 0 μ2 a2
      (List.replicate scs.length none) ha2 hxs2 hys2 (by rw [List.length_replicate]) (by omega)
      (fun m hm => absurd hm (Nat.not_lt_zero m))
      (fun m _ hm => nth?_replicate_blank _ m hm)
  exact ⟨μ', cs', hstep.trans hrest, hr', hlen', hall,
    fun p o h => hk p o (Nat.ne_of_lt (nth?_lt _ _ _ h)) (hkeep p o h)⟩

/-!
## Two calls

`range(1L, 3L)` is the call in one of the test expressions the differential
test pins `range` with. The other is `map` of a function that the hypothesis
of `map_value` holds of, so that it is not about nothing: negation, as a
function of the element alone.
-/

/-- Two lists as long as each other with the same element at each place are the same. -/
theorem ext_nth? {α : Type} : ∀ (xs ys : List α), xs.length = ys.length →
    (∀ m, m < xs.length → nth? xs m = nth? ys m) → xs = ys
  | [], [], _, _ => rfl
  | [], _ :: _, h, _ => by cases h
  | _ :: _, [], h, _ => by cases h
  | x :: xs, y :: ys, h, hall => by
    have hxy : x = y := Option.some.inj (hall 0 (Nat.succ_pos _))
    have ih := ext_nth? xs ys (Nat.succ.inj h) (fun m hm => hall (m + 1) (Nat.succ_lt_succ hm))
    rw [hxy, ih]

theorem nth?_mapped {α β : Type} (f : α → β) : ∀ (l : List α) (k : Nat),
    nth? (l.map f) k = (nth? l k).map f
  | [], _ => rfl
  | _ :: _, 0 => rfl
  | _ :: l, k + 1 => nth?_mapped f l k

/-- `range(1L, 3L)` runs to a new array of `1`, `2` and `3`. -/
theorem range_1_3 {μ : Store} {b : Nat}
    (hb : nth? μ b = some (.record [".f0", ".f1"]
      [some (.lit (.long 1)), some (.lit (.long 3))])) :
    ∃ μ' r, Steps μ (.app rangeFn (.loc b)) μ' (.loc r) ∧ nth? μ' r = some (.array
      [some (.lit (.long 1)), some (.lit (.long 2)), some (.lit (.long 3))]) := by
  haveI : Closed (.loc b) := ⟨fun _ => rfl, fun _ => rfl⟩
  obtain ⟨μ', r, cs, hrun, hr, hlen, hall, _⟩ :=
    range_value (lo := 1) (hi := 3) .loc .loc hb (k0 := 0) (k1 := 1) rfl rfl rfl rfl
  have h3 : rangeLen 1 3 = 3 := by decide
  have e0 : (1 : Int64) + Int64.ofNat 0 = 1 := by decide
  have e1 : (1 : Int64) + Int64.ofNat 1 = 2 := by decide
  have e2 : (1 : Int64) + Int64.ofNat 2 = 3 := by decide
  rw [h3] at hlen
  refine ⟨μ', r, hrun, ?_⟩
  rw [hr, ext_nth? cs [some (.lit (.long 1)), some (.lit (.long 2)), some (.lit (.long 3))] hlen
    (fun m hm => ?_)]
  rw [hall m hm]
  rw [hlen] at hm
  match m, hm with
  | 0, _ => rw [e0]; rfl
  | 1, _ => rw [e1]; rfl
  | 2, _ => rw [e2]; rfl
  | m + 3, h => omega

/-- `\x.-x` at `long`. -/
def negLFn : Term := .fixfn (.op1 (.neg .long) (.proj (.var 0) ".f0"))

/-- The cells of an array of `long`s. -/
def longCells (ns : List Int64) : Cells := ns.map fun n => some (.lit (.long n))

theorem nth?_longCells {ns : List Int64} {m : Nat} {w : Term}
    (h : nth? (longCells ns) m = some (some w)) : ∃ n, nth? ns m = some n ∧ w = .lit (.long n) := by
  unfold longCells at h
  rw [nth?_mapped] at h
  cases hn : nth? ns m with
  | none => rw [hn] at h; cases h
  | some n => rw [hn] at h; cases h; exact ⟨n, rfl, rfl⟩

/-- What `map(\x.-x, ns)` has in cell `m`. -/
def negAt (ns : List Int64) (m : Nat) : Term :=
  match nth? ns m with
  | some n => .lit (.long (-n))
  | none => .lit .unit

/-- `map(\x.-x, ns)` for an array of `long`s runs to a new array of each negated. -/
theorem map_neg {μ : Store} {a xs : Nat} {ns : List Int64}
    (ha : nth? μ a = some (.record [".f0", ".f1"] [some negLFn, some (.loc xs)]))
    (hxs : nth? μ xs = some (.array (longCells ns))) (hlt : ns.length < 2 ^ 63) :
    ∃ μ', Steps μ (.app mapFn (.loc a)) μ' (.loc μ.length) ∧
      nth? μ' μ.length = some (.array (longCells (ns.map (- ·)))) := by
  have hlen : (longCells ns).length = ns.length := List.length_map _
  have hsw : Written (longCells ns) := by
    intro m hm
    obtain ⟨n, hn⟩ := nth?_of_lt ns m (hlen ▸ hm)
    exact ⟨.lit (.long n), by unfold longCells; rw [nth?_mapped, hn]; rfl⟩
  have hval : ∀ m x, nth? (longCells ns) m = some (some x) → Value x := by
    intro m x h
    obtain ⟨n, _, rfl⟩ := nth?_longCells h
    exact .lit
  have hf : ∀ m x, nth? (longCells ns) m = some (some x) → ∀ (ν : Store) (c : Nat),
      nth? ν c = some (.record [".f0"] [some x]) →
      ∃ ν', Steps ν (.app negLFn (.loc c)) ν' (negAt ns m) ∧ Ext ν ν' ∧ Value (negAt ns m) ∧
        Shared ν' (negAt ns m) := by
    intro m x h ν c hc
    obtain ⟨n, hn, rfl⟩ := nth?_longCells h
    have hg : negAt ns m = .lit (.long (-n)) := by simp [negAt, hn]
    rw [hg]
    refine ⟨ν, ?_, Ext.refl, .lit, .lit⟩
    apply Steps.step (Step.betaFix .loc)
    show Steps ν (.op1 (.neg .long) (.proj (.loc c) ".f0")) ν _
    apply Steps.step (.op1 (.projRead .loc hc (k := 0) (by simp [idx?]) rfl))
    exact .step (.op1Eval rfl) .refl
  obtain ⟨μ', cs, hrun, hr, hl, hall, _⟩ :=
    map_value (g := negAt ns) .fixfn ha hxs hsw (by rw [hlen]; exact hlt) hval hf
  refine ⟨μ', hrun, ?_⟩
  rw [hr, ext_nth? cs (longCells (ns.map (- ·))) (by simp [hl, longCells]) (fun m hm => ?_)]
  have hm' : m < ns.length := by rw [hl, hlen] at hm; exact hm
  obtain ⟨n, hn⟩ := nth?_of_lt ns m hm'
  rw [hall m (by rw [hlen]; exact hm')]
  unfold longCells
  rw [nth?_mapped, nth?_mapped, hn]
  simp [negAt, hn]

end HobbesCore
