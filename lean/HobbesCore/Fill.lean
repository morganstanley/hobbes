/-
Loops of the boot scripts that fill a new array: each writes every cell of
the array before it hands the array back, so nothing can read a cell of it
that has not been written. That is what lets the boot script allocate the
array with `newArray`, which does not fill it with zeros first.

The terms here are the ones the compiler's exporter writes for the boot
script's functions (`lean/difftest/export.C`); the differential test checks
that they still are (`DiffTest.lean`, `pinned`).
-/
import HobbesCore.Determinism

namespace HobbesCore

theorem Steps.trans {μ μ' μ'' : Store} {e e' e'' : Term} (h1 : Steps μ e μ' e')
    (h2 : Steps μ' e' μ'' e'') : Steps μ e μ'' e'' := by
  induction h1 with
  | refl => exact h2
  | step hs _ ih => exact .step hs (ih h2)

/-- A run inside a term, where each step inside is a step of the whole. -/
theorem Steps.lift {C : Term → Term}
    (hC : ∀ {μ μ' : Store} {a a' : Term}, Step μ a μ' a' → Step μ (C a) μ' (C a'))
    {μ μ' : Store} {a a' : Term} (h : Steps μ a μ' a') : Steps μ (C a) μ' (C a') := by
  induction h with
  | refl => exact .refl
  | step hs _ ih => exact .step (hC hs) ih

theorem nth?_setNth_eq {α : Type} :
    ∀ (xs : List α) (n : Nat) (a : α), n < xs.length → nth? (setNth xs n a) n = some a
  | [], _, _, h => absurd h (Nat.not_lt_zero _)
  | _ :: _, 0, _, _ => rfl
  | _ :: xs, n + 1, a, h => nth?_setNth_eq xs n a (Nat.lt_of_succ_lt_succ h)

theorem nth?_setNth_ne {α : Type} :
    ∀ (xs : List α) (n m : Nat) (a : α), m ≠ n → nth? (setNth xs n a) m = nth? xs m
  | [], _, _, _, _ => rfl
  | _ :: _, 0, 0, _, h => absurd rfl h
  | _ :: _, 0, _ + 1, _, _ => rfl
  | _ :: _, _ + 1, 0, _, _ => rfl
  | _ :: xs, n + 1, m + 1, a, h => nth?_setNth_ne xs n m a (fun e => h (congrArg Nat.succ e))

/-- Writing a cell of an array leaves the array at its address, with that cell written. -/
theorem nth?_setCell_array {μ : Store} {l k : Nat} {cs : Cells} {c : Option Term}
    (hl : nth? μ l = some (.array cs)) :
    nth? (setCell μ l k c) l = some (.array (setNth cs k c)) := by
  simp only [setCell, hl]
  exact nth?_setNth_eq μ l _ (nth?_lt _ _ _ hl)

/-- And leaves every other object as it was. -/
theorem nth?_setCell_ne {μ : Store} {l k p : Nat} {c : Option Term} (hp : p ≠ l) :
    nth? (setCell μ l k c) p = nth? μ p := by
  unfold setCell
  split
  · exact nth?_setNth_ne μ l p _ hp
  · rfl

/-- A value that is stored as it is stays one when an array's cell is written. -/
theorem Shared.setCell {μ : Store} {x : Term} {l k : Nat} {cs : Cells} {c : Option Term}
    (h : Shared μ x) (hl : nth? μ l = some (.array cs)) : Shared (setCell μ l k c) x := by
  cases h with
  | lit => exact .lit
  | lam => exact .lam
  | fixfn => exact .fixfn
  | roll => exact .roll
  | pack => exact .pack
  | @arr s cs' hs =>
    by_cases hsl : s = l
    · subst hsl; exact .arr (nth?_setCell_array hl)
    · exact .arr (by rw [nth?_setCell_ne hsl]; exact hs)

/-- And when an object is added to the store. -/
theorem Shared.append {μ : Store} {x : Term} (h : Shared μ x) (o : Obj) : Shared (μ ++ [o]) x := by
  cases h with
  | lit => exact .lit
  | lam => exact .lam
  | fixfn => exact .fixfn
  | roll => exact .roll
  | pack => exact .pack
  | arr hs => exact .arr (nth?_append_left _ _ _ _ hs)

theorem int64_ofNat_toInt {j : Nat} (h : j < 2 ^ 63) :
    0 ≤ (Int64.ofNat j).toInt ∧ (Int64.ofNat j).toInt.toNat = j := by
  rw [Int64.toInt_ofNat_of_lt h]
  exact ⟨Int.natCast_nonneg j, Int.toNat_natCast j⟩

theorem int64_ofNat_inj {j n : Nat} (hj : j < 2 ^ 63) (hn : n < 2 ^ 63)
    (h : Int64.ofNat j = Int64.ofNat n) : j = n := by
  have := congrArg Int64.toInt h
  rw [Int64.toInt_ofNat_of_lt hj, Int64.toInt_ofNat_of_lt hn] at this
  exact Int.ofNat.inj this

/-!
## `repeat`

    arepeat x i r = if (i == length(r)) then r else do { r[i] <- x; return arepeat(x, i+1L, r) }
    repeat x n = arepeat(x, 0L, newArray(n))
-/

/-- The body of `arepeat`, as the exporter writes it: variable 0 is the
record of its arguments `(x, i, r)`, variable 1 the function itself. -/
def arepeatBody : Term :=
  .ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f1") (.alen (.proj (.var 0) ".f2")))
    (.proj (.var 0) ".f2")
    (.let_ (.aset .checked (.proj (.var 0) ".f2") (.proj (.var 0) ".f1") (.proj (.var 0) ".f0"))
      (.app (.var 2)
        (.argCons ".f0" (.proj (.var 1) ".f0")
          (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.var 1) ".f1") (.lit (.long 1)))
            (.argCons ".f2" (.proj (.var 1) ".f2") .recNil)))))

def arepeat : Term := .fixfn arepeatBody

/-- `repeat`: variable 0 is the record of its arguments `(x, n)`. -/
def repeatFn : Term :=
  .fixfn (.app arepeat
    (.argCons ".f0" (.proj (.var 0) ".f0")
      (.argCons ".f1" (.lit (.long 0))
        (.argCons ".f2" (.anew (.proj (.var 0) ".f1")) .recNil))))

/-- What the next call of `arepeat` is given. -/
def arepeatNext (a : Nat) : Term :=
  .app arepeat
    (.argCons ".f0" (.proj (.loc a) ".f0")
      (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.loc a) ".f1") (.lit (.long 1)))
        (.argCons ".f2" (.proj (.loc a) ".f2") .recNil)))

theorem arepeat_unfold (a : Nat) :
    arepeatBody.subst (instTm2 (.loc a) (.fixfn arepeatBody)) =
      .ite (.op2 (.cmp .eq .long) (.proj (.loc a) ".f1") (.alen (.proj (.loc a) ".f2")))
        (.proj (.loc a) ".f2")
        (.let_ (.aset .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f1") (.proj (.loc a) ".f0"))
          ((arepeatNext a).rename Nat.succ)) := rfl

theorem arepeatNext_subst0 (a : Nat) (v : Term) :
    ((arepeatNext a).rename Nat.succ).subst0 v = arepeatNext a := rfl

theorem idx_f0 : idx? [".f0", ".f1", ".f2"] ".f0" = some 0 := by simp [idx?]
theorem idx_f1 : idx? [".f0", ".f1", ".f2"] ".f1" = some 1 := by simp [idx?]
theorem idx_f2 : idx? [".f0", ".f1", ".f2"] ".f2" = some 2 := by simp [idx?]

/-- The record of arguments `(x, i, r)` that a call of `arepeat` is given. -/
def arepeatArgs (x : Term) (j l : Nat) : Obj :=
  .record [".f0", ".f1", ".f2"] [some x, some (.lit (.long (Int64.ofNat j))), some (.loc l)]

/-- From one call of `arepeat` to the next: the arguments are read and put in
a new record, with the index one more. Nothing else in the store changes. -/
theorem arepeatNext_steps {μ : Store} {a l j : Nat} {x : Term} (hx : Value x)
    (ha : nth? μ a = some (arepeatArgs x j l)) :
    ∃ μ' a', Steps μ (arepeatNext a) μ' (.app arepeat (.loc a')) ∧
      nth? μ' a' = some (arepeatArgs x (j + 1) l) ∧
      (∀ p o, nth? μ p = some o → nth? μ' p = some o) ∧ (∀ v, Shared μ v → Shared μ' v) := by
  refine ⟨?s, ?a', ?run, ?args, ?keep, ?share⟩
  case run =>
    unfold arepeatNext
    apply Steps.step (.appR .fixfn (.argConsL (.projRead ha idx_f0 rfl)))
    apply Steps.step (.appR .fixfn (.argConsR hx (.argConsL (.op2L (.projRead ha idx_f1 rfl)))))
    apply Steps.step (.appR .fixfn (.argConsR hx (.argConsL
      (.op2Eval (c' := .long (Int64.ofNat (j + 1))) (by
        simp [Op2.eval, Arith.sint, Arith.int, Int64.ofNat_add])))))
    apply Steps.step (.appR .fixfn (.argConsR hx (.argConsR .lit
      (.argConsL (.projRead ha idx_f2 rfl)))))
    apply Steps.step (.appR .fixfn (.argConsR hx (.argConsR .lit (.argConsR .loc .mkRecNil))))
    apply Steps.step (.appR .fixfn (.argConsR hx (.argConsR .lit
      (.mkArgCons .loc (nth?_append_length _ _)))))
    apply Steps.step (.appR .fixfn (.argConsR hx (.mkArgCons .lit (nth?_append_length _ _))))
    apply Steps.step (.appR .fixfn (.mkArgCons hx (nth?_append_length _ _)))
    exact .refl
  case args => exact nth?_append_length _ _
  case keep =>
    intro p o h
    exact nth?_append_left _ _ _ _ (nth?_append_left _ _ _ _ (nth?_append_left _ _ _ _
      (nth?_append_left _ _ _ _ h)))
  case share =>
    intro v h
    exact (((h.append _).append _).append _).append _

/--
`arepeat(x, j, r)` runs to `r`, with every cell of `r` written, when the cells
below `j` are written already and `x` is a value that is stored as it is (a
constant, a function or an array).
-/
theorem arepeat_fills {x : Term} (hx : Value x) :
    ∀ (k j : Nat) (μ : Store) (a l : Nat) (cs : Cells),
      nth? μ a = some (arepeatArgs x j l) → nth? μ l = some (.array cs) →
      j + k = cs.length → cs.length < 2 ^ 63 → Shared μ x →
      (∀ m, m < j → ∃ v, nth? cs m = some (some v)) →
      ∃ μ' cs', Steps μ (.app arepeat (.loc a)) μ' (.loc l) ∧ nth? μ' l = some (.array cs') ∧
        cs'.length = cs.length ∧ ∀ m, m < cs'.length → ∃ v, nth? cs' m = some (some v)
  | 0, j, μ, a, l, cs, ha, hl, hjk, _, _, hw => by
    have hj : j = cs.length := by omega
    subst hj
    refine ⟨μ, cs, ?_, hl, rfl, fun m hm => hw m hm⟩
    apply Steps.step (.betaFix .loc)
    rw [arepeat_unfold]
    apply Steps.step (.ite (.op2L (.projRead ha idx_f1 rfl)))
    apply Steps.step (.ite (.op2R .lit (.alen (.projRead ha idx_f2 rfl))))
    apply Steps.step (.ite (.op2R .lit (.length hl)))
    apply Steps.step (.ite (.op2Eval (c' := .bool true) (by simp [Op2.eval, Cmp.app])))
    apply Steps.step .iteTrue
    exact .step (.projRead ha idx_f2 rfl) .refl
  | k + 1, j, μ, a, l, cs, ha, hl, hjk, hlt, hsh, hw => by
    have hjlt : j < cs.length := by omega
    have hj63 : j < 2 ^ 63 := by omega
    obtain ⟨hj0, hjn⟩ := int64_ofNat_toInt hj63
    obtain ⟨d, hd⟩ := nth?_of_lt cs j hjlt
    have hal : a ≠ l := by
      intro h; subst h; rw [ha] at hl; cases hl
    have hne : (Int64.ofNat j == Int64.ofNat cs.length) = false := by
      rw [beq_eq_false_iff_ne]
      intro h
      have := int64_ofNat_inj hj63 hlt h
      omega
    -- the store once `r[j] <- x` is done
    have ha1 : nth? (setCell μ l j (some x)) a = some (arepeatArgs x j l) := by
      rw [nth?_setCell_ne hal]; exact ha
    have hl1 : nth? (setCell μ l j (some x)) l = some (.array (setNth cs j (some x))) :=
      nth?_setCell_array hl
    obtain ⟨μ2, a2, hnext, ha2, hkeep, hshare⟩ := arepeatNext_steps hx ha1
    have hw' : ∀ m, m < j + 1 → ∃ v, nth? (setNth cs j (some x)) m = some (some v) := by
      intro m hm
      by_cases hmj : m = j
      · subst hmj; exact ⟨x, nth?_setNth_eq cs m _ hjlt⟩
      · rw [nth?_setNth_ne cs j m _ hmj]; exact hw m (by omega)
    obtain ⟨μ', cs', hrest, hl', hlen, hall⟩ :=
      arepeat_fills hx k (j + 1) μ2 a2 l (setNth cs j (some x)) ha2 (hkeep _ _ hl1)
        (by rw [length_setNth]; omega) (by rw [length_setNth]; exact hlt)
        (hshare _ (hsh.setCell hl)) hw'
    refine ⟨μ', cs', ?_, hl', by rw [hlen, length_setNth], hall⟩
    apply Steps.step (.betaFix .loc)
    rw [arepeat_unfold]
    apply Steps.step (.ite (.op2L (.projRead ha idx_f1 rfl)))
    apply Steps.step (.ite (.op2R .lit (.alen (.projRead ha idx_f2 rfl))))
    apply Steps.step (.ite (.op2R .lit (.length hl)))
    apply Steps.step (.ite (.op2Eval (c' := .bool false) (by simp [Op2.eval, Cmp.app, hne])))
    apply Steps.step .iteFalse
    apply Steps.step (.let_ (.asetA (.projRead ha idx_f2 rfl)))
    apply Steps.step (.let_ (.asetI .loc (.projRead ha idx_f1 rfl)))
    apply Steps.step (.let_ (.asetV .loc .lit (.projRead ha idx_f0 rfl)))
    apply Steps.step (.let_ (.write hx hl hj0 (by rw [hjn]; exact hd) (.shared hsh .nil)))
    rw [hjn]
    apply Steps.step (.letV .lit)
    rw [arepeatNext_subst0]
    exact hnext.trans hrest

theorem repeat_unfold (b : Nat) :
    (Term.app arepeat
      (.argCons ".f0" (.proj (.var 0) ".f0")
        (.argCons ".f1" (.lit (.long 0))
          (.argCons ".f2" (.anew (.proj (.var 0) ".f1")) .recNil)))).subst
        (instTm2 (.loc b) repeatFn) =
      .app arepeat
        (.argCons ".f0" (.proj (.loc b) ".f0")
          (.argCons ".f1" (.lit (.long 0))
            (.argCons ".f2" (.anew (.proj (.loc b) ".f1")) .recNil))) := rfl

/--
`repeat(x, n)`, for `n` that is not negative and `x` a value that is stored
as it is, runs to a new array of `n` cells with every one of them written.
-/
theorem repeat_fills {x : Term} (hx : Value x) {μ : Store} {b : Nat} {n : Int64}
    (hb : nth? μ b = some (.record [".f0", ".f1"] [some x, some (.lit (.long n))]))
    (hn : 0 ≤ n.toInt) (hsh : Shared μ x) :
    ∃ μ' l cs, Steps μ (.app repeatFn (.loc b)) μ' (.loc l) ∧ nth? μ' l = some (.array cs) ∧
      cs.length = n.toInt.toNat ∧ ∀ m, m < cs.length → ∃ v, nth? cs m = some (some v) := by
  have i0 : idx? [".f0", ".f1"] ".f0" = some 0 := by simp [idx?]
  have i1 : idx? [".f0", ".f1"] ".f1" = some 1 := by simp [idx?]
  have hN : n.toInt.toNat < 2 ^ 63 := by
    have := Int64.toInt_lt n
    omega
  -- the store when `arepeat` is called: the new array, and the records of the arguments
  let μ3 : Store := (((μ ++ [Obj.array (List.replicate n.toInt.toNat none)]) ++ [Obj.record [] []]) ++
      [Obj.record [".f2"] [some (.loc μ.length)]]) ++
      [Obj.record [".f1", ".f2"] [some (.lit (.long 0)), some (.loc μ.length)]]
  have hargs : nth? (μ3 ++ [arepeatArgs x 0 μ.length]) μ3.length =
      some (arepeatArgs x 0 μ.length) := nth?_append_length _ _
  have harr : nth? (μ3 ++ [arepeatArgs x 0 μ.length]) μ.length =
      some (Obj.array (List.replicate n.toInt.toNat none)) :=
    nth?_append_left _ _ _ _ (nth?_append_left _ _ _ _ (nth?_append_left _ _ _ _
      (nth?_append_left _ _ _ _ (nth?_append_length μ _))))
  obtain ⟨μ', cs', hrun, hl', hlen, hall⟩ :=
    arepeat_fills hx n.toInt.toNat 0 _ _ μ.length (List.replicate n.toInt.toNat none) hargs harr
      (by simp) (by simpa using hN)
      (((((hsh.append _).append _).append _).append _).append _)
      (fun m hm => absurd hm (Nat.not_lt_zero m))
  refine ⟨μ', μ.length, cs', ?_, hl', by simpa using hlen, hall⟩
  apply Steps.step (.betaFix .loc)
  show Steps μ ((Term.app arepeat _).subst (instTm2 (.loc b) repeatFn)) _ _
  rw [repeat_unfold]
  apply Steps.step (.appR .fixfn (.argConsL (.projRead hb i0 rfl)))
  apply Steps.step (.appR .fixfn (.argConsR hx (.argConsR .lit
    (.argConsL (.anew (.projRead hb i1 rfl))))))
  apply Steps.step (.appR .fixfn (.argConsR hx (.argConsR .lit (.argConsL (.newArray hn)))))
  apply Steps.step (.appR .fixfn (.argConsR hx (.argConsR .lit (.argConsR .loc .mkRecNil))))
  apply Steps.step (.appR .fixfn (.argConsR hx (.argConsR .lit
    (.mkArgCons .loc (nth?_append_length _ _)))))
  apply Steps.step (.appR .fixfn (.argConsR hx (.mkArgCons .lit (nth?_append_length _ _))))
  apply Steps.step (.appR .fixfn (.mkArgCons hx (nth?_append_length _ _)))
  exact hrun

/--
So no run of `repeat(x, n)` reads a cell that has not been written, or fails
in any other way: wherever a run of it has got to, it is not about to fail.
-/
theorem repeat_never_fails {x : Term} (hx : Value x) {μ μ' : Store} {b : Nat} {n : Int64}
    {e : Term} {q : FaultKind}
    (hb : nth? μ b = some (.record [".f0", ".f1"] [some x, some (.lit (.long n))]))
    (hn : 0 ≤ n.toInt) (hsh : Shared μ x) (h : Steps μ (.app repeatFn (.loc b)) μ' e) :
    ¬ Fault q μ' e := by
  obtain ⟨_, _, _, hrun, _⟩ := repeat_fills hx hb hn hsh
  exact hrun.never_fails .loc h

end HobbesCore
