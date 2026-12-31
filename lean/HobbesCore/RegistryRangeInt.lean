/-
`range` at `int` among the functions that fill what they allocate.

    rangeInto lo r i = if (i == length(r)) then r else
      do { r[i] <- lo; return rangeInto(lo+1, r, i+1) }
    range lo hi = if (lo > hi) then [] else
      let n = convert(hi - lo) + 1 in if (n > 0L) then rangeInto(lo, newArray(n), 0L) else []

`HobbesCore/FillLoops.lean` has the term for `long` (`rangeFn`). At `int` the
compiler writes `lo > hi`, `hi - lo` and `lo + 1` with the operations of
`int`, and `convert(hi - lo)` is the conversion of an `int` to a `long`, so it
is another term (`rangeIFn`). The proof is the same one: the loop stops at the
array's length, so what `lo + 1` and `hi - lo` come to -- they wrap around --
does not matter to it.
-/
import HobbesCore.Registry

namespace HobbesCore

variable {R : Term → Prop} {T : Nat → Prop}

def rangeIntoI : Term :=
  .fixfn (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f2") (.alen (.proj (.var 0) ".f1")))
    (.proj (.var 0) ".f1")
    (.let_ (.aset .checked (.proj (.var 0) ".f1") (.proj (.var 0) ".f2") (.proj (.var 0) ".f0"))
      (.app (.var 2)
        (.argCons ".f0" (.op2 (.arith .add .int) (.proj (.var 1) ".f0") (.lit (.int 1)))
          (.argCons ".f1" (.proj (.var 1) ".f1")
            (.argCons ".f2" (.app addLI
                (.argCons ".f0" (.proj (.var 1) ".f2")
                  (.argCons ".f1" (.lit (.int 1))
                    .recNil)))
              .recNil))))))

@[unfolds] theorem rangeIntoI_subst (σ : Nat → Term) : rangeIntoI.subst σ = rangeIntoI := rfl

@[unfolds] theorem rangeIntoI_rename (ξ : Nat → Nat) : rangeIntoI.rename ξ = rangeIntoI := rfl

theorem rangeIntoI_call {μ : Store} {a : Nat} : Step μ (.app rangeIntoI (.loc a)) μ
  (.ite (.op2 (.cmp .eq .long) (.proj (.loc a) ".f2") (.alen (.proj (.loc a) ".f1")))
    (.proj (.loc a) ".f1")
    (.let_ (.aset .checked (.proj (.loc a) ".f1") (.proj (.loc a) ".f2") (.proj (.loc a) ".f0"))
      (.app rangeIntoI
        (.argCons ".f0" (.op2 (.arith .add .int) (.proj (.loc a) ".f0") (.lit (.int 1)))
          (.argCons ".f1" (.proj (.loc a) ".f1")
            (.argCons ".f2" (.app addLI
                (.argCons ".f0" (.proj (.loc a) ".f2")
                  (.argCons ".f1" (.lit (.int 1))
                    .recNil)))
              .recNil)))))) :=
  Step.betaFix .loc

/-- `range` at `int`, as the compiler writes it. -/
def rangeIFn : Term :=
  .fixfn (.ite (.op2 (.cmp .gt .int) (.proj (.var 0) ".f0") (.proj (.var 0) ".f1"))
    .arrNil
    (.let_ (.app addLI
        (.argCons ".f0" (.op1 (.conv .i2l)
            (.op2 (.arith .sub .int) (.proj (.var 0) ".f1") (.proj (.var 0) ".f0")))
          (.argCons ".f1" (.lit (.int 1))
            .recNil)))
      (.ite (.op2 (.cmp .gt .long) (.var 0) (.lit (.long 0)))
        (.app rangeIntoI
          (.argCons ".f0" (.proj (.var 1) ".f0")
            (.argCons ".f1" (.anew (.var 0))
              (.argCons ".f2" (.lit (.long 0))
                .recNil))))
        .arrNil)))

@[unfolds] theorem rangeIFn_subst (σ : Nat → Term) : rangeIFn.subst σ = rangeIFn := rfl

@[unfolds] theorem rangeIFn_rename (ξ : Nat → Nat) : rangeIFn.rename ξ = rangeIFn := rfl

/-- The call of `range` at `int`, of any value. -/
theorem rangeIFn_callv {μ : Store} {v : Term} (hv : Value v) [Closed v] :
    Step μ (.app rangeIFn v) μ
  (.ite (.op2 (.cmp .gt .int) (.proj v ".f0") (.proj v ".f1"))
    .arrNil
    (.let_ (.app addLI
        (.argCons ".f0" (.op1 (.conv .i2l)
            (.op2 (.arith .sub .int) (.proj v ".f1") (.proj v ".f0")))
          (.argCons ".f1" (.lit (.int 1))
            .recNil)))
      (.ite (.op2 (.cmp .gt .long) (.var 0) (.lit (.long 0)))
        (.app rangeIntoI
          (.argCons ".f0" (.proj v ".f0")
            (.argCons ".f1" (.anew (.var 0))
              (.argCons ".f2" (.lit (.long 0))
                .recNil))))
        .arrNil))) := by
  have h : Step μ (.app rangeIFn v) μ _ := Step.betaFix hv
  simp only [unfolds] at h
  exact h

set_option maxHeartbeats 1000000 in
/--
`rangeInto(lo, r, i)` at `int` runs to `r` with every cell written, when the
cells below `i` are written already and nothing has been written to the rest.
What else is in the store stays written.
-/
theorem rangeIntoI_fills {R : Term → Prop} {r : Nat} :
    ∀ (k i : Nat) (lo : Int32) (μ : Store) (a : Nat) (cs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2"]
        [some (.lit (.int lo)), some (.loc r), some (.lit (.long (Int64.ofNat i)))]) →
      nth? μ r = some (.array cs) → i + k = cs.length → cs.length < 2 ^ 63 → FilledTo i cs →
      Reaches μ (.app rangeIntoI (.loc a)) (fun μ' e' => e' = .loc r ∧
        ∃ cs', nth? μ' r = some (.array cs') ∧ Written cs' ∧ (∀ M, SoundM R M μ → SoundM R M μ'))
  | 0, i, lo, μ, a, cs, ha, hr, hik, hlt, hf => by
    have hi : i = cs.length := by omega
    subst hi
    apply Reaches.step rangeIntoI_call
    adv
    exact Reaches.done ⟨rfl, cs, hr, hf.written, fun _ h => h⟩
  | k + 1, i, lo, μ, a, cs, ha, hr, hik, hlt, hf => by
    have hi63 : i < 2 ^ 63 := by omega
    obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
    have hne : ¬ Int64.ofNat i = Int64.ofNat cs.length := by
      intro h
      have := int64_ofNat_inj hi63 hlt h
      omega
    have hblank : nth? cs i = some none := hf.2 i (Nat.le_refl _) (by omega)
    rw [← hin] at hblank
    have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
    apply Reaches.step rangeIntoI_call
    adv
    advcall
    adv
    refine Reaches.imp (rangeIntoI_fills (R := R) (r := r) k (i + 1) (lo + 1) _ _
      (setNth cs (Int64.ofNat i).toInt.toNat (some (.lit (.int lo)))) ?_ ?_ ?_ ?_ ?_) ?_
    · rw [int64_ofNat_succ]; sto
    · sto
    · rw [length_setNth]; omega
    · rw [length_setNth]; exact hlt
    · rw [hin]; exact hf.set (by omega) _
    · intro μ' e' hq
      obtain ⟨rfl, cs', hr', hw, hs⟩ := hq
      exact ⟨rfl, cs', hr', hw, fun M h => hs M (by snd)⟩

set_option maxHeartbeats 1000000 in
/--
`range(lo, hi)` at `int`, where it is well typed, for any `lo` and `hi`, runs
to a new array with every cell written, and leaves everything else in the
store written. The argument is any value that is the record of the two: a
record, or the tail of a longer one.
-/
theorem rangeI_fills {R : Term → Prop} {μ : Store} {v : Term} {b j k0 k1 : Nat}
    {ls : List String} {cs0 : Cells} {lo hi : Int32} (hv : Value v) [Closed v]
    (hr : RecRef v b j) (hb : nth? μ b = some (.record ls cs0))
    (hi0 : idx? (viewLabels ls j) ".f0" = some k0)
    (hc0 : nth? cs0 (k0 + j) = some (some (.lit (.int lo))))
    (hi1 : idx? (viewLabels ls j) ".f1" = some k1)
    (hc1 : nth? cs0 (k1 + j) = some (some (.lit (.int hi)))) :
    Reaches μ (.app rangeIFn v) (fun μ' e' => ∃ r cs, e' = .loc r ∧
      nth? μ' r = some (.array cs) ∧ Written cs ∧ (∀ M, SoundM R M μ → SoundM R M μ')) := by
  apply Reaches.step (rangeIFn_callv hv)
  by_cases hgt : hi < lo
  · adv
    exact Reaches.done ⟨_, [], rfl, by sto, fun m hm => absurd hm (Nat.not_lt_zero m), fun M hμ => by snd⟩
  · adv
    advcall
    adv
    generalize (hi - lo).toInt64 + Int32.toInt64 1 = n
    by_cases hn : (0 : Int64) < n
    · have hn0 : 0 ≤ n.toInt := by
        rw [Int64.lt_iff_toInt_lt, Int64.toInt_zero] at hn; omega
      have hn63 := Int64.toInt_lt n
      adv
      refine Reaches.imp (rangeIntoI_fills (R := R) (r := ?rr) n.toInt.toNat 0 lo
        _ _ (List.replicate n.toInt.toNat none) ?ga ?gr ?gk ?gl ?gf) ?gq
      case ga => sto
      case gr => sto
      case gk => rw [List.length_replicate]; omega
      case gl => rw [List.length_replicate]; omega
      case gf => exact FilledTo.new _
      case gq =>
        intro μ' e' hq
        obtain ⟨rfl, cs, hr', hw, hs⟩ := hq
        exact ⟨_, cs, rfl, hr', hw, fun M hμ => (hs (Marked M _) (by snd)).done hr' hw⟩
    · adv
      exact Reaches.done ⟨_, [], rfl, by sto, fun m hm => absurd hm (Nat.not_lt_zero m), fun M hμ => by snd⟩

theorem canon_int {S Γ : Ctx} {v : Term} (hv : Value v) (ht : HasType S Γ v (.prim .int)) :
    ∃ n, v = .lit (.int n) := by
  obtain ⟨c, rfl, hc⟩ := canon_prim hv ht
  cases c <;> first | exact ⟨_, rfl⟩ | cases hc

/-- `range` at `int` fills what it allocates. -/
theorem rangeI_FillsOwn : FillsOwn R rangeIFn := by
  intro T μ v S A hμ hfr _ hcl hv hok ht
  have hvt : Closed v := by
    cases ht with
    | app _ ha => exact ha.closedTm
  obtain ⟨X, hok1, ht1⟩ := preservation (rangeIFn_callv hv) hok ht
  cases ht1 with
  | ite hc _ _ =>
    cases hc with
    | op2 hsig h0 h1 =>
      cases hsig
      obtain ⟨b, j, ls, cs0, k0, x0, hr, hb, hi0, hc0, hx0, S0, _, hx0t⟩ := proj_reads hok1 hv h0 hμ
      obtain ⟨b', j', ls', cs0', k1, x1, hr', hb', hi1, hc1, hx1, S1, _, hx1t⟩ :=
        proj_reads hok1 hv h1 hμ
      obtain ⟨rfl, rfl⟩ := hr.same hr'
      rw [hb] at hb'
      cases hb'
      obtain ⟨lo, rfl⟩ := canon_int hx0 hx0t
      obtain ⟨hi, rfl⟩ := canon_int hx1 hx1t
      obtain ⟨μf, ef, hrun, r, cs, rfl, _, _, hsnd⟩ :=
        rangeI_fills (R := R) hv hr hb hi0 hc0 hi1 hc1 S A hok ht
      exact fills_of_run hrun (.inl ⟨.loc, trivial, hsnd T hμ⟩)

end HobbesCore
