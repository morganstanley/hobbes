/-
A new bit vector: `newBitvec(n)`.

    bvInit bs i x = if (i == length(bs)) then () else do{bs[i] <- x; bvInit(bs, i+1, x);}
    newBitvec n = do {
      t  = n % 8;
      r  = newArray(if (n < 0L) then n else (1 + ((n / 8) + (if (t > 0L) then 1 else 0))));
      r[0] <- tl2b(t);
      bvInit(r, 1L, 0X00);
      return (convert(r) :: bitvec)
    }

A bit vector is an array of bytes: the first holds how many bits of the last
byte are used, and the rest hold the bits. For an `n` that is not negative the
array has at least the one byte, which is written first, and `bvInit` writes
the rest. (A negative `n` is passed to `newArray` as it is, which refuses it.)
-/
import HobbesCore.FillFlatten

namespace HobbesCore

def remLIFn : Term :=
  .fixfn (.op2 (.arith .rem .long) (.proj (.var 0) ".f0") (.op1 (.conv .i2l) (.proj (.var 0) ".f1")))

@[unfolds] theorem remLIFn_subst (σ : Nat → Term) : remLIFn.subst σ = remLIFn := rfl

@[unfolds] theorem remLIFn_rename (ξ : Nat → Nat) : remLIFn.rename ξ = remLIFn := rfl

theorem remLIFn_call {μ : Store} {a : Nat} : Step μ (.app remLIFn (.loc a)) μ
  (.op2 (.arith .rem .long) (.proj (.loc a) ".f0") (.op1 (.conv .i2l) (.proj (.loc a) ".f1"))) :=
  Step.betaFix .loc

def addILFn : Term :=
  .fixfn (.op2 (.arith .add .long) (.op1 (.conv .i2l) (.proj (.var 0) ".f0")) (.proj (.var 0) ".f1"))

@[unfolds] theorem addILFn_subst (σ : Nat → Term) : addILFn.subst σ = addILFn := rfl

@[unfolds] theorem addILFn_rename (ξ : Nat → Nat) : addILFn.rename ξ = addILFn := rfl

theorem addILFn_call {μ : Store} {a : Nat} : Step μ (.app addILFn (.loc a)) μ
  (.op2 (.arith .add .long) (.op1 (.conv .i2l) (.proj (.loc a) ".f0")) (.proj (.loc a) ".f1")) :=
  Step.betaFix .loc

def divLIFn : Term :=
  .fixfn (.op2 (.arith .div .long) (.proj (.var 0) ".f0") (.op1 (.conv .i2l) (.proj (.var 0) ".f1")))

@[unfolds] theorem divLIFn_subst (σ : Nat → Term) : divLIFn.subst σ = divLIFn := rfl

@[unfolds] theorem divLIFn_rename (ξ : Nat → Nat) : divLIFn.rename ξ = divLIFn := rfl

theorem divLIFn_call {μ : Store} {a : Nat} : Step μ (.app divLIFn (.loc a)) μ
  (.op2 (.arith .div .long) (.proj (.loc a) ".f0") (.op1 (.conv .i2l) (.proj (.loc a) ".f1"))) :=
  Step.betaFix .loc

def bvInitFn : Term :=
  .fixfn (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f1") (.alen (.proj (.var 0) ".f0")))
    (.lit .unit)
    (.let_ (.aset .checked (.proj (.var 0) ".f0") (.proj (.var 0) ".f1") (.proj (.var 0) ".f2"))
      (.let_ (.app (.var 2)
          (.argCons ".f0" (.proj (.var 1) ".f0")
            (.argCons ".f1" (.app addLI
                (.argCons ".f0" (.proj (.var 1) ".f1")
                  (.argCons ".f1" (.lit (.int 1))
                    .recNil)))
              (.argCons ".f2" (.proj (.var 1) ".f2")
                .recNil))))
        (.lit .unit))))

@[unfolds] theorem bvInitFn_subst (σ : Nat → Term) : bvInitFn.subst σ = bvInitFn := rfl

@[unfolds] theorem bvInitFn_rename (ξ : Nat → Nat) : bvInitFn.rename ξ = bvInitFn := rfl

theorem bvInitFn_call {μ : Store} {a : Nat} : Step μ (.app bvInitFn (.loc a)) μ
  (.ite (.op2 (.cmp .eq .long) (.proj (.loc a) ".f1") (.alen (.proj (.loc a) ".f0")))
    (.lit .unit)
    (.let_ (.aset .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f1") (.proj (.loc a) ".f2"))
      (.let_ (.app bvInitFn
          (.argCons ".f0" (.proj (.loc a) ".f0")
            (.argCons ".f1" (.app addLI
                (.argCons ".f0" (.proj (.loc a) ".f1")
                  (.argCons ".f1" (.lit (.int 1))
                    .recNil)))
              (.argCons ".f2" (.proj (.loc a) ".f2")
                .recNil))))
        (.lit .unit)))) :=
  Step.betaFix .loc

def newBitvecFn : Term :=
  .fixfn (.let_ (.app remLIFn
      (.argCons ".f0" (.proj (.var 0) ".f0")
        (.argCons ".f1" (.lit (.int 8))
          .recNil)))
    (.let_ (.anew (.ite (.op2 (.cmp .lt .long) (.proj (.var 1) ".f0") (.lit (.long 0)))
          (.proj (.var 1) ".f0")
          (.app addILFn
            (.argCons ".f0" (.lit (.int 1))
              (.argCons ".f1" (.app addLI
                  (.argCons ".f0" (.app divLIFn
                      (.argCons ".f0" (.proj (.var 1) ".f0")
                        (.argCons ".f1" (.lit (.int 8))
                          .recNil)))
                    (.argCons ".f1" (.ite (.op2 (.cmp .gt .long) (.var 0) (.lit (.long 0)))
                        (.lit (.int 1))
                        (.lit (.int 0)))
                      .recNil)))
                .recNil)))))
      (.let_ (.aset .checked (.var 0) (.op1 (.conv .i2l) (.lit (.int 0))) (.op1 (.conv .tl2b) (.var 1)))
        (.let_ (.app bvInitFn
            (.argCons ".f0" (.var 1)
              (.argCons ".f1" (.lit (.long 1))
                (.argCons ".f2" (.lit (.byte 0))
                  .recNil))))
          (.var 2)))))

@[unfolds] theorem newBitvecFn_subst (σ : Nat → Term) : newBitvecFn.subst σ = newBitvecFn := rfl

@[unfolds] theorem newBitvecFn_rename (ξ : Nat → Nat) : newBitvecFn.rename ξ = newBitvecFn := rfl

theorem newBitvecFn_call {μ : Store} {a : Nat} : Step μ (.app newBitvecFn (.loc a)) μ
  (.let_ (.app remLIFn
      (.argCons ".f0" (.proj (.loc a) ".f0")
        (.argCons ".f1" (.lit (.int 8))
          .recNil)))
    (.let_ (.anew (.ite (.op2 (.cmp .lt .long) (.proj (.loc a) ".f0") (.lit (.long 0)))
          (.proj (.loc a) ".f0")
          (.app addILFn
            (.argCons ".f0" (.lit (.int 1))
              (.argCons ".f1" (.app addLI
                  (.argCons ".f0" (.app divLIFn
                      (.argCons ".f0" (.proj (.loc a) ".f0")
                        (.argCons ".f1" (.lit (.int 8))
                          .recNil)))
                    (.argCons ".f1" (.ite (.op2 (.cmp .gt .long) (.var 0) (.lit (.long 0)))
                        (.lit (.int 1))
                        (.lit (.int 0)))
                      .recNil)))
                .recNil)))))
      (.let_ (.aset .checked (.var 0) (.op1 (.conv .i2l) (.lit (.int 0))) (.op1 (.conv .tl2b) (.var 1)))
        (.let_ (.app bvInitFn
            (.argCons ".f0" (.var 1)
              (.argCons ".f1" (.lit (.long 1))
                (.argCons ".f2" (.lit (.byte 0))
                  .recNil))))
          (.var 2))))) :=
  Step.betaFix .loc


theorem step_rem8 {μ : Store} {n : Int64} :
    Step μ (.op2 (.arith .rem .long) (.lit (.long n)) (.lit (.long (Int32.toInt64 8)))) μ
      (.lit (.long (n % Int32.toInt64 8))) :=
  Step.op2Eval (by simp [Op2.eval, Arith.sint])

theorem step_div8 {μ : Store} {n : Int64} :
    Step μ (.op2 (.arith .div .long) (.lit (.long n)) (.lit (.long (Int32.toInt64 8)))) μ
      (.lit (.long (n / Int32.toInt64 8))) :=
  Step.op2Eval (by simp [Op2.eval, Arith.sint])

macro_rules | `(tactic| step1) => `(tactic| first
  | exact step_rem8 | exact step_div8)

set_option maxHeartbeats 2000000 in
/--
`bvInit(r, i, x)` runs to the end with every cell of `r` written, when the
cells below `i` are written already and nothing has been written to the rest.
-/
theorem bvInit_fills {R : Term → Prop} {r : Nat} {x : UInt8} :
    ∀ (k i : Nat) (μ : Store) (a : Nat) (cs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2"]
        [some (.loc r), some (.lit (.long (Int64.ofNat i))), some (.lit (.byte x))]) →
      nth? μ r = some (.array cs) → i + k = cs.length → cs.length < 2 ^ 63 → FilledTo i cs →
      Reaches μ (.app bvInitFn (.loc a)) (fun μ' e' => e' = .lit .unit ∧
        ∃ cs', nth? μ' r = some (.array cs') ∧ Written cs' ∧ (∀ M, SoundM R M μ → SoundM R M μ'))
  | 0, i, μ, a, cs, ha, hr, hik, hlt, hf => by
    have hi : i = cs.length := by omega
    subst hi
    apply Reaches.step bvInitFn_call
    adv
    exact Reaches.done ⟨rfl, cs, hr, hf.written, fun _ h => h⟩
  | k + 1, i, μ, a, cs, ha, hr, hik, hlt, hf => by
    have hi63 : i < 2 ^ 63 := by omega
    obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
    have hne : ¬ Int64.ofNat i = Int64.ofNat cs.length := by
      intro h
      have := int64_ofNat_inj hi63 hlt h
      omega
    have hblank : nth? cs i = some none := hf.2 i (Nat.le_refl _) (by omega)
    rw [← hin] at hblank
    have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
    apply Reaches.step bvInitFn_call
    adv
    advcall
    adv
    refine Reaches.let_ (bvInit_fills (R := R) (r := r) (x := x) k (i + 1) _ _
      (setNth cs (Int64.ofNat i).toInt.toNat (some (.lit (.byte x)))) ?_ ?_ ?_ ?_ ?_) ?_
    · rw [int64_ofNat_succ]; sto
    · sto
    · rw [length_setNth]; omega
    · rw [length_setNth]; exact hlt
    · rw [hin]; exact hf.set (by omega) _
    · intro μ' e' hq
      obtain ⟨rfl, cs', hr', hw, hs⟩ := hq
      adv
      exact Reaches.done ⟨rfl, cs', hr', hw, fun M h => hs M (by snd)⟩

/-- `bvInit_fills`, for an index that is written some other way. -/
theorem bvInit_from {R : Term → Prop} {r : Nat} {x : UInt8} {i : Nat} {iv : Int64}
    (hi : iv = Int64.ofNat i)
    (k : Nat) (μ : Store) (a : Nat) (cs : Cells)
    (ha : nth? μ a = some (.record [".f0", ".f1", ".f2"]
      [some (.loc r), some (.lit (.long iv)), some (.lit (.byte x))]))
    (hr : nth? μ r = some (.array cs)) (hik : i + k = cs.length) (hlt : cs.length < 2 ^ 63)
    (hf : FilledTo i cs) :
    Reaches μ (.app bvInitFn (.loc a)) (fun μ' e' => e' = .lit .unit ∧
      ∃ cs', nth? μ' r = some (.array cs') ∧ Written cs' ∧ (∀ M, SoundM R M μ → SoundM R M μ')) := by
  subst hi
  exact bvInit_fills k i μ a cs ha hr hik hlt hf

/-- The end of `newBitvec`: the first byte is written, `bvInit` writes the rest. -/
theorem newBitvec_init {R : Term → Prop} {μ : Store} {a r : Nat} {cs : Cells}
    (hr : nth? μ r = some (.array cs))
    (ha : nth? μ a = some (.record [".f0", ".f1", ".f2"]
      [some (.loc r), some (.lit (.long 1)), some (.lit (.byte 0))]))
    (hlen : 1 ≤ cs.length) (hlt : cs.length < 2 ^ 63) (hf : FilledTo 1 cs) :
    Reaches μ (.let_ (.app bvInitFn (.loc a)) (.loc r)) (fun μ' e' => ∃ r' cs, e' = .loc r' ∧
      nth? μ' r' = some (.array cs) ∧ Written cs ∧
        (∀ M, SoundM R (Marked M r) μ → SoundM R M μ')) := by
  refine Reaches.let_ (bvInit_from (R := R) (x := 0) (i := 1) (iv := 1) (by decide) (cs.length - 1) μ a cs
    ha hr (by omega) hlt hf) ?_
  intro μ' e' hq
  obtain ⟨rfl, cs', hr', hw', hs⟩ := hq
  adv
  exact Reaches.done ⟨_, cs', rfl, hr', hw', fun M h => (hs _ h).done hr' hw'⟩

theorem bmod_small (x : Int) (h1 : -(2:Int)^63 ≤ x) (h2 : x < 2^63) : x.bmod (2^64) = x := by
  apply Int.bmod_eq_of_le <;> omega

/-- The number of bytes of a bit vector of `n` bits, for `n` not negative: at least one. -/
theorem bvsize (n : Int64) (c : Int32) (h : 0 ≤ n.toInt) (hc : c = 0 ∨ c = 1) :
    0 ≤ (Int32.toInt64 1 + (n / Int32.toInt64 8 + Int32.toInt64 c)).toInt ∧
    1 ≤ (Int32.toInt64 1 + (n / Int32.toInt64 8 + Int32.toInt64 c)).toInt.toNat ∧
    (Int32.toInt64 1 + (n / Int32.toInt64 8 + Int32.toInt64 c)).toInt.toNat < 2 ^ 63 := by
  have hb := Int64.toInt_lt n
  have h8 : (Int32.toInt64 8).toInt = 8 := by decide
  have h1 : (Int32.toInt64 1).toInt = 1 := by decide
  have hc' : (Int32.toInt64 c).toInt = 0 ∨ (Int32.toInt64 c).toInt = 1 := by
    rcases hc with rfl | rfl
    · exact .inl (by decide)
    · exact .inr (by decide)
  have hd : (n / Int32.toInt64 8).toInt = n.toInt / 8 := by
    rw [Int64.toInt_div, h8, Int.tdiv_eq_ediv_of_nonneg h, bmod_small] <;> omega
  have ha : (n / Int32.toInt64 8 + Int32.toInt64 c).toInt = n.toInt / 8 + (Int32.toInt64 c).toInt := by
    rw [Int64.toInt_add, hd, bmod_small] <;> omega
  have hm : (Int32.toInt64 1 + (n / Int32.toInt64 8 + Int32.toInt64 c)).toInt =
      1 + (n.toInt / 8 + (Int32.toInt64 c).toInt) := by
    rw [Int64.toInt_add, ha, h1, bmod_small] <;> omega
  rw [hm]
  omega

set_option hygiene false in
/-- The rest of `newBitvec` once its size, `m` bytes, is known. -/
macro "bvtail " m:term : tactic => `(tactic| (
  have hF := FilledTo.new $m
  have hbl : nth? (List.replicate $m (none : Option Term)) (Int32.toInt64 0).toInt.toNat = some none := by
    rw [hz]; exact hF.2 0 (Nat.le_refl _) (by rw [List.length_replicate]; omega)
  adv
  advcall
  adv
  advcall
  adv
  -- (the size and the index are numbers the proof has no need to compute)
  rw [hz]
  generalize $m = mm at *
  refine (newBitvec_init (R := R) (cs := setNth (List.replicate mm none) 0
    (some (.lit (.byte (n % Int32.toInt64 8).toInt8.toUInt8)))) ?_ ?_ ?_ ?_ ?_).imp ?_
  · repeat apply nth?_append_left
    apply nth?_setCell_array
    exact nth?_append_length _ _
  · exact nth?_append_length _ _
  · rw [length_setNth, List.length_replicate]; omega
  · rw [length_setNth, List.length_replicate]; omega
  · exact hF.set (by rw [List.length_replicate]; omega) _
  · intro μ' e' hq
    obtain ⟨r', cs', h1, h2, h3, h4⟩ := hq
    exact ⟨r', cs', h1, h2, h3, fun M hμ => h4 M (by snd)⟩))

/-- The call of `newBitvec`, of any value. -/
theorem newBitvecFn_callv {μ : Store} {v : Term} (hv : Value v) [Closed v] :
    Step μ (.app newBitvecFn v) μ
  (.let_ (.app remLIFn
      (.argCons ".f0" (.proj v ".f0")
        (.argCons ".f1" (.lit (.int 8))
          .recNil)))
    (.let_ (.anew (.ite (.op2 (.cmp .lt .long) (.proj v ".f0") (.lit (.long 0)))
          (.proj v ".f0")
          (.app addILFn
            (.argCons ".f0" (.lit (.int 1))
              (.argCons ".f1" (.app addLI
                  (.argCons ".f0" (.app divLIFn
                      (.argCons ".f0" (.proj v ".f0")
                        (.argCons ".f1" (.lit (.int 8))
                          .recNil)))
                    (.argCons ".f1" (.ite (.op2 (.cmp .gt .long) (.var 0) (.lit (.long 0)))
                        (.lit (.int 1))
                        (.lit (.int 0)))
                      .recNil)))
                .recNil)))))
      (.let_ (.aset .checked (.var 0) (.op1 (.conv .i2l) (.lit (.int 0))) (.op1 (.conv .tl2b) (.var 1)))
        (.let_ (.app bvInitFn
            (.argCons ".f0" (.var 1)
              (.argCons ".f1" (.lit (.long 1))
                (.argCons ".f2" (.lit (.byte 0))
                  .recNil))))
          (.var 2))))) := by
  have h : Step μ (.app newBitvecFn v) μ _ := Step.betaFix hv
  simp only [unfolds] at h
  exact h

set_option maxHeartbeats 1000000 in
/--
`newBitvec(n)`, where it is well typed, for an `n` that is not negative, runs
to a new array with every cell written, and leaves everything else in the
store written. The argument is any value that is the record of `n`.
-/
theorem newBitvec_fills {R : Term → Prop} {μ : Store} {v : Term} {b j k0 : Nat}
    {ls : List String} {cs0 : Cells} {n : Int64} (hv : Value v) [Closed v]
    (hr : RecRef v b j) (hb : nth? μ b = some (.record ls cs0))
    (hi0 : idx? (viewLabels ls j) ".f0" = some k0)
    (hc0 : nth? cs0 (k0 + j) = some (some (.lit (.long n)))) (hn : 0 ≤ n.toInt) :
    Reaches μ (.app newBitvecFn v) (fun μ' e' => ∃ r cs, e' = .loc r ∧
      nth? μ' r = some (.array cs) ∧ Written cs ∧ (∀ M, SoundM R M μ → SoundM R M μ')) := by
  have hlt : ¬ n < 0 := by
    rw [Int64.lt_iff_toInt_lt]; simpa using hn
  apply Reaches.step (newBitvecFn_callv hv)
  adv
  advcall
  adv
  advcall
  have hz0 : 0 ≤ (Int32.toInt64 0).toInt := by decide
  have hz : (Int32.toInt64 0).toInt.toNat = 0 := by decide
  by_cases hg : (0 : Int64) < n % 8
  · obtain ⟨hm0, hm1, hm63⟩ := bvsize n 1 hn (.inr rfl)
    bvtail (Int32.toInt64 1 + (n / Int32.toInt64 8 + Int32.toInt64 1)).toInt.toNat
  · obtain ⟨hm0, hm1, hm63⟩ := bvsize n 0 hn (.inl rfl)
    bvtail (Int32.toInt64 1 + (n / Int32.toInt64 8 + Int32.toInt64 0)).toInt.toNat

/-- `newBitvec(n)` for a negative `n` stops: an array has no negative length. -/
theorem newBitvec_negative {μ : Store} {v : Term} {b j k0 : Nat}
    {ls : List String} {cs0 : Cells} {n : Int64} (hv : Value v) [Closed v]
    (hr : RecRef v b j) (hb : nth? μ b = some (.record ls cs0))
    (hi0 : idx? (viewLabels ls j) ".f0" = some k0)
    (hc0 : nth? cs0 (k0 + j) = some (some (.lit (.long n)))) (hn : n.toInt < 0) :
    Reaches μ (.app newBitvecFn v) (fun μ' e' => Fault .error μ' e') := by
  have hlt : n < 0 := by
    rw [Int64.lt_iff_toInt_lt]; simpa using hn
  apply Reaches.step (newBitvecFn_callv hv)
  adv
  advcall
  adv
  exact Reaches.done (.let_ (.newNegative hn))

/-- So no run of `newBitvec(n)`, for such an `n`, is ever about to fail. -/
theorem newBitvec_never_fails {S : Ctx} {T : Ty} {μ μ' : Store} {b : Nat} {n : Int64} {e : Term}
    {q : FaultKind} (hok : StoreOk S μ) (ht : HasType S [] (.app newBitvecFn (.loc b)) T)
    (hb : nth? μ b = some (.record [".f0"] [some (.lit (.long n))])) (hn : 0 ≤ n.toInt)
    (h : Steps μ (.app newBitvecFn (.loc b)) μ' e) : ¬ Fault q μ' e := by
  haveI : Closed (.loc b) := ⟨fun _ => rfl, fun _ => rfl⟩
  obtain ⟨_, _, hrun, _, _, rfl, _⟩ :=
    newBitvec_fills (R := fun _ => False) .loc .loc hb (k0 := 0) rfl rfl hn S T hok ht
  exact hrun.never_fails .loc h

end HobbesCore
