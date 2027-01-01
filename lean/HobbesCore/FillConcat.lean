/-
The arrays of an array, one after another: `concat(xss)`.

    copyRange dst i src srcI srcE = if (srcI >= srcE) then () else
      do { dst[i] <- src[srcI]; copyRange(dst, i+1L, src, srcI+1L, srcE); }
    concatInto xss ns i xs j = if (i == length(ns)) then xs else
      do { xsi = xss[i]; n = ns[i];
           copyRange(xs, j, xsi, 0L, n); return concatInto(xss, ns, i+1L, xs, j+n) }
    addArrayLengths m n = if (m < 0L) then m else if (n < 0L) then n else m + n
    concat xs = let ns = map(length, xs) in
      concatInto(xs, ns, 0L, newArray(foldl(addArrayLengths, 0L, ns)), 0L)

Each length is read one time, by `map`, and it is those that the new array is
sized by and that say how much of each array is copied: so the cells the loop
writes are the cells there are. A sum that is not a `long` is made a negative
length, which `newArray` refuses.
-/
import HobbesCore.FillList

namespace HobbesCore

def copyRangeFn : Term :=
  .fixfn (.ite (.op2 (.cmp .gte .long) (.proj (.var 0) ".f3") (.proj (.var 0) ".f4"))
    (.lit .unit)
    (.let_ (.aset .checked (.proj (.var 0) ".f0") (.proj (.var 0) ".f1") (.aidx .checked (.proj (.var 0) ".f2") (.proj (.var 0) ".f3")))
      (.let_ (.app (.var 2)
          (.argCons ".f0" (.proj (.var 1) ".f0")
            (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.var 1) ".f1") (.lit (.long 1)))
              (.argCons ".f2" (.proj (.var 1) ".f2")
                (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.var 1) ".f3") (.lit (.long 1)))
                  (.argCons ".f4" (.proj (.var 1) ".f4")
                    .recNil))))))
        (.lit .unit))))

@[unfolds] theorem copyRangeFn_subst (σ : Nat → Term) : copyRangeFn.subst σ = copyRangeFn := rfl

@[unfolds] theorem copyRangeFn_rename (ξ : Nat → Nat) : copyRangeFn.rename ξ = copyRangeFn := rfl

theorem copyRangeFn_call {μ : Store} {a : Nat} : Step μ (.app copyRangeFn (.loc a)) μ
  (.ite (.op2 (.cmp .gte .long) (.proj (.loc a) ".f3") (.proj (.loc a) ".f4"))
    (.lit .unit)
    (.let_ (.aset .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f1") (.aidx .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f3")))
      (.let_ (.app copyRangeFn
          (.argCons ".f0" (.proj (.loc a) ".f0")
            (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.loc a) ".f1") (.lit (.long 1)))
              (.argCons ".f2" (.proj (.loc a) ".f2")
                (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1)))
                  (.argCons ".f4" (.proj (.loc a) ".f4")
                    .recNil))))))
        (.lit .unit)))) :=
  Step.betaFix .loc

def concatIntoFn : Term :=
  .fixfn (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f2") (.alen (.proj (.var 0) ".f1")))
    (.proj (.var 0) ".f3")
    (.let_ (.aidx .checked (.proj (.var 0) ".f0") (.proj (.var 0) ".f2"))
      (.let_ (.aidx .checked (.proj (.var 1) ".f1") (.proj (.var 1) ".f2"))
        (.let_ (.app copyRangeFn
            (.argCons ".f0" (.proj (.var 2) ".f3")
              (.argCons ".f1" (.proj (.var 2) ".f4")
                (.argCons ".f2" (.var 1)
                  (.argCons ".f3" (.lit (.long 0))
                    (.argCons ".f4" (.var 0)
                      .recNil))))))
          (.app (.var 4)
            (.argCons ".f0" (.proj (.var 3) ".f0")
              (.argCons ".f1" (.proj (.var 3) ".f1")
                (.argCons ".f2" (.op2 (.arith .add .long) (.proj (.var 3) ".f2") (.lit (.long 1)))
                  (.argCons ".f3" (.proj (.var 3) ".f3")
                    (.argCons ".f4" (.op2 (.arith .add .long) (.proj (.var 3) ".f4") (.var 1))
                      .recNil))))))))))

@[unfolds] theorem concatIntoFn_subst (σ : Nat → Term) : concatIntoFn.subst σ = concatIntoFn := rfl

@[unfolds] theorem concatIntoFn_rename (ξ : Nat → Nat) : concatIntoFn.rename ξ = concatIntoFn := rfl

theorem concatIntoFn_call {μ : Store} {a : Nat} : Step μ (.app concatIntoFn (.loc a)) μ
  (.ite (.op2 (.cmp .eq .long) (.proj (.loc a) ".f2") (.alen (.proj (.loc a) ".f1")))
    (.proj (.loc a) ".f3")
    (.let_ (.aidx .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f2"))
      (.let_ (.aidx .checked (.proj (.loc a) ".f1") (.proj (.loc a) ".f2"))
        (.let_ (.app copyRangeFn
            (.argCons ".f0" (.proj (.loc a) ".f3")
              (.argCons ".f1" (.proj (.loc a) ".f4")
                (.argCons ".f2" (.var 1)
                  (.argCons ".f3" (.lit (.long 0))
                    (.argCons ".f4" (.var 0)
                      .recNil))))))
          (.app concatIntoFn
            (.argCons ".f0" (.proj (.loc a) ".f0")
              (.argCons ".f1" (.proj (.loc a) ".f1")
                (.argCons ".f2" (.op2 (.arith .add .long) (.proj (.loc a) ".f2") (.lit (.long 1)))
                  (.argCons ".f3" (.proj (.loc a) ".f3")
                    (.argCons ".f4" (.op2 (.arith .add .long) (.proj (.loc a) ".f4") (.var 1))
                      .recNil)))))))))) :=
  Step.betaFix .loc

def foldlStepFn : Term :=
  .fixfn (.ite (.op2 (.cmp .gte .long) (.proj (.var 0) ".f2") (.alen (.proj (.var 0) ".f3")))
    (.proj (.var 0) ".f1")
    (.app (.var 1)
      (.argCons ".f0" (.proj (.var 0) ".f0")
        (.argCons ".f1" (.app (.proj (.var 0) ".f0")
            (.argCons ".f0" (.proj (.var 0) ".f1")
              (.argCons ".f1" (.aidx .checked (.proj (.var 0) ".f3") (.proj (.var 0) ".f2"))
                .recNil)))
          (.argCons ".f2" (.op2 (.arith .add .long) (.proj (.var 0) ".f2") (.lit (.long 1)))
            (.argCons ".f3" (.proj (.var 0) ".f3")
              .recNil))))))

@[unfolds] theorem foldlStepFn_subst (σ : Nat → Term) : foldlStepFn.subst σ = foldlStepFn := rfl

@[unfolds] theorem foldlStepFn_rename (ξ : Nat → Nat) : foldlStepFn.rename ξ = foldlStepFn := rfl

theorem foldlStepFn_call {μ : Store} {a : Nat} : Step μ (.app foldlStepFn (.loc a)) μ
  (.ite (.op2 (.cmp .gte .long) (.proj (.loc a) ".f2") (.alen (.proj (.loc a) ".f3")))
    (.proj (.loc a) ".f1")
    (.app foldlStepFn
      (.argCons ".f0" (.proj (.loc a) ".f0")
        (.argCons ".f1" (.app (.proj (.loc a) ".f0")
            (.argCons ".f0" (.proj (.loc a) ".f1")
              (.argCons ".f1" (.aidx .checked (.proj (.loc a) ".f3") (.proj (.loc a) ".f2"))
                .recNil)))
          (.argCons ".f2" (.op2 (.arith .add .long) (.proj (.loc a) ".f2") (.lit (.long 1)))
            (.argCons ".f3" (.proj (.loc a) ".f3")
              .recNil)))))) :=
  Step.betaFix .loc

def foldlFn : Term :=
  .fixfn (.app foldlStepFn
    (.argCons ".f0" (.proj (.var 0) ".f0")
      (.argCons ".f1" (.proj (.var 0) ".f1")
        (.argCons ".f2" (.lit (.long 0))
          (.argCons ".f3" (.proj (.var 0) ".f2")
            .recNil)))))

@[unfolds] theorem foldlFn_subst (σ : Nat → Term) : foldlFn.subst σ = foldlFn := rfl

@[unfolds] theorem foldlFn_rename (ξ : Nat → Nat) : foldlFn.rename ξ = foldlFn := rfl

theorem foldlFn_call {μ : Store} {a : Nat} : Step μ (.app foldlFn (.loc a)) μ
  (.app foldlStepFn
    (.argCons ".f0" (.proj (.loc a) ".f0")
      (.argCons ".f1" (.proj (.loc a) ".f1")
        (.argCons ".f2" (.lit (.long 0))
          (.argCons ".f3" (.proj (.loc a) ".f2")
            .recNil))))) :=
  Step.betaFix .loc

/-- `addArrayLengths`: the sum of two lengths, or a negative number where one of them is negative. -/
def addLensFn : Term :=
  .fixfn (.ite (.op2 (.cmp .lt .long) (.proj (.var 0) ".f0") (.lit (.long 0)))
    (.proj (.var 0) ".f0")
    (.ite (.op2 (.cmp .lt .long) (.proj (.var 0) ".f1") (.lit (.long 0)))
      (.proj (.var 0) ".f1")
      (.op2 (.arith .add .long) (.proj (.var 0) ".f0") (.proj (.var 0) ".f1"))))

@[unfolds] theorem addLensFn_subst (σ : Nat → Term) : addLensFn.subst σ = addLensFn := rfl

@[unfolds] theorem addLensFn_rename (ξ : Nat → Nat) : addLensFn.rename ξ = addLensFn := rfl

@[simp] theorem addLensFn_ok {R : Term → Prop} : addLensFn.Ok R := by simp [addLensFn, Term.Ok]

theorem addLensFn_call {μ : Store} {a : Nat} : Step μ (.app addLensFn (.loc a)) μ
  (.ite (.op2 (.cmp .lt .long) (.proj (.loc a) ".f0") (.lit (.long 0)))
    (.proj (.loc a) ".f0")
    (.ite (.op2 (.cmp .lt .long) (.proj (.loc a) ".f1") (.lit (.long 0)))
      (.proj (.loc a) ".f1")
      (.op2 (.arith .add .long) (.proj (.loc a) ".f0") (.proj (.loc a) ".f1")))) :=
  Step.betaFix .loc

def concatFn : Term :=
  .fixfn (.let_ (.app mapFn
      (.argCons ".f0" (.lam (.alen (.proj (.var 0) ".f0")))
        (.argCons ".f1" (.proj (.var 0) ".f0")
          .recNil)))
    (.app concatIntoFn
      (.argCons ".f0" (.proj (.var 1) ".f0")
        (.argCons ".f1" (.var 0)
          (.argCons ".f2" (.lit (.long 0))
            (.argCons ".f3" (.anew (.app foldlFn
                  (.argCons ".f0" addLensFn
                    (.argCons ".f1" (.lit (.long 0))
                      (.argCons ".f2" (.var 0)
                        .recNil)))))
              (.argCons ".f4" (.lit (.long 0))
                .recNil)))))))

@[unfolds] theorem concatFn_subst (σ : Nat → Term) : concatFn.subst σ = concatFn := rfl

@[unfolds] theorem concatFn_rename (ξ : Nat → Nat) : concatFn.rename ξ = concatFn := rfl

/-- `length`, passed as a value. -/
@[reducible] def lenLam : Term := .lam (.alen (.proj (.var 0) ".f0"))

/-- The sum of the first `k` of the lengths `len`. -/
def psum (len : Nat → Nat) : Nat → Nat
  | 0 => 0
  | k + 1 => psum len k + len k

theorem psum_mono {len : Nat → Nat} {i j : Nat} (h : i ≤ j) : psum len i ≤ psum len j := by
  induction h with
  | refl => exact Nat.le_refl _
  | step _ ih => exact Nat.le_trans ih (Nat.le_add_right _ _)

theorem psum_succ_le {len : Nat → Nat} {i n : Nat} (h : i < n) :
    psum len i + len i ≤ psum len n := psum_mono (len := len) (i := i + 1) h

/--
`Rows μ xcs len B`: each cell of `xcs` holds an array of the store `μ`, at an
address below `B`, with every cell written; the `k`th is `len k` long.
-/
def Rows (μ : Store) (xcs : Cells) (len : Nat → Nat) (B : Nat) : Prop :=
  ∀ k, k < xcs.length → ∃ x c, nth? xcs k = some (some (.loc x)) ∧
    nth? μ x = some (.array c) ∧ Written c ∧ c.length = len k ∧ x < B

theorem Rows.keep {μ μ' : Store} {xcs : Cells} {len : Nat → Nat} {B : Nat}
    (h : Rows μ xcs len B) (hk : ∀ l o, l < B → nth? μ l = some o → nth? μ' l = some o) :
    Rows μ' xcs len B := by
  intro k hk'
  obtain ⟨x, c, h1, h2, h3, h4, h5⟩ := h k hk'
  exact ⟨x, c, h1, hk x _ h5 h2, h3, h4, h5⟩

/-- The first `i` cells hold the first `i` lengths, and nothing has been written to the rest. -/
def Lens (len : Nat → Nat) (i : Nat) (lcs : Cells) : Prop :=
  (∀ m, m < i → nth? lcs m = some (some (.lit (.long (Int64.ofNat (len m)))))) ∧
  (∀ m, i ≤ m → m < lcs.length → nth? lcs m = some none)

theorem Lens.set {len : Nat → Nat} {i : Nat} {lcs : Cells} (h : Lens len i lcs)
    (hi : i < lcs.length) :
    Lens len (i + 1) (setNth lcs i (some (.lit (.long (Int64.ofNat (len i)))))) := by
  refine ⟨fun m hm => ?_, fun m hm hlen => ?_⟩
  · by_cases hmi : m = i
    · subst hmi; exact nth?_setNth_eq lcs m _ hi
    · rw [nth?_setNth_ne lcs i m _ hmi]; exact h.1 m (by omega)
  · rw [length_setNth] at hlen
    rw [nth?_setNth_ne lcs i m _ (by omega)]; exact h.2 m (by omega) hlen

set_option maxHeartbeats 4000000 in
/-- `amap(length, i, r, xss)` writes the lengths of the arrays of `xss` to `r`. -/
theorem amapLen_runs {R : Term → Prop} {B r xss : Nat} {xcs : Cells} {len : Nat → Nat} (hxb : xss < B)
    (hrb : B ≤ r) (hN : xcs.length < 2 ^ 63) :
    ∀ (k i : Nat) (μ : Store) (a : Nat) (lcs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some lenLam, some (.lit (.long (Int64.ofNat i))), some (.loc r), some (.loc xss)]) →
      nth? μ xss = some (.array xcs) → nth? μ r = some (.array lcs) → Rows μ xcs len B →
      lcs.length = xcs.length → i + k = xcs.length → Lens len i lcs →
      Reaches μ (.app amapFn (.loc a)) (fun μ' e' => e' = .loc r ∧
        (∃ lcs', nth? μ' r = some (.array lcs') ∧ lcs'.length = xcs.length ∧
          Lens len xcs.length lcs') ∧
        (∀ l o, l < B → nth? μ l = some o → nth? μ' l = some o) ∧
        (∀ M, SoundM R M μ → SoundM R M μ'))
  | 0, i, μ, a, lcs, ha, hxs, hr, hrows, hlen, hik, hl => by
    have hi : i = xcs.length := by omega
    subst hi
    have hi' : Int64.ofNat xcs.length = Int64.ofNat lcs.length := by rw [hlen]
    apply Reaches.step amapFn_call
    adv
    exact Reaches.done ⟨rfl, ⟨lcs, hr, hlen, hl⟩, fun l o _ h => h, fun _ h => h⟩
  | k + 1, i, μ, a, lcs, ha, hxs, hr, hrows, hlen, hik, hl => by
    have hi63 : i < 2 ^ 63 := by omega
    obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
    have hne : ¬ Int64.ofNat i = Int64.ofNat lcs.length := by
      intro h
      rw [hlen] at h
      have := int64_ofNat_inj hi63 hN h
      omega
    have hne' : ¬ Int64.ofNat i = Int64.ofNat xcs.length := hlen ▸ hne
    obtain ⟨x, c, hcell, hx, hcw, hcl, hxB⟩ := hrows i (by omega)
    have hblank : nth? lcs i = some none := hl.2 i (Nat.le_refl _) (by omega)
    rw [← hin] at hcell hblank
    have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
    have hxr : x ≠ r := by omega
    have hxsr : xss ≠ r := by omega
    apply Reaches.step amapFn_call
    adv
    refine Reaches.imp (amapLen_runs (R := R) (len := len) hxb hrb hN k (i + 1) _ _
      (setNth lcs (Int64.ofNat i).toInt.toNat (some (.lit (.long (Int64.ofNat c.length)))))
      ?_ ?_ ?_ ?_ ?_ ?_ ?_) ?_
    · rw [int64_ofNat_succ']; sto
    · sto
    · sto
    · exact hrows.keep (fun l o hl h => by have hlr : l ≠ r := by omega
                                           sto)
    · rw [length_setNth]; exact hlen
    · omega
    · rw [hin, hcl]; exact hl.set (by omega)
    · intro μ' e' hq
      obtain ⟨rfl, hres, hfr, hs⟩ := hq
      exact ⟨rfl, hres, fun l o hl h => hfr l o hl (by have hlr : l ≠ r := by omega
                                                       sto), fun M h => hs M (by snd)⟩

set_option maxHeartbeats 4000000 in
/-- `map(length, xss)` runs to a new array of the lengths of the arrays of `xss`. -/
theorem mapLen_runs {R : Term → Prop} {μ : Store} {b xss B : Nat} {xcs : Cells} {len : Nat → Nat}
    (hb : nth? μ b = some (.record [".f0", ".f1"] [some lenLam, some (.loc xss)]))
    (hxs : nth? μ xss = some (.array xcs)) (hrows : Rows μ xcs len B) (hxb : xss < B)
    (hB : B ≤ μ.length) (hN : xcs.length < 2 ^ 63) :
    Reaches μ (.app mapFn (.loc b)) (fun μ' e' => ∃ r, e' = .loc r ∧ B ≤ r ∧
      (∃ lcs, nth? μ' r = some (.array lcs) ∧ lcs.length = xcs.length ∧
        Lens len xcs.length lcs) ∧
      (∀ l o, l < B → nth? μ l = some o → nth? μ' l = some o) ∧
      (∀ M, SoundM R M μ → SoundM R M μ')) := by
  obtain ⟨hN0, hNn⟩ := int64_ofNat_toInt hN
  apply Reaches.step mapFn_call
  adv
  refine Reaches.imp (amapLen_runs (R := R) (r := μ.length) (len := len) hxb hB hN xcs.length 0 _ _
    (List.replicate (Int64.ofNat xcs.length).toInt.toNat none) (by sto) (by sto) (by sto)
    (hrows.keep (fun l o hl h => by sto)) (by rw [List.length_replicate, hNn]) (by omega)
    ⟨fun m hm => absurd hm (Nat.not_lt_zero m), fun m _ hm =>
      nth?_replicate_blank _ m (by rw [List.length_replicate] at hm; exact hm)⟩) ?_
  intro μ' e' hq
  obtain ⟨rfl, ⟨lcs', hr', hlen', hl'⟩, hfr, hs⟩ := hq
  exact ⟨_, rfl, hB, ⟨lcs', hr', hlen', hl'⟩, fun l o hl h => hfr l o hl (by sto), fun M h =>
    (hs (Marked M μ.length) (by snd)).done hr' (fun m hm => ⟨_, hl'.1 m (hlen' ▸ hm)⟩)⟩

/--
What `addArrayLengths` makes of the first `k` lengths: their sum, or a
negative number from where the sum is not a `long`.
-/
def lsum (len : Nat → Nat) : Nat → Int64
  | 0 => 0
  | k + 1 => if lsum len k < 0 then lsum len k else lsum len k + Int64.ofNat (len k)

theorem lsum_eq {len : Nat → Nat} : ∀ (n : Nat), (∀ k, k < n → len k < 2 ^ 63) →
    (psum len n < 2 ^ 63 ∧ lsum len n = Int64.ofNat (psum len n)) ∨
    (2 ^ 63 ≤ psum len n ∧ (lsum len n).toInt < 0)
  | 0, _ => .inl ⟨by simp [psum], rfl⟩
  | n + 1, h => by
    have hn := h n (Nat.lt_succ_self n)
    have h0 : (0 : Int64).toInt = 0 := rfl
    simp only [psum, lsum]
    rcases lsum_eq n (fun k hk => h k (Nat.lt_succ_of_lt hk)) with ⟨hlt, he⟩ | ⟨hle, hneg⟩
    · obtain ⟨hp0, _⟩ := int64_ofNat_toInt hlt
      have hnn : ¬ lsum len n < 0 := by
        rw [Int64.lt_iff_toInt_lt, he, h0]; omega
      rw [if_neg hnn, he, ← Int64.ofNat_add]
      by_cases hs : psum len n + len n < 2 ^ 63
      · exact .inl ⟨hs, rfl⟩
      · refine .inr ⟨by omega, ?_⟩
        rw [Int64.toInt_ofNat']
        have hsz : Int64.size = 18446744073709551616 := rfl
        rw [hsz]
        simp only [Int.bmod]
        split <;> omega
    · have hlt : lsum len n < 0 := by rw [Int64.lt_iff_toInt_lt, h0]; exact hneg
      rw [if_pos hlt]
      exact .inr ⟨by omega, hneg⟩

set_option maxHeartbeats 4000000 in
/-- `foldlStep(addArrayLengths, s, i, ls)` over an array of lengths adds the rest of them to `s`. -/
theorem foldlSum_runs {R : Term → Prop} {ls : Nat} {lcs : Cells} {len : Nat → Nat} (hN : lcs.length < 2 ^ 63)
    (hl : Lens len lcs.length lcs) (hlen63 : ∀ k, k < lcs.length → len k < 2 ^ 63) :
    ∀ (k i : Nat) (μ : Store) (a : Nat),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some addLensFn, some (.lit (.long (lsum len i))),
          some (.lit (.long (Int64.ofNat i))), some (.loc ls)]) →
      nth? μ ls = some (.array lcs) → i + k = lcs.length →
      Reaches μ (.app foldlStepFn (.loc a)) (fun μ' e' =>
        e' = .lit (.long (lsum len lcs.length)) ∧ Ext μ μ' ∧
        (∀ M, SoundM R M μ → SoundM R M μ'))
  | 0, i, μ, a, ha, hls, hik => by
    have hi : i = lcs.length := by omega
    subst hi
    have hge : Int64.ofNat lcs.length ≤ Int64.ofNat lcs.length := Int64.le_refl _
    apply Reaches.step foldlStepFn_call
    adv
    exact Reaches.done ⟨rfl, .refl, fun _ h => h⟩
  | k + 1, i, μ, a, ha, hls, hik => by
    have hi63 : i < 2 ^ 63 := by omega
    obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
    have hle' : Int64.ofNat i ≤ Int64.ofNat lcs.length := by
      rw [Int64.le_iff_toInt_le, Int64.toInt_ofNat_of_lt hi63, Int64.toInt_ofNat_of_lt hN]
      omega
    have hne : ¬ Int64.ofNat i = Int64.ofNat lcs.length := by
      intro h
      have := int64_ofNat_inj hi63 hN h
      omega
    have hcell : nth? lcs (Int64.ofNat i).toInt.toNat =
        some (some (.lit (.long (Int64.ofNat (len i))))) := by
      rw [hin]; exact hl.1 i (by omega)
    have hnl : ¬ Int64.ofNat (len i) < 0 := by
      have h0 : (0 : Int64).toInt = 0 := rfl
      rw [Int64.lt_iff_toInt_lt, h0]
      have := (int64_ofNat_toInt (hlen63 i (by omega))).1
      omega
    apply Reaches.step foldlStepFn_call
    by_cases hneg : lsum len i < 0
    · have hs : lsum len (i + 1) = lsum len i := by simp only [lsum, if_pos hneg]
      adv
      advcall
      adv
      refine Reaches.imp (foldlSum_runs (R := R) (ls := ls) hN hl hlen63 k (i + 1) _ _ ?_ ?_ ?_) ?_
      · rw [int64_ofNat_succ', hs]
        sto
      · sto
      · omega
      · intro μ' e' hq
        obtain ⟨rfl, hx, hs⟩ := hq
        exact ⟨rfl, Ext.trans (by grows) hx, fun M h => hs M (by snd)⟩
    · have hs : lsum len (i + 1) = lsum len i + Int64.ofNat (len i) := by
        simp only [lsum, if_neg hneg]
      adv
      advcall
      adv
      refine Reaches.imp (foldlSum_runs (R := R) (ls := ls) hN hl hlen63 k (i + 1) _ _ ?_ ?_ ?_) ?_
      · rw [int64_ofNat_succ', hs]
        sto
      · sto
      · omega
      · intro μ' e' hq
        obtain ⟨rfl, hx, hs⟩ := hq
        exact ⟨rfl, Ext.trans (by grows) hx, fun M h => hs M (by snd)⟩

set_option maxHeartbeats 4000000 in
/-- `foldl(addArrayLengths, 0L, ls)` for an array of lengths runs to their sum, and changes nothing. -/
theorem sumLens_runs {R : Term → Prop} {μ : Store} {b ls : Nat} {lcs : Cells} {len : Nat → Nat}
    (hb : nth? μ b = some (.record [".f0", ".f1", ".f2"]
      [some addLensFn, some (.lit (.long 0)), some (.loc ls)]))
    (hls : nth? μ ls = some (.array lcs)) (hN : lcs.length < 2 ^ 63)
    (hl : Lens len lcs.length lcs) (hlen63 : ∀ k, k < lcs.length → len k < 2 ^ 63) :
    Reaches μ (.app foldlFn (.loc b)) (fun μ' e' =>
      e' = .lit (.long (lsum len lcs.length)) ∧ Ext μ μ' ∧
      (∀ M, SoundM R M μ → SoundM R M μ')) := by
  apply Reaches.step foldlFn_call
  adv
  refine Reaches.imp (foldlSum_runs (R := R) (ls := ls) hN hl hlen63 lcs.length 0 _ _
    (by simp only [lsum]; sto) (by sto) (by omega)) ?_
  intro μ' e' hq
  obtain ⟨rfl, hx, hs⟩ := hq
  exact ⟨rfl, Ext.trans (by grows) hx, fun M h => hs M (by snd)⟩


set_option maxHeartbeats 4000000 in
/--
`copyRange(ys, j, x, si, n)` for `x` an array of `n` cells, every one written,
writes the cells of `ys` from `j`, one for each cell of `x` from `si`, and
leaves every other object as it was and everything in the store written. Where
`ys` has too few cells for that, it stops with an error at the first write
past its end.
-/
theorem copyRange_runs {R : Term → Prop} {ys x : Nat} {c : Cells} (hxy : x ≠ ys)
    (hcw : Written c) (hc63 : c.length < 2 ^ 63) :
    ∀ (k si j : Nat) (μ : Store) (a : Nat) (cs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
        [some (.loc ys), some (.lit (.long (Int64.ofNat j))), some (.loc x),
          some (.lit (.long (Int64.ofNat si))), some (.lit (.long (Int64.ofNat c.length)))]) →
      nth? μ x = some (.array c) → nth? μ ys = some (.array cs) →
      si + k = c.length → j ≤ cs.length → cs.length < 2 ^ 63 → FilledTo j cs →
      Reaches μ (.app copyRangeFn (.loc a)) (fun μ' e' =>
        (e' = .lit .unit ∧ j + k ≤ cs.length ∧
          (∃ cs', nth? μ' ys = some (.array cs') ∧ cs'.length = cs.length ∧
            FilledTo (j + k) cs') ∧
          (∀ l o, l ≠ ys → nth? μ l = some o → nth? μ' l = some o) ∧
          (∀ M, SoundM R M μ → SoundM R M μ')) ∨
        (Fault .error μ' e' ∧ cs.length < j + k))
  | 0, si, j, μ, a, cs, ha, hx, hys, hsk, hjk, hlt, hfill => by
    have hs : si = c.length := by omega
    subst hs
    have hge : Int64.ofNat c.length ≤ Int64.ofNat c.length := Int64.le_refl _
    apply Reaches.step copyRangeFn_call
    adv
    exact Reaches.done (.inl ⟨rfl, by omega, ⟨cs, hys, rfl, hfill⟩, fun l o _ h => h,
      fun _ h => h⟩)
  | k + 1, si, j, μ, a, cs, ha, hx, hys, hsk, hjk, hlt, hfill => by
    have hs63 : si < 2 ^ 63 := by omega
    have hj63 : j < 2 ^ 63 := by omega
    obtain ⟨hs0, hsn⟩ := int64_ofNat_toInt hs63
    obtain ⟨hj0, hjn⟩ := int64_ofNat_toInt hj63
    have hle' : Int64.ofNat si ≤ Int64.ofNat c.length := by
      rw [Int64.le_iff_toInt_le, Int64.toInt_ofNat_of_lt hs63, Int64.toInt_ofNat_of_lt hc63]
      omega
    have hne : ¬ Int64.ofNat si = Int64.ofNat c.length := by
      intro h
      have := int64_ofNat_inj hs63 hc63 h
      omega
    obtain ⟨v, hcell⟩ := hcw si (by omega)
    rw [← hsn] at hcell
    have hay : a ≠ ys := ne_of_obj ha hys (fun e => by cases e)
    apply Reaches.step copyRangeFn_call
    adv
    -- `ys[j] <- x[si]`
    apply Reaches.typed; intro S1 hok1
    obtain ⟨hv, A, hvA⟩ := hok1.arrCell (l := x) (cs := c) (by sto) hcell
    by_cases hjl : j < cs.length
    · have hblank : nth? cs j = some none := hfill.2 j (Nat.le_refl _) hjl
      rw [← hjn] at hblank
      obtain ⟨μ1, v', hcopy, hext⟩ := copy_blank hok1 hv hvA
      refine Reaches.step (.let_ (.write hv (cs := cs) ?_ hj0 hblank hcopy)) ?_
      · sto
      adv
      refine Reaches.let_ (copyRange_runs (R := R) hxy hcw hc63 k (si + 1) (j + 1) _ _
        (setNth cs (Int64.ofNat j).toInt.toNat (some v')) ?_ ?_ ?_ ?_ ?_ ?_ ?_) ?_
      · rw [int64_ofNat_succ', int64_ofNat_succ']; sto
      · sto
      · sto
      · omega
      · rw [length_setNth]; omega
      · rw [length_setNth]; exact hlt
      · rw [hjn]; exact hfill.set hjl _
      · intro μ' e' hq
        cases hq with
        | inl hq =>
          obtain ⟨rfl, hle2, ⟨cs', hys', hlen', hfill'⟩, hfr, hs⟩ := hq
          rw [length_setNth] at hle2
          adv
          refine Reaches.done (.inl ⟨rfl, by omega, ⟨cs', hys', ?_, ?_⟩,
            fun l o hl h => hfr l o hl (by sto), fun M h => hs M ?_⟩)
          · rw [hlen', length_setNth]
          · have hjk' : j + 1 + k = j + (k + 1) := by omega
            rw [← hjk']; exact hfill'
          · have hvok : v.Ok R := h.cell_ok hx hcell
            obtain ⟨h1, hc'⟩ := hcopy.ok (R := R) (T := M) (by snd) ⟨hvok, trivial⟩
            have hv'ok : v'.Ok R := hc'.1
            snd
        | inr hq =>
          obtain ⟨hq, hlt2⟩ := hq
          rw [length_setNth] at hlt2
          exact Reaches.done (.inr ⟨.let_ hq, by omega⟩)
    · refine Reaches.done (.inr ⟨.let_ (Fault.writeIndex (k := .checked) hv (cs := cs) ?_
        (.inr ?_)), by omega⟩)
      · sto
      · rw [hjn]; omega

set_option maxHeartbeats 8000000 in
/--
`concatInto(xss, ns, i, ys, j)`, where `ns` holds the lengths of the arrays of
`xss`, `j` is the sum of the first `i` of them, `ys` has as many cells as the
sum of them all, those below `j` are written and nothing has been written to
the rest, runs to `ys` with every cell written and everything else in the
store written.
-/
theorem concatInto_runs {R : Term → Prop} {B xss ns ys N : Nat} {xcs lcs : Cells} {len : Nat → Nat}
    (hxb : xss < B) (hyb : B ≤ ys) (hny : ns ≠ ys) (hN : xcs.length < 2 ^ 63) (hN63 : N < 2 ^ 63)
    (hlen63 : ∀ k, k < xcs.length → len k < 2 ^ 63)
    (hll : lcs.length = xcs.length) (hlens : Lens len xcs.length lcs)
    (hsum : psum len xcs.length = N) :
    ∀ (k i : Nat) (μ : Store) (a : Nat) (cs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
        [some (.loc xss), some (.loc ns), some (.lit (.long (Int64.ofNat i))), some (.loc ys),
          some (.lit (.long (Int64.ofNat (psum len i))))]) →
      nth? μ xss = some (.array xcs) → nth? μ ns = some (.array lcs) →
      nth? μ ys = some (.array cs) → Rows μ xcs len B →
      cs.length = N → i + k = xcs.length → psum len i ≤ N → FilledTo (psum len i) cs →
      Reaches μ (.app concatIntoFn (.loc a)) (fun μ' e' =>
        e' = .loc ys ∧ ∃ cs', nth? μ' ys = some (.array cs') ∧ Written cs' ∧
          (∀ M, SoundM R M μ → SoundM R M μ'))
  | 0, i, μ, a, cs, ha, hxs, hns, hys, hrows, hlen, hik, hpi, hfill => by
    have hi : i = xcs.length := by omega
    subst hi
    have hi' : Int64.ofNat xcs.length = Int64.ofNat lcs.length := by rw [hll]
    have hf' : FilledTo cs.length cs := by rw [hlen, ← hsum]; exact hfill
    apply Reaches.step concatIntoFn_call
    adv
    exact Reaches.done ⟨rfl, cs, hys, hf'.written, fun _ h => h⟩
  | k + 1, i, μ, a, cs, ha, hxs, hns, hys, hrows, hlen, hik, hpi, hfill => by
    have hi63 : i < 2 ^ 63 := by omega
    obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
    have hne : ¬ Int64.ofNat i = Int64.ofNat lcs.length := by
      intro h
      rw [hll] at h
      have := int64_ofNat_inj hi63 hN h
      omega
    have hne' : ¬ Int64.ofNat i = Int64.ofNat xcs.length := hll ▸ hne
    obtain ⟨x, c, hcell, hx, hcw, hcl, hxB⟩ := hrows i (by omega)
    have hle := psum_succ_le (len := len) (i := i) (n := xcs.length) (by omega)
    have hncell : nth? lcs (Int64.ofNat i).toInt.toNat =
        some (some (.lit (.long (Int64.ofNat c.length)))) := by
      rw [hin, hcl]; exact hlens.1 i (by omega)
    rw [← hin] at hcell
    have hay : a ≠ ys := ne_of_obj ha hys (fun e => by cases e)
    have hxy : x ≠ ys := by omega
    have hxsy : xss ≠ ys := by omega
    have hc63 : c.length < 2 ^ 63 := by rw [hcl]; exact hlen63 i (by omega)
    apply Reaches.step concatIntoFn_call
    adv
    refine Reaches.let_ (copyRange_runs (R := R) hxy hcw hc63 c.length 0 (psum len i) _ _ cs
      ?_ ?_ ?_ ?_ ?_ ?_ ?_) ?_
    · sto
    · sto
    · sto
    · omega
    · omega
    · omega
    · exact hfill
    · intro μ' e' hq
      cases hq with
      | inl hq =>
        obtain ⟨rfl, hle2, ⟨cs', hys', hlen', hfill'⟩, hfr, hs1⟩ := hq
        have ha' := hfr a _ hay (by sto)
        have hxs' := hfr xss _ hxsy (by sto)
        have hns' := hfr ns _ hny (by sto)
        have hx' := hfr x _ hxy (by sto)
        have hrows' : Rows μ' xcs len B :=
          hrows.keep (fun l o hl h => hfr l o (by omega) (by sto))
        adv
        refine Reaches.imp (concatInto_runs (R := R) hxb hyb hny hN hN63 hlen63 hll hlens hsum k (i + 1) _ _ cs'
          ?_ ?_ ?_ ?_ ?_ ?_ ?_ ?_ ?_) ?_
        · rw [int64_ofNat_succ', show psum len (i + 1) = psum len i + len i from rfl,
            Int64.ofNat_add, ← hcl]
          sto
        · sto
        · sto
        · sto
        · exact hrows'.keep (fun l o hl h => by sto)
        · rw [hlen']; exact hlen
        · omega
        · rw [show psum len (i + 1) = psum len i + len i from rfl, ← hcl]; omega
        · rw [show psum len (i + 1) = psum len i + len i from rfl, ← hcl]; exact hfill'
        · intro μ'' e'' hq
          obtain ⟨rfl, cs'', hys'', hw'', hs2⟩ := hq
          exact ⟨rfl, cs'', hys'', hw'', fun M h => hs2 M (by
            have h1 := hs1 M (by snd)
            snd)⟩
      | inr hq =>
        omega

/-- `concat` from where the lengths have been read, to an array at `ns`. -/
def concatRest (v : Term) : Term :=
  .app concatIntoFn
    (.argCons ".f0" (.proj v ".f0")
      (.argCons ".f1" (.var 0)
        (.argCons ".f2" (.lit (.long 0))
          (.argCons ".f3" (.anew (.app foldlFn
                (.argCons ".f0" addLensFn
                  (.argCons ".f1" (.lit (.long 0))
                    (.argCons ".f2" (.var 0)
                      .recNil)))))
            (.argCons ".f4" (.lit (.long 0))
              .recNil)))))

theorem concatFn_callv {μ : Store} {v : Term} (hv : Value v) [Closed v] :
    Step μ (.app concatFn v) μ
  (.let_ (.app mapFn
      (.argCons ".f0" (.lam (.alen (.proj (.var 0) ".f0")))
        (.argCons ".f1" (.proj v ".f0")
          .recNil)))
    (concatRest v)) := by
  have h : Step μ (.app concatFn v) μ _ := Step.betaFix hv
  simp only [unfolds] at h
  exact h

set_option maxHeartbeats 8000000 in
/--
`concat(xss)`, where it is well typed, for `xss` an array of arrays that each
have every cell written, runs to a new array with every cell written, leaving
everything else in the store written. Where the sum of the lengths is not a
`long` it stops with an error instead, asked for an array of a negative
length. The argument is any value that is the record of `xss`.
-/
theorem concat_fills {R : Term → Prop} {μ : Store} {v : Term} {b j k0 xss : Nat}
    {ls : List String} {cs0 xcs : Cells} {len : Nat → Nat} (hv : Value v) [Closed v]
    (hr : RecRef v b j) (hb : nth? μ b = some (.record ls cs0))
    (hi0 : idx? (viewLabels ls j) ".f0" = some k0)
    (hc0 : nth? cs0 (k0 + j) = some (some (.loc xss)))
    (hxs : nth? μ xss = some (.array xcs)) (hrows : Rows μ xcs len μ.length)
    (hN : xcs.length < 2 ^ 63) (hlen63 : ∀ k, k < xcs.length → len k < 2 ^ 63) :
    Reaches μ (.app concatFn v) (fun μ' e' =>
      (∃ r cs, e' = .loc r ∧ nth? μ' r = some (.array cs) ∧ Written cs ∧
        (∀ M, SoundM R M μ → SoundM R M μ')) ∨
      (Fault .error μ' e' ∧ 2 ^ 63 ≤ psum len xcs.length)) := by
  have hxb := nth?_lt _ _ _ hxs
  apply Reaches.step (concatFn_callv hv)
  adv
  refine Reaches.let_
    (mapLen_runs (R := R) (B := μ.length) (len := len) (xcs := xcs) (by sto) (by sto)
      (hrows.keep (fun l o hl h => by sto)) hxb
      (by simp only [List.length_append, List.length_cons, List.length_nil]; omega) hN) ?_
  intro μ1 e1 hq
  obtain ⟨r, rfl, hrB, ⟨lcs, hr1, hll, hlens⟩, hfr1, hs1⟩ := hq
  have hxs1 := hfr1 xss _ hxb (by sto)
  have hb1 := hfr1 b _ (nth?_lt _ _ _ hb) (by sto)
  have hrows1 : Rows μ1 xcs len μ.length := hrows.keep (fun l o hl h => hfr1 l o hl (by sto))
  have hr1' := nth?_lt _ _ _ hr1
  have hlens' : Lens len lcs.length lcs := by rw [hll]; exact hlens
  have hN' : lcs.length < 2 ^ 63 := by omega
  unfold concatRest
  adv
  refine Reaches.ctx
    (C := fun u => .app concatIntoFn (.argCons ".f0" (.loc xss) (.argCons ".f1" (.loc r)
      (.argCons ".f2" (.lit (.long 0))
        (.argCons ".f3" (.anew u) (.argCons ".f4" (.lit (.long 0)) .recNil))))))
    ((EvalCtx.appR .fixfn).comp ((EvalCtx.argConsR ".f0" .loc).comp
      ((EvalCtx.argConsR ".f1" .loc).comp ((EvalCtx.argConsR ".f2" .lit).comp
        ((EvalCtx.argConsL ".f3" _).comp EvalCtx.anew)))))
    (sumLens_runs (R := R) (len := len) (lcs := lcs) (by sto) (by sto) hN' hlens'
      (by rw [hll]; exact hlen63)) ?_
  intro μ2 e2 hq
  obtain ⟨rfl, hx2, hs2⟩ := hq
  have hxs2 : nth? μ2 xss = some (.array xcs) := hx2.nth (by sto)
  have hr2 : nth? μ2 r = some (.array lcs) := hx2.nth (by sto)
  have hrows2 : Rows μ2 xcs len μ.length :=
    hrows1.keep (fun l o hl h => hx2.nth (by sto))
  have hr2' := nth?_lt _ _ _ hr2
  have hlen2 : μ.length ≤ μ2.length := by omega
  rw [hll]
  rcases lsum_eq xcs.length hlen63 with ⟨h63, he⟩ | ⟨h63, hneg⟩
  · rw [he]
    obtain ⟨hn, hNn⟩ := int64_ofNat_toInt h63
    adv
    refine Reaches.imp (concatInto_runs (R := R) (B := μ.length) (ys := μ2.length) (ns := r)
      (N := psum len xcs.length) (len := len) (lcs := lcs) hxb hlen2 (Nat.ne_of_lt hr2')
      hN h63 hlen63 hll hlens rfl xcs.length 0 _ _
      (List.replicate (Int64.ofNat (psum len xcs.length)).toInt.toNat none) (by sto) (by sto)
      (by sto) (by sto) (hrows2.keep (fun l o hl h => by sto))
      (by rw [List.length_replicate, hNn]) (by omega) (Nat.zero_le _) (FilledTo.new _)) ?_
    intro μ' e' hq
    obtain ⟨rfl, cs, hr', hw, hs3⟩ := hq
    exact .inl ⟨_, cs, rfl, hr', hw, fun M h => (hs3 (Marked M μ2.length) (by
      have h1 := hs1 M (by snd)
      have h2 := hs2 M (by snd)
      snd)).done hr' hw⟩
  · exact Reaches.done (.inr ⟨.appR .fixfn (.argConsR .loc (.argConsR .loc (.argConsR .lit
      (.argConsL (.newNegative hneg))))), h63⟩)

/-- So no run of `concat(xss)` is ever about to fail, where the sum of the lengths is a `long`. -/
theorem concat_never_fails {S : Ctx} {T : Ty} {μ μ' : Store} {b xss : Nat} {xcs : Cells}
    {len : Nat → Nat} {e : Term} {q : FaultKind} (hok : StoreOk S μ)
    (ht : HasType S [] (.app concatFn (.loc b)) T)
    (hb : nth? μ b = some (.record [".f0"] [some (.loc xss)]))
    (hxs : nth? μ xss = some (.array xcs)) (hrows : Rows μ xcs len μ.length)
    (hN : xcs.length < 2 ^ 63) (htot : psum len xcs.length < 2 ^ 63)
    (h : Steps μ (.app concatFn (.loc b)) μ' e) : ¬ Fault q μ' e := by
  haveI : Closed (.loc b) := ⟨fun _ => rfl, fun _ => rfl⟩
  have hlen63 : ∀ k, k < xcs.length → len k < 2 ^ 63 := fun k hk => by
    have := psum_succ_le (len := len) hk
    omega
  obtain ⟨_, _, hrun, hq⟩ := concat_fills (R := fun _ => False) .loc .loc hb (k0 := 0) rfl rfl
    hxs hrows hN hlen63 S T hok ht
  rcases hq with ⟨_, _, rfl, _⟩ | ⟨_, hbig⟩
  · exact hrun.never_fails .loc h
  · omega

end HobbesCore
