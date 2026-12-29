/-
A list as an array: `toArray(xs)`, a new array of as many elements as the
list has, filled by a loop that walks the list again.

    toArrayStep axs i xs = case unroll(xs) of
      |0:_=axs, 1:p=do{axs[i] <- p.0; return toArrayStep(axs, i+1, p.1)}|
    toArray xs = toArrayStep(newArray(llength(xs)), 0L, xs)
    llength xs = lfoldl(\s _.s+1L, 0L, xs)

The array is sized by one walk of the list and filled by another, so what has
to be shown is that the two walks are as long as each other: nothing between
them changes the list.
-/
import HobbesCore.FillStream

namespace HobbesCore

macro_rules | `(tactic| val) => `(tactic| (apply Value.roll; val))
macro_rules | `(tactic| step1) => `(tactic| first
  | (apply Step.unrollRoll; val) | (apply Step.unroll; step1))

def toArrayStepFn : Term :=
  .fixfn (.vcase (.unroll (.proj (.var 0) ".f2")) ".f0"
    (.proj (.var 1) ".f0")
    (.vcase (.var 0) ".f1"
      (.let_ (.aset .checked (.proj (.var 2) ".f0") (.proj (.var 2) ".f1") (.proj (.var 0) ".f0"))
        (.app (.var 4)
          (.argCons ".f0" (.proj (.var 3) ".f0")
            (.argCons ".f1" (.app addLI
                (.argCons ".f0" (.proj (.var 3) ".f1")
                  (.argCons ".f1" (.lit (.int 1))
                    .recNil)))
              (.argCons ".f2" (.proj (.var 1) ".f1")
                .recNil)))))
      (.absurd (.var 0))))

@[unfolds] theorem toArrayStepFn_subst (σ : Nat → Term) : toArrayStepFn.subst σ = toArrayStepFn := rfl

@[unfolds] theorem toArrayStepFn_rename (ξ : Nat → Nat) : toArrayStepFn.rename ξ = toArrayStepFn := rfl

theorem toArrayStepFn_call {μ : Store} {a : Nat} : Step μ (.app toArrayStepFn (.loc a)) μ
  (.vcase (.unroll (.proj (.loc a) ".f2")) ".f0"
    (.proj (.loc a) ".f0")
    (.vcase (.var 0) ".f1"
      (.let_ (.aset .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f1") (.proj (.var 0) ".f0"))
        (.app toArrayStepFn
          (.argCons ".f0" (.proj (.loc a) ".f0")
            (.argCons ".f1" (.app addLI
                (.argCons ".f0" (.proj (.loc a) ".f1")
                  (.argCons ".f1" (.lit (.int 1))
                    .recNil)))
              (.argCons ".f2" (.proj (.var 1) ".f1")
                .recNil)))))
      (.absurd (.var 0)))) :=
  Step.betaFix .loc

def lfoldlFn : Term :=
  .fixfn (.vcase (.unroll (.proj (.var 0) ".f2")) ".f0"
    (.proj (.var 1) ".f1")
    (.vcase (.var 0) ".f1"
      (.app (.var 3)
        (.argCons ".f0" (.proj (.var 2) ".f0")
          (.argCons ".f1" (.app (.proj (.var 2) ".f0")
              (.argCons ".f0" (.proj (.var 2) ".f1")
                (.argCons ".f1" (.proj (.var 0) ".f0")
                  .recNil)))
            (.argCons ".f2" (.proj (.var 0) ".f1")
              .recNil))))
      (.absurd (.var 0))))

@[unfolds] theorem lfoldlFn_subst (σ : Nat → Term) : lfoldlFn.subst σ = lfoldlFn := rfl

@[unfolds] theorem lfoldlFn_rename (ξ : Nat → Nat) : lfoldlFn.rename ξ = lfoldlFn := rfl

theorem lfoldlFn_call {μ : Store} {a : Nat} : Step μ (.app lfoldlFn (.loc a)) μ
  (.vcase (.unroll (.proj (.loc a) ".f2")) ".f0"
    (.proj (.loc a) ".f1")
    (.vcase (.var 0) ".f1"
      (.app lfoldlFn
        (.argCons ".f0" (.proj (.loc a) ".f0")
          (.argCons ".f1" (.app (.proj (.loc a) ".f0")
              (.argCons ".f0" (.proj (.loc a) ".f1")
                (.argCons ".f1" (.proj (.var 0) ".f0")
                  .recNil)))
            (.argCons ".f2" (.proj (.var 0) ".f1")
              .recNil))))
      (.absurd (.var 0)))) :=
  Step.betaFix .loc

def llengthFn : Term :=
  .fixfn (.app lfoldlFn
    (.argCons ".f0" (.lam (.let_ (.proj (.var 0) ".f0")
          (.let_ (.proj (.var 1) ".f1")
            (.op2 (.arith .add .long) (.var 1) (.lit (.long 1))))))
      (.argCons ".f1" (.lit (.long 0))
        (.argCons ".f2" (.proj (.var 0) ".f0")
          .recNil))))

@[unfolds] theorem llengthFn_subst (σ : Nat → Term) : llengthFn.subst σ = llengthFn := rfl

@[unfolds] theorem llengthFn_rename (ξ : Nat → Nat) : llengthFn.rename ξ = llengthFn := rfl

theorem llengthFn_call {μ : Store} {a : Nat} : Step μ (.app llengthFn (.loc a)) μ
  (.app lfoldlFn
    (.argCons ".f0" (.lam (.let_ (.proj (.var 0) ".f0")
          (.let_ (.proj (.var 1) ".f1")
            (.op2 (.arith .add .long) (.var 1) (.lit (.long 1))))))
      (.argCons ".f1" (.lit (.long 0))
        (.argCons ".f2" (.proj (.loc a) ".f0")
          .recNil)))) :=
  Step.betaFix .loc

def toArrayFn : Term :=
  .fixfn (.app toArrayStepFn
    (.argCons ".f0" (.anew (.app llengthFn
          (.argCons ".f0" (.proj (.var 0) ".f0")
            .recNil)))
      (.argCons ".f1" (.lit (.long 0))
        (.argCons ".f2" (.proj (.var 0) ".f0")
          .recNil))))

@[unfolds] theorem toArrayFn_subst (σ : Nat → Term) : toArrayFn.subst σ = toArrayFn := rfl

@[unfolds] theorem toArrayFn_rename (ξ : Nat → Nat) : toArrayFn.rename ξ = toArrayFn := rfl

theorem toArrayFn_call {μ : Store} {a : Nat} : Step μ (.app toArrayFn (.loc a)) μ
  (.app toArrayStepFn
    (.argCons ".f0" (.anew (.app llengthFn
          (.argCons ".f0" (.proj (.loc a) ".f0")
            .recNil)))
      (.argCons ".f1" (.lit (.long 0))
        (.argCons ".f2" (.proj (.loc a) ".f0")
          .recNil)))) :=
  Step.betaFix .loc


theorem EvalCtx.anew : EvalCtx (fun t => .anew t) :=
  ⟨.anew, .anew, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩

/-- The run of the part of a term that evaluates next, then the run of the rest. -/
theorem Reaches.ctx {C : Term → Term} (hC : EvalCtx C) {μ : Store} {e : Term}
    {Q1 Q : Store → Term → Prop} (h1 : Reaches μ e Q1)
    (h2 : ∀ μ' e', Q1 μ' e' → Reaches μ' (C e') Q) : Reaches μ (C e) Q := by
  intro S T hok ht
  obtain ⟨B, he⟩ := hC.typed ht
  obtain ⟨μ1, e1, hs, hq⟩ := h1 S B hok he
  exact Reaches.steps (hC.steps hs) (h2 μ1 e1 hq) S T hok ht

/--
`IsList μ t n`: the value `t` is a list of `n` elements in the store `μ`: a
chain of `n` cells, each with its element and the rest of the list written,
that ends at the empty list.
-/
inductive IsList (μ : Store) : Term → Nat → Prop
  | nil {p : Nat} {v : Term} : nth? μ p = some (.variant ".f0" v) → IsList μ (.roll (.loc p)) 0
  | cons {p r n : Nat} {x t : Term} :
      nth? μ p = some (.variant ".f1" (.loc r)) →
      nth? μ r = some (.record [".f0", ".f1"] [some x, some t]) → IsList μ t n →
      IsList μ (.roll (.loc p)) (n + 1)

theorem IsList.value {μ : Store} {t : Term} {n : Nat} (h : IsList μ t n) : Value t := by
  cases h <;> exact .roll .loc

/-- A list is still one in a store that has every object of the old one that is not an array. -/
theorem IsList.keep {μ μ' : Store} {t : Term} {n : Nat} (h : IsList μ t n)
    (hk : ∀ l o, nth? μ l = some o → (∀ cs, o ≠ .array cs) → nth? μ' l = some o) :
    IsList μ' t n := by
  induction h with
  | nil hp => exact .nil (hk _ _ hp (fun _ e => by cases e))
  | cons hp hr _ ih =>
    exact .cons (hk _ _ hp (fun _ e => by cases e)) (hk _ _ hr (fun _ e => by cases e)) ih

/-- The function `llength` folds a list with: one more for each element. -/
@[reducible] def incLam : Term :=
  .lam (.let_ (.proj (.var 0) ".f0")
    (.let_ (.proj (.var 1) ".f1")
      (.op2 (.arith .add .long) (.var 1) (.lit (.long 1)))))

set_option maxHeartbeats 2000000 in
/-- `lfoldl(\s _.s+1L, s, xs)` for a list `xs` of `n` elements runs to `s + n`. -/
theorem lfoldlInc_runs : ∀ (n : Nat) (μ : Store) (t : Term) (a : Nat) (s : Int64),
    IsList μ t n →
    nth? μ a = some (.record [".f0", ".f1", ".f2"]
      [some incLam, some (.lit (.long s)), some t]) →
    Reaches μ (.app lfoldlFn (.loc a)) (fun μ' e' =>
      e' = .lit (.long (s + Int64.ofNat n)) ∧ Ext μ μ')
  | 0, μ, _, a, s, .nil hp, ha => by
    apply Reaches.step lfoldlFn_call
    adv
    exact Reaches.done ⟨by simp, .refl⟩
  | n + 1, μ, _, a, s, .cons (r := r) (x := x) (t := t) hp hr hl, ha => by
    have htv := hl.value
    apply Reaches.typed; intro S0 hok0
    obtain ⟨hxv, _, _⟩ := hok0.recCell (l := r) (k := 0) (v := x) hr rfl
    apply Reaches.step lfoldlFn_call
    adv
    refine Reaches.imp (lfoldlInc_runs n _ t _ (s + 1) (hl.keep (fun l o h _ => by sto))
      (by sto)) ?_
    intro μ' e' hq
    obtain ⟨rfl, hx⟩ := hq
    exact ⟨by rw [int64_ofNat_succ', Int64.add_assoc, Int64.add_comm 1], Ext.trans (by grows) hx⟩

/-- `llength(xs)` for a list `xs` of `n` elements runs to `n`, and changes nothing. -/
theorem llength_runs {μ : Store} {b n : Nat} {t : Term}
    (hb : nth? μ b = some (.record [".f0"] [some t])) (hl : IsList μ t n) :
    Reaches μ (.app llengthFn (.loc b)) (fun μ' e' =>
      e' = .lit (.long (Int64.ofNat n)) ∧ Ext μ μ') := by
  have htv := hl.value
  apply Reaches.step llengthFn_call
  adv
  refine Reaches.imp (lfoldlInc_runs n _ t _ 0 (hl.keep (fun l o h _ => by sto)) (by sto)) ?_
  intro μ' e' hq
  obtain ⟨rfl, hx⟩ := hq
  exact ⟨by rw [Int64.zero_add], Ext.trans (by grows) hx⟩

set_option maxHeartbeats 2000000 in
/--
`toArrayStep(ys, i, xs)` for a list `xs` of `n` elements runs to `ys` with
every cell written, when `ys` has `i + n` cells, those below `i` are written
already and nothing has been written to the rest.
-/
theorem toArrayStep_fills : ∀ (n : Nat) (μ : Store) (t : Term) (a ys i : Nat) (cs : Cells),
    IsList μ t n →
    nth? μ a = some (.record [".f0", ".f1", ".f2"]
      [some (.loc ys), some (.lit (.long (Int64.ofNat i))), some t]) →
    nth? μ ys = some (.array cs) → cs.length = i + n → cs.length < 2 ^ 63 → FilledTo i cs →
    Reaches μ (.app toArrayStepFn (.loc a)) (fun μ' e' => e' = .loc ys ∧
      ∃ cs', nth? μ' ys = some (.array cs') ∧ Written cs')
  | 0, μ, _, a, ys, i, cs, .nil hp, ha, hys, hlen, hlt, hfill => by
    have hi : i = cs.length := by omega
    subst hi
    apply Reaches.step toArrayStepFn_call
    adv
    exact Reaches.done ⟨rfl, cs, hys, hfill.written⟩
  | n + 1, μ, _, a, ys, i, cs, .cons (p := p) (r := r) (x := x) (t := t) hp hr hl, ha, hys, hlen,
      hlt, hfill => by
    have htv := hl.value
    have hi63 : i < 2 ^ 63 := by omega
    obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
    have hblank : nth? cs i = some none := hfill.2 i (Nat.le_refl _) (by omega)
    rw [← hin] at hblank
    have hay : a ≠ ys := ne_of_obj ha hys (fun e => by cases e)
    have hpy : p ≠ ys := ne_of_obj hp hys (fun e => by cases e)
    have hry : r ≠ ys := ne_of_obj hr hys (fun e => by cases e)
    apply Reaches.step toArrayStepFn_call
    adv
    -- `ys[i] <- p.0`
    apply Reaches.typed; intro S1 hok1
    obtain ⟨hx, A, hxA⟩ := hok1.recCell (l := r) (k := 0) (v := x) (by sto) rfl
    obtain ⟨μ1, x', hcopy, hext⟩ := copy_blank hok1 hx hxA
    refine Reaches.step (.let_ (.write hx (cs := cs) ?_ hi0 hblank hcopy)) ?_
    · sto
    adv
    advcall
    adv
    refine toArrayStep_fills n _ t _ ys (i + 1)
      (setNth cs (Int64.ofNat i).toInt.toNat (some x')) (hl.keep ?_) ?_ ?_ ?_ ?_ ?_
    · intro l o h hna
      have hly : l ≠ ys := fun e => by
        subst e; rw [hys] at h; cases h; exact hna _ rfl
      sto
    · rw [int64_ofNat_succ]; sto
    · sto
    · rw [length_setNth]; omega
    · rw [length_setNth]; exact hlt
    · rw [hin]; exact hfill.set (by omega) _

set_option maxHeartbeats 2000000 in
/--
`toArray(xs)`, where it is well typed, for `xs` a list of `n` elements, runs
to a new array with every cell written.
-/
theorem toArray_fills {μ : Store} {b n : Nat} {t : Term}
    (hb : nth? μ b = some (.record [".f0"] [some t])) (hl : IsList μ t n) (hn : n < 2 ^ 63) :
    Reaches μ (.app toArrayFn (.loc b)) (fun μ' e' => ∃ r cs, e' = .loc r ∧
      nth? μ' r = some (.array cs) ∧ Written cs) := by
  have htv := hl.value
  obtain ⟨hn0, hnn⟩ := int64_ofNat_toInt hn
  apply Reaches.step toArrayFn_call
  adv
  refine Reaches.ctx (C := fun u => .app toArrayStepFn (.argCons ".f0" (.anew u) _))
    ((EvalCtx.appR .fixfn).comp ((EvalCtx.argConsL ".f0" _).comp EvalCtx.anew))
    (llength_runs (t := t) (n := n) (by sto) (hl.keep (fun l o h _ => by sto))) ?_
  intro μ1 e1 hq
  obtain ⟨rfl, hx⟩ := hq
  have hb1 : nth? μ1 b = some (.record [".f0"] [some t]) := hx.nth (by sto)
  have hl1 : IsList μ1 t n := hl.keep (fun l o h _ => hx.nth (by sto))
  adv
  refine Reaches.imp (toArrayStep_fills n _ t _ μ1.length 0
    (List.replicate (Int64.ofNat n).toInt.toNat none) (hl1.keep (fun l o h _ => by sto))
    (by sto) (by sto) (by rw [List.length_replicate, hnn]; omega)
    (by rw [List.length_replicate, hnn]; exact hn) (FilledTo.new _)) ?_
  intro μ' e' hq
  obtain ⟨rfl, cs, hr, hw⟩ := hq
  exact ⟨_, cs, rfl, hr, hw⟩

/-- So no run of `toArray(xs)` is ever about to fail. -/
theorem toArray_never_fails {S : Ctx} {T : Ty} {μ μ' : Store} {b n : Nat} {t e : Term}
    {q : FaultKind} (hok : StoreOk S μ) (ht : HasType S [] (.app toArrayFn (.loc b)) T)
    (hb : nth? μ b = some (.record [".f0"] [some t])) (hl : IsList μ t n) (hn : n < 2 ^ 63)
    (h : Steps μ (.app toArrayFn (.loc b)) μ' e) : ¬ Fault q μ' e := by
  obtain ⟨_, _, hrun, _, _, rfl, _⟩ := toArray_fills hb hl hn S T hok ht
  exact hrun.never_fails .loc h

end HobbesCore
