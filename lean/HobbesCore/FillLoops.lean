/-
More loops of the boot scripts that fill a new array, each shown to write
every cell before it hands the array back (see `Fill.lean`): `unzip`,
`selectRange` and `reverse`.

Each function is defined here as the term the compiler's exporter writes for
it, with the functions it calls named. A `_call` theorem is the step that
calls one, with the body written out, and the `_subst` and `_rename` ones say
that it has no free variables. `Run.lean` finds the steps of the runs.

An element is copied into its cell when it is a record, a variant or a
fixed-length array, and the copy can be made because the element has the
cell's type. So each run here carries its typing (`Reaches`, in `Copy.lean`).
-/
import HobbesCore.Run

namespace HobbesCore

/-!
## `unzip`

    unzipStep ps xs ys i n = if (i == n) then () else
      do { xs[i] <- ps[i].0; ys[i] <- ps[i].1; return unzipStep(ps, xs, ys, i+1, n) }
    unzip ps = do { n = length(ps); xs = newArray(n); ys = newArray(n);
                    unzipStep(ps, xs, ys, 0L, n); return (xs, ys) }
-/

def addLI : Term :=
  .fixfn (.op2 (.arith .add .long) (.proj (.var 0) ".f0") (.op1 (.conv .i2l) (.proj (.var 0) ".f1")))

@[unfolds] theorem addLI_subst (σ : Nat → Term) : addLI.subst σ = addLI := rfl

@[unfolds] theorem addLI_rename (ξ : Nat → Nat) : addLI.rename ξ = addLI := rfl

theorem addLI_call {μ : Store} {a : Nat} : Step μ (.app addLI (.loc a)) μ
  (.op2 (.arith .add .long) (.proj (.loc a) ".f0") (.op1 (.conv .i2l) (.proj (.loc a) ".f1"))) :=
  Step.betaFix .loc

def unzipStep : Term :=
  .fixfn (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f3") (.proj (.var 0) ".f4"))
    (.lit .unit)
    (.let_ (.aset .checked (.proj (.var 0) ".f1") (.proj (.var 0) ".f3") (.proj (.aidx .checked (.proj (.var 0) ".f0") (.proj (.var 0) ".f3")) ".f0"))
      (.let_ (.aset .checked (.proj (.var 1) ".f2") (.proj (.var 1) ".f3") (.proj (.aidx .checked (.proj (.var 1) ".f0") (.proj (.var 1) ".f3")) ".f1"))
        (.app (.var 3)
          (.argCons ".f0" (.proj (.var 2) ".f0")
            (.argCons ".f1" (.proj (.var 2) ".f1")
              (.argCons ".f2" (.proj (.var 2) ".f2")
                (.argCons ".f3" (.app addLI
                    (.argCons ".f0" (.proj (.var 2) ".f3")
                      (.argCons ".f1" (.lit (.int 1))
                        .recNil)))
                  (.argCons ".f4" (.proj (.var 2) ".f4")
                    .recNil)))))))))

@[unfolds] theorem unzipStep_subst (σ : Nat → Term) : unzipStep.subst σ = unzipStep := rfl

@[unfolds] theorem unzipStep_rename (ξ : Nat → Nat) : unzipStep.rename ξ = unzipStep := rfl

theorem unzipStep_call {μ : Store} {a : Nat} : Step μ (.app unzipStep (.loc a)) μ
  (.ite (.op2 (.cmp .eq .long) (.proj (.loc a) ".f3") (.proj (.loc a) ".f4"))
    (.lit .unit)
    (.let_ (.aset .checked (.proj (.loc a) ".f1") (.proj (.loc a) ".f3") (.proj (.aidx .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f3")) ".f0"))
      (.let_ (.aset .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f3") (.proj (.aidx .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f3")) ".f1"))
        (.app unzipStep
          (.argCons ".f0" (.proj (.loc a) ".f0")
            (.argCons ".f1" (.proj (.loc a) ".f1")
              (.argCons ".f2" (.proj (.loc a) ".f2")
                (.argCons ".f3" (.app addLI
                    (.argCons ".f0" (.proj (.loc a) ".f3")
                      (.argCons ".f1" (.lit (.int 1))
                        .recNil)))
                  (.argCons ".f4" (.proj (.loc a) ".f4")
                    .recNil))))))))) :=
  Step.betaFix .loc

def unzipFn : Term :=
  .fixfn (.let_ (.alen (.proj (.var 0) ".f0"))
    (.let_ (.anew (.var 0))
      (.let_ (.anew (.var 1))
        (.let_ (.app unzipStep
            (.argCons ".f0" (.proj (.var 3) ".f0")
              (.argCons ".f1" (.var 1)
                (.argCons ".f2" (.var 0)
                  (.argCons ".f3" (.lit (.long 0))
                    (.argCons ".f4" (.var 2)
                      .recNil))))))
          (.recCons ".f0" (.var 2) (.recCons ".f1" (.var 1) .recNil))))))

@[unfolds] theorem unzipFn_subst (σ : Nat → Term) : unzipFn.subst σ = unzipFn := rfl

@[unfolds] theorem unzipFn_rename (ξ : Nat → Nat) : unzipFn.rename ξ = unzipFn := rfl

theorem unzipFn_call {μ : Store} {a : Nat} : Step μ (.app unzipFn (.loc a)) μ
  (.let_ (.alen (.proj (.loc a) ".f0"))
    (.let_ (.anew (.var 0))
      (.let_ (.anew (.var 1))
        (.let_ (.app unzipStep
            (.argCons ".f0" (.proj (.loc a) ".f0")
              (.argCons ".f1" (.var 1)
                (.argCons ".f2" (.var 0)
                  (.argCons ".f3" (.lit (.long 0))
                    (.argCons ".f4" (.var 2)
                      .recNil))))))
          (.recCons ".f0" (.var 2) (.recCons ".f1" (.var 1) .recNil)))))) :=
  Step.betaFix .loc

/-- Every cell is written, with a pair. -/
def Pairs (μ : Store) (ps : Cells) : Prop :=
  ∀ m, m < ps.length → ∃ p u w, nth? ps m = some (some (.loc p)) ∧
    nth? μ p = some (.record [".f0", ".f1"] [some u, some w])

theorem Pairs.ext {μ μ' : Store} {ps : Cells} (h : Pairs μ ps) (he : Ext μ μ') : Pairs μ' ps := by
  intro m hm
  obtain ⟨p, u, w, h1, h2⟩ := h m hm
  exact ⟨p, u, w, h1, he.nth h2⟩

theorem Pairs.setCell {μ : Store} {ps cs : Cells} {l k : Nat} {c : Option Term}
    (h : Pairs μ ps) (hl : nth? μ l = some (.array cs)) : Pairs (setCell μ l k c) ps := by
  intro m hm
  obtain ⟨p, u, w, h1, h2⟩ := h m hm
  have hp : p ≠ l := ne_of_obj h2 hl (fun e => by cases e)
  exact ⟨p, u, w, h1, by rw [nth?_setCell_ne hp]; exact h2⟩

/-- All the cells are written. -/
def Written (cs : Cells) : Prop := ∀ m, m < cs.length → ∃ v, nth? cs m = some (some v)

/-- The cells below `j` are written, and nothing has been written to the rest. -/
def FilledTo (j : Nat) (cs : Cells) : Prop :=
  (∀ m, m < j → ∃ v, nth? cs m = some (some v)) ∧
  (∀ m, j ≤ m → m < cs.length → nth? cs m = some none)

theorem FilledTo.new (n : Nat) : FilledTo 0 (List.replicate n none) :=
  ⟨fun m hm => absurd hm (Nat.not_lt_zero m),
   fun m _ hm => nth?_replicate_blank _ m (by rw [List.length_replicate] at hm; exact hm)⟩

theorem FilledTo.set {j : Nat} {cs : Cells} (h : FilledTo j cs) (hj : j < cs.length) (v : Term) :
    FilledTo (j + 1) (setNth cs j (some v)) := by
  refine ⟨fun m hm => ?_, fun m hm hlen => ?_⟩
  · by_cases hmj : m = j
    · subst hmj; exact ⟨v, nth?_setNth_eq cs m _ hj⟩
    · rw [nth?_setNth_ne cs j m _ hmj]; exact h.1 m (by omega)
  · rw [length_setNth] at hlen
    rw [nth?_setNth_ne cs j m _ (by omega)]
    exact h.2 m (by omega) hlen

theorem FilledTo.written {cs : Cells} (h : FilledTo cs.length cs) : Written cs :=
  fun m hm => h.1 m hm

set_option maxHeartbeats 1000000 in
/--
`unzipStep(ps, xs, ys, j, n)` runs to the end with every cell of `xs` and of
`ys` written, when the cells below `j` are written already and nothing has
been written to the rest.
-/
theorem unzipStep_fills {ps xs ys : Nat} {pcs : Cells} (hpx : ps ≠ xs) (hpy : ps ≠ ys)
    (hxy : ys ≠ xs) (hlt : pcs.length < 2 ^ 63) :
    ∀ (k j : Nat) (μ : Store) (a : Nat) (c1 c2 : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
        [some (.loc ps), some (.loc xs), some (.loc ys), some (.lit (.long (Int64.ofNat j))),
          some (.lit (.long (Int64.ofNat pcs.length)))]) →
      nth? μ ps = some (.array pcs) → Pairs μ pcs →
      nth? μ xs = some (.array c1) → nth? μ ys = some (.array c2) →
      c1.length = pcs.length → c2.length = pcs.length → j + k = pcs.length →
      FilledTo j c1 → FilledTo j c2 →
      Reaches μ (.app unzipStep (.loc a)) (fun μ' e' => e' = .lit .unit ∧
        ∃ c1' c2', nth? μ' xs = some (.array c1') ∧ nth? μ' ys = some (.array c2') ∧
          c1'.length = pcs.length ∧ c2'.length = pcs.length ∧ Written c1' ∧ Written c2')
  | 0, j, μ, a, c1, c2, ha, hps, hP, hx, hy, hl1, hl2, hjk, hf1, hf2 => by
    have hj : j = pcs.length := by omega
    subst hj
    apply Reaches.step unzipStep_call
    adv
    exact Reaches.done ⟨rfl, c1, c2, hx, hy, hl1, hl2, (hl1 ▸ hf1).written, (hl2 ▸ hf2).written⟩
  | k + 1, j, μ, a, c1, c2, ha, hps, hP, hx, hy, hl1, hl2, hjk, hf1, hf2 => by
    have hjlt : j < pcs.length := by omega
    have hj63 : j < 2 ^ 63 := by omega
    obtain ⟨hj0, hjn⟩ := int64_ofNat_toInt hj63
    have hne : ¬ Int64.ofNat j = Int64.ofNat pcs.length := by
      intro h
      have := int64_ofNat_inj hj63 hlt h
      omega
    obtain ⟨p, u, w, hcell, hp⟩ := hP j hjlt
    have hd1 : nth? c1 j = some none := hf1.2 j (Nat.le_refl _) (by omega)
    have hd2 : nth? c2 j = some none := hf2.2 j (Nat.le_refl _) (by omega)
    rw [← hjn] at hcell hd1 hd2
    have hax : a ≠ xs := ne_of_obj ha hx (fun e => by cases e)
    have hay : a ≠ ys := ne_of_obj ha hy (fun e => by cases e)
    have hpx' : p ≠ xs := ne_of_obj hp hx (fun e => by cases e)
    have hpy' : p ≠ ys := ne_of_obj hp hy (fun e => by cases e)
    have hyx : xs ≠ ys := hxy.symm
    apply Reaches.step unzipStep_call
    adv
    -- `xs[j] <- ps[j].0`
    apply Reaches.typed; intro S1 hok1
    obtain ⟨hu, A, huA⟩ := hok1.recCell hp (k := 0) rfl
    obtain ⟨μ1, u', hcopy1, hext1⟩ := copy_blank hok1 hu huA
    apply Reaches.step (.let_ (.write hu hx hj0 hd1 hcopy1))
    have hy1 : nth? (setCell μ1 xs (Int64.ofNat j).toInt.toNat (some u')) ys =
        some (.array c2) := by sto
    have hp1 : nth? (setCell μ1 xs (Int64.ofNat j).toInt.toNat (some u')) p =
        some (.record [".f0", ".f1"] [some u, some w]) := by sto
    adv
    -- `ys[j] <- ps[j].1`
    apply Reaches.typed; intro S2 hok2
    obtain ⟨hw, B, hwB⟩ := hok2.recCell hp1 (k := 1) rfl
    obtain ⟨μ2, w', hcopy2, hext2⟩ := copy_blank hok2 hw hwB
    apply Reaches.step (.let_ (.write hw hy1 hj0 hd2 hcopy2))
    adv
    advcall
    adv
    have hP2 : Pairs (setCell μ2 ys (Int64.ofNat j).toInt.toNat (some w')) pcs :=
      (((hP.ext hext1).setCell (hext1.nth hx)).ext hext2).setCell (hext2.nth hy1)
    refine unzipStep_fills hpx hpy hxy hlt k (j + 1) _ _
      (setNth c1 (Int64.ofNat j).toInt.toNat (some u'))
      (setNth c2 (Int64.ofNat j).toInt.toNat (some w')) ?_ ?_ ?_ ?_ ?_ ?_ ?_ ?_ ?_ ?_
    · rw [int64_ofNat_succ]; sto
    · sto
    · exact hP2.ext (by grows)
    · sto
    · sto
    · rw [length_setNth]; exact hl1
    · rw [length_setNth]; exact hl2
    · omega
    · rw [hjn]; exact hf1.set (by omega) u'
    · rw [hjn]; exact hf2.set (by omega) w'

/--
`unzip(ps)`, where it is well typed and `ps` is an array of pairs, runs to a
pair of new arrays as long as `ps`, with every cell of both written.
-/
theorem unzip_fills {μ : Store} {b ps : Nat} {pcs : Cells}
    (hb : nth? μ b = some (.record [".f0"] [some (.loc ps)]))
    (hps : nth? μ ps = some (.array pcs)) (hP : Pairs μ pcs) (hlt : pcs.length < 2 ^ 63) :
    Reaches μ (.app unzipFn (.loc b)) (fun μ' e' => ∃ q xs ys c1 c2, e' = .loc q ∧
      nth? μ' q = some (.record [".f0", ".f1"] [some (.loc xs), some (.loc ys)]) ∧
      nth? μ' xs = some (.array c1) ∧ nth? μ' ys = some (.array c2) ∧
      c1.length = pcs.length ∧ c2.length = pcs.length ∧ Written c1 ∧ Written c2) := by
  obtain ⟨hn0, hnn⟩ := int64_ofNat_toInt hlt
  have hlen := nth?_lt _ _ _ hps
  apply Reaches.step unzipFn_call
  adv
  apply Reaches.let_
  · refine unzipStep_fills (ps := ps) (pcs := pcs) (xs := μ.length)
      (ys := (μ ++ [Obj.array (List.replicate (Int64.ofNat pcs.length).toInt.toNat none)]).length)
      ?_ ?_ ?_ hlt pcs.length 0 _ _
      (List.replicate (Int64.ofNat pcs.length).toInt.toNat none)
      (List.replicate (Int64.ofNat pcs.length).toInt.toNat none) ?_ ?_ ?_ ?_ ?_ ?_ ?_ ?_ ?_ ?_
    · exact Nat.ne_of_lt hlen
    · rw [List.length_append]; simp; omega
    · simp
    · sto
    · sto
    · exact hP.ext (by grows)
    · sto
    · sto
    · rw [List.length_replicate, hnn]
    · rw [List.length_replicate, hnn]
    · simp
    · exact FilledTo.new _
    · exact FilledTo.new _
  · intro μ' e' hq
    obtain ⟨rfl, c1, c2, hx, hy, hl1, hl2, hw1, hw2⟩ := hq
    adv
    exact Reaches.done ⟨_, _, _, c1, c2, rfl, by sto, by sto, by sto, hl1, hl2, hw1, hw2⟩

theorem unzip_never_fails {S : Ctx} {T : Ty} {μ μ' : Store} {b ps : Nat} {pcs : Cells} {e : Term}
    {q : FaultKind} (hok : StoreOk S μ) (ht : HasType S [] (.app unzipFn (.loc b)) T)
    (hb : nth? μ b = some (.record [".f0"] [some (.loc ps)]))
    (hps : nth? μ ps = some (.array pcs)) (hP : Pairs μ pcs) (hlt : pcs.length < 2 ^ 63)
    (h : Steps μ (.app unzipFn (.loc b)) μ' e) : ¬ Fault q μ' e := by
  obtain ⟨_, _, hrun, _, _, _, _, _, rfl, _⟩ := unzip_fills hb hps hP hlt S T hok ht
  exact hrun.never_fails .loc h

/-!
## `selectRange`

    selectRStep xs r k i e = if (i == e) then () else
      do { r[k] <- xs[i]; selectRStep(xs, r, k+1, i+1, e); }
    selectRange xs lo hi = do { nhi = min(length(xs), hi); nlo = min(max(0L, lo), nhi);
      r = newArray(max(nhi - nlo, 0L));
      if (length(r) > 0L) then selectRStep(xs, r, 0L, nlo, nhi) else (); return r }
-/

def minL : Term :=
  .fixfn (.ite (.op2 (.cmp .lt .long) (.proj (.var 0) ".f0") (.proj (.var 0) ".f1"))
    (.proj (.var 0) ".f0")
    (.proj (.var 0) ".f1"))

@[unfolds] theorem minL_subst (σ : Nat → Term) : minL.subst σ = minL := rfl

@[unfolds] theorem minL_rename (ξ : Nat → Nat) : minL.rename ξ = minL := rfl

theorem minL_call {μ : Store} {a : Nat} : Step μ (.app minL (.loc a)) μ
  (.ite (.op2 (.cmp .lt .long) (.proj (.loc a) ".f0") (.proj (.loc a) ".f1"))
    (.proj (.loc a) ".f0")
    (.proj (.loc a) ".f1")) :=
  Step.betaFix .loc

def maxL : Term :=
  .fixfn (.ite (.op2 (.cmp .lt .long) (.proj (.var 0) ".f0") (.proj (.var 0) ".f1"))
    (.proj (.var 0) ".f1")
    (.proj (.var 0) ".f0"))

@[unfolds] theorem maxL_subst (σ : Nat → Term) : maxL.subst σ = maxL := rfl

@[unfolds] theorem maxL_rename (ξ : Nat → Nat) : maxL.rename ξ = maxL := rfl

theorem maxL_call {μ : Store} {a : Nat} : Step μ (.app maxL (.loc a)) μ
  (.ite (.op2 (.cmp .lt .long) (.proj (.loc a) ".f0") (.proj (.loc a) ".f1"))
    (.proj (.loc a) ".f1")
    (.proj (.loc a) ".f0")) :=
  Step.betaFix .loc

def selectRStep : Term :=
  .fixfn (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f3") (.proj (.var 0) ".f4"))
    (.lit .unit)
    (.let_ (.aset .checked (.proj (.var 0) ".f1") (.proj (.var 0) ".f2") (.aidx .checked (.proj (.var 0) ".f0") (.proj (.var 0) ".f3")))
      (.let_ (.app (.var 2)
          (.argCons ".f0" (.proj (.var 1) ".f0")
            (.argCons ".f1" (.proj (.var 1) ".f1")
              (.argCons ".f2" (.app addLI
                  (.argCons ".f0" (.proj (.var 1) ".f2")
                    (.argCons ".f1" (.lit (.int 1))
                      .recNil)))
                (.argCons ".f3" (.app addLI
                    (.argCons ".f0" (.proj (.var 1) ".f3")
                      (.argCons ".f1" (.lit (.int 1))
                        .recNil)))
                  (.argCons ".f4" (.proj (.var 1) ".f4")
                    .recNil))))))
        (.lit .unit))))

@[unfolds] theorem selectRStep_subst (σ : Nat → Term) : selectRStep.subst σ = selectRStep := rfl

@[unfolds] theorem selectRStep_rename (ξ : Nat → Nat) : selectRStep.rename ξ = selectRStep := rfl

theorem selectRStep_call {μ : Store} {a : Nat} : Step μ (.app selectRStep (.loc a)) μ
  (.ite (.op2 (.cmp .eq .long) (.proj (.loc a) ".f3") (.proj (.loc a) ".f4"))
    (.lit .unit)
    (.let_ (.aset .checked (.proj (.loc a) ".f1") (.proj (.loc a) ".f2") (.aidx .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f3")))
      (.let_ (.app selectRStep
          (.argCons ".f0" (.proj (.loc a) ".f0")
            (.argCons ".f1" (.proj (.loc a) ".f1")
              (.argCons ".f2" (.app addLI
                  (.argCons ".f0" (.proj (.loc a) ".f2")
                    (.argCons ".f1" (.lit (.int 1))
                      .recNil)))
                (.argCons ".f3" (.app addLI
                    (.argCons ".f0" (.proj (.loc a) ".f3")
                      (.argCons ".f1" (.lit (.int 1))
                        .recNil)))
                  (.argCons ".f4" (.proj (.loc a) ".f4")
                    .recNil))))))
        (.lit .unit)))) :=
  Step.betaFix .loc

def selectRangeFn : Term :=
  .fixfn (.let_ (.app minL
      (.argCons ".f0" (.alen (.proj (.var 0) ".f0"))
        (.argCons ".f1" (.proj (.var 0) ".f2")
          .recNil)))
    (.let_ (.app minL
        (.argCons ".f0" (.app maxL
            (.argCons ".f0" (.lit (.long 0))
              (.argCons ".f1" (.proj (.var 1) ".f1")
                .recNil)))
          (.argCons ".f1" (.var 0)
            .recNil)))
      (.let_ (.anew (.app maxL
            (.argCons ".f0" (.op2 (.arith .sub .long) (.var 1) (.var 0))
              (.argCons ".f1" (.lit (.long 0))
                .recNil))))
        (.let_ (.ite (.op2 (.cmp .gt .long) (.alen (.var 0)) (.lit (.long 0)))
            (.app selectRStep
              (.argCons ".f0" (.proj (.var 3) ".f0")
                (.argCons ".f1" (.var 0)
                  (.argCons ".f2" (.lit (.long 0))
                    (.argCons ".f3" (.var 1)
                      (.argCons ".f4" (.var 2)
                        .recNil))))))
            (.lit .unit))
          (.var 1)))))

@[unfolds] theorem selectRangeFn_subst (σ : Nat → Term) : selectRangeFn.subst σ = selectRangeFn := rfl

@[unfolds] theorem selectRangeFn_rename (ξ : Nat → Nat) : selectRangeFn.rename ξ = selectRangeFn := rfl

theorem selectRangeFn_call {μ : Store} {a : Nat} : Step μ (.app selectRangeFn (.loc a)) μ
  (.let_ (.app minL
      (.argCons ".f0" (.alen (.proj (.loc a) ".f0"))
        (.argCons ".f1" (.proj (.loc a) ".f2")
          .recNil)))
    (.let_ (.app minL
        (.argCons ".f0" (.app maxL
            (.argCons ".f0" (.lit (.long 0))
              (.argCons ".f1" (.proj (.loc a) ".f1")
                .recNil)))
          (.argCons ".f1" (.var 0)
            .recNil)))
      (.let_ (.anew (.app maxL
            (.argCons ".f0" (.op2 (.arith .sub .long) (.var 1) (.var 0))
              (.argCons ".f1" (.lit (.long 0))
                .recNil))))
        (.let_ (.ite (.op2 (.cmp .gt .long) (.alen (.var 0)) (.lit (.long 0)))
            (.app selectRStep
              (.argCons ".f0" (.proj (.loc a) ".f0")
                (.argCons ".f1" (.var 0)
                  (.argCons ".f2" (.lit (.long 0))
                    (.argCons ".f3" (.var 1)
                      (.argCons ".f4" (.var 2)
                        .recNil))))))
            (.lit .unit))
          (.var 1))))) :=
  Step.betaFix .loc

def lmin (x y : Int64) : Int64 := if x < y then x else y
def lmax (x y : Int64) : Int64 := if x < y then y else x

theorem minL_run {μ : Store} {r : Nat} {x y : Int64}
    (h : nth? μ r = some (.record [".f0", ".f1"] [some (.lit (.long x)), some (.lit (.long y))])) :
    Steps μ (.app minL (.loc r)) μ (.lit (.long (lmin x y))) := by
  apply Steps.step minL_call
  unfold lmin
  by_cases hlt : x < y
  · rw [if_pos hlt]; stps; exact .refl
  · rw [if_neg hlt]; stps; exact .refl

theorem maxL_run {μ : Store} {r : Nat} {x y : Int64}
    (h : nth? μ r = some (.record [".f0", ".f1"] [some (.lit (.long x)), some (.lit (.long y))])) :
    Steps μ (.app maxL (.loc r)) μ (.lit (.long (lmax x y))) := by
  apply Steps.step maxL_call
  unfold lmax
  by_cases hlt : x < y
  · rw [if_pos hlt]; stps; exact .refl
  · rw [if_neg hlt]; stps; exact .refl

set_option maxHeartbeats 1000000 in
/--
`selectRStep(src, dst, d, s, e)` runs to the end with every cell of `dst`
written, when it has as many cells from `d` as `src` has from `s` to `e`, the
ones below `d` are written and nothing has been written to the rest.
-/
theorem selectRStep_fills {src dst en : Nat} {scs : Cells} (hsd : src ≠ dst)
    (hen : en ≤ scs.length) (hlt : scs.length < 2 ^ 63) (hsw : Written scs) :
    ∀ (k s d : Nat) (μ : Store) (a : Nat) (dcs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
        [some (.loc src), some (.loc dst), some (.lit (.long (Int64.ofNat d))),
          some (.lit (.long (Int64.ofNat s))), some (.lit (.long (Int64.ofNat en)))]) →
      nth? μ src = some (.array scs) → nth? μ dst = some (.array dcs) →
      s + k = en → d + k = dcs.length → dcs.length < 2 ^ 63 → FilledTo d dcs →
      Reaches μ (.app selectRStep (.loc a)) (fun μ' e' => e' = .lit .unit ∧
        ∃ dcs', nth? μ' dst = some (.array dcs') ∧ Written dcs')
  | 0, s, d, μ, a, dcs, ha, hsrc, hdst, hsk, hdk, hdl, hf => by
    have hs : s = en := by omega
    subst hs
    have hd : d = dcs.length := by omega
    subst hd
    apply Reaches.step selectRStep_call
    adv
    exact Reaches.done ⟨rfl, dcs, hdst, hf.written⟩
  | k + 1, s, d, μ, a, dcs, ha, hsrc, hdst, hsk, hdk, hdl, hf => by
    have hs63 : s < 2 ^ 63 := by omega
    have hd63 : d < 2 ^ 63 := by omega
    obtain ⟨hs0, hsn⟩ := int64_ofNat_toInt hs63
    obtain ⟨hd0, hdn⟩ := int64_ofNat_toInt hd63
    have hne : ¬ Int64.ofNat s = Int64.ofNat en := by
      intro h
      have := int64_ofNat_inj hs63 (by omega) h
      omega
    obtain ⟨v, hcell⟩ := hsw s (by omega)
    have hblank : nth? dcs d = some none := hf.2 d (Nat.le_refl _) (by omega)
    rw [← hsn] at hcell
    rw [← hdn] at hblank
    have had : a ≠ dst := ne_of_obj ha hdst (fun e => by cases e)
    apply Reaches.step selectRStep_call
    adv
    -- `dst[d] <- src[s]`
    apply Reaches.typed; intro S1 hok1
    obtain ⟨hv, A, hvA⟩ := hok1.arrCell hsrc hcell
    obtain ⟨μ1, v', hcopy, hext⟩ := copy_blank hok1 hv hvA
    apply Reaches.step (.let_ (.write hv hdst hd0 hblank hcopy))
    adv
    advcall
    adv
    advcall
    adv
    apply Reaches.let_
    · refine selectRStep_fills hsd hen hlt hsw k (s + 1) (d + 1) _ _
        (setNth dcs (Int64.ofNat d).toInt.toNat (some v')) ?_ ?_ ?_ ?_ ?_ ?_ ?_
      · rw [int64_ofNat_succ, int64_ofNat_succ]; sto
      · sto
      · sto
      · omega
      · rw [length_setNth]; omega
      · rw [length_setNth]; exact hdl
      · rw [hdn]; exact hf.set (by omega) v'
    · intro μ' e' hq
      obtain ⟨rfl, dcs', hdst', hw'⟩ := hq
      adv
      exact Reaches.done ⟨rfl, dcs', hdst', hw'⟩

/-- What `selectRange` makes of its bounds. -/
theorem selectRange_bounds (L iv ev : Int64) :
    0 ≤ (lmax (lmin L ev - lmin (lmax 0 iv) (lmin L ev)) 0).toInt ∧
    (0 < (lmax (lmin L ev - lmin (lmax 0 iv) (lmin L ev)) 0).toInt →
      0 ≤ (lmin (lmax 0 iv) (lmin L ev)).toInt ∧
      (lmin (lmax 0 iv) (lmin L ev)).toInt +
          (lmax (lmin L ev - lmin (lmax 0 iv) (lmin L ev)) 0).toInt = (lmin L ev).toInt ∧
      (lmin L ev).toInt ≤ L.toInt) := by
  have hn : (lmin L ev).toInt ≤ L.toInt := by
    unfold lmin; split
    · omega
    · rename_i h; rw [Int64.lt_iff_toInt_lt] at h; omega
  have hm : 0 ≤ (lmax 0 iv).toInt := by
    unfold lmax; split
    · rename_i h; rw [Int64.lt_iff_toInt_lt, Int64.toInt_zero] at h; omega
    · rw [Int64.toInt_zero]; omega
  generalize lmin L ev = n at *
  generalize lmax 0 iv = m at *
  by_cases hlt : m < n
  · have hi : lmin m n = m := by unfold lmin; rw [if_pos hlt]
    rw [hi]
    rw [Int64.lt_iff_toInt_lt] at hlt
    have hsub := Int64.toInt_sub_of_le n m
      (by rw [Int64.le_iff_toInt_le, Int64.toInt_zero]; exact hm)
      (by rw [Int64.le_iff_toInt_le]; omega)
    have hd : lmax (n - m) 0 = n - m := by
      unfold lmax; rw [if_neg]
      rw [Int64.lt_iff_toInt_lt, Int64.toInt_zero]; omega
    rw [hd]
    omega
  · have hi : lmin m n = n := by unfold lmin; rw [if_neg hlt]
    rw [hi, Int64.sub_self]
    have hd : lmax (0 : Int64) 0 = 0 := by unfold lmax; split <;> rfl
    rw [hd, Int64.toInt_zero]
    omega

set_option maxHeartbeats 1000000 in
/--
`selectRange(xs, i, e)`, where it is well typed, for `xs` an array with every
cell written and any `i` and `e`, runs to a new array with every cell written.
-/
theorem selectRange_fills {μ : Store} {b xs : Nat} {scs : Cells} {iv ev : Int64}
    (hb : nth? μ b = some (.record [".f0", ".f1", ".f2"]
      [some (.loc xs), some (.lit (.long iv)), some (.lit (.long ev))]))
    (hxs : nth? μ xs = some (.array scs)) (hsw : Written scs) (hlt : scs.length < 2 ^ 63) :
    Reaches μ (.app selectRangeFn (.loc b)) (fun μ' e' => ∃ r cs, e' = .loc r ∧
      nth? μ' r = some (.array cs) ∧ Written cs) := by
  obtain ⟨hL0, hLn⟩ := int64_ofNat_toInt hlt
  obtain ⟨hd0, hpos⟩ := selectRange_bounds (Int64.ofNat scs.length) iv ev
  have hpre : ∃ μ1 r, Steps μ (.app selectRangeFn (.loc b)) μ1
        (.let_ (.ite (.op2 (.cmp .gt .long)
              (.lit (.long (Int64.ofNat (List.replicate (lmax ((lmin (Int64.ofNat scs.length) ev) - (lmin (lmax 0 iv) (lmin (Int64.ofNat scs.length) ev))) 0).toInt.toNat (none : Option Term)).length)))
              (.lit (.long 0)))
            (.app selectRStep
              (.argCons ".f0" (.proj (.loc b) ".f0") (.argCons ".f1" (.loc r)
                (.argCons ".f2" (.lit (.long 0)) (.argCons ".f3" (.lit (.long (lmin (lmax 0 iv) (lmin (Int64.ofNat scs.length) ev))))
                  (.argCons ".f4" (.lit (.long (lmin (Int64.ofNat scs.length) ev))) .recNil))))))
            (.lit .unit))
          (.loc r)) ∧
      nth? μ1 r = some (.array (List.replicate (lmax ((lmin (Int64.ofNat scs.length) ev) - (lmin (lmax 0 iv) (lmin (Int64.ofNat scs.length) ev))) 0).toInt.toNat none)) ∧ Ext μ μ1 ∧
      μ.length ≤ r := by
    refine ⟨?s, ?r, ?run, ?h1, ?h2, ?h3⟩
    case run =>
      apply Steps.step selectRangeFn_call
      stps
      run minL_run
      stps
      run maxL_run
      stps
      run minL_run
      stps
      run maxL_run
      stps
      exact .refl
    case h1 => sto
    case h2 => grows
    case h3 => simp only [List.length_append]; omega
  generalize lmin (Int64.ofNat scs.length) ev = N at *
  generalize lmin (lmax 0 iv) N = I at *
  generalize lmax (N - I) 0 = D at *
  obtain ⟨μ1, r, hsteps, hr, hext, hrge⟩ := hpre
  have hDeq := int64_eq_ofNat D hd0
  have hb1 := hext.nth hb
  have hxs1 := hext.nth hxs
  have hxlt := nth?_lt _ _ _ hxs
  rw [List.length_replicate, hDeq] at hsteps
  by_cases hz : 0 < D.toInt
  · obtain ⟨hi0, hsum, hnL⟩ := hpos hz
    have hgt : (0 : Int64) < D := by
      rw [Int64.lt_iff_toInt_lt, Int64.toInt_zero]; exact hz
    have hrun : ∃ μ2 a, Steps μ1
          (.let_ (.ite (.op2 (.cmp .gt .long) (.lit (.long D)) (.lit (.long 0)))
            (.app selectRStep
              (.argCons ".f0" (.proj (.loc b) ".f0") (.argCons ".f1" (.loc r)
                (.argCons ".f2" (.lit (.long 0)) (.argCons ".f3" (.lit (.long I))
                  (.argCons ".f4" (.lit (.long N)) .recNil))))))
            (.lit .unit))
          (.loc r)) μ2 (.let_ (.app selectRStep (.loc a)) (.loc r)) ∧
        nth? μ2 a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
          [some (.loc xs), some (.loc r), some (.lit (.long 0)), some (.lit (.long I)),
            some (.lit (.long N))]) ∧ Ext μ1 μ2 := by
      refine ⟨?store2, ?args2, ?run2, ?g1, ?g2⟩
      case run2 =>
        stps
        exact .refl
      case g1 => sto
      case g2 => grows
    obtain ⟨μ2, a, hsteps2, ha, hext2⟩ := hrun
    have hn0 : 0 ≤ N.toInt := by omega
    have ha' : nth? μ2 a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
        [some (.loc xs), some (.loc r), some (.lit (.long (Int64.ofNat 0))),
          some (.lit (.long (Int64.ofNat I.toInt.toNat))),
          some (.lit (.long (Int64.ofNat N.toInt.toNat)))]) := by
      rw [int64_eq_ofNat I hi0, int64_eq_ofNat N hn0]; exact ha
    have hD63 := Int64.toInt_lt D
    apply Reaches.steps hsteps
    apply Reaches.steps hsteps2
    apply Reaches.let_ (Q1 := fun μ' e' => e' = .lit .unit ∧
      ∃ dcs', nth? μ' r = some (.array dcs') ∧ Written dcs')
    · exact selectRStep_fills (src := xs) (dst := r) (en := N.toInt.toNat) (scs := scs) (by omega)
        (by omega) hlt hsw D.toInt.toNat I.toInt.toNat 0 μ2 a _ ha' (hext2.nth hxs1)
        (hext2.nth hr) (by omega) (by rw [List.length_replicate]; omega)
        (by rw [List.length_replicate]; omega) (FilledTo.new _)
    · intro μ' e' hq
      obtain ⟨rfl, cs, hr3, hw⟩ := hq
      exact Reaches.step (.letV .lit) (Reaches.done ⟨r, cs, rfl, hr3, hw⟩)
  · have hngt : ¬ (0 : Int64) < D := by
      rw [Int64.lt_iff_toInt_lt, Int64.toInt_zero]; exact hz
    apply Reaches.steps hsteps
    refine Reaches.steps (μ1 := μ1) (e1 := .loc r) ?_ (Reaches.done ⟨r, _, rfl, hr, ?_⟩)
    · stps
      exact .refl
    · intro m hm
      rw [List.length_replicate] at hm
      omega

theorem selectRange_never_fails {S : Ctx} {T : Ty} {μ μ' : Store} {b xs : Nat} {scs : Cells}
    {iv ev : Int64} {e : Term} {q : FaultKind} (hok : StoreOk S μ)
    (ht : HasType S [] (.app selectRangeFn (.loc b)) T)
    (hb : nth? μ b = some (.record [".f0", ".f1", ".f2"]
      [some (.loc xs), some (.lit (.long iv)), some (.lit (.long ev))]))
    (hxs : nth? μ xs = some (.array scs)) (hsw : Written scs) (hlt : scs.length < 2 ^ 63)
    (h : Steps μ (.app selectRangeFn (.loc b)) μ' e) : ¬ Fault q μ' e := by
  obtain ⟨_, _, hrun, _, _, rfl, _⟩ := selectRange_fills hb hxs hsw hlt S T hok ht
  exact hrun.never_fails .loc h

/-!
## `reverse`

    selectElementsInto xs lkup i e r j s = if (i == e) then r else
      do { r[j] <- lkup(xs, i); return selectElementsInto(xs, lkup, i+1, e, r, j+s, s) }
    reverse xs = let n = size(xs) in selectElementsInto(xs, element, 0L, n, newArray(n), n-1, -1)
-/

def selectElementsInto : Term :=
  .fixfn (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f2") (.proj (.var 0) ".f3"))
    (.proj (.var 0) ".f4")
    (.let_ (.aset .checked (.proj (.var 0) ".f4") (.proj (.var 0) ".f5") (.app (.proj (.var 0) ".f1")
          (.argCons ".f0" (.proj (.var 0) ".f0")
            (.argCons ".f1" (.proj (.var 0) ".f2")
              .recNil))))
      (.app (.var 2)
        (.argCons ".f0" (.proj (.var 1) ".f0")
          (.argCons ".f1" (.proj (.var 1) ".f1")
            (.argCons ".f2" (.op2 (.arith .add .long) (.proj (.var 1) ".f2") (.lit (.long 1)))
              (.argCons ".f3" (.proj (.var 1) ".f3")
                (.argCons ".f4" (.proj (.var 1) ".f4")
                  (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.var 1) ".f5") (.proj (.var 1) ".f6"))
                    (.argCons ".f6" (.proj (.var 1) ".f6")
                      .recNil))))))))))

@[unfolds] theorem selectElementsInto_subst (σ : Nat → Term) : selectElementsInto.subst σ = selectElementsInto := rfl

@[unfolds] theorem selectElementsInto_rename (ξ : Nat → Nat) : selectElementsInto.rename ξ = selectElementsInto := rfl

theorem selectElementsInto_call {μ : Store} {a : Nat} : Step μ (.app selectElementsInto (.loc a)) μ
  (.ite (.op2 (.cmp .eq .long) (.proj (.loc a) ".f2") (.proj (.loc a) ".f3"))
    (.proj (.loc a) ".f4")
    (.let_ (.aset .checked (.proj (.loc a) ".f4") (.proj (.loc a) ".f5") (.app (.proj (.loc a) ".f1")
          (.argCons ".f0" (.proj (.loc a) ".f0")
            (.argCons ".f1" (.proj (.loc a) ".f2")
              .recNil))))
      (.app selectElementsInto
        (.argCons ".f0" (.proj (.loc a) ".f0")
          (.argCons ".f1" (.proj (.loc a) ".f1")
            (.argCons ".f2" (.op2 (.arith .add .long) (.proj (.loc a) ".f2") (.lit (.long 1)))
              (.argCons ".f3" (.proj (.loc a) ".f3")
                (.argCons ".f4" (.proj (.loc a) ".f4")
                  (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.loc a) ".f5") (.proj (.loc a) ".f6"))
                    (.argCons ".f6" (.proj (.loc a) ".f6")
                      .recNil)))))))))) :=
  Step.betaFix .loc

def elementFn : Term :=
  .fixfn (.aidx .checked (.proj (.var 0) ".f0") (.proj (.var 0) ".f1"))

@[unfolds] theorem elementFn_subst (σ : Nat → Term) : elementFn.subst σ = elementFn := rfl

@[unfolds] theorem elementFn_rename (ξ : Nat → Nat) : elementFn.rename ξ = elementFn := rfl

theorem elementFn_call {μ : Store} {a : Nat} : Step μ (.app elementFn (.loc a)) μ
  (.aidx .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f1")) :=
  Step.betaFix .loc

def reverseFn : Term :=
  .fixfn (.let_ (.alen (.proj (.var 0) ".f0"))
    (.app selectElementsInto
      (.argCons ".f0" (.proj (.var 1) ".f0")
        (.argCons ".f1" elementFn
          (.argCons ".f2" (.lit (.long 0))
            (.argCons ".f3" (.var 0)
              (.argCons ".f4" (.anew (.var 0))
                (.argCons ".f5" (.op2 (.arith .sub .long) (.var 0) (.lit (.long 1)))
                  (.argCons ".f6" (.op1 (.neg .long) (.lit (.long 1)))
                    .recNil)))))))))

@[unfolds] theorem reverseFn_subst (σ : Nat → Term) : reverseFn.subst σ = reverseFn := rfl

@[unfolds] theorem reverseFn_rename (ξ : Nat → Nat) : reverseFn.rename ξ = reverseFn := rfl

theorem reverseFn_call {μ : Store} {a : Nat} : Step μ (.app reverseFn (.loc a)) μ
  (.let_ (.alen (.proj (.loc a) ".f0"))
    (.app selectElementsInto
      (.argCons ".f0" (.proj (.loc a) ".f0")
        (.argCons ".f1" elementFn
          (.argCons ".f2" (.lit (.long 0))
            (.argCons ".f3" (.var 0)
              (.argCons ".f4" (.anew (.var 0))
                (.argCons ".f5" (.op2 (.arith .sub .long) (.var 0) (.lit (.long 1)))
                  (.argCons ".f6" (.op1 (.neg .long) (.lit (.long 1)))
                    .recNil))))))))) :=
  Step.betaFix .loc

set_option maxHeartbeats 1000000 in
/--
`selectElementsInto(xs, element, i, n, r, n-1-i, -1)` runs to `r` with every
cell written, when the cells from `n-i` are written already and nothing has
been written to the rest.
-/
theorem reverseInto_fills {xs r : Nat} {scs : Cells} (hxr : xs ≠ r) (hlt : scs.length < 2 ^ 63)
    (hsw : Written scs) :
    ∀ (k i : Nat) (μ : Store) (a : Nat) (jv : Int64) (cs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5", ".f6"]
        [some (.loc xs), some elementFn, some (.lit (.long (Int64.ofNat i))),
          some (.lit (.long (Int64.ofNat scs.length))), some (.loc r), some (.lit (.long jv)),
          some (.lit (.long (-1)))]) →
      nth? μ xs = some (.array scs) → nth? μ r = some (.array cs) →
      cs.length = scs.length → i + k = scs.length → jv.toInt + 1 + i = scs.length →
      (∀ m, m < cs.length → scs.length ≤ m + i → ∃ v, nth? cs m = some (some v)) →
      (∀ m, m + i < scs.length → nth? cs m = some none) →
      Reaches μ (.app selectElementsInto (.loc a)) (fun μ' e' => e' = .loc r ∧
        ∃ cs', nth? μ' r = some (.array cs') ∧ Written cs')
  | 0, i, μ, a, jv, cs, ha, hsrc, hr, hlen, hik, hj, hw, _ => by
    have hi : i = scs.length := by omega
    subst hi
    apply Reaches.step selectElementsInto_call
    adv
    exact Reaches.done ⟨rfl, cs, hr, fun m hm => hw m hm (by omega)⟩
  | k + 1, i, μ, a, jv, cs, ha, hsrc, hr, hlen, hik, hj, hw, hbl => by
    have hi63 : i < 2 ^ 63 := by omega
    obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
    have hne : ¬ Int64.ofNat i = Int64.ofNat scs.length := by
      intro h
      have := int64_ofNat_inj hi63 hlt h
      omega
    obtain ⟨v, hcell⟩ := hsw i (by omega)
    have hj0 : 0 ≤ jv.toInt := by omega
    have hblank : nth? cs jv.toInt.toNat = some none := hbl _ (by omega)
    rw [← hin] at hcell
    have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
    apply Reaches.step selectElementsInto_call
    adv
    advcall
    adv
    -- `r[j] <- xs[i]`
    apply Reaches.typed; intro S1 hok1
    obtain ⟨hv, A, hvA⟩ := hok1.arrCell (l := xs) (cs := scs) (by sto) hcell
    obtain ⟨μ1, v', hcopy, hext⟩ := copy_blank hok1 hv hvA
    refine Reaches.step (.let_ (.write hv (cs := cs) ?_ hj0 hblank hcopy)) ?_
    · sto
    adv
    refine reverseInto_fills hxr hlt hsw k (i + 1) _ _ (jv + -1)
      (setNth cs jv.toInt.toNat (some v')) ?_ ?_ ?_ ?_ ?_ ?_ ?_ ?_
    · rw [int64_ofNat_succ']; sto
    · sto
    · sto
    · rw [length_setNth]; exact hlen
    · omega
    · rw [int64_pred jv hj0]; omega
    · intro m hm hge
      rw [length_setNth] at hm
      by_cases hmj : m = jv.toInt.toNat
      · subst hmj; exact ⟨v', nth?_setNth_eq cs _ _ (by omega)⟩
      · rw [nth?_setNth_ne cs _ m _ hmj]; exact hw m hm (by omega)
    · intro m hm
      rw [nth?_setNth_ne cs _ m _ (by omega)]
      exact hbl m (by omega)

/--
`reverse(xs)`, where it is well typed, for `xs` an array with every cell
written, runs to a new array with every cell written.
-/
theorem reverse_fills {μ : Store} {b xs : Nat} {scs : Cells}
    (hb : nth? μ b = some (.record [".f0"] [some (.loc xs)]))
    (hxs : nth? μ xs = some (.array scs)) (hsw : Written scs) (hlt : scs.length < 2 ^ 63) :
    Reaches μ (.app reverseFn (.loc b)) (fun μ' e' => ∃ r cs, e' = .loc r ∧
      nth? μ' r = some (.array cs) ∧ Written cs) := by
  obtain ⟨hL0, hLn⟩ := int64_ofNat_toInt hlt
  have hxlt := nth?_lt _ _ _ hxs
  apply Reaches.step reverseFn_call
  adv
  refine Reaches.steps .refl ?_
  have key := reverseInto_fills (xs := xs) (r := μ.length) (Nat.ne_of_lt hxlt) hlt hsw
    scs.length 0
  rw [Int64.sub_eq_add_neg]
  intro S T hok ht
  obtain ⟨μ', e', hs, rfl, cs', hr', hw'⟩ := key _ _ _
    (List.replicate (Int64.ofNat scs.length).toInt.toNat none) (by sto) (by sto) (by sto)
    (by rw [List.length_replicate, hLn]) (by simp)
    (by rw [int64_pred _ hL0, Int64.toInt_ofNat_of_lt hlt]; omega)
    (fun m hm hge => by rw [List.length_replicate, hLn] at hm; omega)
    (fun m hm => nth?_replicate_blank _ m (by rw [hLn]; omega)) S T hok ht
  exact ⟨μ', _, hs, _, cs', rfl, hr', hw'⟩

theorem reverse_never_fails {S : Ctx} {T : Ty} {μ μ' : Store} {b xs : Nat} {scs : Cells}
    {e : Term} {q : FaultKind} (hok : StoreOk S μ) (ht : HasType S [] (.app reverseFn (.loc b)) T)
    (hb : nth? μ b = some (.record [".f0"] [some (.loc xs)]))
    (hxs : nth? μ xs = some (.array scs)) (hsw : Written scs) (hlt : scs.length < 2 ^ 63)
    (h : Steps μ (.app reverseFn (.loc b)) μ' e) : ¬ Fault q μ' e := by
  obtain ⟨_, _, hrun, _, _, rfl, _⟩ := reverse_fills hb hxs hsw hlt S T hok ht
  exact hrun.never_fails .loc h

/-!
## `range`

    rangeInto lo r i = if (i == length(r)) then r else
      do { r[i] <- lo; return rangeInto(lo+1, r, i+1) }
    range lo hi = if (lo > hi) then [] else
      let n = convert(hi - lo) + 1 in if (n > 0L) then rangeInto(lo, newArray(n), 0L) else []

The loop stops at the array's length, so what `lo + 1` and `hi - lo` come to
does not matter to it. The term is the one for `long`.
-/

def rangeInto : Term :=
  .fixfn (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f2") (.alen (.proj (.var 0) ".f1")))
    (.proj (.var 0) ".f1")
    (.let_ (.aset .checked (.proj (.var 0) ".f1") (.proj (.var 0) ".f2") (.proj (.var 0) ".f0"))
      (.app (.var 2)
        (.argCons ".f0" (.app addLI
            (.argCons ".f0" (.proj (.var 1) ".f0")
              (.argCons ".f1" (.lit (.int 1))
                .recNil)))
          (.argCons ".f1" (.proj (.var 1) ".f1")
            (.argCons ".f2" (.app addLI
                (.argCons ".f0" (.proj (.var 1) ".f2")
                  (.argCons ".f1" (.lit (.int 1))
                    .recNil)))
              .recNil))))))

@[unfolds] theorem rangeInto_subst (σ : Nat → Term) : rangeInto.subst σ = rangeInto := rfl

@[unfolds] theorem rangeInto_rename (ξ : Nat → Nat) : rangeInto.rename ξ = rangeInto := rfl

theorem rangeInto_call {μ : Store} {a : Nat} : Step μ (.app rangeInto (.loc a)) μ
  (.ite (.op2 (.cmp .eq .long) (.proj (.loc a) ".f2") (.alen (.proj (.loc a) ".f1")))
    (.proj (.loc a) ".f1")
    (.let_ (.aset .checked (.proj (.loc a) ".f1") (.proj (.loc a) ".f2") (.proj (.loc a) ".f0"))
      (.app rangeInto
        (.argCons ".f0" (.app addLI
            (.argCons ".f0" (.proj (.loc a) ".f0")
              (.argCons ".f1" (.lit (.int 1))
                .recNil)))
          (.argCons ".f1" (.proj (.loc a) ".f1")
            (.argCons ".f2" (.app addLI
                (.argCons ".f0" (.proj (.loc a) ".f2")
                  (.argCons ".f1" (.lit (.int 1))
                    .recNil)))
              .recNil)))))) :=
  Step.betaFix .loc

def rangeFn : Term :=
  .fixfn (.ite (.op2 (.cmp .gt .long) (.proj (.var 0) ".f0") (.proj (.var 0) ".f1"))
    .arrNil
    (.let_ (.app addLI
        (.argCons ".f0" (.op2 (.arith .sub .long) (.proj (.var 0) ".f1") (.proj (.var 0) ".f0"))
          (.argCons ".f1" (.lit (.int 1))
            .recNil)))
      (.ite (.op2 (.cmp .gt .long) (.var 0) (.lit (.long 0)))
        (.app rangeInto
          (.argCons ".f0" (.proj (.var 1) ".f0")
            (.argCons ".f1" (.anew (.var 0))
              (.argCons ".f2" (.lit (.long 0))
                .recNil))))
        .arrNil)))

@[unfolds] theorem rangeFn_subst (σ : Nat → Term) : rangeFn.subst σ = rangeFn := rfl

@[unfolds] theorem rangeFn_rename (ξ : Nat → Nat) : rangeFn.rename ξ = rangeFn := rfl

theorem rangeFn_call {μ : Store} {a : Nat} : Step μ (.app rangeFn (.loc a)) μ
  (.ite (.op2 (.cmp .gt .long) (.proj (.loc a) ".f0") (.proj (.loc a) ".f1"))
    .arrNil
    (.let_ (.app addLI
        (.argCons ".f0" (.op2 (.arith .sub .long) (.proj (.loc a) ".f1") (.proj (.loc a) ".f0"))
          (.argCons ".f1" (.lit (.int 1))
            .recNil)))
      (.ite (.op2 (.cmp .gt .long) (.var 0) (.lit (.long 0)))
        (.app rangeInto
          (.argCons ".f0" (.proj (.loc a) ".f0")
            (.argCons ".f1" (.anew (.var 0))
              (.argCons ".f2" (.lit (.long 0))
                .recNil))))
        .arrNil))) :=
  Step.betaFix .loc


set_option maxHeartbeats 1000000 in
/--
`rangeInto(lo, r, i)` runs to `r` with every cell written, when the cells
below `i` are written already and nothing has been written to the rest.
-/
theorem rangeInto_fills {r : Nat} :
    ∀ (k i : Nat) (lo : Int64) (μ : Store) (a : Nat) (cs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2"]
        [some (.lit (.long lo)), some (.loc r), some (.lit (.long (Int64.ofNat i)))]) →
      nth? μ r = some (.array cs) → i + k = cs.length → cs.length < 2 ^ 63 → FilledTo i cs →
      Reaches μ (.app rangeInto (.loc a)) (fun μ' e' => e' = .loc r ∧
        ∃ cs', nth? μ' r = some (.array cs') ∧ Written cs')
  | 0, i, lo, μ, a, cs, ha, hr, hik, hlt, hf => by
    have hi : i = cs.length := by omega
    subst hi
    apply Reaches.step rangeInto_call
    adv
    exact Reaches.done ⟨rfl, cs, hr, hf.written⟩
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
    apply Reaches.step rangeInto_call
    adv
    advcall
    adv
    advcall
    adv
    refine rangeInto_fills k (i + 1) (lo + Int32.toInt64 1) _ _
      (setNth cs (Int64.ofNat i).toInt.toNat (some (.lit (.long lo)))) ?_ ?_ ?_ ?_ ?_
    · rw [int64_ofNat_succ]; sto
    · sto
    · rw [length_setNth]; omega
    · rw [length_setNth]; exact hlt
    · rw [hin]; exact hf.set (by omega) _

set_option maxHeartbeats 1000000 in
/--
`range(lo, hi)`, where it is well typed, for any `lo` and `hi`, runs to a new
array with every cell written.
-/
theorem range_fills {μ : Store} {b : Nat} {lo hi : Int64}
    (hb : nth? μ b = some (.record [".f0", ".f1"]
      [some (.lit (.long lo)), some (.lit (.long hi))])) :
    Reaches μ (.app rangeFn (.loc b)) (fun μ' e' => ∃ r cs, e' = .loc r ∧
      nth? μ' r = some (.array cs) ∧ Written cs) := by
  apply Reaches.step rangeFn_call
  by_cases hgt : hi < lo
  · adv
    apply Reaches.step .mkNil
    exact Reaches.done ⟨_, [], rfl, by sto, fun m hm => absurd hm (Nat.not_lt_zero m)⟩
  · adv
    advcall
    adv
    generalize hi - lo + Int32.toInt64 1 = n
    by_cases hn : (0 : Int64) < n
    · have hn0 : 0 ≤ n.toInt := by
        rw [Int64.lt_iff_toInt_lt, Int64.toInt_zero] at hn; omega
      have hn63 := Int64.toInt_lt n
      adv
      refine Reaches.imp (rangeInto_fills (r := ?rr) n.toInt.toNat 0 lo
        _ _ (List.replicate n.toInt.toNat none) ?ga ?gr ?gk ?gl ?gf) ?gq
      case ga => sto
      case gr => sto
      case gk => rw [List.length_replicate]; omega
      case gl => rw [List.length_replicate]; omega
      case gf => exact FilledTo.new _
      case gq =>
        intro μ' e' hq
        obtain ⟨rfl, cs, hr, hw⟩ := hq
        exact ⟨_, cs, rfl, hr, hw⟩
    · adv
      apply Reaches.step .mkNil
      exact Reaches.done ⟨_, [], rfl, by sto, fun m hm => absurd hm (Nat.not_lt_zero m)⟩

theorem range_never_fails {S : Ctx} {T : Ty} {μ μ' : Store} {b : Nat} {lo hi : Int64} {e : Term}
    {q : FaultKind} (hok : StoreOk S μ) (ht : HasType S [] (.app rangeFn (.loc b)) T)
    (hb : nth? μ b = some (.record [".f0", ".f1"]
      [some (.lit (.long lo)), some (.lit (.long hi))]))
    (h : Steps μ (.app rangeFn (.loc b)) μ' e) : ¬ Fault q μ' e := by
  obtain ⟨_, _, hrun, _, _, rfl, _⟩ := range_fills hb S T hok ht
  exact hrun.never_fails .loc h

end HobbesCore
