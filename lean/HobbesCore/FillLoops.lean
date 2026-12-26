/-
More loops of the boot scripts that fill a new array, each shown to write
every cell before it hands the array back (see `Fill.lean`): `unzip`,
`selectRange` and `reverse`.

Each function is defined here as the term the compiler's exporter writes for
it, with the functions it calls named. A `_call` theorem is the step that
calls one, with the body written out, and the `_subst` and `_rename` ones say
that it has no free variables. `Run.lean` finds the steps of the runs.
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

/-- Every cell is written, with a pair of values that are stored as they are. -/
def Pairs (μ : Store) (ps : Cells) : Prop :=
  ∀ m, m < ps.length → ∃ p u w, nth? ps m = some (some (.loc p)) ∧
    nth? μ p = some (.record [".f0", ".f1"] [some u, some w]) ∧
    Value u ∧ Value w ∧ Shared μ u ∧ Shared μ w

theorem Pairs.ext {μ μ' : Store} {ps : Cells} (h : Pairs μ ps) (he : Ext μ μ') : Pairs μ' ps := by
  intro m hm
  obtain ⟨p, u, w, h1, h2, h3, h4, h5, h6⟩ := h m hm
  exact ⟨p, u, w, h1, he.nth h2, h3, h4, h5.ext he, h6.ext he⟩

theorem Pairs.setCell {μ : Store} {ps cs : Cells} {l k : Nat} {c : Option Term}
    (h : Pairs μ ps) (hl : nth? μ l = some (.array cs)) : Pairs (setCell μ l k c) ps := by
  intro m hm
  obtain ⟨p, u, w, h1, h2, h3, h4, h5, h6⟩ := h m hm
  have hp : p ≠ l := ne_of_obj h2 hl (fun e => by cases e)
  exact ⟨p, u, w, h1, by rw [nth?_setCell_ne hp]; exact h2, h3, h4, h5.setCell hl, h6.setCell hl⟩

/-- All the cells are written. -/
def Written (cs : Cells) : Prop := ∀ m, m < cs.length → ∃ v, nth? cs m = some (some v)

/-- All the cells are written, with values that are stored as they are. -/
def Elems (μ : Store) (cs : Cells) : Prop :=
  ∀ m, m < cs.length → ∃ v, nth? cs m = some (some v) ∧ Value v ∧ Shared μ v

theorem Elems.ext {μ μ' : Store} {cs : Cells} (h : Elems μ cs) (he : Ext μ μ') : Elems μ' cs := by
  intro m hm
  obtain ⟨v, h1, h2, h3⟩ := h m hm
  exact ⟨v, h1, h2, h3.ext he⟩

theorem Elems.setCell {μ : Store} {cs ds : Cells} {l k : Nat} {c : Option Term}
    (h : Elems μ cs) (hl : nth? μ l = some (.array ds)) : Elems (setCell μ l k c) cs := by
  intro m hm
  obtain ⟨v, h1, h2, h3⟩ := h m hm
  exact ⟨v, h1, h2, h3.setCell hl⟩

def unzipArgs (ps xs ys j n : Nat) : Obj :=
  .record [".f0", ".f1", ".f2", ".f3", ".f4"]
    [some (.loc ps), some (.loc xs), some (.loc ys), some (.lit (.long (Int64.ofNat j))),
      some (.lit (.long (Int64.ofNat n)))]

set_option maxHeartbeats 1000000 in
theorem unzipStep_fills {ps xs ys : Nat} {pcs : Cells} (hpx : ps ≠ xs) (hpy : ps ≠ ys)
    (hxy : ys ≠ xs) (hlt : pcs.length < 2 ^ 63) :
    ∀ (k j : Nat) (μ : Store) (a : Nat) (c1 c2 : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
        [some (.loc ps), some (.loc xs), some (.loc ys), some (.lit (.long (Int64.ofNat j))),
          some (.lit (.long (Int64.ofNat pcs.length)))]) →
      nth? μ ps = some (.array pcs) → Pairs μ pcs →
      nth? μ xs = some (.array c1) → nth? μ ys = some (.array c2) →
      c1.length = pcs.length → c2.length = pcs.length → j + k = pcs.length →
      (∀ m, m < j → ∃ v, nth? c1 m = some (some v)) →
      (∀ m, m < j → ∃ v, nth? c2 m = some (some v)) →
      ∃ μ' c1' c2', Steps μ (.app unzipStep (.loc a)) μ' (.lit .unit) ∧
        nth? μ' xs = some (.array c1') ∧ nth? μ' ys = some (.array c2') ∧
        c1'.length = pcs.length ∧ c2'.length = pcs.length ∧ Written c1' ∧ Written c2'
  | 0, j, μ, a, c1, c2, ha, hps, hP, hx, hy, hl1, hl2, hjk, hw1, hw2 => by
    have hj : j = pcs.length := by omega
    subst hj
    refine ⟨μ, c1, c2, ?_, hx, hy, hl1, hl2, fun m hm => hw1 m (hl1 ▸ hm), fun m hm => hw2 m (hl2 ▸ hm)⟩
    apply Steps.step unzipStep_call
    stps
    exact .refl
  | k + 1, j, μ, a, c1, c2, ha, hps, hP, hx, hy, hl1, hl2, hjk, hw1, hw2 => by
    have hjlt : j < pcs.length := by omega
    have hj63 : j < 2 ^ 63 := by omega
    obtain ⟨hj0, hjn⟩ := int64_ofNat_toInt hj63
    have hne : ¬ Int64.ofNat j = Int64.ofNat pcs.length := by
      intro h
      have := int64_ofNat_inj hj63 hlt h
      omega
    obtain ⟨p, u, w, hcell, hp, hu, hw, hsu, hsw⟩ := hP j hjlt
    obtain ⟨d1, hd1⟩ := nth?_of_lt c1 j (by omega)
    obtain ⟨d2, hd2⟩ := nth?_of_lt c2 j (by omega)
    rw [← hjn] at hcell hd1 hd2
    have hax : a ≠ xs := ne_of_obj ha hx (fun e => by cases e)
    have hay : a ≠ ys := ne_of_obj ha hy (fun e => by cases e)
    have hpx' : p ≠ xs := ne_of_obj hp hx (fun e => by cases e)
    have hpy' : p ≠ ys := ne_of_obj hp hy (fun e => by cases e)
    have hyx : xs ≠ ys := hxy.symm
    have hy1 : nth? (setCell μ xs (Int64.ofNat j).toInt.toNat (some u)) ys = some (.array c2) := by
      rw [nth?_setCell_ne hxy]; exact hy
    have hrun : ∃ μ3 a', Steps μ (.app unzipStep (.loc a)) μ3 (.app unzipStep (.loc a')) ∧
        nth? μ3 a' = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
          [some (.loc ps), some (.loc xs), some (.loc ys),
            some (.lit (.long (Int64.ofNat j + Int32.toInt64 1))),
            some (.lit (.long (Int64.ofNat pcs.length)))]) ∧
        nth? μ3 ps = some (.array pcs) ∧
        nth? μ3 xs = some (.array (setNth c1 (Int64.ofNat j).toInt.toNat (some u))) ∧
        nth? μ3 ys = some (.array (setNth c2 (Int64.ofNat j).toInt.toNat (some w))) ∧
        Pairs μ3 pcs := by
      refine ⟨?s, ?a', ?run, ?h1, ?h2, ?h3, ?h4, ?h5⟩
      case run =>
        apply Steps.step unzipStep_call
        stps
        apply Steps.step (by stepb)
        stps
        exact .refl
      case h1 => sto
      case h2 => sto
      case h3 => sto
      case h4 => sto
      case h5 =>
        exact ((hP.setCell hx).setCell hy1).ext (by grows)
    obtain ⟨μ3, a', hsteps, ha', hps', hx', hy', hP'⟩ := hrun
    rw [hjn] at hx' hy'
    rw [← int64_ofNat_succ] at ha'
    obtain ⟨μ', c1', c2', hrest, r1, r2, r3, r4, r5, r6⟩ :=
      unzipStep_fills hpx hpy hxy hlt k (j + 1) μ3 a' _ _ ha' hps' hP' hx' hy'
        (by rw [length_setNth]; exact hl1) (by rw [length_setNth]; exact hl2) (by omega)
        (fun m hm => by
          by_cases hmj : m = j
          · subst hmj; exact ⟨u, nth?_setNth_eq c1 m _ (by omega)⟩
          · rw [nth?_setNth_ne c1 j m _ hmj]; exact hw1 m (by omega))
        (fun m hm => by
          by_cases hmj : m = j
          · subst hmj; exact ⟨w, nth?_setNth_eq c2 m _ (by omega)⟩
          · rw [nth?_setNth_ne c2 j m _ hmj]; exact hw2 m (by omega))
    exact ⟨μ', c1', c2', hsteps.trans hrest, r1, r2, r3, r4, r5, r6⟩


/--
`unzip(ps)`, for `ps` an array of pairs of values that are stored as they
are, runs to a pair of new arrays as long as `ps`, with every cell of both
written.
-/
theorem unzip_fills {μ : Store} {b ps : Nat} {pcs : Cells}
    (hb : nth? μ b = some (.record [".f0"] [some (.loc ps)]))
    (hps : nth? μ ps = some (.array pcs)) (hP : Pairs μ pcs) (hlt : pcs.length < 2 ^ 63) :
    ∃ μ' q xs ys c1 c2, Steps μ (.app unzipFn (.loc b)) μ' (.loc q) ∧
      nth? μ' q = some (.record [".f0", ".f1"] [some (.loc xs), some (.loc ys)]) ∧
      nth? μ' xs = some (.array c1) ∧ nth? μ' ys = some (.array c2) ∧
      c1.length = pcs.length ∧ c2.length = pcs.length ∧ Written c1 ∧ Written c2 := by
  obtain ⟨hn0, hnn⟩ := int64_ofNat_toInt hlt
  have hrun : ∃ μ3 a xs ys, Steps μ (.app unzipFn (.loc b)) μ3
        (.let_ (.app unzipStep (.loc a))
          (.recCons ".f0" (.loc xs) (.recCons ".f1" (.loc ys) .recNil))) ∧
      nth? μ3 a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
        [some (.loc ps), some (.loc xs), some (.loc ys),
          some (.lit (.long 0)), some (.lit (.long (Int64.ofNat pcs.length)))]) ∧
      nth? μ3 xs = some (.array (List.replicate (Int64.ofNat pcs.length).toInt.toNat none)) ∧
      nth? μ3 ys = some (.array (List.replicate (Int64.ofNat pcs.length).toInt.toNat none)) ∧
      Ext μ μ3 ∧ xs = μ.length ∧ ys = μ.length + 1 := by
    refine ⟨?s, ?a', ?xs, ?ys, ?run, ?h1, ?h2, ?h3, ?h4, ?h5, ?h6⟩
    case run =>
      apply Steps.step unzipFn_call
      stps
      exact .refl
    case h1 => sto
    case h2 => sto
    case h3 => sto
    case h4 => grows
    case h5 => rfl
    case h6 => simp
  obtain ⟨μ3, a, xs, ys, hsteps, ha, hx, hy, hext, hxs, hys⟩ := hrun
  rw [hnn] at hx hy
  have hlen := nth?_lt _ _ _ hps
  obtain ⟨μ4, c1, c2, hloop, hx4, hy4, hl1, hl2, hw1, hw2⟩ :=
    unzipStep_fills (xs := xs) (ys := ys) (by omega) (by omega) (by omega) hlt
      pcs.length 0 μ3 a _ _ ha (hext.nth hps) (hP.ext hext) hx hy (by simp) (by simp) (by simp)
      (fun m hm => absurd hm (Nat.not_lt_zero m)) (fun m hm => absurd hm (Nat.not_lt_zero m))
  refine ⟨?t, ?q, xs, ys, c1, c2, ?end_, ?k1, ?k2, ?k3, hl1, hl2, hw1, hw2⟩
  case end_ =>
    refine hsteps.trans (hloop.let_.trans ?_)
    stps
    exact .refl
  case k1 => sto
  case k2 => sto
  case k3 => sto

theorem unzip_never_fails {μ μ' : Store} {b ps : Nat} {pcs : Cells} {e : Term} {q : FaultKind}
    (hb : nth? μ b = some (.record [".f0"] [some (.loc ps)]))
    (hps : nth? μ ps = some (.array pcs)) (hP : Pairs μ pcs) (hlt : pcs.length < 2 ^ 63)
    (h : Steps μ (.app unzipFn (.loc b)) μ' e) : ¬ Fault q μ' e := by
  obtain ⟨_, _, _, _, _, _, hrun, _⟩ := unzip_fills hb hps hP hlt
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
`selectRStep(src, dst, i, s, e)` runs to the end with the cells of `dst` from
`i` written, when it has as many cells from `i` as `src` has from `s` to `e`.
-/
theorem selectRStep_fills {src dst en : Nat} {scs : Cells} (hsd : src ≠ dst)
    (hen : en ≤ scs.length) (hlt : scs.length < 2 ^ 63) :
    ∀ (k s d : Nat) (μ : Store) (a : Nat) (dcs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
        [some (.loc src), some (.loc dst), some (.lit (.long (Int64.ofNat d))),
          some (.lit (.long (Int64.ofNat s))), some (.lit (.long (Int64.ofNat en)))]) →
      nth? μ src = some (.array scs) → Elems μ scs → nth? μ dst = some (.array dcs) →
      s + k = en → d + k = dcs.length → dcs.length < 2 ^ 63 →
      (∀ m, m < d → ∃ v, nth? dcs m = some (some v)) →
      ∃ μ' dcs', Steps μ (.app selectRStep (.loc a)) μ' (.lit .unit) ∧
        nth? μ' dst = some (.array dcs') ∧ dcs'.length = dcs.length ∧ Written dcs'
  | 0, s, d, μ, a, dcs, ha, hsrc, hE, hdst, hsk, hdk, hdl, hw => by
    have hs : s = en := by omega
    subst hs
    refine ⟨μ, dcs, ?_, hdst, rfl, fun m hm => hw m (by omega)⟩
    apply Steps.step selectRStep_call
    stps
    exact .refl
  | k + 1, s, d, μ, a, dcs, ha, hsrc, hE, hdst, hsk, hdk, hdl, hw => by
    have hs63 : s < 2 ^ 63 := by omega
    have hd63 : d < 2 ^ 63 := by omega
    obtain ⟨hs0, hsn⟩ := int64_ofNat_toInt hs63
    obtain ⟨hd0, hdn⟩ := int64_ofNat_toInt hd63
    have hne : ¬ Int64.ofNat s = Int64.ofNat en := by
      intro h
      have := int64_ofNat_inj hs63 (by omega) h
      omega
    obtain ⟨v, hcell, hv, hsv⟩ := hE s (by omega)
    obtain ⟨d0, hd0'⟩ := nth?_of_lt dcs d (by omega)
    rw [← hsn] at hcell
    rw [← hdn] at hd0'
    have had : a ≠ dst := ne_of_obj ha hdst (fun e => by cases e)
    have hrun : ∃ μ3 a', Steps μ (.app selectRStep (.loc a)) μ3
          (.let_ (.app selectRStep (.loc a')) (.lit .unit)) ∧
        nth? μ3 a' = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
          [some (.loc src), some (.loc dst),
            some (.lit (.long (Int64.ofNat d + Int32.toInt64 1))),
            some (.lit (.long (Int64.ofNat s + Int32.toInt64 1))),
            some (.lit (.long (Int64.ofNat en)))]) ∧
        nth? μ3 src = some (.array scs) ∧
        nth? μ3 dst = some (.array (setNth dcs (Int64.ofNat d).toInt.toNat (some v))) ∧
        Elems μ3 scs := by
      refine ⟨?s, ?a', ?run, ?h1, ?h2, ?h3, ?h4⟩
      case run =>
        apply Steps.step selectRStep_call
        stps
        apply Steps.step (by stepb)
        stps
        apply Steps.step (by stepb)
        stps
        exact .refl
      case h1 => sto
      case h2 => sto
      case h3 => sto
      case h4 => exact (hE.setCell hdst).ext (by grows)
    obtain ⟨μ3, a', hsteps, ha', hsrc', hdst', hE'⟩ := hrun
    rw [hdn] at hdst'
    rw [← int64_ofNat_succ, ← int64_ofNat_succ] at ha'
    obtain ⟨μ', dcs', hrest, r1, r2, r3⟩ :=
      selectRStep_fills hsd hen hlt k (s + 1) (d + 1) μ3 a' _ ha' hsrc' hE' hdst' (by omega)
        (by rw [length_setNth]; omega) (by rw [length_setNth]; exact hdl)
        (fun m hm => by
          by_cases hmd : m = d
          · subst hmd; exact ⟨v, nth?_setNth_eq dcs m _ (by omega)⟩
          · rw [nth?_setNth_ne dcs d m _ hmd]; exact hw m (by omega))
    refine ⟨μ', dcs', hsteps.trans (hrest.let_.trans (.step (.letV .lit) .refl)), r1, ?_, r3⟩
    rw [r2, length_setNth]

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
`selectRange(xs, i, e)`, for `xs` an array of values that are stored as they
are and any `i` and `e`, runs to a new array with every cell written.
-/
theorem selectRange_fills {μ : Store} {b xs : Nat} {scs : Cells} {iv ev : Int64}
    (hb : nth? μ b = some (.record [".f0", ".f1", ".f2"]
      [some (.loc xs), some (.lit (.long iv)), some (.lit (.long ev))]))
    (hxs : nth? μ xs = some (.array scs)) (hE : Elems μ scs) (hlt : scs.length < 2 ^ 63) :
    ∃ μ' r cs, Steps μ (.app selectRangeFn (.loc b)) μ' (.loc r) ∧
      nth? μ' r = some (.array cs) ∧ Written cs := by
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
    obtain ⟨μ3, cs, hloop, hr3, _, hw⟩ :=
      selectRStep_fills (src := xs) (dst := r) (en := N.toInt.toNat) (scs := scs) (by omega)
        (by omega) hlt D.toInt.toNat I.toInt.toNat 0 μ2 a _ ha' (hext2.nth hxs1)
        ((hE.ext hext).ext hext2) (hext2.nth hr) (by omega) (by simp)
        (by rw [List.length_replicate]; omega)
        (fun m hm => absurd hm (Nat.not_lt_zero m))
    exact ⟨μ3, r, cs, hsteps.trans (hsteps2.trans (hloop.let_.trans (.step (.letV .lit) .refl))),
      hr3, hw⟩
  · have hngt : ¬ (0 : Int64) < D := by
      rw [Int64.lt_iff_toInt_lt, Int64.toInt_zero]; exact hz
    refine ⟨μ1, r, _, hsteps.trans ?_, hr, ?_⟩
    · stps
      exact .refl
    · intro m hm
      rw [List.length_replicate] at hm
      omega

theorem selectRange_never_fails {μ μ' : Store} {b xs : Nat} {scs : Cells} {iv ev : Int64}
    {e : Term} {q : FaultKind}
    (hb : nth? μ b = some (.record [".f0", ".f1", ".f2"]
      [some (.loc xs), some (.lit (.long iv)), some (.lit (.long ev))]))
    (hxs : nth? μ xs = some (.array scs)) (hE : Elems μ scs) (hlt : scs.length < 2 ^ 63)
    (h : Steps μ (.app selectRangeFn (.loc b)) μ' e) : ¬ Fault q μ' e := by
  obtain ⟨_, _, _, hrun, _⟩ := selectRange_fills hb hxs hE hlt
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
cell written, when the cells from `n-i` are written already.
-/
theorem reverseInto_fills {xs r : Nat} {scs : Cells} (hxr : xs ≠ r) (hlt : scs.length < 2 ^ 63) :
    ∀ (k i : Nat) (μ : Store) (a : Nat) (jv : Int64) (cs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5", ".f6"]
        [some (.loc xs), some elementFn, some (.lit (.long (Int64.ofNat i))),
          some (.lit (.long (Int64.ofNat scs.length))), some (.loc r), some (.lit (.long jv)),
          some (.lit (.long (-1)))]) →
      nth? μ xs = some (.array scs) → Elems μ scs → nth? μ r = some (.array cs) →
      cs.length = scs.length → i + k = scs.length → jv.toInt + 1 + i = scs.length →
      (∀ m, m < cs.length → scs.length ≤ m + i → ∃ v, nth? cs m = some (some v)) →
      ∃ μ' cs', Steps μ (.app selectElementsInto (.loc a)) μ' (.loc r) ∧
        nth? μ' r = some (.array cs') ∧ Written cs'
  | 0, i, μ, a, jv, cs, ha, hsrc, hE, hr, hlen, hik, hj, hw => by
    have hi : i = scs.length := by omega
    subst hi
    refine ⟨μ, cs, ?_, hr, fun m hm => hw m hm (by omega)⟩
    apply Steps.step selectElementsInto_call
    stps
    exact .refl
  | k + 1, i, μ, a, jv, cs, ha, hsrc, hE, hr, hlen, hik, hj, hw => by
    have hi63 : i < 2 ^ 63 := by omega
    obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
    have hne : ¬ Int64.ofNat i = Int64.ofNat scs.length := by
      intro h
      have := int64_ofNat_inj hi63 hlt h
      omega
    obtain ⟨v, hcell, hv, hsv⟩ := hE i (by omega)
    have hj0 : 0 ≤ jv.toInt := by omega
    obtain ⟨d0, hd0⟩ := nth?_of_lt cs jv.toInt.toNat (by omega)
    rw [← hin] at hcell
    have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
    have hrun : ∃ μ3 a', Steps μ (.app selectElementsInto (.loc a)) μ3
          (.app selectElementsInto (.loc a')) ∧
        nth? μ3 a' = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5", ".f6"]
          [some (.loc xs), some elementFn, some (.lit (.long (Int64.ofNat i + 1))),
            some (.lit (.long (Int64.ofNat scs.length))), some (.loc r),
            some (.lit (.long (jv + -1))), some (.lit (.long (-1)))]) ∧
        nth? μ3 xs = some (.array scs) ∧
        nth? μ3 r = some (.array (setNth cs jv.toInt.toNat (some v))) ∧
        Elems μ3 scs := by
      refine ⟨?s, ?a', ?run, ?h1, ?h2, ?h3, ?h4⟩
      case run =>
        apply Steps.step selectElementsInto_call
        stps
        call
        stps
        exact .refl
      case h1 => sto
      case h2 => sto
      case h3 => sto
      case h4 =>
        apply Elems.ext
        case he =>
          exact (((((((Ext.refl.append _).append _).append _).append _).append _).append _).append _).append _
        apply Elems.setCell
        · exact hE.ext (by grows)
        · sto
    obtain ⟨μ3, a', hsteps, ha', hsrc', hr', hE'⟩ := hrun
    rw [← int64_ofNat_succ'] at ha'
    obtain ⟨μ', cs', hrest, r1, r2⟩ :=
      reverseInto_fills hxr hlt k (i + 1) μ3 a' (jv + -1) _ ha' hsrc' hE' hr'
        (by rw [length_setNth]; exact hlen) (by omega) (by rw [int64_pred jv hj0]; omega)
        (fun m hm hge => by
          rw [length_setNth] at hm
          by_cases hmj : m = jv.toInt.toNat
          · subst hmj; exact ⟨v, nth?_setNth_eq cs _ _ (by omega)⟩
          · rw [nth?_setNth_ne cs _ m _ hmj]; exact hw m hm (by omega))
    exact ⟨μ', cs', hsteps.trans hrest, r1, r2⟩

/--
`reverse(xs)`, for `xs` an array of values that are stored as they are, runs
to a new array with every cell written.
-/
theorem reverse_fills {μ : Store} {b xs : Nat} {scs : Cells}
    (hb : nth? μ b = some (.record [".f0"] [some (.loc xs)]))
    (hxs : nth? μ xs = some (.array scs)) (hE : Elems μ scs) (hlt : scs.length < 2 ^ 63) :
    ∃ μ' r cs, Steps μ (.app reverseFn (.loc b)) μ' (.loc r) ∧
      nth? μ' r = some (.array cs) ∧ Written cs := by
  obtain ⟨hL0, hLn⟩ := int64_ofNat_toInt hlt
  have hrun : ∃ μ1 a r, Steps μ (.app reverseFn (.loc b)) μ1 (.app selectElementsInto (.loc a)) ∧
      nth? μ1 a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5", ".f6"]
        [some (.loc xs), some elementFn, some (.lit (.long 0)),
          some (.lit (.long (Int64.ofNat scs.length))), some (.loc r),
          some (.lit (.long (Int64.ofNat scs.length - 1))), some (.lit (.long (-1)))]) ∧
      nth? μ1 r = some (.array (List.replicate (Int64.ofNat scs.length).toInt.toNat none)) ∧
      Ext μ μ1 ∧ r = μ.length := by
    refine ⟨?s, ?args, ?r, ?run, ?h1, ?h2, ?h3, ?h4⟩
    case run =>
      apply Steps.step reverseFn_call
      stps
      exact .refl
    case h1 => sto
    case h2 => sto
    case h3 => grows
    case h4 => rfl
  obtain ⟨μ1, a, r, hsteps, ha, hr, hext, hrl⟩ := hrun
  rw [hLn] at hr
  rw [Int64.sub_eq_add_neg] at ha
  have hxlt := nth?_lt _ _ _ hxs
  obtain ⟨μ', cs, hloop, r1, r2⟩ :=
    reverseInto_fills (xs := xs) (r := r) (by omega) hlt scs.length 0 μ1 a _ _ ha
      (hext.nth hxs) (hE.ext hext) hr (by simp) (by simp)
      (by rw [int64_pred _ hL0, Int64.toInt_ofNat_of_lt hlt]; omega)
      (fun m hm hge => by rw [List.length_replicate] at hm; omega)
  exact ⟨μ', r, cs, hsteps.trans hloop, r1, r2⟩

theorem reverse_never_fails {μ μ' : Store} {b xs : Nat} {scs : Cells} {e : Term} {q : FaultKind}
    (hb : nth? μ b = some (.record [".f0"] [some (.loc xs)]))
    (hxs : nth? μ xs = some (.array scs)) (hE : Elems μ scs) (hlt : scs.length < 2 ^ 63)
    (h : Steps μ (.app reverseFn (.loc b)) μ' e) : ¬ Fault q μ' e := by
  obtain ⟨_, _, _, hrun, _⟩ := reverse_fills hb hxs hE hlt
  exact hrun.never_fails .loc h

end HobbesCore
