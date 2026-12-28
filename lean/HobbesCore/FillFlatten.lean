/-
The arrays of a list, one after another: `alflatten(xss)`.

    lfoldlC f s xs = case unroll(xs) of
      |0:_=s, 1:p=lfoldlC(f, unpack c=f in (c.0(c.1, s, p.0)), p.1)|
    copyFrom dst i src j = copyRange(dst, i, src, j, length(src))
    copy dst i src = copyFrom(dst, i, src, 0L)
    alflatten xss =
      let n  = lfoldl(\s xs.s+length(xs), 0L, xss);
          xs = newArray(n);
          _  = lfoldlC(\i nxs.let _ = copy(xs, i, nxs) in (i+length(nxs)), 0L, xss)
      in xs

The new array is sized by one fold over the list, and filled by a second fold
that reads each length again. Nothing between the two changes a length or the
list, so the cells the second fold writes are the cells there are.
-/
import HobbesCore.FillConcat

namespace HobbesCore

def lfoldlCFn : Term :=
  .fixfn (.vcase (.unroll (.proj (.var 0) ".f2")) ".f0"
    (.proj (.var 1) ".f1")
    (.vcase (.var 0) ".f1"
      (.app (.var 3)
        (.argCons ".f0" (.proj (.var 2) ".f0")
          (.argCons ".f1" (.unpack (.proj (.var 2) ".f0")
              (.app (.proj (.var 0) ".f0")
                (.argCons ".f0" (.proj (.var 0) ".f1")
                  (.argCons ".f1" (.proj (.var 3) ".f1")
                    (.argCons ".f2" (.proj (.var 1) ".f0")
                      .recNil)))))
            (.argCons ".f2" (.proj (.var 0) ".f1")
              .recNil))))
      (.absurd (.var 0))))

@[unfolds] theorem lfoldlCFn_subst (σ : Nat → Term) : lfoldlCFn.subst σ = lfoldlCFn := rfl

@[unfolds] theorem lfoldlCFn_rename (ξ : Nat → Nat) : lfoldlCFn.rename ξ = lfoldlCFn := rfl

theorem lfoldlCFn_call {μ : Store} {a : Nat} : Step μ (.app lfoldlCFn (.loc a)) μ
  (.vcase (.unroll (.proj (.loc a) ".f2")) ".f0"
    (.proj (.loc a) ".f1")
    (.vcase (.var 0) ".f1"
      (.app lfoldlCFn
        (.argCons ".f0" (.proj (.loc a) ".f0")
          (.argCons ".f1" (.unpack (.proj (.loc a) ".f0")
              (.app (.proj (.var 0) ".f0")
                (.argCons ".f0" (.proj (.var 0) ".f1")
                  (.argCons ".f1" (.proj (.loc a) ".f1")
                    (.argCons ".f2" (.proj (.var 1) ".f0")
                      .recNil)))))
            (.argCons ".f2" (.proj (.var 0) ".f1")
              .recNil))))
      (.absurd (.var 0)))) :=
  Step.betaFix .loc

def copyFromFn : Term :=
  .fixfn (.app copyRangeFn
    (.argCons ".f0" (.proj (.var 0) ".f0")
      (.argCons ".f1" (.proj (.var 0) ".f1")
        (.argCons ".f2" (.proj (.var 0) ".f2")
          (.argCons ".f3" (.proj (.var 0) ".f3")
            (.argCons ".f4" (.alen (.proj (.var 0) ".f2"))
              .recNil))))))

@[unfolds] theorem copyFromFn_subst (σ : Nat → Term) : copyFromFn.subst σ = copyFromFn := rfl

@[unfolds] theorem copyFromFn_rename (ξ : Nat → Nat) : copyFromFn.rename ξ = copyFromFn := rfl

theorem copyFromFn_call {μ : Store} {a : Nat} : Step μ (.app copyFromFn (.loc a)) μ
  (.app copyRangeFn
    (.argCons ".f0" (.proj (.loc a) ".f0")
      (.argCons ".f1" (.proj (.loc a) ".f1")
        (.argCons ".f2" (.proj (.loc a) ".f2")
          (.argCons ".f3" (.proj (.loc a) ".f3")
            (.argCons ".f4" (.alen (.proj (.loc a) ".f2"))
              .recNil)))))) :=
  Step.betaFix .loc

def copyFn : Term :=
  .fixfn (.app copyFromFn
    (.argCons ".f0" (.proj (.var 0) ".f0")
      (.argCons ".f1" (.proj (.var 0) ".f1")
        (.argCons ".f2" (.proj (.var 0) ".f2")
          (.argCons ".f3" (.lit (.long 0))
            .recNil)))))

@[unfolds] theorem copyFn_subst (σ : Nat → Term) : copyFn.subst σ = copyFn := rfl

@[unfolds] theorem copyFn_rename (ξ : Nat → Nat) : copyFn.rename ξ = copyFn := rfl

theorem copyFn_call {μ : Store} {a : Nat} : Step μ (.app copyFn (.loc a)) μ
  (.app copyFromFn
    (.argCons ".f0" (.proj (.loc a) ".f0")
      (.argCons ".f1" (.proj (.loc a) ".f1")
        (.argCons ".f2" (.proj (.loc a) ".f2")
          (.argCons ".f3" (.lit (.long 0))
            .recNil))))) :=
  Step.betaFix .loc

def alflattenFn : Term :=
  .fixfn (.let_ (.app lfoldlFn
      (.argCons ".f0" (.lam (.let_ (.proj (.var 0) ".f0")
            (.let_ (.proj (.var 1) ".f1")
              (.op2 (.arith .add .long) (.var 1) (.alen (.var 0))))))
        (.argCons ".f1" (.lit (.long 0))
          (.argCons ".f2" (.proj (.var 0) ".f0")
            .recNil))))
    (.let_ (.anew (.var 0))
      (.let_ (.app lfoldlCFn
          (.argCons ".f0" (.pack (.recCons ".f0" (.lam (.let_ (.proj (.proj (.var 0) ".f0") ".f0")
                    (.let_ (.proj (.var 1) ".f1")
                      (.let_ (.proj (.var 2) ".f2")
                        (.let_ (.app copyFn
                          (.argCons ".f0" (.var 2)
                          (.argCons ".f1" (.var 1)
                          (.argCons ".f2" (.var 0)
                          .recNil))))
                          (.op2 (.arith .add .long) (.var 2) (.alen (.var 1)))))))) (.recCons ".f1" (.recCons ".f0" (.var 0) .recNil) .recNil)))
            (.argCons ".f1" (.lit (.long 0))
              (.argCons ".f2" (.proj (.var 2) ".f0")
                .recNil))))
        (.var 1))))

@[unfolds] theorem alflattenFn_subst (σ : Nat → Term) : alflattenFn.subst σ = alflattenFn := rfl

@[unfolds] theorem alflattenFn_rename (ξ : Nat → Nat) : alflattenFn.rename ξ = alflattenFn := rfl

theorem alflattenFn_call {μ : Store} {a : Nat} : Step μ (.app alflattenFn (.loc a)) μ
  (.let_ (.app lfoldlFn
      (.argCons ".f0" (.lam (.let_ (.proj (.var 0) ".f0")
            (.let_ (.proj (.var 1) ".f1")
              (.op2 (.arith .add .long) (.var 1) (.alen (.var 0))))))
        (.argCons ".f1" (.lit (.long 0))
          (.argCons ".f2" (.proj (.loc a) ".f0")
            .recNil))))
    (.let_ (.anew (.var 0))
      (.let_ (.app lfoldlCFn
          (.argCons ".f0" (.pack (.recCons ".f0" (.lam (.let_ (.proj (.proj (.var 0) ".f0") ".f0")
                    (.let_ (.proj (.var 1) ".f1")
                      (.let_ (.proj (.var 2) ".f2")
                        (.let_ (.app copyFn
                          (.argCons ".f0" (.var 2)
                          (.argCons ".f1" (.var 1)
                          (.argCons ".f2" (.var 0)
                          .recNil))))
                          (.op2 (.arith .add .long) (.var 2) (.alen (.var 1)))))))) (.recCons ".f1" (.recCons ".f0" (.var 0) .recNil) .recNil)))
            (.argCons ".f1" (.lit (.long 0))
              (.argCons ".f2" (.proj (.loc a) ".f0")
                .recNil))))
        (.var 1)))) :=
  Step.betaFix .loc


/-- What the first fold of `alflatten` folds with: the sum so far and the length of an array. -/
@[reducible] def addLenLam : Term :=
  .lam (.let_ (.proj (.var 0) ".f0")
    (.let_ (.proj (.var 1) ".f1")
      (.op2 (.arith .add .long) (.var 1) (.alen (.var 0)))))

/-- What the second fold of `alflatten` folds with: copy an array to where the
last one ended, and say where this one ends. -/
@[reducible] def copyLam : Term :=
  .lam (.let_ (.proj (.proj (.var 0) ".f0") ".f0")
    (.let_ (.proj (.var 1) ".f1")
      (.let_ (.proj (.var 2) ".f2")
        (.let_ (.app copyFn
          (.argCons ".f0" (.var 2)
          (.argCons ".f1" (.var 1)
          (.argCons ".f2" (.var 0)
          .recNil))))
          (.op2 (.arith .add .long) (.var 2) (.alen (.var 1)))))))

/-- The sum of a list of lengths. -/
def total : List Nat → Nat
  | [] => 0
  | n :: ns => n + total ns

/--
`ListRows μ B t ns`: the value `t` is a list of arrays in the store `μ`, each
with every cell written, and `ns` are their lengths. Every object of the list
is at an address below `B`.
-/
inductive ListRows (μ : Store) (B : Nat) : Term → List Nat → Prop
  | nil {p : Nat} {v : Term} : p < B → nth? μ p = some (.variant ".f0" v) →
      ListRows μ B (.roll (.loc p)) []
  | cons {p r x n : Nat} {c : Cells} {t : Term} {ns : List Nat} :
      p < B → r < B → x < B →
      nth? μ p = some (.variant ".f1" (.loc r)) →
      nth? μ r = some (.record [".f0", ".f1"] [some (.loc x), some t]) →
      nth? μ x = some (.array c) → Written c → c.length = n → ListRows μ B t ns →
      ListRows μ B (.roll (.loc p)) (n :: ns)

theorem ListRows.value {μ : Store} {B : Nat} {t : Term} {ns : List Nat}
    (h : ListRows μ B t ns) : Value t := by
  cases h <;> exact .roll .loc

/-- A list of arrays is still one in a store that has every object of the old one below `B`. -/
theorem ListRows.keep {μ μ' : Store} {B : Nat} {t : Term} {ns : List Nat}
    (h : ListRows μ B t ns)
    (hk : ∀ l o, l < B → nth? μ l = some o → nth? μ' l = some o) : ListRows μ' B t ns := by
  induction h with
  | nil hpB hp => exact .nil hpB (hk _ _ hpB hp)
  | cons hpB hrB hxB hp hr hx hcw hcl _ ih =>
    exact .cons hpB hrB hxB (hk _ _ hpB hp) (hk _ _ hrB hr) (hk _ _ hxB hx) hcw hcl ih

set_option maxHeartbeats 2000000 in
/-- `lfoldl(\s xs.s+length(xs), s, xss)` runs to `s` and the sum of the lengths. -/
theorem lfoldlLen_runs {B : Nat} : ∀ (ns : List Nat) (μ : Store) (t : Term) (a : Nat) (s : Int64),
    ListRows μ B t ns →
    nth? μ a = some (.record [".f0", ".f1", ".f2"]
      [some addLenLam, some (.lit (.long s)), some t]) →
    Reaches μ (.app lfoldlFn (.loc a)) (fun μ' e' =>
      e' = .lit (.long (s + Int64.ofNat (total ns))) ∧ Ext μ μ') := by
  intro ns
  induction ns with
  | nil =>
    intro μ t a s hl ha
    cases hl with
    | nil hpB hp =>
      apply Reaches.step lfoldlFn_call
      adv
      exact Reaches.done ⟨by simp [total], .refl⟩
  | cons n ns ih =>
    intro μ t a s hl ha
    cases hl with
    | cons hpB hrB hxB hp hr hx hcw hcl hl =>
      have htv := hl.value
      apply Reaches.step lfoldlFn_call
      adv
      refine Reaches.imp (ih _ _ _ (s + Int64.ofNat n)
        (hl.keep (fun l o _ h => by sto)) (by subst hcl; sto)) ?_
      intro μ' e' hq
      obtain ⟨rfl, hx'⟩ := hq
      exact ⟨by simp only [total]; rw [Int64.ofNat_add, Int64.add_assoc],
        Ext.trans (by grows) hx'⟩

set_option maxHeartbeats 2000000 in
/--
`copy(ys, j, x)` for `x` an array with every cell written writes the cells of
`ys` from `j`, one for each cell of `x`, and leaves every other object as it
was.
-/
theorem copy_runs {μ : Store} {m ys x j : Nat} {c cs : Cells}
    (hm : nth? μ m = some (.record [".f0", ".f1", ".f2"]
      [some (.loc ys), some (.lit (.long (Int64.ofNat j))), some (.loc x)]))
    (hx : nth? μ x = some (.array c)) (hys : nth? μ ys = some (.array cs)) (hxy : x ≠ ys)
    (hcw : Written c) (hc63 : c.length < 2 ^ 63) (hjk : j + c.length ≤ cs.length)
    (hlt : cs.length < 2 ^ 63) (hfill : FilledTo j cs) :
    Reaches μ (.app copyFn (.loc m)) (fun μ' e' => e' = .lit .unit ∧
      (∃ cs', nth? μ' ys = some (.array cs') ∧ cs'.length = cs.length ∧
        FilledTo (j + c.length) cs') ∧
      ∀ l o, l ≠ ys → nth? μ l = some o → nth? μ' l = some o) := by
  apply Reaches.step copyFn_call
  adv
  apply Reaches.step copyFromFn_call
  adv
  refine Reaches.imp (copyRange_runs (R := fun _ => False) hxy hcw hc63 c.length 0 j _ _ cs
    (by sto) (by sto) (by sto) (by omega) (by omega) hlt hfill) ?_
  intro μ' e' hq
  rcases hq with ⟨rfl, _, hcs, hfr, _⟩ | ⟨_, hbig⟩
  · exact ⟨rfl, hcs, fun l o hl h => hfr l o hl (by sto)⟩
  · omega

set_option maxHeartbeats 8000000 in
/--
The second fold of `alflatten`, from `j`, where `ys` has a cell for each cell
of the arrays still to copy after the first `j`, those below `j` are written
and nothing has been written to the rest: it ends with every cell written.
-/
theorem lfoldlCopy_runs {B ys cl env : Nat} (hyb : B ≤ ys) :
    ∀ (ns : List Nat) (μ : Store) (t : Term) (a j : Nat) (cs : Cells),
      ListRows μ B t ns →
      nth? μ a = some (.record [".f0", ".f1", ".f2"]
        [some (.pack (.loc cl)), some (.lit (.long (Int64.ofNat j))), some t]) →
      nth? μ cl = some (.record [".f0", ".f1"] [some copyLam, some (.loc env)]) →
      nth? μ env = some (.record [".f0"] [some (.loc ys)]) →
      nth? μ ys = some (.array cs) → j + total ns = cs.length → cs.length < 2 ^ 63 →
      FilledTo j cs →
      Reaches μ (.app lfoldlCFn (.loc a)) (fun μ' e' => (∃ s, e' = .lit (.long s)) ∧
        ∃ cs', nth? μ' ys = some (.array cs') ∧ Written cs') := by
  intro ns
  induction ns with
  | nil =>
    intro μ t a j cs hl ha hcl henv hys hlen hlt hfill
    cases hl with
    | nil hpB hp =>
      have hj : j = cs.length := by simpa [total] using hlen
      subst hj
      apply Reaches.step lfoldlCFn_call
      adv
      exact Reaches.done ⟨⟨_, rfl⟩, cs, hys, hfill.written⟩
  | cons n ns ih =>
    intro μ t a j cs hl ha hcl henv hys hlen hlt hfill
    cases hl with
    | @cons p r x _ c t _ hpB hrB hxB hp hr hx hcw hcn hl =>
      subst hcn
      have htv := hl.value
      simp only [total] at hlen
      have hay : a ≠ ys := ne_of_obj ha hys (fun e => by cases e)
      have hcy : cl ≠ ys := ne_of_obj hcl hys (fun e => by cases e)
      have hey : env ≠ ys := ne_of_obj henv hys (fun e => by cases e)
      have hpy : p ≠ ys := by omega
      have hry : r ≠ ys := by omega
      have hxy : x ≠ ys := by omega
      apply Reaches.step lfoldlCFn_call
      adv
      refine Reaches.ctx
        (C := fun u => .app lfoldlCFn (.argCons ".f0" (.pack (.loc cl)) (.argCons ".f1"
          (.let_ u (.op2 (.arith .add .long) (.lit (.long (Int64.ofNat j))) (.alen (.loc x))))
          (.argCons ".f2" (.proj (.loc r) ".f1") .recNil))))
        ((EvalCtx.appR .fixfn).comp ((EvalCtx.argConsR ".f0" (.pack .loc)).comp
          ((EvalCtx.argConsL ".f1" _).comp (EvalCtx.let_ _))))
        (copy_runs (c := c) (cs := cs) (j := j) (x := x) (ys := ys) (by sto) (by sto) (by sto)
          hxy hcw (by omega) (by omega) hlt hfill) ?_
      intro μ' e' hq
      obtain ⟨rfl, ⟨cs', hys', hlen', hfill'⟩, hfr⟩ := hq
      have ha' := hfr a _ hay (by sto)
      have hcl' := hfr cl _ hcy (by sto)
      have henv' := hfr env _ hey (by sto)
      have hr' := hfr r _ hry (by sto)
      have hx' := hfr x _ hxy (by sto)
      have hl' : ListRows μ' B t ns :=
        hl.keep (fun l o hl h => hfr l o (by omega) (by sto))
      adv
      refine ih _ t _ (j + c.length) cs' (hl'.keep (fun l o hl h => by sto)) ?_ ?_ ?_ ?_ ?_ ?_ ?_
      · rw [Int64.ofNat_add]; sto
      · sto
      · sto
      · sto
      · rw [hlen']; omega
      · rw [hlen']; exact hlt
      · exact hfill'

set_option maxHeartbeats 8000000 in
/--
`alflatten(xss)`, where it is well typed, for `xss` a list of arrays that each
have every cell written, runs to a new array with every cell written.
-/
theorem alflatten_fills {μ : Store} {b : Nat} {t : Term} {ns : List Nat}
    (hb : nth? μ b = some (.record [".f0"] [some t])) (hl : ListRows μ μ.length t ns)
    (htot : total ns < 2 ^ 63) :
    Reaches μ (.app alflattenFn (.loc b)) (fun μ' e' => ∃ r cs, e' = .loc r ∧
      nth? μ' r = some (.array cs) ∧ Written cs) := by
  have htv := hl.value
  obtain ⟨ht0, htn⟩ := int64_ofNat_toInt htot
  apply Reaches.step alflattenFn_call
  adv
  refine Reaches.let_ (lfoldlLen_runs (B := μ.length) ns _ t _ 0
    (hl.keep (fun l o _ h => by sto)) (by sto)) ?_
  intro μ1 e1 hq
  obtain ⟨rfl, hx1⟩ := hq
  rw [Int64.zero_add]
  have hl1 : ListRows μ1 μ.length t ns := hl.keep (fun l o _ h => hx1.nth (by sto))
  have hb1 : nth? μ1 b = some (.record [".f0"] [some t]) := hx1.nth (by sto)
  have hlen1 : μ.length ≤ μ1.length := by
    have h2 := hx1.length_le
    simp only [List.length_append, List.length_cons, List.length_nil] at h2
    omega
  adv
  refine Reaches.let_ (lfoldlCopy_runs (B := μ.length) (ys := μ1.length) (cl := _) (env := _)
    hlen1 ns _ t _ 0 (List.replicate (Int64.ofNat (total ns)).toInt.toNat none)
    (hl1.keep (fun l o _ h => by sto)) (by sto) (by sto) (by sto) (by sto)
    (by rw [List.length_replicate, htn]; omega)
    (by rw [List.length_replicate, htn]; exact htot) (FilledTo.new _)) ?_
  intro μ' e' hq
  obtain ⟨⟨s, rfl⟩, cs, hr, hw⟩ := hq
  adv
  exact Reaches.done ⟨_, cs, rfl, hr, hw⟩

/-- So no run of `alflatten(xss)` is ever about to fail. -/
theorem alflatten_never_fails {S : Ctx} {T : Ty} {μ μ' : Store} {b : Nat} {t e : Term}
    {ns : List Nat} {q : FaultKind} (hok : StoreOk S μ)
    (ht : HasType S [] (.app alflattenFn (.loc b)) T)
    (hb : nth? μ b = some (.record [".f0"] [some t])) (hl : ListRows μ μ.length t ns)
    (htot : total ns < 2 ^ 63)
    (h : Steps μ (.app alflattenFn (.loc b)) μ' e) : ¬ Fault q μ' e := by
  obtain ⟨_, _, hrun, _, _, rfl, _⟩ := alflatten_fills hb hl htot S T hok ht
  exact hrun.never_fails .loc h

end HobbesCore
