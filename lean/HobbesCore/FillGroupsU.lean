/-
`foldGroups` where the keys are compared by functions that give the same
answer whatever they are called with: the search under it.

At keys of type `()` the compiler has a function for `<` that answers `false`
and one for `==` that answers `true` (the instances `Ord () ()` and `Eq () ()`
of the prelude), and calls them where at a primitive key type it has an
operator. Neither looks at what it is called with, so the terms have a type at
keys of any type, and what is shown of them is shown for keys of any type.

`lowerBoundFiU` is `lowerBoundFi` with the call in the operator's place. A
turn still reads the cell in the middle of what is left and the key in it,
and makes the record of the two keys the function is called with. It reads
only cells below the count of groups, and a key that was not written is
where it stops.
-/
import HobbesCore.FillGroups

namespace HobbesCore

variable {R : Term → Prop} {r : Nat}

/-- A function that gives the same answer whatever it is called with. -/
def constFn (b : Bool) : Term := .fixfn (.lit (.bool b))

@[unfolds] theorem constFn_subst (b : Bool) (σ : Nat → Term) :
    (constFn b).subst σ = constFn b := rfl

@[unfolds] theorem constFn_rename (b : Bool) (ξ : Nat → Nat) :
    (constFn b).rename ξ = constFn b := rfl

theorem constFn_call {μ : Store} {b : Bool} {v : Term} (hv : Value v) :
    Step μ (.app (constFn b) v) μ (.lit (.bool b)) := Step.betaFix hv

@[simp] theorem constFn_ok (b : Bool) : (constFn b).Ok R := by simp [constFn, Term.Ok]

@[simp] theorem constFn_cutOk (b : Bool) : (constFn b).cutOk R = true := by
  simp [constFn, Term.cutOk]

/-- The typing of the term a run has got to. -/
theorem Reaches.typedAt {μ : Store} {e : Term} {Q : Store → Term → Prop}
    (h : ∀ S A, StoreOk S μ → HasType S [] e A → Reaches μ e Q) : Reaches μ e Q :=
  fun S T hok ht => h S T hok ht S T hok ht

def lowerBoundFiU : Term :=
  .fixfn (.ite (.op2 (.cmp .lte .long) (.proj (.var 0) ".f4") (.lit (.long 0))) (.proj (.var 0) ".f3") (.let_ (.op2 (.arith .div .long) (.proj (.var 0) ".f4") (.lit (.long 2))) (.let_ (.op2 (.arith .add .long) (.proj (.var 1) ".f3") (.var 0)) (.ite (.app (constFn false) (.argCons ".f0" (.app (.proj (.var 2) ".f1") (.argCons ".f0" (.aidx .checked (.proj (.var 2) ".f0") (.var 0)) .recNil)) (.argCons ".f1" (.proj (.var 2) ".f2") .recNil))) (.app (.var 3) (.argCons ".f0" (.proj (.var 2) ".f0") (.argCons ".f1" (.proj (.var 2) ".f1") (.argCons ".f2" (.proj (.var 2) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.var 0) (.lit (.long 1))) (.argCons ".f4" (.op2 (.arith .sub .long) (.proj (.var 2) ".f4") (.op2 (.arith .add .long) (.var 1) (.lit (.long 1)))) .recNil)))))) (.app (.var 3) (.argCons ".f0" (.proj (.var 2) ".f0") (.argCons ".f1" (.proj (.var 2) ".f1") (.argCons ".f2" (.proj (.var 2) ".f2") (.argCons ".f3" (.proj (.var 2) ".f3") (.argCons ".f4" (.var 1) .recNil))))))))))

@[unfolds] theorem lowerBoundFiU_subst (σ : Nat → Term) :
    (lowerBoundFiU).subst σ = lowerBoundFiU := rfl

@[unfolds] theorem lowerBoundFiU_rename (ξ : Nat → Nat) :
    (lowerBoundFiU).rename ξ = lowerBoundFiU := rfl

theorem lowerBoundFiU_call {μ : Store} {a : Nat} :
    Step μ (.app (lowerBoundFiU) (.loc a)) μ
    (.ite (.op2 (.cmp .lte .long) (.proj (.loc a) ".f4") (.lit (.long 0))) (.proj (.loc a) ".f3") (.let_ (.op2 (.arith .div .long) (.proj (.loc a) ".f4") (.lit (.long 2))) (.let_ (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.var 0)) (.ite (.app (constFn false) (.argCons ".f0" (.app (.proj (.loc a) ".f1") (.argCons ".f0" (.aidx .checked (.proj (.loc a) ".f0") (.var 0)) .recNil)) (.argCons ".f1" (.proj (.loc a) ".f2") .recNil))) (.app (lowerBoundFiU) (.argCons ".f0" (.proj (.loc a) ".f0") (.argCons ".f1" (.proj (.loc a) ".f1") (.argCons ".f2" (.proj (.loc a) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.var 0) (.lit (.long 1))) (.argCons ".f4" (.op2 (.arith .sub .long) (.proj (.loc a) ".f4") (.op2 (.arith .add .long) (.var 1) (.lit (.long 1)))) .recNil)))))) (.app (lowerBoundFiU) (.argCons ".f0" (.proj (.loc a) ".f0") (.argCons ".f1" (.proj (.loc a) ".f1") (.argCons ".f2" (.proj (.loc a) ".f2") (.argCons ".f3" (.proj (.loc a) ".f3") (.argCons ".f4" (.var 1) .recNil)))))))))) :=
  Step.betaFix .loc


/-- A record a turn of the search adds to the store is written wherever the store is. -/
syntax "trleafU " term:max term:max term:max term:max term:max term:max : tactic
macro_rules | `(tactic| trleafU $hr $hc $hg $hgm $hb $hk) => `(tactic| first
  | (intro M hM; first
      | okk
      | (have hx := SoundM.cell_ok hM $hr $hc
         have hgo := cellsOk_nth _ _ _ (SoundM.ok_rec hM $hg (fun _ h => by cases h)) $hgm
         have hko := cellsOk_nth _ _ _ (SoundM.ok_rec hM $hb (fun _ h => by cases h)) $hk
         okk))
  | (intro hC; first
      | rfl
      | (simp [Obj.cutOk, cellsCutOk, Term.cutOk]; done)
      | (have hx := cellsCutOk_nth _ _ _ (hC _ _ $hr) $hc
         have hgo := cellsCutOk_nth _ _ _ (hC _ _ $hg) $hgm
         have hko := cellsCutOk_nth _ _ _ (hC _ _ $hb) $hk
         simp [Obj.cutOk, cellsCutOk, Term.cutOk, hx, hgo, hko]; done)))

set_option maxHeartbeats 4000000 in
/--
`lowerBoundFiU(vs, .0, x, i, c)`, where the cells of `vs` below `w` are
written and `i + c` is no more than `w`: it runs to a place from `i` to
`i + c`, or to a read of a key that was not written. It adds records to the
store and changes nothing. The key `x` is a value of any type, one that a
record of the store the search began in holds.
-/
theorem lowerBoundU_runs {dcs : Cells} {μ0 : Store} {w : Nat} {g : Term} {bg kg : Nat}
    {lsg : List String} {csg : Cells} (hgv : Value g)
    (hr0 : nth? μ0 r = some (.array dcs)) (hg0 : nth? μ0 bg = some (.record lsg csg))
    (hgm : nth? csg kg = some (some g)) (hw : ∀ m, m < w → ∃ x, nth? dcs m = some (some x))
    (hcl : CellsClean (fun l => μ0.length ≤ l) dcs) (hwl : w ≤ dcs.length)
    (hd63 : dcs.length < 2 ^ 63) :
    ∀ (k : Nat) (iv cv : Int64) (μ : Store) (a : Nat),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
        [some (.loc r), some keyLam, some g, some (.lit (.long iv)),
          some (.lit (.long cv))]) →
      Ext μ0 μ → Tr R r μ0 μ → 0 ≤ iv.toInt → (0 < cv.toInt → iv.toInt + cv.toInt ≤ w) →
      cv.toInt.toNat ≤ k →
      Reaches μ (.app lowerBoundFiU (.loc a)) (fun μ' e' =>
        (∃ jv, e' = .lit (.long jv) ∧ iv.toInt ≤ jv.toInt ∧
          (0 < cv.toInt → jv.toInt ≤ iv.toInt + cv.toInt) ∧ (¬ 0 < cv.toInt → jv = iv) ∧
          Ext μ0 μ' ∧ Tr R r μ0 μ') ∨
        (Fault .unwritten μ' e' ∧ ∃ b ls cs kk, nth? μ0 b = some (.record ls cs) ∧
          nth? cs kk = some none)) := by
  intro k
  induction k using Nat.strongRecOn with
  | _ k ih =>
    intro iv cv μ a ha hext htr hi0 hiw hk
    have hr : nth? μ r = some (.array dcs) := hext.nth hr0
    have hrl : r ≤ μ0.length := Nat.le_of_lt (nth?_lt _ _ _ hr0)
    apply Reaches.step lowerBoundFiU_call
    by_cases hc : (cv < 0 ∨ cv = 0)
    · adv
      refine Reaches.done (.inl ⟨iv, rfl, Int.le_refl _, fun h => ?_, fun _ => rfl, hext, htr⟩)
      rcases hc with hc | hc
      · have := Int64.lt_iff_toInt_lt.mp hc
        have h00 : (0 : Int64).toInt = 0 := by decide
        omega
      · subst hc
        have h00 : (0 : Int64).toInt = 0 := by decide
        omega
    · obtain ⟨hc1, hc2⟩ := not_or.mp hc
      have h00 : (0 : Int64).toInt = 0 := by decide
      have hcpos : 0 < cv.toInt := by
        have := int64_gte_false (x := 0) (y := cv) hc1 (fun e => hc2 e.symm)
        omega
      have hiw' := hiw hcpos
      have hs := int64_half hcpos
      have hs0 : 0 ≤ (cv / 2).toInt := by omega
      have hslt : (cv / 2).toInt < cv.toInt := by omega
      have hii := int64_add_small hi0 hs0 (by omega)
      have hii0 : 0 ≤ (iv + cv / 2).toInt := by omega
      have hiiw : (iv + cv / 2).toInt.toNat < w := by omega
      obtain ⟨x, hcell⟩ := hw _ hiiw
      apply Reaches.typed; intro S0 hok0
      have hxv : Value x := (hok0.arrCell hr hcell).1
      adv
      apply Reaches.typedAt
      intro S A hok ht
      obtain ⟨Ak, hpt⟩ : ∃ Ak, HasType S [] (.proj x ".f0") Ak := by
        cases ht with
        | ite hc _ _ =>
          cases hc with
          | app _ harg =>
            cases harg with
            | argCons h0 _ => exact ⟨_, h0⟩
      obtain ⟨b, jb, ls, cs, kk, hrr, hb, hidx, hkey⟩ := proj_shape hok hxv hpt
      have hbl : b < μ0.length := Nat.lt_of_not_le (hrr.clean (hcl x (nth?_mem _ _ _ hcell)))
      have hb0 : nth? μ0 b = some (.record ls cs) :=
        (Ext.nth_eq (hext.trans (by grows)) hbl).symm.trans hb
      rcases hkey with hkey | ⟨kv, hkey, hkvv, _⟩
      · exact Reaches.done (.inr ⟨by flt (Fault.projUnwritten hrr hb hidx hkey), b, ls, cs, _,
          hb0, hkey⟩)
      · adv
        apply Reaches.step (Step.ite (constFn_call .loc))
        adv
        refine (ih (cv.toInt.toNat - 1) (by omega) iv (cv / 2) _ _
          (by sta) (hext.trans (by grows)) (by
            refine Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' htr ?_ ?_ hrl) ?_ ?_ hrl) ?_ ?_ hrl) ?_ ?_ hrl) ?_ ?_ hrl) ?_ ?_ hrl) ?_ ?_ hrl) ?_ ?_ hrl) ?_ ?_ hrl) ?_ ?_ hrl) ?_ ?_ hrl
            all_goals trleafU hr0 hcell hg0 hgm hb0 hkey) hi0 (fun _ => by omega)
          (by omega)).imp ?_
        intro μ' e' hq
        rcases hq with ⟨jv, rfl, h1, h2, h3, h4, h5⟩ | hq
        · refine .inl ⟨jv, rfl, h1, fun _ => ?_, fun h => (h hcpos).elim, h4, h5⟩
          by_cases hp : 0 < (cv / 2).toInt
          · have := h2 hp; omega
          · have := h3 hp; subst this; omega
        · exact .inr hq

end HobbesCore
