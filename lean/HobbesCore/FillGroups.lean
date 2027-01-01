/-
`foldGroups`: the loops under it.

    lowerBoundFi vs vtx x i c =
      if (c <= 0L) then i else
        let s = c / 2L; ii = i + s in
          if (vtx(vs[ii]) < x) then lowerBoundFi(vs, vtx, x, ii+1L, c - (s + 1L))
          else lowerBoundFi(vs, vtx, x, i, s)

    pushDownFromTo xs i e =
      if (i >= e) then () else do { xs[e] <- xs[e-1L]; return pushDownFromTo(xs, i, e-1L) }

`lowerBoundFi` is followed where `vtx` is `.0` and the keys are `long`, over
an array whose cells from `i` for `c` are written: it reads those cells and
no others, allocates the records of its arguments, and answers a place from
`i` to `i + c`. So a caller that has written the cells below a count, and
searches below that count, is not made to read a cell that was not written.
-/
import HobbesCore.RegistryMembers
import HobbesCore.RegistrySelectKeys
import HobbesCore.RegistryMerge

namespace HobbesCore

variable {R : Term → Prop} {r : Nat}

/-- `.0`, as the compiler hands it to a function: `\p.p.0`. -/
def keyLam : Term := .lam (.proj (.proj (.var 0) ".f0") ".f0")

@[unfolds] theorem keyLam_subst (σ : Nat → Term) : keyLam.subst σ = keyLam := rfl

@[unfolds] theorem keyLam_rename (ξ : Nat → Nat) : keyLam.rename ξ = keyLam := rfl

def lowerBoundFi (K : Prim) : Term :=
  .fixfn (.ite (.op2 (.cmp .lte .long) (.proj (.var 0) ".f4") (.lit (.long 0))) (.proj (.var 0) ".f3") (.let_ (.op2 (.arith .div .long) (.proj (.var 0) ".f4") (.lit (.long 2))) (.let_ (.op2 (.arith .add .long) (.proj (.var 1) ".f3") (.var 0)) (.ite (.op2 (.cmp .lt K) (.app (.proj (.var 2) ".f1") (.argCons ".f0" (.aidx .checked (.proj (.var 2) ".f0") (.var 0)) .recNil)) (.proj (.var 2) ".f2")) (.app (.var 3) (.argCons ".f0" (.proj (.var 2) ".f0") (.argCons ".f1" (.proj (.var 2) ".f1") (.argCons ".f2" (.proj (.var 2) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.var 0) (.lit (.long 1))) (.argCons ".f4" (.op2 (.arith .sub .long) (.proj (.var 2) ".f4") (.op2 (.arith .add .long) (.var 1) (.lit (.long 1)))) .recNil)))))) (.app (.var 3) (.argCons ".f0" (.proj (.var 2) ".f0") (.argCons ".f1" (.proj (.var 2) ".f1") (.argCons ".f2" (.proj (.var 2) ".f2") (.argCons ".f3" (.proj (.var 2) ".f3") (.argCons ".f4" (.var 1) .recNil))))))))))

@[unfolds] theorem lowerBoundFi_subst (K : Prim) (σ : Nat → Term) :
    (lowerBoundFi K).subst σ = lowerBoundFi K := rfl

@[unfolds] theorem lowerBoundFi_rename (K : Prim) (ξ : Nat → Nat) :
    (lowerBoundFi K).rename ξ = lowerBoundFi K := rfl

theorem lowerBoundFi_call {K : Prim} {μ : Store} {a : Nat} :
    Step μ (.app (lowerBoundFi K) (.loc a)) μ
    (.ite (.op2 (.cmp .lte .long) (.proj (.loc a) ".f4") (.lit (.long 0))) (.proj (.loc a) ".f3") (.let_ (.op2 (.arith .div .long) (.proj (.loc a) ".f4") (.lit (.long 2))) (.let_ (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.var 0)) (.ite (.op2 (.cmp .lt K) (.app (.proj (.loc a) ".f1") (.argCons ".f0" (.aidx .checked (.proj (.loc a) ".f0") (.var 0)) .recNil)) (.proj (.loc a) ".f2")) (.app (lowerBoundFi K) (.argCons ".f0" (.proj (.loc a) ".f0") (.argCons ".f1" (.proj (.loc a) ".f1") (.argCons ".f2" (.proj (.loc a) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.var 0) (.lit (.long 1))) (.argCons ".f4" (.op2 (.arith .sub .long) (.proj (.loc a) ".f4") (.op2 (.arith .add .long) (.var 1) (.lit (.long 1)))) .recNil)))))) (.app (lowerBoundFi K) (.argCons ".f0" (.proj (.loc a) ".f0") (.argCons ".f1" (.proj (.loc a) ".f1") (.argCons ".f2" (.proj (.loc a) ".f2") (.argCons ".f3" (.proj (.loc a) ".f3") (.argCons ".f4" (.var 1) .recNil)))))))))) :=
  Step.betaFix .loc

theorem step_div2 {μ : Store} {n : Int64} :
    Step μ (.op2 (.arith .div .long) (.lit (.long n)) (.lit (.long 2))) μ
      (.lit (.long (n / 2))) :=
  Step.op2Eval (by simp [Op2.eval, Arith.sint])

macro_rules | `(tactic| step1) => `(tactic| exact step_div2)

/-- Half of a count that is more than none is less than it, and no less than none. -/
theorem int64_half {c : Int64} (h : 0 < c.toInt) :
    (c / 2).toInt = c.toInt / 2 := by
  have hb := Int64.toInt_lt c
  have h2 : (2 : Int64).toInt = 2 := by decide
  rw [Int64.toInt_div_of_ne_right c 2 (by decide), h2, Int.tdiv_eq_ediv_of_nonneg (by omega)]

theorem int64_add_small {a b : Int64} (h1 : 0 ≤ a.toInt) (h2 : 0 ≤ b.toInt)
    (h : a.toInt + b.toInt < 2 ^ 63) : (a + b).toInt = a.toInt + b.toInt := by
  rw [Int64.toInt_add, bmod_small] <;> omega

theorem int64_sub_small {a b : Int64} (h2 : 0 ≤ b.toInt) (h : b.toInt ≤ a.toInt) :
    (a - b).toInt = a.toInt - b.toInt := by
  have hb := Int64.toInt_lt a
  rw [Int64.toInt_sub, bmod_small] <;> omega

/--
Each of the first `w` cells is written, with a record whose key is a `long`
or was not written.
-/
def GKeys (K : Prim) (μ : Store) (dcs : Cells) (w : Nat) : Prop :=
  ∀ m, m < w → ∃ (x : Term) (b jb : Nat) (ls : List String) (cs : Cells) (k : Nat),
    nth? dcs m = some (some x) ∧ Value x ∧ RecRef x b jb ∧ nth? μ b = some (.record ls cs) ∧
    idx? (viewLabels ls jb) ".f0" = some k ∧
    (nth? cs (k + jb) = some none ∨ ∃ c, nth? cs (k + jb) = some (some (.lit c)) ∧ c.prim = K)

/-- The key of each of the first `w` cells is written. -/
def GKeysW (μ : Store) (dcs : Cells) (w : Nat) : Prop :=
  ∀ m x b jb ls cs k, m < w → nth? dcs m = some (some x) → RecRef x b jb →
    nth? μ b = some (.record ls cs) → idx? (viewLabels ls jb) ".f0" = some k →
    nth? cs (k + jb) ≠ some none

theorem GKeys.ext {K : Prim} {μ μ' : Store} {dcs : Cells} {w : Nat} (h : GKeys K μ dcs w)
    (e : Ext μ μ') : GKeys K μ' dcs w := by
  intro m hm
  obtain ⟨x, b, jb, ls, cs, k, h1, hv, h2, h3, h4, h5⟩ := h m hm
  exact ⟨x, b, jb, ls, cs, k, h1, hv, h2, e.nth h3, h4, h5⟩

@[simp] theorem keyLam_ok : keyLam.Ok R := by simp [keyLam, Term.Ok]

@[simp] theorem keyLam_cutOk : keyLam.cutOk R = true := by simp [keyLam, Term.cutOk]

/-- A record a loop adds to the store is written wherever the store is: its members are
constants, the loop's own arguments, or the cell `$hc` of the array `$hr`. -/
syntax "trleaf " term:max term:max : tactic
macro_rules | `(tactic| trleaf $hr $hc) => `(tactic| first
  | (intro M hM; first | okk | (have hx := SoundM.cell_ok hM $hr $hc; okk))
  | (intro hC; first
      | rfl
      | (simp [Obj.cutOk, cellsCutOk, Term.cutOk]; done)
      | (have hx := cellsCutOk_nth _ _ _ (hC _ _ $hr) $hc
         simp [Obj.cutOk, cellsCutOk, Term.cutOk, hx]; done)))

/-- What is at an address of a store that objects were added to. -/
syntax "sta" : tactic
macro_rules | `(tactic| sta) => `(tactic| first
  | exact nth?_append_length _ _
  | assumption
  | (apply nth?_append_left; sta))

set_option maxHeartbeats 4000000 in
/--
`lowerBoundFi(vs, .0, x, i, c)`, where the cells of `vs` below `w` are
written and `i + c` is no more than `w`: it runs to a place from `i` to
`i + c`, or to a read of a key that was not written. It adds records to the
store and changes nothing.
-/
theorem lowerBound_runs {K : Prim} {dcs : Cells} {μ0 : Store} {w : Nat} {gc : Const}
    (hK : K.isArith = true) (hgc : gc.prim = K)
    (hr0 : nth? μ0 r = some (.array dcs)) (hgk : GKeys K μ0 dcs w) (hwl : w ≤ dcs.length)
    (hd63 : dcs.length < 2 ^ 63) :
    ∀ (k : Nat) (iv cv : Int64) (μ : Store) (a : Nat),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
        [some (.loc r), some keyLam, some (.lit gc), some (.lit (.long iv)),
          some (.lit (.long cv))]) →
      Ext μ0 μ → Tr R r μ0 μ → 0 ≤ iv.toInt → (0 < cv.toInt → iv.toInt + cv.toInt ≤ w) →
      cv.toInt.toNat ≤ k →
      Reaches μ (.app (lowerBoundFi K) (.loc a)) (fun μ' e' =>
        (∃ jv, e' = .lit (.long jv) ∧ iv.toInt ≤ jv.toInt ∧
          (0 < cv.toInt → jv.toInt ≤ iv.toInt + cv.toInt) ∧ (¬ 0 < cv.toInt → jv = iv) ∧
          Ext μ0 μ' ∧ Tr R r μ0 μ') ∨
        (Fault .unwritten μ' e' ∧ ¬ GKeysW μ0 dcs w)) := by
  intro k
  induction k using Nat.strongRecOn with
  | _ k ih =>
    intro iv cv μ a ha hext htr hi0 hiw hk
    have hr : nth? μ r = some (.array dcs) := hext.nth hr0
    have hrl : r ≤ μ0.length := Nat.le_of_lt (nth?_lt _ _ _ hr0)
    apply Reaches.step lowerBoundFi_call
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
      obtain ⟨x, b, jb, ls, cs, kk, hcell, hxv, hrr, hb0, hidx, hkey⟩ := hgk _ hiiw
      have hb : nth? μ b = some (.record ls cs) := hext.nth hb0
      rcases hkey with hkey | ⟨c, hkey, hcp⟩
      · adv
        exact Reaches.done (.inr ⟨.ite (.op2L (Fault.projUnwritten hrr (by sta) hidx hkey)),
          fun hW => hW _ _ _ _ _ _ _ hiiw hcell hrr hb0 hidx hkey⟩)
      · have h11 : (1 : Int64).toInt = 1 := by decide
        have hii1 := int64_add_small hii0 (by omega : 0 ≤ (1 : Int64).toInt) (by omega)
        have hs1 := int64_add_small hs0 (by omega : 0 ≤ (1 : Int64).toInt) (by omega)
        obtain ⟨bb, hbb⟩ := cmp_defined .lt hK hcp hgc
        by_cases hlt : bb = true
        · subst hlt
          adv
          have hsub := int64_sub_small (a := cv) (b := cv / 2 + 1) (by omega) (by omega)
          refine (ih (cv.toInt.toNat - 1) (by omega) (iv + cv / 2 + 1) (cv - (cv / 2 + 1)) _ _
            (by sta) (hext.trans (by grows)) (by
              refine Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' htr
                ?_ ?_ hrl) ?_ ?_ hrl) ?_ ?_ hrl) ?_ ?_ hrl) ?_ ?_ hrl) ?_ ?_ hrl) ?_ ?_ hrl) ?_ ?_ hrl
              all_goals trleaf hr0 hcell) (by omega) (fun _ => by omega)
            (by omega)).imp ?_
          intro μ' e' hq
          rcases hq with ⟨jv, rfl, h1, h2, h3, h4, h5⟩ | hq
          · refine .inl ⟨jv, rfl, by omega, fun _ => ?_, fun h => (h hcpos).elim, h4, h5⟩
            by_cases hp : 0 < (cv - (cv / 2 + 1)).toInt
            · have := h2 hp; omega
            · have := h3 hp; subst this; omega
          · exact .inr hq
        · rw [Bool.not_eq_true] at hlt
          subst hlt
          adv
          refine (ih (cv.toInt.toNat - 1) (by omega) iv (cv / 2) _ _
            (by sta) (hext.trans (by grows)) (by
              refine Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' htr
                ?_ ?_ hrl) ?_ ?_ hrl) ?_ ?_ hrl) ?_ ?_ hrl) ?_ ?_ hrl) ?_ ?_ hrl) ?_ ?_ hrl) ?_ ?_ hrl
              all_goals trleaf hr0 hcell) hi0 (fun _ => by omega) (by omega)).imp ?_
          intro μ' e' hq
          rcases hq with ⟨jv, rfl, h1, h2, h3, h4, h5⟩ | hq
          · refine .inl ⟨jv, rfl, h1, fun _ => ?_, fun h => (h hcpos).elim, h4, h5⟩
            by_cases hp : 0 < (cv / 2).toInt
            · have := h2 hp; omega
            · have := h3 hp; subst this; omega
          · exact .inr hq

/-! ## `pushDownFromTo` -/

def pushDownFromTo : Term :=
  .fixfn (.ite (.op2 (.cmp .gte .long) (.proj (.var 0) ".f1") (.proj (.var 0) ".f2")) (.lit .unit) (.let_ (.aset .checked (.proj (.var 0) ".f0") (.proj (.var 0) ".f2") (.aidx .checked (.proj (.var 0) ".f0") (.op2 (.arith .sub .long) (.proj (.var 0) ".f2") (.lit (.long 1))))) (.app (.var 2) (.argCons ".f0" (.proj (.var 1) ".f0") (.argCons ".f1" (.proj (.var 1) ".f1") (.argCons ".f2" (.op2 (.arith .sub .long) (.proj (.var 1) ".f2") (.lit (.long 1))) .recNil))))))

@[unfolds] theorem pushDownFromTo_subst (σ : Nat → Term) :
    pushDownFromTo.subst σ = pushDownFromTo := rfl

@[unfolds] theorem pushDownFromTo_rename (ξ : Nat → Nat) :
    pushDownFromTo.rename ξ = pushDownFromTo := rfl

theorem pushDownFromTo_call {μ : Store} {a : Nat} : Step μ (.app pushDownFromTo (.loc a)) μ
    (.ite (.op2 (.cmp .gte .long) (.proj (.loc a) ".f1") (.proj (.loc a) ".f2")) (.lit .unit) (.let_ (.aset .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f2") (.aidx .checked (.proj (.loc a) ".f0") (.op2 (.arith .sub .long) (.proj (.loc a) ".f2") (.lit (.long 1))))) (.app pushDownFromTo (.argCons ".f0" (.proj (.loc a) ".f0") (.argCons ".f1" (.proj (.loc a) ".f1") (.argCons ".f2" (.op2 (.arith .sub .long) (.proj (.loc a) ".f2") (.lit (.long 1))) .recNil)))))) :=
  Step.betaFix .loc

/-- A run that is known a step at a time, each step from what the term's type says. -/
theorem Reaches.byStep {μ : Store} {e : Term} {Q : Store → Term → Prop}
    (h : ∀ S A, StoreOk S μ → HasType S [] e A →
      ∃ μ1 e1, Step μ e μ1 e1 ∧ Reaches μ1 e1 Q) : Reaches μ e Q := by
  intro S A hok ht
  obtain ⟨μ1, e1, hst, hr⟩ := h S A hok ht
  obtain ⟨X, hok1, ht1⟩ := preservation hst hok ht
  obtain ⟨μ', e', hs, hq⟩ := hr _ A hok1 ht1
  exact ⟨μ', e', .step hst hs, hq⟩

/-- The store a run has got to, by a name. -/
theorem Reaches.at {μ : Store} {e : Term} {Q : Store → Term → Prop}
    (h : ∀ μ', μ' = μ → Reaches μ' e Q) : Reaches μ e Q := h μ rfl

/-- Marking the objects a run has added, where it has added objects and done nothing else. -/
theorem Framed.tail {T : Nat → Prop} {S : Ctx} {μ μ3 : Store} (hf : Framed T μ)
    (hok : StoreOk S μ) (hext : Ext μ μ3) :
    Framed (fun l => T l ∨ (μ.length ≤ l ∧ l < μ3.length)) μ3 :=
  Framed.mark hf hok hext.length_le (fun l hl _ => hext.nth_eq hl)

/--
A write to a cell the array has, of a value, where the write has a type: it
is a step, and what it stores is a copy of the value over what the cell held.
-/
theorem write_step {S : Ctx} {μ : Store} {l : Nat} {cs : Cells} {n : Int64} {v rest : Term}
    {d : Option Term} {A : Ty} (hok : StoreOk S μ)
    (ht : HasType S [] (.let_ (.aset .checked (.loc l) (.lit (.long n)) v) rest) A)
    (hv : Value v) (hl : nth? μ l = some (.array cs)) (h0 : 0 ≤ n.toInt)
    (hd : nth? cs n.toInt.toNat = some d) :
    ∃ μ' c, CopyAll μ [d] [some v] μ' [c] ∧
      Step μ (.let_ (.aset .checked (.loc l) (.lit (.long n)) v) rest)
        (setCell μ' l n.toInt.toNat c) (.let_ (.lit .unit) rest) := by
  cases ht with
  | let_ ha hb =>
    rcases progress hok ha with hval | ⟨μ2, t2, hst⟩ | ⟨q, hq⟩
    · cases hval
    · cases hst with
      | write _ hl' _ hd' hcopy =>
        rw [hl] at hl'
        cases hl'
        rw [hd] at hd'
        cases hd'
        exact ⟨_, _, hcopy, .let_ (.write hv hl h0 hd hcopy)⟩
      | asetA h => cases h
      | asetI _ h => cases h
      | asetV _ _ h => exact (hv.no_step h).elim
    · cases hq with
      | writeIndex _ hl' hr =>
        rw [hl] at hl'
        cases hl'
        have := nth?_lt _ _ _ hd
        omega
      | asetA h => cases h
      | asetI _ h => cases h
      | asetV _ _ h => exact (hv.no_fault h).elim

/--
What a loop over the array at `r` asks of what is known of the store, `P`: it
holds through what `Tr` allows, and through a cell of the array stored in a
cell of it.
-/
structure GSpec (R : Term → Prop) (r : Nat) (P : Store → Prop) : Prop where
  tr : ∀ μ μ', Tr R r μ μ' → P μ → P μ'
  move : ∀ (μ μ' : Store) (cs : Cells) (i k : Nat) (x : Term) (d c : Option Term), P μ →
    nth? μ r = some (.array cs) → nth? cs i = some (some x) →
    CopyAll μ [d] [some x] μ' [c] → P (setCell μ' r k c)

theorem int64_pred_small {x : Int64} (h : 0 < x.toInt) : (x - 1).toInt = x.toInt - 1 := by
  have h1 : (1 : Int64).toInt = 1 := by decide
  rw [int64_sub_small (by omega) (by omega), h1]

set_option maxHeartbeats 4000000 in
/--
`pushDownFromTo(xs, i, e)`, where the cells of `xs` below `e` are written and
it has a cell `e`: it runs to `()`, with each cell from `i + 1` to `e` a copy
of the one before it. The cells that were written are written, and those
past `e` are as they were. The records of its arguments, which name `xs`,
are marked with it.
-/
theorem pushDown_runs {P : Store → Prop} (spec : GSpec R r P) :
    ∀ (k : Nat) (T : Nat → Prop) (iv ev : Int64) (μ : Store) (a : Nat) (dcs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2"]
        [some (.loc r), some (.lit (.long iv)), some (.lit (.long ev))]) →
      nth? μ r = some (.array dcs) → 0 ≤ iv.toInt → ev.toInt.toNat < dcs.length →
      (∀ m, m < ev.toInt.toNat → ∃ v, nth? dcs m = some (some v)) →
      Framed T μ → T r → T a → CellsClean T dcs → P μ → (ev.toInt - iv.toInt).toNat ≤ k →
      Reaches μ (.app pushDownFromTo (.loc a)) (fun μ' e' =>
        e' = .lit .unit ∧ ∃ (T' : Nat → Prop) (dcs' : Cells),
          nth? μ' r = some (.array dcs') ∧ ArrLe dcs dcs' ∧
          (iv.toInt < ev.toInt → ∃ v, nth? dcs' ev.toInt.toNat = some (some v)) ∧
          (∀ m, ev.toInt.toNat < m → nth? dcs' m = nth? dcs m) ∧
          (∀ l, T l → T' l) ∧ (∀ l, T' l → T l ∨ μ.length ≤ l) ∧ Framed T' μ' ∧
          CellsClean T' dcs' ∧ P μ' ∧ (∀ l, T l → l ≠ r → nth? μ' l = nth? μ l) ∧
          (∀ l cs, l ≠ r → nth? μ l = some (.array cs) → nth? μ' l = some (.array cs)) ∧
          μ.length ≤ μ'.length) := by
  intro k
  induction k using Nat.strongRecOn with
  | _ k ih =>
    intro T iv ev μ a dcs ha hr hi0 hel hw hfr hTr hTa hcc hP hk
    have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
    apply Reaches.step pushDownFromTo_call
    by_cases hc : (ev < iv ∨ iv = ev)
    · adv
      refine Reaches.done ⟨rfl, T, dcs, hr, .refl dcs, fun h => ?_, fun _ _ => rfl, fun _ h => h,
        fun _ h => .inl h, hfr, hcc, hP, fun _ _ _ => rfl, fun _ _ _ h => h, Nat.le_refl _⟩
      rcases hc with hc | hc
      · have := Int64.lt_iff_toInt_lt.mp hc; omega
      · subst hc; omega
    · obtain ⟨hc1, hc2⟩ := not_or.mp hc
      have hlt := int64_gte_false hc1 hc2
      have he0 : 0 < ev.toInt := by omega
      have hp := int64_pred_small he0
      have hp0 : 0 ≤ (ev - 1).toInt := by omega
      obtain ⟨x, hcell⟩ := hw (ev - 1).toInt.toNat (by omega)
      obtain ⟨d, hd⟩ := nth?_of_lt dcs _ hel
      apply Reaches.typed; intro S0 hok0
      obtain ⟨hxv, _, _⟩ := hok0.arrCell hr hcell
      adv
      apply Reaches.byStep; intro S1 A1 hok1 ht1
      obtain ⟨μ1, c, hcopy, hst⟩ := write_step hok1 ht1 hxv hr (by omega) hd
      refine ⟨_, _, hst, ?_⟩
      obtain ⟨X, hok2, _⟩ := preservation hst hok1 ht1
      have hxc : x.Clean T := hcc x (nth?_mem _ _ _ hcell)
      have hdc : CellsClean T [d] := by
        intro v hv
        rw [List.mem_singleton] at hv
        exact hcc v (hv ▸ nth?_mem _ _ _ hd)
      obtain ⟨hfr1, hc1c, hsame1⟩ := hcopy.framed hfr hdc (CellsClean.cons_some hxc .nil)
      have hfr2 : Framed T (setCell μ1 r ev.toInt.toNat c) := hfr1.setCell_marked hTr
      have hP2 : P (setCell μ1 r ev.toInt.toNat c) := spec.move _ _ _ _ _ _ _ _ hP hr hcell hcopy
      have hr1 : nth? μ1 r = some (.array dcs) := hcopy.arrays r dcs hr
      have hr2 : nth? (setCell μ1 r ev.toInt.toNat c) r
          = some (.array (setNth dcs ev.toInt.toNat c)) := nth?_setCell_array hr1
      have ha1 : nth? μ1 a = some (.record [".f0", ".f1", ".f2"]
          [some (.loc r), some (.lit (.long iv)), some (.lit (.long ev))]) := by
        rw [hsame1 a hTa]; exact ha
      have ha2 := (nth?_setCell_ne (k := ev.toInt.toNat) (c := c) har).trans ha1
      obtain ⟨cv, hcv⟩ := hcopy.written_cell
      subst hcv
      generalize hμ2 : setCell μ1 r ev.toInt.toNat (some cv) = μ2 at *
      have hrl2 : r ≤ μ2.length := Nat.le_of_lt (nth?_lt _ _ _ hr2)
      have hlen2 : μ.length ≤ μ2.length := by
        have h1 := hok1.1
        have h2 := hok2.1
        rw [List.length_append] at h2
        omega
      have hsame2 : ∀ l, T l → l ≠ r → nth? μ2 l = nth? μ l := by
        intro l hl hne
        rw [← hμ2, nth?_setCell_ne hne]; exact hsame1 l hl
      have harr2 : ∀ l cs, l ≠ r → nth? μ l = some (.array cs) → nth? μ2 l = some (.array cs) := by
        intro l cs hne hl
        rw [← hμ2, nth?_setCell_ne hne]; exact hcopy.arrays l cs hl
      adv
      apply Reaches.at; intro μ3 hμ3
      have hext3 : Ext μ2 μ3 := by rw [hμ3]; grows
      refine (ih (k - 1) (by omega) (fun l => T l ∨ (μ2.length ≤ l ∧ l < μ3.length)) iv (ev - 1)
        _ _ (setNth dcs ev.toInt.toNat (some cv)) (by rw [hμ3]; sta) (hext3.nth hr2) hi0
        (by rw [length_setNth]; omega) ?hw (hfr2.tail hok2 hext3) (.inl hTr)
        (.inr ⟨by simp, by rw [hμ3]; simp⟩) ?hcc ?hP (by omega)).imp ?post
      case hw =>
        intro m hm
        rw [nth?_setNth_ne _ _ _ _ (by omega)]
        exact hw m (by omega)
      case hcc =>
        have h1 : CellsClean T (setNth dcs ev.toInt.toNat (some cv)) :=
          Obj.Clean.setCell (o := .array dcs) (k := ev.toInt.toNat) hcc
            (fun v hv => by cases hv; exact hc1c.head)
        exact CellsClean.or h1 (CellsClean.mono (fun _ h => And.left h)
          (hok2.closed hr2 : CellsClean _ _))
      case hP =>
        rw [hμ3]
        refine spec.tr _ _ (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.refl μ2)
          ?_ ?_ hrl2) ?_ ?_ hrl2) ?_ ?_ hrl2) ?_ ?_ hrl2) hP2
        all_goals first
          | (intro M hM; okk)
          | (intro hC; first | rfl | (simp [Obj.cutOk, cellsCutOk, Term.cutOk]; done))
      case post =>
        intro μ' e' hq
        obtain ⟨rfl, T'', dcs'', h1, h2, h3, h4, h5, h6, h7, h8, h9, h10, h11, h12⟩ := hq
        refine ⟨rfl, T'', dcs'', h1, ArrLe.setNth.trans h2, fun _ => ?_, fun m hm => ?_,
          fun l hl => h5 l (.inl hl), fun l hl => ?_, h7, h8, h9, fun l hl hne => ?_,
          fun l cs hne hl => ?_, ?_⟩
        · rw [h4 ev.toInt.toNat (by omega)]
          exact ⟨cv, nth?_setNth_eq _ _ _ hel⟩
        · rw [h4 m (by omega), nth?_setNth_ne _ _ _ _ (by omega)]
        · rcases h6 l hl with (hl | hl) | hl
          · exact .inl hl
          · exact .inr (by omega)
          · exact .inr (by have := hext3.length_le; omega)
        · rw [h10 l (.inl hl) hne, hext3.nth_eq (hfr2.bound l hl)]
          exact hsame2 l hl hne
        · exact h11 l cs hne (hext3.nth (harr2 l cs hne hl))
        · have := hext3.length_le; omega

end HobbesCore
