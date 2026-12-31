/-
`selectKeys`: a loop that writes the front of a new array and then sets the
array's length to what it wrote.

    selectKeyStep kvs i ks j r w =
      if (i >= length(kvs) or j >= length(r)) then
        do { unsafeSetLength(r, w); return j }
      else if (kvs[i].0 < ks[j]) then selectKeyStep(kvs, i+1L, ks, j, r, w)
      else if (ks[j] < kvs[i].0) then selectKeyStep(kvs, i, ks, j+1L, r, w)
      else do { r[w] <- kvs[i]; return selectKeyStep(kvs, i+1L, ks, j+1L, r, w+1L) }
    selectKeys kvs ks = do { r = newArray(length(ks)); selectKeyStep(kvs, 0L, ks, 0L, r, 0L); return r }

What is shown is one run of it, from any store its argument has a type in:
to the new array with every cell written, or to an error, or to a read of
what was not written, and that only where a cell of `kvs`, a key in one, or a
cell of `ks` was not written when it was called. The run changes nothing
that was in the store, and the array whose length it sets is its own.

`HobbesCore/RegistrySelectKeys.lean` takes the two things a function of the
registry has to be shown to do from it.
-/
import HobbesCore.FillStops
import HobbesCore.Frame

namespace HobbesCore

/-! ## What a run does to the store that was there -/

/--
What a function that fills a new array at `r` leaves of the store it was
called in: what was written is written, there is no `unsafeSetLength` that
was not there, and everything below `r` is as it was.
-/
def Tr (R : Term → Prop) (r : Nat) (μ μ' : Store) : Prop :=
  (∀ M, SoundM R M μ → SoundM R M μ') ∧ (StoreCutOk R μ → StoreCutOk R μ') ∧
    (∀ l, l < r → nth? μ' l = nth? μ l) ∧ μ.length ≤ μ'.length

variable {R : Term → Prop} {r : Nat}

theorem Tr.refl (μ : Store) : Tr R r μ μ := ⟨fun _ h => h, fun h => h, fun _ _ => rfl, Nat.le_refl _⟩

theorem Tr.trans {a b c : Store} (h1 : Tr R r a b) (h2 : Tr R r b c) : Tr R r a c :=
  ⟨fun M h => h2.1 M (h1.1 M h), fun h => h2.2.1 (h1.2.1 h),
    fun l hl => (h2.2.2.1 l hl).trans (h1.2.2.1 l hl), Nat.le_trans h1.2.2.2 h2.2.2.2⟩

/-- A new object that is written. -/
theorem Tr.alloc {μ : Store} {o : Obj} (ho : o.ok R) (hc : o.cutOk R = true) (hr : r ≤ μ.length) :
    Tr R r μ (μ ++ [o]) :=
  ⟨fun _ h => h.alloc ho, fun h => h.alloc hc,
    fun l hl => nth?_append_lt μ [o] (Nat.lt_of_lt_of_le hl hr), by simp⟩

theorem Tr.snoc {μ μ' : Store} {o : Obj} (h : Tr R r μ μ') (ho : o.ok R) (hc : o.cutOk R = true)
    (hr : r ≤ μ.length) : Tr R r μ (μ' ++ [o]) :=
  h.trans (Tr.alloc ho hc (Nat.le_trans hr h.2.2.2))

theorem cellsOk_take : ∀ (cs : Cells) (k : Nat), cellsOk R cs → cellsOk R (cs.take k)
  | _, 0, _ => trivial
  | [], _ + 1, _ => trivial
  | none :: _, _ + 1, h => h.elim
  | some _ :: cs, k + 1, h => ⟨h.1, cellsOk_take cs k h.2⟩

theorem cellsOpt_take : ∀ (cs : Cells) (k : Nat), cellsOpt R cs → cellsOpt R (cs.take k)
  | _, 0, _ => trivial
  | [], _ + 1, _ => trivial
  | none :: cs, k + 1, h => cellsOpt_take cs k h
  | some _ :: cs, k + 1, h => ⟨h.1, cellsOpt_take cs k h.2⟩

theorem cellsCutOk_take : ∀ (cs : Cells) (k : Nat),
    cellsCutOk R cs = true → cellsCutOk R (cs.take k) = true
  | _, 0, _ => rfl
  | [], _ + 1, _ => rfl
  | none :: cs, k + 1, h => cellsCutOk_take cs k (by simpa [cellsCutOk] using h)
  | some v :: cs, k + 1, h => by
    simp [cellsCutOk] at h
    simp [cellsCutOk, h.1, cellsCutOk_take cs k h.2]

/-- An array made its first cells: what was written of it still is. -/
theorem SoundM.cut {T : Nat → Prop} {μ : Store} {l : Nat} {cs : Cells} (hμ : SoundM R T μ)
    (hl : nth? μ l = some (.array cs)) (k : Nat) :
    SoundM R T (setNth μ l (.array (cs.take k))) := by
  refine ⟨fun l' o' hl' => ?_, fun l' h => by rw [length_setNth]; exact hμ.2 l' h⟩
  rcases nth?_setNth _ _ _ l' o' hl' with ⟨h1, h2⟩ | hold
  · subst h1
    subst h2
    obtain ⟨hn, hm⟩ := hμ.1 l' _ hl
    refine ⟨fun h => cellsOk_take cs k (hn h), fun h => ?_⟩
    rcases hm h with hok | ⟨cs', hcs', hopt⟩
    · exact .inl (cellsOk_take cs k hok)
    · cases hcs'
      exact .inr ⟨_, rfl, cellsOpt_take cs k hopt⟩
  · exact hμ.1 _ _ hold

/-- The array at `r` made its first cells. -/
theorem Tr.cut {μ : Store} {cs : Cells} (hl : nth? μ r = some (.array cs)) (k : Nat) :
    Tr R r μ (setNth μ r (.array (cs.take k))) :=
  ⟨fun _ h => h.cut hl k, fun h => h.set (cellsCutOk_take cs k (h r _ hl)),
    fun l hlr => nth?_setNth_ne μ r l _ (Nat.ne_of_lt hlr), by rw [length_setNth]; exact Nat.le_refl _⟩

/-- A cell of the array at `r` written with a copy of a cell of another array. -/
theorem Tr.write {μ μ1 : Store} {xs k i : Nat} {scs : Cells} {v v' : Term}
    (hcopy : CopyAll μ [none] [some v] μ1 [some v']) (hext : Ext μ μ1)
    (hxs : nth? μ xs = some (.array scs)) (hcell : nth? scs i = some (some v))
    (hr : r ≤ μ.length) : Tr R r μ (setCell μ1 r k (some v')) := by
  refine ⟨fun M h => ?_, fun h => ?_, fun l hl => ?_, ?_⟩
  · obtain ⟨h1, hc⟩ := hcopy.ok h ⟨h.cell_ok hxs hcell, trivial⟩
    exact h1.setCell ⟨hc.1, trivial⟩
  · obtain ⟨h1, hc⟩ := hcopy.cutOk h
      (by simp [cellsCutOk, cellsCutOk_nth scs i v (h xs _ hxs) hcell])
    exact h1.setCell hc
  · rw [nth?_setCell_ne (Nat.ne_of_lt hl)]
    exact hext.nth_eq (Nat.lt_of_lt_of_le hl hr)
  · rw [length_setCell]; exact hext.length_le

/-- The store through the objects added to it and a write to the array at `r`. -/
syntax "trs" : tactic
macro_rules | `(tactic| trs) => `(tactic| first
  | exact Tr.refl _
  | assumption
  | (apply Tr.snoc; trs; okk; (first | rfl | (simp [Obj.cutOk, cellsCutOk, Term.cutOk]; done));
     assumption))

theorem nth?_take {α : Type} : ∀ (xs : List α) (k m : Nat), m < k → nth? (xs.take k) m = nth? xs m
  | _, 0, _, h => absurd h (Nat.not_lt_zero _)
  | [], _ + 1, _, _ => rfl
  | _ :: _, _ + 1, 0, _ => rfl
  | _ :: xs, k + 1, m + 1, h => nth?_take xs k m (Nat.lt_of_succ_lt_succ h)

theorem FilledTo.take {w : Nat} {cs : Cells} (h : FilledTo w cs) (hw : w ≤ cs.length) :
    Written (cs.take w) := by
  intro m hm
  rw [List.length_take, Nat.min_eq_left hw] at hm
  obtain ⟨v, hv⟩ := h.1 m hm
  exact ⟨v, by rw [nth?_take _ _ _ hm]; exact hv⟩

/-! ## Numbers -/

theorem int64_gte_false {x y : Int64} (h1 : ¬ y < x) (h2 : ¬ x = y) : x.toInt < y.toInt := by
  rw [Int64.lt_iff_toInt_lt] at h1
  have : x.toInt ≠ y.toInt := fun e => h2 (Int64.toInt_inj.mp e)
  omega

theorem int64_succ_of_lt {x y : Int64} (h : x.toInt < y.toInt) : (x + 1).toInt = x.toInt + 1 := by
  have h1 : (1 : Int64).toInt = 1 := by decide
  have hlt := Int64.toInt_lt y
  have hge := Int64.le_toInt x
  rw [Int64.toInt_add, h1]
  simp only [Int.bmod]
  split <;> omega

/-! ## The loop -/

def selectKeyStepG (P : Prim) : Term :=
  .fixfn (.ite (.ite (.op2 (.cmp .gte .long) (.proj (.var 0) ".f1") (.alen (.proj (.var 0) ".f0"))) (.lit (.bool true)) (.op2 (.cmp .gte .long) (.proj (.var 0) ".f3") (.alen (.proj (.var 0) ".f4")))) (.let_ (.acut (.proj (.var 0) ".f4") (.proj (.var 0) ".f5")) (.proj (.var 1) ".f3")) (.ite (.op2 (.cmp .lt P) (.proj (.aidx .checked (.proj (.var 0) ".f0") (.proj (.var 0) ".f1")) ".f0") (.aidx .checked (.proj (.var 0) ".f2") (.proj (.var 0) ".f3"))) (.app (.var 1) (.argCons ".f0" (.proj (.var 0) ".f0") (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.var 0) ".f1") (.lit (.long 1))) (.argCons ".f2" (.proj (.var 0) ".f2") (.argCons ".f3" (.proj (.var 0) ".f3") (.argCons ".f4" (.proj (.var 0) ".f4") (.argCons ".f5" (.proj (.var 0) ".f5") .recNil))))))) (.ite (.op2 (.cmp .lt P) (.aidx .checked (.proj (.var 0) ".f2") (.proj (.var 0) ".f3")) (.proj (.aidx .checked (.proj (.var 0) ".f0") (.proj (.var 0) ".f1")) ".f0")) (.app (.var 1) (.argCons ".f0" (.proj (.var 0) ".f0") (.argCons ".f1" (.proj (.var 0) ".f1") (.argCons ".f2" (.proj (.var 0) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.var 0) ".f3") (.lit (.long 1))) (.argCons ".f4" (.proj (.var 0) ".f4") (.argCons ".f5" (.proj (.var 0) ".f5") .recNil))))))) (.let_ (.aset .checked (.proj (.var 0) ".f4") (.proj (.var 0) ".f5") (.aidx .checked (.proj (.var 0) ".f0") (.proj (.var 0) ".f1"))) (.app (.var 2) (.argCons ".f0" (.proj (.var 1) ".f0") (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.var 1) ".f1") (.lit (.long 1))) (.argCons ".f2" (.proj (.var 1) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.var 1) ".f3") (.lit (.long 1))) (.argCons ".f4" (.proj (.var 1) ".f4") (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.var 1) ".f5") (.lit (.long 1))) .recNil)))))))))))

@[unfolds] theorem selectKeyStepG_subst (P : Prim) (σ : Nat → Term) :
    (selectKeyStepG P).subst σ = selectKeyStepG P := rfl

@[unfolds] theorem selectKeyStepG_rename (P : Prim) (ξ : Nat → Nat) :
    (selectKeyStepG P).rename ξ = selectKeyStepG P := rfl

/-- The loop at keys that are `long`. -/
def selectKeyStep : Term := selectKeyStepG .long

def selectKeysG (P : Prim) : Term :=
  .fixfn (.let_ (.anew (.alen (.proj (.var 0) ".f1"))) (.let_ (.app (selectKeyStepG P) (.argCons ".f0" (.proj (.var 1) ".f0") (.argCons ".f1" (.lit (.long 0)) (.argCons ".f2" (.proj (.var 1) ".f1") (.argCons ".f3" (.lit (.long 0)) (.argCons ".f4" (.var 0) (.argCons ".f5" (.lit (.long 0)) .recNil))))))) (.var 1)))

@[unfolds] theorem selectKeysG_subst (P : Prim) (σ : Nat → Term) :
    (selectKeysG P).subst σ = selectKeysG P := rfl

@[unfolds] theorem selectKeysG_rename (P : Prim) (ξ : Nat → Nat) :
    (selectKeysG P).rename ξ = selectKeysG P := rfl

/-- `selectKeys` at keys that are `long`. -/
def selectKeysFn : Term := selectKeysG .long

@[unfolds] theorem selectKeysFn_subst (σ : Nat → Term) : selectKeysFn.subst σ = selectKeysFn := rfl

@[unfolds] theorem selectKeysFn_rename (ξ : Nat → Nat) : selectKeysFn.rename ξ = selectKeysFn := rfl

theorem selectKeyStep_call {P : Prim} {μ : Store} {a : Nat} : Step μ (.app (selectKeyStepG P) (.loc a)) μ
    (.ite (.ite (.op2 (.cmp .gte .long) (.proj (.loc a) ".f1") (.alen (.proj (.loc a) ".f0"))) (.lit (.bool true)) (.op2 (.cmp .gte .long) (.proj (.loc a) ".f3") (.alen (.proj (.loc a) ".f4")))) (.let_ (.acut (.proj (.loc a) ".f4") (.proj (.loc a) ".f5")) (.proj (.loc a) ".f3")) (.ite (.op2 (.cmp .lt P) (.proj (.aidx .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f1")) ".f0") (.aidx .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f3"))) (.app (selectKeyStepG P) (.argCons ".f0" (.proj (.loc a) ".f0") (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.loc a) ".f1") (.lit (.long 1))) (.argCons ".f2" (.proj (.loc a) ".f2") (.argCons ".f3" (.proj (.loc a) ".f3") (.argCons ".f4" (.proj (.loc a) ".f4") (.argCons ".f5" (.proj (.loc a) ".f5") .recNil))))))) (.ite (.op2 (.cmp .lt P) (.aidx .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f3")) (.proj (.aidx .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f1")) ".f0")) (.app (selectKeyStepG P) (.argCons ".f0" (.proj (.loc a) ".f0") (.argCons ".f1" (.proj (.loc a) ".f1") (.argCons ".f2" (.proj (.loc a) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1))) (.argCons ".f4" (.proj (.loc a) ".f4") (.argCons ".f5" (.proj (.loc a) ".f5") .recNil))))))) (.let_ (.aset .checked (.proj (.loc a) ".f4") (.proj (.loc a) ".f5") (.aidx .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f1"))) (.app (selectKeyStepG P) (.argCons ".f0" (.proj (.loc a) ".f0") (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.loc a) ".f1") (.lit (.long 1))) (.argCons ".f2" (.proj (.loc a) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1))) (.argCons ".f4" (.proj (.loc a) ".f4") (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.loc a) ".f5") (.lit (.long 1))) .recNil))))))))))) :=
  Step.betaFix .loc

theorem selectKeysFn_callv {P : Prim} {μ : Store} {v : Term} (hv : Value v) [Closed v] :
    Step μ (.app (selectKeysG P) v) μ
    (.let_ (.anew (.alen (.proj v ".f1"))) (.let_ (.app (selectKeyStepG P) (.argCons ".f0" (.proj v ".f0") (.argCons ".f1" (.lit (.long 0)) (.argCons ".f2" (.proj v ".f1") (.argCons ".f3" (.lit (.long 0)) (.argCons ".f4" (.var 0) (.argCons ".f5" (.lit (.long 0)) .recNil))))))) (.var 1))) := by
  have h : Step μ (.app (selectKeysG P) v) μ _ := Step.betaFix hv
  simp only [unfolds] at h
  exact h

/--
`selectKeysFrom`: `selectKeys` from a place in the keys, which answers the
place the loop came to with the array.

    selectKeysFrom kvs ks i = do { r = newArray(length(ks)); n = selectKeyStep(kvs, 0L, ks, i, r, 0L); return (n,r) }
-/
def selectKeysFromG (P : Prim) : Term :=
  .fixfn (.let_ (.anew (.alen (.proj (.var 0) ".f1"))) (.let_ (.app (selectKeyStepG P) (.argCons ".f0" (.proj (.var 1) ".f0") (.argCons ".f1" (.lit (.long 0)) (.argCons ".f2" (.proj (.var 1) ".f1") (.argCons ".f3" (.proj (.var 1) ".f2") (.argCons ".f4" (.var 0) (.argCons ".f5" (.lit (.long 0)) .recNil))))))) (.recCons ".f0" (.var 0) (.recCons ".f1" (.var 1) .recNil))))

@[unfolds] theorem selectKeysFromG_subst (P : Prim) (σ : Nat → Term) :
    (selectKeysFromG P).subst σ = selectKeysFromG P := rfl

@[unfolds] theorem selectKeysFromG_rename (P : Prim) (ξ : Nat → Nat) :
    (selectKeysFromG P).rename ξ = selectKeysFromG P := rfl

/-- `selectKeysFrom` at keys that are `long`. -/
def selectKeysFromFn : Term := selectKeysFromG .long

@[unfolds] theorem selectKeysFromFn_subst (σ : Nat → Term) :
    selectKeysFromFn.subst σ = selectKeysFromFn := rfl

@[unfolds] theorem selectKeysFromFn_rename (ξ : Nat → Nat) :
    selectKeysFromFn.rename ξ = selectKeysFromFn := rfl

theorem selectKeysFromFn_callv {P : Prim} {μ : Store} {v : Term} (hv : Value v) [Closed v] :
    Step μ (.app (selectKeysFromG P) v) μ
    (.let_ (.anew (.alen (.proj v ".f1"))) (.let_ (.app (selectKeyStepG P) (.argCons ".f0" (.proj v ".f0") (.argCons ".f1" (.lit (.long 0)) (.argCons ".f2" (.proj v ".f1") (.argCons ".f3" (.proj v ".f2") (.argCons ".f4" (.var 0) (.argCons ".f5" (.lit (.long 0)) .recNil))))))) (.recCons ".f0" (.var 0) (.recCons ".f1" (.var 1) .recNil)))) := by
  have h : Step μ (.app (selectKeysFromG P) v) μ _ := Step.betaFix hv
  simp only [unfolds] at h
  exact h

/-- `unsafeSetLength`, where its arguments are evaluated. -/
macro_rules | `(tactic| step1) => `(tactic| first
  | (apply Step.acutA; step1) | (apply Step.acutN; val; step1))

/-- A comparison whose answer is a hypothesis. -/
macro_rules | `(tactic| step1) => `(tactic| exact Step.op2Eval (by assumption))

/--
Each written cell is a pair that was in the store below `r`, and the pair's
key is a `long` or was not written.
-/
def KeyCells (P : Prim) (μ0 : Store) (r : Nat) (scs : Cells) : Prop :=
  ∀ m x, nth? scs m = some (some x) →
    ∃ (b jb : Nat) (ls : List String) (cs : Cells) (k : Nat),
      RecRef x b jb ∧ b < r ∧ nth? μ0 b = some (.record ls cs) ∧
      idx? (viewLabels ls jb) ".f0" = some k ∧
      (nth? cs (k + jb) = some none ∨
        ∃ c, nth? cs (k + jb) = some (some (.lit c)) ∧ c.prim = P)

/-- Each cell is a constant of the type of the keys or was not written. -/
def PrimCells (P : Prim) (ics : Cells) : Prop :=
  ∀ m, m < ics.length →
    nth? ics m = some none ∨ ∃ c, nth? ics m = some (some (.lit c)) ∧ c.prim = P

/--
A comparison of two constants of a type that has an order is defined: it is
one answer or the other. Which one is nothing the loop's proof needs.
-/
theorem cmp_defined {P : Prim} (o : Cmp) (hP : P.isArith = true) {c1 c2 : Const}
    (h1 : c1.prim = P) (h2 : c2.prim = P) :
    ∃ b, Op2.eval (.cmp o P) c1 c2 = some (.bool b) := by
  subst h1
  cases c1 <;> cases c2 <;> simp [Const.prim, Prim.isArith] at h2 hP <;> exact ⟨_, rfl⟩

/-- Every cell of the two arrays is written, and the key of every pair. -/
def KeysWritten (μ0 : Store) (scs ics : Cells) : Prop :=
  Written scs ∧ Written ics ∧
    ∀ m x b jb ls cs k, nth? scs m = some (some x) → RecRef x b jb →
      nth? μ0 b = some (.record ls cs) → idx? (viewLabels ls jb) ".f0" = some k →
      nth? cs (k + jb) ≠ some none

/-- The end of the loop: the array is made the cells that were written. -/
theorem selectKey_stops {kvs ks a : Nat} {iv jv wv : Int64} {μ : Store} {dcs : Cells}
    (ha : nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5"]
        [some (.loc kvs), some (.lit (.long iv)), some (.loc ks), some (.lit (.long jv)),
          some (.loc r), some (.lit (.long wv))]))
    (hr : nth? μ r = some (.array dcs)) (hw0 : 0 ≤ wv.toInt) (hwl : wv.toInt.toNat ≤ dcs.length)
    (hf : FilledTo wv.toInt.toNat dcs) :
    Reaches μ (.let_ (.acut (.loc r) (.lit (.long wv))) (.proj (.loc a) ".f3"))
      (fun μ' e' => (∃ jf, e' = .lit (.long jf)) ∧
        (∃ dcs', nth? μ' r = some (.array dcs') ∧ Written dcs') ∧ Tr R r μ μ') := by
  have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
  have ha' : nth? (setNth μ r (.array (dcs.take wv.toInt.toNat))) a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5"]
        [some (.loc kvs), some (.lit (.long iv)), some (.loc ks), some (.lit (.long jv)),
          some (.loc r), some (.lit (.long wv))]) := by
    rw [nth?_setNth_ne μ r a _ har]; exact ha
  apply Reaches.step (.let_ (.cut hr hw0 hwl))
  adv
  exact Reaches.done ⟨⟨_, rfl⟩, ⟨_, nth?_setNth_eq _ _ _ (nth?_lt _ _ _ hr), hf.take hwl⟩,
    Tr.cut hr _⟩

set_option maxHeartbeats 4000000 in
/--
`selectKeyStep(kvs, i, ks, j, r, w)`, where `r` is as long as `ks` is read to
be, its cells below `w` are written and nothing is written to the rest, and
`w` is no more than `j` where `j` is a place in `ks`: it runs to the end with `r` made its first cells,
every one written, or to an error, or to a read of a cell or a key that was
not written. Nothing below `r` in the store is changed.
-/
theorem selectKeyStep_runs {kvs ks : Nat} {scs ics : Cells} {μ0 : Store}
    {P : Prim} (hP : P.isArith = true)
    (hkl : kvs < r) (hsl : ks < r) (hkv : KeyCells P μ0 r scs) (hks : PrimCells P ics)
    (hK0 : 0 ≤ (Int64.ofNat ics.length).toInt) :
    ∀ (k : Nat) (iv jv wv : Int64) (μ : Store) (a : Nat) (dcs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5"]
        [some (.loc kvs), some (.lit (.long iv)), some (.loc ks), some (.lit (.long jv)),
          some (.loc r), some (.lit (.long wv))]) →
      nth? μ kvs = some (.array scs) → nth? μ ks = some (.array ics) →
      nth? μ r = some (.array dcs) → dcs.length = (Int64.ofNat ics.length).toInt.toNat →
      (∀ l, l < r → nth? μ l = nth? μ0 l) → r ≤ μ.length →
      0 ≤ wv.toInt → wv.toInt ≤ (Int64.ofNat ics.length).toInt →
      (0 ≤ jv.toInt → jv.toInt < (Int64.ofNat ics.length).toInt → wv.toInt ≤ jv.toInt) →
      FilledTo wv.toInt.toNat dcs →
      ((Int64.ofNat scs.length).toInt - iv.toInt).toNat +
        ((Int64.ofNat ics.length).toInt - jv.toInt).toNat ≤ k →
      Reaches μ (.app (selectKeyStepG P) (.loc a)) (fun μ' e' =>
        ((∃ jf, e' = .lit (.long jf)) ∧ (∃ dcs', nth? μ' r = some (.array dcs') ∧ Written dcs') ∧
          Tr R r μ μ') ∨
        Fault .error μ' e' ∨ (Fault .unwritten μ' e' ∧ ¬ KeysWritten μ0 scs ics)) := by
  intro k
  induction k using Nat.strongRecOn with
  | _ k ih =>
    intro iv jv wv μ a dcs ha hkvs hkss hr hlen hsame hrl hw0 hwle himp hf hm
    have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
    have hwl : wv.toInt.toNat ≤ dcs.length := by omega
    have hkr : kvs ≠ r := Nat.ne_of_lt hkl
    have hsr : ks ≠ r := Nat.ne_of_lt hsl
    apply Reaches.step selectKeyStep_call
    by_cases hc1 : (Int64.ofNat scs.length < iv ∨ iv = Int64.ofNat scs.length)
    · adv
      exact (selectKey_stops ha hr hw0 hwl hf).imp (fun _ _ h => .inl h)
    · obtain ⟨hc1a, hc1b⟩ := not_or.mp hc1
      have hLe : Int64.ofNat dcs.length = Int64.ofNat ics.length := by
        rw [hlen]; exact int64_eq_ofNat _ hK0
      -- (as two bounds, which a step's `simp` does not rewrite the length by)
      have hlen1 : dcs.length ≤ (Int64.ofNat ics.length).toInt.toNat := by omega
      have hlen2 : (Int64.ofNat ics.length).toInt.toNat ≤ dcs.length := by omega
      clear hlen
      by_cases hc2 : (Int64.ofNat ics.length < jv ∨ jv = Int64.ofNat ics.length)
      · adv
        exact (selectKey_stops ha hr hw0 hwl hf).imp (fun _ _ h => .inl h)
      · obtain ⟨hc2a, hc2b⟩ := not_or.mp hc2
        have hiL := int64_gte_false hc1a hc1b
        have hjK' := int64_gte_false hc2a hc2b
        by_cases hin : 0 ≤ iv.toInt ∧ iv.toInt.toNat < scs.length
        case neg =>
          adv
          exact Reaches.done (.inr (.inl (.ite (.op2L (.proj
            (Fault.readIndex (k := .checked) hkvs (by omega)))))))
        obtain ⟨hi0, hil⟩ := hin
        obtain ⟨c, hcell⟩ := nth?_of_lt scs _ hil
        cases c with
        | none =>
          adv
          refine Reaches.done (.inr (.inr ⟨.ite (.op2L (.proj
            (Fault.readUnwritten hkvs hi0 hcell))), fun hW => ?_⟩))
          obtain ⟨v, hv⟩ := hW.1 _ hil
          rw [hcell] at hv
          cases hv
        | some x =>
          obtain ⟨b, jb, ls, cs, kk, hrr, hbr, hb0, hidx, hkey⟩ := hkv _ x hcell
          have hb : nth? μ b = some (.record ls cs) := (hsame b hbr).trans hb0
          rcases hkey with hkey | ⟨n, hkey, hnP⟩
          · adv
            exact Reaches.done (.inr (.inr ⟨.ite (.op2L (Fault.projUnwritten hrr hb hidx hkey)),
              fun hW => hW.2.2 _ _ _ _ _ _ _ hcell hrr hb0 hidx hkey⟩))
          · by_cases hj0 : 0 ≤ jv.toInt
            case neg =>
              -- the place in the keys is before them
              adv
              exact Reaches.done (.inr (.inl (.ite (.op2R .lit
                (Fault.readIndex (k := .checked) hkss (by omega))))))
            have hwj := himp hj0 hjK'
            have hjN : jv.toInt.toNat < ics.length := by
              have := int64_ofNat_le ics.length hK0; omega
            rcases hks _ hjN with hkj | ⟨m, hkj, hmP⟩
            · adv
              refine Reaches.done (.inr (.inr ⟨.ite (.op2R .lit
                (Fault.readUnwritten hkss hj0 hkj)), fun hW => ?_⟩))
              obtain ⟨v, hv⟩ := hW.2.1 _ hjN
              rw [hkj] at hv
              cases hv
            · have hi1 := int64_succ_of_lt hiL
              have hj1 := int64_succ_of_lt hjK'
              obtain ⟨b1, hlt1⟩ := cmp_defined .lt hP hnP hmP
              obtain ⟨b2, hlt2⟩ := cmp_defined .lt hP hmP hnP
              cases b1 with
              | true =>
                -- the pair's key is less: the next pair
                adv
                refine (ih (k - 1) (by omega) (iv + 1) jv wv _ _ dcs ?ha ?hk ?hs ?hr (by omega) ?hsame
                  ?hrl hw0 hwle himp hf (by omega)).imp ?post
                case ha => sto
                case hk => sto
                case hs => sto
                case hr => sto
                case hsame =>
                  intro l hl
                  exact ((by trs : Tr R r μ _).2.2.1 l hl).trans (hsame l hl)
                case hrl => exact Nat.le_trans hrl (by trs : Tr R r μ _).2.2.2
                case post =>
                  intro μ' e' hq
                  rcases hq with ⟨h1, h2, h3⟩ | hq | hq
                  · exact .inl ⟨h1, h2, (by trs : Tr R r μ _).trans h3⟩
                  · exact .inr (.inl hq)
                  · exact .inr (.inr hq)
              | false =>
                cases b2 with
                | true =>
                  -- the key asked for is less: the next key
                  adv
                  refine (ih (k - 1) (by omega) iv (jv + 1) wv _ _ dcs ?ha ?hk ?hs ?hr (by omega) ?hsame
                    ?hrl hw0 hwle (fun _ _ => by omega) hf (by omega)).imp ?post
                  case ha => sto
                  case hk => sto
                  case hs => sto
                  case hr => sto
                  case hsame =>
                    intro l hl
                    exact ((by trs : Tr R r μ _).2.2.1 l hl).trans (hsame l hl)
                  case hrl => exact Nat.le_trans hrl (by trs : Tr R r μ _).2.2.2
                  case post =>
                    intro μ' e' hq
                    rcases hq with ⟨h1, h2, h3⟩ | hq | hq
                    · exact .inl ⟨h1, h2, (by trs : Tr R r μ _).trans h3⟩
                    · exact .inr (.inl hq)
                    · exact .inr (.inr hq)
                | false =>
                  -- the pair is one that was asked for
                  have hwK : wv.toInt < (Int64.ofNat ics.length).toInt := by omega
                  have hw1 := int64_succ_of_lt hwK
                  have hblank : nth? dcs wv.toInt.toNat = some none :=
                    hf.2 _ (Nat.le_refl _) (by omega)
                  adv
                  -- `r[w] <- kvs[i]`
                  apply Reaches.typed; intro S1 hok1
                  obtain ⟨hxv, A, hxA⟩ := hok1.arrCell hkvs hcell
                  obtain ⟨μ1, x', hcopy, hext⟩ := copy_blank hok1 hxv hxA
                  apply Reaches.step (.let_ (.write hxv hr hw0 hblank hcopy))
                  have hwr : Tr R r μ (setCell μ1 r wv.toInt.toNat (some x')) :=
                    Tr.write hcopy hext hkvs hcell hrl
                  have hrl1 : r ≤ (setCell μ1 r wv.toInt.toNat (some x')).length :=
                    Nat.le_trans hrl hwr.2.2.2
                  adv
                  refine (ih (k - 1) (by omega) (iv + 1) (jv + 1) (wv + 1) _ _
                    (setNth dcs wv.toInt.toNat (some x')) ?ha ?hk ?hs ?hr ?hlen ?hsame
                    ?hrl (by omega) (by omega) (fun _ _ => by omega) ?hf (by omega)).imp ?post
                  case ha => sto
                  case hk => sto
                  case hs => sto
                  case hr => sto
                  case hlen => rw [length_setNth]; omega
                  case hf =>
                    have e : (wv + 1).toInt.toNat = wv.toInt.toNat + 1 := by omega
                    rw [e]
                    exact hf.set (by omega) x'
                  case hsame =>
                    intro l hl
                    exact ((by trs : Tr R r μ _).2.2.1 l hl).trans (hsame l hl)
                  case hrl => exact Nat.le_trans hrl (by trs : Tr R r μ _).2.2.2
                  case post =>
                    intro μ' e' hq
                    rcases hq with ⟨h1, h2, h3⟩ | hq | hq
                    · exact .inl ⟨h1, h2, (by trs : Tr R r μ _).trans h3⟩
                    · exact .inr (.inl hq)
                    · exact .inr (.inr hq)

end HobbesCore
