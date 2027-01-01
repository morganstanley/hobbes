/-
`whereB` and `selectB`: the places of the bits set in a bit vector, and the
elements of an array at those places.

    whereBs bv i e ns j =
      if (i == e) then do { unsafeSetLength(ns, j); return ns }
      else if (bvIsSet(bv, i)) then
        if (j == length(ns)) then ns else do{ns[j] <- i; return whereBs(bv, i+1, e, ns, j+1)}
      else whereBs(bv, i+1, e, ns, j)
    whereB bv = whereBs(bv, 0L, bvLength(bv), newArray(counts(bvCount8, 0L, convert(bv) :: [byte], 1L)), 0L)

    selectBStep xs idxs i e r j =
      if (i == e) then do { unsafeSetLength(r, j); return r }
      else if (bvIsSet(idxs, i)) then
        if (j == length(r)) then r else do{r[j] <- element(xs,i); return selectBStep(xs, idxs, i+1, e, r, j+1)}
      else selectBStep(xs, idxs, i+1, e, r, j)
    selectB xs idxs = selectBStep(xs, idxs, 0L, bvLength(idxs), newArray(counts(bvCount8, 0L, convert(idxs) :: [byte], 1L)), 0L)

The array is made with a cell for every bit set in the vector's bytes after
the first, by a table of the bits set in a byte (`nybBCounts`), and the loop
writes a cell for each bit set below the vector's length. Nothing here needs
the two counts to agree, or the table to be right. Every write is to the cell
after the last one written, the loop stops where a bit is set and the array is
full, and where it goes on to the end the array is cut to the cells that were
written. So what comes back has every cell written, whatever the bytes of the
vector and whatever the table.

`bvLength` refuses a vector whose first byte (how many bits of its last byte
are in use) does not fit the bytes it has, by a call that stops with an error
and does nothing else (`invalidBitvec`). The model has no operator that only
stops, so the export writes that call as a division by zero, which the model
stops at with an error too. Nothing here needs the comparison either: these
proofs hold of any length.

The table is a value the boot scripts define once. Here it is written out
where `bvCount8` reads it, as the differential test's export writes it (see
`constantTable` in `lean/difftest/export.C`): the model makes the table again
at each use, where the compiled code reads the one there is.
-/
import HobbesCore.RegistryShow

namespace HobbesCore

def eqLIFn : Term :=
  (.fixfn (.op2 (.cmp .eq .long) (.proj (.var 0) ".f0") (.op1 (.conv .i2l) (.proj (.var 0)
    ".f1"))))

@[unfolds] theorem eqLIFn_subst (σ : Nat → Term) : eqLIFn.subst σ = eqLIFn := rfl

@[unfolds] theorem eqLIFn_rename (ξ : Nat → Nat) : eqLIFn.rename ξ = eqLIFn := rfl

def bvIsSetFn : Term :=
  (.fixfn (.let_ (.proj (.var 0) ".f0") (.let_ (.app addILFn (.argCons ".f0" (.lit (.int 1))
    (.argCons ".f1" (.app divLIFn (.argCons ".f0" (.proj (.var 1) ".f1") (.argCons ".f1" (.lit
    (.int 8)) .recNil))) .recNil))) (.let_ (.op1 (.conv .tl2b) (.app remLIFn (.argCons ".f0"
    (.proj (.var 2) ".f1") (.argCons ".f1" (.lit (.int 8)) .recNil)))) (.op2 (.cmp .eq .byte)
    (.op2 (.bit .and .byte) (.op2 (.bit .ashr .byte) (.aidx .checked (.var 2) (.var 1)) (.var 0))
    (.lit (.byte 1))) (.lit (.byte 1)))))))

@[unfolds] theorem bvIsSetFn_subst (σ : Nat → Term) : bvIsSetFn.subst σ = bvIsSetFn := rfl

@[unfolds] theorem bvIsSetFn_rename (ξ : Nat → Nat) : bvIsSetFn.rename ξ = bvIsSetFn := rfl

def bvLengthFn : Term :=
  (.fixfn (.let_ (.proj (.var 0) ".f0") (.let_ (.ite (.op2 (.cmp .gt .long) (.alen (.var 0)) (.lit
    (.long 0))) (.op1 (.conv .b2l) (.aidx .checked (.var 0) (.lit (.long 0)))) (.lit (.long 0)))
    (.let_ (.op2 (.arith .sub .long) (.op2 (.arith .mul .long) (.lit (.long 8)) (.op2 (.arith .sub
    .long) (.alen (.var 1)) (.lit (.long 1)))) (.ite (.op2 (.cmp .eq .long) (.var 0) (.lit (.long
    0))) (.lit (.long 0)) (.op2 (.arith .sub .long) (.lit (.long 8)) (.var 0)))) (.ite (.op2 (.cmp
    .lt .long) (.var 0) (.lit (.long 0))) (.op2 (.arith .div .long) (.alen (.var 2)) (.lit (.long
    0))) (.ite (.op2 (.cmp .gt .long) (.var 1) (.lit (.long 7))) (.op2 (.arith .div .long) (.alen
    (.var 2)) (.lit (.long 0))) (.var 0)))))))

@[unfolds] theorem bvLengthFn_subst (σ : Nat → Term) : bvLengthFn.subst σ = bvLengthFn := rfl

@[unfolds] theorem bvLengthFn_rename (ξ : Nat → Nat) : bvLengthFn.rename ξ = bvLengthFn := rfl

def countsFn : Term :=
  (.fixfn (.ite (.op2 (.cmp .gte .long) (.proj (.var 0) ".f3") (.alen (.proj (.var 0) ".f2")))
    (.proj (.var 0) ".f1") (.app (.var 1) (.argCons ".f0" (.proj (.var 0) ".f0") (.argCons ".f1"
    (.op2 (.arith .add .long) (.proj (.var 0) ".f1") (.app (.proj (.var 0) ".f0") (.argCons ".f0"
    (.aidx .checked (.proj (.var 0) ".f2") (.proj (.var 0) ".f3")) .recNil))) (.argCons ".f2"
    (.proj (.var 0) ".f2") (.argCons ".f3" (.app addLI (.argCons ".f0" (.proj (.var 0) ".f3")
    (.argCons ".f1" (.lit (.int 1)) .recNil))) .recNil)))))))

@[unfolds] theorem countsFn_subst (σ : Nat → Term) : countsFn.subst σ = countsFn := rfl

@[unfolds] theorem countsFn_rename (ξ : Nat → Nat) : countsFn.rename ξ = countsFn := rfl

def whereBsFn : Term :=
  (.fixfn (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f1") (.proj (.var 0) ".f2")) (.let_
    (.acut (.proj (.var 0) ".f3") (.proj (.var 0) ".f4")) (.proj (.var 1) ".f3")) (.ite (.app
    bvIsSetFn (.argCons ".f0" (.proj (.var 0) ".f0") (.argCons ".f1" (.proj (.var 0) ".f1")
    .recNil))) (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f4") (.alen (.proj (.var 0)
    ".f3"))) (.proj (.var 0) ".f3") (.let_ (.aset .checked (.proj (.var 0) ".f3") (.proj (.var
    0) ".f4") (.proj (.var 0) ".f1")) (.app (.var 2) (.argCons ".f0" (.proj (.var 1) ".f0")
    (.argCons ".f1" (.app addLI (.argCons ".f0" (.proj (.var 1) ".f1") (.argCons ".f1" (.lit
    (.int 1)) .recNil))) (.argCons ".f2" (.proj (.var 1) ".f2") (.argCons ".f3" (.proj (.var 1)
    ".f3") (.argCons ".f4" (.app addLI (.argCons ".f0" (.proj (.var 1) ".f4") (.argCons ".f1"
    (.lit (.int 1)) .recNil))) .recNil)))))))) (.app (.var 1) (.argCons ".f0" (.proj (.var 0)
    ".f0") (.argCons ".f1" (.app addLI (.argCons ".f0" (.proj (.var 0) ".f1") (.argCons ".f1"
    (.lit (.int 1)) .recNil))) (.argCons ".f2" (.proj (.var 0) ".f2") (.argCons ".f3" (.proj
    (.var 0) ".f3") (.argCons ".f4" (.proj (.var 0) ".f4") .recNil)))))))))

@[unfolds] theorem whereBsFn_subst (σ : Nat → Term) : whereBsFn.subst σ = whereBsFn := rfl

@[unfolds] theorem whereBsFn_rename (ξ : Nat → Nat) : whereBsFn.rename ξ = whereBsFn := rfl

def selectBStepFn : Term :=
  (.fixfn (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f2") (.proj (.var 0) ".f3")) (.let_
    (.acut (.proj (.var 0) ".f4") (.proj (.var 0) ".f5")) (.proj (.var 1) ".f4")) (.ite (.app
    bvIsSetFn (.argCons ".f0" (.proj (.var 0) ".f1") (.argCons ".f1" (.proj (.var 0) ".f2")
    .recNil))) (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f5") (.alen (.proj (.var 0)
    ".f4"))) (.proj (.var 0) ".f4") (.let_ (.aset .checked (.proj (.var 0) ".f4") (.proj (.var
    0) ".f5") (.app elementFn (.argCons ".f0" (.proj (.var 0) ".f0") (.argCons ".f1" (.proj
    (.var 0) ".f2") .recNil)))) (.app (.var 2) (.argCons ".f0" (.proj (.var 1) ".f0") (.argCons
    ".f1" (.proj (.var 1) ".f1") (.argCons ".f2" (.app addLI (.argCons ".f0" (.proj (.var 1)
    ".f2") (.argCons ".f1" (.lit (.int 1)) .recNil))) (.argCons ".f3" (.proj (.var 1) ".f3")
    (.argCons ".f4" (.proj (.var 1) ".f4") (.argCons ".f5" (.app addLI (.argCons ".f0" (.proj
    (.var 1) ".f5") (.argCons ".f1" (.lit (.int 1)) .recNil))) .recNil))))))))) (.app (.var 1)
    (.argCons ".f0" (.proj (.var 0) ".f0") (.argCons ".f1" (.proj (.var 0) ".f1") (.argCons
    ".f2" (.app addLI (.argCons ".f0" (.proj (.var 0) ".f2") (.argCons ".f1" (.lit (.int 1))
    .recNil))) (.argCons ".f3" (.proj (.var 0) ".f3") (.argCons ".f4" (.proj (.var 0) ".f4")
    (.argCons ".f5" (.proj (.var 0) ".f5") .recNil))))))))))

@[unfolds] theorem selectBStepFn_subst (σ : Nat → Term) : selectBStepFn.subst σ = selectBStepFn := rfl

@[unfolds] theorem selectBStepFn_rename (ξ : Nat → Nat) : selectBStepFn.rename ξ = selectBStepFn := rfl

def bvCount8G (t : Term) : Term :=
  (.fixfn (.let_ (.op1 (.conv .b2l) (.proj (.var 0) ".f0")) (.let_ (.aidx .checked t (.app
    divLIFn (.argCons ".f0" (.var 0) (.argCons ".f1" (.lit (.int 2)) .recNil)))) (.op1 (.conv
    .b2l) (.ite (.app eqLIFn (.argCons ".f0" (.app remLIFn (.argCons ".f0" (.var 1) (.argCons
    ".f1" (.lit (.int 2)) .recNil))) (.argCons ".f1" (.lit (.int 0)) .recNil))) (.op2 (.bit .ashr
    .byte) (.var 0) (.lit (.byte 4))) (.op2 (.bit .and .byte) (.var 0) (.lit (.byte 15))))))))

@[unfolds] theorem bvCount8G_subst (t : Term) [Closed t] (σ : Nat → Term) :
    (bvCount8G t).subst σ = bvCount8G t := by
  simp only [bvCount8G, unfolds]

@[unfolds] theorem bvCount8G_rename (t : Term) [Closed t] (ξ : Nat → Nat) :
    (bvCount8G t).rename ξ = bvCount8G t := by
  simp only [bvCount8G, unfolds]

def whereBG (t : Term) : Term :=
  (.fixfn (.app whereBsFn (.argCons ".f0" (.proj (.var 0) ".f0") (.argCons ".f1" (.lit (.long 0))
    (.argCons ".f2" (.app bvLengthFn (.argCons ".f0" (.proj (.var 0) ".f0") .recNil)) (.argCons
    ".f3" (.anew (.app countsFn (.argCons ".f0" (bvCount8G t) (.argCons ".f1" (.lit (.long 0))
    (.argCons ".f2" (.proj (.var 0) ".f0") (.argCons ".f3" (.lit (.long 1)) .recNil))))))
    (.argCons ".f4" (.lit (.long 0)) .recNil)))))))

@[unfolds] theorem whereBG_subst (t : Term) [Closed t] (σ : Nat → Term) :
    (whereBG t).subst σ = whereBG t := by
  simp only [whereBG, unfolds]

@[unfolds] theorem whereBG_rename (t : Term) [Closed t] (ξ : Nat → Nat) :
    (whereBG t).rename ξ = whereBG t := by
  simp only [whereBG, unfolds]

def selectBG (t : Term) : Term :=
  (.fixfn (.app selectBStepFn (.argCons ".f0" (.proj (.var 0) ".f0") (.argCons ".f1" (.proj (.var
    0) ".f1") (.argCons ".f2" (.lit (.long 0)) (.argCons ".f3" (.app bvLengthFn (.argCons ".f0"
    (.proj (.var 0) ".f1") .recNil)) (.argCons ".f4" (.anew (.app countsFn (.argCons ".f0"
    (bvCount8G t) (.argCons ".f1" (.lit (.long 0)) (.argCons ".f2" (.proj (.var 0) ".f1")
    (.argCons ".f3" (.lit (.long 1)) .recNil)))))) (.argCons ".f5" (.lit (.long 0))
    .recNil))))))))

@[unfolds] theorem selectBG_subst (t : Term) [Closed t] (σ : Nat → Term) :
    (selectBG t).subst σ = selectBG t := by
  simp only [selectBG, unfolds]

@[unfolds] theorem selectBG_rename (t : Term) [Closed t] (ξ : Nat → Nat) :
    (selectBG t).rename ξ = selectBG t := by
  simp only [selectBG, unfolds]

/-! ## Runs by the shape of the term

The functions here compute with bytes and counts whose values the proofs have
no need of. So the steps of a run are taken from the term's type: an operator
on two values steps to a constant or stops with an error, a checked read
steps to the cell, stops with an error, or reads a cell that was not written.
`Foc C μ e Q` is a run of `C e` that starts in `e`, the part that is evaluated
next.
-/

variable {R : Term → Prop}

theorem EvalCtx.ite (t e : Term) : EvalCtx (fun c => .ite c t e) :=
  ⟨.ite, .ite, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩

theorem EvalCtx.op1 (o : Op1) : EvalCtx (fun a => .op1 o a) :=
  ⟨.op1, .op1, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩

theorem EvalCtx.op2L (o : Op2) (b : Term) : EvalCtx (fun a => .op2 o a b) :=
  ⟨.op2L, .op2L, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩

theorem EvalCtx.op2R (o : Op2) {a : Term} (ha : Value a) : EvalCtx (fun b => .op2 o a b) :=
  ⟨.op2R ha, .op2R ha, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩

theorem EvalCtx.aidxL (k : Bounds) (i : Term) : EvalCtx (fun a => .aidx k a i) :=
  ⟨.aidxL, .aidxL, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩

theorem EvalCtx.aidxR (k : Bounds) {a : Term} (ha : Value a) : EvalCtx (fun i => .aidx k a i) :=
  ⟨.aidxR ha, .aidxR ha, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩

theorem EvalCtx.arrConsR {e : Term} (he : Value e) : EvalCtx (fun a => .arrCons e a) :=
  ⟨.arrConsR he, .arrConsR he, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩

/--
How a run ends here: where it was to get to, at an error, or at a read of what
was not written, and that only where `N` holds.
-/
def Outc (P : Store → Term → Prop) (N : Prop) : Store → Term → Prop :=
  fun μ e => P μ e ∨ Fault .error μ e ∨ (Fault .unwritten μ e ∧ N)

/-- A run of `C e`, where `e` is the part of it that is evaluated next. -/
def Foc (C : Term → Term) (μ : Store) (e : Term) (Q : Store → Term → Prop) : Prop :=
  EvalCtx C → Reaches μ (C e) Q

theorem Foc.start {μ : Store} {e : Term} {Q : Store → Term → Prop}
    (h : Foc (fun t => t) μ e Q) : Reaches μ e Q := h EvalCtx.id

section
variable {C : Term → Term} {μ : Store} {Q : Store → Term → Prop}

theorem Foc.let_ {e b : Term} (h : Foc (fun t => C (.let_ t b)) μ e Q) : Foc C μ (.let_ e b) Q :=
  fun hC => h (hC.comp (EvalCtx.let_ b))

theorem Foc.ite {c t e : Term} (h : Foc (fun u => C (.ite u t e)) μ c Q) :
    Foc C μ (.ite c t e) Q := fun hC => h (hC.comp (EvalCtx.ite t e))

theorem Foc.op1 {o : Op1} {a : Term} (h : Foc (fun u => C (.op1 o u)) μ a Q) :
    Foc C μ (.op1 o a) Q := fun hC => h (hC.comp (EvalCtx.op1 o))

theorem Foc.op2L {o : Op2} {a b : Term} (h : Foc (fun u => C (.op2 o u b)) μ a Q) :
    Foc C μ (.op2 o a b) Q := fun hC => h (hC.comp (EvalCtx.op2L o b))

theorem Foc.op2R {o : Op2} {a b : Term} (ha : Value a) (h : Foc (fun u => C (.op2 o a u)) μ b Q) :
    Foc C μ (.op2 o a b) Q := fun hC => h (hC.comp (EvalCtx.op2R o ha))

theorem Foc.aidxL {k : Bounds} {a i : Term} (h : Foc (fun u => C (.aidx k u i)) μ a Q) :
    Foc C μ (.aidx k a i) Q := fun hC => h (hC.comp (EvalCtx.aidxL k i))

theorem Foc.aidxR {k : Bounds} {a i : Term} (ha : Value a)
    (h : Foc (fun u => C (.aidx k a u)) μ i Q) : Foc C μ (.aidx k a i) Q :=
  fun hC => h (hC.comp (EvalCtx.aidxR k ha))

theorem Foc.appR {f a : Term} (hf : Value f) (h : Foc (fun u => C (.app f u)) μ a Q) :
    Foc C μ (.app f a) Q := fun hC => h (hC.comp (EvalCtx.appR hf))

theorem Foc.argConsL {l : String} {e r : Term} (h : Foc (fun u => C (.argCons l u r)) μ e Q) :
    Foc C μ (.argCons l e r) Q := fun hC => h (hC.comp (EvalCtx.argConsL l r))

theorem Foc.argConsR {l : String} {e r : Term} (he : Value e)
    (h : Foc (fun u => C (.argCons l e u)) μ r Q) : Foc C μ (.argCons l e r) Q :=
  fun hC => h (hC.comp (EvalCtx.argConsR l he))

theorem Foc.asetV {k : Bounds} {a i v : Term} (ha : Value a) (hi : Value i)
    (h : Foc (fun u => C (.aset k a i u)) μ v Q) : Foc C μ (.aset k a i v) Q :=
  fun hC => h (hC.comp (EvalCtx.asetV ha hi))

theorem Foc.anew {n : Term} (h : Foc (fun u => C (.anew u)) μ n Q) : Foc C μ (.anew n) Q :=
  fun hC => h (hC.comp EvalCtx.anew)

/-- A run that is already known, then the rest. -/
theorem Foc.steps {μ' : Store} {e e' : Term} (h : Steps μ e μ' e') (k : Reaches μ' (C e') Q) :
    Foc C μ e Q := fun hC => Reaches.steps (hC.steps h) k

variable {P : Store → Term → Prop} {N : Prop}

/-- The run of the part, then the run of the rest from where the part got to. -/
theorem Foc.sub {e : Term} (h1 : Reaches μ e (Outc P N))
    (h2 : ∀ μ' e', P μ' e' → Reaches μ' (C e') (Outc Q N)) : Foc C μ e (Outc Q N) :=
  fun hC => Reaches.ctx hC h1 (fun μ' e' h => by
    rcases h with h | h | ⟨h, n⟩
    · exact h2 _ _ h
    · exact .done (.inr (.inl (hC.fault h)))
    · exact .done (.inr (.inr ⟨hC.fault h, n⟩)))

/-- An operator on two values: a constant, or an error where it is not defined. -/
theorem Foc.op2C {o : Op2} {x y : Term} (hx : Value x) (hy : Value y)
    (k : ∀ c, Reaches μ (C (.lit c)) (Outc Q N)) : Foc C μ (.op2 o x y) (Outc Q N) := by
  intro hC S T hok ht
  obtain ⟨B, hb⟩ := hC.typed ht
  rcases progress hok hb with hv | ⟨μ2, t2, hst⟩ | ⟨q, hq⟩
  · cases hv
  · cases hst with
    | op2Eval h => exact Reaches.step (hC.step (.op2Eval h)) (k _) S T hok ht
    | op2L h' => exact (hx.no_step h').elim
    | op2R _ h' => exact (hy.no_step h').elim
  · cases hq with
    | op2Undefined h =>
      exact Reaches.done (.inr (.inl (hC.fault (.op2Undefined h)))) S T hok ht
    | op2L h' => exact (hx.no_fault h').elim
    | op2R _ h' => exact (hy.no_fault h').elim

/-- Arithmetic at `long` on two values: a `long`, or an error where it is not defined. -/
theorem Foc.op2Long {a : Arith} {x y : Term} (hx : Value x) (hy : Value y)
    (k : ∀ n : Int64, Reaches μ (C (.lit (.long n))) (Outc Q N)) :
    Foc C μ (.op2 (.arith a .long) x y) (Outc Q N) := by
  intro hC S T hok ht
  obtain ⟨B, hb⟩ := hC.typed ht
  rcases progress hok hb with hv | ⟨μ2, t2, hst⟩ | ⟨q, hq⟩
  · cases hv
  · cases hst with
    | op2Eval h =>
      obtain ⟨X, _, ht'⟩ := preservation (.op2Eval h) hok hb
      have hB : B = .prim .long := by
        cases hb with
        | op2 hsig _ _ =>
          cases a <;> simp [Op2.sig, Prim.isArith] at hsig <;> (obtain ⟨-, rfl⟩ := hsig; rfl)
      subst hB
      obtain ⟨n, hn⟩ := canon_long .lit ht'
      cases hn
      exact Reaches.step (hC.step (.op2Eval h)) (k n) S T hok ht
    | op2L h' => exact (hx.no_step h').elim
    | op2R _ h' => exact (hy.no_step h').elim
  · cases hq with
    | op2Undefined h =>
      exact Reaches.done (.inr (.inl (hC.fault (.op2Undefined h)))) S T hok ht
    | op2L h' => exact (hx.no_fault h').elim
    | op2R _ h' => exact (hy.no_fault h').elim

/-- An operator on a value: a constant. -/
theorem Foc.op1C {o : Op1} {x : Term} (hx : Value x) (k : ∀ c, Reaches μ (C (.lit c)) Q) :
    Foc C μ (.op1 o x) Q := by
  intro hC S T hok ht
  obtain ⟨B, hb⟩ := hC.typed ht
  rcases progress hok hb with hv | ⟨μ2, t2, hst⟩ | ⟨q, hq⟩
  · cases hv
  · cases hst with
    | op1Eval h => exact Reaches.step (hC.step (.op1Eval h)) (k _) S T hok ht
    | op1 h' => exact (hx.no_step h').elim
  · cases hq with
    | op1 h' => exact (hx.no_fault h').elim

/-- A choice on a value: one side or the other. -/
theorem Foc.iteC {c t e : Term} (hc : Value c) (k1 : Reaches μ (C t) Q) (k2 : Reaches μ (C e) Q) :
    Foc C μ (.ite c t e) Q := by
  intro hC S T hok ht
  obtain ⟨B, hb⟩ := hC.typed ht
  cases hb with
  | ite hcT _ _ =>
    obtain ⟨b, rfl⟩ := canon_bool hc hcT
    cases b
    · exact Reaches.step (hC.step .iteFalse) k2 S T hok ht
    · exact Reaches.step (hC.step .iteTrue) k1 S T hok ht

/--
A checked read of an array at a value: a cell that was written, an error, or
a cell that was not written.
-/
theorem Foc.readC {l : Nat} {cs : Cells} {i : Term} (hl : nth? μ l = some (.array cs))
    (hi : Value i) (hN : ¬ Written cs → N)
    (k : ∀ x m, nth? cs m = some (some x) → Value x → Reaches μ (C x) (Outc Q N)) :
    Foc C μ (.aidx .checked (.loc l) i) (Outc Q N) := by
  intro hC S T hok ht
  obtain ⟨B, hb⟩ := hC.typed ht
  rcases progress hok hb with hv | ⟨μ2, t2, hst⟩ | ⟨q, hq⟩
  · cases hv
  · cases hst with
    | read hl' h0 hcell =>
      rw [hl] at hl'
      cases hl'
      exact Reaches.step (hC.step (.read hl h0 hcell))
        (k _ _ hcell (hok.arrCell hl hcell).1) S T hok ht
    | aidxL h' => exact (Value.loc.no_step h').elim
    | aidxR _ h' => exact (hi.no_step h').elim
  · cases hq with
    | readIndex hl' hb' =>
      exact Reaches.done (.inr (.inl (hC.fault (Fault.readIndex (k := .checked) hl' hb'))))
        S T hok ht
    | readUnwritten hl' h0 hc =>
      rw [hl] at hl'
      cases hl'
      refine Reaches.done (.inr (.inr ⟨hC.fault (.readUnwritten hl h0 hc), hN (fun hW => ?_)⟩))
        S T hok ht
      obtain ⟨v, hv⟩ := hW _ (nth?_lt _ _ _ hc)
      rw [hc] at hv
      cases hv
    | aidxL h' => exact (Value.loc.no_fault h').elim
    | aidxR _ h' => exact (hi.no_fault h').elim

/-- A new array of a value's length: the array, or an error for a negative length. -/
theorem Foc.anewC {x : Term} (hx : Value x)
    (k : ∀ n : Int64, 0 ≤ n.toInt →
      Reaches (μ ++ [.array (List.replicate n.toInt.toNat none)]) (C (.loc μ.length)) (Outc Q N)) :
    Foc C μ (.anew x) (Outc Q N) := by
  intro hC S T hok ht
  obtain ⟨B, hb⟩ := hC.typed ht
  rcases progress hok hb with hv | ⟨μ2, t2, hst⟩ | ⟨q, hq⟩
  · cases hv
  · cases hst with
    | newArray h => exact Reaches.step (hC.step (.newArray h)) (k _ h) S T hok ht
    | anew h' => exact (hx.no_step h').elim
  · cases hq with
    | newNegative h =>
      exact Reaches.done (.inr (.inl (hC.fault (.newNegative h)))) S T hok ht
    | anew h' => exact (hx.no_fault h').elim
end

/-- To the part of the term that is evaluated next, where `t` applies. -/
syntax "foc " tactic : tactic
macro_rules | `(tactic| foc $t) => `(tactic| first
  | $t:tactic
  | (apply Foc.let_; foc $t) | (apply Foc.ite; foc $t) | (apply Foc.op1; foc $t)
  | (apply Foc.op2L; foc $t) | (apply Foc.op2R; val; foc $t)
  | (apply Foc.aidxL; foc $t) | (apply Foc.aidxR; val; foc $t)
  | (apply Foc.appR; val; foc $t)
  | (apply Foc.argConsL; foc $t) | (apply Foc.argConsR; val; foc $t)
  | (apply Foc.asetV; val; val; foc $t) | (apply Foc.anew; foc $t))

syntax "fo " tactic : tactic
macro_rules | `(tactic| fo $t) => `(tactic| (apply Foc.start; foc $t))

/-- An operator on values, whatever it computes. -/
macro "fop2" : tactic => `(tactic| (fo (apply Foc.op2C; val; val); intro _; try dsimp only))
macro "fop1" : tactic => `(tactic| (fo (apply Foc.op1C; val); intro _; try dsimp only))

/-- As `trs`, where an object that is added holds a function that is not written out. -/
syntax "trb" : tactic
macro_rules | `(tactic| trb) => `(tactic| first
  | exact Tr.refl _
  | assumption
  | (apply Tr.snoc; trb; okk;
     (first | rfl | (solve | simp [Obj.cutOk, cellsCutOk, Term.cutOk])); assumption))

/-! ## The functions on a bit vector that the loops call -/

/--
`bvIsSet(bv, i)`: a constant, an error, or a read of a byte that was not
written. It adds to the store and changes nothing in it.
-/
theorem bvIsSet_runs {r : Nat} {μ0 μ : Store} {a bv : Nat} {iv : Int64} {bcs : Cells} {N : Prop}
    (ha : nth? μ a = some (.record [".f0", ".f1"] [some (.loc bv), some (.lit (.long iv))]))
    (hbv : nth? μ bv = some (.array bcs)) (hN : ¬ Written bcs → N)
    (h0 : Tr R r μ0 μ) (hr0 : r ≤ μ0.length) :
    Reaches μ (.app bvIsSetFn (.loc a)) (Outc (fun μ' e' =>
      (∃ c, e' = .lit c) ∧ Tr R r μ0 μ' ∧ Ext μ μ') N) := by
  advcall
  adv
  advcall
  adv
  advcall
  adv
  advcall
  adv
  fo (apply Foc.readC; sto; val)
  · exact hN
  intro x m hcell hxv
  dsimp only
  fop2
  fop2
  fop2
  exact Reaches.done (.inl ⟨⟨_, rfl⟩, by trb, by grows⟩)

/-- The term, where a part of it has been put back in its place. -/
macro "bt" : tactic => `(tactic| try dsimp only)

/-- Each written cell is a constant. -/
def LitCells (cs : Cells) : Prop := ∀ m x, nth? cs m = some (some x) → ∃ c, x = .lit c

/-- A checked read of an array that is in the store. -/
macro "frd" : tactic => `(tactic| (fo (apply Foc.readC; sto; val)))

/-- The store is an earlier one with objects added, some by a run that is known to add only. -/
syntax "grw" : tactic
macro_rules | `(tactic| grw) => `(tactic| first
  | exact Ext.refl | assumption | (apply Ext.append; grw))

/--
The rest of a run of `bvLength`, from where it has worked out the length: that
length, or the error of a vector that is refused, whatever the comparisons
come to.
-/
macro "bvend" : tactic => `(tactic| (
  adv
  fop2
  fo (apply Foc.iteC; val)
  · bt
    adv
    fo (apply Foc.op2Long; val; val)
    intro n
    exact Reaches.done (.inl ⟨⟨_, rfl⟩, by trb, by grows⟩)
  · bt
    adv
    first
    | exact Reaches.done (.inl ⟨⟨_, rfl⟩, by trb, by grows⟩)
    | (fop2
       fo (apply Foc.iteC; val)
       · bt
         adv
         fo (apply Foc.op2Long; val; val)
         intro n
         exact Reaches.done (.inl ⟨⟨_, rfl⟩, by trb, by grows⟩)
       · exact Reaches.done (.inl ⟨⟨_, rfl⟩, by trb, by grows⟩))))

set_option maxHeartbeats 4000000 in
/--
`bvLength(bv)`: a `long`, an error, or a read of a byte that was not written.
-/
theorem bvLength_runs {r : Nat} {μ0 μ : Store} {a bv : Nat} {bcs : Cells} {N : Prop}
    (ha : nth? μ a = some (.record [".f0"] [some (.loc bv)]))
    (hbv : nth? μ bv = some (.array bcs)) (hlit : LitCells bcs) (hN : ¬ Written bcs → N)
    (h0 : Tr R r μ0 μ) (_hr0 : rr ≤ μ0.length) :
    Reaches μ (.app bvLengthFn (.loc a)) (Outc (fun μ' e' =>
      (∃ n, e' = .lit (.long n)) ∧ Tr R r μ0 μ' ∧ Ext μ μ') N) := by
  advcall
  adv
  fop2
  fo (apply Foc.iteC; val)
  · bt
    frd
    · exact hN
    intro x m hcell hxv
    obtain ⟨c, rfl⟩ := hlit _ _ hcell
    bt
    fop1
    adv
    fop2
    fo (apply Foc.iteC; val)
    · bt
      bvend
    · bt
      fop2
      fo (apply Foc.op2Long; val; val)
      intro n
      bt
      bvend
  · bt
    bvend

/-! ## The table of bit counts -/

/-- An array of bytes, written out. -/
def byteLit : List UInt8 → Term
  | [] => .arrNil
  | b :: bs => .arrCons (.lit (.byte b)) (byteLit bs)

theorem byteLit_subst (σ : Nat → Term) : ∀ bs, (byteLit bs).subst σ = byteLit bs
  | [] => rfl
  | b :: bs => by simp only [byteLit, Term.subst, byteLit_subst σ bs]

theorem byteLit_rename (ξ : Nat → Nat) : ∀ bs, (byteLit bs).rename ξ = byteLit bs
  | [] => rfl
  | b :: bs => by simp only [byteLit, Term.rename, byteLit_rename ξ bs]

instance (bs : List UInt8) : Closed (byteLit bs) := ⟨fun σ => byteLit_subst σ bs, fun ξ => byteLit_rename ξ bs⟩

@[simp] theorem byteLit_ok : ∀ bs, (byteLit bs).Ok R
  | [] => trivial
  | _ :: bs => ⟨trivial, byteLit_ok bs⟩

@[simp] theorem byteLit_cutOk : ∀ bs, (byteLit bs).cutOk R = true
  | [] => rfl
  | _ :: bs => by simp [byteLit, Term.cutOk, byteLit_cutOk bs]

/-- The cells of an array of bytes. -/
def litCells (bs : List UInt8) : Cells := bs.map (fun b => some (.lit (.byte b)))

theorem litCells_ok : ∀ bs, cellsOk R (litCells bs)
  | [] => trivial
  | _ :: bs => ⟨trivial, litCells_ok bs⟩

theorem litCells_cutOk : ∀ bs, cellsCutOk R (litCells bs) = true
  | [] => rfl
  | _ :: bs => by simp [litCells, cellsCutOk, Term.cutOk]; exact litCells_cutOk bs

theorem litCells_written (bs : List UInt8) : Written (litCells bs) :=
  cellsOk_written (R := fun _ => False) _ (litCells_ok bs)

theorem copy_lits (μ : Store) : ∀ (bs : List UInt8) (ds : Cells), ds.length = bs.length →
    CopyAll μ ds (litCells bs) μ (litCells bs)
  | [], [], _ => .nil
  | [], _ :: _, h => by cases h
  | _ :: _, [], h => by cases h
  | _ :: bs, _ :: ds, h => .shared .lit (copy_lits μ bs ds (by simpa using h))

theorem length_blank : ∀ cs : Cells, (blank cs).length = cs.length
  | [] => rfl
  | _ :: cs => by simp [blank, length_blank cs]

/--
An array of bytes written out evaluates to an array of those bytes. It adds
to the store and changes nothing in it.
-/
theorem byteLit_steps (μ : Store) : ∀ bs : List UInt8, bs.length < 2 ^ 63 →
    ∃ μ' l, Steps μ (byteLit bs) μ' (.loc l) ∧ nth? μ' l = some (.array (litCells bs)) ∧
      Ext μ μ' ∧ ∀ (r : Nat) (μ0 : Store), Tr R r μ0 μ → r ≤ μ0.length → Tr R r μ0 μ'
  | [], _ => ⟨μ ++ [.array []], μ.length, .step .mkNil .refl, nth?_append_length _ _,
      Ext.refl.append _, fun _ _ h hr => h.snoc (o := .array []) trivial rfl hr⟩
  | b :: bs, hlen => by
    obtain ⟨μ1, l, hs, hl, hext, htr⟩ := byteLit_steps μ bs (by
      simp only [List.length_cons] at hlen; omega)
    have hlen' : (litCells bs).length + 1 < 2 ^ 63 := by
      simp only [litCells, List.length_map]; simpa using hlen
    refine ⟨μ1 ++ [.array (litCells (b :: bs))], μ1.length,
      ((EvalCtx.arrConsR .lit).steps hs).trans (.step (.mkCons .lit hl
        (.shared .lit (copy_lits μ1 bs _ (by rw [length_blank]; simp [litCells]))) hlen') .refl),
      nth?_append_length _ _, hext.append _,
      fun r μ0 h hr => (htr r μ0 h hr).snoc (o := .array (litCells (b :: bs))) (litCells_ok _)
        (litCells_cutOk _) hr⟩

section
variable {C : Term → Term} {μ : Store} {Q : Store → Term → Prop}

/-- The table, then the rest from the store that has it. -/
theorem Foc.table {bs : List UInt8} {r : Nat} {μ0 : Store} (hbs : bs.length < 2 ^ 63)
    (hr0 : r ≤ μ0.length) (h0 : Tr R r μ0 μ)
    (k : ∀ μ' l, nth? μ' l = some (.array (litCells bs)) → Ext μ μ' → Tr R r μ0 μ' →
      Reaches μ' (C (.loc l)) Q) : Foc C μ (byteLit bs) Q := by
  obtain ⟨μ1, l, hs, hl, hext, htr⟩ := byteLit_steps (R := R) μ bs hbs
  exact Foc.steps hs (k μ1 l hl hext (htr r μ0 h0 hr0))
end

@[simp] theorem bvCount8_ok (bs : List UInt8) : (bvCount8G (byteLit bs)).Ok R :=
  .inr (by simp [Term.Ok, divLIFn, remLIFn, eqLIFn])

@[simp] theorem bvCount8_cutOk (bs : List UInt8) : (bvCount8G (byteLit bs)).cutOk R = true := by
  simp [bvCount8G, Term.cutOk, divLIFn, remLIFn, eqLIFn]

set_option maxHeartbeats 4000000 in
/--
`bvCount8(b)`: a constant, or an error. It adds to the store and changes
nothing in it.
-/
theorem bvCount8_runs {bs : List UInt8} (hbs : bs.length < 2 ^ 63) {r : Nat} {μ0 μ : Store}
    {a : Nat} {c : Const} {N : Prop}
    (ha : nth? μ a = some (.record [".f0"] [some (.lit c)]))
    (h0 : Tr R r μ0 μ) (hr0 : r ≤ μ0.length) :
    Reaches μ (.app (bvCount8G (byteLit bs)) (.loc a)) (Outc (fun μ' e' =>
      (∃ c', e' = .lit c') ∧ Tr R r μ0 μ' ∧ Ext μ μ') N) := by
  advcall
  adv
  fop1
  adv
  fo (apply Foc.table (R := R) hbs hr0)
  · trb
  intro μ1 l hl hext h1
  bt
  have hext1 : Ext μ μ1 := Ext.trans (by grows) hext
  adv
  advcall
  adv
  fo (apply Foc.op2Long; val; val)
  intro n
  bt
  frd
  · exact fun h => (h (litCells_written bs)).elim
  intro x m hcell hxv
  bt
  adv
  advcall
  adv
  fo (apply Foc.op2Long; val; val)
  intro n2
  bt
  adv
  advcall
  adv
  fop2
  fo (apply Foc.iteC; val)
  · bt
    fop2
    fop1
    exact Reaches.done (.inl ⟨⟨_, rfl⟩, by trb, by grw⟩)
  · bt
    fop2
    fop1
    exact Reaches.done (.inl ⟨⟨_, rfl⟩, by trb, by grw⟩)

end HobbesCore
