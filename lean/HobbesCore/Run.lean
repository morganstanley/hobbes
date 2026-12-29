import HobbesCore.Fill
import HobbesCore.RunAttr

namespace HobbesCore

/-!
## Finding the steps of a run from the shape of the term

The run of a loop is many steps, and which rule each one is by follows from
the term. The tactics here find them: `stps` takes every step up to the next
call of a function, and `call` takes that one.
-/

attribute [unfolds] Term.subst0 Term.subst Term.rename instTm instTm2 upTm upRen
  Nat.succ_eq_add_one Nat.reduceAdd

/-- A term the substitutions of a run leave alone: a value of a type is one. -/
class Closed (t : Term) : Prop where
  subst : ∀ σ : Nat → Term, t.subst σ = t
  rename : ∀ ξ : Nat → Nat, t.rename ξ = t

@[unfolds] theorem Closed.subst_eq (t : Term) [Closed t] (σ : Nat → Term) : t.subst σ = t :=
  Closed.subst σ

@[unfolds] theorem Closed.rename_eq (t : Term) [Closed t] (ξ : Nat → Nat) : t.rename ξ = t :=
  Closed.rename ξ

theorem ne_of_obj {μ : Store} {a b : Nat} {o1 o2 : Obj} (h1 : nth? μ a = some o1)
    (h2 : nth? μ b = some o2) (h : o1 ≠ o2) : a ≠ b := by
  intro e; subst e; rw [h1] at h2; exact h (Option.some.inj h2)

theorem Steps.let_ {μ μ' : Store} {e e' b : Term} (h : Steps μ e μ' e') :
    Steps μ (.let_ e b) μ' (.let_ e' b) := Steps.lift (C := fun t => .let_ t b) .let_ h

syntax "val" : tactic
macro_rules | `(tactic| val) => `(tactic| first
  | exact Value.lit | exact Value.loc | exact Value.fixfn | exact Value.lam | assumption
  | (apply Value.pack; val))

/-- What is at an address of the store, through the writes and additions made to it. -/
syntax "sto" : tactic
macro_rules | `(tactic| sto) => `(tactic| first
  | exact nth?_append_length _ _
  | (apply nth?_setCell_array; sto)
  | (apply Eq.trans (nth?_setCell_ne ?_); sto; assumption)
  | (apply nth?_append_left; sto)
  | assumption
  | (apply Ext.nth; assumption; sto))

/-- What is put in the store is written, and has no `newArray` of its own. -/
syntax "okk" : tactic
macro_rules | `(tactic| okk) => `(tactic| first
  | (solve | simp [Obj.ok, cellsOk, Term.Ok])
  | (solve | simp [Obj.ok, cellsOk, Term.Ok, *]))

/-- Everything in the store is written, but for the arrays that are being filled,
through the writes and additions made to it. -/
syntax "snd" : tactic
macro_rules | `(tactic| snd) => `(tactic| first
  | with_reducible assumption
  | (with_reducible apply SoundM.alloc; snd; okk)
  | (with_reducible apply SoundM.setCell; snd; okk)
  | (with_reducible apply SoundM.new; snd))

/-- The store is an earlier one with objects added. -/
syntax "grows" : tactic
macro_rules | `(tactic| grows) => `(tactic| first
  | exact Ext.refl | (apply Ext.append; grows))

syntax "shr" : tactic
macro_rules | `(tactic| shr) => `(tactic| first
  | assumption
  | exact Shared.lit
  | exact Shared.fixfn
  | exact Shared.lam
  | exact Shared.pack
  | (apply Shared.arr; sto)
  | (apply Shared.setCell; shr; sto)
  | (apply Shared.append; shr))

syntax "cpy" : tactic
macro_rules | `(tactic| cpy) => `(tactic| first
  | exact CopyAll.nil
  | (apply CopyAll.shared; shr; cpy)
  | (apply CopyAll.recNew; exact .loc; sto; cpy; cpy))

/-- One step that is not a call of a function. -/
syntax "step1" : tactic
macro_rules | `(tactic| step1) => `(tactic| first
  | exact Step.iteTrue | exact Step.iteFalse
  | exact Step.mkRecNil
  | exact Step.mkNil
  | (apply Step.mkInj; val; cpy)
  | (apply Step.projRead; exact .loc; sto; rfl; rfl)
  | (apply Step.projRead; assumption; sto; assumption; assumption)
  | (apply Step.mkArgCons; val; exact .loc; sto)
  | (apply Step.mkRecCons; val; exact .loc; sto; cpy)
  | (apply Step.length; sto)
  | (apply Step.newArray; assumption)
  | (apply Step.cell; sto; assumption; assumption)
  | (apply Step.read; sto; assumption; assumption)
  | (apply Step.write; val; sto; assumption; assumption; cpy)
  | exact Step.op2Eval (o := .arith _ _) rfl
  | (apply Step.op2Eval (o := .cmp _ _) (c' := .bool true); simp [Op2.eval, Cmp.app, *]; done)
  | (apply Step.op2Eval (o := .cmp _ _) (c' := .bool false); simp [Op2.eval, Cmp.app, *]; done)
  | exact Step.op1Eval rfl
  | (apply Step.ite; step1) | (apply Step.let_; step1) | (apply Step.proj; step1)
  | (apply Step.alen; step1) | (apply Step.anew; step1) | (apply Step.op1; step1)
  | (apply Step.op2L; step1) | (apply Step.op2R; val; step1)
  | (apply Step.appL; step1) | (apply Step.appR; val; step1)
  | (apply Step.argConsL; step1) | (apply Step.argConsR; val; step1)
  | (apply Step.recConsL; step1) | (apply Step.recConsR; val; step1)
  | (apply Step.asetA; step1) | (apply Step.asetI; val; step1)
  | (apply Step.asetV; val; val; step1)
  | (apply Step.aidxL; step1) | (apply Step.aidxR; val; step1)
  | (apply Step.unpack; step1) | (apply Step.pack; step1) | (apply Step.vcase; step1)
  | (apply Step.inj; step1)
  | (apply Step.acellL; step1) | (apply Step.acellR; val; step1) | (apply Step.rsetE; step1) | (apply Step.rsetV; val; step1))

/-- The step that calls a function, wherever in the term it is the next one. -/
syntax "stepb" : tactic
macro_rules | `(tactic| stepb) => `(tactic| first
  | (apply Step.betaFix; val)
  | (apply Step.ite; stepb) | (apply Step.let_; stepb) | (apply Step.proj; stepb)
  | (apply Step.alen; stepb) | (apply Step.anew; stepb) | (apply Step.op1; stepb)
  | (apply Step.op2L; stepb) | (apply Step.op2R; val; stepb)
  | (apply Step.appL; stepb) | (apply Step.appR; val; stepb)
  | (apply Step.argConsL; stepb) | (apply Step.argConsR; val; stepb)
  | (apply Step.recConsL; stepb) | (apply Step.recConsR; val; stepb)
  | (apply Step.asetA; stepb) | (apply Step.asetI; val; stepb)
  | (apply Step.asetV; val; val; stepb)
  | (apply Step.aidxL; stepb) | (apply Step.aidxR; val; stepb)
  | (apply Step.unpack; stepb) | (apply Step.pack; stepb) | (apply Step.vcase; stepb)
  | (apply Step.inj; stepb)
  | (apply Step.acellL; stepb) | (apply Step.acellR; val; stepb) | (apply Step.rsetE; stepb) | (apply Step.rsetV; val; stepb))

/-- The step that puts the value of a `let` in its body. -/
syntax "stepl" : tactic
macro_rules | `(tactic| stepl) => `(tactic| first
  | (apply Step.letV; val)
  | (apply Step.unpackPack; val)
  | (apply Step.beta; val)
  | (apply Step.caseHere; sto)
  | (apply Step.caseThere; sto; decide)
  | (apply Step.ite; stepl) | (apply Step.let_; stepl) | (apply Step.proj; stepl)
  | (apply Step.alen; stepl) | (apply Step.anew; stepl) | (apply Step.op1; stepl)
  | (apply Step.op2L; stepl) | (apply Step.op2R; val; stepl)
  | (apply Step.appL; stepl) | (apply Step.appR; val; stepl)
  | (apply Step.argConsL; stepl) | (apply Step.argConsR; val; stepl)
  | (apply Step.recConsL; stepl) | (apply Step.recConsR; val; stepl)
  | (apply Step.asetA; stepl) | (apply Step.asetI; val; stepl)
  | (apply Step.asetV; val; val; stepl)
  | (apply Step.aidxL; stepl) | (apply Step.aidxR; val; stepl)
  | (apply Step.unpack; stepl) | (apply Step.pack; stepl) | (apply Step.vcase; stepl)
  | (apply Step.inj; stepl)
  | (apply Step.acellL; stepl) | (apply Step.acellR; val; stepl) | (apply Step.rsetE; stepl) | (apply Step.rsetV; val; stepl))

/-- Every step up to the next call of a function. -/
macro "stps" : tactic => `(tactic| repeat (first
  | apply Steps.step (by step1)
  | (apply Steps.step (by stepl); simp only [unfolds])))
/-- The call of a function. -/
macro "call" : tactic => `(tactic| (apply Steps.step (by stepb); simp only [unfolds]))
theorem Steps.appR {μ μ' : Store} {f e e' : Term} (hf : Value f) (h : Steps μ e μ' e') :
    Steps μ (.app f e) μ' (.app f e') := Steps.lift (C := fun t => .app f t) (.appR hf) h

theorem Steps.anew {μ μ' : Store} {e e' : Term} (h : Steps μ e μ' e') :
    Steps μ (.anew e) μ' (.anew e') := Steps.lift (C := fun t => .anew t) .anew h

theorem Steps.argConsL {μ μ' : Store} {l : String} {e e' r : Term} (h : Steps μ e μ' e') :
    Steps μ (.argCons l e r) μ' (.argCons l e' r) :=
  Steps.lift (C := fun t => .argCons l t r) .argConsL h

theorem Steps.argConsR {μ μ' : Store} {l : String} {e r r' : Term} (he : Value e)
    (h : Steps μ r μ' r') : Steps μ (.argCons l e r) μ' (.argCons l e r') :=
  Steps.lift (C := fun t => .argCons l e t) (.argConsR he) h

theorem Steps.asetV {μ μ' : Store} {k : Bounds} {a i v v' : Term} (ha : Value a) (hi : Value i)
    (h : Steps μ v μ' v') : Steps μ (.aset k a i v) μ' (.aset k a i v') :=
  Steps.lift (C := fun t => .aset k a i t) (.asetV ha hi) h

/-- As `stps`, for a run that carries its typing (`Reaches`). It stops at a write of a
value that is not known to be stored as it is: that one takes `copy_blank`. -/
macro "adv" : tactic => `(tactic| repeat (first
  | apply Reaches.step (by step1)
  | (apply Reaches.step (by stepl); simp only [unfolds])))
/-- As `call`, for a run that carries its typing. -/
macro "advcall" : tactic => `(tactic| (apply Reaches.step (by stepb); simp only [unfolds]))

/-- A run of the part of the term that evaluates next, as a run of the term. What the run
asks of the store is looked up in it. -/
syntax "runin " term : tactic
macro_rules | `(tactic| runin $h) => `(tactic| first
  | (apply $h; first | done | sto)
  | (apply Steps.let_; runin $h) | (apply Steps.anew; runin $h)
  | (apply Steps.argConsL; runin $h) | (apply Steps.argConsR; val; runin $h)
  | (apply Steps.appR; val; runin $h) | (apply Steps.asetV; val; val; runin $h))

/-- Go on from the end of a run that is already known. -/
macro "run " h:term : tactic => `(tactic| (apply Steps.trans; runin $h))

/-- A number that is not negative is the `long` of a natural number. -/
theorem int64_eq_ofNat (x : Int64) (h : 0 ≤ x.toInt) : Int64.ofNat x.toInt.toNat = x := by
  apply Int64.toInt_inj.mp
  have := Int64.toInt_lt x
  rw [Int64.toInt_ofNat_of_lt (by omega)]
  omega

theorem int64_ofNat_succ' (j : Nat) : Int64.ofNat (j + 1) = Int64.ofNat j + 1 := by
  rw [Int64.ofNat_add]; rfl

/-- One less than a number that is not negative. -/
theorem int64_pred (x : Int64) (h : 0 ≤ x.toInt) : (x + -1).toInt = x.toInt - 1 := by
  rw [← Int64.sub_eq_add_neg]
  by_cases h0 : x.toInt = 0
  · have hx : x = 0 := Int64.toInt_inj.mp (by rw [h0, Int64.toInt_zero])
    subst hx
    decide
  · have h1 : (1 : Int64).toInt = 1 := by decide
    rw [Int64.toInt_sub_of_le x 1 (by decide) (by rw [Int64.le_iff_toInt_le, h1]; omega), h1]

theorem int64_ofNat_succ (j : Nat) : Int64.ofNat (j + 1) = Int64.ofNat j + Int32.toInt64 1 := by
  rw [Int64.ofNat_add]; rfl

end HobbesCore
