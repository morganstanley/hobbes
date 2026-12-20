/-
How terms of the core calculus evaluate: call-by-value, left to right, one
step at a time.

Hobbes compiles to native code and has no interpreter to copy these rules
from. They state what the generated code is meant to compute.
-/
import HobbesCore.Syntax

namespace HobbesCore

/-- Fully evaluated terms. -/
inductive Value : Term → Prop
  | lit {c : Const} : Value (.lit c)
  | lam {b : Term} : Value (.lam b)
  | fixfn {b : Term} : Value (.fixfn b)
  | recNil : Value .recNil
  | recCons {l : String} {e r : Term} : Value e → Value r → Value (.recCons l e r)
  | inj {l : String} {e : Term} : Value e → Value (.inj l e)
  | arrNil : Value .arrNil
  | arrCons {e a : Term} : Value e → Value a → Value (.arrCons e a)
  | roll {e : Term} : Value e → Value (.roll e)
  | pack {e : Term} : Value e → Value (.pack e)

/-- `Step e e'`: `e` evaluates to `e'` in one step. -/
inductive Step : Term → Term → Prop
  -- computation
  | op1Eval {o : Op1} {c c' : Const} :
      o.eval c = some c' → Step (.op1 o (.lit c)) (.lit c')
  | op2Eval {o : Op2} {c1 c2 c' : Const} :
      o.eval c1 c2 = some c' → Step (.op2 o (.lit c1) (.lit c2)) (.lit c')
  | iteTrue {t e : Term} : Step (.ite (.lit (.bool true)) t e) t
  | iteFalse {t e : Term} : Step (.ite (.lit (.bool false)) t e) e
  | beta {b v : Term} : Value v → Step (.app (.lam b) v) (b.subst0 v)
  | betaFix {b v : Term} :
      Value v → Step (.app (.fixfn b) v) (b.subst (instTm2 v (.fixfn b)))
  | letV {v b : Term} : Value v → Step (.let_ v b) (b.subst0 v)
  | projHere {l : String} {v r : Term} :
      Value v → Value r → Step (.proj (.recCons l v r) l) v
  | projThere {l l' : String} {v r : Term} :
      l ≠ l' → Value v → Value r → Step (.proj (.recCons l' v r) l) (.proj r l)
  | caseHere {l : String} {v b r : Term} :
      Value v → Step (.vcase (.inj l v) l b r) (b.subst0 v)
  | caseThere {l l' : String} {v b r : Term} :
      l' ≠ l → Value v → Step (.vcase (.inj l' v) l b r) (r.subst0 (.inj l' v))
  | idxHere {n : Int64} {v a : Term} :
      n.toInt = 0 → Value v → Value a → Step (.aidx (.arrCons v a) (.lit (.long n))) v
  | idxThere {n : Int64} {v a : Term} :
      0 < n.toInt → Value v → Value a →
      Step (.aidx (.arrCons v a) (.lit (.long n))) (.aidx a (.lit (.long (n - 1))))
  | lenNil : Step (.alen .arrNil) (.lit (.long 0))
  /-- An array is one longer than the array after its first element. -/
  | lenCons {v a : Term} :
      Value v → Value a →
      Step (.alen (.arrCons v a)) (.op2 (.arith .add .long) (.lit (.long 1)) (.alen a))
  | unrollRoll {v : Term} : Value v → Step (.unroll (.roll v)) v
  | unpackPack {v b : Term} : Value v → Step (.unpack (.pack v) b) (b.subst0 v)
  -- evaluation inside a term
  | op1 {o : Op1} {a a' : Term} : Step a a' → Step (.op1 o a) (.op1 o a')
  | op2L {o : Op2} {a a' b : Term} : Step a a' → Step (.op2 o a b) (.op2 o a' b)
  | op2R {o : Op2} {a b b' : Term} :
      Value a → Step b b' → Step (.op2 o a b) (.op2 o a b')
  | ite {c c' t e : Term} : Step c c' → Step (.ite c t e) (.ite c' t e)
  | appL {f f' a : Term} : Step f f' → Step (.app f a) (.app f' a)
  | appR {f a a' : Term} : Value f → Step a a' → Step (.app f a) (.app f a')
  | let_ {e e' b : Term} : Step e e' → Step (.let_ e b) (.let_ e' b)
  | recConsL {l : String} {e e' r : Term} :
      Step e e' → Step (.recCons l e r) (.recCons l e' r)
  | recConsR {l : String} {e r r' : Term} :
      Value e → Step r r' → Step (.recCons l e r) (.recCons l e r')
  | proj {e e' : Term} {l : String} : Step e e' → Step (.proj e l) (.proj e' l)
  | inj {l : String} {e e' : Term} : Step e e' → Step (.inj l e) (.inj l e')
  | vcase {e e' : Term} {l : String} {b r : Term} :
      Step e e' → Step (.vcase e l b r) (.vcase e' l b r)
  | absurd {e e' : Term} : Step e e' → Step (.absurd e) (.absurd e')
  | arrConsL {e e' a : Term} : Step e e' → Step (.arrCons e a) (.arrCons e' a)
  | arrConsR {e a a' : Term} :
      Value e → Step a a' → Step (.arrCons e a) (.arrCons e a')
  | aidxL {a a' i : Term} : Step a a' → Step (.aidx a i) (.aidx a' i)
  | aidxR {a i i' : Term} : Value a → Step i i' → Step (.aidx a i) (.aidx a i')
  | alen {a a' : Term} : Step a a' → Step (.alen a) (.alen a')
  | roll {e e' : Term} : Step e e' → Step (.roll e) (.roll e')
  | unroll {e e' : Term} : Step e e' → Step (.unroll e) (.unroll e')
  | pack {e e' : Term} : Step e e' → Step (.pack e) (.pack e')
  | unpack {e e' b : Term} : Step e e' → Step (.unpack e b) (.unpack e' b)

/-- Zero or more steps. -/
inductive Steps : Term → Term → Prop
  | refl {e : Term} : Steps e e
  | step {e e' e'' : Term} : Step e e' → Steps e' e'' → Steps e e''

/--
`OutOfBounds e`: the next thing `e` would do is read an array at an index it
does not have. Hobbes does not check array indices, so this is the one way a
well-typed program can fail to take a step, and the type system does not rule
it out. The first two rules are the failing reads; the rest find one at the
position that evaluates next.
-/
inductive OutOfBounds : Term → Prop
  | nil {n : Int64} : OutOfBounds (.aidx .arrNil (.lit (.long n)))
  | neg {n : Int64} {v a : Term} :
      n.toInt < 0 → Value v → Value a →
      OutOfBounds (.aidx (.arrCons v a) (.lit (.long n)))
  | op1 {o : Op1} {a : Term} : OutOfBounds a → OutOfBounds (.op1 o a)
  | op2L {o : Op2} {a b : Term} : OutOfBounds a → OutOfBounds (.op2 o a b)
  | op2R {o : Op2} {a b : Term} : Value a → OutOfBounds b → OutOfBounds (.op2 o a b)
  | ite {c t e : Term} : OutOfBounds c → OutOfBounds (.ite c t e)
  | appL {f a : Term} : OutOfBounds f → OutOfBounds (.app f a)
  | appR {f a : Term} : Value f → OutOfBounds a → OutOfBounds (.app f a)
  | let_ {e b : Term} : OutOfBounds e → OutOfBounds (.let_ e b)
  | recConsL {l : String} {e r : Term} : OutOfBounds e → OutOfBounds (.recCons l e r)
  | recConsR {l : String} {e r : Term} :
      Value e → OutOfBounds r → OutOfBounds (.recCons l e r)
  | proj {e : Term} {l : String} : OutOfBounds e → OutOfBounds (.proj e l)
  | inj {l : String} {e : Term} : OutOfBounds e → OutOfBounds (.inj l e)
  | vcase {e : Term} {l : String} {b r : Term} :
      OutOfBounds e → OutOfBounds (.vcase e l b r)
  | absurd {e : Term} : OutOfBounds e → OutOfBounds (.absurd e)
  | arrConsL {e a : Term} : OutOfBounds e → OutOfBounds (.arrCons e a)
  | arrConsR {e a : Term} : Value e → OutOfBounds a → OutOfBounds (.arrCons e a)
  | aidxL {a i : Term} : OutOfBounds a → OutOfBounds (.aidx a i)
  | aidxR {a i : Term} : Value a → OutOfBounds i → OutOfBounds (.aidx a i)
  | alen {a : Term} : OutOfBounds a → OutOfBounds (.alen a)
  | roll {e : Term} : OutOfBounds e → OutOfBounds (.roll e)
  | unroll {e : Term} : OutOfBounds e → OutOfBounds (.unroll e)
  | pack {e : Term} : OutOfBounds e → OutOfBounds (.pack e)
  | unpack {e b : Term} : OutOfBounds e → OutOfBounds (.unpack e b)

end HobbesCore
