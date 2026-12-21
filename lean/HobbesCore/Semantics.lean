/-
How terms of the core calculus evaluate: call-by-value, left to right, one
step at a time, against a store that holds the arrays made so far.

Hobbes compiles to native code and has no interpreter to copy these rules
from. They state what the generated code is meant to compute.
-/
import HobbesCore.Store

namespace HobbesCore

/-- Fully evaluated terms. An array is its address in the store. -/
inductive Value : Term → Prop
  | lit {c : Const} : Value (.lit c)
  | lam {b : Term} : Value (.lam b)
  | fixfn {b : Term} : Value (.fixfn b)
  | recNil : Value .recNil
  | recCons {l : String} {e r : Term} : Value e → Value r → Value (.recCons l e r)
  | inj {l : String} {e : Term} : Value e → Value (.inj l e)
  | loc {l : Nat} : Value (.loc l)
  | roll {e : Term} : Value e → Value (.roll e)
  | pack {e : Term} : Value e → Value (.pack e)

/--
`Step μ e μ' e'`: with the store `μ`, `e` evaluates to `e'` in one step, and
leaves the store `μ'`.
-/
inductive Step : Store → Term → Store → Term → Prop
  -- computation
  | op1Eval {μ : Store} {o : Op1} {c c' : Const} :
      o.eval c = some c' → Step μ (.op1 o (.lit c)) μ (.lit c')
  | op2Eval {μ : Store} {o : Op2} {c1 c2 c' : Const} :
      o.eval c1 c2 = some c' → Step μ (.op2 o (.lit c1) (.lit c2)) μ (.lit c')
  | iteTrue {μ : Store} {t e : Term} : Step μ (.ite (.lit (.bool true)) t e) μ t
  | iteFalse {μ : Store} {t e : Term} : Step μ (.ite (.lit (.bool false)) t e) μ e
  | beta {μ : Store} {b v : Term} : Value v → Step μ (.app (.lam b) v) μ (b.subst0 v)
  | betaFix {μ : Store} {b v : Term} :
      Value v → Step μ (.app (.fixfn b) v) μ (b.subst (instTm2 v (.fixfn b)))
  | letV {μ : Store} {v b : Term} : Value v → Step μ (.let_ v b) μ (b.subst0 v)
  | projHere {μ : Store} {l : String} {v r : Term} :
      Value v → Value r → Step μ (.proj (.recCons l v r) l) μ v
  | projThere {μ : Store} {l l' : String} {v r : Term} :
      l ≠ l' → Value v → Value r → Step μ (.proj (.recCons l' v r) l) μ (.proj r l)
  | caseHere {μ : Store} {l : String} {v b r : Term} :
      Value v → Step μ (.vcase (.inj l v) l b r) μ (b.subst0 v)
  | caseThere {μ : Store} {l l' : String} {v b r : Term} :
      l' ≠ l → Value v → Step μ (.vcase (.inj l' v) l b r) μ (r.subst0 (.inj l' v))
  /-- The empty array is a new array with no cells. -/
  | mkNil {μ : Store} : Step μ .arrNil (μ ++ [[]]) (.loc μ.length)
  /-- Putting an element in front of an array makes a new array. -/
  | mkCons {μ : Store} {l : Nat} {cs : Cells} {v : Term} :
      Value v → nth? μ l = some cs →
      Step μ (.arrCons v (.loc l)) (μ ++ [some v :: cs]) (.loc μ.length)
  /-- A new array of `n` elements has `n` cells, none of them written. -/
  | newArray {μ : Store} {n : Int64} :
      0 ≤ n.toInt →
      Step μ (.anew (.lit (.long n))) (μ ++ [List.replicate n.toInt.toNat none]) (.loc μ.length)
  /-- Reading a cell that has been written gives what was written. -/
  | read {μ : Store} {l : Nat} {cs : Cells} {n : Int64} {v : Term} :
      nth? μ l = some cs → 0 ≤ n.toInt → nth? cs n.toInt.toNat = some (some v) →
      Step μ (.aidx (.loc l) (.lit (.long n))) μ v
  | length {μ : Store} {l : Nat} {cs : Cells} :
      nth? μ l = some cs →
      Step μ (.alen (.loc l)) μ (.lit (.long (Int64.ofNat cs.length)))
  /-- Writing a cell changes the store, and every reference to the array sees it. -/
  | write {μ : Store} {l : Nat} {cs : Cells} {n : Int64} {v : Term} :
      Value v → nth? μ l = some cs → 0 ≤ n.toInt → n.toInt.toNat < cs.length →
      Step μ (.aset (.loc l) (.lit (.long n)) v)
        (setNth μ l (setNth cs n.toInt.toNat (some v))) (.lit .unit)
  | unrollRoll {μ : Store} {v : Term} : Value v → Step μ (.unroll (.roll v)) μ v
  | unpackPack {μ : Store} {v b : Term} : Value v → Step μ (.unpack (.pack v) b) μ (b.subst0 v)
  -- evaluation inside a term
  | op1 {μ μ' : Store} {o : Op1} {a a' : Term} : Step μ a μ' a' → Step μ (.op1 o a) μ' (.op1 o a')
  | op2L {μ μ' : Store} {o : Op2} {a a' b : Term} : Step μ a μ' a' → Step μ (.op2 o a b) μ' (.op2 o a' b)
  | op2R {μ μ' : Store} {o : Op2} {a b b' : Term} :
      Value a → Step μ b μ' b' → Step μ (.op2 o a b) μ' (.op2 o a b')
  | ite {μ μ' : Store} {c c' t e : Term} : Step μ c μ' c' → Step μ (.ite c t e) μ' (.ite c' t e)
  | appL {μ μ' : Store} {f f' a : Term} : Step μ f μ' f' → Step μ (.app f a) μ' (.app f' a)
  | appR {μ μ' : Store} {f a a' : Term} : Value f → Step μ a μ' a' → Step μ (.app f a) μ' (.app f a')
  | let_ {μ μ' : Store} {e e' b : Term} : Step μ e μ' e' → Step μ (.let_ e b) μ' (.let_ e' b)
  | recConsL {μ μ' : Store} {l : String} {e e' r : Term} :
      Step μ e μ' e' → Step μ (.recCons l e r) μ' (.recCons l e' r)
  | recConsR {μ μ' : Store} {l : String} {e r r' : Term} :
      Value e → Step μ r μ' r' → Step μ (.recCons l e r) μ' (.recCons l e r')
  | proj {μ μ' : Store} {e e' : Term} {l : String} : Step μ e μ' e' → Step μ (.proj e l) μ' (.proj e' l)
  | inj {μ μ' : Store} {l : String} {e e' : Term} : Step μ e μ' e' → Step μ (.inj l e) μ' (.inj l e')
  | vcase {μ μ' : Store} {e e' : Term} {l : String} {b r : Term} :
      Step μ e μ' e' → Step μ (.vcase e l b r) μ' (.vcase e' l b r)
  | absurd {μ μ' : Store} {e e' : Term} : Step μ e μ' e' → Step μ (.absurd e) μ' (.absurd e')
  | arrConsL {μ μ' : Store} {e e' a : Term} : Step μ e μ' e' → Step μ (.arrCons e a) μ' (.arrCons e' a)
  | arrConsR {μ μ' : Store} {e a a' : Term} :
      Value e → Step μ a μ' a' → Step μ (.arrCons e a) μ' (.arrCons e a')
  | aidxL {μ μ' : Store} {a a' i : Term} : Step μ a μ' a' → Step μ (.aidx a i) μ' (.aidx a' i)
  | aidxR {μ μ' : Store} {a i i' : Term} : Value a → Step μ i μ' i' → Step μ (.aidx a i) μ' (.aidx a i')
  | alen {μ μ' : Store} {a a' : Term} : Step μ a μ' a' → Step μ (.alen a) μ' (.alen a')
  | anew {μ μ' : Store} {n n' : Term} : Step μ n μ' n' → Step μ (.anew n) μ' (.anew n')
  | asetA {μ μ' : Store} {a a' i v : Term} :
      Step μ a μ' a' → Step μ (.aset a i v) μ' (.aset a' i v)
  | asetI {μ μ' : Store} {a i i' v : Term} :
      Value a → Step μ i μ' i' → Step μ (.aset a i v) μ' (.aset a i' v)
  | asetV {μ μ' : Store} {a i v v' : Term} :
      Value a → Value i → Step μ v μ' v' → Step μ (.aset a i v) μ' (.aset a i v')
  | roll {μ μ' : Store} {e e' : Term} : Step μ e μ' e' → Step μ (.roll e) μ' (.roll e')
  | unroll {μ μ' : Store} {e e' : Term} : Step μ e μ' e' → Step μ (.unroll e) μ' (.unroll e')
  | pack {μ μ' : Store} {e e' : Term} : Step μ e μ' e' → Step μ (.pack e) μ' (.pack e')
  | unpack {μ μ' : Store} {e e' b : Term} : Step μ e μ' e' → Step μ (.unpack e b) μ' (.unpack e' b)

/-- Zero or more steps. -/
inductive Steps : Store → Term → Store → Term → Prop
  | refl {μ : Store} {e : Term} : Steps μ e μ e
  | step {μ μ' μ'' : Store} {e e' e'' : Term} :
      Step μ e μ' e' → Steps μ' e' μ'' e'' → Steps μ e μ'' e''

/--
`Fault μ e`: the next thing `e` would do, with the store `μ`, is something
the types do not rule out and the rules give no result for. These are the
ways a well-typed program can fail to take a step. Hobbes checks for none of
the first three: reading or writing an array at an index it does not have,
and reading an element of a new array before anything was written to it. The
fourth, asking for an array of negative length, Hobbes stops with an error.
The fifth is an operator that is undefined at its arguments: an integer
division or remainder by zero or of the least number by -1, and a shift by a
distance outside its type. Hobbes checks for none of those either; what the
compiled code does there is up to the machine. The first five rules are
those; the rest find one at the position that evaluates next.
-/
inductive Fault : Store → Term → Prop
  | readIndex {μ : Store} {l : Nat} {cs : Cells} {n : Int64} :
      nth? μ l = some cs → n.toInt < 0 ∨ cs.length ≤ n.toInt.toNat →
      Fault μ (.aidx (.loc l) (.lit (.long n)))
  | readUnwritten {μ : Store} {l : Nat} {cs : Cells} {n : Int64} :
      nth? μ l = some cs → 0 ≤ n.toInt → nth? cs n.toInt.toNat = some none →
      Fault μ (.aidx (.loc l) (.lit (.long n)))
  | writeIndex {μ : Store} {l : Nat} {cs : Cells} {n : Int64} {v : Term} :
      Value v → nth? μ l = some cs → n.toInt < 0 ∨ cs.length ≤ n.toInt.toNat →
      Fault μ (.aset (.loc l) (.lit (.long n)) v)
  | newNegative {μ : Store} {n : Int64} :
      n.toInt < 0 → Fault μ (.anew (.lit (.long n)))
  | op2Undefined {μ : Store} {o : Op2} {c1 c2 : Const} :
      o.eval c1 c2 = none → Fault μ (.op2 o (.lit c1) (.lit c2))
  | op1 {μ : Store} {o : Op1} {a : Term} : Fault μ a → Fault μ (.op1 o a)
  | op2L {μ : Store} {o : Op2} {a b : Term} : Fault μ a → Fault μ (.op2 o a b)
  | op2R {μ : Store} {o : Op2} {a b : Term} : Value a → Fault μ b → Fault μ (.op2 o a b)
  | ite {μ : Store} {c t e : Term} : Fault μ c → Fault μ (.ite c t e)
  | appL {μ : Store} {f a : Term} : Fault μ f → Fault μ (.app f a)
  | appR {μ : Store} {f a : Term} : Value f → Fault μ a → Fault μ (.app f a)
  | let_ {μ : Store} {e b : Term} : Fault μ e → Fault μ (.let_ e b)
  | recConsL {μ : Store} {l : String} {e r : Term} : Fault μ e → Fault μ (.recCons l e r)
  | recConsR {μ : Store} {l : String} {e r : Term} :
      Value e → Fault μ r → Fault μ (.recCons l e r)
  | proj {μ : Store} {e : Term} {l : String} : Fault μ e → Fault μ (.proj e l)
  | inj {μ : Store} {l : String} {e : Term} : Fault μ e → Fault μ (.inj l e)
  | vcase {μ : Store} {e : Term} {l : String} {b r : Term} :
      Fault μ e → Fault μ (.vcase e l b r)
  | absurd {μ : Store} {e : Term} : Fault μ e → Fault μ (.absurd e)
  | arrConsL {μ : Store} {e a : Term} : Fault μ e → Fault μ (.arrCons e a)
  | arrConsR {μ : Store} {e a : Term} : Value e → Fault μ a → Fault μ (.arrCons e a)
  | aidxL {μ : Store} {a i : Term} : Fault μ a → Fault μ (.aidx a i)
  | aidxR {μ : Store} {a i : Term} : Value a → Fault μ i → Fault μ (.aidx a i)
  | alen {μ : Store} {a : Term} : Fault μ a → Fault μ (.alen a)
  | anew {μ : Store} {n : Term} : Fault μ n → Fault μ (.anew n)
  | asetA {μ : Store} {a i v : Term} : Fault μ a → Fault μ (.aset a i v)
  | asetI {μ : Store} {a i v : Term} : Value a → Fault μ i → Fault μ (.aset a i v)
  | asetV {μ : Store} {a i v : Term} :
      Value a → Value i → Fault μ v → Fault μ (.aset a i v)
  | roll {μ : Store} {e : Term} : Fault μ e → Fault μ (.roll e)
  | unroll {μ : Store} {e : Term} : Fault μ e → Fault μ (.unroll e)
  | pack {μ : Store} {e : Term} : Fault μ e → Fault μ (.pack e)
  | unpack {μ : Store} {e b : Term} : Fault μ e → Fault μ (.unpack e b)

end HobbesCore
