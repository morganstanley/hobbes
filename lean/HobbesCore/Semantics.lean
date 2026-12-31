/-
How terms of the core calculus evaluate: call-by-value, left to right, one
step at a time, against a store that holds the arrays, records and variants
made so far.

Hobbes compiles to native code and has no interpreter to copy these rules
from. They state what the generated code is meant to compute.
-/
import HobbesCore.Store

namespace HobbesCore

/--
Fully evaluated terms. An array, a record or a variant is its address in the
store.
-/
inductive Value : Term → Prop
  | lit {c : Const} : Value (.lit c)
  | lam {b : Term} : Value (.lam b)
  | fixfn {b : Term} : Value (.fixfn b)
  | loc {l : Nat} : Value (.loc l)
  | roll {e : Term} : Value e → Value (.roll e)
  | pack {e : Term} : Value e → Value (.pack e)
  /-- A record from a later member on is a reference to that record. -/
  | rtail {e : Term} : Value e → Value (.rtail e)

/--
`RecRef v a k`: the value `v` refers to the record at address `a` from its
member `k` on. A record's address refers to all of it, and each `recordTail`
to one member fewer.
-/
inductive RecRef : Term → Nat → Nat → Prop
  | loc {a : Nat} : RecRef (.loc a) a 0
  | tail {v : Term} {a k : Nat} : RecRef v a k → RecRef (.rtail v) a (k + 1)

/--
The values that are stored as they are: a constant, or a reference that the
object it is stored in shares with whoever else holds it. A function, an
array, and a value of recursive or existential type are those.
-/
inductive Shared (μ : Store) : Term → Prop
  | lit {c : Const} : Shared μ (.lit c)
  | lam {b : Term} : Shared μ (.lam b)
  | fixfn {b : Term} : Shared μ (.fixfn b)
  | roll {e : Term} : Shared μ (.roll e)
  | pack {e : Term} : Shared μ (.pack e)
  | arr {l : Nat} {cs : Cells} : nth? μ l = some (.array cs) → Shared μ (.loc l)

/--
`CopyAll μ ds ss μ' rs`: storing the values `ss` in cells that now hold `ds`
leaves the store `μ'` and the cells holding `rs`.

A record, a variant or a fixed-length array is stored in an object by value: the cell gets a copy
that is the cell's own, and members that are records or variants are copied
the same way. Where the cell already holds a record, the copy is written over
that record, member by member, so a reference to it taken earlier sees what
was stored. The same goes for a variant with the constructor the cell's
variant has; one with another constructor gets a new object. Anything else is
stored as it is.
-/
inductive CopyAll : Store → Cells → Cells → Store → Cells → Prop
  | nil {μ : Store} : CopyAll μ [] [] μ []
  /-- Nothing was written to the source cell: nothing is in the copy. -/
  | unwritten {μ μ' : Store} {d : Option Term} {ds ss rs : Cells} :
      CopyAll μ ds ss μ' rs → CopyAll μ (d :: ds) (none :: ss) μ' (none :: rs)
  | shared {μ μ' : Store} {d : Option Term} {v : Term} {ds ss rs : Cells} :
      Shared μ v → CopyAll μ ds ss μ' rs →
      CopyAll μ (d :: ds) (some v :: ss) μ' (some v :: rs)
  /-- A record stored in an unwritten cell is copied to a new record: the
  members the reference is to, where it is to a record from a later member on. -/
  | recNew {μ μ1 μ' : Store} {v : Term} {s k : Nat} {ls : List String} {cs cs1 ds ss rs : Cells} :
      RecRef v s k → nth? μ s = some (.record ls cs) →
      CopyAll μ (blank (cs.drop k)) (cs.drop k) μ1 cs1 →
      CopyAll (μ1 ++ [.record (viewLabels ls k) cs1]) ds ss μ' rs →
      CopyAll μ (none :: ds) (some v :: ss) μ' (some (.loc μ1.length) :: rs)
  /-- A record stored in a cell that holds one is copied over it: over the
  members the cell's reference is to. -/
  | recInto {μ μ1 μ' : Store} {v d : Term} {s k c j : Nat} {ls ls0 : List String}
      {cs cs0 cs1 ds ss rs : Cells} :
      RecRef v s k → RecRef d c j →
      nth? μ s = some (.record ls cs) → nth? μ c = some (.record ls0 cs0) →
      CopyAll μ (cs0.drop j) (cs.drop k) μ1 cs1 →
      CopyAll (setNth μ1 c (.record ls0 (cs0.take j ++ cs1))) ds ss μ' rs →
      CopyAll μ (some d :: ds) (some v :: ss) μ' (some d :: rs)
  /-- A fixed-length array stored in an unwritten cell is copied to a new one. -/
  | farrNew {μ μ1 μ' : Store} {s : Nat} {cs cs1 ds ss rs : Cells} :
      nth? μ s = some (.farray cs) → CopyAll μ (blank cs) cs μ1 cs1 →
      CopyAll (μ1 ++ [.farray cs1]) ds ss μ' rs →
      CopyAll μ (none :: ds) (some (.loc s) :: ss) μ' (some (.loc μ1.length) :: rs)
  /-- A fixed-length array stored in a cell that holds one is copied over it. -/
  | farrInto {μ μ1 μ' : Store} {s c : Nat} {cs cs0 cs1 ds ss rs : Cells} :
      nth? μ s = some (.farray cs) → nth? μ c = some (.farray cs0) →
      CopyAll μ cs0 cs μ1 cs1 →
      CopyAll (setNth μ1 c (.farray cs1)) ds ss μ' rs →
      CopyAll μ (some (.loc c) :: ds) (some (.loc s) :: ss) μ' (some (.loc c) :: rs)
  /-- A variant stored in an unwritten cell is copied to a new variant. -/
  | varNew {μ μ1 μ' : Store} {s : Nat} {l : String} {v v1 : Term} {ds ss rs : Cells} :
      nth? μ s = some (.variant l v) → CopyAll μ [none] [some v] μ1 [some v1] →
      CopyAll (μ1 ++ [.variant l v1]) ds ss μ' rs →
      CopyAll μ (none :: ds) (some (.loc s) :: ss) μ' (some (.loc μ1.length) :: rs)
  /-- A variant stored in a cell that holds one with the same constructor is
  copied over it. -/
  | varInto {μ μ1 μ' : Store} {s c : Nat} {l : String} {v v0 v1 : Term} {ds ss rs : Cells} :
      nth? μ s = some (.variant l v) → nth? μ c = some (.variant l v0) →
      CopyAll μ [some v0] [some v] μ1 [some v1] →
      CopyAll (setNth μ1 c (.variant l v1)) ds ss μ' rs →
      CopyAll μ (some (.loc c) :: ds) (some (.loc s) :: ss) μ' (some (.loc c) :: rs)
  /-- A variant stored in a cell that holds one with another constructor is
  copied to a new variant. -/
  | varOver {μ μ1 μ' : Store} {s c : Nat} {l l0 : String} {v v0 v1 : Term} {ds ss rs : Cells} :
      nth? μ s = some (.variant l v) → nth? μ c = some (.variant l0 v0) → l0 ≠ l →
      CopyAll μ [none] [some v] μ1 [some v1] →
      CopyAll (μ1 ++ [.variant l v1]) ds ss μ' rs →
      CopyAll μ (some (.loc c) :: ds) (some (.loc s) :: ss) μ' (some (.loc μ1.length) :: rs)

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
  /-- The empty record is a new record with no members. -/
  | mkRecNil {μ : Store} : Step μ .recNil (μ ++ [.record [] []]) (.loc μ.length)
  /-- Putting a member in front of a record makes a new record, with a copy
  of the member and of each member the record had. -/
  | mkRecCons {μ μ' : Store} {l : String} {rv : Term} {r j : Nat} {ls : List String}
      {cs cs' : Cells} {v : Term} :
      Value v → RecRef rv r j → nth? μ r = some (.record ls cs) →
      CopyAll μ (none :: blank (cs.drop j)) (some v :: cs.drop j) μ' cs' →
      Step μ (.recCons l v rv) (μ' ++ [.record (l :: viewLabels ls j) cs']) (.loc μ'.length)
  /-- An argument is passed as it is: a record or a variant by reference. -/
  | mkArgCons {μ : Store} {l : String} {rv : Term} {r j : Nat} {ls : List String} {cs : Cells}
      {v : Term} :
      Value v → RecRef rv r j → nth? μ r = some (.record ls cs) →
      Step μ (.argCons l v rv) (μ ++ [.record (l :: viewLabels ls j) (some v :: cs.drop j)])
        (.loc μ.length)
  /-- A member that is a record or a variant is read as a reference to it:
  writing through what was read changes the member. A member of a record
  from a later member on is a member of that record. -/
  | projRead {μ : Store} {l : String} {rv : Term} {r j k : Nat} {ls : List String} {cs : Cells}
      {v : Term} :
      RecRef rv r j → nth? μ r = some (.record ls cs) → idx? (viewLabels ls j) l = some k →
      nth? cs (k + j) = some (some v) →
      Step μ (.proj rv l) μ v
  /-- Writing a member changes the store, and every reference to the record
  sees it. -/
  | projWrite {μ μ' : Store} {l : String} {rv : Term} {r j k : Nat} {ls : List String}
      {cs : Cells} {d c : Option Term} {v : Term} :
      Value v → RecRef rv r j → nth? μ r = some (.record ls cs) →
      idx? (viewLabels ls j) l = some k → nth? cs (k + j) = some d →
      CopyAll μ [d] [some v] μ' [c] →
      Step μ (.rset rv l v) (setCell μ' r (k + j) c) (.lit .unit)
  /-- A variant value is a new variant, with a copy of its payload. -/
  | mkInj {μ μ' : Store} {l : String} {v v' : Term} :
      Value v → CopyAll μ [none] [some v] μ' [some v'] →
      Step μ (.inj l v) (μ' ++ [.variant l v']) (.loc μ'.length)
  /-- A payload that is a record or a variant is seen as a reference to it. -/
  | caseHere {μ : Store} {l : String} {p : Nat} {v b r : Term} :
      nth? μ p = some (.variant l v) → Step μ (.vcase (.loc p) l b r) μ (b.subst0 v)
  | caseThere {μ : Store} {l l' : String} {p : Nat} {v b r : Term} :
      nth? μ p = some (.variant l' v) → l' ≠ l →
      Step μ (.vcase (.loc p) l b r) μ (r.subst0 (.loc p))
  /-- The empty array is a new array with no cells. -/
  | mkNil {μ : Store} : Step μ .arrNil (μ ++ [.array []]) (.loc μ.length)
  /-- Putting an element in front of an array makes a new array, with a copy
  of the element and of each element the array had. An array's length is a
  `long`, so there is no array of 2^63 elements to make: see `Fault.consFull`. -/
  | mkCons {μ μ' : Store} {l : Nat} {cs cs' : Cells} {v : Term} :
      Value v → nth? μ l = some (.array cs) →
      CopyAll μ (none :: blank cs) (some v :: cs) μ' cs' →
      cs.length + 1 < 2 ^ 63 →
      Step μ (.arrCons v (.loc l)) (μ' ++ [.array cs']) (.loc μ'.length)
  /-- A new array of `n` elements has `n` cells, none of them written. -/
  | newArray {μ : Store} {n : Int64} :
      0 ≤ n.toInt →
      Step μ (.anew (.lit (.long n))) (μ ++ [.array (List.replicate n.toInt.toNat none)])
        (.loc μ.length)
  /-- A new zeroed array of `n` elements has `n` cells, each the zero of its type. -/
  | newArrayZ {μ : Store} {p : Prim} {n : Int64} :
      0 ≤ n.toInt →
      Step μ (.anewz p (.lit (.long n)))
        (μ ++ [.array (List.replicate n.toInt.toNat (some (.lit p.zero)))]) (.loc μ.length)
  /-- The record of a cell that has been written, to write a member of. -/
  | cell {μ : Store} {k : Bounds} {ls : List String} {l : Nat} {cs : Cells} {n : Int64}
      {v : Term} :
      nth? μ l = some (.array cs) → 0 ≤ n.toInt → nth? cs n.toInt.toNat = some (some v) →
      Step μ (.acell k ls (.loc l) (.lit (.long n))) μ v
  /-- A cell of an array of records that nothing has been written to is memory
  for a record all the same, and a member of it can be written. The cell is
  given a new record with none of its members written. -/
  | cellNew {μ : Store} {k : Bounds} {ls : List String} {l : Nat} {cs : Cells} {n : Int64} :
      nth? μ l = some (.array cs) → 0 ≤ n.toInt → nth? cs n.toInt.toNat = some none →
      Step μ (.acell k ls (.loc l) (.lit (.long n)))
        (setCell (μ ++ [.record ls (List.replicate ls.length none)]) l n.toInt.toNat
          (some (.loc μ.length)))
        (.loc μ.length)
  /-- Reading a cell that has been written gives what was written. An element
  that is a record or a variant is read as a reference to it. -/
  | read {μ : Store} {k : Bounds} {l : Nat} {cs : Cells} {n : Int64} {v : Term} :
      nth? μ l = some (.array cs) → 0 ≤ n.toInt → nth? cs n.toInt.toNat = some (some v) →
      Step μ (.aidx k (.loc l) (.lit (.long n))) μ v
  | length {μ : Store} {l : Nat} {cs : Cells} :
      nth? μ l = some (.array cs) →
      Step μ (.alen (.loc l)) μ (.lit (.long (Int64.ofNat cs.length)))
  /-- Writing a cell changes the store, and every reference to the array sees it. -/
  | write {μ μ' : Store} {k : Bounds} {l : Nat} {cs : Cells} {n : Int64} {d c : Option Term}
      {v : Term} :
      Value v → nth? μ l = some (.array cs) → 0 ≤ n.toInt → nth? cs n.toInt.toNat = some d →
      CopyAll μ [d] [some v] μ' [c] →
      Step μ (.aset k (.loc l) (.lit (.long n)) v) (setCell μ' l n.toInt.toNat c) (.lit .unit)
  /-- `unsafeSetLength(a, n)` for an `n` that is no more than the array has: the
  array keeps its first `n` cells, and every reference to it sees it that
  long. For any other `n` see `Fault.cutLength`. -/
  | cut {μ : Store} {l : Nat} {cs : Cells} {n : Int64} :
      nth? μ l = some (.array cs) → 0 ≤ n.toInt → n.toInt.toNat ≤ cs.length →
      Step μ (.acut (.loc l) (.lit (.long n))) (setNth μ l (.array (cs.take n.toInt.toNat)))
        (.lit .unit)
  /-- A new fixed-length array of `n` elements has `n` cells, none of them written. -/
  | newFarray {μ : Store} {n : Nat} :
      Step μ (.fnew n) (μ ++ [.farray (List.replicate n none)]) (.loc μ.length)
  /-- A new zeroed fixed-length array of `n` elements has `n` cells, each the zero of its type. -/
  | newFarrayZ {μ : Store} {p : Prim} {n : Nat} :
      Step μ (.fnewz p n) (μ ++ [.farray (List.replicate n (some (.lit p.zero)))]) (.loc μ.length)
  /-- A new record has a cell for each member, none of them written. -/
  | newRecord {μ : Store} {ls : List String} :
      Step μ (.rnew ls) (μ ++ [.record ls (List.replicate ls.length none)]) (.loc μ.length)
  /-- As for an array: an element that is a record, a variant or a
  fixed-length array is read as a reference to it. -/
  | fread {μ : Store} {k : Bounds} {l : Nat} {cs : Cells} {n : Int64} {v : Term} :
      nth? μ l = some (.farray cs) → 0 ≤ n.toInt → nth? cs n.toInt.toNat = some (some v) →
      Step μ (.fidx k (.loc l) (.lit (.long n))) μ v
  | flength {μ : Store} {l : Nat} {cs : Cells} :
      nth? μ l = some (.farray cs) →
      Step μ (.flen (.loc l)) μ (.lit (.long (Int64.ofNat cs.length)))
  | fwrite {μ μ' : Store} {k : Bounds} {l : Nat} {cs : Cells} {n : Int64} {d c : Option Term}
      {v : Term} :
      Value v → nth? μ l = some (.farray cs) → 0 ≤ n.toInt → nth? cs n.toInt.toNat = some d →
      CopyAll μ [d] [some v] μ' [c] →
      Step μ (.fset k (.loc l) (.lit (.long n)) v) (setCell μ' l n.toInt.toNat c) (.lit .unit)
  /-- `saacopy(a, s, n)`, where neither array has fewer than `n` elements: the
  count is compared once, and then each element is read from `s` and written
  to `a`, as an assignment to an element writes it (a record, a variant or a
  fixed-length array by value). An element of `s` that was never written
  stops the copy where it is read. -/
  | fcopy {μ : Store} {k : Bounds} {l r : Nat} {ds ss : Cells} {n : Int64} :
      nth? μ l = some (.farray ds) → nth? μ r = some (.array ss) → 0 ≤ n.toInt →
      n.toInt.toNat ≤ ds.length → n.toInt.toNat ≤ ss.length →
      Step μ (.fcopy k (.loc l) (.loc r) (.lit (.long n))) μ (copyTm l r 0 n.toInt.toNat)
  | unrollRoll {μ : Store} {v : Term} : Value v → Step μ (.unroll (.roll v)) μ v
  /-- A variant taken as one of more constructors is the variant it was. -/
  | vliftV {μ : Store} {v : Term} : Value v → Step μ (.vlift v) μ v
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
  | argConsL {μ μ' : Store} {l : String} {e e' r : Term} :
      Step μ e μ' e' → Step μ (.argCons l e r) μ' (.argCons l e' r)
  | argConsR {μ μ' : Store} {l : String} {e r r' : Term} :
      Value e → Step μ r μ' r' → Step μ (.argCons l e r) μ' (.argCons l e r')
  | proj {μ μ' : Store} {e e' : Term} {l : String} : Step μ e μ' e' → Step μ (.proj e l) μ' (.proj e' l)
  | rsetE {μ μ' : Store} {e e' : Term} {l : String} {v : Term} :
      Step μ e μ' e' → Step μ (.rset e l v) μ' (.rset e' l v)
  | rsetV {μ μ' : Store} {e : Term} {l : String} {v v' : Term} :
      Value e → Step μ v μ' v' → Step μ (.rset e l v) μ' (.rset e l v')
  | inj {μ μ' : Store} {l : String} {e e' : Term} : Step μ e μ' e' → Step μ (.inj l e) μ' (.inj l e')
  | vcase {μ μ' : Store} {e e' : Term} {l : String} {b r : Term} :
      Step μ e μ' e' → Step μ (.vcase e l b r) μ' (.vcase e' l b r)
  | absurd {μ μ' : Store} {e e' : Term} : Step μ e μ' e' → Step μ (.absurd e) μ' (.absurd e')
  | arrConsL {μ μ' : Store} {e e' a : Term} : Step μ e μ' e' → Step μ (.arrCons e a) μ' (.arrCons e' a)
  | arrConsR {μ μ' : Store} {e a a' : Term} :
      Value e → Step μ a μ' a' → Step μ (.arrCons e a) μ' (.arrCons e a')
  | aidxL {μ μ' : Store} {k : Bounds} {a a' i : Term} : Step μ a μ' a' → Step μ (.aidx k a i) μ' (.aidx k a' i)
  | aidxR {μ μ' : Store} {k : Bounds} {a i i' : Term} : Value a → Step μ i μ' i' → Step μ (.aidx k a i) μ' (.aidx k a i')
  | alen {μ μ' : Store} {a a' : Term} : Step μ a μ' a' → Step μ (.alen a) μ' (.alen a')
  | anew {μ μ' : Store} {n n' : Term} : Step μ n μ' n' → Step μ (.anew n) μ' (.anew n')
  | anewz {μ μ' : Store} {p : Prim} {n n' : Term} :
      Step μ n μ' n' → Step μ (.anewz p n) μ' (.anewz p n')
  | acellL {μ μ' : Store} {k : Bounds} {ls : List String} {a a' i : Term} :
      Step μ a μ' a' → Step μ (.acell k ls a i) μ' (.acell k ls a' i)
  | acellR {μ μ' : Store} {k : Bounds} {ls : List String} {a i i' : Term} :
      Value a → Step μ i μ' i' → Step μ (.acell k ls a i) μ' (.acell k ls a i')
  | asetA {μ μ' : Store} {k : Bounds} {a a' i v : Term} :
      Step μ a μ' a' → Step μ (.aset k a i v) μ' (.aset k a' i v)
  | asetI {μ μ' : Store} {k : Bounds} {a i i' v : Term} :
      Value a → Step μ i μ' i' → Step μ (.aset k a i v) μ' (.aset k a i' v)
  | asetV {μ μ' : Store} {k : Bounds} {a i v v' : Term} :
      Value a → Value i → Step μ v μ' v' → Step μ (.aset k a i v) μ' (.aset k a i v')
  | acutA {μ μ' : Store} {a a' n : Term} : Step μ a μ' a' → Step μ (.acut a n) μ' (.acut a' n)
  | acutN {μ μ' : Store} {a n n' : Term} :
      Value a → Step μ n μ' n' → Step μ (.acut a n) μ' (.acut a n')
  | fidxL {μ μ' : Store} {k : Bounds} {a a' i : Term} : Step μ a μ' a' → Step μ (.fidx k a i) μ' (.fidx k a' i)
  | fidxR {μ μ' : Store} {k : Bounds} {a i i' : Term} : Value a → Step μ i μ' i' → Step μ (.fidx k a i) μ' (.fidx k a i')
  | flen {μ μ' : Store} {a a' : Term} : Step μ a μ' a' → Step μ (.flen a) μ' (.flen a')
  | fsetA {μ μ' : Store} {k : Bounds} {a a' i v : Term} :
      Step μ a μ' a' → Step μ (.fset k a i v) μ' (.fset k a' i v)
  | fsetI {μ μ' : Store} {k : Bounds} {a i i' v : Term} :
      Value a → Step μ i μ' i' → Step μ (.fset k a i v) μ' (.fset k a i' v)
  | fsetV {μ μ' : Store} {k : Bounds} {a i v v' : Term} :
      Value a → Value i → Step μ v μ' v' → Step μ (.fset k a i v) μ' (.fset k a i v')
  | fcopyA {μ μ' : Store} {k : Bounds} {a a' s n : Term} :
      Step μ a μ' a' → Step μ (.fcopy k a s n) μ' (.fcopy k a' s n)
  | fcopyS {μ μ' : Store} {k : Bounds} {a s s' n : Term} :
      Value a → Step μ s μ' s' → Step μ (.fcopy k a s n) μ' (.fcopy k a s' n)
  | fcopyN {μ μ' : Store} {k : Bounds} {a s n n' : Term} :
      Value a → Value s → Step μ n μ' n' → Step μ (.fcopy k a s n) μ' (.fcopy k a s n')
  | roll {μ μ' : Store} {e e' : Term} : Step μ e μ' e' → Step μ (.roll e) μ' (.roll e')
  | unroll {μ μ' : Store} {e e' : Term} : Step μ e μ' e' → Step μ (.unroll e) μ' (.unroll e')
  | vlift {μ μ' : Store} {e e' : Term} : Step μ e μ' e' → Step μ (.vlift e) μ' (.vlift e')
  | rtail {μ μ' : Store} {e e' : Term} : Step μ e μ' e' → Step μ (.rtail e) μ' (.rtail e')
  | pack {μ μ' : Store} {e e' : Term} : Step μ e μ' e' → Step μ (.pack e) μ' (.pack e')
  | unpack {μ μ' : Store} {e e' b : Term} : Step μ e μ' e' → Step μ (.unpack e b) μ' (.unpack e' b)

/-- Zero or more steps. -/
inductive Steps : Store → Term → Store → Term → Prop
  | refl {μ : Store} {e : Term} : Steps μ e μ e
  | step {μ μ' μ'' : Store} {e e' e'' : Term} :
      Step μ e μ' e' → Steps μ' e' μ'' e'' → Steps μ e μ'' e''

/-- The ways a well-typed program can fail to take a step. -/
inductive FaultKind where
  /-- Hobbes stops the program with an error. -/
  | error
  /-- An array is read or written at an index it does not have: the compiled
  code reads or writes memory that is not the array's. -/
  | outOfBounds
  /-- An element of a new array is read before anything was written to it. -/
  | unwritten
  deriving DecidableEq, Repr

/--
What happens when an array is read or written at an index it does not have.
A checked index is compared with the length of the array first, and Hobbes
stops with an error. An unchecked one is not, and the read or write goes
ahead.
-/
def Bounds.fault : Bounds → FaultKind
  | .checked => .error
  | .unchecked => .outOfBounds

/--
`Fault q μ e`: the next thing `e` would do, with the store `μ`, is something
the types do not rule out and the rules give no result for, and `q` says
which. These are the ways a well-typed program can fail to take a step.

Reading or writing an array at an index it does not have is the first.
Hobbes compares the index with the length of the array and stops with an
error, unless the compiler was told to leave the comparison out
(`cc::checkArrayBounds`); then nothing is checked. The second is reading an
element of a new array before anything was written to it, which Hobbes does
not check for. The third, asking for an array of negative length, Hobbes
stops with an error. The fourth is an operator that has no result at its
arguments: an integer division or remainder by zero or of the least number by
-1, and a shift by a distance outside its type. Hobbes compares the
arguments first and stops with an error (`jitcc::checkDivisor`,
`jitcc::checkShift`). A compiler that was told to leave those comparisons out
(`cc::checkArithmetic`) is not what this models: its code is undefined there. The first
six rules are those (a record's member can be unwritten as an array's
element can, though no term here makes such a record); the rest find one at
the position that evaluates next.
-/
inductive Fault : FaultKind → Store → Term → Prop
  | readIndex {μ : Store} {k : Bounds} {l : Nat} {cs : Cells} {n : Int64} :
      nth? μ l = some (.array cs) → n.toInt < 0 ∨ cs.length ≤ n.toInt.toNat →
      Fault k.fault μ (.aidx k (.loc l) (.lit (.long n)))
  | readUnwritten {μ : Store} {k : Bounds} {l : Nat} {cs : Cells} {n : Int64} :
      nth? μ l = some (.array cs) → 0 ≤ n.toInt → nth? cs n.toInt.toNat = some none →
      Fault .unwritten μ (.aidx k (.loc l) (.lit (.long n)))
  | writeIndex {μ : Store} {k : Bounds} {l : Nat} {cs : Cells} {n : Int64} {v : Term} :
      Value v → nth? μ l = some (.array cs) → n.toInt < 0 ∨ cs.length ≤ n.toInt.toNat →
      Fault k.fault μ (.aset k (.loc l) (.lit (.long n)) v)
  /-- `unsafeSetLength` to a negative length, or to more than the array has:
  nothing is compared, and the array then says it has elements that are not
  its memory. -/
  | cutLength {μ : Store} {l : Nat} {cs : Cells} {n : Int64} :
      nth? μ l = some (.array cs) → n.toInt < 0 ∨ cs.length < n.toInt.toNat →
      Fault .outOfBounds μ (.acut (.loc l) (.lit (.long n)))
  | freadIndex {μ : Store} {k : Bounds} {l : Nat} {cs : Cells} {n : Int64} :
      nth? μ l = some (.farray cs) → n.toInt < 0 ∨ cs.length ≤ n.toInt.toNat →
      Fault k.fault μ (.fidx k (.loc l) (.lit (.long n)))
  | freadUnwritten {μ : Store} {k : Bounds} {l : Nat} {cs : Cells} {n : Int64} :
      nth? μ l = some (.farray cs) → 0 ≤ n.toInt → nth? cs n.toInt.toNat = some none →
      Fault .unwritten μ (.fidx k (.loc l) (.lit (.long n)))
  | fwriteIndex {μ : Store} {k : Bounds} {l : Nat} {cs : Cells} {n : Int64} {v : Term} :
      Value v → nth? μ l = some (.farray cs) → n.toInt < 0 ∨ cs.length ≤ n.toInt.toNat →
      Fault k.fault μ (.fset k (.loc l) (.lit (.long n)) v)
  /-- `saacopy` of more elements than one of the arrays has, or of a negative
  number: Hobbes compares the count with both lengths and stops with an error
  (`failArrayCount`); where nothing is compared the copy reads or writes past
  the end of an array. -/
  | fcopyCount {μ : Store} {k : Bounds} {l r : Nat} {ds ss : Cells} {n : Int64} :
      nth? μ l = some (.farray ds) → nth? μ r = some (.array ss) →
      n.toInt < 0 ∨ ds.length < n.toInt.toNat ∨ ss.length < n.toInt.toNat →
      Fault k.fault μ (.fcopy k (.loc l) (.loc r) (.lit (.long n)))
  | projUnwritten {μ : Store} {l : String} {rv : Term} {r j k : Nat} {ls : List String}
      {cs : Cells} :
      RecRef rv r j → nth? μ r = some (.record ls cs) → idx? (viewLabels ls j) l = some k →
      nth? cs (k + j) = some none →
      Fault .unwritten μ (.proj rv l)
  | newNegative {μ : Store} {n : Int64} :
      n.toInt < 0 → Fault .error μ (.anew (.lit (.long n)))
  | newNegativeZ {μ : Store} {p : Prim} {n : Int64} :
      n.toInt < 0 → Fault .error μ (.anewz p (.lit (.long n)))
  | cellIndex {μ : Store} {k : Bounds} {ls : List String} {l : Nat} {cs : Cells} {n : Int64} :
      nth? μ l = some (.array cs) → n.toInt < 0 ∨ cs.length ≤ n.toInt.toNat →
      Fault k.fault μ (.acell k ls (.loc l) (.lit (.long n)))
  /-- An array of 2^63 elements cannot be made: no machine has the memory, and
  its length would not be a `long`. So every array has a length that is one. -/
  | consFull {μ : Store} {l : Nat} {cs : Cells} {v : Term} :
      Value v → nth? μ l = some (.array cs) → 2 ^ 63 ≤ cs.length + 1 →
      Fault .error μ (.arrCons v (.loc l))
  | op2Undefined {μ : Store} {o : Op2} {c1 c2 : Const} :
      o.eval c1 c2 = none → Fault .error μ (.op2 o (.lit c1) (.lit c2))
  | op1 {q : FaultKind} {μ : Store} {o : Op1} {a : Term} : Fault q μ a → Fault q μ (.op1 o a)
  | op2L {q : FaultKind} {μ : Store} {o : Op2} {a b : Term} : Fault q μ a → Fault q μ (.op2 o a b)
  | op2R {q : FaultKind} {μ : Store} {o : Op2} {a b : Term} : Value a → Fault q μ b → Fault q μ (.op2 o a b)
  | ite {q : FaultKind} {μ : Store} {c t e : Term} : Fault q μ c → Fault q μ (.ite c t e)
  | appL {q : FaultKind} {μ : Store} {f a : Term} : Fault q μ f → Fault q μ (.app f a)
  | appR {q : FaultKind} {μ : Store} {f a : Term} : Value f → Fault q μ a → Fault q μ (.app f a)
  | let_ {q : FaultKind} {μ : Store} {e b : Term} : Fault q μ e → Fault q μ (.let_ e b)
  | recConsL {q : FaultKind} {μ : Store} {l : String} {e r : Term} : Fault q μ e → Fault q μ (.recCons l e r)
  | recConsR {q : FaultKind} {μ : Store} {l : String} {e r : Term} :
      Value e → Fault q μ r → Fault q μ (.recCons l e r)
  | argConsL {q : FaultKind} {μ : Store} {l : String} {e r : Term} : Fault q μ e → Fault q μ (.argCons l e r)
  | argConsR {q : FaultKind} {μ : Store} {l : String} {e r : Term} :
      Value e → Fault q μ r → Fault q μ (.argCons l e r)
  | proj {q : FaultKind} {μ : Store} {e : Term} {l : String} : Fault q μ e → Fault q μ (.proj e l)
  | rsetE {q : FaultKind} {μ : Store} {e : Term} {l : String} {v : Term} :
      Fault q μ e → Fault q μ (.rset e l v)
  | rsetV {q : FaultKind} {μ : Store} {e : Term} {l : String} {v : Term} :
      Value e → Fault q μ v → Fault q μ (.rset e l v)
  | inj {q : FaultKind} {μ : Store} {l : String} {e : Term} : Fault q μ e → Fault q μ (.inj l e)
  | vcase {q : FaultKind} {μ : Store} {e : Term} {l : String} {b r : Term} :
      Fault q μ e → Fault q μ (.vcase e l b r)
  | absurd {q : FaultKind} {μ : Store} {e : Term} : Fault q μ e → Fault q μ (.absurd e)
  | arrConsL {q : FaultKind} {μ : Store} {e a : Term} : Fault q μ e → Fault q μ (.arrCons e a)
  | arrConsR {q : FaultKind} {μ : Store} {e a : Term} : Value e → Fault q μ a → Fault q μ (.arrCons e a)
  | aidxL {q : FaultKind} {μ : Store} {k : Bounds} {a i : Term} : Fault q μ a → Fault q μ (.aidx k a i)
  | aidxR {q : FaultKind} {μ : Store} {k : Bounds} {a i : Term} : Value a → Fault q μ i → Fault q μ (.aidx k a i)
  | alen {q : FaultKind} {μ : Store} {a : Term} : Fault q μ a → Fault q μ (.alen a)
  | anew {q : FaultKind} {μ : Store} {n : Term} : Fault q μ n → Fault q μ (.anew n)
  | anewz {q : FaultKind} {μ : Store} {p : Prim} {n : Term} :
      Fault q μ n → Fault q μ (.anewz p n)
  | acellL {q : FaultKind} {μ : Store} {k : Bounds} {ls : List String} {a i : Term} :
      Fault q μ a → Fault q μ (.acell k ls a i)
  | acellR {q : FaultKind} {μ : Store} {k : Bounds} {ls : List String} {a i : Term} :
      Value a → Fault q μ i → Fault q μ (.acell k ls a i)
  | asetA {q : FaultKind} {μ : Store} {k : Bounds} {a i v : Term} : Fault q μ a → Fault q μ (.aset k a i v)
  | asetI {q : FaultKind} {μ : Store} {k : Bounds} {a i v : Term} : Value a → Fault q μ i → Fault q μ (.aset k a i v)
  | asetV {q : FaultKind} {μ : Store} {k : Bounds} {a i v : Term} :
      Value a → Value i → Fault q μ v → Fault q μ (.aset k a i v)
  | acutA {q : FaultKind} {μ : Store} {a n : Term} : Fault q μ a → Fault q μ (.acut a n)
  | acutN {q : FaultKind} {μ : Store} {a n : Term} : Value a → Fault q μ n → Fault q μ (.acut a n)
  | fidxL {q : FaultKind} {μ : Store} {k : Bounds} {a i : Term} : Fault q μ a → Fault q μ (.fidx k a i)
  | fidxR {q : FaultKind} {μ : Store} {k : Bounds} {a i : Term} : Value a → Fault q μ i → Fault q μ (.fidx k a i)
  | flen {q : FaultKind} {μ : Store} {a : Term} : Fault q μ a → Fault q μ (.flen a)
  | fsetA {q : FaultKind} {μ : Store} {k : Bounds} {a i v : Term} : Fault q μ a → Fault q μ (.fset k a i v)
  | fsetI {q : FaultKind} {μ : Store} {k : Bounds} {a i v : Term} : Value a → Fault q μ i → Fault q μ (.fset k a i v)
  | fsetV {q : FaultKind} {μ : Store} {k : Bounds} {a i v : Term} :
      Value a → Value i → Fault q μ v → Fault q μ (.fset k a i v)
  | fcopyA {q : FaultKind} {μ : Store} {k : Bounds} {a s n : Term} :
      Fault q μ a → Fault q μ (.fcopy k a s n)
  | fcopyS {q : FaultKind} {μ : Store} {k : Bounds} {a s n : Term} :
      Value a → Fault q μ s → Fault q μ (.fcopy k a s n)
  | fcopyN {q : FaultKind} {μ : Store} {k : Bounds} {a s n : Term} :
      Value a → Value s → Fault q μ n → Fault q μ (.fcopy k a s n)
  | roll {q : FaultKind} {μ : Store} {e : Term} : Fault q μ e → Fault q μ (.roll e)
  | unroll {q : FaultKind} {μ : Store} {e : Term} : Fault q μ e → Fault q μ (.unroll e)
  | vlift {q : FaultKind} {μ : Store} {e : Term} : Fault q μ e → Fault q μ (.vlift e)
  | rtail {q : FaultKind} {μ : Store} {e : Term} : Fault q μ e → Fault q μ (.rtail e)
  | pack {q : FaultKind} {μ : Store} {e : Term} : Fault q μ e → Fault q μ (.pack e)
  | unpack {q : FaultKind} {μ : Store} {e b : Term} : Fault q μ e → Fault q μ (.unpack e b)

end HobbesCore
