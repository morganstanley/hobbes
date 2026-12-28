import HobbesCore.Layout

/-
Taking a record type apart: the constraint `ConsRecord` of
`lib/hobbes/lang/preds/consrecord.C`, which says that a record type is a
first member and a tail, and `Record::tailType`, `Record::headMember` and
`Record::make` in `lib/hobbes/lang/type.C`, which it is decided by.

`recordTail(r)` and `tupleTail(p)` are compiled to nothing: the tail of a
record is the same pointer, at the tail's type (`rtail` in the calculus).
That is right when the tail's type has every member of the record where the
record has it, and the constraint is what says the type is the tail. So what
the constraint accepts is what a read through a tail may see.

A record type here is a list of members, each with a name, a type and an
offset, with the hidden members (those named `.p...`) among them. The file
has

- `make`, the layout `Record::make` gives a list of members;
- `tailOf`, the tail `Record::tailType` gives a record type;
- two tests of a constraint: `satisfiedStrict`, which asks that the tail in
  the constraint is `tailOf` the record, and `satisfiedLenient`, which asks
  only that the two have the same members in sight;
- `strict_sound`: what the strict test accepts has the tail's members where
  the record's are, so a read through the tail's type is a read of the
  record's member; and `lenient_unsound`, a record and a tail that the
  lenient test accepts where it is not;
- `ground_stable`: a constraint with no type variables in it is the same
  constraint after any substitution, so its answer can be kept; and
  `open_unstable`, one with a type variable whose answer changes;
- `consRec`, the record `Record::make` makes of a head and a tail, for a
  constraint read the other way, and what that guarantees.

`lean/difftest/consrecord.C` has the compiler answer constraints, and
`difftest --consrecord` has `satisfied`, `tailOf`, `make` and `consRec`
answer the same ones (see `lean/README.md`).
-/

namespace HobbesCore.ConsRecord

open Layout

/-! ## Names, types and members -/

/-- The name of a member. `.p` in front of a name hides the member, and a
tuple's members are named `.f0`, `.f1`, ... -/
inductive Name where
  /-- A name that begins with neither `.p` nor `.f`. -/
  | lbl (s : String)
  /-- `.fN` -/
  | f (i : Nat)
  /-- `.p` in front of a name. -/
  | p (n : Name)
  deriving DecidableEq, Repr

/-- `isHiddenFieldName`. -/
def Name.hidden : Name → Bool
  | .p _ => true
  | _ => false

/-- The types a member can have here. -/
inductive CTy where
  /-- A primitive type of `2 ^ k` bytes, by name. -/
  | prim (name : String) (k : Nat)
  | unit
  /-- What is left of a variant with no constructor in sight. -/
  | void
  /-- `[e]`, a pointer. -/
  | arr (e : CTy)
  /-- `[:e|n:]` -/
  | fixed (e : CTy) (n : Nat)
  /-- A C++ object, held in place or behind a pointer. -/
  | opq (name : String) (size : Nat) (inPlace : Bool)
  /-- A type variable. -/
  | var (name : String)
  deriving DecidableEq, Repr

/-- `isMonoSingular`: no type variable is left. -/
def CTy.ground : CTy → Bool
  | .var _ => false
  | .arr e => e.ground
  | .fixed e _ => e.ground
  | _ => true

/-- What the layout of a type depends on. -/
def CTy.lty : CTy → LTy
  | .prim _ k => .prim k
  | .unit => .unit
  | .void => .unit
  | .arr _ => .ptr
  | .fixed e n => .fixedArr e.lty n
  | .opq _ s true => .opaque s
  | .opq _ _ false => .ptr
  | .var _ => .unit

/-- `sizeOf`, which has no answer for a type variable. -/
def CTy.sizeOf? : CTy → Option Nat
  | .var _ => none
  | .fixed e n => e.sizeOf?.map (· * n)
  | t => some (size t.lty)

/-- `normIfOpaquePtr`: a C++ object held in place is given as the pointer to
it (whose type keeps no size: `OpaquePtr::make`). -/
def CTy.norm : CTy → CTy
  | .opq n _ _ => .opq n 0 false
  | t => t

/-- A substitution for type variables. (The C++ gives an array of C++
objects held in place as an array of pointers to them, which this does not:
no type here is put inside an array by a substitution that is checked.) -/
def CTy.subst (σ : String → CTy) : CTy → CTy
  | .var n => σ n
  | .arr e => .arr (e.subst σ)
  | .fixed e n => .fixed (e.subst σ) n
  | t => t

/-- A member of a record type. `off` is `none` where the C++ has -1: the
offset is not decided yet. -/
structure Mem where
  name : Name
  ty : CTy
  off : Option Nat
  deriving DecidableEq, Repr

/-- A type in a constraint: a record type, or any other type. -/
inductive Ty where
  | record (ms : List Mem)
  | ty (t : CTy)
  deriving DecidableEq, Repr

/-! ## `Record::make` -/

/-- What `withResolvedMemoryLayout` comes to. -/
inductive Lay where
  /-- A member has a type variable: the members are left as they are. -/
  | same
  /-- A member's offset is not where its type's alignment puts it. -/
  | fail
  | laid (ms : List Mem)

/-- The loop of `withResolvedMemoryLayout`, from the offset `o` on. -/
def layFrom : List Mem → Nat → Lay
  | [], _ => .laid []
  | m :: ms, o =>
    if m.ty.ground then
      if m.off = none ∨ m.off = some (alignTo o (align m.ty.lty)) then
        match layFrom ms (alignTo o (align m.ty.lty) + size m.ty.lty) with
        | .laid r => .laid ({ m with off := some (alignTo o (align m.ty.lty)) } :: r)
        | x => x
      else .fail
    else .same

/-- `Record::make`: the members with their offsets decided, when no type
variable is left. `none` where the C++ throws. (An offset past `INT_MAX`,
which it also refuses, is not modelled.) -/
def make (ms : List Mem) : Option (List Mem) :=
  match layFrom ms 0 with
  | .laid r => some r
  | .same => some ms
  | .fail => none

/-- A list of members that is a record type: `Record::make` gave it, so
giving it to `Record::make` again changes nothing. -/
def Made (ms : List Mem) : Prop := make ms = some ms

/-! ## `Record::tailType` -/

/-- `Record::isTuple`. -/
def isTuple (ms : List Mem) : Bool :=
  ms.any fun m => match m.name with
    | .f _ => true
    | _ => false

/-- The names `.f0`, `.f1`, ... given to every member after a tuple's first. -/
def renumber : List Mem → Nat → List Mem
  | [], _ => []
  | m :: ms, i => { m with name := .f i } :: renumber ms (i + 1)

/-- `tailMembers`: the first member in sight is hidden, and nothing else
about any member changes but a tuple's names. `none` if no member is in sight. -/
def hideHead (tup : Bool) : List Mem → Option (List Mem)
  | [] => none
  | m :: ms =>
    if m.name.hidden then (hideHead tup ms).map (m :: ·)
    else some ({ m with name := .p m.name } :: (if tup then renumber ms 0 else ms))

/-- `Record::tailType`: unit when no member is left in sight. -/
def tailOf (ms : List Mem) : Option Ty :=
  match hideHead (isTuple ms) ms with
  | none => none
  | some ts => if ts.all (·.name.hidden) then some (.ty .unit) else (make ts).map .record

/-- `Record::headMember`. -/
def headMem (ms : List Mem) : Option Mem :=
  (ms.find? (!·.name.hidden)).map fun m => { m with ty := m.ty.norm }

/-! ## Sizes -/

/-- What a member's place in memory depends on. -/
def Mem.core (m : Mem) : CTy × Option Nat := (m.ty, m.off)

/-- Where the last member that takes any room ends, from the members last
first; `none` where a member has no size. -/
def endOf : List (CTy × Option Nat) → Option Nat
  | [] => some 0
  | (t, o) :: ms =>
    match t.sizeOf?, o with
    | some 0, _ => endOf ms
    | some s, some o => some (o + s)
    | _, _ => none

def maxAlog : List (CTy × Option Nat) → Nat
  | [] => 0
  | (t, _) :: ms => max (alog t.lty) (maxAlog ms)

def recSizeCore (cs : List (CTy × Option Nat)) : Option Nat :=
  if cs.any (·.2.isNone) then none
  else (endOf cs.reverse).map (alignTo · (2 ^ maxAlog cs))

/-- `Record::size`, `none` where it has no answer. -/
def recSize? (ms : List Mem) : Option Nat := recSizeCore (ms.map Mem.core)

/-- `isUnit`: a type of no size. -/
def isUnit : Ty → Bool
  | .record ms => recSize? ms == some 0
  | .ty t => t.sizeOf? == some 0

/-! ## The constraint -/

/-- `ConsRecord forward asTuple record label head tail`. The label is `none`
when it is not a name yet. -/
structure RecC where
  forward : Bool
  asTuple : Bool
  record : Ty
  label : Option Name
  head : CTy
  tail : Ty
  deriving DecidableEq, Repr

/-- The test in `dec`: a record's last member is named as a tuple's when the
constraint is about a tuple, and not when it is not. -/
def decOk (c : RecC) : Bool :=
  match c.record with
  | .record ms =>
    match ms.getLast? with
    | none => true
    | some m =>
      match m.name with
      | .p _ => true
      | .f _ => c.asTuple
      | .lbl _ => !c.asTuple
  | _ => true

/-- The members in sight, by name and type. -/
def visibleFields (ms : List Mem) : List (Name × CTy) :=
  (ms.filter (!·.name.hidden)).map fun m => (m.name, m.ty)

/-- `equalVisibleFields`. -/
def equalVisible (a b : Ty) : Bool :=
  a == b ||
  match a, b with
  | .record x, .record y => visibleFields x == visibleFields y
  | _, _ => false

/-- `RecordDeconstructor::satisfied`, with `cmp` to compare the record's
tail with the tail in the constraint when that is a record type, and
`unit` to say whether the record's tail will do when it is not (`hasTail`). -/
def satisfiedWith (cmp : Ty → Ty → Bool) (unit : Ty → Bool) (c : RecC) : Bool :=
  decOk c &&
  match c.label, c.record with
  | some l, .record ms =>
    c.asTuple == isTuple ms &&
    (match c.tail with
     | .record _ => true
     | t => isUnit t) &&
    match headMem ms, tailOf ms with
    | some h, some rt =>
      (if c.asTuple then h.name == .f 0 else h.name == l) && h.ty == c.head &&
      (match c.tail with
       | .record _ => cmp rt c.tail
       | _ => unit rt)
    | _, _ => false
  | _, _ => false

/-- The test that compares only the members in sight. -/
def satisfiedLenient (c : RecC) : Bool := satisfiedWith equalVisible isUnit c

/-- The test that compares the tails in full: every member, hidden or not,
with its offset. A tail in the constraint that is not a record type has to
be of no size, and then the record's tail has to be no record type either:
it is the unit that is left when no member is in sight. -/
def satisfiedStrict (c : RecC) : Bool :=
  satisfiedWith (· == ·)
    (fun rt => isUnit rt && match rt with
      | .record _ => false
      | _ => true) c

/-- `RecordDeconstructor::satisfied`: a record taken apart (`forward`) has
its tail compared in full, and a record made of a head and a tail has the
members in sight compared. -/
def satisfied (c : RecC) : Bool :=
  if c.forward then satisfiedStrict c else satisfiedLenient c

/-! ## The tail has the record's members where the record has them -/

/-- Two members at the same place with the same type. -/
def Same (m t : Mem) : Prop := t.ty = m.ty ∧ t.off = m.off

/-- Two lists of members, each of the second at the place of one of the first. -/
inductive AllSame : List Mem → List Mem → Prop where
  | nil : AllSame [] []
  | cons {m t : Mem} {ms ts : List Mem} : Same m t → AllSame ms ts → AllSame (m :: ms) (t :: ts)

theorem renumber_same : ∀ (ms : List Mem) (i : Nat), AllSame ms (renumber ms i)
  | [], _ => .nil
  | _ :: ms, i => .cons ⟨rfl, rfl⟩ (renumber_same ms (i + 1))

theorem forall₂_same_refl : ∀ ms : List Mem, AllSame ms ms
  | [] => .nil
  | _ :: ms => .cons ⟨rfl, rfl⟩ (forall₂_same_refl ms)

theorem hideHead_same {tup : Bool} : ∀ {ms ts : List Mem},
    hideHead tup ms = some ts → AllSame ms ts
  | [], _, h => by simp [hideHead] at h
  | m :: ms, ts, h => by
    simp only [hideHead] at h
    split at h
    · cases hr : hideHead tup ms with
      | none => simp [hr] at h
      | some r =>
        simp [hr] at h
        subst h
        exact .cons ⟨rfl, rfl⟩ (hideHead_same hr)
    · simp at h
      subst h
      refine .cons ⟨rfl, rfl⟩ ?_
      split
      · exact renumber_same ms 0
      · exact forall₂_same_refl ms

/-- Laying out members that are already laid out leaves them alone, and that
depends only on their types and offsets. -/
theorem layFrom_laid_same : ∀ {ms ts : List Mem} (o : Nat), AllSame ms ts →
    layFrom ms o = .laid ms → layFrom ts o = .laid ts
  | [], [], _, _, _ => by simp [layFrom]
  | m :: ms, t :: ts, o, .cons hs hrest, h => by
    obtain ⟨hty, hoff⟩ := hs
    simp only [layFrom] at h ⊢
    rw [hty, hoff]
    split at h
    · split at h
      · cases hr : layFrom ms (alignTo o (align m.ty.lty) + size m.ty.lty) with
        | laid r =>
          rw [hr] at h
          simp only [Lay.laid.injEq, List.cons.injEq] at h
          obtain ⟨hm, hrm⟩ := h
          subst hrm
          have hmo : m.off = some (alignTo o (align m.ty.lty)) := by
            rw [← hm]
          have ih := layFrom_laid_same _ hrest hr
          simp only [hmo, or_true, if_true, ih]
          congr 2
          cases t
          simp_all
        | same => rw [hr] at h; cases h
        | fail => rw [hr] at h; cases h
      · cases h
    · cases h

theorem layFrom_same_same : ∀ {ms ts : List Mem} (o : Nat), AllSame ms ts →
    layFrom ms o = .same → layFrom ts o = .same
  | [], [], _, _, h => by simp [layFrom] at h
  | m :: ms, t :: ts, o, .cons hs hrest, h => by
    obtain ⟨hty, hoff⟩ := hs
    simp only [layFrom] at h ⊢
    rw [hty, hoff]
    split at h
    · split at h
      · cases hr : layFrom ms (alignTo o (align m.ty.lty) + size m.ty.lty) with
        | laid r => rw [hr] at h; cases h
        | same =>
          have ih := layFrom_same_same _ hrest hr
          simp [*]
        | fail => rw [hr] at h; cases h
      · cases h
    · simp [*]

/-- A record type's members under other names are a record type. -/
theorem made_of_same {ms ts : List Mem} (hs : AllSame ms ts) (h : Made ms) :
    Made ts := by
  unfold Made make at h ⊢
  cases hl : layFrom ms 0 with
  | laid r =>
    rw [hl] at h
    simp at h
    subst h
    rw [layFrom_laid_same 0 hs hl]
  | same => rw [layFrom_same_same 0 hs hl]
  | fail => rw [hl] at h; cases h

/-- **The tail of a record type has a member for each of the record's, of
the same type at the same offset.** -/
theorem tailOf_same {ms ts : List Mem} (hm : Made ms) (h : tailOf ms = some (.record ts)) :
    AllSame ms ts := by
  unfold tailOf at h
  cases hh : hideHead (isTuple ms) ms with
  | none => simp [hh] at h
  | some r =>
    simp only [hh] at h
    have hs := hideHead_same hh
    have hr : make r = some r := made_of_same hs hm
    split at h
    · cases h
    · simp [hr] at h
      subst h
      exact hs

/-- What the strict test accepts, when the tail in the constraint is a record type. -/
theorem strict_tail {c : RecC} {R T : List Mem} (hR : c.record = .record R) (hT : c.tail = .record T)
    (h : satisfiedStrict c = true) : tailOf R = some (.record T) := by
  unfold satisfiedStrict satisfiedWith at h
  rw [hR, hT] at h
  cases hl : c.label with
  | none => simp [hl] at h
  | some l =>
    cases hh : headMem R with
    | none => simp [hl, hh] at h
    | some hd =>
      cases ht : tailOf R with
      | none => simp [hl, hh, ht] at h
      | some rt =>
        simp [hl, hh, ht] at h
        rw [h.2.2.2]

/-- What a pointer to a record of these members has at each address from
`p` on: a value of each member's type, at the member's offset. -/
def cells (ms : List Mem) (p : Nat) : List (Nat × CTy) :=
  ms.filterMap fun m => m.off.map fun o => (p + o, m.ty)

theorem cells_same {ms ts : List Mem} (h : AllSame ms ts) (p : Nat) :
    cells ts p = cells ms p := by
  induction h with
  | nil => rfl
  | cons hs _ ih =>
    obtain ⟨hty, hoff⟩ := hs
    simp only [cells, List.filterMap_cons] at ih ⊢
    rw [hty, hoff, ih]

theorem core_same {ms ts : List Mem} (h : AllSame ms ts) :
    ts.map Mem.core = ms.map Mem.core := by
  induction h with
  | nil => rfl
  | cons hs _ ih =>
    obtain ⟨hty, hoff⟩ := hs
    simp only [List.map_cons, ih, Mem.core, hty, hoff]

/-- **The strict test is sound.** If it accepts a constraint whose record
and tail are record types, then a pointer to the record, read at the tail's
type, has at every address what the tail's type says: the tail's members are
the record's members, each of the same type at the same address, so the
same pointer serves for both. The two types also have the same size, so a
copy of the tail is a copy of no more than the record. -/
theorem strict_sound {c : RecC} {R T : List Mem} (hR : c.record = .record R) (hT : c.tail = .record T)
    (hm : Made R) (h : satisfiedStrict c = true) :
    AllSame R T ∧ (∀ p, cells T p = cells R p) ∧ recSize? T = recSize? R := by
  have hs := tailOf_same hm (strict_tail hR hT h)
  exact ⟨hs, cells_same hs, by unfold recSize?; rw [core_same hs]⟩

/-- The member a name stands for: the first of that name. -/
def lookup (ms : List Mem) (n : Name) : Option Mem := ms.find? (·.name == n)

/-- No two members in sight have one name, which the constructor of a
record type refuses. -/
def VisNodup (ms : List Mem) : Prop := ((ms.filter (!·.name.hidden)).map (·.name)).Nodup

theorem lookup_mem {ms : List Mem} {n : Name} {m : Mem} (h : lookup ms n = some m) :
    m ∈ ms ∧ m.name = n := by
  unfold lookup at h
  exact ⟨List.mem_of_find?_eq_some h, by simpa using List.find?_some h⟩

theorem hideHead_lookup : ∀ {ms ts : List Mem} {n : Name} {t : Mem},
    hideHead false ms = some ts → VisNodup ms → n.hidden = false → lookup ts n = some t →
    lookup ms n = some t
  | [], _, _, _, h, _, _, _ => by simp [hideHead] at h
  | m :: ms, ts, n, t, h, hn, hv, hl => by
    simp only [hideHead] at h
    split at h
    · rename_i hmh
      cases hr : hideHead false ms with
      | none => simp [hr] at h
      | some r =>
        simp [hr] at h
        subst h
        have hne : (m.name == n) = false := by
          cases hmn : m.name == n with
          | false => rfl
          | true =>
            have : m.name = n := by simpa using hmn
            rw [this] at hmh
            rw [hmh] at hv
            cases hv
        have hn' : VisNodup ms := by
          unfold VisNodup at hn ⊢
          simpa [List.filter_cons, hmh] using hn
        simp only [lookup, List.find?_cons, hne] at hl ⊢
        exact hideHead_lookup hr hn' hv hl
    · rename_i hmh
      simp at h
      subst h
      have hpn : (Name.p m.name == n) = false := by
        cases hmn : Name.p m.name == n with
        | false => rfl
        | true =>
          have : Name.p m.name = n := by simpa using hmn
          rw [← this] at hv
          cases hv
      simp only [lookup, List.find?_cons, hpn] at hl
      have ht := lookup_mem hl
      have hne : (m.name == n) = false := by
        cases hmn : m.name == n with
        | false => rfl
        | true =>
          exfalso
          have hmn' : m.name = n := by simpa using hmn
          have hmv : m.name.hidden = false := by simpa using hmh
          unfold VisNodup at hn
          simp only [List.filter_cons, hmv, Bool.not_false, if_true, List.map_cons,
            List.nodup_cons] at hn
          apply hn.1
          rw [List.mem_map]
          refine ⟨t, ?_, by rw [ht.2, hmn']⟩
          rw [List.mem_filter]
          exact ⟨ht.1, by simp [ht.2, hv]⟩
      simp only [lookup, List.find?_cons, hne]
      exact hl

/-- **A member read by name through the tail is that member of the record.**
For a record that is not a tuple: if the strict test accepts, the member a
name in sight stands for in the tail's type is the member the name stands
for in the record's type, with its type and its offset. (A tuple's members
are renamed in its tail, and `strict_sound` says where they are.) -/
theorem strict_read {c : RecC} {R T : List Mem} {n : Name} {t : Mem}
    (hR : c.record = .record R) (hT : c.tail = .record T) (hm : Made R) (hn : VisNodup R)
    (htup : isTuple R = false) (h : satisfiedStrict c = true)
    (hv : n.hidden = false) (hl : lookup T n = some t) : lookup R n = some t := by
  have ht := strict_tail hR hT h
  unfold tailOf at ht
  rw [htup] at ht
  cases hh : hideHead false R with
  | none => simp [hh] at ht
  | some r =>
    simp only [hh] at ht
    have hr : make r = some r := made_of_same (hideHead_same hh) hm
    split at ht
    · cases ht
    · simp [hr] at ht
      subst ht
      exact hideHead_lookup hh hn hv hl

/-! ## The lenient test accepts a tail that is not there -/

def tInt : CTy := .prim "int" 2
def tLong : CTy := .prim "long" 3

/-- `{a:int, b:long}` as `Record::make` lays it out. -/
def exR : List Mem := [⟨.lbl "a", tInt, some 0⟩, ⟨.lbl "b", tLong, some 8⟩]
/-- `{b:long}` as `Record::make` lays it out. -/
def exT : List Mem := [⟨.lbl "b", tLong, some 0⟩]
/-- "`{a:int, b:long}` is `a:int` and then `{b:long}`", for a record taken apart. -/
def exC : RecC := ⟨true, false, .record exR, some (.lbl "a"), tInt, .record exT⟩

/-- **The lenient test is not sound.** `{a:int, b:long}` and `{b:long}` are
both laid out as the compiler lays them out, and the tail of the first is
`{.pa:int, b:long}` with `b` at 8. The lenient test accepts `{b:long}` as
the tail and the strict test does not. Read at that type, a pointer `p` to
the record has a `long` at `p`, where the record has its `int` and four
bytes of padding and no `long`. -/
theorem lenient_unsound :
    make [⟨.lbl "a", tInt, none⟩, ⟨.lbl "b", tLong, none⟩] = some exR ∧
    make [⟨.lbl "b", tLong, none⟩] = some exT ∧
    tailOf exR = some (.record [⟨.p (.lbl "a"), tInt, some 0⟩, ⟨.lbl "b", tLong, some 8⟩]) ∧
    satisfiedLenient exC = true ∧ satisfiedStrict exC = false ∧
    (∀ p, (p, tLong) ∈ cells exT p ∧ (p, tLong) ∉ cells exR p ∧ (p, tInt) ∈ cells exR p) := by
  refine ⟨by decide, by decide, by decide, by decide, by decide, ?_⟩
  intro p
  simp [cells, exT, exR, tLong, tInt]

/-! ## Keeping an answer -/

def Ty.ground : Ty → Bool
  | .record ms => ms.all (·.ty.ground)
  | .ty t => t.ground

/-- A type as the compiler would have made it. -/
def Ty.Made : Ty → Prop
  | .record ms => ConsRecord.Made ms
  | .ty _ => True

/-- A substitution in a type: a record type is made again of its members'
new types, so offsets that were not decided can be. `none` where the C++
throws. -/
def Ty.subst (σ : String → CTy) : Ty → Option Ty
  | .record ms => (make (ms.map fun m => { m with ty := m.ty.subst σ })).map .record
  | .ty t => some (.ty (t.subst σ))

/-- `Constraint::update`: a substitution in each type of a constraint. -/
def RecC.subst (σ : String → CTy) (c : RecC) : Option RecC :=
  match c.record.subst σ, c.tail.subst σ with
  | some r, some t => some { c with record := r, head := c.head.subst σ, tail := t }
  | _, _ => none

theorem CTy.subst_ground (σ : String → CTy) : ∀ t : CTy, t.ground = true → t.subst σ = t
  | .var _, h => by simp [CTy.ground] at h
  | .arr e, h => by
    simp only [CTy.ground] at h
    simp [CTy.subst, CTy.subst_ground σ e h]
  | .fixed e _, h => by
    simp only [CTy.ground] at h
    simp [CTy.subst, CTy.subst_ground σ e h]
  | .prim _ _, _ => rfl
  | .unit, _ => rfl
  | .void, _ => rfl
  | .opq _ _ _, _ => rfl

theorem Ty.subst_ground (σ : String → CTy) (t : Ty) (hg : t.ground = true) (hm : t.Made) :
    t.subst σ = some t := by
  cases t with
  | ty u => simp [Ty.subst, CTy.subst_ground σ u hg]
  | record ms =>
    simp only [Ty.ground, List.all_eq_true] at hg
    have : (ms.map fun m => { m with ty := m.ty.subst σ }) = ms := by
      conv => rhs; rw [← List.map_id ms]
      apply List.map_congr_left
      intro m hmem
      simp [CTy.subst_ground σ m.ty (hg m hmem)]
    simp only [Ty.subst, this]
    have hm' : make ms = some ms := hm
    simp [hm']

/-- **A constraint with no type variables is the same constraint after any
substitution**, so the answer to it, by either test, is the same however
often it is asked: an answer to such a constraint can be kept. -/
theorem ground_stable (σ : String → CTy) (c : RecC)
    (hr : c.record.ground = true) (hrm : c.record.Made) (hh : c.head.ground = true)
    (ht : c.tail.ground = true) (htm : c.tail.Made) : c.subst σ = some c := by
  unfold RecC.subst
  rw [Ty.subst_ground σ _ hr hrm, Ty.subst_ground σ _ ht htm, CTy.subst_ground σ _ hh]

/-- `{a:t, b:long}` taken apart as `a:t` and `{.pa:t, b:long}`, for a type
variable `t`. -/
def exOpen : RecC :=
  ⟨true, false, .record [⟨.lbl "a", .var "t", none⟩, ⟨.lbl "b", tLong, none⟩], some (.lbl "a"),
    .var "t", .record [⟨.p (.lbl "a"), .var "t", none⟩, ⟨.lbl "b", tLong, none⟩]⟩

/-- **The answer to a constraint with a type variable can change.** The
strict test accepts `exOpen`. With a C++ object held in place for `t`, the
record's first member is given as the pointer to the object, the type in the
constraint is the object in place, and the test no longer accepts. So a yes
to a constraint with a type variable in it is not an answer to keep. -/
theorem open_unstable :
    satisfiedStrict exOpen = true ∧ satisfiedLenient exOpen = true ∧
    ∃ c', exOpen.subst (fun _ => .opq "S" 16 true) = some c' ∧
      satisfiedStrict c' = false ∧ satisfiedLenient c' = false := by
  refine ⟨by decide, by decide, _, rfl, by decide, by decide⟩

/-! ## A record made of a head and a tail -/

/-- The place of the last member of a name, as `findHiddenMember` finds it. -/
def lastNamed (n : Name) : List Mem → Option Nat
  | [] => none
  | m :: ms =>
    match lastNamed n ms with
    | some i => some (i + 1)
    | none => if m.name = n then some 0 else none

/-- The member at a place given another name and type. -/
def putAt (l : Name) (h : CTy) : List Mem → Nat → List Mem
  | [], _ => []
  | m :: ms, 0 => { m with name := l, ty := h } :: ms
  | m :: ms, i + 1 => m :: putAt l h ms i

/-- `consMember`: the head goes where the last hidden member of its name is,
if the tail has one, and in front otherwise; and no offset is kept. -/
def consMember (l : Name) (h : CTy) (t : List Mem) : List Mem :=
  (match lastNamed (.p l) t with
   | none => (⟨l, h, none⟩ : Mem) :: t
   | some i => putAt l h t i).map fun (m : Mem) => { m with off := none }

/-- `normalizeTupleFields`. -/
def numberVisible : List Mem → Nat → List Mem
  | [], _ => []
  | m :: ms, i =>
    if m.name.hidden then m :: numberVisible ms i
    else { m with name := .f i } :: numberVisible ms (i + 1)

/-- `Record::make` of a head and a tail's members: the record type a
constraint read the other way round decides. -/
def consRec (tup : Bool) (l : Name) (h : CTy) (t : List Mem) : Option (List Mem) :=
  make (if tup then numberVisible (consMember (.f 0) h t) 0 else consMember l h t)

/-- Laying out changes no name and no type. -/
theorem layFrom_names : ∀ {ms r : List Mem} (o : Nat), layFrom ms o = .laid r →
    r.map (fun m => (m.name, m.ty)) = ms.map (fun m => (m.name, m.ty))
  | [], _, _, h => by
    simp [layFrom] at h
    subst h
    rfl
  | m :: ms, r, o, h => by
    simp only [layFrom] at h
    split at h
    · split at h
      · cases hr : layFrom ms (alignTo o (align m.ty.lty) + size m.ty.lty) with
        | laid r' =>
          rw [hr] at h
          simp at h
          subst h
          simp [layFrom_names _ hr]
        | same => rw [hr] at h; cases h
        | fail => rw [hr] at h; cases h
      · cases h
    · cases h

theorem make_names {ms r : List Mem} (h : make ms = some r) :
    r.map (fun m => (m.name, m.ty)) = ms.map (fun m => (m.name, m.ty)) := by
  unfold make at h
  cases hl : layFrom ms 0 with
  | laid r' =>
    rw [hl] at h
    simp at h
    subst h
    exact layFrom_names 0 hl
  | same =>
    rw [hl] at h
    simp at h
    rw [h]
  | fail => rw [hl] at h; cases h

theorem visibleFields_of_names {a b : List Mem}
    (h : a.map (fun m => (m.name, m.ty)) = b.map (fun m => (m.name, m.ty))) :
    visibleFields a = visibleFields b := by
  induction a generalizing b with
  | nil =>
    cases b with
    | nil => rfl
    | cons _ _ => simp at h
  | cons x xs ih =>
    cases b with
    | nil => simp at h
    | cons y ys =>
      simp only [List.map_cons, List.cons.injEq, Prod.mk.injEq] at h
      obtain ⟨⟨hn, ht⟩, hrest⟩ := h
      have := ih hrest
      unfold visibleFields at this ⊢
      simp only [List.filter_cons, hn]
      split <;> simp [hn, ht, this]

/-- **What a record made of a head and a tail is sure to have.** When the
tail has no hidden member of the head's name, the record's members in sight
are the head and then the tail's members in sight, by name and type. Nothing
is said of where they are: the record is laid out afresh, so a member of the
tail can be at another offset in it (`made_moves`), and its tail is not the
tail it was made of. -/
theorem consRec_visible {l : Name} {h : CTy} {t r : List Mem}
    (hl : l.hidden = false) (hs : lastNamed (.p l) t = none)
    (hr : consRec false l h t = some r) :
    visibleFields r = (l, h) :: visibleFields t := by
  unfold consRec at hr
  simp only [Bool.false_eq_true, if_false] at hr
  rw [visibleFields_of_names (make_names hr)]
  unfold consMember
  rw [hs]
  simp only [List.map_cons]
  have : visibleFields (t.map fun m => { m with off := none }) = visibleFields t := by
    apply visibleFields_of_names
    simp [List.map_map, Function.comp_def]
  unfold visibleFields at this ⊢
  simp [hl, this]

/-- `{b:long}` has `b` at 0, the record made of `a:int` and it has `b` at 8,
and the lenient test, which is the one for a record that is made, accepts
the three together. -/
theorem made_moves :
    consRec false (.lbl "a") tInt exT = some exR ∧
    satisfied ⟨false, false, .record exR, some (.lbl "a"), tInt, .record exT⟩ = true ∧
    lookup exT (.lbl "b") = some ⟨.lbl "b", tLong, some 0⟩ ∧
    lookup exR (.lbl "b") = some ⟨.lbl "b", tLong, some 8⟩ := by
  decide

end HobbesCore.ConsRecord
