import HobbesCore.ConsRecord

/-
Taking a variant type apart: the constraint `ConsVariant` of
`lib/hobbes/lang/preds/consvariant.C`, with `Variant::tailType` and
`Variant::headMember` in `lib/hobbes/lang/type.C`.

`variantLiftTail(t)` is compiled to a cast: a value of the tail's type is
taken as a value of the variant's type as it stands. A variant in memory is
the number of its constructor and then the constructor's value, at an offset
that depends on every constructor of the type. So the cast is right when
each constructor of the tail has the same number and the same type in the
variant, and the two types put a constructor's value at the same offset.

A variant type here is a list of constructors, each with a name, a type and
a number, with the hidden ones among them. `vSatisfiedStrict` asks that the
tail in the constraint is `vTailOf` the variant, and `vSatisfiedLenient`
compares the two after `normalizeCtorIDs`, which drops the hidden
constructors and numbers the others again from zero. `vstrict_sound` says
that a value of a tail the strict test accepts reads as the same constructor
with the same value at the variant's type, and `vlenient_unsound` has two
variants and tails that the lenient test accepts where it does not.
-/

namespace HobbesCore.ConsVariant

open Layout ConsRecord

/-- A constructor of a variant type. -/
structure Ctor where
  name : Name
  ty : CTy
  id : Nat
  deriving DecidableEq, Repr

/-- A type in a constraint: a variant type, or any other type. -/
inductive VTy where
  | variant (ms : List Ctor)
  | ty (t : CTy)
  deriving DecidableEq, Repr

/-- `tailMembers`: the first constructor in sight is hidden, and nothing
else changes. `none` if no constructor is in sight. -/
def vHide : List Ctor → Option (List Ctor)
  | [] => none
  | m :: ms =>
    if m.name.hidden then (vHide ms).map (m :: ·)
    else some ({ m with name := .p m.name } :: ms)

/-- `Variant::tailType`: void when no constructor is left in sight. -/
def vTailOf (ms : List Ctor) : Option VTy :=
  match vHide ms with
  | none => none
  | some ts => if ts.all (·.name.hidden) then some (.ty .void) else some (.variant ts)

/-- `Variant::headMember`. -/
def vHead (ms : List Ctor) : Option Ctor :=
  (ms.find? (!·.name.hidden)).map fun m => { m with ty := m.ty.norm }

def renum : List Ctor → Nat → List Ctor
  | [], _ => []
  | m :: ms, i => { m with id := i } :: renum ms (i + 1)

/-- `normalizeCtorIDs`: the constructors in sight, numbered from zero. -/
def normalize : VTy → VTy
  | .variant ms => .variant (renum (ms.filter (!·.name.hidden)) 0)
  | t => t

/-- `ConsVariant forward variant label head tail`. -/
structure VarC where
  forward : Bool
  variant : VTy
  label : Option Name
  head : CTy
  tail : VTy
  deriving DecidableEq, Repr

/-- `VariantDeconstructor::satisfied`, with `cmp` to compare the tail in the
constraint with the variant's. `none` where the C++ throws: a variant with
constructors and none of them in sight has no first one. -/
def vSatisfiedWith (cmp : VTy → VTy → Bool) (c : VarC) : Option Bool :=
  match c.variant with
  | .variant ms =>
    if ms.isEmpty then some false
    else
      match vHead ms, vTailOf ms with
      | some h, some vt => some (c.label == some h.name && c.head == h.ty && cmp c.tail vt)
      | _, _ => none
  | _ => some false

/-- The test that compares the constructors in sight, numbered again. -/
def vSatisfiedLenient (c : VarC) : Option Bool :=
  vSatisfiedWith (fun a b => normalize a == normalize b) c

/-- The test that compares the tails in full: every constructor, hidden or
not, with its number. -/
def vSatisfiedStrict (c : VarC) : Option Bool := vSatisfiedWith (· == ·) c

/-- `VariantDeconstructor::satisfied`: a variant taken apart (`forward`) has
its tail compared in full, and a variant made of a constructor and a tail
has the constructors in sight compared. -/
def vSatisfied (c : VarC) : Option Bool :=
  if c.forward then vSatisfiedStrict c else vSatisfiedLenient c

/-! ## Where a variant's value is -/

def ltys : List Ctor → LTys
  | [] => .nil
  | m :: ms => .cons m.ty.lty (ltys ms)

/-- `Variant::payloadOffset`: where the constructor's value is, after the
number. It depends on every constructor, hidden or not. -/
def payloadOff (ms : List Ctor) : Nat := payloadOffset (ltys ms)

/-- `Variant::size`. -/
def vsize (ms : List Ctor) : Nat := size (.variant (ltys ms))

/-- The constructor a number stands for. -/
def ctorOf (ms : List Ctor) (tag : Nat) : Option Ctor :=
  ms.find? fun m => !m.name.hidden && m.id == tag

/-- What a pointer `p` to a variant of this type has when the number at `p`
is `tag`: a value of that constructor's type, at the offset of the value. -/
def vcell (ms : List Ctor) (p tag : Nat) : Option (Name × Nat × CTy) :=
  (ctorOf ms tag).map fun m => (m.name, p + payloadOff ms, m.ty)

/-- No two constructors in sight have one number. -/
def IdNodup (ms : List Ctor) : Prop := ((ms.filter (!·.name.hidden)).map (·.id)).Nodup

theorem vHide_ltys : ∀ {ms ts : List Ctor}, vHide ms = some ts → ltys ts = ltys ms
  | [], _, h => by simp [vHide] at h
  | m :: ms, ts, h => by
    simp only [vHide] at h
    split at h
    · cases hr : vHide ms with
      | none => simp [hr] at h
      | some r =>
        simp [hr] at h
        subst h
        simp [ltys, vHide_ltys hr]
    · simp at h
      subst h
      simp [ltys]

theorem ctorOf_mem {ms : List Ctor} {tag : Nat} {m : Ctor} (h : ctorOf ms tag = some m) :
    m ∈ ms ∧ m.name.hidden = false ∧ m.id = tag := by
  unfold ctorOf at h
  have := List.find?_some h
  simp at this
  exact ⟨List.mem_of_find?_eq_some h, this.1, this.2⟩

theorem vHide_ctorOf : ∀ {ms ts : List Ctor} {tag : Nat} {t : Ctor},
    vHide ms = some ts → IdNodup ms → ctorOf ts tag = some t → ctorOf ms tag = some t
  | [], _, _, _, h, _, _ => by simp [vHide] at h
  | m :: ms, ts, tag, t, h, hn, hl => by
    simp only [vHide] at h
    split at h
    · rename_i hmh
      cases hr : vHide ms with
      | none => simp [hr] at h
      | some r =>
        simp [hr] at h
        subst h
        have hn' : IdNodup ms := by
          unfold IdNodup at hn ⊢
          simpa [List.filter_cons, hmh] using hn
        simp only [ctorOf, List.find?_cons, hmh, Bool.not_true, Bool.false_and] at hl ⊢
        exact vHide_ctorOf hr hn' hl
    · rename_i hmh
      simp at h
      subst h
      have hmv : m.name.hidden = false := by simpa using hmh
      simp only [ctorOf, List.find?_cons, Name.hidden, Bool.not_true, Bool.false_and] at hl
      have ht := ctorOf_mem hl
      have hne : (m.id == tag) = false := by
        cases hmt : m.id == tag with
        | false => rfl
        | true =>
          exfalso
          have hmt' : m.id = tag := by simpa using hmt
          unfold IdNodup at hn
          simp only [List.filter_cons, hmv, Bool.not_false, if_true, List.map_cons,
            List.nodup_cons] at hn
          apply hn.1
          rw [List.mem_map]
          refine ⟨t, ?_, by rw [ht.2.2, hmt']⟩
          rw [List.mem_filter]
          exact ⟨ht.1, by simp [ht.2.1]⟩
      simp only [ctorOf, List.find?_cons, hmv, hne, Bool.not_false, Bool.and_false]
      exact hl

/-- What the strict test accepts, when the tail in the constraint is a variant type. -/
theorem vstrict_tail {c : VarC} {V T : List Ctor} (hV : c.variant = .variant V)
    (hT : c.tail = .variant T) (h : vSatisfiedStrict c = some true) : vHide V = some T := by
  unfold vSatisfiedStrict vSatisfiedWith at h
  rw [hV, hT] at h
  simp only at h
  split at h
  · cases h
  · cases hh : vHead V with
    | none => simp [hh] at h
    | some hd =>
      cases ht : vTailOf V with
      | none => simp [hh, ht] at h
      | some vt =>
        simp [hh, ht] at h
        unfold vTailOf at ht
        cases hv : vHide V with
        | none => simp [hv] at ht
        | some r =>
          simp only [hv] at ht
          split at ht
          · simp at ht
            rw [← ht] at h
            cases h.2
          · simp at ht
            rw [← ht] at h
            have := h.2
            simp at this
            rw [this]

/-- **The strict test is sound.** If it accepts a constraint whose variant
and tail are variant types, then a pointer to a value of the tail's type,
read at the variant's type, is the same constructor with the same value: the
two types put a constructor's value at the same offset and have the same
size, and whatever constructor a number stands for in the tail's type, it
stands for that constructor in the variant's, with that type. (The numbers
of the variant's constructors in sight have to differ from one another, or a
number does not stand for one constructor.) -/
theorem vstrict_sound {c : VarC} {V T : List Ctor} (hV : c.variant = .variant V)
    (hT : c.tail = .variant T) (hn : IdNodup V) (h : vSatisfiedStrict c = some true) :
    payloadOff T = payloadOff V ∧ vsize T = vsize V ∧
    ∀ p tag x, vcell T p tag = some x → vcell V p tag = some x := by
  have hh := vstrict_tail hV hT h
  have hl := vHide_ltys hh
  refine ⟨by simp [payloadOff, hl], by simp [vsize, hl], ?_⟩
  intro p tag x hx
  unfold vcell at hx ⊢
  cases ht : ctorOf T tag with
  | none => simp [ht] at hx
  | some t =>
    rw [vHide_ctorOf hh hn ht]
    simpa [ht, payloadOff, hl] using hx

/-! ## The lenient test accepts a tail that the cast gets wrong -/

/-- `|a:int, b:long|` -/
def exV : List Ctor := [⟨.lbl "a", tInt, 0⟩, ⟨.lbl "b", tLong, 1⟩]
/-- `|b:long|`, a variant type of its own. -/
def exT : List Ctor := [⟨.lbl "b", tLong, 0⟩]
def exC : VarC := ⟨true, .variant exV, some (.lbl "a"), tInt, .variant exT⟩

/-- `|a:long, b:int|` -/
def exV2 : List Ctor := [⟨.lbl "a", tLong, 0⟩, ⟨.lbl "b", tInt, 1⟩]
/-- `|b:int|` -/
def exT2 : List Ctor := [⟨.lbl "b", tInt, 0⟩]
def exC2 : VarC := ⟨true, .variant exV2, some (.lbl "a"), tLong, .variant exT2⟩

/-- **The lenient test is not sound.** The tail of `|a:int, b:long|` is
`|.pa:int, b:long|`, where `b` keeps the number 1. The lenient test accepts
`|b:long|` as the tail, where `b` has the number 0, and the strict test does
not. A value of `|b:long|` has the number 0 and a `long`; read at the
variant's type, the number 0 is `a`, an `int`.

And the lenient test accepts `|b:int|` as the tail of `|a:long, b:int|`,
where a value's `int` is four bytes after the pointer and the variant's
type has every constructor's value eight bytes after it. -/
theorem vlenient_unsound :
    vTailOf exV = some (.variant [⟨.p (.lbl "a"), tInt, 0⟩, ⟨.lbl "b", tLong, 1⟩]) ∧
    vSatisfiedLenient exC = some true ∧ vSatisfiedStrict exC = some false ∧
    (∀ p, vcell exT p 0 = some (.lbl "b", p + 8, tLong) ∧
      vcell exV p 0 = some (.lbl "a", p + 8, tInt)) ∧
    vSatisfiedLenient exC2 = some true ∧ vSatisfiedStrict exC2 = some false ∧
    payloadOff exT2 = 4 ∧ payloadOff exV2 = 8 := by
  refine ⟨by decide, by decide, by decide, ?_, by decide, by decide, by decide, by decide⟩
  intro p
  constructor <;> rfl

/-! ## Keeping an answer -/

def VTy.ground : VTy → Bool
  | .variant ms => ms.all (·.ty.ground)
  | .ty t => t.ground

/-- A substitution in a type. -/
def VTy.subst (σ : String → CTy) : VTy → VTy
  | .variant ms => .variant (ms.map fun m => { m with ty := m.ty.subst σ })
  | .ty t => .ty (t.subst σ)

def VarC.subst (σ : String → CTy) (c : VarC) : VarC :=
  { c with variant := c.variant.subst σ, head := c.head.subst σ, tail := c.tail.subst σ }

theorem VTy.subst_ground (σ : String → CTy) (t : VTy) (hg : t.ground = true) :
    t.subst σ = t := by
  cases t with
  | ty u => simp [VTy.subst, CTy.subst_ground σ u hg]
  | variant ms =>
    simp only [VTy.ground, List.all_eq_true] at hg
    have : (ms.map fun m => { m with ty := m.ty.subst σ }) = ms := by
      conv => rhs; rw [← List.map_id ms]
      apply List.map_congr_left
      intro m hmem
      simp [CTy.subst_ground σ m.ty (hg m hmem)]
    simp only [VTy.subst, this]

/-- **A constraint with no type variables is the same constraint after any
substitution**, so an answer to it can be kept. -/
theorem vground_stable (σ : String → CTy) (c : VarC) (hv : c.variant.ground = true)
    (hh : c.head.ground = true) (ht : c.tail.ground = true) : c.subst σ = c := by
  unfold VarC.subst
  rw [VTy.subst_ground σ _ hv, VTy.subst_ground σ _ ht, CTy.subst_ground σ _ hh]

/-- `|a:t, b:long|` taken apart as `a:t` and `|.pa:t, b:long|`. -/
def exOpen : VarC :=
  ⟨true, .variant [⟨.lbl "a", .var "t", 0⟩, ⟨.lbl "b", tLong, 1⟩], some (.lbl "a"), .var "t",
    .variant [⟨.p (.lbl "a"), .var "t", 0⟩, ⟨.lbl "b", tLong, 1⟩]⟩

/-- **The answer to a constraint with a type variable can change**, as a
record's can (`ConsRecord.open_unstable`). -/
theorem vopen_unstable :
    vSatisfiedStrict exOpen = some true ∧
    vSatisfiedStrict (exOpen.subst fun _ => .opq "S" 16 true) = some false := by
  decide

/-! ## A variant made of a constructor and a tail -/

def lastNamed (n : Name) : List Ctor → Option Nat
  | [] => none
  | m :: ms =>
    match lastNamed n ms with
    | some i => some (i + 1)
    | none => if m.name = n then some 0 else none

def putAt (l : Name) (h : CTy) : List Ctor → Nat → List Ctor
  | [], _ => []
  | m :: ms, 0 => { m with name := l, ty := h } :: ms
  | m :: ms, i + 1 => m :: putAt l h ms i

/-- `Variant::make` of a constructor and a tail's constructors
(`consMember`): the constructor goes where the last hidden one of its name
is, with that one's number, if the tail has one; otherwise it goes in front
and every constructor is numbered again. -/
def consVar (l : Name) (h : CTy) (t : List Ctor) : List Ctor :=
  match lastNamed (.p l) t with
  | none => renum (⟨l, h, 0⟩ :: t) 0
  | some i => putAt l h t i

theorem renum_filter : ∀ (ms : List Ctor) (i j : Nat),
    renum ((renum ms i).filter (!·.name.hidden)) j = renum (ms.filter (!·.name.hidden)) j
  | [], _, _ => rfl
  | m :: ms, i, j => by
    simp only [renum, List.filter_cons]
    split
    · simp [renum, renum_filter ms (i + 1) (j + 1)]
    · exact renum_filter ms (i + 1) j

/-- **What a variant made of a constructor and a tail is sure to have.**
When the tail has no hidden constructor of the new one's name, the variant's
constructors in sight after the first are the tail's in sight, by name and
type and in order, and that is all: they are numbered again, so a value of
the tail is not a value of the variant as it stands (`vmade_moves`). -/
theorem consVar_normalize {l : Name} {h : CTy} {t : List Ctor}
    (hl : l.hidden = false) (hs : lastNamed (.p l) t = none) :
    ∃ vt, vTailOf (consVar l h t) = some vt ∧
      (normalize vt = normalize (.variant t) ∨
        (vt = .ty .void ∧ t.all (·.name.hidden) = true)) := by
  unfold consVar
  rw [hs]
  simp only [renum, vTailOf, vHide, hl, Bool.false_eq_true, if_false]
  split
  · rename_i hall
    refine ⟨_, rfl, .inr ⟨rfl, ?_⟩⟩
    simp only [List.all_cons, Name.hidden, Bool.true_and] at hall
    have : ∀ (ms : List Ctor) (i : Nat),
        (renum ms i).all (·.name.hidden) = ms.all (·.name.hidden) := by
      intro ms
      induction ms with
      | nil => intro i; rfl
      | cons m ms ih => intro i; simp [renum, ih]
    rw [← this t 1]
    exact hall
  · refine ⟨_, rfl, .inl ?_⟩
    simp only [normalize, List.filter_cons, show (Name.p l).hidden = true from rfl,
      Bool.not_true, Bool.false_eq_true, if_false]
    rw [renum_filter]

/-- The variant made of `a:int` and `|b:long|` has `b` at the number 1, and
the lenient test, which is the one for a variant that is made, accepts the
three together. -/
theorem vmade_moves :
    consVar (.lbl "a") tInt exT = exV ∧
    vSatisfied ⟨false, .variant exV, some (.lbl "a"), tInt, .variant exT⟩ = some true ∧
    ctorOf exT 0 = some ⟨.lbl "b", tLong, 0⟩ ∧ ctorOf exV 1 = some ⟨.lbl "b", tLong, 1⟩ := by
  decide

end HobbesCore.ConsVariant
