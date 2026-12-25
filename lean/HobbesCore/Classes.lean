/-
Type classes, and how a constraint is resolved.

Hobbes does not pass dictionaries. An expression that uses an overloaded name
has a constraint in its type, `Add int int c => ...`, and once the types in
the constraint are known the compiler finds the instance they select and puts
the instance's definition of the name where the name was (`unqualifyTypes`,
`TCUnqualify` in `lang/preds/class.C`). An instance can be stated for a
pattern of types and can need constraints of its own, `instance (Show a) =>
Show [a]`; then the definitions it gives use the names of those constraints,
which are resolved in turn at the types the pattern was matched at. An instance can
also ask that two types differ, `instance (a != b, Convert a b) => Add a b b`,
and then it is for the types where they do. And it can take a record type
apart, `instance (r={lbl:h*t}, Show h, Show t) => Show r`, which is to ask
that `r` be the same type as the record made of `lbl`, `h` and `t`.

A class can say that some of its parameters decide another, `class Array a b
| a -> b`. Then an instance may need a constraint with a type in it that
nothing else gives, `instance (Array as a, Show a) => Show as`: the instance
found for `Array as` at the types that are known says what `a` is.

And an instance can need a type that is worked out from others: the type a
name stands for (`Data t r`), what a recursive type unrolls to (`IsoRecur t
u`), the size of a type (`SizeOf t n`). Those are functions of types, which
the world has (`World.fns`), and the instance says which of its types is
which function of which others (`Inst.finds`).

Here an overloaded name is a term variable. An expression with constraints
`cs` is a term typed in the context `evCtx W cs`, which has one variable for
each member of each constraint, at the member's type; `Resolves W cs ds`
finds the definitions `ds` for those variables; and resolving the expression
is substituting them. `resolve_sound` says the result is a term the core rules
accept at the same type.
-/
import HobbesCore.Soundness

namespace HobbesCore

/--
Whether two types are the same, answered at once when they are one object in
memory. A search compares a type with one made by putting what a variable is
bound to into a pattern, and what is bound is a part of the type it was
matched against: the two are then mostly the same objects, and comparing them
part by part takes time that grows with the square of the number of members
of a record type. What is decided is the same either way (`withPtrEqDecEq`
gives a `Decidable (a = b)`, with the proof).
-/
def Ty.decEqFast (a b : Ty) : Decidable (a = b) :=
  withPtrEqDecEq a b fun _ =>
    match a, b with
    | .rowCons l t r, .rowCons l' t' r' =>
      if hl : l = l' then
        match Ty.decEqFast t t' with
        | isTrue ht =>
          match Ty.decEqFast r r' with
          | isTrue hr => isTrue (by rw [hl, ht, hr])
          | isFalse hr => isFalse (fun h => hr (by cases h; rfl))
        | isFalse ht => isFalse (fun h => ht (by cases h; rfl))
      else isFalse (fun h => hl (by cases h; rfl))
    | .fn t r, .fn t' r' =>
      match Ty.decEqFast t t' with
      | isTrue ht =>
        match Ty.decEqFast r r' with
        | isTrue hr => isTrue (by rw [ht, hr])
        | isFalse hr => isFalse (fun h => hr (by cases h; rfl))
      | isFalse ht => isFalse (fun h => ht (by cases h; rfl))
    | a, b => instDecidableEqTy a b

instance (priority := high) : DecidableEq Ty := Ty.decEqFast

/-- A constraint: the class numbered `cls`, at the types `tys`. -/
structure Constraint where
  cls : Nat
  tys : List Ty
  deriving DecidableEq

/-- A constraint with a substitution applied to its types. -/
def Constraint.subst (c : Constraint) (σ : Nat → Ty) : Constraint :=
  ⟨c.cls, c.tys.map (·.subst σ)⟩

/--
A class: the types of its members. Type variable `i` of a member's type is
the class's `i`th parameter.
-/
structure Class where
  members : List Ty
  /--
  the functional dependencies: the parameters at the places `deps.1` decide the
  one at `deps.2` (`class Array a b | a -> b`). They change nothing about what
  a resolution is, only how one is found.
  -/
  deps : List (List Nat × Nat)

/--
An instance, `instance (needs, apart, same) => cls pats where members`. The
types in `pats`, `needs`, `apart` and `same` share the instance's type
variables. Term variable `k` of
a member is the `k`th of the members of the constraints in `needs`, in order.
-/
structure Inst where
  cls : Nat
  /-- how many type variables the instance has (none: it is for the types it names alone) -/
  vars : Nat
  pats : List Ty
  needs : List Constraint
  /-- pairs of types that have to differ for the instance to apply (`a != b`) -/
  apart : List (Ty × Ty)
  /--
  pairs of types that have to be the same (`r={lbl:h*t}`, which takes a record
  type apart: `r` is the record type made of `lbl`, `h` and `t`). The search
  finds the variables of one of a pair by matching it against the other, when
  the other is known.
  -/
  same : List (Ty × Ty)
  /--
  types that are functions of others: `(f, args, t)` says that `t` is what the
  function numbered `f` of the world gives for `args`
  -/
  finds : List (Nat × List Ty × Ty)
  /--
  where the search can look for a type: `(f, args, t)` says to try what the
  function numbered `f` gives for `args` for the variables of `t` that nothing
  has given yet. These say nothing about what a resolution is. (A record type
  made of a head and a tail is the same as one given only up to the members
  that are hidden, so which of the two the other is found from depends on
  which is known.)
  -/
  guesses : List (Nat × List Ty × Ty)
  members : List Term

/-- The classes and instances that are in scope. -/
structure World where
  classes : List Class
  insts : List Inst
  /-- the functions of types that instances can ask for (none where there is no such type) -/
  fns : List (List Ty → Option Ty)

/-- What the function numbered `f` gives for some types. -/
def World.fn (W : World) (f : Nat) (args : List Ty) : Option Ty :=
  match nth? W.fns f with
  | some g => g args
  | none => none

/-- The substitution that sends type variable `i` to the `i`th of `tys`. -/
def params (tys : List Ty) (n : Nat) : Ty := (nth? tys n).getD (.prim .unit)

/-- The types of a class's members at a constraint's types. -/
def World.memberTys (W : World) (c : Constraint) : Ctx :=
  match nth? W.classes c.cls with
  | some k => k.members.map (·.subst (params c.tys))
  | none => []

/-- The context of the names a list of constraints lets an expression use. -/
def World.evCtx (W : World) : List Constraint → Ctx
  | [] => []
  | c :: cs => W.memberTys c ++ W.evCtx cs

/-- The substitution that sends term variable `k` to the `k`th of `ds`. -/
def envOf (ds : List Term) (n : Nat) : Term := (nth? ds n).getD (.lit .unit)

/--
Where the names of a constraint start in the context of some constraints, if
it is one of them.
-/
def World.offset? (W : World) : List Constraint → Constraint → Option Nat
  | [], _ => none
  | a :: A, c => if a = c then some 0 else (W.offset? A c).map (· + (W.memberTys a).length)

/-- Each term of a list has the type at its place in a context, given the variables of `Γ`. -/
inductive AllTypedIn (Γ : Ctx) : List Term → Ctx → Prop
  | nil : AllTypedIn Γ [] []
  | cons {d : Term} {ds : List Term} {T : Ty} {Ts : Ctx} :
      HasType [] Γ d T → AllTypedIn Γ ds Ts → AllTypedIn Γ (d :: ds) (T :: Ts)

/--
An instance is well formed when each member it gives has the type the class
states for it at the instance's pattern, given the names of the constraints
the instance needs.
-/
def World.InstOk (W : World) (i : Inst) : Prop :=
  AllTypedIn (W.evCtx i.needs) i.members (W.memberTys ⟨i.cls, i.pats⟩)

def World.Ok (W : World) : Prop := ∀ i, i ∈ W.insts → W.InstOk i

/-! ## Members that use one another

The compiler resolves a constraint for a recursive type by taking the
constraint to hold while it resolves what the instance needs
(`TClass::matches` keeps it in a memo of what is being tried). The members it
makes then call one another, and themselves. Here that is one recursive
function, `knot`, from unit to the record of the members: inside it a member
is the member of that name of the function applied again, and outside it the
same.
-/

/-- The terms `g k`, `g (k + 1)`, ..., `n` of them. -/
def tabulate (g : Nat → Term) : Nat → Nat → List Term
  | _, 0 => []
  | k, n + 1 => g k :: tabulate g (k + 1) n

/-- The name of the `k`th member in the record of a constraint's members. -/
def memberLabel (k : Nat) : String := String.mk (List.replicate (k + 1) 'm')

def membersRow : Nat → List Ty → Ty
  | _, [] => .rowNil
  | k, T :: Ts => .rowCons (memberLabel k) T (membersRow (k + 1) Ts)

def membersRec : Nat → List Term → Term
  | _, [] => .recNil
  | k, m :: ms => .recCons (memberLabel k) m (membersRec (k + 1) ms)

/--
Inside the function: the first `n` variables are the members, each got from
the function (variable 1) applied again, and the rest are moved past the two
variables the function binds.
-/
def knotEnv (n : Nat) (x : Nat) : Term :=
  if x < n then .proj (.app (.var 1) (.lit .unit)) (memberLabel x) else .var (x - n + 2)

/-- The recursive function that gives the record of some members that use one another. -/
def knot (ms : List Term) : Term :=
  .fixfn (membersRec 0 (ms.map (·.subst (knotEnv ms.length))))

/-- Members whose first variables are the members themselves, as terms that do not use them. -/
def knotMembers (ms : List Term) : List Term :=
  tabulate (fun k => .proj (.app (knot ms) (.lit .unit)) (memberLabel k)) 0 ms.length

/--
Resolving a list of constraints, given some that are taken to hold (`A`).
Each is matched by an instance at some types `σ` for the instance's
variables, at which the types the instance wants apart differ and the ones it
wants the same are, and the ones it has as functions of others are those;
the constraints the instance needs are resolved at those types; and the instance's members, with the names they use replaced by what
those resolved to, are the definitions of the constraint's names (`cons`).
What the instance needs may be resolved taking the constraint itself to hold,
and then the members are tied together (`recur`). A constraint that is taken
to hold resolves to its own names (`assumed`).
-/
inductive Resolves (W : World) : List Constraint → List Constraint → List Term → Prop
  | nil {A : List Constraint} : Resolves W A [] []
  | cons {A : List Constraint} {i : Inst} {σ : Nat → Ty} {ns : List Term} {cs : List Constraint}
      {ds : List Term} :
      i ∈ W.insts →
      (∀ p, p ∈ i.apart → p.1.subst σ ≠ p.2.subst σ) →
      (∀ p, p ∈ i.same → p.1.subst σ = p.2.subst σ) →
      (∀ p, p ∈ i.finds → W.fn p.1 (p.2.1.map (·.subst σ)) = some (p.2.2.subst σ)) →
      Resolves W A (i.needs.map (·.subst σ)) ns →
      Resolves W A cs ds →
      Resolves W A (⟨i.cls, i.pats.map (·.subst σ)⟩ :: cs)
        (i.members.map (·.subst (envOf ns)) ++ ds)
  | recur {A : List Constraint} {i : Inst} {σ : Nat → Ty} {ns : List Term} {cs : List Constraint}
      {ds : List Term} :
      i ∈ W.insts →
      (∀ p, p ∈ i.apart → p.1.subst σ ≠ p.2.subst σ) →
      (∀ p, p ∈ i.same → p.1.subst σ = p.2.subst σ) →
      (∀ p, p ∈ i.finds → W.fn p.1 (p.2.1.map (·.subst σ)) = some (p.2.2.subst σ)) →
      Resolves W (⟨i.cls, i.pats.map (·.subst σ)⟩ :: A) (i.needs.map (·.subst σ)) ns →
      Resolves W A cs ds →
      Resolves W A (⟨i.cls, i.pats.map (·.subst σ)⟩ :: cs)
        (knotMembers (i.members.map (·.subst (envOf ns))) ++ ds)
  | assumed {A : List Constraint} {c : Constraint} {o : Nat} {cs : List Constraint}
      {ds : List Term} :
      W.offset? A c = some o →
      Resolves W A cs ds →
      Resolves W A (c :: cs) (tabulate .var o (W.memberTys c).length ++ ds)

/-! ## Resolution gives terms of the members' types -/

theorem params_subst (tys : List Ty) (σ : Nat → Ty) (n : Nat) :
    (params tys n).subst σ = params (tys.map (·.subst σ)) n := by
  induction tys generalizing n with
  | nil => rfl
  | cons t ts ih =>
    cases n with
    | zero => rfl
    | succ n => exact ih n

theorem World.memberTys_subst (W : World) (c : Constraint) (σ : Nat → Ty) :
    substCtx σ (W.memberTys c) = W.memberTys (c.subst σ) := by
  have hmap : ∀ (ms : List Ty),
      substCtx σ (ms.map (·.subst (params c.tys))) =
        ms.map (·.subst (params (c.tys.map (·.subst σ)))) := by
    intro ms
    induction ms with
    | nil => rfl
    | cons m ms ih =>
      have hm : (m.subst (params c.tys)).subst σ = m.subst (params (c.tys.map (·.subst σ))) := by
        rw [Ty.subst_subst]
        exact congrArg m.subst (funext (params_subst c.tys σ))
      exact congr2 List.cons hm ih
  show substCtx σ (match nth? W.classes c.cls with
      | some k => k.members.map (·.subst (params c.tys))
      | none => []) =
    (match nth? W.classes c.cls with
      | some k => k.members.map (·.subst (params (c.tys.map (·.subst σ))))
      | none => [])
  cases nth? W.classes c.cls with
  | none => rfl
  | some k => exact hmap k.members

theorem substCtx_append (σ : Nat → Ty) : ∀ (Γ Δ : Ctx),
    substCtx σ (Γ ++ Δ) = substCtx σ Γ ++ substCtx σ Δ
  | [], _ => rfl
  | A :: Γ, Δ => congrArg (List.cons (A.subst σ)) (substCtx_append σ Γ Δ)

theorem World.evCtx_subst (W : World) (σ : Nat → Ty) : ∀ (cs : List Constraint),
    substCtx σ (W.evCtx cs) = W.evCtx (cs.map (·.subst σ))
  | [] => rfl
  | c :: cs => by
    show substCtx σ (W.memberTys c ++ W.evCtx cs) =
      W.memberTys (c.subst σ) ++ W.evCtx (cs.map (·.subst σ))
    rw [substCtx_append, W.memberTys_subst c σ, W.evCtx_subst σ cs]

theorem AllTypedIn.append {Γ : Ctx} {ds es : List Term} {Ts Us : Ctx} (h1 : AllTypedIn Γ ds Ts)
    (h2 : AllTypedIn Γ es Us) : AllTypedIn Γ (ds ++ es) (Ts ++ Us) := by
  induction h1 with
  | nil => exact h2
  | cons hd _ ih => exact .cons hd ih

theorem AllTypedIn.length {Γ : Ctx} {ds : List Term} {Ts : Ctx} (h : AllTypedIn Γ ds Ts) :
    ds.length = Ts.length := by
  induction h with
  | nil => rfl
  | cons _ _ ih => exact congrArg Nat.succ ih

/-- The terms of a typed list, looked up by position, have the types at their positions. -/
theorem AllTypedIn.env {Γ : Ctx} {ds : List Term} {Ts : Ctx} (h : AllTypedIn Γ ds Ts) :
    ∀ x A, lookup Ts x = some A → HasType [] Γ (envOf ds x) A := by
  induction h with
  | nil => intro x A hx; exact (lookup_nil hx).elim
  | cons hd _ ih =>
    intro x A hx
    cases x with
    | zero =>
      have hTA := Option.some.inj hx
      subst hTA
      exact hd
    | succ n => exact ih n A hx

/-- Members that use some names, with definitions put for the names, have the members' types. -/
theorem AllTypedIn.close {Γ Δ : Ctx} {ms : List Term} {Ts : Ctx} (h : AllTypedIn Γ ms Ts)
    (σ : Nat → Ty) {ns : List Term} (hns : AllTypedIn Δ ns (substCtx σ Γ)) :
    AllTypedIn Δ (ms.map (·.subst (envOf ns))) (substCtx σ Ts) := by
  induction h with
  | nil => exact .nil
  | cons hd _ ih => exact .cons ((hd.tsubst σ).subst (envOf ns) hns.env) ih

theorem tabulate_typed {Γ : Ctx} {g : Nat → Term} : ∀ (Ts : Ctx) (k : Nat),
    (∀ j A, lookup Ts j = some A → HasType [] Γ (g (k + j)) A) →
    AllTypedIn Γ (tabulate g k Ts.length) Ts
  | [], _, _ => .nil
  | T :: Ts, k, h =>
    .cons (h 0 T rfl) (tabulate_typed Ts (k + 1) (fun j A hj => by
      have := h (j + 1) A hj
      rw [show k + (j + 1) = k + 1 + j by omega] at this
      exact this))

theorem lookup_append (Ts Γ : Ctx) : ∀ (x : Nat),
    lookup (Ts ++ Γ) x = if x < Ts.length then lookup Ts x else lookup Γ (x - Ts.length) := by
  induction Ts with
  | nil => intro x; simp
  | cons T Ts ih =>
    intro x
    cases x with
    | zero => simp [lookup]
    | succ x => simp [lookup, ih x]

theorem memberLabel_inj {a b : Nat} (h : memberLabel a = memberLabel b) : a = b := by
  have h1 : List.replicate (a + 1) 'm' = List.replicate (b + 1) 'm' := congrArg String.data h
  have h2 := congrArg List.length h1
  simp only [List.length_replicate] at h2
  omega

theorem membersRow_field? : ∀ (Ts : List Ty) (k j : Nat) (A : Ty), lookup Ts j = some A →
    (membersRow k Ts).field? (memberLabel (k + j)) = some A
  | [], _, _, _, h => (lookup_nil h).elim
  | T :: Ts, k, 0, A, h => by
    have hTA : T = A := Option.some.inj h
    subst hTA
    exact Ty.field?_cons_eq _ _ _
  | T :: Ts, k, j + 1, A, h => by
    have hne : memberLabel (k + (j + 1)) ≠ memberLabel k := fun e => by
      have := memberLabel_inj e
      omega
    show (Ty.rowCons (memberLabel k) T (membersRow (k + 1) Ts)).field? _ = some A
    rw [Ty.field?_cons_ne T _ hne, show k + (j + 1) = k + 1 + j by omega]
    exact membersRow_field? Ts (k + 1) j A h

theorem membersRec_typed {Δ : Ctx} {ms : List Term} {Ts : Ctx} (h : AllTypedIn Δ ms Ts) :
    ∀ k, HasType [] Δ (membersRec k ms) (.record (membersRow k Ts)) := by
  induction h with
  | nil => intro k; exact .recNil
  | cons hd _ ih => intro k; exact .recCons hd (ih (k + 1))

theorem knotEnv_typed (Ts Γ : Ctx) : ∀ x A, lookup (Ts ++ Γ) x = some A →
    HasType [] (.prim .unit :: .fn (.prim .unit) (.record (membersRow 0 Ts)) :: Γ)
      (knotEnv Ts.length x) A := by
  intro x A h
  rw [lookup_append] at h
  unfold knotEnv
  by_cases hx : x < Ts.length
  · rw [if_pos hx] at h
    rw [if_pos hx]
    have hf := membersRow_field? Ts 0 x A h
    rw [Nat.zero_add] at hf
    exact .proj (.app (.var rfl) .lit) hf
  · rw [if_neg hx] at h
    rw [if_neg hx]
    exact .var h

/--
Members that use one another, tied together, have the members' types and no
longer use the names of the members.
-/
theorem knot_typed {Γ : Ctx} {ms : List Term} {Ts : Ctx} (h : AllTypedIn (Ts ++ Γ) ms Ts) :
    AllTypedIn Γ (knotMembers ms) Ts := by
  have hin : ∀ {ms : List Term} {Us : Ctx}, AllTypedIn (Ts ++ Γ) ms Us →
      AllTypedIn (.prim .unit :: .fn (.prim .unit) (.record (membersRow 0 Ts)) :: Γ)
        (ms.map (·.subst (knotEnv Ts.length))) Us := by
    intro ms Us hm
    induction hm with
    | nil => exact .nil
    | cons hd _ ih => exact .cons (hd.subst _ (knotEnv_typed Ts Γ)) ih
  have hl := h.length
  have hk : HasType [] Γ (knot ms) (.fn (.prim .unit) (.record (membersRow 0 Ts))) := by
    unfold knot
    rw [hl]
    exact .fixfn (membersRec_typed (hin h) 0)
  unfold knotMembers
  rw [hl]
  refine tabulate_typed Ts 0 ?_
  intro j A hj
  have hf := membersRow_field? Ts 0 j A hj
  exact .proj (.app hk .lit) hf

theorem World.offset?_lookup (W : World) : ∀ (A : List Constraint) (c : Constraint) (o : Nat),
    W.offset? A c = some o → ∀ j T, lookup (W.memberTys c) j = some T →
      lookup (W.evCtx A) (o + j) = some T
  | [], _, _, h => by cases h
  | a :: A, c, o, h => by
    intro j T hj
    show lookup (W.memberTys a ++ W.evCtx A) (o + j) = some T
    unfold World.offset? at h
    by_cases hac : a = c
    · rw [if_pos hac] at h
      have ho : 0 = o := Option.some.inj h
      subst ho
      subst hac
      rw [Nat.zero_add]
      exact lookup_append_left _ hj
    · rw [if_neg hac] at h
      cases ho : W.offset? A c with
      | none => rw [ho] at h; cases h
      | some o' =>
        rw [ho] at h
        have hoo : o' + (W.memberTys a).length = o := Option.some.inj h
        subst hoo
        rw [lookup_append, if_neg (by omega),
          show o' + (W.memberTys a).length + j - (W.memberTys a).length = o' + j by omega]
        exact W.offset?_lookup A c o' ho j T hj

/--
What a list of constraints resolves to has the types of the constraints'
members, given the names of the constraints taken to hold, when every instance
is well formed.
-/
theorem Resolves.typed {W : World} (hW : W.Ok) {A cs : List Constraint} {ds : List Term}
    (h : Resolves W A cs ds) : AllTypedIn (W.evCtx A) ds (W.evCtx cs) := by
  induction h with
  | nil => exact .nil
  | @cons A i σ ns cs ds hi _ _ _ _ _ ihn ihc =>
    have hn : AllTypedIn (W.evCtx A) ns (substCtx σ (W.evCtx i.needs)) := by
      rw [W.evCtx_subst σ i.needs]; exact ihn
    have hm := (hW i hi).close σ hn
    rw [W.memberTys_subst ⟨i.cls, i.pats⟩ σ] at hm
    exact hm.append ihc
  | @recur A i σ ns cs ds hi _ _ _ _ _ ihn ihc =>
    have hn : AllTypedIn (W.memberTys ⟨i.cls, i.pats.map (·.subst σ)⟩ ++ W.evCtx A) ns
        (substCtx σ (W.evCtx i.needs)) := by
      rw [W.evCtx_subst σ i.needs]; exact ihn
    have hm := (hW i hi).close σ hn
    rw [W.memberTys_subst ⟨i.cls, i.pats⟩ σ] at hm
    exact (knot_typed hm).append ihc
  | @assumed A c o cs ds ho _ ih =>
    exact (tabulate_typed _ o (fun j T hj => .var (W.offset?_lookup A c o ho j T hj))).append ih

/--
Resolving the constraints of an expression gives a term the core rules accept:
an expression typed with the names of its constraints, with what the
constraints resolve to put for the names, is a closed term of the same type.
-/
theorem resolve_sound {W : World} (hW : W.Ok) {cs : List Constraint} {ds : List Term}
    {e : Term} {T : Ty} (he : HasType [] (W.evCtx cs) e T) (h : Resolves W [] cs ds) :
    HasType [] [] (e.subst (envOf ds)) T :=
  he.subst (envOf ds) (h.typed hW).env

/-! ## Finding the instances

`Resolves` says what a resolution is; `resolve?` finds one, the way the
compiler does (`TClass::matches`). An instance without type variables is
looked for first, and has to be the only one for the constraint's types. If
there is none, the instances with variables are tried in the order they were
stated, and the first whose pattern matches and whose own constraints resolve
is the one used. The search is bounded by `fuel`, as the compiler bounds the
depth of its own, and when the fuel runs out the search has no answer: it
does not go on to try another instance.

A constraint can be asked with only some of its types known, when its class
has a dependency from those to another (`TClass::refine`): the instance found
for the known ones gives the rest. That is how the types of an instance's
variables are found when its pattern does not give them all. Each answer
comes with the fact that it is a resolution (`Answer`), so the search for the
types needs nothing proved about it: what it found is checked against the
instance once all the types are in.
-/

/-- Set entry `n` of a list of bindings, if nothing else is bound there. -/
def bind? : List (Option Ty) → Nat → Ty → Option (List (Option Ty))
  | [], _, _ => none
  | none :: bs, 0, t => some (some t :: bs)
  | some u :: bs, 0, t => if u = t then some (some u :: bs) else none
  | b :: bs, n + 1, t => (bind? bs n t).map (b :: ·)

/--
Match a pattern against a type, binding the pattern's variables. (A pattern
with a variable under a `mu` or `exists` matches nothing: this looks for the
same type there.)
-/
def Ty.match? : Ty → Ty → List (Option Ty) → Option (List (Option Ty))
  | .var n, t, bs => bind? bs n t
  | .fn a b, .fn a' b', bs => (a.match? a' bs).bind (b.match? b')
  | .arr a, .arr a', bs => a.match? a' bs
  | .rowCons l a r, .rowCons l' a' r', bs =>
    if l = l' then (a.match? a' bs).bind (r.match? r') else none
  | .record r, .record r', bs => r.match? r' bs
  | .variant r, .variant r', bs => r.match? r' bs
  | p, t, bs => if p = t then some bs else none

def matchAll? : List Ty → List Ty → List (Option Ty) → Option (List (Option Ty))
  | [], [], bs => some bs
  | p :: ps, t :: ts, bs => (p.match? t bs).bind (matchAll? ps ts)
  | _, _, _ => none

/-- Match patterns against those of a constraint's types that are known. -/
def matchKnown? : List Ty → List (Option Ty) → List (Option Ty) → Option (List (Option Ty))
  | [], [], bs => some bs
  | p :: ps, some t :: q, bs => (p.match? t bs).bind (matchKnown? ps q)
  | _ :: ps, none :: q, bs => matchKnown? ps q bs
  | _, _, _ => none

/-- The types bound so far, with `t` where none is. -/
def filled (bs : List (Option Ty)) (t : Ty) : List Ty := bs.map (·.getD t)

/--
A type at what is bound so far, if all its variables are bound: that is, if it
comes out the same whatever is put for the ones that are not.
-/
def Ty.known? (t : Ty) (bs : List (Option Ty)) : Option Ty :=
  let a := t.subst (params (filled bs (.prim .unit)))
  if a = t.subst (params (filled bs (.prim .bool))) then some a else none

/--
Go through the pairs of types that have to be the same, binding the variables
of one of a pair by matching it against the other where the other is known.
-/
def sameStep? : List (Ty × Ty) → List (Option Ty) → Option (List (Option Ty))
  | [], bs => some bs
  | (a, b) :: ps, bs =>
    match a.known? bs, b.known? bs with
    | some a', _ => (b.match? a' bs).bind (sameStep? ps)
    | none, some b' => (a.match? b' bs).bind (sameStep? ps)
    | none, none => sameStep? ps bs

/-- The types of a list at what is bound so far, if that is enough to know them all. -/
def allKnown? (ts : List Ty) (bs : List (Option Ty)) : Option (List Ty) :=
  ts.mapM (·.known? bs)

/--
Go through the types that are functions of others, binding the variables of
each whose arguments are known by matching it against what the function
gives. There is no binding at all where the function gives nothing.
-/
def findStep? (fn : Nat → List Ty → Option Ty) :
    List (Nat × List Ty × Ty) → List (Option Ty) → Option (List (Option Ty))
  | [], bs => some bs
  | (f, args, t) :: ps, bs =>
    match allKnown? args bs with
    | some args' => ((fn f args').bind fun t' => t.match? t' bs).bind (findStep? fn ps)
    | none => findStep? fn ps bs

/--
Go through the places to look for a type, binding the variables of each type
that is not known yet, and whose arguments are, from what the function gives.
-/
def guessStep (fn : Nat → List Ty → Option Ty) :
    List (Nat × List Ty × Ty) → List (Option Ty) → List (Option Ty)
  | [], bs => bs
  | (f, args, t) :: ps, bs =>
    match t.known? bs, allKnown? args bs with
    | none, some args' =>
      guessStep fn ps (((fn f args').bind fun t' => t.match? t' bs).getD bs)
    | _, _ => guessStep fn ps bs

/--
Go through all three until nothing more is bound, `n` times at most, so that
what one binds reaches the others.
-/
def sameSteps? (fn : Nat → List Ty → Option Ty) (i : Inst) :
    Nat → List (Option Ty) → Option (List (Option Ty))
  | 0, bs => some bs
  | n + 1, bs =>
    ((sameStep? i.same bs).bind (findStep? fn i.finds)).bind fun bs' =>
      let bs' := guessStep fn i.guesses bs'
      if bs' = bs then some bs else sameSteps? fn i n bs'

/-- What a search found: an answer, that there is none, or neither before its fuel ran out. -/
inductive Found (α : Type) where
  | ok (a : α)
  | no
  | stuck

/-- A constraint, what it resolves to given some that are taken to hold, and that it does. -/
structure Answer (W : World) (A : List Constraint) where
  c : Constraint
  d : List Term
  ok : Resolves W A [c] d

/-- A resolution of one constraint goes in front of a resolution of others. -/
theorem Resolves.single {W : World} {A : List Constraint} {c : Constraint} {d : List Term}
    (h : Resolves W A [c] d) {cs : List Constraint} {ds : List Term} (hcs : Resolves W A cs ds) :
    Resolves W A (c :: cs) (d ++ ds) := by
  cases h with
  | cons hi hap hsame hfinds hn hrest =>
    cases hrest
    rw [List.append_nil]
    exact .cons hi hap hsame hfinds hn hcs
  | recur hi hap hsame hfinds hn hrest =>
    cases hrest
    rw [List.append_nil]
    exact .recur hi hap hsame hfinds hn hcs
  | assumed ho hrest =>
    cases hrest
    rw [List.append_nil]
    exact .assumed ho hcs

/-- What a list of answers resolves to, one after another. -/
def Answer.terms {W : World} {A : List Constraint} : List (Answer W A) → List Term
  | [] => []
  | a :: as => a.d ++ Answer.terms as

theorem Answer.all {W : World} {A : List Constraint} : ∀ (as : List (Answer W A)),
    Resolves W A (as.map (·.c)) (Answer.terms as)
  | [] => .nil
  | a :: as => a.ok.single (Answer.all as)

/-- The dependencies of a class. -/
def World.deps (W : World) (cls : Nat) : List (List Nat × Nat) :=
  match nth? W.classes cls with
  | some k => k.deps
  | none => []

/--
Whether a constraint can be asked with these of its types known: with all of
them, or with those that one of its class's dependencies decides another from,
the other not being known.
-/
def askable (deps : List (List Nat × Nat)) (q : List (Option Ty)) : Bool :=
  q.all (·.isSome) || deps.any fun d =>
    d.1.all (fun k => ((nth? q k).getD none).isSome) && ((nth? q d.2).getD none).isNone

/--
Go through the constraints an instance needs, asking each that has no answer
yet and can be asked, and binding the instance's variables from the answer. A
constraint asked with all its types known has to have an answer; one asked
with some is left for later if it has none.
-/
def needsStep {W : World} {A : List Constraint} (deps : Nat → List (List Nat × Nat))
    (ask : Nat → List (Option Ty) → Found (Answer W A)) :
    List Constraint → List (Option (Answer W A)) → List (Option Ty) →
      Found (List (Option (Answer W A)) × List (Option Ty))
  | n :: ns, none :: got, bs =>
    let q := n.tys.map (·.known? bs)
    let later := fun (a : Option (Answer W A)) (bs : List (Option Ty)) =>
      match needsStep deps ask ns got bs with
      | .ok (got', bs') => Found.ok (a :: got', bs')
      | .no => .no
      | .stuck => .stuck
    if askable (deps n.cls) q then
      match ask n.cls q with
      | .ok a =>
        (match matchAll? n.tys a.c.tys bs with
          | some bs' => later (some a) bs'
          | none => .no)
      | .no => if q.all (·.isSome) then .no else later none bs
      | .stuck => .stuck
    else later none bs
  | _ :: ns, some a :: got, bs =>
    (match needsStep deps ask ns got bs with
      | .ok (got', bs') => .ok (some a :: got', bs')
      | .no => .no
      | .stuck => .stuck)
  | _, _, bs => .ok ([], bs)

/--
Find the types of an instance's variables and the answers to the constraints
it needs, going round until every constraint has an answer or a round finds
nothing new.
-/
def solve {W : World} {A : List Constraint} (i : Inst) (ask : Nat → List (Option Ty) → Found (Answer W A)) :
    Nat → List (Option (Answer W A)) → List (Option Ty) →
      Found (List (Option (Answer W A)) × List (Option Ty))
  | 0, got, bs => .ok (got, bs)
  | rounds + 1, got, bs =>
    match sameSteps? W.fn i (i.same.length + i.finds.length + i.guesses.length + 1) bs with
    | none => .no
    | some bs1 =>
      match needsStep W.deps ask i.needs got bs1 with
      | .ok (got', bs') =>
        if got'.all (·.isSome) then
          (match sameSteps? W.fn i (i.same.length + i.finds.length + i.guesses.length + 1) bs' with
            | some bs'' => .ok (got', bs'')
            | none => .no)
        else if (got'.filter (·.isSome)).length = (got.filter (·.isSome)).length ∧ bs' = bs then
          .ok (got', bs')
        else solve i ask rounds got' bs'
      | .no => .no
      | .stuck => .stuck

/--
The types found for an instance's variables, what the constraints it needs
resolve to at them, and that at them the types it wants apart differ and the
ones it wants the same are.
-/
structure Solved (W : World) (A : List Constraint) (i : Inst) where
  σ : Nat → Ty
  ns : List Term
  apart : ∀ p, p ∈ i.apart → p.1.subst σ ≠ p.2.subst σ
  same : ∀ p, p ∈ i.same → p.1.subst σ = p.2.subst σ
  finds : ∀ p, p ∈ i.finds → W.fn p.1 (p.2.1.map (·.subst σ)) = some (p.2.2.subst σ)
  needs : Resolves W A (i.needs.map (·.subst σ)) ns

/--
Find the types of an instance's variables, given those of a constraint's
types that are known and how to ask for the constraints the instance needs.
The types found are used only if, at them, the answers are for the
constraints the instance needs, the types it wants apart differ, the ones
it wants the same are and the ones that are functions of others are those; and, as the compiler has it, only if they leave no
variable in the instance's pattern or in the types it wants apart.
-/
def Inst.solve? {W : World} {A : List Constraint} (i : Inst) (q : List (Option Ty))
    (ask : Nat → List (Option Ty) → Found (Answer W A)) : Found (Solved W A i) :=
  match matchKnown? i.pats q (List.replicate i.vars none) with
  | none => .no
  | some bs0 =>
    match solve i ask (i.needs.length + 1) (i.needs.map fun _ => none) bs0 with
    | .ok (got, bs) =>
      let σ := params (filled bs (.prim .unit))
      let as := got.filterMap id
      if h : as.map (·.c) = i.needs.map (·.subst σ) ∧
          (∀ p, p ∈ i.apart → p.1.subst σ ≠ p.2.subst σ) ∧
          (∀ p, p ∈ i.same → p.1.subst σ = p.2.subst σ) ∧
          (∀ p, p ∈ i.finds → W.fn p.1 (p.2.1.map (·.subst σ)) = some (p.2.2.subst σ)) then
        if i.pats.all (fun p => (p.known? bs).isSome) &&
            i.apart.all (fun p => (p.1.known? bs).isSome && (p.2.known? bs).isSome) then
          .ok ⟨σ, Answer.terms as, h.2.1, h.2.2.1, h.2.2.2, h.1 ▸ Answer.all as⟩
        else .no
      else .no
    | .no => .no
    | .stuck => .stuck

/-- What a constraint of which some types are known resolves to by one instance, and its types. -/
def Inst.use? {W : World} {A : List Constraint} (i : Inst) (hi : i ∈ W.insts)
    (q : List (Option Ty)) (ask : Nat → List (Option Ty) → Found (Answer W A)) :
    Found (Answer W A) :=
  match i.solve? q ask with
  | .ok s =>
    .ok ⟨⟨i.cls, i.pats.map (·.subst s.σ)⟩, i.members.map (·.subst (envOf s.ns)), by
      have hr := Resolves.cons hi s.apart s.same s.finds s.needs .nil
      rw [List.append_nil] at hr
      exact hr⟩
  | .no => .no
  | .stuck => .stuck

/--
What a constraint resolves to by one instance, where what the instance needs
is asked for with the constraint itself taken to hold.
-/
def Inst.useRec? {W : World} {A : List Constraint} (i : Inst) (hi : i ∈ W.insts)
    (c : Constraint) (ask : Nat → List (Option Ty) → Found (Answer W (c :: A))) :
    Found (Answer W A) :=
  match i.solve? (c.tys.map some) ask with
  | .ok ⟨σ, ns, hap, hsame, hfinds, hneeds⟩ =>
    if h : c = ⟨i.cls, i.pats.map (·.subst σ)⟩ then
      .ok ⟨c, knotMembers (i.members.map (·.subst (envOf ns))), by
        subst h
        have hr := Resolves.recur hi hap hsame hfinds hneeds .nil
        rw [List.append_nil] at hr
        exact hr⟩
    else .no
  | .no => .no
  | .stuck => .stuck

/-- Whether an instance's types are those of a constraint's that are known. -/
def agrees : List Ty → List (Option Ty) → Bool
  | [], [] => true
  | p :: ps, some t :: q => p == t && agrees ps q
  | _ :: ps, none :: q => agrees ps q
  | _, _ => false

/-- The instances without variables that are for a constraint. -/
def World.ground (W : World) (cls : Nat) (q : List (Option Ty)) : List { i : Inst // i ∈ W.insts } :=
  W.insts.attach.filter fun i => i.1.vars == 0 && i.1.cls == cls && agrees i.1.pats q

/-- The instances with variables that are for a class. -/
def World.generators (W : World) (cls : Nat) : List { i : Inst // i ∈ W.insts } :=
  W.insts.attach.filter fun i => i.1.vars != 0 && i.1.cls == cls

/-- The types of a constraint, if they are all known. -/
def allKnown : List (Option Ty) → Option (List Ty)
  | [] => some []
  | some t :: q => (allKnown q).map (t :: ·)
  | none :: _ => none

mutual
/--
The answer to a constraint of the class `cls` of whose types `q` are known,
given the constraints `A` that are being resolved and so are taken to hold,
if the search ends within `fuel` steps. A constraint with all its types known
that is one of `A` is answered by that; any other with all its types known is
itself taken to hold while what its instance needs is asked for.
-/
def answer? (W : World) : Nat → (A : List Constraint) → Nat → List (Option Ty) →
    Found (Answer W A)
  | 0, _, _, _ => .stuck
  | fuel + 1, A, cls, q =>
    match allKnown q with
    | some tys =>
      (match h : W.offset? A ⟨cls, tys⟩ with
        | some o =>
          .ok ⟨⟨cls, tys⟩, tabulate .var o (W.memberTys ⟨cls, tys⟩).length, by
            have hr := Resolves.assumed h (Resolves.nil (W := W) (A := A))
            rw [List.append_nil] at hr
            exact hr⟩
        | none =>
          match W.ground cls q with
          | [i] => i.1.useRec? i.2 ⟨cls, tys⟩ (answer? W fuel (⟨cls, tys⟩ :: A))
          | [] => firstOf? W fuel A q (some ⟨cls, tys⟩) (W.generators cls)
          | _ => .no)
    | none =>
      match W.ground cls q with
      | [i] => i.1.use? i.2 q (answer? W fuel A)
      | [] => firstOf? W fuel A q none (W.generators cls)
      | _ => .no

/--
The answer by the first of some instances that gives one. `self` is the
constraint, if all its types are known.
-/
def firstOf? (W : World) : Nat → (A : List Constraint) → List (Option Ty) → Option Constraint →
    List { i : Inst // i ∈ W.insts } → Found (Answer W A)
  | 0, _, _, _, _ => .stuck
  | _ + 1, _, _, _, [] => .no
  | fuel + 1, A, q, self, i :: is =>
    match (match self with
      | some c => i.1.useRec? i.2 c (answer? W fuel (c :: A))
      | none => i.1.use? i.2 q (answer? W fuel A)) with
    | .ok a => .ok a
    | .no => firstOf? W fuel A q self is
    | .stuck => .stuck
end

/-- What the constraints resolve to, if the search for each ends within `fuel` steps. -/
def resolve? (W : World) (fuel : Nat) : List Constraint → Found (List Term)
  | [] => .ok []
  | c :: cs =>
    match answer? W fuel [] c.cls (c.tys.map some) with
    | .ok a =>
      if a.c = c then
        (match resolve? W fuel cs with
          | .ok ds => .ok (a.d ++ ds)
          | .no => .no
          | .stuck => .stuck)
      else .no
    | .no => .no
    | .stuck => .stuck

/-- What the search finds is a resolution. -/
theorem resolve?_sound (W : World) (fuel : Nat) : ∀ (cs : List Constraint) (ds : List Term),
    resolve? W fuel cs = .ok ds → Resolves W [] cs ds
  | [], ds, h => by
    unfold resolve? at h
    have hd : [] = ds := Found.ok.inj h
    subst hd
    exact .nil
  | c :: cs, ds, h => by
    unfold resolve? at h
    cases ha : answer? W fuel [] c.cls (c.tys.map some) with
    | no => rw [ha] at h; cases h
    | stuck => rw [ha] at h; cases h
    | ok a =>
      rw [ha] at h
      by_cases hc : a.c = c
      · have h : (match resolve? W fuel cs with
            | .ok ds => Found.ok (a.d ++ ds)
            | .no => .no
            | .stuck => .stuck) = Found.ok ds := by
          have h' := h
          simp only [hc, if_true] at h'
          exact h'
        cases hr : resolve? W fuel cs with
        | no => rw [hr] at h; cases h
        | stuck => rw [hr] at h; cases h
        | ok rest =>
          rw [hr] at h
          have hd : a.d ++ rest = ds := Found.ok.inj h
          subst hd
          exact (hc ▸ a.ok).single (resolve?_sound W fuel cs rest hr)
      · have h' := h
        simp only [hc, if_false] at h'
        cases h'

/--
An expression whose constraints the search resolves, with what it found put
for the names, is a closed term of the expression's type.
-/
theorem resolve?_typed {W : World} (hW : W.Ok) {fuel : Nat} {cs : List Constraint}
    {ds : List Term} {e : Term} {T : Ty} (he : HasType [] (W.evCtx cs) e T)
    (h : resolve? W fuel cs = .ok ds) : HasType [] [] (e.subst (envOf ds)) T :=
  resolve_sound hW he (resolve?_sound W fuel cs ds h)

end HobbesCore
