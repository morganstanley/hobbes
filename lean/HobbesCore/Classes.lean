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

Here an overloaded name is a term variable. An expression with constraints
`cs` is a term typed in the context `evCtx W cs`, which has one variable for
each member of each constraint, at the member's type; `Resolves W cs ds`
finds the definitions `ds` for those variables; and resolving the expression
is substituting them. `resolve_sound` says the result is a term the core rules
accept at the same type.
-/
import HobbesCore.Soundness

namespace HobbesCore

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
  members : List Term

/-- The classes and instances that are in scope. -/
structure World where
  classes : List Class
  insts : List Inst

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

/-- Each term of a list has the type at its place in a context. -/
inductive AllTyped : List Term → Ctx → Prop
  | nil : AllTyped [] []
  | cons {d : Term} {ds : List Term} {T : Ty} {Ts : Ctx} :
      HasType [] [] d T → AllTyped ds Ts → AllTyped (d :: ds) (T :: Ts)

/-- The same, for terms that use the names of some constraints. -/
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

/--
Resolving a list of constraints. Each is matched by an instance at some
types `σ` for the instance's variables, at which the types the instance wants
apart differ and the ones it wants the same are; the constraints the instance needs
are resolved at those types; and the instance's members, with the names they
use replaced by what those resolved to, are the definitions of the
constraint's names.
-/
inductive Resolves (W : World) : List Constraint → List Term → Prop
  | nil : Resolves W [] []
  | cons {i : Inst} {σ : Nat → Ty} {ns : List Term} {cs : List Constraint} {ds : List Term} :
      i ∈ W.insts →
      (∀ p, p ∈ i.apart → p.1.subst σ ≠ p.2.subst σ) →
      (∀ p, p ∈ i.same → p.1.subst σ = p.2.subst σ) →
      Resolves W (i.needs.map (·.subst σ)) ns →
      Resolves W cs ds →
      Resolves W (⟨i.cls, i.pats.map (·.subst σ)⟩ :: cs)
        (i.members.map (·.subst (envOf ns)) ++ ds)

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

theorem AllTyped.append {ds es : List Term} {Ts Us : Ctx} (h1 : AllTyped ds Ts)
    (h2 : AllTyped es Us) : AllTyped (ds ++ es) (Ts ++ Us) := by
  induction h1 with
  | nil => exact h2
  | cons hd _ ih => exact .cons hd ih

/-- The terms of a typed list, looked up by position, have the types at their positions. -/
theorem AllTyped.env {ds : List Term} {Ts : Ctx} (h : AllTyped ds Ts) :
    ∀ x A, lookup Ts x = some A → HasType [] [] (envOf ds x) A := by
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

/-- Members that use some names, with definitions put for the names, are closed and typed. -/
theorem AllTypedIn.close {Γ : Ctx} {ms : List Term} {Ts : Ctx} (h : AllTypedIn Γ ms Ts)
    (σ : Nat → Ty) {ns : List Term} (hns : AllTyped ns (substCtx σ Γ)) :
    AllTyped (ms.map (·.subst (envOf ns))) (substCtx σ Ts) := by
  induction h with
  | nil => exact .nil
  | cons hd _ ih => exact .cons ((hd.tsubst σ).subst (envOf ns) hns.env) ih

/--
What a list of constraints resolves to has the types of the constraints'
members, when every instance is well formed.
-/
theorem Resolves.typed {W : World} (hW : W.Ok) {cs : List Constraint} {ds : List Term}
    (h : Resolves W cs ds) : AllTyped ds (W.evCtx cs) := by
  induction h with
  | nil => exact .nil
  | @cons i σ ns cs ds hi _ _ _ _ ihn ihc =>
    have hn : AllTyped ns (substCtx σ (W.evCtx i.needs)) := by
      rw [W.evCtx_subst σ i.needs]; exact ihn
    have hm := (hW i hi).close σ hn
    rw [W.memberTys_subst ⟨i.cls, i.pats⟩ σ] at hm
    exact hm.append ihc

/--
Resolving the constraints of an expression gives a term the core rules accept:
an expression typed with the names of its constraints, with what the
constraints resolve to put for the names, is a closed term of the same type.
-/
theorem resolve_sound {W : World} (hW : W.Ok) {cs : List Constraint} {ds : List Term}
    {e : Term} {T : Ty} (he : HasType [] (W.evCtx cs) e T) (h : Resolves W cs ds) :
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

/--
Go through them until nothing more is bound, `n` times at most, so that what
one pair binds reaches the others.
-/
def sameSteps? (same : List (Ty × Ty)) : Nat → List (Option Ty) → Option (List (Option Ty))
  | 0, bs => some bs
  | n + 1, bs => (sameStep? same bs).bind fun bs' =>
    if bs' = bs then some bs else sameSteps? same n bs'

/-- What a search found: an answer, that there is none, or neither before its fuel ran out. -/
inductive Found (α : Type) where
  | ok (a : α)
  | no
  | stuck

/-- A constraint, what it resolves to, and that it does. -/
structure Answer (W : World) where
  c : Constraint
  d : List Term
  ok : Resolves W [c] d

/-- A resolution of one constraint goes in front of a resolution of others. -/
theorem Resolves.single {W : World} {c : Constraint} {d : List Term} (h : Resolves W [c] d)
    {cs : List Constraint} {ds : List Term} (hcs : Resolves W cs ds) :
    Resolves W (c :: cs) (d ++ ds) := by
  cases h with
  | cons hi hap hsame hn hrest =>
    cases hrest
    rw [List.append_nil]
    exact .cons hi hap hsame hn hcs

/-- What a list of answers resolves to, one after another. -/
def Answer.terms {W : World} : List (Answer W) → List Term
  | [] => []
  | a :: as => a.d ++ Answer.terms as

theorem Answer.all {W : World} : ∀ (as : List (Answer W)),
    Resolves W (as.map (·.c)) (Answer.terms as)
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
def needsStep {W : World} (deps : Nat → List (List Nat × Nat))
    (ask : Nat → List (Option Ty) → Found (Answer W)) :
    List Constraint → List (Option (Answer W)) → List (Option Ty) →
      Found (List (Option (Answer W)) × List (Option Ty))
  | n :: ns, none :: got, bs =>
    let q := n.tys.map (·.known? bs)
    let later := fun (a : Option (Answer W)) (bs : List (Option Ty)) =>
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
def solve {W : World} (i : Inst) (ask : Nat → List (Option Ty) → Found (Answer W)) :
    Nat → List (Option (Answer W)) → List (Option Ty) →
      Found (List (Option (Answer W)) × List (Option Ty))
  | 0, got, bs => .ok (got, bs)
  | rounds + 1, got, bs =>
    match sameSteps? i.same (i.same.length + 1) bs with
    | none => .no
    | some bs1 =>
      match needsStep W.deps ask i.needs got bs1 with
      | .ok (got', bs') =>
        if got'.all (·.isSome) then
          (match sameSteps? i.same (i.same.length + 1) bs' with
            | some bs'' => .ok (got', bs'')
            | none => .no)
        else if (got'.filter (·.isSome)).length = (got.filter (·.isSome)).length ∧ bs' = bs then
          .ok (got', bs')
        else solve i ask rounds got' bs'
      | .no => .no
      | .stuck => .stuck

/--
What a constraint resolves to by one instance, and its types, given those of
its types that are known and how to ask for the constraints the instance
needs. The types found for the instance's variables are used only if, at
them, the answers are for the constraints the instance needs, the types it
wants apart differ and the ones it wants the same are; and, as the compiler
has it, only if they leave no variable in the instance's pattern or in the
types it wants apart.
-/
def Inst.use? {W : World} (i : Inst) (hi : i ∈ W.insts) (q : List (Option Ty))
    (ask : Nat → List (Option Ty) → Found (Answer W)) : Found (Answer W) :=
  match matchKnown? i.pats q (List.replicate i.vars none) with
  | none => .no
  | some bs0 =>
    match solve i ask (i.needs.length + 1) (i.needs.map fun _ => none) bs0 with
    | .ok (got, bs) =>
      let σ := params (filled bs (.prim .unit))
      let as := got.filterMap id
      if h : as.map (·.c) = i.needs.map (·.subst σ) ∧
          (∀ p, p ∈ i.apart → p.1.subst σ ≠ p.2.subst σ) ∧
          (∀ p, p ∈ i.same → p.1.subst σ = p.2.subst σ) then
        if i.pats.all (fun p => (p.known? bs).isSome) &&
            i.apart.all (fun p => (p.1.known? bs).isSome && (p.2.known? bs).isSome) then
          .ok ⟨⟨i.cls, i.pats.map (·.subst σ)⟩, i.members.map (·.subst (envOf (Answer.terms as))), by
            have hr := Resolves.cons hi h.2.1 h.2.2 (h.1 ▸ Answer.all as) .nil
            rw [List.append_nil] at hr
            exact hr⟩
        else .no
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

mutual
/--
The answer to a constraint of the class `cls` of whose types `q` are known,
if the search ends within `fuel` steps.
-/
def answer? (W : World) : Nat → Nat → List (Option Ty) → Found (Answer W)
  | 0, _, _ => .stuck
  | fuel + 1, cls, q =>
    match W.ground cls q with
    | [i] => i.1.use? i.2 q (answer? W fuel)
    | [] => firstOf? W fuel q (W.generators cls)
    | _ => .no

/-- The answer by the first of some instances that gives one. -/
def firstOf? (W : World) : Nat → List (Option Ty) → List { i : Inst // i ∈ W.insts } →
    Found (Answer W)
  | 0, _, _ => .stuck
  | _ + 1, _, [] => .no
  | fuel + 1, q, i :: is =>
    match i.1.use? i.2 q (answer? W fuel) with
    | .ok a => .ok a
    | .no => firstOf? W fuel q is
    | .stuck => .stuck
end

/-- What the constraints resolve to, if the search for each ends within `fuel` steps. -/
def resolve? (W : World) (fuel : Nat) : List Constraint → Found (List Term)
  | [] => .ok []
  | c :: cs =>
    match answer? W fuel c.cls (c.tys.map some) with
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
    resolve? W fuel cs = .ok ds → Resolves W cs ds
  | [], ds, h => by
    unfold resolve? at h
    have hd : [] = ds := Found.ok.inj h
    subst hd
    exact .nil
  | c :: cs, ds, h => by
    unfold resolve? at h
    cases ha : answer? W fuel c.cls (c.tys.map some) with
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
