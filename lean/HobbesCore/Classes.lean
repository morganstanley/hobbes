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
  finds the variables of the second of a pair by matching it against the first.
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

/--
Bind the variables of the second of each pair by matching it against the
first, at what is bound so far.
-/
def matchSame? : List (Ty × Ty) → List (Option Ty) → Option (List (Option Ty))
  | [], bs => some bs
  | (known, pat) :: ps, bs =>
    (pat.match? (known.subst (params (bs.map (·.getD (.prim .unit))))) bs).bind (matchSame? ps)

/--
The types for an instance's variables at which its pattern is a constraint's
types, the types it wants apart differ and the ones it wants the same are,
if the instance is for the constraint's class and there are any.
-/
def Inst.at? (i : Inst) (c : Constraint) : Option (List Ty) :=
  if i.cls = c.cls then
    ((matchAll? i.pats c.tys (List.replicate i.vars none)).bind (matchSame? i.same)).bind fun bs =>
      let σ := bs.map (·.getD (.prim .unit))
      if i.pats.map (·.subst (params σ)) = c.tys ∧
          i.apart.all (fun p => p.1.subst (params σ) != p.2.subst (params σ)) ∧
          i.same.all (fun p => p.1.subst (params σ) == p.2.subst (params σ)) then some σ
      else none
  else none

/-- What a search found: an answer, that there is none, or neither before its fuel ran out. -/
inductive Found (α : Type) where
  | ok (a : α)
  | no
  | stuck
  deriving Repr

/--
What a constraint resolves to by one instance, given how to resolve the
constraints that the instance needs.
-/
def Inst.use? (i : Inst) (c : Constraint) (needs : List Constraint → Found (List Term)) :
    Found (List Term) :=
  match i.at? c with
  | none => .no
  | some σ =>
    match needs (i.needs.map (·.subst (params σ))) with
    | .ok ns => .ok (i.members.map (·.subst (envOf ns)))
    | .no => .no
    | .stuck => .stuck

/-- The instances without variables that are for a constraint. -/
def World.ground (W : World) (c : Constraint) : List Inst :=
  W.insts.filter fun i => i.vars = 0 && (i.at? c).isSome

/-- The instances with variables. -/
def World.generators (W : World) : List Inst :=
  W.insts.filter fun i => i.vars != 0

mutual
/-- What the constraints resolve to, if the search ends within `fuel` steps. -/
def resolve? (W : World) : Nat → List Constraint → Found (List Term)
  | 0, _ => .stuck
  | _ + 1, [] => .ok []
  | fuel + 1, c :: cs =>
    match (match W.ground c with
      | [i] => i.use? c (resolve? W fuel)
      | [] => firstOf? W fuel c W.generators
      | _ => .no) with
    | .ok d =>
      (match resolve? W fuel cs with
        | .ok ds => .ok (d ++ ds)
        | .no => .no
        | .stuck => .stuck)
    | .no => .no
    | .stuck => .stuck

/-- What a constraint resolves to by the first of some instances that it resolves by. -/
def firstOf? (W : World) : Nat → Constraint → List Inst → Found (List Term)
  | 0, _, _ => .stuck
  | _ + 1, _, [] => .no
  | fuel + 1, c, i :: is =>
    match i.use? c (resolve? W fuel) with
    | .ok d => .ok d
    | .no => firstOf? W fuel c is
    | .stuck => .stuck
end

theorem Inst.at?_some {i : Inst} {c : Constraint} {σ : List Ty} (h : i.at? c = some σ) :
    c = ⟨i.cls, i.pats.map (·.subst (params σ))⟩ ∧
      (∀ p, p ∈ i.apart → p.1.subst (params σ) ≠ p.2.subst (params σ)) ∧
      (∀ p, p ∈ i.same → p.1.subst (params σ) = p.2.subst (params σ)) := by
  unfold Inst.at? at h
  by_cases hc : i.cls = c.cls
  · rw [if_pos hc] at h
    cases hm : (matchAll? i.pats c.tys (List.replicate i.vars none)).bind (matchSame? i.same) with
    | none => rw [hm] at h; cases h
    | some bs =>
      rw [hm] at h
      have h' : (if i.pats.map (·.subst (params (bs.map (·.getD (.prim .unit))))) = c.tys ∧
            i.apart.all (fun p => p.1.subst (params (bs.map (·.getD (.prim .unit)))) !=
              p.2.subst (params (bs.map (·.getD (.prim .unit))))) = true ∧
            i.same.all (fun p => p.1.subst (params (bs.map (·.getD (.prim .unit)))) ==
              p.2.subst (params (bs.map (·.getD (.prim .unit))))) = true
          then some (bs.map (·.getD (.prim .unit))) else none) = some σ := h
      by_cases hp : i.pats.map (·.subst (params (bs.map (·.getD (.prim .unit))))) = c.tys ∧
            i.apart.all (fun p => p.1.subst (params (bs.map (·.getD (.prim .unit)))) !=
              p.2.subst (params (bs.map (·.getD (.prim .unit))))) = true ∧
            i.same.all (fun p => p.1.subst (params (bs.map (·.getD (.prim .unit)))) ==
              p.2.subst (params (bs.map (·.getD (.prim .unit))))) = true
      · rw [if_pos hp] at h'
        have hσ := Option.some.inj h'
        subst hσ
        refine ⟨?_, ?_, ?_⟩
        · cases c with
          | mk cls tys =>
            have hc' : i.cls = cls := hc
            have hp' : i.pats.map (·.subst (params (bs.map (·.getD (.prim .unit))))) = tys := hp.1
            rw [hc', hp']
        · intro p hpm heq
          have hne := List.all_eq_true.mp hp.2.1 p hpm
          rw [heq] at hne
          simp at hne
        · intro p hpm
          have heq := List.all_eq_true.mp hp.2.2 p hpm
          exact eq_of_beq heq
      · rw [if_neg hp] at h'; cases h'
  · rw [if_neg hc] at h; cases h

/-- Using an instance is a step of `Resolves`, when what it needs was resolved soundly. -/
theorem Inst.use?_sound {W : World} {i : Inst} {c : Constraint}
    {needs : List Constraint → Found (List Term)} {d : List Term}
    (hn : ∀ cs ns, needs cs = .ok ns → Resolves W cs ns) (hi : i ∈ W.insts)
    (h : i.use? c needs = .ok d) {cs : List Constraint} {ds : List Term}
    (hcs : Resolves W cs ds) : Resolves W (c :: cs) (d ++ ds) := by
  unfold Inst.use? at h
  cases ha : i.at? c with
  | none => rw [ha] at h; cases h
  | some σ =>
    rw [ha] at h
    have h : (match needs (i.needs.map (·.subst (params σ))) with
      | .ok ns => Found.ok (i.members.map (·.subst (envOf ns)))
      | .no => .no
      | .stuck => .stuck) = Found.ok d := h
    cases hns : needs (i.needs.map (·.subst (params σ))) with
    | no => rw [hns] at h; cases h
    | stuck => rw [hns] at h; cases h
    | ok ns =>
      rw [hns] at h
      have hd : i.members.map (·.subst (envOf ns)) = d := Found.ok.inj h
      subst hd
      rw [(Inst.at?_some ha).1]
      exact .cons hi (Inst.at?_some ha).2.1 (Inst.at?_some ha).2.2 (hn _ _ hns) hcs

/-- What the search finds is a resolution. -/
theorem resolve?_sound (W : World) : ∀ (fuel : Nat),
    (∀ cs ds, resolve? W fuel cs = .ok ds → Resolves W cs ds) ∧
    (∀ c is d, firstOf? W fuel c is = .ok d → (∀ i, i ∈ is → i ∈ W.insts) →
      ∀ {cs ds}, Resolves W cs ds → Resolves W (c :: cs) (d ++ ds))
  | 0 => by
    refine ⟨?_, ?_⟩
    · intro cs ds h; unfold resolve? at h; cases h
    · intro c is d h; unfold firstOf? at h; cases h
  | fuel + 1 => by
    have ih := resolve?_sound W fuel
    refine ⟨?_, ?_⟩
    · intro cs ds h
      cases cs with
      | nil =>
        unfold resolve? at h
        have hd : [] = ds := Found.ok.inj h
        subst hd
        exact .nil
      | cons c cs =>
        unfold resolve? at h
        cases hm : (match W.ground c with
            | [i] => i.use? c (resolve? W fuel)
            | [] => firstOf? W fuel c W.generators
            | _ => Found.no) with
        | no => rw [hm] at h; cases h
        | stuck => rw [hm] at h; cases h
        | ok d =>
          rw [hm] at h
          cases hr : resolve? W fuel cs with
          | no => rw [hr] at h; cases h
          | stuck => rw [hr] at h; cases h
          | ok rest =>
            rw [hr] at h
            have hd : d ++ rest = ds := Found.ok.inj h
            subst hd
            have hrest := ih.1 _ _ hr
            cases hg : W.ground c with
            | nil =>
              rw [hg] at hm
              exact ih.2 c _ d hm (fun i hi => (List.mem_filter.mp hi).1) hrest
            | cons i is =>
              cases is with
              | nil =>
                rw [hg] at hm
                have hi : i ∈ W.ground c := by rw [hg]; exact List.mem_cons_self
                exact Inst.use?_sound ih.1 (List.mem_filter.mp hi).1 hm hrest
              | cons j js => rw [hg] at hm; cases hm
    · intro c is d h his cs ds hcs
      cases is with
      | nil => unfold firstOf? at h; cases h
      | cons i is =>
        unfold firstOf? at h
        cases hu : i.use? c (resolve? W fuel) with
        | ok d' =>
          rw [hu] at h
          have hd : d' = d := Found.ok.inj h
          subst hd
          exact Inst.use?_sound ih.1 (his i List.mem_cons_self) hu hcs
        | no =>
          rw [hu] at h
          exact ih.2 c is d h (fun j hj => his j (List.mem_cons_of_mem i hj)) hcs
        | stuck => rw [hu] at h; cases h

/--
An expression whose constraints the search resolves, with what it found put
for the names, is a closed term of the expression's type.
-/
theorem resolve?_typed {W : World} (hW : W.Ok) {fuel : Nat} {cs : List Constraint}
    {ds : List Term} {e : Term} {T : Ty} (he : HasType [] (W.evCtx cs) e T)
    (h : resolve? W fuel cs = .ok ds) : HasType [] [] (e.subst (envOf ds)) T :=
  resolve_sound hW he ((resolve?_sound W fuel).1 cs ds h)

end HobbesCore
