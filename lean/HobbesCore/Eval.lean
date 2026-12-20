/-
An evaluator for the core calculus that can be run.

`Step` says which steps are valid but is not a program. `step?` is one: it
takes the next step of a term, or returns `none` when the term is a value, is
out of bounds, or is stuck. `step?_sound` proves that every step it takes is
a `Step`, and `run_steps` that running it for any number of steps follows
`Steps`, so by `type_safety` a well-typed term that `run` stops on is a value
or is out of bounds.
-/
import HobbesCore.Semantics

namespace HobbesCore

/-- Whether a term is fully evaluated. -/
def Term.isValue : Term → Bool
  | .lit _ | .lam _ | .fixfn _ | .recNil | .arrNil => true
  | .recCons _ e r => e.isValue && r.isValue
  | .arrCons e a => e.isValue && a.isValue
  | .inj _ e | .roll e | .pack e => e.isValue
  | _ => false

theorem isValue_sound (e : Term) : e.isValue = true → Value e := by
  induction e with
  | lit c => intro _; exact .lit
  | lam b => intro _; exact .lam
  | fixfn b => intro _; exact .fixfn
  | recNil => intro _; exact .recNil
  | arrNil => intro _; exact .arrNil
  | recCons l e r ihe ihr =>
    intro h
    simp only [Term.isValue, Bool.and_eq_true] at h
    exact .recCons (ihe h.1) (ihr h.2)
  | arrCons e a ihe iha =>
    intro h
    simp only [Term.isValue, Bool.and_eq_true] at h
    exact .arrCons (ihe h.1) (iha h.2)
  | inj l e ih => intro h; exact .inj (ih h)
  | roll e ih => intro h; exact .roll (ih h)
  | pack e ih => intro h; exact .pack (ih h)
  | _ => intro h; simp [Term.isValue] at h

/-- The next step of a term, if it has one. -/
def step? : Term → Option Term
  | .var _ | .lit _ | .lam _ | .fixfn _ | .recNil | .arrNil => none
  | .op1 o a =>
    match a with
    | .lit c => (o.eval c).map .lit
    | _ => (step? a).map (.op1 o)
  | .op2 o a b =>
    match a, b with
    | .lit c1, .lit c2 => (o.eval c1 c2).map .lit
    | _, _ =>
      if a.isValue then (step? b).map (.op2 o a) else (step? a).map (fun a' => .op2 o a' b)
  | .ite c t e =>
    match c with
    | .lit (.bool true) => some t
    | .lit (.bool false) => some e
    | _ => (step? c).map (fun c' => .ite c' t e)
  | .app f a =>
    if f.isValue then
      if a.isValue then
        match f with
        | .lam b => some (b.subst0 a)
        | .fixfn b => some (b.subst (instTm2 a (.fixfn b)))
        | _ => none
      else (step? a).map (.app f)
    else (step? f).map (fun f' => .app f' a)
  | .let_ e b =>
    if e.isValue then some (b.subst0 e) else (step? e).map (fun e' => .let_ e' b)
  | .recCons l e r =>
    if e.isValue then (step? r).map (.recCons l e)
    else (step? e).map (fun e' => .recCons l e' r)
  | .proj e l =>
    if e.isValue then
      match e with
      | .recCons l' v r => if l = l' then some v else some (.proj r l)
      | _ => none
    else (step? e).map (fun e' => .proj e' l)
  | .inj l e => (step? e).map (.inj l)
  | .vcase e l b r =>
    if e.isValue then
      match e with
      | .inj l' v => if l' = l then some (b.subst0 v) else some (r.subst0 (.inj l' v))
      | _ => none
    else (step? e).map (fun e' => .vcase e' l b r)
  | .absurd e => (step? e).map .absurd
  | .arrCons e a =>
    if e.isValue then (step? a).map (.arrCons e)
    else (step? e).map (fun e' => .arrCons e' a)
  | .aidx a i =>
    if a.isValue then
      match i with
      | .lit (.long n) =>
        match a with
        | .arrCons v r =>
          if n.toInt = 0 then some v
          else if 0 < n.toInt then some (.aidx r (.lit (.long (n - 1))))
          else none
        | _ => none
      | _ => (step? i).map (.aidx a)
    else (step? a).map (fun a' => .aidx a' i)
  | .alen a =>
    if a.isValue then
      match a with
      | .arrNil => some (.lit (.long 0))
      | .arrCons _ r => some (.op2 (.arith .add .long) (.lit (.long 1)) (.alen r))
      | _ => none
    else (step? a).map .alen
  | .roll e => (step? e).map .roll
  | .unroll e =>
    if e.isValue then
      match e with
      | .roll v => some v
      | _ => none
    else (step? e).map .unroll
  | .pack e => (step? e).map .pack
  | .unpack e b =>
    if e.isValue then
      match e with
      | .pack v => some (b.subst0 v)
      | _ => none
    else (step? e).map (fun e' => .unpack e' b)

theorem map_some {α β : Type} {f : α → β} {x : Option α} {y : β}
    (h : x.map f = some y) : ∃ a, x = some a ∧ y = f a := by
  cases x with
  | none => cases h
  | some a => exact ⟨a, rfl, (Option.some.inj h).symm⟩

/-- **The evaluator is sound.** Every step it takes is a step of the calculus. -/
theorem step?_sound (e : Term) : ∀ (e' : Term), step? e = some e' → Step e e' := by
  induction e with
  | var x => intro e' h; simp [step?] at h
  | lit c => intro e' h; simp [step?] at h
  | lam b => intro e' h; simp [step?] at h
  | fixfn b => intro e' h; simp [step?] at h
  | recNil => intro e' h; simp [step?] at h
  | arrNil => intro e' h; simp [step?] at h
  | op1 o a ih =>
    intro e' h
    simp only [step?] at h
    split at h
    · obtain ⟨c', hc, rfl⟩ := map_some h
      exact .op1Eval hc
    · obtain ⟨a', ha, rfl⟩ := map_some h
      exact .op1 (ih _ ha)
  | op2 o a b iha ihb =>
    intro e' h
    simp only [step?] at h
    split at h
    · obtain ⟨c', hc, rfl⟩ := map_some h
      exact .op2Eval hc
    · split at h
      · next hv =>
        obtain ⟨b', hb, rfl⟩ := map_some h
        exact .op2R (isValue_sound _ hv) (ihb _ hb)
      · obtain ⟨a', ha, rfl⟩ := map_some h
        exact .op2L (iha _ ha)
  | ite c t e ihc _ _ =>
    intro e' h
    simp only [step?] at h
    split at h
    · cases h; exact .iteTrue
    · cases h; exact .iteFalse
    · obtain ⟨c', hc, rfl⟩ := map_some h
      exact .ite (ihc _ hc)
  | app f a ihf iha =>
    intro e' h
    simp only [step?] at h
    split at h
    · next hvf =>
      split at h
      · next hva =>
        split at h
        · cases h; exact .beta (isValue_sound _ hva)
        · cases h; exact .betaFix (isValue_sound _ hva)
        · cases h
      · obtain ⟨a', ha, rfl⟩ := map_some h
        exact .appR (isValue_sound _ hvf) (iha _ ha)
    · obtain ⟨f', hf, rfl⟩ := map_some h
      exact .appL (ihf _ hf)
  | let_ e b ihe _ =>
    intro e' h
    simp only [step?] at h
    split at h
    · next hv => cases h; exact .letV (isValue_sound _ hv)
    · obtain ⟨x, hx, rfl⟩ := map_some h
      exact .let_ (ihe _ hx)
  | recCons l e r ihe ihr =>
    intro e' h
    simp only [step?] at h
    split at h
    · next hv =>
      obtain ⟨x, hx, rfl⟩ := map_some h
      exact .recConsR (isValue_sound _ hv) (ihr _ hx)
    · obtain ⟨x, hx, rfl⟩ := map_some h
      exact .recConsL (ihe _ hx)
  | proj e l ihe =>
    intro e' h
    simp only [step?] at h
    split at h
    · next hv =>
      split at h
      · have hval := isValue_sound _ hv
        cases hval with
        | recCons hv1 hv2 =>
          split at h
          · next hl => cases h; subst hl; exact .projHere hv1 hv2
          · next hl => cases h; exact .projThere hl hv1 hv2
      · cases h
    · obtain ⟨x, hx, rfl⟩ := map_some h
      exact .proj (ihe _ hx)
  | inj l e ih =>
    intro e' h
    simp only [step?] at h
    obtain ⟨x, hx, rfl⟩ := map_some h
    exact .inj (ih _ hx)
  | vcase e l b r ihe _ _ =>
    intro e' h
    simp only [step?] at h
    split at h
    · next hv =>
      split at h
      · have hval := isValue_sound _ hv
        cases hval with
        | inj hv1 =>
          split at h
          · next hl => cases h; subst hl; exact .caseHere hv1
          · next hl => cases h; exact .caseThere hl hv1
      · cases h
    · obtain ⟨x, hx, rfl⟩ := map_some h
      exact .vcase (ihe _ hx)
  | absurd e ih =>
    intro e' h
    simp only [step?] at h
    obtain ⟨x, hx, rfl⟩ := map_some h
    exact .absurd (ih _ hx)
  | arrCons e a ihe iha =>
    intro e' h
    simp only [step?] at h
    split at h
    · next hv =>
      obtain ⟨x, hx, rfl⟩ := map_some h
      exact .arrConsR (isValue_sound _ hv) (iha _ hx)
    · obtain ⟨x, hx, rfl⟩ := map_some h
      exact .arrConsL (ihe _ hx)
  | aidx a i iha ihi =>
    intro e' h
    simp only [step?] at h
    split at h
    · next hv =>
      split at h
      · split at h
        · have hval := isValue_sound _ hv
          cases hval with
          | arrCons hv1 hv2 =>
            split at h
            · next h0 => cases h; exact .idxHere h0 hv1 hv2
            · split at h
              · next hpos => cases h; exact .idxThere hpos hv1 hv2
              · cases h
        · cases h
      · obtain ⟨x, hx, rfl⟩ := map_some h
        exact .aidxR (isValue_sound _ hv) (ihi _ hx)
    · obtain ⟨x, hx, rfl⟩ := map_some h
      exact .aidxL (iha _ hx)
  | roll e ih =>
    intro e' h
    simp only [step?] at h
    obtain ⟨x, hx, rfl⟩ := map_some h
    exact .roll (ih _ hx)
  | alen a ih =>
    intro e' h
    simp only [step?] at h
    split at h
    · next hv =>
      split at h
      · cases h; exact .lenNil
      · have hval := isValue_sound _ hv
        cases hval with
        | arrCons hv1 hv2 => cases h; exact .lenCons hv1 hv2
      · cases h
    · obtain ⟨x, hx, rfl⟩ := map_some h
      exact .alen (ih _ hx)
  | unroll e ih =>
    intro e' h
    simp only [step?] at h
    split at h
    · next hv =>
      split at h
      · have hval := isValue_sound _ hv
        cases hval with
        | roll hv1 => cases h; exact .unrollRoll hv1
      · cases h
    · obtain ⟨x, hx, rfl⟩ := map_some h
      exact .unroll (ih _ hx)
  | pack e ih =>
    intro e' h
    simp only [step?] at h
    obtain ⟨x, hx, rfl⟩ := map_some h
    exact .pack (ih _ hx)
  | unpack e b ihe _ =>
    intro e' h
    simp only [step?] at h
    split at h
    · next hv =>
      split at h
      · have hval := isValue_sound _ hv
        cases hval with
        | pack hv1 => cases h; exact .unpackPack hv1
      · cases h
    · obtain ⟨x, hx, rfl⟩ := map_some h
      exact .unpack (ihe _ hx)

/-- Take up to `n` steps. -/
def run : Nat → Term → Term
  | 0, e => e
  | n + 1, e =>
    match step? e with
    | some e' => run n e'
    | none => e

/-- Running a term follows the steps of the calculus. -/
theorem run_steps : ∀ (n : Nat) (e : Term), Steps e (run n e)
  | 0, _ => .refl
  | n + 1, e => by
    simp only [run]
    split
    · next e' h => exact .step (step?_sound e e' h) (run_steps n e')
    · exact .refl

end HobbesCore
