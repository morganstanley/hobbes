/-
An evaluator for the core calculus that can be run.

`Step` says which steps are valid but is not a program. `step?` is one: it
takes the next step of a term against a store, or returns `none` when the
term is a value, is at a `Fault`, or is stuck. `step?_sound` proves that
every step it takes is a `Step`, and `run_steps` that running it for any
number of steps follows `Steps`, so by `type_safety` a well-typed term that
`run` stops on is a value or is at a `Fault`.
-/
import HobbesCore.Semantics

namespace HobbesCore

/-- Whether a term is fully evaluated. -/
def Term.isValue : Term → Bool
  | .lit _ | .lam _ | .fixfn _ | .recNil | .loc _ => true
  | .recCons _ e r => e.isValue && r.isValue
  | .inj _ e | .roll e | .pack e => e.isValue
  | _ => false

theorem isValue_sound (e : Term) : e.isValue = true → Value e := by
  induction e with
  | lit c => intro _; exact .lit
  | lam b => intro _; exact .lam
  | fixfn b => intro _; exact .fixfn
  | recNil => intro _; exact .recNil
  | loc l => intro _; exact .loc
  | recCons l e r ihe ihr =>
    intro h
    simp only [Term.isValue, Bool.and_eq_true] at h
    exact .recCons (ihe h.1) (ihr h.2)
  | inj l e ih => intro h; exact .inj (ih h)
  | roll e ih => intro h; exact .roll (ih h)
  | pack e ih => intro h; exact .pack (ih h)
  | _ => intro h; simp [Term.isValue] at h

/-- Take a step inside a term: the store is the inner step's, the term is rebuilt. -/
def inside (f : Term → Term) : Option (Store × Term) → Option (Store × Term)
  | some (μ, e) => some (μ, f e)
  | none => none

theorem inside_some {f : Term → Term} {x : Option (Store × Term)} {y : Store × Term}
    (h : inside f x = some y) : ∃ a, x = some a ∧ y = (a.1, f a.2) := by
  cases x with
  | none => cases h
  | some a => exact ⟨a, rfl, (Option.some.inj h).symm⟩

/-- The next step of a term with the store `μ`, if it has one, and the store it leaves. -/
def step? (μ : Store) : Term → Option (Store × Term)
  | .var _ | .lit _ | .lam _ | .fixfn _ | .recNil | .loc _ => none
  | .arrNil => some (μ ++ [[]], .loc μ.length)
  | .op1 o a =>
    match a with
    | .lit c => (o.eval c).map (fun c' => (μ, Term.lit c'))
    | _ => inside (.op1 o) (step? μ a)
  | .op2 o a b =>
    match a, b with
    | .lit c1, .lit c2 => (o.eval c1 c2).map (fun c' => (μ, Term.lit c'))
    | _, _ =>
      if a.isValue then inside (.op2 o a) (step? μ b) else inside (fun a' => .op2 o a' b) (step? μ a)
  | .ite c t e =>
    match c with
    | .lit (.bool true) => some (μ, t)
    | .lit (.bool false) => some (μ, e)
    | _ => inside (fun c' => .ite c' t e) (step? μ c)
  | .app f a =>
    if f.isValue then
      if a.isValue then
        match f with
        | .lam b => some (μ, (b.subst0 a))
        | .fixfn b => some (μ, (b.subst (instTm2 a (.fixfn b))))
        | _ => none
      else inside (.app f) (step? μ a)
    else inside (fun f' => .app f' a) (step? μ f)
  | .let_ e b =>
    if e.isValue then some (μ, (b.subst0 e)) else inside (fun e' => .let_ e' b) (step? μ e)
  | .recCons l e r =>
    if e.isValue then inside (.recCons l e) (step? μ r)
    else inside (fun e' => .recCons l e' r) (step? μ e)
  | .proj e l =>
    if e.isValue then
      match e with
      | .recCons l' v r => if l = l' then some (μ, v) else some (μ, (.proj r l))
      | _ => none
    else inside (fun e' => .proj e' l) (step? μ e)
  | .inj l e => inside (.inj l) (step? μ e)
  | .vcase e l b r =>
    if e.isValue then
      match e with
      | .inj l' v => if l' = l then some (μ, (b.subst0 v)) else some (μ, (r.subst0 (.inj l' v)))
      | _ => none
    else inside (fun e' => .vcase e' l b r) (step? μ e)
  | .absurd e => inside .absurd (step? μ e)
  | .arrCons e a =>
    if e.isValue then
      if a.isValue then
        match a with
        | .loc l =>
          match nth? μ l with
          | some cs => some (μ ++ [some e :: cs], .loc μ.length)
          | none => none
        | _ => none
      else inside (.arrCons e) (step? μ a)
    else inside (fun e' => .arrCons e' a) (step? μ e)
  | .aidx k a i =>
    if a.isValue then
      match i with
      | .lit (.long n) =>
        match a with
        | .loc l =>
          match nth? μ l with
          | some cs =>
            if 0 ≤ n.toInt then
              match nth? cs n.toInt.toNat with
              | some (some v) => some (μ, v)
              | _ => none
            else none
          | none => none
        | _ => none
      | _ => inside (.aidx k a) (step? μ i)
    else inside (fun a' => .aidx k a' i) (step? μ a)
  | .alen a =>
    if a.isValue then
      match a with
      | .loc l =>
        match nth? μ l with
        | some cs => some (μ, .lit (.long (Int64.ofNat cs.length)))
        | none => none
      | _ => none
    else inside .alen (step? μ a)
  | .anew n =>
    match n with
    | .lit (.long k) =>
      if 0 ≤ k.toInt then some (μ ++ [List.replicate k.toInt.toNat none], .loc μ.length)
      else none
    | _ => inside .anew (step? μ n)
  | .aset k a i v =>
    if a.isValue then
      if i.isValue then
        if v.isValue then
          match a, i with
          | .loc l, .lit (.long n) =>
            match nth? μ l with
            | some cs =>
              if 0 ≤ n.toInt ∧ n.toInt.toNat < cs.length then
                some (setNth μ l (setNth cs n.toInt.toNat (some v)), .lit .unit)
              else none
            | none => none
          | _, _ => none
        else inside (.aset k a i) (step? μ v)
      else inside (fun i' => .aset k a i' v) (step? μ i)
    else inside (fun a' => .aset k a' i v) (step? μ a)
  | .roll e => inside .roll (step? μ e)
  | .unroll e =>
    if e.isValue then
      match e with
      | .roll v => some (μ, v)
      | _ => none
    else inside .unroll (step? μ e)
  | .pack e => inside .pack (step? μ e)
  | .unpack e b =>
    if e.isValue then
      match e with
      | .pack v => some (μ, (b.subst0 v))
      | _ => none
    else inside (fun e' => .unpack e' b) (step? μ e)

theorem map_some {α β : Type} {f : α → β} {x : Option α} {y : β}
    (h : x.map f = some y) : ∃ a, x = some a ∧ y = f a := by
  cases x with
  | none => cases h
  | some a => exact ⟨a, rfl, (Option.some.inj h).symm⟩

/-- **The evaluator is sound.** Every step it takes is a step of the calculus. -/
theorem step?_sound (e : Term) :
    ∀ (μ : Store) (r : Store × Term), step? μ e = some r → Step μ e r.1 r.2 := by
  induction e with
  | var x => intro μ r h; simp [step?] at h
  | lit c => intro μ r h; simp [step?] at h
  | lam b => intro μ r h; simp [step?] at h
  | fixfn b => intro μ r h; simp [step?] at h
  | recNil => intro μ r h; simp [step?] at h
  | arrNil => intro μ r h; simp only [step?] at h; cases h; exact .mkNil
  | loc l => intro μ r h; simp [step?] at h
  | op1 o a ih =>
    intro μ r h
    simp only [step?] at h
    split at h
    · obtain ⟨c', hc, rfl⟩ := map_some h
      exact .op1Eval hc
    · obtain ⟨a', ha, rfl⟩ := inside_some h
      exact .op1 (ih _ _ ha)
  | op2 o a b iha ihb =>
    intro μ r h
    simp only [step?] at h
    split at h
    · obtain ⟨c', hc, rfl⟩ := map_some h
      exact .op2Eval hc
    · split at h
      · next hv =>
        obtain ⟨b', hb, rfl⟩ := inside_some h
        exact .op2R (isValue_sound _ hv) (ihb _ _ hb)
      · obtain ⟨a', ha, rfl⟩ := inside_some h
        exact .op2L (iha _ _ ha)
  | ite c t e ihc _ _ =>
    intro μ r h
    simp only [step?] at h
    split at h
    · cases h; exact .iteTrue
    · cases h; exact .iteFalse
    · obtain ⟨c', hc, rfl⟩ := inside_some h
      exact .ite (ihc _ _ hc)
  | app f a ihf iha =>
    intro μ r h
    simp only [step?] at h
    split at h
    · next hvf =>
      split at h
      · next hva =>
        split at h
        · cases h; exact .beta (isValue_sound _ hva)
        · cases h; exact .betaFix (isValue_sound _ hva)
        · cases h
      · obtain ⟨a', ha, rfl⟩ := inside_some h
        exact .appR (isValue_sound _ hvf) (iha _ _ ha)
    · obtain ⟨f', hf, rfl⟩ := inside_some h
      exact .appL (ihf _ _ hf)
  | let_ e b ihe _ =>
    intro μ r h
    simp only [step?] at h
    split at h
    · next hv => cases h; exact .letV (isValue_sound _ hv)
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .let_ (ihe _ _ hx)
  | recCons l e r ihe ihr =>
    intro μ r h
    simp only [step?] at h
    split at h
    · next hv =>
      obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .recConsR (isValue_sound _ hv) (ihr _ _ hx)
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .recConsL (ihe _ _ hx)
  | proj e l ihe =>
    intro μ r h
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
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .proj (ihe _ _ hx)
  | inj l e ih =>
    intro μ r h
    simp only [step?] at h
    obtain ⟨x, hx, rfl⟩ := inside_some h
    exact .inj (ih _ _ hx)
  | vcase e l b r ihe _ _ =>
    intro μ r h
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
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .vcase (ihe _ _ hx)
  | absurd e ih =>
    intro μ r h
    simp only [step?] at h
    obtain ⟨x, hx, rfl⟩ := inside_some h
    exact .absurd (ih _ _ hx)
  | arrCons e a ihe iha =>
    intro μ r h
    simp only [step?] at h
    split at h
    · next hve =>
      split at h
      · split at h
        · split at h
          · next cs hcs => cases h; exact .mkCons (isValue_sound _ hve) hcs
          · cases h
        · cases h
      · obtain ⟨x, hx, rfl⟩ := inside_some h
        exact .arrConsR (isValue_sound _ hve) (iha _ _ hx)
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .arrConsL (ihe _ _ hx)
  | aidx k a i iha ihi =>
    intro μ r h
    simp only [step?] at h
    split at h
    · next hv =>
      split at h
      · split at h
        · split at h
          · next cs hcs =>
            split at h
            · next hn =>
              split at h
              · next v hk => cases h; exact .read hcs hn hk
              · cases h
            · cases h
          · cases h
        · cases h
      · obtain ⟨x, hx, rfl⟩ := inside_some h
        exact .aidxR (isValue_sound _ hv) (ihi _ _ hx)
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .aidxL (iha _ _ hx)
  | alen a ih =>
    intro μ r h
    simp only [step?] at h
    split at h
    · split at h
      · split at h
        · next cs hcs => cases h; exact .length hcs
        · cases h
      · cases h
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .alen (ih _ _ hx)
  | anew n ih =>
    intro μ r h
    simp only [step?] at h
    split at h
    · split at h
      · next hn => cases h; exact .newArray hn
      · cases h
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .anew (ih _ _ hx)
  | aset k a i v iha ihi ihv =>
    intro μ r h
    simp only [step?] at h
    split at h
    · next hva =>
      split at h
      · next hvi =>
        split at h
        · next hvv =>
          split at h
          · split at h
            · next cs hcs =>
              split at h
              · next hc => cases h; exact .write (isValue_sound _ hvv) hcs hc.1 hc.2
              · cases h
            · cases h
          · cases h
        · obtain ⟨x, hx, rfl⟩ := inside_some h
          exact .asetV (isValue_sound _ hva) (isValue_sound _ hvi) (ihv _ _ hx)
      · obtain ⟨x, hx, rfl⟩ := inside_some h
        exact .asetI (isValue_sound _ hva) (ihi _ _ hx)
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .asetA (iha _ _ hx)
  | roll e ih =>
    intro μ r h
    simp only [step?] at h
    obtain ⟨x, hx, rfl⟩ := inside_some h
    exact .roll (ih _ _ hx)
  | unroll e ih =>
    intro μ r h
    simp only [step?] at h
    split at h
    · next hv =>
      split at h
      · have hval := isValue_sound _ hv
        cases hval with
        | roll hv1 => cases h; exact .unrollRoll hv1
      · cases h
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .unroll (ih _ _ hx)
  | pack e ih =>
    intro μ r h
    simp only [step?] at h
    obtain ⟨x, hx, rfl⟩ := inside_some h
    exact .pack (ih _ _ hx)
  | unpack e b ihe _ =>
    intro μ r h
    simp only [step?] at h
    split at h
    · next hv =>
      split at h
      · have hval := isValue_sound _ hv
        cases hval with
        | pack hv1 => cases h; exact .unpackPack hv1
      · cases h
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .unpack (ihe _ _ hx)

/-- Take up to `n` steps. -/
def run : Nat → Store → Term → Store × Term
  | 0, μ, e => (μ, e)
  | n + 1, μ, e =>
    match step? μ e with
    | some (μ', e') => run n μ' e'
    | none => (μ, e)

/-- Running a term follows the steps of the calculus. -/
theorem run_steps : ∀ (n : Nat) (μ : Store) (e : Term), Steps μ e (run n μ e).1 (run n μ e).2
  | 0, _, _ => .refl
  | n + 1, μ, e => by
    simp only [run]
    split
    · next μ' e' h => exact .step (step?_sound e μ (μ', e') h) (run_steps n μ' e')
    · exact .refl

end HobbesCore
