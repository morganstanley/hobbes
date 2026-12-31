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
  | .lit _ | .lam _ | .fixfn _ | .loc _ => true
  | .roll e | .pack e | .rtail e => e.isValue
  | _ => false

/-- The record a value refers to and the member it refers to it from, if it is such a reference. -/
def Term.recRef? : Term → Option (Nat × Nat)
  | .loc a => some (a, 0)
  | .rtail v =>
    match v.recRef? with
    | some (a, k) => some (a, k + 1)
    | none => none
  | _ => none

theorem recRef?_sound : ∀ (v : Term) (a k : Nat), v.recRef? = some (a, k) → RecRef v a k := by
  intro v
  induction v with
  | loc l => intro a k h; simp only [Term.recRef?] at h; cases h; exact .loc
  | rtail e ih =>
    intro a k h
    simp only [Term.recRef?] at h
    split at h
    · next he => cases h; exact .tail (ih _ _ he)
    · cases h
  | _ => intro a k h; simp [Term.recRef?] at h

theorem recRef?_complete {v : Term} {a k : Nat} (h : RecRef v a k) : v.recRef? = some (a, k) := by
  induction h with
  | loc => rfl
  | tail _ ih => simp [Term.recRef?, ih]

theorem isValue_sound (e : Term) : e.isValue = true → Value e := by
  induction e with
  | lit c => intro _; exact .lit
  | lam b => intro _; exact .lam
  | fixfn b => intro _; exact .fixfn
  | loc l => intro _; exact .loc
  | roll e ih => intro h; exact .roll (ih h)
  | pack e ih => intro h; exact .pack (ih h)
  | rtail e ih => intro h; exact .rtail (ih h)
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

/-- Put a cell in front of the cells of a result. -/
def push (c : Option Term) : Option (Store × Cells) → Option (Store × Cells)
  | some (μ, rs) => some (μ, c :: rs)
  | none => none

theorem push_some {c : Option Term} {x : Option (Store × Cells)} {y : Store × Cells}
    (h : push c x = some y) : ∃ a, x = some a ∧ y = (a.1, c :: a.2) := by
  cases x with
  | none => cases h
  | some a => exact ⟨a, rfl, (Option.some.inj h).symm⟩

/--
Store the members from `k` on of the record `ls`, `cs` in a cell that holds
`d`, and then `ss` in cells that hold `ds`, where `rec` stores values in cells.
-/
def copyRec (rec : Store → Cells → Cells → Option (Store × Cells)) (μ : Store)
    (d : Option Term) (ls : List String) (cs : Cells) (k : Nat) (ds ss : Cells) :
    Option (Store × Cells) :=
  match d with
  | none =>
    match rec μ (blank (cs.drop k)) (cs.drop k) with
    | some (μ1, cs1) => push (some (.loc μ1.length)) (rec (μ1 ++ [.record (viewLabels ls k) cs1]) ds ss)
    | none => none
  | some dv =>
    match dv.recRef? with
    | some (c, j) =>
      match nth? μ c with
      | some (.record ls0 cs0) =>
        match rec μ (cs0.drop j) (cs.drop k) with
        | some (μ1, cs1) =>
          push (some dv) (rec (setNth μ1 c (.record ls0 (cs0.take j ++ cs1))) ds ss)
        | none => none
      | _ => none
    | none => none

theorem copyRec_sound {rec : Store → Cells → Cells → Option (Store × Cells)}
    (ih : ∀ (μ : Store) (ds ss : Cells) (r : Store × Cells), rec μ ds ss = some r →
      CopyAll μ ds ss r.1 r.2)
    {μ : Store} {d : Option Term} {v : Term} {s k : Nat} {ls : List String} {cs ds ss : Cells}
    {r : Store × Cells} (hv : RecRef v s k) (hs : nth? μ s = some (.record ls cs))
    (h : copyRec rec μ d ls cs k ds ss = some r) : CopyAll μ (d :: ds) (some v :: ss) r.1 r.2 := by
  simp only [copyRec] at h
  split at h
  · split at h
    · next h1 =>
      obtain ⟨a, ha, rfl⟩ := push_some h
      exact .recNew hv hs (ih _ _ _ _ h1) (ih _ _ _ _ ha)
    · cases h
  · split at h
    · next hd =>
      split at h
      · next hc =>
        split at h
        · next h1 =>
          obtain ⟨a, ha, rfl⟩ := push_some h
          exact .recInto hv (recRef?_sound _ _ _ hd) hs hc (ih _ _ _ _ h1) (ih _ _ _ _ ha)
        · cases h
      · cases h
    · cases h

/--
Store the values `ss` in cells that hold `ds`, as `CopyAll` says, going no
more than `n` calls deep.
-/
def copyAll? : Nat → Store → Cells → Cells → Option (Store × Cells)
  | 0, _, _, _ => none
  | n + 1, μ, ds, ss =>
    match ds, ss with
    | [], [] => some (μ, [])
    | _ :: ds, none :: ss => push none (copyAll? n μ ds ss)
    | d :: ds, some v :: ss =>
      match v with
      | .lit _ | .lam _ | .fixfn _ | .roll _ | .pack _ => push (some v) (copyAll? n μ ds ss)
      | .loc s =>
        match nth? μ s with
        | some (.array _) => push (some v) (copyAll? n μ ds ss)
        | some (.record ls cs) => copyRec (copyAll? n) μ d ls cs 0 ds ss
        | some (.variant l w) =>
          match d with
          | none =>
            match copyAll? n μ [none] [some w] with
            | some (μ1, [some w1]) =>
              push (some (.loc μ1.length)) (copyAll? n (μ1 ++ [.variant l w1]) ds ss)
            | _ => none
          | some (.loc c) =>
            match nth? μ c with
            | some (.variant l0 w0) =>
              if l0 = l then
                match copyAll? n μ [some w0] [some w] with
                | some (μ1, [some w1]) =>
                  push (some (.loc c)) (copyAll? n (setNth μ1 c (.variant l w1)) ds ss)
                | _ => none
              else
                match copyAll? n μ [none] [some w] with
                | some (μ1, [some w1]) =>
                  push (some (.loc μ1.length)) (copyAll? n (μ1 ++ [.variant l w1]) ds ss)
                | _ => none
            | _ => none
          | _ => none
        | some (.farray cs) =>
          match d with
          | none =>
            match copyAll? n μ (blank cs) cs with
            | some (μ1, cs1) =>
              push (some (.loc μ1.length)) (copyAll? n (μ1 ++ [.farray cs1]) ds ss)
            | none => none
          | some (.loc c) =>
            match nth? μ c with
            | some (.farray cs0) =>
              match copyAll? n μ cs0 cs with
              | some (μ1, cs1) =>
                push (some (.loc c)) (copyAll? n (setNth μ1 c (.farray cs1)) ds ss)
              | none => none
            | _ => none
          | _ => none
        | none => none
      | .rtail _ =>
        match v.recRef? with
        | some (s, k) =>
          match nth? μ s with
          | some (.record ls cs) => copyRec (copyAll? n) μ d ls cs k ds ss
          | _ => none
        | none => none
      | _ => none
    | _, _ => none

theorem copyAll?_sound : ∀ (n : Nat) (μ : Store) (ds ss : Cells) (r : Store × Cells),
    copyAll? n μ ds ss = some r → CopyAll μ ds ss r.1 r.2 := by
  intro n
  induction n with
  | zero => intro μ ds ss r h; simp [copyAll?] at h
  | succ n ih =>
    intro μ ds ss r h
    simp only [copyAll?] at h
    split at h
    · cases h; exact .nil
    · obtain ⟨a, ha, rfl⟩ := push_some h
      exact .unwritten (ih _ _ _ _ ha)
    · split at h
      · obtain ⟨a, ha, rfl⟩ := push_some h
        exact .shared .lit (ih _ _ _ _ ha)
      · obtain ⟨a, ha, rfl⟩ := push_some h
        exact .shared .lam (ih _ _ _ _ ha)
      · obtain ⟨a, ha, rfl⟩ := push_some h
        exact .shared .fixfn (ih _ _ _ _ ha)
      · obtain ⟨a, ha, rfl⟩ := push_some h
        exact .shared .roll (ih _ _ _ _ ha)
      · obtain ⟨a, ha, rfl⟩ := push_some h
        exact .shared .pack (ih _ _ _ _ ha)
      · split at h
        · next hs =>
          obtain ⟨a, ha, rfl⟩ := push_some h
          exact .shared (.arr hs) (ih _ _ _ _ ha)
        · next hs => exact copyRec_sound ih .loc hs h
        · next hs =>
          split at h
          · split at h
            · next h1 =>
              obtain ⟨a, ha, rfl⟩ := push_some h
              exact .varNew hs (ih _ _ _ _ h1) (ih _ _ _ _ ha)
            · cases h
          · split at h
            · next hc =>
              split at h
              · next hl =>
                subst hl
                split at h
                · next h1 =>
                  obtain ⟨a, ha, rfl⟩ := push_some h
                  exact .varInto hs hc (ih _ _ _ _ h1) (ih _ _ _ _ ha)
                · cases h
              · next hl =>
                split at h
                · next h1 =>
                  obtain ⟨a, ha, rfl⟩ := push_some h
                  exact .varOver hs hc hl (ih _ _ _ _ h1) (ih _ _ _ _ ha)
                · cases h
            · cases h
          · cases h
        · next hs =>
          split at h
          · split at h
            · next h1 =>
              obtain ⟨a, ha, rfl⟩ := push_some h
              exact .farrNew hs (ih _ _ _ _ h1) (ih _ _ _ _ ha)
            · cases h
          · split at h
            · next hc =>
              split at h
              · next h1 =>
                obtain ⟨a, ha, rfl⟩ := push_some h
                exact .farrInto hs hc (ih _ _ _ _ h1) (ih _ _ _ _ ha)
              · cases h
            · cases h
          · cases h
        · cases h
      · split at h
        · next hr =>
          split at h
          · next hs => exact copyRec_sound ih (recRef?_sound _ _ _ hr) hs h
          · cases h
        · cases h
      · cases h
    · cases h

/-- How many cells an object has. -/
def Obj.size : Obj → Nat
  | .array cs => cs.length
  | .farray cs => cs.length
  | .record _ cs => cs.length
  | .variant _ _ => 1

/-- More calls than storing `ss` makes when no object is part of itself. -/
def copyFuel (μ : Store) (ss : Cells) : Nat :=
  2 * (ss.length + μ.foldl (fun n o => n + o.size + 1) 0) + 2

/-- Store the values `ss` in cells that hold `ds`. -/
def copy? (μ : Store) (ds ss : Cells) : Option (Store × Cells) :=
  copyAll? (copyFuel μ ss) μ ds ss

theorem copy?_sound {μ : Store} {ds ss : Cells} {r : Store × Cells}
    (h : copy? μ ds ss = some r) : CopyAll μ ds ss r.1 r.2 :=
  copyAll?_sound _ _ _ _ _ h

/--
The next step of a term with the store `μ`, if it has one, and the store it
leaves, where `cp` is what stores values in cells.
-/
def stepWith (cp : Store → Cells → Cells → Option (Store × Cells)) (μ : Store) :
    Term → Option (Store × Term)
  | .var _ | .lit _ | .lam _ | .fixfn _ | .loc _ => none
  | .recNil => some (μ ++ [.record [] []], .loc μ.length)
  | .arrNil => some (μ ++ [.array []], .loc μ.length)
  | .op1 o a =>
    match a with
    | .lit c => (o.eval c).map (fun c' => (μ, Term.lit c'))
    | _ => inside (.op1 o) (stepWith cp μ a)
  | .op2 o a b =>
    match a, b with
    | .lit c1, .lit c2 => (o.eval c1 c2).map (fun c' => (μ, Term.lit c'))
    | _, _ =>
      if a.isValue then inside (.op2 o a) (stepWith cp μ b) else inside (fun a' => .op2 o a' b) (stepWith cp μ a)
  | .ite c t e =>
    match c with
    | .lit (.bool true) => some (μ, t)
    | .lit (.bool false) => some (μ, e)
    | _ => inside (fun c' => .ite c' t e) (stepWith cp μ c)
  | .app f a =>
    if f.isValue then
      if a.isValue then
        match f with
        | .lam b => some (μ, (b.subst0 a))
        | .fixfn b => some (μ, (b.subst (instTm2 a (.fixfn b))))
        | _ => none
      else inside (.app f) (stepWith cp μ a)
    else inside (fun f' => .app f' a) (stepWith cp μ f)
  | .let_ e b =>
    if e.isValue then some (μ, (b.subst0 e)) else inside (fun e' => .let_ e' b) (stepWith cp μ e)
  | .recCons l e r =>
    if e.isValue then
      if r.isValue then
        match r.recRef? with
        | some (p, j) =>
          match nth? μ p with
          | some (.record ls cs) =>
            match cp μ (none :: blank (cs.drop j)) (some e :: cs.drop j) with
            | some (μ', cs') => some (μ' ++ [.record (l :: viewLabels ls j) cs'], .loc μ'.length)
            | none => none
          | _ => none
        | none => none
      else inside (.recCons l e) (stepWith cp μ r)
    else inside (fun e' => .recCons l e' r) (stepWith cp μ e)
  | .argCons l e r =>
    if e.isValue then
      if r.isValue then
        match r.recRef? with
        | some (p, j) =>
          match nth? μ p with
          | some (.record ls cs) =>
            some (μ ++ [.record (l :: viewLabels ls j) (some e :: cs.drop j)], .loc μ.length)
          | _ => none
        | none => none
      else inside (.argCons l e) (stepWith cp μ r)
    else inside (fun e' => .argCons l e' r) (stepWith cp μ e)
  | .proj e l =>
    if e.isValue then
      match e.recRef? with
      | some (p, j) =>
        match nth? μ p with
        | some (.record ls cs) =>
          match idx? (viewLabels ls j) l with
          | some k =>
            match nth? cs (k + j) with
            | some (some v) => some (μ, v)
            | _ => none
          | none => none
        | _ => none
      | none => none
    else inside (fun e' => .proj e' l) (stepWith cp μ e)
  | .rset e l v =>
    if e.isValue then
      if v.isValue then
        match e.recRef? with
        | some (p, j) =>
          match nth? μ p with
          | some (.record ls cs) =>
            match idx? (viewLabels ls j) l with
            | some k =>
              match nth? cs (k + j) with
              | some d =>
                match cp μ [d] [some v] with
                | some (μ', [c]) => some (setCell μ' p (k + j) c, .lit .unit)
                | _ => none
              | none => none
            | none => none
          | _ => none
        | none => none
      else inside (.rset e l) (stepWith cp μ v)
    else inside (fun e' => .rset e' l v) (stepWith cp μ e)
  | .inj l e =>
    if e.isValue then
      match cp μ [none] [some e] with
      | some (μ', [some v']) => some (μ' ++ [.variant l v'], .loc μ'.length)
      | _ => none
    else inside (.inj l) (stepWith cp μ e)
  | .vcase e l b r =>
    if e.isValue then
      match e with
      | .loc p =>
        match nth? μ p with
        | some (.variant l' v) =>
          if l' = l then some (μ, (b.subst0 v)) else some (μ, (r.subst0 (.loc p)))
        | _ => none
      | _ => none
    else inside (fun e' => .vcase e' l b r) (stepWith cp μ e)
  | .absurd e => inside .absurd (stepWith cp μ e)
  | .arrCons e a =>
    if e.isValue then
      if a.isValue then
        match a with
        | .loc l =>
          match nth? μ l with
          | some (.array cs) =>
            if cs.length + 1 < 2 ^ 63 then
              match cp μ (none :: blank cs) (some e :: cs) with
              | some (μ', cs') => some (μ' ++ [.array cs'], .loc μ'.length)
              | none => none
            else none
          | _ => none
        | _ => none
      else inside (.arrCons e) (stepWith cp μ a)
    else inside (fun e' => .arrCons e' a) (stepWith cp μ e)
  | .aidx k a i =>
    if a.isValue then
      match i with
      | .lit (.long n) =>
        match a with
        | .loc l =>
          match nth? μ l with
          | some (.array cs) =>
            if 0 ≤ n.toInt then
              match nth? cs n.toInt.toNat with
              | some (some v) => some (μ, v)
              | _ => none
            else none
          | _ => none
        | _ => none
      | _ => inside (.aidx k a) (stepWith cp μ i)
    else inside (fun a' => .aidx k a' i) (stepWith cp μ a)
  | .acut a n =>
    if a.isValue then
      match n with
      | .lit (.long m) =>
        match a with
        | .loc l =>
          match nth? μ l with
          | some (.array cs) =>
            if 0 ≤ m.toInt then
              if m.toInt.toNat ≤ cs.length then
                some (setNth μ l (.array (cs.take m.toInt.toNat)), .lit .unit)
              else none
            else none
          | _ => none
        | _ => none
      | _ => inside (.acut a) (stepWith cp μ n)
    else inside (fun a' => .acut a' n) (stepWith cp μ a)
  | .alen a =>
    if a.isValue then
      match a with
      | .loc l =>
        match nth? μ l with
        | some (.array cs) => some (μ, .lit (.long (Int64.ofNat cs.length)))
        | _ => none
      | _ => none
    else inside .alen (stepWith cp μ a)
  | .anew n =>
    match n with
    | .lit (.long k) =>
      if 0 ≤ k.toInt then some (μ ++ [.array (List.replicate k.toInt.toNat none)], .loc μ.length)
      else none
    | _ => inside .anew (stepWith cp μ n)
  | .anewz p n =>
    match n with
    | .lit (.long k) =>
      if 0 ≤ k.toInt then
        some (μ ++ [.array (List.replicate k.toInt.toNat (some (.lit p.zero)))], .loc μ.length)
      else none
    | _ => inside (.anewz p) (stepWith cp μ n)
  | .acell k ls a i =>
    if a.isValue then
      match i with
      | .lit (.long n) =>
        match a with
        | .loc l =>
          match nth? μ l with
          | some (.array cs) =>
            if 0 ≤ n.toInt then
              match nth? cs n.toInt.toNat with
              | some (some v) => some (μ, v)
              | some none =>
                some (setCell (μ ++ [.record ls (List.replicate ls.length none)]) l n.toInt.toNat
                  (some (.loc μ.length)), .loc μ.length)
              | none => none
            else none
          | _ => none
        | _ => none
      | _ => inside (.acell k ls a) (stepWith cp μ i)
    else inside (fun x => .acell k ls x i) (stepWith cp μ a)
  | .aset k a i v =>
    if a.isValue then
      if i.isValue then
        if v.isValue then
          match a, i with
          | .loc l, .lit (.long n) =>
            match nth? μ l with
            | some (.array cs) =>
              if 0 ≤ n.toInt then
                match nth? cs n.toInt.toNat with
                | some d =>
                  match cp μ [d] [some v] with
                  | some (μ', [c]) => some (setCell μ' l n.toInt.toNat c, .lit .unit)
                  | _ => none
                | none => none
              else none
            | _ => none
          | _, _ => none
        else inside (.aset k a i) (stepWith cp μ v)
      else inside (fun i' => .aset k a i' v) (stepWith cp μ i)
    else inside (fun a' => .aset k a' i v) (stepWith cp μ a)
  | .fnew n => some (μ ++ [.farray (List.replicate n none)], .loc μ.length)
  | .fnewz p n => some (μ ++ [.farray (List.replicate n (some (.lit p.zero)))], .loc μ.length)
  | .rnew ls => some (μ ++ [.record ls (List.replicate ls.length none)], .loc μ.length)
  | .fidx k a i =>
    if a.isValue then
      match i with
      | .lit (.long n) =>
        match a with
        | .loc l =>
          match nth? μ l with
          | some (.farray cs) =>
            if 0 ≤ n.toInt then
              match nth? cs n.toInt.toNat with
              | some (some v) => some (μ, v)
              | _ => none
            else none
          | _ => none
        | _ => none
      | _ => inside (.fidx k a) (stepWith cp μ i)
    else inside (fun a' => .fidx k a' i) (stepWith cp μ a)
  | .flen a =>
    if a.isValue then
      match a with
      | .loc l =>
        match nth? μ l with
        | some (.farray cs) => some (μ, .lit (.long (Int64.ofNat cs.length)))
        | _ => none
      | _ => none
    else inside .flen (stepWith cp μ a)
  | .fset k a i v =>
    if a.isValue then
      if i.isValue then
        if v.isValue then
          match a, i with
          | .loc l, .lit (.long n) =>
            match nth? μ l with
            | some (.farray cs) =>
              if 0 ≤ n.toInt then
                match nth? cs n.toInt.toNat with
                | some d =>
                  match cp μ [d] [some v] with
                  | some (μ', [c]) => some (setCell μ' l n.toInt.toNat c, .lit .unit)
                  | _ => none
                | none => none
              else none
            | _ => none
          | _, _ => none
        else inside (.fset k a i) (stepWith cp μ v)
      else inside (fun i' => .fset k a i' v) (stepWith cp μ i)
    else inside (fun a' => .fset k a' i v) (stepWith cp μ a)
  | .fcopy k a s n =>
    if a.isValue then
      if s.isValue then
        if n.isValue then
          match a, s, n with
          | .loc l, .loc r, .lit (.long c) =>
            match nth? μ l with
            | some (.farray ds) =>
              match nth? μ r with
              | some (.array ss) =>
                if 0 ≤ c.toInt ∧ c.toInt.toNat ≤ ds.length ∧ c.toInt.toNat ≤ ss.length then
                  some (μ, copyTm l r 0 c.toInt.toNat)
                else none
              | _ => none
            | _ => none
          | _, _, _ => none
        else inside (.fcopy k a s) (stepWith cp μ n)
      else inside (fun s' => .fcopy k a s' n) (stepWith cp μ s)
    else inside (fun a' => .fcopy k a' s n) (stepWith cp μ a)
  | .roll e => inside .roll (stepWith cp μ e)
  | .unroll e =>
    if e.isValue then
      match e with
      | .roll v => some (μ, v)
      | _ => none
    else inside .unroll (stepWith cp μ e)
  | .vlift e => if e.isValue then some (μ, e) else inside .vlift (stepWith cp μ e)
  | .pack e => inside .pack (stepWith cp μ e)
  | .rtail e => inside .rtail (stepWith cp μ e)
  | .unpack e b =>
    if e.isValue then
      match e with
      | .pack v => some (μ, (b.subst0 v))
      | _ => none
    else inside (fun e' => .unpack e' b) (stepWith cp μ e)

/-- The next step of a term with the store `μ`, if it has one, and the store it leaves. -/
def step? (μ : Store) (e : Term) : Option (Store × Term) := stepWith copy? μ e

theorem map_some {α β : Type} {f : α → β} {x : Option α} {y : β}
    (h : x.map f = some y) : ∃ a, x = some a ∧ y = f a := by
  cases x with
  | none => cases h
  | some a => exact ⟨a, rfl, (Option.some.inj h).symm⟩

/-- Every step the evaluator takes is a step of the calculus, where every
store `cp` makes is one `CopyAll` allows. -/
theorem stepWith_sound {cp : Store → Cells → Cells → Option (Store × Cells)}
    (hcp : ∀ {μ : Store} {ds ss : Cells} {r : Store × Cells},
      cp μ ds ss = some r → CopyAll μ ds ss r.1 r.2) (e : Term) :
    ∀ (μ : Store) (r : Store × Term), stepWith cp μ e = some r → Step μ e r.1 r.2 := by
  induction e with
  | var x => intro μ r h; simp [stepWith] at h
  | lit c => intro μ r h; simp [stepWith] at h
  | lam b => intro μ r h; simp [stepWith] at h
  | fixfn b => intro μ r h; simp [stepWith] at h
  | recNil => intro μ r h; simp only [stepWith] at h; cases h; exact .mkRecNil
  | arrNil => intro μ r h; simp only [stepWith] at h; cases h; exact .mkNil
  | loc l => intro μ r h; simp [stepWith] at h
  | op1 o a ih =>
    intro μ r h
    simp only [stepWith] at h
    split at h
    · obtain ⟨c', hc, rfl⟩ := map_some h
      exact .op1Eval hc
    · obtain ⟨a', ha, rfl⟩ := inside_some h
      exact .op1 (ih _ _ ha)
  | op2 o a b iha ihb =>
    intro μ r h
    simp only [stepWith] at h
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
    simp only [stepWith] at h
    split at h
    · cases h; exact .iteTrue
    · cases h; exact .iteFalse
    · obtain ⟨c', hc, rfl⟩ := inside_some h
      exact .ite (ihc _ _ hc)
  | app f a ihf iha =>
    intro μ r h
    simp only [stepWith] at h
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
    simp only [stepWith] at h
    split at h
    · next hv => cases h; exact .letV (isValue_sound _ hv)
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .let_ (ihe _ _ hx)
  | recCons l e r ihe ihr =>
    intro μ r h
    simp only [stepWith] at h
    split at h
    · next hv =>
      split at h
      · split at h
        · split at h
          · next hr _ _ _ hp =>
            split at h
            · next hc =>
              cases h
              exact .mkRecCons (isValue_sound _ hv) (recRef?_sound _ _ _ hr) hp (hcp hc)
            · cases h
          · cases h
        · cases h
      · obtain ⟨x, hx, rfl⟩ := inside_some h
        exact .recConsR (isValue_sound _ hv) (ihr _ _ hx)
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .recConsL (ihe _ _ hx)
  | argCons l e r ihe ihr =>
    intro μ r h
    simp only [stepWith] at h
    split at h
    · next hv =>
      split at h
      · split at h
        · split at h
          · next hr _ _ _ hp =>
            cases h; exact .mkArgCons (isValue_sound _ hv) (recRef?_sound _ _ _ hr) hp
          · cases h
        · cases h
      · obtain ⟨x, hx, rfl⟩ := inside_some h
        exact .argConsR (isValue_sound _ hv) (ihr _ _ hx)
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .argConsL (ihe _ _ hx)
  | proj e l ihe =>
    intro μ r h
    simp only [stepWith] at h
    split at h
    · split at h
      · split at h
        · next hr _ _ _ hp =>
          split at h
          · next hk =>
            split at h
            · next hc => cases h; exact .projRead (recRef?_sound _ _ _ hr) hp hk hc
            · cases h
          · cases h
        · cases h
      · cases h
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .proj (ihe _ _ hx)
  | rset e l v ihe ihv =>
    intro μ r h
    simp only [stepWith] at h
    split at h
    · next hve =>
      split at h
      · next hvv =>
        split at h
        · split at h
          · next hr _ _ _ hp =>
            split at h
            · next hk =>
              split at h
              · next hd =>
                split at h
                · next hc =>
                  cases h
                  exact .projWrite (isValue_sound _ hvv) (recRef?_sound _ _ _ hr) hp hk hd (hcp hc)
                · cases h
              · cases h
            · cases h
          · cases h
        · cases h
      · obtain ⟨x, hx, rfl⟩ := inside_some h
        exact .rsetV (isValue_sound _ hve) (ihv _ _ hx)
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .rsetE (ihe _ _ hx)
  | inj l e ih =>
    intro μ r h
    simp only [stepWith] at h
    split at h
    · next hv =>
      split at h
      · next hc => cases h; exact .mkInj (isValue_sound _ hv) (hcp hc)
      · cases h
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .inj (ih _ _ hx)
  | vcase e l b r ihe _ _ =>
    intro μ r h
    simp only [stepWith] at h
    split at h
    · split at h
      · split at h
        · next hp =>
          split at h
          · next hl => cases h; subst hl; exact .caseHere hp
          · next hl => cases h; exact .caseThere hp hl
        · cases h
      · cases h
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .vcase (ihe _ _ hx)
  | absurd e ih =>
    intro μ r h
    simp only [stepWith] at h
    obtain ⟨x, hx, rfl⟩ := inside_some h
    exact .absurd (ih _ _ hx)
  | arrCons e a ihe iha =>
    intro μ r h
    simp only [stepWith] at h
    split at h
    · next hve =>
      split at h
      · split at h
        · split at h
          · next hcs =>
            split at h
            · next hfull =>
              split at h
              · next hc => cases h; exact .mkCons (isValue_sound _ hve) hcs (hcp hc) hfull
              · cases h
            · cases h
          · cases h
        · cases h
      · obtain ⟨x, hx, rfl⟩ := inside_some h
        exact .arrConsR (isValue_sound _ hve) (iha _ _ hx)
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .arrConsL (ihe _ _ hx)
  | aidx k a i iha ihi =>
    intro μ r h
    simp only [stepWith] at h
    split at h
    · next hv =>
      split at h
      · split at h
        · split at h
          · next hcs =>
            split at h
            · next hn =>
              split at h
              · next hk => cases h; exact .read hcs hn hk
              · cases h
            · cases h
          · cases h
        · cases h
      · obtain ⟨x, hx, rfl⟩ := inside_some h
        exact .aidxR (isValue_sound _ hv) (ihi _ _ hx)
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .aidxL (iha _ _ hx)
  | acut a n iha ihn =>
    intro μ r h
    simp only [stepWith] at h
    split at h
    · next hv =>
      split at h
      · split at h
        · split at h
          · next hcs =>
            split at h
            · next hn =>
              split at h
              · next hle => cases h; exact .cut hcs hn hle
              · cases h
            · cases h
          · cases h
        · cases h
      · obtain ⟨x, hx, rfl⟩ := inside_some h
        exact .acutN (isValue_sound _ hv) (ihn _ _ hx)
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .acutA (iha _ _ hx)
  | alen a ih =>
    intro μ r h
    simp only [stepWith] at h
    split at h
    · split at h
      · split at h
        · next hcs => cases h; exact .length hcs
        · cases h
      · cases h
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .alen (ih _ _ hx)
  | anew n ih =>
    intro μ r h
    simp only [stepWith] at h
    split at h
    · split at h
      · next hn => cases h; exact .newArray hn
      · cases h
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .anew (ih _ _ hx)
  | anewz p n ih =>
    intro μ r h
    simp only [stepWith] at h
    split at h
    · split at h
      · next hn => cases h; exact .newArrayZ hn
      · cases h
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .anewz (ih _ _ hx)
  | acell k ls a i iha ihi =>
    intro μ r h
    simp only [stepWith] at h
    split at h
    · next hv =>
      split at h
      · split at h
        · split at h
          · next hcs =>
            split at h
            · next hn =>
              split at h
              · next hk => cases h; exact .cell hcs hn hk
              · next hk => cases h; exact .cellNew hcs hn hk
              · cases h
            · cases h
          · cases h
        · cases h
      · obtain ⟨x, hx, rfl⟩ := inside_some h
        exact .acellR (isValue_sound _ hv) (ihi _ _ hx)
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .acellL (iha _ _ hx)
  | aset k a i v iha ihi ihv =>
    intro μ r h
    simp only [stepWith] at h
    split at h
    · next hva =>
      split at h
      · next hvi =>
        split at h
        · next hvv =>
          split at h
          · split at h
            · next hcs =>
              split at h
              · next hn =>
                split at h
                · next hd =>
                  split at h
                  · next hc =>
                    cases h
                    exact .write (isValue_sound _ hvv) hcs hn hd (hcp hc)
                  · cases h
                · cases h
              · cases h
            · cases h
          · cases h
        · obtain ⟨x, hx, rfl⟩ := inside_some h
          exact .asetV (isValue_sound _ hva) (isValue_sound _ hvi) (ihv _ _ hx)
      · obtain ⟨x, hx, rfl⟩ := inside_some h
        exact .asetI (isValue_sound _ hva) (ihi _ _ hx)
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .asetA (iha _ _ hx)
  | fidx k a i iha ihi =>
    intro μ r h
    simp only [stepWith] at h
    split at h
    · next hv =>
      split at h
      · split at h
        · split at h
          · next hcs =>
            split at h
            · next hn =>
              split at h
              · next hk => cases h; exact .fread hcs hn hk
              · cases h
            · cases h
          · cases h
        · cases h
      · obtain ⟨x, hx, rfl⟩ := inside_some h
        exact .fidxR (isValue_sound _ hv) (ihi _ _ hx)
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .fidxL (iha _ _ hx)
  | flen a ih =>
    intro μ r h
    simp only [stepWith] at h
    split at h
    · split at h
      · split at h
        · next hcs => cases h; exact .flength hcs
        · cases h
      · cases h
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .flen (ih _ _ hx)
  | fset k a i v iha ihi ihv =>
    intro μ r h
    simp only [stepWith] at h
    split at h
    · next hva =>
      split at h
      · next hvi =>
        split at h
        · next hvv =>
          split at h
          · split at h
            · next hcs =>
              split at h
              · next hn =>
                split at h
                · next hd =>
                  split at h
                  · next hc =>
                    cases h
                    exact .fwrite (isValue_sound _ hvv) hcs hn hd (hcp hc)
                  · cases h
                · cases h
              · cases h
            · cases h
          · cases h
        · obtain ⟨x, hx, rfl⟩ := inside_some h
          exact .fsetV (isValue_sound _ hva) (isValue_sound _ hvi) (ihv _ _ hx)
      · obtain ⟨x, hx, rfl⟩ := inside_some h
        exact .fsetI (isValue_sound _ hva) (ihi _ _ hx)
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .fsetA (iha _ _ hx)
  | fcopy k a s n iha ihs ihn =>
    intro μ r h
    simp only [stepWith] at h
    split at h
    · next hva =>
      split at h
      · next hvs =>
        split at h
        · next hvn =>
          split at h
          · split at h
            · next hds =>
              split at h
              · next hss =>
                split at h
                · next hc =>
                  cases h
                  exact .fcopy hds hss hc.1 hc.2.1 hc.2.2
                · cases h
              · cases h
            · cases h
          · cases h
        · obtain ⟨x, hx, rfl⟩ := inside_some h
          exact .fcopyN (isValue_sound _ hva) (isValue_sound _ hvs) (ihn _ _ hx)
      · obtain ⟨x, hx, rfl⟩ := inside_some h
        exact .fcopyS (isValue_sound _ hva) (ihs _ _ hx)
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .fcopyA (iha _ _ hx)
  | fnew n => intro μ r h; simp only [stepWith] at h; cases h; exact .newFarray
  | fnewz p n => intro μ r h; simp only [stepWith] at h; cases h; exact .newFarrayZ
  | rnew ls => intro μ r h; simp only [stepWith] at h; cases h; exact .newRecord
  | roll e ih =>
    intro μ r h
    simp only [stepWith] at h
    obtain ⟨x, hx, rfl⟩ := inside_some h
    exact .roll (ih _ _ hx)
  | unroll e ih =>
    intro μ r h
    simp only [stepWith] at h
    split at h
    · next hv =>
      split at h
      · have hval := isValue_sound _ hv
        cases hval with
        | roll hv1 => cases h; exact .unrollRoll hv1
      · cases h
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .unroll (ih _ _ hx)
  | vlift e ih =>
    intro μ r h
    simp only [stepWith] at h
    split at h
    · next hv => cases h; exact .vliftV (isValue_sound _ hv)
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .vlift (ih _ _ hx)
  | rtail e ih =>
    intro μ r h
    simp only [stepWith] at h
    obtain ⟨x, hx, rfl⟩ := inside_some h
    exact .rtail (ih _ _ hx)
  | pack e ih =>
    intro μ r h
    simp only [stepWith] at h
    obtain ⟨x, hx, rfl⟩ := inside_some h
    exact .pack (ih _ _ hx)
  | unpack e b ihe _ =>
    intro μ r h
    simp only [stepWith] at h
    split at h
    · next hv =>
      split at h
      · have hval := isValue_sound _ hv
        cases hval with
        | pack hv1 => cases h; exact .unpackPack hv1
      · cases h
    · obtain ⟨x, hx, rfl⟩ := inside_some h
      exact .unpack (ihe _ _ hx)

/-- **The evaluator is sound.** Every step it takes is a step of the calculus. -/
theorem step?_sound (e : Term) :
    ∀ (μ : Store) (r : Store × Term), step? μ e = some r → Step μ e r.1 r.2 :=
  stepWith_sound copy?_sound e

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
