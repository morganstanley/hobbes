/-
Storing a value in a cell that nothing has been written to. A record, a
variant or a fixed-length array is stored by copying it, and the copy is a
new object: the store gets longer and nothing that was in it changes. With
`copy_total` (`Soundness.lean`), a well-typed value can always be stored so.

This is what the proofs of `Fill.lean` and `FillLoops.lean` need to say that
a loop fills an array of any element type, and not only of the types whose
values are stored as they are.
-/
import HobbesCore.Soundness
import HobbesCore.Determinism

namespace HobbesCore

/-- The store has only had objects added to it. -/
def Ext (μ μ' : Store) : Prop := ∃ ys, μ' = μ ++ ys

theorem Ext.refl {μ : Store} : Ext μ μ := ⟨[], (List.append_nil μ).symm⟩

theorem Ext.append {μ μ' : Store} (h : Ext μ μ') (o : Obj) : Ext μ (μ' ++ [o]) := by
  obtain ⟨ys, rfl⟩ := h
  exact ⟨ys ++ [o], List.append_assoc μ ys [o]⟩

theorem Ext.trans {μ μ' μ'' : Store} (h : Ext μ μ') (h' : Ext μ' μ'') : Ext μ μ'' := by
  obtain ⟨ys, rfl⟩ := h
  obtain ⟨zs, rfl⟩ := h'
  exact ⟨ys ++ zs, List.append_assoc μ ys zs⟩

theorem Ext.nth {μ μ' : Store} (h : Ext μ μ') {p : Nat} {o : Obj} (hp : nth? μ p = some o) :
    nth? μ' p = some o := by
  obtain ⟨ys, rfl⟩ := h
  exact nth?_append_left _ _ _ _ hp

theorem Shared.ext {μ μ' : Store} {x : Term} (h : Shared μ x) (he : Ext μ μ') : Shared μ' x := by
  cases h with
  | lit => exact .lit
  | lam => exact .lam
  | fixfn => exact .fixfn
  | roll => exact .roll
  | pack => exact .pack
  | arr hs => exact .arr (he.nth hs)

theorem Steps.trans {μ μ' μ'' : Store} {e e' e'' : Term} (h1 : Steps μ e μ' e')
    (h2 : Steps μ' e' μ'' e'') : Steps μ e μ'' e'' := by
  induction h1 with
  | refl => exact h2
  | step hs _ ih => exact .step hs (ih h2)

/-- A run inside a term, where each step inside is a step of the whole. -/
theorem Steps.lift {C : Term → Term}
    (hC : ∀ {μ μ' : Store} {a a' : Term}, Step μ a μ' a' → Step μ (C a) μ' (C a'))
    {μ μ' : Store} {a a' : Term} (h : Steps μ a μ' a') : Steps μ (C a) μ' (C a') := by
  induction h with
  | refl => exact .refl
  | step hs _ ih => exact .step (hC hs) ih

theorem blank_none : ∀ (cs : Cells) (d : Option Term), d ∈ blank cs → d = none
  | [], _, h => by cases h
  | _ :: cs, d, h => by
    cases h with
    | head => rfl
    | tail _ h => exact blank_none cs d h

/-- Storing values in cells that nothing has been written to adds objects to
the store and changes none. -/
theorem CopyAll.grows {μ μ' : Store} {ds ss rs : Cells} (h : CopyAll μ ds ss μ' rs) :
    (∀ d, d ∈ ds → d = none) → Ext μ μ' := by
  induction h with
  | nil => intro _; exact .refl
  | unwritten _ ih => intro hn; exact ih (fun d hd => hn d (.tail _ hd))
  | shared _ _ ih => intro hn; exact ih (fun d hd => hn d (.tail _ hd))
  | recNew _ _ _ _ ih1 ih2 =>
    intro hn
    exact ((ih1 (blank_none _)).append _).trans (ih2 (fun d hd => hn d (.tail _ hd)))
  | recInto => intro hn; cases hn _ (.head _)
  | farrNew _ _ _ ih1 ih2 =>
    intro hn
    exact ((ih1 (blank_none _)).append _).trans (ih2 (fun d hd => hn d (.tail _ hd)))
  | farrInto => intro hn; cases hn _ (.head _)
  | varNew _ _ _ ih1 ih2 =>
    intro hn
    exact ((ih1 (fun d hd => by cases hd with | head => rfl | tail _ h => cases h)).append _).trans
      (ih2 (fun d hd => hn d (.tail _ hd)))
  | varInto => intro hn; cases hn _ (.head _)
  | varOver => intro hn; cases hn _ (.head _)

/-- A run keeps the store what a typing says, and the term at its type. -/
theorem Steps.preserves {μ μ' : Store} {e e' : Term} (hs : Steps μ e μ' e') :
    ∀ {S : Ctx} {T : Ty}, StoreOk S μ → HasType S [] e T →
      ∃ S', StoreOk S' μ' ∧ HasType S' [] e' T := by
  induction hs with
  | refl => intro S T hok ht; exact ⟨S, hok, ht⟩
  | step h _ ih =>
    intro S T hok ht
    obtain ⟨X, hok', ht'⟩ := preservation h hok ht
    exact ih hok' ht'

/-- A cell that has been written holds a value of some type. -/
theorem CellsOk.writtenCell {S : Ctx} {cs : Cells} {Ts : List Ty} (h : CellsOk S cs Ts) :
    ∀ {k : Nat} {v : Term}, nth? cs k = some (some v) → Value v ∧ ∃ A, HasType S [] v A := by
  induction h with
  | nil => intro k v hk; exact (nth?_nil hk).elim
  | unwritten _ ih =>
    intro k v hk
    cases k with
    | zero => cases hk
    | succ k => exact ih hk
  | written hv ht _ ih =>
    intro k v hk
    cases k with
    | zero => cases hk; exact ⟨hv, _, ht⟩
    | succ k => exact ih hk

/-- So does a written cell of an array in a store that is what its typing says. -/
theorem StoreOk.arrCell {S : Ctx} {μ : Store} {l k : Nat} {cs : Cells} {v : Term}
    (hok : StoreOk S μ) (hl : nth? μ l = some (.array cs)) (hk : nth? cs k = some (some v)) :
    Value v ∧ ∃ A, HasType S [] v A := by
  obtain ⟨T, hT⟩ : ∃ T, lookup S l = some T := by
    rw [lookup_eq_nth?]; exact nth?_of_lt S l (by rw [← hok.1]; exact nth?_lt _ _ _ hl)
  cases hok.2 _ _ _ hl hT with
  | array h => exact h.writtenCell hk

/-- And a written member of a record. -/
theorem StoreOk.recCell {S : Ctx} {μ : Store} {l k : Nat} {ls : List String} {cs : Cells}
    {v : Term} (hok : StoreOk S μ) (hl : nth? μ l = some (.record ls cs))
    (hk : nth? cs k = some (some v)) : Value v ∧ ∃ A, HasType S [] v A := by
  obtain ⟨T, hT⟩ : ∃ T, lookup S l = some T := by
    rw [lookup_eq_nth?]; exact nth?_of_lt S l (by rw [← hok.1]; exact nth?_lt _ _ _ hl)
  cases hok.2 _ _ _ hl hT with
  | record _ h => exact h.writtenCell hk

/--
`Reaches μ e Q`: where the store `μ` is what a typing says and `e` has the
type `T` in it, `e` runs to a store and a term that `Q` holds of. The typing
is kept along the run (`preservation`), so a proof can ask for it at any
point of the run, and it is there that `copy_blank` needs it.
-/
def Reaches (μ : Store) (e : Term) (Q : Store → Term → Prop) : Prop :=
  ∀ S T, StoreOk S μ → HasType S [] e T → ∃ μ' e', Steps μ e μ' e' ∧ Q μ' e'

theorem Reaches.done {μ : Store} {e : Term} {Q : Store → Term → Prop} (h : Q μ e) :
    Reaches μ e Q := fun _ _ _ _ => ⟨μ, e, .refl, h⟩

theorem Reaches.steps {μ μ1 : Store} {e e1 : Term} {Q : Store → Term → Prop}
    (h : Steps μ e μ1 e1) (r : Reaches μ1 e1 Q) : Reaches μ e Q := by
  intro S T hok ht
  obtain ⟨S1, hok1, ht1⟩ := h.preserves hok ht
  obtain ⟨μ', e', hs, hq⟩ := r S1 T hok1 ht1
  exact ⟨μ', e', h.trans hs, hq⟩

theorem Reaches.step {μ μ1 : Store} {e e1 : Term} {Q : Store → Term → Prop}
    (h : Step μ e μ1 e1) (r : Reaches μ1 e1 Q) : Reaches μ e Q :=
  Reaches.steps (.step h .refl) r

/-- A run to where one thing holds is a run to where what follows from it holds. -/
theorem Reaches.imp {μ : Store} {e : Term} {Q Q' : Store → Term → Prop} (h : Reaches μ e Q)
    (hq : ∀ μ' e', Q μ' e' → Q' μ' e') : Reaches μ e Q' := by
  intro S T hok ht
  obtain ⟨μ', e', hs, hQ⟩ := h S T hok ht
  exact ⟨μ', e', hs, hq μ' e' hQ⟩

/-- The typing of the store, where the run has got to. -/
theorem Reaches.typed {μ : Store} {e : Term} {Q : Store → Term → Prop}
    (h : ∀ S, StoreOk S μ → Reaches μ e Q) : Reaches μ e Q :=
  fun S T hok ht => h S hok S T hok ht

/-- The run of the bound term of a `let`, then the run of the rest. -/
theorem Reaches.let_ {μ : Store} {e b : Term} {Q1 Q : Store → Term → Prop}
    (h1 : Reaches μ e Q1) (h2 : ∀ μ' e', Q1 μ' e' → Reaches μ' (.let_ e' b) Q) :
    Reaches μ (.let_ e b) Q := by
  intro S T hok ht
  cases ht with
  | let_ he hb =>
    obtain ⟨μ1, e1, hs, hq⟩ := h1 S _ hok he
    have hs' : Steps μ (.let_ e b) μ1 (.let_ e1 b) := Steps.lift (C := fun t => .let_ t b) .let_ hs
    exact Reaches.steps hs' (h2 μ1 e1 hq) S T hok (.let_ he hb)

/--
A value of an array's element type can be stored in a cell of it that nothing
has been written to, and that adds objects to the store and changes none.
-/
theorem copy_blank {S : Ctx} {μ : Store} {v : Term} {A : Ty} (hok : StoreOk S μ)
    (hv : Value v) (ht : HasType S [] v A) :
    ∃ μ' v', CopyAll μ [none] [some v] μ' [some v'] ∧ Ext μ μ' := by
  obtain ⟨μ', v', h⟩ := copy_total hok (.unwritten .nil) hv ht
  exact ⟨μ', v', h, h.grows (fun d hd => by cases hd with | head => rfl | tail _ h => cases h)⟩

end HobbesCore
