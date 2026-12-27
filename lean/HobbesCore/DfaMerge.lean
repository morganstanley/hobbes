/-
The merging of equal states (`findEquivStates` and `removeEquivStates` in
`lib/hobbes/lang/pat/regex.C`).

After the subset construction the compiler merges states of the automaton
that cannot be told apart. It does not look for every such pair. It starts
with each state in a class of its own, and in each pass merges the classes
of two states that observe the same thing (accept for the same rows) and
whose joins, range for range, lead to the same classes as they stand; it
stops when a pass merges nothing. Then every state is replaced by the one
that names its class.

This file has why that is right, whatever the passes find. A relation
between states is a *bisimulation* if related states observe the same and
each character leads them to related states (or leads neither anywhere).
States a bisimulation relates do the same with every text (`bisim_out`);
what a pass does to a bisimulation leaves a bisimulation (`pass_bisim`), so
the classes at the end are one (`merged_bisim`); and the automaton with
every state replaced by one of its class does with each text what the
automaton did (`quot_out`).

It has the states and their joins as functions, not the vectors and range
maps of the C++, and it does not have the renumbering of the states that
are kept.
-/
import HobbesCore.RegexNfa

namespace HobbesCore.DfaMerge

/-- An automaton with at most one join from a state for a character:
where a character leads, and what a state observes. -/
structure Dfa (σ : Type) (ο : Type) where
  step : σ → Nat → Option σ
  obs : σ → ο

variable {σ ο : Type}

/-- Where a text leads from a state, if its characters all lead
somewhere. -/
def run (d : Dfa σ ο) : σ → List Nat → Option σ
  | s, [] => some s
  | s, c :: cs =>
    match d.step s c with
    | none => none
    | some s' => run d s' cs

/-- What is observed at the end of a text, if it leads anywhere. -/
def out (d : Dfa σ ο) (s : σ) (w : List Nat) : Option ο := (run d s w).map d.obs

/-- Two places a character may lead are related: neither is anywhere, or
both are states the relation relates. -/
def Rel (r : σ → σ → Prop) : Option σ → Option σ → Prop
  | none, none => True
  | some a, some b => r a b
  | _, _ => False

/-- Two states observe the same, and each character leads them to places
the relation relates. This is what `stateKey` compares, with the relation
the classes as they stand. -/
def Agrees (d : Dfa σ ο) (r : σ → σ → Prop) (s t : σ) : Prop :=
  d.obs s = d.obs t ∧ ∀ c, Rel r (d.step s c) (d.step t c)

/-- A relation whose related states agree up to the relation itself. -/
def Bisim (d : Dfa σ ο) (r : σ → σ → Prop) : Prop := ∀ s t, r s t → Agrees d r s t

theorem Rel.mono {r r' : σ → σ → Prop} (h : ∀ a b, r a b → r' a b) :
    ∀ {x y : Option σ}, Rel r x y → Rel r' x y
  | none, none, _ => trivial
  | some a, some b, hr => h a b hr
  | none, some _, hr => hr.elim
  | some _, none, hr => hr.elim

theorem Agrees.mono {d : Dfa σ ο} {r r' : σ → σ → Prop} (h : ∀ a b, r a b → r' a b) {s t : σ}
    (ha : Agrees d r s t) : Agrees d r' s t :=
  ⟨ha.1, fun c => Rel.mono h (ha.2 c)⟩

/-- **States a bisimulation relates do the same with every text.** -/
theorem bisim_out {d : Dfa σ ο} {r : σ → σ → Prop} (hb : Bisim d r) :
    ∀ (w : List Nat) (s t : σ), r s t → out d s w = out d t w
  | [], s, t, h => by
    simp only [out, run, Option.map_some]
    rw [(hb s t h).1]
  | c :: cs, s, t, h => by
    have hc := (hb s t h).2 c
    simp only [out, run]
    cases hs : d.step s c with
    | none =>
      cases ht : d.step t c with
      | none => rfl
      | some t' => rw [hs, ht] at hc; exact hc.elim
    | some s' =>
      cases ht : d.step t c with
      | none => rw [hs, ht] at hc; exact hc.elim
      | some t' =>
        rw [hs, ht] at hc
        exact bisim_out hb cs s' t' hc

/-- The classes a relation makes: the least relation that has it and is
reflexive, symmetric and transitive, as the union-find keeps. -/
inductive Eqv (r : σ → σ → Prop) : σ → σ → Prop where
  | base {a b : σ} : r a b → Eqv r a b
  | refl (a : σ) : Eqv r a a
  | symm {a b : σ} : Eqv r a b → Eqv r b a
  | trans {a b c : σ} : Eqv r a b → Eqv r b c → Eqv r a c

theorem Rel.refl {r : σ → σ → Prop} (h : ∀ a, r a a) : ∀ (x : Option σ), Rel r x x
  | none => trivial
  | some a => h a

theorem Rel.symm {r : σ → σ → Prop} (h : ∀ a b, r a b → r b a) :
    ∀ {x y : Option σ}, Rel r x y → Rel r y x
  | none, none, _ => trivial
  | some a, some b, hr => h a b hr
  | none, some _, hr => hr.elim
  | some _, none, hr => hr.elim

theorem Rel.trans {r : σ → σ → Prop} (h : ∀ a b c, r a b → r b c → r a c) :
    ∀ {x y z : Option σ}, Rel r x y → Rel r y z → Rel r x z
  | none, none, none, _, _ => trivial
  | some a, some b, some c, h1, h2 => h a b c h1 h2
  | none, none, some _, _, h2 => h2.elim
  | none, some _, _, h1, _ => h1.elim
  | some _, none, _, h1, _ => h1.elim
  | some _, some _, none, _, h2 => h2.elim

/-- The classes of a bisimulation are a bisimulation. -/
theorem eqv_bisim {d : Dfa σ ο} {r : σ → σ → Prop} (hb : Bisim d r) : Bisim d (Eqv r) := by
  intro s t h
  induction h with
  | base h => exact Agrees.mono (fun _ _ => Eqv.base) (hb _ _ h)
  | refl a => exact ⟨rfl, fun c => Rel.refl Eqv.refl _⟩
  | symm _ ih => exact ⟨ih.1.symm, fun c => Rel.symm (fun _ _ => Eqv.symm) (ih.2 c)⟩
  | trans _ _ ih1 ih2 =>
    exact ⟨ih1.1.trans ih2.1, fun c => Rel.trans (fun _ _ _ => Eqv.trans) (ih1.2 c) (ih2.2 c)⟩

/-- **A pass leaves a bisimulation.** Given classes that are a
bisimulation, merging the classes of pairs of states that agree up to those
classes gives classes that are a bisimulation, however many pairs and
whichever. -/
theorem pass_bisim {d : Dfa σ ο} {e p : σ → σ → Prop} (hb : Bisim d e)
    (hp : ∀ s t, p s t → Agrees d e s t) : Bisim d (Eqv (fun s t => e s t ∨ p s t)) := by
  apply eqv_bisim
  rintro s t (h | h)
  · exact Agrees.mono (fun _ _ => Or.inl) (hb s t h)
  · exact Agrees.mono (fun _ _ => Or.inl) (hp s t h)

/-- The classes `findEquivStates` can come to: each state alone, and what a
pass makes of such classes. -/
inductive Merged (d : Dfa σ ο) : (σ → σ → Prop) → Prop where
  | start : Merged d Eq
  | pass {e p : σ → σ → Prop} : Merged d e → (∀ s t, p s t → Agrees d e s t) →
      Merged d (Eqv (fun s t => e s t ∨ p s t))

/-- **The states `findEquivStates` merges do the same with every text.** -/
theorem merged_bisim {d : Dfa σ ο} {e : σ → σ → Prop} (h : Merged d e) : Bisim d e := by
  induction h with
  | start =>
    intro s t h
    subst h
    exact ⟨rfl, fun c => Rel.refl (fun _ => rfl) _⟩
  | pass _ hp ih => exact pass_bisim ih hp

theorem merged_out {d : Dfa σ ο} {e : σ → σ → Prop} (h : Merged d e) {s t : σ} (hst : e s t)
    (w : List Nat) : out d s w = out d t w :=
  bisim_out (merged_bisim h) w s t hst

/-- `removeEquivStates`, but for the renumbering: every join leads to the
state that names the class of the state it led to. -/
def quot (d : Dfa σ ο) (rep : σ → σ) : Dfa σ ο :=
  { step := fun s c => (d.step s c).map rep, obs := d.obs }

/-- **The automaton with its states merged does with each text what the
automaton did**: for classes that are a bisimulation and are symmetric and
transitive, with `rep` giving each state one of its class. -/
theorem quot_out {d : Dfa σ ο} {e : σ → σ → Prop} {rep : σ → σ} (hb : Bisim d e)
    (hs : ∀ a b, e a b → e b a) (ht : ∀ a b c, e a b → e b c → e a c) (hr : ∀ s, e s (rep s)) :
    ∀ (w : List Nat) (s t : σ), e s t → out (quot d rep) s w = out d t w
  | [], s, t, h => by
    simp only [out, run, Option.map_some]
    exact congrArg some (hb s t h).1
  | c :: cs, s, t, h => by
    have hc := (hb s t h).2 c
    simp only [out, run, quot]
    cases hs' : d.step s c with
    | none =>
      cases ht' : d.step t c with
      | none => rfl
      | some t' => rw [hs', ht'] at hc; exact hc.elim
    | some s' =>
      cases ht' : d.step t c with
      | none => rw [hs', ht'] at hc; exact hc.elim
      | some t' =>
        rw [hs', ht'] at hc
        exact quot_out hb hs ht hr cs (rep s') t' (ht _ _ _ (hs _ _ (hr s')) hc)

/-- The classes `findEquivStates` comes to are reflexive, symmetric and
transitive. -/
theorem merged_equiv {d : Dfa σ ο} {e : σ → σ → Prop} (h : Merged d e) :
    (∀ a, e a a) ∧ (∀ a b, e a b → e b a) ∧ (∀ a b c, e a b → e b c → e a c) := by
  cases h with
  | start => exact ⟨fun _ => rfl, fun _ _ h => h.symm, fun _ _ _ h1 h2 => h1.trans h2⟩
  | pass _ _ => exact ⟨Eqv.refl, fun _ _ => Eqv.symm, fun _ _ _ => Eqv.trans⟩

/-- **Merged as `findEquivStates` merges and `removeEquivStates` replaces,
the automaton does with each text what it did.** -/
theorem merged_quot_out {d : Dfa σ ο} {e : σ → σ → Prop} {rep : σ → σ} (h : Merged d e)
    (hr : ∀ s, e s (rep s)) (s : σ) (w : List Nat) : out (quot d rep) s w = out d s w := by
  obtain ⟨r, sy, tr⟩ := merged_equiv h
  exact quot_out (merged_bisim h) sy tr hr w s s (r s)

open HobbesCore.Regex in
/-- The subset construction of `RegexNfa.lean` as such an automaton: a
state is a set of states of the first automaton, a character leads to the
set `dstep` gives, and a state observes the rows it accepts for. (Where the
compiler has no join for a character, this leads to the empty set, which
accepts for no row and leads only to itself.) -/
def subset (n : Nfa) : Dfa (Nat → Prop) (Nat → Prop) :=
  { step := fun x c => some (dstep n x c), obs := fun x => rows n x }

open HobbesCore.Regex in
theorem run_subset (n : Nfa) : ∀ (w : List Nat) (x : Nat → Prop),
    run (subset n) x w = some (drun n x w)
  | [], _ => rfl
  | c :: cs, x => by
    simp only [run, subset, drun]
    exact run_subset n cs (dstep n x c)

open HobbesCore.Regex in
/-- **After the merging, the automaton of a column still accepts for a row
exactly the texts the row's expression matches.** -/
theorem merged_rows (rs : List Re) {e : (Nat → Prop) → (Nat → Prop) → Prop}
    {rep : (Nat → Prop) → (Nat → Prop)} (h : Merged (subset (build rs)) e)
    (hr : ∀ s, e s (rep s)) (w : List Nat) :
    ∃ x, out (quot (subset (build rs)) rep) (eclose (build rs) (· = 0)) w = some x ∧
      ∀ i, x i ↔ ∃ r, rs[i]? = some r ∧ Matches r w := by
  refine ⟨rows (build rs) (drun (build rs) (eclose (build rs) (· = 0)) w), ?_, ?_⟩
  · rw [merged_quot_out h hr]
    simp only [out, run_subset, Option.map_some]
    rfl
  · intro i
    exact rows_iff rs i w

end HobbesCore.DfaMerge
