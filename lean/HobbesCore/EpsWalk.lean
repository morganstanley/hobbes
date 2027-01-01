/-
The walk by which `regex.C` finds the closure over joins by nothing
(`findEpsClosure`).

The compiler does not close each state by itself. It walks the joins by
nothing depth first, giving each state the order it was reached in
(`index`) and the earliest order reachable from it among the states still
open (`low`), and when a state has been walked with `low` its own `index`,
the states opened since are a component: they all lead to each other. The
component is given one closure, its members and the closures of the
finished states its members are joined to. The walk keeps the states it is
in the middle of in a list of its own and not on the stack.

`Walk.step` is one turn of that loop, and `walkRun` the loop.
`walk_closure` says that what it gives each state, when it stops, is the set
of states the state leads to by joins by nothing: the closure
`RegexNfa.lean` runs the automaton with (`eclose`, `closeAux`).

`closure_by_components` (`RegexNfa.lean`) says that a closure made a
component at a time is the closure, given components whose members lead to
each other and an order that has a component after those it is joined to.
The walk's components are such (`Frame.pre` is the first, the finished
states' closures being right before a component is made is the second), but
the proof here does not go by that theorem: that each finished state's
closure is right is kept as the walk goes (`GInv.cl`), which is what the
order was for.

`walk_stops` says that the loop stops, within a turn to enter each state, a
turn to leave it and a turn for each join, for an automaton whose joins are
all to states of it; so `walk_total` has the closures for every such
automaton.

What is not here: the compiler's count of the states it puts into closures
(`maxEpsClosureStates`), past which it refuses the expression. It counts a
finished closure once for each component that takes it in, by which closure
it is and not by what it holds, and the model's closures are lists with no
such identity.
-/
import HobbesCore.RegexNfa

namespace HobbesCore.Regex

/-- A function with one value changed. -/
def setF {α : Type} (f : Nat → α) (k : Nat) (x : α) : Nat → α := fun i => if i = k then x else f i

theorem setF_self {α : Type} (f : Nat → α) (k : Nat) (x : α) : setF f k x k = x := by
  simp [setF]

theorem setF_ne {α : Type} (f : Nat → α) {k i : Nat} (x : α) (h : i ≠ k) : setF f k x i = f i := by
  simp [setF, h]

/-- Where the walk is: `index` and `low` as the compiler has them, the
closure of each finished state (`ec`), the states reached and not finished,
latest first (`opn`), the states being walked, latest first, each with the
joins it has still to follow (`walk`), and how many states were reached. -/
structure Walk where
  index : Nat → Option Nat
  low : Nat → Nat
  ec : Nat → Option (List Nat)
  opn : List Nat
  walk : List (Nat × List Nat)
  reached : Nat

def Walk.init : Walk := ⟨fun _ => none, fun _ => 0, fun _ => none, [], [], 0⟩

/-- `enter`: a state is reached. -/
def Walk.enter (n : Nfa) (w : Walk) (s : Nat) : Walk :=
  { w with
    index := setF w.index s (some w.reached)
    low := setF w.low s w.reached
    opn := s :: w.opn
    walk := (s, epsSucc n s) :: w.walk
    reached := w.reached + 1 }

/-- The states opened since `s`, and `s`. -/
def upTo (s : Nat) : List Nat → List Nat
  | [] => []
  | x :: xs => if x = s then [x] else x :: upTo s xs

/-- The states opened before `s`. -/
def after (s : Nat) : List Nat → List Nat
  | [] => []
  | x :: xs => if x = s then xs else after s xs

/-- The closure a component is given: its members, and the closure of each
finished state a member is joined to. -/
def closureOf (n : Nfa) (ec : Nat → Option (List Nat)) (comp : List Nat) : List Nat :=
  comp ++ comp.flatMap (fun m => (epsSucc n m).flatMap (fun t => (ec t).getD []))

/-- `low` after the walk of `s` is over: the state before it, where there is
one, takes the lesser of its own and `s`'s. -/
def backLow (low : Nat → Nat) (s : Nat) : List (Nat × List Nat) → Nat → Nat
  | [] => low
  | (p, _) :: _ => setF low p (min (low p) (low s))

/-- One turn of the loop. `none` where the walk is over. -/
def Walk.step (n : Nfa) (w : Walk) : Option Walk :=
  match w.walk with
  | [] =>
    match firstAcc (fun s => (w.index s).isNone) n.size 0 with
    | some s0 => some (w.enter n s0)
    | none => none
  | (s, t :: ts) :: rest =>
    match w.index t with
    | none => some (Walk.enter n { w with walk := (s, ts) :: rest } t)
    | some it =>
      match w.ec t with
      | none => some { w with walk := (s, ts) :: rest, low := setF w.low s (min (w.low s) it) }
      | some _ => some { w with walk := (s, ts) :: rest }
  | (s, []) :: rest =>
    let low1 := backLow w.low s rest
    if w.index s = some (low1 s) then
      some { w with
        walk := rest
        low := low1
        ec := fun q => if q ∈ upTo s w.opn then some (closureOf n w.ec (upTo s w.opn)) else w.ec q
        opn := after s w.opn }
    else some { w with walk := rest, low := low1 }

/-- The loop, for at most so many turns. -/
def walkRun (n : Nfa) : Nat → Walk → Option Walk
  | 0, _ => none
  | f + 1, w =>
    match w.step n with
    | none => some w
    | some w' => walkRun n f w'

/-- The closures the walk gives, where it stops within `fuel` turns. -/
def epsClosures (n : Nfa) (fuel : Nat) : Option (Nat → Option (List Nat)) :=
  (walkRun n fuel Walk.init).map (·.ec)

/-! ### What holds as the walk goes -/

theorem eps_trans {n : Nfa} {p q t : Nat} (h1 : Path n p [] q) (h2 : Path n q [] t) :
    Path n p [] t := by
  simpa using Path.trans h1 h2

theorem eps_edge {n : Nfa} {p q : Nat} (h : (p, q) ∈ n.eps) : Path n p [] q :=
  Path.eps h (Path.nil q)

/-- The order a state was reached in. -/
def ixOf (index : Nat → Option Nat) (s : Nat) : Nat := (index s).getD 0

theorem ixOf_some {index : Nat → Option Nat} {s i : Nat} (h : index s = some i) :
    ixOf index s = i := by
  simp [ixOf, h]

theorem ixOf_setF_self (index : Nat → Option Nat) (t r : Nat) :
    ixOf (setF index t (some r)) t = r := by
  simp [ixOf, setF]

theorem ixOf_setF_ne (index : Nat → Option Nat) {t x : Nat} (v : Option Nat) (h : x ≠ t) :
    ixOf (setF index t v) x = ixOf index x := by
  simp [ixOf, setF, h]

/-- A state has a closure. -/
def Fin (ec : Nat → Option (List Nat)) (t : Nat) : Prop := ∃ c, ec t = some c

/-- What holds of the states apart from the walk: a reached state is open
or finished and not both, the open states are in the order they were
reached in, and **a finished state's closure is the states it leads to by
joins by nothing.** -/
structure GInv (n : Nfa) (index : Nat → Option Nat) (ec : Nat → Option (List Nat))
    (O : List Nat) (reached : Nat) : Prop where
  lt : ∀ s i, index s = some i → i < reached
  opn : ∀ s, s ∈ O → (∃ i, index s = some i) ∧ ec s = none
  vis : ∀ s i, index s = some i → s ∈ O ∨ Fin ec s
  sorted : O.Pairwise (fun a b => ixOf index b < ixOf index a)
  cl : ∀ s c, ec s = some c → ∀ q, q ∈ c ↔ Path n s [] q
  fin : ∀ s c, ec s = some c → ∃ i, index s = some i

/-- A join the walk is done with, for a state whose walk is under `s`: it
leads to a finished state, or to an open one no earlier than `low s`. -/
def Done (low ix : Nat → Nat) (fin : Nat → Prop) (O : List Nat) (s t : Nat) : Prop :=
  fin t ∨ (t ∈ O ∧ low s ≤ ix t)

theorem Done.mono {low low' ix : Nat → Nat} {fin : Nat → Prop} {O : List Nat} {s s' t : Nat}
    (h : low' s' ≤ low s) (hd : Done low ix fin O s t) : Done low' ix fin O s' t := by
  rcases hd with hd | ⟨h1, h2⟩
  · exact .inl hd
  · exact .inr ⟨h1, Nat.le_trans h h2⟩

/-- A state being walked, `s`, with the joins it has still to follow `ts`
and the states opened since it `pre`. `low s` is the order of an open state
`s` leads to; each join of `s` is still to follow or done with; and each
state opened since leads to `s`, is led to by it, and has all its joins done
with. -/
structure Frame (n : Nfa) (low ix : Nat → Nat) (fin : Nat → Prop) (O : List Nat) (s : Nat)
    (ts pre : List Nat) : Prop where
  le : low s ≤ ix s
  wit : ∃ y, y ∈ O ∧ ix y = low s ∧ Path n s [] y
  sub : ∀ t, t ∈ ts → (s, t) ∈ n.eps
  out : ∀ t, (s, t) ∈ n.eps → t ∈ ts ∨ Done low ix fin O s t
  pre : ∀ x, x ∈ pre → Path n x [] s ∧ Path n s [] x ∧ ∀ t, (x, t) ∈ n.eps → Done low ix fin O s t

/-- A state being walked was reached by a join from the one before it. -/
def Link (n : Nfa) (rest : List (Nat × List Nat)) (s : Nat) : Prop :=
  match rest with
  | [] => True
  | (p, _) :: _ => (p, s) ∈ n.eps

/-- The open states are the states being walked, each after the states
opened since it. -/
def Seg (n : Nfa) (low ix : Nat → Nat) (fin : Nat → Prop) (O : List Nat) :
    List (Nat × List Nat) → List Nat → Prop
  | [], o => o = []
  | (s, ts) :: rest, o => ∃ pre post, o = pre ++ s :: post ∧ Frame n low ix fin O s ts pre ∧
      Link n rest s ∧ Seg n low ix fin O rest post

theorem Frame.congr {n : Nfa} {low low' ix ix' : Nat → Nat} {fin fin' : Nat → Prop}
    {O O' : List Nat} {s : Nat} {ts pre : List Nat}
    (hix : ∀ x, x ∈ O → ix' x = ix x) (hs : low' s = low s) (hsO : s ∈ O)
    (hO : ∀ x, x ∈ O → x ∈ O' ∨ (fin' x ∧ ix s < ix x)) (hfin : ∀ t, fin t → fin' t)
    (h : Frame n low ix fin O s ts pre) : Frame n low' ix' fin' O' s ts pre := by
  have hd : ∀ t, Done low ix fin O s t → Done low' ix' fin' O' s t := by
    rintro t (hf | ⟨hm, hle⟩)
    · exact .inl (hfin t hf)
    · rcases hO t hm with h' | ⟨hf, _⟩
      · exact .inr ⟨h', by rw [hs, hix t hm]; exact hle⟩
      · exact .inl hf
  refine ⟨by rw [hs, hix s hsO]; exact h.le, ?_, h.sub, ?_, ?_⟩
  · obtain ⟨y, hy, hiy, hp⟩ := h.wit
    rcases hO y hy with h' | ⟨_, hlt⟩
    · exact ⟨y, h', by rw [hix y hy, hs]; exact hiy, hp⟩
    · have := h.le
      omega
  · intro t ht
    exact (h.out t ht).imp id (hd t)
  · intro x hx
    obtain ⟨a, b, c⟩ := h.pre x hx
    exact ⟨a, b, fun t ht => hd t (c t ht)⟩

theorem Seg.congr {n : Nfa} {low low' ix ix' : Nat → Nat} {fin fin' : Nat → Prop}
    {O O' : List Nat} (hix : ∀ x, x ∈ O → ix' x = ix x) (hfin : ∀ t, fin t → fin' t) :
    ∀ (wk : List (Nat × List Nat)) (o : List Nat), (∀ x, x ∈ o → low' x = low x) →
      (∀ x, x ∈ O → x ∈ O' ∨ (fin' x ∧ ∀ f, f ∈ o → ix f < ix x)) → (∀ x, x ∈ o → x ∈ O) →
      Seg n low ix fin O wk o → Seg n low' ix' fin' O' wk o
  | [], _, _, _, _, h => h
  | (s, ts) :: rest, o, hlow, hO, hsub, h => by
    obtain ⟨pre, post, ho, fr, lk, sg⟩ := h
    have hs : s ∈ o := by rw [ho]; simp
    have hpost : ∀ x, x ∈ post → x ∈ o := fun x hx => by rw [ho]; simp [hx]
    exact ⟨pre, post, ho,
      fr.congr hix (hlow s hs) (hsub s hs) (fun x hx => (hO x hx).imp id
        (fun h => ⟨h.1, h.2 s hs⟩)) hfin, lk,
      Seg.congr hix hfin rest post (fun x hx => hlow x (hpost x hx))
        (fun x hx => (hO x hx).imp id (fun h => ⟨h.1, fun f hf => h.2 f (hpost f hf)⟩))
        (fun x hx => hsub x (hpost x hx)) sg⟩

/-- A join followed, or found to lead to a state that needs no following. -/
theorem Seg.drop {n : Nfa} {low ix : Nat → Nat} {fin : Nat → Prop} {O : List Nat} {s t : Nat}
    {ts : List Nat} {rest : List (Nat × List Nat)} {o : List Nat}
    (h : Seg n low ix fin O ((s, t :: ts) :: rest) o) (hd : Done low ix fin O s t) :
    Seg n low ix fin O ((s, ts) :: rest) o := by
  obtain ⟨pre, post, ho, fr, lk, sg⟩ := h
  refine ⟨pre, post, ho, ⟨fr.le, fr.wit, fun u hu => fr.sub u (List.mem_cons_of_mem _ hu), ?_,
    fr.pre⟩, lk, sg⟩
  intro u hu
  rcases fr.out u hu with h1 | h1
  · rcases List.mem_cons.mp h1 with rfl | h2
    · exact .inr hd
    · exact .inl h2
  · exact .inr h1

/-- Every open state leads to the state being walked last. -/
theorem Seg.reach_head {n : Nfa} {low ix : Nat → Nat} {fin : Nat → Prop} {O : List Nat} :
    ∀ (rest : List (Nat × List Nat)) (p : Nat) (ps : List Nat) (o : List Nat) (y : Nat),
      Seg n low ix fin O ((p, ps) :: rest) o → y ∈ o → Path n y [] p
  | rest, p, ps, o, y, h, hy => by
    obtain ⟨pre, post, ho, fr, lk, sg⟩ := h
    rw [ho] at hy
    rcases List.mem_append.mp hy with h1 | h1
    · exact (fr.pre y h1).1
    · rcases List.mem_cons.mp h1 with rfl | h2
      · exact Path.nil _
      · cases rest with
        | nil =>
          have : post = [] := sg
          rw [this] at h2
          cases h2
        | cons f rest' =>
          obtain ⟨p2, ps2⟩ := f
          exact eps_trans (Seg.reach_head rest' p2 ps2 post y sg h2) (eps_edge lk)

theorem upTo_append (s : Nat) : ∀ (pre post : List Nat), s ∉ pre →
    upTo s (pre ++ s :: post) = pre ++ [s]
  | [], post, _ => by simp [upTo]
  | x :: pre, post, h => by
    have hx : x ≠ s := fun e => h (by simp [e])
    have h' : s ∉ pre := fun e => h (List.mem_cons_of_mem _ e)
    simp [upTo, hx, upTo_append s pre post h']

theorem after_append (s : Nat) : ∀ (pre post : List Nat), s ∉ pre →
    after s (pre ++ s :: post) = post
  | [], post, _ => by simp [after]
  | x :: pre, post, h => by
    have hx : x ≠ s := fun e => h (by simp [e])
    have h' : s ∉ pre := fun e => h (List.mem_cons_of_mem _ e)
    simp [after, hx, after_append s pre post h']

/-- The open states either side of one of them. -/
theorem sorted_split {ix : Nat → Nat} {pre post : List Nat} {s : Nat}
    (h : (pre ++ s :: post).Pairwise (fun a b => ix b < ix a)) :
    (∀ x, x ∈ pre → ix s < ix x) ∧ (∀ x, x ∈ post → ix x < ix s) ∧
      (∀ x, x ∈ pre → ∀ y, y ∈ post → ix y < ix x) ∧
      post.Pairwise (fun a b => ix b < ix a) := by
  rw [List.pairwise_append] at h
  obtain ⟨_, h2, h3⟩ := h
  rw [List.pairwise_cons] at h2
  exact ⟨fun x hx => h3 x hx s (by simp), h2.1,
    fun x hx y hy => h3 x hx y (List.mem_cons_of_mem _ hy), h2.2⟩

theorem mem_closureOf {n : Nfa} {ec : Nat → Option (List Nat)} {comp : List Nat} {q : Nat} :
    q ∈ closureOf n ec comp ↔
      q ∈ comp ∨ ∃ m t c, m ∈ comp ∧ (m, t) ∈ n.eps ∧ ec t = some c ∧ q ∈ c := by
  simp only [closureOf, List.mem_append, List.mem_flatMap]
  constructor
  · rintro (h | ⟨m, hm, t, ht, hq⟩)
    · exact .inl h
    · cases hc : ec t with
      | none => rw [hc] at hq; cases hq
      | some c =>
        rw [hc] at hq
        exact .inr ⟨m, t, c, hm, mem_epsSucc.mp ht, hc, hq⟩
  · rintro (h | ⟨m, t, c, hm, ht, hc, hq⟩)
    · exact .inl h
    · exact .inr ⟨m, hm, t, mem_epsSucc.mpr ht, by rw [hc]; exact hq⟩

/-- What holds as the walk goes. -/
structure WInv (n : Nfa) (w : Walk) : Prop where
  g : GInv n w.index w.ec w.opn w.reached
  seg : Seg n w.low (ixOf w.index) (Fin w.ec) w.opn w.walk w.opn

theorem WInv.init (n : Nfa) : WInv n Walk.init := by
  refine ⟨⟨?_, ?_, ?_, List.Pairwise.nil, ?_, ?_⟩, rfl⟩
  · intro _ _ h; cases h
  · intro _ h; cases h
  · intro _ _ h; cases h
  · intro _ _ h; cases h
  · intro _ _ h; cases h

/-- A state is reached: what holds apart from the walk. -/
theorem GInv.enter {n : Nfa} {index : Nat → Option Nat} {ec : Nat → Option (List Nat)}
    {opn : List Nat} {r t : Nat} (h : GInv n index ec opn r) (ht : index t = none) :
    GInv n (setF index t (some r)) ec (t :: opn) (r + 1) := by
  have hne : ∀ s, s ∈ opn → s ≠ t := by
    intro s hs e
    obtain ⟨⟨i, hi⟩, _⟩ := h.opn s hs
    rw [e, ht] at hi
    cases hi
  have hect : ec t = none := by
    cases hc : ec t with
    | none => rfl
    | some c =>
      obtain ⟨i, hi⟩ := h.fin t c hc
      rw [ht] at hi
      cases hi
  refine ⟨?_, ?_, ?_, ?_, h.cl, ?_⟩
  · intro s i hs
    by_cases e : s = t
    · rw [e, setF_self] at hs
      cases hs
      exact Nat.lt_succ_self _
    · rw [setF_ne _ _ e] at hs
      exact Nat.lt_succ_of_lt (h.lt s i hs)
  · intro s hs
    rcases List.mem_cons.mp hs with rfl | hs
    · exact ⟨⟨r, setF_self _ _ _⟩, hect⟩
    · obtain ⟨⟨i, hi⟩, he⟩ := h.opn s hs
      exact ⟨⟨i, by rw [setF_ne _ _ (hne s hs)]; exact hi⟩, he⟩
  · intro s i hs
    by_cases e : s = t
    · exact .inl (by simp [e])
    · rw [setF_ne _ _ e] at hs
      exact (h.vis s i hs).imp (List.mem_cons_of_mem _) id
  · rw [List.pairwise_cons]
    refine ⟨fun b hb => ?_, ?_⟩
    · obtain ⟨⟨i, hi⟩, _⟩ := h.opn b hb
      rw [ixOf_setF_self, ixOf_setF_ne _ _ (hne b hb), ixOf_some hi]
      exact h.lt b i hi
    · refine List.Pairwise.imp_of_mem (fun {a b} ha hb hab => ?_) h.sorted
      rw [ixOf_setF_ne _ _ (hne a ha), ixOf_setF_ne _ _ (hne b hb)]
      exact hab
  · intro s c hs
    obtain ⟨i, hi⟩ := h.fin s c hs
    have e : s ≠ t := fun e => by rw [e, ht] at hi; cases hi
    exact ⟨i, by rw [setF_ne _ _ e]; exact hi⟩

/-- A state is reached: the walk, as it was, in the new store of orders. -/
theorem Seg.enter {n : Nfa} {index : Nat → Option Nat} {ec : Nat → Option (List Nat)}
    {opn : List Nat} {r t : Nat} {low : Nat → Nat} (h : GInv n index ec opn r)
    (ht : index t = none) {wk : List (Nat × List Nat)}
    (sg : Seg n low (ixOf index) (Fin ec) opn wk opn) :
    Seg n (setF low t r) (ixOf (setF index t (some r))) (Fin ec) (t :: opn) wk opn := by
  have hne : ∀ s, s ∈ opn → s ≠ t := by
    intro s hs e
    obtain ⟨⟨i, hi⟩, _⟩ := h.opn s hs
    rw [e, ht] at hi
    cases hi
  exact Seg.congr (fun x hx => ixOf_setF_ne _ _ (hne x hx)) (fun _ h => h) wk opn
    (fun x hx => setF_ne _ _ (hne x hx)) (fun x hx => .inl (List.mem_cons_of_mem _ hx))
    (fun _ h => h) sg

/-- The state reached is being walked, with every join still to follow. -/
theorem Frame.entered {n : Nfa} {index : Nat → Option Nat} {ec : Nat → Option (List Nat)}
    {opn : List Nat} {r t : Nat} {low : Nat → Nat} :
    Frame n (setF low t r) (ixOf (setF index t (some r))) (Fin ec) (t :: opn) t (epsSucc n t) [] :=
  ⟨by rw [setF_self, ixOf_setF_self]; exact Nat.le_refl _,
    ⟨t, by simp, by rw [setF_self, ixOf_setF_self], Path.nil t⟩,
    fun _ h => mem_epsSucc.mp h, fun _ h => .inl (mem_epsSucc.mpr h), fun _ h => by cases h⟩

theorem WInv.step {n : Nfa} {w w' : Walk} (h : WInv n w) (hs : w.step n = some w') :
    WInv n w' := by
  obtain ⟨g, seg⟩ := h
  cases hw : w.walk with
  | nil =>
    rw [hw] at seg
    simp only [Walk.step, hw] at hs
    cases hf : firstAcc (fun s => (w.index s).isNone) n.size 0 with
    | none => rw [hf] at hs; cases hs
    | some s0 =>
      rw [hf] at hs
      cases hs
      have ht : w.index s0 = none := by
        have := (firstAcc_some _ _ _ hf).1
        simpa using this
      have ho : w.opn = [] := seg
      refine ⟨g.enter ht, ?_⟩
      show Seg n _ _ _ (s0 :: w.opn) ((s0, epsSucc n s0) :: w.walk) (s0 :: w.opn)
      rw [hw, ho]
      exact ⟨[], [], rfl, Frame.entered, trivial, rfl⟩
  | cons f rest =>
    obtain ⟨s, tss⟩ := f
    rw [hw] at seg
    cases tss with
    | cons t ts =>
      simp only [Walk.step, hw] at hs
      obtain ⟨pre, post, ho, fr, lk, sg⟩ := seg
      have hsO : s ∈ w.opn := by rw [ho]; simp
      obtain ⟨⟨is, his⟩, _⟩ := g.opn s hsO
      cases hi : w.index t with
      | none =>
        rw [hi] at hs
        cases hs
        refine ⟨g.enter hi, ?_⟩
        show Seg n _ _ _ (t :: w.opn) ((t, epsSucc n t) :: (s, ts) :: rest) (t :: w.opn)
        have hst : s ≠ t := fun e => by rw [e, hi] at his; cases his
        have sg0 : Seg n w.low (ixOf w.index) (Fin w.ec) w.opn ((s, t :: ts) :: rest) w.opn :=
          ⟨pre, post, ho, fr, lk, sg⟩
        have sg1 := Seg.enter (low := w.low) g hi sg0
        have hd : Done (setF w.low t w.reached) (ixOf (setF w.index t (some w.reached))) (Fin w.ec)
            (t :: w.opn) s t := by
          refine .inr ⟨by simp, ?_⟩
          rw [setF_ne _ _ hst, ixOf_setF_self]
          have h1 := fr.le
          rw [ixOf_some his] at h1
          have h2 := g.lt s is his
          omega
        exact ⟨[], w.opn, rfl, Frame.entered, fr.sub t (by simp), sg1.drop hd⟩
      | some it =>
        rw [hi] at hs
        cases he : w.ec t with
        | some c =>
          rw [he] at hs
          cases hs
          exact ⟨g, Seg.drop (t := t) ⟨pre, post, ho, fr, lk, sg⟩ (.inl ⟨c, he⟩)⟩
        | none =>
          rw [he] at hs
          cases hs
          refine ⟨g, ?_⟩
          show Seg n (setF w.low s (min (w.low s) it)) (ixOf w.index) (Fin w.ec) w.opn
            ((s, ts) :: rest) w.opn
          have htO : t ∈ w.opn := by
            rcases g.vis t it hi with h1 | ⟨c, hc⟩
            · exact h1
            · rw [he] at hc; cases hc
          have hsp := sorted_split (ho ▸ g.sorted)
          have hpost : ∀ x, x ∈ post → x ∈ w.opn := fun x hx => by rw [ho]; simp [hx]
          have hle : setF w.low s (min (w.low s) it) s ≤ w.low s := by
            rw [setF_self]; exact Nat.min_le_left _ _
          refine ⟨pre, post, ho, ⟨?_, ?_, fun u hu => fr.sub u (List.mem_cons_of_mem _ hu), ?_, ?_⟩,
            lk, ?_⟩
          · exact Nat.le_trans hle fr.le
          · by_cases hlt : it < w.low s
            · refine ⟨t, htO, ?_, eps_edge (fr.sub t (by simp))⟩
              rw [setF_self, ixOf_some hi, Nat.min_def]
              have : ¬ w.low s ≤ it := by omega
              simp [this]
            · obtain ⟨y, hy, hiy, hp⟩ := fr.wit
              refine ⟨y, hy, ?_, hp⟩
              rw [setF_self, hiy, Nat.min_def]
              have : w.low s ≤ it := by omega
              simp [this]
          · intro u hu
            rcases fr.out u hu with h1 | h1
            · rcases List.mem_cons.mp h1 with rfl | h2
              · refine .inr (.inr ⟨htO, ?_⟩)
                rw [setF_self, ixOf_some hi]
                exact Nat.min_le_right _ _
              · exact .inl h2
            · exact .inr (h1.mono hle)
          · intro x hx
            obtain ⟨a, b, c⟩ := fr.pre x hx
            exact ⟨a, b, fun u hu => (c u hu).mono hle⟩
          · refine Seg.congr (fun _ _ => rfl) (fun _ h => h) rest post (fun x hx => ?_)
              (fun x hx => .inl hx) hpost sg
            have : x ≠ s := fun e => by
              have := hsp.2.1 x hx
              rw [e] at this
              exact Nat.lt_irrefl _ this
            exact setF_ne _ _ this
    | nil =>
      obtain ⟨pre, post, ho, fr, lk, sg⟩ := seg
      have hsO : s ∈ w.opn := by rw [ho]; simp
      obtain ⟨⟨is, his⟩, _⟩ := g.opn s hsO
      have hsp := sorted_split (ho ▸ g.sorted)
      have hpost : ∀ x, x ∈ post → x ∈ w.opn := fun x hx => by rw [ho]; simp [hx]
      have hspre : s ∉ pre := fun e => Nat.lt_irrefl _ (hsp.1 s e)
      have hspost : s ∉ post := fun e => Nat.lt_irrefl _ (hsp.2.1 s e)
      have hdone : ∀ u, (s, u) ∈ n.eps → Done w.low (ixOf w.index) (Fin w.ec) w.opn s u := by
        intro u hu
        rcases fr.out u hu with h1 | h1
        · cases h1
        · exact h1
      -- what `low` is after the walk is back at the state before
      obtain ⟨low1, hlow1⟩ : ∃ low1 : Nat → Nat, low1 = backLow w.low s rest := ⟨_, rfl⟩
      have hl1s : low1 s = w.low s := by
        rw [hlow1]
        cases rest with
        | nil => rfl
        | cons f rest' =>
          obtain ⟨p, ps⟩ := f
          obtain ⟨pre2, post2, ho2, _, _, _⟩ := sg
          have : s ≠ p := fun e => hspost (by rw [ho2, e]; simp)
          exact setF_ne _ _ this
      simp only [Walk.step, hw] at hs
      rw [← hlow1, hl1s] at hs
      by_cases hroot : w.index s = some (w.low s)
      · -- the states opened since `s` are a component
        rw [if_pos hroot] at hs
        cases hs
        have hixs : ixOf w.index s = w.low s := ixOf_some hroot
        have hup : upTo s w.opn = pre ++ [s] := by rw [ho]; exact upTo_append s pre post hspre
        have haf : after s w.opn = post := by rw [ho]; exact after_append s pre post hspre
        have hcomp : ∀ x, x ∈ pre ++ [s] → x ∈ w.opn := fun x hx => by
          rw [ho]
          rcases List.mem_append.mp hx with h1 | h1
          · simp [h1]
          · simp at h1; simp [h1]
        have hnotpost : ∀ x, x ∈ pre ++ [s] → x ∉ post := by
          intro x hx hp
          have h1 := hsp.2.1 x hp
          rcases List.mem_append.mp hx with h2 | h2
          · have := hsp.1 x h2; omega
          · simp at h2; rw [h2] at h1; exact Nat.lt_irrefl _ h1
        have hK : ∀ x, x ∈ pre ++ [s] → Path n x [] s ∧ Path n s [] x ∧
            ∀ u, (x, u) ∈ n.eps → Done w.low (ixOf w.index) (Fin w.ec) w.opn s u := by
          intro x hx
          rcases List.mem_append.mp hx with h1 | h1
          · exact fr.pre x h1
          · simp at h1
            subst h1
            exact ⟨Path.nil _, Path.nil _, hdone⟩
        have hlowpost : ∀ x, x ∈ post → low1 x = w.low x := by
          intro x hx
          rw [hlow1]
          cases rest with
          | nil => rfl
          | cons f rest' =>
            obtain ⟨p, ps⟩ := f
            obtain ⟨pre2, post2, ho2, fr2, _, _⟩ := sg
            show setF w.low p (min (w.low p) (w.low s)) x = w.low x
            by_cases e : x = p
            · subst e
              rw [setF_self, Nat.min_def]
              have h1 := fr2.le
              have h2 := hsp.2.1 x hx
              have : w.low x ≤ w.low s := by omega
              simp [this]
            · exact setF_ne _ _ e
        show WInv n ⟨w.index, low1, fun q => if q ∈ upTo s w.opn then
          some (closureOf n w.ec (upTo s w.opn)) else w.ec q, after s w.opn, rest, w.reached⟩
        rw [hup, haf]
        refine ⟨⟨g.lt, ?_, ?_, hsp.2.2.2, ?_, ?_⟩, ?_⟩
        · intro x hx
          obtain ⟨a, b⟩ := g.opn x (hpost x hx)
          refine ⟨a, ?_⟩
          show (if x ∈ pre ++ [s] then _ else w.ec x) = none
          rw [if_neg (fun e => hnotpost x e hx)]
          exact b
        · intro x i hx
          by_cases hc : x ∈ pre ++ [s]
          · exact .inr ⟨_, if_pos hc⟩
          · rcases g.vis x i hx with h1 | ⟨c, h1⟩
            · rw [ho] at h1
              rcases List.mem_append.mp h1 with h2 | h2
              · exact (hc (List.mem_append.mpr (.inl h2))).elim
              · rcases List.mem_cons.mp h2 with h3 | h3
                · exact (hc (by simp [h3])).elim
                · exact .inl h3
            · exact .inr ⟨c, by show (if x ∈ pre ++ [s] then _ else w.ec x) = _; rw [if_neg hc]; exact h1⟩
        · intro x c hx q
          have hx' : (if x ∈ pre ++ [s] then some (closureOf n w.ec (pre ++ [s])) else w.ec x) =
              some c := hx
          by_cases hc : x ∈ pre ++ [s]
          · rw [if_pos hc] at hx'
            cases hx'
            constructor
            · intro hq
              rcases mem_closureOf.mp hq with h1 | ⟨m, t, c, hm, ht, hec, hqc⟩
              · exact eps_trans (hK x hc).1 (hK q h1).2.1
              · exact eps_trans (hK x hc).1 (eps_trans (hK m hm).2.1
                  (Path.eps ht ((g.cl t c hec q).mp hqc)))
            · intro hp
              refine closed_path (v := closureOf n w.ec (pre ++ [s])) ?_ hp rfl
                (mem_closureOf.mpr (.inl hc))
              intro p' hp' q' he
              rcases mem_closureOf.mp hp' with h1 | ⟨m, t, c, hm, ht, hec, hpc⟩
              · rcases (hK p' h1).2.2 q' he with ⟨c, hfc⟩ | ⟨hqO, hle⟩
                · exact mem_closureOf.mpr (.inr ⟨p', q', c, h1, he, hfc,
                    (g.cl q' c hfc q').mpr (Path.nil _)⟩)
                · refine mem_closureOf.mpr (.inl ?_)
                  rw [ho] at hqO
                  rcases List.mem_append.mp hqO with h2 | h2
                  · exact List.mem_append.mpr (.inl h2)
                  · rcases List.mem_cons.mp h2 with h3 | h3
                    · simp [h3]
                    · have := hsp.2.1 q' h3
                      omega
              · exact mem_closureOf.mpr (.inr ⟨m, t, c, hm, ht, hec,
                  (g.cl t c hec q').mpr (eps_trans ((g.cl t c hec p').mp hpc) (eps_edge he))⟩)
          · rw [if_neg hc] at hx'
            exact g.cl x c hx' q
        · intro x c hx
          have hx' : (if x ∈ pre ++ [s] then some (closureOf n w.ec (pre ++ [s])) else w.ec x) =
              some c := hx
          by_cases hc : x ∈ pre ++ [s]
          · exact (g.opn x (hcomp x hc)).1
          · rw [if_neg hc] at hx'
            exact g.fin x c hx'
        · refine Seg.congr (fun _ _ => rfl) ?_ rest post hlowpost ?_ hpost sg
          · rintro t ⟨c, hc⟩
            by_cases hm : t ∈ pre ++ [s]
            · exact ⟨_, if_pos hm⟩
            · exact ⟨c, by show (if t ∈ pre ++ [s] then _ else w.ec t) = _; rw [if_neg hm]; exact hc⟩
          · intro x hx
            rw [ho] at hx
            rcases List.mem_append.mp hx with h2 | h2
            · exact .inr ⟨⟨_, if_pos (List.mem_append.mpr (.inl h2))⟩, fun f hf => hsp.2.2.1 x h2 f hf⟩
            · rcases List.mem_cons.mp h2 with h3 | h3
              · exact .inr ⟨⟨_, if_pos (by simp [h3])⟩, fun f hf => by rw [h3]; exact hsp.2.1 f hf⟩
              · exact .inl h3
      · -- the walk is back at the state before
        rw [if_neg hroot] at hs
        cases hs
        refine ⟨g, ?_⟩
        show Seg n low1 (ixOf w.index) (Fin w.ec) w.opn rest w.opn
        have hlt : w.low s < ixOf w.index s := by
          have h1 := fr.le
          rw [ixOf_some his] at h1 ⊢
          have : is ≠ w.low s := fun e => hroot (by rw [his, e])
          omega
        obtain ⟨y, hy, hiy, hpy⟩ := fr.wit
        have hypost : y ∈ post := by
          rw [ho] at hy
          rcases List.mem_append.mp hy with h2 | h2
          · have := hsp.1 y h2; omega
          · rcases List.mem_cons.mp h2 with h3 | h3
            · rw [h3] at hiy; omega
            · exact h3
        cases rest with
        | nil =>
          have : post = [] := sg
          rw [this] at hypost
          cases hypost
        | cons f rest' =>
          obtain ⟨p, ps⟩ := f
          have hyp : Path n y [] p := Seg.reach_head rest' p ps post y sg hypost
          obtain ⟨pre2, post2, ho2, fr2, lk2, sg2⟩ := sg
          have hsp2 := sorted_split (ho2 ▸ hsp.2.2.2)
          have hps : (p, s) ∈ n.eps := lk
          have hl1 : low1 = setF w.low p (min (w.low p) (w.low s)) := hlow1
          have hle1 : low1 p ≤ w.low p := by rw [hl1, setF_self]; exact Nat.min_le_left _ _
          have hle2 : low1 p ≤ w.low s := by rw [hl1, setF_self]; exact Nat.min_le_right _ _
          have hsp' : Path n s [] p := eps_trans hpy hyp
          refine ⟨pre ++ s :: pre2, post2, by rw [ho, ho2]; simp, ⟨?_, ?_, fr2.sub, ?_, ?_⟩,
            lk2, ?_⟩
          · exact Nat.le_trans hle1 fr2.le
          · by_cases hc : w.low s < w.low p
            · refine ⟨y, hy, ?_, eps_trans (eps_edge hps) hpy⟩
              rw [hl1, setF_self, hiy, Nat.min_def]
              have : ¬ w.low p ≤ w.low s := by omega
              simp [this]
            · obtain ⟨y2, hy2, hiy2, hp2⟩ := fr2.wit
              refine ⟨y2, hy2, ?_, hp2⟩
              rw [hl1, setF_self, hiy2, Nat.min_def]
              have : w.low p ≤ w.low s := by omega
              simp [this]
          · intro u hu
            exact (fr2.out u hu).imp id (fun h => h.mono hle1)
          · intro x hx
            rcases List.mem_append.mp hx with h1 | h1
            · obtain ⟨a, b, c⟩ := fr.pre x h1
              exact ⟨eps_trans a hsp', eps_trans (eps_edge hps) b, fun u hu => (c u hu).mono hle2⟩
            · rcases List.mem_cons.mp h1 with h2 | h2
              · subst h2
                exact ⟨hsp', eps_edge hps, fun u hu => (hdone u hu).mono hle2⟩
              · obtain ⟨a, b, c⟩ := fr2.pre x h2
                exact ⟨a, b, fun u hu => (c u hu).mono hle1⟩
          · refine Seg.congr (fun _ _ => rfl) (fun _ h => h) rest' post2 (fun x hx => ?_)
              (fun x hx => .inl hx) (fun x hx => hpost x (by rw [ho2]; simp [hx])) sg2
            have : x ≠ p := fun e => by
              have := hsp2.2.1 x hx
              rw [e] at this
              exact Nat.lt_irrefl _ this
            rw [hl1]
            exact setF_ne _ _ this

theorem walkRun_inv {n : Nfa} : ∀ (f : Nat) (w w' : Walk), WInv n w → walkRun n f w = some w' →
    WInv n w' ∧ w'.step n = none
  | 0, _, _, _, h => by cases h
  | f + 1, w, w', hi, h => by
    simp only [walkRun] at h
    cases hs : w.step n with
    | none =>
      rw [hs] at h
      cases h
      exact ⟨hi, hs⟩
    | some w1 =>
      rw [hs] at h
      exact walkRun_inv f w1 w' (hi.step hs) h

/--
**The walk finds the closure.** Where the loop stops, every state of the
automaton has a closure, and it holds exactly the states the state leads to
by joins by nothing.
-/
theorem walk_closure {n : Nfa} {f : Nat} {w : Walk} (h : walkRun n f Walk.init = some w) {s : Nat}
    (hs : s < n.size) : ∃ c, w.ec s = some c ∧ ∀ q, q ∈ c ↔ Path n s [] q := by
  obtain ⟨⟨g, seg⟩, hstop⟩ := walkRun_inv f _ _ (WInv.init n) h
  cases hw : w.walk with
  | cons fr rest =>
    obtain ⟨a, ts⟩ := fr
    simp only [Walk.step, hw] at hstop
    cases ts with
    | nil =>
      simp only at hstop
      split at hstop <;> (try split at hstop) <;> cases hstop
    | cons t ts =>
      simp only at hstop
      split at hstop
      · cases hstop
      · split at hstop <;> cases hstop
  | nil =>
    rw [hw] at seg
    simp only [Walk.step, hw] at hstop
    have ho : w.opn = [] := seg
    cases hf : firstAcc (fun s => (w.index s).isNone) n.size 0 with
    | some s0 => rw [hf] at hstop; cases hstop
    | none =>
      have hv := firstAcc_none _ _ hf s (Nat.zero_le _) (by omega)
      cases hi : w.index s with
      | none => rw [hi] at hv; cases hv
      | some i =>
        rcases g.vis s i hi with h1 | ⟨c, hc⟩
        · rw [ho] at h1; cases h1
        · exact ⟨c, hc, g.cl s c hc⟩

/-- So the closures `epsClosures` gives are the sets `eclose` is of. -/
theorem epsClosures_eclose {n : Nfa} {f : Nat} {ec : Nat → Option (List Nat)}
    (h : epsClosures n f = some ec) {s : Nat} (hs : s < n.size) :
    ∃ c, ec s = some c ∧ ∀ q, q ∈ c ↔ eclose n (· = s) q := by
  simp only [epsClosures, Option.map_eq_some_iff] at h
  obtain ⟨w, hw, rfl⟩ := h
  obtain ⟨c, hc, hcl⟩ := walk_closure hw hs
  refine ⟨c, hc, fun q => (hcl q).trans ?_⟩
  constructor
  · exact fun hp => ⟨s, rfl, hp⟩
  · rintro ⟨p, rfl, hp⟩
    exact hp

/-! ### That the walk stops -/

theorem firstAcc_lt {p : Nat → Bool} : ∀ (k i j : Nat), firstAcc p k i = some j → j < i + k
  | 0, _, _, h => by simp [firstAcc] at h
  | k + 1, i, j, h => by
    simp only [firstAcc] at h
    split at h
    · cases h; omega
    · have := firstAcc_lt k (i + 1) j h; omega

/-- What the states below `k` not yet reached have still to cost: a turn
to enter each, a turn to leave it, and a turn for each of its joins. -/
def unreached (n : Nfa) (index : Nat → Option Nat) : Nat → Nat
  | 0 => 0
  | k + 1 => unreached n index k + (if (index k).isNone then (epsSucc n k).length + 2 else 0)

/-- What the states being walked have still to cost: a turn to leave each,
and a turn for each join it has still to follow. -/
def frameCost : List (Nat × List Nat) → Nat
  | [] => 0
  | (_, ts) :: r => ts.length + 1 + frameCost r

/-- The turns the walk has left at most. -/
def turnsLeft (n : Nfa) (w : Walk) : Nat := unreached n w.index n.size + frameCost w.walk

theorem unreached_set (n : Nfa) (index : Nat → Option Nat) (t r : Nat) (ht : index t = none) :
    ∀ k, t < k → unreached n (setF index t (some r)) k + ((epsSucc n t).length + 2) =
      unreached n index k
  | 0, h => by omega
  | k + 1, h => by
    by_cases e : t = k
    · subst e
      have same : ∀ j, j ≤ t → unreached n (setF index t (some r)) j = unreached n index j := by
        intro j
        induction j with
        | zero => intro _; rfl
        | succ j ih =>
          intro hj
          have : j ≠ t := by omega
          simp [unreached, setF_ne _ _ this, ih (by omega)]
      simp [unreached, setF_self, ht, same t (Nat.le_refl _)]
    · have ih := unreached_set n index t r ht k (by omega)
      have : k ≠ t := fun h => e h.symm
      simp only [unreached, setF_ne _ _ this]
      omega

/-- Every join by nothing is to a state of the automaton. -/
def Nfa.EpsIn (n : Nfa) : Prop := ∀ e, e ∈ n.eps → e.2 < n.size

/-- The joins still to follow are to states of the automaton. -/
def InSize (n : Nfa) (w : Walk) : Prop := ∀ f, f ∈ w.walk → ∀ t, t ∈ f.2 → t < n.size

/-- **Each turn leaves fewer turns.** -/
theorem step_turnsLeft {n : Nfa} {w w' : Walk} (hn : n.EpsIn) (hi : InSize n w)
    (hs : w.step n = some w') : InSize n w' ∧ turnsLeft n w' < turnsLeft n w := by
  have hsucc : ∀ s t, t ∈ epsSucc n s → t < n.size := fun s t h => hn (s, t) (mem_epsSucc.mp h)
  cases hw : w.walk with
  | nil =>
    simp only [Walk.step, hw] at hs
    cases hf : firstAcc (fun s => (w.index s).isNone) n.size 0 with
    | none => rw [hf] at hs; cases hs
    | some s0 =>
      rw [hf] at hs
      cases hs
      have ht : w.index s0 = none := by simpa using (firstAcc_some _ _ _ hf).1
      have hlt : s0 < n.size := by have := firstAcc_lt _ _ _ hf; omega
      have hu := unreached_set n w.index s0 w.reached ht n.size hlt
      constructor
      · intro f hfm t htm
        have hfm' : f ∈ (s0, epsSucc n s0) :: w.walk := hfm
        rw [hw] at hfm'
        simp only [List.mem_cons, List.not_mem_nil, or_false] at hfm'
        subst hfm'
        exact hsucc s0 t htm
      · show unreached n (setF w.index s0 (some w.reached)) n.size +
          frameCost ((s0, epsSucc n s0) :: w.walk) < unreached n w.index n.size + frameCost w.walk
        rw [hw]
        simp only [frameCost]
        omega
  | cons f rest =>
    obtain ⟨s, tss⟩ := f
    have hrest : ∀ f, f ∈ rest → ∀ t, t ∈ f.2 → t < n.size := fun f hf =>
      hi f (by rw [hw]; exact List.mem_cons_of_mem _ hf)
    cases tss with
    | cons t ts =>
      have htl : t < n.size := hi (s, t :: ts) (by rw [hw]; simp) t (by simp)
      have hts : ∀ u, u ∈ ts → u < n.size := fun u hu =>
        hi (s, t :: ts) (by rw [hw]; simp) u (List.mem_cons_of_mem _ hu)
      have hkeep : ∀ f, f ∈ (s, ts) :: rest → ∀ u, u ∈ f.2 → u < n.size := by
        intro f hf
        rcases List.mem_cons.mp hf with rfl | hf
        · exact hts
        · exact hrest f hf
      simp only [Walk.step, hw] at hs
      cases hix : w.index t with
      | none =>
        rw [hix] at hs
        cases hs
        have hu := unreached_set n w.index t w.reached hix n.size htl
        constructor
        · intro f hfm u hum
          have hfm' : f ∈ (t, epsSucc n t) :: (s, ts) :: rest := hfm
          rcases List.mem_cons.mp hfm' with rfl | hfm'
          · exact hsucc t u hum
          · exact hkeep f hfm' u hum
        · show unreached n (setF w.index t (some w.reached)) n.size +
            frameCost ((t, epsSucc n t) :: (s, ts) :: rest) <
              unreached n w.index n.size + frameCost w.walk
          rw [hw]
          simp only [frameCost, List.length_cons]
          omega
      | some it =>
        rw [hix] at hs
        have hdec : frameCost ((s, ts) :: rest) < frameCost ((s, t :: ts) :: rest) := by
          simp only [frameCost, List.length_cons]; omega
        cases hec : w.ec t with
        | none =>
          rw [hec] at hs
          cases hs
          refine ⟨hkeep, ?_⟩
          show unreached n w.index n.size + frameCost ((s, ts) :: rest) <
            unreached n w.index n.size + frameCost w.walk
          rw [hw]; omega
        | some c =>
          rw [hec] at hs
          cases hs
          refine ⟨hkeep, ?_⟩
          show unreached n w.index n.size + frameCost ((s, ts) :: rest) <
            unreached n w.index n.size + frameCost w.walk
          rw [hw]; omega
    | nil =>
      simp only [Walk.step, hw] at hs
      have hdec : frameCost rest < frameCost ((s, []) :: rest) := by
        simp only [frameCost]; omega
      split at hs
      · cases hs
        refine ⟨hrest, ?_⟩
        show unreached n w.index n.size + frameCost rest <
          unreached n w.index n.size + frameCost w.walk
        rw [hw]; omega
      · cases hs
        refine ⟨hrest, ?_⟩
        show unreached n w.index n.size + frameCost rest <
          unreached n w.index n.size + frameCost w.walk
        rw [hw]; omega

theorem walkRun_stops {n : Nfa} (hn : n.EpsIn) : ∀ (f : Nat) (w : Walk), InSize n w →
    turnsLeft n w < f → ∃ w', walkRun n f w = some w'
  | 0, _, _, h => by omega
  | f + 1, w, hi, h => by
    simp only [walkRun]
    cases hs : w.step n with
    | none => exact ⟨w, rfl⟩
    | some w1 =>
      obtain ⟨hi1, hlt⟩ := step_turnsLeft hn hi hs
      exact walkRun_stops hn f w1 hi1 (by omega)

/-- The joins out of the states below `k`, counted. -/
theorem unreached_init (n : Nfa) : ∀ k, unreached n (fun _ => none) k ≤ n.eps.length + 2 * k := by
  have cnt : ∀ (es : List (Nat × Nat)) (k : Nat),
      unreached { n with eps := es } (fun _ => none) k ≤ es.length + 2 * k := by
    intro es
    induction es with
    | nil =>
      intro k
      induction k with
      | zero => simp [unreached]
      | succ k ih => simp [unreached, epsSucc] at ih ⊢; omega
    | cons e es ih =>
      have one : ∀ k, unreached { n with eps := e :: es } (fun _ => none) k =
          unreached { n with eps := es } (fun _ => none) k + (if e.1 < k then 1 else 0) := by
        intro k
        induction k with
        | zero => simp [unreached]
        | succ k ihk =>
          simp only [unreached, epsSucc, Option.isNone_none, if_true, List.filter_cons,
            List.length_map] at ihk ⊢
          rw [ihk]
          by_cases h1 : e.1 = k
          · have h2 : ¬ e.1 < k := by omega
            have h3 : e.1 < k + 1 := by omega
            simp [h1]
            omega
          · by_cases h2 : e.1 < k
            · have h3 : e.1 < k + 1 := by omega
              simp [h1, h2, h3]
              omega
            · have h3 : ¬ e.1 < k + 1 := by omega
              simp [h1, h2, h3]
      intro k
      rw [one k]
      have := ih k
      simp only [List.length_cons]
      split <;> omega
  intro k
  exact cnt n.eps k

/--
**The walk stops**, for an automaton whose joins by nothing are all to
states of it, within a turn to enter each state, a turn to leave it, a
turn for each join, and the turn that finds nothing left. So `walk_closure`
is about every such automaton: the walk gives each state its closure.
-/
theorem walk_stops {n : Nfa} (hn : n.EpsIn) :
    ∃ w, walkRun n (2 * n.size + n.eps.length + 1) Walk.init = some w := by
  refine walkRun_stops hn _ Walk.init (fun _ h => by cases h) ?_
  have := unreached_init n n.size
  show unreached n (fun _ => none) n.size + 0 < _
  omega

theorem walk_total {n : Nfa} (hn : n.EpsIn) :
    ∃ w, walkRun n (2 * n.size + n.eps.length + 1) Walk.init = some w ∧
      ∀ s, s < n.size → ∃ c, w.ec s = some c ∧ ∀ q, q ∈ c ↔ Path n s [] q := by
  obtain ⟨w, hw⟩ := walk_stops hn
  exact ⟨w, hw, fun s hs => walk_closure hw hs⟩

end HobbesCore.Regex
