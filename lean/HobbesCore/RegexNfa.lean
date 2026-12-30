/-
The automaton `regex.C` makes of the regular expressions of a match.

`Regex.lean` has what an expression means. This file has the construction:
the states joined by characters and by nothing that `linkStateF` and
`regexBefore` make of an expression, the automaton `makeRegexFn` makes of a
column of them (state 0 joined by nothing to the start of each row, and an
accepting state for each row), and the sets of states the subset
construction (`disambiguate`) runs on. It proves that a text leads from
state 0 to a row's accepting state exactly when the row's expression
matches it (`build_iff`), and that the set of states the text leads the
subset construction to holds a row's accepting state exactly then
(`rows_iff`).

It also has the closure and the subset construction as functions that can
be run (`closeAux`, `runL`, `nfaRow`), proved to give those sets within
the steps they are allowed (`nfaRow_firstRow`), which the comparison with
the compiler uses.

What it does not have: the walk by which the compiler finds the components
it closes a component at a time (`findEpsClosure`; that is in
`EpsWalk.lean`, and that a closure made a component at a time is the
closure is `closure_by_components` here), the keeping of a state's joins in a
map from ranges of characters (that map and the cutting of ranges are in
`RangeCut.lean`, apart from this), the function the automaton is compiled
to (`DfaFn.lean`, for a table as given), and what a group captures
(`Capture.lean`, from the table the compiler makes for the group's
expression). The merging of equal states afterwards is in
`DfaMerge.lean`.
-/
import HobbesCore.Regex

namespace HobbesCore.Regex

/-- The states and joins made so far. A state is a number below `size`.
`eps` joins two states by nothing, `chr` by any character in a range, and
`acc` says which states accept and for which row. -/
structure Nfa where
  size : Nat
  eps : List (Nat × Nat)
  chr : List (Nat × Nat × Nat × Nat)
  acc : List (Nat × Nat)

/-- One more state (`nfa->resize(size+1)`). -/
def Nfa.fresh (n : Nfa) : Nfa := { n with size := n.size + 1 }

def Nfa.addEps (n : Nfa) (p q : Nat) : Nfa := { n with eps := (p, q) :: n.eps }

def Nfa.addChr (n : Nfa) (p lo hi q : Nat) : Nfa := { n with chr := (p, lo, hi, q) :: n.chr }

/-- `linkStateF`: join `self` to `succ` by the expression. Where the C++
calls `regexBefore` for a part, a state is made for the part to start at
and the part is joined from it. A repetition has a state of its own to
come back to. -/
def link : Re → Nat → Nat → Nfa → Nfa
  | .none, _, _, n => n
  | .eps, self, succ, n => n.addEps self succ
  | .range lo hi, self, succ, n => n.addChr self lo hi succ
  | .star v, self, succ, n =>
    let loop := n.size
    ((link v loop loop n.fresh).addEps loop succ).addEps self loop
  | .alt a b, self, succ, n =>
    let l := n.size
    let n1 := link a l succ n.fresh
    let r := n1.size
    let n2 := link b r succ n1.fresh
    (n2.addEps self l).addEps self r
  | .seq a b, self, succ, n =>
    let r := n.size
    let n1 := link b r succ n.fresh
    link a self r n1

/-- A text leads from one state to another. -/
inductive Path (n : Nfa) : Nat → List Nat → Nat → Prop where
  | nil (p : Nat) : Path n p [] p
  | eps {p q t : Nat} {s : List Nat} : (p, q) ∈ n.eps → Path n q s t → Path n p s t
  | chr {p q t lo hi c : Nat} {s : List Nat} :
      (p, lo, hi, q) ∈ n.chr → lo ≤ c → c ≤ hi → Path n q s t → Path n p (c :: s) t

/-- Every join of one is a join of the other. -/
structure Sub (n m : Nfa) : Prop where
  size : n.size ≤ m.size
  eps : ∀ e, e ∈ n.eps → e ∈ m.eps
  chr : ∀ e, e ∈ n.chr → e ∈ m.chr
  acc : ∀ e, e ∈ n.acc → e ∈ m.acc

theorem Sub.refl (n : Nfa) : Sub n n := ⟨Nat.le_refl _, fun _ h => h, fun _ h => h, fun _ h => h⟩

theorem Sub.trans {a b c : Nfa} (h1 : Sub a b) (h2 : Sub b c) : Sub a c :=
  ⟨Nat.le_trans h1.size h2.size, fun e h => h2.eps e (h1.eps e h), fun e h => h2.chr e (h1.chr e h),
    fun e h => h2.acc e (h1.acc e h)⟩

theorem sub_fresh (n : Nfa) : Sub n n.fresh :=
  ⟨Nat.le_succ _, fun _ h => h, fun _ h => h, fun _ h => h⟩

theorem sub_addEps (n : Nfa) (p q : Nat) : Sub n (n.addEps p q) :=
  ⟨Nat.le_refl _, fun _ h => List.mem_cons_of_mem _ h, fun _ h => h, fun _ h => h⟩

theorem sub_addChr (n : Nfa) (p lo hi q : Nat) : Sub n (n.addChr p lo hi q) :=
  ⟨Nat.le_refl _, fun _ h => h, fun _ h => List.mem_cons_of_mem _ h, fun _ h => h⟩

/-- Joining an expression takes nothing away. -/
theorem link_sub : ∀ (r : Re) (self succ : Nat) (n : Nfa), Sub n (link r self succ n)
  | .none, _, _, n => Sub.refl n
  | .eps, self, succ, n => sub_addEps n self succ
  | .range lo hi, self, succ, n => sub_addChr n self lo hi succ
  | .star v, _, _, n =>
    (sub_fresh n).trans ((link_sub v n.size n.size n.fresh).trans
      ((sub_addEps _ _ _).trans (sub_addEps _ _ _)))
  | .alt a b, _, succ, n =>
    (sub_fresh n).trans ((link_sub a n.size succ n.fresh).trans
      ((sub_fresh _).trans ((link_sub b _ succ _).trans
        ((sub_addEps _ _ _).trans (sub_addEps _ _ _)))))
  | .seq a b, self, succ, n =>
    (sub_fresh n).trans ((link_sub b n.size succ n.fresh).trans (link_sub a self n.size _))

theorem Path.mono {n m : Nfa} (h : Sub n m) {p t : Nat} {s : List Nat} (hp : Path n p s t) :
    Path m p s t := by
  induction hp with
  | nil p => exact Path.nil p
  | eps he _ ih => exact Path.eps (h.eps _ he) ih
  | chr he h1 h2 _ ih => exact Path.chr (h.chr _ he) h1 h2 ih

theorem Path.trans {n : Nfa} {p q t : Nat} {a b : List Nat} (h1 : Path n p a q)
    (h2 : Path n q b t) : Path n p (a ++ b) t := by
  induction h1 with
  | nil p => simpa using h2
  | eps he _ ih => exact Path.eps he (ih h2)
  | chr he g1 g2 _ ih => exact Path.chr he g1 g2 (ih h2)

/-- What it takes to show something of every text a repetition matches. -/
theorem star_rec {v : Re} {C : List Nat → Prop} (nil : C [])
    (cons : ∀ s t, Matches v s → C t → C (s ++ t)) {s : List Nat} (h : Matches (.star v) s) :
    C s := by
  generalize hq : Re.star v = q at h
  induction h with
  | eps => cases hq
  | range _ _ => cases hq
  | altL _ _ => cases hq
  | altR _ _ => cases hq
  | seq _ _ _ _ => cases hq
  | starNil => exact nil
  | @starCons r' s t g1 _ _ ih2 =>
    cases hq
    exact cons s t g1 (ih2 rfl)

/-- **A text the expression matches leads from `self` to `succ`.** -/
theorem link_path : ∀ (r : Re) (self succ : Nat) (n : Nfa) (s : List Nat),
    Matches r s → Path (link r self succ n) self s succ
  | .none, _, _, _, _, h => by cases h
  | .eps, self, succ, n, _, h => by
    cases h
    exact Path.eps (List.mem_cons_self) (Path.nil _)
  | .range lo hi, self, succ, n, _, h => by
    cases h with
    | range h1 h2 => exact Path.chr (List.mem_cons_self) h1 h2 (Path.nil _)
  | .star v, self, succ, n, s, h => by
    show Path (((link v n.size n.size n.fresh).addEps n.size succ).addEps self n.size) self s succ
    refine Path.eps (List.mem_cons_self) ?_
    refine star_rec (C := fun s => Path _ n.size s succ) ?_ ?_ h
    · exact Path.eps (List.mem_cons_of_mem _ List.mem_cons_self) (Path.nil _)
    · intro a b ha ih
      exact Path.trans
        (Path.mono ((sub_addEps _ _ _).trans (sub_addEps _ _ _))
          (link_path v n.size n.size n.fresh a ha)) ih
  | .alt a b, self, succ, n, s, h => by
    show Path (((link b (link a n.size succ n.fresh).size succ
      (link a n.size succ n.fresh).fresh).addEps self n.size).addEps self
        (link a n.size succ n.fresh).size) self s succ
    cases h with
    | altL h =>
      refine Path.eps (List.mem_cons_of_mem _ List.mem_cons_self) ?_
      exact Path.mono ((sub_fresh _).trans ((link_sub b _ succ _).trans
        ((sub_addEps _ _ _).trans (sub_addEps _ _ _)))) (link_path a n.size succ n.fresh s h)
    | altR h =>
      refine Path.eps List.mem_cons_self ?_
      exact Path.mono ((sub_addEps _ _ _).trans (sub_addEps _ _ _))
        (link_path b _ succ _ s h)
  | .seq a b, self, succ, n, _, h => by
    cases h with
    | seq h1 h2 =>
      show Path (link a self n.size (link b n.size succ n.fresh)) self _ succ
      exact Path.trans (link_path a self n.size _ _ h1)
        (Path.mono (link_sub a self n.size _) (link_path b n.size succ n.fresh _ h2))

/-- Every join is between states that there are. -/
structure Wf (n : Nfa) : Prop where
  eps : ∀ p q, (p, q) ∈ n.eps → p < n.size ∧ q < n.size
  chr : ∀ p lo hi q, (p, lo, hi, q) ∈ n.chr → p < n.size ∧ q < n.size

/-- A set of texts for each state, such that a join never leads to a text
its source does not have: what a state has is at least what its joins
give it. -/
structure Good (l : Nat → List Nat → Prop) (n : Nfa) : Prop where
  eps : ∀ p q, (p, q) ∈ n.eps → ∀ w, l q w → l p w
  chr : ∀ p lo hi q, (p, lo, hi, q) ∈ n.chr → ∀ c w, lo ≤ c → c ≤ hi → l q w → l p (c :: w)

/-- With such sets, a text that leads from `p` to `t`, then a text `t` has,
is a text `p` has. -/
theorem Good.path {l : Nat → List Nat → Prop} {n : Nfa} (g : Good l n) {p t : Nat}
    {s : List Nat} (hp : Path n p s t) : ∀ w, l t w → l p (s ++ w) := by
  induction hp with
  | nil p => intro w h; simpa using h
  | eps he _ ih => intro w h; exact g.eps _ _ he _ (ih w h)
  | chr he h1 h2 _ ih => intro w h; exact g.chr _ _ _ _ he _ _ h1 h2 (ih w h)

/-- The sets with one state's changed. -/
def upd (l : Nat → List Nat → Prop) (k : Nat) (x : List Nat → Prop) : Nat → List Nat → Prop :=
  fun i => if i = k then x else l i

theorem upd_self (l : Nat → List Nat → Prop) (k : Nat) (x : List Nat → Prop) : upd l k x k = x := by
  simp [upd]

theorem upd_ne (l : Nat → List Nat → Prop) {k i : Nat} (x : List Nat → Prop) (h : i ≠ k) :
    upd l k x i = l i := by
  simp [upd, h]

/-- A new state can be given any set: no join there is touches it. -/
theorem good_fresh {l : Nat → List Nat → Prop} {n : Nfa} (g : Good l n) (w : Wf n)
    (x : List Nat → Prop) : Good (upd l n.size x) n.fresh ∧ Wf n.fresh := by
  refine ⟨⟨?_, ?_⟩, ⟨?_, ?_⟩⟩
  · intro p q he u hu
    have hb := w.eps p q he
    rw [upd_ne l x (Nat.ne_of_lt hb.1)]
    rw [upd_ne l x (Nat.ne_of_lt hb.2)] at hu
    exact g.eps p q he u hu
  · intro p lo hi q he c u h1 h2 hu
    have hb := w.chr p lo hi q he
    rw [upd_ne l x (Nat.ne_of_lt hb.1)]
    rw [upd_ne l x (Nat.ne_of_lt hb.2)] at hu
    exact g.chr p lo hi q he c u h1 h2 hu
  · intro p q he
    have hb := w.eps p q he
    exact ⟨Nat.lt_succ_of_lt hb.1, Nat.lt_succ_of_lt hb.2⟩
  · intro p lo hi q he
    have hb := w.chr p lo hi q he
    exact ⟨Nat.lt_succ_of_lt hb.1, Nat.lt_succ_of_lt hb.2⟩

theorem good_addEps {l : Nat → List Nat → Prop} {n : Nfa} (g : Good l n) (w : Wf n) {p q : Nat}
    (hp : p < n.size) (hq : q < n.size) (h : ∀ u, l q u → l p u) :
    Good l (n.addEps p q) ∧ Wf (n.addEps p q) := by
  refine ⟨⟨?_, g.chr⟩, ⟨?_, w.chr⟩⟩
  · intro p' q' he
    rcases List.mem_cons.mp he with he | he
    · cases he; exact h
    · exact g.eps p' q' he
  · intro p' q' he
    rcases List.mem_cons.mp he with he | he
    · cases he; exact ⟨hp, hq⟩
    · exact w.eps p' q' he

/-- The texts made of one from each of two sets. -/
def cat (x y : List Nat → Prop) : List Nat → Prop := fun w => ∃ a b, x a ∧ y b ∧ w = a ++ b

/-- **Joining an expression keeps such sets.** If `self` has every text made
of one the expression matches and then one `succ` has, the states the join
makes can be given sets so that no join leads to a text its source does not
have, with the sets of the states there were as they were. -/
theorem link_good : ∀ (r : Re) (self succ : Nat) (n : Nfa) (l : Nat → List Nat → Prop),
    Good l n → Wf n → self < n.size → succ < n.size →
    (∀ a b, Matches r a → l succ b → l self (a ++ b)) →
    ∃ l', Good l' (link r self succ n) ∧ Wf (link r self succ n) ∧
      ∀ x, x < n.size → l' x = l x
  | .none, _, _, n, l, g, w, _, _, _ => ⟨l, g, w, fun _ _ => rfl⟩
  | .eps, self, succ, n, l, g, w, h1, h2, h => by
    have := good_addEps g w h1 h2 (fun u hu => by simpa using h [] u Matches.eps hu)
    exact ⟨l, this.1, this.2, fun _ _ => rfl⟩
  | .range lo hi, self, succ, n, l, g, w, h1, h2, h => by
    refine ⟨l, ⟨g.eps, ?_⟩, ⟨w.eps, ?_⟩, fun _ _ => rfl⟩
    · intro p lo' hi' q he c u g1 g2 hu
      rcases List.mem_cons.mp he with he | he
      · cases he
        exact h [c] u (Matches.range g1 g2) hu
      · exact g.chr p lo' hi' q he c u g1 g2 hu
    · intro p lo' hi' q he
      rcases List.mem_cons.mp he with he | he
      · cases he; exact ⟨h1, h2⟩
      · exact w.chr p lo' hi' q he
  | .star v, self, succ, n, l, g, w, h1, h2, h => by
    show ∃ l', Good l' (((link v n.size n.size n.fresh).addEps n.size succ).addEps self n.size) ∧
      Wf (((link v n.size n.size n.fresh).addEps n.size succ).addEps self n.size) ∧ _
    -- the loop's state has the texts the repetition matches and then one of `succ`'s
    have f := good_fresh g w (cat (Matches (.star v)) (l succ))
    have hl : n.size < n.fresh.size := Nat.lt_succ_self _
    obtain ⟨l1, g1, w1, e1⟩ := link_good v n.size n.size n.fresh _ f.1 f.2 hl hl (by
      intro a b ha hb
      rw [upd_self] at hb ⊢
      obtain ⟨x, y, hx, hy, rfl⟩ := hb
      exact ⟨a ++ x, y, Matches.starCons ha hx, hy, by simp⟩)
    have hs := (link_sub v n.size n.size n.fresh).size
    have el : l1 n.size = cat (Matches (.star v)) (l succ) := by
      rw [e1 _ hl, upd_self]
    have eo : ∀ x, x < n.size → l1 x = l x := by
      intro x hx
      rw [e1 x (Nat.lt_succ_of_lt hx), upd_ne _ _ (Nat.ne_of_lt hx)]
    have a1 := good_addEps g1 w1 (p := n.size) (q := succ) (Nat.lt_of_lt_of_le hl hs)
      (Nat.lt_of_lt_of_le (Nat.lt_succ_of_lt h2) hs) (by
        intro u hu
        rw [el]
        rw [eo succ h2] at hu
        exact ⟨[], u, Matches.starNil, hu, by simp⟩)
    have a2 := good_addEps a1.1 a1.2 (p := self) (q := n.size)
      (Nat.lt_of_lt_of_le (Nat.lt_succ_of_lt h1) hs) (Nat.lt_of_lt_of_le hl hs) (by
        intro u hu
        rw [el] at hu
        rw [eo self h1]
        obtain ⟨x, y, hx, hy, rfl⟩ := hu
        exact h x y hx hy)
    exact ⟨l1, a2.1, a2.2, eo⟩
  | .alt a b, self, succ, n, l, g, w, h1, h2, h => by
    show ∃ l', Good l' (((link b (link a n.size succ n.fresh).size succ
        (link a n.size succ n.fresh).fresh).addEps self n.size).addEps self
          (link a n.size succ n.fresh).size) ∧
      Wf (((link b (link a n.size succ n.fresh).size succ
        (link a n.size succ n.fresh).fresh).addEps self n.size).addEps self
          (link a n.size succ n.fresh).size) ∧ _
    have f := good_fresh g w (cat (Matches a) (l succ))
    have hl : n.size < n.fresh.size := Nat.lt_succ_self _
    obtain ⟨l1, g1, w1, e1⟩ := link_good a n.size succ n.fresh _ f.1 f.2 hl
      (Nat.lt_succ_of_lt h2) (by
        intro x y hx hy
        rw [upd_self]
        rw [upd_ne _ _ (Nat.ne_of_lt h2)] at hy
        exact ⟨x, y, hx, hy, rfl⟩)
    have hs := (link_sub a n.size succ n.fresh).size
    have eo : ∀ x, x < n.size → l1 x = l x := by
      intro x hx
      rw [e1 x (Nat.lt_succ_of_lt hx), upd_ne _ _ (Nat.ne_of_lt hx)]
    have el : l1 n.size = cat (Matches a) (l succ) := by rw [e1 _ hl, upd_self]
    have f2 := good_fresh g1 w1 (cat (Matches b) (l succ))
    have hl2 : (link a n.size succ n.fresh).size < (link a n.size succ n.fresh).fresh.size :=
      Nat.lt_succ_self _
    have hsucc : succ < (link a n.size succ n.fresh).size :=
      Nat.lt_of_lt_of_le (Nat.lt_succ_of_lt h2) hs
    obtain ⟨l2, g2, w2, e2⟩ := link_good b _ succ _ _ f2.1 f2.2 hl2 (Nat.lt_succ_of_lt hsucc) (by
      intro x y hx hy
      rw [upd_self]
      rw [upd_ne _ _ (Nat.ne_of_lt hsucc), eo succ h2] at hy
      exact ⟨x, y, hx, hy, rfl⟩)
    have hs2 := (link_sub b (link a n.size succ n.fresh).size succ
      (link a n.size succ n.fresh).fresh).size
    have eo2 : ∀ x, x < (link a n.size succ n.fresh).size → l2 x = l1 x := by
      intro x hx
      rw [e2 x (Nat.lt_succ_of_lt hx), upd_ne _ _ (Nat.ne_of_lt hx)]
    have el2 : l2 (link a n.size succ n.fresh).size = cat (Matches b) (l succ) := by
      rw [e2 _ hl2, upd_self]
    have hn : n.size < (link a n.size succ n.fresh).size := Nat.lt_of_lt_of_le hl hs
    have hself : self < (link a n.size succ n.fresh).size := Nat.lt_trans h1 hn
    have a1 := good_addEps g2 w2 (p := self) (q := n.size)
      (Nat.lt_of_lt_of_le (Nat.lt_succ_of_lt hself) hs2)
      (Nat.lt_of_lt_of_le (Nat.lt_succ_of_lt hn) hs2) (by
        intro u hu
        rw [eo2 _ hn, el] at hu
        rw [eo2 _ hself, eo self h1]
        obtain ⟨x, y, hx, hy, rfl⟩ := hu
        exact h x y (Matches.altL hx) hy)
    have a2 := good_addEps a1.1 a1.2 (p := self) (q := (link a n.size succ n.fresh).size)
      (Nat.lt_of_lt_of_le (Nat.lt_succ_of_lt hself) hs2) (Nat.lt_of_lt_of_le hl2 hs2) (by
        intro u hu
        rw [el2] at hu
        rw [eo2 _ hself, eo self h1]
        obtain ⟨x, y, hx, hy, rfl⟩ := hu
        exact h x y (Matches.altR hx) hy)
    exact ⟨l2, a2.1, a2.2, fun x hx => by rw [eo2 x (Nat.lt_trans hx hn), eo x hx]⟩
  | .seq a b, self, succ, n, l, g, w, h1, h2, h => by
    show ∃ l', Good l' (link a self n.size (link b n.size succ n.fresh)) ∧
      Wf (link a self n.size (link b n.size succ n.fresh)) ∧ _
    have f := good_fresh g w (cat (Matches b) (l succ))
    have hl : n.size < n.fresh.size := Nat.lt_succ_self _
    obtain ⟨l1, g1, w1, e1⟩ := link_good b n.size succ n.fresh _ f.1 f.2 hl
      (Nat.lt_succ_of_lt h2) (by
        intro x y hx hy
        rw [upd_self]
        rw [upd_ne _ _ (Nat.ne_of_lt h2)] at hy
        exact ⟨x, y, hx, hy, rfl⟩)
    have hs := (link_sub b n.size succ n.fresh).size
    have eo : ∀ x, x < n.size → l1 x = l x := by
      intro x hx
      rw [e1 x (Nat.lt_succ_of_lt hx), upd_ne _ _ (Nat.ne_of_lt hx)]
    have el : l1 n.size = cat (Matches b) (l succ) := by rw [e1 _ hl, upd_self]
    have hn : n.size < (link b n.size succ n.fresh).size := Nat.lt_of_lt_of_le hl hs
    obtain ⟨l2, g2, w2, e2⟩ := link_good a self n.size _ l1 g1 w1 (Nat.lt_trans h1 hn) hn (by
      intro x y hx hy
      rw [el] at hy
      rw [eo self h1]
      obtain ⟨y1, y2, hy1, hy2, rfl⟩ := hy
      rw [← List.append_assoc]
      exact h _ _ (Matches.seq hx hy1) hy2)
    exact ⟨l2, g2, w2, fun x hx => by rw [e2 x (Nat.lt_trans hx hn), eo x hx]⟩

/-- `accumRegex` and the join `makeRegexFn` adds: a state that accepts for
row `i`, the row's expression joined to it from a new state, and state 0
joined to that one by nothing. -/
def addRow (n : Nfa) (i : Nat) (r : Re) : Nfa :=
  let a := n.size
  let n1 : Nfa := { n.fresh with acc := (a, i) :: n.acc }
  (link r n1.size a n1.fresh).addEps 0 n1.size

/-- The rows from `i` on, added in turn. -/
def buildFrom : Nfa → Nat → List Re → Nfa
  | n, _, [] => n
  | n, i, r :: rs => buildFrom (addRow n i r) (i + 1) rs

/-- The automaton of a column of expressions: state 0, and each row. -/
def build (rs : List Re) : Nfa := buildFrom ⟨1, [], [], []⟩ 0 rs

/-- Joining an expression makes no state accept. -/
theorem link_acc : ∀ (r : Re) (self succ : Nat) (n : Nfa), (link r self succ n).acc = n.acc
  | .none, _, _, _ => rfl
  | .eps, _, _, _ => rfl
  | .range _ _, _, _, _ => rfl
  | .star v, _, _, n => link_acc v n.size n.size n.fresh
  | .alt a b, _, succ, n =>
    (link_acc b _ succ _).trans (link_acc a n.size succ n.fresh)
  | .seq a b, self, succ, n =>
    (link_acc a self n.size _).trans (link_acc b n.size succ n.fresh)

theorem addRow_acc (n : Nfa) (i : Nat) (r : Re) : (addRow n i r).acc = (n.size, i) :: n.acc :=
  link_acc r _ _ _

theorem addRow_sub (n : Nfa) (i : Nat) (r : Re) : Sub n (addRow n i r) := by
  have h1 : Sub n ({ n.fresh with acc := (n.size, i) :: n.acc } : Nfa) :=
    ⟨Nat.le_succ _, fun _ h => h, fun _ h => h, fun _ h => List.mem_cons_of_mem _ h⟩
  exact h1.trans ((sub_fresh _).trans ((link_sub r _ _ _).trans (sub_addEps _ _ _)))

theorem buildFrom_sub : ∀ (rs : List Re) (n : Nfa) (i : Nat), Sub n (buildFrom n i rs)
  | [], n, _ => Sub.refl n
  | r :: rs, n, i => (addRow_sub n i r).trans (buildFrom_sub rs _ (i + 1))

/-- A text a row's expression matches leads from state 0 to the row's
accepting state. -/
theorem addRow_path (n : Nfa) (i : Nat) (r : Re) {s : List Nat} (h : Matches r s) :
    ∃ a, (a, i) ∈ (addRow n i r).acc ∧ Path (addRow n i r) 0 s a := by
  refine ⟨n.size, ?_, ?_⟩
  · exact (sub_addEps _ _ _).acc _ ((link_sub r _ _ _).acc _ List.mem_cons_self)
  · exact Path.eps List.mem_cons_self (Path.mono (sub_addEps _ _ _) (link_path r _ _ _ s h))

theorem buildFrom_path : ∀ (rs : List Re) (n : Nfa) (k j : Nat) (r : Re) (s : List Nat),
    rs[j]? = some r → Matches r s →
    ∃ a, (a, k + j) ∈ (buildFrom n k rs).acc ∧ Path (buildFrom n k rs) 0 s a
  | [], _, _, _, _, _, h, _ => by simp at h
  | r0 :: rs, n, k, 0, r, s, h, hm => by
    simp at h
    cases h
    obtain ⟨a, ha, hp⟩ := addRow_path n k r0 hm
    have sb := buildFrom_sub rs (addRow n k r0) (k + 1)
    exact ⟨a, sb.acc _ ha, Path.mono sb hp⟩
  | r0 :: rs, n, k, j + 1, r, s, h, hm => by
    simp at h
    obtain ⟨a, ha, hp⟩ := buildFrom_path rs (addRow n k r0) (k + 1) j r s h hm
    have e : k + 1 + j = k + (j + 1) := by omega
    rw [e] at ha
    exact ⟨a, ha, hp⟩

/-- What is kept as rows are added, for one row `i` and the texts `T` it is
to match: sets of texts for the states as `Good` wants, state 0 with `T`,
and the empty text in the set of each state that accepts for row `i`. -/
structure Inv (T : List Nat → Prop) (i : Nat) (n : Nfa) : Prop where
  pos : 0 < n.size
  wf : Wf n
  lab : ∃ l, Good l n ∧ l 0 = T ∧ ∀ a, (a, i) ∈ n.acc → l a []
  acc : ∀ a j, (a, j) ∈ n.acc → a < n.size

theorem addRow_inv {T : List Nat → Prop} {i : Nat} {n : Nfa} (k : Nat) (r : Re)
    (h : Inv T i n) (hr : k = i → ∀ s, Matches r s → T s) : Inv T i (addRow n k r) := by
  obtain ⟨l, g, l0, la⟩ := h.lab
  -- the accepting state has the empty text if it is row `i`'s, and none if not
  have f1 := good_fresh g h.wf (fun w => k = i ∧ w = [])
  let n1 : Nfa := { n.fresh with acc := (n.size, k) :: n.acc }
  have g1 : Good (upd l n.size (fun w => k = i ∧ w = [])) n1 := ⟨f1.1.eps, f1.1.chr⟩
  have w1 : Wf n1 := ⟨f1.2.eps, f1.2.chr⟩
  have f2 := good_fresh g1 w1
    (cat (Matches r) (upd l n.size (fun w => k = i ∧ w = []) n.size))
  have hl : n1.size < n1.fresh.size := Nat.lt_succ_self _
  have ha : n.size < n1.fresh.size := Nat.lt_succ_of_lt (Nat.lt_succ_self _)
  have na : n.size ≠ n1.size := Nat.ne_of_lt (Nat.lt_succ_self _)
  have n0 : (0 : Nat) ≠ n1.size := Nat.ne_of_lt (Nat.lt_succ_of_lt h.pos)
  obtain ⟨l3, g3, w3, e3⟩ := link_good r n1.size n.size n1.fresh _ f2.1 f2.2 hl ha (by
    intro x y hx hy
    rw [upd_self]
    rw [upd_ne _ _ na] at hy
    exact ⟨x, y, hx, hy, rfl⟩)
  have hs := (link_sub r n1.size n.size n1.fresh).size
  have h0 : (0 : Nat) < n1.fresh.size := Nat.lt_trans h.pos (Nat.lt_trans (Nat.lt_succ_self _) hl)
  have e0 : l3 0 = T := by
    rw [e3 0 h0, upd_ne _ _ n0, upd_ne _ _ (Nat.ne_of_lt h.pos), l0]
  have es : l3 n1.size = cat (Matches r) (fun w => k = i ∧ w = []) := by
    rw [e3 _ hl, upd_self, upd_self]
  have a1 := good_addEps g3 w3 (p := 0) (q := n1.size) (Nat.lt_of_lt_of_le h0 hs)
    (Nat.lt_of_lt_of_le hl hs) (by
      intro u hu
      rw [es] at hu
      rw [e0]
      obtain ⟨x, y, hx, ⟨hk, rfl⟩, rfl⟩ := hu
      simpa using hr hk x hx)
  have sb : Sub n1.fresh (addRow n k r) := (link_sub r _ _ _).trans (sub_addEps _ _ _)
  refine ⟨Nat.lt_of_lt_of_le h0 sb.size, a1.2, ⟨l3, a1.1, e0, ?_⟩, ?_⟩
  · intro a hm
    have hm' : (a, i) ∈ (n.size, k) :: n.acc := addRow_acc n k r ▸ hm
    rcases List.mem_cons.mp hm' with hm' | hm'
    · cases hm'
      rw [e3 _ ha, upd_ne _ _ na, upd_self]
      exact ⟨rfl, rfl⟩
    · have hlt := h.acc a i hm'
      have nb : a ≠ n1.size := Nat.ne_of_lt (Nat.lt_succ_of_lt hlt)
      rw [e3 a (Nat.lt_trans hlt ha), upd_ne _ _ nb, upd_ne _ _ (Nat.ne_of_lt hlt)]
      exact la a hm'
  · intro a j hm
    have hm' : (a, j) ∈ (n.size, k) :: n.acc := addRow_acc n k r ▸ hm
    rcases List.mem_cons.mp hm' with hm' | hm'
    · cases hm'
      exact Nat.lt_of_lt_of_le ha sb.size
    · exact Nat.lt_of_lt_of_le (Nat.lt_trans (h.acc a j hm') ha) sb.size

theorem buildFrom_inv {T : List Nat → Prop} {i : Nat} : ∀ (rs : List Re) (n : Nfa) (k : Nat),
    Inv T i n → (∀ j r, rs[j]? = some r → k + j = i → ∀ s, Matches r s → T s) →
    Inv T i (buildFrom n k rs)
  | [], _, _, h, _ => h
  | r0 :: rs, n, k, h, hr => by
    refine buildFrom_inv rs (addRow n k r0) (k + 1)
      (addRow_inv k r0 h (fun hk => hr 0 r0 (by simp) (by omega))) ?_
    intro j r hj hk
    exact hr (j + 1) r (by simpa using hj) (by omega)

/-- **The automaton of a column accepts for a row the texts the row's
expression matches**: a text leads from state 0 to a state that accepts for
row `i` exactly when the expression of row `i` matches it. -/
theorem build_iff (rs : List Re) (i : Nat) (s : List Nat) :
    (∃ a, (a, i) ∈ (build rs).acc ∧ Path (build rs) 0 s a) ↔
      ∃ r, rs[i]? = some r ∧ Matches r s := by
  constructor
  · rintro ⟨a, ha, hp⟩
    have inv : Inv (fun s => ∃ r, rs[i]? = some r ∧ Matches r s) i (build rs) := by
      refine buildFrom_inv rs _ 0 ⟨Nat.lt_succ_self 0, ⟨?_, ?_⟩, ⟨fun _ => _, ⟨?_, ?_⟩, rfl, ?_⟩, ?_⟩ ?_
      · intro p q h; cases h
      · intro p lo hi q h; cases h
      · intro p q h; cases h
      · intro p lo hi q h; cases h
      · intro a h; cases h
      · intro a j h; cases h
      · intro j r hj hk s hs
        have e : j = i := by omega
        exact ⟨r, e ▸ hj, hs⟩
    obtain ⟨l, g, l0, la⟩ := inv.lab
    have := g.path hp [] (la a ha)
    rw [l0] at this
    simpa using this
  · rintro ⟨r, hr, hm⟩
    have := buildFrom_path rs ⟨1, [], [], []⟩ 0 i r s hr hm
    simpa [build] using this

/-- The states a set of states leads to by joins by nothing alone
(`epsState`). -/
def eclose (n : Nfa) (x : Nat → Prop) : Nat → Prop := fun q => ∃ p, x p ∧ Path n p [] q

/-- The set of states the subset construction goes to from a set by a
character (`nfaTransition`): the states a character join leads to from one
of the set, closed over joins by nothing. -/
def dstep (n : Nfa) (x : Nat → Prop) (c : Nat) : Nat → Prop :=
  eclose n (fun q => ∃ p lo hi, x p ∧ (p, lo, hi, q) ∈ n.chr ∧ lo ≤ c ∧ c ≤ hi)

/-- The set of states a text leads the subset construction to. -/
def drun (n : Nfa) : (Nat → Prop) → List Nat → Nat → Prop
  | x, [] => x
  | x, c :: cs => drun n (dstep n x c) cs

/-- A text that begins with a character leads somewhere by joins by
nothing, one join by the character, and the rest of the text. -/
theorem path_cons {n : Nfa} {p t c : Nat} {cs : List Nat} :
    Path n p (c :: cs) t ↔
      ∃ p1 lo hi q, Path n p [] p1 ∧ (p1, lo, hi, q) ∈ n.chr ∧ lo ≤ c ∧ c ≤ hi ∧ Path n q cs t := by
  constructor
  · intro h
    generalize hs : c :: cs = s at h
    induction h with
    | nil p => cases hs
    | eps he _ ih =>
      obtain ⟨p1, lo, hi, q, h1, h2, h3, h4, h5⟩ := ih hs
      exact ⟨p1, lo, hi, q, Path.eps he h1, h2, h3, h4, h5⟩
    | chr he g1 g2 hp _ =>
      cases hs
      exact ⟨_, _, _, _, Path.nil _, he, g1, g2, hp⟩
  · rintro ⟨p1, lo, hi, q, h1, h2, h3, h4, h5⟩
    simpa using Path.trans h1 (Path.chr h2 h3 h4 h5)

/-- From a closed set, the subset construction is in exactly the states the
text leads to from the set. -/
theorem drun_iff (n : Nfa) : ∀ (s : List Nat) (x : Nat → Prop) (q : Nat),
    drun n (eclose n x) s q ↔ ∃ p, x p ∧ Path n p s q
  | [], _, _ => Iff.rfl
  | c :: cs, x, q => by
    show drun n (dstep n (eclose n x) c) cs q ↔ _
    unfold dstep
    rw [drun_iff n cs]
    constructor
    · rintro ⟨q', ⟨p1, lo, hi, ⟨p, hx, hp⟩, he, h1, h2⟩, hq⟩
      exact ⟨p, hx, path_cons.mpr ⟨p1, lo, hi, q', hp, he, h1, h2, hq⟩⟩
    · rintro ⟨p, hx, hp⟩
      obtain ⟨p1, lo, hi, q', h1, h2, h3, h4, h5⟩ := path_cons.mp hp
      exact ⟨q', ⟨p1, lo, hi, ⟨p, hx, h1⟩, h2, h3, h4⟩, h5⟩

/-- The rows a set of states accepts for (`rstates`): those with an
accepting state in the set. -/
def rows (n : Nfa) (x : Nat → Prop) (i : Nat) : Prop := ∃ a, (a, i) ∈ n.acc ∧ x a

/-- **The subset construction accepts for a row the texts the row's
expression matches.** Started at the closure of state 0 and run on a text,
it is in a set that accepts for row `i` exactly when the expression of row
`i` matches the text. -/
theorem rows_iff (rs : List Re) (i : Nat) (s : List Nat) :
    rows (build rs) (drun (build rs) (eclose (build rs) (· = 0)) s) i ↔
      ∃ r, rs[i]? = some r ∧ Matches r s := by
  rw [← build_iff]
  constructor
  · rintro ⟨a, ha, hx⟩
    obtain ⟨p, rfl, hp⟩ := (drun_iff _ s _ a).mp hx
    exact ⟨a, ha, hp⟩
  · rintro ⟨a, ha, hp⟩
    exact ⟨a, ha, (drun_iff _ s _ a).mpr ⟨0, rfl, hp⟩⟩

/-- The first row the subset construction accepts for is the row `firstRow`
gives. -/
theorem firstRow_rows (rs : List Re) (s : List Nat) (i : Nat) :
    firstRow rs s = some i ↔
      rows (build rs) (drun (build rs) (eclose (build rs) (· = 0)) s) i ∧
        ∀ j, j < i → ¬ rows (build rs) (drun (build rs) (eclose (build rs) (· = 0)) s) j := by
  have key : ∀ (rs : List Re) (i : Nat), firstRow rs s = some i ↔
      (∃ r, rs[i]? = some r ∧ Matches r s) ∧ ∀ j, j < i → ¬ ∃ r, rs[j]? = some r ∧ Matches r s := by
    intro rs
    induction rs with
    | nil => intro i; simp [firstRow]
    | cons r rs ih =>
      intro i
      simp only [firstRow]
      by_cases ha : accepts r s = true
      · rw [if_pos ha]
        have hm := (accepts_iff s r).mp ha
        constructor
        · intro h
          cases h
          exact ⟨⟨r, by simp, hm⟩, fun j hj => by omega⟩
        · rintro ⟨_, h2⟩
          cases i with
          | zero => rfl
          | succ i => exact (h2 0 (Nat.succ_pos _) ⟨r, by simp, hm⟩).elim
      · rw [if_neg ha]
        have hm : ¬ Matches r s := fun h => ha ((accepts_iff s r).mpr h)
        cases i with
        | zero =>
          constructor
          · intro h
            cases hf : firstRow rs s <;> simp [hf] at h
          · rintro ⟨⟨r', hr, hm'⟩, _⟩
            simp at hr
            cases hr
            exact (hm hm').elim
        | succ i =>
          have e : (firstRow rs s).map (· + 1) = some (i + 1) ↔ firstRow rs s = some i := by
            cases hf : firstRow rs s <;> simp
          rw [e, ih i]
          constructor
          · rintro ⟨⟨r', hr, hm'⟩, h2⟩
            refine ⟨⟨r', by simpa using hr, hm'⟩, ?_⟩
            intro j hj
            cases j with
            | zero =>
              rintro ⟨r', hr', hm''⟩
              simp at hr'
              cases hr'
              exact hm hm''
            | succ j =>
              rintro ⟨r', hr', hm''⟩
              exact h2 j (by omega) ⟨r', by simpa using hr', hm''⟩
          · rintro ⟨⟨r', hr, hm'⟩, h2⟩
            refine ⟨⟨r', by simpa using hr, hm'⟩, ?_⟩
            rintro j hj ⟨r', hr', hm''⟩
            exact h2 (j + 1) (by omega) ⟨r', by simpa using hr', hm''⟩
  rw [key rs i, rows_iff]
  constructor
  · rintro ⟨h1, h2⟩
    exact ⟨h1, fun j hj hr => h2 j hj ((rows_iff rs j s).mp hr)⟩
  · rintro ⟨h1, h2⟩
    exact ⟨h1, fun j hj hr => h2 j hj ((rows_iff rs j s).mpr hr)⟩

/-- `linkStateF` as it was: a repetition came back to the state it was
joined from. -/
def linkOld : Re → Nat → Nat → Nfa → Nfa
  | .none, _, _, n => n
  | .eps, self, succ, n => n.addEps self succ
  | .range lo hi, self, succ, n => n.addChr self lo hi succ
  | .star v, self, succ, n => (linkOld v self self n).addEps self succ
  | .alt a b, self, succ, n =>
    let l := n.size
    let n1 := linkOld a l succ n.fresh
    let r := n1.size
    let n2 := linkOld b r succ n1.fresh
    (n2.addEps self l).addEps self r
  | .seq a b, self, succ, n =>
    let r := n.size
    let n1 := linkOld b r succ n.fresh
    linkOld a self r n1

/-- **Why a repetition has a state of its own.** `(a*b)*`, as the reader
makes it of `a)*b)*` (a repetition whose body begins with a repetition),
does not match `a`; joined the old way, `a` led from the start to the
end. -/
theorem linkOld_wrong :
    ¬ Matches (.star (.seq (.star (.range 97 97)) (.range 98 98))) [97] ∧
      Path (linkOld (.star (.seq (.star (.range 97 97)) (.range 98 98))) 1 0 ⟨2, [], [], []⟩)
        1 [97] 0 := by
  constructor
  · intro h
    have := (accepts_iff _ _).mpr h
    revert this
    decide
  · refine Path.chr (lo := 97) (hi := 97) (q := 1) ?_ (Nat.le_refl _) (Nat.le_refl _)
      (Path.eps (q := 0) ?_ (Path.nil _))
    · decide
    · decide

/-! ### The same, run

`eclose` and `drun` say which states; these compute them, so that the
automaton `build` makes can be run on a text and compared with the
compiler's. -/

/-- The states one state is joined to by nothing. -/
def epsSucc (n : Nfa) (p : Nat) : List Nat := (n.eps.filter (fun e => e.1 == p)).map (·.2)

theorem mem_epsSucc {n : Nfa} {p q : Nat} : q ∈ epsSucc n p ↔ (p, q) ∈ n.eps := by
  simp only [epsSucc, List.mem_map, List.mem_filter]
  constructor
  · rintro ⟨⟨a, b⟩, ⟨he, hb⟩, rfl⟩
    have : a = p := by simpa using hb
    exact this ▸ he
  · intro h
    exact ⟨(p, q), ⟨h, by simp⟩, rfl⟩

/-- The closure over joins by nothing, by a list of states still to look at
and a list of those looked at. It gives up when it has taken `fuel`
steps. -/
def closeAux (n : Nfa) : Nat → List Nat → List Nat → Option (List Nat)
  | _, [], vis => some vis
  | 0, _ :: _, _ => none
  | f + 1, p :: todo, vis =>
    if p ∈ vis then closeAux n f todo vis else closeAux n f (epsSucc n p ++ todo) (p :: vis)

/-- What `closeAux` gives, when it gives anything: a list with every state
it was handed, closed under joins by nothing, and with nothing that is not
reached from a state it was handed. -/
theorem closeAux_spec (n : Nfa) : ∀ (f : Nat) (todo vis v : List Nat),
    closeAux n f todo vis = some v →
    (∀ p, p ∈ vis → ∀ q, (p, q) ∈ n.eps → q ∈ vis ∨ q ∈ todo) →
    (∀ x, x ∈ vis ∨ x ∈ todo → x ∈ v) ∧ (∀ p, p ∈ v → ∀ q, (p, q) ∈ n.eps → q ∈ v) ∧
      (∀ x, x ∈ v → x ∈ vis ∨ ∃ p, p ∈ todo ∧ Path n p [] x)
  | f, [], vis, v, h, inv => by
    cases f <;>
    · simp only [closeAux, Option.some.injEq] at h
      subst h
      refine ⟨?_, ?_, fun x hx => Or.inl hx⟩
      · rintro x (hx | hx)
        · exact hx
        · cases hx
      · intro p hp q he
        rcases inv p hp q he with h | h
        · exact h
        · cases h
  | 0, _ :: _, _, _, h, _ => by simp [closeAux] at h
  | f + 1, p :: todo, vis, v, h, inv => by
    simp only [closeAux] at h
    by_cases hp : p ∈ vis
    · rw [if_pos hp] at h
      obtain ⟨a, b, c⟩ := closeAux_spec n f todo vis v h (by
        intro p' hp' q he
        rcases inv p' hp' q he with h1 | h1
        · exact Or.inl h1
        · rcases List.mem_cons.mp h1 with h1 | h1
          · exact Or.inl (h1 ▸ hp)
          · exact Or.inr h1)
      refine ⟨?_, b, ?_⟩
      · rintro x (hx | hx)
        · exact a x (Or.inl hx)
        · rcases List.mem_cons.mp hx with hx | hx
          · exact a x (Or.inl (hx ▸ hp))
          · exact a x (Or.inr hx)
      · intro x hx
        rcases c x hx with h1 | ⟨p', h1, h2⟩
        · exact Or.inl h1
        · exact Or.inr ⟨p', List.mem_cons_of_mem _ h1, h2⟩
    · rw [if_neg hp] at h
      obtain ⟨a, b, c⟩ := closeAux_spec n f (epsSucc n p ++ todo) (p :: vis) v h (by
        intro p' hp' q he
        rcases List.mem_cons.mp hp' with hp' | hp'
        · subst hp'
          exact Or.inr (List.mem_append_left _ (mem_epsSucc.mpr he))
        · rcases inv p' hp' q he with h1 | h1
          · exact Or.inl (List.mem_cons_of_mem _ h1)
          · rcases List.mem_cons.mp h1 with h1 | h1
            · exact Or.inl (h1 ▸ List.mem_cons_self)
            · exact Or.inr (List.mem_append_right _ h1))
      refine ⟨?_, b, ?_⟩
      · rintro x (hx | hx)
        · exact a x (Or.inl (List.mem_cons_of_mem _ hx))
        · rcases List.mem_cons.mp hx with hx | hx
          · exact a x (Or.inl (hx ▸ List.mem_cons_self))
          · exact a x (Or.inr (List.mem_append_right _ hx))
      · intro x hx
        rcases c x hx with h1 | ⟨p', h1, h2⟩
        · rcases List.mem_cons.mp h1 with h1 | h1
          · exact Or.inr ⟨p, List.mem_cons_self, h1 ▸ Path.nil _⟩
          · exact Or.inl h1
        · rcases List.mem_append.mp h1 with h1 | h1
          · exact Or.inr ⟨p, List.mem_cons_self, Path.eps (mem_epsSucc.mp h1) h2⟩
          · exact Or.inr ⟨p', List.mem_cons_of_mem _ h1, h2⟩

/-- A list closed under joins by nothing has every state a member leads to
by them. -/
theorem closed_path {n : Nfa} {v : List Nat} (hc : ∀ p, p ∈ v → ∀ q, (p, q) ∈ n.eps → q ∈ v)
    {p q : Nat} {s : List Nat} (hp : Path n p s q) : s = [] → p ∈ v → q ∈ v := by
  induction hp with
  | nil p => intro _ h; exact h
  | eps he _ ih => intro hs h; exact ih hs (hc _ h _ he)
  | chr _ _ _ _ _ => intro hs; cases hs

/-- **`closeAux` computes `eclose`**, when it does not give up. -/
theorem closeAux_iff {n : Nfa} {f : Nat} {xs v : List Nat} (h : closeAux n f xs [] = some v)
    (q : Nat) : q ∈ v ↔ eclose n (· ∈ xs) q := by
  obtain ⟨a, b, c⟩ := closeAux_spec n f xs [] v h (by intro p hp; cases hp)
  constructor
  · intro hq
    rcases c q hq with h1 | ⟨p, h1, h2⟩
    · cases h1
    · exact ⟨p, h1, h2⟩
  · rintro ⟨p, hp, hpath⟩
    exact closed_path b hpath rfl (a p (Or.inr hp))

/-- The states a character join leads to from a state of the list. -/
def stepL (n : Nfa) (xs : List Nat) (c : Nat) : List Nat :=
  (n.chr.filter (fun e => xs.contains e.1 && decide (e.2.1 ≤ c) && decide (c ≤ e.2.2.1))).map
    (·.2.2.2)

theorem mem_stepL {n : Nfa} {xs : List Nat} {c q : Nat} :
    q ∈ stepL n xs c ↔ ∃ p lo hi, p ∈ xs ∧ (p, lo, hi, q) ∈ n.chr ∧ lo ≤ c ∧ c ≤ hi := by
  simp only [stepL, List.mem_map, List.mem_filter]
  constructor
  · rintro ⟨⟨p, lo, hi, q'⟩, ⟨he, hb⟩, rfl⟩
    simp only [Bool.and_eq_true, List.contains_iff_mem, decide_eq_true_eq] at hb
    exact ⟨p, lo, hi, hb.1.1, he, hb.1.2, hb.2⟩
  · rintro ⟨p, lo, hi, hp, he, h1, h2⟩
    refine ⟨(p, lo, hi, q), ⟨he, ?_⟩, rfl⟩
    simp only [Bool.and_eq_true, List.contains_iff_mem, decide_eq_true_eq]
    exact ⟨⟨hp, h1⟩, h2⟩

/-- The subset construction run on a text, from a list of states. -/
def runL (n : Nfa) (f : Nat) : List Nat → List Nat → Option (List Nat)
  | xs, [] => some xs
  | xs, c :: cs =>
    match closeAux n f (stepL n xs c) [] with
    | none => none
    | some ys => runL n f ys cs

/-- **`runL` computes `drun`**, when it does not give up. -/
theorem runL_iff (n : Nfa) (f : Nat) : ∀ (s : List Nat) (xs ys : List Nat) (x : Nat → Prop),
    (∀ q, q ∈ xs ↔ x q) → runL n f xs s = some ys → ∀ q, q ∈ ys ↔ drun n x s q
  | [], xs, ys, x, hx, h => by
    simp only [runL, Option.some.injEq] at h
    subst h
    exact hx
  | c :: cs, xs, ys, x, hx, h => by
    simp only [runL] at h
    cases hc : closeAux n f (stepL n xs c) [] with
    | none => rw [hc] at h; cases h
    | some zs =>
      rw [hc] at h
      refine runL_iff n f cs zs ys (dstep n x c) ?_ h
      intro q
      rw [closeAux_iff hc q]
      constructor
      · rintro ⟨p, hp, hq⟩
        obtain ⟨p0, lo, hi, h0, he, h1, h2⟩ := mem_stepL.mp hp
        exact ⟨p, ⟨p0, lo, hi, (hx p0).mp h0, he, h1, h2⟩, hq⟩
      · rintro ⟨p, ⟨p0, lo, hi, h0, he, h1, h2⟩, hq⟩
        exact ⟨p, mem_stepL.mpr ⟨p0, lo, hi, (hx p0).mpr h0, he, h1, h2⟩, hq⟩

/-- The first number from `i`, of `k`, of which `p` holds. -/
def firstAcc (p : Nat → Bool) : Nat → Nat → Option Nat
  | 0, _ => none
  | k + 1, i => if p i then some i else firstAcc p k (i + 1)

theorem firstAcc_some {p : Nat → Bool} : ∀ (k i j : Nat), firstAcc p k i = some j →
    p j = true ∧ ∀ m, i ≤ m → m < j → p m = false
  | 0, _, _, h => by simp [firstAcc] at h
  | k + 1, i, j, h => by
    simp only [firstAcc] at h
    by_cases hp : p i = true
    · rw [if_pos hp] at h
      cases h
      exact ⟨hp, fun m h1 h2 => by omega⟩
    · rw [if_neg hp] at h
      obtain ⟨a, b⟩ := firstAcc_some k (i + 1) j h
      refine ⟨a, fun m h1 h2 => ?_⟩
      by_cases hm : m = i
      · subst hm; simpa using hp
      · exact b m (by omega) h2

theorem firstAcc_none {p : Nat → Bool} : ∀ (k i : Nat), firstAcc p k i = none →
    ∀ m, i ≤ m → m < i + k → p m = false
  | 0, _, _ => fun m h1 h2 => by omega
  | k + 1, i, h => by
    simp only [firstAcc] at h
    by_cases hp : p i = true
    · rw [if_pos hp] at h; cases h
    · rw [if_neg hp] at h
      intro m h1 h2
      by_cases hm : m = i
      · subst hm; simpa using hp
      · exact firstAcc_none k (i + 1) h m (by omega) (by omega)

/-- Steps enough for the closures of this automaton (`closeAux_some`). -/
def fuelOf (n : Nfa) : Nat := (n.size + 2) * (n.eps.length + n.chr.length + 2)

/-- **The row the automaton takes for a text**, by running it: the first
row the set of states the text leads to accepts for. The outer `none` is
giving up. -/
def nfaRow (rs : List Re) (s : List Nat) : Option (Option Nat) :=
  let n := build rs
  match closeAux n (fuelOf n) [0] [] with
  | none => none
  | some xs =>
    match runL n (fuelOf n) xs s with
    | none => none
    | some ys =>
      some (firstAcc (fun i => n.acc.any (fun e => e.2 == i && ys.contains e.1)) rs.length 0)

/-- **Run, the automaton takes the first row whose expression matches**:
whatever row `nfaRow` gives is the row `firstRow` gives. -/
theorem nfaRow_eq {rs : List Re} {s : List Nat} {x : Option Nat} (h : nfaRow rs s = some x) :
    x = firstRow rs s := by
  simp only [nfaRow] at h
  cases hc : closeAux (build rs) (fuelOf (build rs)) [0] [] with
  | none => rw [hc] at h; cases h
  | some xs =>
    rw [hc] at h
    dsimp only at h
    cases hr : runL (build rs) (fuelOf (build rs)) xs s with
    | none => rw [hr] at h; cases h
    | some ys =>
      rw [hr] at h
      simp only [Option.some.injEq] at h
      have hx : ∀ q, q ∈ xs ↔ eclose (build rs) (· = 0) q := by
        intro q
        rw [closeAux_iff hc q]
        constructor
        · rintro ⟨p, hp, hq⟩
          exact ⟨p, by simpa using hp, hq⟩
        · rintro ⟨p, hp, hq⟩
          exact ⟨p, by simpa using hp, hq⟩
      have hy := runL_iff (build rs) _ s xs ys _ hx hr
      have hp : ∀ i, (build rs).acc.any (fun e => e.2 == i && ys.contains e.1) = true ↔
          rows (build rs) (drun (build rs) (eclose (build rs) (· = 0)) s) i := by
        intro i
        rw [List.any_eq_true]
        constructor
        · rintro ⟨⟨a, j⟩, he, hb⟩
          simp only [Bool.and_eq_true, beq_iff_eq, List.contains_iff_mem] at hb
          obtain ⟨rfl, ha⟩ := hb
          exact ⟨a, he, (hy a).mp ha⟩
        · rintro ⟨a, he, ha⟩
          refine ⟨(a, i), he, ?_⟩
          simp only [Bool.and_eq_true, beq_iff_eq, List.contains_iff_mem]
          exact ⟨trivial, (hy a).mpr ha⟩
      subst h
      cases hf : firstAcc (fun i => (build rs).acc.any (fun e => e.2 == i && ys.contains e.1))
        rs.length 0 with
      | some j =>
        obtain ⟨a, b⟩ := firstAcc_some _ _ _ hf
        symm
        refine (firstRow_rows rs s j).mpr ⟨(hp j).mp a, ?_⟩
        intro m hm hrow
        have := b m (Nat.zero_le _) hm
        rw [(hp m).mpr hrow] at this
        cases this
      | none =>
        have hn := firstAcc_none _ _ hf
        cases hfr : firstRow rs s with
        | none => rfl
        | some i =>
          have hrow := ((firstRow_rows rs s i).mp hfr).1
          obtain ⟨r, hr', _⟩ := (rows_iff rs i s).mp hrow
          have hi : i < rs.length := by
            rcases Nat.lt_or_ge i rs.length with h | h
            · exact h
            · rw [List.getElem?_eq_none h] at hr'; cases hr'
          have := hn i (Nat.zero_le _) (by omega)
          rw [(hp i).mpr hrow] at this
          cases this

/-! ### The steps are enough -/

/-- Different numbers below `n` are no more than `n`. -/
theorem nodup_bound : ∀ (n : Nat) (l : List Nat), l.Nodup → (∀ x, x ∈ l → x < n) → l.length ≤ n
  | 0, l, _, h => by
    cases l with
    | nil => exact Nat.le_refl _
    | cons a _ => exact absurd (h a List.mem_cons_self) (Nat.not_lt_zero _)
  | n + 1, l, hd, h => by
    have ih := nodup_bound n (l.erase n) (hd.erase n) (by
      intro x hx
      have h1 := (hd.mem_erase_iff).mp hx
      have h2 := h x h1.2
      omega)
    have := List.length_erase (a := n) (l := l)
    by_cases hn : n ∈ l
    · rw [if_pos hn] at this
      have hp : 0 < l.length := List.length_pos_of_mem hn
      omega
    · rw [if_neg hn] at this
      omega

theorem epsSucc_length (n : Nfa) (p : Nat) : (epsSucc n p).length ≤ n.eps.length := by
  simp only [epsSucc, List.length_map]
  exact List.length_filter_le _ _

/-- **`closeAux` does not give up** when it is allowed a step for each state
it was handed and, for each state there is, one more than the joins by
nothing. -/
theorem closeAux_some (n : Nfa) (w : Wf n) : ∀ (f : Nat) (todo vis : List Nat),
    vis.Nodup → (∀ x, x ∈ vis → x < n.size) → (∀ x, x ∈ todo → x < n.size) →
    todo.length + (n.size - vis.length) * (n.eps.length + 1) ≤ f →
    ∃ v, closeAux n f todo vis = some v
  | f, [], vis, _, _, _, _ => by cases f <;> exact ⟨vis, rfl⟩
  | 0, p :: todo, vis, _, _, _, hf => by
    simp only [List.length_cons] at hf
    omega
  | f + 1, p :: todo, vis, hd, hv, ht, hf => by
    simp only [closeAux]
    simp only [List.length_cons] at hf
    by_cases hp : p ∈ vis
    · rw [if_pos hp]
      exact closeAux_some n w f todo vis hd hv (fun x hx => ht x (List.mem_cons_of_mem _ hx))
        (by omega)
    · rw [if_neg hp]
      have hps : p < n.size := ht p List.mem_cons_self
      have hd' : (p :: vis).Nodup := List.nodup_cons.mpr ⟨hp, hd⟩
      have hv' : ∀ x, x ∈ p :: vis → x < n.size := by
        intro x hx
        rcases List.mem_cons.mp hx with hx | hx
        · exact hx ▸ hps
        · exact hv x hx
      have hb := nodup_bound n.size (p :: vis) hd' hv'
      simp only [List.length_cons] at hb
      refine closeAux_some n w f (epsSucc n p ++ todo) (p :: vis) hd' hv' ?_ ?_
      · intro x hx
        rcases List.mem_append.mp hx with hx | hx
        · exact (w.eps p x (mem_epsSucc.mp hx)).2
        · exact ht x (List.mem_cons_of_mem _ hx)
      · have hl := epsSucc_length n p
        simp only [List.length_append, List.length_cons]
        have e : n.size - vis.length = (n.size - (vis.length + 1)) + 1 := by omega
        rw [e, Nat.add_mul] at hf
        omega

theorem stepL_lt {n : Nfa} (w : Wf n) (xs : List Nat) (c : Nat) :
    ∀ x, x ∈ stepL n xs c → x < n.size := by
  intro x hx
  obtain ⟨p, lo, hi, _, he, _, _⟩ := mem_stepL.mp hx
  exact (w.chr p lo hi x he).2

theorem stepL_length (n : Nfa) (xs : List Nat) (c : Nat) : (stepL n xs c).length ≤ n.chr.length := by
  simp only [stepL, List.length_map]
  exact List.length_filter_le _ _

theorem fuelOf_ge (n : Nfa) (k : Nat) (hk : k ≤ n.chr.length + 1) :
    k + (n.size - 0) * (n.eps.length + 1) ≤ fuelOf n := by
  simp only [fuelOf, Nat.sub_zero]
  have h1 : n.size * (n.eps.length + 1) ≤ n.size * (n.eps.length + n.chr.length + 2) :=
    Nat.mul_le_mul_left _ (by omega)
  have h2 : (n.size + 2) * (n.eps.length + n.chr.length + 2) =
      n.size * (n.eps.length + n.chr.length + 2) + 2 * (n.eps.length + n.chr.length + 2) :=
    Nat.add_mul _ _ _
  omega

theorem runL_some (n : Nfa) (w : Wf n) : ∀ (s xs : List Nat), ∃ ys, runL n (fuelOf n) xs s = some ys
  | [], xs => ⟨xs, rfl⟩
  | c :: cs, xs => by
    simp only [runL]
    obtain ⟨v, hv⟩ := closeAux_some n w (fuelOf n) (stepL n xs c) [] List.nodup_nil
      (by intro x hx; cases hx) (stepL_lt w xs c)
      (fuelOf_ge n _ (Nat.le_succ_of_le (stepL_length n xs c)))
    rw [hv]
    exact runL_some n w cs v

/-- The automaton of a column has its joins between states that there
are. -/
theorem build_wf (rs : List Re) : Wf (build rs) ∧ 0 < (build rs).size := by
  have inv : Inv (fun _ => True) 0 (build rs) := by
    refine buildFrom_inv rs _ 0 ⟨Nat.lt_succ_self 0, ⟨?_, ?_⟩, ⟨fun _ => _, ⟨?_, ?_⟩, rfl, ?_⟩, ?_⟩ ?_
    · intro p q h; cases h
    · intro p lo hi q h; cases h
    · intro p q h; cases h
    · intro p lo hi q h; cases h
    · intro a h; cases h
    · intro a j h; cases h
    · intro _ _ _ _ _ _; trivial
  exact ⟨inv.wf, inv.pos⟩

/-- **Run, the automaton of a column takes the first row whose expression
matches the text**, for every column and every text. -/
theorem nfaRow_firstRow (rs : List Re) (s : List Nat) : nfaRow rs s = some (firstRow rs s) := by
  obtain ⟨w, pos⟩ := build_wf rs
  obtain ⟨xs, hx⟩ := closeAux_some (build rs) w (fuelOf (build rs)) [0] [] List.nodup_nil
    (by intro x hx; cases hx)
    (by intro x hx; rw [List.mem_singleton.mp hx]; exact pos)
    (fuelOf_ge (build rs) 1 (Nat.le_add_left _ _))
  obtain ⟨ys, hy⟩ := runL_some (build rs) w s xs
  have h : ∃ x, nfaRow rs s = some x := by
    simp only [nfaRow]
    rw [hx]
    dsimp only
    rw [hy]
    exact ⟨_, rfl⟩
  obtain ⟨x, hx'⟩ := h
  rw [hx', nfaRow_eq hx']

/-! ### The closure, a component at a time

`findEpsClosure` does not close each state by itself. It groups the states
into components whose members all lead to each other by joins by nothing,
and makes one closure for a component: its members, and the closures of the
components its members are joined to, each of which is finished first.
(Made a state at a time, with a state's closure taken from its successors'
before they were finished, the closure was wrong over a cycle of such
joins, which is what `(a*)*` makes.) -/

/-- **A closure made a component at a time is the closure.** Let `comp`
give each state a component whose members lead to each other by joins by
nothing; let `cl c` hold the members of `c` and what the closure of each
other component a member is joined to holds, and nothing else; and let the
components be finished in an order (`rank`) that has a component after
those it is joined to. Then `cl (comp s)` holds exactly the states `s`
leads to by joins by nothing. -/
theorem closure_by_components (n : Nfa) (comp : Nat → Nat) (cl : Nat → Nat → Prop)
    (rank : Nat → Nat)
    (strong : ∀ p q, comp p = comp q → Path n p [] q)
    (made : ∀ c q, cl c q ↔
      comp q = c ∨ ∃ p q', comp p = c ∧ (p, q') ∈ n.eps ∧ comp q' ≠ c ∧ cl (comp q') q)
    (order : ∀ p q', (p, q') ∈ n.eps → comp q' ≠ comp p → rank (comp q') < rank (comp p))
    (s q : Nat) : cl (comp s) q ↔ Path n s [] q := by
  constructor
  · -- by the order the components are finished in
    have key : ∀ (k c : Nat), rank c < k → ∀ s q, comp s = c → cl c q → Path n s [] q := by
      intro k
      induction k with
      | zero => intro c h; omega
      | succ k ih =>
        intro c hc s q hs hq
        rcases (made c q).mp hq with h | ⟨p, q', hp, he, hne, hq'⟩
        · exact strong s q (hs.trans h.symm)
        · have h1 : Path n s [] p := strong s p (hs.trans hp.symm)
          have hr := order p q' he (by rw [hp]; exact hne)
          rw [hp] at hr
          have h2 := ih (comp q') (by omega) q' q rfl hq'
          simpa using Path.trans h1 (Path.eps he h2)
    exact key (rank (comp s) + 1) (comp s) (Nat.lt_succ_self _) s q rfl
  · intro hp
    generalize hw : ([] : List Nat) = w at hp
    induction hp with
    | nil p => exact (made _ _).mpr (Or.inl rfl)
    | @eps p q t w he _ ih =>
      have h := ih hw
      by_cases hc : comp q = comp p
      · rw [hc] at h; exact h
      · exact (made _ _).mpr (Or.inr ⟨p, q, rfl, he, hc, h⟩)
    | chr _ _ _ _ _ => cases hw

end HobbesCore.Regex
