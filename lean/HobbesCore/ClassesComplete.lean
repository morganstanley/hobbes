/-
Whether the search for an instance finds one whenever there is one.

`resolve?_sound` (`Classes.lean`) says that what `resolve?` finds is a
resolution. The other direction is false as it stands, and the examples at
the end of this file are worlds where a constraint has a resolution and the
search finds none, whatever its fuel:

* two instances without variables are for the same types (`twice`): the
  search wants the instance for a constraint's types to be the only one;
* an instance's pattern has a variable under a recursive type (`under`): the
  search matches nothing there;
* an instance needs a constraint with a variable that nothing gives
  (`ungiven`): a resolution may take any type for it, the search has none;
* the search for what the first instance needs does not end (`endless`):
  the search then has no answer, and does not go on to the next instance,
  which would do.

What is true is proved here for the worlds where none of the first three can
happen, which are the worlds of plain instances (`World.plainOn`): there a
search that ends without an instance (`.no`) ends so only where there is no
resolution (`resolve?_no`), and so a constraint that has a resolution is
resolved by every search that ends (`resolve?_complete`). That the search
ends is not proved, and `endless` is why it cannot be for every world; it is
what a run of the search shows.

`World.plainOn` is a function that runs, so that the differential test can
say of each constraint the compiler resolved whether the theorem is about it.
-/
import HobbesCore.Classes

namespace HobbesCore

/-! ## The variables of a type -/

/-- Whether every type variable that is free in a type is below `n`. -/
def Ty.varsBelow : Ty → Nat → Bool
  | .prim _, _ => true
  | .var k, n => decide (k < n)
  | .fn a b, n => a.varsBelow n && b.varsBelow n
  | .arr t, n => t.varsBelow n
  | .farr t _, n => t.varsBelow n
  | .rowNil, _ => true
  | .rowCons _ t r, n => t.varsBelow n && r.varsBelow n
  | .record r, n => r.varsBelow n
  | .variant r, n => r.varsBelow n
  | .mu t, n => t.varsBelow (n + 1)
  | .ex t, n => t.varsBelow (n + 1)
  | .ptr _, _ => true

/-- Substitutions that agree below `n` do the same to a type whose variables are below `n`. -/
theorem Ty.subst_varsBelow (t : Ty) : ∀ (n : Nat) (σ τ : Nat → Ty), t.varsBelow n = true →
    (∀ k, k < n → σ k = τ k) → t.subst σ = t.subst τ := by
  induction t with
  | prim p => intro _ _ _ _ _; rfl
  | ptr n => intro _ _ _ _ _; rfl
  | var k => intro n σ τ hb h; exact h k (of_decide_eq_true hb)
  | fn a b iha ihb =>
    intro n σ τ hb h
    simp only [Ty.varsBelow, Bool.and_eq_true] at hb
    exact congr2 Ty.fn (iha n σ τ hb.1 h) (ihb n σ τ hb.2 h)
  | arr t ih => intro n σ τ hb h; exact congrArg Ty.arr (ih n σ τ hb h)
  | farr t m ih => intro n σ τ hb h; exact congrArg (Ty.farr · m) (ih n σ τ hb h)
  | rowNil => intro _ _ _ _ _; rfl
  | rowCons l t r iht ihr =>
    intro n σ τ hb h
    simp only [Ty.varsBelow, Bool.and_eq_true] at hb
    exact congr2 (Ty.rowCons l) (iht n σ τ hb.1 h) (ihr n σ τ hb.2 h)
  | record r ih => intro n σ τ hb h; exact congrArg Ty.record (ih n σ τ hb h)
  | variant r ih => intro n σ τ hb h; exact congrArg Ty.variant (ih n σ τ hb h)
  | mu t ih =>
    intro n σ τ hb h
    refine congrArg Ty.mu (ih (n + 1) (upTy σ) (upTy τ) hb ?_)
    intro k hk
    cases k with
    | zero => rfl
    | succ k => exact congrArg Ty.shift (h k (by omega))
  | ex t ih =>
    intro n σ τ hb h
    refine congrArg Ty.ex (ih (n + 1) (upTy σ) (upTy τ) hb ?_)
    intro k hk
    cases k with
    | zero => rfl
    | succ k => exact congrArg Ty.shift (h k (by omega))

/-- A substitution does nothing to a type without free variables. -/
theorem Ty.subst_closed (t : Ty) (h : t.varsBelow 0 = true) (σ : Nat → Ty) : t.subst σ = t :=
  (Ty.subst_varsBelow t 0 σ (fun n => .var n) h (fun k hk => absurd hk (Nat.not_lt_zero k))).trans
    (Ty.subst_id' t _ (fun _ => rfl))

/--
Whether `Ty.match?` can match a pattern against every type the pattern is
made into by putting types for its variables: it looks for the variables of a
function, array, record or variant type and its members, and anywhere else
for the same type, so anything else must have no variable.
-/
def Ty.matchable : Ty → Bool
  | .prim _ => true
  | .var _ => true
  | .fn a b => a.matchable && b.matchable
  | .arr t => t.matchable
  | .farr t _ => t.varsBelow 0
  | .rowNil => true
  | .rowCons _ t r => t.matchable && r.matchable
  | .record r => r.matchable
  | .variant r => r.matchable
  | .mu t => t.varsBelow 1
  | .ex t => t.varsBelow 1
  | .ptr _ => true

/-- Whether matching a pattern gives variable `k` a type. -/
def Ty.binds : Ty → Nat → Bool
  | .var n, k => n == k
  | .fn a b, k => a.binds k || b.binds k
  | .arr t, k => t.binds k
  | .rowCons _ t r, k => t.binds k || r.binds k
  | .record r, k => r.binds k
  | .variant r, k => r.binds k
  | _, _ => false

/-! ## Matching a pattern against what it is made into -/

/-- What is bound is what a substitution has. -/
def MatchAgree (σ : Nat → Ty) (bs : List (Option Ty)) : Prop :=
  ∀ k u, nth? bs k = some (some u) → u = σ k

/-- Variable `k` is bound. -/
def MatchBound (bs : List (Option Ty)) (k : Nat) : Prop := ∃ u, nth? bs k = some (some u)

/-- Every variable is bound, to what a substitution has. -/
def MatchFull (σ : Nat → Ty) (bs : List (Option Ty)) : Prop :=
  ∀ k, k < bs.length → nth? bs k = some (some (σ k))

/--
`bs'` is `bs` with more bound, all of it what a substitution has; and it is
`bs` if that had everything bound.
-/
structure MatchExt (σ : Nat → Ty) (bs bs' : List (Option Ty)) : Prop where
  agree : MatchAgree σ bs'
  length : bs'.length = bs.length
  mono : ∀ k, MatchBound bs k → MatchBound bs' k
  full : MatchFull σ bs → bs' = bs

theorem MatchExt.refl {σ : Nat → Ty} {bs : List (Option Ty)} (h : MatchAgree σ bs) : MatchExt σ bs bs :=
  ⟨h, rfl, fun _ hk => hk, fun _ => rfl⟩

theorem MatchExt.trans {σ : Nat → Ty} {a b c : List (Option Ty)} (h1 : MatchExt σ a b) (h2 : MatchExt σ b c) :
    MatchExt σ a c :=
  ⟨h2.agree, h2.length.trans h1.length, fun k hk => h2.mono k (h1.mono k hk), fun hf => by
    have hb := h1.full hf
    have hc := h2.full (hb ▸ hf)
    exact hc.trans hb⟩

theorem bind?_agree : ∀ (bs : List (Option Ty)) (σ : Nat → Ty) (k : Nat), k < bs.length →
    MatchAgree σ bs → ∃ bs', bind? bs k (σ k) = some bs' ∧ MatchExt σ bs bs' ∧ MatchBound bs' k
  | [], _, _, hk, _ => absurd hk (Nat.not_lt_zero _)
  | none :: bs, σ, 0, _, ha => by
    refine ⟨some (σ 0) :: bs, rfl, ⟨?_, rfl, ?_, ?_⟩, ⟨σ 0, rfl⟩⟩
    · intro j u hj
      cases j with
      | zero => exact (Option.some.inj (Option.some.inj hj)).symm
      | succ j => exact ha (j + 1) u hj
    · intro j hj
      cases j with
      | zero =>
        obtain ⟨u, hu⟩ := hj
        cases (Option.some.inj hu)
      | succ j => exact hj
    · intro hf
      have := hf 0 (Nat.succ_pos _)
      cases (Option.some.inj this)
  | some u :: bs, σ, 0, _, ha => by
    have hu : u = σ 0 := ha 0 u rfl
    refine ⟨some u :: bs, ?_, MatchExt.refl ha, ⟨u, rfl⟩⟩
    show (if u = σ 0 then some (some u :: bs) else none) = some (some u :: bs)
    rw [if_pos hu]
  | b :: bs, σ, k + 1, hk, ha => by
    have ha' : MatchAgree (fun j => σ (j + 1)) bs := fun j u hj => ha (j + 1) u hj
    obtain ⟨bs1, h1, hext, hb⟩ :=
      bind?_agree bs (fun j => σ (j + 1)) k (Nat.lt_of_succ_lt_succ hk) ha'
    refine ⟨b :: bs1, ?_, ⟨?_, ?_, ?_, ?_⟩, hb⟩
    · have h1' : bind? bs k (σ (k + 1)) = some bs1 := h1
      cases b with
      | none => show (bind? bs k (σ (k + 1))).map (none :: ·) = _; rw [h1']; rfl
      | some v => show (bind? bs k (σ (k + 1))).map (some v :: ·) = _; rw [h1']; rfl
    · intro j u hj
      cases j with
      | zero => exact ha 0 u hj
      | succ j => exact hext.agree j u hj
    · exact congrArg Nat.succ hext.length
    · intro j hj
      cases j with
      | zero => exact hj
      | succ j => exact hext.mono j hj
    · intro hf
      have hf' : MatchFull (fun j => σ (j + 1)) bs := fun j hj => hf (j + 1) (Nat.succ_lt_succ hj)
      rw [hext.full hf']

/--
A pattern that can be matched is matched by what a substitution makes of it,
whatever of that substitution is bound already; and the match binds the
pattern's variables.
-/
theorem Ty.match?_agree (σ : Nat → Ty) (p : Ty) : ∀ (bs : List (Option Ty)),
    p.matchable = true → p.varsBelow bs.length = true → MatchAgree σ bs →
    ∃ bs', p.match? (p.subst σ) bs = some bs' ∧ MatchExt σ bs bs' ∧
      ∀ k, p.binds k = true → MatchBound bs' k := by
  induction p with
  | prim q =>
    intro bs _ _ ha
    exact ⟨bs, by simp [Ty.match?, Ty.subst], MatchExt.refl ha, fun k hk => by simp [Ty.binds] at hk⟩
  | ptr n =>
    intro bs _ _ ha
    exact ⟨bs, by simp [Ty.match?, Ty.subst], MatchExt.refl ha, fun k hk => by simp [Ty.binds] at hk⟩
  | rowNil =>
    intro bs _ _ ha
    exact ⟨bs, by simp [Ty.match?, Ty.subst], MatchExt.refl ha, fun k hk => by simp [Ty.binds] at hk⟩
  | var n =>
    intro bs _ hb ha
    obtain ⟨bs', h1, hext, hbound⟩ := bind?_agree bs σ n (of_decide_eq_true hb) ha
    refine ⟨bs', h1, hext, ?_⟩
    intro k hk
    have : n = k := by simpa [Ty.binds] using hk
    exact this ▸ hbound
  | fn a b iha ihb =>
    intro bs hm hb ha
    simp only [Ty.matchable, Bool.and_eq_true] at hm
    simp only [Ty.varsBelow, Bool.and_eq_true] at hb
    obtain ⟨bs1, h1, hext1, hb1⟩ := iha bs hm.1 hb.1 ha
    obtain ⟨bs2, h2, hext2, hb2⟩ := ihb bs1 hm.2 (hext1.length ▸ hb.2) hext1.agree
    refine ⟨bs2, ?_, hext1.trans hext2, ?_⟩
    · show (a.match? (a.subst σ) bs).bind (b.match? (b.subst σ)) = some bs2
      rw [h1]; exact h2
    · intro k hk
      simp only [Ty.binds, Bool.or_eq_true] at hk
      cases hk with
      | inl h => exact hext2.mono k (hb1 k h)
      | inr h => exact hb2 k h
  | rowCons l a b iha ihb =>
    intro bs hm hb ha
    simp only [Ty.matchable, Bool.and_eq_true] at hm
    simp only [Ty.varsBelow, Bool.and_eq_true] at hb
    obtain ⟨bs1, h1, hext1, hb1⟩ := iha bs hm.1 hb.1 ha
    obtain ⟨bs2, h2, hext2, hb2⟩ := ihb bs1 hm.2 (hext1.length ▸ hb.2) hext1.agree
    refine ⟨bs2, ?_, hext1.trans hext2, ?_⟩
    · show (if l = l then (a.match? (a.subst σ) bs).bind (b.match? (b.subst σ)) else none) = some bs2
      rw [if_pos rfl, h1]; exact h2
    · intro k hk
      simp only [Ty.binds, Bool.or_eq_true] at hk
      cases hk with
      | inl h => exact hext2.mono k (hb1 k h)
      | inr h => exact hb2 k h
  | arr t ih => intro bs hm hb ha; exact ih bs hm hb ha
  | record r ih => intro bs hm hb ha; exact ih bs hm hb ha
  | variant r ih => intro bs hm hb ha; exact ih bs hm hb ha
  | farr t n _ =>
    intro bs hm _ ha
    have e : (Ty.farr t n).subst σ = .farr t n := congrArg (Ty.farr · n) (Ty.subst_closed t hm σ)
    rw [e]
    exact ⟨bs, by simp [Ty.match?], MatchExt.refl ha, fun k hk => by simp [Ty.binds] at hk⟩
  | mu t _ =>
    intro bs hm _ ha
    have e : (Ty.mu t).subst σ = .mu t := Ty.subst_closed (.mu t) hm σ
    rw [e]
    exact ⟨bs, by simp [Ty.match?], MatchExt.refl ha, fun k hk => by simp [Ty.binds] at hk⟩
  | ex t _ =>
    intro bs hm _ ha
    have e : (Ty.ex t).subst σ = .ex t := Ty.subst_closed (.ex t) hm σ
    rw [e]
    exact ⟨bs, by simp [Ty.match?], MatchExt.refl ha, fun k hk => by simp [Ty.binds] at hk⟩

/-- Patterns matched one after another against what a substitution makes of them. -/
theorem matchAll?_agree (σ : Nat → Ty) : ∀ (ps : List Ty) (bs : List (Option Ty)),
    (∀ p, p ∈ ps → p.matchable = true ∧ p.varsBelow bs.length = true) → MatchAgree σ bs →
    ∃ bs', matchAll? ps (ps.map (·.subst σ)) bs = some bs' ∧ MatchExt σ bs bs' ∧
      ∀ k, ps.any (·.binds k) = true → MatchBound bs' k
  | [], bs, _, ha => ⟨bs, rfl, MatchExt.refl ha, fun k hk => by simp at hk⟩
  | p :: ps, bs, hps, ha => by
    have hp := hps p (List.mem_cons_self ..)
    obtain ⟨bs1, h1, hext1, hb1⟩ := Ty.match?_agree σ p bs hp.1 hp.2 ha
    obtain ⟨bs2, h2, hext2, hb2⟩ := matchAll?_agree σ ps bs1
      (fun q hq => hext1.length ▸ hps q (List.mem_cons_of_mem _ hq)) hext1.agree
    refine ⟨bs2, ?_, hext1.trans hext2, ?_⟩
    · show (p.match? (p.subst σ) bs).bind (matchAll? ps (ps.map (·.subst σ))) = some bs2
      rw [h1]; exact h2
    · intro k hk
      simp only [List.any_cons, Bool.or_eq_true] at hk
      cases hk with
      | inl h => exact hext2.mono k (hb1 k h)
      | inr h => exact hb2 k h

/-- The same for a constraint all of whose types are known. -/
theorem matchKnown?_some : ∀ (ps ts : List Ty) (bs : List (Option Ty)),
    matchKnown? ps (ts.map some) bs = matchAll? ps ts bs
  | [], [], _ => rfl
  | [], _ :: _, _ => rfl
  | _ :: _, [], _ => rfl
  | p :: ps, t :: ts, bs => by
    show (p.match? t bs).bind (matchKnown? ps (ts.map some)) = (p.match? t bs).bind (matchAll? ps ts)
    exact congrArg _ (funext (matchKnown?_some ps ts))

theorem nth?_map {α β : Type} (f : α → β) : ∀ (l : List α) (k : Nat),
    nth? (l.map f) k = (nth? l k).map f
  | [], _ => rfl
  | _ :: _, 0 => rfl
  | _ :: l, k + 1 => nth?_map f l k

/-- With every variable bound, a type whose variables are among them is known. -/
theorem MatchFull.params {σ : Nat → Ty} {bs : List (Option Ty)} (h : MatchFull σ bs) (x : Ty) :
    ∀ k, k < bs.length → params (filled bs x) k = σ k := by
  intro k hk
  show (nth? (bs.map (·.getD x)) k).getD (.prim .unit) = σ k
  rw [nth?_map, h k hk]
  rfl

theorem MatchFull.subst {σ : Nat → Ty} {bs : List (Option Ty)} (h : MatchFull σ bs) (x : Ty) {t : Ty}
    (ht : t.varsBelow bs.length = true) : t.subst (HobbesCore.params (filled bs x)) = t.subst σ :=
  Ty.subst_varsBelow t bs.length _ _ ht (h.params x)

theorem MatchFull.known? {σ : Nat → Ty} {bs : List (Option Ty)} (h : MatchFull σ bs) {t : Ty}
    (ht : t.varsBelow bs.length = true) : t.known? bs = some (t.subst σ) := by
  show (if t.subst (HobbesCore.params (filled bs (.prim .unit))) =
      t.subst (HobbesCore.params (filled bs (.prim .bool))) then
    some (t.subst (HobbesCore.params (filled bs (.prim .unit)))) else none) = some (t.subst σ)
  rw [h.subst _ ht, h.subst _ ht, if_pos rfl]

theorem MatchFull.knownAll {σ : Nat → Ty} {bs : List (Option Ty)} (h : MatchFull σ bs) : ∀ (ts : List Ty),
    (∀ t, t ∈ ts → t.varsBelow bs.length = true) →
    ts.map (·.known? bs) = (ts.map (·.subst σ)).map some
  | [], _ => rfl
  | t :: ts, hts => by
    show t.known? bs :: ts.map (·.known? bs) = some (t.subst σ) :: (ts.map (·.subst σ)).map some
    rw [h.known? (hts t (List.mem_cons_self ..)),
      h.knownAll ts (fun u hu => hts u (List.mem_cons_of_mem _ hu))]

theorem all_isSome_map_some {α : Type} : ∀ (l : List α), (l.map some).all (·.isSome) = true
  | [] => rfl
  | _ :: l => all_isSome_map_some l

theorem allKnown_map_some : ∀ (ts : List Ty), allKnown (ts.map some) = some ts
  | [] => rfl
  | t :: ts => by
    show (allKnown (ts.map some)).map (t :: ·) = some (t :: ts)
    rw [allKnown_map_some ts]; rfl

theorem agrees_self : ∀ (ps : List Ty), agrees ps (ps.map some) = true
  | [] => rfl
  | p :: ps => by
    show (p == p && agrees ps (ps.map some)) = true
    rw [agrees_self ps, beq_self_eq_true]; rfl

theorem agrees_eq : ∀ (ps ts : List Ty), agrees ps (ts.map some) = true → ps = ts
  | [], [], _ => rfl
  | [], _ :: _, h => by cases h
  | _ :: _, [], h => by cases h
  | p :: ps, t :: ts, h => by
    have h' : (p == t && agrees ps (ts.map some)) = true := h
    simp only [Bool.and_eq_true, beq_iff_eq] at h'
    rw [h'.1, agrees_eq ps ts h'.2]

theorem map_subst_closed (σ : Nat → Ty) : ∀ (ps : List Ty), (∀ p, p ∈ ps → p.varsBelow 0 = true) →
    ps.map (·.subst σ) = ps
  | [], _ => rfl
  | p :: ps, h => by
    show p.subst σ :: ps.map (·.subst σ) = p :: ps
    rw [Ty.subst_closed p (h p (List.mem_cons_self ..)) σ,
      map_subst_closed σ ps (fun q hq => h q (List.mem_cons_of_mem _ hq))]

/-! ## Plain instances

An instance is plain when the search can find the types of its variables by
matching its pattern, and needs nothing else to: it takes no record type
apart and asks for no function of types, each of its variables is in its
pattern where a match looks, and its types have no other variable. One
without variables needs nothing.
-/

structure Inst.Plain (i : Inst) : Prop where
  same : i.same = []
  finds : i.finds = []
  guesses : i.guesses = []
  pats : ∀ p, p ∈ i.pats → p.matchable = true ∧ p.varsBelow i.vars = true
  binds : ∀ k, k < i.vars → i.pats.any (·.binds k) = true
  needs : ∀ n, n ∈ i.needs → ∀ t, t ∈ n.tys → t.matchable = true ∧ t.varsBelow i.vars = true
  apart : ∀ p, p ∈ i.apart → p.1.varsBelow i.vars = true ∧ p.2.varsBelow i.vars = true
  ground : i.vars = 0 → i.needs = [] ∧ i.apart = []

/-- Whether an instance is plain, as a function that runs. -/
def Inst.plain (i : Inst) : Bool :=
  i.same.isEmpty && i.finds.isEmpty && i.guesses.isEmpty &&
  i.pats.all (fun p => p.matchable && p.varsBelow i.vars) &&
  (List.range i.vars).all (fun k => i.pats.any (·.binds k)) &&
  i.needs.all (fun n => n.tys.all (fun t => t.matchable && t.varsBelow i.vars)) &&
  i.apart.all (fun p => p.1.varsBelow i.vars && p.2.varsBelow i.vars) &&
  (i.vars != 0 || (i.needs.isEmpty && i.apart.isEmpty))

theorem Inst.plain_Plain {i : Inst} (h : i.plain = true) : i.Plain := by
  simp only [Inst.plain, Bool.and_eq_true] at h
  obtain ⟨⟨⟨⟨⟨⟨⟨h1, h2⟩, h3⟩, h4⟩, h5⟩, h6⟩, h7⟩, h8⟩ := h
  refine ⟨List.isEmpty_iff.mp h1, List.isEmpty_iff.mp h2, List.isEmpty_iff.mp h3, ?_, ?_, ?_, ?_, ?_⟩
  · intro p hp
    have := List.all_eq_true.mp h4 p hp
    simpa only [Bool.and_eq_true] using this
  · intro k hk
    exact List.all_eq_true.mp h5 k (List.mem_range.mpr hk)
  · intro n hn t ht
    have := List.all_eq_true.mp (List.all_eq_true.mp h6 n hn) t ht
    simpa only [Bool.and_eq_true] using this
  · intro p hp
    have := List.all_eq_true.mp h7 p hp
    simpa only [Bool.and_eq_true] using this
  · intro hv
    rw [hv] at h8
    have h8' : (i.needs.isEmpty && i.apart.isEmpty) = true := h8
    simp only [Bool.and_eq_true] at h8'
    exact ⟨List.isEmpty_iff.mp h8'.1, List.isEmpty_iff.mp h8'.2⟩

/--
The classes `S` are a part of a world where the search is plain: every
instance of one of them is plain and needs only constraints of them, and no
two instances without variables are for the same types.
-/
structure World.PlainOn (W : World) (S : List Nat) : Prop where
  plain : ∀ i, i ∈ W.insts → i.cls ∈ S → i.Plain
  closed : ∀ i, i ∈ W.insts → i.cls ∈ S → ∀ n, n ∈ i.needs → n.cls ∈ S
  once : ∀ i, i ∈ W.insts → i.cls ∈ S → i.vars = 0 →
    (W.ground i.cls (i.pats.map some)).length ≤ 1

/-- The same, as a function that runs. -/
def World.plainOn (W : World) (S : List Nat) : Bool :=
  W.insts.all fun i => !S.contains i.cls ||
    (i.plain && i.needs.all (fun n => S.contains n.cls) &&
      (i.vars != 0 || decide ((W.ground i.cls (i.pats.map some)).length ≤ 1)))

theorem World.plainOn_PlainOn {W : World} {S : List Nat} (h : W.plainOn S = true) : W.PlainOn S := by
  have key : ∀ i, i ∈ W.insts → i.cls ∈ S →
      (i.plain = true ∧ i.needs.all (fun n => S.contains n.cls) = true) ∧
        (i.vars != 0 || decide ((W.ground i.cls (i.pats.map some)).length ≤ 1)) = true := by
    intro i hi hS
    have h1 := List.all_eq_true.mp h i hi
    have hc : S.contains i.cls = true := List.contains_iff_mem.mpr hS
    rw [hc] at h1
    have h2 : (i.plain && i.needs.all (fun n => S.contains n.cls) &&
      (i.vars != 0 || decide ((W.ground i.cls (i.pats.map some)).length ≤ 1))) = true := h1
    simpa only [Bool.and_eq_true] using h2
  refine ⟨fun i hi hS => Inst.plain_Plain (key i hi hS).1.1, ?_, ?_⟩
  · intro i hi hS n hn
    exact List.contains_iff_mem.mp (List.all_eq_true.mp (key i hi hS).1.2 n hn)
  · intro i hi hS hv
    have h3 := (key i hi hS).2
    rw [hv] at h3
    exact of_decide_eq_true h3

/-! ## What the search does with a plain instance -/

/-- A search for a constraint did not end without an answer, and its answer is for the constraint. -/
def Answers {W : World} {A : List Constraint} (r : Found (Answer W A)) (c : Constraint) : Prop :=
  r = .stuck ∨ ∃ a, r = .ok a ∧ a.c = c

theorem sameSteps?_plain {i : Inst} (fn : Nat → List Ty → Option Ty) (h1 : i.same = [])
    (h2 : i.finds = []) (h3 : i.guesses = []) (bs : List (Option Ty)) :
    sameSteps? fn i (i.same.length + i.finds.length + i.guesses.length + 1) bs = some bs := by
  rw [h1, h2, h3]
  show ((sameStep? i.same bs).bind (findStep? fn i.finds)).bind (fun bs' =>
    let bs' := guessStep fn i.guesses bs'
    if bs' = bs then some bs else sameSteps? fn i 0 bs') = some bs
  rw [h1, h2, h3]
  show (if bs = bs then some bs else sameSteps? fn i 0 bs) = some bs
  rw [if_pos rfl]

theorem needsStep_cons_none {W : World} {A : List Constraint} (deps : Nat → List (List Nat × Nat))
    (ask : Nat → List (Option Ty) → Found (Answer W A)) (n : Constraint) (ns : List Constraint)
    (got : List (Option (Answer W A))) (bs : List (Option Ty)) :
    needsStep deps ask (n :: ns) (none :: got) bs =
      (if askable (deps n.cls) (n.tys.map (·.known? bs)) then
        match ask n.cls (n.tys.map (·.known? bs)) with
        | .ok a =>
          (match matchAll? n.tys a.c.tys bs with
            | some bs' =>
              (match needsStep deps ask ns got bs' with
                | .ok (got', bs'') => Found.ok (some a :: got', bs'')
                | .no => .no
                | .stuck => .stuck)
            | none => .no)
        | .no =>
          if (n.tys.map (·.known? bs)).all (·.isSome) then .no else
            (match needsStep deps ask ns got bs with
              | .ok (got', bs') => Found.ok (none :: got', bs')
              | .no => .no
              | .stuck => .stuck)
        | .stuck => .stuck
      else
        (match needsStep deps ask ns got bs with
          | .ok (got', bs') => Found.ok (none :: got', bs')
          | .no => .no
          | .stuck => .stuck)) := rfl

/--
With every variable bound, each constraint an instance needs is asked once
with all its types known, and what is bound stays as it is.
-/
theorem needsStep_plain {W : World} {A : List Constraint} (deps : Nat → List (List Nat × Nat))
    (ask : Nat → List (Option Ty) → Found (Answer W A)) (σ : Nat → Ty) (bs : List (Option Ty))
    (hf : MatchFull σ bs) (ha : MatchAgree σ bs) : ∀ (ns : List Constraint),
    (∀ n, n ∈ ns → ∀ t, t ∈ n.tys → t.matchable = true ∧ t.varsBelow bs.length = true) →
    (∀ n, n ∈ ns → Answers (ask n.cls ((n.tys.map (·.subst σ)).map some)) (n.subst σ)) →
    needsStep deps ask ns (ns.map fun _ => none) bs = .stuck ∨
      ∃ got, needsStep deps ask ns (ns.map fun _ => none) bs = .ok (got, bs) ∧
        got.all (·.isSome) = true ∧ (got.filterMap id).map (·.c) = ns.map (·.subst σ)
  | [], _, _ => .inr ⟨[], rfl, rfl, rfl⟩
  | n :: ns, hns, hask => by
    have hq : n.tys.map (·.known? bs) = (n.tys.map (·.subst σ)).map some :=
      hf.knownAll n.tys (fun t ht => (hns n (List.mem_cons_self ..) t ht).2)
    have hall := all_isSome_map_some (n.tys.map (·.subst σ))
    have ih := needsStep_plain deps ask σ bs hf ha ns
      (fun m hm => hns m (List.mem_cons_of_mem _ hm)) (fun m hm => hask m (List.mem_cons_of_mem _ hm))
    have hn := hask n (List.mem_cons_self ..)
    have hk : askable (deps n.cls) ((n.tys.map (·.subst σ)).map some) = true := by
      show ((List.map some (n.tys.map (·.subst σ))).all (·.isSome) || _) = true
      rw [hall]; rfl
    have e := needsStep_cons_none deps ask n ns (ns.map fun _ => none) bs
    rw [hq, if_pos hk] at e
    show needsStep deps ask (n :: ns) (none :: ns.map fun _ => none) bs = .stuck ∨
      ∃ got, needsStep deps ask (n :: ns) (none :: ns.map fun _ => none) bs = .ok (got, bs) ∧
        got.all (·.isSome) = true ∧ (got.filterMap id).map (·.c) = (n :: ns).map (·.subst σ)
    rw [e]
    cases hn with
    | inl hs => left; simp only [hs]
    | inr h =>
      obtain ⟨a, ha', hc⟩ := h
      have hm : matchAll? n.tys a.c.tys bs = some bs := by
        rw [hc]
        obtain ⟨bs', h1, hext, _⟩ := matchAll?_agree σ n.tys bs (hns n (List.mem_cons_self ..)) ha
        show matchAll? n.tys (n.tys.map (·.subst σ)) bs = some bs
        rw [h1, hext.full hf]
      cases ih with
      | inl hs => left; simp only [ha', hm, hs]
      | inr h =>
        obtain ⟨got, hg, hall', hcs⟩ := h
        right
        refine ⟨some a :: got, by simp only [ha', hm, hg], hall', ?_⟩
        show a.c :: (got.filterMap id).map (·.c) = n.subst σ :: ns.map (·.subst σ)
        rw [hc, hcs]

theorem solve_plain {W : World} {A : List Constraint} (i : Inst) (hp : i.Plain)
    (ask : Nat → List (Option Ty) → Found (Answer W A)) (σ : Nat → Ty) (bs : List (Option Ty))
    (hf : MatchFull σ bs) (ha : MatchAgree σ bs) (hlen : bs.length = i.vars)
    (hask : ∀ n, n ∈ i.needs → Answers (ask n.cls ((n.tys.map (·.subst σ)).map some)) (n.subst σ))
    (rounds : Nat) :
    solve i ask (rounds + 1) (i.needs.map fun _ => none) bs = .stuck ∨
      ∃ got, solve i ask (rounds + 1) (i.needs.map fun _ => none) bs = .ok (got, bs) ∧
        (got.filterMap id).map (·.c) = i.needs.map (·.subst σ) := by
  have hs := sameSteps?_plain W.fn hp.same hp.finds hp.guesses
  have hn := needsStep_plain W.deps ask σ bs hf ha i.needs
    (fun n hn t ht => hlen ▸ hp.needs n hn t ht) hask
  rw [solve]
  simp only [hs]
  cases hn with
  | inl h => left; simp only [h]
  | inr h =>
    obtain ⟨got, hg, hall, hcs⟩ := h
    right
    exact ⟨got, by simp only [hg, hall, if_true], hcs⟩

/--
A plain instance at the types a substitution gives, where the search for what
it needs at those types does not end without an answer: the search with the
instance does not either, and its answer is at the same types.
-/
theorem solve?_plain {W : World} {A : List Constraint} (i : Inst) (hp : i.Plain)
    (ask : Nat → List (Option Ty) → Found (Answer W A)) (σ : Nat → Ty)
    (hap : ∀ p, p ∈ i.apart → p.1.subst σ ≠ p.2.subst σ)
    (hask : ∀ n, n ∈ i.needs → Answers (ask n.cls ((n.tys.map (·.subst σ)).map some)) (n.subst σ)) :
    i.solve? ((i.pats.map (·.subst σ)).map some) ask = .stuck ∨
      ∃ s, i.solve? ((i.pats.map (·.subst σ)).map some) ask = .ok s ∧
        i.pats.map (·.subst s.σ) = i.pats.map (·.subst σ) := by
  have ha0 : MatchAgree σ (List.replicate i.vars none) :=
    fun k u h => (nth?_replicate_none _ k u h).elim
  have hl0 : (List.replicate i.vars (none : Option Ty)).length = i.vars := List.length_replicate ..
  obtain ⟨bs, hm, hext, hb⟩ := matchAll?_agree σ i.pats (List.replicate i.vars none)
    (fun p hp' => hl0.symm ▸ hp.pats p hp') ha0
  have hlen : bs.length = i.vars := hext.length.trans hl0
  have hf : MatchFull σ bs := by
    intro k hk
    obtain ⟨u, hu⟩ := hb k (hp.binds k (hlen ▸ hk))
    rw [hu, hext.agree k u hu]
  have hmk : matchKnown? i.pats ((i.pats.map (·.subst σ)).map some) (List.replicate i.vars none) =
      some bs := by
    rw [matchKnown?_some]; exact hm
  have hsub : ∀ t : Ty, t.varsBelow i.vars = true →
      t.subst (params (filled bs (.prim .unit))) = t.subst σ :=
    fun t ht => hf.subst _ (hlen ▸ ht)
  cases solve_plain i hp ask σ bs hf hext.agree hlen hask i.needs.length with
  | inl hs => left; simp only [Inst.solve?, hmk, hs]
  | inr h =>
    obtain ⟨got, hs, hcs⟩ := h
    have hcond : (got.filterMap id).map (·.c) =
          i.needs.map (·.subst (params (filled bs (.prim .unit)))) ∧
        (∀ p, p ∈ i.apart → p.1.subst (params (filled bs (.prim .unit))) ≠
          p.2.subst (params (filled bs (.prim .unit)))) ∧
        (∀ p, p ∈ i.same → p.1.subst (params (filled bs (.prim .unit))) =
          p.2.subst (params (filled bs (.prim .unit)))) ∧
        (∀ p, p ∈ i.finds → W.fn p.1 (p.2.1.map (·.subst (params (filled bs (.prim .unit))))) =
          some (p.2.2.subst (params (filled bs (.prim .unit))))) := by
      refine ⟨?_, ?_, ?_, ?_⟩
      · rw [hcs]
        refine List.map_congr_left (fun n hn => ?_)
        exact congrArg (Constraint.mk n.cls)
          (List.map_congr_left (fun t ht => (hsub t (hp.needs n hn t ht).2).symm))
      · intro p hp'
        rw [hsub _ (hp.apart p hp').1, hsub _ (hp.apart p hp').2]
        exact hap p hp'
      · intro p hp'; rw [hp.same] at hp'; cases hp'
      · intro p hp'; rw [hp.finds] at hp'; cases hp'
    have hk : (i.pats.all (fun p => (p.known? bs).isSome) &&
        i.apart.all (fun p => (p.1.known? bs).isSome && (p.2.known? bs).isSome)) = true := by
      have hk1 : i.pats.all (fun p => (p.known? bs).isSome) = true :=
        List.all_eq_true.mpr (fun p hp' => by rw [hf.known? (hlen ▸ (hp.pats p hp').2)]; rfl)
      have hk2 : i.apart.all (fun p => (p.1.known? bs).isSome && (p.2.known? bs).isSome) = true :=
        List.all_eq_true.mpr (fun p hp' => by
          rw [hf.known? (hlen ▸ (hp.apart p hp').1), hf.known? (hlen ▸ (hp.apart p hp').2)]; rfl)
      rw [hk1, hk2]; rfl
    cases hr : i.solve? ((i.pats.map (·.subst σ)).map some) ask with
    | stuck => exact .inl rfl
    | no =>
      exfalso
      simp only [Inst.solve?, hmk, hs, dif_pos hcond, hk, if_true] at hr
      cases hr
    | ok s =>
      have hr' := hr
      simp only [Inst.solve?, hmk, hs, dif_pos hcond, hk, if_true] at hr'
      cases hr'
      exact .inr ⟨_, rfl, List.map_congr_left (fun p hp' => hsub p (hp.pats p hp').2)⟩

theorem useRec?_c {W : World} {A : List Constraint} (i : Inst) (hi : i ∈ W.insts) (c : Constraint)
    (ask : Nat → List (Option Ty) → Found (Answer W (c :: A))) (a : Answer W A)
    (h : i.useRec? hi c ask = .ok a) : a.c = c := by
  unfold Inst.useRec? at h
  split at h
  · split at h
    · cases h; rfl
    · cases h
  · cases h
  · cases h

theorem useRec?_finds {W : World} {A : List Constraint} (i : Inst) (hi : i ∈ W.insts)
    (c : Constraint) (ask : Nat → List (Option Ty) → Found (Answer W (c :: A)))
    (hcls : c.cls = i.cls)
    (h : i.solve? (c.tys.map some) ask = .stuck ∨
      ∃ s, i.solve? (c.tys.map some) ask = .ok s ∧ i.pats.map (·.subst s.σ) = c.tys) :
    Answers (i.useRec? hi c ask) c := by
  cases h with
  | inl h => left; simp only [Inst.useRec?, h]
  | inr h =>
    obtain ⟨s, hs, hp⟩ := h
    cases s with
    | mk σ ns hap hsame hfinds hneeds =>
      have hc : c = ⟨i.cls, i.pats.map (·.subst σ)⟩ := by
        have hp' : i.pats.map (·.subst σ) = c.tys := hp
        rw [hp', ← hcls]
      cases hr : i.useRec? hi c ask with
      | ok a => exact .inr ⟨a, rfl, useRec?_c i hi c ask a hr⟩
      | stuck =>
        simp only [Inst.useRec?, hs, dif_pos hc] at hr
        cases hr
      | no =>
        simp only [Inst.useRec?, hs, dif_pos hc] at hr
        cases hr

/-! ## The search does not end without an instance where there is one -/

/-- Whatever is taken to hold in `A` is in `A'`. -/
def Within (W : World) (A A' : List Constraint) : Prop :=
  ∀ x, (W.offset? A x).isSome = true → (W.offset? A' x).isSome = true

theorem World.offset?_cons (W : World) (a x : Constraint) (A : List Constraint) :
    (W.offset? (a :: A) x).isSome = (decide (a = x) || (W.offset? A x).isSome) := by
  show (if a = x then some 0 else (W.offset? A x).map (· + (W.memberTys a).length)).isSome = _
  by_cases h : a = x
  · simp [h]
  · simp [h]

theorem Within.cons {W : World} {A A' : List Constraint} (h : Within W A A') (c : Constraint) :
    Within W (c :: A) (c :: A') := by
  intro x hx
  rw [World.offset?_cons] at hx ⊢
  cases hd : decide (c = x) with
  | true => rfl
  | false =>
    rw [hd, Bool.false_or] at hx
    rw [h x hx, Bool.or_true]

theorem Resolves.uncons {W : World} {A : List Constraint} {c : Constraint} {cs : List Constraint}
    {ds : List Term} (h : Resolves W A (c :: cs) ds) :
    (∃ d, Resolves W A [c] d) ∧ ∃ ds', Resolves W A cs ds' := by
  cases h with
  | cons hi hap hs hf hn hr => exact ⟨⟨_, .cons hi hap hs hf hn .nil⟩, _, hr⟩
  | recur hi hap hs hf hn hr => exact ⟨⟨_, .recur hi hap hs hf hn .nil⟩, _, hr⟩
  | assumed ho hr => exact ⟨⟨_, .assumed ho .nil⟩, _, hr⟩

theorem Resolves.each {W : World} {A : List Constraint} : ∀ (cs : List Constraint) (ds : List Term),
    Resolves W A cs ds → ∀ c, c ∈ cs → ∃ d, Resolves W A [c] d
  | [], _, _, _, hc => by cases hc
  | c' :: cs, _, h, c, hc => by
    obtain ⟨h1, ds', h2⟩ := h.uncons
    cases List.mem_cons.mp hc with
    | inl e => exact e ▸ h1
    | inr m => exact Resolves.each cs ds' h2 c m

/--
A resolution of one constraint is the constraint taken to hold, or an
instance at some types with a resolution of each constraint it needs, given
at most the constraint itself besides what was taken to hold.
-/
theorem Resolves.inv {W : World} {A : List Constraint} {c : Constraint} {d : List Term}
    (h : Resolves W A [c] d) :
    (W.offset? A c).isSome = true ∨
    ∃ i σ, i ∈ W.insts ∧ c = ⟨i.cls, i.pats.map (·.subst σ)⟩ ∧
      (∀ p, p ∈ i.apart → p.1.subst σ ≠ p.2.subst σ) ∧
      ∀ n, n ∈ i.needs → ∃ B d, Resolves W B [n.subst σ] d ∧ Within W B (c :: A) := by
  cases h with
  | cons hi hap hs hf hn hr =>
    refine .inr ⟨_, _, hi, rfl, hap, fun n hn' => ?_⟩
    obtain ⟨d, hd⟩ := Resolves.each _ _ hn (n.subst _) (List.mem_map.mpr ⟨n, hn', rfl⟩)
    exact ⟨_, d, hd, fun x hx => by rw [World.offset?_cons, hx, Bool.or_true]⟩
  | recur hi hap hs hf hn hr =>
    refine .inr ⟨_, _, hi, rfl, hap, fun n hn' => ?_⟩
    obtain ⟨d, hd⟩ := Resolves.each _ _ hn (n.subst _) (List.mem_map.mpr ⟨n, hn', rfl⟩)
    exact ⟨_, d, hd, fun x hx => hx⟩
  | assumed ho hr => exact .inl (by rw [ho]; rfl)

theorem World.mem_ground {W : World} {cls : Nat} {q : List (Option Ty)}
    {j : { i : Inst // i ∈ W.insts }} :
    j ∈ W.ground cls q ↔ j.1.vars = 0 ∧ j.1.cls = cls ∧ agrees j.1.pats q = true := by
  simp [World.ground, List.mem_filter, and_assoc]

theorem World.mem_generators {W : World} {cls : Nat} {j : { i : Inst // i ∈ W.insts }} :
    j ∈ W.generators cls ↔ j.1.vars ≠ 0 ∧ j.1.cls = cls := by
  simp [World.generators, List.mem_filter]

/--
In a plain part of a world, the search for a constraint that has a resolution
does not end without an answer, and its answer is for the constraint: so for
a constraint (the first part), and so for the instances with variables of its
class from any one on, when one of them is in a resolution (the second).
-/
theorem search_finds {W : World} {S : List Nat} (hW : W.PlainOn S) : ∀ (fuel : Nat),
    (∀ (A A' : List Constraint) (c : Constraint) (d : List Term), c.cls ∈ S →
      Resolves W A [c] d → Within W A A' → Answers (answer? W fuel A' c.cls (c.tys.map some)) c) ∧
    (∀ (A' : List Constraint) (c : Constraint) (gs : List { i : Inst // i ∈ W.insts }) (i : Inst)
      (hi : i ∈ W.insts) (σ : Nat → Ty), ⟨i, hi⟩ ∈ gs → i.cls ∈ S →
      c = ⟨i.cls, i.pats.map (·.subst σ)⟩ →
      (∀ p, p ∈ i.apart → p.1.subst σ ≠ p.2.subst σ) →
      (∀ n, n ∈ i.needs → ∃ B d, Resolves W B [n.subst σ] d ∧ Within W B (c :: A')) →
      Answers (firstOf? W fuel A' (c.tys.map some) (some c) gs) c)
  | 0 => ⟨fun _ _ _ _ _ _ _ => .inl rfl, fun _ _ _ _ _ _ _ _ _ _ _ => .inl rfl⟩
  | fuel + 1 => by
    obtain ⟨ihA, ihF⟩ := search_finds hW fuel
    have hinst : ∀ (A' : List Constraint) (i : Inst) (hi : i ∈ W.insts) (σ : Nat → Ty), i.cls ∈ S →
        (∀ p, p ∈ i.apart → p.1.subst σ ≠ p.2.subst σ) →
        (∀ n, n ∈ i.needs → ∃ B d, Resolves W B [n.subst σ] d ∧
          Within W B (⟨i.cls, i.pats.map (·.subst σ)⟩ :: A')) →
        Answers (i.useRec? hi ⟨i.cls, i.pats.map (·.subst σ)⟩
          (answer? W fuel (⟨i.cls, i.pats.map (·.subst σ)⟩ :: A')))
          ⟨i.cls, i.pats.map (·.subst σ)⟩ := by
      intro A' i hi σ hS hap hneeds
      refine useRec?_finds i hi _ _ rfl ?_
      exact solve?_plain i (hW.plain i hi hS) _ σ hap (fun n hn => by
        obtain ⟨B, d, hd, hsub⟩ := hneeds n hn
        exact ihA B _ (n.subst σ) d (hW.closed i hi hS n hn) hd hsub)
    refine ⟨?_, ?_⟩
    · intro A A' c d hS hd hsub
      cases c with
      | mk cls tys =>
        show Answers (answer? W (fuel + 1) A' cls (tys.map some)) ⟨cls, tys⟩
        unfold answer?
        simp only [allKnown_map_some]
        split
        · exact .inr ⟨_, rfl, rfl⟩
        · rename_i hoff
          cases hd.inv with
          | inl h =>
            have := hsub _ h
            rw [hoff] at this
            cases this
          | inr h =>
            obtain ⟨i, σ, hi, hc, hap, hneeds0⟩ := h
            cases hc
            have hneeds : ∀ n, n ∈ i.needs → ∃ B d, Resolves W B [n.subst σ] d ∧
                Within W B (⟨i.cls, i.pats.map (·.subst σ)⟩ :: A') := fun n hn =>
              let ⟨B, d, hd, hB⟩ := hneeds0 n hn
              ⟨B, d, hd, fun x hx => hsub.cons _ x (hB x hx)⟩
            have hS' : i.cls ∈ S := hS
            have hclosed : i.vars = 0 → i.pats.map (·.subst σ) = i.pats := fun hv =>
              map_subst_closed σ i.pats (fun p hp => hv ▸ ((hW.plain i hi hS').pats p hp).2)
            split
            · rename_i j hg
              have hj : j ∈ W.ground i.cls ((i.pats.map (·.subst σ)).map some) := by
                rw [hg]; exact List.mem_cons_self ..
              obtain ⟨hv, hcls, hag⟩ := World.mem_ground.mp hj
              have hpats := agrees_eq _ _ hag
              have hjS : j.1.cls ∈ S := hcls ▸ hS'
              have pj := hW.plain j.1 j.2 hjS
              obtain ⟨hn0, ha0⟩ := pj.ground hv
              have hcl : j.1.pats.map (·.subst σ) = j.1.pats :=
                map_subst_closed σ j.1.pats (fun p hp => hv ▸ (pj.pats p hp).2)
              have hfin := hinst A' j.1 j.2 σ hjS
                (fun p hp => by rw [ha0] at hp; cases hp) (fun n hn => by rw [hn0] at hn; cases hn)
              have e : (⟨j.1.cls, j.1.pats.map (·.subst σ)⟩ : Constraint) =
                  ⟨i.cls, i.pats.map (·.subst σ)⟩ := by
                rw [hcls, hcl, hpats]
              rw [e] at hfin
              exact hfin
            · rename_i hg
              have hv : i.vars ≠ 0 := by
                intro hv
                have hm : (⟨i, hi⟩ : { i : Inst // i ∈ W.insts }) ∈
                    W.ground i.cls ((i.pats.map (·.subst σ)).map some) :=
                  World.mem_ground.mpr ⟨hv, rfl, by rw [hclosed hv]; exact agrees_self _⟩
                rw [hg] at hm
                cases hm
              exact ihF A' ⟨i.cls, _⟩ (W.generators i.cls) i hi σ
                (World.mem_generators.mpr ⟨hv, rfl⟩) hS' rfl hap hneeds
            · rename_i h1 h2
              exfalso
              cases hl : W.ground i.cls ((i.pats.map (·.subst σ)).map some) with
              | nil => exact h2 hl
              | cons a t =>
                cases t with
                | nil => exact h1 a hl
                | cons b rest =>
                  have ha : a ∈ W.ground i.cls ((i.pats.map (·.subst σ)).map some) := by
                    rw [hl]; exact List.mem_cons_self ..
                  obtain ⟨hv, hcls, hag⟩ := World.mem_ground.mp ha
                  have hpats := agrees_eq _ _ hag
                  have hone := hW.once a.1 a.2 (hcls ▸ hS') hv
                  rw [hcls, hpats, hl] at hone
                  exact absurd hone (by simp)
    · intro A' c gs i hi σ hmem hS hc hap hneeds
      cases gs with
      | nil => cases hmem
      | cons j rest =>
        show Answers (match j.1.useRec? j.2 c (answer? W fuel (c :: A')) with
          | .ok a => .ok a
          | .no => firstOf? W fuel A' (c.tys.map some) (some c) rest
          | .stuck => .stuck) c
        cases hr : j.1.useRec? j.2 c (answer? W fuel (c :: A')) with
        | ok a => exact .inr ⟨a, rfl, useRec?_c _ _ _ _ a hr⟩
        | stuck => exact .inl rfl
        | no =>
          show Answers (firstOf? W fuel A' (c.tys.map some) (some c) rest) c
          refine ihF A' c rest i hi σ ?_ hS hc hap hneeds
          cases List.mem_cons.mp hmem with
          | inr h => exact h
          | inl h =>
            exfalso
            subst h
            subst hc
            have hr' : i.useRec? hi ⟨i.cls, i.pats.map (·.subst σ)⟩
                (answer? W fuel (⟨i.cls, i.pats.map (·.subst σ)⟩ :: A')) = .no := hr
            cases hinst A' i hi σ hS hap hneeds with
            | inl e => cases hr'.symm.trans e
            | inr e =>
              obtain ⟨a, ea, _⟩ := e
              cases hr'.symm.trans ea

/--
In a plain part of a world, a search that ends without an instance ends so
only where there is no resolution.
-/
theorem resolve?_no {W : World} {S : List Nat} (hW : W.PlainOn S) (fuel : Nat) :
    ∀ (cs : List Constraint) (ds : List Term), (∀ c, c ∈ cs → c.cls ∈ S) → Resolves W [] cs ds →
      resolve? W fuel cs ≠ .no
  | [], _, _, _ => fun h => by cases h
  | c :: cs, _, hS, h => by
    obtain ⟨⟨d, hd⟩, ds', hrest⟩ := h.uncons
    have ih := resolve?_no hW fuel cs ds' (fun x hx => hS x (List.mem_cons_of_mem _ hx)) hrest
    have hf := (search_finds hW fuel).1 [] [] c d (hS c (List.mem_cons_self ..)) hd (fun _ hx => hx)
    intro hno
    unfold resolve? at hno
    cases hf with
    | inl hs =>
      simp only [hs] at hno
      cases hno
    | inr hf =>
      obtain ⟨a, ha, hc⟩ := hf
      simp only [ha, hc, if_true] at hno
      cases hr : resolve? W fuel cs with
      | ok ds'' => simp only [hr] at hno; cases hno
      | no => exact ih hr
      | stuck => simp only [hr] at hno; cases hno

/--
**The search finds an instance whenever there is one**, in a plain part of a
world and when it ends: constraints of classes in the part that have a
resolution are resolved by every search that does not run out of fuel.
-/
theorem resolve?_complete {W : World} {S : List Nat} (hW : W.plainOn S = true) {fuel : Nat}
    {cs : List Constraint} {ds : List Term} (hS : ∀ c, c ∈ cs → c.cls ∈ S)
    (h : Resolves W [] cs ds) (hend : resolve? W fuel cs ≠ .stuck) :
    ∃ ds', resolve? W fuel cs = .ok ds' := by
  cases hr : resolve? W fuel cs with
  | ok ds' => exact ⟨ds', rfl⟩
  | no => exact absurd hr (resolve?_no (World.plainOn_PlainOn hW) fuel cs ds hS h)
  | stuck => exact absurd hr hend

/--
So there the search decides whether constraints have a resolution, when it
ends: they have one if and only if it finds one.
-/
theorem resolve?_decides {W : World} {S : List Nat} (hW : W.plainOn S = true) {fuel : Nat}
    {cs : List Constraint} (hS : ∀ c, c ∈ cs → c.cls ∈ S) (hend : resolve? W fuel cs ≠ .stuck) :
    (∃ ds, Resolves W [] cs ds) ↔ ∃ ds, resolve? W fuel cs = .ok ds :=
  ⟨fun ⟨_, h⟩ => resolve?_complete hW hS h hend,
    fun ⟨ds, h⟩ => ⟨ds, resolve?_sound W fuel cs ds h⟩⟩

/-! ## A check that a constraint has no resolution

The search's instances can be other than plain, and then its ending without
an instance says nothing by itself. `refute` is a second, simpler function
that says of a constraint that it has no resolution at all, and is proved
right (`refute_sound`) for every world: it goes through every instance of the
class, in no order, and wants each to be ruled out by something that holds of
every resolution — its pattern does not match, two types it wants the same
cannot be, a function of types it asks for gives nothing or something else,
two types it wants apart are the same, or a constraint it needs has no
resolution, by the same check. It takes nothing from the places the search
looks for a type in (`Inst.guesses`), which say nothing about what a
resolution is. A constraint can be given with only some of its types, and
then the check is for every constraint with those.
-/

/-- Whether variable `k` is bound. -/
def isBound (bs : List (Option Ty)) (k : Nat) : Bool := ((nth? bs k).getD none).isSome

/-- Whether every type variable that is free in a type passes a test. -/
def Ty.varsIn : Ty → (Nat → Bool) → Bool
  | .prim _, _ => true
  | .var k, ok => ok k
  | .fn a b, ok => a.varsIn ok && b.varsIn ok
  | .arr t, ok => t.varsIn ok
  | .farr t _, ok => t.varsIn ok
  | .rowNil, _ => true
  | .rowCons _ t r, ok => t.varsIn ok && r.varsIn ok
  | .record r, ok => r.varsIn ok
  | .variant r, ok => r.varsIn ok
  | .mu t, ok => t.varsIn (fun k => match k with | 0 => true | k + 1 => ok k)
  | .ex t, ok => t.varsIn (fun k => match k with | 0 => true | k + 1 => ok k)
  | .ptr _, _ => true

theorem Ty.subst_varsIn (t : Ty) : ∀ (ok : Nat → Bool) (σ τ : Nat → Ty), t.varsIn ok = true →
    (∀ k, ok k = true → σ k = τ k) → t.subst σ = t.subst τ := by
  induction t with
  | prim p => intro _ _ _ _ _; rfl
  | ptr n => intro _ _ _ _ _; rfl
  | var k => intro ok σ τ hb h; exact h k hb
  | fn a b iha ihb =>
    intro ok σ τ hb h
    simp only [Ty.varsIn, Bool.and_eq_true] at hb
    exact congr2 Ty.fn (iha ok σ τ hb.1 h) (ihb ok σ τ hb.2 h)
  | arr t ih => intro ok σ τ hb h; exact congrArg Ty.arr (ih ok σ τ hb h)
  | farr t m ih => intro ok σ τ hb h; exact congrArg (Ty.farr · m) (ih ok σ τ hb h)
  | rowNil => intro _ _ _ _ _; rfl
  | rowCons l t r iht ihr =>
    intro ok σ τ hb h
    simp only [Ty.varsIn, Bool.and_eq_true] at hb
    exact congr2 (Ty.rowCons l) (iht ok σ τ hb.1 h) (ihr ok σ τ hb.2 h)
  | record r ih => intro ok σ τ hb h; exact congrArg Ty.record (ih ok σ τ hb h)
  | variant r ih => intro ok σ τ hb h; exact congrArg Ty.variant (ih ok σ τ hb h)
  | mu t ih =>
    intro ok σ τ hb h
    refine congrArg Ty.mu (ih _ (upTy σ) (upTy τ) hb ?_)
    intro k hk
    cases k with
    | zero => rfl
    | succ k => exact congrArg Ty.shift (h k hk)
  | ex t ih =>
    intro ok σ τ hb h
    refine congrArg Ty.ex (ih _ (upTy σ) (upTy τ) hb ?_)
    intro k hk
    cases k with
    | zero => rfl
    | succ k => exact congrArg Ty.shift (h k hk)

/-- A type at what is bound, if all its variables are. -/
def Ty.at? (t : Ty) (bs : List (Option Ty)) : Option Ty :=
  if t.varsIn (isBound bs) then some (t.subst (params (filled bs (.prim .unit)))) else none

theorem MatchAgree.params {σ : Nat → Ty} {bs : List (Option Ty)} (h : MatchAgree σ bs) (k : Nat)
    (hk : isBound bs k = true) : HobbesCore.params (filled bs (.prim .unit)) k = σ k := by
  cases hn : nth? bs k with
  | none => simp [isBound, hn] at hk
  | some o =>
    cases o with
    | none => simp [isBound, hn] at hk
    | some u =>
      show (nth? (bs.map (·.getD (.prim .unit))) k).getD (.prim .unit) = σ k
      rw [nth?_map, hn]
      exact h k u hn

/-- What a type is at what is bound, it is at every substitution that has what is bound. -/
theorem Ty.at?_agree {σ : Nat → Ty} {bs : List (Option Ty)} {t a : Ty} (h : MatchAgree σ bs)
    (ha : t.at? bs = some a) : t.subst σ = a := by
  unfold Ty.at? at ha
  split at ha
  · rename_i hv
    cases ha
    exact (Ty.subst_varsIn t _ _ σ hv (fun k hk => h.params k hk)).symm
  · cases ha

/-- The types of a list at what is bound, if all their variables are. -/
def allAt? : List Ty → List (Option Ty) → Option (List Ty)
  | [], _ => some []
  | t :: ts, bs =>
    match t.at? bs, allAt? ts bs with
    | some a, some as => some (a :: as)
    | _, _ => none

theorem allAt?_agree {σ : Nat → Ty} {bs : List (Option Ty)} (h : MatchAgree σ bs) :
    ∀ (ts as : List Ty), allAt? ts bs = some as → ts.map (·.subst σ) = as
  | [], _, ha => by cases ha; rfl
  | t :: ts, as, ha => by
    unfold allAt? at ha
    split at ha
    · rename_i a as' h1 h2
      cases ha
      show t.subst σ :: ts.map (·.subst σ) = a :: as'
      rw [Ty.at?_agree h h1, allAt?_agree h ts as' h2]
    · cases ha

/--
Match a type against one that is known, where a match finds every type the
first can be made into; `none` says that it cannot be made into the other.
-/
def bindFrom (b a' : Ty) (bs : List (Option Ty)) : Option (List (Option Ty)) :=
  if b.matchable && b.varsBelow bs.length then b.match? a' bs else some bs

theorem bindFrom_agree {σ : Nat → Ty} {bs : List (Option Ty)} {b a' : Ty} (h : MatchAgree σ bs)
    (e : b.subst σ = a') : ∃ bs', bindFrom b a' bs = some bs' ∧ MatchAgree σ bs' := by
  unfold bindFrom
  split
  · rename_i hc
    simp only [Bool.and_eq_true] at hc
    obtain ⟨bs', h1, hext, _⟩ := Ty.match?_agree σ b bs hc.1 hc.2 h
    exact ⟨bs', e ▸ h1, hext.agree⟩
  · exact ⟨bs, rfl, h⟩

/-- Go through the pairs of types that have to be the same; `none` where a pair cannot be. -/
def sameB : List (Ty × Ty) → List (Option Ty) → Option (List (Option Ty))
  | [], bs => some bs
  | (a, b) :: ps, bs =>
    match a.at? bs, b.at? bs with
    | some a', some b' => if a' = b' then sameB ps bs else none
    | some a', none => (bindFrom b a' bs).bind (sameB ps)
    | none, some b' => (bindFrom a b' bs).bind (sameB ps)
    | none, none => sameB ps bs

theorem sameB_agree {σ : Nat → Ty} : ∀ (ps : List (Ty × Ty)) (bs : List (Option Ty)),
    MatchAgree σ bs → (∀ p, p ∈ ps → p.1.subst σ = p.2.subst σ) →
    ∃ bs', sameB ps bs = some bs' ∧ MatchAgree σ bs'
  | [], bs, h, _ => ⟨bs, rfl, h⟩
  | (a, b) :: ps, bs, h, hs => by
    have hab : a.subst σ = b.subst σ := hs (a, b) (List.mem_cons_self ..)
    have hrest : ∀ p, p ∈ ps → p.1.subst σ = p.2.subst σ :=
      fun p hp => hs p (List.mem_cons_of_mem _ hp)
    unfold sameB
    split
    · rename_i a' b' h1 h2
      have e : a' = b' := by rw [← Ty.at?_agree h h1, ← Ty.at?_agree h h2]; exact hab
      rw [if_pos e]
      exact sameB_agree ps bs h hrest
    · rename_i a' h1 _
      obtain ⟨bs1, hb, h'⟩ := bindFrom_agree (b := b) h (hab.symm.trans (Ty.at?_agree h h1))
      rw [hb]
      exact sameB_agree ps bs1 h' hrest
    · rename_i b' _ h2
      obtain ⟨bs1, hb, h'⟩ := bindFrom_agree (b := a) h (hab.trans (Ty.at?_agree h h2))
      rw [hb]
      exact sameB_agree ps bs1 h' hrest
    · exact sameB_agree ps bs h hrest

/--
Go through the types that are functions of others; `none` where a function
gives nothing for its arguments, or what the type cannot be.
-/
def findB (fn : Nat → List Ty → Option Ty) :
    List (Nat × List Ty × Ty) → List (Option Ty) → Option (List (Option Ty))
  | [], bs => some bs
  | (f, args, t) :: ps, bs =>
    match allAt? args bs with
    | some args' =>
      (match fn f args' with
        | none => none
        | some r =>
          (match t.at? bs with
            | some t' => if t' = r then findB fn ps bs else none
            | none => (bindFrom t r bs).bind (findB fn ps)))
    | none => findB fn ps bs

theorem findB_agree {σ : Nat → Ty} (fn : Nat → List Ty → Option Ty) :
    ∀ (ps : List (Nat × List Ty × Ty)) (bs : List (Option Ty)), MatchAgree σ bs →
    (∀ p, p ∈ ps → fn p.1 (p.2.1.map (·.subst σ)) = some (p.2.2.subst σ)) →
    ∃ bs', findB fn ps bs = some bs' ∧ MatchAgree σ bs'
  | [], bs, h, _ => ⟨bs, rfl, h⟩
  | (f, args, t) :: ps, bs, h, hs => by
    have hf : fn f (args.map (·.subst σ)) = some (t.subst σ) := hs (f, args, t) (List.mem_cons_self ..)
    have hrest : ∀ p, p ∈ ps → fn p.1 (p.2.1.map (·.subst σ)) = some (p.2.2.subst σ) :=
      fun p hp => hs p (List.mem_cons_of_mem _ hp)
    unfold findB
    split
    · rename_i args' h1
      rw [← allAt?_agree h args args' h1, hf]
      show ∃ bs', (match t.at? bs with
        | some t' => if t' = t.subst σ then findB fn ps bs else none
        | none => (bindFrom t (t.subst σ) bs).bind (findB fn ps)) = some bs' ∧ MatchAgree σ bs'
      split
      · rename_i t' h2
        rw [if_pos (Ty.at?_agree h h2).symm]
        exact findB_agree fn ps bs h hrest
      · obtain ⟨bs1, hb, h'⟩ := bindFrom_agree (b := t) h rfl
        rw [hb]
        exact findB_agree fn ps bs1 h' hrest
    · exact findB_agree fn ps bs h hrest

/-- Both, `n` times, so that what one binds reaches the others. -/
def closeB (fn : Nat → List Ty → Option Ty) (i : Inst) :
    Nat → List (Option Ty) → Option (List (Option Ty))
  | 0, bs => some bs
  | n + 1, bs => ((sameB i.same bs).bind (findB fn i.finds)).bind (closeB fn i n)

theorem closeB_agree {σ : Nat → Ty} (fn : Nat → List Ty → Option Ty) (i : Inst)
    (hsame : ∀ p, p ∈ i.same → p.1.subst σ = p.2.subst σ)
    (hfinds : ∀ p, p ∈ i.finds → fn p.1 (p.2.1.map (·.subst σ)) = some (p.2.2.subst σ)) :
    ∀ (n : Nat) (bs : List (Option Ty)), MatchAgree σ bs →
    ∃ bs', closeB fn i n bs = some bs' ∧ MatchAgree σ bs'
  | 0, bs, h => ⟨bs, rfl, h⟩
  | n + 1, bs, h => by
    obtain ⟨bs1, h1, a1⟩ := sameB_agree i.same bs h hsame
    obtain ⟨bs2, h2, a2⟩ := findB_agree fn i.finds bs1 a1 hfinds
    obtain ⟨bs3, h3, a3⟩ := closeB_agree fn i hsame hfinds n bs2 a2
    refine ⟨bs3, ?_, a3⟩
    show ((sameB i.same bs).bind (findB fn i.finds)).bind (closeB fn i n) = some bs3
    rw [h1]
    show ((findB fn i.finds bs1)).bind (closeB fn i n) = some bs3
    rw [h2]
    exact h3

theorem matchKnown?_agree (σ : Nat → Ty) : ∀ (ps : List Ty) (q : List (Option Ty))
    (bs : List (Option Ty)),
    (∀ p, p ∈ ps → p.matchable = true ∧ p.varsBelow bs.length = true) → MatchAgree σ bs →
    agrees (ps.map (·.subst σ)) q = true →
    ∃ bs', matchKnown? ps q bs = some bs' ∧ MatchAgree σ bs'
  | [], [], bs, _, ha, _ => ⟨bs, rfl, ha⟩
  | [], _ :: _, _, _, _, h => by cases h
  | _ :: _, [], _, _, _, h => by cases h
  | p :: ps, some t :: q, bs, hps, ha, h => by
    have h' : (p.subst σ == t && agrees (ps.map (·.subst σ)) q) = true := h
    simp only [Bool.and_eq_true, beq_iff_eq] at h'
    have hp := hps p (List.mem_cons_self ..)
    obtain ⟨bs1, h1, hext, _⟩ := Ty.match?_agree σ p bs hp.1 hp.2 ha
    obtain ⟨bs2, h2, a2⟩ := matchKnown?_agree σ ps q bs1
      (fun r hr => hext.length ▸ hps r (List.mem_cons_of_mem _ hr)) hext.agree h'.2
    refine ⟨bs2, ?_, a2⟩
    show (p.match? t bs).bind (matchKnown? ps q) = some bs2
    rw [← h'.1, h1]
    exact h2
  | p :: ps, none :: q, bs, hps, ha, h =>
    matchKnown?_agree σ ps q bs (fun r hr => hps r (List.mem_cons_of_mem _ hr)) ha h

theorem agrees_at? {σ : Nat → Ty} {bs : List (Option Ty)} (h : MatchAgree σ bs) : ∀ (ts : List Ty),
    agrees (ts.map (·.subst σ)) (ts.map (·.at? bs)) = true
  | [] => rfl
  | t :: ts => by
    have ih := agrees_at? h ts
    show agrees (t.subst σ :: ts.map (·.subst σ)) (t.at? bs :: ts.map (·.at? bs)) = true
    cases ht : t.at? bs with
    | none => exact ih
    | some a =>
      show (t.subst σ == a && agrees (ts.map (·.subst σ)) (ts.map (·.at? bs))) = true
      rw [ih, Ty.at?_agree h ht, beq_self_eq_true]
      rfl

/--
Whether no resolution of a constraint of which the types `q` are known is by
an instance, given a check `no` that a constraint the instance needs has
none.
-/
def Inst.refuted (W : World) (i : Inst) (q : List (Option Ty))
    (no : Nat → List (Option Ty) → Bool) : Bool :=
  i.pats.all (fun p => p.matchable && p.varsBelow i.vars) &&
  match matchKnown? i.pats q (List.replicate i.vars none) with
  | none => true
  | some bs0 =>
    match closeB W.fn i (i.same.length + i.finds.length + 1) bs0 with
    | none => true
    | some bs =>
      i.apart.any (fun p =>
        match p.1.at? bs, p.2.at? bs with
        | some a, some b => a == b
        | _, _ => false) ||
      i.needs.any (fun n => no n.cls (n.tys.map (·.at? bs)))

theorem Inst.refuted_sound {W : World} {i : Inst} {q : List (Option Ty)}
    {no : Nat → List (Option Ty) → Bool} {σ : Nat → Ty}
    (hq : agrees (i.pats.map (·.subst σ)) q = true)
    (hap : ∀ p, p ∈ i.apart → p.1.subst σ ≠ p.2.subst σ)
    (hsame : ∀ p, p ∈ i.same → p.1.subst σ = p.2.subst σ)
    (hfinds : ∀ p, p ∈ i.finds → W.fn p.1 (p.2.1.map (·.subst σ)) = some (p.2.2.subst σ))
    (hno : ∀ n, n ∈ i.needs → ∀ q', agrees (n.tys.map (·.subst σ)) q' = true →
      no n.cls q' = true → False) :
    i.refuted W q no = false := by
  cases hr : i.refuted W q no with
  | false => rfl
  | true =>
    exfalso
    unfold Inst.refuted at hr
    simp only [Bool.and_eq_true] at hr
    obtain ⟨hpats, hr⟩ := hr
    have hl0 : (List.replicate i.vars (none : Option Ty)).length = i.vars := List.length_replicate ..
    have hps : ∀ p, p ∈ i.pats → p.matchable = true ∧
        p.varsBelow (List.replicate i.vars (none : Option Ty)).length = true := by
      intro p hp
      have := List.all_eq_true.mp hpats p hp
      rw [hl0]
      simpa only [Bool.and_eq_true] using this
    obtain ⟨bs0, h0, a0⟩ := matchKnown?_agree σ i.pats q (List.replicate i.vars none) hps
      (fun k u h => (nth?_replicate_none _ k u h).elim) hq
    obtain ⟨bs, h1, a1⟩ := closeB_agree W.fn i hsame hfinds
      (i.same.length + i.finds.length + 1) bs0 a0
    rw [h0] at hr
    simp only [h1, Bool.or_eq_true, List.any_eq_true] at hr
    cases hr with
    | inl h =>
      obtain ⟨p, hp, hpe⟩ := h
      split at hpe
      · rename_i a b ha hb
        have e : a = b := by simpa using hpe
        exact hap p hp (by rw [Ty.at?_agree a1 ha, Ty.at?_agree a1 hb, e])
      · cases hpe
    | inr h =>
      obtain ⟨n, hn, hne⟩ := h
      exact hno n hn _ (agrees_at? a1 n.tys) hne

/-- Whether one list of types can be of both of two constraints that are partly known. -/
def compat : List (Option Ty) → List (Option Ty) → Bool
  | [], [] => true
  | some a :: p, some b :: q => a == b && compat p q
  | some _ :: p, none :: q => compat p q
  | none :: p, _ :: q => compat p q
  | _, _ => false

theorem compat_of_agrees : ∀ (tys : List Ty) (p q : List (Option Ty)), agrees tys p = true →
    agrees tys q = true → compat p q = true
  | [], [], [], _, _ => rfl
  | [], [], _ :: _, _, h => by cases h
  | [], _ :: _, _, h, _ => by cases h
  | _ :: _, [], _, h, _ => by cases h
  | _ :: _, _ :: _, [], _, h => by cases h
  | t :: tys, some a :: p, some b :: q, h1, h2 => by
    have h1' : (t == a && agrees tys p) = true := h1
    have h2' : (t == b && agrees tys q) = true := h2
    simp only [Bool.and_eq_true, beq_iff_eq] at h1' h2'
    show (a == b && compat p q) = true
    rw [compat_of_agrees tys p q h1'.2 h2'.2, ← h1'.1, ← h2'.1, beq_self_eq_true]
    rfl
  | t :: tys, some a :: p, none :: q, h1, h2 => by
    have h1' : (t == a && agrees tys p) = true := h1
    simp only [Bool.and_eq_true] at h1'
    exact compat_of_agrees tys p q h1'.2 h2
  | t :: tys, none :: p, some b :: q, h1, h2 => by
    have h2' : (t == b && agrees tys q) = true := h2
    simp only [Bool.and_eq_true] at h2'
    exact compat_of_agrees tys p q h1 h2'.2
  | t :: tys, none :: p, none :: q, h1, h2 => compat_of_agrees tys p q h1 h2

/--
Whether a constraint of the class `cls` of which the types `q` are known has
no resolution, whatever its other types are, given constraints taken to hold
that are each of one of the classes and types in `P`; `false` where `fuel`
steps do not show it.
-/
def refute (W : World) : Nat → List (Nat × List (Option Ty)) → Nat → List (Option Ty) → Bool
  | 0, _, _, _ => false
  | fuel + 1, P, cls, q =>
    P.all (fun y => !(y.1 == cls && compat y.2 q)) &&
    W.insts.all (fun i => i.cls != cls || i.refuted W q (refute W fuel ((cls, q) :: P)))

/-- Each constraint taken to hold is of a class and types in `P`. -/
def Covers (W : World) (A : List Constraint) (P : List (Nat × List (Option Ty))) : Prop :=
  ∀ x, (W.offset? A x).isSome = true → ∃ y, y ∈ P ∧ y.1 = x.cls ∧ agrees x.tys y.2 = true

/-- As `Resolves.inv`, with all that holds of the instance's types. -/
theorem Resolves.inv' {W : World} {A : List Constraint} {c : Constraint} {d : List Term}
    (h : Resolves W A [c] d) :
    (W.offset? A c).isSome = true ∨
    ∃ i σ, i ∈ W.insts ∧ c = ⟨i.cls, i.pats.map (·.subst σ)⟩ ∧
      (∀ p, p ∈ i.apart → p.1.subst σ ≠ p.2.subst σ) ∧
      (∀ p, p ∈ i.same → p.1.subst σ = p.2.subst σ) ∧
      (∀ p, p ∈ i.finds → W.fn p.1 (p.2.1.map (·.subst σ)) = some (p.2.2.subst σ)) ∧
      ∀ n, n ∈ i.needs → ∃ B d, Resolves W B [n.subst σ] d ∧ Within W B (c :: A) := by
  cases h with
  | cons hi hap hs hf hn hr =>
    refine .inr ⟨_, _, hi, rfl, hap, hs, hf, fun n hn' => ?_⟩
    obtain ⟨d, hd⟩ := Resolves.each _ _ hn (n.subst _) (List.mem_map.mpr ⟨n, hn', rfl⟩)
    exact ⟨_, d, hd, fun x hx => by rw [World.offset?_cons, hx, Bool.or_true]⟩
  | recur hi hap hs hf hn hr =>
    refine .inr ⟨_, _, hi, rfl, hap, hs, hf, fun n hn' => ?_⟩
    obtain ⟨d, hd⟩ := Resolves.each _ _ hn (n.subst _) (List.mem_map.mpr ⟨n, hn', rfl⟩)
    exact ⟨_, d, hd, fun x hx => hx⟩
  | assumed ho hr => exact .inl (by rw [ho]; rfl)

/--
**Where the check says a constraint has no resolution, it has none**: no
constraint of the class with the known types does, given any constraints
taken to hold that are among those the check was told of.
-/
theorem refute_sound (W : World) : ∀ (fuel : Nat) (P : List (Nat × List (Option Ty))) (cls : Nat)
    (q : List (Option Ty)), refute W fuel P cls q = true →
    ∀ (A : List Constraint) (tys : List Ty) (d : List Term), agrees tys q = true → Covers W A P →
      ¬ Resolves W A [⟨cls, tys⟩] d
  | 0, _, _, _, h => by cases h
  | fuel + 1, P, cls, q, h => by
    intro A tys d hq hcov hres
    have h' : (P.all (fun y => !(y.1 == cls && compat y.2 q)) &&
      W.insts.all (fun i => i.cls != cls ||
        i.refuted W q (refute W fuel ((cls, q) :: P)))) = true := h
    simp only [Bool.and_eq_true] at h'
    obtain ⟨hP, hI⟩ := h'
    cases hres.inv' with
    | inl ho =>
      obtain ⟨y, hy, hc, hag⟩ := hcov _ ho
      have h1 := List.all_eq_true.mp hP y hy
      have hc' : y.1 = cls := hc
      rw [hc', compat_of_agrees tys y.2 q hag hq, beq_self_eq_true] at h1
      cases h1
    | inr hi =>
      obtain ⟨i, σ, hi, hc, hap, hsame, hfinds, hneeds⟩ := hi
      cases hc
      have h1 := List.all_eq_true.mp hI i hi
      have hr : i.refuted W q (refute W fuel ((i.cls, q) :: P)) = false :=
        Inst.refuted_sound hq hap hsame hfinds (fun n hn q' hq' hno => by
          obtain ⟨B, d', hd', hB⟩ := hneeds n hn
          have hd'' : Resolves W B [⟨n.cls, n.tys.map (·.subst σ)⟩] d' := hd'
          refine refute_sound W fuel _ n.cls q' hno B _ d' hq' ?_ hd''
          intro x hx
          have hx' := hB x hx
          rw [World.offset?_cons] at hx'
          simp only [Bool.or_eq_true, decide_eq_true_eq] at hx'
          cases hx' with
          | inl e => exact ⟨(i.cls, q), List.mem_cons_self .., by rw [← e], by rw [← e]; exact hq⟩
          | inr hx' =>
            obtain ⟨y, hy, hy1, hy2⟩ := hcov x hx'
            exact ⟨y, List.mem_cons_of_mem _ hy, hy1, hy2⟩)
      rw [hr] at h1
      simp at h1

/-- So a constraint the check rules out has no resolution, and the search finds none for it. -/
theorem refute_none {W : World} {fuel : Nat} {c : Constraint}
    (h : refute W fuel [] c.cls (c.tys.map some) = true) :
    (¬ ∃ d, Resolves W [] [c] d) ∧ ∀ fuel' ds, resolve? W fuel' [c] ≠ .ok ds := by
  have hno : ¬ ∃ d, Resolves W [] [c] d := fun ⟨d, hd⟩ =>
    refute_sound W fuel [] c.cls _ h [] c.tys d (agrees_self c.tys) (fun x hx => by cases hx) hd
  exact ⟨hno, fun fuel' ds hr => hno ⟨ds, resolve?_sound W fuel' [c] ds hr⟩⟩

/-! ## Where there is a resolution and the search finds none

Four worlds, each with a constraint that has a resolution which no search
finds. The first three have an instance that is not plain, or two instances
for the same types; in the fourth the search does not end.
-/

namespace Unfound

/-- A class of one type, with no member and no dependency. -/
def plainClass : Class := ⟨[], []⟩

/-- An instance with no member that asks only for constraints. -/
abbrev inst (cls vars : Nat) (pats : List Ty) (needs : List Constraint) : Inst :=
  ⟨cls, vars, pats, needs, [], [], [], [], []⟩

/-- Two instances for `int`. -/
def twice : World := ⟨[plainClass], [inst 0 0 [.prim .int] [], inst 0 0 [.prim .int] []], []⟩

theorem twice_resolves : Resolves twice [] [⟨0, [.prim .int]⟩] [] :=
  Resolves.cons (i := inst 0 0 [.prim .int] []) (σ := fun n => .var n) (List.mem_cons_self ..)
    (fun _ h => by cases h) (fun _ h => by cases h) (fun _ h => by cases h) .nil .nil

/-- The search wants one instance for the types, and with two it has none. -/
theorem twice_no (fuel : Nat) : resolve? twice (fuel + 1) [⟨0, [.prim .int]⟩] = .no := rfl

/-- An instance for every recursive type that is one type whatever it is unrolled to. -/
def under : World := ⟨[plainClass], [inst 0 1 [.mu (.var 1)] []], []⟩

theorem under_resolves : Resolves under [] [⟨0, [.mu (.prim .int)]⟩] [] :=
  Resolves.cons (i := inst 0 1 [.mu (.var 1)] []) (σ := fun _ => .prim .int) (List.mem_cons_self ..)
    (fun _ h => by cases h) (fun _ h => by cases h) (fun _ h => by cases h) .nil .nil

/-- The search does not look for a variable under a recursive type. -/
theorem under_no (fuel : Nat) : resolve? under (fuel + 3) [⟨0, [.mu (.prim .int)]⟩] = .no := rfl

/--
An instance for every type that needs the second class at some type, and an
instance of the second class for `int`.
-/
def ungiven : World :=
  ⟨[plainClass, plainClass], [inst 0 2 [.var 0] [⟨1, [.var 1]⟩], inst 1 0 [.prim .int] []], []⟩

theorem ungiven_resolves : Resolves ungiven [] [⟨0, [.prim .bool]⟩] [] :=
  Resolves.cons (i := inst 0 2 [.var 0] [⟨1, [.var 1]⟩])
    (σ := fun n => match n with | 0 => .prim .bool | _ => .prim .int) (List.mem_cons_self ..)
    (fun _ h => by cases h) (fun _ h => by cases h) (fun _ h => by cases h)
    (Resolves.cons (i := inst 1 0 [.prim .int] []) (σ := fun n => .var n)
      (List.mem_cons_of_mem _ (List.mem_cons_self ..))
      (fun _ h => by cases h) (fun _ h => by cases h) (fun _ h => by cases h) .nil .nil)
    .nil

/-- Nothing gives the search the type the instance needs the second class at. -/
theorem ungiven_no (fuel : Nat) : resolve? ungiven (fuel + 3) [⟨0, [.prim .bool]⟩] = .no := rfl

/-- The search with an instance has no answer when a constraint the instance asks first has none. -/
theorem solve?_stuck {W : World} {A : List Constraint} (i : Inst) (q : List (Option Ty))
    (ask : Nat → List (Option Ty) → Found (Answer W A)) (bs : List (Option Ty)) (n : Constraint)
    (ns : List Constraint) (h1 : i.same = []) (h2 : i.finds = []) (h3 : i.guesses = [])
    (hmk : matchKnown? i.pats q (List.replicate i.vars none) = some bs) (hn : i.needs = n :: ns)
    (hk : askable (W.deps n.cls) (n.tys.map (·.known? bs)) = true)
    (hask : ask n.cls (n.tys.map (·.known? bs)) = .stuck) : i.solve? q ask = .stuck := by
  have hsolve : solve i ask (i.needs.length + 1) (i.needs.map fun _ => none) bs = .stuck := by
    rw [solve]
    simp only [sameSteps?_plain W.fn h1 h2 h3]
    rw [hn]
    simp only [List.map_cons]
    rw [needsStep_cons_none, if_pos hk]
    simp only [hask]
  simp only [Inst.solve?, hmk, hsolve]

/--
The first class has two instances for every type, of which the first needs
the second class at some type and the second needs nothing. The second class
says that nothing decides its type, and its instance needs it again.
-/
def endless : World :=
  ⟨[plainClass, ⟨[], [([], 0)]⟩],
    [inst 0 2 [.var 0] [⟨1, [.var 1]⟩], inst 0 1 [.var 0] [], inst 1 1 [.var 0] [⟨1, [.var 0]⟩]], []⟩

theorem endless_resolves : Resolves endless [] [⟨0, [.prim .int]⟩] [] :=
  Resolves.cons (i := inst 0 1 [.var 0] []) (σ := fun _ => .prim .int)
    (List.mem_cons_of_mem _ (List.mem_cons_self ..))
    (fun _ h => by cases h) (fun _ h => by cases h) (fun _ h => by cases h) .nil .nil

theorem endless_mem2 : inst 1 1 [.var 0] [⟨1, [.var 0]⟩] ∈ endless.insts :=
  List.mem_cons_of_mem _ (List.mem_cons_of_mem _ (List.mem_cons_self ..))

/-- The search for the second class at a type that is not known does not end. -/
theorem endless_ask : ∀ (fuel : Nat) (A : List Constraint),
    answer? endless fuel A 1 [none] = .stuck
  | 0, _ => rfl
  | 1, _ => rfl
  | fuel + 2, A => by
    have ih := endless_ask fuel A
    have hs : (inst 1 1 [.var 0] [⟨1, [.var 0]⟩]).solve? [none] (answer? endless fuel A) = .stuck :=
      solve?_stuck _ _ _ [none] ⟨1, [.var 0]⟩ [] rfl rfl rfl rfl rfl rfl ih
    have hg : endless.ground 1 [none] = [] := rfl
    have hgen : endless.generators 1 = [⟨inst 1 1 [.var 0] [⟨1, [.var 0]⟩], endless_mem2⟩] := rfl
    show answer? endless (fuel + 1 + 1) A 1 [none] = .stuck
    unfold answer?
    simp only [allKnown, hg, hgen, firstOf?, Inst.use?, hs]

theorem endless_mem0 : inst 0 2 [.var 0] [⟨1, [.var 1]⟩] ∈ endless.insts := List.mem_cons_self ..

/--
So the search for the first class at `int` does not end, whatever its fuel:
it has no answer from the first instance and does not go on to the second.
-/
theorem endless_stuck : ∀ (fuel : Nat), resolve? endless fuel [⟨0, [.prim .int]⟩] = .stuck
  | 0 => rfl
  | 1 => rfl
  | fuel + 2 => by
    have hs : (inst 0 2 [.var 0] [⟨1, [.var 1]⟩]).solve? [some (.prim .int)]
        (answer? endless fuel [⟨0, [.prim .int]⟩]) = .stuck :=
      solve?_stuck _ _ _ [some (.prim .int), none] ⟨1, [.var 1]⟩ [] rfl rfl rfl rfl rfl rfl
        (endless_ask fuel _)
    have ha : answer? endless (fuel + 2) [] 0 [some (.prim .int)] = .stuck := by
      have hg : endless.ground 0 [some (.prim .int)] = [] := rfl
      have hgen : endless.generators 0 = [⟨inst 0 2 [.var 0] [⟨1, [.var 1]⟩], endless_mem0⟩,
          ⟨inst 0 1 [.var 0] [], List.mem_cons_of_mem _ (List.mem_cons_self ..)⟩] := rfl
      show answer? endless (fuel + 1 + 1) [] 0 [some (.prim .int)] = .stuck
      unfold answer?
      simp only [allKnown, Option.map]
      split
      · rename_i h; cases h
      · simp only [hg, hgen, firstOf?, Inst.useRec?, List.map_cons, List.map_nil, hs]
    unfold resolve?
    simp only [List.map_cons, List.map_nil, ha]

end Unfound

end HobbesCore
