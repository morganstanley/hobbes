/-
The safe subset with the registry, as something that is computed.

`filling_safe_type_safety` (`HobbesCore/Filling.lean`) is of a term that is
`SafeWith Filling`, which is a proposition: that each `newArray`, `newPrim`
and `unsafeSetLength` of the term is inside a function that is one of the
registry's. Here is a function that answers it, `Term.safeB`, and the proof
that where it answers yes the proposition holds. So the theorem can be stated
of what a program computes about a term: `checked_safe_program_memory_safe`
asks that `infer` types the term and that `Term.safeB` is `true` of it, and
nothing else.

Whether a term is a function of the registry is whether it is the same term,
and terms have no equality that is decided (a constant can be a `Float`). So
a term is first read as a `Shape`, a tree that has one; a term with no `float`
or `double` constant in it is told from every other by its shape, so two such
terms with one shape are one term (`Term.eqB_sound`).
-/
import HobbesCore.Filling
import HobbesCore.RegistryNested
import HobbesCore.Check

namespace HobbesCore

/-! ## Two terms that are the same term -/

/-- What a term is written as, to be compared: a tree of its parts. -/
inductive Shape where
  | tag (n : Nat)
  | nat (n : Nat)
  | str (s : String)
  | strs (ls : List String)
  | bool (b : Bool)
  | u8 (c : UInt8)
  | i16 (n : Int16)
  | i32 (n : Int32)
  | i64 (n : Int64)
  | bv (n : BitVec 128)
  | op1 (o : Op1)
  | op2 (o : Op2)
  | prim (p : Prim)
  | bounds (k : Bounds)
  | node (a b : Shape)
  deriving DecidableEq

/-- A constant's shape. A `float` and a `double` have none of their own. -/
def Const.shape : Const → Shape
  | .unit => .tag 0
  | .bool b => .node (.tag 1) (.bool b)
  | .char c => .node (.tag 2) (.u8 c)
  | .byte c => .node (.tag 3) (.u8 c)
  | .short n => .node (.tag 4) (.i16 n)
  | .int n => .node (.tag 5) (.i32 n)
  | .long n => .node (.tag 6) (.i64 n)
  | .int128 n => .node (.tag 7) (.bv n)
  | .float _ => .tag 8
  | .double _ => .tag 9

/-- Whether a constant is neither a `float` nor a `double`. -/
def Const.noFloat : Const → Bool
  | .float _ | .double _ => false
  | _ => true

theorem Const.shape_inj {c d : Const} (hc : c.noFloat = true) (hd : d.noFloat = true)
    (h : c.shape = d.shape) : c = d := by
  cases c <;> cases d <;> simp_all [Const.shape, Const.noFloat]

/-- A term's shape. -/
def Term.shape : Term → Shape
  | .var x => .node (.tag 0) (.nat x)
  | .lit c => .node (.tag 1) c.shape
  | .op1 o a => .node (.tag 2) (.node (.op1 o) a.shape)
  | .op2 o a b => .node (.tag 3) (.node (.op2 o) (.node a.shape b.shape))
  | .ite c t e => .node (.tag 4) (.node c.shape (.node t.shape e.shape))
  | .lam b => .node (.tag 5) b.shape
  | .fixfn b => .node (.tag 6) b.shape
  | .app f a => .node (.tag 7) (.node f.shape a.shape)
  | .let_ e b => .node (.tag 8) (.node e.shape b.shape)
  | .recNil => .node (.tag 9) (.tag 0)
  | .recCons l e r => .node (.tag 10) (.node (.str l) (.node e.shape r.shape))
  | .argCons l e r => .node (.tag 11) (.node (.str l) (.node e.shape r.shape))
  | .proj e l => .node (.tag 12) (.node (.str l) e.shape)
  | .rset e l v => .node (.tag 13) (.node (.str l) (.node e.shape v.shape))
  | .inj l e => .node (.tag 14) (.node (.str l) e.shape)
  | .vcase e l b r => .node (.tag 15) (.node (.str l) (.node e.shape (.node b.shape r.shape)))
  | .absurd e => .node (.tag 16) e.shape
  | .arrNil => .node (.tag 17) (.tag 0)
  | .arrCons e a => .node (.tag 18) (.node e.shape a.shape)
  | .aidx k a i => .node (.tag 19) (.node (.bounds k) (.node a.shape i.shape))
  | .alen a => .node (.tag 20) a.shape
  | .anew n => .node (.tag 21) n.shape
  | .anewz p n => .node (.tag 22) (.node (.prim p) n.shape)
  | .acell k ls a i =>
    .node (.tag 23) (.node (.bounds k) (.node (.strs ls) (.node a.shape i.shape)))
  | .aset k a i v => .node (.tag 24) (.node (.bounds k) (.node a.shape (.node i.shape v.shape)))
  | .acut a n => .node (.tag 25) (.node a.shape n.shape)
  | .fnew n => .node (.tag 26) (.nat n)
  | .fnewz p n => .node (.tag 27) (.node (.prim p) (.nat n))
  | .rnew ls => .node (.tag 28) (.strs ls)
  | .flen a => .node (.tag 29) a.shape
  | .fidx k a i => .node (.tag 30) (.node (.bounds k) (.node a.shape i.shape))
  | .fset k a i v => .node (.tag 31) (.node (.bounds k) (.node a.shape (.node i.shape v.shape)))
  | .fcopy k a s n => .node (.tag 32) (.node (.bounds k) (.node a.shape (.node s.shape n.shape)))
  | .loc l => .node (.tag 33) (.nat l)
  | .roll e => .node (.tag 34) e.shape
  | .unroll e => .node (.tag 35) e.shape
  | .vlift e => .node (.tag 36) e.shape
  | .rtail e => .node (.tag 37) e.shape
  | .pack e => .node (.tag 38) e.shape
  | .unpack e b => .node (.tag 39) (.node e.shape b.shape)

/-- Whether no constant of the term is a `float` or a `double`. -/
def Term.noFloat : Term → Bool
  | .lit c => c.noFloat
  | .var _ | .recNil | .arrNil | .loc _ | .fnew _ | .fnewz _ _ | .rnew _ => true
  | .op1 _ a | .lam a | .fixfn a | .proj a _ | .inj _ a | .absurd a | .alen a | .anew a
  | .anewz _ a | .flen a | .roll a | .unroll a | .vlift a | .rtail a | .pack a => a.noFloat
  | .op2 _ a b | .app a b | .let_ a b | .recCons _ a b | .argCons _ a b | .rset a _ b
  | .arrCons a b | .aidx _ a b | .acell _ _ a b | .acut a b | .fidx _ a b | .unpack a b =>
    a.noFloat && b.noFloat
  | .ite a b c | .vcase a _ b c | .aset _ a b c | .fset _ a b c | .fcopy _ a b c =>
    a.noFloat && b.noFloat && c.noFloat

set_option maxHeartbeats 4000000 in
/-- Two terms with no `float` or `double` constant that have one shape are one term. -/
theorem Term.shape_inj (a : Term) : ∀ b : Term, a.noFloat = true → b.noFloat = true →
    a.shape = b.shape → a = b := by
  induction a <;> intro b ha hb h <;> cases b <;>
    simp only [Term.noFloat, Bool.and_eq_true] at ha hb <;>
    simp [Term.shape] at h
  case lit.lit c d => rw [Const.shape_inj ha hb h]
  all_goals first
    | rfl
    | (congr 1 <;> first | (simp_all; done) | (apply_assumption <;> simp_all))

/-- Whether two terms are the same term, where neither has a `float` or a `double` constant. -/
def Term.eqB (a b : Term) : Bool := a.noFloat && b.noFloat && decide (a.shape = b.shape)

theorem Term.eqB_sound {a b : Term} (h : a.eqB b = true) : a = b := by
  simp only [Term.eqB, Bool.and_eq_true, decide_eq_true_eq] at h
  exact a.shape_inj b h.1.1 h.1.2 h.2

/-! ## A term with no free variable and no address -/

/-- Whether every free variable of the term is below `n`. -/
def Term.closedBelow : Term → Nat → Bool
  | .var x, n => decide (x < n)
  | .lit _, _ | .recNil, _ | .arrNil, _ | .loc _, _ | .fnew _, _ | .fnewz _ _, _ | .rnew _, _ => true
  | .lam b, n => b.closedBelow (n + 1)
  | .fixfn b, n => b.closedBelow (n + 2)
  | .let_ e b, n => e.closedBelow n && b.closedBelow (n + 1)
  | .unpack e b, n => e.closedBelow n && b.closedBelow (n + 1)
  | .vcase e _ b r, n => e.closedBelow n && b.closedBelow (n + 1) && r.closedBelow (n + 1)
  | .op1 _ a, n | .proj a _, n | .inj _ a, n | .absurd a, n | .alen a, n | .anew a, n
  | .anewz _ a, n | .flen a, n | .roll a, n | .unroll a, n | .vlift a, n | .rtail a, n
  | .pack a, n => a.closedBelow n
  | .op2 _ a b, n | .app a b, n | .recCons _ a b, n | .argCons _ a b, n | .rset a _ b, n
  | .arrCons a b, n | .aidx _ a b, n | .acell _ _ a b, n | .acut a b, n | .fidx _ a b, n =>
    a.closedBelow n && b.closedBelow n
  | .ite a b c, n | .aset _ a b c, n | .fset _ a b c, n | .fcopy _ a b c, n =>
    a.closedBelow n && b.closedBelow n && c.closedBelow n

theorem upRen_fixes {ξ : Nat → Nat} {n : Nat} (h : ∀ x, x < n → ξ x = x) :
    ∀ x, x < n + 1 → upRen ξ x = x
  | 0, _ => rfl
  | x + 1, hx => by simp [upRen, h x (by omega)]

theorem upTm_fixes {σ : Nat → Term} {n : Nat} (h : ∀ x, x < n → σ x = .var x) :
    ∀ x, x < n + 1 → upTm σ x = .var x
  | 0, _ => rfl
  | x + 1, hx => by simp [upTm, h x (by omega), Term.rename]

/-- Renaming leaves a term as it is, where it leaves the term's free variables. -/
theorem Term.rename_closedBelow (e : Term) : ∀ (n : Nat) (ξ : Nat → Nat),
    e.closedBelow n = true → (∀ x, x < n → ξ x = x) → e.rename ξ = e := by
  induction e <;> intro n ξ h hξ <;>
    simp only [Term.closedBelow, Bool.and_eq_true, decide_eq_true_eq] at h <;>
    simp only [Term.rename]
  case var x => rw [hξ _ h]
  case lam b ih => rw [ih _ _ h (upRen_fixes hξ)]
  case fixfn b ih => rw [ih _ _ h (upRen_fixes (upRen_fixes hξ))]
  case let_ e b ihe ihb => rw [ihe _ _ h.1 hξ, ihb _ _ h.2 (upRen_fixes hξ)]
  case unpack e b ihe ihb => rw [ihe _ _ h.1 hξ, ihb _ _ h.2 (upRen_fixes hξ)]
  case vcase e l b r ihe ihb ihr =>
    rw [ihe _ _ h.1.1 hξ, ihb _ _ h.1.2 (upRen_fixes hξ), ihr _ _ h.2 (upRen_fixes hξ)]
  all_goals first
    | (rename_i ih; rw [ih _ _ h hξ])
    | (rename_i ih1 ih2; rw [ih1 _ _ h.1 hξ, ih2 _ _ h.2 hξ])
    | (rename_i ih1 ih2 ih3; rw [ih1 _ _ h.1.1 hξ, ih2 _ _ h.1.2 hξ, ih3 _ _ h.2 hξ])

/-- So does a substitution. -/
theorem Term.subst_closedBelow (e : Term) : ∀ (n : Nat) (σ : Nat → Term),
    e.closedBelow n = true → (∀ x, x < n → σ x = .var x) → e.subst σ = e := by
  induction e <;> intro n σ h hσ <;>
    simp only [Term.closedBelow, Bool.and_eq_true, decide_eq_true_eq] at h <;>
    simp only [Term.subst]
  case var x => rw [hσ _ h]
  case lam b ih => rw [ih _ _ h (upTm_fixes hσ)]
  case fixfn b ih => rw [ih _ _ h (upTm_fixes (upTm_fixes hσ))]
  case let_ e b ihe ihb => rw [ihe _ _ h.1 hσ, ihb _ _ h.2 (upTm_fixes hσ)]
  case unpack e b ihe ihb => rw [ihe _ _ h.1 hσ, ihb _ _ h.2 (upTm_fixes hσ)]
  case vcase e l b r ihe ihb ihr =>
    rw [ihe _ _ h.1.1 hσ, ihb _ _ h.1.2 (upTm_fixes hσ), ihr _ _ h.2 (upTm_fixes hσ)]
  all_goals first
    | (rename_i ih; rw [ih _ _ h hσ])
    | (rename_i ih1 ih2; rw [ih1 _ _ h.1 hσ, ih2 _ _ h.2 hσ])
    | (rename_i ih1 ih2 ih3; rw [ih1 _ _ h.1.1 hσ, ih2 _ _ h.1.2 hσ, ih3 _ _ h.2 hσ])

/-- Whether the term has no address in it. -/
def Term.noLoc : Term → Bool
  | .loc _ => false
  | .var _ | .lit _ | .recNil | .arrNil | .fnew _ | .fnewz _ _ | .rnew _ => true
  | .op1 _ a | .lam a | .fixfn a | .proj a _ | .inj _ a | .absurd a | .alen a | .anew a
  | .anewz _ a | .flen a | .roll a | .unroll a | .vlift a | .rtail a | .pack a => a.noLoc
  | .op2 _ a b | .app a b | .let_ a b | .recCons _ a b | .argCons _ a b | .rset a _ b
  | .arrCons a b | .aidx _ a b | .acell _ _ a b | .acut a b | .fidx _ a b | .unpack a b =>
    a.noLoc && b.noLoc
  | .ite a b c | .vcase a _ b c | .aset _ a b c | .fset _ a b c | .fcopy _ a b c =>
    a.noLoc && b.noLoc && c.noLoc

theorem Term.noLoc_clean (T : Nat → Prop) (e : Term) : e.noLoc = true → e.Clean T := by
  induction e <;> intro h <;> simp only [Term.noLoc, Bool.and_eq_true] at h <;>
    simp_all [Term.Clean]

/-- Whether the term is a function as the compiler writes one: closed, with no address in it. -/
def Term.codeB (t : Term) : Bool :=
  (match t with
   | .lam _ | .fixfn _ => true
   | _ => false) && t.closedBelow 0 && t.noLoc

theorem Term.codeB_sound {t : Term} (h : t.codeB = true) : Code t := by
  simp only [Term.codeB, Bool.and_eq_true] at h
  obtain ⟨⟨hf, hc⟩, hl⟩ := h
  refine ⟨fun σ => t.subst_closedBelow 0 σ hc (fun x hx => (Nat.not_lt_zero x hx).elim),
    fun ξ => t.rename_closedBelow 0 ξ hc (fun x hx => (Nat.not_lt_zero x hx).elim),
    t.noLoc_clean _ hl, ?_⟩
  cases t <;> first | exact .lam | exact .fixfn | (simp at hf)

/-! ## The term's allocations are inside functions of a set -/

/-- `Term.Ok`, with a set that is computed. -/
def Term.okB (reg : Term → Bool) : Term → Bool
  | .fixfn b => reg (.fixfn b) || b.okB reg
  | .app f a => (f.okB reg && a.okB reg) || reg (.app f a)
  | .anew _ | .acut _ _ | .fnew _ | .rnew _ => false
  | .var _ | .lit _ | .recNil | .arrNil | .loc _ | .fnewz _ _ => true
  | .op1 _ a | .lam a | .proj a _ | .inj _ a | .absurd a | .alen a
  | .anewz _ a | .flen a | .roll a | .unroll a | .vlift a | .rtail a | .pack a => a.okB reg
  | .op2 _ a b | .let_ a b | .recCons _ a b | .argCons _ a b | .rset a _ b
  | .arrCons a b | .aidx _ a b | .acell _ _ a b | .fidx _ a b | .unpack a b =>
    a.okB reg && b.okB reg
  | .ite a b c | .vcase a _ b c | .aset _ a b c | .fset _ a b c | .fcopy _ a b c =>
    a.okB reg && b.okB reg && c.okB reg

theorem Term.okB_sound {R : Term → Prop} {reg : Term → Bool} (hR : ∀ F, reg F = true → R F)
    (e : Term) : e.okB reg = true → e.Ok R := by
  induction e <;> intro h <;>
    simp only [Term.okB, Bool.and_eq_true, Bool.or_eq_true] at h
  case fixfn b ih => exact h.elim (fun h => .inl (hR _ h)) (fun h => .inr (ih h))
  case app f a ihf iha => exact h.elim (fun h => .inl ⟨ihf h.1, iha h.2⟩) (fun h => .inr (hR _ h))
  all_goals simp_all [Term.Ok]

/-! ## The registry -/

/-- The functions of `Filling0` that are one term each. -/
def filling0Fns : List Term :=
  [repeatFn, rangeFn, newBitvecFn, reverseFn, selectRangeFn, mapFn, mapIdxFn, scanlFn, selectFn,
   unzipFn, mapRangeFn, mapCFn, filterMapFn, concatFn, zipWithG elementFn elementFn,
   fmapG applyFn elementFn, fmapG applyCFn elementFn, ffilterMMapG applyFn elementFn,
   ffilterMMapG applyCFn elementFn, sliceFn, takeSFn, toArrayFn, selectKeysFn,
   mergeWithFn, cmergeWithFn, mergeGroupsFn, zipFn, selectKeysFromFn, foldGroupsFn,
   foldGroupsCFn, showSAElemsFn, fixedCAStrFn, whereBFn, selectBFn, rangeIFn, foldGroupsUFn,
   mergeGroupsUFn]

theorem filling0Fns_sound {F : Term} (h : F ∈ filling0Fns) : Filling0 F := by
  simp only [filling0Fns, List.mem_cons, List.not_mem_nil, or_false] at h
  unfold Filling0
  rcases h with rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl |
    rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl |
    rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl <;> simp

/-- The primitive types. -/
def allPrims : List Prim :=
  [.unit, .bool, .char, .byte, .short, .int, .long, .int128, .float, .double]

/-- Whether a term is `fixedRange` at a type `[:long|n:]`, the call that is in the registry. -/
def fixedRangeB : Term → Bool
  | .app f (.argCons l (.let_ u (.fnew n)) r) =>
    decide (n < 2 ^ 63) && (Term.app f (.argCons l (.let_ u (.fnew n)) r)).eqB (fixedRangeTm n)
  | _ => false

theorem fixedRangeB_sound {F : Term} (h : fixedRangeB F = true) :
    ∃ n, n < 2 ^ 63 ∧ F = fixedRangeTm n := by
  unfold fixedRangeB at h
  split at h
  · simp only [Bool.and_eq_true, decide_eq_true_eq] at h
    exact ⟨_, h.1, Term.eqB_sound h.2⟩
  · cases h

/-- Whether a term is `fmap` over a fixed-length array of some length, with either `apply`. -/
def fixedFmapB : Term → Bool
  | .fixfn (.app g (.argCons l0 a0 (.argCons l1 a1 (.argCons l2 a2
      (.argCons l3 (.let_ u (.fnew n)) r))))) =>
    decide (n < 2 ^ 63) &&
      ((Term.fixfn (.app g (.argCons l0 a0 (.argCons l1 a1 (.argCons l2 a2
          (.argCons l3 (.let_ u (.fnew n)) r)))))).eqB (fixedFmapG applyFn n) ||
       (Term.fixfn (.app g (.argCons l0 a0 (.argCons l1 a1 (.argCons l2 a2
          (.argCons l3 (.let_ u (.fnew n)) r)))))).eqB (fixedFmapG applyCFn n))
  | _ => false

theorem fixedFmapB_sound {F : Term} (h : fixedFmapB F = true) :
    ∃ n, n < 2 ^ 63 ∧ (F = fixedFmapG applyFn n ∨ F = fixedFmapG applyCFn n) := by
  unfold fixedFmapB at h
  split at h
  · simp only [Bool.and_eq_true, Bool.or_eq_true, decide_eq_true_eq] at h
    exact ⟨_, h.1, h.2.imp Term.eqB_sound Term.eqB_sound⟩
  · cases h

/-- `selectKeys`, `selectKeysFrom`, `foldGroups`, `foldGroupsC` and `mergeGroups` at keys of each
primitive type. -/
def keyedFns : List Term :=
  allPrims.flatMap (fun P =>
    [selectKeysG P, selectKeysFromG P, foldGroupsG P, foldGroupsCG P, mergeGroupsG P])

theorem keyedFns_sound {F : Term} (h : F ∈ keyedFns) : Filling0 F := by
  simp only [keyedFns, List.mem_flatMap, List.mem_cons, List.not_mem_nil, or_false] at h
  obtain ⟨P, _, rfl | rfl | rfl | rfl | rfl⟩ := h
  · unfold Filling0
    iterate 34 apply Or.inr
    exact .inl ⟨P, rfl⟩
  · unfold Filling0
    iterate 35 apply Or.inr
    exact .inl ⟨P, rfl⟩
  · unfold Filling0
    iterate 38 apply Or.inr
    exact .inl ⟨P, rfl⟩
  · unfold Filling0
    iterate 39 apply Or.inr
    exact .inl ⟨P, rfl⟩
  · unfold Filling0
    iterate 40 apply Or.inr
    exact .inl ⟨P, rfl⟩

/-- The shapes of the functions of `Filling0`, made once. -/
def filling0Shapes : List Shape := ((filling0Fns ++ keyedFns).filter Term.noFloat).map Term.shape

/-- Whether a term is one of `Filling0`. -/
def filling0B (F : Term) : Bool :=
  (F.noFloat && filling0Shapes.contains F.shape) || fixedRangeB F || fixedFmapB F

theorem filling0B_sound {F : Term} (h : filling0B F = true) : Filling0 F := by
  simp only [filling0B, Bool.or_eq_true, Bool.and_eq_true, List.contains_iff_mem, filling0Shapes,
    List.mem_map, List.mem_filter, List.mem_append] at h
  rcases h with (⟨hF, G, ⟨hG, hn⟩, hs⟩ | h) | h
  · rw [F.shape_inj G hF hn hs.symm]
    exact hG.elim filling0Fns_sound keyedFns_sound
  · obtain ⟨n, hn, rfl⟩ := fixedRangeB_sound h
    unfold Filling0
    iterate 37 apply Or.inr
    exact .inl ⟨n, hn, rfl⟩
  · obtain ⟨n, hn, rfl | rfl⟩ := fixedFmapB_sound h
    · unfold Filling0
      iterate 41 apply Or.inr
      exact .inl ⟨n, hn, rfl⟩
    · unfold Filling0
      iterate 42 apply Or.inr
      exact .inl ⟨n, hn, rfl⟩

/-- Whether a function may be in the code for a member's value (`FnOk Filling0`). -/
def fnOkB (f : Term) : Bool := f.codeB && f.okB filling0B && f.idxOk

theorem fnOkB_sound {f : Term} (h : fnOkB f = true) : FnOk Filling0 f := by
  simp only [fnOkB, Bool.and_eq_true] at h
  exact ⟨Term.codeB_sound h.1.1, Term.okB_sound (fun _ => filling0B_sound) f h.1.2, h.2⟩

/-- `Wrap.Fns`, with what is asked of a function computed. -/
def Wrap.fnsB (p : Term → Bool) : Wrap → Bool
  | .hole => true
  | .proj w _ => w.fnsB p
  | .op1 _ w => w.fnsB p
  | .call f w => p f && w.fnsB p
  | .callWith f g w => p f && p g && w.fnsB p

theorem Wrap.fnsB_sound {P : Term → Prop} {p : Term → Bool} (hp : ∀ f, p f = true → P f) :
    ∀ w : Wrap, w.fnsB p = true → w.Fns P
  | .hole, _ => trivial
  | .proj w _, h => Wrap.fnsB_sound hp w h
  | .op1 _ w, h => Wrap.fnsB_sound hp w h
  | .call f w, h => by
    simp only [Wrap.fnsB, Bool.and_eq_true] at h
    exact ⟨hp f h.1, Wrap.fnsB_sound hp w h.2⟩
  | .callWith f g w, h => by
    simp only [Wrap.fnsB, Bool.and_eq_true] at h
    exact ⟨hp f h.1.1, hp g h.1.2, Wrap.fnsB_sound hp w h.2⟩

/-- `Heads`, computed. -/
def headsAtB (ls : List String) : Nat → Members → Bool
  | _, [] => true
  | k, (l, _) :: rest => decide (idx? (viewLabels ls k) l = some 0) && headsAtB ls (k + 1) rest

theorem headsAtB_sound (ls : List String) : ∀ (ms : Members) (k : Nat),
    headsAtB ls k ms = true → Heads ls k ms
  | [], _, _ => trivial
  | (l, _) :: rest, k, h => by
    simp only [headsAtB, Bool.and_eq_true, decide_eq_true_eq] at h
    exact ⟨h.1, headsAtB_sound ls rest (k + 1) h.2⟩

/--
What a function of the registry's family is made of: whether its record is a
tuple, the record's members, and the code for the value of each.
-/
abbrev IntoParts := Bool × List String × List (String × Wrap)

/-- Whether a term is the function of the registry's family with these parts. -/
def intoFamB (g : IntoParts) (F : Term) : Bool :=
  g.2.2.all (fun p => p.2.fnsB fnOkB) && headsAtB g.2.1 0 (wrapMembers g.2.2) &&
    decide (g.2.1.length = g.2.2.length) && F.eqB (newInto g.1 g.2.1 (wrapMembers g.2.2))

theorem intoFamB_sound {g : IntoParts} {F : Term} (h : intoFamB g F = true) :
    IntoFam (FnOk Filling0) F := by
  simp only [intoFamB, Bool.and_eq_true, decide_eq_true_eq, List.all_eq_true] at h
  obtain ⟨⟨⟨hf, hh⟩, hl⟩, he⟩ := h
  exact ⟨g.1, g.2.1, g.2.2, fun p hp => Wrap.fnsB_sound (fun _ => fnOkB_sound) p.2 (hf p hp),
    headsAtB_sound _ _ _ hh, hl, Term.eqB_sound he⟩

/--
Whether a term is one of the registry. `parts` is asked what a function of
the family would be made of; whatever it answers is checked, so nothing is
assumed of it.
-/
def fillingB (parts : Term → Option IntoParts) (F : Term) : Bool :=
  filling0B F ||
    (match parts F with
     | some g => intoFamB g F
     | none => false)

theorem fillingB_sound {parts : Term → Option IntoParts} {F : Term}
    (h : fillingB parts F = true) : Filling F := by
  simp only [fillingB, Bool.or_eq_true] at h
  rcases h with h | h
  · exact .inl (filling0B_sound h)
  · split at h
    · exact .inr (intoFamB_sound h)
    · cases h

/-! ## `convert` at a record with records inside it -/

/-- `Term.cutOk`, computed: the only `unsafeSetLength` are inside functions `reg` accepts. -/
def Term.cutB (reg : Term → Bool) : Term → Bool
  | .var _ => true
  | .lit _ => true
  | .op1 _ a => a.cutB reg
  | .op2 _ a b => a.cutB reg && b.cutB reg
  | .ite c t e => c.cutB reg && t.cutB reg && e.cutB reg
  | .lam b => b.cutB reg
  | .fixfn b => reg (.fixfn b) || b.cutB reg
  | .app f a => f.cutB reg && a.cutB reg
  | .let_ e b => e.cutB reg && b.cutB reg
  | .recNil => true
  | .recCons _ e r => e.cutB reg && r.cutB reg
  | .argCons _ e r => e.cutB reg && r.cutB reg
  | .proj e _ => e.cutB reg
  | .rset e _ v => e.cutB reg && v.cutB reg
  | .inj _ e => e.cutB reg
  | .vcase e _ b r => e.cutB reg && b.cutB reg && r.cutB reg
  | .absurd e => e.cutB reg
  | .arrNil => true
  | .arrCons e a => e.cutB reg && a.cutB reg
  | .aidx _ a i => a.cutB reg && i.cutB reg
  | .alen a => a.cutB reg
  | .anew n => n.cutB reg
  | .anewz _ n => n.cutB reg
  | .acell _ _ a i => a.cutB reg && i.cutB reg
  | .aset _ a i v => a.cutB reg && i.cutB reg && v.cutB reg
  | .acut _ _ => false
  | .fnew _ => true
  | .fnewz _ _ => true
  | .rnew _ => true
  | .flen a => a.cutB reg
  | .fidx _ a i => a.cutB reg && i.cutB reg
  | .fset _ a i v => a.cutB reg && i.cutB reg && v.cutB reg
  | .fcopy _ a s n => a.cutB reg && s.cutB reg && n.cutB reg
  | .loc _ => true
  | .roll e => e.cutB reg
  | .unroll e => e.cutB reg
  | .vlift e => e.cutB reg
  | .rtail e => e.cutB reg
  | .pack e => e.cutB reg
  | .unpack e b => e.cutB reg && b.cutB reg

theorem Term.cutB_sound {R : Term → Prop} {reg : Term → Bool} (hR : ∀ F, reg F = true → R F)
    (e : Term) : e.cutB reg = true → e.cutOk R = true := by
  induction e <;> intro h <;>
    simp only [Term.cutB, Bool.and_eq_true, Bool.or_eq_true] at h
  case fixfn b ih =>
    simp only [Term.cutOk, Bool.or_eq_true, decide_eq_true_eq]
    exact h.elim (fun h => .inl (hR _ h)) (fun h => .inr (ih h))
  all_goals simp_all [Term.cutOk]

/--
The members of a record as the boot scripts fill them (`Tree`), with the code
for each value given by what it puts around the source (`Wrap`).
-/
inductive WTree
  | val (l : String) (w : Wrap)
  | inl (l : String) (w : Wrap) (tup : Src) (ils : List String) (ts : List WTree)

def WTree.label : WTree → String
  | .val l _ => l
  | .inl l _ _ _ _ => l

mutual
def WTree.tree : WTree → Tree
  | .val l w => .val l w.fill
  | .inl l w tup ils ts => .inl l w.fill tup ils (WTree.trees ts)
def WTree.trees : List WTree → List Tree
  | [] => []
  | t :: ts => t.tree :: WTree.trees ts
end

/-- `HeadsN`, computed from the members' labels. -/
def headsLB (ls : List String) : Nat → List String → Bool
  | _, [] => true
  | k, l :: rest => decide (idx? (viewLabels ls k) l = some 0) && headsLB ls (k + 1) rest

theorem headsLB_sound (ls : List String) : ∀ (ts : List WTree) (k : Nat),
    headsLB ls k (ts.map WTree.label) = true → HeadsN ls k (Tree.members (WTree.trees ts))
  | [], _, _ => by simp only [WTree.trees, Tree.members]; trivial
  | t :: ts, k, h => by
    simp only [List.map, headsLB, Bool.and_eq_true, decide_eq_true_eq] at h
    simp only [WTree.trees, Tree.members]
    refine ⟨?_, headsLB_sound ls ts (k + 1) h.2⟩
    cases t <;> exact h.1

theorem WTree.trees_length : ∀ ts : List WTree, (WTree.trees ts).length = ts.length
  | [] => rfl
  | t :: ts => by simp [WTree.trees, WTree.trees_length ts]

mutual
/-- Whether a tree is one `nested_never_unwritten` is of: `Tree.Ok` and `Tree.OkR Filling`. -/
def WTree.okB : WTree → Bool
  | .val _ w => w.fnsB fnOkB
  | .inl _ w _ ils ts =>
    w.fnsB fnOkB && headsLB ils 0 (ts.map WTree.label) && decide (ils.length = ts.length) &&
      WTree.allOkB ts
def WTree.allOkB : List WTree → Bool
  | [] => true
  | t :: ts => t.okB && WTree.allOkB ts
end

theorem Wrap.fnOk_around {w : Wrap} (h : w.fnsB fnOkB = true) : Around w.fill :=
  Wrap.around (fun _ h => h.code) w (Wrap.fnsB_sound (fun _ => fnOkB_sound) w h)

theorem Wrap.fnOk_ok {w : Wrap} (h : w.fnsB fnOkB = true) (t : Term) (ht : t.Ok Filling) :
    (w.fill t).Ok Filling :=
  Wrap.fill_ok (fun f h => Term.Ok.mono (fun _ => Filling.of0) f h.ok) ht w
    (Wrap.fnsB_sound (fun _ => fnOkB_sound) w h)

mutual
theorem WTree.okB_sound : ∀ t : WTree, t.okB = true → t.tree.Ok ∧ t.tree.OkR Filling
  | .val l w, h => by
    simp only [WTree.okB] at h
    simp only [WTree.tree, Tree.Ok, Tree.OkR]
    exact ⟨Wrap.fnOk_around h, Wrap.fnOk_ok h⟩
  | .inl l w tup ils ts, h => by
    simp only [WTree.okB, Bool.and_eq_true, decide_eq_true_eq] at h
    obtain ⟨⟨⟨hw, hh⟩, hl⟩, ha⟩ := h
    have hts := WTree.allOkB_sound ts ha
    simp only [WTree.tree, Tree.Ok, Tree.OkR]
    exact ⟨⟨Wrap.fnOk_around hw, headsLB_sound ils ts 0 hh,
      by rw [WTree.trees_length]; exact hl, hts.1⟩, Wrap.fnOk_ok hw, hts.2⟩
theorem WTree.allOkB_sound : ∀ ts : List WTree, WTree.allOkB ts = true →
    Tree.AllOk (WTree.trees ts) ∧ Tree.AllOkR Filling (WTree.trees ts)
  | [], _ => by simp only [WTree.trees, Tree.AllOk, Tree.AllOkR]; exact ⟨trivial, trivial⟩
  | t :: ts, h => by
    simp only [WTree.allOkB, Bool.and_eq_true] at h
    have h1 := WTree.okB_sound t h.1
    have h2 := WTree.allOkB_sound ts h.2
    simp only [WTree.trees, Tree.AllOk, Tree.AllOkR]
    exact ⟨⟨h1.1, h2.1⟩, h1.2, h2.2⟩
end

/--
What a program that reads members of `convert` at a record with records
inside it would be made of: whether the record is a tuple, its members, the
tree of them, the members read of the result, and the source.
-/
abbrev NestedParts := Bool × List String × List WTree × List String × Term

/-- The program with these parts: `convert(s).p`. -/
def NestedParts.term (g : NestedParts) : Term :=
  projs g.2.2.2.1 (.app (newIntoN g.1 g.2.1 (Tree.members (WTree.trees g.2.2.1)))
    (.argCons ".f0" g.2.2.2.2 .recNil))

/-- The members read of a term, and what they are read of: `t.a.y` is `(["a", "y"], t)`. -/
def Term.peel : Term → List String × Term
  | .proj t l => (t.peel.1 ++ [l], t.peel.2)
  | t => ([], t)

theorem projs_append : ∀ (ps : List String) (l : String) (t : Term),
    projs (ps ++ [l]) t = .proj (projs ps t) l
  | [], _, _ => rfl
  | p :: ps, l, t => by simp only [List.cons_append, projs, projs_append ps l]

/-- A term is the members `Term.peel` finds, read of what it finds them read of. -/
theorem Term.peel_eq (e : Term) : projs e.peel.1 e.peel.2 = e := by
  induction e with
  | proj t l ih => simp only [Term.peel, projs_append, ih]
  | _ => rfl

/-- The function and what it is called with, where a term is a call `f(s)`. -/
def Term.call1 : Term → Option (Term × Term)
  | .app f (.argCons l s .recNil) => if l = ".f0" then some (f, s) else none
  | _ => none

theorem Term.call1_eq {e f s : Term} (h : e.call1 = some (f, s)) :
    e = .app f (.argCons ".f0" s .recNil) := by
  unfold Term.call1 at h
  split at h
  · split at h
    · rename_i hl
      simp only [Option.some.injEq, Prod.mk.injEq] at h
      rw [hl, h.1, h.2]
    · cases h
  · cases h

/--
Whether a term is a program of the form these parts say, and one
`nested_never_unwritten` is of: it is members read of a call of the function
the parts make, the code for each member's value and the source allocate only
through the registry, the members read are in the tree, every index is
checked and the only `unsafeSetLength` are the registry's. The members read
and the source are the term's own (`Term.peel`, `Term.call1`), so nothing is
compared with the source, which can have a `float` or a `double` constant in
it; the function is compared with the one the parts make.
-/
def Term.nestedB (parts : Term → Option IntoParts) (g : NestedParts) (e : Term) : Bool :=
  match e.peel.2.call1 with
  | some (f, s) =>
    WTree.allOkB g.2.2.1 && headsLB g.2.1 0 (g.2.2.1.map WTree.label) &&
      decide (g.2.1.length = g.2.2.1.length) && Tree.pathB g.2.1 (WTree.trees g.2.2.1) e.peel.1 &&
      s.okB (fillingB parts) && e.idxOk && e.cutB (fillingB parts) &&
      f.eqB (newIntoN g.1 g.2.1 (Tree.members (WTree.trees g.2.2.1)))
  | none => false

/-! ## The safe subset with the registry, and its theorem -/

/--
Whether a term is of the safe subset with the registry: every index is
checked, and the only `newArray`, `newPrim` and `unsafeSetLength` are inside
the functions of `Filling`.
-/
def Term.safeB (parts : Term → Option IntoParts) (e : Term) : Bool :=
  e.idxOk && e.okB (fillingB parts)

theorem Term.safeB_sound {parts : Term → Option IntoParts} {e : Term}
    (h : e.safeB parts = true) : e.SafeWith Filling := by
  simp only [Term.safeB, Bool.and_eq_true] at h
  exact ⟨h.1, Term.okB_sound (fun _ => fillingB_sound) e h.2⟩

/--
**A program that the checker types and `Term.safeB` accepts is memory safe.**
Both hypotheses are of what is computed about the term: `infer` gives it a
type with nothing in scope, and `Term.safeB` answers `true`, whatever `parts`
is. Then however long the program runs from an empty store, it is a value, or
takes another step, or Hobbes stops it with an error (an index outside an
array, an array of negative length, a count `saacopy` cannot copy, a division
or a shift that has no result); it is never about to read or write outside an
array, and never about to read a cell or a member that was not written.
-/
theorem checked_safe_program_memory_safe {parts : Term → Option IntoParts} {a : ATerm} {T : Ty}
    {μ' : Store} {e' : Term} (ht : infer [] a = some T) (hsafe : a.erase.safeB parts = true)
    (hs : Steps [] a.erase μ' e') :
    (Value e' ∨ (∃ μ'' e'', Step μ' e' μ'' e'') ∨ Fault .error μ' e') ∧
      ¬ Fault .outOfBounds μ' e' ∧ ¬ Fault .unwritten μ' e' :=
  filling_safe_type_safety hs (infer_sound a [] T ht) (Term.safeB_sound hsafe)

/--
Whether a term is one the theorem below is of: `Term.safeB` accepts it, or it
is `convert` at a record with records inside it and what is read of the
result, with the parts `nested` says (`Term.nestedB`). Whatever `parts` and
`nested` answer is checked.
-/
def Term.safeNB (parts : Term → Option IntoParts) (nested : Term → Option NestedParts)
    (e : Term) : Bool :=
  e.safeB parts ||
    (match nested e with
     | some g => e.nestedB parts g
     | none => false)

/--
**A program that the checker types and `Term.safeNB` accepts is memory
safe.** As `checked_safe_program_memory_safe`, and also of a program that
calls `convert` at a record with records inside it and reads members of the
result. That function is not one of the registry: it leaves in the store a
record that nothing was written to, which nothing can reach
(`HobbesCore/RegistryNested.lean`).
-/
theorem checked_program_memory_safe {parts : Term → Option IntoParts}
    {nested : Term → Option NestedParts} {a : ATerm} {T : Ty} {μ' : Store} {e' : Term}
    (ht : infer [] a = some T) (hsafe : a.erase.safeNB parts nested = true)
    (hs : Steps [] a.erase μ' e') :
    (Value e' ∨ (∃ μ'' e'', Step μ' e' μ'' e'') ∨ Fault .error μ' e') ∧
      ¬ Fault .outOfBounds μ' e' ∧ ¬ Fault .unwritten μ' e' := by
  simp only [Term.safeNB, Bool.or_eq_true] at hsafe
  rcases hsafe with hsafe | hn
  · exact checked_safe_program_memory_safe ht hsafe hs
  split at hn
  case h_2 => cases hn
  rename_i g _
  simp only [Term.nestedB] at hn
  split at hn
  case h_2 => cases hn
  rename_i f s hcall
  simp only [Bool.and_eq_true, decide_eq_true_eq] at hn
  obtain ⟨⟨⟨⟨⟨⟨⟨hall, hheads⟩, hlen⟩, hpath⟩, hsok⟩, hidx⟩, hcut⟩, heq⟩ := hn
  have hty := infer_sound a [] T ht
  have he : a.erase = projs a.erase.peel.1
      (.app (newIntoN g.1 g.2.1 (Tree.members (WTree.trees g.2.2.1)))
        (.argCons ".f0" s .recNil)) := by
    rw [← Term.eqB_sound heq, ← Term.call1_eq hcall, Term.peel_eq]
  have hts := WTree.allOkB_sound _ hall
  have hb := filling_programs_never_outOfBounds hs hty hidx
    (Term.cutB_sound (fun _ => fillingB_sound) _ hcut)
  have hu : ¬ Fault .unwritten μ' e' := by
    generalize a.erase.peel.1 = ps at he hpath
    rw [he] at hs hty
    exact nested_never_unwritten filling_closedFns filling_fillsOwn hts.1 hts.2
      (headsLB_sound _ _ 0 hheads) (by rw [WTree.trees_length]; exact hlen) hpath
      (Term.okB_sound (fun _ => fillingB_sound) _ hsok) hty hs
  refine ⟨?_, hb, hu⟩
  rcases type_safety hs hty with hv | hstep | ⟨q, hq⟩
  · exact .inl hv
  · exact .inr (.inl hstep)
  · cases q with
    | error => exact .inr (.inr hq)
    | outOfBounds => exact (hb hq).elim
    | unwritten => exact (hu hq).elim

end HobbesCore
