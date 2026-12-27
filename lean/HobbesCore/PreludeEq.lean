/-
What `===` computes (`lib/hobbes/boot/eq.hob`).

The prelude defines equality once for each shape of type: at a tuple or a
record from equality at its first member and at the rest, at a variant from
equality at its first constructor's values and at the rest of the variant,
at an array from equality at its elements. The compiler puts these together
for each type a program compares at. This file has the same definitions
over values, and proves that the equality they add up to is reflexive,
symmetric and transitive whenever equality at the primitive values inside
is.
-/
namespace HobbesCore.PreludeEq

mutual
/-- A value, over primitive values of some type `L`: a primitive value, a
variant's constructor (numbered from the first) with its value, a tuple or
record, or an array. -/
inductive V (L : Type) where
  | prim (a : L)
  | con (c : Nat) (v : V L)
  | tup (fs : Vs L)
  | arr (xs : Vs L)
inductive Vs (L : Type) where
  | nil
  | cons (v : V L) (vs : Vs L)
end

def Vs.length {L : Type} : Vs L → Nat
  | .nil => 0
  | .cons _ vs => vs.length + 1

/-- The instance at a variant, constructor by constructor
(`variantSplit(x, \xv.variantSplit(y, \yv.xv === yv, \_.false), \xt.variantSplit(y, \_.false, \yt.xt === yt))`):
values made with the first constructor are compared; one made with the
first and one not are different; two not made with it are compared as
values of the rest of the variant. `same` is what the values inside
compare as. -/
def eqCon : Nat → Nat → Bool → Bool
  | 0, 0, same => same
  | 0, _ + 1, _ => false
  | _ + 1, 0, _ => false
  | c + 1, d + 1, same => eqCon c d same

variable {L : Type} (leq : L → L → Bool)

mutual
/-- `===`. -/
def eqv : V L → V L → Bool
  | .prim a, .prim b => leq a b
  | .con c v, .con d w => eqCon c d (eqv v w)
  -- `x.0 === y.0 and tupleTail(x) === tupleTail(y)`, down to `()`
  | .tup xs, .tup ys => eqAll xs ys
  -- `let n = size(xs) in n === size(ys) and eqLenEqArrs(xs,ys,0L,n)`
  | .arr xs, .arr ys => decide (xs.length = ys.length) && eqAll xs ys
  | _, _ => false
/-- Member by member, or element by element. -/
def eqAll : Vs L → Vs L → Bool
  | .nil, .nil => true
  | .cons x xs, .cons y ys => eqv x y && eqAll xs ys
  | _, _ => false
end

theorem eqCon_eq : ∀ (c d : Nat) (same : Bool), eqCon c d same = (decide (c = d) && same)
  | 0, 0, _ => by simp [eqCon]
  | 0, _ + 1, _ => by simp [eqCon]
  | _ + 1, 0, _ => by simp [eqCon]
  | c + 1, d + 1, same => by simp [eqCon, eqCon_eq c d same]

mutual
/-- **`===` is reflexive** where it is at the primitive values. (It is not
at `float` and `double`: a NaN is not equal to itself, and so neither is a
record that holds one.) -/
theorem eqv_refl (h : ∀ a, leq a a = true) : ∀ v : V L, eqv leq v v = true
  | .prim a => by simp [eqv, h]
  | .con c v => by simp [eqv, eqCon_eq, eqv_refl h v]
  | .tup xs => by simp [eqv, eqAll_refl h xs]
  | .arr xs => by simp [eqv, eqAll_refl h xs]
theorem eqAll_refl (h : ∀ a, leq a a = true) : ∀ vs : Vs L, eqAll leq vs vs = true
  | .nil => by simp [eqAll]
  | .cons v vs => by simp [eqAll, eqv_refl h v, eqAll_refl h vs]
end

mutual
/-- **`===` is symmetric** where it is at the primitive values. -/
theorem eqv_symm (h : ∀ a b, leq a b = leq b a) : ∀ v w : V L, eqv leq v w = eqv leq w v
  | .prim a, .prim b => by simp [eqv, h a b]
  | .con c v, .con d w => by
    simp only [eqv, eqCon_eq, eqv_symm h v w]
    cases eqv leq w v <;> simp [eq_comm]
  | .tup xs, .tup ys => by simp [eqv, eqAll_symm h xs ys]
  | .arr xs, .arr ys => by
    simp only [eqv, eqAll_symm h xs ys]
    cases eqAll leq ys xs <;> simp [eq_comm]
  | .prim _, .con _ _ | .prim _, .tup _ | .prim _, .arr _ => by simp [eqv]
  | .con _ _, .prim _ | .con _ _, .tup _ | .con _ _, .arr _ => by simp [eqv]
  | .tup _, .prim _ | .tup _, .con _ _ | .tup _, .arr _ => by simp [eqv]
  | .arr _, .prim _ | .arr _, .con _ _ | .arr _, .tup _ => by simp [eqv]
theorem eqAll_symm (h : ∀ a b, leq a b = leq b a) :
    ∀ vs ws : Vs L, eqAll leq vs ws = eqAll leq ws vs
  | .nil, .nil => rfl
  | .nil, .cons _ _ => by simp [eqAll]
  | .cons _ _, .nil => by simp [eqAll]
  | .cons v vs, .cons w ws => by simp [eqAll, eqv_symm h v w, eqAll_symm h vs ws]
end

mutual
/-- **`===` is transitive** where it is at the primitive values. -/
theorem eqv_trans (h : ∀ a b c, leq a b = true → leq b c = true → leq a c = true) :
    ∀ u v w : V L, eqv leq u v = true → eqv leq v w = true → eqv leq u w = true
  | .prim a, .prim b, .prim c, h1, h2 => by
    simp only [eqv] at h1 h2 ⊢
    exact h a b c h1 h2
  | .con c u, .con d v, .con e w, h1, h2 => by
    simp only [eqv, eqCon_eq, Bool.and_eq_true, decide_eq_true_eq] at h1 h2 ⊢
    exact ⟨h1.1.trans h2.1, eqv_trans h u v w h1.2 h2.2⟩
  | .tup xs, .tup ys, .tup zs, h1, h2 => by
    simp only [eqv] at h1 h2 ⊢
    exact eqAll_trans h xs ys zs h1 h2
  | .arr xs, .arr ys, .arr zs, h1, h2 => by
    simp only [eqv, Bool.and_eq_true, decide_eq_true_eq] at h1 h2 ⊢
    exact ⟨h1.1.trans h2.1, eqAll_trans h xs ys zs h1.2 h2.2⟩
  | .prim _, .con _ _, _, h1, _ | .prim _, .tup _, _, h1, _ | .prim _, .arr _, _, h1, _ => by
    simp [eqv] at h1
  | .con _ _, .prim _, _, h1, _ | .con _ _, .tup _, _, h1, _ | .con _ _, .arr _, _, h1, _ => by
    simp [eqv] at h1
  | .tup _, .prim _, _, h1, _ | .tup _, .con _ _, _, h1, _ | .tup _, .arr _, _, h1, _ => by
    simp [eqv] at h1
  | .arr _, .prim _, _, h1, _ | .arr _, .con _ _, _, h1, _ | .arr _, .tup _, _, h1, _ => by
    simp [eqv] at h1
  | .prim _, .prim _, .con _ _, _, h2 | .prim _, .prim _, .tup _, _, h2
  | .prim _, .prim _, .arr _, _, h2 => by simp [eqv] at h2
  | .con _ _, .con _ _, .prim _, _, h2 | .con _ _, .con _ _, .tup _, _, h2
  | .con _ _, .con _ _, .arr _, _, h2 => by simp [eqv] at h2
  | .tup _, .tup _, .prim _, _, h2 | .tup _, .tup _, .con _ _, _, h2
  | .tup _, .tup _, .arr _, _, h2 => by simp [eqv] at h2
  | .arr _, .arr _, .prim _, _, h2 | .arr _, .arr _, .con _ _, _, h2
  | .arr _, .arr _, .tup _, _, h2 => by simp [eqv] at h2
theorem eqAll_trans (h : ∀ a b c, leq a b = true → leq b c = true → leq a c = true) :
    ∀ us vs ws : Vs L, eqAll leq us vs = true → eqAll leq vs ws = true →
      eqAll leq us ws = true
  | .nil, .nil, .nil, _, _ => rfl
  | .cons u us, .cons v vs, .cons w ws, h1, h2 => by
    simp only [eqAll, Bool.and_eq_true] at h1 h2 ⊢
    exact ⟨eqv_trans h u v w h1.1 h2.1, eqAll_trans h us vs ws h1.2 h2.2⟩
  | .nil, .cons _ _, _, h1, _ => by simp [eqAll] at h1
  | .cons _ _, .nil, _, h1, _ => by simp [eqAll] at h1
  | .nil, .nil, .cons _ _, _, h2 => by simp [eqAll] at h2
  | .cons _ _, .cons _ _, .nil, _, h2 => by simp [eqAll] at h2
end

mutual
/-- **Values that are `===` are the same value**, where that is so of the
primitive values: nothing is left out of the comparison. -/
theorem eqv_eq (h : ∀ a b, leq a b = true → a = b) :
    ∀ v w : V L, eqv leq v w = true → v = w
  | .prim a, .prim b, h1 => by simp only [eqv] at h1; rw [h a b h1]
  | .con c v, .con d w, h1 => by
    simp only [eqv, eqCon_eq, Bool.and_eq_true, decide_eq_true_eq] at h1
    rw [h1.1, eqv_eq h v w h1.2]
  | .tup xs, .tup ys, h1 => by simp only [eqv] at h1; rw [eqAll_eq h xs ys h1]
  | .arr xs, .arr ys, h1 => by
    simp only [eqv, Bool.and_eq_true] at h1; rw [eqAll_eq h xs ys h1.2]
  | .prim _, .con _ _, h1 | .prim _, .tup _, h1 | .prim _, .arr _, h1 => by simp [eqv] at h1
  | .con _ _, .prim _, h1 | .con _ _, .tup _, h1 | .con _ _, .arr _, h1 => by simp [eqv] at h1
  | .tup _, .prim _, h1 | .tup _, .con _ _, h1 | .tup _, .arr _, h1 => by simp [eqv] at h1
  | .arr _, .prim _, h1 | .arr _, .con _ _, h1 | .arr _, .tup _, h1 => by simp [eqv] at h1
theorem eqAll_eq (h : ∀ a b, leq a b = true → a = b) :
    ∀ vs ws : Vs L, eqAll leq vs ws = true → vs = ws
  | .nil, .nil, _ => rfl
  | .cons v vs, .cons w ws, h1 => by
    simp only [eqAll, Bool.and_eq_true] at h1
    rw [eqv_eq h v w h1.1, eqAll_eq h vs ws h1.2]
  | .nil, .cons _ _, h1 => by simp [eqAll] at h1
  | .cons _ _, .nil, h1 => by simp [eqAll] at h1
end

end HobbesCore.PreludeEq
