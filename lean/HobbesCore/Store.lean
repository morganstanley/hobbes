/-
The store: where arrays live while a program runs.

An array is a row of cells at an address. A cell holds a value once one has
been written to it; a new array's cells start out unwritten. Arrays are the
only thing in the model that can be written to, so they are the only thing
kept here.
-/
import HobbesCore.Syntax

namespace HobbesCore

/-- Element `n` of a list, if it has one. -/
def nth? {α : Type} : List α → Nat → Option α
  | [], _ => none
  | a :: _, 0 => some a
  | _ :: xs, n + 1 => nth? xs n

/-- A list with element `n` replaced, if it has one. -/
def setNth {α : Type} : List α → Nat → α → List α
  | [], _, _ => []
  | _ :: xs, 0, a => a :: xs
  | x :: xs, n + 1, a => x :: setNth xs n a

/-- The cells of one array: `none` is a cell nothing has been written to. -/
abbrev Cells := List (Option Term)

/-- The arrays allocated so far, by address. -/
abbrev Store := List Cells

theorem nth?_nil {α : Type} {n : Nat} {a : α} (h : nth? ([] : List α) n = some a) : False := by
  have h' : (none : Option α) = some a := h
  cases h'

theorem nth?_append_left {α : Type} :
    ∀ (xs ys : List α) (n : Nat) (a : α), nth? xs n = some a → nth? (xs ++ ys) n = some a
  | [], _, _, _, h => (nth?_nil h).elim
  | _ :: _, _, 0, _, h => h
  | _ :: xs, ys, n + 1, a, h => nth?_append_left xs ys n a h

theorem nth?_append_length {α : Type} :
    ∀ (xs : List α) (y : α), nth? (xs ++ [y]) xs.length = some y
  | [], _ => rfl
  | _ :: xs, y => nth?_append_length xs y

theorem nth?_lt {α : Type} :
    ∀ (xs : List α) (n : Nat) (a : α), nth? xs n = some a → n < xs.length
  | [], _, _, h => (nth?_nil h).elim
  | _ :: _, 0, _, _ => Nat.succ_pos _
  | _ :: xs, n + 1, a, h => Nat.succ_lt_succ (nth?_lt xs n a h)

theorem nth?_of_lt {α : Type} :
    ∀ (xs : List α) (n : Nat), n < xs.length → ∃ a, nth? xs n = some a
  | [], _, h => absurd h (Nat.not_lt_zero _)
  | x :: _, 0, _ => ⟨x, rfl⟩
  | _ :: xs, n + 1, h => nth?_of_lt xs n (Nat.lt_of_succ_lt_succ h)

theorem length_setNth {α : Type} :
    ∀ (xs : List α) (n : Nat) (a : α), (setNth xs n a).length = xs.length
  | [], _, _ => rfl
  | _ :: _, 0, _ => rfl
  | _ :: xs, n + 1, a => congrArg Nat.succ (length_setNth xs n a)

/-- What a list holds after a write is what was written or what was there. -/
theorem nth?_setNth {α : Type} :
    ∀ (xs : List α) (n : Nat) (a : α) (m : Nat) (b : α),
      nth? (setNth xs n a) m = some b → (m = n ∧ b = a) ∨ nth? xs m = some b
  | [], _, _, _, _, h => (nth?_nil h).elim
  | _ :: _, 0, _, 0, _, h => .inl ⟨rfl, (Option.some.inj h).symm⟩
  | _ :: _, 0, _, _ + 1, _, h => .inr h
  | _ :: _, _ + 1, _, 0, _, h => .inr h
  | _ :: xs, n + 1, a, m + 1, b, h =>
    match nth?_setNth xs n a m b h with
    | .inl ⟨h1, h2⟩ => .inl ⟨congrArg Nat.succ h1, h2⟩
    | .inr h' => .inr h'

/-- Nothing has been written to a new array. -/
theorem nth?_replicate_none {α : Type} :
    ∀ (n k : Nat) (v : α), nth? (List.replicate n (none : Option α)) k = some (some v) → False
  | 0, _, _, h => nth?_nil h
  | _ + 1, 0, _, h => by cases Option.some.inj h
  | n + 1, k + 1, v, h => nth?_replicate_none n k v h

end HobbesCore
