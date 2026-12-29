/-
The store: where arrays, records and variants live while a program runs.

Hobbes passes an array, a record and a variant around by reference. Each is
an object at an address here, and a value of one of those types is the
address. An array is a row of cells, and a record is a row of cells with a
label for each. A cell holds a value once one has been written to it; a new
array's cells start out unwritten. A variant is a constructor and its
payload.

In compiled code the records of an array's cells are the array's own memory,
so a member of `a[i]` can be written before anything else was written to the
cell. Here a cell holds the address of a record, and the first such write to
a cell nothing was written to gives it a new record with none of its members
written (`Term.acell`, `Step.cellNew`).

A record, variant or fixed-length array that is a member of another object is
stored inside it in compiled code. Here it is an object of its own that the
member's cell holds the address of, and that no other cell holds.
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

/-- A row of cells: `none` is a cell nothing has been written to. -/
abbrev Cells := List (Option Term)

/-- What is at one address of the store. -/
inductive Obj where
  /-- An array and its elements. -/
  | array (cs : Cells)
  /-- A fixed-length array and its elements. -/
  | farray (cs : Cells)
  /-- A record: the labels of its members, and a cell for each. -/
  | record (ls : List String) (cs : Cells)
  /-- A variant: its constructor and payload. -/
  | variant (l : String) (v : Term)

/-- The objects allocated so far, by address. -/
abbrev Store := List Obj

/-- The position of the first label `l` in a list of labels, if it is there. -/
def idx? : List String → String → Option Nat
  | [], _ => none
  | l' :: ls, l => if l = l' then some 0 else (idx? ls l).map Nat.succ

/-- An object with cell `k` replaced, if it has one. -/
def Obj.setCell : Obj → Nat → Option Term → Obj
  | .array cs, k, c => .array (setNth cs k c)
  | .farray cs, k, c => .farray (setNth cs k c)
  | .record ls cs, k, c => .record ls (setNth cs k c)
  | .variant l v, _, _ => .variant l v

/-- A store with cell `k` of the object at address `l` replaced. -/
def setCell (μ : Store) (l k : Nat) (c : Option Term) : Store :=
  match nth? μ l with
  | some o => setNth μ l (o.setCell k c)
  | none => μ

/-- As many cells, none of them written. -/
def blank : Cells → Cells
  | [] => []
  | _ :: cs => none :: blank cs

theorem nth?_nil {α : Type} {n : Nat} {a : α} (h : nth? ([] : List α) n = some a) : False := by
  have h' : (none : Option α) = some a := h
  cases h'

theorem nth?_append_left {α : Type} :
    ∀ (xs ys : List α) (n : Nat) (a : α), nth? xs n = some a → nth? (xs ++ ys) n = some a
  | [], _, _, _, h => (nth?_nil h).elim
  | _ :: _, _, 0, _, h => h
  | _ :: xs, ys, n + 1, a, h => nth?_append_left xs ys n a h

theorem nth?_append_right {α : Type} :
    ∀ (xs ys : List α) (n : Nat), nth? (xs ++ ys) (xs.length + n) = nth? ys n
  | [], _, n => by simp
  | _ :: xs, ys, n => by
    rw [List.length_cons, Nat.add_right_comm]
    exact nth?_append_right xs ys n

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

theorem nth?_append_lt {α : Type} (xs ys : List α) {n : Nat} (h : n < xs.length) :
    nth? (xs ++ ys) n = nth? xs n := by
  obtain ⟨a, ha⟩ := nth?_of_lt xs n h
  rw [ha, nth?_append_left xs ys n a ha]

theorem nth?_mem {α : Type} : ∀ (xs : List α) (n : Nat) (a : α), nth? xs n = some a → a ∈ xs
  | [], _, _, h => (nth?_nil h).elim
  | _ :: _, 0, _, h => by cases h; exact List.mem_cons_self
  | _ :: xs, n + 1, a, h => List.mem_cons_of_mem _ (nth?_mem xs n a h)

/-- What is in a store with objects added was in it, or is one of those. -/
theorem nth?_append_mem {α : Type} (xs ys : List α) {n : Nat} {a : α}
    (h : nth? (xs ++ ys) n = some a) : nth? xs n = some a ∨ (xs.length ≤ n ∧ a ∈ ys) := by
  by_cases hlt : n < xs.length
  · rw [nth?_append_lt _ _ hlt] at h
    exact .inl h
  · obtain ⟨i, rfl⟩ : ∃ i, n = xs.length + i := ⟨n - xs.length, by omega⟩
    rw [nth?_append_right] at h
    exact .inr ⟨Nat.le_add_right _ _, nth?_mem _ _ _ h⟩

theorem nth?_replicate_lt {α : Type} (a : α) :
    ∀ (k i : Nat), i < k → nth? (List.replicate k a) i = some a
  | 0, _, h => absurd h (Nat.not_lt_zero _)
  | _ + 1, 0, _ => rfl
  | k + 1, i + 1, h => nth?_replicate_lt a k i (Nat.lt_of_succ_lt_succ h)

/-- Nothing has been written to a new array. -/
theorem nth?_replicate_none {α : Type} :
    ∀ (n k : Nat) (v : α), nth? (List.replicate n (none : Option α)) k = some (some v) → False
  | 0, _, _, h => nth?_nil h
  | _ + 1, 0, _, h => by cases Option.some.inj h
  | n + 1, k + 1, v, h => nth?_replicate_none n k v h

end HobbesCore
