/-
How much reading a type's description takes, whatever the bytes are.

`decodeFrom_advances` in `HobbesCore/TypeCodec.lean` says where a reading
that gives a type ends. It says nothing of a reading that is refused part of
the way through: of how far a count that the buffer has no room for is
followed before the bytes run out.

`decodeFromC` here is `decodeFrom` with a count kept of the reads it starts:
each `readNum`, `readBool` and `readStr`, made or refused, is one, and so is
a call refused for its depth. Every call of `decodeFrom` begins with a read
or is refused for its depth, and every time round one of the three loops
begins with a read or with such a call, so the calls and the times round the
loops are no more than the count. `decodeFromC_fst` says the count changes
nothing of what is read, and `decodeFromC_reads` that the count is at most
one more than the bytes from where the reading starts to the end of the
buffer: for every buffer, every depth and every outcome.
-/
import HobbesCore.TypeCodec

namespace HobbesCore.TypeCodec

/-- What a reading gave, and how many reads it started. -/
abbrev Counted (α : Type) := Except Err α × Nat

/-- One read. -/
def one {α : Type} (r : Except Err α) : Counted α := (r, 1)

/-- Nothing read. -/
def done {α : Type} (a : α) : Counted α := (.ok a, 0)

/-- One reading and then, if it gave something, another. -/
def andThen {α β : Type} (x : Counted α) (f : α → Counted β) : Counted β :=
  match x with
  | (.ok a, c) => ((f a).1, c + (f a).2)
  | (.error e, c) => (.error e, c)

/-- `readStrs`, counted. -/
def readStrsC (inp : Bytes) : Nat → Nat → Counted (List Bytes × Nat)
  | 0, n => done ([], n)
  | c + 1, n =>
    andThen (one (readStr inp n)) fun s =>
    andThen (readStrsC inp c s.2) fun ss => done (s.1 :: ss.1, ss.2)

/-- `readDescs`, counted. -/
def readDescsC (rd : Nat → Counted (Desc × Nat)) : Nat → Nat → Counted (Descs × Nat)
  | 0, n => done (.nil, n)
  | c + 1, n =>
    andThen (rd n) fun d =>
    andThen (readDescsC rd c d.2) fun ds => done (.cons d.1 ds.1, ds.2)

/-- `readMembers`, counted. -/
def readMembersC (inp : Bytes) (rd : Nat → Counted (Desc × Nat)) :
    Nat → Nat → Counted (Members × Nat)
  | 0, n => done (.nil, n)
  | c + 1, n =>
    andThen (one (readStr inp n)) fun name =>
    andThen (one (readNum inp name.2 4)) fun num =>
    andThen (rd num.2) fun ty =>
    andThen (readMembersC inp rd c ty.2) fun ms => done (.cons name.1 num.1 ty.1 ms.1, ms.2)

/-- `decodeFrom`, counted. -/
def decodeFromC (inp : Bytes) : Nat → Nat → Counted (Desc × Nat)
  | 0, _ => one (.error .tooDeep)
  | fuel + 1, n =>
    andThen (one (readNum inp n 4)) fun t =>
      match t.1 with
      | 0 =>
        andThen (one (readStr inp t.2)) fun s =>
        andThen (one (readBool inp s.2)) fun b =>
          if b.1 then andThen (decodeFromC inp fuel b.2) fun r => done (.primRep s.1 r.1, r.2)
          else done (.prim s.1, b.2)
      | 1 =>
        andThen (one (readStr inp t.2)) fun s =>
        andThen (one (readNum inp s.2 4)) fun z =>
        andThen (one (readBool inp z.2)) fun b => done (.opaquePtr s.1 z.1 b.1, b.2)
      | 2 => andThen (one (readStr inp t.2)) fun s => done (.tvar s.1, s.2)
      | 3 => andThen (one (readNum inp t.2 4)) fun i => done (.tgen i.1, i.2)
      | 4 =>
        andThen (decodeFromC inp fuel t.2) fun a =>
        andThen (decodeFromC inp fuel a.2) fun b => done (.fixedArr a.1 b.1, b.2)
      | 5 => andThen (decodeFromC inp fuel t.2) fun a => done (.arr a.1, a.2)
      | 6 =>
        andThen (one (readNum inp t.2 8)) fun c =>
        andThen (readMembersC inp (decodeFromC inp fuel) c.1 c.2) fun m => done (.variant m.1, m.2)
      | 7 =>
        andThen (one (readNum inp t.2 8)) fun c =>
        andThen (readMembersC inp (decodeFromC inp fuel) c.1 c.2) fun m => done (.record m.1, m.2)
      | 8 =>
        andThen (decodeFromC inp fuel t.2) fun a =>
        andThen (decodeFromC inp fuel a.2) fun b => done (.func a.1 b.1, b.2)
      | 9 =>
        andThen (one (readStr inp t.2)) fun s =>
        andThen (decodeFromC inp fuel s.2) fun a => done (.exists_ s.1 a.1, a.2)
      | 10 => andThen (one (readStr inp t.2)) fun s => done (.tstring s.1, s.2)
      | 11 => andThen (one (readNum inp t.2 8)) fun v => done (.tlong v.1, v.2)
      | 12 =>
        andThen (decodeFromC inp fuel t.2) fun f =>
        andThen (one (readNum inp f.2 8)) fun c =>
        andThen (readDescsC (decodeFromC inp fuel) c.1 c.2) fun a => done (.tapp f.1 a.1, a.2)
      | 13 =>
        andThen (one (readStr inp t.2)) fun s =>
        andThen (decodeFromC inp fuel s.2) fun a => done (.recursive s.1 a.1, a.2)
      | 14 => andThen (one (readStr inp t.2)) fun s => done (.texpr s.1, s.2)
      | 15 =>
        andThen (one (readNum inp t.2 8)) fun c =>
        andThen (readStrsC inp c.1 c.2) fun ns =>
        andThen (decodeFromC inp fuel ns.2) fun b => done (.tabs ns.1 b.1, b.2)
      | _ => (.error .malformed, 0)

/-! ## The count changes nothing -/

theorem andThen_fst {α β : Type} (x : Counted α) (f : α → Counted β) :
    (andThen x f).1 = match x.1 with
      | .ok a => (f a).1
      | .error e => .error e := by
  obtain ⟨r, c⟩ := x
  cases r <;> rfl

theorem readStrsC_fst (inp : Bytes) (c n : Nat) : (readStrsC inp c n).1 = readStrs inp c n := by
  induction c generalizing n with
  | zero => rfl
  | succ c ih =>
    unfold readStrsC readStrs
    simp only [andThen_fst, one, done, ih]
    symm
    repeat' (split <;> (try simp only [*]))
    all_goals (first | rfl | simp_all)

theorem readDescsC_fst {rd : Nat → Counted (Desc × Nat)} {rd' : Nat → Except Err (Desc × Nat)}
    (h : ∀ n, (rd n).1 = rd' n) (c n : Nat) : (readDescsC rd c n).1 = readDescs rd' c n := by
  induction c generalizing n with
  | zero => rfl
  | succ c ih =>
    unfold readDescsC readDescs
    simp only [andThen_fst, done, ih, h]
    symm
    repeat' (split <;> (try simp only [*]))
    all_goals (first | rfl | simp_all)

theorem readMembersC_fst (inp : Bytes) {rd : Nat → Counted (Desc × Nat)}
    {rd' : Nat → Except Err (Desc × Nat)}
    (h : ∀ n, (rd n).1 = rd' n) (c n : Nat) :
    (readMembersC inp rd c n).1 = readMembers inp rd' c n := by
  induction c generalizing n with
  | zero => rfl
  | succ c ih =>
    unfold readMembersC readMembers
    simp only [andThen_fst, one, done, ih, h]
    symm
    repeat' (split <;> (try simp only [*]))
    all_goals (first | rfl | simp_all)

/-- **Counting the reads changes nothing of what is read.** -/
theorem decodeFromC_fst (inp : Bytes) (fuel n : Nat) :
    (decodeFromC inp fuel n).1 = decodeFrom inp fuel n := by
  induction fuel generalizing n with
  | zero => rfl
  | succ fuel ih =>
    unfold decodeFromC decodeFrom
    simp only [andThen_fst, one]
    symm
    repeat' (split <;> (try simp only [*, andThen_fst, done, readStrsC_fst,
      readDescsC_fst ih, readMembersC_fst inp ih]))
    all_goals (first | rfl | simp_all)

/-! ## The count is no more than the bytes -/

/-- A counted reading from `n` on started no more reads than one more than
the bytes from `n` to the end of the buffer, and if it gave something it
ended inside the buffer, at least a byte on for each read it started. -/
def Bounded {α : Type} (inp : Bytes) (n : Nat) (x : Counted (α × Nat)) : Prop :=
  x.2 ≤ inp.length - n + 1 ∧ ∀ a, x.1 = .ok a → x.2 + n ≤ a.2 ∧ a.2 ≤ inp.length

theorem done_bounded {α : Type} {inp : Bytes} {n : Nat} (a : α) (hn : n ≤ inp.length) :
    Bounded inp n (done (a, n)) := by
  refine ⟨by simp [done], ?_⟩
  intro b hb
  simp only [done] at hb
  injection hb with hb
  subst hb
  simp [done]; exact hn

theorem error_bounded {α : Type} {inp : Bytes} {n : Nat} (e : Err) :
    Bounded inp n ((.error e, 0) : Counted (α × Nat)) := by
  refine ⟨by simp, ?_⟩
  intro b hb; cases hb

theorem andThen_bounded {α β : Type} {inp : Bytes} {n : Nat} {x : Counted (α × Nat)}
    {f : α × Nat → Counted (β × Nat)} (hx : Bounded inp n x)
    (hf : ∀ a, a.2 ≤ inp.length → Bounded inp a.2 (f a)) : Bounded inp n (andThen x f) := by
  obtain ⟨r, c⟩ := x
  cases r with
  | error e =>
    refine ⟨hx.1, ?_⟩
    intro b hb; cases hb
  | ok a =>
    have h1 := hx.2 a rfl
    have h2 := hf a h1.2
    have h3 := h2.1
    simp only at h1
    refine ⟨?_, ?_⟩
    · show c + (f a).2 ≤ inp.length - n + 1
      omega
    · intro b hb
      have h4 := h2.2 b hb
      show c + (f a).2 + n ≤ b.2 ∧ b.2 ≤ inp.length
      omega

theorem one_readNum {inp : Bytes} {n k : Nat} (hk : 0 < k) :
    Bounded inp n (one (readNum inp n k)) := by
  refine ⟨by simp [one], ?_⟩
  intro a ha
  obtain ⟨v, n'⟩ := a
  have := readNum_ok ha
  simp [one]; omega

theorem one_readBool {inp : Bytes} {n : Nat} : Bounded inp n (one (readBool inp n)) := by
  refine ⟨by simp [one], ?_⟩
  intro a ha
  obtain ⟨v, n'⟩ := a
  have := readBool_ok ha
  simp [one]; omega

theorem one_readStr {inp : Bytes} {n : Nat} : Bounded inp n (one (readStr inp n)) := by
  refine ⟨by simp [one], ?_⟩
  intro a ha
  obtain ⟨v, n'⟩ := a
  have := readStr_ok ha
  simp [one]; omega

theorem readStrsC_bounded (inp : Bytes) (c n : Nat) (hn : n ≤ inp.length) :
    Bounded inp n (readStrsC inp c n) := by
  induction c generalizing n with
  | zero => exact done_bounded _ hn
  | succ c ih =>
    unfold readStrsC
    apply andThen_bounded one_readStr
    intro a ha
    apply andThen_bounded (ih _ ha)
    intro b hb
    exact done_bounded _ hb

theorem readDescsC_bounded {inp : Bytes} {rd : Nat → Counted (Desc × Nat)}
    (hrd : ∀ n, Bounded inp n (rd n)) (c n : Nat) (hn : n ≤ inp.length) :
    Bounded inp n (readDescsC rd c n) := by
  induction c generalizing n with
  | zero => exact done_bounded _ hn
  | succ c ih =>
    unfold readDescsC
    apply andThen_bounded (hrd n)
    intro a ha
    apply andThen_bounded (ih _ ha)
    intro b hb
    exact done_bounded _ hb

theorem readMembersC_bounded {inp : Bytes} {rd : Nat → Counted (Desc × Nat)}
    (hrd : ∀ n, Bounded inp n (rd n)) (c n : Nat) (hn : n ≤ inp.length) :
    Bounded inp n (readMembersC inp rd c n) := by
  induction c generalizing n with
  | zero => exact done_bounded _ hn
  | succ c ih =>
    unfold readMembersC
    apply andThen_bounded one_readStr
    intro a ha
    apply andThen_bounded (one_readNum (by decide))
    intro b hb
    apply andThen_bounded (hrd _)
    intro d hd
    apply andThen_bounded (ih _ hd)
    intro e he
    exact done_bounded _ he

theorem decodeFromC_bounded (inp : Bytes) (fuel n : Nat) :
    Bounded inp n (decodeFromC inp fuel n) := by
  induction fuel generalizing n with
  | zero =>
    refine ⟨by simp [decodeFromC, one], ?_⟩
    intro a ha; cases ha
  | succ fuel ih =>
    unfold decodeFromC
    apply andThen_bounded (one_readNum (by decide))
    intro t ht
    split
    all_goals
      repeat (first
        | exact error_bounded _
        | exact one_readNum (by decide)
        | exact one_readBool
        | exact one_readStr
        | (apply done_bounded; assumption)
        | exact ih _
        | (apply readStrsC_bounded; assumption)
        | (apply readDescsC_bounded ih; assumption)
        | (apply readMembersC_bounded ih; assumption)
        | (apply andThen_bounded)
        | intro _ _
        | split)

/-- **Reading a type's description stops within the bytes it was given.**
Whatever the bytes are, however deep the reader may go, and whether it gives
a type or refuses, the reads it starts from `n` on are at most one more than
the bytes from `n` to the end of the buffer. A count in the bytes can be any
number of eight bytes; the loop it governs still goes round no more times
than that. -/
theorem decodeFromC_reads (inp : Bytes) (fuel n : Nat) :
    (decodeFromC inp fuel n).2 ≤ inp.length - n + 1 :=
  (decodeFromC_bounded inp fuel n).1

/-- The reads `decode` starts on a buffer. -/
def decodeReads (inp : Bytes) : Nat := (decodeFromC inp maxDecodeNesting 0).2

/-- **`decode` starts at most one more read than the buffer has bytes**, on
every buffer. -/
theorem decodeReads_le (inp : Bytes) : decodeReads inp ≤ inp.length + 1 := by
  have := decodeFromC_reads inp maxDecodeNesting 0
  simpa [decodeReads] using this

/-- What `decode` gives is what the counted reading gives. -/
theorem decode_counted (inp : Bytes) :
    decode inp = match (decodeFromC inp maxDecodeNesting 0).1 with
      | .ok (t, _) => .ok t
      | .error e => .error e := by
  rw [decodeFromC_fst]; rfl

end HobbesCore.TypeCodec
