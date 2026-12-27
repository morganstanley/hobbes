/-
The second reader of a type's description: `ty::decode` in
`include/hobbes/reflect.H`.

A program that only reads or writes storage files does so through
`reflect.H` and `fregion.H`, without the compiler, and that header has a
reader of its own for the types a file holds. It reads the same bytes as
`decodeFrom` in `lib/hobbes/lang/type.C` (`HobbesCore/TypeCodec.lean`), for
ten of the sixteen kinds of type, to a depth of 512, and it compares each
count with the bytes that are left before it starts on the loop.

`rdecodeFrom` follows it line by line.
-/
import HobbesCore.TypeCodec

namespace HobbesCore.TypeCodec

/-- `ty::decodeFrom` in `reflect.H`, with the levels of nesting it may still
go down (`reflectDecodeGuard`) and its place in the buffer. -/
def rdecodeFrom (inp : Bytes) : Nat → Nat → Except Err (Desc × Nat)
  | 0, _ => .error .tooDeep
  | fuel + 1, n =>
    match readNum inp n 4 with
    | .error e => .error e
    | .ok (tag, n) =>
      match tag with
      | 0 =>
        match readStr inp n with
        | .error e => .error e
        | .ok (name, n) =>
          match readBool inp n with
          | .error e => .error e
          | .ok (false, n) => .ok (.prim name, n)
          | .ok (true, n) =>
            match rdecodeFrom inp fuel n with
            | .error e => .error e
            | .ok (rep, n) => .ok (.primRep name rep, n)
      | 2 =>
        match readStr inp n with
        | .error e => .error e
        | .ok (name, n) => .ok (.tvar name, n)
      | 4 =>
        match rdecodeFrom inp fuel n with
        | .error e => .error e
        | .ok (ty, n) =>
          match rdecodeFrom inp fuel n with
          | .error e => .error e
          | .ok (len, n) => .ok (.fixedArr ty len, n)
      | 5 =>
        match rdecodeFrom inp fuel n with
        | .error e => .error e
        | .ok (ty, n) => .ok (.arr ty, n)
      | 6 =>
        match readNum inp n 8 with
        | .error e => .error e
        | .ok (c, n) =>
          if n ≤ inp.length ∧ c ≤ inp.length - n then
            match readMembers inp (rdecodeFrom inp fuel) c n with
            | .error e => .error e
            | .ok (ms, n) => .ok (.variant ms, n)
          else .error .count
      | 7 =>
        match readNum inp n 8 with
        | .error e => .error e
        | .ok (c, n) =>
          if n ≤ inp.length ∧ c ≤ inp.length - n then
            match readMembers inp (rdecodeFrom inp fuel) c n with
            | .error e => .error e
            | .ok (ms, n) => .ok (.record ms, n)
          else .error .count
      | 11 =>
        match readNum inp n 8 with
        | .error e => .error e
        | .ok (v, n) => .ok (.tlong v, n)
      | 12 =>
        match rdecodeFrom inp fuel n with
        | .error e => .error e
        | .ok (f, n) =>
          match readNum inp n 8 with
          | .error e => .error e
          | .ok (c, n) =>
            if n ≤ inp.length ∧ c ≤ inp.length - n then
              match readDescs (rdecodeFrom inp fuel) c n with
              | .error e => .error e
              | .ok (args, n) => .ok (.tapp f args, n)
            else .error .count
      | 13 =>
        match readStr inp n with
        | .error e => .error e
        | .ok (name, n) =>
          match rdecodeFrom inp fuel n with
          | .error e => .error e
          | .ok (ty, n) => .ok (.recursive name ty, n)
      | 15 =>
        match readNum inp n 8 with
        | .error e => .error e
        | .ok (c, n) =>
          if n ≤ inp.length ∧ c ≤ inp.length - n then
            match readStrs inp c n with
            | .error e => .error e
            | .ok (names, n) =>
              match rdecodeFrom inp fuel n with
              | .error e => .error e
              | .ok (body, n) => .ok (.tabs names body, n)
          else .error .count
      | _ => .error .malformed

/-- `maxReflectDecodeDepth`. -/
def maxReflectDecodeDepth : Nat := 512

/-- `ty::decode`. -/
def rdecode (inp : Bytes) : Except Err Desc :=
  match rdecodeFrom inp maxReflectDecodeDepth 0 with
  | .ok (t, _) => .ok t
  | .error e => .error e

/-! ## The two readers agree -/

theorem readDescs_mono {rd rd' : Nat → Except Err (Desc × Nat)}
    (h : ∀ n d n', rd n = .ok (d, n') → rd' n = .ok (d, n')) :
    ∀ (c n : Nat) (r : Descs × Nat), readDescs rd c n = .ok r → readDescs rd' c n = .ok r
  | 0, _, _, hr => by simpa [readDescs] using hr
  | c + 1, n, r, hr => by
    unfold readDescs at hr
    split at hr
    · rename_i d m hd
      split at hr
      · rename_i ds m' hds
        simp [readDescs, h _ _ _ hd, readDescs_mono h c _ _ hds]
        simpa using hr
      · cases hr
    · cases hr

theorem readMembers_mono {inp : Bytes} {rd rd' : Nat → Except Err (Desc × Nat)}
    (h : ∀ n d n', rd n = .ok (d, n') → rd' n = .ok (d, n')) :
    ∀ (c n : Nat) (r : Members × Nat),
      readMembers inp rd c n = .ok r → readMembers inp rd' c n = .ok r
  | 0, _, _, hr => by simpa [readMembers] using hr
  | c + 1, n, r, hr => by
    unfold readMembers at hr
    split at hr
    · rename_i name m hname
      split at hr
      · rename_i num m2 hnum
        split at hr
        · rename_i ty m3 hty
          split at hr
          · rename_i ms m4 hms
            simp [readMembers, hname, hnum, h _ _ _ hty, readMembers_mono h c _ _ hms]
            simpa using hr
          · cases hr
        · cases hr
      · cases hr
    · cases hr

/-- **What the reader in `reflect.H` reads, the reader in `type.C` reads the
same way.** Whatever the bytes are, if `ty::decodeFrom` gives a type from
some place in a buffer, `decodeFrom` gives that type from there and ends at
the same place. -/
theorem rdecodeFrom_decodeFrom (inp : Bytes) : ∀ (fuel n : Nat) (d : Desc) (n' : Nat),
    rdecodeFrom inp fuel n = .ok (d, n') → decodeFrom inp fuel n = .ok (d, n') := by
  intro fuel
  induction fuel with
  | zero => intro n d n' h; cases h
  | succ fuel ih =>
    intro n d n' h
    unfold rdecodeFrom at h
    split at h
    · cases h
    · repeat' split at h
      all_goals first
        | cases h; done
        | (injection h with h; injection h with h1 h2; subst h1 h2
           repeat (first
             | (have h := ih _ _ _ ‹rdecodeFrom _ _ _ = Except.ok _›
                clear ‹rdecodeFrom _ _ _ = Except.ok _›)
             | (have h := readDescs_mono ih _ _ _ ‹readDescs (rdecodeFrom _ _) _ _ = Except.ok _›
                clear ‹readDescs (rdecodeFrom _ _) _ _ = Except.ok _›)
             | (have h := readMembers_mono ih _ _ _ ‹readMembers _ (rdecodeFrom _ _) _ _ = Except.ok _›
                clear ‹readMembers _ (rdecodeFrom _ _) _ _ = Except.ok _›))
           simp [decodeFrom, *])

/-- A reading that gives a type gives it with more levels to go down too. -/
theorem decodeFrom_succ (inp : Bytes) : ∀ (fuel n : Nat) (d : Desc) (n' : Nat),
    decodeFrom inp fuel n = .ok (d, n') → decodeFrom inp (fuel + 1) n = .ok (d, n') := by
  intro fuel
  induction fuel with
  | zero => intro n d n' h; cases h
  | succ fuel ih =>
    intro n d n' h
    unfold decodeFrom at h
    split at h
    · cases h
    · repeat' split at h
      all_goals first
        | cases h; done
        | (injection h with h; injection h with h1 h2; subst h1 h2
           repeat (first
             | (have h := ih _ _ _ ‹decodeFrom inp fuel _ = Except.ok _›
                clear ‹decodeFrom inp fuel _ = Except.ok _›)
             | (have h := readDescs_mono ih _ _ _ ‹readDescs (decodeFrom inp fuel) _ _ = Except.ok _›
                clear ‹readDescs (decodeFrom inp fuel) _ _ = Except.ok _›)
             | (have h := readMembers_mono ih _ _ _ ‹readMembers _ (decodeFrom inp fuel) _ _ = Except.ok _›
                clear ‹readMembers _ (decodeFrom inp fuel) _ _ = Except.ok _›))
           rw [decodeFrom]
           simp [*])

theorem decodeFrom_mono (inp : Bytes) {fuel n : Nat} {d : Desc} {n' : Nat} (k : Nat)
    (h : decodeFrom inp fuel n = .ok (d, n')) : decodeFrom inp (fuel + k) n = .ok (d, n') := by
  induction k with
  | zero => exact h
  | succ k ih => exact decodeFrom_succ inp _ _ _ _ ih

/-- **A description `ty::decode` reads, `decode` reads as the same type.** -/
theorem rdecode_decode (inp : Bytes) (t : Desc) (h : rdecode inp = .ok t) : decode inp = .ok t := by
  unfold rdecode at h
  split at h
  · rename_i t' n' ht
    injection h with h; subst h
    have := decodeFrom_mono inp (maxDecodeNesting - maxReflectDecodeDepth)
      (rdecodeFrom_decodeFrom inp _ _ _ _ ht)
    have e : maxReflectDecodeDepth + (maxDecodeNesting - maxReflectDecodeDepth) = maxDecodeNesting := by
      decide
    rw [e] at this
    simp [decode, this]
  · cases h

/-- **The reader in `reflect.H` stays inside the buffer**: if it gives a
type, it ends inside the buffer, at least four bytes on. -/
theorem rdecodeFrom_advances (inp : Bytes) (fuel : Nat) : Advances inp (rdecodeFrom inp fuel) :=
  fun n d n' h => decodeFrom_advances inp fuel n d n' (rdecodeFrom_decodeFrom inp fuel n d n' h)

/-! ## What `reflect.H` writes, it reads back -/

mutual
/-- A type of the ten kinds `reflect.H` has. -/
def Desc.Reflects : Desc → Prop
  | .prim _ | .tvar _ | .tlong _ => True
  | .primRep _ t | .arr t | .recursive _ t | .tabs _ t => t.Reflects
  | .fixedArr a b => a.Reflects ∧ b.Reflects
  | .tapp f args => f.Reflects ∧ args.Reflects
  | .variant ms | .record ms => ms.Reflects
  | .opaquePtr _ _ _ | .tgen _ | .func _ _ | .exists_ _ _ | .tstring _ | .texpr _ => False
def Descs.Reflects : Descs → Prop
  | .nil => True
  | .cons d ds => d.Reflects ∧ ds.Reflects
def Members.Reflects : Members → Prop
  | .nil => True
  | .cons _ _ t ms => t.Reflects ∧ ms.Reflects
end

theorem encode_length_pos (t : Desc) : 1 ≤ (encode t).length := by
  cases t <;> simp [encode] <;> omega

theorem encodeDescs_length : ∀ ds : Descs, ds.length ≤ (encodeDescs ds).length
  | .nil => by simp [Descs.length]
  | .cons d ds => by
    have := encode_length_pos d
    have := encodeDescs_length ds
    simp [encodeDescs, Descs.length]; omega

theorem encodeMembers_length : ∀ ms : Members, ms.length ≤ (encodeMembers ms).length
  | .nil => by simp [Members.length]
  | .cons name num t ms => by
    have := encodeMembers_length ms
    simp [encodeMembers, Members.length, writeStr]; omega

theorem writeStrs_length : ∀ ss : List Bytes, ss.length ≤ (writeStrs ss).length
  | [] => by simp
  | s :: ss => by
    have := writeStrs_length ss
    simp [writeStrs, writeStr]; omega

/-- A buffer that holds some bytes from a place on has room for a count no
greater than their number: what `ensureElementCount` asks. -/
theorem At.room {inp : Bytes} {n c : Nat} {s rest : Bytes} (h : At inp n (s ++ rest))
    (hc : c ≤ s.length) : n ≤ inp.length ∧ c ≤ inp.length - n := by
  have hl := congrArg List.length h.eq
  simp at hl
  exact ⟨h.le, by omega⟩

mutual
theorem rdecodeFrom_encode_at {inp : Bytes} : ∀ (t : Desc) (fuel n : Nat) (rest : Bytes),
    t.depth ≤ fuel → t.Reflects → t.Fits → At inp n (encode t ++ rest) →
    ∃ n', rdecodeFrom inp fuel n = .ok (t, n') ∧ At inp n' rest
  | t, 0, _, _, hd, _, _, _ => by
    cases t <;> simp [Desc.depth] at hd
  | .opaquePtr _ _ _, _ + 1, _, _, _, hr, _, _ => by simp [Desc.Reflects] at hr
  | .tgen _, _ + 1, _, _, _, hr, _, _ => by simp [Desc.Reflects] at hr
  | .func _ _, _ + 1, _, _, _, hr, _, _ => by simp [Desc.Reflects] at hr
  | .exists_ _ _, _ + 1, _, _, _, hr, _, _ => by simp [Desc.Reflects] at hr
  | .tstring _, _ + 1, _, _, _, hr, _, _ => by simp [Desc.Reflects] at hr
  | .texpr _, _ + 1, _, _, _, hr, _, _ => by simp [Desc.Reflects] at hr
  | .prim name, fuel + 1, n, rest, _, _, hf, h => by
    simp only [encode, List.append_assoc] at h
    simp only [Desc.Fits] at hf
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := h.str hf
    obtain ⟨_, e3, h⟩ := h.bool
    exact ⟨_, by simp [rdecodeFrom, e1, e2, e3], h⟩
  | .tvar name, fuel + 1, n, rest, _, _, hf, h => by
    simp only [encode, List.append_assoc] at h
    simp only [Desc.Fits] at hf
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := h.str hf
    exact ⟨_, by simp [rdecodeFrom, e1, e2], h⟩
  | .tlong v, fuel + 1, n, rest, _, _, hf, h => by
    simp only [encode, List.append_assoc] at h
    simp only [Desc.Fits] at hf
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := h.num hf
    exact ⟨_, by simp [rdecodeFrom, e1, e2], h⟩
  | .primRep name rep, fuel + 1, n, rest, hd, hr, hf, h => by
    simp only [encode, List.append_assoc] at h
    simp only [Desc.Fits] at hf
    simp only [Desc.Reflects] at hr
    simp [Desc.depth] at hd
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := h.str hf.1
    obtain ⟨_, e3, h⟩ := h.bool
    obtain ⟨_, e4, h⟩ := rdecodeFrom_encode_at rep fuel _ _ hd hr hf.2 h
    exact ⟨_, by simp [rdecodeFrom, e1, e2, e3, e4], h⟩
  | .arr a, fuel + 1, n, rest, hd, hr, hf, h => by
    simp only [encode, List.append_assoc] at h
    simp only [Desc.Fits] at hf
    simp only [Desc.Reflects] at hr
    simp [Desc.depth] at hd
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := rdecodeFrom_encode_at a fuel _ _ hd hr hf h
    exact ⟨_, by simp [rdecodeFrom, e1, e2], h⟩
  | .recursive name a, fuel + 1, n, rest, hd, hr, hf, h => by
    simp only [encode, List.append_assoc] at h
    simp only [Desc.Fits] at hf
    simp only [Desc.Reflects] at hr
    simp [Desc.depth] at hd
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := h.str hf.1
    obtain ⟨_, e3, h⟩ := rdecodeFrom_encode_at a fuel _ _ hd hr hf.2 h
    exact ⟨_, by simp [rdecodeFrom, e1, e2, e3], h⟩
  | .fixedArr a b, fuel + 1, n, rest, hd, hr, hf, h => by
    simp only [encode, List.append_assoc] at h
    simp only [Desc.Fits] at hf
    simp only [Desc.Reflects] at hr
    simp [Desc.depth, Nat.max_le] at hd
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := rdecodeFrom_encode_at a fuel _ _ hd.1 hr.1 hf.1 h
    obtain ⟨_, e3, h⟩ := rdecodeFrom_encode_at b fuel _ _ hd.2 hr.2 hf.2 h
    exact ⟨_, by simp [rdecodeFrom, e1, e2, e3], h⟩
  | .tabs names body, fuel + 1, n, rest, hd, hr, hf, h => by
    simp only [encode, List.append_assoc] at h
    simp only [Desc.Fits] at hf
    simp only [Desc.Reflects] at hr
    simp [Desc.depth] at hd
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := h.num hf.1
    have hc := h.room (writeStrs_length names)
    obtain ⟨_, e3, h⟩ := At.strs names h hf.2.1
    obtain ⟨_, e4, h⟩ := rdecodeFrom_encode_at body fuel _ _ hd hr hf.2.2 h
    exact ⟨_, by simp [rdecodeFrom, e1, e2, e3, e4, hc], h⟩
  | .tapp f args, fuel + 1, n, rest, hd, hr, hf, h => by
    simp only [encode, List.append_assoc] at h
    simp only [Desc.Fits] at hf
    simp only [Desc.Reflects] at hr
    simp [Desc.depth, Nat.max_le] at hd
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := rdecodeFrom_encode_at f fuel _ _ hd.1 hr.1 hf.1 h
    obtain ⟨_, e3, h⟩ := h.num hf.2.1
    have hc := h.room (encodeDescs_length args)
    obtain ⟨_, e4, h⟩ := rreadDescs_encode_at args fuel _ _ hd.2 hr.2 hf.2.2 h
    exact ⟨_, by simp [rdecodeFrom, e1, e2, e3, e4, hc], h⟩
  | .variant ms, fuel + 1, n, rest, hd, hr, hf, h => by
    simp only [encode, List.append_assoc] at h
    simp only [Desc.Fits] at hf
    simp only [Desc.Reflects] at hr
    simp [Desc.depth] at hd
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := h.num hf.1
    have hc := h.room (encodeMembers_length ms)
    obtain ⟨_, e3, h⟩ := rreadMembers_encode_at ms fuel _ _ hd hr hf.2 h
    exact ⟨_, by simp [rdecodeFrom, e1, e2, e3, hc], h⟩
  | .record ms, fuel + 1, n, rest, hd, hr, hf, h => by
    simp only [encode, List.append_assoc] at h
    simp only [Desc.Fits] at hf
    simp only [Desc.Reflects] at hr
    simp [Desc.depth] at hd
    obtain ⟨_, e1, h⟩ := h.num (by decide)
    obtain ⟨_, e2, h⟩ := h.num hf.1
    have hc := h.room (encodeMembers_length ms)
    obtain ⟨_, e3, h⟩ := rreadMembers_encode_at ms fuel _ _ hd hr hf.2 h
    exact ⟨_, by simp [rdecodeFrom, e1, e2, e3, hc], h⟩
theorem rreadDescs_encode_at {inp : Bytes} : ∀ (ds : Descs) (fuel n : Nat) (rest : Bytes),
    ds.depth ≤ fuel → ds.Reflects → ds.Fits → At inp n (encodeDescs ds ++ rest) →
    ∃ n', readDescs (rdecodeFrom inp fuel) ds.length n = .ok (ds, n') ∧ At inp n' rest
  | .nil, fuel, n, rest, _, _, _, h =>
    ⟨n, by simp [readDescs, Descs.length], by simpa [encodeDescs] using h⟩
  | .cons d ds, fuel, n, rest, hd, hr, hf, h => by
    simp only [encodeDescs, List.append_assoc] at h
    simp only [Descs.Fits] at hf
    simp only [Descs.Reflects] at hr
    simp [Descs.depth, Nat.max_le] at hd
    obtain ⟨_, e1, h⟩ := rdecodeFrom_encode_at d fuel _ _ hd.1 hr.1 hf.1 h
    obtain ⟨_, e2, h⟩ := rreadDescs_encode_at ds fuel _ _ hd.2 hr.2 hf.2 h
    exact ⟨_, by simp [readDescs, Descs.length, e1, e2], h⟩
theorem rreadMembers_encode_at {inp : Bytes} : ∀ (ms : Members) (fuel n : Nat) (rest : Bytes),
    ms.depth ≤ fuel → ms.Reflects → ms.Fits → At inp n (encodeMembers ms ++ rest) →
    ∃ n', readMembers inp (rdecodeFrom inp fuel) ms.length n = .ok (ms, n') ∧ At inp n' rest
  | .nil, fuel, n, rest, _, _, _, h =>
    ⟨n, by simp [readMembers, Members.length], by simpa [encodeMembers] using h⟩
  | .cons name num t ms, fuel, n, rest, hd, hr, hf, h => by
    simp only [encodeMembers, List.append_assoc] at h
    simp only [Members.Fits] at hf
    simp only [Members.Reflects] at hr
    simp [Members.depth, Nat.max_le] at hd
    obtain ⟨_, e1, h⟩ := h.str hf.1
    obtain ⟨_, e2, h⟩ := h.num hf.2.1
    obtain ⟨_, e3, h⟩ := rdecodeFrom_encode_at t fuel _ _ hd.1 hr.1 hf.2.2.1 h
    obtain ⟨_, e4, h⟩ := rreadMembers_encode_at ms fuel _ _ hd.2 hr.2 hf.2.2.2 h
    exact ⟨_, by simp [readMembers, Members.length, e1, e2, e3, e4], h⟩
end

/-- **`ty::decode` reads back what was written for a type of its ten kinds**
that nests no more than 512 levels deep, whatever bytes follow. -/
theorem rdecode_encode (t : Desc) (rest : Bytes) (hd : t.depth ≤ maxReflectDecodeDepth)
    (hr : t.Reflects) (hf : t.Fits) : rdecode (encode t ++ rest) = .ok t := by
  have h : At (encode t ++ rest) 0 (encode t ++ rest) := ⟨by simp, by simp⟩
  obtain ⟨n', e, _⟩ := rdecodeFrom_encode_at t _ _ _ hd hr hf h
  simp [rdecode, e]

end HobbesCore.TypeCodec
