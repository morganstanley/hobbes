/-
The characters a regex's capture groups are found in, copied to a new array:
`regexCaptureChars` (`lib/hobbes/boot/patterns.hob`).

    regexCaptureChars cs i e out = if (i == e) then out else
      let _ = (out[i] <- element(cs, i)) in regexCaptureChars(cs, i+1L, e, out)

The compiler writes the call of it, for a regex whose groups are found
without a DFA (`unpackCaptureVars` in `lib/hobbes/lang/pat/regex.C`):

    regexCaptureChars(cs, 0L, size(cs), newArray(size(cs)))

The new array is as long as `cs`, and the loop writes cell `i` for each `i`
from 0 to that length before it hands the array back. So nothing reads a cell
of it that has not been written, and the compiler makes it with `newArray`,
which does not fill it with zeros first.

The loop stops at `e`, which it is handed, and not at the length of `out`:
that the two are the same is the caller's doing, and the theorem is of the
call the compiler writes, with both taken from the length of `cs`.

The proof is of the term where `cs` is an array, and `element` its checked
read. The cells of `cs` hold constants, as the cells of an array of
characters do (`constCells_of_typed`), so each is stored as it is and the new
array ends as a copy of `cs`, cell for cell.
-/
import HobbesCore.FillLoops

namespace HobbesCore

/-- `regexCaptureChars`, as the exporter writes it at `cs : [char]`: variable 0
is the record of its arguments `(cs, i, e, out)`. -/
def regexCaptureCharsFn : Term :=
  .fixfn (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f1") (.proj (.var 0) ".f2"))
    (.proj (.var 0) ".f3")
    (.let_ (.aset .checked (.proj (.var 0) ".f3") (.proj (.var 0) ".f1")
        (.app elementFn
          (.argCons ".f0" (.proj (.var 0) ".f0")
            (.argCons ".f1" (.proj (.var 0) ".f1")
              .recNil))))
      (.app (.var 2)
        (.argCons ".f0" (.proj (.var 1) ".f0")
          (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.var 1) ".f1") (.lit (.long 1)))
            (.argCons ".f2" (.proj (.var 1) ".f2")
              (.argCons ".f3" (.proj (.var 1) ".f3")
                .recNil)))))))

@[unfolds] theorem regexCaptureCharsFn_subst (σ : Nat → Term) :
    regexCaptureCharsFn.subst σ = regexCaptureCharsFn := rfl

@[unfolds] theorem regexCaptureCharsFn_rename (ξ : Nat → Nat) :
    regexCaptureCharsFn.rename ξ = regexCaptureCharsFn := rfl

theorem regexCaptureCharsFn_call {μ : Store} {a : Nat} :
    Step μ (.app regexCaptureCharsFn (.loc a)) μ
  (.ite (.op2 (.cmp .eq .long) (.proj (.loc a) ".f1") (.proj (.loc a) ".f2"))
    (.proj (.loc a) ".f3")
    (.let_ (.aset .checked (.proj (.loc a) ".f3") (.proj (.loc a) ".f1")
        (.app elementFn
          (.argCons ".f0" (.proj (.loc a) ".f0")
            (.argCons ".f1" (.proj (.loc a) ".f1")
              .recNil))))
      (.app regexCaptureCharsFn
        (.argCons ".f0" (.proj (.loc a) ".f0")
          (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.loc a) ".f1") (.lit (.long 1)))
            (.argCons ".f2" (.proj (.loc a) ".f2")
              (.argCons ".f3" (.proj (.loc a) ".f3")
                .recNil))))))) :=
  Step.betaFix .loc

/-- The call the compiler writes: `regexCaptureChars(x, 0L, size(x), newArray(size(x)))`,
where `size` of an array is its length. -/
def regexCaptureCharsOf (x : Term) : Term :=
  .app regexCaptureCharsFn
    (.argCons ".f0" x
      (.argCons ".f1" (.lit (.long 0))
        (.argCons ".f2" (.alen x)
          (.argCons ".f3" (.anew (.alen x))
            .recNil))))

/-- `regexCaptureChars :: ([a], long, long, [a]) -> [a]`, at any type of element. -/
theorem regexCaptureCharsFn_typed (S Γ : Ctx) (a : Ty) :
    HasType S Γ regexCaptureCharsFn
      (.fn (.record (.rowCons ".f0" (.arr a) (.rowCons ".f1" (.prim .long)
        (.rowCons ".f2" (.prim .long) (.rowCons ".f3" (.arr a) .rowNil))))) (.arr a)) := by
  have hel : ∀ Γ, HasType S Γ elementFn
      (.fn (.record (.rowCons ".f0" (.arr a) (.rowCons ".f1" (.prim .long) .rowNil))) a) := by
    intro Γ
    unfold elementFn
    repeat' constructor
  unfold regexCaptureCharsFn
  repeat' (first | exact hel _ | constructor)

/-- Every cell of an array is written, and holds a constant. -/
def ConstCells (cs : Cells) : Prop := ∀ m, m < cs.length → ∃ c, nth? cs m = some (some (.lit c))

theorem ConstCells.written {cs : Cells} (h : ConstCells cs) : Written cs := fun m hm => by
  obtain ⟨c, hc⟩ := h m hm
  exact ⟨_, hc⟩

private theorem cellsOk_prim_lit {S : Ctx} {p : Prim} {cs : Cells} {Ts : List Ty}
    (h : CellsOk S cs Ts) :
    (∀ T, T ∈ Ts → T = .prim p) → ∀ {k : Nat} {v : Term}, nth? cs k = some (some v) →
      ∃ c, v = .lit c := by
  induction h with
  | nil => intro _ k v hk; exact (nth?_nil hk).elim
  | unwritten _ ih =>
    intro hT k v hk
    cases k with
    | zero => cases hk
    | succ k => exact ih (fun T hm => hT T (List.mem_cons_of_mem _ hm)) hk
  | written hv ht _ ih =>
    intro hT k v hk
    cases k with
    | zero =>
      cases hk
      have hp := hT _ (List.mem_cons_self ..)
      subst hp
      obtain ⟨c, hc, _⟩ := canon_prim hv ht
      exact ⟨c, hc⟩
    | succ k => exact ih (fun T hm => hT T (List.mem_cons_of_mem _ hm)) hk

/--
An array of a primitive type (`[char]`), in a store that is what a typing
says, with every cell written, has a constant in each cell, and fewer than
2^63 cells.
-/
theorem constCells_of_typed {S : Ctx} {μ : Store} {xs : Nat} {scs : Cells} {p : Prim}
    (hok : StoreOk S μ) (hT : lookup S xs = some (.arr (.prim p)))
    (hxs : nth? μ xs = some (.array scs)) (hsw : Written scs) :
    ConstCells scs ∧ scs.length < 2 ^ 63 := by
  cases hok.2 _ _ _ hxs hT with
  | array h hlt =>
    refine ⟨fun m hm => ?_, hlt⟩
    obtain ⟨v, hv⟩ := hsw m hm
    obtain ⟨c, rfl⟩ := cellsOk_prim_lit (p := p) h
      (fun T hm => List.eq_of_mem_replicate hm) hv
    exact ⟨c, hv⟩

private theorem nth?_ext {α : Type} :
    ∀ (xs ys : List α), xs.length = ys.length →
      (∀ m, m < xs.length → nth? xs m = nth? ys m) → xs = ys
  | [], [], _, _ => rfl
  | [], _ :: _, h, _ => by simp at h
  | _ :: _, [], h, _ => by simp at h
  | x :: xs, y :: ys, h, hn => by
    have h0 : some x = some y := hn 0 (Nat.zero_lt_succ _)
    cases h0
    rw [nth?_ext xs ys (Nat.succ.inj h) (fun m hm => hn (m + 1) (Nat.succ_lt_succ hm))]

set_option maxHeartbeats 4000000 in
/--
`regexCaptureChars(xs, i, n, r)`, for `xs` an array of `n` cells with a
constant in each and `r` another of `n` cells, where the cells of `r` below
`i` are those of `xs` and nothing has been written to the rest, runs to `r`
with the cells of `xs` in it. It leaves every other object as it was, and
everything in the store written.
-/
theorem regexCaptureChars_runs {R : Term → Prop} {xs r : Nat} {scs : Cells} (hxr : xs ≠ r)
    (hsc : ConstCells scs) (hlt : scs.length < 2 ^ 63) :
    ∀ (k i : Nat) (μ : Store) (a : Nat) (cs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some (.loc xs), some (.lit (.long (Int64.ofNat i))),
          some (.lit (.long (Int64.ofNat scs.length))), some (.loc r)]) →
      nth? μ xs = some (.array scs) → nth? μ r = some (.array cs) →
      cs.length = scs.length → i + k = scs.length →
      (∀ m, m < i → nth? cs m = nth? scs m) →
      (∀ m, i ≤ m → m < cs.length → nth? cs m = some none) →
      Reaches μ (.app regexCaptureCharsFn (.loc a)) (fun μ' e' => e' = .loc r ∧
        nth? μ' r = some (.array scs) ∧
        (∀ l o, l ≠ r → nth? μ l = some o → nth? μ' l = some o) ∧
        (∀ M, SoundM R M μ → SoundM R M μ'))
  | 0, i, μ, a, cs, ha, hsrc, hr, hlen, hik, hw, _ => by
    have hi : i = scs.length := by omega
    subst hi
    have hcs : cs = scs := nth?_ext cs scs hlen (fun m hm => hw m (by omega))
    subst hcs
    apply Reaches.step regexCaptureCharsFn_call
    adv
    exact Reaches.done ⟨rfl, hr, fun _ _ _ h => h, fun _ h => h⟩
  | k + 1, i, μ, a, cs, ha, hsrc, hr, hlen, hik, hw, hbl => by
    have hi63 : i < 2 ^ 63 := by omega
    obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
    have hne : ¬ Int64.ofNat i = Int64.ofNat scs.length := by
      intro h
      have := int64_ofNat_inj hi63 hlt h
      omega
    obtain ⟨c, hcell0⟩ := hsc i (by omega)
    have hcell := hcell0
    rw [← hin] at hcell
    have hblank : nth? cs (Int64.ofNat i).toInt.toNat = some none := by
      rw [hin]; exact hbl i (Nat.le_refl _) (by omega)
    have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
    apply Reaches.step regexCaptureCharsFn_call
    adv
    -- `element(xs, i)`, then `r[i] <- ` the constant it reads
    advcall
    adv
    refine Reaches.imp (regexCaptureChars_runs (R := R) hxr hsc hlt k (i + 1) _ _
      (setNth cs (Int64.ofNat i).toInt.toNat (some (.lit c))) ?_ ?_ ?_ ?_ ?_ ?_ ?_) ?_
    · rw [int64_ofNat_succ']; sto
    · sto
    · sto
    · rw [length_setNth]; exact hlen
    · omega
    · intro m hm
      rw [hin]
      by_cases hmi : m = i
      · subst hmi
        rw [nth?_setNth_eq cs _ _ (by omega)]
        exact hcell0.symm
      · rw [nth?_setNth_ne cs _ m _ hmi]
        exact hw m (by omega)
    · intro m hm hl
      rw [length_setNth] at hl
      rw [hin, nth?_setNth_ne cs _ m _ (by omega)]
      exact hbl m (by omega) hl
    · intro μ' e' hq
      obtain ⟨rfl, hr', hfr, hs⟩ := hq
      exact ⟨rfl, hr', fun l o hl h => hfr l o hl (by sto), fun M h => hs M (by snd)⟩

set_option maxHeartbeats 1000000 in
/--
`regexCaptureChars(xs, 0L, size(xs), newArray(size(xs)))`, where it is well
typed, for `xs` an array with a constant in every cell, runs to a new array
that holds the cells of `xs`: every cell of it is written, and cell `m` is
cell `m` of `xs`. It leaves every object that was in the store as it was, and
everything in the store written.
-/
theorem regexCaptureChars_fills {R : Term → Prop} {μ : Store} {xs : Nat} {scs : Cells}
    (hxs : nth? μ xs = some (.array scs)) (hsc : ConstCells scs) (hlt : scs.length < 2 ^ 63) :
    Reaches μ (regexCaptureCharsOf (.loc xs)) (fun μ' e' => e' = .loc μ.length ∧
      nth? μ' μ.length = some (.array scs) ∧
      (∀ l o, nth? μ l = some o → nth? μ' l = some o) ∧
      (∀ M, SoundM R M μ → SoundM R M μ')) := by
  obtain ⟨hn0, hnn⟩ := int64_ofNat_toInt hlt
  have hxlt := nth?_lt _ _ _ hxs
  unfold regexCaptureCharsOf
  adv
  refine Reaches.imp (regexCaptureChars_runs (R := R) (xs := xs) (r := μ.length)
    (Nat.ne_of_lt hxlt) hsc hlt scs.length 0 _ _
    (List.replicate (Int64.ofNat scs.length).toInt.toNat none) ?_ ?_ ?_ ?_ ?_ ?_ ?_) ?_
  · sto
  · sto
  · sto
  · rw [List.length_replicate, hnn]
  · omega
  · intro m hm; omega
  · intro m _ hm
    rw [List.length_replicate] at hm
    exact nth?_replicate_blank _ m hm
  · intro μ' e' hq
    obtain ⟨rfl, hr', hfr, hs⟩ := hq
    refine ⟨rfl, hr', fun l o h => hfr l o (Nat.ne_of_lt (nth?_lt _ _ _ h)) (by sto),
      fun M hμ => ?_⟩
    exact (hs (Marked M μ.length) (by snd)).done hr' hsc.written

/--
So no run of that call reads a cell that has not been written, or fails in
any other way: wherever a run of it has got to, it is not about to fail. Here
`xs` is an array of a primitive type, as an array of characters is, in a
store that is what a typing says, with every cell written.
-/
theorem regexCaptureChars_never_fails {S : Ctx} {T : Ty} {μ μ' : Store} {xs : Nat}
    {scs : Cells} {p : Prim} {e : Term} {q : FaultKind} (hok : StoreOk S μ)
    (ht : HasType S [] (regexCaptureCharsOf (.loc xs)) T)
    (hT : lookup S xs = some (.arr (.prim p)))
    (hxs : nth? μ xs = some (.array scs)) (hsw : Written scs)
    (h : Steps μ (regexCaptureCharsOf (.loc xs)) μ' e) : ¬ Fault q μ' e := by
  obtain ⟨hsc, hlt⟩ := constCells_of_typed hok hT hxs hsw
  obtain ⟨_, _, hrun, rfl, _⟩ :=
    regexCaptureChars_fills (R := fun _ => False) hxs hsc hlt S T hok ht
  exact hrun.never_fails .loc h

end HobbesCore
