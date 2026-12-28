/-
Loops of the boot scripts that fill a new array or stop with an error part
way: what is shown of each is that it writes every cell of the array before
it hands the array back, unless it stops, and that the only way it stops is
with an error that Hobbes reports. So no run of it reads a cell that has not
been written (see `Fill.lean` and `FillLoops.lean` for the loops that cannot
stop).
-/
import HobbesCore.FillLoops

namespace HobbesCore

/-!
## `select`

    selectStep xs idxs r i = if (i == length(idxs)) then () else
      do { r[i] <- xs[idxs[i]]; selectStep(xs, idxs, r, i+1); }
    select xs idxs = let r = newArray(length(idxs)); _ = selectStep(xs, idxs, r, 0L) in r

`xs[idxs[i]]` stops with an error when `idxs[i]` is not an index of `xs`.
-/

def selectStep : Term :=
  .fixfn (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f3") (.alen (.proj (.var 0) ".f1")))
    (.lit .unit)
    (.let_ (.aset .checked (.proj (.var 0) ".f2") (.proj (.var 0) ".f3") (.aidx .checked (.proj (.var 0) ".f0") (.aidx .checked (.proj (.var 0) ".f1") (.proj (.var 0) ".f3"))))
      (.let_ (.app (.var 2)
          (.argCons ".f0" (.proj (.var 1) ".f0")
            (.argCons ".f1" (.proj (.var 1) ".f1")
              (.argCons ".f2" (.proj (.var 1) ".f2")
                (.argCons ".f3" (.app addLI
                    (.argCons ".f0" (.proj (.var 1) ".f3")
                      (.argCons ".f1" (.lit (.int 1))
                        .recNil)))
                  .recNil)))))
        (.lit .unit))))

@[unfolds] theorem selectStep_subst (σ : Nat → Term) : selectStep.subst σ = selectStep := rfl

@[unfolds] theorem selectStep_rename (ξ : Nat → Nat) : selectStep.rename ξ = selectStep := rfl

theorem selectStep_call {μ : Store} {a : Nat} : Step μ (.app selectStep (.loc a)) μ
  (.ite (.op2 (.cmp .eq .long) (.proj (.loc a) ".f3") (.alen (.proj (.loc a) ".f1")))
    (.lit .unit)
    (.let_ (.aset .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f3") (.aidx .checked (.proj (.loc a) ".f0") (.aidx .checked (.proj (.loc a) ".f1") (.proj (.loc a) ".f3"))))
      (.let_ (.app selectStep
          (.argCons ".f0" (.proj (.loc a) ".f0")
            (.argCons ".f1" (.proj (.loc a) ".f1")
              (.argCons ".f2" (.proj (.loc a) ".f2")
                (.argCons ".f3" (.app addLI
                    (.argCons ".f0" (.proj (.loc a) ".f3")
                      (.argCons ".f1" (.lit (.int 1))
                        .recNil)))
                  .recNil)))))
        (.lit .unit)))) :=
  Step.betaFix .loc

def selectFn : Term :=
  .fixfn (.let_ (.anew (.alen (.proj (.var 0) ".f1")))
    (.let_ (.app selectStep
        (.argCons ".f0" (.proj (.var 1) ".f0")
          (.argCons ".f1" (.proj (.var 1) ".f1")
            (.argCons ".f2" (.var 0)
              (.argCons ".f3" (.lit (.long 0))
                .recNil)))))
      (.var 1)))

@[unfolds] theorem selectFn_subst (σ : Nat → Term) : selectFn.subst σ = selectFn := rfl

@[unfolds] theorem selectFn_rename (ξ : Nat → Nat) : selectFn.rename ξ = selectFn := rfl

theorem selectFn_call {μ : Store} {a : Nat} : Step μ (.app selectFn (.loc a)) μ
  (.let_ (.anew (.alen (.proj (.loc a) ".f1")))
    (.let_ (.app selectStep
        (.argCons ".f0" (.proj (.loc a) ".f0")
          (.argCons ".f1" (.proj (.loc a) ".f1")
            (.argCons ".f2" (.var 0)
              (.argCons ".f3" (.lit (.long 0))
                .recNil)))))
      (.var 1))) :=
  Step.betaFix .loc


/-- Every cell is a written `long`. -/
def Longs (cs : Cells) : Prop :=
  ∀ m, m < cs.length → ∃ n : Int64, nth? cs m = some (some (.lit (.long n)))

theorem selectFn_callv {μ : Store} {v : Term} (hv : Value v) [Closed v] :
    Step μ (.app selectFn v) μ
  (.let_ (.anew (.alen (.proj v ".f1")))
    (.let_ (.app selectStep
        (.argCons ".f0" (.proj v ".f0")
          (.argCons ".f1" (.proj v ".f1")
            (.argCons ".f2" (.var 0)
              (.argCons ".f3" (.lit (.long 0))
                .recNil)))))
      (.var 1))) := by
  have h : Step μ (.app selectFn v) μ _ := Step.betaFix hv
  simp only [unfolds] at h
  exact h

set_option maxHeartbeats 1000000 in
/--
`selectStep(xs, idxs, r, i)` runs to the end with every cell of `r` written,
or to where it reads `xs` at an index it does not have, when `r` is as long
as `idxs` is read to be, its cells below `i` are written and nothing has been
written to the rest. Where it runs to the end, it leaves everything else in
the store written.
-/
theorem selectStep_fills {R : Term → Prop} {xs idxs r N : Nat} {scs ics : Cells} (hxr : xs ≠ r)
    (hir : idxs ≠ r) (hN : N ≤ ics.length) (hlt : N < 2 ^ 63)
    (hlenN : Int64.ofNat ics.length = Int64.ofNat N) (hsw : Written scs) (hil : Longs ics) :
    ∀ (k i : Nat) (μ : Store) (a : Nat) (dcs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some (.loc xs), some (.loc idxs), some (.loc r), some (.lit (.long (Int64.ofNat i)))]) →
      nth? μ xs = some (.array scs) → nth? μ idxs = some (.array ics) →
      nth? μ r = some (.array dcs) → dcs.length = N → i + k = N →
      FilledTo i dcs →
      Reaches μ (.app selectStep (.loc a)) (fun μ' e' =>
        (e' = .lit .unit ∧ ∃ dcs', nth? μ' r = some (.array dcs') ∧ Written dcs' ∧
          (∀ M, SoundM R M μ → SoundM R M μ')) ∨
        Fault .error μ' e')
  | 0, i, μ, a, dcs, ha, hxs, hidx, hr, hlen, hik, hf => by
    have hi : i = N := by omega
    have hi' : Int64.ofNat i = Int64.ofNat ics.length := by rw [hlenN, hi]
    have hf' : FilledTo dcs.length dcs := by rw [hlen, ← hi]; exact hf
    apply Reaches.step selectStep_call
    adv
    exact Reaches.done (.inl ⟨rfl, dcs, hr, hf'.written, fun _ h => h⟩)
  | k + 1, i, μ, a, dcs, ha, hxs, hidx, hr, hlen, hik, hf => by
    have hi63 : i < 2 ^ 63 := by omega
    obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
    have hne : ¬ Int64.ofNat i = Int64.ofNat ics.length := by
      intro h
      rw [hlenN] at h
      have := int64_ofNat_inj hi63 hlt h
      omega
    have hne' : ¬ Int64.ofNat i = Int64.ofNat N := hlenN ▸ hne
    obtain ⟨n, hn⟩ := hil i (by omega)
    have hblank : nth? dcs i = some none := hf.2 i (Nat.le_refl _) (by omega)
    rw [← hin] at hn hblank
    have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
    apply Reaches.step selectStep_call
    adv
    by_cases hin' : 0 ≤ n.toInt ∧ n.toInt.toNat < scs.length
    · obtain ⟨hn0, hnl⟩ := hin'
      obtain ⟨v, hcell⟩ := hsw _ hnl
      adv
      -- `r[i] <- xs[idxs[i]]`
      apply Reaches.typed; intro S1 hok1
      obtain ⟨hv, A, hvA⟩ := hok1.arrCell hxs hcell
      obtain ⟨μ1, v', hcopy, hext⟩ := copy_blank hok1 hv hvA
      apply Reaches.step (.let_ (.write hv hr hi0 hblank hcopy))
      adv
      advcall
      adv
      apply Reaches.let_
      · refine selectStep_fills (R := R) hxr hir hN hlt hlenN hsw hil k (i + 1) _ _
          (setNth dcs (Int64.ofNat i).toInt.toNat (some v')) ?_ ?_ ?_ ?_ ?_ ?_ ?_
        · rw [int64_ofNat_succ]; sto
        · sto
        · sto
        · sto
        · rw [length_setNth]; exact hlen
        · omega
        · rw [hin]; exact hf.set (by omega) v'
      · intro μ' e' hq
        cases hq with
        | inl hq =>
          obtain ⟨rfl, dcs', hr', hw', hs⟩ := hq
          adv
          refine Reaches.done (.inl ⟨rfl, dcs', hr', hw', fun M h => hs M ?_⟩)
          have hvok : v.Ok R := h.cell_ok hxs hcell
          obtain ⟨h1, hc'⟩ := hcopy.ok (R := R) (T := M) (by snd) ⟨hvok, trivial⟩
          have hv'ok : v'.Ok R := hc'.1
          snd
        | inr hq => exact Reaches.done (.inr (.let_ hq))
    · refine Reaches.done (.inr (.let_ (.asetV .loc .lit (Fault.readIndex (k := .checked) hxs ?_))))
      omega

set_option maxHeartbeats 1000000 in
/--
`select(xs, idxs)`, where it is well typed, for `xs` an array with every cell
written and `idxs` an array of numbers, runs to a new array with every cell
written, leaving everything else in the store written, or to where it stops
with an error. The array is as long as `idxs` is read to be, which is its
length unless that is 2^63 or more. The argument is any value that is the
record of the two.
-/
theorem select_fills_or_stops {R : Term → Prop} {μ : Store} {v : Term} {b j k0 k1 xs idxs : Nat}
    {ls : List String} {cs0 scs ics : Cells} (hv : Value v) [Closed v]
    (hr : RecRef v b j) (hb : nth? μ b = some (.record ls cs0))
    (hi0 : idx? (viewLabels ls j) ".f0" = some k0)
    (hc0 : nth? cs0 (k0 + j) = some (some (.loc xs)))
    (hi1 : idx? (viewLabels ls j) ".f1" = some k1)
    (hc1 : nth? cs0 (k1 + j) = some (some (.loc idxs)))
    (hxs : nth? μ xs = some (.array scs)) (hidx : nth? μ idxs = some (.array ics))
    (hsw : Written scs) (hil : Longs ics) (hn : 0 ≤ (Int64.ofNat ics.length).toInt) :
    Reaches μ (.app selectFn v) (fun μ' e' =>
      (∃ r cs, e' = .loc r ∧ nth? μ' r = some (.array cs) ∧ Written cs ∧
        (∀ M, SoundM R M μ → SoundM R M μ')) ∨ Fault .error μ' e') := by
  have hNle := int64_ofNat_le ics.length hn
  have hN63 : (Int64.ofNat ics.length).toInt.toNat < 2 ^ 63 := by
    have := Int64.toInt_lt (Int64.ofNat ics.length); omega
  have hxlt := nth?_lt _ _ _ hxs
  have hilt := nth?_lt _ _ _ hidx
  apply Reaches.step (selectFn_callv hv)
  adv
  apply Reaches.let_
  · refine selectStep_fills (R := R) (xs := xs) (idxs := idxs) (r := μ.length) (scs := scs)
      (ics := ics) (Nat.ne_of_lt hxlt) (Nat.ne_of_lt hilt) hNle hN63
      (int64_eq_ofNat _ hn).symm hsw hil (Int64.ofNat ics.length).toInt.toNat 0 _ _
      (List.replicate (Int64.ofNat ics.length).toInt.toNat none) ?_ ?_ ?_ ?_ ?_ ?_ ?_
    · sto
    · sto
    · sto
    · sto
    · rw [List.length_replicate]
    · simp
    · exact FilledTo.new _
  · intro μ' e' hq
    cases hq with
    | inl hq =>
      obtain ⟨rfl, cs, hr', hw, hs⟩ := hq
      adv
      exact Reaches.done (.inl ⟨_, cs, rfl, hr', hw,
        fun M hμ => (hs (Marked M μ.length) (by snd)).done hr' hw⟩)
    | inr hq => exact Reaches.done (.inr (.let_ hq))

/-- `select(xs, idxs)` for `idxs` read to have a negative length stops. -/
theorem select_negative {μ : Store} {v : Term} {b j k1 idxs : Nat}
    {ls : List String} {cs0 ics : Cells} (hv : Value v) [Closed v]
    (hr : RecRef v b j) (hb : nth? μ b = some (.record ls cs0))
    (hi1 : idx? (viewLabels ls j) ".f1" = some k1)
    (hc1 : nth? cs0 (k1 + j) = some (some (.loc idxs)))
    (hidx : nth? μ idxs = some (.array ics))
    (hn : (Int64.ofNat ics.length).toInt < 0) :
    Reaches μ (.app selectFn v) (fun μ' e' => Fault .error μ' e') := by
  apply Reaches.step (selectFn_callv hv)
  adv
  exact Reaches.done (.let_ (.newNegative hn))

/--
So `select` is never about to read a cell that has not been written, or
memory that is not an array's: the one way it stops is with an error.
-/
theorem select_stops_only_with_an_error {S : Ctx} {T : Ty} {μ μ' : Store} {b xs idxs : Nat}
    {scs ics : Cells} {e : Term} {q : FaultKind} (hok : StoreOk S μ)
    (ht : HasType S [] (.app selectFn (.loc b)) T)
    (hb : nth? μ b = some (.record [".f0", ".f1"] [some (.loc xs), some (.loc idxs)]))
    (hxs : nth? μ xs = some (.array scs)) (hidx : nth? μ idxs = some (.array ics))
    (hsw : Written scs) (hil : Longs ics)
    (h : Steps μ (.app selectFn (.loc b)) μ' e) (hf : Fault q μ' e) : q = .error := by
  haveI : Closed (.loc b) := ⟨fun _ => rfl, fun _ => rfl⟩
  by_cases hn : 0 ≤ (Int64.ofNat ics.length).toInt
  · obtain ⟨_, _, hrun, hq⟩ := select_fills_or_stops (R := fun _ => False) .loc .loc hb
      (k0 := 0) rfl rfl (k1 := 1) rfl rfl hxs hidx hsw hil hn S T hok ht
    cases hq with
    | inl hq =>
      obtain ⟨_, _, rfl, _⟩ := hq
      exact absurd hf (hrun.never_fails .loc h)
    | inr hq => exact hrun.fails_only hq h hf
  · obtain ⟨_, _, hrun, hq⟩ := select_negative .loc .loc hb (k1 := 1) rfl rfl hidx
      (by omega) S T hok ht
    exact hrun.fails_only hq h hf

end HobbesCore
