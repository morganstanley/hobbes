/-
More loops of the boot scripts that fill a new array, each shown to write
every cell before it hands the array back (see `Fill.lean`): `unzip`,
`selectRange` and `reverse`.

Each function is defined here as the term the compiler's exporter writes for
it, with the functions it calls named. A `_call` theorem is the step that
calls one, with the body written out, and the `_subst` and `_rename` ones say
that it has no free variables. `Run.lean` finds the steps of the runs.

An element is copied into its cell when it is a record, a variant or a
fixed-length array, and the copy can be made because the element has the
cell's type. So each run here carries its typing (`Reaches`, in `Copy.lean`).
-/
import HobbesCore.Run

namespace HobbesCore

/-!
## `unzip`

    unzipStep ps xs ys i n = if (i == n) then () else
      do { xs[i] <- ps[i].0; ys[i] <- ps[i].1; return unzipStep(ps, xs, ys, i+1, n) }
    unzip ps = do { n = length(ps); xs = newArray(n); ys = newArray(n);
                    unzipStep(ps, xs, ys, 0L, n); return (xs, ys) }
-/

def addLI : Term :=
  .fixfn (.op2 (.arith .add .long) (.proj (.var 0) ".f0") (.op1 (.conv .i2l) (.proj (.var 0) ".f1")))

@[unfolds] theorem addLI_subst (σ : Nat → Term) : addLI.subst σ = addLI := rfl

@[unfolds] theorem addLI_rename (ξ : Nat → Nat) : addLI.rename ξ = addLI := rfl

theorem addLI_call {μ : Store} {a : Nat} : Step μ (.app addLI (.loc a)) μ
  (.op2 (.arith .add .long) (.proj (.loc a) ".f0") (.op1 (.conv .i2l) (.proj (.loc a) ".f1"))) :=
  Step.betaFix .loc

def unzipStep : Term :=
  .fixfn (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f3") (.proj (.var 0) ".f4"))
    (.lit .unit)
    (.let_ (.aset .checked (.proj (.var 0) ".f1") (.proj (.var 0) ".f3") (.proj (.aidx .checked (.proj (.var 0) ".f0") (.proj (.var 0) ".f3")) ".f0"))
      (.let_ (.aset .checked (.proj (.var 1) ".f2") (.proj (.var 1) ".f3") (.proj (.aidx .checked (.proj (.var 1) ".f0") (.proj (.var 1) ".f3")) ".f1"))
        (.app (.var 3)
          (.argCons ".f0" (.proj (.var 2) ".f0")
            (.argCons ".f1" (.proj (.var 2) ".f1")
              (.argCons ".f2" (.proj (.var 2) ".f2")
                (.argCons ".f3" (.app addLI
                    (.argCons ".f0" (.proj (.var 2) ".f3")
                      (.argCons ".f1" (.lit (.int 1))
                        .recNil)))
                  (.argCons ".f4" (.proj (.var 2) ".f4")
                    .recNil)))))))))

@[unfolds] theorem unzipStep_subst (σ : Nat → Term) : unzipStep.subst σ = unzipStep := rfl

@[unfolds] theorem unzipStep_rename (ξ : Nat → Nat) : unzipStep.rename ξ = unzipStep := rfl

theorem unzipStep_call {μ : Store} {a : Nat} : Step μ (.app unzipStep (.loc a)) μ
  (.ite (.op2 (.cmp .eq .long) (.proj (.loc a) ".f3") (.proj (.loc a) ".f4"))
    (.lit .unit)
    (.let_ (.aset .checked (.proj (.loc a) ".f1") (.proj (.loc a) ".f3") (.proj (.aidx .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f3")) ".f0"))
      (.let_ (.aset .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f3") (.proj (.aidx .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f3")) ".f1"))
        (.app unzipStep
          (.argCons ".f0" (.proj (.loc a) ".f0")
            (.argCons ".f1" (.proj (.loc a) ".f1")
              (.argCons ".f2" (.proj (.loc a) ".f2")
                (.argCons ".f3" (.app addLI
                    (.argCons ".f0" (.proj (.loc a) ".f3")
                      (.argCons ".f1" (.lit (.int 1))
                        .recNil)))
                  (.argCons ".f4" (.proj (.loc a) ".f4")
                    .recNil))))))))) :=
  Step.betaFix .loc

def unzipFn : Term :=
  .fixfn (.let_ (.alen (.proj (.var 0) ".f0"))
    (.let_ (.anew (.var 0))
      (.let_ (.anew (.var 1))
        (.let_ (.app unzipStep
            (.argCons ".f0" (.proj (.var 3) ".f0")
              (.argCons ".f1" (.var 1)
                (.argCons ".f2" (.var 0)
                  (.argCons ".f3" (.lit (.long 0))
                    (.argCons ".f4" (.var 2)
                      .recNil))))))
          (.recCons ".f0" (.var 2) (.recCons ".f1" (.var 1) .recNil))))))

@[unfolds] theorem unzipFn_subst (σ : Nat → Term) : unzipFn.subst σ = unzipFn := rfl

@[unfolds] theorem unzipFn_rename (ξ : Nat → Nat) : unzipFn.rename ξ = unzipFn := rfl

theorem unzipFn_call {μ : Store} {a : Nat} : Step μ (.app unzipFn (.loc a)) μ
  (.let_ (.alen (.proj (.loc a) ".f0"))
    (.let_ (.anew (.var 0))
      (.let_ (.anew (.var 1))
        (.let_ (.app unzipStep
            (.argCons ".f0" (.proj (.loc a) ".f0")
              (.argCons ".f1" (.var 1)
                (.argCons ".f2" (.var 0)
                  (.argCons ".f3" (.lit (.long 0))
                    (.argCons ".f4" (.var 2)
                      .recNil))))))
          (.recCons ".f0" (.var 2) (.recCons ".f1" (.var 1) .recNil)))))) :=
  Step.betaFix .loc

/--
Every cell is written, with a pair: a record, or the rest of one, whose `.f0`
and `.f1` are written.
-/
def Pairs (μ : Store) (ps : Cells) : Prop :=
  ∀ m, m < ps.length → ∃ (x : Term) (p j : Nat) (ls : List String) (cs : Cells) (k0 k1 : Nat)
      (u w : Term),
    nth? ps m = some (some x) ∧ RecRef x p j ∧ nth? μ p = some (.record ls cs) ∧
    idx? (viewLabels ls j) ".f0" = some k0 ∧ nth? cs (k0 + j) = some (some u) ∧
    idx? (viewLabels ls j) ".f1" = some k1 ∧ nth? cs (k1 + j) = some (some w)

theorem Pairs.ext {μ μ' : Store} {ps : Cells} (h : Pairs μ ps) (he : Ext μ μ') : Pairs μ' ps := by
  intro m hm
  obtain ⟨x, p, j, ls, cs, k0, k1, u, w, h1, hr, h2, h3⟩ := h m hm
  exact ⟨x, p, j, ls, cs, k0, k1, u, w, h1, hr, he.nth h2, h3⟩

theorem Pairs.setCell {μ : Store} {ps cs : Cells} {l k : Nat} {c : Option Term}
    (h : Pairs μ ps) (hl : nth? μ l = some (.array cs)) : Pairs (setCell μ l k c) ps := by
  intro m hm
  obtain ⟨x, p, j, ls, cs', k0, k1, u, w, h1, hr, h2, h3⟩ := h m hm
  have hp : p ≠ l := ne_of_obj h2 hl (fun e => by cases e)
  exact ⟨x, p, j, ls, cs', k0, k1, u, w, h1, hr, by rw [nth?_setCell_ne hp]; exact h2, h3⟩

/-- All the cells are written. -/
def Written (cs : Cells) : Prop := ∀ m, m < cs.length → ∃ v, nth? cs m = some (some v)

/-- The cells below `j` are written, and nothing has been written to the rest. -/
def FilledTo (j : Nat) (cs : Cells) : Prop :=
  (∀ m, m < j → ∃ v, nth? cs m = some (some v)) ∧
  (∀ m, j ≤ m → m < cs.length → nth? cs m = some none)

theorem FilledTo.new (n : Nat) : FilledTo 0 (List.replicate n none) :=
  ⟨fun m hm => absurd hm (Nat.not_lt_zero m),
   fun m _ hm => nth?_replicate_blank _ m (by rw [List.length_replicate] at hm; exact hm)⟩

theorem FilledTo.set {j : Nat} {cs : Cells} (h : FilledTo j cs) (hj : j < cs.length) (v : Term) :
    FilledTo (j + 1) (setNth cs j (some v)) := by
  refine ⟨fun m hm => ?_, fun m hm hlen => ?_⟩
  · by_cases hmj : m = j
    · subst hmj; exact ⟨v, nth?_setNth_eq cs m _ hj⟩
    · rw [nth?_setNth_ne cs j m _ hmj]; exact h.1 m (by omega)
  · rw [length_setNth] at hlen
    rw [nth?_setNth_ne cs j m _ (by omega)]
    exact h.2 m (by omega) hlen

theorem FilledTo.written {cs : Cells} (h : FilledTo cs.length cs) : Written cs :=
  fun m hm => h.1 m hm

/-- The length an array is read to have is no more than it has. -/
theorem int64_ofNat_le (L : Nat) (h : 0 ≤ (Int64.ofNat L).toInt) :
    (Int64.ofNat L).toInt.toNat ≤ L := by
  rw [Int64.toInt_ofNat'] at h ⊢
  have hs : Int64.size = 18446744073709551616 := rfl
  rw [hs] at h ⊢
  simp only [Int.bmod] at h ⊢
  split at h
  · next hc => rw [if_pos hc]; omega
  · next hc => rw [if_neg hc]; omega

theorem unzipFn_callv {μ : Store} {v : Term} (hv : Value v) [Closed v] :
    Step μ (.app unzipFn v) μ
  (.let_ (.alen (.proj v ".f0"))
    (.let_ (.anew (.var 0))
      (.let_ (.anew (.var 1))
        (.let_ (.app unzipStep
            (.argCons ".f0" (.proj v ".f0")
              (.argCons ".f1" (.var 1)
                (.argCons ".f2" (.var 0)
                  (.argCons ".f3" (.lit (.long 0))
                    (.argCons ".f4" (.var 2)
                      .recNil))))))
          (.recCons ".f0" (.var 2) (.recCons ".f1" (.var 1) .recNil)))))) := by
  have h : Step μ (.app unzipFn v) μ _ := Step.betaFix hv
  simp only [unfolds] at h
  exact h

set_option maxHeartbeats 2000000 in
/--
`unzipStep(ps, xs, ys, j, n)` runs to the end with every cell of `xs` and of
`ys` written, when the cells below `j` are written already and nothing has
been written to the rest. It leaves everything else in the store written.
-/
theorem unzipStep_fills {R : Term → Prop} {ps xs ys N : Nat} {pcs : Cells} (hpx : ps ≠ xs)
    (hpy : ps ≠ ys) (hxy : ys ≠ xs) (hN : N ≤ pcs.length) (hlt : N < 2 ^ 63) :
    ∀ (k j : Nat) (μ : Store) (a : Nat) (c1 c2 : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
        [some (.loc ps), some (.loc xs), some (.loc ys), some (.lit (.long (Int64.ofNat j))),
          some (.lit (.long (Int64.ofNat N)))]) →
      nth? μ ps = some (.array pcs) → Pairs μ pcs →
      nth? μ xs = some (.array c1) → nth? μ ys = some (.array c2) →
      c1.length = N → c2.length = N → j + k = N →
      FilledTo j c1 → FilledTo j c2 →
      Reaches μ (.app unzipStep (.loc a)) (fun μ' e' => e' = .lit .unit ∧
        ∃ c1' c2', nth? μ' xs = some (.array c1') ∧ nth? μ' ys = some (.array c2') ∧
          c1'.length = N ∧ c2'.length = N ∧ Written c1' ∧ Written c2' ∧
          (∀ M, SoundM R M μ → SoundM R M μ'))
  | 0, j, μ, a, c1, c2, ha, hps, hP, hx, hy, hl1, hl2, hjk, hf1, hf2 => by
    have hj : j = N := by omega
    subst hj
    apply Reaches.step unzipStep_call
    adv
    exact Reaches.done ⟨rfl, c1, c2, hx, hy, hl1, hl2, (hl1 ▸ hf1).written, (hl2 ▸ hf2).written,
      fun _ h => h⟩
  | k + 1, j, μ, a, c1, c2, ha, hps, hP, hx, hy, hl1, hl2, hjk, hf1, hf2 => by
    have hjlt : j < N := by omega
    have hj63 : j < 2 ^ 63 := by omega
    obtain ⟨hj0, hjn⟩ := int64_ofNat_toInt hj63
    have hne : ¬ Int64.ofNat j = Int64.ofNat N := by
      intro h
      have := int64_ofNat_inj hj63 hlt h
      omega
    obtain ⟨x, p, jj, ls, cs, k0, k1, u, w, hcell, hrr, hp, hi0, hc0, hi1, hc1⟩ :=
      hP j (by omega)
    have hd1 : nth? c1 j = some none := hf1.2 j (Nat.le_refl _) (by omega)
    have hd2 : nth? c2 j = some none := hf2.2 j (Nat.le_refl _) (by omega)
    rw [← hjn] at hcell hd1 hd2
    have hax : a ≠ xs := ne_of_obj ha hx (fun e => by cases e)
    have hay : a ≠ ys := ne_of_obj ha hy (fun e => by cases e)
    have hpx' : p ≠ xs := ne_of_obj hp hx (fun e => by cases e)
    have hpy' : p ≠ ys := ne_of_obj hp hy (fun e => by cases e)
    have hyx : xs ≠ ys := hxy.symm
    apply Reaches.step unzipStep_call
    adv
    -- `xs[j] <- ps[j].0`
    apply Reaches.typed; intro S1 hok1
    obtain ⟨hu, A, huA⟩ := hok1.recCell hp hc0
    obtain ⟨μ1, u', hcopy1, hext1⟩ := copy_blank hok1 hu huA
    apply Reaches.step (.let_ (.write hu hx hj0 hd1 hcopy1))
    have hy1 : nth? (setCell μ1 xs (Int64.ofNat j).toInt.toNat (some u')) ys =
        some (.array c2) := by sto
    have hp1 : nth? (setCell μ1 xs (Int64.ofNat j).toInt.toNat (some u')) p =
        some (.record ls cs) := by sto
    adv
    -- `ys[j] <- ps[j].1`
    apply Reaches.typed; intro S2 hok2
    obtain ⟨hw, B, hwB⟩ := hok2.recCell hp1 hc1
    obtain ⟨μ2, w', hcopy2, hext2⟩ := copy_blank hok2 hw hwB
    apply Reaches.step (.let_ (.write hw hy1 hj0 hd2 hcopy2))
    adv
    advcall
    adv
    have hP2 : Pairs (setCell μ2 ys (Int64.ofNat j).toInt.toNat (some w')) pcs :=
      (((hP.ext hext1).setCell (hext1.nth hx)).ext hext2).setCell (hext2.nth hy1)
    apply Reaches.imp
    · refine unzipStep_fills (R := R) hpx hpy hxy hN hlt k (j + 1) _ _
        (setNth c1 (Int64.ofNat j).toInt.toNat (some u'))
        (setNth c2 (Int64.ofNat j).toInt.toNat (some w')) ?_ ?_ ?_ ?_ ?_ ?_ ?_ ?_ ?_ ?_
      · rw [int64_ofNat_succ]; sto
      · sto
      · exact hP2.ext (by grows)
      · sto
      · sto
      · rw [length_setNth]; exact hl1
      · rw [length_setNth]; exact hl2
      · omega
      · rw [hjn]; exact hf1.set (by omega) u'
      · rw [hjn]; exact hf2.set (by omega) w'
    · intro μ' e' hq
      obtain ⟨rfl, c1', c2', hx', hy', hl1', hl2', hw1, hw2, hs⟩ := hq
      refine ⟨rfl, c1', c2', hx', hy', hl1', hl2', hw1, hw2, fun M h => hs M ?_⟩
      have hcs : cellsOk R cs := h.ok_rec hp (fun _ e => by cases e)
      have huok : u.Ok R := cellsOk_nth _ _ _ hcs hc0
      have hwok : w.Ok R := cellsOk_nth _ _ _ hcs hc1
      obtain ⟨h1, hc1'⟩ := hcopy1.ok (R := R) (T := M) h ⟨huok, trivial⟩
      have hu'ok : u'.Ok R := hc1'.1
      obtain ⟨h2, hc2'⟩ := hcopy2.ok (R := R) (T := M) (by snd) ⟨hwok, trivial⟩
      have hw'ok : w'.Ok R := hc2'.1
      snd

set_option maxHeartbeats 1000000 in
/--
`unzip(ps)`, where it is well typed and `ps` is an array of pairs, runs to a
pair of new arrays with every cell of both written, leaving everything else
in the store written. The arrays are as long as `ps` is read to be, which is
its length unless that is 2^63 or more. The argument is any value that is the
record of `ps`.
-/
theorem unzip_fills {R : Term → Prop} {μ : Store} {v : Term} {b j k0 ps : Nat}
    {ls : List String} {cs0 pcs : Cells} (hv : Value v) [Closed v]
    (hr : RecRef v b j) (hb : nth? μ b = some (.record ls cs0))
    (hi0 : idx? (viewLabels ls j) ".f0" = some k0)
    (hc0 : nth? cs0 (k0 + j) = some (some (.loc ps)))
    (hps : nth? μ ps = some (.array pcs)) (hP : Pairs μ pcs)
    (hn : 0 ≤ (Int64.ofNat pcs.length).toInt) :
    Reaches μ (.app unzipFn v) (fun μ' e' => ∃ q xs ys c1 c2, e' = .loc q ∧
      nth? μ' q = some (.record [".f0", ".f1"] [some (.loc xs), some (.loc ys)]) ∧
      nth? μ' xs = some (.array c1) ∧ nth? μ' ys = some (.array c2) ∧
      c1.length = (Int64.ofNat pcs.length).toInt.toNat ∧
      c2.length = (Int64.ofNat pcs.length).toInt.toNat ∧ Written c1 ∧ Written c2 ∧
      (∀ M, SoundM R M μ → SoundM R M μ')) := by
  have hNle := int64_ofNat_le pcs.length hn
  have hN63 : (Int64.ofNat pcs.length).toInt.toNat < 2 ^ 63 := by
    have := Int64.toInt_lt (Int64.ofNat pcs.length); omega
  have hlen := nth?_lt _ _ _ hps
  apply Reaches.step (unzipFn_callv hv)
  adv
  apply Reaches.let_
  · refine unzipStep_fills (R := R) (ps := ps) (pcs := pcs) (xs := μ.length)
      (ys := (μ ++ [Obj.array (List.replicate (Int64.ofNat pcs.length).toInt.toNat none)]).length)
      ?_ ?_ ?_ hNle hN63 (Int64.ofNat pcs.length).toInt.toNat 0 _ _
      (List.replicate (Int64.ofNat pcs.length).toInt.toNat none)
      (List.replicate (Int64.ofNat pcs.length).toInt.toNat none) ?_ ?_ ?_ ?_ ?_ ?_ ?_ ?_ ?_ ?_
    · exact Nat.ne_of_lt hlen
    · rw [List.length_append]; simp; omega
    · simp
    · rw [int64_eq_ofNat _ hn]; sto
    · sto
    · exact hP.ext (by grows)
    · sto
    · sto
    · rw [List.length_replicate]
    · rw [List.length_replicate]
    · simp
    · exact FilledTo.new _
    · exact FilledTo.new _
  · intro μ' e' hq
    obtain ⟨rfl, c1, c2, hx, hy, hl1, hl2, hw1, hw2, hs⟩ := hq
    adv
    refine Reaches.done ⟨_, _, _, c1, c2, rfl, by sto, by sto, by sto, hl1, hl2, hw1, hw2,
      fun M hμ => ?_⟩
    have h1 : SoundM R M μ' :=
      ((hs (Marked (Marked M μ.length)
        (μ ++ [Obj.array (List.replicate (Int64.ofNat pcs.length).toInt.toNat none)]).length)
        (by snd)).done hy hw2).done hx hw1
    snd

/-- `unzip(ps)` for `ps` read to have a negative length stops. -/
theorem unzip_negative {μ : Store} {v : Term} {b j k0 ps : Nat}
    {ls : List String} {cs0 pcs : Cells} (hv : Value v) [Closed v]
    (hr : RecRef v b j) (hb : nth? μ b = some (.record ls cs0))
    (hi0 : idx? (viewLabels ls j) ".f0" = some k0)
    (hc0 : nth? cs0 (k0 + j) = some (some (.loc ps)))
    (hps : nth? μ ps = some (.array pcs))
    (hn : (Int64.ofNat pcs.length).toInt < 0) :
    Reaches μ (.app unzipFn v) (fun μ' e' => Fault .error μ' e') := by
  apply Reaches.step (unzipFn_callv hv)
  adv
  exact Reaches.done (.let_ (.newNegative hn))

theorem unzip_never_fails {S : Ctx} {T : Ty} {μ μ' : Store} {b ps : Nat} {pcs : Cells} {e : Term}
    {q : FaultKind} (hok : StoreOk S μ) (ht : HasType S [] (.app unzipFn (.loc b)) T)
    (hb : nth? μ b = some (.record [".f0"] [some (.loc ps)]))
    (hps : nth? μ ps = some (.array pcs)) (hP : Pairs μ pcs) (hlt : pcs.length < 2 ^ 63)
    (h : Steps μ (.app unzipFn (.loc b)) μ' e) : ¬ Fault q μ' e := by
  haveI : Closed (.loc b) := ⟨fun _ => rfl, fun _ => rfl⟩
  obtain ⟨_, _, hrun, _, _, _, _, _, rfl, _⟩ :=
    unzip_fills (R := fun _ => False) .loc .loc hb (k0 := 0) rfl rfl hps hP
      (int64_ofNat_toInt hlt).1 S T hok ht
  exact hrun.never_fails .loc h

/-!
## `selectRange`

    selectRStep xs r k i e = if (i == e) then () else
      do { r[k] <- xs[i]; selectRStep(xs, r, k+1, i+1, e); }
    selectRange xs lo hi = do { nhi = min(length(xs), hi); nlo = min(max(0L, lo), nhi);
      r = newArray(max(nhi - nlo, 0L));
      if (length(r) > 0L) then selectRStep(xs, r, 0L, nlo, nhi) else (); return r }
-/

def minL : Term :=
  .fixfn (.ite (.op2 (.cmp .lt .long) (.proj (.var 0) ".f0") (.proj (.var 0) ".f1"))
    (.proj (.var 0) ".f0")
    (.proj (.var 0) ".f1"))

@[unfolds] theorem minL_subst (σ : Nat → Term) : minL.subst σ = minL := rfl

@[unfolds] theorem minL_rename (ξ : Nat → Nat) : minL.rename ξ = minL := rfl

theorem minL_call {μ : Store} {a : Nat} : Step μ (.app minL (.loc a)) μ
  (.ite (.op2 (.cmp .lt .long) (.proj (.loc a) ".f0") (.proj (.loc a) ".f1"))
    (.proj (.loc a) ".f0")
    (.proj (.loc a) ".f1")) :=
  Step.betaFix .loc

def maxL : Term :=
  .fixfn (.ite (.op2 (.cmp .lt .long) (.proj (.var 0) ".f0") (.proj (.var 0) ".f1"))
    (.proj (.var 0) ".f1")
    (.proj (.var 0) ".f0"))

@[unfolds] theorem maxL_subst (σ : Nat → Term) : maxL.subst σ = maxL := rfl

@[unfolds] theorem maxL_rename (ξ : Nat → Nat) : maxL.rename ξ = maxL := rfl

theorem maxL_call {μ : Store} {a : Nat} : Step μ (.app maxL (.loc a)) μ
  (.ite (.op2 (.cmp .lt .long) (.proj (.loc a) ".f0") (.proj (.loc a) ".f1"))
    (.proj (.loc a) ".f1")
    (.proj (.loc a) ".f0")) :=
  Step.betaFix .loc

def selectRStep : Term :=
  .fixfn (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f3") (.proj (.var 0) ".f4"))
    (.lit .unit)
    (.let_ (.aset .checked (.proj (.var 0) ".f1") (.proj (.var 0) ".f2") (.aidx .checked (.proj (.var 0) ".f0") (.proj (.var 0) ".f3")))
      (.let_ (.app (.var 2)
          (.argCons ".f0" (.proj (.var 1) ".f0")
            (.argCons ".f1" (.proj (.var 1) ".f1")
              (.argCons ".f2" (.app addLI
                  (.argCons ".f0" (.proj (.var 1) ".f2")
                    (.argCons ".f1" (.lit (.int 1))
                      .recNil)))
                (.argCons ".f3" (.app addLI
                    (.argCons ".f0" (.proj (.var 1) ".f3")
                      (.argCons ".f1" (.lit (.int 1))
                        .recNil)))
                  (.argCons ".f4" (.proj (.var 1) ".f4")
                    .recNil))))))
        (.lit .unit))))

@[unfolds] theorem selectRStep_subst (σ : Nat → Term) : selectRStep.subst σ = selectRStep := rfl

@[unfolds] theorem selectRStep_rename (ξ : Nat → Nat) : selectRStep.rename ξ = selectRStep := rfl

theorem selectRStep_call {μ : Store} {a : Nat} : Step μ (.app selectRStep (.loc a)) μ
  (.ite (.op2 (.cmp .eq .long) (.proj (.loc a) ".f3") (.proj (.loc a) ".f4"))
    (.lit .unit)
    (.let_ (.aset .checked (.proj (.loc a) ".f1") (.proj (.loc a) ".f2") (.aidx .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f3")))
      (.let_ (.app selectRStep
          (.argCons ".f0" (.proj (.loc a) ".f0")
            (.argCons ".f1" (.proj (.loc a) ".f1")
              (.argCons ".f2" (.app addLI
                  (.argCons ".f0" (.proj (.loc a) ".f2")
                    (.argCons ".f1" (.lit (.int 1))
                      .recNil)))
                (.argCons ".f3" (.app addLI
                    (.argCons ".f0" (.proj (.loc a) ".f3")
                      (.argCons ".f1" (.lit (.int 1))
                        .recNil)))
                  (.argCons ".f4" (.proj (.loc a) ".f4")
                    .recNil))))))
        (.lit .unit)))) :=
  Step.betaFix .loc

def selectRangeFn : Term :=
  .fixfn (.let_ (.app minL
      (.argCons ".f0" (.alen (.proj (.var 0) ".f0"))
        (.argCons ".f1" (.proj (.var 0) ".f2")
          .recNil)))
    (.let_ (.app minL
        (.argCons ".f0" (.app maxL
            (.argCons ".f0" (.lit (.long 0))
              (.argCons ".f1" (.proj (.var 1) ".f1")
                .recNil)))
          (.argCons ".f1" (.var 0)
            .recNil)))
      (.let_ (.anew (.app maxL
            (.argCons ".f0" (.op2 (.arith .sub .long) (.var 1) (.var 0))
              (.argCons ".f1" (.lit (.long 0))
                .recNil))))
        (.let_ (.ite (.op2 (.cmp .gt .long) (.alen (.var 0)) (.lit (.long 0)))
            (.app selectRStep
              (.argCons ".f0" (.proj (.var 3) ".f0")
                (.argCons ".f1" (.var 0)
                  (.argCons ".f2" (.lit (.long 0))
                    (.argCons ".f3" (.var 1)
                      (.argCons ".f4" (.var 2)
                        .recNil))))))
            (.lit .unit))
          (.var 1)))))

@[unfolds] theorem selectRangeFn_subst (σ : Nat → Term) : selectRangeFn.subst σ = selectRangeFn := rfl

@[unfolds] theorem selectRangeFn_rename (ξ : Nat → Nat) : selectRangeFn.rename ξ = selectRangeFn := rfl

theorem selectRangeFn_call {μ : Store} {a : Nat} : Step μ (.app selectRangeFn (.loc a)) μ
  (.let_ (.app minL
      (.argCons ".f0" (.alen (.proj (.loc a) ".f0"))
        (.argCons ".f1" (.proj (.loc a) ".f2")
          .recNil)))
    (.let_ (.app minL
        (.argCons ".f0" (.app maxL
            (.argCons ".f0" (.lit (.long 0))
              (.argCons ".f1" (.proj (.loc a) ".f1")
                .recNil)))
          (.argCons ".f1" (.var 0)
            .recNil)))
      (.let_ (.anew (.app maxL
            (.argCons ".f0" (.op2 (.arith .sub .long) (.var 1) (.var 0))
              (.argCons ".f1" (.lit (.long 0))
                .recNil))))
        (.let_ (.ite (.op2 (.cmp .gt .long) (.alen (.var 0)) (.lit (.long 0)))
            (.app selectRStep
              (.argCons ".f0" (.proj (.loc a) ".f0")
                (.argCons ".f1" (.var 0)
                  (.argCons ".f2" (.lit (.long 0))
                    (.argCons ".f3" (.var 1)
                      (.argCons ".f4" (.var 2)
                        .recNil))))))
            (.lit .unit))
          (.var 1))))) :=
  Step.betaFix .loc

def lmin (x y : Int64) : Int64 := if x < y then x else y
def lmax (x y : Int64) : Int64 := if x < y then y else x

theorem minL_run {μ : Store} {r : Nat} {x y : Int64}
    (h : nth? μ r = some (.record [".f0", ".f1"] [some (.lit (.long x)), some (.lit (.long y))])) :
    Steps μ (.app minL (.loc r)) μ (.lit (.long (lmin x y))) := by
  apply Steps.step minL_call
  unfold lmin
  by_cases hlt : x < y
  · rw [if_pos hlt]; stps; exact .refl
  · rw [if_neg hlt]; stps; exact .refl

theorem maxL_run {μ : Store} {r : Nat} {x y : Int64}
    (h : nth? μ r = some (.record [".f0", ".f1"] [some (.lit (.long x)), some (.lit (.long y))])) :
    Steps μ (.app maxL (.loc r)) μ (.lit (.long (lmax x y))) := by
  apply Steps.step maxL_call
  unfold lmax
  by_cases hlt : x < y
  · rw [if_pos hlt]; stps; exact .refl
  · rw [if_neg hlt]; stps; exact .refl

set_option maxHeartbeats 1000000 in
/--
`selectRStep(src, dst, d, s, e)` runs to the end with every cell of `dst`
written, when it has as many cells from `d` as `src` has from `s` to `e`, the
ones below `d` are written and nothing has been written to the rest.
-/
theorem selectRStep_fills {R : Term → Prop} {src dst en : Nat} {scs : Cells} (hsd : src ≠ dst)
    (hen : en ≤ scs.length) (hlt : en < 2 ^ 63) (hsw : Written scs) :
    ∀ (k s d : Nat) (μ : Store) (a : Nat) (dcs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
        [some (.loc src), some (.loc dst), some (.lit (.long (Int64.ofNat d))),
          some (.lit (.long (Int64.ofNat s))), some (.lit (.long (Int64.ofNat en)))]) →
      nth? μ src = some (.array scs) → nth? μ dst = some (.array dcs) →
      s + k = en → d + k = dcs.length → dcs.length < 2 ^ 63 → FilledTo d dcs →
      Reaches μ (.app selectRStep (.loc a)) (fun μ' e' => e' = .lit .unit ∧
        ∃ dcs', nth? μ' dst = some (.array dcs') ∧ Written dcs' ∧
          (∀ M, SoundM R M μ → SoundM R M μ'))
  | 0, s, d, μ, a, dcs, ha, hsrc, hdst, hsk, hdk, hdl, hf => by
    have hs : s = en := by omega
    subst hs
    have hd : d = dcs.length := by omega
    subst hd
    apply Reaches.step selectRStep_call
    adv
    exact Reaches.done ⟨rfl, dcs, hdst, hf.written, fun _ h => h⟩
  | k + 1, s, d, μ, a, dcs, ha, hsrc, hdst, hsk, hdk, hdl, hf => by
    have hs63 : s < 2 ^ 63 := by omega
    have hd63 : d < 2 ^ 63 := by omega
    obtain ⟨hs0, hsn⟩ := int64_ofNat_toInt hs63
    obtain ⟨hd0, hdn⟩ := int64_ofNat_toInt hd63
    have hne : ¬ Int64.ofNat s = Int64.ofNat en := by
      intro h
      have := int64_ofNat_inj hs63 (by omega) h
      omega
    obtain ⟨v, hcell0⟩ := hsw s (by omega)
    have hcell := hcell0
    have hblank : nth? dcs d = some none := hf.2 d (Nat.le_refl _) (by omega)
    rw [← hsn] at hcell
    rw [← hdn] at hblank
    have had : a ≠ dst := ne_of_obj ha hdst (fun e => by cases e)
    apply Reaches.step selectRStep_call
    adv
    -- `dst[d] <- src[s]`
    apply Reaches.typed; intro S1 hok1
    obtain ⟨hv, A, hvA⟩ := hok1.arrCell hsrc hcell
    obtain ⟨μ1, v', hcopy, hext⟩ := copy_blank hok1 hv hvA
    apply Reaches.step (.let_ (.write hv hdst hd0 hblank hcopy))
    adv
    advcall
    adv
    advcall
    adv
    apply Reaches.let_
    · refine selectRStep_fills (R := R) hsd hen hlt hsw k (s + 1) (d + 1) _ _
        (setNth dcs (Int64.ofNat d).toInt.toNat (some v')) ?_ ?_ ?_ ?_ ?_ ?_ ?_
      · rw [int64_ofNat_succ, int64_ofNat_succ]; sto
      · sto
      · sto
      · omega
      · rw [length_setNth]; omega
      · rw [length_setNth]; exact hdl
      · rw [hdn]; exact hf.set (by omega) v'
    · intro μ' e' hq
      obtain ⟨rfl, dcs', hdst', hw', hs⟩ := hq
      adv
      refine Reaches.done ⟨rfl, dcs', hdst', hw', fun M h => hs M ?_⟩
      have hvok : v.Ok R := h.cell_ok hsrc hcell0
      obtain ⟨h1, hc'⟩ := hcopy.ok (R := R) (T := M) h ⟨hvok, trivial⟩
      have hv'ok : v'.Ok R := hc'.1
      snd

/-- What `selectRange` makes of its bounds. -/
theorem selectRange_bounds (L iv ev : Int64) :
    0 ≤ (lmax (lmin L ev - lmin (lmax 0 iv) (lmin L ev)) 0).toInt ∧
    (0 < (lmax (lmin L ev - lmin (lmax 0 iv) (lmin L ev)) 0).toInt →
      0 ≤ (lmin (lmax 0 iv) (lmin L ev)).toInt ∧
      (lmin (lmax 0 iv) (lmin L ev)).toInt +
          (lmax (lmin L ev - lmin (lmax 0 iv) (lmin L ev)) 0).toInt = (lmin L ev).toInt ∧
      (lmin L ev).toInt ≤ L.toInt) := by
  have hn : (lmin L ev).toInt ≤ L.toInt := by
    unfold lmin; split
    · omega
    · rename_i h; rw [Int64.lt_iff_toInt_lt] at h; omega
  have hm : 0 ≤ (lmax 0 iv).toInt := by
    unfold lmax; split
    · rename_i h; rw [Int64.lt_iff_toInt_lt, Int64.toInt_zero] at h; omega
    · rw [Int64.toInt_zero]; omega
  generalize lmin L ev = n at *
  generalize lmax 0 iv = m at *
  by_cases hlt : m < n
  · have hi : lmin m n = m := by unfold lmin; rw [if_pos hlt]
    rw [hi]
    rw [Int64.lt_iff_toInt_lt] at hlt
    have hsub := Int64.toInt_sub_of_le n m
      (by rw [Int64.le_iff_toInt_le, Int64.toInt_zero]; exact hm)
      (by rw [Int64.le_iff_toInt_le]; omega)
    have hd : lmax (n - m) 0 = n - m := by
      unfold lmax; rw [if_neg]
      rw [Int64.lt_iff_toInt_lt, Int64.toInt_zero]; omega
    rw [hd]
    omega
  · have hi : lmin m n = n := by unfold lmin; rw [if_neg hlt]
    rw [hi, Int64.sub_self]
    have hd : lmax (0 : Int64) 0 = 0 := by unfold lmax; split <;> rfl
    rw [hd, Int64.toInt_zero]
    omega

/-- The call of `selectRange`, of any value. -/
theorem selectRangeFn_callv {μ : Store} {v : Term} (hv : Value v) [Closed v] :
    Step μ (.app selectRangeFn v) μ
  (.let_ (.app minL
      (.argCons ".f0" (.alen (.proj v ".f0"))
        (.argCons ".f1" (.proj v ".f2")
          .recNil)))
    (.let_ (.app minL
        (.argCons ".f0" (.app maxL
            (.argCons ".f0" (.lit (.long 0))
              (.argCons ".f1" (.proj v ".f1")
                .recNil)))
          (.argCons ".f1" (.var 0)
            .recNil)))
      (.let_ (.anew (.app maxL
            (.argCons ".f0" (.op2 (.arith .sub .long) (.var 1) (.var 0))
              (.argCons ".f1" (.lit (.long 0))
                .recNil))))
        (.let_ (.ite (.op2 (.cmp .gt .long) (.alen (.var 0)) (.lit (.long 0)))
            (.app selectRStep
              (.argCons ".f0" (.proj v ".f0")
                (.argCons ".f1" (.var 0)
                  (.argCons ".f2" (.lit (.long 0))
                    (.argCons ".f3" (.var 1)
                      (.argCons ".f4" (.var 2)
                        .recNil))))))
            (.lit .unit))
          (.var 1))))) := by
  have h : Step μ (.app selectRangeFn v) μ _ := Step.betaFix hv
  simp only [unfolds] at h
  exact h

set_option maxHeartbeats 2000000 in
/--
`selectRange(xs, i, e)`, where it is well typed, for `xs` an array with every
cell written and any `i` and `e`, runs to a new array with every cell written,
and leaves everything else in the store written. The argument is any value
that is the record of the three.
-/
theorem selectRange_fills {R : Term → Prop} {μ : Store} {v : Term} {b j k0 k1 k2 xs : Nat}
    {ls : List String} {cs0 scs : Cells} {iv ev : Int64} (hv : Value v) [Closed v]
    (hr0 : RecRef v b j) (hb : nth? μ b = some (.record ls cs0))
    (hi0 : idx? (viewLabels ls j) ".f0" = some k0)
    (hc0 : nth? cs0 (k0 + j) = some (some (.loc xs)))
    (hi1 : idx? (viewLabels ls j) ".f1" = some k1)
    (hc1 : nth? cs0 (k1 + j) = some (some (.lit (.long iv))))
    (hi2 : idx? (viewLabels ls j) ".f2" = some k2)
    (hc2 : nth? cs0 (k2 + j) = some (some (.lit (.long ev))))
    (hxs : nth? μ xs = some (.array scs)) (hsw : Written scs) :
    Reaches μ (.app selectRangeFn v) (fun μ' e' => ∃ r cs, e' = .loc r ∧
      nth? μ' r = some (.array cs) ∧ Written cs ∧ (∀ M, SoundM R M μ → SoundM R M μ')) := by
  obtain ⟨hd0, hpos⟩ := selectRange_bounds (Int64.ofNat scs.length) iv ev
  have hpre : ∃ μ1 r, Steps μ (.app selectRangeFn v) μ1
        (.let_ (.ite (.op2 (.cmp .gt .long)
              (.lit (.long (Int64.ofNat (List.replicate (lmax ((lmin (Int64.ofNat scs.length) ev) - (lmin (lmax 0 iv) (lmin (Int64.ofNat scs.length) ev))) 0).toInt.toNat (none : Option Term)).length)))
              (.lit (.long 0)))
            (.app selectRStep
              (.argCons ".f0" (.proj v ".f0") (.argCons ".f1" (.loc r)
                (.argCons ".f2" (.lit (.long 0)) (.argCons ".f3" (.lit (.long (lmin (lmax 0 iv) (lmin (Int64.ofNat scs.length) ev))))
                  (.argCons ".f4" (.lit (.long (lmin (Int64.ofNat scs.length) ev))) .recNil))))))
            (.lit .unit))
          (.loc r)) ∧
      nth? μ1 r = some (.array (List.replicate (lmax ((lmin (Int64.ofNat scs.length) ev) - (lmin (lmax 0 iv) (lmin (Int64.ofNat scs.length) ev))) 0).toInt.toNat none)) ∧ Ext μ μ1 ∧
      μ.length ≤ r ∧ (∀ M, SoundM R M μ → SoundM R (Marked M r) μ1) := by
    refine ⟨?s, ?r, ?run, ?h1, ?h2, ?h3, ?h4⟩
    case run =>
      apply Steps.step (selectRangeFn_callv hv)
      stps
      run minL_run
      stps
      run maxL_run
      stps
      run minL_run
      stps
      run maxL_run
      stps
      exact .refl
    case h1 => sto
    case h2 => grows
    case h3 => simp only [List.length_append]; omega
    case h4 => intro M hμ; snd
  generalize lmin (Int64.ofNat scs.length) ev = N at *
  generalize lmin (lmax 0 iv) N = I at *
  generalize lmax (N - I) 0 = D at *
  obtain ⟨μ1, r, hsteps, hr, hext, hrge, hsnd1⟩ := hpre
  have hDeq := int64_eq_ofNat D hd0
  have hb1 := hext.nth hb
  have hxs1 := hext.nth hxs
  have hxlt := nth?_lt _ _ _ hxs
  rw [List.length_replicate, hDeq] at hsteps
  by_cases hz : 0 < D.toInt
  · obtain ⟨hi0, hsum, hnL⟩ := hpos hz
    have hgt : (0 : Int64) < D := by
      rw [Int64.lt_iff_toInt_lt, Int64.toInt_zero]; exact hz
    have hrun : ∃ μ2 a, Steps μ1
          (.let_ (.ite (.op2 (.cmp .gt .long) (.lit (.long D)) (.lit (.long 0)))
            (.app selectRStep
              (.argCons ".f0" (.proj v ".f0") (.argCons ".f1" (.loc r)
                (.argCons ".f2" (.lit (.long 0)) (.argCons ".f3" (.lit (.long I))
                  (.argCons ".f4" (.lit (.long N)) .recNil))))))
            (.lit .unit))
          (.loc r)) μ2 (.let_ (.app selectRStep (.loc a)) (.loc r)) ∧
        nth? μ2 a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
          [some (.loc xs), some (.loc r), some (.lit (.long 0)), some (.lit (.long I)),
            some (.lit (.long N))]) ∧ Ext μ1 μ2 ∧ (∀ M, SoundM R M μ1 → SoundM R M μ2) := by
      refine ⟨?store2, ?args2, ?run2, ?g1, ?g2, ?g3⟩
      case run2 =>
        stps
        exact .refl
      case g1 => sto
      case g2 => grows
      case g3 => intro M h; snd
    obtain ⟨μ2, a, hsteps2, ha, hext2, hsnd2⟩ := hrun
    have hn0 : 0 ≤ N.toInt := by omega
    have ha' : nth? μ2 a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
        [some (.loc xs), some (.loc r), some (.lit (.long (Int64.ofNat 0))),
          some (.lit (.long (Int64.ofNat I.toInt.toNat))),
          some (.lit (.long (Int64.ofNat N.toInt.toNat)))]) := by
      rw [int64_eq_ofNat I hi0, int64_eq_ofNat N hn0]; exact ha
    have hD63 := Int64.toInt_lt D
    apply Reaches.steps hsteps
    apply Reaches.steps hsteps2
    have hL0 : 0 ≤ (Int64.ofNat scs.length).toInt := by omega
    have hLle := int64_ofNat_le scs.length hL0
    have hN63 := Int64.toInt_lt N
    apply Reaches.let_ (Q1 := fun μ' e' => e' = .lit .unit ∧
      ∃ dcs', nth? μ' r = some (.array dcs') ∧ Written dcs' ∧
        (∀ M, SoundM R M μ2 → SoundM R M μ'))
    · exact selectRStep_fills (R := R) (src := xs) (dst := r) (en := N.toInt.toNat) (scs := scs)
        (by omega) (by omega) (by omega) hsw D.toInt.toNat I.toInt.toNat 0 μ2 a _ ha' (hext2.nth hxs1)
        (hext2.nth hr) (by omega) (by rw [List.length_replicate]; omega)
        (by rw [List.length_replicate]; omega) (FilledTo.new _)
    · intro μ' e' hq
      obtain ⟨rfl, cs, hr3, hw, hs3⟩ := hq
      exact Reaches.step (.letV .lit) (Reaches.done ⟨r, cs, rfl, hr3, hw,
        fun M hμ => (hs3 _ (hsnd2 _ (hsnd1 M hμ))).done hr3 hw⟩)
  · have hngt : ¬ (0 : Int64) < D := by
      rw [Int64.lt_iff_toInt_lt, Int64.toInt_zero]; exact hz
    apply Reaches.steps hsteps
    have hwr : Written (List.replicate D.toInt.toNat (none : Option Term)) := by
      intro m hm
      rw [List.length_replicate] at hm
      omega
    refine Reaches.steps (μ1 := μ1) (e1 := .loc r) ?_
      (Reaches.done ⟨r, _, rfl, hr, hwr, fun M hμ => (hsnd1 M hμ).done hr hwr⟩)
    stps
    exact .refl

theorem selectRange_never_fails {S : Ctx} {T : Ty} {μ μ' : Store} {b xs : Nat} {scs : Cells}
    {iv ev : Int64} {e : Term} {q : FaultKind} (hok : StoreOk S μ)
    (ht : HasType S [] (.app selectRangeFn (.loc b)) T)
    (hb : nth? μ b = some (.record [".f0", ".f1", ".f2"]
      [some (.loc xs), some (.lit (.long iv)), some (.lit (.long ev))]))
    (hxs : nth? μ xs = some (.array scs)) (hsw : Written scs)
    (h : Steps μ (.app selectRangeFn (.loc b)) μ' e) : ¬ Fault q μ' e := by
  haveI : Closed (.loc b) := ⟨fun _ => rfl, fun _ => rfl⟩
  obtain ⟨_, _, hrun, _, _, rfl, _⟩ :=
    selectRange_fills (R := fun _ => False) .loc .loc hb (k0 := 0) (k1 := 1) (k2 := 2)
      rfl rfl rfl rfl rfl rfl hxs hsw S T hok ht
  exact hrun.never_fails .loc h

/-!
## `reverse`

    selectElementsInto xs lkup i e r j s = if (i == e) then r else
      do { r[j] <- lkup(xs, i); return selectElementsInto(xs, lkup, i+1, e, r, j+s, s) }
    reverse xs = let n = size(xs) in selectElementsInto(xs, element, 0L, n, newArray(n), n-1, -1)
-/

def selectElementsInto : Term :=
  .fixfn (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f2") (.proj (.var 0) ".f3"))
    (.proj (.var 0) ".f4")
    (.let_ (.aset .checked (.proj (.var 0) ".f4") (.proj (.var 0) ".f5") (.app (.proj (.var 0) ".f1")
          (.argCons ".f0" (.proj (.var 0) ".f0")
            (.argCons ".f1" (.proj (.var 0) ".f2")
              .recNil))))
      (.app (.var 2)
        (.argCons ".f0" (.proj (.var 1) ".f0")
          (.argCons ".f1" (.proj (.var 1) ".f1")
            (.argCons ".f2" (.op2 (.arith .add .long) (.proj (.var 1) ".f2") (.lit (.long 1)))
              (.argCons ".f3" (.proj (.var 1) ".f3")
                (.argCons ".f4" (.proj (.var 1) ".f4")
                  (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.var 1) ".f5") (.proj (.var 1) ".f6"))
                    (.argCons ".f6" (.proj (.var 1) ".f6")
                      .recNil))))))))))

@[unfolds] theorem selectElementsInto_subst (σ : Nat → Term) : selectElementsInto.subst σ = selectElementsInto := rfl

@[unfolds] theorem selectElementsInto_rename (ξ : Nat → Nat) : selectElementsInto.rename ξ = selectElementsInto := rfl

theorem selectElementsInto_call {μ : Store} {a : Nat} : Step μ (.app selectElementsInto (.loc a)) μ
  (.ite (.op2 (.cmp .eq .long) (.proj (.loc a) ".f2") (.proj (.loc a) ".f3"))
    (.proj (.loc a) ".f4")
    (.let_ (.aset .checked (.proj (.loc a) ".f4") (.proj (.loc a) ".f5") (.app (.proj (.loc a) ".f1")
          (.argCons ".f0" (.proj (.loc a) ".f0")
            (.argCons ".f1" (.proj (.loc a) ".f2")
              .recNil))))
      (.app selectElementsInto
        (.argCons ".f0" (.proj (.loc a) ".f0")
          (.argCons ".f1" (.proj (.loc a) ".f1")
            (.argCons ".f2" (.op2 (.arith .add .long) (.proj (.loc a) ".f2") (.lit (.long 1)))
              (.argCons ".f3" (.proj (.loc a) ".f3")
                (.argCons ".f4" (.proj (.loc a) ".f4")
                  (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.loc a) ".f5") (.proj (.loc a) ".f6"))
                    (.argCons ".f6" (.proj (.loc a) ".f6")
                      .recNil)))))))))) :=
  Step.betaFix .loc

def elementFn : Term :=
  .fixfn (.aidx .checked (.proj (.var 0) ".f0") (.proj (.var 0) ".f1"))

@[unfolds] theorem elementFn_subst (σ : Nat → Term) : elementFn.subst σ = elementFn := rfl

@[unfolds] theorem elementFn_rename (ξ : Nat → Nat) : elementFn.rename ξ = elementFn := rfl

theorem elementFn_call {μ : Store} {a : Nat} : Step μ (.app elementFn (.loc a)) μ
  (.aidx .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f1")) :=
  Step.betaFix .loc

def reverseFn : Term :=
  .fixfn (.let_ (.alen (.proj (.var 0) ".f0"))
    (.app selectElementsInto
      (.argCons ".f0" (.proj (.var 1) ".f0")
        (.argCons ".f1" elementFn
          (.argCons ".f2" (.lit (.long 0))
            (.argCons ".f3" (.var 0)
              (.argCons ".f4" (.anew (.var 0))
                (.argCons ".f5" (.op2 (.arith .sub .long) (.var 0) (.lit (.long 1)))
                  (.argCons ".f6" (.op1 (.neg .long) (.lit (.long 1)))
                    .recNil)))))))))

@[unfolds] theorem reverseFn_subst (σ : Nat → Term) : reverseFn.subst σ = reverseFn := rfl

@[unfolds] theorem reverseFn_rename (ξ : Nat → Nat) : reverseFn.rename ξ = reverseFn := rfl

theorem reverseFn_call {μ : Store} {a : Nat} : Step μ (.app reverseFn (.loc a)) μ
  (.let_ (.alen (.proj (.loc a) ".f0"))
    (.app selectElementsInto
      (.argCons ".f0" (.proj (.loc a) ".f0")
        (.argCons ".f1" elementFn
          (.argCons ".f2" (.lit (.long 0))
            (.argCons ".f3" (.var 0)
              (.argCons ".f4" (.anew (.var 0))
                (.argCons ".f5" (.op2 (.arith .sub .long) (.var 0) (.lit (.long 1)))
                  (.argCons ".f6" (.op1 (.neg .long) (.lit (.long 1)))
                    .recNil))))))))) :=
  Step.betaFix .loc

/-- The call of `reverse`, of any value. -/
theorem reverseFn_callv {μ : Store} {v : Term} (hv : Value v) [Closed v] :
    Step μ (.app reverseFn v) μ
  (.let_ (.alen (.proj v ".f0"))
    (.app selectElementsInto
      (.argCons ".f0" (.proj v ".f0")
        (.argCons ".f1" elementFn
          (.argCons ".f2" (.lit (.long 0))
            (.argCons ".f3" (.var 0)
              (.argCons ".f4" (.anew (.var 0))
                (.argCons ".f5" (.op2 (.arith .sub .long) (.var 0) (.lit (.long 1)))
                  (.argCons ".f6" (.op1 (.neg .long) (.lit (.long 1)))
                    .recNil))))))))) := by
  have h : Step μ (.app reverseFn v) μ _ := Step.betaFix hv
  simp only [unfolds] at h
  exact h

theorem elementFn_ok {R : Term → Prop} : elementFn.Ok R := by simp [elementFn, Term.Ok]

set_option maxHeartbeats 2000000 in
/--
`selectElementsInto(xs, element, i, n, r, n-1-i, -1)` runs to `r` with every
cell written, when the cells from `n-i` are written already and nothing has
been written to the rest. `n` is no more than the length of `xs`. What else
is in the store stays written.
-/
theorem reverseInto_fills {R : Term → Prop} {xs r N : Nat} {scs : Cells} {nv : Int64}
    (hxr : xs ≠ r) (hN : N ≤ scs.length) (hlt : N < 2 ^ 63) (hnv : nv = Int64.ofNat N)
    (hsw : Written scs) :
    ∀ (k i : Nat) (μ : Store) (a : Nat) (jv : Int64) (cs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5", ".f6"]
        [some (.loc xs), some elementFn, some (.lit (.long (Int64.ofNat i))),
          some (.lit (.long nv)), some (.loc r), some (.lit (.long jv)),
          some (.lit (.long (-1)))]) →
      nth? μ xs = some (.array scs) → nth? μ r = some (.array cs) →
      cs.length = N → i + k = N → jv.toInt + 1 + i = N →
      (∀ m, m < cs.length → N ≤ m + i → ∃ v, nth? cs m = some (some v)) →
      (∀ m, m + i < N → nth? cs m = some none) →
      Reaches μ (.app selectElementsInto (.loc a)) (fun μ' e' => e' = .loc r ∧
        ∃ cs', nth? μ' r = some (.array cs') ∧ Written cs' ∧ (∀ M, SoundM R M μ → SoundM R M μ'))
  | 0, i, μ, a, jv, cs, ha, hsrc, hr, hlen, hik, hj, hw, _ => by
    subst hnv
    have hi : i = N := by omega
    subst hi
    apply Reaches.step selectElementsInto_call
    adv
    exact Reaches.done ⟨rfl, cs, hr, fun m hm => hw m hm (by omega), fun _ h => h⟩
  | k + 1, i, μ, a, jv, cs, ha, hsrc, hr, hlen, hik, hj, hw, hbl => by
    subst hnv
    have hi63 : i < 2 ^ 63 := by omega
    obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
    have hne : ¬ Int64.ofNat i = Int64.ofNat N := by
      intro h
      have := int64_ofNat_inj hi63 hlt h
      omega
    obtain ⟨v, hcell0⟩ := hsw i (by omega)
    have hcell := hcell0
    have hj0 : 0 ≤ jv.toInt := by omega
    have hblank : nth? cs jv.toInt.toNat = some none := hbl _ (by omega)
    rw [← hin] at hcell
    have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
    apply Reaches.step selectElementsInto_call
    adv
    advcall
    adv
    -- `r[j] <- xs[i]`
    apply Reaches.typed; intro S1 hok1
    obtain ⟨hv, A, hvA⟩ := hok1.arrCell (l := xs) (cs := scs) (by sto) hcell
    obtain ⟨μ1, v', hcopy, hext⟩ := copy_blank hok1 hv hvA
    refine Reaches.step (.let_ (.write hv (cs := cs) ?_ hj0 hblank hcopy)) ?_
    · sto
    adv
    refine Reaches.imp (reverseInto_fills (R := R) (nv := Int64.ofNat N) hxr hN hlt rfl hsw
      k (i + 1) _ _ (jv + -1) (setNth cs jv.toInt.toNat (some v')) ?_ ?_ ?_ ?_ ?_ ?_ ?_ ?_) ?_
    · rw [int64_ofNat_succ']; sto
    · sto
    · sto
    · rw [length_setNth]; exact hlen
    · omega
    · rw [int64_pred jv hj0]; omega
    · intro m hm hge
      rw [length_setNth] at hm
      by_cases hmj : m = jv.toInt.toNat
      · subst hmj; exact ⟨v', nth?_setNth_eq cs _ _ (by omega)⟩
      · rw [nth?_setNth_ne cs _ m _ hmj]; exact hw m hm (by omega)
    · intro m hm
      rw [nth?_setNth_ne cs _ m _ (by omega)]
      exact hbl m (by omega)
    · intro μ' e' hq
      obtain ⟨rfl, cs', hr', hw', hs⟩ := hq
      refine ⟨rfl, cs', hr', hw', fun M h => hs M ?_⟩
      have hvok : v.Ok R := h.cell_ok hsrc hcell0
      have hel : elementFn.Ok R := elementFn_ok
      obtain ⟨h1, hc'⟩ := hcopy.ok (R := R) (T := M) (by snd) ⟨hvok, trivial⟩
      have hv'ok : v'.Ok R := hc'.1
      snd

set_option maxHeartbeats 1000000 in
/--
`reverse(xs)`, where it is well typed, for `xs` an array with every cell
written, runs to a new array with every cell written, and leaves everything
else in the store written. The array is as long as `xs` is read to be, which
is its length unless that is 2^63 or more. The argument is any value that is
the record of `xs`.
-/
theorem reverse_fills {R : Term → Prop} {μ : Store} {v : Term} {b j k0 xs : Nat}
    {ls : List String} {cs0 scs : Cells} (hv : Value v) [Closed v]
    (hr : RecRef v b j) (hb : nth? μ b = some (.record ls cs0))
    (hi0 : idx? (viewLabels ls j) ".f0" = some k0)
    (hc0 : nth? cs0 (k0 + j) = some (some (.loc xs)))
    (hxs : nth? μ xs = some (.array scs)) (hsw : Written scs)
    (hn : 0 ≤ (Int64.ofNat scs.length).toInt) :
    Reaches μ (.app reverseFn v) (fun μ' e' => ∃ r cs, e' = .loc r ∧
      nth? μ' r = some (.array cs) ∧ Written cs ∧ (∀ M, SoundM R M μ → SoundM R M μ')) := by
  have hNle := int64_ofNat_le scs.length hn
  have hN63 : (Int64.ofNat scs.length).toInt.toNat < 2 ^ 63 := by
    have := Int64.toInt_lt (Int64.ofNat scs.length); omega
  have hxlt := nth?_lt _ _ _ hxs
  apply Reaches.step (reverseFn_callv hv)
  adv
  refine Reaches.steps .refl ?_
  have key := reverseInto_fills (R := R) (xs := xs) (r := μ.length) (nv := Int64.ofNat scs.length)
    (Nat.ne_of_lt hxlt) hNle hN63 (int64_eq_ofNat _ hn).symm hsw
    (Int64.ofNat scs.length).toInt.toNat 0
  rw [Int64.sub_eq_add_neg]
  intro S T hok ht
  obtain ⟨μ', e', hs, rfl, cs', hr', hw', hsnd⟩ := key _ _ _
    (List.replicate (Int64.ofNat scs.length).toInt.toNat none) (by sto) (by sto) (by sto)
    (by rw [List.length_replicate]) (by simp)
    (by rw [int64_pred _ hn]; omega)
    (fun m hm hge => by rw [List.length_replicate] at hm; omega)
    (fun m hm => nth?_replicate_blank _ m (by omega)) S T hok ht
  have hel : elementFn.Ok R := elementFn_ok
  exact ⟨μ', _, hs, _, cs', rfl, hr', hw',
    fun M hμ => (hsnd (Marked M μ.length) (by snd)).done hr' hw'⟩

/-- `reverse(xs)` for an array read to have a negative length stops. -/
theorem reverse_negative {μ : Store} {v : Term} {b j k0 xs : Nat}
    {ls : List String} {cs0 scs : Cells} (hv : Value v) [Closed v]
    (hr : RecRef v b j) (hb : nth? μ b = some (.record ls cs0))
    (hi0 : idx? (viewLabels ls j) ".f0" = some k0)
    (hc0 : nth? cs0 (k0 + j) = some (some (.loc xs)))
    (hxs : nth? μ xs = some (.array scs))
    (hn : (Int64.ofNat scs.length).toInt < 0) :
    Reaches μ (.app reverseFn v) (fun μ' e' => Fault .error μ' e') := by
  apply Reaches.step (reverseFn_callv hv)
  adv
  exact Reaches.done (.appR .fixfn (.argConsR .loc (.argConsR .fixfn (.argConsR .lit
    (.argConsR .lit (.argConsL (.newNegative hn)))))))

theorem reverse_never_fails {S : Ctx} {T : Ty} {μ μ' : Store} {b xs : Nat} {scs : Cells}
    {e : Term} {q : FaultKind} (hok : StoreOk S μ) (ht : HasType S [] (.app reverseFn (.loc b)) T)
    (hb : nth? μ b = some (.record [".f0"] [some (.loc xs)]))
    (hxs : nth? μ xs = some (.array scs)) (hsw : Written scs) (hlt : scs.length < 2 ^ 63)
    (h : Steps μ (.app reverseFn (.loc b)) μ' e) : ¬ Fault q μ' e := by
  haveI : Closed (.loc b) := ⟨fun _ => rfl, fun _ => rfl⟩
  obtain ⟨_, _, hrun, _, _, rfl, _⟩ :=
    reverse_fills (R := fun _ => False) .loc .loc hb (k0 := 0) rfl rfl hxs hsw
      (int64_ofNat_toInt hlt).1 S T hok ht
  exact hrun.never_fails .loc h

/-!
## `range`

    rangeInto lo r i = if (i == length(r)) then r else
      do { r[i] <- lo; return rangeInto(lo+1, r, i+1) }
    range lo hi = if (lo > hi) then [] else
      let n = convert(hi - lo) + 1 in if (n > 0L) then rangeInto(lo, newArray(n), 0L) else []

The loop stops at the array's length, so what `lo + 1` and `hi - lo` come to
does not matter to it. The term is the one for `long`.
-/

def rangeInto : Term :=
  .fixfn (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f2") (.alen (.proj (.var 0) ".f1")))
    (.proj (.var 0) ".f1")
    (.let_ (.aset .checked (.proj (.var 0) ".f1") (.proj (.var 0) ".f2") (.proj (.var 0) ".f0"))
      (.app (.var 2)
        (.argCons ".f0" (.app addLI
            (.argCons ".f0" (.proj (.var 1) ".f0")
              (.argCons ".f1" (.lit (.int 1))
                .recNil)))
          (.argCons ".f1" (.proj (.var 1) ".f1")
            (.argCons ".f2" (.app addLI
                (.argCons ".f0" (.proj (.var 1) ".f2")
                  (.argCons ".f1" (.lit (.int 1))
                    .recNil)))
              .recNil))))))

@[unfolds] theorem rangeInto_subst (σ : Nat → Term) : rangeInto.subst σ = rangeInto := rfl

@[unfolds] theorem rangeInto_rename (ξ : Nat → Nat) : rangeInto.rename ξ = rangeInto := rfl

theorem rangeInto_call {μ : Store} {a : Nat} : Step μ (.app rangeInto (.loc a)) μ
  (.ite (.op2 (.cmp .eq .long) (.proj (.loc a) ".f2") (.alen (.proj (.loc a) ".f1")))
    (.proj (.loc a) ".f1")
    (.let_ (.aset .checked (.proj (.loc a) ".f1") (.proj (.loc a) ".f2") (.proj (.loc a) ".f0"))
      (.app rangeInto
        (.argCons ".f0" (.app addLI
            (.argCons ".f0" (.proj (.loc a) ".f0")
              (.argCons ".f1" (.lit (.int 1))
                .recNil)))
          (.argCons ".f1" (.proj (.loc a) ".f1")
            (.argCons ".f2" (.app addLI
                (.argCons ".f0" (.proj (.loc a) ".f2")
                  (.argCons ".f1" (.lit (.int 1))
                    .recNil)))
              .recNil)))))) :=
  Step.betaFix .loc

def rangeFn : Term :=
  .fixfn (.ite (.op2 (.cmp .gt .long) (.proj (.var 0) ".f0") (.proj (.var 0) ".f1"))
    .arrNil
    (.let_ (.app addLI
        (.argCons ".f0" (.op2 (.arith .sub .long) (.proj (.var 0) ".f1") (.proj (.var 0) ".f0"))
          (.argCons ".f1" (.lit (.int 1))
            .recNil)))
      (.ite (.op2 (.cmp .gt .long) (.var 0) (.lit (.long 0)))
        (.app rangeInto
          (.argCons ".f0" (.proj (.var 1) ".f0")
            (.argCons ".f1" (.anew (.var 0))
              (.argCons ".f2" (.lit (.long 0))
                .recNil))))
        .arrNil)))

@[unfolds] theorem rangeFn_subst (σ : Nat → Term) : rangeFn.subst σ = rangeFn := rfl

@[unfolds] theorem rangeFn_rename (ξ : Nat → Nat) : rangeFn.rename ξ = rangeFn := rfl

theorem rangeFn_call {μ : Store} {a : Nat} : Step μ (.app rangeFn (.loc a)) μ
  (.ite (.op2 (.cmp .gt .long) (.proj (.loc a) ".f0") (.proj (.loc a) ".f1"))
    .arrNil
    (.let_ (.app addLI
        (.argCons ".f0" (.op2 (.arith .sub .long) (.proj (.loc a) ".f1") (.proj (.loc a) ".f0"))
          (.argCons ".f1" (.lit (.int 1))
            .recNil)))
      (.ite (.op2 (.cmp .gt .long) (.var 0) (.lit (.long 0)))
        (.app rangeInto
          (.argCons ".f0" (.proj (.loc a) ".f0")
            (.argCons ".f1" (.anew (.var 0))
              (.argCons ".f2" (.lit (.long 0))
                .recNil))))
        .arrNil))) :=
  Step.betaFix .loc


/-- The call of `range`, of any value. -/
theorem rangeFn_callv {μ : Store} {v : Term} (hv : Value v) [Closed v] :
    Step μ (.app rangeFn v) μ
  (.ite (.op2 (.cmp .gt .long) (.proj v ".f0") (.proj v ".f1"))
    .arrNil
    (.let_ (.app addLI
        (.argCons ".f0" (.op2 (.arith .sub .long) (.proj v ".f1") (.proj v ".f0"))
          (.argCons ".f1" (.lit (.int 1))
            .recNil)))
      (.ite (.op2 (.cmp .gt .long) (.var 0) (.lit (.long 0)))
        (.app rangeInto
          (.argCons ".f0" (.proj v ".f0")
            (.argCons ".f1" (.anew (.var 0))
              (.argCons ".f2" (.lit (.long 0))
                .recNil))))
        .arrNil))) := by
  have h : Step μ (.app rangeFn v) μ _ := Step.betaFix hv
  simp only [unfolds] at h
  exact h

set_option maxHeartbeats 1000000 in
/--
`rangeInto(lo, r, i)` runs to `r` with every cell written, when the cells
below `i` are written already and nothing has been written to the rest. What
else is in the store stays written.
-/
theorem rangeInto_fills {R : Term → Prop} {r : Nat} :
    ∀ (k i : Nat) (lo : Int64) (μ : Store) (a : Nat) (cs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2"]
        [some (.lit (.long lo)), some (.loc r), some (.lit (.long (Int64.ofNat i)))]) →
      nth? μ r = some (.array cs) → i + k = cs.length → cs.length < 2 ^ 63 → FilledTo i cs →
      Reaches μ (.app rangeInto (.loc a)) (fun μ' e' => e' = .loc r ∧
        ∃ cs', nth? μ' r = some (.array cs') ∧ Written cs' ∧ (∀ M, SoundM R M μ → SoundM R M μ'))
  | 0, i, lo, μ, a, cs, ha, hr, hik, hlt, hf => by
    have hi : i = cs.length := by omega
    subst hi
    apply Reaches.step rangeInto_call
    adv
    exact Reaches.done ⟨rfl, cs, hr, hf.written, fun _ h => h⟩
  | k + 1, i, lo, μ, a, cs, ha, hr, hik, hlt, hf => by
    have hi63 : i < 2 ^ 63 := by omega
    obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
    have hne : ¬ Int64.ofNat i = Int64.ofNat cs.length := by
      intro h
      have := int64_ofNat_inj hi63 hlt h
      omega
    have hblank : nth? cs i = some none := hf.2 i (Nat.le_refl _) (by omega)
    rw [← hin] at hblank
    have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
    apply Reaches.step rangeInto_call
    adv
    advcall
    adv
    advcall
    adv
    refine Reaches.imp (rangeInto_fills (R := R) (r := r) k (i + 1) (lo + Int32.toInt64 1) _ _
      (setNth cs (Int64.ofNat i).toInt.toNat (some (.lit (.long lo)))) ?_ ?_ ?_ ?_ ?_) ?_
    · rw [int64_ofNat_succ]; sto
    · sto
    · rw [length_setNth]; omega
    · rw [length_setNth]; exact hlt
    · rw [hin]; exact hf.set (by omega) _
    · intro μ' e' hq
      obtain ⟨rfl, cs', hr', hw, hs⟩ := hq
      exact ⟨rfl, cs', hr', hw, fun M h => hs M (by snd)⟩

set_option maxHeartbeats 1000000 in
/--
`range(lo, hi)`, where it is well typed, for any `lo` and `hi`, runs to a new
array with every cell written, and leaves everything else in the store
written. The argument is any value that is the record of the two: a record, or
the tail of a longer one.
-/
theorem range_fills {R : Term → Prop} {μ : Store} {v : Term} {b j k0 k1 : Nat}
    {ls : List String} {cs0 : Cells} {lo hi : Int64} (hv : Value v) [Closed v]
    (hr : RecRef v b j) (hb : nth? μ b = some (.record ls cs0))
    (hi0 : idx? (viewLabels ls j) ".f0" = some k0)
    (hc0 : nth? cs0 (k0 + j) = some (some (.lit (.long lo))))
    (hi1 : idx? (viewLabels ls j) ".f1" = some k1)
    (hc1 : nth? cs0 (k1 + j) = some (some (.lit (.long hi))))
    :
    Reaches μ (.app rangeFn v) (fun μ' e' => ∃ r cs, e' = .loc r ∧
      nth? μ' r = some (.array cs) ∧ Written cs ∧ (∀ M, SoundM R M μ → SoundM R M μ')) := by
  apply Reaches.step (rangeFn_callv hv)
  by_cases hgt : hi < lo
  · adv
    exact Reaches.done ⟨_, [], rfl, by sto, fun m hm => absurd hm (Nat.not_lt_zero m), fun M hμ => by snd⟩
  · adv
    advcall
    adv
    generalize hi - lo + Int32.toInt64 1 = n
    by_cases hn : (0 : Int64) < n
    · have hn0 : 0 ≤ n.toInt := by
        rw [Int64.lt_iff_toInt_lt, Int64.toInt_zero] at hn; omega
      have hn63 := Int64.toInt_lt n
      adv
      refine Reaches.imp (rangeInto_fills (R := R) (r := ?rr) n.toInt.toNat 0 lo
        _ _ (List.replicate n.toInt.toNat none) ?ga ?gr ?gk ?gl ?gf) ?gq
      case ga => sto
      case gr => sto
      case gk => rw [List.length_replicate]; omega
      case gl => rw [List.length_replicate]; omega
      case gf => exact FilledTo.new _
      case gq =>
        intro μ' e' hq
        obtain ⟨rfl, cs, hr', hw, hs⟩ := hq
        exact ⟨_, cs, rfl, hr', hw, fun M hμ => (hs (Marked M _) (by snd)).done hr' hw⟩
    · adv
      exact Reaches.done ⟨_, [], rfl, by sto, fun m hm => absurd hm (Nat.not_lt_zero m), fun M hμ => by snd⟩

theorem range_never_fails {S : Ctx} {T : Ty} {μ μ' : Store} {b : Nat} {lo hi : Int64} {e : Term}
    {q : FaultKind} (hok : StoreOk S μ) (ht : HasType S [] (.app rangeFn (.loc b)) T)
    (hb : nth? μ b = some (.record [".f0", ".f1"]
      [some (.lit (.long lo)), some (.lit (.long hi))]))
    (h : Steps μ (.app rangeFn (.loc b)) μ' e) : ¬ Fault q μ' e := by
  haveI : Closed (.loc b) := ⟨fun _ => rfl, fun _ => rfl⟩
  obtain ⟨_, _, hrun, _, _, rfl, _⟩ :=
    range_fills (R := fun _ => False) .loc .loc hb (k0 := 0) (k1 := 1) rfl rfl rfl rfl S T hok ht
  exact hrun.never_fails .loc h

end HobbesCore
