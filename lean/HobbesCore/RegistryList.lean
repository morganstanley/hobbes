/-
`toArray` fills what it allocates, in the sense of `HobbesCore/Programs.lean`.

    toArray xs = toArrayStep(newArray(llength(xs)), 0L, xs)

It sizes its array by one walk of the list and fills it by another
(`HobbesCore/FillList.lean`). What a type says of a list is less than that
file asks: a list's cells can be read through any view of a record, and a
list can go round, since a record can be written to. So here

* `IsListV` is a list of `n` elements whose cells are read through any view;
* a list that goes round has no end, and `llength` of it has none either:
  `lfoldlInc_ends` is that a walk that ends was of a list that `IsListV`. A
  run that is still in that walk allocates nothing and reads only what is
  written (`ok_call`);
* a list of 2^63 elements or more has a length that does not read as it is.
  Then the array is shorter than the list, and the checked write stops the
  second walk with an error at the first element past its end.
-/
import HobbesCore.RegistryStream
import HobbesCore.FillList

namespace HobbesCore

variable {R : Term → Prop} {T : Nat → Prop}

theorem RecRef.closedRef {v : Term} {a k : Nat} (h : RecRef v a k) : Closed v := by
  induction h with
  | loc => exact ⟨fun _ => rfl, fun _ => rfl⟩
  | tail _ ih =>
    exact ⟨fun σ => congrArg Term.rtail (ih.subst σ), fun ξ => congrArg Term.rtail (ih.rename ξ)⟩

/--
`IsListV μ t n`: the value `t` is a list of `n` elements in the store `μ`: a
chain of `n` cells that ends at the empty list, each a record, read through
some view of it, with its element and the rest of the list written.
-/
inductive IsListV (μ : Store) : Term → Nat → Prop
  | nil {p : Nat} {v : Term} : nth? μ p = some (.variant ".f0" v) → IsListV μ (.roll (.loc p)) 0
  | cons {p r j k0 k1 n : Nat} {pv x t : Term} {ls : List String} {cs : Cells} :
      nth? μ p = some (.variant ".f1" pv) → RecRef pv r j → nth? μ r = some (.record ls cs) →
      idx? (viewLabels ls j) ".f0" = some k0 → nth? cs (k0 + j) = some (some x) →
      idx? (viewLabels ls j) ".f1" = some k1 → nth? cs (k1 + j) = some (some t) →
      IsListV μ t n → IsListV μ (.roll (.loc p)) (n + 1)

theorem IsListV.value {μ : Store} {t : Term} {n : Nat} (h : IsListV μ t n) : Value t := by
  cases h <;> exact .roll .loc

/-- A list is still one in a store that has every object of the old one that is not an array. -/
theorem IsListV.keep {μ μ' : Store} {t : Term} {n : Nat} (h : IsListV μ t n)
    (hk : ∀ l o, nth? μ l = some o → (∀ cs, o ≠ .array cs) → nth? μ' l = some o) :
    IsListV μ' t n := by
  induction h with
  | nil hp => exact .nil (hk _ _ hp (fun _ e => by cases e))
  | cons hp hr hrec hi0 hc0 hi1 hc1 _ ih =>
    exact .cons (hk _ _ hp (fun _ e => by cases e)) hr (hk _ _ hrec (fun _ e => by cases e))
      hi0 hc0 hi1 hc1 ih

theorem incLam_ok : incLam.Ok R := by simp [Term.Ok]

set_option maxHeartbeats 4000000 in
/-- `lfoldl(\s _.s+1L, s, xs)` for a list `xs` of `n` elements runs to `s + n`, and
everything in the store stays written. -/
theorem lfoldlInc_runsV : ∀ (n : Nat) (μ : Store) (t : Term) (a : Nat) (s : Int64),
    IsListV μ t n →
    nth? μ a = some (.record [".f0", ".f1", ".f2"]
      [some incLam, some (.lit (.long s)), some t]) →
    Reaches μ (.app lfoldlFn (.loc a)) (fun μ' e' =>
      e' = .lit (.long (s + Int64.ofNat n)) ∧ Ext μ μ' ∧ ∀ M, SoundM R M μ → SoundM R M μ')
  | 0, μ, _, a, s, .nil hp, ha => by
    apply Reaches.step lfoldlFn_call
    adv
    exact Reaches.done ⟨by simp, .refl, fun _ h => h⟩
  | n + 1, μ, _, a, s, .cons (r := r) (pv := pv) (x := x) (t := t) hp hr hrec hi0 hc0 hi1 hc1 hl,
      ha => by
    have htv := hl.value
    haveI := hr.closedRef
    have hpv := hr.value
    have hinc : incLam.Ok R := incLam_ok
    apply Reaches.typed; intro S0 hok0
    obtain ⟨hxv, _, _⟩ := hok0.recCell hrec hc0
    apply Reaches.step lfoldlFn_call
    adv
    refine Reaches.imp (lfoldlInc_runsV n _ t _ (s + 1) (hl.keep (fun l o h _ => by sto))
      (by sto)) ?_
    intro μ' e' hq
    obtain ⟨rfl, hx, hs⟩ := hq
    refine ⟨by rw [int64_ofNat_succ', Int64.add_assoc, Int64.add_comm 1],
      Ext.trans (by grows) hx, fun M h => hs M ?_⟩
    have hcs := h.ok_rec hrec (fun _ e => by cases e)
    have hxok : x.Ok R := cellsOk_nth _ _ _ hcs hc0
    have htok : t.Ok R := cellsOk_nth _ _ _ hcs hc1
    snd

set_option maxHeartbeats 4000000 in
/-- `llength(xs)`, called with any record that has `xs` first, for a list `xs` of `n`
elements runs to `n`. -/
theorem llength_runsV {μ : Store} {b n : Nat} {t : Term}
    (hb : nth? μ b = some (.record [".f0"] [some t])) (hl : IsListV μ t n) :
    Reaches μ (.app llengthFn (.loc b)) (fun μ' e' =>
      e' = .lit (.long (Int64.ofNat n)) ∧ Ext μ μ' ∧ ∀ M, SoundM R M μ → SoundM R M μ') := by
  have htv := hl.value
  have hinc : incLam.Ok R := incLam_ok
  apply Reaches.step llengthFn_call
  adv
  refine Reaches.imp (lfoldlInc_runsV (R := R) n _ t _ 0 (hl.keep (fun l o h _ => by sto))
    (by sto)) ?_
  intro μ' e' hq
  obtain ⟨rfl, hx, hs⟩ := hq
  refine ⟨by rw [Int64.zero_add], Ext.trans (by grows) hx, fun M h => hs M ?_⟩
  have htok : t.Ok R :=
    cellsOk_nth _ _ _ (h.ok_rec hb (fun _ e => by cases e))
      (show nth? [some t] 0 = some (some t) from rfl)
  snd

set_option maxHeartbeats 8000000 in
/--
`toArrayStep(ys, i, xs)` for a list `xs` of `n` elements, where `ys` has no
more than `i + n` cells, those below `i` are written and nothing has been
written to the rest. It runs to `ys` with every cell written, or, where `ys`
is shorter than that, stops with an error at the write past its end.
-/
theorem toArrayStep_fillsV : ∀ (n : Nat) (μ : Store) (t : Term) (a ys i : Nat) (cs : Cells),
    IsListV μ t n →
    nth? μ a = some (.record [".f0", ".f1", ".f2"]
      [some (.loc ys), some (.lit (.long (Int64.ofNat i))), some t]) →
    nth? μ ys = some (.array cs) → cs.length ≤ i + n → i ≤ cs.length → cs.length < 2 ^ 63 →
    FilledTo i cs →
    Reaches μ (.app toArrayStepFn (.loc a)) (fun μ' e' =>
      (e' = .loc ys ∧ (∃ cs', nth? μ' ys = some (.array cs') ∧ Written cs') ∧
        ∀ M, SoundM R (Marked M ys) μ → SoundM R M μ') ∨
      (Fault .error μ' e' ∧ cs.length < i + n))
  | 0, μ, _, a, ys, i, cs, .nil hp, ha, hys, hlen, hile, hlt, hfill => by
    have hi : i = cs.length := by omega
    subst hi
    apply Reaches.step toArrayStepFn_call
    adv
    exact Reaches.done (.inl ⟨rfl, ⟨cs, hys, hfill.written⟩, fun M h => h.done hys hfill.written⟩)
  | n + 1, μ, _, a, ys, i, cs,
      .cons (p := p) (r := r) (pv := pv) (x := x) (t := t) (ls := ls) (cs := rcs) hp hr hrec hi0 hc0
        hi1 hc1 hl, ha, hys,
      hlen, hile, hlt, hfill => by
    have htv := hl.value
    haveI := hr.closedRef
    have hpv := hr.value
    have hi63 : i < 2 ^ 63 := by omega
    obtain ⟨hi0', hin⟩ := int64_ofNat_toInt hi63
    have hay : a ≠ ys := ne_of_obj ha hys (fun e => by cases e)
    have hpy : p ≠ ys := ne_of_obj hp hys (fun e => by cases e)
    have hry : r ≠ ys := ne_of_obj hrec hys (fun e => by cases e)
    apply Reaches.typed; intro S0 hok0
    obtain ⟨hx, A, hxA⟩ := hok0.recCell hrec hc0
    apply Reaches.step toArrayStepFn_call
    adv
    -- `ys[i] <- p.0`
    by_cases hil : i < cs.length
    · have hblank : nth? cs i = some none := hfill.2 i (Nat.le_refl _) hil
      rw [← hin] at hblank
      apply Reaches.typed; intro S1 hok1
      obtain ⟨_, A1, hxA1⟩ := hok1.recCell (l := r) (ls := ls) (cs := rcs) (by sto) hc0
      obtain ⟨μ1, x', hcopy, hext⟩ := copy_blank hok1 hx hxA1
      refine Reaches.step (.let_ (.write hx (cs := cs) ?_ hi0' hblank hcopy)) ?_
      · sto
      adv
      advcall
      adv
      refine Reaches.imp (toArrayStep_fillsV n _ t _ ys (i + 1)
        (setNth cs (Int64.ofNat i).toInt.toNat (some x')) (hl.keep ?_) ?_ ?_ ?_ ?_ ?_ ?_) ?_
      · intro l o h hna
        have hly : l ≠ ys := fun e => by
          subst e; rw [hys] at h; cases h; exact hna _ rfl
        sto
      · rw [int64_ofNat_succ]; sto
      · sto
      · rw [length_setNth]; omega
      · rw [length_setNth]; omega
      · rw [length_setNth]; exact hlt
      · rw [hin]; exact hfill.set hil _
      · intro μ' e' hq
        rcases hq with ⟨rfl, hw, hs⟩ | ⟨hq, hlt2⟩
        · refine .inl ⟨rfl, hw, fun M h => hs M ?_⟩
          have hcs := h.ok_rec hrec (fun _ e => by cases e)
          have hxok : x.Ok R := cellsOk_nth _ _ _ hcs hc0
          have htok : t.Ok R := cellsOk_nth _ _ _ hcs hc1
          obtain ⟨h1, hc'⟩ := hcopy.ok (R := R) (T := Marked M ys) (by snd) ⟨hxok, trivial⟩
          have hx'ok : x'.Ok R := hc'.1
          snd
        · rw [length_setNth] at hlt2
          exact .inr ⟨hq, by omega⟩
    · refine Reaches.done (.inr ⟨.let_ (Fault.writeIndex (k := .checked) hx (cs := cs) ?_
        (.inr ?_)), by omega⟩)
      · sto
      · rw [hin]; omega

theorem toArrayFn_callv {μ : Store} {v : Term} (hv : Value v) [Closed v] :
    Step μ (.app toArrayFn v) μ
  (.app toArrayStepFn
    (.argCons ".f0" (.anew (.app llengthFn
          (.argCons ".f0" (.proj v ".f0")
            .recNil)))
      (.argCons ".f1" (.lit (.long 0))
        (.argCons ".f2" (.proj v ".f0")
          .recNil)))) := by
  have h : Step μ (.app toArrayFn v) μ _ := Step.betaFix hv
  simp only [unfolds] at h
  exact h

set_option maxHeartbeats 8000000 in
/--
`toArray(xs)`, called with any record that has `xs` first, for a list `xs` of
`n` elements: it runs to a new array with every cell written and everything
else in the store still written, or stops with an error.
-/
theorem toArray_fillsV {μ : Store} {v t : Term} {b j k0 n : Nat} {ls : List String}
    {cs0 : Cells} [Closed v] (hr : RecRef v b j)
    (hb : nth? μ b = some (.record ls cs0)) (hi : idx? (viewLabels ls j) ".f0" = some k0)
    (hc : nth? cs0 (k0 + j) = some (some t)) (hl : IsListV μ t n) :
    Reaches μ (.app toArrayStepFn
      (.argCons ".f0" (.anew (.app llengthFn
            (.argCons ".f0" (.proj v ".f0")
              .recNil)))
        (.argCons ".f1" (.lit (.long 0))
          (.argCons ".f2" (.proj v ".f0")
            .recNil)))) (fun μ' e' =>
      (Value e' ∧ ∀ M, SoundM R M μ → e'.Ok R ∧ SoundM R M μ') ∨ Fault .error μ' e') := by
  have htv := hl.value
  adv
  refine Reaches.ctx (C := fun u => .app toArrayStepFn (.argCons ".f0" (.anew u) _))
    ((EvalCtx.appR .fixfn).comp ((EvalCtx.argConsL ".f0" _).comp EvalCtx.anew))
    (llength_runsV (R := R) (t := t) (n := n) (by sto) (hl.keep (fun l o h _ => by sto))) ?_
  intro μ1 e1 hq
  obtain ⟨rfl, hx, hsL⟩ := hq
  have hb1 : nth? μ1 b = some (.record ls cs0) := hx.nth (by sto)
  have hl1 : IsListV μ1 t n := hl.keep (fun l o h _ => hx.nth (by sto))
  by_cases hneg : (Int64.ofNat n).toInt < 0
  · exact Reaches.done (.inr (Fault.appR .fixfn (Fault.argConsL (Fault.newNegative hneg))))
  have hn0 : 0 ≤ (Int64.ofNat n).toInt := by omega
  have hNle := int64_ofNat_le n hn0
  have hN63 : (Int64.ofNat n).toInt.toNat < 2 ^ 63 := by
    have := Int64.toInt_lt (Int64.ofNat n); omega
  adv
  refine Reaches.imp (toArrayStep_fillsV (R := R) n _ t _ μ1.length 0
    (List.replicate (Int64.ofNat n).toInt.toNat none) (hl1.keep (fun l o h _ => by sto))
    (by sto) (by sto) (by rw [List.length_replicate]; omega) (Nat.zero_le _)
    (by rw [List.length_replicate]; exact hN63) (FilledTo.new _)) ?_
  intro μ' e' hq
  rcases hq with ⟨rfl, _, hs⟩ | ⟨hq, _⟩
  · refine .inl ⟨.loc, fun M h => ⟨trivial, hs M ?_⟩⟩
    have htok : t.Ok R :=
      cellsOk_nth _ _ _ (h.ok_rec hb (fun _ e => by cases e)) hc
    have h1 : SoundM R M μ1 := hsL M (by snd)
    snd
  · exact .inr hq

/-!
## A walk that ends
-/

theorem unroll_inv {S Γ : Ctx} {e : Term} {X : Ty} (h : HasType S Γ (.unroll e) X) :
    ∃ B, HasType S Γ e (.mu B) ∧ X = B.subst0 (.mu B) := by
  cases h with
  | unroll h => exact ⟨_, h, rfl⟩

/-- A run of at least one step, after its first step. -/
theorem StepsN.after {m : Nat} {μ μ1 μ' : Store} {e e1 e' : Term} (hs : Step μ e μ1 e1)
    (h : StepsN m μ e μ' e') (hv : Value e') : ∃ m', m = m' + 1 ∧ StepsN m' μ1 e1 μ' e' := by
  cases h with
  | refl => exact (hv.no_step hs).elim
  | step hs' rest =>
    obtain ⟨rfl, rfl⟩ := hs.det hs'
    exact ⟨_, rfl, rest⟩

/-- What `lfoldl` does with a list that is not seen to be empty. -/
def lfRest (a : Nat) : Term :=
  .vcase (.var 0) ".f1"
    (.app lfoldlFn
      (.argCons ".f0" (.proj (.loc a) ".f0")
        (.argCons ".f1" (.app (.proj (.loc a) ".f0")
            (.argCons ".f0" (.proj (.loc a) ".f1")
              (.argCons ".f1" (.proj (.var 0) ".f0")
                .recNil)))
          (.argCons ".f2" (.proj (.var 0) ".f1")
            .recNil))))
    (.absurd (.var 0))

/-- The call of `lfoldl` on the rest of a list. -/
def lfNext (a : Nat) (pv : Term) : Term :=
  .app lfoldlFn
    (.argCons ".f0" (.proj (.loc a) ".f0")
      (.argCons ".f1" (.app (.proj (.loc a) ".f0")
          (.argCons ".f0" (.proj (.loc a) ".f1")
            (.argCons ".f1" (.proj pv ".f0")
              .recNil)))
        (.argCons ".f2" (.proj pv ".f1")
          .recNil)))

theorem lfRest_there {μ : Store} {a p : Nat} {l : String} {v b : Term}
    (hp : nth? μ p = some (.variant l v)) (hl : l ≠ ".f0") :
    Step μ (.vcase (.loc p) ".f0" b (lfRest a)) μ
      (.vcase (.loc p) ".f1" (lfNext a (.var 0)) (.absurd (.var 0))) := by
  have h : Step μ (.vcase (.loc p) ".f0" b (lfRest a)) μ _ := Step.caseThere hp hl
  simp only [lfRest, unfolds] at h
  exact h

theorem lfNext_here {μ : Store} {a p : Nat} {pv r : Term} [Closed pv]
    (hp : nth? μ p = some (.variant ".f1" pv)) :
    Step μ (.vcase (.loc p) ".f1" (lfNext a (.var 0)) r) μ (lfNext a pv) := by
  have h : Step μ (.vcase (.loc p) ".f1" (lfNext a (.var 0)) r) μ _ := Step.caseHere hp
  simp only [lfNext, unfolds] at h
  exact h

set_option maxHeartbeats 8000000 in
/--
**A walk that ends was of a list.** If `lfoldl(\s _.s+1L, s, xs)` comes to a
value, `xs` is a list of some number of elements, in the store the walk
started from or any that one extends.
-/
theorem lfoldlInc_ends {S0 : Ctx} {μ0 : Store} (hok0 : StoreOk S0 μ0) :
    ∀ (k : Nat) (μ : Store) (a : Nat) (s : Int64) (t : Term) (S : Ctx) (A : Ty) (μ' : Store)
      (w : Term), Ext μ0 μ → t.Clean (fun l => μ0.length ≤ l) →
      nth? μ a = some (.record [".f0", ".f1", ".f2"]
        [some incLam, some (.lit (.long s)), some t]) →
      StoreOk S μ → SoundM R T μ → HasType S [] (.app lfoldlFn (.loc a)) A →
      StepsN k μ (.app lfoldlFn (.loc a)) μ' w → Value w → ∃ n, IsListV μ0 t n := by
  intro k
  induction k using Nat.strongRecOn with
  | _ k ih =>
    intro μ a s t S A μ' w hext0 htc ha hok hμ ht hrun hw
    have hinc : incLam.Ok R := incLam_ok
    -- the call, and the read of the list
    have hs0 : Step μ (.app lfoldlFn (.loc a)) μ
        (.vcase (.unroll (.proj (.loc a) ".f2")) ".f0" (.proj (.loc a) ".f1") (lfRest a)) :=
      lfoldlFn_call
    have hs1 : Step μ
        (.vcase (.unroll (.proj (.loc a) ".f2")) ".f0" (.proj (.loc a) ".f1") (lfRest a)) μ
        (.vcase (.unroll t) ".f0" (.proj (.loc a) ".f1") (lfRest a)) :=
      .vcase (.unroll (.projRead .loc ha rfl rfl))
    obtain ⟨k0, rfl, hrun0⟩ := StepsN.after hs0 hrun hw
    obtain ⟨k1, rfl, hrun1⟩ := StepsN.after hs1 hrun0 hw
    obtain ⟨S1, hok1, ht1⟩ := (Steps.step hs0 (.step hs1 .refl)).preserves hok ht
    -- what the list is
    obtain ⟨p, l, pv, rfl, hp, hpvv, Sp, hokp, hpvt⟩ : ∃ p l pv, t = .roll (.loc p) ∧
        nth? μ p = some (.variant l pv) ∧ Value pv ∧
        ∃ Sp, StoreOk Sp μ ∧ ∃ Ap, HasType Sp [] pv Ap := by
      cases ht1 with
      | vcase hsc _ _ =>
        obtain ⟨B, htB, hB⟩ := unroll_inv hsc
        obtain ⟨u, rfl, hu⟩ := canon_mu (S := S1) (Γ := []) (T := B)
          ((StoreOk.recCell hok1 ha (k := 2) rfl).1) htB
        have hut := roll_inv htB
        rw [← hB] at hut
        obtain ⟨p, l, A1, rfl, hlk, _⟩ := canon_var hu hut
        have hplt : p < μ.length := by
          rw [hok1.1]; rw [lookup_eq_nth?] at hlk; exact nth?_lt _ _ _ hlk
        obtain ⟨o, ho⟩ := nth?_of_lt μ p hplt
        cases hok1.2 _ _ _ ho hlk with
        | variant hval hty => exact ⟨p, l, _, rfl, ho, hval, S1, hok1, _, hty⟩
    obtain ⟨Ap, hpvt⟩ := hpvt
    haveI := hpvt.closedTm
    have hp0 : p < μ0.length := Nat.lt_of_not_le htc
    obtain ⟨o0, ho0⟩ := nth?_of_lt μ0 p hp0
    have ho0' := hext0.nth ho0
    rw [hp] at ho0'
    cases ho0'
    by_cases hl0 : l = ".f0"
    · subst hl0
      exact ⟨0, .nil ho0⟩
    have hs2 : Step μ (.vcase (.unroll (.roll (.loc p))) ".f0" (.proj (.loc a) ".f1") (lfRest a))
        μ (.vcase (.loc p) ".f0" (.proj (.loc a) ".f1") (lfRest a)) :=
      .vcase (.unrollRoll .loc)
    have hs3 := lfRest_there (a := a) (b := .proj (.loc a) ".f1") hp hl0
    obtain ⟨k2, rfl, hrun2⟩ := StepsN.after hs2 hrun1 hw
    obtain ⟨k3, rfl, hrun3⟩ := StepsN.after hs3 hrun2 hw
    obtain ⟨S3, hok3, ht3⟩ := (Steps.step hs2 (.step hs3 .refl)).preserves hok1 ht1
    by_cases hl1 : l = ".f1"
    · subst hl1
      have hs4 := lfNext_here (a := a) (r := .absurd (.var 0)) hp
      obtain ⟨k4, rfl, hrun4⟩ := StepsN.after hs4 hrun3 hw
      obtain ⟨S4, hok4, ht4⟩ := (Steps.step hs4 .refl).preserves hok3 ht3
      -- the cell is a record, read for its element and for the rest of the list
      obtain ⟨⟨B0, hpf0⟩, B1, hpf1⟩ : (∃ B0, HasType S4 [] (.proj pv ".f0") B0) ∧
          ∃ B1, HasType S4 [] (.proj pv ".f1") B1 := by
        unfold lfNext at ht4
        cases ht4 with
        | app _ harg =>
          cases harg with
          | argCons _ h1 =>
            cases h1 with
            | argCons happ h2 =>
              cases h2 with
              | argCons hpf1 _ =>
                cases happ with
                | app _ hargs =>
                  cases hargs with
                  | argCons _ h3 =>
                    cases h3 with
                    | argCons hpf0 _ => exact ⟨⟨_, hpf0⟩, _, hpf1⟩
      obtain ⟨r, j, ls, cs, i0, x, hr, hrec, hi0, hc0, hxv, _⟩ := proj_reads hok4 hpvv hpf0 hμ
      obtain ⟨r', j', ls', cs', i1, t', hr', hrec', hi1, hc1, ht'v, _⟩ :=
        proj_reads hok4 hpvv hpf1 hμ
      obtain ⟨rfl, rfl⟩ := hr.same hr'
      rw [hrec] at hrec'
      cases hrec'
      have hcs := hμ.ok_rec hrec (fun _ e => by cases e)
      have hxok : x.Ok R := cellsOk_nth _ _ _ hcs hc0
      have htok : t'.Ok R := cellsOk_nth _ _ _ hcs hc1
      -- on to the call of `lfoldl` on the rest
      have hseg : ∃ μ1 a1, Steps μ (lfNext a pv) μ1 (.app lfoldlFn (.loc a1)) ∧
          nth? μ1 a1 = some (.record [".f0", ".f1", ".f2"]
            [some incLam, some (.lit (.long (s + 1))), some t']) ∧
          Ext μ μ1 ∧ SoundM R T μ1 := by
        refine ⟨?store, ?args, ?run, ?g1, ?g2, ?g3⟩
        case run =>
          unfold lfNext
          stps
          exact .refl
        case g1 => sto
        case g2 => grows
        case g3 => snd
      obtain ⟨μ1, a1, hseg, ha1, hext1, hμ1⟩ := hseg
      obtain ⟨S5, hok5, ht5⟩ := hseg.preserves hok4 ht4
      rcases StepsN.past hseg hrun4 with ⟨μ2, e2, hst⟩ | ⟨k5, hk5, hrun5⟩
      · exact (hw.no_step hst).elim
      -- the cell and the rest of the list are in the store the walk started from
      have hpvc : pv.Clean (fun l => μ0.length ≤ l) := hok0.closed ho0
      have hr0 : r < μ0.length := Nat.lt_of_not_le (hr.clean hpvc)
      obtain ⟨o1, ho1⟩ := nth?_of_lt μ0 r hr0
      have ho1' := hext0.nth ho1
      rw [hrec] at ho1'
      cases ho1'
      have htc' : t'.Clean (fun l => μ0.length ≤ l) :=
        (hok0.closed ho1 : CellsClean _ _) t' (nth?_mem _ _ _ hc1)
      obtain ⟨n, hn⟩ := ih k5 (by omega) μ1 a1 (s + 1) t' S5 A μ' w (hext0.trans hext1) htc'
        ha1 hok5 hμ1 ht5 hrun5 hw
      exact ⟨n + 1, .cons ho0 hr ho1 hi0 hc0 hi1 hc1 hn⟩
    · -- neither constructor: there is no such variant
      have hs4 : Step μ (.vcase (.loc p) ".f1" (lfNext a (.var 0)) (.absurd (.var 0))) μ
          (.absurd (.loc p)) := by
        have h : Step μ (.vcase (.loc p) ".f1" (lfNext a (.var 0)) (.absurd (.var 0))) μ _ :=
          Step.caseThere hp hl1
        simp only [unfolds] at h
        exact h
      obtain ⟨S4, hok4, ht4⟩ := (Steps.step hs4 .refl).preserves hok3 ht3
      cases ht4 with
      | absurd h => exact (no_empty_variant .loc h).elim

/-!
## `toArray`
-/

theorem llengthFn_ok : llengthFn.Ok R := by simp [llengthFn, lfoldlFn, Term.Ok]

set_option maxHeartbeats 8000000 in
/--
`toArray` fills what it allocates, whatever list it is handed: given that
every function of the registry does on shorter runs. Of a list that has no
end it never comes back, and never allocates.
-/
theorem toArray_FillsOwnRec (hR : ClosedFns R) : FillsOwnRec R toArrayFn := by
  intro NN hrec T μ v S A hμ hfr hvok hcl hv hok ht m μ' e' hm h'
  cases ht with
  | app hf ha =>
    haveI : Closed v := ha.closedTm
    have hp : ∃ A0, HasType S [] (.proj v ".f0") A0 := by
      have hf' := hf
      unfold toArrayFn at hf'
      cases hf' with
      | fixfn hbody =>
        cases hbody with
        | app _ harg =>
          cases harg with
          | argCons _ hr1 =>
            cases hr1 with
            | argCons _ hr2 =>
              cases hr2 with
              | argCons h2 _ =>
                cases h2 with
                | proj hvar hfld =>
                  cases hvar with
                  | var hl =>
                    cases hl
                    exact ⟨_, .proj ha hfld⟩
    obtain ⟨A0, hp0⟩ := hp
    obtain ⟨b, j, ls, cs0, k0, t, hr, hb, hi0, hc0, htv, _⟩ := proj_reads hok hv hp0 hμ
    have htcl : t.Clean (fun l => μ.length ≤ l) :=
      (hok.closed hb : CellsClean _ _) t (nth?_mem _ _ _ hc0)
    have htok : t.Ok R := cellsOk_nth _ _ _ (hμ.ok_rec hb (fun _ e => by cases e)) hc0
    cases h' with
    | refl =>
      exact ⟨fun hq => hq.no_step (toArrayFn_callv hv), fun hv' => by cases hv'⟩
    | @step m0 _ _ _ _ _ _ hs0 rest =>
      obtain ⟨rfl, rfl⟩ := (toArrayFn_callv hv).det hs0
      obtain ⟨S1, hok1, ht1⟩ := (Steps.step (toArrayFn_callv hv) .refl).preserves hok (.app hf ha)
      by_cases hfin : ∃ n, IsListV μ t n
      · -- a list: both walks end
        obtain ⟨n, hl⟩ := hfin
        obtain ⟨μf, ef, hrun, hq⟩ := toArray_fillsV (R := R) hr hb hi0 hc0 hl S1 A hok1 ht1
        rcases hq with ⟨hvf, hs⟩ | hq
        · obtain ⟨hokf, hsf⟩ := hs T hμ
          exact fills_of_run hrun (.inl ⟨hvf, hokf, hsf⟩) μ' e' rest.steps
        · exact fills_of_run hrun (.inr ⟨.error, hq, by simp⟩) μ' e' rest.steps
      · -- no end: the run is in `llength`
        have EC := (EvalCtx.appR (f := toArrayStepFn) .fixfn).comp
          ((EvalCtx.argConsL ".f0" (.argCons ".f1" (.lit (.long 0))
            (.argCons ".f2" (.proj v ".f0") .recNil))).comp EvalCtx.anew)
        have hlc : llengthFn.Clean T := by simp [llengthFn, lfoldlFn, Term.Clean]
        have hclean : (Term.app llengthFn (.argCons ".f0" (.proj v ".f0") .recNil)).Clean T :=
          ⟨hlc, hcl, trivial⟩
        have hokt : (Term.app llengthFn (.argCons ".f0" (.proj v ".f0") .recNil)).Ok R :=
          (.inl ⟨llengthFn_ok, hvok, trivial⟩)
        rcases ok_call hR (fun G hG => hrec m0 (by omega) G hG) EC hfr
            (t0 := .app llengthFn (.argCons ".f0" (.proj v ".f0") .recNil)) hclean hokt hμ hok1
            ht1 rest with ⟨hnf, hnv⟩ | ⟨j1, μv, w, Sv, _, hw, hcb, _⟩
        · exact ⟨hnf, fun hv' => (hnv hv').elim⟩
        · exfalso
          obtain ⟨B, htL⟩ := EC.typed ht1
          have hseg : ∃ μa a, Steps μ (.app llengthFn (.argCons ".f0" (.proj v ".f0") .recNil))
                μa (.app lfoldlFn (.loc a)) ∧
              nth? μa a = some (.record [".f0", ".f1", ".f2"]
                [some incLam, some (.lit (.long 0)), some t]) ∧
              Ext μ μa ∧ SoundM R T μa := by
            have hinc : incLam.Ok R := incLam_ok
            refine ⟨?store, ?args, ?run, ?g1, ?g2, ?g3⟩
            case run =>
              stps
              call
              stps
              exact .refl
            case g1 => sto
            case g2 => grows
            case g3 => snd
          obtain ⟨μa, a, hseg, haa, hexta, hμa⟩ := hseg
          obtain ⟨Sa, hoka, hta⟩ := hseg.preserves hok1 htL
          obtain ⟨kk, hkk⟩ := hcb.counted
          rcases StepsN.past hseg hkk with ⟨μ2, e2, hst⟩ | ⟨k5, _, hrun5⟩
          · exact hw.no_step hst
          exact hfin (lfoldlInc_ends (R := R) (T := T) hok k5 μa a 0 t Sa B μv w hexta htcl haa
            hoka hμa hta hrun5 hw)

end HobbesCore
