/-
`alflatten` fills what it allocates, in the sense of `HobbesCore/Programs.lean`.

    alflatten xss =
      let n = lfoldl(\s xs.s+length(xs), 0L, xss); r = newArray(n);
          _ = lfoldlC(\i nxs.let _ = copy(r, i, nxs) in (i+length(nxs)), 0L, xss)
      in r

As `toArray` (`HobbesCore/RegistryList.lean`): the list is whatever its type
lets it be, so its cells are read through any view and it can go round. A
walk of it that ends was of a list of arrays (`lfoldlLen_ends`), and a run
that is still in the first walk allocates nothing. The sum of the lengths is
a `long`: where it does not read as it is, the array is shorter than what
there is to copy, and the checked write of `copyRange` stops the second walk
with an error (`HobbesCore/FillConcat.lean`).
-/
import HobbesCore.RegistryList

namespace HobbesCore

variable {R : Term → Prop} {T : Nat → Prop}

/--
`ListRowsV μ B t ns`: the value `t` is a list of arrays in the store `μ`, each
with every cell written, and `ns` are their lengths. Its cells are records
read through some view, and every object of the list is at an address below
`B`.
-/
inductive ListRowsV (μ : Store) (B : Nat) : Term → List Nat → Prop
  | nil {p : Nat} {v : Term} : p < B → nth? μ p = some (.variant ".f0" v) →
      ListRowsV μ B (.roll (.loc p)) []
  | cons {p r j k0 k1 x n : Nat} {pv t : Term} {ls : List String} {rcs c : Cells}
      {ns : List Nat} :
      p < B → r < B → x < B →
      nth? μ p = some (.variant ".f1" pv) → RecRef pv r j → nth? μ r = some (.record ls rcs) →
      idx? (viewLabels ls j) ".f0" = some k0 → nth? rcs (k0 + j) = some (some (.loc x)) →
      idx? (viewLabels ls j) ".f1" = some k1 → nth? rcs (k1 + j) = some (some t) →
      nth? μ x = some (.array c) → Written c → c.length = n → ListRowsV μ B t ns →
      ListRowsV μ B (.roll (.loc p)) (n :: ns)

theorem ListRowsV.value {μ : Store} {B : Nat} {t : Term} {ns : List Nat}
    (h : ListRowsV μ B t ns) : Value t := by
  cases h <;> exact .roll .loc

/-- A list of arrays is still one in a store that has every object of the old one below `B`. -/
theorem ListRowsV.keep {μ μ' : Store} {B : Nat} {t : Term} {ns : List Nat}
    (h : ListRowsV μ B t ns)
    (hk : ∀ l o, l < B → nth? μ l = some o → nth? μ' l = some o) : ListRowsV μ' B t ns := by
  induction h with
  | nil hpB hp => exact .nil hpB (hk _ _ hpB hp)
  | cons hpB hrB hxB hp hr hrec hi0 hc0 hi1 hc1 hx hcw hcl _ ih =>
    exact .cons hpB hrB hxB (hk _ _ hpB hp) hr (hk _ _ hrB hrec) hi0 hc0 hi1 hc1
      (hk _ _ hxB hx) hcw hcl ih

theorem addLenLam_ok : addLenLam.Ok R := by simp [Term.Ok]

theorem copyLam_ok : copyLam.Ok R := by simp [Term.Ok, copyFn, copyFromFn, copyRangeFn]

theorem lfoldlFn_ok : lfoldlFn.Ok R := by simp [lfoldlFn, Term.Ok]

set_option maxHeartbeats 4000000 in
/-- `lfoldl(\s xs.s+length(xs), s, xss)` runs to `s` and the sum of the lengths, and
everything in the store stays written. -/
theorem lfoldlLen_runsV {B : Nat} : ∀ (ns : List Nat) (μ : Store) (t : Term) (a : Nat)
    (s : Int64), ListRowsV μ B t ns →
    nth? μ a = some (.record [".f0", ".f1", ".f2"]
      [some addLenLam, some (.lit (.long s)), some t]) →
    Reaches μ (.app lfoldlFn (.loc a)) (fun μ' e' =>
      e' = .lit (.long (s + Int64.ofNat (total ns))) ∧ Ext μ μ' ∧
        ∀ M, SoundM R M μ → SoundM R M μ') := by
  intro ns
  induction ns with
  | nil =>
    intro μ t a s hl ha
    cases hl with
    | nil hpB hp =>
      apply Reaches.step lfoldlFn_call
      adv
      exact Reaches.done ⟨by simp [total], .refl, fun _ h => h⟩
  | cons n ns ih =>
    intro μ t a s hl ha
    cases hl with
    | cons hpB hrB hxB hp hr hrec hi0 hc0 hi1 hc1 hx hcw hcl hl =>
      have htv := hl.value
      haveI := hr.closedRef
      have hpv := hr.value
      have hadd : addLenLam.Ok R := addLenLam_ok
      apply Reaches.step lfoldlFn_call
      adv
      refine Reaches.imp (ih _ _ _ (s + Int64.ofNat n)
        (hl.keep (fun l o _ h => by sto)) (by subst hcl; sto)) ?_
      intro μ' e' hq
      obtain ⟨rfl, hx', hs⟩ := hq
      refine ⟨by simp only [total]; rw [Int64.ofNat_add, Int64.add_assoc],
        Ext.trans (by grows) hx', fun M h => hs M ?_⟩
      have htok := cellsOk_nth _ _ _ (h.ok_rec hrec (fun _ e => by cases e)) hc1
      snd

set_option maxHeartbeats 4000000 in
/--
`copy(ys, j, x)` for `x` an array with every cell written writes the cells of
`ys` from `j`, one for each cell of `x`, and leaves every other object as it
was; or, where `ys` has not that many cells from `j`, stops with an error.
-/
theorem copy_runsV {μ : Store} {m ys x j : Nat} {c cs : Cells}
    (hm : nth? μ m = some (.record [".f0", ".f1", ".f2"]
      [some (.loc ys), some (.lit (.long (Int64.ofNat j))), some (.loc x)]))
    (hx : nth? μ x = some (.array c)) (hys : nth? μ ys = some (.array cs)) (hxy : x ≠ ys)
    (hcw : Written c) (hc63 : c.length < 2 ^ 63) (hj : j ≤ cs.length)
    (hlt : cs.length < 2 ^ 63) (hfill : FilledTo j cs) :
    Reaches μ (.app copyFn (.loc m)) (fun μ' e' =>
      (e' = .lit .unit ∧ j + c.length ≤ cs.length ∧
        (∃ cs', nth? μ' ys = some (.array cs') ∧ cs'.length = cs.length ∧
          FilledTo (j + c.length) cs') ∧
        (∀ l o, l ≠ ys → nth? μ l = some o → nth? μ' l = some o) ∧
        (∀ M, SoundM R M μ → SoundM R M μ')) ∨
      (Fault .error μ' e' ∧ cs.length < j + c.length)) := by
  apply Reaches.step copyFn_call
  adv
  apply Reaches.step copyFromFn_call
  adv
  refine Reaches.imp (copyRange_runs (R := R) hxy hcw hc63 c.length 0 j _ _ cs
    (by sto) (by sto) (by sto) (by omega) hj hlt hfill) ?_
  intro μ' e' hq
  rcases hq with ⟨rfl, hle, hcs, hfr, hs⟩ | ⟨hq, hbig⟩
  · exact .inl ⟨rfl, hle, hcs, fun l o hl h => hfr l o hl (by sto), fun M h => hs M (by snd)⟩
  · exact .inr ⟨hq, hbig⟩

set_option maxHeartbeats 16000000 in
/--
The second fold of `alflatten`, from `j`, where `ys` has no more cells than
the arrays still to copy after the first `j` have, those below `j` are written
and nothing has been written to the rest: it ends with every cell written, or
stops with an error where `ys` is shorter than that.
-/
theorem lfoldlCopy_runsV {B ys cl env : Nat} (hyb : B ≤ ys) :
    ∀ (ns : List Nat) (μ : Store) (t : Term) (a j : Nat) (cs : Cells),
      ListRowsV μ B t ns →
      nth? μ a = some (.record [".f0", ".f1", ".f2"]
        [some (.pack (.loc cl)), some (.lit (.long (Int64.ofNat j))), some t]) →
      nth? μ cl = some (.record [".f0", ".f1"] [some copyLam, some (.loc env)]) →
      nth? μ env = some (.record [".f0"] [some (.loc ys)]) →
      nth? μ ys = some (.array cs) → cs.length ≤ j + total ns → j ≤ cs.length →
      cs.length < 2 ^ 63 → FilledTo j cs →
      Reaches μ (.app lfoldlCFn (.loc a)) (fun μ' e' =>
        ((∃ s, e' = .lit (.long s)) ∧ (∃ cs', nth? μ' ys = some (.array cs') ∧ Written cs') ∧
          ∀ M, SoundM R M μ → SoundM R M μ') ∨ Fault .error μ' e') := by
  intro ns
  induction ns with
  | nil =>
    intro μ t a j cs hl ha hcl henv hys hlen hjle hlt hfill
    cases hl with
    | nil hpB hp =>
      have hj : j = cs.length := by
        simp only [total] at hlen
        omega
      subst hj
      apply Reaches.step lfoldlCFn_call
      adv
      exact Reaches.done (.inl ⟨⟨_, rfl⟩, ⟨cs, hys, hfill.written⟩, fun _ h => h⟩)
  | cons n ns ih =>
    intro μ t a j cs hl ha hcl henv hys hlen hjle hlt hfill
    cases hl with
    | @cons p r _ _ _ x _ pv t _ _ c _ hpB hrB hxB hp hr hrec hi0 hc0 hi1 hc1 hx hcw hcn hl =>
      subst hcn
      have htv := hl.value
      haveI := hr.closedRef
      have hpv := hr.value
      simp only [total] at hlen
      have hay : a ≠ ys := ne_of_obj ha hys (fun e => by cases e)
      have hcy : cl ≠ ys := ne_of_obj hcl hys (fun e => by cases e)
      have hey : env ≠ ys := ne_of_obj henv hys (fun e => by cases e)
      have hpy : p ≠ ys := by omega
      have hry : r ≠ ys := by omega
      have hxy : x ≠ ys := by omega
      apply Reaches.typed; intro S0 hok0
      have hc63 := hok0.arr_lt hx
      apply Reaches.step lfoldlCFn_call
      adv
      refine Reaches.ctx
        (C := fun u => .app lfoldlCFn (.argCons ".f0" (.pack (.loc cl)) (.argCons ".f1"
          (.let_ u (.op2 (.arith .add .long) (.lit (.long (Int64.ofNat j))) (.alen (.loc x))))
          (.argCons ".f2" (.proj pv ".f1") .recNil))))
        ((EvalCtx.appR .fixfn).comp ((EvalCtx.argConsR ".f0" (.pack .loc)).comp
          ((EvalCtx.argConsL ".f1" _).comp (EvalCtx.let_ _))))
        (copy_runsV (R := R) (c := c) (cs := cs) (j := j) (x := x) (ys := ys) (by sto) (by sto)
          (by sto) hxy hcw hc63 hjle hlt hfill) ?_
      intro μ' e' hq
      rcases hq with ⟨rfl, hle, ⟨cs', hys', hlen', hfill'⟩, hfr, hsC⟩ | ⟨hq, _⟩
      · have ha' := hfr a _ hay (by sto)
        have hcl' := hfr cl _ hcy (by sto)
        have henv' := hfr env _ hey (by sto)
        have hrec' := hfr r _ hry (by sto)
        have hx' := hfr x _ hxy (by sto)
        have hl' : ListRowsV μ' B t ns :=
          hl.keep (fun l o hl h => hfr l o (by omega) (by sto))
        adv
        refine Reaches.imp (ih _ t _ (j + c.length) cs' (hl'.keep (fun l o hl h => by sto))
          ?_ ?_ ?_ ?_ ?_ ?_ ?_ ?_) ?_
        · rw [Int64.ofNat_add]; sto
        · sto
        · sto
        · sto
        · rw [hlen']; omega
        · rw [hlen']; exact hle
        · rw [hlen']; exact hlt
        · exact hfill'
        · intro μ2 e2 hq2
          rcases hq2 with ⟨hs2, hw2, hsS⟩ | hq2
          · refine .inl ⟨hs2, hw2, fun M h => hsS M ?_⟩
            have htok := cellsOk_nth _ _ _ (h.ok_rec hrec (fun _ e => by cases e)) hc1
            have h1 : SoundM R M μ' := hsC M (by snd)
            snd
          · exact .inr hq2
      · exact Reaches.done (.inr (Fault.appR .fixfn (Fault.argConsR (.pack .loc)
          (Fault.argConsL (Fault.let_ hq)))))

/-- What `alflatten` does with the sum of the lengths. -/
def alfRest (v : Term) : Term :=
  .let_ (.anew (.var 0))
    (.let_ (.app lfoldlCFn
        (.argCons ".f0" (.pack (.recCons ".f0" copyLam
            (.recCons ".f1" (.recCons ".f0" (.var 0) .recNil) .recNil)))
          (.argCons ".f1" (.lit (.long 0))
            (.argCons ".f2" (.proj v ".f0")
              .recNil))))
      (.var 1))

theorem alflattenFn_callv {μ : Store} {v : Term} (hv : Value v) [Closed v] :
    Step μ (.app alflattenFn v) μ
  (.let_ (.app lfoldlFn
      (.argCons ".f0" addLenLam
        (.argCons ".f1" (.lit (.long 0))
          (.argCons ".f2" (.proj v ".f0")
            .recNil))))
    (alfRest v)) := by
  have h : Step μ (.app alflattenFn v) μ _ := Step.betaFix hv
  simp only [unfolds] at h
  exact h

set_option maxHeartbeats 16000000 in
/--
`alflatten(xss)`, called with any record that has `xss` first, for `xss` a
list of arrays that each have every cell written: it runs to a new array with
every cell written and everything else in the store still written, or stops
with an error.
-/
theorem alflatten_fillsV {μ : Store} {v t : Term} {b j k0 : Nat} {ls : List String}
    {cs0 : Cells} {ns : List Nat} [Closed v] (hr : RecRef v b j)
    (hb : nth? μ b = some (.record ls cs0)) (hi : idx? (viewLabels ls j) ".f0" = some k0)
    (hc : nth? cs0 (k0 + j) = some (some t)) (hl : ListRowsV μ μ.length t ns) :
    Reaches μ (.let_ (.app lfoldlFn
        (.argCons ".f0" addLenLam
          (.argCons ".f1" (.lit (.long 0))
            (.argCons ".f2" (.proj v ".f0")
              .recNil))))
      (alfRest v)) (fun μ' e' =>
      (Value e' ∧ ∀ M, SoundM R M μ → e'.Ok R ∧ SoundM R M μ') ∨ Fault .error μ' e') := by
  have htv := hl.value
  have hadd : addLenLam.Ok R := addLenLam_ok
  have hcopy : copyFn.Ok R := by simp [Term.Ok, copyFn, copyFromFn, copyRangeFn]
  adv
  refine Reaches.let_ (lfoldlLen_runsV (R := R) (B := μ.length) ns _ t _ 0
    (hl.keep (fun l o _ h => by sto)) (by sto)) ?_
  intro μ1 e1 hq
  obtain ⟨rfl, hx1, hsL⟩ := hq
  rw [Int64.zero_add]
  have hl1 : ListRowsV μ1 μ.length t ns := hl.keep (fun l o _ h => hx1.nth (by sto))
  have hb1 : nth? μ1 b = some (.record ls cs0) := hx1.nth (by sto)
  have hlen1 : μ.length ≤ μ1.length := by
    have h2 := hx1.length_le
    simp only [List.length_append, List.length_cons, List.length_nil] at h2
    omega
  unfold alfRest
  by_cases hneg : (Int64.ofNat (total ns)).toInt < 0
  · adv
    exact Reaches.done (.inr (Fault.let_ (Fault.newNegative hneg)))
  have hn0 : 0 ≤ (Int64.ofNat (total ns)).toInt := by omega
  have hNle := int64_ofNat_le (total ns) hn0
  have hN63 : (Int64.ofNat (total ns)).toInt.toNat < 2 ^ 63 := by
    have := Int64.toInt_lt (Int64.ofNat (total ns)); omega
  adv
  refine Reaches.let_ (lfoldlCopy_runsV (R := R) (B := μ.length) (ys := μ1.length) (cl := _)
    (env := _) hlen1 ns _ t _ 0 (List.replicate (Int64.ofNat (total ns)).toInt.toNat none)
    (hl1.keep (fun l o _ h => by sto)) (by sto) (by sto) (by sto) (by sto)
    (by rw [List.length_replicate]; omega) (Nat.zero_le _)
    (by rw [List.length_replicate]; exact hN63) (FilledTo.new _)) ?_
  intro μ' e' hq
  rcases hq with ⟨⟨s, rfl⟩, ⟨cs, hrr, hw⟩, hsC⟩ | hq
  · adv
    refine Reaches.done (.inl ⟨.loc, fun M h => ⟨trivial, ?_⟩⟩)
    have htok : t.Ok R := cellsOk_nth _ _ _ (h.ok_rec hb (fun _ e => by cases e)) hc
    have h1 : SoundM R M μ1 := hsL M (by snd)
    have h2 : SoundM R (Marked M μ1.length) μ' := hsC (Marked M μ1.length) (by snd)
    exact h2.done hrr hw
  · exact Reaches.done (.inr (Fault.let_ hq))

/-!
## A walk that ends
-/

theorem addLenLam_arg {S Γ : Ctx} {X Y C : Ty}
    (h : HasType S Γ addLenLam (.fn (.record (.rowCons ".f0" X (.rowCons ".f1" Y .rowNil))) C)) :
    ∃ A, Y = .arr A := by
  cases h with
  | lam hb =>
    cases hb with
    | let_ _ h1 =>
      cases h1 with
      | let_ hp1 h2 =>
        cases h2 with
        | op2 hsig _ hal =>
          cases hal with
          | alen hv0 =>
            cases hv0 with
            | var hl0 =>
              cases hl0
              cases hp1 with
              | proj hv1 hf1 =>
                cases hv1 with
                | var hl1 =>
                  cases hl1
                  simp [Ty.field?] at hf1
                  exact ⟨_, hf1⟩

set_option maxHeartbeats 16000000 in
/--
**A walk that ends was of a list of arrays.** If
`lfoldl(\s xs.s+length(xs), s, xss)` comes to a value, `xss` is a list of
arrays that each have every cell written, in the store the walk started from
or any that one extends.
-/
theorem lfoldlLen_ends {S0 : Ctx} {μ0 : Store} (hok0 : StoreOk S0 μ0) (hμ0 : SoundM R T μ0)
    (hfr0 : Framed T μ0) :
    ∀ (k : Nat) (μ : Store) (a : Nat) (s : Int64) (t : Term) (S : Ctx) (A : Ty) (μ' : Store)
      (w : Term), Ext μ0 μ → t.Clean (fun l => μ0.length ≤ l) → t.Clean T →
      nth? μ a = some (.record [".f0", ".f1", ".f2"]
        [some addLenLam, some (.lit (.long s)), some t]) →
      StoreOk S μ → SoundM R T μ → HasType S [] (.app lfoldlFn (.loc a)) A →
      StepsN k μ (.app lfoldlFn (.loc a)) μ' w → Value w →
      ∃ ns, ListRowsV μ0 μ0.length t ns := by
  intro k
  induction k using Nat.strongRecOn with
  | _ k ih =>
    intro μ a s t S A μ' w hext0 htc htcT ha hok hμ ht hrun hw
    have hadd : addLenLam.Ok R := addLenLam_ok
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
    have hpT : ¬ T p := htcT
    obtain ⟨o0, ho0⟩ := nth?_of_lt μ0 p hp0
    have ho0' := hext0.nth ho0
    rw [hp] at ho0'
    cases ho0'
    by_cases hl0 : l = ".f0"
    · subst hl0
      exact ⟨[], .nil hp0 ho0⟩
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
      -- the cell is a record, read for its array and for the rest of the list
      obtain ⟨⟨A2, hpf0⟩, B1, hpf1⟩ : (∃ A2, HasType S4 [] (.proj pv ".f0") (.arr A2)) ∧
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
                | app hfun hargs =>
                  cases hargs with
                  | argCons _ h3 =>
                    cases h3 with
                    | argCons hpf0 hnil =>
                      cases hnil
                      obtain ⟨Sf, _, hft⟩ :=
                        preservation (.projRead .loc ha rfl rfl) hok4 hfun
                      obtain ⟨A2, rfl⟩ := addLenLam_arg hft
                      exact ⟨⟨_, hpf0⟩, _, hpf1⟩
      obtain ⟨r, j, ls, rcs, i0, xv, hr, hrec, hi0, hc0, hxv, Sx, hokx, hxt⟩ :=
        proj_reads hok4 hpvv hpf0 hμ
      obtain ⟨r', j', ls', cs', i1, t', hr', hrec', hi1, hc1, ht'v, _⟩ :=
        proj_reads hok4 hpvv hpf1 hμ
      obtain ⟨rfl, rfl⟩ := hr.same hr'
      rw [hrec] at hrec'
      cases hrec'
      -- the cell, its array and the rest of the list are in the store the walk started from
      have hpvc : pv.Clean (fun l => μ0.length ≤ l) := hok0.closed ho0
      have hpvT : pv.Clean T := hfr0.clean p _ hpT ho0
      have hr0 : r < μ0.length := Nat.lt_of_not_le (hr.clean hpvc)
      have hrT : ¬ T r := hr.clean hpvT
      obtain ⟨o1, ho1⟩ := nth?_of_lt μ0 r hr0
      have ho1' := hext0.nth ho1
      rw [hrec] at ho1'
      cases ho1'
      have hcc0 : CellsClean (fun l => μ0.length ≤ l) rcs := hok0.closed ho1
      have hccT : CellsClean T rcs := hfr0.clean r _ hrT ho1
      have htc' : t'.Clean (fun l => μ0.length ≤ l) := hcc0 t' (nth?_mem _ _ _ hc1)
      have htcT' : t'.Clean T := hccT t' (nth?_mem _ _ _ hc1)
      obtain ⟨x, rfl, hxl⟩ := canon_arr hxv hxt
      have hx0 : x < μ0.length := Nat.lt_of_not_le (hcc0 (.loc x) (nth?_mem _ _ _ hc0))
      have hxT : ¬ T x := hccT (.loc x) (nth?_mem _ _ _ hc0)
      obtain ⟨o2, ho2⟩ := nth?_of_lt μ0 x hx0
      have ho2' := hext0.nth ho2
      obtain ⟨c, rfl⟩ : ∃ c, o2 = .array c := by
        cases hokx.2 _ _ _ ho2' hxl with
        | array _ _ => exact ⟨_, rfl⟩
      have hcw : Written c := cellsOk_written _ (hμ0.ok_of ho2 hxT)
      have hcs := hμ.ok_rec hrec (fun _ e => by cases e)
      have htok : t'.Ok R := cellsOk_nth _ _ _ hcs hc1
      -- on to the call of `lfoldl` on the rest
      have hseg : ∃ μ1 a1, Steps μ (lfNext a pv) μ1 (.app lfoldlFn (.loc a1)) ∧
          nth? μ1 a1 = some (.record [".f0", ".f1", ".f2"]
            [some addLenLam, some (.lit (.long (s + Int64.ofNat c.length))), some t']) ∧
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
      obtain ⟨ns, hn⟩ := ih k5 (by omega) μ1 a1 (s + Int64.ofNat c.length) t' S5 A μ' w
        (hext0.trans hext1) htc' htcT' ha1 hok5 hμ1 ht5 hrun5 hw
      exact ⟨c.length :: ns, .cons hp0 hr0 hx0 ho0 hr ho1 hi0 hc0 hi1 hc1 ho2 hcw rfl hn⟩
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
## `alflatten`
-/

set_option maxHeartbeats 8000000 in
/--
`alflatten` fills what it allocates, whatever list it is handed: given that
every function of the registry does on shorter runs. Of a list that has no
end it never comes back, and never allocates.
-/
theorem alflatten_FillsOwnRec (hR : ClosedFns R) : FillsOwnRec R alflattenFn := by
  intro NN hrec T μ v S A hμ hfr hvok hcl hv hok ht m μ' e' hm h'
  cases ht with
  | app hf ha =>
    haveI : Closed v := ha.closedTm
    have hp : ∃ A0, HasType S [] (.proj v ".f0") A0 := by
      have hf' := hf
      unfold alflattenFn at hf'
      cases hf' with
      | fixfn hbody =>
        cases hbody with
        | let_ h1 _ =>
          cases h1 with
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
    have hbT : ¬ T b := hr.clean hcl
    have htcl : t.Clean (fun l => μ.length ≤ l) :=
      (hok.closed hb : CellsClean _ _) t (nth?_mem _ _ _ hc0)
    have htcT : t.Clean T := (hfr.clean b _ hbT hb : CellsClean T cs0) t (nth?_mem _ _ _ hc0)
    have htok : t.Ok R := cellsOk_nth _ _ _ (hμ.ok_rec hb (fun _ e => by cases e)) hc0
    have hadd : addLenLam.Ok R := addLenLam_ok
    cases h' with
    | refl =>
      exact ⟨fun hq => hq.no_step (alflattenFn_callv hv), fun hv' => by cases hv'⟩
    | @step m0 _ _ _ _ _ _ hs0 rest =>
      obtain ⟨rfl, rfl⟩ := (alflattenFn_callv hv).det hs0
      obtain ⟨S1, hok1, ht1⟩ :=
        (Steps.step (alflattenFn_callv hv) .refl).preserves hok (.app hf ha)
      by_cases hfin : ∃ ns, ListRowsV μ μ.length t ns
      · -- a list of arrays: both walks end
        obtain ⟨ns, hl⟩ := hfin
        obtain ⟨μf, ef, hrun, hq⟩ := alflatten_fillsV (R := R) hr hb hi0 hc0 hl S1 A hok1 ht1
        rcases hq with ⟨hvf, hs⟩ | hq
        · obtain ⟨hokf, hsf⟩ := hs T hμ
          exact fills_of_run hrun (.inl ⟨hvf, hokf, hsf⟩) μ' e' rest.steps
        · exact fills_of_run hrun (.inr ⟨.error, hq, by simp⟩) μ' e' rest.steps
      · -- no end: the run is in the first walk
        have EC := EvalCtx.let_ (alfRest v)
        have hlc : lfoldlFn.Clean T := by simp [lfoldlFn, Term.Clean]
        have hac : addLenLam.Clean T := by simp [Term.Clean]
        have hclean : (Term.app lfoldlFn (.argCons ".f0" addLenLam
            (.argCons ".f1" (.lit (.long 0)) (.argCons ".f2" (.proj v ".f0") .recNil)))).Clean T :=
          ⟨hlc, hac, trivial, hcl, trivial⟩
        have hokt : (Term.app lfoldlFn (.argCons ".f0" addLenLam
            (.argCons ".f1" (.lit (.long 0)) (.argCons ".f2" (.proj v ".f0") .recNil)))).Ok R :=
          (.inl ⟨lfoldlFn_ok, hadd, trivial, hvok, trivial⟩)
        rcases ok_call hR (fun G hG => hrec m0 (by omega) G hG) EC hfr
            (t0 := .app lfoldlFn (.argCons ".f0" addLenLam
              (.argCons ".f1" (.lit (.long 0)) (.argCons ".f2" (.proj v ".f0") .recNil))))
            hclean hokt hμ hok1 ht1 rest with ⟨hnf, hnv⟩ | ⟨j1, μv, w, Sv, _, hw, hcb, _⟩
        · exact ⟨hnf, fun hv' => (hnv hv').elim⟩
        · exfalso
          obtain ⟨B, htL⟩ := EC.typed ht1
          have hseg : ∃ μa a, Steps μ (.app lfoldlFn (.argCons ".f0" addLenLam
                (.argCons ".f1" (.lit (.long 0)) (.argCons ".f2" (.proj v ".f0") .recNil))))
                μa (.app lfoldlFn (.loc a)) ∧
              nth? μa a = some (.record [".f0", ".f1", ".f2"]
                [some addLenLam, some (.lit (.long 0)), some t]) ∧
              Ext μ μa ∧ SoundM R T μa := by
            refine ⟨?store, ?args, ?run, ?g1, ?g2, ?g3⟩
            case run =>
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
          exact hfin (lfoldlLen_ends hok hμ hfr k5 μa a 0 t Sa B μv w hexta htcl htcT haa hoka
            hμa hta hrun5 hw)

end HobbesCore
