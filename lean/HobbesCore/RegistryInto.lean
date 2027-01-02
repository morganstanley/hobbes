/-
`convert`, `flip` and the like at a record, among the functions of the
registry.

    newInto s = do { z = newPrim(); into(s, z); return z }
    into s r = do { recordHeadValue(r) <- E(s); into(s, recordTail(r)); }

(`newInto`, `intoFn`: `HobbesCore/FillTail.lean`.) The record is made with
`newPrim`, so nothing is written to it, and the chain writes it a member at a
time. The code for a member's value, `E`, is not the chain's: at `flip` it is
`map`, and at `convert` whatever converts a member of that type. It runs with
the record part written.

That code cannot reach the record (`Frame.lean`), so its run is one from a
store that is written but for what it cannot reach, which
`HobbesCore/Unreached.lean` has the theorem of (`ok_call_out`). So where the
code for each member's value is `Ok R`, the chain fills what it allocates in
the sense of `HobbesCore/Programs.lean`: `newInto_FillsOwnRec`.

The code for a member's value is given here by what it puts around the source
(`Wrap`): a member of it, an operator, a function called with it, or a
function called with another function and it. The functions are closed terms
that are `Ok` with the registry. `intoFam` is the family, and the rest of the
file is what `HobbesCore/Filling.lean` asks of a function of the registry.
-/
import HobbesCore.Unreached
import HobbesCore.RegistryFixed
import HobbesCore.FillNested

namespace HobbesCore

variable {R : Term → Prop} {T : Nat → Prop}

theorem RecRef.okR {v : Term} {a k : Nat} (h : RecRef v a k) : v.Ok R := by
  induction h with
  | loc => trivial
  | tail _ ih => exact ih

/-- What is outside the marked addresses is written, where the object left out is marked. -/
theorem SoundBut.okOut {T0 : Nat → Prop} {μ : Store} {r : Nat} (hμ : SoundBut R T0 r μ)
    (hsub : ∀ l, T0 l → T l) (hr : T r) : OkOut R T μ :=
  fun l o hT hl => (hμ.1 l o hl (fun e => hT (e ▸ hr))).1 (fun h => hT (hsub l h))

/--
After a run that left the marked objects as they were, and what is outside
them written: the store is as it was said to be, but for the object left out.
-/
theorem SoundBut.restore {T0 : Nat → Prop} {μ μv : Store} {r : Nat} (hμ : SoundBut R T0 r μ)
    (hv : OkOut R T μv) (heq : ∀ l, T l → nth? μv l = nth? μ l) (hlen : μ.length ≤ μv.length) :
    SoundBut R T0 r μv := by
  refine ⟨fun l o hl hne => ?_, fun l h => Nat.lt_of_lt_of_le (hμ.2 l h) hlen⟩
  by_cases hT : T l
  · rw [heq l hT] at hl
    exact hμ.1 l o hl hne
  · have := hv l o hT hl
    exact ⟨fun _ => this, fun _ => .inl this⟩

/--
The arguments handed on are made (`tailArgs_steps`), with the objects that are
added and what is `Ok R` of them.
-/
theorem tailArgs_run {μ : Store} {a : Nat} {sv zv : Term} (tup : Src) (rest : Members)
    (ha : nth? μ a = some (.record [".f0", ".f1"] [some sv, some zv]))
    (hsv : Value sv) (hzv : Value zv) :
    ∃ sv' zv', Steps μ (tailArgs tup rest (.loc a))
        (((μ ++ [Obj.record [] []]) ++ [Obj.record [".f1"] [some zv']]) ++
          [Obj.record [".f0", ".f1"] [some sv', some zv']])
        (.loc ((μ ++ [Obj.record [] []]) ++ [Obj.record [".f1"] [some zv']]).length) ∧
      Value sv' ∧ (∀ T : Nat → Prop, sv.Clean T → sv'.Clean T) ∧ (sv.Ok R → sv'.Ok R) ∧
      Value zv' ∧ (rest ≠ [] → zv' = .rtail zv) ∧ (zv.Ok R → zv'.Ok R) := by
  have i0 : idx? [".f0", ".f1"] ".f0" = some 0 := by simp [idx?]
  have i1 : idx? [".f0", ".f1"] ".f1" = some 1 := by simp [idx?]
  obtain ⟨sv', hsv', hsc, hso, hs⟩ : ∃ sv', Value sv' ∧
      (∀ T : Nat → Prop, sv.Clean T → sv'.Clean T) ∧ (sv.Ok R → sv'.Ok R) ∧
      Steps μ (srcArg tup rest (.loc a)) μ sv' := by
    cases tup with
    | byName => exact ⟨sv, hsv, fun _ h => h, fun h => h, .step (.projRead .loc ha i0 rfl) .refl⟩
    | inOrder =>
      cases rest with
      | nil =>
        exact ⟨.lit .unit, .lit, fun _ _ => trivial, fun _ => trivial,
          .step (.let_ (.projRead .loc ha i0 rfl)) (.step (.letV hsv) .refl)⟩
      | cons p rest =>
        exact ⟨.rtail sv, .rtail hsv, fun _ h => h, fun h => h,
          .step (.rtail (.projRead .loc ha i0 rfl)) .refl⟩
    | inOrderPast =>
      exact ⟨.rtail sv, .rtail hsv, fun _ h => h, fun h => h,
        .step (.rtail (.projRead .loc ha i0 rfl)) .refl⟩
  obtain ⟨zv', hzv', hne, hzo, hz⟩ : ∃ zv', Value zv' ∧ (rest ≠ [] → zv' = .rtail zv) ∧
      (zv.Ok R → zv'.Ok R) ∧ Steps μ (tailArg rest (.loc a)) μ zv' := by
    cases rest with
    | nil =>
      exact ⟨.lit .unit, .lit, fun h => (h rfl).elim, fun _ => trivial,
        .step (.let_ (.projRead .loc ha i1 rfl)) (.step (.letV hzv) .refl)⟩
    | cons p rest =>
      exact ⟨.rtail zv, .rtail hzv, fun _ => rfl, fun h => h,
        .step (.rtail (.projRead .loc ha i1 rfl)) .refl⟩
  have h1 : Steps μ (tailArgs tup rest (.loc a)) μ
      (.argCons ".f0" sv' (.argCons ".f1" (tailArg rest (.loc a)) .recNil)) :=
    (EvalCtx.argConsL ".f0" _).steps hs
  have h2 : Steps μ (.argCons ".f0" sv' (.argCons ".f1" (tailArg rest (.loc a)) .recNil)) μ
      (.argCons ".f0" sv' (.argCons ".f1" zv' .recNil)) :=
    ((EvalCtx.argConsR ".f0" hsv').comp (EvalCtx.argConsL ".f1" .recNil)).steps hz
  have h3 : Steps μ (.argCons ".f0" sv' (.argCons ".f1" zv' .recNil))
      (((μ ++ [Obj.record [] []]) ++ [Obj.record [".f1"] [some zv']]) ++
        [Obj.record [".f0", ".f1"] [some sv', some zv']])
      (.loc ((μ ++ [Obj.record [] []]) ++ [Obj.record [".f1"] [some zv']]).length) :=
    .step (.argConsR hsv' (.argConsR hzv' .mkRecNil))
      (.step (.argConsR hsv' (.mkArgCons hzv' .loc (nth?_append_length _ _)))
        (.step (.mkArgCons hsv' .loc (nth?_append_length _ _)) .refl))
  exact ⟨sv', zv', (h1.trans h2).trans h3, hsv', hsc, hso, hzv', hne, hzo⟩

set_option maxHeartbeats 1000000 in
/--
The chain, called with a source that is `Ok R` and the record `r` from its
member `k` on, where the members before `k` are written with values that are
`Ok R`, nothing has been written to the rest, and the store is as it should be
but for `r`. Given that every function of the registry fills what it allocates
on the runs of fewer than `NN` steps, a run of fewer than `NN` steps is never
about to read what was not written, and if it has come to a value every member
of `r` is written, and the store is still as it should be but for `r`.
-/
theorem intoFn_fillsOwn (hR : ClosedFns R) {tup : Bool} {r : Nat} {ls : List String} {NN : Nat}
    {T0 : Nat → Prop} (hrec : ∀ m, m < NN → ∀ G, R G → FillsOwnN R m G) :
    ∀ (ms : Members) (k : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty)
      (sv zv : Term) (cs : Cells),
      AllAround ms → (∀ p, p ∈ ms → ∀ t : Term, t.Ok R → (p.2 t).Ok R) →
      nth? μ a = some (.record [".f0", ".f1"] [some sv, some zv]) →
      Value sv → sv.Clean T → sv.Ok R → (ms ≠ [] → RecRef zv r k) → Value zv → zv.Ok R →
      nth? μ r = some (.record ls cs) → a ≠ r →
      FilledTo k cs → cs.length = k + ms.length → Heads ls k ms →
      Framed T μ → T r → T a → (∀ l, T0 l → T l) → SoundBut R T0 r μ → cellsOpt R cs →
      StoreOk S μ → HasType S [] (.app (intoFn tup ms) (.loc a)) A →
      ∀ (m : Nat) (μ' : Store) (e' : Term), m < NN →
        StepsN m μ (.app (intoFn tup ms) (.loc a)) μ' e' →
        ¬ Fault .unwritten μ' e' ∧
        (Value e' → e' = .lit .unit ∧ ∃ cs', nth? μ' r = some (.record ls cs') ∧
          cellsOk R cs' ∧ SoundBut R T0 r μ')
  | [], k, T, μ, a, S, A, sv, zv, cs, _, _, _, _, _, _, _, _, _, hr, _, hfill, hlen, _, _, _, _,
      _, hsb, hopt, _, _ => by
    intro m μ' e' _ h'
    have hseg : Steps μ (.app (intoFn tup []) (.loc a)) μ (.lit .unit) :=
      .step (.betaFix .loc) .refl
    rcases StepsN.past hseg h' with ⟨μ2, e2, hst⟩ | ⟨m', _, h2⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    · obtain ⟨rfl, rfl⟩ := h2.of_value .lit
      exact ⟨fun hq => Value.lit.no_fault hq, fun _ => ⟨rfl, cs, hr,
        cellsOk_of_written cs hopt (fun i hi => hfill.1 i (by simpa [hlen] using hi)), hsb⟩⟩
  | (l, E) :: rest, k, T, μ, a, S, A, sv, zv, cs, hall, hmok, ha, hsv, hsvT, hsvok, hzr, hzv,
      hzvok, hr, har, hfill, hlen, hheads, hfr, hTr, hTa, hsub, hsb, hopt, hok, ht => by
    intro m μ' e' hm h'
    have hE := hall (l, E) List.mem_cons_self
    have hEok := hmok (l, E) List.mem_cons_self
    have hrest : AllAround rest := fun p hp => hall p (List.mem_cons_of_mem _ hp)
    have hmok' : ∀ p, p ∈ rest → ∀ t : Term, t.Ok R → (p.2 t).Ok R :=
      fun p hp => hmok p (List.mem_cons_of_mem _ hp)
    have hrr : RecRef zv r k := hzr (by simp)
    obtain ⟨hk, hheads'⟩ := hheads
    have i0 : idx? [".f0", ".f1"] ".f0" = some 0 := by simp [idx?]
    have i1 : idx? [".f0", ".f1"] ".f1" = some 1 := by simp [idx?]
    -- the function is called, and reads the record and the source from its arguments
    obtain ⟨Rst, hRdef⟩ : ∃ Rst, Rst =
        Term.let_ (.app (intoFn tup rest) (tailArgs tup rest (.loc a))) (.lit .unit) := ⟨_, rfl⟩
    have EC : EvalCtx (fun t => Term.let_ (.rset zv l t) Rst) :=
      (EvalCtx.let_ Rst).comp (EvalCtx.rsetV l hzv)
    have hseg : Steps μ (.app (intoFn tup ((l, E) :: rest)) (.loc a)) μ
        (.let_ (.rset zv l (E sv)) Rst) := by
      refine .step (intoFn_call hE hrest) ?_
      rw [intoBody, ← hRdef]
      exact .step (.let_ (.rsetE (.projRead .loc ha i1 rfl)))
        (.step (EC.step (hE.ctx.step (.projRead .loc ha i0 rfl))) .refl)
    obtain ⟨S2, hok2, ht2⟩ := hseg.preserves hok ht
    obtain ⟨B0, ht0⟩ := EC.typed ht2
    rcases StepsN.past hseg h' with ⟨μ2, e2, hst⟩ | ⟨m1, hm1, h1⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    -- the code for the member's value runs, and cannot reach the record or the arguments
    rcases ok_call_out hR (fun G hG => hrec m1 (by omega) G hG) EC hfr (t0 := E sv)
        (hE.clean T sv hsvT) (hEok sv hsvok) (hsb.okOut hsub hTr) hok2 ht2 h1 with
      ⟨hnf, hnv⟩ | ⟨j, μv, w, Sv, hj, hw, hcb, hrest', hwc, hwok, hsv', hfrv, heq, hokv, htv⟩
    · exact ⟨hnf, fun hv => (hnv hv).elim⟩
    have hrv : nth? μv r = some (.record ls cs) := by rw [heq r hTr]; exact hr
    have hav : nth? μv a = some (.record [".f0", ".f1"] [some sv, some zv]) := by
      rw [heq a hTa]; exact ha
    have hklt : k < cs.length := by rw [hlen]; simp
    have hnone : nth? cs (0 + k) = some none := by
      rw [Nat.zero_add]; exact hfill.2 k (Nat.le_refl _) hklt
    obtain ⟨B, hwB⟩ : ∃ B, HasType Sv [] w B := by
      cases htv with
      | let_ he _ => cases he with
        | rset _ _ hv => exact ⟨_, hv⟩
    obtain ⟨μ1, w', hcopy, hext⟩ := copy_blank hokv hw hwB
    have hsbv : SoundBut R T0 r μv := hsb.restore hsv' heq (hcb.length_le hok2 ht0)
    obtain ⟨hout1, hw'ok⟩ :=
      hcopy.out hsv' hfrv (.cons_none .nil) (.cons_some hwc .nil) ⟨hwok, trivial⟩
    have hsb1 : SoundBut R T0 r μ1 :=
      hsbv.restore hout1 (fun l hl => hext.nth_eq (hfrv.bound l hl)) hext.length_le
    have hRs : Rst.subst0 (.lit .unit) = Rst := by
      rw [hRdef]
      show Term.let_ (.app ((intoFn tup rest).subst _) ((tailArgs tup rest (.loc a)).subst _))
        (.lit .unit) = _
      rw [intoFn_subst tup rest hrest, tailArgs_subst]
      rfl
    -- the member is written
    have hseg3 : Steps μv (.let_ (.rset zv l w) Rst) (setCell μ1 r (0 + k) (some w')) Rst := by
      refine .step (.let_ (.projWrite hw hrr hrv hk hnone hcopy)) (.step (.letV .lit) ?_)
      rw [hRs]
      exact .refl
    rw [Nat.zero_add] at hseg3
    have hsvN : sv.Clean (fun l => μv.length ≤ l) :=
      hokv.cell_closed hav List.mem_cons_self
    have hfr3 := Framed.mark_written (k := k) (c := some w') hfrv hokv hTr hext Ext.refl
    have hr1 : nth? μ1 r = some (.record ls cs) := by
      rw [hext.nth_eq (nth?_lt _ _ _ hrv)]; exact hrv
    have hr3 : nth? (setCell μ1 r k (some w')) r = some (.record ls (setNth cs k (some w'))) :=
      nth?_setCell_record hr1
    have ha3 : nth? (setCell μ1 r k (some w')) a =
        some (.record [".f0", ".f1"] [some sv, some zv]) := by
      rw [nth?_setCell_ne har, hext.nth_eq (nth?_lt _ _ _ hav)]; exact hav
    have hlen3 : μv.length ≤ (setCell μ1 r k (some w')).length := by
      rw [length_setCell]; exact hext.length_le
    have hsb3 : SoundBut R T0 r (setCell μ1 r k (some w')) := hsb1.setCell
    generalize setCell μ1 r k (some w') = μ3 at hseg3 hfr3 hr3 ha3 hlen3 hsb3
    obtain ⟨S3, hok3, ht3⟩ := hseg3.preserves hokv htv
    rcases StepsN.past hseg3 hrest' with ⟨μ2, e2, hst⟩ | ⟨m3, hm3, h3⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    -- the arguments for the rest of the chain are made
    obtain ⟨sv', zv', hargs, hsvv', hsc, hsok', hzv', hzne, hzok'⟩ :=
      tailArgs_run (R := R) tup rest ha3 hsv hzv
    obtain ⟨μ4, hμ4⟩ : ∃ μ4, μ4 = ((μ3 ++ [Obj.record [] []]) ++
        [Obj.record [".f1"] [some zv']]) ++ [Obj.record [".f0", ".f1"] [some sv', some zv']] :=
      ⟨_, rfl⟩
    obtain ⟨a', haDef⟩ : ∃ a', a' = ((μ3 ++ [Obj.record [] []]) ++
        [Obj.record [".f1"] [some zv']]).length := ⟨_, rfl⟩
    have ha4 : nth? μ4 a' = some (.record [".f0", ".f1"] [some sv', some zv']) := by
      rw [hμ4, haDef]; exact nth?_append_length _ _
    have hext4 : Ext μ3 μ4 :=
      ⟨[Obj.record [] [], Obj.record [".f1"] [some zv'],
        Obj.record [".f0", ".f1"] [some sv', some zv']], by rw [hμ4]; simp⟩
    have hlen4 : μ3.length ≤ a' := by rw [haDef]; simp
    have hsb4 : SoundBut R T0 r μ4 := by
      rw [hμ4]
      exact ((hsb3.alloc (o := .record [] []) trivial).alloc (o := .record [".f1"] [some zv'])
        ⟨hzok' hzvok, trivial⟩).alloc (o := .record [".f0", ".f1"] [some sv', some zv'])
        ⟨hsok' hsvok, hzok' hzvok, trivial⟩
    rw [← hμ4, ← haDef] at hargs
    have EC4 : EvalCtx (fun t => Term.let_ (.app (intoFn tup rest) t) (.lit .unit)) :=
      (EvalCtx.let_ _).comp (EvalCtx.appR (intoFn_value tup rest))
    have hseg4 : Steps μ3 Rst μ4 (.let_ (.app (intoFn tup rest) (.loc a')) (.lit .unit)) := by
      rw [hRdef]; exact EC4.steps hargs
    obtain ⟨S4, hok4, ht4⟩ := hseg4.preserves hok3 ht3
    rcases StepsN.past hseg4 h3 with ⟨μ2, e2, hst⟩ | ⟨m4, hm4, h4⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    have hfr4 := Framed.mark hfr3 hok3 hext4.length_le (fun l hl _ => hext4.nth_eq hl)
    obtain ⟨B4, ht4i⟩ := (EvalCtx.let_ (.lit .unit)).typed ht4
    have hrlt : r < μ3.length := nth?_lt _ _ _ hr3
    have IH := intoFn_fillsOwn hR hrec (tup := tup) rest (k + 1) _ μ4 a' S4 B4 sv' zv'
      (setNth cs k (some w')) hrest hmok' ha4 hsvv'
      (hsc _ (Term.Clean.or sv (Term.Clean.or sv hsvT (Term.Clean.mono (fun _ h => h.1) sv hsvN))
        (Term.Clean.mono (fun _ h => Nat.le_trans hlen3 h.1) sv hsvN)))
      (hsok' hsvok)
      (fun h => by rw [hzne h]; exact .tail hrr) hzv' (hzok' hzvok) (hext4.nth hr3)
      (fun e => by rw [e] at hlen4; exact Nat.lt_irrefl _ (Nat.lt_of_lt_of_le hrlt hlen4))
      (hfill.set hklt w')
      (by rw [length_setNth, hlen]; simp; omega) hheads' hfr4 (.inl (.inl hTr))
      (.inr ⟨hlen4, nth?_lt _ _ _ ha4⟩) (fun l h => .inl (.inl (hsub l h))) hsb4
      (cellsOpt_setNth cs k w' hopt hw'ok.1) hok4 ht4i
    rcases StepsN.focus (C := fun t => Term.let_ t (.lit .unit)) (EvalCtx.let_ (.lit .unit)) hok4
        ht4 h4 with ⟨t', rfl, hrun, hnv⟩ | ⟨j5, μ5, w5, hj5, hw5, hcb5, hrest5⟩
    · have hf := (IH m4 μ' t' (by omega) hrun).1
      obtain ⟨S5, hok5, ht5⟩ := hrun.steps.preserves hok4 ht4i
      have hC5 := EvalCtx.let_ (.lit .unit)
      rcases progress hok5 ht5 with hv | ⟨μ1', t1, hst⟩ | ⟨q, hq⟩
      · exact (hnv hv).elim
      · exact ⟨fun hq => hq.no_step (hC5.step hst), fun hv => (hv.no_step (hC5.step hst)).elim⟩
      · refine ⟨fun hq' => ?_, fun hv => (hv.no_fault (hC5.fault hq)).elim⟩
        have := (hC5.fault hq).kind_unique hq'
        subst this
        exact hf hq
    · obtain ⟨rfl, cs5, hr5, hok5, hsb5⟩ := (IH j5 μ5 w5 (by omega) hcb5).2 hw5
      have hseg6 : Steps μ5 (.let_ (.lit .unit) (.lit .unit)) μ5 (.lit .unit) :=
        .step (.letV .lit) .refl
      rcases StepsN.past hseg6 hrest5 with ⟨μ2, e2, hst⟩ | ⟨m6, _, h6⟩
      · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
      · obtain ⟨rfl, rfl⟩ := h6.of_value .lit
        exact ⟨fun hq => Value.lit.no_fault hq, fun _ => ⟨rfl, cs5, hr5, hok5, hsb5⟩⟩

set_option maxHeartbeats 1000000 in
/--
`newInto` fills what it allocates, where the code for each member's value is
`Ok R` at a source that is: given that every function of the registry does on
the runs of fewer steps, a call of it with a source that is `Ok R`, from a
store where everything is written, is never about to read what was not
written, and where it comes to a value the store is one where everything is
written: the new record with it.
-/
theorem newInto_FillsOwnRec (hR : ClosedFns R) {tup : Bool} {ls : List String} {ms : Members}
    (hall : AllAround ms) (hmok : ∀ p, p ∈ ms → ∀ t : Term, t.Ok R → (p.2 t).Ok R)
    (hheads : Heads ls 0 ms) (hlen : ls.length = ms.length) :
    FillsOwnRec R (newInto tup ls ms) := by
  intro NN hrec T μ v S A hμ hfr _ hcl hv hok ht m μ' e' hm h'
  cases ht with
  | app hf ha =>
    haveI : Closed v := ha.closedTm
    have hp : ∃ A0, HasType S [] (.proj v ".f0") A0 := by
      have hf' := hf
      unfold newInto at hf'
      cases hf' with
      | fixfn hbody =>
        cases hbody with
        | let_ _ h2 =>
          cases h2 with
          | let_ happ _ =>
            cases happ with
            | app _ harg =>
              cases harg with
              | argCons h0 _ =>
                cases h0 with
                | proj hvar hfld =>
                  cases hvar with
                  | var hl =>
                    cases hl
                    exact ⟨_, .proj ha hfld⟩
    obtain ⟨A0, hp0⟩ := hp
    obtain ⟨b, j, ls0, cs0, k0, sv, hrr, hb, hi0, hc0, hsv, _⟩ := proj_reads hok hv hp0 hμ
    have hbT : ¬ T b := hrr.clean hcl
    have hsvok : sv.Ok R := cellsOk_nth _ _ _ (hμ.ok_rec hb (fun _ h => by cases h)) hc0
    have hsvT : sv.Clean T := (hfr.clean b _ hbT hb : CellsClean T cs0) sv (nth?_mem _ _ _ hc0)
    have hsvN : sv.Clean (fun l => μ.length ≤ l) :=
      (hok.closed hb : CellsClean _ _) sv (nth?_mem _ _ _ hc0)
    obtain ⟨μ1, hμ1⟩ : ∃ μ1, μ1 = μ ++ [Obj.record ls (List.replicate ls.length none)] := ⟨_, rfl⟩
    have hr1 : nth? μ1 μ.length = some (.record ls (List.replicate ls.length none)) := by
      rw [hμ1]; exact nth?_append_length _ _
    have hb1 : nth? μ1 b = some (.record ls0 cs0) := by
      rw [hμ1]; exact nth?_append_left _ _ _ _ hb
    have e0 : (Term.let_ (.let_ (.lit .unit) (.rnew ls))
        (.let_ (.app (intoFn tup ms)
            (.argCons ".f0" (.proj (.var 1) ".f0") (.argCons ".f1" (.var 0) .recNil)))
          (.var 1))).subst (instTm2 v (newInto tup ls ms)) =
        .let_ (.let_ (.lit .unit) (.rnew ls))
          (.let_ (.app (intoFn tup ms)
              (.argCons ".f0" (.proj v ".f0") (.argCons ".f1" (.var 0) .recNil)))
            (.var 1)) := by
      show Term.let_ (.let_ (.lit .unit) (.rnew ls))
        (.let_ (.app ((intoFn tup ms).subst _)
            (.argCons ".f0" (.proj (v.rename _) ".f0") (.argCons ".f1" (.var 0) .recNil)))
          (.var 1)) = _
      rw [intoFn_subst tup ms hall, Closed.rename_eq]
    have e1 : (Term.let_ (.app (intoFn tup ms)
          (.argCons ".f0" (.proj v ".f0") (.argCons ".f1" (.var 0) .recNil)))
        (.var 1)).subst0 (.loc μ.length) =
        .let_ (.app (intoFn tup ms)
          (.argCons ".f0" (.proj v ".f0") (.argCons ".f1" (.loc μ.length) .recNil)))
        (.loc μ.length) := by
      show Term.let_ (.app ((intoFn tup ms).subst _)
          (.argCons ".f0" (.proj (v.subst _) ".f0") (.argCons ".f1" (.loc μ.length) .recNil)))
        (.loc μ.length) = _
      rw [intoFn_subst tup ms hall, Closed.subst_eq]
    have EC : EvalCtx (fun t => Term.let_ (.app (intoFn tup ms) t) (.loc μ.length)) :=
      (EvalCtx.let_ _).comp (EvalCtx.appR (intoFn_value tup ms))
    have hb0 : Step μ (.app (newInto tup ls ms) v) μ
        (.let_ (.let_ (.lit .unit) (.rnew ls))
          (.let_ (.app (intoFn tup ms)
              (.argCons ".f0" (.proj v ".f0") (.argCons ".f1" (.var 0) .recNil)))
            (.var 1))) := by
      rw [← e0]
      exact Step.betaFix hv
    have hsegA : Steps μ (.let_ (.let_ (.lit .unit) (.rnew ls))
          (.let_ (.app (intoFn tup ms)
              (.argCons ".f0" (.proj v ".f0") (.argCons ".f1" (.var 0) .recNil)))
            (.var 1))) μ1
        (.let_ (.app (intoFn tup ms)
          (.argCons ".f0" (.proj v ".f0") (.argCons ".f1" (.loc μ.length) .recNil)))
        (.loc μ.length)) := by
      refine .step (.let_ (.letV .lit)) (.step (.let_ .newRecord) (.step (.letV .loc) ?_))
      rw [e1, hμ1]
      exact .refl
    have hsegB : Steps μ1
        (.argCons ".f0" (.proj v ".f0") (.argCons ".f1" (.loc μ.length) .recNil))
        (((μ1 ++ [Obj.record [] []]) ++ [Obj.record [".f1"] [some (.loc μ.length)]]) ++
          [Obj.record [".f0", ".f1"] [some sv, some (.loc μ.length)]])
        (.loc ((μ1 ++ [Obj.record [] []]) ++ [Obj.record [".f1"] [some (.loc μ.length)]]).length) :=
      .step (.argConsL (.projRead hrr hb1 hi0 hc0))
        (.step (.argConsR hsv (.argConsR .loc .mkRecNil))
          (.step (.argConsR hsv (.mkArgCons .loc .loc (nth?_append_length _ _)))
            (.step (.mkArgCons hsv .loc (nth?_append_length _ _)) .refl)))
    obtain ⟨μ4, hμ4⟩ : ∃ μ4, μ4 = ((μ1 ++ [Obj.record [] []]) ++
        [Obj.record [".f1"] [some (.loc μ.length)]]) ++
        [Obj.record [".f0", ".f1"] [some sv, some (.loc μ.length)]] := ⟨_, rfl⟩
    obtain ⟨a, haDef⟩ : ∃ a, a = ((μ1 ++ [Obj.record [] []]) ++
        [Obj.record [".f1"] [some (.loc μ.length)]]).length := ⟨_, rfl⟩
    have ha4 : nth? μ4 a = some (.record [".f0", ".f1"] [some sv, some (.loc μ.length)]) := by
      rw [hμ4, haDef]; exact nth?_append_length _ _
    have hsb4 : SoundBut R T μ.length μ4 := by
      rw [hμ4, hμ1]
      exact (((SoundBut.new hμ _).alloc (o := .record [] []) trivial).alloc
        (o := .record [".f1"] [some (.loc μ.length)]) ⟨trivial, trivial⟩).alloc
        (o := .record [".f0", ".f1"] [some sv, some (.loc μ.length)]) ⟨hsvok, trivial, trivial⟩
    rw [← hμ4, ← haDef] at hsegB
    have hext : Ext μ μ4 :=
      ⟨[Obj.record ls (List.replicate ls.length none), Obj.record [] [],
        Obj.record [".f1"] [some (.loc μ.length)],
        Obj.record [".f0", ".f1"] [some sv, some (.loc μ.length)]], by rw [hμ4, hμ1]; simp⟩
    have hal : μ.length < a := by rw [haDef, hμ1]; simp
    have hseg := hsegA.trans (EC.steps hsegB)
    obtain ⟨S4, hok4, ht4⟩ := (Steps.step hb0 hseg).preserves hok (.app hf ha)
    have hfr4 := Framed.mark hfr hok hext.length_le (fun l hl _ => hext.nth_eq hl)
    obtain ⟨B4, ht4i⟩ := (EvalCtx.let_ (.loc μ.length)).typed ht4
    have hext1 : Ext μ1 μ4 :=
      ⟨[Obj.record [] [], Obj.record [".f1"] [some (.loc μ.length)],
        Obj.record [".f0", ".f1"] [some sv, some (.loc μ.length)]], by rw [hμ4]; simp⟩
    have hr4 := hext1.nth hr1
    have ha4lt := nth?_lt _ _ _ ha4
    cases h' with
    | refl =>
      exact ⟨fun hq => hq.no_step hb0, fun hv' => by cases hv'⟩
    | @step m0 _ _ _ _ _ _ hs0 rest =>
      obtain ⟨rfl, rfl⟩ := hb0.det hs0
      rcases StepsN.past hseg rest with ⟨μ2, e2, hst⟩ | ⟨m4, hm4, h4⟩
      · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
      have IH := intoFn_fillsOwn hR hrec (tup := tup) (r := μ.length) (ls := ls) (T0 := T) ms 0 _
        μ4 a S4 B4 sv (.loc μ.length) (List.replicate ls.length none) hall hmok ha4 hsv
        (Term.Clean.or sv hsvT (Term.Clean.mono (fun _ h => h.1) sv hsvN)) hsvok
        (fun _ => .loc) .loc trivial hr4 (fun e => by omega) (FilledTo.new _) (by simp [hlen])
        hheads hfr4 (.inr ⟨Nat.le_refl _, by omega⟩) (.inr ⟨Nat.le_of_lt hal, ha4lt⟩)
        (fun l h => .inl h) hsb4 (cellsOpt_replicate _) hok4 ht4i
      have hC5 := EvalCtx.let_ (.loc μ.length)
      rcases StepsN.focus (C := fun t => Term.let_ t (.loc μ.length)) hC5 hok4 ht4 h4 with
        ⟨t', rfl, hrun, hnv⟩ | ⟨j5, μ5, w5, hj5, hw5, hcb5, hrest5⟩
      · have hf := (IH m4 μ' t' (by omega) hrun).1
        obtain ⟨S5, hok5, ht5⟩ := hrun.steps.preserves hok4 ht4i
        rcases progress hok5 ht5 with hv | ⟨μ1', t1, hst⟩ | ⟨q, hq⟩
        · exact (hnv hv).elim
        · exact ⟨fun hq => hq.no_step (hC5.step hst), fun hv => (hv.no_step (hC5.step hst)).elim⟩
        · refine ⟨fun hq' => ?_, fun hv => (hv.no_fault (hC5.fault hq)).elim⟩
          have := (hC5.fault hq).kind_unique hq'
          subst this
          exact hf hq
      · obtain ⟨rfl, cs5, hr5, hok5, hsb5⟩ := (IH j5 μ5 w5 (by omega) hcb5).2 hw5
        have hseg6 : Steps μ5 (.let_ (.lit .unit) (.loc μ.length)) μ5 (.loc μ.length) :=
          .step (.letV .lit) .refl
        rcases StepsN.past hseg6 hrest5 with ⟨μ2, e2, hst⟩ | ⟨m6, _, h6⟩
        · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
        · obtain ⟨rfl, rfl⟩ := h6.of_value .loc
          exact ⟨fun hq => Value.loc.no_fault hq, fun _ => ⟨trivial, hsb5.done hr5 hok5⟩⟩

/-! ## The code for a member's value, as a term -/

/-- A registry that has more functions takes every term the smaller one does. -/
theorem Term.Ok.mono {R' : Term → Prop} (h : ∀ F, R F → R' F) (e : Term) : e.Ok R → e.Ok R' := by
  induction e with
  | app f a ihf iha =>
    intro he
    rcases he with he | he
    · exact .inl ⟨ihf he.1, iha he.2⟩
    · exact .inr (h _ he)
  | fixfn b ih =>
    intro he
    rcases he with he | he
    · exact .inl (h _ he)
    · exact .inr (ih he)
  | _ =>
    intro he
    first
      | (simp only [Term.Ok] at he; done)
      | (simp only [Term.Ok] at he ⊢; simp_all; done)
      | simp [Term.Ok]

/--
What the code for a member's value puts around the source: nothing, a member
of it, an operator, a function called with it, or a function called with
another function and it.
-/
inductive Wrap : Type
  | hole
  | proj (w : Wrap) (l : String)
  | op1 (o : Op1) (w : Wrap)
  | call (f : Term) (w : Wrap)
  | callWith (f g : Term) (w : Wrap)

/-- The code, around a term. -/
def Wrap.fill : Wrap → Term → Term
  | .hole => fun t => t
  | .proj w l => fun t => .proj (w.fill t) l
  | .op1 o w => fun t => .op1 o (w.fill t)
  | .call f w => fun t => .app f (.argCons ".f0" (w.fill t) .recNil)
  | .callWith f g w => fun t => .app f (.argCons ".f0" g (.argCons ".f1" (w.fill t) .recNil))

/-- Something holds of every function the code calls or hands on. -/
def Wrap.Fns (P : Term → Prop) : Wrap → Prop
  | .hole => True
  | .proj w _ => w.Fns P
  | .op1 _ w => w.Fns P
  | .call f w => P f ∧ w.Fns P
  | .callWith f g w => P f ∧ P g ∧ w.Fns P

/--
What is asked of a function in the code for a member's value: it is a closed
term with no address in it, it is `Ok R`, and its indexes are all checked.
-/
structure FnOk (R : Term → Prop) (f : Term) : Prop where
  code : Code f
  ok : f.Ok R
  idx : f.idxOk = true

variable {P : Term → Prop}

theorem Wrap.around (hP : ∀ f, P f → Code f) : ∀ w : Wrap, w.Fns P → Around w.fill
  | .hole, _ => Around.id
  | .proj w l, h => (Around.proj l).comp (Wrap.around hP w h)
  | .op1 o w, h => (Around.op1 o).comp (Wrap.around hP w h)
  | .call f w, h => by
    haveI := hP f h.1
    exact (Around.call f).comp (Wrap.around hP w h.2)
  | .callWith f g w, h => by
    haveI := hP f h.1
    haveI := hP g h.2.1
    exact (Around.callWith f g).comp (Wrap.around hP w h.2.2)

theorem Wrap.fill_rename (hP : ∀ f, P f → Code f) (ξ : Nat → Nat) (t : Term) :
    ∀ w : Wrap, w.Fns P → (w.fill t).rename ξ = w.fill (t.rename ξ)
  | .hole, _ => rfl
  | .proj w l, h => by
    show Term.proj ((w.fill t).rename ξ) l = _
    rw [Wrap.fill_rename hP ξ t w h]; rfl
  | .op1 o w, h => by
    show Term.op1 o ((w.fill t).rename ξ) = _
    rw [Wrap.fill_rename hP ξ t w h]; rfl
  | .call f w, h => by
    haveI := hP f h.1
    show Term.app (f.rename ξ) (.argCons ".f0" ((w.fill t).rename ξ) .recNil) = _
    rw [Wrap.fill_rename hP ξ t w h.2, Code.rename_eq]; rfl
  | .callWith f g w, h => by
    haveI := hP f h.1
    haveI := hP g h.2.1
    show Term.app (f.rename ξ)
      (.argCons ".f0" (g.rename ξ) (.argCons ".f1" ((w.fill t).rename ξ) .recNil)) = _
    rw [Wrap.fill_rename hP ξ t w h.2.2, Code.rename_eq, Code.rename_eq]; rfl

theorem Wrap.fill_ok (hP : ∀ f, P f → f.Ok R) {t : Term} (ht : t.Ok R) :
    ∀ w : Wrap, w.Fns P → (w.fill t).Ok R
  | .hole, _ => ht
  | .proj w _, h => Wrap.fill_ok hP ht w h
  | .op1 _ w, h => Wrap.fill_ok hP ht w h
  | .call f w, h => .inl ⟨hP f h.1, Wrap.fill_ok hP ht w h.2, trivial⟩
  | .callWith f g w, h => .inl ⟨hP f h.1, hP g h.2.1, Wrap.fill_ok hP ht w h.2.2, trivial⟩

theorem Wrap.fill_cutOk (hP : ∀ f, P f → f.cutOk R = true) {t : Term} (ht : t.cutOk R = true) :
    ∀ w : Wrap, w.Fns P → (w.fill t).cutOk R = true
  | .hole, _ => ht
  | .proj w _, h => Wrap.fill_cutOk hP ht w h
  | .op1 _ w, h => Wrap.fill_cutOk hP ht w h
  | .call f w, h => by
    simp [Wrap.fill, Term.cutOk, hP f h.1, Wrap.fill_cutOk hP ht w h.2]
  | .callWith f g w, h => by
    simp [Wrap.fill, Term.cutOk, hP f h.1, hP g h.2.1, Wrap.fill_cutOk hP ht w h.2.2]

theorem Wrap.fill_idxOk (hP : ∀ f, P f → f.idxOk = true) {t : Term} (ht : t.idxOk = true) :
    ∀ w : Wrap, w.Fns P → (w.fill t).idxOk = true
  | .hole, _ => ht
  | .proj w _, h => Wrap.fill_idxOk hP ht w h
  | .op1 _ w, h => Wrap.fill_idxOk hP ht w h
  | .call f w, h => by
    simp [Wrap.fill, Term.idxOk, hP f h.1, Wrap.fill_idxOk hP ht w h.2]
  | .callWith f g w, h => by
    simp [Wrap.fill, Term.idxOk, hP f h.1, hP g h.2.1, Wrap.fill_idxOk hP ht w h.2.2]

/-- The members of a chain, each with its code. -/
def wrapMembers (ws : List (String × Wrap)) : Members := ws.map (fun p => (p.1, p.2.fill))

theorem wrapMembers_around (hP : ∀ f, P f → Code f) {ws : List (String × Wrap)}
    (h : ∀ p, p ∈ ws → p.2.Fns P) : AllAround (wrapMembers ws) := by
  intro p hp
  obtain ⟨q, hq, rfl⟩ := List.mem_map.mp hp
  exact Wrap.around hP q.2 (h q hq)

theorem tailArgs_rename (tup : Src) (rest : Members) (a : Term) (ξ : Nat → Nat) :
    (tailArgs tup rest a).rename ξ = tailArgs tup rest (a.rename ξ) := by
  cases tup <;> cases rest <;> rfl

theorem intoFn_rename (hP : ∀ f, P f → Code f) (tup : Bool) :
    ∀ (ws : List (String × Wrap)), (∀ p, p ∈ ws → p.2.Fns P) →
      ∀ ξ : Nat → Nat, (intoFn tup (wrapMembers ws)).rename ξ = intoFn tup (wrapMembers ws)
  | [], _, _ => rfl
  | (l, w) :: rest, h, ξ => by
    have hr := intoFn_rename hP tup rest (fun p hp => h p (List.mem_cons_of_mem _ hp))
    show Term.fixfn (.let_
      (.rset (.proj (.var 0) ".f1") l ((w.fill (.proj (.var 0) ".f0")).rename _))
      (.let_ (.app ((intoFn tup (wrapMembers rest)).rename _)
        ((tailArgs tup (wrapMembers rest) (.var 1)).rename _)) (.lit .unit))) = _
    rw [Wrap.fill_rename hP _ _ w (h (l, w) List.mem_cons_self), hr, tailArgs_rename]
    rfl

theorem tailArgs_cutOk (tup : Src) (rest : Members) (a : Term) (ha : a.cutOk R = true) :
    (tailArgs tup rest a).cutOk R = true := by
  cases tup <;> cases rest <;> simp [tailArgs, srcArg, tailArg, Term.cutOk, ha]

theorem tailArgs_idxOk (tup : Src) (rest : Members) (a : Term) (ha : a.idxOk = true) :
    (tailArgs tup rest a).idxOk = true := by
  cases tup <;> cases rest <;> simp [tailArgs, srcArg, tailArg, Term.idxOk, ha]

theorem intoFn_cutOk (hP : ∀ f, P f → f.cutOk R = true) (tup : Bool) :
    ∀ (ws : List (String × Wrap)), (∀ p, p ∈ ws → p.2.Fns P) →
      (intoFn tup (wrapMembers ws)).cutOk R = true
  | [], _ => by simp [wrapMembers, intoFn, Term.cutOk]
  | (l, w) :: rest, h => by
    have hw := Wrap.fill_cutOk hP (t := .proj (.var 0) ".f0") (by simp [Term.cutOk]) w
      (h (l, w) List.mem_cons_self)
    have ih := intoFn_cutOk hP tup rest (fun p hp => h p (List.mem_cons_of_mem _ hp))
    have ha := tailArgs_cutOk (R := R) tup (wrapMembers rest) (.var 1) (by simp [Term.cutOk])
    show (Term.fixfn (.let_ (.rset (.proj (.var 0) ".f1") l (w.fill (.proj (.var 0) ".f0")))
      (.let_ (.app (intoFn tup (wrapMembers rest)) (tailArgs tup (wrapMembers rest) (.var 1)))
        (.lit .unit)))).cutOk R = true
    simp [Term.cutOk, hw, ih, ha]

theorem intoFn_idxOk (hP : ∀ f, P f → f.idxOk = true) (tup : Bool) :
    ∀ (ws : List (String × Wrap)), (∀ p, p ∈ ws → p.2.Fns P) →
      (intoFn tup (wrapMembers ws)).idxOk = true
  | [], _ => by simp [wrapMembers, intoFn, Term.idxOk]
  | (l, w) :: rest, h => by
    have hw := Wrap.fill_idxOk hP (t := .proj (.var 0) ".f0") (by simp [Term.idxOk]) w
      (h (l, w) List.mem_cons_self)
    have ih := intoFn_idxOk hP tup rest (fun p hp => h p (List.mem_cons_of_mem _ hp))
    have ha := tailArgs_idxOk tup (wrapMembers rest) (.var 1) (by simp [Term.idxOk])
    show (Term.fixfn (.let_ (.rset (.proj (.var 0) ".f1") l (w.fill (.proj (.var 0) ".f0")))
      (.let_ (.app (intoFn tup (wrapMembers rest)) (tailArgs tup (wrapMembers rest) (.var 1)))
        (.lit .unit)))).idxOk = true
    simp [Term.idxOk, hw, ih, ha]

/-! ## The family -/

/--
The functions `newInto` is with such code: `convert` at a record whose members
are converted by an operator or by a function that is `Ok`, and `flip` at a
record of arrays. `P` is what holds of the functions in the code.
-/
def IntoFam (P : Term → Prop) (F : Term) : Prop :=
  ∃ (tup : Bool) (ls : List String) (ws : List (String × Wrap)),
    (∀ p, p ∈ ws → p.2.Fns P) ∧ Heads ls 0 (wrapMembers ws) ∧ ls.length = ws.length ∧
    F = newInto tup ls (wrapMembers ws)

theorem newInto_subst (tup : Bool) (ls : List String) {ms : Members} (hall : AllAround ms)
    (σ : Nat → Term) : (newInto tup ls ms).subst σ = newInto tup ls ms := by
  show Term.fixfn (.let_ (.let_ (.lit .unit) (.rnew ls))
    (.let_ (.app ((intoFn tup ms).subst _)
        (.argCons ".f0" (.proj (.var 1) ".f0") (.argCons ".f1" (.var 0) .recNil)))
      (.var 1))) = _
  rw [intoFn_subst tup ms hall]
  rfl

theorem newInto_rename (hP : ∀ f, P f → Code f) (tup : Bool) (ls : List String)
    {ws : List (String × Wrap)} (h : ∀ p, p ∈ ws → p.2.Fns P) (ξ : Nat → Nat) :
    (newInto tup ls (wrapMembers ws)).rename ξ = newInto tup ls (wrapMembers ws) := by
  show Term.fixfn (.let_ (.let_ (.lit .unit) (.rnew ls))
    (.let_ (.app ((intoFn tup (wrapMembers ws)).rename _)
        (.argCons ".f0" (.proj (.var 1) ".f0") (.argCons ".f1" (.var 0) .recNil)))
      (.var 1))) = _
  rw [intoFn_rename hP tup ws h]
  rfl

/-- The functions of the family have no free variable. -/
theorem IntoFam.closed (hP : ∀ f, P f → Code f) {F : Term} (h : IntoFam P F) :
    (∀ σ : Nat → Term, F.subst σ = F) ∧ (∀ ξ : Nat → Nat, F.rename ξ = F) := by
  obtain ⟨tup, ls, ws, hws, _, _, rfl⟩ := h
  exact ⟨newInto_subst tup ls (wrapMembers_around hP hws), newInto_rename hP tup ls hws⟩

/-- A function of the family is a function, and its body has no `unsafeSetLength` of its own. -/
theorem IntoFam.body (hP : ∀ f, P f → f.cutOk R = true) {F : Term} (h : IntoFam P F) :
    ∃ b, F = .fixfn b ∧ b.cutOk R = true := by
  obtain ⟨tup, ls, ws, hws, _, _, rfl⟩ := h
  refine ⟨_, rfl, ?_⟩
  simp [Term.cutOk, intoFn_cutOk hP tup ws hws]

/-- Every index in a function of the family is a checked one. -/
theorem IntoFam.idxOk (hP : ∀ f, P f → f.idxOk = true) {F : Term} (h : IntoFam P F) :
    F.idxOk = true := by
  obtain ⟨tup, ls, ws, hws, _, _, rfl⟩ := h
  simp [newInto, Term.idxOk, intoFn_idxOk hP tup ws hws]

/--
**A function of the family fills what it allocates**, in a registry `R` whose
functions' code is: the code for each member's value runs with the record
part written, and cannot reach it (`ok_call_out`).
-/
theorem IntoFam.fillsOwnRec (hR : ClosedFns R) (hC : ∀ f, P f → Code f) (hP : ∀ f, P f → f.Ok R)
    {F : Term} (h : IntoFam P F) : FillsOwnRec R F := by
  obtain ⟨tup, ls, ws, hws, hheads, hlen, rfl⟩ := h
  refine newInto_FillsOwnRec hR (wrapMembers_around hC hws) (fun p hp t ht => ?_) hheads
    (by simp [wrapMembers, hlen])
  obtain ⟨q, hq, rfl⟩ := List.mem_map.mp hp
  exact Wrap.fill_ok hP ht q.2 (hws q hq)

end HobbesCore
