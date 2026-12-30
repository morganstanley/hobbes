/-
`convert` at a record with records inside it never reads what was not
written, where the code for each member's value is a program's.

    newInto s = do { z = newPrim(); into(s, z); return z }

(`newIntoN`, `intoN`, `initN`: `HobbesCore/FillNested.lean`.) That file shows
where a run of the chain has stopped. This one is about every point of a run:
the code for a member's value, which is not the chain's, is a term that is
`Ok R` and cannot reach the new record or any record inside it, so its run is
a program's from a store that is written but for what it cannot reach
(`ok_call_out`), and the chain's own steps read only what was written.

`newIntoN` is not a function of the registry, and cannot be one as the
registry is: a record inside the new one is made by `r.l <- newPrim()`, which
copies a record that nothing was written to into the member and leaves the
one it copied in the store, where nothing can reach it and nothing ever
writes it. `FillsOwn` asks for a store with every object written. So what is
proved here is of a call of it, and of what the caller then reads
(`HobbesCore/NestedTop.lean`).
-/
import HobbesCore.RegistryInto

namespace HobbesCore

variable {R : Term → Prop}

/-- New objects that are all marked leave what is outside the marked addresses as it was. -/
theorem OkOut.ext {T : Nat → Prop} {μ μ' : Store} (hμ : OkOut R T μ) (hext : Ext μ μ') :
    OkOut R (fun l => T l ∨ (μ.length ≤ l ∧ l < μ'.length)) μ' := by
  intro l o hT hl
  have hlt : l < μ.length := by
    apply Nat.lt_of_not_le
    intro h
    exact hT (.inr ⟨h, nth?_lt _ _ _ hl⟩)
  rw [hext.nth_eq hlt] at hl
  exact hμ l o (fun h => hT (.inl h)) hl

/--
`FrameAfter`, with what is outside the marked addresses written: where a run
that wrote only to the addresses `F` has got to.
-/
def FrameAfterR (R : Term → Prop) (T F : Nat → Prop) (μ μ' : Store) : Prop :=
  (∀ x, T x → ¬ F x → nth? μ' x = nth? μ x) ∧
  ∃ T' : Nat → Prop, Framed T' μ' ∧ (∀ x, T x → T' x) ∧ (∀ x, T' x → T x ∨ μ.length ≤ x) ∧
    OkOut R T' μ'

/--
`g`, called with a source that is `Ok R` and the record `b`, where what is
outside the marked addresses is written: given what `NN` bounds, a run of
fewer than `NN` steps is never about to read what was not written, and where
it has come to a value it wrote to nothing marked but what `F` holds.
-/
def FillsR (R : Term → Prop) (NN : Nat) (g : Term) (P : Fill) : Prop :=
  ∀ (T F : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty) (sv : Term) (b : Nat),
    nth? μ a = some (.record [".f0", ".f1"] [some sv, some (.loc b)]) →
    Value sv → sv.Clean T → sv.Ok R → P.Pre μ b F → (∀ x, F x → T x) → ¬ F a →
    Framed T μ → T a → OkOut R T μ → StoreOk S μ → HasType S [] (.app g (.loc a)) A →
    ∀ (m : Nat) (μ' : Store) (e' : Term), m < NN → StepsN m μ (.app g (.loc a)) μ' e' →
      ¬ Fault .unwritten μ' e' ∧ (Value e' → e' = .lit .unit ∧ FrameAfterR R T F μ μ')

/-- The code for a member's value is `Ok R` at a source that is, and the function for a
record inside is as `FillsR` says. -/
def Member.OkR (R : Term → Prop) (NN : Nat) : Member → Prop
  | .val _ E => ∀ t : Term, t.Ok R → (E t).Ok R
  | .inl _ E g _ _ P => (∀ t : Term, t.Ok R → (E t).Ok R) ∧ FillsR R NN g P

def MembersOkR (R : Term → Prop) (NN : Nat) (ms : List Member) : Prop :=
  ∀ m, m ∈ ms → m.OkR R NN

set_option maxHeartbeats 8000000 in
/--
The chain, called with a source that is `Ok R` and the record `r` from its
member `k` on, as `intoN_stops` has it, in a store where what is outside the
marked addresses is written. Given that every function of the registry fills
what it allocates on the runs of fewer than `NN` steps, a run of fewer than
`NN` steps is never about to read what was not written, and where it has come
to a value it wrote to nothing marked but `r` and the records inside it.
-/
theorem intoN_runs (hR : ClosedFns R) {tup : Bool} {r : Nat} {ls : List String} {NN : Nat}
    (hrec : ∀ m, m < NN → ∀ G, R G → FillsOwnN R m G) :
    ∀ (ms : List Member) (k : Nat) (T F : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty)
      (sv zv : Term) (cs : Cells),
      AllOk ms → MembersOkR R NN ms →
      nth? μ a = some (.record [".f0", ".f1"] [some sv, some zv]) →
      Value sv → sv.Clean T → sv.Ok R → (ms ≠ [] → RecRef zv r k) → Value zv →
      nth? μ r = some (.record ls cs) → a ≠ r →
      cs.length = k + ms.length → HeadsN ls k ms →
      Unfilled μ cs F k ms → (∀ x, F x → T x) → ¬ F r → ¬ F a →
      Framed T μ → T r → T a → OkOut R T μ →
      StoreOk S μ → HasType S [] (.app (intoN tup ms) (.loc a)) A →
      ∀ (m : Nat) (μ' : Store) (e' : Term), m < NN →
        StepsN m μ (.app (intoN tup ms) (.loc a)) μ' e' →
        ¬ Fault .unwritten μ' e' ∧
        (Value e' → e' = .lit .unit ∧ FrameAfterR R T (fun x => x = r ∨ F x) μ μ')
  | [], k, T, F, μ, a, S, A, sv, zv, cs, hall, hallR, ha, hsv, hsvT, hsvok, hzr, hzv, hr, har,
      hlen, hheads, hunf, hFT, hFr, hFa, hfr, hTr, hTa, hout, hok, ht => by
    intro m μ' e' _ h'
    have hseg : Steps μ (.app (intoN tup []) (.loc a)) μ (.lit .unit) := .step (.betaFix .loc) .refl
    rcases StepsN.past hseg h' with ⟨μ2, e2, hst⟩ | ⟨m', _, h2⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    · obtain ⟨rfl, rfl⟩ := h2.of_value .lit
      exact ⟨fun hq => Value.lit.no_fault hq, fun _ => ⟨rfl, fun _ _ _ => rfl, T, hfr,
        fun _ h => h, fun _ h => .inl h, hout⟩⟩
  | .val l E :: rest, k, T, F, μ, a, S, A, sv, zv, cs, hall, hallR, ha, hsv, hsvT, hsvok, hzr,
      hzv, hr, har, hlen, hheads, hunf, hFT, hFr, hFa, hfr, hTr, hTa, hout, hok, ht => by
    intro m μ' e' hm h'
    have hE : Around E := hall (.val l E) List.mem_cons_self
    have hEok : ∀ t : Term, t.Ok R → (E t).Ok R := hallR (.val l E) List.mem_cons_self
    have hrest : AllOk rest := fun p hp => hall p (List.mem_cons_of_mem _ hp)
    have hrestR : MembersOkR R NN rest := fun p hp => hallR p (List.mem_cons_of_mem _ hp)
    have hrfn := intoN_fn tup rest hrest
    have hrr : RecRef zv r k := hzr (by simp)
    obtain ⟨hk, hheads'⟩ := hheads
    obtain ⟨hnone0, hunf'⟩ := hunf
    have i0 : idx? [".f0", ".f1"] ".f0" = some 0 := by simp [idx?]
    have i1 : idx? [".f0", ".f1"] ".f1" = some 1 := by simp [idx?]
    -- the function is called, and reads the record and the source from its arguments
    obtain ⟨Rst, hRdef⟩ : ∃ Rst, Rst =
        Term.let_ (.app (intoN tup rest) (tailArgs tup (shape rest) (.loc a))) (.lit .unit) :=
      ⟨_, rfl⟩
    have EC : EvalCtx (fun t => Term.let_ (.rset zv l t) Rst) :=
      (EvalCtx.let_ Rst).comp (EvalCtx.rsetV l hzv)
    have hcall : Step μ (.app (intoN tup (.val l E :: rest)) (.loc a)) μ
        (.let_ (.rset (.proj (.loc a) ".f1") l (E (.proj (.loc a) ".f0"))) Rst) := by
      have e : (Term.let_ (.rset (.proj (.var 0) ".f1") l (E (.proj (.var 0) ".f0")))
          (.let_ (.app (intoN tup rest) (tailArgs tup (shape rest) (.var 1))) (.lit .unit))).subst
            (instTm2 (.loc a) (intoN tup (.val l E :: rest))) =
          .let_ (.rset (.proj (.loc a) ".f1") l (E (.proj (.loc a) ".f0"))) Rst := by
        show Term.let_ (.rset (.proj (.loc a) ".f1") l ((E (.proj (.var 0) ".f0")).subst _))
          (.let_ (.app ((intoN tup rest).subst _) ((tailArgs tup (shape rest) (.var 1)).subst _))
            (.lit .unit)) = _
        rw [hE.subst, hrfn.subst, tailArgs_subst, hRdef]
        rfl
      rw [← e]
      exact Step.betaFix .loc
    have hseg : Steps μ (.app (intoN tup (.val l E :: rest)) (.loc a)) μ
        (.let_ (.rset zv l (E sv)) Rst) :=
      .step hcall (.step (.let_ (.rsetE (.projRead .loc ha i1 rfl)))
        (.step (EC.step (hE.ctx.step (.projRead .loc ha i0 rfl))) .refl))
    obtain ⟨S2, hok2, ht2⟩ := hseg.preserves hok ht
    obtain ⟨B0, ht0⟩ := EC.typed ht2
    rcases StepsN.past hseg h' with ⟨μ2, e2, hst⟩ | ⟨m1, hm1, h1⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    -- the code for the member's value runs, and cannot reach the record or the arguments
    rcases ok_call_out hR (fun G hG => hrec m1 (by omega) G hG) EC hfr (t0 := E sv)
        (hE.clean T sv hsvT) (hEok sv hsvok) hout hok2 ht2 h1 with
      ⟨hnf, hnv⟩ | ⟨j, μv, w, Sv, hj, hw, hcb, hrest', hwc, hwok, houtv, hfrv, heq, hokv, htv⟩
    · exact ⟨hnf, fun hv => (hnv hv).elim⟩
    have hlenv : μ.length ≤ μv.length := hcb.length_le hok2 ht0
    have hrv : nth? μv r = some (.record ls cs) := by rw [heq r hTr]; exact hr
    have hav : nth? μv a = some (.record [".f0", ".f1"] [some sv, some zv]) := by
      rw [heq a hTa]; exact ha
    have hklt : k < cs.length := by rw [hlen]; simp
    have hnone : nth? cs (0 + k) = some none := by rw [Nat.zero_add]; exact hnone0
    obtain ⟨B, hwB⟩ := EC.typed htv
    obtain ⟨μ1, w', hcopy, hext⟩ := copy_blank hokv hw hwB
    obtain ⟨hout1, _⟩ :=
      hcopy.out houtv hfrv (.cons_none .nil) (.cons_some hwc .nil) ⟨hwok, trivial⟩
    have hRs : Rst.subst0 (.lit .unit) = Rst := by
      rw [hRdef]
      show Term.let_ (.app ((intoN tup rest).subst _)
        ((tailArgs tup (shape rest) (.loc a)).subst _)) (.lit .unit) = _
      rw [hrfn.subst, tailArgs_subst]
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
    have hout3 : OkOut R (fun l => T l ∨ (μv.length ≤ l ∧ l < (setCell μ1 r k (some w')).length))
        (setCell μ1 r k (some w')) :=
      (hout1.setCellMarked hTr).mono (fun _ h => .inl h)
    have hr1 : nth? μ1 r = some (.record ls cs) := by
      rw [hext.nth_eq (nth?_lt _ _ _ hrv)]; exact hrv
    have hr3 : nth? (setCell μ1 r k (some w')) r = some (.record ls (setNth cs k (some w'))) :=
      nth?_setCell_record hr1
    have ha3 : nth? (setCell μ1 r k (some w')) a =
        some (.record [".f0", ".f1"] [some sv, some zv]) := by
      rw [nth?_setCell_ne har, hext.nth_eq (nth?_lt _ _ _ hav)]; exact hav
    have hlen3 : μv.length ≤ (setCell μ1 r k (some w')).length := by
      rw [length_setCell]; exact hext.length_le
    have hsame3 : ∀ x, T x → x ≠ r → nth? (setCell μ1 r k (some w')) x = nth? μ x := by
      intro x hx hxr
      rw [nth?_setCell_ne hxr, hext.nth_eq (hfrv.bound x hx), heq x hx]
    generalize setCell μ1 r k (some w') = μ3 at hseg3 hfr3 hr3 ha3 hlen3 hsame3 hout3
    obtain ⟨S3, hok3, ht3⟩ := hseg3.preserves hokv htv
    rcases StepsN.past hseg3 hrest' with ⟨μ2, e2, hst⟩ | ⟨m3, hm3, h3⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    -- the arguments for the rest of the chain are made
    obtain ⟨sv', zv', hargs, hsvv', hsc, hsok', hzv', hzne, _⟩ :=
      tailArgs_run (R := R) tup (shape rest) ha3 hsv hzv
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
    rw [← hμ4, ← haDef] at hargs
    have hlen34 := hext4.length_le
    have EC4 : EvalCtx (fun t => Term.let_ (.app (intoN tup rest) t) (.lit .unit)) :=
      (EvalCtx.let_ _).comp (EvalCtx.appR hrfn.value)
    have hseg4 : Steps μ3 Rst μ4 (.let_ (.app (intoN tup rest) (.loc a')) (.lit .unit)) := by
      rw [hRdef]; exact EC4.steps hargs
    obtain ⟨S4, hok4, ht4⟩ := hseg4.preserves hok3 ht3
    rcases StepsN.past hseg4 h3 with ⟨μ2, e2, hst⟩ | ⟨m4, hm4, h4⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    have hfr4 := Framed.mark hfr3 hok3 hext4.length_le (fun l hl _ => hext4.nth_eq hl)
    have hout4 := hout3.ext hext4
    obtain ⟨B4, ht4i⟩ := (EvalCtx.let_ (.lit .unit)).typed ht4
    have hrlt : r < μ3.length := nth?_lt _ _ _ hr3
    have hlt3 : ∀ x, T x → x < μ3.length := fun x hx =>
      Nat.lt_of_lt_of_le (hfrv.bound x hx) hlen3
    have hunf4 : Unfilled μ4 (setNth cs k (some w')) F (k + 1) rest :=
      Unfilled.frame rest F (k + 1) hrest
        (fun x hx => by
          rw [hext4.nth_eq (hlt3 x (hFT x hx)), hsame3 x (hFT x hx) (fun e => hFr (e ▸ hx))])
        (fun m hm => nth?_setNth_ne cs k m _ (by omega)) hunf'
    have IH := intoN_runs hR hrec (tup := tup) rest (k + 1) _ F μ4 a' S4 B4 sv' zv'
      (setNth cs k (some w')) hrest hrestR ha4 hsvv'
      (hsc _ (Term.Clean.or sv (Term.Clean.or sv hsvT (Term.Clean.mono (fun _ h => h.1) sv hsvN))
        (Term.Clean.mono (fun _ h => Nat.le_trans hlen3 h.1) sv hsvN)))
      (hsok' hsvok)
      (fun h => by rw [hzne (shape_ne h)]; exact .tail hrr) hzv' (hext4.nth hr3)
      (fun e => by rw [e] at hlen4; exact Nat.lt_irrefl _ (Nat.lt_of_lt_of_le hrlt hlen4))
      (by rw [length_setNth, hlen]; simp; omega) hheads' hunf4
      (fun x hx => .inl (.inl (hFT x hx))) hFr
      (fun h => by have := hlt3 a' (hFT a' h); omega)
      hfr4 (.inl (.inl hTr)) (.inr ⟨hlen4, nth?_lt _ _ _ ha4⟩) hout4 hok4 ht4i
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
    · obtain ⟨rfl, hsame5, T5, hfr5, hsub5, hnew5, hout5⟩ := (IH j5 μ5 w5 (by omega) hcb5).2 hw5
      have hseg6 : Steps μ5 (.let_ (.lit .unit) (.lit .unit)) μ5 (.lit .unit) :=
        .step (.letV .lit) .refl
      rcases StepsN.past hseg6 hrest5 with ⟨μ2, e2, hst⟩ | ⟨m6, _, h6⟩
      · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
      · obtain ⟨rfl, rfl⟩ := h6.of_value .lit
        refine ⟨fun hq => Value.lit.no_fault hq, fun _ => ⟨rfl, ?_, T5, hfr5,
          fun x hx => hsub5 x (.inl (.inl hx)), ?_, hout5⟩⟩
        · intro x hx hnx
          rw [hsame5 x (.inl (.inl hx)) hnx, hext4.nth_eq (hlt3 x hx),
            hsame3 x hx (fun e => hnx (.inl e))]
        · intro x hx
          rcases hnew5 x hx with ((h | h) | h) | h
          · exact .inl h
          · exact .inr (by omega)
          · exact .inr (by omega)
          · exact .inr (by omega)
  | .inl l E g ils I P :: rest, k, T, F, μ, a, S, A, sv, zv, cs, hall, hallR, ha, hsv, hsvT, hsvok,
      hzr, hzv, hr, har, hlen, hheads, hunf, hFT, hFr, hFa, hfr, hTr, hTa, hout, hok, ht => by
    intro m μ' e' hm h'
    obtain ⟨hE, hg, _, hloc, _, _⟩ : (Member.inl l E g ils I P).Ok := hall _ List.mem_cons_self
    obtain ⟨hEok, hfillsR⟩ : (Member.inl l E g ils I P).OkR R NN := hallR _ List.mem_cons_self
    have hrest : AllOk rest := fun p hp => hall p (List.mem_cons_of_mem _ hp)
    have hrestR : MembersOkR R NN rest := fun p hp => hallR p (List.mem_cons_of_mem _ hp)
    have hrfn := intoN_fn tup rest hrest
    have hrr : RecRef zv r k := hzr (by simp)
    obtain ⟨hk, hheads'⟩ := hheads
    obtain ⟨b, Fi, hcell, hpre, hFiF, hunf'⟩ := hunf
    have i0 : idx? [".f0", ".f1"] ".f0" = some 0 := by simp [idx?]
    have i1 : idx? [".f0", ".f1"] ".f1" = some 1 := by simp [idx?]
    -- the function is called, and reads the source from its arguments
    obtain ⟨Rst, hRdef⟩ : ∃ Rst, Rst =
        Term.let_ (.app (intoN tup rest) (tailArgs tup (shape rest) (.loc a))) (.lit .unit) :=
      ⟨_, rfl⟩
    obtain ⟨X2, hX2⟩ : ∃ X2, X2 =
        Term.argCons ".f1" (.proj (.proj (.loc a) ".f1") l) .recNil := ⟨_, rfl⟩
    have EC : EvalCtx (fun t => Term.let_ (.app g (.argCons ".f0" t X2)) Rst) :=
      (EvalCtx.let_ Rst).comp ((EvalCtx.appR hg.value).comp (EvalCtx.argConsL ".f0" X2))
    have hcall : Step μ (.app (intoN tup (.inl l E g ils I P :: rest)) (.loc a)) μ
        (.let_ (.app g (.argCons ".f0" (E (.proj (.loc a) ".f0")) X2)) Rst) := by
      have e : (Term.let_ (.app g (.argCons ".f0" (E (.proj (.var 0) ".f0"))
            (.argCons ".f1" (.proj (.proj (.var 0) ".f1") l) .recNil)))
          (.let_ (.app (intoN tup rest) (tailArgs tup (shape rest) (.var 1))) (.lit .unit))).subst
            (instTm2 (.loc a) (intoN tup (.inl l E g ils I P :: rest))) =
          .let_ (.app g (.argCons ".f0" (E (.proj (.loc a) ".f0")) X2)) Rst := by
        show Term.let_ (.app (g.subst _) (.argCons ".f0" ((E (.proj (.var 0) ".f0")).subst _)
            (.argCons ".f1" (.proj (.proj (.loc a) ".f1") l) .recNil)))
          (.let_ (.app ((intoN tup rest).subst _) ((tailArgs tup (shape rest) (.var 1)).subst _))
            (.lit .unit)) = _
        rw [hE.subst, hg.subst, hrfn.subst, tailArgs_subst, hRdef, hX2]
        rfl
      rw [← e]
      exact Step.betaFix .loc
    have hseg : Steps μ (.app (intoN tup (.inl l E g ils I P :: rest)) (.loc a)) μ
        (.let_ (.app g (.argCons ".f0" (E sv) X2)) Rst) :=
      .step hcall (.step (EC.step (hE.ctx.step (.projRead .loc ha i0 rfl))) .refl)
    obtain ⟨S2, hok2, ht2⟩ := hseg.preserves hok ht
    obtain ⟨Bw, htE⟩ := EC.typed ht2
    rcases StepsN.past hseg h' with ⟨μx, ex, hst⟩ | ⟨m1, hm1, h1⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    -- the code for the source of the record inside runs, and cannot reach anything marked
    rcases ok_call_out hR (fun G hG => hrec m1 (by omega) G hG) EC hfr (t0 := E sv)
        (hE.clean T sv hsvT) (hEok sv hsvok) hout hok2 ht2 h1 with
      ⟨hnf, hnv⟩ | ⟨j, μv, w, Sv, hj, hw, hcb, hrest', hwc, hwok, houtv, hfrv, heq, hokv, htv⟩
    · exact ⟨hnf, fun hv => (hnv hv).elim⟩
    have hlenv : μ.length ≤ μv.length := hcb.length_le hok2 htE
    obtain ⟨B, hwB⟩ := EC.typed htv
    have hrv : nth? μv r = some (.record ls cs) := by rw [heq r hTr]; exact hr
    have hav : nth? μv a = some (.record [".f0", ".f1"] [some sv, some zv]) := by
      rw [heq a hTa]; exact ha
    have hcellv : nth? cs (0 + k) = some (some (.loc b)) := by rw [Nat.zero_add]; exact hcell
    -- the reference to the record inside is read, and the arguments for its function are made
    obtain ⟨μ2, hμ2⟩ : ∃ μ2, μ2 = ((μv ++ [Obj.record [] []]) ++
        [Obj.record [".f1"] [some (.loc b)]]) ++
        [Obj.record [".f0", ".f1"] [some w, some (.loc b)]] := ⟨_, rfl⟩
    obtain ⟨a2, ha2Def⟩ : ∃ a2, a2 = ((μv ++ [Obj.record [] []]) ++
        [Obj.record [".f1"] [some (.loc b)]]).length := ⟨_, rfl⟩
    have EC2 : EvalCtx (fun t => Term.let_ (.app g t) Rst) :=
      (EvalCtx.let_ Rst).comp (EvalCtx.appR hg.value)
    have hsegB : Steps μv (.argCons ".f0" w X2) μ2 (.loc a2) := by
      rw [hX2, hμ2, ha2Def]
      exact .step (.argConsR hw (.argConsL (.proj (.projRead .loc hav i1 rfl))))
        (.step (.argConsR hw (.argConsL (.projRead hrr hrv hk hcellv)))
          (.step (.argConsR hw (.argConsR .loc .mkRecNil))
            (.step (.argConsR hw (.mkArgCons .loc .loc (nth?_append_length _ _)))
              (.step (.mkArgCons hw .loc (nth?_append_length _ _)) .refl))))
    have hseg2 : Steps μv (.let_ (.app g (.argCons ".f0" w X2)) Rst) μ2
        (.let_ (.app g (.loc a2)) Rst) := EC2.steps hsegB
    obtain ⟨S2', hok2', ht2'⟩ := hseg2.preserves hokv htv
    rcases StepsN.past hseg2 hrest' with ⟨μx, ex, hst⟩ | ⟨m3, hm3, h3⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    have hext2 : Ext μv μ2 :=
      ⟨[Obj.record [] [], Obj.record [".f1"] [some (.loc b)],
        Obj.record [".f0", ".f1"] [some w, some (.loc b)]], by rw [hμ2]; simp⟩
    have hlen2 := hext2.length_le
    have ha2 : nth? μ2 a2 = some (.record [".f0", ".f1"] [some w, some (.loc b)]) := by
      rw [hμ2, ha2Def]; exact nth?_append_length _ _
    have ha2ge : μv.length ≤ a2 := by rw [ha2Def]; simp
    have ha2lt := nth?_lt _ _ _ ha2
    have hfr2 := Framed.mark hfrv hokv hext2.length_le (fun l hl _ => hext2.nth_eq hl)
    have hout2 := houtv.ext hext2
    have hwN : w.Clean (fun l => μv.length ≤ l) := by
      have h := hwB.closed
      rw [← hokv.1] at h
      exact h
    have hwT2 : w.Clean (fun l => T l ∨ (μv.length ≤ l ∧ l < μ2.length)) :=
      Term.Clean.or w hwc (Term.Clean.mono (fun _ h => h.1) w hwN)
    have hpre2 : P.Pre μ2 b Fi :=
      (hloc μ μ2 b Fi (fun x hx => by
        have hT := hFT x (hFiF x hx)
        rw [hext2.nth_eq (hfrv.bound x hT), heq x hT])).1 hpre
    obtain ⟨Bg, htg⟩ := (EvalCtx.let_ Rst).typed ht2'
    have hG := hfillsR _ Fi μ2 a2 S2' Bg w b ha2 hw hwT2 hwok hpre2
      (fun x hx => .inl (hFT x (hFiF x hx)))
      (fun h => by have := hfrv.bound a2 (hFT a2 (hFiF a2 h)); omega)
      hfr2 (.inr ⟨ha2ge, ha2lt⟩) hout2 hok2' htg
    -- the function for the record inside runs
    rcases StepsN.focus (C := fun t => Term.let_ t Rst) (EvalCtx.let_ Rst) hok2' ht2' h3 with
      ⟨t', rfl, hrun, hnv⟩ | ⟨j5, μ5, w5, hj5, hw5, hcb5, hrest5⟩
    · have hf := (hG m3 μ' t' (by omega) hrun).1
      obtain ⟨Sx, hokx, htx⟩ := hrun.steps.preserves hok2' htg
      have hCx := EvalCtx.let_ Rst
      rcases progress hokx htx with hv | ⟨μ1', t1, hst⟩ | ⟨q, hq⟩
      · exact (hnv hv).elim
      · exact ⟨fun hq => hq.no_step (hCx.step hst), fun hv => (hv.no_step (hCx.step hst)).elim⟩
      · refine ⟨fun hq' => ?_, fun hv => (hv.no_fault (hCx.fault hq)).elim⟩
        have := (hCx.fault hq).kind_unique hq'
        subst this
        exact hf hq
    obtain ⟨rfl, hsame5, T5, hfr5, hsub5, hnew5, hout5⟩ := (hG j5 μ5 w5 (by omega) hcb5).2 hw5
    have hlen5 : μ2.length ≤ μ5.length := hcb5.steps.length_le hok2' htg
    have hRs : Rst.subst0 (.lit .unit) = Rst := by
      rw [hRdef]
      show Term.let_ (.app ((intoN tup rest).subst _)
        ((tailArgs tup (shape rest) (.loc a)).subst _)) (.lit .unit) = _
      rw [hrfn.subst, tailArgs_subst]
      rfl
    have hseg5 : Steps μ5 (.let_ (.lit .unit) Rst) μ5 Rst := by
      refine .step (.letV .lit) ?_
      rw [hRs]
      exact .refl
    obtain ⟨S5, hok5, ht5⟩ :=
      (((EvalCtx.let_ Rst).steps hcb5.steps).trans hseg5).preserves hok2' ht2'
    rcases StepsN.past hseg5 hrest5 with ⟨μx, ex, hst⟩ | ⟨m5, hm5, h5⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    -- everything marked but the record inside is as it was
    have hT5 : ∀ x, T x → T5 x := fun x hx => hsub5 x (.inl hx)
    have hchain5 : ∀ x, T x → ¬ Fi x → nth? μ5 x = nth? μ x := by
      intro x hx hnx
      rw [hsame5 x (.inl hx) hnx, hext2.nth_eq (hfrv.bound x hx), heq x hx]
    have hFir : ¬ Fi r := fun h => hFr (hFiF r h)
    have hFia : ¬ Fi a := fun h => hFa (hFiF a h)
    have hr5 : nth? μ5 r = some (.record ls cs) := by rw [hchain5 r hTr hFir]; exact hr
    have ha5 : nth? μ5 a = some (.record [".f0", ".f1"] [some sv, some zv]) := by
      rw [hchain5 a hTa hFia]; exact ha
    have hsvN : sv.Clean (fun l => μv.length ≤ l) :=
      hokv.cell_closed hav List.mem_cons_self
    -- the arguments for the rest of the chain are made
    obtain ⟨sv', zv', hargs, hsvv', hsc, hsok', hzv', hzne, _⟩ :=
      tailArgs_run (R := R) tup (shape rest) ha5 hsv hzv
    obtain ⟨μ6, hμ6⟩ : ∃ μ6, μ6 = ((μ5 ++ [Obj.record [] []]) ++
        [Obj.record [".f1"] [some zv']]) ++ [Obj.record [".f0", ".f1"] [some sv', some zv']] :=
      ⟨_, rfl⟩
    obtain ⟨a', haDef⟩ : ∃ a', a' = ((μ5 ++ [Obj.record [] []]) ++
        [Obj.record [".f1"] [some zv']]).length := ⟨_, rfl⟩
    have ha6 : nth? μ6 a' = some (.record [".f0", ".f1"] [some sv', some zv']) := by
      rw [hμ6, haDef]; exact nth?_append_length _ _
    have hext6 : Ext μ5 μ6 :=
      ⟨[Obj.record [] [], Obj.record [".f1"] [some zv'],
        Obj.record [".f0", ".f1"] [some sv', some zv']], by rw [hμ6]; simp⟩
    have hlen6 : μ5.length ≤ a' := by rw [haDef]; simp
    rw [← hμ6, ← haDef] at hargs
    have hlen56 := hext6.length_le
    have EC6 : EvalCtx (fun t => Term.let_ (.app (intoN tup rest) t) (.lit .unit)) :=
      (EvalCtx.let_ _).comp (EvalCtx.appR hrfn.value)
    have hseg6 : Steps μ5 Rst μ6 (.let_ (.app (intoN tup rest) (.loc a')) (.lit .unit)) := by
      rw [hRdef]; exact EC6.steps hargs
    obtain ⟨S6, hok6, ht6⟩ := hseg6.preserves hok5 ht5
    rcases StepsN.past hseg6 h5 with ⟨μx, ex, hst⟩ | ⟨m6, hm6, h6⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    have hfr6 := Framed.mark hfr5 hok5 hext6.length_le (fun l hl _ => hext6.nth_eq hl)
    have hout6 := hout5.ext hext6
    obtain ⟨B6, ht6i⟩ := (EvalCtx.let_ (.lit .unit)).typed ht6
    have hsv5 : sv.Clean T5 :=
      Term.Clean.mono (T := fun l => T l ∨ μv.length ≤ l)
        (fun x hx => by
          rcases hnew5 x hx with (h | h) | h
          · exact .inl h
          · exact .inr h.1
          · exact .inr (Nat.le_trans hlen2 h)) sv (Term.Clean.or sv hsvT hsvN)
    have hsv6 : sv.Clean (fun l => T5 l ∨ (μ5.length ≤ l ∧ l < μ6.length)) :=
      Term.Clean.or sv hsv5
        (Term.Clean.mono (fun _ h => Nat.le_trans hlen2 (Nat.le_trans hlen5 h.1)) sv hsvN)
    have hunf6 : Unfilled μ6 cs (fun x => F x ∧ ¬ Fi x) (k + 1) rest :=
      Unfilled.frame rest _ (k + 1) hrest
        (fun x hx => by
          have hT := hFT x hx.1
          rw [hext6.nth_eq (hfr5.bound x (hT5 x hT)), hchain5 x hT hx.2])
        (fun _ _ => rfl) hunf'
    have hrlt : r < μ5.length := nth?_lt _ _ _ hr5
    have IH := intoN_runs hR hrec (tup := tup) rest (k + 1) _ (fun x => F x ∧ ¬ Fi x) μ6 a' S6 B6
      sv' zv' cs hrest hrestR ha6 hsvv' (hsc _ hsv6) (hsok' hsvok)
      (fun h => by rw [hzne (shape_ne h)]; exact .tail hrr) hzv' (hext6.nth hr5)
      (fun e => by rw [e] at hlen6; exact Nat.lt_irrefl _ (Nat.lt_of_lt_of_le hrlt hlen6))
      (by rw [hlen]; simp; omega) hheads' hunf6
      (fun x hx => .inl (hT5 x (hFT x hx.1))) (fun h => hFr h.1)
      (fun h => by have := hfr5.bound a' (hT5 a' (hFT a' h.1)); omega)
      hfr6 (.inl (hT5 r hTr)) (.inr ⟨hlen6, nth?_lt _ _ _ ha6⟩) hout6 hok6 ht6i
    rcases StepsN.focus (C := fun t => Term.let_ t (.lit .unit)) (EvalCtx.let_ (.lit .unit)) hok6
        ht6 h6 with ⟨t', rfl, hrun, hnv⟩ | ⟨j7, μ7, w7, hj7, hw7, hcb7, hrest7⟩
    · have hf := (IH m6 μ' t' (by omega) hrun).1
      obtain ⟨Sx, hokx, htx⟩ := hrun.steps.preserves hok6 ht6i
      have hCx := EvalCtx.let_ (.lit .unit)
      rcases progress hokx htx with hv | ⟨μ1', t1, hst⟩ | ⟨q, hq⟩
      · exact (hnv hv).elim
      · exact ⟨fun hq => hq.no_step (hCx.step hst), fun hv => (hv.no_step (hCx.step hst)).elim⟩
      · refine ⟨fun hq' => ?_, fun hv => (hv.no_fault (hCx.fault hq)).elim⟩
        have := (hCx.fault hq).kind_unique hq'
        subst this
        exact hf hq
    · obtain ⟨rfl, hsame7, T7, hfr7, hsub7, hnew7, hout7⟩ := (IH j7 μ7 w7 (by omega) hcb7).2 hw7
      have hseg8 : Steps μ7 (.let_ (.lit .unit) (.lit .unit)) μ7 (.lit .unit) :=
        .step (.letV .lit) .refl
      rcases StepsN.past hseg8 hrest7 with ⟨μx, ex, hst⟩ | ⟨m8, _, h8⟩
      · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
      · obtain ⟨rfl, rfl⟩ := h8.of_value .lit
        refine ⟨fun hq => Value.lit.no_fault hq, fun _ => ⟨rfl, ?_, T7, hfr7,
          fun x hx => hsub7 x (.inl (hT5 x hx)), ?_, hout7⟩⟩
        · intro x hx hnx
          have hnFi : ¬ Fi x := fun h => hnx (.inr (hFiF x h))
          rw [hsame7 x (.inl (hT5 x hx))
              (fun h => h.elim (fun e => hnx (.inl e)) (fun h => hnx (.inr h.1))),
            hext6.nth_eq (hfr5.bound x (hT5 x hx)), hchain5 x hx hnFi]
        · intro x hx
          rcases hnew7 x hx with (h | h) | h
          · rcases hnew5 x h with (h | h) | h
            · exact .inl h
            · exact .inr (by omega)
            · exact .inr (by omega)
          · exact .inr (by omega)
          · exact .inr (by omega)

/-- So a chain is a function that fills a record in place without reading what was not
written. -/
theorem intoN_fillsR (hR : ClosedFns R) {NN : Nat}
    (hrec : ∀ m, m < NN → ∀ G, R G → FillsOwnN R m G) {tup : Bool} {ls : List String}
    {ms : List Member} (hall : AllOk ms) (hallR : MembersOkR R NN ms) (hheads : HeadsN ls 0 ms) :
    FillsR R NN (intoN tup ms) (chainFill ls ms) := by
  intro T F μ a S A sv b ha hsv hsvT hsvok hpre hFT hFa hfr hTa hout hok ht m μ' e' hm h'
  obtain ⟨hFb, cs, hr, hl, hu⟩ := hpre
  have hab : a ≠ b := fun e => hFa (e ▸ hFb)
  obtain ⟨hf, hv⟩ := intoN_runs hR hrec (tup := tup) (r := b) (ls := ls) ms 0 T
    (fun x => F x ∧ x ≠ b) μ a S A sv (.loc b) cs hall hallR ha hsv hsvT hsvok (fun _ => .loc) .loc
    hr hab (by simp [hl]) hheads hu (fun x hx => hFT x hx.1) (fun h => h.2 rfl) (fun h => hFa h.1)
    hfr (hFT b hFb) hTa hout hok ht m μ' e' hm h'
  refine ⟨hf, fun hval => ?_⟩
  obtain ⟨he, hsame, hT'⟩ := hv hval
  exact ⟨he, fun x hx hnx => hsame x hx
    (fun h => h.elim (fun e => hnx (e ▸ hFb)) (fun h => hnx h.1)), hT'⟩

set_option maxHeartbeats 4000000 in
/--
`newIntoN`, called with a source that is `Ok R`, from a store where what is
outside the marked addresses is written: a run of fewer than `NN` steps is
never about to read what was not written. (Where it has stopped is
`newIntoN_stops`.)
-/
theorem newIntoN_runs (hR : ClosedFns R) {NN : Nat}
    (hrec : ∀ m, m < NN → ∀ G, R G → FillsOwnN R m G) {tup : Bool} {ls : List String}
    {ms : List Member} {μ : Store} {S : Ctx} {A : Ty} {a0 : Nat} {sv : Term} {T : Nat → Prop}
    (hall : AllOk ms) (hallR : MembersOkR R NN ms) (hheads : HeadsN ls 0 ms)
    (hlen : ls.length = ms.length) (ha0 : nth? μ a0 = some (.record [".f0"] [some sv]))
    (hsv : Value sv) (hsvok : sv.Ok R) (hsvT : sv.Clean T) (hfr0 : Framed T μ)
    (hout0 : OkOut R T μ) (hok : StoreOk S μ)
    (ht : HasType S [] (.app (newIntoN tup ls ms) (.loc a0)) A)
    {m : Nat} {μ' : Store} {e' : Term} (hm : m < NN)
    (h' : StepsN m μ (.app (newIntoN tup ls ms) (.loc a0)) μ' e') :
    ¬ Fault .unwritten μ' e' := by
  have hfnI := initN_fn ms hall
  have hfnC := intoN_fn tup ms hall
  have i0 : idx? [".f0"] ".f0" = some 0 := by simp [idx?]
  have ha0lt := nth?_lt _ _ _ ha0
  obtain ⟨r, hrdef⟩ : ∃ r, r = μ.length := ⟨_, rfl⟩
  obtain ⟨K, hK⟩ : ∃ K, K = Term.let_ (.app (intoN tup ms)
      (.argCons ".f0" (.proj (.loc a0) ".f0") (.argCons ".f1" (.var 0) .recNil))) (.var 1) :=
    ⟨_, rfl⟩
  have hblank : ∀ σ : Nat → Term, (blankN ls ms).subst σ = blankN ls ms := by
    intro σ
    show Term.let_ (.rnew ls) (.let_ (.app ((initN ms).subst _) (.var 0)) (.var 1)) = _
    rw [hfnI.subst]
    rfl
  have hcall : Step μ (.app (newIntoN tup ls ms) (.loc a0)) μ
      (.let_ (.let_ (.lit .unit) (blankN ls ms)) K) := by
    have e : (Term.let_ (.let_ (.lit .unit) (blankN ls ms))
        (.let_ (.app (intoN tup ms)
            (.argCons ".f0" (.proj (.var 1) ".f0") (.argCons ".f1" (.var 0) .recNil)))
          (.var 1))).subst (instTm2 (.loc a0) (newIntoN tup ls ms)) =
        .let_ (.let_ (.lit .unit) (blankN ls ms)) K := by
      show Term.let_ (.let_ (.lit .unit) ((blankN ls ms).subst _))
        (.let_ (.app ((intoN tup ms).subst _)
            (.argCons ".f0" (.proj (.loc a0) ".f0") (.argCons ".f1" (.var 0) .recNil)))
          (.var 1)) = _
      rw [hblank, hfnC.subst, hK]
    rw [← e]
    exact Step.betaFix .loc
  -- the record is made
  obtain ⟨μ1, hμ1⟩ : ∃ μ1, μ1 = μ ++ [Obj.record ls (List.replicate ls.length none)] := ⟨_, rfl⟩
  have hlen1 : μ1.length = μ.length + 1 := by rw [hμ1]; simp
  have hr1 : nth? μ1 r = some (.record ls (List.replicate ls.length none)) := by
    rw [hμ1, hrdef]; exact nth?_append_length _ _
  have ECi : EvalCtx (fun t => Term.let_ (.let_ t (.loc r)) K) :=
    (EvalCtx.let_ K).comp (EvalCtx.let_ (.loc r))
  have hsegA : Steps μ (.app (newIntoN tup ls ms) (.loc a0)) μ1
      (.let_ (.let_ (.app (initN ms) (.loc r)) (.loc r)) K) := by
    refine .step hcall (.step (.let_ (.letV .lit)) ?_)
    rw [show (blankN ls ms).subst0 (.lit .unit) = blankN ls ms from hblank _]
    refine .step (.let_ (.let_ .newRecord)) (.step (.let_ (.letV .loc)) ?_)
    have e : (Term.let_ (.app (initN ms) (.var 0)) (.var 1)).subst0 (.loc μ.length) =
        .let_ (.app (initN ms) (.loc r)) (.loc r) := by
      show Term.let_ (.app ((initN ms).subst _) (.loc μ.length)) (.loc μ.length) = _
      rw [hfnI.subst, hrdef]
    rw [e, hμ1]
    exact .refl
  obtain ⟨S1, hok1, ht1⟩ := hsegA.preserves hok ht
  rcases StepsN.past hsegA h' with ⟨μx, ex, hst⟩ | ⟨m1, hm1, h1⟩
  · exact fun hq => hq.no_step hst
  obtain ⟨Bi, hti⟩ := ECi.typed ht1
  have hG := initN_stops (r := r) (ls := ls) ms 0 μ1 S1 Bi (.loc r) _ hall .loc .loc hr1
    (by simp [hlen]) (fun m _ hm => nth?_replicate_blank _ _ (by simpa using hm)) hheads hok1 hti
  -- and the records inside it
  rcases StepsN.focus (C := fun t => Term.let_ (.let_ t (.loc r)) K) ECi hok1 ht1 h1 with
    ⟨t', rfl, hrun, hnv⟩ | ⟨j2, μ2, w2, hj2, hw2, hcb2, hrest2⟩
  · intro hq
    obtain ⟨Si, hoki, hti'⟩ := hrun.steps.preserves hok1 hti
    rcases progress hoki hti' with hv | ⟨μ1', t1, hst⟩ | ⟨q, hq0⟩
    · exact hnv hv
    · exact hq.no_step (ECi.step hst)
    · have he := (hG μ' t' hrun.steps hq0.stuck).1
      rw [he] at hq0
      exact Value.lit.no_fault hq0
  obtain ⟨rfl, hl2, hsame2, cs2, hr2, hcl2, _, hunf2⟩ := hG μ2 w2 hcb2.steps hw2.stuck
  -- the record is handed to the chain
  obtain ⟨μ4, hμ4⟩ : ∃ μ4, μ4 = ((μ2 ++ [Obj.record [] []]) ++
      [Obj.record [".f1"] [some (.loc r)]]) ++
      [Obj.record [".f0", ".f1"] [some sv, some (.loc r)]] := ⟨_, rfl⟩
  obtain ⟨a, haDef⟩ : ∃ a, a = ((μ2 ++ [Obj.record [] []]) ++
      [Obj.record [".f1"] [some (.loc r)]]).length := ⟨_, rfl⟩
  have ha02 : nth? μ2 a0 = some (.record [".f0"] [some sv]) := by
    rw [hsame2 a0 (by omega) (by omega), hμ1]; exact nth?_append_left _ _ _ _ ha0
  have EC : EvalCtx (fun t => Term.let_ (.app (intoN tup ms) t) (.loc r)) :=
    (EvalCtx.let_ _).comp (EvalCtx.appR hfnC.value)
  have hsegC : Steps μ2 (.let_ (.let_ (.lit .unit) (.loc r)) K) μ4
      (.let_ (.app (intoN tup ms) (.loc a)) (.loc r)) := by
    refine .step (.let_ (.letV .lit)) (.step (.letV .loc) ?_)
    have e : K.subst0 (.loc r) = .let_ (.app (intoN tup ms)
        (.argCons ".f0" (.proj (.loc a0) ".f0") (.argCons ".f1" (.loc r) .recNil))) (.loc r) := by
      rw [hK]
      show Term.let_ (.app ((intoN tup ms).subst _)
        (.argCons ".f0" (.proj (.loc a0) ".f0") (.argCons ".f1" (.loc r) .recNil))) (.loc r) = _
      rw [hfnC.subst]
    show Steps μ2 (K.subst0 (.loc r)) μ4 _
    rw [e, hμ4, haDef]
    exact EC.steps (.step (.argConsL (.projRead .loc ha02 i0 rfl))
      (.step (.argConsR hsv (.argConsR .loc .mkRecNil))
        (.step (.argConsR hsv (.mkArgCons .loc .loc (nth?_append_length _ _)))
          (.step (.mkArgCons hsv .loc (nth?_append_length _ _)) .refl))))
  have hext24 : Ext μ2 μ4 :=
    ⟨[Obj.record [] [], Obj.record [".f1"] [some (.loc r)],
      Obj.record [".f0", ".f1"] [some sv, some (.loc r)]], by rw [hμ4]; simp⟩
  have ha4 : nth? μ4 a = some (.record [".f0", ".f1"] [some sv, some (.loc r)]) := by
    rw [hμ4, haDef]; exact nth?_append_length _ _
  have hage : μ2.length ≤ a := by rw [haDef]; simp
  have halt := nth?_lt _ _ _ ha4
  have hlen24 := hext24.length_le
  obtain ⟨S4, hok4, ht4⟩ :=
    (hsegA.trans ((ECi.steps hcb2.steps).trans hsegC)).preserves hok ht
  rcases StepsN.past hsegC hrest2 with ⟨μx, ex, hst⟩ | ⟨m4, hm4, h4⟩
  · exact fun hq => hq.no_step hst
  have hfr := Framed.mark (μ2 := μ4) hfr0 hok (by omega) (fun l hl _ => by
    rw [hext24.nth_eq (by omega), hsame2 l (by omega) (by omega), hμ1]
    exact nth?_append_lt _ _ hl)
  have hout4 : OkOut R (fun l => T l ∨ (μ.length ≤ l ∧ l < μ4.length)) μ4 := by
    intro l o hT hl
    have hlt : l < μ.length := by
      apply Nat.lt_of_not_le
      intro h
      exact hT (.inr ⟨h, nth?_lt _ _ _ hl⟩)
    rw [hext24.nth_eq (by omega), hsame2 l (by omega) (by omega), hμ1,
      nth?_append_lt _ _ hlt] at hl
    exact hout0 l o (fun h => hT (.inl h)) hl
  obtain ⟨B4, ht4i⟩ := (EvalCtx.let_ (.loc r)).typed ht4
  have hr4 := hext24.nth hr2
  have hsvN : sv.Clean (fun l => μ.length ≤ l) := hok.cell_closed ha0 List.mem_cons_self
  have hunf4 : Unfilled μ4 cs2 (fun x => μ1.length ≤ x ∧ x < μ2.length) 0 ms :=
    Unfilled.frame ms _ 0 hall (fun x hx => hext24.nth_eq hx.2) (fun _ _ => rfl) hunf2
  have IH := intoN_runs hR hrec (tup := tup) (r := r) (ls := ls) ms 0 _
    (fun x => μ1.length ≤ x ∧ x < μ2.length) μ4 a S4 B4 sv (.loc r) cs2 hall hallR ha4 hsv
    (Term.Clean.or sv hsvT (Term.Clean.mono (fun _ h => h.1) sv hsvN)) hsvok
    (fun _ => .loc) .loc hr4 (by omega) (by rw [hcl2]; simp [hlen]) hheads hunf4
    (fun x hx => .inr (by omega)) (fun h => by omega) (fun h => by omega) hfr
    (.inr (by omega)) (.inr ⟨by omega, halt⟩) hout4 hok4 ht4i
  -- the chain runs, and then the record is what is handed back
  rcases StepsN.focus (C := fun t => Term.let_ t (.loc r)) (EvalCtx.let_ (.loc r)) hok4 ht4 h4
    with ⟨t', rfl, hrun, hnv⟩ | ⟨j5, μ5, w5, hj5, hw5, hcb5, hrest5⟩
  · intro hq
    have hf := (IH m4 μ' t' (by omega) hrun).1
    obtain ⟨Sx, hokx, htx⟩ := hrun.steps.preserves hok4 ht4i
    have hCx := EvalCtx.let_ (.loc r)
    rcases progress hokx htx with hv | ⟨μ1', t1, hst⟩ | ⟨q, hq0⟩
    · exact hnv hv
    · exact hq.no_step (hCx.step hst)
    · have := (hCx.fault hq0).kind_unique hq
      subst this
      exact hf hq0
  · obtain ⟨rfl, _⟩ := (IH j5 μ5 w5 (by omega) hcb5).2 hw5
    have hseg6 : Steps μ5 (.let_ (.lit .unit) (.loc r)) μ5 (.loc r) := .step (.letV .lit) .refl
    rcases StepsN.past hseg6 hrest5 with ⟨μx, ex, hst⟩ | ⟨m6, _, h6⟩
    · exact fun hq => hq.no_step hst
    · obtain ⟨rfl, rfl⟩ := h6.of_value .loc
      exact fun hq => Value.loc.no_fault hq

/-! ## Records inside records, to any depth -/

mutual
/-- The code for each value in the tree is `Ok R` at a source that is. -/
def Tree.OkR (R : Term → Prop) : Tree → Prop
  | .val _ E => ∀ t : Term, t.Ok R → (E t).Ok R
  | .inl _ E _ _ ts => (∀ t : Term, t.Ok R → (E t).Ok R) ∧ Tree.AllOkR R ts
def Tree.AllOkR (R : Term → Prop) : List Tree → Prop
  | [] => True
  | t :: ts => t.OkR R ∧ Tree.AllOkR R ts
end

mutual
theorem Tree.member_okR (hR : ClosedFns R) {NN : Nat}
    (hrec : ∀ m, m < NN → ∀ G, R G → FillsOwnN R m G) :
    ∀ t : Tree, t.Ok → t.OkR R → t.member.OkR R NN
  | .val l E, _, hr => by
    simp only [Tree.OkR] at hr
    simp only [Tree.member, Member.OkR]
    exact hr
  | .inl l E tup ils ts, h, hr => by
    simp only [Tree.Ok] at h
    simp only [Tree.OkR] at hr
    obtain ⟨hE, hheads, hlen, hts⟩ := h
    have hall := Tree.members_ok ts hts
    simp only [Tree.member, Member.OkR]
    exact ⟨hr.1, intoN_fillsR hR hrec hall (Tree.members_okR hR hrec ts hts hr.2) hheads⟩
theorem Tree.members_okR (hR : ClosedFns R) {NN : Nat}
    (hrec : ∀ m, m < NN → ∀ G, R G → FillsOwnN R m G) :
    ∀ ts : List Tree, Tree.AllOk ts → Tree.AllOkR R ts → MembersOkR R NN (Tree.members ts)
  | [], _, _ => by
    simp only [Tree.members]
    exact fun _ h => by cases h
  | t :: ts, h, hr => by
    simp only [Tree.AllOk] at h
    simp only [Tree.AllOkR] at hr
    simp only [Tree.members]
    intro m hm
    cases hm with
    | head => exact Tree.member_okR hR hrec t h.1 hr.1
    | tail _ hm => exact Tree.members_okR hR hrec ts h.2 hr.2 m hm
end

/--
`convert` at a record whose members are as `ts` says, called with a source
that is `Ok R`, where the code for each member's value is `Ok R` at such a
source: no run of the call is ever about to read what was not written.
-/
theorem newIntoN_tree_runs (hR : ClosedFns R) (hF : ∀ G, R G → FillsOwn R G) {tup : Bool}
    {ls : List String} {ts : List Tree} {μ : Store} {S : Ctx} {A : Ty} {a0 : Nat} {sv : Term}
    {T : Nat → Prop} (hts : Tree.AllOk ts) (htsR : Tree.AllOkR R ts)
    (hheads : HeadsN ls 0 (Tree.members ts)) (hlen : ls.length = ts.length)
    (ha0 : nth? μ a0 = some (.record [".f0"] [some sv])) (hsv : Value sv) (hsvok : sv.Ok R)
    (hsvT : sv.Clean T) (hfr : Framed T μ) (hout : OkOut R T μ) (hok : StoreOk S μ)
    (ht : HasType S [] (.app (newIntoN tup ls (Tree.members ts)) (.loc a0)) A)
    {μ' : Store} {e' : Term}
    (h' : Steps μ (.app (newIntoN tup ls (Tree.members ts)) (.loc a0)) μ' e') :
    ¬ Fault .unwritten μ' e' := by
  obtain ⟨m, hm⟩ := h'.counted
  have hrec : ∀ j, j < m + 1 → ∀ G, R G → FillsOwnN R j G := fun j _ G hG => (hF G hG).upTo j
  exact newIntoN_runs hR hrec (Tree.members_ok ts hts) (Tree.members_okR hR hrec ts hts htsR)
    hheads (by rw [Tree.members_length]; exact hlen) ha0 hsv hsvok hsvT hfr hout hok ht
    (Nat.lt_succ_self m) hm

/-! ## What the caller reads of the new record -/

/-- The members `ps` of a term, one inside the other: `t.a.y` is `projs ["a", "y"] t`. -/
def projs : List String → Term → Term
  | [], t => t
  | l :: ps, t => projs ps (.proj t l)

theorem projs_ctx : ∀ ps : List String, EvalCtx (projs ps)
  | [] => EvalCtx.id
  | l :: ps => (projs_ctx ps).comp (Around.proj l).ctx

mutual
/-- Whether the members `ps` name are in the tree: each but the last a record inside. -/
def Tree.subB : Tree → List String → Bool
  | .val _ _, ps => ps.isEmpty
  | .inl _ _ _ _ _, [] => true
  | .inl _ _ _ ils ts, l :: ps =>
    match idx? ils l with
    | some i => Tree.atB ts i ps
    | none => false
def Tree.atB : List Tree → Nat → List String → Bool
  | [], _, _ => false
  | t :: _, 0, ps => t.subB ps
  | _ :: ts, i + 1, ps => Tree.atB ts i ps
end

/-- Whether the members `ps` name are in a record with the members `ls`, which are as `ts`
says. -/
def Tree.pathB (ls : List String) (ts : List Tree) : List String → Bool
  | [] => true
  | l :: ps =>
    match idx? ls l with
    | some i => Tree.atB ts i ps
    | none => false

theorem Filled.tail {μ : Store} {cs : Cells} {F : Nat → Prop} {k : Nat} {m : Member}
    {rest : List Member} (h : Filled μ cs F k (m :: rest)) : Filled μ cs F (k + 1) rest := by
  cases m with
  | val l E => exact h.2
  | inl l E g ils I P => exact h.2

mutual
theorem Tree.sub_reads {S : Ctx} {μ : Store} (hok : StoreOk S μ) :
    ∀ (t : Tree) (ps : List String) (r : Nat) (ls : List String) (cs : Cells) (F : Nat → Prop)
      (k : Nat) (rest : List Member),
      nth? μ r = some (.record ls cs) → Filled μ cs F k (t.member :: rest) → t.subB ps = true →
      ∃ c, nth? cs k = some (some c) ∧ ∃ v, Value v ∧ Steps μ (projs ps c) μ v
  | .val l E, ps, r, ls, cs, F, k, rest, hr, hf, hp => by
    simp only [Tree.member] at hf
    obtain ⟨⟨v, hv⟩, _⟩ := hf
    simp only [Tree.subB, List.isEmpty_iff] at hp
    subst hp
    exact ⟨v, hv, v, (hok.recCell hr hv).1, .refl⟩
  | .inl l E tup ils ts, ps, r, ls, cs, F, k, rest, hr, hf, hp => by
    simp only [Tree.member] at hf
    obtain ⟨⟨b, Fi, hc, hpost, _⟩, _⟩ := hf
    obtain ⟨_, cs', hb, _, hfill⟩ := hpost
    refine ⟨.loc b, hc, ?_⟩
    cases ps with
    | nil => exact ⟨.loc b, .loc, .refl⟩
    | cons l2 ps2 =>
      simp only [Tree.subB] at hp
      split at hp
      · rename_i i hi
        obtain ⟨c, hcell, v, hv, hsteps⟩ := Tree.at_reads hok ts i ps2 b ils cs' _ 0 hb hfill hp
        rw [Nat.zero_add] at hcell
        exact ⟨v, hv, Steps.trans
          ((projs_ctx ps2).steps (.step (.projRead .loc hb hi hcell) .refl)) hsteps⟩
      · cases hp
theorem Tree.at_reads {S : Ctx} {μ : Store} (hok : StoreOk S μ) :
    ∀ (ts : List Tree) (i : Nat) (ps : List String) (r : Nat) (ls : List String) (cs : Cells)
      (F : Nat → Prop) (k : Nat),
      nth? μ r = some (.record ls cs) → Filled μ cs F k (Tree.members ts) →
      Tree.atB ts i ps = true →
      ∃ c, nth? cs (k + i) = some (some c) ∧ ∃ v, Value v ∧ Steps μ (projs ps c) μ v
  | [], i, ps, r, ls, cs, F, k, hr, hf, hp => by simp [Tree.atB] at hp
  | t :: ts, 0, ps, r, ls, cs, F, k, hr, hf, hp => by
    simp only [Tree.members] at hf
    simp only [Tree.atB] at hp
    exact Tree.sub_reads hok t ps r ls cs F k _ hr hf hp
  | t :: ts, i + 1, ps, r, ls, cs, F, k, hr, hf, hp => by
    simp only [Tree.members] at hf
    simp only [Tree.atB] at hp
    obtain ⟨c, hc, h⟩ := Tree.at_reads hok ts i ps r ls cs F (k + 1) hr hf.tail hp
    exact ⟨c, by rw [show k + (i + 1) = k + 1 + i by omega]; exact hc, h⟩
end

/-- Reading members that are in the tree, of a record that is filled, comes to a value. -/
theorem Tree.path_reads {S : Ctx} {μ : Store} (hok : StoreOk S μ) {ts : List Tree}
    {ps : List String} {r : Nat} {ls : List String} {cs : Cells} {F : Nat → Prop}
    (hr : nth? μ r = some (.record ls cs)) (hf : Filled μ cs F 0 (Tree.members ts))
    (hp : Tree.pathB ls ts ps = true) : ∃ v, Value v ∧ Steps μ (projs ps (.loc r)) μ v := by
  cases ps with
  | nil => exact ⟨.loc r, .loc, .refl⟩
  | cons l ps =>
    simp only [Tree.pathB] at hp
    split at hp
    · rename_i i hi
      obtain ⟨c, hcell, v, hv, hsteps⟩ := Tree.at_reads hok ts i ps r ls cs F 0 hr hf hp
      rw [Nat.zero_add] at hcell
      exact ⟨v, hv, Steps.trans
        ((projs_ctx ps).steps (.step (.projRead .loc hr hi hcell) .refl)) hsteps⟩
    · cases hp

/--
**`convert` at a record with records inside it, and what is read of the
result, never reads what was not written.** The program is `convert(s).p`:
`newIntoN` for the members `ts` called with a source `s` whose only
`newArray` and `newPrim` are inside functions of `R`, as are those of the
code for each member's value, and then the members `ps` read of what it
returns, each of which is in the tree. However long it runs, starting with
nothing in the store, it is never about to read a cell or a member that was
not written.
-/
theorem nested_never_unwritten (hR : ClosedFns R) (hF : ∀ G, R G → FillsOwn R G) {tup : Bool}
    {ls : List String} {ts : List Tree} {ps : List String} {s : Term}
    (hts : Tree.AllOk ts) (htsR : Tree.AllOkR R ts) (hheads : HeadsN ls 0 (Tree.members ts))
    (hlen : ls.length = ts.length) (hpath : Tree.pathB ls ts ps = true) (hs : s.Ok R)
    {A : Ty} {μ' : Store} {e' : Term}
    (ht : HasType [] []
      (projs ps (.app (newIntoN tup ls (Tree.members ts)) (.argCons ".f0" s .recNil))) A)
    (h' : Steps [] (projs ps (.app (newIntoN tup ls (Tree.members ts))
      (.argCons ".f0" s .recNil))) μ' e') : ¬ Fault .unwritten μ' e' := by
  obtain ⟨Fn, hFn⟩ : ∃ Fn, Fn = newIntoN tup ls (Tree.members ts) := ⟨_, rfl⟩
  rw [← hFn] at ht h'
  have hFv : Value Fn := by rw [hFn]; exact .fixfn
  obtain ⟨m, hm⟩ := h'.counted
  have hrec : ∀ j, j < m + 1 → ∀ G, R G → FillsOwnN R j G := fun j _ G hG => (hF G hG).upTo j
  have hP := projs_ctx ps
  have ECs : EvalCtx (fun t => projs ps (.app Fn (.argCons ".f0" t .recNil))) :=
    hP.comp ((EvalCtx.appR hFv).comp (EvalCtx.argConsL ".f0" .recNil))
  have ECa : EvalCtx (fun t => projs ps (.app Fn t)) := hP.comp (EvalCtx.appR hFv)
  -- the source is a program's
  rcases ok_call_out hR (fun G hG => hrec m (Nat.lt_succ_self m) G hG) ECs (Framed.none [])
      (t0 := s) (Term.clean_none s) hs (fun _ _ _ h => (nth?_nil h).elim) storeOk_empty ht hm with
    ⟨hnf, _⟩ | ⟨j, μv, w, Sv, hj, hw, hcb, hrest, hwc, hwok, houtv, hfrv, _, hokv, htv⟩
  · exact hnf
  -- the argument record is made
  obtain ⟨μ1, hμ1⟩ : ∃ μ1, μ1 = (μv ++ [Obj.record [] []]) ++ [Obj.record [".f0"] [some w]] :=
    ⟨_, rfl⟩
  obtain ⟨a0, ha0Def⟩ : ∃ a0, a0 = (μv ++ [Obj.record [] []]).length := ⟨_, rfl⟩
  have hsegB : Steps μv (projs ps (.app Fn (.argCons ".f0" w .recNil))) μ1
      (projs ps (.app Fn (.loc a0))) := by
    rw [hμ1, ha0Def]
    exact ECa.steps (.step (.argConsR hw .mkRecNil)
      (.step (.mkArgCons hw .loc (nth?_append_length _ _)) .refl))
  obtain ⟨S1, hok1, ht1⟩ := hsegB.preserves hokv htv
  rcases StepsN.past hsegB hrest with ⟨μx, ex, hst⟩ | ⟨m1, hm1, h1⟩
  · exact fun hq => hq.no_step hst
  have hext1 : Ext μv μ1 :=
    ⟨[Obj.record [] [], Obj.record [".f0"] [some w]], by rw [hμ1]; simp⟩
  have ha0 : nth? μ1 a0 = some (.record [".f0"] [some w]) := by
    rw [hμ1, ha0Def]; exact nth?_append_length _ _
  have hfr1 := Framed.mark hfrv hokv hext1.length_le (fun l hl _ => hext1.nth_eq hl)
  have hout1 := houtv.ext hext1
  obtain ⟨B, hwB⟩ := ECs.typed htv
  have hwN : w.Clean (fun l => μv.length ≤ l) := by
    have h := hwB.closed
    rw [← hokv.1] at h
    exact h
  have hwT : w.Clean (fun l => False ∨ (μv.length ≤ l ∧ l < μ1.length)) :=
    Term.Clean.or w hwc (Term.Clean.mono (fun _ h => h.1) w hwN)
  obtain ⟨B1, ht1i⟩ := hP.typed ht1
  rw [hFn] at ht1i
  -- the call runs
  rcases StepsN.focus (C := projs ps) hP hok1 ht1 h1 with
    ⟨t', rfl, hrun, hnv⟩ | ⟨j5, μ5, w5, hj5, hw5, hcb5, hrest5⟩
  · intro hq
    rw [hFn] at hrun
    have hf := newIntoN_tree_runs hR hF hts htsR hheads hlen ha0 hw hwok hwT hfr1 hout1 hok1
      ht1i hrun.steps
    obtain ⟨Sx, hokx, htx⟩ := hrun.steps.preserves hok1 ht1i
    rcases progress hokx htx with hv | ⟨μ1', t1, hst⟩ | ⟨q, hq0⟩
    · exact hnv hv
    · exact hq.no_step (hP.step hst)
    · have := (hP.fault hq0).kind_unique hq
      subst this
      exact hf hq0
  -- and the members are read of the record it returns, which is filled
  rw [hFn] at hcb5
  obtain ⟨rfl, cs, F, hr, _, hfill⟩ :=
    (newIntoN_tree_stops hts hheads hlen ha0 hw hok1 ht1i hcb5.steps hw5.stuck).2 hw5
  obtain ⟨S5, hok5, _⟩ := hcb5.steps.preserves hok1 ht1i
  obtain ⟨v, hv, hread⟩ := Tree.path_reads hok5 hr hfill hpath
  rcases StepsN.past hread hrest5 with ⟨μx, ex, hst⟩ | ⟨m6, _, h6⟩
  · exact fun hq => hq.no_step hst
  · obtain ⟨rfl, rfl⟩ := h6.of_value hv
    exact fun hq => hv.no_fault hq

end HobbesCore
