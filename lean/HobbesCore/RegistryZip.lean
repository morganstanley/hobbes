/-
`zipWith` fills what it allocates, in the sense of `HobbesCore/Programs.lean`,
whatever function it is handed and whatever `element`s it reads its arguments
by, as long as they are `Ok R`.

The loop's step is a closure `zipWith` makes: it holds the function, the two
arguments and the new array. Each turn runs `f(element(xs, i), element(ys, i))`
and writes what comes back. That term names the function and the two
arguments, which cannot reach the new array, the closure or the loop's own
records, so it is a program's run from a store with an array being filled
(`ok_call`).

That the function is one, so that the closure shares it and does not copy it,
is from the type: the closure's type hides the type of what it holds, and the
typing of `eachRangeC`, which unpacks it, is what ties the two together.
-/
import HobbesCore.RegistryConcat
import HobbesCore.FillZip

namespace HobbesCore

variable {R : Term → Prop} {T : Nat → Prop}

/-! ## What the types say -/

theorem applyC_arg {S Γ : Ctx} {X Y F : Ty}
    (h : HasType S Γ applyCFn (.fn (.record (.rowCons ".f0" X (.rowCons ".f1" Y .rowNil))) F)) :
    ∃ Rt X1 X2 B, X = .ex (.record Rt) ∧
      Rt.field? ".f0" = some (.fn (.record (.rowCons ".f0" X1 (.rowCons ".f1" X2 .rowNil))) B) ∧
      Rt.field? ".f1" = some X1 := by
  unfold applyCFn at h
  cases h with
  | fixfn hb =>
    cases hb with
    | unpack he hbody =>
      cases he with
      | proj hv hf =>
        cases hv with
        | var hl =>
          cases hl
          simp [Ty.field?] at hf
          subst hf
          cases hbody with
          | app hfn harg =>
            cases hfn with
            | proj hv0 hf0 =>
              cases hv0 with
              | var hl0 =>
                cases hl0
                cases harg with
                | argCons h1 hr1 =>
                  cases hr1 with
                  | argCons h2 hnil =>
                    cases hnil
                    cases h1 with
                    | proj hv1 hf1 =>
                      cases hv1 with
                      | var hl1 =>
                        cases hl1
                        exact ⟨_, _, _, _, rfl, hf0, hf1⟩

theorem eachRangeC_arg {S Γ : Ctx} {X Y Z F : Ty}
    (h : HasType S Γ eachRangeCFn
      (.fn (.record (.rowCons ".f0" X (.rowCons ".f1" Y (.rowCons ".f2" Z .rowNil)))) F)) :
    ∃ Rt X1 X2 B, X = .ex (.record Rt) ∧
      Rt.field? ".f0" = some (.fn (.record (.rowCons ".f0" X1 (.rowCons ".f1" X2 .rowNil))) B) ∧
      Rt.field? ".f1" = some X1 := by
  unfold eachRangeCFn at h
  cases h with
  | fixfn hb =>
    cases hb with
    | ite _ ht _ =>
      cases ht with
      | let_ happ _ =>
        cases happ with
        | app hfn harg =>
          cases harg with
          | argCons h0 hr1 =>
            cases hr1 with
            | argCons _ hnil =>
              cases hnil
              cases h0 with
              | proj hv hf =>
                cases hv with
                | var hl =>
                  cases hl
                  simp [Ty.field?] at hf
                  subst hf
                  exact applyC_arg hfn

/-- The closure's function reads a function from the first member of what the closure holds. -/
theorem zipLam_arg {el1 el2 : Term} {S Γ : Ctx} {E I Q : Ty}
    (h : HasType S Γ (zipLam el1 el2)
      (.fn (.record (.rowCons ".f0" E (.rowCons ".f1" I .rowNil))) Q)) :
    ∃ Rw B C, E = .record Rw ∧ Rw.field? ".f0" = some (.fn B C) := by
  unfold zipLam at h
  cases h with
  | lam hb =>
    cases hb with
    | let_ _ h1 =>
      cases h1 with
      | let_ _ h2 =>
        cases h2 with
        | let_ _ h3 =>
          cases h3 with
          | let_ h4 h5 =>
            cases h5 with
            | let_ _ h6 =>
              cases h6 with
              | aset _ _ hval =>
                cases hval with
                | app hf _ =>
                  cases hf with
                  | var hl =>
                    cases hl
                    cases h4 with
                    | proj hpp hfld =>
                      cases hpp with
                      | proj hv hfld0 =>
                        cases hv with
                        | var hl3 =>
                          cases hl3
                          simp [Ty.field?] at hfld0
                          subst hfld0
                          exact ⟨_, _, _, rfl, hfld⟩

theorem zipCloRec_inv {el1 el2 a r : Term} {S Γ : Ctx} {X : Ty}
    (h : HasType S Γ (.recCons ".f0" (zipLam el1 el2)
      (.recCons ".f1" (.recCons ".f0" (.proj a ".f0")
          (.recCons ".f1" (.proj a ".f1")
            (.recCons ".f2" (.proj a ".f2")
              (.recCons ".f3" r .recNil))))
        .recNil)) X) :
    ∃ Az Af Rr, X = .record (.rowCons ".f0" Az
        (.rowCons ".f1" (.record (.rowCons ".f0" Af Rr)) .rowNil)) ∧
      HasType S Γ (zipLam el1 el2) Az ∧ HasType S Γ (.proj a ".f0") Af := by
  cases h with
  | recCons hz hrest =>
    cases hrest with
    | recCons henv hnil =>
      cases hnil
      cases henv with
      | recCons h0 _ => exact ⟨_, _, _, rfl, hz, h0⟩

/-- `zipWith` is of a function and two arrays. -/
theorem zipWithG_arg {el1 el2 : Term} {S : Ctx} {Aarg A : Ty} {v : Term}
    (hf : HasType S [] (zipWithG el1 el2) (.fn Aarg A)) (ha : HasType S [] v Aarg) :
    ∃ B0 C0 B C, HasType S [] (.proj v ".f1") (.arr B0) ∧
      HasType S [] (.proj v ".f2") (.arr C0) ∧ HasType S [] (.proj v ".f0") (.fn B C) := by
  unfold zipWithG at hf
  cases hf with
  | fixfn hbody =>
    cases hbody with
    | let_ hmin hr1 =>
      cases hmin with
      | app _ harg =>
        cases harg with
        | argCons hl1 harg2 =>
          cases harg2 with
          | argCons hl2 hnil =>
            cases hnil
            cases hl1 with
            | alen hp1 =>
              cases hl2 with
              | alen hp2 =>
                cases hp1 with
                | proj hv1 hfld1 =>
                  cases hv1 with
                  | var hlk1 =>
                    cases hlk1
                    cases hp2 with
                    | proj hv2 hfld2 =>
                      cases hv2 with
                      | var hlk2 =>
                        cases hlk2
                        cases hr1 with
                        | let_ _ hr2 =>
                          cases hr2 with
                          | let_ happ _ =>
                            cases happ with
                            | app hloop harg =>
                              cases harg with
                              | argCons hclo hrest =>
                                cases hrest with
                                | argCons _ hrest2 =>
                                  cases hrest2 with
                                  | argCons _ hnil2 =>
                                    cases hnil2
                                    obtain ⟨Rt, X1, X2, Bq, rfl, hRt0, hRt1⟩ :=
                                      eachRangeC_arg hloop
                                    unfold zipClo at hclo
                                    cases hclo with
                                    | @pack _ _ _ _ W hrec =>
                                      obtain ⟨Az, Af, Rr, hX, hz, h0⟩ := zipCloRec_inv hrec
                                      have hX' : Rt.subst (instTy W) = .rowCons ".f0" Az
                                          (.rowCons ".f1" (.record (.rowCons ".f0" Af Rr))
                                            .rowNil) := by
                                        simpa [Ty.subst0, Ty.subst] using hX
                                      have e0 := Ty.field?_subst (instTy W) Rt hRt0
                                      have e1 := Ty.field?_subst (instTy W) Rt hRt1
                                      rw [hX'] at e0 e1
                                      simp [Ty.field?, Ty.subst] at e0 e1
                                      subst e0
                                      obtain ⟨Rw, B, C, hE, hRw⟩ := zipLam_arg hz
                                      rw [← e1] at hE
                                      cases hE
                                      simp [Ty.field?] at hRw
                                      subst hRw
                                      cases h0 with
                                      | proj hv0 hfld0 =>
                                        cases hv0 with
                                        | var hlk0 =>
                                          cases hlk0
                                          exact ⟨_, _, _, _, .proj ha hfld1, .proj ha hfld2,
                                            .proj ha hfld0⟩

/-! ## The loop -/

set_option maxHeartbeats 8000000 in
/--
`eachRangeC(c, i, n)`, for `c` the closure `zipWith` makes, `r` the array being
filled, its cells below `i` written, where none of `f`, `xs` and `ys` names
`r`, the closure or the loop's own arguments. Given that every function of the
registry fills what it allocates on the runs of fewer than `NN` steps, a run
of fewer than `NN` steps is never about to read what was not written, and if
it has come to a value everything in the store is written, `r` too.
-/
theorem zipLoop_fillsOwn (hR : ClosedFns R) {el1 el2 : Term} [Code el1] [Code el2]
    (hel1 : el1.Ok R) (hel2 : el2.Ok R) {r p env n NN : Nat} {T0 : Nat → Prop}
    (hrec : ∀ m, m < NN → ∀ G, R G → FillsOwnN R m G) (hn : n < 2 ^ 63)
    (k i : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty) (f xv yv : Term)
    (dcs : Cells)
    (ha : nth? μ a = some (.record [".f0", ".f1", ".f2"]
        [some (.pack (.loc p)), some (.lit (.long (Int64.ofNat i))), some (.lit (.long (Int64.ofNat n)))]))
    (hp : nth? μ p = some (.record [".f0", ".f1"] [some (zipLam el1 el2), some (.loc env)]))
    (henv : nth? μ env = some (.record [".f0", ".f1", ".f2", ".f3"]
      [some f, some xv, some yv, some (.loc r)]))
    (hr : nth? μ r = some (.array dcs)) (hdl : dcs.length = n) (hik : i + k = n)
    (hfill : FilledTo i dcs) (hfr : Framed T μ) (hTr : T r) (hTa : T a) (hTp : T p)
    (hTenv : T env) (hfc : f.Clean T) (hxc : xv.Clean T) (hyc : yv.Clean T)
    (hbase : ∀ l, T0 l → T l) (hbd : ∀ l, T l → l < μ.length)
    (hsnd : SoundM R (Marked T0 r) μ)
    (hok : StoreOk S μ) (ht : HasType S [] (.app eachRangeCFn (.loc a)) A)
    (m : Nat) (μ' : Store) (e' : Term) (hm : m < NN)
    (h' : StepsN m μ (.app eachRangeCFn (.loc a)) μ' e') :
    ¬ Fault .unwritten μ' e' ∧ (Value e' → e' = .lit .unit ∧ SoundM R T0 μ') := by
  obtain ⟨hfv, _, hfT⟩ := hok.recCell henv (k := 0) (v := f) rfl
  obtain ⟨hxv, _, hxT⟩ := hok.recCell henv (k := 1) (v := xv) rfl
  obtain ⟨hyv, _, hyT⟩ := hok.recCell henv (k := 2) (v := yv) rfl
  haveI := hfT.closedTm
  haveI := hxT.closedTm
  haveI := hyT.closedTm
  have hel1v : Value el1 := Code.value
  have hel2v : Value el2 := Code.value
  have hcs : cellsOk R [some f, some xv, some yv, some (.loc r)] :=
    hsnd.ok_rec henv (fun _ e => by cases e)
  have hfok : f.Ok R := hcs.1
  have hxok : xv.Ok R := hcs.2.1
  have hyok : yv.Ok R := hcs.2.2.1
  have hi63 : i < 2 ^ 63 := by omega
  obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
  by_cases hk : k = 0
  · -- past the last cell
    have hnlt := int64_ofNat_not_lt hn hi63 (by omega : n ≤ i)
    have hseg : Steps μ (.app eachRangeCFn (.loc a)) μ (.lit .unit) := by
      apply Steps.step eachRangeCFn_call
      stps
      exact .refl
    have hid : i = dcs.length := by omega
    subst hid
    rcases StepsN.past hseg h' with ⟨μ2, e2, hst⟩ | ⟨m', _, h2⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    · obtain ⟨rfl, rfl⟩ := h2.of_value .lit
      exact ⟨fun hq => Value.lit.no_fault hq, fun _ => ⟨rfl, hsnd.done hr hfill.written⟩⟩
  obtain ⟨k', rfl⟩ : ∃ k', k = k' + 1 := ⟨k - 1, by omega⟩
  have hlt := int64_ofNat_lt hn (by omega : i < n)
  have hblank : nth? dcs i = some none := hfill.2 i (Nat.le_refl _) (by omega)
  rw [← hin] at hblank
  have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
  have hpr : p ≠ r := ne_of_obj hp hr (fun e => by cases e)
  have her : env ≠ r := ne_of_obj henv hr (fun e => by cases e)
  have hlit : ∀ T' : Nat → Prop, (Term.lit (.long (Int64.ofNat i))).Clean T' := fun _ => trivial
  -- what the closure holds names nothing past the end of the store
  have hcle := (hok.closed henv : CellsClean _ _)
  have mk : ∀ (t : Term), t.Clean T → t.Clean (fun l => μ.length ≤ l) →
      t.Clean (fun l => T l ∨ (μ.length ≤ l ∧ l < μ.length + 6)) :=
    fun t h1 h2 => Term.Clean.or t h1 (Term.Clean.mono (fun _ h => h.1) t h2)
  have hfc1 := mk f hfc (hcle f List.mem_cons_self)
  have hxc1 := mk xv hxc (hcle xv (List.mem_cons_of_mem _ List.mem_cons_self))
  have hyc1 := mk yv hyc
    (hcle yv (List.mem_cons_of_mem _ (List.mem_cons_of_mem _ List.mem_cons_self)))
  -- up to the call of `element` on `xs`; the six records made on the way hold the closure
  have hseg1 : ∃ μc c, Steps μ (.app eachRangeCFn (.loc a)) μc
        (zipAt r (Int64.ofNat i) a (.app f (.argCons ".f0" (.app el1 (.loc c))
          (.argCons ".f1" (.app el2 (.argCons ".f0" yv (.argCons ".f1" (.lit (.long (Int64.ofNat i))) .recNil)))
            .recNil)))) ∧
      Framed (fun l => T l ∨ (μ.length ≤ l ∧ l < μ.length + 6)) μc ∧
      ¬ (T c ∨ (μ.length ≤ c ∧ c < μ.length + 6)) ∧
      (∀ l o, nth? μ l = some o → nth? μc l = some o) ∧
      SoundM R (Marked T0 r) μc ∧ μ.length + 6 ≤ μc.length := by
    refine ⟨?st, ?cb, ?run, ?fr, ?nc, ?keep, ?snd1, ?len1⟩
    case run =>
      apply Steps.step eachRangeCFn_call
      stps
      call
      stps
      exact .refl
    case keep => intro l o h; sto
    case snd1 => snd
    case len1 => simp only [List.length_append, List.length_cons, List.length_nil]; omega
    all_goals
      have hm := Framed.mark (μ2 := μ ++ [Obj.record [] []] ++
          [Obj.record [".f1"] [some (.lit (.long (Int64.ofNat i)))]] ++
          [Obj.record [".f0", ".f1"] [some (.pack (.loc p)), some (.lit (.long (Int64.ofNat i)))]] ++
          [Obj.record [] []] ++ [Obj.record [".f1"] [some (.lit (.long (Int64.ofNat i)))]] ++
          [Obj.record [".f0", ".f1"] [some (.loc env), some (.lit (.long (Int64.ofNat i)))]]) hfr hok
        (by simp only [List.length_append, List.length_cons, List.length_nil]; omega)
        (fun l hl _ => Ext.nth_eq (by grows) hl)
      have hlen : (μ ++ [Obj.record [] []] ++
          [Obj.record [".f1"] [some (.lit (.long (Int64.ofNat i)))]] ++
          [Obj.record [".f0", ".f1"] [some (.pack (.loc p)), some (.lit (.long (Int64.ofNat i)))]] ++
          [Obj.record [] []] ++ [Obj.record [".f1"] [some (.lit (.long (Int64.ofNat i)))]] ++
          [Obj.record [".f0", ".f1"] [some (.loc env), some (.lit (.long (Int64.ofNat i)))]]).length
          = μ.length + 6 := by
        simp only [List.length_append, List.length_cons, List.length_nil]
      rw [hlen] at hm
      have h1 := hm.push (o := .record [] []) CellsClean.nil
      have h2 := h1.push (o := .record [".f1"] [some (.lit (.long (Int64.ofNat i)))])
        (CellsClean.cons_some (hlit _) .nil)
      have h3 := Framed.append h2 (o := .record [".f0", ".f1"] [some xv, some (.lit (.long (Int64.ofNat i)))])
        (CellsClean.cons_some hxc1 (.cons_some (hlit _) .nil))
    case fr => exact h3.1
    case nc => exact h3.2.1
  obtain ⟨μc, c, hseg1, hfrc, hnc, keep0, hsc, hlenc⟩ := hseg1
  obtain ⟨S1, hok1, ht1⟩ := hseg1.preserves hok ht
  have EC := (EvalCtx.let_ (zipRest a)).comp
    (EvalCtx.asetV (k := .checked) (a := .loc r) (i := .lit (.long (Int64.ofNat i))) .loc .lit)
  have hsub : ∀ l, Marked T0 r l → T l ∨ (μ.length ≤ l ∧ l < μ.length + 6) :=
    fun l h => .inl (h.elim (hbase l) (fun e => e ▸ hTr))
  have hsT : SoundM R (fun l => T l ∨ (μ.length ≤ l ∧ l < μ.length + 6)) μc :=
    hsc.grow hsub
      (fun l h => by
        rcases h with h | h
        · have := hbd l h
          omega
        · omega)
      (fun l o _ hn hl => (hsc.1 l o hl).1 hn)
  rcases StepsN.past hseg1 h' with ⟨μ2, e2, hst⟩ | ⟨m1, hm1, h1⟩
  · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
  rcases ok_call hR (fun G hG => hrec m1 (by omega) G hG) EC hfrc
      (t0 := .app f (.argCons ".f0" (.app el1 (.loc c))
        (.argCons ".f1" (.app el2 (.argCons ".f0" yv
          (.argCons ".f1" (.lit (.long (Int64.ofNat i))) .recNil))) .recNil)))
      ⟨hfc1, ⟨Code.clean_any el1 _, hnc⟩, ⟨Code.clean_any el2 _, hyc1, trivial, trivial⟩, trivial⟩
      ⟨hfok, ⟨hel1, trivial⟩, ⟨hel2, hyok, trivial, trivial⟩, trivial⟩ hsT hok1 ht1 h1
    with ⟨hnf, hnv⟩ | ⟨j, μv, w, Sv, hj, hw, hcb, hrest, _, hwok, hsv, hfrv, heq, hokv, htv⟩
  · -- the run is in `element` or in `f`
    exact ⟨hnf, fun hv => (hnv hv).elim⟩
  -- the call has come back with a value
  have keep3 : ∀ l o, T l → nth? μ l = some o → nth? μv l = some o :=
    fun l o hT h => by rw [heq l (.inl hT)]; exact keep0 l o h
  have hav := keep3 a _ hTa ha
  have hrv := keep3 r _ hTr hr
  have hpv := keep3 p _ hTp hp
  have henvv := keep3 env _ hTenv henv
  obtain ⟨μ1, w', hext, hwr⟩ := write_blank hokv htv hw hrv hi0 hblank
  have hsv0 : SoundM R (Marked T0 r) μv := hsv.restore hsc hsub heq
  have hs1 : SoundM R (Marked T0 r) (setCell μ1 r (Int64.ofNat i).toInt.toNat (some w')) :=
    aset_step_sound hw hwr hsv0 hwok
  have hseg4 : ∃ μ2 a2, Steps μv (zipAt r (Int64.ofNat i) a w) μ2 (.app eachRangeCFn (.loc a2)) ∧
      nth? μ2 a2 = some (.record [".f0", ".f1", ".f2"]
        [some (.pack (.loc p)), some (.lit (.long (Int64.ofNat i + Int32.toInt64 1))), some (.lit (.long (Int64.ofNat n)))]) ∧
      nth? μ2 r = some (.array (setNth dcs (Int64.ofNat i).toInt.toNat (some w'))) ∧
      nth? μ2 p = some (.record [".f0", ".f1"] [some (zipLam el1 el2), some (.loc env)]) ∧
      nth? μ2 env = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some xv, some yv, some (.loc r)]) ∧
      Ext (setCell μ1 r (Int64.ofNat i).toInt.toNat (some w')) μ2 ∧
      μv.length ≤ a2 ∧ a2 < μ2.length ∧ SoundM R (Marked T0 r) μ2 := by
    refine ⟨?store2, ?args2, ?run2, ?g1C, ?g2C, ?g3C, ?g7C, ?g4C, ?g5C, ?g6C, ?g8C⟩
    case run2 =>
      apply Steps.step hwr
      unfold zipRest
      stps
      call
      stps
      exact .refl
    case g1C => sto
    case g2C => sto
    case g3C => sto
    case g7C => sto
    case g4C => grows
    case g8C => snd
    case g5C =>
      have := hext.length_le
      simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
      omega
    case g6C =>
      simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
      omega
  obtain ⟨μ2, a2, hseg4, ha2, hr2, hp2, henv2, hext2, hale, halt, hs2⟩ := hseg4
  obtain ⟨S4, hok4, ht4⟩ := hseg4.preserves hokv htv
  have hfr2 := Framed.mark_written hfrv hokv (.inl hTr) hext hext2
  have hclv := (hokv.closed henvv : CellsClean _ _)
  have mk2 : ∀ (t : Term), t.Clean (fun l => T l ∨ (μ.length ≤ l ∧ l < μ.length + 6)) →
      t.Clean (fun l => μv.length ≤ l) →
      t.Clean (fun l => (T l ∨ (μ.length ≤ l ∧ l < μ.length + 6)) ∨
        (μv.length ≤ l ∧ l < μ2.length)) :=
    fun t h1 h2 => Term.Clean.or t h1 (Term.Clean.mono (fun _ h => h.1) t h2)
  rw [← int64_ofNat_succ] at ha2
  have hlen2 : μv.length ≤ μ2.length := by
    have h1 := hext.length_le
    have h2 := hext2.length_le
    rw [length_setCell] at h2
    omega
  rcases StepsN.past hseg4 hrest with ⟨μ3, e3, hst⟩ | ⟨m2, hm2, h2⟩
  · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
  exact zipLoop_fillsOwn hR hel1 hel2 hrec hn k' (i + 1) _ μ2 a2 S4 A f xv yv
    (setNth dcs (Int64.ofNat i).toInt.toNat (some w')) ha2 hp2 henv2 hr2
    (by rw [length_setNth]; exact hdl) (by omega) (by rw [hin]; exact hfill.set (by omega) w')
    hfr2 (.inl (.inl hTr)) (.inr ⟨hale, halt⟩) (.inl (.inl hTp)) (.inl (.inl hTenv))
    (mk2 f hfc1 (hclv f List.mem_cons_self))
    (mk2 xv hxc1 (hclv xv (List.mem_cons_of_mem _ List.mem_cons_self)))
    (mk2 yv hyc1 (hclv yv (List.mem_cons_of_mem _ (List.mem_cons_of_mem _ List.mem_cons_self))))
    (fun l h => .inl (.inl (hbase l h)))
    (fun l h => by
      rcases h with h | h
      · have := hsv.2 l h
        omega
      · exact h.2)
    hs2 hok4 ht4 m2 μ' e' (by omega) h2
termination_by k

/-! ## `zipWith` -/

theorem zipWithG_callv {el1 el2 : Term} [Code el1] [Code el2] {μ : Store} {v : Term}
    (hv : Value v) [Closed v] :
    Step μ (.app (zipWithG el1 el2) v) μ
  (.let_ (.app minFn
      (.argCons ".f0" (.alen (.proj v ".f1"))
        (.argCons ".f1" (.alen (.proj v ".f2")) .recNil)))
    (.let_ (.anew (.var 0))
      (.let_ (.app eachRangeCFn
          (.argCons ".f0" (zipClo el1 el2 v (.var 0))
            (.argCons ".f1" (.lit (.long 0))
              (.argCons ".f2" (.var 1) .recNil))))
        (.var 1)))) := by
  have h : Step μ (.app (zipWithG el1 el2) v) μ _ := Step.betaFix (b := _) hv
  simp only [unfolds] at h
  exact h

set_option maxHeartbeats 8000000 in
/--
`zipWith` fills what it allocates, whatever function it is handed and
whatever `element`s it reads by: given that every function of the registry
does on shorter runs.
-/
theorem zipWith_FillsOwnRec (hR : ClosedFns R) {el1 el2 : Term} [Code el1] [Code el2]
    (hel1 : el1.Ok R) (hel2 : el2.Ok R) : FillsOwnRec R (zipWithG el1 el2) := by
  intro NN hrec T μ v S A hμ hfr _ hcl hv hok ht m μ' e' hm h'
  cases ht with
  | app hf ha =>
    haveI : Closed v := ha.closedTm
    obtain ⟨B0, C0, Bf, Cf, hp1, hp2, hp0⟩ := zipWithG_arg hf ha
    obtain ⟨b, j, ls, cs0, k0, f, hr, hb, hi0, hc0, hfv, Sf, hokf, hfT⟩ :=
      proj_reads hok hv hp0 hμ
    obtain ⟨b1, j1, ls1, cs1, k1, xs, scs, hr1, hb1, hi1, hc1, hxs, hsw, hTxs, _⟩ :=
      proj_reads_array hok hv hp1 hμ hfr hcl
    obtain ⟨rfl, rfl⟩ := hr.same hr1
    rw [hb] at hb1
    cases hb1
    obtain ⟨b2, j2, ls2, cs2, k2, ys, tcs, hr2, hb2, hi2, hc2, hys, htw, hTys, _⟩ :=
      proj_reads_array hok hv hp2 hμ hfr hcl
    obtain ⟨rfl, rfl⟩ := hr.same hr2
    rw [hb] at hb2
    cases hb2
    have hsl := hok.arr_lt hxs
    have htl := hok.arr_lt hys
    obtain ⟨hs0, hsn⟩ := int64_ofNat_toInt hsl
    obtain ⟨ht0, htn⟩ := int64_ofNat_toInt htl
    have hbT : ¬ T b := hr.clean hcl
    have hfok : f.Ok R :=
      cellsOk_nth _ _ _ (hμ.ok_rec hb (fun _ h => by cases h)) hc0
    have hfc : f.Clean T := (hfr.clean b _ hbT hb : CellsClean T cs0) f (nth?_mem _ _ _ hc0)
    have hfcl : f.Clean (fun l => μ.length ≤ l) :=
      (hok.closed hb : CellsClean _ _) f (nth?_mem _ _ _ hc0)
    haveI := hfT.closedTm
    have hfs : Shared μ f := by
      rcases canon_fn hfv hfT with ⟨b, rfl⟩ | ⟨b, rfl⟩
      · exact .lam
      · exact .fixfn
    have hxlt := nth?_lt _ _ _ hxs
    have hylt := nth?_lt _ _ _ hys
    have hzok : (zipLam el1 el2).Ok R := by
      simp only [zipLam, Term.Ok]
      exact ⟨trivial, trivial, trivial, trivial, trivial, trivial, trivial, trivial,
        ⟨hel1, trivial, trivial, trivial⟩, ⟨hel2, trivial, trivial, trivial⟩, trivial⟩
    cases h' with
    | refl =>
      exact ⟨fun hq => hq.no_step (zipWithG_callv hv), fun hv' => by cases hv'⟩
    | @step m0 _ _ _ _ _ _ hst0 rest =>
      obtain ⟨rfl, rfl⟩ := (zipWithG_callv hv).det hst0
      -- up to where the closure is made
      have hsegA : ∃ n μ1 r, n < 2 ^ 63 ∧
          Steps μ (.let_ (.app minFn
              (.argCons ".f0" (.alen (.proj v ".f1"))
                (.argCons ".f1" (.alen (.proj v ".f2")) .recNil)))
            (.let_ (.anew (.var 0))
              (.let_ (.app eachRangeCFn
                  (.argCons ".f0" (zipClo el1 el2 v (.var 0))
                    (.argCons ".f1" (.lit (.long 0))
                      (.argCons ".f2" (.var 1) .recNil))))
                (.var 1)))) μ1
            (.let_ (.app eachRangeCFn
              (.argCons ".f0" (zipClo el1 el2 v (.loc r))
                (.argCons ".f1" (.lit (.long 0))
                  (.argCons ".f2" (.lit (.long (Int64.ofNat n))) .recNil)))) (.loc r)) ∧
          nth? μ1 r = some (.array (List.replicate (Int64.ofNat n).toInt.toNat none)) ∧
          Ext μ μ1 ∧ r = μ.length + 3 ∧ μ1.length = μ.length + 4 ∧
          SoundM R (Marked T r) μ1 := by
        by_cases hc : Int64.ofNat scs.length < Int64.ofNat tcs.length
        · refine ⟨scs.length, ?store, ?rr, by assumption, ?run, ?g1, ?g2, ?g3, ?g4, ?g5⟩
          case run =>
            stps
            call
            stps
            exact .refl
          case g1 => sto
          case g2 => grows
          case g5 => snd
          all_goals simp only [List.length_append, List.length_cons, List.length_nil]
        · refine ⟨tcs.length, ?storeN, ?rrN, by assumption, ?runN, ?g1N, ?g2N, ?g3N, ?g4N, ?g5N⟩
          case runN =>
            stps
            call
            stps
            exact .refl
          case g1N => sto
          case g2N => grows
          case g5N => snd
          all_goals simp only [List.length_append, List.length_cons, List.length_nil]
      obtain ⟨n, μ1, r, hn, hsegA, hr1', hext1, hreq, hlen1, hs1⟩ := hsegA
      obtain ⟨hn0, hnn⟩ := int64_ofNat_toInt hn
      rw [hnn] at hr1'
      have hbm := hext1.nth hb
      have hxs1 := hext1.nth hxs
      have hys1 := hext1.nth hys
      have hfs1 := hfs.ext hext1
      have hzv : Value (zipLam el1 el2) := Code.value
      have hclo : ∃ μ2 p env, Steps μ1 (zipClo el1 el2 v (.loc r)) μ2 (.pack (.loc p)) ∧
          nth? μ2 p = some (.record [".f0", ".f1"] [some (zipLam el1 el2), some (.loc env)]) ∧
          nth? μ2 env = some (.record [".f0", ".f1", ".f2", ".f3"]
            [some f, some (.loc xs), some (.loc ys), some (.loc r)]) ∧
          Ext μ1 μ2 ∧ μ1.length ≤ p ∧ p < μ2.length ∧ μ1.length ≤ env ∧ env < μ2.length ∧
          SoundM R (Marked T r) μ2 := by
        refine ⟨?storeK, ?ppK, ?eeK, ?runK, ?g1K, ?g2K, ?g3K, ?g4K, ?g5K, ?g6K, ?g7K, ?g8K⟩
        case runK =>
          unfold zipClo
          stps
          exact .refl
        case g1K => sto
        case g2K => sto
        case g3K => grows
        case g8K => snd
        all_goals simp only [List.length_append, List.length_cons, List.length_nil]
        all_goals omega
      obtain ⟨μ2, p, env, hclo, hp2', henv2, hext2, hple, hplt, hele, helt, hs2⟩ := hclo
      have hsegB : ∃ μ3 a2, Steps μ2
            (.let_ (.app eachRangeCFn
              (.argCons ".f0" (.pack (.loc p))
                (.argCons ".f1" (.lit (.long 0))
                  (.argCons ".f2" (.lit (.long (Int64.ofNat n))) .recNil)))) (.loc r)) μ3
            (.let_ (.app eachRangeCFn (.loc a2)) (.loc r)) ∧
          nth? μ3 a2 = some (.record [".f0", ".f1", ".f2"]
            [some (.pack (.loc p)), some (.lit (.long (Int64.ofNat 0))),
              some (.lit (.long (Int64.ofNat n)))]) ∧
          Ext μ2 μ3 ∧ μ2.length ≤ a2 ∧ a2 < μ3.length ∧ SoundM R (Marked T r) μ3 := by
        refine ⟨?storeB, ?argsB, ?runB, ?g1B, ?g2B, ?g3B, ?g4B, ?g5B⟩
        case runB =>
          stps
          exact .refl
        case g1B => sto
        case g2B => grows
        case g5B => snd
        all_goals simp only [List.length_append, List.length_cons, List.length_nil]
        all_goals omega
      obtain ⟨μ3, a2, hsegB, ha3, hext3, hale, halt3, hs3⟩ := hsegB
      have hrun : Steps μ (.let_ (.app minFn
              (.argCons ".f0" (.alen (.proj v ".f1"))
                (.argCons ".f1" (.alen (.proj v ".f2")) .recNil)))
            (.let_ (.anew (.var 0))
              (.let_ (.app eachRangeCFn
                  (.argCons ".f0" (zipClo el1 el2 v (.var 0))
                    (.argCons ".f1" (.lit (.long 0))
                      (.argCons ".f2" (.var 1) .recNil))))
                (.var 1)))) μ3
          (.let_ (.app eachRangeCFn (.loc a2)) (.loc r)) := by
        apply hsegA.trans
        run hclo
      have hext : Ext μ μ3 := (hext1.trans hext2).trans hext3
      have hl1 := hext1.length_le
      have hl2 := hext2.length_le
      have hl3 := hext3.length_le
      obtain ⟨S3, hok3, ht3⟩ :=
        (Steps.step (zipWithG_callv hv) hrun).preserves hok (.app hf ha)
      obtain ⟨A0, ht0'⟩ := (EvalCtx.let_ (.loc r)).typed ht3
      have hfr3 := Framed.mark (μ2 := μ3) hfr hok hext.length_le
        (fun l hl _ => hext.nth_eq hl)
      subst hreq
      rcases StepsN.past hrun rest with ⟨μ4, e4, hst⟩ | ⟨m2, hm2, h2⟩
      · exact ⟨fun hq => hq.no_step hst, fun hv' => (hv'.no_step hst).elim⟩
      have loop := fun (mm : Nat) (μq : Store) (eq : Term) (hmm : mm < NN) =>
        zipLoop_fillsOwn hR hel1 hel2 (r := μ.length + 3) (p := p) (env := env) hrec hn n 0 _
          μ3 a2 S3 A0 f (.loc xs) (.loc ys) (List.replicate n none) ha3 (hext3.nth hp2')
          (hext3.nth henv2) (hext3.nth (hext2.nth hr1')) List.length_replicate (by omega)
          (FilledTo.new n) hfr3 (.inr ⟨by omega, by omega⟩) (.inr ⟨by omega, halt3⟩)
          (.inr ⟨by omega, by omega⟩) (.inr ⟨by omega, by omega⟩)
          (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl))
          (fun h => h.elim hTxs (fun h => Nat.not_le.mpr hxlt h.1))
          (fun h => h.elim hTys (fun h => Nat.not_le.mpr hylt h.1))
          (fun l h => .inl h)
          (fun l h => h.elim (fun h => by have := hμ.2 l h; omega) (fun h => h.2))
          hs3 hok3 ht0' mm μq eq hmm
      rcases StepsN.focus (EvalCtx.let_ (.loc (μ.length + 3))) hok3 ht3 h2 with
        ⟨t', rfl, hrun', hnv⟩ | ⟨jj, μv, w, hjj, hw, hcb, hrest⟩
      · obtain ⟨S4, hok4, ht4⟩ := hrun'.steps.preserves hok3 ht0'
        obtain ⟨h1, h2'⟩ := ctx_not_unwritten (EvalCtx.let_ (.loc (μ.length + 3))) hok4 ht4 hnv
          (loop m2 μ' t' (by omega) hrun').1
        exact ⟨h1, fun hv' => (h2' hv').elim⟩
      · obtain ⟨rfl, hsT⟩ := (loop jj μv w (by omega) hcb).2 hw
        have hfin : Steps μv (.let_ (.lit .unit) (.loc (μ.length + 3))) μv
            (.loc (μ.length + 3)) := by
          stps
          exact .refl
        exact fills_of_run hfin (.inl ⟨.loc, trivial, hsT⟩) μ' e' hrest.steps

end HobbesCore
