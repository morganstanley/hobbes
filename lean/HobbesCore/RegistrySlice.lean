/-
The slice of an array, `xs[i:e]`, fills what it allocates, in the sense of
`HobbesCore/Programs.lean`.

    elements xs i e = defElementsWith(xs, length(xs), \x i.x[i], i, e)

`defElementsWith` checks the range, allocates an array for it and has
`selectElementsInto` fill it through the function it is handed
(`HobbesCore/FillSlice.lean`). That function runs while the array is part
filled, so this is the counted-run argument of `map`
(`HobbesCore/RegistryCalls.lean`).
-/
import HobbesCore.RegistryClass
import HobbesCore.FillSlice

namespace HobbesCore

variable {R : Term → Prop} {T : Nat → Prop}

set_option maxHeartbeats 8000000 in
/--
`selectElementsInto(xs, lkup, i, e, ys, m, 1)` for `i = b + m`, where `lkup`
and `xs` are `Ok R`, `ys` is the array being filled and has `e - b` cells,
those below `m` are written, and neither `lkup` nor `xs` can reach `ys` or the
loop's own arguments. Given that every function of the registry fills what it
allocates on the runs of fewer than `NN` steps, a run of fewer than `NN` steps
is never about to read what was not written, and if it has come to a value
everything in the store is written, `ys` too.
-/
theorem selInto_fillsOwn (hR : ClosedFns R) {lkup xv : Term} {ys b e NN : Nat} {T0 : Nat → Prop}
    (hrec : ∀ m, m < NN → ∀ G, R G → FillsOwnN R m G)
    (hlv : Value lkup) (hlok : lkup.Ok R) (hxv : Value xv) (hxok : xv.Ok R)
    (he : e < 2 ^ 63) (hbe : b ≤ e) :
    ∀ (k m i : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty) (dcs : Cells),
      b + m = i →
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5", ".f6"]
        [some xv, some lkup, some (.lit (.long (Int64.ofNat i))),
          some (.lit (.long (Int64.ofNat e))), some (.loc ys),
          some (.lit (.long (Int64.ofNat m))), some (.lit (.long 1))]) →
      nth? μ ys = some (.array dcs) → dcs.length = e - b → m + k = e - b → FilledTo m dcs →
      Framed T μ → T ys → T a → lkup.Clean T → xv.Clean T →
      (∀ l, T0 l → T l) → (∀ l, T l → l < μ.length) → SoundM R (Marked T0 ys) μ →
      StoreOk S μ → HasType S [] (.app selectElementsInto (.loc a)) A →
      ∀ (n : Nat) (μ' : Store) (e' : Term), n < NN →
        StepsN n μ (.app selectElementsInto (.loc a)) μ' e' →
        ¬ Fault .unwritten μ' e' ∧ (Value e' → e'.Ok R ∧ SoundM R T0 μ')
  | 0, m, i, T, μ, a, S, A, dcs, hib, ha, hys, hdl, hmk, hfill, hfr, hTy, hTa, hlc, hxc, hbase,
      hbd, hsnd, hok, ht => by
    intro n μ' e' hn h'
    have hi : Int64.ofNat i = Int64.ofNat e := by
      have : i = e := by omega
      rw [this]
    have hseg : Steps μ (.app selectElementsInto (.loc a)) μ (.loc ys) := by
      apply Steps.step selectElementsInto_call
      stps
      exact .refl
    rcases StepsN.past hseg h' with ⟨μ2, e2, hst⟩ | ⟨m', _, h2⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    · obtain ⟨rfl, rfl⟩ := h2.of_value .loc
      have hid : m = dcs.length := by omega
      subst hid
      exact ⟨fun hq => Value.loc.no_fault hq, fun _ => ⟨trivial, hsnd.done hys hfill.written⟩⟩
  | k + 1, m, i, T, μ, a, S, A, dcs, hib, ha, hys, hdl, hmk, hfill, hfr, hTy, hTa, hlc, hxc,
      hbase, hbd, hsnd, hok, ht => by
    intro n μ' e' hn h'
    have hi63 : i < 2 ^ 63 := by omega
    have hm63 : m < 2 ^ 63 := by omega
    obtain ⟨hm0, hmn⟩ := int64_ofNat_toInt hm63
    have hne : ¬ Int64.ofNat i = Int64.ofNat e := by
      intro h
      have := int64_ofNat_inj hi63 he h
      omega
    have hblank : nth? dcs m = some none := hfill.2 m (Nat.le_refl _) (by omega)
    rw [← hmn] at hblank
    have hlit : (Term.lit (.long (Int64.ofNat i))).Clean T := trivial
    -- up to the call of `lkup`
    have hseg1 : ∃ μc c, Steps μ (.app selectElementsInto (.loc a)) μc
          (.let_ (.aset .checked (.loc ys) (.lit (.long (Int64.ofNat m))) (.app lkup (.loc c)))
            (siRest a)) ∧ Framed T μc ∧ ¬ T c ∧
        (∀ l o, nth? μ l = some o → nth? μc l = some o) ∧ μ.length ≤ μc.length ∧
        SoundM R (Marked T0 ys) μc := by
      refine ⟨?st, ?cb, ?run, ?fr, ?nc, ?keep, ?len, ?snd⟩
      case run =>
        apply Steps.step selectElementsInto_call
        stps
        exact .refl
      case keep => intro l o h; sto
      case len => simp only [List.length_append, List.length_cons, List.length_nil]; omega
      case snd => snd
      all_goals
        have h1 := hfr.push (o := .record [] []) CellsClean.nil
        have h2 := h1.push (o := .record [".f1"] [some (.lit (.long (Int64.ofNat i)))])
          (CellsClean.cons_some hlit .nil)
        have h3 := Framed.append h2
          (o := .record [".f0", ".f1"] [some xv, some (.lit (.long (Int64.ofNat i)))])
          (CellsClean.cons_some hxc (.cons_some hlit .nil))
      case fr => exact h3.1
      case nc => exact h3.2.1
    obtain ⟨μc, c, hseg1, hfrc, hnc, keep0, hlenc, hsc⟩ := hseg1
    obtain ⟨S1, hok1, ht1⟩ := hseg1.preserves hok ht
    have EC := (EvalCtx.let_ (siRest a)).comp
      (EvalCtx.asetV (k := .checked) (a := .loc ys) (i := .lit (.long (Int64.ofNat m))) .loc .lit)
    have hsub : ∀ l, Marked T0 ys l → T l := fun l h => h.elim (hbase l) (fun e => e ▸ hTy)
    have hsT : SoundM R T μc :=
      hsc.grow hsub (fun l h => by have := hbd l h; omega)
        (fun l o _ hn hl => (hsc.1 l o hl).1 hn)
    rcases StepsN.past hseg1 h' with ⟨μ2, e2, hst⟩ | ⟨m1, hm1, h1⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    rcases ok_call hR (fun G hG => hrec m1 (by omega) G hG) EC hfrc
        (t0 := .app lkup (.loc c)) ⟨hlc, hnc⟩ (.inl ⟨hlok, trivial⟩) hsT hok1 ht1
        h1 with ⟨hnf, hnv⟩ | ⟨j, μv, w, Sv, hj, hw, hcb, hrest, _, hwok, hsv, hfrv, heq, hokv,
          htv⟩
    · -- the run is in the call of `lkup`
      exact ⟨hnf, fun hv => (hnv hv).elim⟩
    -- the call has come back with a value
    have keep1 : ∀ l o, T l → nth? μ l = some o → nth? μv l = some o :=
      fun l o hT h => by rw [heq l hT]; exact keep0 l o h
    have hav := keep1 a _ hTa ha
    have hyv := keep1 ys _ hTy hys
    have hay : a ≠ ys := ne_of_obj hav hyv (fun e => by cases e)
    obtain ⟨μ1, w', hext, hwr⟩ := write_blank hokv htv hw hyv hm0 hblank
    have hsv0 : SoundM R (Marked T0 ys) μv := hsv.restore hsc hsub heq
    have hs1 : SoundM R (Marked T0 ys)
        (setCell μ1 ys (Int64.ofNat m).toInt.toNat (some w')) :=
      aset_step_sound hw hwr hsv0 hwok
    have hseg2 : ∃ μ2 a2, Steps μv
          (.let_ (.aset .checked (.loc ys) (.lit (.long (Int64.ofNat m))) w) (siRest a)) μ2
          (.app selectElementsInto (.loc a2)) ∧
        nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5", ".f6"]
            [some xv, some lkup, some (.lit (.long (Int64.ofNat i + 1))),
              some (.lit (.long (Int64.ofNat e))), some (.loc ys),
              some (.lit (.long (Int64.ofNat m + 1))), some (.lit (.long 1))]) ∧
        nth? μ2 ys = some (.array (setNth dcs (Int64.ofNat m).toInt.toNat (some w'))) ∧
        Ext (setCell μ1 ys (Int64.ofNat m).toInt.toNat (some w')) μ2 ∧
        μv.length ≤ a2 ∧ a2 < μ2.length ∧ SoundM R (Marked T0 ys) μ2 := by
      refine ⟨?store2, ?args2, ?run2, ?g1C, ?g2C, ?g4C, ?g5C, ?g6C, ?g7C⟩
      case run2 =>
        apply Steps.step hwr
        unfold siRest
        stps
        exact .refl
      case g1C => sto
      case g2C => sto
      case g4C => grows
      case g5C =>
        have := hext.length_le
        simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
        omega
      case g6C =>
        simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
        omega
      case g7C => snd
    obtain ⟨μ2, a2, hseg2, ha2, hys2, hext2, hale, halt, hs2⟩ := hseg2
    obtain ⟨S2, hok2, ht2⟩ := hseg2.preserves hokv htv
    have hfr2 := Framed.mark_written hfrv hokv hTy hext hext2
    have hcl := (hokv.closed hav : CellsClean _ _)
    rw [← int64_ofNat_succ', ← int64_ofNat_succ'] at ha2
    have hlen2 : μv.length ≤ μ2.length := by
      have h1 := hext.length_le
      have h2 := hext2.length_le
      rw [length_setCell] at h2
      omega
    rcases StepsN.past hseg2 hrest with ⟨μ3, e3, hst⟩ | ⟨m2, hm2, h2⟩
    · exact ⟨fun hq => hq.no_step hst, fun hv => (hv.no_step hst).elim⟩
    exact selInto_fillsOwn hR hrec hlv hlok hxv hxok he hbe k (m + 1) (i + 1) _ μ2 a2 S2 A
      (setNth dcs (Int64.ofNat m).toInt.toNat (some w')) (by omega) ha2 hys2
      (by rw [length_setNth]; exact hdl) (by omega) (by rw [hmn]; exact hfill.set (by omega) w')
      hfr2 (.inl hTy) (.inr ⟨hale, halt⟩)
      (Term.Clean.or lkup hlc (Term.Clean.mono (fun _ h => h.1) lkup
        (hcl lkup (List.mem_cons_of_mem _ List.mem_cons_self))))
      (Term.Clean.or xv hxc (Term.Clean.mono (fun _ h => h.1) xv (hcl xv List.mem_cons_self)))
      (fun l h => .inl (hbase l h))
      (fun l h => h.elim (fun h => by have := hsv.2 l h; omega) (fun h => h.2))
      hs2 hok2 ht2 m2 μ' e' (by omega) h2

/-!
## The slice of an array
-/

/-- What the slice of an array reads it with: `\x i.x[i]`. -/
def sliceLkup : Term :=
  .lam (.let_ (.proj (.var 0) ".f0")
    (.let_ (.proj (.var 1) ".f1")
      (.aidx .checked (.var 1) (.var 0))))

@[unfolds] theorem sliceLkup_subst (σ : Nat → Term) : sliceLkup.subst σ = sliceLkup := rfl

@[unfolds] theorem sliceLkup_rename (ξ : Nat → Nat) : sliceLkup.rename ξ = sliceLkup := rfl

/-- `elements(xs, i, e)` for an array `xs`. -/
def sliceFn : Term :=
  .fixfn (.app defElementsWithFn
    (.argCons ".f0" (.proj (.var 0) ".f0")
      (.argCons ".f1" (.alen (.proj (.var 0) ".f0"))
        (.argCons ".f2" sliceLkup
          (.argCons ".f3" (.proj (.var 0) ".f1")
            (.argCons ".f4" (.proj (.var 0) ".f2")
              .recNil))))))

@[unfolds] theorem sliceFn_subst (σ : Nat → Term) : sliceFn.subst σ = sliceFn := rfl

@[unfolds] theorem sliceFn_rename (ξ : Nat → Nat) : sliceFn.rename ξ = sliceFn := rfl

theorem sliceFn_callv {μ : Store} {v : Term} (hv : Value v) [Closed v] :
    Step μ (.app sliceFn v) μ
  (.app defElementsWithFn
    (.argCons ".f0" (.proj v ".f0")
      (.argCons ".f1" (.alen (.proj v ".f0"))
        (.argCons ".f2" sliceLkup
          (.argCons ".f3" (.proj v ".f1")
            (.argCons ".f4" (.proj v ".f2")
              .recNil)))))) := by
  have h : Step μ (.app sliceFn v) μ _ := Step.betaFix hv
  simp only [unfolds] at h
  exact h

theorem verifybound_arg {S Γ : Ctx} {A B C D F : Ty}
    (h : HasType S Γ verifyboundFn (.fn (.record (.rowCons ".f0" A (.rowCons ".f1" B
      (.rowCons ".f2" C (.rowCons ".f3" D .rowNil))))) F)) :
    B = .prim .long ∧ C = .prim .long ∧ D = .prim .long := by
  unfold verifyboundFn at h
  cases h with
  | fixfn hb =>
    cases hb with
    | ite hc _ _ =>
      cases hc with
      | ite hc1 _ hc2 =>
        cases hc1 with
        | op2 hsig h0 _ =>
          cases hsig
          cases h0 with
          | proj hv0 hf0 =>
            cases hv0 with
            | var hl0 =>
              cases hl0
              cases hc2 with
              | op2 hsig2 h1 h2 =>
                cases hsig2
                cases h1 with
                | proj hv1 hf1 =>
                  cases hv1 with
                  | var hl1 =>
                    cases hl1
                    cases h2 with
                    | proj hv2 hf2 =>
                      cases hv2 with
                      | var hl2 =>
                        cases hl2
                        simp [Ty.field?] at hf0 hf1 hf2
                        exact ⟨hf1, hf0, hf2⟩

theorem defElementsWith_arg {S Γ : Ctx} {A B C D E F : Ty}
    (h : HasType S Γ defElementsWithFn (.fn (.record (.rowCons ".f0" A (.rowCons ".f1" B
      (.rowCons ".f2" C (.rowCons ".f3" D (.rowCons ".f4" E .rowNil)))))) F)) :
    B = .prim .long ∧ D = .prim .long ∧ E = .prim .long := by
  unfold defElementsWithFn at h
  cases h with
  | fixfn hb =>
    cases hb with
    | let_ hvb _ =>
      cases hvb with
      | app hf harg =>
        cases harg with
        | argCons _ hr1 =>
          cases hr1 with
          | argCons h1 hr2 =>
            cases hr2 with
            | argCons h2 hr3 =>
              cases hr3 with
              | argCons h3 hnil =>
                cases hnil
                obtain ⟨rfl, rfl, rfl⟩ := verifybound_arg hf
                cases h1 with
                | proj hv1 hf1 =>
                  cases hv1 with
                  | var hl1 =>
                    cases hl1
                    cases h2 with
                    | proj hv2 hf2 =>
                      cases hv2 with
                      | var hl2 =>
                        cases hl2
                        cases h3 with
                        | proj hv3 hf3 =>
                          cases hv3 with
                          | var hl3 =>
                            cases hl3
                            simp [Ty.field?] at hf1 hf2 hf3
                            exact ⟨hf1, hf2, hf3⟩

set_option maxHeartbeats 4000000 in
/-- `verifybound_inRange`, with everything in the store still written after it. -/
theorem verifybound_inRange_snd {xv : Term} {μ : Store} {a0 : Nat} {l i e : Int64}
    {M : Nat → Prop} (hxv : Value xv) (hsh : Shared μ xv) (hxok : xv.Ok R)
    (ha0 : nth? μ a0 = some (.record [".f0", ".f1", ".f2", ".f3"]
      [some xv, some (.lit (.long l)), some (.lit (.long i)), some (.lit (.long e))]))
    (h1 : ¬ i < 0) (h2 : ¬ l < e) (h3 : ¬ e < i) (hs : SoundM R M μ) :
    ∃ μ1 v p, Steps μ (.app verifyboundFn (.loc a0)) μ1 (.loc v) ∧
      nth? μ1 v = some (.variant ".f1" (.loc p)) ∧
      nth? μ1 p = some (.record [".f0", ".f1", ".f2"]
        [some xv, some (.lit (.long i)), some (.lit (.long e))]) ∧ Ext μ μ1 ∧
      SoundM R M μ1 := by
  refine ⟨?store, ?v, ?p, ?run, ?g1, ?g2, ?g3, ?g4⟩
  case run =>
    apply Steps.step verifyboundFn_call
    stps
    exact .refl
  case g1 => sto
  case g2 => sto
  case g3 => grows
  case g4 => snd

set_option maxHeartbeats 4000000 in
/-- `defElementsWith_tail`, with everything in the store still written after it but
for the new array. -/
theorem defElementsWith_tail_snd {lkup xv : Term} {μ : Store} {a v p : Nat}
    {l i e i0 e0 : Int64} {M : Nat → Prop}
    (hxv : Value xv) (hlv : Value lkup) (hxok : xv.Ok R) (hlok : lkup.Ok R)
    (ha : nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
      [some xv, some (.lit (.long l)), some lkup, some (.lit (.long i0)),
        some (.lit (.long e0))]))
    (hv : nth? μ v = some (.variant ".f1" (.loc p)))
    (hp : nth? μ p = some (.record [".f0", ".f1", ".f2"]
        [some xv, some (.lit (.long i)), some (.lit (.long e))]))
    (hn0 : 0 ≤ (e - i).toInt) (hs : SoundM R M μ) :
    ∃ μ2 a2 ys, Steps μ (.let_ (.loc v) (dewBody a)) μ2 (.app selectElementsInto (.loc a2)) ∧
      nth? μ2 ys = some (.array (List.replicate (e - i).toInt.toNat none)) ∧
      nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5", ".f6"]
        [some xv, some lkup, some (.lit (.long i)), some (.lit (.long e)), some (.loc ys),
          some (.lit (.long (Int64.ofNat 0))), some (.lit (.long 1))]) ∧
      Ext μ μ2 ∧ μ.length ≤ ys ∧ ys < μ2.length ∧ μ.length ≤ a2 ∧ a2 < μ2.length ∧
      SoundM R (Marked M ys) μ2 := by
  refine ⟨?store, ?args, ?ys, ?run, ?g1, ?g2, ?g3, ?g4, ?g5, ?g6, ?g7, ?g8⟩
  case run =>
    unfold dewBody
    stps
    exact .refl
  case g1 => sto
  case g2 => sto
  case g3 => grows
  case g4 => (try simp only [List.length_append, List.length_cons, List.length_nil]); omega
  case g5 => (try simp only [List.length_append, List.length_cons, List.length_nil]); omega
  case g6 => (try simp only [List.length_append, List.length_cons, List.length_nil]); omega
  case g7 => (try simp only [List.length_append, List.length_cons, List.length_nil]); omega
  case g8 => snd

set_option maxHeartbeats 8000000 in
/--
The slice of an array fills what it allocates: given that every function of
the registry does on shorter runs. Where the ends are not a range within the
array, what it allocates is an empty array.
-/
theorem slice_FillsOwnRec (hR : ClosedFns R) : FillsOwnRec R sliceFn := by
  intro NN hrec T μ v S A hμ hfr _ hcl hv hok ht m μ' e' hm h'
  cases ht with
  | app hf ha =>
    haveI : Closed v := ha.closedTm
    have hp : (∃ A0, HasType S [] (.proj v ".f0") (.arr A0)) ∧
        HasType S [] (.proj v ".f1") (.prim .long) ∧
        HasType S [] (.proj v ".f2") (.prim .long) := by
      have hf' := hf
      unfold sliceFn at hf'
      cases hf' with
      | fixfn hbody =>
        cases hbody with
        | app hdew harg =>
          cases harg with
          | argCons _ hr1 =>
            cases hr1 with
            | argCons h1 hr2 =>
              cases hr2 with
              | argCons _ hr3 =>
                cases hr3 with
                | argCons h3 hr4 =>
                  cases hr4 with
                  | argCons h4 hnil =>
                    cases hnil
                    obtain ⟨-, rfl, rfl⟩ := defElementsWith_arg hdew
                    cases h1 with
                    | alen hpj =>
                      cases hpj with
                      | proj hvar hfld =>
                        cases hvar with
                        | var hl =>
                          cases hl
                          cases h3 with
                          | proj hvar3 hfld3 =>
                            cases hvar3 with
                            | var hl3 =>
                              cases hl3
                              cases h4 with
                              | proj hvar4 hfld4 =>
                                cases hvar4 with
                                | var hl4 =>
                                  cases hl4
                                  exact ⟨⟨_, .proj ha hfld⟩, .proj ha hfld3, .proj ha hfld4⟩
    obtain ⟨⟨A0, hp0⟩, hp1, hp2⟩ := hp
    obtain ⟨b, j, ls, cs0, k0, xs, scs, hr, hb, hi0, hc0, hxs, hsw, hTxs, _⟩ :=
      proj_reads_array hok hv hp0 hμ hfr hcl
    obtain ⟨b1, j1, ls1, cs1, k1, x1, hr1, hb1, hi1, hc1, hx1, S1, _, hx1t⟩ :=
      proj_reads hok hv hp1 hμ
    obtain ⟨rfl, rfl⟩ := hr.same hr1
    rw [hb] at hb1
    cases hb1
    obtain ⟨b2, j2, ls2, cs2, k2, x2, hr2, hb2, hi2, hc2, hx2, S2, _, hx2t⟩ :=
      proj_reads hok hv hp2 hμ
    obtain ⟨rfl, rfl⟩ := hr.same hr2
    rw [hb] at hb2
    cases hb2
    obtain ⟨iv, rfl⟩ := canon_long hx1 hx1t
    obtain ⟨ev, rfl⟩ := canon_long hx2 hx2t
    have hxlt := nth?_lt _ _ _ hxs
    have hlok : sliceLkup.Ok R := by simp [sliceLkup, Term.Ok]
    cases h' with
    | refl =>
      exact ⟨fun hq => hq.no_step (sliceFn_callv hv), fun hv' => by cases hv'⟩
    | @step m0 _ _ _ _ _ _ hs0 rest =>
      obtain ⟨rfl, rfl⟩ := (sliceFn_callv hv).det hs0
      by_cases hbad : iv < 0 ∨ Int64.ofNat scs.length < ev ∨ ev < iv
      · -- not a range within the array: a new empty array
        have hrun : ∃ μf r, Steps μ (.app defElementsWithFn
              (.argCons ".f0" (.proj v ".f0")
                (.argCons ".f1" (.alen (.proj v ".f0"))
                  (.argCons ".f2" sliceLkup
                    (.argCons ".f3" (.proj v ".f1")
                      (.argCons ".f4" (.proj v ".f2")
                        .recNil)))))) μf (.loc r) ∧ SoundM R T μf := by
          by_cases h1 : iv < 0
          · refine ⟨?storeA, ?rA, ?runA, ?g1A⟩
            case runA =>
              stps
              call
              stps
              call
              stps
              exact .refl
            case g1A => snd
          by_cases h2 : Int64.ofNat scs.length < ev
          · refine ⟨?storeB, ?rB, ?runB, ?g1B⟩
            case runB =>
              stps
              call
              stps
              call
              stps
              exact .refl
            case g1B => snd
          have h3 : ev < iv := by
            rcases hbad with h | h | h
            · exact (h1 h).elim
            · exact (h2 h).elim
            · exact h
          refine ⟨?storeC, ?rC, ?runC, ?g1C⟩
          case runC =>
            stps
            call
            stps
            call
            stps
            exact .refl
          case g1C => snd
        obtain ⟨μf, r, hrun, hsf⟩ := hrun
        exact fills_of_run hrun (.inl ⟨.loc, trivial, hsf⟩) μ' e' rest.steps
      have h1 : ¬ iv < 0 := fun h => hbad (.inl h)
      have h2 : ¬ Int64.ofNat scs.length < ev := fun h => hbad (.inr (.inl h))
      have h3 : ¬ ev < iv := fun h => hbad (.inr (.inr h))
      have hi0' : 0 ≤ iv.toInt := by
        have := h1
        rw [Int64.lt_iff_toInt_lt, Int64.toInt_zero] at this
        omega
      have hie : iv.toInt ≤ ev.toInt := by
        have := h3
        rw [Int64.lt_iff_toInt_lt] at this
        omega
      have he63 := Int64.toInt_lt ev
      obtain ⟨bb, en, rfl, rfl, hen, hbe⟩ : ∃ bb en, iv = Int64.ofNat bb ∧ ev = Int64.ofNat en ∧
          en < 2 ^ 63 ∧ bb ≤ en :=
        ⟨iv.toInt.toNat, ev.toInt.toNat, (int64_eq_ofNat iv hi0').symm,
          (int64_eq_ofNat ev (by omega)).symm, by omega, by omega⟩
      have hsub := int64_ofNat_sub hen hbe
      have hn0 : 0 ≤ (Int64.ofNat en - Int64.ofNat bb).toInt := by
        rw [hsub]; exact (int64_ofNat_toInt (by omega)).1
      -- up to the call of `verifybound`
      have hsegA : ∃ μa a a0, Steps μ (.app defElementsWithFn
            (.argCons ".f0" (.proj v ".f0")
              (.argCons ".f1" (.alen (.proj v ".f0"))
                (.argCons ".f2" sliceLkup
                  (.argCons ".f3" (.proj v ".f1")
                    (.argCons ".f4" (.proj v ".f2")
                      .recNil)))))) μa
            (.let_ (.app verifyboundFn (.loc a0)) (dewBody a)) ∧
          nth? μa a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
            [some (.loc xs), some (.lit (.long (Int64.ofNat scs.length))), some sliceLkup,
              some (.lit (.long (Int64.ofNat bb))), some (.lit (.long (Int64.ofNat en)))]) ∧
          nth? μa a0 = some (.record [".f0", ".f1", ".f2", ".f3"]
            [some (.loc xs), some (.lit (.long (Int64.ofNat scs.length))),
              some (.lit (.long (Int64.ofNat bb))), some (.lit (.long (Int64.ofNat en)))]) ∧
          Ext μ μa ∧ Shared μa (.loc xs) ∧ SoundM R T μa := by
        refine ⟨?storeK, ?argK, ?argsK, ?runK, ?g0K, ?g1K, ?g2K, ?g3K, ?g4K⟩
        case runK =>
          stps
          call
          stps
          exact .refl
        case g0K => sto
        case g1K => sto
        case g2K => grows
        case g3K => shr
        case g4K => snd
      obtain ⟨μa, a, a0, hsegA, haa, ha0, hextA, hshA, hsA⟩ := hsegA
      obtain ⟨μ1, vv, p, hsegB, hvv, hpp, hextB, hsB⟩ :=
        verifybound_inRange_snd (R := R) .loc hshA trivial ha0 h1 h2 h3 hsA
      obtain ⟨μ2, a2, ys, hsegC, hys2, ha2, hextC, hylo', hyhi, halo', hahi, hs2⟩ :=
        defElementsWith_tail_snd (R := R) (a := a) .loc .lam trivial hlok (hextB.nth haa) hvv hpp
          hn0 hsB
      have hseg := hsegA.trans ((Steps.let_ hsegB).trans hsegC)
      have hext1 := hextA.trans hextB
      have hext := hext1.trans hextC
      have hlen1 := hext1.length_le
      have hsame : ∀ l, l < μ.length → nth? μ2 l = nth? μ l := fun l hl => hext.nth_eq hl
      have hylo : μ.length ≤ ys := by omega
      have halo : μ.length ≤ a2 := by omega
      obtain ⟨S2', hok2, ht2⟩ :=
        (Steps.step (sliceFn_callv hv) hseg).preserves hok (.app hf ha)
      have hfr2 := Framed.mark (μ2 := μ2) hfr hok (by omega) (fun l hl _ => hsame l hl)
      rcases StepsN.past hseg rest with ⟨μ3, e3, hst⟩ | ⟨m2, hm2, h2'⟩
      · exact ⟨fun hq => hq.no_step hst, fun hv' => (hv'.no_step hst).elim⟩
      exact selInto_fillsOwn hR hrec (lkup := sliceLkup) (xv := .loc xs) .lam hlok .loc trivial
        hen hbe (en - bb) 0 bb _ μ2 a2 S2' A
        (List.replicate (Int64.ofNat en - Int64.ofNat bb).toInt.toNat none) (by omega) ha2 hys2
        (by rw [List.length_replicate, hsub, (int64_ofNat_toInt (by omega)).2]) (by omega)
        (FilledTo.new _) hfr2 (.inr ⟨hylo, hyhi⟩) (.inr ⟨halo, hahi⟩)
        (by simp [sliceLkup, Term.Clean])
        (fun h => h.elim hTxs (fun h => Nat.not_le.mpr hxlt h.1))
        (fun l h => .inl h)
        (fun l h => h.elim (fun h => by have := hμ.2 l h; omega) (fun h => h.2))
        hs2 hok2 ht2 m2 μ' e' (by omega) h2'

end HobbesCore
