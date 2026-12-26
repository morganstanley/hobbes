/-
`zipWith`: a loop whose step is a closure of its own.
-/
import HobbesCore.FillForeign

namespace HobbesCore

def minFn : Term :=
  .fixfn (.ite (.op2 (.cmp .lt .long) (.proj (.var 0) ".f0") (.proj (.var 0) ".f1"))
    (.proj (.var 0) ".f0")
    (.proj (.var 0) ".f1"))

@[unfolds] theorem minFn_subst (σ : Nat → Term) : minFn.subst σ = minFn := rfl

@[unfolds] theorem minFn_rename (ξ : Nat → Nat) : minFn.rename ξ = minFn := rfl

theorem minFn_call {μ : Store} {a : Nat} : Step μ (.app minFn (.loc a)) μ
  (.ite (.op2 (.cmp .lt .long) (.proj (.loc a) ".f0") (.proj (.loc a) ".f1"))
    (.proj (.loc a) ".f0")
    (.proj (.loc a) ".f1")) :=
  Step.betaFix .loc

def eachRangeCFn : Term :=
  .fixfn (.ite (.op2 (.cmp .lt .long) (.proj (.var 0) ".f1") (.proj (.var 0) ".f2"))
    (.let_ (.app applyCFn
        (.argCons ".f0" (.proj (.var 0) ".f0")
          (.argCons ".f1" (.proj (.var 0) ".f1")
            .recNil)))
      (.app (.var 2)
        (.argCons ".f0" (.proj (.var 1) ".f0")
          (.argCons ".f1" (.app addLI
              (.argCons ".f0" (.proj (.var 1) ".f1")
                (.argCons ".f1" (.lit (.int 1))
                  .recNil)))
            (.argCons ".f2" (.proj (.var 1) ".f2")
              .recNil)))))
    (.lit .unit))

@[unfolds] theorem eachRangeCFn_subst (σ : Nat → Term) : eachRangeCFn.subst σ = eachRangeCFn := rfl

@[unfolds] theorem eachRangeCFn_rename (ξ : Nat → Nat) : eachRangeCFn.rename ξ = eachRangeCFn := rfl

theorem eachRangeCFn_call {μ : Store} {a : Nat} : Step μ (.app eachRangeCFn (.loc a)) μ
  (.ite (.op2 (.cmp .lt .long) (.proj (.loc a) ".f1") (.proj (.loc a) ".f2"))
    (.let_ (.app applyCFn
        (.argCons ".f0" (.proj (.loc a) ".f0")
          (.argCons ".f1" (.proj (.loc a) ".f1")
            .recNil)))
      (.app eachRangeCFn
        (.argCons ".f0" (.proj (.loc a) ".f0")
          (.argCons ".f1" (.app addLI
              (.argCons ".f0" (.proj (.loc a) ".f1")
                (.argCons ".f1" (.lit (.int 1))
                  .recNil)))
            (.argCons ".f2" (.proj (.loc a) ".f2")
              .recNil)))))
    (.lit .unit)) :=
  Step.betaFix .loc


/-- The closure `zipWith` hands to `eachRangeC`: `\i.r[i] <- f(element(xs, i), element(ys, i))`. -/
def zipLam (el1 el2 : Term) : Term :=
  .lam (.let_ (.proj (.proj (.var 0) ".f0") ".f3")
    (.let_ (.proj (.proj (.var 1) ".f0") ".f2")
      (.let_ (.proj (.proj (.var 2) ".f0") ".f1")
        (.let_ (.proj (.proj (.var 3) ".f0") ".f0")
          (.let_ (.proj (.var 4) ".f1")
            (.aset .checked (.var 4) (.var 0) (.app (.var 1)
              (.argCons ".f0" (.app el1
                  (.argCons ".f0" (.var 2)
                    (.argCons ".f1" (.var 0)
                      .recNil)))
                (.argCons ".f1" (.app el2
                    (.argCons ".f0" (.var 3)
                      (.argCons ".f1" (.var 0)
                        .recNil)))
                  .recNil)))))))))

instance (el1 el2 : Term) [Code el1] [Code el2] : Code (zipLam el1 el2) :=
  ⟨fun σ => by simp only [zipLam, unfolds], fun ξ => by simp only [zipLam, unfolds],
    by simp [zipLam, Term.Clean, Code.clean], .lam⟩

/-- What `eachRangeC` goes on to do once the closure has been called. -/
def zipRest (a : Nat) : Term :=
  .app eachRangeCFn
    (.argCons ".f0" (.proj (.loc a) ".f0")
      (.argCons ".f1" (.app addLI
          (.argCons ".f0" (.proj (.loc a) ".f1")
            (.argCons ".f1" (.lit (.int 1))
              .recNil)))
        (.argCons ".f2" (.proj (.loc a) ".f2")
          .recNil)))

/-- `eachRangeC` at the closure's write of `t`. -/
def zipAt (r : Nat) (i : Int64) (a : Nat) (t : Term) : Term :=
  .let_ (.aset .checked (.loc r) (.lit (.long i)) t) (zipRest a)

theorem int64_ofNat_lt {i n : Nat} (hn : n < 2 ^ 63) (h : i < n) :
    Int64.ofNat i < Int64.ofNat n := by
  rw [Int64.lt_iff_toInt_lt, Int64.toInt_ofNat_of_lt (by omega), Int64.toInt_ofNat_of_lt hn]
  omega

theorem int64_ofNat_not_lt {i n : Nat} (hn : n < 2 ^ 63) (hi : i < 2 ^ 63) (h : n ≤ i) :
    ¬ Int64.ofNat i < Int64.ofNat n := by
  rw [Int64.lt_iff_toInt_lt, Int64.toInt_ofNat_of_lt hi, Int64.toInt_ofNat_of_lt hn]
  omega

/-- Where `eachRangeC` with `zipWith`'s closure has stopped: as `FillsOrForeign`, at `()`. -/
def ZipStops (r : Nat) (μ' : Store) (u : Term) : Prop :=
  (∀ q, Fault q μ' u → ForeignFault r q) ∧
  (Value u → u = .lit .unit ∧ ∃ cs, nth? μ' r = some (.array cs) ∧ Written cs)

theorem ZipStops.of_fault {r : Nat} {μ' : Store} {u : Term} {q0 : FaultKind}
    (hq0 : Fault q0 μ' u) (hf : ForeignFault r q0) : ZipStops r μ' u :=
  ⟨fun q hq => by rw [← hq0.kind_unique hq]; exact hf, fun hv => (hv.no_fault hq0).elim⟩

set_option maxHeartbeats 8000000 in
/--
`eachRangeC(c, i, n)`, for `c` the closure `zipWith` makes, `r` an array of `n`
cells with those below `i` written and nothing written to the rest, where
none of `f`, `xs` and `ys` names `r`, the closure or the loop's own arguments.
Every run of it that has stopped is at `()` with every cell of `r` written, or
is about to fail in `element` or in `f`.
-/
theorem zipLoop_stops {el1 el2 : Term} [Code el1] [Code el2] {r p env n : Nat} (hn : n < 2 ^ 63)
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
    (hok : StoreOk S μ) (ht : HasType S [] (.app eachRangeCFn (.loc a)) A)
    (μ' : Store) (e' : Term) (h' : Steps μ (.app eachRangeCFn (.loc a)) μ' e')
    (hstuck : Stuck μ' e') : ZipStops r μ' e' := by
  obtain ⟨hfv, _, hfT⟩ := hok.recCell henv (k := 0) (v := f) rfl
  obtain ⟨hxv, _, hxT⟩ := hok.recCell henv (k := 1) (v := xv) rfl
  obtain ⟨hyv, _, hyT⟩ := hok.recCell henv (k := 2) (v := yv) rfl
  haveI := hfT.closedTm
  haveI := hxT.closedTm
  haveI := hyT.closedTm
  have hel1 : Value el1 := Code.value
  have hel2 : Value el2 := Code.value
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
    cases hseg.past_stuck h' hstuck with
    | refl => exact ⟨fun _ hq => (Value.lit.no_fault hq).elim, fun _ => ⟨rfl, dcs, hr, hfill.written⟩⟩
    | step hs _ => exact (Value.lit.no_step hs).elim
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
  have mk : ∀ (t : Term), t.Clean T → t.Clean (fun l => μ.length ≤ l) → t.Clean (fun l => T l ∨ (μ.length ≤ l ∧ l < μ.length + 6)) :=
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
      Framed (fun l => T l ∨ (μ.length ≤ l ∧ l < μ.length + 6)) μc ∧ ¬ (T c ∨ (μ.length ≤ c ∧ c < μ.length + 6)) ∧
      (∀ l o, nth? μ l = some o → nth? μc l = some o) := by
    refine ⟨?st, ?cb, ?run, ?fr, ?nc, ?keep⟩
    case run =>
      apply Steps.step eachRangeCFn_call
      stps
      call
      stps
      exact .refl
    case keep => intro l o h; sto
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
  obtain ⟨μc, c, hseg1, hfrc, hnc, keep0⟩ := hseg1
  obtain ⟨S1, hok1, ht1⟩ := hseg1.preserves hok ht
  have hT1 : ∀ l, T l → T l ∨ (μ.length ≤ l ∧ l < μ.length + 6) := fun _ h => .inl h
  have EC1 := ((EvalCtx.let_ (zipRest a)).comp
    (EvalCtx.asetV (k := .checked) (a := .loc r) (i := .lit (.long (Int64.ofNat i))) .loc .lit)).comp
    ((EvalCtx.appR hfv).comp (EvalCtx.argConsL ".f0"
      (.argCons ".f1" (.app el2 (.argCons ".f0" yv (.argCons ".f1" (.lit (.long (Int64.ofNat i))) .recNil)))
        .recNil)))
  rcases foreign_call EC1 hfrc (t0 := .app el1 (.loc c)) ⟨Code.clean_any el1 _, hnc⟩ hok1 ht1
      (hseg1.past_stuck h' hstuck) hstuck with ⟨q0, hq0, hff⟩ | ⟨μv1, w1, Sv1, hw1, _, hrest1,
        hw1c, hfrv1, heq1, hokv1, htv1⟩
  · exact .of_fault hq0 (hff r (.inl hTr))
  have keep1 : ∀ l o, T l → nth? μ l = some o → nth? μv1 l = some o :=
    fun l o hT h => by rw [heq1 l (.inl hT)]; exact keep0 l o h
  -- up to the call of `element` on `ys`
  have hseg2 : ∃ μc c, Steps μv1
        (zipAt r (Int64.ofNat i) a (.app f (.argCons ".f0" w1
          (.argCons ".f1" (.app el2 (.argCons ".f0" yv (.argCons ".f1" (.lit (.long (Int64.ofNat i))) .recNil)))
            .recNil)))) μc
        (zipAt r (Int64.ofNat i) a (.app f (.argCons ".f0" w1
          (.argCons ".f1" (.app el2 (.loc c)) .recNil)))) ∧
      Framed (fun l => T l ∨ (μ.length ≤ l ∧ l < μ.length + 6)) μc ∧ ¬ (T c ∨ (μ.length ≤ c ∧ c < μ.length + 6)) ∧
      (∀ l o, nth? μv1 l = some o → nth? μc l = some o) := by
    refine ⟨?stB, ?cbB, ?runB, ?frB, ?ncB, ?keepB⟩
    case runB =>
      unfold zipAt
      stps
      exact .refl
    case keepB => intro l o h; sto
    all_goals
      have h1 := hfrv1.push (o := .record [] []) CellsClean.nil
      have h2 := h1.push (o := .record [".f1"] [some (.lit (.long (Int64.ofNat i)))])
        (CellsClean.cons_some (hlit _) .nil)
      have h3 := Framed.append h2 (o := .record [".f0", ".f1"] [some yv, some (.lit (.long (Int64.ofNat i)))])
        (CellsClean.cons_some hyc1 (.cons_some (hlit _) .nil))
    case frB => exact h3.1
    case ncB => exact h3.2.1
  obtain ⟨μc2, c2, hseg2, hfrc2, hnc2, keepc2⟩ := hseg2
  obtain ⟨S2, hok2, ht2⟩ := hseg2.preserves hokv1 htv1
  have EC2 := ((EvalCtx.let_ (zipRest a)).comp
    (EvalCtx.asetV (k := .checked) (a := .loc r) (i := .lit (.long (Int64.ofNat i))) .loc .lit)).comp
    ((EvalCtx.appR hfv).comp ((EvalCtx.argConsR ".f0" hw1).comp (EvalCtx.argConsL ".f1" .recNil)))
  rcases foreign_call EC2 hfrc2 (t0 := .app el2 (.loc c2)) ⟨Code.clean_any el2 _, hnc2⟩ hok2 ht2
      (hseg2.past_stuck hrest1 hstuck) hstuck with ⟨q0, hq0, hff⟩ | ⟨μv2, w2, Sv2, hw2, _, hrest2,
        hw2c, hfrv2, heq2, hokv2, htv2⟩
  · exact .of_fault hq0 (hff r (.inl hTr))
  have keep2 : ∀ l o, T l → nth? μ l = some o → nth? μv2 l = some o :=
    fun l o hT h => by rw [heq2 l (.inl hT)]; exact keepc2 l o (keep1 l o hT h)
  -- up to the call of `f`
  have hseg3 : ∃ μc c, Steps μv2
        (zipAt r (Int64.ofNat i) a (.app f (.argCons ".f0" w1 (.argCons ".f1" w2 .recNil)))) μc
        (zipAt r (Int64.ofNat i) a (.app f (.loc c))) ∧
      Framed (fun l => T l ∨ (μ.length ≤ l ∧ l < μ.length + 6)) μc ∧ ¬ (T c ∨ (μ.length ≤ c ∧ c < μ.length + 6)) ∧
      (∀ l o, nth? μv2 l = some o → nth? μc l = some o) := by
    refine ⟨?stD, ?cbD, ?runD, ?frD, ?ncD, ?keepD⟩
    case runD =>
      unfold zipAt
      stps
      exact .refl
    case keepD => intro l o h; sto
    all_goals
      have h1 := hfrv2.push (o := .record [] []) CellsClean.nil
      have h2 := h1.push (o := .record [".f1"] [some w2]) (CellsClean.cons_some hw2c .nil)
      have h3 := Framed.append h2 (o := .record [".f0", ".f1"] [some w1, some w2])
        (CellsClean.cons_some (hw1c) (.cons_some hw2c .nil))
    case frD => exact h3.1
    case ncD => exact h3.2.1
  obtain ⟨μc3, c3, hseg3, hfrc3, hnc3, keepc3⟩ := hseg3
  obtain ⟨S3, hok3, ht3⟩ := hseg3.preserves hokv2 htv2
  have EC3 := (EvalCtx.let_ (zipRest a)).comp
    (EvalCtx.asetV (k := .checked) (a := .loc r) (i := .lit (.long (Int64.ofNat i))) .loc .lit)
  rcases foreign_call EC3 hfrc3 (t0 := .app f (.loc c3)) ⟨hfc1, hnc3⟩ hok3 ht3
      (hseg3.past_stuck hrest2 hstuck) hstuck with ⟨q0, hq0, hff⟩ | ⟨μv, w, Sv, hw, _, hrest3,
        _, hfrv, heq3, hokv, htv⟩
  · exact .of_fault hq0 (hff r (.inl hTr))
  have keep3 : ∀ l o, T l → nth? μ l = some o → nth? μv l = some o :=
    fun l o hT h => by rw [heq3 l (.inl hT)]; exact keepc3 l o (keep2 l o hT h)
  have hav := keep3 a _ hTa ha
  have hrv := keep3 r _ hTr hr
  have hpv := keep3 p _ hTp hp
  have henvv := keep3 env _ hTenv henv
  obtain ⟨μ1, w', hext, hwr⟩ := write_blank hokv htv hw hrv hi0 hblank
  have hseg4 : ∃ μ2 a2, Steps μv (zipAt r (Int64.ofNat i) a w) μ2 (.app eachRangeCFn (.loc a2)) ∧
      nth? μ2 a2 = some (.record [".f0", ".f1", ".f2"]
        [some (.pack (.loc p)), some (.lit (.long (Int64.ofNat i + Int32.toInt64 1))), some (.lit (.long (Int64.ofNat n)))]) ∧
      nth? μ2 r = some (.array (setNth dcs (Int64.ofNat i).toInt.toNat (some w'))) ∧
      nth? μ2 p = some (.record [".f0", ".f1"] [some (zipLam el1 el2), some (.loc env)]) ∧
      nth? μ2 env = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some xv, some yv, some (.loc r)]) ∧
      Ext (setCell μ1 r (Int64.ofNat i).toInt.toNat (some w')) μ2 ∧
      μv.length ≤ a2 ∧ a2 < μ2.length := by
    refine ⟨?store2, ?args2, ?run2, ?g1C, ?g2C, ?g3C, ?g7C, ?g4C, ?g5C, ?g6C⟩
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
    case g5C =>
      have := hext.length_le
      simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
      omega
    case g6C =>
      simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
      omega
  obtain ⟨μ2, a2, hseg4, ha2, hr2, hp2, henv2, hext2, hale, halt⟩ := hseg4
  obtain ⟨S4, hok4, ht4⟩ := hseg4.preserves hokv htv
  have hfr2 := Framed.mark_written hfrv hokv (.inl hTr) hext hext2
  have hclv := (hokv.closed henvv : CellsClean _ _)
  have mk2 : ∀ (t : Term), t.Clean (fun l => T l ∨ (μ.length ≤ l ∧ l < μ.length + 6)) → t.Clean (fun l => μv.length ≤ l) →
      t.Clean (fun l => (T l ∨ (μ.length ≤ l ∧ l < μ.length + 6)) ∨
        (μv.length ≤ l ∧ l < μ2.length)) :=
    fun t h1 h2 => Term.Clean.or t h1 (Term.Clean.mono (fun _ h => h.1) t h2)
  rw [← int64_ofNat_succ] at ha2
  exact zipLoop_stops hn k' (i + 1) _ μ2 a2 S4 A f xv yv
    (setNth dcs (Int64.ofNat i).toInt.toNat (some w')) ha2 hp2 henv2 hr2
    (by rw [length_setNth]; exact hdl) (by omega) (by rw [hin]; exact hfill.set (by omega) w')
    hfr2 (.inl (.inl hTr)) (.inr ⟨hale, halt⟩) (.inl (.inl hTp)) (.inl (.inl hTenv))
    (mk2 f hfc1 (hclv f List.mem_cons_self))
    (mk2 xv hxc1 (hclv xv (List.mem_cons_of_mem _ List.mem_cons_self)))
    (mk2 yv hyc1 (hclv yv (List.mem_cons_of_mem _ (List.mem_cons_of_mem _ List.mem_cons_self))))
    hok4 ht4 μ' e' (hseg4.past_stuck hrest3 hstuck) hstuck
termination_by k

/-!
## `zipWith`

    zipWith f xs ys = do {
      n = min(size(xs), size(ys));
      r = newArray(n);
      eachRangeC(\i.r[i] <- f(element(xs, i), element(ys, i)), 0L, n);
      return r
    }
-/

/-- The closure, as `zipWith` makes it from its arguments `a` and the new array `r`. -/
@[irreducible] def zipClo (el1 el2 a r : Term) : Term :=
  (.pack (.recCons ".f0" (zipLam el1 el2)
    (.recCons ".f1" (.recCons ".f0" (.proj a ".f0")
        (.recCons ".f1" (.proj a ".f1")
          (.recCons ".f2" (.proj a ".f2")
            (.recCons ".f3" r .recNil))))
      .recNil)))

@[unfolds] theorem zipClo_subst {el1 el2 : Term} [Code el1] [Code el2] (a r : Term)
    (σ : Nat → Term) :
    (zipClo el1 el2 a r).subst σ = zipClo el1 el2 (a.subst σ) (r.subst σ) := by
  unfold zipClo
  simp only [unfolds]

/-- Making the closure: two new records, and nothing else changed. -/
theorem zipClo_steps {el1 el2 : Term} [Code el1] [Code el2] {f : Term} {μ : Store}
    {a r xs ys : Nat} {scs tcs rcs : Cells}
    (ha : nth? μ a = some (.record [".f0", ".f1", ".f2"]
      [some f, some (.loc xs), some (.loc ys)]))
    (hxs : nth? μ xs = some (.array scs)) (hys : nth? μ ys = some (.array tcs))
    (hr : nth? μ r = some (.array rcs)) (hfv : Value f) (hfs : Shared μ f) :
    ∃ μ2 p env, Steps μ (zipClo el1 el2 (.loc a) (.loc r)) μ2 (.pack (.loc p)) ∧
      nth? μ2 p = some (.record [".f0", ".f1"] [some (zipLam el1 el2), some (.loc env)]) ∧
      nth? μ2 env = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some (.loc xs), some (.loc ys), some (.loc r)]) ∧
      Ext μ μ2 ∧ μ.length ≤ p ∧ p < μ2.length ∧ μ.length ≤ env ∧ env < μ2.length := by
  have hzv : Value (zipLam el1 el2) := Code.value
  refine ⟨?store, ?pp, ?ee, ?run, ?g1, ?g2, ?g3, ?g4, ?g5, ?g6, ?g7⟩
  case run =>
    unfold zipClo
    stps
    exact .refl
  case g1 => sto
  case g2 => sto
  case g3 => grows
  all_goals simp only [List.length_append, List.length_cons, List.length_nil]
  all_goals omega

def zipWithG (el1 el2 : Term) : Term :=
  .fixfn (.let_ (.app minFn
      (.argCons ".f0" (.alen (.proj (.var 0) ".f1"))
        (.argCons ".f1" (.alen (.proj (.var 0) ".f2")) .recNil)))
    (.let_ (.anew (.var 0))
      (.let_ (.app eachRangeCFn
          (.argCons ".f0" (zipClo el1 el2 (.var 2) (.var 0))
            (.argCons ".f1" (.lit (.long 0))
              (.argCons ".f2" (.var 1) .recNil))))
        (.var 1))))

theorem zipWithG_call {el1 el2 : Term} [Code el1] [Code el2] {μ : Store} {a : Nat} :
    Step μ (.app (zipWithG el1 el2) (.loc a)) μ
  (.let_ (.app minFn
      (.argCons ".f0" (.alen (.proj (.loc a) ".f1"))
        (.argCons ".f1" (.alen (.proj (.loc a) ".f2")) .recNil)))
    (.let_ (.anew (.var 0))
      (.let_ (.app eachRangeCFn
          (.argCons ".f0" (zipClo el1 el2 (.loc a) (.var 0))
            (.argCons ".f1" (.lit (.long 0))
              (.argCons ".f2" (.var 1) .recNil))))
        (.var 1)))) := by
  have h : Step μ (.app (zipWithG el1 el2) (.loc a)) μ _ := Step.betaFix (b := _) .loc
  simp only [unfolds] at h
  exact h

set_option maxHeartbeats 8000000 in
/--
`zipWith(f, xs, ys)`, for a function `f`, arrays `xs` and `ys` and any
`element`s. Every run of it that has stopped is at the new array with every
cell written, or is about to fail in `element` or in `f`, which cannot reach
the new array.
-/
theorem zipWithG_stops {el1 el2 : Term} [Code el1] [Code el2] {f : Term} {μ : Store}
    {a xs ys : Nat} {scs tcs : Cells} {S : Ctx} {A : Ty}
    (ha : nth? μ a = some (.record [".f0", ".f1", ".f2"]
      [some f, some (.loc xs), some (.loc ys)]))
    (hxs : nth? μ xs = some (.array scs)) (hys : nth? μ ys = some (.array tcs))
    (hsl : scs.length < 2 ^ 63) (htl : tcs.length < 2 ^ 63)
    {B C : Ty} (hft : HasType S [] f (.fn B C))
    (hok : StoreOk S μ) (ht : HasType S [] (.app (zipWithG el1 el2) (.loc a)) A) :
    ∀ (μ' : Store) (e' : Term), Steps μ (.app (zipWithG el1 el2) (.loc a)) μ' e' → Stuck μ' e' →
      FillsOrForeign (μ.length + 3) μ' e' := by
  intro μ' e' h' hstuck
  obtain ⟨hs0, hsn⟩ := int64_ofNat_toInt hsl
  obtain ⟨ht0, htn⟩ := int64_ofNat_toInt htl
  have hxlt := nth?_lt _ _ _ hxs
  have hylt := nth?_lt _ _ _ hys
  have halt := nth?_lt _ _ _ ha
  obtain ⟨hfv, _, hfT⟩ := hok.recCell ha (k := 0) (v := f) rfl
  haveI := hfT.closedTm
  have hfs : Shared μ f := by
    rcases canon_fn hfv hft with ⟨b, rfl⟩ | ⟨b, rfl⟩
    · exact .lam
    · exact .fixfn
  -- up to where the closure is made
  have hsegA : ∃ n μ1 r, n < 2 ^ 63 ∧
      Steps μ (.app (zipWithG el1 el2) (.loc a)) μ1
        (.let_ (.app eachRangeCFn
          (.argCons ".f0" (zipClo el1 el2 (.loc a) (.loc r))
            (.argCons ".f1" (.lit (.long 0))
              (.argCons ".f2" (.lit (.long (Int64.ofNat n))) .recNil)))) (.loc r)) ∧
      nth? μ1 r = some (.array (List.replicate (Int64.ofNat n).toInt.toNat none)) ∧ Ext μ μ1 ∧
      r = μ.length + 3 ∧ μ1.length = μ.length + 4 := by
    by_cases hc : Int64.ofNat scs.length < Int64.ofNat tcs.length
    ·
      refine ⟨scs.length, ?store, ?rr, by assumption, ?run, ?g1, ?g2, ?g3, ?g4⟩
      case run =>
        apply Steps.step zipWithG_call
        stps
        call
        stps
        exact .refl
      case g1 => sto
      case g2 => grows
      all_goals simp only [List.length_append, List.length_cons, List.length_nil]
    ·
      refine ⟨tcs.length, ?storeN, ?rrN, by assumption, ?runN, ?g1N, ?g2N, ?g3N, ?g4N⟩
      case runN =>
        apply Steps.step zipWithG_call
        stps
        call
        stps
        exact .refl
      case g1N => sto
      case g2N => grows
      all_goals simp only [List.length_append, List.length_cons, List.length_nil]
  obtain ⟨n, μ1, r, hn, hsegA, hr1, hext1, hreq, hlen1⟩ := hsegA
  obtain ⟨hn0, hnn⟩ := int64_ofNat_toInt hn
  rw [hnn] at hr1
  obtain ⟨μ2, p, env, hclo, hp2, henv2, hext2, hple, hplt, hele, helt⟩ :=
    zipClo_steps (el1 := el1) (el2 := el2) (hext1.nth ha) (hext1.nth hxs) (hext1.nth hys) hr1 hfv
      (hfs.ext hext1)
  have hsegB : ∃ μ3 a2, Steps μ2
        (.let_ (.app eachRangeCFn
          (.argCons ".f0" (.pack (.loc p))
            (.argCons ".f1" (.lit (.long 0))
              (.argCons ".f2" (.lit (.long (Int64.ofNat n))) .recNil)))) (.loc r)) μ3
        (.let_ (.app eachRangeCFn (.loc a2)) (.loc r)) ∧
      nth? μ3 a2 = some (.record [".f0", ".f1", ".f2"]
        [some (.pack (.loc p)), some (.lit (.long (Int64.ofNat 0))),
          some (.lit (.long (Int64.ofNat n)))]) ∧
      Ext μ2 μ3 ∧ μ2.length ≤ a2 ∧ a2 < μ3.length := by
    refine ⟨?storeB, ?argsB, ?runB, ?g1B, ?g2B, ?g3B, ?g4B⟩
    case runB =>
      stps
      exact .refl
    case g1B => sto
    case g2B => grows
    all_goals simp only [List.length_append, List.length_cons, List.length_nil]
    all_goals omega
  obtain ⟨μ3, a2, hsegB, ha3, hext3, hale, halt3⟩ := hsegB
  have hrun : Steps μ (.app (zipWithG el1 el2) (.loc a)) μ3
      (.let_ (.app eachRangeCFn (.loc a2)) (.loc r)) := by
    apply hsegA.trans
    run hclo
  have hext : Ext μ μ3 := (hext1.trans hext2).trans hext3
  have hl1 := hext1.length_le
  have hl2 := hext2.length_le
  have hl3 := hext3.length_le
  obtain ⟨S3, hok3, ht3⟩ := hrun.preserves hok ht
  obtain ⟨A0, ht0'⟩ := (EvalCtx.let_ (.loc r)).typed ht3
  have hfr := Framed.mark (μ2 := μ3) (Framed.none μ) hok hext.length_le
    (fun l hl _ => hext.nth_eq hl)
  have hfcl : f.Clean (fun l => μ.length ≤ l) :=
    (hok.closed ha : CellsClean _ _) f List.mem_cons_self
  have hfc : f.Clean (fun l => False ∨ (μ.length ≤ l ∧ l < μ3.length)) :=
    Term.Clean.mono (fun _ h => h.elim False.elim (fun h => h.1)) f hfcl
  subst hreq
  have loop := zipLoop_stops (el1 := el1) (el2 := el2) (r := μ.length + 3) (p := p) (env := env)
    hn n 0 _ μ3 a2 S3 A0 f (.loc xs) (.loc ys) (List.replicate n none) ha3
    (hext3.nth hp2) (hext3.nth henv2) (hext3.nth (hext2.nth hr1)) List.length_replicate
    (by omega) (FilledTo.new n) hfr (.inr ⟨by omega, by omega⟩) (.inr ⟨by omega, halt3⟩)
    (.inr ⟨by omega, by omega⟩) (.inr ⟨by omega, by omega⟩) hfc
    (fun h => h.elim id (fun h => Nat.not_le.mpr hxlt h.1))
    (fun h => h.elim id (fun h => Nat.not_le.mpr hylt h.1)) hok3 ht0'
  rcases ctx_call (EvalCtx.let_ (.loc (μ.length + 3))) hok3 ht3 (hrun.past_stuck h' hstuck) hstuck
    with ⟨q0, ts, hsteps, hq0, hqu⟩ | ⟨μv, w, hw, hsteps, hrest⟩
  · exact .of_fault hqu ((loop μ' ts hsteps hq0.stuck).1 q0 hq0)
  · obtain ⟨rfl, cs, hrv, hwr⟩ := (loop μv w hsteps hw.stuck).2 hw
    have hfin : Steps μv (.let_ (.lit .unit) (.loc (μ.length + 3))) μv (.loc (μ.length + 3)) := by
      stps
      exact .refl
    cases hfin.past_stuck hrest hstuck with
    | refl => exact .of_value hrv hwr
    | step hs _ => exact (Value.loc.no_step hs).elim

end HobbesCore
