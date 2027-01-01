/-
More of the boot scripts' loops that call code that is not their own, proved
with `Foreign.lean`: `fmap` on arrays for any instance of `apply` and
`element`, `mapC`, `mapIdx` and `scanl`.

Each theorem is of every run of the function that has stopped
(`FillsOrForeign`): it is at the new array with every cell written, or it is
about to fail in code that was handed to the loop and could not reach the new
array. None says that a run ends, since that code may not.
-/
import HobbesCore.Foreign

namespace HobbesCore

/-!
## `fmap`, for arrays

    fmapArrStep f xs i rs = if (i == length(rs)) then rs else
      do { rs[i] <- apply(f, element(xs, i)); return fmapArrStep(f, xs, i+1, rs) }
    fmap f xs = fmapArrStep(f, xs, 0L, newArray(length(xs)))

`apply` and `element` are methods of classes, and which code they are depends
on what `f` and `xs` are: a plain function or a closure, an array or something
stored. The loop is the same for all of them and so is the proof: `ap` and
`el` are any code. The loop stops at the length of `rs`, so it needs nothing
of `xs`, which only `element` reads.
-/

def applyFn : Term :=
  .fixfn (.app (.proj (.var 0) ".f0")
    (.argCons ".f0" (.proj (.var 0) ".f1")
      .recNil))

@[unfolds] theorem applyFn_subst (σ : Nat → Term) : applyFn.subst σ = applyFn := rfl

@[unfolds] theorem applyFn_rename (ξ : Nat → Nat) : applyFn.rename ξ = applyFn := rfl

theorem applyFn_call {μ : Store} {a : Nat} : Step μ (.app applyFn (.loc a)) μ
  (.app (.proj (.loc a) ".f0")
    (.argCons ".f0" (.proj (.loc a) ".f1")
      .recNil)) :=
  Step.betaFix .loc


instance : Code addLI := ⟨fun _ => rfl, fun _ => rfl, by simp [addLI, Term.Clean], .fixfn⟩
instance : Code applyFn := ⟨fun _ => rfl, fun _ => rfl, by simp [applyFn, Term.Clean], .fixfn⟩
instance : Code elementFn := ⟨fun _ => rfl, fun _ => rfl, by simp [elementFn, Term.Clean], .fixfn⟩

/-- `fmapArrStep`, with `ap` for `apply` and `el` for `element`. -/
def fmapStepG (ap el : Term) : Term :=
  .fixfn (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f2") (.alen (.proj (.var 0) ".f3")))
    (.proj (.var 0) ".f3")
    (.let_ (.aset .checked (.proj (.var 0) ".f3") (.proj (.var 0) ".f2") (.app ap
          (.argCons ".f0" (.proj (.var 0) ".f0")
            (.argCons ".f1" (.app el
                (.argCons ".f0" (.proj (.var 0) ".f1")
                  (.argCons ".f1" (.proj (.var 0) ".f2")
                    .recNil)))
              .recNil))))
      (.app (.var 2)
        (.argCons ".f0" (.proj (.var 1) ".f0")
          (.argCons ".f1" (.proj (.var 1) ".f1")
            (.argCons ".f2" (.app addLI
                (.argCons ".f0" (.proj (.var 1) ".f2")
                  (.argCons ".f1" (.lit (.int 1))
                    .recNil)))
              (.argCons ".f3" (.proj (.var 1) ".f3")
                .recNil)))))))

instance (ap el : Term) [Code ap] [Code el] : Code (fmapStepG ap el) :=
  ⟨fun σ => by simp only [fmapStepG, unfolds], fun ξ => by simp only [fmapStepG, unfolds],
    by simp [fmapStepG, Term.Clean, Code.clean], .fixfn⟩

theorem fmapStepG_call {ap el : Term} [Code ap] [Code el] {μ : Store} {a : Nat} :
    Step μ (.app (fmapStepG ap el) (.loc a)) μ
  (.ite (.op2 (.cmp .eq .long) (.proj (.loc a) ".f2") (.alen (.proj (.loc a) ".f3")))
    (.proj (.loc a) ".f3")
    (.let_ (.aset .checked (.proj (.loc a) ".f3") (.proj (.loc a) ".f2") (.app ap
          (.argCons ".f0" (.proj (.loc a) ".f0")
            (.argCons ".f1" (.app el
                (.argCons ".f0" (.proj (.loc a) ".f1")
                  (.argCons ".f1" (.proj (.loc a) ".f2")
                    .recNil)))
              .recNil))))
      (.app (fmapStepG ap el)
        (.argCons ".f0" (.proj (.loc a) ".f0")
          (.argCons ".f1" (.proj (.loc a) ".f1")
            (.argCons ".f2" (.app addLI
                (.argCons ".f0" (.proj (.loc a) ".f2")
                  (.argCons ".f1" (.lit (.int 1))
                    .recNil)))
              (.argCons ".f3" (.proj (.loc a) ".f3")
                .recNil))))))) := by
  have h : Step μ (.app (fmapStepG ap el) (.loc a)) μ _ := Step.betaFix (b := _) .loc
  simp only [unfolds] at h
  exact h

/-- What `fmapArrStep` goes on to do once `rs[i] <- apply(f, element(xs, i))` is done. -/
def fmapRestG (ap el : Term) (a : Nat) : Term :=
  .app (fmapStepG ap el)
    (.argCons ".f0" (.proj (.loc a) ".f0")
      (.argCons ".f1" (.proj (.loc a) ".f1")
        (.argCons ".f2" (.app addLI
            (.argCons ".f0" (.proj (.loc a) ".f2")
              (.argCons ".f1" (.lit (.int 1))
                .recNil)))
          (.argCons ".f3" (.proj (.loc a) ".f3")
            .recNil))))

/-- `fmapArrStep` at `rs[i] <- t`. -/
def fmapAtG (ap el : Term) (ys : Nat) (i : Int64) (a : Nat) (t : Term) : Term :=
  .let_ (.aset .checked (.loc ys) (.lit (.long i)) t) (fmapRestG ap el a)

set_option maxHeartbeats 4000000 in
/--
`fmapArrStep(f, xs, i, ys)`, where the cells of `ys` below `i` are written,
nothing has been written to the rest, and neither `f` nor `xs` names `ys` or
the loop's own arguments. Every run of it that has stopped is at `ys` with
every cell written, or is about to fail in `element` or `apply`.
-/
theorem fmapStepG_stops {ap el : Term} [Code ap] [Code el] {ys n : Nat} (hn : n < 2 ^ 63) :
    ∀ (k i : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty) (f xv : Term)
      (dcs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some xv, some (.lit (.long (Int64.ofNat i))), some (.loc ys)]) →
      nth? μ ys = some (.array dcs) → dcs.length = n → i + k = n → FilledTo i dcs →
      Framed T μ → T ys → T a → f.Clean T → xv.Clean T → Value f → Value xv →
      StoreOk S μ → HasType S [] (.app (fmapStepG ap el) (.loc a)) A →
      ∀ (μ' : Store) (e' : Term), Steps μ (.app (fmapStepG ap el) (.loc a)) μ' e' → Stuck μ' e' →
        FillsOrForeign ys μ' e'
  | 0, i, T, μ, a, S, A, f, xv, dcs, ha, hys, hdl, hik, hfill, hfr, hTys, hTa, hfc, hxc, hfv, hxv,
      hok, ht => by
    intro μ' e' h' hstuck
    have hi : Int64.ofNat i = Int64.ofNat dcs.length := by
      have : i = n := by omega
      rw [hdl, this]
    have hseg : Steps μ (.app (fmapStepG ap el) (.loc a)) μ (.loc ys) := by
      apply Steps.step fmapStepG_call
      stps
      exact .refl
    have hid : i = dcs.length := by omega
    subst hid
    cases hseg.past_stuck h' hstuck with
    | refl => exact .of_value hys hfill.written
    | step hs _ => exact (Value.loc.no_step hs).elim
  | k + 1, i, T, μ, a, S, A, f, xv, dcs, ha, hys, hdl, hik, hfill, hfr, hTys, hTa, hfc, hxc, hfv,
      hxv, hok, ht => by
    intro μ' e' h' hstuck
    have hap : Value ap := Code.value
    have hel : Value el := Code.value
    have hi63 : i < 2 ^ 63 := by omega
    obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
    have hne : ¬ Int64.ofNat i = Int64.ofNat dcs.length := by
      intro h
      have := int64_ofNat_inj hi63 (by omega) h
      omega
    have hne' : ¬ Int64.ofNat i = Int64.ofNat n := hdl ▸ hne
    have hblank : nth? dcs i = some none := hfill.2 i (Nat.le_refl _) (by omega)
    rw [← hin] at hblank
    have hlit : (Term.lit (.long (Int64.ofNat i))).Clean T := trivial
    -- up to the call of `element`
    have hseg1 : ∃ μc c, Steps μ (.app (fmapStepG ap el) (.loc a)) μc
          (fmapAtG ap el ys (Int64.ofNat i) a (.app ap (.argCons ".f0" f
            (.argCons ".f1" (.app el (.loc c)) .recNil)))) ∧ Framed T μc ∧ ¬ T c ∧
        nth? μc ys = some (.array dcs) ∧
        nth? μc a = some (.record [".f0", ".f1", ".f2", ".f3"]
          [some f, some xv, some (.lit (.long (Int64.ofNat i))), some (.loc ys)]) := by
      refine ⟨?st, ?cb, ?run, ?fr, ?nc, ?g1, ?g2⟩
      case run =>
        apply Steps.step fmapStepG_call
        stps
        exact .refl
      case g1 => sto
      case g2 => sto
      all_goals
        have h1 := hfr.push (o := .record [] []) CellsClean.nil
        have h2 := h1.push (o := .record [".f1"] [some (.lit (.long (Int64.ofNat i)))])
          (CellsClean.cons_some hlit .nil)
        have h3 := Framed.append h2
          (o := .record [".f0", ".f1"] [some xv, some (.lit (.long (Int64.ofNat i)))])
          (CellsClean.cons_some hxc (.cons_some hlit .nil))
      case fr => exact h3.1
      case nc => exact h3.2.1
    obtain ⟨μc, c, hseg1, hfrc, hnc, hysc, hac⟩ := hseg1
    obtain ⟨S1, hok1, ht1⟩ := hseg1.preserves hok ht
    have EC1 := ((EvalCtx.let_ (fmapRestG ap el a)).comp
      (EvalCtx.asetV (k := .checked) (a := .loc ys) (i := .lit (.long (Int64.ofNat i))) .loc .lit)).comp
      ((EvalCtx.appR hap).comp ((EvalCtx.argConsR ".f0" hfv).comp (EvalCtx.argConsL ".f1" .recNil)))
    rcases foreign_call EC1 hfrc (t0 := .app el (.loc c)) ⟨Code.clean_any el T, hnc⟩ hok1 ht1
        (hseg1.past_stuck h' hstuck) hstuck with ⟨q0, hq0, hff⟩ | ⟨μv1, w1, Sv1, hw1, _, hrest1,
          hw1c, hfrv1, heq1, hokv1, htv1⟩
    · exact .of_fault hq0 (hff ys hTys)
    have hysv1 : nth? μv1 ys = some (.array dcs) := by rw [heq1 ys hTys]; exact hysc
    have hav1 : nth? μv1 a = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some xv, some (.lit (.long (Int64.ofNat i))), some (.loc ys)]) := by
      rw [heq1 a hTa]; exact hac
    -- up to the call of `apply`
    have hseg2 : ∃ μc c, Steps μv1
          (fmapAtG ap el ys (Int64.ofNat i) a (.app ap (.argCons ".f0" f
            (.argCons ".f1" w1 .recNil)))) μc
          (fmapAtG ap el ys (Int64.ofNat i) a (.app ap (.loc c))) ∧ Framed T μc ∧ ¬ T c ∧
        nth? μc ys = some (.array dcs) ∧
        nth? μc a = some (.record [".f0", ".f1", ".f2", ".f3"]
          [some f, some xv, some (.lit (.long (Int64.ofNat i))), some (.loc ys)]) := by
      refine ⟨?stB, ?cbB, ?runB, ?frB, ?ncB, ?g1B, ?g2B⟩
      case runB =>
        unfold fmapAtG
        stps
        exact .refl
      case g1B => sto
      case g2B => sto
      all_goals
        have h1 := hfrv1.push (o := .record [] []) CellsClean.nil
        have h2 := h1.push (o := .record [".f1"] [some w1]) (CellsClean.cons_some hw1c .nil)
        have h3 := Framed.append h2 (o := .record [".f0", ".f1"] [some f, some w1])
          (CellsClean.cons_some hfc (.cons_some hw1c .nil))
      case frB => exact h3.1
      case ncB => exact h3.2.1
    obtain ⟨μc2, c2, hseg2, hfrc2, hnc2, hysc2, hac2⟩ := hseg2
    obtain ⟨S2, hok2, ht2⟩ := hseg2.preserves hokv1 htv1
    have EC2 := (EvalCtx.let_ (fmapRestG ap el a)).comp
      (EvalCtx.asetV (k := .checked) (a := .loc ys) (i := .lit (.long (Int64.ofNat i))) .loc .lit)
    rcases foreign_call EC2 hfrc2 (t0 := .app ap (.loc c2)) ⟨Code.clean_any ap T, hnc2⟩ hok2 ht2
        (hseg2.past_stuck hrest1 hstuck) hstuck with ⟨q0, hq0, hff⟩ | ⟨μv, w, Sv, hw, _, hrest2,
          _, hfrv, heq2, hokv, htv⟩
    · exact .of_fault hq0 (hff ys hTys)
    have hysv : nth? μv ys = some (.array dcs) := by rw [heq2 ys hTys]; exact hysc2
    have hav : nth? μv a = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some xv, some (.lit (.long (Int64.ofNat i))), some (.loc ys)]) := by
      rw [heq2 a hTa]; exact hac2
    have hay : a ≠ ys := ne_of_obj hav hysv (fun e => by cases e)
    obtain ⟨μ1, w', hext, hwr⟩ := write_blank hokv htv hw hysv hi0 hblank
    have hseg3 : ∃ μ2 a2, Steps μv (fmapAtG ap el ys (Int64.ofNat i) a w) μ2
          (.app (fmapStepG ap el) (.loc a2)) ∧
        nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3"]
          [some f, some xv, some (.lit (.long (Int64.ofNat i + Int32.toInt64 1))),
            some (.loc ys)]) ∧
        nth? μ2 ys = some (.array (setNth dcs (Int64.ofNat i).toInt.toNat (some w'))) ∧
        Ext (setCell μ1 ys (Int64.ofNat i).toInt.toNat (some w')) μ2 ∧
        μv.length ≤ a2 ∧ a2 < μ2.length := by
      refine ⟨?store2, ?args2, ?run2, ?g1C, ?g2C, ?g4C, ?g5C, ?g6C⟩
      case run2 =>
        apply Steps.step hwr
        unfold fmapRestG
        stps
        call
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
    obtain ⟨μ2, a2, hseg3, ha2, hys2, hext2, hale, halt⟩ := hseg3
    obtain ⟨S3, hok3, ht3⟩ := hseg3.preserves hokv htv
    have hfr2 := Framed.mark_written hfrv hokv hTys hext hext2
    have hcl := (hokv.closed hav : CellsClean _ _)
    have hfcl : f.Clean (fun l => μv.length ≤ l) := hcl f List.mem_cons_self
    have hxcl : xv.Clean (fun l => μv.length ≤ l) :=
      hcl xv (List.mem_cons_of_mem _ List.mem_cons_self)
    rw [← int64_ofNat_succ] at ha2
    refine fmapStepG_stops hn k (i + 1) _ μ2 a2 S3 A f xv
      (setNth dcs (Int64.ofNat i).toInt.toNat (some w')) ha2 hys2
      (by rw [length_setNth]; exact hdl) (by omega) ?_ hfr2 (.inl hTys) (.inr ⟨hale, halt⟩)
      (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl))
      (Term.Clean.or xv hxc (Term.Clean.mono (fun _ h => h.1) xv hxcl)) hfv hxv
      hok3 ht3 μ' e' (hseg3.past_stuck hrest2 hstuck) hstuck
    rw [hin]; exact hfill.set (by omega) w'

/-- `fmap` at arrays, with `ap` for `apply` and `el` for `element`. -/
def fmapG (ap el : Term) : Term :=
  .fixfn (.app (fmapStepG ap el)
    (.argCons ".f0" (.proj (.var 0) ".f0")
      (.argCons ".f1" (.proj (.var 0) ".f1")
        (.argCons ".f2" (.lit (.long 0))
          (.argCons ".f3" (.anew (.alen (.proj (.var 0) ".f1")))
            .recNil)))))

theorem fmapG_call {ap el : Term} [Code ap] [Code el] {μ : Store} {a : Nat} :
    Step μ (.app (fmapG ap el) (.loc a)) μ
  (.app (fmapStepG ap el)
    (.argCons ".f0" (.proj (.loc a) ".f0")
      (.argCons ".f1" (.proj (.loc a) ".f1")
        (.argCons ".f2" (.lit (.long 0))
          (.argCons ".f3" (.anew (.alen (.proj (.loc a) ".f1")))
            .recNil))))) := by
  have h : Step μ (.app (fmapG ap el) (.loc a)) μ _ := Step.betaFix (b := _) .loc
  simp only [unfolds] at h
  exact h

/--
`fmap(f, xs)` for `xs` an array, with `apply` and `element` whatever code the
instances in use have. Every run of it that has stopped is at the new array
with every cell written, or is about to fail in `apply`, `element` or `f`,
none of which could reach the new array.
-/
theorem fmapG_stops {ap el : Term} [Code ap] [Code el] {f : Term} {μ : Store} {a xs : Nat}
    {scs : Cells} {S : Ctx} {A : Ty} (hfv : Value f)
    (ha : nth? μ a = some (.record [".f0", ".f1"] [some f, some (.loc xs)]))
    (hxs : nth? μ xs = some (.array scs)) (hlt : scs.length < 2 ^ 63)
    (hok : StoreOk S μ) (ht : HasType S [] (.app (fmapG ap el) (.loc a)) A) :
    ∀ (μ' : Store) (e' : Term), Steps μ (.app (fmapG ap el) (.loc a)) μ' e' → Stuck μ' e' →
      FillsOrForeign μ.length μ' e' := by
  intro μ' e' h' hstuck
  obtain ⟨hL0, hLn⟩ := int64_ofNat_toInt hlt
  have hxlt := nth?_lt _ _ _ hxs
  have halt := nth?_lt _ _ _ ha
  have hseg : ∃ μ2 a2, Steps μ (.app (fmapG ap el) (.loc a)) μ2
        (.app (fmapStepG ap el) (.loc a2)) ∧
      nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some (.loc xs), some (.lit (.long (Int64.ofNat 0))), some (.loc μ.length)]) ∧
      nth? μ2 μ.length = some (.array (List.replicate (Int64.ofNat scs.length).toInt.toNat none)) ∧
      (∀ l, l < μ.length → nth? μ2 l = nth? μ l) ∧ μ.length < a2 ∧ a2 < μ2.length := by
    refine ⟨?store, ?args, ?run, ?g1, ?g2, ?g4, ?g5, ?g6⟩
    case run =>
      apply Steps.step fmapG_call
      stps
      exact .refl
    case g1 => sto
    case g2 => sto
    case g4 => exact fun l hl => Ext.nth_eq (by grows) hl
    case g5 => simp only [List.length_append, List.length_cons, List.length_nil]; omega
    case g6 => simp only [List.length_append, List.length_cons, List.length_nil]; omega
  obtain ⟨μ2, a2, hseg, ha2, hys2, hsame, hlo, hhi⟩ := hseg
  obtain ⟨S2, hok2, ht2⟩ := hseg.preserves hok ht
  have hfr := Framed.mark (μ2 := μ2) (Framed.none μ) hok (by omega) (fun l hl _ => hsame l hl)
  have hfcl : f.Clean (fun l => μ.length ≤ l) :=
    (hok.closed ha : CellsClean _ _) f List.mem_cons_self
  exact fmapStepG_stops (n := scs.length) hlt scs.length 0 _ μ2 a2 S2 A f (.loc xs)
    (List.replicate (Int64.ofNat scs.length).toInt.toNat none)
    ha2 hys2 (by rw [List.length_replicate, hLn]) (by omega)
    (FilledTo.new _) hfr (.inr ⟨Nat.le_refl _, by omega⟩) (.inr ⟨by omega, hhi⟩)
    (Term.Clean.mono (fun _ h => h.elim False.elim (fun h => h.1)) f hfcl)
    (fun h => h.elim id (fun h => Nat.not_le.mpr hxlt h.1)) hfv .loc
    hok2 ht2 μ' e' (hseg.past_stuck h' hstuck) hstuck

/-!
## `mapC`

    mapiC f i ys xs = if (i == length(ys)) then ys else
      do { ys[i] <- apply(f, xs[i]); return mapiC(f, i+1L, ys, xs) }
    mapC f xs = mapiC(f, 0L, newArray(length(xs)), xs)

`f` is a closure, and `apply` is what unpacks it and calls its function. The
proof takes the call of `apply` as it is: code that is given the closure and
`xs[i]`, and so cannot reach `ys`.
-/

def applyCFn : Term :=
  .fixfn (.unpack (.proj (.var 0) ".f0")
    (.app (.proj (.var 0) ".f0")
      (.argCons ".f0" (.proj (.var 0) ".f1")
        (.argCons ".f1" (.proj (.var 1) ".f1")
          .recNil))))

@[unfolds] theorem applyCFn_subst (σ : Nat → Term) : applyCFn.subst σ = applyCFn := rfl

@[unfolds] theorem applyCFn_rename (ξ : Nat → Nat) : applyCFn.rename ξ = applyCFn := rfl

theorem applyCFn_call {μ : Store} {a : Nat} : Step μ (.app applyCFn (.loc a)) μ
  (.unpack (.proj (.loc a) ".f0")
    (.app (.proj (.var 0) ".f0")
      (.argCons ".f0" (.proj (.var 0) ".f1")
        (.argCons ".f1" (.proj (.loc a) ".f1")
          .recNil)))) :=
  Step.betaFix .loc

def mapiCFn : Term :=
  .fixfn (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f1") (.alen (.proj (.var 0) ".f2")))
    (.proj (.var 0) ".f2")
    (.let_ (.aset .checked (.proj (.var 0) ".f2") (.proj (.var 0) ".f1") (.app applyCFn
          (.argCons ".f0" (.proj (.var 0) ".f0")
            (.argCons ".f1" (.aidx .checked (.proj (.var 0) ".f3") (.proj (.var 0) ".f1"))
              .recNil))))
      (.app (.var 2)
        (.argCons ".f0" (.proj (.var 1) ".f0")
          (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.var 1) ".f1") (.lit (.long 1)))
            (.argCons ".f2" (.proj (.var 1) ".f2")
              (.argCons ".f3" (.proj (.var 1) ".f3")
                .recNil)))))))

@[unfolds] theorem mapiCFn_subst (σ : Nat → Term) : mapiCFn.subst σ = mapiCFn := rfl

@[unfolds] theorem mapiCFn_rename (ξ : Nat → Nat) : mapiCFn.rename ξ = mapiCFn := rfl

theorem mapiCFn_call {μ : Store} {a : Nat} : Step μ (.app mapiCFn (.loc a)) μ
  (.ite (.op2 (.cmp .eq .long) (.proj (.loc a) ".f1") (.alen (.proj (.loc a) ".f2")))
    (.proj (.loc a) ".f2")
    (.let_ (.aset .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f1") (.app applyCFn
          (.argCons ".f0" (.proj (.loc a) ".f0")
            (.argCons ".f1" (.aidx .checked (.proj (.loc a) ".f3") (.proj (.loc a) ".f1"))
              .recNil))))
      (.app mapiCFn
        (.argCons ".f0" (.proj (.loc a) ".f0")
          (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.loc a) ".f1") (.lit (.long 1)))
            (.argCons ".f2" (.proj (.loc a) ".f2")
              (.argCons ".f3" (.proj (.loc a) ".f3")
                .recNil))))))) :=
  Step.betaFix .loc

def mapCFn : Term :=
  .fixfn (.app mapiCFn
    (.argCons ".f0" (.proj (.var 0) ".f0")
      (.argCons ".f1" (.lit (.long 0))
        (.argCons ".f2" (.anew (.alen (.proj (.var 0) ".f1")))
          (.argCons ".f3" (.proj (.var 0) ".f1")
            .recNil)))))

@[unfolds] theorem mapCFn_subst (σ : Nat → Term) : mapCFn.subst σ = mapCFn := rfl

@[unfolds] theorem mapCFn_rename (ξ : Nat → Nat) : mapCFn.rename ξ = mapCFn := rfl

theorem mapCFn_call {μ : Store} {a : Nat} : Step μ (.app mapCFn (.loc a)) μ
  (.app mapiCFn
    (.argCons ".f0" (.proj (.loc a) ".f0")
      (.argCons ".f1" (.lit (.long 0))
        (.argCons ".f2" (.anew (.alen (.proj (.loc a) ".f1")))
          (.argCons ".f3" (.proj (.loc a) ".f1")
            .recNil))))) :=
  Step.betaFix .loc


instance : Code applyCFn := ⟨fun _ => rfl, fun _ => rfl, by simp [applyCFn, Term.Clean], .fixfn⟩

/-- What `mapiCFn` goes on to do once the write of this step is done. -/
def mapiCFnRest (a : Nat) : Term :=
  .app mapiCFn
    (.argCons ".f0" (.proj (.loc a) ".f0")
      (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.loc a) ".f1") (.lit (.long 1)))
        (.argCons ".f2" (.proj (.loc a) ".f2")
          (.argCons ".f3" (.proj (.loc a) ".f3")
            .recNil))))

/-- `mapiCFn` at the write of `t`. -/
def mapiCFnAt (ys : Nat) (i : Int64) (a : Nat) (t : Term) : Term :=
  .let_ (.aset .checked (.loc ys) (.lit (.long i)) t) (mapiCFnRest a)

set_option maxHeartbeats 4000000 in
/--
`mapiC(f, i, ys, xs)`, where `ys` is as long as `xs`, its cells below `i` are
written, nothing has been written to the rest, and neither `f` nor `xs` names
`ys` or the loop's own arguments. Every run of it that has stopped is at `ys`
with every cell written, or is about to fail in a call of `apply`.
-/
theorem mapiCFn_stops {xs ys n : Nat} (hn : n < 2 ^ 63) (hxy : xs ≠ ys) :
    ∀ (k i : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty) (f : Term)
      (scs dcs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some (.lit (.long (Int64.ofNat i))), some (.loc ys), some (.loc xs)]) →
      nth? μ xs = some (.array scs) → scs.length = n → Written scs → 
      nth? μ ys = some (.array dcs) → dcs.length = n → i + k = n → FilledTo i dcs →
      Framed T μ → T ys → T a → ¬ T xs → f.Clean T → Value f →
      StoreOk S μ → HasType S [] (.app mapiCFn (.loc a)) A → StoreNoCut μ →
      ∀ (μ' : Store) (e' : Term), Steps μ (.app mapiCFn (.loc a)) μ' e' → Stuck μ' e' →
        FillsOrForeign ys μ' e'
  | 0, i, T, μ, a, S, A, f, scs, dcs, ha, hxs, hsl, hsw, hys, hdl, hik, hfill, hfr, hTys, hTa,
      hTxs, hfc, hfv, hok, ht => by
    intro hcut μ' e' h' hstuck
    have hi : Int64.ofNat i = Int64.ofNat dcs.length := by
      have : i = n := by omega
      rw [hdl, this]
    have hseg : Steps μ (.app mapiCFn (.loc a)) μ (.loc ys) := by
      apply Steps.step mapiCFn_call
      stps
      exact .refl
    have hid : i = dcs.length := by omega
    subst hid
    cases hseg.past_stuck h' hstuck with
    | refl => exact .of_value hys hfill.written
    | step hs _ => exact (Value.loc.no_step hs).elim
  | k + 1, i, T, μ, a, S, A, f, scs, dcs, ha, hxs, hsl, hsw, hys, hdl, hik, hfill, hfr, hTys, hTa,
      hTxs, hfc, hfv, hok, ht => by
    intro hcut μ' e' h' hstuck
    have hi63 : i < 2 ^ 63 := by omega
    obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
    have hne : ¬ Int64.ofNat i = Int64.ofNat dcs.length := by
      intro h
      have := int64_ofNat_inj hi63 (by omega) h
      omega
    have hne' : ¬ Int64.ofNat i = Int64.ofNat n := hdl ▸ hne
    have hblank : nth? dcs i = some none := hfill.2 i (Nat.le_refl _) (by omega)
    obtain ⟨x, hcell⟩ := hsw i (by omega)
    rw [← hin] at hcell hblank
    obtain ⟨hxv, _, _⟩ := hok.arrCell hxs hcell
    have hxc : x.Clean T := (hfr.clean xs _ hTxs hxs : CellsClean T scs) x (nth?_mem _ _ _ hcell)
    have hlit : (Term.lit (.long (Int64.ofNat i))).Clean T := trivial
    have hxsc : (Term.loc xs).Clean T := hTxs
    have hay : a ≠ ys := ne_of_obj ha hys (fun e => by cases e)
    -- up to the call
    have hseg1 : ∃ μc c, Steps μ (.app mapiCFn (.loc a)) μc
          (mapiCFnAt ys (Int64.ofNat i) a (.app applyCFn (.loc c))) ∧ Framed T μc ∧ ¬ T c ∧
        nth? μc ys = some (.array dcs) ∧ nth? μc xs = some (.array scs) ∧
        nth? μc a = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some (.lit (.long (Int64.ofNat i))), some (.loc ys), some (.loc xs)]) := by
      refine ⟨?st, ?cb, ?run, ?fr, ?nc, ?g1, ?g2, ?g3⟩
      case run =>
        apply Steps.step mapiCFn_call
        stps
        exact .refl
      case g1 => sto
      case g2 => sto
      case g3 => sto
      all_goals
        have h0 := hfr
        have h1 := h0.push (o := .record [] []) (CellsClean.nil)
        have h2 := h1.push (o := .record [".f1"] [some x]) (CellsClean.cons_some hxc .nil)
        have hlast := Framed.append h2 (o := .record [".f0", ".f1"] [some f, some x]) (CellsClean.cons_some hfc (.cons_some hxc .nil))
      case fr => exact hlast.1
      case nc => exact hlast.2.1
    obtain ⟨μc, c, hseg1, hfrc, hnc, hysc, hxsc', hac⟩ := hseg1
    obtain ⟨S1, hok1, ht1⟩ := hseg1.preserves hok ht
    have EC := (EvalCtx.let_ (mapiCFnRest a)).comp
      (EvalCtx.asetV (k := .checked) (a := .loc ys) (i := .lit (.long (Int64.ofNat i))) .loc .lit)
    rcases foreign_call EC hfrc (t0 := .app applyCFn (.loc c)) ⟨Code.clean_any applyCFn T, hnc⟩ hok1 ht1
        (hseg1.past_stuck h' hstuck) hstuck with ⟨q0, hq0, hff⟩ | ⟨μv, w, Sv, hw, hcb, hrest,
          _, hfrv, heq, hokv, htv⟩
    · exact .of_fault hq0 (hff ys hTys)
    have hysv : nth? μv ys = some (.array dcs) := by rw [heq ys hTys]; exact hysc
    have hav : nth? μv a = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some (.lit (.long (Int64.ofNat i))), some (.loc ys), some (.loc xs)]) := by
      rw [heq a hTa]; exact hac
    have hcut1 := hseg1.noCut (by nocut) hcut
    have hcutv := hcb.noCut (by nocut) hcut1.2
    have hwn := hcutv.1
    obtain ⟨scs', hxsv, hle⟩ := hcb.arrays (by nocut) hcut1.2 xs scs hxsc'
    obtain ⟨μ1, w', hext, hwr⟩ := write_blank hokv htv hw hysv hi0 hblank
    have hseg3 : ∃ μ2 a2, Steps μv (mapiCFnAt ys (Int64.ofNat i) a w) μ2 (.app mapiCFn (.loc a2)) ∧
        nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some (.lit (.long (Int64.ofNat i + 1))), some (.loc ys), some (.loc xs)]) ∧
        nth? μ2 ys = some (.array (setNth dcs (Int64.ofNat i).toInt.toNat (some w'))) ∧
        nth? μ2 xs = some (.array scs') ∧
        Ext (setCell μ1 ys (Int64.ofNat i).toInt.toNat (some w')) μ2 ∧
        μv.length ≤ a2 ∧ a2 < μ2.length := by
      refine ⟨?store2, ?args2, ?run2, ?g1C, ?g2C, ?g3C, ?g4C, ?g5C, ?g6C⟩
      case run2 =>
        apply Steps.step hwr
        unfold mapiCFnRest
        stps
        exact .refl
      case g1C => sto
      case g2C => sto
      case g3C => sto
      case g4C => grows
      case g5C =>
        have := hext.length_le
        simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
        omega
      case g6C =>
        simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
        omega
    obtain ⟨μ2, a2, hseg3, ha2, hys2, hxs2, hext2, hale, halt⟩ := hseg3
    obtain ⟨S3, hok3, ht3⟩ := hseg3.preserves hokv htv
    have hfr2 := Framed.mark_written hfrv hokv hTys hext hext2
    have hfcl : f.Clean (fun l => μv.length ≤ l) :=
      (hokv.closed hav : CellsClean _ _) f List.mem_cons_self
    rw [← int64_ofNat_succ'] at ha2
    refine mapiCFn_stops hn hxy k (i + 1) _ μ2 a2 S3 A f scs'
      (setNth dcs (Int64.ofNat i).toInt.toNat (some w')) ha2 hxs2 (hle.1.trans hsl)
      (hle.written hsw) hys2 (by rw [length_setNth]; exact hdl) (by omega) ?_ hfr2 (.inl hTys)
      (.inr ⟨hale, halt⟩) ?_ (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl)) hfv
      hok3 ht3 (hseg3.noCut (by simp [Term.noCut, mapiCFnAt, hwn] <;> rfl) hcutv.2).2 μ' e' (hseg3.past_stuck hrest hstuck) hstuck
    · rw [hin]; exact hfill.set (by omega) w'
    · exact fun h => h.elim hTxs (fun h => Nat.not_le.mpr (nth?_lt _ _ _ hxsv) h.1)

/--
`mapC(f, xs)`, where it is well typed, for `xs` an array with every cell
written. Every run of it that has stopped is at the new array with every cell
written, or is about to fail in a call of `apply`, which cannot reach the new
array.
-/
theorem mapCFn_stops {f : Term} {μ : Store} {a xs : Nat} {scs : Cells} {S : Ctx} {A : Ty}
    (hfv : Value f) (ha : nth? μ a = some (.record [".f0", ".f1"] [some f, some (.loc xs)]))
    (hxs : nth? μ xs = some (.array scs)) (hsw : Written scs) (hlt : scs.length < 2 ^ 63)
    (hok : StoreOk S μ) (ht : HasType S [] (.app mapCFn (.loc a)) A) (hcut : StoreNoCut μ) :
    ∀ (μ' : Store) (e' : Term), Steps μ (.app mapCFn (.loc a)) μ' e' → Stuck μ' e' →
      FillsOrForeign μ.length μ' e' := by
  intro μ' e' h' hstuck
  obtain ⟨hL0, hLn⟩ := int64_ofNat_toInt hlt
  have hxlt := nth?_lt _ _ _ hxs
  have halt := nth?_lt _ _ _ ha
  have hseg : ∃ μ2 a2, Steps μ (.app mapCFn (.loc a)) μ2 (.app mapiCFn (.loc a2)) ∧
      nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some (.lit (.long (Int64.ofNat 0))), some (.loc μ.length), some (.loc xs)]) ∧
      nth? μ2 μ.length = some (.array (List.replicate (Int64.ofNat scs.length).toInt.toNat none)) ∧
      nth? μ2 xs = some (.array scs) ∧
      (∀ l, l < μ.length → nth? μ2 l = nth? μ l) ∧ μ.length < a2 ∧ a2 < μ2.length := by
    refine ⟨?store, ?args, ?run, ?g1, ?g2, ?g3, ?g4, ?g5, ?g6⟩
    case run =>
      apply Steps.step mapCFn_call
      stps
      exact .refl
    case g1 => sto
    case g2 => sto
    case g3 => sto
    case g4 => exact fun l hl => Ext.nth_eq (by grows) hl
    case g5 => simp only [List.length_append, List.length_cons, List.length_nil]; omega
    case g6 => simp only [List.length_append, List.length_cons, List.length_nil]; omega
  obtain ⟨μ2, a2, hseg, ha2, hys2, hxs2, hsame, hlo, hhi⟩ := hseg
  obtain ⟨S2, hok2, ht2⟩ := hseg.preserves hok ht
  have hfr := Framed.mark (μ2 := μ2) (Framed.none μ) hok (by omega) (fun l hl _ => hsame l hl)
  have hfcl : f.Clean (fun l => μ.length ≤ l) :=
    (hok.closed ha : CellsClean _ _) f List.mem_cons_self
  exact mapiCFn_stops (n := scs.length) hlt (Nat.ne_of_lt hxlt) scs.length 0 _ μ2 a2 S2 A f scs
    (List.replicate (Int64.ofNat scs.length).toInt.toNat none)
    ha2 hxs2 rfl hsw hys2 (by rw [List.length_replicate, hLn]) (by omega)
    (FilledTo.new _) hfr (.inr ⟨Nat.le_refl _, by omega⟩) (.inr ⟨by omega, hhi⟩)
    (fun h => h.elim id (fun h => Nat.not_le.mpr hxlt h.1))
    (Term.Clean.mono (fun _ h => h.elim False.elim (fun h => h.1)) f hfcl) hfv
    hok2 ht2 (hseg.noCut (by nocut) hcut).2 μ' e' (hseg.past_stuck h' hstuck) hstuck

/-!
## `mapIdx`

    mapIdxStep f xs i ys = if (i == length(ys)) then ys else
      do { ys[i] <- f(xs, i); return mapIdxStep(f, xs, i+1, ys) }
    mapIdx f xs = mapIdxStep(f, xs, 0L, newArray(length(xs)))

`f` is given `xs` itself and may write to it. An array keeps its length, and
that is all this loop needs of `xs`.
-/

def mapIdxStepFn : Term :=
  .fixfn (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f2") (.alen (.proj (.var 0) ".f3")))
    (.proj (.var 0) ".f3")
    (.let_ (.aset .checked (.proj (.var 0) ".f3") (.proj (.var 0) ".f2") (.app (.proj (.var 0) ".f0")
          (.argCons ".f0" (.proj (.var 0) ".f1")
            (.argCons ".f1" (.proj (.var 0) ".f2")
              .recNil))))
      (.app (.var 2)
        (.argCons ".f0" (.proj (.var 1) ".f0")
          (.argCons ".f1" (.proj (.var 1) ".f1")
            (.argCons ".f2" (.app addLI
                (.argCons ".f0" (.proj (.var 1) ".f2")
                  (.argCons ".f1" (.lit (.int 1))
                    .recNil)))
              (.argCons ".f3" (.proj (.var 1) ".f3")
                .recNil)))))))

@[unfolds] theorem mapIdxStepFn_subst (σ : Nat → Term) : mapIdxStepFn.subst σ = mapIdxStepFn := rfl

@[unfolds] theorem mapIdxStepFn_rename (ξ : Nat → Nat) : mapIdxStepFn.rename ξ = mapIdxStepFn := rfl

theorem mapIdxStepFn_call {μ : Store} {a : Nat} : Step μ (.app mapIdxStepFn (.loc a)) μ
  (.ite (.op2 (.cmp .eq .long) (.proj (.loc a) ".f2") (.alen (.proj (.loc a) ".f3")))
    (.proj (.loc a) ".f3")
    (.let_ (.aset .checked (.proj (.loc a) ".f3") (.proj (.loc a) ".f2") (.app (.proj (.loc a) ".f0")
          (.argCons ".f0" (.proj (.loc a) ".f1")
            (.argCons ".f1" (.proj (.loc a) ".f2")
              .recNil))))
      (.app mapIdxStepFn
        (.argCons ".f0" (.proj (.loc a) ".f0")
          (.argCons ".f1" (.proj (.loc a) ".f1")
            (.argCons ".f2" (.app addLI
                (.argCons ".f0" (.proj (.loc a) ".f2")
                  (.argCons ".f1" (.lit (.int 1))
                    .recNil)))
              (.argCons ".f3" (.proj (.loc a) ".f3")
                .recNil))))))) :=
  Step.betaFix .loc

def mapIdxFn : Term :=
  .fixfn (.app mapIdxStepFn
    (.argCons ".f0" (.proj (.var 0) ".f0")
      (.argCons ".f1" (.proj (.var 0) ".f1")
        (.argCons ".f2" (.lit (.long 0))
          (.argCons ".f3" (.anew (.alen (.proj (.var 0) ".f1")))
            .recNil)))))

@[unfolds] theorem mapIdxFn_subst (σ : Nat → Term) : mapIdxFn.subst σ = mapIdxFn := rfl

@[unfolds] theorem mapIdxFn_rename (ξ : Nat → Nat) : mapIdxFn.rename ξ = mapIdxFn := rfl

theorem mapIdxFn_call {μ : Store} {a : Nat} : Step μ (.app mapIdxFn (.loc a)) μ
  (.app mapIdxStepFn
    (.argCons ".f0" (.proj (.loc a) ".f0")
      (.argCons ".f1" (.proj (.loc a) ".f1")
        (.argCons ".f2" (.lit (.long 0))
          (.argCons ".f3" (.anew (.alen (.proj (.loc a) ".f1")))
            .recNil))))) :=
  Step.betaFix .loc


/-- What `mapIdxStepFn` goes on to do once the write of this step is done. -/
def mapIdxStepFnRest (a : Nat) : Term :=
  .app mapIdxStepFn
    (.argCons ".f0" (.proj (.loc a) ".f0")
      (.argCons ".f1" (.proj (.loc a) ".f1")
        (.argCons ".f2" (.app addLI
            (.argCons ".f0" (.proj (.loc a) ".f2")
              (.argCons ".f1" (.lit (.int 1))
                .recNil)))
          (.argCons ".f3" (.proj (.loc a) ".f3")
            .recNil))))

/-- `mapIdxStepFn` at the write of `t`. -/
def mapIdxStepFnAt (ys : Nat) (i : Int64) (a : Nat) (t : Term) : Term :=
  .let_ (.aset .checked (.loc ys) (.lit (.long i)) t) (mapIdxStepFnRest a)

set_option maxHeartbeats 4000000 in
/--
`mapIdxStep(f, xs, i, ys)`, as `mapiCFn_stops`; `xs` can hold anything.
-/
theorem mapIdxStepFn_stops {xs ys n : Nat} (hn : n < 2 ^ 63) (hxy : xs ≠ ys) :
    ∀ (k i : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty) (f : Term)
      (scs dcs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some (.loc xs), some (.lit (.long (Int64.ofNat i))), some (.loc ys)]) →
      nth? μ xs = some (.array scs) → scs.length = n → 
      nth? μ ys = some (.array dcs) → dcs.length = n → i + k = n → FilledTo i dcs →
      Framed T μ → T ys → T a → ¬ T xs → f.Clean T → Value f →
      StoreOk S μ → HasType S [] (.app mapIdxStepFn (.loc a)) A → StoreNoCut μ →
      ∀ (μ' : Store) (e' : Term), Steps μ (.app mapIdxStepFn (.loc a)) μ' e' → Stuck μ' e' →
        FillsOrForeign ys μ' e'
  | 0, i, T, μ, a, S, A, f, scs, dcs, ha, hxs, hsl, hys, hdl, hik, hfill, hfr, hTys, hTa,
      hTxs, hfc, hfv, hok, ht => by
    intro hcut μ' e' h' hstuck
    have hi : Int64.ofNat i = Int64.ofNat dcs.length := by
      have : i = n := by omega
      rw [hdl, this]
    have hseg : Steps μ (.app mapIdxStepFn (.loc a)) μ (.loc ys) := by
      apply Steps.step mapIdxStepFn_call
      stps
      exact .refl
    have hid : i = dcs.length := by omega
    subst hid
    cases hseg.past_stuck h' hstuck with
    | refl => exact .of_value hys hfill.written
    | step hs _ => exact (Value.loc.no_step hs).elim
  | k + 1, i, T, μ, a, S, A, f, scs, dcs, ha, hxs, hsl, hys, hdl, hik, hfill, hfr, hTys, hTa,
      hTxs, hfc, hfv, hok, ht => by
    intro hcut μ' e' h' hstuck
    have hi63 : i < 2 ^ 63 := by omega
    obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
    have hne : ¬ Int64.ofNat i = Int64.ofNat dcs.length := by
      intro h
      have := int64_ofNat_inj hi63 (by omega) h
      omega
    have hne' : ¬ Int64.ofNat i = Int64.ofNat n := hdl ▸ hne
    have hblank : nth? dcs i = some none := hfill.2 i (Nat.le_refl _) (by omega)
    rw [← hin] at hblank
    have hlit : (Term.lit (.long (Int64.ofNat i))).Clean T := trivial
    have hxsc : (Term.loc xs).Clean T := hTxs
    have hay : a ≠ ys := ne_of_obj ha hys (fun e => by cases e)
    -- up to the call
    have hseg1 : ∃ μc c, Steps μ (.app mapIdxStepFn (.loc a)) μc
          (mapIdxStepFnAt ys (Int64.ofNat i) a (.app f (.loc c))) ∧ Framed T μc ∧ ¬ T c ∧
        nth? μc ys = some (.array dcs) ∧ nth? μc xs = some (.array scs) ∧
        nth? μc a = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some (.loc xs), some (.lit (.long (Int64.ofNat i))), some (.loc ys)]) := by
      refine ⟨?st, ?cb, ?run, ?fr, ?nc, ?g1, ?g2, ?g3⟩
      case run =>
        apply Steps.step mapIdxStepFn_call
        stps
        exact .refl
      case g1 => sto
      case g2 => sto
      case g3 => sto
      all_goals
        have h0 := hfr
        have h1 := h0.push (o := .record [] []) (CellsClean.nil)
        have h2 := h1.push (o := .record [".f1"] [some (.lit (.long (Int64.ofNat i)))]) (CellsClean.cons_some hlit .nil)
        have hlast := Framed.append h2 (o := .record [".f0", ".f1"] [some (.loc xs), some (.lit (.long (Int64.ofNat i)))]) (CellsClean.cons_some hxsc (.cons_some hlit .nil))
      case fr => exact hlast.1
      case nc => exact hlast.2.1
    obtain ⟨μc, c, hseg1, hfrc, hnc, hysc, hxsc', hac⟩ := hseg1
    obtain ⟨S1, hok1, ht1⟩ := hseg1.preserves hok ht
    have EC := (EvalCtx.let_ (mapIdxStepFnRest a)).comp
      (EvalCtx.asetV (k := .checked) (a := .loc ys) (i := .lit (.long (Int64.ofNat i))) .loc .lit)
    rcases foreign_call EC hfrc (t0 := .app f (.loc c)) ⟨hfc, hnc⟩ hok1 ht1
        (hseg1.past_stuck h' hstuck) hstuck with ⟨q0, hq0, hff⟩ | ⟨μv, w, Sv, hw, hcb, hrest,
          _, hfrv, heq, hokv, htv⟩
    · exact .of_fault hq0 (hff ys hTys)
    have hysv : nth? μv ys = some (.array dcs) := by rw [heq ys hTys]; exact hysc
    have hav : nth? μv a = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some (.loc xs), some (.lit (.long (Int64.ofNat i))), some (.loc ys)]) := by
      rw [heq a hTa]; exact hac
    have hfn : f.noCut = true := hcut.recCell ha (k := 0) rfl
    have hcut1 := hseg1.noCut (by nocut) hcut
    have hcutv := hcb.noCut (by simp [Term.noCut, hfn]) hcut1.2
    have hwn := hcutv.1
    obtain ⟨scs', hxsv, hle⟩ := hcb.arrays (by simp [Term.noCut, hfn]) hcut1.2 xs scs hxsc'
    obtain ⟨μ1, w', hext, hwr⟩ := write_blank hokv htv hw hysv hi0 hblank
    have hseg3 : ∃ μ2 a2, Steps μv (mapIdxStepFnAt ys (Int64.ofNat i) a w) μ2 (.app mapIdxStepFn (.loc a2)) ∧
        nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some (.loc xs), some (.lit (.long (Int64.ofNat i + Int32.toInt64 1))), some (.loc ys)]) ∧
        nth? μ2 ys = some (.array (setNth dcs (Int64.ofNat i).toInt.toNat (some w'))) ∧
        nth? μ2 xs = some (.array scs') ∧
        Ext (setCell μ1 ys (Int64.ofNat i).toInt.toNat (some w')) μ2 ∧
        μv.length ≤ a2 ∧ a2 < μ2.length := by
      refine ⟨?store2, ?args2, ?run2, ?g1C, ?g2C, ?g3C, ?g4C, ?g5C, ?g6C⟩
      case run2 =>
        apply Steps.step hwr
        unfold mapIdxStepFnRest
        stps
        call
        stps
        exact .refl
      case g1C => sto
      case g2C => sto
      case g3C => sto
      case g4C => grows
      case g5C =>
        have := hext.length_le
        simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
        omega
      case g6C =>
        simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
        omega
    obtain ⟨μ2, a2, hseg3, ha2, hys2, hxs2, hext2, hale, halt⟩ := hseg3
    obtain ⟨S3, hok3, ht3⟩ := hseg3.preserves hokv htv
    have hfr2 := Framed.mark_written hfrv hokv hTys hext hext2
    have hfcl : f.Clean (fun l => μv.length ≤ l) :=
      (hokv.closed hav : CellsClean _ _) f List.mem_cons_self
    rw [← int64_ofNat_succ] at ha2
    refine mapIdxStepFn_stops hn hxy k (i + 1) _ μ2 a2 S3 A f scs'
      (setNth dcs (Int64.ofNat i).toInt.toNat (some w')) ha2 hxs2 (hle.1.trans hsl)
      hys2 (by rw [length_setNth]; exact hdl) (by omega) ?_ hfr2 (.inl hTys)
      (.inr ⟨hale, halt⟩) ?_ (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl)) hfv
      hok3 ht3 (hseg3.noCut (by simp [Term.noCut, mapIdxStepFnAt, hwn] <;> rfl) hcutv.2).2 μ' e' (hseg3.past_stuck hrest hstuck) hstuck
    · rw [hin]; exact hfill.set (by omega) w'
    · exact fun h => h.elim hTxs (fun h => Nat.not_le.mpr (nth?_lt _ _ _ hxsv) h.1)

/--
`mapIdx(f, xs)`, where it is well typed, for `xs` an array. Every run of it
that has stopped is at the new array with every cell written, or is about to
fail in a call of `f`, which cannot reach the new array.
-/
theorem mapIdxFn_stops {f : Term} {μ : Store} {a xs : Nat} {scs : Cells} {S : Ctx} {A : Ty}
    (hfv : Value f) (ha : nth? μ a = some (.record [".f0", ".f1"] [some f, some (.loc xs)]))
    (hxs : nth? μ xs = some (.array scs)) (hlt : scs.length < 2 ^ 63)
    (hok : StoreOk S μ) (ht : HasType S [] (.app mapIdxFn (.loc a)) A) (hcut : StoreNoCut μ) :
    ∀ (μ' : Store) (e' : Term), Steps μ (.app mapIdxFn (.loc a)) μ' e' → Stuck μ' e' →
      FillsOrForeign μ.length μ' e' := by
  intro μ' e' h' hstuck
  obtain ⟨hL0, hLn⟩ := int64_ofNat_toInt hlt
  have hxlt := nth?_lt _ _ _ hxs
  have halt := nth?_lt _ _ _ ha
  have hseg : ∃ μ2 a2, Steps μ (.app mapIdxFn (.loc a)) μ2 (.app mapIdxStepFn (.loc a2)) ∧
      nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some (.loc xs), some (.lit (.long (Int64.ofNat 0))), some (.loc μ.length)]) ∧
      nth? μ2 μ.length = some (.array (List.replicate (Int64.ofNat scs.length).toInt.toNat none)) ∧
      nth? μ2 xs = some (.array scs) ∧
      (∀ l, l < μ.length → nth? μ2 l = nth? μ l) ∧ μ.length < a2 ∧ a2 < μ2.length := by
    refine ⟨?store, ?args, ?run, ?g1, ?g2, ?g3, ?g4, ?g5, ?g6⟩
    case run =>
      apply Steps.step mapIdxFn_call
      stps
      exact .refl
    case g1 => sto
    case g2 => sto
    case g3 => sto
    case g4 => exact fun l hl => Ext.nth_eq (by grows) hl
    case g5 => simp only [List.length_append, List.length_cons, List.length_nil]; omega
    case g6 => simp only [List.length_append, List.length_cons, List.length_nil]; omega
  obtain ⟨μ2, a2, hseg, ha2, hys2, hxs2, hsame, hlo, hhi⟩ := hseg
  obtain ⟨S2, hok2, ht2⟩ := hseg.preserves hok ht
  have hfr := Framed.mark (μ2 := μ2) (Framed.none μ) hok (by omega) (fun l hl _ => hsame l hl)
  have hfcl : f.Clean (fun l => μ.length ≤ l) :=
    (hok.closed ha : CellsClean _ _) f List.mem_cons_self
  exact mapIdxStepFn_stops (n := scs.length) hlt (Nat.ne_of_lt hxlt) scs.length 0 _ μ2 a2 S2 A f scs
    (List.replicate (Int64.ofNat scs.length).toInt.toNat none)
    ha2 hxs2 rfl hys2 (by rw [List.length_replicate, hLn]) (by omega)
    (FilledTo.new _) hfr (.inr ⟨Nat.le_refl _, by omega⟩) (.inr ⟨by omega, hhi⟩)
    (fun h => h.elim id (fun h => Nat.not_le.mpr hxlt h.1))
    (Term.Clean.mono (fun _ h => h.elim False.elim (fun h => h.1)) f hfcl) hfv
    hok2 ht2 (hseg.noCut (by nocut) hcut).2 μ' e' (hseg.past_stuck h' hstuck) hstuck



/-!
## `scanl`

    scanlStep f s xs i rs = let _ = (rs[i] <- s) in
      if (i+1L == length(rs)) then rs else scanlStep(f, f(s, xs[i]), xs, i+1L, rs)
    scanl f s xs = scanlStep(f, s, xs, 0L, newArray(length(xs)+1L))

Each step writes first and then calls `f` among the arguments of the next
step. What is written to `rs[i]` is a copy of `s`, and `f` is given `s`, not
the copy: so the copy is marked along with `rs`.
-/

def scanlStepFn : Term :=
  .fixfn (.let_ (.aset .checked (.proj (.var 0) ".f4") (.proj (.var 0) ".f3") (.proj (.var 0) ".f1"))
    (.ite (.op2 (.cmp .eq .long) (.op2 (.arith .add .long) (.proj (.var 1) ".f3") (.lit (.long 1)))
        (.alen (.proj (.var 1) ".f4")))
      (.proj (.var 1) ".f4")
      (.app (.var 2)
        (.argCons ".f0" (.proj (.var 1) ".f0")
          (.argCons ".f1" (.app (.proj (.var 1) ".f0")
              (.argCons ".f0" (.proj (.var 1) ".f1")
                (.argCons ".f1" (.aidx .checked (.proj (.var 1) ".f2") (.proj (.var 1) ".f3"))
                  .recNil)))
            (.argCons ".f2" (.proj (.var 1) ".f2")
              (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.var 1) ".f3") (.lit (.long 1)))
                (.argCons ".f4" (.proj (.var 1) ".f4")
                  .recNil))))))))

@[unfolds] theorem scanlStepFn_subst (σ : Nat → Term) : scanlStepFn.subst σ = scanlStepFn := rfl

@[unfolds] theorem scanlStepFn_rename (ξ : Nat → Nat) : scanlStepFn.rename ξ = scanlStepFn := rfl

theorem scanlStepFn_call {μ : Store} {a : Nat} : Step μ (.app scanlStepFn (.loc a)) μ
  (.let_ (.aset .checked (.proj (.loc a) ".f4") (.proj (.loc a) ".f3") (.proj (.loc a) ".f1"))
    (.ite (.op2 (.cmp .eq .long) (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1)))
        (.alen (.proj (.loc a) ".f4")))
      (.proj (.loc a) ".f4")
      (.app scanlStepFn
        (.argCons ".f0" (.proj (.loc a) ".f0")
          (.argCons ".f1" (.app (.proj (.loc a) ".f0")
              (.argCons ".f0" (.proj (.loc a) ".f1")
                (.argCons ".f1" (.aidx .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f3"))
                  .recNil)))
            (.argCons ".f2" (.proj (.loc a) ".f2")
              (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1)))
                (.argCons ".f4" (.proj (.loc a) ".f4")
                  .recNil)))))))) :=
  Step.betaFix .loc

def scanlFn : Term :=
  .fixfn (.app scanlStepFn
    (.argCons ".f0" (.proj (.var 0) ".f0")
      (.argCons ".f1" (.proj (.var 0) ".f1")
        (.argCons ".f2" (.proj (.var 0) ".f2")
          (.argCons ".f3" (.lit (.long 0))
            (.argCons ".f4" (.anew (.op2 (.arith .add .long) (.alen (.proj (.var 0) ".f2")) (.lit (.long 1))))
              .recNil))))))

@[unfolds] theorem scanlFn_subst (σ : Nat → Term) : scanlFn.subst σ = scanlFn := rfl

@[unfolds] theorem scanlFn_rename (ξ : Nat → Nat) : scanlFn.rename ξ = scanlFn := rfl

theorem scanlFn_call {μ : Store} {a : Nat} : Step μ (.app scanlFn (.loc a)) μ
  (.app scanlStepFn
    (.argCons ".f0" (.proj (.loc a) ".f0")
      (.argCons ".f1" (.proj (.loc a) ".f1")
        (.argCons ".f2" (.proj (.loc a) ".f2")
          (.argCons ".f3" (.lit (.long 0))
            (.argCons ".f4" (.anew (.op2 (.arith .add .long) (.alen (.proj (.loc a) ".f2")) (.lit (.long 1))))
              .recNil)))))) :=
  Step.betaFix .loc


/-- `scanlStep` after its write: the test and the next step. -/
def scanlBody (a : Nat) : Term :=
  .ite (.op2 (.cmp .eq .long) (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1)))
      (.alen (.proj (.loc a) ".f4")))
    (.proj (.loc a) ".f4")
    (.app scanlStepFn
      (.argCons ".f0" (.proj (.loc a) ".f0")
        (.argCons ".f1" (.app (.proj (.loc a) ".f0")
            (.argCons ".f0" (.proj (.loc a) ".f1")
              (.argCons ".f1" (.aidx .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f3"))
                .recNil)))
          (.argCons ".f2" (.proj (.loc a) ".f2")
            (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1)))
              (.argCons ".f4" (.proj (.loc a) ".f4")
                .recNil))))))

/-- The arguments of the next step that are evaluated after the call of `f`. -/
def scanlTail (a : Nat) : Term :=
  .argCons ".f2" (.proj (.loc a) ".f2")
    (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1)))
      (.argCons ".f4" (.proj (.loc a) ".f4")
        .recNil))

/-- The next step, at the call of `f`. -/
def scanlNext (a : Nat) (f t : Term) : Term :=
  .app scanlStepFn (.argCons ".f0" f (.argCons ".f1" t (scanlTail a)))

set_option maxHeartbeats 4000000 in
/--
`scanlStep(f, s, xs, i, ys)`, where `ys` has one cell more than `xs`, its cells
below `i` are written, nothing has been written to the rest, and none of `f`,
`s` and `xs` names `ys` or the loop's own arguments. Every run of it that has
stopped is at `ys` with every cell written, or is about to fail in a call of `f`.
-/
theorem scanlStepFn_stops {xs ys n : Nat} (hn : n + 1 < 2 ^ 63) (hxy : xs ≠ ys)
    (k i : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty) (f s : Term)
    (scs dcs : Cells)
    (ha : nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
      [some f, some s, some (.loc xs), some (.lit (.long (Int64.ofNat i))), some (.loc ys)]))
    (hxs : nth? μ xs = some (.array scs)) (hsl : scs.length = n) (hsw : Written scs)
    (hys : nth? μ ys = some (.array dcs)) (hdl : dcs.length = n + 1) (hik : i + k = n)
    (hfill : FilledTo i dcs) (hfr : Framed T μ) (hTys : T ys) (hTa : T a) (hTxs : ¬ T xs)
    (hfc : f.Clean T) (hsc : s.Clean T) (hfv : Value f) (hsv : Value s)
    (hok : StoreOk S μ) (ht : HasType S [] (.app scanlStepFn (.loc a)) A) (hcut : StoreNoCut μ)
    (μ' : Store) (e' : Term) (h' : Steps μ (.app scanlStepFn (.loc a)) μ' e')
    (hstuck : Stuck μ' e') : FillsOrForeign ys μ' e' := by
  have hi63 : i < 2 ^ 63 := by omega
  obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
  have hblank : nth? dcs i = some none := hfill.2 i (Nat.le_refl _) (by omega)
  rw [← hin] at hblank
  have hay : a ≠ ys := ne_of_obj ha hys (fun e => by cases e)
  have hax : a ≠ xs := ne_of_obj ha hxs (fun e => by cases e)
  -- the write of `s`
  have hsegA : Steps μ (.app scanlStepFn (.loc a)) μ
      (.let_ (.aset .checked (.loc ys) (.lit (.long (Int64.ofNat i))) s) (scanlBody a)) := by
    apply Steps.step scanlStepFn_call
    stps
    exact .refl
  obtain ⟨SA, hokA, htA⟩ := hsegA.preserves hok ht
  obtain ⟨μ1, s', hext, hwr⟩ := write_blank hokA htA hsv hys hi0 hblank
  have hfr1 := Framed.mark_written (c := some s') (k := (Int64.ofNat i).toInt.toNat) hfr hokA hTys
    hext Ext.refl
  have hfillw : FilledTo (i + 1) (setNth dcs (Int64.ofNat i).toInt.toNat (some s')) := by
    rw [hin]; exact hfill.set (by omega) s'
  by_cases hk : k = 0
  · -- the last cell
    have hi : Int64.ofNat i + 1 = Int64.ofNat
        (setNth dcs (Int64.ofNat i).toInt.toNat (some s')).length := by
      have : i = n := by omega
      rw [length_setNth, hdl, ← int64_ofNat_succ', this]
    have hseg : Steps μ (.app scanlStepFn (.loc a))
        (setCell μ1 ys (Int64.ofNat i).toInt.toNat (some s')) (.loc ys) := by
      refine hsegA.trans (.step hwr ?_)
      unfold scanlBody
      stps
      exact .refl
    cases hseg.past_stuck h' hstuck with
    | refl =>
      refine .of_value (cs := setNth dcs (Int64.ofNat i).toInt.toNat (some s')) (by sto) ?_
      apply FilledTo.written
      rw [length_setNth, hdl]
      have : i = n := by omega
      rw [← this]; exact hfillw
    | step hs _ => exact (Value.loc.no_step hs).elim
  obtain ⟨k', rfl⟩ : ∃ k', k = k' + 1 := ⟨k - 1, by omega⟩
  have hne : ¬ Int64.ofNat i + 1 = Int64.ofNat
      (setNth dcs (Int64.ofNat i).toInt.toNat (some s')).length := by
    intro h
    rw [length_setNth, ← int64_ofNat_succ'] at h
    have := int64_ofNat_inj (by omega) (by omega) h
    omega
  have hls : ∀ k c, (setNth dcs k c).length = n + 1 := fun k c => by rw [length_setNth, hdl]
  have hne1 : ¬ Int64.ofNat i + 1 = Int64.ofNat (n + 1) := by rw [← hdl, ← length_setNth]; exact hne
  have hne2 : ¬ Int64.ofNat i + 1 = Int64.ofNat n + 1 := by rw [← int64_ofNat_succ' n]; exact hne1
  have hne3 : ¬ Int64.ofNat i = Int64.ofNat n := fun h => hne2 (by rw [h])
  obtain ⟨x, hcell⟩ := hsw i (by omega)
  rw [← hin] at hcell
  obtain ⟨hxv, _, _⟩ := hok.arrCell hxs hcell
  -- what the loop was given names nothing past the end of the store
  have hcla := (hokA.closed ha : CellsClean _ _)
  have mk : ∀ (t : Term), t.Clean T → t.Clean (fun l => μ.length ≤ l) →
      t.Clean (fun l => T l ∨ (μ.length ≤ l ∧
        l < (setCell μ1 ys (Int64.ofNat i).toInt.toNat (some s')).length)) :=
    fun t h1 h2 => Term.Clean.or t h1 (Term.Clean.mono (fun _ h => h.1) t h2)
  have hfc1 := mk f hfc (hcla f List.mem_cons_self)
  have hsc1 := mk s hsc (hcla s (List.mem_cons_of_mem _ List.mem_cons_self))
  have hxc1 := mk x ((hfr.clean xs _ hTxs hxs : CellsClean T scs) x (nth?_mem _ _ _ hcell))
    ((hokA.closed hxs : CellsClean _ _) x (nth?_mem _ _ _ hcell))
  -- up to the call of `f`
  have hseg1 : ∃ μc c, Steps (setCell μ1 ys (Int64.ofNat i).toInt.toNat (some s'))
        (.let_ (.lit .unit) (scanlBody a)) μc (scanlNext a f (.app f (.loc c))) ∧
      Framed (fun l => T l ∨ (μ.length ≤ l ∧
        l < (setCell μ1 ys (Int64.ofNat i).toInt.toNat (some s')).length)) μc ∧
      ¬ (T c ∨ (μ.length ≤ c ∧
        c < (setCell μ1 ys (Int64.ofNat i).toInt.toNat (some s')).length)) ∧
      nth? μc ys = some (.array (setNth dcs (Int64.ofNat i).toInt.toNat (some s'))) ∧
      nth? μc xs = some (.array scs) ∧
      nth? μc a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
        [some f, some s, some (.loc xs), some (.lit (.long (Int64.ofNat i))), some (.loc ys)]) := by
    refine ⟨?st, ?cb, ?run, ?fr, ?nc, ?g1, ?g2, ?g3⟩
    case run =>
      unfold scanlBody
      stps
      exact .refl
    case g1 => sto
    case g2 => sto
    case g3 => sto
    all_goals
      have h1 := hfr1.push (o := .record [] []) CellsClean.nil
      have h2 := h1.push (o := .record [".f1"] [some x]) (CellsClean.cons_some hxc1 .nil)
      have h3 := Framed.append h2 (o := .record [".f0", ".f1"] [some s, some x])
        (CellsClean.cons_some hsc1 (.cons_some hxc1 .nil))
    case fr => exact h3.1
    case nc => exact h3.2.1
  obtain ⟨μc, c, hseg1, hfrc, hnc, hysc, hxsc, hac⟩ := hseg1
  have hfull1 := hsegA.trans (.step hwr hseg1)
  obtain ⟨S1, hok1, ht1⟩ := hfull1.preserves hok ht
  have EC := (EvalCtx.appR (f := scanlStepFn) .fixfn).comp
    ((EvalCtx.argConsR ".f0" hfv).comp (EvalCtx.argConsL ".f1" (scanlTail a)))
  rcases foreign_call EC hfrc (t0 := .app f (.loc c)) ⟨hfc1, hnc⟩ hok1 ht1
      (hfull1.past_stuck h' hstuck) hstuck with ⟨q0, hq0, hff⟩ | ⟨μv, w, Sv, hw, hcb, hrest,
        hwc, hfrv, heq, hokv, htv⟩
  · exact .of_fault hq0 (hff ys (.inl hTys))
  have hysv : nth? μv ys = some (.array (setNth dcs (Int64.ofNat i).toInt.toNat (some s'))) := by
    rw [heq ys (.inl hTys)]; exact hysc
  have hav : nth? μv a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
      [some f, some s, some (.loc xs), some (.lit (.long (Int64.ofNat i))), some (.loc ys)]) := by
    rw [heq a (.inl hTa)]; exact hac
  have hfn : f.noCut = true := hcut.recCell ha (k := 0) rfl
  have hcut1 := hfull1.noCut (by nocut) hcut
  have hcutv := hcb.noCut (by simp [Term.noCut, hfn]) hcut1.2
  have hwn := hcutv.1
  obtain ⟨scs', hxsv, hle⟩ := hcb.arrays (by simp [Term.noCut, hfn]) hcut1.2 xs scs hxsc
  have hseg3 : ∃ μ2 a2, Steps μv (scanlNext a f w) μ2 (.app scanlStepFn (.loc a2)) ∧
      nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
        [some f, some w, some (.loc xs), some (.lit (.long (Int64.ofNat i + 1))),
          some (.loc ys)]) ∧
      nth? μ2 ys = some (.array (setNth dcs (Int64.ofNat i).toInt.toNat (some s'))) ∧
      nth? μ2 xs = some (.array scs') ∧ Ext μv μ2 ∧ μv.length ≤ a2 ∧ a2 < μ2.length := by
    refine ⟨?store2, ?args2, ?run2, ?g1C, ?g2C, ?g3C, ?g4C, ?g5C, ?g6C⟩
    case run2 =>
      unfold scanlNext scanlTail
      stps
      exact .refl
    case g1C => sto
    case g2C => sto
    case g3C => sto
    case g4C => grows
    case g5C => simp only [List.length_append, List.length_cons, List.length_nil]; omega
    case g6C => simp only [List.length_append, List.length_cons, List.length_nil]; omega
  obtain ⟨μ2, a2, hseg3, ha2, hys2, hxs2, hext2, hale, halt⟩ := hseg3
  obtain ⟨S3, hok3, ht3⟩ := hseg3.preserves hokv htv
  have hfr2 := Framed.mark hfrv hokv hext2.length_le (fun l hl _ => hext2.nth_eq hl)
  obtain ⟨B, hwB⟩ := EC.typed htv
  have hwcl : w.Clean (fun l => μv.length ≤ l) := by rw [hokv.1]; exact hwB.closed
  have hfcl : f.Clean (fun l => μv.length ≤ l) :=
    (hokv.closed hav : CellsClean _ _) f List.mem_cons_self
  rw [← int64_ofNat_succ'] at ha2
  exact scanlStepFn_stops hn hxy k' (i + 1) _ μ2 a2 S3 A f w scs'
    (setNth dcs (Int64.ofNat i).toInt.toNat (some s')) ha2 hxs2 (hle.1.trans hsl)
    (hle.written hsw) hys2 (by rw [length_setNth]; exact hdl) (by omega) hfillw hfr2
    (.inl (.inl hTys)) (.inr ⟨hale, halt⟩)
    (fun h => h.elim (fun h => h.elim hTxs (fun h => Nat.not_le.mpr (nth?_lt _ _ _ hxs) h.1))
      (fun h => Nat.not_le.mpr (nth?_lt _ _ _ hxsv) h.1))
    (Term.Clean.or f hfc1 (Term.Clean.mono (fun _ h => h.1) f hfcl))
    (Term.Clean.or w hwc (Term.Clean.mono (fun _ h => h.1) w hwcl)) hfv hw
    hok3 ht3 (hseg3.noCut (by simp [Term.noCut, scanlNext, hwn, hfn] <;> exact ⟨rfl, rfl⟩) hcutv.2).2 μ' e' (hseg3.past_stuck hrest hstuck) hstuck
termination_by k

/--
`scanl(f, s, xs)`, where it is well typed, for `xs` an array with every cell
written. Every run of it that has stopped is at the new array with every cell
written, or is about to fail in a call of `f`, which cannot reach the new array.
-/
theorem scanlFn_stops {f s : Term} {μ : Store} {a xs : Nat} {scs : Cells} {S : Ctx} {A : Ty}
    (hfv : Value f) (hsv : Value s)
    (ha : nth? μ a = some (.record [".f0", ".f1", ".f2"] [some f, some s, some (.loc xs)]))
    (hxs : nth? μ xs = some (.array scs)) (hsw : Written scs) (hlt : scs.length + 1 < 2 ^ 63)
    (hok : StoreOk S μ) (ht : HasType S [] (.app scanlFn (.loc a)) A) (hcut : StoreNoCut μ) :
    ∀ (μ' : Store) (e' : Term), Steps μ (.app scanlFn (.loc a)) μ' e' → Stuck μ' e' →
      FillsOrForeign μ.length μ' e' := by
  intro μ' e' h' hstuck
  obtain ⟨hL0, hLn⟩ := int64_ofNat_toInt hlt
  rw [int64_ofNat_succ'] at hL0 hLn
  have hxlt := nth?_lt _ _ _ hxs
  have halt := nth?_lt _ _ _ ha
  have hseg : ∃ μ2 a2, Steps μ (.app scanlFn (.loc a)) μ2 (.app scanlStepFn (.loc a2)) ∧
      nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
        [some f, some s, some (.loc xs), some (.lit (.long (Int64.ofNat 0))),
          some (.loc μ.length)]) ∧
      nth? μ2 μ.length = some (.array
        (List.replicate (Int64.ofNat scs.length + 1).toInt.toNat none)) ∧
      nth? μ2 xs = some (.array scs) ∧
      (∀ l, l < μ.length → nth? μ2 l = nth? μ l) ∧ μ.length < a2 ∧ a2 < μ2.length := by
    refine ⟨?store, ?args, ?run, ?g1, ?g2, ?g3, ?g4, ?g5, ?g6⟩
    case run =>
      apply Steps.step scanlFn_call
      stps
      exact .refl
    case g1 => sto
    case g2 => sto
    case g3 => sto
    case g4 => exact fun l hl => Ext.nth_eq (by grows) hl
    case g5 => simp only [List.length_append, List.length_cons, List.length_nil]; omega
    case g6 => simp only [List.length_append, List.length_cons, List.length_nil]; omega
  obtain ⟨μ2, a2, hseg, ha2, hys2, hxs2, hsame, hlo, hhi⟩ := hseg
  obtain ⟨S2, hok2, ht2⟩ := hseg.preserves hok ht
  have hfr := Framed.mark (μ2 := μ2) (Framed.none μ) hok (by omega) (fun l hl _ => hsame l hl)
  have hcl := (hok.closed ha : CellsClean _ _)
  have mk : ∀ (t : Term), t.Clean (fun l => μ.length ≤ l) →
      t.Clean (fun l => False ∨ (μ.length ≤ l ∧ l < μ2.length)) :=
    fun t h => Term.Clean.mono (fun _ h => h.elim False.elim (fun h => h.1)) t h
  exact scanlStepFn_stops (n := scs.length) hlt (Nat.ne_of_lt hxlt) scs.length 0 _ μ2 a2 S2 A f s
    scs (List.replicate (Int64.ofNat scs.length + 1).toInt.toNat none)
    ha2 hxs2 rfl hsw hys2 (by rw [List.length_replicate, hLn]) (by omega)
    (FilledTo.new _) hfr (.inr ⟨Nat.le_refl _, by omega⟩) (.inr ⟨by omega, hhi⟩)
    (fun h => h.elim id (fun h => Nat.not_le.mpr hxlt h.1))
    (mk f (hcl f List.mem_cons_self)) (mk s (hcl s (List.mem_cons_of_mem _ List.mem_cons_self)))
    hfv hsv hok2 ht2 (hseg.noCut (by nocut) hcut).2 μ' e' (hseg.past_stuck h' hstuck) hstuck

end HobbesCore
