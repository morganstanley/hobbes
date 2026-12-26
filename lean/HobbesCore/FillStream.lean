/-
A prefix of a stream: `takeS(n, s)`, a new array filled by a loop that asks
the stream for each element.

    takeSInto n s o i = if (n == 0) then o else
      do { p = openS(s); o[i] <- p.0; return takeSInto(n-1, p.1, o, i+1L) }
    takeS n s = takeSInto(n, s, newArray(convert(n)), 0L)

A stream is code that the loop is handed: opening it runs that code, and what
comes back is a pair that the code made. Neither can reach the new array, so
the three places where the loop depends on the stream (the call, and reading
each member of the pair) are taken with `foreign_call`.
-/
import HobbesCore.FillSlice

namespace HobbesCore

def openSFn : Term :=
  .fixfn (.app applyCFn
    (.argCons ".f0" (.unroll (.proj (.var 0) ".f0"))
      (.argCons ".f1" (.lit .unit)
        .recNil)))

@[unfolds] theorem openSFn_subst (σ : Nat → Term) : openSFn.subst σ = openSFn := rfl

@[unfolds] theorem openSFn_rename (ξ : Nat → Nat) : openSFn.rename ξ = openSFn := rfl

theorem openSFn_call {μ : Store} {a : Nat} : Step μ (.app openSFn (.loc a)) μ
  (.app applyCFn
    (.argCons ".f0" (.unroll (.proj (.loc a) ".f0"))
      (.argCons ".f1" (.lit .unit)
        .recNil))) :=
  Step.betaFix .loc

def takeSIntoFn : Term :=
  .fixfn (.ite (.op2 (.cmp .eq .int) (.proj (.var 0) ".f0") (.lit (.int 0)))
    (.proj (.var 0) ".f2")
    (.let_ (.app openSFn
        (.argCons ".f0" (.proj (.var 0) ".f1")
          .recNil))
      (.let_ (.aset .checked (.proj (.var 1) ".f2") (.proj (.var 1) ".f3") (.proj (.var 0) ".f0"))
        (.app (.var 3)
          (.argCons ".f0" (.op2 (.arith .sub .int) (.proj (.var 2) ".f0") (.lit (.int 1)))
            (.argCons ".f1" (.proj (.var 1) ".f1")
              (.argCons ".f2" (.proj (.var 2) ".f2")
                (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.var 2) ".f3") (.lit (.long 1)))
                  .recNil))))))))

@[unfolds] theorem takeSIntoFn_subst (σ : Nat → Term) : takeSIntoFn.subst σ = takeSIntoFn := rfl

@[unfolds] theorem takeSIntoFn_rename (ξ : Nat → Nat) : takeSIntoFn.rename ξ = takeSIntoFn := rfl

theorem takeSIntoFn_call {μ : Store} {a : Nat} : Step μ (.app takeSIntoFn (.loc a)) μ
  (.ite (.op2 (.cmp .eq .int) (.proj (.loc a) ".f0") (.lit (.int 0)))
    (.proj (.loc a) ".f2")
    (.let_ (.app openSFn
        (.argCons ".f0" (.proj (.loc a) ".f1")
          .recNil))
      (.let_ (.aset .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f3") (.proj (.var 0) ".f0"))
        (.app takeSIntoFn
          (.argCons ".f0" (.op2 (.arith .sub .int) (.proj (.loc a) ".f0") (.lit (.int 1)))
            (.argCons ".f1" (.proj (.var 1) ".f1")
              (.argCons ".f2" (.proj (.loc a) ".f2")
                (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1)))
                  .recNil)))))))) :=
  Step.betaFix .loc

def takeSFn : Term :=
  .fixfn (.app takeSIntoFn
    (.argCons ".f0" (.proj (.var 0) ".f0")
      (.argCons ".f1" (.proj (.var 0) ".f1")
        (.argCons ".f2" (.anew (.op1 (.conv .i2l) (.proj (.var 0) ".f0")))
          (.argCons ".f3" (.lit (.long 0))
            .recNil)))))

@[unfolds] theorem takeSFn_subst (σ : Nat → Term) : takeSFn.subst σ = takeSFn := rfl

@[unfolds] theorem takeSFn_rename (ξ : Nat → Nat) : takeSFn.rename ξ = takeSFn := rfl

theorem takeSFn_call {μ : Store} {a : Nat} : Step μ (.app takeSFn (.loc a)) μ
  (.app takeSIntoFn
    (.argCons ".f0" (.proj (.loc a) ".f0")
      (.argCons ".f1" (.proj (.loc a) ".f1")
        (.argCons ".f2" (.anew (.op1 (.conv .i2l) (.proj (.loc a) ".f0")))
          (.argCons ".f3" (.lit (.long 0))
            .recNil))))) :=
  Step.betaFix .loc

instance : Code openSFn :=
  ⟨fun _ => rfl, fun _ => rfl, by simp [openSFn, applyCFn, Term.Clean], .fixfn⟩

theorem int32_ofNat_succ_sub (k : Nat) : Int32.ofNat (k + 1) - 1 = Int32.ofNat k := by
  rw [Int32.ofNat_add]; exact Int32.add_sub_cancel _ _

theorem int32_eq_ofNat (n : Int32) (h : 0 ≤ n.toInt) : Int32.ofNat n.toInt.toNat = n := by
  apply Int32.toInt_inj.mp
  have := Int32.toInt_lt n
  rw [Int32.toInt_ofNat_of_lt (by omega)]
  omega

theorem int32_ofNat_toInt64 {k : Nat} (hk : k < 2 ^ 31) :
    (Int32.ofNat k).toInt64 = Int64.ofNat k := by
  apply Int64.toInt_inj.mp
  rw [Int32.toInt_toInt64, Int32.toInt_ofNat_of_lt hk, Int64.toInt_ofNat_of_lt (by omega)]

/-- The last two arguments of the loop's call of itself. -/
def tsTail (a : Nat) : Term :=
  .argCons ".f2" (.proj (.loc a) ".f2")
    (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1)))
      .recNil)

@[unfolds] theorem tsTail_subst (a : Nat) (σ : Nat → Term) : (tsTail a).subst σ = tsTail a := rfl

@[unfolds] theorem tsTail_rename (a : Nat) (ξ : Nat → Nat) : (tsTail a).rename ξ = tsTail a := rfl

/-- What the loop does with the pair  18:16:02 up 3 days, 20:12,  1 user,  load average: 1.06, 1.55, 2.15
USER     TTY      FROM             LOGIN@   IDLE   JCPU   PCPU  WHAT once an element of it is written. -/
def tsRest (a : Nat) (w : Term) : Term :=
  .app takeSIntoFn
    (.argCons ".f0" (.op2 (.arith .sub .int) (.proj (.loc a) ".f0") (.lit (.int 1)))
      (.argCons ".f1" (.proj w ".f1") (tsTail a)))

/-- What the loop does with the pair the stream answered. -/
def tsBody (a : Nat) : Term :=
  .let_ (.aset .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f3") (.proj (.var 0) ".f0"))
    (.app takeSIntoFn
      (.argCons ".f0" (.op2 (.arith .sub .int) (.proj (.loc a) ".f0") (.lit (.int 1)))
        (.argCons ".f1" (.proj (.var 1) ".f1") (tsTail a))))

set_option maxHeartbeats 8000000 in
/--
`takeSInto(k, s, ys, m)`, where `ys` has `m + k` cells, those below `m` are
written, nothing has been written to the rest, and the stream `s` does not
name `ys` or the loop's own arguments. Every run of it that has stopped is at
`ys` with every cell written, or is about to fail in the stream's code or in
reading what it answered.
-/
theorem takeSInto_stops {ys : Nat} (k m : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx)
    (A : Ty) (sv : Term) (dcs : Cells) (hk31 : k < 2 ^ 31) (hN : m + k < 2 ^ 63)
    (ha : nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3"]
          [some (.lit (.int (Int32.ofNat k))), some sv, some (.loc ys),
            some (.lit (.long (Int64.ofNat m)))]))
    (hys : nth? μ ys = some (.array dcs)) (hdl : dcs.length = m + k)
    (hfill : FilledTo m dcs) (hfr : Framed T μ) (hTy : T ys) (hTa : T a)
    (hsc : sv.Clean T) (hsv : Value sv)
    (hok : StoreOk S μ) (ht : HasType S [] (.app takeSIntoFn (.loc a)) A)
    (μ' : Store) (e' : Term) (h' : Steps μ (.app takeSIntoFn (.loc a)) μ' e')
    (hstuck : Stuck μ' e') : FillsOrForeign ys μ' e' := by
  have hm63 : m < 2 ^ 63 := by omega
  obtain ⟨hm0, hmn⟩ := int64_ofNat_toInt hm63
  by_cases hk : k = 0
  · subst hk
    have hz : Int32.ofNat 0 = 0 := rfl
    have hseg : Steps μ (.app takeSIntoFn (.loc a)) μ (.loc ys) := by
      apply Steps.step takeSIntoFn_call
      stps
      exact .refl
    have hid : m = dcs.length := by omega
    subst hid
    cases hseg.past_stuck h' hstuck with
    | refl => exact .of_value hys hfill.written
    | step hs _ => exact (Value.loc.no_step hs).elim
  obtain ⟨k', rfl⟩ : ∃ k', k = k' + 1 := ⟨k - 1, by omega⟩
  have hne : ¬ Int32.ofNat (k' + 1) = 0 := by
    intro h
    have h1 := congrArg Int32.toInt h
    rw [Int32.toInt_ofNat_of_lt hk31, Int32.toInt_zero] at h1
    omega
  have hne' : ¬ Int32.ofNat k' + 1 = 0 := by simpa using hne
  have hblank : nth? dcs m = some none := hfill.2 m (Nat.le_refl _) (by omega)
  rw [← hmn] at hblank
  -- up to the call that opens the stream
  have hseg1 : ∃ μc c, Steps μ (.app takeSIntoFn (.loc a)) μc
        (.let_ (.app openSFn (.loc c)) (tsBody a)) ∧ Framed T μc ∧ ¬ T c ∧
      (∀ l o, nth? μ l = some o → nth? μc l = some o) := by
    refine ⟨?st, ?cb, ?run, ?fr, ?nc, ?keep⟩
    case run =>
      apply Steps.step takeSIntoFn_call
      stps
      exact .refl
    case keep => intro l o h; sto
    all_goals
      have h1 := hfr.push (o := .record [] []) CellsClean.nil
      have h3 := Framed.append h1 (o := .record [".f0"] [some sv]) (CellsClean.cons_some hsc .nil)
    case fr => exact h3.1
    case nc => exact h3.2.1
  obtain ⟨μc, c, hseg1, hfrc, hnc, keep0⟩ := hseg1
  obtain ⟨S1, hok1, ht1⟩ := hseg1.preserves hok ht
  rcases foreign_call (EvalCtx.let_ (tsBody a)) hfrc (t0 := .app openSFn (.loc c))
      ⟨Code.clean_any openSFn T, hnc⟩ hok1 ht1 (hseg1.past_stuck h' hstuck) hstuck with
    ⟨q0, hq0, hff⟩ | ⟨μv, w, Sv, hw, _, hrest, hwc, hfrv, heq, hokv, htv⟩
  · exact .of_fault hq0 (hff ys hTy)
  have keep1 : ∀ l o, T l → nth? μ l = some o → nth? μv l = some o :=
    fun l o hT h => by rw [heq l hT]; exact keep0 l o h
  have hav := keep1 a _ hTa ha
  have hyv := keep1 ys _ hTy hys
  have hay : a ≠ ys := ne_of_obj hav hyv (fun e => by cases e)
  obtain ⟨B, hwB⟩ : ∃ B, HasType Sv [] w B := by
    cases htv with
    | let_ h _ => exact ⟨_, h⟩
  haveI := hwB.closedTm
  -- the pair is read for its first member
  have hseg2 : Steps μv (.let_ w (tsBody a)) μv
      (.let_ (.aset .checked (.loc ys) (.lit (.long (Int64.ofNat m))) (.proj w ".f0"))
        (tsRest a w)) := by
    unfold tsBody
    stps
    exact .refl
  obtain ⟨S2, hok2, ht2⟩ := hseg2.preserves hokv htv
  have hwp0 : (Term.proj w ".f0").Clean T := by simp only [Term.Clean]; exact hwc
  rcases foreign_call ((EvalCtx.let_ (tsRest a w)).comp
        (EvalCtx.asetV (k := .checked) (a := .loc ys) (i := .lit (.long (Int64.ofNat m)))
          .loc .lit))
      hfrv (t0 := .proj w ".f0") hwp0 hok2 ht2 (hseg2.past_stuck hrest hstuck) hstuck with
    ⟨q0, hq0, hff⟩ | ⟨μw, w0, Sw, hw0, _, hrest2, _, hfrw, heqw, hokw, htw⟩
  · exact .of_fault hq0 (hff ys hTy)
  have haw := (heqw a hTa).trans hav
  have hyw := (heqw ys hTy).trans hyv
  obtain ⟨μ1, w', hext, hwr⟩ := write_blank hokw htw hw0 hyw hm0 hblank
  have hwcw : (Term.proj w ".f1").Clean (fun l => μw.length ≤ l) := by
    rw [hokw.1]
    unfold tsRest at htw
    cases htw with
    | let_ _ h => cases h with
      | app _ h => cases h with
        | argCons _ h => cases h with
          | argCons h _ => exact h.closed
  -- the write, and on to where the pair is read for the rest of the stream
  have hseg3 : Steps μw
      (.let_ (.aset .checked (.loc ys) (.lit (.long (Int64.ofNat m))) w0) (tsRest a w))
      (setCell μ1 ys (Int64.ofNat m).toInt.toNat (some w'))
      (.app takeSIntoFn (.argCons ".f0" (.lit (.int (Int32.ofNat (k' + 1) - 1)))
        (.argCons ".f1" (.proj w ".f1") (tsTail a)))) := by
    apply Steps.step hwr
    unfold tsRest
    stps
    exact .refl
  obtain ⟨S3, hok3, ht3⟩ := hseg3.preserves hokw htw
  have hfr3 := Framed.mark_written (k := (Int64.ofNat m).toInt.toNat) (c := some w') hfrw hokw hTy
    hext .refl
  have hwp1 : (Term.proj w ".f1").Clean T := by simp only [Term.Clean]; exact hwc
  rcases foreign_call ((EvalCtx.appR (f := takeSIntoFn) .fixfn).comp
        ((EvalCtx.argConsR ".f0" (e := .lit (.int (Int32.ofNat (k' + 1) - 1))) .lit).comp
          (EvalCtx.argConsL ".f1" (tsTail a))))
      hfr3 (t0 := .proj w ".f1")
      (Term.Clean.or (.proj w ".f1") hwp1 (Term.Clean.mono (fun _ h => h.1) _ hwcw))
      hok3 ht3 (hseg3.past_stuck hrest2 hstuck) hstuck with
    ⟨q0, hq0, hff⟩ | ⟨μx, w1, Sx, hw1, _, hrest3, hw1c, hfrx, heqx, hokx, htx⟩
  · exact .of_fault hq0 (hff ys (.inl hTy))
  have hax : nth? μx a = some (.record [".f0", ".f1", ".f2", ".f3"]
          [some (.lit (.int (Int32.ofNat (k' + 1)))), some sv, some (.loc ys),
            some (.lit (.long (Int64.ofNat m)))]) := by
    rw [heqx a (.inl hTa)]; sto
  have hyx : nth? μx ys = some (.array (setNth dcs (Int64.ofNat m).toInt.toNat (some w'))) := by
    rw [heqx ys (.inl hTy)]; sto
  have hseg4 : ∃ μ4 a2, Steps μx (.app takeSIntoFn
        (.argCons ".f0" (.lit (.int (Int32.ofNat (k' + 1) - 1)))
          (.argCons ".f1" w1 (tsTail a)))) μ4 (.app takeSIntoFn (.loc a2)) ∧
      nth? μ4 a2 = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some (.lit (.int (Int32.ofNat (k' + 1) - 1))), some w1, some (.loc ys),
          some (.lit (.long (Int64.ofNat m + 1)))]) ∧
      Ext μx μ4 ∧ μx.length ≤ a2 ∧ a2 < μ4.length := by
    refine ⟨?store4, ?args4, ?run4, ?g1, ?g2, ?g3, ?g4⟩
    case run4 =>
      unfold tsTail
      stps
      exact .refl
    case g1 => sto
    case g2 => grows
    case g3 => (try simp only [List.length_append, List.length_cons, List.length_nil]); omega
    case g4 => (try simp only [List.length_append, List.length_cons, List.length_nil]); omega
  obtain ⟨μ4, a2, hseg4, ha2, hext4, hale, halt⟩ := hseg4
  obtain ⟨S4, hok4, ht4⟩ := hseg4.preserves hokx htx
  have hfr4 := Framed.mark (μ2 := μ4) hfrx hokx hext4.length_le (fun l hl _ => hext4.nth_eq hl)
  have hw1x : w1.Clean (fun l => μx.length ≤ l) := by
    rw [hokx.1]
    cases htx with
    | app _ h => cases h with
      | argCons _ h => cases h with
        | argCons h _ => exact h.closed
  rw [int32_ofNat_succ_sub, ← int64_ofNat_succ'] at ha2
  exact takeSInto_stops k' (m + 1) _ μ4 a2 S4 A w1
    (setNth dcs (Int64.ofNat m).toInt.toNat (some w')) (by omega) (by omega) ha2
    (hext4.nth hyx) (by rw [length_setNth]; omega)
    (by rw [hmn]; exact hfill.set (by omega) w') hfr4 (.inl (.inl hTy)) (.inr ⟨hale, halt⟩)
    (Term.Clean.or w1 hw1c (Term.Clean.mono (fun _ h => h.1) w1 hw1x)) hw1
    hok4 ht4 μ' e' (hseg4.past_stuck hrest3 hstuck) hstuck
termination_by k

set_option maxHeartbeats 4000000 in
/--
`takeS(n, s)`, where it has a type, for any `n` and any stream `s`. Every run
of it that has stopped is at a new array with every cell written, or is about
to fail in the stream's code or in reading what it answered, which cannot
reach that array; or, where `n` is negative, with the error of a new array of
a negative length.
-/
theorem takeSFn_stops {sv : Term} {μ : Store} {a : Nat} {n : Int32} {S : Ctx} {A : Ty}
    (hsv : Value sv)
    (ha : nth? μ a = some (.record [".f0", ".f1"] [some (.lit (.int n)), some sv]))
    (hok : StoreOk S μ) (ht : HasType S [] (.app takeSFn (.loc a)) A) :
    ∀ (μ' : Store) (e' : Term), Steps μ (.app takeSFn (.loc a)) μ' e' → Stuck μ' e' →
      (∀ q, Fault q μ' e' → q = .error ∨ ∃ r, ForeignFault r q) ∧
      (Value e' → ∃ r cs, e' = .loc r ∧ μ.length ≤ r ∧ nth? μ' r = some (.array cs) ∧
        Written cs) := by
  intro μ' e' h' hstuck
  by_cases hneg : n.toInt < 0
  · have hneg' : n.toInt64.toInt < 0 := by rw [Int32.toInt_toInt64]; exact hneg
    have hseg : Steps μ (.app takeSFn (.loc a)) μ
        (.app takeSIntoFn (.argCons ".f0" (.lit (.int n)) (.argCons ".f1" sv
          (.argCons ".f2" (.anew (.lit (.long n.toInt64)))
            (.argCons ".f3" (.lit (.long 0)) .recNil))))) := by
      apply Steps.step takeSFn_call
      stps
      exact .refl
    have hflt : Fault .error μ
        (.app takeSIntoFn (.argCons ".f0" (.lit (.int n)) (.argCons ".f1" sv
          (.argCons ".f2" (.anew (.lit (.long n.toInt64)))
            (.argCons ".f3" (.lit (.long 0)) .recNil))))) :=
      Fault.appR .fixfn (Fault.argConsR .lit (Fault.argConsR hsv
        (Fault.argConsL (Fault.newNegative hneg'))))
    cases hseg.past_stuck h' hstuck with
    | refl =>
      exact ⟨fun q hq => .inl (hflt.kind_unique hq).symm, fun hv => (hv.no_fault hflt).elim⟩
    | step hs _ => exact (hflt.no_step hs).elim
  obtain ⟨k, rfl, hk31⟩ : ∃ k, n = Int32.ofNat k ∧ k < 2 ^ 31 :=
    ⟨n.toInt.toNat, (int32_eq_ofNat n (by omega)).symm, by have := Int32.toInt_lt n; omega⟩
  have hconv := int32_ofNat_toInt64 hk31
  have hn0 : 0 ≤ (Int32.ofNat k).toInt64.toInt := by
    rw [Int32.toInt_toInt64, Int32.toInt_ofNat_of_lt hk31]; omega
  have hseg : ∃ μ2 a2 ys, Steps μ (.app takeSFn (.loc a)) μ2 (.app takeSIntoFn (.loc a2)) ∧
      nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some (.lit (.int (Int32.ofNat k))), some sv, some (.loc ys),
          some (.lit (.long (Int64.ofNat 0)))]) ∧
      nth? μ2 ys = some (.array (List.replicate (Int32.ofNat k).toInt64.toInt.toNat none)) ∧
      Ext μ μ2 ∧ μ.length ≤ ys ∧ ys < μ2.length ∧ μ.length ≤ a2 ∧ a2 < μ2.length := by
    refine ⟨?store, ?args, ?ys, ?run, ?g1, ?g2, ?g3, ?g4, ?g5, ?g6, ?g7⟩
    case run =>
      apply Steps.step takeSFn_call
      stps
      exact .refl
    case g1 => sto
    case g2 => sto
    case g3 => grows
    case g4 => (try simp only [List.length_append, List.length_cons, List.length_nil]); omega
    case g5 => (try simp only [List.length_append, List.length_cons, List.length_nil]); omega
    case g6 => (try simp only [List.length_append, List.length_cons, List.length_nil]); omega
    case g7 => (try simp only [List.length_append, List.length_cons, List.length_nil]); omega
  obtain ⟨μ2, a2, ys, hseg, ha2, hys2, hext, hylo, hyhi, halo, hahi⟩ := hseg
  obtain ⟨S2, hok2, ht2⟩ := hseg.preserves hok ht
  have hfr := Framed.mark (μ2 := μ2) (Framed.none μ) hok hext.length_le
    (fun l hl _ => hext.nth_eq hl)
  have hcl := (hok.closed ha : CellsClean _ _)
  have hfo := takeSInto_stops k 0 _ μ2 a2 S2 A sv
    (List.replicate (Int32.ofNat k).toInt64.toInt.toNat none) hk31 (by omega) ha2 hys2
    (by rw [List.length_replicate, hconv, (int64_ofNat_toInt (by omega)).2]; omega)
    (FilledTo.new _) hfr (.inr ⟨hylo, hyhi⟩) (.inr ⟨halo, hahi⟩)
    (Term.Clean.mono (fun _ h => h.elim False.elim (fun h => h.1)) sv (hcl sv (by simp)))
    hsv hok2 ht2 μ' e' (hseg.past_stuck h' hstuck) hstuck
  refine ⟨fun q hq => .inr ⟨ys, hfo.1 q hq⟩, fun hv => ?_⟩
  obtain ⟨rfl, cs, hr, hw⟩ := hfo.2 hv
  exact ⟨ys, cs, rfl, hylo, hr, hw⟩

end HobbesCore
