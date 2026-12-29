/-
`mapRange` of the boot scripts (`farray.hob`): `map` over the elements of an
array from one index up to another. As `map` (`FillCalls.lean`), it calls a
function it was handed for each element, so what is shown is the same: of
every run that has stopped, a failure is one of a call of the function in a
store where the function cannot reach the new array, and a value is the new
array with every cell written.

The script clamps both ends of the range to the array's length. It is shown
for a range `i .. e` with `0 ≤ i ≤ e`; the script is marked unsafe, and with
other ends it reads outside the array, which the checked read stops.
-/
import HobbesCore.FillBitvec

namespace HobbesCore

/-!
    amapRange f xs i e ys j = if (i == e) then ys else
      do { ys[j] <- f(xs[i]); return amapRange(f, xs, i+1L, e, ys, j+1L) }
    mapRange f i e xs =
      let ni = min(i, length(xs)); ne = min(e, length(xs))
      in amapRange(f, xs, ni, ne, newArray(ne - ni), 0L)
-/

def minLFn : Term :=
  .fixfn (.ite (.op2 (.cmp .lt .long) (.proj (.var 0) ".f0") (.proj (.var 0) ".f1"))
    (.proj (.var 0) ".f0")
    (.proj (.var 0) ".f1"))

@[unfolds] theorem minLFn_subst (σ : Nat → Term) : minLFn.subst σ = minLFn := rfl

@[unfolds] theorem minLFn_rename (ξ : Nat → Nat) : minLFn.rename ξ = minLFn := rfl

theorem minLFn_call {μ : Store} {a : Nat} : Step μ (.app minLFn (.loc a)) μ
  (.ite (.op2 (.cmp .lt .long) (.proj (.loc a) ".f0") (.proj (.loc a) ".f1"))
    (.proj (.loc a) ".f0")
    (.proj (.loc a) ".f1")) :=
  Step.betaFix .loc

def amapRangeFn : Term :=
  .fixfn (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f2") (.proj (.var 0) ".f3"))
    (.proj (.var 0) ".f4")
    (.let_ (.aset .checked (.proj (.var 0) ".f4") (.proj (.var 0) ".f5") (.app (.proj (.var 0) ".f0")
          (.argCons ".f0" (.aidx .checked (.proj (.var 0) ".f1") (.proj (.var 0) ".f2"))
            .recNil)))
      (.app (.var 2)
        (.argCons ".f0" (.proj (.var 1) ".f0")
          (.argCons ".f1" (.proj (.var 1) ".f1")
            (.argCons ".f2" (.op2 (.arith .add .long) (.proj (.var 1) ".f2") (.lit (.long 1)))
              (.argCons ".f3" (.proj (.var 1) ".f3")
                (.argCons ".f4" (.proj (.var 1) ".f4")
                  (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.var 1) ".f5") (.lit (.long 1)))
                    .recNil)))))))))

@[unfolds] theorem amapRangeFn_subst (σ : Nat → Term) : amapRangeFn.subst σ = amapRangeFn := rfl

@[unfolds] theorem amapRangeFn_rename (ξ : Nat → Nat) : amapRangeFn.rename ξ = amapRangeFn := rfl

theorem amapRangeFn_call {μ : Store} {a : Nat} : Step μ (.app amapRangeFn (.loc a)) μ
  (.ite (.op2 (.cmp .eq .long) (.proj (.loc a) ".f2") (.proj (.loc a) ".f3"))
    (.proj (.loc a) ".f4")
    (.let_ (.aset .checked (.proj (.loc a) ".f4") (.proj (.loc a) ".f5") (.app (.proj (.loc a) ".f0")
          (.argCons ".f0" (.aidx .checked (.proj (.loc a) ".f1") (.proj (.loc a) ".f2"))
            .recNil)))
      (.app amapRangeFn
        (.argCons ".f0" (.proj (.loc a) ".f0")
          (.argCons ".f1" (.proj (.loc a) ".f1")
            (.argCons ".f2" (.op2 (.arith .add .long) (.proj (.loc a) ".f2") (.lit (.long 1)))
              (.argCons ".f3" (.proj (.loc a) ".f3")
                (.argCons ".f4" (.proj (.loc a) ".f4")
                  (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.loc a) ".f5") (.lit (.long 1)))
                    .recNil))))))))) :=
  Step.betaFix .loc

def mapRangeFn : Term :=
  .fixfn (.let_ (.app minLFn
      (.argCons ".f0" (.proj (.var 0) ".f1")
        (.argCons ".f1" (.alen (.proj (.var 0) ".f3"))
          .recNil)))
    (.let_ (.app minLFn
        (.argCons ".f0" (.proj (.var 1) ".f2")
          (.argCons ".f1" (.alen (.proj (.var 1) ".f3"))
            .recNil)))
      (.app amapRangeFn
        (.argCons ".f0" (.proj (.var 2) ".f0")
          (.argCons ".f1" (.proj (.var 2) ".f3")
            (.argCons ".f2" (.var 1)
              (.argCons ".f3" (.var 0)
                (.argCons ".f4" (.anew (.op2 (.arith .sub .long) (.var 0) (.var 1)))
                  (.argCons ".f5" (.lit (.long 0))
                    .recNil)))))))))

@[unfolds] theorem mapRangeFn_subst (σ : Nat → Term) : mapRangeFn.subst σ = mapRangeFn := rfl

@[unfolds] theorem mapRangeFn_rename (ξ : Nat → Nat) : mapRangeFn.rename ξ = mapRangeFn := rfl

theorem mapRangeFn_call {μ : Store} {a : Nat} : Step μ (.app mapRangeFn (.loc a)) μ
  (.let_ (.app minLFn
      (.argCons ".f0" (.proj (.loc a) ".f1")
        (.argCons ".f1" (.alen (.proj (.loc a) ".f3"))
          .recNil)))
    (.let_ (.app minLFn
        (.argCons ".f0" (.proj (.loc a) ".f2")
          (.argCons ".f1" (.alen (.proj (.loc a) ".f3"))
            .recNil)))
      (.app amapRangeFn
        (.argCons ".f0" (.proj (.loc a) ".f0")
          (.argCons ".f1" (.proj (.loc a) ".f3")
            (.argCons ".f2" (.var 1)
              (.argCons ".f3" (.var 0)
                (.argCons ".f4" (.anew (.op2 (.arith .sub .long) (.var 0) (.var 1)))
                  (.argCons ".f5" (.lit (.long 0))
                    .recNil))))))))) :=
  Step.betaFix .loc


/-- What `amapRange` goes on to do once `ys[j] <- f(xs[i])` is done. -/
def amapRangeRest (a : Nat) : Term :=
  .app amapRangeFn
    (.argCons ".f0" (.proj (.loc a) ".f0")
      (.argCons ".f1" (.proj (.loc a) ".f1")
        (.argCons ".f2" (.op2 (.arith .add .long) (.proj (.loc a) ".f2") (.lit (.long 1)))
          (.argCons ".f3" (.proj (.loc a) ".f3")
            (.argCons ".f4" (.proj (.loc a) ".f4")
              (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.loc a) ".f5") (.lit (.long 1)))
                .recNil))))))

/-- `amapRange` where it has `t` left to run for the value of `ys[j]`. -/
def amapRangeAt (ys : Nat) (j : Int64) (a : Nat) (t : Term) : Term :=
  .let_ (.aset .checked (.loc ys) (.lit (.long j)) t) (amapRangeRest a)

set_option maxHeartbeats 4000000 in
/--
`amapRange(f, xs, lo + j, e, ys, j)`, where `e` is within `xs`, `ys` has a cell
for each index from `lo` to `e`, its cells below `j` are written, nothing has
been written to the rest, and `f` cannot reach `ys` or the loop's own
arguments. Every run of it that has stopped is about to fail in a call of `f`
that cannot reach `ys`, or is at `ys` with every cell written.
-/
theorem amapRange_stops {f : Term} {xs ys n lo e : Nat} (hfv : Value f) (hn : n < 2 ^ 63)
    (hxy : xs ≠ ys) (hen : e ≤ n) :
    ∀ (k j : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty) (scs dcs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5"]
        [some f, some (.loc xs), some (.lit (.long (Int64.ofNat (lo + j)))),
          some (.lit (.long (Int64.ofNat e))), some (.loc ys),
          some (.lit (.long (Int64.ofNat j)))]) →
      nth? μ xs = some (.array scs) → scs.length = n → Written scs →
      nth? μ ys = some (.array dcs) → dcs.length = j + k → lo + j + k = e → FilledTo j dcs →
      Framed T μ → T ys → T a → ¬ T xs → f.Clean T →
      StoreOk S μ → HasType S [] (.app amapRangeFn (.loc a)) A → StoreNoCut μ →
      ∀ (μ' : Store) (e' : Term), Steps μ (.app amapRangeFn (.loc a)) μ' e' → Stuck μ' e' →
        (∀ q, Fault q μ' e' → CallFault f ys q) ∧
        (Value e' → e' = .loc ys ∧ ∃ cs', nth? μ' ys = some (.array cs') ∧ Written cs')
  | 0, j, T, μ, a, S, A, scs, dcs, ha, hxs, hsl, hsw, hys, hdl, hik, hfill, hfr, hTys, hTa, hTxs,
      hfc, hok, ht => by
    intro hcut μ' e' h' hstuck
    have hi : Int64.ofNat (lo + j) = Int64.ofNat e := by
      have : lo + j = e := by omega
      rw [this]
    have hi' : Int64.ofNat lo + Int64.ofNat j = Int64.ofNat e := by rwa [← Int64.ofNat_add]
    have hseg : Steps μ (.app amapRangeFn (.loc a)) μ (.loc ys) := by
      apply Steps.step amapRangeFn_call
      stps
      exact .refl
    have hid : j = dcs.length := by omega
    subst hid
    cases hseg.past_stuck h' hstuck with
    | refl => exact ⟨fun q hq => (Value.loc.no_fault hq).elim, fun _ => ⟨rfl, dcs, hys, hfill.written⟩⟩
    | step hs _ => exact (Value.loc.no_step hs).elim
  | k + 1, j, T, μ, a, S, A, scs, dcs, ha, hxs, hsl, hsw, hys, hdl, hik, hfill, hfr, hTys, hTa, hTxs,
      hfc, hok, ht => by
    intro hcut μ' e' h' hstuck
    have hi63 : lo + j < 2 ^ 63 := by omega
    have hj63 : j < 2 ^ 63 := by omega
    obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
    obtain ⟨hj0, hjn⟩ := int64_ofNat_toInt hj63
    have hne : ¬ Int64.ofNat (lo + j) = Int64.ofNat e := by
      intro h
      have := int64_ofNat_inj hi63 (by omega) h
      omega
    have hne' : ¬ Int64.ofNat lo + Int64.ofNat j = Int64.ofNat e := by rwa [← Int64.ofNat_add]
    obtain ⟨x, hcell⟩ := hsw (lo + j) (by omega)
    have hblank : nth? dcs j = some none := hfill.2 j (Nat.le_refl _) (by omega)
    rw [← hin] at hcell
    rw [← hjn] at hblank
    obtain ⟨hxv, _, _⟩ := hok.arrCell hxs hcell
    have hxc : x.Clean T := (hfr.clean xs _ hTxs hxs : CellsClean T scs) x (nth?_mem _ _ _ hcell)
    have hay : a ≠ ys := ne_of_obj ha hys (fun e => by cases e)
    -- up to the call of `f`
    have hseg1 : Steps μ (.app amapRangeFn (.loc a))
        (μ ++ [Obj.record [] []] ++ [Obj.record [".f0"] [some x]])
        (amapRangeAt ys (Int64.ofNat j) a (.app f (.loc (μ ++ [Obj.record [] []]).length))) := by
      apply Steps.step amapRangeFn_call
      stps
      exact .refl
    obtain ⟨hfr1, hnar, _⟩ := Framed.append hfr (o := .record [] []) CellsClean.nil
    obtain ⟨hfrc, hnarg, _⟩ := Framed.append hfr1 (o := .record [".f0"] [some x])
      (CellsClean.cons_some hxc .nil)
    have hclean : (Term.app f (.loc (μ ++ [Obj.record [] []]).length)).Clean T := ⟨hfc, hnarg⟩
    obtain ⟨S1, hok1, ht1⟩ := hseg1.preserves hok ht
    -- once the call has come back with a value
    have key : ∀ (μv : Store) (w : Term), Value w →
        Steps (μ ++ [Obj.record [] []] ++ [Obj.record [".f0"] [some x]])
          (.app f (.loc (μ ++ [Obj.record [] []]).length)) μv w →
        (∀ q, Fault q μ' e' → CallFault f ys q) ∧
        (Value e' → e' = .loc ys ∧ ∃ cs', nth? μ' ys = some (.array cs') ∧ Written cs') := by
      intro μv w hw hcb
      have hfull : Steps μ (.app amapRangeFn (.loc a)) μv (amapRangeAt ys (Int64.ofNat j) a w) :=
        hseg1.trans (Steps.asetV .loc .lit hcb).let_
      obtain ⟨Sv, μ1, w', hfrv, heq, hokv, htv, hext, hwr⟩ :=
        write_after_call hfrc hclean hTys (dcs := dcs) (by sto) hj0 hblank hok1 ht1 hcb hw
      have hysv : nth? μv ys = some (.array dcs) := by rw [heq ys hTys]; sto
      have hav : nth? μv a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5"]
          [some f, some (.loc xs), some (.lit (.long (Int64.ofNat (lo + j)))),
            some (.lit (.long (Int64.ofNat e))), some (.loc ys),
            some (.lit (.long (Int64.ofNat j)))]) := by
        rw [heq a hTa]; sto
      have hfn : f.noCut = true := hcut.recCell ha (k := 0) rfl
      obtain ⟨scs', hxsv, hle⟩ := hcb.arrays (by simp [Term.noCut, hfn])
        (hseg1.noCut (by nocut) hcut).2 xs scs (by sto)
      have hseg2 : ∃ μ2 a2, Steps μv (amapRangeAt ys (Int64.ofNat j) a w) μ2
            (.app amapRangeFn (.loc a2)) ∧
          nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5"]
            [some f, some (.loc xs), some (.lit (.long (Int64.ofNat (lo + j) + 1))),
              some (.lit (.long (Int64.ofNat e))), some (.loc ys),
              some (.lit (.long (Int64.ofNat j + 1)))]) ∧
          nth? μ2 ys = some (.array (setNth dcs (Int64.ofNat j).toInt.toNat (some w'))) ∧
          nth? μ2 xs = some (.array scs') ∧
          Ext (setCell μ1 ys (Int64.ofNat j).toInt.toNat (some w')) μ2 ∧
          μv.length ≤ a2 ∧ a2 < μ2.length := by
        refine ⟨?store2, ?args2, ?run2, ?g1, ?g2, ?g3, ?g4, ?g5, ?g6⟩
        case run2 =>
          apply Steps.step hwr
          unfold amapRangeRest
          stps
          exact .refl
        case g1 => sto
        case g2 => sto
        case g3 => sto
        case g4 => grows
        case g5 =>
          have := hext.length_le
          simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
          omega
        case g6 =>
          simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
          omega
      obtain ⟨μ2, a2, hseg2, ha2, hys2, hxs2, hext2, hale, halt⟩ := hseg2
      obtain ⟨S2, hok2, ht2⟩ := hseg2.preserves hokv htv
      have hfr2 := Framed.mark_written hfrv hokv hTys hext hext2
      have hfcl : f.Clean (fun l => μv.length ≤ l) :=
        (hokv.closed hav : CellsClean _ _) f List.mem_cons_self
      rw [← int64_ofNat_succ', ← int64_ofNat_succ'] at ha2
      refine amapRange_stops hfv hn hxy hen k (j + 1) _ μ2 a2 S2 A scs'
        (setNth dcs (Int64.ofNat j).toInt.toNat (some w')) ha2 hxs2 (hle.1.trans hsl)
        (hle.written hsw) hys2 (by rw [length_setNth]; omega) (by omega) ?_ hfr2 (.inl hTys)
        (.inr ⟨hale, halt⟩) ?_ (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl))
        hok2 ht2 ((hfull.trans hseg2).noCut (by nocut) hcut).2 μ' e'
        ((hfull.trans hseg2).past_stuck h' hstuck) hstuck
      · rw [hjn]; exact hfill.set (by omega) w'
      · exact fun h => h.elim hTxs (fun h => Nat.not_le.mpr (nth?_lt _ _ _ hxsv) h.1)
    have h1 := hseg1.past_stuck h' hstuck
    unfold amapRangeAt at h1
    cases h1.inv_let_aset with
    | inl hl =>
      obtain ⟨t', rfl, hrun⟩ := hl
      refine ⟨?_, fun hv => by cases hv⟩
      intro q hq
      have hq0 := hq
      cases hq with
      | let_ hq => cases hq with
        | asetV _ _ hft => exact ⟨T, _, μ', _, t', hTys, hfrc, hclean, .loc, hrun, hft⟩
        | writeIndex hv _ _ => exact (key μ' t' hv hrun).1 _ hq0
        | asetA h => exact (Value.loc.no_fault h).elim
        | asetI _ h => exact (Value.lit.no_fault h).elim
    | inr hr =>
      obtain ⟨μv, w, hw, hcb⟩ := hr
      exact key μv w hw hcb

/-- An end of the range, brought within the array: `min(x, n)` as the script works it out. -/
theorem range_end {x : Int64} {n : Nat} (hn : n < 2 ^ 63) (hx : 0 ≤ x.toInt) :
    ∃ (c : Int64) (m : Nat),
      ((x < Int64.ofNat n ∧ c = x) ∨ (¬ x < Int64.ofNat n ∧ c = Int64.ofNat n)) ∧
      c = Int64.ofNat m ∧ m ≤ n ∧ (x.toInt < n → (m : Int) = x.toInt) ∧ (¬ x.toInt < n → m = n) := by
  have hlt : x < Int64.ofNat n ↔ x.toInt < n := by
    rw [Int64.lt_iff_toInt_lt, Int64.toInt_ofNat_of_lt hn]
  by_cases h : x.toInt < n
  · exact ⟨x, x.toInt.toNat, .inl ⟨hlt.mpr h, rfl⟩, (int64_eq_ofNat x hx).symm, by omega,
      fun _ => by omega, fun h' => (h' h).elim⟩
  · exact ⟨Int64.ofNat n, n, .inr ⟨fun h' => h (hlt.mp h'), rfl⟩, rfl, Nat.le_refl _,
      fun h' => (h h').elim, fun _ => rfl⟩

set_option maxHeartbeats 4000000 in
/-- `mapRange` up to its loop: the two ends are brought within the array and the new array is made. -/
theorem mapRange_start {f : Term} {μ : Store} {a xs : Nat} {scs : Cells} {iv ev ni ne : Int64}
    (hfv : Value f) (ha : nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3"]
      [some f, some (.lit (.long iv)), some (.lit (.long ev)), some (.loc xs)]))
    (hxs : nth? μ xs = some (.array scs))
    (h1 : (iv < Int64.ofNat scs.length ∧ ni = iv) ∨
      (¬ iv < Int64.ofNat scs.length ∧ ni = Int64.ofNat scs.length))
    (h2 : (ev < Int64.ofNat scs.length ∧ ne = ev) ∨
      (¬ ev < Int64.ofNat scs.length ∧ ne = Int64.ofNat scs.length))
    (hsz : 0 ≤ (ne - ni).toInt) :
    ∃ μ2 a2 ys, Steps μ (.app mapRangeFn (.loc a)) μ2 (.app amapRangeFn (.loc a2)) ∧
      nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5"]
        [some f, some (.loc xs), some (.lit (.long ni)), some (.lit (.long ne)), some (.loc ys),
          some (.lit (.long 0))]) ∧
      nth? μ2 ys = some (.array (List.replicate (ne - ni).toInt.toNat none)) ∧
      Ext μ μ2 ∧ μ.length ≤ ys ∧ ys < a2 ∧ a2 < μ2.length := by
  rcases h1 with ⟨h1, rfl⟩ | ⟨h1, rfl⟩ <;> rcases h2 with ⟨h2, rfl⟩ | ⟨h2, rfl⟩ <;>
  · refine ⟨?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩
    rotate_left 3
    · apply Steps.step mapRangeFn_call
      stps
      call
      stps
      call
      stps
      exact .refl
    · sto
    · sto
    · grows
    · simp only [List.length_append, List.length_cons, List.length_nil]; omega
    · simp only [List.length_append, List.length_cons, List.length_nil]; omega
    · simp only [List.length_append, List.length_cons, List.length_nil]; omega

/--
`mapRange(f, i, e, xs)`, where it is well typed, for `xs` an array with every
cell written and `0 ≤ i ≤ e`. There is an address, that of the new array, for
which every run that has stopped is about to fail in a call of `f` that cannot
reach it, or is at it with every cell written.
-/
theorem mapRange_stops {f : Term} {μ : Store} {a xs : Nat} {scs : Cells} {S : Ctx} {A : Ty}
    {iv ev : Int64} (hfv : Value f)
    (ha : nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3"]
      [some f, some (.lit (.long iv)), some (.lit (.long ev)), some (.loc xs)]))
    (hxs : nth? μ xs = some (.array scs)) (hsw : Written scs) (hlt : scs.length < 2 ^ 63)
    (hi0 : 0 ≤ iv.toInt) (hie : iv.toInt ≤ ev.toInt)
    (hok : StoreOk S μ) (ht : HasType S [] (.app mapRangeFn (.loc a)) A) (hcut : StoreNoCut μ) :
    ∃ r, ∀ (μ' : Store) (e' : Term), Steps μ (.app mapRangeFn (.loc a)) μ' e' → Stuck μ' e' →
      (∀ q, Fault q μ' e' → CallFault f r q) ∧
      (Value e' → e' = .loc r ∧ ∃ cs', nth? μ' r = some (.array cs') ∧ Written cs') := by
  obtain ⟨ni, lo, h1, rfl, hlo, hlo1, hlo2⟩ := range_end hlt hi0
  obtain ⟨ne, e, h2, rfl, he, he1, he2⟩ := range_end hlt (Int.le_trans hi0 hie)
  have hle : lo ≤ e := by
    by_cases c1 : iv.toInt < scs.length
    · have a1 := hlo1 c1
      by_cases c2 : ev.toInt < scs.length
      · have a2 := he1 c2; omega
      · have a2 := he2 c2; omega
    · have a1 := hlo2 c1
      by_cases c2 : ev.toInt < scs.length
      · have a2 := he1 c2; omega
      · have a2 := he2 c2; omega
  have hsub := int64_ofNat_sub (b := lo) (e := e) (by omega) hle
  obtain ⟨hs0, hsn⟩ := int64_ofNat_toInt (j := e - lo) (by omega)
  rw [← hsub] at hs0 hsn
  have hxlt := nth?_lt _ _ _ hxs
  obtain ⟨μ2, a2, ys, hseg, ha2, hys2, hext, hylo, hya, hhi⟩ := mapRange_start hfv ha hxs h1 h2 hs0
  refine ⟨ys, fun μ' e' h' hstuck => ?_⟩
  obtain ⟨S2, hok2, ht2⟩ := hseg.preserves hok ht
  have hfr := Framed.mark (μ2 := μ2) (Framed.none μ) hok hext.length_le
    (fun l hl _ => hext.nth_eq hl)
  have hfcl : f.Clean (fun l => μ.length ≤ l) :=
    (hok.closed ha : CellsClean _ _) f List.mem_cons_self
  exact amapRange_stops (n := scs.length) (lo := lo) (e := e) hfv hlt
    (Nat.ne_of_lt (Nat.lt_of_lt_of_le hxlt hylo)) he (e - lo) 0 _ μ2 a2
    S2 A scs (List.replicate (Int64.ofNat e - Int64.ofNat lo).toInt.toNat none)
    ha2 (by rw [hext.nth_eq hxlt]; exact hxs) rfl hsw hys2
    (by rw [List.length_replicate, hsn]; omega) (by omega)
    (FilledTo.new _) hfr (.inr ⟨hylo, by omega⟩) (.inr ⟨by omega, hhi⟩)
    (fun h => h.elim id (fun h => Nat.not_le.mpr hxlt h.1))
    (Term.Clean.mono (fun _ h => h.elim False.elim (fun h => h.1)) f hfcl)
    hok2 ht2 (hseg.noCut (by nocut) hcut).2 μ' e' (hseg.past_stuck h' hstuck) hstuck

/-- So `mapRange` itself never fails: whatever failure a run of it comes to is one of a call of `f`. -/
theorem mapRange_fails_only_in_the_function {f : Term} {μ μ' : Store} {a xs : Nat} {scs : Cells}
    {S : Ctx} {A : Ty} {e' : Term} {q : FaultKind} {iv ev : Int64} (hfv : Value f)
    (ha : nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3"]
      [some f, some (.lit (.long iv)), some (.lit (.long ev)), some (.loc xs)]))
    (hxs : nth? μ xs = some (.array scs)) (hsw : Written scs) (hlt : scs.length < 2 ^ 63)
    (hi0 : 0 ≤ iv.toInt) (hie : iv.toInt ≤ ev.toInt)
    (hok : StoreOk S μ) (ht : HasType S [] (.app mapRangeFn (.loc a)) A) (hcut : StoreNoCut μ)
    (h : Steps μ (.app mapRangeFn (.loc a)) μ' e') (hq : Fault q μ' e') : ∃ r, CallFault f r q := by
  obtain ⟨r, hr⟩ := mapRange_stops hfv ha hxs hsw hlt hi0 hie hok ht hcut
  exact ⟨r, (hr μ' e' h hq.stuck).1 q hq⟩

end HobbesCore
