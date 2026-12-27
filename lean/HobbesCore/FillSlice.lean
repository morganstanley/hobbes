/-
Slices: `elements(xs, i, e)`, a new array filled by a loop that reads through
a function it is handed.
-/
import HobbesCore.FillFilter

namespace HobbesCore

def verifyboundFn : Term :=
  .fixfn (.ite (.ite (.op2 (.cmp .lt .long) (.proj (.var 0) ".f2") (.lit (.long 0)))
      (.lit (.bool true))
      (.op2 (.cmp .lt .long) (.proj (.var 0) ".f1") (.proj (.var 0) ".f3")))
    (.inj ".f0" (.lit .unit))
    (.ite (.op2 (.cmp .lt .long) (.proj (.var 0) ".f3") (.proj (.var 0) ".f2"))
      (.inj ".f0" (.lit .unit))
      (.inj ".f1" (.recCons ".f0" (.proj (.var 0) ".f0") (.recCons ".f1" (.proj (.var 0) ".f2") (.recCons ".f2" (.proj (.var 0) ".f3") .recNil))))))

@[unfolds] theorem verifyboundFn_subst (σ : Nat → Term) : verifyboundFn.subst σ = verifyboundFn := rfl

@[unfolds] theorem verifyboundFn_rename (ξ : Nat → Nat) : verifyboundFn.rename ξ = verifyboundFn := rfl

theorem verifyboundFn_call {μ : Store} {a : Nat} : Step μ (.app verifyboundFn (.loc a)) μ
  (.ite (.ite (.op2 (.cmp .lt .long) (.proj (.loc a) ".f2") (.lit (.long 0)))
      (.lit (.bool true))
      (.op2 (.cmp .lt .long) (.proj (.loc a) ".f1") (.proj (.loc a) ".f3")))
    (.inj ".f0" (.lit .unit))
    (.ite (.op2 (.cmp .lt .long) (.proj (.loc a) ".f3") (.proj (.loc a) ".f2"))
      (.inj ".f0" (.lit .unit))
      (.inj ".f1" (.recCons ".f0" (.proj (.loc a) ".f0") (.recCons ".f1" (.proj (.loc a) ".f2") (.recCons ".f2" (.proj (.loc a) ".f3") .recNil)))))) :=
  Step.betaFix .loc

def defElementsWithFn : Term :=
  .fixfn (.let_ (.app verifyboundFn
      (.argCons ".f0" (.proj (.var 0) ".f0")
        (.argCons ".f1" (.proj (.var 0) ".f1")
          (.argCons ".f2" (.proj (.var 0) ".f3")
            (.argCons ".f3" (.proj (.var 0) ".f4")
              .recNil)))))
    (.vcase (.var 0) ".f0"
      .arrNil
      (.vcase (.var 0) ".f1"
        (.let_ (.proj (.var 0) ".f0")
          (.let_ (.proj (.var 1) ".f1")
            (.let_ (.proj (.var 2) ".f2")
              (.app selectElementsInto
                (.argCons ".f0" (.proj (.var 6) ".f0")
                  (.argCons ".f1" (.proj (.var 6) ".f2")
                    (.argCons ".f2" (.var 1)
                      (.argCons ".f3" (.var 0)
                        (.argCons ".f4" (.anew (.op2 (.arith .sub .long) (.var 0) (.var 1)))
                          (.argCons ".f5" (.lit (.long 0))
                          (.argCons ".f6" (.lit (.long 1))
                          .recNil)))))))))))
        (.absurd (.var 0)))))

@[unfolds] theorem defElementsWithFn_subst (σ : Nat → Term) : defElementsWithFn.subst σ = defElementsWithFn := rfl

@[unfolds] theorem defElementsWithFn_rename (ξ : Nat → Nat) : defElementsWithFn.rename ξ = defElementsWithFn := rfl

theorem defElementsWithFn_call {μ : Store} {a : Nat} : Step μ (.app defElementsWithFn (.loc a)) μ
  (.let_ (.app verifyboundFn
      (.argCons ".f0" (.proj (.loc a) ".f0")
        (.argCons ".f1" (.proj (.loc a) ".f1")
          (.argCons ".f2" (.proj (.loc a) ".f3")
            (.argCons ".f3" (.proj (.loc a) ".f4")
              .recNil)))))
    (.vcase (.var 0) ".f0"
      .arrNil
      (.vcase (.var 0) ".f1"
        (.let_ (.proj (.var 0) ".f0")
          (.let_ (.proj (.var 1) ".f1")
            (.let_ (.proj (.var 2) ".f2")
              (.app selectElementsInto
                (.argCons ".f0" (.proj (.loc a) ".f0")
                  (.argCons ".f1" (.proj (.loc a) ".f2")
                    (.argCons ".f2" (.var 1)
                      (.argCons ".f3" (.var 0)
                        (.argCons ".f4" (.anew (.op2 (.arith .sub .long) (.var 0) (.var 1)))
                          (.argCons ".f5" (.lit (.long 0))
                          (.argCons ".f6" (.lit (.long 1))
                          .recNil)))))))))))
        (.absurd (.var 0))))) :=
  Step.betaFix .loc

/-- What `selectElementsInto` goes on to do once `ss[j] <- lkup(xs, i)` is done. -/
def siRest (a : Nat) : Term :=
  .app selectElementsInto
    (.argCons ".f0" (.proj (.loc a) ".f0")
      (.argCons ".f1" (.proj (.loc a) ".f1")
        (.argCons ".f2" (.op2 (.arith .add .long) (.proj (.loc a) ".f2") (.lit (.long 1)))
          (.argCons ".f3" (.proj (.loc a) ".f3")
            (.argCons ".f4" (.proj (.loc a) ".f4")
              (.argCons ".f5" (.op2 (.arith .add .long) (.proj (.loc a) ".f5") (.proj (.loc a) ".f6"))
                (.argCons ".f6" (.proj (.loc a) ".f6")
                  .recNil)))))))

set_option maxHeartbeats 8000000 in
/--
`selectElementsInto(xs, lkup, i, e, ys, m, 1)` for `i = b + m`, where `ys` has `e - b`
cells, those below `m` are written, nothing has been written to the rest, and
neither `lkup` nor `xs` names `ys` or the loop's own arguments. Every run of
it that has stopped is at `ys` with every cell written, or is about to fail in
a call of `lkup`.
-/
theorem selInto_stops {ys b e : Nat} (he : e < 2 ^ 63) (hbe : b ≤ e)
    (k m i : Nat) (hib : b + m = i) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty) (lkup xv : Term)
    (dcs : Cells)
    (ha : nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5", ".f6"]
          [some xv, some lkup, some (.lit (.long (Int64.ofNat i))), some (.lit (.long (Int64.ofNat e))),
            some (.loc ys), some (.lit (.long (Int64.ofNat m))), some (.lit (.long 1))]))
    (hys : nth? μ ys = some (.array dcs)) (hdl : dcs.length = e - b) (hmk : m + k = e - b)
    (hfill : FilledTo m dcs) (hfr : Framed T μ) (hTy : T ys) (hTa : T a)
    (hlc : lkup.Clean T) (hxc : xv.Clean T) (hlv : Value lkup) (hxv : Value xv)
    (hok : StoreOk S μ) (ht : HasType S [] (.app selectElementsInto (.loc a)) A)
    (μ' : Store) (e' : Term) (h' : Steps μ (.app selectElementsInto (.loc a)) μ' e')
    (hstuck : Stuck μ' e') : FillsOrForeign ys μ' e' := by
  have hi63 : i < 2 ^ 63 := by omega
  have hm63 : m < 2 ^ 63 := by omega
  obtain ⟨hm0, hmn⟩ := int64_ofNat_toInt hm63
  by_cases hk : k = 0
  · have hi : Int64.ofNat i = Int64.ofNat e := by
      have : i = e := by omega
      rw [this]
    have hseg : Steps μ (.app selectElementsInto (.loc a)) μ (.loc ys) := by
      apply Steps.step selectElementsInto_call
      stps
      exact .refl
    have hid : m = dcs.length := by omega
    subst hid
    cases hseg.past_stuck h' hstuck with
    | refl => exact .of_value hys hfill.written
    | step hs _ => exact (Value.loc.no_step hs).elim
  obtain ⟨k', rfl⟩ : ∃ k', k = k' + 1 := ⟨k - 1, by omega⟩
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
      (∀ l o, nth? μ l = some o → nth? μc l = some o) := by
    refine ⟨?st, ?cb, ?run, ?fr, ?nc, ?keep⟩
    case run =>
      apply Steps.step selectElementsInto_call
      stps
      exact .refl
    case keep => intro l o h; sto
    all_goals
      have h1 := hfr.push (o := .record [] []) CellsClean.nil
      have h2 := h1.push (o := .record [".f1"] [some (.lit (.long (Int64.ofNat i)))])
        (CellsClean.cons_some hlit .nil)
      have h3 := Framed.append h2
        (o := .record [".f0", ".f1"] [some xv, some (.lit (.long (Int64.ofNat i)))])
        (CellsClean.cons_some hxc (.cons_some hlit .nil))
    case fr => exact h3.1
    case nc => exact h3.2.1
  obtain ⟨μc, c, hseg1, hfrc, hnc, keep0⟩ := hseg1
  obtain ⟨S1, hok1, ht1⟩ := hseg1.preserves hok ht
  have EC := (EvalCtx.let_ (siRest a)).comp
    (EvalCtx.asetV (k := .checked) (a := .loc ys) (i := .lit (.long (Int64.ofNat m))) .loc .lit)
  rcases foreign_call EC hfrc (t0 := .app lkup (.loc c)) ⟨hlc, hnc⟩ hok1 ht1
      (hseg1.past_stuck h' hstuck) hstuck with ⟨q0, hq0, hff⟩ | ⟨μv, w, Sv, hw, _, hrest,
        _, hfrv, heq, hokv, htv⟩
  · exact .of_fault hq0 (hff ys hTy)
  have keep1 : ∀ l o, T l → nth? μ l = some o → nth? μv l = some o :=
    fun l o hT h => by rw [heq l hT]; exact keep0 l o h
  have hav := keep1 a _ hTa ha
  have hyv := keep1 ys _ hTy hys
  have hay : a ≠ ys := ne_of_obj hav hyv (fun e => by cases e)
  obtain ⟨μ1, w', hext, hwr⟩ := write_blank hokv htv hw hyv hm0 hblank
  have hseg2 : ∃ μ2 a2, Steps μv
        (.let_ (.aset .checked (.loc ys) (.lit (.long (Int64.ofNat m))) w) (siRest a)) μ2
        (.app selectElementsInto (.loc a2)) ∧
      nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5", ".f6"]
          [some xv, some lkup, some (.lit (.long (Int64.ofNat i + 1))), some (.lit (.long (Int64.ofNat e))),
            some (.loc ys), some (.lit (.long (Int64.ofNat m + 1))), some (.lit (.long 1))]) ∧
      nth? μ2 ys = some (.array (setNth dcs (Int64.ofNat m).toInt.toNat (some w'))) ∧
      Ext (setCell μ1 ys (Int64.ofNat m).toInt.toNat (some w')) μ2 ∧
      μv.length ≤ a2 ∧ a2 < μ2.length := by
    refine ⟨?store2, ?args2, ?run2, ?g1C, ?g2C, ?g4C, ?g5C, ?g6C⟩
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
  obtain ⟨μ2, a2, hseg2, ha2, hys2, hext2, hale, halt⟩ := hseg2
  obtain ⟨S2, hok2, ht2⟩ := hseg2.preserves hokv htv
  have hfr2 := Framed.mark_written hfrv hokv hTy hext hext2
  have hcl := (hokv.closed hav : CellsClean _ _)
  rw [← int64_ofNat_succ', ← int64_ofNat_succ'] at ha2
  exact selInto_stops he hbe k' (m + 1) (i + 1) (by omega) _ μ2 a2 S2 A lkup xv
    (setNth dcs (Int64.ofNat m).toInt.toNat (some w')) ha2 hys2
    (by rw [length_setNth]; exact hdl) (by omega) (by rw [hmn]; exact hfill.set (by omega) w')
    hfr2 (.inl hTy) (.inr ⟨hale, halt⟩)
    (Term.Clean.or lkup hlc (Term.Clean.mono (fun _ h => h.1) lkup
      (hcl lkup (List.mem_cons_of_mem _ List.mem_cons_self))))
    (Term.Clean.or xv hxc (Term.Clean.mono (fun _ h => h.1) xv (hcl xv List.mem_cons_self)))
    hlv hxv hok2 ht2 μ' e' (hseg2.past_stuck hrest hstuck) hstuck
termination_by k

theorem int64_ofNat_sub {b e : Nat} (he : e < 2 ^ 63) (hbe : b ≤ e) :
    Int64.ofNat e - Int64.ofNat b = Int64.ofNat (e - b) := by
  apply Int64.toInt_inj.mp
  rw [Int64.toInt_sub_of_le _ _
      (by rw [Int64.le_iff_toInt_le, Int64.toInt_ofNat_of_lt (by omega), Int64.toInt_zero]; omega)
      (by rw [Int64.le_iff_toInt_le, Int64.toInt_ofNat_of_lt (by omega),
            Int64.toInt_ofNat_of_lt he]; omega),
    Int64.toInt_ofNat_of_lt he, Int64.toInt_ofNat_of_lt (by omega),
    Int64.toInt_ofNat_of_lt (by omega)]
  omega

/-- What `defElementsWith` goes on to do with what `verifybound` answered. -/
def dewBody (a : Nat) : Term :=
  .vcase (.var 0) ".f0"
    .arrNil
    (.vcase (.var 0) ".f1"
      (.let_ (.proj (.var 0) ".f0")
        (.let_ (.proj (.var 1) ".f1")
          (.let_ (.proj (.var 2) ".f2")
            (.app selectElementsInto
              (.argCons ".f0" (.proj (.loc a) ".f0")
                (.argCons ".f1" (.proj (.loc a) ".f2")
                  (.argCons ".f2" (.var 1)
                    (.argCons ".f3" (.var 0)
                      (.argCons ".f4" (.anew (.op2 (.arith .sub .long) (.var 0) (.var 1)))
                        (.argCons ".f5" (.lit (.long 0))
                        (.argCons ".f6" (.lit (.long 1))
                        .recNil)))))))))))
      (.absurd (.var 0)))

set_option maxHeartbeats 4000000 in
/-- Where `i` and `e` are not a range within `l`, the answer is a new empty array. -/
theorem defElementsWith_empty {lkup xv : Term} {μ : Store} {a : Nat} {l i e : Int64}
    (hxv : Value xv)
    (ha : nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
      [some xv, some (.lit (.long l)), some lkup, some (.lit (.long i)),
        some (.lit (.long e))]))
    (hbad : i < 0 ∨ l < e ∨ e < i) :
    ∃ μ2 r, Steps μ (.app defElementsWithFn (.loc a)) μ2 (.loc r) ∧
      nth? μ2 r = some (.array []) ∧ μ.length ≤ r := by
  by_cases h1 : i < 0
  ·
    refine ⟨?storeA, ?rA, ?runA, ?g1A, ?g2A⟩
    case runA =>
      apply Steps.step defElementsWithFn_call
      stps
      call
      stps
      exact .refl
    case g1A => sto
    case g2A => (try simp only [List.length_append, List.length_cons, List.length_nil]); omega
  by_cases h2 : l < e
  ·
    refine ⟨?storeB, ?rB, ?runB, ?g1B, ?g2B⟩
    case runB =>
      apply Steps.step defElementsWithFn_call
      stps
      call
      stps
      exact .refl
    case g1B => sto
    case g2B => (try simp only [List.length_append, List.length_cons, List.length_nil]); omega
  have h3 : e < i := by
    rcases hbad with h | h | h
    · exact (h1 h).elim
    · exact (h2 h).elim
    · exact h
  refine ⟨?storeC, ?rC, ?runC, ?g1C, ?g2C⟩
  case runC =>
    apply Steps.step defElementsWithFn_call
    stps
    call
    stps
    exact .refl
  case g1C => sto
  case g2C => (try simp only [List.length_append, List.length_cons, List.length_nil]); omega

set_option maxHeartbeats 4000000 in
/--
`verifybound(xs, l, i, e)` where `i` and `e` are a range within `l`: a variant
with the three of `xs`, `i` and `e` in it.
-/
theorem verifybound_inRange {xv : Term} {μ : Store} {a0 : Nat} {l i e : Int64}
    (hxv : Value xv) (hsh : Shared μ xv)
    (ha0 : nth? μ a0 = some (.record [".f0", ".f1", ".f2", ".f3"]
      [some xv, some (.lit (.long l)), some (.lit (.long i)), some (.lit (.long e))]))
    (h1 : ¬ i < 0) (h2 : ¬ l < e) (h3 : ¬ e < i) :
    ∃ μ1 v p, Steps μ (.app verifyboundFn (.loc a0)) μ1 (.loc v) ∧
      nth? μ1 v = some (.variant ".f1" (.loc p)) ∧
      nth? μ1 p = some (.record [".f0", ".f1", ".f2"]
        [some xv, some (.lit (.long i)), some (.lit (.long e))]) ∧ Ext μ μ1 := by
  refine ⟨?store, ?v, ?p, ?run, ?g1, ?g2, ?g3⟩
  case run =>
    apply Steps.step verifyboundFn_call
    stps
    exact .refl
  case g1 => sto
  case g2 => sto
  case g3 => grows

set_option maxHeartbeats 4000000 in
/-- From the range `verifybound` answered to the call of the loop on a new array. -/
theorem defElementsWith_tail {lkup xv : Term} {μ : Store} {a v p : Nat} {l i e i0 e0 : Int64}
    (hxv : Value xv) (hlv : Value lkup)
    (ha : nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
      [some xv, some (.lit (.long l)), some lkup, some (.lit (.long i0)),
        some (.lit (.long e0))]))
    (hv : nth? μ v = some (.variant ".f1" (.loc p)))
    (hp : nth? μ p = some (.record [".f0", ".f1", ".f2"]
        [some xv, some (.lit (.long i)), some (.lit (.long e))]))
    (hn0 : 0 ≤ (e - i).toInt) :
    ∃ μ2 a2 ys, Steps μ (.let_ (.loc v) (dewBody a)) μ2 (.app selectElementsInto (.loc a2)) ∧
      nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5", ".f6"]
        [some xv, some lkup, some (.lit (.long i)), some (.lit (.long e)), some (.loc ys),
          some (.lit (.long (Int64.ofNat 0))), some (.lit (.long 1))]) ∧
      nth? μ2 ys = some (.array (List.replicate (e - i).toInt.toNat none)) ∧
      Ext μ μ2 ∧ μ.length ≤ ys ∧ ys < μ2.length ∧ μ.length ≤ a2 ∧ a2 < μ2.length := by
  refine ⟨?store, ?args, ?ys, ?run, ?g1, ?g2, ?g3, ?g4, ?g5, ?g6, ?g7⟩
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

set_option maxHeartbeats 4000000 in
/--
`elements(xs, i, e)` as `defElementsWith(xs, l, lkup, i, e)` runs it, for any
`l`, `i` and `e`, any `xs` that is stored as it is (an array is) and any
function `lkup` to read it with. Every run of it that has stopped is at a new
array with every cell written, or is about to fail in a call of `lkup`. Where
`i` and `e` are not a range within `l`, the new array is empty.
-/
theorem defElementsWith_stops {lkup xv : Term} {μ : Store} {a : Nat} {l i e : Int64} {S : Ctx}
    {A : Ty} (hlv : Value lkup) (hxv : Value xv) (hsh : Shared μ xv)
    (ha : nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
      [some xv, some (.lit (.long l)), some lkup, some (.lit (.long i)),
        some (.lit (.long e))]))
    (hok : StoreOk S μ) (ht : HasType S [] (.app defElementsWithFn (.loc a)) A) :
    ∀ (μ' : Store) (e' : Term), Steps μ (.app defElementsWithFn (.loc a)) μ' e' → Stuck μ' e' →
      (∀ q, Fault q μ' e' → ∃ r, ForeignFault r q) ∧
      (Value e' → ∃ r cs, e' = .loc r ∧ μ.length ≤ r ∧ nth? μ' r = some (.array cs) ∧
        Written cs) := by
  intro μ' e' h' hstuck
  have halt := nth?_lt _ _ _ ha
  by_cases hbad : i < 0 ∨ l < e ∨ e < i
  · obtain ⟨μ2, r, hseg, hr, hlo⟩ := defElementsWith_empty (lkup := lkup) hxv ha hbad
    cases hseg.past_stuck h' hstuck with
    | refl =>
      exact ⟨fun _ hq => (Value.loc.no_fault hq).elim,
        fun _ => ⟨_, [], rfl, hlo, hr, fun m hm => absurd hm (Nat.not_lt_zero m)⟩⟩
    | step hs _ => exact (Value.loc.no_step hs).elim
  have h1 : ¬ i < 0 := fun h => hbad (.inl h)
  have h2 : ¬ l < e := fun h => hbad (.inr (.inl h))
  have h3 : ¬ e < i := fun h => hbad (.inr (.inr h))
  have hi0 : 0 ≤ i.toInt := by
    have := h1
    rw [Int64.lt_iff_toInt_lt, Int64.toInt_zero] at this
    omega
  have hie : i.toInt ≤ e.toInt := by
    have := h3
    rw [Int64.lt_iff_toInt_lt] at this
    omega
  have he63 := Int64.toInt_lt e
  obtain ⟨b, en, rfl, rfl, hen, hbe⟩ : ∃ b en, i = Int64.ofNat b ∧ e = Int64.ofNat en ∧
      en < 2 ^ 63 ∧ b ≤ en :=
    ⟨i.toInt.toNat, e.toInt.toNat, (int64_eq_ofNat i hi0).symm,
      (int64_eq_ofNat e (by omega)).symm, by omega, by omega⟩
  have hsub := int64_ofNat_sub hen hbe
  have hn0 : 0 ≤ (Int64.ofNat en - Int64.ofNat b).toInt := by
    rw [hsub]; exact (int64_ofNat_toInt (by omega)).1
  -- up to the call of `verifybound`
  have hsegA : ∃ μa a0, Steps μ (.app defElementsWithFn (.loc a)) μa
        (.let_ (.app verifyboundFn (.loc a0)) (dewBody a)) ∧
      nth? μa a0 = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some xv, some (.lit (.long l)), some (.lit (.long (Int64.ofNat b))),
          some (.lit (.long (Int64.ofNat en)))]) ∧ Ext μ μa ∧ Shared μa xv := by
    refine ⟨?storeA, ?argsA, ?runA, ?g1A, ?g2A, ?g3A⟩
    case runA =>
      apply Steps.step defElementsWithFn_call
      stps
      exact .refl
    case g1A => sto
    case g2A => grows
    case g3A => shr
  obtain ⟨μa, a0, hsegA, ha0, hextA, hshA⟩ := hsegA
  obtain ⟨μ1, v, p, hsegB, hv, hp, hextB⟩ := verifybound_inRange hxv hshA ha0 h1 h2 h3
  obtain ⟨μ2, a2, ys, hsegC, ha2, hys2, hextC, hylo, hyhi, halo, hahi⟩ :=
    defElementsWith_tail (a := a) hxv hlv (hextB.nth (hextA.nth ha)) hv hp hn0
  have hseg := hsegA.trans ((Steps.let_ hsegB).trans hsegC)
  have hext1 := hextA.trans hextB
  have hext := hext1.trans hextC
  have hlen1 := hext1.length_le
  obtain ⟨S2, hok2, ht2⟩ := hseg.preserves hok ht
  have hfr := Framed.mark (μ2 := μ2) (Framed.none μ) hok (by omega)
    (fun l hl _ => hext.nth_eq hl)
  have hcl := (hok.closed ha : CellsClean _ _)
  have hfo := selInto_stops (b := b) hen hbe (en - b) 0 b (by omega) _ μ2 a2 S2 A lkup xv
    (List.replicate (Int64.ofNat en - Int64.ofNat b).toInt.toNat none) ha2 hys2
    (by rw [List.length_replicate, hsub, (int64_ofNat_toInt (by omega)).2]) (by omega)
    (FilledTo.new _) hfr (.inr ⟨by omega, hyhi⟩) (.inr ⟨by omega, hahi⟩)
    (Term.Clean.mono (fun _ h => h.elim False.elim (fun h => h.1)) lkup
      (hcl lkup (by simp)))
    (Term.Clean.mono (fun _ h => h.elim False.elim (fun h => h.1)) xv
      (hcl xv List.mem_cons_self))
    hlv hxv hok2 ht2 μ' e' (hseg.past_stuck h' hstuck) hstuck
  refine ⟨fun q hq => ⟨ys, hfo.1 q hq⟩, fun hv => ?_⟩
  obtain ⟨rfl, cs, hr, hw⟩ := hfo.2 hv
  exact ⟨ys, cs, rfl, by omega, hr, hw⟩

end HobbesCore
