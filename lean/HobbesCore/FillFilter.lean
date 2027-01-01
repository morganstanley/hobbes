/-
`filterMap`: one array filled with what `f` answers, and a second with the
values among them, sized by the count the first pass made.
-/
import HobbesCore.FillZip

namespace HobbesCore

def filterMapStepFn : Term :=
  .fixfn (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f2") (.alen (.proj (.var 0) ".f3")))
    (.proj (.var 0) ".f4")
    (.let_ (.app (.proj (.var 0) ".f0")
        (.argCons ".f0" (.aidx .checked (.proj (.var 0) ".f1") (.proj (.var 0) ".f2"))
          .recNil))
      (.let_ (.aset .checked (.proj (.var 1) ".f3") (.proj (.var 1) ".f2") (.var 0))
        (.app (.var 3)
          (.argCons ".f0" (.proj (.var 2) ".f0")
            (.argCons ".f1" (.proj (.var 2) ".f1")
              (.argCons ".f2" (.app addLI
                  (.argCons ".f0" (.proj (.var 2) ".f2")
                    (.argCons ".f1" (.lit (.int 1))
                      .recNil)))
                (.argCons ".f3" (.proj (.var 2) ".f3")
                  (.argCons ".f4" (.vcase (.aidx .checked (.proj (.var 2) ".f3") (.proj (.var 2) ".f2"))
                      ".f0"
                      (.proj (.var 3) ".f4")
                      (.vcase (.var 0) ".f1"
                        (.app addLI
                          (.argCons ".f0" (.proj (.var 4) ".f4")
                          (.argCons ".f1" (.lit (.int 1))
                          .recNil)))
                        (.absurd (.var 0))))
                    .recNil)))))))))

@[unfolds] theorem filterMapStepFn_subst (σ : Nat → Term) : filterMapStepFn.subst σ = filterMapStepFn := rfl

@[unfolds] theorem filterMapStepFn_rename (ξ : Nat → Nat) : filterMapStepFn.rename ξ = filterMapStepFn := rfl

theorem filterMapStepFn_call {μ : Store} {a : Nat} : Step μ (.app filterMapStepFn (.loc a)) μ
  (.ite (.op2 (.cmp .eq .long) (.proj (.loc a) ".f2") (.alen (.proj (.loc a) ".f3")))
    (.proj (.loc a) ".f4")
    (.let_ (.app (.proj (.loc a) ".f0")
        (.argCons ".f0" (.aidx .checked (.proj (.loc a) ".f1") (.proj (.loc a) ".f2"))
          .recNil))
      (.let_ (.aset .checked (.proj (.loc a) ".f3") (.proj (.loc a) ".f2") (.var 0))
        (.app filterMapStepFn
          (.argCons ".f0" (.proj (.loc a) ".f0")
            (.argCons ".f1" (.proj (.loc a) ".f1")
              (.argCons ".f2" (.app addLI
                  (.argCons ".f0" (.proj (.loc a) ".f2")
                    (.argCons ".f1" (.lit (.int 1))
                      .recNil)))
                (.argCons ".f3" (.proj (.loc a) ".f3")
                  (.argCons ".f4" (.vcase (.aidx .checked (.proj (.loc a) ".f3") (.proj (.loc a) ".f2"))
                      ".f0"
                      (.proj (.loc a) ".f4")
                      (.vcase (.var 0) ".f1"
                        (.app addLI
                          (.argCons ".f0" (.proj (.loc a) ".f4")
                          (.argCons ".f1" (.lit (.int 1))
                          .recNil)))
                        (.absurd (.var 0))))
                    .recNil))))))))) :=
  Step.betaFix .loc

def selectJustFn : Term :=
  .fixfn (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f1") (.alen (.proj (.var 0) ".f0")))
    (.proj (.var 0) ".f2")
    (.vcase (.aidx .checked (.proj (.var 0) ".f0") (.proj (.var 0) ".f1")) ".f0"
      (.app (.var 2)
        (.argCons ".f0" (.proj (.var 1) ".f0")
          (.argCons ".f1" (.app addLI
              (.argCons ".f0" (.proj (.var 1) ".f1")
                (.argCons ".f1" (.lit (.int 1))
                  .recNil)))
            (.argCons ".f2" (.proj (.var 1) ".f2")
              (.argCons ".f3" (.proj (.var 1) ".f3")
                .recNil)))))
      (.vcase (.var 0) ".f1"
        (.let_ (.aset .checked (.proj (.var 2) ".f2") (.proj (.var 2) ".f3") (.var 0))
          (.app (.var 4)
            (.argCons ".f0" (.proj (.var 3) ".f0")
              (.argCons ".f1" (.app addLI
                  (.argCons ".f0" (.proj (.var 3) ".f1")
                    (.argCons ".f1" (.lit (.int 1))
                      .recNil)))
                (.argCons ".f2" (.proj (.var 3) ".f2")
                  (.argCons ".f3" (.app addLI
                      (.argCons ".f0" (.proj (.var 3) ".f3")
                        (.argCons ".f1" (.lit (.int 1))
                          .recNil)))
                    .recNil))))))
        (.absurd (.var 0)))))

@[unfolds] theorem selectJustFn_subst (σ : Nat → Term) : selectJustFn.subst σ = selectJustFn := rfl

@[unfolds] theorem selectJustFn_rename (ξ : Nat → Nat) : selectJustFn.rename ξ = selectJustFn := rfl

theorem selectJustFn_call {μ : Store} {a : Nat} : Step μ (.app selectJustFn (.loc a)) μ
  (.ite (.op2 (.cmp .eq .long) (.proj (.loc a) ".f1") (.alen (.proj (.loc a) ".f0")))
    (.proj (.loc a) ".f2")
    (.vcase (.aidx .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f1")) ".f0"
      (.app selectJustFn
        (.argCons ".f0" (.proj (.loc a) ".f0")
          (.argCons ".f1" (.app addLI
              (.argCons ".f0" (.proj (.loc a) ".f1")
                (.argCons ".f1" (.lit (.int 1))
                  .recNil)))
            (.argCons ".f2" (.proj (.loc a) ".f2")
              (.argCons ".f3" (.proj (.loc a) ".f3")
                .recNil)))))
      (.vcase (.var 0) ".f1"
        (.let_ (.aset .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f3") (.var 0))
          (.app selectJustFn
            (.argCons ".f0" (.proj (.loc a) ".f0")
              (.argCons ".f1" (.app addLI
                  (.argCons ".f0" (.proj (.loc a) ".f1")
                    (.argCons ".f1" (.lit (.int 1))
                      .recNil)))
                (.argCons ".f2" (.proj (.loc a) ".f2")
                  (.argCons ".f3" (.app addLI
                      (.argCons ".f0" (.proj (.loc a) ".f3")
                        (.argCons ".f1" (.lit (.int 1))
                          .recNil)))
                    .recNil))))))
        (.absurd (.var 0))))) :=
  Step.betaFix .loc

def filterMapFn : Term :=
  .fixfn (.let_ (.anew (.alen (.proj (.var 0) ".f1")))
    (.let_ (.app filterMapStepFn
        (.argCons ".f0" (.proj (.var 1) ".f0")
          (.argCons ".f1" (.proj (.var 1) ".f1")
            (.argCons ".f2" (.lit (.long 0))
              (.argCons ".f3" (.var 0)
                (.argCons ".f4" (.lit (.long 0))
                  .recNil))))))
      (.app selectJustFn
        (.argCons ".f0" (.var 1)
          (.argCons ".f1" (.lit (.long 0))
            (.argCons ".f2" (.anew (.var 0))
              (.argCons ".f3" (.lit (.long 0))
                .recNil)))))))

@[unfolds] theorem filterMapFn_subst (σ : Nat → Term) : filterMapFn.subst σ = filterMapFn := rfl

@[unfolds] theorem filterMapFn_rename (ξ : Nat → Nat) : filterMapFn.rename ξ = filterMapFn := rfl

theorem filterMapFn_call {μ : Store} {a : Nat} : Step μ (.app filterMapFn (.loc a)) μ
  (.let_ (.anew (.alen (.proj (.loc a) ".f1")))
    (.let_ (.app filterMapStepFn
        (.argCons ".f0" (.proj (.loc a) ".f0")
          (.argCons ".f1" (.proj (.loc a) ".f1")
            (.argCons ".f2" (.lit (.long 0))
              (.argCons ".f3" (.var 0)
                (.argCons ".f4" (.lit (.long 0))
                  .recNil))))))
      (.app selectJustFn
        (.argCons ".f0" (.var 1)
          (.argCons ".f1" (.lit (.long 0))
            (.argCons ".f2" (.anew (.var 0))
              (.argCons ".f3" (.lit (.long 0))
                .recNil))))))) :=
  Step.betaFix .loc


/-- How many of the first `i` answers are values. -/
def cnt (t : Nat → Bool) : Nat → Nat
  | 0 => 0
  | i + 1 => cnt t i + (if t i then 1 else 0)

theorem cnt_congr {t t' : Nat → Bool} : ∀ {i : Nat}, (∀ k, k < i → t k = t' k) → cnt t i = cnt t' i
  | 0, _ => rfl
  | i + 1, h => by
    simp only [cnt]
    rw [cnt_congr (fun k hk => h k (Nat.lt_succ_of_lt hk)), h i (Nat.lt_succ_self i)]

theorem cnt_le (t : Nat → Bool) : ∀ i, cnt t i ≤ i
  | 0 => Nat.le_refl 0
  | i + 1 => by
    have := cnt_le t i
    simp only [cnt]
    split <;> omega

theorem cnt_mono (t : Nat → Bool) {i n : Nat} (h : i ≤ n) : cnt t i ≤ cnt t n := by
  induction n with
  | zero => have : i = 0 := by omega
            subst this; exact Nat.le_refl _
  | succ n ih =>
    by_cases hi : i = n + 1
    · subst hi; exact Nat.le_refl _
    · have := ih (by omega)
      simp only [cnt]
      omega

theorem cnt_lt (t : Nat → Bool) {i n : Nat} (h : i < n) (ht : t i = true) : cnt t i < cnt t n := by
  have h1 : cnt t (i + 1) = cnt t i + 1 := by simp [cnt, ht]
  have h2 := cnt_mono t (i := i + 1) (n := n) h
  omega

/-- The constructor of an answer: `.f1` for a value, `.f0` for none. -/
def tagName (b : Bool) : String := if b then ".f1" else ".f0"

/-- The first `i` cells each hold a variant of their own, with the constructors `t` says. -/
def Tagged (μ : Store) (cs : Cells) (t : Nat → Bool) (i : Nat) : Prop :=
  ∀ k, k < i → ∃ c v, nth? cs k = some (some (.loc c)) ∧ nth? μ c = some (.variant (tagName (t k)) v)

theorem Tagged.ext {μ μ' : Store} {cs : Cells} {t : Nat → Bool} {i : Nat} (h : Tagged μ cs t i)
    (he : Ext μ μ') : Tagged μ' cs t i :=
  fun k hk => by
    obtain ⟨c, v, h1, h2⟩ := h k hk
    exact ⟨c, v, h1, he.nth h2⟩

/-- A write to another array, and what is allocated around it, leaves the variants as they are. -/
theorem Tagged.write {μ μ1 μ2 : Store} {cs rcs : Cells} {t : Nat → Bool} {i ys j : Nat}
    {c : Option Term} (h : Tagged μ cs t i) (hys : nth? μ ys = some (.array rcs)) (he : Ext μ μ1)
    (he2 : Ext (setCell μ1 ys j c) μ2) : Tagged μ2 cs t i :=
  fun k hk => by
    obtain ⟨p, v, h1, h2⟩ := h k hk
    refine ⟨p, v, h1, he2.nth ?_⟩
    rw [nth?_setCell_ne (ne_of_obj h2 hys (fun e => by cases e))]
    exact he.nth h2

theorem StoreOk.varCell {S : Ctx} {μ : Store} {p : Nat} {l : String} {v : Term}
    (hok : StoreOk S μ) (hp : nth? μ p = some (.variant l v)) : Value v ∧ ∃ A, HasType S [] v A := by
  obtain ⟨T, hT⟩ : ∃ T, lookup S p = some T := by
    rw [lookup_eq_nth?]; exact nth?_of_lt S p (by rw [← hok.1]; exact nth?_lt _ _ _ hp)
  cases hok.2 _ _ _ hp hT with
  | variant hv ht => exact ⟨hv, _, ht⟩

/-- What `selectJust` goes on to do once it has written a value. -/
def selRest (a : Nat) : Term :=
  .app selectJustFn
    (.argCons ".f0" (.proj (.loc a) ".f0")
      (.argCons ".f1" (.app addLI
          (.argCons ".f0" (.proj (.loc a) ".f1")
            (.argCons ".f1" (.lit (.int 1))
              .recNil)))
        (.argCons ".f2" (.proj (.loc a) ".f2")
          (.argCons ".f3" (.app addLI
              (.argCons ".f0" (.proj (.loc a) ".f3")
                (.argCons ".f1" (.lit (.int 1))
                  .recNil)))
            .recNil))))

set_option maxHeartbeats 8000000 in
/--
`selectJust(mys, i, ys, j)`, where every cell of `mys` holds an answer, `j` of
the first `i` are values, `ys` has a cell for each value in `mys`, and its
first `j` are written and nothing has been written to the rest. It runs to
`ys` with every cell written.
-/
theorem selectJust_fills {mys ys n : Nat} {t : Nat → Bool} (hn : n < 2 ^ 63) (hmy : mys ≠ ys)
    (k i j : Nat) (μ : Store) (a : Nat) (S : Ctx) (A : Ty) (dcs rcs : Cells)
    (ha : nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3"]
      [some (.loc mys), some (.lit (.long (Int64.ofNat i))), some (.loc ys),
        some (.lit (.long (Int64.ofNat j)))]))
    (hmys : nth? μ mys = some (.array dcs)) (hdl : dcs.length = n) (htag : Tagged μ dcs t n)
    (hys : nth? μ ys = some (.array rcs)) (hrl : rcs.length = cnt t n) (hj : j = cnt t i)
    (hfill : FilledTo j rcs) (hik : i + k = n)
    (hok : StoreOk S μ) (ht : HasType S [] (.app selectJustFn (.loc a)) A) :
    ∃ μ' cs', Steps μ (.app selectJustFn (.loc a)) μ' (.loc ys) ∧
      nth? μ' ys = some (.array cs') ∧ Written cs' := by
  have hi63 : i < 2 ^ 63 := by omega
  obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
  by_cases hk : k = 0
  · have hi : Int64.ofNat i = Int64.ofNat dcs.length := by
      have : i = n := by omega
      rw [hdl, this]
    refine ⟨μ, rcs, ?_, hys, ?_⟩
    · apply Steps.step selectJustFn_call
      stps
      exact .refl
    · have hjn : j = rcs.length := by
        have : i = n := by omega
        rw [hrl, hj, this]
      subst hjn
      exact hfill.written
  obtain ⟨k', rfl⟩ : ∃ k', k = k' + 1 := ⟨k - 1, by omega⟩
  have hne : ¬ Int64.ofNat i = Int64.ofNat dcs.length := by
    intro h
    have := int64_ofNat_inj hi63 (by omega) h
    omega
  have hne' : ¬ Int64.ofNat i = Int64.ofNat n := hdl ▸ hne
  obtain ⟨c, v, hcell, hc⟩ := htag i (by omega)
  rw [← hin] at hcell
  have hay : a ≠ ys := ne_of_obj ha hys (fun e => by cases e)
  have ham : a ≠ mys := ne_of_obj ha hmys (fun e => by cases e)
  cases hb : t i with
  | false =>
    simp only [tagName, hb] at hc
    have hseg : ∃ μ2 a2, Steps μ (.app selectJustFn (.loc a)) μ2 (.app selectJustFn (.loc a2)) ∧
        nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3"]
          [some (.loc mys), some (.lit (.long (Int64.ofNat i + Int32.toInt64 1))), some (.loc ys),
            some (.lit (.long (Int64.ofNat j)))]) ∧ Ext μ μ2 := by
      refine ⟨?store, ?args, ?run, ?g1, ?g2⟩
      case run =>
        apply Steps.step selectJustFn_call
        stps
        call
        stps
        exact .refl
      case g1 => sto
      case g2 => grows
    obtain ⟨μ2, a2, hseg, ha2, hext⟩ := hseg
    obtain ⟨S2, hok2, ht2⟩ := hseg.preserves hok ht
    rw [← int64_ofNat_succ] at ha2
    obtain ⟨μ', cs', hrun, hr', hw'⟩ := selectJust_fills hn hmy k' (i + 1) j μ2 a2 S2 A dcs rcs ha2
      (hext.nth hmys) hdl (htag.ext hext) (hext.nth hys) hrl (by simp [cnt, hb, hj]) hfill
      (by omega) hok2 ht2
    exact ⟨μ', cs', hseg.trans hrun, hr', hw'⟩
  | true =>
    simp only [tagName, hb] at hc
    obtain ⟨hvv, B, hvT⟩ := hok.varCell hc
    have hjlt : j < rcs.length := by rw [hrl, hj]; exact cnt_lt t (by omega) hb
    have hj63 : j < 2 ^ 63 := by have := cnt_le t n; omega
    obtain ⟨hj0, hjn⟩ := int64_ofNat_toInt hj63
    have hblank : nth? rcs j = some none := hfill.2 j (Nat.le_refl _) hjlt
    rw [← hjn] at hblank
    have hsegA : Steps μ (.app selectJustFn (.loc a)) μ
        (.let_ (.aset .checked (.loc ys) (.lit (.long (Int64.ofNat j))) v) (selRest a)) := by
      apply Steps.step selectJustFn_call
      stps
      exact .refl
    obtain ⟨SA, hokA, htA⟩ := hsegA.preserves hok ht
    obtain ⟨μ1, w', hext, hwr⟩ := write_blank hokA htA hvv hys hj0 hblank
    have hsegB : ∃ μ2 a2, Steps μ
          (.let_ (.aset .checked (.loc ys) (.lit (.long (Int64.ofNat j))) v) (selRest a)) μ2
          (.app selectJustFn (.loc a2)) ∧
        nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3"]
          [some (.loc mys), some (.lit (.long (Int64.ofNat i + Int32.toInt64 1))), some (.loc ys),
            some (.lit (.long (Int64.ofNat j + Int32.toInt64 1)))]) ∧
        nth? μ2 ys = some (.array (setNth rcs (Int64.ofNat j).toInt.toNat (some w'))) ∧
        nth? μ2 mys = some (.array dcs) ∧
        Ext (setCell μ1 ys (Int64.ofNat j).toInt.toNat (some w')) μ2 := by
      refine ⟨?storeB, ?argsB, ?runB, ?g1B, ?g2B, ?g3B, ?g4B⟩
      case runB =>
        apply Steps.step hwr
        unfold selRest
        stps
        call
        stps
        call
        stps
        exact .refl
      case g1B => sto
      case g2B => sto
      case g3B => sto
      case g4B => grows
    obtain ⟨μ2, a2, hsegB, ha2, hys2, hmys2, hext2⟩ := hsegB
    obtain ⟨S2, hok2, ht2⟩ := hsegB.preserves hokA htA
    rw [← int64_ofNat_succ, ← int64_ofNat_succ] at ha2
    obtain ⟨μ', cs', hrun, hr', hw'⟩ := selectJust_fills hn hmy k' (i + 1) (j + 1) μ2 a2 S2 A dcs
      (setNth rcs (Int64.ofNat j).toInt.toNat (some w')) ha2 hmys2 hdl (htag.write hys hext hext2)
      hys2 (by rw [length_setNth]; exact hrl) (by simp [cnt, hb, hj])
      (by rw [hjn]; exact hfill.set hjlt w') (by omega) hok2 ht2
    exact ⟨μ', cs', (hsegA.trans hsegB).trans hrun, hr', hw'⟩
termination_by k

/-- A variant copied to a cell that nothing has been written to is a new variant, with the
same constructor. -/
theorem CopyAll.var_blank {μ μ' : Store} {p : Nat} {l : String} {v : Term} {c : Option Term}
    (h : CopyAll μ [none] [some (.loc p)] μ' [c]) (hp : nth? μ p = some (.variant l v)) :
    ∃ μ1 v1, c = some (.loc μ1.length) ∧ μ' = μ1 ++ [.variant l v1] ∧ Ext μ μ1 := by
  cases h with
  | shared hs _ => cases hs with
    | arr ha => rw [hp] at ha; cases ha
  | recNew hf ha _ _ => cases hf; rw [hp] at ha; cases ha
  | farrNew ha _ _ => rw [hp] at ha; cases ha
  | varNew ha hin htl =>
    rw [hp] at ha
    cases ha
    cases htl
    exact ⟨_, _, rfl, rfl,
      hin.grows (fun d hd => by cases hd with | head => rfl | tail _ h => cases h)⟩

/-- `write_blank`, for a variant: the cell gets a variant of its own with the same constructor. -/
theorem write_blank_var {μv : Store} {Sv : Ctx} {A : Ty} {rest : Term} {ys p : Nat} {i : Int64}
    {dcs : Cells} {l : String} {v : Term} (hokv : StoreOk Sv μv)
    (htv : HasType Sv [] (.let_ (.aset .checked (.loc ys) (.lit (.long i)) (.loc p)) rest) A)
    (hys : nth? μv ys = some (.array dcs)) (hi0 : 0 ≤ i.toInt)
    (hblank : nth? dcs i.toInt.toNat = some none) (hp : nth? μv p = some (.variant l v)) :
    ∃ μ1 c v1, Ext μv μ1 ∧ nth? μ1 c = some (.variant l v1) ∧ μv.length ≤ c ∧
      Step μv (.let_ (.aset .checked (.loc ys) (.lit (.long i)) (.loc p)) rest)
        (setCell μ1 ys i.toInt.toNat (some (.loc c))) (.let_ (.lit .unit) rest) := by
  obtain ⟨B, hwB⟩ : ∃ B, HasType Sv [] (.loc p) B := by
    cases htv with
    | let_ he _ => cases he with
      | aset _ _ hv => exact ⟨_, hv⟩
  obtain ⟨μ1, w', hcopy, hext⟩ := copy_blank hokv .loc hwB
  obtain ⟨μ0, v1, hc, rfl, hext0⟩ := hcopy.var_blank hp
  cases hc
  have hle := hext0.length_le
  exact ⟨_, μ0.length, v1, hext, nth?_append_length _ _, hle, .let_ (.write .loc hys hi0 hblank hcopy)⟩

/-- `filterMapStep` from where `f` has answered. -/
def fmsBody (a : Nat) : Term :=
  .let_ (.aset .checked (.proj (.loc a) ".f3") (.proj (.loc a) ".f2") (.var 0))
    (.app filterMapStepFn
      (.argCons ".f0" (.proj (.loc a) ".f0")
        (.argCons ".f1" (.proj (.loc a) ".f1")
          (.argCons ".f2" (.app addLI
              (.argCons ".f0" (.proj (.loc a) ".f2")
                (.argCons ".f1" (.lit (.int 1))
                  .recNil)))
            (.argCons ".f3" (.proj (.loc a) ".f3")
              (.argCons ".f4" (.vcase (.aidx .checked (.proj (.loc a) ".f3") (.proj (.loc a) ".f2"))
                  ".f0"
                  (.proj (.loc a) ".f4")
                  (.vcase (.var 0) ".f1"
                    (.app addLI
                      (.argCons ".f0" (.proj (.loc a) ".f4")
                      (.argCons ".f1" (.lit (.int 1))
                      .recNil)))
                    (.absurd (.var 0))))
                .recNil))))))

/-- What `f` answered is one of the two: the loop's own `case` says so. -/
theorem fmsBody_variant {S : Ctx} {a : Nat} {B A : Ty} (h : HasType S [B] (fmsBody a) A) :
    ∃ A0 A1, B = .variant (.rowCons ".f0" A0 (.rowCons ".f1" A1 .rowNil)) := by
  unfold fmsBody at h
  cases h with
  | let_ hw h => cases hw with
    | aset har _ hv => cases h with
      | app _ h => cases h with
        | argCons _ h => cases h with
          | argCons _ h => cases h with
            | argCons _ h => cases h with
              | argCons _ h => cases h with
                | argCons h _ => cases h with
                  | vcase hy _ hr => cases hr with
                    | vcase h0 _ habs => cases habs with
                      | absurd he =>
                        cases hv with
                        | var hv =>
                        cases hy with
                        | aidx hy _ =>
                          cases har with
                          | proj har harf =>
                          cases hy with
                          | proj hy hyf =>
                          cases har with
                          | locRec har =>
                          cases hy with
                          | locRec hy =>
                          cases h0 with
                          | var h0 =>
                            cases he with
                            | var he =>
                              rw [har] at hy
                              cases hy
                              rw [harf] at hyf
                              simp only [lookup, Option.some.injEq] at hv h0 he
                              subst hv
                              cases hyf
                              cases h0
                              cases he
                              exact ⟨_, _, rfl⟩

/-- A value of that type is a variant in the store with one of the two constructors. -/
theorem answer_tag {S : Ctx} {μ : Store} {w : Term} {A0 A1 : Ty} (hok : StoreOk S μ) (hw : Value w)
    (ht : HasType S [] w (.variant (.rowCons ".f0" A0 (.rowCons ".f1" A1 .rowNil)))) :
    ∃ p b v, w = .loc p ∧ nth? μ p = some (.variant (tagName b) v) := by
  obtain ⟨p, l, A, rfl, hlk, hf⟩ := canon_var hw ht
  obtain ⟨o, ho, hobj⟩ := hok.obj hlk
  cases hobj with
  | variant _ _ =>
    simp only [Ty.field?] at hf
    by_cases h0 : l = ".f0"
    · subst h0; exact ⟨p, false, _, rfl, ho⟩
    · by_cases h1 : l = ".f1"
      · subst h1; exact ⟨p, true, _, rfl, ho⟩
      · simp [h0, h1] at hf

/-- `filterMapStep` once the answer is written: the step to the next element. -/
def fmsRest (a : Nat) : Term :=
  .app filterMapStepFn
    (.argCons ".f0" (.proj (.loc a) ".f0")
      (.argCons ".f1" (.proj (.loc a) ".f1")
        (.argCons ".f2" (.app addLI
            (.argCons ".f0" (.proj (.loc a) ".f2")
              (.argCons ".f1" (.lit (.int 1))
                .recNil)))
          (.argCons ".f3" (.proj (.loc a) ".f3")
            (.argCons ".f4" (.vcase (.aidx .checked (.proj (.loc a) ".f3") (.proj (.loc a) ".f2"))
                ".f0"
                (.proj (.loc a) ".f4")
                (.vcase (.var 0) ".f1"
                  (.app addLI
                    (.argCons ".f0" (.proj (.loc a) ".f4")
                    (.argCons ".f1" (.lit (.int 1))
                    .recNil)))
                  (.absurd (.var 0))))
              .recNil)))))

/-- `t`, with `b` for the answer at `i`. -/
def setTag (t : Nat → Bool) (i : Nat) (b : Bool) : Nat → Bool := fun k => if k = i then b else t k

theorem setTag_eq (t : Nat → Bool) (i : Nat) (b : Bool) : setTag t i b i = b := if_pos rfl

theorem setTag_ne (t : Nat → Bool) {i k : Nat} (b : Bool) (h : k ≠ i) : setTag t i b k = t k :=
  if_neg h

theorem cnt_setTag (t : Nat → Bool) (i : Nat) (b : Bool) :
    cnt (setTag t i b) (i + 1) = cnt t i + (if b then 1 else 0) := by
  simp only [cnt, setTag_eq]
  rw [cnt_congr (t := setTag t i b) (t' := t) (fun k hk => setTag_ne t b (Nat.ne_of_lt hk))]

/-- As `Tagged`, with each cell's variant among the marked addresses. -/
def TaggedT (T : Nat → Prop) (μ : Store) (cs : Cells) (t : Nat → Bool) (i : Nat) : Prop :=
  ∀ k, k < i → ∃ c v, nth? cs k = some (some (.loc c)) ∧ T c ∧
    nth? μ c = some (.variant (tagName (t k)) v)

/--
Where `filterMapStep` has stopped: about to fail in a call of `f` that cannot
reach `mys`, or at the count of the values among the answers, with an answer in
every cell of `mys`.
-/
def StepStops (mys n : Nat) (μ' : Store) (u : Term) : Prop :=
  (∀ q, Fault q μ' u → ForeignFault mys q) ∧
  (Value u → ∃ t dcs, u = .lit (.long (Int64.ofNat (cnt t n))) ∧
    nth? μ' mys = some (.array dcs) ∧ dcs.length = n ∧ Tagged μ' dcs t n)

set_option maxHeartbeats 8000000 in
/--
`filterMapStep(f, xs, i, mys, j)`, where `mys` is as long as `xs`, its cells
below `i` hold answers of which `j` are values, nothing has been written to the
rest, and `f` cannot reach `mys`, the answers in it or the loop's own arguments.
-/
theorem filterMapStep_stops {f : Term} {xs mys n : Nat} (hfv : Value f) (hn : n < 2 ^ 63)
    (hxm : xs ≠ mys) (k i j : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty)
    (scs dcs : Cells) (t : Nat → Bool)
    (ha : nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
          [some f, some (.loc xs), some (.lit (.long (Int64.ofNat i))), some (.loc mys),
            some (.lit (.long (Int64.ofNat j)))]))
    (hxs : nth? μ xs = some (.array scs)) (hsl : scs.length = n) (hsw : Written scs)
    (hmys : nth? μ mys = some (.array dcs)) (hdl : dcs.length = n) (hik : i + k = n)
    (hfill : FilledTo i dcs) (htag : TaggedT T μ dcs t i) (hj : j = cnt t i)
    (hfr : Framed T μ) (hTm : T mys) (hTa : T a) (hTx : ¬ T xs) (hfc : f.Clean T)
    (hok : StoreOk S μ) (ht : HasType S [] (.app filterMapStepFn (.loc a)) A) (hcut : StoreNoCut μ)
    (μ' : Store) (e' : Term) (h' : Steps μ (.app filterMapStepFn (.loc a)) μ' e')
    (hstuck : Stuck μ' e') : StepStops mys n μ' e' := by
  have hi63 : i < 2 ^ 63 := by omega
  obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
  by_cases hk : k = 0
  · have hi : Int64.ofNat i = Int64.ofNat dcs.length := by
      have : i = n := by omega
      rw [hdl, this]
    have hi' : Int64.ofNat i = Int64.ofNat n := hdl ▸ hi
    have hseg : Steps μ (.app filterMapStepFn (.loc a)) μ (.lit (.long (Int64.ofNat j))) := by
      apply Steps.step filterMapStepFn_call
      stps
      exact .refl
    have hid : i = n := by omega
    subst hid
    cases hseg.past_stuck h' hstuck with
    | refl =>
      exact ⟨fun _ hq => (Value.lit.no_fault hq).elim, fun _ => ⟨t, dcs, by rw [hj], hmys, hdl,
        fun k hk => by
          obtain ⟨c, v, h1, _, h2⟩ := htag k hk
          exact ⟨c, v, h1, h2⟩⟩⟩
    | step hs _ => exact (Value.lit.no_step hs).elim
  obtain ⟨k', rfl⟩ : ∃ k', k = k' + 1 := ⟨k - 1, by omega⟩
  have hne : ¬ Int64.ofNat i = Int64.ofNat dcs.length := by
    intro h
    have := int64_ofNat_inj hi63 (by omega) h
    omega
  have hne' : ¬ Int64.ofNat i = Int64.ofNat n := hdl ▸ hne
  obtain ⟨x, hcell⟩ := hsw i (by omega)
  have hblank : nth? dcs i = some none := hfill.2 i (Nat.le_refl _) (by omega)
  rw [← hin] at hcell hblank
  obtain ⟨hxv, _, _⟩ := hok.arrCell hxs hcell
  have hxc : x.Clean T := (hfr.clean xs _ hTx hxs : CellsClean T scs) x (nth?_mem _ _ _ hcell)
  have ham : a ≠ mys := ne_of_obj ha hmys (fun e => by cases e)
  -- up to the call of `f`
  have hseg1 : Steps μ (.app filterMapStepFn (.loc a))
      (μ ++ [Obj.record [] []] ++ [Obj.record [".f0"] [some x]])
      (.let_ (.app f (.loc (μ ++ [Obj.record [] []]).length)) (fmsBody a)) := by
    apply Steps.step filterMapStepFn_call
    stps
    exact .refl
  obtain ⟨hfr1, _, _⟩ := Framed.append hfr (o := .record [] []) CellsClean.nil
  obtain ⟨hfrc, hnarg, _⟩ := Framed.append hfr1 (o := .record [".f0"] [some x])
    (CellsClean.cons_some hxc .nil)
  have hclean : (Term.app f (.loc (μ ++ [Obj.record [] []]).length)).Clean T := ⟨hfc, hnarg⟩
  obtain ⟨S1, hok1, ht1⟩ := hseg1.preserves hok ht
  rcases foreign_call (EvalCtx.let_ (fmsBody a)) hfrc hclean hok1 ht1
      (hseg1.past_stuck h' hstuck) hstuck with ⟨q0, hq0, hff⟩ | ⟨μv, w, Sv, hw, hcb, hrest,
        _, hfrv, heq, hokv, htv⟩
  · exact ⟨fun q hq => by rw [← hq0.kind_unique hq]; exact hff mys hTm,
      fun hv => (hv.no_fault hq0).elim⟩
  -- what came back is an answer: a variant with one of the two constructors
  have htv0 := htv
  cases htv with
  | let_ hwB hbody =>
  obtain ⟨A0, A1, rfl⟩ := fmsBody_variant hbody
  obtain ⟨p, b, pv, rfl, hpv⟩ := answer_tag hokv hw hwB
  have hav : nth? μv a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
          [some f, some (.loc xs), some (.lit (.long (Int64.ofNat i))), some (.loc mys),
            some (.lit (.long (Int64.ofNat j)))]) := by
    rw [heq a hTa]; sto
  have hmv : nth? μv mys = some (.array dcs) := by rw [heq mys hTm]; sto
  have hfn : f.noCut = true := hcut.recCell ha (k := 0) rfl
  have hcut1 := hseg1.noCut (by nocut) hcut
  have hcutv := hcb.noCut (by simp [Term.noCut, hfn]) hcut1.2
  obtain ⟨scs', hxsv, hle⟩ := hcb.arrays (by simp [Term.noCut, hfn]) hcut1.2 xs scs (by sto)
  have hpm : p ≠ mys := ne_of_obj hpv hmv (fun e => by cases e)
  have hseg2 : Steps μv (.let_ (.loc p) (fmsBody a)) μv
      (.let_ (.aset .checked (.loc mys) (.lit (.long (Int64.ofNat i))) (.loc p)) (fmsRest a)) := by
    unfold fmsBody
    stps
    exact .refl
  obtain ⟨S2, hok2, ht2⟩ := hseg2.preserves hokv htv0
  obtain ⟨μ1, c, v1, hext, hc1, hcle, hwr⟩ := write_blank_var hok2 ht2 hmv hi0 hblank hpv
  have hcm : c ≠ mys := ne_of_obj hc1 (hext.nth hmv) (fun e => by cases e)
  have hfcl : f.Clean (fun l => μv.length ≤ l) :=
    (hokv.closed hav : CellsClean _ _) f List.mem_cons_self
  have hnew : nth? (setNth dcs (Int64.ofNat i).toInt.toNat (some (.loc c)))
      (Int64.ofNat i).toInt.toNat = some (some (.loc c)) :=
    nth?_setNth_eq dcs _ _ (by omega)
  -- the answers in `mys`, with the new one
  have htag' : ∀ (b' : Bool) (μ2 : Store),
      Ext (setCell μ1 mys (Int64.ofNat i).toInt.toNat (some (.loc c))) μ2 → c < μ2.length →
      tagName b' = tagName b →
      TaggedT (fun l => T l ∨ (μv.length ≤ l ∧ l < μ2.length)) μ2
        (setNth dcs (Int64.ofNat i).toInt.toNat (some (.loc c))) (setTag t i b') (i + 1) := by
    intro b' μ2 hext2 hclt hbb k hk
    by_cases hki : k = i
    · subst hki
      refine ⟨c, v1, by rw [hin]; exact nth?_setNth_eq dcs k _ (by omega), .inr ⟨hcle, hclt⟩,
        hext2.nth ?_⟩
      rw [nth?_setCell_ne hcm, setTag_eq, hbb]
      exact hc1
    · obtain ⟨c0, v0, h1, hT0, h2⟩ := htag k (by omega)
      have h2v : nth? μv c0 = some (.variant (tagName (t k)) v0) := by rw [heq c0 hT0]; sto
      refine ⟨c0, v0, by rw [hin, nth?_setNth_ne _ _ _ _ hki]; exact h1, .inl hT0, hext2.nth ?_⟩
      rw [nth?_setCell_ne (ne_of_obj h2v hmv (fun e => by cases e)), setTag_ne t b' hki]
      exact hext.nth h2v
  cases b with
  | false =>
    have hp1 : nth? μ1 c = some (.variant ".f0" v1) := hc1
    have hseg3 : ∃ μ2 a2, Steps μv
          (.let_ (.aset .checked (.loc mys) (.lit (.long (Int64.ofNat i))) (.loc p)) (fmsRest a))
          μ2 (.app filterMapStepFn (.loc a2)) ∧
        nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
          [some f, some (.loc xs), some (.lit (.long (Int64.ofNat i + Int32.toInt64 1))), some (.loc mys),
            some (.lit (.long (Int64.ofNat j)))]) ∧
        nth? μ2 mys = some (.array (setNth dcs (Int64.ofNat i).toInt.toNat (some (.loc c)))) ∧
        nth? μ2 xs = some (.array scs') ∧
        Ext (setCell μ1 mys (Int64.ofNat i).toInt.toNat (some (.loc c))) μ2 ∧
        μv.length ≤ a2 ∧ a2 < μ2.length := by
      refine ⟨?storeF, ?argsF, ?runF, ?g1F, ?g2F, ?g3F, ?g4F, ?g5F, ?g6F⟩
      case runF =>
        apply Steps.step hwr
        unfold fmsRest
        stps
        call
        stps
        exact .refl
      case g1F => sto
      case g2F => sto
      case g3F => sto
      case g4F => grows
      case g5F =>
        have := hext.length_le
        simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
        omega
      case g6F =>
        simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
        omega
    obtain ⟨μ2, a2, hseg3, ha2, hmys2, hxs2, hext2, hale, halt⟩ := hseg3
    obtain ⟨S3, hok3, ht3⟩ := hseg3.preserves hok2 ht2
    have hfr2 := Framed.mark_written hfrv hokv hTm hext hext2
    rw [← int64_ofNat_succ] at ha2
    exact filterMapStep_stops hfv hn hxm k' (i + 1) (j) _ μ2 a2 S3 A scs'
      (setNth dcs (Int64.ofNat i).toInt.toNat (some (.loc c))) (setTag t i false) ha2 hxs2
      (hle.1.trans hsl) (hle.written hsw) hmys2 (by rw [length_setNth]; exact hdl) (by omega)
      (by rw [hin]; exact hfill.set (by omega) _)
      (htag' _ μ2 hext2 (nth?_lt _ _ _ (hext2.nth (by rw [nth?_setCell_ne hcm]; exact hc1))) rfl)
      (by rw [cnt_setTag, hj]; simp) hfr2 (.inl hTm)
      (.inr ⟨hale, halt⟩)
      (fun h => h.elim hTx (fun h => Nat.not_le.mpr (nth?_lt _ _ _ hxsv) h.1))
      (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl))
      hok3 ht3 ((hseg2.trans hseg3).noCut (by simp [Term.noCut] <;> rfl) hcutv.2).2 μ' e'
      ((hseg2.trans hseg3).past_stuck hrest hstuck) hstuck
  | true =>
    have hp1 : nth? μ1 c = some (.variant ".f1" v1) := hc1
    have hseg3 : ∃ μ2 a2, Steps μv
          (.let_ (.aset .checked (.loc mys) (.lit (.long (Int64.ofNat i))) (.loc p)) (fmsRest a))
          μ2 (.app filterMapStepFn (.loc a2)) ∧
        nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
          [some f, some (.loc xs), some (.lit (.long (Int64.ofNat i + Int32.toInt64 1))), some (.loc mys),
            some (.lit (.long (Int64.ofNat j + Int32.toInt64 1)))]) ∧
        nth? μ2 mys = some (.array (setNth dcs (Int64.ofNat i).toInt.toNat (some (.loc c)))) ∧
        nth? μ2 xs = some (.array scs') ∧
        Ext (setCell μ1 mys (Int64.ofNat i).toInt.toNat (some (.loc c))) μ2 ∧
        μv.length ≤ a2 ∧ a2 < μ2.length := by
      refine ⟨?storeT, ?argsT, ?runT, ?g1T, ?g2T, ?g3T, ?g4T, ?g5T, ?g6T⟩
      case runT =>
        apply Steps.step hwr
        unfold fmsRest
        stps
        call
        stps
        call
        stps
        exact .refl
      case g1T => sto
      case g2T => sto
      case g3T => sto
      case g4T => grows
      case g5T =>
        have := hext.length_le
        simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
        omega
      case g6T =>
        simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
        omega
    obtain ⟨μ2, a2, hseg3, ha2, hmys2, hxs2, hext2, hale, halt⟩ := hseg3
    obtain ⟨S3, hok3, ht3⟩ := hseg3.preserves hok2 ht2
    have hfr2 := Framed.mark_written hfrv hokv hTm hext hext2
    rw [← int64_ofNat_succ, ← int64_ofNat_succ] at ha2
    exact filterMapStep_stops hfv hn hxm k' (i + 1) (j + 1) _ μ2 a2 S3 A scs'
      (setNth dcs (Int64.ofNat i).toInt.toNat (some (.loc c))) (setTag t i true) ha2 hxs2
      (hle.1.trans hsl) (hle.written hsw) hmys2 (by rw [length_setNth]; exact hdl) (by omega)
      (by rw [hin]; exact hfill.set (by omega) _)
      (htag' _ μ2 hext2 (nth?_lt _ _ _ (hext2.nth (by rw [nth?_setCell_ne hcm]; exact hc1))) rfl)
      (by rw [cnt_setTag, hj]; simp) hfr2 (.inl hTm)
      (.inr ⟨hale, halt⟩)
      (fun h => h.elim hTx (fun h => Nat.not_le.mpr (nth?_lt _ _ _ hxsv) h.1))
      (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl))
      hok3 ht3 ((hseg2.trans hseg3).noCut (by simp [Term.noCut] <;> rfl) hcutv.2).2 μ' e'
      ((hseg2.trans hseg3).past_stuck hrest hstuck) hstuck
termination_by k

/-- `filterMap`'s second pass, as it stands while the first runs. -/
def selCall (m : Nat) : Term :=
  .app selectJustFn
    (.argCons ".f0" (.loc m)
      (.argCons ".f1" (.lit (.long 0))
        (.argCons ".f2" (.anew (.var 0))
          (.argCons ".f3" (.lit (.long 0))
            .recNil))))

set_option maxHeartbeats 8000000 in
/--
`filterMap(f, xs)`, for `xs` an array with every cell written. Every run of
it that has stopped is at a new array with every cell written, or is about to
fail in a call of `f`, which cannot reach the array the loop is filling.
-/
theorem filterMapFn_stops {f : Term} {μ : Store} {a xs : Nat} {scs : Cells} {S : Ctx} {A : Ty}
    (hfv : Value f) (ha : nth? μ a = some (.record [".f0", ".f1"] [some f, some (.loc xs)]))
    (hxs : nth? μ xs = some (.array scs)) (hsw : Written scs) (hlt : scs.length < 2 ^ 63)
    (hok : StoreOk S μ) (ht : HasType S [] (.app filterMapFn (.loc a)) A) (hcut : StoreNoCut μ) :
    ∀ (μ' : Store) (e' : Term), Steps μ (.app filterMapFn (.loc a)) μ' e' → Stuck μ' e' →
      (∀ q, Fault q μ' e' → ∃ r, ForeignFault r q) ∧
      (Value e' → ∃ r cs, e' = .loc r ∧ μ.length < r ∧ nth? μ' r = some (.array cs) ∧
        Written cs) := by
  intro μ' e' h' hstuck
  obtain ⟨hL0, hLn⟩ := int64_ofNat_toInt hlt
  have hxlt := nth?_lt _ _ _ hxs
  have halt := nth?_lt _ _ _ ha
  have hsegA : ∃ μ2 a2, Steps μ (.app filterMapFn (.loc a)) μ2
        (.let_ (.app filterMapStepFn (.loc a2)) (selCall μ.length)) ∧
      nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
        [some f, some (.loc xs), some (.lit (.long (Int64.ofNat 0))), some (.loc μ.length),
          some (.lit (.long (Int64.ofNat 0)))]) ∧
      nth? μ2 μ.length = some (.array (List.replicate (Int64.ofNat scs.length).toInt.toNat none)) ∧
      nth? μ2 xs = some (.array scs) ∧
      (∀ l, l < μ.length → nth? μ2 l = nth? μ l) ∧ μ.length < a2 ∧ a2 < μ2.length := by
    refine ⟨?store, ?args, ?run, ?g1, ?g2, ?g3, ?g4, ?g5, ?g6⟩
    case run =>
      apply Steps.step filterMapFn_call
      stps
      exact .refl
    case g1 => sto
    case g2 => sto
    case g3 => sto
    case g4 => exact fun l hl => Ext.nth_eq (by grows) hl
    case g5 => simp only [List.length_append, List.length_cons, List.length_nil]; omega
    case g6 => simp only [List.length_append, List.length_cons, List.length_nil]; omega
  obtain ⟨μ2, a2, hsegA, ha2, hmys2, hxs2, hsame, hlo, hhi⟩ := hsegA
  obtain ⟨S2, hok2, ht2⟩ := hsegA.preserves hok ht
  obtain ⟨A0, ht0⟩ := (EvalCtx.let_ (selCall μ.length)).typed ht2
  have hfr := Framed.mark (μ2 := μ2) (Framed.none μ) hok (by omega) (fun l hl _ => hsame l hl)
  have hfcl : f.Clean (fun l => μ.length ≤ l) :=
    (hok.closed ha : CellsClean _ _) f List.mem_cons_self
  have loop := filterMapStep_stops (mys := μ.length) hfv hlt (Nat.ne_of_lt hxlt) scs.length 0 0 _
    μ2 a2 S2 A0 scs (List.replicate (Int64.ofNat scs.length).toInt.toNat none) (fun _ => false)
    ha2 hxs2 rfl hsw hmys2 (by rw [List.length_replicate, hLn]) (by omega) (FilledTo.new _)
    (fun k hk => absurd hk (Nat.not_lt_zero k)) rfl hfr (.inr ⟨Nat.le_refl _, by omega⟩)
    (.inr ⟨by omega, hhi⟩) (fun h => h.elim id (fun h => Nat.not_le.mpr hxlt h.1))
    (Term.Clean.mono (fun _ h => h.elim False.elim (fun h => h.1)) f hfcl) hok2 ht0
    (hsegA.noCut (by nocut) hcut).2
  rcases ctx_call (EvalCtx.let_ (selCall μ.length)) hok2 ht2 (hsegA.past_stuck h' hstuck) hstuck
    with ⟨q0, ts, hsteps, hq0, hqu⟩ | ⟨μv, w, hw, hsteps, hrest⟩
  · exact ⟨fun q hq => by
        rw [← hqu.kind_unique hq]
        exact ⟨_, (loop μ' ts hsteps hq0.stuck).1 q0 hq0⟩,
      fun hv => (hv.no_fault hqu).elim⟩
  · obtain ⟨t, dcs, rfl, hmv, hdl, htag⟩ := (loop μv _ hsteps hw.stuck).2 hw
    obtain ⟨Sv, hokv, htv⟩ := (Steps.let_ (b := selCall μ.length) hsteps).preserves hok2 ht2
    have hN63 : cnt t scs.length < 2 ^ 63 := by have := cnt_le t scs.length; omega
    obtain ⟨hN0, hNn⟩ := int64_ofNat_toInt hN63
    have hmlt := nth?_lt _ _ _ hmv
    have hsegB : ∃ μ3 a3, Steps μv
          (.let_ (.lit (.long (Int64.ofNat (cnt t scs.length)))) (selCall μ.length)) μ3
          (.app selectJustFn (.loc a3)) ∧
        nth? μ3 a3 = some (.record [".f0", ".f1", ".f2", ".f3"]
          [some (.loc μ.length), some (.lit (.long (Int64.ofNat 0))), some (.loc μv.length),
            some (.lit (.long (Int64.ofNat 0)))]) ∧
        nth? μ3 μv.length = some (.array
          (List.replicate (Int64.ofNat (cnt t scs.length)).toInt.toNat none)) ∧
        Ext μv μ3 := by
      refine ⟨?storeB, ?argsB, ?runB, ?g1B, ?g2B, ?g3B⟩
      case runB =>
        unfold selCall
        stps
        exact .refl
      case g1B => sto
      case g2B => sto
      case g3B => grows
    obtain ⟨μ3, a3, hsegB, ha3, hys3, hext3⟩ := hsegB
    obtain ⟨S3, hok3, ht3⟩ := hsegB.preserves hokv htv
    rw [hNn] at hys3
    obtain ⟨μ4, cs', hrun, hr, hwr⟩ := selectJust_fills (mys := μ.length) (ys := μv.length)
      (t := t) hlt (Nat.ne_of_lt hmlt) scs.length 0 0 μ3 a3 S3 A dcs
      (List.replicate (cnt t scs.length) none) ha3 (hext3.nth hmv) hdl (htag.ext hext3) hys3
      List.length_replicate rfl (FilledTo.new _) (by omega) hok3 ht3
    cases (hsegB.trans hrun).past_stuck hrest hstuck with
    | refl =>
      exact ⟨fun _ hq => (Value.loc.no_fault hq).elim, fun _ => ⟨_, cs', rfl, hmlt, hr, hwr⟩⟩
    | step hs _ => exact (Value.loc.no_step hs).elim

/-!
## `ffilterMMap`

The same two passes, with a class's `apply` and `element` for the call of `f`
and the read of `xs`, and a first pass that stops at the length of the array
it fills.
-/

/-- `ffilterMMapStep`, with `ap` for `apply` and `el` for `element`. -/
def ffStepG (ap el : Term) : Term :=
  .fixfn (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f2") (.alen (.proj (.var 0) ".f3")))
    (.proj (.var 0) ".f4")
    (.let_ (.app ap
        (.argCons ".f0" (.proj (.var 0) ".f0")
          (.argCons ".f1" (.app el
              (.argCons ".f0" (.proj (.var 0) ".f1")
                (.argCons ".f1" (.proj (.var 0) ".f2")
                  .recNil)))
            .recNil)))
      (.let_ (.aset .checked (.proj (.var 1) ".f3") (.proj (.var 1) ".f2") (.var 0))
        (.app (.var 3)
      (.argCons ".f0" (.proj (.var 2) ".f0")
        (.argCons ".f1" (.proj (.var 2) ".f1")
          (.argCons ".f2" (.app addLI
              (.argCons ".f0" (.proj (.var 2) ".f2")
                (.argCons ".f1" (.lit (.int 1))
                  .recNil)))
            (.argCons ".f3" (.proj (.var 2) ".f3")
              (.argCons ".f4" (.vcase (.aidx .checked (.proj (.var 2) ".f3") (.proj (.var 2) ".f2"))
                  ".f0"
                  (.proj (.var 3) ".f4")
                  (.vcase (.var 0) ".f1"
                    (.app addLI
                      (.argCons ".f0" (.proj (.var 4) ".f4")
                      (.argCons ".f1" (.lit (.int 1))
                      .recNil)))
                    (.absurd (.var 0))))
                .recNil)))))))))

instance (ap el : Term) [Code ap] [Code el] : Code (ffStepG ap el) :=
  ⟨fun σ => by simp only [ffStepG, unfolds], fun ξ => by simp only [ffStepG, unfolds],
    by simp [ffStepG, Term.Clean, Code.clean], .fixfn⟩

theorem ffStepG_call {ap el : Term} [Code ap] [Code el] {μ : Store} {a : Nat} :
    Step μ (.app (ffStepG ap el) (.loc a)) μ
  (.ite (.op2 (.cmp .eq .long) (.proj (.loc a) ".f2") (.alen (.proj (.loc a) ".f3")))
    (.proj (.loc a) ".f4")
    (.let_ (.app ap
        (.argCons ".f0" (.proj (.loc a) ".f0")
          (.argCons ".f1" (.app el
              (.argCons ".f0" (.proj (.loc a) ".f1")
                (.argCons ".f1" (.proj (.loc a) ".f2")
                  .recNil)))
            .recNil)))
      (.let_ (.aset .checked (.proj (.loc a) ".f3") (.proj (.loc a) ".f2") (.var 0))
        (.app (ffStepG ap el)
      (.argCons ".f0" (.proj (.loc a) ".f0")
        (.argCons ".f1" (.proj (.loc a) ".f1")
          (.argCons ".f2" (.app addLI
              (.argCons ".f0" (.proj (.loc a) ".f2")
                (.argCons ".f1" (.lit (.int 1))
                  .recNil)))
            (.argCons ".f3" (.proj (.loc a) ".f3")
              (.argCons ".f4" (.vcase (.aidx .checked (.proj (.loc a) ".f3") (.proj (.loc a) ".f2"))
                  ".f0"
                  (.proj (.loc a) ".f4")
                  (.vcase (.var 0) ".f1"
                    (.app addLI
                      (.argCons ".f0" (.proj (.loc a) ".f4")
                      (.argCons ".f1" (.lit (.int 1))
                      .recNil)))
                    (.absurd (.var 0))))
                .recNil))))))))) := by
  have h : Step μ (.app (ffStepG ap el) (.loc a)) μ _ := Step.betaFix (b := _) .loc
  simp only [unfolds] at h
  exact h

/-- `ffilterMMapStep` from where `apply` has answered. -/
def ffBody (ap el : Term) (a : Nat) : Term :=
  (.let_ (.aset .checked (.proj (.loc a) ".f3") (.proj (.loc a) ".f2") (.var 0))
    (.app (ffStepG ap el)
      (.argCons ".f0" (.proj (.loc a) ".f0")
        (.argCons ".f1" (.proj (.loc a) ".f1")
          (.argCons ".f2" (.app addLI
              (.argCons ".f0" (.proj (.loc a) ".f2")
                (.argCons ".f1" (.lit (.int 1))
                  .recNil)))
            (.argCons ".f3" (.proj (.loc a) ".f3")
              (.argCons ".f4" (.vcase (.aidx .checked (.proj (.loc a) ".f3") (.proj (.loc a) ".f2"))
                  ".f0"
                  (.proj (.loc a) ".f4")
                  (.vcase (.var 0) ".f1"
                    (.app addLI
                      (.argCons ".f0" (.proj (.loc a) ".f4")
                      (.argCons ".f1" (.lit (.int 1))
                      .recNil)))
                    (.absurd (.var 0))))
                .recNil)))))))

theorem ffBody_variant {ap el : Term} {S : Ctx} {a : Nat} {B A : Ty}
    (h : HasType S [B] (ffBody ap el a) A) :
    ∃ A0 A1, B = .variant (.rowCons ".f0" A0 (.rowCons ".f1" A1 .rowNil)) := by
  unfold ffBody at h
  cases h with
  | let_ hw h => cases hw with
    | aset har _ hv => cases h with
      | app _ h => cases h with
        | argCons _ h => cases h with
          | argCons _ h => cases h with
            | argCons _ h => cases h with
              | argCons _ h => cases h with
                | argCons h _ => cases h with
                  | vcase hy _ hr => cases hr with
                    | vcase h0 _ habs => cases habs with
                      | absurd he =>
                        cases hv with
                        | var hv =>
                        cases hy with
                        | aidx hy _ =>
                          cases har with
                          | proj har harf =>
                          cases hy with
                          | proj hy hyf =>
                          cases har with
                          | locRec har =>
                          cases hy with
                          | locRec hy =>
                          cases h0 with
                          | var h0 =>
                            cases he with
                            | var he =>
                              rw [har] at hy
                              cases hy
                              rw [harf] at hyf
                              simp only [lookup, Option.some.injEq] at hv h0 he
                              subst hv
                              cases hyf
                              cases h0
                              cases he
                              exact ⟨_, _, rfl⟩

/-- `ffilterMMapStep` once the answer is written. -/
def ffRest (ap el : Term) (a : Nat) : Term :=
  .app (ffStepG ap el)
      (.argCons ".f0" (.proj (.loc a) ".f0")
        (.argCons ".f1" (.proj (.loc a) ".f1")
          (.argCons ".f2" (.app addLI
              (.argCons ".f0" (.proj (.loc a) ".f2")
                (.argCons ".f1" (.lit (.int 1))
                  .recNil)))
            (.argCons ".f3" (.proj (.loc a) ".f3")
              (.argCons ".f4" (.vcase (.aidx .checked (.proj (.loc a) ".f3") (.proj (.loc a) ".f2"))
                  ".f0"
                  (.proj (.loc a) ".f4")
                  (.vcase (.var 0) ".f1"
                    (.app addLI
                      (.argCons ".f0" (.proj (.loc a) ".f4")
                      (.argCons ".f1" (.lit (.int 1))
                      .recNil)))
                    (.absurd (.var 0))))
                .recNil)))))

set_option maxHeartbeats 8000000 in
/--
`ffilterMMapStep(f, xs, i, mys, j)`, where the cells of `mys` below `i` hold
answers of which `j` are values, nothing has been written to the rest, and
neither `f` nor `xs` names `mys`, the answers in it or the loop's own
arguments. Every run of it that has stopped is about to fail in `element` or
`apply`, or is at the count of the values, with an answer in every cell.
-/
theorem ffStepG_stops {ap el : Term} [Code ap] [Code el] {mys n : Nat} (hn : n < 2 ^ 63)
    (k i j : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty) (f xv : Term)
    (dcs : Cells) (t : Nat → Bool)
    (ha : nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
          [some f, some xv, some (.lit (.long (Int64.ofNat i))), some (.loc mys),
            some (.lit (.long (Int64.ofNat j)))]))
    (hmys : nth? μ mys = some (.array dcs)) (hdl : dcs.length = n) (hik : i + k = n)
    (hfill : FilledTo i dcs) (htag : TaggedT T μ dcs t i) (hj : j = cnt t i)
    (hfr : Framed T μ) (hTm : T mys) (hTa : T a) (hfc : f.Clean T) (hxc : xv.Clean T)
    (hfv : Value f) (hxv : Value xv)
    (hok : StoreOk S μ) (ht : HasType S [] (.app (ffStepG ap el) (.loc a)) A)
    (μ' : Store) (e' : Term) (h' : Steps μ (.app (ffStepG ap el) (.loc a)) μ' e')
    (hstuck : Stuck μ' e') : StepStops mys n μ' e' := by
  have hap : Value ap := Code.value
  have hel : Value el := Code.value
  have hi63 : i < 2 ^ 63 := by omega
  obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
  by_cases hk : k = 0
  · have hi : Int64.ofNat i = Int64.ofNat dcs.length := by
      have : i = n := by omega
      rw [hdl, this]
    have hi' : Int64.ofNat i = Int64.ofNat n := hdl ▸ hi
    have hseg : Steps μ (.app (ffStepG ap el) (.loc a)) μ (.lit (.long (Int64.ofNat j))) := by
      apply Steps.step ffStepG_call
      stps
      exact .refl
    have hid : i = n := by omega
    subst hid
    cases hseg.past_stuck h' hstuck with
    | refl =>
      exact ⟨fun _ hq => (Value.lit.no_fault hq).elim, fun _ => ⟨t, dcs, by rw [hj], hmys, hdl,
        fun k hk => by
          obtain ⟨c, v, h1, _, h2⟩ := htag k hk
          exact ⟨c, v, h1, h2⟩⟩⟩
    | step hs _ => exact (Value.lit.no_step hs).elim
  obtain ⟨k', rfl⟩ : ∃ k', k = k' + 1 := ⟨k - 1, by omega⟩
  have hne : ¬ Int64.ofNat i = Int64.ofNat dcs.length := by
    intro h
    have := int64_ofNat_inj hi63 (by omega) h
    omega
  have hne' : ¬ Int64.ofNat i = Int64.ofNat n := hdl ▸ hne
  have hblank : nth? dcs i = some none := hfill.2 i (Nat.le_refl _) (by omega)
  rw [← hin] at hblank
  have hlit : (Term.lit (.long (Int64.ofNat i))).Clean T := trivial
  -- up to the call of `element`
  have hseg1 : ∃ μc c, Steps μ (.app (ffStepG ap el) (.loc a)) μc
        (.let_ (.app ap (.argCons ".f0" f (.argCons ".f1" (.app el (.loc c)) .recNil)))
          (ffBody ap el a)) ∧ Framed T μc ∧ ¬ T c ∧
      (∀ l o, nth? μ l = some o → nth? μc l = some o) := by
    refine ⟨?st, ?cb, ?run, ?fr, ?nc, ?keep⟩
    case run =>
      apply Steps.step ffStepG_call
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
  obtain ⟨μc, c0, hseg1, hfrc, hnc, keep0⟩ := hseg1
  obtain ⟨S1, hok1, ht1⟩ := hseg1.preserves hok ht
  have EC1 := (EvalCtx.let_ (ffBody ap el a)).comp
    ((EvalCtx.appR hap).comp ((EvalCtx.argConsR ".f0" hfv).comp (EvalCtx.argConsL ".f1" .recNil)))
  rcases foreign_call EC1 hfrc (t0 := .app el (.loc c0)) ⟨Code.clean_any el T, hnc⟩ hok1 ht1
      (hseg1.past_stuck h' hstuck) hstuck with ⟨q0, hq0, hff⟩ | ⟨μv1, w1, Sv1, hw1, _, hrest1,
        hw1c, hfrv1, heq1, hokv1, htv1⟩
  · exact ⟨fun q hq => by rw [← hq0.kind_unique hq]; exact hff mys hTm,
      fun hv => (hv.no_fault hq0).elim⟩
  have keep1 : ∀ l o, T l → nth? μ l = some o → nth? μv1 l = some o :=
    fun l o hT h => by rw [heq1 l hT]; exact keep0 l o h
  -- up to the call of `apply`
  have hseg2 : ∃ μc c, Steps μv1
        (.let_ (.app ap (.argCons ".f0" f (.argCons ".f1" w1 .recNil))) (ffBody ap el a)) μc
        (.let_ (.app ap (.loc c)) (ffBody ap el a)) ∧ Framed T μc ∧ ¬ T c ∧
      (∀ l o, nth? μv1 l = some o → nth? μc l = some o) := by
    refine ⟨?stB, ?cbB, ?runB, ?frB, ?ncB, ?keepB⟩
    case runB =>
      stps
      exact .refl
    case keepB => intro l o h; sto
    all_goals
      have h1 := hfrv1.push (o := .record [] []) CellsClean.nil
      have h2 := h1.push (o := .record [".f1"] [some w1]) (CellsClean.cons_some hw1c .nil)
      have h3 := Framed.append h2 (o := .record [".f0", ".f1"] [some f, some w1])
        (CellsClean.cons_some hfc (.cons_some hw1c .nil))
    case frB => exact h3.1
    case ncB => exact h3.2.1
  obtain ⟨μc2, c2, hseg2, hfrc2, hnc2, keepc2⟩ := hseg2
  obtain ⟨S2, hok2, ht2⟩ := hseg2.preserves hokv1 htv1
  rcases foreign_call (EvalCtx.let_ (ffBody ap el a)) hfrc2 (t0 := .app ap (.loc c2))
      ⟨Code.clean_any ap T, hnc2⟩ hok2 ht2 (hseg2.past_stuck hrest1 hstuck) hstuck with
    ⟨q0, hq0, hff⟩ | ⟨μv, w, Sv, hw, _, hrest2, _, hfrv, heq2, hokv, htv⟩
  · exact ⟨fun q hq => by rw [← hq0.kind_unique hq]; exact hff mys hTm,
      fun hv => (hv.no_fault hq0).elim⟩
  have keep2 : ∀ l o, T l → nth? μ l = some o → nth? μv l = some o :=
    fun l o hT h => by rw [heq2 l hT]; exact keepc2 l o (keep1 l o hT h)
  -- what came back is an answer: a variant with one of the two constructors
  have htv0 := htv
  cases htv with
  | let_ hwB hbody =>
  obtain ⟨A0, A1, rfl⟩ := ffBody_variant hbody
  obtain ⟨p, b, pv, rfl, hpv⟩ := answer_tag hokv hw hwB
  have hav := keep2 a _ hTa ha
  have hmv := keep2 mys _ hTm hmys
  have ham : a ≠ mys := ne_of_obj hav hmv (fun e => by cases e)
  have hpm : p ≠ mys := ne_of_obj hpv hmv (fun e => by cases e)
  have hseg3 : Steps μv (.let_ (.loc p) (ffBody ap el a)) μv
      (.let_ (.aset .checked (.loc mys) (.lit (.long (Int64.ofNat i))) (.loc p))
        (ffRest ap el a)) := by
    unfold ffBody
    stps
    exact .refl
  obtain ⟨S3, hok3, ht3⟩ := hseg3.preserves hokv htv0
  obtain ⟨μ1, c, v1, hext, hc1, hcle, hwr⟩ := write_blank_var hok3 ht3 hmv hi0 hblank hpv
  have hcm : c ≠ mys := ne_of_obj hc1 (hext.nth hmv) (fun e => by cases e)
  have hcl := (hokv.closed hav : CellsClean _ _)
  have hnew : nth? (setNth dcs (Int64.ofNat i).toInt.toNat (some (.loc c)))
      (Int64.ofNat i).toInt.toNat = some (some (.loc c)) :=
    nth?_setNth_eq dcs _ _ (by omega)
  have htag' : ∀ (b' : Bool) (μ2 : Store),
      Ext (setCell μ1 mys (Int64.ofNat i).toInt.toNat (some (.loc c))) μ2 → c < μ2.length →
      tagName b' = tagName b →
      TaggedT (fun l => T l ∨ (μv.length ≤ l ∧ l < μ2.length)) μ2
        (setNth dcs (Int64.ofNat i).toInt.toNat (some (.loc c))) (setTag t i b') (i + 1) := by
    intro b' μ2 hext2 hclt hbb k hk
    by_cases hki : k = i
    · subst hki
      refine ⟨c, v1, by rw [hin]; exact nth?_setNth_eq dcs k _ (by omega), .inr ⟨hcle, hclt⟩,
        hext2.nth ?_⟩
      rw [nth?_setCell_ne hcm, setTag_eq, hbb]
      exact hc1
    · obtain ⟨c0', v0, h1, hT0, h2⟩ := htag k (by omega)
      have h2v := keep2 c0' _ hT0 h2
      refine ⟨c0', v0, by rw [hin, nth?_setNth_ne _ _ _ _ hki]; exact h1, .inl hT0, hext2.nth ?_⟩
      rw [nth?_setCell_ne (ne_of_obj h2v hmv (fun e => by cases e)), setTag_ne t b' hki]
      exact hext.nth h2v
  cases b with
  | false =>
    have hp1 : nth? μ1 c = some (.variant ".f0" v1) := hc1
    have hseg4 : ∃ μ2 a2, Steps μv
          (.let_ (.aset .checked (.loc mys) (.lit (.long (Int64.ofNat i))) (.loc p))
            (ffRest ap el a))
          μ2 (.app (ffStepG ap el) (.loc a2)) ∧
        nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
          [some f, some xv, some (.lit (.long (Int64.ofNat i + Int32.toInt64 1))), some (.loc mys),
            some (.lit (.long (Int64.ofNat j)))]) ∧
        nth? μ2 mys = some (.array (setNth dcs (Int64.ofNat i).toInt.toNat (some (.loc c)))) ∧
        Ext (setCell μ1 mys (Int64.ofNat i).toInt.toNat (some (.loc c))) μ2 ∧
        μv.length ≤ a2 ∧ a2 < μ2.length := by
      refine ⟨?storeF, ?argsF, ?runF, ?g1F, ?g2F, ?g4F, ?g5F, ?g6F⟩
      case runF =>
        apply Steps.step hwr
        unfold ffRest
        stps
        call
        stps
        exact .refl
      case g1F => sto
      case g2F => sto
      case g4F => grows
      case g5F =>
        have := hext.length_le
        simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
        omega
      case g6F =>
        simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
        omega
    obtain ⟨μ2, a2, hseg4, ha2, hmys2, hext2, hale, halt⟩ := hseg4
    obtain ⟨S4, hok4, ht4⟩ := hseg4.preserves hok3 ht3
    have hfr2 := Framed.mark_written hfrv hokv hTm hext hext2
    rw [← int64_ofNat_succ] at ha2
    exact ffStepG_stops hn k' (i + 1) (j) _ μ2 a2 S4 A f xv
      (setNth dcs (Int64.ofNat i).toInt.toNat (some (.loc c))) (setTag t i false) ha2
      hmys2 (by rw [length_setNth]; exact hdl) (by omega)
      (by rw [hin]; exact hfill.set (by omega) _)
      (htag' _ μ2 hext2 (nth?_lt _ _ _ (hext2.nth (by rw [nth?_setCell_ne hcm]; exact hc1))) rfl)
      (by rw [cnt_setTag, hj]; simp) hfr2 (.inl hTm) (.inr ⟨hale, halt⟩)
      (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f (hcl f List.mem_cons_self)))
      (Term.Clean.or xv hxc (Term.Clean.mono (fun _ h => h.1) xv
        (hcl xv (List.mem_cons_of_mem _ List.mem_cons_self)))) hfv hxv
      hok4 ht4 μ' e' ((hseg3.trans hseg4).past_stuck hrest2 hstuck) hstuck
  | true =>
    have hp1 : nth? μ1 c = some (.variant ".f1" v1) := hc1
    have hseg4 : ∃ μ2 a2, Steps μv
          (.let_ (.aset .checked (.loc mys) (.lit (.long (Int64.ofNat i))) (.loc p))
            (ffRest ap el a))
          μ2 (.app (ffStepG ap el) (.loc a2)) ∧
        nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
          [some f, some xv, some (.lit (.long (Int64.ofNat i + Int32.toInt64 1))), some (.loc mys),
            some (.lit (.long (Int64.ofNat j + Int32.toInt64 1)))]) ∧
        nth? μ2 mys = some (.array (setNth dcs (Int64.ofNat i).toInt.toNat (some (.loc c)))) ∧
        Ext (setCell μ1 mys (Int64.ofNat i).toInt.toNat (some (.loc c))) μ2 ∧
        μv.length ≤ a2 ∧ a2 < μ2.length := by
      refine ⟨?storeT, ?argsT, ?runT, ?g1T, ?g2T, ?g4T, ?g5T, ?g6T⟩
      case runT =>
        apply Steps.step hwr
        unfold ffRest
        stps
        call
        stps
        call
        stps
        exact .refl
      case g1T => sto
      case g2T => sto
      case g4T => grows
      case g5T =>
        have := hext.length_le
        simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
        omega
      case g6T =>
        simp only [List.length_append, List.length_cons, List.length_nil, length_setCell]
        omega
    obtain ⟨μ2, a2, hseg4, ha2, hmys2, hext2, hale, halt⟩ := hseg4
    obtain ⟨S4, hok4, ht4⟩ := hseg4.preserves hok3 ht3
    have hfr2 := Framed.mark_written hfrv hokv hTm hext hext2
    rw [← int64_ofNat_succ, ← int64_ofNat_succ] at ha2
    exact ffStepG_stops hn k' (i + 1) (j + 1) _ μ2 a2 S4 A f xv
      (setNth dcs (Int64.ofNat i).toInt.toNat (some (.loc c))) (setTag t i true) ha2
      hmys2 (by rw [length_setNth]; exact hdl) (by omega)
      (by rw [hin]; exact hfill.set (by omega) _)
      (htag' _ μ2 hext2 (nth?_lt _ _ _ (hext2.nth (by rw [nth?_setCell_ne hcm]; exact hc1))) rfl)
      (by rw [cnt_setTag, hj]; simp) hfr2 (.inl hTm) (.inr ⟨hale, halt⟩)
      (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f (hcl f List.mem_cons_self)))
      (Term.Clean.or xv hxc (Term.Clean.mono (fun _ h => h.1) xv
        (hcl xv (List.mem_cons_of_mem _ List.mem_cons_self)))) hfv hxv
      hok4 ht4 μ' e' ((hseg3.trans hseg4).past_stuck hrest2 hstuck) hstuck
termination_by k

/-- `ffilterMMap` at arrays, with `ap` for `apply` and `el` for `element`. -/
def ffilterMMapG (ap el : Term) : Term :=
  .fixfn (.let_ (.anew (.alen (.proj (.var 0) ".f1")))
    (.let_ (.app (ffStepG ap el)
        (.argCons ".f0" (.proj (.var 1) ".f0")
          (.argCons ".f1" (.proj (.var 1) ".f1")
            (.argCons ".f2" (.lit (.long 0))
              (.argCons ".f3" (.var 0)
                (.argCons ".f4" (.lit (.long 0))
                  .recNil))))))
      (.app selectJustFn
        (.argCons ".f0" (.var 1)
          (.argCons ".f1" (.lit (.long 0))
            (.argCons ".f2" (.anew (.var 0))
              (.argCons ".f3" (.lit (.long 0))
                .recNil)))))))

theorem ffilterMMapG_call {ap el : Term} [Code ap] [Code el] {μ : Store} {a : Nat} :
    Step μ (.app (ffilterMMapG ap el) (.loc a)) μ
  (.let_ (.anew (.alen (.proj (.loc a) ".f1")))
    (.let_ (.app (ffStepG ap el)
        (.argCons ".f0" (.proj (.loc a) ".f0")
          (.argCons ".f1" (.proj (.loc a) ".f1")
            (.argCons ".f2" (.lit (.long 0))
              (.argCons ".f3" (.var 0)
                (.argCons ".f4" (.lit (.long 0))
                  .recNil))))))
      (.app selectJustFn
        (.argCons ".f0" (.var 1)
          (.argCons ".f1" (.lit (.long 0))
            (.argCons ".f2" (.anew (.var 0))
              (.argCons ".f3" (.lit (.long 0))
                .recNil))))))) := by
  have h : Step μ (.app (ffilterMMapG ap el) (.loc a)) μ _ := Step.betaFix (b := _) .loc
  simp only [unfolds] at h
  exact h

set_option maxHeartbeats 8000000 in
/--
`ffilterMMap(f, xs)`, for `xs` an array and any `apply` and `element`. Every
run of it that has stopped is at a new array with every cell written, or is
about to fail in `apply` or `element`, which cannot reach the array the loop
is filling.
-/
theorem ffilterMMapG_stops {ap el : Term} [Code ap] [Code el] {f : Term} {μ : Store}
    {a xs : Nat} {scs : Cells} {S : Ctx} {A : Ty}
    (hfv : Value f) (ha : nth? μ a = some (.record [".f0", ".f1"] [some f, some (.loc xs)]))
    (hxs : nth? μ xs = some (.array scs)) (hlt : scs.length < 2 ^ 63)
    (hok : StoreOk S μ) (ht : HasType S [] (.app (ffilterMMapG ap el) (.loc a)) A) :
    ∀ (μ' : Store) (e' : Term), Steps μ (.app (ffilterMMapG ap el) (.loc a)) μ' e' → Stuck μ' e' →
      (∀ q, Fault q μ' e' → ∃ r, ForeignFault r q) ∧
      (Value e' → ∃ r cs, e' = .loc r ∧ μ.length < r ∧ nth? μ' r = some (.array cs) ∧
        Written cs) := by
  intro μ' e' h' hstuck
  obtain ⟨hL0, hLn⟩ := int64_ofNat_toInt hlt
  have hxlt := nth?_lt _ _ _ hxs
  have halt := nth?_lt _ _ _ ha
  have hsegA : ∃ μ2 a2, Steps μ (.app (ffilterMMapG ap el) (.loc a)) μ2
        (.let_ (.app (ffStepG ap el) (.loc a2)) (selCall μ.length)) ∧
      nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
        [some f, some (.loc xs), some (.lit (.long (Int64.ofNat 0))), some (.loc μ.length),
          some (.lit (.long (Int64.ofNat 0)))]) ∧
      nth? μ2 μ.length = some (.array (List.replicate (Int64.ofNat scs.length).toInt.toNat none)) ∧
      (∀ l, l < μ.length → nth? μ2 l = nth? μ l) ∧ μ.length < a2 ∧ a2 < μ2.length := by
    refine ⟨?store, ?args, ?run, ?g1, ?g2, ?g4, ?g5, ?g6⟩
    case run =>
      apply Steps.step ffilterMMapG_call
      stps
      exact .refl
    case g1 => sto
    case g2 => sto
    case g4 => exact fun l hl => Ext.nth_eq (by grows) hl
    case g5 => simp only [List.length_append, List.length_cons, List.length_nil]; omega
    case g6 => simp only [List.length_append, List.length_cons, List.length_nil]; omega
  obtain ⟨μ2, a2, hsegA, ha2, hmys2, hsame, hlo, hhi⟩ := hsegA
  obtain ⟨S2, hok2, ht2⟩ := hsegA.preserves hok ht
  obtain ⟨A0, ht0⟩ := (EvalCtx.let_ (selCall μ.length)).typed ht2
  have hfr := Framed.mark (μ2 := μ2) (Framed.none μ) hok (by omega) (fun l hl _ => hsame l hl)
  have hfcl : f.Clean (fun l => μ.length ≤ l) :=
    (hok.closed ha : CellsClean _ _) f List.mem_cons_self
  have loop := ffStepG_stops (ap := ap) (el := el) (mys := μ.length) hlt scs.length 0 0 _
    μ2 a2 S2 A0 f (.loc xs) (List.replicate (Int64.ofNat scs.length).toInt.toNat none)
    (fun _ => false) ha2 hmys2 (by rw [List.length_replicate, hLn]) (by omega) (FilledTo.new _)
    (fun k hk => absurd hk (Nat.not_lt_zero k)) rfl hfr (.inr ⟨Nat.le_refl _, by omega⟩)
    (.inr ⟨by omega, hhi⟩)
    (Term.Clean.mono (fun _ h => h.elim False.elim (fun h => h.1)) f hfcl)
    (fun h => h.elim id (fun h => Nat.not_le.mpr hxlt h.1)) hfv .loc hok2 ht0
  rcases ctx_call (EvalCtx.let_ (selCall μ.length)) hok2 ht2 (hsegA.past_stuck h' hstuck) hstuck
    with ⟨q0, ts, hsteps, hq0, hqu⟩ | ⟨μv, w, hw, hsteps, hrest⟩
  · exact ⟨fun q hq => by
        rw [← hqu.kind_unique hq]
        exact ⟨_, (loop μ' ts hsteps hq0.stuck).1 q0 hq0⟩,
      fun hv => (hv.no_fault hqu).elim⟩
  · obtain ⟨t, dcs, rfl, hmv, hdl, htag⟩ := (loop μv _ hsteps hw.stuck).2 hw
    obtain ⟨Sv, hokv, htv⟩ := (Steps.let_ (b := selCall μ.length) hsteps).preserves hok2 ht2
    have hN63 : cnt t scs.length < 2 ^ 63 := by have := cnt_le t scs.length; omega
    obtain ⟨hN0, hNn⟩ := int64_ofNat_toInt hN63
    have hmlt := nth?_lt _ _ _ hmv
    have hsegB : ∃ μ3 a3, Steps μv
          (.let_ (.lit (.long (Int64.ofNat (cnt t scs.length)))) (selCall μ.length)) μ3
          (.app selectJustFn (.loc a3)) ∧
        nth? μ3 a3 = some (.record [".f0", ".f1", ".f2", ".f3"]
          [some (.loc μ.length), some (.lit (.long (Int64.ofNat 0))), some (.loc μv.length),
            some (.lit (.long (Int64.ofNat 0)))]) ∧
        nth? μ3 μv.length = some (.array
          (List.replicate (Int64.ofNat (cnt t scs.length)).toInt.toNat none)) ∧
        Ext μv μ3 := by
      refine ⟨?storeB, ?argsB, ?runB, ?g1B, ?g2B, ?g3B⟩
      case runB =>
        unfold selCall
        stps
        exact .refl
      case g1B => sto
      case g2B => sto
      case g3B => grows
    obtain ⟨μ3, a3, hsegB, ha3, hys3, hext3⟩ := hsegB
    obtain ⟨S3, hok3, ht3⟩ := hsegB.preserves hokv htv
    rw [hNn] at hys3
    obtain ⟨μ4, cs', hrun, hr, hwr⟩ := selectJust_fills (mys := μ.length) (ys := μv.length)
      (t := t) hlt (Nat.ne_of_lt hmlt) scs.length 0 0 μ3 a3 S3 A dcs
      (List.replicate (cnt t scs.length) none) ha3 (hext3.nth hmv) hdl (htag.ext hext3) hys3
      List.length_replicate rfl (FilledTo.new _) (by omega) hok3 ht3
    cases (hsegB.trans hrun).past_stuck hrest hstuck with
    | refl =>
      exact ⟨fun _ hq => (Value.loc.no_fault hq).elim, fun _ => ⟨_, cs', rfl, hmlt, hr, hwr⟩⟩
    | step hs _ => exact (Value.loc.no_step hs).elim

end HobbesCore
