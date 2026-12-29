/-
The boot scripts' loops that fill a new fixed-length array (`zstorage.hob`):
`fixedRange`, the array `[0, 1, .., n-1]` at the type `[:long|n:]`, and `fmap`
over a fixed-length array. A fixed-length array's length is in its type, so
there is nothing to size: `newPrim()` makes one with no cell written, and what
is shown is that the loop writes every cell before the array is returned.
-/
import HobbesCore.FillMapRange

namespace HobbesCore

/-- Writing a cell of a fixed-length array changes that cell. -/
theorem nth?_setCell_farray {μ : Store} {l k : Nat} {cs : Cells} {c : Option Term}
    (hl : nth? μ l = some (.farray cs)) :
    nth? (setCell μ l k c) l = some (.farray (setNth cs k c)) := by
  simp only [setCell, hl]
  exact nth?_setNth_eq μ l _ (nth?_lt _ _ _ hl)

macro_rules | `(tactic| sto) => `(tactic| (apply nth?_setCell_farray; sto))

macro_rules | `(tactic| step1) => `(tactic| first
  | exact Step.newFarray
  | (apply Step.flength; sto)
  | (apply Step.fread; sto; assumption; assumption)
  | (apply Step.fwrite; val; sto; assumption; assumption; cpy)
  | (apply Step.flen; step1)
  | (apply Step.fidxL; step1) | (apply Step.fidxR; val; step1)
  | (apply Step.fsetA; step1) | (apply Step.fsetI; val; step1)
  | (apply Step.fsetV; val; val; step1))

macro_rules | `(tactic| stepb) => `(tactic| first
  | (apply Step.flen; stepb)
  | (apply Step.fidxL; stepb) | (apply Step.fidxR; val; stepb)
  | (apply Step.fsetA; stepb) | (apply Step.fsetI; val; stepb)
  | (apply Step.fsetV; val; val; stepb))

macro_rules | `(tactic| stepl) => `(tactic| first
  | (apply Step.flen; stepl)
  | (apply Step.fidxL; stepl) | (apply Step.fidxR; val; stepl)
  | (apply Step.fsetA; stepl) | (apply Step.fsetI; val; stepl)
  | (apply Step.fsetV; val; val; stepl))

/-!
## `fixedRange`

    initFixedRange ns i = if (i == salength(ns)) then ns else
      do { saelem(ns,i) <- i; return initFixedRange(ns, i+1L) }
    fixedRange = initFixedRange(newPrim(), 0L)
-/

def initFixedRangeFn : Term :=
  .fixfn (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f1") (.flen (.proj (.var 0) ".f0")))
    (.proj (.var 0) ".f0")
    (.let_ (.fset .checked (.proj (.var 0) ".f0") (.proj (.var 0) ".f1") (.proj (.var 0) ".f1"))
      (.app (.var 2)
        (.argCons ".f0" (.proj (.var 1) ".f0")
          (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.var 1) ".f1") (.lit (.long 1)))
            .recNil)))))

@[unfolds] theorem initFixedRangeFn_subst (σ : Nat → Term) : initFixedRangeFn.subst σ = initFixedRangeFn := rfl

@[unfolds] theorem initFixedRangeFn_rename (ξ : Nat → Nat) : initFixedRangeFn.rename ξ = initFixedRangeFn := rfl

theorem initFixedRangeFn_call {μ : Store} {a : Nat} : Step μ (.app initFixedRangeFn (.loc a)) μ
  (.ite (.op2 (.cmp .eq .long) (.proj (.loc a) ".f1") (.flen (.proj (.loc a) ".f0")))
    (.proj (.loc a) ".f0")
    (.let_ (.fset .checked (.proj (.loc a) ".f0") (.proj (.loc a) ".f1") (.proj (.loc a) ".f1"))
      (.app initFixedRangeFn
        (.argCons ".f0" (.proj (.loc a) ".f0")
          (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.loc a) ".f1") (.lit (.long 1)))
            .recNil))))) :=
  Step.betaFix .loc


set_option maxHeartbeats 2000000 in
/--
`initFixedRange(ns, i)` runs to `ns` with every cell written, when the cells
below `i` are written already and nothing has been written to the rest.
-/
theorem initFixedRange_fills {r : Nat} :
    ∀ (k i : Nat) (μ : Store) (a : Nat) (cs : Cells),
      nth? μ a = some (.record [".f0", ".f1"]
        [some (.loc r), some (.lit (.long (Int64.ofNat i)))]) →
      nth? μ r = some (.farray cs) → i + k = cs.length → cs.length < 2 ^ 63 → FilledTo i cs →
      Reaches μ (.app initFixedRangeFn (.loc a)) (fun μ' e' => e' = .loc r ∧
        ∃ cs', nth? μ' r = some (.farray cs') ∧ cs'.length = cs.length ∧ Written cs')
  | 0, i, μ, a, cs, ha, hr, hik, hlt, hf => by
    have hi : i = cs.length := by omega
    subst hi
    apply Reaches.step initFixedRangeFn_call
    adv
    exact Reaches.done ⟨rfl, cs, hr, rfl, hf.written⟩
  | k + 1, i, μ, a, cs, ha, hr, hik, hlt, hf => by
    have hi63 : i < 2 ^ 63 := by omega
    obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
    have hne : ¬ Int64.ofNat i = Int64.ofNat cs.length := by
      intro h
      have := int64_ofNat_inj hi63 hlt h
      omega
    have hblank : nth? cs i = some none := hf.2 i (Nat.le_refl _) (by omega)
    rw [← hin] at hblank
    have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
    apply Reaches.step initFixedRangeFn_call
    adv
    refine (initFixedRange_fills (r := r) k (i + 1) _ _
      (setNth cs (Int64.ofNat i).toInt.toNat (some (.lit (.long (Int64.ofNat i))))) ?_ ?_ ?_ ?_ ?_).imp ?_
    · rw [int64_ofNat_succ']; sto
    · sto
    · rw [length_setNth]; omega
    · rw [length_setNth]; exact hlt
    · rw [hin]; exact hf.set (by omega) _
    · intro μ' e' hq
      obtain ⟨rfl, cs', h1, h2, h3⟩ := hq
      exact ⟨rfl, cs', h1, by rw [h2, length_setNth], h3⟩

/-- `fixedRange` at the type `[:long|n:]`, as the compiler writes it out. -/
def fixedRangeTm (n : Nat) : Term :=
  .app initFixedRangeFn
    (.argCons ".f0" (.let_ (.lit .unit) (.fnew n))
      (.argCons ".f1" (.lit (.long 0))
        .recNil))

set_option maxHeartbeats 2000000 in
/-- `fixedRange` runs to a new fixed-length array of `n` cells with every cell written. -/
theorem fixedRange_fills {μ : Store} {n : Nat} (hn : n < 2 ^ 63) :
    Reaches μ (fixedRangeTm n) (fun μ' e' => ∃ r cs, e' = .loc r ∧
      nth? μ' r = some (.farray cs) ∧ cs.length = n ∧ Written cs) := by
  unfold fixedRangeTm
  adv
  refine (initFixedRange_fills (r := μ.length) n 0 _ _ (List.replicate n none) ?_ ?_ ?_ ?_
    (FilledTo.new n)).imp ?_
  · sto
  · sto
  · rw [List.length_replicate]; omega
  · rw [List.length_replicate]; exact hn
  · intro μ' e' hq
    obtain ⟨rfl, cs', h1, h2, h3⟩ := hq
    exact ⟨_, cs', rfl, h1, by rw [h2, List.length_replicate], h3⟩

/-- So no run of `fixedRange` is ever about to fail. -/
theorem fixedRange_never_fails {S : Ctx} {T : Ty} {μ μ' : Store} {n : Nat} {e : Term}
    {q : FaultKind} (hok : StoreOk S μ) (ht : HasType S [] (fixedRangeTm n) T) (hn : n < 2 ^ 63)
    (h : Steps μ (fixedRangeTm n) μ' e) : ¬ Fault q μ' e := by
  obtain ⟨_, _, hrun, _, _, rfl, _⟩ := fixedRange_fills hn S T hok ht
  exact hrun.never_fails .loc h

/-!
## `fmap` over a fixed-length array

    fixedArrMap f i xs rs = if (i == salength(xs)) then rs else
      do { saelem(rs,i) <- apply(f, saelem(xs,i)); return fixedArrMap(f, i+1L, xs, rs) }
    fmap f xs = fixedArrMap(f, 0L, xs, newPrim()::[:r|n:])

As `fmap` over an array (`FillForeign.lean`), `apply` is whatever code the
instance in use has, and is given `f`. One thing is asked of `f` here that is
not asked there: that it cannot reach `xs`. A fixed-length array is held in
place by whatever holds it, so code that can reach its holder can store
another over it, one with cells that were never written; the loop reads `xs`
itself, and what it reads has to be there.
-/

theorem StoreOk.farrCell {S : Ctx} {μ : Store} {l k : Nat} {cs : Cells} {v : Term}
    (hok : StoreOk S μ) (hl : nth? μ l = some (.farray cs)) (hk : nth? cs k = some (some v)) :
    Value v ∧ ∃ A, HasType S [] v A := by
  obtain ⟨T, hT⟩ : ∃ T, lookup S l = some T := by
    rw [lookup_eq_nth?]; exact nth?_of_lt S l (by rw [← hok.1]; exact nth?_lt _ _ _ hl)
  cases hok.2 _ _ _ hl hT with
  | farray _ h => exact h.writtenCell hk

theorem EvalCtx.fsetV {k : Bounds} {a i : Term} (ha : Value a) (hi : Value i) :
    EvalCtx (fun t => .fset k a i t) :=
  ⟨.fsetV ha hi, .fsetV ha hi, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩

/--
Where a loop that fills the new fixed-length array `r` has stopped: about to
fail in code that is not the loop's and could not reach `r`, or at `r` with
every cell written.
-/
def FixedFillsOrForeign (r : Nat) (μ' : Store) (u : Term) : Prop :=
  (∀ q, Fault q μ' u → ForeignFault r q) ∧
  (Value u → u = .loc r ∧ ∃ cs, nth? μ' r = some (.farray cs) ∧ Written cs)

theorem FixedFillsOrForeign.of_fault {r : Nat} {μ' : Store} {u : Term} {q0 : FaultKind}
    (hq0 : Fault q0 μ' u) (hf : ForeignFault r q0) : FixedFillsOrForeign r μ' u :=
  ⟨fun q hq => by rw [← hq0.kind_unique hq]; exact hf, fun hv => (hv.no_fault hq0).elim⟩

theorem FixedFillsOrForeign.of_value {r : Nat} {μ' : Store} {cs : Cells}
    (hr : nth? μ' r = some (.farray cs)) (hw : Written cs) : FixedFillsOrForeign r μ' (.loc r) :=
  ⟨fun _ hq => (Value.loc.no_fault hq).elim, fun _ => ⟨rfl, cs, hr, hw⟩⟩

/-- Writing a value of a type to a cell of a fixed-length array that nothing has been written to. -/
theorem fwrite_blank {μv : Store} {Sv : Ctx} {A : Ty} {w rest : Term} {ys : Nat} {i : Int64}
    {dcs : Cells} (hokv : StoreOk Sv μv)
    (htv : HasType Sv [] (.let_ (.fset .checked (.loc ys) (.lit (.long i)) w) rest) A)
    (hw : Value w) (hys : nth? μv ys = some (.farray dcs)) (hi0 : 0 ≤ i.toInt)
    (hblank : nth? dcs i.toInt.toNat = some none) :
    ∃ μ1 w', Ext μv μ1 ∧
      Step μv (.let_ (.fset .checked (.loc ys) (.lit (.long i)) w) rest)
        (setCell μ1 ys i.toInt.toNat (some w')) (.let_ (.lit .unit) rest) := by
  obtain ⟨B, hwB⟩ : ∃ B, HasType Sv [] w B := by
    cases htv with
    | let_ he _ => cases he with
      | fset _ _ hv => exact ⟨_, hv⟩
  obtain ⟨μ1, w', hcopy, hext⟩ := copy_blank hokv hw hwB
  exact ⟨μ1, w', hext, .let_ (.fwrite hw hys hi0 hblank hcopy)⟩

/-- `fixedArrMap`, with `ap` for `apply`. -/
def fixedArrMapG (ap : Term) : Term :=
  .fixfn (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f1") (.flen (.proj (.var 0) ".f2")))
    (.proj (.var 0) ".f3")
    (.let_ (.fset .checked (.proj (.var 0) ".f3") (.proj (.var 0) ".f1") (.app ap
          (.argCons ".f0" (.proj (.var 0) ".f0")
            (.argCons ".f1" (.fidx .checked (.proj (.var 0) ".f2") (.proj (.var 0) ".f1"))
              .recNil))))
      (.app (.var 2)
        (.argCons ".f0" (.proj (.var 1) ".f0")
          (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.var 1) ".f1") (.lit (.long 1)))
            (.argCons ".f2" (.proj (.var 1) ".f2")
              (.argCons ".f3" (.proj (.var 1) ".f3")
                .recNil)))))))

instance (ap : Term) [Code ap] : Code (fixedArrMapG ap) :=
  ⟨fun σ => by simp only [fixedArrMapG, unfolds], fun ξ => by simp only [fixedArrMapG, unfolds],
    by simp [fixedArrMapG, Term.Clean, Code.clean], .fixfn⟩

theorem fixedArrMapG_call {ap : Term} [Code ap] {μ : Store} {a : Nat} :
    Step μ (.app (fixedArrMapG ap) (.loc a)) μ
  (.ite (.op2 (.cmp .eq .long) (.proj (.loc a) ".f1") (.flen (.proj (.loc a) ".f2")))
    (.proj (.loc a) ".f3")
    (.let_ (.fset .checked (.proj (.loc a) ".f3") (.proj (.loc a) ".f1") (.app ap
          (.argCons ".f0" (.proj (.loc a) ".f0")
            (.argCons ".f1" (.fidx .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f1"))
              .recNil))))
      (.app (fixedArrMapG ap)
        (.argCons ".f0" (.proj (.loc a) ".f0")
          (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.loc a) ".f1") (.lit (.long 1)))
            (.argCons ".f2" (.proj (.loc a) ".f2")
              (.argCons ".f3" (.proj (.loc a) ".f3")
                .recNil))))))) := by
  have h : Step μ (.app (fixedArrMapG ap) (.loc a)) μ _ := Step.betaFix (b := _) .loc
  simp only [unfolds] at h
  exact h

/-- What `fixedArrMap` goes on to do once `saelem(rs,i) <- apply(f, saelem(xs,i))` is done. -/
def fixedRestG (ap : Term) (a : Nat) : Term :=
  .app (fixedArrMapG ap)
    (.argCons ".f0" (.proj (.loc a) ".f0")
      (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.loc a) ".f1") (.lit (.long 1)))
        (.argCons ".f2" (.proj (.loc a) ".f2")
          (.argCons ".f3" (.proj (.loc a) ".f3")
            .recNil))))

/-- `fixedArrMap` at `saelem(rs,i) <- t`. -/
def fixedAtG (ap : Term) (ys : Nat) (i : Int64) (a : Nat) (t : Term) : Term :=
  .let_ (.fset .checked (.loc ys) (.lit (.long i)) t) (fixedRestG ap a)

set_option maxHeartbeats 4000000 in
/--
`fixedArrMap(f, i, xs, ys)`, where `xs` has every cell written, the cells of
`ys` below `i` are written, nothing has been written to the rest, and `f`
names none of `xs`, `ys` and the loop's own arguments. Every run of it that
has stopped is at `ys` with every cell written, or is about to fail in `apply`.
-/
theorem fixedArrMapG_stops {ap : Term} [Code ap] {xs ys n : Nat} (hn : n < 2 ^ 63)
    (hxy : xs ≠ ys) :
    ∀ (k i : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty) (f : Term)
      (scs dcs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some (.lit (.long (Int64.ofNat i))), some (.loc xs), some (.loc ys)]) →
      nth? μ xs = some (.farray scs) → scs.length = n → Written scs → CellsClean T scs →
      nth? μ ys = some (.farray dcs) → dcs.length = n → i + k = n → FilledTo i dcs →
      Framed T μ → T ys → T xs → T a → f.Clean T → Value f →
      StoreOk S μ → HasType S [] (.app (fixedArrMapG ap) (.loc a)) A →
      ∀ (μ' : Store) (e' : Term), Steps μ (.app (fixedArrMapG ap) (.loc a)) μ' e' → Stuck μ' e' →
        FixedFillsOrForeign ys μ' e'
  | 0, i, T, μ, a, S, A, f, scs, dcs, ha, hxs, hsl, hsw, hsc, hys, hdl, hik, hfill, hfr, hTys,
      hTxs, hTa, hfc, hfv, hok, ht => by
    intro μ' e' h' hstuck
    have hi : Int64.ofNat i = Int64.ofNat scs.length := by
      have : i = n := by omega
      rw [hsl, this]
    have hseg : Steps μ (.app (fixedArrMapG ap) (.loc a)) μ (.loc ys) := by
      apply Steps.step fixedArrMapG_call
      stps
      exact .refl
    have hid : i = dcs.length := by omega
    subst hid
    cases hseg.past_stuck h' hstuck with
    | refl => exact .of_value hys hfill.written
    | step hs _ => exact (Value.loc.no_step hs).elim
  | k + 1, i, T, μ, a, S, A, f, scs, dcs, ha, hxs, hsl, hsw, hsc, hys, hdl, hik, hfill, hfr, hTys,
      hTxs, hTa, hfc, hfv, hok, ht => by
    intro μ' e' h' hstuck
    have hap : Value ap := Code.value
    have hi63 : i < 2 ^ 63 := by omega
    obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
    have hne : ¬ Int64.ofNat i = Int64.ofNat scs.length := by
      intro h
      have := int64_ofNat_inj hi63 (by omega) h
      omega
    have hne' : ¬ Int64.ofNat i = Int64.ofNat n := hsl ▸ hne
    obtain ⟨x, hcell⟩ := hsw i (by omega)
    have hblank : nth? dcs i = some none := hfill.2 i (Nat.le_refl _) (by omega)
    rw [← hin] at hcell hblank
    obtain ⟨hxv, _⟩ := hok.farrCell hxs hcell
    have hxc : x.Clean T := hsc x (nth?_mem _ _ _ hcell)
    have hay : a ≠ ys := ne_of_obj ha hys (fun e => by cases e)
    have hax : a ≠ xs := ne_of_obj ha hxs (fun e => by cases e)
    -- up to the call of `apply`
    have hseg1 : ∃ μc c, Steps μ (.app (fixedArrMapG ap) (.loc a)) μc
          (fixedAtG ap ys (Int64.ofNat i) a (.app ap (.loc c))) ∧ Framed T μc ∧ ¬ T c ∧
        nth? μc ys = some (.farray dcs) ∧ nth? μc xs = some (.farray scs) ∧
        nth? μc a = some (.record [".f0", ".f1", ".f2", ".f3"]
          [some f, some (.lit (.long (Int64.ofNat i))), some (.loc xs), some (.loc ys)]) := by
      refine ⟨?st, ?cb, ?run, ?fr, ?nc, ?g1, ?g2, ?g3⟩
      case run =>
        apply Steps.step fixedArrMapG_call
        stps
        exact .refl
      case g1 => sto
      case g2 => sto
      case g3 => sto
      all_goals
        have h1 := hfr.push (o := .record [] []) CellsClean.nil
        have h2 := h1.push (o := .record [".f1"] [some x]) (CellsClean.cons_some hxc .nil)
        have h3 := Framed.append h2 (o := .record [".f0", ".f1"] [some f, some x])
          (CellsClean.cons_some hfc (.cons_some hxc .nil))
      case fr => exact h3.1
      case nc => exact h3.2.1
    obtain ⟨μc, c, hseg1, hfrc, hnc, hysc, hxsc, hac⟩ := hseg1
    obtain ⟨S1, hok1, ht1⟩ := hseg1.preserves hok ht
    have EC := (EvalCtx.let_ (fixedRestG ap a)).comp
      (EvalCtx.fsetV (k := .checked) (a := .loc ys) (i := .lit (.long (Int64.ofNat i))) .loc .lit)
    rcases foreign_call EC hfrc (t0 := .app ap (.loc c)) ⟨Code.clean_any ap T, hnc⟩ hok1 ht1
        (hseg1.past_stuck h' hstuck) hstuck with ⟨q0, hq0, hff⟩ | ⟨μv, w, Sv, hw, _, hrest,
          _, hfrv, heq, hokv, htv⟩
    · exact .of_fault hq0 (hff ys hTys)
    have hysv : nth? μv ys = some (.farray dcs) := by rw [heq ys hTys]; exact hysc
    have hxsv : nth? μv xs = some (.farray scs) := by rw [heq xs hTxs]; exact hxsc
    have hav : nth? μv a = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some (.lit (.long (Int64.ofNat i))), some (.loc xs), some (.loc ys)]) := by
      rw [heq a hTa]; exact hac
    obtain ⟨μ1, w', hext, hwr⟩ := fwrite_blank hokv htv hw hysv hi0 hblank
    have hseg3 : ∃ μ2 a2, Steps μv (fixedAtG ap ys (Int64.ofNat i) a w) μ2
          (.app (fixedArrMapG ap) (.loc a2)) ∧
        nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3"]
          [some f, some (.lit (.long (Int64.ofNat i + 1))), some (.loc xs), some (.loc ys)]) ∧
        nth? μ2 ys = some (.farray (setNth dcs (Int64.ofNat i).toInt.toNat (some w'))) ∧
        nth? μ2 xs = some (.farray scs) ∧
        Ext (setCell μ1 ys (Int64.ofNat i).toInt.toNat (some w')) μ2 ∧
        μv.length ≤ a2 ∧ a2 < μ2.length := by
      refine ⟨?store2, ?args2, ?run2, ?g1C, ?g2C, ?g3C, ?g4C, ?g5C, ?g6C⟩
      case run2 =>
        apply Steps.step hwr
        unfold fixedRestG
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
    have hscl : CellsClean (fun l => μv.length ≤ l) scs := hokv.closed hxsv
    rw [← int64_ofNat_succ'] at ha2
    refine fixedArrMapG_stops hn hxy k (i + 1) _ μ2 a2 S3 A f scs
      (setNth dcs (Int64.ofNat i).toInt.toNat (some w')) ha2 hxs2 hsl hsw
      (CellsClean.or hsc (CellsClean.mono (fun _ h => h.1) hscl)) hys2
      (by rw [length_setNth]; exact hdl) (by omega) ?_ hfr2 (.inl hTys) (.inl hTxs)
      (.inr ⟨hale, halt⟩)
      (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl)) hfv
      hok3 ht3 μ' e' (hseg3.past_stuck hrest hstuck) hstuck
    rw [hin]; exact hfill.set (by omega) w'

/-- `fmap` at a fixed-length array of `n` elements, with `ap` for `apply`. -/
def fixedFmapG (ap : Term) (n : Nat) : Term :=
  .fixfn (.app (fixedArrMapG ap)
    (.argCons ".f0" (.proj (.var 0) ".f0")
      (.argCons ".f1" (.lit (.long 0))
        (.argCons ".f2" (.proj (.var 0) ".f1")
          (.argCons ".f3" (.let_ (.lit .unit) (.fnew n))
            .recNil)))))

theorem fixedFmapG_call {ap : Term} [Code ap] {n : Nat} {μ : Store} {a : Nat} :
    Step μ (.app (fixedFmapG ap n) (.loc a)) μ
  (.app (fixedArrMapG ap)
    (.argCons ".f0" (.proj (.loc a) ".f0")
      (.argCons ".f1" (.lit (.long 0))
        (.argCons ".f2" (.proj (.loc a) ".f1")
          (.argCons ".f3" (.let_ (.lit .unit) (.fnew n))
            .recNil))))) := by
  have h : Step μ (.app (fixedFmapG ap n) (.loc a)) μ _ := Step.betaFix (b := _) .loc
  simp only [unfolds] at h
  exact h

set_option maxHeartbeats 2000000 in
/--
`fmap(f, xs)` for `xs` a fixed-length array of `n` elements with every cell
written, and an `f` that cannot reach `xs`: there is a set `T` of addresses
with `xs` and the arguments in it that nothing outside it names, and neither
`f` nor an element of `xs` names one of them. Every run of it that has stopped
is at the new array with every cell written, or is about to fail in `apply`
or `f`, which could not reach the new array.
-/
theorem fixedFmapG_stops {ap : Term} [Code ap] {f : Term} {μ : Store} {a xs n : Nat}
    {scs : Cells} {S : Ctx} {A : Ty} {T : Nat → Prop} (hfv : Value f)
    (ha : nth? μ a = some (.record [".f0", ".f1"] [some f, some (.loc xs)]))
    (hxs : nth? μ xs = some (.farray scs)) (hsl : scs.length = n) (hsw : Written scs)
    (hn : n < 2 ^ 63)
    (hfr : Framed T μ) (hTxs : T xs) (hfc : f.Clean T) (hsc : CellsClean T scs)
    (hok : StoreOk S μ) (ht : HasType S [] (.app (fixedFmapG ap n) (.loc a)) A) :
    ∀ (μ' : Store) (e' : Term), Steps μ (.app (fixedFmapG ap n) (.loc a)) μ' e' → Stuck μ' e' →
      FixedFillsOrForeign μ.length μ' e' := by
  intro μ' e' h' hstuck
  have hxlt := nth?_lt _ _ _ hxs
  have halt := nth?_lt _ _ _ ha
  have hseg : ∃ μ2 a2, Steps μ (.app (fixedFmapG ap n) (.loc a)) μ2
        (.app (fixedArrMapG ap) (.loc a2)) ∧
      nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some (.lit (.long (Int64.ofNat 0))), some (.loc xs), some (.loc μ.length)]) ∧
      nth? μ2 μ.length = some (.farray (List.replicate n none)) ∧
      nth? μ2 xs = some (.farray scs) ∧
      Ext μ μ2 ∧ μ.length < a2 ∧ a2 < μ2.length := by
    refine ⟨?store, ?args, ?run, ?g1, ?g2, ?g3, ?g4, ?g5, ?g6⟩
    case run =>
      apply Steps.step fixedFmapG_call
      stps
      exact .refl
    case g1 => sto
    case g2 => sto
    case g3 => sto
    case g4 => grows
    case g5 => simp only [List.length_append, List.length_cons, List.length_nil]; omega
    case g6 => simp only [List.length_append, List.length_cons, List.length_nil]; omega
  obtain ⟨μ2, a2, hseg, ha2, hys2, hxs2, hext, hlo, hhi⟩ := hseg
  obtain ⟨S2, hok2, ht2⟩ := hseg.preserves hok ht
  have hfr2 := Framed.mark (μ2 := μ2) hfr hok hext.length_le (fun l hl _ => hext.nth_eq hl)
  have hfcl : f.Clean (fun l => μ.length ≤ l) :=
    (hok.closed ha : CellsClean _ _) f List.mem_cons_self
  have hscl : CellsClean (fun l => μ.length ≤ l) scs := hok.closed hxs
  exact fixedArrMapG_stops (n := n) hn (Nat.ne_of_lt hxlt) n 0 _ μ2 a2
    S2 A f scs (List.replicate n none)
    ha2 hxs2 hsl hsw (CellsClean.or hsc (CellsClean.mono (fun _ h => h.1) hscl)) hys2
    (by rw [List.length_replicate]) (by omega)
    (FilledTo.new _) hfr2 (.inr ⟨Nat.le_refl _, by omega⟩) (.inl hTxs) (.inr ⟨by omega, hhi⟩)
    (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl)) hfv
    hok2 ht2 μ' e' (hseg.past_stuck h' hstuck) hstuck

end HobbesCore
