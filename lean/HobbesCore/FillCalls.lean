/-
Loops of the boot scripts that call a function they were handed for each
element. The function can do anything: run for ever, stop with an error, or
write to whatever it can reach. What it cannot reach is the loop's new array,
because nothing it is given names the array (`Frame.lean`).

So what is shown of each loop is this, of every run of it that has stopped.
If the run is about to fail, the failure is one of a call of the function, in
a store where the function cannot reach the new array. And if the run is at a
value, the value is the new array with every cell written.
-/
import HobbesCore.Frame

namespace HobbesCore

/--
A call of `f`, in a store where it cannot reach the address `r`, has a run to
where it is about to fail in the way `q`.
-/
def CallFault (f : Term) (r : Nat) (q : FaultKind) : Prop :=
  ∃ (T : Nat → Prop) (μ0 μ' : Store) (v t : Term), T r ∧ Framed T μ0 ∧
    (Term.app f v).Clean T ∧ Value v ∧ Steps μ0 (.app f v) μ' t ∧ Fault q μ' t

/--
The write of what a call of `f` came back with, into a cell of an array the
call could not reach: the array is as it was, so the cell is still blank and
the write goes through.
-/
theorem write_after_call {T : Nat → Prop} {μc μv : Store} {S : Ctx} {A : Ty}
    {f v w rest : Term} {ys : Nat} {i : Int64} {dcs : Cells}
    (hfr : Framed T μc) (hcl : (Term.app f v).Clean T) (hTys : T ys)
    (hys : nth? μc ys = some (.array dcs)) (hi0 : 0 ≤ i.toInt)
    (hblank : nth? dcs i.toInt.toNat = some none) (hok : StoreOk S μc)
    (ht : HasType S [] (.let_ (.aset .checked (.loc ys) (.lit (.long i)) (.app f v)) rest) A)
    (hcb : Steps μc (.app f v) μv w) (hw : Value w) :
    ∃ Sv μ1 w', Framed T μv ∧ (∀ l, T l → nth? μv l = nth? μc l) ∧ StoreOk Sv μv ∧
      HasType Sv [] (.let_ (.aset .checked (.loc ys) (.lit (.long i)) w) rest) A ∧ Ext μv μ1 ∧
      Step μv (.let_ (.aset .checked (.loc ys) (.lit (.long i)) w) rest)
        (setCell μ1 ys i.toInt.toNat (some w')) (.let_ (.lit .unit) rest) := by
  obtain ⟨_, hfrv, heq⟩ := hcb.framed hcl hfr
  have hysv : nth? μv ys = some (.array dcs) := by rw [heq ys hTys]; exact hys
  obtain ⟨Sv, hokv, htv⟩ := ((Steps.asetV .loc .lit hcb).let_ (b := rest)).preserves hok ht
  obtain ⟨B, hwB⟩ : ∃ B, HasType Sv [] w B := by
    cases htv with
    | let_ he _ => cases he with
      | aset _ _ hv => exact ⟨_, hv⟩
  obtain ⟨μ1, w', hcopy, hext⟩ := copy_blank hokv hw hwB
  exact ⟨Sv, μ1, w', hfrv, heq, hokv, htv, hext, .let_ (.write hw hysv hi0 hblank hcopy)⟩

theorem Framed.push {T : Nat → Prop} {μ : Store} {o : Obj} (hf : Framed T μ) (ho : o.Clean T) :
    Framed T (μ ++ [o]) := (hf.append ho).1

/-- After that write and whatever the loop then allocates, everything new is marked too. -/
theorem Framed.mark_written {T : Nat → Prop} {S : Ctx} {μv μ1 μ2 : Store} {ys k : Nat}
    {c : Option Term} (hfr : Framed T μv) (hok : StoreOk S μv) (hTys : T ys) (hext : Ext μv μ1)
    (hext2 : Ext (HobbesCore.setCell μ1 ys k c) μ2) :
    Framed (fun l => T l ∨ (μv.length ≤ l ∧ l < μ2.length)) μ2 := by
  have h1 := hext.length_le
  have h2 := hext2.length_le
  rw [length_setCell] at h2
  refine Framed.mark hfr hok (Nat.le_trans h1 h2) (fun l hl hT => ?_)
  have hly : l ≠ ys := fun e => hT (e ▸ hTys)
  rw [hext2.nth_eq (by rw [length_setCell]; exact Nat.lt_of_lt_of_le hl h1),
    nth?_setCell_ne hly, hext.nth_eq hl]

/-!
## `map`

    amap f i ys xs = if (i == length(xs)) then ys else
      do { ys[i] <- f(xs[i]); return amap(f, i+1L, ys, xs) }
    map f xs = amap(f, 0L, newArray(length(xs)), xs)
-/

def amapFn : Term :=
  .fixfn (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f1") (.alen (.proj (.var 0) ".f3")))
    (.proj (.var 0) ".f2")
    (.let_ (.aset .checked (.proj (.var 0) ".f2") (.proj (.var 0) ".f1") (.app (.proj (.var 0) ".f0")
          (.argCons ".f0" (.aidx .checked (.proj (.var 0) ".f3") (.proj (.var 0) ".f1"))
            .recNil)))
      (.app (.var 2)
        (.argCons ".f0" (.proj (.var 1) ".f0")
          (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.var 1) ".f1") (.lit (.long 1)))
            (.argCons ".f2" (.proj (.var 1) ".f2")
              (.argCons ".f3" (.proj (.var 1) ".f3")
                .recNil)))))))

@[unfolds] theorem amapFn_subst (σ : Nat → Term) : amapFn.subst σ = amapFn := rfl

@[unfolds] theorem amapFn_rename (ξ : Nat → Nat) : amapFn.rename ξ = amapFn := rfl

theorem amapFn_call {μ : Store} {a : Nat} : Step μ (.app amapFn (.loc a)) μ
  (.ite (.op2 (.cmp .eq .long) (.proj (.loc a) ".f1") (.alen (.proj (.loc a) ".f3")))
    (.proj (.loc a) ".f2")
    (.let_ (.aset .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f1") (.app (.proj (.loc a) ".f0")
          (.argCons ".f0" (.aidx .checked (.proj (.loc a) ".f3") (.proj (.loc a) ".f1"))
            .recNil)))
      (.app amapFn
        (.argCons ".f0" (.proj (.loc a) ".f0")
          (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.loc a) ".f1") (.lit (.long 1)))
            (.argCons ".f2" (.proj (.loc a) ".f2")
              (.argCons ".f3" (.proj (.loc a) ".f3")
                .recNil))))))) :=
  Step.betaFix .loc

def mapFn : Term :=
  .fixfn (.app amapFn
    (.argCons ".f0" (.proj (.var 0) ".f0")
      (.argCons ".f1" (.lit (.long 0))
        (.argCons ".f2" (.anew (.alen (.proj (.var 0) ".f1")))
          (.argCons ".f3" (.proj (.var 0) ".f1")
            .recNil)))))

@[unfolds] theorem mapFn_subst (σ : Nat → Term) : mapFn.subst σ = mapFn := rfl

@[unfolds] theorem mapFn_rename (ξ : Nat → Nat) : mapFn.rename ξ = mapFn := rfl

theorem mapFn_call {μ : Store} {a : Nat} : Step μ (.app mapFn (.loc a)) μ
  (.app amapFn
    (.argCons ".f0" (.proj (.loc a) ".f0")
      (.argCons ".f1" (.lit (.long 0))
        (.argCons ".f2" (.anew (.alen (.proj (.loc a) ".f1")))
          (.argCons ".f3" (.proj (.loc a) ".f1")
            .recNil))))) :=
  Step.betaFix .loc


/-- What `amap` goes on to do once `ys[i] <- f(xs[i])` is done. -/
def amapRest (a : Nat) : Term :=
  .app amapFn
    (.argCons ".f0" (.proj (.loc a) ".f0")
      (.argCons ".f1" (.op2 (.arith .add .long) (.proj (.loc a) ".f1") (.lit (.long 1)))
        (.argCons ".f2" (.proj (.loc a) ".f2")
          (.argCons ".f3" (.proj (.loc a) ".f3")
            .recNil))))

/-- `amap` where it has `t` left to run for the value of `ys[i]`. -/
def amapAt (ys : Nat) (i : Int64) (a : Nat) (t : Term) : Term :=
  .let_ (.aset .checked (.loc ys) (.lit (.long i)) t) (amapRest a)

set_option maxHeartbeats 2000000 in
/--
`amap(f, i, ys, xs)`, where `ys` is as long as `xs`, its cells below `i` are
written, nothing has been written to the rest, and `f` cannot reach `ys` or
the loop's own arguments. Every run of it that has stopped is about to fail in
a call of `f` that cannot reach `ys`, or is at `ys` with every cell written.
-/
theorem amap_stops {f : Term} {xs ys n : Nat} (hfv : Value f) (hn : n < 2 ^ 63) (hxy : xs ≠ ys) :
    ∀ (k i : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty) (scs dcs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some (.lit (.long (Int64.ofNat i))), some (.loc ys), some (.loc xs)]) →
      nth? μ xs = some (.array scs) → scs.length = n → Written scs →
      nth? μ ys = some (.array dcs) → dcs.length = n → i + k = n → FilledTo i dcs →
      Framed T μ → T ys → T a → ¬ T xs → f.Clean T →
      StoreOk S μ → HasType S [] (.app amapFn (.loc a)) A →
      ∀ (μ' : Store) (e' : Term), Steps μ (.app amapFn (.loc a)) μ' e' → Stuck μ' e' →
        (∀ q, Fault q μ' e' → CallFault f ys q) ∧
        (Value e' → e' = .loc ys ∧ ∃ cs', nth? μ' ys = some (.array cs') ∧ Written cs')
  | 0, i, T, μ, a, S, A, scs, dcs, ha, hxs, hsl, hsw, hys, hdl, hik, hfill, hfr, hTys, hTa, hTxs,
      hfc, hok, ht => by
    intro μ' e' h' hstuck
    have hi : Int64.ofNat i = Int64.ofNat scs.length := by
      have : i = n := by omega
      rw [hsl, this]
    have hseg : Steps μ (.app amapFn (.loc a)) μ (.loc ys) := by
      apply Steps.step amapFn_call
      stps
      exact .refl
    have hid : i = dcs.length := by omega
    subst hid
    cases hseg.past_stuck h' hstuck with
    | refl => exact ⟨fun q hq => (Value.loc.no_fault hq).elim, fun _ => ⟨rfl, dcs, hys, hfill.written⟩⟩
    | step hs _ => exact (Value.loc.no_step hs).elim
  | k + 1, i, T, μ, a, S, A, scs, dcs, ha, hxs, hsl, hsw, hys, hdl, hik, hfill, hfr, hTys, hTa, hTxs,
      hfc, hok, ht => by
    intro μ' e' h' hstuck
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
    obtain ⟨hxv, _, _⟩ := hok.arrCell hxs hcell
    have hxc : x.Clean T := (hfr.clean xs _ hTxs hxs : CellsClean T scs) x (nth?_mem _ _ _ hcell)
    have hay : a ≠ ys := ne_of_obj ha hys (fun e => by cases e)
    -- up to the call of `f`
    have hseg1 : Steps μ (.app amapFn (.loc a))
        (μ ++ [Obj.record [] []] ++ [Obj.record [".f0"] [some x]])
        (amapAt ys (Int64.ofNat i) a (.app f (.loc (μ ++ [Obj.record [] []]).length))) := by
      apply Steps.step amapFn_call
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
      have hfull : Steps μ (.app amapFn (.loc a)) μv (amapAt ys (Int64.ofNat i) a w) :=
        hseg1.trans (Steps.asetV .loc .lit hcb).let_
      obtain ⟨Sv, μ1, w', hfrv, heq, hokv, htv, hext, hwr⟩ :=
        write_after_call hfrc hclean hTys (dcs := dcs) (by sto) hi0 hblank hok1 ht1 hcb hw
      have hysv : nth? μv ys = some (.array dcs) := by rw [heq ys hTys]; sto
      have hav : nth? μv a = some (.record [".f0", ".f1", ".f2", ".f3"]
          [some f, some (.lit (.long (Int64.ofNat i))), some (.loc ys), some (.loc xs)]) := by
        rw [heq a hTa]; sto
      obtain ⟨scs', hxsv, hle⟩ := hcb.arrays xs scs (by sto)
      have hseg2 : ∃ μ2 a2, Steps μv (amapAt ys (Int64.ofNat i) a w) μ2 (.app amapFn (.loc a2)) ∧
          nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3"]
            [some f, some (.lit (.long (Int64.ofNat i + 1))), some (.loc ys), some (.loc xs)]) ∧
          nth? μ2 ys = some (.array (setNth dcs (Int64.ofNat i).toInt.toNat (some w'))) ∧
          nth? μ2 xs = some (.array scs') ∧
          Ext (setCell μ1 ys (Int64.ofNat i).toInt.toNat (some w')) μ2 ∧
          μv.length ≤ a2 ∧ a2 < μ2.length := by
        refine ⟨?store2, ?args2, ?run2, ?g1, ?g2, ?g3, ?g4, ?g5, ?g6⟩
        case run2 =>
          apply Steps.step hwr
          unfold amapRest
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
      rw [← int64_ofNat_succ'] at ha2
      refine amap_stops hfv hn hxy k (i + 1) _ μ2 a2 S2 A scs'
        (setNth dcs (Int64.ofNat i).toInt.toNat (some w')) ha2 hxs2 (hle.1.trans hsl)
        (hle.written hsw) hys2 (by rw [length_setNth]; exact hdl) (by omega) ?_ hfr2 (.inl hTys)
        (.inr ⟨hale, halt⟩) ?_ (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl))
        hok2 ht2 μ' e' ((hfull.trans hseg2).past_stuck h' hstuck) hstuck
      · rw [hin]; exact hfill.set (by omega) w'
      · exact fun h => h.elim hTxs (fun h => Nat.not_le.mpr (nth?_lt _ _ _ hxsv) h.1)
    have h1 := hseg1.past_stuck h' hstuck
    unfold amapAt at h1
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

/--
`map(f, xs)`, where it is well typed, for `xs` an array with every cell
written. Every run of it that has stopped is about to fail in a call of `f`
that cannot reach the new array, or is at the new array with every cell
written.
-/
theorem map_stops {f : Term} {μ : Store} {a xs : Nat} {scs : Cells} {S : Ctx} {A : Ty}
    (hfv : Value f) (ha : nth? μ a = some (.record [".f0", ".f1"] [some f, some (.loc xs)]))
    (hxs : nth? μ xs = some (.array scs)) (hsw : Written scs) (hlt : scs.length < 2 ^ 63)
    (hok : StoreOk S μ) (ht : HasType S [] (.app mapFn (.loc a)) A) :
    ∀ (μ' : Store) (e' : Term), Steps μ (.app mapFn (.loc a)) μ' e' → Stuck μ' e' →
      (∀ q, Fault q μ' e' → CallFault f μ.length q) ∧
      (Value e' → e' = .loc μ.length ∧ ∃ cs', nth? μ' μ.length = some (.array cs') ∧
        Written cs') := by
  intro μ' e' h' hstuck
  obtain ⟨hL0, hLn⟩ := int64_ofNat_toInt hlt
  have hxlt := nth?_lt _ _ _ hxs
  have halt := nth?_lt _ _ _ ha
  have hseg : ∃ μ2 a2, Steps μ (.app mapFn (.loc a)) μ2 (.app amapFn (.loc a2)) ∧
      nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some (.lit (.long (Int64.ofNat 0))), some (.loc μ.length), some (.loc xs)]) ∧
      nth? μ2 μ.length = some (.array (List.replicate (Int64.ofNat scs.length).toInt.toNat none)) ∧
      nth? μ2 xs = some (.array scs) ∧
      (∀ l, l < μ.length → nth? μ2 l = nth? μ l) ∧ μ.length < a2 ∧ a2 < μ2.length := by
    refine ⟨?store, ?args, ?run, ?g1, ?g2, ?g3, ?g4, ?g5, ?g6⟩
    case run =>
      apply Steps.step mapFn_call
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
  exact amap_stops (n := scs.length) hfv hlt (Nat.ne_of_lt hxlt) scs.length 0 _ μ2 a2
    S2 A scs (List.replicate (Int64.ofNat scs.length).toInt.toNat none)
    ha2 hxs2 rfl hsw hys2 (by rw [List.length_replicate, hLn]) (by omega)
    (FilledTo.new _) hfr (.inr ⟨Nat.le_refl _, by omega⟩) (.inr ⟨by omega, hhi⟩)
    (fun h => h.elim id (fun h => Nat.not_le.mpr hxlt h.1))
    (Term.Clean.mono (fun _ h => h.elim False.elim (fun h => h.1)) f hfcl)
    hok2 ht2 μ' e' (hseg.past_stuck h' hstuck) hstuck

/-- So `map` itself never fails: whatever failure a run of it comes to is one of a call of `f`. -/
theorem map_fails_only_in_the_function {f : Term} {μ μ' : Store} {a xs : Nat} {scs : Cells}
    {S : Ctx} {A : Ty} {e' : Term} {q : FaultKind}
    (hfv : Value f) (ha : nth? μ a = some (.record [".f0", ".f1"] [some f, some (.loc xs)]))
    (hxs : nth? μ xs = some (.array scs)) (hsw : Written scs) (hlt : scs.length < 2 ^ 63)
    (hok : StoreOk S μ) (ht : HasType S [] (.app mapFn (.loc a)) A)
    (h : Steps μ (.app mapFn (.loc a)) μ' e') (hq : Fault q μ' e') : CallFault f μ.length q :=
  (map_stops hfv ha hxs hsw hlt hok ht μ' e' h hq.stuck).1 q hq

/-!
## `fmap`, for arrays

    fmapArrStep f xs i rs = if (i == length(rs)) then rs else
      do { rs[i] <- apply(f, element(xs, i)); return fmapArrStep(f, xs, i+1, rs) }
    fmap f xs = fmapArrStep(f, xs, 0L, newArray(length(xs)))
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

def fmapStepFn : Term :=
  .fixfn (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f2") (.alen (.proj (.var 0) ".f3")))
    (.proj (.var 0) ".f3")
    (.let_ (.aset .checked (.proj (.var 0) ".f3") (.proj (.var 0) ".f2") (.app applyFn
          (.argCons ".f0" (.proj (.var 0) ".f0")
            (.argCons ".f1" (.app elementFn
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

@[unfolds] theorem fmapStepFn_subst (σ : Nat → Term) : fmapStepFn.subst σ = fmapStepFn := rfl

@[unfolds] theorem fmapStepFn_rename (ξ : Nat → Nat) : fmapStepFn.rename ξ = fmapStepFn := rfl

theorem fmapStepFn_call {μ : Store} {a : Nat} : Step μ (.app fmapStepFn (.loc a)) μ
  (.ite (.op2 (.cmp .eq .long) (.proj (.loc a) ".f2") (.alen (.proj (.loc a) ".f3")))
    (.proj (.loc a) ".f3")
    (.let_ (.aset .checked (.proj (.loc a) ".f3") (.proj (.loc a) ".f2") (.app applyFn
          (.argCons ".f0" (.proj (.loc a) ".f0")
            (.argCons ".f1" (.app elementFn
                (.argCons ".f0" (.proj (.loc a) ".f1")
                  (.argCons ".f1" (.proj (.loc a) ".f2")
                    .recNil)))
              .recNil))))
      (.app fmapStepFn
        (.argCons ".f0" (.proj (.loc a) ".f0")
          (.argCons ".f1" (.proj (.loc a) ".f1")
            (.argCons ".f2" (.app addLI
                (.argCons ".f0" (.proj (.loc a) ".f2")
                  (.argCons ".f1" (.lit (.int 1))
                    .recNil)))
              (.argCons ".f3" (.proj (.loc a) ".f3")
                .recNil))))))) :=
  Step.betaFix .loc

def fmapFn : Term :=
  .fixfn (.app fmapStepFn
    (.argCons ".f0" (.proj (.var 0) ".f0")
      (.argCons ".f1" (.proj (.var 0) ".f1")
        (.argCons ".f2" (.lit (.long 0))
          (.argCons ".f3" (.anew (.alen (.proj (.var 0) ".f1")))
            .recNil)))))

@[unfolds] theorem fmapFn_subst (σ : Nat → Term) : fmapFn.subst σ = fmapFn := rfl

@[unfolds] theorem fmapFn_rename (ξ : Nat → Nat) : fmapFn.rename ξ = fmapFn := rfl

theorem fmapFn_call {μ : Store} {a : Nat} : Step μ (.app fmapFn (.loc a)) μ
  (.app fmapStepFn
    (.argCons ".f0" (.proj (.loc a) ".f0")
      (.argCons ".f1" (.proj (.loc a) ".f1")
        (.argCons ".f2" (.lit (.long 0))
          (.argCons ".f3" (.anew (.alen (.proj (.loc a) ".f1")))
            .recNil))))) :=
  Step.betaFix .loc


/-- What `fmapArrStep` goes on to do once `rs[i] <- apply(f, element(xs, i))` is done. -/
def fmapRest (a : Nat) : Term :=
  .app fmapStepFn
    (.argCons ".f0" (.proj (.loc a) ".f0")
      (.argCons ".f1" (.proj (.loc a) ".f1")
        (.argCons ".f2" (.app addLI
            (.argCons ".f0" (.proj (.loc a) ".f2")
              (.argCons ".f1" (.lit (.int 1))
                .recNil)))
          (.argCons ".f3" (.proj (.loc a) ".f3")
            .recNil))))

/-- `fmapArrStep` at `rs[i] <- t`. -/
def fmapAt (ys : Nat) (i : Int64) (a : Nat) (t : Term) : Term :=
  .let_ (.aset .checked (.loc ys) (.lit (.long i)) t) (fmapRest a)

set_option maxHeartbeats 2000000 in
/--
`fmapArrStep(f, xs, i, ys)`, as `amap_stops`.
-/
theorem fmapStep_stops {f : Term} {xs ys n : Nat} (hfv : Value f) (hn : n < 2 ^ 63) (hxy : xs ≠ ys) :
    ∀ (k i : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty) (scs dcs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some (.loc xs), some (.lit (.long (Int64.ofNat i))), some (.loc ys)]) →
      nth? μ xs = some (.array scs) → scs.length = n → Written scs →
      nth? μ ys = some (.array dcs) → dcs.length = n → i + k = n → FilledTo i dcs →
      Framed T μ → T ys → T a → ¬ T xs → f.Clean T →
      StoreOk S μ → HasType S [] (.app fmapStepFn (.loc a)) A →
      ∀ (μ' : Store) (e' : Term), Steps μ (.app fmapStepFn (.loc a)) μ' e' → Stuck μ' e' →
        (∀ q, Fault q μ' e' → CallFault f ys q) ∧
        (Value e' → e' = .loc ys ∧ ∃ cs', nth? μ' ys = some (.array cs') ∧ Written cs')
  | 0, i, T, μ, a, S, A, scs, dcs, ha, hxs, hsl, hsw, hys, hdl, hik, hfill, hfr, hTys, hTa, hTxs,
      hfc, hok, ht => by
    intro μ' e' h' hstuck
    have hi : Int64.ofNat i = Int64.ofNat dcs.length := by
      have : i = n := by omega
      rw [hdl, this]
    have hseg : Steps μ (.app fmapStepFn (.loc a)) μ (.loc ys) := by
      apply Steps.step fmapStepFn_call
      stps
      exact .refl
    have hid : i = dcs.length := by omega
    subst hid
    cases hseg.past_stuck h' hstuck with
    | refl => exact ⟨fun q hq => (Value.loc.no_fault hq).elim, fun _ => ⟨rfl, dcs, hys, hfill.written⟩⟩
    | step hs _ => exact (Value.loc.no_step hs).elim
  | k + 1, i, T, μ, a, S, A, scs, dcs, ha, hxs, hsl, hsw, hys, hdl, hik, hfill, hfr, hTys, hTa, hTxs,
      hfc, hok, ht => by
    intro μ' e' h' hstuck
    have hi63 : i < 2 ^ 63 := by omega
    obtain ⟨hi0, hin⟩ := int64_ofNat_toInt hi63
    have hne : ¬ Int64.ofNat i = Int64.ofNat dcs.length := by
      intro h
      have := int64_ofNat_inj hi63 (by omega) h
      omega
    have hne' : ¬ Int64.ofNat i = Int64.ofNat n := hdl ▸ hne
    obtain ⟨x, hcell⟩ := hsw i (by omega)
    have hblank : nth? dcs i = some none := hfill.2 i (Nat.le_refl _) (by omega)
    rw [← hin] at hcell hblank
    obtain ⟨hxv, _, _⟩ := hok.arrCell hxs hcell
    have hxc : x.Clean T := (hfr.clean xs _ hTxs hxs : CellsClean T scs) x (nth?_mem _ _ _ hcell)
    have hay : a ≠ ys := ne_of_obj ha hys (fun e => by cases e)
    -- up to the call of `f`
    have hseg1 : ∃ μc c, Steps μ (.app fmapStepFn (.loc a)) μc
          (fmapAt ys (Int64.ofNat i) a (.app f (.loc c))) ∧ Framed T μc ∧ ¬ T c ∧
        nth? μc ys = some (.array dcs) ∧ nth? μc xs = some (.array scs) ∧
        nth? μc a = some (.record [".f0", ".f1", ".f2", ".f3"]
          [some f, some (.loc xs), some (.lit (.long (Int64.ofNat i))), some (.loc ys)]) := by
      refine ⟨?st, ?cb, ?run, ?fr, ?nc, ?g1, ?g2, ?g3⟩
      case run =>
        apply Steps.step fmapStepFn_call
        stps
        call
        stps
        call
        stps
        exact .refl
      case g1 => sto
      case g2 => sto
      case g3 => sto
      all_goals
        have hlit : (Term.lit (.long (Int64.ofNat i))).Clean T := trivial
        have h1 := hfr.push (o := .record [] []) CellsClean.nil
        have h2 := h1.push (o := .record [".f1"] [some (.lit (.long (Int64.ofNat i)))])
          (CellsClean.cons_some hlit .nil)
        have h3 := h2.push
          (o := .record [".f0", ".f1"] [some (.loc xs), some (.lit (.long (Int64.ofNat i)))])
          (CellsClean.cons_some (v := .loc xs) hTxs (.cons_some hlit .nil))
        have h4 := h3.push (o := .record [] []) CellsClean.nil
        have h5 := h4.push (o := .record [".f1"] [some x]) (CellsClean.cons_some hxc .nil)
        have h6 := h5.push (o := .record [".f0", ".f1"] [some f, some x])
          (CellsClean.cons_some hfc (.cons_some hxc .nil))
        have h7 := h6.push (o := .record [] []) CellsClean.nil
        have h8 := Framed.append h7 (o := .record [".f0"] [some x]) (CellsClean.cons_some hxc .nil)
      case fr => exact h8.1
      case nc => exact h8.2.1
    obtain ⟨μc, c, hseg1, hfrc, hnarg, hysc, hxsc, hac⟩ := hseg1
    have hclean : (Term.app f (.loc c)).Clean T := ⟨hfc, hnarg⟩
    obtain ⟨S1, hok1, ht1⟩ := hseg1.preserves hok ht
    -- once the call has come back with a value
    have key : ∀ (μv : Store) (w : Term), Value w → Steps μc (.app f (.loc c)) μv w →
        (∀ q, Fault q μ' e' → CallFault f ys q) ∧
        (Value e' → e' = .loc ys ∧ ∃ cs', nth? μ' ys = some (.array cs') ∧ Written cs') := by
      intro μv w hw hcb
      have hfull : Steps μ (.app fmapStepFn (.loc a)) μv (fmapAt ys (Int64.ofNat i) a w) :=
        hseg1.trans (Steps.asetV .loc .lit hcb).let_
      obtain ⟨Sv, μ1, w', hfrv, heq, hokv, htv, hext, hwr⟩ :=
        write_after_call hfrc hclean hTys hysc hi0 hblank hok1 ht1 hcb hw
      have hysv : nth? μv ys = some (.array dcs) := by rw [heq ys hTys]; exact hysc
      have hav : nth? μv a = some (.record [".f0", ".f1", ".f2", ".f3"]
          [some f, some (.loc xs), some (.lit (.long (Int64.ofNat i))), some (.loc ys)]) := by
        rw [heq a hTa]; exact hac
      obtain ⟨scs', hxsv, hle⟩ := hcb.arrays xs scs hxsc
      have hseg2 : ∃ μ2 a2, Steps μv (fmapAt ys (Int64.ofNat i) a w) μ2
            (.app fmapStepFn (.loc a2)) ∧
          nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3"]
            [some f, some (.loc xs), some (.lit (.long (Int64.ofNat i + Int32.toInt64 1))),
              some (.loc ys)]) ∧
          nth? μ2 ys = some (.array (setNth dcs (Int64.ofNat i).toInt.toNat (some w'))) ∧
          nth? μ2 xs = some (.array scs') ∧
          Ext (setCell μ1 ys (Int64.ofNat i).toInt.toNat (some w')) μ2 ∧
          μv.length ≤ a2 ∧ a2 < μ2.length := by
        refine ⟨?store2, ?args2, ?run2, ?g1, ?g2, ?g3, ?g4, ?g5, ?g6⟩
        case run2 =>
          apply Steps.step hwr
          unfold fmapRest
          stps
          call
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
      rw [← int64_ofNat_succ] at ha2
      refine fmapStep_stops hfv hn hxy k (i + 1) _ μ2 a2 S2 A scs'
        (setNth dcs (Int64.ofNat i).toInt.toNat (some w')) ha2 hxs2 (hle.1.trans hsl)
        (hle.written hsw) hys2 (by rw [length_setNth]; exact hdl) (by omega) ?_ hfr2 (.inl hTys)
        (.inr ⟨hale, halt⟩) ?_ (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl))
        hok2 ht2 μ' e' ((hfull.trans hseg2).past_stuck h' hstuck) hstuck
      · rw [hin]; exact hfill.set (by omega) w'
      · exact fun h => h.elim hTxs (fun h => Nat.not_le.mpr (nth?_lt _ _ _ hxsv) h.1)
    have h1 := hseg1.past_stuck h' hstuck
    unfold fmapAt at h1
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

/--
`fmap(f, xs)` at arrays, where it is well typed, for `xs` an array with every
cell written. As `map_stops`.
-/
theorem fmap_stops {f : Term} {μ : Store} {a xs : Nat} {scs : Cells} {S : Ctx} {A : Ty}
    (hfv : Value f) (ha : nth? μ a = some (.record [".f0", ".f1"] [some f, some (.loc xs)]))
    (hxs : nth? μ xs = some (.array scs)) (hsw : Written scs) (hlt : scs.length < 2 ^ 63)
    (hok : StoreOk S μ) (ht : HasType S [] (.app fmapFn (.loc a)) A) :
    ∀ (μ' : Store) (e' : Term), Steps μ (.app fmapFn (.loc a)) μ' e' → Stuck μ' e' →
      (∀ q, Fault q μ' e' → CallFault f μ.length q) ∧
      (Value e' → e' = .loc μ.length ∧ ∃ cs', nth? μ' μ.length = some (.array cs') ∧
        Written cs') := by
  intro μ' e' h' hstuck
  obtain ⟨hL0, hLn⟩ := int64_ofNat_toInt hlt
  have hxlt := nth?_lt _ _ _ hxs
  have halt := nth?_lt _ _ _ ha
  have hseg : ∃ μ2 a2, Steps μ (.app fmapFn (.loc a)) μ2 (.app fmapStepFn (.loc a2)) ∧
      nth? μ2 a2 = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some f, some (.loc xs), some (.lit (.long (Int64.ofNat 0))), some (.loc μ.length)]) ∧
      nth? μ2 μ.length = some (.array (List.replicate (Int64.ofNat scs.length).toInt.toNat none)) ∧
      nth? μ2 xs = some (.array scs) ∧
      (∀ l, l < μ.length → nth? μ2 l = nth? μ l) ∧ μ.length < a2 ∧ a2 < μ2.length := by
    refine ⟨?store, ?args, ?run, ?g1, ?g2, ?g3, ?g4, ?g5, ?g6⟩
    case run =>
      apply Steps.step fmapFn_call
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
  exact fmapStep_stops (n := scs.length) hfv hlt (Nat.ne_of_lt hxlt) scs.length 0 _ μ2 a2
    S2 A scs (List.replicate (Int64.ofNat scs.length).toInt.toNat none)
    ha2 hxs2 rfl hsw hys2 (by rw [List.length_replicate, hLn]) (by omega)
    (FilledTo.new _) hfr (.inr ⟨Nat.le_refl _, by omega⟩) (.inr ⟨by omega, hhi⟩)
    (fun h => h.elim id (fun h => Nat.not_le.mpr hxlt h.1))
    (Term.Clean.mono (fun _ h => h.elim False.elim (fun h => h.1)) f hfcl)
    hok2 ht2 μ' e' (hseg.past_stuck h' hstuck) hstuck

/-- As for `map`. -/
theorem fmap_fails_only_in_the_function {f : Term} {μ μ' : Store} {a xs : Nat} {scs : Cells}
    {S : Ctx} {A : Ty} {e' : Term} {q : FaultKind}
    (hfv : Value f) (ha : nth? μ a = some (.record [".f0", ".f1"] [some f, some (.loc xs)]))
    (hxs : nth? μ xs = some (.array scs)) (hsw : Written scs) (hlt : scs.length < 2 ^ 63)
    (hok : StoreOk S μ) (ht : HasType S [] (.app fmapFn (.loc a)) A)
    (h : Steps μ (.app fmapFn (.loc a)) μ' e') (hq : Fault q μ' e') : CallFault f μ.length q :=
  (fmap_stops hfv ha hxs hsw hlt hok ht μ' e' h hq.stuck).1 q hq

end HobbesCore
