/-
The loops of `whereB` and `selectB` (`HobbesCore/FillWhere.lean` has what
they call), and the count their array is made by.
-/
import HobbesCore.FillWhere

namespace HobbesCore

variable {R : Term → Prop}

/-! ## The loops -/

/--
How many times `i` is to be added to before it is `e`. The loops here stop
where `i == e` and not where `i` is past it, so this is counted around the
`long`s.
-/
def gap (e i : Int64) : Nat := ((e.toInt - i.toInt) % 18446744073709551616).toNat

theorem gap_succ {e i : Int64} (h : ¬ i = e) : gap e (i + Int32.toInt64 1) + 1 = gap e i := by
  have h1 : (Int32.toInt64 1).toInt = 1 := by decide
  have hne : i.toInt ≠ e.toInt := fun h' => h (Int64.toInt_inj.mp h')
  have := Int64.toInt_lt e
  have := Int64.le_toInt e
  have := Int64.toInt_lt i
  have := Int64.le_toInt i
  unfold gap
  rw [Int64.toInt_add, h1]
  simp only [Int.bmod]
  split <;> omega

/-- The next place to write, where the one before it is a place in the array. -/
theorem int64_succ_small {x : Int64} {n : Nat} (h0 : 0 ≤ x.toInt) (hx : x.toInt.toNat < n)
    (hn : n < 2 ^ 63) :
    0 ≤ (x + Int32.toInt64 1).toInt ∧ (x + Int32.toInt64 1).toInt.toNat = x.toInt.toNat + 1 := by
  have h1 : (Int32.toInt64 1).toInt = 1 := by decide
  have e : (x + Int32.toInt64 1).toInt = x.toInt + 1 := by
    rw [Int64.toInt_add, h1]
    simp only [Int.bmod]
    split <;> omega
  rw [e]
  omega

set_option maxHeartbeats 4000000 in
/--
`counts(bvCount8, c, bs, i)`: a constant, an error, or a read of a byte that
was not written. It adds to the store and changes nothing in it.
-/
theorem counts_runs {bs : List UInt8} (hbs : bs.length < 2 ^ 63) {r bv : Nat} {bcs : Cells}
    {μ0 : Store} {N : Prop} (hlit : LitCells bcs) (hN : ¬ Written bcs → N) (hr0 : r ≤ μ0.length) :
    ∀ (k : Nat) (iv : Int64) (c : Const) (μ : Store) (a : Nat),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3"]
        [some (bvCount8G (byteLit bs)), some (.lit c), some (.loc bv), some (.lit (.long iv))]) →
      nth? μ bv = some (.array bcs) → Tr R r μ0 μ → gap (Int64.ofNat bcs.length) iv ≤ k →
      Reaches μ (.app countsFn (.loc a)) (Outc (fun μ' e' =>
        (∃ c', e' = .lit c') ∧ Tr R r μ0 μ' ∧ Ext μ μ') N) := by
  intro k
  induction k using Nat.strongRecOn with
  | _ k ih =>
    intro iv c μ a ha hbv h0 hm
    advcall
    by_cases hge : (Int64.ofNat bcs.length < iv ∨ iv = Int64.ofNat bcs.length)
    · adv
      exact Reaches.done (.inl ⟨⟨_, rfl⟩, by trb, by grows⟩)
    · obtain ⟨hlt, hie⟩ := not_or.mp hge
      have hg := gap_succ hie
      adv
      frd
      · exact hN
      intro x m hcell hxv
      obtain ⟨cb, rfl⟩ := hlit _ _ hcell
      bt
      adv
      fo (apply Foc.sub (bvCount8_runs (R := R) (r := r) (μ0 := μ0) hbs ?ha ?h0 hr0))
      case ha => sto
      case h0 => trb
      intro μ1 e1 hq
      obtain ⟨⟨c1, rfl⟩, h1, hext⟩ := hq
      bt
      have hext1 : Ext μ μ1 := Ext.trans (by grows) hext
      fop2
      adv
      advcall
      adv
      refine (ih (k - 1) (by omega) (iv + Int32.toInt64 1) ?cnew _ _ ?ha ?hbv ?h0 (by omega)).imp ?post
      case ha => sto
      case hbv => sto
      case h0 => trb
      case post =>
        intro μ' e' hq
        rcases hq with ⟨h1', h2, h3⟩ | hq | hq
        · exact .inl ⟨h1', h2, Ext.trans (by grw) h3⟩
        · exact .inr (.inl hq)
        · exact .inr (.inr hq)

/-- The end of a loop that fills the front of an array: the array is made what was written. -/
theorem fill_stops {r a : Nat} {μ0 μ : Store} {dcs : Cells} {wv : Int64} {l : String} {N : Prop}
    {ls : List String} {cs : Cells} {k : Nat}
    (ha : nth? μ a = some (.record ls cs)) (hi : idx? (viewLabels ls 0) l = some k)
    (hc : nth? cs (k + 0) = some (some (.loc r)))
    (hr : nth? μ r = some (.array dcs)) (hw0 : 0 ≤ wv.toInt) (hwl : wv.toInt.toNat ≤ dcs.length)
    (hf : FilledTo wv.toInt.toNat dcs) (h0 : Tr R r μ0 μ) :
    Reaches μ (.let_ (.acut (.loc r) (.lit (.long wv))) (.proj (.loc a) l)) (Outc (fun μ' e' =>
      e' = .loc r ∧ (∃ dcs', nth? μ' r = some (.array dcs') ∧ Written dcs') ∧ Tr R r μ0 μ') N) := by
  have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
  have ha' : nth? (setNth μ r (.array (dcs.take wv.toInt.toNat))) a = some (.record ls cs) := by
    rw [nth?_setNth_ne μ r a _ har]; exact ha
  apply Reaches.step (.let_ (.cut hr hw0 hwl))
  apply Reaches.step (.letV .lit)
  simp only [unfolds]
  apply Reaches.step (.projRead .loc ha' hi hc)
  exact Reaches.done (.inl ⟨rfl, ⟨_, nth?_setNth_eq _ _ _ (nth?_lt _ _ _ hr), hf.take hwl⟩,
    h0.trans (Tr.cut hr _)⟩)

set_option maxHeartbeats 4000000 in
/--
`whereBs(bv, i, e, ns, j)`, where the cells of `ns` below `j` are written and
nothing is written to the rest: it runs to `ns` made its first cells, every
one written, or to an error, or to a read of a byte that was not written.
Nothing below `ns` in the store is changed.
-/
theorem whereBs_runs {r bv : Nat} {bcs : Cells} {ev : Int64} {μ0 : Store} {N : Prop}
    (hbr : bv ≠ r) (hN : ¬ Written bcs → N) (hr0 : r ≤ μ0.length) :
    ∀ (k : Nat) (iv wv : Int64) (μ : Store) (a : Nat) (dcs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4"]
        [some (.loc bv), some (.lit (.long iv)), some (.lit (.long ev)), some (.loc r),
          some (.lit (.long wv))]) →
      nth? μ bv = some (.array bcs) → nth? μ r = some (.array dcs) → dcs.length < 2 ^ 63 →
      0 ≤ wv.toInt → wv.toInt.toNat ≤ dcs.length → FilledTo wv.toInt.toNat dcs →
      Tr R r μ0 μ → gap ev iv ≤ k →
      Reaches μ (.app whereBsFn (.loc a)) (Outc (fun μ' e' =>
        e' = .loc r ∧ (∃ dcs', nth? μ' r = some (.array dcs') ∧ Written dcs') ∧ Tr R r μ0 μ') N) := by
  intro k
  induction k using Nat.strongRecOn with
  | _ k ih =>
    intro iv wv μ a dcs ha hbv hr hlt hw0 hwl hf h0 hm
    have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
    advcall
    by_cases hie : iv = ev
    · adv
      exact fill_stops ha rfl rfl hr hw0 hwl hf h0
    · have hg := gap_succ hie
      adv
      fo (apply Foc.sub (bvIsSet_runs (R := R) (r := r) (μ0 := μ0) ?ha ?hbv hN ?h0 hr0))
      case ha => sto
      case hbv => sto
      case h0 => trb
      intro μ1 e1 hq
      obtain ⟨⟨c, rfl⟩, h1, hext⟩ := hq
      bt
      have hext1 : Ext μ μ1 := Ext.trans (by grows) hext
      have ha1 := hext1.nth ha
      have hbv1 := hext1.nth hbv
      have hr1 := hext1.nth hr
      fo (apply Foc.iteC; val)
      · bt
        by_cases hin : wv.toInt.toNat < dcs.length
        case neg =>
          have hfull : wv = Int64.ofNat dcs.length := by
            apply Int64.toInt_inj.mp
            rw [Int64.toInt_ofNat_of_lt hlt]
            omega
          adv
          refine Reaches.done (.inl ⟨rfl, ⟨dcs, by sto, FilledTo.written ?_⟩, by trb⟩)
          have hlen : wv.toInt.toNat = dcs.length := by omega
          rw [← hlen]; exact hf
        have hnf : ¬ wv = Int64.ofNat dcs.length := by
          intro h
          rw [h, Int64.toInt_ofNat_of_lt hlt] at hin
          omega
        have hblank : nth? dcs wv.toInt.toNat = some none := hf.2 _ (Nat.le_refl _) hin
        obtain ⟨hw1, hw2⟩ := int64_succ_small hw0 hin hlt
        have h2 : Tr R r μ0 (setCell μ1 r wv.toInt.toNat (some (.lit (.long iv)))) :=
          h1.trans Tr.writeLit
        adv
        advcall
        adv
        advcall
        adv
        refine ih (k - 1) (by omega) (iv + Int32.toInt64 1) (wv + Int32.toInt64 1) _ _
          (setNth dcs wv.toInt.toNat (some (.lit (.long iv)))) ?_ ?_ ?_ ?_ hw1 ?_ ?_ ?_ (by omega)
        · sto
        · sto
        · sto
        · rw [length_setNth]; exact hlt
        · rw [length_setNth]; omega
        · rw [hw2]; exact hf.set hin _
        · trb
      · bt
        adv
        advcall
        adv
        exact ih (k - 1) (by omega) (iv + Int32.toInt64 1) wv _ _ dcs (by sto) (by sto) (by sto) hlt hw0 hwl hf (by trb)
          (by omega)

/-- A name for the store a run has got to. -/
theorem Reaches.named {μ : Store} {e : Term} {Q : Store → Term → Prop}
    (h : ∀ μ', μ' = μ → Reaches μ' e Q) : Reaches μ e Q := h μ rfl

set_option maxHeartbeats 4000000 in
/--
`selectBStep(xs, idxs, i, e, r, j)`, where the cells of `r` below `j` are
written and nothing is written to the rest: it runs to `r` made its first
cells, every one written, or to an error, or to a read of a byte of `idxs` or
a cell of `xs` that was not written. Nothing below `r` in the store is changed.
-/
theorem selectBStep_runs {r xs bv : Nat} {xcs bcs : Cells} {ev : Int64} {μ0 : Store} {N : Prop}
    (hxr : xs ≠ r) (hbr : bv ≠ r) (hNx : ¬ Written xcs → N) (hN : ¬ Written bcs → N)
    (hr0 : r ≤ μ0.length) :
    ∀ (k : Nat) (iv wv : Int64) (μ : Store) (a : Nat) (dcs : Cells),
      nth? μ a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5"]
        [some (.loc xs), some (.loc bv), some (.lit (.long iv)), some (.lit (.long ev)),
          some (.loc r), some (.lit (.long wv))]) →
      nth? μ xs = some (.array xcs) → nth? μ bv = some (.array bcs) →
      nth? μ r = some (.array dcs) → dcs.length < 2 ^ 63 →
      0 ≤ wv.toInt → wv.toInt.toNat ≤ dcs.length → FilledTo wv.toInt.toNat dcs →
      Tr R r μ0 μ → gap ev iv ≤ k →
      Reaches μ (.app selectBStepFn (.loc a)) (Outc (fun μ' e' =>
        e' = .loc r ∧ (∃ dcs', nth? μ' r = some (.array dcs') ∧ Written dcs') ∧ Tr R r μ0 μ') N) := by
  intro k
  induction k using Nat.strongRecOn with
  | _ k ih =>
    intro iv wv μ a dcs ha hxs hbv hr hlt hw0 hwl hf h0 hm
    have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
    advcall
    by_cases hie : iv = ev
    · adv
      exact fill_stops ha rfl rfl hr hw0 hwl hf h0
    · have hg := gap_succ hie
      adv
      fo (apply Foc.sub (bvIsSet_runs (R := R) (r := r) (μ0 := μ0) ?ha ?hbv hN ?h0 hr0))
      case ha => sto
      case hbv => sto
      case h0 => trb
      intro μ1 e1 hq
      obtain ⟨⟨c, rfl⟩, h1, hext⟩ := hq
      bt
      have hext1 : Ext μ μ1 := Ext.trans (by grows) hext
      have ha1 := hext1.nth ha
      have hxs1 := hext1.nth hxs
      have hbv1 := hext1.nth hbv
      have hr1 := hext1.nth hr
      fo (apply Foc.iteC; val)
      · bt
        by_cases hin : wv.toInt.toNat < dcs.length
        case neg =>
          have hfull : wv = Int64.ofNat dcs.length := by
            apply Int64.toInt_inj.mp
            rw [Int64.toInt_ofNat_of_lt hlt]
            omega
          adv
          refine Reaches.done (.inl ⟨rfl, ⟨dcs, by sto, FilledTo.written ?_⟩, by trb⟩)
          have hlen : wv.toInt.toNat = dcs.length := by omega
          rw [← hlen]; exact hf
        have hnf : ¬ wv = Int64.ofNat dcs.length := by
          intro h
          rw [h, Int64.toInt_ofNat_of_lt hlt] at hin
          omega
        adv
        advcall
        adv
        frd
        · exact hNx
        intro x m hcell hxv
        bt
        apply Reaches.named
        intro μ2 hμ2
        have ha2 : nth? μ2 a = some (.record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5"]
            [some (.loc xs), some (.loc bv), some (.lit (.long iv)), some (.lit (.long ev)),
              some (.loc r), some (.lit (.long wv))]) := by rw [hμ2]; sto
        have hxs2 : nth? μ2 xs = some (.array xcs) := by rw [hμ2]; sto
        have hbv2 : nth? μ2 bv = some (.array bcs) := by rw [hμ2]; sto
        have hr2 : nth? μ2 r = some (.array dcs) := by rw [hμ2]; sto
        have h2 : Tr R r μ0 μ2 := by rw [hμ2]; trb
        clear hμ2
        have hblank : nth? dcs wv.toInt.toNat = some none := hf.2 _ (Nat.le_refl _) hin
        obtain ⟨hw1, hw2⟩ := int64_succ_small hw0 hin hlt
        apply Reaches.typed
        intro S1 hok1
        obtain ⟨_, A, hxA⟩ := hok1.arrCell hxs2 hcell
        obtain ⟨μ3, x', hcopy, hext3⟩ := copy_blank hok1 hxv hxA
        apply Reaches.step (.let_ (.write hxv hr2 hw0 hblank hcopy))
        have h3 : Tr R r μ0 (setCell μ3 r wv.toInt.toNat (some x')) :=
          h2.trans (Tr.write hcopy hext3 hxs2 hcell (Nat.le_trans hr0 h2.2.2.2))
        adv
        advcall
        adv
        advcall
        adv
        refine ih (k - 1) (by omega) (iv + Int32.toInt64 1) (wv + Int32.toInt64 1) _ _
          (setNth dcs wv.toInt.toNat (some x')) ?_ ?_ ?_ ?_ ?_ hw1 ?_ ?_ ?_ (by omega)
        · sto
        · sto
        · sto
        · sto
        · rw [length_setNth]; exact hlt
        · rw [length_setNth]; omega
        · rw [hw2]; exact hf.set hin _
        · trb
      · bt
        adv
        advcall
        adv
        exact ih (k - 1) (by omega) (iv + Int32.toInt64 1) wv _ _ dcs (by sto) (by sto) (by sto)
          (by sto) hlt hw0 hwl hf (by trb) (by omega)

end HobbesCore
