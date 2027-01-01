/-
`foldGroups`: the loop that `countBy`, `groupBy` and the like fold a sequence
into groups with. It keeps the groups in a new array, sorted by key, finds
the place of each element's key in what it has written, and sets the array's
length to the number of groups when the sequence is done.

    foldGroupsInt gby f xs i z gs ge =
      if (i == length(gs)) then do { unsafeSetLength(gs, ge); return gs }
      else
        let x = xs[i]; g = gby(x); j = lowerBoundFi(gs, .0, g, 0L, ge) in
          if (j == ge) then
            do { v = f(x, z); gs[j].0 <- g; gs[j].1 <- v;
                 return foldGroupsInt(gby, f, xs, i+1L, z, gs, ge+1L) }
          else if (gs[j].0 == g) then
            do { gs[j].1 <- f(x, gs[j].1); return foldGroupsInt(gby, f, xs, i+1L, z, gs, ge) }
          else
            do { v = f(x, z); pushDownFromTo(gs, j, ge); gs[j].0 <- g; gs[j].1 <- v;
                 return foldGroupsInt(gby, f, xs, i+1L, z, gs, ge+1L) }
    foldGroups gby f xs z = foldGroupsInt(gby, f, xs, 0L, z, newArray(length(xs)), 0L)

The keys are `long`. A new group's value is worked out before the group's
cell is touched, so that the function is never called while a cell has one
member written and not the other.
-/
import HobbesCore.InBounds
import HobbesCore.FillGroups
import HobbesCore.FillNested

namespace HobbesCore

variable {R : Term → Prop} {r : Nat} {K : Prim}

def foldGroupsInt (K : Prim) : Term :=
  (.fixfn (.ite (.op2 (.cmp .eq .long) (.proj (.var 0) ".f3") (.alen (.proj (.var 0) ".f5"))) (.let_ (.acut (.proj (.var 0) ".f5") (.proj (.var 0) ".f6")) (.proj (.var 1) ".f5")) (.let_ (.aidx .checked (.proj (.var 0) ".f2") (.proj (.var 0) ".f3")) (.let_ (.app (.proj (.var 1) ".f0") (.argCons ".f0" (.var 0) .recNil)) (.let_ (.app (lowerBoundFi K) (.argCons ".f0" (.proj (.var 2) ".f5") (.argCons ".f1" keyLam (.argCons ".f2" (.var 0) (.argCons ".f3" (.lit (.long 0)) (.argCons ".f4" (.proj (.var 2) ".f6") .recNil)))))) (.ite (.op2 (.cmp .eq .long) (.var 0) (.proj (.var 3) ".f6")) (.let_ (.app (.proj (.var 3) ".f1") (.argCons ".f0" (.var 2) (.argCons ".f1" (.proj (.var 3) ".f4") .recNil))) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.var 4) ".f5") (.var 1)) ".f0" (.var 2)) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.var 5) ".f5") (.var 2)) ".f1" (.var 1)) (.app (.var 7) (.argCons ".f0" (.proj (.var 6) ".f0") (.argCons ".f1" (.proj (.var 6) ".f1") (.argCons ".f2" (.proj (.var 6) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.var 6) ".f3") (.lit (.long 1))) (.argCons ".f4" (.proj (.var 6) ".f4") (.argCons ".f5" (.proj (.var 6) ".f5") (.argCons ".f6" (.op2 (.arith .add .long) (.proj (.var 6) ".f6") (.lit (.long 1))) .recNil))))))))))) (.ite (.op2 (.cmp .eq K) (.proj (.aidx .checked (.proj (.var 3) ".f5") (.var 0)) ".f0") (.var 1)) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.var 3) ".f5") (.var 0)) ".f1" (.app (.proj (.var 3) ".f1") (.argCons ".f0" (.var 2) (.argCons ".f1" (.proj (.aidx .checked (.proj (.var 3) ".f5") (.var 0)) ".f1") .recNil)))) (.app (.var 5) (.argCons ".f0" (.proj (.var 4) ".f0") (.argCons ".f1" (.proj (.var 4) ".f1") (.argCons ".f2" (.proj (.var 4) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.var 4) ".f3") (.lit (.long 1))) (.argCons ".f4" (.proj (.var 4) ".f4") (.argCons ".f5" (.proj (.var 4) ".f5") (.argCons ".f6" (.proj (.var 4) ".f6") .recNil))))))))) (.let_ (.app (.proj (.var 3) ".f1") (.argCons ".f0" (.var 2) (.argCons ".f1" (.proj (.var 3) ".f4") .recNil))) (.let_ (.app pushDownFromTo (.argCons ".f0" (.proj (.var 4) ".f5") (.argCons ".f1" (.var 1) (.argCons ".f2" (.proj (.var 4) ".f6") .recNil)))) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.var 5) ".f5") (.var 2)) ".f0" (.var 3)) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.var 6) ".f5") (.var 3)) ".f1" (.var 2)) (.app (.var 8) (.argCons ".f0" (.proj (.var 7) ".f0") (.argCons ".f1" (.proj (.var 7) ".f1") (.argCons ".f2" (.proj (.var 7) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.var 7) ".f3") (.lit (.long 1))) (.argCons ".f4" (.proj (.var 7) ".f4") (.argCons ".f5" (.proj (.var 7) ".f5") (.argCons ".f6" (.op2 (.arith .add .long) (.proj (.var 7) ".f6") (.lit (.long 1))) .recNil)))))))))))))))))))

@[unfolds] theorem foldGroupsInt_subst (K : Prim) (σ : Nat → Term) :
    (foldGroupsInt K).subst σ = foldGroupsInt K := rfl

@[unfolds] theorem foldGroupsInt_rename (K : Prim) (ξ : Nat → Nat) :
    (foldGroupsInt K).rename ξ = foldGroupsInt K := rfl

instance (K : Prim) : Closed (foldGroupsInt K) := ⟨fun _ => rfl, fun _ => rfl⟩

theorem foldGroupsInt_call {μ : Store} {a : Nat} : Step μ (.app (foldGroupsInt K) (.loc a)) μ
    (.ite (.op2 (.cmp .eq .long) (.proj (.loc a) ".f3") (.alen (.proj (.loc a) ".f5"))) (.let_ (.acut (.proj (.loc a) ".f5") (.proj (.loc a) ".f6")) (.proj (.loc a) ".f5")) (.let_ (.aidx .checked (.proj (.loc a) ".f2") (.proj (.loc a) ".f3")) (.let_ (.app (.proj (.loc a) ".f0") (.argCons ".f0" (.var 0) .recNil)) (.let_ (.app (lowerBoundFi K) (.argCons ".f0" (.proj (.loc a) ".f5") (.argCons ".f1" keyLam (.argCons ".f2" (.var 0) (.argCons ".f3" (.lit (.long 0)) (.argCons ".f4" (.proj (.loc a) ".f6") .recNil)))))) (.ite (.op2 (.cmp .eq .long) (.var 0) (.proj (.loc a) ".f6")) (.let_ (.app (.proj (.loc a) ".f1") (.argCons ".f0" (.var 2) (.argCons ".f1" (.proj (.loc a) ".f4") .recNil))) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.loc a) ".f5") (.var 1)) ".f0" (.var 2)) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.loc a) ".f5") (.var 2)) ".f1" (.var 1)) (.app (foldGroupsInt K) (.argCons ".f0" (.proj (.loc a) ".f0") (.argCons ".f1" (.proj (.loc a) ".f1") (.argCons ".f2" (.proj (.loc a) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1))) (.argCons ".f4" (.proj (.loc a) ".f4") (.argCons ".f5" (.proj (.loc a) ".f5") (.argCons ".f6" (.op2 (.arith .add .long) (.proj (.loc a) ".f6") (.lit (.long 1))) .recNil))))))))))) (.ite (.op2 (.cmp .eq K) (.proj (.aidx .checked (.proj (.loc a) ".f5") (.var 0)) ".f0") (.var 1)) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.loc a) ".f5") (.var 0)) ".f1" (.app (.proj (.loc a) ".f1") (.argCons ".f0" (.var 2) (.argCons ".f1" (.proj (.aidx .checked (.proj (.loc a) ".f5") (.var 0)) ".f1") .recNil)))) (.app (foldGroupsInt K) (.argCons ".f0" (.proj (.loc a) ".f0") (.argCons ".f1" (.proj (.loc a) ".f1") (.argCons ".f2" (.proj (.loc a) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1))) (.argCons ".f4" (.proj (.loc a) ".f4") (.argCons ".f5" (.proj (.loc a) ".f5") (.argCons ".f6" (.proj (.loc a) ".f6") .recNil))))))))) (.let_ (.app (.proj (.loc a) ".f1") (.argCons ".f0" (.var 2) (.argCons ".f1" (.proj (.loc a) ".f4") .recNil))) (.let_ (.app pushDownFromTo (.argCons ".f0" (.proj (.loc a) ".f5") (.argCons ".f1" (.var 1) (.argCons ".f2" (.proj (.loc a) ".f6") .recNil)))) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.loc a) ".f5") (.var 2)) ".f0" (.var 3)) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.loc a) ".f5") (.var 3)) ".f1" (.var 2)) (.app (foldGroupsInt K) (.argCons ".f0" (.proj (.loc a) ".f0") (.argCons ".f1" (.proj (.loc a) ".f1") (.argCons ".f2" (.proj (.loc a) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1))) (.argCons ".f4" (.proj (.loc a) ".f4") (.argCons ".f5" (.proj (.loc a) ".f5") (.argCons ".f6" (.op2 (.arith .add .long) (.proj (.loc a) ".f6") (.lit (.long 1))) .recNil)))))))))))))))))) :=
  Step.betaFix .loc

/-- `foldGroups` at keys of the primitive type `K`. -/
def foldGroupsG (K : Prim) : Term :=
  (.fixfn (.app (foldGroupsInt K) (.argCons ".f0" (.proj (.var 0) ".f0") (.argCons ".f1" (.proj (.var 0) ".f1") (.argCons ".f2" (.proj (.var 0) ".f2") (.argCons ".f3" (.lit (.long 0)) (.argCons ".f4" (.proj (.var 0) ".f3") (.argCons ".f5" (.anew (.alen (.proj (.var 0) ".f2"))) (.argCons ".f6" (.lit (.long 0)) .recNil)))))))))

/-- `foldGroups` at keys that are `long`. -/
def foldGroupsFn : Term := foldGroupsG .long

/-- `foldGroups`'s own code, called on `v`. -/
abbrev fgStart (K : Prim) (v : Term) : Term :=
  (.app (foldGroupsInt K) (.argCons ".f0" (.proj v ".f0") (.argCons ".f1" (.proj v ".f1") (.argCons ".f2" (.proj v ".f2") (.argCons ".f3" (.lit (.long 0)) (.argCons ".f4" (.proj v ".f3") (.argCons ".f5" (.anew (.alen (.proj v ".f2"))) (.argCons ".f6" (.lit (.long 0)) .recNil))))))))

theorem foldGroupsFn_callv {μ : Store} {v : Term} (hv : Value v) [Closed v] :
    Step μ (.app (foldGroupsG K) v) μ (fgStart K v) := by
  have h : Step μ (.app (foldGroupsG K) v) μ _ := Step.betaFix hv
  simp only [unfolds] at h
  exact h

/-! ## Steps that are known from the type of what takes them -/

/--
A write to a member of a record, of a value, where the write has a type: it
is a step, and what it stores is a copy of the value over what the member
held.
-/
theorem rset_step {S : Ctx} {μ : Store} {rv : Term} {l : String} {v : Term} {A : Ty}
    (hok : StoreOk S μ) (ht : HasType S [] (.rset rv l v) A) (hrv : Value rv) (hv : Value v) :
    ∃ (b jb : Nat) (ls : List String) (cs : Cells) (k : Nat) (d : Option Term) (μ' : Store)
      (c : Option Term),
      RecRef rv b jb ∧ nth? μ b = some (.record ls cs) ∧ idx? (viewLabels ls jb) l = some k ∧
      nth? cs (k + jb) = some d ∧ CopyAll μ [d] [some v] μ' [c] ∧
      Step μ (.rset rv l v) (setCell μ' b (k + jb) c) (.lit .unit) := by
  rcases progress hok ht with hval | ⟨μ2, t2, hst⟩ | ⟨q, hq⟩
  · cases hval
  · cases hst with
    | projWrite _ hr hb hi hd hcopy =>
      exact ⟨_, _, _, _, _, _, _, _, hr, hb, hi, hd, hcopy, .projWrite hv hr hb hi hd hcopy⟩
    | rsetE h => exact (hrv.no_step h).elim
    | rsetV _ h => exact (hv.no_step h).elim
  · cases hq with
    | rsetE h => exact (hrv.no_fault h).elim
    | rsetV _ h => exact (hv.no_fault h).elim

theorem KeptBelow.ext {μ0 μ μ' : Store} (h : KeptBelow r μ0 μ) (e : Ext μ μ') :
    KeptBelow r μ0 μ' := by
  intro l cs hl h0
  obtain ⟨cs', h1, h2⟩ := h l cs hl h0
  exact ⟨cs', e.nth h1, h2⟩

theorem KeptBelow.arrays {μ0 μ μ' : Store} (h : KeptBelow r μ0 μ)
    (e : ∀ l cs, l ≠ r → nth? μ l = some (.array cs) → nth? μ' l = some (.array cs)) :
    KeptBelow r μ0 μ' := by
  intro l cs hl h0
  obtain ⟨cs', h1, h2⟩ := h l cs hl h0
  exact ⟨cs', e l cs' (Nat.ne_of_lt hl) h1, h2⟩

theorem Kept.ext {μ μ' : Store} (e : Ext μ μ') : Kept μ μ' :=
  fun _ cs h => ⟨cs, e.nth h, .refl cs⟩

/-- Every cell is written, with a value of which `V` holds. -/
def AllV (V : Term → Prop) : Cells → Prop
  | [] => True
  | none :: _ => False
  | some v :: cs => V v ∧ AllV V cs

/-! ## What the type of the array of groups says of its keys -/

/-- The keys of the cells that are written, from the type of the groups. -/
theorem gkeys_of_typed {S : Ctx} {μ : Store} {dcs : Cells} {Rr : Ty} (hok : StoreOk S μ)
    (h0 : Rr.field? ".f0" = some (.prim K))
    (hct : ∀ m y, nth? dcs m = some (some y) → Value y ∧ HasType S [] y (.record Rr)) (w : Nat)
    (hw : ∀ m, m < w → ∃ x, nth? dcs m = some (some x)) : GKeys K μ dcs w := by
  intro m hm
  obtain ⟨x, hx⟩ := hw m hm
  obtain ⟨hxv, hxt⟩ := hct m x hx
  obtain ⟨b, jb, ls, cs, k0, hr, hb, hi0, hc0⟩ := proj_shape hok hxv (.proj hxt h0)
  refine ⟨x, b, jb, ls, cs, k0, hx, hxv, hr, hb, hi0, ?_⟩
  rcases hc0 with h | ⟨y, hc, hy, S2, _, hyt⟩
  · exact .inl h
  · obtain ⟨c, rfl, hcp⟩ := canon_prim hy hyt
    exact .inr ⟨c, hc, hcp⟩

/-! ## A new group -/

theorem SoundOut.of_eq {T Q : Nat → Prop} {μ μ' : Store} (h : SoundOut R T Q μ)
    (he : ∀ l o, ¬ Q l → nth? μ' l = some o → nth? μ l = some o) : SoundOut R T Q μ' :=
  fun l o hq hl => h l o hq (he l o hq hl)

/--
A cell of the array being filled is given a new record, a copy of its key
`gk` is written and then a copy of its value: the store is written afterwards
where it was before. Between the first step and the last the new record is
not, and nothing looks.
-/
theorem pair_sound2 {M T : Nat → Prop} {S : Ctx} {μ μ2 μ3 : Store} {dcs : Cells} {j : Nat}
    {gk v : Term} {c0 c : Option Term} (hμ : SoundM R M μ) (hfr : Framed T μ)
    (hok : StoreOk S μ) (hsub : ∀ l, M l → T l) (hMr : M r)
    (hr : nth? μ r = some (.array dcs)) (hgok : gk.Ok R) (hgc : gk.Clean T)
    (hgb : gk.Clean (fun l => μ.length ≤ l)) (hvok : v.Ok R) (hvc : v.Clean T)
    (hvb : v.Clean (fun l => μ.length ≤ l))
    (hcopy0 : CopyAll (setCell (μ ++ [.record [".f0", ".f1"] [none, none]]) r j
      (some (.loc μ.length))) [none] [some gk] μ2 [c0])
    (hcopy : CopyAll (setCell μ2 μ.length 0 c0) [none] [some v] μ3 [c]) :
    SoundM R M (setCell μ3 μ.length 1 c) := by
  have hrl : r < μ.length := nth?_lt _ _ _ hr
  have hbr : μ.length ≠ r := by omega
  have hfr1 := hfr.tail hok (μ3 := μ ++ [.record [".f0", ".f1"] [none, none]]) (by grows)
  have hTb : (fun l => T l ∨ (μ.length ≤ l ∧
      l < (μ ++ [Obj.record [".f0", ".f1"] [none, none]]).length)) μ.length :=
    .inr ⟨Nat.le_refl _, by simp⟩
  have hfrA := hfr1.setCell_marked (k := j) (c := some (.loc μ.length)) (.inl (hsub r hMr))
  have hbA : nth? (setCell (μ ++ [.record [".f0", ".f1"] [none, none]]) r j
      (some (.loc μ.length))) μ.length = some (.record [".f0", ".f1"] [none, none]) :=
    (nth?_setCell_ne hbr).trans (nth?_append_length _ _)
  have hsoA := (hμ.out (Q := fun l => T l ∨ (μ.length ≤ l ∧
      l < (μ ++ [Obj.record [".f0", ".f1"] [none, none]]).length))).of_eq
    (μ' := setCell (μ ++ [.record [".f0", ".f1"] [none, none]]) r j (some (.loc μ.length))) (by
      intro l o hq hl
      have hlb : l ≠ μ.length := fun e => hq (e ▸ hTb)
      have hlr : l ≠ r := fun e => hq (.inl (e ▸ hsub r hMr))
      rw [nth?_setCell_ne hlr] at hl
      rcases nth?_append_cases μ _ l o hl with h | ⟨h, _⟩
      · exact h
      · exact (hlb h).elim)
  have hgc' : CellsClean (fun l => T l ∨ (μ.length ≤ l ∧
      l < (μ ++ [Obj.record [".f0", ".f1"] [none, none]]).length)) [some gk] :=
    CellsClean.cons_some (Term.Clean.or gk hgc (Term.Clean.mono (fun _ h => h.1) gk hgb)) .nil
  obtain ⟨hso2, hc0ok⟩ := hcopy0.okOut hsoA hfrA (CellsClean.cons_none .nil) hgc' ⟨hgok, trivial⟩
  obtain ⟨hfr2, _, hsame2⟩ := hcopy0.framed hfrA (CellsClean.cons_none .nil) hgc'
  have hb2 := (hsame2 _ hTb).trans hbA
  have hfrB := hfr2.setCell_marked (k := 0) (c := c0) hTb
  have hbB : nth? (setCell μ2 μ.length 0 c0) μ.length =
      some (.record [".f0", ".f1"] [c0, none]) := nth?_setCell_record hb2
  have hsoB := hso2.of_eq (μ' := setCell μ2 μ.length 0 c0) (by
      intro l o hq hl
      have hlb : l ≠ μ.length := fun e => hq (e ▸ hTb)
      rwa [nth?_setCell_ne hlb] at hl)
  have hvc' : CellsClean (fun l => T l ∨ (μ.length ≤ l ∧
      l < (μ ++ [Obj.record [".f0", ".f1"] [none, none]]).length)) [some v] :=
    CellsClean.cons_some (Term.Clean.or v hvc (Term.Clean.mono (fun _ h => h.1) v hvb)) .nil
  obtain ⟨hso3, hc3⟩ := hcopy.okOut hsoB hfrB (CellsClean.cons_none .nil) hvc' ⟨hvok, trivial⟩
  obtain ⟨hfr4, _, hsame⟩ := hcopy.framed hfrB (CellsClean.cons_none .nil) hvc'
  have hb3 := (hsame _ hTb).trans hbB
  refine ⟨fun l o hl => ?_, fun l hM => ?_⟩
  · by_cases hb : l = μ.length
    · subst hb
      rw [nth?_setCell_record hb3] at hl
      cases hl
      have : (Obj.record [".f0", ".f1"] (setNth [c0, none] 1 c)).ok R := by
        cases c0 with
        | none => exact hc0ok.elim
        | some k0 => exact ⟨hc0ok.1, hc3⟩
      exact ⟨fun _ => this, fun _ => .inl this⟩
    · rw [nth?_setCell_ne hb] at hl
      by_cases hT : T l
      · rw [hsame l (.inl hT), nth?_setCell_ne hb, hsame2 l (.inl hT)] at hl
        by_cases hlr : l = r
        · subst hlr
          rw [nth?_setCell_array (nth?_append_left _ _ _ _ hr)] at hl
          cases hl
          exact ⟨fun h => (h hMr).elim, fun _ => .inr ⟨_, rfl,
            cellsOpt_setNth dcs j _ (hμ.cells hr) trivial⟩⟩
        · rw [nth?_setCell_ne hlr] at hl
          rcases nth?_append_cases μ _ l o hl with h | ⟨h, _⟩
          · exact hμ.1 l o h
          · exact (hb h).elim
      · exact hso3 l o (fun h => h.elim hT (fun h => hb (by simp at h; omega))) hl
  · rw [length_setCell]
    have h1 := hμ.2 l hM
    have h2 := hfr4.bound _ hTb
    omega

/--
A cell of the array being filled is given a new record, its key is written
and then its value: the store is written afterwards where it was before.
Between the first step and the last the new record is not, and nothing looks.
-/
theorem pair_sound {M T : Nat → Prop} {S : Ctx} {μ μ3 : Store} {dcs : Cells} {j : Nat}
    {g : Const} {v : Term} {c : Option Term} (hμ : SoundM R M μ) (hfr : Framed T μ)
    (hok : StoreOk S μ) (hsub : ∀ l, M l → T l) (hMr : M r)
    (hr : nth? μ r = some (.array dcs)) (hvok : v.Ok R) (hvc : v.Clean T)
    (hvb : v.Clean (fun l => μ.length ≤ l))
    (hcopy : CopyAll (setCell (setCell (μ ++ [.record [".f0", ".f1"] [none, none]]) r j
      (some (.loc μ.length))) μ.length 0 (some (.lit g))) [none] [some v] μ3 [c]) :
    SoundM R M (setCell μ3 μ.length 1 c) :=
  pair_sound2 (gk := .lit g) hμ hfr hok hsub hMr hr (by simp [Term.Ok]) (by simp [Term.Clean])
    (by simp [Term.Clean]) hvok hvc hvb (CopyAll.shared Shared.lit .nil) hcopy

/-- The same of the `unsafeSetLength` a store holds. -/
theorem pair_cut2 {μ μ2 μ3 : Store} {j : Nat} {gk v : Term} {c0 c : Option Term}
    (hμ : StoreCutOk R μ) (hg : gk.cutOk R = true) (hv : v.cutOk R = true)
    (hcopy0 : CopyAll (setCell (μ ++ [.record [".f0", ".f1"] [none, none]]) r j
      (some (.loc μ.length))) [none] [some gk] μ2 [c0])
    (hcopy : CopyAll (setCell μ2 μ.length 0 c0) [none] [some v] μ3 [c]) :
    StoreCutOk R (setCell μ3 μ.length 1 c) := by
  have h1 : StoreCutOk R (setCell (μ ++ [.record [".f0", ".f1"] [none, none]]) r j
      (some (.loc μ.length))) :=
    (hμ.alloc (by simp [Obj.cutOk, cellsCutOk])).setCell (by simp [cellsCutOk, Term.cutOk])
  obtain ⟨h2, hc0⟩ := hcopy0.cutOk h1 (by simp [cellsCutOk, hg])
  obtain ⟨h3, hc⟩ := hcopy.cutOk (h2.setCell hc0) (by simp [cellsCutOk, hv])
  exact h3.setCell hc

/-- The same of the `unsafeSetLength` a store holds, where the key is a constant. -/
theorem pair_cut {μ μ3 : Store} {j : Nat} {g : Const} {v : Term} {c : Option Term}
    (hμ : StoreCutOk R μ) (hv : v.cutOk R = true)
    (hcopy : CopyAll (setCell (setCell (μ ++ [.record [".f0", ".f1"] [none, none]]) r j
      (some (.loc μ.length))) μ.length 0 (some (.lit g))) [none] [some v] μ3 [c]) :
    StoreCutOk R (setCell μ3 μ.length 1 c) :=
  pair_cut2 (gk := .lit g) hμ (by simp [Term.cutOk]) hv (CopyAll.shared Shared.lit .nil) hcopy

/-! ## What a proof about the loop has to say -/

/--
What a proof about the loop has to say of where a run of it can have got to,
`Q`, of the store, `P`, and of the values the loop is handed and hands on,
`V`: as `MwSpec` of `mergeWith`, and that the store stays as it should
through a record of such values, through such a value written to a member,
and through a new group, whose key is such a value and is stored as a copy.
-/
structure FgSpec (R : Term → Prop) (r : Nat) (gby f : Term) (NN : Nat) (Base : Nat → Prop)
    (μ0 : Store) (V : Term → Prop) (P : Store → Prop) (Q : Store → Term → Prop) : Prop where
  step : ∀ μ e μ2 e2, Step μ e μ2 e2 → Q μ e
  fault : ∀ μ e, Fault .error μ e → Q μ e
  written : ∀ μ l cs, P μ → nth? μ l = some (.array cs) → ¬ Base l →
    Written cs ∨ ∀ μ' e', Fault .unwritten μ' e' → Q μ' e'
  recw : ∀ μ l ls cs k, P μ → nth? μ l = some (.record ls cs) → nth? cs k = some none →
    ∀ μ' e', Fault .unwritten μ' e' → Q μ' e'
  g : GSpec R r P
  vlit : ∀ c, V (.lit c)
  vloc : ∀ l, V (.loc l)
  cell : ∀ μ l cs k x, P μ → nth? μ l = some (.array cs) → nth? cs k = some (some x) → V x
  rcell : ∀ μ l ls cs k x, P μ → nth? μ l = some (.record ls cs) → nth? cs k = some (some x) →
    V x
  alloc : ∀ μ ls cs, P μ → AllV V cs → P (μ ++ [.record ls cs])
  call : ∀ (fn : Term) (m : Nat) (T : Nat → Prop) (C : Term → Term) (μc μ' : Store) (S : Ctx)
      (A : Ty) (n : Nat) (e' : Term), fn = gby ∨ fn = f → m < NN → EvalCtx C → Framed T μc →
      (Term.app fn (.loc n)).Clean T → (∀ l, Base l → T l) → P μc → StoreOk S μc →
      HasType S [] (C (.app fn (.loc n))) A → StepsN m μc (C (.app fn (.loc n))) μ' e' →
      Q μ' e' ∨ ∃ j μv w Sv, j ≤ m ∧ Value w ∧ StepsN (m - j) μv (C w) μ' e' ∧ P μv ∧
        Framed T μv ∧ (∀ l, T l → nth? μv l = nth? μc l) ∧ Kept μc μv ∧ StoreOk Sv μv ∧
        HasType Sv [] (C w) A ∧ w.Clean T ∧ V w ∧ μc.length ≤ μv.length
  upd : ∀ (μ μ' : Store) (b k : Nat) (d c : Option Term) (v : Term), P μ → V v →
    CopyAll μ [d] [some v] μ' [c] → P (setCell μ' b k c)
  pair : ∀ (T : Nat → Prop) (S : Ctx) (μ μ2 μ3 : Store) (dcs : Cells) (j : Nat) (gk v : Term)
      (c0 c : Option Term), P μ → Framed T μ → StoreOk S μ → (∀ l, Base l → T l) →
      T r → nth? μ r = some (.array dcs) → V gk → gk.Clean T →
      gk.Clean (fun l => μ.length ≤ l) → V v → v.Clean T → v.Clean (fun l => μ.length ≤ l) →
      CopyAll (setCell (μ ++ [.record [".f0", ".f1"] [none, none]]) r j
        (some (.loc μ.length))) [none] [some gk] μ2 [c0] →
      CopyAll (setCell μ2 μ.length 0 c0) [none] [some v] μ3 [c] →
      P (setCell μ3 μ.length 1 c)
  final : ∀ μ' dcs', P μ' → nth? μ' r = some (.array dcs') → Written dcs' → KeptBelow r μ0 μ' →
    Q μ' (.loc r)

/-- Every run of `m` steps or fewer from here is where the proof says a run should be. -/
def Good (Q : Store → Term → Prop) (m : Nat) (μ : Store) (e : Term) : Prop :=
  ∀ m' μ' e', m' ≤ m → StepsN m' μ e μ' e' → Q μ' e'

variable {gby f : Term} {NN : Nat} {Base : Nat → Prop} {μ0 : Store} {V : Term → Prop}
  {P : Store → Prop} {Q : Store → Term → Prop}

/-- By way of a run that is known. -/
theorem FgSpec.reaches (spec : FgSpec R r gby f NN Base μ0 V P Q) {m : Nat} {μ : Store}
    {e : Term} {S : Ctx} {A : Ty} {Φ : Store → Term → Prop} (hr : Reaches μ e Φ)
    (hok : StoreOk S μ) (ht : HasType S [] e A)
    (k : ∀ μ1 e1 S1, Φ μ1 e1 → StoreOk S1 μ1 → HasType S1 [] e1 A → Good Q m μ1 e1) :
    Good Q m μ e := by
  intro m' μ' e' hm h'
  obtain ⟨μ1, e1, hs, hφ⟩ := hr S A hok ht
  obtain ⟨S1, hok1, ht1⟩ := hs.preserves hok ht
  rcases StepsN.past hs h' with ⟨μ2, e2, hst⟩ | ⟨m1, hm1, h1⟩
  · exact spec.step _ _ _ _ hst
  · exact k μ1 e1 S1 hφ hok1 ht1 m1 μ' e' (by omega) h1

theorem FgSpec.at_fault (spec : FgSpec R r gby f NN Base μ0 V P Q) {m : Nat} {μ : Store}
    {e : Term} (hq : Fault .error μ e) : Good Q m μ e := by
  intro m' μ' e' _ h'
  cases h' with
  | refl => exact spec.fault _ _ hq
  | step hs _ => exact (hq.no_step hs).elim

theorem FgSpec.at_unwritten (spec : FgSpec R r gby f NN Base μ0 V P Q) {m : Nat} {μ : Store}
    {e : Term} (hq : Fault .unwritten μ e) (hQ : ∀ μ' e', Fault .unwritten μ' e' → Q μ' e') :
    Good Q m μ e := by
  intro m' μ' e' _ h'
  cases h' with
  | refl => exact hQ _ _ hq
  | step hs _ => exact (hq.no_step hs).elim

/-- By way of a run to a store and a term that are known. -/
theorem FgSpec.to (spec : FgSpec R r gby f NN Base μ0 V P Q) {m : Nat} {μ μ1 : Store}
    {e e1 : Term} {S : Ctx} {A : Ty} (hr : Reaches μ e (fun μ' e' => μ' = μ1 ∧ e' = e1))
    (hok : StoreOk S μ) (ht : HasType S [] e A)
    (k : ∀ μ', μ1 = μ' → ∀ S1, StoreOk S1 μ' → HasType S1 [] e1 A → Good Q m μ' e1) :
    Good Q m μ e :=
  spec.reaches hr hok ht (fun _ _ S1 h hok1 ht1 => by
    obtain ⟨rfl, rfl⟩ := h
    exact k _ rfl S1 hok1 ht1)

/-- By way of a step. -/
theorem FgSpec.by_step (spec : FgSpec R r gby f NN Base μ0 V P Q) {m : Nat} {μ μ1 : Store}
    {e e1 : Term} {S : Ctx} {A : Ty} (hst : Step μ e μ1 e1) (hok : StoreOk S μ)
    (ht : HasType S [] e A)
    (k : ∀ μ', μ1 = μ' → ∀ S1, StoreOk S1 μ' → HasType S1 [] e1 A → Good Q m μ' e1) :
    Good Q m μ e :=
  spec.to (Reaches.step hst (Reaches.done ⟨rfl, rfl⟩)) hok ht k

/-- By way of a run of what a `let` binds. -/
theorem FgSpec.to_let (spec : FgSpec R r gby f NN Base μ0 V P Q) {m : Nat} {μ : Store}
    {e rest : Term} {S : Ctx} {A : Ty} {Q1 : Store → Term → Prop}
    (hr : Reaches μ e (fun μ' e' => ∃ e0, Q1 μ' e0 ∧ e' = .let_ e0 rest))
    (hok : StoreOk S μ) (ht : HasType S [] e A)
    (k : ∀ μ1 e0 S1, Q1 μ1 e0 → StoreOk S1 μ1 → HasType S1 [] (.let_ e0 rest) A →
      Good Q m μ1 (.let_ e0 rest)) : Good Q m μ e :=
  spec.reaches hr hok ht (fun _ _ S1 h hok1 ht1 => by
    obtain ⟨e0, hq, rfl⟩ := h
    exact k _ e0 S1 hq hok1 ht1)

/-- By way of a call of one of the two functions the loop is handed. -/
theorem FgSpec.good_call (spec : FgSpec R r gby f NN Base μ0 V P Q) {fn : Term}
    (hfn : fn = gby ∨ fn = f) {m : Nat} {T : Nat → Prop} {C : Term → Term} {μc : Store}
    {S : Ctx} {A : Ty} {n : Nat} (hm : m < NN) (hC : EvalCtx C) (hfr : Framed T μc)
    (hcl : (Term.app fn (.loc n)).Clean T) (hbase : ∀ l, Base l → T l) (hP : P μc)
    (hok : StoreOk S μc) (ht : HasType S [] (C (.app fn (.loc n))) A)
    (k : ∀ μv w Sv, Value w → P μv → Framed T μv → (∀ l, T l → nth? μv l = nth? μc l) →
      Kept μc μv → μc.length ≤ μv.length → StoreOk Sv μv → HasType Sv [] (C w) A →
      w.Clean T → V w → Good Q m μv (C w)) :
    Good Q m μc (C (.app fn (.loc n))) := by
  intro m' μ' e' hm' h'
  rcases spec.call fn m' T C μc μ' S A n e' hfn (by omega) hC hfr hcl hbase hP hok ht h' with
    hQ | ⟨j, μv, w, Sv, hj, hw, hrest, hPv, hfrv, heq, hkept, hokv, htv, hwc, hVw, hlen⟩
  · exact hQ
  · exact k μv w Sv hw hPv hfrv heq hkept hlen hokv htv hwc hVw (m' - j) μ' e' (by omega) hrest

/-! ## The loop -/

/-- The record of the loop's arguments. -/
abbrev fgRec (gby f : Term) (xs i : Nat) (z : Term) (r ge : Nat) : Obj :=
  .record [".f0", ".f1", ".f2", ".f3", ".f4", ".f5", ".f6"]
    [some gby, some f, some (.loc xs), some (.lit (.long (Int64.ofNat i))), some z,
      some (.loc r), some (.lit (.long (Int64.ofNat ge)))]

theorem Good.value {m : Nat} {μ : Store} {e : Term} (hv : Value e) (hq : Q μ e) :
    Good Q m μ e := by
  intro m' μ' e' _ h'
  obtain ⟨rfl, rfl⟩ := h'.of_value hv
  exact hq

/-- A value a proof knows of: one it has, a constant or an address. -/
syntax "val1 " term:max : tactic
macro_rules | `(tactic| val1 $spec) => `(tactic| first
  | assumption | exact FgSpec.vlit $spec _ | exact FgSpec.vloc $spec _)

/-- The members of a record a proof adds to the store are values it knows of. -/
syntax "vals " term:max : tactic
macro_rules | `(tactic| vals $spec) => `(tactic| first
  | exact trivial
  | exact ⟨by val1 $spec, trivial⟩
  | exact ⟨by val1 $spec, by val1 $spec, trivial⟩
  | exact ⟨by val1 $spec, by val1 $spec, by val1 $spec, trivial⟩
  | exact ⟨by val1 $spec, by val1 $spec, by val1 $spec, by val1 $spec, trivial⟩
  | exact ⟨by val1 $spec, by val1 $spec, by val1 $spec, by val1 $spec, by val1 $spec, trivial⟩
  | exact ⟨by val1 $spec, by val1 $spec, by val1 $spec, by val1 $spec, by val1 $spec,
      by val1 $spec, trivial⟩
  | exact ⟨by val1 $spec, by val1 $spec, by val1 $spec, by val1 $spec, by val1 $spec,
      by val1 $spec, by val1 $spec, trivial⟩)

/--
The call of the loop with what is left of the sequence, as each turn ends
with it. The loop is `L`: `foldGroupsInt`, or the one whose key function is
a closure.
-/
abbrev fgTail (L : Term) (a : Nat) (e6 : Term) : Term :=
  .app L (.argCons ".f0" (.proj (.loc a) ".f0") (.argCons ".f1" (.proj (.loc a) ".f1") (.argCons ".f2" (.proj (.loc a) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1))) (.argCons ".f4" (.proj (.loc a) ".f4") (.argCons ".f5" (.proj (.loc a) ".f5") (.argCons ".f6" e6 .recNil)))))))

/--
A turn of the loop `L` from where the key `w` of the element `x` is known:
it finds the key's place in the groups there are, and writes a new group or
the new value of the one that is there.
-/
abbrev fgKont (K : Prim) (L : Term) (a : Nat) (x w : Term) : Term :=
  (.let_ w (.let_ (.app (lowerBoundFi K) (.argCons ".f0" (.proj (.loc a) ".f5") (.argCons ".f1" keyLam (.argCons ".f2" (.var 0) (.argCons ".f3" (.lit (.long 0)) (.argCons ".f4" (.proj (.loc a) ".f6") .recNil)))))) (.ite (.op2 (.cmp .eq .long) (.var 0) (.proj (.loc a) ".f6")) (.let_ (.app (.proj (.loc a) ".f1") (.argCons ".f0" x (.argCons ".f1" (.proj (.loc a) ".f4") .recNil))) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.loc a) ".f5") (.var 1)) ".f0" (.var 2)) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.loc a) ".f5") (.var 2)) ".f1" (.var 1)) (.app L (.argCons ".f0" (.proj (.loc a) ".f0") (.argCons ".f1" (.proj (.loc a) ".f1") (.argCons ".f2" (.proj (.loc a) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1))) (.argCons ".f4" (.proj (.loc a) ".f4") (.argCons ".f5" (.proj (.loc a) ".f5") (.argCons ".f6" (.op2 (.arith .add .long) (.proj (.loc a) ".f6") (.lit (.long 1))) .recNil))))))))))) (.ite (.op2 (.cmp .eq K) (.proj (.aidx .checked (.proj (.loc a) ".f5") (.var 0)) ".f0") (.var 1)) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.loc a) ".f5") (.var 0)) ".f1" (.app (.proj (.loc a) ".f1") (.argCons ".f0" x (.argCons ".f1" (.proj (.aidx .checked (.proj (.loc a) ".f5") (.var 0)) ".f1") .recNil)))) (.app L (.argCons ".f0" (.proj (.loc a) ".f0") (.argCons ".f1" (.proj (.loc a) ".f1") (.argCons ".f2" (.proj (.loc a) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1))) (.argCons ".f4" (.proj (.loc a) ".f4") (.argCons ".f5" (.proj (.loc a) ".f5") (.argCons ".f6" (.proj (.loc a) ".f6") .recNil))))))))) (.let_ (.app (.proj (.loc a) ".f1") (.argCons ".f0" x (.argCons ".f1" (.proj (.loc a) ".f4") .recNil))) (.let_ (.app pushDownFromTo (.argCons ".f0" (.proj (.loc a) ".f5") (.argCons ".f1" (.var 1) (.argCons ".f2" (.proj (.loc a) ".f6") .recNil)))) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.loc a) ".f5") (.var 2)) ".f0" (.var 3)) (.let_ (.rset (.acell .checked [".f0", ".f1"] (.proj (.loc a) ".f5") (.var 3)) ".f1" (.var 2)) (.app L (.argCons ".f0" (.proj (.loc a) ".f0") (.argCons ".f1" (.proj (.loc a) ".f1") (.argCons ".f2" (.proj (.loc a) ".f2") (.argCons ".f3" (.op2 (.arith .add .long) (.proj (.loc a) ".f3") (.lit (.long 1))) (.argCons ".f4" (.proj (.loc a) ".f4") (.argCons ".f5" (.proj (.loc a) ".f5") (.argCons ".f6" (.op2 (.arith .add .long) (.proj (.loc a) ".f6") (.lit (.long 1))) .recNil))))))))))))))))

set_option maxHeartbeats 8000000 in
/--
The end of a turn: the record of the next turn's arguments is made and
marked, and the loop is called with it.
-/
theorem fg_next {gk L : Term} (spec : FgSpec R r gk f NN Base μ0 V P Q) (hLv : Value L)
    [Closed L] (hgv : Value gby) (hfv : Value f)
    {z : Term} (hzv : Value z) (hVg : V gby) (hVf : V f) (hVz : V z) {xs : Nat} {m k : Nat}
    (next : ∀ (i ge : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty)
      (scs dcs : Cells),
      nth? μ a = some (fgRec gby f xs i z r ge) → nth? μ xs = some (.array scs) →
      nth? μ r = some (.array dcs) → scs.length - i ≤ k → i ≤ scs.length → ge ≤ i →
      scs.length = dcs.length → FilledTo ge dcs → Framed T μ → T r → T a → ¬ T xs →
      gby.Clean T → f.Clean T → z.Clean T → CellsClean T dcs → (∀ l, Base l → T l) → P μ →
      KeptBelow r μ0 μ → StoreOk S μ → HasType S [] (.app L (.loc a)) A →
      Good Q m μ (.app L (.loc a)))
    {i ge ge' : Nat} {T : Nat → Prop} {μ : Store} {a : Nat} {S : Ctx} {A : Ty}
    {scs dcs : Cells} {e6 : Term}
    (he6 : (e6 = .proj (.loc a) ".f6" ∧ ge' = ge) ∨
      (e6 = .op2 (.arith .add .long) (.proj (.loc a) ".f6") (.lit (.long 1)) ∧ ge' = ge + 1))
    (ha : nth? μ a = some (fgRec gby f xs i z r ge)) (hxs : nth? μ xs = some (.array scs))
    (hr : nth? μ r = some (.array dcs)) (hk : scs.length - (i + 1) ≤ k) (hi : i + 1 ≤ scs.length)
    (hge : ge' ≤ i + 1) (hlen : scs.length = dcs.length) (hf : FilledTo ge' dcs)
    (hfr : Framed T μ) (hTr : T r) (hTxs : ¬ T xs) (hgc : gby.Clean T) (hfc : f.Clean T)
    (hzc : z.Clean T) (hcc : CellsClean T dcs) (hbase : ∀ l, Base l → T l) (hP : P μ)
    (hK : KeptBelow r μ0 μ) (hok : StoreOk S μ)
    (ht : HasType S [] (.let_ (.lit .unit) (fgTail L a e6)) A) :
    Good Q m μ (.let_ (.lit .unit) (fgTail L a e6)) := by
  have hacl : CellsClean (fun l => μ.length ≤ l) _ := hok.closed ha
  have hgcl : gby.Clean (fun l => μ.length ≤ l) := hacl gby (by simp)
  have hfcl : f.Clean (fun l => μ.length ≤ l) := hacl f (by simp)
  have hzcl : z.Clean (fun l => μ.length ≤ l) := hacl z (by simp)
  have hdcl : CellsClean (fun l => μ.length ≤ l) dcs := hok.closed hr
  rcases he6 with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ <;>
  · apply spec.to (hok := hok) (ht := ht)
    · adv
      exact Reaches.done ⟨rfl, rfl⟩
    intro μ8 hμ8 S1 hok1 ht1
    have hext : Ext μ μ8 := by rw [← hμ8]; grows
    refine next (i + 1) _ (fun l => T l ∨ (μ.length ≤ l ∧ l < μ8.length)) μ8 _ S1 A scs dcs
      ?ha (hext.nth hxs) (hext.nth hr) hk hi hge hlen hf (hfr.tail hok hext) (.inl hTr) ?hTa
      (fun h => h.elim hTxs (fun h => Nat.not_le.mpr (nth?_lt _ _ _ hxs) h.1))
      (Term.Clean.or gby hgc (Term.Clean.mono (fun _ h => h.1) gby hgcl))
      (Term.Clean.or f hfc (Term.Clean.mono (fun _ h => h.1) f hfcl))
      (Term.Clean.or z hzc (Term.Clean.mono (fun _ h => h.1) z hzcl))
      (CellsClean.or hcc (CellsClean.mono (fun _ h => h.1) hdcl))
      (fun l h => .inl (hbase l h)) ?hP (hK.ext hext) hok1 ht1
    case ha =>
      simp only [fgRec]
      first
        | (rw [int64_ofNat_succ', int64_ofNat_succ', ← hμ8]; sta)
        | (rw [int64_ofNat_succ', ← hμ8]; sta)
    case hTa =>
      rw [← hμ8]
      simp only [List.length_append, List.length_cons, List.length_nil]
      exact .inr (by omega)
    case hP =>
      rw [← hμ8]
      refine spec.alloc _ _ _ (spec.alloc _ _ _ (spec.alloc _ _ _ (spec.alloc _ _ _
        (spec.alloc _ _ _ (spec.alloc _ _ _ (spec.alloc _ _ _ (spec.alloc _ _ _ hP
        ?_) ?_) ?_) ?_) ?_) ?_) ?_) ?_
      all_goals vals spec


theorem Term.Clean.ext {T T2 : Nat → Prop} {N : Nat} {e : Term} (h1 : e.Clean T)
    (h2 : e.Clean (fun l => N ≤ l)) (h : ∀ l, T2 l → T l ∨ N ≤ l) : e.Clean T2 :=
  Term.Clean.mono h e (Term.Clean.or e h1 h2)

theorem CellsClean.ext {T T2 : Nat → Prop} {N : Nat} {cs : Cells} (h1 : CellsClean T cs)
    (h2 : CellsClean (fun l => N ≤ l) cs) (h : ∀ l, T2 l → T l ∨ N ≤ l) : CellsClean T2 cs :=
  CellsClean.mono h (CellsClean.or h1 h2)

/--
The call of the function that folds, with the record of its two arguments
made: it leaves the run where it should be, or comes back with a value.
-/
theorem FgSpec.call_xy (spec : FgSpec R r gby f NN Base μ0 V P Q) {x y : Term} (hVx : V x)
    (hVy : V y) {m : Nat} (hm : m < NN) {C : Term → Term} (hC : EvalCtx C) {T : Nat → Prop}
    {μ : Store} {S : Ctx} {A : Ty} (hfr : Framed T μ) (hfc : f.Clean T) (hxc : x.Clean T)
    (hyc : y.Clean T) (hbase : ∀ l, Base l → T l) (hP : P μ)
    (hok : StoreOk S (μ ++ [.record [] []] ++ [.record [".f1"] [some y]] ++
      [.record [".f0", ".f1"] [some x, some y]]))
    (ht : HasType S [] (C (.app f (.loc (μ ++ [Obj.record [] []] ++
      [Obj.record [".f1"] [some y]]).length))) A)
    (k : ∀ μv v Sv, Value v → P μv → Framed T μv → (∀ l, T l → nth? μv l = nth? μ l) →
      Kept μ μv → μ.length ≤ μv.length → StoreOk Sv μv → HasType Sv [] (C v) A →
      v.Clean T → V v → Good Q m μv (C v)) :
    Good Q m (μ ++ [.record [] []] ++ [.record [".f1"] [some y]] ++
      [.record [".f0", ".f1"] [some x, some y]])
      (C (.app f (.loc (μ ++ [Obj.record [] []] ++ [Obj.record [".f1"] [some y]]).length))) := by
  obtain ⟨hfr1, _, hs1⟩ := Framed.append hfr (o := .record [] []) CellsClean.nil
  obtain ⟨hfr2, _, hs2⟩ := Framed.append hfr1 (o := .record [".f1"] [some y])
    (CellsClean.cons_some hyc .nil)
  obtain ⟨hfr3, hn3, hs3⟩ := Framed.append hfr2 (o := .record [".f0", ".f1"] [some x, some y])
    (CellsClean.cons_some hxc (CellsClean.cons_some hyc .nil))
  have hP3 := spec.alloc _ [".f0", ".f1"] [some x, some y] (spec.alloc _ [".f1"] [some y]
    (spec.alloc _ [] [] hP (by vals spec)) (by vals spec)) (by vals spec)
  refine spec.good_call (.inr rfl) hm hC hfr3 ⟨hfc, hn3⟩ hbase hP3 hok ht ?_
  intro μv v Sv hv hPv hfrv heq hkept hlen hokv htv hvc hVv
  refine k μv v Sv hv hPv hfrv (fun l hl => ?_) ((Kept.ext (by grows)).trans hkept) ?_ hokv htv
    hvc hVv
  · rw [heq l hl, hs3 l hl, hs2 l hl, hs1 l hl]
  · simp only [List.length_append, List.length_cons, List.length_nil] at hlen
    omega

/-- The last turn: the array's length is set to the number of groups. -/
theorem fg_end (spec : FgSpec R r gby f NN Base μ0 V P Q) {z : Term} {xs i ge a m : Nat}
    {μ : Store} {S : Ctx} {A : Ty} {scs dcs : Cells}
    (ha : nth? μ a = some (fgRec gby f xs i z r ge)) (_hxs : nth? μ xs = some (.array scs))
    (hr : nth? μ r = some (.array dcs)) (hend : i = dcs.length) (hge : ge ≤ dcs.length)
    (hf : FilledTo ge dcs) (hP : P μ) (hK : KeptBelow r μ0 μ) (hok : StoreOk S μ)
    (ht : HasType S [] (.app (foldGroupsInt K) (.loc a)) A) :
    Good Q m μ (.app (foldGroupsInt K) (.loc a)) := by
  have hd63 := hok.arr_lt hr
  have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
  obtain ⟨hg0, hgn⟩ := int64_ofNat_toInt (by omega : ge < 2 ^ 63)
  subst hend
  apply spec.to (μ1 := setNth μ r (.array (dcs.take ge))) (e1 := .loc r) (hok := hok) (ht := ht)
  · have har' : nth? (setNth μ r (.array (dcs.take ge))) a =
        some (fgRec gby f xs dcs.length z r ge) := by
      rw [nth?_setNth_ne μ r a _ har]; exact ha
    apply Reaches.step foldGroupsInt_call
    adv
    apply Reaches.step (.let_ (.cut hr hg0 (by rw [hgn]; omega)))
    rw [hgn]
    adv
    exact Reaches.done ⟨rfl, rfl⟩
  · rintro _ rfl S1 hok1 ht1
    have htr : Tr R r μ (setNth μ r (.array (dcs.take ge))) := Tr.cut hr _
    exact Good.value .loc (spec.final _ _ (spec.g.tr _ _ htr hP)
      (nth?_setNth_eq _ _ _ (nth?_lt _ _ _ hr)) (hf.take hge) (hK.tr htr))

set_option maxHeartbeats 64000000 in
/--
A turn of the loop `L` from where the key of its element is known. The key
is what a call that was made in the store `μc` answered, and `μv` is the
store it left: every run from there is where the proof says a run should be,
given that every run of the loop from the next turn is.
-/
theorem fg_keyed {gk L : Term} (spec : FgSpec R r gk f NN Base μ0 V P Q) (hLv : Value L)
    [Closed L] (hgv : Value gby) (hfv : Value f)
    {z : Term} (hzv : Value z) (hVg : V gby) (hVf : V f) (hVz : V z) {xs : Nat} (hxr : xs ≠ r)
    {m : Nat} (hm : m < NN) {k : Nat}
    (ih : ∀ (i ge : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty)
      (scs dcs : Cells),
      nth? μ a = some (fgRec gby f xs i z r ge) → nth? μ xs = some (.array scs) →
      nth? μ r = some (.array dcs) → scs.length - i ≤ k → i ≤ scs.length → ge ≤ i →
      scs.length = dcs.length → FilledTo ge dcs → Framed T μ → T r → T a → ¬ T xs →
      gby.Clean T → f.Clean T → z.Clean T → CellsClean T dcs → (∀ l, Base l → T l) → P μ →
      KeptBelow r μ0 μ → StoreOk S μ → HasType S [] (.app L (.loc a)) A →
      Good Q m μ (.app L (.loc a)))
    {i ge : Nat} {T : Nat → Prop} {μ μc μv : Store} {a : Nat} {S Sv : Ctx} {A : Ty}
    {scs dcs : Cells} {x w : Term}
    (ha : nth? μ a = some (fgRec gby f xs i z r ge)) (hxs : nth? μ xs = some (.array scs))
    (hr : nth? μ r = some (.array dcs)) (hk : scs.length - i ≤ k + 1) (hx : i < scs.length)
    (hge : ge ≤ i) (hlen : scs.length = dcs.length) (hf : FilledTo ge dcs)
    (hTr : T r) (hTa : T a) (hTxs : ¬ T xs) (hgc : gby.Clean T) (hfc : f.Clean T)
    (hzc : z.Clean T) (hcc : CellsClean T dcs) (hbase : ∀ l, Base l → T l)
    (hK : KeptBelow r μ0 μ) (hok : StoreOk S μ) (hxv : Value x) [Closed x] {Ax : Ty}
    (hxt : HasType S [] x Ax) (hVx : V x) (hxc : x.Clean T) (hext : Ext μ μc)
    (hw : Value w) (hPv : P μv) (hfrv : Framed T μv) (heq : ∀ l, T l → nth? μv l = nth? μc l)
    (hkept : Kept μc μv) (hlenv : μc.length ≤ μv.length) (hokv : StoreOk Sv μv)
    (htv : HasType Sv [] (fgKont K L a x w) A) (hwc : w.Clean T) (hVw : V w) :
    Good Q m μv (fgKont K L a x w) := by
  have hx63 := hok.arr_lt hxs
  have hd63 := hok.arr_lt hr
  have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
  obtain ⟨hi0, hin⟩ := int64_ofNat_toInt (by omega : i < 2 ^ 63)
  obtain ⟨hg0, hgn⟩ := int64_ofNat_toInt (by omega : ge < 2 ^ 63)
  obtain ⟨gc, Rr, rfl, hgcp, hKa, hpt, h0⟩ : ∃ gc Rr, w = .lit gc ∧ gc.prim = K ∧
      K.isArith = true ∧ HasType Sv [] (.proj (.loc a) ".f5") (.arr (.record Rr)) ∧
      Rr.field? ".f0" = some (.prim K) := by
    cases htv with
    | let_ hw' hb =>
      cases hb with
      | let_ _ hb2 =>
        cases hb2 with
        | ite _ _ he =>
          cases he with
          | ite hc _ _ =>
            cases hc with
            | op2 hsig h1 h2 =>
              obtain ⟨hKa, rfl, -⟩ := cmp_sig hsig
              cases h2 with
              | var hl =>
                cases hl
                obtain ⟨gc, rfl, hgcp⟩ := canon_prim hw hw'
                cases h1 with
                | proj haid hf0 =>
                  cases haid with
                  | aidx ha5 _ =>
                    cases ha5 with
                    | proj hloc hfl =>
                      cases hloc with
                      | locRec hl5 => exact ⟨gc, _, rfl, hgcp, hKa, .proj (.locRec hl5) hfl, hf0⟩
  have hav : nth? μv a = some (fgRec gby f xs i z r ge) := by rw [heq a hTa]; exact hext.nth ha
  have hrv : nth? μv r = some (.array dcs) := by rw [heq r hTr]; exact hext.nth hr
  obtain ⟨scs1, hxsv, hle1⟩ := hkept xs scs (hext.nth hxs)
  have hKv : KeptBelow r μ0 μv := (hK.ext hext).kept hkept
  have hlv : μ.length ≤ μv.length := by
    have := hext.length_le
    omega
  have hrlv : r ≤ μv.length := Nat.le_of_lt (nth?_lt _ _ _ hrv)
  -- the keys of the groups there are
  have hst5 : Step μv (.proj (.loc a) ".f5") μv (.loc r) := .projRead .loc hav rfl rfl
  obtain ⟨X5, hok5, ht5⟩ := preservation hst5 hokv hpt
  obtain ⟨r', dcs', e5, hr5, hct⟩ := arr_shape hok5 .loc ht5
  cases e5
  rw [hrv] at hr5
  cases hr5
  have hgk : GKeys K μv dcs ge := gkeys_of_typed hok5 h0 hct ge hf.1
  have hgi : (Int64.ofNat ge).toInt = ge := by omega
  have hz0 : (0 : Int64).toInt = 0 := by decide
  -- the place of the key
  apply spec.to_let (hok := hokv) (ht := htv)
  · adv
    refine Reaches.let_ (lowerBound_runs (R := R) (r := r) hKa hgcp hrv hgk (by omega) hd63 ge 0
      (Int64.ofNat ge) _ _ (by sta) (by grows) ?tr (by omega) (fun _ => by omega) (by omega))
      (fun μ' e' hq => Reaches.done ⟨e', hq, rfl⟩)
    refine Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.snoc' (Tr.refl μv)
      ?_ ?_ hrlv) ?_ ?_ hrlv) ?_ ?_ hrlv) ?_ ?_ hrlv) ?_ ?_ hrlv) ?_ ?_ hrlv
    all_goals first
      | (intro M hM; okk)
      | (intro hC; first | rfl | (simp [Obj.cutOk, cellsCutOk, Term.cutOk]; done))
  intro μ2 e0 S2 hq hok2 ht2
  rcases hq with ⟨jv, rfl, hj1, hj2, hj3, hext2, htr2⟩ | ⟨hq, hnk⟩
  rotate_left
  · apply Classical.byContradiction
    intro hnot
    apply hnk
    intro m1 x1 b1 jb1 ls1 cs1 k1 hm1 h1 h2 h3 h4 h5
    exact hnot (spec.at_unwritten (.let_ hq) (spec.recw _ _ _ _ _ hPv h3 h5))
  have hP2 : P μ2 := spec.g.tr _ _ htr2 hPv
  obtain ⟨T2, hsub2, hnew2, hfr2⟩ : ∃ T2 : Nat → Prop, (∀ l, T l → T2 l) ∧
      (∀ l, T2 l → T l ∨ μv.length ≤ l) ∧ Framed T2 μ2 :=
    ⟨_, fun _ h => .inl h, fun _ h => h.imp id (·.1), hfrv.tail hokv hext2⟩
  have ha2 := hext2.nth hav
  have hr2 := hext2.nth hrv
  have hxs2 := hext2.nth hxsv
  have hK2 := hKv.ext hext2
  have hacl : CellsClean (fun l => μv.length ≤ l) _ := hokv.closed hav
  have hgc2 : gby.Clean T2 := (hgc.ext (hacl gby (by simp)) hnew2)
  have hfc2 : f.Clean T2 := (hfc.ext (hacl f (by simp)) hnew2)
  have hzc2 : z.Clean T2 := (hzc.ext (hacl z (by simp)) hnew2)
  have hcc2 : CellsClean T2 dcs := hcc.ext (hokv.closed hrv) hnew2
  have hxc2 : x.Clean T2 := hxc.ext (Term.Clean.mono (fun l (h : μv.length ≤ l) =>
    (by have := hok.1; omega : S.length ≤ l)) x hxt.closed) hnew2
  have hbase2 : ∀ l, Base l → T2 l := fun l h => hsub2 l (hbase l h)
  have hTxs2 : ¬ T2 xs := fun h => (hnew2 xs h).elim hTxs
    (fun h => by have := nth?_lt _ _ _ hxsv; omega)
  have hj0 : 0 ≤ jv.toInt := by omega
  have hsl : scs1.length = scs.length := hle1.1
  by_cases hje : jv = Int64.ofNat ge
  · -- a new group, after the others
    subst hje
    apply spec.to (μ1 := μ2 ++ [.record [] []] ++ [.record [".f1"] [some z]] ++
      [.record [".f0", ".f1"] [some x, some z]]) (hok := hok2) (ht := ht2)
    · adv
      exact Reaches.done ⟨rfl, rfl⟩
    rintro _ rfl S3 hok3 ht3
    refine spec.call_xy hVx hVz hm (C := fun t => .let_ t _) (EvalCtx.let_ _) hfr2 hfc2 hxc2
      hzc2 hbase2 hP2 hok3 ht3 ?_
    intro μ4 v S4 hv hP4 hfr4 heq4 hkept4 hlen4 hok4 ht4 hvc hVv
    obtain ⟨Av, hvt⟩ : ∃ Av, HasType S4 [] v Av := by
      cases ht4 with
      | let_ h _ => exact ⟨_, h⟩
    haveI : Closed v := hvt.closedTm
    have hvb : v.Clean (fun l => μ4.length ≤ l) := by rw [hok4.1]; exact hvt.closed
    have ha4 : nth? μ4 a = some (fgRec gby f xs i z r ge) := by
      rw [heq4 a (hsub2 a hTa)]; exact ha2
    have hr4 : nth? μ4 r = some (.array dcs) := by rw [heq4 r (hsub2 r hTr)]; exact hr2
    obtain ⟨scs4, hxs4, hle4⟩ := hkept4 xs scs1 hxs2
    have hK4 := hK2.kept hkept4
    have hgl : ge < dcs.length := by omega
    have hblank : nth? dcs (Int64.ofNat ge).toInt.toNat = some none := by
      rw [hgn]; exact hf.2 ge (Nat.le_refl _) hgl
    have hab : a ≠ μ4.length := Nat.ne_of_lt (nth?_lt _ _ _ ha4)
    have hrb : r ≠ μ4.length := Nat.ne_of_lt (nth?_lt _ _ _ hr4)
    apply spec.to (μ1 := μ4) (hok := hok4) (ht := ht4)
    · adv
      exact Reaches.done ⟨rfl, rfl⟩
    rintro _ rfl S5 hok5 ht5
    apply spec.by_step (.let_ (.rsetE (Step.cellNew (k := .checked) (ls := [".f0", ".f1"])
      hr4 hg0 hblank))) hok5 ht5
    rintro _ rfl S6 hok6 ht6
    have hb6 : nth? (setCell (μ4 ++ [.record [".f0", ".f1"] [none, none]]) r
        (Int64.ofNat ge).toInt.toNat (some (.loc μ4.length))) μ4.length =
        some (.record [".f0", ".f1"] [none, none]) :=
      (nth?_setCell_ne (Ne.symm hrb)).trans (nth?_append_length _ _)
    apply spec.by_step (.let_ (.projWrite .lit .loc hb6
      (rfl : idx? (viewLabels [".f0", ".f1"] 0) ".f0" = some 0)
      (rfl : nth? [none, none] (0 + 0) = some none) (CopyAll.shared Shared.lit .nil)))
      hok6 ht6
    rintro _ rfl S7 hok7 ht7
    have hcj : nth? (setNth dcs (Int64.ofNat ge).toInt.toNat (some (.loc μ4.length)))
        (Int64.ofNat ge).toInt.toNat = some (some (.loc μ4.length)) :=
      nth?_setNth_eq _ _ _ (by rw [hgn]; exact hgl)
    apply spec.to (hok := hok7) (ht := ht7)
    · adv
      exact Reaches.done ⟨rfl, rfl⟩
    rintro _ rfl S8 hok8 ht8
    obtain ⟨B8, hrs⟩ : ∃ B, HasType S8 [] (.rset (.loc μ4.length) ".f1" v) B := by
      cases ht8 with
      | let_ h _ => exact ⟨_, h⟩
    obtain ⟨b9, jb9, ls9, cs9, k9, d9, μ9, c9, hrr9, hb9, hi9, hd9, hcopy9, hst9⟩ :=
      rset_step hok8 hrs .loc hv
    cases hrr9
    rw [nth?_setCell_record hb6] at hb9
    cases hb9
    obtain rfl : k9 = 1 := Option.some.inj (hi9.symm.trans
      (rfl : idx? (viewLabels [".f0", ".f1"] 0) ".f1" = some 1))
    obtain rfl : d9 = none := Option.some.inj (hd9.symm.trans rfl)
    apply spec.by_step (.let_ hst9) hok8 ht8
    intro μ10 hμ10 S10 hok10 ht10
    have hTr2 := hsub2 r hTr
    have hTa2 := hsub2 a hTa
    have hP10 : P μ10 := by
      rw [← hμ10]
      exact spec.pair T2 S4 μ4 _ μ9 dcs _ (.lit gc) v _ c9 hP4 hfr4 hok4 hbase2 hTr2 hr4
        (spec.vlit _) (by simp [Term.Clean]) (by simp [Term.Clean]) hVv hvc hvb
        (CopyAll.shared Shared.lit .nil) hcopy9
    obtain ⟨hfrA, hnb, hsA⟩ := Framed.append hfr4 (o := .record [".f0", ".f1"] [none, none])
      (CellsClean.cons_none (CellsClean.cons_none .nil))
    have hfrB := hfrA.setCell_marked (k := (Int64.ofNat ge).toInt.toNat)
      (c := some (.loc μ4.length)) hTr2
    obtain ⟨hfrC, hsC⟩ := hfrB.setCell (k := 0) (c := some (.lit gc)) hnb
      (fun u hu => by cases hu; first | trivial | simp [Term.Clean])
    obtain ⟨hfrD, hcD, hsD⟩ := hcopy9.framed hfrC (CellsClean.cons_none .nil)
      (CellsClean.cons_some hvc .nil)
    obtain ⟨hfrE, hsE⟩ := hfrD.setCell (k := 1) (c := c9) hnb
      (fun u hu => by subst hu; exact hcD.head)
    have hfr10 : Framed T2 μ10 := hμ10 ▸ hfrE
    have hsame10 : ∀ l, T2 l → l ≠ r → nth? μ10 l = nth? μ4 l := by
      intro l hl hne
      rw [← hμ10, hsE l hl, hsD l hl, hsC l hl, nth?_setCell_ne hne, hsA l hl]
    have ha10 : nth? μ10 a = some (fgRec gby f xs i z r ge) := by
      rw [hsame10 a hTa2 har]; exact ha4
    have hr10 : nth? μ10 r = some (.array (setNth dcs ge (some (.loc μ4.length)))) := by
      rw [← hμ10, hsE r hTr2, hsD r hTr2, hsC r hTr2,
        nth?_setCell_array (nth?_append_left _ _ _ _ hr4), hgn]
    have harr : ∀ l cs, l ≠ r → nth? μ4 l = some (.array cs) →
        nth? μ10 l = some (.array cs) := by
      intro l cs hne hl
      have hlb : l ≠ μ4.length := Nat.ne_of_lt (nth?_lt _ _ _ hl)
      rw [← hμ10, nth?_setCell_ne hlb]
      apply hcopy9.arrays
      rw [nth?_setCell_ne hlb, nth?_setCell_ne hne]
      exact nth?_append_left _ _ _ _ hl
    have hcc10 : CellsClean T2 (setNth dcs ge (some (.loc μ4.length))) :=
      Obj.Clean.setCell (o := .array dcs) (k := ge) hcc2 (fun u hu => by cases hu; exact hnb)
    exact fg_next spec hLv hgv hfv hzv hVg hVf hVz ih (.inr ⟨rfl, rfl⟩) ha10
      (harr xs scs4 hxr hxs4) hr10 (by have := hle4.1; omega) (by have := hle4.1; omega)
      (by omega) (by rw [length_setNth]; have := hle4.1; omega) (hf.set hgl _) hfr10 hTr2
      hTxs2 hgc2 hfc2 hzc2 hcc10 hbase2 hP10 (hK4.arrays harr) hok10 ht10
  · have hne : jv.toInt ≠ (Int64.ofNat ge).toInt := fun e => hje (Int64.toInt_inj.mp e)
    have hjlt : jv.toInt < ge := by
      by_cases hp : 0 < (Int64.ofNat ge).toInt
      · have := hj2 hp; omega
      · have := hj3 hp; subst this; omega
    obtain ⟨xj, bj, jbj, lsj, csj, kj, hcj, hxjv, hrrj, hbj, hidj, hkeyj⟩ :=
      hgk jv.toInt.toNat (by omega)
    have hbj2 := hext2.nth hbj
    have hTr2 := hsub2 r hTr
    have hTa2 := hsub2 a hTa
    rcases hkeyj with hnone | ⟨nk, hkj, hnkp⟩
    · refine spec.reaches (Φ := fun μ' e' => Fault .unwritten μ' e') ?_ hok2 ht2 ?_
      · adv
        exact Reaches.done (by flt (Fault.projUnwritten hrrj hbj2 hidj hnone))
      · intro μ' e' S' hq _ _
        exact spec.at_unwritten hq (spec.recw _ _ _ _ _ hP2 hbj2 hnone)
    obtain ⟨bb, hbb⟩ := cmp_defined .eq hKa hnkp hgcp
    by_cases hkey : bb = true
    · -- the group is there
      subst hkey
      apply spec.to (μ1 := μ2) (hok := hok2) (ht := ht2)
      · adv
        exact Reaches.done ⟨rfl, rfl⟩
      rintro _ rfl S3 hok3 ht3
      have EC := (EvalCtx.let_ (fgTail L a (.proj (.loc a) ".f6"))).comp
        ((EvalCtx.rsetV ".f1" hxjv).comp ((EvalCtx.appR hfv).comp
          ((EvalCtx.argConsR ".f0" hxv).comp (EvalCtx.argConsL ".f1" .recNil))))
      obtain ⟨B3, hpt3⟩ := EC.typed ht3
      obtain ⟨b3, jb3, ls3, cs3, k3, hrr3, hb3, hid3, hc3⟩ := proj_shape hok3 hxjv hpt3
      obtain ⟨rfl, rfl⟩ := hrrj.same hrr3
      rw [hbj2] at hb3
      cases hb3
      rcases hc3 with hc3 | ⟨old, hc3, holdv, S3', hok3', holdt⟩
      · exact spec.at_unwritten (EC.fault (Fault.projUnwritten hrrj hbj2 hid3 hc3))
          (spec.recw _ _ _ _ _ hP2 hbj2 hc3)
      apply spec.by_step (EC.step (Step.projRead hrrj hbj2 hid3 hc3)) hok3 ht3
      rintro _ rfl S4 hok4 ht4
      have hnbj : ¬ T2 bj := hrrj.clean (hcc2 xj (nth?_mem _ _ _ hcj))
      have holdc : old.Clean T2 :=
        (hfr2.clean bj _ hnbj hbj2 : CellsClean T2 csj) old (nth?_mem _ _ _ hc3)
      have hVold : V old := spec.rcell _ _ _ _ _ _ hP2 hbj2 hc3
      apply spec.to (μ1 := μ2 ++ [.record [] []] ++ [.record [".f1"] [some old]] ++
        [.record [".f0", ".f1"] [some x, some old]]) (hok := hok4) (ht := ht4)
      · adv
        exact Reaches.done ⟨rfl, rfl⟩
      rintro _ rfl S5 hok5 ht5
      refine spec.call_xy hVx hVold hm
        (C := fun t => .let_ (.rset xj ".f1" t) (fgTail L a (.proj (.loc a) ".f6")))
        ((EvalCtx.let_ _).comp (EvalCtx.rsetV ".f1" hxjv)) hfr2 hfc2 hxc2 holdc hbase2 hP2 hok5
        ht5 ?_
      intro μ6 v S6 hv hP6 hfr6 heq6 hkept6 hlen6 hok6 ht6 hvc hVv
      obtain ⟨B6, hrs⟩ : ∃ B, HasType S6 [] (.rset xj ".f1" v) B := by
        cases ht6 with
        | let_ h _ => exact ⟨_, h⟩
      obtain ⟨b7, jb7, ls7, cs7, k7, d7, μ7, c7, hrr7, hb7, hi7, hd7, hcopy7, hst7⟩ :=
        rset_step hok6 hrs hxjv hv
      obtain ⟨rfl, rfl⟩ := hrrj.same hrr7
      apply spec.by_step (.let_ hst7) hok6 ht6
      intro μ8 hμ8 S8 hok8 ht8
      have hP8 : P μ8 := hμ8 ▸ spec.upd _ _ _ _ _ _ _ hP6 hVv hcopy7
      have hd7c : CellsClean T2 [d7] := by
        intro u hu
        rw [List.mem_singleton] at hu
        exact (hfr6.clean bj _ hnbj hb7 : CellsClean T2 cs7) u (hu ▸ nth?_mem _ _ _ hd7)
      obtain ⟨hfr7, hc7c, hs7⟩ := hcopy7.framed hfr6 hd7c (CellsClean.cons_some hvc .nil)
      obtain ⟨hfr8, hs8⟩ := hfr7.setCell (k := k7 + jbj) (c := c7) hnbj
        (fun u hu => by subst hu; exact hc7c.head)
      have hsame8 : ∀ l, T2 l → nth? μ8 l = nth? μ2 l := fun l hl => by
        rw [← hμ8, hs8 l hl, hs7 l hl, heq6 l hl]
      have harr : ∀ l cs, nth? μ6 l = some (.array cs) → nth? μ8 l = some (.array cs) := by
        intro l cs hl
        rw [← hμ8, nth?_setCell_ne (ne_of_obj hl hb7 (fun e => by cases e))]
        exact hcopy7.arrays l cs hl
      obtain ⟨scs6, hxs6, hle6⟩ := hkept6 xs scs1 hxs2
      exact fg_next spec hLv hgv hfv hzv hVg hVf hVz ih (.inl ⟨rfl, rfl⟩)
        (by rw [hsame8 a hTa2]; exact ha2) (harr xs scs6 hxs6)
        (by rw [hsame8 r hTr2]; exact hr2) (by have := hle6.1; omega)
        (by have := hle6.1; omega) (by omega) (by have := hle6.1; omega) hf (hμ8 ▸ hfr8) hTr2
        hTxs2 hgc2 hfc2 hzc2 hcc2 hbase2 hP8
        ((hK2.kept hkept6).arrays (fun l cs _ h => harr l cs h)) hok8 ht8
    · -- a new group, before one that is there
      rw [Bool.not_eq_true] at hkey
      subst hkey
      apply spec.to (μ1 := μ2 ++ [.record [] []] ++ [.record [".f1"] [some z]] ++
        [.record [".f0", ".f1"] [some x, some z]]) (hok := hok2) (ht := ht2)
      · adv
        exact Reaches.done ⟨rfl, rfl⟩
      rintro _ rfl S3 hok3 ht3
      refine spec.call_xy hVx hVz hm (C := fun t => .let_ t _) (EvalCtx.let_ _) hfr2 hfc2 hxc2
        hzc2 hbase2 hP2 hok3 ht3 ?_
      intro μ4 v S4 hv hP4 hfr4 heq4 hkept4 hlen4 hok4 ht4 hvc hVv
      obtain ⟨Av, hvt⟩ : ∃ Av, HasType S4 [] v Av := by
        cases ht4 with
        | let_ h _ => exact ⟨_, h⟩
      haveI : Closed v := hvt.closedTm
      have hvb : v.Clean (fun l => μ4.length ≤ l) := by rw [hok4.1]; exact hvt.closed
      have ha4 : nth? μ4 a = some (fgRec gby f xs i z r ge) := by
        rw [heq4 a hTa2]; exact ha2
      have hr4 : nth? μ4 r = some (.array dcs) := by rw [heq4 r hTr2]; exact hr2
      obtain ⟨scs4, hxs4, hle4⟩ := hkept4 xs scs1 hxs2
      have hK4 := hK2.kept hkept4
      have hgl : ge < dcs.length := by omega
      -- the groups from the place move down
      apply spec.to (hok := hok4) (ht := ht4)
      · adv
        exact Reaches.done ⟨rfl, rfl⟩
      intro μ5 hμ5 S5 hok5 ht5
      have hext5 : Ext μ4 μ5 := by rw [← hμ5]; grows
      have hfr5 := hfr4.tail hok4 hext5
      have hP5 : P μ5 := by
        rw [← hμ5]
        refine spec.alloc _ _ _ (spec.alloc _ _ _ (spec.alloc _ _ _ (spec.alloc _ _ _ hP4
          ?_) ?_) ?_) ?_
        all_goals vals spec
      have hcl4 : CellsClean (fun l => μ4.length ≤ l) _ := hok4.closed ha4
      have hcc5 : CellsClean (fun l => T2 l ∨ (μ4.length ≤ l ∧ l < μ5.length)) dcs :=
        CellsClean.or hcc2 (CellsClean.mono (fun _ h => h.1) (hok4.closed hr4))
      apply spec.to_let (hok := hok5) (ht := ht5)
      · refine Reaches.let_ (pushDown_runs spec.g ge _ jv (Int64.ofNat ge) μ5 _ dcs
          (by rw [← hμ5]; sta) (hext5.nth hr4) hj0 (by rw [hgn]; exact hgl)
          (fun m hm => hf.1 m (by omega)) hfr5 (.inl hTr2) (.inr ⟨?_, ?_⟩) hcc5 hP5
          (by omega)) (fun μ' e' hq => Reaches.done ⟨e', hq, rfl⟩)
        · simp only [List.length_append, List.length_cons, List.length_nil]
          omega
        · rw [← hμ5]
          simp only [List.length_append, List.length_cons, List.length_nil]
          omega
      intro μ6 e0 S6 hq hok6 ht6
      obtain ⟨rfl, T6, dcs6, hr6, hle6, hwge, hgt6, hsub6, hnew6, hfr6, hcc6, hP6, hsame6,
        harr6, hlen6⟩ := hq
      have hT6sub : ∀ l, T2 l → T6 l := fun l h => hsub6 l (.inl h)
      have hT6new : ∀ l, T6 l → T2 l ∨ μ4.length ≤ l := by
        intro l h
        rcases hnew6 l h with (h | h) | h
        · exact .inl h
        · exact .inr h.1
        · exact .inr (by have := hext5.length_le; omega)
      have hTr6 := hT6sub r hTr2
      have hTa6 := hT6sub a hTa2
      have ha6 : nth? μ6 a = some (fgRec gby f xs i z r ge) := by
        rw [hsame6 a (.inl hTa2) har]; exact hext5.nth ha4
      obtain ⟨xj6, hcj6⟩ := hle6.2 _ _ hcj
      obtain ⟨hxj6v, _, _⟩ := hok6.arrCell hr6 hcj6
      apply spec.to (μ1 := μ6) (hok := hok6) (ht := ht6)
      · adv
        exact Reaches.done ⟨rfl, rfl⟩
      rintro _ rfl S7 hok7 ht7
      obtain ⟨B7, hrs7⟩ : ∃ B, HasType S7 [] (.rset xj6 ".f0" (.lit gc)) B := by
        cases ht7 with
        | let_ h _ => exact ⟨_, h⟩
      obtain ⟨b7, jb7, ls7, cs7, k7, d7, μ7, c7, hrr7, hb7, hi7, hd7, hcopy7, hst7⟩ :=
        rset_step hok7 hrs7 hxj6v .lit
      apply spec.by_step (.let_ hst7) hok7 ht7
      intro μ8 hμ8 S8 hok8 ht8
      have hP8 : P μ8 := hμ8 ▸ spec.upd _ _ _ _ _ _ _ hP6 (spec.vlit _) hcopy7
      have hnb7 : ¬ T6 b7 := hrr7.clean (hcc6 xj6 (nth?_mem _ _ _ hcj6))
      have hd7c : CellsClean T6 [d7] := by
        intro u hu
        rw [List.mem_singleton] at hu
        exact (hfr6.clean b7 _ hnb7 hb7 : CellsClean T6 cs7) u (hu ▸ nth?_mem _ _ _ hd7)
      obtain ⟨hfr7, hc7c, hs7⟩ := hcopy7.framed hfr6 hd7c
        (CellsClean.cons_some (by simp [Term.Clean]) .nil)
      obtain ⟨hfr8', hs8⟩ := hfr7.setCell (k := k7 + jb7) (c := c7) hnb7
        (fun u hu => by subst hu; exact hc7c.head)
      have hfr8 : Framed T6 μ8 := hμ8 ▸ hfr8'
      have hsame8 : ∀ l, T6 l → nth? μ8 l = nth? μ6 l := fun l hl => by
        rw [← hμ8, hs8 l hl, hs7 l hl]
      have ha8 : nth? μ8 a = some (fgRec gby f xs i z r ge) := by
        rw [hsame8 a hTa6]; exact ha6
      have hr8 : nth? μ8 r = some (.array dcs6) := by rw [hsame8 r hTr6]; exact hr6
      have harr8 : ∀ l cs, nth? μ6 l = some (.array cs) → nth? μ8 l = some (.array cs) := by
        intro l cs hl
        rw [← hμ8, nth?_setCell_ne (ne_of_obj hl hb7 (fun e => by cases e))]
        exact hcopy7.arrays l cs hl
      -- the value
      apply spec.to (μ1 := μ8) (hok := hok8) (ht := ht8)
      · adv
        exact Reaches.done ⟨rfl, rfl⟩
      rintro _ rfl S9 hok9 ht9
      obtain ⟨B9, hrs9⟩ : ∃ B, HasType S9 [] (.rset xj6 ".f1" v) B := by
        cases ht9 with
        | let_ h _ => exact ⟨_, h⟩
      obtain ⟨b9, jb9, ls9, cs9, k9, d9, μ9, c9, hrr9, hb9, hi9, hd9, hcopy9, hst9⟩ :=
        rset_step hok9 hrs9 hxj6v hv
      obtain ⟨rfl, rfl⟩ := hrr7.same hrr9
      apply spec.by_step (.let_ hst9) hok9 ht9
      intro μ10 hμ10 S10 hok10 ht10
      have hP10 : P μ10 := hμ10 ▸ spec.upd _ _ _ _ _ _ _ hP8 hVv hcopy9
      have hvc6 : v.Clean T6 := hvc.ext hvb hT6new
      have hd9c : CellsClean T6 [d9] := by
        intro u hu
        rw [List.mem_singleton] at hu
        exact (hfr8.clean b7 _ hnb7 hb9 : CellsClean T6 cs9) u (hu ▸ nth?_mem _ _ _ hd9)
      obtain ⟨hfr9, hc9c, hs9⟩ := hcopy9.framed hfr8 hd9c (CellsClean.cons_some hvc6 .nil)
      obtain ⟨hfr10', hs10⟩ := hfr9.setCell (k := k9 + jb7) (c := c9) hnb7
        (fun u hu => by subst hu; exact hc9c.head)
      have hsame10 : ∀ l, T6 l → nth? μ10 l = nth? μ8 l := fun l hl => by
        rw [← hμ10, hs10 l hl, hs9 l hl]
      have harr10 : ∀ l cs, nth? μ8 l = some (.array cs) →
          nth? μ10 l = some (.array cs) := by
        intro l cs hl
        rw [← hμ10, nth?_setCell_ne (ne_of_obj hl hb9 (fun e => by cases e))]
        exact hcopy9.arrays l cs hl
      have hxs10 : nth? μ10 xs = some (.array scs4) :=
        harr10 _ _ (harr8 _ _ (harr6 _ _ hxr (hext5.nth hxs4)))
      have hf6 : FilledTo (ge + 1) dcs6 := by
        refine ⟨fun m hm => ?_, fun m hm hl => ?_⟩
        · by_cases hmg : m = ge
          · rw [hmg]
            have := hwge (by omega)
            rwa [hgn] at this
          · obtain ⟨u, hu⟩ := hf.1 m (by omega)
            exact hle6.2 m u hu
        · rw [hgt6 m (by omega)]
          exact hf.2 m (by omega) (by have := hle6.1; omega)
      exact fg_next spec hLv hgv hfv hzv hVg hVf hVz ih (.inr ⟨rfl, rfl⟩)
        (by rw [hsame10 a hTa6]; exact ha8) hxs10 (by rw [hsame10 r hTr6]; exact hr8)
        (by have := hle4.1; omega) (by have := hle4.1; omega) (by omega)
        (by have := hle4.1; have := hle6.1; omega) hf6 (hμ10 ▸ hfr10') hTr6
        (fun h => (hT6new xs h).elim hTxs2 (fun h => by have := nth?_lt _ _ _ hxs4; omega))
        (hgc2.ext (hcl4 gby (by simp)) hT6new) (hfc2.ext (hcl4 f (by simp)) hT6new)
        (hzc2.ext (hcl4 z (by simp)) hT6new) hcc6 (fun l h => hT6sub l (hbase2 l h)) hP10
        (((hK4.ext hext5).arrays harr6).arrays (fun l cs _ h => harr10 l cs (harr8 l cs h)))
        hok10 ht10

set_option maxHeartbeats 8000000 in
/--
A turn of the loop that is not the last, where the cells of the new array
below `ge` are written and nothing is written to the rest: every run of it
is where the proof says a run should be, given that every run of the loop
from the next turn is.
-/
theorem fg_turn (spec : FgSpec R r gby f NN Base μ0 V P Q) (hgv : Value gby) (hfv : Value f)
    {z : Term} (hzv : Value z) (hVg : V gby) (hVf : V f) (hVz : V z) {xs : Nat} (hxr : xs ≠ r)
    (hBx : ¬ Base xs) {m : Nat} (hm : m < NN) {k : Nat}
    (ih : ∀ (i ge : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty)
      (scs dcs : Cells),
      nth? μ a = some (fgRec gby f xs i z r ge) → nth? μ xs = some (.array scs) →
      nth? μ r = some (.array dcs) → scs.length - i ≤ k → i ≤ scs.length → ge ≤ i →
      scs.length = dcs.length → FilledTo ge dcs → Framed T μ → T r → T a → ¬ T xs →
      gby.Clean T → f.Clean T → z.Clean T → CellsClean T dcs → (∀ l, Base l → T l) → P μ →
      KeptBelow r μ0 μ → StoreOk S μ → HasType S [] (.app (foldGroupsInt K) (.loc a)) A →
      Good Q m μ (.app (foldGroupsInt K) (.loc a)))
    {i ge : Nat} {T : Nat → Prop} {μ : Store} {a : Nat} {S : Ctx} {A : Ty} {scs dcs : Cells}
    (ha : nth? μ a = some (fgRec gby f xs i z r ge)) (hxs : nth? μ xs = some (.array scs))
    (hr : nth? μ r = some (.array dcs)) (hk : scs.length - i ≤ k + 1) (hx : i < scs.length)
    (hge : ge ≤ i) (hlen : scs.length = dcs.length) (hf : FilledTo ge dcs) (hfr : Framed T μ)
    (hTr : T r) (hTa : T a) (hTxs : ¬ T xs) (hgc : gby.Clean T) (hfc : f.Clean T)
    (hzc : z.Clean T) (hcc : CellsClean T dcs) (hbase : ∀ l, Base l → T l) (hP : P μ)
    (hK : KeptBelow r μ0 μ) (hok : StoreOk S μ)
    (ht : HasType S [] (.app (foldGroupsInt K) (.loc a)) A) :
    Good Q m μ (.app (foldGroupsInt K) (.loc a)) := by
  have hx63 := hok.arr_lt hxs
  have hd63 := hok.arr_lt hr
  have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
  obtain ⟨hi0, hin⟩ := int64_ofNat_toInt (by omega : i < 2 ^ 63)
  obtain ⟨hg0, hgn⟩ := int64_ofNat_toInt (by omega : ge < 2 ^ 63)
  have hnex : ¬ Int64.ofNat i = Int64.ofNat dcs.length :=
    fun h => by have := int64_ofNat_inj (by omega) hd63 h; omega
  obtain ⟨cx, hcx⟩ := nth?_of_lt scs i hx
  cases cx with
  | none =>
    rw [← hin] at hcx
    refine spec.reaches (Φ := fun μ1 e1 => Fault .unwritten μ1 e1) ?_ hok ht ?_
    · apply Reaches.step foldGroupsInt_call
      adv
      exact Reaches.done (by flt (Fault.readUnwritten (k := .checked) hxs hi0 hcx))
    · intro μ1 e1 S1 hq hok1 ht1
      rcases spec.written _ _ _ hP hxs hBx with hW | hQ
      · obtain ⟨v, hv⟩ := hW i hx
        rw [← hin, hcx] at hv
        cases hv
      · exact spec.at_unwritten hq hQ
  | some x =>
    obtain ⟨hxv, Ax, hxt⟩ := hok.arrCell hxs hcx
    haveI : Closed x := hxt.closedTm
    have hVx : V x := spec.cell _ _ _ _ _ hP hxs hcx
    have hxc : x.Clean T := (hfr.clean xs _ hTxs hxs : CellsClean T scs) x (nth?_mem _ _ _ hcx)
    rw [← hin] at hcx
    -- the key of the element
    apply spec.to (μ1 := μ ++ [.record [] []] ++ [.record [".f0"] [some x]]) (hok := hok)
      (ht := ht)
    · apply Reaches.step foldGroupsInt_call
      adv
      exact Reaches.done ⟨rfl, rfl⟩
    rintro _ rfl S1 hok1 ht1
    obtain ⟨hfr1, hnar, _⟩ := Framed.append hfr (o := .record [] []) CellsClean.nil
    obtain ⟨hfrc, hnarg, _⟩ := Framed.append hfr1 (o := .record [".f0"] [some x])
      (CellsClean.cons_some hxc .nil)
    have hP1 : P (μ ++ [.record [] []] ++ [.record [".f0"] [some x]]) :=
      spec.alloc _ _ _ (spec.alloc _ _ _ hP (by vals spec)) (by vals spec)
    refine spec.good_call (.inl rfl) (C := fun t => .let_ t _) hm (EvalCtx.let_ _) hfrc
      ⟨hgc, hnarg⟩ hbase hP1 hok1 ht1 ?_
    intro μv w Sv hw hPv hfrv heq hkept hlenv hokv htv hwc hVw
    exact fg_keyed (L := foldGroupsInt K) spec .fixfn hgv hfv hzv hVg hVf hVz hxr hm ih ha hxs hr
      hk hx hge hlen hf hTr hTa hTxs hgc hfc hzc hcc hbase hK hok hxv hxt hVx hxc (by grows) hw
      hPv hfrv heq hkept hlenv hokv htv hwc hVw

/--
`foldGroupsInt(gby, f, xs, i, z, gs, ge)`, where `gs` is the array being
filled, its cells below `ge` are written and nothing is written to the rest,
and the functions cannot reach `gs` or the loop's arguments: every run of
`m` steps or fewer is where the proof says a run should be.
-/
theorem fg_loop (spec : FgSpec R r gby f NN Base μ0 V P Q) (hgv : Value gby) (hfv : Value f)
    {z : Term} (hzv : Value z) (hVg : V gby) (hVf : V f) (hVz : V z) {xs : Nat} (hxr : xs ≠ r)
    (hBx : ¬ Base xs) {m : Nat} (hm : m < NN) :
    ∀ (k i ge : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty)
      (scs dcs : Cells),
      nth? μ a = some (fgRec gby f xs i z r ge) → nth? μ xs = some (.array scs) →
      nth? μ r = some (.array dcs) → scs.length - i ≤ k → i ≤ scs.length → ge ≤ i →
      scs.length = dcs.length → FilledTo ge dcs → Framed T μ → T r → T a → ¬ T xs →
      gby.Clean T → f.Clean T → z.Clean T → CellsClean T dcs → (∀ l, Base l → T l) → P μ →
      KeptBelow r μ0 μ → StoreOk S μ → HasType S [] (.app (foldGroupsInt K) (.loc a)) A →
      Good Q m μ (.app (foldGroupsInt K) (.loc a)) := by
  intro k
  induction k with
  | zero =>
    intro i ge T μ a S A scs dcs ha hxs hr hk hi hge hlen hf hfr hTr hTa hTxs hgc hfc hzc hcc
      hbase hP hK hok ht
    exact fg_end spec ha hxs hr (by omega) (by omega) hf hP hK hok ht
  | succ k ih =>
    intro i ge T μ a S A scs dcs ha hxs hr hk hi hge hlen hf hfr hTr hTa hTxs hgc hfc hzc hcc
      hbase hP hK hok ht
    by_cases hend : i = scs.length
    · exact fg_end spec ha hxs hr (by omega) (by omega) hf hP hK hok ht
    · exact fg_turn spec hgv hfv hzv hVg hVf hVz hxr hBx hm ih ha hxs hr hk (by omega) hge hlen
        hf hfr hTr hTa hTxs hgc hfc hzc hcc hbase hP hK hok ht

/-! ## What is known of a call, for each of the two proofs -/

theorem allV_ok : ∀ (cs : Cells), AllV (fun v => v.Ok R) cs → cellsOk R cs
  | [], _ => trivial
  | none :: _, h => h.elim
  | some _ :: cs, h => ⟨h.1, allV_ok cs h.2⟩

theorem allV_cutOk : ∀ (cs : Cells), AllV (fun v => v.cutOk R = true) cs →
    cellsCutOk R cs = true
  | [], _ => rfl
  | none :: _, h => h.elim
  | some _ :: cs, h => by simp [cellsCutOk, h.1, allV_cutOk cs h.2]

/--
For the proof that the loop fills its array: a call of either function is a
run of code that is `Ok R` from a store that is written but for the array
being filled.
-/
theorem fgSpec_fills (hR : ClosedFns R) {NN : Nat}
    (hrec : ∀ m, m < NN → ∀ G, R G → FillsOwnN R m G) {T : Nat → Prop} {gby f : Term}
    (hgok : gby.Ok R) (hfok : f.Ok R) (μ0 : Store) :
    FgSpec R r gby f NN (Marked T r) μ0 (fun v => v.Ok R)
      (fun μ1 => SoundM R (Marked T r) μ1)
      (fun μ1 e1 => ¬ Fault .unwritten μ1 e1 ∧ (Value e1 → e1.Ok R ∧ SoundM R T μ1)) :=
  { step := fun _ _ _ _ hst => ⟨fun hq => hq.no_step hst, fun hv' => (hv'.no_step hst).elim⟩
    fault := fun _ _ hq =>
      ⟨fun hq' => (by cases hq.kind_unique hq'), fun hv' => (hv'.no_fault hq).elim⟩
    written := fun _ _ _ hP hl hB => .inl (cellsOk_written _ (hP.ok_of hl hB))
    recw := fun _ _ _ _ _ hP hl hc =>
      absurd hc (cellsOk_no_blank _ _ (hP.ok_rec hl (fun _ h => by cases h)))
    g := { tr := fun _ _ htr hP => htr.1 _ hP
           move := fun _ _ _ _ _ _ _ _ hP hr hc hcopy => by
             obtain ⟨h1, hc1⟩ := hcopy.ok hP ⟨hP.cell_ok hr hc, trivial⟩
             exact h1.setCell hc1 }
    vlit := fun _ => trivial
    vloc := fun _ => trivial
    cell := fun _ _ _ _ _ hP hl hc => hP.cell_ok hl hc
    rcell := fun _ _ _ _ _ _ hP hl hc =>
      cellsOk_nth _ _ _ (hP.ok_rec hl (fun _ h => by cases h)) hc
    alloc := fun _ _ _ hP h => hP.alloc (allV_ok _ h)
    call := by
      intro fn m1 T1 C μc μ1 S1 A1 n1 e1 hfn hm1 hC hfr1 hcl1 hbase hP hok1 ht1 h1
      have hfnok : fn.Ok R := by rcases hfn with rfl | rfl <;> assumption
      have hsT : SoundM R T1 μc :=
        hP.grow hbase hfr1.bound (fun l o _ hn hl => (hP.1 l o hl).1 hn)
      obtain ⟨B, ht0⟩ := hC.typed ht1
      rcases ok_call hR (fun G hG => hrec m1 (by omega) G hG) hC hfr1 hcl1 (.inl ⟨hfnok, trivial⟩)
          hsT hok1 ht1 h1 with
        ⟨hnf, hnv⟩ | ⟨j1, μv, w, Sv, hj, hw, hcb, hrest, hwc, hwok, hsv, hfrv, heq, hokv, htv⟩
      · exact .inl ⟨hnf, fun hv' => (hnv hv').elim⟩
      · exact .inr ⟨j1, μv, w, Sv, hj, hw, hrest, hsv.restore hP hbase heq, hfrv, heq,
          ok_kept hR hcb hw (.inl ⟨hfnok, trivial⟩) hsT hok1 ht0, hokv, htv, hwc, hwok,
          hcb.length_le hok1 ht0⟩
    upd := fun _ _ _ _ _ _ _ hP hv hcopy => by
      obtain ⟨h1, hc1⟩ := hcopy.ok hP ⟨hv, trivial⟩
      exact h1.setCell hc1
    pair := fun _ _ _ _ _ _ _ _ _ _ _ hP hfr hok hbase _ hr hg hgc hgb hv hvc hvb hcopy0 hcopy =>
      pair_sound2 hP hfr hok hbase (.inr rfl) hr hg hgc hgb hv hvc hvb hcopy0 hcopy
    final := fun _ _ hP hr' hw' _ =>
      ⟨Value.loc.no_fault, fun _ => ⟨trivial, hP.done hr' hw'⟩⟩ }

/--
For the proof that the loop keeps the arrays that were there: a call of
either function is a run of code with no `unsafeSetLength` outside the
functions of `R`.
-/
theorem fgSpec_keeps (hT : ClosedTerms R) {n NN : Nat}
    (ih : ∀ m, m < n → ∀ G, R G → KeepsN R m G) (hNN : NN ≤ n) {gby f : Term}
    (hgcut : gby.cutOk R = true) (hfcut : f.cutOk R = true) {μ : Store} (hr : μ.length ≤ r) :
    FgSpec R r gby f NN (fun l => l = r) μ (fun v => v.cutOk R = true) (StoreCutOk R)
      (fun μ1 e1 => Value e1 → Kept μ μ1 ∧ e1.cutOk R = true ∧ StoreCutOk R μ1) :=
  { step := fun _ _ _ _ hst hv' => (hv'.no_step hst).elim
    fault := fun _ _ hq hv' => (hv'.no_fault hq).elim
    written := fun _ _ _ _ _ _ => .inr (fun _ _ hq hv' => (hv'.no_fault hq).elim)
    recw := fun _ _ _ _ _ _ _ _ _ _ hq hv' => (hv'.no_fault hq).elim
    g := { tr := fun _ _ htr hP => htr.2.1 hP
           move := fun _ _ _ _ _ _ _ _ hP hr hc hcopy => by
             obtain ⟨h1, hc1⟩ := hcopy.cutOk hP
               (by simp [cellsCutOk, cellsCutOk_nth _ _ _ (hP _ _ hr) hc])
             exact h1.setCell hc1 }
    vlit := fun _ => by simp [Term.cutOk]
    vloc := fun _ => by simp [Term.cutOk]
    cell := fun _ _ _ _ _ hP hl hc => cellsCutOk_nth _ _ _ (hP _ _ hl) hc
    rcell := fun _ _ _ _ _ _ hP hl hc => cellsCutOk_nth _ _ _ (hP _ _ hl) hc
    alloc := fun _ _ _ hP h => hP.alloc (allV_cutOk _ h)
    call := by
      intro fn m1 T1 C μc μ1 S1 A1 n1 e1 hfn hm1 hC hfr1 hcl1 hbase hP hok1 ht1 h1
      have hfncut : fn.cutOk R = true := by rcases hfn with rfl | rfl <;> assumption
      obtain ⟨B, ht0⟩ := hC.typed ht1
      rcases StepsN.focus hC hok1 ht1 h1 with ⟨t', rfl, hrun', hnv⟩ |
        ⟨j1, μv, w1, hj, hw1, hcb, hrest⟩
      · refine .inl (fun hv' => ?_)
        obtain ⟨Sx, hokx, htx⟩ := hrun'.steps.preserves hok1 ht0
        rcases progress hokx htx with hval | ⟨μ3, t3, hst⟩ | ⟨q, hq⟩
        · exact (hnv hval).elim
        · exact (hv'.no_step (hC.step hst)).elim
        · exact (hv'.no_fault (hC.fault hq)).elim
      · obtain ⟨hk1, hwc, hsv⟩ := keeps_runN hT (n := j1)
          (fun F hF => ih j1 (by omega) F hF) hcb (Nat.le_refl _) hok1 ht0
          (by simp [Term.cutOk, hfncut]) hP hw1
        obtain ⟨hwcl, hfrv, heq⟩ := hcb.steps.framed hcl1 hfr1
        obtain ⟨Sv, hokv, htv⟩ := (hC.steps hcb.steps).preserves hok1 ht1
        exact .inr ⟨j1, μv, w1, Sv, hj, hw1, hrest, hsv, hfrv, heq, hk1, hokv, htv, hwcl, hwc,
          hcb.steps.length_le hok1 ht0⟩
    upd := fun _ _ _ _ _ _ _ hP hv hcopy => by
      obtain ⟨h1, hc1⟩ := hcopy.cutOk hP (by simp [cellsCutOk, hv])
      exact h1.setCell hc1
    pair := fun _ _ _ _ _ _ _ _ _ _ _ hP _ _ _ _ _ hg _ _ hv _ _ hcopy0 hcopy =>
      pair_cut2 hP hg hv hcopy0 hcopy
    final := fun _ _ hP _ _ hK _ =>
      ⟨fun l cs hl => hK l cs (Nat.lt_of_lt_of_le (nth?_lt _ _ _ hl) hr) hl, rfl, hP⟩ }

/-! ## From the call of `foldGroups` to the loop -/

set_option maxHeartbeats 8000000 in
/--
`foldGroups(gby, f, xs, z)`, where it has a type, up to its loop: the new
array is made, as long as the sequence, and nothing that was in the store is
changed; or a member of its argument was not written.
-/
theorem foldGroups_enter {S : Ctx} {μ : Store} {v : Term} {A : Ty} (hok : StoreOk S μ)
    (hv : Value v) (ht : HasType S [] (.app (foldGroupsG K) v) A) :
    ∃ μf ef, Steps μ (fgStart K v) μf ef ∧
      ((∃ (b j : Nat) (ls : List String) (cs0 : Cells) (gby f z : Term) (xs a i0 i1 i2 i3 : Nat)
          (scs : Cells),
          RecRef v b j ∧ nth? μ b = some (.record ls cs0) ∧ nth? cs0 i0 = some (some gby) ∧
          nth? cs0 i1 = some (some f) ∧ nth? cs0 i2 = some (some (.loc xs)) ∧
          nth? cs0 i3 = some (some z) ∧ Value gby ∧ Value f ∧ Value z ∧
          nth? μ xs = some (.array scs) ∧
          ef = .app (foldGroupsInt K) (.loc a) ∧
          nth? μf a = some (fgRec gby f xs 0 z μ.length 0) ∧
          nth? μf μ.length = some (.array (List.replicate scs.length none)) ∧
          (∀ l, l < μ.length → nth? μf l = nth? μ l) ∧ μ.length < a ∧ a < μf.length ∧
          (∀ M, SoundM R M μ → SoundM R (Marked M μ.length) μf) ∧
          (StoreCutOk R μ → StoreCutOk R μf)) ∨
        (∃ q, Fault q μf ef ∧ q = .error) ∨
        (Fault .unwritten μf ef ∧ ∀ M, ¬ SoundM R M μ)) := by
  have ht0 := ht
  cases ht with
  | app hf ha =>
    haveI : Closed v := ha.closedTm
    obtain ⟨A0, A1, X2, A3, hp0, hp1, hp2, hp3⟩ : ∃ A0 A1 X2 A3,
        HasType S [] (.proj v ".f0") A0 ∧ HasType S [] (.proj v ".f1") A1 ∧
        HasType S [] (.proj v ".f2") (.arr X2) ∧ HasType S [] (.proj v ".f3") A3 := by
      have hf' := hf
      unfold foldGroupsG at hf'
      cases hf' with
      | fixfn hbody =>
        cases hbody with
        | app _ harg =>
          cases harg with
          | argCons h0 hr1 =>
            cases hr1 with
            | argCons h1 hr2 =>
              cases hr2 with
              | argCons _ hr3 =>
                cases hr3 with
                | argCons _ hr4 =>
                  cases hr4 with
                  | argCons h4 hr5 =>
                    cases hr5 with
                    | argCons hnew _ =>
                      cases hnew with
                      | anew hlen =>
                        cases hlen with
                        | alen hq2 =>
                          cases h0 with
                          | proj hv0 hf0 =>
                            cases hv0 with
                            | var hl0 =>
                              cases hl0
                              cases h1 with
                              | proj hv1 hf1 =>
                                cases hv1 with
                                | var hl1 =>
                                  cases hl1
                                  cases hq2 with
                                  | proj hv2 hf2 =>
                                    cases hv2 with
                                    | var hl2 =>
                                      cases hl2
                                      cases h4 with
                                      | proj hv4 hf4 =>
                                        cases hv4 with
                                        | var hl4 =>
                                          cases hl4
                                          exact ⟨_, _, _, _, .proj ha hf0, .proj ha hf1,
                                            .proj ha hf2, .proj ha hf4⟩
    obtain ⟨b, j, ls, cs0, k0, hr, hb, hi0, hc0⟩ := proj_shape hok hv hp0
    obtain ⟨b1, j1, ls1, cs1, k1, hr1, hb1, hi1, hc1⟩ := proj_shape hok hv hp1
    obtain ⟨b2, j2, ls2, cs2, k2, hr2, hb2, hi2, hc2⟩ := proj_shape hok hv hp2
    obtain ⟨b3, j3, ls3, cs3, k3, hr3, hb3, hi3, hc3⟩ := proj_shape hok hv hp3
    obtain ⟨rfl, rfl⟩ := hr.same hr1
    rw [hb] at hb1
    cases hb1
    obtain ⟨rfl, rfl⟩ := hr.same hr2
    rw [hb] at hb2
    cases hb2
    obtain ⟨rfl, rfl⟩ := hr.same hr3
    rw [hb] at hb3
    cases hb3
    obtain ⟨X, hokX, htX⟩ := preservation (foldGroupsFn_callv hv) hok ht0
    refine (?_ : Reaches μ (fgStart K v) _) (S ++ X) A hokX htX
    rcases hc0 with hc0 | ⟨gby, hc0, hgv, _⟩
    · exact Reaches.done (.inr (.inr ⟨by flt (Fault.projUnwritten hr hb hi0 hc0),
        fun M hM => cellsOk_no_blank _ _ (hM.ok_rec hb (fun _ h => by cases h)) hc0⟩))
    rcases hc1 with hc1 | ⟨f, hc1, hfv, _⟩
    · adv
      exact Reaches.done (.inr (.inr ⟨by flt (Fault.projUnwritten hr hb hi1 hc1),
        fun M hM => cellsOk_no_blank _ _ (hM.ok_rec hb (fun _ h => by cases h)) hc1⟩))
    rcases hc2 with hc2 | ⟨x2, hc2, hx2, S2, hok2, hx2t⟩
    · adv
      exact Reaches.done (.inr (.inr ⟨by flt (Fault.projUnwritten hr hb hi2 hc2),
        fun M hM => cellsOk_no_blank _ _ (hM.ok_rec hb (fun _ h => by cases h)) hc2⟩))
    obtain ⟨xs, scs, rfl, hxs, _⟩ := arr_shape hok2 hx2 hx2t
    rcases hc3 with hc3 | ⟨z, hc3, hzv, _⟩
    · adv
      exact Reaches.done (.inr (.inr ⟨by flt (Fault.projUnwritten hr hb hi3 hc3),
        fun M hM => cellsOk_no_blank _ _ (hM.ok_rec hb (fun _ h => by cases h)) hc3⟩))
    obtain ⟨hn0, hnn⟩ := int64_ofNat_toInt (hok.arr_lt hxs)
    adv
    rw [hnn]
    refine Reaches.done (.inl ⟨b, j, ls, cs0, gby, f, z, xs, _, _, _, _, _, scs, hr, hb, hc0, hc1,
      hc2, hc3, hgv, hfv, hzv, hxs, rfl, ?ha, ?hr, ?same, ?lo, ?hi, ?snd, ?cut⟩)
    case ha => sto
    case hr => sto
    case same => exact fun l hl => Ext.nth_eq (by grows) hl
    case lo => simp only [List.length_append, List.length_cons, List.length_nil]; omega
    case hi => simp only [List.length_append, List.length_cons, List.length_nil]; omega
    case snd =>
      intro M hM
      have hrec := hM.ok_rec hb (fun _ h => by cases h)
      have hgok : gby.Ok R := cellsOk_nth _ _ _ hrec hc0
      have hfok : f.Ok R := cellsOk_nth _ _ _ hrec hc1
      have hzok : z.Ok R := cellsOk_nth _ _ _ hrec hc3
      snd
    case cut =>
      intro hC
      have hgc : gby.cutOk R = true := cellsCutOk_nth cs0 _ gby (hC b _ hb) hc0
      have hfc : f.cutOk R = true := cellsCutOk_nth cs0 _ f (hC b _ hb) hc1
      have hzc : z.cutOk R = true := cellsCutOk_nth cs0 _ z (hC b _ hb) hc3
      iterate 9 apply StoreCutOk.alloc
      exact hC
      all_goals first
        | exact cellsCutOk_replicate _
        | (simp [Obj.cutOk, cellsCutOk, Term.cutOk, hgc, hfc, hzc]; done)

/-! ## The two proofs -/

set_option maxHeartbeats 8000000 in
/--
`foldGroups` fills what it allocates, whatever it is handed: given that every
function of the registry does on shorter runs, which is what is known of the
runs of the two functions it calls.
-/
theorem foldGroups_FillsOwnRec (hR : ClosedFns R) : FillsOwnRec R (foldGroupsG K) := by
  intro NN hrec T μ v S A hμ hfr _ hcl hv hok ht m μ' e' hm h'
  haveI : Closed v := by
    cases ht with
    | app _ ha => exact ha.closedTm
  cases h' with
  | refl => exact ⟨fun hq => hq.no_step (foldGroupsFn_callv hv), fun hv' => by cases hv'⟩
  | @step m0 _ _ _ _ _ _ hs0 rest =>
    obtain ⟨rfl, rfl⟩ := (foldGroupsFn_callv hv).det hs0
    obtain ⟨X, hokX, htX⟩ := preservation (foldGroupsFn_callv hv) hok ht
    obtain ⟨μf, ef, hrun, hq⟩ := foldGroups_enter (R := R) hok hv ht
    rcases hq with ⟨b, j, ls, cs0, gby, f, z, xs, a, i0, i1, i2, i3, scs, hr, hb, hc0, hc1, hc2,
      hc3, hgv, hfv, hzv, hxs, rfl, ha, hnew, hsame, hlo, hhi, hsnd, _⟩ | ⟨q, hq, rfl⟩ | ⟨_, hno⟩
    · have hcc : CellsClean T cs0 := hfr.clean b _ (hr.clean hcl) hb
      have hrec0 := hμ.ok_rec hb (fun _ h => by cases h)
      have hgok : gby.Ok R := cellsOk_nth _ _ _ hrec0 hc0
      have hfok : f.Ok R := cellsOk_nth _ _ _ hrec0 hc1
      have hzok : z.Ok R := cellsOk_nth _ _ _ hrec0 hc3
      have hTxs : ¬ T xs := hcc (.loc xs) (nth?_mem _ _ _ hc2)
      have hcl0 : CellsClean (fun l => μ.length ≤ l) cs0 := hok.closed hb
      have hxlt := nth?_lt _ _ _ hxs
      rcases StepsN.past hrun rest with ⟨μ2, e2, hst⟩ | ⟨m2, hm2, h2⟩
      · exact ⟨fun hq => hq.no_step hst, fun hv' => (hv'.no_step hst).elim⟩
      obtain ⟨S2, hok2, ht2⟩ := hrun.preserves hokX htX
      have hfr2 := Framed.mark (μ2 := μf) hfr hok (by omega) (fun l hl _ => hsame l hl)
      have spec := fgSpec_fills (r := μ.length) hR hrec (T := T) hgok hfok μ
      exact fg_loop spec hgv hfv hzv hgok hfok hzok (Nat.ne_of_lt hxlt)
        (fun h => h.elim hTxs (Nat.ne_of_lt hxlt)) (m := m2) (by omega) scs.length 0 0 _ μf a
        S2 A scs (List.replicate scs.length none) ha (by rw [hsame xs hxlt]; exact hxs) hnew
        (by omega) (Nat.zero_le _) (Nat.zero_le _) (by rw [List.length_replicate])
        (FilledTo.new _) hfr2 (.inr ⟨Nat.le_refl _, by omega⟩) (.inr ⟨by omega, hhi⟩)
        (fun h => h.elim hTxs (fun h => Nat.not_le.mpr hxlt h.1))
        (Term.Clean.or gby (hcc gby (nth?_mem _ _ _ hc0))
          (Term.Clean.mono (fun _ h => h.1) gby (hcl0 gby (nth?_mem _ _ _ hc0))))
        (Term.Clean.or f (hcc f (nth?_mem _ _ _ hc1))
          (Term.Clean.mono (fun _ h => h.1) f (hcl0 f (nth?_mem _ _ _ hc1))))
        (Term.Clean.or z (hcc z (nth?_mem _ _ _ hc3))
          (Term.Clean.mono (fun _ h => h.1) z (hcl0 z (nth?_mem _ _ _ hc3))))
        (fun u hu => by simp [List.mem_replicate] at hu)
        (fun l h => h.elim .inl (fun e => e ▸ .inr ⟨Nat.le_refl _, by omega⟩))
        (hsnd T hμ) (fun l cs hl h0 => ⟨cs, by rw [hsame l hl]; exact h0, .refl cs⟩)
        hok2 ht2 m2 μ' e' (Nat.le_refl _) h2
    · exact fills_of_run hrun (.inr ⟨_, hq, fun e => by cases e⟩) μ' e' rest.steps
    · exact (hno T hμ).elim

set_option maxHeartbeats 8000000 in
/--
`foldGroups` keeps the arrays that were in the store, whatever it is handed:
the array whose length it sets is the one it made, and the functions it calls
keep them, given that every function of the registry does on shorter runs.
-/
theorem foldGroups_KeepsRec (hT : ClosedTerms R) : KeepsRec R (foldGroupsG K) := by
  intro n ih μ v S A hμ _ hv hok ht k μ' w hk hs hw
  haveI : Closed v := by
    cases ht with
    | app _ ha => exact ha.closedTm
  cases hs with
  | refl => cases hw
  | @step k0 _ _ _ _ _ _ hs0 rest =>
    obtain ⟨rfl, rfl⟩ := (foldGroupsFn_callv hv).det hs0
    obtain ⟨X, hokX, htX⟩ := preservation (foldGroupsFn_callv hv) hok ht
    obtain ⟨μf, ef, hrun, hq⟩ := foldGroups_enter (R := R) hok hv ht
    rcases hq with ⟨b, j, ls, cs0, gby, f, z, xs, a, i0, i1, i2, i3, scs, hr, hb, hc0, hc1, hc2,
      hc3, hgv, hfv, hzv, hxs, rfl, ha, hnew, hsame, hlo, hhi, _, hcut⟩ | ⟨q, hq, rfl⟩ | ⟨hq, _⟩
    · have hgcut : gby.cutOk R = true := cellsCutOk_nth cs0 _ gby (hμ b _ hb) hc0
      have hfcut : f.cutOk R = true := cellsCutOk_nth cs0 _ f (hμ b _ hb) hc1
      have hzcut : z.cutOk R = true := cellsCutOk_nth cs0 _ z (hμ b _ hb) hc3
      have hcl0 : CellsClean (fun l => μ.length ≤ l) cs0 := hok.closed hb
      have hxlt := nth?_lt _ _ _ hxs
      rcases StepsN.past hrun rest with ⟨μ2, e2, hst⟩ | ⟨m2, hm2, h2⟩
      · exact (hw.no_step hst).elim
      obtain ⟨S2, hok2, ht2⟩ := hrun.preserves hokX htX
      have hfr0 : Framed (fun _ => False) μ :=
        ⟨fun l o _ h => Obj.Clean.mono (fun _ h => h.elim) (hok.closed h), fun _ h => h.elim⟩
      have hfr2 := Framed.mark (μ2 := μf) hfr0 hok (by omega) (fun l hl _ => hsame l hl)
      have spec := fgSpec_keeps (r := μ.length) hT (NN := k0 + 1) ih hk hgcut hfcut
        (Nat.le_refl _)
      have hcln : ∀ (t : Term), t.Clean (fun l => μ.length ≤ l) →
          t.Clean (fun l => False ∨ (μ.length ≤ l ∧ l < μf.length)) := fun t h =>
        Term.Clean.or t (Term.Clean.mono (fun _ h => h.elim) t h)
          (Term.Clean.mono (fun _ h => h.1) t h)
      exact fg_loop spec hgv hfv hzv hgcut hfcut hzcut (Nat.ne_of_lt hxlt) (Nat.ne_of_lt hxlt)
        (m := m2) (by omega) scs.length 0 0 _ μf a S2 A scs (List.replicate scs.length none) ha
        (by rw [hsame xs hxlt]; exact hxs) hnew (by omega) (Nat.zero_le _) (Nat.zero_le _)
        (by rw [List.length_replicate]) (FilledTo.new _) hfr2
        (.inr ⟨Nat.le_refl _, by omega⟩) (.inr ⟨by omega, hhi⟩)
        (fun h => h.elim id (fun h => Nat.not_le.mpr hxlt h.1))
        (hcln gby (hcl0 gby (nth?_mem _ _ _ hc0))) (hcln f (hcl0 f (nth?_mem _ _ _ hc1)))
        (hcln z (hcl0 z (nth?_mem _ _ _ hc3)))
        (fun u hu => by simp [List.mem_replicate] at hu)
        (fun l e => e ▸ .inr ⟨Nat.le_refl _, by omega⟩) (hcut hμ)
        (fun l cs hl h0 => ⟨cs, by rw [hsame l hl]; exact h0, .refl cs⟩)
        hok2 ht2 m2 μ' w (Nat.le_refl _) h2 hw
    · rcases StepsN.past hrun rest with ⟨μ2, e2, hst⟩ | ⟨m2, _, h2⟩
      · exact (hw.no_step hst).elim
      · cases h2 with
        | refl => exact (hw.no_fault hq).elim
        | step hs1 _ => exact (hq.no_step hs1).elim
    · rcases StepsN.past hrun rest with ⟨μ2, e2, hst⟩ | ⟨m2, _, h2⟩
      · exact (hw.no_step hst).elim
      · cases h2 with
        | refl => exact (hw.no_fault hq).elim
        | step hs1 _ => exact (hq.no_step hs1).elim

/--
For the proof that the loop is never about to go outside an array: a call of
either function is a run of code with no `unsafeSetLength` outside the
functions of `R`, and where it has only checked indexes it stays inside its
arrays, given that every function of `R` does on shorter runs.
-/
theorem fgSpec_inBounds (hT : ClosedTerms R) (hK : ∀ F, R F → Keeps R F) {n NN : Nat}
    (ih : ∀ m, m < n → ∀ G, R G → InBoundsN R m G) (hNN : NN ≤ n) {gby f : Term}
    (hgcut : gby.cutOk R = true) (hfcut : f.cutOk R = true) {μ : Store} :
    FgSpec R r gby f NN (fun l => l = r) μ (fun v => v.cutOk R = true) (StoreCutOk R)
      (fun μ1 e1 => e1.idxOk = true → ¬ Fault .outOfBounds μ1 e1) :=
  { step := fun _ _ _ _ hst _ hq' => hq'.no_step hst
    fault := fun _ _ hq _ hq' => by cases hq.kind_unique hq'
    written := fun _ _ _ _ _ _ => .inr (fun _ _ hq _ hq' => by cases hq.kind_unique hq')
    recw := fun _ _ _ _ _ _ _ _ _ _ hq _ hq' => by cases hq.kind_unique hq'
    g := { tr := fun _ _ htr hP => htr.2.1 hP
           move := fun _ _ _ _ _ _ _ _ hP hr hc hcopy => by
             obtain ⟨h1, hc1⟩ := hcopy.cutOk hP
               (by simp [cellsCutOk, cellsCutOk_nth _ _ _ (hP _ _ hr) hc])
             exact h1.setCell hc1 }
    vlit := fun _ => by simp [Term.cutOk]
    vloc := fun _ => by simp [Term.cutOk]
    cell := fun _ _ _ _ _ hP hl hc => cellsCutOk_nth _ _ _ (hP _ _ hl) hc
    rcell := fun _ _ _ _ _ _ hP hl hc => cellsCutOk_nth _ _ _ (hP _ _ hl) hc
    alloc := fun _ _ _ hP h => hP.alloc (allV_cutOk _ h)
    call := by
      intro fn m1 T1 C μc μ1 S1 A1 n1 e1 hfn hm1 hC hfr1 hcl1 hbase hP hok1 ht1 h1
      have hfncut : fn.cutOk R = true := by rcases hfn with rfl | rfl <;> assumption
      obtain ⟨B, ht0⟩ := hC.typed ht1
      rcases StepsN.focus hC hok1 ht1 h1 with ⟨t', rfl, hrun', hnv⟩ |
        ⟨j1, μv, w1, hj, hw1, hcb, hrest⟩
      · refine .inl (fun hi hq' => ?_)
        have hno := inBounds_runN hT (n := m1) (fun F hF => (hK F hF).upTo m1)
          (fun F hF => ih m1 (by omega) F hF) hrun' (Nat.le_refl _) hok1 ht0
          (by simp [Term.cutOk, hfncut]) hP (hC.idx _ hi)
        obtain ⟨Sx, hokx, htx⟩ := hrun'.steps.preserves hok1 ht0
        rcases progress hokx htx with hval | ⟨μ3, t3, hst⟩ | ⟨q, hq⟩
        · exact hnv hval
        · exact hq'.no_step (hC.step hst)
        · cases (hC.fault hq).kind_unique hq'
          exact hno hq
      · obtain ⟨hk1, hwc, hsv⟩ := keeps_run hT hK hcb.steps hok1 ht0
          (by simp [Term.cutOk, hfncut]) hP hw1
        obtain ⟨hwcl, hfrv, heq⟩ := hcb.steps.framed hcl1 hfr1
        obtain ⟨Sv, hokv, htv⟩ := (hC.steps hcb.steps).preserves hok1 ht1
        exact .inr ⟨j1, μv, w1, Sv, hj, hw1, hrest, hsv, hfrv, heq, hk1, hokv, htv, hwcl, hwc,
          hcb.steps.length_le hok1 ht0⟩
    upd := fun _ _ _ _ _ _ _ hP hv hcopy => by
      obtain ⟨h1, hc1⟩ := hcopy.cutOk hP (by simp [cellsCutOk, hv])
      exact h1.setCell hc1
    pair := fun _ _ _ _ _ _ _ _ _ _ _ hP _ _ _ _ _ hg _ _ hv _ _ hcopy0 hcopy =>
      pair_cut2 hP hg hv hcopy0 hcopy
    final := fun _ _ _ _ _ _ _ hq' => Value.loc.no_fault hq' }

set_option maxHeartbeats 8000000 in
/--
`foldGroups` is never about to go outside an array, whatever it is handed, where its
run has only checked indexes: the length it sets is no more than the array it
made holds, and the functions it calls stay inside their arrays, given that every function of the registry does on shorter
runs.
-/
theorem foldGroups_InBoundsRec (hT : ClosedTerms R) (hK : ∀ F, R F → Keeps R F) :
    InBoundsRec R (foldGroupsG K) := by
  intro n ih μ v S A hμ _ hv hok ht k μ' w hk hs hw hq'
  haveI : Closed v := by
    cases ht with
    | app _ ha => exact ha.closedTm
  cases hs with
  | refl => exact hq'.no_step (foldGroupsFn_callv hv)
  | @step k0 _ _ _ _ _ _ hs0 rest =>
    obtain ⟨rfl, rfl⟩ := (foldGroupsFn_callv hv).det hs0
    obtain ⟨X, hokX, htX⟩ := preservation (foldGroupsFn_callv hv) hok ht
    obtain ⟨μf, ef, hrun, hq⟩ := foldGroups_enter (R := R) hok hv ht
    rcases hq with ⟨b, j, ls, cs0, gby, f, z, xs, a, i0, i1, i2, i3, scs, hr, hb, hc0, hc1, hc2,
      hc3, hgv, hfv, hzv, hxs, rfl, ha, hnew, hsame, hlo, hhi, _, hcut⟩ | ⟨q, hq, rfl⟩ | ⟨hq, _⟩
    · have hgcut : gby.cutOk R = true := cellsCutOk_nth cs0 _ gby (hμ b _ hb) hc0
      have hfcut : f.cutOk R = true := cellsCutOk_nth cs0 _ f (hμ b _ hb) hc1
      have hzcut : z.cutOk R = true := cellsCutOk_nth cs0 _ z (hμ b _ hb) hc3
      have hcl0 : CellsClean (fun l => μ.length ≤ l) cs0 := hok.closed hb
      have hxlt := nth?_lt _ _ _ hxs
      rcases StepsN.past hrun rest with ⟨μ2, e2, hst⟩ | ⟨m2, hm2, h2⟩
      · exact (hq'.no_step hst).elim
      obtain ⟨S2, hok2, ht2⟩ := hrun.preserves hokX htX
      have hfr0 : Framed (fun _ => False) μ :=
        ⟨fun l o _ h => Obj.Clean.mono (fun _ h => h.elim) (hok.closed h), fun _ h => h.elim⟩
      have hfr2 := Framed.mark (μ2 := μf) hfr0 hok (by omega) (fun l hl _ => hsame l hl)
      have spec := fgSpec_inBounds (r := μ.length) (μ := μ) hT hK (NN := k0 + 1) ih hk hgcut hfcut
      have hcln : ∀ (t : Term), t.Clean (fun l => μ.length ≤ l) →
          t.Clean (fun l => False ∨ (μ.length ≤ l ∧ l < μf.length)) := fun t h =>
        Term.Clean.or t (Term.Clean.mono (fun _ h => h.elim) t h)
          (Term.Clean.mono (fun _ h => h.1) t h)
      exact fg_loop spec hgv hfv hzv hgcut hfcut hzcut (Nat.ne_of_lt hxlt) (Nat.ne_of_lt hxlt)
        (m := m2) (by omega) scs.length 0 0 _ μf a S2 A scs (List.replicate scs.length none) ha
        (by rw [hsame xs hxlt]; exact hxs) hnew (by omega) (Nat.zero_le _) (Nat.zero_le _)
        (by rw [List.length_replicate]) (FilledTo.new _) hfr2
        (.inr ⟨Nat.le_refl _, by omega⟩) (.inr ⟨by omega, hhi⟩)
        (fun h => h.elim id (fun h => Nat.not_le.mpr hxlt h.1))
        (hcln gby (hcl0 gby (nth?_mem _ _ _ hc0))) (hcln f (hcl0 f (nth?_mem _ _ _ hc1)))
        (hcln z (hcl0 z (nth?_mem _ _ _ hc3)))
        (fun u hu => by simp [List.mem_replicate] at hu)
        (fun l e => e ▸ .inr ⟨Nat.le_refl _, by omega⟩) (hcut hμ)
        (fun l cs hl h0 => ⟨cs, by rw [hsame l hl]; exact h0, .refl cs⟩)
        hok2 ht2 m2 μ' w (Nat.le_refl _) h2 hw hq'
    · rcases StepsN.past hrun rest with ⟨μ2, e2, hst⟩ | ⟨m2, _, h2⟩
      · exact (hq'.no_step hst).elim
      · cases h2 with
        | refl => cases hq.kind_unique hq'
        | step hs1 _ => exact (hq.no_step hs1).elim
    · rcases StepsN.past hrun rest with ⟨μ2, e2, hst⟩ | ⟨m2, _, h2⟩
      · exact (hq'.no_step hst).elim
      · cases h2 with
        | refl => cases hq.kind_unique hq'
        | step hs1 _ => exact (hq.no_step hs1).elim

end HobbesCore
