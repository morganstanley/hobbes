/-
That the readers of a capture table read nothing outside it.

`Capture.lean` has the readers `regex.C` and `funcdefs.C` find the groups
of a regular expression with, over a table of ints, with a read outside
the table, the trace, the slots or the text as `none`; and what makes a
table one they can read (`Capture.Table.Wf`). Here: for such a table and
any text, each reader gives an answer (`trace_some`, `spans_some`,
`spansOf_some`), and so do the two the compiler puts together of them
(`spansDfa_some`, `spansSim_some`, `captureSpans_some`). And a table that
passes the test `Capture.wfB` is such a table (`wf_of_wfB`).
-/
import HobbesCore.Capture

namespace HobbesCore.Capture

theorem rd_some {t : List Int} {k : Int} (h0 : 0 ≤ k) (h1 : k < (t.length : Int)) :
    ∃ x, rd t k = some x := by
  have hk : k.toNat < t.length := by omega
  refine ⟨t[k.toNat], ?_⟩
  unfold rd
  rw [if_neg (by omega)]
  exact List.getElem?_eq_getElem hk

theorem wr_some {α : Type} {l : List α} {k : Int} (v : α) (h0 : 0 ≤ k)
    (h1 : k < (l.length : Int)) : wr l k v = some (l.set k.toNat v) := by
  unfold wr
  rw [if_pos ⟨h0, by omega⟩]

/-! ### The backward pass through the automaton -/

/-- `regexCaptureNext` over the transitions of a state gives -1 or the
state of one of them. -/
theorem next_some {t : List Int} {c base : Int} {states m : Nat} (h0 : 0 ≤ base)
    (hend : base + 3 * (m : Int) ≤ (t.length : Int))
    (htgt : ∀ j : Nat, j < m → ∀ x, rd t (base + 3 * (j : Int) + 2) = some x →
      0 ≤ x ∧ x < (states : Int)) :
    ∀ (d j f : Nat), j + d = m → d < f →
      ∃ x, next t c (base + 3 * (m : Int)) f (base + 3 * (j : Int)) = some x ∧
        -1 ≤ x ∧ x < (states : Int)
  | _, _, 0, _, hf => by omega
  | 0, j, f + 1, hj, _ => by
    have : j = m := by omega
    subst this
    refine ⟨-1, ?_, by omega, by omega⟩
    simp [next]
  | d + 1, j, f + 1, hj, hf => by
    have hne : ¬ (base + 3 * (j : Int) = base + 3 * (m : Int)) := by omega
    obtain ⟨lo, hlo⟩ := rd_some (t := t) (k := base + 3 * (j : Int)) (by omega) (by omega)
    obtain ⟨hi, hhi⟩ := rd_some (t := t) (k := base + 3 * (j : Int) + 1) (by omega) (by omega)
    obtain ⟨x, hx⟩ := rd_some (t := t) (k := base + 3 * (j : Int) + 2) (by omega) (by omega)
    simp only [next, if_neg hne, hlo, hhi]
    by_cases hin : lo ≤ c ∧ c ≤ hi
    · rw [if_pos hin]
      have := htgt j (by omega) x hx
      exact ⟨x, hx, by omega, this.2⟩
    · rw [if_neg hin]
      have e : base + 3 * (j : Int) + 3 = base + 3 * ((j + 1 : Nat) : Int) := by omega
      rw [e]
      exact next_some h0 hend htgt d (j + 1) f (by omega) (by omega)

/-- **`regexCaptureTrace` reads nothing outside the table, the text or the
trace**, and writes a state of the automaton, or one below 0, at each
position. -/
theorem traceFrom_some {t : List Int} {cs : List Nat} {instrs states : Nat} {to tb lo lv : Int}
    (hd : DfaWf t instrs states to tb lo lv) :
    ∀ (i : Nat) (s : Int) (tr : List Int), i < tr.length → i ≤ cs.length →
      s < (states : Int) → (∀ x, x ∈ tr → x < (states : Int)) →
      ∃ tr', traceFrom t cs i s tr = some tr' ∧ tr'.length = tr.length ∧
        ∀ x, x ∈ tr' → x < (states : Int)
  | 0, s, tr, hi, _, hs, htr => by
    refine ⟨tr.set 0 s, ?_, by simp, ?_⟩
    · simp only [traceFrom]
      exact wr_some s (by omega) (by omega)
    · intro x hx
      rcases List.mem_or_eq_of_mem_set hx with h | h
      · exact htr x h
      · omega
  | i + 1, s, tr, hi, hic, hs, htr => by
    have hw := wr_some (l := tr) (k := ((i + 1 : Nat) : Int)) s (by omega) (by omega)
    have htr' : ∀ x, x ∈ tr.set (((i + 1 : Nat) : Int)).toNat s → x < (states : Int) := by
      intro x hx
      rcases List.mem_or_eq_of_mem_set hx with h | h
      · exact htr x h
      · omega
    have hlen : (tr.set (((i + 1 : Nat) : Int)).toNat s).length = tr.length := by simp
    by_cases hneg : s < 0
    · obtain ⟨tr', h1, h2, h3⟩ :=
        traceFrom_some (cs := cs) hd i s (tr.set (((i + 1 : Nat) : Int)).toNat s) (by rw [hlen]; omega)
          (by omega) hs htr'
      refine ⟨tr', ?_, by omega, h3⟩
      simp only [traceFrom, hw, if_pos hneg]
      exact h1
    · obtain ⟨sn, rfl⟩ : ∃ sn : Nat, s = (sn : Int) := ⟨s.toNat, by omega⟩
      have hsn : sn < states := by omega
      have hnn := hd.nonneg
      have he := hd.to_end
      obtain ⟨o1, ho1⟩ := rd_some (t := t) (k := to + (sn : Int)) (by omega) (by omega)
      obtain ⟨o2, ho2⟩ := rd_some (t := t) (k := to + (sn : Int) + 1) (by omega) (by omega)
      obtain ⟨m, hm0, hm, hmend, hmt⟩ := hd.trans sn hsn o1 o2 ho1 ho2
      have hc : cs[i]? = some cs[i] := List.getElem?_eq_getElem (by omega)
      have hmt' : ∀ j : Nat, j < m → ∀ x, rd t (tb + o1 + 3 * (j : Int) + 2) = some x →
          0 ≤ x ∧ x < (states : Int) := hmt
      obtain ⟨s', hs1, _, hs3⟩ := next_some (t := t) (c := (cs[i] : Int)) (base := tb + o1)
        (states := states) (m := m) (by omega) (by omega) hmt' m 0 (t.length + 1) (by omega)
        (by omega)
      have e1 : tb + o2 = tb + o1 + 3 * (m : Int) := by omega
      have hs1' : next t (cs[i] : Int) (tb + o2) (t.length + 1) (tb + o1) = some s' := by
        rw [e1]
        simpa using hs1
      obtain ⟨tr', h1, h2, h3⟩ :=
        traceFrom_some (cs := cs) hd i s' (tr.set (((i + 1 : Nat) : Int)).toNat (sn : Int))
          (by rw [hlen]; omega) (by omega) hs3 htr'
      refine ⟨tr', ?_, by omega, h3⟩
      simp only [traceFrom, hw, if_neg hneg, hd.to_eq, hd.tb_eq, ho1, ho2, hc, hs1']
      exact h1

/-- `regexCaptureTrace` as the compiler calls it. -/
theorem trace_some {t : List Int} {instrs states : Nat} {to tb lo lv : Int}
    (hd : DfaWf t instrs states to tb lo lv) (cs : List Nat) :
    ∃ tr, trace t cs = some tr ∧ tr.length = cs.length + 1 ∧ ∀ x, x ∈ tr → x < (states : Int) := by
  have hpos := hd.states_pos
  obtain ⟨tr, h1, h2, h3⟩ := traceFrom_some (cs := cs) hd cs.length 0
    (List.replicate (cs.length + 1) 0) (by simp) (Nat.le_refl _) (by omega)
    (by intro x hx; rw [List.eq_of_mem_replicate hx]; omega)
  exact ⟨tr, h1, by simpa using h2, h3⟩

/-! ### The walk -/

/-- A thing left to do that the walk can do: an instruction of the
program, or a slot of the program's to put back. -/
def StepOk (instrs slots : Nat) (st : Step) : Prop :=
  (0 ≤ st.pc ∧ st.pc < (instrs : Int)) ∨ (st.pc < 0 ∧ 0 ≤ st.slot ∧ st.slot < (slots : Int))

/-- How many instructions the walk has not gone into at a position. -/
def unvis : List Bool → Nat
  | [] => 0
  | b :: r => (if b then 0 else 1) + unvis r

theorem unvis_le : ∀ (vis : List Bool), unvis vis ≤ vis.length
  | [] => Nat.le_refl _
  | b :: r => by
    have := unvis_le r
    cases b <;> simp [unvis] <;> omega

theorem unvis_set : ∀ (vis : List Bool) (k : Nat), vis[k]? = some false →
    unvis (vis.set k true) + 1 = unvis vis
  | [], _, h => by simp at h
  | b :: r, 0, h => by
    simp at h
    subst h
    simp [unvis]
    omega
  | b :: r, k + 1, h => by
    have := unvis_set r k (by simpa using h)
    simp only [List.set_cons_succ, unvis]
    omega

/--
**The walk at one position reads nothing outside the table or the slots,
and stops**: given turns for each instruction it has not gone into and
each thing left to do, it gives the slots and -1 or an instruction of the
program.
-/
theorem search_some {t : List Int} {slots instrs : Nat} {prog : Int}
    (hp : ProgWf t slots instrs prog) {i : Nat} {last : Bool} {viable : Int → Option Bool}
    (hv : ∀ pc : Nat, pc < instrs → rd t (prog + 3 * (pc : Int)) = some 1 →
      ∃ b, viable (pc : Int) = some b) :
    ∀ (f : Nat) (todo : List Step) (vis : List Bool) (sp : List Int),
      vis.length = instrs → sp.length = slots → (∀ st, st ∈ todo → StepOk instrs slots st) →
      2 * unvis vis + todo.length < f →
      ∃ sp' taken, search t prog i last viable f todo vis sp = some (sp', taken) ∧
        sp'.length = slots ∧ taken < (instrs : Int)
  | 0, _, _, _, _, _, _, hf => by omega
  | f + 1, [], vis, sp, _, hsp, _, _ => ⟨sp, -1, by simp [search], hsp, by omega⟩
  | f + 1, st :: todo, vis, sp, hvis, hsp, htodo, hf => by
    have hst := htodo st (by simp)
    have htodo' : ∀ x, x ∈ todo → StepOk instrs slots x := fun x hx => htodo x (by simp [hx])
    simp only [List.length_cons] at hf
    by_cases hneg : st.pc < 0
    · have hslot : 0 ≤ st.slot ∧ st.slot < (slots : Int) := by
        rcases hst with h | h
        · omega
        · exact h.2
      have hw := wr_some (l := sp) (k := st.slot) st.was hslot.1 (by omega)
      obtain ⟨sp', taken, h1, h2, h3⟩ := search_some (i := i) (last := last) hp hv f todo vis (sp.set st.slot.toNat st.was)
        hvis (by simp [hsp]) htodo' (by omega)
      refine ⟨sp', taken, ?_, h2, h3⟩
      simp only [search, if_pos hneg, hw]
      exact h1
    · have hpc : 0 ≤ st.pc ∧ st.pc < (instrs : Int) := by
        rcases hst with h | h
        · exact h
        · omega
      obtain ⟨pc, hpce⟩ : ∃ pc : Nat, st.pc = (pc : Int) := ⟨st.pc.toNat, by omega⟩
      have hpcn : pc < instrs := by omega
      have hneg' : ¬ ((pc : Int) < 0) := by omega
      have hvpc : vis[pc]? = some vis[pc] := List.getElem?_eq_getElem (by omega)
      have hpe := hp.prog_end
      have hp0 := hp.prog_nonneg
      cases hb : vis[pc] with
      | true =>
        rw [hb] at hvpc
        obtain ⟨sp', taken, h1, h2, h3⟩ := search_some (i := i) (last := last) hp hv f todo vis sp hvis hsp htodo' (by omega)
        refine ⟨sp', taken, ?_, h2, h3⟩
        simp only [search, hpce, if_neg hneg', Int.toNat_natCast, hvpc]
        exact h1
      | false =>
        rw [hb] at hvpc
        have hun := unvis_set vis pc hvpc
        have hvis' : (vis.set pc true).length = instrs := by simp [hvis]
        obtain ⟨op, hop⟩ := rd_some (t := t) (k := prog + 3 * (pc : Int)) (by omega) (by omega)
        obtain ⟨a, ha⟩ := rd_some (t := t) (k := prog + 3 * (pc : Int) + 1) (by omega) (by omega)
        obtain ⟨b, hbb⟩ := rd_some (t := t) (k := prog + 3 * (pc : Int) + 2) (by omega) (by omega)
        obtain ⟨i1, i2, i3⟩ := hp.instr pc hpcn op a b hop ha hbb
        -- what is left to do when the instruction leaves nothing more
        obtain ⟨sp0, taken0, k1, k2, k3⟩ :=
          search_some (i := i) (last := last) hp hv f todo (vis.set pc true) sp hvis' hsp htodo' (by omega)
        by_cases h0 : op = 0
        · subst h0
          cases last with
          | true =>
            refine ⟨sp, -1, ?_, hsp, by omega⟩
            simp [search, hpce, if_neg hneg', hvpc, hop]
          | false =>
            refine ⟨sp0, taken0, ?_, k2, k3⟩
            simp only [search, hpce, if_neg hneg', Int.toNat_natCast, hvpc, hop]
            simpa using k1
        · by_cases h1 : op = 1
          · subst h1
            obtain ⟨vb, hvb⟩ := hv pc hpcn hop
            cases vb with
            | false =>
              refine ⟨sp0, taken0, ?_, k2, k3⟩
              simp only [search, hpce, if_neg hneg', Int.toNat_natCast, hvpc, hop, hvb]
              simpa using k1
            | true =>
              by_cases han : a < 0
              · refine ⟨sp0, taken0, ?_, k2, k3⟩
                simp only [search, hpce, if_neg hneg', Int.toNat_natCast, hvpc, hop, hvb, ha, if_pos han]
                simpa using k1
              · refine ⟨sp, a, ?_, hsp, (i1 rfl).2⟩
                simp [search, hpce, if_neg hneg', hvpc, hop, hvb, ha, if_neg han]
          · by_cases h2 : op = 2
            · subst h2
              obtain ⟨a0, a1, b0, b1⟩ := i2 rfl
              obtain ⟨sp', taken, j1, j2, j3⟩ :=
                search_some (i := i) (last := last) hp hv f (⟨a, 0, 0⟩ :: ⟨b, 0, 0⟩ :: todo) (vis.set pc true) sp hvis' hsp
                  (by
                    intro x hx
                    simp only [List.mem_cons] at hx
                    rcases hx with rfl | rfl | hx
                    · exact .inl ⟨a0, a1⟩
                    · exact .inl ⟨b0, b1⟩
                    · exact htodo' x hx)
                  (by simp only [List.length_cons]; omega)
              refine ⟨sp', taken, ?_, j2, j3⟩
              simp only [search, hpce, if_neg hneg', Int.toNat_natCast, hvpc, hop, ha, hbb]
              simpa using j1
            · by_cases h3 : op = 3
              · subst h3
                obtain ⟨a0, a1, b0, b1⟩ := i3 rfl
                obtain ⟨was, hwas⟩ := rd_some (t := sp) (k := a) a0 (by omega)
                have hw := wr_some (l := sp) (k := a) (i : Int) a0 (by omega)
                obtain ⟨sp', taken, j1, j2, j3⟩ :=
                  search_some (i := i) (last := last) hp hv f (⟨b, 0, 0⟩ :: ⟨-1, a, was⟩ :: todo) (vis.set pc true)
                    (sp.set a.toNat (i : Int)) hvis' (by simp [hsp])
                    (by
                      intro x hx
                      simp only [List.mem_cons] at hx
                      rcases hx with rfl | rfl | hx
                      · exact .inl ⟨b0, b1⟩
                      · exact .inr ⟨by show (-1 : Int) < 0; omega, a0, a1⟩
                      · exact htodo' x hx)
                    (by simp only [List.length_cons]; omega)
                refine ⟨sp', taken, ?_, j2, j3⟩
                simp only [search, hpce, if_neg hneg', Int.toNat_natCast, hvpc, hop, ha, hbb, hwas, hw]
                simpa using j1
              · refine ⟨sp0, taken0, ?_, k2, k3⟩
                simp only [search, hpce, if_neg hneg', Int.toNat_natCast, hvpc, hop, if_neg h0, if_neg h1,
                  if_neg h2, if_neg h3]
                exact k1

/--
**`walkRegexCaptures` reads nothing outside the table or the slots**,
given something for each position up to the end of the text, and of it
whether each test of the program can be taken.
-/
theorem walkFrom_some {V : Type} {t : List Int} {slots instrs : Nat} {prog : Int}
    (hp : ProgWf t slots instrs prog) {n : Nat} {here : Nat → Option (Option V)}
    {viable : V → Int → Option Bool}
    (hhere : ∀ j, j ≤ n → ∃ r, here j = some r)
    (hv : ∀ j v, j ≤ n → here j = some (some v) → ∀ pc : Nat, pc < instrs →
      rd t (prog + 3 * (pc : Int)) = some 1 → ∃ b, viable v (pc : Int) = some b) :
    ∀ (k i : Nat) (pc : Int) (sp : List Int), i + k = n + 1 → 0 ≤ pc → pc < (instrs : Int) →
      sp.length = slots →
      ∃ sp', walkFrom t prog instrs n here viable k i pc sp = some sp' ∧ sp'.length = slots
  | 0, _, _, sp, _, _, _, hsp => ⟨sp, by simp [walkFrom], hsp⟩
  | k + 1, i, pc, sp, hik, hpc0, hpc1, hsp => by
    obtain ⟨r, hr⟩ := hhere i (by omega)
    cases r with
    | none => exact ⟨sp, by simp [walkFrom, hr], hsp⟩
    | some v =>
      have hun := unvis_le (List.replicate instrs false)
      simp only [List.length_replicate] at hun
      obtain ⟨sp', taken, h1, h2, h3⟩ := search_some (i := i) (last := i == n) hp
        (hv i v (by omega) hr) (searchFuel instrs) [⟨pc, 0, 0⟩] (List.replicate instrs false) sp
        (by simp) hsp
        (by
          intro x hx
          simp only [List.mem_singleton] at hx
          subst hx
          exact .inl ⟨hpc0, hpc1⟩)
        (by simp only [searchFuel, List.length_singleton]; omega)
      by_cases htk : taken < 0
      · refine ⟨sp', ?_, h2⟩
        simp only [walkFrom, hr, h1, if_pos htk]
      · obtain ⟨sp'', j1, j2⟩ := walkFrom_some hp hhere hv k (i + 1) taken sp' (by omega) (by omega)
          h3 h2
        refine ⟨sp'', ?_, j2⟩
        simp only [walkFrom, hr, h1, if_neg htk]
        exact j1

theorem walk_some {V : Type} {t : List Int} {slots instrs : Nat} {prog : Int}
    (hp : ProgWf t slots instrs prog) {n : Nat} {here : Nat → Option (Option V)}
    {viable : V → Int → Option Bool}
    (hhere : ∀ j, j ≤ n → ∃ r, here j = some r)
    (hv : ∀ j v, j ≤ n → here j = some (some v) → ∀ pc : Nat, pc < instrs →
      rd t (prog + 3 * (pc : Int)) = some 1 → ∃ b, viable v (pc : Int) = some b) :
    ∃ sp, walk t n here viable = some sp ∧ sp.length = slots := by
  obtain ⟨e, he, he0, he1⟩ := hp.entry
  obtain ⟨sp, h1, h2⟩ := walkFrom_some hp hhere hv (n + 1) 0 e (List.replicate slots 0)
    (by omega) he0 he1 (by simp)
  refine ⟨sp, ?_, h2⟩
  have hneg : ¬ ((slots : Int) < 0 ∨ (instrs : Int) < 0) := by omega
  simp only [walk, hp.slots_eq, hp.instrs_eq, hp.prog_eq, he, if_neg hneg, Int.toNat_natCast]
  exact h1

/-! ### With the automaton -/

theorem liveOf_some {t : List Int} {instrs lv : Int} :
    ∀ (c : Nat) (k : Int), 0 ≤ lv + k → lv + k + (c : Int) ≤ (t.length : Int) →
      (∀ q : Int, k ≤ q → q < k + (c : Int) → ∀ x, rd t (lv + q) = some x → 0 ≤ x ∧ x < instrs) →
      ∃ l, liveOf t instrs lv c k = some l
  | 0, _, _, _, _ => ⟨[], rfl⟩
  | c + 1, k, h0, h1, hx => by
    obtain ⟨x, hxe⟩ := rd_some (t := t) (k := lv + k) h0 (by omega)
    have hin := hx k (by omega) (by omega) x hxe
    obtain ⟨l, hl⟩ := liveOf_some (t := t) (instrs := instrs) (lv := lv) c (k + 1) (by omega)
      (by omega) (fun q h2 h3 => hx q (by omega) (by omega))
    refine ⟨x :: l, ?_⟩
    simp only [liveOf, hxe, if_pos hin, hl, Option.map_some]

/-- What `regexCaptureSpans` has for a position of a trace of states of
the automaton is in the table. -/
theorem hereDfa_some {t : List Int} {slots instrs states : Nat} {prog to tb lo lv : Int}
    (hp : ProgWf t slots instrs prog) (hd : DfaWf t instrs states to tb lo lv) {tr : List Int}
    (htr : ∀ x, x ∈ tr → x < (states : Int)) {i : Nat} (hi : i < tr.length) :
    ∃ r, hereDfa t tr i = some r := by
  have hti : tr[i]? = some tr[i] := List.getElem?_eq_getElem hi
  by_cases hneg : tr[i] < 0
  · exact ⟨none, by simp only [hereDfa, hti, if_pos hneg]⟩
  · have hlt := htr tr[i] (List.getElem_mem hi)
    obtain ⟨sn, hsn⟩ : ∃ sn : Nat, tr[i] = (sn : Int) := ⟨tr[i].toNat, by omega⟩
    have hnn := hd.nonneg
    have he := hd.lo_end
    obtain ⟨a, ha⟩ := rd_some (t := t) (k := lo + (sn : Int)) (by omega) (by omega)
    obtain ⟨b, hb⟩ := rd_some (t := t) (k := lo + (sn : Int) + 1) (by omega) (by omega)
    obtain ⟨a0, ab, bend, hall⟩ := hd.live sn (by omega) a b ha hb
    obtain ⟨l, hl⟩ := liveOf_some (t := t) (instrs := (instrs : Int)) (lv := lv) (b - a).toNat a
      (by omega) (by omega)
      (fun q h1 h2 x hx => by
        have e : lv + q = lv + a + ((q - a).toNat : Int) := by omega
        rw [e] at hx
        exact hall (q - a).toNat (by omega) x hx)
    refine ⟨some l, ?_⟩
    rw [hsn] at hti hneg
    simp only [hereDfa, hti, if_neg hneg, hd.lo_eq, hd.lv_eq, hp.instrs_eq, ha, hb, hl,
      Option.map_some]

/-- **`regexCaptureSpans` reads nothing outside the table, the trace or
the slots**, for a trace of states of the automaton. -/
theorem spans_some {t : List Int} {slots instrs states : Nat} {prog to tb lo lv : Int}
    (hp : ProgWf t slots instrs prog) (hd : DfaWf t instrs states to tb lo lv) {tr : List Int}
    (htr : ∀ x, x ∈ tr → x < (states : Int)) (hlen : 0 < tr.length) :
    ∃ sp, spans t tr = some sp ∧ sp.length = slots :=
  walk_some hp (fun j hj => hereDfa_some hp hd htr (by omega)) (fun _ _ _ _ _ _ _ => ⟨_, rfl⟩)

/-- **The groups of an expression are found through a table with an
automaton without a read outside the table, the trace, the slots or the
text.** -/
theorem spansDfa_some {t : List Int} {slots instrs states : Nat} {prog to tb lo lv : Int}
    (hp : ProgWf t slots instrs prog) (hd : DfaWf t instrs states to tb lo lv) (cs : List Nat) :
    ∃ sp, spansDfa t cs = some sp ∧ sp.length = slots := by
  obtain ⟨tr, h1, h2, h3⟩ := trace_some hd cs
  obtain ⟨sp, j1, j2⟩ := spans_some hp hd h3 (by omega)
  exact ⟨sp, by simp only [spansDfa, h1, Option.bind_some, j1], j2⟩

/-! ### Without it -/

/-- A set of tests has no bit past the tests. -/
def Bits (tests : Nat) (row : List Nat) : Prop :=
  ∀ w b : Nat, b < 32 → (row.getD w 0).testBit b = true → w * 32 + b < tests

theorem bits_nil (tests : Nat) : Bits tests [] := by
  intro w b _ h
  simp at h

theorem readRow_some {t : List Int} : ∀ (w : Nat) (k : Int), 0 ≤ k →
    k + (w : Int) ≤ (t.length : Int) →
    ∃ row, readRow t w k = some row ∧ row.length = w ∧
      ∀ j : Nat, j < w → ∃ x, rd t (k + (j : Int)) = some x ∧ row.getD j 0 = u32 x
  | 0, _, _, _ => ⟨[], rfl, rfl, fun j hj => by omega⟩
  | w + 1, k, h0, h1 => by
    obtain ⟨x, hx⟩ := rd_some (t := t) (k := k) h0 (by omega)
    obtain ⟨row, hr, hl, hall⟩ := readRow_some (t := t) w (k + 1) (by omega) (by omega)
    refine ⟨u32 x :: row, by simp only [readRow, hx, hr, Option.map_some], by simp [hl], ?_⟩
    intro j hj
    cases j with
    | zero => exact ⟨x, by simpa using hx, by simp⟩
    | succ j =>
      obtain ⟨y, hy, hg⟩ := hall j (by omega)
      have e : k + ((j + 1 : Nat) : Int) = k + 1 + (j : Int) := by omega
      exact ⟨y, by rw [e]; exact hy, by simpa using hg⟩

theorem andRow_getD : ∀ (a b : List Nat) (w : Nat),
    (andRow a b).getD w 0 = a.getD w 0 &&& b.getD w 0
  | [], b, w => by simp [andRow]
  | x :: a, [], w => by simp [andRow]
  | x :: a, y :: b, 0 => by simp [andRow]
  | x :: a, y :: b, w + 1 => by
    have := andRow_getD a b w
    simpa [andRow] using this

theorem andRow_length (a b : List Nat) : (andRow a b).length = min a.length b.length := by
  simp [andRow]

theorem orRow_length (a b : List Nat) : (orRow a b).length = min a.length b.length := by
  simp [orRow]

/-- The tests of a set that take a character are among those that take
the character. -/
theorem bits_andRow {tests : Nat} (a : List Nat) {b : List Nat} (hb : Bits tests b) :
    Bits tests (andRow a b) := by
  intro w k hk h
  rw [andRow_getD, Nat.testBit_and, Bool.and_eq_true] at h
  exact hb w k hk h.2

/-- A row of sets of the table, `j` rows of `nw` ints in, is within `rows`
rows. -/
theorem row_within {base : Int} {rows nw j : Nat} {len : Int}
    (hend : base + (rows : Int) * (nw : Int) ≤ len) (hj : j < rows) :
    base + (j : Int) * (nw : Int) + (nw : Int) ≤ len := by
  have h1 : (j + 1) * nw ≤ rows * nw := Nat.mul_le_mul_right nw hj
  have h2 : (((j + 1) * nw : Nat) : Int) ≤ ((rows * nw : Nat) : Int) := Int.ofNat_le.mpr h1
  simp only [Int.natCast_mul, Int.natCast_add, Int.add_mul] at h2
  generalize (j : Int) * (nw : Int) = x at h2 ⊢
  generalize (rows : Int) * (nw : Int) = y at h2 hend
  omega

theorem row_nonneg {base : Int} {j nw : Nat} (h0 : 0 ≤ base) :
    0 ≤ base + (j : Int) * (nw : Int) := by
  have : 0 ≤ (j : Int) * (nw : Int) := Int.mul_nonneg (by omega) (by omega)
  omega

theorem predsOf_some {t : List Int} {tests nw : Nat} {pr : Int} (h0 : 0 ≤ pr)
    (hend : pr + ((tests : Int) + 1) * (nw : Int) ≤ (t.length : Int)) {nxt : List Nat}
    (hn : Bits tests nxt) :
    ∀ j : Nat, ∃ acc, predsOf t pr nw nxt j = some acc ∧ acc.length = nw
  | 0 => ⟨_, rfl, by simp⟩
  | j + 1 => by
    obtain ⟨acc, ha, hl⟩ := predsOf_some h0 hend hn j
    by_cases hb : (nxt.getD (j / 32) 0).testBit (j % 32) = true
    · have hj : j < tests := by
        have := hn (j / 32) (j % 32) (by omega) hb
        omega
      have hend' : pr + ((tests + 1 : Nat) : Int) * (nw : Int) ≤ (t.length : Int) := by
        simpa using hend
      obtain ⟨row, hr, hrl, _⟩ := readRow_some (t := t) nw (pr + (j : Int) * (nw : Int))
        (row_nonneg h0) (row_within hend' (by omega))
      exact ⟨orRow acc row, by simp only [predsOf, ha, if_pos hb, hr, Option.map_some],
        by simp [orRow_length, hl, hrl]⟩
    · exact ⟨acc, by simp only [predsOf, ha, if_neg hb], hl⟩

theorem getD_lt {α : Type} {l : List α} {i : Nat} (d : α) (h : i < l.length) :
    l.getD i d = l[i] := by
  simp [List.getD_eq_getElem?_getD, List.getElem?_eq_getElem h]

theorem getD_ge {α : Type} {l : List α} {i : Nat} (d : α) (h : l.length ≤ i) : l.getD i d = d := by
  simp [List.getD_eq_getElem?_getD, List.getElem?_eq_none h]

theorem getD_mem_or {α : Type} (l : List α) (i : Nat) (d : α) : l.getD i d ∈ l ∨ l.getD i d = d := by
  by_cases h : i < l.length
  · left
    rw [getD_lt d h]
    exact List.getElem_mem h
  · right
    exact getD_ge d (by omega)

/-- **The backward pass of `regexCaptureSpansOf` reads nothing outside the
table or the text**, and leaves for each position a set of `nw` ints with
no bit past the tests. -/
theorem backFrom_some {t : List Int} {cs : List Nat} {instrs tests nw : Nat} {prog ci pr bs : Int}
    (hs : SimWf t instrs tests nw prog ci pr bs) (hcs : ∀ c, c ∈ cs → c < 256) :
    ∀ (i : Nat) (sets : List (List Nat)), i ≤ cs.length →
      (∀ row, row ∈ sets → row.length = nw ∧ Bits tests row) →
      ∃ sets', backFrom t cs (tests : Int) nw pr bs i sets = some sets' ∧
        sets'.length = sets.length ∧ ∀ row, row ∈ sets' → row.length = nw ∧ Bits tests row
  | 0, sets, _, hsets => ⟨sets, rfl, rfl, hsets⟩
  | i + 1, sets, hi, hsets => by
    have hnn := hs.nonneg
    have hpe := hs.pr_end
    have hpe' : pr + ((tests + 1 : Nat) : Int) * (nw : Int) ≤ (t.length : Int) := by
      simpa using hs.pr_end
    -- the tests that can come before what can be taken at the next position
    have hbefore : ∃ before,
        (if i + 1 = cs.length then readRow t nw (pr + (tests : Int) * (nw : Int))
         else predsOf t pr nw (sets.getD (i + 1) []) (nw * 32)) = some before ∧
        before.length = nw := by
      by_cases hl : i + 1 = cs.length
      · rw [if_pos hl]
        obtain ⟨row, hr, hrl, _⟩ := readRow_some (t := t) nw (pr + (tests : Int) * (nw : Int))
          (row_nonneg hnn.2.1) (row_within hpe' (by omega))
        exact ⟨row, hr, hrl⟩
      · rw [if_neg hl]
        have hb : Bits tests (sets.getD (i + 1) []) := by
          rcases getD_mem_or sets (i + 1) [] with h | h
          · exact (hsets _ h).2
          · rw [h]; exact bits_nil tests
        exact predsOf_some hnn.2.1 hpe hb (nw * 32)
    obtain ⟨before, hbe, hbl⟩ := hbefore
    have hc : cs[i]? = some cs[i] := List.getElem?_eq_getElem (by omega)
    have hc256 : cs[i] < 256 := hcs _ (List.getElem_mem (by omega))
    have hbe' : bs + ((256 : Nat) : Int) * (nw : Int) ≤ (t.length : Int) := by
      simpa using hs.bs_end
    obtain ⟨takes, htk, htl, hta⟩ := readRow_some (t := t) nw (bs + (cs[i] : Int) * (nw : Int))
      (row_nonneg hnn.2.2) (row_within hbe' hc256)
    have htb : Bits tests takes := by
      intro w b hb hbit
      by_cases hw : w < nw
      · obtain ⟨x, hx, hg⟩ := hta w hw
        rw [hg] at hbit
        exact hs.bytes cs[i] w hc256 hw x hx b hb hbit
      · rw [getD_ge 0 (by omega)] at hbit
        simp at hbit
    have hsets' : ∀ row, row ∈ sets.set i (andRow before takes) →
        row.length = nw ∧ Bits tests row := by
      intro row hrow
      rcases List.mem_or_eq_of_mem_set hrow with h | h
      · exact hsets row h
      · subst h
        exact ⟨by simp [andRow_length, hbl, htl], bits_andRow before htb⟩
    by_cases hz : (andRow before takes).all (· == 0) = true
    · refine ⟨sets.set i (andRow before takes), ?_, by simp, hsets'⟩
      simp only [backFrom, hbe, hc, htk, if_pos hz]
    · obtain ⟨sets', j1, j2, j3⟩ :=
        backFrom_some hs hcs i (sets.set i (andRow before takes)) (by omega) hsets'
      refine ⟨sets', ?_, by simpa using j2, j3⟩
      simp only [backFrom, hbe, hc, htk, if_neg hz]
      exact j1

/-- Whether a test can be taken at a position is in the table and in the
position's set. -/
theorem viableSim_some {t : List Int} {instrs tests nw : Nat} {prog ci pr bs : Int}
    (hs : SimWf t instrs tests nw prog ci pr bs)
    {sets : List (List Nat)} (hsets : ∀ row, row ∈ sets → row.length = nw) {i : Nat}
    (hi : i < sets.length) {pc : Nat} (hpc : pc < instrs)
    (hop : rd t (prog + 3 * (pc : Int)) = some 1) :
    ∃ b, viableSim t ci sets i (pc : Int) = some b := by
  have hnn := hs.nonneg
  have he := hs.ci_end
  obtain ⟨k, hk⟩ := rd_some (t := t) (k := ci + (pc : Int)) (by omega) (by omega)
  obtain ⟨k0, k1⟩ := hs.index pc hpc hop k hk
  have hrow : sets[i]? = some sets[i] := List.getElem?_eq_getElem hi
  have hrl := hsets sets[i] (List.getElem_mem hi)
  have hnw := hs.nw_eq
  have hlt : k.toNat / 32 < sets[i].length := by omega
  have hw := List.getElem?_eq_getElem hlt
  exact ⟨(sets[i][k.toNat / 32]).testBit (k.toNat % 32),
    by simp only [viableSim, hk, if_neg (show ¬ k < 0 by omega), hrow, hw]⟩

/-- **`regexCaptureSpansOf` reads nothing outside the table, the text or
the slots**, for a text of bytes. -/
theorem spansOf_some {t : List Int} {slots instrs tests nw : Nat} {prog ci pr bs : Int}
    (hp : ProgWf t slots instrs prog) (hs : SimWf t instrs tests nw prog ci pr bs)
    {cs : List Nat} (hcs : ∀ c, c ∈ cs → c < 256) :
    ∃ sp, spansOf t cs = some sp ∧ sp.length = slots := by
  have hnw : (((tests : Int) + 31) / 32).toNat = nw := by
    have := hs.nw_eq
    omega
  obtain ⟨sets, h1, h2, h3⟩ := backFrom_some hs hcs cs.length
    (List.replicate (cs.length + 1) (List.replicate nw 0)) (Nat.le_refl _)
    (by
      intro row hrow
      rw [List.eq_of_mem_replicate hrow]
      refine ⟨by simp, ?_⟩
      intro w b _ hbit
      by_cases hw : w < nw <;> simp [hw] at hbit)
  obtain ⟨sp, j1, j2⟩ := walk_some (V := Nat) (n := cs.length) hp
    (here := fun i => some (some i)) (viable := viableSim t ci sets)
    (fun j _ => ⟨_, rfl⟩)
    (fun j v hj hv pc hpc hop => by
      cases hv
      exact viableSim_some hs (fun row hrow => (h3 row hrow).1)
        (by rw [h2]; simp; omega) hpc hop)
  refine ⟨sp, ?_, j2⟩
  simp only [spansOf, hs.tests_eq, hs.ci_eq, hs.pr_eq, hs.bs_eq,
    if_neg (show ¬ (tests : Int) < 0 by omega), hnw, h1]
  exact j1

/-- **`regexCaptureChars` reads nothing outside the text or the array it
fills, and fills it with the text.** -/
theorem charsFrom_eq {cs : List Nat} : ∀ (f i : Nat) (out : List Nat), out.length = cs.length →
    i ≤ cs.length → cs.length - i < f → (∀ j, j < i → out[j]? = cs[j]?) →
    charsFrom cs cs.length f i out = some cs
  | 0, _, _, _, _, hf, _ => by omega
  | f + 1, i, out, ho, hi, hf, hinv => by
    by_cases he : i = cs.length
    · have : out = cs := by
        apply List.ext_getElem?
        intro j
        by_cases hj : j < i
        · exact hinv j hj
        · rw [List.getElem?_eq_none (by omega), List.getElem?_eq_none (by omega)]
      simp only [charsFrom, if_pos he, this]
    · have hc : cs[i]? = some cs[i] := List.getElem?_eq_getElem (by omega)
      have hr := charsFrom_eq (cs := cs) f (i + 1) (out.set i cs[i]) (by simp [ho])
        (by omega) (by omega)
        (by
          intro j hj
          by_cases hji : j = i
          · subst hji
            rw [List.getElem?_set_self (by omega), hc]
          · rw [List.getElem?_set_ne (by omega)]
            exact hinv j (by omega))
      simp only [charsFrom, if_neg he, hc, if_pos (show i < out.length by omega), hr]

/-- **The groups of an expression are found through a table without an
automaton without a read outside the table, the slots or the text**, for
a text of bytes. -/
theorem spansSim_some {t : List Int} {slots instrs tests nw : Nat} {prog ci pr bs : Int}
    (hp : ProgWf t slots instrs prog) (hs : SimWf t instrs tests nw prog ci pr bs)
    {cs : List Nat} (hcs : ∀ c, c ∈ cs → c < 256) :
    ∃ sp, spansSim t cs = some sp ∧ sp.length = slots := by
  obtain ⟨sp, h1, h2⟩ := spansOf_some hp hs hcs
  have hc := charsFrom_eq (cs := cs) (cs.length + 1) 0 (List.replicate cs.length 0) (by simp)
    (by omega) (by omega) (by intro j hj; omega)
  exact ⟨sp, by simp only [spansSim, hc, Option.bind_some, h1], h2⟩

/--
**The readers of a capture table read nothing outside**: for a table that
is `Table.Wf` and a text of bytes, the readers the compiler has a match
call for the table give the slots, without a read outside the table, the
trace, the sets, the slots or the text.
-/
theorem captureSpans_some {t : List Int} (h : Table.Wf t) {cs : List Nat}
    (hcs : ∀ c, c ∈ cs → c < 256) : ∃ sp, captureSpans t cs = some sp := by
  obtain ⟨slots, instrs, prog, hp, hk⟩ := h
  rcases hk with ⟨h0, states, to, tb, lo, lv, hd⟩ | ⟨⟨x, hx, hne⟩, tests, nw, ci, pr, bs, hs⟩
  · obtain ⟨sp, h1, _⟩ := spansDfa_some hp hd cs
    exact ⟨sp, by simp [captureSpans, h0, h1]⟩
  · obtain ⟨sp, h1, _⟩ := spansSim_some hp hs hcs
    exact ⟨sp, by simp [captureSpans, hx, hne, h1]⟩

/-! ### The test -/

theorem g_of_rd {t : List Int} {k x : Int} (h : rd t k = some x) : g t k = x := by
  simp [g, h]

theorem rd_g {t : List Int} {k : Int} (h0 : 0 ≤ k) (h1 : k < (t.length : Int)) :
    rd t k = some (g t k) := by
  obtain ⟨x, hx⟩ := rd_some h0 h1
  rw [g_of_rd hx]
  exact hx

theorem allBelow_iff {n : Nat} {p : Nat → Bool} :
    allBelow n p = true ↔ ∀ k, k < n → p k = true := by
  simp [allBelow]

theorem progWf_of_progWfB {t : List Int} (h : progWfB t = true) :
    ProgWf t (g t hSlots).toNat (g t hInstrs).toNat (g t hProgram) := by
  simp only [progWfB, Bool.and_eq_true, Bool.or_eq_true, decide_eq_true_eq, allBelow_iff,
    bne_iff_ne, ne_eq] at h
  obtain ⟨⟨⟨⟨⟨⟨⟨hh, hs⟩, hi⟩, hp0⟩, hpe⟩, he0⟩, he1⟩, hall⟩ := h
  have hlen : (13 : Int) ≤ (t.length : Int) := by
    simp only [headerSize] at hh
    omega
  refine { header := hh, slots_eq := ?_, instrs_eq := ?_, prog_eq := ?_, prog_nonneg := hp0,
           prog_end := ?_, entry := ?_, instr := ?_ }
  · rw [rd_g (by decide) (by show (1 : Int) < _; omega), Int.toNat_of_nonneg hs]
  · rw [rd_g (by decide) (by show (2 : Int) < _; omega), Int.toNat_of_nonneg hi]
  · exact rd_g (by decide) (by show (3 : Int) < _; omega)
  · rw [Int.toNat_of_nonneg hi]
    exact hpe
  · exact ⟨_, rd_g (by decide) (by show (0 : Int) < _; omega), he0,
      by rw [Int.toNat_of_nonneg hi]; exact he1⟩
  · intro pc hpc op a b hop ha hb
    have := hall pc hpc
    rw [g_of_rd hop, g_of_rd ha, g_of_rd hb] at this
    refine ⟨fun e => ?_, fun e => ?_, fun e => ?_⟩ <;> omega

theorem dfaWf_of_dfaWfB {t : List Int} (hh : headerSize ≤ t.length) (h : dfaWfB t = true) :
    DfaWf t (g t hInstrs).toNat (statesOf t).toNat (g t hTransOffsets) (g t hTrans)
      (g t hLiveOffsets) (g t hLive) := by
  simp only [dfaWfB, Bool.and_eq_true, decide_eq_true_eq, allBelow_iff] at h
  obtain ⟨⟨⟨⟨⟨⟨⟨⟨h1, h2⟩, h3⟩, h4⟩, h5⟩, h6⟩, h7⟩, ht⟩, hl⟩ := h
  have hlen : (13 : Int) ≤ (t.length : Int) := by
    simp only [headerSize] at hh
    omega
  refine { to_eq := ?_, tb_eq := ?_, lo_eq := ?_, lv_eq := ?_, nonneg := ⟨h1, h2, h3, h4⟩,
           states_pos := by omega, to_end := by omega, lo_end := by omega, trans := ?_,
           live := ?_ }
  · exact rd_g (by decide) (by show (4 : Int) < _; omega)
  · exact rd_g (by decide) (by show (5 : Int) < _; omega)
  · exact rd_g (by decide) (by show (6 : Int) < _; omega)
  · exact rd_g (by decide) (by show (7 : Int) < _; omega)
  · intro s hs o1 o2 ho1 ho2
    have := ht s hs
    rw [g_of_rd ho1, g_of_rd ho2] at this
    obtain ⟨⟨⟨⟨a1, a2⟩, a3⟩, a4⟩, a5⟩ := this
    refine ⟨((o2 - o1) / 3).toNat, a1, by omega, a4, ?_⟩
    intro j hj x hx
    have := a5 j hj
    rw [g_of_rd hx] at this
    omega
  · intro s hs a b ha hb
    have := hl s hs
    rw [g_of_rd ha, g_of_rd hb] at this
    obtain ⟨⟨⟨a1, a2⟩, a3⟩, a5⟩ := this
    refine ⟨a1, a2, a3, ?_⟩
    intro k hk x hx
    have := a5 k hk
    rw [g_of_rd hx] at this
    omega

theorem simWf_of_simWfB {t : List Int} (hh : headerSize ≤ t.length) (hi : 0 ≤ g t hInstrs)
    (h : simWfB t = true) :
    SimWf t (g t hInstrs).toNat (g t hChars).toNat (((g t hChars).toNat + 31) / 32)
      (g t hProgram) (g t hCharIndex) (g t hPreds) (g t hByteSets) := by
  simp only [simWfB, Bool.and_eq_true, Bool.or_eq_true, decide_eq_true_eq, allBelow_iff,
    bne_iff_ne, ne_eq, Bool.not_eq_true'] at h
  obtain ⟨⟨⟨⟨⟨⟨⟨⟨h1, h2⟩, h3⟩, h4⟩, h5⟩, h6⟩, h7⟩, hix⟩, hby⟩ := h
  have hlen : (13 : Int) ≤ (t.length : Int) := by
    simp only [headerSize] at hh
    omega
  have e1 : (((g t hChars).toNat : Nat) : Int) = g t hChars := Int.toNat_of_nonneg h1
  have e2 : ((((g t hChars).toNat + 31) / 32 : Nat) : Int) = (g t hChars + 31) / 32 := by omega
  refine { tests_eq := ?_, ci_eq := ?_, pr_eq := ?_, bs_eq := ?_, nw_eq := rfl,
           nonneg := ⟨h2, h3, h4⟩, ci_end := ?_, pr_end := ?_, bs_end := ?_, index := ?_,
           bytes := ?_ }
  · rw [rd_g (by decide) (by show (9 : Int) < _; omega), e1]
  · exact rd_g (by decide) (by show (10 : Int) < _; omega)
  · exact rd_g (by decide) (by show (11 : Int) < _; omega)
  · exact rd_g (by decide) (by show (12 : Int) < _; omega)
  · rw [Int.toNat_of_nonneg hi]
    exact h5
  · rw [e1, e2]
    exact h6
  · rw [e2]
    exact h7
  · intro pc hpc hop k hk
    have := hix pc hpc
    rw [g_of_rd hop, g_of_rd hk] at this
    omega
  · intro c w hc hw x hx b hb hbit
    rw [e2] at hx
    have := hby c hc w (by omega) b hb
    rw [g_of_rd hx] at this
    rcases this with h | h
    · rw [h] at hbit
      cases hbit
    · omega

/-- **A table that passes the test is one the readers can read.** -/
theorem wf_of_wfB {t : List Int} (h : wfB t = true) : Table.Wf t := by
  simp only [wfB, Bool.and_eq_true] at h
  obtain ⟨hp, hk⟩ := h
  have hpw := progWf_of_progWfB hp
  have hh := hpw.header
  have hi : 0 ≤ g t hInstrs := by
    simp only [progWfB, Bool.and_eq_true, decide_eq_true_eq] at hp
    exact hp.1.1.1.1.1.2
  have hsim : rd t hSimulated = some (g t hSimulated) :=
    rd_g (by decide) (by show (8 : Int) < _; simp only [headerSize] at hh; omega)
  refine ⟨_, _, _, hpw, ?_⟩
  by_cases h0 : g t hSimulated = 0
  · rw [if_pos h0] at hk
    exact .inl ⟨by rw [hsim, h0], _, _, _, _, _, dfaWf_of_dfaWfB hh hk⟩
  · rw [if_neg h0] at hk
    exact .inr ⟨⟨_, hsim, h0⟩, _, _, _, _, _, simWf_of_simWfB hh hi hk⟩

/-- So the readers read nothing outside a table that passes the test. -/
theorem captureSpans_some_of_wfB {t : List Int} (h : wfB t = true) {cs : List Nat}
    (hcs : ∀ c, c ∈ cs → c < 256) : ∃ sp, captureSpans t cs = some sp :=
  captureSpans_some (wf_of_wfB h) hcs

end HobbesCore.Capture
