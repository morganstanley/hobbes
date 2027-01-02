/-
A new record that is written through its tails.

The boot scripts fill a record a member at a time, in a function per member:
`convertInto` (`convert.hob`) is

    convertInto s r = do { recordHeadValue(r) <- convert(fieldValue(s)); convertInto(s, recordTail(r)); }

at a record of a head and a tail, and `()` at the record with no members.
`readFromInto` (`proccodec.hob`) and `flipInto` (`flip.hob`) are the same with
other code for the member's value (`flipMembers`, at the end, for `flip`). Each function writes the first member of
the record it is handed and hands the tail of that record, which is the same
record from its second member on (`Term.rtail`), to the function for the
members that are left. At a tuple it hands on the tail of the source as well.

What is shown here is of that chain, whatever the code for each member's value
is, so long as it is code around the first argument (the source `s`) and so
does not name the record: every run of the chain that has stopped has every
member of the record written, or is about to fail in the code for a member's
value, which could not reach the record (`intoFn_stops`). So a record that
`newPrim` made, handed to the chain, has every member written when the chain
is done, and nothing reads a member before it is written (`newInto_stops`,
`newInto_fails_only_in_the_members`).

A member that is itself a record is filled in place by a chain of its own in
the boot scripts. That is in `HobbesCore/FillNested.lean`.
-/
import HobbesCore.FillRecord

namespace HobbesCore

/--
Code around a term: the term is what is evaluated first, the code has no
variable and no address of its own, and it has a type only if the term has.
-/
structure Around (E : Term → Term) : Prop where
  ctx : EvalCtx E
  subst : ∀ (σ : Nat → Term) (t : Term), (E t).subst σ = E (t.subst σ)
  clean : ∀ (T : Nat → Prop) (t : Term), t.Clean T → (E t).Clean T

theorem Around.id : Around (fun t => t) := ⟨EvalCtx.id, fun _ _ => rfl, fun _ _ h => h⟩

theorem Around.comp {E F : Term → Term} (hE : Around E) (hF : Around F) :
    Around (fun t => E (F t)) :=
  ⟨hE.ctx.comp hF.ctx, fun σ t => by rw [hE.subst, hF.subst],
    fun T t h => hE.clean T _ (hF.clean T t h)⟩

/-- A member of it. -/
theorem Around.proj (l : String) : Around (fun t => .proj t l) :=
  ⟨⟨.proj, .proj, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩, fun _ _ => rfl, fun _ _ h => h⟩

/-- An operator applied to it. -/
theorem Around.op1 (o : Op1) : Around (fun t => .op1 o t) :=
  ⟨⟨.op1, .op1, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩, fun _ _ => rfl, fun _ _ h => h⟩

/-- A function called with it. -/
theorem Around.call (f : Term) [Code f] :
    Around (fun t => .app f (.argCons ".f0" t .recNil)) :=
  ⟨(EvalCtx.appR Code.value).comp (EvalCtx.argConsL ".f0" .recNil),
    fun σ t => by
      show Term.app (f.subst σ) (.argCons ".f0" (t.subst σ) .recNil) = _
      rw [Code.subst_eq],
    fun T t h => by
      show (f.Clean T ∧ t.Clean T ∧ True)
      exact ⟨Code.clean_any f T, h, trivial⟩⟩

/-- A function called with it after another argument, which is a function. -/
theorem Around.callWith (f g : Term) [Code f] [Code g] :
    Around (fun t => .app f (.argCons ".f0" g (.argCons ".f1" t .recNil))) :=
  ⟨((EvalCtx.appR Code.value).comp (EvalCtx.argConsR ".f0" Code.value)).comp
      (EvalCtx.argConsL ".f1" .recNil),
    fun σ t => by
      show Term.app (f.subst σ) (.argCons ".f0" (g.subst σ) (.argCons ".f1" (t.subst σ) .recNil)) = _
      rw [Code.subst_eq, Code.subst_eq],
    fun T t h => by
      show (f.Clean T ∧ g.Clean T ∧ t.Clean T ∧ True)
      exact ⟨Code.clean_any f T, Code.clean_any g T, h, trivial⟩⟩

/-- The members a chain writes, each with the code for its value around the source. -/
abbrev Members := List (String × (Term → Term))

def AllAround (ms : Members) : Prop := ∀ p, p ∈ ms → Around p.2

/-- The record handed on: its tail, or `()` where no member is left. -/
def tailArg (rest : Members) (a : Term) : Term :=
  match rest with
  | [] => .let_ (.proj a ".f1") (.lit .unit)
  | _ :: _ => .rtail (.proj a ".f1")

/--
How a chain hands its source on: the source itself, where the members are
converted by name; its tail, where they are converted in order, as a tuple's
are, and `()` after the last; or its tail after the last as well, which is
the chain for a tuple that is shorter than its source, where the source has
members left when the last is written.
-/
inductive Src
  | byName
  | inOrder
  | inOrderPast

/-- `false` is by name and `true` in order, the source as long as what is filled. -/
def Src.ofBool : Bool → Src
  | false => .byName
  | true => .inOrder

instance : Coe Bool Src := ⟨Src.ofBool⟩

/--
The source handed on: the source itself where the members are converted by
name, and its tail where they are converted in order (`tup`), as a tuple's are.
-/
def srcArg (tup : Src) (rest : Members) (a : Term) : Term :=
  match tup, rest with
  | .byName, _ => .proj a ".f0"
  | .inOrder, [] => .let_ (.proj a ".f0") (.lit .unit)
  | .inOrder, _ :: _ => .rtail (.proj a ".f0")
  | .inOrderPast, _ => .rtail (.proj a ".f0")

/-- The arguments handed on: the source, and the tail of the record. -/
def tailArgs (tup : Src) (rest : Members) (a : Term) : Term :=
  .argCons ".f0" (srcArg tup rest a) (.argCons ".f1" (tailArg rest a) .recNil)

/--
The chain: `\(s, r). do { r.l <- E(s); into(s, recordTail(r)); }` for each
member, and `\(s, ()). ()` at the end.
-/
def intoFn (tup : Bool) : Members → Term
  | [] => .fixfn (.lit .unit)
  | (l, E) :: rest =>
    .fixfn (.let_ (.rset (.proj (.var 0) ".f1") l (E (.proj (.var 0) ".f0")))
      (.let_ (.app (intoFn tup rest) (tailArgs tup rest (.var 1))) (.lit .unit)))

theorem tailArgs_subst (tup : Src) (rest : Members) (a : Term) (σ : Nat → Term) :
    (tailArgs tup rest a).subst σ = tailArgs tup rest (a.subst σ) := by
  cases tup <;> cases rest <;> rfl

theorem intoFn_subst (tup : Bool) : ∀ (ms : Members), AllAround ms →
    ∀ σ : Nat → Term, (intoFn tup ms).subst σ = intoFn tup ms
  | [], _, _ => rfl
  | (l, E) :: rest, h, σ => by
    have hE := h (l, E) List.mem_cons_self
    have hr := intoFn_subst tup rest (fun p hp => h p (List.mem_cons_of_mem _ hp))
    show Term.fixfn (.let_
      (.rset (.proj (.var 0) ".f1") l ((E (.proj (.var 0) ".f0")).subst (upTm (upTm σ))))
      (.let_ (.app ((intoFn tup rest).subst (upTm (upTm (upTm σ))))
        ((tailArgs tup rest (.var 1)).subst (upTm (upTm (upTm σ))))) (.lit .unit))) = _
    rw [hE.subst, hr, tailArgs_subst]
    rfl

/-- What a function of the chain does with its arguments at `a`. -/
def intoBody (tup : Bool) (a : Nat) (l : String) (E : Term → Term) (rest : Members) : Term :=
  .let_ (.rset (.proj (.loc a) ".f1") l (E (.proj (.loc a) ".f0")))
    (.let_ (.app (intoFn tup rest) (tailArgs tup rest (.loc a))) (.lit .unit))

theorem intoFn_call {tup : Bool} {μ : Store} {a : Nat} {l : String} {E : Term → Term} {rest : Members}
    (hE : Around E) (hr : AllAround rest) :
    Step μ (.app (intoFn tup ((l, E) :: rest)) (.loc a)) μ (intoBody tup a l E rest) := by
  have e : (Term.let_ (.rset (.proj (.var 0) ".f1") l (E (.proj (.var 0) ".f0")))
      (.let_ (.app (intoFn tup rest) (tailArgs tup rest (.var 1))) (.lit .unit))).subst
        (instTm2 (.loc a) (intoFn tup ((l, E) :: rest))) = intoBody tup a l E rest := by
    show Term.let_ (.rset (.proj (.loc a) ".f1") l ((E (.proj (.var 0) ".f0")).subst _))
      (.let_ (.app ((intoFn tup rest).subst _) ((tailArgs tup rest (.var 1)).subst _)) (.lit .unit)) = _
    rw [hE.subst, intoFn_subst tup rest hr, tailArgs_subst]
    rfl
  rw [← e]
  exact Step.betaFix .loc

theorem intoFn_value (tup : Bool) (ms : Members) : Value (intoFn tup ms) := by
  cases ms with
  | nil => exact .fixfn
  | cons p rest => exact .fixfn

/-- A value in a record of a store that is what its typing says names only addresses of the store. -/
theorem StoreOk.cell_closed {S : Ctx} {μ : Store} {a : Nat} {ls : List String} {cs : Cells}
    {v : Term} (hok : StoreOk S μ) (ha : nth? μ a = some (.record ls cs)) (hv : some v ∈ cs) :
    v.Clean (fun l => μ.length ≤ l) := by
  have hlt : a < S.length := by rw [← hok.1]; exact nth?_lt _ _ _ ha
  obtain ⟨Ta, hTa⟩ := nth?_of_lt S a hlt
  rw [← lookup_eq_nth?] at hTa
  rw [hok.1]
  cases hok.2 a _ Ta ha hTa with
  | record _ hcs => exact hcs.closed v hv

/--
The arguments handed on are made: the source as it was, and the tail of the
record, in a record of arguments that is new.
-/
theorem tailArgs_steps {μ : Store} {a : Nat} {sv zv : Term} (tup : Src) (rest : Members)
    (ha : nth? μ a = some (.record [".f0", ".f1"] [some sv, some zv]))
    (hsv : Value sv) (hzv : Value zv) :
    ∃ μ4 a' sv' zv', Steps μ (tailArgs tup rest (.loc a)) μ4 (.loc a') ∧ Ext μ μ4 ∧
      nth? μ4 a' = some (.record [".f0", ".f1"] [some sv', some zv']) ∧ μ.length ≤ a' ∧
      Value sv' ∧ (∀ T : Nat → Prop, sv.Clean T → sv'.Clean T) ∧
      Value zv' ∧ (rest ≠ [] → zv' = .rtail zv) := by
  have i0 : idx? [".f0", ".f1"] ".f0" = some 0 := by simp [idx?]
  have i1 : idx? [".f0", ".f1"] ".f1" = some 1 := by simp [idx?]
  obtain ⟨sv', hsv', hsc, hs⟩ : ∃ sv', Value sv' ∧ (∀ T : Nat → Prop, sv.Clean T → sv'.Clean T) ∧
      Steps μ (srcArg tup rest (.loc a)) μ sv' := by
    cases tup with
    | byName => exact ⟨sv, hsv, fun _ h => h, .step (.projRead .loc ha i0 rfl) .refl⟩
    | inOrder =>
      cases rest with
      | nil =>
        exact ⟨.lit .unit, .lit, fun _ _ => trivial,
          .step (.let_ (.projRead .loc ha i0 rfl)) (.step (.letV hsv) .refl)⟩
      | cons p rest =>
        exact ⟨.rtail sv, .rtail hsv, fun _ h => h,
          .step (.rtail (.projRead .loc ha i0 rfl)) .refl⟩
    | inOrderPast =>
      exact ⟨.rtail sv, .rtail hsv, fun _ h => h,
        .step (.rtail (.projRead .loc ha i0 rfl)) .refl⟩
  obtain ⟨zv', hzv', hne, hz⟩ : ∃ zv', Value zv' ∧ (rest ≠ [] → zv' = .rtail zv) ∧
      Steps μ (tailArg rest (.loc a)) μ zv' := by
    cases rest with
    | nil =>
      exact ⟨.lit .unit, .lit, fun h => (h rfl).elim,
        .step (.let_ (.projRead .loc ha i1 rfl)) (.step (.letV hzv) .refl)⟩
    | cons p rest =>
      exact ⟨.rtail zv, .rtail hzv, fun _ => rfl, .step (.rtail (.projRead .loc ha i1 rfl)) .refl⟩
  have h1 : Steps μ (tailArgs tup rest (.loc a)) μ
      (.argCons ".f0" sv' (.argCons ".f1" (tailArg rest (.loc a)) .recNil)) :=
    (EvalCtx.argConsL ".f0" _).steps hs
  have h2 : Steps μ (.argCons ".f0" sv' (.argCons ".f1" (tailArg rest (.loc a)) .recNil)) μ
      (.argCons ".f0" sv' (.argCons ".f1" zv' .recNil)) :=
    ((EvalCtx.argConsR ".f0" hsv').comp (EvalCtx.argConsL ".f1" .recNil)).steps hz
  have h3 : Steps μ (.argCons ".f0" sv' (.argCons ".f1" zv' .recNil))
      (((μ ++ [Obj.record [] []]) ++ [Obj.record [".f1"] [some zv']]) ++
        [Obj.record [".f0", ".f1"] [some sv', some zv']])
      (.loc ((μ ++ [Obj.record [] []]) ++ [Obj.record [".f1"] [some zv']]).length) :=
    .step (.argConsR hsv' (.argConsR hzv' .mkRecNil))
      (.step (.argConsR hsv' (.mkArgCons hzv' .loc (nth?_append_length _ _)))
        (.step (.mkArgCons hsv' .loc (nth?_append_length _ _)) .refl))
  refine ⟨_, _, sv', zv', (h1.trans h2).trans h3,
    ⟨[Obj.record [] [], Obj.record [".f1"] [some zv'],
      Obj.record [".f0", ".f1"] [some sv', some zv']], by simp⟩,
    nth?_append_length _ _, by simp, hsv', hsc, hzv', hne⟩

/--
Where a chain that fills the record `r` has stopped: about to fail in code
that is not the chain's and could not reach `r`, or done, with every member of
`r` written.
-/
def TailFilled (r : Nat) (ls : List String) (μ' : Store) (u : Term) : Prop :=
  (∀ q, Fault q μ' u → ForeignFault r q) ∧
  (Value u → u = .lit .unit ∧ ∃ cs, nth? μ' r = some (.record ls cs) ∧ Written cs)

/-- Each member the chain writes is the first of the record it is handed. -/
def Heads (ls : List String) : Nat → Members → Prop
  | _, [] => True
  | k, (l, _) :: rest => idx? (viewLabels ls k) l = some 0 ∧ Heads ls (k + 1) rest

set_option maxHeartbeats 1000000 in
/--
The chain, called with a source and the record `r` from its member `k` on,
where the members before `k` are written and nothing has been written to the
rest, one for each function of the chain. Every run of it that has stopped is
done, with every member of `r` written, or is about to fail in the code for a
member's value.
-/
theorem intoFn_stops {tup : Bool} {r : Nat} {ls : List String} :
    ∀ (ms : Members) (k : Nat) (T : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty)
      (sv zv : Term) (cs : Cells),
      AllAround ms →
      nth? μ a = some (.record [".f0", ".f1"] [some sv, some zv]) →
      Value sv → sv.Clean T → (ms ≠ [] → RecRef zv r k) → Value zv →
      nth? μ r = some (.record ls cs) → a ≠ r →
      FilledTo k cs → cs.length = k + ms.length → Heads ls k ms →
      Framed T μ → T r → T a →
      StoreOk S μ → HasType S [] (.app (intoFn tup ms) (.loc a)) A →
      ∀ (μ' : Store) (e' : Term), Steps μ (.app (intoFn tup ms) (.loc a)) μ' e' → Stuck μ' e' →
        TailFilled r ls μ' e'
  | [], k, T, μ, a, S, A, sv, zv, cs, _, _, _, _, _, _, hr, _, hfill, hlen, _, _, _, _, _, _ => by
    intro μ' e' h' hstuck
    have hseg : Steps μ (.app (intoFn tup []) (.loc a)) μ (.lit .unit) := .step (.betaFix .loc) .refl
    have h2 := hseg.past_stuck h' hstuck
    cases h2 with
    | refl =>
      refine ⟨fun _ hq => (Value.lit.no_fault hq).elim, fun _ => ⟨rfl, cs, hr, fun m hm => ?_⟩⟩
      exact hfill.1 m (by simpa [hlen] using hm)
    | step hs _ => exact (Value.lit.no_step hs).elim
  | (l, E) :: rest, k, T, μ, a, S, A, sv, zv, cs, hall, ha, hsv, hsvT, hzr, hzv, hr, har, hfill,
      hlen, hheads, hfr, hTr, hTa, hok, ht => by
    intro μ' e' h' hstuck
    have hE := hall (l, E) List.mem_cons_self
    have hrest : AllAround rest := fun p hp => hall p (List.mem_cons_of_mem _ hp)
    have hrr : RecRef zv r k := hzr (by simp)
    obtain ⟨hk, hheads'⟩ := hheads
    have i0 : idx? [".f0", ".f1"] ".f0" = some 0 := by simp [idx?]
    have i1 : idx? [".f0", ".f1"] ".f1" = some 1 := by simp [idx?]
    -- the function is called, and reads the record and the source from its arguments
    obtain ⟨R, hRdef⟩ : ∃ R, R = Term.let_ (.app (intoFn tup rest) (tailArgs tup rest (.loc a))) (.lit .unit) :=
      ⟨_, rfl⟩
    have EC : EvalCtx (fun t => Term.let_ (.rset zv l t) R) :=
      (EvalCtx.let_ R).comp (EvalCtx.rsetV l hzv)
    have hseg : Steps μ (.app (intoFn tup ((l, E) :: rest)) (.loc a)) μ (.let_ (.rset zv l (E sv)) R) := by
      refine .step (intoFn_call hE hrest) ?_
      rw [intoBody, ← hRdef]
      exact .step (.let_ (.rsetE (.projRead .loc ha i1 rfl)))
        (.step (EC.step (hE.ctx.step (.projRead .loc ha i0 rfl))) .refl)
    obtain ⟨S2, hok2, ht2⟩ := hseg.preserves hok ht
    have h2 := hseg.past_stuck h' hstuck
    -- the code for the member's value runs, and cannot reach the record or the arguments
    rcases foreign_call EC hfr (t0 := E sv) (hE.clean T sv hsvT) hok2 ht2 h2 hstuck with
      ⟨q0, hq0, hff⟩ | ⟨μv, w, Sv, hw, _, hrest', _, hfrv, heq, hokv, htv⟩
    · exact ⟨fun q hq => by rw [← hq0.kind_unique hq]; exact hff r hTr,
        fun hv => (hv.no_fault hq0).elim⟩
    have hrv : nth? μv r = some (.record ls cs) := by rw [heq r hTr]; exact hr
    have hav : nth? μv a = some (.record [".f0", ".f1"] [some sv, some zv]) := by
      rw [heq a hTa]; exact ha
    have hklt : k < cs.length := by rw [hlen]; simp
    have hnone : nth? cs (0 + k) = some none := by
      rw [Nat.zero_add]; exact hfill.2 k (Nat.le_refl _) hklt
    obtain ⟨B, hwB⟩ : ∃ B, HasType Sv [] w B := by
      cases htv with
      | let_ he _ => cases he with
        | rset _ _ hv => exact ⟨_, hv⟩
    obtain ⟨μ1, w', hcopy, hext⟩ := copy_blank hokv hw hwB
    have hR : R.subst0 (.lit .unit) = R := by
      rw [hRdef]
      show Term.let_ (.app ((intoFn tup rest).subst _) ((tailArgs tup rest (.loc a)).subst _)) (.lit .unit) = _
      rw [intoFn_subst tup rest hrest, tailArgs_subst]
      rfl
    -- the member is written
    have hseg3 : Steps μv (.let_ (.rset zv l w) R) (setCell μ1 r (0 + k) (some w')) R := by
      refine .step (.let_ (.projWrite hw hrr hrv hk hnone hcopy)) (.step (.letV .lit) ?_)
      rw [hR]
      exact .refl
    rw [Nat.zero_add] at hseg3
    have hsvN : sv.Clean (fun l => μv.length ≤ l) :=
      hokv.cell_closed hav List.mem_cons_self
    have hfr3 := Framed.mark_written (k := k) (c := some w') hfrv hokv hTr hext Ext.refl
    have hr1 : nth? μ1 r = some (.record ls cs) := by
      rw [hext.nth_eq (nth?_lt _ _ _ hrv)]; exact hrv
    have hr3 : nth? (setCell μ1 r k (some w')) r = some (.record ls (setNth cs k (some w'))) :=
      nth?_setCell_record hr1
    have ha3 : nth? (setCell μ1 r k (some w')) a =
        some (.record [".f0", ".f1"] [some sv, some zv]) := by
      rw [nth?_setCell_ne har, hext.nth_eq (nth?_lt _ _ _ hav)]; exact hav
    have hlen3 : μv.length ≤ (setCell μ1 r k (some w')).length := by
      rw [length_setCell]; exact hext.length_le
    generalize setCell μ1 r k (some w') = μ3 at hseg3 hfr3 hr3 ha3 hlen3
    obtain ⟨S3, hok3, ht3⟩ := hseg3.preserves hokv htv
    have h3 := hseg3.past_stuck hrest' hstuck
    -- the arguments for the rest of the chain are made
    obtain ⟨μ4, a', sv', zv', hargs, hext4, ha4, hlen4, hsv', hsc, hzv', hzne⟩ :=
      tailArgs_steps tup rest ha3 hsv hzv
    have EC4 : EvalCtx (fun t => Term.let_ (.app (intoFn tup rest) t) (.lit .unit)) :=
      (EvalCtx.let_ _).comp (EvalCtx.appR (intoFn_value tup rest))
    have hseg4 : Steps μ3 R μ4 (.let_ (.app (intoFn tup rest) (.loc a')) (.lit .unit)) := by
      rw [hRdef]; exact EC4.steps hargs
    obtain ⟨S4, hok4, ht4⟩ := hseg4.preserves hok3 ht3
    have h4 := hseg4.past_stuck h3 hstuck
    have hfr4 := Framed.mark hfr3 hok3 hext4.length_le (fun l hl _ => hext4.nth_eq hl)
    obtain ⟨B4, ht4i⟩ := (EvalCtx.let_ (.lit .unit)).typed ht4
    have hrlt : r < μ3.length := nth?_lt _ _ _ hr3
    have IH := intoFn_stops (tup := tup) rest (k + 1) _ μ4 a' S4 B4 sv' zv'
      (setNth cs k (some w')) hrest ha4 hsv'
      (hsc _ (Term.Clean.or sv (Term.Clean.or sv hsvT (Term.Clean.mono (fun _ h => h.1) sv hsvN))
        (Term.Clean.mono (fun _ h => Nat.le_trans hlen3 h.1) sv hsvN)))
      (fun h => by rw [hzne h]; exact .tail hrr) hzv' (hext4.nth hr3)
      (fun e => by rw [e] at hlen4; exact Nat.lt_irrefl _ (Nat.lt_of_lt_of_le hrlt hlen4))
      (hfill.set hklt w')
      (by rw [length_setNth, hlen]; simp; omega) hheads' hfr4 (.inl (.inl hTr))
      (.inr ⟨hlen4, nth?_lt _ _ _ ha4⟩) hok4 ht4i
    rcases ctx_call (C := fun t => Term.let_ t (.lit .unit)) (EvalCtx.let_ (.lit .unit)) hok4 ht4 h4
        hstuck with ⟨q0, ts, hs5, hq0, hqu⟩ | ⟨μ5, w5, hw5, hs5, hrest5⟩
    · have hf := (IH μ' ts hs5 hq0.stuck).1 q0 hq0
      exact ⟨fun q hq => by rw [← hqu.kind_unique hq]; exact hf, fun hv => (hv.no_fault hqu).elim⟩
    · obtain ⟨rfl, cs5, hr5, hwr5⟩ := (IH μ5 w5 hs5 hw5.stuck).2 hw5
      have h6 := (Steps.step (.letV .lit) .refl :
        Steps μ5 (.let_ (.lit .unit) (.lit .unit)) μ5 (.lit .unit)).past_stuck hrest5 hstuck
      cases h6 with
      | refl => exact ⟨fun _ hq => (Value.lit.no_fault hq).elim, fun _ => ⟨rfl, cs5, hr5, hwr5⟩⟩
      | step hs _ => exact (Value.lit.no_step hs).elim

/-! ## A new record handed to the chain -/

/--
`\s. do { z = newPrim(); into(s, z); return z }`, at a record with the members
`ls`: what `convert`, `flip` and `readFrom` are at a record, with a chain for
`convertInto`, `flipInto` and `readFromInto`.
-/
def newInto (tup : Bool) (ls : List String) (ms : Members) : Term :=
  .fixfn (.let_ (.let_ (.lit .unit) (.rnew ls))
    (.let_ (.app (intoFn tup ms)
        (.argCons ".f0" (.proj (.var 1) ".f0") (.argCons ".f1" (.var 0) .recNil)))
      (.var 1)))

set_option maxHeartbeats 1000000 in
/--
Called with a source, where the chain has a function for each member of the
record and each writes the first member of what it is handed. Every run that
has stopped is at the new record with every member written, or is about to
fail in the code for a member's value, which could not reach the record.
-/
theorem newInto_stops {tup : Bool} {ls : List String} {ms : Members} {μ : Store} {S : Ctx} {A : Ty}
    {a0 : Nat} {sv : Term} (hall : AllAround ms) (hheads : Heads ls 0 ms)
    (hlen : ls.length = ms.length) (ha0 : nth? μ a0 = some (.record [".f0"] [some sv]))
    (hsv : Value sv) (hok : StoreOk S μ) (ht : HasType S [] (.app (newInto tup ls ms) (.loc a0)) A)
    {μ' : Store} {e' : Term} (h' : Steps μ (.app (newInto tup ls ms) (.loc a0)) μ' e')
    (hstuck : Stuck μ' e') : MembersOrForeign μ.length μ' e' := by
  have i0 : idx? [".f0"] ".f0" = some 0 := by simp [idx?]
  obtain ⟨μ1, hμ1⟩ : ∃ μ1, μ1 = μ ++ [Obj.record ls (List.replicate ls.length none)] := ⟨_, rfl⟩
  have hr1 : nth? μ1 μ.length = some (.record ls (List.replicate ls.length none)) := by
    rw [hμ1]; exact nth?_append_length _ _
  have ha1 : nth? μ1 a0 = some (.record [".f0"] [some sv]) := by
    rw [hμ1]; exact nth?_append_left _ _ _ _ ha0
  -- the record is made, and the arguments for the chain
  have e0 : (Term.let_ (.let_ (.lit .unit) (.rnew ls))
      (.let_ (.app (intoFn tup ms)
          (.argCons ".f0" (.proj (.var 1) ".f0") (.argCons ".f1" (.var 0) .recNil)))
        (.var 1))).subst (instTm2 (.loc a0) (newInto tup ls ms)) =
      .let_ (.let_ (.lit .unit) (.rnew ls))
        (.let_ (.app (intoFn tup ms)
            (.argCons ".f0" (.proj (.loc a0) ".f0") (.argCons ".f1" (.var 0) .recNil)))
          (.var 1)) := by
    show Term.let_ (.let_ (.lit .unit) (.rnew ls))
      (.let_ (.app ((intoFn tup ms).subst _)
          (.argCons ".f0" (.proj (.loc a0) ".f0") (.argCons ".f1" (.var 0) .recNil)))
        (.var 1)) = _
    rw [intoFn_subst tup ms hall]
  have e1 : (Term.let_ (.app (intoFn tup ms)
        (.argCons ".f0" (.proj (.loc a0) ".f0") (.argCons ".f1" (.var 0) .recNil)))
      (.var 1)).subst0 (.loc μ.length) =
      .let_ (.app (intoFn tup ms)
        (.argCons ".f0" (.proj (.loc a0) ".f0") (.argCons ".f1" (.loc μ.length) .recNil)))
      (.loc μ.length) := by
    show Term.let_ (.app ((intoFn tup ms).subst _)
        (.argCons ".f0" (.proj (.loc a0) ".f0") (.argCons ".f1" (.loc μ.length) .recNil)))
      (.loc μ.length) = _
    rw [intoFn_subst tup ms hall]
  have EC : EvalCtx (fun t => Term.let_ (.app (intoFn tup ms) t) (.loc μ.length)) :=
    (EvalCtx.let_ _).comp (EvalCtx.appR (intoFn_value tup ms))
  have hsegA : Steps μ (.app (newInto tup ls ms) (.loc a0)) μ1
      (.let_ (.app (intoFn tup ms)
        (.argCons ".f0" (.proj (.loc a0) ".f0") (.argCons ".f1" (.loc μ.length) .recNil)))
      (.loc μ.length)) := by
    have hb : Step μ (.app (newInto tup ls ms) (.loc a0)) μ
        (.let_ (.let_ (.lit .unit) (.rnew ls))
          (.let_ (.app (intoFn tup ms)
              (.argCons ".f0" (.proj (.loc a0) ".f0") (.argCons ".f1" (.var 0) .recNil)))
            (.var 1))) := by
      rw [← e0]
      exact Step.betaFix .loc
    refine .step hb (.step (.let_ (.letV .lit)) (.step (.let_ .newRecord) (.step (.letV .loc) ?_)))
    rw [e1, hμ1]
    exact .refl
  have hsegB : Steps μ1
      (.argCons ".f0" (.proj (.loc a0) ".f0") (.argCons ".f1" (.loc μ.length) .recNil))
      (((μ1 ++ [Obj.record [] []]) ++ [Obj.record [".f1"] [some (.loc μ.length)]]) ++
        [Obj.record [".f0", ".f1"] [some sv, some (.loc μ.length)]])
      (.loc ((μ1 ++ [Obj.record [] []]) ++ [Obj.record [".f1"] [some (.loc μ.length)]]).length) :=
    .step (.argConsL (.projRead .loc ha1 i0 rfl))
      (.step (.argConsR hsv (.argConsR .loc .mkRecNil))
        (.step (.argConsR hsv (.mkArgCons .loc .loc (nth?_append_length _ _)))
          (.step (.mkArgCons hsv .loc (nth?_append_length _ _)) .refl)))
  obtain ⟨μ4, hμ4⟩ : ∃ μ4, μ4 = ((μ1 ++ [Obj.record [] []]) ++
      [Obj.record [".f1"] [some (.loc μ.length)]]) ++
      [Obj.record [".f0", ".f1"] [some sv, some (.loc μ.length)]] := ⟨_, rfl⟩
  obtain ⟨a, haDef⟩ : ∃ a, a = ((μ1 ++ [Obj.record [] []]) ++
      [Obj.record [".f1"] [some (.loc μ.length)]]).length := ⟨_, rfl⟩
  have ha4 : nth? μ4 a = some (.record [".f0", ".f1"] [some sv, some (.loc μ.length)]) := by
    rw [hμ4, haDef]; exact nth?_append_length _ _
  rw [← hμ4, ← haDef] at hsegB
  have hext : Ext μ μ4 :=
    ⟨[Obj.record ls (List.replicate ls.length none), Obj.record [] [],
      Obj.record [".f1"] [some (.loc μ.length)],
      Obj.record [".f0", ".f1"] [some sv, some (.loc μ.length)]], by rw [hμ4, hμ1]; simp⟩
  have hal : μ.length < a := by rw [haDef, hμ1]; simp
  have hseg := hsegA.trans (EC.steps hsegB)
  obtain ⟨S4, hok4, ht4⟩ := hseg.preserves hok ht
  have h4 := hseg.past_stuck h' hstuck
  have hfr := Framed.mark (Framed.none μ) hok hext.length_le (fun l hl _ => hext.nth_eq hl)
  obtain ⟨B4, ht4i⟩ := (EvalCtx.let_ (.loc μ.length)).typed ht4
  have hext1 : Ext μ1 μ4 :=
    ⟨[Obj.record [] [], Obj.record [".f1"] [some (.loc μ.length)],
      Obj.record [".f0", ".f1"] [some sv, some (.loc μ.length)]], by rw [hμ4]; simp⟩
  have hr4 := hext1.nth hr1
  have hsvN : sv.Clean (fun l => μ.length ≤ l) := hok.cell_closed ha0 List.mem_cons_self
  have ha4lt := nth?_lt _ _ _ ha4
  have IH := intoFn_stops (tup := tup) (r := μ.length) (ls := ls) ms 0 _ μ4 a S4 B4 sv (.loc μ.length)
    (List.replicate ls.length none) hall ha4 hsv
    (Term.Clean.or sv (Term.clean_none sv) (Term.Clean.mono (fun _ h => h.1) sv hsvN))
    (fun _ => .loc) .loc hr4 (fun e => by omega) (FilledTo.new _) (by simp [hlen]) hheads hfr
    (.inr ⟨Nat.le_refl _, by omega⟩) (.inr ⟨Nat.le_of_lt hal, ha4lt⟩) hok4 ht4i
  -- the chain runs, and then the record is what is handed back
  rcases ctx_call (C := fun t => Term.let_ t (.loc μ.length)) (EvalCtx.let_ (.loc μ.length)) hok4
      ht4 h4 hstuck with ⟨q0, ts, hs5, hq0, hqu⟩ | ⟨μ5, w5, hw5, hs5, hrest5⟩
  · have hf := (IH μ' ts hs5 hq0.stuck).1 q0 hq0
    exact ⟨fun q hq => by rw [← hqu.kind_unique hq]; exact hf, fun hv => (hv.no_fault hqu).elim⟩
  · obtain ⟨rfl, cs5, hr5, hwr5⟩ := (IH μ5 w5 hs5 hw5.stuck).2 hw5
    have h6 := (Steps.step (.letV .lit) .refl :
      Steps μ5 (.let_ (.lit .unit) (.loc μ.length)) μ5 (.loc μ.length)).past_stuck hrest5 hstuck
    cases h6 with
    | refl =>
      exact ⟨fun _ hq => (Value.loc.no_fault hq).elim, fun _ => ⟨rfl, ls, cs5, hr5, hwr5⟩⟩
    | step hs _ => exact (Value.loc.no_step hs).elim

/--
So the only way a run of it is ever about to fail is in the code for a
member's value, which could not reach the record: nothing reads a member of
the record that was not written.
-/
theorem newInto_fails_only_in_the_members {tup : Bool} {ls : List String} {ms : Members} {μ : Store}
    {S : Ctx} {A : Ty} {a0 : Nat} {sv : Term} (hall : AllAround ms) (hheads : Heads ls 0 ms)
    (hlen : ls.length = ms.length) (ha0 : nth? μ a0 = some (.record [".f0"] [some sv]))
    (hsv : Value sv) (hok : StoreOk S μ) (ht : HasType S [] (.app (newInto tup ls ms) (.loc a0)) A)
    {μ' : Store} {e' : Term} {q : FaultKind}
    (h' : Steps μ (.app (newInto tup ls ms) (.loc a0)) μ' e') (hq : Fault q μ' e') :
    ForeignFault μ.length q :=
  (newInto_stops hall hheads hlen ha0 hsv hok ht h' hq.stuck).1 q hq

/-!
`flip` (`flip.hob`) makes a record of arrays from an array of records. Its
chain writes each member of the result from the member of that name in the
records: `recordHeadValue(y) <- map(\x.x.l, xs)`.
-/

/-- The member `l` of a record, as the function `map` is handed. -/
def memberFn (l : String) : Term :=
  .lam (.let_ (.proj (.var 0) ".f0") (.proj (.var 0) l))

instance (l : String) : Code (memberFn l) :=
  ⟨fun _ => rfl, fun _ => rfl, by simp [memberFn, Term.Clean], .lam⟩

instance : Code mapFn := ⟨fun _ => rfl, fun _ => rfl, by simp [mapFn, amapFn, Term.Clean], .fixfn⟩

/-- The members `flip`'s chain writes: each the array of that member of the records. -/
def flipMembers (ls : List String) : Members :=
  ls.map (fun l => (l, fun t => .app mapFn (.argCons ".f0" (memberFn l) (.argCons ".f1" t .recNil))))

theorem flipMembers_around (ls : List String) : AllAround (flipMembers ls) := by
  intro p hp
  obtain ⟨l, _, rfl⟩ := List.mem_map.mp hp
  exact Around.callWith mapFn (memberFn l)

end HobbesCore
