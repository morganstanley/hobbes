/-
A new record that has a record for a member, filled in place.

`convert`, and `readFrom` on a connection, make a record with `newPrim` and
hand it to a chain of functions (`FillTail.lean`). Where a member is itself a
record, the chain does not make that record and store it. The member is part
of the record that was made, and the chain hands a reference to it to another
chain, which writes its members where they are:

    convertInto s r = do { convertInto(fieldValue(s), recordHeadValue(r));
                           convertInto(s, recordTail(r)); }

So the chain reads a member of the new record before anything was written to
it. What it reads is a reference to the record inside, and no member of that
record is read before the chain for it has written it.

What is shown is the same as for a chain that writes every member. A run that
has stopped is done, with every member of the record written and every member
of each record inside it, or is about to fail in the code for a member's
value, which could not reach any of them.

It is shown of a chain whatever fills the records inside, given what the
function that fills each of them does (`Fills`). A chain is such a function
(`intoN_fills`), so the records can be inside each other to any depth.
-/
import HobbesCore.FillTail

namespace HobbesCore

/-- A run that has a type does not make the store shorter. -/
theorem Steps.length_le {μ μ' : Store} {e e' : Term} (hs : Steps μ e μ' e') :
    ∀ {S : Ctx} {A : Ty}, StoreOk S μ → HasType S [] e A → μ.length ≤ μ'.length := by
  induction hs with
  | refl => intros; exact Nat.le_refl _
  | step h _ ih =>
    intro S A hok ht
    obtain ⟨X, hok', ht'⟩ := preservation h hok ht
    have h3 := ih hok' ht'
    have h1 := hok.1
    have h2 := hok'.1
    rw [List.length_append] at h2
    omega

/-! ## What a function that fills a record in place does -/

/--
What is known of a record that is to be filled in place, and of the same
record once it is: of the record at an address, and of the addresses of it and
of the records inside it.
-/
structure Fill where
  Pre : Store → Nat → (Nat → Prop) → Prop
  Post : Store → Nat → (Nat → Prop) → Prop

/-- Both are of the objects at those addresses and of nothing else. -/
def Fill.Local (P : Fill) : Prop :=
  ∀ (μ μ' : Store) (b : Nat) (F : Nat → Prop), (∀ x, F x → nth? μ' x = nth? μ x) →
    (P.Pre μ b F → P.Pre μ' b F) ∧ (P.Post μ b F → P.Post μ' b F)

/--
Where a run that wrote only to the addresses `F` has got to: every other
marked object is as it was, and the marked addresses are still marked, with
nothing marked that was in the store before but new objects.
-/
def FrameAfter (T F : Nat → Prop) (μ μ' : Store) : Prop :=
  (∀ x, T x → ¬ F x → nth? μ' x = nth? μ x) ∧
  ∃ T' : Nat → Prop, Framed T' μ' ∧ (∀ x, T x → T' x) ∧ (∀ x, T' x → T x ∨ μ.length ≤ x)

/--
`g`, called with a source and the record `b`, fills `b`. Every run of the call
that has stopped is about to fail in code that could not reach a marked
address, or is done: `b` is filled, and nothing else that is marked was
written to.
-/
def Fills (g : Term) (P : Fill) : Prop :=
  ∀ (T F : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty) (sv : Term) (b : Nat),
    nth? μ a = some (.record [".f0", ".f1"] [some sv, some (.loc b)]) →
    Value sv → sv.Clean T → P.Pre μ b F → (∀ x, F x → T x) → ¬ F a →
    Framed T μ → T a → StoreOk S μ → HasType S [] (.app g (.loc a)) A →
    ∀ (μ' : Store) (e' : Term), Steps μ (.app g (.loc a)) μ' e' → Stuck μ' e' →
      (∀ q, Fault q μ' e' → ∀ x, T x → ForeignFault x q) ∧
      (Value e' → e' = .lit .unit ∧ P.Post μ' b F ∧ FrameAfter T F μ μ')

/--
`I`, called with a new record that has the members `ils` and nothing written
to it, makes it ready to be filled in place: every run of the call that has
stopped is done, and wrote to nothing that was in the store but the record.
-/
def Inits (I : Term) (ils : List String) (P : Fill) : Prop :=
  ∀ (μ : Store) (S : Ctx) (A : Ty) (b : Nat),
    nth? μ b = some (.record ils (List.replicate ils.length none)) →
    StoreOk S μ → HasType S [] (.app I (.loc b)) A →
    ∀ (μ' : Store) (e' : Term), Steps μ (.app I (.loc b)) μ' e' → Stuck μ' e' →
      e' = .lit .unit ∧ μ.length ≤ μ'.length ∧
      (∀ x, x < μ.length → x ≠ b → nth? μ' x = nth? μ x) ∧
      P.Pre μ' b (fun x => x = b ∨ (μ.length ≤ x ∧ x < μ'.length))

/-- A function with no variable and no address of its own. -/
structure Fn (g : Term) : Prop where
  value : Value g
  subst : ∀ σ : Nat → Term, g.subst σ = g
  clean : ∀ T : Nat → Prop, g.Clean T

/-! ## The chain -/

/--
A member the chain fills: one it writes a value to, with the code for the
value around the source, or one that is a record, with the function that
fills it in place and the code for that function's source, and with its
members' names and the function that makes a new one ready.
-/
inductive Member
  | val (l : String) (E : Term → Term)
  | inl (l : String) (E : Term → Term) (g : Term) (ils : List String) (I : Term) (P : Fill)

def Member.label : Member → String
  | .val l _ => l
  | .inl l _ _ _ _ _ => l

def Member.Ok : Member → Prop
  | .val _ E => Around E
  | .inl _ E g ils I P => Around E ∧ Fn g ∧ Fills g P ∧ P.Local ∧ Fn I ∧ Inits I ils P

def AllOk (ms : List Member) : Prop := ∀ m, m ∈ ms → m.Ok

/-- The members by name, for the arguments handed on (`tailArgs`). -/
def shape (ms : List Member) : Members := ms.map (fun m => (m.label, fun t => t))

/--
The chain. For a member that is a record:
`\(s, r). do { g(E(s), recordHeadValue(r)); into(s, recordTail(r)); }`.
-/
def intoN (tup : Src) : List Member → Term
  | [] => .fixfn (.lit .unit)
  | .val l E :: rest =>
    .fixfn (.let_ (.rset (.proj (.var 0) ".f1") l (E (.proj (.var 0) ".f0")))
      (.let_ (.app (intoN tup rest) (tailArgs tup (shape rest) (.var 1))) (.lit .unit)))
  | .inl l E g _ _ _ :: rest =>
    .fixfn (.let_ (.app g (.argCons ".f0" (E (.proj (.var 0) ".f0"))
        (.argCons ".f1" (.proj (.proj (.var 0) ".f1") l) .recNil)))
      (.let_ (.app (intoN tup rest) (tailArgs tup (shape rest) (.var 1))) (.lit .unit)))

theorem tailArgs_clean (tup : Src) (rest : Members) (a : Term) (T : Nat → Prop)
    (h : a.Clean T) : (tailArgs tup rest a).Clean T := by
  cases tup <;> cases rest <;> simp [tailArgs, srcArg, tailArg, Term.Clean, h]

theorem intoN_fn (tup : Src) : ∀ (ms : List Member), AllOk ms → Fn (intoN tup ms)
  | [], _ => ⟨.fixfn, fun _ => rfl, fun _ => trivial⟩
  | .val l E :: rest, h => by
    have hE : Around E := h (.val l E) List.mem_cons_self
    have hr := intoN_fn tup rest (fun p hp => h p (List.mem_cons_of_mem _ hp))
    refine ⟨.fixfn, fun σ => ?_, fun T => ?_⟩
    · show Term.fixfn (.let_
        (.rset (.proj (.var 0) ".f1") l ((E (.proj (.var 0) ".f0")).subst (upTm (upTm σ))))
        (.let_ (.app ((intoN tup rest).subst (upTm (upTm (upTm σ))))
          ((tailArgs tup (shape rest) (.var 1)).subst (upTm (upTm (upTm σ))))) (.lit .unit))) = _
      rw [hE.subst, hr.subst, tailArgs_subst]
      rfl
    · exact ⟨⟨trivial, hE.clean T _ trivial⟩, ⟨hr.clean T, tailArgs_clean _ _ _ _ trivial⟩, trivial⟩
  | .inl l E g ils I P :: rest, h => by
    obtain ⟨hE, hg, _, _⟩ : (Member.inl l E g ils I P).Ok := h _ List.mem_cons_self
    have hr := intoN_fn tup rest (fun p hp => h p (List.mem_cons_of_mem _ hp))
    refine ⟨.fixfn, fun σ => ?_, fun T => ?_⟩
    · show Term.fixfn (.let_ (.app (g.subst (upTm (upTm σ)))
          (.argCons ".f0" ((E (.proj (.var 0) ".f0")).subst (upTm (upTm σ)))
            (.argCons ".f1" (.proj (.proj (.var 0) ".f1") l) .recNil)))
        (.let_ (.app ((intoN tup rest).subst (upTm (upTm (upTm σ))))
          ((tailArgs tup (shape rest) (.var 1)).subst (upTm (upTm (upTm σ))))) (.lit .unit))) = _
      rw [hE.subst, hg.subst, hr.subst, tailArgs_subst]
      rfl
    · exact ⟨⟨hg.clean T, hE.clean T _ trivial, trivial, trivial⟩,
        ⟨hr.clean T, tailArgs_clean _ _ _ _ trivial⟩, trivial⟩

/-! ## What the chain is handed, and what it leaves -/

/--
The members of a record from `k` on, where the chain has not got to them:
nothing has been written to a member the chain writes a value to, and a
member that is a record is a reference to a record that is ready to be filled
in place. The records inside have addresses in `F`, and no two share one.
-/
def Unfilled (μ : Store) (cs : Cells) : (Nat → Prop) → Nat → List Member → Prop
  | _, _, [] => True
  | F, k, .val _ _ :: rest => nth? cs k = some none ∧ Unfilled μ cs F (k + 1) rest
  | F, k, .inl _ _ _ _ _ P :: rest => ∃ (b : Nat) (Fi : Nat → Prop),
      nth? cs k = some (some (.loc b)) ∧ P.Pre μ b Fi ∧ (∀ x, Fi x → F x) ∧
      Unfilled μ cs (fun x => F x ∧ ¬ Fi x) (k + 1) rest

/--
The members of a record from `k` on, where the chain is done with them: each
is written, and a member that is a record is a reference to a record that has
been filled.
-/
def Filled (μ : Store) (cs : Cells) (F : Nat → Prop) : Nat → List Member → Prop
  | _, [] => True
  | k, .val _ _ :: rest => (∃ v, nth? cs k = some (some v)) ∧ Filled μ cs F (k + 1) rest
  | k, .inl _ _ _ _ _ P :: rest => (∃ (b : Nat) (Fi : Nat → Prop),
      nth? cs k = some (some (.loc b)) ∧ P.Post μ b Fi ∧ (∀ x, Fi x → F x)) ∧
      Filled μ cs F (k + 1) rest

theorem Unfilled.frame {μ μ' : Store} {cs cs' : Cells} :
    ∀ (ms : List Member) (F : Nat → Prop) (k : Nat), AllOk ms →
      (∀ x, F x → nth? μ' x = nth? μ x) → (∀ m, k ≤ m → nth? cs' m = nth? cs m) →
      Unfilled μ cs F k ms → Unfilled μ' cs' F k ms
  | [], _, _, _, _, _, _ => trivial
  | .val l E :: rest, F, k, hok, hF, hcs, h => by
    refine ⟨by rw [hcs k (Nat.le_refl _)]; exact h.1, ?_⟩
    exact Unfilled.frame rest F (k + 1) (fun p hp => hok p (List.mem_cons_of_mem _ hp)) hF
      (fun m hm => hcs m (by omega)) h.2
  | .inl l E g ils I P :: rest, F, k, hok, hF, hcs, h => by
    obtain ⟨b, Fi, hc, hpre, hsub, hrest⟩ := h
    obtain ⟨_, _, _, hloc, _, _⟩ : (Member.inl l E g ils I P).Ok := hok _ List.mem_cons_self
    refine ⟨b, Fi, by rw [hcs k (Nat.le_refl _)]; exact hc,
      (hloc μ μ' b Fi (fun x hx => hF x (hsub x hx))).1 hpre, hsub, ?_⟩
    exact Unfilled.frame rest _ (k + 1) (fun p hp => hok p (List.mem_cons_of_mem _ hp))
      (fun x hx => hF x hx.1) (fun m hm => hcs m (by omega)) hrest

theorem Filled.frame {μ μ' : Store} {cs cs' : Cells} {F : Nat → Prop} :
    ∀ (ms : List Member) (k : Nat), AllOk ms →
      (∀ x, F x → nth? μ' x = nth? μ x) → (∀ m, k ≤ m → nth? cs' m = nth? cs m) →
      Filled μ cs F k ms → Filled μ' cs' F k ms
  | [], _, _, _, _, _ => trivial
  | .val l E :: rest, k, hok, hF, hcs, h => by
    refine ⟨by rw [hcs k (Nat.le_refl _)]; exact h.1, ?_⟩
    exact Filled.frame rest (k + 1) (fun p hp => hok p (List.mem_cons_of_mem _ hp)) hF
      (fun m hm => hcs m (by omega)) h.2
  | .inl l E g ils I P :: rest, k, hok, hF, hcs, h => by
    obtain ⟨⟨b, Fi, hc, hpost, hsub⟩, hrest⟩ := h
    obtain ⟨_, _, _, hloc, _, _⟩ : (Member.inl l E g ils I P).Ok := hok _ List.mem_cons_self
    refine ⟨⟨b, Fi, by rw [hcs k (Nat.le_refl _)]; exact hc,
      (hloc μ μ' b Fi (fun x hx => hF x (hsub x hx))).2 hpost, hsub⟩, ?_⟩
    exact Filled.frame rest (k + 1) (fun p hp => hok p (List.mem_cons_of_mem _ hp)) hF
      (fun m hm => hcs m (by omega)) hrest

theorem Filled.mono {μ : Store} {cs : Cells} {F F' : Nat → Prop} (hFF : ∀ x, F x → F' x) :
    ∀ (ms : List Member) (k : Nat), Filled μ cs F k ms → Filled μ cs F' k ms
  | [], _, _ => trivial
  | .val _ _ :: rest, k, h => ⟨h.1, Filled.mono hFF rest (k + 1) h.2⟩
  | .inl _ _ _ _ _ _ :: rest, k, h => by
    obtain ⟨⟨b, Fi, hc, hpost, hsub⟩, hrest⟩ := h
    exact ⟨⟨b, Fi, hc, hpost, fun x hx => hFF x (hsub x hx)⟩, Filled.mono hFF rest (k + 1) hrest⟩

/-- Every member the chain is done with is written. -/
theorem Filled.written {μ : Store} {cs : Cells} {F : Nat → Prop} :
    ∀ (ms : List Member) (k : Nat), Filled μ cs F k ms →
      ∀ m, k ≤ m → m < k + ms.length → ∃ v, nth? cs m = some (some v)
  | [], k, _, m, h1, h2 => by simp at h2; omega
  | .val _ _ :: rest, k, h, m, h1, h2 => by
    by_cases e : m = k
    · subst e; exact h.1
    · exact Filled.written rest (k + 1) h.2 m (by omega) (by simp at h2; omega)
  | .inl _ _ _ _ _ _ :: rest, k, h, m, h1, h2 => by
    by_cases e : m = k
    · subst e
      obtain ⟨⟨b, _, hc, _⟩, _⟩ := h
      exact ⟨_, hc⟩
    · exact Filled.written rest (k + 1) h.2 m (by omega) (by simp at h2; omega)

/-- Each member the chain fills is the first of the record it is handed. -/
def HeadsN (ls : List String) : Nat → List Member → Prop
  | _, [] => True
  | k, m :: rest => idx? (viewLabels ls k) m.label = some 0 ∧ HeadsN ls (k + 1) rest

theorem shape_ne {ms : List Member} (h : ms ≠ []) : shape ms ≠ [] := by
  cases ms with
  | nil => exact (h rfl).elim
  | cons m rest => simp [shape]

/--
What a chain that fills the record `r` from its member `k` on has done where
it is done: the members before `k` are as they were, the rest are filled, and
it wrote to nothing marked but `r` and the records inside it.
-/
def ChainDone (T F : Nat → Prop) (r k : Nat) (ls : List String) (cs : Cells) (ms : List Member)
    (μ μ' : Store) : Prop :=
  (∃ cs', nth? μ' r = some (.record ls cs') ∧ cs'.length = cs.length ∧
    (∀ m, m < k → nth? cs' m = nth? cs m) ∧ Filled μ' cs' F k ms) ∧
  FrameAfter T (fun x => x = r ∨ F x) μ μ'

set_option maxHeartbeats 4000000 in
/--
The chain, called with a source and the record `r` from its member `k` on,
where nothing has been written to the members from `k` on that it writes a
value to, and those that are records are ready to be filled in place. Every
run of it that has stopped is done, with each of those members filled, or is
about to fail in the code for a member's value.
-/
theorem intoN_stops {tup : Src} {r : Nat} {ls : List String} :
    ∀ (ms : List Member) (k : Nat) (T F : Nat → Prop) (μ : Store) (a : Nat) (S : Ctx) (A : Ty)
      (sv zv : Term) (cs : Cells),
      AllOk ms →
      nth? μ a = some (.record [".f0", ".f1"] [some sv, some zv]) →
      Value sv → sv.Clean T → (ms ≠ [] → RecRef zv r k) → Value zv →
      nth? μ r = some (.record ls cs) → a ≠ r →
      cs.length = k + ms.length → HeadsN ls k ms →
      Unfilled μ cs F k ms → (∀ x, F x → T x) → ¬ F r → ¬ F a →
      Framed T μ → T r → T a →
      StoreOk S μ → HasType S [] (.app (intoN tup ms) (.loc a)) A →
      ∀ (μ' : Store) (e' : Term), Steps μ (.app (intoN tup ms) (.loc a)) μ' e' → Stuck μ' e' →
        (∀ q, Fault q μ' e' → ∀ x, T x → ForeignFault x q) ∧
        (Value e' → e' = .lit .unit ∧ ChainDone T F r k ls cs ms μ μ')
  | [], k, T, F, μ, a, S, A, sv, zv, cs, _, _, _, _, _, _, hr, _, _, _, _, _, _, _, hfr, _, _, _, _ => by
    intro μ' e' h' hstuck
    have hseg : Steps μ (.app (intoN tup []) (.loc a)) μ (.lit .unit) := .step (.betaFix .loc) .refl
    have h2 := hseg.past_stuck h' hstuck
    cases h2 with
    | refl =>
      exact ⟨fun _ hq => (Value.lit.no_fault hq).elim, fun _ => ⟨rfl,
        ⟨cs, hr, rfl, fun _ _ => rfl, trivial⟩, fun _ _ _ => rfl, T, hfr, fun _ h => h,
        fun _ h => .inl h⟩⟩
    | step hs _ => exact (Value.lit.no_step hs).elim
  | .val l E :: rest, k, T, F, μ, a, S, A, sv, zv, cs, hall, ha, hsv, hsvT, hzr, hzv, hr, har,
      hlen, hheads, hunf, hFT, hFr, hFa, hfr, hTr, hTa, hok, ht => by
    intro μ' e' h' hstuck
    have hE : Around E := hall (.val l E) List.mem_cons_self
    have hrest : AllOk rest := fun p hp => hall p (List.mem_cons_of_mem _ hp)
    have hrfn := intoN_fn tup rest hrest
    have hrr : RecRef zv r k := hzr (by simp)
    obtain ⟨hk, hheads'⟩ := hheads
    obtain ⟨hnone0, hunf'⟩ := hunf
    have i0 : idx? [".f0", ".f1"] ".f0" = some 0 := by simp [idx?]
    have i1 : idx? [".f0", ".f1"] ".f1" = some 1 := by simp [idx?]
    -- the function is called, and reads the record and the source from its arguments
    obtain ⟨R, hRdef⟩ : ∃ R, R =
        Term.let_ (.app (intoN tup rest) (tailArgs tup (shape rest) (.loc a))) (.lit .unit) :=
      ⟨_, rfl⟩
    have EC : EvalCtx (fun t => Term.let_ (.rset zv l t) R) :=
      (EvalCtx.let_ R).comp (EvalCtx.rsetV l hzv)
    have hcall : Step μ (.app (intoN tup (.val l E :: rest)) (.loc a)) μ
        (.let_ (.rset (.proj (.loc a) ".f1") l (E (.proj (.loc a) ".f0"))) R) := by
      have e : (Term.let_ (.rset (.proj (.var 0) ".f1") l (E (.proj (.var 0) ".f0")))
          (.let_ (.app (intoN tup rest) (tailArgs tup (shape rest) (.var 1))) (.lit .unit))).subst
            (instTm2 (.loc a) (intoN tup (.val l E :: rest))) =
          .let_ (.rset (.proj (.loc a) ".f1") l (E (.proj (.loc a) ".f0"))) R := by
        show Term.let_ (.rset (.proj (.loc a) ".f1") l ((E (.proj (.var 0) ".f0")).subst _))
          (.let_ (.app ((intoN tup rest).subst _) ((tailArgs tup (shape rest) (.var 1)).subst _))
            (.lit .unit)) = _
        rw [hE.subst, hrfn.subst, tailArgs_subst, hRdef]
        rfl
      rw [← e]
      exact Step.betaFix .loc
    have hseg : Steps μ (.app (intoN tup (.val l E :: rest)) (.loc a)) μ
        (.let_ (.rset zv l (E sv)) R) :=
      .step hcall (.step (.let_ (.rsetE (.projRead .loc ha i1 rfl)))
        (.step (EC.step (hE.ctx.step (.projRead .loc ha i0 rfl))) .refl))
    obtain ⟨S2, hok2, ht2⟩ := hseg.preserves hok ht
    have h2 := hseg.past_stuck h' hstuck
    -- the code for the member's value runs, and cannot reach the record or the arguments
    rcases foreign_call EC hfr (t0 := E sv) (hE.clean T sv hsvT) hok2 ht2 h2 hstuck with
      ⟨q0, hq0, hff⟩ | ⟨μv, w, Sv, hw, hsw, hrest', _, hfrv, heq, hokv, htv⟩
    · exact ⟨fun q hq => by rw [← hq0.kind_unique hq]; exact hff,
        fun hv => (hv.no_fault hq0).elim⟩
    obtain ⟨Bw, htE⟩ := EC.typed ht2
    have hlenv : μ.length ≤ μv.length := hsw.length_le hok2 htE
    have hrv : nth? μv r = some (.record ls cs) := by rw [heq r hTr]; exact hr
    have hav : nth? μv a = some (.record [".f0", ".f1"] [some sv, some zv]) := by
      rw [heq a hTa]; exact ha
    have hklt : k < cs.length := by rw [hlen]; simp
    have hnone : nth? cs (0 + k) = some none := by rw [Nat.zero_add]; exact hnone0
    obtain ⟨B, hwB⟩ := EC.typed htv
    obtain ⟨μ1, w', hcopy, hext⟩ := copy_blank hokv hw hwB
    have hR : R.subst0 (.lit .unit) = R := by
      rw [hRdef]
      show Term.let_ (.app ((intoN tup rest).subst _)
        ((tailArgs tup (shape rest) (.loc a)).subst _)) (.lit .unit) = _
      rw [hrfn.subst, tailArgs_subst]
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
    have hsame3 : ∀ x, T x → x ≠ r → nth? (setCell μ1 r k (some w')) x = nth? μ x := by
      intro x hx hxr
      rw [nth?_setCell_ne hxr, hext.nth_eq (hfrv.bound x hx), heq x hx]
    generalize setCell μ1 r k (some w') = μ3 at hseg3 hfr3 hr3 ha3 hlen3 hsame3
    obtain ⟨S3, hok3, ht3⟩ := hseg3.preserves hokv htv
    have h3 := hseg3.past_stuck hrest' hstuck
    -- the arguments for the rest of the chain are made
    obtain ⟨μ4, a', sv', zv', hargs, hext4, ha4, hlen4, hsv', hsc, hzv', hzne⟩ :=
      tailArgs_steps tup (shape rest) ha3 hsv hzv
    have hlen34 := hext4.length_le
    have EC4 : EvalCtx (fun t => Term.let_ (.app (intoN tup rest) t) (.lit .unit)) :=
      (EvalCtx.let_ _).comp (EvalCtx.appR hrfn.value)
    have hseg4 : Steps μ3 R μ4 (.let_ (.app (intoN tup rest) (.loc a')) (.lit .unit)) := by
      rw [hRdef]; exact EC4.steps hargs
    obtain ⟨S4, hok4, ht4⟩ := hseg4.preserves hok3 ht3
    have h4 := hseg4.past_stuck h3 hstuck
    have hfr4 := Framed.mark hfr3 hok3 hext4.length_le (fun l hl _ => hext4.nth_eq hl)
    obtain ⟨B4, ht4i⟩ := (EvalCtx.let_ (.lit .unit)).typed ht4
    have hrlt : r < μ3.length := nth?_lt _ _ _ hr3
    have hlt3 : ∀ x, T x → x < μ3.length := fun x hx =>
      Nat.lt_of_lt_of_le (hfrv.bound x hx) hlen3
    have hunf4 : Unfilled μ4 (setNth cs k (some w')) F (k + 1) rest :=
      Unfilled.frame rest F (k + 1) hrest
        (fun x hx => by
          rw [hext4.nth_eq (hlt3 x (hFT x hx)), hsame3 x (hFT x hx) (fun e => hFr (e ▸ hx))])
        (fun m hm => nth?_setNth_ne cs k m _ (by omega)) hunf'
    have IH := intoN_stops (tup := tup) rest (k + 1) _ F μ4 a' S4 B4 sv' zv'
      (setNth cs k (some w')) hrest ha4 hsv'
      (hsc _ (Term.Clean.or sv (Term.Clean.or sv hsvT (Term.Clean.mono (fun _ h => h.1) sv hsvN))
        (Term.Clean.mono (fun _ h => Nat.le_trans hlen3 h.1) sv hsvN)))
      (fun h => by rw [hzne (shape_ne h)]; exact .tail hrr) hzv' (hext4.nth hr3)
      (fun e => by rw [e] at hlen4; exact Nat.lt_irrefl _ (Nat.lt_of_lt_of_le hrlt hlen4))
      (by rw [length_setNth, hlen]; simp; omega) hheads' hunf4
      (fun x hx => .inl (.inl (hFT x hx))) hFr
      (fun h => by have := hlt3 a' (hFT a' h); omega)
      hfr4 (.inl (.inl hTr)) (.inr ⟨hlen4, nth?_lt _ _ _ ha4⟩) hok4 ht4i
    rcases ctx_call (C := fun t => Term.let_ t (.lit .unit)) (EvalCtx.let_ (.lit .unit)) hok4 ht4 h4
        hstuck with ⟨q0, ts, hs5, hq0, hqu⟩ | ⟨μ5, w5, hw5, hs5, hrest5⟩
    · have hf := (IH μ' ts hs5 hq0.stuck).1 q0 hq0
      exact ⟨fun q hq x hx => by rw [← hqu.kind_unique hq]; exact hf x (.inl (.inl hx)),
        fun hv => (hv.no_fault hqu).elim⟩
    · obtain ⟨rfl, ⟨cs5, hr5, hl5, hpre5, hfill5⟩, hsame5, T5, hfr5, hsub5, hnew5⟩ :=
        (IH μ5 w5 hs5 hw5.stuck).2 hw5
      have h6 := (Steps.step (.letV .lit) .refl :
        Steps μ5 (.let_ (.lit .unit) (.lit .unit)) μ5 (.lit .unit)).past_stuck hrest5 hstuck
      cases h6 with
      | refl =>
        refine ⟨fun _ hq => (Value.lit.no_fault hq).elim, fun _ => ⟨rfl,
          ⟨cs5, hr5, by rw [hl5, length_setNth],
            fun m hm => by rw [hpre5 m (by omega)]; exact nth?_setNth_ne cs k m _ (by omega),
            ⟨w', by rw [hpre5 k (by omega)]; exact nth?_setNth_eq cs k _ hklt⟩, hfill5⟩,
          ?_, T5, hfr5, fun x hx => hsub5 x (.inl (.inl hx)), ?_⟩⟩
        · intro x hx hnx
          rw [hsame5 x (.inl (.inl hx)) hnx, hext4.nth_eq (hlt3 x hx),
            hsame3 x hx (fun e => hnx (.inl e))]
        · intro x hx
          rcases hnew5 x hx with ((h | h) | h) | h
          · exact .inl h
          · exact .inr (by omega)
          · exact .inr (by omega)
          · exact .inr (by omega)
      | step hs _ => exact (Value.lit.no_step hs).elim
  | .inl l E g ils I P :: rest, k, T, F, μ, a, S, A, sv, zv, cs, hall, ha, hsv, hsvT, hzr, hzv, hr, har,
      hlen, hheads, hunf, hFT, hFr, hFa, hfr, hTr, hTa, hok, ht => by
    intro μ' e' h' hstuck
    obtain ⟨hE, hg, hfills, hloc, _, _⟩ : (Member.inl l E g ils I P).Ok := hall _ List.mem_cons_self
    have hrest : AllOk rest := fun p hp => hall p (List.mem_cons_of_mem _ hp)
    have hrfn := intoN_fn tup rest hrest
    have hrr : RecRef zv r k := hzr (by simp)
    obtain ⟨hk, hheads'⟩ := hheads
    obtain ⟨b, Fi, hcell, hpre, hFiF, hunf'⟩ := hunf
    have i0 : idx? [".f0", ".f1"] ".f0" = some 0 := by simp [idx?]
    have i1 : idx? [".f0", ".f1"] ".f1" = some 1 := by simp [idx?]
    -- the function is called, and reads the source from its arguments
    obtain ⟨R, hRdef⟩ : ∃ R, R =
        Term.let_ (.app (intoN tup rest) (tailArgs tup (shape rest) (.loc a))) (.lit .unit) :=
      ⟨_, rfl⟩
    obtain ⟨X2, hX2⟩ : ∃ X2, X2 =
        Term.argCons ".f1" (.proj (.proj (.loc a) ".f1") l) .recNil := ⟨_, rfl⟩
    have EC : EvalCtx (fun t => Term.let_ (.app g (.argCons ".f0" t X2)) R) :=
      (EvalCtx.let_ R).comp ((EvalCtx.appR hg.value).comp (EvalCtx.argConsL ".f0" X2))
    have hcall : Step μ (.app (intoN tup (.inl l E g ils I P :: rest)) (.loc a)) μ
        (.let_ (.app g (.argCons ".f0" (E (.proj (.loc a) ".f0")) X2)) R) := by
      have e : (Term.let_ (.app g (.argCons ".f0" (E (.proj (.var 0) ".f0"))
            (.argCons ".f1" (.proj (.proj (.var 0) ".f1") l) .recNil)))
          (.let_ (.app (intoN tup rest) (tailArgs tup (shape rest) (.var 1))) (.lit .unit))).subst
            (instTm2 (.loc a) (intoN tup (.inl l E g ils I P :: rest))) =
          .let_ (.app g (.argCons ".f0" (E (.proj (.loc a) ".f0")) X2)) R := by
        show Term.let_ (.app (g.subst _) (.argCons ".f0" ((E (.proj (.var 0) ".f0")).subst _)
            (.argCons ".f1" (.proj (.proj (.loc a) ".f1") l) .recNil)))
          (.let_ (.app ((intoN tup rest).subst _) ((tailArgs tup (shape rest) (.var 1)).subst _))
            (.lit .unit)) = _
        rw [hE.subst, hg.subst, hrfn.subst, tailArgs_subst, hRdef, hX2]
        rfl
      rw [← e]
      exact Step.betaFix .loc
    have hseg : Steps μ (.app (intoN tup (.inl l E g ils I P :: rest)) (.loc a)) μ
        (.let_ (.app g (.argCons ".f0" (E sv) X2)) R) :=
      .step hcall (.step (EC.step (hE.ctx.step (.projRead .loc ha i0 rfl))) .refl)
    obtain ⟨S2, hok2, ht2⟩ := hseg.preserves hok ht
    have h2 := hseg.past_stuck h' hstuck
    -- the code for the source of the record inside runs, and cannot reach anything marked
    rcases foreign_call EC hfr (t0 := E sv) (hE.clean T sv hsvT) hok2 ht2 h2 hstuck with
      ⟨q0, hq0, hff⟩ | ⟨μv, w, Sv, hw, hsw, hrest', hwc, hfrv, heq, hokv, htv⟩
    · exact ⟨fun q hq => by rw [← hq0.kind_unique hq]; exact hff,
        fun hv => (hv.no_fault hq0).elim⟩
    obtain ⟨Bw, htE⟩ := EC.typed ht2
    have hlenv : μ.length ≤ μv.length := hsw.length_le hok2 htE
    obtain ⟨B, hwB⟩ := EC.typed htv
    have hrv : nth? μv r = some (.record ls cs) := by rw [heq r hTr]; exact hr
    have hav : nth? μv a = some (.record [".f0", ".f1"] [some sv, some zv]) := by
      rw [heq a hTa]; exact ha
    have hcellv : nth? cs (0 + k) = some (some (.loc b)) := by rw [Nat.zero_add]; exact hcell
    -- the reference to the record inside is read, and the arguments for its function are made
    obtain ⟨μ2, hμ2⟩ : ∃ μ2, μ2 = ((μv ++ [Obj.record [] []]) ++
        [Obj.record [".f1"] [some (.loc b)]]) ++
        [Obj.record [".f0", ".f1"] [some w, some (.loc b)]] := ⟨_, rfl⟩
    obtain ⟨a2, ha2Def⟩ : ∃ a2, a2 = ((μv ++ [Obj.record [] []]) ++
        [Obj.record [".f1"] [some (.loc b)]]).length := ⟨_, rfl⟩
    have EC2 : EvalCtx (fun t => Term.let_ (.app g t) R) :=
      (EvalCtx.let_ R).comp (EvalCtx.appR hg.value)
    have hsegB : Steps μv (.argCons ".f0" w X2) μ2 (.loc a2) := by
      rw [hX2, hμ2, ha2Def]
      exact .step (.argConsR hw (.argConsL (.proj (.projRead .loc hav i1 rfl))))
        (.step (.argConsR hw (.argConsL (.projRead hrr hrv hk hcellv)))
          (.step (.argConsR hw (.argConsR .loc .mkRecNil))
            (.step (.argConsR hw (.mkArgCons .loc .loc (nth?_append_length _ _)))
              (.step (.mkArgCons hw .loc (nth?_append_length _ _)) .refl))))
    have hseg2 : Steps μv (.let_ (.app g (.argCons ".f0" w X2)) R) μ2
        (.let_ (.app g (.loc a2)) R) := EC2.steps hsegB
    obtain ⟨S2', hok2', ht2'⟩ := hseg2.preserves hokv htv
    have h3 := hseg2.past_stuck hrest' hstuck
    have hext2 : Ext μv μ2 :=
      ⟨[Obj.record [] [], Obj.record [".f1"] [some (.loc b)],
        Obj.record [".f0", ".f1"] [some w, some (.loc b)]], by rw [hμ2]; simp⟩
    have hlen2 := hext2.length_le
    have ha2 : nth? μ2 a2 = some (.record [".f0", ".f1"] [some w, some (.loc b)]) := by
      rw [hμ2, ha2Def]; exact nth?_append_length _ _
    have ha2ge : μv.length ≤ a2 := by rw [ha2Def]; simp
    have ha2lt := nth?_lt _ _ _ ha2
    have hfr2 := Framed.mark hfrv hokv hext2.length_le (fun l hl _ => hext2.nth_eq hl)
    have hwN : w.Clean (fun l => μv.length ≤ l) := by
      have h := hwB.closed
      rw [← hokv.1] at h
      exact h
    have hwT2 : w.Clean (fun l => T l ∨ (μv.length ≤ l ∧ l < μ2.length)) :=
      Term.Clean.or w hwc (Term.Clean.mono (fun _ h => h.1) w hwN)
    have hpre2 : P.Pre μ2 b Fi :=
      (hloc μ μ2 b Fi (fun x hx => by
        have hT := hFT x (hFiF x hx)
        rw [hext2.nth_eq (hfrv.bound x hT), heq x hT])).1 hpre
    obtain ⟨Bg, htg⟩ := (EvalCtx.let_ R).typed ht2'
    have hG := hfills _ Fi μ2 a2 S2' Bg w b ha2 hw hwT2 hpre2
      (fun x hx => .inl (hFT x (hFiF x hx)))
      (fun h => by have := hfrv.bound a2 (hFT a2 (hFiF a2 h)); omega)
      hfr2 (.inr ⟨ha2ge, ha2lt⟩) hok2' htg
    -- the function for the record inside runs
    rcases ctx_call (C := fun t => Term.let_ t R) (EvalCtx.let_ R) hok2' ht2' h3 hstuck with
      ⟨q0, ts, hs5, hq0, hqu⟩ | ⟨μ5, w5, hw5, hs5, hrest5⟩
    · have hf := (hG μ' ts hs5 hq0.stuck).1 q0 hq0
      exact ⟨fun q hq x hx => by rw [← hqu.kind_unique hq]; exact hf x (.inl hx),
        fun hv => (hv.no_fault hqu).elim⟩
    obtain ⟨rfl, hpost5, hsame5, T5, hfr5, hsub5, hnew5⟩ := (hG μ5 w5 hs5 hw5.stuck).2 hw5
    have hlen5 : μ2.length ≤ μ5.length := hs5.length_le hok2' htg
    have hR : R.subst0 (.lit .unit) = R := by
      rw [hRdef]
      show Term.let_ (.app ((intoN tup rest).subst _)
        ((tailArgs tup (shape rest) (.loc a)).subst _)) (.lit .unit) = _
      rw [hrfn.subst, tailArgs_subst]
      rfl
    have hseg5 : Steps μ5 (.let_ (.lit .unit) R) μ5 R := by
      refine .step (.letV .lit) ?_
      rw [hR]
      exact .refl
    obtain ⟨S5, hok5, ht5⟩ := (((EvalCtx.let_ R).steps hs5).trans hseg5).preserves hok2' ht2'
    have h5 := hseg5.past_stuck hrest5 hstuck
    -- everything marked but the record inside is as it was
    have hT5 : ∀ x, T x → T5 x := fun x hx => hsub5 x (.inl hx)
    have hchain5 : ∀ x, T x → ¬ Fi x → nth? μ5 x = nth? μ x := by
      intro x hx hnx
      rw [hsame5 x (.inl hx) hnx, hext2.nth_eq (hfrv.bound x hx), heq x hx]
    have hFir : ¬ Fi r := fun h => hFr (hFiF r h)
    have hFia : ¬ Fi a := fun h => hFa (hFiF a h)
    have hr5 : nth? μ5 r = some (.record ls cs) := by rw [hchain5 r hTr hFir]; exact hr
    have ha5 : nth? μ5 a = some (.record [".f0", ".f1"] [some sv, some zv]) := by
      rw [hchain5 a hTa hFia]; exact ha
    have hsvN : sv.Clean (fun l => μv.length ≤ l) :=
      hokv.cell_closed hav List.mem_cons_self
    -- the arguments for the rest of the chain are made
    obtain ⟨μ6, a', sv', zv', hargs, hext6, ha6, hlen6, hsv', hsc, hzv', hzne⟩ :=
      tailArgs_steps tup (shape rest) ha5 hsv hzv
    have hlen56 := hext6.length_le
    have EC6 : EvalCtx (fun t => Term.let_ (.app (intoN tup rest) t) (.lit .unit)) :=
      (EvalCtx.let_ _).comp (EvalCtx.appR hrfn.value)
    have hseg6 : Steps μ5 R μ6 (.let_ (.app (intoN tup rest) (.loc a')) (.lit .unit)) := by
      rw [hRdef]; exact EC6.steps hargs
    obtain ⟨S6, hok6, ht6⟩ := hseg6.preserves hok5 ht5
    have h6 := hseg6.past_stuck h5 hstuck
    have hfr6 := Framed.mark hfr5 hok5 hext6.length_le (fun l hl _ => hext6.nth_eq hl)
    obtain ⟨B6, ht6i⟩ := (EvalCtx.let_ (.lit .unit)).typed ht6
    have hsv5 : sv.Clean T5 :=
      Term.Clean.mono (T := fun l => T l ∨ μv.length ≤ l)
        (fun x hx => by
          rcases hnew5 x hx with (h | h) | h
          · exact .inl h
          · exact .inr h.1
          · exact .inr (Nat.le_trans hlen2 h)) sv (Term.Clean.or sv hsvT hsvN)
    have hsv6 : sv.Clean (fun l => T5 l ∨ (μ5.length ≤ l ∧ l < μ6.length)) :=
      Term.Clean.or sv hsv5
        (Term.Clean.mono (fun _ h => Nat.le_trans hlen2 (Nat.le_trans hlen5 h.1)) sv hsvN)
    have hunf6 : Unfilled μ6 cs (fun x => F x ∧ ¬ Fi x) (k + 1) rest :=
      Unfilled.frame rest _ (k + 1) hrest
        (fun x hx => by
          have hT := hFT x hx.1
          rw [hext6.nth_eq (hfr5.bound x (hT5 x hT)), hchain5 x hT hx.2])
        (fun _ _ => rfl) hunf'
    have hrlt : r < μ5.length := nth?_lt _ _ _ hr5
    have IH := intoN_stops (tup := tup) rest (k + 1) _ (fun x => F x ∧ ¬ Fi x) μ6 a' S6 B6 sv' zv'
      cs hrest ha6 hsv' (hsc _ hsv6)
      (fun h => by rw [hzne (shape_ne h)]; exact .tail hrr) hzv' (hext6.nth hr5)
      (fun e => by rw [e] at hlen6; exact Nat.lt_irrefl _ (Nat.lt_of_lt_of_le hrlt hlen6))
      (by rw [hlen]; simp; omega) hheads' hunf6
      (fun x hx => .inl (hT5 x (hFT x hx.1))) (fun h => hFr h.1)
      (fun h => by have := hfr5.bound a' (hT5 a' (hFT a' h.1)); omega)
      hfr6 (.inl (hT5 r hTr)) (.inr ⟨hlen6, nth?_lt _ _ _ ha6⟩) hok6 ht6i
    rcases ctx_call (C := fun t => Term.let_ t (.lit .unit)) (EvalCtx.let_ (.lit .unit)) hok6 ht6 h6
        hstuck with ⟨q0, ts, hs7, hq0, hqu⟩ | ⟨μ7, w7, hw7, hs7, hrest7⟩
    · have hf := (IH μ' ts hs7 hq0.stuck).1 q0 hq0
      exact ⟨fun q hq x hx => by rw [← hqu.kind_unique hq]; exact hf x (.inl (hT5 x hx)),
        fun hv => (hv.no_fault hqu).elim⟩
    · obtain ⟨rfl, ⟨cs7, hr7, hl7, hpre7, hfill7⟩, hsame7, T7, hfr7, hsub7, hnew7⟩ :=
        (IH μ7 w7 hs7 hw7.stuck).2 hw7
      have h8 := (Steps.step (.letV .lit) .refl :
        Steps μ7 (.let_ (.lit .unit) (.lit .unit)) μ7 (.lit .unit)).past_stuck hrest7 hstuck
      cases h8 with
      | refl =>
        have hpost7 : P.Post μ' b Fi :=
          (hloc μ5 μ' b Fi (fun x hx => by
            have hT := hFT x (hFiF x hx)
            rw [hsame7 x (.inl (hT5 x hT))
                (fun h => h.elim (fun e => hFir (e ▸ hx)) (fun h => h.2 hx)),
              hext6.nth_eq (hfr5.bound x (hT5 x hT))])).2 hpost5
        refine ⟨fun _ hq => (Value.lit.no_fault hq).elim, fun _ => ⟨rfl,
          ⟨cs7, hr7, hl7, fun m hm => hpre7 m (by omega),
            ⟨b, Fi, by rw [hpre7 k (by omega)]; exact hcell, hpost7, hFiF⟩,
            Filled.mono (fun _ h => h.1) rest (k + 1) hfill7⟩,
          ?_, T7, hfr7, fun x hx => hsub7 x (.inl (hT5 x hx)), ?_⟩⟩
        · intro x hx hnx
          have hnFi : ¬ Fi x := fun h => hnx (.inr (hFiF x h))
          rw [hsame7 x (.inl (hT5 x hx))
              (fun h => h.elim (fun e => hnx (.inl e)) (fun h => hnx (.inr h.1))),
            hext6.nth_eq (hfr5.bound x (hT5 x hx)), hchain5 x hx hnFi]
        · intro x hx
          rcases hnew7 x hx with (h | h) | h
          · rcases hnew5 x h with (h | h) | h
            · exact .inl h
            · exact .inr (by omega)
            · exact .inr (by omega)
          · exact .inr (by omega)
          · exact .inr (by omega)
      | step hs _ => exact (Value.lit.no_step hs).elim

/-! ## A chain fills a record in place -/

/--
What a chain is handed and what it leaves: a record with the members `ls`,
with nothing written to the members the chain writes a value to and each
record inside ready, and the same record with each of them filled.
-/
def chainFill (ls : List String) (ms : List Member) : Fill where
  Pre μ b F := F b ∧ ∃ cs, nth? μ b = some (.record ls cs) ∧ cs.length = ms.length ∧
    Unfilled μ cs (fun x => F x ∧ x ≠ b) 0 ms
  Post μ b F := F b ∧ ∃ cs, nth? μ b = some (.record ls cs) ∧ cs.length = ms.length ∧
    Filled μ cs (fun x => F x ∧ x ≠ b) 0 ms

theorem chainFill_local (ls : List String) {ms : List Member} (hall : AllOk ms) :
    (chainFill ls ms).Local := by
  intro μ μ' b F hF
  constructor
  · rintro ⟨hb, cs, hr, hl, hu⟩
    exact ⟨hb, cs, by rw [hF b hb]; exact hr, hl,
      Unfilled.frame ms _ 0 hall (fun x hx => hF x hx.1) (fun _ _ => rfl) hu⟩
  · rintro ⟨hb, cs, hr, hl, hu⟩
    exact ⟨hb, cs, by rw [hF b hb]; exact hr, hl,
      Filled.frame ms 0 hall (fun x hx => hF x hx.1) (fun _ _ => rfl) hu⟩

/-- So a chain is a function that fills a record in place. -/
theorem intoN_fills {tup : Src} {ls : List String} {ms : List Member} (hall : AllOk ms)
    (hheads : HeadsN ls 0 ms) : Fills (intoN tup ms) (chainFill ls ms) := by
  intro T F μ a S A sv b ha hsv hsvT hpre hFT hFa hfr hTa hok ht μ' e' h' hstuck
  obtain ⟨hFb, cs, hr, hl, hu⟩ := hpre
  have hab : a ≠ b := fun e => hFa (e ▸ hFb)
  obtain ⟨hf, hv⟩ := intoN_stops (tup := tup) (r := b) (ls := ls) ms 0 T (fun x => F x ∧ x ≠ b)
    μ a S A sv (.loc b) cs hall ha hsv hsvT (fun _ => .loc) .loc hr hab (by simp [hl]) hheads hu
    (fun x hx => hFT x hx.1) (fun h => h.2 rfl) (fun h => hFa h.1) hfr (hFT b hFb) hTa hok ht
    μ' e' h' hstuck
  refine ⟨hf, fun hval => ?_⟩
  obtain ⟨he, ⟨cs', hr', hl', _, hfill⟩, hsame, hT'⟩ := hv hval
  exact ⟨he, ⟨hFb, cs', hr', by rw [hl', hl], hfill⟩,
    fun x hx hnx => hsame x hx (fun h => h.elim (fun e => hnx (e ▸ hFb)) (fun h => hnx h.1)), hT'⟩

/-! ## A new record with the records inside it -/

theorem Unfilled.mono {μ : Store} {cs : Cells} :
    ∀ (ms : List Member) (F F' : Nat → Prop) (k : Nat), (∀ x, F x → F' x) →
      Unfilled μ cs F k ms → Unfilled μ cs F' k ms
  | [], _, _, _, _, _ => trivial
  | .val _ _ :: rest, F, F', k, hFF, h => ⟨h.1, Unfilled.mono rest F F' (k + 1) hFF h.2⟩
  | .inl _ _ _ _ _ _ :: rest, F, F', k, hFF, h => by
    obtain ⟨b, Fi, hc, hpre, hsub, hrest⟩ := h
    exact ⟨b, Fi, hc, hpre, fun x hx => hFF x (hsub x hx),
      Unfilled.mono rest _ _ (k + 1) (fun x hx => ⟨hFF x hx.1, hx.2⟩) hrest⟩

theorem RecRef.rename_eq {v : Term} {r k : Nat} (h : RecRef v r k) (ξ : Nat → Nat) :
    v.rename ξ = v := by
  induction h with
  | loc => rfl
  | tail _ ih => show Term.rtail _ = _; rw [ih]

theorem RecRef.subst_eq {v : Term} {r k : Nat} (h : RecRef v r k) (σ : Nat → Term) :
    v.subst σ = v := by
  induction h with
  | loc => rfl
  | tail _ ih => show Term.rtail _ = _; rw [ih]

theorem copyAll_nones (μ : Store) :
    ∀ n, CopyAll μ (blank (List.replicate n none)) (List.replicate n none) μ (List.replicate n none)
  | 0 => .nil
  | n + 1 => .unwritten (copyAll_nones μ n)

/-- A record that nothing was written to, stored in a member that nothing was
written to: the member is a new record that nothing was written to. -/
theorem copy_new_blank {μ : Store} {n : Nat} {ils : List String}
    (h : nth? μ n = some (.record ils (List.replicate ils.length none))) :
    CopyAll μ [none] [some (.loc n)] (μ ++ [.record ils (List.replicate ils.length none)])
      [some (.loc μ.length)] := by
  have h1 : CopyAll μ [none] [some (.loc n)]
      (μ ++ [.record (viewLabels ils 0) (List.replicate ils.length none)])
      [some (.loc μ.length)] := .recNew .loc h (copyAll_nones μ ils.length) .nil
  rw [viewLabels_zero] at h1
  exact h1

/--
What makes a new record ready, one function for each member, as the chain
has: for a member that is a record,
`\r. do { r.l <- newPrim(); I(r.l); init(recordTail(r)); }`.
-/
def initN : List Member → Term
  | [] => .lam (.lit .unit)
  | .val _ _ :: rest => .lam (.app (initN rest) (.rtail (.var 0)))
  | .inl l _ _ ils I _ :: rest =>
    .lam (.let_ (.rset (.var 0) l (.rnew ils))
      (.let_ (.app I (.proj (.var 1) l)) (.app (initN rest) (.rtail (.var 2)))))

theorem initN_fn : ∀ (ms : List Member), AllOk ms → Fn (initN ms)
  | [], _ => ⟨.lam, fun _ => rfl, fun _ => trivial⟩
  | .val l E :: rest, h => by
    have hr := initN_fn rest (fun p hp => h p (List.mem_cons_of_mem _ hp))
    refine ⟨.lam, fun σ => ?_, fun T => ⟨hr.clean T, trivial⟩⟩
    show Term.lam (.app ((initN rest).subst (upTm σ)) (.rtail (.var 0))) = _
    rw [hr.subst]
    rfl
  | .inl l E g ils I P :: rest, h => by
    obtain ⟨_, _, _, _, hI, _⟩ : (Member.inl l E g ils I P).Ok := h _ List.mem_cons_self
    have hr := initN_fn rest (fun p hp => h p (List.mem_cons_of_mem _ hp))
    refine ⟨.lam, fun σ => ?_,
      fun T => ⟨⟨trivial, trivial⟩, ⟨hI.clean T, trivial⟩, hr.clean T, trivial⟩⟩
    show Term.lam (.let_ (.rset (.var 0) l (.rnew ils))
      (.let_ (.app (I.subst (upTm (upTm σ))) (.proj (.var 1) l))
        (.app ((initN rest).subst (upTm (upTm (upTm σ)))) (.rtail (.var 2))))) = _
    rw [hI.subst, hr.subst]
    rfl

set_option maxHeartbeats 2000000 in
/--
Called with a new record `r` from its member `k` on, where nothing has been
written to the members from `k` on. Every run of it that has stopped is done:
those members are as the chain is to find them, and it wrote to nothing that
was in the store but `r`.
-/
theorem initN_stops {r : Nat} {ls : List String} :
    ∀ (ms : List Member) (k : Nat) (μ : Store) (S : Ctx) (A : Ty) (zv : Term) (cs : Cells),
      AllOk ms → RecRef zv r k → Value zv → nth? μ r = some (.record ls cs) →
      cs.length = k + ms.length → (∀ m, k ≤ m → m < cs.length → nth? cs m = some none) →
      HeadsN ls k ms → StoreOk S μ → HasType S [] (.app (initN ms) zv) A →
      ∀ (μ' : Store) (e' : Term), Steps μ (.app (initN ms) zv) μ' e' → Stuck μ' e' →
        e' = .lit .unit ∧ μ.length ≤ μ'.length ∧
        (∀ x, x < μ.length → x ≠ r → nth? μ' x = nth? μ x) ∧
        ∃ cs', nth? μ' r = some (.record ls cs') ∧ cs'.length = cs.length ∧
          (∀ m, m < k → nth? cs' m = nth? cs m) ∧
          Unfilled μ' cs' (fun x => μ.length ≤ x ∧ x < μ'.length) k ms
  | [], k, μ, S, A, zv, cs, _, _, hzv, hr, _, _, _, _, _ => by
    intro μ' e' h' hstuck
    have hseg : Steps μ (.app (initN []) zv) μ (.lit .unit) := .step (.beta hzv) .refl
    cases hseg.past_stuck h' hstuck with
    | refl => exact ⟨rfl, Nat.le_refl _, fun _ _ _ => rfl, cs, hr, rfl, fun _ _ => rfl, trivial⟩
    | step hs _ => exact (Value.lit.no_step hs).elim
  | .val l E :: rest, k, μ, S, A, zv, cs, hall, hrr, hzv, hr, hlen, hnone, hheads, hok, ht => by
    intro μ' e' h' hstuck
    have hrest : AllOk rest := fun p hp => hall p (List.mem_cons_of_mem _ hp)
    have hfn := initN_fn rest hrest
    have hseg : Steps μ (.app (initN (.val l E :: rest)) zv) μ (.app (initN rest) (.rtail zv)) := by
      have e : (Term.app (initN rest) (.rtail (.var 0))).subst0 zv =
          .app (initN rest) (.rtail zv) := by
        show Term.app ((initN rest).subst _) (.rtail zv) = _
        rw [hfn.subst]
      rw [← e]
      exact .step (.beta hzv) .refl
    obtain ⟨S2, hok2, ht2⟩ := hseg.preserves hok ht
    have h2 := hseg.past_stuck h' hstuck
    obtain ⟨he, hl, hsame, cs', hr', hl', hpre, hunf⟩ :=
      initN_stops rest (k + 1) μ S2 A (.rtail zv) cs hrest (.tail hrr) (.rtail hzv) hr
        (by rw [hlen]; simp; omega) (fun m hm hm2 => hnone m (by omega) hm2) hheads.2 hok2 ht2
        μ' e' h2 hstuck
    exact ⟨he, hl, hsame, cs', hr', hl', fun m hm => hpre m (by omega),
      ⟨by rw [hpre k (by omega)]; exact hnone k (Nat.le_refl _) (by rw [hlen]; simp), hunf⟩⟩
  | .inl l E g ils I P :: rest, k, μ, S, A, zv, cs, hall, hrr, hzv, hr, hlen, hnone, hheads,
      hok, ht => by
    intro μ' e' h' hstuck
    obtain ⟨_, _, _, hloc, hI, hinit⟩ : (Member.inl l E g ils I P).Ok := hall _ List.mem_cons_self
    have hrest : AllOk rest := fun p hp => hall p (List.mem_cons_of_mem _ hp)
    have hfn := initN_fn rest hrest
    obtain ⟨hk, hheads'⟩ := hheads
    have hklt : k < cs.length := by rw [hlen]; simp
    have hnonek : nth? cs (0 + k) = some none := by
      rw [Nat.zero_add]; exact hnone k (Nat.le_refl _) hklt
    have hrlt : r < μ.length := nth?_lt _ _ _ hr
    obtain ⟨R, hRdef⟩ : ∃ R, R = Term.app (initN rest) (.rtail zv) := ⟨_, rfl⟩
    -- a new record is made, and stored in the member: the member is a new record `b`
    obtain ⟨μ1, hμ1⟩ : ∃ μ1, μ1 = μ ++ [Obj.record ils (List.replicate ils.length none)] :=
      ⟨_, rfl⟩
    have hlen1 : μ1.length = μ.length + 1 := by rw [hμ1]; simp
    have hn1 : nth? μ1 μ.length = some (.record ils (List.replicate ils.length none)) := by
      rw [hμ1]; exact nth?_append_length _ _
    have hr1 : nth? μ1 r = some (.record ls cs) := by
      rw [hμ1]; exact nth?_append_left _ _ _ _ hr
    obtain ⟨b, hb⟩ : ∃ b, b = μ1.length := ⟨_, rfl⟩
    obtain ⟨μ1', hμ1'⟩ : ∃ μ1', μ1' = μ1 ++ [Obj.record ils (List.replicate ils.length none)] :=
      ⟨_, rfl⟩
    have hrb : r ≠ b := by omega
    have hr1' : nth? μ1' r = some (.record ls cs) := by
      rw [hμ1']; exact nth?_append_left _ _ _ _ hr1
    have hb1' : nth? μ1' b = some (.record ils (List.replicate ils.length none)) := by
      rw [hμ1', hb]; exact nth?_append_length _ _
    have hlen1' : μ1'.length = μ.length + 2 := by rw [hμ1']; simp; omega
    have hcall : Step μ (.app (initN (.inl l E g ils I P :: rest)) zv) μ
        (.let_ (.rset zv l (.rnew ils)) (.let_ (.app I (.proj zv l)) R)) := by
      have e : (Term.let_ (.rset (.var 0) l (.rnew ils))
          (.let_ (.app I (.proj (.var 1) l)) (.app (initN rest) (.rtail (.var 2))))).subst0 zv =
          .let_ (.rset zv l (.rnew ils)) (.let_ (.app I (.proj zv l)) R) := by
        show Term.let_ (.rset zv l (.rnew ils))
          (.let_ (.app (I.subst _) (.proj (zv.rename Nat.succ) l))
            (.app ((initN rest).subst _) (.rtail ((zv.rename Nat.succ).rename Nat.succ)))) = _
        rw [hI.subst, hfn.subst, hrr.rename_eq, hrr.rename_eq, hRdef]
      rw [← e]
      exact .beta hzv
    have hsub1 : (Term.let_ (.app I (.proj zv l)) R).subst0 (.lit .unit) =
        .let_ (.app I (.proj zv l)) R := by
      rw [hRdef]
      show Term.let_ (.app (I.subst _) (.proj (zv.subst _) l))
        (.app ((initN rest).subst _) (.rtail (zv.subst _))) = _
      rw [hI.subst, hfn.subst, hrr.subst_eq, hrr.subst_eq]
    have hRsub : R.subst0 (.lit .unit) = R := by
      rw [hRdef]
      show Term.app ((initN rest).subst _) (.rtail (zv.subst _)) = _
      rw [hfn.subst, hrr.subst_eq]
    have hr2 : nth? (setCell μ1' r (0 + k) (some (.loc b))) r =
        some (.record ls (setNth cs (0 + k) (some (.loc b)))) := nth?_setCell_record hr1'
    have hb2 : nth? (setCell μ1' r (0 + k) (some (.loc b))) b =
        some (.record ils (List.replicate ils.length none)) := by
      rw [nth?_setCell_ne (fun e => hrb e.symm)]; exact hb1'
    have hlen2 : (setCell μ1' r (0 + k) (some (.loc b))).length = μ.length + 2 := by
      rw [length_setCell]; exact hlen1'
    have hsame2 : ∀ x, x < μ.length → x ≠ r →
        nth? (setCell μ1' r (0 + k) (some (.loc b))) x = nth? μ x := by
      intro x hx hxr
      rw [nth?_setCell_ne hxr, hμ1', nth?_append_lt _ _ (by omega), hμ1, nth?_append_lt _ _ hx]
    have hseg : Steps μ (.app (initN (.inl l E g ils I P :: rest)) zv)
        (setCell μ1' r (0 + k) (some (.loc b))) (.let_ (.app I (.loc b)) R) := by
      refine .step hcall (.step (.let_ ((EvalCtx.rsetV l hzv).step .newRecord)) ?_)
      rw [← hμ1]
      refine .step (.let_ (.projWrite .loc hrr hr1 hk hnonek (copy_new_blank hn1))) ?_
      rw [← hb, ← hμ1']
      refine .step (.letV .lit) ?_
      rw [hsub1]
      exact .step (.let_ (.appR hI.value (.projRead hrr hr2 hk
        (nth?_setNth_eq cs (0 + k) _ (by omega))))) .refl
    rw [Nat.zero_add] at hseg hr2 hb2 hlen2 hsame2
    generalize setCell μ1' r k (some (.loc b)) = μ2 at hseg hr2 hb2 hlen2 hsame2
    obtain ⟨S2, hok2, ht2⟩ := hseg.preserves hok ht
    have h2 := hseg.past_stuck h' hstuck
    obtain ⟨BI, htI⟩ := (EvalCtx.let_ R).typed ht2
    have hG := hinit μ2 S2 BI b hb2 hok2 htI
    -- the function for the record inside makes it ready
    rcases ctx_call (C := fun t => Term.let_ t R) (EvalCtx.let_ R) hok2 ht2 h2 hstuck with
      ⟨q0, ts, hs3, hq0, _⟩ | ⟨μ3, w3, hw3, hs3, hrest3⟩
    · have he := (hG μ' ts hs3 hq0.stuck).1
      rw [he] at hq0
      exact (Value.lit.no_fault hq0).elim
    obtain ⟨rfl, hl3, hsame3, hpre3⟩ := hG μ3 w3 hs3 hw3.stuck
    have hseg3 : Steps μ3 (.let_ (.lit .unit) R) μ3 R := by
      refine .step (.letV .lit) ?_
      rw [hRsub]
      exact .refl
    obtain ⟨S3, hok3, ht3⟩ := (((EvalCtx.let_ R).steps hs3).trans hseg3).preserves hok2 ht2
    have h3 := hseg3.past_stuck hrest3 hstuck
    have hr3 : nth? μ3 r = some (.record ls (setNth cs k (some (.loc b)))) := by
      rw [hsame3 r (by omega) hrb]; exact hr2
    rw [hRdef] at h3 ht3
    obtain ⟨he, hl4, hsame4, cs', hr', hl', hpre4, hunf⟩ :=
      initN_stops rest (k + 1) μ3 S3 A (.rtail zv) (setNth cs k (some (.loc b))) hrest
        (.tail hrr) (.rtail hzv) hr3 (by rw [length_setNth, hlen]; simp; omega)
        (fun m hm hm2 => by
          rw [nth?_setNth_ne cs k m _ (by omega)]
          exact hnone m (by omega) (by rw [length_setNth] at hm2; exact hm2))
        hheads' hok3 ht3 μ' e' h3 hstuck
    refine ⟨he, by omega, fun x hx hxr => ?_, cs', hr', by rw [hl', length_setNth],
      fun m hm => by rw [hpre4 m (by omega)]; exact nth?_setNth_ne cs k m _ (by omega), ?_⟩
    · rw [hsame4 x (by omega) hxr, hsame3 x (by omega) (by omega), hsame2 x hx hxr]
    · refine ⟨b, fun x => x = b ∨ (μ2.length ≤ x ∧ x < μ3.length),
        by rw [hpre4 k (by omega)]; exact nth?_setNth_eq cs k _ hklt, ?_, ?_, ?_⟩
      · refine (hloc μ3 μ' b _ (fun x hx => hsame4 x ?_ ?_)).1 hpre3
        · rcases hx with h | h <;> omega
        · rcases hx with h | h <;> omega
      · intro x hx
        rcases hx with h | h <;> omega
      · exact Unfilled.mono rest _ _ (k + 1)
          (fun x hx => ⟨by omega, fun h => by rcases h with h | h <;> omega⟩) hunf

/-- So what makes a chain's record ready is such a function. -/
theorem initN_inits {ls : List String} {ms : List Member} (hall : AllOk ms)
    (hheads : HeadsN ls 0 ms) (hlen : ls.length = ms.length) :
    Inits (initN ms) ls (chainFill ls ms) := by
  intro μ S A b hb hok ht μ' e' h' hstuck
  obtain ⟨he, hl, hsame, cs', hr', hl', _, hunf⟩ :=
    initN_stops (r := b) (ls := ls) ms 0 μ S A (.loc b) _ hall .loc .loc hb (by simp [hlen])
      (fun m _ hm => nth?_replicate_blank _ _ (by simpa using hm)) hheads hok ht μ' e' h' hstuck
  have hblt : b < μ.length := nth?_lt _ _ _ hb
  exact ⟨he, hl, hsame, .inl rfl, cs', hr', by rw [hl']; simp [hlen],
    Unfilled.mono ms _ _ 0 (fun x hx => ⟨.inr hx, by omega⟩) hunf⟩

/-! ## A new record handed to the chain -/

/-- `newPrim()` at a record that has records inside: the record, made ready. -/
def blankN (ls : List String) (ms : List Member) : Term :=
  .let_ (.rnew ls) (.let_ (.app (initN ms) (.var 0)) (.var 1))

/--
`\s. do { z = newPrim(); into(s, z); return z }`, at a record with the members
`ls`, some of them records.
-/
def newIntoN (tup : Bool) (ls : List String) (ms : List Member) : Term :=
  .fixfn (.let_ (.let_ (.lit .unit) (blankN ls ms))
    (.let_ (.app (intoN tup ms)
        (.argCons ".f0" (.proj (.var 1) ".f0") (.argCons ".f1" (.var 0) .recNil)))
      (.var 1)))

/--
Where it has stopped: about to fail in code that is not the chain's and could
not reach the new record `r`, or at `r` with every member written and each
record inside it filled.
-/
def NestedOrForeign (r : Nat) (ls : List String) (ms : List Member) (μ' : Store) (u : Term) :
    Prop :=
  (∀ q, Fault q μ' u → ForeignFault r q) ∧
  (Value u → u = .loc r ∧ ∃ (cs : Cells) (F : Nat → Prop),
    nth? μ' r = some (.record ls cs) ∧ Written cs ∧ Filled μ' cs F 0 ms)

set_option maxHeartbeats 2000000 in
/--
Called with a source. Every run that has stopped is at the new record, with
every member written and every member of each record inside it, or is about
to fail in the code for a member's value, which could not reach any of them.
-/
theorem newIntoN_stops {tup : Bool} {ls : List String} {ms : List Member} {μ : Store} {S : Ctx}
    {A : Ty} {a0 : Nat} {sv : Term} (hall : AllOk ms) (hheads : HeadsN ls 0 ms)
    (hlen : ls.length = ms.length) (ha0 : nth? μ a0 = some (.record [".f0"] [some sv]))
    (hsv : Value sv) (hok : StoreOk S μ)
    (ht : HasType S [] (.app (newIntoN tup ls ms) (.loc a0)) A)
    {μ' : Store} {e' : Term} (h' : Steps μ (.app (newIntoN tup ls ms) (.loc a0)) μ' e')
    (hstuck : Stuck μ' e') : NestedOrForeign μ.length ls ms μ' e' := by
  have hfnI := initN_fn ms hall
  have hfnC := intoN_fn tup ms hall
  have i0 : idx? [".f0"] ".f0" = some 0 := by simp [idx?]
  have ha0lt := nth?_lt _ _ _ ha0
  obtain ⟨r, hrdef⟩ : ∃ r, r = μ.length := ⟨_, rfl⟩
  rw [← hrdef]
  obtain ⟨K, hK⟩ : ∃ K, K = Term.let_ (.app (intoN tup ms)
      (.argCons ".f0" (.proj (.loc a0) ".f0") (.argCons ".f1" (.var 0) .recNil))) (.var 1) :=
    ⟨_, rfl⟩
  have hblank : ∀ σ : Nat → Term, (blankN ls ms).subst σ = blankN ls ms := by
    intro σ
    show Term.let_ (.rnew ls) (.let_ (.app ((initN ms).subst _) (.var 0)) (.var 1)) = _
    rw [hfnI.subst]
    rfl
  have hcall : Step μ (.app (newIntoN tup ls ms) (.loc a0)) μ
      (.let_ (.let_ (.lit .unit) (blankN ls ms)) K) := by
    have e : (Term.let_ (.let_ (.lit .unit) (blankN ls ms))
        (.let_ (.app (intoN tup ms)
            (.argCons ".f0" (.proj (.var 1) ".f0") (.argCons ".f1" (.var 0) .recNil)))
          (.var 1))).subst (instTm2 (.loc a0) (newIntoN tup ls ms)) =
        .let_ (.let_ (.lit .unit) (blankN ls ms)) K := by
      show Term.let_ (.let_ (.lit .unit) ((blankN ls ms).subst _))
        (.let_ (.app ((intoN tup ms).subst _)
            (.argCons ".f0" (.proj (.loc a0) ".f0") (.argCons ".f1" (.var 0) .recNil)))
          (.var 1)) = _
      rw [hblank, hfnC.subst, hK]
    rw [← e]
    exact Step.betaFix .loc
  -- the record is made
  obtain ⟨μ1, hμ1⟩ : ∃ μ1, μ1 = μ ++ [Obj.record ls (List.replicate ls.length none)] := ⟨_, rfl⟩
  have hlen1 : μ1.length = μ.length + 1 := by rw [hμ1]; simp
  have hr1 : nth? μ1 r = some (.record ls (List.replicate ls.length none)) := by
    rw [hμ1, hrdef]; exact nth?_append_length _ _
  have ECi : EvalCtx (fun t => Term.let_ (.let_ t (.loc r)) K) :=
    (EvalCtx.let_ K).comp (EvalCtx.let_ (.loc r))
  have hsegA : Steps μ (.app (newIntoN tup ls ms) (.loc a0)) μ1
      (.let_ (.let_ (.app (initN ms) (.loc r)) (.loc r)) K) := by
    refine .step hcall (.step (.let_ (.letV .lit)) ?_)
    rw [show (blankN ls ms).subst0 (.lit .unit) = blankN ls ms from hblank _]
    refine .step (.let_ (.let_ .newRecord)) (.step (.let_ (.letV .loc)) ?_)
    have e : (Term.let_ (.app (initN ms) (.var 0)) (.var 1)).subst0 (.loc μ.length) =
        .let_ (.app (initN ms) (.loc r)) (.loc r) := by
      show Term.let_ (.app ((initN ms).subst _) (.loc μ.length)) (.loc μ.length) = _
      rw [hfnI.subst, hrdef]
    rw [e, hμ1]
    exact .refl
  obtain ⟨S1, hok1, ht1⟩ := hsegA.preserves hok ht
  have h1 := hsegA.past_stuck h' hstuck
  obtain ⟨Bi, hti⟩ := ECi.typed ht1
  have hG := initN_stops (r := r) (ls := ls) ms 0 μ1 S1 Bi (.loc r) _ hall .loc .loc hr1
    (by simp [hlen]) (fun m _ hm => nth?_replicate_blank _ _ (by simpa using hm)) hheads hok1 hti
  -- and the records inside it
  rcases ctx_call (C := fun t => Term.let_ (.let_ t (.loc r)) K) ECi hok1 ht1 h1 hstuck with
    ⟨q0, ts, hs2, hq0, _⟩ | ⟨μ2, w2, hw2, hs2, hrest2⟩
  · have he := (hG μ' ts hs2 hq0.stuck).1
    rw [he] at hq0
    exact (Value.lit.no_fault hq0).elim
  obtain ⟨rfl, hl2, hsame2, cs2, hr2, hcl2, _, hunf2⟩ := hG μ2 w2 hs2 hw2.stuck
  -- the record is handed to the chain
  obtain ⟨μ4, hμ4⟩ : ∃ μ4, μ4 = ((μ2 ++ [Obj.record [] []]) ++
      [Obj.record [".f1"] [some (.loc r)]]) ++
      [Obj.record [".f0", ".f1"] [some sv, some (.loc r)]] := ⟨_, rfl⟩
  obtain ⟨a, haDef⟩ : ∃ a, a = ((μ2 ++ [Obj.record [] []]) ++
      [Obj.record [".f1"] [some (.loc r)]]).length := ⟨_, rfl⟩
  have ha02 : nth? μ2 a0 = some (.record [".f0"] [some sv]) := by
    rw [hsame2 a0 (by omega) (by omega), hμ1]; exact nth?_append_left _ _ _ _ ha0
  have EC : EvalCtx (fun t => Term.let_ (.app (intoN tup ms) t) (.loc r)) :=
    (EvalCtx.let_ _).comp (EvalCtx.appR hfnC.value)
  have hsegC : Steps μ2 (.let_ (.let_ (.lit .unit) (.loc r)) K) μ4
      (.let_ (.app (intoN tup ms) (.loc a)) (.loc r)) := by
    refine .step (.let_ (.letV .lit)) (.step (.letV .loc) ?_)
    have e : K.subst0 (.loc r) = .let_ (.app (intoN tup ms)
        (.argCons ".f0" (.proj (.loc a0) ".f0") (.argCons ".f1" (.loc r) .recNil))) (.loc r) := by
      rw [hK]
      show Term.let_ (.app ((intoN tup ms).subst _)
        (.argCons ".f0" (.proj (.loc a0) ".f0") (.argCons ".f1" (.loc r) .recNil))) (.loc r) = _
      rw [hfnC.subst]
    show Steps μ2 (K.subst0 (.loc r)) μ4 _
    rw [e, hμ4, haDef]
    exact EC.steps (.step (.argConsL (.projRead .loc ha02 i0 rfl))
      (.step (.argConsR hsv (.argConsR .loc .mkRecNil))
        (.step (.argConsR hsv (.mkArgCons .loc .loc (nth?_append_length _ _)))
          (.step (.mkArgCons hsv .loc (nth?_append_length _ _)) .refl))))
  have hext24 : Ext μ2 μ4 :=
    ⟨[Obj.record [] [], Obj.record [".f1"] [some (.loc r)],
      Obj.record [".f0", ".f1"] [some sv, some (.loc r)]], by rw [hμ4]; simp⟩
  have ha4 : nth? μ4 a = some (.record [".f0", ".f1"] [some sv, some (.loc r)]) := by
    rw [hμ4, haDef]; exact nth?_append_length _ _
  have hage : μ2.length ≤ a := by rw [haDef]; simp
  have halt := nth?_lt _ _ _ ha4
  have hlen24 := hext24.length_le
  obtain ⟨S4, hok4, ht4⟩ := (hsegA.trans ((ECi.steps hs2).trans hsegC)).preserves hok ht
  have h4 := hsegC.past_stuck hrest2 hstuck
  have hfr := Framed.mark (μ2 := μ4) (Framed.none μ) hok (by omega) (fun l hl _ => by
    rw [hext24.nth_eq (by omega), hsame2 l (by omega) (by omega), hμ1]
    exact nth?_append_lt _ _ hl)
  obtain ⟨B4, ht4i⟩ := (EvalCtx.let_ (.loc r)).typed ht4
  have hr4 := hext24.nth hr2
  have hsvN : sv.Clean (fun l => μ.length ≤ l) := hok.cell_closed ha0 List.mem_cons_self
  have hunf4 : Unfilled μ4 cs2 (fun x => μ1.length ≤ x ∧ x < μ2.length) 0 ms :=
    Unfilled.frame ms _ 0 hall (fun x hx => hext24.nth_eq hx.2) (fun _ _ => rfl) hunf2
  have IH := intoN_stops (tup := tup) (r := r) (ls := ls) ms 0 _
    (fun x => μ1.length ≤ x ∧ x < μ2.length) μ4 a S4 B4 sv (.loc r) cs2 hall ha4 hsv
    (Term.Clean.or sv (Term.clean_none sv) (Term.Clean.mono (fun _ h => h.1) sv hsvN))
    (fun _ => .loc) .loc hr4 (by omega) (by rw [hcl2]; simp [hlen]) hheads hunf4
    (fun x hx => .inr (by omega)) (fun h => by omega) (fun h => by omega) hfr
    (.inr (by omega)) (.inr ⟨by omega, halt⟩) hok4 ht4i
  -- the chain runs, and then the record is what is handed back
  rcases ctx_call (C := fun t => Term.let_ t (.loc r)) (EvalCtx.let_ (.loc r)) hok4 ht4 h4 hstuck
    with ⟨q0, ts, hs5, hq0, hqu⟩ | ⟨μ5, w5, hw5, hs5, hrest5⟩
  · have hf := (IH μ' ts hs5 hq0.stuck).1 q0 hq0 r (.inr (by omega))
    exact ⟨fun q hq => by rw [← hqu.kind_unique hq]; exact hf, fun hv => (hv.no_fault hqu).elim⟩
  · obtain ⟨rfl, ⟨cs5, hr5, hl5, _, hfill5⟩, _⟩ := (IH μ5 w5 hs5 hw5.stuck).2 hw5
    have h6 := (Steps.step (.letV .lit) .refl :
      Steps μ5 (.let_ (.lit .unit) (.loc r)) μ5 (.loc r)).past_stuck hrest5 hstuck
    cases h6 with
    | refl =>
      refine ⟨fun _ hq => (Value.loc.no_fault hq).elim,
        fun _ => ⟨rfl, cs5, _, hr5, fun m hm => ?_, hfill5⟩⟩
      exact Filled.written ms 0 hfill5 m (Nat.zero_le _)
        (by rw [hl5, hcl2] at hm; simpa [hlen] using hm)
    | step hs _ => exact (Value.loc.no_step hs).elim

/--
So the only way a run of it is ever about to fail is in the code for a
member's value, which could not reach the record: nothing reads a member of
the record, or of a record inside it, that was not written.
-/
theorem newIntoN_fails_only_in_the_members {tup : Bool} {ls : List String} {ms : List Member}
    {μ : Store} {S : Ctx} {A : Ty} {a0 : Nat} {sv : Term} (hall : AllOk ms)
    (hheads : HeadsN ls 0 ms) (hlen : ls.length = ms.length)
    (ha0 : nth? μ a0 = some (.record [".f0"] [some sv])) (hsv : Value sv) (hok : StoreOk S μ)
    (ht : HasType S [] (.app (newIntoN tup ls ms) (.loc a0)) A)
    {μ' : Store} {e' : Term} {q : FaultKind}
    (h' : Steps μ (.app (newIntoN tup ls ms) (.loc a0)) μ' e') (hq : Fault q μ' e') :
    ForeignFault μ.length q :=
  (newIntoN_stops hall hheads hlen ha0 hsv hok ht h' hq.stuck).1 q hq

/-! ## Records inside records, to any depth -/

/--
The members of a record as the boot scripts fill them: a member that is
written a value, or a member that is a record with members of its own, filled
in place by a chain for them (`tup`: by name, in order as a tuple's are, or in
order from a source with more members than the tuple has).
-/
inductive Tree
  | val (l : String) (E : Term → Term)
  | inl (l : String) (E : Term → Term) (tup : Src) (ils : List String) (ts : List Tree)

mutual
/-- The member, with the chain that fills it and what makes it ready. -/
def Tree.member : Tree → Member
  | .val l E => .val l E
  | .inl l E tup ils ts =>
    .inl l E (intoN tup (Tree.members ts)) ils (initN (Tree.members ts))
      (chainFill ils (Tree.members ts))
def Tree.members : List Tree → List Member
  | [] => []
  | t :: ts => t.member :: Tree.members ts
end

mutual
/-- The code for each value is code around the source, and each chain has a
function for each member of its record, which fills the first member of what
it is handed. -/
def Tree.Ok : Tree → Prop
  | .val _ E => Around E
  | .inl _ E _ ils ts =>
    Around E ∧ HeadsN ils 0 (Tree.members ts) ∧ ils.length = ts.length ∧ Tree.AllOk ts
def Tree.AllOk : List Tree → Prop
  | [] => True
  | t :: ts => t.Ok ∧ Tree.AllOk ts
end

theorem Tree.members_length : ∀ ts : List Tree, (Tree.members ts).length = ts.length
  | [] => by simp [Tree.members]
  | t :: ts => by simp [Tree.members, Tree.members_length ts]

mutual
theorem Tree.member_ok : ∀ t : Tree, t.Ok → t.member.Ok
  | .val l E, h => by
    simp only [Tree.Ok] at h
    simp only [Tree.member, Member.Ok]
    exact h
  | .inl l E tup ils ts, h => by
    simp only [Tree.Ok] at h
    obtain ⟨hE, hheads, hlen, hts⟩ := h
    have hall := Tree.members_ok ts hts
    simp only [Tree.member, Member.Ok]
    exact ⟨hE, intoN_fn tup _ hall, intoN_fills hall hheads, chainFill_local ils hall,
      initN_fn _ hall, initN_inits hall hheads (by rw [Tree.members_length]; exact hlen)⟩
theorem Tree.members_ok : ∀ ts : List Tree, Tree.AllOk ts → HobbesCore.AllOk (Tree.members ts)
  | [], _ => by
    simp only [Tree.members]
    exact fun _ h => by cases h
  | t :: ts, h => by
    simp only [Tree.AllOk] at h
    simp only [Tree.members]
    intro m hm
    cases hm with
    | head => exact Tree.member_ok t h.1
    | tail _ hm => exact Tree.members_ok ts h.2 m hm
end

/--
`convert`, and `readFrom` on a connection, at a record whose members are as
`ts` says. Every run of a call of it that has stopped is at the new record,
with every member written and every member of each record inside it, or is
about to fail in the code for a member's value, which could not reach any of
them.
-/
theorem newIntoN_tree_stops {tup : Bool} {ls : List String} {ts : List Tree} {μ : Store}
    {S : Ctx} {A : Ty} {a0 : Nat} {sv : Term} (hts : Tree.AllOk ts)
    (hheads : HeadsN ls 0 (Tree.members ts)) (hlen : ls.length = ts.length)
    (ha0 : nth? μ a0 = some (.record [".f0"] [some sv])) (hsv : Value sv) (hok : StoreOk S μ)
    (ht : HasType S [] (.app (newIntoN tup ls (Tree.members ts)) (.loc a0)) A)
    {μ' : Store} {e' : Term}
    (h' : Steps μ (.app (newIntoN tup ls (Tree.members ts)) (.loc a0)) μ' e')
    (hstuck : Stuck μ' e') : NestedOrForeign μ.length ls (Tree.members ts) μ' e' :=
  newIntoN_stops (Tree.members_ok ts hts) hheads (by rw [Tree.members_length]; exact hlen)
    ha0 hsv hok ht h' hstuck

/--
What the theorem asks of the members holds of the ones `convert` has from
`{a:{x:short, y:int}, b:int}` to `{a:{x:int, y:long}, b:long}`.
-/
example : Tree.AllOk
    [.inl "a" (fun t => .proj t "a") false ["x", "y"]
       [.val "x" (fun t => .op1 (.conv .s2i) (.proj t "x")),
        .val "y" (fun t => .op1 (.conv .i2l) (.proj t "y"))],
     .val "b" (fun t => .op1 (.conv .i2l) (.proj t "b"))] := by
  simp only [Tree.AllOk, Tree.Ok, Tree.members, Tree.member, HeadsN, Member.label]
  exact ⟨⟨Around.proj "a", ⟨rfl, rfl, trivial⟩, rfl,
      (Around.op1 _).comp (Around.proj "x"), (Around.op1 _).comp (Around.proj "y"), trivial⟩,
    (Around.op1 _).comp (Around.proj "b"), trivial⟩

end HobbesCore
