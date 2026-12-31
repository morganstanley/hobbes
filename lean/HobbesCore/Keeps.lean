/-
A program whose only `unsafeSetLength` are inside functions that are each
shown to leave the arrays they were handed as long as they were, leaves every
array as long as it was.

`HobbesCore/Programs.lean` says of a set of functions `R`, each shown to fill
what it allocates, that a program which allocates only through them never
reads what was not written. This file is the same argument about the length
of arrays. A term is `cutOk R` if the only `unsafeSetLength` it has are
inside functions of `R`. What each function of `R` has to be shown to do is
`Keeps R` (`HobbesCore/CutOk.lean`). Given that of every function of `R`, a
run of a term that is `cutOk R`, to a value, leaves every array that was in
the store as long as it was, with at least the cells written
(`keeps_run`).

A function of `R` whose own code has no `unsafeSetLength` outside functions
of `R` does (`keepsRec_of_body`): every function that fills its array to the
end is one. A function that writes part of a new array and then sets its
length to what it wrote has to be shown to: the array it shortens is its own.
-/
import HobbesCore.Programs

namespace HobbesCore

variable {R : Term → Prop}

/--
`C` puts a term where it is evaluated next, and whether the whole is
`cutOk R` goes with whether the term is.
-/
structure KCtx (R : Term → Prop) (C : Term → Term) : Prop where
  ev : EvalCtx C
  ok : ∀ t t' : Term, (C t).cutOk R = true → t'.cutOk R = true → (C t').cutOk R = true
  sub : ∀ t : Term, (C t).cutOk R = true → t.cutOk R = true

theorem KCtx.id : KCtx R (fun t => t) :=
  ⟨EvalCtx.id, fun _ _ _ h => h, fun _ h => h⟩

theorem KCtx.comp {C D : Term → Term} (hC : KCtx R C) (hD : KCtx R D) :
    KCtx R (fun t => C (D t)) :=
  ⟨hC.ev.comp hD.ev, fun t t' h h' => hC.ok _ _ h (hD.ok t t' (hC.sub _ h) h'),
    fun t h => hD.sub t (hC.sub _ h)⟩

/-- The term is about to call a function of `R`. -/
def CallsK (R : Term → Prop) (e : Term) : Prop :=
  ∃ (C : Term → Term) (F v : Term), KCtx R C ∧ e = C (.app F v) ∧ R F ∧ Value v

theorem wrapK (C : Term → Term) (hC : KCtx R C) {μ μ' : Store} {a a' : Term}
    (ih : a.cutOk R = true → StoreCutOk R μ → (a'.cutOk R = true ∧ StoreCutOk R μ') ∨ CallsK R a)
    (hc : (C a).cutOk R = true) (hμ : StoreCutOk R μ) :
    ((C a').cutOk R = true ∧ StoreCutOk R μ') ∨ CallsK R (C a) := by
  rcases ih (hC.sub _ hc) hμ with ⟨h1, h2⟩ | ⟨D, F, v, hD, rfl, hF, hv⟩
  · exact .inl ⟨hC.ok _ _ hc h1, h2⟩
  · exact .inr ⟨fun t => C (D t), F, v, hC.comp hD, rfl, hF, hv⟩

/--
One step of a term that is `cutOk R`, in a store that holds only such terms,
leaves a term and a store of the kind, unless the step is a call of a
function of `R`.
-/
theorem Step.cutOk (hR : ClosedTerms R) {μ μ' : Store} {e e' : Term} (hs : Step μ e μ' e') :
    e.cutOk R = true → StoreCutOk R μ → (e'.cutOk R = true ∧ StoreCutOk R μ') ∨ CallsK R e := by
  induction hs with
  | op1Eval _ => intro _ hμ; exact .inl ⟨rfl, hμ⟩
  | op2Eval _ => intro _ hμ; exact .inl ⟨rfl, hμ⟩
  | iteTrue => intro hc hμ; simp [Term.cutOk] at hc; exact .inl ⟨hc.1, hμ⟩
  | iteFalse => intro hc hμ; simp [Term.cutOk] at hc; exact .inl ⟨hc.2, hμ⟩
  | beta _ =>
    intro hc hμ; simp [Term.cutOk] at hc
    exact .inl ⟨cutOk_subst0 hR hc.1 hc.2, hμ⟩
  | @betaFix b v hv =>
    intro hc hμ
    by_cases hF : R (.fixfn b)
    · exact .inr ⟨fun t => t, _, _, KCtx.id, rfl, hF, hv⟩
    · simp [Term.cutOk, hF] at hc
      refine .inl ⟨cutOk_subst hR _ _ (fun x => ?_) hc.1, hμ⟩
      match x with
      | 0 => exact hc.2
      | 1 => show (Term.fixfn b).cutOk R = true; simp [Term.cutOk, hc.1]
      | n + 2 => rfl
  | letV _ =>
    intro hc hμ; simp [Term.cutOk] at hc
    exact .inl ⟨cutOk_subst0 hR hc.2 hc.1, hμ⟩
  | mkRecNil => intro _ hμ; exact .inl ⟨rfl, hμ.alloc rfl⟩
  | mkRecCons _ _ hr hcp =>
    intro hc hμ; simp [Term.cutOk] at hc
    have hcs := fun k => cellsCutOk_drop _ k (hμ _ _ hr)
    obtain ⟨h1, h2⟩ := hcp.cutOk hμ (by simp [cellsCutOk, hc, hcs])
    exact .inl ⟨rfl, h1.alloc h2⟩
  | mkArgCons _ _ hr =>
    intro hc hμ; simp [Term.cutOk] at hc
    have hcs := fun k => cellsCutOk_drop _ k (hμ _ _ hr)
    exact .inl ⟨rfl, hμ.alloc (by simp [cellsCutOk, Obj.cutOk, hc, hcs])⟩
  | projRead _ hr _ hk => intro _ hμ; exact .inl ⟨cellsCutOk_nth _ _ _ (hμ _ _ hr) hk, hμ⟩
  | projWrite _ _ _ _ _ hcp =>
    intro hc hμ; simp [Term.cutOk] at hc
    obtain ⟨h1, h2⟩ := hcp.cutOk hμ (by simp [cellsCutOk, hc])
    exact .inl ⟨rfl, h1.setCell h2⟩
  | mkInj _ hcp =>
    intro hc hμ; simp [Term.cutOk] at hc
    obtain ⟨h1, h2⟩ := hcp.cutOk hμ (by simp [cellsCutOk, hc])
    exact .inl ⟨rfl, h1.alloc (by simpa [cellsCutOk, Obj.cutOk] using h2)⟩
  | caseHere hp =>
    intro hc hμ; simp [Term.cutOk] at hc
    exact .inl ⟨cutOk_subst0 hR hc.1 (hμ _ _ hp), hμ⟩
  | caseThere _ _ =>
    intro hc hμ; simp [Term.cutOk] at hc
    exact .inl ⟨cutOk_subst0 hR hc.2 rfl, hμ⟩
  | mkNil => intro _ hμ; exact .inl ⟨rfl, hμ.alloc rfl⟩
  | mkCons _ hl hcp =>
    intro hc hμ; simp [Term.cutOk] at hc
    have hcs := hμ _ _ hl
    obtain ⟨h1, h2⟩ := hcp.cutOk hμ (by simpa [cellsCutOk, Obj.cutOk, hc] using hcs)
    exact .inl ⟨rfl, h1.alloc h2⟩
  | newArray _ => intro _ hμ; exact .inl ⟨rfl, hμ.alloc (cellsCutOk_replicate _)⟩
  | newArrayZ _ => intro _ hμ; exact .inl ⟨rfl, hμ.alloc (cellsCutOk_replicate_lit _ _)⟩
  | cell hcs _ hk => intro _ hμ; exact .inl ⟨cellsCutOk_nth _ _ _ (hμ _ _ hcs) hk, hμ⟩
  | cellNew _ _ _ =>
    intro _ hμ; exact .inl ⟨rfl, (hμ.alloc (o := .record _ _) (cellsCutOk_replicate _)).setCell rfl⟩
  | read hcs _ hk => intro _ hμ; exact .inl ⟨cellsCutOk_nth _ _ _ (hμ _ _ hcs) hk, hμ⟩
  | length _ => intro _ hμ; exact .inl ⟨rfl, hμ⟩
  | write _ _ _ _ hcp =>
    intro hc hμ; simp [Term.cutOk] at hc
    obtain ⟨h1, h2⟩ := hcp.cutOk hμ (by simp [cellsCutOk, hc])
    exact .inl ⟨rfl, h1.setCell h2⟩
  | newFarray => intro _ hμ; exact .inl ⟨rfl, hμ.alloc (cellsCutOk_replicate _)⟩
  | newFarrayZ => intro _ hμ; exact .inl ⟨rfl, hμ.alloc (cellsCutOk_replicate_lit _ _)⟩
  | newRecord => intro _ hμ; exact .inl ⟨rfl, hμ.alloc (cellsCutOk_replicate _)⟩
  | fread hcs _ hk => intro _ hμ; exact .inl ⟨cellsCutOk_nth _ _ _ (hμ _ _ hcs) hk, hμ⟩
  | flength _ => intro _ hμ; exact .inl ⟨rfl, hμ⟩
  | fcopy _ _ _ _ _ => intro _ hμ; exact .inl ⟨copyTm_cutOk _ _ _ _, hμ⟩
  | fwrite _ _ _ _ hcp =>
    intro hc hμ; simp [Term.cutOk] at hc
    obtain ⟨h1, h2⟩ := hcp.cutOk hμ (by simp [cellsCutOk, hc])
    exact .inl ⟨rfl, h1.setCell h2⟩
  | cut _ _ _ => intro hc; simp [Term.cutOk] at hc
  | acutA _ _ => intro hc; simp [Term.cutOk] at hc
  | acutN _ _ _ => intro hc; simp [Term.cutOk] at hc
  | unrollRoll _ => intro hc hμ; simp [Term.cutOk] at hc; exact .inl ⟨hc, hμ⟩
  | vliftV _ => intro hc hμ; simp [Term.cutOk] at hc; exact .inl ⟨hc, hμ⟩
  | unpackPack _ =>
    intro hc hμ; simp [Term.cutOk] at hc
    exact .inl ⟨cutOk_subst0 hR hc.2 hc.1, hμ⟩
  | @anew _ _ _ _ ih =>
    intro hc hμ
    exact wrapK (fun t => .anew t)
      ⟨⟨.anew, .anew, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @anewz _ p _ _ _ ih =>
    intro hc hμ
    exact wrapK (fun t => .anewz p t)
      ⟨⟨.anewz, .anewz, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @acellL _ k ls _ _ i _ ih =>
    intro hc hμ
    exact wrapK (fun t => .acell k ls t i)
      ⟨⟨.acellL, .acellL, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @acellR _ k ls a _ _ ha _ ih =>
    intro hc hμ
    exact wrapK (fun t => .acell k ls a t)
      ⟨⟨(.acellR ha), (.acellR ha), fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @op1 _ o _ _ _ ih =>
    intro hc hμ
    exact wrapK (fun t => .op1 o t)
      ⟨⟨.op1, .op1, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @op2L _ o _ _ b _ ih =>
    intro hc hμ
    exact wrapK (fun t => .op2 o t b)
      ⟨⟨.op2L, .op2L, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @op2R _ o a _ _ ha _ ih =>
    intro hc hμ
    exact wrapK (fun t => .op2 o a t)
      ⟨⟨(.op2R ha), (.op2R ha), fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @ite _ _ _ t e _ ih =>
    intro hc hμ
    exact wrapK (fun x => .ite x t e)
      ⟨⟨.ite, .ite, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @appL _ _ _ a _ ih =>
    intro hc hμ
    exact wrapK (fun t => .app t a)
      ⟨⟨.appL, .appL, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @appR _ f _ _ hf _ ih =>
    intro hc hμ
    exact wrapK (fun t => .app f t)
      ⟨⟨(.appR hf), (.appR hf), fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @let_ _ _ _ b _ ih =>
    intro hc hμ
    exact wrapK (fun t => .let_ t b)
      ⟨⟨.let_, .let_, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @recConsL _ l _ _ r _ ih =>
    intro hc hμ
    exact wrapK (fun t => .recCons l t r)
      ⟨⟨.recConsL, .recConsL, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @recConsR _ l e _ _ he _ ih =>
    intro hc hμ
    exact wrapK (fun t => .recCons l e t)
      ⟨⟨(.recConsR he), (.recConsR he), fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @argConsL _ l _ _ r _ ih =>
    intro hc hμ
    exact wrapK (fun t => .argCons l t r)
      ⟨⟨.argConsL, .argConsL, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @argConsR _ l e _ _ he _ ih =>
    intro hc hμ
    exact wrapK (fun t => .argCons l e t)
      ⟨⟨(.argConsR he), (.argConsR he), fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @proj _ _ _ l _ ih =>
    intro hc hμ
    exact wrapK (fun t => .proj t l)
      ⟨⟨.proj, .proj, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @rsetE _ _ _ l v _ ih =>
    intro hc hμ
    exact wrapK (fun t => .rset t l v)
      ⟨⟨.rsetE, .rsetE, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @rsetV _ e l _ _ he _ ih =>
    intro hc hμ
    exact wrapK (fun t => .rset e l t)
      ⟨⟨(.rsetV he), (.rsetV he), fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @inj _ l _ _ _ ih =>
    intro hc hμ
    exact wrapK (fun t => .inj l t)
      ⟨⟨.inj, .inj, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @vcase _ _ _ l b r _ ih =>
    intro hc hμ
    exact wrapK (fun t => .vcase t l b r)
      ⟨⟨.vcase, .vcase, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @absurd _ _ _ _ ih =>
    intro hc hμ
    exact wrapK (fun t => .absurd t)
      ⟨⟨.absurd, .absurd, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @arrConsL _ _ _ a _ ih =>
    intro hc hμ
    exact wrapK (fun t => .arrCons t a)
      ⟨⟨.arrConsL, .arrConsL, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @arrConsR _ e _ _ he _ ih =>
    intro hc hμ
    exact wrapK (fun t => .arrCons e t)
      ⟨⟨(.arrConsR he), (.arrConsR he), fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @aidxL _ k _ _ i _ ih =>
    intro hc hμ
    exact wrapK (fun t => .aidx k t i)
      ⟨⟨.aidxL, .aidxL, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @aidxR _ k a _ _ ha _ ih =>
    intro hc hμ
    exact wrapK (fun t => .aidx k a t)
      ⟨⟨(.aidxR ha), (.aidxR ha), fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @alen _ _ _ _ ih =>
    intro hc hμ
    exact wrapK (fun t => .alen t)
      ⟨⟨.alen, .alen, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @asetA _ k _ _ i v _ ih =>
    intro hc hμ
    exact wrapK (fun t => .aset k t i v)
      ⟨⟨.asetA, .asetA, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @asetI _ k a _ _ v ha _ ih =>
    intro hc hμ
    exact wrapK (fun t => .aset k a t v)
      ⟨⟨(.asetI ha), (.asetI ha), fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @asetV _ k a i _ _ ha hi _ ih =>
    intro hc hμ
    exact wrapK (fun t => .aset k a i t)
      ⟨⟨(.asetV ha hi), (.asetV ha hi), fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @fidxL _ k _ _ i _ ih =>
    intro hc hμ
    exact wrapK (fun t => .fidx k t i)
      ⟨⟨.fidxL, .fidxL, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @fidxR _ k a _ _ ha _ ih =>
    intro hc hμ
    exact wrapK (fun t => .fidx k a t)
      ⟨⟨(.fidxR ha), (.fidxR ha), fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @flen _ _ _ _ ih =>
    intro hc hμ
    exact wrapK (fun t => .flen t)
      ⟨⟨.flen, .flen, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @fsetA _ k _ _ i v _ ih =>
    intro hc hμ
    exact wrapK (fun t => .fset k t i v)
      ⟨⟨.fsetA, .fsetA, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @fsetI _ k a _ _ v ha _ ih =>
    intro hc hμ
    exact wrapK (fun t => .fset k a t v)
      ⟨⟨(.fsetI ha), (.fsetI ha), fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @fsetV _ k a i _ _ ha hi _ ih =>
    intro hc hμ
    exact wrapK (fun t => .fset k a i t)
      ⟨⟨(.fsetV ha hi), (.fsetV ha hi), fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @fcopyA _ k _ _ s n _ ih =>
    intro hc hμ
    exact wrapK (fun t => .fcopy k t s n)
      ⟨⟨.fcopyA, .fcopyA, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @fcopyS _ k a _ _ n ha _ ih =>
    intro hc hμ
    exact wrapK (fun t => .fcopy k a t n)
      ⟨⟨(.fcopyS ha), (.fcopyS ha), fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @fcopyN _ k a s _ _ ha hs _ ih =>
    intro hc hμ
    exact wrapK (fun t => .fcopy k a s t)
      ⟨⟨(.fcopyN ha hs), (.fcopyN ha hs), fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @roll _ _ _ _ ih =>
    intro hc hμ
    exact wrapK (fun t => .roll t)
      ⟨⟨.roll, .roll, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @unroll _ _ _ _ ih =>
    intro hc hμ
    exact wrapK (fun t => .unroll t)
      ⟨⟨.unroll, .unroll, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @vlift _ _ _ _ ih =>
    intro hc hμ
    exact wrapK (fun t => .vlift t)
      ⟨⟨.vlift, .vlift, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @rtail _ _ _ _ ih =>
    intro hc hμ
    exact wrapK (fun t => .rtail t)
      ⟨⟨.rtail, .rtail, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @pack _ _ _ _ ih =>
    intro hc hμ
    exact wrapK (fun t => .pack t)
      ⟨⟨.pack, .pack, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ
  | @unpack _ _ _ b _ ih =>
    intro hc hμ
    exact wrapK (fun t => .unpack t b)
      ⟨⟨.unpack, .unpack, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ _ h h' => by simp_all [Term.cutOk],
        fun _ h => by simp_all [Term.cutOk]⟩ ih hc hμ

/-!
## Runs of a known length
-/

/-!
## What each function has to be shown to do, by the length of the run
-/

/-- `Keeps` of the runs of at most `n` steps. -/
def KeepsN (R : Term → Prop) (n : Nat) (F : Term) : Prop :=
  ∀ (μ : Store) (v : Term) (S : Ctx) (A : Ty), StoreCutOk R μ → v.cutOk R = true → Value v →
    StoreOk S μ → HasType S [] (.app F v) A →
    ∀ (k : Nat) (μ' : Store) (w : Term), k ≤ n → StepsN k μ (.app F v) μ' w → Value w →
      Kept μ μ' ∧ w.cutOk R = true ∧ StoreCutOk R μ'

theorem Keeps.upTo {F : Term} (h : Keeps R F) (n : Nat) : KeepsN R n F :=
  fun μ v S A h1 h2 h3 h4 h5 _ μ' w _ hs hw => h μ v S A h1 h2 h3 h4 h5 μ' w hs.steps hw

theorem KeepsN.all {F : Term} (h : ∀ n, KeepsN R n F) : Keeps R F := by
  intro μ v S A h1 h2 h3 h4 h5 μ' w hs hw
  obtain ⟨k, hk⟩ := hs.counted
  exact h k μ v S A h1 h2 h3 h4 h5 k μ' w (Nat.le_refl _) hk hw

theorem KeepsN.mono {F : Term} {m n : Nat} (hmn : m ≤ n) (h : KeepsN R n F) : KeepsN R m F :=
  fun μ v S A h1 h2 h3 h4 h5 k μ' w hk hs hw =>
    h μ v S A h1 h2 h3 h4 h5 k μ' w (Nat.le_trans hk hmn) hs hw

/--
What is shown of one function may use that every function of `R` does the
same in fewer steps: a function that calls one it was handed, or itself.
-/
def KeepsRec (R : Term → Prop) (F : Term) : Prop :=
  ∀ n, (∀ m, m < n → ∀ G, R G → KeepsN R m G) → KeepsN R n F

/-- So it is enough to show each function of `R` to be `KeepsRec`. -/
theorem keeps_of_rec (hF : ∀ F, R F → KeepsRec R F) : ∀ F, R F → Keeps R F := by
  have key : ∀ n F, R F → KeepsN R n F := by
    intro n
    induction n using Nat.strongRecOn with
    | _ n ih => exact fun F h => hF F h n ih
  exact fun F h => KeepsN.all (fun n => key n F h)

/-!
## A run, a step at a time
-/

/--
A call of a function of `R` that has not come back: the term is what the
call has run to, `t`, inside what was around the call. Where the call was
made the term was `cutOk R`, the store held only such terms, and every array
of the store the run began with, `μ0`, was as long as it was. The call was
made at most `n` steps ago.
-/
structure InCallK (R : Term → Prop) (μ0 : Store) (n : Nat) (μ : Store) (e : Term) : Prop where
  intro ::
  run : ∃ (C : Term → Term) (F v t : Term) (μ1 : Store) (S1 : Ctx) (A1 : Ty) (k : Nat),
    KCtx R C ∧ R F ∧ Value v ∧ (C (.app F v)).cutOk R = true ∧ StoreCutOk R μ1 ∧ Kept μ0 μ1 ∧
    StoreOk S1 μ1 ∧ HasType S1 [] (C (.app F v)) A1 ∧ k ≤ n ∧ StepsN k μ1 (.app F v) μ t ∧
    e = C t ∧ ¬ Value t

/-- Where a run of a term that is `cutOk R` has got to, after at most `n` steps. -/
def InvK (R : Term → Prop) (μ0 : Store) (n : Nat) (μ : Store) (e : Term) : Prop :=
  (e.cutOk R = true ∧ StoreCutOk R μ ∧ Kept μ0 μ) ∨ InCallK R μ0 n μ e

variable {n : Nat} {μ0 : Store}

/-- A step of a term that is in a call. -/
theorem InCallK.step (hK : ∀ F, R F → KeepsN R (n + 1) F) {μ μ' : Store} {e e' : Term}
    {S : Ctx} {A : Ty} (h : InCallK R μ0 n μ e) (hok : StoreOk S μ) (ht : HasType S [] e A)
    (hs : Step μ e μ' e') : InvK R μ0 (n + 1) μ' e' := by
  obtain ⟨C, F, v, t, μ1, S1, A1, k, hC, hRF, hv, hce, hμ1, hk01, hok1, ht1, hk, hrun, rfl,
    hnv⟩ := h.run
  obtain ⟨B, htB⟩ := hC.ev.typed ht
  rcases progress hok htB with hval | ⟨μ2, t2, hst⟩ | ⟨q, hq⟩
  · exact (hnv hval).elim
  · obtain ⟨rfl, rfl⟩ := (hC.ev.step hst).det hs
    have hrun2 := hrun.snoc hst
    by_cases hv2 : Value t2
    · obtain ⟨B1, htB1⟩ := hC.ev.typed ht1
      have hcall := hC.sub _ hce
      simp only [Term.cutOk, Bool.and_eq_true] at hcall
      obtain ⟨h1, h2, h3⟩ := hK F hRF μ1 v S1 B1 hμ1 hcall.2 hv hok1 htB1 _ _ _
        (Nat.succ_le_succ hk) hrun2 hv2
      exact .inl ⟨hC.ok _ _ hce h2, h3, hk01.trans h1⟩
    · exact .inr ⟨C, F, v, t2, μ1, S1, A1, k + 1, hC, hRF, hv, hce, hμ1, hk01, hok1, ht1,
        Nat.succ_le_succ hk, hrun2, rfl, hv2⟩
  · exact ((hC.ev.fault hq).no_step hs).elim

/-- A step of a run. -/
theorem InvK.step (hR : ClosedTerms R) (hK : ∀ F, R F → KeepsN R (n + 1) F) {μ μ' : Store}
    {e e' : Term} {S : Ctx} {A : Ty} (h : InvK R μ0 n μ e) (hok : StoreOk S μ)
    (ht : HasType S [] e A) (hs : Step μ e μ' e') : InvK R μ0 (n + 1) μ' e' := by
  rcases h with ⟨he, hμ, hk0⟩ | h
  · rcases hs.cutOk hR he hμ with ⟨h1, h2⟩ | ⟨C, F, v, hC, rfl, hRF, hv⟩
    · rcases hs.kept_or_cut R with hk | hk
      · exact .inl ⟨h1, h2, hk0.trans hk⟩
      · rw [he] at hk; cases hk
    · exact InCallK.step hK ⟨C, F, v, _, μ, S, A, 0, hC, hRF, hv, he, hμ, hk0, hok, ht,
        Nat.zero_le _, .refl, rfl, fun h => by cases h⟩ hok ht hs
  · exact h.step hK hok ht hs

/-- Where a run has come to a value, it is not in a call. -/
theorem InvK.value {μ : Store} {e : Term} {S : Ctx} {A : Ty} (h : InvK R μ0 n μ e)
    (hok : StoreOk S μ) (ht : HasType S [] e A) (hv : Value e) :
    e.cutOk R = true ∧ StoreCutOk R μ ∧ Kept μ0 μ := by
  rcases h with h | h
  · exact h
  · obtain ⟨C, F, v, t, μ1, S1, A1, k, hC, hRF, hv1, hce, hμ1, hk01, hok1, ht1, hk, hrun,
      rfl, hnv⟩ := h.run
    obtain ⟨B, htB⟩ := hC.ev.typed ht
    rcases progress hok htB with hval | ⟨μ2, t2, hst⟩ | ⟨q, hq0⟩
    · exact (hnv hval).elim
    · exact (hv.no_step (hC.ev.step hst)).elim
    · exact (hv.no_fault (hC.ev.fault hq0)).elim

theorem InvK.steps (hR : ClosedTerms R) (hK : ∀ F, R F → KeepsN R n F) {k : Nat}
    {μ μ' : Store} {e e' : Term} (hs : StepsN k μ e μ' e') :
    ∀ {j : Nat} {S : Ctx} {A : Ty}, j + k ≤ n → InvK R μ0 j μ e → StoreOk S μ →
      HasType S [] e A → ∃ S', InvK R μ0 (j + k) μ' e' ∧ StoreOk S' μ' ∧ HasType S' [] e' A := by
  induction hs with
  | refl => intro j S A _ h hok ht; exact ⟨S, h, hok, ht⟩
  | @step k' _ _ _ _ _ _ h _ ih =>
    intro j S A hj hi hok ht
    obtain ⟨X, hok', ht'⟩ := preservation h hok ht
    have hstep := hi.step hR (fun F hRF => (hK F hRF).mono (by omega)) hok ht h
    have he : j + 1 + k' = j + (k' + 1) := by omega
    exact he ▸ ih (by omega) hstep hok' ht'

/--
A run of at most `n` steps, of a term that is `cutOk R`, to a value: every
array that was in the store is still there, as long, with at least the cells
written.
-/
theorem keeps_runN (hR : ClosedTerms R) (hK : ∀ F, R F → KeepsN R n F) {k : Nat}
    {μ μ' : Store} {e e' : Term} {S : Ctx} {A : Ty} (hs : StepsN k μ e μ' e') (hk : k ≤ n)
    (hok : StoreOk S μ) (ht : HasType S [] e A) (he : e.cutOk R = true) (hμ : StoreCutOk R μ)
    (hv : Value e') : Kept μ μ' ∧ e'.cutOk R = true ∧ StoreCutOk R μ' := by
  obtain ⟨S', hi, hok', ht'⟩ :=
    InvK.steps hR hK hs (j := 0) (by omega) (.inl ⟨he, hμ, .refl μ⟩) hok ht
  obtain ⟨h1, h2, h3⟩ := hi.value hok' ht' hv
  exact ⟨h3, h1, h2⟩

/-- The same of any run, given `Keeps` of every function of `R`. -/
theorem keeps_run (hR : ClosedTerms R) (hK : ∀ F, R F → Keeps R F) {μ μ' : Store}
    {e e' : Term} {S : Ctx} {A : Ty} (hs : Steps μ e μ' e') (hok : StoreOk S μ)
    (ht : HasType S [] e A) (he : e.cutOk R = true) (hμ : StoreCutOk R μ) (hv : Value e') :
    Kept μ μ' ∧ e'.cutOk R = true ∧ StoreCutOk R μ' := by
  obtain ⟨k, hk⟩ := hs.counted
  exact keeps_runN hR (fun F h => (hK F h).upTo k) hk (Nat.le_refl _) hok ht he hμ hv

/--
A function whose own code has no `unsafeSetLength` outside the functions of
`R` keeps the arrays it was handed, given that the functions of `R` do.
-/
theorem keepsRec_of_body (hR : ClosedTerms R) {b : Term} (hb : b.cutOk R = true) :
    KeepsRec R (.fixfn b) := by
  intro n ih μ v S A hμ hv hval hok ht k μ' w hk hs hw
  cases hs with
  | refl => cases hw
  | @step k' _ _ _ _ _ _ h rest =>
    obtain ⟨X, hok', ht'⟩ := preservation h hok ht
    obtain ⟨rfl, rfl⟩ := (Step.betaFix hval).det h
    refine keeps_runN hR (n := k') (fun F hF => ih k' (by omega) F hF) rest (Nat.le_refl _)
      hok' ht' (cutOk_subst hR _ _ (fun x => ?_) hb) hμ hw
    match x with
    | 0 => exact hv
    | 1 => show (Term.fixfn b).cutOk R = true; simp [Term.cutOk, hb]
    | n + 2 => rfl

/--
A call that has come back, of a term that is `Ok R`, where everything in the
store was written but for the arrays being filled: every array is as long as
it was. What a loop that sizes its new array by its source, and reads the
source's length again each time round, needs of the function it was handed.
-/
theorem ok_kept (hR : ClosedFns R) {T : Nat → Prop} {μ μ' : Store} {t w : Term} {S : Ctx}
    {A : Ty} (hs : Steps μ t μ' w) (hw : Value w) (he : t.Ok R) (hμ : SoundM R T μ)
    (hok : StoreOk S μ) (ht : HasType S [] t A) : Kept μ μ' :=
  (keeps_run hR.terms (fun F h => (hR F h).2.2.1) hs hok ht (Term.Ok.cutOk hR.cuts t he)
    (hμ.cutOk hR.cuts) hw).1

end HobbesCore
