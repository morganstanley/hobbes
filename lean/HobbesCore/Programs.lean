/-
Programs that allocate only through functions that are proved to fill what
they allocate.

`HobbesCore/Safe.lean` is about programs with no `newArray` and no `newPrim`
in them at all. The functions of the boot scripts that allocate are each
proved, in `HobbesCore/Fill*.lean`, to write every cell of their array before
anything reads one, but each on its own: nothing there says that a program
which calls several of them, with its own code in between, never reads what
was not written. This file says it.

A set of functions `R` is given (the registry). A term is `Ok R` if the only
`newArray`, `newPrim` it has are inside a function of `R`. What each function
of `R` has to be shown to do is `FillsOwn R`: called in a store where everything
is written, it is never about to read what was not written, and if it comes
back, everything in the store is written again. Given that of every function
of `R`, a program that is `Ok R` never reads what was not written
(`ok_never_unwritten`).

The proof follows a run a step at a time. A step of a term that is `Ok R`
leaves one, with everything in the store still written, unless the step is a
call of a function of `R` (`Step.ok`). From there until that call comes back
the term is the call's own run inside what was around it, and `FillsOwn R` is
about that run.

All of it is stated for a store that may also hold arrays that are being
filled (`SoundM`), at addresses that neither the term nor anything written
names (`Term.Clean`, `Framed`). For a whole program there are none. It is
what a function that calls one it was handed needs of that call: the array it
is filling is there, part written, while the function it called runs.

`HobbesCore/Registry.lean` has the functions that are shown to be `FillsOwn R`.
-/
import HobbesCore.Foreign

namespace HobbesCore

variable {R : Term → Prop} {T : Nat → Prop}

/--
Where everything in the store is written but the arrays that are being
filled, a term that names none of those is not about to read what was not
written.
-/
theorem sound_no_unwritten {q : FaultKind} {μ : Store} {e : Term} (h : Fault q μ e) :
    e.Clean T → SoundM R T μ → q ≠ .unwritten := by
  induction h with
  | @readIndex _ k _ _ _ _ _ => intro _ _; cases k <;> simp [Bounds.fault]
  | @writeIndex _ k _ _ _ _ _ _ _ => intro _ _; cases k <;> simp [Bounds.fault]
  | @freadIndex _ k _ _ _ _ _ => intro _ _; cases k <;> simp [Bounds.fault]
  | @fwriteIndex _ k _ _ _ _ _ _ _ => intro _ _; cases k <;> simp [Bounds.fault]
  | @fcopyCount _ k _ _ _ _ _ _ _ _ => intro _ _; cases k <;> simp [Bounds.fault]
  | readUnwritten hl _ hk =>
    intro hc hμ; exact (cellsOk_no_blank _ _ (hμ.ok_of hl hc.1) hk).elim
  | freadUnwritten hl _ hk =>
    intro _ hμ; exact (cellsOk_no_blank _ _ (hμ.ok_rec hl (fun _ h => by cases h)) hk).elim
  | projUnwritten _ hl _ hk =>
    intro _ hμ; exact (cellsOk_no_blank _ _ (hμ.ok_rec hl (fun _ h => by cases h)) hk).elim
  | newNegative _ => intro _ _; simp
  | newNegativeZ _ => intro _ _; simp
  | @cellIndex _ k _ _ _ _ _ _ => intro _ _; cases k <;> simp [Bounds.fault]
  | consFull _ _ _ => intro _ _; simp
  | op2Undefined _ => intro _ _; simp
  | _ => intro hc hμ; simp only [Term.Clean] at hc; simp_all

/-!
## Where a term is evaluated next
-/

/--
`C` puts a term where it is evaluated next, and with a term that is `Ok R`
there the whole is `Ok R`.
-/
structure GCtx (R : Term → Prop) (C : Term → Term) : Prop where
  ev : EvalCtx C
  ok : ∀ t' : Term, t'.Ok R → (C t').Ok R
  clean : ∀ (T : Nat → Prop) (t : Term), (C t).Clean T → t.Clean T

theorem GCtx.id : GCtx R (fun t => t) :=
  ⟨EvalCtx.id, fun _ h => h, fun _ _ h => h⟩

theorem GCtx.comp {C D : Term → Term} (hC : GCtx R C) (hD : GCtx R D) :
    GCtx R (fun t => C (D t)) :=
  ⟨hC.ev.comp hD.ev, fun t' h' => hC.ok _ (hD.ok t' h'),
    fun T t h => hD.clean T t (hC.clean T _ h)⟩

/--
Where the registry is entered: a call of one of its functions, with a value
that is `Ok R`, or a call that is itself in it.
-/
def Enters (R : Term → Prop) (c : Term) : Prop :=
  (∃ F v, c = .app F v ∧ R F ∧ Value v ∧ v.Ok R) ∨ (∃ f a, c = .app f a ∧ R (.app f a))

theorem Enters.not_value {c : Term} (h : Enters R c) : ¬ Value c := by
  rcases h with ⟨_, _, rfl, _⟩ | ⟨_, _, rfl, _⟩ <;> exact fun h => by cases h

/-- The term is about to enter the registry. -/
def Calls (R : Term → Prop) (e : Term) : Prop :=
  ∃ (C : Term → Term) (c : Term), GCtx R C ∧ e = C c ∧ Enters R c

theorem wrap (C : Term → Term) (hC : GCtx R C) {μ μ' : Store} {a a' : Term}
    (ih : a.Ok R → a.Clean T → SoundM R T μ → (a'.Ok R ∧ SoundM R T μ') ∨ Calls R a)
    (ha : a.Ok R) (hcl : (C a).Clean T) (hμ : SoundM R T μ) :
    ((C a').Ok R ∧ SoundM R T μ') ∨ Calls R (C a) := by
  rcases ih ha (hC.clean T _ hcl) hμ with ⟨h1, h2⟩ | ⟨D, c, hD, rfl, hc⟩
  · exact .inl ⟨hC.ok _ h1, h2⟩
  · exact .inr ⟨fun t => C (D t), c, hC.comp hD, rfl, hc⟩

/--
One step of a term that is `Ok R`, where everything in the store is written,
leaves a term that is `Ok R` and a store where everything is written, unless
the step is a call of a function of the registry, or of a call that is in
the registry.
-/
theorem Step.ok (hR : ClosedFns R) {μ μ' : Store} {e e' : Term} (hs : Step μ e μ' e') :
    e.Ok R → e.Clean T → SoundM R T μ → (e'.Ok R ∧ SoundM R T μ') ∨ Calls R e := by
  induction hs with
  | op1Eval _ => intro _ _ hμ; exact .inl ⟨trivial, hμ⟩
  | op2Eval _ => intro _ _ hμ; exact .inl ⟨trivial, hμ⟩
  | iteTrue => intro hc hcl hμ; exact .inl ⟨hc.2.1, hμ⟩
  | iteFalse => intro hc hcl hμ; exact .inl ⟨hc.2.2, hμ⟩
  | beta _ =>
    intro hc hcl hμ
    rcases hc with hc | hc
    · exact .inl ⟨Term.Ok.subst0 hR.terms hc.1 hc.2, hμ⟩
    · exact .inr ⟨fun t => t, _, GCtx.id, rfl, .inr ⟨_, _, rfl, hc⟩⟩
  | betaFix hv =>
    intro hc hcl hμ
    rcases hc with hc | hc
    · rcases hc.1 with hF | hb
      · exact .inr ⟨fun t => t, _, GCtx.id, rfl, .inl ⟨_, _, rfl, hF, hv, hc.2⟩⟩
      · refine .inl ⟨Term.Ok.subst hR.terms _ _ (fun x => ?_) hb, hμ⟩
        match x with
        | 0 => exact hc.2
        | 1 => exact .inr hb
        | n + 2 => trivial
    · exact .inr ⟨fun t => t, _, GCtx.id, rfl, .inr ⟨_, _, rfl, hc⟩⟩
  | letV _ => intro hc hcl hμ; exact .inl ⟨Term.Ok.subst0 hR.terms hc.2 hc.1, hμ⟩
  | mkRecNil => intro _ _ hμ; exact .inl ⟨trivial, hμ.alloc trivial⟩
  | mkRecCons _ _ hr hcp =>
    intro hc hcl hμ
    have hcs := fun k => cellsOk_drop _ k (hμ.ok_rec hr (fun _ h => by cases h))
    obtain ⟨h1, h2⟩ := hcp.ok hμ ⟨hc.1, hcs _⟩
    exact .inl ⟨trivial, h1.alloc h2⟩
  | mkArgCons _ _ hr =>
    intro hc hcl hμ
    have hcs := fun k => cellsOk_drop _ k (hμ.ok_rec hr (fun _ h => by cases h))
    exact .inl ⟨trivial, hμ.alloc ⟨hc.1, hcs _⟩⟩
  | projRead _ hr _ hk =>
    intro _ _ hμ
    exact .inl ⟨cellsOk_nth _ _ _ (hμ.ok_rec hr (fun _ h => by cases h)) hk, hμ⟩
  | projWrite _ _ _ _ _ hcp =>
    intro hc hcl hμ
    obtain ⟨h1, h2⟩ := hcp.ok hμ ⟨hc.2, trivial⟩
    exact .inl ⟨trivial, h1.setCell h2⟩
  | mkInj _ hcp =>
    intro hc hcl hμ
    obtain ⟨h1, h2⟩ := hcp.ok hμ ⟨hc, trivial⟩
    exact .inl ⟨trivial, h1.alloc h2.1⟩
  | caseHere hp =>
    intro hc hcl hμ
    exact .inl ⟨Term.Ok.subst0 hR.terms hc.2.1 (hμ.ok_rec hp (fun _ h => by cases h)), hμ⟩
  | caseThere _ _ => intro hc hcl hμ; exact .inl ⟨Term.Ok.subst0 hR.terms hc.2.2 trivial, hμ⟩
  | mkNil => intro _ _ hμ; exact .inl ⟨trivial, hμ.alloc trivial⟩
  | mkCons _ hl hcp =>
    intro hc hcl hμ
    have hcs := hμ.ok_of hl hcl.2
    obtain ⟨h1, h2⟩ := hcp.ok hμ ⟨hc.1, hcs⟩
    exact .inl ⟨trivial, h1.alloc h2⟩
  | newArray _ => intro hc _ _; exact hc.elim
  | newArrayZ _ => intro _ _ hμ; exact .inl ⟨trivial, hμ.alloc (cellsOk_replicate_lit _ _)⟩
  | cell hcs _ hk => intro _ _ hμ; exact .inl ⟨hμ.cell_ok hcs hk, hμ⟩
  | cellNew hl _ hk =>
    intro _ hcl hμ; exact (cellsOk_no_blank _ _ (hμ.ok_of hl hcl.1) hk).elim
  | read hcs _ hk => intro _ _ hμ; exact .inl ⟨hμ.cell_ok hcs hk, hμ⟩
  | length _ => intro _ _ hμ; exact .inl ⟨trivial, hμ⟩
  | write _ _ _ _ hcp =>
    intro hc hcl hμ
    obtain ⟨h1, h2⟩ := hcp.ok hμ ⟨hc.2.2, trivial⟩
    exact .inl ⟨trivial, h1.setCell h2⟩
  | newFarray => intro hc _ _; exact hc.elim
  | newFarrayZ => intro _ _ hμ; exact .inl ⟨trivial, hμ.alloc (cellsOk_replicate_lit _ _)⟩
  | newRecord => intro hc _ _; exact hc.elim
  | fread hcs _ hk =>
    intro _ _ hμ
    exact .inl ⟨cellsOk_nth _ _ _ (hμ.ok_rec hcs (fun _ h => by cases h)) hk, hμ⟩
  | flength _ => intro _ _ hμ; exact .inl ⟨trivial, hμ⟩
  | fwrite _ _ _ _ hcp =>
    intro hc hcl hμ
    obtain ⟨h1, h2⟩ := hcp.ok hμ ⟨hc.2.2, trivial⟩
    exact .inl ⟨trivial, h1.setCell h2⟩
  | fcopy _ _ _ _ _ => intro _ _ hμ; exact .inl ⟨copyTm_ok _ _ _ _, hμ⟩
  | unrollRoll _ => intro hc hcl hμ; exact .inl ⟨hc, hμ⟩
  | vliftV _ => intro hc hcl hμ; exact .inl ⟨hc, hμ⟩
  | unpackPack _ => intro hc hcl hμ; exact .inl ⟨Term.Ok.subst0 hR.terms hc.2 hc.1, hμ⟩
  | anew _ _ => intro hc _ _; exact hc.elim
  | @anewz _ p _ _ _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .anewz p t)
      ⟨⟨.anewz, .anewz, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | cut _ _ _ => intro hc _ _; exact hc.elim
  | acutA _ _ => intro hc _ _; exact hc.elim
  | acutN _ _ _ => intro hc _ _; exact hc.elim
  | @op1 _ o _ _ _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .op1 o t)
      ⟨⟨.op1, .op1, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @op2L _ o _ _ b _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .op2 o t b)
      ⟨⟨.op2L, .op2L, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @op2R _ o a _ _ ha _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .op2 o a t)
      ⟨⟨(.op2R ha), (.op2R ha), fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @ite _ _ _ t e _ ih =>
    intro hc hcl hμ
    exact wrap (fun x => .ite x t e)
      ⟨⟨.ite, .ite, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @appL _ _ _ a _ ih =>
    intro hc hcl hμ
    rcases hc with hc | hc
    · exact wrap (fun t => .app t a)
        ⟨⟨.appL, .appL, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
          fun _ h' => .inl ⟨h', hc.2⟩,
          fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc.1 hcl hμ
    · exact .inr ⟨fun t => t, _, GCtx.id, rfl, .inr ⟨_, _, rfl, hc⟩⟩
  | @appR _ f _ _ hf _ ih =>
    intro hc hcl hμ
    rcases hc with hc | hc
    · exact wrap (fun t => .app f t)
        ⟨⟨(.appR hf), (.appR hf), fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
          fun _ h' => .inl ⟨hc.1, h'⟩,
          fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc.2 hcl hμ
    · exact .inr ⟨fun t => t, _, GCtx.id, rfl, .inr ⟨_, _, rfl, hc⟩⟩
  | @let_ _ _ _ b _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .let_ t b)
      ⟨⟨.let_, .let_, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @recConsL _ l _ _ r _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .recCons l t r)
      ⟨⟨.recConsL, .recConsL, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @recConsR _ l e _ _ he _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .recCons l e t)
      ⟨⟨(.recConsR he), (.recConsR he), fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @argConsL _ l _ _ r _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .argCons l t r)
      ⟨⟨.argConsL, .argConsL, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @argConsR _ l e _ _ he _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .argCons l e t)
      ⟨⟨(.argConsR he), (.argConsR he), fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @proj _ _ _ l _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .proj t l)
      ⟨⟨.proj, .proj, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @rsetE _ _ _ l v _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .rset t l v)
      ⟨⟨.rsetE, .rsetE, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @rsetV _ e l _ _ he _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .rset e l t)
      ⟨⟨(.rsetV he), (.rsetV he), fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @inj _ l _ _ _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .inj l t)
      ⟨⟨.inj, .inj, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @vcase _ _ _ l b r _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .vcase t l b r)
      ⟨⟨.vcase, .vcase, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @absurd _ _ _ _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .absurd t)
      ⟨⟨.absurd, .absurd, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @arrConsL _ _ _ a _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .arrCons t a)
      ⟨⟨.arrConsL, .arrConsL, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @arrConsR _ e _ _ he _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .arrCons e t)
      ⟨⟨(.arrConsR he), (.arrConsR he), fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @aidxL _ k _ _ i _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .aidx k t i)
      ⟨⟨.aidxL, .aidxL, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @aidxR _ k a _ _ ha _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .aidx k a t)
      ⟨⟨(.aidxR ha), (.aidxR ha), fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @acellL _ k ls _ _ i _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .acell k ls t i)
      ⟨⟨.acellL, .acellL, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @acellR _ k ls a _ _ ha _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .acell k ls a t)
      ⟨⟨(.acellR ha), (.acellR ha), fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @alen _ _ _ _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .alen t)
      ⟨⟨.alen, .alen, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @asetA _ k _ _ i v _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .aset k t i v)
      ⟨⟨.asetA, .asetA, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @asetI _ k a _ _ v ha _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .aset k a t v)
      ⟨⟨(.asetI ha), (.asetI ha), fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @asetV _ k a i _ _ ha hi _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .aset k a i t)
      ⟨⟨(.asetV ha hi), (.asetV ha hi), fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @fidxL _ k _ _ i _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .fidx k t i)
      ⟨⟨.fidxL, .fidxL, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @fidxR _ k a _ _ ha _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .fidx k a t)
      ⟨⟨(.fidxR ha), (.fidxR ha), fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @flen _ _ _ _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .flen t)
      ⟨⟨.flen, .flen, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @fsetA _ k _ _ i v _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .fset k t i v)
      ⟨⟨.fsetA, .fsetA, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @fsetI _ k a _ _ v ha _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .fset k a t v)
      ⟨⟨(.fsetI ha), (.fsetI ha), fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @fsetV _ k a i _ _ ha hi _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .fset k a i t)
      ⟨⟨(.fsetV ha hi), (.fsetV ha hi), fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @fcopyA _ k _ _ s n _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .fcopy k t s n)
      ⟨⟨.fcopyA, .fcopyA, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @fcopyS _ k a _ _ n ha _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .fcopy k a t n)
      ⟨⟨(.fcopyS ha), (.fcopyS ha), fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @fcopyN _ k a s _ _ ha hs _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .fcopy k a s t)
      ⟨⟨(.fcopyN ha hs), (.fcopyN ha hs), fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @roll _ _ _ _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .roll t)
      ⟨⟨.roll, .roll, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @unroll _ _ _ _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .unroll t)
      ⟨⟨.unroll, .unroll, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @vlift _ _ _ _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .vlift t)
      ⟨⟨.vlift, .vlift, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @rtail _ _ _ _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .rtail t)
      ⟨⟨.rtail, .rtail, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @pack _ _ _ _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .pack t)
      ⟨⟨.pack, .pack, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ
  | @unpack _ _ _ b _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .unpack t b)
      ⟨⟨.unpack, .unpack, fun h => by cases h; exact ⟨_, by assumption⟩, by idxctx⟩,
        fun _ h' => by simp only [Term.Ok] at hc ⊢; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih
      (by simp only [Term.Ok] at hc; simp_all) hcl hμ

/-!
## Runs of a known length
-/

/-- A run of `n` steps. -/
inductive StepsN : Nat → Store → Term → Store → Term → Prop
  | refl {μ : Store} {e : Term} : StepsN 0 μ e μ e
  | step {n : Nat} {μ μ' μ'' : Store} {e e' e'' : Term} :
      Step μ e μ' e' → StepsN n μ' e' μ'' e'' → StepsN (n + 1) μ e μ'' e''

theorem StepsN.steps {n : Nat} {μ μ' : Store} {e e' : Term} (h : StepsN n μ e μ' e') :
    Steps μ e μ' e' := by
  induction h with
  | refl => exact .refl
  | step hs _ ih => exact .step hs ih

theorem Steps.counted {μ μ' : Store} {e e' : Term} (h : Steps μ e μ' e') :
    ∃ n, StepsN n μ e μ' e' := by
  induction h with
  | refl => exact ⟨0, .refl⟩
  | step hs _ ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n + 1, .step hs hn⟩

theorem StepsN.snoc {n : Nat} {μ μ' μ'' : Store} {e e' e'' : Term} (h : StepsN n μ e μ' e')
    (hs : Step μ' e' μ'' e'') : StepsN (n + 1) μ e μ'' e'' := by
  induction h with
  | refl => exact .step hs .refl
  | step h1 _ ih => exact .step h1 (ih hs)

/--
A run of `m` steps of a term that has a run to `e1`: it has not got to `e1`,
and so has a step to take, or it went by `e1` and on from there.
-/
theorem StepsN.past {μ μ1 : Store} {e e1 : Term} (h : Steps μ e μ1 e1) :
    ∀ {m : Nat} {μ' : Store} {e' : Term}, StepsN m μ e μ' e' →
      (∃ μ2 e2, Step μ' e' μ2 e2) ∨ (∃ m', m' ≤ m ∧ StepsN m' μ1 e1 μ' e') := by
  induction h with
  | refl => exact fun h' => .inr ⟨_, Nat.le_refl _, h'⟩
  | step hs _ ih =>
    intro m μ' e' h'
    cases h' with
    | refl => exact .inl ⟨_, _, hs⟩
    | step hs' rest =>
      obtain ⟨rfl, rfl⟩ := hs.det hs'
      rcases ih rest with h1 | ⟨m', hm, h2⟩
      · exact .inl h1
      · exact .inr ⟨m', Nat.le_succ_of_le hm, h2⟩

/-- A value takes no step. -/
theorem StepsN.of_value {m : Nat} {μ μ' : Store} {v e' : Term} (hv : Value v)
    (h : StepsN m μ v μ' e') : μ' = μ ∧ e' = v := by
  cases h with
  | refl => exact ⟨rfl, rfl⟩
  | step hs _ => exact (hv.no_step hs).elim

/-!
## A program
-/

/--
What a function of the registry has to be shown to do. Called with a value
that is `Ok R`, in a store where everything is written but for arrays that
are being filled and that neither the value nor anything written names, it is
never about to read what was not written, and if it comes back, what it comes
back with is `Ok R` and everything in the store is written, but for those
arrays.
-/
def FillsOwn (R : Term → Prop) (F : Term) : Prop :=
  ∀ (T : Nat → Prop) (μ : Store) (v : Term) (S : Ctx) (A : Ty), SoundM R T μ → Framed T μ →
    v.Ok R → v.Clean T → Value v → StoreOk S μ → HasType S [] (.app F v) A →
    ∀ (μ' : Store) (e' : Term), Steps μ (.app F v) μ' e' →
      ¬ Fault .unwritten μ' e' ∧ (Value e' → e'.Ok R ∧ SoundM R T μ')

/-- The same of the runs of at most `n` steps. -/
def FillsOwnN (R : Term → Prop) (n : Nat) (F : Term) : Prop :=
  ∀ (T : Nat → Prop) (μ : Store) (v : Term) (S : Ctx) (A : Ty), SoundM R T μ → Framed T μ →
    v.Ok R → v.Clean T → Value v → StoreOk S μ → HasType S [] (.app F v) A →
    ∀ (k : Nat) (μ' : Store) (e' : Term), k ≤ n → StepsN k μ (.app F v) μ' e' →
      ¬ Fault .unwritten μ' e' ∧ (Value e' → e'.Ok R ∧ SoundM R T μ')

theorem FillsOwn.upTo {F : Term} (h : FillsOwn R F) (n : Nat) : FillsOwnN R n F :=
  fun T μ v S A h1 h2 h3 h4 h5 h6 h7 _ μ' e' _ hs => h T μ v S A h1 h2 h3 h4 h5 h6 h7 μ' e' hs.steps

theorem FillsOwnN.all {F : Term} (h : ∀ n, FillsOwnN R n F) : FillsOwn R F := by
  intro T μ v S A h1 h2 h3 h4 h5 h6 h7 μ' e' hs
  obtain ⟨k, hk⟩ := hs.counted
  exact h k T μ v S A h1 h2 h3 h4 h5 h6 h7 k μ' e' (Nat.le_refl _) hk

theorem FillsOwnN.mono {F : Term} {m n : Nat} (hmn : m ≤ n) (h : FillsOwnN R n F) :
    FillsOwnN R m F :=
  fun T μ v S A h1 h2 h3 h4 h5 h6 h7 k μ' e' hk hs =>
    h T μ v S A h1 h2 h3 h4 h5 h6 h7 k μ' e' (Nat.le_trans hk hmn) hs

/--
What a function of the registry that calls a function it was handed has to
be shown to do: the same, of the runs of at most `n` steps, given that it is
so of every function of the registry for the runs of fewer. What the function
it was handed does is part of such a run, and shorter than it.
-/
def FillsOwnRec (R : Term → Prop) (F : Term) : Prop :=
  ∀ n, (∀ m, m < n → ∀ G, R G → FillsOwnN R m G) → FillsOwnN R n F

theorem FillsOwn.rec {F : Term} (h : FillsOwn R F) : FillsOwnRec R F := fun n _ => h.upTo n

/-- So it is enough to show each function of the registry to be `FillsOwnRec`. -/
theorem fillsOwn_of_rec (hF : ∀ F, R F → FillsOwnRec R F) : ∀ F, R F → FillsOwn R F := by
  have key : ∀ n F, R F → FillsOwnN R n F := by
    intro n
    induction n using Nat.strongRecOn with
    | _ n ih => exact fun F h => hF F h n ih
  exact fun F h => FillsOwnN.all (fun n => key n F h)

/--
What entering the registry at `c` gives, of the runs of at most `n` steps: a
function of it called does as `FillsOwnN` says, and a call that is in it as
`RunsOwn` says.
-/
theorem Enters.runs (hR : ClosedFns R) {n : Nat} (hF : ∀ F, R F → FillsOwnN R n F) {c : Term}
    (hc : Enters R c) {μ1 : Store} {S1 : Ctx} {B : Ty} (hcl : c.Clean T) (hμ1 : SoundM R T μ1)
    (hfr1 : Framed T μ1) (hok1 : StoreOk S1 μ1) (ht1 : HasType S1 [] c B) {k : Nat} {μ : Store}
    {t : Term} (hk : k ≤ n) (hrun : StepsN k μ1 c μ t) :
    ¬ Fault .unwritten μ t ∧ (Value t → t.Ok R ∧ SoundM R T μ) := by
  rcases hc with ⟨F, v, rfl, hRF, hv, hvok⟩ | ⟨f, a, rfl, hreg⟩
  · exact hF F hRF T μ1 v S1 B hμ1 hfr1 hvok hcl.2 hv hok1 ht1 _ _ _ hk hrun
  · exact (hR _ hreg).2.2.2.2 T μ1 S1 B hμ1 hok1 ht1 _ _ hrun.steps

/--
The registry was entered and the run has not come back: the term is what
that has run to, `t`, inside what was around it, and where it was entered
everything in the store was written. That was at most `n` steps ago.
-/
structure InCall (R : Term → Prop) (T : Nat → Prop) (n : Nat) (μ : Store) (e : Term) :
    Prop where
  intro ::
  run : ∃ (C : Term → Term) (c t : Term) (μ1 : Store) (S1 : Ctx) (A1 : Ty) (k : Nat),
    GCtx R C ∧ Enters R c ∧ (C c).Clean T ∧ SoundM R T μ1 ∧
    Framed T μ1 ∧ StoreOk S1 μ1 ∧
    HasType S1 [] (C c) A1 ∧ k ≤ n ∧ StepsN k μ1 c μ t ∧ e = C t ∧ ¬ Value t

/-- Where a run of a program that is `Ok R` has got to, after at most `n` steps. -/
def Inv (R : Term → Prop) (T : Nat → Prop) (n : Nat) (μ : Store) (e : Term) : Prop :=
  (e.Ok R ∧ SoundM R T μ) ∨ InCall R T n μ e

variable {n : Nat}

/-- A step of a term that is in a call. -/
theorem InCall.step (hR : ClosedFns R) (hF : ∀ F, R F → FillsOwnN R (n + 1) F) {μ μ' : Store}
    {e e' : Term} {S : Ctx} {A : Ty} (h : InCall R T n μ e) (hok : StoreOk S μ)
    (ht : HasType S [] e A) (hs : Step μ e μ' e') : Inv R T (n + 1) μ' e' := by
  obtain ⟨C, c, t, μ1, S1, A1, k, hC, hc, hcl1, hμ1, hfr1, hok1, ht1, hk, hrun, rfl,
    hnv⟩ := h.run
  obtain ⟨B, htB⟩ := hC.ev.typed ht
  rcases progress hok htB with hval | ⟨μ2, t2, hst⟩ | ⟨q, hq⟩
  · exact (hnv hval).elim
  · obtain ⟨rfl, rfl⟩ := (hC.ev.step hst).det hs
    have hrun2 := hrun.snoc hst
    by_cases hv2 : Value t2
    · obtain ⟨B1, htB1⟩ := hC.ev.typed ht1
      obtain ⟨h1, h2⟩ := (hc.runs hR hF (hC.clean T _ hcl1) hμ1 hfr1 hok1 htB1
        (Nat.succ_le_succ hk) hrun2).2 hv2
      exact .inl ⟨hC.ok _ h1, h2⟩
    · exact .inr ⟨C, c, t2, μ1, S1, A1, k + 1, hC, hc, hcl1, hμ1, hfr1, hok1, ht1,
        Nat.succ_le_succ hk, hrun2, rfl, hv2⟩
  · exact ((hC.ev.fault hq).no_step hs).elim

/-- A step of a run. -/
theorem Inv.step (hR : ClosedFns R) (hF : ∀ F, R F → FillsOwnN R (n + 1) F) {μ μ' : Store}
    {e e' : Term} {S : Ctx} {A : Ty} (h : Inv R T n μ e) (hcl : e.Clean T) (hfr : Framed T μ)
    (hok : StoreOk S μ) (ht : HasType S [] e A) (hs : Step μ e μ' e') : Inv R T (n + 1) μ' e' := by
  rcases h with ⟨he, hμ⟩ | h
  · rcases hs.ok hR he hcl hμ with h1 | ⟨C, c, hC, rfl, hc⟩
    · exact .inl h1
    · exact InCall.step hR hF ⟨C, c, _, μ, S, A, 0, hC, hc, hcl, hμ, hfr, hok, ht,
        Nat.zero_le _, .refl, rfl, hc.not_value⟩ hok ht hs
  · exact h.step hR hF hok ht hs

/-- Where a run has got to, it is not about to read what was not written. -/
theorem Inv.no_unwritten (hR : ClosedFns R) (hF : ∀ F, R F → FillsOwnN R n F) {μ : Store}
    {e : Term} {S : Ctx}
    {A : Ty} (h : Inv R T n μ e) (hcl : e.Clean T) (hok : StoreOk S μ) (ht : HasType S [] e A) :
    ¬ Fault .unwritten μ e := by
  intro hq
  rcases h with ⟨_, hμ⟩ | h
  · exact sound_no_unwritten hq hcl hμ rfl
  · obtain ⟨C, c, t, μ1, S1, A1, k, hC, hc, hcl1, hμ1, hfr1, hok1, ht1, hk, hrun,
      rfl, hnv⟩ := h.run
    obtain ⟨B, htB⟩ := hC.ev.typed ht
    rcases progress hok htB with hval | ⟨μ2, t2, hst⟩ | ⟨q, hq0⟩
    · exact hnv hval
    · exact hq.no_step (hC.ev.step hst)
    · have := (hC.ev.fault hq0).kind_unique hq
      subst this
      obtain ⟨B1, htB1⟩ := hC.ev.typed ht1
      exact (hc.runs hR hF (hC.clean T _ hcl1) hμ1 hfr1 hok1 htB1 hk hrun).1 hq0

/-- Where a run has come to a value, the value is `Ok R` and the store is written. -/
theorem Inv.value {μ : Store} {e : Term} {S : Ctx} {A : Ty} (h : Inv R T n μ e)
    (hok : StoreOk S μ) (ht : HasType S [] e A) (hv : Value e) : e.Ok R ∧ SoundM R T μ := by
  rcases h with h | h
  · exact h
  · obtain ⟨C, c, t, μ1, S1, A1, k, hC, hc, hcl1, hμ1, hfr1, hok1, ht1, hk, hrun,
      rfl, hnv⟩ := h.run
    obtain ⟨B, htB⟩ := hC.ev.typed ht
    rcases progress hok htB with hval | ⟨μ2, t2, hst⟩ | ⟨q, hq0⟩
    · exact (hnv hval).elim
    · exact (hv.no_step (hC.ev.step hst)).elim
    · exact (hv.no_fault (hC.ev.fault hq0)).elim

theorem Inv.steps (hR : ClosedFns R) (hF : ∀ F, R F → FillsOwnN R n F) {k : Nat} {μ μ' : Store}
    {e e' : Term} (hs : StepsN k μ e μ' e') :
    ∀ {j : Nat} {S : Ctx} {A : Ty}, j + k ≤ n → Inv R T j μ e → e.Clean T → Framed T μ →
      StoreOk S μ → HasType S [] e A →
      ∃ S', Inv R T (j + k) μ' e' ∧ e'.Clean T ∧ Framed T μ' ∧ StoreOk S' μ' ∧
        HasType S' [] e' A := by
  induction hs with
  | refl => intro j S A _ h hcl hfr hok ht; exact ⟨S, h, hcl, hfr, hok, ht⟩
  | @step k' _ _ _ _ _ _ h _ ih =>
    intro j S A hj hi hcl hfr hok ht
    obtain ⟨X, hok', ht'⟩ := preservation h hok ht
    obtain ⟨hcl', hfr', _⟩ := h.framed hcl hfr
    have hstep := hi.step hR (fun F hRF => (hF F hRF).mono (by omega)) hcl hfr hok ht h
    have he : j + 1 + k' = j + (k' + 1) := by omega
    exact he ▸ ih (by omega) hstep hcl' hfr' hok' ht'

/-- The theorem below, of the runs of at most `n` steps. -/
theorem ok_runN (hR : ClosedFns R) (hF : ∀ F, R F → FillsOwnN R n F) {k : Nat} {μ μ' : Store}
    {e e' : Term} {S : Ctx} {A : Ty} (hs : StepsN k μ e μ' e') (hk : k ≤ n) (hok : StoreOk S μ)
    (ht : HasType S [] e A) (he : e.Ok R) (hcl : e.Clean T) (hfr : Framed T μ)
    (hμ : SoundM R T μ) : ¬ Fault .unwritten μ' e' ∧ (Value e' → e'.Ok R ∧ SoundM R T μ') := by
  obtain ⟨S', hi, hcl', _, hok', ht'⟩ :=
    Inv.steps hR hF hs (j := 0) (by omega) (.inl ⟨he, hμ⟩) hcl hfr hok ht
  rw [Nat.zero_add] at hi
  exact ⟨(hi.no_unwritten hR (fun F hRF => (hF F hRF).mono hk) hcl' hok' ht'), hi.value hok' ht'⟩

/--
A run of `m` steps of `C t`: it is still in `t`, or `t` came to a value in
`j` steps and the run went on from there for the rest.
-/
theorem StepsN.focus {C : Term → Term} (hC : EvalCtx C) :
    ∀ {m : Nat} {μ μ' : Store} {t u : Term} {S : Ctx} {A : Ty}, StoreOk S μ →
      HasType S [] (C t) A → StepsN m μ (C t) μ' u →
      (∃ t', u = C t' ∧ StepsN m μ t μ' t' ∧ ¬ Value t') ∨
      (∃ j μv w, j ≤ m ∧ Value w ∧ StepsN j μ t μv w ∧ StepsN (m - j) μv (C w) μ' u) := by
  intro m
  induction m with
  | zero =>
    intro μ μ' t u S A _ _ h
    cases h
    by_cases hv : Value t
    · exact .inr ⟨0, μ, t, Nat.le_refl _, hv, .refl, .refl⟩
    · exact .inl ⟨t, rfl, .refl, hv⟩
  | succ m ih =>
    intro μ μ' t u S A hok ht h
    obtain ⟨B, htB⟩ := hC.typed ht
    rcases progress hok htB with hv | ⟨μ1, t1, hst⟩ | ⟨q, hq⟩
    · exact .inr ⟨0, μ, t, Nat.zero_le _, hv, .refl, h⟩
    · cases h with
      | step hs rest =>
        obtain ⟨rfl, rfl⟩ := (hC.step hst).det hs
        obtain ⟨S1, hok1, ht1⟩ := preservation hs hok ht
        rcases ih hok1 ht1 rest with ⟨t', rfl, hr, hnv⟩ | ⟨j, μv, w, hj, hw, hr, hrest⟩
        · exact .inl ⟨t', rfl, .step hst hr, hnv⟩
        · refine .inr ⟨j + 1, μv, w, by omega, hw, .step hst hr, ?_⟩
          have he : m + 1 - (j + 1) = m - j := by omega
          rw [he]
          exact hrest
    · cases h with
      | step hs _ => exact ((hC.fault hq).no_step hs).elim

/--
A call, inside a function that is filling an array, of a term that is `Ok R`
and names no marked address: the function it was handed, applied. A run of
`m` steps of the whole is in the call, not about to read what was not written
and not at a value; or the call came back with a value that is `Ok R`, with
everything in the store written but for what is marked, every marked object
as it was, and the run went on from there.
-/
theorem ok_call (hR : ClosedFns R) {m : Nat} (hF : ∀ F, R F → FillsOwnN R m F)
    {C : Term → Term} (hC : EvalCtx C) {μc μ' : Store} {S : Ctx} {A : Ty} {t0 u : Term}
    (hfr : Framed T μc) (hcl : t0.Clean T) (he : t0.Ok R) (hμ : SoundM R T μc)
    (hok : StoreOk S μc) (ht : HasType S [] (C t0) A) (h : StepsN m μc (C t0) μ' u) :
    (¬ Fault .unwritten μ' u ∧ ¬ Value u) ∨
    (∃ j μv w Sv, j ≤ m ∧ Value w ∧ Steps μc t0 μv w ∧ StepsN (m - j) μv (C w) μ' u ∧
      w.Clean T ∧ w.Ok R ∧ SoundM R T μv ∧ Framed T μv ∧
      (∀ l, T l → nth? μv l = nth? μc l) ∧ StoreOk Sv μv ∧ HasType Sv [] (C w) A) := by
  obtain ⟨B, ht0⟩ := hC.typed ht
  rcases StepsN.focus hC hok ht h with ⟨t', rfl, hrun, hnv⟩ | ⟨j, μv, w, hj, hw, hcb, hrest⟩
  · left
    have hcal := ok_runN hR hF hrun (Nat.le_refl _) hok ht0 he hcl hfr hμ
    obtain ⟨S1, hok1, ht1⟩ := hrun.steps.preserves hok ht0
    rcases progress hok1 ht1 with hv | ⟨μ1, t1, hst⟩ | ⟨q, hq⟩
    · exact (hnv hv).elim
    · exact ⟨fun hq => hq.no_step (hC.step hst), fun hv => hv.no_step (hC.step hst)⟩
    · refine ⟨fun hq' => ?_, fun hv => hv.no_fault (hC.fault hq)⟩
      have := (hC.fault hq).kind_unique hq'
      subst this
      exact hcal.1 hq
  · right
    have hcal := ok_runN hR (fun F hRF => (hF F hRF).mono hj) hcb (Nat.le_refl _) hok ht0 he hcl
      hfr hμ
    obtain ⟨hwok, hsv⟩ := hcal.2 hw
    obtain ⟨hwc, hfrv, heq⟩ := hcb.steps.framed hcl hfr
    obtain ⟨Sv, hokv, htv⟩ := (hC.steps hcb.steps).preserves hok ht
    exact ⟨j, μv, w, Sv, hj, hw, hcb.steps, hrest, hwc, hwok, hsv, hfrv, heq, hokv, htv⟩

/--
The theorem below, from any store: a term that is `Ok R`, in a store where
everything is written but for arrays that are being filled and that neither
the term nor anything written names. However long it runs it is never about
to read what was not written, and if it comes to a value, the value is `Ok R`
and everything in the store is written, but for those arrays.
-/
theorem ok_run (hR : ClosedFns R) (hF : ∀ F, R F → FillsOwn R F) {μ μ' : Store} {e e' : Term}
    {S : Ctx} {A : Ty} (hs : Steps μ e μ' e') (hok : StoreOk S μ) (ht : HasType S [] e A)
    (he : e.Ok R) (hcl : e.Clean T) (hfr : Framed T μ) (hμ : SoundM R T μ) :
    ¬ Fault .unwritten μ' e' ∧ (Value e' → e'.Ok R ∧ SoundM R T μ') := by
  obtain ⟨k, hk⟩ := hs.counted
  exact ok_runN hR (fun F hRF => (hF F hRF).upTo k) hk (Nat.le_refl _) hok ht he hcl hfr hμ

/--
**A program that allocates only through functions that fill what they
allocate never reads what was not written.** `R` is a set of closed
functions, each shown to be `FillsOwn R`, and of closed calls, each shown to
be `RunsOwn R` (`ClosedFns`). A closed, well-typed program whose only
`newArray` and `newPrim` are inside functions of `R`, however long it runs,
starting with nothing in the store, is never about to read a cell or a member
that was not written.
-/
theorem ok_never_unwritten (hR : ClosedFns R) (hF : ∀ F, R F → FillsOwn R F) {μ' : Store}
    {e e' : Term} {A : Ty} (hs : Steps [] e μ' e') (ht : HasType [] [] e A) (he : e.Ok R) :
    ¬ Fault .unwritten μ' e' :=
  (ok_run (T := fun _ => False) hR hF hs storeOk_empty ht he (Term.clean_none e)
    (Framed.none _) sound_empty).1

/-- With no function in the registry this is `allocFree_never_unwritten`, for a typed program. -/
theorem ok_none_never_unwritten {μ' : Store} {e e' : Term} {A : Ty} (hs : Steps [] e μ' e')
    (ht : HasType [] [] e A) (he : e.Ok (fun _ => False)) : ¬ Fault .unwritten μ' e' :=
  ok_never_unwritten (fun _ h => h.elim) (fun _ h => h.elim) hs ht he

end HobbesCore
