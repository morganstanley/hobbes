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
  | readUnwritten hl _ hk =>
    intro hc hμ; exact (cellsOk_no_blank _ _ (hμ.ok_of hl hc.1) hk).elim
  | freadUnwritten hl _ hk =>
    intro _ hμ; exact (cellsOk_no_blank _ _ (hμ.ok_rec hl (fun _ h => by cases h)) hk).elim
  | projUnwritten _ hl _ hk =>
    intro _ hμ; exact (cellsOk_no_blank _ _ (hμ.ok_rec hl (fun _ h => by cases h)) hk).elim
  | newNegative _ => intro _ _; simp
  | op2Undefined _ => intro _ _; simp
  | _ => intro hc hμ; simp only [Term.Clean] at hc; simp_all

/-!
## Where a term is evaluated next
-/

/--
`C` puts a term where it is evaluated next, and whether the whole is `Ok R`
goes with whether the term is.
-/
structure GCtx (R : Term → Prop) (C : Term → Term) : Prop where
  ev : EvalCtx C
  ok : ∀ t t' : Term, (C t).Ok R → t'.Ok R → (C t').Ok R
  sub : ∀ t : Term, (C t).Ok R → t.Ok R
  clean : ∀ (T : Nat → Prop) (t : Term), (C t).Clean T → t.Clean T

theorem GCtx.id : GCtx R (fun t => t) :=
  ⟨EvalCtx.id, fun _ _ _ h => h, fun _ h => h, fun _ _ h => h⟩

theorem GCtx.comp {C D : Term → Term} (hC : GCtx R C) (hD : GCtx R D) :
    GCtx R (fun t => C (D t)) :=
  ⟨hC.ev.comp hD.ev, fun t t' h h' => hC.ok _ _ h (hD.ok t t' (hC.sub _ h) h'),
    fun t h => hD.sub t (hC.sub _ h), fun T t h => hD.clean T t (hC.clean T _ h)⟩

/-- The term is about to call a function of the registry. -/
def Calls (R : Term → Prop) (e : Term) : Prop :=
  ∃ (C : Term → Term) (F v : Term), GCtx R C ∧ e = C (.app F v) ∧ R F ∧ Value v

theorem wrap (C : Term → Term) (hC : GCtx R C) {μ μ' : Store} {a a' : Term}
    (ih : a.Ok R → a.Clean T → SoundM R T μ → (a'.Ok R ∧ SoundM R T μ') ∨ Calls R a)
    (hc : (C a).Ok R) (hcl : (C a).Clean T) (hμ : SoundM R T μ) :
    ((C a').Ok R ∧ SoundM R T μ') ∨ Calls R (C a) := by
  rcases ih (hC.sub _ hc) (hC.clean T _ hcl) hμ with ⟨h1, h2⟩ | ⟨D, F, v, hD, rfl, hF, hv⟩
  · exact .inl ⟨hC.ok _ _ hc h1, h2⟩
  · exact .inr ⟨fun t => C (D t), F, v, hC.comp hD, rfl, hF, hv⟩

/--
One step of a term that is `Ok R`, where everything in the store is written,
leaves a term that is `Ok R` and a store where everything is written, unless
the step is a call of a function of the registry.
-/
theorem Step.ok (hR : ClosedFns R) {μ μ' : Store} {e e' : Term} (hs : Step μ e μ' e') :
    e.Ok R → e.Clean T → SoundM R T μ → (e'.Ok R ∧ SoundM R T μ') ∨ Calls R e := by
  induction hs with
  | op1Eval _ => intro _ _ hμ; exact .inl ⟨trivial, hμ⟩
  | op2Eval _ => intro _ _ hμ; exact .inl ⟨trivial, hμ⟩
  | iteTrue => intro hc hcl hμ; exact .inl ⟨hc.2.1, hμ⟩
  | iteFalse => intro hc hcl hμ; exact .inl ⟨hc.2.2, hμ⟩
  | beta _ => intro hc hcl hμ; exact .inl ⟨Term.Ok.subst0 hR hc.1 hc.2, hμ⟩
  | betaFix hv =>
    intro hc hcl hμ
    rcases hc.1 with hF | hb
    · exact .inr ⟨fun t => t, _, _, GCtx.id, rfl, hF, hv⟩
    · refine .inl ⟨Term.Ok.subst hR _ _ (fun x => ?_) hb, hμ⟩
      match x with
      | 0 => exact hc.2
      | 1 => exact .inr hb
      | n + 2 => trivial
  | letV _ => intro hc hcl hμ; exact .inl ⟨Term.Ok.subst0 hR hc.2 hc.1, hμ⟩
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
  | projRead _ hr _ hk => intro _ _ hμ; exact .inl ⟨cellsOk_nth _ _ _ (hμ.ok_rec hr (fun _ h => by cases h)) hk, hμ⟩
  | projWrite _ _ _ _ _ hcp =>
    intro hc hcl hμ
    obtain ⟨h1, h2⟩ := hcp.ok hμ ⟨hc.2, trivial⟩
    exact .inl ⟨trivial, h1.setCell h2⟩
  | mkInj _ hcp =>
    intro hc hcl hμ
    obtain ⟨h1, h2⟩ := hcp.ok hμ ⟨hc, trivial⟩
    exact .inl ⟨trivial, h1.alloc h2.1⟩
  | caseHere hp => intro hc hcl hμ; exact .inl ⟨Term.Ok.subst0 hR hc.2.1 (hμ.ok_rec hp (fun _ h => by cases h)), hμ⟩
  | caseThere _ _ => intro hc hcl hμ; exact .inl ⟨Term.Ok.subst0 hR hc.2.2 trivial, hμ⟩
  | mkNil => intro _ _ hμ; exact .inl ⟨trivial, hμ.alloc trivial⟩
  | mkCons _ hl hcp =>
    intro hc hcl hμ
    have hcs := hμ.ok_of hl hcl.2
    obtain ⟨h1, h2⟩ := hcp.ok hμ ⟨hc.1, hcs⟩
    exact .inl ⟨trivial, h1.alloc h2⟩
  | newArray _ => intro hc _ _; exact hc.elim
  | read hcs _ hk => intro _ _ hμ; exact .inl ⟨hμ.cell_ok hcs hk, hμ⟩
  | length _ => intro _ _ hμ; exact .inl ⟨trivial, hμ⟩
  | write _ _ _ _ hcp =>
    intro hc hcl hμ
    obtain ⟨h1, h2⟩ := hcp.ok hμ ⟨hc.2.2, trivial⟩
    exact .inl ⟨trivial, h1.setCell h2⟩
  | newFarray => intro hc _ _; exact hc.elim
  | newRecord => intro hc _ _; exact hc.elim
  | fread hcs _ hk =>
    intro _ _ hμ
    exact .inl ⟨cellsOk_nth _ _ _ (hμ.ok_rec hcs (fun _ h => by cases h)) hk, hμ⟩
  | flength _ => intro _ _ hμ; exact .inl ⟨trivial, hμ⟩
  | fwrite _ _ _ _ hcp =>
    intro hc hcl hμ
    obtain ⟨h1, h2⟩ := hcp.ok hμ ⟨hc.2.2, trivial⟩
    exact .inl ⟨trivial, h1.setCell h2⟩
  | unrollRoll _ => intro hc hcl hμ; exact .inl ⟨hc, hμ⟩
  | unpackPack _ => intro hc hcl hμ; exact .inl ⟨Term.Ok.subst0 hR hc.2 hc.1, hμ⟩
  | anew _ _ => intro hc _ _; exact hc.elim
  | @op1 _ o _ _ _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .op1 o t)
      ⟨⟨.op1, .op1, fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @op2L _ o _ _ b _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .op2 o t b)
      ⟨⟨.op2L, .op2L, fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @op2R _ o a _ _ ha _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .op2 o a t)
      ⟨⟨(.op2R ha), (.op2R ha), fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @ite _ _ _ t e _ ih =>
    intro hc hcl hμ
    exact wrap (fun x => .ite x t e)
      ⟨⟨.ite, .ite, fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @appL _ _ _ a _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .app t a)
      ⟨⟨.appL, .appL, fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @appR _ f _ _ hf _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .app f t)
      ⟨⟨(.appR hf), (.appR hf), fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @let_ _ _ _ b _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .let_ t b)
      ⟨⟨.let_, .let_, fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @recConsL _ l _ _ r _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .recCons l t r)
      ⟨⟨.recConsL, .recConsL, fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @recConsR _ l e _ _ he _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .recCons l e t)
      ⟨⟨(.recConsR he), (.recConsR he), fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @argConsL _ l _ _ r _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .argCons l t r)
      ⟨⟨.argConsL, .argConsL, fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @argConsR _ l e _ _ he _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .argCons l e t)
      ⟨⟨(.argConsR he), (.argConsR he), fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @proj _ _ _ l _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .proj t l)
      ⟨⟨.proj, .proj, fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @rsetE _ _ _ l v _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .rset t l v)
      ⟨⟨.rsetE, .rsetE, fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @rsetV _ e l _ _ he _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .rset e l t)
      ⟨⟨(.rsetV he), (.rsetV he), fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @inj _ l _ _ _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .inj l t)
      ⟨⟨.inj, .inj, fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @vcase _ _ _ l b r _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .vcase t l b r)
      ⟨⟨.vcase, .vcase, fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @absurd _ _ _ _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .absurd t)
      ⟨⟨.absurd, .absurd, fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @arrConsL _ _ _ a _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .arrCons t a)
      ⟨⟨.arrConsL, .arrConsL, fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @arrConsR _ e _ _ he _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .arrCons e t)
      ⟨⟨(.arrConsR he), (.arrConsR he), fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @aidxL _ k _ _ i _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .aidx k t i)
      ⟨⟨.aidxL, .aidxL, fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @aidxR _ k a _ _ ha _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .aidx k a t)
      ⟨⟨(.aidxR ha), (.aidxR ha), fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @alen _ _ _ _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .alen t)
      ⟨⟨.alen, .alen, fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @asetA _ k _ _ i v _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .aset k t i v)
      ⟨⟨.asetA, .asetA, fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @asetI _ k a _ _ v ha _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .aset k a t v)
      ⟨⟨(.asetI ha), (.asetI ha), fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @asetV _ k a i _ _ ha hi _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .aset k a i t)
      ⟨⟨(.asetV ha hi), (.asetV ha hi), fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @fidxL _ k _ _ i _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .fidx k t i)
      ⟨⟨.fidxL, .fidxL, fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @fidxR _ k a _ _ ha _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .fidx k a t)
      ⟨⟨(.fidxR ha), (.fidxR ha), fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @flen _ _ _ _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .flen t)
      ⟨⟨.flen, .flen, fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @fsetA _ k _ _ i v _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .fset k t i v)
      ⟨⟨.fsetA, .fsetA, fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @fsetI _ k a _ _ v ha _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .fset k a t v)
      ⟨⟨(.fsetI ha), (.fsetI ha), fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @fsetV _ k a i _ _ ha hi _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .fset k a i t)
      ⟨⟨(.fsetV ha hi), (.fsetV ha hi), fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @roll _ _ _ _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .roll t)
      ⟨⟨.roll, .roll, fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @unroll _ _ _ _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .unroll t)
      ⟨⟨.unroll, .unroll, fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @rtail _ _ _ _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .rtail t)
      ⟨⟨.rtail, .rtail, fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @pack _ _ _ _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .pack t)
      ⟨⟨.pack, .pack, fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ
  | @unpack _ _ _ b _ ih =>
    intro hc hcl hμ
    exact wrap (fun t => .unpack t b)
      ⟨⟨.unpack, .unpack, fun h => by cases h; exact ⟨_, by assumption⟩⟩,
        fun _ _ h h' => by simp only [Term.Ok] at h ⊢; simp_all,
        fun _ h => by simp only [Term.Ok] at h; simp_all,
        fun _ _ h => by simp only [Term.Clean] at h; simp_all⟩ ih hc hcl hμ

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

/--
A call of a function of the registry that has not come back: the term is what
the call has run to, `t`, inside what was around the call, and where the call
was made the term was `Ok R` and everything in the store was written.
-/
structure InCall (R : Term → Prop) (T : Nat → Prop) (μ : Store) (e : Term) : Prop where
  intro ::
  run : ∃ (C : Term → Term) (F v t : Term) (μ1 : Store) (S1 : Ctx) (A1 : Ty),
    GCtx R C ∧ R F ∧ Value v ∧ (C (.app F v)).Ok R ∧ (C (.app F v)).Clean T ∧ SoundM R T μ1 ∧
    Framed T μ1 ∧ StoreOk S1 μ1 ∧
    HasType S1 [] (C (.app F v)) A1 ∧ Steps μ1 (.app F v) μ t ∧ e = C t ∧ ¬ Value t

/-- Where a run of a program that is `Ok R` has got to. -/
def Inv (R : Term → Prop) (T : Nat → Prop) (μ : Store) (e : Term) : Prop :=
  (e.Ok R ∧ SoundM R T μ) ∨ InCall R T μ e

theorem Steps.snoc {μ μ' μ'' : Store} {e e' e'' : Term} (h : Steps μ e μ' e')
    (hs : Step μ' e' μ'' e'') : Steps μ e μ'' e'' :=
  h.trans (.step hs .refl)

/-- A step of a term that is in a call. -/
theorem InCall.step (hF : ∀ F, R F → FillsOwn R F) {μ μ' : Store} {e e' : Term} {S : Ctx} {A : Ty}
    (h : InCall R T μ e) (hok : StoreOk S μ) (ht : HasType S [] e A) (hs : Step μ e μ' e') :
    Inv R T μ' e' := by
  obtain ⟨C, F, v, t, μ1, S1, A1, hC, hRF, hv, hce, hcl1, hμ1, hfr1, hok1, ht1, hrun, rfl, hnv⟩ :=
    h.run
  obtain ⟨B, htB⟩ := hC.ev.typed ht
  rcases progress hok htB with hval | ⟨μ2, t2, hst⟩ | ⟨q, hq⟩
  · exact (hnv hval).elim
  · obtain ⟨rfl, rfl⟩ := (hC.ev.step hst).det hs
    have hrun2 := hrun.snoc hst
    by_cases hv2 : Value t2
    · obtain ⟨B1, htB1⟩ := hC.ev.typed ht1
      have hcall := hC.sub _ hce
      obtain ⟨h1, h2⟩ := (hF F hRF T μ1 v S1 B1 hμ1 hfr1 hcall.2 (hC.clean T _ hcl1).2 hv hok1
        htB1 _ _ hrun2).2 hv2
      exact .inl ⟨hC.ok _ _ hce h1, h2⟩
    · exact .inr ⟨C, F, v, t2, μ1, S1, A1, hC, hRF, hv, hce, hcl1, hμ1, hfr1, hok1, ht1, hrun2,
        rfl, hv2⟩
  · exact ((hC.ev.fault hq).no_step hs).elim

/-- A step of a run. -/
theorem Inv.step (hR : ClosedFns R) (hF : ∀ F, R F → FillsOwn R F) {μ μ' : Store} {e e' : Term}
    {S : Ctx} {A : Ty} (h : Inv R T μ e) (hcl : e.Clean T) (hfr : Framed T μ) (hok : StoreOk S μ)
    (ht : HasType S [] e A) (hs : Step μ e μ' e') : Inv R T μ' e' := by
  rcases h with ⟨he, hμ⟩ | h
  · rcases hs.ok hR he hcl hμ with h1 | ⟨C, F, v, hC, rfl, hRF, hv⟩
    · exact .inl h1
    · exact InCall.step hF ⟨C, F, v, _, μ, S, A, hC, hRF, hv, he, hcl, hμ, hfr, hok, ht, .refl,
        rfl, fun h => by cases h⟩ hok ht hs
  · exact h.step hF hok ht hs

/-- Where a run has got to, it is not about to read what was not written. -/
theorem Inv.no_unwritten (hF : ∀ F, R F → FillsOwn R F) {μ : Store} {e : Term} {S : Ctx} {A : Ty}
    (h : Inv R T μ e) (hcl : e.Clean T) (hok : StoreOk S μ) (ht : HasType S [] e A) :
    ¬ Fault .unwritten μ e := by
  intro hq
  rcases h with ⟨_, hμ⟩ | h
  · exact sound_no_unwritten hq hcl hμ rfl
  · obtain ⟨C, F, v, t, μ1, S1, A1, hC, hRF, hv, hce, hcl1, hμ1, hfr1, hok1, ht1, hrun, rfl, hnv⟩ :=
      h.run
    obtain ⟨B, htB⟩ := hC.ev.typed ht
    rcases progress hok htB with hval | ⟨μ2, t2, hst⟩ | ⟨q, hq0⟩
    · exact hnv hval
    · exact hq.no_step (hC.ev.step hst)
    · have := (hC.ev.fault hq0).kind_unique hq
      subst this
      obtain ⟨B1, htB1⟩ := hC.ev.typed ht1
      exact (hF F hRF T μ1 v S1 B1 hμ1 hfr1 (hC.sub _ hce).2 (hC.clean T _ hcl1).2 hv hok1 htB1
        _ _ hrun).1 hq0

/-- Where a run has come to a value, the value is `Ok R` and the store is written. -/
theorem Inv.value {μ : Store} {e : Term} {S : Ctx} {A : Ty} (h : Inv R T μ e)
    (hok : StoreOk S μ) (ht : HasType S [] e A) (hv : Value e) : e.Ok R ∧ SoundM R T μ := by
  rcases h with h | h
  · exact h
  · obtain ⟨C, F, v, t, μ1, S1, A1, hC, hRF, hv1, hce, hcl1, hμ1, hfr1, hok1, ht1, hrun, rfl, hnv⟩ :=
      h.run
    obtain ⟨B, htB⟩ := hC.ev.typed ht
    rcases progress hok htB with hval | ⟨μ2, t2, hst⟩ | ⟨q, hq0⟩
    · exact (hnv hval).elim
    · exact (hv.no_step (hC.ev.step hst)).elim
    · exact (hv.no_fault (hC.ev.fault hq0)).elim

theorem Inv.steps (hR : ClosedFns R) (hF : ∀ F, R F → FillsOwn R F) {μ μ' : Store} {e e' : Term}
    (hs : Steps μ e μ' e') :
    ∀ {S : Ctx} {A : Ty}, Inv R T μ e → e.Clean T → Framed T μ → StoreOk S μ →
      HasType S [] e A →
      ∃ S', Inv R T μ' e' ∧ e'.Clean T ∧ Framed T μ' ∧ StoreOk S' μ' ∧ HasType S' [] e' A := by
  induction hs with
  | refl => intro S A h hcl hfr hok ht; exact ⟨S, h, hcl, hfr, hok, ht⟩
  | step h _ ih =>
    intro S A hi hcl hfr hok ht
    obtain ⟨X, hok', ht'⟩ := preservation h hok ht
    obtain ⟨hcl', hfr', _⟩ := h.framed hcl hfr
    exact ih (hi.step hR hF hcl hfr hok ht h) hcl' hfr' hok' ht'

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
  obtain ⟨S', hi, hcl', _, hok', ht'⟩ := Inv.steps hR hF hs (.inl ⟨he, hμ⟩) hcl hfr hok ht
  exact ⟨hi.no_unwritten hF hcl' hok' ht', hi.value hok' ht'⟩

/--
**A program that allocates only through functions that fill what they
allocate never reads what was not written.** `R` is a set of closed
functions, each shown to be `FillsOwn R`. A closed, well-typed program whose only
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
