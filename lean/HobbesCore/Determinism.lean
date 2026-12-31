/-
Evaluation is a function: a term and a store take at most one step, to one
term and one store. So what one run of a program does, every run does.
-/
import HobbesCore.Semantics

namespace HobbesCore

/-- A value takes no step. -/
theorem Value.no_step {v : Term} (hv : Value v) : ∀ {μ μ' : Store} {e : Term}, ¬ Step μ v μ' e := by
  induction hv with
  | lit => intro _ _ _ hs; cases hs
  | lam => intro _ _ _ hs; cases hs
  | fixfn => intro _ _ _ hs; cases hs
  | loc => intro _ _ _ hs; cases hs
  | roll _ ih => intro _ _ _ hs; cases hs with | roll h => exact ih h
  | pack _ ih => intro _ _ _ hs; cases hs with | pack h => exact ih h
  | rtail _ ih => intro _ _ _ hs; cases hs with | rtail h => exact ih h

theorem Shared.not_obj {μ : Store} {s : Nat} (h : Shared μ (.loc s)) :
    ∃ cs, nth? μ s = some (.array cs) := by
  cases h with | arr h => exact ⟨_, h⟩

/-- A reference to a record is to one record, from one member on. -/
theorem RecRef.det {v : Term} {a k a' k' : Nat} (h : RecRef v a k) :
    RecRef v a' k' → a = a' ∧ k = k' := by
  induction h generalizing k' with
  | loc => intro h'; cases h'; exact ⟨rfl, rfl⟩
  | tail _ ih =>
    intro h'
    cases h' with
    | tail h'' => obtain ⟨rfl, rfl⟩ := ih h''; exact ⟨rfl, rfl⟩

theorem RecRef.value {v : Term} {a k : Nat} (h : RecRef v a k) : Value v := by
  induction h with
  | loc => exact .loc
  | tail _ ih => exact .rtail ih

/-- A reference to a record is not stored as it is. -/
theorem Shared.not_rec {μ : Store} {v : Term} {s k : Nat} {ls : List String} {cs : Cells}
    (h : Shared μ v) (hr : RecRef v s k) (hs : nth? μ s = some (.record ls cs)) : False := by
  cases hr with
  | loc => obtain ⟨_, ha⟩ := h.not_obj; rw [ha] at hs; cases hs
  | tail _ => cases h

/-- Storing values in cells has one outcome. -/
theorem CopyAll.det {μ μ1 : Store} {ds ss rs1 : Cells} (h1 : CopyAll μ ds ss μ1 rs1) :
    ∀ {μ2 : Store} {rs2 : Cells}, CopyAll μ ds ss μ2 rs2 → μ1 = μ2 ∧ rs1 = rs2 := by
  induction h1 with
  | nil => intro _ _ h2; cases h2; exact ⟨rfl, rfl⟩
  | unwritten _ ih =>
    intro _ _ h2; cases h2 with
    | unwritten h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
  | shared hsh _ ih =>
    intro _ _ h2
    cases h2 with
    | shared _ h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
    | recNew hr hs _ _ => exact (hsh.not_rec hr hs).elim
    | recInto hr _ hs _ _ _ => exact (hsh.not_rec hr hs).elim
    | farrNew hs _ _ => obtain ⟨_, ha⟩ := hsh.not_obj; rw [ha] at hs; cases hs
    | farrInto hs _ _ _ => obtain ⟨_, ha⟩ := hsh.not_obj; rw [ha] at hs; cases hs
    | varNew hs _ _ => obtain ⟨_, ha⟩ := hsh.not_obj; rw [ha] at hs; cases hs
    | varInto hs _ _ _ => obtain ⟨_, ha⟩ := hsh.not_obj; rw [ha] at hs; cases hs
    | varOver hs _ _ _ _ => obtain ⟨_, ha⟩ := hsh.not_obj; rw [ha] at hs; cases hs
  | recNew hr hs _ _ ih1 ih2 =>
    intro _ _ h2
    cases h2 with
    | shared hsh _ => exact (hsh.not_rec hr hs).elim
    | recNew hr' hs' c1 c2 =>
      obtain ⟨rfl, rfl⟩ := hr.det hr'
      rw [hs] at hs'; cases hs'
      obtain ⟨rfl, rfl⟩ := ih1 c1
      obtain ⟨rfl, rfl⟩ := ih2 c2
      exact ⟨rfl, rfl⟩
    | farrNew hs' _ _ => cases hr; rw [hs] at hs'; cases hs'
    | varNew hs' _ _ => cases hr; rw [hs] at hs'; cases hs'
  | recInto hr hd hs hc _ _ ih1 ih2 =>
    intro _ _ h2
    cases h2 with
    | shared hsh _ => exact (hsh.not_rec hr hs).elim
    | recInto hr' hd' hs' hc' c1 c2 =>
      obtain ⟨rfl, rfl⟩ := hr.det hr'
      obtain ⟨rfl, rfl⟩ := hd.det hd'
      rw [hs] at hs'; cases hs'
      rw [hc] at hc'; cases hc'
      obtain ⟨rfl, rfl⟩ := ih1 c1
      obtain ⟨rfl, rfl⟩ := ih2 c2
      exact ⟨rfl, rfl⟩
    | farrInto hs' _ _ _ => cases hr; rw [hs] at hs'; cases hs'
    | varInto hs' _ _ _ => cases hr; rw [hs] at hs'; cases hs'
    | varOver hs' _ _ _ _ => cases hr; rw [hs] at hs'; cases hs'
  | farrNew hs _ _ ih1 ih2 =>
    intro _ _ h2
    cases h2 with
    | shared hsh _ => obtain ⟨_, ha⟩ := hsh.not_obj; rw [ha] at hs; cases hs
    | farrNew hs' c1 c2 =>
      rw [hs] at hs'; cases hs'
      obtain ⟨rfl, rfl⟩ := ih1 c1
      obtain ⟨rfl, rfl⟩ := ih2 c2
      exact ⟨rfl, rfl⟩
    | recNew hr' hs' _ _ => cases hr'; rw [hs] at hs'; cases hs'
    | varNew hs' _ _ => rw [hs] at hs'; cases hs'
  | farrInto hs hc _ _ ih1 ih2 =>
    intro _ _ h2
    cases h2 with
    | shared hsh _ => obtain ⟨_, ha⟩ := hsh.not_obj; rw [ha] at hs; cases hs
    | farrInto hs' hc' c1 c2 =>
      rw [hs] at hs'; cases hs'
      rw [hc] at hc'; cases hc'
      obtain ⟨rfl, rfl⟩ := ih1 c1
      obtain ⟨rfl, rfl⟩ := ih2 c2
      exact ⟨rfl, rfl⟩
    | recInto hr' _ hs' _ _ _ => cases hr'; rw [hs] at hs'; cases hs'
    | varInto hs' _ _ _ => rw [hs] at hs'; cases hs'
    | varOver hs' _ _ _ _ => rw [hs] at hs'; cases hs'
  | varNew hs _ _ ih1 ih2 =>
    intro _ _ h2
    cases h2 with
    | shared hsh _ => obtain ⟨_, ha⟩ := hsh.not_obj; rw [ha] at hs; cases hs
    | varNew hs' c1 c2 =>
      rw [hs] at hs'; cases hs'
      obtain ⟨rfl, h⟩ := ih1 c1
      cases h
      obtain ⟨rfl, rfl⟩ := ih2 c2
      exact ⟨rfl, rfl⟩
    | recNew hr' hs' _ _ => cases hr'; rw [hs] at hs'; cases hs'
    | farrNew hs' _ _ => rw [hs] at hs'; cases hs'
  | varInto hs hc _ _ ih1 ih2 =>
    intro _ _ h2
    cases h2 with
    | shared hsh _ => obtain ⟨_, ha⟩ := hsh.not_obj; rw [ha] at hs; cases hs
    | varInto hs' hc' c1 c2 =>
      rw [hs] at hs'; cases hs'
      rw [hc] at hc'; cases hc'
      obtain ⟨rfl, h⟩ := ih1 c1
      cases h
      obtain ⟨rfl, rfl⟩ := ih2 c2
      exact ⟨rfl, rfl⟩
    | varOver hs' hc' hne _ _ =>
      rw [hs] at hs'; cases hs'
      rw [hc] at hc'; cases hc'
      exact (hne rfl).elim
    | recInto hr' _ hs' _ _ _ => cases hr'; rw [hs] at hs'; cases hs'
    | farrInto hs' _ _ _ => rw [hs] at hs'; cases hs'
  | varOver hs hc hne _ _ ih1 ih2 =>
    intro _ _ h2
    cases h2 with
    | shared hsh _ => obtain ⟨_, ha⟩ := hsh.not_obj; rw [ha] at hs; cases hs
    | varOver hs' hc' _ c1 c2 =>
      rw [hs] at hs'; cases hs'
      rw [hc] at hc'; cases hc'
      obtain ⟨rfl, h⟩ := ih1 c1
      cases h
      obtain ⟨rfl, rfl⟩ := ih2 c2
      exact ⟨rfl, rfl⟩
    | varInto hs' hc' _ _ =>
      rw [hs] at hs'; cases hs'
      rw [hc] at hc'; cases hc'
      exact (hne rfl).elim
    | recInto hr' _ hs' _ _ _ => cases hr'; rw [hs] at hs'; cases hs'
    | farrInto hs' _ _ _ => rw [hs] at hs'; cases hs'

/-- A value that is at hand, or plainly one, does not step. -/
macro "value_steps" : tactic => `(tactic| first
  | exact absurd ‹Step _ (.lit _) _ _› Value.lit.no_step
  | exact absurd ‹Step _ (.loc _) _ _› Value.loc.no_step
  | exact absurd ‹Step _ (.lam _) _ _› Value.lam.no_step
  | exact absurd ‹Step _ (.fixfn _) _ _› Value.fixfn.no_step
  | exact absurd ‹Step _ (.roll _) _ _› (Value.roll ‹Value _›).no_step
  | exact absurd ‹Step _ (.pack _) _ _› (Value.pack ‹Value _›).no_step
  | exact (Value.no_step ‹Value _› ‹Step _ _ _ _›).elim
  | exact absurd ‹Step _ _ _ _› (Value.no_step ‹Value _›)
  | exact absurd ‹Step _ _ _ _› (RecRef.value ‹RecRef _ _ _›).no_step)

/-- A term and a store take at most one step. -/
theorem Step.det {μ μ1 : Store} {e e1 : Term} (h1 : Step μ e μ1 e1) :
    ∀ {μ2 : Store} {e2 : Term}, Step μ e μ2 e2 → μ1 = μ2 ∧ e1 = e2 := by
  induction h1 with
  | op1Eval h => intro _ _ h2; cases h2 with
    | op1Eval h' => rw [h] at h'; cases h'; exact ⟨rfl, rfl⟩
    | op1 _ => value_steps
  | op2Eval h => intro _ _ h2; cases h2 with
    | op2Eval h' => rw [h] at h'; cases h'; exact ⟨rfl, rfl⟩
    | op2L _ => value_steps
    | op2R _ _ => value_steps
  | iteTrue => intro _ _ h2; cases h2 with
    | iteTrue => exact ⟨rfl, rfl⟩
    | ite _ => value_steps
  | iteFalse => intro _ _ h2; cases h2 with
    | iteFalse => exact ⟨rfl, rfl⟩
    | ite _ => value_steps
  | beta hv => intro _ _ h2; cases h2 with
    | beta _ => exact ⟨rfl, rfl⟩
    | appL _ => value_steps
    | appR _ _ => value_steps
  | betaFix hv => intro _ _ h2; cases h2 with
    | betaFix _ => exact ⟨rfl, rfl⟩
    | appL _ => value_steps
    | appR _ _ => value_steps
  | letV hv => intro _ _ h2; cases h2 with
    | letV _ => exact ⟨rfl, rfl⟩
    | let_ _ => value_steps
  | mkRecNil => intro _ _ h2; cases h2; exact ⟨rfl, rfl⟩
  | mkRecCons hv hf hr hc => intro _ _ h2; cases h2 with
    | mkRecCons _ hf' hr' hc' =>
      obtain ⟨rfl, rfl⟩ := hf.det hf'
      rw [hr] at hr'; cases hr'
      obtain ⟨rfl, rfl⟩ := hc.det hc'; exact ⟨rfl, rfl⟩
    | recConsL _ => value_steps
    | recConsR _ _ => value_steps
  | mkArgCons hv hf hr => intro _ _ h2; cases h2 with
    | mkArgCons _ hf' hr' =>
      obtain ⟨rfl, rfl⟩ := hf.det hf'
      rw [hr] at hr'; cases hr'; exact ⟨rfl, rfl⟩
    | argConsL _ => value_steps
    | argConsR _ _ => value_steps
  | projRead hf hr hi hc => intro _ _ h2; cases h2 with
    | projRead hf' hr' hi' hc' =>
      obtain ⟨rfl, rfl⟩ := hf.det hf'
      rw [hr] at hr'; cases hr'
      rw [hi] at hi'; cases hi'
      rw [hc] at hc'; cases hc'; exact ⟨rfl, rfl⟩
    | proj _ => value_steps
  | projWrite hv hf hr hi hd hc => intro _ _ h2; cases h2 with
    | projWrite _ hf' hr' hi' hd' hc' =>
      obtain ⟨rfl, rfl⟩ := hf.det hf'
      rw [hr] at hr'; cases hr'
      rw [hi] at hi'; cases hi'
      rw [hd] at hd'; cases hd'
      obtain ⟨rfl, h⟩ := hc.det hc'; cases h; exact ⟨rfl, rfl⟩
    | rsetE _ => value_steps
    | rsetV _ _ => value_steps
  | mkInj hv hc => intro _ _ h2; cases h2 with
    | mkInj _ hc' => obtain ⟨rfl, h⟩ := hc.det hc'; cases h; exact ⟨rfl, rfl⟩
    | inj _ => value_steps
  | caseHere hp => intro _ _ h2; cases h2 with
    | caseHere hp' => rw [hp] at hp'; cases hp'; exact ⟨rfl, rfl⟩
    | caseThere hp' hne => rw [hp] at hp'; cases hp'; exact (hne rfl).elim
    | vcase _ => value_steps
  | caseThere hp hne => intro _ _ h2; cases h2 with
    | caseHere hp' => rw [hp] at hp'; cases hp'; exact (hne rfl).elim
    | caseThere _ _ => exact ⟨rfl, rfl⟩
    | vcase _ => value_steps
  | mkNil => intro _ _ h2; cases h2; exact ⟨rfl, rfl⟩
  | mkCons hv hl hc => intro _ _ h2; cases h2 with
    | mkCons _ hl' hc' =>
      rw [hl] at hl'; cases hl'
      obtain ⟨rfl, rfl⟩ := hc.det hc'; exact ⟨rfl, rfl⟩
    | arrConsL _ => value_steps
    | arrConsR _ _ => value_steps
  | newArray hn => intro _ _ h2; cases h2 with
    | newArray _ => exact ⟨rfl, rfl⟩
    | anew _ => value_steps
  | newArrayZ hn => intro _ _ h2; cases h2 with
    | newArrayZ _ => exact ⟨rfl, rfl⟩
    | anewz _ => value_steps
  | cell hl hn hc => intro _ _ h2; cases h2 with
    | cell hl' _ hc' =>
      rw [hl] at hl'; cases hl'; rw [hc] at hc'; cases hc'; exact ⟨rfl, rfl⟩
    | cellNew hl' _ hc' => rw [hl] at hl'; cases hl'; rw [hc] at hc'; cases hc'
    | acellL _ => value_steps
    | acellR _ _ => value_steps
  | cellNew hl hn hc => intro _ _ h2; cases h2 with
    | cell hl' _ hc' => rw [hl] at hl'; cases hl'; rw [hc] at hc'; cases hc'
    | cellNew hl' _ hc' => exact ⟨rfl, rfl⟩
    | acellL _ => value_steps
    | acellR _ _ => value_steps
  | read hl hn hc => intro _ _ h2; cases h2 with
    | read hl' _ hc' =>
      rw [hl] at hl'; cases hl'
      rw [hc] at hc'; cases hc'; exact ⟨rfl, rfl⟩
    | aidxL _ => value_steps
    | aidxR _ _ => value_steps
  | length hl => intro _ _ h2; cases h2 with
    | length hl' => rw [hl] at hl'; cases hl'; exact ⟨rfl, rfl⟩
    | alen _ => value_steps
  | write hv hl hn hd hc => intro _ _ h2; cases h2 with
    | write _ hl' _ hd' hc' =>
      rw [hl] at hl'; cases hl'
      rw [hd] at hd'; cases hd'
      obtain ⟨rfl, h⟩ := hc.det hc'; cases h; exact ⟨rfl, rfl⟩
    | asetA _ => value_steps
    | asetI _ _ => value_steps
    | asetV _ _ _ => value_steps
  | newFarray => intro _ _ h2; cases h2; exact ⟨rfl, rfl⟩
  | newFarrayZ => intro _ _ h2; cases h2; exact ⟨rfl, rfl⟩
  | newRecord => intro _ _ h2; cases h2; exact ⟨rfl, rfl⟩
  | fread hl hn hc => intro _ _ h2; cases h2 with
    | fread hl' _ hc' =>
      rw [hl] at hl'; cases hl'
      rw [hc] at hc'; cases hc'; exact ⟨rfl, rfl⟩
    | fidxL _ => value_steps
    | fidxR _ _ => value_steps
  | flength hl => intro _ _ h2; cases h2 with
    | flength hl' => rw [hl] at hl'; cases hl'; exact ⟨rfl, rfl⟩
    | flen _ => value_steps
  | cut hl _ _ => intro _ _ h2; cases h2 with
    | cut hl' _ _ => rw [hl] at hl'; cases hl'; exact ⟨rfl, rfl⟩
    | acutA _ => value_steps
    | acutN _ _ => value_steps
  | fwrite hv hl hn hd hc => intro _ _ h2; cases h2 with
    | fwrite _ hl' _ hd' hc' =>
      rw [hl] at hl'; cases hl'
      rw [hd] at hd'; cases hd'
      obtain ⟨rfl, h⟩ := hc.det hc'; cases h; exact ⟨rfl, rfl⟩
    | fsetA _ => value_steps
    | fsetI _ _ => value_steps
    | fsetV _ _ _ => value_steps
  | unrollRoll hv => intro _ _ h2; cases h2 with
    | unrollRoll _ => exact ⟨rfl, rfl⟩
    | unroll _ => value_steps
  | vliftV hv => intro _ _ h2; cases h2 with
    | vliftV _ => exact ⟨rfl, rfl⟩
    | vlift _ => value_steps
  | unpackPack hv => intro _ _ h2; cases h2 with
    | unpackPack _ => exact ⟨rfl, rfl⟩
    | unpack _ => value_steps
  | op1 _ ih => intro _ _ h2; cases h2 with
    | op1Eval _ => value_steps
    | op1 h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
  | op2L _ ih => intro _ _ h2; cases h2 with
    | op2Eval _ => value_steps
    | op2L h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
    | op2R _ _ => value_steps
  | op2R _ _ ih => intro _ _ h2; cases h2 with
    | op2Eval _ => value_steps
    | op2L _ => value_steps
    | op2R _ h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
  | ite _ ih => intro _ _ h2; cases h2 with
    | iteTrue => value_steps
    | iteFalse => value_steps
    | ite h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
  | appL _ ih => intro _ _ h2; cases h2 with
    | beta _ => value_steps
    | betaFix _ => value_steps
    | appL h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
    | appR _ _ => value_steps
  | appR _ _ ih => intro _ _ h2; cases h2 with
    | beta _ => value_steps
    | betaFix _ => value_steps
    | appL _ => value_steps
    | appR _ h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
  | let_ _ ih => intro _ _ h2; cases h2 with
    | letV _ => value_steps
    | let_ h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
  | recConsL _ ih => intro _ _ h2; cases h2 with
    | mkRecCons _ _ _ _ => value_steps
    | recConsL h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
    | recConsR _ _ => value_steps
  | recConsR _ _ ih => intro _ _ h2; cases h2 with
    | mkRecCons _ _ _ _ => value_steps
    | recConsL _ => value_steps
    | recConsR _ h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
  | argConsL _ ih => intro _ _ h2; cases h2 with
    | mkArgCons _ _ _ => value_steps
    | argConsL h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
    | argConsR _ _ => value_steps
  | argConsR _ _ ih => intro _ _ h2; cases h2 with
    | mkArgCons _ _ _ => value_steps
    | argConsL _ => value_steps
    | argConsR _ h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
  | proj _ ih => intro _ _ h2; cases h2 with
    | projRead _ _ _ _ => value_steps
    | proj h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
  | rsetE _ ih => intro _ _ h2; cases h2 with
    | projWrite _ _ _ _ _ _ => value_steps
    | rsetE h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
    | rsetV _ _ => value_steps
  | rsetV _ _ ih => intro _ _ h2; cases h2 with
    | projWrite _ _ _ _ _ _ => value_steps
    | rsetE _ => value_steps
    | rsetV _ h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
  | inj _ ih => intro _ _ h2; cases h2 with
    | mkInj _ _ => value_steps
    | inj h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
  | vcase _ ih => intro _ _ h2; cases h2 with
    | caseHere _ => value_steps
    | caseThere _ _ => value_steps
    | vcase h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
  | absurd _ ih => intro _ _ h2; cases h2 with
    | absurd h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
  | arrConsL _ ih => intro _ _ h2; cases h2 with
    | mkCons _ _ _ => value_steps
    | arrConsL h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
    | arrConsR _ _ => value_steps
  | arrConsR _ _ ih => intro _ _ h2; cases h2 with
    | mkCons _ _ _ => value_steps
    | arrConsL _ => value_steps
    | arrConsR _ h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
  | aidxL _ ih => intro _ _ h2; cases h2 with
    | read _ _ _ => value_steps
    | aidxL h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
    | aidxR _ _ => value_steps
  | aidxR _ _ ih => intro _ _ h2; cases h2 with
    | read _ _ _ => value_steps
    | aidxL _ => value_steps
    | aidxR _ h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
  | alen _ ih => intro _ _ h2; cases h2 with
    | length _ => value_steps
    | alen h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
  | anew _ ih => intro _ _ h2; cases h2 with
    | newArray _ => value_steps
    | anew h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
  | anewz _ ih => intro _ _ h2; cases h2 with
    | newArrayZ _ => value_steps
    | anewz h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
  | acellL _ ih => intro _ _ h2; cases h2 with
    | cell _ _ _ => value_steps
    | cellNew _ _ _ => value_steps
    | acellL h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
    | acellR _ _ => value_steps
  | acellR _ _ ih => intro _ _ h2; cases h2 with
    | cell _ _ _ => value_steps
    | cellNew _ _ _ => value_steps
    | acellL _ => value_steps
    | acellR _ h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
  | asetA hs ih => intro _ _ h2; cases h2 with
    | write _ _ _ _ _ => value_steps
    | asetA h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
    | asetI _ _ => value_steps
    | asetV hva _ _ => exact (hva.no_step hs).elim
  | asetI _ _ ih => intro _ _ h2; cases h2 with
    | write _ _ _ _ _ => value_steps
    | asetA _ => value_steps
    | asetI _ h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
    | asetV _ _ _ => value_steps
  | asetV _ _ _ ih => intro _ _ h2; cases h2 with
    | write _ _ _ _ _ => value_steps
    | asetA _ => value_steps
    | asetI _ _ => value_steps
    | asetV _ _ h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
  | acutA hs ih => intro _ _ h2; cases h2 with
    | cut _ _ _ => value_steps
    | acutA h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
    | acutN hva _ => exact (hva.no_step hs).elim
  | acutN _ _ ih => intro _ _ h2; cases h2 with
    | cut _ _ _ => value_steps
    | acutA _ => value_steps
    | acutN _ h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
  | fidxL _ ih => intro _ _ h2; cases h2 with
    | fread _ _ _ => value_steps
    | fidxL h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
    | fidxR _ _ => value_steps
  | fidxR _ _ ih => intro _ _ h2; cases h2 with
    | fread _ _ _ => value_steps
    | fidxL _ => value_steps
    | fidxR _ h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
  | flen _ ih => intro _ _ h2; cases h2 with
    | flength _ => value_steps
    | flen h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
  | fsetA hs ih => intro _ _ h2; cases h2 with
    | fwrite _ _ _ _ _ => value_steps
    | fsetA h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
    | fsetI _ _ => value_steps
    | fsetV hva _ _ => exact (hva.no_step hs).elim
  | fsetI _ _ ih => intro _ _ h2; cases h2 with
    | fwrite _ _ _ _ _ => value_steps
    | fsetA _ => value_steps
    | fsetI _ h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
    | fsetV _ _ _ => value_steps
  | fsetV _ _ _ ih => intro _ _ h2; cases h2 with
    | fwrite _ _ _ _ _ => value_steps
    | fsetA _ => value_steps
    | fsetI _ _ => value_steps
    | fsetV _ _ h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
  | fcopy _ _ _ _ _ => intro _ _ h2; cases h2 with
    | fcopy _ _ _ _ _ => exact ⟨rfl, rfl⟩
    | fcopyA _ => value_steps
    | fcopyS _ _ => value_steps
    | fcopyN _ _ _ => value_steps
  | fcopyA hs ih => intro _ _ h2; cases h2 with
    | fcopy _ _ _ _ _ => value_steps
    | fcopyA h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
    | fcopyS _ _ => value_steps
    | fcopyN hva _ _ => exact (hva.no_step hs).elim
  | fcopyS _ _ ih => intro _ _ h2; cases h2 with
    | fcopy _ _ _ _ _ => value_steps
    | fcopyA _ => value_steps
    | fcopyS _ h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
    | fcopyN _ _ _ => value_steps
  | fcopyN _ _ _ ih => intro _ _ h2; cases h2 with
    | fcopy _ _ _ _ _ => value_steps
    | fcopyA _ => value_steps
    | fcopyS _ _ => value_steps
    | fcopyN _ _ h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
  | roll _ ih => intro _ _ h2; cases h2 with
    | roll h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
  | unroll _ ih => intro _ _ h2; cases h2 with
    | unrollRoll _ => value_steps
    | unroll h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
  | vlift _ ih => intro _ _ h2; cases h2 with
    | vliftV _ => value_steps
    | vlift h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
  | pack _ ih => intro _ _ h2; cases h2 with
    | pack h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
  | rtail _ ih => intro _ _ h2; cases h2 with
    | rtail h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩
  | unpack _ ih => intro _ _ h2; cases h2 with
    | unpackPack _ => value_steps
    | unpack h => obtain ⟨rfl, rfl⟩ := ih h; exact ⟨rfl, rfl⟩

/-- A value does not fail. -/
theorem Value.no_fault {v : Term} (hv : Value v) : ∀ {q : FaultKind} {μ : Store}, ¬ Fault q μ v := by
  induction hv with
  | lit => intro _ _ h; cases h
  | lam => intro _ _ h; cases h
  | fixfn => intro _ _ h; cases h
  | loc => intro _ _ h; cases h
  | rtail _ ih => intro _ _ h; cases h with | rtail h => exact ih h
  | roll _ ih => intro _ _ h; cases h with | roll h => exact ih h
  | pack _ ih => intro _ _ h; cases h with | pack h => exact ih h

macro "value_fails" : tactic => `(tactic| first
  | exact absurd ‹Fault _ _ (.lit _)› Value.lit.no_fault
  | exact absurd ‹Fault _ _ (.loc _)› Value.loc.no_fault
  | exact absurd ‹Fault _ _ (.lam _)› Value.lam.no_fault
  | exact absurd ‹Fault _ _ (.fixfn _)› Value.fixfn.no_fault
  | exact absurd ‹Fault _ _ (.roll _)› (Value.roll ‹Value _›).no_fault
  | exact absurd ‹Fault _ _ (.pack _)› (Value.pack ‹Value _›).no_fault
  | exact (Value.no_fault ‹Value _› ‹Fault _ _ _›).elim
  | exact ((RecRef.value ‹RecRef _ _ _›).no_fault ‹Fault _ _ _›).elim
  | exact (Value.no_step ‹Value _› ‹Step _ _ _ _›).elim
  | value_steps)

theorem nth?_ge {α : Type} {xs : List α} {n : Nat} {a : α} (h : nth? xs n = some a)
    (hn : xs.length ≤ n) : False :=
  Nat.lt_irrefl _ (Nat.lt_of_lt_of_le (nth?_lt xs n a h) hn)

/-- A term that is about to fail takes no step: failing and going on are
different things. -/
theorem Fault.no_step {q : FaultKind} {μ : Store} {e : Term} (hf : Fault q μ e) :
    ∀ {μ' : Store} {e' : Term}, ¬ Step μ e μ' e' := by
  induction hf with
  | readIndex hl hn => intro _ _ hs; cases hs with
    | read hl' h0 hc =>
      rw [hl] at hl'; cases hl'
      cases hn with
      | inl h => omega
      | inr h => exact nth?_ge hc h
    | aidxL _ => value_steps
    | aidxR _ _ => value_steps
  | readUnwritten hl _ hc => intro _ _ hs; cases hs with
    | read hl' _ hc' => rw [hl] at hl'; cases hl'; rw [hc] at hc'; cases hc'
    | aidxL _ => value_steps
    | aidxR _ _ => value_steps
  | writeIndex hv hl hn => intro _ _ hs; cases hs with
    | write _ hl' h0 hd _ =>
      rw [hl] at hl'; cases hl'
      cases hn with
      | inl h => omega
      | inr h => exact nth?_ge hd h
    | asetA _ => value_steps
    | asetI _ _ => value_steps
    | asetV _ _ h => exact hv.no_step h
  | cutLength hl hn => intro _ _ hs; cases hs with
    | cut hl' h0 hle =>
      rw [hl] at hl'; cases hl'
      cases hn with
      | inl h => omega
      | inr h => omega
    | acutA _ => value_steps
    | acutN _ _ => value_steps
  | freadIndex hl hn => intro _ _ hs; cases hs with
    | fread hl' h0 hc =>
      rw [hl] at hl'; cases hl'
      cases hn with
      | inl h => omega
      | inr h => exact nth?_ge hc h
    | fidxL _ => value_steps
    | fidxR _ _ => value_steps
  | freadUnwritten hl _ hc => intro _ _ hs; cases hs with
    | fread hl' _ hc' => rw [hl] at hl'; cases hl'; rw [hc] at hc'; cases hc'
    | fidxL _ => value_steps
    | fidxR _ _ => value_steps
  | fwriteIndex hv hl hn => intro _ _ hs; cases hs with
    | fwrite _ hl' h0 hd _ =>
      rw [hl] at hl'; cases hl'
      cases hn with
      | inl h => omega
      | inr h => exact nth?_ge hd h
    | fsetA _ => value_steps
    | fsetI _ _ => value_steps
    | fsetV _ _ h => exact hv.no_step h
  | fcopyCount hl hr hn => intro _ _ hs; cases hs with
    | fcopy hl' hr' h0 h1 h2 =>
      rw [hl] at hl'; cases hl'
      rw [hr] at hr'; cases hr'
      omega
    | fcopyA _ => value_steps
    | fcopyS _ _ => value_steps
    | fcopyN _ _ _ => value_steps
  | projUnwritten hf hr hi hc => intro _ _ hs; cases hs with
    | projRead hf' hr' hi' hc' =>
      obtain ⟨rfl, rfl⟩ := hf.det hf'
      rw [hr] at hr'; cases hr'; rw [hi] at hi'; cases hi'; rw [hc] at hc'; cases hc'
    | proj _ => value_steps
  | newNegative hn => intro _ _ hs; cases hs with
    | newArray h0 => omega
    | anew _ => value_steps
  | newNegativeZ hn => intro _ _ hs; cases hs with
    | newArrayZ h0 => omega
    | anewz _ => value_steps
  | cellIndex hl hn => intro _ _ hs; cases hs with
    | cell hl' h0 hc =>
      rw [hl] at hl'; cases hl'
      have := nth?_lt _ _ _ hc
      omega
    | cellNew hl' h0 hc =>
      rw [hl] at hl'; cases hl'
      have := nth?_lt _ _ _ hc
      omega
    | acellL _ => value_steps
    | acellR _ _ => value_steps
  | consFull hv hl hn => intro _ _ hs; cases hs with
    | mkCons _ hl' _ hlt => rw [hl] at hl'; cases hl'; omega
    | arrConsL _ => value_steps
    | arrConsR _ _ => value_steps
  | op2Undefined h => intro _ _ hs; cases hs with
    | op2Eval h' => rw [h] at h'; cases h'
    | op2L _ => value_steps
    | op2R _ _ => value_steps
  | op1 _ ih => intro _ _ hs; cases hs with
    | op1Eval _ => value_fails
    | op1 h => exact ih h
  | op2L _ ih => intro _ _ hs; cases hs with
    | op2Eval _ => value_fails
    | op2L h => exact ih h
    | op2R _ _ => value_fails
  | op2R _ _ ih => intro _ _ hs; cases hs with
    | op2Eval _ => value_fails
    | op2L _ => value_fails
    | op2R _ h => exact ih h
  | ite _ ih => intro _ _ hs; cases hs with
    | iteTrue => value_fails
    | iteFalse => value_fails
    | ite h => exact ih h
  | appL _ ih => intro _ _ hs; cases hs with
    | beta _ => value_fails
    | betaFix _ => value_fails
    | appL h => exact ih h
    | appR _ _ => value_fails
  | appR _ _ ih => intro _ _ hs; cases hs with
    | beta _ => value_fails
    | betaFix _ => value_fails
    | appL _ => value_fails
    | appR _ h => exact ih h
  | let_ _ ih => intro _ _ hs; cases hs with
    | letV _ => value_fails
    | let_ h => exact ih h
  | recConsL _ ih => intro _ _ hs; cases hs with
    | mkRecCons _ _ _ _ => value_fails
    | recConsL h => exact ih h
    | recConsR _ _ => value_fails
  | recConsR _ _ ih => intro _ _ hs; cases hs with
    | mkRecCons _ _ _ _ => value_fails
    | recConsL _ => value_fails
    | recConsR _ h => exact ih h
  | argConsL _ ih => intro _ _ hs; cases hs with
    | mkArgCons _ _ _ => value_fails
    | argConsL h => exact ih h
    | argConsR _ _ => value_fails
  | argConsR _ _ ih => intro _ _ hs; cases hs with
    | mkArgCons _ _ _ => value_fails
    | argConsL _ => value_fails
    | argConsR _ h => exact ih h
  | proj _ ih => intro _ _ hs; cases hs with
    | projRead _ _ _ _ => value_fails
    | proj h => exact ih h
  | rsetE _ ih => intro _ _ hs; cases hs with
    | projWrite _ _ _ _ _ _ => value_fails
    | rsetE h => exact ih h
    | rsetV _ _ => value_fails
  | rsetV _ _ ih => intro _ _ hs; cases hs with
    | projWrite _ _ _ _ _ _ => value_fails
    | rsetE _ => value_fails
    | rsetV _ h => exact ih h
  | inj _ ih => intro _ _ hs; cases hs with
    | mkInj _ _ => value_fails
    | inj h => exact ih h
  | vcase _ ih => intro _ _ hs; cases hs with
    | caseHere _ => value_fails
    | caseThere _ _ => value_fails
    | vcase h => exact ih h
  | absurd _ ih => intro _ _ hs; cases hs with
    | absurd h => exact ih h
  | arrConsL _ ih => intro _ _ hs; cases hs with
    | mkCons _ _ _ => value_fails
    | arrConsL h => exact ih h
    | arrConsR _ _ => value_fails
  | arrConsR _ _ ih => intro _ _ hs; cases hs with
    | mkCons _ _ _ => value_fails
    | arrConsL _ => value_fails
    | arrConsR _ h => exact ih h
  | aidxL _ ih => intro _ _ hs; cases hs with
    | read _ _ _ => value_fails
    | aidxL h => exact ih h
    | aidxR _ _ => value_fails
  | aidxR _ _ ih => intro _ _ hs; cases hs with
    | read _ _ _ => value_fails
    | aidxL _ => value_fails
    | aidxR _ h => exact ih h
  | alen _ ih => intro _ _ hs; cases hs with
    | length _ => value_fails
    | alen h => exact ih h
  | anew _ ih => intro _ _ hs; cases hs with
    | newArray _ => value_fails
    | anew h => exact ih h
  | anewz _ ih => intro _ _ hs; cases hs with
    | newArrayZ _ => value_fails
    | anewz h => exact ih h
  | acellL _ ih => intro _ _ hs; cases hs with
    | cell _ _ _ => value_fails
    | cellNew _ _ _ => value_fails
    | acellL h => exact ih h
    | acellR _ _ => value_fails
  | acellR _ _ ih => intro _ _ hs; cases hs with
    | cell _ _ _ => value_fails
    | cellNew _ _ _ => value_fails
    | acellL _ => value_fails
    | acellR _ h => exact ih h
  | asetA hf ih => intro _ _ hs; cases hs with
    | write _ _ _ _ _ => value_fails
    | asetA h => exact ih h
    | asetI _ _ => value_fails
    | asetV hva _ _ => exact hva.no_fault hf
  | asetI _ _ ih => intro _ _ hs; cases hs with
    | write _ _ _ _ _ => value_fails
    | asetA _ => value_fails
    | asetI _ h => exact ih h
    | asetV _ _ _ => value_fails
  | asetV _ _ hf ih => intro _ _ hs; cases hs with
    | write hv _ _ _ _ => exact hv.no_fault hf
    | asetA _ => value_fails
    | asetI _ _ => value_fails
    | asetV _ _ h => exact ih h
  | acutA hf ih => intro _ _ hs; cases hs with
    | cut _ _ _ => value_fails
    | acutA h => exact ih h
    | acutN hva _ => exact hva.no_fault hf
  | acutN _ _ ih => intro _ _ hs; cases hs with
    | cut _ _ _ => value_fails
    | acutA _ => value_fails
    | acutN _ h => exact ih h
  | fidxL _ ih => intro _ _ hs; cases hs with
    | fread _ _ _ => value_fails
    | fidxL h => exact ih h
    | fidxR _ _ => value_fails
  | fidxR _ _ ih => intro _ _ hs; cases hs with
    | fread _ _ _ => value_fails
    | fidxL _ => value_fails
    | fidxR _ h => exact ih h
  | flen _ ih => intro _ _ hs; cases hs with
    | flength _ => value_fails
    | flen h => exact ih h
  | fsetA hf ih => intro _ _ hs; cases hs with
    | fwrite _ _ _ _ _ => value_fails
    | fsetA h => exact ih h
    | fsetI _ _ => value_fails
    | fsetV hva _ _ => exact hva.no_fault hf
  | fsetI _ _ ih => intro _ _ hs; cases hs with
    | fwrite _ _ _ _ _ => value_fails
    | fsetA _ => value_fails
    | fsetI _ h => exact ih h
    | fsetV _ _ _ => value_fails
  | fsetV _ _ hf ih => intro _ _ hs; cases hs with
    | fwrite hv _ _ _ _ => exact hv.no_fault hf
    | fsetA _ => value_fails
    | fsetI _ _ => value_fails
    | fsetV _ _ h => exact ih h
  | fcopyA hf ih => intro _ _ hs; cases hs with
    | fcopy _ _ _ _ _ => value_fails
    | fcopyA h => exact ih h
    | fcopyS _ _ => value_fails
    | fcopyN hva _ _ => exact hva.no_fault hf
  | fcopyS _ _ ih => intro _ _ hs; cases hs with
    | fcopy _ _ _ _ _ => value_fails
    | fcopyA _ => value_fails
    | fcopyS _ h => exact ih h
    | fcopyN _ _ _ => value_fails
  | fcopyN _ _ hf ih => intro _ _ hs; cases hs with
    | fcopy _ _ _ _ _ => exact Value.lit.no_fault hf
    | fcopyA _ => value_fails
    | fcopyS _ _ => value_fails
    | fcopyN _ _ h => exact ih h
  | roll _ ih => intro _ _ hs; cases hs with
    | roll h => exact ih h
  | unroll _ ih => intro _ _ hs; cases hs with
    | unrollRoll _ => value_fails
    | unroll h => exact ih h
  | vlift _ ih => intro _ _ hs; cases hs with
    | vliftV _ => value_fails
    | vlift h => exact ih h
  | pack _ ih => intro _ _ hs; cases hs with
    | pack h => exact ih h
  | rtail _ ih => intro _ _ hs; cases hs with
    | rtail h => exact ih h
  | unpack _ ih => intro _ _ hs; cases hs with
    | unpackPack _ => value_fails
    | unpack h => exact ih h

/-- Every run of a term that has a run to a value is the start of that run. -/
theorem Steps.toward {μ μv : Store} {e v : Term} (hv : Value v) (h : Steps μ e μv v) :
    ∀ {μ' : Store} {e' : Term}, Steps μ e μ' e' → Steps μ' e' μv v := by
  induction h with
  | refl => intro _ _ h'; cases h' with
    | refl => exact .refl
    | step hs _ => exact (hv.no_step hs).elim
  | step hs _ ih => intro _ _ h'; cases h' with
    | refl => exact .step hs ‹_›
    | step hs' rest => obtain ⟨rfl, rfl⟩ := hs.det hs'; exact ih hv rest

/-- A term that has a run to a value never fails, wherever a run of it has got to. -/
theorem Steps.never_fails {μ μv μ' : Store} {e v e' : Term} (hv : Value v) (h : Steps μ e μv v)
    (h' : Steps μ e μ' e') {q : FaultKind} : ¬ Fault q μ' e' := by
  intro hf
  cases h.toward hv h' with
  | refl => exact hv.no_fault hf
  | step hs _ => exact hf.no_step hs

theorem Fault.of_value {q : FaultKind} {μ : Store} {v : Term} (hv : Value v)
    (hf : Fault q μ v) : False := hv.no_fault hf

theorem Fault.index_or_cell {μ : Store} {l : Nat} {cs cs' : Cells} {n : Int64}
    (hn : n.toInt < 0 ∨ cs.length ≤ n.toInt.toNat) (hc : nth? cs' n.toInt.toNat = some none)
    (h0 : 0 ≤ n.toInt) (hl : nth? μ l = some (.array cs))
    (hl' : nth? μ l = some (.array cs')) : False := by
  rw [hl] at hl'; cases hl'
  cases hn with
  | inl h => omega
  | inr h => exact nth?_ge hc h

theorem Fault.findex_or_cell {μ : Store} {l : Nat} {cs cs' : Cells} {n : Int64}
    (hn : n.toInt < 0 ∨ cs.length ≤ n.toInt.toNat) (hc : nth? cs' n.toInt.toNat = some none)
    (h0 : 0 ≤ n.toInt) (hl : nth? μ l = some (.farray cs))
    (hl' : nth? μ l = some (.farray cs')) : False := by
  rw [hl] at hl'; cases hl'
  cases hn with
  | inl h => omega
  | inr h => exact nth?_ge hc h

/-- A term that is about to fail is about to fail in one way. -/
theorem Fault.kind_unique {q : FaultKind} {μ : Store} {e : Term} (h1 : Fault q μ e) :
    ∀ {q' : FaultKind}, Fault q' μ e → q = q' := by
  induction h1 <;> intro _ h2 <;> cases h2 <;>
    first
    | rfl
    | (apply_assumption; assumption)
    | exact (Fault.index_or_cell ‹_ ∨ _› ‹nth? _ _ = some none› ‹(0 : Int) ≤ _› ‹_› ‹_›).elim
    | exact (Fault.findex_or_cell ‹_ ∨ _› ‹nth? _ _ = some none› ‹(0 : Int) ≤ _› ‹_› ‹_›).elim
    | value_fails
    | (exfalso; solve_by_elim [Fault.of_value, Value.lit, Value.loc])

/-- Every run of a term that has a run to where it takes no step is the start of that run. -/
theorem Steps.toward_stuck {μ μf : Store} {e ef : Term}
    (hstuck : ∀ μ'' e'', ¬ Step μf ef μ'' e'') (h : Steps μ e μf ef) :
    ∀ {μ' : Store} {e' : Term}, Steps μ e μ' e' → Steps μ' e' μf ef := by
  induction h with
  | refl => intro _ _ h'; cases h' with
    | refl => exact .refl
    | step hs _ => exact (hstuck _ _ hs).elim
  | step hs _ ih => intro _ _ h'; cases h' with
    | refl => exact .step hs ‹_›
    | step hs' rest => obtain ⟨rfl, rfl⟩ := hs.det hs'; exact ih hstuck rest

/--
A term that has a run to where it is about to fail in one way is never about
to fail in another, wherever a run of it has got to.
-/
theorem Steps.fails_only {μ μf μ' : Store} {e ef e' : Term} {q q' : FaultKind}
    (h : Steps μ e μf ef) (hf : Fault q μf ef) (h' : Steps μ e μ' e') (hf' : Fault q' μ' e') :
    q' = q := by
  cases h.toward_stuck (fun _ _ => hf.no_step) h' with
  | refl => exact hf'.kind_unique hf
  | step hs _ => exact (hf'.no_step hs).elim

end HobbesCore
