/-
`zip` in the registry of functions that fill what they allocate.

    zip xs ys = do {
      n = min(size(xs), size(ys));
      r = newArray(n);
      eachRangeC(\i.do{r[i].0 <- element(xs, i); r[i].1 <- element(ys, i);}, 0L, n);
      return r
    }

at two arrays, where `size` is the length and `element` a checked read. The
array is one of pairs, and the loop writes the two members of each cell in
turn: the first write to a cell gives it a record with neither member written
(`Term.acell`, `Step.cellNew`), and the second writes the other member of
that record. Nothing in the loop is code that `zip` was handed, so there is
one run and it is followed to its end: `HobbesCore/FillMembers.lean` has what
is said of the store on the way.
-/
import HobbesCore.FillMembers

namespace HobbesCore

variable {R : Term → Prop}

/-- The closure `zip` hands to `eachRangeC`:
`\i.do{r[i].0 <- element(xs, i); r[i].1 <- element(ys, i);}`. -/
def zipRLam : Term :=
  .lam (.let_ (.proj (.proj (.var 0) ".f0") ".f2")
    (.let_ (.proj (.proj (.var 1) ".f0") ".f1")
      (.let_ (.proj (.proj (.var 2) ".f0") ".f0")
        (.let_ (.proj (.var 3) ".f1")
          (.let_ (.rset (.acell .checked [".f0", ".f1"] (.var 3) (.var 0)) ".f0"
              (.app elementFn
                (.argCons ".f0" (.var 1)
                  (.argCons ".f1" (.var 0)
                    .recNil))))
            (.let_ (.rset (.acell .checked [".f0", ".f1"] (.var 4) (.var 1)) ".f1"
                (.app elementFn
                  (.argCons ".f0" (.var 3)
                    (.argCons ".f1" (.var 1)
                      .recNil))))
              (.lit .unit)))))))

@[unfolds] theorem zipRLam_subst (σ : Nat → Term) : zipRLam.subst σ = zipRLam := rfl

@[unfolds] theorem zipRLam_rename (ξ : Nat → Nat) : zipRLam.rename ξ = zipRLam := rfl

@[simp] theorem zipRLam_ok : zipRLam.Ok R := by
  simp [zipRLam, elementFn, Term.Ok]

/-- The closure, as `zip` makes it from its arguments `a` and the new array `r`. -/
@[irreducible] def zipRClo (a r : Term) : Term :=
  (.pack (.recCons ".f0" zipRLam
    (.recCons ".f1" (.recCons ".f0" (.proj a ".f0")
        (.recCons ".f1" (.proj a ".f1")
          (.recCons ".f2" r .recNil)))
      .recNil)))

@[unfolds] theorem zipRClo_subst (a r : Term) (σ : Nat → Term) :
    (zipRClo a r).subst σ = zipRClo (a.subst σ) (r.subst σ) := by
  unfold zipRClo
  simp only [unfolds]

@[unfolds] theorem zipRClo_rename (a r : Term) (ξ : Nat → Nat) :
    (zipRClo a r).rename ξ = zipRClo (a.rename ξ) (r.rename ξ) := by
  unfold zipRClo
  simp only [unfolds]

def zipFn : Term :=
  .fixfn (.let_ (.app minFn
      (.argCons ".f0" (.alen (.proj (.var 0) ".f0"))
        (.argCons ".f1" (.alen (.proj (.var 0) ".f1")) .recNil)))
    (.let_ (.anew (.var 0))
      (.let_ (.app eachRangeCFn
          (.argCons ".f0" (zipRClo (.var 2) (.var 0))
            (.argCons ".f1" (.lit (.long 0))
              (.argCons ".f2" (.var 1) .recNil))))
        (.var 1))))

/-- `zip` does not cut an array. -/
theorem zipFn_noCut : zipFn.noCut = true := by
  unfold zipFn zipRClo
  rfl

theorem zipFn_callv {μ : Store} {v : Term} [Closed v] (hv : Value v) :
    Step μ (.app zipFn v) μ
  (.let_ (.app minFn
      (.argCons ".f0" (.alen (.proj v ".f0"))
        (.argCons ".f1" (.alen (.proj v ".f1")) .recNil)))
    (.let_ (.anew (.var 0))
      (.let_ (.app eachRangeCFn
          (.argCons ".f0" (zipRClo v (.var 0))
            (.argCons ".f1" (.lit (.long 0))
              (.argCons ".f2" (.var 1) .recNil))))
        (.var 1)))) := by
  have h : Step μ (.app zipFn v) μ _ := Step.betaFix (b := _) hv
  simp only [unfolds] at h
  exact h

/-- Making the closure: the records it is made of are written, and nothing else is changed. -/
theorem zipRClo_steps {μ : Store} {v : Term} {b j k0 k1 xs ys r : Nat} {ls : List String}
    {cs scs tcs rcs : Cells} (hv : RecRef v b j) (hb : nth? μ b = some (.record ls cs))
    (hi0 : idx? (viewLabels ls j) ".f0" = some k0)
    (hc0 : nth? cs (k0 + j) = some (some (.loc xs)))
    (hi1 : idx? (viewLabels ls j) ".f1" = some k1)
    (hc1 : nth? cs (k1 + j) = some (some (.loc ys)))
    (hxs : nth? μ xs = some (.array scs)) (hys : nth? μ ys = some (.array tcs))
    (hr : nth? μ r = some (.array rcs)) :
    ∃ μ2 p env, Steps μ (zipRClo v (.loc r)) μ2 (.pack (.loc p)) ∧
      nth? μ2 p = some (.record [".f0", ".f1"] [some zipRLam, some (.loc env)]) ∧
      nth? μ2 env = some (.record [".f0", ".f1", ".f2"]
        [some (.loc xs), some (.loc ys), some (.loc r)]) ∧
      Ext μ μ2 ∧
      ∀ (μ0 : Store) (r' i : Nat) (cs' : Cells) (H : Nat → Prop),
        RecFill R μ0 r' i cs' H μ → RecFill R μ0 r' i cs' H μ2 := by
  refine ⟨?store, ?pp, ?ee, ?run, ?g1, ?g2, ?g3, ?g4⟩
  case run =>
    unfold zipRClo
    stps
    exact .refl
  case g1 => sto
  case g2 => sto
  case g3 => grows
  case g4 => intro μ0 r' i cs' H h; rcf

/-- What is at an address is there after the first write to a member of a cell of another. -/
theorem keep_cellNew {μ : Store} {l r i : Nat} {o o' : Obj} {c : Option Term}
    (h : nth? μ l = some o) (hne : l ≠ r) : nth? (setCell (μ ++ [o']) r i c) l = some o :=
  (nth?_setCell_ne hne).trans (nth?_append_left _ _ _ _ h)

/-- What is at an address is there after a write to a member of another, in a longer store. -/
theorem keep_set {μ μ' : Store} {l q k : Nat} {o : Obj} {v : Option Term}
    (h : nth? μ l = some o) (hne : l ≠ q) (e : Ext μ μ') : nth? (setCell μ' q k v) l = some o :=
  (nth?_setCell_ne hne).trans (e.nth h)

/-- The second argument of `eachRangeC`'s closure, as `zip`'s loop leaves it: the write of `.f1`. -/
def zipSnd (r ys : Nat) (i : Int64) : Term :=
  .let_ (.rset (.acell .checked [".f0", ".f1"] (.loc r) (.lit (.long i))) ".f1"
      (.app elementFn
        (.argCons ".f0" (.loc ys)
          (.argCons ".f1" (.lit (.long i))
            .recNil))))
    (.lit .unit)

set_option maxHeartbeats 8000000 in
/--
`eachRangeC(c, i, n)`, for `c` the closure `zip` makes and `r` an array of `n`
cells with those below `i` written and nothing written to the rest: it runs
to `()` with both members of every cell written.
-/
theorem zipLoop_runs {μ0 : Store} {S0 : Ctx} {T : Nat → Prop} {r n xs ys p env : Nat}
    {scs tcs : Cells} (hμ0 : SoundM R T μ0) (hok0 : StoreOk S0 μ0) (hn : n < 2 ^ 63)
    (hxs : nth? μ0 xs = some (.array scs)) (hys : nth? μ0 ys = some (.array tcs))
    (hsx : cellsOk R scs) (hsy : cellsOk R tcs) (hnx : n ≤ scs.length) (hny : n ≤ tcs.length) :
    ∀ (k i : Nat) (μ : Store) (cs : Cells) (a : Nat) (S : Ctx) (A : Ty), i + k = n →
      cs.length = n → (∀ j, i ≤ j → j < n → nth? cs j = some none) →
      nth? μ a = some (.record [".f0", ".f1", ".f2"]
        [some (.pack (.loc p)), some (.lit (.long (Int64.ofNat i))),
          some (.lit (.long (Int64.ofNat n)))]) →
      nth? μ p = some (.record [".f0", ".f1"] [some zipRLam, some (.loc env)]) →
      nth? μ env = some (.record [".f0", ".f1", ".f2"]
        [some (.loc xs), some (.loc ys), some (.loc r)]) →
      RecFill R μ0 r i cs (fun _ => False) μ → StoreOk S μ →
      HasType S [] (.app eachRangeCFn (.loc a)) A →
      ∃ μ' cs', Steps μ (.app eachRangeCFn (.loc a)) μ' (.lit .unit) ∧ cs'.length = n ∧
        RecFill R μ0 r n cs' (fun _ => False) μ'
  | 0, i, μ, cs, a, S, A, hik, hlen, hblank, ha, hp, henv, hrf, hok, ht => by
    have hin : i = n := by omega
    subst hin
    have hnlt := int64_ofNat_not_lt hn hn (Nat.le_refl _)
    refine ⟨μ, cs, ?_, hlen, hrf⟩
    apply Steps.step eachRangeCFn_call
    stps
    exact .refl
  | k + 1, i, μ, cs, a, S, A, hik, hlen, hblank, ha, hp, henv, hrf, hok, ht => by
    have hin : i < n := by omega
    have hi63 : i < 2 ^ 63 := by omega
    obtain ⟨hi0, hii⟩ := int64_ofNat_toInt hi63
    have hlt := int64_ofNat_lt hn hin
    have hlo := hrf.lo
    have hxs0 := nth?_lt _ _ _ hxs
    have hys0 := nth?_lt _ _ _ hys
    have hxs' : nth? μ xs = some (.array scs) := by rw [hrf.old xs hxs0]; exact hxs
    have hys' : nth? μ ys = some (.array tcs) := by rw [hrf.old ys hys0]; exact hys
    have hr := hrf.arr
    have hrl := nth?_lt _ _ _ hr
    have hal := nth?_lt _ _ _ ha
    have hpl := nth?_lt _ _ _ hp
    have hel := nth?_lt _ _ _ henv
    obtain ⟨x, hx⟩ := cellsOk_written scs hsx i (by omega)
    obtain ⟨y, hy⟩ := cellsOk_written tcs hsy i (by omega)
    have hxo : x.Ok R := cellsOk_nth _ _ _ hsx hx
    have hyo : y.Ok R := cellsOk_nth _ _ _ hsy hy
    have hxc : x.Clean (fun l => μ0.length ≤ l) :=
      (hok0.closed hxs : CellsClean _ _) x (nth?_mem _ _ _ hx)
    have hyc : y.Clean (fun l => μ0.length ≤ l) :=
      (hok0.closed hys : CellsClean _ _) y (nth?_mem _ _ _ hy)
    have hcn : nth? cs (Int64.ofNat i).toInt.toNat = some none := by
      rw [hii]; exact hblank i (Nat.le_refl _) hin
    have hx' : nth? scs (Int64.ofNat i).toInt.toNat = some (some x) := by rw [hii]; exact hx
    have hy' : nth? tcs (Int64.ofNat i).toInt.toNat = some (some y) := by rw [hii]; exact hy
    have har : a ≠ r := ne_of_obj ha hr (fun e => by cases e)
    have hpr : p ≠ r := ne_of_obj hp hr (fun e => by cases e)
    have her : env ≠ r := ne_of_obj henv hr (fun e => by cases e)
    -- up to the first write to a member of cell `i`
    have hseg1 : ∃ μc, Steps μ (.app eachRangeCFn (.loc a)) μc
          (.let_ (.let_ (.rset
              (.acell .checked [".f0", ".f1"] (.loc r) (.lit (.long (Int64.ofNat i)))) ".f0"
              (.app elementFn
                (.argCons ".f0" (.loc xs)
                  (.argCons ".f1" (.lit (.long (Int64.ofNat i)))
                    .recNil))))
            (zipSnd r ys (Int64.ofNat i))) (zipRest a)) ∧
        Ext μ μc ∧ RecFill R μ0 r i cs (fun _ => False) μc := by
      refine ⟨?st1, ?run1, ?ext1, ?rf1⟩
      case run1 =>
        apply Steps.step eachRangeCFn_call
        stps
        call
        stps
        exact .refl
      case ext1 => grows
      case rf1 => rcf
    obtain ⟨μc, hseg1, hext1, hrf1⟩ := hseg1
    obtain ⟨S1, hok1, ht1⟩ := hseg1.preserves hok ht
    have hcl := hext1.length_le
    -- the cell is given a record with neither member written
    have hnew : Step μc
        (.let_ (.let_ (.rset
            (.acell .checked [".f0", ".f1"] (.loc r) (.lit (.long (Int64.ofNat i)))) ".f0"
            (.app elementFn
              (.argCons ".f0" (.loc xs)
                (.argCons ".f1" (.lit (.long (Int64.ofNat i)))
                  .recNil))))
          (zipSnd r ys (Int64.ofNat i))) (zipRest a))
        (setCell (μc ++ [.record [".f0", ".f1"] [none, none]]) r i (some (.loc μc.length)))
        (.let_ (.let_ (.rset (.loc μc.length) ".f0"
            (.app elementFn
              (.argCons ".f0" (.loc xs)
                (.argCons ".f1" (.lit (.long (Int64.ofNat i)))
                  .recNil))))
          (zipSnd r ys (Int64.ofNat i))) (zipRest a)) := by
      have h := Step.cellNew (k := .checked) (ls := [".f0", ".f1"]) (hext1.nth hr) hi0 hcn
      rw [hii] at h
      exact .let_ (.let_ (.rsetE h))
    obtain ⟨Sd, hokd, htd⟩ := preservation hnew hok1 ht1
    have hrfd : RecFill R μ0 r i (setNth cs i (some (.loc μc.length))) (fun l => l = μc.length)
        (setCell (μc ++ [.record [".f0", ".f1"] [none, none]]) r i (some (.loc μc.length))) :=
      hrf1.cellNew (ls := [".f0", ".f1"])
    have hb0 : μ0.length ≤ μc.length := by omega
    have hbr : μc.length ≠ r := by omega
    have hci : nth? (setNth cs i (some (.loc μc.length))) i = some (some (.loc μc.length)) :=
      nth?_setNth_eq cs i _ (by omega)
    have hbd : nth? (setCell (μc ++ [.record [".f0", ".f1"] [none, none]]) r i
        (some (.loc μc.length))) μc.length = some (.record [".f0", ".f1"] [none, none]) :=
      (nth?_setCell_ne hbr).trans (nth?_append_length _ _)
    have hxsd := keep_cellNew (o' := .record [".f0", ".f1"] [none, none]) (i := i)
      (c := some (.loc μc.length)) (hext1.nth hxs') (by omega : xs ≠ r)
    have hysd := keep_cellNew (o' := .record [".f0", ".f1"] [none, none]) (i := i)
      (c := some (.loc μc.length)) (hext1.nth hys') (by omega : ys ≠ r)
    have had := keep_cellNew (o' := .record [".f0", ".f1"] [none, none]) (i := i)
      (c := some (.loc μc.length)) (hext1.nth ha) har
    have hpd := keep_cellNew (o' := .record [".f0", ".f1"] [none, none]) (i := i)
      (c := some (.loc μc.length)) (hext1.nth hp) hpr
    have hed := keep_cellNew (o' := .record [".f0", ".f1"] [none, none]) (i := i)
      (c := some (.loc μc.length)) (hext1.nth henv) her
    generalize hbdef : μc.length = b at *
    generalize hμd : setCell (μc ++ [.record [".f0", ".f1"] [none, none]]) r i
      (some (.loc b)) = μd at *
    generalize hcs' : setNth cs i (some (.loc b)) = cs' at *
    have hci' : nth? cs' (Int64.ofNat i).toInt.toNat = some (some (.loc b)) := by
      rw [hii]; exact hci
    -- up to the write of the first member
    have hseg2 : ∃ μe, Steps μd
          (.let_ (.let_ (.rset (.loc b) ".f0"
              (.app elementFn
                (.argCons ".f0" (.loc xs)
                  (.argCons ".f1" (.lit (.long (Int64.ofNat i)))
                    .recNil))))
            (zipSnd r ys (Int64.ofNat i))) (zipRest a)) μe
          (.let_ (.let_ (.rset (.loc b) ".f0" x) (zipSnd r ys (Int64.ofNat i))) (zipRest a)) ∧
        Ext μd μe ∧ RecFill R μ0 r i cs' (fun l => l = b) μe := by
      refine ⟨?st2, ?run2, ?ext2, ?rf2⟩
      case run2 =>
        stps
        call
        stps
        exact .refl
      case ext2 => grows
      case rf2 => rcf
    obtain ⟨μe, hseg2, hext2, hrf2⟩ := hseg2
    obtain ⟨Se, hoke, hte⟩ := hseg2.preserves hokd htd
    obtain ⟨hxv, B1, hxt⟩ := hoke.arrCell (hext2.nth hxsd) hx
    obtain ⟨μe1, x', hcopy1, hextc1⟩ := copy_blank hoke hxv hxt
    obtain ⟨hrf2c, hx'o⟩ := hrf2.copy hμ0 hok0 hxo hxc hcopy1 hextc1
    have hrff := hrf2c.setCur hb0 hbr 0 (some x')
    have hw1 : Step μe
        (.let_ (.let_ (.rset (.loc b) ".f0" x) (zipSnd r ys (Int64.ofNat i))) (zipRest a))
        (setCell μe1 b 0 (some x'))
        (.let_ (.let_ (.lit .unit) (zipSnd r ys (Int64.ofNat i))) (zipRest a)) :=
      .let_ (.let_ (.projWrite hxv .loc (hext2.nth hbd)
        (rfl : idx? (viewLabels [".f0", ".f1"] 0) ".f0" = some 0)
        (rfl : nth? [none, none] (0 + 0) = some none) hcopy1))
    obtain ⟨Sf, hokf, htf⟩ := preservation hw1 hoke hte
    have hrf := hrff.arr
    have hbf : nth? (setCell μe1 b 0 (some x')) b = some (.record [".f0", ".f1"] [some x', none]) :=
      nth?_setCell_record (hextc1.nth (hext2.nth hbd))
    have hysf := keep_set (k := 0) (v := some x') (hext2.nth hysd) (by omega : ys ≠ b) hextc1
    have haf := keep_set (k := 0) (v := some x') (hext2.nth had) (by omega : a ≠ b) hextc1
    have hpf := keep_set (k := 0) (v := some x') (hext2.nth hpd) (by omega : p ≠ b) hextc1
    have hef := keep_set (k := 0) (v := some x') (hext2.nth hed) (by omega : env ≠ b) hextc1
    generalize hμf : setCell μe1 b 0 (some x') = μf at *
    -- up to the write of the second member
    have hseg3 : ∃ μg, Steps μf
          (.let_ (.let_ (.lit .unit) (zipSnd r ys (Int64.ofNat i))) (zipRest a)) μg
          (.let_ (.let_ (.rset (.loc b) ".f1" y) (.lit .unit)) (zipRest a)) ∧
        Ext μf μg ∧ RecFill R μ0 r i cs' (fun l => l = b) μg := by
      refine ⟨?st3, ?run3, ?ext3, ?rf3⟩
      case run3 =>
        unfold zipSnd
        stps
        call
        stps
        exact .refl
      case ext3 => grows
      case rf3 => rcf
    obtain ⟨μg, hseg3, hext3, hrf3⟩ := hseg3
    obtain ⟨Sg, hokg, htg⟩ := hseg3.preserves hokf htf
    obtain ⟨hyv, B2, hyt⟩ := hokg.arrCell (hext3.nth hysf) hy
    obtain ⟨μg1, y', hcopy2, hextc2⟩ := copy_blank hokg hyv hyt
    obtain ⟨hrf3c, hy'o⟩ := hrf3.copy hμ0 hok0 hyo hyc hcopy2 hextc2
    have hbh : nth? (setCell μg1 b 1 (some y')) b
        = some (.record [".f0", ".f1"] [some x', some y']) :=
      nth?_setCell_record (hextc2.nth (hext3.nth hbf))
    have hrfh := (hrf3c.setCur hb0 hbr 1 (some y')).next hci hbh ⟨hx'o, hy'o, trivial⟩
    have hw2 : Step μg
        (.let_ (.let_ (.rset (.loc b) ".f1" y) (.lit .unit)) (zipRest a))
        (setCell μg1 b 1 (some y'))
        (.let_ (.let_ (.lit .unit) (.lit .unit)) (zipRest a)) :=
      .let_ (.let_ (.projWrite hyv .loc (hext3.nth hbf)
        (rfl : idx? (viewLabels [".f0", ".f1"] 0) ".f1" = some 1)
        (rfl : nth? [some x', none] (1 + 0) = some none) hcopy2))
    obtain ⟨Sh, hokh, hth⟩ := preservation hw2 hokg htg
    have hah := keep_set (k := 1) (v := some y') (hext3.nth haf) (by omega : a ≠ b) hextc2
    have hph := keep_set (k := 1) (v := some y') (hext3.nth hpf) (by omega : p ≠ b) hextc2
    have heh := keep_set (k := 1) (v := some y') (hext3.nth hef) (by omega : env ≠ b) hextc2
    -- on to the next call of the loop
    have hseg4 : ∃ μk a2, Steps (setCell μg1 b 1 (some y'))
          (.let_ (.let_ (.lit .unit) (.lit .unit)) (zipRest a)) μk
          (.app eachRangeCFn (.loc a2)) ∧
        nth? μk a2 = some (.record [".f0", ".f1", ".f2"]
          [some (.pack (.loc p)), some (.lit (.long (Int64.ofNat i + Int32.toInt64 1))),
            some (.lit (.long (Int64.ofNat n)))]) ∧
        Ext (setCell μg1 b 1 (some y')) μk ∧
        RecFill R μ0 r (i + 1) cs' (fun _ => False) μk := by
      refine ⟨?st4, ?a4, ?run4, ?g4, ?ext4, ?rf4⟩
      case run4 =>
        unfold zipRest
        stps
        call
        stps
        exact .refl
      case g4 => sto
      case ext4 => grows
      case rf4 => rcf
    obtain ⟨μk, a2, hseg4, ha2, hext4, hrf4⟩ := hseg4
    obtain ⟨Sk, hokk, htk⟩ := hseg4.preserves hokh hth
    rw [← int64_ofNat_succ] at ha2
    have hlen' : cs'.length = n := by rw [← hcs', length_setNth]; exact hlen
    have hblank' : ∀ j, i + 1 ≤ j → j < n → nth? cs' j = some none := by
      intro j h1 h2
      rw [← hcs', nth?_setNth_ne _ _ _ _ (by omega)]
      exact hblank j (by omega) h2
    obtain ⟨μ', cs'', hrec, hlen'', hrf'⟩ := zipLoop_runs hμ0 hok0 hn hxs hys hsx hsy hnx hny k
      (i + 1) μk cs' a2 Sk A (by omega) hlen' hblank' ha2 (hext4.nth hph) (hext4.nth heh) hrf4
      hokk htk
    exact ⟨μ', cs'', hseg1.trans (.step hnew (hseg2.trans (.step hw1 (hseg3.trans
      (.step hw2 (hseg4.trans hrec)))))), hlen'', hrf'⟩

set_option maxHeartbeats 8000000 in
/--
**`zip(xs, ys)` of two arrays, where it has a type and everything in the
store is written, runs to a new array with both members of every cell
written**: everything in the store is written again when it returns.
-/
theorem zip_reaches {S : Ctx} {μ : Store} {v : Term} {A : Ty} {T : Nat → Prop}
    (hμ : SoundM R T μ) (hfr : Framed T μ) (hcl : v.Clean T) (hok : StoreOk S μ)
    (hv : Value v) (ht : HasType S [] (.app zipFn v) A) :
    ∃ μf r, Steps μ (.app zipFn v) μf (.loc r) ∧ SoundM R T μf := by
  have ht0 := ht
  cases ht with
  | app hf ha =>
    haveI : Closed v := ha.closedTm
    obtain ⟨X, Y, hp0, hp1⟩ : ∃ X Y, HasType S [] (.proj v ".f0") (.arr X) ∧
        HasType S [] (.proj v ".f1") (.arr Y) := by
      have hf' := hf
      unfold zipFn at hf'
      cases hf' with
      | fixfn hbody =>
        cases hbody with
        | let_ hmin _ =>
          cases hmin with
          | app _ harg =>
            cases harg with
            | argCons h0 hr1 =>
              cases hr1 with
              | argCons h1 _ =>
                cases h0 with
                | alen h0 =>
                  cases h1 with
                  | alen h1 =>
                    cases h0 with
                    | proj hv0 hf0 =>
                      cases h1 with
                      | proj hv1 hf1 =>
                        cases hv0 with
                        | var hl0 =>
                          cases hv1 with
                          | var hl1 =>
                            cases hl0
                            cases hl1
                            exact ⟨_, _, .proj ha hf0, .proj ha hf1⟩
    obtain ⟨b, j, ls, cs, k0, hr, hb, hi0, hc0⟩ := proj_shape hok hv hp0
    obtain ⟨b', j', ls', cs', k1, hr', hb', hi1, hc1⟩ := proj_shape hok hv hp1
    obtain ⟨rfl, rfl⟩ := hr.same hr'
    rw [hb] at hb'
    cases hb'
    have hbok := hμ.ok_rec hb (fun _ h => by cases h)
    rcases hc0 with hc0 | ⟨x0, hc0, hx0, S0, hok0, hx0t⟩
    · exact (cellsOk_no_blank _ _ hbok hc0).elim
    rcases hc1 with hc1 | ⟨x1, hc1, hx1, S1, hok1, hx1t⟩
    · exact (cellsOk_no_blank _ _ hbok hc1).elim
    obtain ⟨xs, scs, rfl, hxs, _⟩ := arr_shape hok0 hx0 hx0t
    obtain ⟨ys, tcs, rfl, hys, _⟩ := arr_shape hok1 hx1 hx1t
    have hbc : CellsClean T cs := hfr.clean b _ (hr.clean hcl) hb
    have hsx : cellsOk R scs := hμ.ok_of hxs (hbc _ (nth?_mem _ _ _ hc0))
    have hsy : cellsOk R tcs := hμ.ok_of hys (hbc _ (nth?_mem _ _ _ hc1))
    have hx63 := hok.arr_lt hxs
    have hy63 := hok.arr_lt hys
    -- the smaller of the two lengths, and the store before the array is made
    have hsegA : ∃ n μ1, n < 2 ^ 63 ∧ n ≤ scs.length ∧ n ≤ tcs.length ∧
        Steps μ (.app zipFn v) μ1
          (.let_ (.anew (.lit (.long (Int64.ofNat n))))
            (.let_ (.app eachRangeCFn
                (.argCons ".f0" (zipRClo v (.var 0))
                  (.argCons ".f1" (.lit (.long 0))
                    (.argCons ".f2" (.lit (.long (Int64.ofNat n))) .recNil))))
              (.var 1))) ∧
        Ext μ μ1 ∧ SoundM R T μ1 := by
      by_cases hlt : Int64.ofNat scs.length < Int64.ofNat tcs.length
      · have hle : scs.length ≤ tcs.length := by
          rw [Int64.lt_iff_toInt_lt, Int64.toInt_ofNat_of_lt hx63,
            Int64.toInt_ofNat_of_lt hy63] at hlt
          omega
        refine ⟨scs.length, ?stA, hx63, Nat.le_refl _, hle, ?runA, ?extA, ?sndA⟩
        case runA =>
          apply Steps.step (zipFn_callv hv)
          stps
          call
          stps
          exact .refl
        case extA => grows
        case sndA => snd
      · have hle : tcs.length ≤ scs.length := by
          rw [Int64.lt_iff_toInt_lt, Int64.toInt_ofNat_of_lt hx63,
            Int64.toInt_ofNat_of_lt hy63] at hlt
          omega
        refine ⟨tcs.length, ?stB, hy63, hle, Nat.le_refl _, ?runB, ?extB, ?sndB⟩
        case runB =>
          apply Steps.step (zipFn_callv hv)
          stps
          call
          stps
          exact .refl
        case extB => grows
        case sndB => snd
    obtain ⟨n, μ1, hn, hnx, hny, hsegA, hextA, hμ1⟩ := hsegA
    obtain ⟨SA, hokA, htA⟩ := hsegA.preserves hok ht0
    obtain ⟨hn0, hnn⟩ := int64_ofNat_toInt hn
    have hnew : Step μ1 (.anew (.lit (.long (Int64.ofNat n))))
        (μ1 ++ [.array (List.replicate n none)]) (.loc μ1.length) := by
      have h := Step.newArray (μ := μ1) (n := Int64.ofNat n) hn0
      rw [hnn] at h
      exact h
    have hrf0 : RecFill R μ1 μ1.length 0 (List.replicate n none) (fun _ => False)
        (μ1 ++ [.array (List.replicate n none)]) :=
      RecFill.new μ1 _
    have hlet : Steps μ1
        (.let_ (.anew (.lit (.long (Int64.ofNat n))))
          (.let_ (.app eachRangeCFn
              (.argCons ".f0" (zipRClo v (.var 0))
                (.argCons ".f1" (.lit (.long 0))
                  (.argCons ".f2" (.lit (.long (Int64.ofNat n))) .recNil))))
            (.var 1)))
        (μ1 ++ [.array (List.replicate n none)])
        (.let_ (.app eachRangeCFn
            (.argCons ".f0" (zipRClo v (.loc μ1.length))
              (.argCons ".f1" (.lit (.long 0))
                (.argCons ".f2" (.lit (.long (Int64.ofNat n))) .recNil))))
          (.loc μ1.length)) := by
      apply Steps.step (.let_ hnew)
      apply Steps.step (by stepl)
      simp only [unfolds]
      exact .refl
    have hlt1 : ∀ l, l < μ1.length →
        nth? (μ1 ++ [.array (List.replicate n none)]) l
          = nth? μ1 l := fun l hl => nth?_append_lt _ _ hl
    have hb2 := (hlt1 b (nth?_lt _ _ _ (hextA.nth hb))).trans (hextA.nth hb)
    have hxs1 := hextA.nth hxs
    have hys1 := hextA.nth hys
    have hxs2 := (hlt1 xs (nth?_lt _ _ _ hxs1)).trans hxs1
    have hys2 := (hlt1 ys (nth?_lt _ _ _ hys1)).trans hys1
    obtain ⟨μ3, p, env, hclo, hp3, henv3, hext3, hrfclo⟩ :=
      zipRClo_steps (R := R) hr hb2 hi0 hc0 hi1 hc1 hxs2 hys2 hrf0.arr
    have hrf3 := hrfclo _ _ _ _ _ hrf0
    have hsegB : ∃ μ4 a2, Steps μ3
          (.let_ (.app eachRangeCFn
            (.argCons ".f0" (.pack (.loc p))
              (.argCons ".f1" (.lit (.long 0))
                (.argCons ".f2" (.lit (.long (Int64.ofNat n))) .recNil)))) (.loc μ1.length)) μ4
          (.let_ (.app eachRangeCFn (.loc a2)) (.loc μ1.length)) ∧
        nth? μ4 a2 = some (.record [".f0", ".f1", ".f2"]
          [some (.pack (.loc p)), some (.lit (.long (Int64.ofNat 0))),
            some (.lit (.long (Int64.ofNat n)))]) ∧
        Ext μ3 μ4 ∧
        RecFill R μ1 μ1.length 0 (List.replicate n none) (fun _ => False) μ4 := by
      refine ⟨?stC, ?aC, ?runC, ?g1C, ?extC, ?rfC⟩
      case runC =>
        stps
        exact .refl
      case g1C => sto
      case extC => grows
      case rfC => rcf
    obtain ⟨μ4, a2, hsegB, ha4, hext4, hrf4⟩ := hsegB
    have hrun : Steps μ (.app zipFn v) μ4
        (.let_ (.app eachRangeCFn (.loc a2)) (.loc μ1.length)) := by
      apply hsegA.trans
      apply hlet.trans
      apply Steps.trans (Steps.let_ (Steps.appR .fixfn (Steps.argConsL hclo)))
      exact hsegB
    obtain ⟨S4, hok4, ht4⟩ := hrun.preserves hok ht0
    obtain ⟨A0, ht4'⟩ := (EvalCtx.let_ (.loc μ1.length)).typed ht4
    obtain ⟨μ', cs', hloop, hlen', hrf'⟩ := zipLoop_runs (R := R) hμ1 hokA hn hxs1 hys1 hsx hsy
      hnx hny n 0 μ4 (List.replicate n none) a2 S4 A0 (by omega) List.length_replicate
      (fun j _ hj => nth?_replicate_lt none n j hj) ha4 (hext4.nth hp3) (hext4.nth henv3) hrf4
      hok4 ht4'
    rw [← hlen'] at hrf'
    refine ⟨μ', μ1.length, ?_, hrf'.sound hμ1⟩
    apply hrun.trans
    apply Steps.trans (Steps.let_ hloop)
    apply Steps.step (by stepl)
    simp only [unfolds]
    exact .refl

/-- `zip` fills what it allocates. -/
theorem zip_FillsOwn : FillsOwn R zipFn := by
  intro T μ v S A hμ hfr _ hcl hv hok ht
  obtain ⟨μf, r, hrun, hs⟩ := zip_reaches (R := R) hμ hfr hcl hok hv ht
  exact fills_of_run hrun (.inl ⟨.loc, trivial, hs⟩)

end HobbesCore
