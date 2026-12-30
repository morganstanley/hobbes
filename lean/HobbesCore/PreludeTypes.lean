/-
The types of functions of the prelude.

The model gives a function the compiler writes for a member of an instance
its type where the member is used. A function of the prelude that is not a
member (`repeat`, `range`, `map` at an array, ...) is in the model as a
term (the registry of `Filling.lean` holds them, with the loops they are
written with), and the theorems about one have taken its type as a
hypothesis: "if `repeat(v)` has a type, ...".

Here each is given its type as a statement of its own: the term has, by the
rules of `Typing.lean`, the type the prelude gives the function, at every
type of element. So a call of one with arguments of those types has the
result type, by the rule for a call and nothing else.

Every function of the registry (`filling0Fns` of `SafeCheck.lean`) is here,
with the loops each is written with. A function the prelude writes for
any sequence (`zip`, `zipWith`, `fmap`, `ffilterMMap`, `selectB`,
`elements`) is typed at arrays, where the registry has it, and one the
prelude writes for any ordered key (`selectKeys`, `selectKeysFrom`,
`mergeWith`, `cmergeWith`, `mergeGroups`, `foldGroups`, `foldGroupsC`) at
keys that are `long`. A `bitvec` is the array of bytes it is stored as.
-/
import HobbesCore.Filling

namespace HobbesCore

/-- The record a function takes its arguments in: `.f0`, `.f1`, ... -/
def argsRow : List Ty → Nat → Ty
  | [], _ => .rowNil
  | t :: ts, i => .rowCons (".f" ++ toString i) t (argsRow ts (i + 1))

/-- The type of a function of those arguments. -/
def fnTy (args : List Ty) (r : Ty) : Ty := .fn (.record (argsRow args 0)) r

/-- A tuple: `(a * b)`. -/
def tupTy (ts : List Ty) : Ty := .record (argsRow ts 0)

/-- `(() + a)` -/
def maybeTy (a : Ty) : Ty :=
  .variant (.rowCons ".f0" (.prim .unit) (.rowCons ".f1" a .rowNil))

/-- What a closure is a package of: the function, which takes what was
captured before its arguments, and what was captured, whose type is the
variable `0`. -/
def cloBody (args : List Ty) (r : Ty) : Ty :=
  .record (.rowCons ".f0"
      (.fn (.record (.rowCons ".f0" (.var 0) (argsRow (args.map Ty.shift) 1))) r.shift)
    (.rowCons ".f1" (.var 0) .rowNil))

/-- A closure: `exists E.(((E, a) -> r) * E)`. -/
def cloTy (args : List Ty) (r : Ty) : Ty := .ex (cloBody args r)

/-- What a list is when it is opened, with the variable `0` for the list. -/
def listBody (a : Ty) : Ty := maybeTy (tupTy [a.shift, .var 0])

/-- A list: `^x.(() + (a * x))`. -/
def listTy (a : Ty) : Ty := .mu (listBody a)

/-- What a stream is when it is opened, with the variable `0` for the stream. -/
def streamBody (a : Ty) : Ty := cloTy [.prim .unit] (tupTy [a.shift, .var 0])

/-- `stream a`, which is `^x.(exists E.(((E, ()) -> (a * x)) * E))`. -/
def streamTy (a : Ty) : Ty := .mu (streamBody a)

theorem argsRow_shift_subst_inst (W : Ty) (args : List Ty) (i : Nat) :
    (argsRow (args.map Ty.shift) i).subst (instTy W) = argsRow args i := by
  induction args generalizing i with
  | nil => rfl
  | cons t ts ih => simp only [List.map_cons, argsRow, Ty.subst, Ty.shift_subst_inst, ih]

theorem argsRow_shift_subst_up (σ : Nat → Ty) (args : List Ty) (i : Nat) :
    (argsRow (args.map Ty.shift) i).subst (upTy σ) =
      argsRow ((args.map (fun t => t.subst σ)).map Ty.shift) i := by
  induction args generalizing i with
  | nil => rfl
  | cons t ts ih => simp only [List.map_cons, argsRow, Ty.subst, Ty.shift_subst_up, ih]

/-- A closure's package, with the type of what was captured filled in. -/
theorem cloBody_subst0 (args : List Ty) (r W : Ty) :
    (cloBody args r).subst0 W =
      .record (.rowCons ".f0" (.fn (.record (.rowCons ".f0" W (argsRow args 1))) r)
        (.rowCons ".f1" W .rowNil)) := by
  simp only [cloBody, Ty.subst0, Ty.subst, instTy, Ty.shift_subst_inst,
    argsRow_shift_subst_inst]

theorem cloTy_subst (args : List Ty) (r : Ty) (σ : Nat → Ty) :
    (cloTy args r).subst σ = cloTy (args.map (fun t => t.subst σ)) (r.subst σ) := by
  simp only [cloTy, cloBody, Ty.subst, upTy, Ty.shift_subst_up, argsRow_shift_subst_up]

/-- A list, opened: nothing, or an element and a list. -/
theorem listTy_unroll (a : Ty) :
    (listBody a).subst0 (listTy a) = maybeTy (tupTy [a, listTy a]) := by
  simp only [listBody, maybeTy, tupTy, argsRow, Ty.subst0, Ty.subst, Ty.shift_subst_inst,
    instTy]

/-- A stream, opened: a closure that makes an element and a stream. -/
theorem streamTy_unroll (a : Ty) :
    (streamBody a).subst0 (streamTy a) = cloTy [.prim .unit] (tupTy [a, streamTy a]) := by
  simp only [streamBody, Ty.subst0, cloTy_subst, List.map_cons, List.map_nil, tupTy,
    argsRow, Ty.subst, Ty.shift_subst_inst, instTy]

/-- The rule for a package, with the type of what is packed worked out. -/
theorem pack_typed {S Γ : Ctx} {e : Term} {T W U : Ty} (hU : T.subst0 W = U)
    (h : HasType S Γ e U) : HasType S Γ (.pack e) (.ex T) :=
  .pack (hU ▸ h)

/-- The rule for `unroll`, with the opened type worked out. -/
theorem unroll_typed {S Γ : Ctx} {e : Term} {T U : Ty} (hU : T.subst0 (.mu T) = U)
    (h : HasType S Γ e (.mu T)) : HasType S Γ (.unroll e) U :=
  hU ▸ .unroll h

/-- The rule for an element of an array of records, the array first: its
type says which record. -/
theorem acell_typed {S Γ : Ctx} {k : Bounds} {ls : List String} {a i : Term} {R : Ty}
    (ha : HasType S Γ a (.arr (.record R))) (hi : HasType S Γ i (.prim .long))
    (hR : R.isRow = true) (hls : ls = R.labels) : HasType S Γ (.acell k ls a i) (.record R) :=
  .acell hR hls ha hi

/-! ### `repeat` -/

theorem arepeat_typed (S Γ : Ctx) (a : Ty) :
    HasType S Γ arepeat (fnTy [a, .prim .long, .arr a] (.arr a)) := by
  unfold arepeat arepeatBody
  repeat' constructor

/-- `repeat :: (a, long) -> [a]` -/
theorem repeatFn_typed (S Γ : Ctx) (a : Ty) :
    HasType S Γ repeatFn (fnTy [a, .prim .long] (.arr a)) := by
  unfold repeatFn
  repeat' (first | exact arepeat_typed _ _ _ | constructor)

/-! ### `range` -/

theorem addLI_typed (S Γ : Ctx) :
    HasType S Γ addLI (fnTy [.prim .long, .prim .int] (.prim .long)) := by
  unfold addLI
  repeat' constructor

theorem rangeInto_typed (S Γ : Ctx) :
    HasType S Γ rangeInto
      (fnTy [.prim .long, .arr (.prim .long), .prim .long] (.arr (.prim .long))) := by
  unfold rangeInto
  repeat' (first | exact addLI_typed _ _ | constructor)

/-- `range :: (long, long) -> [long]` -/
theorem rangeFn_typed (S Γ : Ctx) :
    HasType S Γ rangeFn (fnTy [.prim .long, .prim .long] (.arr (.prim .long))) := by
  unfold rangeFn
  repeat' (first | exact addLI_typed _ _ | exact rangeInto_typed _ _ | constructor)

/-! ### `reverse` -/

/-- `element` at an array. -/
theorem elementFn_typed (S Γ : Ctx) (a : Ty) :
    HasType S Γ elementFn (fnTy [.arr a, .prim .long] a) := by
  unfold elementFn
  repeat' constructor

/-- The loop `reverse` and the slices are written with, for a sequence of
any type `c` that is read by a function of it and a place. -/
theorem selectElementsInto_typed (S Γ : Ctx) (c a : Ty) :
    HasType S Γ selectElementsInto
      (fnTy [c, fnTy [c, .prim .long] a, .prim .long, .prim .long, .arr a, .prim .long,
        .prim .long] (.arr a)) := by
  unfold selectElementsInto
  repeat' constructor

/-- `reverse :: [a] -> [a]` -/
theorem reverseFn_typed (S Γ : Ctx) (a : Ty) :
    HasType S Γ reverseFn (fnTy [.arr a] (.arr a)) := by
  unfold reverseFn
  repeat' (first | exact elementFn_typed _ _ a | exact selectElementsInto_typed _ _ (.arr a) a | constructor)

/-! ### `map`, `mapIdx`, `scanl` -/

theorem amapFn_typed (S Γ : Ctx) (a b : Ty) :
    HasType S Γ amapFn (fnTy [fnTy [a] b, .prim .long, .arr b, .arr a] (.arr b)) := by
  unfold amapFn
  repeat' constructor

/-- `map :: (a -> b, [a]) -> [b]` -/
theorem mapFn_typed (S Γ : Ctx) (a b : Ty) :
    HasType S Γ mapFn (fnTy [fnTy [a] b, .arr a] (.arr b)) := by
  unfold mapFn
  repeat' (first | exact amapFn_typed _ _ a b | constructor)

theorem mapIdxStepFn_typed (S Γ : Ctx) (a b : Ty) :
    HasType S Γ mapIdxStepFn
      (fnTy [fnTy [.arr a, .prim .long] b, .arr a, .prim .long, .arr b] (.arr b)) := by
  unfold mapIdxStepFn
  repeat' (first | exact addLI_typed _ _ | constructor)

/-- `mapIdx`: the function is given the array and a place in it. -/
theorem mapIdxFn_typed (S Γ : Ctx) (a b : Ty) :
    HasType S Γ mapIdxFn (fnTy [fnTy [.arr a, .prim .long] b, .arr a] (.arr b)) := by
  unfold mapIdxFn
  repeat' (first | exact mapIdxStepFn_typed _ _ a b | constructor)

theorem scanlStepFn_typed (S Γ : Ctx) (a b : Ty) :
    HasType S Γ scanlStepFn
      (fnTy [fnTy [b, a] b, b, .arr a, .prim .long, .arr b] (.arr b)) := by
  unfold scanlStepFn
  repeat' constructor

/-- `scanl :: ((b, a) -> b, b, [a]) -> [b]` -/
theorem scanlFn_typed (S Γ : Ctx) (a b : Ty) :
    HasType S Γ scanlFn (fnTy [fnTy [b, a] b, b, .arr a] (.arr b)) := by
  unfold scanlFn
  repeat' (first | exact scanlStepFn_typed _ _ a b | constructor)

/-! ### `select` -/

theorem selectStep_typed (S Γ : Ctx) (a : Ty) :
    HasType S Γ selectStep
      (fnTy [.arr a, .arr (.prim .long), .arr a, .prim .long] (.prim .unit)) := by
  unfold selectStep
  repeat' (first | exact addLI_typed _ _ | constructor)

/-- `select :: ([a], [long]) -> [a]` -/
theorem selectFn_typed (S Γ : Ctx) (a : Ty) :
    HasType S Γ selectFn (fnTy [.arr a, .arr (.prim .long)] (.arr a)) := by
  unfold selectFn
  -- (the new array is of the elements' type, which nothing before its use says)
  refine .fixfn (.let_ (A := .arr a) ?_ ?_)
  all_goals repeat' (first | exact selectStep_typed _ _ a | constructor)

/-! ### Arithmetic at two types, `min` and `max` -/

theorem addILFn_typed (S Γ : Ctx) :
    HasType S Γ addILFn (fnTy [.prim .int, .prim .long] (.prim .long)) := by
  unfold addILFn
  repeat' constructor

theorem mulILFn_typed (S Γ : Ctx) :
    HasType S Γ mulILFn (fnTy [.prim .int, .prim .long] (.prim .long)) := by
  unfold mulILFn
  repeat' constructor

theorem subLIFn_typed (S Γ : Ctx) :
    HasType S Γ subLIFn (fnTy [.prim .long, .prim .int] (.prim .long)) := by
  unfold subLIFn
  repeat' constructor

theorem divLIFn_typed (S Γ : Ctx) :
    HasType S Γ divLIFn (fnTy [.prim .long, .prim .int] (.prim .long)) := by
  unfold divLIFn
  repeat' constructor

theorem remLIFn_typed (S Γ : Ctx) :
    HasType S Γ remLIFn (fnTy [.prim .long, .prim .int] (.prim .long)) := by
  unfold remLIFn
  repeat' constructor

theorem eqLIFn_typed (S Γ : Ctx) :
    HasType S Γ eqLIFn (fnTy [.prim .long, .prim .int] (.prim .bool)) := by
  unfold eqLIFn
  repeat' constructor

theorem subIBFn_typed (S Γ : Ctx) :
    HasType S Γ subIBFn (fnTy [.prim .int, .prim .byte] (.prim .int)) := by
  unfold subIBFn
  repeat' constructor

theorem minL_typed (S Γ : Ctx) :
    HasType S Γ minL (fnTy [.prim .long, .prim .long] (.prim .long)) := by
  unfold minL
  repeat' constructor

theorem maxL_typed (S Γ : Ctx) :
    HasType S Γ maxL (fnTy [.prim .long, .prim .long] (.prim .long)) := by
  unfold maxL
  repeat' constructor

theorem minLFn_typed (S Γ : Ctx) :
    HasType S Γ minLFn (fnTy [.prim .long, .prim .long] (.prim .long)) := by
  unfold minLFn
  repeat' constructor

theorem minFn_typed (S Γ : Ctx) :
    HasType S Γ minFn (fnTy [.prim .long, .prim .long] (.prim .long)) := by
  unfold minFn
  repeat' constructor

/-! ### `apply`, at a function and at a closure -/

/-- `apply` at a function. -/
theorem applyFn_typed (S Γ : Ctx) (a b : Ty) :
    HasType S Γ applyFn (fnTy [fnTy [a] b, a] b) := by
  unfold applyFn
  repeat' constructor

/-- `apply` at a closure. -/
theorem applyCFn_typed (S Γ : Ctx) (a b : Ty) :
    HasType S Γ applyCFn (fnTy [cloTy [a] b, a] b) := by
  unfold applyCFn
  repeat' constructor

/-! ### `newBitvec` -/

theorem bvInitFn_typed (S Γ : Ctx) :
    HasType S Γ bvInitFn
      (fnTy [.arr (.prim .byte), .prim .long, .prim .byte] (.prim .unit)) := by
  unfold bvInitFn
  repeat' (first | exact addLI_typed _ _ | constructor)

/-- `newBitvec :: long -> bitvec` -/
theorem newBitvecFn_typed (S Γ : Ctx) :
    HasType S Γ newBitvecFn (fnTy [.prim .long] (.arr (.prim .byte))) := by
  unfold newBitvecFn
  refine .fixfn (.let_ (A := .prim .long) ?_ (.let_ (A := .arr (.prim .byte)) ?_ ?_))
  all_goals repeat' first
    | exact addLI_typed _ _
    | exact addILFn_typed _ _
    | exact divLIFn_typed _ _
    | exact remLIFn_typed _ _
    | exact bvInitFn_typed _ _
    | constructor

/-! ### `selectRange` -/

theorem selectRStep_typed (S Γ : Ctx) (a : Ty) :
    HasType S Γ selectRStep
      (fnTy [.arr a, .arr a, .prim .long, .prim .long, .prim .long] (.prim .unit)) := by
  unfold selectRStep
  repeat' (first | exact addLI_typed _ _ | constructor)

/-- `selectRange :: ([a], long, long) -> [a]` -/
theorem selectRangeFn_typed (S Γ : Ctx) (a : Ty) :
    HasType S Γ selectRangeFn (fnTy [.arr a, .prim .long, .prim .long] (.arr a)) := by
  unfold selectRangeFn
  refine .fixfn (.let_ (A := .prim .long) ?_ (.let_ (A := .prim .long) ?_
    (.let_ (A := .arr a) ?_ ?_)))
  all_goals repeat' first
    | exact minL_typed _ _
    | exact maxL_typed _ _
    | exact selectRStep_typed _ _ a
    | constructor

/-! ### `unzip` -/

theorem unzipStep_typed (S Γ : Ctx) (a b : Ty) :
    HasType S Γ unzipStep
      (fnTy [.arr (tupTy [a, b]), .arr a, .arr b, .prim .long, .prim .long] (.prim .unit)) := by
  unfold unzipStep
  repeat' (first | exact addLI_typed _ _ | constructor)

/-- `unzip :: [a*b] -> ([a]*[b])` -/
theorem unzipFn_typed (S Γ : Ctx) (a b : Ty) :
    HasType S Γ unzipFn (fnTy [.arr (tupTy [a, b])] (tupTy [.arr a, .arr b])) := by
  unfold unzipFn
  refine .fixfn (.let_ (A := .prim .long) ?_ (.let_ (A := .arr a) ?_
    (.let_ (A := .arr b) ?_ ?_)))
  all_goals repeat' (first | exact unzipStep_typed _ _ a b | constructor)

/-! ### `mapRange` -/

theorem amapRangeFn_typed (S Γ : Ctx) (a b : Ty) :
    HasType S Γ amapRangeFn
      (fnTy [fnTy [a] b, .arr a, .prim .long, .prim .long, .arr b, .prim .long] (.arr b)) := by
  unfold amapRangeFn
  repeat' constructor

/-- `mapRange :: (a -> b, long, long, [a]) -> [b]` -/
theorem mapRangeFn_typed (S Γ : Ctx) (a b : Ty) :
    HasType S Γ mapRangeFn (fnTy [fnTy [a] b, .prim .long, .prim .long, .arr a] (.arr b)) := by
  unfold mapRangeFn
  repeat' (first | exact minLFn_typed _ _ | exact amapRangeFn_typed _ _ a b | constructor)

/-! ### `mapC` -/

theorem mapiCFn_typed (S Γ : Ctx) (a b : Ty) :
    HasType S Γ mapiCFn (fnTy [cloTy [a] b, .prim .long, .arr b, .arr a] (.arr b)) := by
  unfold mapiCFn
  repeat' (first | exact applyCFn_typed _ _ a b | constructor)

/-- `mapC :: (exists E.(((E,a)->b)*E), [a]) -> [b]` -/
theorem mapCFn_typed (S Γ : Ctx) (a b : Ty) :
    HasType S Γ mapCFn (fnTy [cloTy [a] b, .arr a] (.arr b)) := by
  unfold mapCFn
  repeat' (first | exact mapiCFn_typed _ _ a b | constructor)

/-! ### `filterMap` -/

theorem filterMapStepFn_typed (S Γ : Ctx) (a b : Ty) :
    HasType S Γ filterMapStepFn
      (fnTy [fnTy [a] (maybeTy b), .arr a, .prim .long, .arr (maybeTy b), .prim .long]
        (.prim .long)) := by
  unfold filterMapStepFn
  repeat' (first | exact addLI_typed _ _ | constructor)

theorem selectJustFn_typed (S Γ : Ctx) (a : Ty) :
    HasType S Γ selectJustFn
      (fnTy [.arr (maybeTy a), .prim .long, .arr a, .prim .long] (.arr a)) := by
  unfold selectJustFn
  repeat' (first | exact addLI_typed _ _ | constructor)

/-- `filterMap :: (a -> (()+b), [a]) -> [b]` -/
theorem filterMapFn_typed (S Γ : Ctx) (a b : Ty) :
    HasType S Γ filterMapFn (fnTy [fnTy [a] (maybeTy b), .arr a] (.arr b)) := by
  unfold filterMapFn
  refine .fixfn (.let_ (A := .arr (maybeTy b)) ?_ (.let_ (A := .prim .long) ?_ ?_))
  all_goals repeat' first
    | exact filterMapStepFn_typed _ _ a b
    | exact selectJustFn_typed _ _ b
    | constructor

/-! ### `concat` -/

theorem copyRangeFn_typed (S Γ : Ctx) (a : Ty) :
    HasType S Γ copyRangeFn
      (fnTy [.arr a, .prim .long, .arr a, .prim .long, .prim .long] (.prim .unit)) := by
  unfold copyRangeFn
  repeat' constructor

theorem concatIntoFn_typed (S Γ : Ctx) (a : Ty) :
    HasType S Γ concatIntoFn
      (fnTy [.arr (.arr a), .prim .long, .arr a, .prim .long] (.arr a)) := by
  unfold concatIntoFn
  repeat' (first | exact copyRangeFn_typed _ _ a | constructor)

theorem foldlStepFn_typed (S Γ : Ctx) (a b : Ty) :
    HasType S Γ foldlStepFn (fnTy [fnTy [b, a] b, b, .prim .long, .arr a] b) := by
  unfold foldlStepFn
  repeat' constructor

/-- `foldl :: ((b,a)->b,b,[a]) -> b` -/
theorem foldlFn_typed (S Γ : Ctx) (a b : Ty) :
    HasType S Γ foldlFn (fnTy [fnTy [b, a] b, b, .arr a] b) := by
  unfold foldlFn
  repeat' (first | exact foldlStepFn_typed _ _ a b | constructor)

/-- `sum`, at `long`. -/
theorem sumFn_typed (S Γ : Ctx) :
    HasType S Γ sumFn (fnTy [.arr (.prim .long)] (.prim .long)) := by
  unfold sumFn
  repeat' (first | exact foldlFn_typed _ _ (.prim .long) (.prim .long) | constructor)

/-- `concat :: [[a]] -> [a]` -/
theorem concatFn_typed (S Γ : Ctx) (a : Ty) :
    HasType S Γ concatFn (fnTy [.arr (.arr a)] (.arr a)) := by
  unfold concatFn
  repeat' first
    | exact concatIntoFn_typed _ _ a
    | exact sumFn_typed _ _
    | exact mapFn_typed _ _ (.arr a) (.prim .long)
    | constructor

/-! ### `zipWith` -/

/-- `eachRangeC`, at a range of `long`. -/
theorem eachRangeCFn_typed (S Γ : Ctx) (c : Ty) :
    HasType S Γ eachRangeCFn
      (fnTy [cloTy [.prim .long] c, .prim .long, .prim .long] (.prim .unit)) := by
  unfold eachRangeCFn
  repeat' first
    | exact applyCFn_typed _ _ (.prim .long) c
    | exact addLI_typed _ _
    | constructor

/-- What `zipWith` does at a place: it is given what it captured (the
function, the two sequences and the result) and the place. -/
theorem zipLam_typed {S Γ : Ctx} {el1 el2 : Term} {xs ys x y z : Ty}
    (h1 : ∀ S Γ, HasType S Γ el1 (fnTy [xs, .prim .long] x))
    (h2 : ∀ S Γ, HasType S Γ el2 (fnTy [ys, .prim .long] y)) :
    HasType S Γ (zipLam el1 el2)
      (.fn (tupTy [tupTy [fnTy [x, y] z, xs, ys, .arr z], .prim .long]) (.prim .unit)) := by
  unfold zipLam
  repeat' (first | exact h1 _ _ | exact h2 _ _ | constructor)

theorem zipClo_typed {S Γ : Ctx} {el1 el2 a r : Term} {xs ys x y z : Ty}
    (h1 : ∀ S Γ, HasType S Γ el1 (fnTy [xs, .prim .long] x))
    (h2 : ∀ S Γ, HasType S Γ el2 (fnTy [ys, .prim .long] y))
    (ha : HasType S Γ a (tupTy [fnTy [x, y] z, xs, ys])) (hr : HasType S Γ r (.arr z)) :
    HasType S Γ (zipClo el1 el2 a r) (cloTy [.prim .long] (.prim .unit)) := by
  unfold zipClo
  refine pack_typed (cloBody_subst0 _ _ (tupTy [fnTy [x, y] z, xs, ys, .arr z])) ?_
  repeat' (first | exact zipLam_typed h1 h2 | exact ha | exact hr | constructor)

/-- `zipWith :: (Array xs x, Array ys y) => ((x, y) -> z, xs, ys) -> [z]`,
at arrays, with `el1` and `el2` for `element` at each. -/
theorem zipWithG_typed {el1 el2 : Term} {x' y' x y : Ty}
    (h1 : ∀ S Γ, HasType S Γ el1 (fnTy [.arr x', .prim .long] x))
    (h2 : ∀ S Γ, HasType S Γ el2 (fnTy [.arr y', .prim .long] y)) (S Γ : Ctx) (z : Ty) :
    HasType S Γ (zipWithG el1 el2) (fnTy [fnTy [x, y] z, .arr x', .arr y'] (.arr z)) := by
  unfold zipWithG
  refine .fixfn (.let_ (A := .prim .long) ?_ (.let_ (A := .arr z) ?_
    (.let_ (A := .prim .unit) (.app (eachRangeCFn_typed _ _ (.prim .unit))
      (.argCons (zipClo_typed (z := z) h1 h2 ?_ ?_) ?_)) ?_)))
  all_goals repeat' (first | exact minFn_typed _ _ | constructor)

/-- `zipWith` at two arrays: `((x, y) -> z, [x], [y]) -> [z]`. -/
theorem zipWithFn_typed (S Γ : Ctx) (x y z : Ty) :
    HasType S Γ (zipWithG elementFn elementFn) (fnTy [fnTy [x, y] z, .arr x, .arr y] (.arr z)) :=
  zipWithG_typed (fun S Γ => elementFn_typed S Γ x) (fun S Γ => elementFn_typed S Γ y) S Γ z

/-! ### `fmap` -/

theorem fmapStepG_typed {ap el : Term} {f xs x r : Ty}
    (hap : ∀ S Γ, HasType S Γ ap (fnTy [f, x] r))
    (hel : ∀ S Γ, HasType S Γ el (fnTy [xs, .prim .long] x)) (S Γ : Ctx) :
    HasType S Γ (fmapStepG ap el) (fnTy [f, xs, .prim .long, .arr r] (.arr r)) := by
  unfold fmapStepG
  repeat' (first | exact hap _ _ | exact hel _ _ | exact addLI_typed _ _ | constructor)

/-- `fmap :: (f, i) -> o` at arrays, `(f, [a]) -> [r]`, with `ap` for
`apply` at `f` and `el` for `element`. -/
theorem fmapG_typed {ap el : Term} {f x' x r : Ty}
    (hap : ∀ S Γ, HasType S Γ ap (fnTy [f, x] r))
    (hel : ∀ S Γ, HasType S Γ el (fnTy [.arr x', .prim .long] x)) (S Γ : Ctx) :
    HasType S Γ (fmapG ap el) (fnTy [f, .arr x'] (.arr r)) := by
  unfold fmapG
  repeat' (first | exact fmapStepG_typed hap hel _ _ | constructor)

/-- `fmap` of a function over an array: `(a -> b, [a]) -> [b]`. -/
theorem fmapFn_typed (S Γ : Ctx) (a b : Ty) :
    HasType S Γ (fmapG applyFn elementFn) (fnTy [fnTy [a] b, .arr a] (.arr b)) :=
  fmapG_typed (fun S Γ => applyFn_typed S Γ a b) (fun S Γ => elementFn_typed S Γ a) S Γ

/-- `fmap` of a closure over an array: `(exists E.(((E,a)->b)*E), [a]) -> [b]`. -/
theorem fmapCFn_typed (S Γ : Ctx) (a b : Ty) :
    HasType S Γ (fmapG applyCFn elementFn) (fnTy [cloTy [a] b, .arr a] (.arr b)) :=
  fmapG_typed (fun S Γ => applyCFn_typed S Γ a b) (fun S Γ => elementFn_typed S Γ a) S Γ

/-! ### `ffilterMMap` -/

theorem ffStepG_typed {ap el : Term} {f xs x r : Ty}
    (hap : ∀ S Γ, HasType S Γ ap (fnTy [f, x] (maybeTy r)))
    (hel : ∀ S Γ, HasType S Γ el (fnTy [xs, .prim .long] x)) (S Γ : Ctx) :
    HasType S Γ (ffStepG ap el)
      (fnTy [f, xs, .prim .long, .arr (maybeTy r), .prim .long] (.prim .long)) := by
  unfold ffStepG
  repeat' (first | exact hap _ _ | exact hel _ _ | exact addLI_typed _ _ | constructor)

/-- `ffilterMMap :: (f, i) -> o` at arrays, `(f, [a]) -> [r]` for an `f`
that gives `(()+r)`, with `ap` for `apply` at `f` and `el` for `element`. -/
theorem ffilterMMapG_typed {ap el : Term} {f x' x r : Ty}
    (hap : ∀ S Γ, HasType S Γ ap (fnTy [f, x] (maybeTy r)))
    (hel : ∀ S Γ, HasType S Γ el (fnTy [.arr x', .prim .long] x)) (S Γ : Ctx) :
    HasType S Γ (ffilterMMapG ap el) (fnTy [f, .arr x'] (.arr r)) := by
  unfold ffilterMMapG
  refine .fixfn (.let_ (A := .arr (maybeTy r)) ?_ (.let_ (A := .prim .long) ?_ ?_))
  all_goals repeat' first
    | exact ffStepG_typed hap hel _ _
    | exact selectJustFn_typed _ _ r
    | constructor

/-- `ffilterMMap` of a function over an array: `(a -> (()+b), [a]) -> [b]`. -/
theorem ffilterMMapFn_typed (S Γ : Ctx) (a b : Ty) :
    HasType S Γ (ffilterMMapG applyFn elementFn) (fnTy [fnTy [a] (maybeTy b), .arr a] (.arr b)) :=
  ffilterMMapG_typed (fun S Γ => applyFn_typed S Γ a (maybeTy b))
    (fun S Γ => elementFn_typed S Γ a) S Γ

/-- `ffilterMMap` of a closure over an array:
`(exists E.(((E,a)->(()+b))*E), [a]) -> [b]`. -/
theorem ffilterMMapCFn_typed (S Γ : Ctx) (a b : Ty) :
    HasType S Γ (ffilterMMapG applyCFn elementFn)
      (fnTy [cloTy [a] (maybeTy b), .arr a] (.arr b)) :=
  ffilterMMapG_typed (fun S Γ => applyCFn_typed S Γ a (maybeTy b))
    (fun S Γ => elementFn_typed S Γ a) S Γ

/-! ### `elements` -/

/-- `verifybound :: (xs, long, long, long) -> (()+(xs*long*long))` -/
theorem verifyboundFn_typed (S Γ : Ctx) (xs : Ty) :
    HasType S Γ verifyboundFn
      (fnTy [xs, .prim .long, .prim .long, .prim .long]
        (maybeTy (tupTy [xs, .prim .long, .prim .long]))) := by
  unfold verifyboundFn
  repeat' constructor

/-- `defElementsWith :: (xs, long, (xs, long) -> x, long, long) -> [x]` -/
theorem defElementsWithFn_typed (S Γ : Ctx) (xs x : Ty) :
    HasType S Γ defElementsWithFn
      (fnTy [xs, .prim .long, fnTy [xs, .prim .long] x, .prim .long, .prim .long] (.arr x)) := by
  unfold defElementsWithFn
  repeat' first
    | exact verifyboundFn_typed _ _ xs
    | exact selectElementsInto_typed _ _ xs x
    | constructor

theorem sliceLkup_typed (S Γ : Ctx) (a : Ty) :
    HasType S Γ sliceLkup (fnTy [.arr a, .prim .long] a) := by
  unfold sliceLkup
  repeat' constructor

/-- `elements :: (xs, long, long) -> [x]` at an array: `([a], long, long) -> [a]`. -/
theorem sliceFn_typed (S Γ : Ctx) (a : Ty) :
    HasType S Γ sliceFn (fnTy [.arr a, .prim .long, .prim .long] (.arr a)) := by
  unfold sliceFn
  repeat' first
    | exact defElementsWithFn_typed _ _ (.arr a) a
    | exact sliceLkup_typed _ _ a
    | constructor

/-! ### `takeS` -/

/-- `openS :: ((stream a)) -> (a * (stream a))` -/
theorem openSFn_typed (S Γ : Ctx) (a : Ty) :
    HasType S Γ openSFn (fnTy [streamTy a] (tupTy [a, streamTy a])) := by
  unfold openSFn
  refine .fixfn (.app (applyCFn_typed _ _ (.prim .unit) (tupTy [a, streamTy a]))
    (.argCons (unroll_typed (streamTy_unroll a) ?_) ?_))
  all_goals repeat' constructor

theorem takeSIntoFn_typed (S Γ : Ctx) (a : Ty) :
    HasType S Γ takeSIntoFn
      (fnTy [.prim .int, streamTy a, .arr a, .prim .long] (.arr a)) := by
  unfold takeSIntoFn
  repeat' (first | exact openSFn_typed _ _ a | constructor)

/-- `takeS :: (int, (stream a)) -> [a]` -/
theorem takeSFn_typed (S Γ : Ctx) (a : Ty) :
    HasType S Γ takeSFn (fnTy [.prim .int, streamTy a] (.arr a)) := by
  unfold takeSFn
  repeat' (first | exact takeSIntoFn_typed _ _ a | constructor)

/-! ### `toArray` -/

/-- `lfoldl :: ((a, b) -> a, a, ^x.(()+(b*x))) -> a` -/
theorem lfoldlFn_typed (S Γ : Ctx) (s a : Ty) :
    HasType S Γ lfoldlFn (fnTy [fnTy [s, a] s, s, listTy a] s) := by
  unfold lfoldlFn
  refine .fixfn (.vcase (unroll_typed (listTy_unroll a) ?_) ?_ ?_)
  all_goals repeat' constructor

theorem llengthFn_typed (S Γ : Ctx) (a : Ty) :
    HasType S Γ llengthFn (fnTy [listTy a] (.prim .long)) := by
  unfold llengthFn
  repeat' (first | exact lfoldlFn_typed _ _ (.prim .long) a | constructor)

theorem toArrayStepFn_typed (S Γ : Ctx) (a : Ty) :
    HasType S Γ toArrayStepFn (fnTy [.arr a, .prim .long, listTy a] (.arr a)) := by
  unfold toArrayStepFn
  refine .fixfn (.vcase (unroll_typed (listTy_unroll a) ?_) ?_ ?_)
  all_goals repeat' (first | exact addLI_typed _ _ | constructor)

/-- `toArray :: (^x.(()+(a*x))) -> [a]` -/
theorem toArrayFn_typed (S Γ : Ctx) (a : Ty) :
    HasType S Γ toArrayFn (fnTy [listTy a] (.arr a)) := by
  unfold toArrayFn
  repeat' first
    | exact toArrayStepFn_typed _ _ a
    | exact llengthFn_typed _ _ a
    | constructor

/-! ### `alflatten` -/

/-- `lfoldlC :: (exists E.(((E,a,b) -> a) * E), a, ^x.(()+(b*x))) -> a` -/
theorem lfoldlCFn_typed (S Γ : Ctx) (s a : Ty) :
    HasType S Γ lfoldlCFn (fnTy [cloTy [s, a] s, s, listTy a] s) := by
  unfold lfoldlCFn
  refine .fixfn (.vcase (unroll_typed (listTy_unroll a) ?_) ?_ ?_)
  all_goals repeat' constructor

theorem copyFromFn_typed (S Γ : Ctx) (a : Ty) :
    HasType S Γ copyFromFn (fnTy [.arr a, .prim .long, .arr a, .prim .long] (.prim .unit)) := by
  unfold copyFromFn
  repeat' (first | exact copyRangeFn_typed _ _ a | constructor)

theorem copyFn_typed (S Γ : Ctx) (a : Ty) :
    HasType S Γ copyFn (fnTy [.arr a, .prim .long, .arr a] (.prim .unit)) := by
  unfold copyFn
  repeat' (first | exact copyFromFn_typed _ _ a | constructor)

/-- `alflatten :: (^x.(()+([a]*x))) -> [a]` -/
theorem alflattenFn_typed (S Γ : Ctx) (a : Ty) :
    HasType S Γ alflattenFn (fnTy [listTy (.arr a)] (.arr a)) := by
  unfold alflattenFn
  refine .fixfn (.let_ (A := .prim .long) ?_ (.let_ (A := .arr a) ?_
    (.let_ (A := .prim .long) (.app (lfoldlCFn_typed _ _ (.prim .long) (.arr a))
      (.argCons (pack_typed (cloBody_subst0 _ _ (tupTy [.arr a])) ?_) ?_)) ?_)))
  all_goals repeat' first
    | exact lfoldlFn_typed _ _ (.prim .long) (.arr a)
    | exact copyFn_typed _ _ a
    | constructor

/-! ### `selectKeys`, `selectKeysFrom` -/

theorem selectKeyStep_typed (S Γ : Ctx) (v : Ty) :
    HasType S Γ (selectKeyStepG .long)
      (fnTy [.arr (tupTy [.prim .long, v]), .prim .long, .arr (.prim .long), .prim .long,
        .arr (tupTy [.prim .long, v]), .prim .long] (.prim .long)) := by
  unfold selectKeyStepG
  repeat' constructor

/-- `selectKeys :: (Ord k k) => ([k*v], [k]) -> [k*v]`, at keys that are `long`. -/
theorem selectKeysFn_typed (S Γ : Ctx) (v : Ty) :
    HasType S Γ selectKeysFn
      (fnTy [.arr (tupTy [.prim .long, v]), .arr (.prim .long)]
        (.arr (tupTy [.prim .long, v]))) := by
  unfold selectKeysFn selectKeysG
  refine .fixfn (.let_ (A := .arr (tupTy [.prim .long, v])) ?_
    (.let_ (A := .prim .long) ?_ ?_))
  all_goals repeat' (first | exact selectKeyStep_typed _ _ v | constructor)

/-- `selectKeysFrom :: (Ord k k) => ([k*v], [k], long) -> (long*[k*v])`, at
keys that are `long`. -/
theorem selectKeysFromFn_typed (S Γ : Ctx) (v : Ty) :
    HasType S Γ selectKeysFromFn
      (fnTy [.arr (tupTy [.prim .long, v]), .arr (.prim .long), .prim .long]
        (tupTy [.prim .long, .arr (tupTy [.prim .long, v])])) := by
  unfold selectKeysFromFn selectKeysFromG
  refine .fixfn (.let_ (A := .arr (tupTy [.prim .long, v])) ?_
    (.let_ (A := .prim .long) ?_ ?_))
  all_goals repeat' (first | exact selectKeyStep_typed _ _ v | constructor)

/-! ### `mergeWith` -/

theorem mergeWithStep_typed (S Γ : Ctx) (a : Ty) :
    HasType S Γ mergeWithStep
      (fnTy [fnTy [a] (.prim .long), .arr a, .prim .long, .arr a, .prim .long, .arr a,
        .prim .long] (.arr a)) := by
  unfold mergeWithStep
  repeat' (first | exact copyRangeFn_typed _ _ a | constructor)

/-- `mergeWith :: (Ord k k) => (a -> k, [a], [a]) -> [a]`, at keys that are `long`. -/
theorem mergeWithFn_typed (S Γ : Ctx) (a : Ty) :
    HasType S Γ mergeWithFn (fnTy [fnTy [a] (.prim .long), .arr a, .arr a] (.arr a)) := by
  unfold mergeWithFn
  repeat' (first | exact mergeWithStep_typed _ _ a | constructor)

/-! ### `cmergeWith` -/

/-- `just :: a -> (()+a)` -/
theorem justFn_typed (S Γ : Ctx) (a : Ty) : HasType S Γ justFn (fnTy [a] (maybeTy a)) := by
  unfold justFn
  repeat' constructor

/-- A call of `just`: the argument says at which type. -/
theorem justFn_app {S Γ : Ctx} {x : Term} {a : Ty} (h : HasType S Γ x (tupTy [a])) :
    HasType S Γ (.app justFn x) (maybeTy a) :=
  .app (justFn_typed S Γ a) h

theorem cmergeWithStep_typed (S Γ : Ctx) (a b : Ty) :
    HasType S Γ cmergeWithStep
      (fnTy [fnTy [a] (.prim .long), .arr a, .prim .long, maybeTy a,
        fnTy [b] (.prim .long), .arr b, .prim .long, maybeTy b,
        .arr (tupTy [maybeTy a, maybeTy b]), .prim .long]
        (.arr (tupTy [maybeTy a, maybeTy b]))) := by
  unfold cmergeWithStep
  repeat' (first | apply justFn_app | constructor)

/-- `cmergeWith :: (Ord k0 k1) => (a -> k0, [a], b -> k1, [b]) -> [(()+a)*(()+b)]`,
at keys that are `long`. -/
theorem cmergeWithFn_typed (S Γ : Ctx) (a b : Ty) :
    HasType S Γ cmergeWithFn
      (fnTy [fnTy [a] (.prim .long), .arr a, fnTy [b] (.prim .long), .arr b]
        (.arr (tupTy [maybeTy a, maybeTy b]))) := by
  unfold cmergeWithFn
  repeat' (first | exact cmergeWithStep_typed _ _ a b | constructor)

/-! ### `mergeGroups` -/

theorem mergeGroupsStep_typed (S Γ : Ctx) (a b : Ty) :
    HasType S Γ (mergeGroupsStep .long)
      (fnTy [.arr (tupTy [.prim .long, .arr a]), .prim .long,
        .arr (tupTy [.prim .long, .arr b]), .prim .long,
        .arr (tupTy [.prim .long, .arr a, .arr b]), .prim .long]
        (.arr (tupTy [.prim .long, .arr a, .arr b]))) := by
  unfold mergeGroupsStep
  repeat' constructor

/-- `mergeGroups :: (Ord k k) => ([k*[a]], [k*[b]]) -> [k*[a]*[b]]`, at keys
that are `long`. -/
theorem mergeGroupsFn_typed (S Γ : Ctx) (a b : Ty) :
    HasType S Γ mergeGroupsFn
      (fnTy [.arr (tupTy [.prim .long, .arr a]), .arr (tupTy [.prim .long, .arr b])]
        (.arr (tupTy [.prim .long, .arr a, .arr b]))) := by
  unfold mergeGroupsFn mergeGroupsG
  repeat' (first | exact mergeGroupsStep_typed _ _ a b | constructor)

/-! ### `zip` -/

theorem zipRLam_typed (S Γ : Ctx) (x y : Ty) :
    HasType S Γ zipRLam
      (.fn (tupTy [tupTy [.arr x, .arr y, .arr (tupTy [x, y])], .prim .long])
        (.prim .unit)) := by
  unfold zipRLam
  repeat' first
    | exact elementFn_typed _ _ x
    | exact elementFn_typed _ _ y
    | apply acell_typed
    | constructor

theorem zipRClo_typed {S Γ : Ctx} {a r : Term} {x y : Ty}
    (ha : HasType S Γ a (tupTy [.arr x, .arr y])) (hr : HasType S Γ r (.arr (tupTy [x, y]))) :
    HasType S Γ (zipRClo a r) (cloTy [.prim .long] (.prim .unit)) := by
  unfold zipRClo
  refine pack_typed (cloBody_subst0 _ _ (tupTy [.arr x, .arr y, .arr (tupTy [x, y])])) ?_
  repeat' (first | exact zipRLam_typed _ _ x y | exact ha | exact hr | constructor)

/-- `zip :: (Array xs x, Array ys y) => (xs, ys) -> [x*y]`, at two arrays. -/
theorem zipFn_typed (S Γ : Ctx) (x y : Ty) :
    HasType S Γ zipFn (fnTy [.arr x, .arr y] (.arr (tupTy [x, y]))) := by
  unfold zipFn
  refine .fixfn (.let_ (A := .prim .long) ?_ (.let_ (A := .arr (tupTy [x, y])) ?_
    (.let_ (A := .prim .unit) (.app (eachRangeCFn_typed _ _ (.prim .unit))
      (.argCons (zipRClo_typed (x := x) (y := y) ?_ ?_) ?_)) ?_)))
  all_goals repeat' (first | exact minFn_typed _ _ | constructor)

/-! ### `foldGroups`, `foldGroupsC` -/

/-- `lowerBoundFi :: (Ord b b) => ([a], a -> b, b, long, long) -> long`, at
keys that are `long`. -/
theorem lowerBoundFi_typed (S Γ : Ctx) (e : Ty) :
    HasType S Γ (lowerBoundFi .long)
      (fnTy [.arr e, fnTy [e] (.prim .long), .prim .long, .prim .long, .prim .long]
        (.prim .long)) := by
  unfold lowerBoundFi
  repeat' constructor

theorem keyLam_typed (S Γ : Ctx) (k v : Ty) :
    HasType S Γ keyLam (fnTy [tupTy [k, v]] k) := by
  unfold keyLam
  repeat' constructor

/-- `pushDownFromTo :: ([a], long, long) -> ()` -/
theorem pushDownFromTo_typed (S Γ : Ctx) (e : Ty) :
    HasType S Γ pushDownFromTo (fnTy [.arr e, .prim .long, .prim .long] (.prim .unit)) := by
  unfold pushDownFromTo
  repeat' constructor

theorem foldGroupsInt_typed (S Γ : Ctx) (a b : Ty) :
    HasType S Γ (foldGroupsInt .long)
      (fnTy [fnTy [a] (.prim .long), fnTy [a, b] b, .arr a, .prim .long, b,
        .arr (tupTy [.prim .long, b]), .prim .long] (.arr (tupTy [.prim .long, b]))) := by
  unfold foldGroupsInt
  repeat' first
    | exact lowerBoundFi_typed _ _ (tupTy [.prim .long, b])
    | exact keyLam_typed _ _ (.prim .long) b
    | exact pushDownFromTo_typed _ _ (tupTy [.prim .long, b])
    | apply acell_typed
    | constructor

/-- `foldGroups :: (Ord k k) => (a -> k, (a,b) -> b, [a], b) -> [k*b]`, at
keys that are `long`. -/
theorem foldGroupsFn_typed (S Γ : Ctx) (a b : Ty) :
    HasType S Γ foldGroupsFn
      (fnTy [fnTy [a] (.prim .long), fnTy [a, b] b, .arr a, b]
        (.arr (tupTy [.prim .long, b]))) := by
  unfold foldGroupsFn foldGroupsG
  repeat' (first | exact foldGroupsInt_typed _ _ a b | constructor)

theorem foldGroupsCInt_typed (S Γ : Ctx) (a b : Ty) :
    HasType S Γ (foldGroupsCInt .long)
      (fnTy [cloTy [a] (.prim .long), fnTy [a, b] b, .arr a, .prim .long, b,
        .arr (tupTy [.prim .long, b]), .prim .long] (.arr (tupTy [.prim .long, b]))) := by
  unfold foldGroupsCInt
  repeat' first
    | exact lowerBoundFi_typed _ _ (tupTy [.prim .long, b])
    | exact keyLam_typed _ _ (.prim .long) b
    | exact pushDownFromTo_typed _ _ (tupTy [.prim .long, b])
    | exact applyCFn_typed _ _ a (.prim .long)
    | apply acell_typed
    | constructor

/-- `foldGroupsC :: (Ord k k) => (exists E.(((E,a)->k)*E), (a,b) -> b, [a], b) -> [k*b]`,
at keys that are `long`. -/
theorem foldGroupsCFn_typed (S Γ : Ctx) (a b : Ty) :
    HasType S Γ foldGroupsCFn
      (fnTy [cloTy [a] (.prim .long), fnTy [a, b] b, .arr a, b]
        (.arr (tupTy [.prim .long, b]))) := by
  unfold foldGroupsCFn foldGroupsCG
  repeat' (first | exact foldGroupsCInt_typed _ _ a b | constructor)

/-! ### `showSAElems`, `fixedCAStr` -/

/-- `showSARange`, for a function to any type `c`; the prelude's is to `[char]`. -/
theorem showSARangeFn_typed (S Γ : Ctx) (a c : Ty) (n : Nat) :
    HasType S Γ showSARangeFn
      (fnTy [fnTy [a] c, .farr a n, .prim .long, .prim .long, .arr c, .prim .long]
        (.arr c)) := by
  unfold showSARangeFn
  repeat' constructor

/-- `showSAElems :: (a -> [char], [:a|n:], long, long) -> [[char]]` -/
theorem showSAElemsFn_typed (S Γ : Ctx) (a : Ty) (n : Nat) :
    HasType S Γ showSAElemsFn
      (fnTy [fnTy [a] (.arr (.prim .char)), .farr a n, .prim .long, .prim .long]
        (.arr (.arr (.prim .char)))) := by
  unfold showSAElemsFn
  repeat' (first | exact showSARangeFn_typed _ _ a (.arr (.prim .char)) n | constructor)

theorem fixedCAToStrFn_typed (S Γ : Ctx) (n : Nat) :
    HasType S Γ fixedCAToStrFn
      (fnTy [.farr (.prim .char) n, .prim .long, .prim .long, .arr (.prim .char), .prim .long]
        (.arr (.prim .char))) := by
  unfold fixedCAToStrFn
  repeat' constructor

/-- `fixedCAStr :: ([:char|n:], long, long) -> [char]` -/
theorem fixedCAStrFn_typed (S Γ : Ctx) (n : Nat) :
    HasType S Γ fixedCAStrFn
      (fnTy [.farr (.prim .char) n, .prim .long, .prim .long] (.arr (.prim .char))) := by
  unfold fixedCAStrFn
  repeat' (first | exact fixedCAToStrFn_typed _ _ n | constructor)

/-! ### `whereB`, `selectB` -/

theorem byteLit_typed (S Γ : Ctx) : ∀ bs, HasType S Γ (byteLit bs) (.arr (.prim .byte))
  | [] => .arrNil
  | _ :: bs => .arrCons .lit (byteLit_typed S Γ bs)

/-- `bvLength :: bitvec -> long` -/
theorem bvLengthFn_typed (S Γ : Ctx) :
    HasType S Γ bvLengthFn (fnTy [.arr (.prim .byte)] (.prim .long)) := by
  unfold bvLengthFn
  repeat' first
    | exact subLIFn_typed _ _
    | exact mulILFn_typed _ _
    | exact subIBFn_typed _ _
    | constructor

/-- `bvIsSet :: (bitvec, long) -> bool` -/
theorem bvIsSetFn_typed (S Γ : Ctx) :
    HasType S Γ bvIsSetFn (fnTy [.arr (.prim .byte), .prim .long] (.prim .bool)) := by
  unfold bvIsSetFn
  repeat' first
    | exact addILFn_typed _ _
    | exact divLIFn_typed _ _
    | exact remLIFn_typed _ _
    | constructor

/-- `counts :: (a -> long, long, [a], long) -> long` -/
theorem countsFn_typed (S Γ : Ctx) (a : Ty) :
    HasType S Γ countsFn
      (fnTy [fnTy [a] (.prim .long), .prim .long, .arr a, .prim .long] (.prim .long)) := by
  unfold countsFn
  repeat' (first | exact addLI_typed _ _ | constructor)

/-- `bvCount8 :: byte -> long`, with its table written out. -/
theorem bvCount8G_typed (S Γ : Ctx) (bs : List UInt8) :
    HasType S Γ (bvCount8G (byteLit bs)) (fnTy [.prim .byte] (.prim .long)) := by
  unfold bvCount8G
  repeat' first
    | exact byteLit_typed _ _ _
    | exact divLIFn_typed _ _
    | exact eqLIFn_typed _ _
    | exact remLIFn_typed _ _
    | constructor

theorem whereBsFn_typed (S Γ : Ctx) :
    HasType S Γ whereBsFn
      (fnTy [.arr (.prim .byte), .prim .long, .prim .long, .arr (.prim .long), .prim .long]
        (.arr (.prim .long))) := by
  unfold whereBsFn
  repeat' (first | exact bvIsSetFn_typed _ _ | exact addLI_typed _ _ | constructor)

/-- `whereB :: bitvec -> [long]` -/
theorem whereBFn_typed (S Γ : Ctx) :
    HasType S Γ whereBFn (fnTy [.arr (.prim .byte)] (.arr (.prim .long))) := by
  unfold whereBFn whereBG
  repeat' first
    | exact whereBsFn_typed _ _
    | exact bvLengthFn_typed _ _
    | exact countsFn_typed _ _ (.prim .byte)
    | exact bvCount8G_typed _ _ _
    | constructor

theorem selectBStepFn_typed (S Γ : Ctx) (a : Ty) :
    HasType S Γ selectBStepFn
      (fnTy [.arr a, .arr (.prim .byte), .prim .long, .prim .long, .arr a, .prim .long]
        (.arr a)) := by
  unfold selectBStepFn
  repeat' first
    | exact bvIsSetFn_typed _ _
    | exact elementFn_typed _ _ a
    | exact addLI_typed _ _
    | constructor

/-- `selectB :: (Array as a) => (as, bitvec) -> [a]`, at an array. -/
theorem selectBFn_typed (S Γ : Ctx) (a : Ty) :
    HasType S Γ selectBFn (fnTy [.arr a, .arr (.prim .byte)] (.arr a)) := by
  unfold selectBFn selectBG
  repeat' first
    | exact selectBStepFn_typed _ _ a
    | exact bvLengthFn_typed _ _
    | exact countsFn_typed _ _ (.prim .byte)
    | exact bvCount8G_typed _ _ _
    | constructor

/-! ### `range` at `int` -/

theorem rangeIntoI_typed (S Γ : Ctx) :
    HasType S Γ rangeIntoI
      (fnTy [.prim .int, .arr (.prim .int), .prim .long] (.arr (.prim .int))) := by
  unfold rangeIntoI
  repeat' (first | exact addLI_typed _ _ | constructor)

/-- `range :: (Subtract a a a, Convert a long, Ord a a, Add a int a) => (a, a) -> [a]`,
at `int`. -/
theorem rangeIFn_typed (S Γ : Ctx) :
    HasType S Γ rangeIFn (fnTy [.prim .int, .prim .int] (.arr (.prim .int))) := by
  unfold rangeIFn
  repeat' (first | exact addLI_typed _ _ | exact rangeIntoI_typed _ _ | constructor)

/-- So a call of one with arguments of those types has the result type:
for `repeat`, an array of the type of what is repeated. -/
theorem repeat_call_typed {S Γ : Ctx} {a : Ty} {x n : Term} (hx : HasType S Γ x a)
    (hn : HasType S Γ n (.prim .long)) :
    HasType S Γ (.app repeatFn (.argCons ".f0" x (.argCons ".f1" n .recNil))) (.arr a) :=
  .app (repeatFn_typed S Γ a) (.argCons hx (.argCons hn .recNil))

/-! ### The types, at types of element the tests use

Each function with an expression that names it at particular types, as a
program would write it, and the theorem above at those types. The
comparison with the compiler (`difftest --preludetypes`) has the compiler
type each expression and requires the type it gives to be the one here. -/

/-- A function of the prelude at particular types: the expression that
names it there, the model's term for it, and its type, with the proof that
the term has it. -/
structure PreludeSig where
  expr : String
  fn : Term
  ty : Ty
  typed : HasType [] [] fn ty

def preludeSigs : List PreludeSig :=
  let I : Ty := .prim .int
  let L : Ty := .prim .long
  let C : Ty := .prim .char
  [ ⟨"repeat :: (int, long) -> [int]", _, _, repeatFn_typed [] [] I⟩,
    ⟨"range :: (long, long) -> [long]", _, _, rangeFn_typed [] []⟩,
    ⟨"range :: (int, int) -> [int]", _, _, rangeIFn_typed [] []⟩,
    ⟨"newBitvec :: long -> bitvec", _, _, newBitvecFn_typed [] []⟩,
    ⟨"reverse :: [int] -> [int]", _, _, reverseFn_typed [] [] I⟩,
    ⟨"selectRange :: ([int], long, long) -> [int]", _, _, selectRangeFn_typed [] [] I⟩,
    ⟨"map :: (int -> long, [int]) -> [long]", _, _, mapFn_typed [] [] I L⟩,
    ⟨"mapIdx :: (([int], long) -> char, [int]) -> [char]", _, _, mapIdxFn_typed [] [] I C⟩,
    ⟨"scanl :: ((long, int) -> long, long, [int]) -> [long]", _, _, scanlFn_typed [] [] I L⟩,
    ⟨"select :: ([int], [long]) -> [int]", _, _, selectFn_typed [] [] I⟩,
    ⟨"unzip :: [int*long] -> ([int]*[long])", _, _, unzipFn_typed [] [] I L⟩,
    ⟨"mapRange :: (int -> long, long, long, [int]) -> [long]", _, _, mapRangeFn_typed [] [] I L⟩,
    ⟨"mapC :: (exists E.(((E, int) -> long) * E), [int]) -> [long]", _, _, mapCFn_typed [] [] I L⟩,
    ⟨"filterMap :: (int -> (() + long), [int]) -> [long]", _, _, filterMapFn_typed [] [] I L⟩,
    ⟨"concat :: [[int]] -> [int]", _, _, concatFn_typed [] [] I⟩,
    ⟨"zipWith :: ((int, long) -> char, [int], [long]) -> [char]", _, _, zipWithFn_typed [] [] I L C⟩,
    ⟨"fmap :: (int -> long, [int]) -> [long]", _, _, fmapFn_typed [] [] I L⟩,
    ⟨"fmap :: (exists E.(((E, int) -> long) * E), [int]) -> [long]", _, _, fmapCFn_typed [] [] I L⟩,
    ⟨"ffilterMMap :: (int -> (() + long), [int]) -> [long]", _, _, ffilterMMapFn_typed [] [] I L⟩,
    ⟨"ffilterMMap :: (exists E.(((E, int) -> (() + long)) * E), [int]) -> [long]", _, _,
      ffilterMMapCFn_typed [] [] I L⟩,
    ⟨"elements :: ([int], long, long) -> [int]", _, _, sliceFn_typed [] [] I⟩,
    ⟨"takeS :: (int, (stream long)) -> [long]", _, _, takeSFn_typed [] [] L⟩,
    ⟨"toArray :: (^x.(() + (int * x))) -> [int]", _, _, toArrayFn_typed [] [] I⟩,
    ⟨"alflatten :: (^x.(() + ([int] * x))) -> [int]", _, _, alflattenFn_typed [] [] I⟩,
    ⟨"selectKeys :: ([long * int], [long]) -> [long * int]", _, _, selectKeysFn_typed [] [] I⟩,
    ⟨"selectKeysFrom :: ([long * int], [long], long) -> (long * [long * int])", _, _,
      selectKeysFromFn_typed [] [] I⟩,
    ⟨"mergeWith :: (int -> long, [int], [int]) -> [int]", _, _, mergeWithFn_typed [] [] I⟩,
    ⟨"cmergeWith :: (int -> long, [int], char -> long, [char]) -> [(() + int) * (() + char)]", _, _,
      cmergeWithFn_typed [] [] I C⟩,
    ⟨"mergeGroups :: ([long * [int]], [long * [char]]) -> [long * [int] * [char]]", _, _,
      mergeGroupsFn_typed [] [] I C⟩,
    ⟨"zip :: ([int], [long]) -> [int * long]", _, _, zipFn_typed [] [] I L⟩,
    ⟨"foldGroups :: (int -> long, (int, char) -> char, [int], char) -> [long * char]", _, _,
      foldGroupsFn_typed [] [] I C⟩,
    ⟨"foldGroupsC :: (exists E.(((E, int) -> long) * E), (int, char) -> char, [int], char) -> [long * char]",
      _, _, foldGroupsCFn_typed [] [] I C⟩,
    ⟨"showSAElems :: (int -> [char], [:int|3:], long, long) -> [[char]]", _, _,
      showSAElemsFn_typed [] [] I 3⟩,
    ⟨"fixedCAStr :: ([:char|3:], long, long) -> [char]", _, _, fixedCAStrFn_typed [] [] 3⟩,
    ⟨"whereB :: bitvec -> [long]", _, _, whereBFn_typed [] []⟩,
    ⟨"selectB :: ([int], bitvec) -> [int]", _, _, selectBFn_typed [] [] I⟩ ]

end HobbesCore
