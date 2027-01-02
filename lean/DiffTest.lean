/-
difftest: checks what the Hobbes compiler did with its test expressions
against the model.

usage: lake exe difftest cases.sexp [--verbose] [--min-agree N] [--expect-differ]

Reads the file hobbes-lean-export writes (lean/difftest/export.C). For every
expression the compiler's typed tree could be written in the model's terms:

  * `infer` has to give the tree the type the compiler gave it. `infer_sound`
    then makes that a typing derivation in the model;
  * where the compiled code returned a value of primitive type, `run` has to
    reach the same constant. `run_steps` makes that an evaluation in the
    model.

Exits with status 1 if any expression disagrees, or if fewer than
`--min-agree` agree (so that an exporter that stops recognising expressions
does not pass by checking nothing). With `--expect-differ` the file is a list
of known disagreements, and status 1 means one of them no longer disagrees.
-/
import Std.Data.HashMap
import HobbesCore
import HobbesCheck

open HobbesCore

-- (the reading of the file is in HobbesCheck.lean, which is also built as a library)

/-! ## Checking a case -/

/-- Whether two constants are the same, bit for bit. -/
def sameConst : Const → Const → Bool
  | .unit, .unit => true
  | .bool a, .bool b => a == b
  | .char a, .char b => a == b
  | .byte a, .byte b => a == b
  | .short a, .short b => a == b
  | .int a, .int b => a == b
  | .long a, .long b => a == b
  | .int128 a, .int128 b => a == b
  | .float a, .float b => a.toBits == b.toBits
  | .double a, .double b => a.toBits == b.toBits
  | _, _ => false

def showConst : Const → String
  | .unit => "()"
  | .bool b => toString b
  | .char c => s!"char {c}"
  | .byte b => s!"byte {b}"
  | .short n => toString n
  | .int n => toString n
  | .long n => s!"{n}L"
  | .int128 n => s!"{n.toInt}H"
  | .float x => toString x
  | .double x => toString x

inductive Outcome where
  /-- The model gives the compiler's type and the compiled code's value. -/
  | agree
  /-- The model gives the compiler's type; the result is not a constant to compare. -/
  | agreeType
  /-- The model gives the compiler's type to an expression that uses names its
  test bound, taking each at the type the compiler has for it. -/
  | agreeOpen
  /-- The exporter or the model has no counterpart for part of the expression. -/
  | outside (why : String)
  /-- The model and the compiler disagree. -/
  | differ (why : String)

/-- More steps than any test expression needs. -/
def fuel : Nat := 1000000

/--
More objects than the model is run to: the store is a list, so each step of a
run that has allocated this many costs as many again, and a loop over ten
thousand elements would take minutes. An expression that allocates more is
set aside, and says so.
-/
def storeCap : Nat := 10000

/--
More elements than a fixed-length array of the model is made with: the array
is a list, and one of a hundred million elements would not fit in memory. An
expression with a longer one has its type checked and is not run.
-/
def cellCap : Nat := 1000000

/-- Whether an exported term has a fixed-length array of more than `cap` elements. -/
partial def arrayOver (cap : Nat) : Sexp → Bool
  | .list xs =>
    (match xs with
      | [.atom a, _, .atom n] => (a == "farr" || a == "fnew") && n.toNat?.getD 0 > cap
      | _ => false) || xs.any (arrayOver cap)
  | _ => false

def longArray : Sexp → Bool := arrayOver cellCap

/--
The elements of the long fixed-length arrays of a store, those of more than
1024 elements. A write to an array makes a list of its elements again, so a
thousand steps cost up to a thousand times this.
-/
def longCells (μ : Store) : Nat :=
  μ.foldl (fun n o => match o with
    | .farray cs => if cs.length > 1024 then n + cs.length else n
    | _ => n) 0

/--
How much a run may cost in elements of long fixed-length arrays, summed over
each thousand steps: fifty thousand steps with an array of a hundred thousand
elements, and every step there is with none over 1024.
-/
def workCap : Nat := 5000000

/--
`run`, a thousand steps at a time, that gives up once the store is past
`storeCap` or the run has cost more than `workCap`. The last part says whether
it gave up for the cost.
-/
def runCappedFrom : Nat → Nat → Store → Term → Store × Term × Bool
  | 0, _, μ, e => (μ, e, false)
  | k + 1, work, μ, e =>
    let (μ', e') := run 1000 μ e
    if μ'.length > storeCap || (step? μ' e').isNone then (μ', e', false)
    else
      let work := work + longCells μ'
      if work > workCap then (μ', e', true) else runCappedFrom k work μ' e'

def runCapped (k : Nat) (μ : Store) (e : Term) : Store × Term × Bool := runCappedFrom k 0 μ e

def longArrayWhy : String :=
  s!"it has a fixed-length array of more than {cellCap} elements, more than the model is made with"

def workWhy : String :=
  "it takes more steps with fixed-length arrays of more than 1024 elements than the model is run to"

/-- Whether an exported term allocates an array that `newArrayZ` fills with zeros. -/
partial def zeroes : Sexp → Bool
  | .list (.atom "anewz" :: _) => true
  | .list (.atom "rzerou" :: _) => true
  | .list xs => xs.any zeroes
  | _ => false

/--
Whether an exported term has an index or a count that the compiler was told
not to compare with the length of its array (`checkArrayBounds(false)`).
-/
partial def uncompared : Sexp → Bool
  | .list (.atom a :: xs) =>
    ["aidxU", "asetU", "acellU", "fidxU", "fsetU", "fcopyU"].contains a || xs.any uncompared
  | .list xs => xs.any uncompared
  | _ => false

/-- The store with a value in every cell that nothing was written to. -/
def written (μ : Store) : Store :=
  let fill : Cells → Cells := List.map (fun c => some (c.getD (.lit .unit)))
  μ.map fun
    | .array cs => .array (fill cs)
    | .farray cs => .farray (fill cs)
    | .record ls cs => .record ls (fill cs)
    | o => o

def check (term type value : Sexp) : Outcome :=
  match toTerm term, toTy type with
  | .error why, _ => .outside why
  | _, .error why => .outside why
  | .ok a, .ok t =>
    match infer [] a with
    | none => .differ "the compiler typed it, the model's rules do not"
    | some t' =>
      if t' ≠ t then .differ s!"the compiler's type is {repr t}, the model's is {repr t'}"
      else
        match toConst value with
        | .ok (some expected) =>
          if longArray term then .outside longArrayWhy else
          match runCapped (fuel / 1000) [] a.erase with
          | (_, .lit got, _) =>
            if sameConst got expected then .agree
            else .differ s!"the compiled code returned {showConst expected}, the model {showConst got}"
          | (store, stopped, spent) =>
            if store.length > storeCap then
              .outside s!"it allocates more than {storeCap} objects, more than the model is run to"
            else if spent then .outside workWhy
            else if (step? store stopped).isSome then .differ "the model did not finish evaluating it"
            -- (stopped at a cell nothing wrote, where there would be a step if every cell
            -- were written: the compiled code read a zero there, and the model has none)
            else if zeroes term && (step? (written store) stopped).isSome then
              .outside "it reads a zero of a zeroed array, and the model's new arrays have none"
            -- (stopped at an index or a count past the end of an array that the compiler was
            -- told not to compare, `Fault .outOfBounds` by `pastUnchecked_sound`: the compiled
            -- code reads or writes there what is not the array's, which the model gives no
            -- value to. Any other stop of such a term is a difference)
            else if uncompared term && pastUnchecked store stopped then
              .outside "it stops in the model past the end of an array, at an index or a count the compiler was told not to compare"
            else .differ "the model's evaluation stops before reaching a constant"
        | _ => .agreeType

/--
As `check`, where the compiled code returned an optional value, written
`(opt)` for none and `(opt VALUE)` for a value of a primitive type: what an
array index gives under `option Safe`. The model has to run to a variant
with the same constructor, and the same value in it.
-/
def checkOptional (term type value : Sexp) : Outcome :=
  match value with
  | .list (.atom "opt" :: rest) =>
    match toTerm term, toTy type with
    | .error why, _ => .outside why
    | _, .error why => .outside why
    | .ok a, .ok t =>
      match infer [] a with
      | none => .differ "the compiler typed it, the model's rules do not"
      | some t' =>
        if t' ≠ t then .differ s!"the compiler's type is {repr t}, the model's is {repr t'}"
        else
          if longArray term then .outside longArrayWhy else
          match runCapped (fuel / 1000) [] a.erase with
          | (store, .loc p, _) =>
            match nth? store p, rest with
            | some (.variant ".f0" _), [] => .agree
            | some (.variant ".f1" (.lit got)), [v] =>
              match toConst v with
              | .ok (some expected) =>
                if sameConst got expected then .agree
                else .differ s!"the compiled code returned {showConst expected}, the model {showConst got}"
              | _ => .differ "the compiled code's value is not one that can be read"
            | some (.variant ".f0" _), _ => .differ "the compiled code returned a value, the model none"
            | some (.variant ".f1" _), _ => .differ "the compiled code returned no value, the model one"
            | _, _ => .differ "the model's evaluation does not reach an optional value"
          | (store, _, spent) =>
            if store.length > storeCap then
              .outside s!"it allocates more than {storeCap} objects, more than the model is run to"
            else if spent then .outside workWhy
            else .differ "the model's evaluation does not reach an optional value"
  | _ => check term type value

/--
An expression with free variables: the names it takes from its test, at the
types in `globals`. There is nothing to run, so only the type is checked.
-/
def checkOpen (globals : List Sexp) (term type : Sexp) : Outcome :=
  match globals.mapM toTy, toTerm term, toTy type with
  | .error why, _, _ => .outside why
  | _, .error why, _ => .outside why
  | _, _, .error why => .outside why
  | .ok Γ, .ok a, .ok t =>
    match infer Γ a with
    | none => .differ "the compiler typed it, the model's rules do not"
    | some t' =>
      if t' ≠ t then .differ s!"the compiler's type is {repr t}, the model's is {repr t'}"
      else .agreeOpen

/--
The expressions whose terms `HobbesCore/Fill.lean` proves something about,
with what the term has to be for the proof to be about what the compiler
compiles. A boot script's function that a proof covers allocates without
filling the memory with zeros, so if the function changes, this has to fail
until the proof is of the new one.
-/
partial def sameTerm : Term → Term → Bool
  | .var x, .var y => x == y
  | .lit c, .lit d => sameConst c d
  | .op2 o a b, .op2 o' a' b' => o == o' && sameTerm a a' && sameTerm b b'
  | .ite c t e, .ite c' t' e' => sameTerm c c' && sameTerm t t' && sameTerm e e'
  | .lam b, .lam b' => sameTerm b b'
  | .fixfn b, .fixfn b' => sameTerm b b'
  | .app f a, .app f' a' => sameTerm f f' && sameTerm a a'
  | .let_ e b, .let_ e' b' => sameTerm e e' && sameTerm b b'
  | .recNil, .recNil => true
  | .arrNil, .arrNil => true
  | .arrCons e a, .arrCons e' a' => sameTerm e e' && sameTerm a a'
  | .argCons l e r, .argCons l' e' r' => l == l' && sameTerm e e' && sameTerm r r'
  | .proj e l, .proj e' l' => l == l' && sameTerm e e'
  | .aidx k a i, .aidx k' a' i' => k == k' && sameTerm a a' && sameTerm i i'
  | .alen a, .alen a' => sameTerm a a'
  | .anew n, .anew n' => sameTerm n n'
  | .anewz p n, .anewz p' n' => p == p' && sameTerm n n'
  | .acell k ls a i, .acell k' ls' a' i' => k == k' && ls == ls' && sameTerm a a' && sameTerm i i'
  | .aset k a i v, .aset k' a' i' v' => k == k' && sameTerm a a' && sameTerm i i' && sameTerm v v'
  | .acut a n, .acut a' n' => sameTerm a a' && sameTerm n n'
  | .op1 o a, .op1 o' a' => o == o' && sameTerm a a'
  | .recCons l e r, .recCons l' e' r' => l == l' && sameTerm e e' && sameTerm r r'
  | .unpack e b, .unpack e' b' => sameTerm e e' && sameTerm b b'
  | .pack e, .pack e' => sameTerm e e'
  | .vcase e l b r, .vcase e' l' b' r' => l == l' && sameTerm e e' && sameTerm b b' && sameTerm r r'
  | .absurd e, .absurd e' => sameTerm e e'
  | .inj l e, .inj l' e' => l == l' && sameTerm e e'
  | .unroll e, .unroll e' => sameTerm e e'
  | .vlift e, .vlift e' => sameTerm e e'
  | .rtail e, .rtail e' => sameTerm e e'
  | .rset e l v, .rset e' l' v' => l == l' && sameTerm e e' && sameTerm v v'
  | .fnew n, .fnew n' => n == n'
  | .fnewz p n, .fnewz p' n' => p == p' && n == n'
  | .rnew ls, .rnew ls' => ls == ls'
  | .flen a, .flen a' => sameTerm a a'
  | .fidx k a i, .fidx k' a' i' => k == k' && sameTerm a a' && sameTerm i i'
  | .fset k a i v, .fset k' a' i' v' => k == k' && sameTerm a a' && sameTerm i i' && sameTerm v v'
  | .fcopy k a s n, .fcopy k' a' s' n' => k == k' && sameTerm a a' && sameTerm s s' && sameTerm n n'
  -- (the terms that are pinned are made of the above)
  | _, _ => false

/-- Whether a function is `newInto` with the chain `intoFn tup ms`. -/
def isNewInto (tup : Bool) (ls : List String) (ms : Members) (f : Term) : Bool :=
  sameTerm f (newInto tup ls ms)

/-- Whether a function is `newIntoN` with the chain for the members `ts`. -/
def isNewIntoN (tup : Bool) (ls : List String) (ts : List Tree) (f : Term) : Bool :=
  sameTerm f (newIntoN tup ls (Tree.members ts))

/-- The code for a member that is read from a connection: `read(fd)`. -/
def readWith (read : Term) : Term → Term := fun t => .app read (.argCons ".f0" t .recNil)

/-- The loops that fill a new array. -/
def pinnedArrays : List (String × (Term → Bool)) :=
  [("size(repeat(7L, 5L))", fun t =>
      match t with
      | .alen (.app f _) => sameTerm f repeatFn
      | _ => false),
   ("size(unzip([(1L, 'a'), (2L, 'b')])..f0)", fun t =>
      match t with
      | .alen (.proj (.app f _) _) => sameTerm f unzipFn
      | _ => false),
   ("size(selectRange([1L, 2L, 3L, 4L, 5L], 1L, 4L))", fun t =>
      match t with
      | .alen (.app f _) => sameTerm f selectRangeFn
      | _ => false),
   ("size(reverse([1L, 2L, 3L]))", fun t =>
      match t with
      | .alen (.app f _) => sameTerm f reverseFn
      | _ => false),
   ("size(select([10L, 20L, 30L], [2L, 0L]))", fun t =>
      match t with
      | .alen (.app f _) => sameTerm f selectFn
      | _ => false),
   ("size(range(1L, 3L))", fun t =>
      match t with
      | .alen (.app f _) => sameTerm f rangeFn
      | _ => false),
   ("size(map(lneg, [1L, 2L, 3L]))", fun t =>
      match t with
      | .alen (.app f _) => sameTerm f mapFn
      | _ => false),
   ("size(fmap(lneg, [1L, 2L, 3L]))", fun t =>
      match t with
      | .alen (.app f _) => sameTerm f (fmapG applyFn elementFn)
      | _ => false),
   -- the same loop with `apply` at a closure
   ("size((\\(.arg0).(let .t.rv0 = .arg0 in fmap(\\(.arg0).(let .t.rv0 = .arg0 in +(.t.rv0, .t.rv0)), [1L, 2L, 3L])))(2L))",
    fun t =>
      match t with
      | .alen (.app (.lam (.let_ _ (.app f _))) _) => sameTerm f (fmapG applyCFn elementFn)
      | _ => false),
   ("size(mapC(toClosure(\\(.arg0).(let .t.rv0 = .arg0 in +(.t.rv0, 1L))), [1L, 2L, 3L]))", fun t =>
      match t with
      | .alen (.app f _) => sameTerm f mapCFn
      | _ => false),
   ("size(mapIdx(\\(.arg0, .arg1).(let .t.rv0 = .arg0 in let .t.rv1 = .arg1 in +((.t.rv0)[arrayIndexFrom(.t.rv1)], .t.rv1)), [1L, 2L, 3L]))",
    fun t =>
      match t with
      | .alen (.app f _) => sameTerm f mapIdxFn
      | _ => false),
   ("size(scanl(\\(.arg0, .arg1).(let .t.rv0 = .arg0 in let .t.rv1 = .arg1 in +(.t.rv0, .t.rv1)), 0L, [1L, 2L, 3L]))",
    fun t =>
      match t with
      | .alen (.app f _) => sameTerm f scanlFn
      | _ => false),
   ("size(zipWith(\\(.arg0, .arg1).(let .t.rv0 = .arg0 in let .t.rv1 = .arg1 in +(.t.rv0, .t.rv1)), [1L, 2L], [3L, 4L, 5L]))",
    fun t =>
      match t with
      | .alen (.app f _) => sameTerm f (zipWithG elementFn elementFn)
      | _ => false),
   ("size(filterMap(\\(.arg0).(let .t.rv0 = .arg0 in if(>(.t.rv0, 1L), |.f1 = +(.t.rv0, 1L)|, |.f0 = ()|)), [1L, 2L, 3L]))",
    fun t =>
      match t with
      | .alen (.app f _) => sameTerm f filterMapFn
      | _ => false),
   ("size(ffilterMMap(\\(.arg0).(let .t.rv0 = .arg0 in if(>(.t.rv0, 1L), |.f1 = +(.t.rv0, 1L)|, |.f0 = ()|)), [1L, 2L, 3L]))",
    fun t =>
      match t with
      | .alen (.app f _) => sameTerm f (ffilterMMapG applyFn elementFn)
      | _ => false),
   ("size((\\(.arg0).(let .t.rv0 = .arg0 in ffilterMMap(\\(.arg0).(let .t.rv0 = .arg0 in if(>(.t.rv0, .t.rv0), |.f1 = +(.t.rv0, 1L)|, |.f0 = ()|)), [1L, 2L, 3L])))(1L))",
    fun t =>
      match t with
      | .alen (.app (.lam (.let_ _ (.app f _))) _) => sameTerm f (ffilterMMapG applyCFn elementFn)
      | _ => false),
   ("size(elements([1L, 2L, 3L, 4L], 1L, 3L))",
    fun t =>
      match t with
      | .alen (.app f _) => sameTerm f sliceFn
      | _ => false),
   ("size(takeS(3, iterateS(0L, \\(.arg0).(let .t.rv0 = .arg0 in +(.t.rv0, 1L)))))",
    fun t =>
      match t with
      | .alen (.app f _) => sameTerm f takeSFn
      | _ => false),
   ("size(toArray(cons(1L, cons(2L, cons(3L, nil(()))))))",
    fun t =>
      match t with
      | .alen (.app f _) => sameTerm f toArrayFn
      | _ => false),
   ("size(concat([[1L, 2L], [3L], [4L, 5L, 6L]]))",
    fun t =>
      match t with
      | .alen (.app f _) => sameTerm f concatFn
      | _ => false),
   ("size(selectKeys([(1L, 10L), (3L, 30L), (5L, 50L)], [3L, 4L, 5L]))",
    fun t =>
      match t with
      | .alen (.app f _) => sameTerm f selectKeysFn
      | _ => false),
   ("size(selectKeysFrom([(1L, 10L), (3L, 30L), (5L, 50L)], [1L, 3L, 4L, 5L], 1L)..f1)",
    fun t =>
      match t with
      | .alen (.proj (.app f _) _) => sameTerm f selectKeysFromFn
      | _ => false),
   ("size(mergeWith(\\(.arg0).(let .t.rv0 = .arg0 in +(.t.rv0, 1L)), [1L, 3L, 5L], [2L, 3L, 6L, 7L]))",
    fun t =>
      match t with
      | .alen (.app f _) => sameTerm f mergeWithFn
      | _ => false),
   ("size(cmergeWith(\\(.arg0).(let .t.rv0 = .arg0 in +(.t.rv0, 1L)), [1L, 3L, 5L], " ++
      "\\(.arg0).(let .t.rv0 = .arg0 in +(.t.rv0, 1L)), [2L, 3L, 6L, 7L]))",
    fun t =>
      match t with
      | .alen (.app f _) => sameTerm f cmergeWithFn
      | _ => false),
   ("size(mergeGroups([(1L, [10L]), (3L, [30L, 31L])], [(2L, [20L]), (3L, [32L]), (7L, [70L])]))",
    fun t =>
      match t with
      | .alen (.app f _) => sameTerm f mergeGroupsFn
      | _ => false),
   ("size(mergeGroups([(1, [10L]), (3, [30L, 31L])], [(2, [20L]), (3, [32L]), (7, [70L])]))",
    fun t =>
      match t with
      | .alen (.app f _) => sameTerm f (mergeGroupsG .int)
      | _ => false),
   ("size(zip([1L, 2L], [3L, 4L, 5L]))",
    fun t =>
      match t with
      | .alen (.app f _) => sameTerm f zipFn
      | _ => false),
   ("bvLength(newBitvec(13L))",
    fun t =>
      match t with
      | .app _ (.argCons _ (.app f _) _) => sameTerm f newBitvecFn
      | _ => false),
   ("size(mapRange(\\(.arg0).(let .t.rv0 = .arg0 in +(.t.rv0, 1L)), 1L, 3L, [1L, 2L, 3L, 4L]))",
    fun t =>
      match t with
      | .alen (.app f _) => sameTerm f mapRangeFn
      | _ => false),
   ("salength(fixedRange::[:long|4L:])",
    fun t =>
      match t with
      | .flen f => sameTerm f (fixedRangeTm 4)
      | _ => false),
   ("salength(fmap(\\(.arg0).(let .t.rv0 = .arg0 in +(.t.rv0, 1L)), fixedRange::[:long|4L:]))",
    fun t =>
      match t with
      | .flen (.app f _) => sameTerm f (fixedFmapG applyFn 4)
      | _ => false)]

/-!
The family of `HobbesCore/RegistryInto.lean` (`IntoFam`): `newInto` with the
code for each member's value given by what it puts around the source
(`Wrap`). Whether a function is one is found by reading the members off its
chain, building `newInto` from them, and comparing that with the function,
exactly.
-/

/-- The code for a member's value, read off a term: what is around `src`. -/
partial def wrapOf (src : Term) (t : Term) : Option Wrap :=
  if sameTerm t src then some .hole else
  match t with
  | .proj a l => (wrapOf src a).map (Wrap.proj · l)
  | .op1 o a => (wrapOf src a).map (Wrap.op1 o ·)
  | .app f (.argCons _ a .recNil) => (wrapOf src a).map (Wrap.call f ·)
  | .app f (.argCons _ g (.argCons _ a .recNil)) => (wrapOf src a).map (Wrap.callWith f g ·)
  | _ => none

/-- The members of a chain (`intoFn`), read off it. -/
partial def chainOf : Term → Option (List (String × Wrap))
  | .fixfn (.lit .unit) => some []
  | .fixfn (.let_ (.rset _ l v) (.let_ (.app next _) _)) => do
    let w ← wrapOf (.proj (.var 0) ".f0") v
    let rest ← chainOf next
    pure ((l, w) :: rest)
  | _ => none

/-- `Heads`, of the labels of a chain's members. -/
def headsB (ls : List String) : Nat → List String → Bool
  | _, [] => true
  | k, l :: rest => idx? (viewLabels ls k) l == some 0 && headsB ls (k + 1) rest

/--
The members a function is `newInto` of, where it is `newInto tup ls
(wrapMembers ws)` for some `tup`, with `Heads ls 0` of the members and as many
labels as members: all of `IntoFam` but what it asks of the functions in the
members' code.
-/
def intoFamOf (f : Term) : Option (List (String × Wrap)) :=
  match f with
  | .fixfn (.let_ (.let_ _ (.rnew ls)) (.let_ (.app chain _) _)) =>
    match chainOf chain with
    | some ws =>
      if [false, true].any (fun tup => sameTerm f (newInto tup ls (wrapMembers ws))) &&
          headsB ls 0 (ws.map (·.1)) && ls.length == ws.length then some ws else none
    | none => none
  | _ => none

/--
What a function would be made of if it were one of the registry's family,
for `Term.safeB` to check: nothing is taken on trust from this.
-/
def intoPartsOf (f : Term) : Option IntoParts :=
  match f with
  | .fixfn (.let_ (.let_ _ (.rnew ls)) (.let_ (.app chain _) _)) =>
    match chainOf chain with
    | some ws =>
      [false, true].findSome? (fun tup =>
        if sameTerm f (newInto tup ls (wrapMembers ws)) then some (tup, ls, ws) else none)
    | none => none
  | _ => none

/-- The functions in the code for a member's value. -/
def wrapFns : Wrap → List Term
  | .hole => []
  | .proj w _ | .op1 _ w => wrapFns w
  | .call f w => f :: wrapFns w
  | .callWith f g w => f :: g :: wrapFns w

/--
The chains that fill a new record. The first four are also read as functions
of the family (`intoFamOf`), which is how the safe subset takes them.
-/
def pinnedRecords : List (String × (Term → Bool)) :=
  [-- `convert` at a record, a member at a time by its name
   ("convert({a = 3S, b = 4})::{ a:int, b:long }.b", fun t =>
      match t with
      | .proj (.app f _) _ =>
        isNewInto false ["a", "b"]
          [("a", fun t => .op1 (.conv .s2i) (.proj t "a")),
           ("b", fun t => .op1 (.conv .i2l) (.proj t "b"))] f && (intoFamOf f).isSome
      | _ => false),
   -- `flip`, each member the array of the member of that name in the records
   ("size(flip([{a = 1, b = 2L}, {a = 3, b = 4L}]).b)", fun t =>
      match t with
      | .alen (.proj (.app f _) _) => isNewInto false ["a", "b"] (flipMembers ["a", "b"]) f && (intoFamOf f).isSome
      | _ => false),
   ("size(flip([{a = 1, b = 2L, c = 3S}, {a = 3, b = 4L, c = 5S}]).c)", fun t =>
      match t with
      | .alen (.proj (.app f _) _) =>
        isNewInto false ["a", "b", "c"] (flipMembers ["a", "b", "c"]) f && (intoFamOf f).isSome
      | _ => false),
   -- and at a tuple, a member at a time in order
   ("convert((3S, 4, 5L))::(int * long * long)..f1", fun t =>
      match t with
      | .proj (.app f _) _ =>
        isNewInto true [".f0", ".f1", ".f2"]
          [(".f0", fun t => .op1 (.conv .s2i) (.proj t ".f0")),
           (".f0", fun t => .op1 (.conv .i2l) (.proj t ".f0")),
           (".f0", fun t => .proj t ".f0")] f && (intoFamOf f).isSome
      | _ => false),
   -- and at a record with a record inside it, which is filled in place
   ("convert({a = {x = 1S, y = 2}, b = 4})::{ a:{ x:int, y:long }, b:long }.a.y", fun t =>
      match t with
      | .proj (.proj (.app f _) _) _ =>
        isNewIntoN false ["a", "b"]
          [.inl "a" (fun t => .proj t "a") false ["x", "y"]
             [.val "x" (fun t => .op1 (.conv .s2i) (.proj t "x")),
              .val "y" (fun t => .op1 (.conv .i2l) (.proj t "y"))],
           .val "b" (fun t => .op1 (.conv .i2l) (.proj t "b"))] f
      | _ => false),
   -- a tuple inside a tuple
   ("convert((1S, (2S, 3), 4))::(int * (int * long) * long)..f1..f1", fun t =>
      match t with
      | .proj (.proj (.app f _) _) _ =>
        isNewIntoN true [".f0", ".f1", ".f2"]
          [.val ".f0" (fun t => .op1 (.conv .s2i) (.proj t ".f0")),
           .inl ".f0" (fun t => .proj t ".f0") true [".f0", ".f1"]
             [.val ".f0" (fun t => .op1 (.conv .s2i) (.proj t ".f0")),
              .val ".f0" (fun t => .op1 (.conv .i2l) (.proj t ".f0"))],
           .val ".f0" (fun t => .op1 (.conv .i2l) (.proj t ".f0"))] f
      | _ => false),
   -- and a record inside a record inside a record
   ("convert({a = {p = {x = 1S}, q = 2}, b = 4})::{ a:{ p:{ x:int }, q:long }, b:long }.a.p.x",
    fun t =>
      match t with
      | .proj (.proj (.proj (.app f _) _) _) _ =>
        isNewIntoN false ["a", "b"]
          [.inl "a" (fun t => .proj t "a") false ["p", "q"]
             [.inl "p" (fun t => .proj t "p") false ["x"]
                [.val "x" (fun t => .op1 (.conv .s2i) (.proj t "x"))],
              .val "q" (fun t => .op1 (.conv .i2l) (.proj t "q"))],
           .val "b" (fun t => .op1 (.conv .i2l) (.proj t "b"))] f
      | _ => false),
   -- `readFrom` on a connection, at a record, a tuple and a record with a record inside
   -- it. The functions that read an `int` and a `long` are names from outside the term,
   -- so they are variables in it, each counted past the binders around where it is used
   ("\\.local:fd.readFrom(fd)::{ a:int, b:long }.b", fun t =>
      match t with
      | .lam (.proj (.app f _) _) =>
        isNewInto false ["a", "b"]
          [("a", readWith (.var 6)), ("b", readWith (.var 10))] f
      | _ => false),
   ("\\.local:fd.readFrom(fd)::(int * long)..f1", fun t =>
      match t with
      | .lam (.proj (.app f _) _) =>
        isNewInto false [".f0", ".f1"]
          [(".f0", readWith (.var 6)), (".f0", readWith (.var 10))] f
      | _ => false),
   ("\\.local:fd.readFrom(fd)::{ a:{ x:int, y:long }, b:long }.a.y", fun t =>
      match t with
      | .lam (.proj (.proj (.app f _) _) _) =>
        isNewIntoN false ["a", "b"]
          [.inl "a" (fun (t : Term) => t) false ["x", "y"]
             [.val "x" (readWith (.var 8)), .val "y" (readWith (.var 12))],
           .val "b" (readWith (.var 10))] f
      | _ => false)]

/--
The loops that fold a sequence into groups. (A list of their own: one list of
all the loops is longer than Lean will take the type of each member from.)
-/
def pinnedGroups : List (String × (Term → Bool)) :=
  [("size(foldGroups(\\(.arg0).(let .t.rv0 = .arg0 in .t.rv0), " ++
      "\\(.arg0, .arg1).(let .t.rv0 = .arg0 in let .t.rv1 = .arg1 in +(.t.rv1, .t.rv0)), " ++
      "[3L, 1L, 3L, 2L], 0L))",
    fun t =>
      match t with
      | .alen (.app f _) => sameTerm f foldGroupsFn
      | _ => false),
   ("size((\\(.arg0).(let .t.rv0 = .arg0 in foldGroupsC(" ++
      "\\(.arg0).(let .t.rv0 = .arg0 in +(.t.rv0, .t.rv0)), " ++
      "\\(.arg0, .arg1).(let .t.rv0 = .arg0 in let .t.rv1 = .arg1 in +(.t.rv1, .t.rv0)), " ++
      "[3L, 1L, 3L, 2L], 0L)))(10L))",
    fun t =>
      match t with
      | .alen (.app (.lam (.let_ _ (.app f _))) _) => sameTerm f foldGroupsCFn
      | _ => false),
   -- and at keys of other primitive types: `int`, `double`, and `int` with a closure
   ("size(foldGroups(\\(.arg0).(let .t.rv0 = .arg0 in .t.rv0), " ++
      "\\(.arg0, .arg1).(let .t.rv0 = .arg0 in let .t.rv1 = .arg1 in +(.t.rv1, 1L)), " ++
      "[3, 1, 3, 2], 0L))",
    fun t =>
      match t with
      | .alen (.app f _) => sameTerm f (foldGroupsG .int)
      | _ => false),
   ("size(foldGroups(\\(.arg0).(let .t.rv0 = .arg0 in .t.rv0), " ++
      "\\(.arg0, .arg1).(let .t.rv0 = .arg0 in let .t.rv1 = .arg1 in +(.t.rv1, 1L)), " ++
      "[2.5, 1.5, 2.5], 0L))",
    fun t =>
      match t with
      | .alen (.app f _) => sameTerm f (foldGroupsG .double)
      | _ => false),
   ("size((\\(.arg0).(let .t.rv0 = .arg0 in foldGroupsC(" ++
      "\\(.arg0).(let .t.rv0 = .arg0 in +(.t.rv0, .t.rv0)), " ++
      "\\(.arg0, .arg1).(let .t.rv0 = .arg0 in let .t.rv1 = .arg1 in +(.t.rv1, 1L)), " ++
      "[3, 1, 3, 2], 0L)))(10))",
    fun t =>
      match t with
      | .alen (.app (.lam (.let_ _ (.app f _))) _) => sameTerm f (foldGroupsCG .int)
      | _ => false)]

/--
The programs `HobbesCore/SafeExamples.lean` shows to be of the safe subset
with the registry: each is the whole term the compiler compiles the expression
to, so the examples are of programs there are.
-/
def pinnedSafe : List (String × (Term → Bool)) :=
  [("size(repeat(7L, 5L))", fun t => sameTerm t repeatEx),
   ("size(selectKeys([(1L, 10L), (3L, 30L), (5L, 50L)], [3L, 4L, 5L]))",
    fun t => sameTerm t selectKeysEx),
   ("size(mergeWith(\\(.arg0).(let .t.rv0 = .arg0 in +(.t.rv0, 1L)), [1L, 3L, 5L], [2L, 3L, 6L, 7L]))",
    fun t => sameTerm t mergeWithEx),
   ("let .t.rv0 = newArrayZ(3L)::[int] in let .t.rv0 = (.t.rv0)[arrayIndexFrom(1)] <- 7 in +(+((.t.rv0)[arrayIndexFrom(0)], (.t.rv0)[arrayIndexFrom(1)]), (.t.rv0)[arrayIndexFrom(2)])",
    fun t => sameTerm t zeroedEx),
   ("case (variantLiftTail(|b = 5|)::|a:char, b:int|) {a.0, b.+(b, 1)}",
    fun t => sameTerm t vliftEx)]

/--
The loops `showFA` shows part of a fixed-length array with. `showFA` is a
method of a class, and at each type what the compiler puts for it is the
instance's function, whose own code is the call below: at `char` of
`fixedCAStr` between two `"\""`, at `byte` of `showSAElems` in a `concat`
after `"0x"`, and at any other type of `showSAElems` in a `cdelim` between
`"[:"` and `":]"`.
-/
def pinnedShow : List (String × (Term → Bool)) :=
  [("let .t.rv0 = newPrimZ(())::[:char|4L:] in let .t.rv0 = saelem(.t.rv0, 0L) <- " ++
      "'a' in let .t.rv0 = saelem(.t.rv0, 1L) <- 'b' in let .t.rv0 = saelem(.t.rv0, " ++
      "2L) <- 'c' in showFA(.t.rv0, 0L, 4L)",
    fun t =>
      match t with
      | .let_ _ (.let_ _ (.let_ _ (.let_ _ (.app (.fixfn
          (.app _ (.argCons _ (.app _ (.argCons _ _ (.argCons _ (.app f _) _))) _))) _)))) =>
        sameTerm f fixedCAStrFn
      | _ => false),
   ("let .t.rv0 = newPrimZ(())::[:byte|3L:] in let .t.rv0 = saelem(.t.rv0, 0L) <- 01 " ++
      "in let .t.rv0 = saelem(.t.rv0, 1L) <- ab in let .t.rv0 = saelem(.t.rv0, 2L) <- " ++
      "03 in showFA(.t.rv0, 0L, 3L)",
    fun t =>
      match t with
      | .let_ _ (.let_ _ (.let_ _ (.let_ _ (.app (.fixfn
          (.app _ (.argCons _ _ (.argCons _ (.app _ (.argCons _ (.app f _) _)) _)))) _)))) =>
        sameTerm f showSAElemsFn
      | _ => false),
   ("let .t.rv0 = newPrimZ(())::[:int|3L:] in let .t.rv0 = saelem(.t.rv0, 0L) <- 1 " ++
      "in let .t.rv0 = saelem(.t.rv0, 1L) <- 2 in let .t.rv0 = saelem(.t.rv0, 2L) <- 3 " ++
      "in showFA(.t.rv0, 0L, 3L)",
    fun t =>
      match t with
      | .let_ _ (.let_ _ (.let_ _ (.let_ _ (.app (.fixfn
          (.app _ (.argCons _ (.arrCons _ (.arrCons (.app _ (.argCons _ (.app f _) _)) _)) _)))
          _)))) =>
        sameTerm f showSAElemsFn
      | _ => false)]

/--
`selectKeys` and `selectKeysFrom` at keys that are not `long`: the same two
loops with the comparison of the key type in them. And `range` at `int`.
-/
def pinnedKeys : List (String × (Term → Bool)) :=
  [("size(range(2147483647, neg(2147483647)))",
    fun t =>
      match t with
      | .alen (.app f _) => sameTerm f rangeIFn
      | _ => false),
   ("size(selectKeys([(1, 10L), (3, 30L), (5, 50L)], [3, 4, 5]))",
    fun t =>
      match t with
      | .alen (.app f _) => sameTerm f (selectKeysG .int)
      | _ => false),
   ("size(selectKeys([('a', 1L), ('c', 3L), ('e', 5L)], ['c', 'd', 'e']))",
    fun t =>
      match t with
      | .alen (.app f _) => sameTerm f (selectKeysG .char)
      | _ => false),
   ("size(selectKeysFrom([(1, 10L), (3, 30L), (5, 50L)], [1, 3, 4, 5], 1L)..f1)",
    fun t =>
      match t with
      | .alen (.proj (.app f _) _) => sameTerm f (selectKeysFromG .int)
      | _ => false),
   ("size(selectKeysFrom([('a', 1L), ('c', 3L)], ['a', 'c'], 0L)..f1)",
    fun t =>
      match t with
      | .alen (.proj (.app f _) _) => sameTerm f (selectKeysFromG .char)
      | _ => false)]

/--
`whereB` and `selectB`, with the table of bit counts they read written into
them (the exporter writes the constant `nybBCounts` where it is named).
-/
def pinnedWhere : List (String × (Term → Bool)) :=
  [("size(whereB(convert([03, ff])::bitvec))",
    fun t => match t with
      | .alen (.app f _) => sameTerm f whereBFn
      | _ => false),
   ("size(selectB([1L, 2L, 3L], convert([03, fd])::bitvec))",
    fun t => match t with
      | .alen (.app f _) => sameTerm f selectBFn
      | _ => false)]

/--
The call the compiler writes to copy the characters a regex's capture groups
are found in (`unpackCaptureVars` in `lang/pat/regex.C`), whole: the loop, and
the new array and both lengths taken from the one array.
-/
def pinnedCapture : List (String × (Term → Bool)) :=
  [("let .t1.rv0 = ['a', 'b', 'c']::[char] in size(regexCaptureChars(.t1.rv0, 0L, size(.t1.rv0), newArray(size(.t1.rv0))))",
    fun t => match t with
      | .let_ _ (.alen c) => sameTerm c (regexCaptureCharsOf (.var 0))
      | _ => false)]

def pinned : List (String × (Term → Bool)) :=
  pinnedArrays ++ pinnedGroups ++ pinnedShow ++ pinnedRecords ++ pinnedSafe ++ pinnedWhere ++ pinnedKeys ++
    pinnedCapture

/--
An exported expression with the numbers taken out of the names the compiler
makes up for a lambda's arguments (`.t115359.rv0`), which change whenever a
test is added before it.
-/
partial def stableName (s : String) : String :=
  -- (a loop, not a recursion a character deep: an expression's source can be long)
  let rec go (acc : Array Char) : List Char → Array Char
    | '.' :: 't' :: rest => go ((acc.push '.').push 't') (rest.dropWhile Char.isDigit)
    | c :: rest => go (acc.push c) rest
    | [] => acc
  String.mk (go #[] s.toList).toList

/-- Whether each pinned expression is among the lines, as the term it is pinned to. -/
def checkPinned (lines : Array String) : IO Bool := do
  let mut ok := true
  for (src, isIt) in pinned do
    let mut found := false
    for line in lines do
      let .ok (s, _) := parseSexp line.toList | continue
      -- an expression that names a global (`lneg`) is exported as `open`
      let some (src', term) := (match s with
        | .list [.atom "case", .str src', term, _, _] => some (src', term)
        | .list [.atom "open", .str src', _, term, _] => some (src', term)
        | _ => none) | continue
      if stableName src' != stableName src then continue
      found := true
      match toTerm term with
      | .ok a =>
        if !isIt a.erase then
          IO.println s!"PINNED      {src}\n              its term is not the one the proof is about"
          ok := false
      | .error why =>
        IO.println s!"PINNED      {src}\n              {why}"
        ok := false
    if !found then
      IO.println s!"PINNED      {src}\n              no test compiles it"
      ok := false
  if ok then IO.println s!"{pinned.length} pinned terms are the ones the proofs are about"
  return ok

/-! ## The safe subset with the registry

`filling_safe_type_safety` is of a program whose indexes are all checked and
whose only `newArray`, `newPrim` and `unsafeSetLength` are inside the functions
of `Filling`, and `checked_program_memory_safe` of those and of `convert` at a
record with records inside it, with members read of the result.
`--safe-subset` counts how many of the test expressions are such programs,
and what keeps the others out. With `--safe-accepted` it fails if a closed
expression `option Safe` accepts, which the model types, is not one; if the
option does not refuse the names the model's terms outside the subset are
written from (`deniedNames`); and the expressions the option translates to
another type are run as well, as the option translates them, and one of
those that differs from the compiled code fails it.
-/

/-- The functions of `Filling0`: the registry but for its family. -/
def fillingFns : List Term :=
  [repeatFn, rangeFn, newBitvecFn, reverseFn, selectRangeFn, mapFn, mapIdxFn, scanlFn, selectFn,
   unzipFn, mapRangeFn, mapCFn, filterMapFn, concatFn, zipWithG elementFn elementFn,
   fmapG applyFn elementFn, fmapG applyCFn elementFn, ffilterMMapG applyFn elementFn,
   ffilterMMapG applyCFn elementFn, sliceFn, takeSFn, toArrayFn, selectKeysFn,
   mergeWithFn, cmergeWithFn, mergeGroupsFn, zipFn, selectKeysFromFn, foldGroupsFn,
   foldGroupsCFn, showSAElemsFn, fixedCAStrFn, whereBFn, selectBFn] ++
  -- (`selectKeys` and `selectKeysFrom` at keys of the other types that have an order)
  [Prim.char, .byte, .short, .int, .int128, .float, .double].flatMap
    (fun p => [selectKeysG p, selectKeysFromG p]) ++
  -- (`foldGroups`, `foldGroupsC` and `mergeGroups` at keys of the other types that have an order)
  [Prim.char, .byte, .short, .int, .int128, .float, .double].flatMap
    (fun p => [foldGroupsG p, foldGroupsCG p, mergeGroupsG p]) ++
  -- (`range` at `int`)
  [rangeIFn] ++
  -- (`foldGroups` and `mergeGroups` at keys compared by functions that do not look at them)
  [foldGroupsUFn, mergeGroupsUFn]

/--
Whether a term is one of the calls of the registry: `fixedRange` at a type
`[:long|n:]`, which is `initFixedRange` called with a new fixed-length array.
-/
def isFillingCall : Term → Bool
  | .app f (.argCons l (.let_ u (.fnew n)) r) =>
    decide (n < 2 ^ 63) && sameTerm (.app f (.argCons l (.let_ u (.fnew n)) r)) (fixedRangeTm n)
  | _ => false

/-- Whether a function is `fmap` over a fixed-length array of some length, with either `apply`. -/
def isFixedFmap : Term → Bool
  | .fixfn (.app g (.argCons l0 a0 (.argCons l1 a1 (.argCons l2 a2
      (.argCons l3 (.let_ u (.fnew n)) r))))) =>
    let f := Term.fixfn (.app g (.argCons l0 a0 (.argCons l1 a1 (.argCons l2 a2
      (.argCons l3 (.let_ u (.fnew n)) r)))))
    decide (n < 2 ^ 63) && (sameTerm f (fixedFmapG applyFn n) || sameTerm f (fixedFmapG applyCFn n))
  | _ => false

/-- An index that is not checked, by what it does. -/
def uncheckedGap (what : String) : Bounds → List String
  | .checked => []
  | .unchecked => [s!"an unchecked {what}"]

/--
What keeps a term out of the safe subset with the registry: each unchecked
index, and each `newArray`, `newPrim` and `unsafeSetLength` that is not inside
a function of the registry or a call that is in it. `fam` says which functions
are of the registry's family.
-/
partial def safeGapsWith (fam : Term → Bool) : Term → List String
  | .var _ | .lit _ | .recNil | .arrNil | .loc _ => []
  | .op1 _ a | .lam a | .proj a _ | .inj _ a | .absurd a | .alen a | .flen a | .roll a
  | .unroll a | .vlift a | .rtail a | .pack a => safeGapsWith fam a
  | .op2 _ a b | .let_ a b | .recCons _ a b | .argCons _ a b | .rset a _ b
  | .arrCons a b | .unpack a b => safeGapsWith fam a ++ safeGapsWith fam b
  | .app a b => if isFillingCall (.app a b) then [] else safeGapsWith fam a ++ safeGapsWith fam b
  | .ite a b c | .vcase a _ b c => safeGapsWith fam a ++ safeGapsWith fam b ++ safeGapsWith fam c
  | .fixfn b =>
    if fillingFns.any (sameTerm (.fixfn b)) || isFixedFmap (.fixfn b) || fam (.fixfn b) then []
    else safeGapsWith fam b
  | .aidx k a i => uncheckedGap "read of an array" k ++ safeGapsWith fam a ++ safeGapsWith fam i
  | .acell k _ a i => uncheckedGap "write to a member of an array's element" k ++ safeGapsWith fam a ++ safeGapsWith fam i
  | .aset k a i v => uncheckedGap "write to an array" k ++ safeGapsWith fam a ++ safeGapsWith fam i ++ safeGapsWith fam v
  | .fidx k a i => uncheckedGap "read of a fixed-length array" k ++ safeGapsWith fam a ++ safeGapsWith fam i
  | .fset k a i v =>
    uncheckedGap "write to a fixed-length array" k ++ safeGapsWith fam a ++ safeGapsWith fam i ++ safeGapsWith fam v
  | .fcopy k a s n =>
    uncheckedGap "copy to a fixed-length array" k ++ safeGapsWith fam a ++ safeGapsWith fam s ++ safeGapsWith fam n
  | .anew n => "a newArray outside the functions proved to fill theirs" :: safeGapsWith fam n
  | .acut a n => "an unsafeSetLength outside the functions proved to set theirs" :: safeGapsWith fam a ++ safeGapsWith fam n
  | .fnew _ => ["a new fixed-length array (newPrim) outside the functions proved to fill theirs"]
  -- (a zeroed array of a primitive type has nothing unwritten)
  | .anewz _ n => safeGapsWith fam n
  | .fnewz _ _ => []
  | .rnew _ => ["a new record (newPrim) outside the functions proved to fill theirs"]

/-- A term with no free variable that is a function: renaming every variable changes nothing. -/
def isClosedFn (f : Term) : Bool :=
  (match f with
   | .fixfn _ | .lam _ => true
   | _ => false) && sameTerm (f.rename (· + 1)) f

/--
Whether a function is of the registry's family (`IntoFam (FnOk Filling0)`): it
is `newInto` of members whose code calls only closed functions with nothing
that keeps them out of the safe subset with the functions of `Filling0`.
-/
def isIntoFam (f : Term) : Bool :=
  match intoFamOf f with
  | some ws =>
    ws.all (fun p => (wrapFns p.2).all (fun g =>
      isClosedFn g && (safeGapsWith (fun _ => false) g).isEmpty))
  | none => false

/--
What keeps a term out of the safe subset with the registry. None, where
`Term.SafeWith Filling` holds of the term.
-/
def safeGapsReg : Term → List String := safeGapsWith isIntoFam

/-- The members read of a term, and what they are read of: `t.a.y` is `(["a", "y"], t)`. -/
def peelProjs : Term → List String × Term
  | .proj t l => let (ps, b) := peelProjs t; (ps ++ [l], b)
  | t => ([], t)

/--
The tree of a chain for a record with records inside it (`intoN`), read off
the chain and off what makes the record ready (`initN`), which has the
members of each record inside.
-/
partial def treesOf : Term → Term → Option (List WTree)
  | .fixfn (.lit .unit), _ => some []
  | .fixfn (.let_ (.rset _ l v) (.let_ (.app next _) _)), .lam (.app init _) => do
    let w ← wrapOf (.proj (.var 0) ".f0") v
    let rest ← treesOf next init
    pure (.val l w :: rest)
  | .fixfn (.let_ (.app g (.argCons _ v (.argCons _ (.proj _ l) .recNil))) (.let_ (.app next _) _)),
    .lam (.let_ (.rset _ _ (.rnew ils)) (.let_ (.app i _) (.app init _))) => do
    let w ← wrapOf (.proj (.var 0) ".f0") v
    let inner ← treesOf g i
    let rest ← treesOf next init
    let tup := sameTerm g (intoN true (Tree.members (WTree.trees inner)))
    pure (.inl l w tup ils inner :: rest)
  | _, _ => none

/--
What a term would be made of if it were `convert` at a record with records
inside it and members read of the result, for `Term.nestedB` to check: nothing
is taken on trust from this.
-/
def nestedPartsOf (e : Term) : Option NestedParts :=
  let (ps, b) := peelProjs e
  match b with
  | .app (.fixfn (.let_ (.let_ u (.let_ (.rnew ls) (.let_ (.app init x) y))) (.let_ (.app chain z) w)))
      (.argCons _ s .recNil) =>
    match treesOf chain init with
    | some ts =>
      let f : Term :=
        .fixfn (.let_ (.let_ u (.let_ (.rnew ls) (.let_ (.app init x) y))) (.let_ (.app chain z) w))
      some (sameTerm f (newIntoN true ls (Tree.members (WTree.trees ts))), ls, ts, ps, s)
    | none => none
  | _ => none

/-- The functions the code for the values in a tree calls. -/
partial def treeFns : List WTree → List Term
  | [] => []
  | .val _ w :: rest => wrapFns w ++ treeFns rest
  | .inl _ w _ _ ts :: rest => wrapFns w ++ treeFns ts ++ treeFns rest

/-- Whether each record of a tree has a member for each label, written through the first
label of what the chain is handed. -/
partial def treeHeads (ls : List String) (ts : List WTree) : Bool :=
  headsB ls 0 (ts.map WTree.label) && ls.length == ts.length &&
    ts.all (fun t => match t with
      | .val _ _ => true
      | .inl _ _ _ ils inner => treeHeads ils inner)

/--
Whether a term is `convert` at a record with records inside it, called with a
source of the safe subset, and members that are in the record read of the
result: what `nested_never_unwritten` is of.
-/
def isNestedProgram (e : Term) : Bool :=
  match nestedPartsOf e with
  | some (tup, ls, ts, ps, s) =>
    sameTerm e (NestedParts.term (tup, ls, ts, ps, s)) && treeHeads ls ts &&
      Tree.pathB ls (WTree.trees ts) ps && (safeGapsReg s).isEmpty &&
      (treeFns ts).all (fun g => isClosedFn g && (safeGapsWith (fun _ => false) g).isEmpty)
  | none => false

/--
What keeps a term out of what `checked_program_memory_safe` is of. None, where
`Term.SafeWith Filling` holds of the term, or it is a program
`isNestedProgram` accepts.
-/
def safeGaps (e : Term) : List String :=
  if isNestedProgram e then [] else safeGapsReg e

/--
What `option Safe` is to make of a name on its own, for each name the
exporter writes one of the model's terms outside the safe subset from
(`lean/difftest/termwriter.C`), and of two names it has no reason to refuse
(so that an exporter that answered `refused` to everything would be noticed).
-/
def deniedNames : List (String × String × String) :=
  [("newArray", "refused", "anew"),
   ("newPrim", "refused", "fnew and rnew"),
   ("newPrimZ", "refused", "a zeroed record with a member that has no zero"),
   ("unsafeSetLength", "refused", "acut"),
   ("saelem", "refused", "unchecked fidx and fset"),
   ("saacopy", "refused", "unchecked fcopy"),
   ("element", "\"elementM\"", "unchecked aidx, aset and acell"),
   ("salength", "accepted", "flen"),
   ("length", "accepted", "alen")]

/-- Whether a function occurs in a term (as `sameTerm` has it). -/
partial def callsFn (f : Term) : Term → Bool
  | .var _ | .lit _ | .recNil | .arrNil | .loc _ | .fnew _ | .fnewz _ _ | .rnew _ => false
  | .op1 _ a | .lam a | .proj a _ | .inj _ a | .absurd a | .alen a | .flen a | .roll a
  | .unroll a | .vlift a | .rtail a | .pack a | .anew a | .anewz _ a => callsFn f a
  | .op2 _ a b | .app a b | .let_ a b | .recCons _ a b | .argCons _ a b | .rset a _ b
  | .arrCons a b | .unpack a b | .aidx _ a b | .acell _ _ a b | .fidx _ a b | .acut a b =>
    callsFn f a || callsFn f b
  | .ite a b c | .vcase a _ b c | .aset _ a b c | .fset _ a b c | .fcopy _ a b c =>
    callsFn f a || callsFn f b || callsFn f c
  | .fixfn b => sameTerm (.fixfn b) f || callsFn f b

/--
The count of the test expressions that are programs of the safe subset with
the registry: of the closed expressions the model types as the compiler does,
those with nothing that `safeGaps` finds.
-/
def safeSubset (lines : Array String) (verbose : Bool) (accepted : Option (Array String) := none) :
    IO UInt32 := do
  -- what the exporter recorded of `option Safe` (HOBBES_LEAN_SAFE) for each
  -- source: "yes", "retyped", or the refusal. One that was compiled more
  -- than once keeps the worst of what it was given
  let rank (v : String) : Nat := if v == "yes" then 0 else if v == "retyped" then 1 else 2
  let mut recorded : Std.HashMap String String := {}
  for line in accepted.getD #[] do
    let entry : Option (String × String) := match parseSexp line.toList with
      | .ok (.list [.atom "safe", .str src, .atom v], _) => some (src, v)
      | .ok (.list [.atom "safe", .str src, .str why], _) => some (src, why)
      | _ => none
    if let some (src, v) := entry then
      match recorded[src]? with
      | some old => if rank v > rank old then recorded := recorded.insert src v
      | none => recorded := recorded.insert src v
  -- the sources that a compiler told not to compare indexes compiled
  let mut unchecked : Std.HashSet String := {}
  for line in accepted.getD #[] do
    if let .ok (.list [.atom "unchecked", .str src], _) := parseSexp line.toList then
      unchecked := unchecked.insert src
  -- counts, for all the expressions and for each answer of the option:
  -- in the subset, not in it, outside the model
  let mut counts : Std.HashMap String (Nat × Nat × Nat) := {}
  let mut kinds : Std.HashMap String (Std.HashMap String Nat) := {}
  let mut refusals : Std.HashMap String Nat := {}
  let mut unproved := 0
  for line in lines do
    let src := match parseSexp line.toList with
      | .ok (.list (.atom _ :: .str src :: _), _) => src
      | _ => ""
    let answer : String := match recorded[src]? with
      | some v =>
        if rank v == 2 then "refused"
        -- (the theorem is of indexes that are compared. A source can have been
        -- compiled both ways, so this is asked of the term as well)
        else if v == "yes" && unchecked.contains src
            && (match parseSexp line.toList with | .ok (s, _) => uncompared s | _ => false) then
          "unchecked"
        else v
      | none => "unrecorded"
    if answer == "refused" then
      let why := recorded.getD src ""
      -- (a refusal names the place and, for a function a test defined, shows it)
      let key :=
        if why.startsWith "does not type" then "does not type (an array index gives an optional value, and the expression uses or assigns the element)"
        else if (why.splitOn " is not allowed, its transitive closure").length > 1 then
          -- a function of the boot scripts or of the test's own, refused for what it calls
          let fn := ((((why.splitOn " is not allowed, its transitive closure").head!).splitOn " ").getLast?).getD ""
          s!"calls {fn}, which reaches a name the option refuses"
        else
          let names := (why.splitOn " is not allowed").dropLast.map
            (fun part => ((part.splitOn " ").getLast?).getD "")
          "names " ++ ", ".intercalate names.eraseDups
      refusals := refusals.insert key (refusals.getD key 0 + 1)
    let mut verdict : Option (List String) := none
    if let .ok (.list [.atom "case", .str _, term, type, _], _) := parseSexp line.toList then
      match toTerm term, toTy type with
      | .ok a, .ok t =>
        if infer [] a == some t then
          let gaps := (safeGaps a.erase).eraseDups
          verdict := some gaps
          -- `checked_program_memory_safe` is of the terms `Term.safeNB`
          -- accepts: those are the ones counted, and `safeGaps` says why not
          if a.erase.safeNB intoPartsOf nestedPartsOf != gaps.isEmpty then
            unproved := unproved + 1
            IO.println s!"NOT AS PROVED  {src}\n              Term.safeNB answers {a.erase.safeNB intoPartsOf nestedPartsOf}, and what keeps it out is {gaps}"
      | _, _ => pure ()
    for cls in ["all", answer] do
      let (i, n, o) := counts.getD cls (0, 0, 0)
      match verdict with
      | none => counts := counts.insert cls (i, n, o + 1)
      | some gaps =>
        if gaps.isEmpty then counts := counts.insert cls (i + 1, n, o)
        else
          counts := counts.insert cls (i, n + 1, o)
          let mut k := kinds.getD cls {}
          for g in gaps do k := k.insert g (k.getD g 0 + 1)
          kinds := kinds.insert cls k
    if verbose then
      let note := if accepted.isSome && answer != "yes" then s!"   (option Safe: {answer})" else ""
      match verdict with
      | none => pure ()
      | some gaps =>
        if gaps.isEmpty then IO.println s!"safe        {src}{note}"
        else IO.println s!"not safe    {src}{note}\n              {gaps}"
  let byCount (m : Std.HashMap String Nat) :=
    m.toArray.qsort (fun a b => a.2 > b.2 || (a.2 == b.2 && a.1 < b.1))
  let report (cls : String) : IO Unit := do
    let (i, n, o) := counts.getD cls (0, 0, 0)
    IO.println s!"  {i} are in the safe subset with the registry, as checked_program_memory_safe has it"
    IO.println s!"  {n} are not{if n == 0 then "" else ", for having (an expression can have several):"}"
    for (why, c) in byCount (kinds.getD cls {}) do
      IO.println s!"    {c}  {why}"
    IO.println s!"  {o} are outside the model, or use names their test binds"
  let total (cls : String) : Nat := let (i, n, o) := counts.getD cls (0, 0, 0); i + n + o
  IO.println s!"{lines.size} expressions"
  report "all"
  if accepted.isSome then
    IO.println s!"{total "yes"} of them are accepted under option Safe at the type they were compiled at"
    report "yes"
    IO.println s!"{total "retyped"} are accepted under option Safe as another expression than the one compiled (an array index gives an optional value, and an element is assigned with its index compared whatever the compiler was told)"
    report "retyped"
    IO.println s!"{total "unchecked"} would be accepted under option Safe, and have an index that is not compared, as the test told its compiler (checkArrayBounds(false)): checked_program_memory_safe is not of those"
    report "unchecked"
    IO.println s!"{total "refused"} are refused under option Safe"
    report "refused"
    IO.println "  the refusals:"
    for (why, c) in byCount refusals do
      IO.println s!"    {c}  {why}"
    if total "unrecorded" != 0 then
      IO.println s!"{total "unrecorded"} have no record of what option Safe makes of them"
  -- what the option makes of the names the model's terms outside the safe
  -- subset are written from, as the exporter asked the compiler
  if accepted.isSome then
    let mut denied : Std.HashMap String String := {}
    for line in accepted.getD #[] do
      match parseSexp line.toList with
      | .ok (.list [.atom "deny", .str name, .atom v], _) => denied := denied.insert name v
      | .ok (.list [.atom "deny", .str name, .str other], _) => denied := denied.insert name s!"\"{other}\""
      | _ => pure ()
    let mut wrong := 0
    for (name, want, terms) in deniedNames do
      let got := denied.getD name "not recorded"
      if got != want then
        wrong := wrong + 1
        IO.println s!"NOT DENIED  option Safe makes of {name}: {got} (for the model's {terms}: {want})"
    if wrong != 0 then return 1
    IO.println s!"option Safe refuses each name the model's unwritten memory, set lengths and unchecked indexes of fixed-length arrays are written from ({", ".intercalate ((deniedNames.filter (·.2.1 == "refused")).map (·.1))}), has elementM in place of element, and leaves salength and length"
  -- which is typed and run here as a test's expression is
  let mut agreeV := 0
  let mut agreeT := 0
  let mut agreeO := 0
  let mut out := 0
  let mut differ := 0
  let mut inSubset := 0
  let mut notIn := 0
  let mut seen := 0
  let mut indexed := 0
  let mut pinnedSeen := false
  let mut pinnedHeld := true
  let mut gapKinds : Std.HashMap String Nat := {}
  for line in accepted.getD #[] do
    match parseSexp line.toList with
    | .ok (.list [.atom "safecase", .str src, term, type, value], _) =>
      seen := seen + 1
      match checkOptional term type value with
      | .agree => agreeV := agreeV + 1
      | .agreeType | .agreeOpen => agreeT := agreeT + 1
      | .outside why =>
        out := out + 1
        if verbose then IO.println s!"outside     {src}   (as option Safe translates it)\n              {why}"
      | .differ why =>
        differ := differ + 1
        IO.println s!"DIFFER      {src}   (as option Safe translates it)\n              {why}"
      match toTerm term, toTy type with
      | .ok a, .ok t =>
        if infer [] a == some t then
          if callsFn elementMFn a.erase then indexed := indexed + 1
          -- (the example `HobbesCore/SafeExamples.lean` has the theorems of)
          if src == "([1, 2, 3])[arrayIndexFrom(3)]" then
            pinnedSeen := true
            if !sameTerm a.erase safeIndexEx then pinnedHeld := false
          let gaps := (safeGaps a.erase).eraseDups
          if a.erase.safeNB intoPartsOf nestedPartsOf != gaps.isEmpty then
            unproved := unproved + 1
            IO.println s!"NOT AS PROVED  {src}   (as option Safe translates it)\n              Term.safeNB answers {a.erase.safeNB intoPartsOf nestedPartsOf}, and what keeps it out is {gaps}"
          if gaps.isEmpty then
            inSubset := inSubset + 1
            if verbose then IO.println s!"safe        {src}   (as option Safe translates it)"
          else
            notIn := notIn + 1
            for g in gaps do gapKinds := gapKinds.insert g (gapKinds.getD g 0 + 1)
            if verbose then IO.println s!"not safe    {src}   (as option Safe translates it)\n              {gaps}"
      | _, _ => pure ()
    | .ok (.list [.atom "safeopen", .str src, .list globals, term, type], _) =>
      seen := seen + 1
      match checkOpen globals term type with
      | .agree | .agreeType | .agreeOpen => agreeO := agreeO + 1
      | .outside why =>
        out := out + 1
        if verbose then IO.println s!"outside     {src}   (as option Safe translates it)\n              {why}"
      | .differ why =>
        differ := differ + 1
        IO.println s!"DIFFER      {src}   (as option Safe translates it)\n              {why}"
    | .ok (.list [.atom "safeskip", .str src, .str why], _) =>
      seen := seen + 1
      out := out + 1
      if verbose then IO.println s!"outside     {src}   (as option Safe translates it)\n              {why}"
    | _ => pure ()
  if seen != 0 then
    IO.println s!"{seen} translations by option Safe of the expressions it accepts at another type, compiled and run:"
    IO.println s!"  {agreeV} agree on type and value"
    IO.println s!"  {agreeT} agree on type (the result is not a constant to compare)"
    IO.println s!"  {agreeO} agree on type (uses names its test binds, so nothing to run)"
    IO.println s!"  {differ} differ"
    IO.println s!"  {out} are outside the model"
    IO.println s!"  of the closed ones the model types, {inSubset} are in the safe subset with the registry, as checked_program_memory_safe has it"
    IO.println s!"  {notIn} are not{if notIn == 0 then "" else ", for having (an expression can have several):"}"
    for (why, c) in byCount gapKinds do
      IO.println s!"    {c}  {why}"
    -- (the index the option puts in is the one the model has the proof of)
    IO.println s!"  {indexed} of the closed ones the model types index an array through elementM as the model has it (elementMFn)"
    if agreeV + agreeT != 0 && indexed == 0 then
      IO.println "NOT PINNED  elementM of an array is no longer the term elementMFn"
      return 1
    if !pinnedHeld then
      IO.println "NOT PINNED  ([1, 2, 3])[arrayIndexFrom(3)] under option Safe is no longer the term safeIndexEx"
      return 1
    if pinnedSeen then
      IO.println "  ([1, 2, 3])[arrayIndexFrom(3)] is translated to the term safeIndexEx"
  if unproved != 0 then
    IO.println s!"{unproved} terms that Term.safeNB and the count above disagree on"
    return 1
  IO.println "every term counted in the safe subset is one Term.safeNB accepts (checked_program_memory_safe), and no other is"
  -- what option Safe accepts and the model has a term for is what the theorem is of
  if accepted.isSome then
    let (_, n, _) := counts.getD "yes" (0, 0, 0)
    if n + notIn != 0 then
      IO.println s!"NOT PROVED  {n} expressions that option Safe accepts as they are, and {notIn} of its translations, are closed terms the model types that checked_program_memory_safe is not of"
      return 1
    IO.println "every closed expression option Safe accepts that the model types, as it is or as the option translates it, is one checked_program_memory_safe is of"
  return (if differ == 0 then 0 else 1)

def checkLine (line : String) : Except String (String × Outcome) := do
  let (s, _) ← parseSexp line.toList
  match s with
  | .list [.atom "case", .str src, term, type, value] => pure (src, check term type value)
  | .list [.atom "open", .str src, .list globals, term, type] => pure (src, checkOpen globals term type)
  | .list [.atom "skip", .str src, .str why] => pure (src, .outside why)
  | _ => .error "expected (case ...), (open ...) or (skip ...)"

/-! ## Mutants

The check above is only worth something if it notices a wrong translation: an
exporter that wrote the wrong operator, constant or variable for a compiler
term. `--mutate` measures that. It takes each expression that agrees on type
and value, makes every term that differs from the exported one in one place,
and counts how many of them the check tells apart from the original.
-/

def bumpConst : Const → Option Const
  | .unit => none
  | .bool b => some (.bool !b)
  | .char c => some (.char (c + 1))
  | .byte b => some (.byte (b + 1))
  | .short n => some (.short (n + 1))
  | .int n => some (.int (n + 1))
  | .long n => some (.long (n + 1))
  | .int128 n => some (.int128 (n + 1))
  | .float x => some (.float (x + 1))
  | .double x => some (.double (x + 1))

/-- Another operator with the same signature. -/
def swapOp2 : Op2 → Op2
  | .arith .add p => .arith .sub p
  | .arith .sub p => .arith .add p
  | .arith .mul p => .arith .add p
  | .arith .div p => .arith .mul p
  | .arith .rem p => .arith .div p
  | .cmp .eq p => .cmp .neq p
  | .cmp .neq p => .cmp .eq p
  | .cmp .lt p => .cmp .lte p
  | .cmp .lte p => .cmp .lt p
  | .cmp .gt p => .cmp .gte p
  | .cmp .gte p => .cmp .gt p
  | .bit .and p => .bit .or p
  | .bit .or p => .bit .and p
  | .bit .xor p => .bit .or p
  | .bit .shl p => .bit .lshr p
  | .bit .lshr p => .bit .ashr p
  | .bit .ashr p => .bit .lshr p

/-- Operators that give the same result with their arguments in the other order. -/
def commutes : Op2 → Bool
  | .arith .add _ | .arith .mul _ => true
  | .cmp .eq _ | .cmp .neq _ => true
  | .bit .and _ | .bit .or _ | .bit .xor _ => true
  | _ => false

/--
Whether a term is what the exporter writes for `packLong`: eight characters,
each widened, shifted and combined with `or`. That expansion is the exporter's
own and not a translation of a compiler term, and the strings the tests match
are short, so most changes to it change nothing. It is left as it is.
-/
def isPackLong : ATerm → Bool
  | .op2 (.bit .or .long) (.op2 (.bit .shl .long) (.op1 (.conv .c2l) _) (.lit _)) _ => true
  | _ => false

/--
Every term that differs from the given one in one place, with the kind of
change. Changes that cannot matter are left out: the arguments of an operator
that commutes, and the inside of a `packLong`.
-/
partial def mutants : ATerm → List (String × ATerm)
  | .var x =>
    ("another variable", .var (x + 1)) :: (if x > 0 then [("another variable", .var (x - 1))] else [])
  | .lit c => (bumpConst c).toList.map fun c' => ("another constant", .lit c')
  | .op1 o a => ("an operator left out", a) :: sub a (.op1 o ·)
  | .op2 o a b =>
    if isPackLong (.op2 o a b) then []
    else
      ("another operator", .op2 (swapOp2 o) a b)
        :: (if commutes o then [] else [("arguments in the other order", .op2 o b a)])
        ++ sub a (.op2 o · b) ++ sub b (.op2 o a ·)
  | .ite c t e =>
    ("branches in the other order", .ite c e t)
      :: sub c (.ite · t e) ++ sub t (.ite c · e) ++ sub e (.ite c t ·)
  | .lam A b => sub b (.lam A ·)
  | .fixfn A B b => sub b (.fixfn A B ·)
  | .app f a => sub f (.app · a) ++ sub a (.app f ·)
  | .let_ e b => sub e (.let_ · b) ++ sub b (.let_ e ·)
  | .recNil => []
  | .recCons l e r => sub e (.recCons l · r) ++ sub r (.recCons l e ·)
  | .argCons l e r => sub e (.argCons l · r) ++ sub r (.argCons l e ·)
  | .proj e l => sub e (.proj · l)
  | .rset e l v => sub e (.rset · l v) ++ sub v (.rset e l ·)
  | .inj R l e => sub e (.inj R l ·)
  | .vcase e l b r => sub e (.vcase · l b r) ++ sub b (.vcase e l · r) ++ sub r (.vcase e l b ·)
  | .absurd T e => sub e (.absurd T ·)
  | .arrNil _ => []
  | .arrCons e a => sub e (.arrCons · a) ++ sub a (.arrCons e ·)
  | .aidx k a i => sub a (.aidx k · i) ++ sub i (.aidx k a ·)
  | .alen a => sub a (.alen ·)
  | .anew A n => sub n (.anew A ·)
  | .anewz p n => sub n (.anewz p ·)
  | .acell k R a i => sub a (.acell k R · i) ++ sub i (.acell k R a ·)
  | .aset k a i v => sub a (.aset k · i v) ++ sub i (.aset k a · v) ++ sub v (.aset k a i ·)
  | .acut a n => sub a (.acut · n) ++ sub n (.acut a ·)
  | .fnew _ _ => []
  | .fnewz _ _ => []
  | .rnew _ => []
  | .flen a => sub a (.flen ·)
  | .fidx k a i => sub a (.fidx k · i) ++ sub i (.fidx k a ·)
  | .fset k a i v => sub a (.fset k · i v) ++ sub i (.fset k a · v) ++ sub v (.fset k a i ·)
  | .fcopy k a s n => sub a (.fcopy k · s n) ++ sub s (.fcopy k a · n) ++ sub n (.fcopy k a s ·)
  | .roll T e => sub e (.roll T ·)
  | .unroll e => sub e (.unroll ·)
  | .vlift R e => sub e (.vlift R ·)
  | .rtail e => sub e (.rtail ·)
  | .pack T e => sub e (.pack T ·)
  | .unpack e b => sub e (.unpack · b) ++ sub b (.unpack e ·)
where
  sub (a : ATerm) (wrap : ATerm → ATerm) : List (String × ATerm) :=
    (mutants a).map fun (kind, a') => (kind, wrap a')

inductive Caught where
  /-- The model gives the changed term no type, or another type. -/
  | byType
  /-- The model evaluates the changed term to another value, or to none. -/
  | byValue
  /-- The changed term has the original's type and value. -/
  | notCaught

/-- Fewer steps than `fuel`: a changed term may well not stop. -/
def mutantFuel : Nat := 20000

def checkMutant (a : ATerm) (t : Ty) (expected : Const) : Caught :=
  match infer [] a with
  | none => .byType
  | some t' =>
    if t' ≠ t then .byType
    else match run mutantFuel [] a.erase with
      | (_, .lit got) => if sameConst got expected then .notCaught else .byValue
      | _ => .byValue

/--
An exported term longer than this is not changed. A term has a change for
each place in it and each change is typed again, so the work goes with the
square of the length: the function a regular expression compiles to, written
out whole, would take hours.
-/
def mutantSourceLimit : Nat := 100000

structure Tally where
  byType : Nat := 0
  byValue : Nat := 0
  notCaught : Nat := 0

def Tally.total (t : Tally) : Nat := t.byType + t.byValue + t.notCaught

def Tally.add (t : Tally) : Caught → Tally
  | .byType => { t with byType := t.byType + 1 }
  | .byValue => { t with byValue := t.byValue + 1 }
  | .notCaught => { t with notCaught := t.notCaught + 1 }

def percent (n total : Nat) : Nat := if total == 0 then 100 else n * 100 / total

/-- The `--mutate` mode: how many one-place changes to the exported terms the check notices. -/
def mutate (path : String) (lines : Array String) (verbose : Bool) (minCaught : Nat) : IO UInt32 := do
  let mut kinds : Std.HashMap String Tally := {}
  let mut all : Tally := {}
  let mut sources := 0
  let mut tooLong := 0
  let mut longArrays := 0
  for line in lines do
    if line.length > mutantSourceLimit then
      tooLong := tooLong + 1
      continue
    let .ok (s, _) := parseSexp line.toList
      | IO.eprintln s!"cannot read a line of {path}\n  {line}"
        return 2
    let .list [.atom "case", .str src, term, type, value] := s | continue
    let (.ok a, .ok t, .ok (some expected)) := (toTerm term, toTy type, toConst value) | continue
    let .agree := check term type value | continue
    -- (each changed term is run again, and a step with a long array costs its length)
    if arrayOver 1024 term then
      longArrays := longArrays + 1
      continue
    sources := sources + 1
    for (kind, a') in mutants a do
      let caught := checkMutant a' t expected
      kinds := kinds.insert kind ((kinds.getD kind {}).add caught)
      all := all.add caught
      if verbose then
        if let .notCaught := caught then IO.println s!"not caught  {src}\n              {kind}"
  IO.println s!"{all.total} changed terms, from {sources} expressions that agree on type and value"
  if tooLong > 0 then
    IO.println s!"  ({tooLong} exported lines are longer than {mutantSourceLimit} characters and were not changed)"
  if longArrays > 0 then
    IO.println s!"  ({longArrays} more that agree have a fixed-length array of more than 1024 elements and were not changed)"
  IO.println s!"  {all.byType} caught by the type"
  IO.println s!"  {all.byValue} caught by the value"
  IO.println s!"  {all.notCaught} not caught"
  IO.println s!"by the kind of change (caught of all):"
  for (kind, t) in kinds.toArray.qsort (fun a b => a.1 < b.1) do
    IO.println s!"  {t.byType + t.byValue} of {t.total}  {kind}"
  let caught := percent (all.byType + all.byValue) all.total
  if caught < minCaught then
    IO.println s!"expected the check to catch at least {minCaught}% of the changed terms, it caught {caught}%"
    return 1
  return 0

/-! ## Generated terms

The test expressions are what people thought to write. `--generate` makes
terms nobody wrote: closed, well typed by construction, and evaluated here
first so that only ones the model runs to a value are kept (a compiled
division by zero is not something to run, and a read past the end of an
array stops with an error and gives no value to compare).
Each is written with the type and value the model gives it, for
`difftest/export.C` to read as an expression, compile and run.
-/

abbrev Gen := StateM UInt64

instance : Inhabited Prim := ⟨.unit⟩
instance : Inhabited Ty := ⟨.prim .unit⟩
instance : Inhabited Op1 := ⟨.not⟩
instance : Inhabited Op2 := ⟨.arith .add .int⟩

def nextNat : Gen Nat := do
  let s := (← get) * 6364136223846793005 + 1442695040888963407
  set s
  return (s >>> 33).toNat

/-- A number below `n`, which is not 0. -/
def below (n : Nat) : Gen Nat := return (← nextNat) % n

def oneOf [Inhabited α] (xs : List α) : Gen α := return xs[(← below xs.length)]!

def primName : Prim → String
  | .unit => "unit" | .bool => "bool" | .char => "char" | .byte => "byte" | .short => "short"
  | .int => "int" | .long => "long" | .int128 => "int128" | .float => "float"
  | .double => "double"

partial def showRow : Ty → String
  | .rowCons l t r => s!" (\"{l}\" {showTy t}){showRow r}"
  | _ => ""
where
  showTy : Ty → String
    | .prim p => primName p
    | .var n => s!"(tv {n})"
    | .fn a b => s!"(fn {showTy a} {showTy b})"
    | .arr t => s!"(arr {showTy t})"
    | .farr t n => s!"(farr {showTy t} {n})"
    | .ptr n => s!"(ptr \"{n}\")"
    | .record r => s!"(rec{showRow r})"
    | .variant r => s!"(variant{showRow r})"
    | .mu t => s!"(mu {showTy t})"
    | .ex t => s!"(ex {showTy t})"
    | .rowNil | .rowCons .. => "(row)"

def showTy : Ty → String := showRow.showTy

def showConstS : Const → String
  | .unit => "(unit)"
  | .bool b => s!"(bool {b})"
  | .char c => s!"(char {c.toNat})"
  | .byte b => s!"(byte {b.toNat})"
  | .short n => s!"(short {n.toInt})"
  | .int n => s!"(int {n.toInt})"
  | .long n => s!"(long {n.toInt})"
  | .int128 n => s!"(int128 {n.toInt})"
  | .float x => s!"(float {x.toBits.toNat})"
  | .double x => s!"(double {x.toBits.toNat})"

def primPrefix (p : Prim) : String :=
  ((opPrims.find? fun (_, q) => q = p).map (·.1)).getD "?"

def op1Name : Op1 → String
  | .not => "not"
  | .neg p => primPrefix p ++ "neg"
  | .conv .b2i => "b2i" | .conv .b2l => "b2l" | .conv .i2d => "i2d" | .conv .i2f => "i2f"
  | .conv .i2l => "i2l" | .conv .l2d => "l2d" | .conv .l2f => "l2f" | .conv .s2i => "s2i"
  | .conv .l2i16 => "l2i16" | .conv .ti162l => "ti162l"
  | .conv .f2d => "f2d" | .conv .tl2i => "tl2i" | .conv .ti2s => "ti2s" | .conv .ti2b => "ti2b"
  | .conv .tl2b => "tl2b" | .conv .c2l => "c2l"

def op2Name : Op2 → String
  | .arith o p => primPrefix p ++ (match o with
    | .add => "add" | .sub => "sub" | .mul => "mul" | .div => "div" | .rem => "rem")
  | .cmp o p => primPrefix p ++ (match o with
    | .eq => "eq" | .neq => "neq" | .lt => "lt" | .lte => "lte" | .gt => "gt" | .gte => "gte")
  | .bit o p => primPrefix p ++ (match o with
    | .and => "and" | .or => "or" | .xor => "xor" | .shl => "shl" | .lshr => "lshr" | .ashr => "ashr")

/-- A term as `toTerm` reads it. -/
partial def showTerm : ATerm → String
  | .var x => s!"(v {x})"
  | .lit c => showConstS c
  | .op1 o a => s!"(op1 \"{op1Name o}\" {showTerm a})"
  | .op2 o a b => s!"(op2 \"{op2Name o}\" {showTerm a} {showTerm b})"
  | .ite c t e => s!"(if {showTerm c} {showTerm t} {showTerm e})"
  | .lam A b => s!"(lam {showTy A} {showTerm b})"
  | .fixfn A B b => s!"(fix {showTy A} {showTy B} {showTerm b})"
  | .app f a => s!"(app {showTerm f} {showTerm a})"
  | .let_ e b => s!"(let {showTerm e} {showTerm b})"
  | .recNil => "(rnil)"
  | .recCons l e r => s!"(rcons \"{l}\" {showTerm e} {showTerm r})"
  | .argCons l e r => s!"(arg \"{l}\" {showTerm e} {showTerm r})"
  | .proj e l => s!"(proj {showTerm e} \"{l}\")"
  | .rset e l v => s!"(rset {showTerm e} \"{l}\" {showTerm v})"
  | .inj R l e => s!"(inj {showTy (.variant R)} \"{l}\" {showTerm e})"
  | .vcase e l b r => s!"(vcase {showTerm e} \"{l}\" {showTerm b} {showTerm r})"
  | .absurd T e => s!"(absurd {showTy T} {showTerm e})"
  | .arrNil A => s!"(anil {showTy A})"
  | .arrCons e a => s!"(acons {showTerm e} {showTerm a})"
  | .aidx k a i => s!"({if k = .checked then "aidx" else "aidxU"} {showTerm a} {showTerm i})"
  | .alen a => s!"(alen {showTerm a})"
  | .anew A n => s!"(anew {showTy A} {showTerm n})"
  | .anewz p n => s!"(anewz {primName p} {showTerm n})"
  | .acell k R a i =>
    s!"({if k = .checked then "acell" else "acellU"} {showTy (.record R)} {showTerm a} {showTerm i})"
  | .aset k a i v =>
    s!"({if k = .checked then "aset" else "asetU"} {showTerm a} {showTerm i} {showTerm v})"
  | .acut a n => s!"(acut {showTerm a} {showTerm n})"
  | .fnew A n => s!"(fnew {showTy A} {n})"
  | .fnewz p n => s!"(rzero (farr {primName p} {n}))"
  | .rnew R => s!"(rnew {showTy (.record R)})"
  | .flen a => s!"(flen {showTerm a})"
  | .fidx k a i => s!"({if k = .checked then "fidx" else "fidxU"} {showTerm a} {showTerm i})"
  | .fset k a i v =>
    s!"({if k = .checked then "fset" else "fsetU"} {showTerm a} {showTerm i} {showTerm v})"
  | .fcopy k a s n =>
    s!"({if k = .checked then "fcopy" else "fcopyU"} {showTerm a} {showTerm s} {showTerm n})"
  | .roll T e => s!"(roll {showTy (.mu T)} {showTerm e})"
  | .unroll e => s!"(unroll {showTerm e})"
  | .vlift R e => s!"(vlift {showTy (.variant R)} {showTerm e})"
  | .rtail e => s!"(rtail {showTerm e})"
  | .pack T e => s!"(pack {showTy (.ex T)} {showTerm e})"
  | .unpack e b => s!"(unpack {showTerm e} {showTerm b})"

def rowOf (fields : List (String × Ty)) : Ty :=
  fields.foldr (fun (l, t) r => .rowCons l t r) .rowNil

def rowFields : Ty → List (String × Ty)
  | .rowCons l t r => (l, t) :: rowFields r
  | _ => []

/-- The members of a tuple, or of a function's arguments. -/
def tupleRow (ts : List Ty) : Ty :=
  rowOf (ts.zipIdx.map fun (t, i) => (s!".f{i}", t))

def genPrim : Gen Prim :=
  oneOf [.int, .int, .int, .long, .long, .bool, .bool, .short, .byte, .char, .double, .int128]

/-- A type of values to bind or pass: `d` bounds how deep it nests. -/
partial def genTy (d : Nat) : Gen Ty := do
  if d == 0 then return .prim (← genPrim)
  match ← below 10 with
  | 0 | 1 =>
    let n := 1 + (← below 3)
    let ts ← (List.range n).mapM fun _ => genTy (d - 1)
    if (← below 2) == 0 then return .record (tupleRow ts)
    else return .record (rowOf ((["x", "y", "z"].take n).zip ts))
  | 2 => return .arr (← genTy (d - 1))
  | 3 =>
    let n := 2 + (← below 2)
    let ts ← (List.range n).mapM fun _ => genTy (d - 1)
    return .variant (rowOf ((["Red", "Green", "Blue"].take n).zip ts))
  | 4 =>
    let n := 1 + (← below 2)
    let ts ← (List.range n).mapM fun _ => genTy 0
    return .fn (.record (tupleRow ts)) (← genTy (d - 1))
  | 5 => return .farr (← genTy (d - 1)) (1 + (← below 3))
  | _ => return .prim (← genPrim)

def allOp2 : List Op2 :=
  let prims := opPrims.map (·.2)
  prims.flatMap fun p =>
    ([.add, .sub, .mul, .div, .rem].map fun o => Op2.arith o p)
      ++ ([.eq, .neq, .lt, .lte, .gt, .gte].map fun o => Op2.cmp o p)
      ++ ([.and, .or, .xor, .shl, .lshr, .ashr].map fun o => Op2.bit o p)

def allOp1 : List Op1 :=
  .not :: (opPrims.map fun (_, p) => Op1.neg p)
    ++ ([.b2i, .b2l, .i2d, .i2l, .l2d, .l2i16, .s2i, .tl2i, .ti162l, .ti2s, .ti2b, .tl2b].map
      Op1.conv)

/-- The operators that give a `r`, each with the type of its arguments. Nothing with `float`. -/
def op2sFor (r : Prim) : List (Op2 × Prim) :=
  allOp2.filterMap fun o =>
    match o.sig with
    | some (p, r') => if r' = r ∧ p ≠ .float then some (o, p) else none
    | none => none

def op1sFor (r : Prim) : List (Op1 × Prim) :=
  allOp1.filterMap fun o =>
    match o.sig with
    | some (p, r') => if r' = r ∧ p ≠ .float then some (o, p) else none
    | none => none

/-- A constant: often one at the edge of its type, where the operators are interesting. -/
def genConst (p : Prim) : Gen Const := do
  let k ← below 12
  let small : Int := Int.ofNat (← below 9) - 2
  match p with
  | .unit => return .unit
  | .bool => return .bool (k % 2 == 0)
  | .char =>
    let any ← below 256
    return .char (UInt8.ofNat (if k < 9 then 97 + k else any))
  | .byte =>
    let any ← below 256
    return .byte (UInt8.ofNat (if k == 0 then 255 else if k == 1 then 128 else any))
  | .short => return .short (if k == 0 then Int16.minValue else if k == 1 then Int16.maxValue else Int16.ofInt small)
  | .int => return .int (if k == 0 then Int32.minValue else if k == 1 then Int32.maxValue else Int32.ofInt small)
  | .long => return .long (if k == 0 then Int64.minValue else if k == 1 then Int64.maxValue else Int64.ofInt small)
  | .int128 =>
    -- the ends of the type, the ends of a long (where the top half starts to matter), or small
    let n : Int := if k == 0 then -(2 ^ 127) else if k == 1 then 2 ^ 127 - 1
      else if k == 2 then 2 ^ 63 else if k == 3 then -(2 ^ 63) - 1 else small
    return .int128 (BitVec.ofInt 128 n)
  | .float => return .float 0
  | .double => return .double (Float.ofInt small / (if k % 2 == 0 then 1 else 2))

/-- What in the context has type `T`: a variable, or a member of one that is a record. -/
def fromContext (Γ : List Ty) (T : Ty) : List ATerm :=
  Γ.zipIdx.flatMap fun (S, i) =>
    (if S = T then [ATerm.var i] else [])
      ++ (match S with
        | .record R => (rowFields R).filterMap fun (l, t) => if t = T then some (.proj (.var i) l) else none
        | _ => [])

/--
The context inside a function, which hides everything outside it. A function
that used a variable from outside would be a closure once compiled, a package
of code and environment where the model's term has a plain function, and the
generator does not make those yet.
-/
def outside (Γ : List Ty) : List Ty := Γ.map fun _ => .rowNil

mutual

/--
A term of type `T`. The context may hold `rowNil` where the real one holds
something the term must not use, which no type asked for ever equals.
-/
partial def genTerm (d : Nat) (Γ : List Ty) (T : Ty) : Gen ATerm := do
  let here := fromContext Γ T
  if d == 0 then
    if !here.isEmpty && (← below 3) != 0 then return ← oneOf here
    return ← genValue 0 Γ T
  match ← below 14 with
  | 0 | 1 | 2 => if here.isEmpty then genValue d Γ T else oneOf here
  | 3 => return .ite (← genTerm (d - 1) Γ (.prim .bool)) (← genTerm (d - 1) Γ T) (← genTerm (d - 1) Γ T)
  | 4 | 5 =>
    let S ← genTy 2
    return .let_ (← genTerm (d - 1) Γ S) (← genTerm (d - 1) (S :: Γ) T)
  | 6 =>
    -- a call
    let n := 1 + (← below 2)
    let ts ← (List.range n).mapM fun _ => genTy 1
    let A := Ty.record (tupleRow ts)
    let f ← genTerm (d - 1) Γ (.fn A T)
    let es ← (rowFields (tupleRow ts)).mapM fun (l, t) => return (l, ← genTerm (d - 1) Γ t)
    return .app f (es.foldr (fun (l, e) r => .argCons l e r) .recNil)
  | 7 =>
    -- a member of a record
    let n := 1 + (← below 3)
    let at_ ← below n
    let ts ← (List.range n).mapM fun i => if i == at_ then pure T else genTy 1
    let named := (← below 2) == 0
    let R := if named then rowOf ((["x", "y", "z"].take n).zip ts) else tupleRow ts
    let l := if named then ["x", "y", "z"][at_]! else s!".f{at_}"
    return .proj (← genTerm (d - 1) Γ (.record R)) l
  | 8 =>
    -- an element of an array, mostly one that is there
    let n := 1 + (← below 3)
    let es ← (List.range n).mapM fun _ => genTerm (d - 1) Γ T
    let a := es.foldr ATerm.arrCons (.arrNil T)
    if (← below 3) == 0 then
      -- or of a fixed-length array
      return .fidx .checked (← genValue d Γ (.farr T n)) (.lit (.long (Int64.ofNat (← below n))))
    if (← below 4) == 0 then return .aidx .checked a (← genTerm (d - 1) Γ (.prim .long))
    else return .aidx .checked a (.lit (.long (Int64.ofNat (← below n))))
  | 9 =>
    -- a case over a variant
    let n := 2 + (← below 2)
    let ts ← (List.range n).mapM fun _ => genTy 1
    let R := rowOf ((["Red", "Green", "Blue"].take n).zip ts)
    let e ← genTerm (d - 1) Γ (.variant R)
    return ← genCase (d - 1) Γ T e (rowFields R)
  | 10 =>
    -- a recursive function that counts down, called
    let extra ← genTy 0
    let A := Ty.record (tupleRow [.prim .long, extra])
    let count := ATerm.proj (.var 0) ".f0"
    -- (the function itself is hidden from what is generated inside it)
    let inside := A :: .rowNil :: outside Γ
    let base ← genTerm (d - 1) inside T
    let again := ATerm.app (.var 1)
      (.argCons ".f0" (.op2 (.arith .sub .long) count (.lit (.long 1)))
        (.argCons ".f1" (.proj (.var 0) ".f1") .recNil))
    let step ← genTerm (d - 1) (T :: inside) T
    let body := ATerm.ite (.op2 (.cmp .lte .long) count (.lit (.long 0))) base (.let_ again step)
    let start := ATerm.argCons ".f0" (.lit (.long (Int64.ofNat (← below 6))))
      (.argCons ".f1" (← genTerm (d - 1) Γ extra) .recNil)
    return .app (.fixfn A T body) start
  | _ => genValue d Γ T

/-- A chain of tests on a variant, one for each constructor left. -/
partial def genCase (d : Nat) (Γ : List Ty) (T : Ty) (e : ATerm) : List (String × Ty) → Gen ATerm
  | [] => return .absurd T e
  | (l, A) :: rest => do
    let b ← genTerm d (A :: Γ) T
    -- (nor may a branch use what is left of the value it tests)
    return .vcase e l b (← genCase d (.rowNil :: Γ) T (.var 0) rest)

/-- A term of type `T` that makes a value of it, rather than taking one apart. -/
partial def genValue (d : Nat) (Γ : List Ty) (T : Ty) : Gen ATerm := do
  match T with
  | .prim p =>
    let ops2 := op2sFor p
    let ops1 := op1sFor p
    let k ← below 10
    if d == 0 || k < 2 || p = .unit then return .lit (← genConst p)
    if k < 7 && !ops2.isEmpty then
      let (o, q) ← oneOf ops2
      return .op2 o (← genTerm (d - 1) Γ (.prim q)) (← genTerm (d - 1) Γ (.prim q))
    if k < 9 && !ops1.isEmpty then
      let (o, q) ← oneOf ops1
      return .op1 o (← genTerm (d - 1) Γ (.prim q))
    if p = .long then
      if (← below 3) == 0 then return .flen (← genTerm (d - 1) Γ (.farr (← genTy 0) (1 + (← below 3))))
      return .alen (← genTerm (d - 1) Γ (.arr (← genTy 0)))
    return .lit (← genConst p)
  | .record R =>
    let fs := rowFields R
    if !fs.isEmpty && (← below 4) == 0 then
      -- a new one, with each member written: the writes are bound to names nothing uses
      let es ← fs.zipIdx.mapM fun ((l, t), i) =>
        return (l, ← genTerm (d - 1) (List.replicate i (Ty.prim .unit) ++ .record R :: Γ) t)
      let writes := es.zipIdx.foldr
        (fun ((l, e), i) (rest : ATerm) => .let_ (.rset (.var i) l e) rest)
        (.var fs.length)
      return .let_ (.rnew R) writes
    let es ← fs.mapM fun (l, t) => return (l, ← genTerm (d - 1) Γ t)
    return es.foldr (fun (l, e) r => .recCons l e r) .recNil
  | .arr A =>
    let es ← (List.range (← below 4)).mapM fun _ => genTerm (d - 1) Γ A
    return es.foldr ATerm.arrCons (.arrNil A)
  | .farr A n =>
    -- a new one, with each element written: the writes are bound to names nothing uses
    let es ← (List.range n).mapM fun i =>
      genTerm (d - 1) (List.replicate i (Ty.prim .unit) ++ .farr A n :: Γ) A
    let writes := es.zipIdx.foldr
      (fun (e, i) (rest : ATerm) =>
        .let_ (.fset .checked (.var i) (.lit (.long (Int64.ofNat i))) e) rest)
      (.var n)
    return .let_ (.fnew A n) writes
  | .fn A B => return .lam A (← genTerm (d - 1) (A :: outside Γ) B)
  | .variant R =>
    let (l, A) ← oneOf (rowFields R)
    return .inj R l (← genTerm (d - 1) Γ A)
  | _ => return .lit .unit

end

/-- The `--generate` mode: `count` terms from `seed`, each with its type and value. -/
def generate (count seed : Nat) : IO UInt32 := do
  let mut state : UInt64 := UInt64.ofNat seed
  let mut made := 0
  let mut tried := 0
  let mut stopped := 0
  while made < count do
    tried := tried + 1
    let ((p, a), state') := (do
      let p ← oneOf [Prim.int, .int, .long, .long, .bool, .short, .byte, .char, .double, .int128]
      return (p, ← genTerm (3 + (← below 4)) [] (.prim p))).run state
    state := state'
    if infer [] a ≠ some (.prim p) then
      IO.eprintln s!"the generator made a term the model's rules do not give the type {primName p}:\n  {showTerm a}"
      return 1
    match run mutantFuel [] a.erase with
    | (_, .lit c) =>
      IO.println s!"(gen \"{seed}.{tried}\" {showTerm a} {primName p} {showConstS c})"
      made := made + 1
    | _ => stopped := stopped + 1
  IO.eprintln s!"{made} terms from seed {seed}; {stopped} more were made and not kept, which stop without a value"
  return 0

/-! ## How instances are chosen

`difftest --resolutions FILE` reads what lean/difftest/resolutions.C writes:
the classes and instances the compiler had, and which instance it chose for
each constraint it was asked about. `resolve?` (HobbesCore/Classes.lean)
makes the choice again from the same table, and the two have to agree.

Only the choice is compared, so the members of an instance are not read.
Each class is given one member, and each instance defines it as a number that
says which instance it is, applied to the members of the constraints it
needs: what a constraint resolves to then spells out every instance that was
used on the way, and the number at its head is the instance chosen.
-/

/-- A constructor applied to types, kept as a row. -/
def conTy (name : String) (args : List Ty) : Ty :=
  .rowCons name (args.foldr (fun a r => .rowCons "" a r) .rowNil) .rowNil

def unitTy : Ty := conTy "prim unit" []

/-!
Taking a record type apart does not give a shorter record type. What is left
of `{a:int, b:long}` after `a` is `{.pa:int, b:long}`: the same members, the
first of them hidden (named with `.p` in front), so that it is laid out as
before. What is left when no member is in sight is unit. A variant type is
taken apart the same way, down to void, and a tuple's remaining members are
named for their positions again (`tailMembers` in `lang/type.C`).

So a record type is kept here as its first member in sight, with the hidden
members before it, in front of what is left after it.
-/

/-- The hidden members of a record or variant type, in order. -/
/-
The members hidden so far are kept newest first, as a chain that each record
type left after a member shares with the one before it: written out afresh
each time, a record type of `n` members would be `n * n` in size.
-/
def hiddenPush (chain : Ty) (h : String × Ty) : Ty :=
  .rowCons "" (conTy ("string " ++ h.1) [h.2]) chain

def hiddenTy (chain : Ty) : Ty := .rowCons "hidden" chain .rowNil

/-
A member's type is kept twice: as the compiler gives it when the type is taken
apart (`head`), and as it is in the type (`raw`). The two differ for an opaque
type that the record holds in place, which is given as the pointer to it
(`normIfOpaquePtr` in `Record::headMember`).
-/
def recordCons (hidden label head tail raw : Ty) : Ty :=
  conTy "record cons" [hidden, label, head, tail, raw]
def tupleCons (hidden head tail raw : Ty) : Ty := conTy "tuple cons" [hidden, head, tail, raw]
def variantCons (hidden name head tail raw : Ty) : Ty :=
  conTy "variant cons" [hidden, name, head, tail, raw]

/-- An opaque type as a member taken out of a record or variant is given: behind a pointer. -/
def normOpaque (t : Ty) : Ty :=
  match t with
  | .rowCons name .rowNil .rowNil =>
    if name.startsWith "opaque " then
      match (name.splitOn " ").reverse with
      | _ :: _ :: rest => conTy (" ".intercalate (rest.reverse ++ ["0", "p"])) []
      | _ => t
    else t
  | _ => t

def isHidden (name : String) : Bool := name.startsWith ".p"

/-- A record type from its members, after the members already hidden. -/
def recordTyFrom (tuple : Bool) : Ty → List (String × Ty) → Ty
  | _, [] => unitTy
  | chain, (name, t) :: rest =>
    if isHidden name then recordTyFrom tuple (hiddenPush chain (name, t)) rest
    else if tuple then
      -- (the first member in sight of a tuple is always the one at position 0)
      tupleCons (hiddenTy chain) (normOpaque t) (recordTyFrom tuple (hiddenPush chain (".p.f0", t)) rest) t
    else
      recordCons (hiddenTy chain) (conTy ("string " ++ name) []) (normOpaque t)
        (recordTyFrom tuple (hiddenPush chain (".p" ++ name, t)) rest) t

def recordTy (tuple : Bool) (ms : List (String × Ty)) : Ty := recordTyFrom tuple .rowNil ms

def variantTyFrom : Ty → List (String × Ty) → Ty
  | _, [] => conTy "prim void" []
  | chain, (name, t) :: rest =>
    if isHidden name then variantTyFrom (hiddenPush chain (name, t)) rest
    else variantCons (hiddenTy chain) (conTy ("string " ++ name) []) (normOpaque t)
      (variantTyFrom (hiddenPush chain (".p" ++ name, t)) rest) t

def variantTy (ms : List (String × Ty)) : Ty := variantTyFrom .rowNil ms

/--
A type as resolutions.C writes it: a tree of constructors, with record,
tuple and variant types kept as above. A variant's constructors are kept
without their numbers: the compiler compares what is left of a variant type
with them counted again from the start.
-/
partial def treeTy : Sexp → Except String Ty
  | .list [.atom "v", .atom n] => return .var (← toNat n)
  | .list (.atom "c" :: .str "record" :: fields) => do
    let fields ← fields.mapM fun
      | .list [.atom "c", .str name, t] => do
        if !name.startsWith "field " then throw "a record member that is not a field"
        return (name.drop 6, ← treeTy t)
      | _ => throw "a record member that is not a field"
    -- (a tuple is a record whose members are named for their positions: `dec` in consrecord.C)
    let visible := fields.filter fun f => !isHidden f.1
    return recordTy (visible.getLast?.any (·.1.startsWith ".f")) fields
  | .list (.atom "c" :: .str "variant" :: ctors) => do
    let ctors ← ctors.mapM fun
      | .list [.atom "c", .str name, t] => do
        match name.splitOn " " with
        | ["constructor", n, _] => return (n, ← treeTy t)
        | _ => throw "a variant member that is not a constructor"
      | _ => throw "a variant member that is not a constructor"
    return variantTy ctors
  | .list (.atom "c" :: .str name :: args) => do
    let as ← args.mapM treeTy
    return conTy name as
  | _ => .error "a type that is neither (c ...) nor (v ...)"

/-!
An instance can need a type that the compiler works out from another. Each
kind is a function here, on types as they are kept above.
-/

/-- The name and arguments of a type kept as a constructor tree. -/
def conParts? : Ty → Option (String × List Ty)
  | .rowCons name args .rowNil => some (name, argList args)
  | _ => none
where
  argList : Ty → List Ty
    | .rowCons _ a r => a :: argList r
    | _ => []

/--
Put `args` for the variables that the binders around a type bind: the `j`th
of them for the variable bound `d + j` binders out, where `d` binders have
been gone under. A variable bound further out than those is that many binders
nearer afterwards.
-/
partial def substBound (d : Nat) (args : List Ty) (t : Ty) : Ty :=
  match conParts? t with
  | some (name, as) =>
    if name.startsWith "bound " then
      let k := (name.drop 6).toNat!
      if k < d then t
      else if k - d < args.length then args[k - d]!
      else conTy s!"bound {k - args.length}" []
    else
      let d' :=
        if name == "recursive" || name == "exists" then d + 1
        else if name.startsWith "abstraction " then d + (name.drop 12).toNat!
        else d
      conTy name (as.map (substBound d' args))
  | none => t

/-- What names stand for: each name with a type it is a name for (a name can have several). -/
abbrev Reps := List (String × Ty)

/-- The type functions that a type stands for, through the names in between (`repType`). -/
def repFns (reps : Reps) : Nat → Ty → List Ty
  | 0, _ => []
  | n + 1, t =>
    match conParts? t with
    | some (name, []) =>
      if name.startsWith "prim " then
        (reps.filter (·.1 == name.drop 5)).flatMap fun r => repFns reps n r.2
      else []
    | some (name, [_]) => if name.startsWith "abstraction " then [t] else []
    | _ => []

/--
`Data t r`: `r` is the type that `t` stands for, one step on (`repTypeStep`).
A name stands for the type it was given, and a type function that a name
stands for, applied, for its body with the arguments in it.
-/
def dataStep (reps : Reps) (t : Ty) : Option Ty :=
  match conParts? t with
  | some (name, []) =>
    if name.startsWith "prim " then (reps.find? (·.1 == name.drop 5)).map (·.2) else none
  | some ("application", f :: args) =>
    let fns := (repFns reps 100 f).filter fun g =>
      (conParts? g).any (·.1 == s!"abstraction {args.length}")
    match fns.head?.bind conParts? with
    | some (_, [body]) =>
      let r := substBound 0 args.reverse body
      if r == t then none else some r
    | _ => none
  | _ => none

/-- `IsoRecur t u`: `u` is the recursive type `t` with itself put for the variable it binds. -/
def unrollStep (t : Ty) : Option Ty :=
  match conParts? t with
  | some ("recursive", [body]) => some (substBound 0 [t] body)
  | _ => none

/-!
A record type made of a head and a tail (`{lbl:h*t}=r`, `(h*t)=r`:
`RecordDeconstructor` in `lang/preds/consrecord.C`). The members of a record
type, the hidden ones among them, are read back from how it is kept here.
-/

/-- The hidden members that a type has beyond the first `seen` of them, oldest first. -/
def hiddenAfter (hidden : Ty) (seen : Nat) : List (String × Ty) :=
  match hidden with
  | .rowCons "hidden" chain .rowNil =>
    let rec entries : Ty → List Ty → List Ty
      | .rowCons _ e rest, acc => entries rest (e :: acc)
      | _, acc => acc
    -- (oldest first now, so the new ones are those after the first `seen`)
    ((entries chain []).drop seen).filterMap fun h =>
      match h with
      | .rowCons name (.rowCons _ t .rowNil) .rowNil => some (name.drop 7, t)
      | _ => none
  | _ => []

/-- The members of a record or tuple type (a tuple's in sight are all named `.f0` here). -/
partial def recordMembers (t : Ty) : Option (List (String × Ty)) :=
  (go t #[]).map (·.toList)
where
  go (t : Ty) (acc : Array (String × Ty)) : Option (Array (String × Ty)) :=
    if t == unitTy then some acc else
    match conParts? t with
    | some ("record cons", [hidden, label, _, tail, raw]) =>
      let acc := acc ++ hiddenAfter hidden acc.size
      go tail (acc.push ((conParts? label).map (·.1.drop 7) |>.getD "", raw))
    | some ("tuple cons", [hidden, _, tail, raw]) =>
      let acc := acc ++ hiddenAfter hidden acc.size
      go tail (acc.push (".f0", raw))
    | _ => none

def isTupleTy (t : Ty) : Bool := (conParts? t).any (·.1 == "tuple cons")

def headLabel (r : Ty) : Option Ty :=
  match conParts? r with
  | some ("record cons", [_, label, _, _, _]) => some label
  | some ("tuple cons", _) => some (conTy "string .f0" [])
  | _ => none

def headType (r : Ty) : Option Ty :=
  match conParts? r with
  | some ("record cons", [_, _, head, _, _]) => some head
  | some ("tuple cons", [_, head, _, _]) => some head
  | _ => none

/-- What is left of a record type after its first member, without the hidden members. -/
def tailInSight (r : Ty) : Option Ty :=
  match conParts? r with
  | some ("record cons", [_, _, _, tail, _]) =>
    (recordMembers tail).map fun ms => recordTy false (ms.filter fun m => !isHidden m.1)
  | some ("tuple cons", [_, _, tail, _]) =>
    (recordMembers tail).map fun ms => recordTy true (ms.filter fun m => !isHidden m.1)
  | _ => none

/--
The record type made of a member and what is left (`consMember` in
`lang/type.C`): the member goes where the last hidden member of its name is,
if what is left has one, and in front otherwise.
-/
def recordMade (tuple : Bool) (label head tail : Ty) : Option Ty := do
  let labelParts ← conParts? label
  let name := if tuple then ".f0" else labelParts.1.drop 7
  let ms ← recordMembers tail
  let slot := (ms.reverse.findIdx? (·.1 == ".p" ++ name)).map (ms.length - 1 - ·)
  let ms := match slot with
    | some k => ms.take k ++ (name, head) :: ms.drop (k + 1)
    | none => (name, head) :: ms
  return recordTy tuple ms

/--
Whether a record type is one made of a member and what is left
(`RecordDeconstructor::satisfied`): its first member in sight is that member,
and what is left of it has the same members in sight.
-/
def recordOk (tuple : Bool) (r label head tail : Ty) : Option Ty := do
  if isTupleTy r != tuple then none
  let l ← headLabel r
  let h ← headType r
  let left ← match conParts? r with
    | some ("record cons", [_, _, _, t, _]) | some ("tuple cons", [_, _, t, _]) => recordMembers t
    | _ => none
  let ms ← recordMembers tail
  -- (the same members in sight is the same type made of them)
  if (tuple || l == label) && h == head &&
      left.filter (fun m => !isHidden m.1) == ms.filter (fun m => !isHidden m.1) then some unitTy
  else none

/-- The constructors of a variant type, the hidden ones among them. -/
partial def variantMembers (t : Ty) : Option (List (String × Ty)) :=
  (go t #[]).map (·.toList)
where
  go (t : Ty) (acc : Array (String × Ty)) : Option (Array (String × Ty)) :=
    if t == conTy "prim void" [] then some acc else
    match conParts? t with
    | some ("variant cons", [hidden, name, _, tail, raw]) =>
      let acc := acc ++ hiddenAfter hidden acc.size
      go tail (acc.push ((conParts? name).map (·.1.drop 7) |>.getD "", raw))
    | _ => none

/--
The variant type made of a constructor and what is left (`consMember` in
`lang/type.C`): as for a record type. It is the type that, taken apart, gives
them back, so nothing else has to hold of it.
-/
def variantMade (name head tail : Ty) : Option Ty := do
  let nameParts ← conParts? name
  let name := nameParts.1.drop 7
  let ms ← variantMembers tail
  let slot := (ms.reverse.findIdx? (·.1 == ".p" ++ name)).map (ms.length - 1 - ·)
  let ms := match slot with
    | some k => ms.take k ++ (name, head) :: ms.drop (k + 1)
    | none => (name, head) :: ms
  return variantTy ms

/-- The first constructor in sight of a variant type, and those in sight after it. -/
def variantHead (v : Ty) : Option ((String × Ty) × List (String × Ty)) := do
  match (← variantMembers v).filter (fun m => !isHidden m.1) with
  | m :: rest => some (m, rest)
  | [] => none

def variantHeadLabel (v : Ty) : Option Ty :=
  (variantHead v).map fun p => conTy ("string " ++ p.1.1) []

def variantHeadType (v : Ty) : Option Ty := (variantHead v).map (normOpaque ·.1.2)

def variantTail (v : Ty) : Option Ty := (variantHead v).map fun p => variantTy p.2

/--
Whether a variant type is one made of a constructor and what is left
(`VariantDeconstructor::satisfied`): its first constructor in sight is that
one, and what is left of it has the same constructors in sight.
-/
def variantOk (v label head tail : Ty) : Option Ty := do
  let (m, rest) ← variantHead v
  let ms ← variantMembers tail
  if conTy ("string " ++ m.1) [] == label && normOpaque m.2 == head &&
      rest == ms.filter (fun m => !isHidden m.1) then some unitTy
  else none

/--
`VariantTrunc v e`: `e` is the variant type `v` with nothing in its
constructors (`truncEnumType` in `lang/preds/vtrunc.C`).
-/
def variantTrunc (v : Ty) : Option Ty :=
  match conParts? v with
  | some ("variant cons", _) =>
    (variantMembers v).map fun ms => variantTy (ms.map fun m => (m.1, unitTy))
  | _ => none

/--
`HasField r l t` for a record type `r`: `t` is the type of its member named
`l`, or at the place `l` if `l` is a number (`HFRecordEliminator` in
`lang/preds/hasfield/record.C`). The members in sight of a tuple are named
for their places.
-/
def recordField (r label : Ty) : Option Ty := do
  let ms ← match conParts? r with
    | some ("record cons", _) | some ("tuple cons", _) => recordMembers r
    | _ => none
  let l ← conParts? label
  let name ←
    if l.1.startsWith "string " then some (l.1.drop 7)
    else if l.1.startsWith "long " then some (".f" ++ l.1.drop 5)
    else none
  let rec named (k : Nat) : List (String × Ty) → List (String × Ty)
    | [] => []
    | (n, t) :: rest =>
      if isHidden n || !isTupleTy r then (n, t) :: named k rest
      else (s!".f{k}", t) :: named (k + 1) rest
  ((named 0 ms).find? (·.1 == name)).map (normOpaque ·.2)

/-!
`SizeOf t n`: `n` is the size in bytes of a value of type `t` as the compiler
lays it out (`sizeOf` and `alignment` in `lang/type.C`, `Record::size`,
`Variant::size`).
-/

/-- The type a name or an applied type function stands for, as far as it goes (`repType`). -/
def repNorm (reps : Reps) : Nat → Ty → Ty
  | 0, t => t
  | n + 1, t => match dataStep reps t with
    | some r => repNorm reps n r
    | none => t

/-- `n` rounded up to a multiple of `a`. -/
def alignTo (n a : Nat) : Nat := if a == 0 then n else (n + a - 1) / a * a

def primSize : String → Option Nat
  | "unit" | "void" => some 0
  | "bool" | "char" | "byte" => some 1
  | "short" => some 2
  | "int" | "float" => some 4
  | "long" | "double" => some 8
  | "int128" => some 16
  | _ => none

/-- The size of an application of a type the compiler has built in, whatever its arguments. -/
def builtinSize : String → Option Nat
  | "->" | "closure" | "[]" | "list" | "lseq" => some 8
  | "fseq" | "file" | "process" | "promise" => some 8
  | "connection" | "quote" => some 0
  | _ => none

/-- The name at the head of an application, through the applications it is applied by. -/
partial def appHead (t : Ty) : Option String :=
  match conParts? t with
  | some ("application", f :: _) => appHead f
  | some (name, []) => if name.startsWith "prim " then some (name.drop 5) else none
  | _ => none

mutual

/-- The size of a type (`sizeOfF`). -/
partial def sizeOfTy (reps : Reps) (t : Ty) : Option Nat :=
  match conParts? t with
  | some ("record cons", _) | some ("tuple cons", _) => do
    let ms ← recordMembers t
    let mut o := 0
    let mut size := 0
    let mut malign := 1
    for m in ms do
      let a ← alignOfTy reps m.2
      let sz ← sizeOfTy reps m.2
      malign := max malign a
      o := alignTo o a
      -- (the size is counted from the last member that takes any room)
      if sz > 0 then size := o + sz
      o := o + sz
    return alignTo size malign
  | some ("variant cons", _) => do
    let ms ← variantMembers t
    let mut offset := 4
    let mut payload := 0
    let mut malign := 4
    for m in ms do
      let a ← alignOfTy reps m.2
      offset := max offset (alignTo 4 a)
      payload := max payload (← sizeOfTy reps m.2)
      malign := max malign a
    return alignTo (offset + payload) malign
  | some ("fixed array", [e, len]) => do
    let n ← match conParts? len with
      | some (l, []) => if l.startsWith "long " then (l.drop 5).toNat? else none
      | _ => none
    return (← sizeOfTy reps e) * n
  | some ("array", _) | some ("function", _) | some ("exists", _) | some ("recursive", _) => some 8
  | some ("application", _) =>
    match (appHead t).bind builtinSize with
    | some n => some n
    | none =>
      let r := repNorm reps 100 t
      if r == t then none else sizeOfTy reps r
  | some (name, []) =>
    if name.startsWith "prim " then
      match dataStep reps t with
      | some r => sizeOfTy reps r
      | none => primSize (name.drop 5)
    else if name.startsWith "opaque " then
      match (name.splitOn " ").reverse with
      | "c" :: n :: _ => n.toNat?
      | "p" :: _ => some 8
      | _ => none
    -- (a type-level string, number or expression has nothing in a value)
    else if name.startsWith "string " || name.startsWith "long " || name.startsWith "other " then some 0
    else none
  | _ => none

/-- What the place of a value of a type is a multiple of (`alignment`). -/
partial def alignOfTy (reps : Reps) (t : Ty) : Option Nat :=
  let t := repNorm reps 100 t
  match conParts? t with
  | some ("record cons", _) | some ("tuple cons", _) => do
    let ms ← recordMembers t
    let mut a := 1
    for m in ms do a := max a (← alignOfTy reps m.2)
    return a
  | some ("variant cons", _) => do
    let ms ← variantMembers t
    let mut offset := 4
    for m in ms do offset := max offset (alignTo 4 (← alignOfTy reps m.2))
    return if offset == 4 then 4 else 8
  | some ("fixed array", [e, _]) => alignOfTy reps e
  | some ("array", _) | some ("function", _) | some ("recursive", _) => some 8
  | some ("application", _) => some (if appHead t == some "fileref" then 8 else 1)
  | some (name, []) =>
    if name == "prim unit" then some 1
    else if name.startsWith "prim " then primSize (name.drop 5)
    else if name.startsWith "opaque " then some 8
    else some 1
  | _ => some 1

end

def sizeOfFn (reps : Reps) (t : Ty) : Option Ty :=
  (sizeOfTy reps t).map fun n => conTy s!"long {n}" []

/--
The functions of types that an instance can ask for, by name, and the
functions, in the same order.
-/
def typeFnNames : List String :=
  ["Data", "IsoRecur", "record ok", "tuple ok", "head label", "head type", "tail",
    "record made", "tuple made", "variant made", "VariantTrunc", "HasField",
    "variant ok", "variant head label", "variant head type", "variant tail", "SizeOf"]

def typeFns (reps : Reps) : List (List Ty → Option Ty) :=
  [ fun | [t] => dataStep reps t | _ => none,
    fun | [t] => unrollStep t | _ => none,
    fun | [r, l, h, t] => recordOk false r l h t | _ => none,
    fun | [r, l, h, t] => recordOk true r l h t | _ => none,
    fun | [r] => headLabel r | _ => none,
    fun | [r] => headType r | _ => none,
    fun | [r] => tailInSight r | _ => none,
    fun | [l, h, t] => recordMade false l h t | _ => none,
    fun | [l, h, t] => recordMade true l h t | _ => none,
    fun | [l, h, t] => variantMade l h t | _ => none,
    fun | [v] => variantTrunc v | _ => none,
    fun | [r, l] => recordField r l | _ => none,
    fun | [v, l, h, t] => variantOk v l h t | _ => none,
    fun | [v] => variantHeadLabel v | _ => none,
    fun | [v] => variantHeadType v | _ => none,
    fun | [v] => variantTail v | _ => none,
    fun | [t] => sizeOfFn reps t | _ => none ]

/-- The one member of an instance here: a number that says which instance it is. -/
def instMark (code : Nat) : Term := .lit (.long (Int64.ofNat code))

/-- The number of the instance a constraint resolved to (through `knotMembers`, if it is there). -/
partial def markOf : Term → Option Int
  | .lit (.long n) => some n.toInt
  | .proj (.app (.fixfn (.recCons _ m _)) _) _ => markOf m
  | _ => none

/--
The classes and instances of a world. An instance that is outside what the
model's search covers (it needs a constraint that is not a class, or a class
that states one) is given a constraint to need whose search does not end, so
that a search which comes to use it has no answer, whatever else the instance
needs and whichever of its types are known. `without` is the world with no
such instance: a search that has no answer there either is one that does not
end by itself.
-/
structure ClassTable where
  world : World
  without : World
  index : Std.HashMap String Nat
  reps : Reps
  /--
  for each class, whether the classes its instances come to are a part of the
  world where every instance is plain (`World.plainOn`): where they are,
  `resolve?_complete` is about the class's constraints
  -/
  plain : Array (Thunk Bool)

def readNeed (index : Std.HashMap String Nat) : Sexp → Except String (Option Constraint)
  | .list (.atom "need" :: .str name :: tys) => do
    let tys ← tys.mapM treeTy
    return (index[name]?).map fun k => ⟨k, tys⟩
  | _ => return none

/--
A constraint that an instance needs, and with it the constraints that its
class states, and theirs: the compiler has those hold before it looks for an
instance of the class (`TClass::satisfied`). `none` if one of them is not a
class constraint.
-/
partial def withReqs (reqs : Array (Option (List Constraint))) (depth : Nat) (c : Constraint) :
    Option (List Constraint) :=
  if depth == 0 then none else
  match reqs[c.cls]? with
  | some (some rs) => do
    let more ← (rs.map (·.subst (params c.tys))).mapM (withReqs reqs (depth - 1))
    return c :: more.flatten
  | _ => none

/-- The classes that the instances of some classes need, and theirs. -/
partial def classesFrom (W : World) (todo : List Nat) (seen : List Nat) : List Nat :=
  match todo with
  | [] => seen
  | c :: todo =>
    if seen.contains c then classesFrom W todo seen else
    classesFrom W ((W.insts.filter (·.cls == c)).flatMap (fun i => i.needs.map (·.cls)) ++ todo)
      (c :: seen)

def readReps (reps : List Sexp) : Except String Reps :=
  reps.mapM fun
    | .list [.str name, t] => do return (name, ← treeTy t)
    | _ => throw "what a name stands for, not written as (\"name\" TYPE)"

def readWorld (reps : Reps) (classes : List Sexp) : Except String ClassTable := do
  let mut index : Std.HashMap String Nat := {}
  let mut n := 0
  for c in classes do
    match c with
    | .list (.atom "class" :: .str name :: _) =>
      index := index.insert name n
      n := n + 1
    | _ => throw "a world entry that is not a class"
  let mut reqs : Array (Option (List Constraint)) := #[]
  let mut deps : Array (List (List Nat × Nat)) := #[]
  for c in classes do
    match c with
    | .list (.atom "class" :: .str _ :: .atom _ :: .list (.atom "reqs" :: rs) ::
        .list (.atom "deps" :: ds) :: _) =>
      let rs ← rs.mapM (readNeed index)
      reqs := reqs.push (rs.mapM id)
      let ds ← ds.mapM fun
        | .list [.list ins, .atom out] => do
          let ins ← ins.mapM fun
            | .atom k => toNat k
            | _ => throw "a dependency from something that is not a place"
          return (ins, ← toNat out)
        | _ => throw "a dependency that is not ((i ...) j)"
      deps := deps.push ds
    | _ => throw "a class without its own constraints and dependencies"
  let mut insts : Array Inst := #[]
  let mut covered : Array Inst := #[]
  let mut cls := 0
  for c in classes do
    match c with
    | .list (.atom "class" :: .str _ :: .atom _ :: .list _ :: .list _ :: items) =>
      let mut declared := 0
      let mut gens := 0
      for item in items do
        match item with
        | .list (.atom "inst" :: tys) =>
          let pats ← tys.mapM treeTy
          insts := insts.push ⟨cls, 0, pats, [], [], [], [], [], [instMark (2 * declared)]⟩
          covered := covered.push ⟨cls, 0, pats, [], [], [], [], [], [instMark (2 * declared)]⟩
          declared := declared + 1
        | .list (.atom "gen" :: .atom vars :: .list tys :: needs) =>
          let mut vars ← toNat vars
          let pats ← tys.mapM treeTy
          let mut why := 0
          let mut ns : Array Constraint := #[]
          let mut apart : Array (Ty × Ty) := #[]
          -- a record type taken apart says that two types are the same. Which of the two the
          -- other's variables are found from is for the search to see, as are the variables
          -- that only a constraint the instance needs can give
          let mut same : Array (Ty × Ty) := #[]
          let mut finds : Array (Nat × List Ty × Ty) := #[]
          let mut guesses : Array (Nat × List Ty × Ty) := #[]
          for need in needs do
            if let .list [.atom "consrecord", .atom kind, .atom "made", r, l, h, t] := need then
              let r ← treeTy r
              let l ← treeTy l
              let h ← treeTy h
              let t ← treeTy t
              -- a record type made of a head and a tail: it holds of the four as `consOk`
              -- has it, and whichever of the type and the tail is not known is looked for
              -- from the other
              let tuple := kind == "tuple"
              if tuple then same := same.push (conTy "string .f0" [], l)
              finds := finds.push (typeFnNames.idxOf (if tuple then "tuple ok" else "record ok"),
                [r, l, h, t], unitTy)
              -- (what `recordOk` asks of the first member, said again as what the type's
              -- first label and first type are: the search finds the two the same way, and
              -- the check that a constraint has no resolution can see that a type has neither)
              finds := finds ++ #[(typeFnNames.idxOf "head label", [r], l),
                (typeFnNames.idxOf "head type", [r], h)]
              guesses := guesses ++ #[
                (typeFnNames.idxOf "head label", [r], l),
                (typeFnNames.idxOf "head type", [r], h),
                (typeFnNames.idxOf "tail", [r], t),
                (typeFnNames.idxOf (if tuple then "tuple made" else "record made"), [l, h, t], r)]
              continue
            if let .list [.atom "consrecord", .atom kind, .atom "apart", r, l, h, t] := need then
              let r ← treeTy r
              let l ← treeTy l
              let h ← treeTy h
              let t ← treeTy t
              -- (the hidden members in front are whatever the type has: a variable of its own)
              -- (and so is the member's type as the record has it)
              let hidden := Ty.var vars
              let raw := Ty.var (vars + 1)
              vars := vars + 2
              if kind == "tuple" then
                same := same ++ #[(r, tupleCons hidden h t raw), (conTy "string .f0" [], l)]
              else
                same := same.push (r, recordCons hidden l h t raw)
              continue
            if let .list [.atom "consvariant", .atom how, v, l, h, t] := need then
              let v ← treeTy v
              let l ← treeTy l
              let h ← treeTy h
              let t ← treeTy t
              if how == "made" then
                -- as for a record type made of a head and a tail
                finds := finds.push (typeFnNames.idxOf "variant ok", [v, l, h, t], unitTy)
                -- (as for a record type)
                finds := finds ++ #[(typeFnNames.idxOf "variant head label", [v], l),
                  (typeFnNames.idxOf "variant head type", [v], h)]
                guesses := guesses ++ #[
                  (typeFnNames.idxOf "variant head label", [v], l),
                  (typeFnNames.idxOf "variant head type", [v], h),
                  (typeFnNames.idxOf "variant tail", [v], t),
                  (typeFnNames.idxOf "variant made", [l, h, t], v)]
              else
                let hidden := Ty.var vars
                let raw := Ty.var (vars + 1)
                vars := vars + 2
                same := same.push (v, variantCons hidden l h t raw)
              continue
            if let .list [.atom "apart", a, b] := need then
              apart := apart.push (← treeTy a, ← treeTy b)
              continue
            if let .list [.atom "other", .str kind, a, b] := need then
              if ["Data", "IsoRecur", "VariantTrunc", "SizeOf"].contains kind then
                finds := finds.push (typeFnNames.idxOf kind, [← treeTy a], ← treeTy b)
                continue
            if let .list [.atom "other", .str "HasField", _, r, l, t, _] := need then
              finds := finds.push (typeFnNames.idxOf "HasField", [← treeTy r, ← treeTy l], ← treeTy t)
              continue
            match ← readNeed index need with
            | some c =>
              match withReqs reqs 50 c with
              | some cs => ns := ns ++ cs.toArray
              | none => if why == 0 then why := 1
            | none => if why == 0 then why := 2
          -- (with no variable the search would take it for a declared instance)
          if why == 0 then
            let i : Inst := ⟨cls, max vars 1, pats, ns.toList, apart.toList, same.toList, finds.toList, guesses.toList,
              [instMark (2 * gens + 1)]⟩
            insts := insts.push i
            covered := covered.push i
          else
            -- (the class numbered `n` is the one whose search does not end)
            insts := insts.push ⟨cls, vars + 1, pats, [⟨n, [.var vars]⟩], [], [], [], [], [instMark 0]⟩
          gens := gens + 1
        | _ => throw "a class entry that is neither (inst ...) nor (gen ...)"
      cls := cls + 1
    | _ => throw "a world entry that is not a class"
  -- the class whose search does not end: nothing decides its type, and its one instance
  -- needs it again at a type that is no more known. (A constraint with its types known
  -- would be taken to hold when it came round again.)
  let classes := ((List.range n).map fun k => (⟨[.prim .unit], deps[k]!⟩ : Class)) ++
    [⟨[.prim .unit], [([], 0)]⟩]
  insts := insts.push ⟨n, 1, [.var 0], [⟨n, [.var 0]⟩], [], [], [], [], [instMark 0]⟩
  let world : World := ⟨classes, insts.toList, []⟩
  let plain := (Array.range (n + 1)).map fun k =>
    Thunk.mk fun _ => world.plainOn (classesFrom world [k] [])
  return ⟨world, ⟨classes, covered.toList, []⟩, index, reps, plain⟩

def resolveFuel : Nat := 5000

/-- How many constraints deep the check that a constraint has no resolution goes. -/
def refuteFuel : Nat := 40

/--
Whether the model chooses as the compiler did, or why the model's search does
not cover the constraint (`.inl`: 1 where the search comes to an instance that
is outside it, 0 where it does not end by itself).
-/
def checkResolution (t : ClassTable) (reps : Reps) (cls : String) (tys : List Sexp)
    (answer : Sexp) :
    Except String (Nat ⊕ (Option String × Bool)) := do
  let some k := t.index[cls]? | throw s!"the class {cls} is not in its world"
  let tys ← tys.mapM treeTy
  let expected : Option Int ← match answer with
    | .list [.atom "inst", .atom i] => pure (some (2 * (← toNat i) : Nat))
    | .list [.atom "gen", .atom g] => pure (some (2 * (← toNat g) + 1 : Nat))
    | .list [.atom "none"] => pure none
    | .list [.atom "many", .atom _] => pure none
    | _ => throw "an answer that is none of (inst i), (gen k), (none), (many n)"
  let fns := typeFns (reps ++ t.reps)
  match resolve? { t.world with fns := fns } resolveFuel [⟨k, tys⟩] with
  | .stuck =>
    match resolve? { t.without with fns := fns } resolveFuel [⟨k, tys⟩] with
    | .stuck => return .inl 0
    | _ => return .inl 1
  | .no =>
    if expected.isNone then
      -- that the search found none is one thing; that there is none to find is `refute`'s
      return .inr (none, refute { t.world with fns := fns } refuteFuel [] k (tys.map some))
    return .inr (some "the model finds no instance", false)
  | .ok [d] =>
    if markOf d == expected then return .inr (none, false)
    return .inr (some (match markOf d with
      | some m => if m % 2 == 0 then s!"the model chooses declared instance {m / 2}"
                  else s!"the model chooses generator {m / 2}"
      | none => "the model's answer cannot be read"), false)
  | .ok _ => throw "a class with other than one member"

/-- What checking one line of the file came to. -/
inductive LineResult where
  | bad (why : String)
  | outside (why : Nat)
  | agree (none : Bool) (plain : Bool) (refuted : Bool)
  | differ (why : String)
  | size (differs : Option String)

/--
Check one constraint or one size. It is done apart from reading the file, so
that the lines can be checked at the same time: nearly all of the time goes
on a few constraints at types with many members.
-/
def checkResolutionLine (worlds : Std.HashMap String ClassTable) (sexp : Sexp) : LineResult :=
  match sexp with
  | .list [.atom "resolve", .atom id, .str cls, .list tys, answer, .list (.atom "reps" :: reps)] =>
    match worlds[id]? with
    | none => .bad "a constraint in a world that was not written"
    | some t =>
      match (readReps reps).bind fun reps => checkResolution t reps cls tys answer with
      | .error why => .bad why
      | .ok (.inl why) => .outside why
      | .ok (.inr (none, refuted)) =>
        let plain := match t.index[cls]? with
          | some k => (t.plain[k]?.map (·.get)).getD false
          | none => false
        match answer with
        | .list [.atom "none"] | .list [.atom "many", _] => .agree true plain refuted
        | _ => .agree false plain false
      | .ok (.inr (some why, _)) => .differ why
  | .list [.atom "size", t, .atom n, .list (.atom "reps" :: reps)] =>
    match (do pure (← treeTy t, ← readReps reps) : Except String (Ty × Reps)) with
    | .error why => .bad why
    | .ok (t, reps) =>
      let model := match sizeOfTy reps t with
        | some k => toString k
        | none => "none"
      .size (if model == n then none else some s!"the model's size is {model}")
  | _ => .bad "a line that is neither a world nor a constraint"

def resolutions (path : String) (knownPath : Option String) (verbose : Bool) (minAgree : Nat) :
    IO UInt32 := do
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  -- the classes that a test gives an instance whose members do not type: the compiler
  -- drops such an instance, and nothing here reads the members to know
  let knownClasses ← match knownPath with
    | some p => pure ((← IO.FS.lines p).toList.filterMap fun l =>
        let l := l.trim
        if l.isEmpty || l.startsWith "#" then none else some l)
    | none => pure []
  let profile := (← IO.getEnv "HOBBES_LEAN_PROFILE").isSome
  let start ← IO.monoNanosNow
  -- the worlds are read in order, and each other line is checked in a task of its own
  -- with the worlds written before it
  let mut worlds : Std.HashMap String ClassTable := {}
  let mut tasks : Array (String × String × Task (Except IO.Error (LineResult × Nat))) := #[]
  for line in lines do
    if line.startsWith "(world " then
      let read := do
        let (sexp, _) ← parseSexp line.toList
        match sexp with
        | .list (.atom "world" :: .atom id :: .list (.atom "reps" :: reps) :: classes) =>
          return (id, ← (readReps reps).bind fun reps => readWorld reps classes)
        | _ => throw "a world that is not written as one"
      match read with
      | .ok (id, t) => worlds := worlds.insert id t
      | .error why =>
        IO.eprintln s!"cannot read a world of {path}: {why}"
        return 2
    else
      let now := worlds
      let task ← IO.asTask do
        let t0 ← IO.monoNanosNow
        let r ← IO.lazyPure fun _ =>
          match parseSexp line.toList with
          | .ok (sexp, _) => checkResolutionLine now sexp
          | .error why => .bad why
        return (r, (← IO.monoNanosNow) - t0)
      let cls := match line.splitOn "\"" with
        | _ :: c :: _ => c
        | _ => ""
      tasks := tasks.push (line, cls, task)
  let mut agree := 0
  let mut agreeNone := 0
  let mut differ := 0
  let mut sizes := 0
  let mut sizesDiffer := 0
  let mut outside : Array Nat := #[0, 0]
  let mut known := 0
  let mut asked := 0
  let mut plain := 0
  let mut plainNone := 0
  let mut refuted := 0
  let mut refutedPlain := 0
  let mut prof : Std.HashMap String (Nat × Nat) := {}
  for (line, cls, task) in tasks do
    let (r, ns) ← match task.get with
      | .ok r => pure r
      | .error e => throw e
    let (pn, pc) := prof.getD cls (0, 0)
    prof := prof.insert cls (pn + ns, pc + 1)
    if profile && ns > 300000000 then
      IO.eprintln s!"SLOW {ns / 1000000} ms, length {line.length}, {cls}"
    match r with
    | .bad why =>
      IO.eprintln s!"cannot read a line of {path}: {why}\n  {line}"
      return 2
    | .size none => sizes := sizes + 1
    | .size (some why) =>
      sizes := sizes + 1
      sizesDiffer := sizesDiffer + 1
      IO.println s!"DIFFER  {line}\n          {why}"
    | .outside why =>
      asked := asked + 1
      outside := outside.modify why (· + 1)
      if verbose then IO.println s!"outside{why} {line}"
    | .agree isNone isPlain isRefuted =>
      asked := asked + 1
      if isNone then agreeNone := agreeNone + 1 else agree := agree + 1
      if isPlain then
        if isNone then plainNone := plainNone + 1 else plain := plain + 1
      if isRefuted then
        refuted := refuted + 1
        if isPlain then refutedPlain := refutedPlain + 1
      else if isNone && verbose then IO.println s!"unrefuted {line}"
      if verbose then IO.println s!"agree   {line}"
    | .differ why =>
      asked := asked + 1
      if knownClasses.contains cls then
        known := known + 1
      else
        differ := differ + 1
        IO.println s!"DIFFER  {line}\n          {why}"
  if profile then
    let total := prof.fold (fun a _ v => a + v.1) 0
    IO.eprintln s!"{((← IO.monoNanosNow) - start) / 1000000} ms in all, {total / 1000000} ms of work"
    for (c, (ns, n)) in (prof.toArray.qsort (fun a b => a.2.1 > b.2.1)).toList.take 15 do
      IO.eprintln s!"{ns / 1000000} ms  {n} lines  {ns / n / 1000} us each  {c}"
  IO.println s!"{sizes} sizes of types, of which {sizesDiffer} differ from the compiler's"
  IO.println s!"{asked} constraints"
  IO.println s!"  {agree} resolve to the instance the compiler chose"
  IO.println s!"  {agreeNone} have no instance, as the compiler found"
  IO.println s!"  {differ} differ"
  IO.println s!"  {known} differ as expected (a class whose test declares an instance that does not type)"
  IO.println s!"  {outside.foldl (· + ·) 0} outside the model, where the search:"
  IO.println s!"    {outside[1]!}  comes to an instance that needs a constraint which is not a class"
  IO.println s!"    {outside[0]!}  does not end"
  IO.println s!"of the {agree + agreeNone} that agree, {plain + plainNone} are of classes whose instances, and the instances those need, are all plain: there a search that ends finds an instance whenever there is one (resolve?_complete)"
  IO.println s!"  {plain}  that resolve"
  IO.println s!"  {plainNone}  that have no instance, and so no resolution at all"
  IO.println s!"of the {agreeNone} that have no instance, {refuted} have no resolution at all by the check that is right in every world (refute_sound), {refutedPlain} of them among the plain"
  IO.println s!"so {agree + refuted + plainNone - refutedPlain} of the {asked} constraints are resolved by the search or have no resolution"
  if agree + agreeNone < minAgree then
    IO.println s!"expected at least {minAgree} constraints inside the model to agree"
    return 1
  return if differ == 0 && sizesDiffer == 0 then 0 else 1

/-- Group reasons that differ only in the name or type they mention. -/
def reasonKind (why : String) : String :=
  let kinds := ["the global ", "the type ", "no operator ",
    "a variant constructor at the type ", "a case over the type ", "failed to compile"]
  match kinds.find? (fun k => why.startsWith k) with
  | some k => k.trimRight ++ (if k.endsWith " " then " ..." else "")
  | none => why

/-- The number after `flag` on the command line, or 0. -/
def flagString (flag : String) : List String → Option String
  | f :: v :: rest => if f == flag then some v else flagString flag (v :: rest)
  | _ => none

def flagValue (flag : String) : List String → Nat
  | f :: v :: rest => if f == flag then v.toNat?.getD 0 else flagValue flag (v :: rest)
  | _ => 0

/-- The bytes a string of hex digits writes. -/
def unhex (s : String) : Option (List UInt8) :=
  let digit (c : Char) : Option Nat :=
    if '0' ≤ c ∧ c ≤ '9' then some (c.toNat - '0'.toNat)
    else if 'a' ≤ c ∧ c ≤ 'f' then some (c.toNat - 'a'.toNat + 10)
    else none
  let rec go : List Char → List UInt8 → Option (List UInt8)
    | [], acc => some acc.reverse
    | h :: l :: rest, acc => do go rest (UInt8.ofNat ((← digit h) * 16 + (← digit l)) :: acc)
    | _, _ => none
  go s.toList []

/--
Has the model's readers of a type's description read each buffer the group
`LeanTypeCodec` wrote (`lean/difftest/typecodec.C`). The bytes `encode` gave
a type have to be read, and writing what was read has to give those bytes.
Any other buffer has to be read, or refused for the reason `decode` refused
it, unless `decode` refused it for what the description says and not for its
bytes: the model has none of those checks. The same goes for the model of
`ty::decode` (`reflect.H`) and what that made of each buffer.
-/
def typecodec (path : String) (verbose : Bool) (minAgree : Nat) : IO UInt32 := do
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  let mut written := 0
  let mut agree := 0
  let mut refused := 0
  let mut differ := 0
  let mut rwritten := 0
  let mut ragree := 0
  let mut rrefused := 0
  let word : Except TypeCodec.Err TypeCodec.Desc → String
    | .ok _ => "ok"
    | .error .truncated => "truncated"
    | .error .malformed => "malformed"
    | .error .tooDeep => "deep"
    | .error .count => "count"
  for l in lines do
    let ws := (l.trim.drop 1 |>.dropRight 1).splitOn " "
    let report (why : String) : IO Unit := IO.println s!"DIFFER {why}: {l.take 200}"
    match ws with
    | ["enc", hex, rewrites] =>
      match unhex hex with
      | none => report "unreadable"; differ := differ + 1
      | some bs =>
        match TypeCodec.decodeFrom bs TypeCodec.maxDecodeNesting 0 with
        | .ok (t, n) =>
          if n == bs.length && TypeCodec.encode t == bs then written := written + 1
          else report "the model writes other bytes for what it read"; differ := differ + 1
        | .error e => report s!"the model refuses it ({repr e})"; differ := differ + 1
        -- reflect.H reads the bytes and writes them again exactly when the model of it reads them
        let mine := match TypeCodec.rdecode bs with
          | .ok _ => "same"
          | .error _ => "refused"
        if mine == rewrites then
          if mine == "same" then rwritten := rwritten + 1
        else report s!"the model of reflect.H says {mine}"; differ := differ + 1
    | ["dec", hex, outcome, routcome] =>
      match unhex hex with
      | none => report "unreadable"; differ := differ + 1
      | some bs =>
        let mine := word (TypeCodec.decode bs)
        if outcome == "refused" then
          refused := refused + 1
          if verbose then IO.println s!"refused (the model: {mine}): {l.take 120}"
        else if mine == outcome then agree := agree + 1
        else report s!"the model says {mine}"; differ := differ + 1
        let rmine := word (TypeCodec.rdecode bs)
        if routcome == "refused" then rrefused := rrefused + 1
        else if rmine == routcome then ragree := ragree + 1
        else report s!"the model of reflect.H says {rmine}"; differ := differ + 1
    | _ => report "unreadable"; differ := differ + 1
  IO.println s!"{lines.size} buffers: {written} written by encode and read back to the same bytes, {agree} others agree, {differ} differ, {refused} refused for what they describe"
  IO.println s!"  reflect.H: {rwritten} of the written read back to the same bytes, {ragree} others agree, {rrefused} refused for another reason"
  if differ != 0 then return 1
  if written + agree < minAgree || ragree < minAgree then
    IO.eprintln s!"only {written + agree} and {ragree} agree, fewer than the {minAgree} expected"
    return 1
  return 0

/--
Has the model's reader of an expression's bytes read each buffer the group
`LeanExprCodec` wrote (`lean/difftest/exprcodec.C`). The bytes `encode` gave
an expression have to be read to their end, and writing what was read has to
give those bytes. Any other buffer has to be read exactly when `decode` read
it, with the same bytes written for what was read, or refused for the reason
`decode` refused it. Set apart are the buffers `decode` refused for what
they describe and not for their bytes (a `switch` whose cases are not all
there or name a value twice, a type refused for what it says), which the
model has no check of, and those with the kind of a quoted expression (`0e 00 00 00`) in them
where the two differ: the model does not read the expression a type quotes.
-/
def exprCodecCheck (path : String) (minAgree : Nat) : IO UInt32 := do
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  let mut written := 0
  let mut same := 0
  let mut agree := 0
  let mut refused := 0
  let mut refusedRead := 0
  let mut quoted := 0
  let mut differ := 0
  let rec quotes : List UInt8 → Bool
    | 14 :: 0 :: 0 :: 0 :: _ => true
    | _ :: r => quotes r
    | [] => false
  let word : Except TypeCodec.Err ExprCodec.Expr → String
    | .ok _ => "ok"
    | .error .truncated => "truncated"
    | .error .malformed => "malformed"
    | .error .tooDeep => "deep"
    | .error .count => "count"
  for l in lines do
    let ws := (l.trim.drop 1 |>.dropRight 1).splitOn " "
    let report (why : String) : IO Unit := IO.println s!"DIFFER {why}: {l.take 300}"
    match ws with
    | ["enc", hex] =>
      match unhex hex >>= fun bs => (ExprCodec.decodeFrom bs TypeCodec.maxDecodeNesting 0).toOption.map (bs, ·) with
      | some (bs, e, n) =>
        if n == bs.length && ExprCodec.encode e == bs then written := written + 1
        else report "the model writes other bytes for what it read"; differ := differ + 1
      | none => report "the model does not read it"; differ := differ + 1
    | "dec" :: hex :: outcome :: again =>
      match unhex hex with
      | none => report "unreadable"; differ := differ + 1
      | some bs =>
        let mine := ExprCodec.decode bs
        if outcome == "refused" then
          refused := refused + 1
          if word mine == "ok" then refusedRead := refusedRead + 1
        else if word mine == outcome then
          match mine with
          | .ok e =>
            if some (ExprCodec.encode e) == (if again == ["same"] then some bs else again.head? >>= unhex) then
              same := same + 1
            else if quotes bs then quoted := quoted + 1
            else report "the model writes other bytes for what it read"; differ := differ + 1
          | .error _ => agree := agree + 1
        else if quotes bs then quoted := quoted + 1
        else report s!"the model says {word mine}"; differ := differ + 1
    | _ => report "unreadable"; differ := differ + 1
  IO.println s!"{lines.size} lines: {written} expressions written by encode and read back to the same bytes; of the buffers, {same} read by both to the same bytes, {agree} refused by both for the same reason, {differ} differ, {refused} refused for what they describe ({refusedRead} of them read by the model), {quoted} set apart for a quoted expression"
  if differ != 0 then return 1
  if written + same + agree < minAgree then
    IO.eprintln s!"only {written + same + agree} agree, fewer than the {minAgree} expected"
    return 1
  return 0

/-- Bytes as hex digits. -/
def hexOf (bs : List UInt8) : String :=
  let d (n : Nat) : Char := if n < 10 then Char.ofNat (48 + n) else Char.ofNat (87 + n)
  String.mk (bs.foldr (fun b acc => d (b.toNat / 16) :: d (b.toNat % 16) :: acc) [])

/-- The order of a `std::map<std::string, _>`: byte by byte. -/
def bytesLt : List UInt8 → List UInt8 → Bool
  | [], [] => false
  | [], _ :: _ => true
  | _ :: _, [] => false
  | a :: as, b :: bs => a < b || (a == b && bytesLt as bs)

/-- What `readFile` leaves, written as `lean/difftest/fregion.C` writes it:
the bindings as the map they are put in, where a later binding of a name
takes the place of an earlier one, in the order of their names. -/
def showImage : Except FRegion.Err FRegion.Image → String
  | .error .eof => "error eof"
  | .error .magic => "error magic"
  | .error .version => "error version"
  | .error .pageSize => "error pagesize"
  | .error .link => "error link"
  | .error .pageIndex => "error pageindex"
  | .error .fuel => "error fuel"
  | .ok img =>
    let nums (ns : List Nat) : String := ",".intercalate (ns.map toString)
    let kept := img.bindings.foldl
      (fun (m : List FRegion.Binding) b => m.filter (·.name != b.name) ++ [b]) []
    let sorted := kept.toArray.qsort (fun a b => bytesLt a.name b.name) |>.toList
    let bindings := String.join (sorted.map fun b =>
      s!"{hexOf b.name}/{b.offset}/{b.boffset}/{hexOf b.type};")
    s!"ok {img.pageSize} {img.version} {nums img.pages} {nums img.tocpages} {bindings}"

/--
Has the model's reader of a storage file's page table and bindings read each
file the group `LeanFRegion` wrote (`lean/difftest/fregion.C`), and compares
what it makes of each with what `readFile` made of it: the same page size,
pages, pages of the table and bindings, or the same refusal.
-/
def fregionCheck (path : String) (verbose : Bool) (minAgree : Nat) : IO UInt32 := do
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  let mut images : Std.HashMap String (List UInt8) := {}
  let mut read := 0
  let mut refusedAlike := 0
  let mut other := 0
  let mut checks := 0
  let mut differ := 0
  for l in lines do
    match l.splitOn " " with
    | ["image", id, hex] =>
      match unhex hex with
      | some bs => images := images.insert id bs
      | none => IO.println s!"DIFFER unreadable image {id}"; differ := differ + 1
    | "case" :: id :: kind :: a :: b :: theirs =>
      let some base := images[id]?
        | IO.println s!"DIFFER no image {id}"; differ := differ + 1
      let a := a.toNat?.getD 0
      let fb := match kind with
        | "cut" => base.take a
        | "set" => base.set a (UInt8.ofNat (b.toNat?.getD 0))
        | "put2" => (List.range 2).foldl (fun l i => l.set (a + i) (UInt8.ofNat (b.toNat?.getD 0 / 256 ^ i % 256))) base
        | "put8" => (List.range 8).foldl (fun l i => l.set (a + i) (UInt8.ofNat (b.toNat?.getD 0 / 256 ^ i % 256))) base
        | _ => base
      let theirs := " ".intercalate theirs
      let mine := showImage (FRegion.readFile fb 2 2)
      if theirs == "error other" then
        other := other + 1
        if verbose then IO.println s!"other (the model: {mine.take 60}): {l.take 80}"
      else if mine == theirs then
        if mine.startsWith "ok" then read := read + 1 else refusedAlike := refusedAlike + 1
      else
        differ := differ + 1
        IO.println s!"DIFFER case {id} {kind} {a} {b}\n  readFile: {theirs.take 300}\n  the model: {mine.take 300}"
    | "check" :: kind :: rest =>
      let ns := (rest.dropLast).map (·.toNat?.getD 0)
      let mine := match kind, ns with
        | "data", [fs, fpos, sz] => some (FRegion.dataInFile fs fpos sz)
        | "count", [ro, fs, pos, esz, n] => some (FRegion.countInFile (ro == 1) fs pos esz n)
        | "links", [fs, steps, node] => some (FRegion.linksEndInFile fs steps node)
        | _, _ => none
      if mine.map (fun ok => if ok then "ok" else "refused") == rest.getLast? then checks := checks + 1
      else differ := differ + 1; IO.println s!"DIFFER {l}\n  the model: {mine}"
    | _ => IO.println s!"DIFFER unreadable: {l.take 100}"; differ := differ + 1
  IO.println s!"{checks} checks of an offset or a count the same"
  IO.println s!"{read + refusedAlike + other + differ} files: {read} read to the same page table and bindings, {refusedAlike} refused for the same reason, {differ} differ, {other} refused for another reason"
  if differ != 0 then return 1
  if read + refusedAlike + checks < minAgree then
    IO.eprintln s!"only {read + refusedAlike + checks} agree, fewer than the {minAgree} expected"
    return 1
  return 0

/-- A refusal as `lean/difftest/fregionvalues.C` writes it. -/
def showRefusal : FRegion.Refusal → String
  | .data off sz => s!"refused data {off} {sz}"
  | .count pos esz n => s!"refused count {pos} {esz} {n}"
  | .capacity c => s!"refused capacity {c}"
  | .length n => s!"refused length {n}"
  | .batchSize => "refused batchsize"
  | .batchCount c => s!"refused batchcount {c}"
  | .cycle => "refused cycle"

/-- The range a reader leaves mapped: the last it mapped. -/
def showMapped : Except FRegion.Refusal NetFrame.Reads → String
  | .error e => showRefusal e
  | .ok r => match r.getLast? with
    | some (off, len) => s!"ok {off} {len}"
    | none => "ok"

/-- The batch each value of a series is read out of, for up to so many
values (the caller gives more than a reader can come to, which goes on to
a node for each the file has room for and one), and how the reading ends. -/
def seriesVals (fb : List UInt8) (bsz bsize : Nat) : Nat → FRegion.SState → List Nat × String
  | 0, _ => ([], "more")
  | k + 1, s =>
    match FRegion.seriesNext fb bsz bsize s with
    | none => ([], "fuel")
    | some (.error e) => ([], showRefusal e)
    | some (.ok (_, _, false)) => ([], "end")
    | some (.ok (_, s', true)) =>
      let (l, e) := seriesVals fb bsz bsize k s'
      ((s'.batch.map (·.1)).getD 0 :: l, e)

/-- What the model's reader of the kind makes of a file at a place, written
as `lean/difftest/fregionvalues.C` writes it. -/
def showStored (fb : List UInt8) : String → List Nat → String
  | "value", [pos, sz] => showMapped (FRegion.loadValue fb pos sz)
  | "array", [pos, e] => showMapped (FRegion.loadCounted fb true true pos e)
  | "sarray", [pos, e] => showMapped (FRegion.loadCounted fb true true pos e)
  | "seq", [pos, e] => showMapped (FRegion.loadCounted fb true false pos e)
  | "darray", [pos, e] => showMapped (FRegion.loadDArray fb true pos e)
  | "series", [pos, e, bsize] =>
    match FRegion.seriesOpen fb pos e bsize with
    | .error r => "vals " ++ showRefusal r
    | .ok (_, s, bsz) =>
      let (l, ending) := seriesVals fb bsz bsize ((fb.length / 24 + 2) * (bsize + 1)) s
      let runs := l.foldl (fun (acc : List (Nat × Nat)) b => match acc with
        | (b', k) :: rest => if b' == b then (b', k + 1) :: rest else (b, 1) :: acc
        | [] => [(b, 1)]) []
      "vals " ++ String.join (runs.reverse.map fun (b, k) => s!"{b}*{k} ") ++ ending
  | _, _ => "?"

/--
Has the model's readers of stored values read each file the group
`LeanFRegionValues` wrote (`lean/difftest/fregionvalues.C`), with the word
each case changes, at the place the case names, and compares what each maps
or how it refuses with what the reader itself did.
-/
def fregionValuesCheck (path : String) (minAgree : Nat) : IO UInt32 := do
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  let mut images : Std.HashMap String (List UInt8) := {}
  let mut key := ""
  let mut fb : List UInt8 := []
  let mut mapped := 0
  let mut refused := 0
  let mut series := 0
  let mut batches := 0
  let mut differ := 0
  for l in lines do
    match l.splitOn " = ", (l.splitOn " = ").head!.splitOn " " with
    | _, ["image", id, hex] =>
      match unhex hex with
      | some bs => images := images.insert id bs
      | none => IO.println s!"DIFFER unreadable image {id}"; differ := differ + 1
    | [_, theirs], ["batch", e, bsize] =>
      let mine := match FRegion.batchBytes (e.toNat?.getD 0) (bsize.toNat?.getD 0) with
        | .ok n => toString n
        | .error r => showRefusal r
      if mine == theirs then batches := batches + 1
      else differ := differ + 1; IO.println s!"DIFFER {l}\n  the model: {mine}"
    | [_, theirs], "case" :: id :: off :: v :: kind :: args =>
      if key != s!"{id} {off} {v}" then
        let base := images[id]?.getD []
        let at' := off.toNat?.getD 0
        let v' := v.toNat?.getD 0
        fb := base.take at' ++ (List.range 8).map (fun i => UInt8.ofNat (v' / 256 ^ i % 256)) ++ base.drop (at' + 8)
        key := s!"{id} {off} {v}"
      let mine := showStored fb kind (args.map (·.toNat?.getD 0))
      if mine != theirs then
        differ := differ + 1
        IO.println s!"DIFFER {l.take 300}\n  the model: {mine.take 300}"
      else if kind == "series" then series := series + 1
      else if mine.startsWith "ok" then mapped := mapped + 1
      else refused := refused + 1
    | _, _ => IO.println s!"DIFFER unreadable: {l.take 100}"; differ := differ + 1
  IO.println s!"{mapped + refused + series + differ} readings of a stored value: {mapped} mapped the same range, {refused} refused for the same reason, {series} series read the same, {differ} differ"
  IO.println s!"{batches} batch sizes the same"
  if differ != 0 then return 1
  if mapped + refused + series + batches < minAgree then
    IO.eprintln s!"only {mapped + refused + series + batches} agree, fewer than the {minAgree} expected"
    return 1
  return 0

/-- The parts of a shape `lean/difftest/layout.C` wrote: `(`, `)` and what is between commas. -/
def shapeTokens (s : String) : List String :=
  let (toks, cur) := s.toList.foldl (fun (acc : List String × String) c =>
    let flush := if acc.2.isEmpty then acc.1 else acc.2 :: acc.1
    if c == '(' then ("(" :: flush, "")
    else if c == ')' then (")" :: flush, "")
    else if c == ',' then (flush, "")
    else (acc.1, acc.2.push c)) ([], "")
  (if cur.isEmpty then toks else cur :: toks).reverse

mutual
/-- A shape read back as the model's type. -/
partial def parseShape : List String → Option (Layout.LTy × List String)
  | "u" :: rest => some (.unit, rest)
  | "ptr" :: rest => some (.ptr, rest)
  | "(" :: "f" :: n :: rest => do
    let (e, rest) ← parseShape rest
    match rest with
    | ")" :: rest => some (.fixedArr e (← n.toNat?), rest)
    | _ => none
  | "(" :: "r" :: rest => do
    let (ms, rest) ← parseShapes rest
    some (.record ms, rest)
  | "(" :: "v" :: rest => do
    let (ms, rest) ← parseShapes rest
    some (.variant ms, rest)
  | p :: rest =>
    if p.startsWith "p" then (p.drop 1).toNat?.map fun k => (.prim k, rest) else none
  | [] => none
/-- Shapes up to the `)` that ends them. -/
partial def parseShapes : List String → Option (Layout.LTys × List String)
  | ")" :: rest => some (.nil, rest)
  | toks => do
    let (t, rest) ← parseShape toks
    let (ts, rest) ← parseShapes rest
    some (.cons t ts, rest)
end

/--
Has the model lay out each type the group `LeanLayout` wrote
(`lean/difftest/layout.C`), and compares its size, its alignment, the offset
of each member of a record and the offset of a variant's payload with the
compiler's.
-/
def layoutCheck (path : String) (minAgree : Nat) : IO UInt32 := do
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  let mut agree := 0
  let mut differ := 0
  for l in lines do
    match l.splitOn " " with
    | [shape, sz, al, offs] =>
      match parseShape (shapeTokens shape) with
      | some (t, []) =>
        let mineOffs := match t with
          | .record ms =>
            let os := (Layout.placed ms 0).map (fun (p : Nat × Layout.LTy) => toString p.1)
            if os.isEmpty then "-" else ",".intercalate os
          | .variant ms => toString (Layout.payloadOffset ms)
          | _ => "-"
        let mine := s!"{Layout.size t} {Layout.align t} {mineOffs}"
        if mine == s!"{sz} {al} {offs}" then agree := agree + 1
        else
          differ := differ + 1
          IO.println s!"DIFFER {shape}\n  the compiler: {sz} {al} {offs}\n  the model: {mine}"
      | _ => differ := differ + 1; IO.println s!"DIFFER unreadable shape: {shape}"
    | _ => differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
  IO.println s!"{lines.size} types: {agree} laid out as the compiler lays them out, {differ} differ"
  if differ != 0 then return 1
  if agree < minAgree then
    IO.eprintln s!"only {agree} agree, fewer than the {minAgree} expected"
    return 1
  return 0

/-! ## Record and variant types taken apart -/

namespace ConsCheck

/-- A member's name as the model has it. `none` for a name the model has no
notation for (`.f` and then something that is not a number). -/
partial def name (s : String) : Option ConsRecord.Name :=
  if s.startsWith ".p" then (name (s.drop 2)).map .p
  else if s.startsWith ".f" then
    let d := s.drop 2
    if !d.isEmpty && d.all Char.isDigit && (d == "0" || !d.startsWith "0") then d.toNat?.map .f
    else none
  else some (.lbl s)

partial def cty : Sexp → Option ConsRecord.CTy
  | .atom "u" => some .unit
  | .atom "void" => some .void
  | .list [.atom "p", .str n, .atom k] => k.toNat?.map (.prim n)
  | .list [.atom "a", e] => (cty e).map .arr
  | .list [.atom "fx", e, .atom n] => do some (.fixed (← cty e) (← n.toNat?))
  | .list [.atom "o", .str n, .atom sz, .atom b] => sz.toNat?.map (.opq n · (b == "1"))
  | .list [.atom "v", .str n] => some (.var n)
  | _ => none

def mem : Sexp → Option ConsRecord.Mem
  | .list [.atom "m", .str n, t, .atom off] => do
    let o ← if off == "-1" then some none else off.toNat?.map some
    some ⟨← name n, ← cty t, o⟩
  | _ => none

def ctor : Sexp → Option ConsVariant.Ctor
  | .list [.atom "c", .str n, t, .atom id] => do some ⟨← name n, ← cty t, ← id.toNat?⟩
  | _ => none

def type : Sexp → Option ConsRecord.Ty
  | .list (.atom "r" :: ms) => (ms.mapM mem).map .record
  | .list [.atom "t", t] => (cty t).map .ty
  | _ => none

def vtype : Sexp → Option ConsVariant.VTy
  | .list (.atom "vr" :: ms) => (ms.mapM ctor).map .variant
  | .list [.atom "t", t] => (cty t).map .ty
  | _ => none

/-- A label: a name, or something that is not a name yet. -/
def label : Sexp → Option (Option ConsRecord.Name)
  | .list [.atom "l", .str n] => (name n).map some
  | .list [.atom "n"] => some none
  | _ => none

inductive Verdict where
  | agree
  | differ (why : String)
  | outside (why : String)

def yesNo (b : Bool) : String := if b then "yes" else "no"

/-- A list of members is one `Record::make` gives: the model makes the same of it. -/
def isMade : ConsRecord.Ty → Bool
  | .record ms => ConsRecord.make ms == some ms
  | _ => true

/-- A line of `lean/difftest/consrecord.C`, answered by the model. The second
part says whether the line is a constraint about a type taken apart that the
test of the members in sight accepts and the test of the whole tail does not. -/
def check (line : String) : Verdict × Bool :=
  match parseSexp line.toList with
  | .error why => (.differ s!"unreadable: {why}", false)
  | .ok (.list [.atom "skip", .str why], _) => (.outside why, false)
  | .ok (.list [.atom "rec", .atom f, .atom tup, r, l, h, t, .atom ans, rt], _) =>
    match type r, label l, cty h, type t with
    | some r', some l', some h', some t' =>
      let c : ConsRecord.RecC := ⟨f == "1", tup == "1", r', l', h', t'⟩
      let apart := c.forward && ConsRecord.satisfiedLenient c && !ConsRecord.satisfiedStrict c
      let mine := yesNo (ConsRecord.satisfied c)
      if mine != ans then
        (.differ s!"the compiler says {ans}, the model {mine} (and {yesNo (ConsRecord.satisfiedLenient c)} by the members in sight alone)", apart)
      else if !isMade r' || !isMade t' then
        (.differ "the model lays a type out otherwise", apart)
      else
        let tailOk : Bool := match r', rt with
          | .record ms, .atom "threw" => ConsRecord.tailOf ms == none
          | .record ms, x => (type x).isSome && ConsRecord.tailOf ms == type x
          | _, .atom "-" => true
          | _, _ => false
        if tailOk then (.agree, apart) else (.differ "the model's tail of the record type is another", apart)
    | _, _, _, _ => (.outside "a name the model has no notation for", false)
  | .ok (.list [.atom "var", .atom f, v, l, h, t, .atom ans, vt], _) =>
    match vtype v, label l, cty h, vtype t with
    | some v', some l', some h', some t' =>
      let c : ConsVariant.VarC := ⟨f == "1", v', l', h', t'⟩
      let apart := c.forward && ConsVariant.vSatisfiedLenient c == some true &&
        ConsVariant.vSatisfiedStrict c == some false
      let mine := match ConsVariant.vSatisfied c with
        | some b => yesNo b
        | none => "threw"
      if mine != ans then
        let lenient := match ConsVariant.vSatisfiedLenient c with
          | some b => yesNo b
          | none => "threw"
        (.differ s!"the compiler says {ans}, the model {mine} (and {lenient} by the constructors in sight alone)", apart)
      else
        let tailOk : Bool := match v', vt with
          | .variant ms, .atom "threw" => ConsVariant.vTailOf ms == none
          | .variant ms, x => (vtype x).isSome && ConsVariant.vTailOf ms == vtype x
          | _, .atom "-" => true
          | _, _ => false
        if tailOk then (.agree, apart) else (.differ "the model's tail of the variant type is another", apart)
    | _, _, _, _ => (.outside "a name the model has no notation for", false)
  | .ok (.list [.atom "make", .list ms, made], _) =>
    match ms.mapM mem with
    | some ms' =>
      let mine := ConsRecord.make ms'
      let ok : Bool := match made with
        | .atom "threw" => mine == none
        | x => (type x).isSome && mine.map .record == type x
      (if ok then .agree else .differ "the model lays the members out otherwise", false)
    | none => (.outside "a name the model has no notation for", false)
  | .ok (.list [.atom "cons", .atom tup, l, h, .list t, made], _) =>
    match label l, cty h, t.mapM mem with
    | some (some l'), some h', some t' =>
      let mine := ConsRecord.consRec (tup == "1") l' h' t'
      let ok : Bool := match made with
        | .atom "threw" => mine == none
        | x => (type x).isSome && mine.map .record == type x
      (if ok then .agree else .differ "the model makes another record of the head and tail", false)
    | _, _, _ => (.outside "a name the model has no notation for", false)
  | .ok (.list [.atom "vcons", l, h, .list t, made], _) =>
    match label l, cty h, t.mapM ctor with
    | some (some l'), some h', some t' =>
      let ok : Bool := (vtype made).isSome &&
        some (ConsVariant.VTy.variant (ConsVariant.consVar l' h' t')) == vtype made
      (if ok then .agree else .differ "the model makes another variant of the constructor and tail", false)
    | _, _, _ => (.outside "a name the model has no notation for", false)
  | .ok (.list [.atom "sub", .str v, to, .atom f, .atom tup, r, l, h, t, after], _) =>
    match cty to, type r, label l, cty h, type t with
    | some to', some r', some l', some h', some t' =>
      let c : ConsRecord.RecC := ⟨f == "1", tup == "1", r', l', h', t'⟩
      let mine := c.subst fun n => if n == v then to' else .var n
      let ok : Bool := match after with
        | .atom "threw" => mine == none
        | .list [r2, h2, t2] =>
          match type r2, cty h2, type t2 with
          | some r2', some h2', some t2' =>
            mine == some { c with record := r2', head := h2', tail := t2' }
          | _, _, _ => false
        | _ => false
      (if ok then .agree else .differ "the model's substitution gives another constraint", false)
    | _, _, _, _, _ => (.outside "a name the model has no notation for", false)
  | .ok _ => (.differ "unreadable", false)

end ConsCheck

/--
Has the model answer each line the group `LeanConsRecord` wrote
(`lean/difftest/consrecord.C`): whether a `ConsRecord` or `ConsVariant`
constraint holds, what the tail of a record or variant type is, how
`Record::make` lays members out, and what record or variant is made of a
head and a tail.
-/
def consRecordCheck (path : String) (minAgree : Nat) : IO UInt32 := do
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  let mut agree : Std.HashMap String Nat := {}
  let mut agreed := 0
  let mut differ := 0
  let mut apart := 0
  let mut outside : Std.HashMap String Nat := {}
  let mut outsideCount := 0
  for l in lines do
    let kind := ((l.drop 1).splitOn " ").head!
    let (v, a) := ConsCheck.check l
    if a then apart := apart + 1
    match v with
    | .agree =>
      agreed := agreed + 1
      agree := agree.insert kind (agree.getD kind 0 + 1)
    | .differ why =>
      differ := differ + 1
      IO.println s!"DIFFER {why}\n  {l}"
    | .outside why =>
      outsideCount := outsideCount + 1
      outside := outside.insert why (outside.getD why 0 + 1)
  let n (k : String) : Nat := agree.getD k 0
  IO.println s!"{lines.size} cases"
  IO.println s!"  {n "rec"} constraints on a record type answered as the compiler answers, with the same tail of the type"
  IO.println s!"  {n "var"} constraints on a variant type likewise"
  IO.println s!"  {n "make"} lists of members laid out, or refused, as Record::make does"
  IO.println s!"  {n "cons"} records and {n "vcons"} variants made of a head and a tail as the compiler makes them"
  IO.println s!"  {n "sub"} constraints the same after a substitution"
  IO.println s!"  {differ} differ"
  IO.println s!"  {outsideCount} outside the model{if outsideCount == 0 then "" else ":"}"
  for (why, k) in outside.toArray.qsort (fun a b => a.2 > b.2 || (a.2 == b.2 && a.1 < b.1)) do
    IO.println s!"    {k}  {why}"
  IO.println s!"  ({apart} of the constraints take a type apart with a tail that has the same members in sight and is not the type's tail)"
  if differ != 0 then return 1
  if agreed < minAgree then
    IO.eprintln s!"only {agreed} agree, fewer than the {minAgree} expected"
    return 1
  return 0


/--
Has the model scan each buffer the group `LeanNetFrame` wrote
(`lean/difftest/netframe.C`), and compares what it says (a whole request and
its length, how many more bytes to read, or no request) with what
`scanRequestFrame` said; has the model's cursor read each buffer as a frame,
and compares what it took out (the command, the number of the expression,
each field and where the cursor stopped, or that it refused the frame and
after how many fields) with what the cursor of `processNetREPLRequest` did;
takes each step of `claimedLengthStep` it wrote; and reads each frame that
`hog`'s `receiveFrame` was sent, giving its buffer the same sizes.
-/
def netframeCheck (path : String) (minAgree : Nat) : IO UInt32 := do
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  let mut whole := 0
  let mut need := 0
  let mut invalid := 0
  let mut steps := 0
  let mut frames := 0
  let mut read := 0
  let mut refused := 0
  let mut differ := 0
  for l in lines do
    let ws := l.splitOn " "
    if let "frame" :: limit :: n :: sent :: theirs := ws then
      let mine := match NetFrame.frame limit.toNat! sent.toNat! n.toNat! with
        | none => ["refused"]
        | some ss => ss.map toString
      if mine == theirs then frames := frames + 1
      else differ := differ + 1; IO.println s!"DIFFER {l.take 200}\n  the model: {(" ".intercalate mine).take 200}"
      continue
    if ws.head? == some "cursor" then
      match unhex (ws.getD 1 "") with
      | none => differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
      | some bs =>
        let theirs := " ".intercalate (ws.drop 2)
        let mine := match NetFrame.parse bs with
          | some (cmd, xs, off) =>
            -- where each field after the first is, by the fields before it
            let (_, places) := (xs.drop 1).foldl
              (fun (at_, acc) x => (at_ + 8 + x.length, acc ++ [s!" {at_ + 8} {x.length}"])) (5, ([] : List String))
            s!"read {cmd.toNat} {HobbesCore.TypeCodec.fromLE (xs.headD [])} {off}{String.join places}"
          | none =>
            -- the fields read before the one that was short, the command first
            let n := match bs with
              | [] => 0
              | cmd :: _ =>
                match NetFrame.layout cmd with
                | none => 1
                | some fs =>
                  1 + ((List.range fs.length).filter
                    (fun k => (NetFrame.parseFields bs (fs.take (k + 1)) 1).isSome)).length
            s!"refused {n}"
        -- the bytes of each field are those at the place the compiler gave
        let fieldsThere := match NetFrame.parse bs, ws.drop 6 with
          | some (_, xs, _), places =>
            (List.range (xs.length - 1)).all fun i =>
              match (places.getD (2 * i) "").toNat?, (places.getD (2 * i + 1) "").toNat? with
              | some a, some n => a + n ≤ bs.length && (bs.drop a).take n == xs.getD (i + 1) []
              | _, _ => false
          | none, _ => true
        if mine != theirs || !fieldsThere then
          differ := differ + 1
          IO.println s!"DIFFER {ws.getD 1 ""}\n  the cursor of processNetREPLRequest: {theirs}\n  the model: {mine}"
        else if mine.startsWith "read" then read := read + 1
        else refused := refused + 1
      continue
    if let ["step", elem, got, n, theirs] := ws then
      let mine := NetFrame.claimedLengthStep elem.toNat! got.toNat! n.toNat!
      if toString mine == theirs then steps := steps + 1
      else differ := differ + 1; IO.println s!"DIFFER {l}\n  the model: {mine}"
      continue
    match unhex (ws.headD "") with
    | none => differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
    | some bs =>
      let theirs := " ".intercalate (ws.drop 1)
      let mine := match NetFrame.scan bs with
        | .needMore w => s!"need {w}"
        | .complete n => s!"whole {n}"
        | .invalid => "invalid"
      if mine != theirs then
        differ := differ + 1
        IO.println s!"DIFFER {ws.headD ""}\n  scanRequestFrame: {theirs}\n  the model: {mine}"
      else if mine.startsWith "whole" then
        -- the cursor of processNetREPLRequest, in the model, has to read it to its end
        match NetFrame.scan bs, NetFrame.parse (bs.take (mine.drop 6).toNat!) with
        | .complete n, some (_, _, off) =>
          if off == n then whole := whole + 1
          else differ := differ + 1; IO.println s!"DIFFER the cursor stops at {off}: {l.take 100}"
        | _, _ => differ := differ + 1; IO.println s!"DIFFER the cursor fails: {l.take 100}"
      else if mine.startsWith "need" then need := need + 1
      else invalid := invalid + 1
  IO.println s!"{whole + need + invalid} buffers: {whole} whole requests of the same length, {need} short by the same number of bytes, {invalid} no request to either; the cursor reads the same fields from {read} and refuses {refused} after the same number of fields; {steps} steps the same; {frames} frames read the same; {differ} differ"
  if differ != 0 then return 1
  if whole + need + invalid + steps + read + refused + frames < minAgree then
    IO.eprintln s!"only {whole + need + invalid + steps + read + refused + frames} agree, fewer than the {minAgree} expected"
    return 1
  return 0

/-- A type as `lean/difftest/netreply.C` writes it. -/
partial def parseReplyTy : List String → Option (NetReply.Ty × List String)
  | "p" :: k :: rest => some (.prim k.toNat!, rest)
  | "s" :: c :: rest => some (.str c.toNat!, rest)
  | "a" :: e :: c :: rest => some (.arr e.toNat! c.toNat!, rest)
  | "v" :: c :: rest => do
    let (t, rest) ← parseReplyTy rest
    some (.vec t c.toNat!, rest)
  | "m" :: rest => do
    let (k, rest) ← parseReplyTy rest
    let (v, rest) ← parseReplyTy rest
    some (.map k v, rest)
  | "P" :: rest => do
    let (a, rest) ← parseReplyTy rest
    let (b, rest) ← parseReplyTy rest
    some (.pair a b, rest)
  | "V" :: rest => do
    let (c, rest) ← parseReplyTy rest
    let (r, rest) ← parseReplyTy rest
    some (.alt c r, rest)
  | "." :: rest => some (.void, rest)
  | _ => none

/-- The pairs read for a map, as the `std::map` they were put in has them:
in the order of their keys (numbers of four bytes, with a sign, or of none),
and one for a key: each pair is put over the one before it with the same
key, by `read` and by `accum` alike. A map inside a map, an array or a
structure is taken the same way. -/
partial def replyMapNorm : NetReply.Ty → NetReply.Val → NetReply.Val
  | .map _ t, v =>
    let key : NetReply.Val → Int := fun p =>
      match p with
      | .pair (.raw k) _ =>
        let n := HobbesCore.TypeCodec.fromLE k
        if n < 2 ^ 31 then (n : Int) else (n : Int) - 2 ^ 32
      | _ => 0
    let inner : NetReply.Val → NetReply.Val := fun p =>
      match p with
      | .pair k x => .pair k (replyMapNorm t x)
      | p => p
    let kept := v.items.reverse.foldl
      (fun acc p => if acc.any (fun q => key q == key p) then acc else acc ++ [inner p]) []
    NetReply.Val.ofList (kept.toArray.qsort (fun a b => key a < key b)).toList
  | .vec t _, v => NetReply.Val.ofList (v.items.map (replyMapNorm t))
  | .pair a b, .pair x y => .pair (replyMapNorm a x) (replyMapNorm b y)
  | _, v => v

/--
Has the model read each reply the group `LeanNetReply` wrote
(`lean/difftest/netreply.C`): with `read` the replies a client waited for,
with `run` those that arrived in parts and were read by `accum`, and with
`readDefReply` the replies to a definition. It compares what was read (as
the bytes its writer writes for it), how many bytes were left unread, the
size a string or an array of numbers was left with, and the calls of
`accum` made, with what the client did.
-/
def netReplyCheck (path : String) (minAgree : Nat) : IO UInt32 := do
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  let mut read := 0
  let mut closed := 0
  let mut refused := 0
  let mut differ := 0
  for l in lines do
    let parts := l.splitOn " | "
    let theirs := parts.getLastD ""
    let sized (t : NetReply.Ty) (n : Nat) : String :=
      match t with
      | .str _ => toString n
      | .arr elem _ => toString (n / elem)
      | _ => "-"
    let mine : Option String :=
      match (parts.headD "").splitOn " " with
      | "D" :: h :: _ => (unhex h).map fun bs =>
        match NetReply.readDefReply bs with
        | .ok (.ctor 0 (.raw e)) rest _ _ => s!"err {hexOf e} {rest.length}"
        | .ok _ rest _ _ => s!"ok {rest.length}"
        | .closed _ _ => "closed 0"
        | .refused rest _ _ => s!"refused {rest.length}"
      | "B" :: ty => do
        let (t, _) ← parseReplyTy ty
        let bs ← unhex (parts.getD 1 "")
        some (match NetReply.read t bs with
          | .ok v rest r _ => s!"ok {hexOf (NetReply.wr t none (replyMapNorm t v))} {rest.length} {sized t r}"
          | .closed r _ => s!"closed 0 {sized t r}"
          | .refused rest r _ => s!"refused {rest.length} {sized t r}")
      | "A" :: ty => do
        let (t, _) ← parseReplyTy ty
        let f := parts.getD 1 ""
        let arrivals ← if f == "-" then some [] else (f.splitOn ",").mapM unhex
        let elem := match t with
          | .arr e _ => e
          | _ => 1
        let (o, calls) := NetReply.run t arrivals (NetReply.init t) [] 0
        some (match o with
          | .done v rest =>
            let n := match v with
              | .raw b => b.length
              | _ => 0
            s!"ok {hexOf (NetReply.wr t none (replyMapNorm t v))} {rest.length} {sized t n} {calls}"
          | .closed z => s!"closed 0 {sized t (elem * z)} {calls}"
          | .refused rest => s!"refused {rest.length} {sized t 0} {calls}"
          | .more _ _ => "more")
      | _ => none
    match mine with
    | none => differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
    | some mine =>
      if mine != theirs then
        differ := differ + 1
        IO.println s!"DIFFER {l.take 300}\n  the model: {mine.take 200}"
      else if mine.startsWith "closed" then closed := closed + 1
      else if mine.startsWith "refused" then refused := refused + 1
      else read := read + 1
  IO.println s!"{lines.size} replies: {read} read the same, with the same bytes left; {closed} end early for both; {refused} refused by both; {differ} differ"
  if differ != 0 then return 1
  if read + closed + refused < minAgree then
    IO.eprintln s!"only {read + closed + refused} agree, fewer than the {minAgree} expected"
    return 1
  return 0

mutual
/-- A pattern as `lean/difftest/match.C` writes it. -/
partial def parseMatchPat : List String → Option (Match.Pat × List String)
  | "_" :: rest => some (.any, rest)
  | "(" :: "C" :: c :: rest => do
    let (p, rest) ← parseMatchPat rest
    match rest with
    | ")" :: rest => some (.con (← c.toNat?) p, rest)
    | _ => none
  | "(" :: "R" :: rest => do
    let (ps, rest) ← parseMatchPats rest
    some (.recd (ps.foldr .cons .nil), rest)
  | "(" :: "A" :: rest => do
    let (ps, rest) ← parseMatchPats rest
    some (.arr (ps.foldr .cons .nil), rest)
  | l :: rest => if l.startsWith "L" then (l.drop 1).toNat?.map fun n => (.lit n, rest) else none
  | [] => none
/-- Patterns up to a `)` or the end of the line. -/
partial def parseMatchPats : List String → Option (List Match.Pat × List String)
  | [] => some ([], [])
  | ")" :: rest => some ([], rest)
  | toks => do
    let (p, rest) ← parseMatchPat toks
    let (ps, rest) ← parseMatchPats rest
    some (p :: ps, rest)
end

mutual
/-- A value as `lean/difftest/match.C` writes it. -/
partial def parseMatchVal : List String → Option (Match.Val × List String)
  | "(" :: "C" :: c :: rest => do
    let (v, rest) ← parseMatchVal rest
    match rest with
    | ")" :: rest => some (.con (← c.toNat?) v, rest)
    | _ => none
  | "(" :: "R" :: rest => do
    let (vs, rest) ← parseMatchVals rest
    some (.recd (vs.foldr .cons .nil), rest)
  | "(" :: "A" :: rest => do
    let (vs, rest) ← parseMatchVals rest
    some (.arr (vs.foldr .cons .nil), rest)
  | l :: rest => if l.startsWith "L" then (l.drop 1).toNat?.map fun n => (.lit n, rest) else none
  | [] => none
partial def parseMatchVals : List String → Option (List Match.Val × List String)
  | [] => some ([], [])
  | ")" :: rest => some ([], rest)
  | toks => do
    let (v, rest) ← parseMatchVal toks
    let (vs, rest) ← parseMatchVals rest
    some (v :: vs, rest)
end

/--
For each match the group `LeanMatch` compiled and ran
(`lean/difftest/match.C`), has the model say which row each run takes, both
as the match means it (`firstMatch`) and by the tests it is compiled to
(`compiled`), and compares with the row the compiled code took.
-/
def matchCheck (path : String) (minAgree : Nat) : IO UInt32 := do
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  let mut tables : Std.HashMap String (List Match.Row) := {}
  let mut agree := 0
  let mut differ := 0
  for l in lines do
    match l.splitOn " " with
    | "row" :: id :: guard :: result :: pats =>
      match parseMatchPats pats with
      | some (ps, []) =>
        let row : Match.Row := { pats := ps, guard := guard.toNat?, result := result.toNat?.getD 0 }
        tables := tables.insert id ((tables.getD id []) ++ [row])
      | _ => differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
    | "case" :: id :: guards :: result :: vals =>
      match parseMatchVals vals with
      | some (vs, []) =>
        let rows := tables.getD id []
        let g := fun i => (guards.toNat?.getD 0) / 2 ^ i % 2 == 1
        let means := Match.firstMatch g rows vs
        let tested := Match.compiled g rows vs
        if means == result.toNat? && tested == means then agree := agree + 1
        else
          differ := differ + 1
          IO.println s!"DIFFER {l}\n  the first row that matches: {means}; the tests of the model: {tested}"
      | _ => differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
    | _ => differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
  IO.println s!"{tables.size} matches, {agree + differ} runs: {agree} take the first row that matches, {differ} differ"
  if differ != 0 then return 1
  if agree < minAgree then
    IO.eprintln s!"only {agree} agree, fewer than the {minAgree} expected"
    return 1
  return 0

mutual
/-- A value as `lean/difftest/preludeeq.C` writes it. -/
partial def parseEqVal : List String → Option (PreludeEq.V Nat × List String)
  | "(" :: "C" :: c :: rest => do
    let (v, rest) ← parseEqVal rest
    match rest with
    | ")" :: rest => some (.con (← c.toNat?) v, rest)
    | _ => none
  | "(" :: "R" :: rest => do
    let (vs, rest) ← parseEqVals rest
    some (.tup (vs.foldr .cons .nil), rest)
  | "(" :: "A" :: rest => do
    let (vs, rest) ← parseEqVals rest
    some (.arr (vs.foldr .cons .nil), rest)
  | l :: rest => if l.startsWith "L" then (l.drop 1).toNat?.map fun n => (.prim n, rest) else none
  | [] => none
partial def parseEqVals : List String → Option (List (PreludeEq.V Nat) × List String)
  | [] => none
  | ")" :: rest => some ([], rest)
  | toks => do
    let (v, rest) ← parseEqVal toks
    let (vs, rest) ← parseEqVals rest
    some (v :: vs, rest)
end

/--
Has the model compare each pair of values the group `LeanPreludeEq` wrote
(`lean/difftest/preludeeq.C`), and compares what it says with what `===`
said of them.
-/
def preludeEqCheck (path : String) (minAgree : Nat) : IO UInt32 := do
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  let mut equal := 0
  let mut unequal := 0
  let mut differ := 0
  for l in lines do
    match l.splitOn " " with
    | "eq" :: theirs :: rest =>
      match parseEqVal rest with
      | some (x, "|" :: rest) =>
        match parseEqVal rest with
        | some (y, []) =>
          let mine := PreludeEq.eqv (fun (a b : Nat) => a == b) x y
          if (if mine then "1" else "0") == theirs then
            if mine then equal := equal + 1 else unequal := unequal + 1
          else differ := differ + 1; IO.println s!"DIFFER (the model says {mine}) {l}"
        | _ => differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
      | _ => differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
    | _ => differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
  IO.println s!"{lines.size} pairs of values: {equal} equal to both, {unequal} unequal to both, {differ} differ"
  if differ != 0 then return 1
  if equal + unequal < minAgree then
    IO.eprintln s!"only {equal + unequal} agree, fewer than the {minAgree} expected"
    return 1
  return 0

mutual
/-- A type as `lean/difftest/blockcodec.C` writes it. -/
partial def parseBcTy : List String → Option (BlockCodec.Ty × List String)
  | "U" :: rest => some (.unit, rest)
  | "P" :: k :: rest => k.toNat?.map fun k => (.prim k, rest)
  | "(" :: "A" :: rest => do
    let (e, rest) ← parseBcTy rest
    match rest with
    | ")" :: rest => some (.arr e, rest)
    | _ => none
  | "(" :: "R" :: rest => do
    let (ts, rest) ← parseBcTys rest
    some (.tup (ts.foldr .cons .nil), rest)
  | "(" :: "V" :: rest => do
    let (ts, rest) ← parseBcTys rest
    some (.var (ts.foldr .cons .nil), rest)
  | _ => none
partial def parseBcTys : List String → Option (List BlockCodec.Ty × List String)
  | [] => none
  | ")" :: rest => some ([], rest)
  | toks => do
    let (t, rest) ← parseBcTy toks
    let (ts, rest) ← parseBcTys rest
    some (t :: ts, rest)
end

/-- Bytes as the harnesses write them: hex digits, `-` for none. -/
def unhexOrNone (s : String) : Option (List UInt8) := if s == "-" then some [] else unhex s

/-- A regular expression as `lean/difftest/regex.C` writes it. -/
partial def parseRe : List String → Option (Regex.Re × List String)
  | "E" :: rest => some (.eps, rest)
  | "(" :: "R" :: lo :: hi :: ")" :: rest => do some (.range (← lo.toNat?) (← hi.toNat?), rest)
  | "(" :: "*" :: rest => do
    let (a, rest) ← parseRe rest
    match rest with
    | ")" :: rest => some (.star a, rest)
    | _ => none
  | "(" :: "S" :: rest => do
    let (a, rest) ← parseRe rest
    let (b, rest) ← parseRe rest
    match rest with
    | ")" :: rest => some (.seq a b, rest)
    | _ => none
  | "(" :: "A" :: rest => do
    let (a, rest) ← parseRe rest
    let (b, rest) ← parseRe rest
    match rest with
    | ")" :: rest => some (.alt a b, rest)
    | _ => none
  | _ => none

/--
Has the model say, for each match the group `LeanRegex` compiled
(`lean/difftest/regex.C`) and each text it ran it on, which row is the first
whose expression matches the text, and compares with the row the compiled
match took.
-/
def regexCheck (path : String) (minAgree : Nat) : IO UInt32 := do
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  let mut agree := 0
  let mut taken := 0
  let mut differ := 0
  for l in lines do
    match l.splitOn " | " with
    | [res, runs] =>
      let some rows := (res.splitOn " ; ").mapM fun r =>
          match parseRe ((r.splitOn " ").filter (· != "")) with
          | some (re, []) => some re
          | _ => none
        | differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
      for run in (runs.splitOn " ").filter (· != "") do
        match run.splitOn "=" with
        | [text, theirs] =>
          match unhexOrNone text with
          | some bs =>
            let mine := match Regex.firstRow rows (bs.map (·.toNat)) with
              | some i => i + 1
              | none => 0
            -- and the automaton `regex.C` makes of the rows, run on the text
            let auto := match Regex.nfaRow rows (bs.map (·.toNat)) with
              | some (some i) => toString (i + 1)
              | some none => "0"
              | none => "gave up"
            if auto != theirs then
              differ := differ + 1
              IO.println s!"DIFFER {res}\n  on {text}: the compiled match takes row {theirs}, the model's automaton {auto}"
            else if toString mine == theirs then
              agree := agree + 1
              if mine != 0 then taken := taken + 1
            else
              differ := differ + 1
              IO.println s!"DIFFER {res}\n  on {text}: the compiled match takes row {theirs}, the model row {mine}"
          | none => differ := differ + 1; IO.println s!"DIFFER unreadable: {run}"
        | _ => differ := differ + 1; IO.println s!"DIFFER unreadable: {run}"
    | _ => differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
  IO.println s!"{lines.size} matches, {agree + differ} runs: {agree} take the first row whose expression matches, as the model's automaton does ({taken} a row, {agree - taken} the default), {differ} differ"
  if differ != 0 then return 1
  if agree < minAgree then
    IO.eprintln s!"only {agree} agree, fewer than the {minAgree} expected"
    return 1
  return 0

/-- A regular expression with groups as `lean/difftest/capture.C` writes
it. -/
partial def parseCRe : List String → Option (Capture.CRe × List String)
  | "E" :: rest => some (.eps, rest)
  | "(" :: "R" :: lo :: hi :: ")" :: rest => do some (.range (← lo.toNat?) (← hi.toNat?), rest)
  | "(" :: "*" :: rest => do
    let (a, rest) ← parseCRe rest
    match rest with
    | ")" :: rest => some (.star a, rest)
    | _ => none
  | "(" :: "S" :: rest => do
    let (a, rest) ← parseCRe rest
    let (b, rest) ← parseCRe rest
    match rest with
    | ")" :: rest => some (.seq a b, rest)
    | _ => none
  | "(" :: "A" :: rest => do
    let (a, rest) ← parseCRe rest
    let (b, rest) ← parseCRe rest
    match rest with
    | ")" :: rest => some (.alt a b, rest)
    | _ => none
  | "(" :: "G" :: s :: rest => do
    let (a, rest) ← parseCRe rest
    match rest with
    | ")" :: rest => some (.group (← s.toNat?) a, rest)
    | _ => none
  | _ => none

/--
For each expression with groups the group `LeanCapture` compiled a match on
(`lean/difftest/capture.C`), its table as the compiler made it, and each
text: whether the model's readers (`Capture.captureSpans`) give the
positions the compiled code gave, reading nothing outside the table, the
trace, the slots or the text; whether those are the positions of the
matcher that backtracks (`Capture.specSpans`) wherever the text matches;
whether they cut out of the text what the compiled match bound each group
to; and whether the backward pass over the table is exact for the text
(`Capture.exactB`). Every table is required to be one the readers can read
(`Capture.wfB`) and to hold the program the model makes of the expression
(`Capture.compile`).
-/
def captureCheck (path : String) (minAgree : Nat) : IO UInt32 := do
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  let words (t : String) := (t.splitOn " ").filter (· != "")
  let slice (cs : List Nat) (b e : Int) : List Nat :=
    if b < e then (cs.drop b.toNat).take (e.toNat - b.toNat)
    else ((cs.drop e.toNat).take (b.toNat - e.toNat)).reverse
  let mut agree := 0
  let mut differ := 0
  let mut withDfa := 0
  let mut without := 0
  let mut matched := 0
  let mut bound := 0
  for l in lines do
    let parsed : Option (Capture.CRe × Nat × List Int × List String) :=
      match l.splitOn " | " with
      | [hd, runs] =>
        match hd.splitOn " ; " with
        | [re, slots, tbl] =>
          match parseCRe (words re), slots.trim.toNat?, (words tbl).mapM String.toInt? with
          | some (r, []), some slots, some t => some (r, slots, t, words runs)
          | _, _, _ => none
        | _ => none
      | _ => none
    match parsed with
    | none => differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
    | some (r, slots, t, runs) =>
      if !Capture.wfB t then
        differ := differ + 1
        IO.println s!"DIFFER a table the readers cannot read: {l.take 200}"
      else if !Capture.holdsProgram t (Capture.compile r) then
        differ := differ + 1
        IO.println s!"DIFFER a table that does not hold the model's program of the expression: {l.take 200}"
      else if Capture.rd t Capture.hSlots != some (Int.ofNat slots) then
        differ := differ + 1
        IO.println s!"DIFFER a table with other slots than the expression's groups: {l.take 200}"
      else
        if Capture.rd t Capture.hSimulated == some 0 then withDfa := withDfa + 1 else without := without + 1
        for run in runs do
          let parts := match run.splitOn "=" with
            | [text, res] => (unhexOrNone text).map fun (bs : List UInt8) => (bs.map UInt8.toNat, res.splitOn ":")
            | _ => none
          match parts with
          | some (cs, way :: theirs :: more) =>
            let spec := Capture.specSpans r slots cs
            match Capture.captureSpans t cs with
            | none =>
              differ := differ + 1
              IO.println s!"DIFFER {l.take 200}\n  on {run}: the model reads outside the table, the trace, the slots or the text"
            | some sp =>
              let cut := (List.range (slots / 2)).map fun j =>
                slice cs (sp.getD (2 * j) 0) (sp.getD (2 * j + 1) 0)
              let theirCut := ((more.headD "").splitOn ",").mapM fun h =>
                (unhexOrNone h).map fun (bs : List UInt8) => bs.map UInt8.toNat
              if !Capture.exactB t (Capture.compile r).2 cs then
                differ := differ + 1
                IO.println s!"DIFFER {l.take 200}\n  on {run}: the backward pass is not exact"
              else if ",".intercalate (sp.map toString) != theirs then
                differ := differ + 1
                IO.println s!"DIFFER {l.take 200}\n  on {run}: the model gives {sp}"
              else if spec.isSome != Regex.accepts r.erase cs then
                differ := differ + 1
                IO.println s!"DIFFER {l.take 200}\n  on {run}: the matcher that backtracks and what the expression means differ on whether the text matches"
              else if spec.isSome && spec != some sp then
                differ := differ + 1
                IO.println s!"DIFFER {l.take 200}\n  on {run}: the matcher that backtracks settles on {spec}"
              else if way == "T" && (spec.isNone || theirCut != some cut) then
                differ := differ + 1
                IO.println s!"DIFFER {l.take 200}\n  on {run}: the positions cut {cut} out of the text"
              else
                agree := agree + 1
                if spec.isSome then matched := matched + 1
                if way == "T" then bound := bound + 1
          | _ => differ := differ + 1; IO.println s!"DIFFER unreadable: {run}"
  IO.println s!"{lines.size} tables of expressions with groups ({withDfa} with an automaton, {without} without), each one the readers can read and holding the model's program of its expression; {agree + differ} runs: {agree} agree, the backward pass exact in each ({matched} on a text that matches, where the positions are those of the matcher that backtracks, {bound} of them bound by the compiled match; {agree - matched} on a text that does not), {differ} differ"
  if withDfa == 0 || without == 0 then
    IO.eprintln "tables of only one kind"
    return 1
  if differ != 0 then return 1
  if agree < minAgree then
    IO.eprintln s!"only {agree} agree, fewer than the {minAgree} expected"
    return 1
  return 0

/-- A list of ranges as `lean/difftest/rangecut.C` writes it. -/
def parseRanges (t : String) : Option (List (Nat × Nat)) :=
  ((t.splitOn " ").filter (· != "")).mapM fun r =>
    match r.splitOn "-" with
    | [a, b] => do some ((← a.toNat?), (← b.toNat?))
    | _ => none

/-- Whether ranges are in order and apart, none before `lb`
(`RangeCut.Chain`). -/
def rangesChain : Nat → List (Nat × Nat) → Bool
  | _, [] => true
  | lb, (a, b) :: t => decide (lb ≤ a) && decide (a ≤ b) && rangesChain (b + 1) t

/-- For each pair of lists of ranges `range_map::disjointRanges` was given
(`lean/difftest/rangecut.C`), whether the model's `cut` gives the ranges it
gave. -/
def rangeCutCheck (path : String) (minAgree : Nat) : IO UInt32 := do
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  let mut agree := 0
  let mut pieces := 0
  let mut differ := 0
  let mut merged := 0
  for l in lines do
    if l.startsWith "M" then
      -- merges into an empty map, and the map `mergeRange` left
      let field (sep : String) (t : String) : Option ((Nat × Nat) × Nat) :=
        match t.splitOn sep with
        | [r, n] =>
          match r.splitOn "-" with
          | [a, b] => do some (((← a.toNat?), (← b.toNat?)), (← n.toNat?))
          | _ => none
        | _ => none
      let fields (sep : String) (t : String) := ((t.splitOn " ").filter (· != "")).mapM (field sep)
      match (l.drop 1).splitOn "|" with
      | [ops, theirs] =>
        match fields "+" ops, fields "=" theirs with
        | some ops, some theirs =>
          let mine := ops.foldl (fun m (op : (Nat × Nat) × Nat) =>
            RangeCut.merge (· + op.2) 0 op.1 m) ([] : List ((Nat × Nat) × Nat))
          if mine == theirs then
            agree := agree + 1
            merged := merged + ops.length
          else
            differ := differ + 1
            IO.println s!"DIFFER {l}\n  the model's map is {mine}"
        | _, _ => differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
      | _ => differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
      continue
    match (l.splitOn "|").map parseRanges with
    | [some ls, some rs, some theirs] =>
      if !(rangesChain 0 ls && rangesChain 0 rs) then
        differ := differ + 1
        IO.println s!"DIFFER not in order and apart: {l}"
      else
        let mine := RangeCut.cut ls rs
        if mine == theirs then
          agree := agree + 1
          pieces := pieces + mine.length
        else
          differ := differ + 1
          IO.println s!"DIFFER {l}\n  the model cuts them to {mine}"
    | _ => differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
  IO.println s!"{lines.size} pairs of lists of ranges and maps: {agree} agree ({pieces} ranges cut, {merged} ranges merged), {differ} differ"
  if differ != 0 then return 1
  if agree < minAgree then
    IO.eprintln s!"only {agree} agree, fewer than the {minAgree} expected"
    return 1
  return 0

/--
For each function of the prelude the model has a type for
(`preludeSigs`), whether the type the compiler gave the expression that
names it (`lean/difftest/preludetypes.C`) is that type.
-/
def preludeTypesCheck (path : String) : IO UInt32 := do
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  let mut agree := 0
  let mut differ := 0
  let mut seen : List String := []
  for l in lines do
    match parseSexp l.toList with
    | .ok (.list [.atom "sig", .str src, type], _) =>
      match preludeSigs.find? (·.expr == src), toTy type with
      | some sig, .ok ty =>
        if ty == sig.ty then
          agree := agree + 1
          seen := src :: seen
        else
          differ := differ + 1
          IO.println s!"DIFFER {src}\n  the compiler's type is {repr ty}\n  the model's theorem is about {repr sig.ty}"
      | none, _ => differ := differ + 1; IO.println s!"DIFFER not a function the model has a type for: {src}"
      | _, .error why => differ := differ + 1; IO.println s!"DIFFER {src}: {why}"
    | .ok (.list [.atom "untyped", .str src, .str why], _) =>
      differ := differ + 1
      IO.println s!"DIFFER {src}\n  the compiler does not give it that type: {why}"
    | _ => differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
  for sig in preludeSigs do
    if !seen.contains sig.expr then
      differ := differ + 1
      IO.println s!"DIFFER not typed by the compiler: {sig.expr}"
  IO.println s!"{preludeSigs.length} functions of the prelude: {agree} have for the compiler the type the model proves, {differ} differ"
  return (if differ == 0 then 0 else 1)

/-! ## The definitions the boot scripts mark SAFE

`option Safe` refuses a name that makes memory with nothing written to it, sets
a length or indexes without a comparison, and a function whose definition
reaches one, unless the definition is marked `{-# SAFE name #-}`: the option
does not look inside a definition that has the mark. `--safe-subset` asks the
proved checker about the expressions the tests compile, which reach some of
the marked definitions. `--safemarks` asks it about every one of them, called
by a test or not.

The file has a line `(boot NAME FILE)` for each mark `lean/difftest.sh` found
in the boot scripts, a line `(marked NAME)` for each name the compiler holds
as marked, and for each marked name, at each of the types
`lean/difftest/safemarks.txt` names it at, the term of its definition as the
exporter writes it (`lean/difftest/safemarks.C`). A definition is confirmed at
a type where the model gives its term the compiler's type and `Term.safeB`
accepts it. `Term.safeB` is what `checked_safe_program_memory_safe` asks of a
program, and a program is accepted if its parts are (`Term.okB`, `Term.idxOk`),
so a program made of confirmed definitions and of other accepted terms is one
the theorem is of.

The definitions that are not confirmed are a list that is kept
(`lean/difftest/safemarks-unconfirmed.txt`, `--unconfirmed`), each at the type
it is not confirmed at. The check fails unless the ones it finds are exactly
that list: a mark that is not confirmed and not on the list fails it, and so
does one on the list that is now confirmed, which has to come off it. It also
fails if the three lists of names differ, or a marked name is named at no type.
-/

/-- What the checker makes of the definition of a marked name at one type. -/
inductive MarkVerdict where
  /-- the term is a function of the registry (`Filling`) -/
  | registry
  /-- `Term.safeB` accepts the term, which is not itself in the registry -/
  | checker
  /-- the model types the term and `Term.safeB` does not accept it, for these reasons -/
  | gaps (why : List String)
  /-- the model does not have the term, or does not give it the compiler's type -/
  | outside (why : String)

def MarkVerdict.confirmed : MarkVerdict → Bool
  | .registry | .checker => true
  | _ => false

/-- The verdict for a line the exporter wrote for a definition. -/
def markVerdict : Sexp → MarkVerdict
  | .list [.atom "case", .str _, term, type, _] =>
    match toTerm term, toTy type with
    | .ok a, .ok t =>
      if infer [] a != some t then .outside "the model does not give the term the compiler's type"
      else if a.erase.safeB intoPartsOf then
        (if fillingB intoPartsOf a.erase then .registry else .checker)
      else .gaps (safeGapsReg a.erase).eraseDups
    | .error why, _ => .outside why
    | _, .error why => .outside why
  | .list [.atom "skip", .str _, .str why] => .outside why
  | _ => .outside "a line that cannot be read"

def safeMarksCheck (path : String) (unconfirmedPath : Option String) (verbose : Bool) :
    IO UInt32 := do
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  let mut boot : Array (String × String) := #[]
  let mut marked : Array String := #[]
  let mut marks : Array (String × String × MarkVerdict) := #[]
  for l in lines do
    match parseSexp l.toList with
    | .ok (.list [.atom "boot", .str name, .str file], _) => boot := boot.push (name, file)
    | .ok (.list [.atom "marked", .str name], _) => marked := marked.push name
    | .ok (.list [.atom "mark", .str name, .str src, line], _) =>
      marks := marks.push (name, src, markVerdict line)
    | _ =>
      IO.eprintln s!"cannot read a line of {path}: {l.take 100}"
      return 2
  -- the list that is kept of what is not confirmed: NAME EXPRESSION, as safemarks.txt, and why
  let mut expected : Array (String × String) := #[]
  if let some p := unconfirmedPath then
    for l in (← IO.FS.lines p) do
      if l.trim.isEmpty || l.startsWith "#" then continue
      -- (why it is not confirmed follows " # ")
      match ((l.splitOn " # ").headD l).splitOn " " with
      | name :: rest => expected := expected.push (name, (" ".intercalate rest).trim)
      | [] => pure ()
  let mut failed := false
  let bootNames := (boot.map (·.1)).toList.eraseDups
  -- the compiler's marks are the boot scripts'
  for n in bootNames do
    if !marked.contains n then
      failed := true
      IO.println s!"NOT MARKED  {n} is marked SAFE in a boot script and the compiler does not hold it as marked"
  for n in marked do
    if !bootNames.contains n then
      failed := true
      IO.println s!"NOT FOUND   {n} is marked SAFE for the compiler, and no boot script that was read marks it"
  -- every marked name is asked about, and nothing else is
  for n in bootNames do
    if !marks.any (·.1 == n) then
      failed := true
      IO.println s!"NOT ASKED   {n} is marked SAFE and lean/difftest/safemarks.txt names it at no type"
  for (n, src, _) in marks do
    if !bootNames.contains n then
      failed := true
      IO.println s!"NOT A MARK  {n} ({src}) is in lean/difftest/safemarks.txt and no boot script marks it"
  let count (p : MarkVerdict → Bool) := (marks.filter (fun m => p m.2.2)).size
  let fileOf (n : String) : String := ((boot.find? (·.1 == n)).map (·.2)).getD "?"
  IO.println s!"{bootNames.length} definitions of the boot scripts are marked SAFE, named at {marks.size} types"
  IO.println s!"  {count (fun v => match v with | .registry => true | _ => false)} are functions of the registry (Filling)"
  IO.println s!"  {count (fun v => match v with | .checker => true | _ => false)} are not, and Term.safeB accepts them: their indexes are compared and what they allocate is inside functions of the registry"
  IO.println s!"  {count (fun v => !v.confirmed)} are not confirmed"
  if verbose then
    for (n, src, v) in marks do
      let what := match v with
        | .registry => "registry"
        | .checker => "checker"
        | .gaps why => s!"NOT CONFIRMED {why}"
        | .outside why => s!"NOT CONFIRMED outside the model: {why}"
      IO.println s!"  {n}  ({fileOf n})  {src}\n      {what}"
  let unconfirmed := marks.filter (fun m => !m.2.2.confirmed)
  if !unconfirmed.isEmpty then
    IO.println "marked SAFE, not yet confirmed:"
  for (n, src, v) in unconfirmed do
    let why := match v with
      | .gaps why => "has " ++ "; ".intercalate why
      | .outside why => "outside the model: " ++ why
      | _ => ""
    IO.println s!"  {n}  ({fileOf n})  {src}\n      {why}"
    if unconfirmedPath.isSome && !expected.contains (n, src) then
      failed := true
      IO.println s!"NOT CONFIRMED  {src} is not confirmed and is not on the list of those that are not"
  for (n, src) in expected do
    match marks.find? (fun m => m.1 == n && m.2.1 == src) with
    | some (_, _, v) =>
      if v.confirmed then
        failed := true
        IO.println s!"CONFIRMED   {src} is on the list of those that are not confirmed, and is: take it off the list"
    | none =>
      failed := true
      IO.println s!"NOT ASKED   {src} is on the list of those that are not confirmed, and lean/difftest/safemarks.txt does not have it"
  let names (p : MarkVerdict → Bool) :=
    bootNames.filter (fun n => marks.any (·.1 == n) && (marks.filter (·.1 == n)).all (fun m => p m.2.2))
  IO.println s!"{(names MarkVerdict.confirmed).length} of the {bootNames.length} are confirmed at every type they are named at, {(bootNames.filter (fun n => (marks.filter (·.1 == n)).all (fun m => !m.2.2.confirmed))).length} at none"
  if failed then return 1
  if unconfirmedPath.isSome then
    IO.println s!"the definitions that are not confirmed are the {expected.size} of lean/difftest/safemarks-unconfirmed.txt, and no other"
  return 0

/--
For each table and way of making it a function
(`lean/difftest/dfafn.C`), whether the model's function of that way
(`DfaFn.exprFn`, `DfaFn.interpFn`) gives for each text what the compiled
function gave, reading nothing outside the text or the table. Every table,
the compiler's own of regular expressions among them (marked `R`), is
required to be `DfaFn.Table.Wf`.
-/
def dfaFnCheck (path : String) (minAgree : Nat) : IO UInt32 := do
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  let words (t : String) := (t.splitOn " ").filter (· != "")
  let rec chainB : Nat → List ((Nat × Nat) × Nat) → Bool
    | _, [] => true
    | lb, ((lo, hi), _) :: r => decide (lb ≤ lo) && decide (lo ≤ hi) && chainB (hi + 1) r
  let mut agree := 0
  let mut differ := 0
  let mut accepted := 0
  let mut compilerMade := 0
  for l in lines do
    let parsed : Option (String × DfaFn.Table × List (String × String)) :=
      match l.splitOn " | " with
      | [tbl, runs] =>
        match tbl.splitOn " ;" with
        | way :: sts => do
          let d ← sts.mapM fun st => do
            let ws := words st
            let acc ← (← ws.getLast?).drop 1 |>.toInt?
            let trans ← ws.dropLast.mapM fun w =>
              match w.splitOn ">" with
              | [r, t] =>
                match r.splitOn "-" with
                | [a, b] => do some (((← a.toNat?), (← b.toNat?)), (← t.toNat?))
                | _ => none
              | _ => none
            some ({ trans := trans, acc := acc } : DfaFn.St)
          let rs ← (words runs).mapM fun r =>
            match r.splitOn "=" with
            | [t, v] => some (t, v)
            | _ => none
          some (way.trim, d, rs)
        | _ => none
      | _ => none
    match parsed with
    | some (way, d, rs) =>
      let wf := d.all fun st => chainB 0 st.trans && st.trans.all (·.2 < d.length)
      let made := way.startsWith "R"
      let way := if made then way.drop 1 else way
      if made then compilerMade := compilerMade + 1
      if way != "E" && way != "I" then
        differ := differ + 1
        IO.println s!"DIFFER unreadable: {l.take 100}"
      else if !(wf && d.length > 0) then
        differ := differ + 1
        IO.println s!"DIFFER a table whose ranges are not in order and apart, or that leads out of itself: {l.take 100}"
      else
        for (text, theirs) in rs do
          match unhexOrNone text with
          | some bs =>
            let cs := bs.map (·.toNat)
            let mine :=
              if way == "E" then DfaFn.exprFn d cs cs.length (cs.length + 1) 0 0
              else DfaFn.interpFn d cs cs.length (cs.length + 1) 0 0
            match mine with
            | some r =>
              if toString r == theirs then
                agree := agree + 1
                if r ≥ 0 then accepted := accepted + 1
              else
                differ := differ + 1
                IO.println s!"DIFFER {l.take 200}\n  on {text}: the compiled function gives {theirs}, the model {r}"
            | none =>
              differ := differ + 1
              IO.println s!"DIFFER {l.take 200}\n  on {text}: the model reads outside the text or the table"
          | none => differ := differ + 1; IO.println s!"DIFFER unreadable: {text}"
    | none => differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
  IO.println s!"{lines.size} tables made into functions ({compilerMade} of them the compiler's, of regular expressions), each with its ranges in order and apart and leading only to its own states; {agree + differ} runs: {agree} agree ({accepted} accept, {agree - accepted} do not), {differ} differ"
  if compilerMade == 0 then
    IO.eprintln "no table of the compiler's among them"
    return 1
  if differ != 0 then return 1
  if agree < minAgree then
    IO.eprintln s!"only {agree} agree, fewer than the {minAgree} expected"
    return 1
  return 0

mutual
/-- A shape `lean/difftest/hogwire.C` wrote, read back as the model's type. -/
partial def parseWire : List String → Option (HogWire.WTy × List String)
  | "u" :: rest => some (.unit, rest)
  | "(" :: "l" :: n :: ")" :: rest => do some (.lit (← n.toNat?), rest)
  | "(" :: "a" :: rest => do
    let (e, rest) ← parseWire rest
    match rest with
    | ")" :: rest => some (.arr e, rest)
    | _ => none
  | "(" :: "f" :: n :: rest => do
    let (e, rest) ← parseWire rest
    match rest with
    | ")" :: rest => some (.farr e (← n.toNat?), rest)
    | _ => none
  | "(" :: "r" :: rest => do
    let (ms, rest) ← parseWires rest
    some (.record ms, rest)
  | "(" :: "v" :: rest => do
    let (ms, rest) ← parseWires rest
    some (.variant ms, rest)
  | p :: rest => do
    let k ← if p.startsWith "p" then (p.drop 1).toNat? else none
    if h : k < 9 then some (.prim ⟨k, h⟩, rest) else none
  | [] => none
/-- Names and shapes up to the `)` that ends them. -/
partial def parseWires : List String → Option (HogWire.WTys × List String)
  | ")" :: rest => some (.nil, rest)
  | name :: toks => do
    let name ← match name.splitOn "~" with
      | [b] => some b
      | [b, n] => do some (b ++ String.mk (List.replicate ((← n.toNat?) - b.length) 'x'))
      | _ => none
    let (t, rest) ← parseWire toks
    let (ts, rest) ← parseWires rest
    some (.cons name t ts, rest)
  | [] => none
end

/--
For each type the group `LeanHogWire` wrote (`lean/difftest/hogwire.C`),
whether the model says what `checkStatementType` and `checkWireType` said of
it, and gives the size and the two costs the compiler gave; and for each
session, whether the model accepts it with the same units or refuses the
same statement at the same step. A type the compiler has no layout for is
counted and not compared.
-/
def hogWireCheck (path : String) (minAgree : Nat) : IO UInt32 := do
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  let shape (s : String) : Option HogWire.WTy :=
    match parseWire (shapeTokens s) with
    | some (t, []) => some t
    | _ => none
  let fresh : HogWire.Sess := { statements := 0, st := { total := 0, memo := [] } }
  let costOf (t : HogWire.WTy) (compressed : Bool) : String :=
    match HogWire.addStatement (2 ^ 62) compressed t fresh with
    | some s => toString s.st.total
    | none => "-"
  let mut agree := 0
  let mut differ := 0
  let mut unlaid := 0
  let mut refusedTypes := 0
  let mut sessions := 0
  let mut refusedSessions := 0
  for l in lines do
    match (l.splitOn " ").filter (· != "") with
    | ["T", sh, stmt, wire, size, cost, ccost] =>
      match shape sh with
      | none => differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
      | some t =>
        let myStmt := if HogWire.plain t then "ok" else "no"
        let myWire := match HogWire.checkWire t with
          | .ok => "ok" | .deep => "deep" | .noValue => "novalue" | .nothing => "nothing" | .large => "large"
        if wire == "other" then
          if myStmt == stmt then unlaid := unlaid + 1
          else differ := differ + 1; IO.println s!"DIFFER {l.take 200}\n  the model's checkStatementType says {myStmt}"
        else if myStmt == stmt && myWire == wire && (size == "-" || size == toString (HogWire.size t))
            && (cost == "-" || cost == costOf t false) && (ccost == "-" || ccost == costOf t true) then
          agree := agree + 1
          if wire != "ok" || stmt != "ok" then refusedTypes := refusedTypes + 1
        else
          differ := differ + 1
          IO.println s!"DIFFER {l.take 200}\n  the model: {myStmt} {myWire} {HogWire.size t} {costOf t false} {costOf t true}"
    | "S" :: limit :: comp :: rest =>
      let stmts := (rest.takeWhile (· != "=")).mapM fun w =>
        match w.splitOn ":" with
        | [n, sh] => do some ((← n.toNat?), (← shape sh))
        | _ => none
      match limit.toNat?, stmts with
      | some limit, some stmts =>
        let mine := match HogWire.session limit (comp == "c") stmts 0 fresh with
          | .inl s => ["ok", toString s.st.total]
          | .inr (k, d) => ["refused", toString k, if d then "d" else "t"]
        if mine == (rest.dropWhile (· != "=")).drop 1 then
          agree := agree + 1
          sessions := sessions + 1
          if mine.head? != some "ok" then refusedSessions := refusedSessions + 1
        else
          differ := differ + 1
          IO.println s!"DIFFER {l.take 200}\n  the model: {mine}"
      | _, _ => differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
    | _ => differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
  IO.println s!"{lines.size} types and sessions: {agree} agree ({agree - sessions} types, {refusedTypes} of them refused by a check; {sessions} sessions, {refusedSessions} of them refused for their cost), {unlaid} types the compiler has no layout for, {differ} differ"
  if differ != 0 then return 1
  if agree < minAgree then
    IO.eprintln s!"only {agree} agree, fewer than the {minAgree} expected"
    return 1
  return 0

/--
For each call the group `LeanWwwText` wrote (`lean/difftest/wwwtext.C`),
whether the model's function gives what the function of hi's web server
gave for the same text: the bytes written, the two parts of a split, the
relative path or the extension or that there is none, or yes or no.
-/
def wwwTextCheck (path : String) (minAgree : Nat) : IO UInt32 := do
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  let bytes (b : List UInt8) (s : String) : Bool := unhexOrNone s == some b
  let optional (b : Option (List UInt8)) (s : String) : Bool :=
    match b with
    | some b => bytes b s
    | none => s == "!"
  let flag (b : Bool) (s : String) : Bool := s == (if b then "1" else "0")
  let kinds := ["u", "h", "j", "s", "g", "p", "x", "m", "t"]
  let mut counts : Std.HashMap String Nat := {}
  let mut differ := 0
  let mut refused := 0
  let mut plain := 0
  let mut pages := 0
  let mut gated := 0
  for l in lines do
    let ws := l.splitOn " "
    let same : Option Bool :=
      match ws with
      | [k, inp, out] => do
        let i ← unhexOrNone inp
        match k with
        | "u" => some (bytes (WwwText.urlDecode i) out)
        | "h" => some (bytes (WwwText.htmlEncode i) out)
        | "j" => some (bytes (WwwText.jsEscape i) out)
        | "g" => some (flag (WwwText.isWebEvalRequest i) out)
        | "p" => some (optional (WwwText.requestPath i) out)
        | "x" => some (flag (WwwText.isHxpPath i) out)
        | "m" => some (optional (WwwText.mimeExt i) out)
        | "t" => some (bytes (WwwText.translate i) out)
        | _ => none
      | ["s", inp, a, b] => do
        let i ← unhexOrNone inp
        let p := WwwText.lsplit WwwText.cQuery i
        some (bytes p.1 a && bytes p.2 b)
      | _ => none
    match same with
    | some true =>
      counts := counts.insert ws.head! (counts.getD ws.head! 0 + 1)
      if ws.head? == some "p" && ws.getLast? == some "!" then refused := refused + 1
      if ws.head? == some "m" && ws.getLast? == some "!" then plain := plain + 1
      if ws.head? == some "x" && ws.getLast? == some "1" then pages := pages + 1
      if ws.head? == some "g" && ws.getLast? == some "1" then gated := gated + 1
    | some false => differ := differ + 1; IO.println s!"DIFFER {l.take 200}"
    | none => differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
  let agree := kinds.foldl (fun n k => n + counts.getD k 0) 0
  let n (k : String) : Nat := counts.getD k 0
  IO.println s!"{lines.size} calls: {agree} agree ({n "u"} of urlDecode, {n "h"} of htmlEncode, {n "j"} of jsEscape, {n "s"} splits of a document, {n "g"} of isWebEvalRequest with {gated} that need the secret, {n "p"} paths with {refused} refused, {n "m"} names with {plain} that have no extension, {n "x"} of isHxpPath with {pages} pages, {n "t"} pages translated), {differ} differ"
  if differ != 0 then return 1
  if agree < minAgree then
    IO.eprintln s!"only {agree} agree, fewer than the {minAgree} expected"
    return 1
  return 0

/--
For each string the group `LeanStrLit` wrote (`lean/difftest/strlit.C`),
whether the model's `unescape`, `trimq` and `escape` give the bytes that
`str::unescape`, `str::trimq` and `hobbesStringLiteral` gave.
-/
def strLitCheck (path : String) (minAgree : Nat) : IO UInt32 := do
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  let unhexOr (s : String) : Option (List UInt8) := if s == "-" then some [] else unhex s
  let mut agree := 0
  let mut differ := 0
  for l in lines do
    let mine : Option (List UInt8 × List UInt8) :=
      match l.splitOn " " with
      | [kind, inp, out] => do
        let i ← unhexOr inp
        let o ← unhexOr out
        match kind with
        | "u" => some (StringLiteral.unescape i, o)
        | "q" => some (StringLiteral.trimq i, o)
        | "l" => some (StringLiteral.escape i, o)
        | _ => none
      | _ => none
    match mine with
    | some (m, o) =>
      if m == o then agree := agree + 1
      else differ := differ + 1; IO.println s!"DIFFER {l}\n  the model: {hexOf m}"
    | none => differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
  IO.println s!"{agree + differ} strings unescaped, trimmed and written as literals: {agree} the same bytes, {differ} differ"
  if differ != 0 then return 1
  if agree < minAgree then
    IO.eprintln s!"only {agree} agree, fewer than the {minAgree} expected"
    return 1
  return 0

/--
For each length and each buffer the group `LeanUncompressLen` wrote
(`lean/difftest/uncompresslen.C`), whether the model's `compressLength`
writes the bytes `compressLength` wrote and the model's `uncompressLength`
takes the bytes and reads the length `uncompressLength` did.
-/
def uncompressLenCheck (path : String) (minAgree : Nat) : IO UInt32 := do
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  let unhexOr (s : String) : Option (List UInt8) := if s == "-" then some [] else unhex s
  let mut agree := 0
  let mut differ := 0
  for l in lines do
    let same : Option Bool :=
      match l.splitOn " " with
      | ["c", len, out] => do
        some (UncompressLen.compressLength (← len.toNat?) == (← unhexOr out))
      | ["d", inp, taken, len] => do
        some (UncompressLen.uncompressLength (← unhexOr inp) == ((← taken.toNat?), (← len.toNat?)))
      | _ => none
    if same == some true then agree := agree + 1
    else differ := differ + 1; IO.println s!"DIFFER {l.take 100}"
  IO.println s!"{agree + differ} lengths written and read: {agree} the same, {differ} differ"
  if differ != 0 then return 1
  if agree < minAgree then
    IO.eprintln s!"only {agree} agree, fewer than the {minAgree} expected"
    return 1
  return 0

/--
For each array the group `LeanUncompress` gave `uncompressBytes`
(`lean/difftest/uncompress.C`), whether the model's `uncompressBytes`, under
the same limit and with zlib's recorded answer for its `inflate`, gives the
bytes the compiler's gave. Asked of any source or room but the recorded
ones, the `inflate` here answers with bytes the compiler gives nowhere.
-/
def uncompressCheck (path : String) (minAgree : Nat) : IO UInt32 := do
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  let unhexOr (s : String) : Option (List UInt8) := if s == "-" then some [] else unhex s
  let stray : List UInt8 := List.replicate 7 0xee
  let mut agree := 0
  let mut differ := 0
  let mut empty := 0
  let mut short := 0
  for l in lines do
    let got : Option (Bool × Nat × Nat) :=
      match l.splitOn " " with
      | ["u", cap, inp, taken, room, rc, zout, size, out] => do
        let inp ← unhexOr inp
        let out ← unhexOr out
        let room ← room.toNat?
        let src := inp.drop (← taken.toNat?)
        let zout ← unhexOr zout
        let inflate : Uncompress.Inflate := fun s r =>
          if rc != "-" && s == src && r == room then (if rc == "0" then some zout else none)
          else some stray
        let m := Uncompress.uncompressBytes inflate (← cap.toNat?) inp
        some (m == out && out.length == (← size.toNat?), out.length, room)
      | _ => none
    match got with
    | some (true, n, room) =>
      agree := agree + 1
      if n == 0 then empty := empty + 1
      else if n < room then short := short + 1
    | _ => differ := differ + 1; IO.println s!"DIFFER {l.take 200}"
  IO.println s!"{agree + differ} arrays decompressed: {agree} the same ({empty} empty, {short} shorter than the length read), {differ} differ"
  if differ != 0 then return 1
  if agree < minAgree then
    IO.eprintln s!"only {agree} agree, fewer than the {minAgree} expected"
    return 1
  return 0

/--
For each graph of joins by nothing `findEpsClosure` was given
(`lean/difftest/epswalk.C`), whether the model's walk (`Regex.walkRun`)
stops within a turn for each state entered, each join followed and each
state left, and gives each state the closure the compiler gave it.
-/
def epsWalkCheck (path : String) (minAgree : Nat) : IO UInt32 := do
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  let words (t : String) := (t.splitOn " ").filter (· != "")
  let mut agree := 0
  let mut held := 0
  let mut differ := 0
  for l in lines do
    let parsed : Option (Nat × List (Nat × Nat) × List (List Nat)) :=
      match l.splitOn "|" with
      | [n, es, cs] => do
        let n ← n.trim.toNat?
        let es ← (words es).mapM fun e =>
          match e.splitOn ">" with
          | [a, b] => do some ((← a.toNat?), (← b.toNat?))
          | _ => none
        let cs ← (words cs).mapM fun c => (c.splitOn ",").mapM (·.toNat?)
        some (n, es, cs)
      | _ => none
    match parsed with
    | some (n, es, cs) =>
      if cs.length != n then
        differ := differ + 1
        IO.println s!"DIFFER not a closure for each state: {l.take 100}"
      else
        let nfa : Regex.Nfa := { size := n, eps := es, chr := [], acc := [] }
        match Regex.epsClosures nfa (2 * n + es.length + 1) with
        | none =>
          differ := differ + 1
          IO.println s!"DIFFER the model's walk does not stop in time: {l.take 100}"
        | some ec =>
          let same := (List.range n).all fun s =>
            match ec s, cs[s]? with
            | some mine, some theirs =>
              mine.all (theirs.contains ·) && theirs.all (mine.contains ·)
            | _, _ => false
          if same then
            agree := agree + 1
            held := held + (cs.map (·.length)).sum
          else
            differ := differ + 1
            IO.println s!"DIFFER {l}"
    | none => differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
  IO.println s!"{lines.size} graphs of joins by nothing: {agree} agree ({held} states in closures), {differ} differ"
  if differ != 0 then return 1
  if agree < minAgree then
    IO.eprintln s!"only {agree} agree, fewer than the {minAgree} expected"
    return 1
  return 0

/-- The protector of `lean/difftest/netrecord.C`: a token is the number of
the record, the plaintext with `0x5a` added to each byte, and the sum of
those bytes. -/
def recordOpen (n : Nat) (tok : List UInt8) : Option (List UInt8 × Nat) :=
  match tok with
  | [] => none
  | [_] => none
  | num :: rest =>
    let body := rest.dropLast
    if num.toNat != n % 256 then none
    else if (rest.getLast?).map (·.toNat) != some ((body.foldl (fun a b => a + b.toNat) 0) % 256) then none
    else some (body.map (fun b => b - 0x5a), n + 1)

/--
Has the model's reader of protected records make the reads the group
`LeanNetRecord` made (`lean/difftest/netrecord.C`) of the same bytes as they
were written, and compares what each read gave. At the end of a line it has
the plain reader take everything written, which must leave the same
plaintext and fail or not as the reads did (for the streams short enough
that a byte at a time is quick).
-/
def netRecordCheck (path : String) (minAgree : Nat) : IO UInt32 := do
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  let mut agree := 0
  let mut reads := 0
  let mut differ := 0
  for l in lines do
    let mut s : NetRecord.St Nat := NetRecord.start 0
    let mut handed := 0
    let mut inbox : List UInt8 := []
    let mut written : Array UInt8 := #[]
    let mut bad : Option String := none
    let mut nreads := 0
    for op in (l.splitOn " ").filter (· != "") do
      if bad.isSome then break
      if op.startsWith "w:" then
        match unhexOrNone (op.drop 2) with
        | some bs => inbox := inbox ++ bs; written := written ++ bs.toArray
        | none => bad := some s!"unreadable {op.take 40}"
      else if op.startsWith "r:" then
        match (op.drop 2).splitOn "=" with
        | [size, theirs] =>
          let (g, s', h', inbox') := NetRecord.read recordOpen size.toNat! s handed inbox
          let mine := match g with
            | .bytes bs => if bs.isEmpty then "-" else hexOf bs
            | .again => "again"
            | .error => "error"
          s := s'; handed := h'; inbox := inbox'
          nreads := nreads + 1
          if mine != theirs then
            bad := some s!"read {nreads} of {size}: the stream gave {theirs.take 60}, the model {mine.take 60}"
        | _ => bad := some s!"unreadable {op.take 40}"
      else bad := some s!"unreadable {op.take 40}"
    if bad.isNone && !s.failed && handed != s.out.length then
      bad := some "plaintext was opened and not given"
    -- a byte at a time is slow for a long record; `read_spec` says it is the same
    if bad.isNone && written.size < 5000 then
      let (p, _) := NetRecord.parse recordOpen (NetRecord.start 0) written.toList
      if p.failed != s.failed || p.out != s.out then
        bad := some "the reads and a byte at a time end differently"
    match bad with
    | some why => differ := differ + 1; IO.println s!"DIFFER {why}\n  {l.take 200}"
    | none => agree := agree + 1; reads := reads + nreads
  IO.println s!"{lines.size} streams: {agree} read as the model reads them, in {reads} reads; {differ} differ"
  if differ != 0 then return 1
  if agree < minAgree then
    IO.eprintln s!"only {agree} agree, fewer than the {minAgree} expected"
    return 1
  return 0

/-- The three listeners of `lean/difftest/nethandshake.C`: one with no
authenticator, one with a shared secret, and one whose sessions do what the
first byte of a token says. -/
def handshakeReg (kind : Nat) : NetHandshake.Reg Unit :=
  if kind == 0 then
    { auth := false, version := NetHandshake.plainVersion, names := false, mech := [],
      maxToken := 0, step := fun _ _ => (.reject, [], ()) }
  else if kind == 1 then
    { auth := true, version := 0x00010001, names := false, mech := "shared-secret".toUTF8.toList,
      maxToken := 4096,
      step := fun _ tok =>
        (if NetHandshake.secretsMatch tok "s3cret!".toUTF8.toList then .accept else .reject, [], ()) }
  else
    { auth := true, version := 0x00010002, names := true, mech := "lean".toUTF8.toList,
      maxToken := 48,
      step := fun _ tok =>
        match tok with
        | 65 :: rest => (.accept, rest, ())
        | 67 :: rest => (.cont, rest, ())
        | _ => (.reject, [], ()) }

/--
Has the model's handshake take the packets the group `LeanNetHandshake` sent
each connection (`lean/difftest/nethandshake.C`), a packet at a time and each
with as many calls of the handler as it takes, and compares what it sends
back and how it ends with what the listener did. Nothing was sent to a
connection once it was served, so the model stops there too. It also has
the plain reader take the same bytes put end to end, which `feed_start`
proves is the same.
-/
def netHandshakeCheck (path : String) (minAgree : Nat) : IO UInt32 := do
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  let mut served := 0
  let mut dropped := 0
  let mut waiting := 0
  let mut differ := 0
  let mut exchanges := 0
  for l in lines do
    if l.startsWith "x " then
      -- the client's half: the model's client and listener make the exchange
      match (l.drop 2).splitOn " | " with
      | [spec, theirEnd, theirServed] =>
        let ws := spec.splitOn " "
        let r := handshakeReg (ws.headD "").toNat!
        let client : Option (NetHandshake.Client Nat) := match ws with
          | [_, "secret", sec] => (unhexOrNone sec).map fun sec =>
            { version := 0x00010001, names := false, mech := "shared-secret".toUTF8.toList,
              maxToken := 65536, next := fun i _ => (sec, i) }
          | [_, mech, most, toks] =>
            ((if toks == "-" then [] else toks.splitOn ",").mapM unhexOrNone).map fun toks =>
            { version := 0x00010002, names := true, mech := mech.toUTF8.toList,
              maxToken := most.toNat!, next := fun i _ => (toks.getD i [], i + 1) }
          | _ => none
        match client with
        | none => differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
        | some c =>
          let (e, s) := NetHandshake.exchange r c NetHandshake.maxRounds (NetHandshake.start ()) 0
            c.opening 0 []
          let myEnd := match e with
            | .accepted t => s!"accepted {if t.isEmpty then "-" else hexOf t}"
            | .refused => "refused"
          let myServed := if s.phase == .served then "served" else "unserved"
          if myEnd == theirEnd && myServed == theirServed then exchanges := exchanges + 1
          else
            differ := differ + 1
            IO.println s!"DIFFER {l}\n  the model: {myEnd} | {myServed}"
      | _ => differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
      continue
    match l.splitOn " | " with
    | [kind, packets, answers, theirs] =>
      let some ps := ((packets.splitOn " ").filter (· != "")).mapM unhexOrNone
        | differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
      let r := handshakeReg kind.toNat!
      let mut c : NetHandshake.St Unit × List UInt8 := (NetHandshake.start (), [])
      let mut sent : List UInt8 := []
      for p in ps do
        if c.1.phase != .served then
          c := NetHandshake.feed r c p
          sent := sent ++ p
      let show_ (c : NetHandshake.St Unit × List UInt8) : String :=
        let out := if c.1.out.isEmpty then "-" else hexOf (NetHandshake.wire c.1.out)
        let how := match c.1.phase with
          | .served => s!"served {c.2.length}"
          | .dropped => "dropped"
          | _ => "waiting"
        s!"{out} | {how}"
      let mine := show_ c
      let plain := show_ (NetHandshake.parse r (NetHandshake.start ()) sent)
      if mine != s!"{answers} | {theirs}" then
        differ := differ + 1
        IO.println s!"DIFFER {kind} | {packets}\n  the listener: {answers} | {theirs}\n  the model: {mine}"
      else if plain != mine then
        differ := differ + 1
        IO.println s!"DIFFER {kind} | {packets}\n  a packet at a time: {mine}\n  a byte at a time: {plain}"
      else if theirs.startsWith "served" then served := served + 1
      else if theirs == "dropped" then dropped := dropped + 1
      else waiting := waiting + 1
    | _ => differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
  IO.println s!"{lines.size - exchanges} connections: {served} served, {dropped} dropped and {waiting} left waiting as the model has them, with the same answers; {exchanges} sessions opened by the client's half end the same way for both; {differ} differ"
  if differ != 0 then return 1
  if served + dropped + waiting + exchanges < minAgree then
    IO.eprintln s!"only {served + dropped + waiting + exchanges} agree, fewer than the {minAgree} expected"
    return 1
  return 0


mutual
/-- A value as `lean/difftest/blockcodec.C` writes it. -/
partial def parseBcVal : List String → Option (BlockCodec.V × List String)
  | "U" :: rest => some (.unit, rest)
  | "P" :: bs :: rest => (unhexOrNone bs).map fun bs => (.prim bs, rest)
  | "(" :: "C" :: c :: rest => do
    let (v, rest) ← parseBcVal rest
    match rest with
    | ")" :: rest => some (.con (← c.toNat?) v, rest)
    | _ => none
  | "(" :: "R" :: rest => do
    let (vs, rest) ← parseBcVals rest
    some (.tup (vs.foldr .cons .nil), rest)
  | "(" :: "A" :: rest => do
    let (vs, rest) ← parseBcVals rest
    some (.arr (vs.foldr .cons .nil), rest)
  | _ => none
partial def parseBcVals : List String → Option (List BlockCodec.V × List String)
  | [] => none
  | ")" :: rest => some ([], rest)
  | toks => do
    let (v, rest) ← parseBcVal toks
    let (vs, rest) ← parseBcVals rest
    some (v :: vs, rest)
end

mutual
/-- Whether two values are the same. -/
def bcSame : BlockCodec.V → BlockCodec.V → Bool
  | .unit, .unit => true
  | .prim a, .prim b => a == b
  | .arr a, .arr b => bcSameAll a b
  | .tup a, .tup b => bcSameAll a b
  | .con c a, .con d b => c == d && bcSame a b
  | _, _ => false
def bcSameAll : BlockCodec.Vs → BlockCodec.Vs → Bool
  | .nil, .nil => true
  | .cons a as, .cons b bs => bcSame a b && bcSameAll as bs
  | _, _ => false
end

mutual
/-- Where a value of a type that is sent is kept in memory, for its size. -/
def bcLayout : BlockCodec.Ty → Layout.LTy
  | .unit => .unit
  | .prim k => .prim (Nat.log2 k)
  | .arr _ => .ptr
  | .tup ts => .record (bcLayouts ts)
  | .var ts => .variant (bcLayouts ts)
def bcLayouts : BlockCodec.Tys → Layout.LTys
  | .nil => .nil
  | .cons t ts => .cons (bcLayout t) (bcLayouts ts)
end

/--
Has the model write each value and read each run of bytes the group
`LeanBlockCodec` wrote (`lean/difftest/blockcodec.C`), and compares what it
gets with what compiled code got.
-/
def blockCodecCheck (path : String) (minAgree : Nat) : IO UInt32 := do
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  let mut limit := 0
  let mut written := 0
  let mut readWhole := 0
  let mut readNone := 0
  let mut differ := 0
  for l in lines do
    let maxLen (e : BlockCodec.Ty) : Nat := limit / max (Layout.size (bcLayout e)) 1
    match l.splitOn " " with
    | ["limit", n] => limit := n.toNat!
    | "w" :: rest =>
      match parseBcTy rest with
      | some (t, "|" :: rest) =>
        match parseBcVal rest with
        | some (v, ["|", hex]) =>
          let mine := BlockCodec.enc v
          if some mine == unhexOrNone hex then written := written + 1
          else differ := differ + 1; IO.println s!"DIFFER (the model writes {hexOf mine}) {l}"
          -- and the model reads its own bytes back, where the theorem says it does
          let back := match BlockCodec.dec maxLen t mine with
            | some (v', []) => bcSame v v'
            | _ => false
          if BlockCodec.V.has maxLen v t && !back then
            differ := differ + 1; IO.println s!"DIFFER (the model does not read it back) {l}"
        | _ => differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
      | _ => differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
    | "r" :: rest =>
      match parseBcTy rest with
      | some (t, "|" :: hex :: "|" :: theirs) =>
        match unhexOrNone hex with
        | some inp =>
          let mine := match BlockCodec.dec maxLen t inp with
            | some (v, left) =>
              let out := BlockCodec.enc v
              ["whole", toString (inp.length - left.length), if out.isEmpty then "-" else hexOf out]
            | none => ["none"]
          let theirs := if theirs == ["short"] || theirs == ["refused"] then ["none"] else theirs
          if mine == theirs then
            if mine == ["none"] then readNone := readNone + 1 else readWhole := readWhole + 1
          else differ := differ + 1; IO.println s!"DIFFER (the model: {mine}) {l}"
        | none => differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
      | _ => differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
    | _ => differ := differ + 1; IO.println s!"DIFFER unreadable: {l.take 100}"
  IO.println s!"{written} values written as the model writes them; {readWhole + readNone} reads: {readWhole} of a value and {readNone} of none, as the model reads them; {differ} differ"
  if differ != 0 then return 1
  if written + readWhole + readNone < minAgree then
    IO.eprintln s!"only {written + readWhole + readNone} agree, fewer than the {minAgree} expected"
    return 1
  return 0

/--
Whether what the type check alone says of a line (`typeCheckLine`, which is
what the library answers) is what the comparison says of it: the same reason
where it is outside the model, a difference of type where the check gives
another type or none, and no difference of type where it gives the
compiler's.
-/
def verdictFits : TypeVerdict → Outcome → Bool
  | .typed, .differ why => !(why.startsWith "the compiler typed it" || why.startsWith "the compiler's type is")
  | .typed, _ => true
  | .mistyped _, .differ why => why.startsWith "the compiler's type is"
  | .untyped, .differ why => why.startsWith "the compiler typed it"
  | .outside w, .outside w' => w == w'
  | _, _ => false

/--
`--types`: the verdict of the type check on each line, one a line, as the
library gives it to the exporter. With `--against FILE`, the verdicts are not
written: each has to be the line of `FILE` at the same place (what the
exporter wrote with the library linked in), and has to fit what the
comparison says of the expression.
-/
def typesMode (path : String) (lines : Array String) (against : Option String) : IO UInt32 := do
  match against with
  | none =>
    for line in lines do
      IO.println (hobbesLeanCheck line)
    return 0
  | some other =>
    let theirs ← IO.FS.lines other
    if theirs.size != lines.size then
      IO.println s!"{path} has {lines.size} expressions and {other} has {theirs.size} verdicts"
      return 1
    let mut counts : Std.HashMap String Nat := {}
    let mut bad := 0
    for (line, their) in lines.zip theirs do
      let v := typeCheckLine line
      let kind := (v.show.splitOn " ").headD ""
      counts := counts.insert kind (counts.getD kind 0 + 1)
      if v.show != their then
        bad := bad + 1
        IO.println s!"DIFFER  {line.take 200}\n  here:  {v.show}\n  there: {their}"
      match checkLine line with
      | .ok (_, o) =>
        if !verdictFits v o then
          bad := bad + 1
          IO.println s!"DIFFER  {line.take 200}\n  the type check says {v.show}, and the comparison something else"
      | .error why =>
        IO.println s!"cannot read a line of {path}: {why}"
        return 2
    if bad == 0 then
      IO.println s!"{lines.size} verdicts of the type check, the same in the exporter's process and here"
    else
      IO.println s!"{lines.size} verdicts of the type check, {bad} differences"
    for (kind, n) in counts.toArray.qsort (fun a b => a.1 < b.1) do
      IO.println s!"  {n} {kind}"
    return if bad == 0 then 0 else 1

/--
For each frame the group `LeanHogSegment` had `hog`'s receiver read
(`lean/difftest/hogsegment.C`), whether the model reads the same from what
zlib inflates the frame to: for a session's description the two settings,
the number of statements and the statements, and for a segment the lengths
of the transactions and their bytes, or that the frame is refused. And for
each name, whether `groupNameOk` and `statementNameOk` say what
`isValidGroupName` and `checkStatementName` do.
-/
def hogSegmentCheck (path : String) (minAgree : Nat) : IO UInt32 := do
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  let fnv (bs : List UInt8) : UInt64 :=
    bs.foldl (fun h b => (h ^^^ b.toUInt64) * 1099511628211) 14695981039346656037
  -- (hex digits two at a time, in a loop: a buffer can be long)
  let digit (c : Char) : Nat := if c.isDigit then c.toNat - 48 else c.toNat - 87
  let hexBytes (t : String) : List UInt8 :=
    (t.foldl (fun (acc, hi) c => match hi with
      | none => (acc, some (digit c))
      | some h => (UInt8.ofNat (h * 16 + digit c) :: acc, none)) (([] : List UInt8), (none : Option Nat))).1.reverse
  let buffer (s : String) : Option (List UInt8) :=
    if s == "-" then some []
    else (s.splitOn ".").foldlM (fun acc t =>
      if t.startsWith "z" then (t.drop 1).toNat?.map (fun n => acc ++ List.replicate n 0)
      else if t.startsWith "y" then (t.drop 1).toNat?.map (fun n => acc ++ List.replicate n 255)
      else some (acc ++ hexBytes t)) []
  let buffers (s : String) : Option (List (List UInt8)) :=
    if s == "!" then some [] else (s.splitOn ",").mapM buffer
  let sizedB (b : List UInt8) : List UInt8 := TypeCodec.toLE 8 b.length ++ b
  let putStmt (x : HogSegment.Stmt) : List UInt8 :=
    sizedB x.name ++ TypeCodec.toLE 8 x.flags ++ sizedB x.fmtstr ++ sizedB x.file ++
      TypeCodec.toLE 4 x.line ++ TypeCodec.toLE 4 x.id ++ sizedB x.type
  let mut names := 0
  let mut inits := 0
  let mut segs := 0
  let mut refused := 0
  let mut handed := 0
  let mut differ := 0
  for l in lines do
    -- whether the line agrees, and the transactions handed on
    let got : Option (Bool × Nat) :=
      match l.splitOn " " with
      | ["group", g, r] => do some (HogSegment.groupNameOk (← unhexOrNone g) == (r == "1"), 0)
      | ["name", n, r] => do some (HogSegment.statementNameOk (← unhexOrNone n) == (r == "1"), 0)
      | "init" :: limit :: bs :: rest => do
        match HogSegment.initMessage (← limit.toNat?) (← buffers bs), rest with
        | none, ["refused"] => some (true, 0)
        | some (qos, cm, xs), ["ok", q, c, n, h] =>
          some ((q == "-" || q == toString qos) && (c == "-" || c == toString cm) &&
            n == toString xs.length && h == toString (fnv (xs.flatMap putStmt)).toNat, 0)
        | _, _ => some (false, 0)
      | "seg" :: limit :: bs :: rest => do
        match (HogSegment.segment (← limit.toNat?) (← buffers bs)).2, rest with
        | none, ["refused"] => some (true, 0)
        | some (txn, lens, _), ["ok", h, ls] =>
          some (h == toString (fnv txn).toNat &&
            ls == (if lens.isEmpty then "-" else ",".intercalate (lens.map toString)), lens.length)
        | _, _ => some (false, 0)
      | _ => none
    match got with
    | some (true, n) =>
      handed := handed + n
      if l.endsWith " refused" then refused := refused + 1
      else if l.startsWith "init" then inits := inits + 1
      else if l.startsWith "seg" then segs := segs + 1
      else names := names + 1
    | _ => differ := differ + 1; IO.println s!"DIFFER {l.take 200}"
  IO.println s!"{names + inits + segs + refused + differ} names and frames read by hog: {names} names, {inits} descriptions and {segs} segments read ({handed} transactions) and {refused} frames refused the same, {differ} differ"
  if differ != 0 then return 1
  if names + inits + segs + refused < minAgree then
    IO.eprintln s!"only {names + inits + segs + refused} agree, fewer than the {minAgree} expected"
    return 1
  return 0

/--
For each batch the group `LeanCSeriesCoder` had the coder of compressed
series write and read back (`lean/difftest/cseriescoder.C`), whether the
model's encoder puts the bits that are stored, and leaves the range and the
count of bits owed that are stored with them, and whether the model's
decoder takes as many bits and gives the symbols that the reader gave: from
the bits as they were stored, and with a bit flipped or the bits cut short.
-/
def cSeriesCoderCheck (path : String) (minAgree : Nat) : IO UInt32 := do
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  let digit (c : Char) : Nat := if c.isDigit then c.toNat - 48 else c.toNat - 87
  let hexBytes (t : String) : Array Nat :=
    if t == "-" then #[] else
    (t.foldl (fun (acc, hi) c => match hi with
      | none => (acc, some (digit c))
      | some h => (acc.push (h * 16 + digit c), none)) ((#[] : Array Nat), (none : Option Nat))).1
  let stream (a : Array Bool) : Nat → Bool := fun i => if h : i < a.size then a[i] else i == a.size
  -- (some hundreds of symbols at a time: the model's functions are not loops)
  let encodeAll (nsym : Nat) (syms : Array Nat) : Array Bool × CSeries.Enc := Id.run do
    let mut e := CSeries.start
    let mut m := CSeries.blank nsym
    let mut out : Array Bool := #[]
    for k in [0:syms.size / 500 + 1] do
      let (o, e', m') := CSeries.encSyms (CSeries.dmodel0 nsym) m e (syms.extract (k * 500) (k * 500 + 500)).toList
      out := out ++ o.toArray
      e := e'
      m := m'
    return (out, e)
  let decodeAll (nsym count : Nat) (a : Array Bool) : Array Nat × Option Nat := Id.run do
    let bits := stream a
    let mut d := CSeries.reset bits
    let mut p := 16
    let mut m := CSeries.blank nsym
    let mut out : Array Nat := #[]
    for k in [0:count / 500 + 1] do
      match CSeries.decSyms (CSeries.dmodel0 nsym) (min 500 (count - k * 500)) m d bits p with
      | (cs, some (d', p', m')) => out := out ++ cs.toArray; d := d'; p := p'; m := m'
      | (cs, none) => return (out ++ cs.toArray, none)
    return (out, some p)
  let read (nsym count : Nat) (a : Array Bool) (rest : List String) : Bool :=
    match decodeAll nsym count a, rest with
    | (cs, some p), [n, d] => n == toString p && hexBytes d == cs
    | (cs, none), [_, d, "refused"] => hexBytes d == cs
    | _, _ => false
  let mut cur : Nat × Nat × Array Bool := (0, 0, #[])
  let mut written := 0
  let mut changed := 0
  let mut symbols := 0
  let mut differ := 0
  for l in lines do
    let got : Option (Bool × (Nat × Nat × Array Bool)) :=
      match l.splitOn " " with
      | "S" :: nsym :: fl :: low :: high :: roll :: nbits :: syms :: bs :: rest => do
        let nsym ← nsym.toNat?
        let nbits ← nbits.toNat?
        let syms := hexBytes syms
        let bytes := hexBytes bs
        let stored := (Array.range nbits).map (fun i => (bytes[i / 8]! >>> (i % 8)) % 2 == 1)
        let (o, e) := encodeAll nsym syms
        let o := if fl == "1" then o ++ (CSeries.flush e).toArray else o
        some (o == stored && low == toString e.1.low.toNat && high == toString e.1.high.toNat &&
          roll == toString (if fl == "1" then 0 else e.2) && read nsym syms.size stored rest,
          (nsym, syms.size, stored))
      | "H" :: "F" :: place :: rest => do
        some (read cur.1 cur.2.1 (cur.2.2.modify (← place.toNat?) (fun b => !b)) rest, cur)
      | "H" :: "C" :: len :: rest => do
        some (read cur.1 cur.2.1 (cur.2.2.extract 0 (← len.toNat?)) rest, cur)
      | _ => none
    match got with
    | some (true, c) =>
      if l.startsWith "S" then written := written + 1; symbols := symbols + c.2.1
      else changed := changed + 1
      cur := c
    | _ => differ := differ + 1; IO.println s!"DIFFER {l.take 200}"
  IO.println s!"{written + changed + differ} batches of the compressed series coder: {written} written ({symbols} symbols) with the model's bits and state, and read as the model reads them, {changed} read the same with a bit flipped or the bits cut short, {differ} differ"
  if differ != 0 then return 1
  if written + changed < minAgree then
    IO.eprintln s!"only {written + changed} agree, fewer than the {minAgree} expected"
    return 1
  return 0

/-- A refusal as `lean/difftest/cseriesbits.C` writes it (the last three are
the model's own marks, which no reader writes). -/
def showCSeriesRefused : CSeriesBits.Refused → String
  | .data off sz => s!"refused data {off} {sz}"
  | .unaligned off => s!"refused unaligned {off}"
  | .cycle => "refused cycle"
  | .position => "refused position"
  | .encoder => "refused encoder"
  | .arrayLength n l => s!"refused length {n} {l}"
  | .notData off => s!"refused notdata {off}"
  | .node off => s!"refused node {off}"
  | .outside seg i => s!"model: bit {i} of the segment at {seg}"
  | .noBatch => "model: no batch"
  | .fuel => "model: out of steps"

/-- So many bits read by the model's reader, each added to a hash as the
harness adds it. -/
def cseriesTake (fb : Array UInt8) : Nat → CSeriesBits.RState → UInt64 →
    Except CSeriesBits.Refused (CSeriesBits.RState × UInt64)
  | 0, s, h => .ok (s, h)
  | k + 1, s, h =>
    match CSeriesBits.getbit fb s with
    | .error e => .error e
    | .ok (bit, s') => cseriesTake fb k s' (h * 1099511628211 + (if bit then 2 else 1))

/-- What the model's bit reader makes of the batch at `ref`, read as far as
the mode says, written as `lean/difftest/cseriesbits.C` writes it. -/
def cseriesBits (fb : Array UInt8) (ref mode : Nat) : Except CSeriesBits.Refused String := do
  let s ← CSeriesBits.reset fb (← CSeriesBits.mapBatch fb ref)
  let s0 ← CSeriesBits.bitLimit fb s
  let target := if mode == 0 then 16 else if mode == 2 then s0.limit + 40 else max 16 (s0.bitsPut / 2)
  let (s1, h) ← cseriesTake fb (target - 16) s0 14695981039346656037
  let (s1, h) ← if mode == 3 then cseriesTake fb 33000 (CSeriesBits.finish s1) h else pure (s1, h)
  let head := s!"ok {s.value} {s0.bitsPut} {s0.limit} {s1.bitsRead} {h} {s1.bitIndex} {s1.segEnd}"
  if mode == 3 then return head
  let (past, s2) ← CSeriesBits.pastEnd fb s1
  let (left, s3) ← CSeriesBits.bitsLeft fb false s2
  let mut taken := ""
  let mut caps := ""
  let mut st := s3
  for n in [0, 1, left, left + 1, left + 2, 1000000, 1000001, (left + 1) * 49152, (left + 1) * 49152 + 1,
      2 ^ 63, 2 ^ 64 - 1] do
    match CSeriesBits.checkedArrayLength fb n st with
    | .ok s' => taken := taken ++ "1"; st := s'
    | .error (.arrayLength _ _) => taken := taken ++ "0"
    | .error e => throw e
    let (c, s') ← CSeriesBits.arrayCapacity fb n st
    caps := caps ++ s!",{c}"
    st := s'
  return s!"{head} {if past then 1 else 0} {left} {taken}{caps}"

/-- The values the model's reader of a series of `unit` gives, up to so
many, and how it ends. -/
def cseriesVals (fb : Array UInt8) : Nat → CSeriesBits.CState → Nat → String
  | 0, _, n => s!"vals {n} more"
  | k + 1, c, n =>
    match CSeriesBits.seriesNext fb 4 (c.queue.length + 2) c with
    | .error e => s!"vals {n} {showCSeriesRefused e}"
    | .ok (false, _) => s!"vals {n} end"
    | .ok (true, c') => cseriesVals fb k c' (n + 1)

/--
Has the model's readers of a compressed series read each file the group
`LeanCSeriesBits` wrote (`lean/difftest/cseriesbits.C`), cut and with the
word each case changes: the nodes and counts a reader of the series walks,
the bits a bit reader takes from a batch with its limit and its answers on
array lengths, and what a writer that is to go on from the series is left
with. Each has to be what the reader itself did, refusals included.
-/
def cSeriesBitsCheck (path : String) (minAgree : Nat) : IO UInt32 := do
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  let mut images : Std.HashMap String (Array UInt8) := {}
  let mut key := ""
  let mut fb : Array UInt8 := #[]
  let mut same : Std.HashMap String Nat := {}
  let mut refused := 0
  let mut differ := 0
  for l in lines do
    match l.splitOn " = ", (l.splitOn " = ").head!.splitOn " " with
    | _, ["image", id, hex] =>
      match unhex hex with
      | some bs => images := images.insert id bs.toArray
      | none => IO.println s!"DIFFER unreadable image {id}"; differ := differ + 1
    | [_, theirs], "case" :: id :: cut :: off :: v :: kind :: args =>
      if key != s!"{id} {cut} {off} {v}" then
        let base := images[id]?.getD #[]
        let at' := off.toNat?.getD 0
        let v' := v.toNat?.getD 0
        fb := (base.extract 0 at' ++ (Array.range 8).map (fun i => UInt8.ofNat (v' / 256 ^ i % 256)) ++
          base.extract (at' + 8) base.size).extract 0 (cut.toNat?.getD 0)
        key := s!"{id} {cut} {off} {v}"
      let mine := match kind, args.map (·.toNat?.getD 0) with
        | "series", [pos, most] =>
          match CSeriesBits.openSeries fb 4 pos with
          | .error e => s!"vals 0 {showCSeriesRefused e}"
          | .ok c => cseriesVals fb most c 0
        | "bits", [ref, mode] =>
          match cseriesBits fb ref mode with
          | .error e => showCSeriesRefused e
          | .ok s => s
        | "writer", [pos] =>
          match CSeriesBits.openWriter fb (TypeCodec.fromLE (fb.extract pos (pos + 8)).toList) with
          | .error e => showCSeriesRefused e
          | .ok .fresh => "fresh"
          | .ok (.found node batch tail scratch fb') =>
            let h := (fb'.extract tail (tail + 4088)).foldl
              (fun (h : UInt64) x => h * 1099511628211 + x.toUInt64 + 1) 14695981039346656037
            s!"ok {node} {batch} {tail} {scratch} {h}"
        | _, _ => "?"
      if mine != theirs then
        differ := differ + 1
        IO.println s!"DIFFER {l.take 300}\n  the model: {mine.take 300}"
      else if (mine.splitOn "refused").length > 1 then refused := refused + 1
      else same := same.insert kind (same.getD kind 0 + 1)
    | _, _ => IO.println s!"DIFFER unreadable: {l.take 100}"; differ := differ + 1
  let agree := refused + same.fold (fun n _ k => n + k) 0
  IO.println s!"{agree + differ} readings of a compressed series: {same.getD "series" 0} series walked, {same.getD "bits" 0} batches' bits read and {same.getD "writer" 0} writers left the same, {refused} refused for the same reason, {differ} differ"
  if differ != 0 then return 1
  if agree < minAgree then
    IO.eprintln s!"only {agree} agree, fewer than the {minAgree} expected"
    return 1
  return 0

/--
For each request the group `LeanHttpRequest` sent the HTTP server
(`lean/difftest/httprequest.C`), whether the model reads the same from the
same pieces, and from the bytes in one piece: that the server is still
reading, that it closed the connection with no answer, that it answered 401,
or the method, document, headers and body of the request the handler got;
and whether the authenticator was asked.
-/
def httpRequestCheck (path : String) (minAgree : Nat) : IO UInt32 := do
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  let digit (c : Char) : Nat := if c.isDigit then c.toNat - 48 else c.toNat - 87
  let hexBytes (t : String) : List UInt8 :=
    if t == "-" then [] else
    (t.foldl (fun (acc, hi) c => match hi with
      | none => (acc, some (digit c))
      | some h => (UInt8.ofNat (h * 16 + digit c) :: acc, none)) (([] : List UInt8), (none : Option Nat))).1.reverse
  let hexDigit (n : Nat) : Char := Char.ofNat (if n < 10 then 48 + n else 87 + n)
  let hexOf (bs : List UInt8) : String :=
    String.mk (bs.flatMap (fun b => [hexDigit (b.toNat / 16), hexDigit (b.toNat % 16)]))
  let orDash (t : String) : String := if t.isEmpty then "-" else t
  let pieces (cuts : String) (bs : List UInt8) : List (List UInt8) :=
    if cuts == "-" then [] else
    ((cuts.splitOn ",").foldl (fun (acc, rest) n =>
      (rest.take n.toNat! :: acc, rest.drop n.toNat!)) (([] : List (List UInt8)), bs)).1.reverse
  let shown (k : HttpRequest.Conn) : String :=
    match k with
    | .reading _ => "W"
    | .closed (.refused _) => "R"
    | .closed .unauthorized => "U"
    | .closed (.handled r) =>
      -- (the handler walks the headers in the order of the map)
      let hs := r.headers.toArray.qsort (fun a b => a.1 < b.1)
      s!"H {orDash (hexOf r.method)} {orDash (hexOf r.document)} {orDash (",".intercalate (hs.toList.map (fun h => hexOf h.1 ++ ":" ++ hexOf h.2)))} {orDash (hexOf r.data)}"
  let mut waiting := 0
  let mut refused := 0
  let mut unauthorized := 0
  let mut handled := 0
  let mut differ := 0
  for l in lines do
    let agree : Bool :=
      match l.splitOn " " with
      | who :: limit :: bytes :: cuts :: asked :: result =>
        let cfg : HttpRequest.Config :=
          { bodyLimit := limit.toNat!,
            auth := if who == "a" then
              some (fun r => HttpRequest.sharedSecret "X-Key".toUTF8.toList "s3cret".toUTF8.toList r.headers)
              else none }
        let bs := hexBytes bytes
        let k := HttpRequest.readChunks cfg HttpRequest.start (pieces cuts bs)
        shown k == " ".intercalate result && shown (HttpRequest.feed cfg HttpRequest.start bs) == shown k &&
          asked == (if who == "a" && k.asked then "1" else "0")
      | _ => false
    if !agree then differ := differ + 1; IO.println s!"DIFFER {l.take 300}"
    else if l.endsWith " W" then waiting := waiting + 1
    else if l.endsWith " R" then refused := refused + 1
    else if l.endsWith " U" then unauthorized := unauthorized + 1
    else handled := handled + 1
  IO.println s!"{lines.size} requests sent to the HTTP server: {handled} given to the handler, {unauthorized} answered 401, {refused} refused and {waiting} still being read the same, {differ} differ"
  if differ != 0 then return 1
  if handled + unauthorized + refused + waiting < minAgree then
    IO.eprintln s!"only {handled + unauthorized + refused + waiting} agree, fewer than the {minAgree} expected"
    return 1
  return 0

def main (args : List String) : IO UInt32 := do
  let verbose := args.contains "--verbose"
  let expectDiffer := args.contains "--expect-differ"
  let minAgree := flagValue "--min-agree" args
  if args.head? == some "--resolutions" then
    let some path := args[1]?
      | IO.eprintln "usage: difftest --resolutions FILE [--known FILE] [--verbose] [--min-agree N]"
        return 2
    let known := match args.dropWhile (· != "--known") with
      | _ :: p :: _ => some p
      | _ => none
    return ← resolutions path known verbose minAgree
  if args.head? == some "--typecodec" then
    let some path := args[1]?
      | IO.eprintln "usage: difftest --typecodec FILE [--verbose] [--min-agree N]"
        return 2
    return ← typecodec path verbose minAgree
  if args.head? == some "--exprcodec" then
    let some path := args[1]?
      | IO.eprintln "usage: difftest --exprcodec FILE [--min-agree N]"
        return 2
    return ← exprCodecCheck path minAgree
  if args.head? == some "--fregion" then
    let some path := args[1]?
      | IO.eprintln "usage: difftest --fregion FILE [--verbose] [--min-agree N]"
        return 2
    return ← fregionCheck path verbose minAgree
  if args.head? == some "--fregionvalues" then
    let some path := args[1]?
      | IO.eprintln "usage: difftest --fregionvalues FILE [--min-agree N]"
        return 2
    return ← fregionValuesCheck path minAgree
  if args.head? == some "--netframe" then
    let some path := args[1]?
      | IO.eprintln "usage: difftest --netframe FILE [--min-agree N]"
        return 2
    return ← netframeCheck path minAgree
  if args.head? == some "--match" then
    let some path := args[1]?
      | IO.eprintln "usage: difftest --match FILE [--min-agree N]"
        return 2
    return ← matchCheck path minAgree
  if args.head? == some "--preludeeq" then
    let some path := args[1]?
      | IO.eprintln "usage: difftest --preludeeq FILE [--min-agree N]"
        return 2
    return ← preludeEqCheck path minAgree
  if args.head? == some "--nethandshake" then
    let some path := args[1]?
      | IO.eprintln "usage: difftest --nethandshake FILE [--min-agree N]"
        return 2
    return ← netHandshakeCheck path minAgree
  if args.head? == some "--netrecord" then
    let some path := args[1]?
      | IO.eprintln "usage: difftest --netrecord FILE [--min-agree N]"
        return 2
    return ← netRecordCheck path minAgree
  if args.head? == some "--netreply" then
    let some path := args[1]?
      | IO.eprintln "usage: difftest --netreply FILE [--min-agree N]"
        return 2
    return ← netReplyCheck path minAgree
  if args.head? == some "--rangecut" then
    let some path := args[1]?
      | IO.eprintln "usage: difftest --rangecut FILE [--min-agree N]"
        return 2
    return ← rangeCutCheck path minAgree
  if args.head? == some "--preludetypes-list" then
    for sig in preludeSigs do IO.println sig.expr
    return 0
  if args.head? == some "--preludetypes" then
    let some path := args[1]?
      | IO.eprintln "usage: difftest --preludetypes FILE"
        return 2
    return ← preludeTypesCheck path
  if args.head? == some "--safemarks" then
    let some path := args[1]?
      | IO.eprintln "usage: difftest --safemarks FILE [--unconfirmed LIST] [--verbose]"
        return 2
    return ← safeMarksCheck path (flagString "--unconfirmed" args) verbose
  if args.head? == some "--strlit" then
    let some path := args[1]?
      | IO.eprintln "usage: difftest --strlit FILE [--min-agree N]"
        return 2
    return ← strLitCheck path minAgree
  if args.head? == some "--uncompresslen" then
    let some path := args[1]?
      | IO.eprintln "usage: difftest --uncompresslen FILE [--min-agree N]"
        return 2
    return ← uncompressLenCheck path minAgree
  if args.head? == some "--uncompress" then
    let some path := args[1]?
      | IO.eprintln "usage: difftest --uncompress FILE [--min-agree N]"
        return 2
    return ← uncompressCheck path minAgree
  if args.head? == some "--wwwtext" then
    let some path := args[1]?
      | IO.eprintln "usage: difftest --wwwtext FILE [--min-agree N]"
        return 2
    return ← wwwTextCheck path minAgree
  if args.head? == some "--hogwire" then
    let some path := args[1]?
      | IO.eprintln "usage: difftest --hogwire FILE [--min-agree N]"
        return 2
    return ← hogWireCheck path minAgree
  if args.head? == some "--hogsegment" then
    let some path := args[1]?
      | IO.eprintln "usage: difftest --hogsegment FILE [--min-agree N]"
        return 2
    return ← hogSegmentCheck path minAgree
  if args.head? == some "--cseriescoder" then
    let some path := args[1]?
      | IO.eprintln "usage: difftest --cseriescoder FILE [--min-agree N]"
        return 2
    return ← cSeriesCoderCheck path minAgree
  if args.head? == some "--cseriesbits" then
    let some path := args[1]?
      | IO.eprintln "usage: difftest --cseriesbits FILE [--min-agree N]"
        return 2
    return ← cSeriesBitsCheck path minAgree
  if args.head? == some "--httprequest" then
    let some path := args[1]?
      | IO.eprintln "usage: difftest --httprequest FILE [--min-agree N]"
        return 2
    return ← httpRequestCheck path minAgree
  if args.head? == some "--dfafn" then
    let some path := args[1]?
      | IO.eprintln "usage: difftest --dfafn FILE [--min-agree N]"
        return 2
    return ← dfaFnCheck path minAgree
  if args.head? == some "--epswalk" then
    let some path := args[1]?
      | IO.eprintln "usage: difftest --epswalk FILE [--min-agree N]"
        return 2
    return ← epsWalkCheck path minAgree
  if args.head? == some "--regex" then
    let some path := args[1]?
      | IO.eprintln "usage: difftest --regex FILE [--min-agree N]"
        return 2
    return ← regexCheck path minAgree
  if args.head? == some "--capture" then
    let some path := args[1]?
      | IO.eprintln "usage: difftest --capture FILE [--min-agree N]"
        return 2
    return ← captureCheck path minAgree
  if args.head? == some "--blockcodec" then
    let some path := args[1]?
      | IO.eprintln "usage: difftest --blockcodec FILE [--min-agree N]"
        return 2
    return ← blockCodecCheck path minAgree
  if args.head? == some "--layout" then
    let some path := args[1]?
      | IO.eprintln "usage: difftest --layout FILE [--min-agree N]"
        return 2
    return ← layoutCheck path minAgree
  if args.head? == some "--consrecord" then
    let some path := args[1]?
      | IO.eprintln "usage: difftest --consrecord FILE [--min-agree N]"
        return 2
    return ← consRecordCheck path minAgree
  if args.head? == some "--generate" then
    return ← generate (flagValue "--generate" args) (flagValue "--seed" args)
  let some path := args.head?
    | IO.eprintln "usage: difftest cases.sexp [--verbose] [--min-agree N] [--expect-differ] [--mutate [--min-caught PERCENT]] [--safe-subset [--safe-accepted FILE]]\n       difftest --generate COUNT [--seed N]"
      return 2
  let lines := (← IO.FS.lines path).filter (fun l => !l.trim.isEmpty)
  if args.contains "--types" then
    return ← typesMode path lines (flagString "--against" args)
  if args.contains "--mutate" then
    return ← mutate path lines verbose (flagValue "--min-caught" args)
  if args.contains "--safe-subset" then
    let accepted ← match flagString "--safe-accepted" args with
      | some p => pure (some (← IO.FS.lines p))
      | none => pure none
    return ← safeSubset lines verbose accepted
  let mut agree := 0
  let mut agreeType := 0
  let mut agreeOpen := 0
  let mut differ := 0
  let mut outside : Std.HashMap String Nat := {}
  let mut outsideCount := 0
  for line in lines do
    match checkLine line with
    | .error why =>
      IO.eprintln s!"cannot read a line of {path}: {why}\n  {line}"
      return 2
    | .ok (src, .agree) =>
      agree := agree + 1
      if verbose || expectDiffer then IO.println s!"agree       {src}"
    | .ok (src, .agreeType) =>
      agreeType := agreeType + 1
      if verbose || expectDiffer then IO.println s!"agree(type) {src}"
    | .ok (src, .agreeOpen) =>
      agreeOpen := agreeOpen + 1
      if verbose || expectDiffer then IO.println s!"agree(open) {src}"
    | .ok (src, .outside why) =>
      outsideCount := outsideCount + 1
      outside := outside.insert (reasonKind why) (outside.getD (reasonKind why) 0 + 1)
      if verbose || expectDiffer then IO.println s!"outside     {src}\n              {why}"
    | .ok (src, .differ why) =>
      differ := differ + 1
      if verbose || !expectDiffer then IO.println s!"DIFFER      {src}\n              {why}"
  IO.println s!"{lines.size} expressions"
  IO.println s!"  {agree} agree on type and value"
  IO.println s!"  {agreeType} agree on type (no primitive result to compare)"
  IO.println s!"  {agreeOpen} agree on type (uses names its test binds, so nothing to run)"
  IO.println s!"  {differ} differ"
  IO.println s!"  {outsideCount} outside the model{if outsideCount == 0 then "" else ":"}"
  for (why, n) in outside.toArray.qsort (fun a b => a.2 > b.2 || (a.2 == b.2 && a.1 < b.1)) do
    IO.println s!"    {n}  {why}"
  if expectDiffer then
    -- a list of known disagreements: one that stops disagreeing has to come off the list
    if differ != lines.size then
      IO.println "expected every expression here to differ from the model"
      return 1
    return 0
  if agree + agreeType + agreeOpen < minAgree then
    IO.println s!"expected at least {minAgree} expressions inside the model to agree"
    return 1
  if args.contains "--pinned" then
    if !(← checkPinned lines) then return 1
  return if differ == 0 then 0 else 1
