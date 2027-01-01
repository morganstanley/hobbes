# A formal model of the Hobbes core type system

This directory holds a Lean 4 model of the core of the Hobbes language: its
types, its typing rules, how its terms evaluate, and a proof that the typing
rules are sound for that evaluation.

Every proof here is checked by Lean: `lake build` succeeds with no `sorry`,
and the theorems rest only on Lean's three standard axioms (`propext`,
`Classical.choice`, `Quot.sound`).

The model is also checked against the compiler. For every expression in the
test suite that the model covers, the model's rules give the type the
compiler gave, and the model's evaluation gives the value the compiled code
returned. See [Checking the compiler against the model](#checking-the-compiler-against-the-model).

## Checking it

```bash
# install elan (the Lean toolchain manager); on Ubuntu 24.04:
sudo apt-get install -y elan

cd lean
lake build
```

`lean-toolchain` pins the Lean version, and `elan` fetches it on first use.
The model uses only the Lean core library, so there is nothing else to
download. `lake build` prints nothing but progress when every proof checks.

## What is proved

About the calculus (`HobbesCore/Soundness.lean`):

| Theorem | Statement |
|---|---|
| `progress` | A closed, well-typed term, with a store that agrees with its typing, is a value, or takes a step, or fails in one of the ways `Fault` lists. |
| `preservation` | A step leaves a term's type unchanged, and leaves a store that agrees with its typing, which may have grown by the arrays, records and variants the step made. |
| `type_safety` | However long a closed, well-typed program runs, starting with an empty store, it is a value, or takes another step, or fails in one of the ways `Fault` lists. |

Arrays and records can be written to, and Hobbes passes them and variants
around by reference. So they live in a store, and a term refers to one by its
address. A store agrees with its typing (`StoreOk`) when every array cell
that has been written holds a value of the array's element type, every
fixed-length array has as many cells as its type says, every record
has a member of the right type for each member of its type, and every variant
a payload of its constructor's type; that is what keeps a read well typed
after any number of writes through any number of references.

A record, a variant or a fixed-length array that is stored in an array, a
record or a variant is stored by value (`CopyAll` in `HobbesCore/Semantics.lean`). Two more theorems
are about that:

| Theorem | Statement |
|---|---|
| `CopyAll.typed` | Storing values of the cells' types leaves cells of those types, and a store that agrees with its typing. |
| `copyAll_total` | Values of the cells' types can always be stored: a copy goes no deeper than the types do. |

The type system does not rule out every failure, and the theorems name the
ones it leaves (`Fault` in `HobbesCore/Semantics.lean`):

- reading or writing an array at an index it does not have. Hobbes compares
  the index with the length of the array and stops with an error, unless the
  compiler was told to leave the comparison out (`cc::checkArrayBounds`);
  then the compiled code reads or writes memory that is not the array's;
- reading an element of a new array before anything was written to it, which
  Hobbes does not check: `newArray` hands back memory as it finds it;
- asking for an array of negative length, which Hobbes stops with an error;
- making an array of 2^63 elements, by putting one more in front of an array
  of 2^63 - 1. No machine has the memory, and the length would not be a
  `long`; the model stops there with an error, as it does where an allocation
  fails. So every array of a store has a length that is a `long`
  (`StoreOk.arr_lt`). Without that, the functions that add lengths up are
  wrong in the model: `concat` of two rows of 2^63 + 5 elements, whose
  lengths wrap to a sum of 10, would return ten cells with nothing written.
  With it, a sum of lengths that is not a `long` is one `concat` finds as it
  adds them (`addArrayLengths`), and `newArray` stops with an error
  (`concat_FillsOwn`);
- an operator that has no result at its arguments: dividing an integer by
  zero, or the least integer of a type by -1, and shifting by a distance that
  is negative or not less than the width of the type. Hobbes compares the
  arguments first and stops with an error. (A compiler told to leave the
  comparison out, with `cc::checkArithmetic(false)`, is not what the model
  describes: its code is undefined there.)

Each failure has a kind (`FaultKind`): Hobbes stops the program with an
error, or the program reads or writes outside an array, or reads what was
never written. An index is marked as
checked or unchecked (`Bounds`), and the two differ only in the kind of
failure an index outside the array is.

About checked indexes (`HobbesCore/BoundsChecked.lean`):

| Theorem | Statement |
|---|---|
| `checked_never_outOfBounds` | However long a program whose indexes are all checked runs, starting with an empty store, it is never about to read or write an array at an index the array does not have. This holds of every such program, typed or not. A program with an `unsafeSetLength` in it is not one of these: the model has that function (`Term.acut`), which makes an array its first `n` elements when it has that many, and for any other `n` leaves an array that says it has elements that are not its memory (`Fault.cutLength`). |
| `checked_type_safety` | A closed, well-typed program whose indexes are all checked is a value, or takes another step, or fails in one of the other ways: Hobbes stops it with an error, or it reads what was never written. |
| `checked_fails_only_with_an_error_or_unwritten` | So such a program fails in two ways only: Hobbes stops it with an error (an index outside an array, an array of negative length, a division or a shift that has no result), or it reads what was never written. |

About the safe subset (`HobbesCore/Safe.lean`). `option Safe` withholds the
functions that hand a program memory or let it reach memory that is not its
own. The model has three of them: an index that is not compared with its
array's length; `unsafeSetLength`, which writes a length and compares it with
nothing; and `newArray` and `newPrim`, which hand back memory with nothing
written to it. A term with none of them is safe (`Term.safe`). `newArrayZ`
and `newPrimZ` at a primitive element type (`anewz`, `fnewz`) are not among
them: each cell of what they make holds the zero of its type, so nothing of
it is unwritten, and a program that allocates with them in its own code is
in the subset ([below](#zeroed-allocations)).

| Theorem | Statement |
|---|---|
| `allocFree_never_unwritten` | However long a program with no `newArray` and no `newPrim` in it runs, starting with an empty store, it is never about to read a member that was not written: every array, record and variant it makes, it makes by writing every member. This holds of every such program, typed or not. |
| `safe_type_safety` | A closed, well-typed program of the safe subset is a value, or takes another step, or Hobbes stops it with an error. It never reads or writes outside an array and never reads what was not written, the two ways the model has for a program to touch memory that is not its own. |
| `ok_never_unwritten` (`HobbesCore/Programs.lean`) | The same of a program that does allocate, through functions that fill what they allocate. Given a set of closed functions, each shown to be never about to read what was not written, and to leave everything in the store written when it comes back (`FillsOwn`): a closed, well-typed program whose only `newArray` and `newPrim` are inside those functions is never about to read a cell or a member that was not written, however long it runs. The theorems below are each of one function on its own; this is what joins them. The set can hold a closed call as well as a function: `Term.Ok` accepts a call that is in the set as it stands, whatever allocates inside it, and what is asked of such a call is `RunsOwn` (part of `ClosedFns`): run from a store where everything is written, it is never about to read what was not written and leaves everything written if it comes to a value. A function in the set is a value, so that says nothing of it (`runsOwn_of_value`), and a set of functions alone is asked what it was asked before (`ClosedFns.of_fns`). The store it keeps track of (`SoundM`) may hold arrays that are still being filled, where only the cells written so far are known; `ok_run` is the same theorem from any such store, which is what a function that calls its argument while it fills an array will need. |
| `repeat_FillsOwn`, `range_FillsOwn`, `newBitvec_FillsOwn`, `reverse_FillsOwn`, `selectRange_FillsOwn` (`HobbesCore/Registry.lean`) | `repeat`, `range`, `newBitvec`, `reverse` and `selectRange` are such functions, at any record of arguments that has their members (a record, or the tail of a longer one), and whatever the arguments are: `newBitvec` of a negative size stops with an error, and `reverse` and `selectRange` are right for an array of any length, 2^63 elements or more included (the length is read as a `long`, and the functions make an array of what it is read as, or stop). Each of the other functions below has still to be shown to leave everything else in the store written, as the `_fills` theorems of these five now say. |
| `map_FillsOwnRec`, `mapIdx_FillsOwnRec`, `scanl_FillsOwnRec` (`HobbesCore/RegistryCalls.lean`) | `map`, `mapIdx` and `scanl` are such functions too, whatever function they are handed, as long as that function allocates only through functions of the set. The function runs while the loop's array is part written. It cannot reach the array, and its run is a program's run from a store with an array that is being filled (`ok_call`). That such a run is safe needs every function of the set to fill what it allocates, these three among them; but only on runs shorter than the one in hand, so what is shown of each is `FillsOwnRec`: it fills what it allocates on runs of `n` steps, given that every function of the set does on shorter ones (`fillsOwn_of_rec`). As above, for an array of any length: where the length read as a `long` is negative, or one more than it is for `scanl`, the function stops with an error. |
| `select_FillsOwn`, `unzip_FillsOwn` (`HobbesCore/Registry.lean`), `mapRange_FillsOwnRec` (`HobbesCore/RegistryCalls.lean`) | So are `select`, `unzip` and `mapRange`. `select` stops with an error at an index that `xs` does not have. `unzip` fills two arrays at once; that every element of its argument is a pair with both members written is got from the type, for a pair that is a record or the rest of a longer one. `mapRange` is shown for any two ends of the range, where `mapRange_stops` below is for `0 ≤ i ≤ e`: the loop counts from one end to the other and the new array has a cell for each step between them, so it cannot return before the last cell is written, and an end outside `xs` is stopped by the checked read, or by `newArray` where the count is negative. |
| `mapC_FillsOwnRec` (`HobbesCore/RegistryCalls.lean`), `filterMap_FillsOwnRec` (`HobbesCore/RegistryFilter.lean`), `filling_programs_never_unwritten` (`HobbesCore/Filling.lean`) | And `mapC` and `filterMap`. `mapC` is `map` for a closure: the loop calls `apply`, code with no `newArray` of its own that unpacks the closure and calls its function. `filterMap` makes two arrays. The first is filled with what the function answers, as `map` fills its array, while the loop counts the answers that are values; the function cannot reach that array or the answers already in it. The second has a cell for each value, and the second pass, which calls nothing it was handed, writes them (`selectJust_fillsOwn`). So the theorem holds of the programs whose only allocations are by these and `concat`, the functions they hand to `map`, `mapIdx`, `scanl`, `mapRange`, `mapC` and `filterMap` included. |
| `concat_FillsOwn` (`HobbesCore/RegistryConcat.lean`) | And `concat`, the fourteenth, for any array of arrays. That each row is an array with every cell written is from the type and from the store being written; that each length is read as it is, is from no array having 2^63 cells. The lengths are read once, into an array of their own; their sum as a `long` sizes the new array, and the loop copies as many cells of each row as was read. Where that is the sum, every cell is written. Where it is not, `addArrayLengths` has made it a negative number, and `newArray` stops with an error. `alflatten`, the same of a list of arrays, is `concat(toArray(xss))`: it allocates only through these two. |
| `zipWith_FillsOwnRec` (`HobbesCore/RegistryZip.lean`), `fmap_FillsOwnRec`, `ffilterMMap_FillsOwnRec` (`HobbesCore/RegistryClass.lean`) | And the loops that go by a class's methods: `zipWith`, `fmap` and `ffilterMMap` at arrays, the last two being what a comprehension compiles to, for any `apply` and `element` that are `Ok R`. A turn of such a loop runs one term, `apply(f, element(xs, i))` or `f(element(xs, i), element(ys, i))`, that names the function and the arguments and nothing of the loop's, so it is a program's run from a store with an array being filled, whatever the methods are. `zipWith`'s loop is a closure that holds the function; that it is a function, which the closure shares and does not copy, is from the type, through the typing of the code that unpacks the closure (`zipWithG_arg`). The theorem has them with `element` a checked read and `apply` at a function and at a closure: nineteen functions in all. |
| `slice_FillsOwnRec` (`HobbesCore/RegistrySlice.lean`), `takeS_FillsOwnRec` (`HobbesCore/RegistryStream.lean`) | And two loops that read through code they are handed: the slice of an array, `xs[i:e]`, whose loop is `selectElementsInto` with the function that reads `xs`, and `takeS(n, s)`, which opens the stream and reads both members of the pair that comes back. Each of those is the run of a term that cannot reach the array being filled. A slice whose ends are not a range within the array is a new empty array, and `takeS` of a negative `n` stops with an error. |
| `toArray_FillsOwnRec`, `lfoldlInc_ends` (`HobbesCore/RegistryList.lean`) | And `toArray(xs)`, of whatever its type lets it be handed. That is less than `toArray_fills` asks: a list's cells are records read through any view, and since a record can be written to, a list can go round and have no end. `llength` of such a list has no end either, and a run that is still in it allocates nothing and reads only what is written. `lfoldlInc_ends` is the converse that makes that enough: if the walk that counts comes to a value, the list has an end, so the walk that fills is as long. A list of 2^63 elements or more has a length that does not read as it is: then the array is the shorter, and the checked write stops the second walk with an error at the first element past its end. |
| `selectKeysG_reaches`, `selectKeys_reaches` (`HobbesCore/RegistrySelectKeys.lean`) | `selectKeys(kvs, ks)`, at keys of any primitive type that has an order (`selectKeysG P`, the term with the comparison of `P` in it; `selectKeys_reaches` is the one at `long`, `selectKeysFn`), has a run from any store in which it is typed to one of three ends: a new array with every cell written, with every other array as it was; an error Hobbes reports; or a read of a cell that was not written, which happens only where `kvs` or `ks` has one. Its loop writes the pairs it selects to a new array as long as `ks` and then cuts that array to the number written (`unsafeSetLength`), so no cell of what it answers is left unwritten whatever the count. The loop compares two keys twice a turn and the proof takes each answer as it comes: the typing of the call says the comparison is one the key type has (`cmp_sig`), so it has an answer (`cmp_defined`), and which answer it is decides only which of the two places moves on. So nothing in the proof is about `long`. |
| `selectKeys_FillsOwn`, `selectKeys_Keeps` | So `selectKeys` fills what it allocates, and keeps the arrays that were there: the two things a function needs to be one of the set (`ClosedFns`, which asks each function to keep where it used to ask for no `unsafeSetLength` in it). `selectKeys` is the twenty-third. |
| `selectKeysFrom_reaches`, `selectKeysFrom_FillsOwn`, `selectKeysFrom_Keeps` (`HobbesCore/RegistrySelectKeys.lean`) | `selectKeysFrom(kvs, ks, i)` is `selectKeys` from the place `i` in the keys, and answers the place the loop came to with the array. It has the same three ends, the first one a pair with a new array in it that has every cell written. The place is the caller's and is any number: the loop stops at once at a place past the keys, and at one before them it stops with the error of the index, unless there are no pairs. For that `selectKeyStep_runs` asks that `w` be no more than `j` only where `j` is a place in the keys, which is less than it used to ask. `selectKeysFrom` is the twenty-eighth of the set. It too is proved at keys of any primitive type that has an order (`selectKeysFromG_reaches`, with `selectKeysFromG_FillsOwn`, `selectKeysFromG_Keeps` and `selectKeysFromG_InBounds`, as `selectKeysG_FillsOwn`, `selectKeysG_Keeps` and `selectKeysG_InBounds` are for `selectKeys`); the theorems named for `long` are those at `P = long`. |
| `copyRange_reaches`, `mw_turn` (`HobbesCore/FillMerge.lean`), `mw_loop` (`HobbesCore/RegistryMerge.lean`) | `mergeWith(p, xs, ys)`, at keys that are `long`, a turn at a time. Its loop calls `p` on a cell of each array, writes one of the two cells to a new array as long as both together, and at the end of either copies what is left of the other (`copyRange`) and cuts the new array to the number written. `mw_turn` is what a turn does up to each call of `p` and from what the call came back with, in whatever store it left, as long as the loop's arguments, the two arrays and the new one are still there; nothing is assumed of `p`. `mw_loop` puts the turns together for any account of what a call of `p` does (`MwSpec`), so the loop is gone through once. |
| `mergeWith_FillsOwnRec`, `mergeWith_KeepsRec` (`HobbesCore/RegistryMerge.lean`) | The two accounts: a call of `p` is a program's run from a store with an array being filled (`ok_call`), so `mergeWith` fills what it allocates; and it is a run that leaves every array that was there as long as it was, with what was written still written (`keeps_run`), so `mergeWith` keeps them too. Both are for runs of `n` steps, given every function of the set on shorter runs, as for `map`. `mergeWith` is the twenty-fourth, and the first that both calls a function it was handed and cuts its array. |
| `cm_pair`, `cm_turn` (`HobbesCore/FillCMerge.lean`), `cmergeWith_FillsOwnRec`, `cmergeWith_KeepsRec` (`HobbesCore/RegistryCMerge.lean`) | And `cmergeWith(ak, as, bk, bs)`, the twenty-fifth, at keys that are `long`: the merge that pairs each element of one array with the last of the other. It is handed two functions and calls each once a turn. Each cell it writes is a record of two variants: a turn makes `just` of a cell, a record of the two members, and a copy of that in the next cell of the new array (`cm_pair`), and none of those can fail. A turn where one array is at its end calls neither function and still goes round, so the loop is counted by the cells left in both arrays. The two accounts of a call are the ones `mergeWith` uses (`mwSpec_fills`, `mwSpec_keeps`), once for each function. |
| `mergeGroupsStep_runs` (`HobbesCore/FillMergeGroups.lean`), `mergeGroups_reaches`, `mergeGroups_FillsOwn`, `mergeGroups_Keeps` (`HobbesCore/RegistryMergeGroups.lean`) | And `mergeGroups(gxs, gys)`, the twenty-sixth, at keys of any primitive type that has an order (`mergeGroupsG K`, the term with the comparison of `K` in it; `mergeGroupsFn` is the one at `long`): the merge of two sequences of groups that `preJoinBy` ends with. Each turn writes one cell of a new array as long as both sequences together, a record of a key and two arrays (the group of each side, or a new empty array where a side has no group with that key), and the last turn cuts the array to the cells written. A cell is written whole, so no cell and no member of one is read before it is written. That each group has a `long` for a key and an array for its members is got from the type of the loop (`mergeGroupsStep_arg`). The run has the three ends `selectKeys` has: the new array with every cell written and nothing else changed, an error (the sum of the lengths is not a length an array can have), or a read of what was not written, only where a cell, a key or a group of `gxs` or `gys` was not. |
| `RecFill`, `RecFill.sound`, `CopyAll.okOut` (`HobbesCore/FillMembers.lean`), `zipLoop_runs`, `zip_reaches`, `zip_FillsOwn` (`HobbesCore/RegistryMembers.lean`) | And `zip(xs, ys)` of two arrays, the twenty-seventh, and the first whose loop does not write a cell whole: its array is one of pairs, and each turn writes `r[i].0` and then `r[i].1`. The first of the two writes is to a cell that nothing was written to, and gives it a record with neither member written (`acell`, [below](#a-member-of-a-cell-that-was-not-written)); so between the two writes a record of the store has a member that is not written, which `SoundM` does not allow of any object. The proof does not change `SoundM`; it says what the store is while the loop runs with a statement of its own, `RecFill`: the store the call began with is as it was, the cells below `i` are written, and whatever else was allocated since is written, but for the record of the cell being written. `CopyAll.okOut` is `CopyAll.ok` for a store that is written everywhere but at a set of addresses that nothing outside it refers to. Nothing in the loop is code `zip` was handed (`element` at an array is a checked read), so there is one run, it is followed to its end, and there every cell is written and `RecFill.sound` gives `SoundM` back. `zip` does not cut its array, so `Keeps` is by `keepsRec_of_body`. |
| `lowerBound_runs`, `pushDown_runs` (`HobbesCore/FillGroups.lean`), `FgSpec`, `fg_keyed`, `fg_loop`, `foldGroups_FillsOwnRec`, `foldGroups_KeepsRec` (`HobbesCore/RegistryGroups.lean`) | And `foldGroups(gby, f, xs, z)`, the twenty-ninth, at keys of any primitive type that has an order (`foldGroupsG K`; `foldGroupsFn` is the one at `long`, and `foldGroupsCG K` and `foldGroupsCFn` are the same of `foldGroupsC` below). The key's type is in the term twice, where the search compares a key with the one it looks for and where the loop asks whether the group it found has that key, and the proof needs of either comparison only that it has an answer (`cmp_defined`), not which. The loop is the one `countBy`, `groupBy`, `unique` and `partition` fold a sequence into groups with. It keeps the groups in a new array as long as the sequence, sorted by key, and cuts the array to the groups it found. A turn calls `gby` on an element, looks for the key among the groups written (`lowerBoundFi`, a search that reads only cells below the count of groups: `lowerBound_runs`), and then writes a new group at the end, or calls `f` and writes the new value of the group that is there, or moves the groups from that place down a cell (`pushDownFromTo`, `pushDown_runs`) and writes the new group in the room made. It is the first loop that both writes its cells a member at a time and calls code it was handed. A new group's cell is given a record by the first of its two writes (`acell`), so between the two the store is not written everywhere; the value is worked out before either, and no call is made in between (`pair_sound`). So every call of `gby` and `f` is made with each cell of the array written whole or not at all, and that is the store that what is known of a call is about. That the keys there are `long` is not kept as a statement about the store, which the calls could not be shown to keep: each turn has it again from the type of the array (`gkeys_of_typed`). The loop is gone through once, for any account of what a call does (`FgSpec`, as `MwSpec` for `mergeWith`), and the two accounts give `FillsOwnRec` and `KeepsRec`. |
| `fgc_loop`, `foldGroupsC_FillsOwnRec`, `foldGroupsC_KeepsRec` (`HobbesCore/RegistryGroupsC.lean`) | And `foldGroupsC`, the thirtieth: `foldGroups` where the function that gives the key is a closure, as `countByC`, `groupByC` and `partitionC` call it. A turn differs only in how the key is come by, a call of `apply` with the closure and the element, and what is known of that call is what is known of a call of a function the loop was handed. The rest of a turn is one proof for both loops (`fg_keyed`, from where the key is known). |
| `lowerBoundU_runs` (`HobbesCore/FillGroupsU.lean`), `fg_keyedU`, `fg_loopU`, `foldGroupsU_FillsOwnRec`, `foldGroupsU_KeepsRec`, `foldGroupsU_InBoundsRec` (`HobbesCore/RegistryGroupsU.lean`), `mergeGroupsStepU_runs` (`HobbesCore/FillMergeGroupsU.lean`), `mergeGroupsU_reaches`, `mergeGroupsU_FillsOwn`, `mergeGroupsU_Keeps`, `mergeGroupsU_InBounds` (`HobbesCore/RegistryMergeGroupsU.lean`) | And `foldGroups` and `mergeGroups` where the keys are compared by functions that do not look at them (`foldGroupsUFn`, `mergeGroupsUFn`). That is what the compiler makes of the two at keys of type `()`, as a join of rows whose key is `()` has them: where the terms above have a comparison of a primitive type, these have a call of a function that answers `false` for `<` and of one that answers `true` for `==` (`constFn`). A term has no types in it, and these two have a type at keys of any type, so the proofs are for keys of any type: a key is a value of whatever kind, and where a key is stored in a new group it is stored as a copy, as a record is. `FgSpec`'s account of a new group (`pair`) is of two copies for that, the key's and then the value's (`pair_sound2`, `pair_cut2`; the ones for a key that is not copied are got from them). With these two functions the search of `foldGroups` always ends at the first group, and the group found always counts as having the key, so a run has at most one group and the turn that moves groups down a cell is not in it; and in `mergeGroups` the turn where neither sequence is at its end is always the one for two groups with the same key. The proofs follow those turns only, which is all a run has. The limits: these are the two terms with exactly those two constant functions in them, not `foldGroups` or `mergeGroups` at a comparison function in general; `foldGroupsC` with such keys is not in the registry; and that the compiler's code for a comparison at `()` is those functions is taken from the terms it exports, not proved here. |
| `showSARange_fillsOwn`, `showSAElems_FillsOwnRec` (`HobbesCore/RegistryShow.lean`) | And `showSAElems(showf, xs, i, e)`, the thirty-first: the array of what `showf` answers for each element of the fixed-length array `xs` from `i` up to `e`, which is what `showFA(xs, i, e)` is made of at `byte` (with the function that shows a byte as two digits) and at any other type that has a `show` (with `show` at the element type). It is `mapRange` over a fixed-length array, with its own place `j` in the array it fills: the array is `e - i` long, a turn writes cell `j` with `showf(saelem(xs, i))` and goes on to `i + 1` and `j + 1`. The ends are the caller's and are any two numbers. An `e` before `i` is an array of negative length, which `newArray` refuses; an `i` that `xs` does not have is refused by the checked read. `showf` is handed code: what is known of its call is what is known of a call of a function of the set on a shorter run, and `xs`, which it could write to, is read again from the typing each turn. The function has no `unsafeSetLength`. |
| `fixedCAToStr_runs`, `fixedCAStr_reaches`, `fixedCAStr_FillsOwn`, `fixedCAStr_Keeps` (`HobbesCore/RegistryShow.lean`) | And `fixedCAStr(cs, i, e)`, the thirty-second: `showFA` at `char`, the characters of `cs` from `i` up to `e` or up to the first `'\0'`. It calls nothing it was handed, so it has a run from any store in which it is typed to one of three ends, as `selectKeysFrom` has: a new array with every cell written and every other array as it was; an error (an `e` before `i`, or an `i` that `cs` does not have); or a read of a cell of `cs` that was not written, and that only from a store where not everything the argument reaches is written. At a `'\0'` the array is cut to the cells written (`unsafeSetLength(r, j)`, where `j` is the count of them), so the function is one of those that keep the arrays that were there (`Keeps`) and not one with no `unsafeSetLength`. That the cells of `cs` are `char`s comes from the type the loop has (`fixedCAToStr_arg`, `farr_chars`). |
| `whereBs_runs`, `whereB_reaches`, `whereBFn_FillsOwn`, `whereBFn_Keeps` (`HobbesCore/FillWhereLoop.lean`, `HobbesCore/RegistryWhere.lean`) | And `whereB(bv)`, the thirty-third: the places of the bits that are set in a bit vector. The array is made with as many cells as `counts` of `bvCount8` over the bytes says, which is a sum of what a table of 128 bytes (`nybBCounts`) holds, and the loop writes the next cell for each bit that is set below the vector's length, then cuts the array to the cells written (`unsafeSetLength(ns, j)`). Nothing in the proof is about what the table holds or what the count comes to: every write is a checked one to the cell after the last one written, the loop stops where a bit is set and the array is full, and the array answered is the cells that were written whatever the count was. It has a run from any store in which it is typed to one of three ends, as `selectKeysFrom` has. The loop stops when its place is equal to the end and not when it is past it, so the measure of the induction is how far the place is below the end around the 64 bits of a `long` (`gap`). The table is a constant of the boot scripts and not a function: the exporter writes it where it is named (`constantTable` in `lean/difftest/export.C`), and the model's term has it there as an array of constants (`byteLit nybBCounts`), which it makes again at each use where the compiled code reads the one table. The theorems of the loops are for any term in that place that runs to an array of constants (`whereBG t`). |
| `selectBStep_runs`, `selectB_reaches`, `selectBFn_FillsOwn`, `selectBFn_Keeps` (`HobbesCore/FillWhereLoop.lean`, `HobbesCore/RegistryWhere.lean`) | And `selectB(xs, idxs)`, the thirty-fourth, which `filter` ends with: the elements of `xs` at the places of the bits set in `idxs`. The same count, the same cut and the same three ends; a turn that finds a bit set writes `element(xs, i)` to the next cell, and the read is a checked one, so a bit set past the end of `xs` stops the run with an error. It is proved at `xs` an array. |
| `rangeIntoI_fills`, `rangeI_fills`, `rangeI_FillsOwn` (`HobbesCore/RegistryRangeInt.lean`) | And `range` at `int` (`rangeIFn`), which is another term than the one at `long`: `lo > hi`, `hi - lo` and `lo + 1` are the operations of `int`, and the length is `hi - lo` converted to a `long`, plus one. The proof is the one for `long`, since the loop stops at the array's length and what the arithmetic comes to does not matter to it. It has no `unsafeSetLength`. |
| `initFixedRange_sound`, `fixedRange_sound`, `fixedRange_RunsOwn` (`HobbesCore/RegistryFixed.lean`) | And `fixedRange` at a type `[:long\|n:]`, which is not a function that allocates in its own code: the compiler writes it out as `initFixedRange(newPrim(), 0L)`, the allocation in the argument. So what is in the registry is that call, the closed term `fixedRangeTm n`, and what is shown of it is `RunsOwn`: it comes to a new fixed-length array with every cell written and leaves the rest of the store written. `SoundM` has marks for arrays that are being filled and none for a fixed-length array, so the loop's invariant is said of the store but for the one object (`SoundBut`). As a function the call has no type (`fixedRangeTm_not_fn`), so `FillsOwn`, `Keeps` and `InBounds` say nothing of it. |
| `Step.sameOut`, `Fault.sameOut`, `ok_runN_out`, `ok_call_out` (`HobbesCore/Unreached.lean`) | What a term cannot reach does not matter to how it runs. A term that names no marked address, in a store where nothing outside the marked addresses names one, takes the same steps and fails the same way in any store that is the same outside them. So `ok_runN` and `ok_call` hold asking of the store only that what is outside the marked addresses is written (`OkOut`), whatever is at them, a record or a fixed-length array that is part written included: put a record with no members at each marked address, and the store is one the theorem of `HobbesCore/Programs.lean` is about, with a run of the same steps. `SoundM` and its marks are as they were. |
| `intoFn_fillsOwn`, `newInto_FillsOwnRec`, `IntoFam.fillsOwnRec` (`HobbesCore/RegistryInto.lean`) | And a family: `newInto`, which is `convert` and `flip` at a record or a tuple with no record inside it, where the code for each member's value is given by what it puts around the source (`Wrap`: a member of it, an operator, a closed function called with it, or one called with another function and it) and each function in it is `Ok` with the functions above and has only checked indexes (`FnOk Filling0`). The record is made with `newPrim` and written a member at a time, and the code for a member's value runs with it part written; that code cannot reach the record, so its run is one `ok_call_out` is about, and the invariant is said of the store but for the record (`SoundBut`). The family has no `unsafeSetLength` (`IntoFam.body`), no free variable (`IntoFam.closed`) and only checked indexes (`IntoFam.idxOk`). |
| `fixedArrMapG_fillsOwn`, `fixedFmap_FillsOwnRec` (`HobbesCore/RegistryFixedMap.lean`) | And `fmap(f, xs)` for `xs` a fixed-length array, the thirty-fifth, at each length below 2^63 and at both instances of `apply` (a function, a closure). The loop runs to the length of the array it writes (`salength(rs)`), and that array is the one the term makes, with its length in the term: so every cell of it is written, whatever array the loop reads, and a read past the end of that one is a checked read, which stops with an error. The boot script's loop used to run to the length of the array it reads, which is the same number at every type the function has (`[:a\|n:]` and `[:r\|n:]`), but not in the term, where nothing says so; the script now has `salength(rs)`, no compiled call does anything else for it, and the term proved of is the one the exporter writes for the script as it is. `f` runs while the new array is part filled and cannot reach it (`SoundBut`, `ok_call_out`). |
| `intoN_runs`, `newIntoN_runs`, `newIntoN_tree_runs`, `Tree.path_reads`, `nested_never_unwritten` (`HobbesCore/RegistryNested.lean`) | And `convert` at a record with records inside it (`newIntoN`), which is not a function of the registry and cannot be one as the registry is. A record inside the new one is made by `r.l <- newPrim()`, and storing a record in a member copies it: the record `newPrim` made stays in the store, with nothing written to it and nothing that can reach it, and `FillsOwn` asks for a store with every object written. So what is proved is of a call and of what its caller reads. The program is `convert(s).p`: the source `s` is a term whose allocations are the registry's, the code for each member's value is such a term at such a source, and `p` names members that are in the record, each but the last a record inside. However long it runs from an empty store, it is never about to read a cell or a member that was not written. The chain's own steps are followed in a store that is written but for the marked addresses (`OkOut`), the records nothing can reach among them; the code for a member's value is a program's run from such a store (`ok_call_out`); and what is read at the end is of records that `newIntoN_stops` says are filled. A program that does anything else with the record `convert` returns is not one this is of: that needs the theorem for a program's own code (`ok_runN`) said of a store with objects that are not written and cannot be reached, for every function of the registry. |

This is the theorem for a program's own code. The functions of the boot
scripts that a safe program calls and that allocate (`map`, `concat`, a
comprehension) are not terms of the subset: they call `newArray`. Each is
covered by its own theorem, below, that its array has every element written
before anything can read one. `ok_never_unwritten` joins the two for reads
of what was not written: the subset admits a call of a function that is shown
to be `FillsOwn`. `repeat`, `range`, `newBitvec`, `reverse`, `selectRange`,
`map`, `mapIdx`, `scanl`, `select`, `unzip`, `mapRange`, `mapC`,
`filterMap`, `concat`, `zipWith`, `fmap`, `ffilterMMap`, the slice of an
array, `takeS`, `toArray`, `selectKeys`,
`selectKeysFrom`, `mergeWith`, `cmergeWith`, `mergeGroups`, `zip` of two arrays,
`foldGroups`, `foldGroupsC`, the two loops of `showFA` (`showSAElems`,
`fixedCAStr`), `whereB` and `selectB` are, so far.

What that rests on is that the compiled code makes the comparison the model
says a checked index makes. `test/Arrays.C` tests that it does; Lean does not
prove it. It is about `a[i]` and `a[i] <- v` for an array of type `[a]`, and
`saelem(a, i)` and `saelem(a, i) <- v` for a fixed-length array, whose index
the compiler compares with the length in the array's type.
`saacopy(a, s, n)` copies the first `n` elements of the array `s` into the
fixed-length array `a`. The compiler compares `n` once with both lengths
(`failArrayCount`) and then copies the memory. The model compares the count
the same way in one step (`Step.fcopy`, and `Fault.fcopyCount` where it is
negative or over either length), and that step leaves `n` assignments to
run, `saelem(a, i) <- s[i]` for each `i` below `n` (`copyTm`), each one the
checked read and the checked write the model already has. So a copy writes
an element as an assignment writes it, a source cell that was never written
stops the run at the read as any other read of one does, and every theorem
about a step has a short case for the copy: the store is the same after it,
and what it leaves is typed, checked and free of allocations
(`copyTm_typed` and the lemmas like it). `test/Arrays.C` tests that the
compiled code makes the comparison.

`<std.string>`, `<std.string_view>`, C strings and pointers are read through
other functions, which the model does not have. Those compare an index with
the string's length, or with the length a pointer was paired with
(`test/Arrays.C`); under `Safe` a pointer paired with a length is not an
array at all (`test/Safe.C`).

`HobbesCore/Determinism.lean` shows that evaluation is a function, and
`HobbesCore/Fill.lean`, `HobbesCore/FillLoops.lean` and the files after them
use it for the loops of the boot scripts that fill a new array:

| Theorem | Statement |
|---|---|
| `Step.det` | A term and a store take at most one step, to one term and one store. |
| `Fault.no_step` | A term that is about to fail takes no step. |
| `Steps.never_fails` | A term that has a run to a value is never about to fail, wherever a run of it has got to. |
| `repeat_fills` | `repeat(x, n)`, where it has a type and `n` is not negative, runs to a new array of `n` cells with every cell written. |
| `repeat_never_fails` | So no run of `repeat(x, n)` is ever about to read a cell that has not been written, or to fail in any other way. |
| `unzip_fills`, `unzip_never_fails` | The same of `unzip(ps)`: it runs to a pair of new arrays as long as `ps`, with every cell of both written. A pair is a record, or the rest of a longer one, with `.f0` and `.f1` written (`Pairs`). |
| `selectRange_fills`, `selectRange_never_fails` | The same of `selectRange(xs, i, e)`, for any `i` and `e`. |
| `reverse_fills`, `reverse_never_fails` | The same of `reverse(xs)`. |
| `range_fills`, `range_never_fails` | The same of `range(lo, hi)` at `long`, for any `lo` and `hi`. |
| `toArray_fills`, `toArray_never_fails` | The same of `toArray(xs)`, for `xs` a list: a chain of cells, each with its element and the rest of the list written, that ends at the empty list. `llength` counts the cells and the loop walks them again; nothing between the two changes the list. |
| `concat_fills`, `concat_never_fails` | The same of `concat(xss)`, for `xss` an array of arrays that each have every cell written. The lengths are read once (`ns = map(length, xss)`): the new array is sized by their sum, and filled by a loop that copies `ns[i]` cells of `xss[i]`. Where the sum of the lengths is a `long` no run fails; where it is not, the run stops with an error (`concat_fills` says which of the two, and that the sum is 2^63 or more in the second). |
| `newBitvec_fills`, `newBitvec_never_fails` | The same of `newBitvec(n)`, the bytes of a vector of `n` bits, for an `n` that is not negative. There is at least one byte, which holds how many bits of the last are used: it is written first, and `bvInit` writes the rest. `whereP` and the filters of a comprehension make their bit vectors with it. |
| `fixedRange_fills`, `fixedRange_never_fails` | The same of `fixedRange` at `[:long\|n:]`: it runs to a new fixed-length array of `n` cells with every cell written. The length is in the type, so `newPrim()` makes the array and there is nothing to size. |
| `regexCaptureChars_fills`, `regexCaptureChars_never_fails` (`HobbesCore/FillCaptureChars.lean`) | The same of the call the compiler writes for a regex whose capture groups are found without a DFA, `regexCaptureChars(cs, 0L, size(cs), newArray(size(cs)))`, for `cs` an array of characters with every cell written: it runs to a new array that holds the cells of `cs`, cell for cell, and changes nothing else. The loop stops at the length it is handed and not at the new array's, so the theorem is of the whole call, where both are the length of `cs`; the whole call is what is pinned. |
| `Fault.kind_unique`, `Steps.fails_only` | A term that is about to fail is about to fail in one way; and one that has a run to where it is about to fail in one way is never about to fail in another. |
| `select_fills_or_stops` | `select(xs, idxs)` runs to a new array with every cell written, or to where it stops with an error: at an element of `idxs` that is not an index of `xs`. |
| `select_stops_only_with_an_error` | So the only way a run of `select` is ever about to fail is with an error that Hobbes reports: never by reading a cell that has not been written. |
| `Steps.framed` | A run of a term that names none of a set of marked addresses, in a store where nothing outside the set names one, leaves every marked object as it was. |
| `Steps.arrays` (`HobbesCore/Frame.lean`), `Steps.noCut` (`HobbesCore/NoCut.lean`) | No step but an `unsafeSetLength` shortens an array or leaves a cell of one unwritten that was written. So a run of a term with no `unsafeSetLength` in it, in a store that holds none, leaves every array as long as it was. A loop that sizes its new array by its source and reads the source's length again each time round needs that of the function it is handed. `option Safe` withholds `unsafeSetLength`; the theorems below about a function that is handed code ask for a store that holds none. |
| `Step.kept_or_cut`, `keeps_run`, `ok_kept` (`HobbesCore/CutOk.lean`, `HobbesCore/Frame.lean`, `HobbesCore/Keeps.lean`) | The same for programs that call a function which cuts an array of its own. `Term.cutOk R` is a term with no `unsafeSetLength` in it but inside the functions of `R`, and a function `Keeps` when every run of a call of it that ends at a value has left each array that was there at least as long, with every written cell still written, and has put no `unsafeSetLength` in the store or in its answer. Where every function of `R` keeps, so does every run of code that is `cutOk R` (`keeps_run`), and so every run of an `Ok R` program (`ok_kept`): this is what the theorems above about a function that is handed code now get the handed code's good behaviour from. A function whose body has no `unsafeSetLength` keeps if the others do (`keepsRec_of_body`). |
| `map_stops` | Every run of `map(f, xs)` that has stopped is at a new array with every cell written, or is about to fail in a call of `f` that cannot reach that array. |
| `map_fails_only_in_the_function` | So `map` never fails itself: a failure a run of it comes to is one of a call of `f`. |
| `mapRange_stops`, `mapRange_fails_only_in_the_function` | The same of `mapRange(f, i, e, xs)`, `map` over the elements of `xs` from index `i` up to `e`, for `0 ≤ i ≤ e`. Both ends are brought within `xs` first, so the new array has a cell for each element the loop reads. |
| `fixedFmapG_stops` | The same of `fmap(f, xs)` for `xs` a fixed-length array with every cell written, any instance of `apply`, and an `f` that cannot reach `xs`. A fixed-length array is held in place by whatever holds it, so code that can reach its holder can store another over it; the loop reads `xs` itself, and what it reads has to be there. |
| `foreign_call` | A run that is at a call of code handed to it, where the call names no marked address, either stops in the call, about to fail, or goes on from the value the call came back with, in a store where every marked object is as it was. |
| `fmapG_stops` | Every run of `fmap(f, xs)`, for `xs` an array, that has stopped is at a new array with every cell written, or is about to fail in `apply`, `element` or `f`, which cannot reach that array. For any instance of `apply` and `element`: `f` can be a plain function or a closure. |
| `mapCFn_stops`, `mapIdxFn_stops`, `scanlFn_stops` | The same of `mapC(f, xs)`, `mapIdx(f, xs)` and `scanl(f, s, xs)`. |
| `filterMapFn_stops` | Every run of `filterMap(f, xs)` that has stopped is at a new array with every cell written, or is about to fail in a call of `f`. It allocates two arrays: one for what `f` answers, which a first pass fills while it counts the values among the answers, and one sized by that count, which a second pass fills with the values (`selectJust_fills`). That the count is the number of values the second pass finds is part of the proof: the answers are copies that `f` cannot reach. |
| `ffilterMMapG_stops` | The same of `ffilterMMap(f, xs)` for `xs` an array, with any instance of `apply` and `element`: this is what a comprehension with a pattern that can fail compiles to. |
| `defElementsWith_stops` | Every run of `elements(xs, i, e)`, the slice of `xs` from `i` to `e`, that has stopped is at a new array with every cell written, or is about to fail in the function it reads `xs` with. For any `i` and `e`: where they are not a range within `xs`, the new array is empty. |
| `takeSFn_stops` | Every run of `takeS(n, s)`, the first `n` elements of the stream `s`, that has stopped is at a new array with every cell written, or is about to fail in the stream's code or in reading the pair it answered, neither of which can reach that array; or, for a negative `n`, with the error of a new array of a negative length. |
| `zipWithG_stops` | The same of `zipWith(f, xs, ys)`, for arrays `xs` and `ys` and any `element`: its loop is `eachRangeC` run on a closure that `zipWith` makes, which holds the new array. |
| `newFilled_stops` | The same of a new record that is written a member at a time, `let z = newPrim() in do { z.l1 <- t1; ...; z.ln <- tn; return z }`, where the labels are the record's members, each once, and no `t` names `z`: every run that has stopped is at the record with every member written, or is about to fail in one of the `t`, which could not reach the record. The members and what computes them can be anything. |
| `newFilled_fails_only_in_the_members` | So nothing reads a member of the record that was not written. |
| `intoFn_stops` | The same of a record written through its tails, as `convertInto`, `flipInto` and `readFromInto` write one: a chain with a function for each member, `\(s, r). do { r.l <- E(s); into(s, recordTail(r)); }`, where `E` is any code around the source `s` and `l` is the first member of what the function is handed. A tuple's chain hands on the tail of the source as well. Every run of the chain that has stopped is done, with every member of the record written, or is about to fail in the code for a member's value, which could not reach the record or the arguments. |
| `newInto_stops` | So of `\s. do { z = newPrim(); into(s, z); return z }`, which is `convert` at a record or a tuple with no record inside it: every run that has stopped is at the new record with every member written, or is about to fail in the code for a member's value. |
| `newInto_fails_only_in_the_members` | So nothing reads a member of the record that was not written. |
| `flipMembers_around` | `flip`'s chain is one of these: the code for a member is `map` over the array of records, with the function that takes the member of that name. |
| `intoN_stops` | The same of a chain where a member is itself a record or a tuple. The chain does not make that record and store it: the member is part of the new record, and the chain hands a reference to it to the chain for its own members, `\(s, r). do { g(E(s), recordHeadValue(r)); into(s, recordTail(r)); }`. So it reads a member of the new record before anything was stored in it. `g` is any function that fills a record in place (`Fills`): one that, handed a record that is ready, leaves it filled and writes to nothing else that the code for the members' values cannot reach. Every run of the chain that has stopped is done, with each member filled, or is about to fail in the code for a member's value. |
| `intoN_fills` | A chain is such a function, so the records can be inside each other to any depth. |
| `initN_stops` | What makes a new record ready, with the records inside it there to be written to and nothing written to anything else, has only runs that end with it so. |
| `newIntoN_stops`, `newIntoN_tree_stops` | So of `\s. do { z = newPrim(); into(s, z); return z }` at a record with records inside it, which is `convert` there, and `readFrom` on a connection: every run that has stopped is at the new record, with every member written and every member of each record inside it, or is about to fail in the code for a member's value, which could not reach any of them. The second is for the members written out as a tree, with nothing assumed of the functions that fill the records inside. |
| `newIntoN_fails_only_in_the_members` | So nothing reads a member of the record, or of a record inside it, that was not written. |

The rows above `newFilled_stops` are of the boot scripts' functions that this is proved of
(`select` in `HobbesCore/FillStops.lean`, `map` in
`HobbesCore/FillCalls.lean`, `mapRange` in `HobbesCore/FillMapRange.lean`, `fmap`, `mapC`, `mapIdx` and `scanl` in
`HobbesCore/FillForeign.lean`, `zipWith` in `HobbesCore/FillZip.lean`, `filterMap` and `ffilterMMap` in
`HobbesCore/FillFilter.lean`, `elements` in `HobbesCore/FillSlice.lean`, `takeS` in
`HobbesCore/FillStream.lean`, `toArray` in `HobbesCore/FillList.lean`,
`concat` in `HobbesCore/FillConcat.lean`, `newBitvec` in `HobbesCore/FillBitvec.lean`, `fixedRange` and `fmap` over a fixed-length array in `HobbesCore/FillFixed.lean`, `selectKeys` in `HobbesCore/FillSelectKeys.lean`, `mergeWith` in `HobbesCore/FillMerge.lean`, `cmergeWith` in `HobbesCore/FillCMerge.lean`, `mergeGroups` in `HobbesCore/FillMergeGroups.lean`, `zip` in `HobbesCore/RegistryMembers.lean`, `foldGroups` in `HobbesCore/RegistryGroups.lean`, `foldGroupsC` in `HobbesCore/RegistryGroupsC.lean`, `showSAElems` and `fixedCAStr` in `HobbesCore/RegistryShow.lean`, `whereB` and `selectB` in `HobbesCore/RegistryWhere.lean`, and the compiler's call of `regexCaptureChars` in `HobbesCore/FillCaptureChars.lean`), and so the ones that allocate with `newArray`
again, which does not fill the memory
with zeros ([ALLOCATIONS.md](ALLOCATIONS.md) has the rest). `newFilled_stops`
(`HobbesCore/FillRecord.lean`) is of a shape and not of one function: it is
what `readFrom`, `convert` and `flip` do at a record, but they reach the
members after the first through `recordTail` (`rtail` in the model), in a
function they call for each member. `newInto_stops`
(`HobbesCore/FillTail.lean`) is of that chain where each member is written a
value, and `newIntoN_stops` (`HobbesCore/FillNested.lean`) where a member is
a record or a tuple that the chain fills where it is. The term the compiler
makes for `convert` is the one they are about, at a record, a tuple, a record
with a record inside it, a tuple with a tuple inside it and a record three
deep; and so is the term for `readFrom` on a connection, at a record, a tuple
and a record with a record inside it. So both allocate with `newPrim` again.
In the term for `readFrom`, the functions that read an `int` or a `long` from
the connection are names from outside it, so they are variables there, and
the theorem is about the term with any function put for each. `flip` takes
each member of its result from the member of that name in the records, with
`map`, so its chain is the same one (`flipMembers`), its term is the one
`newInto_stops` is about, and it allocates with `newPrim` as well. It used to
cast its array of records to an array of their tails for each member. Each theorem is
of a call that has a type, in a store that is what a typing says, and of any
element: a record, a variant or a fixed-length array is stored in an array by
copying it, and `copy_blank` (`HobbesCore/Copy.lean`) says that a value of a
type can always be copied to a cell that nothing has been written to. So a
run carries its typing with it (`Reaches`), which type preservation keeps.
`reverse` is proved for an array `[a]`, not for the other types that are an
`Array`, and `range` for `long` and for `int`, not for the other types of
number: its loop stops at the array's length, whatever the type's arithmetic
does.

`map`, `fmap`, `mapC`, `mapIdx`, `scanl`, `zipWith`, `filterMap` and `ffilterMMap` call a function they were handed,
and the function can do anything: run for ever, stop with an error, write to
whatever it can reach. So their theorems do not say that a run ends. They say
that the function cannot reach the new array, because nothing it is given
names it (`HobbesCore/Frame.lean`): the array and the loop's own argument
records are marked, a store that has a typing names no address past its end,
and so each step's new objects can be marked as they are made. The function
may write to the array it is mapped over; an array keeps its length and the
cells that have been written, which is all a loop needs of it.

About the safe subset with those functions (`HobbesCore/IndexChecked.lean`,
`HobbesCore/InBounds.lean`, `HobbesCore/Filling.lean`). Eight of the
functions above make an array longer than they need and set its length when
they are done (`unsafeSetLength`), so a program that calls one is not a term
with no `unsafeSetLength` in it, and `checked_never_outOfBounds` says nothing
of it. `Term.idxOk` is a term whose indexes are all checked, whatever
`unsafeSetLength` it has, and `Term.SafeWith Filling` is such a term whose
only `newArray`, `newPrim` and `unsafeSetLength` are inside the functions of
`Filling`.

| Theorem | Statement |
|---|---|
| `Steps.idxOk`, `idxOk_outOfBounds_cut` (`HobbesCore/IndexChecked.lean`) | A run of a term whose indexes are all checked, in a store that holds only such terms, keeps to such terms. One that is about to go outside an array is about to set a length. |
| `cutOk_idxOk_not_outOfBounds`, `inBounds_run` (`HobbesCore/InBounds.lean`) | A term with only checked indexes and no `unsafeSetLength` outside the functions of `R` is not about to go outside an array. What has to be shown of each function of `R` is `InBounds`: called on a value, from a store with no `unsafeSetLength` outside those functions, wherever its run has got to with only checked indexes, it is not about to read or write outside an array, nor to set a length past what the array holds. Given that and `Keeps` of every function of `R`, no run of such a term is ever about to. As with `Keeps`, a function may be shown to be so on runs of `n` steps given that every function of `R` is on shorter ones (`InBoundsRec`, `inBounds_of_rec`), which is what one that calls a function it was handed needs: the handed function's run is a run of such a term (`inBounds_runN`). |
| `inBoundsRec_of_body`, `inBounds_of_reaches` | Two ways to show it. A function with no `unsafeSetLength` in its own code is `InBounds` given that the functions of `R` are. And a function whose run from a call always comes to a value, an error or a read of what was not written is `InBounds`, since that run is the only one there is. |
| `selectKeys_InBounds`, `selectKeysFrom_InBounds` (`HobbesCore/RegistrySelectKeys.lean`), `mergeGroups_InBounds` (`HobbesCore/RegistryMergeGroups.lean`), `fixedCAStr_InBounds` (`HobbesCore/RegistryShow.lean`), `whereBFn_InBounds`, `selectBFn_InBounds` (`HobbesCore/RegistryWhere.lean`) | The six functions that set a length and call nothing they were handed, by the second way, from the theorems that follow their runs (`selectKeys_reaches` and the others). |
| `mergeWith_InBoundsRec` (`HobbesCore/RegistryMerge.lean`), `cmergeWith_InBoundsRec` (`HobbesCore/RegistryCMerge.lean`), `foldGroups_InBoundsRec` (`HobbesCore/RegistryGroups.lean`), `foldGroupsC_InBoundsRec` (`HobbesCore/RegistryGroupsC.lean`) | The four that set a length and call a function they were handed. Each loop's proof is one proof for what is asked of the run (`MwSpec`, `FgSpec`), and this is a third thing asked of it, after filling the array and keeping the others: the loop's own steps are followed to the end, where the length set is the count of cells written, and a call of the handed function is a run of code with no `unsafeSetLength` outside the registry (`mwSpec_inBounds`, `fgSpec_inBounds`). |
| `filling_inBounds` (`HobbesCore/Filling.lean`) | Every function of `Filling` is `InBounds`: those ten (`selectKeys` and `selectKeysFrom` at each type of key), and the other 25 and `range` at `int` by the first way, having no `unsafeSetLength`. Every index in all of them is a checked one (`filling_idxOk`). `Filling` is the 35 functions, with `selectKeys`, `selectKeysFrom`, `foldGroups`, `foldGroupsC` and `mergeGroups` at every primitive key type (`∃ P, F = selectKeysG P`, `∃ P, F = selectKeysFromG P`, `∃ K, F = foldGroupsG K`, `∃ K, F = foldGroupsCG K`, `∃ K, F = mergeGroupsG K`; a key type with no order has no typed call) and `range` at `int` as well as at `long`, `fmap` over a fixed-length array at each length and both instances of `apply` (`∃ n, n < 2 ^ 63 ∧ F = fixedFmapG applyFn n`, and the same with `applyCFn`), and one call, `fixedRange`'s (`Filling0`), and the family of `newInto` (`IntoFam (FnOk Filling0)`), which has no `unsafeSetLength` either (`filling_runsOwn`; `filling_closedFns` is the registry as `ClosedFns` asks). |
| `filling_programs_never_outOfBounds` | A closed, well-typed program whose indexes are all checked and whose `unsafeSetLength` are all inside the functions of `Filling` is never about to read or write outside an array, nor to set an array's length past what the array holds, however long it runs. |
| `filling_safe_type_safety` | **A closed, well-typed program of `Term.SafeWith Filling` is a value, or takes another step, or Hobbes stops it with an error. It never reads or writes outside an array and never reads what was not written.** This is `safe_type_safety` for programs that allocate through the functions proved to fill what they allocate, with `filling_programs_never_unwritten` for the other half. |
| `Term.eqB_sound`, `Term.okB_sound`, `fillingB_sound`, `Term.safeB_sound`, `checked_safe_program_memory_safe`, `Term.cutB_sound`, `WTree.allOkB_sound`, `checked_program_memory_safe` (`HobbesCore/SafeCheck.lean`) | **The same theorem, with nothing assumed but what a program computes.** `Term.SafeWith Filling` is a proposition, and the differential test used to count the terms it holds of with a function of its own that nothing was proved about. `Term.safeB` is that function in the model: it goes through the term, wants every index checked, and at each `newArray`, `newPrim` and `unsafeSetLength` wants a function around it (or, for `fixedRange`, a call) that is the same term as one of the registry's. `Term.safeB_sound` says that a term it accepts is `Term.SafeWith Filling`. Two terms are the same where neither has a `float` or a `double` constant and they have the same shape, a tree with a decided equality (`Term.eqB_sound`; a term has none, a constant being able to be a `Float`). For the family of `newInto` the caller says what the function is made of (`IntoParts`), and what it says is checked, so the theorem holds whatever it says. `checked_safe_program_memory_safe` is then of a term `a` with two hypotheses, `infer [] a = some T` and `a.erase.safeB parts = true`, both of which the differential test computes for each exported term: however long `a.erase` runs from an empty store, it is a value, or takes another step, or Hobbes stops it with an error, and it is never about to read or write outside an array or to read what was not written. `checked_program_memory_safe` is the same of a term `Term.safeNB` accepts: one `Term.safeB` accepts, or `convert(s).p` at a record with records inside it (`Term.nestedB`, for `nested_never_unwritten`), where the caller says what the program is made of (`NestedParts`: the record's members as a tree, the members read, the source) and what it says is checked: the term is compared with the one those parts make, the members read are looked up in the tree, and the source and the code for each member's value are put through `Term.okB`. That such a term never goes outside an array is `filling_programs_never_outOfBounds` as it was, which asks nothing of `newPrim` (`Term.cutB` is its hypothesis, computed). |
| `zeroedEx_safe`, `zeroedEx_runs`, `zeroedEx_value` (`HobbesCore/SafeExamples.lean`) | A program that allocates in its own code: `do { xs = newArrayZ(3L)::[int]; xs[1] <- 7; return xs[0] + xs[1] + xs[2] }` is in the safe subset as it stands (`Term.safe`, with no function of the registry, and `Term.SafeWith Filling` too), and runs to 7: the two cells it did not write read as zero. |
| `repeatEx_runs`, `selectKeysEx_runs`, `mergeWithEx_runs` (`HobbesCore/SafeExamples.lean`) | Three programs the theorem is about, so that it is not about nothing: `size(repeat(7L, 5L))`, whose function has no `unsafeSetLength`; `size(selectKeys([(1L, 10L), (3L, 30L), (5L, 50L)], [3L, 4L, 5L]))`, whose function sets a length; and `size(mergeWith(\x.x+1, [1L, 3L, 5L], [2L, 3L, 6L, 7L]))`, whose function sets a length and calls the function it was handed. Each is the whole term the compiler compiles the test expression to (the differential test holds the exported term to it, `pinnedSafe`), typed by the model's checker (`infer_sound`) and shown to be in the subset. |
| `elementMFn_typed`, `elementMFn_safe`, `elementM_none`, `elementM_to_read`, `elementM_reaches` (`HobbesCore/SafeIndex.lean`) | **The index of `option Safe`.** Under the option the compiler writes `elementM(xs, i)` for `xs[i]`, and at an array that is `getElementByIndex(x, \x i.x[i], i, size(x))`: the place is compared with the length first, and the answer is an optional value. Both are code of the boot scripts made of terms the calculus has, so `elementMFn` is the term the exporter writes for them and nothing is added to the calculus. It has the type `([a], long) -> (() + a)` at every `a`; it is in the safe subset with any registry; and a call of it on an array and a place, from a store that is what a typing says, runs to the variant with nothing in it where the place is not one the array has, and to the variant with a copy of the element where it is. The only other end is a read of a cell nothing was written to, and only where the cell at that place is one. There is no end at an error: the read inside is a checked one whose check never fails. |
| `safeIndexEx_typed`, `safeIndexEx_runs`, `safeIndexEx_value`, `indexEx_stops` (`HobbesCore/SafeExamples.lean`) | A program as the option accepts it: `[1, 2, 3][3]` under `option Safe` is a call of `atm`, which is `elementM`, has the type `(() + int)`, is a program of `Term.SafeWith Filling`, and runs to the variant with nothing in it. The same expression without the option is the checked read, and stops with an error. |

**What `checked_program_memory_safe` covers.** A closed term that
`infer` types, in which every index of an array or a fixed-length array and
every count `saacopy` is given is a checked one, and whose own code allocates
only by a literal, by `newArrayZ` or `newPrimZ` at a primitive element type
(or one of the [zeroed forms](#zeroed-allocations) the exporter writes out),
or by calling a function of the registry: the 35 functions above, five of
them at keys of any primitive type, `range` at `int`, `fmap` over a
fixed-length array at each length, the call `fixedRange` is, and `convert`
and `flip` at a record with no record inside it
(`checked_safe_program_memory_safe` is of these). And a term that is
`convert` at a record with records inside it, called with a source that is
such a term, with members read of the result. Of such a
term it says that every run from an empty store, however long, is at a value,
or can take a step, or has been stopped by Hobbes with an error: an index or
a count outside an array, a negative length, an array of 2^63 elements, a
division by zero or of the least number by -1, a shift by a distance its type
does not have. No run is about to read or write a cell an array does not
have, to set an array's length past its cells, or to read a cell or a member
that nothing was written to. The differential test computes both hypotheses
for every test expression it exports (`difftest --safe-subset`): 1345 of
the 1395 closed expressions the model types as the compiler does are
such terms, and of the 1236 of those that `option Safe` accepts as they
are, all 1236; so are all 12 of the closed, typed expressions the option
accepts at another type, as the option translates them. The differential
test fails if one is not.

**What it does not cover.**

- *The compiled code.* The theorem is of the model's steps. That the code the
  compiler emits does what the model's steps say is what the differential
  test checks, on the test expressions and on the runs it makes; that each
  function of the registry is the term the exporter writes for the boot
  script's function is checked by `--pinned`; that the comparisons are
  emitted is tested in `test/Arrays.C`, `test/Safe.C` and the tests of the
  operators. None of the three is proved. A compiler told to leave the
  comparisons out (`cc::checkArrayBounds(false)`, `cc::checkArithmetic(false)`)
  is not what the model describes.
- *What the model does not have.* Of the 3665 test expressions,
  2270 are outside the model or use names their test binds (those are
  typed, and nothing is run). Files and stored values, descriptors,
  processes and sockets, and matching against a regular expression are
  outside.
- *A `<std.string>` and a C string.* An element of either is read by a C++
  function that compares the index first (`stdstrelem`, `cstrelem`, which
  `elementM` calls and the option refuses by name), which is tested
  (`test/Arrays.C`, `test/Safe.C`) and not modelled. Two things are missing
  for it to be. The model has no object for a string the host made: a block
  of cells with a length that is not an array of Hobbes, with a read of it
  that stops with an error outside that length, which is a new term with its
  rule for a step, for a type and in the checker, and a case in each proof
  by cases on a term. And there is nothing to compare such a read with: no
  expression of the language makes a `<std.string>` or a `<char>` pointer, so
  every test expression that has one takes it from a name its test binds in
  C++, and the exporter writes such a name with its type and no value. None
  of the 3665 exported expressions names `stdstrelem` or `cstrelem` in its
  term.
- *That `option Safe` accepts only terms the theorem is of.* The option is a
  list of names the compiler refuses. What would have to be proved is that
  for every expression it accepts, the term the exporter writes is one
  `Term.safeNB` accepts, and that has four parts. (1) Each of the model's
  terms that `Term.safeB` refuses outright is written only from a name on
  the list: `anew` from `newArray`, `fnew` and `rnew` from `newPrim`, `acut`
  from `unsafeSetLength`, the unchecked `fidx`, `fset` and `fcopy` from
  `saelem` and `saacopy`, and the unchecked `aidx`, `aset` and `acell` from
  `element`, which the option writes as `elementM`. This part is checked:
  the exporter asks the compiler what the option makes of each of those
  names, and of two it has no reason to refuse, and the differential test
  fails unless the answers are those (`deniedNames` in `DiffTest.lean`;
  that each term is written from that name and no other is read off
  `difftest/termwriter.C`, and is not checked by anything). (2) The option
  refuses the name of a definition whose body reaches a refused name, unless
  the definition is marked `SAFE`: that is the compiler's own walk over a
  module's definitions, tested in `test/Safe.C`. The walk does not go into
  the members of a class's instances, so a method is never refused, whatever
  the instances of the boot scripts call: `fmap` over a fixed-length array
  is accepted, and `fixedArrMap`, which its instance calls, is refused by
  name. (3) So each definition of the boot scripts that is marked `SAFE`,
  and each member of each of their instances, would have to be, as the
  exporter writes it, a function of the registry, or `newIntoN`, or code
  with no refused term in it. This is the part with no proof and no list to
  compare: it is checked on the test expressions, where every closed
  expression the option accepts and the model types is a term the theorem is
  of (1236 as they are and 12 as translated, and the differential test fails
  on one that is not), and a function of the boot scripts that no test calls
  is not looked at.
  (4) The exporter writes the term the compiler compiled, which is what the
  rest of the differential test is for. And the option is about memory, not
  about what a program may reach: nothing here is about files or
  descriptors.
- *What else is done with the record `convert` returns* where it has records
  inside it: the theorem is of reading members of it. An expression that
  hands that record on (to a function, into an array) is counted as not
  covered; no test expression the option accepts does.
- *A function with a `float` or `double` constant in it* is never taken to
  be one of the registry's, since no equality of such constants is decided.
  None of the registry's has one, so this refuses nothing that is there.
- *That a run ends*, how much memory or stack it takes, and more than one
  thread.

To state `InBounds` of a run that is inside a call, what is around the call
has to keep the property of having only checked indexes, so an `EvalCtx` now
also says that where the whole has only checked indexes, so has the part
(`EvalCtx.idx`). And the loops' lemmas that said a run ends at a fault that
is not a read of what was not written (`q ≠ .unwritten`) now say which fault
it is, an error (`q = .error`): of the two faults that are not such a read,
they never came to the other, and this is where that is needed.

`HobbesCore/Foreign.lean` has what those proofs share. The same holds of a
class's method that a loop calls at whatever instance it is used with, so
`fmap` is proved once for every `apply` and `element`: the proof takes each
as any code (`Code`), and a failure in one is not the loop's
(`ForeignFault`). What is around a call in a term is an `EvalCtx`, and
`foreign_call` is the one step every such proof takes at a call.

The terms the theorems are about are the ones the compiler's exporter writes
for the functions, and the differential test fails if one stops being
(`pinned`, in `DiffTest.lean`). `HobbesCore/Run.lean` has the tactics that
find the steps of a run from the term: a loop's run is a few dozen steps for
each time round, and which rule each is by follows from the term.

About type classes (`HobbesCore/Classes.lean`):

| Theorem | Statement |
|---|---|
| `Resolves.typed` | What a list of constraints resolves to has the types the classes state for their members, when every instance's members have the types its class states. |
| `knot_typed` | Members that use one another, tied into one recursive function, have the members' types and no longer use one another's names. |
| `resolve_sound` | An expression typed with the names of its constraints, with what the constraints resolve to put for the names, is a closed term of the same type that the core rules accept. |
| `resolve?_sound`, `resolve?_typed` | What the search `resolve?` finds is a resolution, so the same holds of an expression resolved by it. |
| `resolve?_no`, `resolve?_complete`, `resolve?_decides` | Among classes whose instances are all plain (`World.plainOn`), a search that ends without an instance ends so only where there is no resolution: constraints that have a resolution are resolved by every search that ends. It is not so in every world (`Unfound.twice_no`, `under_no`, `ungiven_no`, `endless_stuck`). |
| `refute_sound`, `refute_none` | In any world, a constraint that the check `refute` rules out has no resolution, and the search finds none for it. |

These are about class constraints alone, and about a search that looks for
an instance by matching types: see [Type classes](#type-classes).

About the two programs that make the model something you can run:

| Theorem | Statement |
|---|---|
| `infer_sound` | A type the checker `infer` computes for a term is a type the rules give it. |
| `step?_sound` | A step the evaluator `step?` takes is a step of the calculus. |
| `copyAll?_complete`, `stepIn_complete` | Where a term has a step, the evaluator takes it, once its copy of a stored value may go as many calls deep as that copy takes. With `Step.det` it is the one step there is. |
| `stops_value_or_fault` | So a closed, well-typed term the evaluator takes no step from, however deep its copy may go, is a value or fails in one of the ways `Fault` lists. |
| `checked_run_safe`, `checked_run_typed` | A term the checker accepts, run for any number of steps, still has its type and is a value, takes another step, or fails in one of the ways `Fault` lists. |

For the checker nothing is proved in the other direction: it may refuse a
term the rules accept. The evaluator stops short of the calculus only where
storing a value takes more calls than `step?` allows the copy (`copyFuel`,
a number meant to be more than any copy takes in a store where no object is
part of itself). That it is enough for every store a well-typed program
makes is not proved; `stepIn_complete` is about an evaluator allowed as
many as it needs.

## The calculus

| File | Contents |
|---|---|
| `HobbesCore/Syntax.lean` | Primitive types, constants and operators; types, terms, renaming and substitution |
| `HobbesCore/Typing.lean` | The typing rules (`HasType`) |
| `HobbesCore/Store.lean` | The store that arrays, fixed-length arrays, records and variants live in |
| `HobbesCore/PastEnd.lean` | Whether a term has stopped past the end of an array at an index or a count that is not compared, as a test the differential test runs |
| `HobbesCore/Semantics.lean` | Values, storing a value in an object, single steps against a store, and the failures the types allow |
| `HobbesCore/TypeSubst.lean` | How substitutions of type variables compose |
| `HobbesCore/Soundness.lean` | Progress, preservation, type safety |
| `HobbesCore/Check.lean` | A type checker that runs (`infer`), proved sound |
| `HobbesCore/Eval.lean` | An evaluator that runs (`step?`, `run`), proved sound |
| `HobbesCore/EvalComplete.lean` | The evaluator takes every step there is |
| `HobbesCore/Checked.lean` | The two together |
| `HobbesCore/Classes.lean` | Type classes: what resolving a constraint is (`Resolves`), a search that does it (`resolve?`), and that the result types |
| `HobbesCore/ClassesComplete.lean` | Where the search finds an instance whenever there is one, four worlds where it does not, and a check that a constraint has no resolution |
| `HobbesCore/SafeCheck.lean` | The safe subset with the registry as a function that answers (`Term.safeB`), proved to accept only terms of it, and the theorem for a term it accepts; the same for `convert` at a record with records inside it (`Term.nestedB`, `checked_program_memory_safe`) |
| `HobbesCore/Examples.lean` | A few closed terms |
| `HobbesCore/StringLiteral.lean` | Writing a string as a literal and reading it back; apart from the calculus (see [String literals](#string-literals)) |
| `HobbesCore/TypeCodec.lean` | The bytes a type is written as, and the reading of them; apart from the calculus (see [Type descriptions](#type-descriptions)) |
| `HobbesCore/TypeCodecCost.lean` | That reading those bytes starts no more reads than the buffer has bytes, and one, whether it gives a type or refuses (see [Type descriptions](#type-descriptions)) |
| `HobbesCore/UncompressLen.lean` | The length `compress` writes before what it compressed, and the reading of it (see [The length before compressed bytes](#the-length-before-compressed-bytes)) |
| `HobbesCore/Uncompress.lean` | What `decompress` does with the length and with zlib's answer, zlib being any function that keeps to its room (see [The length before compressed bytes](#the-length-before-compressed-bytes)) |
| `HobbesCore/ReflectCodec.lean` | The reader of those bytes that `reflect.H` has, and that the two readers agree (see [Type descriptions](#type-descriptions)) |
| `HobbesCore/ExprCodec.lean` | The bytes an expression is written as, and the reading of them: that it stays in the buffer, stops within the bytes whatever they are, and reads back what was written (see [Expressions on the wire](#expressions-on-the-wire)) |
| `HobbesCore/FRegion.lean` | The reading of a storage file's page table and bindings; apart from the calculus (see [Storage files](#storage-files)) |
| `HobbesCore/FRegionValues.lean` | The readers of the values stored in a storage file: a value, an array, a series; apart from the calculus (see [Storage files](#storage-files)) |
| `HobbesCore/NetFrame.lean` | The finding of a request in what a network client sent; apart from the calculus (see [Requests to a network server](#requests-to-a-network-server)) |
| `HobbesCore/NetHandshake.lean` | What a listener does with a connection before it serves a request: the word, the mechanism's name and the tokens, read as they arrive; apart from the calculus (see [The handshake of a network listener](#the-handshake-of-a-network-listener)) |
| `HobbesCore/NetRecord.lean` | The reading of the records of a protected session, and that what is sent protected is what is read; apart from the calculus (see [The records of a protected session](#the-records-of-a-protected-session)) |
| `HobbesCore/NetReply.lean` | A client's reading of the replies a server sends, waiting for them or as they arrive: within the bytes sent, with room made as they arrive, and stopping; apart from the calculus (see [The replies a client reads](#the-replies-a-client-reads)) |
| `HobbesCore/HogWire.lean` | What hog asks of the type a network session declares for a statement before it reads a value of it: that no value takes more memory than is allowed for its bytes, and that the types of a session cost no more than the limit (see [The types a log session declares](#the-types-a-log-session-declares)) |
| `HobbesCore/HogSegment.lean` | How hog's receiver reads a frame of gzip data: the count of inflated bytes against the limit, values that begin with their length, the statements of a session and the transactions of a segment, and the names it accepts (see [The segments a log receiver reads](#the-segments-a-log-receiver-reads)) |
| `HobbesCore/HttpRequest.lean` | How the HTTP server reads a request from the bytes a client sends: the request line, the headers and how repeated names are joined, the limits, when the authenticator is asked and `Content-Length`, and `httpHeaderMatches` (see [The request an HTTP server reads](#the-request-an-http-server-reads)) |
| `HobbesCore/WwwText.lean` | The text functions of hi's web server: the decoding of a query string, the split of a request's document, the paths refused before a file is looked for, which requests need the secret, and what is written for a byte put into HTML or a JavaScript string, and the expression a page is made into (see [The text a web client sends](#the-text-a-web-client-sends)) |
| `HobbesCore/Layout.lean` | The size and alignment of a type and the offsets of a record's members; apart from the calculus (see [Where a value's parts are](#where-a-values-parts-are)) |
| `HobbesCore/Match.lean` | What a match means and the tests it is compiled to; apart from the calculus (see [Matches](#matches)) |
| `HobbesCore/MatchShare.lean` | When a state made for one table of patterns can be used for another |
| `HobbesCore/TextMatch.lean` | What a match on text compares: its length, and its characters eight at a time |
| `HobbesCore/Regex.lean` | Which texts a regular expression matches, and a function that decides it; apart from the calculus (see [Regular expressions](#regular-expressions)) |
| `HobbesCore/RegexNfa.lean` | The automaton the compiler makes of a column of regular expressions, and that it accepts for a row what the row's expression matches |
| `HobbesCore/EpsWalk.lean` | The walk by which the compiler finds the closure of each state over joins by nothing, and that what it finds is the closure |
| `HobbesCore/DfaFn.lean` | The function an automaton is compiled to, as an expression and as a call on its table, and that each does what the automaton does and reads nothing outside the text; apart from the calculus |
| `HobbesCore/Capture.lean` | The table a group of a regular expression is found from and its readers, step for step; what makes a table one they can read; the program of an expression, and what a group captures as what a matcher that backtracks settles on; apart from the calculus |
| `HobbesCore/CaptureWf.lean` | That the readers read nothing outside a table they can read, and the test of such a table |
| `HobbesCore/CaptureWalk.lean` | That the forward pass over a capture table gives the slots the matcher gives, given a backward pass that is exact; and that the matcher gives an answer |
| `HobbesCore/PreludeTypes.lean` | The types of functions of the prelude that are not members of instances, each as a statement of its own |
| `HobbesCore/RangeCut.lean` | The cutting of ranges of characters where any has a boundary, and the merging of a range into a map from ranges to values, as the subset construction and its automaton use them; apart from the calculus |
| `HobbesCore/DfaMerge.lean` | Why merging states of an automaton that agree, pass after pass, leaves what it does with each text; apart from the calculus |
| `HobbesCore/PreludeEq.lean` | What the prelude's `===` computes at a record, a variant and an array; apart from the calculus (see [What `===` computes](#what--computes)) |
| `HobbesCore/BlockCodec.lean` | What the prelude's `writeTo` writes for a value and `readFrom` reads from bytes, and that the second undoes the first; apart from the calculus (see [What is written is read back](#what-is-written-is-read-back)) |
| `HobbesCore/ArithRange.lean` | That the arithmetic coder of compressed series never divides by 0, in its own 32-bit arithmetic; apart from the calculus (see [The divisions of the arithmetic coder](#the-divisions-of-the-arithmetic-coder)) |
| `HobbesCore/CSeriesCoder.lean` | That the arithmetic coder of compressed series reads back the symbols it wrote, with the tables of its model of bytes; apart from the calculus (see [What the arithmetic coder reads back](#what-the-arithmetic-coder-reads-back)) |
| `HobbesCore/CSeriesBits.lean` | That a reader of a compressed series reads its bits inside segments that are mapped inside the file, that its walks along the file's links stop, and that it takes no more bits and accepts no longer arrays than the batch could hold; apart from the calculus (see [The bits a compressed series is read from](#the-bits-a-compressed-series-is-read-from)) |
| `docgen/Rules.lean`, `gen-doc.sh` | Generate `doc/en/language/typerules.rst` from the rules |
| `DiffTest.lean`, `difftest/`, `difftest.sh` | Check the compiler against the model |
| `HobbesCheck.lean`, `difftest/leancheck.C` | The type check of one exported expression as a library, and the call of it from C++ (see [The type check in the compiler's process](#the-type-check-in-the-compilers-process)) |
| `difftest/termwriter.C`, `difftest/leanswitch.C`, `difftest/hicheck.C` | The writer of the model's terms that the exporter and the check share, the switch that has every compiled function checked, and the switch in `hi` |

Each typing rule is the declarative reading of one case of `expTypeInfF` in
`lib/hobbes/lang/typeinf.C`:

| Rule | Hobbes | Case in `typeinf.C` |
|---|---|---|
| `lit` | literals | `with(Unit*)`, `with(Bool*)`, `with(Int*)` and the rest |
| `op1`, `op2` | `iadd(a, b)`, `not(a)` | `with(App*)` on a built-in from `eval/func.C` |
| `var` | `x` | `with(Var*)` |
| `lam` | `\x.b` | `with(Fn*)` |
| `fixfn` | `letrec f = \x.b`, and `letrec f = ...; g = ...` where they do not refer to each other in a circle | `with(LetRec*)` |
| `app` | `f(a)` | `with(App*)` |
| `let_` | `let x = e in b` | `with(Let*)` |
| `recNil`, `recCons` | `{l = e, ...}` | `with(MkRecord*)` |
| `argCons` | the arguments of `f(a, b)` | `with(App*)`: see "A function takes one argument" below |
| `proj` | `e.l` | `with(Proj*)` and the `HasField` constraint |
| `rset` | `e.l <- v` | `with(Assign*)`, where the left side is a record member |
| `inj` | `\|l=e\|` | `with(MkVariant*)` and the constructor constraint |
| `vcase`, `absurd` | `case e of ...` with no default | `with(Case*)` |
| `arrNil`, `arrCons` | `[e, ...]` | `with(MkArray*)` |
| `aidx` | `a[i]`, checked or not | `with(AIndex*)` |
| `alen` | `length(a)` | the type of the built-in `length` |
| `anew` | `newArray(n)` | the type of the built-in `newArray` |
| `anewz` | `newArrayZ(n)` at a type `[p]`, `p` primitive: every cell holds the zero of `p` ([below](#zeroed-allocations)) | the type of the built-in `newArrayZ` |
| `acell` | `a[i]` in `a[i].f <- v`: the element as the record to write a member of, which is there to be written to whether or not anything was written to the cell ([below](#a-member-of-a-cell-that-was-not-written)) | an `Assign` to a `Proj` of an `AIndex` (`eval/cexpr.C`) |
| `aset` | `a[i] <- v`, checked or not | `with(Assign*)`, where the left side is an array element |
| `fnew` | `newPrim()` at a type `[:a\|n:]` | the type of the built-in `newPrim` |
| `fnewz` | `newPrimZ()` at a type `[:p\|n:]`, `p` primitive: every element holds the zero of `p` | the type of the built-in `newPrimZ` |
| `rnew` | `newPrim()` at a record type | the type of the built-in `newPrim` |
| `rtail` | `recordTail(r)`, `tupleTail(p)`: the same record from its second member on, not a copy; a tuple's members are numbered from zero again | `Record::tailType` (`lang/type.C`), `recTail` (`eval/func.C`) |
| `vlift` | `variantLiftTail(v)`: a variant without its first constructors as the whole variant, or any variant as one with those constructors and more; the value it was | `ConsVariant` (`lang/preds/consvariant.C`), which leaves a cast (`eval/func.C`) |
| `flen` | `salength(a)` | the type of the built-in `salength` |
| `fidx` | `saelem(a, i)`, checked or not | the type of the built-in `saelem` |
| `fset` | `saelem(a, i) <- v`, checked or not | `with(Assign*)`, where the left side is an element of a fixed-length array |
| `fcopy` | `saacopy(a, s, n)`, with the count compared or not | the type of the built-in `saacopy` |
| `roll`, `unroll` | `roll`, `unroll` | the constraint in `preds/recty.C` |
| `pack`, `unpack` | `pack`, `unpack` | `with(Pack*)`, `with(Unpack*)` |
| `ite` | `if c then t else e` | none: an application of the built-in function `if` |

Three things the implementation does are read off directly:

- **`let` does not generalise.** `with(Let*)` binds the variable at the one
  type inferred for its definition. Polymorphism in Hobbes comes from
  top-level definitions, which the model does not have.
- **`letrec` binds functions.** `letRecFrame` gives every binding a function
  type.
- **A function takes one argument.** `with(Fn*)` builds `Func(tuple(args), result)`,
  so a function of several arguments is a function of one record. That
  record is made by `argCons`, which does not copy what it is given as
  `recCons` does: compiled code passes a record or a variant by reference.

## The page of typing rules

`doc/en/language/typerules.rst` states every typing and evaluation rule as an
inference rule. It is generated: `gen-doc.sh` elaborates `docgen/Rules.lean`,
which reads the rules out of the model, so the page is always what the proofs
are about. After changing a rule, run `lean/gen-doc.sh` and commit the page.
CI fails if the checked-in page is out of date.

## Checking the compiler against the model

```bash
cmake -B build -DCMAKE_BUILD_TYPE=Release -DLLVM_DIR=/usr/lib/llvm-18/lib/cmake/llvm
lean/difftest.sh build
```

`difftest.sh` ties the model to the implementation by running both on the
same expressions:

1. `hobbes-lean-export` is the test suite with `difftest/export.C` linked
   in. It runs the tests, and watches every function they compile through
   `compileFn` (`cc::observeCompiledFunctions`), so each expression is seen
   where its test compiles it, with the storage files, definitions and C++
   bindings the test has made in place. For each it takes the typed tree the
   compiler generates code from: after closure conversion, type inference,
   constraint resolution and macro expansion. If the tree stays inside the
   model, it writes the tree in the model's terms with the compiler's type,
   and for a closed expression runs the compiled code and writes the result.
   An expression that uses a name its test bound (a C++ function or value,
   or a definition) is written with that name as a free variable of the type
   the compiler has for it.
2. `lake exe difftest` (`DiffTest.lean`) checks each one. `infer` has to
   compute the compiler's type, and for a closed expression `run` has to
   reach the compiled code's result. By `infer_sound` and `run_steps`, each
   agreement is a typing derivation and an evaluation in the model. An
   expression with free variables is checked for its type alone: there is
   nothing the model could run.

Because the tree is taken after constraint resolution, an overloaded name
has already become a built-in operator (`1 + 2` is `iadd(1, 2)`), and a
nested function has already become a packed pair of code and environment.
An operator that is passed as a value (`foldl((+), 0L, xs)`, `map(length,
xss)`) is written as the function of its arguments that applies it.
This checks the core rules on real compiler output. It does not check
constraint resolution itself.

Today the tests compile 3,665 distinct expressions:

| | Expressions |
|---|---|
| Agree on type and value | 722 |
| Agree on type; the result is not a primitive value to compare | 663 |
| Agree on type; uses names its test binds, so there is nothing to run | 2,208 |
| Differ | 0 |
| Outside the model | 72 |

Of the 72 outside the model, thirty-four stop with an error when they are
run, as they are meant to, and one stops in the model past the end of an
array at an index the compiler was told not to compare. Nine allocate more
than 10,000 objects in the model, whose store is a list that every step
walks: the comparison does not run a term that far. Eight make a variant at
a type the model does not have, eight use a name the model has nothing for,
four assign to a variable, three are at a type the model does not have, and
two have functions defined in terms of each other. Two want a zeroed
fixed-length array of variants, which have no zero in the model. One takes
the tail of a record with padding written between its members, which the
model's records do not have. None is there for reading a zero that
`newArrayZ` put in an array: those agree now (see
[Zeroed allocations](#zeroed-allocations)).

A fixed-length array is in the comparison at any length. A zeroed one of a
primitive type is one term of the model's (`fnewz`) however long it is, and
one of records has a zero written to each element, up to 8,192 elements. One
of no elements is a new array with nothing to write, and one of elements of
no size (`[:()|3L:]`), whose elements the compiler reads without having
written them, is the array with the one value such an element has in each.
What is not done is to run the model wherever the compiled code ran: the
model's array is a list, a write to it makes the list again, and a hundred
million elements would not fit in memory. So an expression with a
fixed-length array of more than a million elements has its type checked and
is not run (`cellCap`), and a run with arrays of more than 1,024 elements
stops once its steps have cost more than a fixed amount in elements
(`workCap`: fifty thousand steps with an array of a hundred thousand). Either
says so, as something outside the model; no test expression is stopped by
either today. The check of changed terms leaves out expressions with an
array of more than 1,024 elements, since it runs each of an expression's
changes. Before this, sixty expressions were outside the model for a zeroed
fixed-length array of more than 256 elements or of none (35) or for one of
no elements or of elements of no size (25).

Before the model had the types and the rule of the next paragraphs, 449 of
3,592 were outside it: 325 at a type it did not have (all but a few of them
a storage file's, a reference into one, or the variant of no constructors)
and 49 at a cast other than `roll` or `unroll`, every one of them
`variantLiftTail`. Those are typed now, and the ones with nothing free in
them are run. What the compiler does with a member of a reference into a
file (`r.t`, its file) is still outside the model, as "a member of something
that is not a record".

A storage file's type (`file`) is a name to the model, as a C++ type is: the
whole type, with what the file holds, so that two files of different
contents are different types. Everything done with a file is done by a
function its test binds (`load`, `store`, the prelude's own readers), which
the model types as a variable and does not run. A reference into a file
(`t@f`) is the `long` it is stored as, a place in the file; that the place
holds a `t` is what `load` says, and the model takes `load` at its type. A
type a name with arguments was given to (`carray a n`, `fseq a n`, `darray
a`) is the type it names, by one step of the compiler's own reduction
(`repTypeStep`).

`void` is the variant with no constructors, which is what is left of a
variant when its constructors have been taken off one at a time
(`Variant::tailType`). The model has that type already, with the rule that
nothing is a value of it (`absurd`). A variant without its first
constructors is typed by the compiler as the variant with those hidden,
under names that begin `.p`, so that the constructors left keep their
numbers. The model's constructors are names, and its type for a tail has the
ones that are left. `variantLiftTail` takes a value of a tail as a value of
the variant; the compiler leaves a cast for it. In the model it is the term
`vlift`, with a rule (a variant is a variant of any constructors that
include its own, each at the payload type it had) and a step (it is the
value it was). The exporter writes one only where the compiler's two types
are a variant and that variant with a first part hidden, constructor for
constructor with the same numbers and payloads; any other cast is still
outside the model.

`unsafeCast` is not a cast of that kind and is not in the calculus. An
expression that uses it is written with `unsafeCast` as one of the names it
takes from outside, a variable at the function type the compiler gave it
there, and is checked for its type and not run. Nothing is claimed of what
it returns, and no such expression is in the safe subset, which has closed
terms only.

A type a test binds from C++ (`<std.string>`, `<char>`) is in the model as a
name (`Ty.ptr`). The model has no value of such a type and no operator on
one, so an expression can only pass along what it is given, and what is
checked of one is its type. The compiler also keeps whether the value is
held in place or behind a pointer, and gives a record's member that is held
in place as the pointer when it is read; the model has the one type for
both.

Where a C++ object is passed as one of its base classes the compiler adjusts
the pointer (`ObjUnqualify` in `lang/preds/subtype/obj.C`) and leaves the
function it is passed to with the type it had, which takes the derived
class. The expression it leaves is then not typed by its own annotations,
and the model, which has no rule for one class standing for another, gives
it no type. The exporter leaves those out.

The compiler writes a function for each type class instance member that an
expression uses. The exporter makes its compiler with
`cc::KeepGeneratedDefinitions`, which has it keep those functions as it
types them, from the prelude's on, and writes a call to one as a call to its
definition. So the model checks the instance's code along with the
expression.
`lake exe difftest <file> --verbose` lists each one with its
reason.

The exporter is not verified, so an agreement is only as good as its
translation, which is kept mechanical for that reason: a function of several
arguments becomes a function of one record, a literal becomes a chain of
single extensions, and a variable becomes a count of binders. A `case` with a
default branch becomes one with that branch at each constructor it does not
name, and a `switch` becomes its value bound once and a chain of equality
tests. A function the compiler wrote for a type class instance becomes a
recursive function of the model, written out where it is used.

A match on a string literal compares eight characters at a time through
`packLong`, which widens each character to a `long`, shifts it into its own
byte and ors the eight together. The exporter writes those shifts and ors as
the compiler builds them, with each character read as a number from 0 to 255
(the model's `c2l`, which is the widening step and not an operator Hobbes
names).

The translation is checked by going the other way. `difftest/export.C` also
reads a term back as an expression for the compiler (the group
`LeanRoundTrip`), and `difftest.sh` does that for each of the 322 terms that
have a value, compiles the expression, and has it written again. It has to
come out with the type and value the first had, and the model has to agree
with what is written the second time. A translation that dropped or changed
something on the way out would give a term that does not compile when read
back, or one that comes back different.

| | Terms |
|---|---|
| Come back as the same term | 166 |
| Come back as another term with the same type and value | 157 |
| Come back with another type or value | 0 |
| Do not compile when read back | 3 |

Every one of the 157 has a function the compiler wrote for a type class
instance or a `case`, and those come back in another shape: the function,
written out where it is used, comes back as a `letrec` around that use, and
the value a `case` tests comes back bound by a `let` first. The one that does
not compile is a comparison of lazy streams, where reading back the type of
an unpacked closure names a type the compiler keeps hidden. This
covers the closed expressions only. The two directions are written by the
same hand in the same file, so a misreading of the compiler's tree that both
share would go round unnoticed; what it rules out is a translation that loses
information.

A test compiled with the comparisons turned off is written with the
unchecked form of each index and count (`aidxU`, `fsetU`, `fcopyU` and the
others), in the expression the test compiled. A definition the expression
uses is written as it was compiled: the boot scripts' functions, and the
functions the compiler writes for each type one is used at, compare their
indexes whatever the compiler was told (`cc::checkArrayBounds`), and are
written with the checked forms. The model does not say what such a term does past the end of an
array: it stops there (`Fault .outOfBounds`), where the compiled code reads
or writes the memory that follows. One test in `test/Arrays.C` is meant to
do that, a `saacopy` of three elements into an array of two that writes the
record's next member. A closed term with an unchecked form is counted
outside the model, and not as a difference, only when the model has stopped
at exactly that: an unchecked index or count past the end of its array
(`pastUnchecked`, in `HobbesCore/PastEnd.lean`, which `pastUnchecked_sound`
proves accepts only a term at `Fault .outOfBounds`). Any other stop of such
a term is a difference. Read back, the term is compiled with the comparison,
and it is counted among those with no way back only when the compiled code
then stops with the error of that comparison (`Array index out of range`,
`Array length out of range`); any other failure is a difference there too.

How much a wrong translation would show is also measured, with
`lake exe difftest <file> --mutate`. For each of the 477 expressions that
agree on type and value, it makes every term that differs from the exported
one in one place: a constant one higher, a variable that is its neighbour,
`+` for `-` or `<` for `<=`, an operator's arguments or an `if`'s branches the
other way round, a conversion left out. The check has to tell each from the
original. Changes that cannot matter are not made: the arguments of an
operator that commutes, and the inside of a `packLong`, which is the
exporter's own expansion. An exported term of more than 100,000 characters is
not changed either (22 lines are that long; the longest are the functions that
regular expressions compile to): there is a change for each place in a term and each is typed
again, so the work goes with the square of the length.

| | Changed terms |
|---|---|
| Caught: the model gives it no type, or another | 22,257 |
| Caught: the model gives it another value, or none | 8,008 |
| Not caught | 8,813 |

So the check notices 77% of them, and `difftest.sh` fails below 70%. It
catches nearly every wrong variable (22,167 of 23,112), under half the wrong
constants (3,354 of 7,905) and three in five wrong operators (2,385 of 4,132).
The expressions it misses most in are compiled `match`es, which have a
branch for each row of their table where one test value takes one of them,
so a change in another branch has nothing to show it. `--mutate --verbose`
lists each one. This measures the check and
not the exporter: a translation that is wrong the same way everywhere, or
wrong about a form the tests do not use, is not something it can show. Nor
does it cover the expressions that are checked for their type alone.

### The type check in the compiler's process

`difftest.sh` has the model check a file after the tests have run. The same
type check can be made where an expression is compiled, in the process that
compiles it. `HobbesCheck.lean` is the part of the comparison that reads a
line of the exporter's file and runs `infer` on it, as a library with one
entry point for C (`hobbes_lean_check`, a line in and a line out), and
`difftest/leancheck.C` starts the Lean runtime and calls it:

```bash
(cd lean && lake build HobbesCore:static HobbesCheck:static)
cmake -B build -DHOBBES_LEAN_CHECK=ON -DCMAKE_BUILD_TYPE=Release -DLLVM_DIR=/usr/lib/llvm-18/lib/cmake/llvm
cmake --build build --target hobbes-lean-export
HOBBES_LEAN_EXPORT=cases.sexp HOBBES_LEAN_CHECK_OUT=verdicts.txt build/hobbes-lean-export --tests Arrays
(cd lean && lake exe difftest ../cases.sexp --types --against ../verdicts.txt)
```

The option is off unless it is asked for, and without it nothing of Lean is
needed to build anything. With it, the exporter has each line checked as it
writes it and writes the answer to the file `HOBBES_LEAN_CHECK_OUT` names:
`typed` where `infer` gives the compiler's type, which `infer_sound` makes a
derivation in the model; `mistyped` with the model's type, or `untyped`,
where it does not, and the run then fails; `outside` with the reason where
part of the expression has no counterpart in the model. `difftest --types
--against` checks that each answer is the one the model gives the line out
of the exporter's process, and fits what the comparison says of it.
`difftest.sh` does both for a build that has the option on.

What it costs, on the expressions of two groups of tests (a release build on
an x86-64 machine, each expression checked once):

| | `Structs` | `Arrays` |
|---|---|---|
| Expressions | 139 | 423 |
| Typed at the compiler's type | 138 | 387 |
| Outside the model | 1 | 36 |
| Time for one, median | 0.10 ms | 0.27 ms |
| 95th percentile | 3.2 ms | 1.6 ms |
| Longest after the first | 5.0 ms | 4.2 ms |
| The first, which starts the Lean runtime | 39 ms | 47 ms |
| All of them | 0.10 s | 0.24 s |
| Memory at its most, without the library | 108 MB | 132 MB |
| With it linked, and no check made | 122 MB | 144 MB |
| With every expression checked | 185 MB | 207 MB |

The time is for reading the line, translating it and `infer`; the evaluation
that `difftest` also makes is not part of it. The verdicts were the same as
`difftest`'s for every expression.

The Lean runtime comes as a shared library with its own allocator and
unwinder in it, and it exports part of the unwinder. A C++ program that
links it has to have `libgcc_s` found first, or its own exceptions are thrown
with a mixture of the two and end the program; `CMakeLists.txt` names it
first.

#### The check as a library, and in `hi`

With the option on, the build has one more library, `hobbes-leancheck`: the
writer of the model's terms (`difftest/termwriter.C`, which the exporter
shares), the call into Lean (`difftest/leancheck.C`) and a switch
(`difftest/leanswitch.H`). The switch is one call:

```c++
#include "lean/difftest/leanswitch.H"

hobbes_lean::checkCompiledFunctions(hobbes_lean::OnDifference::Report);
// every function any hobbes::cc compiles from here on is written in the
// model's terms and type checked by the model
hobbes_lean::CheckTotals t = hobbes_lean::checkTotals();   // typed, outside, differ
hobbes_lean::stopCheckingCompiledFunctions();
```

It is built on `cc::observeCompiledFunctions`, so it sees what the exporter
sees: the typed tree each function's code was generated from. Nothing is run
for it, so a function that the comparison would evaluate is only typed. A
process has one observer; the switch takes its place, and gives the place
back when it is stopped. `OnDifference` says what follows an expression the
model types otherwise or cannot type: it is counted (`Count`), also written
to standard error with the model's answer and the expression as it was
given to the model (`Report`), or the process ends there (`Abort`). A
compiler made before the switch was turned on has kept no record of the
functions it generated for type class instances, and what it compiles with
one of those is counted as outside the model.

`libhobbes` and `libhobbes-pic` never have any of this in them: a program
gets the check by linking `hobbes-leancheck` beside them, which only a build
with the option on can do. Two things keep it so. Configuring fails if
either library is given the check or the Lean runtime to link, and the test
`hobbes-lib-has-no-lean` (`cmake/NoLeanInLib.cmake`), which every build has,
fails if either archive defines a symbol of the Lean runtime, of the model
or of the `hobbes_lean` namespace. Without the option `hi` and `libhobbes.a`
are the same files, byte for byte, as before the library existed.

`hi` in a build with the option on has the switch, and leaves it off unless
the environment asks:

```bash
$ printf 'x = 5\nx + 1\n[y*2|y<-[1,2,3]]\n:q\n' | HOBBES_LEAN_CHECK=report build/hi -s 2>&1 | tail -1
the model's type check: 2 typed as the compiler typed them, 0 outside the model, 0 typed otherwise
```

`HOBBES_LEAN_CHECK` is `count`, `report` or `abort`, as above; the first two
print the line of totals when `hi` exits. A definition (`x = 5`) is not
compiled through `cc::compileFn` and is not counted. On 200 expressions
piped to `hi` (each `sum([x*i|x<-[1,2,3,4]]) + i` for a different `i`), a
run took 5.0 to 6.2 s with the variable unset and 5.1 to 5.8 s with `count`,
which is within what one run differs from the next, and memory at its most
went from 103 MB to 168 MB. All 200 were typed as the compiler typed them.

`difftest.sh` runs the group `LeanSwitch` (`difftest/leanswitchtest.C`),
which has the answers for a typed, a mistyped, an untyped, an outside and a
malformed line checked, and the switch counted on expressions compiled in
the test, and it runs the `hi` session above.

#### Under a fuzzer

`fuzz-lean-check` (`fuzz/fuzz_lean_check.C`) is a libFuzzer harness that
compiles each input and ends the process at the first one the model types
otherwise. `fuzz/README.md` has how to build and run it, and what was found
of the Lean runtime under AddressSanitizer: they run in one process, and the
harness also has a way to write the lines out for `difftest --types` to
check afterwards, for a build where they do not.

### How many test expressions are in the safe subset

`lake exe difftest <file> --safe-subset` counts the closed test expressions
that the model types as the compiler does and that `Term.safeNB` accepts,
the ones `checked_program_memory_safe` is about, and says what keeps the
others out, by kind. `difftest.sh` prints the counts. It fails if a closed
expression `option Safe` accepts, which the model types, is not one of them;
if the option does not refuse a name the model's terms outside the subset
are written from; and, in the last part, where what `option Safe` makes of
an expression is run, if the model and the compiled code differ:

```
3665 expressions
  1345 are in the safe subset with the registry, as checked_program_memory_safe has it
  50 are not, for having (an expression can have several):
    21  an unsafeSetLength outside the functions proved to set theirs
    12  a new fixed-length array (newPrim) outside the functions proved to fill theirs
    9  a new record (newPrim) outside the functions proved to fill theirs
    6  a newArray outside the functions proved to fill theirs
    2  an unchecked write to a fixed-length array
    1  an unchecked copy to a fixed-length array
    1  an unchecked read of a fixed-length array
    1  an unchecked read of an array
    1  an unchecked write to an array
  2270 are outside the model, or use names their test binds
2687 of them are accepted under option Safe at the type they were compiled at
  1236 are in the safe subset with the registry, as checked_program_memory_safe has it
  0 are not
  1451 are outside the model, or use names their test binds
527 are accepted under option Safe as another expression than the one compiled (an array index gives an optional value, and an element is assigned with its index compared whatever the compiler was told)
  16 are in the safe subset with the registry, as checked_program_memory_safe has it
  1 are not, for having (an expression can have several):
    1  an unchecked read of an array
  510 are outside the model, or use names their test binds
451 are refused under option Safe
  93 are in the safe subset with the registry, as checked_program_memory_safe has it
  49 are not, for having (an expression can have several):
    21  an unsafeSetLength outside the functions proved to set theirs
    12  a new fixed-length array (newPrim) outside the functions proved to fill theirs
    9  a new record (newPrim) outside the functions proved to fill theirs
    6  a newArray outside the functions proved to fill theirs
    2  an unchecked write to a fixed-length array
    1  an unchecked copy to a fixed-length array
    1  an unchecked read of a fixed-length array
    1  an unchecked write to an array
  309 are outside the model, or use names their test binds
  the refusals:
    96  calls regexCaptureTrace, which reaches a name the option refuses
    56  names unsafeCast
    47  names saelem
    41  calls fgWas, which reaches a name the option refuses
    41  names newPrimZ, saelem
    37  does not type (an array index gives an optional value, and the expression uses or assigns the element)
    18  names newArrayZ
    12  names newPrim
    12  names newPrim, saelem
    11  calls newBitvec, which reaches a name the option refuses
    10  calls newpen, which reaches a name the option refuses
    10  calls selectKeysFrom, which reaches a name the option refuses
    9  names unsafeSetLength
    7  calls initCSeq, which reaches a name the option refuses
    7  names newArray
    6  calls mapRange, which reaches a name the option refuses
    6  calls takeS, which reaches a name the option refuses
    5  calls selectRange, which reaches a name the option refuses
    5  names newPrimZ
    3  names newPrimZ, saacopy, saelem
    2  calls darr, which reaches a name the option refuses
    2  names newPrim, saacopy
    2  names newPrimZ, saacopy
    1  calls copyToSA, which reaches a name the option refuses
    1  calls regexCaptureChars, which reaches a name the option refuses
    1  calls ucFTakeNStep, which reaches a name the option refuses
    1  names newArray, saelem
    1  names newArray, unsafeSetLength
    1  names newPrimZ, unsafeCast
option Safe refuses each name the model's unwritten memory, set lengths and unchecked indexes of fixed-length arrays are written from (newArray, newPrim, newPrimZ, unsafeSetLength, saelem, saacopy), has elementM in place of element, and leaves salength and length
517 translations by option Safe of the expressions it accepts at another type, compiled and run:
  8 agree on type and value
  4 agree on type (the result is not a constant to compare)
  504 agree on type (uses names its test binds, so nothing to run)
  0 differ
  1 are outside the model
  of the closed ones the model types, 12 are in the safe subset with the registry, as checked_program_memory_safe has it
  0 are not
  12 of the closed ones the model types index an array through elementM as the model has it (elementMFn)
  ([1, 2, 3])[arrayIndexFrom(3)] is translated to the term safeIndexEx
every term counted in the safe subset is one Term.safeNB accepts (checked_program_memory_safe), and no other is
every closed expression option Safe accepts that the model types, as it is or as the option translates it, is one checked_program_memory_safe is of
```

The second half is what the compiler makes of each expression under
`option Safe`, which the tests compile without. The export records it
(`HOBBES_LEAN_SAFE`): the expression is put through the option's translation
and typed a second time, by the compiler that compiled it, with the
instances the option withholds withheld. An expression the option accepts
at another type is not the expression its test compiled, and neither is one
that assigns to an element of an array where its test's compiler was told
not to compare indexes (`cc::checkArrayBounds(false)`): under the option the
indexes of the place assigned are compared whatever the compiler was told,
and the term written for the option's translation has them checked (`aset`,
`acell`, `aidx`). The functions of the boot scripts compare their indexes
whatever such a compiler was told, so only an index in the expression it
compiled itself can be without a comparison; an expression that still has
one is counted on its own, and is not one the theorem is asked of
(`unchecked` in the file). What the option
makes of such an expression is compiled as well, and run where it is closed and inside the
model; the last lines of the count are those, typed and run by the model as
a test's expression is (`safecase`, `safeopen` and `safeskip` in the file).
An optional value of a primitive type is compared as a value. With that the
export took 2,070 seconds where it had taken 1,778, on a machine that was
doing other work. Three things come of it:

- The option refuses a name wherever it is written, and a function whose
  definition reaches one unless the function is marked `SAFE`. `newArrayZ`
  and `newPrimZ` are on its list. When this was measured so were five
  functions of the boot scripts that are shown here to fill what they
  allocate: `newBitvec`, `selectRange`, `mapRange`, `takeS` and
  `selectKeysFrom` were refused by name, where `repeat`, `map` and
  `selectKeys` were not. The five are marked `SAFE` now, on the strength of
  those proofs; the loops they call are still refused.
- The option has an array index give an optional value (`element` is
  written `elementM`), so `[1,2,3][1]` has the type `(() + int)` under it,
  and an expression that uses the element, or assigns to it, has another
  type or none. The model's checked index is the one the compiler makes
  without the option, which stops with an error. The index the option makes
  is `elementMFn` (`HobbesCore/SafeIndex.lean`), which does not: the 12
  translations that are closed and that the model types all index through
  that term, the 8 with a value to compare return what the model computes,
  and the 504 that use names their tests bind have the compiler's type in
  the model. Before, the option's answer for those 527 expressions was set
  beside the term compiled without it, and 17 of those were typed.
- An assignment to an array element does not type under the option. The
  translation rewrites the left side of an assignment as it does any other
  expression, so `xs[1] <- 7` is `elementM(xs, 1) <- 7` and fails with
  "Cannot unify types: (() + int) != int"; where the right side is itself an
  index (`xs[0] <- xs[1]`) the two sides have the same type and it fails
  later, with "Cannot assign to non l-value". A record member can be
  assigned (`r.x <- 3`). So code compiled under the option cannot write to
  an array it was given, only make arrays through the functions the option
  accepts, and the model's `aset` is not something a Safe program has.
- Every closed expression the option accepts as it is, and the model types,
  is a term `checked_program_memory_safe` is of, and the count fails if one
  is not. Seven were not, each for a function of the boot scripts that was
  not in the registry: `convert` at a record with a record inside it (six),
  and `fmap` over a fixed-length array. (`range` at `int`, `fixedRange`, and
  `foldGroups` and `mergeGroups` at keys that are not `long` were more before
  that.) `convert` and `flip` at a record are a function made for that record
  from a chain of code for its members (`newInto`, `newIntoN`), which runs
  while the new record has some members written and not others; `fmap` over
  a fixed-length array calls the function it was handed while its new array
  is part filled. `SoundM` marks arrays that are being filled and has no mark
  for a record or a fixed-length array, and does not need one: code that
  cannot reach an object runs the same way whatever the object holds
  (`HobbesCore/Unreached.lean`), so the theorem for a call holds with the
  record marked and part written. With that `newInto` is in the registry as
  a family (`HobbesCore/RegistryInto.lean`), which is `convert` at a record
  or a tuple with no record inside it, and `flip`; `fmap` over a fixed-length
  array is in it (`HobbesCore/RegistryFixedMap.lean`), its loop now bounded
  by the array it writes; and the chain for a record with records inside it
  (`newIntoN`), which leaves a record that was never written where nothing
  can reach it, has a theorem of its own for the expressions that read
  members of what it returns (`HobbesCore/RegistryNested.lean`).
- The option's list has the names the model's terms outside the subset are
  written from. The exporter asks the compiler what the option makes of
  `newArray`, `newPrim`, `newPrimZ`, `unsafeSetLength`, `saelem`, `saacopy`
  and `element` (and of `salength` and `length`, which it leaves alone), and
  writes the answers to the same file (`deny` lines); the count fails unless
  the first six are refused and `element` is written `elementM`.

### The definitions the boot scripts mark SAFE

`option Safe` refuses a function whose definition reaches a name on its
list, unless the definition is marked `{-# SAFE name #-}`, and it does not
look inside a definition that has the mark. The count above asks the checker
about the expressions the tests compile, which call some of the marked
definitions. `lake exe difftest --safemarks` asks it about every one of
them, whether a test calls it or not.

`difftest.sh` takes the marks from the boot scripts themselves, and the
exporter (`difftest/safemarks.C`) writes the names the compiler holds as
marked, which have to be the same names, and the term of each definition. A
definition written for any type, or for any instance of a class, is a term
only at one, so `difftest/safemarks.txt` names each at particular types
(`all :: (int -> bool, [int]) -> bool`), and at more than one where the
instances differ: at keys that are `long` and keys that are text, over an
array and over a fixed-length array. Every marked name has to be there. A
definition is confirmed at a type where the model gives its term the
compiler's type and `Term.safeB` accepts it: it is a function of the
registry, or its indexes are compared and what it allocates is inside
functions of the registry. `Term.safeB` is what
`checked_safe_program_memory_safe` asks of a program, and it accepts a call
whose function and argument it accepts, so a program made of confirmed
definitions and other accepted terms is one the theorem is of.

```
66 definitions of the boot scripts are marked SAFE, named at 91 types
  31 are functions of the registry (Filling)
  42 are not, and Term.safeB accepts them: their indexes are compared and what they allocate is inside functions of the registry
  18 are not confirmed
marked SAFE, not yet confirmed:
  (each of the eighteen, with what keeps it out)
49 of the 66 are confirmed at every type they are named at, 5 at none
the definitions that are not confirmed are the 18 of lean/difftest/safemarks-unconfirmed.txt, and no other
```

The ones that are not confirmed are kept as a list,
`difftest/safemarks-unconfirmed.txt`, a line for each with why, and the check fails unless what it
finds is exactly that list: a definition that is not confirmed and not on
it fails the check, and so does one on it that is now confirmed, which has
to come off. It is what is left to do, and nothing on it is known to be
wrong:

- `defElementsWith`, which fills a new array through a function it is
  handed. `elements` at an array, which calls it, is in the registry; the
  definition on its own has no proof.
- `foldGroups`, `foldGroupsC`, `mergeGroups`, `mergeWith`, `cmergeWith`,
  `selectKeys` and `selectKeysFrom` at keys compared by a function that
  reads them, such as text, and `preJoinBy` at such keys, which calls two of
  them. At keys of a primitive type they are in the registry.
- `partition` and `partitionC`, which group by a truth value. The prelude
  orders truth values by a function (`if x then false else y`) and not by
  an operator, so `foldGroups` at such keys is with the ones above.
- `zip`, `zipWith` and `selectB` over a fixed-length array, where the
  registry has them over an array.
- `slice` over a fixed-length array, `unique` and `whereP`, whose terms the
  model does not have: they use `saelem` as a value, `unsafeCast`, and the
  operator `bnot`.

What this does not reach is the members of instances: a definition is
checked at the types the list names it at, and a member of an instance that
a Safe program can call at another type (`element`, `elements` and `size`
at a string or at a stored sequence, `convert`, `fmap`) is not looked at
here unless one of those terms has it.

A match on a truth value, which `partition` has, is compiled to a switch
over it. The exporter had no term for that and now writes it as tests of
the value and of its negation, for every expression it writes; the model
gives the two definitions the compiler's types with it.

### Terms the model makes

The test expressions are what people thought to write. `lake exe difftest
--generate N --seed S` has the model make terms of its own: closed, well
typed by construction, and evaluated in the model first, so that only terms
the model runs to a value are kept (about a quarter divide by zero, shift
too far or read past the end of an array, and are dropped: compiled, the
all three stop with an error, which
this does not compare yet). `difftest.sh` reads each back as an expression, compiles
it and runs it. The compiler has to accept every one, at the model's type,
and the code has to return the model's value. A result that is not a number
counts as equal to any other.

A term is built from a result type down, with constants at the edges of
their types and every operator the model has but those on `float`, and uses
`if`, `let`, records
and tuples and their members, arrays and their elements and lengths,
fixed-length arrays that are made, written in full and then read,
variants and `case`, functions and calls, and recursive functions that count
down. `difftest.sh` checks 2,000 from one seed on every change, so a failure
there is one the change made. `.github/workflows/lean-nightly.yml` checks
50,000 from a new seed each night, and names the seed when it fails.

What the generator does not make yet: a function that uses a variable from
outside itself. Compiled, that is a closure, a package of code and
environment, where the model's term has a plain function, so the two would
not have the same type. Nor does it make existential or recursive types, or
anything that goes through a type class. Those are where the compiler does
the most, and the test expressions still cover them better than this does.

The first run found a compiler bug. A record made from a member of a constant
record, as in `({x={a=1,b=2L}, y=103L}.x, 7L)`, was built from the wrong
bytes and came out as `({a=1, b=2}, 103)`; where the misread member was a
function, the compiled code jumped to it (`Structs` in `test/`).

### A disagreement the model found

`difftest/divergences.txt` lists expressions the compiler accepts and the
model's rules reject, and `difftest.sh` checks that each still does. The list
is empty now. It held one:

```
unpack a = ((\x.\y.x+y)(10)) in
unpack b = ((\x.\y.x*2L+(y::long))(7L)) in
a.0(b.1, 5)
```

`a` and `b` are closures: packages of code and an environment whose type is
hidden. This applies `a`'s code to `b`'s environment. The compiler accepted
it, and the compiled code read the `long` in `b`'s environment as the `int`
`a`'s code expects, returning 12. The cause was that the compiler typed the
variable an `unpack` binds by putting one fixed stand-in type where the
hidden type goes, so every unpacked package appeared to hide the same type.
The model's `unpack` rule gives each package a fresh type variable, which is
what keeps `preservation` true, and rejects the expression. The compiler now
gives each `unpack` a hidden type of its own and rejects it too
(`Existentials` in `test/`).

## Type classes

The calculus describes a program after its constraints are resolved.
`HobbesCore/Classes.lean` describes the step before, for class constraints.

Hobbes does not pass dictionaries. An expression that uses an overloaded
name has a constraint in its type, and once the constraint's types are known
the compiler finds the instance they select and puts the instance's
definition of the name where the name was. An instance with type variables
or constraints of its own (`instance (Show a) => Show [a]`, an instance
generator in the compiler's terms) is matched against the types, and its
constraints are resolved the same way at the types the match gives.

The model takes an overloaded name to be a term variable. An expression with
constraints is a term typed in a context that has a variable for each member
of each constraint; `Resolves W cs ds` says that the definitions `ds` are
what the constraints `cs` resolve to in the classes and instances `W`; and
resolving the expression is substituting them. `resolve_sound` is then the
substitution lemma of the calculus, applied once the definitions are known
to have the members' types, and that is by induction on how they were found
rather than on a term.

`resolve?` is a search for a resolution, in the order the compiler searches
(`TClass::matches`): a declared instance for exactly the types first, which
has to be the only one; otherwise the generators in the order they were
stated, the first whose pattern matches and whose constraints resolve.

A class can state a functional dependency (`class Array a b | a -> b`: the
first type decides the second), and then an instance may need a constraint
with a type variable that its own pattern does not give, as in `instance
(Array as a, Show a) => Show as`. The compiler asks the class for the
instance at the types it knows and takes the rest from the one it finds
(`TClass::refine`). The search does the same: `answer?` takes a constraint
with only some of its types known, when a dependency of the class decides
another from those, and what an instance needs is gone through until every
variable is found or nothing more can be. A dependency changes how a
resolution is found and not what one is, so `Resolves` does not mention it:
an answer carries the fact that it is a resolution (`Answer`), and the types
found are checked against the instance once they are all in.

An instance for a recursive type needs itself: `Show` of a list needs `Show`
of what a list unrolls to, which needs `Show` of the list. The compiler takes
a constraint to hold while it resolves what the constraint's instance needs
(`TClass::matches` keeps what it is trying in a memo), and the functions it
makes for the members then call one another. `Resolves` has the constraints
that are taken to hold as well: one of them resolves to its own names
(`assumed`), and an instance whose needs were resolved with its own constraint
taken to hold has its members tied together (`recur`). The calculus has one
recursive function at a time (`fixfn`) and needs no more for this: the
members become one recursive function from unit to the record of them all
(`knot`), in which a member is that member of the function applied again.
`knot_typed` says the members made that way have the types they had. The
search takes every constraint whose types are all known to hold while it asks
for what the instance needs.

### Whether the search finds every instance

`resolve?_sound` says that what the search finds is a resolution. The other
direction, that it finds one whenever there is one, is false as it stands.
`HobbesCore/ClassesComplete.lean` has four worlds (`Unfound`), each with a
constraint, a resolution of it, and a proof that no search finds one:

| World | Why the search finds nothing | Proved |
|---|---|---|
| `twice` | Two declared instances are for the same types. The search wants the declared instance for a constraint's types to be the only one. | `twice_no`: no instance, at any fuel |
| `under` | An instance's pattern has a variable under a recursive type. A match looks for the same type there, not for the variable. | `under_no`: no instance, at any fuel from 3 |
| `ungiven` | An instance needs a constraint with a variable that neither its pattern nor a dependency of a class gives. A resolution may take any type for it, and the search has none. | `ungiven_no`: no instance, at any fuel from 3 |
| `endless` | The search for what the first generator needs does not end. The search then has no answer, and does not go on to the second generator, which needs nothing. | `endless_stuck`: no answer, at any fuel |

What is true is proved in two parts.

**Plain instances.** An instance is plain (`Inst.plain`) when matching its
pattern is all the search needs to find its types: it takes no record or
variant type apart and asks for no function of types, each of its variables
is in its pattern where a match looks for one (`Ty.binds`; not under a
recursive or existential type or in a fixed-length array, `Ty.matchable`),
its types have no other variable, and, if it has no variable at all, it
needs nothing. `World.plainOn W S` says of some classes `S` that every
instance of one of them is plain and needs only constraints of them, and
that no two declared instances are for the same types. Then:

- `resolve?_no`: a search for constraints of those classes that ends without
  an instance ends so only where the constraints have no resolution.
- `resolve?_complete`: so constraints that have a resolution are resolved by
  every search that ends, that is, that does not run out of fuel.
- `resolve?_decides`: so a search that ends finds a resolution if and only if
  there is one.

The proof follows the search: with every variable bound by the match
(`Ty.match?_agree`), each constraint the instance needs is asked once with
all its types known, and a resolution of it is found or the search does not
end, by induction on the fuel. A resolution may take a constraint to hold at
other points than the search does; the search takes more to hold, never
fewer, and that is all the induction needs (`Within`). The instance the
search uses need not be the one of the resolution it was given: where two
generators would both do, it uses the first.

That the search ends is a hypothesis, and `endless` is why it has to be one:
nothing proves that a search ends, and a run of it shows whether it did.
There is also no bound on the fuel in terms of the resolution, for the same
reason: the search may spend its fuel on an instance the resolution does not
use.

**A check that there is no resolution.** The prelude's instances over every
record and variant type are not plain, and for them the search's ending
without an instance proves nothing by itself. `refute` is a second, simpler
function, which says of a constraint that it has no resolution at all, and
`refute_sound` proves it right in every world, with no hypothesis. It goes
through every instance of the class, in no order, and wants each ruled out
by something that holds of every resolution: the pattern does not match the
types, two types the instance wants the same cannot be, a function of types
it asks for gives nothing or something else, two types it wants apart are
the same, or a constraint it needs has no resolution, by the same check. It
takes nothing from the places where the search looks for a type
(`Inst.guesses`), which say nothing about what a resolution is. A constraint
can be given to it with only some of its types, and then what it says is for
every constraint with those. `refute_none` puts the two together: a
constraint that `refute` rules out has no resolution, and so no search finds
one.

`difftest --resolutions` runs both on what the compiler resolved, as below:
it says of each constraint whether its class is in a plain part of its
world, and runs `refute` on each constraint the search found no instance
for.

### Checking the choice of instance

`difftest.sh` also checks that search against the compiler. While the tests
run, `difftest/resolutions.C` writes each answer a class gives when it is
asked for the instance at some types (`TClass::observeResolutions`), together
with the class's declared instances and generators and those of every class
its generators need. `lake exe difftest --resolutions` builds the model's
table from that, runs `resolve?` on the constraint, and compares the instance
it chooses with the one the compiler chose. Over the test suite:

| | Constraints |
|---|---|
| Resolve to the instance the compiler chose | 32,855 |
| Have no instance, as the compiler found | 1,429 |
| Differ | 0 |
| Differ as expected (the ill-typed instance below) | 1 |
| Outside the search | 0 |

The search ended on every one of them. Of the 34,284 that agree, 29,580 are
of a class in a plain part of its world (`World.plainOn` of the classes its
instances come to), where `resolve?_complete` applies: 29,565 that resolve
and 15 that have no instance, and so no resolution. Of the 1,429 that have
no instance, `refute` rules out 1,427, the 15 among them: those have no
resolution at all in the model's table. The two it does not rule out are of
`TableFormat` and `PrintableAsTable`. So for 34,282 of the 34,285
constraints the search found an instance or there was none to find. For the
other 3,290 that resolve outside a plain part, that the search found an
instance is what the run shows, and no theorem says it had to.

For `refute` to see that a type is not a record or a variant, an instance
that takes one apart says what `recordOk` and `variantOk` ask of the first
member twice: once as the check of all four types, and once as what the
type's first label and first type are, which are functions of the type
alone. That second saying is assumed and not proved. It is added where the
harness reads the instances (`readWorld` in `DiffTest.lean`), for the
instances over every record and every variant, on the reading that a first
label and a first type that pass `recordOk` or `variantOk` can only be the
ones the type has; no theorem says that the two sayings agree, and what
`refute` rules out with them is ruled out on that reading.

The lines of the file are checked at the same time, one task each, and the
check takes about half a minute on eight cores. With `HOBBES_LEAN_PROFILE`
set it also writes where the time went: the time by class, and each line
that took more than 0.3 seconds.

What this compares is the choice, not the definitions: the members of an
instance are not written out, and each instance is given a member that only
says which instance it is. That the definitions are well typed, which is what
`resolve_sound` assumes, is checked apart from this (see
[Checking the members of instances](#checking-the-members-of-instances)).
A class whose test declares an
ill-typed instance on purpose is listed in `difftest/resolutions-known.txt`:
the compiler drops such an instance when it types the members, and the table
still has it.

A type is written for this as a bare tree of constructors, since choosing an
instance only compares types. That takes in the types the calculus leaves out
(fixed-length arrays, type-level numbers and strings, opaque pointers).

An instance that asks for two types to differ (`a != b`, as the arithmetic
classes' instances between two number types do) is covered: `Inst.apart`
holds the pairs, and the instance is for the types where they differ.

So is an instance that takes a record, tuple or variant type apart
(`r={lbl:h*t}`, `r=(h*t)`, `v=|lbl:h+t|`, as the prelude's instances over
every record or variant do). Taking a type apart says that two types are the
same, the type and the one made of its first member and the rest:
`Inst.same` holds the pairs, and the search binds the variables of one side
by matching it against the other.

What is left of a record type after its first member is not a shorter record
type. It is the same type with that member hidden, so that the rest is laid
out as before: after `a`, `{a:int, b:long}` leaves `{.pa:int, b:long}`, and
when no member is in sight what is left is unit. A variant type is taken
apart the same way, down to void. `DiffTest.lean` writes a record type for
the search as its first member in sight, with the hidden ones before it, in
front of what is left, so that the two sides of such a pair are the same
tree. A variant's constructors are written without their numbers, which the
compiler counts again from the start in what is left.

An instance can also need a type that the compiler works out from others,
and these kinds of that are covered. The world has functions of types
(`World.fns`), and an instance says which of its types is which function of
which others (`Inst.finds`); `DiffTest.lean` has the functions, written from
the compiler's:

- `Data t r`: `r` is the type that the name `t` stands for, one step on
  (`repTypeStep`). The export has what each name stands for apart from the
  types, because two types of one name are the same type to the compiler
  whatever each stands for.
- `IsoRecur t u`: `u` is the recursive type `t` unrolled once.
- A record or tuple type made of a head and a tail (`{lbl:h*t}=r`,
  `(h*t)=r`), the other way round from taking one apart. The head goes where
  the last hidden member of its name is, if the tail has one, and in front
  otherwise (`consMember`), and the constraint holds of a type whose members
  in sight are those, whatever is hidden. So the type is not a function of
  the head and tail alone, nor the tail of the type: what the instance asks
  to hold is the compiler's test (`RecordDeconstructor::satisfied`), and
  where the search looks for whichever of the two is not known is given
  apart from it (`Inst.guesses`), with no bearing on what a resolution is.
- A variant type made of a constructor and what is left (`|lbl:h+t|=v`), the
  same way (`VariantDeconstructor::satisfied`).
- `VariantTrunc v e`: `e` is the variant type `v` with nothing in its
  constructors (`truncEnumType`).
- `HasField r l t` at a record or tuple type `r`: `t` is the type of its
  member named `l`, or of the member in sight at place `l` when `l` is a
  number. The other things a member can be looked up in (an array's length,
  a file's variables, a type with a `SLookup` instance) are not covered: the
  function has no answer there, so an instance the compiler chose through
  one would show as a difference, and the tests have none.
- `SizeOf t n`: `n` is the size in bytes of a value of type `t`. The layout
  rules are the compiler's (`sizeOfF` and `alignment` in `lang/type.C`,
  `Record::size`, `Variant::size`): each member of a record at the next
  multiple of what its type is aligned to, the record ending at a multiple
  of the strictest of those after its last member that takes any room; a
  variant as its tag, then room for its largest constructor; a fixed-length
  array as its length times its element; a pointer for an array, a function,
  a recursive type and an opaque type kept behind one. The sizes are those
  of the platforms Hobbes runs on (a pointer and a `long` are 8 bytes). An
  opaque type is written with its size and whether it is kept in place,
  which are part of which type it is.

  A record that holds an opaque type in place gives it as the pointer to it
  when the record is taken apart (`normIfOpaquePtr`), so a record type is
  kept with both types for each member: the one it is laid out by and the
  one an instance sees.

  Which instance is chosen seldom turns on a size, so the choice does not
  show whether the size was worked out right: with `int` taken as 5 bytes
  the check above gives the same counts. The export therefore also has the
  compiler's size of each type a class was asked about, and the driver
  compares the model's size with it: 2,901 types (1,659 of them records and
  432 variants), none differing. With `int` as 5 bytes 944 differ, with no
  padding before a record's members 48, and with a variant not rounded up
  to its alignment 6.

A constraint is outside the search when the search comes to a generator that
needs any other constraint which is not a class constraint, whether or not
the generator would have been the one chosen. The kinds below are all that
the prelude and the tests use, so no constraint is outside it now.

The constraints a class states for itself (`class (Eq a) => Ord a`) are
covered. The compiler has them hold wherever an instance needs the class, so
they are added to what each such instance needs.

Two things the check showed about the compiler, neither a fault:

- Declaring an instance again for the same types replaces the earlier one
  without a word. The compiler does it itself, for the `Convert` instances
  it declares between a named type and the type it stands for (`cc.C`).
- The order in which generators are stated seldom matters. Trying them in
  the opposite order changed the instance chosen for 2 of the 12,284
  constraints of the `Storage` tests.

### Checking the members of instances

`resolve_sound` assumes that every instance's members have the types the
class states. The compiler does not type the members of an instance with
type variables as they are written: it types them each time it makes an
instance from one, at the types the instance is made for, and writes a
function for each member that is a function. Those functions are what an
overloaded name is replaced with, so they are what has to be well typed.

`difftest.sh` has each of them written out (`HOBBES_LEAN_MEMBERS` in
`difftest/export.C`), whether or not a test expression inside the model uses
it, and has `infer` give it the type the compiler gave it. One that uses a
name from outside it (a function that reads a connection does) is written
with a variable for that name wherever it is used, so an expression that
calls it is typed as one that uses the name. Over the test suite:

| | Functions |
|---|---|
| Agree on type | 8,933 |
| Agree on type; uses names from outside it | 1,635 |
| Differ | 0 |
| Outside the model | 72 |

Those outside mostly use a name the model has nothing for (52) or take a
member of a reference into a storage file (11).

A member that is not a function (one defined as another name, or as a
value) is not written a function for, and is not checked here.

## String literals

`HobbesCore/StringLiteral.lean` is separate from the calculus. It is about
`hobbesStringLiteral`, which writes a string as a double-quoted Hobbes
literal, and about the parser reading that literal back.

The file transcribes three C++ functions onto lists of bytes:

| Lean | C++ |
|---|---|
| `escape`, with `escapeByte`, `hex`, `nyb` | `hobbesStringLiteral` in `lib/hobbes/eval/funcdefs.C`, and `str::hex`, `nyb` in `lib/hobbes/util/str.C` |
| `trimq` | `str::trimq` in `include/hobbes/util/str.H`, with its default quote character |
| `unescape`, with `denyb` | `str::unescape` and `denyb` in `lib/hobbes/util/str.C` |

`readLiteral tok` is `unescape (trimq tok)`, which is what each `"stringV"`
production in `lib/hobbes/read/pgen/hexpr.y` does with a string token.
`unescape` has every case of `str::unescape`, including the ones
`hobbesStringLiteral` never writes: `\0`, a backslash before any other
character, `\x` with fewer than two characters after it, and a backslash at
the end.

| Theorem | Statement |
|---|---|
| `unescape_escapeBody` | For every list of bytes `s`, `unescape (escapeBody s) = s`: undoing the escapes in what `hobbesStringLiteral` writes between the quotes gives `s`. |
| `readLiteral_escape` | For every `s`, `readLiteral (escape s) = s`: taking the quotes off the whole literal and undoing the escapes gives `s`. |
| `splitBody_escapeBody` | For every `s` and `r`, `splitBody (escapeBody s ++ '"' :: r) = some (escapeBody s, r)`: reading on from the opening quote, with a backslash taken to escape the one character after it, the first quote outside an escape is the literal's closing quote, whatever text `r` follows. |
| `unescape_length` | For every `s`, `unescape s` is no longer than `s`. `unescape` is a function of the bytes of `s` alone: where a string ends in `\x` or `\x` and one digit, the digits that are not there are taken as zero (`unescape_cut_short`). |

The first two depend on `str::hex` always writing two digits. `str::unescape`
takes the two characters after `\x` as digits whatever they are, so an escape
of one digit would take the next character of the string with it. The
lemma `hexByte_nyb` checks all 256 bytes: the two digits written for a byte
are read back as that byte.

These are proofs about the transcription, not about the C++. What ties the
two together is `TEST(Str, HobbesStringLiteralRoundTrip)` in `test/Str.C`,
which runs the C++ on the inputs the proofs turn on: an escaped byte followed
by hex digits, a backslash followed by `x41`, by `n` and by a quote, strings
that end in a backslash, quotes in each position, every string of one byte,
and every string of two bytes. For each it checks what the theorems say:
`str::unescape(str::trimq(literal))` is the string, and the literal's body
ends at its closing quote. The named cases, the one-byte strings, and 256
longer strings that between them put every ordered pair of bytes side by
side are also compiled as Hobbes expressions and compared with the original
bytes. Compiling each of the 65536 two-byte strings separately would take
several minutes, so those are read back with the two functions only.

The stage `string literals` of `difftest.sh` compares the three functions
with the model's on strings nobody wrote as a literal. The group
`LeanStrLit` (`lean/difftest/strlit.C`) gives `str::unescape`, `str::trimq`
and `hobbesStringLiteral` (as the compiler binds it) each of 10,325 strings:
every byte alone, after a backslash, between quotes and in each place of a
hex escape, whole and cut short; strings that end in a backslash or part of
the way through an escape; and 8,000 made at random of backslashes, quotes,
the letters of the escapes, hex digits and any byte. `difftest --strlit` has
the model's `unescape`, `trimq` and `escape` make something of each, and all
30,975 results are the same bytes.

The transcription leaves out two things. A C++ `char` may be signed, and the
Lean bytes are not; `denyb`'s comparisons and the sum `str::unescape` stores
in a `char` come out the same either way. And `splitBody` is not the lexer.
The lexer's rule for a string token is the regular expression
`\"(\\.|[^"])*\"` in `lib/hobbes/read/pgen/hexpr.l`, of which flex takes the
longest match, and `[^"]` matches a backslash too. A literal standing alone
is its own longest match, which is the case the test compiles.
`splitBody_escapeBody` says more, for text after the literal, than the lexer
delivers: a literal whose string ends in a backslash ends in `\\"`, and when
another quote comes later in the same source text the longest match runs on
past the closing quote. `"a\\" ++ "b"` does not parse today for this reason.

## Type descriptions

`HobbesCore/TypeCodec.lean` is separate from the calculus too. It is about
`encode` and `decode` in `lib/hobbes/lang/type.C`, which write a type as
bytes and read it back. A storage file holds its types that way and a
network session sends them that way, so `decode` reads bytes that came from
outside.

| Lean | C++ |
|---|---|
| `Desc`, `Descs`, `Members` | A type as its description has it: the sixteen kinds of `MonoType`, with each number as the bytes written for it |
| `encode`, with `writeStr`, `writeBool`, `toLE` | `encodeMonoTypeF` and the `write` functions |
| `readBytes`, `readNum`, `readBool`, `readStr`, `readStrs` | `ensureAvail` and `readF<T>::read` |
| `decodeFrom`, with `readDescs`, `readMembers` | `decodeFrom` and the sixteen functions it calls; its first number is how many levels of nesting are left of `maxDecodeNesting` |
| `decode` | `decode(const std::vector<unsigned char>&)` |

`slice inp n k` is the only thing in the file that looks at what a buffer
holds, and it cannot be written without a proof that `n + k` is no more than
the buffer's length. That the file compiles is the proof that no read in it
is outside the buffer.

| Theorem | Statement |
|---|---|
| `decodeFrom_advances` | Whatever the bytes are and wherever in the buffer the reading starts, if `decodeFrom` gives a type, it ends inside the buffer and at least four bytes on from where it started. |
| `readDescs_count`, `readMembers_count`, `readStrs_count` | Each loop of the reader goes round as many times as a number in the bytes says. If a loop ends with what it read, the buffer had at least four bytes left for each time round (sixteen for a member, eight for a name), so a count the buffer has no room for is refused, and no loop goes round more times than a quarter of the buffer's length. |
| `decodeFromC_reads`, `decodeReads_le` (`HobbesCore/TypeCodecCost.lean`) | The theorems above are about a reading that gives a type. This one is about every reading. `decodeFromC` is `decodeFrom` with a count kept of the reads it starts (a number, a flag or a name, whether the read is made or refused, and a call refused for its depth), and `decodeFromC_fst` says it gives what `decodeFrom` gives. Whatever the bytes are, however deep the reader may go, and whether it ends with a type or a refusal, the reads it starts from a place in the buffer are at most one more than the bytes from there to the end: `decode` starts at most `inp.length + 1`. Every call of `decodeFrom` and every time round a loop begins with a read, so a count of 2^64 - 1 is followed no further than the bytes go. |
| `decodeFrom_encode` | For every type `t` that nests no deeper than the reader will go, and all bytes `pre` and `rest`, reading `pre ++ encode t ++ rest` from the end of `pre` gives `t`, and ends where `rest` starts. |
| `decode_encode` | `decode (encode t ++ rest) = t` for every type `t` that nests no more than 2000 levels deep. |

The last two are about types whose numbers fit the bytes they are written
in (`Desc.Fits`), as a `size_t`, an `int` and a `long` do.

What the C++ does with a description once it has read it is not in the
model. It refuses some: a built-in type given a representation of its own, a
tuple whose members are named out of order, two constructors of a variant
with one number and different payloads, a fixed-length array of negative
length. It reads `fileref` and `darray` in another form. And it decodes the
expression a quoted expression holds, which is another reader. None of that
reads a byte of the buffer. So `decode_encode` is about the bytes: a type
`decode` in the C++ refuses, or reads in another form, is one the model
reads back as it was written.

These are proofs about the transcription. What ties it to the C++ is the
stage `type descriptions` of `difftest.sh`. The group `LeanTypeCodec`
(`lean/difftest/typecodec.C`) has `encode` write 988 types: about forty
made to have every kind of type among them, some 210 made at random of the
kinds a storage file holds, and the type of everything the prelude binds. It writes each one's bytes, the same bytes cut short at up
to 96 lengths, up to 48 copies with one byte changed, and copies with
one of the lengths and counts in them changed (each of up to twelve of them
set to 0, to 1, to one less and to one and three more than it was, to 2^63
and 2^64 - 1, and to what would take the read just to the end of the buffer
and one past it: some 60,000 buffers), each with what
`decode` made of it: a type, or one of its three refusals while reading
(the bytes run out, a kind of type that does not exist, nested too deep), or
a refusal for what the description says. `difftest --typecodec` has the
model read every buffer. For the bytes `encode` wrote, it has to read them
to the end and write the same bytes for what it read. For the others it has
to give what `decode` gave, unless that was a refusal for what the
description says, which the model does not have. Of 155,662 buffers, 988 are
as written and read back to the same bytes, 148,745 others agree, none
differ, and 5,929 are refused for what they describe.

That comparison found one thing in the C++. A name of no characters that is
the last thing in a buffer was read by taking the address of the element
after the buffer's last, `&in[size]`, which a standard library that checks
its indexes stops the process for. `readF<std::string>::read`, and
`readString` in `include/hobbes/reflect.H`, now take the address from
`data()`. And `decodeFrom` kept its place in the buffer in an `unsigned int`,
which the model's place, a natural number, is not; it is now a `size_t`.

### The reader in `reflect.H`

A program that only reads or writes storage files does so through
`include/hobbes/reflect.H` and `fregion.H`, without the compiler, and
`reflect.H` has a reader of its own for the types a file holds:
`ty::decode`. It reads the same bytes, for ten of the sixteen kinds of type,
to a depth of 512, and it compares each count with the bytes that are left
before it starts on the loop. `rdecodeFrom` in `HobbesCore/ReflectCodec.lean`
follows it line by line.

| Theorem | Statement |
|---|---|
| `rdecodeFrom_decodeFrom` | Whatever the bytes are, if `ty::decodeFrom` gives a type from some place in a buffer, `decodeFrom` gives that type from there, and ends at the same place. |
| `rdecode_decode` | A description `ty::decode` reads, `decode` reads as the same type. A file that a program reads through `reflect.H` and the compiler reads through `lang/type.C` has the same types for both, as far as the reading of bytes goes. |
| `rdecodeFrom_advances` | If `ty::decodeFrom` gives a type, it ends inside the buffer, at least four bytes on. |
| `rdecode_encode` | `rdecode (encode t ++ rest) = t` for every type `t` of the ten kinds that nests no more than 512 levels deep. |

The other way round does not hold, and is not meant to: `decode` reads six
kinds of type `ty::decode` refuses, and reads deeper.

The same stage of `difftest.sh` checks this model. For each buffer, the
group `LeanTypeCodec` also writes what `ty::decode` made of it, and for the
bytes `encode` wrote, whether `ty::encoding` writes the same bytes for what
`ty::decode` read. The model of `ty::decode` has to say the same of each.
`ty::decode` reads 255 of the 1,000 types, and writes the same bytes for
each. Of the other buffers it reads 3,223, refuses 1,346 for a count, 15,456
for bytes that run out and 73,443 for a kind of type it does not have, and
the model says the same of every one.

Writing the model found one thing in `reflect.H` too. Whether a primitive type
has a representation is one byte, which `ty::decodeFrom` copied into a
`bool`. A byte that is neither 0 nor 1 is not a `bool`, and what a program
does with one is not defined. It is now read as a byte and compared with
zero, as `decode` in `lang/type.C` does.

## Expressions on the wire

`HobbesCore/ExprCodec.lean` is about `encode` and `decode` of an expression
in `lib/hobbes/lang/expr.C`. A network server reads the expression of a
request to evaluate one that way, so `decode` reads bytes that came from
outside.

| Lean | C++ |
|---|---|
| `Expr`, `Node`, `Items` | An expression as its bytes have it: its kind and what that kind holds, the type it is annotated with if it is, and the elements of the vectors in it (arguments, bindings, fields, the cases of a `Case` and of a `Switch`) |
| `encode`, `encodeNode`, `encodeItems`, `writeType` | `encode(const ExprPtr&, std::ostream&)`, `encodeExprF`, and `encode` of a vector and of a `QualTypePtr` |
| `readFlag`, and `readNum`, `readStr` of `TypeCodec.lean` | `decode(bool*, std::istream&)`, `decode(T*, std::istream&)` and `ensureAvail` in `util/codec.H`, over the buffer `decode(const bytes&, ExprPtr*)` reads from |
| `readVecC`, `readNamesC`, `readItemsC` | `decode(std::vector<T>*, std::istream&)`: the count, its comparison with the bytes left, and the loop |
| `readTypeC` | `decode(QualTypePtr*, std::istream&)`: the bytes of a type, read by `TypeCodec.decodeFrom` with the levels of nesting the expression has left |
| `decodeFromC`, with `decodeNodeC`, `caseLikeC` | `decode(ExprPtr*, std::istream&)`, `decodeExprNode` and the functions it calls; its first number is how many levels of nesting are left of `maxDecodeNesting`. It keeps a count of the reads it starts |
| `decodeFrom`, `decode` | What `decodeFromC` gives, and `decode(const bytes&, ExprPtr*)` |

As in `TypeCodec.lean`, every read is of bytes that are in the buffer by
construction. The model has what the reader does to what it reads where
that shows in the result: a `switch` with no cases, or with a case whose
value is not a constant, is refused; a function of no arguments is read as
one of an argument `_`, and an application to no arguments as one to `()`
(`Fn::Fn`, `App::App`).

| Theorem | Statement |
|---|---|
| `decodeFrom_advances` | Whatever the bytes are and wherever in the buffer the reading starts, if `decodeFrom` gives an expression, it ends inside the buffer and further on than where it started. |
| `decodeFromC_reads`, `decodeReads_le` | Whatever the bytes are, however deep the reader may go, and whether it ends with an expression or a refusal, the reads it starts from a place in the buffer are at most one more than the bytes from there to the end: `decode` starts at most `inp.length + 1`. A read is a number, a flag or a name, made or refused, a read that the reader of types starts in the bytes of a type an expression carries (counted by `TypeCodec.decodeFromC`), or a call refused for its depth. Every call of the reader and every time round a loop begins with one, so a count of 2^64 - 1 is followed no further than the bytes go. |
| `decodeFrom_encode` | For every expression `e` with `e.Within fuel`, and all bytes `pre` and `rest`, reading `pre ++ encode e ++ rest` from the end of `pre` with `fuel` levels gives `e`, and ends where `rest` starts. |
| `decode_encode` | `decode (encode e ++ rest) = e` for every `e` with `e.Within 2000`. |

`e.Within f` says that `e` and the types in it nest no deeper than `f`
levels, that every length and count in it fits eight bytes and every
constant the bytes of its kind, that each vector holds the elements its
place takes, that a function has an argument and an application one, and
that a `switch` has a case and the value of each of its cases is a constant.

What is not in the model: the type a `QualTypePtr` is read to goes through
`decode` of `lang/type.C`, and what that does besides reading bytes is left
out here as it is in [Type descriptions](#type-descriptions), the decoding
of an expression that a type quotes included. `Switch::Switch` refuses a
`switch` whose cases are not all there without a default, or name one value
twice; the model reads those. The datatype has the kinds of expression the
reader has a case for. So `decode_encode` is about the bytes, and the bound
on reads is on the reads in the one buffer and in the bytes of the types it
carries.

The stage `expressions on the wire` of `difftest.sh` ties this to the C++.
The group `LeanExprCodec` (`lean/difftest/exprcodec.C`) has `encode` write
403 expressions: source text as a compiler reads it and as it is after its
types are inferred, and expressions made at random with every kind of
expression among them, a quarter of their nodes with a type. After each it
writes the same bytes cut short at up to 96 lengths, up to 48 copies with
one byte changed, and copies with one of the lengths and counts in them
changed (each of up to twelve set to 0, to 1, to one less and one more than
it was, to 2^31, 2^63 and 2^64 - 1, and to what would take the read just to
the end of the buffer and one past it), each with what `decode` made of it:
the bytes `encode` writes for what it read, or one of three refusals while
reading (bytes or a count the buffer has no room for; a kind, a flag or a
count that is not allowed; nested too deep), or a refusal for what was read. Eight
more buffers nest expressions, and the types on one, to within a level
either side of the limit. `difftest --exprcodec` has the model read every
buffer. Of 46,336 buffers,
6,812 are read by both, to an expression both write as the same bytes,
38,758 are refused by both for the same reason, and none differ. The other
766 `decode` refused for what they describe, a type that is refused for what
it says or a `switch` that `Switch::Switch` does not take; the model reads
669 of them and refuses 97 for bytes further on.

## Storage files

`HobbesCore/FRegion.lean` is about `readFile` in `include/hobbes/fregion.H`,
which is what opening a storage file does before anything in it is used. A
file starts with a header and a table that says what each of its pages is
for. The table is a chain: where it reaches the end of a page, the last
eight bytes of the page name the page it goes on in. The bindings are in the
pages the table marks for them: each a name, the description of a type, and
where in the file the value is.

| Lean | C++ |
|---|---|
| `readPageData` | `readPageData`, with `ensureTOCPageLink` |
| `readEnvRecord` | `readEnvironmentRecord`, with `ensureLengthInFile` |
| `readEnvPage` | `readEnvironmentPage`, with `ensurePageInTable` |
| `readEnv`, `readFile` | `readFile`, with `assertValidPageSize` |

The file is a list of bytes and its size is their number. The C++ has loops
that go round until the file says to stop; in the model each is given a
number of times it may go round, and says `Err.fuel` if that runs out.

| Theorem | Statement |
|---|---|
| `readFile_ends` | Whatever a file holds, `readFile` never says `Err.fuel`. The table is read in fewer steps than the file has bytes, and the bindings in fewer than a twenty-fourth of that. |
| `readPageData_ends` | The reason for the first: each time round, the loop is two bytes further into a page, or in a page the table has not been in before. `ensureTOCPageLink` refuses a link to a page outside the file or to one the table has been in, and there are only so many pages (`nodup_bound`). |
| `readFile_tocpages` | In a file that is read, the pages the table was read from are all different, and each but the first is a whole page inside the file. |
| `readEnvPage_ends`, `readEnv_ends` | The reason for the second: a binding takes at least twenty-four bytes, and each page of bindings read moves the outer loop on by at least a page. |

The two places the C++ indexes the page table, `f->pages[tpage]` and
`f->pages[p]`, are `pages[tpage]'h` and `pages[p]'h` in the model, which
cannot be written without the proof `h` that the table has that page.

What a binding's type describes is not in this file: that is `decode`,
above. Nor is the writing of a file.

A binding says where its value is, and a value says where the values it
refers to are and how many there are: each an offset or a count read from
the file, which goes through one of three checks before it is used.

| Lean | C++ |
|---|---|
| `dataInFile` | `ensureDataInFile` |
| `countInFile` | `ensureCountInFile` |
| `linksEndInFile` | `ensureLinksEndInFile` |

| Theorem | Statement |
|---|---|
| `dataInFile_iff` | Bytes at an offset pass exactly when they are all inside the file. |
| `dataInFile_maps` | For bytes that pass, the sum `mapFileData` goes on to compute does not wrap, and the pages it maps are in order and no later than the file's last. |
| `countInFile_data` | A count of values that passes has every value inside the file, and its product with the size of a value does not wrap: a count near 2^64, whose product would wrap to something small, does not pass. |
| `countInFile_empty` | A count of values of no size, in a file open to be read, is no more than the file has bytes. |
| `linksEndInFile_of_nodes` | A walk along a chain of nodes that are inside the file and do not overlap is never refused. |
| `linksEndInFile_bound` | A walk that is not refused has taken no more steps than the file has bytes, and one. |

That each reader of a value makes the check it should before it reads is
not proved here: the model has the checks. Some of the readers are modelled
below.

The stage `storage files` of `difftest.sh` ties the model to the C++. The
group `LeanFRegion` (`lean/difftest/fregion.C`) makes nine files. Five are
put together there with page sizes of 256 and 512 bytes: one of 124 pages,
so that its page table runs on from one page into another, and two of 250
and 372 pages whose tables run through three and four pages that are not in
the order of the file. Four are files `fregion::writer` wrote: one with
three series, one with none, one with seventeen series of different types,
and one with series of many values in small batches. It opens each to be
read, and copies cut short and with one byte changed, and writes what
`readFile` made of each: the page size, the page table, the pages the table
was read from and the bindings, or why it was refused. For each file but the
largest it also changes what the reader follows, a number at a time: each
link from one page of the table to the next (to page 0, to the page it is
in, to each page the table was in before, to the last page of the file and
past it, to the largest numbers), each length in a binding (to 0, to 1, to
one less and one more, to what is left of its page and of the file and one
either side, to the largest numbers), and the table's entry for each page
of bindings: 1,377 files. `difftest --fregion` has the model
read every file. Of 5,769 files, the model reads 3,103 to the same page
table and bindings, refuses 2,666 for the same reason, and differs on none.
The group also gives each of the three checks 6,000 sets of numbers, near
nothing, near the file's size and near the largest there is, and the model
passes and refuses the same 18,000.

`HobbesCore/FRegionValues.lean` has readers that make those checks: each
takes a place in the file, from a binding or from inside the file, and maps
some of the file's bytes. Each is a function of the file's bytes that gives
the refusal or the ranges it maps (offset and length), in order. The bytes
of a range are asked of the file one at a time (`readFrom`), and a range
with a byte the file does not have is the refusal of `ensureDataInFile`
(`mapBytes_iff`): the model has no other way to a byte.

| Lean | C++ |
|---|---|
| `loadValue` | `reader::unsafeLoad(pos, datasz)` in `lib/hobbes/db/file.C`, `fileref<T>::load`: `mapFileDataInFile` |
| `loadCounted` | `mapStoredArray` and `reader::unsafeLoadArray` (the count and the values as one block), `mapStoredSeq` (the values alone) |
| `loadDArray` | `reader::unsafeLoadDArray`: the capacity, what is behind it, and the length read out of that |
| `batchBytes` | `batchByteCount` |
| `seriesOpen`, `loadNode`, `isNull`, `canRead` | The constructor of `rseries`, `loadReadState`, `isNullNode`, `canRead` |
| `walk`, `seriesNext`, `SState.followed` | The loop of `ensureReadability` that goes from node to node, `rseries::next`, and the reader's count of the nodes it has gone on to since it was made (`nodesFollowed`, which the count of steps in one call is never more than) |
| `dataInFile64`, `countInFile64`, `linksEnd64` | The three checks as they are computed, in `size_t` |

| Theorem | Statement |
|---|---|
| `loadValue_within`, `loadCounted_within` | For every file and every place, each range a reader of a value, an array or a sequence maps is inside the file. So the check made of an array's block after `n * esz` is computed refuses nothing the check of the count let by. |
| `loadDArray_ok` | Each range the reader of an array with a capacity maps is inside the file, the length is read from inside what was mapped, and the values the length counts (of a size that is not nothing) are inside it too. |
| `batchBytes_ok` | The size of a batch that is not refused does not wrap, in the product or in the sum, and has room for its count and as many values as a batch holds. |
| `loadNode_ok`, `seriesOpen_ok` | A node and its batch are mapped inside the file, and the batch the reader then holds counts no more values than a batch has room for. |
| `walk_ok`, `seriesNext_ok` | Getting to the next value of a series maps nothing outside the file, and no more than three ranges (a node twice and its batch) for each of the `1 + file_size / 24` steps the code allows, and one. |
| `walk_ends`, `seriesNext_ends` | Whatever the nodes link to, each other and themselves included, the walk never uses up the turns the model gives it: it is refused once it has taken more steps than the file has room for nodes. |
| `seriesNext_followed`, `walk_followed`, `walk_spent`, `seriesOpen_followed` | A reader starts having gone on to no node, each call of `next` leaves that count where it was or higher, and it stays within `1 + file_size / 24`: over all the values a reader is asked for it goes on to no more nodes than the file has room for, and one. Nodes that link back to a node already read, with values in their batches, are read for that many nodes and then refused. |
| `dataInFile64_iff`, `countInFile64_iff`, `linksEnd64_iff` | Over `UInt64`, each check says what the model's check says of the same numbers (the last for nodes of two bytes or more, where `1 + file_size / nodeSize` does not wrap). |
| `array64`, `darray64` | With the checks passed, `dloc + 8`, `n * esz`, `8 + n * esz`, `capacity - 8`, `capacity - 16` and `pos + 16` are the numbers of the model: none wraps. |

Not proved, and not in the model: the file's size is the number of its
bytes, taken once, so a file another process cuts short after it is opened
is outside the model (as is one a writer is still adding to, which the
checks ask the file system about before they refuse). The theorems about a
series are about one call of `next`, and about the count of nodes a reader
carries from call to call; that a loop of calls ends is not stated as a
theorem of its own. It is what the stage below reads every series to. The
writer's walk to the last node of a series it reopens (`wseries`), the
compressed series of `cfregion.H`, what a value's type has the reader do
with the bytes once they are mapped, and the giving back of a mapping are
not modelled.

The stage `stored values` of `difftest.sh` compares the readers. The group
`LeanFRegionValues` (`lean/difftest/fregionvalues.C`) has `hobbes::writer`
write a file with four arrays, two arrays with a capacity and a value, and
`fregion::writer` one with four series in batches of three to five values
(and that file again with the count of every batch set to nothing, so that
the reader walks from node to node). It reads each at places from the start
of the file to past its end and on to 2^64 - 1, and with one word changed at
a time: each array's count, each capacity and length, the word that names a
series' first node, each node's three words and each batch's count, set to
0, to 1, to one either side of what it was, to what just fits the file and
one past it, to the places of the other nodes and batches and its own, and
to 2^32, 2^61, 2^63 and 2^64 - 1, for values of no size up to 2^64 - 1
bytes. For each it writes the range the reader left mapped, as the file's
record of its mappings has it, or the refusal with the numbers in its
message; for a series, the batch each value was read out of, to the end of
the series or to its refusal, and how the reading ended. A node's link is
set to that node and to the nodes before it too, with values in their
batches and without: the reader goes round them and is refused when it has
gone on to more nodes than the file has room for. The ranges a reader maps and gives back on the
way (a count, a node) are seen in what follows from them and in the refusal
that names them, not for themselves. `difftest --fregionvalues` has the
model read the same files. Of 7,062 readings, 1,691 map the same range,
4,195 are refused for the same reason with the same numbers, 1,176 series
read the same (28 of them round nodes that link back, to the refusal), and
none differ; `batchByteCount` and the model make the
same of 600 sizes.

## The length before compressed bytes

`HobbesCore/UncompressLen.lean` is about the few bytes `compress` writes
before what it compressed (`compressLength` in
`lib/hobbes/eval/funcdefs.C`): the length of the original, in one, two, four
or nine bytes, the two low bits of the first saying which. `decompress`
reads them back (`uncompressLength`) from an array that may hold anything,
to know how much room to make. The model's `uncompressLength` is written by
the bytes it looks at: the first, and the one, three or eight after it when
they are there.

| Theorem | Statement |
|---|---|
| `uncompressLength_inside` | The bytes a length is said to have taken are no more than the buffer has. |
| `uncompressLength_prefix` | Where a length is read, it is read from the bytes it is said to have taken: with anything else after them, the same is read. |
| `uncompressLength_compressLength` | For every length below 2^64 and whatever follows, reading what `compressLength` wrote gives the length, and takes the bytes that were written. |

The stage `lengths before compressed bytes` of
`difftest.sh` has the group `LeanUncompressLen`
(`lean/difftest/uncompresslen.C`) write 1,564 lengths, either side of where
one more byte is needed and at random, and read 24,799 buffers: each
written length whole, cut short at every length, followed by other bytes
and with a byte changed, and every first byte with random bytes after it,
each in an allocation of exactly its size. The model writes and reads all
26,363 the same.

`HobbesCore/Uncompress.lean` is about what `uncompressBytes` goes on to do.
It gives the empty array for an empty array, for a length that is not all
there, and for a length above `maxDecompressBytes()` or above `LONG_MAX`.
Otherwise it makes an array of the length read, has zlib's `uncompress` fill
it from the bytes after the length, and sets the array's size to the count
zlib says it wrote, or to nothing when zlib does not answer `Z_OK`. zlib is
not modelled: `inflate` is any function from the source bytes and the room
to the bytes written or nothing, and the one thing assumed of it, in the two
theorems that say so, is that it writes no more than the room it was given.
`compressBytes` is over a `deflate` in the same way.

| Theorem | Statement |
|---|---|
| `room_le_cap` | The array made is never longer than the limit, whatever the bytes. |
| `source_length` | The bytes given to zlib and the bytes of the length are together the array, so the count handed to zlib is the count there is. |
| `room_prefix` | The array made depends on the bytes of the length alone. |
| `uncompressBytes_written` | What is given is empty, or is exactly the bytes zlib wrote into the array made: the size is the count written, not the length read. |
| `uncompressBytes_length_le_room`, `uncompressBytes_length_le_cap` | With an `inflate` that keeps to its room, what is given is no longer than the array made, and so no longer than the limit. |
| `uncompressBytes_full` | An array of the length read is given only when zlib wrote that many bytes. |
| `uncompressBytes_refused` | The empty array, a length not all there, and a length above the limit give the empty array, whatever zlib would have done. |
| `uncompressBytes_compressBytes` | For bytes within the limit and `LONG_MAX` that `deflate` compressed and `inflate` gives back in room of their length, `uncompressBytes` of what `compressBytes` made is the bytes. |

Nothing is said of zlib itself, and the empty array does not say which of
its reasons it was given for. The stage `compressed bytes` of `difftest.sh`
has the group `LeanUncompress` (`lean/difftest/uncompress.C`) give
`uncompressBytes` 14,169 arrays: what `compressBytes` made of 75 arrays,
whole and under limits at and either side of the length, with the length
changed (to nothing, to one less and one more, to far more, to a limit and
just past it, and written in nine bytes), with the compressed bytes cut
short, changed a byte at a time and followed by other bytes, and arrays
made at random. For each it records what zlib's `uncompress` answers for
the bytes after the length and room of the length read, and the model is
run with that answer as its `inflate`. The model gives the same bytes for
all 14,169: 12,024 empty, 1,368 shorter than the length read, and 777 of
that length.

## Requests to a network server

`HobbesCore/NetFrame.lean` is about the first thing a server does with what
a client sends (`lib/hobbes/ipc/net.C`). The bytes received go into a
buffer, and `scanRequestFrame` says whether the buffer starts with a whole
request and how long it is, or how many more bytes to read, or that it
starts with no request at all. A request is a command byte, four bytes that
number an expression, and up to three fields that each start with eight
bytes of length. `processNetREPLRequest` then takes the request apart with
a cursor of its own.

| Lean | C++ |
|---|---|
| `scan`, with `scanField` | `scanRequestFrame`, with its `fixed` and `sized` |
| `parse`, with `parseField` | the cursor of `processNetREPLRequest`: `readPrim`, `readStr` and `readBlob`, with `need` |
| `scanC`, `parseC`, with `readAt` | the same two, with every read one that is nothing outside the buffer, and written down |
| `turn`, `afterTurn`, `scanCapped` | what the loop of `readNetREPLRequests` does with its buffer and `maxBufferedRequestBytes`; the same cap in `nextRequest` |
| `need64` | `need` of the cursor, with `size_t` |
| `claimedLengthStep`, `recvSizes` | `claimedLengthStep` and the loop of `recvSized` (`include/hobbes/net.H`) |
| `frame`, with `frameSizes` | `receiveFrame` (`bin/hog/netconnection.C`), which reads what a producer sends to `hog -s` |

| Theorem | Statement |
|---|---|
| `scan_complete_le` | A request the scan calls whole ends inside the buffer. |
| `scan_complete_append` | A whole request is the same request whatever arrives after it: the next request's bytes do not move where this one ends. |
| `scan_needMore_pos` | The number of bytes the scan asks for is never zero. |
| `scan_needMore_within` | Reading the bytes the scan asks for never reads past the request: when the request is whole at last, it is at least as long as the buffer was and the bytes asked for. The argument of an invocation, which the compiled code reads from the socket itself, is left there. |
| `scan_needMore_append` | Fewer bytes than were asked for leave the request short by that many fewer. |
| `scan_invalid_append` | A buffer that starts with no request never comes to start with one. |
| `parse_of_scan` | The two readers cannot drift: a request the scan calls whole, of `n` bytes, the cursor reads from those `n` bytes without its check `need` failing, takes a value for every field, and stops at byte `n`. |
| `readAt_inside` | A read that gives bytes was inside the buffer: `readAt` asks for each byte by its place and is nothing when one is not there. |
| `scanC_total` | On every buffer, the scan written with such reads is `scan`: it makes no read outside the buffer. It makes at most five reads, of 33 bytes in all, however long the buffer is (it has no loop, and counts the bytes of a field without reading them). |
| `parseC_total` | On every frame, one the scan has not passed as well, the cursor written with such reads is `parse`: it makes no read outside the frame, and a frame it refuses, it refuses by `need`. It makes at most nine reads (the command and, for each of at most four fields, a length and the bytes), and reads no more bytes in all than the frame has. |
| `afterTurns_nil_le`, `afterTurn_le` | The buffer `readNetREPLRequests` keeps for a connection never holds more than `maxBufferedRequestBytes`, whatever the peer sends and however it arrives. `turn_read_pos`: a read it makes is of at least one byte. |
| `scanCapped_needMore` | A request `nextRequest` still waits for is within the same cap. |
| `need64_iff`, `need64_advance` | With `size_t` offsets and the cursor inside the frame, `n - off` in `need` does not wrap, so `need` is the model's comparison; and a cursor `need` lets move stays inside the frame, by an addition that does not wrap. |
| `sized64` | The same of `sized` in the scan: `n - off - 8` does not wrap once eight bytes are known to be there, and `off + 8 + len` neither wraps nor leaves the buffer once the bytes the length counts are. |
| `claimedLengthStep_pos`, `claimedLengthStep_le` | Reading a string or an array whose length the peer gave first, room is made for at least one value more while any are to come, and never past the length given. |
| `claimedLengthStep_bytes` | Room is made for at most 64K at a time (or one value, if one is larger): a peer that gives a length and sends nothing has no more than that held for it. |
| `recvSizes_ends` | The loop that makes the room ends at the length given, in no more turns than there are values. |
| `frame_held` | The buffer that `hog` reads a frame into is never larger than what was sent of the frame and 64K more, whatever length was claimed. (This is its size: what a `std::vector` reserves as it grows is up to about twice that.) |
| `frame_whole` | A frame within the limit that is sent whole is read whole. |

A length is eight bytes and the model's numbers have no upper end, where
the C++ has `size_t`. The scan adds a length to an offset only after it has
found that many bytes in the buffer, so the sum is no more than the
buffer's size and does not wrap; the model's check is the same comparison.
`need64_iff`, `need64_advance` and `sized64` say this of one check and one
step with numbers of 64 bits; the scan and the cursor as wholes are not
written again with such numbers.

`scan` and `parse` take bytes with a function that gives fewer when the
buffer ends, so that they read nothing outside it is not something their
types say. `scanC` and `parseC` are the same two written with `readAt`, and
`scanC_total` and `parseC_total` prove them equal on every buffer, with the
reads they made. Neither has a loop over the buffer: a request has at most
four fields, by its command, and the bounds are on those.

The cap is on the buffer of a connection whose server reads the argument of
an invocation from the socket itself. A connection served from memory
(`serveBufferedConnection`) has its buffer bounded by
`maxBufferedInputBytes`, which is not in the model; of that path the model
has only that `nextRequest` gives up a request past the cap.

The cursor is `readRequestFields` in `net.C`, which finds where each field
of a frame is and does nothing with it. `processNetREPLRequest` reads its
fields through it and through nothing else, and
`readNetREPLRequestFields` gives the comparison the same function.

What is done with a request (the expression compiled, the types decoded,
which is `decode` above) is not in this file. The handshake that comes
before the first request, and the records of a protected session, are the
next two sections.

The stage `network requests` of `difftest.sh` ties the model to the C++.
The group `LeanNetFrame` (`lean/difftest/netframe.C`) makes requests of
each command with fields of various lengths, and gives `scanRequestFrame`
each request, each prefix of it, the request with more after it, and copies
with a byte changed or a length set to a little more, a little less, or as
much as eight bytes can say, one more or one less than it was, or just what
is left of the buffer and one either side of that. It gives each of the
same buffers, as a frame, to the cursor of `processNetREPLRequest`, and
writes the command, the number of the expression, where each field is and
how long, and where the cursor stopped, or that the frame was refused and
after how many fields. `difftest --netframe` has the model scan every
buffer and has the model's cursor read every one, and checks that the
bytes at the places the compiler gave are the fields the model took. Of
37,910 buffers the two agree on all: 5,412 whole requests of the same
length, 31,613 short by the same number of bytes, and 885 that start with
no request; the two cursors read the same fields from 5,412 and refuse the
other 32,498 after the same number of fields. It also takes 8,000 steps of `claimedLengthStep`, for values of
1, 3, 8 and 100,000 bytes, and gets the same number each time. And it reads
2,000 frames that `hog`'s `receiveIntoBuffer` was sent, by a peer that sends
all, some or none of what it claims: the model refuses the same ones, and
gives the buffer the same sizes in turn.

## The handshake of a network listener

`HobbesCore/NetHandshake.lean` is about what a listener does with a
connection before it serves a request from it (`netREPLConnection` and what
it calls in `lib/hobbes/ipc/net.C`). The peer sends four bytes that say how
it means to open the session. A listener with an authenticator then reads
the name of a mechanism, if its kind of session names one, and tokens: each
is eight bytes of length and that many bytes, each is given to the
authenticator's session, and each is answered, until the session accepts or
refuses. None of it is read by waiting: the event loop calls the handler
when there are bytes, the handler takes what there is, and what it has of a
word or a field is kept until the rest comes.

The file has that handler, a `recv` at a time, and beside it the plainest
reader there could be, which takes one byte at a time and makes its checks
after each.

| Lean | C++ |
|---|---|
| `call`, with `recvStep` and `readField` | `netREPLConnection`: `readVersionWord`, then `authenticatePeer` with `readSizedField` |
| `settle`, `onToken` | the checks after a read: the word against the listener's, a size against its limit, and the end of `authenticatePeer` |
| `drain`, `feed` | the event loop, which calls the handler again while there is something to read |
| `parse` | none: the reader a byte at a time |
| `secretsMatch` | `sharedSecretsMatch` |
| `readReply`, `exchange` | the client's half, `authenticateSessionImpl` in `include/hobbes/netauth.H`: its reads of an answer, and its rounds with a listener |

| Theorem | Statement |
|---|---|
| `call_adv` | A call of the handler is some steps of the reader a byte at a time, and takes at least one byte where there is one. |
| `drain_eq_parse` | Called until it has read all there is or the handshake is over, the handler leaves the connection where reading the same bytes one at a time does, with the same bytes unread. |
| `feed_start` | However the peer's bytes are cut into packets, the connection ends in the state, with the answers sent and the bytes left, that the bytes put end to end give. A peer gets nothing by how it times what it sends. |
| `settle_served` | A connection comes to be served for one of two reasons: the listener has no authenticator and the word is the plain one; or a token was read whole, the client named the listener's mechanism if it named one, and the session said `accept` of that token. |
| `served_word` | No connection is served that did not open with the word its listener requires. |
| `rounds_le` | A session is given no more than 32 tokens. |
| `parse_rest`, `parse_takes_all` | The handshake takes every byte until it is over and none after: what follows it is left for the reader of requests as it came. |
| `room_le` | The room made for a field's bytes is never more than the listener's limit for it, and never more than 16K past what has arrived: a peer that announces a large field and sends none of it has 16K held for it. |
| `readReply_wire` | The client reads the answer that was sent, or finds its token larger than it accepts: it does not read one answer as another, nor part of the next. |
| `exchange_accepted` | A client that takes itself to be authenticated is being served. Whatever the two authenticators are and however they are set up, the client's handshake does not end well with the listener's ended otherwise or still going on. |
| `secret_exchange` | A client is let in by a listener with a shared secret exactly when it has the secret: then the client's handshake ends well and the listener serves the connection, and otherwise the client is refused and the connection dropped. |
| `secretsMatch_iff` | A token matches the shared secret exactly when it is the secret. (That the comparison takes the same time wherever the first difference is, which is why it is written as it is, is not something the model can say.) |

An authenticator is a function here: the verdict on a token, the token to
answer with, and the session after. One that throws, or makes no session,
refuses, and that is a function that says `reject`. Not in the model: a
peer that closes the connection (it is dropped), an answer that does not
fit the socket's buffer (the connection is dropped and not waited on).

The other way round from `exchange_accepted` does not hold, and should not
be expected to: a listener can accept with a last token longer than the
client reads, and then it serves a connection the client has given up on
and is about to close. The comparison below meets that case nine times.

`lean/difftest/nethandshake.C` installs three listeners on unix sockets:
one with no authenticator, one with a shared secret, and one whose sessions
do what the first byte of a token says. It connects 6,000 times, sends each
connection what a client might (the right word and the wrong ones, names
and tokens of every length up to and past the limits, 30 rounds and more,
a secret a byte off or a byte long, all of it cut short, added to or with
a byte changed) in one packet, a few or one for each byte, and writes what
came back and whether the listener called `Server::connect`, with how many
bytes it had not read, closed the connection or is waiting. The model has
to send the same answers and end the same way, a packet at a time and a
byte at a time. All 6,000 agree.

It then has the client's half open 3,000 sessions with the same listeners:
with the secret, or one a byte off, or with a mechanism of the test's whose
session sends the tokens it was made with (up to 35 of them, some the
listener refuses or cannot take), and a limit on the server's tokens that
is sometimes too small for them. It writes how each ended for the client
and whether the listener served the connection. The model's `exchange` of
the same client and listener has to end the same way for both, and does for
all 3,000.

## The records of a protected session

`HobbesCore/NetRecord.lean` is about `NetREPLRecordStream`
(`include/hobbes/netrecord.H`). After a handshake that asks for it, nothing
goes over the connection as it is: what one side sends is cut into pieces of
no more than 64K, its authenticator's protector makes a token of each, and
the token goes out after four bytes that say how long it is. The other side
reads the four bytes and the token, has its protector open it, and only
then gives the bytes to the code that reads requests or results. A read is
like `recv`: it gives what it has, and on a connection that does not wait it
says "again" when a record is not all there, keeping what it has of it.

| Lean | C++ |
|---|---|
| `read`, with `fills` and `recvStep` | `NetREPLRecordStream::read`, with `fill` |
| `settle` | the checks: a length of zero or over 1M, the protector's `open`, a plaintext that is empty or over 64K |
| `parse` | none: the reader a byte at a time |
| `frame`, `frames`, `cut` | `NetREPLRecordStream::seal`, and the loop of `sendData` (`include/hobbes/net.H`) |

| Theorem | Statement |
|---|---|
| `fills_spec` | The reads a call makes of the connection are some steps of the reader a byte at a time. They leave the stream failed, or a record opened, or every byte that had arrived taken. |
| `read_spec` | What a read gives is the plaintext that follows what was given before, at least a byte of it, and never past what has been opened. It says "again" only when it has given everything opened and taken every byte that had arrived: nothing that could be read is left waiting, so the event loop is not left without a reason to call. |
| `want` (a definition) | A read asks for what is missing of the length or of the token and no more, so it does not take bytes of the record after. |
| `parse_frame` | A whole record in order is given to the protector whole, and what the protector makes of it is the plaintext. Nothing of a record is handed on before all of it has arrived and been opened. |
| `parse_frames`, `parse_sendData` | What is sent protected is what is read: for a sender's and a receiver's protectors that go together (`Paired`), a message of any length, cut and sealed as `sendData` does, is read at the other end as it was sent, with no failure and nothing left over. |

The protectors are functions with a state (a record's number, say), and the
receiver's may refuse. That a protector keeps what it is given secret, or
cannot be forged, is the protector's business and is not said here. Not in
the model: a peer that closes the connection part way through a record
(the read throws).

`lean/difftest/netrecord.C` makes 3,000 streams of records with a protector
of the test's, most of them as a sender's stream seals them and the rest
wrong in some way: a byte changed, a length of zero or of more than a token
may have, a record sent twice, one that opens to nothing, one cut short. It
writes each into a socket pair a few bytes at a time and has a
`NetREPLRecordStream` read from the other end between the writes, for a few
bytes or many. The model has to give the same bytes at each of the 83,830
reads, say "again" at the same ones, and fail at the same one. It does for
all 3,000 streams.

## The replies a client reads

`HobbesCore/NetReply.lean` is about the other end of a connection: the
client, which reads a server's replies with `io<T>::read` and
`io<T>::accum` (`include/hobbes/net.H`). A reply is a value of the type the
client asked for, and the bytes of it come from another process, which may
send fewer than the value has, close the connection, or write a length, a
count or a variant's tag that no value has. `read` waits for each part of
the value. `accum` is called when the socket has something: it reads what
is there and keeps its place in a state that `prepare` set up.

| Lean | C++ |
|---|---|
| `Ty` | the type read: a number (`prim`), `std::string` (`str`), a `std::vector` of numbers (`arr`) or of anything else (`vec`), `std::map`, two fields in turn (`pair`: a pair, a tuple, a structure), a variant's constructors (`alt`, `void`) |
| `recv`, `chunks` | `recvData`; the loops of `recvSized` and `recvSizedBytes` |
| `read` (`rd`), `readN` | `io<T>::read` |
| `noBytes`, `width`, `countStep`, `overCount` | `sentAsNoBytes<T>` (a `unit`, written `prim 0`, and fields that are all `unit`), `sizeof(T)` of such a type, and `checkClaimedCountOf<T>`: a count of such values past one step of a read is refused |
| `readDefReply` | the reply to a definition in `defineRPCs`: a byte, and after a zero an error's text |
| `wr` | `io<T>::write` |
| `St`, `init`, `initAt` | `async_read_state`, `prepare`; the state for a variant's payload |
| `accum`, with `leaf` and `dataStep` | `io<T>::accum`, with `recvDataPartial` and `recvSizedPartial` |
| `run`, `drain` | a reply that arrives in parts, `accum` called after each, and then the peer closes |

A read gives a value and the bytes after it, or finds that the stream
ended inside the value, or refuses a count no container can have or a tag
of no constructor. With it the model counts the room made for bytes in
strings and arrays of numbers, and the steps taken: the calls of
`recvData`, and the values of an array or a map completed.

| Theorem | Says |
|---|---|
| `good_rd`, with `read_ok`, `read_closed`, `read_refused` | Of a type whose numbers take a byte or more, on every stream: a value read took at least a byte, the room made for it is no more than the bytes it took, and its steps are fewer than twice those bytes. When the stream ends first, the room made is no more than the bytes sent and one step of 64K (or one value, if one is larger), and the steps no more than twice the bytes sent and one. A length that is claimed and never sent has one step's room made for it and no more, and no more values of an array or a map are completed than the bytes sent allow. |
| `read_vec_count`, `read_map_count`, with `noBytes_of_solid` | A value that is sent as no bytes never has to arrive, so its count is all a peer sends of it: an array that is read has no more such values than one step of a read makes room for, and a map is read from no more such pairs. No count of a type whose numbers take a byte is refused for this. |
| `read_variant`, `read_void`, `initAt_lt` | A variant read is one of the constructors its type has: the tag the peer sent is less than their number, or the reply is refused. `accum` makes a state for a payload only for such a tag. |
| `read_str`, `read_arr` | A string, or an array of numbers, that `write` wrote is the one `read` reads, with the bytes after it left. |
| `accum_prog` | Whatever the state and whatever the socket has, a call of `accum` leaves fewer bytes in the socket than it found, unless it found none and the peer has not closed; and with none and the peer closed it fails. |
| `run_stops`, `drain_stops` | A reply read in parts stops: once the peer has closed, the calls end with a value, a refusal or a failure, in no more calls in all than one for each part, one for each byte unread when the peer closed, and one. |
| `grown_le`, `dataStep_room`, `claimedLengthStep_room` | Under `accum`, a string or an array of numbers has room for no more than a step past the bytes that have arrived. |

In the model a state says what is still to come, where the code keeps what
has been read and tests that it is all there; the two are the same on the
states the code reaches, and the comparison below is what holds the model
to that. Not proved: that `accum` reads the value `read` does from the same
bytes, and that what `write` writes is read back for the types other than
strings and arrays of numbers. Both are compared, on the replies below. A
map is read as its pairs in the order they came; the comparison puts them
in the order of their keys and keeps the later of two pairs with one key,
as `read` and `accum` both do. The bounds of `good_rd`, `accum_prog` and
`run_stops` are for types whose numbers take a byte: with values that are
sent as no bytes a call of `accum` can read nothing, and what is proved of
those is the bound on their count.

`lean/difftest/netreply.C` makes strings, arrays of numbers of one and of
eight bytes, arrays of strings, maps from numbers to strings, variants of a
number, a string and an array, and structures of all three; has
`io<T>::write` write each as a reply; and has a client read the reply, each
of its beginnings, the reply with bytes after it, and copies with each
length, count and tag set to 0, to one more and one less, to what is left
of the reply and one past, to the most its container can hold and one past,
and to 2^31, 2^63 and 2^64-1, from a socket whose other end closes after
the bytes. Each is read by `read`, and by `accum` with the reply written to
the socket a few bytes at a time (and sometimes none) and `accum` called
after each write. Two values take more than one step of room. It also
makes maps of maps; replies in which a key comes twice, for a map and for a
map of maps; and arrays of `unit`, arrays of pairs of `unit` and maps from
`unit` to `unit`, with counts up to one step of a read and one past. It also has
`defineRPCs` read replies to a definition. For each it writes the value
read, as the bytes `write` writes for it, or that the read failed or was
refused; how many bytes were left in the socket; the size the string or
array was left with; and the calls of `accum` made. The model has to say
the same of all 10,604, and does: 2,202 values read, 6,945 replies that end
early and 1,457 refused.

## The types a log session declares

`HobbesCore/HogWire.lean` is about what hog does with the type that a
producer on the network declares for a statement, before it reads any value
of that type (`checkStatementTypes` in `bin/hog/batchrecv.C`). A reader makes
room for a value before all of it has been read, and a variant takes the
size of its largest constructor whichever one was sent, so `checkWireType`
works out the fewest bytes a value of the type has in a transaction and
refuses a type with a value that can take more memory than `maxMemoryFor`
of those bytes (`bin/hog/limits.H`): 16 times them and 64K. It also refuses
an array whose elements have no data, whose length no count of bytes limits.
Preparing to store a type is work as well, and `CompileCost` adds up an
estimate of it for a session's statements and refuses the session past a
limit.

The model is of the types these tell apart: the primitive types, a
type-level number, arrays, fixed-length arrays, records and variants, with
the names of their members. A type's size in memory is the size
`HobbesCore/Layout.lean` gives its shape (see [Where a value's parts
are](#where-a-values-parts-are)).

| Lean | C++ |
|---|---|
| `least`, with `addC` and `mulC` | `WireBytes::least`, with `add` and `mul` (`bin/hog/session.C`) |
| `bad`, `large`, `noVal`, `nothing` | `tooLargeFor` and where it is asked; `noValues`; `arrayOfNothing` |
| `checkWire`, `plain` | `checkWireType`; what `checkStatementType` refuses of these types (a member with a hidden name) |
| `maxMemoryFor`, `size` | `maxMemoryFor` (`bin/hog/limits.H`); `sizeOf` |
| `wire`, `HasTy` | none: the bytes of a value in a transaction, and the values of a type |
| `charge`, with `withMemo`, `level`, `add` | `chargeType` (`bin/hog/typecost.C`), with `charge`, `level`, `add` |
| `modelled` | `ModelledBytes::in` |
| `addDescription`, `addStatement`, `session` | `CompileCost::addDescription`, `addStatement`; the loop of `checkStatementTypes`, for what it costs |

| Theorem | Statement |
|---|---|
| `least_le_wire` | No value of a type has fewer bytes in a transaction than `least` says of the type. |
| `accepted_memory` | A value of a type that `checkWire` accepts takes no more memory than `maxMemoryFor` of the bytes it has in a transaction, which is what `limits.H` says of `checkWireType`. |
| `accepted_arr`, `accepted_farr` | The element of an accepted array, of either kind, is accepted too, and has data: the same holds of the room made for each element. |
| `arr_len_le_wire` | An array whose elements have data has no more elements than it has bytes in a transaction. |
| `least_le_most`, `add_no_wrap`, `maxMemoryFor_no_wrap` | Every count of bytes is at most 2^40, so the sums `WireBytes::add` makes and `maxMemoryFor` of a count are under 2^64: the 64-bit arithmetic of the check does not wrap. (`mul` asks the compiler whether its product fits.) |
| `charge_within`, `session_within` | Charging for a type never lowers the total, and a total that was within the limit is still within it if the type is accepted; a session whose statements are all accepted has cost no more than the limit. |
| `charge_again` | A type that has been charged for is charged nothing more when it is asked again. |
| `addend_lt` | What a record or a variant adds to the total at one time is under 2^62, if it has fewer than 2^31 members with fewer than 2^31 bytes of names. With `charge_within`, no sum of the cost wraps in 64 bits for a limit under 2^62. |

The checks are functions by recursion on the type, so they end on every
type. What bounds the recursion of the code is the depth that `WireBytes`
counts, which it stops at `maxDecodeNesting` (2,000).

Not here: named types and applied type functions, which the code looks at as
what they stand for, with the budget for reducing them; a type the compiler
gives no layout to (one of more than 2^32 - 1 bytes, or a record past the
last offset); and the expressions and type variables `checkStatementType`
looks for, which these types do not have. `wire` is the form of a value in a
transaction as `session.C` describes it, and is not compared with a writer.
`WireBytes` and `chargeType` look at a part of a type once however often it
appears: `charge` does the same, but `checkWire` takes the depth of a type as
it is written, which can be more than the code counts for a type with a part
that appears twice (and is never past the limit for a type the decoder gave).
`addend_lt` and `charge_within` are not joined into one theorem about 64-bit
sums, and nothing is proved about how the estimate relates to the time taken.

`lean/difftest/hogwire.C` makes types by hand and at random: variants with
one large constructor at and either side of what their bytes allow, in
arrays, records, fixed-length arrays and other variants; arrays of `()`, of
empty fixed-length arrays and of type-level numbers; fixed-length arrays of
up to 2^40 elements; members with hidden names; variants of up to 90
constructors with no payloads, and members with names of some kilobytes;
and arrays nested 1,990 to 2,040 deep. For each it writes what
`checkStatementType` and `checkWireType` said, `sizeOf`, and what
`CompileCost` has for the type as one statement, without and with
compression models. It then has `CompileCost` add up 603 sessions of those
types, with limits that few statements pass and with the default, and
writes the units of each or which statement was refused, and whether for
its description or its type. The model has to say the same of each, and does:
of 4,612 lines, 3,897 types (980 of them refused by one of the checks) and
603 sessions (160 of them refused for their cost) agree; the other 112 are
types the compiler has no layout for, which are counted and not compared.

## The segments a log receiver reads

`HobbesCore/HogSegment.lean` is about how `hog` reads what a producer's
`hog` sends it (`bin/hog/batchrecv.C`): a group name, a frame of gzip data
that describes the session, and frames that are segments of transactions.
A frame is inflated a megabyte at a time, and the bytes inflated are
counted against the limit on a segment. zlib is not modelled: a frame is
taken as the buffers of bytes that `decompressChunk` gets from it in turn,
one of no bytes where the data ends, and none left where zlib refuses it.

| Lean | C++ |
|---|---|
| `counterAdd64`, `counterAdd` | `InflatedByteCounter::add` (`bin/hog/limits.H`), as computed and over numbers that do not wrap |
| `Rd`, `read` (`readFrom`), `eof` | `gzbuffer`, with `read`, `eof` and what they do with a buffer from `decompressChunk` |
| `sizedFrom`, `readSized` | the loop that makes room a step at a time (`claimedLengthStep`) and reads it, and `readSized` |
| `readStmt`, `readStmts`, `initMessage` | `read(gzbuffer*, storage::statements*)`, and the first frame as `runRecvConnection` reads it |
| `txnStep`, `txnsFrom`, `segment` | the loop in `runRecvConnection` that reads a segment into `txn` and `txnLens` |
| `groupNameOk`, `statementNameOk` | `isValidGroupName` (`bin/hog/path.H`), `checkStatementName` (`bin/hog/session.C`) |

| Theorem | Says |
|---|---|
| `counterAdd64_eq`, `counterAdd_some` | The count does not wrap: with a total within the limit, the subtraction and comparison over 64 bits are the model's, and a total that is taken is within the limit. |
| `segment_sound` | Whatever a frame inflates to and whatever lengths it claims: a segment that is read has lengths that add up to the size of the buffer; what was read of it, and the count of inflated bytes, are within the limit; and read or not, the buffer is never given room for more than the frame inflates to, or the limit if that is less, and one step of 64K. |
| `handed_inside` | Each transaction handed on starts and ends inside the buffer. |
| `readSized_room` | A string or an array is never given room for more than the bytes that can still be read and one step, whatever length is claimed. |
| `read_moved`, `eof_moved` | A read takes the bytes asked for or fails, and leaves the count the bytes of the buffers inflated. |
| `readSized_written`, `segment_written` | A string or an array written as its length and its bytes is read back, and the transactions a sender writes are the ones handed on, however zlib cuts them into buffers of a byte or more. |
| `groupNameOk_sound` | A group name that is accepted is not empty, does not begin with `.` (so is neither `.` nor `..`), and has no `/` and no zero byte. |
| `statementNameOk_sound` | A statement name that is accepted begins with a letter or `_`, is letters, digits and `_` throughout, and is not `log`, `transactions` or `statements`. |

The loops are defined by recursion that Lean accepts without a count of
turns: each turn of a loop over a claimed length reads a byte or more, and
each turn of the loop over a segment reads eight, so they end on every
input. Not proved: anything of zlib; that the statements a sender writes
are the ones read (they are compared, below); and what `hog` does with a
session's types and with a transaction once it is handed on.

`lean/difftest/hogsegment.C` has `runRecvConnection` read sessions from a
connection of its own, with a session group of its own that notes the
statements, the settings and each transaction it is handed. The frames are
gzip and zlib data made with zlib: descriptions of up to three statements
with names that are and are not accepted, and segments of up to five
transactions, some of them longer than a step and than the megabyte
inflated at a time; whole, cut short, of data cut short or with a length
set to 0, to one more or less, to what is left and one past, and to 2^32,
2^63 and 2^64-1; with a byte changed; of two gzip members; of data that
wants a dictionary, data that stops after its header and a frame of
nothing; and read under a
limit that is the size they inflate to, one less, or small. For each frame
it writes what zlib inflates it to, and what the receiver did. The model
has to say the same of all 15,145 lines, and does: 3,000 names, 3,954
descriptions read (561 with statements, 971 in all), 2,701 segments read
(4,601 transactions) and 5,490 frames refused.

## The request an HTTP server reads

`HobbesCore/HttpRequest.lean` is about how the HTTP server reads a request
(`lib/hobbes/events/httpd.C`): a connection is read a buffer at a time, and
each byte goes to a machine of eight states that takes the method, the
document, the header lines and then the body that `Content-Length` declares.
The model keeps the headers in the order their names first came, where the
C++ keeps a map; no two names of a request are the same without case, so a
search by name finds the same header in either.

| Lean | C++ |
|---|---|
| `sameName`, `trim`, `parseNonNegative` | `sameHTTPHeaderName`, `str::trim`, `str::parseNonNegative` |
| `findHeader`, `secretDiff`, `headerMatches`, `sharedSecret` | `findHTTPHeader`, `httpHeaderMatches` and its loop, `httpSharedSecretAuthenticator` |
| `addHeader`, `allowed`, `endHeaders` | `addHeader`, `authenticate`, `endHeaders` with `dispatch` |
| `count`, `act`, `step` | `transition(char)`: the counts against the limits, and the `switch` |
| `feed`, `readChunks` | `transition(b, e)` over a buffer, and the buffers `evaluatePartialHTTPRequest` reads |

| Theorem | Says |
|---|---|
| `reading_within_limits`, `handled_within_limits` | Whatever bytes arrive and however they are cut, what is held of the request line and the headers is no more than the 8192 and 65536 bytes counted, in at most 100 headers; no byte of the body is held before the headers end; and the body held is shorter than was declared, which is within the limit on a body. A request the handler is given is within the same limits. |
| `readChunks_eq_feed` | What is read does not depend on how the bytes are cut into buffers. |
| `written_read`, `written_read_chunks` | A request written in the plain way (`write`, of a request that is `Plain`) is read back as itself, however it is cut. |
| `names_once`, `findHeader_count_le_one` | No two header names of a request that was read are the same without case, so a name finds at most one header. |
| `headerMatches_iff`, `secretDiff_eq_zero` | `httpHeaderMatches` says yes exactly when one header has the name without case and its value is the expected bytes. |
| `parseNonNegative_le` | A `Content-Length` that is read is within the limit given. |

Not proved: that a `Content-Length` written in decimal is read as its number
(`Plain` asks that `parseNonNegative` reads the header as the length of the
body); how long `httpHeaderMatches` takes; and anything of sockets, the
event loop, the answer that is sent, or what a handler does.

`lean/difftest/httprequest.C` listens on two loopback ports, one with the
shared-secret authenticator, and sends each requests over connections of its
own, in pieces: whole, a byte at a time, in two, in pieces of random
lengths and in pieces longer than the server's buffer. The requests are
plain ones made at random; the same cut short at every length; header names
repeated and in mixed case, the secret's among them; whitespace, zero and
high bytes around names and values; bare line feeds, carriage returns alone
and lines with no colon; a `Content-Length` with signs, leading zeros,
spaces, other characters, twice, and at and past 2^64; bytes changed, added
and taken away at random; and request lines, headers, counts of headers and
bodies one under, at and one over each limit. For each it writes what was
sent, how it was cut, how often the authenticator was asked, and what the
server did. The model has to say the same of all 4,486 lines, and does:
2,039 requests given to the handler, 803 answered 401, 681 refused and 963
still being read when the bytes ended.

## Where a value's parts are

`HobbesCore/Layout.lean` is about `sizeOf` and `alignment` in
`lib/hobbes/lang/type.C`, and the loop in `withResolvedMemoryLayout` that
gives each member of a record its offset. The compiler reads and writes a
member of a record at that offset and a variant's value at
`Variant::payloadOffset`, and a storage file holds values in the same
layout, so every read and write of a part of a value depends on these
numbers.

A type here is only what its layout depends on (`LTy`): nothing, a primitive
type of 1, 2, 4, 8 or 16 bytes, a pointer, a C++ object stored in place, a
fixed-length array, a record or a variant.

| Lean | C++ |
|---|---|
| `alignTo` | `align` |
| `align` | `alignment` |
| `size` | `sizeOf`, with `Record::size` and `Variant::size` |
| `placed` | the loop of `withResolvedMemoryLayout` |
| `payloadOffset` | `Variant::payloadOffset` |

| Theorem | Statement |
|---|---|
| `placed_aligned` | Each member of a record is at an offset its alignment divides. |
| `placed_disjoint` | No two members of a record overlap: each ends at or before the offset of every member after it. |
| `record_covers` | Each member of a record ends at or before the record's size. |
| `member_align_dvd`, `record_align_dvd_size` | A record's alignment is a multiple of each member's, and its size is a multiple of its alignment. |
| `variant_tag_fits` | A variant's value starts at least four bytes in, after the four bytes of its tag. |
| `variant_payload_aligned` | The offset of a variant's value is a multiple of the alignment of every constructor's type. |
| `variant_covers` | Whichever constructor a variant was made with, its value ends at or before the variant's size. |
| `regular_align_dvd_size` | The size of a `Regular` type is a multiple of its alignment, so each element of an array of them is aligned if the first is. |
| `aligned_of_dvd` | A value of a `Regular` type at an address its alignment divides has every primitive value and pointer in it, however deep, at an address the size of that value divides. |

`Regular` leaves out two kinds of type. One is a C++ object stored in place
whose size eight does not divide. The other is a variant with an `int128` in
a constructor: `alignment` gives a variant four or eight, never sixteen, and
the value of such a variant is sixteen bytes in, so inside a record the
`int128` can be at an address sixteen does not divide
(`variant_int128_not_aligned`). The compiler's code reads and writes it
there all the same. Giving such a variant an alignment of sixteen would
change where the members of records already stored in files are, so the
model records what the compiler does and the compiler is left as it is.

The stage `layouts` of `difftest.sh` ties the model to the C++. The group
`LeanLayout` (`lean/difftest/layout.C`) makes 4,000 types at random out of
the primitive types, arrays, fixed-length arrays, records and variants, and
writes for each its size, its alignment, and the offset of each member of a
record or of a variant's value, as `sizeOf` and `alignment` have them. It
also declares twelve structs with `DEFINE_STRUCT`, and writes for each what
the C++ compiler says: `sizeof`, `alignof`, and `offsetof` each member.
`difftest --layout` has the model lay out every one from the types of the
members alone, and it agrees on all 4,012. (A C++ object stored in place is
not among them.)

The twelve structs are the harness's own: the structs the tests bind are
declared in the test files and are not among them.

A struct that `DEFINE_STRUCT` reflects becomes a record with each member at
the offset that follows from `sizeof` and `alignof` of the member types
before it (`inferFieldTypeF`, `include/hobbes/lang/tylift.H`), which is
where C++ puts a member it places by its usual rule. Making that record
already fails if a member is then somewhere the compiler would not have put
it. It now also fails if the record's size is not the struct's `sizeof`
(`Structs/AStructOfAnotherSizeThanItsRecordIsRefused`): the two differ for
a struct that holds a variant with an `int128` and then something smaller,
which C++ rounds up to a multiple of sixteen bytes, and an array of such
structs would be stepped through at the wrong stride. So every struct that
a test binds, or a program, has its size checked against the C++ compiler's
when it is bound, and its members against the usual rule. `offsetof` is not
compared there: the macro hands the lift each member's type and name, and
the type does not carry an alignment given to the member's declaration or
to a `typedef` of its type. A struct with a member placed that way and the
same total size is outside the check.

## The text a web client sends

`HobbesCore/WwwText.lean` is about the functions on text that `hi -w`
applies to a request (`bin/hi/www.C`, `bin/hi/www.H`). A request's document
is split at its first `?` into a path and a query string. For the path `/`
the query string is decoded and evaluated as an expression; any other path
is reduced to a relative path, or refused, before a file is looked for
under the document roots. A request whose query is evaluated or whose file
is run as a page has to carry the secret, and `isWebEvalRequest` says which
those are from the same text. Text that goes back to a client inside HTML
or a JavaScript string is written by `htmlEncode` and `jsEscape`.

The model is of these functions on lists of bytes, each byte a `UInt8`.

| Lean | C++ |
|---|---|
| `urlDecode` | `urlDecode` (`www.C`), with `denyb` of `HobbesCore/StringLiteral.lean` |
| `htmlEncode`, `jsEscape` | `htmlEncode`; the `jsEscape` binding, which is `str::escape` (`lib/hobbes/util/str.C`) |
| `lsplit`, `rsplit`, `splitOn`, `cdelim` | `str::lsplit`, `str::rsplit`, `str::csplit` and `str::cdelim`, for a separator of one byte |
| `relativePathInRoot`, with `reduce` | `str::relativePathInRoot` and its loop |
| `requestPath` | `wwwRequestPath`, the decision of `findWWWFile` on the text of a path |
| `isHxpPath`, `isWebEvalRequest` | the same (`www.H`) |
| `route` | the choice `WWWServer::eval` makes, as far as the text decides it |
| `mimeExt` | `mimeTypeExtension`, which `WWWServer::mimeType` looks a content type up by |
| `translate`, with `hxpGo` | `translateHxpFile` (`www.C`), which makes a `.hxp` page into the expression that writes it |
| `urlEncode`, `htmlDecode`, `jsRead`, `jsBody` | none: every way of percent-encoding a text; readers of what `htmlEncode` and `jsEscape` write; the texts made of `jsEscape`'s escapes and plain bytes only |

| Theorem | Statement |
|---|---|
| `urlDecode_urlEncode` | Decoding a percent-encoded text gives the text back, whichever bytes were written as they are, so long as `+` and `%` were not. |
| `urlDecode_length` | What is decoded is never longer than what it was decoded from. |
| `urlDecode_pct_nil`, `urlDecode_pct_one` | A `%` with fewer than two bytes after it is dropped, and a byte after it is read as it stands. |
| `htmlEncode_no_angle` | Nothing `htmlEncode` writes is a `<` or a `>`. |
| `htmlDecode_htmlEncode` | Every `&` it writes begins one of its three entities (`&amp;`, `&lt;`, `&gt;`), and reading them gives the text back. |
| `jsBody_jsEscape` | In what `jsEscape` writes, every backslash begins one of its seven escapes (of `"`, `'`, line feed, tab, carriage return, backslash and NUL), no other byte is one of those seven, and the text does not end part of the way through an escape. |
| `jsRead_jsEscape` | Reading the escapes gives the text back. |
| `lsplit_mem`, `lsplit_not_mem`, `lsplit_fst` | The split of a document loses nothing: with a `?` the two parts and the `?` between them are the document, and the first part has no `?`; with none the first part is the document. |
| `requestPath_segs`, `requestPath_no_nul` | A path that is not refused is looked for as segments joined by `/`, none of them empty, `.` or `..`, and none with a `/` or a NUL in it. |
| `requestPath_under_root` | Put after a root and a `/`, such a path splits into the root's own segments and then its own: as text it stays under the root. |
| `route_query_gated`, `route_page_gated` | A document whose query `eval` evaluates, and one whose file it runs as a page, is one that `isWebEvalRequest` says needs the secret. |
| `mimeExt_plain` | An extension has no `.` and no `/` in it. |
| `translate_text` | A page with no `<` in it is made into one write of its text, with each `"` and line feed escaped: every byte once, and nothing after the last. |
| `hxpGo_text`, `hxpGo_exp`, `hxpGo_value` | Text with no `<`, then `<%= e %>` for an `e` with no `%`, is made into a write of the text, a write of the value of `e`, and what the rest of the page is made into. |

`urlDecode` takes a byte after `%` that is not a hex digit as the digit 0,
so the two bytes after a `%` are always taken together, and the examples
in the file show a `%` being one of them. `htmlEncode` replaces three
bytes and writes every other byte as it is. A hidden name such as `.profile`
is a segment like any other, and `...` is too.

Not here: the file system. Whether a path that is not refused names a file,
which root has it, what a symbolic link under a root leads to and whether a
file's own name says it is a page are `resolveFileInRoot`'s to decide, and
`route` records only the relative path that is looked for and whether the
path's spelling is a page's. Of a `.hxp` page only its translation into an
expression is here, not what the expression is compiled to or writes when
it runs. Not modelled either are the lookup of an
extension in `/etc/mime.types`, the comparison of the secret, and the
reading of the request that gives the document. `htmlDecode` and `jsRead` are the model's own
readers, there to say that nothing is lost; no browser's reading of HTML or
of JavaScript is modelled, and nothing is proved about text put anywhere
but where those functions are meant for. `route` is tied to `eval` by
reading: `eval` writes to a connection, and the test below calls the
functions under it and not `eval` itself.

`lean/difftest/wwwtext.C` calls the functions themselves on texts made by
hand and at random: the empty text; every byte alone, after a `%`, between
hex digits, after a backslash, in a query and in a path; `%` and `+` at
every place of a short text; texts drawn from the bytes each function tells
apart, with entities and escapes already in them; documents with no `?`,
one and several; paths with `..`, `.` and empty segments in every order, a
NUL, hidden names and the suffix `.hxp` in every case and nearly so; every
page of up to four of the bytes `<`, `%`, `=`, `>`, `"`, line feed and `a`,
and longer pages drawn from pieces of tags; and
runs of 6,000 bytes of what each function treats specially. It writes one
line for each call. The model has to give the same for each, and does: of
21,766 calls, 2,574 of `urlDecode`, 1,043 each of `htmlEncode` and
`jsEscape`, 2,759 splits of a document and as many of `isWebEvalRequest`
(671 that need the secret), 2,168 paths (391 refused), 2,168 names (1,276
with no extension), 2,168 of `isHxpPath` (161 pages) and 5,084 pages
translated.

## A record or variant type taken apart

`recordTail(r)` and `tupleTail(p)` are compiled to nothing: the tail of a
record is the record's own pointer, at another type (`rtail` in the
calculus, which `type_safety` covers). `variantLiftTail(t)` is a cast the
same way (`vlift` in the calculus, covered likewise). Which type the tail has is decided before the calculus, by a
constraint: `ConsRecord` says a record type is a first member and a tail
(`lib/hobbes/lang/preds/consrecord.C`), and `ConsVariant` the same of a
variant type (`consvariant.C`). So what those constraints accept is what a
read through a tail can see, and the calculus takes it on trust.
`HobbesCore/ConsRecord.lean` and `HobbesCore/ConsVariant.lean` model the
two tests and prove what they have to guarantee.

A record type there is a list of members, each with a name, a type and an
offset, the hidden members (named `.p...`) among them; a variant type is a
list of constructors with their numbers. A member's type is a primitive
type, unit, an array, a fixed-length array, a C++ object or a type variable.

| Lean | C++ |
|---|---|
| `make` | `Record::make`, with `withResolvedMemoryLayout`: the offsets, or no type where an offset given is not the layout's |
| `tailOf`, `vTailOf` | `Record::tailType`, `Variant::tailType`: the first member in sight is hidden and every member stays where it is |
| `headMem`, `vHead` | `Record::headMember`, `Variant::headMember` |
| `satisfied`, `vSatisfied` | `RecordDeconstructor::satisfied`, `VariantDeconstructor::satisfied` |
| `consRec`, `consVar` | `Record::make` and `Variant::make` of a head and a tail (`consMember`) |
| `RecC.subst` | `Constraint::update` |

A constraint is read one of two ways. Read forward, a type is taken apart,
and its tail is the type itself seen another way. Read backward, a type is
made of a head and a tail, and is laid out or numbered afresh. The model
has two tests: `satisfiedStrict` asks that the tail in the constraint is
`tailOf` the record in full, hidden members and offsets and all, and
`satisfiedLenient` asks that the two have the same members in sight, by
name and type. `satisfied` is the strict test forward and the lenient one
backward.

A tail in the constraint that is not a record type has to be a type of no
size. Read forward, the record's tail then has to be no record type either:
it is the unit that is left when no member is in sight after the first. So
`()` is the tail of `{a:int}`, and not of `{a:(), b:()}`, whose tail is the
record type `{.pa:(), b:()}`. Read backward, any tail of no size will do
(`hasTail` in `consrecord.C`).

| Theorem | Statement |
|---|---|
| `tailOf_same` | The tail of a record type has a member for each member of the record, of the same type at the same offset. |
| `strict_sound` | If the strict test accepts a constraint, then a pointer to the record read at the tail's type has at every address what the tail's type says is there: each member of the tail is a member of the record, of the same type at the same address. The two types have the same size. |
| `strict_read` | For a record that is not a tuple: the member a name in sight stands for in the tail's type is the member that name stands for in the record's type. |
| `lenient_unsound` | The lenient test accepts `{b:long}` as the tail of `{a:int, b:long}`, both laid out as the compiler lays them out. Read at that type, a pointer to the record has a `long` at offset 0, where the record has its `int` and four bytes of padding. The strict test refuses it. |
| `ground_stable` | A constraint with no type variable in it is the same constraint after any substitution, so an answer to it can be kept. |
| `open_unstable` | A constraint with a type variable that both tests accept, and a type for the variable (a C++ object held in place) with which both refuse it: the record gives its first member as the pointer to the object, and the constraint says the object. An answer to a constraint with a type variable is not one to keep. |
| `consRec_visible` | Read backward: when the tail has no hidden member of the head's name, the record made has the head and then the tail's members in sight, by name and type. Nothing is said of where they are, and `made_moves` has a member of the tail at another offset in the record made. |
| `vstrict_sound` | If the strict test accepts a constraint on a variant type, then the tail's type puts a constructor's value at the offset the variant's type does, the two have the same size, and the constructor a number stands for in the tail's type is the constructor it stands for in the variant's, with the same type. |
| `vlenient_unsound` | Comparing the constructors in sight after numbering them again (`normalizeCtorIDs`) accepts `\|b:long\|` as the tail of `\|a:int, b:long\|`, where the number 0 is `b` in the one and `a` in the other; and `\|b:int\|` as the tail of `\|a:long, b:int\|`, where the value is 4 bytes in for the one and 8 for the other. |
| `vground_stable`, `vopen_unstable` | As for records. |
| `consVar_normalize` | Read backward: the variant made has the tail's constructors in sight after its first, by name and type and in order, numbered again (`vmade_moves`). |

`strict_sound` and `strict_read` are about a record type that `make` leaves
as it is (`Made`), with no two members in sight of one name, and
`vstrict_sound` about a variant type whose constructors in sight have
different numbers. The first is checked of every type in the stage below;
the other two are what the constructors of `Record` and `Variant` and the
parser see to, and are not checked here.

The stage `record and variant types taken apart` of `difftest.sh` ties the
model to the C++. The group `LeanConsRecord` (`lean/difftest/consrecord.C`)
makes every record and tuple type of up to three members, each in sight or
hidden, of four types (so with and without padding between them), every
such variant type with its constructors numbered from 0 and from 3, and
some more by hand: wider members, the tails of tails, tuples with a hidden
member, records of units, C++ objects held in place, type variables and
offsets given. For each it asks `satisfied()` about the type's own tail and
about tails that only look like it: the members in sight alone, laid out
afresh; the tail with a hidden member of another type of the same size, or
of another name; with a member in sight of another type; with a member
fewer or more; a constructor with another number; unit; a wrong head type
or label; each read forward and backward. Every constraint is a new one, so
that no answer kept with an earlier one is given. It also writes what
`tailType()` makes of each type, what `Record::make` makes of members with
and without offsets given, what record or variant is made of a head and
each tail, and some constraints before and after a substitution.
`difftest --consrecord` has the model answer each line:

| | Cases |
|---|---|
| Constraints on a record type answered as the compiler answers, with the same tail of the type | 21,544 |
| Constraints on a variant type likewise | 18,356 |
| Lists of members laid out, or refused, as `Record::make` does | 713 |
| Records made of a head and a tail as the compiler makes them | 6,005 |
| Variants made of a constructor and a tail likewise | 5,348 |
| Constraints the same after a substitution | 48 |
| Differ | 0 |
| Outside the model (a record or variant inside a member's type) | 92 |

Of the constraints read forward, 4,092 are ones the lenient test accepts
and the strict test refuses: the tail has the same members or constructors
in sight and is not the type's tail. With `satisfied()` comparing only what
is in sight, whichever way a constraint is read, the stage reports those
4,092 as differing; so the stage does tell the two tests apart.

A tail that differs from the type's own in an offset alone is not among the
cases for types without type variables, because there is no such type:
`Record::make` refuses members whose offsets are not the layout's (the
`make` lines have some). With a type variable the offsets are kept as
given, and those cases are there.

What is not covered: the order in which type inference refines and tests a
constraint (`refine`, and where an answer is kept with a constraint while
its types are still being decided), which is why `open_unstable` is a
statement about the test and not about a program; the other kinds of
constraint that are not class constraints (`HasField`, `Data`, `SizeOf`,
...); and a member whose type is itself a record or a variant, which the
model has no notation for and the stage counts as outside it.

## Matches

`HobbesCore/Match.lean` is about what a `match` is compiled to
(`lib/hobbes/lang/pat/dfa.C`). A match is a table: a row for each case,
with a pattern for each value matched, perhaps a guard, and a result. What
it means is `firstMatch`: the result of the first row whose patterns all
match and whose guard holds.

The compiler does not go row by row. It picks a column where the first row
tests something, tests the value there once, and goes on with a smaller
table of the rows that test did not rule out; when the first row has
nothing left to test, the match is that row's result, or goes on with the
rows after it if the row has a guard that fails. `run` is that.

| Lean | C++ |
|---|---|
| `step`, with `litRow` and `anyRow` | `makeLiteralState` (`makeSplitState`): a switch on a constant, with its default |
| `step`, with `conRow` and `anyRow` | `makeVariantState`: a switch on a variant's constructor, with its default |
| `step`, with `recRow` | `makeRecordState`: a record's fields loaded, each a column |
| `step`, with `arrRow` and `anyRow` | `makeArrayState`: a switch on an array's length, with its default; where a row wants that length, the elements are loaded, each a column |
| `run` | `makeColPivotDFAState` |
| `firstTest` | `choosePivotColumn` (see below) |

| Theorem | Statement |
|---|---|
| `run_eq_firstMatch` | The tests a match is compiled to choose the first row that matches. For a table with a pattern in every row for every value, whichever columns are chosen to test and in whatever order, `run` gives the result of the first row that fires, and takes no row when none does. |
| `step_spec` | The reason: whatever value a state finds in the column it tests, the table it goes on with gives what the table it had gives, and is smaller. |
| `litRow_keeps`, `conRow_keeps`, `recRow_keeps`, `arrRow_keeps`, `anyRow_keeps` | For each kind of test, a row left out of the next table could not have fired, and a row kept fires on what is left exactly when it fired before. |
| `compiled_eq_firstMatch` | The same with a number of states that is always enough: what the table has to test, and its rows (`measure`). |

`choosePivotColumn` scores the columns and takes the best. The theorem is
for any choice of a column where the first row tests something
(`GoodChoice`), so it covers that one without the model having the score;
`firstTest`, which the comparison uses, takes the first such column.

The model has numbers (for every primitive value), variants, records and
arrays matched element by element. Text is an array of its characters to
`firstMatch`, which is what the comparison below holds the compiler to. The
compiler does not test it as an array but by its length and eight
characters at a time (`makeCharArrayState`), and `HobbesCore/TextMatch.lean`
proves that the same thing (see below). A match by a regular expression
has a model of what it means, a comparison, and a model of the automaton
the compiler makes (see [Regular expressions](#regular-expressions)). The
model does not have the column-wise form the compiler uses for very large
tables.

Nor does `run` share states: the compiler makes one state for a table and
uses it for every equal table, where `run` makes each afresh. That is where
the comparison below found the compiler wrong, and
`HobbesCore/MatchShare.lean` says what sharing needs. There a pattern has
its name, the place in the matched value it reads, as it has in the
compiler, and a state made for a table reads the places its patterns are
named for. `same_firstMatch` proves that two tables choose the same row,
whatever the matched value, if their rows have the same guards, results and
patterns and each pattern that tests anything is named for the same place,
which is what `operator==` on `PatternRow` now asks; so a state made for
one is right for the other (`reuse`). `old_not_enough` is that equal
patterns alone, which is what it asked before, are not enough: one row that
tests one place for 2 and one that tests another were equal, and choose
differently where the first place holds 3. The names a pattern binds are
not in this model.

The stage `matches` of `difftest.sh` ties the model to the compiler. The
group `LeanMatch` (`lean/difftest/match.C`) writes 400 matches at random
over one to three values (numbers, text, variants, tuples and arrays,
nested, with guards), compiles each, and runs it on sixteen sets of values, most of them
made to fit one of its rows. `difftest --match` has the model say which row
each of the 6,400 runs takes, by `firstMatch` and by `compiled`, and both
agree with the compiled code on all of them. (A match with a row no value
reaches is refused by the compiler and is not among the 400.)

### A disagreement this found

On the first run, one of the 6,400 differed:

```
match (0, 3, (1, 2)) with | (_, 2, (2, 2)) -> 0 | (0, _, (1, 0)) -> 1 | _ -> 5
```

gave 1. The state made for the table `0 -> 1 | _ -> 5` on the first value
had been used again for the table with the same patterns on the last
number: two rows were equal if their patterns were, whichever values the
patterns tested. They are now equal only if they also test the same values
(`Matching/RowsThatTestDifferentValuesAreDifferentRows`).

When text was added to the matches, the compiler refused one of the first:

```
match x v with | _ |c1=_| -> 0 | 2 _ -> 1 | _ |c2="b"| -> 3 | _ _ -> 5
```

failed with `Undefined variable`. The characters of a text are loaded under
the name of its column, which was taken from the first row of the table;
for text inside a variant, a first row that takes any variant named the
variant. The name is now taken from a row that matches on the text
(`Matching/TextInAVariantIsMatchedAfterARowThatTakesAnyVariant`).

Reading how text is compiled for that showed another fault, which the
comparison now covers by putting zero characters in its text:

```
match "ab\0" with | "ab" -> 1 | _ -> 0
```

gave 1. Text is compared eight characters at a time, padded with zeros, up
to the longest pattern, and nothing compared the lengths. The length is now
one of the columns a text pattern becomes
(`Matching/TextIsMatchedByItsLengthToo`).

`HobbesCore/TextMatch.lean` has what is compared: `sameText_iff` proves
that comparing the lengths and the loads is comparing the texts, where the
loads reach the end of the pattern (they do: there are as many as the
longest pattern needs), and `sameLoads_not_enough` that the loads alone are
not, by the text above.

It also has what the compiler does with a column of texts: the column is
replaced by one for the length and one for each load, a text pattern by the
constants for its own length and loads, and `_` by `_` in each
(`textRow`). `text_table` proves that the table this leaves means what the
table meant, and `text_compiled` that the tests `run` makes of it take the
first row whose text matches. That is a match on text from its patterns to
its tests, for texts of characters below 256, which is every `char`.

A load is made by the prelude's `packCArrLong`, which reads the array with
no check and is allowed under `option Safe` all the same; a match on text
was refused there until it was (`Safe/safeModeAllowsAMatchOnText`).
`loadChar_inside` is why that is sound: for an array shorter than 2^63 and
any `long` at all as the place to start, with the arithmetic wrapping as a
`long`'s does, every character of the load is read from inside the array or
is not read, and from zero up the load is the one `sameText_iff` is about.
It reads nothing from below zero, and `guard_needed` is the read that test
prevents.

### Regular expressions

A row of a match can be a regular expression in single quotes, and it
matches a text when the whole text is in the expression's language. The
compiler (`lang/pat/regex.C`) reads the rows' expressions, makes one
automaton of them all and compiles that to a function that gives the first
row the text matches.

`HobbesCore/Regex.lean` has what that means. `Re`
is an expression: nothing, the empty text, a character in a range, a
repeat, a choice and a sequence, which are the forms the compiler's reader
makes (`x+` is `x x*` and `x?` is `x` or the empty text, as `plus` and
`opt` here). `Matches` is the usual relation between an expression and a
text. `accepts` decides it, by taking the derivative of the expression for
each character of the text in turn and asking at the end whether what is
left matches the empty text.

| Theorem | Statement |
|---|---|
| `nullable_iff` | `nullable r` is whether `r` matches the empty text. |
| `deriv_iff` | The derivative of `r` for a character `c` matches `s` exactly when `r` matches `c` followed by `s`. |
| `accepts_iff` | `accepts r s` is whether `r` matches `s`. |
| `plus_iff` | `x+` matches a text exactly when the text is one that `x` matches followed by one that `x*` matches. |
| `star_star` | `(x*)*` matches what `x*` matches. |

`firstRow` is the first of a list of expressions that `accepts` the text.
The comparison (`lean/difftest/regex.C`, the stage "regular expressions")
makes 500 matches of one to three expressions at random and a default row,
compiles each, and runs it on 24 texts made from the same few characters,
so that about half match some row. `difftest --regex` reads the expressions
again and requires the row each run took to be `firstRow`'s: 12,000 runs
agree and none differ.

That holds the compiler to the meaning on those runs.

`HobbesCore/RegexNfa.lean` has the automaton. `link` is `linkStateF`: it
joins one state to another by an expression, with joins by a character in
a range and joins by nothing, making a state for each part to start at as
`regexBefore` does. `build` is what `makeRegexFn` makes of a column: state
0, and for each row a state that accepts for it, the row's expression
joined to that state, and state 0 joined by nothing to where the
expression starts. `drun` is the subset construction (`disambiguate`): from
the states joined to state 0 by nothing, each character leads to the set
of states a join by it leads to, closed over joins by nothing.

| Theorem | Statement |
|---|---|
| `link_path` | A text the expression matches leads from the state it was joined from to the state it was joined to. |
| `link_good` | Nothing else does: if each state has a set of texts and no join there is leads to a text its source lacks, joining an expression keeps that, with sets for the states it makes. |
| `build_iff` | A text leads from state 0 to a state that accepts for row `i` exactly when the expression of row `i` matches it. |
| `drun_iff` | The subset construction is in exactly the states the text leads to. |
| `rows_iff` | So the set it ends in accepts for row `i` exactly when the expression of row `i` matches the text. |
| `firstRow_rows` | The first row it accepts for is the row `firstRow` gives, which is what the comparison holds the compiler to. |
| `closeAux_iff`, `runL_iff` | The closure and the subset construction as functions on lists of states (`closeAux`, `runL`) give those sets. |
| `closeAux_some` | The closure is done within a step for each state it starts from and, for each state there is, one more than the joins by nothing. |
| `nfaRow_firstRow` | Run on a text, the automaton of a column takes the first row whose expression matches it, for every column and text. |

`link_good` is how a loop is dealt with. A state's set is the texts that
lead from it to the end; a repetition's state is given the texts the
repetition matches followed by what the state after it has, and the proof
is that each join respects the sets, which does not care whether the joins
make a cycle.

`nfaRow` runs the automaton `build` makes, and `difftest --regex` requires
of each of the 12,000 runs that it take the row the compiled match took, as
well as that `firstRow` does. About a fifth of the matches now have a row
written with a `)` too many, `(x))*(y))*`, for the reason below.

### A disagreement the automaton's model found

In the C++ a repetition came back to the state it was joined from, and
reading it to write `link` showed that `link_good` would not hold of it:
where the state a repetition is joined from is itself the state another
repetition comes back to, the two loops share a state, and from it the
inner loop can be taken and the outer one left. That is a repetition whose
body begins with a repetition, which the reader makes of one form only. A
`)` with no `(` before it closes a group around everything read so far, so
`'a)*b)*'` is read as `((a)*b)*` with the inner loop first in the outer
one's body, and

    match "a" with | 'a)*b)*' -> 1 | _ -> 0

gave 1, where `'((a)*b)*'` gave 0. A repetition now has a state of its own
to come back to (`Matching/regexLoopThatBeginsWithALoop`), which is what
`link` has. `linkOld` is the join as it was, and `linkOld_wrong` is that
expression and text: not matched, and led from the start to the end. With
the rows of that form the comparison finds it too: against the compiler as
it was, 116 of the 12,000 runs differ.

### The cutting of ranges

The joins of a state are by ranges of characters, and the ranges of two
states may overlap. Before it follows the joins out of a set of states,
the subset construction cuts their ranges where any has a boundary
(`usedCharRanges`, by `range_map::disjointRanges` in
`include/hobbes/util/rmap.H`), so that it can follow a whole range at
once. That is a walk down two lists with eleven cases for how the ranges
at the front lie, and one of the cases was wrong until lately (see
`Matching/regexCharRangesAreCutAtEveryBoundary`).

`HobbesCore/RangeCut.lean` has the walk as `cut`, case for case. For
two lists each in order and apart (`Chain`):

| Theorem | Statement |
|---|---|
| `cut_chain` | What comes back is in order and apart. |
| `cut_mem` | It holds the characters that went in, and no others. |
| `cut_fine` | Each range that comes back is inside or apart from each range that went in. |
| `cut_within` | So one that has a character of a range that went in is all in that range. |
| `cutAll_chain`, `cutAll_mem`, `cutAll_fine` | The same of the cut folded over any number of lists, as it is over the states of a set. |

A state's joins by characters are kept in a map from ranges, in order and
apart, to sets of states, and a join is added to it by `mergeRange`:
eleven cases again, cutting the ranges there are where the new one begins
and ends. `merge` is that, for any kind of value and any change to it.

| Theorem | Statement |
|---|---|
| `merge_chain` | The map's ranges stay in order and apart. |
| `merge_val` | The value at a character in the merged range is the change applied to the value there was (to the empty value if there was none); at any other character it is the value there was. |
| `lookupR_val` | For a range inside or apart from each range of a map, as a cut range is, what the map has for the whole range (`lookupRangeSubset`) is what it has for each character in it. |

The stage "range cuts" of `difftest.sh` (`lean/difftest/rangecut.C`)
gives `disjointRanges` 20,000 pairs of lists of ranges of bytes made at
random, with ends that meet, cross and coincide and with the first and last
byte among them, and makes 10,000 maps by merging up to eight ranges each
with `mergeRange`. `difftest --rangecut` requires `cut` to give the
same ranges and `merge` the same maps: all 30,000 agree, on 103,208
ranges cut and 44,966 merged.

`link` does not use these: a join in the model keeps the range it was
made with, and `dstep` asks of each join whether the character is in its
range. That the compiler's way, a map for each state and a lookup of each
cut range in it, follows the same joins is what `merge_val`, `cut_fine`
and `lookupR_val` are for, but they are not put together with `dstep`
here.

### The merging of equal states

After the subset construction the compiler merges states that cannot be
told apart (`findEquivStates`, `removeEquivStates`). It does not look for
every such pair: it starts with each state in a class of its own, and in
each pass merges the classes of two states that accept for the same rows
and whose joins, range for range, lead to the same classes as they stand
(`stateKey`), until a pass merges nothing. Then each state is replaced by
the one that names its class.

`HobbesCore/DfaMerge.lean` has why that cannot change what a text is
matched to, whatever the passes find. A relation between states is a
bisimulation if related states observe the same and each character leads
them to related states, or leads neither anywhere.

| Theorem | Statement |
|---|---|
| `bisim_out` | States a bisimulation relates do the same with every text. |
| `pass_bisim` | Given classes that are a bisimulation, merging the classes of any pairs of states that agree up to those classes gives classes that are a bisimulation. |
| `merged_bisim`, `merged_out` | So the classes `findEquivStates` can come to are one, and states it merges do the same with every text. |
| `quot_out`, `merged_quot_out` | The automaton with every join led to the state that names its class does with each text what the automaton did. |
| `merged_rows` | For the automaton of a column (`RegexNfa.lean`), merged so: it still accepts for row `i` exactly the texts the expression of row `i` matches. |

The states and joins are functions here, not the vectors, range maps and
union-find of the C++: `Merged` says what a pass may merge (pairs that
`Agrees` up to the classes there are), which is what equal keys mean, and
not how the keys are made or compared. The renumbering of the states that
are kept is not modelled.

### The closure, a component at a time

`findEpsClosure` does not close each state by itself, as `closeAux` does.
It groups the states into components whose members all lead to each other
by joins by nothing, and makes one closure for a component: its members,
and the closures of the components its members are joined to, each
finished first. `closure_by_components` (in `RegexNfa.lean`) proves that a
closure made so holds exactly the states reached: given components whose
members do lead to each other, closures that hold what that says and
nothing else, and an order of finishing that has a component after those
it is joined to. Made a state at a time, from successors not yet finished,
the closure was once wrong over a cycle of such joins, which `(a*)*`
makes; the order is the hypothesis that rules that out.

### The walk that finds the components

`HobbesCore/EpsWalk.lean` has the compiler's walk (Tarjan's algorithm, kept
on a list of its own rather than the stack). `Walk` is what the loop
holds: `index`, the order each state was reached in; `low`, the earliest
order reachable from it among the states still open; the open states; the
states being walked, each with the joins it has still to follow; and the
closure of each finished state. `Walk.step` is one turn of the loop, case
for case, and `walkRun` the loop.

| Theorem | Statement |
|---|---|
| `WInv.step` | What the proof keeps holds after a turn if it held before: a reached state is open or finished and not both, the open states are in the order they were reached in, each state being walked leads to and is led to by the states opened since it, and each finished state's closure is the states it leads to. |
| `walk_closure` | Where the loop stops, every state of the automaton has a closure, and a state is in it exactly when the first leads to it by joins by nothing. |
| `epsClosures_eclose` | So the closures are the sets `eclose` is of, which the subset construction is proved over. |
| `step_turnsLeft` | For an automaton whose joins by nothing are all to states of it: each turn leaves fewer turns to go, counting a turn to enter each state not yet reached, a turn to leave each, and a turn for each join not yet followed. |
| `walk_stops`, `walk_total` | So the loop stops within `2 * size + joins + 1` turns, and gives every state its closure. |

The proof does not go by `closure_by_components`: it keeps each finished
closure right as the walk goes, which is what that theorem's order was
for. Its other two hypotheses are parts of what is kept (`Frame.pre`, that
the states opened since a state lead to each other through it; `GInv.cl`).

The compiler's count of the states it puts into closures, past which it
refuses the expression, is not in the model: it counts a finished closure
once for each component that takes it in, by which closure it is, and the
model's closures are lists with no such identity.

The stage "closures over joins by nothing" of `difftest.sh`
(`lean/difftest/epswalk.C`) makes 4,000 graphs of such joins at random,
with cycles, cycles joined to cycles and states joined to themselves, and
has `findEpsClosure` close each (through `epsClosureOf`, which
`regex.H` declares for this). `difftest --epswalk` has the model walk the
same graphs, allowed the turns `walk_stops` says are enough, and requires
it to stop and give every state the same closure: all 4,000 agree and none differ.

### The function the automaton is compiled to

Once its equal states are merged the automaton is a table: for each state
the ranges of characters that lead anywhere, each with the state it leads
to, and what the state accepts. `makeDFAFunc` makes a function
`F(cs, i, e, s)` of the table in one of two ways: as an expression, a
switch on the state with a test of each range in turn or, where the ranges
are short, a switch on the character (`makeExprDFAFunc`); or, for an
automaton too large for that, as a call of the prelude's `runRegexDFA` on
the table itself (`makeInterpDFAFunc`).

`HobbesCore/DfaFn.lean` has the table, what the automaton does with a text
(`run`), and both functions (`exprFn`, `interpFn`), with a read outside the
text or outside the table as a failure.

| Theorem | Statement |
|---|---|
| `dispatch_look` | The tests the expression makes in a state lead where the table says, whichever of the three ways they are written in and whichever of the four ways a range is tested. |
| `exprFn_run` | For any table and `i ≤ e` within the text: the expression gives what the automaton does with the text from `i` up to `e`, and reads nothing outside the text. |
| `scan_look` | For ranges in order and apart: the look through them that stops at the first range past the character leads where the table says. |
| `interpFn_run` | For a table whose ranges are in order and apart and whose states are all in it, and a state in it: the call on the table gives what the automaton does, and reads nothing outside the text or the table. |
| `exprFn_interpFn` | So the two agree on such a table. |

The second needs more of the table than the first because it stops
looking early and reads the table at the state it is given without a
test; the expression gives -1 for a state it has no case for.

Not proved: that the table the compiler makes is the subset construction
of `RegexNfa.lean` with its states renumbered, and that its ranges are in
order and apart and its states all in it (the model's subset construction
is on sets of states and has no table to say it of; the comparison below
requires it of each table the compiler makes there). The functions are called with
`i` 0 and `e` the length of the text; nothing is said of a call with `e`
past it.

The stage "automata as functions" of `difftest.sh`
(`lean/difftest/dfafn.C`) makes 600 tables at random, has the compiler
make each into a function both ways (through `defineRegexDFAFn`, which
`regex.H` declares for this and which refuses a table that is not as
above), and runs each on 24 texts of characters at and either side of the
ends of the ranges. Then it has the compiler make the tables of 400
columns of one to three regular expressions made at random
(`regexDFATableOf`, which gives the table `makeRegexFn` compiles) and does
the same with each. `difftest --dfafn` requires every table, the
compiler's 800 among them, to have its ranges in order and apart and to
lead only to its own states, and the model's function of the same kind to
give the same for each text: 48,000 runs agree and none differ.

What a group of an expression captures (`(?<x>...)`) is the next
section's.

### What a group captures

A group written `(?<x>...)` binds `x` to the part of the text the group
matched. The compiler finds where that part is once the text is known to
match, from a table it makes for the expression (`makeCaptureTable`): one
array of ints that holds the expression as a program (the end of the
expression, tests of a character, branches with a preferred side, and
records of the position in a slot; a group has a slot for where it begins
and one for where it ends) and, beside it, what says of a position which
tests can be taken there and still reach the end of the expression at the
end of the text. That is an automaton of the expression reversed, or,
where the automaton would be too large, sets of tests as bits. The table
is read in two passes, without tests of where it is read: backward over
the text (`regexCaptureTrace` in the prelude, or the first loop of
`regexCaptureSpansOf`), and then forward through the program
(`walkRegexCaptures`), which at each position goes depth first through
the instructions it can reach without taking a character, the preferred
side of a branch first and no instruction twice, takes the first test the
backward pass left, and puts back the slots it wrote on the way to tests
it did not take. A match on such an expression calls these, so they run
in Safe programs, though the Safe subset refuses a call of them by name.

`HobbesCore/Capture.lean` has the readers step for step over the table as
a list of ints (`next`, `trace`, `search`, `walk`, `spans`, `spansOf`, and
`captureSpans` for the two the compiler puts together of them), with a
read outside the table, the trace, the slots or the text as a failure;
what makes a table one they can read (`Table.Wf`: the program within the
table, every instruction going on to instructions of the program and
recording in its slots, every state and offset of the automaton within
it, and the sets of bits with no bit past the tests) and a test of that
(`wfB`); the program the compiler makes of an expression (`compile`, as
`captureCodeF`); and what a group captures said without the table:
`specSpans` is the slots a matcher that backtracks (`bt`) settles on,
going depth first through the program over the whole text, the preferred
side of a branch first (the left of an alternative, another turn of a
loop), into no instruction twice at one position, and back from where
the match cannot be finished. That is the rule the comments of `regex.C`
and `funcdefs.C` give; it is not the longest match from the left
(`f(?<os>o*)obar` binds `o` from `foobar`). What is written after a group
is read as part of what the group binds, so `(?<x>a)*` binds all the
`a`s.

| Theorem | Statement |
|---|---|
| `captureSpans_some` (`CaptureWf.lean`) | For a table that is `Table.Wf` and any text of bytes, the readers give the slots: they read nothing outside the table, the trace, the sets, the slots or the text, and the walk at a position stops within the turns it is given. `trace_some`, `spans_some` and `spansOf_some` say it of each. |
| `wf_of_wfB` | A table that passes the test is `Table.Wf`. |
| `specSpans_answers` (`CaptureWalk.lean`) | The matcher does not run out of the calls `specSpans` gives it, so where `specSpans` gives nothing the matcher cannot finish the match however many it is given (`specSpans_none`). |
| `sim` | The walk at one position, which keeps what is left to do on a stack and puts slots back from it, does what the matcher does there by calling itself: it comes to have left what it had, with the same slots, where the matcher finds no way; and takes the test the matcher goes on through where it finds one. |
| `walk_spec`, `spansDfa_spec`, `spansSim_spec` | For a table that holds a program, and a backward pass that is exact (it leaves for each position the tests that take the position's character and that the matcher can finish the match after): if the matcher finishes the match, the readers give the matcher's slots. |

Not proved: that the table `makeCaptureTable` makes of an expression is
`Table.Wf` and holds the program `compile` makes, and that its backward
pass is exact, which is a statement about the automaton of the expression
reversed and about the sets of bits (the compiler's making of the table is
not in the model); and that the matcher finishes a match of exactly the
texts the expression means (`Regex.Matches`). The comparison below makes
each of those a test of every table and text it has. In the model an int
is an integer of any size, so nothing is said of a table too large for
its offsets to fit one.

The stage "groups of regular expressions" of `difftest.sh`
(`lean/difftest/capture.C`) makes expressions with named groups at random,
puts one to three in the rows of a match that gives what its groups
bound, and runs each match on 16 texts, some made to match. Each match is
compiled twice: as it is, where every table has the automaton, and with
the compiler allowed only the DFA states the match itself needs
(`cc::regexMaxDFAStates`), where some tables do without one. The tables
are the ones the compiled match reads: they are asked for with
`makeRegexFn` on the same expressions with no DFA states allowed, so that
the answer can only be what the compiler kept for the match. The
positions are found by the expression `unpackCaptureVars` makes for the
match, compiled by itself. `difftest --capture` requires every table to
pass `wfB` and to hold the model's program of its expression; the readers
of the model to give the positions the compiled code gave, with no
failure; the backward pass to be exact at every position (`exactB`); the
positions to be those of `specSpans` where the text matches, and to cut
out of the text what the compiled match bound each group to; and the
matcher to finish a match of exactly the texts `Regex.accepts` accepts:
902 tables (770 with an automaton, 132 without) and 14,432 runs agree,
5,706 of them on a text that matches, and none differ.

## What `===` computes

`HobbesCore/PreludeEq.lean` is about equality in the prelude
(`lib/hobbes/boot/eq.hob`). The prelude defines `===` once for each shape
of type, and the compiler puts the definitions together for each type a
program compares at:

| Lean | The prelude |
|---|---|
| `eqAll`, for a tuple or record | `x.0 === y.0 and tupleTail(x) === tupleTail(y)`, and the same with `recordHeadValue` and `recordTail` |
| `eqCon`, for a variant | the two uses of `variantSplit`: values made with the first constructor are compared, one made with it and one not are different, and two not made with it are compared in the rest of the variant |
| `eqAll` after the lengths, for an array | `let n = size(xs) in n === size(ys) and eqLenEqArrs(xs,ys,0L,n)` |

| Theorem | Statement |
|---|---|
| `eqv_refl` | `===` is reflexive at a type whenever it is at the primitive values inside. |
| `eqv_symm` | Likewise symmetric. |
| `eqv_trans` | Likewise transitive. |
| `eqv_eq` | Where primitive values that are `===` are the same value, so are any values: the comparison leaves nothing out. |

Each is stated for whatever equality the primitive values have, because
not every one has every property: a NaN is not `===` to itself, so `===`
is not reflexive at `double`, nor at a record that holds one, and the
theorems say no more than that.

The model has the definitions above and not the instances of `eq.hob` for
a recursive type, a value in a storage file, or an enumeration (which
compares the tags alone). `==`, which compares values of different types
after converting one, is not in it either.

The stage `prelude equality` of `difftest.sh` ties the model to the
compiler. The group `LeanPreludeEq` (`lean/difftest/preludeeq.C`) makes
300 types at random out of `int`, variants, tuples and arrays, and twenty
pairs of values of each, the second often the first with something inside
it changed, and compares each pair with `===`. `difftest --preludeeq` has
the model compare the same pairs: of 6,000, both call 4,132 equal and
1,868 unequal.

## The types of the prelude's functions

A function of the prelude that is not a member of an instance (`repeat`,
`range`, `map` at an array, ...) is in the model as a term, and the
theorems about one took its type as a hypothesis. `HobbesCore/PreludeTypes.lean`
gives each function of the registry its type as a statement of its own:
the term has, by the typing rules, the type the prelude gives the
function, at every type of element (`repeatFn_typed`, `mapFn_typed`,
`foldGroupsFn_typed`, ...; 35 functions, and each loop one is written
with). So a call with arguments of those types has the result type by the
rule for a call alone (`repeat_call_typed`).

The terms are the prelude's functions where a sequence is an array, a key
is a `long`, and a `bitvec` is its bytes; `range` is there at `long` and
at `int`, and `fmap` and `ffilterMMap` for a function and for a closure.

`preludeSigs` lists each function with an expression that names it at
particular types (`map :: (int -> long, [int]) -> [long]`) and its theorem
at those types. The stage "types of prelude functions" of `difftest.sh`
(`lean/difftest/preludetypes.C`) has the compiler type each expression,
and `difftest --preludetypes` requires the type it gives to be the type
the theorem is about: all 36 agree.

### What four of them return

The theorems about the loops that fill a new array say that every cell of
the result is written. `HobbesCore/PreludeValues.lean` says what is in the
cells, for `repeat`, `range`, `reverse` and `map`, by following each loop
again with the cells written so far in its invariant. Each is a run from
any store that has the arguments, to the address of a new array, and
nothing that was in the store changes.

| Theorem | What it says |
|---|---|
| `repeat_value` | `repeat(x, n)` for `0 ≤ n` runs to a new array that is `n` cells of `x`. |
| `repeat_negative` | For `n < 0` it stops with an error where the array would be made, with the store as it was. |
| `range_value` | `range(lo, hi)` runs to a new array of `rangeLen lo hi` cells with `lo + m` in cell `m`: no cells where `lo > hi`, and otherwise `hi - lo + 1` of them as `long` arithmetic gives that number (none if it is not positive). |
| `rangeLen_eq` | Where `lo ≤ hi` and `hi - lo + 1` is below 2^63, `rangeLen lo hi` is that number. |
| `reverse_value` | `reverse(xs)` runs to a new array as long as `xs` with `xs[n-1-m]` in cell `m`. |
| `map_value` | `map(f, xs)` runs to a new array as long as `xs` with `g m` in cell `m`, where `g m` is what the call of `f` on element `m` runs to. |
| `repeatEx_value`, `range_1_3`, `map_neg` | `size(repeat(7L, 5L))`, the whole term of that test expression, runs to `5`; `range(1L, 3L)` runs to `[1, 2, 3]`; and `map` of negation over an array of `long`s runs to the array of each negated. |

The elements are values that are stored as they are: a constant, a function,
an array. A record, a variant or a fixed-length array is copied into its
cell, and what the cell then holds is the address of the copy, which these
statements do not describe. `reverse` and `map` are of an array shorter
than 2^63. `map_value` is of a function whose call on the record of each
element runs, from any store, to a value stored as it is, and adds objects
to the store and changes none; `map_neg` is one such. A function that reads
or writes the store is not covered. The general differential test already
runs these expressions, so there is no stage for this file.

## What is written is read back

`HobbesCore/BlockCodec.lean` is about the class `BlockCodec` in the prelude
(`lib/hobbes/boot/proccodec.hob`): `writeTo` and `readFrom`, which carry a
value to another process and back, as an argument of an expression it is
asked to evaluate or as the result. The prelude defines the two once for
each shape of type:

| Lean | The prelude |
|---|---|
| `enc`, `dec` at `prim k` | `fdWriteInt` and `fdReadInt` and the rest: the `k` bytes of the value |
| at `arr e` | the length as a `long`, then each element. `fdReadBlockLen` refuses a length below 0 or over `maxLen e`, which is `maxBlockCodecArrayBytes` over the size of an element. Where an element takes no memory, the array is its length alone. |
| at `tup ts` | each member in turn, for a tuple and for a record |
| at `var ts` | the position of the constructor as an `int`, then what it holds. `readVarByTag` counts the tag down the constructors, and `fdRejectBlockTag` refuses one that is no constructor's position. |

A read is `none` where the bytes run out, or a length or a tag is refused.

| Theorem | Statement |
|---|---|
| `dec_enc` | For a value `v` of a type `t` that can be sent, `dec t (enc v ++ rest) = some (v, rest)`: reading what was written gives the value back and leaves what followed it. |
| `dec_enc_all` | Reading the bytes of one value leaves none. |
| `empty_v` | A type that takes no memory has one value, and it is written as no bytes. This is why an array of them can be read without reading its elements. |
| `dec_spec` | The other direction: bytes that `dec` reads as a value `v` of a type `t`, leaving `rest`, are `enc v ++ rest`, and `v` is a value of `t` that can be sent. So nothing is read that could not have been written, and no array that is read is longer than the reader allows, however the bytes were made. |
| `dec_inj` | Two runs of bytes read whole as the same value are the same bytes: a value has one encoding. |
| `dec_suffix` | A read takes bytes from the front and leaves the rest as they were. |
| `dec_arr_bound` | An array that is read has no more elements than the bytes it was read from, less the eight of its length, where its elements take memory: each is written as at least a byte (`enc_pos`). So what a read builds is bounded by what it was sent as well as by the limit. |

A value "can be sent" (`V.has`) when it has the type, none of its arrays is
longer than the reader accepts, and no array has `2^63` elements or more.
The first of these conditions is real: a writer does not check a length
against the limit, so it can write an array that its reader, with the same
limit, refuses.

The model reads from memory, as a network server reads a request (an
`FDMemoryChannel`): a read that runs out of bytes fails. A read from a
descriptor that fails fills the value with zeros, marks the descriptor bad
and leaves the caller to ask, which the model does not have. Static
arrays, enumerations whose constructors are not numbered from 0, recursive
types and opaque types sent as their representation are not in it.

The stage `block codec` of `difftest.sh` ties the model to the compiler.
The group `LeanBlockCodec` (`lean/difftest/blockcodec.C`) makes 300 types
at random out of `()`, `byte`, `int`, `long`, variants, tuples, records and
arrays, and six values of each, with the limit on an array set to 64 bytes
so that it is met. Compiled code writes each value to memory, then reads a
value of the type from what was written, from that with more after it,
from that cut short, and twice from that with a byte changed, and writes
out again whatever it read. `difftest --blockcodec` has the model do the
same: all 1,800 values are written as the model writes them, and of 8,514
reads, both get the same value from the same number of bytes in 5,836 and
both get none in 2,678.

## The divisions of the arithmetic coder

`HobbesCore/ArithRange.lean` is about the coder of compressed series in
`include/hobbes/cfregion.H`. `crbitstream::svalue` divides by `r`, the width
of the decoder's range, and `crbitstream::shift` and `cwbitstream::write`
divide by `cinterval`, the sum of a model's symbol frequencies. Neither
divisor is tested where it is used, and the file shows that neither needs to
be. The state is modelled with `UInt32`, which wraps as the coder's
`uint32_t` does, and nothing is assumed of the bits that are decoded.

| Theorem | What it says |
| --- | --- |
| `reach_ok` | In every state that a decoder can be in (`Reach`), `low ≤ high ≤ 0xFFFF`, so `r` is from 1 to 2^16. The states are those after `reset`, after each turn of the loop of `shift`, after an exception from reading a bit in the middle of a turn, and after a writer has put more bits in the batch (`setBitsPut`, which can make `value` any 16 bits). |
| `svalue_divisor_ne_zero`, `shift_divisors_ne_zero` | So `r` is not 0 in `svalue` or in `shift`, `cinterval` is not 0 in `shift`, and `r * chigh` does not wrap. |
| `svalue_guard` | If `svalue` gives a point inside the interval, then `low ≤ value ≤ high`. The lookup that follows every `svalue` throws for a point outside the interval, so `shift` only runs with `value` in range, and then leaves a range with `value` in it (`narrow_valueIn`). This is why a range can't become empty even when a `shift` was cut short and left it narrower than the interval. |
| `svalue_exact` | With `value` in range, `(value - low + 1) * cinterval - 1` does not wrap and the point is inside the interval. With `value` out of range the product can wrap, and `svalue_guard` says the lookup then throws. |
| `shift_settled`, `settled_width` | After a `shift` that returns, the range has the middle of the code space in it and is not inside the middle half, so `r > 2^14 ≥ cinterval`. `renorm_ends`: the loop returns within 17 turns. |
| `settled_of_check`, `enc_narrow_ok`, `encStep_ok`, `enc_exit` | The encoder, which has no `value` to check: a stored state that `checkWriteState` accepts is settled, narrowing a settled range by any symbol of a model leaves one that is not empty, every turn of the loop of `write` keeps that, and the state it stores is settled again. Where the loop counts leading 0s (`__builtin_clz`, which has no result for 0), `high` is not 0 and `low` is not `0xFFFF`. |
| `interval_pos`, `interval_le`, `sym_of_find`, `sym_of_entry`, `sym_escape` | A table made of frequencies that `checkActiveFreqs` accepts has an interval from 1 to `fmax + 1 = 2^14`, and each of its entries is a part `clow < chigh ≤ cinterval`. An escaped symbol is coded in the count of symbols, 256 at most. |

That the C++ is this model is by reading, and these are what the reading
counts on:

- `arithn::code` and `arithn::freq` are `uint32_t`, `cbits` is 16 and
  `fbits` is 14.
- Every table that the coder is given is made by `dmodel0::init` or
  `DynDModel0::initWithState`, which both call `checkActiveFreqs` first, and
  a reader makes it from its own copy of the stored frequencies. A writer
  makes it from the frequencies in the mapped file, and reads them twice:
  another process that changes them between the two is outside the model.
  So is a program that calls `ucReaderRead` with a model that `ddmInit` was
  never called for (the boot script always calls it).
- The sort in `init` reorders the frequencies and puts those that are not 0
  first (`weights` takes a reordering, and stops at the first 0).
- Every `svalue` is followed by a lookup that throws unless the point is
  inside the interval (`cumFreqState::find`, and the test of an escaped
  symbol), and every `shift` is given what that lookup found, with nothing
  that reads a bit in between.
- A decoder is only used after `reset`: `value` has no initial value before
  it.
- `write` works on a copy of the stored state and stores it once, so an
  exception leaves a settled state; and nothing else changes the `low` and
  `high` stored with a batch while a writer has it.
- The loop of `write` is modelled with any count of bits up to what
  `__builtin_clz` gives, not with `__builtin_clz` itself.

## What the arithmetic coder reads back

`HobbesCore/CSeriesCoder.lean` is about the same coder as a coder of symbols
to bits and back: `cwbitstream::write` and `flush`, `crbitstream::reset`,
`svalue` and `shift`, the tables of `cumFreqState` and `dmodel0`, and how
`compressFixedSet` codes a symbol with them, through the escape when the
table has no entry for it. The ranges are those of `ArithRange.lean`, in
`UInt32`, and its theorems are what keeps the ranges settled here. The
encoder is a function from the parts `(clow, chigh, cinterval)` of symbols
to a list of bits, the decoder a function from a stream of bits to symbols,
and a model is a state with a table and what a coded symbol makes of it.

| Theorem | What it says |
| --- | --- |
| `svalue_finds`, `lookup_of_entry` | The step that arithmetic coding rests on, in the coder's arithmetic: if the encoder narrows a settled range to a symbol's part of an interval, then for every `value` inside the narrowed range `svalue` gives a point inside that part, and the lookup of a table finds the symbol whose part the point is in. |
| `loop_same_range` | Whatever bits the decoder reads, the loop of `shift` leaves the range that the loop of `write` leaves from the same range, and has read one bit for each bit that the encoder put or still owes (`roll`). |
| `loop_sync`, `part_sync`, `sym_sync` | The two side by side for a loop, a part and a symbol: if the stream goes on with the bits that the encoder puts, and after them the bit that comes next is followed by as many of its opposite as the encoder owes, then the decoder goes from the one `value` to the other, a `value` inside the range afterwards was inside it before, and `compressFixedSet::read` gives the symbol that `write` was given, escaped or not. |
| `roundtrip`, `roundtrip_flushed`, `roundtrip_unflushed` | For a model whose every table can be used (`Valid`), and any number of symbols: a decoder that reads the bits that were put, followed by those of `flush` and then anything, or followed by a 1 and then only 0s (what a reader takes past the last bit of a batch that is not full), gives the symbols that were coded and ends with the encoder's model. `fixed_roundtrip` is this for a table that does not change. |
| `add_inv`, `inv_check`, `initTable_valid` | The model of bytes: the counts that a table is made of are all 0 or add up to `fmax`, so `checkActiveFreqs` accepts them every time `add` makes a table, and the table is one that can be used: no entry is empty, the interval is at most 2^14, and a symbol with no entry can be escaped. |
| `dmodel0_roundtrip_flushed`, `dmodel0_roundtrip_unflushed` | So the round trip holds for `dmodel0` from a new series, for sets of up to 256 symbols: the reader makes the tables that the writer made, from the symbols it decoded. |
| `load_toNat` | What `reset` shifts into `value` is the first 16 bits. |

The stage "compressed series coder" of `difftest.sh`
(`lean/difftest/cseriescoder.C`) writes 313 batches into a storage file as
`cwseries` does, with `cwbitstream` and `compressFixedSet` for sets of 256, 2
and 5 symbols, from no symbols to 34000 (the model of bytes makes its table
again at each 16383), flushed and not, and reads each back with
`crbitstream`. Then it has a new reader decode each batch 16912 more times
with one stored bit flipped or the stored position moved back. `difftest
--cseriescoder` requires the model to put exactly the stored bits and leave
the stored range and `roll`, and to take as many bits and decode the same
symbols as the reader did, also from the changed bits (where what is decoded
is not what was written). All 17225 agree.

Not shown, and what the reading counts on:

- The loop of `write` takes several bits in a turn (`__builtin_clz`); the
  model takes one. That the bits and the range are the same is read, and the
  stage compares them; `ArithRange.lean` has the turn of several bits
  (`EncStep`).
- `addbits`, `addzeroes` and `addones` are taken as putting bits at the end
  of a list, and a reader as taking them in order and then a 1 and 0s.
  How the bits are laid out in segments, and how a reader finds where they
  end, is not in this file.
- The sort of `dmodel0::init` is modelled as a merge sort of the symbols with
  a frequency, by the same order. No theorem depends on the order: any order
  gives a table that can be used. That it is the order of `std::sort` is
  what the stage compares, from the first table that is made again.
- The round trip is for symbols of the model's set. `compressFixedSet::write`
  refuses any other before it reaches the coder.
- `roundtrip` starts from the range of a new batch and any state of the
  model that `Inv` is true of, which is how each batch of a series starts;
  the two theorems for `dmodel0` are stated for a new series.
- Nothing is shown of a decoder that reads bits which were not written, or
  were changed, beyond what `ArithRange.lean` shows (its range is never
  empty and it never divides by 0). The symbols it gives then are only
  compared by the stage.
- A writer that adds bits to a batch while it is read (`setBitsPut`), and
  the limits on what a reader takes from a batch, are not in this file.

## The bits a compressed series is read from

`HobbesCore/CSeriesBits.lean` is about how a reader finds the bits that the
coder of the two sections above decodes, in a file that somebody else wrote:
`mapAlignedInFile`, `mapCBatch`, `mapCSegment`, `crbitstream` apart from its
arithmetic (`reset`, `getbit`, `storedbit`, `look`, `setBitsPut`, `bitLimit`,
`pastEnd`, `bitsLeft`, `checkedArrayLength`, `arrayCapacity`), the walk
`crseries::loadReadState` makes of a series' nodes, and what
`cwbitstream::initFromRoot` checks of a batch before a writer goes on from
it (a writer maps a batch and each segment with `ensureInDataPages`, by the
table of pages that `FRegion.readFile` gives for the file's bytes, see
[Storage files](#storage-files)), all in `include/hobbes/cfregion.H`. Every offset, link, position and
count in these comes out of the file. Each reader is a function of the
file's bytes that gives what it read or its refusal, and the model has marks
of its own for a bit asked for outside a segment's bits and for a walk that
does not stop, which the theorems say are never come to.

| Theorem | What it says |
| --- | --- |
| `mapAligned_res`, `mapIn_iff` | What `mapAlignedInFile` maps is at a multiple of 8 and wholly inside the file, and the model refuses a range exactly when `ensureDataInFile` does. |
| `reset_res`, `getbit_res`, `Inv.inside` | From `reset` on, a reader keeps `Inv`: the segment it holds was mapped, aligned and inside the file, with the file's bytes, and its place in it is not past the segment's 4088 bytes of bits. `getbit` gives a bit and a reader that keeps `Inv`, or a refusal the code makes, and never the mark for a bit outside the segment. |
| `tailWalk_res`, `nodeWalk_res` | The walk along a batch's segments and the walk along a series' nodes stop by themselves. On links that come back on themselves each is refused, after as many links as the file has room for segments (or nodes) and one, so a reader remembers no more batches than that. |
| `getbit_past`, `limit_le` | A reader that has read the bits that were put takes nothing more from its segments: it reads a 1 and then 0s and stays where it is. The bits put are those of the segments the links lead through and the batch's position in the last, held to a segment; they are at most 32704 for each segment the file has room for and two, and the limit is past them by a `roll` of at most 32704 and the sixteen a decoder reads ahead. |
| `checkedArrayLength_known`, `checkedArrayLength_bound`, `arrayCapacity_known` | A length is accepted only if it is at most a million or at most 49152 for each bit left up to the limit and one more, and room is made for no more elements than the bits left and one. |
| `pastEnd_known` | `pastEnd` is whether more bits were read than the limit. |
| `openWriter_res` | A writer that goes on from a stored series ends its walks, is left with a batch and a segment that are aligned and inside the file, changes no length by clearing the bits past the position, and has checked the batch as it is after the clearing: a position inside the segment or just at its end, and an encoder range the encoder leaves. |
| `openWriter_data`, `tailWalkW_res` | A writer opens only on a root node whose first word is 1 (one that is neither 0 nor 1 is refused, as is such a node after the last batch's). Its batch, and every segment it walked from the batch's head, the one it is left with among them, are not at 0 and lie in pages that the file's table has with the type data. The file it leaves is the file with that segment's bits cleared past the stored position: every byte before the segment and from its link on is as it was. The model gives a changed file only where a writer opens. |

- **What the comparison does.** `LeanCSeriesBits`
  (`lean/difftest/cseriesbits.C`) writes series of `unit`, `bool` and bytes
  with `fregion::cwriter` (one batch has two segments) and a series of `long`
  with compiled code, and then runs the readers on each file whole, cut
  short, and with one word changed: every link set to nothing, to itself, to
  earlier nodes and segments, to places that just fit and just do not, to
  unaligned ones and into and across each page that is not data (the table
  of pages and the pages of bindings), positions and pending bits set to
  nothing, to a segment's bits and past them, and single bytes of nodes and
  batches, a node's first word set to 2 and to the largest number among
  them. For 9593 cases
  `difftest --cseriesbits` requires the model to give what `crseries<unit>`,
  `crbitstream` and `cwbitstream::initFromRoot` did: the values counted, the
  bits read (by a hash) with the limit, `pastEnd`, `bitsLeft` and the answers
  on eleven array lengths, the node, batch and segment a writer is left with
  and the segment's bits after the clearing, or the same refusal. The
  harness also reads the file back after a writer has opened, and marks a
  byte changed outside the bits of its segment; there is none.
- **A file that does not change.** The model reads fixed bytes. The waiting
  a reader does for a writer that is between two segments (`awaitSegment`),
  and a batch that grows while it is read, are not modelled; `setBitsPut` is
  transcribed whole, but the theorems are about a file in which it runs once.
- **Not proved.** That the bits read are the bits a writer put (the section
  above is about the coder; nothing here is about a writer's segments), and
  anything about `crseries::next` beyond the walk of the nodes: the reader of
  values is compared for `unit` only, whose values take no bits. A stream
  that was told there are no more batches (`finish`) reads on along its
  segments' links for as long as it is asked; `crseries` does not ask.

## How the model differs from Hobbes

The model is shaped so that every term former has a fixed number of subterms,
which keeps the proofs to plain structural induction:

- A record or array literal is built one member at a time, from `recNil` and
  `recCons`, or `arrNil` and `arrCons`.
- A `case` is taken apart one constructor at a time: `vcase e l b r` runs `b`
  if `e` was built with `l`, and otherwise runs `r` on `e` at a variant type
  with `l` struck off. `absurd` closes the chain.
- Record member lists and variant constructor lists are rows inside the one
  inductive of types, so `record unit` can be written. No rule gives a term
  such a type.

- A variant's constructors are names. Hobbes numbers them as well, and
  types a variant without its first constructors as the variant with those
  hidden, so that the ones left keep their numbers. The model's type for
  such a tail has the constructors that are left, and `vlift` takes a value
  of it as a value of the variant. So the model does not tell a variant's
  tail from a variant written with the same constructors, which Hobbes does:
  the two are numbered differently, and it refuses the one for the other.

The model is a superset in two ways: a row may repeat a label (the first
wins), which Hobbes rejects, and `recCons` and `arrCons` accept any term as
the tail, not only a literal.

An array literal is built from the back: `[]` makes an empty array, and each
element put in front makes a new array one longer. Hobbes makes the array
once. Nothing can tell the two apart, because nothing holds a reference to
the arrays made on the way. A record literal is built the same way.

### Records and variants in the store

Compiled code passes a record or a variant by reference, and keeps one that
is a member of an array, a record or a variant inside that object. So
`s = r` is another name for `r`, `{a = r}` has a copy of `r`, `x = s.a` is a
reference into `s`, and `s.a <- t` writes `t` over the member that `x` refers
to. `test/Structs.C`, `test/Arrays.C` and `test/Variants.C` have a test of
each.

The model gives every record and variant an address. A member that is a
record or a variant is an object of its own, which the member's cell holds
the address of and no other cell does. Storing a value (`CopyAll`) copies a
record or variant to a new object, and its members with it; where the cell
already holds a record it copies over that record instead, member by member,
so `x` above sees what was stored.

Two things are different from the compiled code:

- A variant in the store typing has the type with the one constructor it was
  made with (`locVar`), because `vcase` passes the variant on at a type with
  a constructor struck off. So a variant written over one with another
  constructor is a new object in the model. A reference to the old one, taken
  before the write, goes on seeing the old one; in compiled code it sees the
  new one.
- A reference to the payload of a variant, taken before another variant is
  written over it, sees the old payload in the model. Compiled code has it
  see the new bytes, at the old payload's type. With another constructor
  those are not a value of that type, and the model does not say what such
  code does.

A new array of records has no records in it in the model: `newArray(n)[i]`
is a read of an unwritten cell at any element type. Compiled code gives a
reference to the element, whose members are what has not been written. The
same goes for a member of a new record (`newPrim()` at a record type) that
is itself a record: in the model nothing is there until a record is assigned
to the member, and compiled code has the inner record's memory already.

### A member of a cell that was not written

One use of that reference is in the model: `a[i].f <- v`, the write of a
member of an array's element. In compiled code the element is the array's own
memory, so the write goes ahead whether or not anything was written to the
cell before. The differential test's exporter writes the `a[i]` of such an
assignment as `acell`, with the element's type, and the model has two rules
for it:

- where the cell holds a record, `acell` is that record (`Step.cell`), as a
  read of the cell is, and the member is written to it;
- where nothing was written to the cell, the cell is given a new record with
  the element's members, none of them written, and `acell` is that record
  (`Step.cellNew`). Reading a member of it before that member is written is
  the failure (`Fault.unwritten`).

Its type is the element's (`HasType.acell`), and progress, preservation and
determinism have it. Nothing else about a new array changes: there is one
term for `newArray` at every element type, a read of a cell that nothing was
written to (`a[i]` anywhere but on the left of such an assignment) is the
failure it was, and a program that writes its cells whole never takes the
second rule, so its run is step for step what it was. The proofs of the
functions that write a cell whole are of the terms the compiler exports, as
before, and the pinned terms are compared constructor for constructor
(`sameTerm`).

`SoundM`, the statement that everything in the store is written, does not
allow a record with a member that is not written, so it does not hold of a
store between the first write to a member of a new cell and the last. In a
program's own code (`Term.Ok`) `acell` is allowed all the same: such code can
reach only arrays with every cell written, where `acell` takes the first
rule (`Step.ok`). A function of the boot scripts that writes a new array a
member at a time says what the store is in between with a statement of its
own (`RecFill`, for `zip`). That is enough where nothing the function was
handed runs in between. Where something would, the callee's theorem needs
`SoundM` of a store that does not have it. `foldGroups` used to call `f`
with a new group part written, through a reference to the cell taken first
(`gv = gs[j]; gv.0 <- g; gv.1 <- f(x, z)`), which in the model is a read of
the cell; it now works the value out first and writes the two members one
after the other (`v = f(x, z); gs[j].0 <- g; gs[j].1 <- v`), and is proved
that way. See [ALLOCATIONS.md](ALLOCATIONS.md).

### Zeroed allocations

`newArrayZ(n)` and `newPrimZ()` hand back memory that is all zero bytes. What
that is as a value depends on the type, and the model has it only where the
zero bytes are a value a program can use:

| Type | What the zero bytes are | In the model |
|---|---|---|
| `()` | the unit value | `Prim.zero` |
| `bool` | `false` | `Prim.zero` |
| `char`, `byte`, `short`, `int`, `long`, `int128` | 0 | `Prim.zero` |
| `float`, `double` | +0.0 (bits all zero, not -0.0) | `Prim.zero` (`Float32.ofBits 0`, `Float.ofBits 0`) |
| an array `[p]` of one of those | `n` cells, each that zero | the term `anewz p n` |
| a fixed-length array `[:p\|n:]` of one of those | `n` elements, each that zero | the term `fnewz p n` |
| a record whose members all have a zero here | the record of its members' zeros | the differential test writes the record of zeros: no new term |
| an array of such records | `n` cells, each that record | the differential test writes `repeat(z, n)`, `z` the record of zeros: `repeat` is in the registry, so the program is in the safe subset with the registry and the theorems about it hold of it. No new term |
| an array `[a]`, as a member or an element | a null pointer and not an array of no elements: `size` of it reads through address zero | left unwritten: a read of it is a failure in the model (`Fault .unwritten`) |
| a function | a null pointer: calling it jumps to address zero | left unwritten |
| a recursive type, a `<std.string>` or other C++ object | a null pointer | left unwritten, or outside the model |
| a variant | the first constructor with a zero payload, which is a value only if that payload's zero is | not in the model: `newArray`, cells unwritten |

`anewz` and `fnewz` are typed at primitive element types only (`HasType.anewz`,
`HasType.fnewz`), and each has its step (`Step.newArrayZ`, `Step.newFarrayZ`),
the failure of a negative length (`Fault.newNegativeZ`, an error like
`newArray`'s), and its case in every theorem about the calculus: progress,
preservation, determinism, the evaluator and its completeness, the frame and
the bounds. What they make holds a value in every cell, so the invariants
that `newArray` breaks hold of them with nothing to show: `Term.allocFree`
and `Term.Ok` accept them (`cellsFull_replicate_lit`, `cellsOk_replicate_lit`),
and `safe_type_safety` and `filling_safe_type_safety` are about programs that
use them, `zeroedEx` being one.

Each zero in the table's first rows is compared with compiled code:
`Arrays/TheZeroOfEachPrimitiveType` reads one of every primitive type from a
zeroed array and from a zeroed fixed-length array, and the differential test
holds the model's value to the code's (a float's by its bits). The rows about
null pointers are what the compiler does with `option Safe` off, seen in
`hi -o no-Safe` and not tested, since each ends the process:
`size((newPrimZ()::{a:int,b:[int]}).b)` and
`size((newArrayZ(3L)::[[int]])[0])` are segmentation faults.
`(newArrayZ(2L)::[|a:int,b:long|])[0]` is `|a=0|`.

A program compiled with `option Safe` cannot name either form: `newArrayZ`
and `newPrimZ` are on the option's list with `newArray` and `newPrim`
(`eval/cmodule.C`), so the null pointers above are not reachable by writing
the allocation. What a Safe program reaches them through is the boot
scripts' functions, and what is shown of those is in
[ALLOCATIONS.md](ALLOCATIONS.md). So `anewz` and `fnewz` matter for a
function of the boot scripts that zeroes, which no longer needs a proof that
it fills what it allocates, and for a program compiled without the option.

Not done: `anewz` at a record type as a term of the calculus. It allocates
one object for the array and one for each cell, and every invariant here has
its allocation lemma for one object at a time.

## What is left out

(What is to be proved next, and in what order, is in [ROADMAP.md](ROADMAP.md).)

- **Assignment to anything but an array element or a record member.**
- **`unsafeSetLength` to more than the array has.** The model has the
  function for a length that is no more than the array's own, where it
  leaves the first elements. The boot scripts use it that way, to cut an
  array to the part a loop wrote; `selectKeys`, `selectKeysFrom`, `mergeWith`, `cmergeWith`,
  `mergeGroups`, `foldGroups`, `foldGroupsC`, `fixedCAStr`, `whereB` and `selectB` are the ones of those that are among the functions shown to fill what they
  allocate. A storage file's
  arrays are made with room and
  grown by it; those are outside the model.
- **`newPrim` at a type that is not a record or a fixed-length array**
  (a variant, a number). At those two it makes a value with nothing written
  to it, `rnew` and `fnew`, and reading a member or an element before it is
  written is a failure. A member of a new record that is itself a record is
  part of the record in memory, so it is there to be written to, with nothing
  written to its own members (`initN` in `HobbesCore/FillNested.lean`).
  `newPrimZ` and `newArrayZ` are in the model at some types and not at
  others: see [Zeroed allocations](#zeroed-allocations). [ALLOCATIONS.md](ALLOCATIONS.md) lists where the
  boot scripts allocate and what would show that each writes before it
  reads.
- **Type inference.** The rules say which typings are valid, not how
  `typeinf.C` finds one. Unification and principal types are not modelled.
- **Qualified types in the calculus.** The calculus describes a program
  after its constraints are resolved. Resolving class constraints, with
  functional dependencies and instances that need themselves, is modelled
  and proved apart from it (see [Type classes](#type-classes)). The other
  kinds of constraint an instance can need (a type taken apart or made, the
  type a name stands for, a member looked up, the size of a type) are
  functions in the differential test, checked against the compiler, with
  no theorem about them. A constraint of those kinds on an expression, not
  on an instance, is modelled only as the member and constructor lookups
  in `proj` and `inj`. The test of a constraint that takes a record or
  variant type apart is modelled and proved sound by itself (see
  [A record or variant type taken apart](#a-record-or-variant-type-taken-apart)),
  and when inference asks it is not.
- **That the search finds every resolution, outside plain instances.**
  `resolve?` is proved to find only resolutions, and, among classes whose
  instances are all plain, to find one wherever there is one, if it ends
  (see [Whether the search finds every instance](#whether-the-search-finds-every-instance)).
  For instances that take a record or variant type apart, or that get a type
  from a dependency of a class, there is only the check `refute` of each
  constraint the search found no instance for. Nothing says that a search
  ends, or that a constraint has only one resolution; that the search chooses
  as the compiler does is checked on the tests and not proved.
- **Top-level polymorphism**, and with it `TGen`.
- **`case` with a default branch**, `switch` on literals, and pattern
  matching, which Hobbes compiles to these. The differential test writes the
  first two in the model's terms, as above.
- **Division and remainder at `char` and `byte`.** Hobbes compares both as
  unsigned numbers, and the model does too. It divides a `byte` as an
  unsigned number, and takes the remainder of a `char` as a signed one, as
  C++ does with `char` on the machines Hobbes runs on
  (morganstanley/hobbes#829). The model has neither yet.
- **Shifts and bitwise operators at `short`**, which Hobbes does not have
  either, and `bnot`.
- **Type-level numbers, strings and functions.** A fixed-length array is in
  the model when its length is a number, and not when it is a type variable
  or is computed.
- **Anything done to a C++ value.** Its type is in the model as a name, and
  the functions a program binds from C++ to work on one are not. Passing an
  object as one of its base classes is not either.
- **Mutually recursive `letrec`** as a term of its own. The model binds one
  function. A `letrec` of several functions is bound one function at a time
  when none refers to another that refers back to it, which is how the
  pattern-match compiler uses one. Functions that do refer to each other can
  be written as one recursive function to a record of them (`knot`, with
  `knot_typed`), which is how the members of an instance that needs itself
  are modelled; the differential test does not write a `letrec` that way,
  so such an expression is still outside it.
