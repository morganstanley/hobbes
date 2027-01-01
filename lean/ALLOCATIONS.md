# Memory the boot scripts allocate

`newArray(n)` and `newPrim()` hand back memory with nothing written to it,
and a region hands out memory it has handed out before. `newArrayZ(n)` and
`newPrimZ()` fill it with zeros first. Every allocation in the boot scripts
(`lib/hobbes/boot`, `bin/hog/boot`) and the ones the compiler writes for a
match (`lang/pat/regex.C`, `lang/pat/dfa.C`) uses the zeroing form, but for
the ones in the first table below.

The model has the zeroing forms at primitive element types (`anewz`,
`fnewz`: see "Zeroed allocations" in [README.md](README.md)), where what
they make has a value in every cell, and a function that allocates with one
of those needs no proof that it fills what it allocates. At an element type
whose zero is a null pointer (an array, a function, a recursive type) the
zeroing form is no safer to read from than the other, and the sites below
that are "not filled" at such a type rely on nothing reading it.

A site goes back to the form that does not zero when it is proved that
everything in the memory is written before any of it can be read: that is
step 4 of goal 1 in [ROADMAP.md](ROADMAP.md). This is the list of sites and
what a proof of each has to show. The classes are from reading the code;
what is proved is in the next section.

## Proved, and allocating without zeros again

| Function | Theorems (in `HobbesCore/Fill*.lean`) | What they leave out |
|---|---|---|
| `repeat` (`farray.hob`) | `repeat_fills`, `repeat_never_fails` | Nothing: `x` is any value of a type. |
| `unzip` (`farray.hob`) | `unzip_fills`, `unzip_never_fails` | Nothing. |
| `selectRange` (`farrfilt.hob`) | `selectRange_fills`, `selectRange_never_fails` | Nothing. The bounds can be any two numbers. |
| `toArray` (`list.hob`) | `toArray_fills`, `toArray_never_fails` | A list that is not a chain of written cells ending at the empty list: one with a cell that was allocated and not written, or one made to lead back to itself, which has no end. |
| `concat` (`farray.hob`) | `concat_fills`, `concat_never_fails` | An array of arrays whose lengths do not sum to a `long`, and one with a cell that was allocated and not written. |
| `alflatten` (`list.hob`) | `alflatten_fills`, `alflatten_never_fails` | A list of arrays whose lengths do not sum to a `long`, one that is not a chain of written cells ending at the empty list, and one with an array that has a cell that was allocated and not written. |
| `newBitvec` (`farrfilt.hob`) | `newBitvec_fills`, `newBitvec_never_fails` | A negative `n`, which `newArray` refuses: the run stops with that error. |
| `fixedRange` (`zstorage.hob`) | `fixedRange_fills`, `fixedRange_never_fails`; in the registry as a call, `fixedRange_RunsOwn` (`HobbesCore/RegistryFixed.lean`) | A length that is not a `long`, which no type has. |
| `reverse` (`amapping.hob`) | `reverse_fills`, `reverse_never_fails` | An `Array` that is not `[a]`: the loop reads through the class's `element`, and the proof is of the one for `[a]`. |
| `range` (`farray.hob`) | `range_fills`, `range_never_fails`; at `int`, `rangeI_fills` (`HobbesCore/RegistryRangeInt.lean`) | A type of number that is not `long` or `int`: the proofs are of the terms for those two. The loop stops at the array's length and not at `hi`, so it does not depend on what `lo + 1` or `hi - lo` come to. |
| `select` (`farrfilt.hob`) | `select_fills_or_stops`, `select_stops_only_with_an_error` | Nothing. It stops with an error at an index that `xs` does not have, and the theorems say that this is the only way it stops. |
| `map` (`farray.hob`) | `map_stops`, `map_fails_only_in_the_function` | That a run ends: `f` may not. Every run that has stopped is at the new array with every cell written, or is about to fail in a call of `f`, which cannot reach the array. |
| `mapRange` (`farray.hob`) | `mapRange_stops`, `mapRange_fails_only_in_the_function` | The same as `map`, and a range that is not `0 ≤ i ≤ e`: with `e` below `i` the new array would have a negative length, which `newArray` refuses, and with a negative `i` the first read is outside the source, which stops with that error. |
| `fmap` on `[:a\|n:]` (`zstorage.hob`) | `fixedFmapG_stops`; in the registry, `fixedFmap_FillsOwnRec` (`HobbesCore/RegistryFixedMap.lean`) | That a run ends, as for `map`; and an `f` that can reach `xs`, or the record or array that holds it, and so can store over it an array with cells that were never written. |
| `fmap` on `[a]` (`farrfilt.hob`) | `fmapG_stops` | That a run ends, as for `map`. It is proved for any code as `apply` and `element`, so for a plain function and for a closure. The instances in `storage.hob`, which size the array by a stored count and cannot be exported, still zero theirs. |
| `mapC` (`farray.hob`) | `mapCFn_stops` | That a run ends. |
| `mapIdx` (`farray.hob`) | `mapIdxFn_stops` | That a run ends. `f` is given `xs` itself, and may write to it. |
| `scanl` (`farray.hob`) | `scanlFn_stops` | That a run ends. |
| `filterMap` (`farrfilt.hob`) | `filterMapFn_stops` | That a run ends. Both of its arrays are covered. It is proved for `xs` an array with every cell written. |
| `ffilterMMap` on `[a]` (`farrfilt.hob`) | `ffilterMMapG_stops` | That a run ends. Both of its arrays are covered, for any code as `apply` and `element`. The two instances in `storage.hob`, which size the first array by a stored count and cannot be exported, still zero theirs. |
| `defElementsWith` (`amapping.hob`) | `defElementsWith_stops` | That a run ends. It is proved for `xs` an array (or anything else that is stored as it is) and any function to read it with. The other instances of `Array` pass the same loop an `xs` that is a record. |
| `takeS` (`streams.hob`) | `takeSFn_stops` | That a run ends: a stream has no end. A negative `n` is refused by `newArray`. |
| `zipWith` (`farray.hob`) | `zipWithG_stops` | That a run ends. It is proved for `xs` and `ys` arrays and any code as `element`. |
| `convert` at a record or a tuple (`convert.hob`) | `newInto_stops`, `newIntoN_stops`, `newIntoN_fails_only_in_the_members`; with no record inside it, in the registry as a family, `IntoFam.fillsOwnRec` (`HobbesCore/RegistryInto.lean`); with records inside it, `nested_never_unwritten` (`HobbesCore/RegistryNested.lean`) of the call and the members read of its result | That a run ends: the code that converts a member may not. Every run that has stopped is at the new record with every member written, and every member of each record inside it, or is about to fail in the code for a member's value, which cannot reach them. The bytes between members are not written; nothing reads them as a member. An instance of `ConvertInto` defined outside the boot scripts has to write its member as these do. |
| `readFrom` at a record or a tuple (`proccodec.hob`) | `newInto_stops`, `newIntoN_stops`, `newIntoN_fails_only_in_the_members` | The same, with the code that reads a member from the connection for the code that converts one: where a read fails, by an error or because the connection ended, the run stops there and the record is not handed back. An instance of `BlockDecInto` defined outside the boot scripts has to write its member as these do. |
| `flip` (`flip.hob`) | `newInto_stops`, `newInto_fails_only_in_the_members`, `flipMembers_around`; in the registry as a family, `IntoFam.fillsOwnRec` (`HobbesCore/RegistryInto.lean`) | The same chain, where the code for a member is `map` over the array of records with the function that takes the member of that name. An instance of `FlipInto` defined outside the boot scripts has to write the first member of what it is handed and hand on the tail as well. |
| `selectKeys` (`farrfilt.hob`) | `selectKeysG_reaches` (`HobbesCore/RegistrySelectKeys.lean`), and `selectKeys_reaches` at `long` | Keys that are not of a primitive type (an array, a record): the proof is of the term with a primitive type's comparison in it, at any such type. The array is as long as `ks` and is cut to the pairs written. |
| `selectKeysFrom` (`farrfilt.hob`) | `selectKeysFromG_reaches` (`HobbesCore/RegistrySelectKeys.lean`), and `selectKeysFrom_reaches` at `long` | Keys that are not of a primitive type, as for `selectKeys`. The place in the keys it starts at is any number. |
| `mergeWith` (`sscan.hob`) | `mergeWith_FillsOwnRec`, `mergeWith_KeepsRec` (`HobbesCore/RegistryMerge.lean`) | That a run ends: `p` may not. And keys that are not `long`. The array is as long as `xs` and `ys` together and is cut to the cells written; a `p` that writes to `xs` or `ys` cannot change how long they are, and every write to the new array is checked. |
| `cmergeWith` (`sscan.hob`) | `cmergeWith_FillsOwnRec`, `cmergeWith_KeepsRec` (`HobbesCore/RegistryCMerge.lean`) | That a run ends: `ak` and `bk` may not. And keys that are not `long`. |
| `mergeGroups` (`sscan.hob`), which `preJoinBy` ends with | `mergeGroups_reaches` (`HobbesCore/RegistryMergeGroups.lean`) | Keys that are not of a primitive type (an array, a record): the proof is of the term with a primitive type's comparison in it, at any such type (`mergeGroupsG K`). The array is as long as the two sequences of groups together and is cut to the cells written; each cell is written whole, as a record of the key and the two groups. |
| `zip` (`farray.hob`) | `zip_reaches` (`HobbesCore/RegistryMembers.lean`) | `zip` of anything but two arrays (a list, a file's array): the proof is of the term where `element` is a checked read of an array. The array is one of pairs and each cell is written a member at a time, `r[i].0` and then `r[i].1`; the model gives the cell a record with neither member written at the first of the two (`acell`, `Step.cellNew`), and the proof follows both writes to each. |
| `foldGroups` (`sscan.hob`), which `countBy`, `groupBy`, `unique` and `partition` go through | `foldGroups_FillsOwnRec`, `foldGroups_KeepsRec` (`HobbesCore/RegistryGroups.lean`) | That a run ends: `gby` and `f` may not. And keys that are not of a primitive type: the proof is of the term with a primitive type's comparisons in it, at any such type (`foldGroupsG K`, `foldGroupsCG K`). The array is as long as the sequence and is cut to the groups found. A group is written a member at a time, the key and then the value, and nothing the function was handed runs between the two writes: the value is worked out first. |
| `foldGroupsC` (`sscan.hob`), which `countByC`, `groupByC` and `partitionC` go through | `foldGroupsC_FillsOwnRec`, `foldGroupsC_KeepsRec` (`HobbesCore/RegistryGroupsC.lean`) | The same, where the function that gives the key is a closure. |
| `showFA(cs, i, e)` at `char` (`show.hob`), through `fixedCAStr` | `fixedCAStr_reaches`, `fixedCAStr_FillsOwn`, `fixedCAStr_Keeps` (`HobbesCore/RegistryShow.lean`) | Nothing: the ends are any two numbers. An `e` before `i` and an `i` that `cs` does not have stop with an error. The array is `e - i` long and is cut at the first `'\0'` to the cells written. |
| `showFA(xs, i, e)` at `byte` and at any type with a `show` (`show.hob`), through `showSAElems` | `showSAElems_FillsOwnRec` (`HobbesCore/RegistryShow.lean`) | That a run ends: the function that shows an element may not. The ends are any two numbers, as at `char`. The pinned terms are the instance at `byte` and the one at `int`; at another element type the instance is the same code with that type's `show`, which the proof takes as any function it is handed. |
| `whereB` (`farrfilt.hob`) | `whereBFn_FillsOwn`, `whereBFn_Keeps`, `whereBFn_InBounds`, from `whereB_reaches` (`HobbesCore/RegistryWhere.lean`) | A bit vector of 2^63 bytes or more. The array is sized by the bits set in every byte of the bit vector (`counts` of `bvCount8`, which reads the table `nybBCounts`), and the loop writes cell `j` for each bit set below the bit vector's length and cuts the array to `j` at the end. The proof does not use what the count comes to: each write is a checked one at the next cell, and what is answered is the cells written. A bit vector can be made from any bytes. `bvLength` stops with an error at one whose first byte does not fit the bytes it has, which the model has as a division by zero (see `HobbesCore/FillWhere.lean`), and one whose spare bits are set has a count that is more than the bits the loop finds: the answer is the cells it wrote. |
| `selectB` (`farrfilt.hob`), which `filter` and `ffilterMap` end with | `selectBFn_FillsOwn`, `selectBFn_Keeps`, `selectBFn_InBounds`, from `selectB_reaches` (`HobbesCore/RegistryWhere.lean`) | The same, and `selectB` of anything but an array: the proof is of the term where `element` is a checked read of an array. An index set past the end of `xs` stops the run at that read. |
| the compiler's call of `regexCaptureChars` (`patterns.hob`), written for a regex whose capture groups are found without a DFA (`unpackCaptureVars` in `lang/pat/regex.C`) | `regexCaptureChars_fills`, `regexCaptureChars_never_fails` (`HobbesCore/FillCaptureChars.lean`) | A string that is not `[char]` (a `std::string`, a `<char>`, a file's array): the loop reads through the class's `element`, and the proof is of the one for `[char]`. Whatever `element` is, it is handed `cs` and a place and not the new array. The loop stops at the `e` it is handed and not at the length of the new array, so the proof is of the call the compiler writes, `regexCaptureChars(cs, 0L, size(cs), newArray(size(cs)))`, where both are the length of `cs`, and that call is the term that is pinned. The new array ends as a copy of `cs`, cell for cell. |

Each is of a call that has a type, in a store that is what a typing says. An
element that is a record, a variant or a fixed-length array is copied into
its cell, and that the copy can be made is `copy_blank` in
`HobbesCore/Copy.lean`.

A proof is of the term the exporter writes for the function, and
`lake exe difftest ... --pinned` checks that the term is still that one. The
method, for a loop that calls no function it was handed: build the loop's run
in the model, by induction on the cells left to write, and conclude from
`Step.det` that it is the only run. A loop that calls a function it was
handed (`map`, `filter`, the merges) needs one thing more, that the function
cannot reach the new array: `foreign_call` (`HobbesCore/Foreign.lean`) says
so of any code that is given no name for it.

- **Filled**: a loop writes every element before the array is returned.
- **Cut**: a prefix is written and the length is then set to what was written.
- **By type**: a class's instances write each member of a record or tuple, by
  induction on its type.
- **Type only**: the value is an argument that is never evaluated, there to
  carry a type.
- **Not filled**: some of the memory can be read without having been written.
  These stay zeroed unless the code changes.

## One proof for each loop

| Loop | Sites | Class | What the proof needs |
|---|---|---|---|
| `amap`, `mapiC`, `mapIdxStep` (`farray.hob`) | `map`, `mapC`, `mapIdx` | Filled | All three are proved (above). The loop stops at `length(xs)`, read again each step; the array was sized by it once. |
| `scanlStep` (`farray.hob`) | `scanl` | Filled | Proved (above). Writes before it tests, `length(xs) + 1` times. |
| `rangeInto` (`farray.hob`) | `range` | Filled | Proved (above). |
| `arepeat` (`farray.hob`) | `repeat` | Filled | Proved (above). |
| `amapRange` (`farray.hob`) | `mapRange` | Filled | Proved (above). Both ends are brought within the source before the array is sized by their difference. |
| `concatInto`, `copyRange` (`farray.hob`) | `concat`; `alflatten` (`list.hob`) | Filled | Both proved (above). The inner lengths are read twice, to size and to copy. |
| `eachRangeC` closures, `unzipStep` (`farray.hob`) | `zip`, `zipWith`, `unzip` | Filled | `unzip`, `zipWith` and `zip` are proved (above). `zip` writes the two members of each cell one at a time; the first write gives the cell its record (`acell`). |
| `selectElementsInto` (`amapping.hob`) | slices, `reverse` | Filled | Both are proved (above). |
| `bvInit` (`farrfilt.hob`) | `newBitvec` | Filled | Proved (above). The first byte is written before the loop, which writes the rest. |
| `selectStep`, `selectRStep` (`farrfilt.hob`) | `select`, `selectRange` | Filled | Both are proved (above). |
| `filterMapStep`, `ffilterMMapStep`, then `selectJust` (`farrfilt.hob`) | `filterMap`, `ffilterMMap` (also in `storage.hob`) | Filled | Both are proved (above). The second array is sized by the number of values the first pass counted. `ffilterMMap` has a class's `apply` and `element`, and a first pass that stops at the new array's length. |
| `fmapArrStep` (`farrfilt.hob`) | `fmap` on arrays (also in `storage.hob`) | Filled | `fmap` on `[a]` is proved (above). Stops at the new array's own length. |
| `toArrayStep` (`list.hob`) | `toArray` | Filled | Proved (above). The list is walked twice, to size and to copy. |
| `takeSInto` (`streams.hob`) | `takeS` | Filled | Proved (above). |
| `readFromIntoArr`, `readFromIntoSA` (`proccodec.hob`) | `readFrom` at `[a]` and `[:a|n:]` | Filled | |
| `fixedArrMap`, `initFixedRange` (`zstorage.hob`) | `fmap` on `[:a\|n:]`, `fixedRange` | Filled | Both proved (above). Source and result have the same length by type; the loop of `fixedArrMap` runs to the length of the result, the array it writes. |
| `hstoreReadArr`, `hstoreReadFixedArr` (`bin/hog/boot/read.hob`) | `hstoreRead` at arrays | Filled | A failed read drops the array. The fixed-length loop stops at `size(r)`, which has to be the length in the type. |
| `selectKeyStep` (`farrfilt.hob`) | `selectKeys`, `selectKeysFrom` | Cut | `selectKeys` is proved (above), at keys of a primitive type: the loop writes cell `w` and then cuts the array to `w`, and never reads it. `selectKeysFrom` is the same loop from a place in the keys that its caller gives, and is proved (above) for any place. |
| `foldGroupsInt`, `foldGroupsCInt`, `pushDownFromTo` (`sscan.hob`) | `foldGroups`, `foldGroupsC` | Cut | Both are proved (above), at keys of a primitive type. Reads stay below the count of groups written: the place of a key is looked for there (`lowerBoundFi`), and a new group that is not the last is made room for by moving the groups after it down a cell (`pushDownFromTo`), which reads written cells and writes the first cell that was not. A new group is written a member at a time, as `zip` writes its cells (`gs[j].0 <- g; gs[j].1 <- v`). The loops used to take a reference to the cell first and call `f` between the two writes (`gv = gs[j]; gv.0 <- g; gv.1 <- f(x, z)`); in the model `gs[j]` is a read of a cell nothing was written to, and what is known of a call of `f` (`FillsOwn`) is of a store with every cell of the array whole or not written. So the source now works the value out first and writes the members directly (`v = f(x, z); gs[j].0 <- g; gs[j].1 <- v`), which is the same code to run but for the order of the call and the write of the key, and the proofs are of that. |
| `fixedCAToStr`, `showSARange` (`show.hob`) | `showFA(cs, i, e)`, through `fixedCAStr` and `showSAElems` | Filled, or cut | Both are proved (above). The array is as long as what is shown, `e - i`, and the loop has its own place `j` in it, from 0: element `i` is written to cell `j`, and at `char` the array is cut to `j` at the first `'\0'`. (It used to be `e` long and written from `i`, which left the cells below `i` as they were made.) The allocation is in a function of its own (`fixedCAStr`, `showSAElems`) that the instances of `ShowFA` call, so that the proof is of a closed function of the set and not of each instance. |
| `mergeGroupsStep`, `mergeWithStep`, `cmergeWithStep` (`sscan.hob`) | `mergeGroups`, `mergeWith`, `cmergeWith` | Cut | `mergeWith` is proved (above), at keys that are `long`: each turn writes cell `ri` and the last one cuts the array to what was written, after copying the rest of the longer array. `cmergeWith` is proved (above) in the same way; each cell it writes is a pair of variants. `mergeGroups`, the merge `preJoinBy` ends with, is proved (above): each cell it writes is a record of a key and two arrays. The groups `preJoinBy` hands it are made by `groupBy`, which goes through `foldGroups` (proved, above). |
| `ucTakeNStep`, `ucRootTakeNStep`, `ucGrowArray` (`zstorage.hob`) | `ucTakeN`, `ucRootTakeN` | Cut | A grown array has the written prefix copied to it. |
| `ucTupAllocModel`, `ucTupRead` (`zstorage.hob`) | the models and readers of compressed tuples | By type | Each instance writes the head and recurses on the tail; an instance defined elsewhere has to as well. `convert`, `readFrom` and `flip` are of this kind and are proved (above). These stay zeroed until their terms are pinned. |
| straight-line | `floatFormatConfig` (`show.hob`), `printTableConfig` (`table.hob`) | Filled | Each member is assigned in the next statement. They stay zeroed: each is a value made once when the scripts are loaded and not a function, so no test expression is compiled with its term in it and the export has nothing to hold a model of it to. Their members are numbers, whose zeros are values, so nothing is at risk in leaving them. |
| none | `salength(newPrimZ() :: [:a|n:])` in `amapping.hob`, `zstorage.hob`, `read.hob`; `recordHeadLabel(newPrimZ() :: r)` in `table.hob` | Type only | The argument is never compiled. |

The sites that fill what they allocate from a descriptor or a file stay
zeroed, by decision of the maintainer: `readFromIntoArr` and
`readFromIntoSA` (`proccodec.hob`), the readers of stored and compressed
values (`storage.hob`, `zstorage.hob`), and `hstoreReadArr` and
`hstoreReadFixedArr` (`bin/hog/boot/read.hob`). What each cell is given
there is what a read returns, which the calculus has no step for, and no
step that reads a descriptor with a result the model does not determine is
to be added to it.

## Not filled

| Site | What is not written |
|---|---|
| `element` of a rope (`list.hob`) and of the stored sequences (`storage.hob`) | The value returned for an index that is not found. |
| `ucFTakeN` (`zstorage.hob`) | Elements past the count that was stored, when that is less than the length in the type. |
| `ucAllocModel` at `pdmodel n` (`zstorage.hob`) | It maps over a new `[:int|n:]` for its length, reading each element and using none. |
| the variant with no constructors left (`storage.hob`, `storeVariantAs`) | The whole value; the branch is not reached for a value of the type. |
| the states of `regexCaptureTrace` (`unpackCaptureVars` in `lang/pat/regex.C`) | Nothing: the loop writes `tr[i]` for each `i` from `size(cs)` down to 0, and the array has `size(cs) + 1` cells. It is of the "filled" class and stays zeroed because its term is outside the model, which has no `unsafeCast` (the loop reads each `char` as a `byte` with one). |
| the count for each row of a match (`makeColAggrDFAState` in `lang/pat/dfa.C`) | Every cell before it is read: each column's test adds one to the count of a row it matches (`makeColRowsetCalcExpr`), and the last column compares the count with the number of earlier columns that test the row, so the counts have to start at zero. This one is zeroed because it is read, and stays so. |

Already zeroed before this list was made, and left so: `storeAs`
(`storage.hob`), the readers and writers of compressed variants
(`zstorage.hob`), and `hstoreRead` at a record (`read.hob`).
