/-
What a group of a regular expression captures
(`lib/hobbes/lang/pat/regex.C`, `lib/hobbes/eval/funcdefs.C`,
`lib/hobbes/boot/patterns.hob`).

A group written `(?<x>...)` binds `x` to the part of the text the group
matched. Where that part is, is found once the text is known to match the
expression, from a table `makeCaptureTable` makes for the expression: one
array of ints that begins with a header (`CaptureTableHeader`) and holds
where the header says

* the expression as a program (`captureCodeF`): for each instruction an
  operation and two operands. An instruction is the end of the expression,
  a test of a character, a branch with a preferred side, or the record of
  the position in a slot (a group has two slots, where it begins and where
  it ends);
* and one of two things that say, for a position of the text, which tests
  of a character can be taken there and still reach the end of the
  expression at the end of the text: an automaton of the expression
  reversed, or, where that would be too large, for each test the tests that
  can come right before it and for each byte the tests that take it, as
  sets of bits.

The table is read in two passes. The first goes backward over the text
(`regexCaptureTrace` through the automaton, or the first loop of
`regexCaptureSpansOf` over the sets of bits). The second
(`walkRegexCaptures`) goes forward through the program: at each position
it goes depth first through the instructions it can reach without taking a
character, the preferred side of each branch first and no instruction
twice, takes the first test the backward pass left for the position, and
puts back the slots written on the way to tests it did not take.

This file has

* the readers, step for step, over the table as a list of ints, with every
  read outside the table, the trace, the slots or the text as `none`
  (`next`, `trace`, `search`, `walk`, `spans`, `spansOf`, and the two the
  compiler puts together of them, `spansDfa` and `spansSim`);
* what makes a table one the readers can read (`Table.Wf`), and a test of
  it (`wfB`);
* the program `captureCodeF` makes of an expression (`compile`), and what a
  group captures said without the table (`specSpans`): what a matcher that
  backtracks settles on, going depth first through the program over the
  whole text, the preferred side of each branch first, and into no
  instruction twice at one position.

`CaptureWf.lean` has that the readers read nothing outside a table that is
`Table.Wf`, and that a table that passes `wfB` is one. `CaptureWalk.lean`
has that the forward pass gives the slots of `specSpans`, given a backward
pass that is exact. The comparison with the compiler (`difftest
--capture`) runs the readers here on the tables the compiler makes for
expressions made at random, requires each table to pass `wfB` and to hold
the program `compile` makes, and requires the readers to give the
positions the compiled code gave, which are those of `specSpans` wherever
the text matches.

In the model an int is an integer of any size: the tables the compiler
makes are far smaller than an int can count, and nothing here says what a
sum that does not fit would do.
-/
import HobbesCore.Regex

namespace HobbesCore.Capture

/-! ### The table -/

/-- A read of an array of ints at an index computed as an integer. -/
def rd (t : List Int) (k : Int) : Option Int :=
  if k < 0 then none else t[k.toNat]?

/-- A write into an array at an index computed as an integer. -/
def wr {α : Type} (l : List α) (k : Int) (v : α) : Option (List α) :=
  if 0 ≤ k ∧ k.toNat < l.length then some (l.set k.toNat v) else none

/-- Where the header keeps each thing (`CaptureTableHeader`). -/
def hEntry : Int := 0
def hSlots : Int := 1
def hInstrs : Int := 2
def hProgram : Int := 3
def hTransOffsets : Int := 4
def hTrans : Int := 5
def hLiveOffsets : Int := 6
def hLive : Int := 7
def hSimulated : Int := 8
def hChars : Int := 9
def hCharIndex : Int := 10
def hPreds : Int := 11
def hByteSets : Int := 12
def headerSize : Nat := 13

/-! ### The backward pass through the automaton -/

/-- `regexCaptureNext`: the state a character leads to, looked for among
the transitions `(lo, hi, state)` from `k` up to `ke`, and -1 if none
holds the character. `none` for a read outside the table, or where the
calls run out. -/
def next (t : List Int) (c ke : Int) : Nat → Int → Option Int
  | 0, _ => none
  | f + 1, k =>
    if k = ke then some (-1)
    else
      match rd t k, rd t (k + 1) with
      | some lo, some hi =>
        if lo ≤ c ∧ c ≤ hi then rd t (k + 2) else next t c ke f (k + 3)
      | _, _ => none

/-- `regexCaptureTrace` from position `i` in state `s`: the state is
written at `i`, and the character before `i` leads to the state written
before it. A state below 0 is written all the way down. -/
def traceFrom (t : List Int) (cs : List Nat) : Nat → Int → List Int → Option (List Int)
  | 0, s, tr => wr tr 0 s
  | i + 1, s, tr =>
    match wr tr (((i + 1 : Nat) : Int)) s with
    | none => none
    | some tr =>
      if s < 0 then traceFrom t cs i s tr
      else
        match rd t hTransOffsets, rd t hTrans with
        | some to, some tb =>
          match rd t (to + s), rd t (to + s + 1), cs[i]? with
          | some o1, some o2, some c =>
            match next t (c : Int) (tb + o2) (t.length + 1) (tb + o1) with
            | some s' => traceFrom t cs i s' tr
            | none => none
          | _, _, _ => none
        | _, _ => none

/-- `regexCaptureTrace` as the compiler calls it: from the end of the text
in state 0, into an array of a state for each position and one for the
end. -/
def trace (t : List Int) (cs : List Nat) : Option (List Int) :=
  traceFrom t cs cs.length 0 (List.replicate (cs.length + 1) 0)

/-! ### The forward pass -/

/-- What the walk has left to do: an instruction to go to, or (`pc` below
0) a slot to put back as it was. -/
structure Step where
  pc : Int
  slot : Int
  was : Int

/--
The walk at one position (the inner loop of `walkRegexCaptures`): `todo`
is what is left to do, the next thing first, `vis` says which instructions
it has gone into at this position, and `sp` is the slots. It gives the
slots and the instruction to go on from at the next position, or -1 where
it took no test (the expression ended at the end of the text, or nothing
is left to do). `prog` is where the program is, `i` the position, `last`
whether it is the end of the text, and `viable` whether a test can be
taken here.

`none` for a read outside the table, a read or a write outside the slots,
an instruction outside `vis`, or where the turns run out.

`walkRegexCaptures` keeps one array of marks for all positions and marks an
instruction with the position's number; `vis` here is that array as it
reads at one position, where no mark of an earlier position counts.
-/
def search (t : List Int) (prog : Int) (i : Nat) (last : Bool) (viable : Int → Option Bool) :
    Nat → List Step → List Bool → List Int → Option (List Int × Int)
  | 0, _, _, _ => none
  | _ + 1, [], _, sp => some (sp, -1)
  | f + 1, st :: todo, vis, sp =>
    if st.pc < 0 then
      match wr sp st.slot st.was with
      | none => none
      | some sp => search t prog i last viable f todo vis sp
    else
      match vis[st.pc.toNat]? with
      | none => none
      | some true => search t prog i last viable f todo vis sp
      | some false =>
        match rd t (prog + 3 * st.pc) with
        | none => none
        | some op =>
          if op = 0 then
            if last then some (sp, -1)
            else search t prog i last viable f todo (vis.set st.pc.toNat true) sp
          else if op = 1 then
            match viable st.pc with
            | none => none
            | some false => search t prog i last viable f todo (vis.set st.pc.toNat true) sp
            | some true =>
              match rd t (prog + 3 * st.pc + 1) with
              | none => none
              | some a =>
                if a < 0 then search t prog i last viable f todo (vis.set st.pc.toNat true) sp
                else some (sp, a)
          else if op = 2 then
            match rd t (prog + 3 * st.pc + 1), rd t (prog + 3 * st.pc + 2) with
            | some a, some b =>
              search t prog i last viable f (⟨a, 0, 0⟩ :: ⟨b, 0, 0⟩ :: todo)
                (vis.set st.pc.toNat true) sp
            | _, _ => none
          else if op = 3 then
            match rd t (prog + 3 * st.pc + 1), rd t (prog + 3 * st.pc + 2) with
            | some slot, some nx =>
              match rd sp slot, wr sp slot (i : Int) with
              | some was, some sp' =>
                search t prog i last viable f (⟨nx, 0, 0⟩ :: ⟨-1, slot, was⟩ :: todo)
                  (vis.set st.pc.toNat true) sp'
              | _, _ => none
            | _, _ => none
          else search t prog i last viable f todo (vis.set st.pc.toNat true) sp

/-- How many turns the walk at one position can take in a program of so
many instructions: it goes into each once and leaves at most two things to
do for each, and stops when nothing is left. -/
def searchFuel (instrs : Nat) : Nat := 2 * instrs + 2

/--
`walkRegexCaptures` from position `i` at instruction `pc`, for `k` more
positions. `here i` is what the backward pass left for the position
(`none` inside for a position where nothing can be taken, which ends the
walk), and `viable` says of that whether a test can be taken.
-/
def walkFrom {V : Type} (t : List Int) (prog : Int) (instrs n : Nat)
    (here : Nat → Option (Option V)) (viable : V → Int → Option Bool) :
    Nat → Nat → Int → List Int → Option (List Int)
  | 0, _, _, sp => some sp
  | k + 1, i, pc, sp =>
    match here i with
    | none => none
    | some none => some sp
    | some (some v) =>
      match search t prog i (i == n) (viable v) (searchFuel instrs) [⟨pc, 0, 0⟩]
          (List.replicate instrs false) sp with
      | none => none
      | some (sp, taken) =>
        if taken < 0 then some sp else walkFrom t prog instrs n here viable k (i + 1) taken sp

/-- `walkRegexCaptures` over a text of `n` characters: the slots, all 0 to
begin with, as the walk from the program's first instruction leaves
them. -/
def walk {V : Type} (t : List Int) (n : Nat) (here : Nat → Option (Option V))
    (viable : V → Int → Option Bool) : Option (List Int) :=
  match rd t hSlots, rd t hInstrs, rd t hProgram, rd t hEntry with
  | some slots, some instrs, some prog, some entry =>
    if slots < 0 ∨ instrs < 0 then none
    else walkFrom t prog instrs.toNat n here viable (n + 1) 0 entry (List.replicate slots.toNat 0)
  | _, _, _, _ => none

/-! ### With the automaton -/

/-- The tests a state lists, `c` of them from `k`: each has to be an
instruction of the program, as `regexCaptureSpans` marks it in an array of
that size. -/
def liveOf (t : List Int) (instrs live : Int) : Nat → Int → Option (List Int)
  | 0, _ => some []
  | c + 1, k =>
    match rd t (live + k) with
    | none => none
    | some pc =>
      if 0 ≤ pc ∧ pc < instrs then (liveOf t instrs live c (k + 1)).map (pc :: ·) else none

/-- What `regexCaptureSpans` has for a position: the tests the state
recorded there lists, and nothing where the state is below 0. -/
def hereDfa (t : List Int) (tr : List Int) (i : Nat) : Option (Option (List Int)) :=
  match tr[i]? with
  | none => none
  | some st =>
    if st < 0 then some none
    else
      match rd t hLiveOffsets, rd t hLive, rd t hInstrs with
      | some lo, some lv, some instrs =>
        match rd t (lo + st), rd t (lo + st + 1) with
        | some a, some b => (liveOf t instrs lv (b - a).toNat a).map some
        | _, _ => none
      | _, _, _ => none

/-- `regexCaptureSpans`: the walk, with the trace of the backward pass. -/
def spans (t : List Int) (tr : List Int) : Option (List Int) :=
  walk t (tr.length - 1) (hereDfa t tr) (fun live pc => some (live.contains pc))

/-! ### Without it -/

/-- An int read as 32 bits. -/
def u32 (x : Int) : Nat := (x % 4294967296).toNat

/-- `w` ints of the table from `k`, each as 32 bits. -/
def readRow (t : List Int) : Nat → Int → Option (List Nat)
  | 0, _ => some []
  | w + 1, k =>
    match rd t k with
    | none => none
    | some x => (readRow t w (k + 1)).map (u32 x :: ·)

def orRow (a b : List Nat) : List Nat := List.zipWith (· ||| ·) a b
def andRow (a b : List Nat) : List Nat := List.zipWith (· &&& ·) a b

/-- The tests that can come right before one of the set `nxt`: the sets of
the table at `preds`, a row of `nw` ints for each test, of the tests in
`nxt` among the first `j`. -/
def predsOf (t : List Int) (preds : Int) (nw : Nat) (nxt : List Nat) : Nat → Option (List Nat)
  | 0 => some (List.replicate nw 0)
  | j + 1 =>
    match predsOf t preds nw nxt j with
    | none => none
    | some acc =>
      if (nxt.getD (j / 32) 0).testBit (j % 32) then
        (readRow t nw (preds + (j : Int) * (nw : Int))).map (orRow acc)
      else some acc

/-- The backward pass of `regexCaptureSpansOf`, from position `i` down:
the set for a position is the tests that take its character and can come
right before one of the set for the next position, or before the end of
the expression at the last. It stops at a position whose set is empty.
`sets` has a row for each position and one for the end. -/
def backFrom (t : List Int) (cs : List Nat) (tests : Int) (nw : Nat) (preds byteSets : Int) :
    Nat → List (List Nat) → Option (List (List Nat))
  | 0, sets => some sets
  | i + 1, sets =>
    match (if i + 1 = cs.length then readRow t nw (preds + tests * (nw : Int))
           else predsOf t preds nw (sets.getD (i + 1) []) (nw * 32)), cs[i]? with
    | some before, some c =>
      match readRow t nw (byteSets + (c : Int) * (nw : Int)) with
      | none => none
      | some takes =>
        if (andRow before takes).all (· == 0) then some (sets.set i (andRow before takes))
        else backFrom t cs tests nw preds byteSets i (sets.set i (andRow before takes))
    | _, _ => none

/-- Whether a test can be taken at a position: its bit in the position's
set. `none` where the instruction has no number as a test in the table, or
the number is past the set. (`regexCaptureSpansOf` keeps the sets end to
end in one array, so that a number past a position's set would be read
from the next position's; here that is `none` too.) -/
def viableSim (t : List Int) (charIndex : Int) (sets : List (List Nat)) (i : Nat) (pc : Int) :
    Option Bool :=
  match rd t (charIndex + pc) with
  | none => none
  | some k =>
    if k < 0 then none
    else
      match sets[i]? with
      | none => none
      | some row =>
        match row[k.toNat / 32]? with
        | none => none
        | some w => some (w.testBit (k.toNat % 32))

/-- `regexCaptureSpansOf`: the backward pass over the characters, and the
walk with the sets it leaves. -/
def spansOf (t : List Int) (cs : List Nat) : Option (List Int) :=
  match rd t hChars, rd t hCharIndex, rd t hPreds, rd t hByteSets with
  | some tests, some charIndex, some preds, some byteSets =>
    if tests < 0 then none
    else
      match backFrom t cs tests ((tests + 31) / 32).toNat preds byteSets cs.length
          (List.replicate (cs.length + 1) (List.replicate ((tests + 31) / 32).toNat 0)) with
      | none => none
      | some sets => walk t cs.length (fun i => some (some i)) (viableSim t charIndex sets)
  | _, _, _, _ => none

/-- `regexCaptureChars`: the characters from `i` up to `e` copied into
`out`. -/
def charsFrom (cs : List Nat) (e : Nat) : Nat → Nat → List Nat → Option (List Nat)
  | 0, _, _ => none
  | f + 1, i, out =>
    if i = e then some out
    else
      match cs[i]? with
      | none => none
      | some c => if i < out.length then charsFrom cs e f (i + 1) (out.set i c) else none

/-! ### As the compiler puts them together (`unpackCaptureVars`) -/

/-- For a table with the automaton. -/
def spansDfa (t : List Int) (cs : List Nat) : Option (List Int) :=
  (trace t cs).bind (spans t)

/-- For a table without it. -/
def spansSim (t : List Int) (cs : List Nat) : Option (List Int) :=
  (charsFrom cs cs.length (cs.length + 1) 0 (List.replicate cs.length 0)).bind (spansOf t)

/-- Whichever the table is for. -/
def captureSpans (t : List Int) (cs : List Nat) : Option (List Int) :=
  match rd t hSimulated with
  | none => none
  | some sim => if sim = 0 then spansDfa t cs else spansSim t cs

/-! ### A table the readers can read -/

/-- The program of a table is in it, begins at one of its instructions,
and every instruction goes on to instructions of the program and records
in one of its slots. -/
structure ProgWf (t : List Int) (slots instrs : Nat) (prog : Int) : Prop where
  header : headerSize ≤ t.length
  slots_eq : rd t hSlots = some (slots : Int)
  instrs_eq : rd t hInstrs = some (instrs : Int)
  prog_eq : rd t hProgram = some prog
  prog_nonneg : 0 ≤ prog
  prog_end : prog + 3 * (instrs : Int) ≤ (t.length : Int)
  entry : ∃ e, rd t hEntry = some e ∧ 0 ≤ e ∧ e < (instrs : Int)
  instr : ∀ pc : Nat, pc < instrs → ∀ op a b,
    rd t (prog + 3 * (pc : Int)) = some op →
    rd t (prog + 3 * (pc : Int) + 1) = some a →
    rd t (prog + 3 * (pc : Int) + 2) = some b →
    (op = 1 → 0 ≤ a ∧ a < (instrs : Int)) ∧
    (op = 2 → 0 ≤ a ∧ a < (instrs : Int) ∧ 0 ≤ b ∧ b < (instrs : Int)) ∧
    (op = 3 → 0 ≤ a ∧ a < (slots : Int) ∧ 0 ≤ b ∧ b < (instrs : Int))

/-- The automaton of a table is in it: `states` states (at least the one
the trace begins in), each with its transitions and the tests it lists
where the offsets say, every transition to one of the states, and every
test listed an instruction of the program. -/
structure DfaWf (t : List Int) (instrs states : Nat) (to tb lo lv : Int) : Prop where
  to_eq : rd t hTransOffsets = some to
  tb_eq : rd t hTrans = some tb
  lo_eq : rd t hLiveOffsets = some lo
  lv_eq : rd t hLive = some lv
  nonneg : 0 ≤ to ∧ 0 ≤ tb ∧ 0 ≤ lo ∧ 0 ≤ lv
  states_pos : 0 < states
  to_end : to + (states : Int) + 1 ≤ (t.length : Int)
  lo_end : lo + (states : Int) + 1 ≤ (t.length : Int)
  trans : ∀ s : Nat, s < states → ∀ o1 o2,
    rd t (to + (s : Int)) = some o1 → rd t (to + (s : Int) + 1) = some o2 →
    ∃ m : Nat, 0 ≤ o1 ∧ o2 = o1 + 3 * (m : Int) ∧ tb + o2 ≤ (t.length : Int) ∧
      ∀ j : Nat, j < m → ∀ x, rd t (tb + o1 + 3 * (j : Int) + 2) = some x →
        0 ≤ x ∧ x < (states : Int)
  live : ∀ s : Nat, s < states → ∀ a b,
    rd t (lo + (s : Int)) = some a → rd t (lo + (s : Int) + 1) = some b →
    0 ≤ a ∧ a ≤ b ∧ lv + b ≤ (t.length : Int) ∧
      ∀ k : Nat, k < (b - a).toNat → ∀ x, rd t (lv + a + (k : Int)) = some x →
        0 ≤ x ∧ x < (instrs : Int)

/-- The sets of a table without an automaton are in it: a number below
`tests` for every instruction that is a test, a row of `nw` ints for each
test and one more, and a row for each byte that has no bit past the
tests. -/
structure SimWf (t : List Int) (instrs tests nw : Nat) (prog ci pr bs : Int) : Prop where
  tests_eq : rd t hChars = some (tests : Int)
  ci_eq : rd t hCharIndex = some ci
  pr_eq : rd t hPreds = some pr
  bs_eq : rd t hByteSets = some bs
  nw_eq : nw = (tests + 31) / 32
  nonneg : 0 ≤ ci ∧ 0 ≤ pr ∧ 0 ≤ bs
  ci_end : ci + (instrs : Int) ≤ (t.length : Int)
  pr_end : pr + ((tests : Int) + 1) * (nw : Int) ≤ (t.length : Int)
  bs_end : bs + 256 * (nw : Int) ≤ (t.length : Int)
  index : ∀ pc : Nat, pc < instrs → rd t (prog + 3 * (pc : Int)) = some 1 →
    ∀ k, rd t (ci + (pc : Int)) = some k → 0 ≤ k ∧ k < (tests : Int)
  bytes : ∀ c w : Nat, c < 256 → w < nw → ∀ x,
    rd t (bs + (c : Int) * (nw : Int) + (w : Int)) = some x →
    ∀ b : Nat, b < 32 → (u32 x).testBit b = true → w * 32 + b < tests

/-- **A table the readers can read**: its program is in it, and so is the
automaton, or the sets it has in the automaton's place. -/
def Table.Wf (t : List Int) : Prop :=
  ∃ (slots instrs : Nat) (prog : Int), ProgWf t slots instrs prog ∧
    ((rd t hSimulated = some 0 ∧
        ∃ (states : Nat) (to tb lo lv : Int), DfaWf t instrs states to tb lo lv) ∨
     ((∃ x, rd t hSimulated = some x ∧ x ≠ 0) ∧
        ∃ (tests nw : Nat) (ci pr bs : Int), SimWf t instrs tests nw prog ci pr bs))

/-! ### The test of it -/

/-- An entry of the table, 0 outside it (the test says first that nothing
it looks at is outside). -/
def g (t : List Int) (k : Int) : Int := (rd t k).getD 0

def allBelow (n : Nat) (p : Nat → Bool) : Bool := (List.range n).all p

def progWfB (t : List Int) : Bool :=
  let slots := g t hSlots
  let instrs := g t hInstrs
  let prog := g t hProgram
  decide (headerSize ≤ t.length) && decide (0 ≤ slots) && decide (0 ≤ instrs) &&
  decide (0 ≤ prog) && decide (prog + 3 * instrs ≤ (t.length : Int)) &&
  decide (0 ≤ g t hEntry) && decide (g t hEntry < instrs) &&
  allBelow instrs.toNat fun pc =>
    let op := g t (prog + 3 * (pc : Int))
    let a := g t (prog + 3 * (pc : Int) + 1)
    let b := g t (prog + 3 * (pc : Int) + 2)
    (op != 1 || (decide (0 ≤ a) && decide (a < instrs))) &&
    (op != 2 || (decide (0 ≤ a) && decide (a < instrs) && decide (0 ≤ b) && decide (b < instrs))) &&
    (op != 3 || (decide (0 ≤ a) && decide (a < slots) && decide (0 ≤ b) && decide (b < instrs)))

/-- The states of the automaton are as many as the offsets of their
transitions, less the one more that says where the last state's end:
`makeCaptureTable` puts the transitions right after those offsets. -/
def statesOf (t : List Int) : Int := g t hTrans - g t hTransOffsets - 1

def dfaWfB (t : List Int) : Bool :=
  let instrs := g t hInstrs
  let to := g t hTransOffsets
  let tb := g t hTrans
  let lo := g t hLiveOffsets
  let lv := g t hLive
  let states := statesOf t
  decide (0 ≤ to) && decide (0 ≤ tb) && decide (0 ≤ lo) && decide (0 ≤ lv) &&
  decide (0 < states) && decide (to + states + 1 ≤ (t.length : Int)) &&
  decide (lo + states + 1 ≤ (t.length : Int)) &&
  (allBelow states.toNat fun s =>
    let o1 := g t (to + (s : Int))
    let o2 := g t (to + (s : Int) + 1)
    decide (0 ≤ o1) && decide (o1 ≤ o2) && decide ((o2 - o1) % 3 = 0) &&
    decide (tb + o2 ≤ (t.length : Int)) &&
    allBelow ((o2 - o1) / 3).toNat fun j =>
      let x := g t (tb + o1 + 3 * (j : Int) + 2)
      decide (0 ≤ x) && decide (x < states)) &&
  (allBelow states.toNat fun s =>
    let a := g t (lo + (s : Int))
    let b := g t (lo + (s : Int) + 1)
    decide (0 ≤ a) && decide (a ≤ b) && decide (lv + b ≤ (t.length : Int)) &&
    allBelow (b - a).toNat fun k =>
      let x := g t (lv + a + (k : Int))
      decide (0 ≤ x) && decide (x < instrs))

def simWfB (t : List Int) : Bool :=
  let instrs := g t hInstrs
  let prog := g t hProgram
  let tests := g t hChars
  let nw := (tests + 31) / 32
  let ci := g t hCharIndex
  let pr := g t hPreds
  let bs := g t hByteSets
  decide (0 ≤ tests) && decide (0 ≤ ci) && decide (0 ≤ pr) && decide (0 ≤ bs) &&
  decide (ci + instrs ≤ (t.length : Int)) &&
  decide (pr + (tests + 1) * nw ≤ (t.length : Int)) &&
  decide (bs + 256 * nw ≤ (t.length : Int)) &&
  (allBelow instrs.toNat fun pc =>
    g t (prog + 3 * (pc : Int)) != 1 ||
      (decide (0 ≤ g t (ci + (pc : Int))) && decide (g t (ci + (pc : Int)) < tests))) &&
  (allBelow 256 fun c => allBelow nw.toNat fun w => allBelow 32 fun b =>
    !(u32 (g t (bs + (c : Int) * nw + (w : Int)))).testBit b ||
      decide (((w * 32 + b : Nat) : Int) < tests))

/-- **Whether a table is one the readers can read.** -/
def wfB (t : List Int) : Bool :=
  progWfB t && (if g t hSimulated = 0 then dfaWfB t else simWfB t)

/-! ### The program of an expression -/

/-- A regular expression with groups: as `Regex.Re`, and `group s r` for
`(?<x>r)` where `x` is the group whose slots are `s` and `s + 1`. -/
inductive CRe where
  | eps
  | range (lo hi : Nat)
  | star (r : CRe)
  | alt (a b : CRe)
  | seq (a b : CRe)
  | group (slot : Nat) (r : CRe)
  deriving Repr, DecidableEq

/-- The expression without its groups. -/
def CRe.erase : CRe → Regex.Re
  | .eps => .eps
  | .range lo hi => .range lo hi
  | .star r => .star r.erase
  | .alt a b => .alt a.erase b.erase
  | .seq a b => .seq a.erase b.erase
  | .group _ r => r.erase

/-- An instruction (`CaptureInstr`): the end of the expression (0), a test
of a character from `lo` to `hi` that goes on to `a` (1), a branch that
prefers `a` to `b` (2), or the record of the position in slot `a`, going on
to `b` (3). -/
structure Instr where
  op : Nat
  a : Int
  b : Int
  lo : Nat
  hi : Nat
  deriving Repr, DecidableEq

/-- `captureCodeF`: the instructions of an expression added to `code`,
given the instruction to go on to once it has matched; and the instruction
it starts at. -/
def comp : CRe → Nat → List Instr → Nat × List Instr
  | .eps, k, code => (k, code)
  | .range lo hi, k, code => (code.length, code ++ [⟨1, (k : Int), -1, lo, hi⟩])
  | .star r, k, code =>
    let out := comp r code.length (code ++ [⟨2, -1, (k : Int), 0, 0⟩])
    (code.length, out.2.set code.length ⟨2, (out.1 : Int), (k : Int), 0, 0⟩)
  | .alt a b, k, code =>
    let l := comp a k code
    let r := comp b k l.2
    (r.2.length, r.2 ++ [⟨2, (l.1 : Int), (r.1 : Int), 0, 0⟩])
  | .seq a b, k, code =>
    let r := comp b k code
    comp a r.1 r.2
  | .group s r, k, code =>
    let out := comp r code.length (code ++ [⟨3, ((s + 1 : Nat) : Int), (k : Int), 0, 0⟩])
    (out.2.length, out.2 ++ [⟨3, (s : Int), (out.1 : Int), 0, 0⟩])

/-- The program of an expression, the end of the expression its
instruction 0, and the instruction it starts at. -/
def compile (r : CRe) : Nat × List Instr := comp r 0 [⟨0, -1, -1, 0, 0⟩]

/-- Whether a table holds a program: where it starts, how many
instructions, and each one's operation and operands. -/
def holdsProgram (t : List Int) (p : Nat × List Instr) : Bool :=
  rd t hEntry == some (p.1 : Int) && rd t hInstrs == some (p.2.length : Int) &&
  (List.range p.2.length).all fun pc =>
    match p.2[pc]? with
    | none => false
    | some ins =>
      rd t (g t hProgram + 3 * (pc : Int)) == some (ins.op : Int) &&
      rd t (g t hProgram + 3 * (pc : Int) + 1) == some ins.a &&
      rd t (g t hProgram + 3 * (pc : Int) + 2) == some ins.b

/-! ### What a group captures -/

/--
A matcher that backtracks, over a program and a whole text: from
instruction `pc` at position `i` with the slots `sp`, depth first, the
preferred side of a branch first, and into no instruction twice at one
position (`vis` is the instructions it has gone into at this position, so
that a loop that matches nothing is not gone around again). A test that
takes the character goes on at the next position, and where the match
cannot be finished from there the matcher comes back and tries what is
left at this one.

It gives where it has been at this position, and the slots as they are
when it reaches the end of the expression at the end of the text, if it
does. The outer `none` is for calls that ran out, which is no answer.
-/
def bt (p : List Instr) (cs : List Nat) :
    Nat → Nat → Nat → List Int → List Nat → Option (List Nat × Option (List Int))
  | 0, _, _, _, _ => none
  | f + 1, pc, i, sp, vis =>
    if pc ∈ vis then some (vis, none)
    else
      match p[pc]? with
      | none => some (pc :: vis, none)
      | some ins =>
        if ins.op = 0 then some (pc :: vis, if i = cs.length then some sp else none)
        else if ins.op = 1 then
          match cs[i]? with
          | none => some (pc :: vis, none)
          | some c =>
            if ins.lo ≤ c ∧ c ≤ ins.hi then
              match bt p cs f ins.a.toNat (i + 1) sp [] with
              | none => none
              | some (_, r) => some (pc :: vis, r)
            else some (pc :: vis, none)
        else if ins.op = 2 then
          match bt p cs f ins.a.toNat i sp (pc :: vis) with
          | none => none
          | some (vis, some r) => some (vis, some r)
          | some (vis, none) => bt p cs f ins.b.toNat i sp vis
        else if ins.op = 3 then
          bt p cs f ins.b.toNat i (sp.set ins.a.toNat (i : Int)) (pc :: vis)
        else some (pc :: vis, none)

/-- Calls enough for the matcher: it goes no deeper at a position than
the program has instructions, and then on to the next position. -/
def btFuel (p : List Instr) (cs : List Nat) : Nat := (p.length + 1) * (cs.length + 1) + 1

/--
**What the groups of an expression capture in a text**: the slots, all 0
to begin with, that the matcher which backtracks through the expression's
program settles on, and `none` where the text does not match. A group
whose slots are `s` and `s + 1` captures the text from the position in the
first up to the position in the second; both are 0 for a group the match
did not go through.
-/
def specSpans (r : CRe) (slots : Nat) (cs : List Nat) : Option (List Int) :=
  match bt (compile r).2 cs (btFuel (compile r).2 cs) (compile r).1 0 (List.replicate slots 0) [] with
  | some (_, res) => res
  | none => none

/-- Whether the matcher gave an answer for an expression and a text (it
does not run out of calls). -/
def specAnswers (r : CRe) (slots : Nat) (cs : List Nat) : Bool :=
  (bt (compile r).2 cs (btFuel (compile r).2 cs) (compile r).1 0 (List.replicate slots 0) []).isSome

end HobbesCore.Capture
