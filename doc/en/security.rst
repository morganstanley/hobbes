.. _hobbes_security:

Security Model
**************

This page describes the trust boundaries Hobbes assumes, what that means for
applications embedding it, and which classes of behavior are considered
security defects (please report those — see ``SECURITY.md`` in the repository
root) versus intentional design.

Hobbes is an embedded compiler and JIT for high-performance integration with
C/C++ applications. It runs *inside* a host process, with the privileges of
that process. It is not a sandbox, and the security boundary is always owned
by the embedding application.

Trust boundaries
================

Hobbes source code is trusted code
----------------------------------

Hobbes scripts and expressions are equivalent to C++ compiled into your
process. Generated code has direct access to memory, and there is no
sandbox and there are no resource limits. The one runtime check on memory is
on an index into an array: ``xs[i]`` and ``xs[i] <- v`` compare ``i`` with
the length of ``xs``, and ``saelem(xs, i)`` and ``saelem(xs, i) <- v`` with
the length a fixed-length array's type gives, and raise an error for an
index the array does not have, unless the compiler was told to leave that
out (``cc::checkArrayBounds(false)``). That setting is for the expressions,
and the definitions of one type, that the host compiles: the functions that
come with Hobbes, and the functions the compiler writes for each type a
definition of several types is used at, compare their indexes with either
setting. Under ``Safe`` an index is compared
whatever the compiler was told, where it is read and where it is assigned
to, and so index comparisons under ``Safe`` do not depend on the compiler's
setting. A definition of one type that the host compiled with the comparison
off is the host's own code, as a C++ function it binds is.
``element(x, i)`` compares ``i`` with
the length of a ``<std.string>`` or a ``<std.string_view>``, with where a C
string ends, and with the length a pointer was paired with. The length of a
``std::string_view`` is the one C++ gave it. The length in a
``(<char> * long)`` pair is whatever the pair says, and a program can write
such a pair itself, so the pair is not an array under ``Safe``
(``cc::trustPointerLengthPairs``).
``newArray`` and ``newPrim`` hand back memory as a region last held it;
the functions that come with Hobbes allocate with ``newArrayZ`` and
``newPrimZ``, which fill it with zeros.
A pointer by itself is read without a check, and nothing checks
anything done through ``unsafeCast`` or a bound C++ function. Evaluating an expression means running native code with the
full privileges of the host process.

**Implication:** never compile and evaluate Hobbes source text from an
untrusted party. Treat Hobbes source the way you treat C++ source: something
you review and deploy, not something you accept as input.

Type-checking is not a safe way to inspect untrusted source
-----------------------------------------------------------

Deciding what type an expression has is part of compiling it, and some
type-class constraints are resolved by consulting the outside world. Resolving
them happens during inference — for a ``:t`` in the REPL, a ``typeof``, a net
REPL ``prepare``, or an application that only validates a user's expression
without ever running it — before there is any decision to evaluate anything.
The constraints that currently do this are:

* ``Connect "host:port" c`` opens a network (or Unix-domain) connection to
  learn the peer's type environment, and ``Invoke`` sends an expression over
  such a connection to be evaluated there. Both are refused unless the
  embedding application allows them with ``cc::enableRemoteConnections`` and
  ``cc::enableRemoteInvocation``, either for an exact set of ``host:port``
  strings or for any target. The two are independent: being willing to
  connect to a peer does not imply trusting it to run code.
* ``LoadFile "path" f`` opens a structured data file to learn its type. For an
  *output* file — which creates and truncates ``path`` — this is refused
  unless the embedding application allows it with ``cc::enableFileWrites``,
  again either for an exact set of paths or for any path. Opening an input
  file to read its type is not gated.
* ``Ls "pattern" x`` expands a filesystem glob into the type, so the names
  it matches can be read back out of a type-check. This is refused unless
  the embedding application allows it with ``cc::enableFilesystemGlobs``,
  for an exact set of patterns or for any pattern.
* ``Process "cmd" p`` starts a program, and is refused unless the embedding
  application allows that exact command with ``cc::enableProcessSpawning``.

**Implication:** type-checking untrusted Hobbes source carries the same trust
assumption as evaluating it. Only the step before it — reading source text,
below — is held to the "safe on arbitrary bytes" standard. Constraint
resolution that performs I/O is a design property of these classes, not a
defect; the opt-in gates above narrow the ones that reach outside the process
to write, connect, or execute, but nothing turns type-checking into a safe way
to inspect source you do not trust. Narrowing the rest (reading an input
file) further is welcome as a hardening change through the normal issue
tracker.

Reading source text must be safe
--------------------------------

The parser sits on the near side of the boundary: *reading* source text
(lexing and parsing, before anything is type-checked, compiled or evaluated)
must be safe on arbitrary bytes. A crash or memory error in the lexer/parser
on malformed input is a defect.

Safe on arbitrary bytes includes not being asked for unbounded work, and
because nearly everything that handles an expression walks it recursively,
nesting depth is stack depth. Where input can ask for more than that, the
read (or compile) fails with an error at a fixed limit rather than running on:

.. list-table::
   :header-rows: 1
   :widths: 40 60

   * - Limit
     - Default
   * - Expression and type nesting, checked on every expression, definition,
       instance member and quoted expression the parser returns and on the
       types in them, and on a type as it is made where one can be made
       deeper than the text that describes it is nested: at each ``@?``, and
       where a type alias is expanded (as it is read, for an alias the
       compiler knows already, and when a module is compiled, for one it
       defines). The two are counted together: the type an expression is
       ascribed (``e :: T``) and the expression a type quotes add their
       levels to those around them, and so does what a named type (``data``)
       without parameters stands for, so that a chain of such definitions
       adds up. Other type syntax is checked when the parse is over; until
       then it is bounded only by the parser's own stack (10,000 symbols),
       so a type can be a few thousand levels past the limit while it is
       being read. Not bounded: an application of a named type that has
       parameters, which is measured as written (its body or its argument,
       whichever is deeper) but multiplies when it is unrolled; a type that
       is computed while types are checked (a type-level function, a
       constraint that rewrites a type); and a type that a C++ caller
       defines directly. Some of what walks those has a limit of its own
       (lowering to LLVM types does), and not all of it has been audited
     - 1,000 levels (``maxExprNestingDepth``)
   * - Terms in a regex literal
     - 1,000 as written, and 100,000 as expanded: a quantified group is
       counted once for each time ``+`` repeats it, and a capture group's
       name as one term more for each 8 characters. The regex patterns of
       one ``match`` together are bounded by its cell budget (below), at
       1,000,000 expanded terms
   * - Regex DFA construction
     - 10,000 states (``cc::regexMaxDFAStates``) and 4,000,000
       determinization steps for the function that matches the regexes of
       one column, and as many again, between them, for the DFAs that the
       capture groups of those regexes are found with (below); the
       expression form of a DFA and its transitions have their own budgets
       (``cc::regexMaxExprDFASize``, ``cc::regexMaxExprDFATransitions``:
       1,000 states and 10,000 transitions), past which a DFA is interpreted
   * - Pattern-match tables
     - 2,000,000 cells charged to one ``match`` (``maxMatchTableCells``; what
       is charged is listed below); 1,000 levels of decision depth; patterns
       nested 256 deep (``maxPatternNestingDepth``); an array, record or
       string pattern that would load more values at once than an expression
       may nest levels (1,000 elements or fields, about 8,000 characters); a
       decision made a function of its own that nests more than 1,000 levels
       (below)
   * - The parsers generated for ``parse {}`` grammars, counted over all of
       the grammars in one read together
     - 4,000,000 nodes of generated expression, estimated from the parse
       table before any is made: the estimate counts the stack values each
       entry of the table passes and the reduce expression each one holds,
       and what is generated has measured up to 1.3 times it and can be at
       most about twice it (``cc::parserMaxExprSize``); 500,000 items in their LR(0) states
       (``cc::parserMaxItems``); 5,000,000 steps to find their lookahead
       (``cc::parserMaxLookahead``). One grammar's states may also have stack
       depths that sum to no more than 100,000
       (``cc::parserMaxStackDepthSum``)
   * - The description of a conflict in a ``parse {}`` grammar
     - 20 items, each with 32 symbols of its rule and 32 terminals of its
       lookahead set (and the terminal in conflict, if it is not among
       them), and 64 characters of a name; the error says how much was left
       out. Its first line names the terminal in conflict once in full
   * - What a type alias stands for: its definition, and each application
       of it to arguments, as it is expanded (an alias that repeats its
       parameter doubles a type each time it is applied to its own
       expansion, and so does a chain of aliases that are each a pair of
       the one before)
     - 100,000 nodes of the type as it is written out
       (``maxTypeAliasExpansionSize`` in ``hobbes/lang/type.H``);
       ``cc::defineTypeAlias`` and ``cc::replaceTypeAliases`` throw
       ``std::runtime_error`` past it. A type written without aliases is
       not measured
   * - Type-class instance resolution
     - refused once 256 nested steps each ask about a larger type than the
       step before, or one step asks about a type 32× the size of the
       original request

A ``match`` is charged, while it is being compiled:

* a cell for each column of each row of every table its decision tree is made
  through: the table as written, the tables each decision builds for the
  decisions after it (where an array or record pattern widens every row by a
  column for each element or field, and a string column is packed to the
  longest string in it, 8 characters to a column), and the table each decision
  keeps;
* a quarter of a cell for a row with no columns left, which is what a
  wildcard row with a ``where`` guard is, and a whole cell for such a row
  while a decision on a literal is putting it into the table of each literal
  (all of those tables exist at once). A run of *A* guarded rows beside *L*
  literals costs about *L·A·(A+4)/4* cells: 150 guarded rows beside 100
  literals are about 600,000, and it is past *L·A²* ≈ 8,000,000 (1,000
  guarded rows beside 8 literals, 300 beside 88) that they are refused. *L*
  literal rows followed by *A* plain wildcard rows in a table of one column
  cost about *1.25·L·A*, and are refused past *L·A* ≈ 1,600,000;
* 8 cells for each array element, record field, or 8 characters of a packed
  string that a decision loads (``matchLoadCells``);
* 8 cells for each wildcard that pads a partial record pattern
  (``matchPaddingCells``): *N* rows that each name a different field of one
  record are *N·(N-1)* wildcards, and are refused before *N* reaches 500
  (well before, where the fields are tested against values: each row is then
  a column of the table as well, and about 110 such rows is the most that
  compiles, as it was before padding was charged);
* a cell for each 64 characters of a record field's or variant constructor's
  name, each time a decision or a padding wildcard copies it;
* a cell (``matchPassedVarCells``) for each variable passed to a decision
  that has been made a function of its own, each time it is written as a
  parameter or as an argument. A decision becomes a function when several
  paths lead to it or when it follows a hundred others written in line, and
  it is passed every variable that it and the decisions after it use that is
  not a global: the names in the results and guards of the rows it can still
  reach, and the values the match has loaded. That is (such decisions and the
  jumps to them) × (variables in use), so *N* rows over two columns that all
  fall through to a last row naming *N* different variables cost about
  *2.85·N²* cells: 625 such rows are 1.1 million and compile, and about 830
  are the most that do. Where wildcards scattered through a wide table make
  thousands of such decisions, a few names are enough: one table of 60 rows
  and 12 columns, each cell a wildcard or a literal at random, made about
  4,700 of them and cost 1.25 million cells for its tables and about 28,000
  more for each variable that its last row's result named, so that it
  compiled with 21 and was refused with 22 (another table of that shape will
  have other numbers).

* 2 cells (``matchRegexTermCells``) for each term that a regex pattern
  written in the table expands to, charged when the patterns are first
  walked and before anything is made of the regex. A regex as a person
  writes it is about two terms a character, so 1,000 rows of 65-character
  regexes are about 262,000 cells; a row like
  ``'(((((((((((((042)+)+)+)+)+)+)+)+)+)+)+)+)+'`` is 90,108 terms, and the
  twelfth such row in one ``match`` is refused for its cells (eleven fit
  the cell budget and are refused afterwards, for the size of their
  automaton). A string in a column of
  regexes is matched as a regex and is not charged as one;
* for each decision on a regex column: 8 cells (``matchRegexCaseCells``) for
  each result of the column's matching function that selects a row there,
  and a quarter of a cell for each row it selects. The function is one for
  all the regexes of the column, and its results are the combinations of
  them that can match one string, so regexes that exclude each other cost a
  case for each row, while *n* that can all match together have up to
  *2ⁿ* results, half of which select any one of them: a row with one of
  eleven regexes of the form ``'.*a.*'`` is 1,024 cases (about 9,500 cells
  with a variable passed to what follows), and about 210 such rows are the
  most that compile;
* 8 cells for each value a regex captures, each time a decision loads it for
  the rows a result selects, and its name as any other name, and 8 more for
  each regex that captures anything (what its groups are found in is loaded
  too). More than 1,000 at once are refused, as a pattern of that many
  elements is;
* where several results of a regex column lead to one table of 500 or more
  rows over primitive values, that table's rows again, twice, for each
  result past the first (the switch such a table is lowered to is written
  for each).

The passes that turn the finished decision tree into an expression are not
charged apart from that, because they write each decision once, and each
row's result with it: what they write is linear in the decisions (which the
tables charged above bound) and in the text of the rows. Three things are
written more than once, and bounded all the same:

* a row's result that is a constant or a single variable, at each place that
  leads to it;
* a ``where`` guard of 64 terms or fewer, in each decision that tests it. A
  larger guard that more than one decision tests is written once, as a
  function they call;
* the switch that a table of 500 or more rows over primitive values is
  lowered to, with those results of its rows that are 64 terms or fewer, for
  each decision that leads to the table (each was charged for a table of
  those rows). The function that finds the row is made once, and a larger
  result that is reached more than once is written once, as a function.

A function made for a shared decision, guard or result is not passed a
variable that has the name of a global, and one that uses such a variable
fails to type-check ("Cannot unify types"; it is never compiled to use the
global instead). That has always been so for a row's result that several
ordinary decisions lead to. It is new, and so can turn away a program that
compiled before, in two cases, both over 64 terms:

* a guard of more than 64 terms that more than one decision tests and that
  uses a variable of an enclosing scope named like a global: a lambda
  parameter, a ``let``, or a variable bound by a pattern of an enclosing
  ``match`` (the variables of the match's own patterns are not affected);
* a result of more than 64 terms in a table of 500 or more rows over
  primitive values, reached more than once, that uses such a variable.

Guards and results of 64 terms or fewer are written where they were before
and are not affected.

Each value a decision loads is a ``let`` around the decisions after it, so
patterns that each load fewer than 1,000 values can still nest far past the
expression limit together: 60 array patterns of 999 wildcards inside one
array pattern load 59,940 values from 120KB of text, for a quarter of the
cell budget. The finished match is measured and refused for that
before the parser copies it, as any expression is. A decision that is made a
function is walked for its free variables before the match is finished,
though, so it is measured first, and the match is refused there ("one of its
states nests *N* levels deep, past the limit of 1000"). This refuses nothing
that the finished match would not have been refused for; only the message
differs.

Reading a ``match`` writes no code. The function that finds the row in a
table of 500 or more rows over primitive values is generated when a call to
it is compiled, into the module being compiled, and not while the text is
read: text that is read and then refused (the match has been lowered by the
time a syntax error is found after it) or read and never compiled leaves
nothing in the JIT's module for the next compilation to pay for. (A match
that is compiled, in a definition that then fails to compile for another
reason, can leave its finished function in the module, unused.) A table that
turns out not to be a primitive one is still refused where it is read
("Internal error, not a primitive match table"), and leaves no half-written
function behind. What such a match does leave in the compiler, whether or not
it is compiled, is the description that the function is generated from, about
16 bytes for each case of each switch (the cases are rows of tables the match
was charged for), under a name of its own. The cost of compiling a large
primitive table that *is* compiled is not bounded by any of this.

Not charged, and so not bounded by this budget: what the matching function
of a regex column costs to make, which the regex limits in the table above
bound (the cell budget only keeps the regexes that go into one function to
a million terms between them), and the two values each decision on a
regex column loads (the decision was charged for its table). A
table compiled columnwise (``cc::buildColumnwiseMatches``, off by default and
set only from C++) is compiled as one match per column and one to combine
them, each with a budget of its own.

Capture groups are not part of the function that matches a column's
regexes, so a regex costs the same there with them as without, and is
interpreted past the expression budgets either way. Where the groups of a
regex are is found once a string is known to match it, from a table made for
that regex when the match is compiled: the regex as a program, and a DFA of
the regex reversed. The DFAs made for the regexes of one column may have
``cc::regexMaxDFAStates`` states between them and take 4,000,000
determinization steps between them. A regex past either is not refused (a
field of a fixed width before a delimiter is enough to be past them): its
table holds, in place of the DFA, the sets of character tests that can
follow one another, which the regexes of a column may have 4,000,000
entries of between them and take 4,000,000 steps to make, and past those
a regex is refused ("finding its capture groups needs ..."). Finding the
groups reads the string twice and walks the regex once for each character
of it, so it is linear in the string and, for each character, in the regex
as expanded; without the DFA it also keeps a bit for each character test of
the regex at each position of the string, while it runs.

The ``cc`` setters raise the regex and parser budgets where a legitimate
program needs more. The parser budgets start again with each read
(``cc::readExpr``, ``cc::readModule`` and the rest), so they bound what one
piece of source text can ask for, however many grammars it holds, and not how
many grammars a compiler may read over its lifetime. These limits are on the
reading and compiling side only; they do not make evaluating an expression
cheap, or type-checking it safe (above).

Within those limits, reading is meant to take time in proportion to the text.
The bindings of a ``let`` or ``do`` and the selections of a comprehension
(the nesting limit admits up to a thousand bindings in a row, or 250
selections, which nest four levels each) are compiled as a
whole, so that the expression under them is read once and not once for each
binding. The exception is a binding whose pattern is large enough to be
compiled into functions of its own (about a hundred match states), which is
compiled around what follows it as before; a pattern like that takes a
hundred levels of nesting or more, so the nesting limit admits about ten of
them in a row. Reading that takes time in the product of two parts of its
input is a defect in the same way that a crash is.

A source file (``cc::readModuleFile``, a script given to ``hi``) is read into
memory whole and scanned from there, as a string is, so that a long token (a
comment line, a string) is scanned once and not once for each block read from
the file. The text is held in memory at least twice while it is parsed. A
file with a NUL byte in it is refused, with an error at the byte's line and
column: the scanner starts the token it is in over at each one. That is for
files only: a string given to ``cc::readModule`` or ``cc::readExpr`` is cut
at its first NUL, as before. A file of 2GB or more is refused, and a path
that cannot be read (a directory) is an error and no longer ends the process.

The nesting of a type is limited as well when it is unified with another or
substituted into, wherever the type came from (an annotation, a decoded
description, what a chain of bindings infers). The limit is 2,000 levels and is
set for the process from C++ (``setMaxInferenceRecursionDepth`` in
``hobbes/hobbes.H``). A type past it is a ``std::runtime_error``. The limit is
not checked against the stack there is: set too high for a thread's stack, it
lets a deep type end the process, which cannot be caught. ``0`` refuses every
type. The nesting limit of ``hobbes::decode``, below, is separate and stays as
it is.

Two more limits apply to data rather than source text. They are process-wide
and set from C++ (``hobbes/hobbes.H``):

.. list-table::
   :header-rows: 1
   :widths: 40 60

   * - Limit
     - Default
   * - One array header decoded by ``BlockCodec`` (a value read from a
       spawned process, a remote function's reply, or a net REPL argument):
       its length times the in-memory size of its element type
     - 2 GiB (``setMaxBlockCodecArrayBytes``); ``0`` admits only empty
       arrays, ``SIZE_MAX`` in effect disables it
   * - Output length claimed by the input to ``decompress``
     - 256 MiB (``setMaxDecompressBytes``); input that claims more gets an
       empty array back

The ``BlockCodec`` limit bounds the single allocation made for one array
header, and nothing wider. It is not a budget for a message or a connection:
each nested array header is checked on its own, so a message can name up to
the limit once for every header it carries; an array of anything but
primitives is allocated when its header is read, before its elements have
arrived (and from a file descriptor every array is); and an element can occupy
far more memory than it takes on the wire. A ``BlockCodec`` decode also
refuses a variant or enumeration tag that names no constructor of the type.
A refused value drops the connection on the net REPL server. Read from a file
descriptor it is an exception thrown from inside compiled code, which a C++
caller can catch on Linux and which ends the process on macOS; the stream is
left part-way through a message either way. On the net REPL these decodes
are reached only by a peer the listener has accepted, which can run code
there by design, so the limits are hardening against a faulty peer and do not
make an untrusted one safe to accept.

Encoded type descriptions are bounded the same way where they are decoded
(they arrive in structured data files, from ``hog`` producers and from RPC
peers, below), and where the decoded type is then walked:

.. list-table::
   :header-rows: 1
   :widths: 40 60

   * - Limit
     - Default
   * - Nesting of a C++-side type description (``hobbes::ty::desc`` in
       ``hobbes/reflect.H``, as the ``hobbes::fregion`` reader and ``hog``
       decode them): in ``ty::decode``, and in every function there that
       recurs over a description -- ``encode``/``encoding`` and so ``==``,
       ``describe``/``show``, ``elimFileRefs``, ``equivModOffset``,
       ``alignOf`` and ``sizeOf``
     - 512 levels (``ty::maxReflectDecodeDepth``), counting the outermost
       type and the innermost; a deeper one throws ``std::runtime_error``
   * - Nesting of an encoded type or expression read by ``hobbes::decode``
     - 2,000 levels (``maxDecodeNesting`` in ``hobbes/util/codec.H``)
   * - Quoted expressions nested inside each other in what ``hobbes::decode``
       reads (a type that holds an expression whose ascribed or annotated
       type holds an expression, and so on)
     - 4 levels (``maxDecodeQuoteNesting`` in ``hobbes/util/codec.H``); a
       deeper one throws ``std::runtime_error``. Each level is copied and
       printed again when it is decoded, so this is far below the bound
       above, and below what source text can nest: such a type is refused
       although Hobbes encoded it
   * - Translating a type to its LLVM form
     - 1,000 levels in one translation (``maxTranslateNesting`` in
       ``lib/hobbes/eval/ctype.C``)
   * - Laying out a type (its size and alignment)
     - 200 levels in one layout (``maxLayoutNesting`` in
       ``lib/hobbes/lang/type.C``)
   * - Reducing a type-level application (``repType``, ``repTypeStep``, and
       the reductions that layout and LLVM translation make): its steps and
       its nesting
     - 1,000 steps in one ``repType`` (``repTypeStep`` is one step, and
       translation takes a step for each level it nests, up to its own
       bound), and 5,000 levels across the reductions nested in one another
       (``maxRepTypeSteps`` and ``maxReductionNesting`` in
       ``lib/hobbes/lang/type.C``). A level is a call into the function
       of an application, or a level of a term while a substitution runs:
       the function body and the deepest argument, whichever arguments the
       body uses, and each argument reached from inside another one while it
       is substituted into, so arguments that name one another's parameters
       add up
   * - The work of the substitutions of all the reductions made while
       ``hobbes::decode`` reads one type description, in one layout
       (``sizeOf``, ``alignment``, ``isUnit``, and the sizes and offsets that
       a record or a variant works out for itself), in one translation
       (``toLLVM``, with the sizes it asks for), or else in one outermost
       reduction (``repType``, one step of ``repTypeStep``)
     - 1,000,000 units (``maxReductionWork`` in ``hobbes/lang/type.H``): one
       for each node visited, one more for each 64 bytes of names in the
       node and for each 8 bytes an embedded expression prints at, one for
       each parameter substituted for and each name bound by a type
       function that is visited, one for each link of a chain of
       parameters that replace one another, and one for each look at a type
       in measuring the function body and the arguments first (a type is
       looked at from each type that holds it); a type that needs more
       throws ``std::runtime_error`` ("Type-level reduction visits more than
       ...")
   * - Sets of type variable names built while ``hobbes::decode`` reads one
       type description, or in one layout, one translation or else one
       outermost reduction (as the work above is shared)
     - 1 MiB (``maxTypeVarSetBytes`` in ``hobbes/lang/type.H``), charging 64
       bytes and its length for each name in each set; a type that needs
       more throws ``std::runtime_error``
   * - A type shown in an error about its size, layout, members or reduction
       (``hobbes::showBounded``)
     - 1,000 nodes, else the type is described and not shown; and 65,536
       bytes, else the text is cut there and ends ``...``

The first of these bounds the functions in ``hobbes/reflect.H`` and nothing
else: a ``ty::desc`` built by hand in C++ deeper than the limit is refused by
all of them, but letting go of it still recurs once per level (it is a chain
of ``std::shared_ptr``), so a description built a million levels deep can run
the stack out when it is destroyed. ``ty::decode`` never makes one.

The work budget is counted in what a substitution does and not only in the
nodes it visits, because a description sizes what a visit costs: a name in it
is as long as it says, and a node is made again (its names copied, hashed and
compared) each time it is visited. Ordinary names count nothing; a
250,000-character name visited 800,000 times used to be copied that often.
``repTypeStep``, which had no bound on its work, has this budget for each
step (and the budget for sets of type variable names, below), unless the step
is made inside a reduction, a layout, a translation or a decode, whose budget
it then draws on. The body of the function and the
arguments of an application are measured before the substitution starts (in
a translation the arguments are measured only if one of them has type
variables), whether the function uses the arguments or not. That counts a
unit for each look at a type, and a type is looked at once from each type
that holds it, so a record of 10,000 ``int`` members is 10,001 units and not
the 2 that its distinct types would be. The measure has been taken by the
time it is charged, so a reduction can exceed its budget by one walk of the
application it is refused at; and the type named in a refusal is counted
only up to the 1,000 nodes that are shown.

The budget is one layout's and one translation's, and not one reduction's. A
layout (``sizeOf``, ``alignment``) and a translation (``toLLVM``) reduce the
types they come to one after another -- the payload of each constructor of a
variant, each member of a record -- and where each of those reductions had a
budget of its own, a type function applied to two different types at each of
``k`` levels was ``2^k`` budgets. ``hobbes::decode`` holds one budget across
the reductions it makes, and that covers the decode alone (it lays out the
records it reads and not the variants): a type that is laid out or translated
after it was decoded has one more budget for each layout and each translation
that is asked for. The budget is per description where descriptions are
decoded one at a time: each statement type of a ``hog`` session and each type
annotation of an encoded expression has its own.

What that does not bound:

* A caller that sizes or translates ``n`` types one after another (the
  payloads of a variant as code is made for each, the statements of a
  session) spends up to ``n`` budgets. That is linear in what the caller
  walks, and no longer exponential in the nesting of one type.
* What a layout finished before it was refused is remembered (sizes,
  alignments and completed reductions are kept on the types), so asking
  again gets further, and a type that costs several budgets is sized after
  that many attempts. Each attempt is bounded.
* The budget counts the work of reductions. The walk of a layout itself is
  not counted: it sizes each type of the description and each type that
  reductions made once (and looks again, each time it is reached, at an
  application that does not reduce, along as many as 1,000 applications in
  its function position), so it is bounded by the size of the description
  and by the budget.
* Constraint resolution (``lib/hobbes/lang/preds``) takes an exception from
  resolving an instance to mean that the instance does not apply, whatever the
  exception: a bound reached there is a constraint that does not hold, and
  not an error of its own.

The scopes that hold these budgets, and the depths counted against the
nesting bounds above, are kept per thread and put back by destructors. ``hi``
leaves whatever is running when it is interrupted (Ctrl-C) with ``longjmp``
out of the signal handler, which runs none: the thread was left pointing at a
budget in a stack frame that was gone, which the next layout, reduction,
inference or parse counted its work down in, and at depths that were never
given back. ``hi`` now does three things where the jump lands, with SIGINT
blocked until they are done (a second interrupt used to be deliverable in the
middle of them):

* It calls ``hobbes::abandonThreadWork`` (``hobbes/lang/threadwork.H``), which
  puts back what the library keeps per thread for work under way: the budgets
  for reduction work, type variable sets, inference and parser size; the
  nesting depths of layout, reduction, translation, inference and the three
  decoders; the depths that expression nesting had remembered, and the drain
  of released expressions; the steps of an instance resolution; and the
  directories that imports under way had put in front of the module search
  path (an interrupted import left its file's directory there, and every later
  import was looked for in it first). It returns which of them were set. It
  also has the type classes forget what they had memoized, since a resolution
  that was interrupted leaves a type "assumed satisfiable": that is every
  class of every compiler in the process, as when an instance is defined.
* It calls ``cc::abandonInterruptedWork`` on its compiler, which drops the
  batch of definitions that was being typed (the compiler otherwise took
  itself to be in the middle of that batch for good, and compiled no later
  definition), closes the scopes of local variables that the functions being
  generated had opened (a later expression that used the name of an argument
  of one of them was otherwise compiled to read that argument), switches
  local scopes back on if an expression was being compiled at global scope,
  points the instruction builder away from the function that was being
  generated, and leaves a global whose initializer was interrupted undefined
  (its name is taken back, as it is when an initializer throws).
* It puts the thread back in the memory region it was in: a global's
  initializer runs in the region that globals are kept in, and interrupted
  there, the thread stayed in it, and the reset that follows every line freed
  the globals.

That does not make the jump safe, and this is not a complete list of what it
leaves:

* The compiler's code generation is not undone, because only the abandoned
  frames knew what to undo. Each function that was being generated is still in
  the module that the next one is added to; if it has a block with no
  terminator, compiling that module fails or crashes in LLVM, and that is the
  module of whatever is compiled next. Its name is still bound to it, in the
  outermost scope if it was a definition and among the global declarations:
  the name counts as defined, cannot be defined again, and an expression that
  uses it is compiled to call a function that was never finished.
  Expressions recorded for inlining stay recorded under those names. The
  compiler is only known to be good afterwards if the interrupt landed outside
  code generation, and nothing tells ``hi`` whether it did.
* What the abandoned frames held is not released: memory, and locks. The
  locks on the compiler, the parser and the LLVM context are recursive, so
  the interrupted thread can take them again and another thread never can. A
  lock that is not recursive stays held if the thread was inside it, and the
  thread itself then stops at it: the allocator's, the ones inside LLVM's JIT,
  the one on a network connection's requests. If LLVM's JIT was linking, what
  it was in the middle of is left as it was.
* A parse that was interrupted is left under way: its buffers, the path that
  it resolves the imports it reads against, the file that positions are
  reported against, and the memory that parses release between them, which is
  then never released.
* Per-thread state of network requests and event dispatch is not put back
  (``hi`` does not evaluate a line inside either).
* The jump itself: ``hi`` calls ``sigsetjmp`` in a function that returns
  before the line is evaluated, so the jump lands in a frame that no longer
  exists, which C does not define. The handler stays installed after the line
  has finished, so an interrupt at the prompt jumps to the buffer of a line
  that is over. SIGINT is not blocked on any other thread, so with
  ``HOBBES_COMPILE_THREADS`` set it can be delivered to one of LLVM's compile
  threads, which then jumps to the main thread's buffer; and while the main
  thread has it blocked to put things back, a SIGINT sent to the process can
  only be delivered to one of those threads. Blocking SIGINT in the threads
  that the library starts would close that, and is not done. And the code that
  runs after the jump allocates, though the handler may have interrupted the
  allocator.

An embedding program that leaves the library the same way has the same to do,
and the same left over.

A refusal is an exception, and ``isUnit`` lets it through. It used to take
any failure to size a type as "not unit", and whether a type can be sized
within a bound is not a function of the type: a sizing that runs out has
remembered the parts it finished, so the next attempt gets further, and how
deep a layout nests depends on what the question is asked inside of. The
compiler asks whether a type is unit at more than one moment -- for the
parameters of a function where it is defined and for the arguments where it
is called, for a field where a record is built and where it is read -- and
leaves unit values out by the answer, so a type that was "not unit" and then
unit was a function called with fewer arguments than it has. Now every answer
that ``isUnit`` gives for a type in a process is the same. It is ``true``
only for a size of 0 that was worked out (and is kept on the type), and
``false`` only for a size that was worked out or for a type that has no size
because of what it is (``hobbes::type_has_no_size``, which ``sizeOf`` throws
for a type variable or a polytype argument, a type function, a primitive or
an application that nothing gives a size to, an array whose length is not a
number yet, a record whose offsets have not been determined); any other
failure is thrown to whoever asked. Nothing is recorded about a type but its
size. (A record with a type variable for a member has no offsets until the
variable is known, and used to have a size all the same, worked out from
offsets that had not been determined: ``(a * bool)`` and ``(a * ())`` had
size 0, and were unit while types were inferred. They have none now. A record
made with its offsets given, as a decoded description can give them, is sized
by them as it was, type variable or not.)

So a type that can't be sized within a bound is no longer compiled as if it
were not unit: ``toLLVM`` refuses it where it used to translate it. That
takes a type that reaches one of the bounds on sizing where its translation
reaches none of its own: 1,000 steps in one reduction, the work budget, or
200 levels of layout. The first to be reached by applications of an alias
for its argument (``\x.x``) nested in one another is the steps, at three a
level: 300 levels are sized and translated, and from 334 levels to the 999
that translation allows (2,997 units) they were translated and are refused
now ("Type-level application does not reduce", or at 999 levels the work
budget, which sizing spends first there because it measures what is left of
the argument at every level). Over one run of the test suite as it was before this change,
``isUnit`` was asked 33,616 times about a type that could not be sized:
33,610 times for a type variable, in a type that types were still being
inferred for, and 6 times for a bound, all of them in the two tests of
translation's own bounds that nest aliases that deep.

These figures were measured by logging what each budget had been charged when
it finished, over one run of the test suite (a Release build on macOS).
Outside of the tests of the bounds on types themselves (the reduction,
layout and decode bound tests in ``test/TypeInf.C`` and the
``TypeTranslation`` tests in ``test/Codegen.C``), the most that one budget
was charged is 371 units (``Storage/CFRegion_H2C``), with every compile of
the prelude included; that is one reduction, and no layout or translation
there made reductions costing more than that in all. ``hobbes::reductionWorkStats`` is instrumentation, as
``typeVarSetStats`` is (its maximum is never reset).

A binder (``exists``, a recursive type, a type function) that binds a
parameter being substituted for no longer makes a copy of the substitution;
that changes memory use only, not what is substituted.

Every type holds the set of names of the type variables free in it, and
shares that set with the part that already has all of those names (an array
with its element type, a record with its one polymorphic field, and every
type without type variables with every other). A set is built only where the
parts differ, or a name is bound. The budget above is for those: a description
of ``w0 -> (w1 -> (w2 -> ...))`` adds a name at each level, so each level needs
its own set and the names copied are the square of the levels. About 170 such
levels fit, or 13 levels around 1,000 other names; types made by the parser or
by type inference are not charged, and neither is anything without type
variables, which is every type of a stored or sent value. The budget is a
constant so that padding a description buys nothing. It is per description:
a consumer that reads many should refuse a type with type variables when it
has no use for one. ``hog`` does for a statement's type
(``hobbes::whyNotPlainData``): it refuses a type variable anywhere in it, a
type function, and an application of anything but a named type function to
all of its arguments. A named type function's argument names stand for types
in its own body and nowhere else, as they do when it is reduced: not in the
body of another named function applied there, and not in the representation
of a named type mentioned there. That leaves
the body of a named type function, where the function's own argument names
can still need a set at each level, within the budget for each statement.

A description can give a named type a representation, and instances are found
for a type by its name. Where a prelude instance casts a value to what the
name stands for, ``decode`` holds the description to it: a ``bitvec`` is an
array of bytes, a ``vector`` (a lifted ``std::vector``) can't be given a
representation at all, a ``cseq`` is a type function of three arguments to a
file reference, a ``penum`` is a type function to its first argument and is
read only where it is applied to a whole number type and a variant of
constructors without payloads, and a ``darray`` is a type function to an
array that, applied, is an array of exactly the type it is applied to. (A
``darray`` written over its element type, as ``darrayty`` used to write it,
is read as one written over its argument's name, as the prelude and
``darrayty`` write it, so that its layout follows its argument whatever the
argument later becomes; unapplied, only the form over its argument's name
is read.)
Without the rule for ``darray``, one laid out as bytes and applied to an
array of strings was read as strings by ``element`` and by
comprehensions: bytes from a file or a log producer followed as pointers.
``carray``, ``mseq`` and ``slmap`` are not held to the prelude's
definitions, because their instances read a value's fields through whatever
its representation is. A type defined by a C++ caller is not checked at all.

Holding a type to its representation doesn't hold a value of it to what the
type expects of those bytes. The first byte of a ``bitvec`` says how many bits of its last
byte are in use, and one that arrives in a compressed log or an RPC reply can
say anything. ``bvLength`` compares it with the bytes that are there and raises
an error where they don't agree, which is where ``print``, ``whereB`` and
``selectB`` get the length they stop at. ``hog`` still stores such a value: it
is refused when it is read.

Types are shared in memory, so a type that a type-level application reduced
to can be a few records that print at gigabytes, which is why those errors
do not print a type unconditionally. That is a change to the text of those
errors only (the cut is made between characters of UTF-8 text); ``show`` and
``MonoType::show`` print a type in full, as before.

What ``show`` prints for a type has changed in two cases that were wrong. A
type function prints its body as it is, under the names its arguments have
(``\x.[x]``, which printed as ``\x.[a]``). And type variables that are
already called ``a``, ``b``, ..., ``t0``, ``t1``, ... are no longer renamed
into one another: the renaming to those names is applied in one step, so
``{ x:b, y:c, z:d }`` prints as ``{ x:a, y:b, z:c }`` (it printed as
``{ x:a, y:a, z:a }``), and simplifying a simplified type changes nothing.
Variables that type inference makes are named as before. The same renaming
is applied to the constraints an instance assumes before each is checked for
satisfiability (``preds/class.C``), so one over ``b`` and ``c`` is now checked
over two variables and not over one twice. An embedder that
calls ``canonicalNameSubst`` itself has to apply the result with
``substituteStep``, not ``substitute``; ``simplifyVarNames`` does.

Type functions are still handled narrowly, and this is unchanged: the names
in the body of a type function are not among a type's variables, so
substitution leaves a type function as it is, ``show`` names the variables
around one without regard to it (``(q * \x.[a])`` prints as
``(a * \x.[a])``; likewise a variable can be given the name that an
``exists`` or a recursive type binds, so ``exists a.(a * q)`` prints as
``exists a.(a * a)``), and unification never looks inside one -- two type
functions are the same type if they print the same. Since a body is no longer
renamed when it is printed, two that differ only in a variable of their
bodies (``\x.[.t5]`` and ``\x.[.t7]``, or ``\x.x`` and ``\x.y``) no
longer unify, where they used to be taken as equal without those variables
being made equal.

Networking and RPC assume a trusted network
-------------------------------------------

The networking layer (``hobbes/ipc``, ``hobbes::net``, and ``hi -p``) lets a
connected peer define and invoke expressions remotely — that is its purpose.
An authenticated peer -- or any peer that can connect to a listener installed
without authentication, which is kept to the local host (below) -- can
execute native code in the server process.

There is no built-in end-user authorization or transport encryption. A
netREPL listener can require a handshake before it accepts a peer: a shared
secret, which is built in, or one the embedding application supplies (below).
``hi -p`` requires ``--netrepl-secret-file <path>``. The shared secret is intended
to authenticate the local proxy-to-Hobbes hop: terminate TLS and authenticate
users in a same-host proxy, keep Hobbes on loopback, and keep the secret file
readable only by the service account. Do not send the secret over an
unencrypted remote connection.

The server answers a correct secret with an acceptance byte, so a client with
a wrong or missing secret fails when it connects rather than on its first
request. The secret is static and is sent before the server proves anything
about itself: a local user who can bind the port while the server is down
(an unprivileged port, during a restart) receives the secret from the next
client that connects. Run the server on a port or Unix socket path that other
local accounts cannot claim, or use a handshake in which the server proves
itself too (below). A deadline for peers that connect and never finish the
handshake is future work.

A client is in the same position toward whoever answers it. The header-only
clients (``DEFINE_NET_CLIENT`` and ``DEFINE_ASYNC_NET_CLIENT`` in
``hobbes/net.H``) read a reply of the type they asked for, and treat the
lengths in it as claims: a string or array grows as its bytes arrive, in steps
of at most 64KiB, so a length with nothing behind it takes memory in
proportion to what the server really sends, plus one step, and a count that
no container could hold is refused. A client made with
``DEFINE_ASYNC_NET_CLIENT`` retires a reply before it runs the continuation
for it, so a continuation may throw, or call the client's ``step()`` itself,
and the next reply still goes to the next continuation. What is not bounded: a server
that really sends gigabytes is read to the end, there is no deadline on a
reply, and an array of values that take no bytes on the wire (``unit``) is as
long as the server says, up to what a container can hold.

A peer that asks and leaves before it is answered does not end the process
that serves it. The compiler-backed listener sends its replies with
``MSG_NOSIGNAL``; for a ``Server`` of the application's own, whose replies are
plain writes, ``SIGPIPE`` is kept from the accepted socket (``SO_NOSIGPIPE``,
macOS) or held back for the serving thread while one request is served
(Linux), so the write fails and that connection is dropped. On Linux this
means that for the length of such a request the application's own ``SIGPIPE``
handler sees nothing from that thread, and a thread started or process forked
inside it starts with the signal blocked. Writes the application makes to a
peer outside a request -- a ``hobbes::Client``, or its own sockets -- are not
covered: an embedding application should still ignore ``SIGPIPE``, as ``hi``
and ``hog`` do.

Waits on a single descriptor (connecting a socket, a producer's connection to
``hog``, the pipe of a spawned process) use ``poll``, so a process with more
than ``FD_SETSIZE`` (1024) descriptors open is served like any other. The
name of a peer (``remoteHostname``, which ``hog -s`` logs for each session) is
looked up with ``getnameinfo``: a slow reverse lookup delays the thread that
asked, and no other; it is still not bounded in time, and a peer with no name
is reported by its address.

A ``hobbes::Client`` (the connection behind ``connection`` types) asks the
server for the result type of each remote expression. It refuses an answer
that is not a type, and one that embeds an expression (a file reference names
its file with one, and showing such a value would compile and run it): a
server does not choose code for its client to run by way of the type of its
reply.

Listeners share the event loop of the thread that installed them with that
thread's timers (``addTimer``, ``runEvery``). Timers that are due run on every
step of the loop (``stepEventLoop``, and ``runEventLoop`` without a duration),
so a peer that keeps a descriptor ready -- by sending a byte at a time, say --
delays a timer by the handlers that run before it, and does not hold it off.
(On Linux, ``runEventLoop`` with a duration runs no timers at all, and never
has.) On Linux the loop asks to be told when a descriptor is readable and not
when it has urgent data, which no handler reads, so that a TCP peer cannot
keep a handler running with nothing to read; urgent data on a Unix socket has
not been looked at. A descriptor whose only event is a priority event is no
longer reported to its handler.

An embedding application can replace the shared secret with its own
handshake: ``installNetREPL`` accepts a ``NetREPLAuthenticator``, and the
clients (``DEFINE_NET_CLIENT``, ``hobbes::Client``,
``cc::setRemoteConnectionAuthenticator`` for ``Connect``) accept the matching
``NetREPLClientAuthenticator``. The handshake is an exchange of opaque tokens
that Hobbes frames and carries but does not interpret, so a Kerberos/GSSAPI
context, a signed token or a challenge-response needs no such dependency in
Hobbes; see ``doc/en/netrepl-custom-authentication.md``. What this changes and
what it does not:

* It decides who may open a session, and tells the ``Server`` who that is
  (``Server::authenticated``). The strength of that decision is the
  mechanism's: Hobbes enforces only the framing -- that no command is read
  before the handshake is accepted, that tokens and rounds are bounded, and
  that a peer stalling in the handshake does not stall the event loop.
* Handshake-only providers leave the RPC stream in plaintext. Keep those
  listeners on loopback and carry remote traffic through a same-host TLS proxy
  or tunnel. A provider used with the compiler-backed listener can instead
  require protected records on both sides. Its record protector supplies
  confidentiality and integrity according to the application policy.
* The server's half of a custom handshake runs on the event loop shared by
  every listener in the process. An authenticator that blocks there -- for
  instance by calling out to a network service to validate a token -- stalls
  them all. Validate from local state.
* A listener speaks one mechanism. A client offering another, or none, is
  refused before anything it sends is read as a request.
* The ``cc``-backed listener evaluates whatever an authenticated peer sends;
  per-identity policy is the authenticator's (reject the peer) or a custom
  ``Server``'s to enforce.

``cc::setRemoteConnectionSharedSecret`` (and ``hi
--netrepl-client-secret-file``) is keyed by the exact ``host:port`` text of the
``Connect`` constraint: a secret set for ``localhost:8080`` is not used for
``Connect "127.0.0.1:8080"``, which connects without one and is then rejected
by an authenticated server. ``cc::setRemoteConnectionAuthenticator`` is keyed
the same way.

The port-only ``installNetREPL`` overload and ``hi -p`` bind to IPv4 loopback
(``127.0.0.1``) by default. A listener installed without a shared secret or
``NetREPLAuthenticator`` accepts every peer that connects, so
``installNetREPL`` keeps it to the local host:

* The explicit-host overload binds only an IPv4 loopback address
  (``127.0.0.0/8``). It throws ``std::runtime_error`` for an empty host (which
  means every interface), for ``0.0.0.0``, for a routable address, and for a
  name that has no IPv4 loopback address; a name that has both kinds of
  address is bound on its loopback address only. The address is checked
  before the socket listens, so a refused address never accepts a connection.
* The unix-socket overload makes its socket file mode ``0600`` before it
  listens. It throws for a path too long for ``sockaddr_un`` rather than bind
  a truncated name.

**Both are breaking changes for embedding applications:**

* An unauthenticated ``installNetREPL(host, port, ...)`` that used to listen
  on an interface other hosts can reach now throws when it is called.
* An unauthenticated unix-socket net REPL that an account other than its
  owner used -- through group or world permission on the socket file -- now
  refuses that account. The client's ``connect`` fails with ``EACCES``;
  nothing is reported on the server side.

In both cases install the listener with a shared secret or a
``NetREPLAuthenticator`` and give its clients the same. Those overloads are
not restricted: they bind whatever IPv4 address they are given and leave the
socket file's mode to the umask.

What the restriction does not do:

* Loopback is not an authentication boundary. Every account on the host can
  connect to a loopback listener, and so can anything on the host that relays
  connections to it -- an SSH or proxy port forward, or a container or other
  process that shares the host's network namespace.
* The socket file's mode keeps other accounts out only because the operating
  system checks it when a client connects, as Linux and macOS do. It does not
  keep out root, or a process with equivalent privilege.
* On Linux the socket file is created with mode ``0600``. On macOS, and on
  Linux under a umask that removes the owner's read or write permission, it
  is created under the umask and changed by path before the socket listens.
  An account that can rename entries in the socket's directory can interfere
  with that step, and can replace the socket file with its own at any time.
  Create the socket in a directory only its owner can write to.
* These listeners are IPv4 only, authenticated or not: ``::1`` and other
  IPv6 addresses are not supported.

The unauthenticated listener is meant for local development; prefer an
authenticated overload whenever other local accounts or a fronting proxy are
part of the trust boundary.

A deployment that never wants one can build it out. Configured with
``-DHOBBES_REQUIRE_NETREPL_AUTH=ON`` (off by default), every
``installNetREPL`` overload without a shared secret or a
``NetREPLAuthenticator`` throws ``std::runtime_error`` before it makes a
socket, on loopback and on a unix socket too, so a call site that was left
unauthenticated fails when the program starts its listener rather than
running open. ``hog -p`` and ``hog -s`` take a required ``--auth <mode>``
in every build; ``none`` is the built-in transport, which authenticates
nobody, and such a build refuses it on both the receiving and the sending
side. A program registers an authenticated transport with
``hog::registerNetTransport`` (``doc/en/hog-custom-transport.md``). A
program built without the option gets the same from a call of
``hobbes::requireNetREPLAuthentication()``, which holds for the rest of the
process and leaves listeners already installed alone;
``hobbes::netREPLRequiresAuthentication()`` reports it. The option changes
neither ``installHTTPD`` nor outbound net REPL clients, and it does not judge
the authenticator it is given. The definition has to be the same for the
library and the programs linked with it, which the CMake option sees to; the
tests that need an unauthenticated listener are compiled but not run in a
build with it on.

The port-only ``installHTTPD`` overload and ``hi -w`` therefore bind to IPv4
loopback (``127.0.0.1``) by default. An ``installHTTPD`` listener without an
authenticator only ever binds IPv4 loopback (``127.0.0.0/8``): the
explicit-host overload binds the first loopback address its host has, and
throws before it listens when the host has none (``""``, ``0.0.0.0``, a
routable address). This is a breaking change for an embedder that passed such
a host: it must now pass an authenticator.

That prevents accidental remote exposure; it is not an authentication
boundary. A loopback listener without an authenticator can be reached by:

* every account on the host, and any process on it;
* anything on the host that relays connections to it (a proxy, an SSH or
  container port forward);
* a web page open in a browser on the host. The server does not check the
  ``Host`` or ``Origin`` header and has no notion of a cross-site request. A
  page from any site can send it a ``GET`` or a simple ``POST`` without
  reading the answer, which is enough if the handler acts on the request; and
  a page that rebinds its own host name to ``127.0.0.1`` (DNS rebinding) is
  same-origin with the listener as far as the browser is concerned, so it can
  read the answers and set any header as well.

None of these is defended against without an authenticator. To defend against
them, install the listener with an ``HTTPRequestAuthenticator`` even on
loopback, and have it require something a stranger does not have: a secret
header (a page does not know the secret, rebinding or not), and, if browsers
on the host are a concern, a ``Host`` header that names the address you
expect. ``hi -w`` has no such check on its static files and diagnostics pages,
which any of the above can read; its evaluation routes need the secret below.

To listen on another interface, use the overload that takes an
``HTTPRequestAuthenticator``. The library calls it once for every request,
when the headers are complete and before any of the body is read, and answers
``401`` without dispatching when it declines, so no handler can skip the
check. It sees the method, the document and the headers, not the body. The
``401`` carries no ``WWW-Authenticate`` header, because the server does not
know what scheme the embedder's authenticator implements.
``httpSharedSecretAuthenticator`` implements the common case of a fronting
proxy that authenticates users and forwards a shared secret header. The proxy
must set that header itself and remove any the client sent. A header name sent
more than once, in any mix of case, reaches the authenticator and the handler
as one value joined by ``", "`` and not as either value alone, so a request
that repeats the secret header is refused. The comparison takes the same time
whatever the client sent. The secret must not begin or end with whitespace,
since the server strips that from header values and would then never match.

What a client can make the server do before it is authenticated is bounded,
not prevented: each connection can make it hold a request line of up to 8KB
and headers of up to 64KB before the authenticator runs, and nothing more if
the authenticator declines. A listener without an authenticator reads the
declared body, up to 64 MiB per connection, for anyone who can connect
(``setMaxHTTPRequestBodyBytes`` in ``hobbes/events/httpd.H`` changes that for
the process; ``0`` admits only requests with no body). There is
no limit on the number of connections and no timeout on an idle or slow one,
so anything that can reach a listener can hold its descriptors open; limit
that in the fronting proxy or the firewall.

``hi -w`` serves static diagnostics by default, but leaves ``/?expr`` and
``.hxp`` evaluation disabled. Enabling those routes requires both
``--allow-web-eval`` and ``--web-eval-secret-file <path>``. The fronting proxy
must replace the ``X-Hobbes-Proxy-Secret`` request header with that file's
value; never accept the value supplied by the external client. Keep the secret
file readable only by the service account.

Terminate end-user TLS and authenticate users in the fronting proxy. Keep a
plaintext proxy-to-Hobbes hop on the same host or a trusted network segment.
Compiler-backed netREPL listeners can also require application-provided
record protection on that hop.

**Implication:** only expose Hobbes RPC endpoints on trusted internal
networks. If the transport crosses anything less trusted, the embedding
application must provide the controls (network segmentation, firewalls,
authenticated tunnels such as TLS or SSH).

Protocol handling on the near side of the boundary must still be robust.
Bytes read before a peer is trusted — the handshake and version word, message
framing and lengths, and the binary type descriptions decoded by
``hobbes::decode`` (``hobbes/lang/type.H``) — must be rejected cleanly: no
memory unsafety, no allocation sized by an unverified length, and no way for
one connection to crash or stall the process for everyone else. The same
standard applies to the other listeners Hobbes ships:

* ``hog``'s network collector (``hog -s <port>``) accepts a stream of
  transactions from any producer that connects and decodes it with the
  ``HStoreRead`` instances in ``bin/hog/boot/read.hob``. Nothing
  authenticates a producer, so every length, count and statement id it sends
  is untrusted input.

  A message starts with its length, which is refused if it is above
  ``--max-segment-size`` (or 4KB, for the group name that a connection starts
  with). A length within the limit doesn't reserve any memory: the buffer for a
  message grows as its bytes arrive. The limit is for each connection, and the
  number of connections isn't limited.

  A producer also declares the types of what it will send, and ``hog``
  compiles code for them, one session at a time. So the receiver estimates what
  that would take from the types (their width, their depth, the length of their
  names and how many different ones there are) and refuses a session above a limit before it acknowledges it; the limit
  is ``--max-session-cost``, and its default is meant to leave room for a
  producer with a thousand or so ordinary statements. With ``-z`` the estimate
  also has the size of the models that each type is compressed with, which are
  allocated when the session is, so there is room for fewer (some 600 with
  eight numbers each). The limit is for each
  session: it keeps one small message from holding up every new session for
  minutes, and it does not stop a peer that keeps on sending different types
  within it. Sessions that are under way are not held up, nor, with ``-c``, is
  joining a session that is ready. The types of a session that is refused are
  released, except those that ``hog`` had already generated code to store; that,
  and the code compiled for a session that was accepted, stays for the life of
  the process. Sessions on the same host (``hog -g``) are not limited in this
  way.

  A value can be much larger in memory than it is as it is sent: a variant
  takes the size of its largest constructor, whichever one it has. So the
  memory that the values of one statement are read into is limited as well, to
  ``--max-segment-size`` (or 256MB, if that is more). What reading them uses on
  the way counts too: commonly 3 to 7 times what was sent, and up to 25 or so for
  large arrays of optional values that are mostly absent. Like the limit
  on a segment, this is for each connection, and it isn't applied to ``hog -g``.
  A statement that would go past it isn't stored, and neither is one whose value
  is cut short; ``hog`` ignores the rest of that transaction, as it
  can't tell where the next statement starts. It does the same at a statement
  id that the session doesn't have (here and with ``hog -g``). It says so the
  first time each of these happens in a session and not again, so what it
  writes to its output doesn't grow with what a producer sends. Two kinds of type are refused when
  a session is opened over the network: one with an array of elements that have no data (``[()]``,
  or ``[:()|n:]``), since nothing that is sent limits how many there are, and one
  with values that can take more than 16 times what they have to be as sent and
  64KB besides, such as a variant with one very large constructor. Within that a
  peer can still have files grow by much more than it sends.

  Of the byte sent for a ``bool`` only the low bit is stored.
* ``hi -w`` parses HTTP requests and serves files before evaluating
  anything. Request parsing, and mapping a request path to a file under the
  server's document roots, are on the near side of the boundary; the
  expressions a query carries are not.

  A reply is written from inside the event loop, with blocking sends, so
  nothing else in the process is served while it goes out. Each send is
  bounded by a 10 second send timeout that every HTTP connection is accepted
  with (``installHTTPD`` listeners included), and ``hi -w`` ends a reply when
  one times out: a client that stops reading its reply gets it truncated
  rather than holding the process for as long as it stays connected. The
  bound is on each send and not on a whole reply. A client that keeps
  reading, however slowly, is served to the end with everything else waiting
  on it. A client that stops reading costs a page or a file about twice the
  timeout (a send that times out part-way reports what went, and the next
  one ends the reply), and a ``.hxp`` page, which needs the secret, can wait
  once for each piece it writes. So this is not a defence against a client
  that sets out to occupy the server.

Defects in any of these are in scope for security reports.

``option Safe`` is a guard rail, not a sandbox
----------------------------------------------

``option Safe`` (on by default in ``hi``, see ``bin/hi/evaluator.H``) refuses
to compile expressions that name certain primitives — unchecked casts, raw
array construction, the raw static-array accessors, and ``hi``'s process and
filesystem helpers such as ``pexec`` and ``readfile`` — and definitions built
from them. It is a deny-list over names, applied before type-checking.

It was added in 2020 after
`CVE-2020-13656 <https://www.cve.org/CVERecord?id=CVE-2020-13656>`_: arrays
were indexed without comparing the index with the length, so an expression,
one sent to ``hi`` by a remote client included, could read and write outside
an array, and from there run code of its author's choosing. The aim of
``Safe`` is that an expression it accepts gives no such way in, and nearly
all of what it refuses is of two kinds:

* **What can break memory safety.** An expression that reads or writes outside
  its own objects, or uses a value as another type than its own, can end in
  running code that no one compiled. Most of the list is of this kind: unchecked
  casts, raw allocation, raw accessors, and functions that take an address as
  a number. An index is compared with the array's length, read or assigned.
* **What runs a program or reaches the host directly**, with no memory error
  needed: ``pexec``, and the functions that open, read, write or remove a file,
  or use a descriptor by its number.

How far each is true today is a different matter, and is below.

The structured-storage entry points ``writeFile`` and ``readFile`` are on
that list too, because they open a path the caller names. That is worth
knowing for interactive use: ``option Safe`` is on for *every* ``hi``
invocation, not only the ones serving a port, so a plain session that wants
to open a storage file by name needs ``hi -o no-Safe`` — the same opt-out the
file-I/O examples use. An application that embeds Hobbes and wants those
bindings on a compiler of its own is unaffected; this is ``hi``'s default,
not a change to the library.

So are the functions that read or write a descriptor by its number
(``fdReadInt``, ``fdWriteChars`` and the like, and ``readFrom`` and ``writeTo``,
which are made of them), since the number can be that of anything the process
has open; those that clear or replace the memory a program's values are in
(``unsafeClearMemoryPool``, ``unsafeSetRegion``) or hand it out unwritten
(``malloc``); and the functions that compressed series are read and written
with (``ucReaderMake``, ``ddmMake``, ``ucSeqLength`` and the others with those
prefixes), which take a file as a number and use it as an address. Reading and
writing a compressed series names none of them, and is not affected.

Because the check matches names rather than bindings, it also refuses an
expression that merely reuses one as a local identifier — ``let readFile = 3
in readFile + 1`` is rejected under ``Safe``. It fails closed, so this is a
nuisance rather than a hole, but it is the reason to prefer distinctive names
in code that has to compile with ``Safe`` on.

One of the names is a setting: ``floatFormatConfig``, whose members
``floatPrecision`` and ``doublePrecision`` say how many digits of a number
``show`` and ``print`` give. It is one record for everything that the process
shows, so code under ``Safe`` can't read it or assign to it; showing numbers is
not affected. Code compiled without ``Safe`` can still set it. A precision
above 64 is taken as 64, whoever sets it.

One thing it refuses is not a name. A variant is stored in place, and
``match`` binds what a constructor holds by reference where that is a record,
a tuple or another variant. Assigned over with another constructor, the
storage holds a value of another type, which the name the match bound still
refers to as the first: ``match w.a with | |s=q| -> do { w.a <- |n=4096L|;
return length(q.p) }`` reads a number as a pointer. So under ``Safe``, a value
whose type has such a variant in it (by itself, or as a member of a record or
an element of a fixed-length array) cannot be the target of ``<-``. A variant
whose constructors hold only numbers, pointers or nothing can be, and so can
an array or a value of a recursive type, which are pointers to storage of
their own. This takes in ``maybe`` of a record or a tuple, which is such a
variant: a member of that type can be set when its record is made, and not
after. The check is made on assignments written under ``Safe``; a function
compiled without it is not checked when code under ``Safe`` calls it, which
is why ``convertInto`` and ``selectInto``, which assign to each member of a
record they are given, are on the list of names (``convert`` is not: the
record it fills in is one that nothing else refers to). With
``Safe`` off the assignment is allowed, and keeping no such name across it is
up to the code.

An element of an array can be assigned under ``Safe``: ``xs[i] <- v``, and
with it ``xs[i].f <- v`` and ``xss[i][j] <- v``. Reading ``xs[i]`` under
``Safe`` gives an optional value, empty when ``i`` is outside the array. The
place an assignment names is not read that way: it is the index the compiler
checks against the array's length, so an assignment outside the array stops
with an error and writes nothing. What is assigned is under the same rule as
any other assignment (the variant case above). An array that code under
``Safe`` can name, it can therefore change, as it already could the members
of a record it can name; that includes arrays and records bound globally in
the compiler it runs in, which every session of that compiler shares.

It is **not** a security boundary, for these reasons:

* Memory safety under ``Safe`` is a goal that is partly proved. A model of the
  core language in Lean has a theorem that a program of its safe subset never
  reads or writes outside an array, and never reads memory that was not
  written. CI fails if a test expression that ``Safe`` accepts, and that the
  model covers, is not in that subset. That every expression ``Safe`` accepts
  is in it is not proved, and files, stored values, descriptors, sockets and
  regular expressions are outside the model. That the compiled code does what
  the model says is tested and not proved. ``lean/README.md`` says what is
  covered and what is not.
* The refusals of the second kind are a list of names and nothing more. They
  are not a complete account of how an expression can reach a file or the
  network, and nothing is proved about them.
* Modules can adjust the list with ``{-# SAFE name #-}``/
  ``{-# UNSAFE name #-}`` pragmas, and a C++ function that the host binds is
  accepted unless it is on the list.
* Nothing limits the time, memory or stack an expression uses.

Code that can be compiled with ``Safe`` on must still be trusted. A way to
reach a primitive that ``Safe`` meant to deny is worth reporting as a
hardening issue, but it is not a vulnerability in its own right.

``hi -o no-Safe`` turns it off for a local session. Don't combine that with
``-p`` or ``-w``.

Structured data files assume a trusted writer
---------------------------------------------

Structured data (fregion) files — as produced by ``hog`` and read by ``hi``
and the ``hobbes::fregion::reader`` API (declared in ``hobbes/fregion.H``) —
are memory-mapped into the reading process.
The reader validates file structure (malformed images are rejected with an
error rather than trusted), but these files are designed as a
high-performance shared medium between cooperating processes, not as an
interchange format for data from arbitrary sources.

``hog``'s local transport is the same kind of shared medium: a producer and
``hog`` share a memory-mapped queue segment (``hobbes/storage.H``), and
``hog`` reads the producer's statement metadata and transactions out of it.

**Implications:**

* Prefer reading structured data files written by processes you trust, and
  use filesystem permissions to control who can write them: a writer shares a
  memory mapping with every reader. The same holds for who may connect to a
  ``hog`` group's local socket.
* By default, run the producer and ``hog`` under the same effective UID.
  They use a ``0700`` directory named ``hobbes-<uid>`` under the socket base and
  a ``0600`` socket. Each side checks the socket peer's UID. The socket base
  must be owned by the service UID or root, and must have the sticky bit if
  group- or world-writable. Use a base whose ancestors you trust. Configure
  it with ``HOBBES_STORE_DIR`` on the producer and ``hog -m`` or
  ``HOBBES_STORE_DIR`` on the collector. Upgrade both ends together because the
  default socket path changes.
* For cross-account collection, set ``HOBBES_STORE_SHM_ACCESS=group`` on both
  ends. Use a dedicated socket directory owned by the collector with mode
  ``0750`` and a group shared by the collector and producers. The socket is
  ``0660`` and belongs to that group. The producer checks that the collector owns the
  directory. The collector uses the peer's UID to verify queue ownership.
  The collector must have access to the producer's effective group, which
  owns its shared-memory queue. Give access only to accounts you trust to
  share queue memory. A privileged collector serving a different UID also
  uses this group configuration.
* Producers create queue segments with exact mode ``0600`` in owner mode or
  ``0660`` in group mode, regardless of umask. The collector verifies that the
  segment belongs to the registering UID and has the configured mode.
  Segment names are predictable and every account on the host shares their
  namespace. An account that creates a segment under a name a producer is
  going to use can still make the producer fail to start logging, but cannot
  make it log into that segment.
* Access settings cover the socket and its shared-memory segment. The files
  ``hog`` writes and its ``.txn`` files use mode ``0666`` less ``hog``'s umask,
  and the directories ``hog`` makes for its files use ``0777`` less the umask.
* Even so, the reader's structural validation must be safe on arbitrary
  bytes. That covers everything a reader takes from the file or segment to
  decide where to read next: file headers, page metadata, environment
  records, the lengths and offsets of stored arrays, strings and file
  references, the links between the batches of a stored series, and a queue
  segment's header, indices and per-page byte counts. An out-of-bounds read
  or write, an unbounded allocation, or a loop that does not terminate,
  triggered by a corrupt or crafted file or segment, is a defect — report it.
* A producer shares its queue segment with ``hog`` for as long as it is
  registered, and what it does to the segment cannot be allowed to stop
  ``hog`` from serving other producers. On Linux, ``hog`` does not wait to
  open a segment that its producer holds a lease on (the registration is
  refused). A write index outside the queue is an error in that producer's
  session. A page that was published and never given a state ends the
  session once the producer has disconnected, except with ``hog -p 0s``,
  where a reader has no timeout to notice it at. ``hog`` maps a segment at
  the size its producer made the file, without allocating it. It still
  allocates the pages that it reads where the producer left holes in the
  file, so the size of a segment remains up to the accounts that may
  register one, and a segment that its producer makes shorter while it is
  being read, or one read when shared memory is full, still ends ``hog``
  with a bus error.
* ``hog`` makes room in a log file for a batch of each statement's values
  when a session opens, before any are logged. With raw storage (the default)
  that is 10000 values, or as many as take 1MB if that is fewer, and a
  statement whose values are stored in more than 1MB each is refused. (It was
  10000 of any size, up to 2GB for each statement of a session that logged
  nothing.) Compressed storage (``-z``) doesn't make room by the size of a
  value, and is as it was. The length of a batch is part of the type that a
  series has in its file, so files made now have series of other lengths for
  values of more than 104 bytes. Readers take the length from the file, and
  with ``-c`` a file that an earlier ``hog`` made is gone on with as it is,
  batches of 10000 included. An earlier ``hog`` can't go on with a file made
  now that has such a series, though: with ``-c`` it matches the file and then
  ends each session that would use it, so don't run one on the same directory,
  and move such files away before going back to one. The number of statements
  that a session declares isn't limited, except by the time that preparing
  them may take, so a session can still have about 1MB allocated for each
  statement that it declares; and what a producer logs isn't limited either:
  ``hog`` has no quota for a producer or a group.
* With ``-c``, a session goes on with a log file that an earlier session with
  the same statements made, if there is one. Only a file that ``hog`` named
  for the session's path is taken (``<path>-<number>.log``, with the name of
  the group read as it is written and not as a pattern), so where groups share
  a directory (``-d 'logs/$GROUP'``) a group whose name starts with another's
  doesn't get its files. A file is also left alone unless it has each series
  that the session opens, at the type it opens it with, so a producer can't
  leave a file that ends the sessions of others; they get a file of their own.
  Groups are still not kept apart from each other in any other way: a producer
  that gives another group's name and statements writes to that group's file.
* ``hog`` gives a queue segment one reader. A registration that names a
  segment which is being read is ignored and not tried again, whichever
  connection it arrives on, and the connection stays open. When a producer's
  connection closes, its queues are read until they are empty by readers that
  ``hog`` no longer waits for, so a producer that keeps logging after it has
  disconnected keeps its own reader busy and nobody else's. If the producer
  registers such a queue again, the registration takes effect when that
  reader has ended, if the connection that it arrived on is still open.
  ``hog`` does not limit how many such readers there are. A segment is
  unmapped when its reader ends, and so is the file that the reader kept its
  transaction in.
* A stored array's length is held to what the file has behind it (for a
  ``darray``, to its stored capacity, and that to the file). An array whose
  elements take no storage (such as ``[()]``) has nothing behind its length, so
  a file opened for reading may give such an array at most as many elements
  as the file has bytes, and a longer one is refused when it is loaded,
  including one that an earlier version wrote and read back. A file open for
  writing is not held to this. A ``carray``'s stored count is held to the
  capacity in its type, and that capacity, like a fixed-length array's
  length, is not bounded by the file.
* When ``hobbes::fregion::reader`` copies a value out of a file (out of a
  series, an ordering or with ``definition(name, &x)``), each ``bool`` in it
  is the low bit of the byte stored for it. A value used in place where the
  file is mapped (``definition<T>``, ``arrayDefinition``, ``define``,
  ``slmap``) keeps the bytes that its writer stored.

A type description can hold an expression (a type-level expression, as the
type of a file reference names its file), and a decoded description is
untrusted wherever it came from: a file, a ``hog`` producer or an RPC peer.

* ``scripts/fregion.py`` evaluates the type descriptions in a file as it
  opens the file, with type functions that the file supplies, and a function
  that uses its parameter twice doubles the work at each level of
  application. ``FRegion()`` counts its steps and refuses a file that asks for
  more than ``fregion.maxTypeSteps`` (1,000,000) plus
  ``fregion.maxTypeStepsPerNode`` (256) for each type decoded from the
  descriptions of the file's variables (each type within a type counts; the
  stored length of a description does not), with one budget for all of the
  file's variables. Raise ``maxTypeSteps`` for a trusted file that needs more.
  The budget covers opening a file only. Reading a value is not bounded by
  it: a fixed-length array is read to the length that the file's type gives,
  for one.
* A stored value is loaded by handing out the bytes of the file as a value
  of the type that the file gives for it, so the typed reader refuses to
  load a type whose values aren't held in those bytes: a function, an array
  or a recursive type inside of a value, a file, a process. A file can also
  say that a value is a C++ type stored in place (``writer::define<T>``
  stores any ``T`` that way), and a function bound over that type is then
  given the bytes of the file as a ``T``. The reader refuses the types that
  the library's own functions take: ``std::string``, ``std::string_view``
  and the state of a compressed reader or writer. It also refuses ``void``
  and every arithmetic type that is stored as a primitive (``char``,
  ``int``, ``double``, ...), under any ``const`` or ``volatile``: a value is
  never stored under one of those names, which are C++ type names only as
  what the ``const char*``, ``double*`` or ``void*`` of a bound function
  points to. It can't refuse the rest. ``int8_t``, ``wchar_t``,
  ``long double`` and a few more arithmetic types have no primitive and are
  stored under their C++ names; so is any type of an application. Where
  functions are bound over a pointer to one of those (in ``hi -w`` and
  ``hog`` too, which bind some over types of their own), and the type holds
  pointers or the functions rely on its size or on lengths in it, a file can
  name that type, give it any size, and have those functions follow its
  bytes. Load such files only from writers you trust.
* ``hobbes::fregion``'s typed reader (``hobbes::reader``) and ``hog`` refuse a
  stored or sent type with an expression anywhere in it. They can only do
  that once the description is decoded, and a decoded type stays known to the
  process until nothing holds it and the type memo is next compacted.
* Apart from the case at the end of this paragraph, what a description costs
  to keep and to forget does not depend on how it is written beyond its
  size. The type memo finds a type by comparing what
  it is made of rather than by a hash a sender could aim at, so no choice of
  numbers or names makes a lookup go through every type; compacting it lets
  go of an unreferenced type and everything only that type was keeping in one
  pass, however deeply it nests; and the order of types that class instances are looked up
  by takes a number of steps proportional to the size of the two types. One
  case still takes more than one pass: a type that has come to refer to a
  newer one, as a type remembers what it reduces to, is let go of a pass
  before that newer type is, so a description that chains such reductions
  costs about a pass over the memo for each link.
* An expression in a type is identified by what it is made of: its nodes,
  names and constants (a floating point constant by its bits), and the types
  that it ascribes (``e :: T``). How it prints does not identify it. A
  variable whose name has a dot in it prints like a field access, a double
  prints six significant digits, and an ascribed type variable can be named
  like a primitive; each of those is a different type from the one that it
  prints like. So a decoded description cannot supply the expression of a
  program that writes one which only prints the same, whichever of them comes
  first, and neither can another program: ``1`` and ``1.0`` quoted in types
  are different types. A failure to unify two such types shows both sides
  alike and says so: ``Cannot unify types: 1 != 1 (different types that print
  alike)``.
* The type keeps its own copy of the expression, made without the types that
  inference annotates on its nodes or that an encoding carries for them. So
  of an expression quoted inside a type, ``hobbes::decode`` keeps the
  expression only, and the expression that a program's type holds does not
  depend on whether a description, another program or another compiler in
  the process made the same type earlier. What happens to the copy afterwards
  can: the copy keeps the source position of whichever expression the type
  was first made from (a decoded one has none), so a diagnostic about the
  expression can point there, and that source text is kept for as long as
  the type is; and ``TypeOf`` writes to the copy (below). An encoded
  expression that is decoded by itself
  (``decode`` to an ``ExprPtr``, as the RPC server does with a peer's) keeps
  its annotations; its callers infer its types again.
* A load, store or signal through a file reference compiles the expression
  that names its file. That expression is typed there, in the compiler's
  global scope, whatever types are annotated on the type's copy of it, and
  has to be a file; otherwise the compile fails with ``Cannot type expression
  at global scope`` or ``Not a file at global scope``.
* The type of a quoted expression (``TypeOf``) is inferred the first time it
  is asked for, in place on the type's copy of the expression, which every
  compiler in the process shares. This is as it has been, and is open:

  * A type that one compiler inferred for a quoted expression is what
    another compiler in the same process is told for the same expression,
    though the name in it may mean something else there.
  * An inference that fails leaves the copy typed part-way, and the
    constraint then fails in every compiler, with the first compiler's types
    in the message.
  * A type that the expression ascribes is rewritten if it has type
    variables (``e :: a`` becomes ``e :: int``). The type is still found by
    the expression as written, but it then holds a different expression,
    which is itself a different type.

  Nothing is laid out by those annotations. A decoded description cannot
  supply them: it carries no annotations into the type, and it cannot stand
  in for a program's expression that is not the same expression. The bytes
  that a type with a quoted expression encodes to include whatever
  annotations its copy has by then, so they are not the same before and
  after a ``TypeOf``; decoding drops them.

Compressed series (``cseq``, ``hobbes/cfregion.H``) store counts that say how
much to decode rather than where to read, so they are bounded by the bits
that the file has instead of by an offset check:

.. list-table::
   :header-rows: 1
   :widths: 40 60

   * - Taken from the file
     - Bound
   * - Bits decoded from one batch
     - The bits in the batch's segments, plus the bits its encoder still owes
       (the stored "roll"), plus the decoder's 16 bits of lookahead. The
       stored write position counts only up to the size of a segment. The
       owed bits are not in the file, so a batch may claim at most 32,704 of
       them (one segment); a claim past that is ignored. Reading stops there,
       whatever value count the batch stores.
   * - A decoded array or string length
     - 49,152 elements for each bit left in the batch (the most symbols the
       coder can fit in one bit), and never less than 1,000,000, because
       elements of a type with a single value take no bits. Memory for the
       elements is allocated as they are decoded, starting with no more
       elements than there are bits left.
   * - A batch's stored value count, and the sum of them (``size``)
     - 49,152 values for each bit in the file

So a crafted series can have a ``size`` larger than the number of values that
can be read from it. Where there is no value to read at an index, ``elementM``
(``s[i]`` under ``Safe``) gives ``nothing`` and ``element`` raises an error,
and ``print`` and ``printCSV`` end at the last value read. The same goes for a
stored skip list (``slmap``) whose count is more than its links lead to: a
range of one (``elements``) is the entries its links reach within the range,
and none where the range is empty or starts below zero. A stored array of a
fixed capacity (``carray``) is read within its count: an index or a range past
the count has no value, though the buffer has room there. A
fixed-length array is always decoded to the length in its type, and one stored
with any other element count is refused.

A ``std::vector`` an application binds is indexed within the elements it has
at the time: ``element`` raises an error for any other index, ``elementM``
(``v[i]`` under ``Safe``) gives ``nothing``, and ``elements`` selects nothing
for a range that is not within them.

The encoder puts its last few bits in a batch only when the batch is full. A
reader doesn't need them: it reads every counted value whether or not the
batch is full, and while a writer is adding to it. There is no lock. The
writer stores the bits of a symbol first, then one position that takes them
all in, and counts a value once its symbols are stored. If it runs out of
space, the values already counted can still be read.

There is one gap. Going on to a new segment takes a few stores, about once
every 32,704 bits, and a reader that looks between them waits for the writer,
but only for about 10 ms (a file can be left that way for good). If the
writer is suspended for longer or killed at just that point, the values
counted last can be misread.

A writer that is killed part-way through a value leaves some of that value's
symbols in the batch. The values counted before it can be read, but if the
series is then resumed, what is recorded after it in the same batch is likely
to be unreadable.

A batch or segment offset that is not a multiple of 8 is refused, as no
writer stores one and an atomic load from it can fault.

This depends on the writer. A program built with an earlier version of
``hobbes/cfregion.H`` stores these in another order, and its last counted
values can be misread if they are read while it is recording, or if it ran out
of space. (What it recorded is otherwise read correctly, full batch or not.) A
``creader`` that misreads a value is wrong for the rest of that batch, so the
series has to be opened again once that writer has moved on.

These hold for ``cseq`` values read in Hobbes code and for
``hobbes::fregion::creader`` (which has no ``size``). What they do not bound:

* A batch is not charged for being read more than once. A crafted series can
  link the same batch from many nodes, so the work to read all of it is
  roughly the number of nodes times the bits in that batch (each bounded by
  the file).
* Values that take much less than a bit each are legitimate, so a small file
  can decode to many values: up to the 49,152 per bit above, with memory in
  proportion to what is decoded.
* An array of single-valued elements costs nothing to store and up to
  1,000,000 loop steps to read, and an array of such arrays repeats that for
  each inner array that its bits can code.

Summary table
=============

.. list-table::
   :header-rows: 1
   :widths: 45 55

   * - Input
     - Trust assumption
   * - Hobbes source, compiled and evaluated
     - Trusted — equivalent to native code
   * - Hobbes source, type-checked only
     - Trusted — constraint resolution reads files; spawning, connecting,
       remote invocation, file creation and filesystem globbing are opt-in
   * - Hobbes source, lexed/parsed only
     - Untrusted — the parser must be safe and bounded
   * - Expressions under ``option Safe``
     - Trusted — ``Safe`` is a guard rail, not a boundary
   * - RPC peers (post-handshake semantics)
     - Trusted — peers execute code by design
   * - RPC wire bytes (handshake, framing, type descriptions)
     - Untrusted — the decoder must be safe
   * - ``hog -s`` transaction streams
     - Untrusted — decoding must be safe
   * - ``hi -w`` HTTP requests (before evaluation)
     - Untrusted — parsing and path mapping must be safe
   * - Structured data files and ``hog`` queue segments
     - Trusted writers — the reader must still reject malformed images
       safely

How Hobbes is tested against these inputs
=========================================

* **Fuzzing.** The untrusted-input surfaces have libFuzzer harnesses in
  ``fuzz/`` (type decoding, structured data file images, and source text).
  They run continuously on OSS-Fuzz and on every pull request through
  ClusterFuzzLite, and CI replays their corpora as tests in its
  AddressSanitizer and UndefinedBehaviorSanitizer build (see
  ``fuzz/README.md``).
* **Static analysis.** CodeQL scans ``main`` on every push and on a
  schedule, and OpenSSF Scorecard scores the repository's supply-chain
  posture.
* **Pinned CI.** Workflow actions are pinned to commit SHAs and updated by
  Dependabot; workflows run with read-only tokens unless a job needs more.

Guidance for embedding applications
===================================

* Run processes embedding Hobbes with the least privilege they need; assume
  any Hobbes code they evaluate — or type-check — can do anything the
  process can do.
* Keep RPC endpoints, ``hi -p``/``hi -w`` and ``hog -s`` on trusted network
  segments. The port-only netREPL and HTTP APIs, ``hi -p`` and ``hi -w`` listen
  on IPv4 loopback by default; use an explicit non-loopback host only when
  remote access is required. Without a shared secret or an authenticator,
  ``installNetREPL`` refuses any address but loopback, and ``installHTTPD``
  listens on another address only through the overload that takes an
  ``HTTPRequestAuthenticator``; give it one on loopback too if other accounts,
  or web pages open in a browser on the host, are not trusted to send it
  requests. Put remotely exposed HTTP and netREPL endpoints behind
  an authenticated, encrypted same-host fronting proxy. Configure the netREPL
  shared secret or a custom authenticator on both sides of the local hop.
  A custom netREPL provider can also require protected records there. Wrap
  other remotely exposed endpoints in authenticated, encrypted transports.
* Don't rely on ``option Safe`` to contain code you don't trust.
* Only call ``cc::enableProcessSpawning``, ``cc::enableRemoteConnections``,
  ``cc::enableRemoteInvocation``, ``cc::enableFileWrites`` or
  ``cc::enableFilesystemGlobs`` on a compiler
  that never type-checks untrusted input: an allowed command is spawned, an
  allowed target connected to, invoked on or truncated, and an allowed glob
  expanded into a type the source can read back, as soon as matching text is
  type-checked. Prefer the allowlist form over the
  allow-anything form where the application knows its targets.
* This is what decides the default in ``hi``: a plain ``hi`` session or
  script is source the user chose to run, so it enables connections,
  invocation and file writes, the same way running a ``python`` or ``perl``
  script is expected to reach the disk and the network (filesystem globs
  included). ``hi -p`` and
  ``hi -w`` do not: that compiler type-checks expressions arriving from
  whoever can reach the port, so those constraints stay refused there.

  The two are all-or-nothing per process, because the startup scripts and
  the served expressions share one compiler. A script that opens an output
  file or a connection therefore cannot be loaded by a ``hi`` that also
  serves ``-p`` or ``-w``; run the serving instance from a script that does
  not need them, or embed Hobbes and allowlist the exact targets. (Note that
  ``invoke`` additionally needs ``-o no-Safe`` in any ``hi``, gates aside:
  the code it generates names ``unsafeCast``, which ``option Safe`` denies.)
* Restrict write access to structured data files, and access to ``hog``'s
  local sockets, to the processes that are supposed to produce them.
* Know the memory model before pointing analysis tooling at an embedding
  process: evaluation memory is transaction-scoped and reclaimed by resetting
  an arena rather than by destructors, so per-allocation leak checkers report
  it as lost by design (see :ref:`hobbes_memory_model`).
* Keep up with ``main``: security fixes land there (see ``SECURITY.md``).
