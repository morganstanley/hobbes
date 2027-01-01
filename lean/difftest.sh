#!/bin/sh
# Checks what the compiler does with its test expressions against the Lean
# model.
#
# usage: lean/difftest.sh <build directory>
#
# <build directory> is a CMake build of this repository. The script builds
# hobbes-lean-export there, which is the test suite with a file linked in
# that watches what the tests compile. It runs the tests, has every
# expression they pass to compileFn written out as the compiler types it,
# and has the model check each: the model's rules have to give the compiler's
# type, and the model's evaluation the compiled code's result. Expressions
# that use something the model does not cover are counted and skipped.
# It then checks that the check would notice a wrong translation, by changing
# each exported term in one place and counting the changes it catches.
# And it reads each term back as an expression, compiles that, and checks it
# has the type and value the first had.
# Last, it has the model make terms of its own, and checks that the compiler
# accepts each and that the code returns the value the model gives it.
# And it has the model's readers of a type's description read buffers the
# compiler's own readers were given, and its reader of a storage file's page
# table and bindings read files readFile was given, and checks that they agree.
# And it has the compiler answer constraints that take a record or variant
# type apart, and the model's test of such a constraint answer them too.
# And it has the model's checker of the safe subset answer for each definition
# the boot scripts mark SAFE, which option Safe does not look inside.
# Apart from the expressions, it has the model type every function the
# compiler wrote for a member of a type class instance, and it has every
# choice of a type class instance
# that the compiler made on the way written out with the class's instances,
# and has the model's search make the choice again.
set -eu

if [ $# -ne 1 ]; then
  echo "usage: $0 <build directory>" >&2
  exit 2
fi
build=$(cd "$1" && pwd)
root=$(cd "$(dirname "$0")/.." && pwd)

# (set HOBBES_LEAN_KEEP to a directory to have what is written kept there)
if [ -n "${HOBBES_LEAN_KEEP:-}" ]; then
  mkdir -p "$HOBBES_LEAN_KEEP"
  out=$(cd "$HOBBES_LEAN_KEEP" && pwd)
else
  out=$(mktemp -d)
  trap 'rm -rf "$out"' EXIT
fi

# where the build has the model's type check linked into the exporter
# (cmake -DHOBBES_LEAN_CHECK=ON), the exporter checks each expression in its
# own process as it writes it, and the libraries it links have to be there
checked=
if grep -q '^HOBBES_LEAN_CHECK:BOOL=ON' "$build/CMakeCache.txt" 2>/dev/null; then
  checked=1
  (cd "$root/lean" && lake build HobbesCore:static HobbesCheck:static)
fi

# (hi and mock-proc are what some of the tests launch)
# (set HOBBES_LEAN_JOBS to build with that many compilers at once, where one
#  for every processor would take more memory than the machine has)
cmake --build "$build" --target hobbes-lean-export hi mock-proc --parallel "${HOBBES_LEAN_JOBS:-$(getconf _NPROCESSORS_ONLN)}"

# the tests leave files where they run. Whether they pass is the test suite's
# business and not this script's: what is checked here is what they compiled
# (how each class chose its instances on the way is written too, for the last check below,
# and whether option Safe would accept each expression, for the count of the safe subset)
(cd "$out" && HOBBES_LEAN_EXPORT="$out/tests.sexp" HOBBES_LEAN_RESOLUTIONS="$out/resolutions.sexp" \
  HOBBES_LEAN_MEMBERS="$out/members.sexp" HOBBES_LEAN_SAFE="$out/safe.sexp" \
  HOBBES_LEAN_CHECK_OUT="${checked:+$out/verdicts.txt}" \
  "$build/hobbes-lean-export" > "$out/tests.log" 2>&1) ||
  echo "(some tests failed while their expressions were written: see hobbes-test)"
(cd "$out" && HOBBES_LEAN_EXPORT="$out/divergences.sexp" HOBBES_LEAN_DIVERGENCES="$root/lean/difftest/divergences.txt" \
  "$build/hobbes-lean-export" --tests LeanDivergences > "$out/divergences.log" 2>&1)

# read each closed expression's term back as an expression and compile that
# (the terms it writes go to roundtrip.sexp, for the model to check as well)
(cd "$out" && HOBBES_LEAN_EXPORT="$out/roundtrip.sexp" HOBBES_LEAN_ROUNDTRIP="$out/tests.sexp" \
  HOBBES_LEAN_ROUNDTRIP_OUT="$out/roundtrip.txt" \
  "$build/hobbes-lean-export" --tests LeanRoundTrip > "$out/roundtrip.log" 2>&1) || roundtrip_failed=1

cd "$root/lean"
lake build difftest

# terms the model makes, each with the type and value the model gives it,
# for the compiler to compile and run (HOBBES_LEAN_GENERATE of them from the
# seed HOBBES_LEAN_SEED: the same terms each time unless the seed is changed)
generate=${HOBBES_LEAN_GENERATE:-2000}
seed=${HOBBES_LEAN_SEED:-1}
lake exe difftest --generate "$generate" --seed "$seed" > "$out/generated.sexp"
(cd "$out" && HOBBES_LEAN_EXPORT="$out/generated-back.sexp" HOBBES_LEAN_GENERATED="$out/generated.sexp" \
  HOBBES_LEAN_GENERATED_OUT="$out/generated.txt" \
  "$build/hobbes-lean-export" --tests LeanGenerated > "$out/generated.log" 2>&1) || generated_failed=1

# the check of changed terms is the longest and reads the same file as the
# two before it, so it runs beside them (HOBBES_LEAN_SERIAL=1 runs it after
# them, for a machine short of memory). What it prints is shown in its place.
mutate() { lake exe difftest "$out/tests.sexp" --mutate --min-caught 70 > "$out/mutate.log" 2>&1; }
if [ -z "${HOBBES_LEAN_SERIAL:-}" ]; then
  mutate &
  mutate_pid=$!
fi

echo "== test expressions"
# the floor is below the number that agree today; raise it as the model grows
lake exe difftest "$out/tests.sexp" --min-agree 900 --pinned

echo "== the safe subset with the registry, what option Safe accepts and refuses, and what it translates, run"
lake exe difftest "$out/tests.sexp" --safe-subset --safe-accepted "$out/safe.sexp"

echo "== changed terms"
# how many one-place changes to the exported terms the check notices, which is
# what the exporter was told in its own process, by the check linked into
# it, has to be what the model says here of each expression
if [ -n "$checked" ]; then
  echo "== the type check in the exporter's process"
  tail -n 1 "$out/tests.log"
  lake exe difftest "$out/tests.sexp" --types --against "$out/verdicts.txt"
  # the switch that has a program's compilers check what they compile
  # (lean/difftest/leanswitch.H), by its tests and then in hi
  echo "== the type check as a switch of the compiler"
  (cd "$out" && "$build/hobbes-lean-export" --tests LeanSwitch > "$out/leanswitch.log" 2>&1) ||
    { cat "$out/leanswitch.log"; echo "the tests of the switch failed"; exit 1; }
  printf 'x = 5\nx + 1\n[y*2|y<-[1,2,3]]\n:q\n' | HOBBES_LEAN_CHECK=report "$build/hi" -s > "$out/hi.log" 2>&1 || true
  tail -n 1 "$out/hi.log"
  grep -q "^the model's type check: 2 typed as the compiler typed them, 0 outside the model, 0 typed otherwise$" "$out/hi.log" ||
    { cat "$out/hi.log"; echo "hi was expected to have the model type the two expressions it compiled"; exit 1; }
fi

# what an agreement is worth: see "--mutate" in lean/README.md
mutate_failed=0
if [ -n "${mutate_pid:-}" ]; then
  wait "$mutate_pid" || mutate_failed=1
else
  mutate || mutate_failed=1
fi
cat "$out/mutate.log"
[ "$mutate_failed" -eq 0 ] || exit 1

echo "== terms read back and compiled again"
count() { grep -c "^($1 " "$out/roundtrip.txt" || true; }
echo "  $(count same) come back as the same term"
echo "  $(count alike) come back as another term with the same type and value"
echo "  $(count differ) come back with another type or value"
echo "  $(count uncompiled) do not compile when read back"
echo "  $(count noway) have a part with no expression to read it as"
grep "^(differ " "$out/roundtrip.txt" || true
if [ "${roundtrip_failed:-0}" -ne 0 ] || [ "$(count differ)" -ne 0 ]; then
  echo "a term read back as an expression has to keep its type and value"
  exit 1
fi
# as with the floor above: what goes round today, with some room
if [ "$(count uncompiled)" -gt 5 ] || [ $(( $(count same) + $(count alike) )) -lt 210 ]; then
  echo "expected at least 210 terms to go round, and at most 5 not to compile"
  exit 1
fi
# what was written the second time has to agree with the model as well
lake exe difftest "$out/roundtrip.sexp" > "$out/roundtrip.check" || { cat "$out/roundtrip.check"; exit 1; }

echo "== generated terms (seed $seed)"
gcount() { grep -c "^($1 " "$out/generated.txt" || true; }
echo "  $(gcount agree) compile to the model's type and return the model's value"
echo "  $(gcount differ) do not"
echo "  $(gcount uncompiled) the compiler does not take"
echo "  $(gcount noway) have a part with no expression to read it as"
grep "^(differ \|^(uncompiled \|^(noway " "$out/generated.txt" || true
if [ "${generated_failed:-0}" -ne 0 ]; then
  # (a crash leaves the term it was on as the last line of the log)
  tail -3 "$out/generated.log"
fi
if [ "${generated_failed:-0}" -ne 0 ] || [ "$(gcount agree)" -ne "$generate" ]; then
  echo "every generated term has to compile and return the model's value (seed $seed)"
  exit 1
fi

echo "== known divergences"
lake exe difftest "$out/divergences.sexp" --expect-differ

echo "== instance members"
# each function the compiler wrote for a member of an instance it made, which
# the model's rules have to give the type the compiler gave it
lake exe difftest "$out/members.sexp" --min-agree 5000

echo "== instances chosen"
# each constraint a class was asked about while the tests ran, resolved again
# by the model's search from the class's table (the floor is as above)
lake exe difftest --resolutions "$out/resolutions.sexp" --known "$root/lean/difftest/resolutions-known.txt" \
  --min-agree 20000

echo "== type descriptions"
# what decode makes of the bytes encode wrote for a set of types, and of those
# bytes cut short and changed, a byte at a time and a length or a count at a
# time, against the model's reader (the floor is as above)
(cd "$out" && HOBBES_LEAN_TYPECODEC="$out/typecodec.txt" \
  "$build/hobbes-lean-export" --tests LeanTypeCodec > "$out/typecodec.log" 2>&1) ||
  { tail -5 "$out/typecodec.log"; exit 1; }
lake exe difftest --typecodec "$out/typecodec.txt" --min-agree 140000

echo "== storage files"
# what readFile makes of some storage files, and of those files cut short and
# changed, a byte at a time and a link of the page table or a length in a
# binding at a time, against the model's reader of a file's page table and
# bindings
(cd "$out" && HOBBES_LEAN_FREGION="$out/fregion.txt" \
  "$build/hobbes-lean-export" --tests LeanFRegion > "$out/fregion.log" 2>&1) ||
  { tail -5 "$out/fregion.log"; exit 1; }
lake exe difftest --fregion "$out/fregion.txt" --min-agree 23000

echo "== layouts"
# the size, the alignment and the offsets of the members of types made at
# random, and of some structs as C++ laid them out, which the model has to
# lay out the same way
(cd "$out" && HOBBES_LEAN_LAYOUT="$out/layout.txt" \
  "$build/hobbes-lean-export" --tests LeanLayout > "$out/layout.log" 2>&1) ||
  { tail -5 "$out/layout.log"; exit 1; }
lake exe difftest --layout "$out/layout.txt" --min-agree 4012

echo "== network requests"
# what scanRequestFrame makes of requests, of parts of them and of requests
# with a byte or a length changed, what the cursor of processNetREPLRequest
# reads from each of them, the room recvSized makes for a length it was told,
# and the sizes hog gives its buffer as it reads a frame; the model has to say
# the same of each
(cd "$out" && HOBBES_LEAN_NETFRAME="$out/netframe.txt" \
  "$build/hobbes-lean-export" --tests LeanNetFrame > "$out/netframe.log" 2>&1) ||
  { tail -5 "$out/netframe.log"; exit 1; }
lake exe difftest --netframe "$out/netframe.txt" --min-agree 85000

echo "== network handshakes"
# connections to listeners with no authenticator, with a shared secret and
# with an authenticator of the test's, each sent some bytes in some number of
# packets: the model has to send back the same answers, and serve, drop or
# keep waiting on the same connections with the same bytes left unread; and
# sessions opened with them by the client's half, which have to end for the
# client and for the listener as the model's exchange does
(cd "$out" && HOBBES_LEAN_NETHANDSHAKE="$out/nethandshake.txt" \
  "$build/hobbes-lean-export" --tests LeanNetHandshake > "$out/nethandshake.log" 2>&1) ||
  { tail -5 "$out/nethandshake.log"; exit 1; }
lake exe difftest --nethandshake "$out/nethandshake.txt" --min-agree 9000

echo "== protected records"
# streams of records, sealed by a sender's stream or wrong in some way,
# written into a socket a few bytes at a time and read from its other end
# between the writes: the model has to give the same bytes at each read, say
# "again" at the same reads, and fail at the same one
(cd "$out" && HOBBES_LEAN_NETRECORD="$out/netrecord.txt" \
  "$build/hobbes-lean-export" --tests LeanNetRecord > "$out/netrecord.log" 2>&1) ||
  { tail -5 "$out/netrecord.log"; exit 1; }
lake exe difftest --netrecord "$out/netrecord.txt" --min-agree 3000

echo "== matches"
# matches made at random, compiled and run: each run has to take the row the
# model says is the first that matches
(cd "$out" && HOBBES_LEAN_MATCH="$out/match.txt" \
  "$build/hobbes-lean-export" --tests LeanMatch > "$out/match.log" 2>&1) ||
  { tail -5 "$out/match.log"; exit 1; }
lake exe difftest --match "$out/match.txt" --min-agree 6400

echo "== regular expressions"
# matches whose rows are regular expressions made at random, compiled and run
# on texts: each run has to take the first row whose expression the model
# says the whole text matches
(cd "$out" && HOBBES_LEAN_REGEX="$out/regex.txt" \
  "$build/hobbes-lean-export" --tests LeanRegex > "$out/regex.log" 2>&1) ||
  { tail -5 "$out/regex.log"; exit 1; }
lake exe difftest --regex "$out/regex.txt" --min-agree 12000

echo "== range cuts"
# pairs of lists of ranges of bytes made at random, each cut by
# range_map::disjointRanges, and maps made by merging ranges with
# mergeRange: the model's cut has to give the same ranges, and its merges
# the same maps
(cd "$out" && HOBBES_LEAN_RANGECUT="$out/rangecut.txt" \
  "$build/hobbes-lean-export" --tests LeanRangeCut > "$out/rangecut.log" 2>&1) ||
  { tail -5 "$out/rangecut.log"; exit 1; }
lake exe difftest --rangecut "$out/rangecut.txt" --min-agree 30000

echo "== closures over joins by nothing"
# graphs of eps edges made at random, each closed by findEpsClosure: the
# model's walk has to stop within the turns it is allowed and give each
# state the same closure
(cd "$out" && HOBBES_LEAN_EPSWALK="$out/epswalk.txt" \
  "$build/hobbes-lean-export" --tests LeanEpsWalk > "$out/epswalk.log" 2>&1) ||
  { tail -5 "$out/epswalk.log"; exit 1; }
lake exe difftest --epswalk "$out/epswalk.txt" --min-agree 4000

echo "== automata as functions"
# tables of states made at random, and the tables the compiler makes of
# regular expressions made at random, each required to have its ranges in
# order and apart and to lead only to its own states, and made into the
# function a regular expression's automaton is compiled to, as an expression and as a call of
# runRegexDFA, and run on texts: the model's function of each kind has to
# give the same for each text
(cd "$out" && HOBBES_LEAN_DFAFN="$out/dfafn.txt" \
  "$build/hobbes-lean-export" --tests LeanDfaFn > "$out/dfafn.log" 2>&1) ||
  { tail -5 "$out/dfafn.log"; exit 1; }
cat "$out/dfafn.txt.compiler" >> "$out/dfafn.txt"
lake exe difftest --dfafn "$out/dfafn.txt" --min-agree 48000

echo "== types of prelude functions"
# each function of the prelude the model proves a type for, named at
# particular types: the compiler has to give it the type the theorem is about
lake exe difftest --preludetypes-list > "$out/preludetypes.in"
(cd "$out" && HOBBES_LEAN_PRELUDETYPES_IN="$out/preludetypes.in" HOBBES_LEAN_PRELUDETYPES="$out/preludetypes.txt" \
  "$build/hobbes-lean-export" --tests LeanPreludeTypes > "$out/preludetypes.log" 2>&1) ||
  { tail -5 "$out/preludetypes.log"; exit 1; }
lake exe difftest --preludetypes "$out/preludetypes.txt"

echo "== definitions marked SAFE"
# each definition of the boot scripts marked {-# SAFE name #-}, which option
# Safe does not look inside, whether a test calls it or not: the term of the
# definition at each type lean/difftest/safemarks.txt names it at, which the
# model has to type as the compiler does and Term.safeB to accept. The ones
# that are not confirmed have to be exactly those of
# lean/difftest/safemarks-unconfirmed.txt, which are printed
(cd "$out" && HOBBES_LEAN_SAFEMARKS_IN="$root/lean/difftest/safemarks.txt" HOBBES_LEAN_SAFEMARKS="$out/safemarks.sexp" \
  "$build/hobbes-lean-export" --tests LeanSafeMarks > "$out/safemarks.log" 2>&1) ||
  { tail -5 "$out/safemarks.log"; exit 1; }
# (the marks as the boot scripts have them, for the compiler's to be compared with)
for f in "$root"/lib/hobbes/boot/*.hob "$root"/bin/hog/boot/*.hob; do
  sed -n 's/^{-# *SAFE  *\([^ ]*\) *#-}.*$/(boot "\1" "'"$(basename "$f")"'")/p' "$f"
done >> "$out/safemarks.sexp"
lake exe difftest --safemarks "$out/safemarks.sexp" --unconfirmed "$root/lean/difftest/safemarks-unconfirmed.txt"

echo "== groups of regular expressions"
# regular expressions with named groups made at random, in the rows of
# matches run on texts, each compiled so that its table has an automaton of
# the expression reversed and again so that some do without one: every
# table has to be one the model's readers can read and hold the model's
# program of the expression, and the readers have to give for each text
# the positions the compiled code gave, which have to be those of the
# model's matcher that backtracks where the text matches, and cut out of
# the text what the compiled match bound each group to; and the backward
# pass over each table has to be exact for each text
(cd "$out" && HOBBES_LEAN_CAPTURE="$out/capture.txt" \
  "$build/hobbes-lean-export" --tests LeanCapture > "$out/capture.log" 2>&1) ||
  { tail -5 "$out/capture.log"; exit 1; }
lake exe difftest --capture "$out/capture.txt" --min-agree 14000

echo "== string literals"
# what str::unescape, str::trimq and hobbesStringLiteral make of strings that
# end in a backslash or part of the way through an escape, of every byte
# alone and after a backslash, and of strings made at random: the model's
# three functions have to give the same bytes
(cd "$out" && HOBBES_LEAN_STRLIT="$out/strlit.txt" \
  "$build/hobbes-lean-export" --tests LeanStrLit > "$out/strlit.log" 2>&1) ||
  { tail -5 "$out/strlit.log"; exit 1; }
lake exe difftest --strlit "$out/strlit.txt" --min-agree 30000

echo "== lengths before compressed bytes"
# what compressLength writes for a length and what uncompressLength makes of
# those bytes whole, cut short, changed and followed by others, and of
# buffers made at random: the model has to write and read the same
(cd "$out" && HOBBES_LEAN_UNCOMPRESSLEN="$out/uncompresslen.txt" \
  "$build/hobbes-lean-export" --tests LeanUncompressLen > "$out/uncompresslen.log" 2>&1) ||
  { tail -5 "$out/uncompresslen.log"; exit 1; }
lake exe difftest --uncompresslen "$out/uncompresslen.txt" --min-agree 25000

echo "== expressions on the wire"
# what decode makes of the bytes of some expressions, and of those bytes cut
# short and changed, a byte at a time and a length or a count at a time,
# against the model's reader (the floor is as above)
(cd "$out" && HOBBES_LEAN_EXPRCODEC="$out/exprcodec.txt" \
  "$build/hobbes-lean-export" --tests LeanExprCodec > "$out/exprcodec.log" 2>&1) ||
  { tail -5 "$out/exprcodec.log"; exit 1; }
lake exe difftest --exprcodec "$out/exprcodec.txt" --min-agree 45500

echo "== stored values"
# what the readers of a stored value, an array and a series map or refuse, in
# files the writers wrote and with one count, capacity or link changed at a
# time, against the model's readers (the floor is a little under what they
# agree on)
(cd "$out" && HOBBES_LEAN_FREGIONVALUES="$out/fregionvalues.txt" \
  "$build/hobbes-lean-export" --tests LeanFRegionValues > "$out/fregionvalues.log" 2>&1) ||
  { tail -5 "$out/fregionvalues.log"; exit 1; }
lake exe difftest --fregionvalues "$out/fregionvalues.txt" --min-agree 7400

echo "== compressed bytes"
# what uncompressBytes gives for what compressBytes made of some arrays:
# whole, under limits at and either side of the length, with the length
# changed, and with the compressed bytes cut short, changed and followed by
# others. The model, with zlib's answer for each as its inflate, has to give
# the same bytes
(cd "$out" && HOBBES_LEAN_UNCOMPRESS="$out/uncompress.txt" \
  "$build/hobbes-lean-export" --tests LeanUncompress > "$out/uncompress.log" 2>&1) ||
  { tail -5 "$out/uncompress.log"; exit 1; }
lake exe difftest --uncompress "$out/uncompress.txt" --min-agree 14000

echo "== replies read by a client"
# replies written by io<T>::write, their beginnings, and copies with a
# length, a count or a tag changed, read by a client that waits (read) and by
# one that reads what has arrived (accum), and replies to a definition: the
# model has to read the same value from each, leave the same bytes unread,
# give a string or an array the same size, and take the same number of calls
(cd "$out" && HOBBES_LEAN_NETREPLY="$out/netreply.txt" \
  "$build/hobbes-lean-export" --tests LeanNetReply > "$out/netreply.log" 2>&1) ||
  { tail -5 "$out/netreply.log"; exit 1; }
# (the model holds an array as a list, and reads one of a whole step of
# values that are sent as no bytes: that takes more stack than the default)
(ulimit -s 1048576 2>/dev/null || true
 lake exe difftest --netreply "$out/netreply.txt" --min-agree 10500)

echo "== hog statement types"
# types made by hand and at random (variants with one large constructor,
# arrays of what has no data, fixed-length arrays of great length, arrays
# nested about as deep as a description can be), each asked of
# checkStatementType, checkWireType, sizeOf and CompileCost, and sessions of
# them added up by CompileCost: the model has to say the same of each
(cd "$out" && HOBBES_LEAN_HOGWIRE="$out/hogwire.txt" \
  "$build/hobbes-lean-export" --tests LeanHogWire > "$out/hogwire.log" 2>&1) ||
  { tail -5 "$out/hogwire.log"; exit 1; }
lake exe difftest --hogwire "$out/hogwire.txt" --min-agree 4400

echo "== hog segments"
# sessions read by hog's receiver from a peer: descriptions and segments of
# gzip data, whole, cut short, with lengths changed, of several members and
# under limits they pass, and names of groups and statements: the model has to
# read the same statements and transactions from what zlib inflates each to
(cd "$out" && HOBBES_LEAN_HOGSEGMENT="$out/hogsegment.txt" \
  "$build/hobbes-lean-export" --tests LeanHogSegment > "$out/hogsegment.log" 2>&1) ||
  { tail -5 "$out/hogsegment.log"; exit 1; }
lake exe difftest --hogsegment "$out/hogsegment.txt" --min-agree 15000

echo "== web text"
# texts made by hand and at random (every byte, '%' at every place, long runs,
# paths of "..", "." and empty segments, names in every case of ".hxp") given
# to the text functions of hi's web server: urlDecode, htmlEncode, jsEscape,
# the split of a document, isWebEvalRequest, the path that is looked for,
# isHxpPath, the extension of a name and the expression a page is made
# into: the model has to give the same
(cd "$out" && HOBBES_LEAN_WWWTEXT="$out/wwwtext.txt" \
  "$build/hobbes-lean-export" --tests LeanWwwText > "$out/wwwtext.log" 2>&1) ||
  { tail -5 "$out/wwwtext.log"; exit 1; }
lake exe difftest --wwwtext "$out/wwwtext.txt" --min-agree 21000

echo "== http requests"
# requests sent to the HTTP server over loopback, a piece at a time: plain
# ones, and ones cut short, with names repeated and in mixed case, whitespace,
# bare line feeds, a Content-Length in many forms, bytes changed, and lines,
# headers and bodies at their limits: the model has to read the same pieces
# to the same end, and the same request where the handler got one
(cd "$out" && HOBBES_LEAN_HTTPREQUEST="$out/httprequest.txt" \
  "$build/hobbes-lean-export" --tests LeanHttpRequest > "$out/httprequest.log" 2>&1) ||
  { tail -5 "$out/httprequest.log"; exit 1; }
lake exe difftest --httprequest "$out/httprequest.txt" --min-agree 4400

echo "== compressed series coder"
# sequences of symbols (none, a few, every symbol, runs, long enough for the
# model of bytes to make its table again) written as batches of compressed
# series and read back, and read again with a bit flipped or the bits cut
# short: the model has to put the same bits, leave the same encoder state,
# and decode the same symbols from the same bits
(cd "$out" && HOBBES_LEAN_CSERIESCODER="$out/cseriescoder.txt" \
  "$build/hobbes-lean-export" --tests LeanCSeriesCoder > "$out/cseriescoder.log" 2>&1) ||
  { tail -5 "$out/cseriescoder.log"; exit 1; }
lake exe difftest --cseriescoder "$out/cseriescoder.txt" --min-agree 17000

echo "== compressed series bits"
# files with compressed series (of unit, bool, bytes and long, with a batch of
# two segments and series of several batches), whole, cut short, and with each
# word a reader follows changed (links to nothing, to themselves, to each
# other, past the end, unaligned and into pages that are not data; positions
# and counts of bits to nothing, to the most and past it; single bytes of
# nodes and batches): the model has
# to walk the same nodes, read the same bits up to the same limit, answer the
# same on array lengths and leave a writer the same, or refuse the same
(cd "$out" && HOBBES_LEAN_CSERIESBITS="$out/cseriesbits.txt" \
  "$build/hobbes-lean-export" --tests LeanCSeriesBits > "$out/cseriesbits.log" 2>&1) ||
  { tail -5 "$out/cseriesbits.log"; exit 1; }
lake exe difftest --cseriesbits "$out/cseriesbits.txt" --min-agree 9500

echo "== prelude equality"
# pairs of values of types made at random, compared with ===: the model has
# to call the same pairs equal
(cd "$out" && HOBBES_LEAN_PRELUDEEQ="$out/preludeeq.txt" \
  "$build/hobbes-lean-export" --tests LeanPreludeEq > "$out/preludeeq.log" 2>&1) ||
  { tail -5 "$out/preludeeq.log"; exit 1; }
lake exe difftest --preludeeq "$out/preludeeq.txt" --min-agree 6000

echo "== block codec"
# values of types made at random, written by compiled code and read back from
# what was written, and from that cut short, changed or added to: the model
# has to write the same bytes and read the same values
(cd "$out" && HOBBES_LEAN_BLOCKCODEC="$out/blockcodec.txt" \
  "$build/hobbes-lean-export" --tests LeanBlockCodec > "$out/blockcodec.log" 2>&1) ||
  { tail -5 "$out/blockcodec.log"; exit 1; }
lake exe difftest --blockcodec "$out/blockcodec.txt" --min-agree 10000

echo "== record and variant types taken apart"
# ConsRecord and ConsVariant constraints over small record, tuple and variant
# types made in every way, with tails that are the type's tail and tails that
# only look like it: the model's test has to accept the ones satisfied()
# accepts, give the same tail of each type, and lay out and make the same
# records
(cd "$out" && HOBBES_LEAN_CONSRECORD="$out/consrecord.txt" \
  "$build/hobbes-lean-export" --tests LeanConsRecord > "$out/consrecord.log" 2>&1) ||
  { tail -5 "$out/consrecord.log"; exit 1; }
lake exe difftest --consrecord "$out/consrecord.txt" --min-agree 51000
