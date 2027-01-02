// Safe mode: the name-based deny-list translateExprWithOpts(Safe) applies to
// what hi's unauthenticated net REPL and web server compile, and the session
// options that carry it into the modules those load.

#include <hobbes/hobbes.H>
#include "test.H"

#include <fstream>
#include <thread>
#include <sys/stat.h>
#include <unistd.h>

using namespace hobbes;
static cc& c() { static __thread cc* x = nullptr; if (x == nullptr) { x = new cc(); } return *x; }

// STRFR-433924: pexec/writefile/removefile/openfd/readfile (bin/hi/funcdefs.C)
// and linkTarget/slurpFile (bin/hi/www.C) are process/filesystem primitives
// that hi binds into the same compiler context its unauthenticated net REPL
// and web server share. translateExprWithOpts(Safe) is what makes hi's
// default-on 'option Safe' actually withhold them -- this check is purely
// name-based against the parsed AST (see makeSafe::with(const Var*)) so it
// applies whether or not the names are actually bound, exactly as they would
// be in an expression string arriving over the wire before any binding
// lookup happens.
static void expectSafeRejects(const std::string& fnName, const std::string& expr) {
  bool threw = false;
  try {
    hobbes::translateExprWithOpts(std::vector<std::string>{"Safe"}, c().readExpr(expr));
  } catch (std::exception& ex) {
    threw = true;
    EXPECT_TRUE(std::string(ex.what()).find(fnName) != std::string::npos);
  }
  EXPECT_TRUE(threw);
}

TEST(Safe, safeModeDeniesHiProcessAndFileSystemPrimitives) {
  expectSafeRejects("pexec",      "pexec(\"/bin/sh\")");
  expectSafeRejects("writefile",  "writefile(\"/tmp/x\", \"y\")");
  expectSafeRejects("removefile", "removefile(\"/tmp/x\")");
  expectSafeRejects("openfd",     "openfd(\"/tmp/x\", 0)");
  expectSafeRejects("readfile",   "readfile(\"/tmp/x\")");
  expectSafeRejects("fdReadLine", "fdReadLine(3)");
  expectSafeRejects("linkTarget", "linkTarget(\"/tmp/x\")");
  expectSafeRejects("slurpFile",  "slurpFile(\"/tmp/x\")");
  expectSafeRejects("runPath",    "runPath()");
}

// 'element' is not denied outright -- Safe rewrites it to elementM, which
// bounds the index. saelem and saacopy are the raw accessors that rewrite is
// built out of, and naming either one directly walks around the check:
// saelem indexes a fixed array with no bound, and saacopy copies a
// caller-chosen number of bytes *into* one. Both must be refused, or the
// rewrite of 'element' is decoration.
TEST(Safe, safeModeDeniesRawStaticArrayAccessors) {
  // as above, the rewrite is name-based over the parsed AST, so the operands
  // need not be bound -- and deliberately are not, since the obvious way to
  // make a fixed array (newPrim) is itself denied and would be what the
  // rejection named
  expectSafeRejects("saelem",  "saelem(xs, 100000L)");
  expectSafeRejects("saacopy", "saacopy(xs, ys, 100000L)");
  // the same raw accessor for the <std.string> Array instance (STRFR-434029)
  expectSafeRejects("stdstrelem", "stdstrelem(xs, 100000L)");
  expectSafeRejects("cstrelem", "cstrelem(xs, 100000L)");

  // and the one that makes the checked route lie: elementM bounds an index
  // against size(x), which for [a] is the length field this writes
  expectSafeRejects("unsafeSetLength", "unsafeSetLength(xs, 1000000L)");
}

TEST(Safe, safeModeStillAllowsCheckedArrayAccess) {
  // the bounds-checked route stays open: 'element' is rewritten to elementM
  // rather than refused, and 'salength' only reports a static length and
  // touches no memory
  // assert the rewrite actually happened rather than merely that nothing
  // threw -- "did not throw" would still hold if the element -> elementM
  // substitution were dropped, which is the regression worth catching
  auto e = hobbes::translateExprWithOpts(std::vector<std::string>{"Safe"},
                                         c().readExpr("element(xs, 1L)"));
  EXPECT_TRUE(hobbes::show(e).find("elementM") != std::string::npos);

  // salength only reports a static length and touches no memory, so it is
  // left alone entirely -- neither refused nor rewritten
  auto l = hobbes::translateExprWithOpts(std::vector<std::string>{"Safe"},
                                         c().readExpr("salength(xs)"));
  EXPECT_TRUE(hobbes::show(l).find("salength") != std::string::npos);

  // denying the raw accessors must not close the checked route for the
  // instances they back: indexing a <char> C string still rewrites to the
  // bounds-checked elementM (built on cstrelem), it is not refused along with
  // the raw accessor
  auto s = hobbes::translateExprWithOpts(std::vector<std::string>{"Safe"},
                                         c().readExpr("element(\"hello\", 1L)"));
  EXPECT_TRUE(hobbes::show(s).find("elementM") != std::string::npos);
}

// A match on text is compiled to loads of the text eight characters at a
// time, by 'packCArrLong'. That function was among the unsafe ones, so no
// program could match on text under Safe. It reads inside the array whatever
// it is given, and is allowed.
TEST(Safe, safeModeAllowsAMatchOnText) {
  const char* m = "match \"ab\" with | \"ab\" -> 1 | \"abcdefghijkl\" -> 2 | _ -> 0";
  auto e = hobbes::translateExprWithOpts(std::vector<std::string>{"Safe"}, c().readExpr(m));
  EXPECT_TRUE(e.get() != nullptr);
  EXPECT_EQ(c().compileFn<int()>(m)(), 1);

  // a load from before the text, at its end and past it reads nothing
  EXPECT_EQ(c().compileFn<long()>("packCArrLong(\"ab\", -1L)")(), 0L);
  EXPECT_EQ(c().compileFn<long()>("packCArrLong(\"ab\", -9223372036854775807L)")(), 0L);
  EXPECT_EQ(c().compileFn<long()>("packCArrLong(\"ab\", 2L)")(), 0L);
  EXPECT_EQ(c().compileFn<long()>("packCArrLong(\"ab\", 9223372036854775807L)")(), 0L);
  // and one inside it reads what is there, padded with zeros
  EXPECT_TRUE(c().compileFn<bool()>("packCArrLong(\"ab\", 0L) == packCArrLong(\"ab\\0\\0\", 0L)")());
  EXPECT_TRUE(c().compileFn<bool()>("packCArrLong(\"ab\", 1L) == packCArrLong(\"b\", 0L)")());
  EXPECT_TRUE(c().compileFn<bool()>("packCArrLong(\"abcdefghij\", 8L) == packCArrLong(\"ij\", 0L)")());
  EXPECT_TRUE(c().compileFn<bool()>("packCArrLong(\"ab\", 0L) != packCArrLong(\"ac\", 0L)")());
}

// The structured-storage entry points open a caller-named path just as
// writefile does -- writeFileRT is 'new writer(fname)' on whatever string it
// is given (db/bindings.C) -- and were the pair STRFR-433924's remediation
// review found still reachable after the other eight were denied. Verified
// before the fix: under default Safe,
//   let f = (writeFile("/tmp/x.db") :: (file _ {x:int})) in print(1)
// created the file.
TEST(Safe, safeModeDeniesStructuredFileOpen) {
  expectSafeRejects("writeFile", "writeFile(\"/tmp/x.db\")");
  expectSafeRejects("readFile",  "readFile(\"/tmp/x.db\")");

  // openfd's twin: denying one direction and not the other leaves the same
  // fd-guessing problem, and closefd(5) can shut a descriptor belonging to
  // someone else entirely
  expectSafeRejects("closefd", "closefd(5)");

  // and the dot-prefixed bridges those compile down to, which cannot be
  // parsed from source but can arrive in a serialized AST
  auto la = hobbes::LexicalAnnotation::null();
  for (const auto& n : {".writeFileRT", ".readFileRT"}) {
    EXPECT_EXCEPTION(hobbes::translateExprWithOpts(hobbes::str::strings("Safe"), hobbes::var(n, la)));
  }
}

// What compressed series are read and written with takes a file as a number that
// is used as the address of a C++ object, so 'ucSeqLength(4096L, 0L)' read
// memory at 4096.
TEST(Safe, safeModeDeniesWhatCompressedSeriesAreMadeOf) {
  expectSafeRejects("ucSeqLength",  "ucSeqLength(4096L, 0L)");
  expectSafeRejects("ucReaderMake", "ucReaderMake(4096L, 0L, 1L)");
  expectSafeRejects("ucWriterMake", "ucWriterMake(4096L, 0L, 1L, 1L)");
  expectSafeRejects("ddmMake",      "ddmMake(4096L, true, 0X01)");
  // (and what takes the values they return, by a class's method too)
  for (const char* n : {"ddmInit", "ddmDestroy", "ucReaderDestroy", "ucWriterDestroy", "ucWriterModelData", "ucAllocModel", "ucDeallocModel", "ucRead", "ucWrite"}) {
    expectSafeRejects(n, n);
  }
  // (nor by a name that a module gives it)
  hobbes::cc lc;
  hobbes::compile(&lc, lc.readModule("module seqLengthAlias where\nseqLengthAlias x = ucSeqLength(x, 0L)\n"));
  EXPECT_EXCEPTION_MSG(hobbes::translateExprWithOpts({"Safe"}, lc.readExpr("seqLengthAlias(4096L)")), std::exception, "seqLengthAlias");
}

// A descriptor is named by its number, so a program can name any the process has open.
TEST(Safe, safeModeDeniesDescriptorsByNumber) {
  expectSafeRejects("fdWriteChars", "fdWriteChars(5, \"x\")");
  expectSafeRejects("fdWriteBytes", "fdWriteBytes(5, 0xff)");
  expectSafeRejects("fdReadLong",   "fdReadLong(5)");
  expectSafeRejects("fdReadByte",   "fdReadByte(5)");
  // the class that they are the instances of reads and writes a descriptor too
  expectSafeRejects("writeTo",      "writeTo(5, \"x\")");
  expectSafeRejects("readFrom",     "readFrom(5)::[char]");
  expectSafeRejects("readFromInto", "readFromInto(5, {x=1})");
}

TEST(Safe, safeModeDeniesMemoryRegions) {
  expectSafeRejects("unsafeClearMemoryPool", "unsafeClearMemoryPool()");
  expectSafeRejects("unsafeSetRegion",       "unsafeSetRegion(0L)");
  expectSafeRejects("unsafeMakeMemRegion",   "unsafeMakeMemRegion(\"r\")");
  expectSafeRejects("unsafeAbortAtMemUsage", "unsafeAbortAtMemUsage(1L)");
  expectSafeRejects("malloc",                "malloc(8L, 8L)");
  expectSafeRejects("mallocz",               "mallocz(8L, 8L)");
}

TEST(Safe, safeModeStillAllowsOrdinaryExpressions) {
  // negative control: Safe mode's deny-list is name-specific, not a general
  // lockdown -- an unrelated expression must still translate and compile
  auto e = hobbes::translateExprWithOpts(std::vector<std::string>{"Safe"}, c().readExpr("1 + 2"));
  EXPECT_EQ(c().compileFn<int()>(e)(), 3);
}

// A module's definitions are translated with that module's own options, and a
// module almost never declares 'option Safe' of its own. So an application
// compiling expressions under Safe got no filtering at all on the modules it
// loaded (STRFR-434027), nor on the modules those imported (STRFR-434017,
// STRFR-434009) -- putting the work in a file was a way around the option the
// operator chose.
//
// The transitive-closure check already refused a *call* to such a definition
// from a Safe prompt, so this is the compile-time half of that: the definition
// is now refused where it is loaded rather than accepted and caught later.
TEST(Safe, safeModeAppliesToLoadedModules) {
  hobbes::cc lc;
  lc.setModuleOptions(std::vector<std::string>{"Safe"});

  // a module defining something in terms of a denied primitive is refused at
  // load, naming the primitive
  bool threw = false;
  try {
    hobbes::compile(&lc, lc.readModule("module m where\nsneak = \\x.pexec(\"/bin/sh\")\n"));
  } catch (std::exception& ex) {
    threw = true;
    EXPECT_TRUE(std::string(ex.what()).find("pexec") != std::string::npos);
  }
  EXPECT_TRUE(threw);

  // ... and an ordinary module still loads and is usable
  hobbes::compile(&lc, lc.readModule("module ok where\ndbl = \\x.x*2\n"));
  EXPECT_EQ(lc.compileFn<int()>("dbl(21)")(), 42);
}

// The case that depends on the seed being inside compile() rather than at the
// call site: import() re-enters compile() for each imported script, so a
// module that imports another cannot launder the denial through it
// (STRFR-434017, STRFR-434009). Seeding only the top-level module would pass
// the test above but fail this one.
TEST(Safe, safeModeFollowsImportsBetweenModules) {
  std::string dir = "/tmp/hobbes-safe-import." + hobbes::str::from(getpid());
  ::mkdir(dir.c_str(), 0700);
  { std::ofstream f((dir + "/inner.hob").c_str()); f << "sneakI = \\x.pexec(\"/bin/sh\")\n"; }
  { std::ofstream f((dir + "/outer.hob").c_str()); f << "import inner\nviaImport = \\x.sneakI(x)\n"; }

  hobbes::cc lc;
  lc.setModuleOptions(std::vector<std::string>{"Safe"});
  hobbes::pushModuleDir(dir);

  bool threw = false;
  try {
    hobbes::compile(&lc, lc.readModuleFile(dir + "/outer.hob"));
  } catch (std::exception& ex) {
    threw = true;
    EXPECT_TRUE(std::string(ex.what()).find("pexec") != std::string::npos);
  }
  EXPECT_TRUE(threw);

  ::unlink((dir + "/inner.hob").c_str());
  ::unlink((dir + "/outer.hob").c_str());
  ::rmdir(dir.c_str());
}

// Local variables are compiled under names of the compiler's own (see
// hideLocalNames in lang/expr.C), and that is done after this check: it reads
// a variable by the name it was written with, whatever binds it, and a
// definition that it refuses is printed as it was written. (A guard: these
// all held before any variable was renamed. The check goes by variable names
// only, so a method call 'x.pexec()' has always passed it, and still does.)
TEST(Safe, safeModeReadsVariablesAsWritten) {
  expectSafeRejects("pexec", "case v of |A:pexec = pexec + 1, B:x = x|");
  expectSafeRejects("pexec", "unpack pexec = v in pexec.0(pexec.1)");
  hobbes::translateExprWithOpts(std::vector<std::string>{"Safe"}, c().readExpr("case v of |A:x = x + 1, B:x = x|"));

  hobbes::cc lc;
  hobbes::compile(&lc, lc.readModule(
    "unsafeInc x = x + 1\n"
    "{-# UNSAFE unsafeInc #-}\n"
    "viaCase v = case v of |A:q = unsafeInc(q), B:x = x|\n"
    "argNamedUnsafe unsafeInc = unsafeInc + 1\n"
  ));
  for (const char* call : { "viaCase(|A=1|::|A:int,B:int|)", "argNamedUnsafe(1)" }) {
    bool threw = false;
    try {
      hobbes::translateExprWithOpts(std::vector<std::string>{"Safe"}, lc.readExpr(call));
    } catch (std::exception& ex) {
      threw = true;
      const std::string msg = ex.what();
      EXPECT_TRUE(msg.find("{unsafeInc}") != std::string::npos);
      EXPECT_TRUE(msg.find(".local") == std::string::npos);
      EXPECT_TRUE(msg.find("{A:q.unsafeInc(q), B:x.x}") != std::string::npos || msg.find("argNamedUnsafe unsafeInc = +(unsafeInc, 1)") != std::string::npos);
    }
    EXPECT_TRUE(threw);
  }
}

// A module cannot lift a Safe-mode denial for the process that loaded it: a
// file consisting of nothing but {-# SAFE pexec #-} used to do exactly that,
// because pragmas are applied after the definition loop so the module never
// had to name the primitive (STRFR-434028).
TEST(Safe, aSafePragmaCannotLiftADenialUnderSafe) {
  hobbes::cc lc;
  lc.setModuleOptions(std::vector<std::string>{"Safe"});
  bool threw = false;
  try {
    hobbes::compile(&lc, lc.readModule("module p where\n{-# SAFE pexec #-}\n"));
  } catch (std::exception& ex) {
    threw = true;
    EXPECT_TRUE(std::string(ex.what()).find("not allowed while") != std::string::npos);
  }
  EXPECT_TRUE(threw);

  // without Safe the pragma is still available, as it is for boot code
  hobbes::cc unsafeCC;
  hobbes::compile(&unsafeCC, unsafeCC.readModule("module p2 where\n{-# SAFE pexec #-}\n"));
}

TEST(Safe, moduleOptionsDefaultToNoneSoEmbeddersAreUnaffected) {
  // the library imposes no option set of its own: a cc that never calls
  // setModuleOptions compiles modules exactly as before. pexec is one of hi's
  // bindings and is not present in a bare cc, so the give-away is *which*
  // error comes back -- an unbound name rather than a Safe rejection, which
  // is refused by name before any binding lookup happens
  hobbes::cc lc;
  EXPECT_TRUE(lc.moduleOptions().empty());
  bool threw = false;
  try {
    hobbes::compile(&lc, lc.readModule("module u where\nsneak2 = \\x.pexec(\"/bin/sh\")\n"));
  } catch (std::exception& ex) {
    threw = true;
    EXPECT_TRUE(std::string(ex.what()).find("Undefined variable") != std::string::npos);
    EXPECT_TRUE(std::string(ex.what()).find("not allowed") == std::string::npos);
  }
  EXPECT_TRUE(threw);
}

// A variant is stored in place, and 'match' binds what it holds by reference
// where that is a record. Assigned over with another constructor, the storage
// holds a value of another type that the bound name still refers to as the
// first, so a number could be read as a pointer from code with no type error
// in it and nothing Safe denies by name (#866). Under Safe, a value with such
// a variant in it can't be assigned over.
TEST(Safe, safeModeDeniesAssigningOverAVariantOfReferences) {
  auto safe = [](const std::string& expr) {
    return hobbes::translateExprWithOpts(std::vector<std::string>{"Safe"}, c().readExpr(expr));
  };
  const std::string vty = "|n:long, s:{p:[int]}|";
  const std::string w   = "let w = {a=(|s={p=[n,2,3]}| :: " + vty + "), b=1} in ";

  // the case reported, and without the match that makes it one
  EXPECT_EXCEPTION(c().compileFn<long(int)>("n",
    safe(w + "(match w.a with | |s=q| -> do { w.a <- (|n=4096L| :: " + vty + "); return length(q.p) } | _ -> 0L)")));
  EXPECT_EXCEPTION(c().compileFn<int(int)>("n", safe(w + "do { w.a <- (|n=4096L| :: " + vty + "); return w.b }")));
  // ... inside what is assigned
  EXPECT_EXCEPTION(c().compileFn<int(int)>("n",
    safe("let o = {w={a=(|s={p=[n,2,3]}| :: " + vty + "), b=1}, c=2} in do { o.w <- {a=(|n=1L| :: " + vty + "), b=3}; return o.w.b }")));

  // ... where the record is a function's argument, and its type is not on the target to read
  EXPECT_EXCEPTION(c().compileFn<long()>(
    safe("(\\w.match w.a with | |s=q| -> do { w.a <- |n=4096L|; return length(q.p) } | _ -> 0L)({a=(|s={p=[1,2,3]}| :: " + vty + "), b=1})")));
  EXPECT_EXCEPTION(c().compileFn<int(int)>("n", safe(w + "let f = (\\r v. r.a <- v) in do { f(w, |n=4096L|); return w.b }")));
  // ... what is as much a variant for being written 'maybe'
  EXPECT_EXCEPTION(c().compileFn<int()>(safe("let m = {a=just((1,2)), b=1} in do { m.a <- nothing; return m.b }")));
  // ... and through the functions that assign to each member of a record they are given
  EXPECT_EXCEPTION(safe(w + "convertInto({a=(|n=4096L| :: " + vty + "), b=1}, w)"));
  EXPECT_EXCEPTION(safe(w + "selectInto({a=(|n=4096L| :: " + vty + ")}, w)"));
  EXPECT_EQ(c().compileFn<long()>(safe("(convert({a=1, b=2}) :: {a:long, b:long}).b"))(), 2L);
  EXPECT_EQ(c().compileFn<int()>(safe("let r = {a=1, b=2} in do { (\\x v. x.b <- v)(r, 3); return r.b }"))(), 3);

  // what the variant holds by value is no such reference, and neither is a member that isn't the variant
  EXPECT_EQ(c().compileFn<int(int)>("n", safe(w + "do { w.b <- n + 1; return w.b }"))(1), 2);
  EXPECT_EQ(c().compileFn<long(long)>("n",
    safe("let w = {a=(|n=n| :: |n:long, d:double, u:()|), b=1} in do { w.a <- (|d=2.0| :: |n:long, d:double, u:()|); w.a <- (|n=7L| :: |n:long, d:double, u:()|); return (match w.a with | |n=x| -> x | _ -> 0L) }"))(1L), 7L);
  EXPECT_EQ(c().compileFn<long(int)>("n",
    safe("let w = {a=[n,2,3], b=1} in do { w.a <- [4,5]; return length(w.a) }"))(1), 2L);

  // with Safe off it is allowed, as it was
  EXPECT_EQ(c().compileFn<int(int)>("n", w + "do { w.a <- (|n=4096L| :: " + vty + "); return w.b }")(1), 1);
}

// A pair of a pointer and a length is an array of that many characters, and
// the length is whatever the pair says. A program under Safe can write such a
// pair around a pointer it has been given, so under Safe the pair is not an
// array: a std::string_view, which a program cannot make, is the pointer and
// length to hand over there.
TEST(Safe, safeModeHasNoArrayOfAPointerAndALength) {
  char buf[8] = "abc";
  std::string_view sv(buf, 3);

  hobbes::cc lc;
  using PF = long (*)(const char*);
  using VF = long (*)(const std::string_view*);

  // without Safe, as before
  EXPECT_TRUE(lc.trustPointerLengthPairs());
  EXPECT_EQ(lc.compileFn<PF>("s", "size((s, 3L))")(buf), 3L);

  lc.setModuleOptions(std::vector<std::string>{"Safe"});
  EXPECT_TRUE(!lc.trustPointerLengthPairs());
  EXPECT_EXCEPTION(lc.compileFn<PF>("s", "size((s, 3L))"));
  EXPECT_EXCEPTION(lc.compileFn<PF>("s", "size((3L, s))"));
  EXPECT_EXCEPTION(lc.compileFn<char (*)(const char*)>("s", "elementM((s, 3L), 0L)"));
  // nor through a function that takes any array
  EXPECT_EXCEPTION(lc.compileFn<PF>("s", "size(map(id, (s, 3L)))"));
  EXPECT_EXCEPTION(lc.compileFn<PF>("s", "size((s, 3L)[0:])"));

  // the other arrays are still arrays
  EXPECT_EQ(lc.compileFn<PF>("s", "size(s)")(buf), 3L);
  EXPECT_EQ(lc.compileFn<VF>("v", "size(v)")(&sv), 3L);
  EXPECT_TRUE(lc.compileFn<bool (*)(const std::string_view*)>("v", "v[0:] == \"abc\"")(&sv));

  // a module that asks for Safe itself is compiled the same way, and the
  // compiler is as it was afterwards
  hobbes::cc mc;
  bool threw = false;
  try {
    hobbes::compile(&mc, mc.readModule("option Safe\nmodule m where\nlen :: <char> -> long\nlen s = size((s, 3L))\n"));
  } catch (std::exception&) {
    threw = true;
  }
  EXPECT_TRUE(threw);
  EXPECT_TRUE(mc.trustPointerLengthPairs());
  EXPECT_EQ(mc.compileFn<PF>("s", "size((s, 3L))")(buf), 3L);

  // the functions the pair's instances read through are not to be named either
  expectSafeRejects("newArrayZ", "newArrayZ(8L) :: [long]");
  expectSafeRejects("cptrrefby", "cptrrefby(s, 100000L)");
  expectSafeRejects("cptrelem",  "cptrelem(s, 100000L, 50000L)");
}

// Five functions of the prelude that allocate an array and fill it through a
// helper Safe refuses by name. Each is proved, in the Lean model of the term
// the compiler makes of it, to write every cell it returns and to stay inside
// its arrays (lean/README.md), and so is marked SAFE: code under Safe may
// call them, though not the helpers.
TEST(Safe, FunctionsProvedToFillTheirArraysAreAccepted) {
  auto run = [](const std::string& expr) {
    return c().compileFn<bool()>(
      hobbes::translateExprWithOpts(std::vector<std::string>{"Safe"}, c().readExpr(expr)))();
  };
  EXPECT_TRUE(run("bvLength(newBitvec(12L)) == 12L"));
  EXPECT_TRUE(run("selectRange([1L,2L,3L,4L,5L], 1L, 4L) == [2L,3L,4L]"));
  EXPECT_TRUE(run("selectRange([1L,2L,3L], -5L, 50L) == [1L,2L,3L]"));
  EXPECT_TRUE(run("mapRange(\\x.x*2L, 1L, 3L, [1L,2L,3L,4L]) == [4L,6L]"));
  EXPECT_TRUE(run("takeS(3, iterateS(1L, \\x.x+1L)) == [1L,2L,3L]"));
  EXPECT_TRUE(run("selectKeysFrom([(1L,10L),(2L,20L),(3L,30L)], [0L,2L,3L], 1L) == (3L, [(2L,20L),(3L,30L)])"));

  // the loops they run are still refused
  expectSafeRejects("selectRStep",   "selectRStep([1L], [1L], 0L, 0L, 1L)");
  expectSafeRejects("selectKeyStep", "selectKeyStep([(1L,1L)], 0L, [1L], 0L, [(1L,1L)], 0L)");
  expectSafeRejects("amapRange",     "amapRange(\\x.x, [1L], 0L, 1L, [1L], 0L)");
  expectSafeRejects("takeSInto",     "takeSInto(1, iterateS(1L, \\x.x+1L), [1L], 0L)");
  expectSafeRejects("bvInit",        "bvInit([0X00], 0L, 0X00)");
}

// An array can be written to under Safe. Reading 'xs[i]' there gives an
// optional value, which is nothing to assign to, and the place assigned was
// translated as a read: 'xs[i] <- v' did not type. The place is now kept an
// index, the one the compiler checks against the array's length.
TEST(Safe, AnArrayElementCanBeAssigned) {
  auto safe = [](const std::string& expr) {
    return hobbes::translateExprWithOpts(std::vector<std::string>{"Safe"}, c().readExpr(expr));
  };
  auto run = [&](const std::string& expr) { return c().compileFn<bool()>(safe(expr))(); };

  EXPECT_TRUE(run("do { xs = [1,2,3]; xs[1] <- 7; return xs == [1,7,3] }"));
  // an index worked out from something
  EXPECT_TRUE(run("do { xs = [1L,2L,3L]; xs[size(xs) - 1L] <- 9L; return xs == [1L,2L,9L] }"));
  // a member of a record in an array, and an element of an array in an array
  EXPECT_TRUE(run("do { rs = [{a=1,b=2L},{a=3,b=4L}]; rs[1].a <- 5; return rs == [{a=1,b=2L},{a=5,b=4L}] }"));
  EXPECT_TRUE(run("do { xss = [[1,2],[3,4]]; xss[1][0] <- 8; return xss == [[1,2],[8,4]] }"));
  // a read is still optional: the element has to be taken out of it
  EXPECT_TRUE(run("do { xs = [1,2,3]; xs[0] <- (case xs[2] of |0:_ = 0, 1:x = x|); return xs == [3,2,3] }"));
  EXPECT_EXCEPTION(c().compileFn<bool()>(safe("do { xs = [1,2,3]; xs[0] <- xs[2]; return true }")));

  // what cannot be assigned over under Safe cannot be as an element either:
  // a variant that holds a record in place (doc/en/security.rst)
  EXPECT_EXCEPTION(c().compileFn<bool()>(safe(
    "do { xs = [|s={p=\"ab\"}|, |n=1L|] :: [|s:{p:[char]},n:long|]; xs[0] <- |n=4096L|; return true }")));

#if !defined(__APPLE__)
  // outside the array the write stops with an error and writes nothing
  // (not on macOS: the error is thrown through compiled code, see Arrays.C)
  EXPECT_EXCEPTION(run("do { xs = [1,2,3]; xs[3] <- 7; return true }"));
  EXPECT_EXCEPTION(run("do { xs = [1,2,3]; xs[0-1] <- 7; return true }"));
  EXPECT_EXCEPTION(run("do { xss = [[1,2],[3,4]]; xss[2][0] <- 8; return true }"));
#endif
}

// A compiler can be told not to compare indexes with lengths
// (cc::checkArrayBounds). Under Safe the place assigned to is compared anyway,
// as an index that is read is.
TEST(Safe, AnAssignedElementIsCheckedWhateverTheCompilerWasTold) {
  cc u;
  u.checkArrayBounds(false);
  auto run = [&u](const std::string& expr) {
    return u.compileFn<bool()>(hobbes::translateExprWithOpts(std::vector<std::string>{"Safe"}, u.readExpr(expr)))();
  };

  EXPECT_TRUE(run("do { xs = [1,2,3]; xs[2] <- 7; return xs == [1,2,7] }"));
  EXPECT_TRUE(run("do { rs = [{a=1,b=2L},{a=3,b=4L}]; rs[1].a <- 5; return rs == [{a=1,b=2L},{a=5,b=4L}] }"));
  EXPECT_TRUE(run("do { xss = [[1,2],[3,4]]; xss[1][0] <- 8; return xss == [[1,2],[8,4]] }"));

#if !defined(__APPLE__)
  // (not on macOS: the error is thrown through compiled code, see Arrays.C)
  EXPECT_EXCEPTION(run("do { xs = [1,2,3]; xs[3] <- 7; return true }"));
  EXPECT_EXCEPTION(run("do { xs = [1,2,3]; xs[0-1] <- 7; return true }"));
  // every index on the way to the place, not only the last
  EXPECT_EXCEPTION(run("do { rs = [{a=1,b=2L},{a=3,b=4L}]; rs[2].a <- 5; return true }"));
  EXPECT_EXCEPTION(run("do { xss = [[1,2],[3,4]]; xss[2][0] <- 8; return true }"));
  EXPECT_EXCEPTION(run("do { xss = [[1,2],[3,4]]; xss[1][2] <- 8; return true }"));
#endif
  EXPECT_FALSE(u.checkArrayBounds());
}

// The functions of the boot scripts compare their indexes whatever the
// compiler was told: the ones of one type are compiled when the compiler is
// made, and the ones that are compiled for each type they are used at are
// compiled with the comparison on. So index comparisons under Safe do not
// depend on the compiler's setting, in what is written under it or in what
// that calls.
TEST(Safe, WhatSafeCodeCallsComparesIndexesWhateverTheCompilerWasTold) {
  cc u;
  u.checkArrayBounds(false);
  auto safe = [&u](const std::string& expr) {
    return u.compileFn<long()>(hobbes::translateExprWithOpts(std::vector<std::string>{"Safe"}, u.readExpr(expr)));
  };

  // in range, they answer as they do anywhere
  EXPECT_EQ(safe("sum(select([10L,20L,30L], [0L,2L]))")(), 40L);
  EXPECT_EQ(safe("length(selectB([10,20,30], whereP(\\x.true, [1..3])))")(), 3L);
  EXPECT_EQ(safe("sum(mapRange(\\x.x, 1L, 3L, [10L,20L,30L]))")(), 50L);
  EXPECT_EQ(safe("bvLength(convert(0x0305) :: bitvec)")(), 3L);

  // a match on a string reads it through functions of the boot scripts, and a
  // shorter string than the pattern is no match
  EXPECT_EQ(safe("match \"ab\" with | \"abc\" -> 1L | \"ab\" -> 2L | _ -> 0L")(), 2L);
  EXPECT_EQ(safe("match \"a\" with | \"abcdefghijklmnopq\" -> 1L | _ -> 0L")(), 0L);

  // (each is compiled first, so that only running it can be what throws)
  auto selected   = safe("sum(select([10L,20L,30L], [3L]))");
  auto selectedFar = safe("length(select([10S,20S,30S], [1000L]))");
  auto selectedNeg = safe("length(select(\"abc\", [0L-1L]))");
  auto bits       = safe("length(selectB([10,20,30], whereP(\\x.true, [1..40])))");
  auto bitsShort  = safe("length(selectB([10S,20S,30S], whereP(\\x.true, [1..40])))");
  auto ranged     = safe("length(mapRange(\\x.x, 0L-5L, 2L, [1.5,2.5,3.5]))");

  // a type that code written without Safe used first, in this compiler and
  // with the comparison off: it is the same function that both call
  EXPECT_EQ(u.compileFn<long()>("length(select([1.5f,2.5f], [1L]))")(), 1L);
  auto usedBefore = safe("length(select([1.5f,2.5f], [2L]))");

  // and one first used while the compiler was set to compare, and then not
  cc t;
  EXPECT_EQ(t.compileFn<long()>("length(select([1,2], [1L]))")(), 1L);
  t.checkArrayBounds(false);
  EXPECT_EQ(t.compileFn<long()>("length(select([1L,2L], [1L]))")(), 1L);
  t.checkArrayBounds(true);
  t.checkArrayBounds(false);
  auto toggledInt  = t.compileFn<long()>(hobbes::translateExprWithOpts(std::vector<std::string>{"Safe"}, t.readExpr("length(select([1,2], [2L]))")));
  auto toggledLong = t.compileFn<long()>(hobbes::translateExprWithOpts(std::vector<std::string>{"Safe"}, t.readExpr("length(select([1L,2L], [2L]))")));

#if !defined(__APPLE__)
  // (not on macOS: the error is thrown through compiled code, see Arrays.C)
  EXPECT_EXCEPTION_MSG(selected(), std::exception, "Array index out of range");
  EXPECT_EXCEPTION_MSG(selectedFar(), std::exception, "Array index out of range");
  EXPECT_EXCEPTION_MSG(selectedNeg(), std::exception, "Array index out of range");
  EXPECT_EXCEPTION_MSG(bits(), std::exception, "Array index out of range");
  EXPECT_EXCEPTION_MSG(bitsShort(), std::exception, "Array index out of range");
  EXPECT_EXCEPTION_MSG(ranged(), std::exception, "Array index out of range");
  EXPECT_EXCEPTION_MSG(usedBefore(), std::exception, "Array index out of range");
  EXPECT_EXCEPTION_MSG(toggledInt(), std::exception, "Array index out of range");
  EXPECT_EXCEPTION_MSG(toggledLong(), std::exception, "Array index out of range");

  // the same functions called from code written without Safe
  EXPECT_EXCEPTION_MSG(u.compileFn<long()>("sum(select([10L,20L,30L], [3L]))")(), std::exception, "Array index out of range");
#endif

  // the setting is the host's still, for what it compiles itself
  EXPECT_FALSE(u.checkArrayBounds());
  EXPECT_FALSE(t.checkArrayBounds());
  EXPECT_FALSE(u.definedWithoutIndexChecks("select"));
  u.define("uncomparedThird", "(\\xs.xs[2L]) :: [long] -> long");
  EXPECT_TRUE(u.definedWithoutIndexChecks("uncomparedThird"));
  EXPECT_FALSE(u.definedWithoutIndexChecks("bvLength"));
}

// How many digits of a float are shown is one setting for the whole process, in
// a record that can be written to.
TEST(Safe, safeModeCannotSetHowFloatsAreShown) {
  hobbes::cc lc;
  const std::vector<std::string> safe = {"Safe"};
  const auto shown = [&](const std::string& e, const std::vector<std::string>& opts) {
    const std::string r = makeStdString(lc.compileFn<const array<char>*()>(hobbes::translateExprWithOpts(opts, lc.readExpr(e)))());
    resetMemoryPool();
    return r;
  };

  const std::vector<std::string> writes = {
    "do { floatFormatConfig.floatPrecision <- 3; }",
    "do { floatFormatConfig.doublePrecision <- 3; }",
    "let c = floatFormatConfig in do { c.doublePrecision <- 3; }",
    "(\\c.do { c.floatPrecision <- 3; })(floatFormatConfig)",
  };
  for (const auto& w : writes) {
    EXPECT_EXCEPTION_MSG(hobbes::translateExprWithOpts(safe, lc.readExpr(w)), std::exception, "floatFormatConfig");
  }
  // (nor on a thread that has made no compiler)
  bool refused = false;
  std::thread([&]() {
    try {
      hobbes::translateExprWithOpts(safe, lc.readExpr(writes[0]));
    } catch (std::exception&) {
      refused = true;
    }
  }).join();
  EXPECT_TRUE(refused);
  // (nor by a name that a module gives it)
  hobbes::compile(&lc, lc.readModule("module precisionAlias where\nprecisionAlias = \\_.floatFormatConfig\n"));
  EXPECT_EXCEPTION_MSG(hobbes::translateExprWithOpts(safe, lc.readExpr("do { precisionAlias(()).floatPrecision <- 3; }")), std::exception, "precisionAlias");

  // showing them is as before
  EXPECT_EQ(shown("show(1.5)", safe), std::string("1.5"));
  EXPECT_EQ(shown("show(1.5f)", safe), std::string("1.5f"));
  EXPECT_EQ(shown("show({x=1.5, y=2.5f})", safe), std::string("{x=1.5, y=2.5f}"));
  EXPECT_EQ(shown("show([1.5, 2.5])", safe), std::string("[1.5, 2.5]"));
  EXPECT_TRUE(static_cast<bool>(lc.compileFn<void()>(hobbes::translateExprWithOpts(safe, lc.readExpr("print(1.5)")))));

  // and so is setting it without Safe, to no more than 64 digits
  const auto set = [&](const std::string& p) {
    lc.compileFn<void()>("do { floatFormatConfig.floatPrecision <- " + p + "; floatFormatConfig.doublePrecision <- " + p + "; }")();
  };
  set("3");
  EXPECT_EQ(shown("show(1.23456)", safe), std::string("1.235"));
  EXPECT_EQ(shown("show(1.23456f)", safe), std::string("1.23f"));
  set("64");
  const std::string d64 = shown("show(0.1)", {}), f64 = shown("show(0.1f)", {});
  EXPECT_EQ(d64.size(), size_t(66)); // "0." and 64 digits
  for (const std::string& p : {std::string("65"), std::string("2147483647")}) {
    set(p);
    EXPECT_EQ(shown("show(0.1)", {}), d64);
    EXPECT_EQ(shown("show(0.1f)", {}), f64);
  }
  set("-1");
  EXPECT_EQ(shown("show(1.5)", {}), std::string("1.5"));
}

// The members of a named type whose values hold addresses or counts (a lifted
// std::vector, a stored array of a fixed capacity, a legacy stored array) take
// those as they find them, so such a value has to come from the host or from
// a file: code under Safe has no conversion that makes one out of its
// representation. A named type with no such members, as bitvec is, converts.
TEST(Safe, safeModeHasNoConversionIntoANamedTypeThatHoldsAddresses) {
  const auto safe = [](const std::string& expr) {
    return hobbes::translateExprWithOpts(std::vector<std::string>{"Safe"}, c().readExpr(expr));
  };
  const std::string zeros = "fmap(\\i.0X00, fixedRange::[:long|24:])";

  EXPECT_EXCEPTION(c().compileFn<long()>(safe("size(convert(" + zeros + ") :: (vector int 4 24))")));
  EXPECT_EXCEPTION(c().compileFn<long()>(safe("size(cast(" + zeros + ") :: (vector int 4 24))")));
  EXPECT_EXCEPTION(c().compileFn<long()>(safe("size(convert({avail=2L, buffer=fmap(\\i.7, fixedRange::[:long|4:])}) :: (carray int 4))")));
  EXPECT_EXCEPTION(c().compileFn<long()>(safe("size(convert([1,2,3]) :: (darray int))")));

  EXPECT_EQ(c().compileFn<long()>(safe("bvLength(convert(0x0305) :: bitvec)"))(), 3L);
}
