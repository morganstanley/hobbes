
#include <hobbes/hobbes.H>
#include "test.H"
#include <fstream>
#include <limits>
#include <stdexcept>
#include <thread>
#include <sys/stat.h>
#include <unistd.h>

using namespace hobbes;
static cc& c() { static __thread cc* x = nullptr; if (x == nullptr) { x = new cc(); } return *x; }

TEST(Definitions, Basic) {
  c().define("defInt",      "42");
  c().define("defArray",    "[0, 42, 9, 100]");
  c().define("defStrArray", "[\"jimmy\", \"chicken\", \"hamburger\"]");
  c().define("defRecord",   "{x=9,y=\"foobar\",z=42.0}");
  c().define("factorial",   "(\\x.if (x == 0) then 1 else (x * factorial(x - 1))) :: int->int");

  c().define("a000", "123");
  c().define("b000", "456");
  c().define("c000", "{abc=a000, def=b000}");

  EXPECT_TRUE(c().compileFn<bool()>("c000.abc == 123")());

  EXPECT_EQ(c().compileFn<int()>("defInt")(), 42);
  EXPECT_EQ(c().compileFn<size_t()>("length(defStrArray)")(), size_t(3));
  EXPECT_EQ(c().compileFn<int()>("defArray[1]")(), 42);
  EXPECT_TRUE(c().compileFn<bool()>("defStrArray[1] == \"chicken\"")());
  EXPECT_TRUE(c().compileFn<bool()>("defRecord.z >= 41.9999 and defRecord.z <= 42.0001")());
  EXPECT_TRUE(c().compileFn<bool()>("factorial(10) == 3628800")());
}

// a definition whose value doesn't fit in the rest of the current page of global
// data lands in the storage made for it, and not on the cell that refers to it
namespace {
struct LargeOpaque { char pad[100000]; long n; };
LargeOpaque largeOpaque;
LargeOpaque* getLargeOpaque() { return &largeOpaque; }
long largeOpaqueN(const LargeOpaque* o) { return o->n; }
}

TEST(Definitions, ValuesLargerThanAPageOfGlobalData) {
  const std::string rec = "do { r = newPrimZ()::{a:[:byte|100000:], b:long}; r.b <- 42L; return r }";
  {
    cc x;
    x.define("big", rec);
    EXPECT_EQ(x.compileFn<long()>("big.b")(), 42L);
  }
  {
    cc x;
    x.define("big", "|r=" + rec + "|::|r:{a:[:byte|100000:], b:long}, u|");
    EXPECT_EQ(x.compileFn<long()>("case big of |r:r=r.b, u=0L|")(), 42L);
  }
  {
    cc x;
    x.define("big", "do { a = newPrimZ()::[:long|20000:]; saelem(a, 19999L) <- 42L; return a }");
    EXPECT_EQ(x.compileFn<long()>("saelem(big, 19999L)")(), 42L);
  }
  {
    // (an in-place C++ object is a large type too, but has no pointer representation)
    const MonoTypePtr ty = OpaquePtr::make("LargeOpaque", sizeof(LargeOpaque), true);
    cc x;
    x.bindExternFunction("getLargeOpaque", functy(MonoTypes(), ty), rcast<void*>(&getLargeOpaque));
    x.bindExternFunction("largeOpaqueN", functy(list(ty), primty("long")), rcast<void*>(&largeOpaqueN));
    largeOpaque.n = 42;
    x.define("big", "getLargeOpaque()");
    largeOpaque.n = 0;
    EXPECT_EQ(x.compileFn<long()>("largeOpaqueN(big)")(), 42L);
  }
}

// whatever a global's value refers to has to live in the region for globals,
// since the scratch region is rewound right after the definition has run
namespace {
struct NamedOpaque { const array<char>* name; };
NamedOpaque* makeNamedOpaque() { return make<NamedOpaque>(NamedOpaque{makeString("jimmy")}); }
const array<char>* namedOpaqueName(const NamedOpaque* o) { return o->name; }
}

TEST(Definitions, ValuesOutliveTheScratchRegion) {
  cc x;
  const MonoTypePtr ty = OpaquePtr::make("NamedOpaque", sizeof(NamedOpaque), true);
  x.bindExternFunction("makeNamedOpaque", functy(MonoTypes(), ty), rcast<void*>(&makeNamedOpaque));
  x.bindExternFunction("namedOpaqueName", functy(list(ty), arrayty(primty("char"))), rcast<void*>(&namedOpaqueName));
  compile(&x, x.readModule("type clos a = exists E.(((E,a)->a)*E)\ndata named a = exists E.(((E,a)->a)*E)"));

  x.define("closure",      "(\\x.\\y.x+y)(10)::(clos int)");
  x.define("namedClosure", "unsafeCast((\\x.\\y.x+y)(20)::(clos int))::(named int)");
  x.define("appliedArray", "unsafeCast(repeat(7, 3L))::([] int)");
  x.define("appliedList",  "unsafeCast(cons(length(repeat(7, 3L)), nil()))::(list long)");
  x.define("opaque",       "makeNamedOpaque()");

  // (this allocation reuses the scratch memory that the definitions above ran in)
  EXPECT_EQ(x.compileFn<long()>("length(repeat(0L, 100L))")(), 100L);

  EXPECT_EQ(x.compileFn<int()>("apply(closure, 5)")(), 15);
  EXPECT_EQ(x.compileFn<int()>("apply(unsafeCast(namedClosure)::(clos int), 5)")(), 25);
  EXPECT_TRUE(x.compileFn<bool()>("(unsafeCast(appliedArray)::[int]) == [7, 7, 7]")());
  EXPECT_TRUE(x.compileFn<bool()>("toArray(unsafeCast(appliedList)::^x.(()+(long*x))) == [3L]")());
  EXPECT_TRUE(x.compileFn<bool()>("namedOpaqueName(opaque) == \"jimmy\"")());

#if !defined(__APPLE__)
  // when an initializer throws, the thread must not be left in the region for
  // globals: the next reset it makes would release every one of them
  // (not on macOS, see Arrays/newArrayRefusesALengthItCannotAllocate)
  const size_t before = setThreadRegion(0);
  EXPECT_EXCEPTION_MSG(x.define("refused", "(\\x.\\y.x+y)(size(newArray(-1L)::[int]))::(clos long)"), std::runtime_error, "negative length");
  EXPECT_EQ(setThreadRegion(before), static_cast<size_t>(0));
#endif
}

TEST(Definitions, Arrays) {
  c().define("gaps0", "[(1,2), (3,4)]");
  EXPECT_TRUE(c().compileFn<bool()>("sum([x+y | (x,y) <- gaps0]) == 10")());
}

TEST(Definitions, RecType) {
  c().define("junroll", "unroll :: (^x.(()+(a*x))) -> (()+(a*^x.(()+(a*x))))");

  EXPECT_TRUE(c().compileFn<bool()>("show(junroll(cons(1,nil()))) == \"|1=(1, [])|\"")());
  EXPECT_TRUE(c().compileFn<bool()>("show(junroll(cons(1L,nil()))) == \"|1=(1, [])|\"")());

  c().define("llen", "(\\xs.case unroll(xs) of |0:_=0L, 1:p=1+llen(p.1)|) :: (^x.(()+(a*x))) -> long");

  EXPECT_TRUE(c().compileFn<bool()>("llen(cons(1,nil())) == 1L")());
  EXPECT_TRUE(c().compileFn<bool()>("llen(cons('c',nil())) == 1L")());
  EXPECT_TRUE(c().compileFn<bool()>("llen(cons(0xdeadbeef,nil())) == 1L")());
  EXPECT_TRUE(c().compileFn<bool()>("llen(cons(0Xde,nil())) == 1L")());
  EXPECT_TRUE(c().compileFn<bool()>("llen(cons(9L,nil())) == 1L")());
  EXPECT_TRUE(c().compileFn<bool()>("llen(cons(9S,nil())) == 1L")());
}

TEST(Definitions, FuncAliases) {
  c().define("f1", "(\\(). 42)::()->int");
  c().define("f2", "f1");
  EXPECT_EQ(c().compileFn<int()>("f2()")(), 42)
}

// an unsigned short is a hobbes short, and only the C++ function says which
static int faWidenUShort(unsigned short x) { return x; }

// A name defined as another function is still that function after a later definition has been
// evaluated. (It was kept as the function in the module it was defined in, which is gone by then.)
TEST(Definitions, FuncAliasesOutliveLaterDefinitions) {
  c().bind("faWidenUShort", &faWidenUShort);
  c().define("faWiden", "faWidenUShort");
  c().define("faInc",    "(\\x.x+1)::int->int");
  c().define("faAlias",  "faInc");
  c().define("faAdd",    "iadd");
  c().define("faMade",   "1+length([1,2])");
  c().define("faRec",    "{a=1, b=2}");
  c().define("faRecToo", "faRec");
  c().define("faAgain",  "faAlias");
  c().define("faIn",     "{f=faAlias, r=faRecToo}");

  EXPECT_EQ(c().compileFn<int()>("faAlias(3)")(), 4);
  EXPECT_EQ(c().compileFn<int()>("faAgain(4)")(), 5);
  EXPECT_EQ(c().compileFn<int()>("faAdd(3, 4)")(), 7);
  EXPECT_EQ(c().compileFn<int()>("faIn.f(faIn.r.b)")(), 3);

  // a function bound from C++ is called through its other name as it is through its own
  EXPECT_EQ(c().compileFn<int(short, short)>("x", "y", "faWiden(ssub(x, y))")(1, 3), 0xfffe);
  EXPECT_EQ(c().compileFn<int(short, short)>("x", "y", "if (faWiden(ssub(x, y)) == 0) then 0 else faWidenUShort(ssub(x, y))")(1, 3), 0xfffe);
}

TEST(Definitions, StructsWithFns) {
  c().define("prof", "{x=[1,2,3], y=\\().putStrLn(\"hello world\")}");
  EXPECT_EQ(c().compileFn<int()>("sum(prof.x)")(), 6);
}


// A compiler that is in the middle of typing a batch of definitions adds every
// definition it is given to the batch, for whoever is draining it to compile.
// A thread that left the compiler there without unwinding (hi, interrupted)
// left it that way for good: nothing defined afterwards was ever compiled.
// cc::abandonInterruptedWork drops the batch, as a failure to type it does.
// (Nothing jumps here, and no signal is sent: the compiler is put in the
// state that the abandoned frame would have left it in.)
TEST(Definitions, AbandonedDefinitionBatchIsDropped) {
  cc c;
  const auto la = LexicalAnnotation::null();

  c.drainingDefs = true;
  c.drainDefs.push_back(LetRec::Binding("abandonedDef", constant(static_cast<int>(1), la)));
  c.typeEnv()->bind("abandonedDef", polytype(primty("int")));
  c.drainTypeBindings.push_back("abandonedDef");

  c.abandonInterruptedWork();
  EXPECT_TRUE(!c.drainingDefs);
  EXPECT_TRUE(c.drainDefs.empty());
  EXPECT_TRUE(c.drainTypeBindings.empty());
  EXPECT_TRUE(!c.typeEnv()->hasBinding("abandonedDef"));

  // the name can be defined, and what is defined now is compiled
  c.define("abandonedDef", "20");
  c.define("afterAbandonedDef", "abandonedDef + 22");
  EXPECT_EQ(c.compileFn<int()>("afterAbandonedDef")(), 42);
}

// An import puts the directory of the file that makes it in front of the
// directories that modules are looked for in, for as long as it runs, and a
// thread that left an import without unwinding left it there: every later
// import on the thread was looked for in that directory first.
// abandonThreadWork takes the directories of the imports under way back out,
// and leaves the ones that the program put there itself.
//
// Nothing jumps here. The imported module calls back into the test while it is
// being compiled, the call is where the thread "is abandoned", and the import
// is then left in the ordinary way.
namespace {
cc*                 importingCC = nullptr;
AbandonedThreadWork importsWere, importsWereAfter;
std::string         importAfterAbandon;

int abandonImportsUnderWay() {
  importsWere      = abandonThreadWork();
  importsWereAfter = abandonThreadWork();

  // a module that is only in the importing file's directory can't be found now
  try {
    import(importingCC, "abandonimportother");
    importAfterAbandon = "found";
  } catch (std::exception& ex) {
    importAfterAbandon = ex.what();
  }
  return 1;
}
}

TEST(Definitions, AbandonedImportsLeaveNoDirectoryBehind) {
  const std::string dir  = "/tmp/hobbes-abandon-import." + str::from(getpid());
  const std::string kept = dir + "/kept";
  ::mkdir(dir.c_str(), 0700);
  ::mkdir(kept.c_str(), 0700);
  { std::ofstream f((dir + "/abandonimportouter.hob").c_str()); f << "import abandonimportinner\n"; }
  { std::ofstream f((dir + "/abandonimportinner.hob").c_str()); f << "abandonImportCalled = abandonImportsUnderWay()\n"; }
  { std::ofstream f((dir + "/abandonimportother.hob").c_str()); f << "abandonImportOther = 1\n"; }
  { std::ofstream f((kept + "/abandonimportkept.hob").c_str()); f << "abandonImportKept = 42\n"; }

  std::string failed;
  int         keptValue = 0;
  size_t      afterImport = 1;
  std::thread t([&]() {
    try {
      cc c;
      importingCC = &c;
      c.bind("abandonImportsUnderWay", &abandonImportsUnderWay);

      pushModuleDir(kept); // (the program's own, to stay)
      compile(&c, c.readModuleFile(dir + "/abandonimportouter.hob"));
      afterImport = abandonThreadWork().importDirectories; // (the import has been left since)

      compile(&c, c.readModule("import abandonimportkept\n"));
      keptValue = c.compileFn<int()>("abandonImportKept")();
    } catch (std::exception& ex) {
      failed = ex.what();
    }
    importingCC = nullptr;
  });
  t.join();

  ::unlink((dir + "/abandonimportouter.hob").c_str());
  ::unlink((dir + "/abandonimportinner.hob").c_str());
  ::unlink((dir + "/abandonimportother.hob").c_str());
  ::unlink((kept + "/abandonimportkept.hob").c_str());
  ::rmdir(kept.c_str());
  ::rmdir(dir.c_str());

  EXPECT_EQ(failed, "");
  EXPECT_EQ(importsWere.importDirectories, static_cast<size_t>(1));
  EXPECT_EQ(importsWereAfter.importDirectories, static_cast<size_t>(0));
  EXPECT_EQ(importAfterAbandon, "No such module to load: abandonimportother");
  EXPECT_EQ(afterImport, static_cast<size_t>(0));
  EXPECT_EQ(keptValue, 42);
}

// a compiler made to keep the definitions it generates for type class
// instance members reports them, from the prelude's on, and one made the
// usual way reports none
TEST(Definitions, GeneratedDefinitionsAreKeptOnRequest) {
  cc keeps(cc::KeepGeneratedDefinitions);
  size_t fromPrelude = keeps.generatedDefinitions().size();
  EXPECT_TRUE(fromPrelude > 0);

  // comparing records of this type needs an instance that nothing has used yet
  EXPECT_TRUE(keeps.compileFn<bool()>("{gdkA=1, gdkB='c'} == {gdkA=1, gdkB='c'}")());
  const LetRec::Bindings& gds = keeps.generatedDefinitions();
  EXPECT_TRUE(gds.size() > fromPrelude);
  for (const auto& gd : gds) {
    // each is named as a generated function and carries its resolved type
    EXPECT_EQ(gd.first.substr(0, 5), std::string(".rfn."));
    EXPECT_TRUE(gd.second->type() != QualTypePtr());
    EXPECT_TRUE(gd.second->type()->constraints().empty());
  }

  // the same expression again generates nothing new
  size_t afterFirst = gds.size();
  EXPECT_TRUE(keeps.compileFn<bool()>("{gdkA=1, gdkB='c'} == {gdkA=1, gdkB='c'}")());
  EXPECT_EQ(keeps.generatedDefinitions().size(), afterFirst);

  // (with no observer of compiled functions set, which would have it keep them: see below)
  cc::CompiledFunctionObserver was = cc::observeCompiledFunctions(cc::CompiledFunctionObserver());
  cc usual;
  cc::observeCompiledFunctions(was);
  EXPECT_TRUE(usual.compileFn<bool()>("{gdkA=1, gdkB='c'} == {gdkA=1, gdkB='c'}")());
  EXPECT_EQ(usual.generatedDefinitions().size(), size_t(0));
}

// an observer set for the process is told of each function 'compileFn' compiles, with the typed expression the
// code was generated from and the code, and a compiler made while one is set keeps its generated definitions
TEST(Definitions, CompiledFunctionsAreReportedToAnObserver) {
  std::vector<cc::CompiledFunction> seen;
  cc::CompiledFunctionObserver was = cc::observeCompiledFunctions([&seen](const cc::CompiledFunction& cf) { seen.push_back(cf); });

  cc observed;
  EXPECT_TRUE(observed.generatedDefinitions().size() > 0);
  EXPECT_EQ(observed.compileFn<int()>("1 + 2")(), 3);
  EXPECT_EQ(observed.compileFn<int(int)>("x", "x * 2")(21), 42);

  // with none set, nothing is reported
  cc::observeCompiledFunctions(cc::CompiledFunctionObserver());
  EXPECT_EQ(observed.compileFn<int()>("7")(), 7);
  cc unobserved;
  EXPECT_EQ(unobserved.generatedDefinitions().size(), size_t(0));

  // (whatever was watching before this test goes on watching)
  cc::observeCompiledFunctions(was);

  EXPECT_EQ(seen.size(), size_t(2));
  if (seen.size() == 2) {
    EXPECT_TRUE(seen[0].compiler == &observed);
    EXPECT_EQ(seen[0].argTypes.size(), size_t(1)); // (a function of no arguments takes unit)
    EXPECT_TRUE(seen[0].typed->type() != QualTypePtr());
    EXPECT_TRUE(seen[0].typed->type()->constraints().empty());
    EXPECT_EQ(show(seen[0].resultType), std::string("int"));
    // the code reported is the code returned
    EXPECT_EQ(reinterpret_cast<int (*)()>(seen[0].code)(), 3);

    EXPECT_EQ(seen[1].argNames.size(), size_t(1));
    EXPECT_EQ(show(seen[1].argTypes[0]), std::string("int"));
    EXPECT_EQ(reinterpret_cast<int (*)(int)>(seen[1].code)(21), 42);
  }
}

// an observer set for the process is told how each class answers when it is asked for the instances at some
// types: the instances found, each of which says whether it was declared or which generator made it
TEST(Definitions, ResolutionsAreReportedToAnObserver) {
  cc observed;
  compile(&observed, observed.readModule(
    "class Reported a where\n"
    "  reported :: a -> int\n"
    "instance Reported int where\n"
    "  reported x = x\n"
    "instance (Reported a) => Reported [a] where\n"
    "  reported xs = if (length(xs) == 0L) then 0 else reported(xs[0L])\n"
  ));

  std::vector<TClass::Resolution> seen;
  TClass::ResolutionObserver was = TClass::observeResolutions([&seen](const TClass::Resolution& r) {
    if (r.cls->name() == "Reported") { seen.push_back(r); }
  });
  EXPECT_EQ(observed.compileFn<int()>("reported([[7]])")(), 7);

  // with none set, nothing is reported
  TClass::observeResolutions(TClass::ResolutionObserver());
  size_t reports = seen.size();
  EXPECT_EQ(observed.compileFn<int()>("reported([8])")(), 8);
  EXPECT_EQ(seen.size(), reports);

  // (whatever was watching before this test goes on watching)
  TClass::observeResolutions(was);

  bool declared = false, generated = false, nested = false;
  for (const auto& r : seen) {
    std::string at = show(r.types[0]);
    if (at == "int" && r.found.size() == 1 && r.found[0]->generatedBy == -1) { declared = true; }
    if (at == "[int]" && r.found.size() == 1 && r.found[0]->generatedBy == 0) { nested = true; }
    if (at == "[[int]]" && r.found.size() == 1 && r.found[0]->generatedBy == 0) { generated = true; }
  }
  EXPECT_TRUE(declared);
  EXPECT_TRUE(nested);
  EXPECT_TRUE(generated);
}

TEST(Definitions, AFailedAllocationLeavesTheThreadsRegion) {
  hobbes::cc lc;
  const region* was = &threadRegion();
  EXPECT_EXCEPTION(lc.memalloc(std::numeric_limits<size_t>::max() - 64, 8));
  EXPECT_TRUE(&threadRegion() == was);
}

#if !defined(__APPLE__) // (an exception can't pass through compiled code there)
[[noreturn]] static void failAfterAllocating() {
  memalloc(100000, 8);
  throw std::runtime_error("this initializer has failed");
}
[[noreturn]] static void               throwsUnit() { failAfterAllocating(); }
[[noreturn]] static int                throwsInt()  { failAfterAllocating(); }
[[noreturn]] static const array<char>* throwsText() { failAfterAllocating(); }

// The initializer of a global runs when it is defined. One that throws leaves
// the thread and the compiler as one that returns does.
TEST(Definitions, AnInitializerThatThrowsLeavesTheThreadsRegion) {
  hobbes::cc lc;
  lc.bind("throwsUnit", &throwsUnit);
  lc.bind("throwsInt",  &throwsInt);
  lc.bind("throwsText", &throwsText);

  resetMemoryPool();
  const region* was  = &threadRegion();
  const size_t  used = threadRegion().used();

  size_t n = 0;
  for (const std::string& init : {std::string("throwsUnit()"), std::string("throwsInt()"), std::string("throwsText()")}) {
    const std::string name = "failedGlobal" + std::to_string(n++);
    EXPECT_EXCEPTION_MSG(lc.define(name, init), std::runtime_error, "this initializer has failed");
    EXPECT_TRUE(&threadRegion() == was);
    EXPECT_EQ(threadRegion().used(), used);

    // and it goes on compiling
    lc.define(name + "After", "[1, 2, 3]");
    EXPECT_EQ(lc.compileFn<int()>("sum(" + name + "After)")(), 6);
    EXPECT_TRUE(&threadRegion() == was);
    resetMemoryPool();
  }
}
#endif
