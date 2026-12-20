#include <hobbes/hobbes.H>
#include <hobbes/lang/macroexpand.H>
#include <hobbes/lang/tylift.H>
#include <hobbes/db/file.H>
#include <hobbes/util/region.H>
#include <atomic>
#include <chrono>
#include <future>
#include <iomanip>
#include <thread>
#include "test.H"

using namespace hobbes;
static cc& c() { static __thread cc* x = nullptr; if (x == nullptr) { x = new cc(); } return *x; }

using BufferView = std::pair<const char *, size_t>;

TEST(Compiler, compileToSupportsMoreThanSixArgs) {
  std::string expression =
    "match vegetables spices fruits meat cheese technique occasion skill drink side with \n"
    "| \"carrots\" \"parsley\" \"lemon\" \"ossobuco\" _ \"braising\" \"everyday\" \"basic\" \"wine\" \"polenta\" -> 10 \n"
    "| _ _ _ _ _ _ _ _ _ _ -> -1";

  using MatchFunPtr = int (*)(const BufferView *, const BufferView *, const BufferView *, const BufferView *, const BufferView *, const BufferView *, const BufferView *, const BufferView *, const BufferView *, const BufferView *);  // side
  
  hobbes::cc compiler;

  auto funPtr = hobbes::compileTo<MatchFunPtr>(
    &compiler,
    hobbes::list<std::string>("vegetables", "spices", "fruits",
                              "meat","cheese", "technique",
                              "occasion", "skill", "drink", "side"),
    expression);
  
  EXPECT_TRUE(nullptr != funPtr);
}

TEST(Compiler, charArrExpr) {
  char buffer[256];
  strncpy(buffer, "\"hello world\"", sizeof(buffer));
  const auto* p = c().compileFn<const array<char>*()>(buffer)();
  EXPECT_TRUE(hobbes::makeStdString(p) != "\"hello world\"");
}

class BV { };
namespace hobbes {
  template <>
    struct lift<BV*> : public lift<std::pair<const char*, size_t>*> {
    };
}

TEST(Compiler, liftApathy) {
  // one definition by-ref should be enough to infer the equivalent references
  EXPECT_EQ(show(lift<BV*>::type(c())),       "(<char> * long)");
  EXPECT_EQ(show(lift<const BV*>::type(c())), "(<char> * long)");
  EXPECT_EQ(show(lift<BV&>::type(c())),       "(<char> * long)");
  EXPECT_EQ(show(lift<const BV&>::type(c())), "(<char> * long)");
}

TEST(Compiler, compileFnTypes) {
  EXPECT_EQ(c().compileFn<int(const std::string&)>("_","42")(""), 42);
  EXPECT_EQ(c().compileFn<int(*)(const std::string&)>("_","42")(""), 42);
}

TEST(Compiler, BooleanMacrosRespectLexicalShadowing) {
  const auto la = LexicalAnnotation::null();
  const auto oneArg = [&la](const std::string& name) {
    return ExprPtr(new App(
      ExprPtr(new Var(name, la)),
      list(ExprPtr(new Bool(true, la))),
      la));
  };

  for (const auto& name : {std::string("and"), std::string("or")}) {
    ExprPtr shadowed(new Fn(list(name), oneArg(name), la));
    ExprPtr expandedExpr = macroExpand(shadowed);
    const Fn* expanded = is<Fn>(expandedExpr);
    EXPECT_TRUE(expanded != nullptr);
    const App* body = is<App>(expanded->body());
    EXPECT_TRUE(body != nullptr);
    EXPECT_EQ(body->args().size(), size_t(1));

    EXPECT_EXCEPTION(macroExpand(oneArg(name)));
  }
}

// issue #584: a failed compile must not poison a long-lived compiler
// (these run against the shared compiler on purpose: every later test in this
//  group then also checks that the recovery was complete)
static QualTypePtr intToInt() { return qualtype(functy(list(primty("int")), primty("int"))); }

TEST(Compiler, compileRecoversAfterCodegenFailure) {
  c().forwardDeclare("missingResidual", intToInt()); // type-checks, but there's nothing to call

  EXPECT_EXCEPTION_MSG(c().compileFn<int(int)>("x", "missingResidual(x)"), std::exception, "missingResidual");
  EXPECT_EQ(c().compileFn<int()>("42")(), 42);

  // the same through a function definition and a data definition ...
  EXPECT_EXCEPTION_MSG(c().define("recoverF", "\\x.missingResidual(x)"), std::exception, "missingResidual");
  EXPECT_EXCEPTION_MSG(c().define("recoverG", "missingResidual(1)"), std::exception, "missingResidual");
  EXPECT_EQ(c().compileFn<int()>("42")(), 42);

  // ... and a name whose definition failed can be defined properly afterwards
  c().define("recoverF", "\\x.x+1");
  EXPECT_EQ(c().compileFn<int()>("recoverF(41)")(), 42);
}

TEST(Compiler, compileRecoversAfterResidualDefinitionFailure) {
  c().forwardDeclare("recoverGood", intToInt());

  // 'recoverGood' is accepted into the batch, then 'recoverBad' fails it
  Definitions ds;
  ds.emplace_back("recoverGood", c().readExpr("\\x.x"));
  ds.emplace_back("recoverBad",  c().readExpr("unboundValue"));
  EXPECT_EXCEPTION_MSG(c().drainUnqualifyDefs(ds), std::exception, "unboundValue");

  // later batches (here: 'show' instances) must still be compiled
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>("show([1, 2, 3])")()), "[1, 2, 3]");

  // and nothing of the discarded batch lingers as a half-definition
  EXPECT_FALSE(c().hasValueBinding("recoverGood"));
  c().define("recoverGood", "\\x.x+2");
  EXPECT_EQ(c().compileFn<int()>("recoverGood(40)")(), 42);
}

// A generated instance is entered in its class as soon as it is resolved, with
// members that only name functions ('.rfn...') queued in the batch being
// drained. When the batch failed, the instance stayed: every later request for
// it was answered with functions that nothing was ever going to define, and
// failed with "reference to undefined variable: .rfn...". (hog resolves storage
// instances for whatever type a producer declares, on one compiler for every
// session, so one refused session could keep later ones out.)
TEST(Compiler, compileRecoversInstancesGeneratedForFailedBatch) {
  compile(
    &c(),
    c().readModule(
      "class Recovers a where\n"
      "  recovers :: a -> int\n"
      "instance Recovers int where\n"
      "  recovers x = x\n"
      "instance (Recovers a) => Recovers [a] where\n"
      "  recovers xs = recovers(xs[0]) + 1\n"
    )
  );

  // 'Recovers [int]' is generated for the first definition, then the second
  // fails the batch
  Definitions ds;
  ds.emplace_back("recoverInstGood", c().readExpr("\\().recovers([41])"));
  ds.emplace_back("recoverInstBad",  c().readExpr("unboundValue"));
  EXPECT_EXCEPTION_MSG(c().drainUnqualifyDefs(ds), std::exception, "unboundValue");
  EXPECT_EQ(c().compileFn<int()>("recovers([41])")(), 42);

  // the same when the instance's own function is what fails to compile, for
  // the instances generated on the way to it ('Recovers [[int]]')
  c().forwardDeclare("recoverInstMissing", intToInt()); // type-checks, but there's nothing to call
  compile(
    &c(),
    c().readModule(
      "instance (Recovers a) => Recovers (a * a) where\n"
      "  recovers p = recoverInstMissing(recovers(p.0))\n"
    )
  );
  EXPECT_EXCEPTION_MSG(c().compileFn<int()>("recovers(([[1]], [[2]]))"), std::exception, "recoverInstMissing");
  EXPECT_EQ(c().compileFn<int()>("recovers([[40]])")(), 42);

  // and for an instance with no function of its own, whose member was resolved
  // to the function of another instance ('Recovers [[[int]]]')
  compile(
    &c(),
    c().readModule(
      "class RecoversToo a where\n"
      "  recoversToo :: a -> int\n"
      "instance (Recovers a) => RecoversToo [a] where\n"
      "  recoversToo = recovers\n"
    )
  );
  Definitions dsToo;
  dsToo.emplace_back("recoverInstToo",    c().readExpr("\\().recoversToo([[[39]]])"));
  dsToo.emplace_back("recoverInstTooBad", c().readExpr("unboundValue"));
  EXPECT_EXCEPTION_MSG(c().drainUnqualifyDefs(dsToo), std::exception, "unboundValue");
  EXPECT_EQ(c().compileFn<int()>("recoversToo([[[39]]])")(), 42);

  // an instance that compiled before the failed batch is kept, and so is what
  // was compiled for it
  EXPECT_EQ(c().compileFn<int()>("recovers([41])")(), 42);
}

static int appC(const closure<int(int)>& c) { return c(7); }
TEST(Compiler, liftClosTypes) {
  c().bind("appC", &appC);
  EXPECT_EQ(c().compileFn<int()>("(\\x.appC(\\y.x*y-x))(7)")(), 42);
}

TEST(Compiler, Parsing) {
  EXPECT_TRUE((c().compileFn<bool(const std::pair<char,char>&)>("p", "p==('\\\\','\\\\')")(std::make_pair('\\','\\'))));
}

TEST(Compiler, ParseTyDefStaging) {
  compile(
    &c(),
    c().readModule(
      "bob = 42\n"
      "type BT = (TypeOf `bob` x) => x\n"
      "type BTI = (TypeOf `newPrim()::BT` x) => x\n"
      "frank :: BTI\n"
      "frank = 3\n"
    )
  );
  EXPECT_EQ(c().compileFn<int()>("frank")(), 3);
}

TEST(Compiler, ParameterizedTypeAliasInSignature) {
  // a type application in a signature is written in parentheses; the parser
  // first reads "(Box0 int)" as a constraint list and has to recover the type
  // when no "=>" follows, wherever the application leads the type
  compile(
    &c(),
    c().readModule(
      "type Box0 a = {v:a}\n"
      "b0 :: (Box0 int)\n"
      "b0 = {v=0}\n"
      "unbox0 :: (Box0 int) -> int\n"
      "unbox0 b = b.v\n"
      "pair0 :: (Box0 int) * int\n"
      "pair0 = ({v=1}, 2)\n"
      "boxed0 :: int -> (Box0 int)\n"
      "boxed0 x = {v=x}\n"
      "shown0 :: (Show a) => (Box0 a) -> [char]\n"
      "shown0 b = show(b.v)\n"
    )
  );
  EXPECT_EQ(c().compileFn<int()>("b0.v")(), 0);
  EXPECT_EQ(c().compileFn<int()>("unbox0({v=7})")(), 7);
  EXPECT_EQ(c().compileFn<int()>("pair0.0.v + pair0.1")(), 3);
  EXPECT_EQ(c().compileFn<int()>("boxed0(9).v")(), 9);
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>("shown0({v=42})")()), "42");
}

TEST(Compiler, ParameterizedTypeAliasWithoutArguments) {
  // "b1 :: Box1 int" cannot be an application: newlines are not significant
  // between definitions, so "int" begins the next definition and b1 is
  // declared with the bare alias name, which has to be reported as such
  EXPECT_EXCEPTION_MSG(
    compile(&c(), c().readModule("type Box1 a = {v:a}\nb1 :: Box1\nb1 = {v=0}\n")),
    std::exception,
    "The type alias 'Box1' takes 1 type argument but is used here without any"
  );
  EXPECT_EXCEPTION_MSG(
    compile(&c(), c().readModule("type Box2 a = {v:a}\nb2 :: (Box2 int int)\nb2 = {v=0}\n")),
    std::exception,
    "requires exactly 1 arguments"
  );
  // a constraint list still has to introduce a qualified type
  EXPECT_EXCEPTION_MSG(
    c().readModule("b3 :: (Show a, Show b)\nb3 = 0\n"),
    std::exception,
    "expecting =>"
  );
}

TEST(Compiler, ccInManyThreads) {
  std::vector<std::thread*> ps;
  size_t badChecks = 0;
  for (size_t p = 0; p < 10; ++p) {
    ps.push_back(new std::thread(([&]() {
      hobbes::cc c;
      badChecks += c.compileFn<int()>("sum([1..100])-100*101/2")(); // just 0, but complex enough to hit many areas of the compiler
    })));
  }
  for (auto *p : ps) { p->join(); delete p; }
  EXPECT_EQ(badChecks, size_t(0));
}

// A function is whole when compileFn returns it: calling it compiles nothing.
// A caller doesn't hold the compiler lock, so whatever a first call compiled
// would be compiled beside the other threads that are compiling -- which is how
// ccInManyThreads above crashed now and then with LLVM 11 to 17, where the JIT
// was a lazy one.
//
// Compiling takes the lock of the LLVM context, so with that lock held here a
// first call that compiles can't finish, and one that doesn't is done at once.
#if LLVM_VERSION_MAJOR >= 11
TEST(Compiler, firstCallOfACompiledFunctionCompilesNothing) {
  hobbes::cc c;
  int (*f)() = c.compileFn<int()>("sum([1..100])-100*101/2");

  std::future<int> r;
  std::future_status called = std::future_status::timeout;
  hobbes::withContext([&](llvm::LLVMContext&) {
    r = std::async(std::launch::async, f);
    called = r.wait_for(std::chrono::seconds(10));
  });
  EXPECT_TRUE(called == std::future_status::ready);
  EXPECT_EQ(r.get(), 0);
}
#endif

using IArr = std::array<int, 10>;
using IMat = std::array<IArr, 10>;

DEFINE_STRUCT(ArrTest,
  (short,  a),
  (IMat,   xss),
  (double, y)
);

TEST(Compiler, liftStdArray) {
  IArr xs;
  for (size_t i = 0; i < xs.size(); ++i) {
    xs[i] = i;
  }
  EXPECT_EQ((c().compileFn<int(IArr*)>("xs","sum(xs[0:])")(&xs)), 45);

  ArrTest atst;
  atst.a = 0;
  for (size_t i = 0; i < atst.xss.size(); ++i) {
    for (size_t j = 0; j < atst.xss[i].size(); ++j) {
      atst.xss[i][j] = i+j;
    }
  }
  atst.y = 3.14159;
  EXPECT_EQ((c().compileFn<int(ArrTest*)>("s","sum(concat([[x|x<-xs[0:]]|xs<-s.xss[0:]]))")(&atst)), 900);
}

using ctimespanT = std::chrono::duration<int64_t, std::micro>;

std::ostream& operator<<(std::ostream& out, ctimespanT dt) {
  out << *reinterpret_cast<int64_t*>(&dt) << "us";
  return out;
}

TEST(Compiler, liftChronoTimespan) {
  EXPECT_EQ(c().compileFn<ctimespanT()>("20ms")(), std::chrono::milliseconds(20));
  EXPECT_TRUE(c().compileFn<bool(ctimespanT)>("x", "x==20ms")(std::chrono::milliseconds(20)));
}

// verify that types are lifted as expected for values without "return value optimization" (or "copy elision")
TEST(Compiler, liftWithoutRVO) {
  using strref = hobbes::fileref<const hobbes::array<char> *>;

  EXPECT_EQ(c().compileFn<strref(int)>("x", "unsafeCast(42L)")(0).index, strref(42UL).index);
}

TEST(Compiler, threadRegionsAreReleasedOnThreadExit) {
  // A thread's scratch region is created on its first hobbes allocation and
  // used to outlive the thread: the __thread pointer to it died with the
  // thread and the region -- every page it had grown to -- became memory
  // nothing could reach or free. That is invisible to a process with pinned
  // evaluation threads, and a steady drip for one that evaluates on a
  // churning thread pool. Regions this machinery makes are now freed by a
  // TSD destructor when their thread exits; regions handed in by address
  // through addThreadRegion stay the caller's to free, exactly as before.
  //
  // The freeing itself is asserted by LeakSanitizer on the Linux fuzz builds
  // (an unfixed build reports one leaked region per departed thread); what
  // is asserted portably here is the behavior around it.

  // allocation works on short-lived threads, repeatedly
  std::atomic<size_t> ok{0};
  for (size_t i = 0; i < 4; ++i) {
    std::thread([&ok]{
      const array<char>* s = makeString("thread-scoped");
      if (s != nullptr && s->size == 13) { ++ok; }
    }).join();
  }
  EXPECT_EQ(ok.load(), size_t(4));

  // a region added by address is not this machinery's to free: it must
  // survive its thread untouched (a cleanup that wrongly freed it would
  // double-free when it is destroyed at scope end below)
  region ext(32768);
  std::atomic<bool> extOk{false};
  std::thread([&]{
    size_t rid = addThreadRegion("ext", &ext);
    size_t old = setThreadRegion(rid);
    char* p = memalloc(64, sizeof(size_t));
    if (p != nullptr) { p[0] = 'x'; p[63] = 'y'; }
    setThreadRegion(old);
    removeThreadRegion(rid);
    extOk = (p != nullptr);
  }).join();
  EXPECT_TRUE(extOk.load());
  EXPECT_TRUE(ext.used() > 0);

  // and the main thread's region is unaffected by other threads coming and going
  EXPECT_TRUE(makeString("still here") != nullptr);
}

TEST(Compiler, destroyingCCReleasesItsTypes) {
  // every type a compiler interns lands in a process-wide memo that only
  // releases entries when compacted, and nothing on the compile path
  // compacts it: a process that compiled a large definition kept its types
  // for good, even after the cc that made them was gone (a 400-row match
  // table pinned ~150MB per compile). A cc now compacts the memo as the last
  // step of its destruction, so what it alone was keeping alive is released.
  std::weak_ptr<MonoType> t;
  {
    cc lc;
    // a type nothing else in the process will have interned
    MonoTypePtr rt = lc.readMonoType("{ccDestroyReleasesTypesF0:int, ccDestroyReleasesTypesF1:[char], ccDestroyReleasesTypesF2:{a:double, b:[byte]}}");
    EXPECT_TRUE(is<Record>(rt));
    t = rt;
    // rt is released here, before lc; a live cc does not by itself free
    // types (they are shared with every other cc), so the entry survives
    // until the compiler goes
  }
  EXPECT_TRUE(t.expired());
}

// issue #586: the module compiler memoizes type-alias expansion by the address of
// the parsed type. That type may be freed once the module is compiled (the type
// memo is compacted whenever a compiler is destroyed), and a later parse can put
// a different type at the same address and be handed the stale expansion.
TEST(Compiler, typeDefStagingSurvivesTypeMemoCompaction) {
  hobbes::cc lc;
  for (int i = 0; i < 64; ++i) {
    const std::string n = str::from(i);
    // aliases whose expansion is a different type than their parse (so the
    // cache does not keep the parsed type alive) and differs per iteration (so
    // a stale expansion is always the wrong one), plus a staged definition
    // that must be expanded from its own parse
    compile(&lc, lc.readModule(
      "type Box" + n + " = {v" + n + ":int}\n"
      "b" + n + " :: Box" + n + "\n"
      "b" + n + " = {v" + n + "=" + n + "}\n"
      "v" + n + " = " + n + "\n"
      "type T" + n + " = (TypeOf `v" + n + "` x) => x\n"
      "f" + n + " :: T" + n + "\n"
      "f" + n + " = " + n + "\n"
    ));
    EXPECT_EQ(lc.compileFn<int()>("f" + n)(), i);
    EXPECT_EQ(lc.compileFn<int()>("b" + n + ".v" + n)(), i);
    compactMTypeMemory(); // as any compiler going away would
  }
}

// Each sizeOf / cppType site is folded by the constraint it carries, not by
// whichever instance of the class is resolved first.
TEST(Compiler, eachSizeOfSiteUsesItsOwnConstraint) {
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>(
    "show((sizeOf::(SizeOf char _)=>_, sizeOf::(SizeOf [:byte|9:] _)=>_, sizeOf::(SizeOf double _)=>_))")()),
    "(1, 9, 8)");
}

TEST(Compiler, eachCPPTypeSiteUsesItsOwnConstraint) {
  auto ds = c().compileFn<const array<char>*()>(
    "(cppType::(CPPType \"A\" int)=>_) ++ \"|\" ++ (cppType::(CPPType \"B\" double)=>_)")();
  std::string d = makeStdString(ds);
  EXPECT_TRUE(d.find("typedef int A;") != std::string::npos);
  EXPECT_TRUE(d.find("typedef double B;") != std::string::npos);
}
