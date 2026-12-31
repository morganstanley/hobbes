
#include <hobbes/hobbes.H>
#include <hobbes/eval/ctype.H>
#include "test.H"
#include <pthread.h>
#include <string>

using namespace hobbes;
static cc& c() { static cc x; return x; }

// arrays of structs exercise cexpr MkArray/AIndex with typed GEP (opaque pointers)
TEST(Codegen, ArrayOfStructs) {
  EXPECT_TRUE(c().compileFn<bool()>(
    "[{x=1,y=2.0}, {x=3,y=4.0}][1].x == 3")());
  EXPECT_TRUE(c().compileFn<bool()>(
    "let rs = [{a=\"hello\",b=10}, {a=\"world\",b=20}] in rs[0].a == \"hello\"")());
  EXPECT_TRUE(c().compileFn<bool()>(
    "sum([r.x | r <- [{x=1,y=2}, {x=3,y=4}, {x=5,y=6}]]) == 9")());
}

// arrays of variants exercise typed array element access
TEST(Codegen, ArrayOfVariants) {
  EXPECT_TRUE(c().compileFn<bool()>(
    "show([|0=42|::(int+double), |1=3.14|]) == \"[|0=42|, |1=3.14|]\"")());
  EXPECT_EQ(c().compileFn<int()>(
    "case [|0=1|::(int+char), |1='x'|][0] of |0:i=i, 1:_=0|")(), 1);
}

// variant construction with large payloads exercises offset calculation
TEST(Codegen, VariantLargePayload) {
  EXPECT_EQ(c().compileFn<int()>(
    "case |0=42|::(int+(int*double*long*double)) of |0:v=v| default 0")(), 42);
  EXPECT_TRUE(c().compileFn<bool()>(
    "case |1=(1,2.0,3L,4.0)|::(int+(int*double*long*double)) of |1:t=t.0 == 1| default false")());
}

// variant matching with default branches exercises Case codegen
TEST(Codegen, VariantDefaultBranch) {
  EXPECT_EQ(c().compileFn<int()>(
    "(\\v.(case v of |0:x=x| default -1))(|1=99|::int+int+int)")(), -1);
  EXPECT_EQ(c().compileFn<int()>(
    "(\\v.(case v of |0:x=x| default -1))(|0=42|::int+int+int)")(), 42);
}

// record field access with mixed types exercises structFieldPtr with explicit types
TEST(Codegen, RecordFieldAccess) {
  EXPECT_TRUE(c().compileFn<bool()>(
    "let r = {a=true, b=42, c=3.14, d=\"hello\"} in r.a and r.b == 42 and r.c > 3.0 and r.d == \"hello\"")());
  EXPECT_EQ(c().compileFn<long()>(
    "let r = {x=1L, y=2L, z=3L} in r.x + r.y + r.z")(), 6L);
}

// nested record access
TEST(Codegen, NestedRecords) {
  EXPECT_TRUE(c().compileFn<bool()>(
    "let r = {outer={inner=42}} in r.outer.inner == 42")());
  EXPECT_TRUE(c().compileFn<bool()>(
    "let r = {a={b={c=99}}} in r.a.b.c == 99")());
}

// function pointers through JIT exercise getMachineCode/allocFunction
TEST(Codegen, FunctionPointers) {
  auto add = c().compileFn<int(int,int)>("x", "y", "x + y");
  EXPECT_EQ(add(10, 20), 30);
  EXPECT_EQ(add(-5, 5), 0);

  auto applyTwice = c().compileFn<int(int)>("x", "let f = (\\y.y*2) in f(f(x))");
  EXPECT_EQ(applyTwice(3), 12);
}

// higher-order functions exercise closure compilation
TEST(Codegen, HigherOrderFunctions) {
  EXPECT_TRUE(c().compileFn<bool()>(
    "let apply = (\\f x.f(x)) in apply((\\x.x*x), 5) == 25")());
  EXPECT_TRUE(c().compileFn<bool()>(
    "let compose = (\\f g x.f(g(x))) in compose((\\x.x+1), (\\x.x*2), 3) == 7")());
}

// constant folding / reuse exercises ConstantList in jitcc
TEST(Codegen, Constants) {
  EXPECT_EQ(c().compileFn<int()>("42")(), 42);
  EXPECT_EQ(c().compileFn<long()>("100L")(), 100L);
  EXPECT_TRUE(c().compileFn<bool()>("3.14 > 3.13 and 3.14 < 3.15")());
  EXPECT_TRUE(c().compileFn<bool()>("\"constant string\" == \"constant string\"")());
}

// tuple operations exercise record codegen with positional fields
TEST(Codegen, Tuples) {
  EXPECT_EQ(c().compileFn<int()>("(1,2,3).0")(), 1);
  EXPECT_EQ(c().compileFn<int()>("(1,2,3).2")(), 3);
  EXPECT_TRUE(c().compileFn<bool()>(
    "let t = (\"hello\", 42, true) in t.1 == 42 and t.2")());
}

// pattern matching on multiple types exercises Case compilation
TEST(Codegen, PatternMatching) {
  // match on bool
  EXPECT_EQ(c().compileFn<int()>("if true then 1 else 0")(), 1);
  EXPECT_EQ(c().compileFn<int()>("if false then 1 else 0")(), 0);

  // match on nested structures
  EXPECT_TRUE(c().compileFn<bool()>(
    "match (1, |a=42|::|a:int,b:double|) with | (1, |a=x|) -> x == 42 | _ -> false")());
}

// recursive definitions exercise function compilation and machine code lookup
TEST(Codegen, Recursion) {
  cc rc;
  rc.define("fib", "(\\n.if (n < 2) then n else (fib(n-1) + fib(n-2))) :: int -> int");
  EXPECT_EQ(rc.compileFn<int()>("fib(10)")(), 55);
}

// array comprehensions with complex element types
TEST(Codegen, ArrayComprehensions) {
  EXPECT_TRUE(c().compileFn<bool()>(
    "[x*x | x <- [1..5]] == [1, 4, 9, 16, 25]")());
  EXPECT_TRUE(c().compileFn<bool()>(
    "[(x,y) | x <- [1..3] | y <- [1..x]] == [(1,1),(2,1),(2,2),(3,1),(3,2),(3,3)]")());
}

// sub-32-bit types exercise sign/zero extension in return values
TEST(Codegen, SubWordTypes) {
  EXPECT_EQ(c().compileFn<char()>("'A'")(), 'A');
  EXPECT_EQ(c().compileFn<short()>("100S")(), short(100));
  EXPECT_EQ(c().compileFn<short()>("sadd(100S, 1S)")(), short(101));
  EXPECT_EQ(c().compileFn<char()>("'\\n'")(), '\n');
}

// Where the caller relies on the callee to extend a value narrower than a
// register (Apple arm64), a value returned to C++ has to be extended the way its
// C++ type says, and so does an argument passed to a C++ function. char and byte
// are both 8 bits wide and differ only in this.
static int  widenChar (char x)          { return x; }
static int  widenByte (unsigned char x) { return x; }
static int  widenShort(short x)         { return x; }
static int  widenBool (bool x)          { return x; }
static char          negChar ()  { return static_cast<char>(0xfe); }
static unsigned char highByte()  { return 0xfe; }
static short         negShort()  { return -2; }

// an unsigned short is a hobbes short, and only the C++ function says which
static int            widenUShort(unsigned short x)          { return x; }
static int            widenMixed (short x, unsigned short y) { return (x * 100000) + y; }
static unsigned short highUShort ()                          { return 0xfffe; }

TEST(Codegen, SubWordValuesCrossToCPP) {
  cc xc;
  xc.bind("widenChar",  &widenChar);
  xc.bind("widenByte",  &widenByte);
  xc.bind("widenShort", &widenShort);
  xc.bind("widenBool",  &widenBool);
  xc.bind("negChar",    &negChar);
  xc.bind("highByte",   &highByte);
  xc.bind("negShort",   &negShort);
  xc.bind("widenUShort", &widenUShort);
  xc.bind("widenMixed",  &widenMixed);
  xc.bind("highUShort",  &highUShort);

  array<short>* negShorts = makeArray<short>(1);
  negShorts->data[0] = -2;

  // returned to C++
  EXPECT_EQ(static_cast<int>(xc.compileFn<char()>("csub('a','c')")()), static_cast<int>(static_cast<char>(0xfe)));
  EXPECT_EQ(static_cast<int>(xc.compileFn<char()>("\"\\xc8\"[0] % \"\\x09\"[0]")()), static_cast<int>(static_cast<char>(0xfe)));
  EXPECT_EQ(static_cast<int>(xc.compileFn<char(const array<char>*)>("xs", "xs[0]")(makeString("\xfe"))), static_cast<int>(static_cast<char>(0xfe)));
  EXPECT_EQ(static_cast<int>(xc.compileFn<unsigned char()>("badd(0Xff,0Xff)")()), 0xfe);
  EXPECT_EQ(static_cast<int>(xc.compileFn<unsigned char(const array<char>*)>("xs", "unsafeCast(xs[0])::byte")(makeString("\xfe"))), 0xfe);
  EXPECT_EQ(static_cast<int>(xc.compileFn<short()>("ssub(1S,3S)")()), -2);
  EXPECT_EQ(static_cast<int>(xc.compileFn<short(short,short)>("x","y","ssub(x,y)")(1, 3)), -2);
  EXPECT_EQ(static_cast<int>(xc.compileFn<short(const array<short>*)>("xs", "xs[0]")(negShorts)), -2);
  EXPECT_EQ(static_cast<int>(xc.compileFn<bool(int)>("x", "x == 3")(3)), 1);

  // passed to C++
  EXPECT_EQ(xc.compileFn<int()>("widenChar(csub('a','c'))")(), static_cast<int>(static_cast<char>(0xfe)));
  EXPECT_EQ(xc.compileFn<int(const array<char>*)>("xs", "widenChar(xs[0])")(makeString("\xfe")), static_cast<int>(static_cast<char>(0xfe)));
  EXPECT_EQ(xc.compileFn<int()>("widenByte(badd(0Xff,0Xff))")(), 0xfe);
  EXPECT_EQ(xc.compileFn<int(unsigned char, unsigned char)>("x","y","widenByte(badd(x,y))")(0xff, 0xff), 0xfe);
  EXPECT_EQ(xc.compileFn<int(short,short)>("x","y","widenShort(ssub(x,y))")(1, 3), -2);
  EXPECT_EQ(xc.compileFn<int(const array<short>*)>("xs", "widenShort(xs[0])")(negShorts), -2);
  EXPECT_EQ(xc.compileFn<int(int)>("x", "widenBool(x == 3)")(3), 1);

  // passed to a C++ function that takes an unsigned short
  EXPECT_EQ(xc.compileFn<int(short,short)>("x","y","widenUShort(ssub(x,y))")(1, 3), 0xfffe);
  EXPECT_EQ(xc.compileFn<int(const array<short>*)>("xs", "widenUShort(xs[0])")(negShorts), 0xfffe);
  EXPECT_EQ(xc.compileFn<int()>("widenUShort(highUShort())")(), 0xfffe);
  EXPECT_EQ(xc.compileFn<int(short,short)>("x","y","widenMixed(ssub(x,y), ssub(x,y))")(1, 3), -200000 + 0xfffe);
  EXPECT_EQ(xc.compileFn<int(short,short)>("x","y","let f = widenUShort in f(ssub(x,y))")(1, 3), 0xfffe);
  // (a local function of the same name is not the C++ function)
  EXPECT_EQ(xc.compileFn<int(short,short)>("x","y","let widenUShort = widenShort in widenUShort(ssub(x,y))")(1, 3), -2);

  // returned from C++ and back again
  EXPECT_EQ(static_cast<int>(xc.compileFn<char()>("negChar()")()), static_cast<int>(static_cast<char>(0xfe)));
  EXPECT_EQ(static_cast<int>(xc.compileFn<unsigned char()>("highByte()")()), 0xfe);
  EXPECT_EQ(static_cast<int>(xc.compileFn<short()>("negShort()")()), -2);
  EXPECT_EQ(xc.compileFn<int()>("widenChar(negChar())")(), static_cast<int>(static_cast<char>(0xfe)));
  EXPECT_EQ(xc.compileFn<int()>("widenByte(highByte())")(), 0xfe);
  EXPECT_EQ(xc.compileFn<int()>("widenShort(negShort())")(), -2);
}

// a bool can be read from a byte that a file or a peer chose, and whatever that byte is the bool is its low bit
static std::string showEach(const std::string& e) {
  return makeStdString(c().compileFn<const array<char>*()>("show(" + e + ")")());
}

TEST(Codegen, LoadedBoolIsItsLowBit) {
  static unsigned char storedBool = 0xff;
  if (!c().hasValueBinding("storedBools")) {
    c().bind(polytype(primty("bool")), "storedBool", &storedBool);
    c().define("storedBools", "[tl2b(x) | x <- [0L, 1L, 2L, 3L, 255L]]");
  }
  const std::string bits = "[0, 1, 0, 1, 1]";

  // an array element, a record field, a fixed-length array element, a variant payload and a global
  EXPECT_EQ(showEach("[if b then 1L else 0L | b <- unsafeCast(storedBools)::[bool]]"), bits);
  EXPECT_EQ(showEach("[if r.b then 1L else 0L | r <- unsafeCast(storedBools)::[{b:bool}]]"), bits);
  EXPECT_EQ(showEach("[if saelem(a, 0L) then 1L else 0L | a <- unsafeCast(storedBools)::[[:bool|1:]]]"), bits);
  EXPECT_EQ(showEach("[case v of |0:b=if b then 1L else 0L, 1:_=9L| | v <- unsafeCast([(0, x) | x <- storedBools])::[bool+()]]"), bits);
  EXPECT_EQ(showEach("[variantSplit(v, toClosure(\\b.if b then 1L else 0L), toClosure(\\_.9L)) | v <- unsafeCast([(0, x) | x <- storedBools])::[bool+()]]"), bits);
  EXPECT_EQ(c().compileFn<long()>("if storedBool then 1L else 0L")(), 1L);

  // (the low bit is also what is stored when such a bool is written somewhere else)
  EXPECT_EQ(showEach("[b2l((unsafeCast({b=r.b})::{b:byte}).b) | r <- unsafeCast(storedBools)::[{b:bool}]]"), bits);
}

// type conversions exercise cast operations in func.C
TEST(Codegen, TypeConversions) {
  EXPECT_TRUE(c().compileFn<bool()>("i2d(42) > 41.9")());
  EXPECT_EQ(c().compileFn<long()>("i2l(42)")(), 42L);
  EXPECT_TRUE(c().compileFn<bool()>("l2d(100L) > 99.9")());
}

// verifyCodeForExpr lowers to IR, checks it and takes it back out again, leaving
// the compiler as it found it (it is what the type-checker fuzzer runs on every input)
TEST(Codegen, VerifyCodeForExpr) {
  cc vc;
  const char* exprs[] = {
    "i2l(42)",
    "(\\x.x+1)(2)",
    "[x*x | x <- [1..5]]",
    "match 1 2 with | 1 y -> y | _ _ -> 0",
    "{x=[1,2,3], y=\\().putStrLn(\"hello world\")}",
    "let f = (\\x.if (x > 0) then x else 0) in f(3)",
  };
  for (const char* e : exprs) {
    ExprPtr x = vc.readExpr(e);
    vc.unsweetenExpression(x); // leave any residual definitions behind before counting
    size_t before = vc.module()->size();
    EXPECT_EQ(vc.verifyCodeForExpr(x), std::string());
    // nothing left but a trapping stub for a function a constant still refers to
    EXPECT_TRUE(vc.module()->size() <= before + 1);
  }

  // an expression that does not type check throws as it would from compileFn
  EXPECT_EXCEPTION(vc.verifyCodeForExpr(vc.readExpr("1 + \"one\"")));

  // and the compiler still works afterwards
  EXPECT_EQ(vc.compileFn<int()>("let f = (\\x.if (x > 0) then x else 0) in f(3)")(), 3);
}

// verifyCodeForFn does the same for the body of a function with arguments, as compileFn
// compiles one (the type-checker fuzzer runs it on an input that uses one of the arguments
// that it offers)
TEST(Codegen, VerifyCodeForFn) {
  cc vc;
  str::seq  names = {"x", "y", "s"};
  MonoTypes tys   = {vc.readMonoType("int"), vc.readMonoType("short"), vc.readMonoType("[char]")};

  const char* exprs[] = {
    "x + 1",
    "s2i(y) + size(s)",
    "apply(\\v.v+x, 1)",                   // an argument captured by a closure
    "sum(mapC(\\v.v+x+s2i(y), [1,2,3]))",
    "apply(\\q.apply(\\r.q+r+x+size(s), 1), 2)",
    "match x s with | 1 \"a\" -> y | _ _ -> 0S",
    "(\\x.x+1)(2)",                        // and one hidden by a variable of the body
    "42",
  };
  for (const char* e : exprs) {
    ExprPtr x = vc.readExpr(e);
    EXPECT_EQ(vc.verifyCodeForFn(names, tys, x), std::string()); // (and leave any residual definitions behind before counting)
    size_t before = vc.module()->size();
    EXPECT_EQ(vc.verifyCodeForFn(names, tys, x), std::string());
    EXPECT_TRUE(vc.module()->size() <= before + 1);
  }

  // an expression that does not type check throws as it would from compileFn
  EXPECT_EXCEPTION(vc.verifyCodeForFn(names, tys, vc.readExpr("x + s")));
  EXPECT_EXCEPTION(vc.verifyCodeForFn(names, tys, vc.readExpr("(\\f.f(x))(\\z.3)")));
  EXPECT_EXCEPTION(vc.verifyCodeForFn(names, MonoTypes(), vc.readExpr("x")));

  // a function of unit needs no name for its argument, as for compileFn
  EXPECT_EQ(vc.verifyCodeForFn(str::seq(), MonoTypes{vc.readMonoType("()")}, vc.readExpr("42")), std::string());

  // and the compiler still works afterwards
  EXPECT_EQ(vc.compileFn<int(int)>("x", "apply(\\v.v+x, 1)")(41), 42);
}

// Translating a type to LLVM recurs into the types it holds and into what its
// type-level applications reduce to. A type built (or decoded from an untrusted
// description) to nest without bound, or an application that reduces to
// itself, is rejected rather than allowed to run the stack out. The types are
// built directly, without the parser, which has nesting bounds of its own.
//
// The bound is on the depth of one translation, and a type that has been
// translated is not translated again, so what a type costs depends on which of
// its parts have been translated before. Each type here is therefore built on a
// leaf of its own that nothing else has translated, which makes its cost
// exactly a level for the leaf and what its wrappers take: one each for a
// structure or a reduction, two for an alias of a structure.
static const size_t translateNestingBound = 1000; // maxTranslateNesting in ctype.C

static MonoTypePtr untranslatedLeaf() {
  static size_t n = 0;
  return OpaquePtr::make("CodegenNestingLeaf" + str::from(n++), 8, false);
}

using WrapType = MonoTypePtr (*)(const MonoTypePtr&);

static MonoTypePtr nestType(size_t levels, WrapType wrap) {
  MonoTypePtr r = untranslatedLeaf();
  for (size_t i = 0; i < levels; ++i) {
    r = wrap(r);
  }
  return r;
}

static MonoTypePtr inArray(const MonoTypePtr& t)    { return arrayty(t); }
static MonoTypePtr inRecord(const MonoTypePtr& t)   { return tuplety(list(primty("long"), t)); }
static MonoTypePtr inFuncArg(const MonoTypePtr& t)  { return MonoTypePtr(Func::make(tuplety(list(t)), primty("int"))); }
static MonoTypePtr inArrayApp(const MonoTypePtr& t) { return tapp(primty("[]"), list(t)); }
// 'CodegenId t' reduces to t, 'CodegenArr t' to [t], and 'CodegenArrAlias t' to 'CodegenArr t'
static MonoTypePtr inIdApp(const MonoTypePtr& t) {
  return tapp(MonoTypePtr(Prim::make("CodegenId", tabs(str::strings("x"), tvar("x")))), list(t));
}
static MonoTypePtr inAliasApp(const MonoTypePtr& t) {
  return tapp(MonoTypePtr(Prim::make("CodegenArr", tabs(str::strings("x"), arrayty(tvar("x"))))), list(t));
}
static MonoTypePtr inAliasOfAliasApp(const MonoTypePtr& t) {
  const MonoTypePtr arr(Prim::make("CodegenArr", tabs(str::strings("x"), arrayty(tvar("x")))));
  return tapp(MonoTypePtr(Prim::make("CodegenArrAlias", tabs(str::strings("x"), tapp(arr, list(tvar("x")))))), list(t));
}

TEST(Codegen, TypeTranslationNestingIsBounded) {
  c(); // the LLVM context that types are translated into

  const size_t n = translateNestingBound;
  const char* refused = "LLVM type translation nests";

  // the type-level reading of '(\x.[x x]) (\x.[x x])', an array of itself
  const MonoTypePtr selfArr(Prim::make("selfArr", tabs(str::strings("x"), arrayty(tapp(tvar("x"), list(tvar("x")))))));
  EXPECT_EXCEPTION_MSG(toLLVM(tapp(selfArr, list(selfArr))), std::runtime_error, refused);

  // and '(\x.x x) (\x.x x)', which reduces to itself without holding anything
  // (as the element type of an array, so that it is translation that reduces
  // it: toLLVM asks first whether its type is unit, and on its own this one is
  // refused there, by the type system's reduction of it)
  const MonoTypePtr selfApp(Prim::make("selfApp", tabs(str::strings("x"), tapp(tvar("x"), list(tvar("x"))))));
  EXPECT_EXCEPTION_MSG(toLLVM(arrayty(tapp(selfApp, list(selfApp)))), std::runtime_error, refused);
  EXPECT_EXCEPTION_MSG(toLLVM(tapp(selfApp, list(selfApp))), std::runtime_error, "does not reduce");

  // structural nesting far past the bound (kept to a few thousand levels:
  // interned types are compacted level by level at exit)
  EXPECT_EXCEPTION_MSG(toLLVM(nestType(3 * n, &inArray)), std::runtime_error, refused);

  // the bound is where it says it is. A structure is a level, so with the leaf
  // n-1 of them translate and n don't, alone or mixed
  EXPECT_TRUE(toLLVM(nestType(n - 1, &inArray)) != nullptr);
  EXPECT_EXCEPTION_MSG(toLLVM(nestType(n, &inArray)), std::runtime_error, refused);
  EXPECT_TRUE(toLLVM(nestType(n - 1, &inRecord)) != nullptr);
  EXPECT_EXCEPTION_MSG(toLLVM(nestType(n, &inRecord)), std::runtime_error, refused);
  EXPECT_TRUE(toLLVM(nestType(n - 1, &inFuncArg)) != nullptr);
  EXPECT_EXCEPTION_MSG(toLLVM(nestType(n, &inFuncArg)), std::runtime_error, refused);
  EXPECT_TRUE(toLLVM(nestType(n - 1, [](const MonoTypePtr& t) { return is<Array>(t) ? inRecord(t) : inArray(t); })) != nullptr);

  // a reduction is a level too: deep types that reduce as they go still
  // translate, up to the same bound
  // (under an array, which is one level, so that the question toLLVM asks
  // first, whether its type is unit, is not asked of the nest: see below)
  EXPECT_TRUE(toLLVM(arrayty(nestType(n - 2, &inIdApp))) != nullptr);
  EXPECT_EXCEPTION_MSG(toLLVM(arrayty(nestType(n - 1, &inIdApp))), std::runtime_error, refused);

  // The nest itself can't be sized: the type system's reduction of it measures
  // what is left of the argument at each step, and runs out of work. That does
  // not make it "not unit". Whether a type can be sized within a bound depends
  // on what was sized before, so an answer given by it could change, and the
  // compiler has to get the same answer for a type each time it asks: the
  // question throws, and so does the translation that asks it.
  //
  // (Well short of that depth it is the steps of the reduction that run out,
  // three to a level: 300 levels are sized and translated, and 400 are not,
  // which translated before a type that couldn't be sized was refused.)
  EXPECT_EXCEPTION_MSG(sizeOf(nestType(400, &inIdApp)), std::runtime_error, "does not reduce");
  EXPECT_EXCEPTION_MSG(toLLVM(nestType(400, &inIdApp)), std::runtime_error, "does not reduce");
  EXPECT_TRUE(toLLVM(arrayty(nestType(400, &inIdApp))) != nullptr);
  EXPECT_TRUE(sizeOf(nestType(300, &inIdApp)) > 0);
  EXPECT_TRUE(toLLVM(nestType(300, &inIdApp)) != nullptr);

  const MonoTypePtr idNest = nestType(n - 1, &inIdApp);
  EXPECT_EXCEPTION_MSG(sizeOf(idNest), std::runtime_error, "Type-level reduction visits more than");
  EXPECT_EXCEPTION_MSG(isUnit(idNest), std::runtime_error, "Type-level reduction visits more than");
  EXPECT_EXCEPTION_MSG(toLLVM(idNest), std::runtime_error, "Type-level reduction visits more than");

  // so a level that is an alias for a structure counts twice (the application,
  // then what it reduces to), and reaches the bound at half the nesting
  EXPECT_TRUE(toLLVM(nestType((n - 1) / 2, &inArrayApp)) != nullptr);
  EXPECT_EXCEPTION_MSG(toLLVM(nestType((n - 1) / 2 + 1, &inArrayApp)), std::runtime_error, refused);
  EXPECT_TRUE(toLLVM(nestType((n - 1) / 2, &inAliasApp)) != nullptr);
  EXPECT_EXCEPTION_MSG(toLLVM(nestType((n - 1) / 2 + 1, &inAliasApp)), std::runtime_error, refused);

  // and an alias for an alias three times, at a third: deeper chains of
  // aliases are refused sooner, not translated unbounded
  EXPECT_TRUE(toLLVM(nestType((n - 1) / 3, &inAliasOfAliasApp)) != nullptr);
  EXPECT_EXCEPTION_MSG(toLLVM(nestType((n - 1) / 3 + 1, &inAliasOfAliasApp)), std::runtime_error, refused);

  // applying a type function substitutes into its body, which recurs as deep
  // as the body nests (and, where an argument has variables of its own, on
  // into the arguments), so that counts against the bound as well: a function
  // whose body nests too deeply is refused before it is applied
  //
  // (these are arrays, and no deeper than it takes: toLLVM asks for the size of
  // each of these types first, and the type system's own reduction walks them
  // on this thread, at 1.7KB of stack a level in an unoptimized build with
  // AddressSanitizer)
  const char* refusedApp = "levels deep in applying a type function";
  MonoTypePtr deepBody = tvar("x");
  for (size_t i = 0; i < n; ++i) {
    deepBody = arrayty(deepBody);
  }
  const MonoTypePtr deepFn(Prim::make("CodegenDeepBody", tabs(str::strings("x"), deepBody)));
  EXPECT_EXCEPTION_MSG(toLLVM(tapp(deepFn, list(untranslatedLeaf()))), std::runtime_error, refusedApp);

  // an argument with no variables in it is put where the body has its
  // variable without being walked, however deep it is: one just short of the
  // bound comes through an alias, and one past it is refused by its own
  // translation
  EXPECT_TRUE(toLLVM(inIdApp(nestType(n - 2, &inArray))) != nullptr);
  EXPECT_EXCEPTION_MSG(toLLVM(inIdApp(nestType(n, &inArray))), std::runtime_error, refused);

  // an argument with a variable in it is walked, so its depth counts:
  // 'CodegenFst t b' reduces to t, and is refused where t nests too deeply
  // for the walk although it has been translated (so that translating it
  // again would cost nothing)
  const MonoTypePtr fst(Prim::make("CodegenFst", tabs(str::strings("x", "y"), tvar("x"))));
  const MonoTypePtr shallow = nestType(10, &inRecord);
  EXPECT_TRUE(toLLVM(tapp(fst, list(shallow, tvar("b")))) == toLLVM(shallow));
  const MonoTypePtr walked = nestType(n - 1, &inArray);
  EXPECT_TRUE(toLLVM(walked) != nullptr);
  EXPECT_TRUE(toLLVM(inIdApp(walked)) == toLLVM(walked));
  EXPECT_EXCEPTION_MSG(toLLVM(tapp(fst, list(walked, tvar("b")))), std::runtime_error, refusedApp);

  // the guard is released after a rejection, and ordinary types are untouched
  EXPECT_TRUE(toLLVM(tuplety(list(primty("int"), arrayty(primty("char"))))) != nullptr);

  // the bound is on one translation, not on the type: a type nested twice as
  // deep as the bound translates once its inner half has been
  MonoTypePtr half = nestType(n - 1, &inArray);
  MonoTypePtr whole = half;
  for (size_t i = 0; i < n; ++i) {
    whole = arrayty(whole);
  }
  EXPECT_EXCEPTION_MSG(toLLVM(whole), std::runtime_error, refused);
  EXPECT_TRUE(toLLVM(half) != nullptr);
  EXPECT_TRUE(toLLVM(whole) != nullptr);

  // The work of a step is bounded as well as its depth. Carried on into
  // arguments that name one another's variables, one substitution visits 2^n
  // nodes for n arguments -- 'v0' for '(v1 * v1)', 'v1' for '(v2 * v2)', ... --
  // and translation made that substitution with no bound on it. (As the
  // element type of an array, so that it is translation that reduces it and
  // not the question of its size before that; and pairs, so that what it
  // reduces to is a type that an array can hold.)
  auto doubling = [](size_t k) {
    str::seq  vns;
    MonoTypes args;
    for (size_t i = 0; i <= k; ++i) {
      vns.push_back("v" + str::from(i));
    }
    for (size_t i = 1; i <= k; ++i) {
      args.push_back(tuplety(list(tvar(vns[i]), tvar(vns[i]))));
    }
    args.push_back(primty("int"));
    return tapp(primty("CodegenDoublingStep", tabs(vns, tvar(vns[0]))), args);
  };
  const MonoTypePtr d10 = doubling(10);
  EXPECT_TRUE(toLLVM(arrayty(d10)) != nullptr);
  const size_t charged10 = reductionWorkStats().lastCharged;
  EXPECT_TRUE(charged10 > (1U << 11) && charged10 < maxReductionWork / 4);
  // (it reduced to 2^10 ints)
  EXPECT_EQ(sizeOf(d10), static_cast<unsigned int>(sizeof(int) << 10));

  const MonoTypePtr d16 = arrayty(doubling(16));
  EXPECT_EXCEPTION_MSG(toLLVM(d16), std::runtime_error, "Type-level reduction visits more than");
}

// The bound is only a defense if reaching it fits on the stack. It is sized to
// take about half of the 512KB that a thread other than the main one gets by
// default on macOS, in an optimized build (see maxTranslateNesting in ctype.C),
// so here translations that run right up to the bound, and into it, are run on
// a thread with that much stack: along the costliest path (a function type
// nested in a parameter of another), through records, and through a type-level
// application that reduces to itself, which is what a hostile description
// would use. If the frames that recur grow, or the bound is raised without
// regard to them, this overflows the stack rather than failing the test.
//
// An unoptimized build takes about 750 bytes a level along the costliest path
// (three times what an optimized one does), and AddressSanitizer pads every
// frame with redzones: unoptimized, with it, a level takes 3.1KB. Those builds
// get the stack that they need instead (the bound is reached within 763KB of
// the 2MB, and within 3.1MB of the 6MB), so what is checked there is only that
// the bound fits a stack smaller than the 8MB a main thread has.
#if defined(__SANITIZE_ADDRESS__)
#define HOBBES_TEST_ASAN 1
#elif defined(__has_feature)
#if __has_feature(address_sanitizer)
#define HOBBES_TEST_ASAN 1
#endif
#endif
#if defined(HOBBES_TEST_ASAN)
static const size_t translateTestStackSize = 6 * 1024 * 1024;
#elif defined(__OPTIMIZE__)
static const size_t translateTestStackSize = 512 * 1024;
#else
static const size_t translateTestStackSize = 2 * 1024 * 1024;
#endif

// run a function of a type on a thread with a stack of a given size, for the
// error if there is one
static std::string onAThreadWithStack(size_t stackSize, void (*f)(const MonoTypePtr&), const MonoTypePtr& ty) {
  struct Run {
    void (*f)(const MonoTypePtr&);
    MonoTypePtr ty;
    std::string error;
  } run{f, ty, ""};

  pthread_attr_t attr;
  if (pthread_attr_init(&attr) != 0) {
    return "failed to set up a thread";
  }
  if (pthread_attr_setstacksize(&attr, stackSize) != 0) {
    pthread_attr_destroy(&attr);
    return "failed to set the stack size of a thread";
  }
  auto body = [](void* p) -> void* {
    auto* r = static_cast<Run*>(p);
    try {
      r->f(r->ty);
    } catch (const std::exception& ex) {
      r->error = ex.what();
    }
    return nullptr;
  };
  pthread_t t;
  if (pthread_create(&t, &attr, body, &run) != 0) {
    pthread_attr_destroy(&attr);
    return "failed to start a thread";
  }
  pthread_join(t, nullptr);
  pthread_attr_destroy(&attr);

  return run.error;
}

// translate a type on a thread with a small stack, for the error if it has one
static std::string translateOnASmallStack(const MonoTypePtr& ty) {
  const std::string error = onAThreadWithStack(translateTestStackSize, [](const MonoTypePtr& t) {
    if (toLLVM(t) == nullptr) {
      throw std::runtime_error("translated to nothing");
    }
  }, ty);
  return error.empty() ? std::string("translated") : error;
}

// One translation has one budget for the work of the reductions it makes, as one
// layout has, and the sizes that it asks for are on the same budget. The types
// are small and flat (see TypeInf/LayoutSharesOneReductionWorkBudget): what is
// checked is the count.
static MonoTypes codegenWideApps(const std::string& fn, bool sized, size_t n) {
  static const MonoTypePtr wide = []() {
    Record::Members ms;
    for (size_t i = 0; i < 1000; ++i) {
      ms.push_back(Record::Member("f" + str::from(i), primty("int")));
    }
    return Record::make(ms);
  }();
  const MonoTypePtr len  = sized ? tlong(1) : tlong(0);
  const MonoTypePtr body = tuplety(list(FixedArray::make(tvar("x"), len), tvar("y")));
  const MonoTypePtr f    = primty(fn.c_str(), tabs(str::strings("x", "y"), body));

  MonoTypes r;
  for (size_t i = 0; i < n; ++i) {
    r.push_back(tapp(f, list(wide, FixedArray::make(FixedArray::make(primty("char"), tlong(static_cast<long>(i))), len))));
  }
  return r;
}

static MonoTypePtr codegenVariant(const MonoTypes& tys) {
  Variant::Members ms;
  for (size_t i = 0; i < tys.size(); ++i) {
    ms.push_back(Variant::Member("c" + str::from(i), tys[i], static_cast<unsigned int>(i)));
  }
  return Variant::make(ms);
}

TEST(Codegen, TypeTranslationSharesOneReductionWorkBudget) {
  c();

  // one application: sized (the type system's reduction, which measures its
  // arguments), then translated (translation's own, which need not)
  EXPECT_TRUE(sizeOf(codegenWideApps("CodegenWideSized", true, 1)[0]) > 0);
  const size_t sizing = reductionWorkStats().lastCharged;
  EXPECT_TRUE(toLLVM(codegenWideApps("CodegenWideOne", true, 1)[0]) != nullptr);
  const size_t one = reductionWorkStats().lastCharged;
  EXPECT_TRUE(one > sizing && one < sizing + 100);

  // a list of them (the parameters of a function) is one translation
  EXPECT_EQ(toLLVM(codegenWideApps("CodegenWideList", true, 100), true).size(), static_cast<size_t>(100));
  EXPECT_EQ(reductionWorkStats().lastCharged, 100 * one);

  // and more than the budget affords is refused, where each alone is 1/400th
  // of it
  EXPECT_TRUE(600 * sizing > maxReductionWork);
  EXPECT_EXCEPTION_MSG(toLLVM(codegenWideApps("CodegenWideListOfSixHundred", true, 600), true), std::runtime_error, "Type-level reduction visits more than");
  EXPECT_EXCEPTION_MSG(toLLVM(codegenVariant(codegenWideApps("CodegenWideVariant", true, 600))), std::runtime_error, "Type-level reduction visits more than");
}

// The parameters of a function are left out of its LLVM type where they are
// unit, and the arguments are left out where it is called, by asking the same
// question again. A type that is unit, and more work to size than one budget
// affords, was "not unit" the first time and unit the next (what the first
// attempt finished is remembered): one parameter in the type, and no argument.
TEST(Codegen, UnitParametersAreDecidedOnceOrNotAtAll) {
  c();

  const MonoTypePtr u = FixedArray::make(codegenVariant(codegenWideApps("CodegenWideUnit", false, 600)), tlong(0));
  const MonoTypes params = list(primty("int"), u);

  size_t translated = 0;
  for (size_t i = 0; i < 4; ++i) {
    try {
      // (whenever there is an answer, it is the one answer)
      EXPECT_EQ(toLLVM(params, true).size(), static_cast<size_t>(1));
      EXPECT_TRUE(isUnit(u));
      ++translated;
    } catch (const std::runtime_error& ex) {
      EXPECT_TRUE(std::string(ex.what()).find("Type-level reduction visits more than") != std::string::npos);
      EXPECT_EQ(i, static_cast<size_t>(0));
    }
  }
  EXPECT_EQ(translated, static_cast<size_t>(3));
  EXPECT_TRUE(toLLVM(u, true)->isVoidTy());
}

TEST(Codegen, TypeTranslationAtTheNestingBoundFitsOnASmallStack) {
  c();

  const size_t n = translateNestingBound;
  const std::string refused = "LLVM type translation nests";

  // as deep as the bound allows, and translated
  EXPECT_EQ(translateOnASmallStack(nestType(n - 1, &inFuncArg)), std::string("translated"));
  EXPECT_EQ(translateOnASmallStack(nestType(n - 1, &inRecord)),  std::string("translated"));
  EXPECT_EQ(translateOnASmallStack(arrayty(nestType(n - 2, &inIdApp))), std::string("translated"));

  // past it, and refused from the full depth of the bound
  EXPECT_TRUE(translateOnASmallStack(nestType(2 * n, &inFuncArg)).find(refused) != std::string::npos);
  EXPECT_TRUE(translateOnASmallStack(nestType(2 * n, &inRecord)).find(refused) != std::string::npos);

  const MonoTypePtr selfApp(Prim::make("selfApp", tabs(str::strings("x"), tapp(tvar("x"), list(tvar("x"))))));
  EXPECT_TRUE(translateOnASmallStack(arrayty(tapp(selfApp, list(selfApp)))).find(refused) != std::string::npos);
  const MonoTypePtr selfArr(Prim::make("selfArr", tabs(str::strings("x"), arrayty(tapp(tvar("x"), list(tvar("x")))))));
  EXPECT_TRUE(translateOnASmallStack(tapp(selfArr, list(selfArr))).find(refused) != std::string::npos);

  // A reduction substitutes into the body of a type function, and that recurs
  // into the body, and into arguments that have variables in them, uncounted
  // by the levels of translation: it is refused where it would recur deeper
  // than translation has room left for. These are types nested deeper than
  // any description decodes to (maxDecodeNesting is 2000 levels, and a level
  // here is two), in the costliest shape, so that walking one takes more
  // stack than there is: as an argument (which is not walked: it has no
  // variables in it), as an argument beside one with a variable (which is
  // refused), and as the body of the function (likewise).
  //
  // toLLVM first asks the type system for the size of the type, to tell
  // whether it is unit, and for an application that is a reduction of the type
  // system's own (repType), with bounds of its own that are not sized for this
  // stack: for the first of these types it takes 606KB in an optimized build
  // (and 8.4MB unoptimized with AddressSanitizer, more than a main thread
  // has). That is not what is tested here, so each type is sized on a thread
  // with room for it first; the reduction is remembered, and what then runs
  // on the small stack is translation and the reductions that translation
  // makes.
  const size_t deep = 1990;
  const MonoTypePtr fst(Prim::make("CodegenFst", tabs(str::strings("x", "y"), tvar("x"))));
  MonoTypePtr deepBody = tvar("x");
  for (size_t i = 0; i < deep / 2; ++i) {
    deepBody = inFuncArg(deepBody);
  }
  const MonoTypePtr deepFn(Prim::make("CodegenDeepFuncBody", tabs(str::strings("x"), deepBody)));

  const MonoTypePtr throughAlias[] = {
    inIdApp(nestType(deep, &inFuncArg)),
    tapp(fst, list(nestType(deep, &inFuncArg), tvar("b"))),
    tapp(deepFn, list(untranslatedLeaf()))
  };
  for (const auto& ty : throughAlias) {
    // (and if it could not be, the small stack is not the place to find out)
    EXPECT_EQ(onAThreadWithStack(64 * 1024 * 1024, [](const MonoTypePtr& t) { sizeOf(t); }, ty), std::string());
    EXPECT_TRUE(translateOnASmallStack(ty).find(refused) != std::string::npos);
  }
}

// The code generator opens a scope for the arguments of each function it
// compiles, and writes the function's instructions through one builder. A
// thread that left it there without unwinding (hi, interrupted) left the
// scopes open -- a later expression that used the name of an argument of an
// abandoned function was compiled to read that argument, since local scopes
// are looked in before the globals -- and left the builder writing into the
// abandoned function. jitcc::abandonInterruptedWork closes the scopes and
// points the builder at a block that belongs to no function. (Nothing jumps
// here, and no signal is sent: the scopes are opened and the builder moved as
// the abandoned frames would have left them.)
TEST(Codegen, AbandonedCodeGenerationScopesAreClosed) {
  hlock _;
  cc c;
  jitcc j(c.typeEnv());
  EXPECT_EQ(j.scopeDepth(), static_cast<size_t>(1));

  llvm::Function* f = j.allocFunction("abandonedFn", MonoTypes(), primty("unit"));
  EXPECT_TRUE(f != nullptr);
  llvm::BasicBlock* body = withContext([&](llvm::LLVMContext& ctx) {
    llvm::BasicBlock* bb = llvm::BasicBlock::Create(ctx, "entry", f);
    j.builder()->SetInsertPoint(bb);
    return bb;
  });
  j.pushScope();
  j.bindScope("abandonedArg", f);
  j.pushScope();
  EXPECT_EQ(j.scopeDepth(), static_cast<size_t>(3));

  EXPECT_TRUE(j.isDefined("abandonedArg"));

  j.abandonInterruptedWork();
  EXPECT_EQ(j.scopeDepth(), static_cast<size_t>(1));
  EXPECT_TRUE(!j.isDefined("abandonedArg"));

  // a compilation that was live, and carries on, closes its scopes again: the
  // one that globals are bound in stays
  j.popScope();
  j.popScope();
  EXPECT_EQ(j.scopeDepth(), static_cast<size_t>(1));

  llvm::BasicBlock* at = j.builder()->GetInsertBlock();
  EXPECT_TRUE(at != nullptr);
  EXPECT_TRUE(at != body);
  EXPECT_TRUE(at->getParent() == nullptr);
}
