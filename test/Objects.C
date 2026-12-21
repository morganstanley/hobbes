
#include <hobbes/hobbes.H>
#include "test.H"
#include <sstream>

using namespace hobbes;

// classes for testing member function binding
class Top {
public:
  Top(int x, double y, int z) : x(x), y(y), z(z) { }

  virtual int foo(int, double, char) = 0;

  int    getX() const { return this->x; }
  double getY() const { return this->y; }
  int    getZ() const { return this->z; }
private:
  int    x;
  double y;
  int    z;
};

class Left : public virtual Top {
public:
  Left(int x, double y, int z) : Top(x, y, z) { }

  int foo(int,double,char) override { return 10; }
  int bar()                { return 1111; }
};

class Right : public virtual Top {
public:
  Right(int x, double y, int z) : Top(x, y, z) { }

  int foo(int,double,char) override { return 20; }
  int baz()                { return 2222; }
};

class Bottom : public Left, public Right {
public:
  Bottom(int x, double y, int z) : Top(x, y, z), Left(x*z, y*y, z*x), Right(x*x, y*y, z*z) { }

  int foo(int,double,char) override { return 30; }
  int zzz()                { return 3333; }
};

// verify compilation of array access + subtyping (which was once very wrong)
class ArrObjV {
public:
  int age() {
    return 42;
  }
};

array<ArrObjV*>* arrobjs(int n) {
  return makeArray<ArrObjV*>(n);
}

// verify compilation of simple single-inheritance
class SIBase {
public:
  virtual ~SIBase() = default;

  virtual int doblah() {
    return 42;
  }

  void doit() {
  }
};

class SIDerived : public SIBase {
public:
  int doblah() override {
    return 20;
  }
};

static cc& c() {
  static cc x;
  static bool i = false;
  if (!i) {
    i = true;

    // init bindings
    x.bind("aoage",   memberfn(&ArrObjV::age));
    x.bind("arrobjs", &arrobjs);

    static Left*   l = new Left  (1, 2.0, 3);
    static auto*  r = new Right (4, 5.0, 6);
    static auto* b = new Bottom(7, 8.0, 9);

    x.bind("foo",  memberfn(&Top::foo));
    x.bind("getX", memberfn(&Top::getX));
    x.bind("getY", memberfn(&Top::getY));
    x.bind("getZ", memberfn(&Top::getZ));

    x.bind("bar", memberfn(&Left::bar));
    x.bind("baz", memberfn(&Right::baz));
    x.bind("zzz", memberfn(&Bottom::zzz));

    x.bind("l", l);
    x.bind("r", r);
    x.bind("b", b);

    static auto* sid = new SIDerived();
    x.bind("doblah", memberfn(&SIBase::doblah));
    x.bind("doit",   memberfn(&SIBase::doit));
    x.bind("sid",    sid);

// disable implicit coercions under clang -- for now it seems
// to be impossible to get __class_info details out of
// clang's RTTI like we do with GCC
#ifndef __clang__
    compile(&x, x.readModule(
      "class ObjReader a b where\n"
      "  objRead :: (a, b) -> [char]\n"
      "instance ObjReader <Bottom> int where\n"
      "  objRead b _ = show(b.getX())\n"
      "instance ObjReader <Bottom> double where\n"
      "  objRead b _ = show(b.getY())\n"
      "instance (Show a) => ObjReader () a where\n"
      "  objRead _ i = show(i)\n"
    ));
#endif
  }
  return x;
}

#ifndef __clang__
TEST(Objects, Inheritance) {
  EXPECT_TRUE(c().compileFn<bool()>("l.foo(42, 3.14159, 'c') == 10")());
  EXPECT_TRUE(c().compileFn<bool()>("r.foo(42, 3.14159, 'c') == 20")());
  EXPECT_TRUE(c().compileFn<bool()>("b.foo(42, 3.14159, 'c') == 30")());

  EXPECT_TRUE(c().compileFn<bool()>("l.getX() == 1")());
  EXPECT_TRUE(c().compileFn<bool()>("r.getX() == 4")());
  EXPECT_TRUE(c().compileFn<bool()>("b.getX() == 7")());

  EXPECT_TRUE(c().compileFn<bool()>("l.getY() == 2.0")());
  EXPECT_TRUE(c().compileFn<bool()>("r.getY() == 5.0")());
  EXPECT_TRUE(c().compileFn<bool()>("b.getY() == 8.0")());

  EXPECT_TRUE(c().compileFn<bool()>("l.getZ() == 3")());
  EXPECT_TRUE(c().compileFn<bool()>("r.getZ() == 6")());
  EXPECT_TRUE(c().compileFn<bool()>("b.getZ() == 9")());

  EXPECT_TRUE(c().compileFn<bool()>("l.bar() == 1111")());
  EXPECT_TRUE(c().compileFn<bool()>("r.baz() == 2222")());
  EXPECT_TRUE(c().compileFn<bool()>("b.zzz() == 3333")());

  EXPECT_TRUE(c().compileFn<bool()>("sid.doblah() == 20")());

  // a local variable bound to a method still applies it through a base class
  EXPECT_TRUE(c().compileFn<bool()>("(let f = foo in f(b, 42, 3.14159, 'c')) == 30")());
  EXPECT_TRUE(c().compileFn<bool()>("(match foo with | f -> f(b, 42, 3.14159, 'c')) == 30")());
  EXPECT_TRUE(c().compileFn<bool()>("(let f = baz in f(b)) == 2222")());
  EXPECT_TRUE(c().compileFn<bool()>("(let f = getY in f(b)) == 8.0")());
  EXPECT_TRUE(c().compileFn<bool()>("(let f = getZ in f(b)) == 9")());
  EXPECT_TRUE(c().compileFn<bool()>("(let f = foo in let g = f in g(b, 42, 3.14159, 'c')) == 30")());
  EXPECT_TRUE(c().compileFn<bool()>("(match (foo, baz) with | (f, g) -> f(b, 42, 3.14159, 'c') + g(b)) == 2252")());
}

TEST(Objects, Using) {
  Bottom b(7, 8.0, 9);
  EXPECT_TRUE((c().compileFn<bool(const Bottom*)>("b", "do { b.bar(); b.baz(); objRead(b, 10); objRead(b, 3.14159); return objRead(b, 42) == \"7\" }")(&b)));
}
#endif

TEST(Objects, Arrays) {
  EXPECT_EQ(c().compileFn<int()>("aoage((arrobjs(9))[0])")(), 42);
}

class Undef;
size_t undefCount(const Undef*) { return 42; }

TEST(Objects, FwdDecl) {
  c().bind("undefCount", &undefCount);
  EXPECT_EQ((c().compileFn<size_t(const Undef*)>("u", "undefCount(u)")(reinterpret_cast<const Undef*>(0))), size_t(42));
}

#ifndef __clang__
class Base {
public:
  int x;
  int getBaseX() { return this->x; }
};
class Offset {
public:
  int y;
};
class Derived : public Base, public Offset {
public:
  Derived() { this->y = 0; this->x = 42; }
  virtual int off() { return 20; }
};
TEST(Objects, ThroughVarRef) {
  static Derived d;
  c().bind("testObj", &d);
  c().bind("getBaseX", memberfn(&Derived::getBaseX)); // <-- should infer Base::getBaseX instead of Derived, since that's where getBaseX is introduced
  c().define("indGetX", "getBaseX");
  EXPECT_EQ(c().compileFn<int()>("indGetX(testObj)")(), 42);
}
#endif

#ifndef __clang__
// a derived object passed to a method of a base at a non-zero offset must have
// its pointer adjusted exactly once, however the method is referred to
class PA {
public:
  int a = 11;
  int getA() { return this->a; }
};
class PB {
public:
  int bb = 22;
  int getB() { return this->bb; }
};
class PD : public PA, public PB {
public:
  int cc = 33;
  int getC() { return this->cc; }
};
static int pdSelf(PD* p) { return p->cc; }
static int pdBoth(PD* p, PB* q) { return p->cc * 100 + q->bb; }
static cc& pdc() {
  static bool i = false;
  if (!i) {
    i = true;
    static PD pd;
    c().bind("pd", &pd);
    c().bind("pdGetA", memberfn(&PD::getA));
    c().bind("pdGetB", memberfn(&PD::getB));
    c().bind("pdGetC", memberfn(&PD::getC));
    c().bind("pdSelf", &pdSelf);
    c().bind("pdBoth", &pdBoth);
  }
  return c();
}
TEST(Objects, MethodThroughExpr) {
  // method named directly
  EXPECT_EQ(pdc().compileFn<int()>("pdGetA(pd)")(), 11);
  EXPECT_EQ(pdc().compileFn<int()>("pdGetB(pd)")(), 22);
  EXPECT_EQ(pdc().compileFn<int()>("pdGetC(pd)")(), 33);

  // method produced by an expression
  EXPECT_EQ(pdc().compileFn<int()>("(if true then pdGetB else pdGetB)(pd)")(), 22);
  EXPECT_EQ(pdc().compileFn<int()>("(pdGetB :: (<PD>) -> int)(pd)")(), 22);
  EXPECT_EQ(pdc().compileFn<int()>("[pdGetB, pdGetB][0](pd)")(), 22);
  EXPECT_EQ(pdc().compileFn<int()>("{f=pdGetB}.f(pd)")(), 22);
  EXPECT_EQ(pdc().compileFn<int()>("(\\x.pdGetB)(1)(pd)")(), 22);
  EXPECT_EQ(pdc().compileFn<int()>("let f = pdGetB in f(pd)")(), 22);
  EXPECT_EQ(pdc().compileFn<int()>("(let f = pdGetB in f)(pd)")(), 22);
  EXPECT_EQ(pdc().compileFn<int()>("let f = pdGetB in (if true then f else f)(pd)")(), 22);
  EXPECT_EQ(pdc().compileFn<int()>("(if true then pdGetA else pdGetA)(pd)")(), 11);
  EXPECT_EQ(pdc().compileFn<int()>("(if true then pdGetC else pdGetC)(pd)")(), 33);

  // only the arguments that a function takes as a base are adjusted
  EXPECT_EQ(pdc().compileFn<int()>("pdBoth(pd, pd)")(), 3322);
  EXPECT_EQ(pdc().compileFn<int()>("(if true then pdBoth else pdBoth)(pd, pd)")(), 3322);
  EXPECT_EQ(pdc().compileFn<int()>("(if pdGetB(pd) == 22 then pdSelf else pdSelf)(pd)")(), 33);

  // the same through a virtual base, and through single inheritance
  EXPECT_TRUE(c().compileFn<bool()>("(if true then getY else getY)(b) == 8.0")());
  EXPECT_EQ(c().compileFn<int()>("(if true then getZ else getZ)(b)")(), 9);
  EXPECT_EQ(c().compileFn<int()>("[getZ, getZ][0](b)")(), 9);
  EXPECT_EQ(c().compileFn<int()>("(if \"ab\" == \"ab\" then doblah else doblah)(sid)")(), 20);
}
#endif

// 'x.f(y)', where 'x' has no field 'f', is the call 'f(x, y)' of the function 'f', and it is made by name.
// A variable of the program that is named 'f' must not be what that call reaches. The variables of patterns
// ('let', 'match', function arguments) never were, as they are renamed where they are bound; the variables of
// 'case' and 'unpack', the arguments of a definition or of a compiled function, the named groups of a regex and
// the variables of terms built here kept the names they were written with, and were called in place of the
// function. They are compiled under names that no program can write (see hideLocalNames in lang/expr.C).
static int addHundred(int x) { return x + 100; }
static int timesTwo(int x) { return x * 2; }

static cc& fc() {
  static bool i = false;
  if (!i) {
    i = true;
    c().bind("addHundred", &addHundred);
    c().bind("timesTwo",   &timesTwo);
  }
  return c();
}

static std::string strOf(const std::string& expr) {
  return makeStdString(fc().compileFn<const array<char>*()>(expr)());
}

// (each of these crashed when it ran)
TEST(Objects, MethodCallUnderCaseVariableOfItsName) {
  EXPECT_EQ(fc().compileFn<int()>("case (|A=\"x\"|::|A:[char],B:int|) of |A:addHundred = (3).addHundred(), B:x = 0|")(), 103);
  EXPECT_EQ(fc().compileFn<int()>("case (|addHundred=\"x\"|::|addHundred:[char],B:int|) of |addHundred = (3).addHundred(), B = 0|")(), 103);
  EXPECT_EQ(fc().compileFn<int()>("case (|A=\"x\"|::|A:[char],B:int|) of |A:addHundred = (3).addHundred() + (if (size(addHundred) == 1L) then 1 else 0), B:x = 0|")(), 104);

  // a variable named like the instance function that an overloaded function is replaced by
  EXPECT_EQ(strOf("case (|A=\"x\"|::|A:[char],B:int|) of |A:showInt = (3).show(), B:x = \"\"|"), "3");
  EXPECT_EQ(strOf("case (|A=\"x\"|::|A:[char],B:int|) of |A:showInt = show(3) ++ showInt, B:x = \"\"|"), "3x");
}

TEST(Objects, MethodCallUnderUnpackVariableOfItsName) {
  EXPECT_EQ(fc().compileFn<int()>("unpack addHundred = (let y = 1 in \\x.(x::int)+y) in (3).addHundred()")(), 103);
  EXPECT_EQ(fc().compileFn<int()>("unpack addHundred = (let y = 1 in \\x.(x::int)+y) in addHundred.0(addHundred.1, (3).addHundred())")(), 104);
}

// (each of these crashed the compiler, where the argument wasn't a function that could be called as the method would be)
TEST(Objects, MethodCallUnderDefinitionArgumentOfItsName) {
  compile(&fc(), fc().readModule(
    "showSecondArg show x = x.show()\n"
    "showUnderInstFnName showInt x = x.show()\n"
    "class MethodsUnderArgs a where\n"
    "  muaFirst  :: a -> int\n"
    "  muaSecond :: (a, int) -> int\n"
    "instance MethodsUnderArgs int where\n"
    "  muaFirst addHundred = addHundred.addHundred()\n"
    "  muaSecond x timesTwo = x.timesTwo() + timesTwo\n"
    "instance (Show a) => MethodsUnderArgs [a] where\n"
    "  muaFirst show = if (show[0].show() == \"123\") then 3 else 0\n"
    "  muaSecond xs n = n\n"
  ));
  EXPECT_EQ(strOf("showSecondArg(1, 2)"), "2");
  EXPECT_EQ(strOf("showSecondArg(\"a\", 2.5)"), "2.5");
  EXPECT_EQ(strOf("showSecondArg(1, [1,2])"), "[1, 2]");
  EXPECT_EQ(strOf("showUnderInstFnName(1, 2)"), "2");

  EXPECT_EQ(fc().compileFn<int()>("muaFirst(5)")(), 105);
  EXPECT_EQ(fc().compileFn<int()>("muaSecond(1, 10)")(), 12);
  EXPECT_EQ(fc().compileFn<int()>("muaFirst([123, 4])")(), 3);
}

// A method call is a call of the function, also where the variable of its name could have been called as it would be.
// (These ran before the variables were renamed, and called the variable: they returned 4, 2, 11 and "hi".
//  A method call can't be used to call a local variable otherwise: with no function of its name, it is an error.)
TEST(Objects, MethodCallIsNotACallOfALocalFunction) {
  EXPECT_EQ(fc().compileFn<int()>("case (|A=(\\x.x+1)|::|A:(int)->int,B:int|) of |A:addHundred = (3).addHundred(), B:x = 0|")(), 103);

  compile(&fc(), fc().readModule(
    "argNamedAddHundred x addHundred = x.addHundred()\n"
    "argNamedTimesTwo x timesTwo = x.timesTwo()\n"
    "argNamedShow show x = x.show()\n"
    "argCalledByName x addHundred = addHundred(x)\n"
    "argNamedLikeNothing x someFnArg = x.someFnArg()\n"
  ));
  EXPECT_EQ(fc().compileFn<int()>("argNamedAddHundred(1, (\\x.x+1)::(int)->int)")(), 101);
  EXPECT_EQ(fc().compileFn<int()>("argNamedTimesTwo(1, (\\x.x+10)::(int)->int)")(), 2);
  EXPECT_EQ(strOf("argNamedShow((\\x.\"hi\")::(int)->[char], 2)"), "2");

  // the argument is still what its own name calls (always was)
  EXPECT_EQ(fc().compileFn<int()>("argCalledByName(1, (\\x.x+1)::(int)->int)")(), 2);
  EXPECT_EQ(fc().compileFn<int()>("case (|A=(\\x.x+1)|::|A:(int)->int,B:int|) of |A:addHundred = addHundred(3), B:x = 0|")(), 4);

  // and a method call never reached a variable where no function has its name (always was)
  EXPECT_EXCEPTION_MSG(fc().compileFn<int()>("argNamedLikeNothing(1, (\\x.x+1)::(int)->int)"), std::exception, "int.someFnArg");
  EXPECT_EXCEPTION_MSG(fc().compileFn<int()>("case (|A=(\\x.x+1)|::|A:(int)->int,B:int|) of |A:someFnArg = (3).someFnArg(), B:x = 0|"), std::exception, "int.someFnArg");
}

// guards: these all passed before the variables of 'case', 'unpack' and definitions were renamed, and are here so
// that renaming them changes nothing else
TEST(Objects, RenamedVariablesKeepTheirScopes) {
  // an overloaded function was never hidden by a variable of its name
  EXPECT_EQ(strOf("case (|A=\"x\"|::|A:[char],B:int|) of |A:show = (3).show(), B:x = \"\"|"), "3");
  EXPECT_EQ(strOf("case (|A=\"x\"|::|A:[char],B:int|) of |A:show = (3).show() ++ show, B:x = \"\"|"), "3x");
  EXPECT_EQ(fc().compileFn<int()>("unpack f = (let y = 1 in \\x.(x::int)+y) in (3).addHundred()")(), 103);

  // 'case' variables: one name in every binding, a constructor's name as its variable, a default, and shadowing by and
  // of the other binders
  EXPECT_EQ(fc().compileFn<int()>("case (|B=5|::|A:int,B:int|) of |A:x = x, B:x = x + 1|")(), 6);
  EXPECT_EQ(fc().compileFn<int()>("case (|A=1|::|A:int,B:int|) of |A = A + 1, B = B|")(), 2);
  EXPECT_EQ(fc().compileFn<int()>("case (|B=5|::|A:int,B:int|) of |A:x = x| default 77")(), 77);
  EXPECT_EQ(fc().compileFn<int()>("(\\v.case v of |0:x = x + 1, 1:y = 0|)(|0=4|::(int+int))")(), 5);
  EXPECT_EQ(fc().compileFn<int()>("case (|A=1|::|A:int,B:int|) of |A:x = (case (|A=x+1|::|A:int,B:int|) of |A:x = x * 10, B:y = x|), B:x = 0|")(), 20);
  EXPECT_EQ(fc().compileFn<int()>("case (|A=1|::|A:int,B:int|) of |A:x = (case (|B=x+1|::|A:int,B:int|) of |A:x = x * 10, B:y = x + y|), B:x = 0|")(), 3);
  EXPECT_EQ(fc().compileFn<int()>("case (|A=3|::|A:int,B:int|) of |A:x = (\\x.x+1)(x*2), B:x = let x = 5 in x|")(), 7);
  EXPECT_EQ(fc().compileFn<int()>("case (|A=3|::|A:int,B:int|) of |A:x = match x with | 3 -> x + 1 | x -> x, B:x = 0|")(), 4);
  EXPECT_EQ(fc().compileFn<int()>("let x = 2 in case (|A=3|::|A:int,B:int|) of |A:y = x + y, B:x = x|")(), 5);
  EXPECT_EQ(fc().compileFn<int()>("case (|A=\"ab\"|::|A:[char],B:int|) of |A:x = if ((match x with | 'a(?<x>b)' -> size(x) | _ -> 0L) + size(x) == 3L) then 1 else 0, B:x = 0|")(), 1);
  EXPECT_EQ(fc().compileFn<int()>("unpack z = (let y = 1 in \\x.(x::int)+y) in case (|A=3|::|A:int,B:int|) of |A:x = z.0(z.1, x), B:z = z|")(), 4);

  // an expression quoted in a type is read in the scope of the variables around it, where TypeOf types it
  EXPECT_EQ(fc().compileFn<int()>("case (|A=3|::|A:int,B:int|) of |A:x = (unsafeCast(40) :: (TypeOf `x` t) => t) + x, B:y = y|")(), 43);
  EXPECT_EQ(fc().compileFn<int(int)>("x", "(unsafeCast(40) :: (TypeOf `x` t) => t) + x")(7), 47);
  EXPECT_EQ(strOf("case (|A=\"ab\"|::|A:[char],B:int|) of |A:addHundred = (unsafeCast(\"zz\") :: (TypeOf `addHundred` t) => t) ++ addHundred, B:y = \"\"|"), "zzab");
  EXPECT_EQ(fc().compileFn<int()>("case (|A=3|::|A:int,B:int|) of |A:qv = (unsafeCast(40) :: (TypeOf `(case (|A=qv|::|A:int,B:int|) of |A:qv = qv, B:y = y|)` t) => t) + qv, B:y = y|")(), 43);

  // the arguments of definitions
  compile(&fc(), fc().readModule(
    "rvFirst x _ = x\n"
    "rvThird _ _ y = y\n"
    "rvFact n = if (n == 0) then 1 else n * rvFact(n - 1)\n"
    "rvShadowed x y = (\\x.x + 1)(x * 2) + (let y = x in y) + (match y with | x -> x) + (case (|A=y|::|A:int,B:int|) of |A:x = x * 100, B:y = y|)\n"
  ));
  EXPECT_EQ(fc().compileFn<int()>("rvFirst(1, \"a\") + rvThird(1, 2, 3) + rvFact(5)")(), 124);
  EXPECT_EQ(fc().compileFn<int()>("rvShadowed(10, 1)")(), 132);

  // errors are reported as they were
  EXPECT_EXCEPTION_MSG(compile(&fc(), fc().readModule("rvTwice x x = x")), std::exception, "Variable already defined: x");
  EXPECT_EXCEPTION_MSG(compile(&fc(), fc().readModule("rvUndef abc xyz = abc + xy")), std::exception, "Undefined variable: 'xy'");
  EXPECT_EXCEPTION_MSG(fc().compileFn<int()>("case (|A=1|::|A:int,B:int|) of |A:abc = abd, B:x = 0|"), std::exception, "Undefined variable: 'abd'");
  EXPECT_EXCEPTION_MSG(fc().compileFn<int()>("case (|A=1|::|A:int,B:int|) of |A:abc = abc.nofield, B:x = 0|"), std::exception, "int.nofield::int");
  EXPECT_EXCEPTION_MSG(fc().compileFn<int()>("unpack abc = (let y = 1 in \\x.(x::int)+y) in abc ++ \"x\""), std::exception, "Cannot unify types");
}

// (the first and third were "Unsatisfiable predicate" errors: the argument was taken for the function)
TEST(Objects, MethodCallUnderCompiledFunctionArgumentOfItsName) {
  EXPECT_EQ(fc().compileFn<int(int)>("addHundred", "(3).addHundred()")(7), 103);
  EXPECT_EQ(fc().compileFn<int(int)>("addHundred", "addHundred + 1")(7), 8);
  EXPECT_EQ(makeStdString(fc().compileFn<const array<char>*(int)>("show", "(3).show()")(7)), "3");
  EXPECT_EQ(fc().compileFn<int(int)>("x", "case (|B=3|::|A:int,B:int|) of |A:x = x + 1, B:y = x|")(7), 7);
  EXPECT_EQ(fc().compileFn<int(int)>("x", "case (|A=3|::|A:int,B:int|) of |A:x = x + 1, B:y = x|")(7), 4);

  // ... and in a quoted expression that is typed where it's written (this one was a "Required monotype" error)
  EXPECT_EQ(fc().compileFn<int(int)>("timesTwo", "(unsafeCast(40) :: (TypeOf `(3).timesTwo()` t) => t) + timesTwo")(7), 47);
}

// (each of these crashed when it ran)
TEST(Objects, MethodCallUnderVariableOfABuiltTerm) {
  LexicalAnnotation la;
  EXPECT_EQ(fc().compileFn<int()>(ExprPtr(new Let("addHundred", fc().readExpr("\"x\""), fc().readExpr("(3).addHundred()"), la)))(), 103);

  Case::Bindings bs;
  bs.push_back(Case::Binding("A", "addHundred", fc().readExpr("(3).addHundred()")));
  bs.push_back(Case::Binding("B", "y", fc().readExpr("0")));
  EXPECT_EQ(fc().compileFn<int()>(ExprPtr(new Case(fc().readExpr("|A=\"x\"|::|A:[char],B:int|"), bs, la)))(), 103);

  // a variable of a built term is still what its own name refers to
  EXPECT_EQ(fc().compileFn<int()>(ExprPtr(new Let("addHundred", fc().readExpr("4"), fc().readExpr("addHundred + 1"), la)))(), 5);
}

TEST(Objects, MethodCallUnderRegexGroupOfItsName) {
  EXPECT_EQ(fc().compileFn<int()>("match \"ab\" with | 'a(?<addHundred>b)' -> (3).addHundred() | _ -> 0")(), 103);
  EXPECT_EQ(strOf("match \"ab\" with | 'a(?<showInt>b)' -> (3).show() ++ showInt | _ -> \"\""), "3b");
}

// guards: a renamed variable is reported by the name and at the place it was written. These all passed before any
// variable was renamed (with these positions and this text), and are here so that renaming loses neither.
TEST(Objects, RenamedVariablesAreReportedAsWritten) {
  // the position of an error at a use of the variable is the use's own
  EXPECT_EXCEPTION_MSG(compile(&fc(), fc().readModule("posOfArg fff yyy = 1 + 2 + fff(1) + fff(\"a\") + yyy")), std::exception, "1,37-39: Cannot unify types");
  EXPECT_EXCEPTION_MSG(fc().compileFn<int()>("case (|A=3|::|A:int,B:[char]|) of |A:x = (do { x <- x + 1; return x*2 }), B:x = 0|"), std::exception, "1,48-48: Failed to get reference to global variable: x");
  // (an unpacked variable can't be assigned at all: its value has a hidden type, and is refused before the assignment is looked at)
  EXPECT_EXCEPTION_MSG(fc().compileFn<void()>("unpack abc = (let y = 1 in \\x.(x::int)+y) in (abc <- abc)"), std::exception, "A value of a type that a package hides has no known size");
  EXPECT_EXCEPTION_MSG(compile(&fc(), fc().readModule("asgToCall abc = abc(1) <- 2")), std::exception, "Cannot assign to non l-value: abc(1)");

  // its name in a message is the written one
  EXPECT_EXCEPTION_MSG(compile(&fc(), fc().readModule("assignToArg abc = abc <- 2")), std::exception, "1,19-21: Failed to get reference to global variable: abc");
  compile(&fc(), fc().readModule("assignToSumOfArg abc = (abc + 1) <- 2"));
  EXPECT_EXCEPTION_MSG(fc().compileFn<void()>("assignToSumOfArg(1)"), std::exception, "(abc, 1)");
  EXPECT_EXCEPTION_MSG(fc().compileFn<void()>("case (|A=3|::|A:int,B:[char]|) of |A:xyz = (xyz + 1) <- 2, B:x = ()|"), std::exception, "(xyz, 1)");
  EXPECT_EXCEPTION_MSG(compile(&fc(), fc().readModule("argTwice x x = x")), std::exception, "Variable already defined: x");

  EXPECT_EXCEPTION_MSG(fc().compileFn<int()>("case (|A=1|::|A:int,B:int|) of |A:addHundredth = addHundredt, B:x = 0|"), std::exception, "Undefined variable: 'addHundredt' (did you mean 'addHundred'?)");
  EXPECT_EXCEPTION_MSG(fc().compileFn<int(int)>("addHundredth", "addHundredth + addHundredt"), std::exception, "Undefined variable: 'addHundredt' (did you mean 'addHundred'?)");

  // a term is printed as it was written, before it is compiled and after
  const std::string shorthand = showAnnotated(fc().unsweetenExpression(fc().readExpr("case (|A=3|::|A:int,B:int|) of |A = A + 1, B = B|")));
  EXPECT_TRUE(shorthand.find("{A.") != std::string::npos);
  EXPECT_TRUE(shorthand.find(", B.B:int}") != std::string::npos);
  EXPECT_EQ(show(fc().readExpr("case v of |A:x=x+1, B:y=x|")), "case (v) {A:x.+(x, 1), B:y.x}");
  EXPECT_EQ(show(fc().readExpr("unpack x = v in x.0(x.1)")), "unpack v as x in (x..f0)(x..f1)");
  const std::string compiled = showAnnotated(fc().unsweetenExpression(fc().readExpr("case (|A=3|::|A:int,B:int|) of |A:x=x+1, B:y=y|")));
  EXPECT_TRUE(compiled.find("{A:x.") != std::string::npos);
  EXPECT_TRUE(compiled.find(", B:y.y:int}") != std::string::npos);
  EXPECT_TRUE(compiled.find(".local") == std::string::npos);

  std::ostringstream ms;
  fc().readModule("printedDef show x = x.show()\nprintedCase v = case v of |A:q=q+1,B:z=z|")->show(ms);
  EXPECT_TRUE(ms.str().find("printedDef show x = (x.show)(())") != std::string::npos);
  EXPECT_TRUE(ms.str().find("{A:q.+(q, 1), B:z.z}") != std::string::npos);

  // and a term read back from its encoding is the term that was written
  std::vector<uint8_t> enc;
  ExprPtr written = fc().readExpr("case (|A=3|::|A:int,B:int|) of |A:x=x+1, B:y=y|");
  encode(written, &enc);
  ExprPtr decoded;
  decode(enc, &decoded);
  EXPECT_TRUE(*written == *decoded);
  EXPECT_EQ(fc().compileFn<int()>(decoded)(), 4);
}

// A quoted expression is not compiled where it is written. It is kept, in a type, as the text of an expression
// that may be evaluated somewhere else ('invoke' sends it to the far side of a connection, where its names are that
// side's), so the variables around it are not read into it.
TEST(Objects, QuotedExpressionsAreKeptAsWritten) {
  ExprPtr e = fc().unsweetenExpression(fc().readExpr(
    "case (|A=5|::|A:int|) of |A:addHundred = `(\\x.x+addHundred(unpack u = x in case u of |A:v=v|))`|"
  ));
  const TApp* q = is<TApp>(e->type()->monoType());
  EXPECT_TRUE(q != nullptr && q->args().size() == 1);
  const TExpr* qe = is<TExpr>(q->args()[0]);
  EXPECT_TRUE(qe != nullptr);
  const std::string kept = show(qe->expr());
  EXPECT_TRUE(kept.find("addHundred(unpack ") != std::string::npos);
  EXPECT_TRUE(kept.find(" as u in case (u) {A:v.v})") != std::string::npos);
  EXPECT_TRUE(freeVars(qe->expr()).count("addHundred") == 1);

  // (printing shows a variable as it was written whatever it's compiled as; its encoding has the name itself)
  std::vector<uint8_t> enc;
  encode(qe->expr(), &enc);
  EXPECT_TRUE(std::string(enc.begin(), enc.end()).find("addHundred") != std::string::npos);
  EXPECT_TRUE(std::string(enc.begin(), enc.end()).find(hiddenVarName("")) == std::string::npos);
}

// A member that an instance generator defines with something other than a function is first compiled where the
// instance is made, which is not where every other expression is.
TEST(Objects, MethodCallInAnInstanceGeneratorMemberThatIsNotAFunction) {
  compile(&fc(), fc().readModule(
    "class GenMember a where\n"
    "  genMember :: a -> int\n"
    "instance GenMember int where\n"
    "  genMember = \\xs.0\n"
    "instance (GenMember a) => GenMember [a] where\n"
    "  genMember = if true then (\\xs.case (|A=\"x\"|::|A:[char],B:int|) of |A:addHundred = (3).addHundred(), B:x = 0|) else (\\xs.0)\n"
  ));
  EXPECT_EQ(fc().compileFn<int()>("genMember([1])")(), 103);
}

#ifndef __clang__
// the same for a C++ member function (each of the first two crashed when it ran; the third called the variable, and returned 9)
TEST(Objects, MemberFunctionUnderVariableOfItsName) {
  EXPECT_EQ(fc().compileFn<int()>("case (|A=\"x\"|::|A:[char],B:int|) of |A:foo = b.foo(42, 3.14159, 'c'), B:x = 0|")(), 30);
  EXPECT_EQ(fc().compileFn<int()>("unpack getX = (let y = 1 in \\x.(x::int)+y) in b.getX()")(), 7);
  EXPECT_EQ(fc().compileFn<int()>("case (|A=getZ|::|A:(<Top>)->int,B:int|) of |A:getX = b.getX(), B:x = 0|")(), 7);

  compile(&fc(), fc().readModule("memberUnderArg foo o = o.foo(42, 3.14159, 'c')"));
  EXPECT_EQ(fc().compileFn<int()>("memberUnderArg(1, b)")(), 30);
}
#endif
