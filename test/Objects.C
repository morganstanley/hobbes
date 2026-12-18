
#include <hobbes/hobbes.H>
#include "test.H"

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


// 'x.f(y)' is rewritten to a call of the function named 'f', which a local variable named 'f' hides
// (the variables of a pattern are renamed and hide nothing, the named groups of a regex aren't)
static int addHundred(int x) { return x + 100; }

TEST(Objects, FunctionHiddenByLocal) {
  c().bind("addHundred", &addHundred);

  EXPECT_EQ(c().compileFn<int()>("match \"ab\" with | 'a(?<x>b)' -> if (size(x) == 1L) then (3).addHundred() else -1 | _ -> 0")(), 103);
  EXPECT_EQ(c().compileFn<int()>("let addHundred = \"x\" in (3).addHundred()")(), 103);

  EXPECT_EXCEPTION_MSG(
    c().compileFn<int()>("match \"ab\" with | 'a(?<addHundred>b)' -> (3).addHundred() | _ -> 0"),
    std::exception,
    "a local variable named 'addHundred' hides the function"
  );
  EXPECT_EXCEPTION_MSG(
    c().compileFn<int()>("match \"ab\" with | 'a(?<addHundred>b)' -> sum(map(\\x.x.addHundred(), [1,2])) | _ -> 0"),
    std::exception,
    "a local variable named 'addHundred' hides the function"
  );

  // the variable hides the function just where it's in scope
  EXPECT_EQ(c().compileFn<int()>("(match \"ab\" with | 'a(?<addHundred>b)' -> 1 | _ -> 0) + (3).addHundred()")(), 104);

  // the variable of an 'unpack', and of a 'letrec'
  EXPECT_EQ(c().compileFn<int()>("unpack f = (let y = 1 in \\x.(x::int)+y) in (3).addHundred()")(), 103);
  EXPECT_EXCEPTION_MSG(
    c().compileFn<int()>("unpack addHundred = (let y = 1 in \\x.(x::int)+y) in (3).addHundred()"),
    std::exception,
    "a local variable named 'addHundred' hides the function"
  );

  LexicalAnnotation la;
  LetRec::Bindings bs;
  bs.push_back(LetRec::Binding("addHundred", ExprPtr(new Fn(str::strings("x", "y"), c().readExpr("x+y+1"), la))));
  EXPECT_EXCEPTION_MSG(
    c().compileFn<int()>(ExprPtr(new LetRec(bs, c().readExpr("(3).addHundred()"), la))),
    std::exception,
    "a local variable named 'addHundred' hides the function"
  );

  // a local variable that can be called as the function would be, is called
  EXPECT_EQ(c().compileFn<int()>(ExprPtr(new Let("addHundred", c().readExpr("(\\x.x+1)::(int)->int"), c().readExpr("(3).addHundred()"), la)))(), 4);
}

// an overloaded function isn't called by its name, but replaced by the instance function that its constraint selects,
// so a local variable with its name isn't in the way of it
TEST(Objects, OverloadedFunctionNotHiddenByLocal) {
  // (these three always worked, and are here so that they keep working)
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>("match \"ab\" with | 'a(?<show>b)' -> (3).show() | _ -> \"\"")()), "3");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>("match \"ab\" with | 'a(?<show>b)' -> (3).show() ++ show | _ -> \"\"")()), "3b");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>("case (|A=\"x\"|::|A:[char],B:int|) of |A:show = (3).show(), B:x = \"\"|")()), "3");

  // the argument of a definition keeps its name
  // (this one crashed the compiler, unless the argument is a function that can be called as 'show' would be)
  compile(&c(), c().readModule("showSecondArg show x = x.show()"));
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>("showSecondArg(1, 2)")()), "2");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>("showSecondArg(\"a\", [1,2])")()), "[1, 2]");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>("showSecondArg((\\x.\"hi\")::(int)->[char], 2)")()), "hi");
}

// a local variable is in the way of a call made by its name, and of nothing else: not of the methods that are called
// in a function called as a method, or in its arguments (these always worked, and are here so that they keep working)
TEST(Objects, LocalHidesJustTheCallByItsName) {
  compile(&c(), c().readModule("showOf x = x.show()\nshowBoth x y = show(x) ++ show(y)"));

  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>("match \"ab\" with | 'a(?<show>b)' -> (3).showOf() | _ -> \"\"")()), "3");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>("match \"ab\" with | 'a(?<show>b)' -> (3).showBoth((4).show()) | _ -> \"\"")()), "3\"4\"");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>("match \"ab\" with | 'a(?<show>b)' -> \"x\".append((3).show()) | _ -> \"\"")()), "x3");

  // and it's reported just where it's what's wrong
  EXPECT_EXCEPTION_MSG(
    c().compileFn<int()>("match \"ab\" with | 'a(?<size>b)' -> convert(\"abc\".size())::int | _ -> 0"),
    std::exception,
    "unresolved type constraint"
  );
  EXPECT_EXCEPTION_MSG(
    c().compileFn<const array<char>*()>("match \"ab\" with | 'a(?<addHundred>b)' -> (3).addHundred().show() | _ -> \"\""),
    std::exception,
    "a local variable named 'addHundred' hides the function"
  );
}

#ifndef __clang__
TEST(Objects, MethodHiddenByLocal) {
  EXPECT_EQ(c().compileFn<int()>("match \"ab\" with | 'a(?<x>b)' -> if (size(x) == 1L) then b.foo(42, 3.14159, 'c') else -1 | _ -> 0")(), 30);
  EXPECT_EQ(c().compileFn<int()>("let foo = \"x\" in b.foo(42, 3.14159, 'c')")(), 30);

  // a regex capture, used and unused, and from within a function
  EXPECT_EXCEPTION_MSG(
    c().compileFn<int()>("match \"ab\" with | 'a(?<foo>b)' -> if (size(foo) == 1L) then b.foo(42, 3.14159, 'c') else -1 | _ -> 0"),
    std::exception,
    "a local variable named 'foo' hides the function"
  );
  EXPECT_EXCEPTION_MSG(
    c().compileFn<int()>("match \"ab\" with | 'a(?<getX>b)' -> b.getX() | _ -> 0"),
    std::exception,
    "a local variable named 'getX' hides the function"
  );
  EXPECT_EXCEPTION_MSG(
    c().compileFn<int()>("match \"ab\" with | 'a(?<foo>b)' -> (\\x.b.foo(42, 3.14159, x))('c') | _ -> 0"),
    std::exception,
    "a local variable named 'foo' hides the function"
  );

  // the variable of a 'case'
  EXPECT_EXCEPTION_MSG(
    c().compileFn<int()>("case (|A=\"x\"|::|A:[char],B:int|) of |A:foo = b.foo(42, 3.14159, 'c'), B:x = 0|"),
    std::exception,
    "a local variable named 'foo' hides the function"
  );

  EXPECT_EXCEPTION_MSG(
    c().compileFn<int()>("match \"ab\" with | 'a(?<getX>b)' -> (b.getX()).addHundred() | _ -> 0"),
    std::exception,
    "a local variable named 'getX' hides the function"
  );
  EXPECT_EXCEPTION_MSG(
    c().compileFn<int()>("match \"ab\" with | 'a(?<foo>b)' -> b.foo(b.foo(1, 3.14159, 'c'), 3.14159, 'c') | _ -> 0"),
    std::exception,
    "a local variable named 'foo' hides the function"
  );

  // (a method that isn't applied isn't a failure to call it)
  EXPECT_EXCEPTION_MSG(c().compileFn<int()>("(\\f.f())(b.getX)"), std::exception, "Cannot unqualify constraint");

  // a 'let' that isn't made from a pattern
  LexicalAnnotation la;
  ExprPtr e(new Let("foo", ExprPtr(mkarray("x", la)), c().readExpr("b.foo(42, 3.14159, 'c')"), la));
  EXPECT_EXCEPTION_MSG(c().compileFn<int()>(e), std::exception, "a local variable named 'foo' hides the function");
}
#endif
