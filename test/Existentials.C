
#include <hobbes/hobbes.H>
#include "test.H"

using namespace hobbes;
static cc& c() { static cc x; return x; }

TEST(Existentials, Basic) {
  c().define("exf", "\\x.((pack ((\\e y.iadd(e.x,y))::({x:int},int)->int,{x=x}))::exists E.(((E,int)->int)*E))");

  // test explicit existential package construction/deconstruction
  EXPECT_EQ(c().compileFn<int()>("unpack z = (exf(10)) in (z.0(z.1,5))")(), 15);
}

TEST(Existentials, Closures) {
  // does closure-conversion implicitly produce an existential package as required?
  EXPECT_EQ(c().compileFn<int()>("unpack z = ((\\x.\\y.x+y)(10)) in (z.0(z.1,5))")(), 15);

  // an unpacked variable can be named like the field accessor, beside a field that's read
  EXPECT_EQ(c().compileFn<int()>("unpack fieldValue = ((\\x.\\y.x+y)(10)) in (fieldValue.0(fieldValue.1,5) + {x=4}.x)")(), 19);
}

// Each 'unpack' gives what its package hides a type of its own. (Every package was once opened at
// one stand-in type, so the code of one closure could be applied to the environment of another:
// the first expression below compiled, read a long as an int, and returned 12.)
TEST(Existentials, HiddenTypesAreDistinct) {
  EXPECT_EXCEPTION_MSG(
    c().compileFn<int()>("unpack a = ((\\x.\\y.x+y)(10)) in (unpack b = ((\\x.\\y.x*2L+(y::long))(7L)) in (a.0(b.1, 5)))"),
    std::exception,
    "Cannot unify types: .hidden.E"
  );

  // each of the two can still be applied to its own environment
  EXPECT_EQ(c().compileFn<int()>("unpack a = ((\\x.\\y.x+y)(10)) in (unpack b = ((\\x.\\y.x*2L+(y::long))(7L)) in (a.0(a.1, 5)))")(), 15);
  EXPECT_EQ(c().compileFn<long()>("unpack a = ((\\x.\\y.x+y)(10)) in (unpack b = ((\\x.\\y.x*2L+(y::long))(7L)) in (if (a.0(a.1, 5) == 15) then b.0(b.1, 5L) else 0L))")(), 19L);

  // a package that comes out of an unpacked package has a hidden type of its own too
  EXPECT_EQ(c().compileFn<int()>("unpack a = ((\\x.\\y.\\z.x+y+z)(10)) in (unpack b = (a.0(a.1, 20)) in (b.0(b.1, 5)))")(), 35);
  EXPECT_EXCEPTION(c().compileFn<int()>("unpack a = ((\\x.\\y.\\z.x+y+z)(10)) in (unpack b = (a.0(a.1, 20)) in (b.0(a.1, 5)))"));

  // nothing says that two packages of one type hide the same type, not even when one expression
  // made both, or when one package is opened twice
  EXPECT_EXCEPTION(c().compileFn<int()>("unpack a = (exf(10)) in (unpack b = (exf(10)) in (a.0(b.1, 5)))"));
  EXPECT_EXCEPTION(c().compileFn<int()>("(\\p.unpack a = (p::exists E.(((E,int)->int)*E)) in (unpack b = (p::exists E.(((E,int)->int)*E)) in (a.0(b.1, 5))))(exf(10))"));

  // an 'unpack' within another, and one that shadows another, are told apart
  EXPECT_EQ(c().compileFn<int()>("unpack a = (exf(10)) in ((unpack b = (exf(20)) in (b.0(b.1, 5))) + a.0(a.1, 1))")(), 36);
  EXPECT_EQ(c().compileFn<int()>("unpack a = (exf(10)) in (unpack a = (exf(20)) in (a.0(a.1, 5)))")(), 25);
}

TEST(Existentials, HiddenTypesAreAbstract) {
  // a hidden type is not the type that was packed, nor the type that hidden values are laid out as
  EXPECT_EXCEPTION(c().compileFn<int()>("unpack a = (exf(10)) in (a.0({x=10}, 5))"));
  EXPECT_EXCEPTION(c().compileFn<int()>("unpack a = (exf(10)) in (a.0(newPrim()::[:char|1:], 5))"));
  EXPECT_EXCEPTION(c().compileFn<int()>("unpack a = (exf(10)) in (a.0(\"x\", 5))"));
  EXPECT_EXCEPTION(c().compileFn<int()>("unpack a = (exf(10)) in (a.1.x)"));

  // but a value of it can be named, and passed to and from functions, where it is in scope
  EXPECT_EQ(c().compileFn<int()>("unpack a = (exf(10)) in (let e = a.1 in a.0(e, 5))")(), 15);
  EXPECT_EQ(c().compileFn<int()>("unpack a = (exf(10)) in (a.0((\\e.e)(a.1), 5))")(), 15);
}

TEST(Existentials, HiddenTypesStayInScope) {
  const char* outOfScope = "can't be used outside of that 'unpack'";

  // a hidden type can't be the type of the 'unpack', or a part of it
  EXPECT_EXCEPTION_MSG(c().compileFn<void()>("let _ = (unpack a = (exf(10)) in (a.1)) in ()"),          std::exception, outOfScope);
  EXPECT_EXCEPTION_MSG(c().compileFn<void()>("let _ = (unpack a = (exf(10)) in a) in ()"),              std::exception, outOfScope);
  EXPECT_EXCEPTION_MSG(c().compileFn<void()>("let _ = (unpack a = (exf(10)) in {f=a.0, n=1}) in ()"),   std::exception, outOfScope);
  EXPECT_EXCEPTION_MSG(c().compileFn<void()>("let _ = (unpack a = (exf(10)) in [a.1]) in ()"),          std::exception, outOfScope);

  // nor the type of a variable bound around the 'unpack', which would outlive it just the same
  EXPECT_EXCEPTION_MSG(c().compileFn<int()>("(\\f.unpack a = (exf(10)) in f(a.1))(\\e.3)"), std::exception, outOfScope);
  EXPECT_EXCEPTION_MSG(c().compileFn<int()>("(\\f.unpack a = (exf(10)) in f(a))(\\e.3)"),   std::exception, outOfScope);

  // (the scope of a hidden type takes in the 'unpack's within it)
  EXPECT_EQ(c().compileFn<int()>("unpack a = (exf(10)) in (unpack b = (exf(20)) in (let e = a.1 in b.0(b.1, 5) + a.0(e, 1)))")(), 36);
}

TEST(Existentials, ClosuresStillApply) {
  // what the prelude does with closures goes through 'unpack' (boot/amapping.hob)
  EXPECT_EQ(c().compileFn<int()>("apply((\\x.\\y.x+y)(10), 5)")(), 15);
  EXPECT_EQ(c().compileFn<int()>("(\\k.sum(mapC(\\x.x+k, [1,2,3])))(3)")(), 15);
  EXPECT_EQ(c().compileFn<int()>("(\\k.apply(toClosure(\\x.x*2), k))(21)")(), 42);

  // and so does this, with an 'unpack' of its own (boot/list.hob)
  EXPECT_EQ(c().compileFn<int()>("(\\k.lfoldlC(\\s x.s+x+k, 0, cons(1, cons(2, nil()))))(3)")(), 9);
}

