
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

  // but a value of it can be named where it is in scope
  EXPECT_EQ(c().compileFn<int()>("unpack a = (exf(10)) in (let e = a.1 in a.0(e, 5))")(), 15);
}

TEST(Existentials, HiddenTypesStayInScope) {
  const char* outOfScope = "can't be used outside of that 'unpack'";

  // a hidden type can't be the type of the 'unpack', or a part of it
  EXPECT_EXCEPTION_MSG(c().compileFn<void()>("let _ = (unpack a = (exf(10)) in (a.1)) in ()"),          std::exception, outOfScope);
  EXPECT_EXCEPTION_MSG(c().compileFn<void()>("let _ = (unpack a = (exf(10)) in a) in ()"),              std::exception, outOfScope);
  EXPECT_EXCEPTION_MSG(c().compileFn<void()>("let _ = (unpack a = (exf(10)) in (let e = a.1 in e)) in ()"), std::exception, outOfScope);
  EXPECT_EXCEPTION_MSG(c().compileFn<void()>("let _ = (unpack a = (exf(10)) in a.0) in ()"),            std::exception, outOfScope);
  EXPECT_EXCEPTION(c().compileFn<void()>("let _ = (unpack a = (exf(10)) in {f=a.0, n=1}) in ()"));
  EXPECT_EXCEPTION(c().compileFn<void()>("let _ = (unpack a = (exf(10)) in [a.1]) in ()"));

  // nor the type of a variable bound around the 'unpack', which would outlive it just the same
  // (and which is refused anyway, as it is not the package's own function: see HiddenValuesAreNotCopied)
  EXPECT_EXCEPTION(c().compileFn<int()>("(\\f.unpack a = (exf(10)) in f(a.1))(\\e.3)"));
  EXPECT_EXCEPTION(c().compileFn<int()>("(\\f.unpack a = (exf(10)) in f(a))(\\e.3)"));

  // (the scope of a hidden type takes in the 'unpack's within it)
  EXPECT_EQ(c().compileFn<int()>("unpack a = (exf(10)) in (unpack b = (exf(20)) in (let e = a.1 in b.0(b.1, 5) + a.0(e, 1)))")(), 36);
}

// The size of a hidden value isn't known where its package is opened: it is laid out as one char,
// and anything that copied it copied one byte. (The package here hides { x:int }, and 300 doesn't
// fit in a byte: the expression that stores the hidden value in a record compiled, and returned
// whatever the three bytes after the copy happened to be.)
TEST(Existentials, HiddenValuesAreNotCopied) {
  const char* noCopy = "has no known size";

  EXPECT_EQ(c().compileFn<int()>("unpack a = (exf(300)) in (a.0(a.1, 5))")(), 305);

  // stored in a record, a tuple (which has the type of the unpacked variable), an array, a variant
  EXPECT_EXCEPTION_MSG(c().compileFn<int()>("unpack a = (exf(300)) in (let w = {e=a.1} in a.0(w.e, 5))"),      std::exception, noCopy);
  EXPECT_EXCEPTION_MSG(c().compileFn<int()>("unpack a = (exf(300)) in (let w = (a.0, a.1) in w.0(w.1, 5))"),   std::exception, noCopy);
  EXPECT_EXCEPTION_MSG(c().compileFn<int()>("unpack a = (exf(300)) in (let w = {p=a} in w.p.0(w.p.1, 5))"),    std::exception, noCopy);
  EXPECT_EXCEPTION_MSG(c().compileFn<int()>("unpack a = (exf(300)) in (let w = [a.1] in 5)"),                  std::exception, noCopy);
  EXPECT_EXCEPTION_MSG(c().compileFn<int()>("unpack a = (exf(300)) in (let w = [a] in 5)"),                    std::exception, noCopy);
  EXPECT_EXCEPTION_MSG(c().compileFn<int()>("unpack a = (exf(300)) in (let w = |1=a.1| :: (int+a) in 5)"),     std::exception, noCopy);

  // captured by a function, which stores what it captures in a record
  EXPECT_EXCEPTION_MSG(c().compileFn<int()>("unpack a = (exf(300)) in apply(\\q.a.0(a.1,q), 5)"),               std::exception, noCopy);
  EXPECT_EXCEPTION_MSG(c().compileFn<int()>("unpack a = (exf(300)) in apply(let e = a.1 in \\q.a.0(e,q), 5)"),  std::exception, noCopy);
  EXPECT_EXCEPTION_MSG(c().compileFn<int()>("unpack a = (exf(300)) in apply(\\q.apply(\\r.a.0(a.1,r), q), 5)"), std::exception, noCopy);

  // passed to, or returned by, anything but the package's own function (which may copy it, or
  // make room for one of its own)
  EXPECT_EXCEPTION_MSG(c().compileFn<int()>("unpack a = (exf(300)) in (a.0((\\e.e)(a.1), 5))"),              std::exception, noCopy);
  EXPECT_EXCEPTION_MSG(c().compileFn<int()>("unpack a = (exf(300)) in (a.0(id(a.1), 5))"),                   std::exception, noCopy);
  EXPECT_EXCEPTION_MSG(c().compileFn<int()>("unpack a = (exf(300)) in (a.0(newPrim(), 5))"),                 std::exception, noCopy);
  EXPECT_EXCEPTION_MSG(c().compileFn<int()>("unpack a = (exf(300)) in (a.0(if true then a.1 else a.1, 5))"), std::exception, noCopy);
  EXPECT_EXCEPTION_MSG(c().compileFn<int()>("unpack a = (exf(300)) in (let _ = show(a.1) in 5)"),            std::exception, noCopy);

  // a name for a hidden value, for the package or for its function is a reference, and copies nothing
  EXPECT_EQ(c().compileFn<int()>("unpack a = (exf(300)) in (let e = a.1 in a.0(e, 5))")(), 305);
  EXPECT_EQ(c().compileFn<int()>("unpack a = (exf(300)) in (let f = a.0 in (let b = a in f(b.1, 5)))")(), 305);
  EXPECT_EQ(c().compileFn<int()>("unpack a = (exf(300)) in (a.0((a.1 :: _), 5))")(), 305);
  EXPECT_EQ(c().compileFn<int()>("unpack a = (exf(300)) in (unpack b = (exf(20)) in (let e = a.1 in b.0(b.1, 5) + a.0(e, 1)))")(), 326);

  // and a closure is still a package of everything it captured, whatever its size
  EXPECT_EQ(c().compileFn<int()>("unpack a = ((\\x.\\y.\\z.x+y+z)(300)) in (unpack b = (a.0(a.1, 20)) in (b.0(b.1, 5)))")(), 325);
  EXPECT_EQ(c().compileFn<int()>("apply((\\x.\\y.x+y)(300), 5)")(), 305);
  EXPECT_EQ(c().compileFn<int()>("(\\k.sum(mapC(\\x.x+k, [1,2,3])))(300)")(), 906);
  EXPECT_EQ(c().compileFn<int()>("(\\k.lfoldlC(\\s x.s+x+k, 0, cons(1, cons(2, nil()))))(300)")(), 603);
  EXPECT_EQ(c().compileFn<int()>("(\\k j.apply(\\q.apply(\\r.q+r+k+j, 1), 2))(300, 4000)")(), 4303);
}

TEST(Existentials, ClosuresStillApply) {
  // what the prelude does with closures goes through 'unpack' (boot/amapping.hob)
  EXPECT_EQ(c().compileFn<int()>("apply((\\x.\\y.x+y)(10), 5)")(), 15);
  EXPECT_EQ(c().compileFn<int()>("(\\k.sum(mapC(\\x.x+k, [1,2,3])))(3)")(), 15);
  EXPECT_EQ(c().compileFn<int()>("(\\k.apply(toClosure(\\x.x*2), k))(21)")(), 42);

  // and so does this, with an 'unpack' of its own (boot/list.hob)
  EXPECT_EQ(c().compileFn<int()>("(\\k.lfoldlC(\\s x.s+x+k, 0, cons(1, cons(2, nil()))))(3)")(), 9);
}


// The arguments of a compiled function are local variables of its body, and a function nested in
// the body that uses one captures it. (Closure conversion once saw the globals alone and took an
// argument for one of them, so the nested function was compiled open, reading an argument of the
// function around it: every expression below ended the process in the code generator.)
TEST(Existentials, ClosuresCaptureCompiledFnArguments) {
  EXPECT_EQ(c().compileFn<int(int)>("x", "apply(\\v.v+x, 1)")(10), 11);
  EXPECT_EQ(c().compileFn<int(int)>("x", "sum(mapC(\\v.v+x, [1,2,3]))")(10), 36);
  EXPECT_EQ(c().compileFn<int(int,int)>("x", "y", "lfoldlC(\\s v.s+v+y, x, cons(1, cons(2, nil())))")(7, 20), 50);
  EXPECT_EQ(c().compileFn<int(int,int)>("x", "y", "apply(\\q.apply(\\r.q+r+x+y, 1), 2)")(300, 4000), 4303);

  // whatever the argument's type
  EXPECT_EQ(c().compileFn<int(short,short)>("x", "y", "apply(\\f.f(x), \\z.3)")(1, 3), 3);
  EXPECT_EQ(c().compileFn<short(short,short)>("x", "y", "apply(\\f.f(sadd(x,y)), \\z.z)")(1, 3), 4);
  EXPECT_EQ(c().compileFn<long(char,long)>("x", "y", "apply(\\u.y, x)")('a', 42L), 42L);
  EXPECT_EQ(c().compileFn<double(double)>("x", "apply(\\v.v*x, 2.0)")(1.5), 3.0);
  EXPECT_EQ(c().compileFn<int(const std::pair<int,int>&)>("p", "apply(\\v.v+p.0+p.1, 1)")(std::make_pair(20, 300)), 321);

  // a function that uses no argument is not a closure, and is called as it was
  EXPECT_EQ(c().compileFn<int(int)>("x", "(\\v.v+1)(x)")(10), 11);

  // one that does is, and a closure is not called as a function is (as where it captures any other
  // local variable): a compile error, where it was a crash
  EXPECT_EXCEPTION(c().compileFn<int(short,short)>("x", "y", "(\\f.f(x))(\\z.3)"));
  EXPECT_EXCEPTION(c().compileFn<int()>("(\\x.(\\f.f(x))(\\z.3))(1S)"));
}

// Code that calls a closure doesn't know what it captured, and looks for that directly after the
// closure's function. An int128 is aligned to 16 bytes, so capturing one used to leave a hole there,
// and each captured variable was read from 8 bytes before it: one of them out of the hole, and
// a captured function out of the end of the value that was captured ahead of it.
TEST(Existentials, ClosuresOverInt128) {
  // called by 'unpack', by 'variantSplit' and from C++
  EXPECT_EQ(c().compileFn<long()>("let x={n=1H,id=2L,ref=3L} in [x.ref+y | y <- [0L]][0]")(), 3L);
  EXPECT_TRUE(c().compileFn<bool()>("(|a=1H|::|a:int128,b:int|) == (|a=1H|::|a:int128,b:int|)")());
  EXPECT_EQ((*c().compileFn<const closure<long(long)>*(long)>("r", "let x={n=1H,id=2L,ref=r} in (\\y.x.ref+y)")(3L))(4L), 7L);

  // an int128 by itself, in a fixed-length array, and in a closure that another one captures
  EXPECT_TRUE(c().compileFn<bool()>("let n=18446744073709551618H in [n | _ <- [0L]] == [n]")());
  EXPECT_TRUE(c().compileFn<bool()>("do { px = newPrim()::[:int128|2:]; saelem(px, 0L) <- 1H; saelem(px, 1L) <- 2H; return zip(px, [3L, 4L]) == [(1H, 3L), (2H, 4L)] }")());
  EXPECT_EQ(c().compileFn<long()>("(\\x.apply(\\q.apply(\\r.q+r+x.ref, 1L), 2L))({n=1H,ref=300L})")(), 303L);

  // a function captured after one, which is what these do with the rows of a log
  EXPECT_TRUE(c().compileFn<bool()>("[(o.a, f.q) | (o, f) <- joinBy(.id, [{n=1H,id=2L,a=3L}], .id, [{id=2L,q=5L}])] == [(3L, 5L)]")());
  EXPECT_TRUE(c().compileFn<bool()>("[(o.a, f.q) | (_, o, f) <- outerJoinBy(.id, [{n=1H,id=2L,a=3L}], {n=0H,id=0L,a=0L}, .id, [{id=2L,q=5L}], {id=0L,q=0L})] == [(3L, 5L)]")());

  // a record made somewhere else and packed by hand is still what it was
  c().define("exr", "((\\e y.e.ref+y)::({n:int128,ref:long},long)->long, {n=1H,ref=3L})");
  EXPECT_EQ(c().compileFn<long()>("unpack z = ((pack exr)::exists E.(((E,long)->long)*E)) in (z.0(z.1,4L))")(), 7L);
  EXPECT_EQ(c().compileFn<long()>("exr.0(exr.1,4L)")(), 7L);
}

static long applyTo7(const closure<long(long)>& f) { return f(7); }

// A function has no parameter for a unit value, but whatever calls a closure passes it what it captured
// even if that is unit. The function used to take that for its first argument, and so read whatever
// was after the closure as a value of the argument's type.
TEST(Existentials, ClosuresOverUnit) {
  EXPECT_EQ(c().compileFn<long()>("unpack z = ((\\k.\\y.(k,y).1)(())) in (z.0(z.1,5L))")(), 5L);
  EXPECT_EQ(c().compileFn<long()>("unpack z = ((\\k.\\x y.(k,x,y).2)(())) in (z.0(z.1,1L,2L))")(), 2L);
  EXPECT_EQ(c().compileFn<long()>("[[(x,y) | y <- [42L]] | x <- [()]][0][0].1")(), 42L);
  EXPECT_EQ(c().compileFn<long()>("(\\k.lfoldlC(\\s x.(k,s+x).1, 0L, cons(1L,cons(2L,nil()))))(())")(), 3L);
  EXPECT_EQ(c().compileFn<long()>("(\\k.variantApp(|a=4L|::|a:long,b:int|, {a=\\x.(k,x).1, b=\\x.(k,0L).1}))(())")(), 4L);
  // (20L has a name of its own, so the Lean model's check of what option Safe accepts, which is of
  //  expressions that use no such name, is not asked of this one; GroupsAtUnitKeys has it with 20L)
  c().define("unitRowB", "20L");
  EXPECT_TRUE(c().compileFn<bool()>("[(o.a, f.b) | (_, o, f) <- outerJoinBy(.id, [{id=(),a=10L}], {id=(),a=0L}, .id, [{id=(),b=unitRowB}], {id=(),b=0L})] == [(10L, 20L)]")());

  // other things that take up no space, also where they have an alignment (as an int128 does)
  EXPECT_EQ(c().compileFn<long()>("unpack z = ((\\j k.\\y.(j,k,y).2)({x=()},newPrim()::[:long|0:])) in (z.0(z.1,5L))")(), 5L);
  EXPECT_EQ(c().compileFn<long()>("unpack z = ((\\k.\\y.(k,y).1)(newPrim()::[:int128|0:])) in (z.0(z.1,5L))")(), 5L);

  c().bind("applyTo7", &applyTo7);
  EXPECT_EQ(c().compileFn<long()>("(\\k.applyTo7(\\y.(k,y).1))(())")(), 7L);

  // kept in a record, and captured by another closure
  EXPECT_EQ(c().compileFn<long()>("let k = (); r = {f=(\\y.(k,y).1), n=8L} in apply(r.f, r.n)")(), 8L);
  EXPECT_EQ(c().compileFn<long()>("let k = (); f = (\\y.(k,y).1) in sum([apply(f,x) | x <- [1L,2L]])")(), 3L);
}

// Rows grouped and joined by a key of type (): every row has the same key, so there is one group.
// (These two use no name the test binds, so the Lean model's check of what option Safe accepts is
//  asked of them, at foldGroups and mergeGroups with keys that are not looked at: lean/difftest.sh)
TEST(Existentials, GroupsAtUnitKeys) {
  EXPECT_TRUE(c().compileFn<bool()>("[(o.a, f.b) | (_, o, f) <- outerJoinBy(.id, [{id=(),a=10L}], {id=(),a=0L}, .id, [{id=(),b=20L}], {id=(),b=0L})] == [(10L, 20L)]")());
  EXPECT_TRUE(c().compileFn<bool()>("[length(g) | (_, g) <- groupBy(.id, [{id=(),a=1L},{id=(),a=2L}])] == [2L]")());
}

TEST(Existentials, PackagesOverUnit) {
  // written out where it's packed, a function gets the hidden value wherever its parameter for it is
  EXPECT_EQ(c().compileFn<long()>("unpack z = ((pack ((\\e y.y)::({k:()},long)->long,{k=()}))::exists E.(((E,long)->long)*E)) in (z.0(z.1,5L))")(), 5L);
  EXPECT_EQ(c().compileFn<long()>("unpack z = ((pack ((\\x e y.x-y)::(long,(),long)->long,()))::exists E.(((long,E,long)->long)*E)) in (z.0(9L,z.1,5L))")(), 4L);

  // one that was compiled already can't be given that parameter, which matters if there are others after it
  c().define("exlast", "(\\x e.x)::(long,())->long");
  c().define("exmid",  "(\\x e y.x-y)::(long,(),long)->long");
  EXPECT_EQ(c().compileFn<long()>("unpack z = ((pack (exlast,()))::exists E.(((long,E)->long)*E)) in (z.0(9L,z.1))")(), 9L);
  EXPECT_EXCEPTION_MSG(c().compileFn<long()>("unpack z = ((pack (exmid,()))::exists E.(((long,E,long)->long)*E)) in (z.0(9L,z.1,5L))"), std::exception, "Can't pack a value of no size");
}
