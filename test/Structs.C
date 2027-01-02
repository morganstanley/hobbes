
#include <hobbes/hobbes.H>
#include <hobbes/lang/preds/consrecord.H>
#include "test.H"

#include <cstddef>
#include <type_traits>

using namespace hobbes;

DEFINE_STRUCT(
  Bob,
  (int,         x),
  (double,      y),
  (std::string, z),
  (char,        w)
);
Bob bob;

DEFINE_STRUCT(
  DynStructTest,
  (bool,     f),
  (uint64_t, a),
  (uint64_t, b)
);

typedef short short3[3];
DEFINE_STRUCT(
  NM,
  (unsigned long, sz),
  (short3,        ss)
);

DEFINE_STRUCT(
  M0,
  (NM,            c1),
  (unsigned char, c2)
);

typedef NM NM3[3];
DEFINE_STRUCT(
  M,
  (unsigned long, sz),
  (NM3,           ss)
);

typedef char char25[25];
DEFINE_STRUCT(
  GenStruct,
  (int,    f0),
  (bool,   f1),
  (double, f2),
  (char25, f3)
);

static cc& c() {
  static cc x;
  static bool i = false;
  if (!i) {
    bob.x = 42;
    bob.y = 42.2;
    bob.z = "Hello!";
    bob.w = 'c';
    x.bind("bob", &bob);

    // verify some odd alignment cases
    static M m;
    x.bind(".align_m", &m);

    // verify binding correctness in general structs (try to cover odd cases here)
    static GenStruct gs;
    x.bind("genstruct", &gs);
    
    i = true;
  }
  return x;
}

TEST(Structs, Consts) {
  EXPECT_EQ(c().compileFn<int()>("{a=1,b=2,c=3}.b")(), 2);
  EXPECT_EQ(c().compileFn<int()>("{a=1,b={c=2,d={e=3,f=4},g=5},h=6}.b.d.f")(), 4);
  EXPECT_TRUE(c().compileFn<bool()>("(1,\"jimmy\",13L).1 == \"jimmy\"")());
  EXPECT_TRUE(c().compileFn<bool()>("(if (0 == 0) then (1,2) else (3,4)).0 == 1")());

  using FWeight = std::pair<unsigned char, double>;
  using FWeights = array<FWeight>;
  EXPECT_EQ(c().compileFn<FWeights*()>("[(0XAE, 1.2),(0XBD, 2.4),(0XFF, 5.9)]")()->data[1].second, 2.4);
}

TEST(Structs, Reflect) {
  EXPECT_EQ(c().compileFn<DynStructTest*()>("{f=true, a=42L, b=100L}")()->a, uint64_t(42));
}

TEST(Structs, Functions) {
  EXPECT_EQ(c().compileFn<int()>("(\\x.{a=1,b=x,c=9})(10).b")(), 10);
  EXPECT_EQ(c().compileFn<int()>("(\\r.10+r.x)({y=1,x=100})")(), 110);
}

TEST(Structs, Bindings) {
  EXPECT_TRUE(c().compileFn<bool()>("bob.x == 42")());
  EXPECT_TRUE(c().compileFn<bool()>("bob.y > 42.0 and bob.y < 43.0")());
  EXPECT_TRUE(c().compileFn<bool()>("bob.z == \"Hello!\"")());
  EXPECT_TRUE(c().compileFn<bool()>("bob.w == 'c'")());

  EXPECT_TRUE(c().compileFn<array<char>*()>("show(genstruct)") != nullptr);
}

// a record with opaque C++ types (stored inline) in non-final field positions
// (issue #506: 'Show' could not be derived when an inline opaque field had any
// fields after it, because record deconstruction failed on such records)
DEFINE_STRUCT(
  InteriorOpaque,
  (std::string, a),
  (double,      b),
  (std::string, c),
  (int,         d)
);

TEST(Structs, ShowInteriorOpaqueFields) {
  static InteriorOpaque io;
  io.a = "x";
  io.b = 3.25;
  io.c = "y";
  io.d = 7;
  c().bind("interiorOpaque", &io);

  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>("show(interiorOpaque)")()), "{a=\"x\", b=3.25, c=\"y\", d=7}");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>("show(recordTail(interiorOpaque))")()), "{b=3.25, c=\"y\", d=7}");
}

// the same decomposition through the tuple branch: an inline opaque type in
// non-final tuple position
TEST(Structs, ShowInteriorOpaqueTuple) {
  hobbes::tuple<std::string, int, double> p("abc", 42, 1.5);
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*(const hobbes::tuple<std::string, int, double>&)>("p", "show(p)")(p)), "(\"abc\", 42, 1.5)");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*(const hobbes::tuple<std::string, int, double>&)>("p", "show(tupleTail(p))")(p)), "(42, 1.5)");
}

// and one level deeper: a nested struct member (with its own padding and its
// own interior opaque field) between other fields
DEFINE_STRUCT(
  InnerOpaque,
  (std::string, s),
  (int,         y),
  (long,        z)
);

DEFINE_STRUCT(
  OuterOpaque,
  (std::string, a),
  (InnerOpaque, in),
  (double,      d)
);

TEST(Structs, ShowNestedInteriorOpaqueFields) {
  static OuterOpaque oo;
  oo.a = "x";
  oo.in.s = "y";
  oo.in.y = 2;
  oo.in.z = 3;
  oo.d = 1.5;
  c().bind("outerOpaque", &oo);

  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>("show(outerOpaque)")()), "{a=\"x\", in={s=\"y\", y=2, z=3}, d=1.5}");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>("show(recordTail(outerOpaque))")()), "{in={s=\"y\", y=2, z=3}, d=1.5}");
}

TEST(Structs, NoDuplicateFieldNames) {
  // reject outright construction of structs with duplicate field names
  bool introExn = false;
  try {
    c().compileFn<int()>("{x=1, x='c'}.x");
  } catch (std::exception&) {
    introExn = true;
  }
  EXPECT_TRUE( introExn && "Expected rejection of record introduction with duplicate field names" );

  // reject roundabout construction of structs with duplicate field names
  introExn = false;
  try {
    c().compileFn<void()>("print(recordAppend({x=1},{x=2}))");
  } catch (std::exception&) {
    introExn = true;
  }
  EXPECT_TRUE( introExn && "Expected rejection of roundabout record introduction with duplicate field names" );
}

TEST(Structs, Assignment) {
  bool assignExn = false;
  try {
    c().compileFn<void()>("bob.x <- 'c'")();
  } catch (std::exception&) {
    assignExn = true;
  }
  EXPECT_TRUE( assignExn && "Expected char assignment to int field to fail to compile (mistake in assignment compilation?)" );

  c().compileFn<void()>("bob.x <- 90")();
  EXPECT_TRUE(c().compileFn<bool()>("bob.x == 90")());

  c().compileFn<void()>("bob.y <- 0.1")();
  EXPECT_TRUE(c().compileFn<bool()>("bob.y > 0.0 and bob.y < 1.0")());

  // assignment between std::string and [char]
  c().compileFn<void()>("bob.z <- \"Word\"")();
  EXPECT_TRUE(c().compileFn<bool()>("bob.z == \"Word\"")());

  // this one will also test correctness of assignment within array comprehensions
  c().compileFn<void()>("let _ = [bob.w <- 'a' | _ <- [0..10]] in ()")();
  EXPECT_TRUE(c().compileFn<bool()>("bob.w == 'a'")());
}

TEST(Structs, Objects) {
  // test array construction of opaque pointers inside structures
  try {
    c().compileFn<void()>("let s = show([bob.z | _ <- [0..10]]) in ()")();
  } catch (std::exception& ex) {
    std::cout << ex.what() << std::endl;
    EXPECT_TRUE(false && "Array construction over opaque pointer struct members failed.");
  }

  // test record/tuple construction of opaque pointers into structures
  EXPECT_TRUE(c().compileFn<bool()>("(bob.z, bob.z) === (bob.z, bob.z)")());
}

TEST(Structs, Prelude) {
  // test prelude generic struct functions (equality/show)
  EXPECT_TRUE(c().compileFn<bool()>("(1, 'c', 3L) == (1, 'c', 3L)")());
  EXPECT_TRUE(c().compileFn<bool()>("show((1,'c',3L)) == \"(1, 'c', 3)\"")());
  EXPECT_TRUE(c().compileFn<bool()>("{x=1, y='c', z=3L} == {x=1, y='c', z=3L}")());

  // test structural subtyping conversion for records
  EXPECT_EQ(c().compileFn<int()>("(convert({w=3,x=0xdeadbeef,y=42S,z=4.45}) :: {y:int,z:double,w:long}).y")(), 42);

  // test ordering in structs and tuples
  EXPECT_TRUE(c().compileFn<bool()>("(1,2,3) < (1,2,4)")());
  EXPECT_TRUE(c().compileFn<bool()>("(1,2,3) <= (1,2,3)")());
  EXPECT_TRUE(c().compileFn<bool()>("{x=1,y=2} < {x=1,y=3}")());
  EXPECT_TRUE(c().compileFn<bool()>("{x=1,y=2} <= {x=1,y=2}")());
}

// weird alignment tests
typedef char l1ft[48];
DEFINE_STRUCT(AlignA,
  (l1ft, data)
);

typedef char ibft[50];
DEFINE_STRUCT(AlignB,
  (ibft, data)
);

TEST(Structs, LiftTuple) {
  hobbes::tuple<short, int, std::string> p(42, 314159, "jimmy");
  EXPECT_TRUE(c().compileFn<bool(const hobbes::tuple<short,int,std::string>&)>("p", "p==(42,314159,\"jimmy\")")(p));
}

using MaybeAlignA = variant<unit, AlignA>;
using MaybeAlignB = variant<unit, AlignB>;

DEFINE_STRUCT(AlignTest,
  (MaybeAlignA, ma),
  (MaybeAlignB, mb)
);
const AlignTest* makeAT() { return new AlignTest(); }

struct PadTest {
  int  x;
  long y;
};

TEST(Structs, Alignment) {
  c().bind("makeAT", &makeAT);
  EXPECT_TRUE(true);

  static_assert(std::is_standard_layout<PadTest>::value, "must be standard layout to use offsetof");

  Record::Members ms;
  ms.push_back(Record::Member("x", lift<int>::type(c()), offsetof(PadTest, x)));
  ms.push_back(Record::Member("y", lift<long>::type(c()), offsetof(PadTest, y)));
  MonoTypePtr pty(Record::make(Record::withExplicitPadding(ms)));

  PadTest p;
  p.x = 1; p.y = 42;
  c().bind(polytype(pty), "padTest", &p);
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>("show(padTest)")()), "{x=1, y=42}");
}


// Each recordSuffix site is rewritten by the AppendsTo constraint it carries.
// The unqualifier used to rewrite every recordSuffix it saw with whichever
// constraint it was resolving, so two sites in one expression both read with
// the first site's layout.
TEST(Structs, eachRecordSuffixSiteUsesItsOwnConstraint) {
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>(
    "show(((recordSuffix::(AppendsTo {z:int} {a:int,b:int,c:int,d:int} {z:int,a:int,b:int,c:int,d:int})=>_)({z=0,a=1,b=2,c=3,d=4}), "
          "(recordSuffix::(AppendsTo {p:int} {q:int} {p:int,q:int})=>_)({p=1,q=2})))")()),
    "({a=1, b=2, c=3, d=4}, {q=2})");
}

// A record or array made of constants is itself made a constant. A member
// that is a record inside another constant (a member of a constant record,
// an element of a constant array) reached that as a pointer into the outer
// constant, and the outer constant (if the member was its first) or the
// pointer was copied in its place, so what came after was read from the wrong
// bytes.
TEST(Structs, AMemberOfAConstantRecordIsCopiedAsItself) {
  EXPECT_EQ(c().compileFn<long()>("({x={a=1,b=2L}, y=103L}.x, 7L).1")(), 7L);
  EXPECT_EQ(c().compileFn<long()>("let r = {x={a=1,b=2L}, y=103L} in (5L, r.x, 7L).2")(), 7L);
  EXPECT_EQ(c().compileFn<long()>("let r = {x={a=1,b=2L}, y=103L} in {p=r.x, q=7L}.q")(), 7L);
  // not the first member
  EXPECT_EQ(c().compileFn<int()>("let r = {w=9L, x={a=1,b=2L}, y=103L} in (r.x, 7L).0.a")(), 1);
  EXPECT_EQ(c().compileFn<long()>("let r = {w=9L, x={a=1,b=2L}, y=103L} in (r.x, 7L).0.b")(), 2L);
  EXPECT_EQ(c().compileFn<long()>("let r = {w=9L, x={a=1,b=2L}, y=103L} in (r.x, 7L).1")(), 7L);
  // a member of a member
  EXPECT_EQ(c().compileFn<int()>("let r = {w=9L, x={a=1,b={c=2L,d=3}}, y=103L} in (r.x.b, 7L).0.d")(), 3);
  // in a constant array
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>("let r = {x={a=1,b=2L}, y=103L} in show([r.x, r.x])")()), "[{a=1, b=2}, {a=1, b=2}]");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>("let r = {w=9L, x={a=1,b=2L}, y=103L} in show([r.x, r.x])")()), "[{a=1, b=2}, {a=1, b=2}]");
}

// The same for an element of a constant array, read without the bounds check
// that 'xs[i]' makes (as the code of a match on an array reads it).
TEST(Structs, AnElementOfAConstantArrayIsCopiedAsItself) {
  LexicalAnnotation la;
  auto rec = [&](int a, long b) {
    MkRecord::FieldDefs fs;
    fs.push_back(MkRecord::FieldDef("a", ExprPtr(new Int(a, la))));
    fs.push_back(MkRecord::FieldDef("b", ExprPtr(new Long(b, la))));
    return ExprPtr(new MkRecord(fs, la));
  };
  auto second = [&](size_t i, const std::string& of) {
    Exprs es;
    es.push_back(rec(1, 2L));
    es.push_back(rec(3, 4L));
    ExprPtr element(new AIndex(ExprPtr(new MkArray(es, la)), ExprPtr(new Long(static_cast<long>(i), la)), la));
    MkRecord::FieldDefs fs;
    fs.push_back(MkRecord::FieldDef(".f0", element));
    fs.push_back(MkRecord::FieldDef(".f1", ExprPtr(new Long(7L, la))));
    ExprPtr pair(new MkRecord(fs, la));
    return of.empty() ? ExprPtr(new Proj(pair, ".f1", la)) : ExprPtr(new Proj(ExprPtr(new Proj(pair, ".f0", la)), of, la));
  };
  EXPECT_EQ(c().compileFn<long()>(second(1, ""))(), 7L);
  EXPECT_EQ(c().compileFn<int()>(second(1, "a"))(), 3);
  EXPECT_EQ(c().compileFn<long()>(second(1, "b"))(), 4L);
  EXPECT_EQ(c().compileFn<int()>(second(0, "a"))(), 1);
  EXPECT_EQ(c().compileFn<long()>(second(0, "b"))(), 2L);
}

// A definition that names a record defined before it has that record's value: a record of its
// own, copied from the one named when the definition is evaluated. (Taken as a constant, the name
// was the address of the record named, stored where the record belongs.)
TEST(Structs, ADefinitionNamingARecordCopiesIt) {
  c().define("dnrRec",   "{f=1, g=2}");
  c().define("dnrAlias", "dnrRec");
  c().define("dnrIn",    "{a=dnrRec, b=3}");
  c().define("dnrTuple", "(dnrRec, 4)");
  c().define("dnrDeep",  "{p=dnrIn, q=(dnrTuple, dnrAlias)}");

  EXPECT_EQ(c().compileFn<int()>("dnrAlias.f")(), 1);
  EXPECT_EQ(c().compileFn<int()>("dnrAlias.g")(), 2);
  EXPECT_EQ(c().compileFn<int()>("dnrIn.a.f")(), 1);
  EXPECT_EQ(c().compileFn<int()>("dnrIn.a.g")(), 2);
  EXPECT_EQ(c().compileFn<int()>("dnrIn.b")(), 3);
  EXPECT_EQ(c().compileFn<int()>("dnrTuple.0.f")(), 1);
  EXPECT_EQ(c().compileFn<int()>("dnrTuple.0.g")(), 2);
  EXPECT_EQ(c().compileFn<int()>("dnrTuple.1")(), 4);
  EXPECT_EQ(c().compileFn<int()>("dnrDeep.p.a.g + dnrDeep.p.b + dnrDeep.q.0.0.f + dnrDeep.q.0.1 + dnrDeep.q.1.g")(), 2 + 3 + 1 + 4 + 2);
  EXPECT_TRUE(c().compileFn<bool()>("show(dnrIn) == \"{a={f=1, g=2}, b=3}\"")());

  // the same, where the record named is not a constant
  c().define("dnrMade",      "{f=1+length([1,2]), g=\"made\"}");
  c().define("dnrMadeAlias", "dnrMade");
  c().define("dnrMadeIn",    "{a=dnrMade, b=dnrMade.f}");
  EXPECT_EQ(c().compileFn<long()>("dnrMadeAlias.f")(), 3L);
  EXPECT_TRUE(c().compileFn<bool()>("dnrMadeAlias.g == \"made\"")());
  EXPECT_EQ(c().compileFn<long()>("dnrMadeIn.a.f + dnrMadeIn.b")(), 6L);
  EXPECT_TRUE(c().compileFn<bool()>("dnrMadeIn.a.g == \"made\"")());

  // each is a record of its own: a write to one is not a write to the record it was copied from
  c().compileFn<void()>("do { dnrMadeAlias.f <- 20L; dnrMadeIn.a.f <- 30L; dnrIn.a.f <- 40; return () }")();
  EXPECT_EQ(c().compileFn<long()>("dnrMade.f")(), 3L);
  EXPECT_EQ(c().compileFn<long()>("dnrMadeAlias.f")(), 20L);
  EXPECT_EQ(c().compileFn<long()>("dnrMadeIn.a.f")(), 30L);
  EXPECT_EQ(c().compileFn<int()>("dnrRec.f")(), 1);
  EXPECT_EQ(c().compileFn<int()>("dnrIn.a.f")(), 40);
  EXPECT_EQ(c().compileFn<int()>("dnrDeep.p.a.f")(), 1);}

// A record is passed around by reference, and is stored in another record by
// value. Each record here has a member that is not a constant, so that the
// record is made when the code runs.
TEST(Structs, ARecordIsSharedUntilItIsStored) {
  // another name for a record, or an argument, is the same record
  EXPECT_EQ(c().compileFn<int()>("(\\n.let r = {f=n, g=2}; s = r in do { r.f <- 5; return s.f })(1)")(), 5);
  EXPECT_EQ(c().compileFn<int()>("(\\n.let r = {f=n, g=2}; h = (\\q.do { q.f <- 9; return () }) in do { h(r); return r.f })(1)")(), 9);
  EXPECT_EQ(c().compileFn<int()>("(\\n.let r = (n, 2); s = r in do { r.0 <- 5; return s.0 })(1)")(), 5);

  // a record made a member of another is copied into it
  EXPECT_EQ(c().compileFn<int()>("(\\n.let r = {f=n, g=2}; s = {a=r, b=1} in do { r.f <- 5; return s.a.f })(1)")(), 1);
  EXPECT_EQ(c().compileFn<int()>("(\\n.let r = {f=n, g=2}; s = {a=r, b=1} in do { s.a.f <- 5; return r.f })(1)")(), 1);
  EXPECT_EQ(c().compileFn<int()>("(\\n.let r = {f=n, g=2}; s = {a=r, b=1} in do { s.a <- {f=5, g=6}; return r.f })(1)")(), 1);

  // an array in a record is not: the record has a reference to it
  EXPECT_EQ(c().compileFn<int()>("(\\n.let r = {f=[n,2], g=2}; s = {a=r, b=1} in do { r.f[0] <- 5; return s.a.f[0] })(1)")(), 5);
}

// A member that is a record is read as a reference to it, and a record
// written to such a member is written over the one that is there.
TEST(Structs, AMemberThatIsARecordIsReadByReference) {
  EXPECT_EQ(c().compileFn<int()>("(\\n.let s = {a={f=n,g=2}, b=1}; x = s.a in do { x.f <- 5; return s.a.f })(1)")(), 5);
  EXPECT_EQ(c().compileFn<int()>("(\\n.let s = {a={f=n,g=2}, b=1}; x = s.a in do { s.a <- {f=5,g=6}; return x.f })(1)")(), 5);
  EXPECT_EQ(c().compileFn<int()>("(\\n.let s = {a={f=n,g=2}, b=1}; x = s.a in do { s.a <- {f=5,g=6}; return x.g })(1)")(), 6);
  EXPECT_EQ(c().compileFn<int()>("(\\n.let s = {a={f=n,g={h=2}}}; x = s.a.g in do { s.a <- {f=7,g={h=8}}; return x.h })(1)")(), 8);
  EXPECT_EQ(c().compileFn<int()>("(\\n.let r = {f=n, g=2}; p = (r, 1); q = p.0 in do { q.f <- 5; return r.f + 10 * p.0.f })(1)")(), 51);
}

// A zeroed record has a zero for each member, and can be written to.
TEST(Structs, AZeroedRecordIsARecordOfZeros) {
  EXPECT_EQ(c().compileFn<int()>("let p = (newPrimZ()::{f:int,g:int}) in p.f + p.g")(), 0);
  EXPECT_EQ(c().compileFn<int()>("(\\n.let p = (newPrimZ()::{f:int,g:int}) in do { p.g <- n; return 10 * p.f + p.g })(7)")(), 7);
  EXPECT_EQ(c().compileFn<long()>("(\\n.let p = (newPrimZ()::{f:int,g:{h:long,i:bool}}); q = p.g in do { q.h <- n; return if p.g.i then 0L else p.g.h })(7L)")(), 7L);
}

// A record or tuple written with only constants in it is made from a constant,
// which is in memory that can't be written to. The record is a copy of it:
// writing to a member used to be a write to the constant itself, a fault where
// that memory is protected (#865).
// newPrim at a record type makes a record with nothing written to it. Each
// member can be written and then read, whatever its type; lean/HobbesCore has
// this as the term `rnew` (FillRecord.lean)
TEST(Structs, ANewRecordIsWrittenAMemberAtATime) {
  EXPECT_EQ(c().compileFn<long()>("do { r = newPrim()::{a:long, b:[char]}; r.a <- 7L; r.b <- \"four\"; return r.a + length(r.b) }")(), 11L);
  EXPECT_EQ(c().compileFn<long()>("do { r = newPrim()::{a:long, c:{x:long, y:double}}; r.c <- {x=3L, y=1.5}; r.a <- 4L; return r.a + r.c.x }")(), 7L);
  // a tuple is a record
  EXPECT_EQ(c().compileFn<long()>("do { p = newPrim()::(long * [long]); p.1 <- [1L, 2L, 3L]; p.0 <- 10L; return p.0 + length(p.1) }")(), 13L);
  // written twice, a member holds the second value
  EXPECT_EQ(c().compileFn<long()>("do { r = newPrim()::{a:long, b:long}; r.a <- 1L; r.b <- 2L; r.a <- 5L; return r.a + r.b }")(), 7L);
  // a zeroed record with a member that is an array: the members with a zero have it,
  // and the array is there once it is written
  EXPECT_EQ(c().compileFn<long()>("do { r = newPrimZ()::{id:long, text:[char]}; r.text <- \"abc\"; return r.id + length(r.text) }")(), 3L);
}

TEST(Structs, TheTailOfARecordIsTheSameRecord) {
  // the tail of a record is the record from its second member on
  EXPECT_EQ(c().compileFn<long()>("recordTail({a=1, b=2L, c=3}).b")(), 2L);
  EXPECT_EQ(c().compileFn<int()>("recordTail(recordTail({a=1, b=2L, c=3})).c")(), 3);
  EXPECT_EQ(c().compileFn<int()>("recordHeadValue({a=7, b=2L})")(), 7);
  // a tuple's tail is a tuple: its members are numbered from zero again
  EXPECT_EQ(c().compileFn<long()>("tupleTail((1, 2L, 3)).0")(), 2L);
  EXPECT_EQ(c().compileFn<int()>("tupleTail(tupleTail((1, 2L, 3))).0")(), 3);
  // it is not a copy: a member written through the tail is written in the record
  EXPECT_EQ(c().compileFn<long()>("let r = {a=1, b=2L, c=3}; _ = (recordTail(r).b <- 9L) in r.b")(), 9L);
  EXPECT_EQ(c().compileFn<int()>("let r = (1, 2L, 3); _ = (tupleTail(r).1 <- 8) in r.2")(), 8);
  // a new record can be written through its tails, a member at a time
  EXPECT_EQ(c().compileFn<long()>("do { r = newPrim()::{a:long, b:long, c:long}; r.a <- 1L; recordTail(r).b <- 2L; recordTail(recordTail(r)).c <- 4L; return r.a + r.b + r.c }")(), 7L);
}

TEST(Structs, ConvertWritesEachMemberOfItsResult) {
  // convert at a record makes the result and writes it a member at a time, each
  // by the function for the members from that one on
  EXPECT_EQ(c().compileFn<long()>("(convert({a = 3S, b = 4}) :: {a:int, b:long}).b")(), 4L);
  EXPECT_EQ(c().compileFn<int()>("(convert({a = 3S, b = 4}) :: {a:int, b:long}).a")(), 3);
  EXPECT_EQ(c().compileFn<long()>("(convert((3S, 4, 5L)) :: (int * long * long)).1")(), 4L);
  // a member that is a record is converted in place
  EXPECT_EQ(c().compileFn<long()>("(convert({a = {x = 1S, y = 2}, b = 4}) :: {a:{x:int, y:long}, b:long}).a.y")(), 2L);
}

TEST(Structs, ConvertFillsARecordInsideItsResultWhereItIs) {
  // the result is not zeroed: every member is written before it is handed back, and a
  // member that is a record is filled where it is, by the functions for its own members
  EXPECT_EQ(c().compileFn<long()>("(convert({a = {x = 1S, y = 2}, b = 4}) :: {a:{x:int, y:long}, b:long}).b")(), 4L);
  EXPECT_EQ(c().compileFn<int()>("(convert({a = {x = 1S, y = 2}, b = 4}) :: {a:{x:int, y:long}, b:long}).a.x")(), 1);
  EXPECT_EQ(c().compileFn<long()>("(convert((1S, (2S, 3), 4)) :: (int * (int * long) * long)).1.1")(), 3L);
  EXPECT_EQ(c().compileFn<int()>("(convert({a = {p = {x = 1S}, q = 2}, b = 4}) :: {a:{p:{x:int}, q:long}, b:long}).a.p.x")(), 1);
  EXPECT_EQ(c().compileFn<long()>("(convert({a = {p = {x = 1S}, q = 2}, b = 4}) :: {a:{p:{x:int}, q:long}, b:long}).a.q")(), 2L);
  EXPECT_EQ(c().compileFn<long()>("size((convert({a = [1S, 2S], b = 4}) :: {a:[int], b:long}).a)")(), 2L);

  // a new record's members that are records are part of it, there to be written to
  EXPECT_EQ(c().compileFn<long()>("do { r = newPrim()::{a:{x:long, y:long}, b:long}; r.a.x <- 1L; r.a.y <- 2L; r.b <- 4L; return r.a.x + r.a.y + r.b }")(), 7L);
}

TEST(Structs, FlipWritesEachMemberOfItsResult) {
  // an array of records as a record of arrays: the result is not zeroed, and each
  // member is written from the member of that name in the records
  EXPECT_EQ(c().compileFn<long()>("flip([{a = 1, b = 2L}, {a = 3, b = 4L}]).b[1]")(), 4L);
  EXPECT_EQ(c().compileFn<int()>("flip([{a = 1, b = 2L}, {a = 3, b = 4L}]).a[0]")(), 1);
  EXPECT_EQ(c().compileFn<long()>("size(flip([{a = 1, b = 2L, c = 3S}, {a = 3, b = 4L, c = 5S}]).c)")(), 2L);
  EXPECT_EQ(c().compileFn<long()>("size(flip([{a = 1, b = 2L}, {a = 3, b = 4L}]).b)")(), 2L);
  EXPECT_EQ(c().compileFn<long()>("size(flip([{a = 1, b = 2L}][0:0]).b)")(), 0L);
  EXPECT_EQ(c().compileFn<int()>("flip([{a = 1}]).a[0]")(), 1);
  EXPECT_EQ(c().compileFn<long()>("flip([{a = 1, b = {x = 2L, y = 3L}}, {a = 4, b = {x = 5L, y = 6L}}]).b[1].y")(), 6L);
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>("flip([{a = \"x\", b = 2L}, {a = \"yz\", b = 4L}]).a[1]")()), "yz");
}

TEST(Structs, ARecordOfConstantsCanBeWrittenTo) {
  EXPECT_EQ(c().compileFn<int()>("let r = {f=1, g=2} in do { r.f <- 5; return r.f + r.g }")(), 7);
  EXPECT_EQ(c().compileFn<int()>("let r = (1, 2) in do { r.0 <- 5; return r.0 + r.1 }")(), 7);
  EXPECT_EQ(c().compileFn<int()>("let r = {a={f=1, g=2}, b=(3, 4)} in do { r.a.f <- 5; r.b.1 <- 6; return r.a.f + r.a.g + r.b.0 + r.b.1 }")(), 16);

  // ... and each evaluation makes its own, as it does when a member is not a constant
  auto f = c().compileFn<int()>("let r = {f=1, g=2} in do { r.f <- r.f + 1; return r.f }");
  EXPECT_EQ(f(), 2);
  EXPECT_EQ(f(), 2);
  auto g = c().compileFn<int(int)>("n", "let r = {f=n, g=2} in do { r.f <- r.f + 1; return r.f }");
  EXPECT_EQ(g(1), 2);
  EXPECT_EQ(g(1), 2);

  // a record defined by name is one record, which a write changes for whoever reads it next
  c().define("structsConstRec865", "{f=1, g=2}");
  EXPECT_EQ(c().compileFn<int()>("do { structsConstRec865.f <- 5; return structsConstRec865.f }")(), 5);
  EXPECT_EQ(c().compileFn<int()>("structsConstRec865.f + structsConstRec865.g")(), 7);
  EXPECT_EQ(c().compileFn<int()>("let r = {a=structsConstRec865, b=1} in do { r.a.f <- 9; return structsConstRec865.f + r.a.f }")(), 14);
}

// C++ aligns a variant that can hold an int128 to 16 bytes, and so rounds the
// size of a struct that holds one up to a multiple of 16; the compiler aligns
// a variant to 8 at most
using Int128OrInt = variant<int128_t, int>;
DEFINE_STRUCT(StructsSizedOtherwise,
  (Int128OrInt, v),
  (long,        a)
);
DEFINE_STRUCT(StructsPlacedOtherwise,
  (long,        a),
  (Int128OrInt, v)
);

TEST(Structs, AStructOfAnotherSizeThanItsRecordIsRefused) {
  // an array of these would be stepped through 40 bytes at a time where C++ steps 48
  EXPECT_EQ(sizeof(StructsSizedOtherwise), size_t(48));
  bool refused = false;
  try {
    lift<StructsSizedOtherwise, true>::type(c());
  } catch (std::exception& ex) {
    refused = std::string(ex.what()).find("'StructsSizedOtherwise' is 48 bytes in C++ but 40 bytes as") != std::string::npos;
  }
  EXPECT_TRUE(refused);

  // with the members the other way round, it is where C++ put the variant that is refused
  EXPECT_EXCEPTION((lift<StructsPlacedOtherwise, true>::type(c())));
}

// 'recordTail' as a function from 'r' to 't', where 'r' and 't' are only known once the
// constraints in 'tys' are refined (which is after the function's own type is ascribed)
static std::string tailAt(const std::string& tailf, const std::string& head, const std::string& tys, const std::string& rec) {
  return "((((\\x." + tailf + "(x)) :: (ConsRecord q z r " + head + " t) => r -> t) :: (" + tys + ") => r -> t)(" + rec + "))";
}

TEST(Structs, ATailHasTheLayoutOfItsRecord) {
  // (these are only compiled: a tail at another layout has its members at other places)
  const std::string r0 = "Array [{a:[char], p:long}] r";
  const std::string r1 = "Array [{a:long, p:[char]}] r";
  const std::string r2 = "Array [{a:int, b:long, c:long}] r";
  const std::string r3 = "Array [([char] * long * long)] r";

  // where the tail's type is left to be determined by the record's, it is the record's tail
  EXPECT_EQ(c().compileFn<long()>(tailAt("recordTail", "\"a\" [char]", r0, "{a=\"AAAAAAAA\", p=3L}") + ".p")(), 3L);
  EXPECT_EQ(c().compileFn<long()>("length(" + tailAt("recordTail", "\"a\" long", r1, "{a=0L, p=\"abc\"}") + ".p)")(), 3L);
  EXPECT_EQ(c().compileFn<long()>(tailAt("recordTail", "\"a\" int", r2, "{a=1, b=2L, c=3L}") + ".c")(), 3L);
  EXPECT_EQ(c().compileFn<long()>(tailAt("tupleTail", "\".f0\" [char]", r3, "(\"A\", 2L, 3L)") + ".1")(), 3L);

  // a record made of the same members on its own is laid out from its start, so it isn't the tail
  EXPECT_EXCEPTION(c().compileFn<long()>(tailAt("recordTail", "\"a\" [char]", r0 + ", Array [{p:long}] t", "{a=\"AAAAAAAA\", p=0L}") + ".p"));
  EXPECT_EXCEPTION(c().compileFn<long()>("length(" + tailAt("recordTail", "\"a\" long", r1 + ", Array [{p:[char]}] t", "{a=0L, p=\"abc\"}") + ".p)"));
  EXPECT_EXCEPTION(c().compileFn<long()>(tailAt("recordTail", "\"a\" int", r2 + ", Array [{b:long, c:long}] t", "{a=1, b=2L, c=3L}") + ".c"));
  EXPECT_EXCEPTION(c().compileFn<long()>(tailAt("tupleTail", "\".f0\" [char]", r3 + ", Array [(long * long)] t", "(\"A\", 2L, 3L)") + ".1"));
}

TEST(Structs, ConsRecordIsStrictAboutTailsOnlyWhenTakingRecordsApart) {
  const auto pred = [](long fwd, long tup, const MonoTypePtr& r, const std::string& lbl, const MonoTypePtr& h, const MonoTypePtr& t) {
    return std::make_shared<Constraint>(RecordDeconstructor::constraintName(), list(tlong(fwd), tlong(tup), r, tstring(lbl), h, t));
  };
  const auto sat = [](const ConstraintPtr& cst) {
    return RecordDeconstructor().satisfied(c().typeEnv(), cst, nullptr);
  };

  Record::Members rms, tms;
  rms.push_back(Record::Member("a", primty("int")));
  rms.push_back(Record::Member("b", primty("long")));
  tms.push_back(Record::Member("b", primty("long")));
  const MonoTypePtr rec(Record::make(rms)), alone(Record::make(tms)), tail = is<Record>(rec)->tailType();

  EXPECT_TRUE(sat(pred(1, 0, rec, "a", primty("int"), tail)));
  EXPECT_FALSE(sat(pred(1, 0, rec, "a", primty("int"), alone)));
  EXPECT_TRUE(sat(pred(0, 0, rec, "a", primty("int"), tail)));
  EXPECT_TRUE(sat(pred(0, 0, rec, "a", primty("int"), alone)));

  const MonoTypePtr tup(tuplety(list(primty("int"), primty("long"), primty("long"))));
  const MonoTypePtr talone(tuplety(list(primty("long"), primty("long")))), ttail = is<Record>(tup)->tailType();

  EXPECT_TRUE(sat(pred(1, 1, tup, ".f0", primty("int"), ttail)));
  EXPECT_FALSE(sat(pred(1, 1, tup, ".f0", primty("int"), talone)));
  EXPECT_TRUE(sat(pred(0, 1, tup, ".f0", primty("int"), ttail)));
  EXPECT_TRUE(sat(pred(0, 1, tup, ".f0", primty("int"), talone)));

  // whatever was decided of a constraint before, it is checked where 'recordTail' is resolved with it
  const auto resolve = [&](const ConstraintPtr& cst, const char* fn, const MonoTypePtr& r, const MonoTypePtr& t) {
    cst->state = Constraint::Satisfied;
    ExprPtr f(var(fn, LexicalAnnotation::null()));
    f->type(qualtype(list(cst), functy(list(r), t)));
    return show(RecordDeconstructor().unqualify(c().typeEnv(), cst, f, nullptr));
  };
  EXPECT_EQ(resolve(pred(1, 0, rec, "a", primty("int"), tail), "recordTail", rec, tail), ".recordTail");
  EXPECT_EXCEPTION(resolve(pred(1, 0, rec, "a", primty("int"), alone), "recordTail", rec, alone));
  EXPECT_EQ(resolve(pred(1, 1, tup, ".f0", primty("int"), ttail), "tupleTail", tup, ttail), ".recordTail");
  EXPECT_EXCEPTION(resolve(pred(1, 1, tup, ".f0", primty("int"), talone), "tupleTail", tup, talone));
}

TEST(Structs, TailsAcrossPaddingAndRecordsMadeFromTails) {
  // members with padding between them stay where they are in the tail
  EXPECT_EQ(c().compileFn<long()>("recordTail({a=1S, b=2L, c='x', d=4L}).d")(), 4L);
  EXPECT_EQ(c().compileFn<double()>("recordTail(recordTail({a='x', b=2S, c=3.5, d='y'})).c")(), 3.5);
  EXPECT_EQ(c().compileFn<long()>("tupleTail(tupleTail(('x', 2, 'y', 4L))).1")(), 4L);
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>("show(recordTail({a='x', b=2, c='y', d=4L}))")()), "{b=2, c='y', d=4}");

  // a record made from a head and a tail has a layout of its own
  EXPECT_EQ(c().compileFn<long()>("(convert({a='x', b=2, c=3L}) :: {c:long, a:char, b:int}).c")(), 3L);
  EXPECT_EQ(c().compileFn<int()>("(convert({a='x', b=2, c=3L}) :: {c:long, a:char, b:int}).b")(), 2);
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>("show(map(\\p.p.b, [{a='x', b=2, c=3L}, {a='y', b=5, c=6L}]))")()), "[2, 5]");
}

// The member that a shorter record ends with can itself be a shorter record. That
// can be aligned to less than the one it was, and so be somewhere else in the
// record, where the source has padding.
TEST(Structs, ConvertToAShorterRecordInsideOfAShorterRecord) {
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>("show(convert({c=1, r={a=2, b=3L}}) :: {c:int, r:{a:int}})")()), "{c=1, r={a=2}}");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>("show(convert({a=1L, r={s=\"x\", z=5H}}) :: {a:long, r:{s:[char]}})")()), "{a=1, r={s=\"x\"}}");
  EXPECT_EQ(c().compileFn<char()>("(convert({c='x', d={e='y', r={a='z', b=3.5}}}) :: {c:char, d:{e:char, r:{a:char}}}).d.r.a")(), 'z');
  EXPECT_EQ(c().compileFn<int()>("(convert((1, (2, 3, 4L))) :: (int*(int*int))).1.1")(), 3);
  // (where the two are aligned alike, and where the member is not a record)
  EXPECT_EQ(c().compileFn<int()>("(convert({c=1, r={a=2, b=3}}) :: {c:int, r:{a:int}}).r.a")(), 2);
  EXPECT_EQ(c().compileFn<long()>("(convert({a='x', b=2L, c=3}) :: {a:char, b:long}).b")(), 2L);
  EXPECT_EQ(c().compileFn<int()>("(convert({c=1, r={a=2, b=3L}, d=4}) :: {c:int, r:{a:int, b:long}}).r.a")(), 2);
}

// A unit member takes up no space in a record. A record that was written out and given a name was made with
// a value for each of its unit members all the same, so that each member after one was given the value meant
// for the one before it, and the record was larger than the memory it was put in or smaller than what was read.
TEST(Structs, ANamedRecordHasNoSpaceForUnitMembers) {
  const std::pair<const char*, const char*> reads[] = {
    {"{u=(), b=20L}",                         "x.b == 20L"},
    {"{b=20L, u=()}",                         "x.b == 20L"},
    {"{a=1, u=(), b=20L}",                    "x.a == 1 and x.b == 20L"},
    {"{a='x', u=(), v=(), b=2S, w=(), c=3.5}", "x.a == 'x' and x.b == 2S and x.c == 3.5"},
    {"((), 5L)",                              "x.1 == 5L"},
    {"((), 5L, (), 18446744073709551618H)",   "x.1 == 5L and x.3 == 18446744073709551618H"},
    {"{u=(), s=\"text\", b=20L}",             "x.s == \"text\" and x.b == 20L"},
    {"{u=(), xs=[1L, 2L], b=3}",              "x.xs == [1L, 2L] and x.b == 3"},
    {"{u=(), r={v=(), c=7L}, b=20L}",         "x.r.c == 7L and x.b == 20L"},
    {"{u=(), f=\\y.y+1L, b=20L}",             "(x.f)(1L) == 2L and x.b == 20L"},
    {"{r={u=(), v=()}, b=20L}",               "x.b == 20L"},
    {"{b=20L, r={u=()}, c=3}",                "x.b == 20L and x.c == 3"},
    {"{u=(), v=()}",                          "x.u == ()"},
    {"[{u=(), b=20L}, {u=(), b=21L}]",        "map(.b, x) == [20L, 21L]"},
    {"[((), 5L, 'a'), ((), 6L, 'b')]",        "map(.1, x) == [5L, 6L] and map(.2, x) == \"ab\""},
    {"[(), ()]",                              "length(x) == 2L"}
  };
  size_t n = 0;
  for (const auto& r : reads) {
    const std::string name = "unitMembers" + str::from(n++);
    try {
      c().define(name, r.first);
      // (by its name, and where the value is made when the code runs)
      EXPECT_TRUE(c().compileFn<bool()>("let x = " + name + " in (" + r.second + ")")());
      EXPECT_TRUE(c().compileFn<bool()>("let x = " + std::string(r.first) + " in (" + r.second + ")")());
    } catch (const std::exception& ex) {
      EXPECT_EQ(std::string(r.first) + ": " + ex.what(), "");
    }
  }

  // one that is a member of another, and one that is written to
  c().define("unitMembersIn", "{u=(), r=unitMembers2, c=9L}");
  EXPECT_TRUE(c().compileFn<bool()>("unitMembersIn.r.b == 20L and unitMembersIn.c == 9L")());
  c().define("unitMembersSet", "{u=(), b=20L, c=30L}");
  EXPECT_TRUE(c().compileFn<bool()>("do { unitMembersSet.b <- 21L; return unitMembersSet.b == 21L and unitMembersSet.c == 30L }")());
}
