
#include <iostream>
#include <array>
#include <climits>

namespace hobbes {
template <typename T, size_t N>
  std::ostream& operator<<(std::ostream& o, const std::array<T,N>& x) {
    o << "[";
    if (!x.empty()) {
      o << x[0];
      for (size_t i = 1; i < x.size(); ++i) {
        o << ", " << x[i];
      }
    }
    o << "]";
    return o;
  }
}

#include <hobbes/fregion.H>
#include <hobbes/convert.H>

using namespace hobbes;

// the type we want to convert FROM (the type we receive)
using IArr = std::array<int, 5>;

DEFINE_VARIANT(
  Friend,
  (Bob,   int),
  (Frank, short)
);

DEFINE_STRUCT(
  From,
  (int,    x),
  (Friend, y),
  (int,    z),
  (IArr,   w)
);

// the type we want to convert TO
using LArr = std::array<size_t, 5>;

DEFINE_VARIANT(
  NewFriend,
  (Steve,   char),
  (George,  double),
  (Bob,     long),
  (Stewart, int),
  (Horace,  IArr),
  (Frank,   int)
);

DEFINE_STRUCT(
  To,
  (LArr,      w),
  (long,      z),
  (NewFriend, y),
  (int,       x)
);

// a source with padding between its fields (a at 0, b at 4, c at 8), and what it converts to
DEFINE_STRUCT(
  PadFrom,
  (char,  a),
  (int,   b),
  (short, c)
);

DEFINE_STRUCT(
  PadTo,
  (short, c),
  (long,  b),
  (char,  a)
);

// the same with the padded struct nested between two small fields
DEFINE_STRUCT(
  NestFrom,
  (char,    tag),
  (PadFrom, inner),
  (char,    last)
);

DEFINE_STRUCT(
  NestTo,
  (char,  last),
  (PadTo, inner),
  (char,  tag)
);

// a source with a field in the middle that has no size as described
DEFINE_STRUCT(
  SkipFrom,
  (char, a),
  (long, v),
  (int,  b)
);

DEFINE_STRUCT(
  SkipTo,
  (long, b),
  (char, a)
);

// two chars, converted out of a source that has a unit between them
DEFINE_STRUCT(
  TwoChars,
  (char, c),
  (char, a)
);

// a variant that lacks one of the constructors of 'Friend'
DEFINE_VARIANT(
  OnlyBob,
  (Bob, long)
);

#include "test.H"

TEST(Convert, convertibleTypes) {
  From from;
  from.x = 1;
  from.y = Friend::Frank(42);
  from.z = 3;
  for (size_t i = 0; i < 5; ++i) {
    from.w[i] = i;
  }
  hobbes::ty::desc dynamicFromType = hobbes::fregion::store<From>::storeType(); // could come from anywhere

  // make sure that this described 'from' value can be converted to type To
  auto cvt = hobbes::convert::into<To>::from(dynamicFromType);

  To to;
  cvt(&from, &to);

  // verify conversion worked as expected
  std::ostringstream fromS;
  fromS << from;
  EXPECT_EQ(fromS.str(), "{ x=1, y=|Frank=42|, z=3, w=[0, 1, 2, 3, 4] }");

  std::ostringstream toS;
  toS << to;
  EXPECT_EQ(toS.str(), "{ w=[0, 1, 2, 3, 4], z=3, y=|Frank=42|, x=1 }");
}


static hobbes::ty::desc padFromType(int ao, int bo, int co) {
  namespace ty = hobbes::ty;
  return ty::rec("a", ao, ty::prim("char"), "b", bo, ty::prim("int"), "c", co, ty::prim("short"));
}

// source values are converted out of the middle of an array, so that a wrong offset reads a neighbour
static void initPadFrom(PadFrom* xs, size_t n) {
  for (size_t i = 0; i < n; ++i) {
    memset(reinterpret_cast<void*>(&xs[i]), 0, sizeof(xs[i]));
    xs[i].a = static_cast<char>('a' + i);
    xs[i].b = static_cast<int>(100 * (i + 1));
    xs[i].c = static_cast<short>(10 * (i + 1));
  }
}

TEST(Convert, unstatedFieldOffsetsUseStandardLayout) {
  PadFrom from[3];
  initPadFrom(from, 3);

  // -1 at every field, as net.H describes structs
  auto cvt = hobbes::convert::into<PadTo>::from(padFromType(-1, -1, -1));
  PadTo to;
  cvt(&from[1], &to);
  EXPECT_EQ(to.a, 'b');
  EXPECT_EQ(to.b, 200L);
  EXPECT_EQ(to.c, 20);

  // stated and unstated offsets in one struct: each unstated one is the standard offset of its field
  auto mixed = hobbes::convert::into<PadTo>::from(padFromType(0, -1, 8));
  PadTo mto;
  mixed(&from[1], &mto);
  EXPECT_EQ(mto.a, 'b');
  EXPECT_EQ(mto.b, 200L);
  EXPECT_EQ(mto.c, 20);

  // and offsets stated at every field still convert, up to the last one that fits
  auto stated = hobbes::convert::into<PadTo>::from(padFromType(0, 4, 8));
  PadTo sto;
  stated(&from[1], &sto);
  EXPECT_EQ(sto.a, 'b');
  EXPECT_EQ(sto.b, 200L);
  EXPECT_EQ(sto.c, 20);
  hobbes::convert::into<PadTo>::from(padFromType(0, 4, 10));
}

TEST(Convert, unstatedFieldOffsetsInNestedStruct) {
  namespace ty = hobbes::ty;

  NestFrom from[3];
  for (size_t i = 0; i < 3; ++i) {
    memset(reinterpret_cast<void*>(&from[i]), 0, sizeof(from[i]));
    from[i].tag  = static_cast<char>('p' + i);
    from[i].last = static_cast<char>('x' + i);
    initPadFrom(&from[i].inner, 1);
    from[i].inner.b += static_cast<int>(i);
  }

  auto cvt = hobbes::convert::into<NestTo>::from(
    ty::rec("tag", -1, ty::prim("char"), "inner", -1, padFromType(-1, -1, -1), "last", -1, ty::prim("char"))
  );
  NestTo to;
  cvt(&from[1], &to);
  EXPECT_EQ(to.tag, 'q');
  EXPECT_EQ(to.last, 'y');
  EXPECT_EQ(to.inner.a, 'a');
  EXPECT_EQ(to.inner.b, 101L);
  EXPECT_EQ(to.inner.c, 10);
}

TEST(Convert, badFieldOffsetsAreRefused) {
  namespace ty = hobbes::ty;

  // a negative offset other than -1
  EXPECT_EXCEPTION_MSG(hobbes::convert::into<PadTo>::from(padFromType(0, -2, 8)), std::runtime_error, "invalid offset");
  EXPECT_EXCEPTION_MSG(hobbes::convert::into<PadTo>::from(padFromType(-4, 4, 8)), std::runtime_error, "invalid offset");

  // a field that would end, or start, past the end of the struct (which is 12 bytes)
  EXPECT_EXCEPTION_MSG(hobbes::convert::into<PadTo>::from(padFromType(0, 4, 11)),   std::runtime_error, "not within its struct");
  EXPECT_EXCEPTION_MSG(hobbes::convert::into<PadTo>::from(padFromType(0, 12, 8)),   std::runtime_error, "not within its struct");
  EXPECT_EXCEPTION_MSG(hobbes::convert::into<PadTo>::from(padFromType(4096, 4, 8)), std::runtime_error, "not within its struct");

  // the same in a nested struct
  EXPECT_EXCEPTION_MSG(
    hobbes::convert::into<NestTo>::from(ty::rec("tag", -1, ty::prim("char"), "inner", -1, padFromType(0, 4, 64), "last", -1, ty::prim("char"))),
    std::runtime_error,
    "not within its struct"
  );

  // an offset near the largest that can be stated
  EXPECT_EXCEPTION_MSG(hobbes::convert::into<PadTo>::from(padFromType(0, 4, INT_MAX)),     std::runtime_error, "not within its struct");
  EXPECT_EXCEPTION_MSG(hobbes::convert::into<PadTo>::from(padFromType(0, INT_MAX - 3, 8)), std::runtime_error, "not within its struct");

  // an unstated offset after a field that can't be sized can't be worked out
  EXPECT_EXCEPTION_MSG(
    hobbes::convert::into<SkipTo>::from(ty::rec("a", -1, ty::prim("char"), "v", -1, ty::array(ty::prim("char")), "b", -1, ty::prim("int"))),
    std::runtime_error,
    "variable-length array"
  );
}

TEST(Convert, statedOffsetsBesideUnsizableField) {
  namespace ty = hobbes::ty;

  // a struct that can't be sized still converts by its stated offsets, as before
  SkipFrom from;
  memset(reinterpret_cast<void*>(&from), 0, sizeof(from));
  from.a = 'k';
  from.b = 7;

  auto cvt = hobbes::convert::into<SkipTo>::from(
    ty::rec("a", 0, ty::prim("char"), "v", 8, ty::array(ty::prim("char")), "b", 16, ty::prim("int"))
  );
  SkipTo to;
  cvt(&from, &to);
  EXPECT_EQ(to.a, 'k');
  EXPECT_EQ(to.b, 7L);
}

TEST(Convert, primitiveWithRepresentationIsRefused) {
  namespace ty = hobbes::ty;

  // a 'double' represented by unit has size 0 where the struct is laid out, but would be read as 8 bytes
  EXPECT_EXCEPTION_MSG(hobbes::convert::into<double>::from(ty::prim("double", ty::prim("unit"))), std::runtime_error, "with a representation");
  EXPECT_EXCEPTION_MSG(hobbes::convert::into<char>::from(ty::prim("char", ty::prim("unit"))),     std::runtime_error, "with a representation");
  EXPECT_EXCEPTION_MSG(hobbes::convert::into<long>::from(ty::prim("int", ty::prim("char"))),      std::runtime_error, "with a representation");
  EXPECT_EXCEPTION_MSG(hobbes::convert::into<int>::from(ty::prim("int", ty::prim("int"))),        std::runtime_error, "with a representation");

  EXPECT_EXCEPTION_MSG(
    hobbes::convert::into<PadTo>::from(ty::rec("a", -1, ty::prim("char"), "b", -1, ty::prim("int", ty::prim("unit")), "c", -1, ty::prim("short"))),
    std::runtime_error,
    "with a representation"
  );

  // plain primitives convert as before
  int    i = 42;
  double d = 0;
  hobbes::convert::into<double>::from(ty::prim("int"))(&i, &d);
  EXPECT_EQ(d, 42.0);
}

TEST(Convert, variantConstructorMissingInDestination) {
  auto cvt = hobbes::convert::into<OnlyBob>::from(hobbes::fregion::store<Friend>::storeType());

  Friend  bob = Friend::Bob(9);
  OnlyBob to  = OnlyBob::Bob(0);
  cvt(&bob, &to);
  std::ostringstream toS;
  toS << to;
  EXPECT_EQ(toS.str(), "|Bob=9|");

  // 'Frank' has nowhere to go: this is an error rather than a call through a missing entry
  Friend frank = Friend::Frank(3);
  EXPECT_EXCEPTION_MSG(cvt(&frank, &to), std::runtime_error, "constructor tag");
}

TEST(Convert, statedOffsetsOfTupleWithUnit) {
  namespace ty = hobbes::ty;

  // a C++ tuple gives unit a byte, so the second char is at 2 (where 'ty::sizeOf' says the struct ends)
  using CUC = hobbes::tuple<char, hobbes::unit, char>;
  EXPECT_EQ((hobbes::offsetAt<1, CUC::offs>::value), size_t(1));
  EXPECT_EQ((hobbes::offsetAt<2, CUC::offs>::value), size_t(2));

  ty::desc cuc = ty::rec("a", 0, ty::prim("char"), "u", 1, ty::prim("unit"), "c", 2, ty::prim("char"));
  EXPECT_EQ(ty::sizeOf(cuc), size_t(2));

  char from[4] = { 'x', 0, 'y', 0 };
  auto cvt = hobbes::convert::into<TwoChars>::from(cuc);
  TwoChars to;
  cvt(from, &to);
  EXPECT_EQ(to.a, 'x');
  EXPECT_EQ(to.c, 'y');

  // the same with the unit inside a nested struct
  hobbes::convert::into<TwoChars>::from(
    ty::rec("a", 0, ty::prim("char"), "n", 1, ty::rec("u", 0, ty::prim("unit"), "v", 1, ty::prim("unit")), "c", 3, ty::prim("char"))
  );

  // one past that is still refused
  EXPECT_EXCEPTION_MSG(
    hobbes::convert::into<TwoChars>::from(ty::rec("a", 0, ty::prim("char"), "u", 1, ty::prim("unit"), "c", 3, ty::prim("char"))),
    std::runtime_error,
    "not within its struct"
  );
}

TEST(Convert, variantPayloadOffsetCountsEveryConstructor) {
  namespace ty = hobbes::ty;

  // the source is |Bob:int, Zed:long|, whose payload is at 8 because of Zed, which the destination lacks
  ty::Variant::Ctors cs;
  cs.push_back(ty::Variant::Ctor("Bob", 0, ty::prim("int")));
  cs.push_back(ty::Variant::Ctor("Zed", 1, ty::prim("long")));
  ty::desc src = ty::variant(cs);
  EXPECT_EQ(ty::sizeOf(src), size_t(16));

  struct { uint32_t tag; int32_t pad; int32_t payload; int32_t rest; } from = { 0, 77, 9, 0 };

  auto cvt = hobbes::convert::into<OnlyBob>::from(src);
  OnlyBob to = OnlyBob::Bob(0);
  cvt(&from, &to);
  std::ostringstream toS;
  toS << to;
  EXPECT_EQ(toS.str(), "|Bob=9|");
}
