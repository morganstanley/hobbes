
#include <limits>
#include <exception>
#include <hobbes/hobbes.H>
#include <stdexcept>
#include "test.H"

using namespace hobbes;
static cc& c() { static __thread cc* x = nullptr; if (x == nullptr) { x = new cc(); } return *x; }

#define EXPTEST(s) EXPECT_TRUE(c().compileFn<bool()>(s)())

TEST(Prelude, AMapping) {
  EXPTEST("apply(\\x.iadd(x,x), 2) == 4");
  EXPTEST("apply((\\x.\\y.iadd(x,y))(1), 2) == 3");

  EXPTEST("size([1,2,3]) == 3L");
  EXPTEST("element([1,2,3], 0L) == 1");
}

TEST(Prelude, Arith) {
}

TEST(Prelude, Timespan) {
  EXPECT_EQ(microseconds(c().compileFn<timespanT()>("20us")()), size_t(20));
  EXPECT_EQ(milliseconds(c().compileFn<timespanT()>("20ms")()), size_t(20));
  EXPECT_EQ(seconds(c().compileFn<timespanT()>("20s")()), size_t(20));
}

TEST(Prelude, COrd) {
  EXPTEST("(convert({a=1,b=2,c=3}) :: {c:long,a:int}) == {c=3L,a=1}");

  EXPTEST("(1,2) < (1,3)");
  EXPTEST("(1,2) < (3,4)");
}

TEST(Prelude, Eq) {
  EXPTEST("[1..10] == [1,2,3,4,5,6,7,8,9,10]");
  EXPTEST("\"foo\" ~ \"FOO\"");
  EXPTEST("1 == 1L");
}

TEST(Prelude, FArray) {
  EXPTEST("any(\\x.x==9, [1..10])");
  EXPTEST("some(\\x.x==9, [1..10]) === |1=9|");
  EXPTEST("map(\\x.x+9, [1..10]) == [10, 11, 12, 13, 14, 15, 16, 17, 18, 19]");
  EXPTEST("sum([1..10]) == 55");
  EXPTEST("sum([1L..10L]) == 55L");
  EXPTEST("sum(0x000102) == 3");
}

TEST(Prelude, List) {
  EXPTEST("lfoldl(\\r x.cons(x, r), nil(), cons(1, cons(2, cons(3, nil())))) == cons(3, cons(2, cons(1, nil())))");
  EXPTEST("toArray(cons(1, cons(2, cons(3, nil())))) == [1,2,3]");
}

TEST(Prelude, Lookup) {
  EXPTEST("lookup(1, [(0, 'a'), (1, 'b'), (2, 'c')]) === |1='b'|");
  EXPTEST("[(0, 'a'), (1, 'b'), (2, 'c')].1 === |1='b'|");
}

TEST(Prelude, Set) {
  EXPTEST("'o' in \"foobar\"");
  EXPTEST("\"oba\" in \"foobar\"");
  EXPTEST("5 in [1..20]");
  EXPTEST("[5..15] in [1..20]");
  EXPTEST("0xbeef in 0xdeadbeef");
}

TEST(Prelude, Sort) {
  EXPTEST("sort([1..10]) == [1..10]");
  EXPTEST("sort([7,5,1,0,22,8,3,24]) == [0,1,3,5,7,8,22,24]");
  EXPTEST("sortBy((<), [1..10]) == [1..10]");
  EXPTEST("sortBy((<), [7,5,1,0,22,8,3,24]) == [0,1,3,5,7,8,22,24]");
}

// sortedSubRange(p, b, e, xs) is the elements of a sorted xs whose keys are
// from b up to e, wherever in xs they are
TEST(Prelude, SortedSubRange) {
  EXPTEST("sortedSubRange(id, 3L, 7L, [1L..10L]) == [3L..6L]");
  EXPTEST("sortedSubRange(id, 0L, 3L, [1L..10L]) == [1L, 2L]");
  EXPTEST("sortedSubRange(id, 1L, 2L, [1L..10L]) == [1L]");
  EXPTEST("size(sortedSubRange(id, 4L, 4L, [1L..10L])) == 0L");
  // a range that starts past the first element looks for its end in what is
  // left of xs, not that many elements on from where it starts
  EXPTEST("sortedSubRange(id, 5L, 100L, [1L..10L]) == [5L..10L]");
  EXPTEST("sortedSubRange(id, 10L, 11L, [1L..10L]) == [10L]");
  EXPTEST("sortedSubRange(id, 2L, 11L, [1L..10L]) == [2L..10L]");
  EXPTEST("size(sortedSubRange(id, 20L, 30L, [1L..10L])) == 0L");
  EXPTEST("sortedSubRange(.0, 2L, 9L, [(1L, 'a'), (2L, 'b'), (2L, 'c'), (5L, 'd')]) == [(2L, 'b'), (2L, 'c'), (5L, 'd')]");
}

TEST(Prelude, SScan) {
  EXPTEST("unique([1..10]) == [1..10]");
  EXPTEST("unique([1L..1500000L]) == [1L..1500000L]");
  EXPTEST("unique([3,1,2,3,1]) == [1,2,3]");

  // a key that sorts before every group found so far pushes all of them down
  // (ascending input only ever appends) -- this used to recurse once per group
  EXPTEST("length(unique([1..200000] ++ [0])) == 200001L");
  EXPTEST("length(countBy(id, [1..200000] ++ [0])) == 200001L");
  EXPTEST("length(groupBy(id, [1..200000] ++ [0])) == 200001L");
}

TEST(Prelude, SScanJoins) {
  EXPTEST("preJoinBy(id, [1,2,2,5], id, [2,3,5,5]) == [(1,[1],[]),(2,[2,2],[2]),(3,[],[3]),(5,[5],[5,5])]");
  EXPTEST("preJoinBy(id, [7,8,9], id, [1,2]) == [(1,[],[1]),(2,[],[2]),(7,[7],[]),(8,[8],[]),(9,[9],[])]");
  EXPTEST("preJoinBy(id, [1,2], id, [7,8,9]) == [(1,[1],[]),(2,[2],[]),(7,[],[7]),(8,[],[8]),(9,[],[9])]");
  EXPTEST("length(preJoinBy(id, []::[int], id, []::[int])) == 0L");
  EXPTEST("joinBy(.0, [(1,\"a\"),(2,\"b\")], .0, [(2,\"x\"),(3,\"y\")]) == [((2,\"b\"),(2,\"x\"))]");
  EXPTEST("outerJoinBy(id, [1,2,2,5], -1, id, [2,3,5,5], -2) == [(1,1,-2),(2,2,2),(2,2,2),(3,-1,3),(5,5,5),(5,5,5)]");

  // merging the two sides' groups used to recurse once per group
  EXPTEST("length(joinBy(id, [1..300000], id, [1..300000])) == 300000L");
  EXPTEST("length(preJoinBy(id, [1..300000], id, [300001..600000])) == 600000L");
}

TEST(Prelude, Int128) {
  EXPECT_EQ(c().compileFn<int128_t()>("40H + 2S")(), 42);
  EXPECT_EQ(c().compileFn<int128_t()>("40H - 42S")(), -2);
  EXPECT_TRUE((c().compileFn<bool(int128_t)>("x", "x==42")(42)));
  EXPECT_EQ(hobbes::makeStdString(c().compileFn<const hobbes::array<char>*()>("show(42H)")()), "42");

  const int128_t halves = (int128_t(0x123456789abcdef0ULL) << 64) | int128_t(0xfedcba9876543210ULL);
  EXPECT_EQ(c().compileFn<uint64_t(int128_t)>("x", "ti162l(x)")(halves), 0xfedcba9876543210ULL);
  EXPECT_EQ(c().compileFn<uint64_t(int128_t)>("x", "ti162l(i16lshr(x, 64H))")(halves), 0x123456789abcdef0ULL);
  EXPECT_EXCEPTION(c().compileFn<uint64_t(int128_t)>("x", "unsafeCast(x)::long"));

  // INT128_MAX w/  'H'
  EXPECT_EQ((makeStdString(c().compileFn<const array<char>*()>("show(readInt128(\"170141183460469231731687303715884105727H\"))")())), "|1=170141183460469231731687303715884105727|");
  // INT128_MAX w/o 'H'
  EXPECT_EQ((makeStdString(c().compileFn<const array<char>*()>("show(readInt128(\"170141183460469231731687303715884105727\"))")())), "|1=170141183460469231731687303715884105727|");
  // INT128_MIN w/  'H'
  EXPECT_EQ((makeStdString(c().compileFn<const array<char>*()>("show(readInt128(\"-170141183460469231731687303715884105728H\"))")())), "|1=-170141183460469231731687303715884105728|");
  // INT128_MIN w/o 'H'
  EXPECT_EQ((makeStdString(c().compileFn<const array<char>*()>("show(readInt128(\"-170141183460469231731687303715884105728\"))")())), "|1=-170141183460469231731687303715884105728|");
  // underflow
  EXPECT_EQ((makeStdString(c().compileFn<const array<char>*()>("show(readInt128(\"-170141183460469231731687303715884105729\"))")())), "|0|");
  // overflow
  EXPECT_EQ((makeStdString(c().compileFn<const array<char>*()>("show(readInt128(\"170141183460469231731687303715884105728\"))")())), "|0|");

  // INT128_MAX
  EXPECT_EQ((makeStdString(c().compileFn<const array<char>*()>("show(170141183460469231731687303715884105727H)")())), "170141183460469231731687303715884105727");
  // INT128_MIN + 1
  EXPECT_EQ((makeStdString(c().compileFn<const array<char>*()>("show(-170141183460469231731687303715884105727H)")())), "-170141183460469231731687303715884105727");

  // INT128_MIN
  EXPECT_EXCEPTION_MSG((makeStdString(c().compileFn<const array<char>*()>("show(-170141183460469231731687303715884105728H)")())), std::exception, "literal 170141183460469231731687303715884105728 is not supported");
  // INT128_MIN - 1
  EXPECT_EXCEPTION_MSG((makeStdString(c().compileFn<const array<char>*()>("show(-170141183460469231731687303715884105729H)")())), std::exception, "literal 170141183460469231731687303715884105729 is not supported");
}

// int128 arithmetic is signed, wraps around, and shifts all 128 bits. (These
// are also what the Lean model's int128 is compared with: lean/README.md.)
TEST(Prelude, Int128ArithmeticIsSignedAndWraps) {
  // the greatest int128 and one more
  EXPECT_TRUE(c().compileFn<bool()>("(170141183460469231731687303715884105727H + 1H) < 0H")());
  EXPECT_TRUE(c().compileFn<bool()>("(0H - 1H) < 1H")());
  EXPECT_TRUE(c().compileFn<bool()>("i16gte(1H, 0H - 1H)")());

  // division rounds toward zero and the remainder has the dividend's sign
  EXPECT_TRUE(c().compileFn<bool()>("((0H - 7H) / 2H) == (0H - 3H)")());
  EXPECT_TRUE(c().compileFn<bool()>("((0H - 7H) % 2H) == (0H - 1H)")());
  EXPECT_TRUE(c().compileFn<bool()>("(36893488147419103232H * 4H) == 147573952589676412928H")());

  // a long widens with its sign, and narrowing keeps the low half
  EXPECT_EQ(c().compileFn<long()>("ti162l(i16neg(l2i16(5L)))")(), -5L);
  EXPECT_EQ(c().compileFn<long()>("ti162l(i16lshr(l2i16(0L - 1L), 64H))")(), -1L);
  EXPECT_EQ(c().compileFn<long()>("ti162l(i16lshr(l2i16(0L - 1L), 127H))")(), 1L);
  EXPECT_EQ(c().compileFn<long()>("ti162l(i16ashr(l2i16(0L - 2L), 127H))")(), -1L);
  EXPECT_EQ(c().compileFn<long()>("ti162l(i16lshr(i16shl(3H, 100H), 100H))")(), 3L);
  EXPECT_EQ(c().compileFn<long()>("ti162l(i16xor(i16or(i16and(12H, 10H), 1H), 3H))")(), 10L);
  EXPECT_TRUE(c().compileFn<bool()>("i16shl(1H, 100H) > 18446744073709551616H")());
}

TEST(Prelude, CharOrdersUnsignedAndTakesSignedRemainders) {
  // a char is ordered by the value of its byte, as std::string orders it
  EXPECT_TRUE(c().compileFn<bool()>("\"\\xc8\"[0] > 'a'")());
  EXPECT_TRUE(c().compileFn<bool()>("\"\\xff\"[0] >= \"\\x7f\"[0]")());
  EXPECT_TRUE(c().compileFn<bool()>("'a' < \"\\x80\"[0]")());
  EXPECT_TRUE(c().compileFn<bool()>("\"\\xc8\" > \"a\"")());
  EXPECT_TRUE(std::string("\xc8") > std::string("a"));

  // its remainder is the signed one: 0xc8 is -56, and -56 % 9 is -2
  // (compared in Hobbes, so the test does not depend on how a negative char is returned to C++)
  EXPECT_TRUE(c().compileFn<bool()>("(\"\\xc8\"[0] % \"\\x09\"[0]) == \"\\xfe\"[0]")());
  EXPECT_TRUE(c().compileFn<bool()>("(\"\\xc8\"[0] % \"\\x07\"[0]) == \"\\0\"[0]")());
  EXPECT_TRUE(c().compileFn<bool()>("('d' % \"\\x07\"[0]) == \"\\x02\"[0]")());

  // operands that are not constants, so nothing is folded away
  EXPECT_TRUE(c().compileFn<bool(char, char)>("x", "y", "(x % y) == \"\\xfe\"[0]")(static_cast<char>(0xc8), 9));
  EXPECT_TRUE(c().compileFn<bool(char, char)>("x", "y", "x > y")(static_cast<char>(0xc8), 'a'));

  // where a byte of the same bits gives the unsigned one: 200 % 9
  EXPECT_EQ(c().compileFn<unsigned char()>("0Xc8 % 0X09")(), 200 % 9);
}

// an integer division or remainder has no result for a divisor of zero, nor
// for the least number of a signed type divided by -1: both raise an error
// where the processor would stop the process with a signal
TEST(Prelude, ADivisionWithNoResultIsAnError) {
  auto ldiv = c().compileFn<long(long, long)>("a", "b", "a / b");
  auto lrem = c().compileFn<long(long, long)>("a", "b", "a % b");
  auto idiv = c().compileFn<int(int, int)>("a", "b", "a / b");
  auto irem = c().compileFn<int(int, int)>("a", "b", "a % b");
  auto sdiv = c().compileFn<short(short, short)>("a", "b", "a / b");
  auto bdiv = c().compileFn<unsigned char(unsigned char, unsigned char)>("a", "b", "a / b");
  auto brem = c().compileFn<unsigned char(unsigned char, unsigned char)>("a", "b", "a % b");
  auto crem = c().compileFn<char(char, char)>("a", "b", "a % b");

  const long lmin = std::numeric_limits<long>::min();
  const long lmax = std::numeric_limits<long>::max();
  const int  imin = std::numeric_limits<int>::min();
  const int  imax = std::numeric_limits<int>::max();

  // every division that has a result gives it, the ones next to those that have none included
  EXPECT_EQ(ldiv(7, 2), 3L);
  EXPECT_EQ(ldiv(-7, 2), -3L);
  EXPECT_EQ(lrem(-7, 2), -1L);
  EXPECT_EQ(ldiv(0, 5), 0L);
  EXPECT_EQ(ldiv(lmin, 1), lmin);
  EXPECT_EQ(ldiv(lmin + 1, -1), lmax);
  EXPECT_EQ(ldiv(lmin, -2), lmin / -2);
  EXPECT_EQ(lrem(lmin, 2), 0L);
  EXPECT_EQ(lrem(lmin + 1, -1), 0L);
  EXPECT_EQ(idiv(imin, 1), imin);
  EXPECT_EQ(idiv(imin + 1, -1), imax);
  EXPECT_EQ(irem(7, -1), 0);
  EXPECT_EQ(sdiv(-32767, -1), 32767);
  EXPECT_EQ(bdiv(255, 255), 1);
  EXPECT_EQ(brem(255, 1), 0);
  EXPECT_EQ(crem(-127, -1), 0);

#if !defined(__APPLE__)
  EXPECT_EXCEPTION_MSG(ldiv(1, 0), std::runtime_error, "Division by zero");
  EXPECT_EXCEPTION_MSG(ldiv(0, 0), std::runtime_error, "Division by zero");
  EXPECT_EXCEPTION_MSG(lrem(1, 0), std::runtime_error, "Division by zero");
  EXPECT_EXCEPTION_MSG(idiv(1, 0), std::runtime_error, "Division by zero");
  EXPECT_EXCEPTION_MSG(irem(1, 0), std::runtime_error, "Division by zero");
  EXPECT_EXCEPTION_MSG(sdiv(1, 0), std::runtime_error, "Division by zero");
  EXPECT_EXCEPTION_MSG(bdiv(1, 0), std::runtime_error, "Division by zero");
  EXPECT_EXCEPTION_MSG(brem(1, 0), std::runtime_error, "Division by zero");
  EXPECT_EXCEPTION_MSG(crem(1, 0), std::runtime_error, "Division by zero");

  EXPECT_EXCEPTION_MSG(ldiv(lmin, -1), std::runtime_error, "Division overflows");
  EXPECT_EXCEPTION_MSG(lrem(lmin, -1), std::runtime_error, "Division overflows");
  EXPECT_EXCEPTION_MSG(idiv(imin, -1), std::runtime_error, "Division overflows");
  EXPECT_EXCEPTION_MSG(irem(imin, -1), std::runtime_error, "Division overflows");
  EXPECT_EXCEPTION_MSG(sdiv(-32768, -1), std::runtime_error, "Division overflows");
  EXPECT_EXCEPTION_MSG(crem(-128, -1), std::runtime_error, "Division overflows");

  // a constant divisor is no different
  EXPECT_EXCEPTION_MSG(c().compileFn<long()>("1L / 0L")(), std::runtime_error, "Division by zero");
  EXPECT_EXCEPTION_MSG(c().compileFn<bool()>("(1H / 0H) == 0H")(), std::runtime_error, "Division by zero");
  EXPECT_EXCEPTION_MSG(c().compileFn<bool()>("(1H % 0H) == 0H")(), std::runtime_error, "Division by zero");
  EXPECT_EXCEPTION_MSG(c().compileFn<bool()>("(((0H - 170141183460469231731687303715884105727H) - 1H) / (0H - 1H)) == 0H")(), std::runtime_error, "Division overflows");
  EXPECT_EXCEPTION_MSG(c().compileFn<bool()>("i16shl(1H, 128H) == 0H")(), std::runtime_error, "Shift distance out of range: 128 for a value of 128 bits");
#endif

  EXPECT_TRUE(c().compileFn<bool()>("(((0H - 170141183460469231731687303715884105727H) - 1H) / 1H) < 0H")());
  EXPECT_TRUE(c().compileFn<bool()>("i16shl(1H, 127H) < 0H")());

  // a floating point division by zero has a result, and is not checked
  EXPECT_TRUE(c().compileFn<bool(double, double)>("a", "b", "(a / b) > 1000000.0")(1.0, 0.0));
}

// a shift has no result for a distance that is negative or is not less than
// the number of bits of the value shifted
TEST(Prelude, AShiftWithNoResultIsAnError) {
  auto lshl  = c().compileFn<long(long, long)>("a", "n", "lshl(a, n)");
  auto llshr = c().compileFn<long(long, long)>("a", "n", "llshr(a, n)");
  auto lashr = c().compileFn<long(long, long)>("a", "n", "lashr(a, n)");
  auto ishl  = c().compileFn<int(int, int)>("a", "n", "ishl(a, n)");
  auto iashr = c().compileFn<int(int, int)>("a", "n", "iashr(a, n)");
  auto bshl  = c().compileFn<unsigned char(unsigned char, unsigned char)>("a", "n", "bshl(a, n)");
  auto blshr = c().compileFn<unsigned char(unsigned char, unsigned char)>("a", "n", "blshr(a, n)");

  EXPECT_EQ(lshl(1, 0), 1L);
  EXPECT_EQ(lshl(1, 62), 1L << 62);
  EXPECT_EQ(lshl(1, 63), std::numeric_limits<long>::min());
  EXPECT_EQ(llshr(-1, 63), 1L);
  EXPECT_EQ(lashr(-8, 63), -1L);
  EXPECT_EQ(ishl(1, 31), std::numeric_limits<int>::min());
  EXPECT_EQ(iashr(-8, 31), -1);
  EXPECT_EQ(bshl(1, 7), 128);
  EXPECT_EQ(blshr(128, 7), 1);

#if !defined(__APPLE__)
  EXPECT_EXCEPTION_MSG(lshl(1, 64), std::runtime_error, "Shift distance out of range: 64 for a value of 64 bits");
  EXPECT_EXCEPTION_MSG(lshl(1, -1), std::runtime_error, "Shift distance out of range: -1 for a value of 64 bits");
  EXPECT_EXCEPTION_MSG(llshr(1, 64), std::runtime_error, "Shift distance out of range");
  EXPECT_EXCEPTION_MSG(lashr(1, 1000), std::runtime_error, "Shift distance out of range");
  EXPECT_EXCEPTION_MSG(ishl(1, 32), std::runtime_error, "Shift distance out of range: 32 for a value of 32 bits");
  EXPECT_EXCEPTION_MSG(iashr(1, -5), std::runtime_error, "Shift distance out of range: -5 for a value of 32 bits");
  EXPECT_EXCEPTION_MSG(bshl(1, 8), std::runtime_error, "Shift distance out of range: 8 for a value of 8 bits");
  EXPECT_EXCEPTION_MSG(blshr(1, 200), std::runtime_error, "Shift distance out of range: 200 for a value of 8 bits");
#endif
}

// the comparisons can be left out of what a compiler compiles, as the ones
// of array indexes can
TEST(Prelude, ACompilerCanBeToldNotToCheckArithmetic) {
  cc u;
  EXPECT_TRUE(u.checkArithmetic());
  auto checkedDiv = u.compileFn<long(long, long)>("a", "b", "a / b");
  auto checkedShl = u.compileFn<long(long, long)>("a", "n", "lshl(a, n)");

  u.checkArithmetic(false);
  EXPECT_FALSE(u.checkArithmetic());
  auto div = u.compileFn<long(long, long)>("a", "b", "a / b");
  auto shl = u.compileFn<long(long, long)>("a", "n", "lshl(a, n)");
  EXPECT_EQ(div(7, 2), 3L);
  EXPECT_EQ(shl(1, 4), 16L);
  // (a division or a shift that has no result is not tried: with the
  // comparison left out it is undefined)

  // what was compiled before the compiler was told still checks
  EXPECT_EQ(checkedDiv(7, 2), 3L);
#if !defined(__APPLE__)
  EXPECT_EXCEPTION(checkedDiv(7, 0));
  EXPECT_EXCEPTION(checkedShl(1, 64));
#endif

  // and it can be told to check again
  u.checkArithmetic(true);
  auto again = u.compileFn<long(long, long)>("a", "b", "a / b");
  EXPECT_EQ(again(9, 3), 3L);
#if !defined(__APPLE__)
  EXPECT_EXCEPTION(again(9, 0));
#endif
}

TEST(Prelude, ByteDivisionIsUnsigned) {
  // a byte of 128 or more divides as the number it is, not as a negative one
  EXPECT_EQ(c().compileFn<unsigned char()>("0Xc8 / 0X02")(), 100);
  EXPECT_EQ(c().compileFn<unsigned char()>("0Xc8 % 0X03")(), 2);
  EXPECT_EQ(c().compileFn<unsigned char()>("0Xff / 0X10")(), 15);
  EXPECT_EQ(c().compileFn<unsigned char()>("0Xff % 0X10")(), 15);
  EXPECT_EQ(c().compileFn<unsigned char()>("0X07 / 0Xff")(), 0);
  EXPECT_EQ(c().compileFn<unsigned char()>("0X07 % 0Xff")(), 7);

  // below 128 the signed and unsigned readings agree
  EXPECT_EQ(c().compileFn<unsigned char()>("0X64 / 0X07")(), 14);
  EXPECT_EQ(c().compileFn<unsigned char()>("0X64 % 0X07")(), 2);

  // operands that are not constants, so nothing is folded away
  EXPECT_EQ(c().compileFn<unsigned char(unsigned char, unsigned char)>("x", "y", "x / y")(200, 2), 100);
  EXPECT_EQ(c().compileFn<unsigned char(unsigned char, unsigned char)>("x", "y", "x % y")(200, 3), 2);

  // 128 by 255 read as signed is -128 / -1, which has no answer in eight bits
  EXPECT_EQ(c().compileFn<unsigned char(unsigned char, unsigned char)>("x", "y", "x / y")(0x80, 0xff), 0);
  EXPECT_EQ(c().compileFn<unsigned char(unsigned char, unsigned char)>("x", "y", "x % y")(0x80, 0xff), 0x80);

  // division agrees with the conversion to int, which zero-extends
  EXPECT_TRUE(c().compileFn<bool()>("(convert(0Xc8 / 0X02) :: int) == (convert(0Xc8) :: int) / 2")());
}

TEST(Prelude, Short) {
  // SHORT_MAX
  EXPECT_EQ(c().compileFn<short()>("32767S")(), 32767);
  // SHORT_MIN + 1
  EXPECT_EQ(c().compileFn<short()>("-32767S")(), -32767);

  // SHORT_MIN
  EXPECT_EXCEPTION_MSG(c().compileFn<short()>("-32768S")(), std::exception, "literal 32768 is not supported");
  // SHORT_MIN - 1
  EXPECT_EXCEPTION_MSG(c().compileFn<short()>("-32769S")(), std::exception, "literal 32769 is not supported");
  // INT32_MAX
  EXPECT_EXCEPTION_MSG(c().compileFn<short()>("2147483647S")(), std::exception, "literal 2147483647 is not supported");
  // INT32_MIN
  EXPECT_EXCEPTION_MSG(c().compileFn<short()>("-2147483648S")(), std::exception, "literal 2147483648 is not supported");
}

TEST(Prelude, Int) {
  // INT32_MAX
  EXPECT_EQ(c().compileFn<int()>("2147483647")(), 2147483647);
  // INT32_MIN + 1
  EXPECT_EQ(c().compileFn<int()>("-2147483647")(), -2147483647);

  // INT32_MAX + 1
  EXPECT_EXCEPTION_MSG(c().compileFn<int()>("2147483648")(), std::exception, "literal 2147483648 is not supported");
  // INT32_MIN
  EXPECT_EXCEPTION_MSG(c().compileFn<int()>("-2147483648")(), std::exception, "literal 2147483648 is not supported");
  // INT32_MIN - 1
  EXPECT_EXCEPTION_MSG(c().compileFn<int()>("-2147483649")(), std::exception, "literal 2147483649 is not supported");
}

TEST(Prelude, Long) {
  // LONG_MAX
  EXPECT_EQ(c().compileFn<long()>("9223372036854775807L")(), 9223372036854775807L);
  // LONG_MIN + 1
  EXPECT_EQ(c().compileFn<long()>("-9223372036854775807L")(), -9223372036854775807L);

  // LONG_MAX + 1
  EXPECT_EXCEPTION_MSG(c().compileFn<long()>("9223372036854775808L")(), std::exception, "literal 9223372036854775808 is not supported");
  // LONG_MIN
  EXPECT_EXCEPTION_MSG(c().compileFn<long()>("-9223372036854775808L")(), std::exception, "literal 9223372036854775808 is not supported");
  // LONG_MIN - 1
  EXPECT_EXCEPTION_MSG(c().compileFn<long()>("-9223372036854775809L")(), std::exception, "literal 9223372036854775809 is not supported");
}
