#include <cmath>
#include <algorithm>
#include <limits>
#include <cstddef>
#include <cstdint>
#include <cstring>
#include <utility>

#include <hobbes/hobbes.H>
#include "test.H"

namespace hobbes { region& threadRegion(); }
namespace hobbes {
const array<uint8_t>* compressBytes(const array<uint8_t>*);
const array<uint8_t>* uncompressBytes(const array<uint8_t>*);
}

using namespace hobbes;
static cc& c() { static cc x; return x; }

TEST(Arrays, DecompressionValidatesLengthsBeforeAllocation) {
  array<uint8_t>* input = makeArray<uint8_t>(4);
  input->data[0] = 1;
  input->data[1] = 2;
  input->data[2] = 3;
  input->data[3] = 4;
  const array<uint8_t>* roundTrip = uncompressBytes(compressBytes(input));
  EXPECT_EQ(roundTrip->size, input->size);
  EXPECT_TRUE(std::memcmp(roundTrip->data, input->data, input->size) == 0);

  // Each tag names a different header width.  None may read beyond a short
  // source array while trying to discover its claimed output length.
  for (const std::pair<long, uint8_t>& truncated : {
         std::pair<long, uint8_t>(1, 1),
         std::pair<long, uint8_t>(3, 2),
         std::pair<long, uint8_t>(8, 3)}) {
    array<uint8_t>* data = makeArray<uint8_t>(truncated.first);
    std::memset(data->data, 0, data->size);
    data->data[0] = truncated.second;
    EXPECT_EQ(uncompressBytes(data)->size, size_t(0));
  }
  EXPECT_EQ(uncompressBytes(makeArray<uint8_t>(0))->size, size_t(0));

  // The nine-byte form can express all of uint64_t.  Refuse an output above
  // the allocation cap before zlib sees it or memory is reserved for it.
  array<uint8_t>* huge = makeArray<uint8_t>(9);
  huge->data[0] = 3;
  const uint64_t overCap = 256ULL * 1024ULL * 1024ULL + 1;
  std::memcpy(huge->data + 1, &overCap, sizeof(overCap));
  EXPECT_EQ(uncompressBytes(huge)->size, size_t(0));
}

TEST(Arrays, DecompressionOutputLimitIsConfigurable) {
  EXPECT_EQ(maxDecompressBytes(), size_t(256) * 1024 * 1024);

  array<uint8_t>* input = makeArray<uint8_t>(64);
  std::memset(input->data, 7, input->size);
  const array<uint8_t>* compressed = compressBytes(input);
  EXPECT_EQ(uncompressBytes(compressed)->size, size_t(64));

  const size_t saved = maxDecompressBytes();
  setMaxDecompressBytes(63);
  EXPECT_EQ(uncompressBytes(compressed)->size, size_t(0));
  setMaxDecompressBytes(64);
  EXPECT_EQ(uncompressBytes(compressed)->size, size_t(64));

  // 0 refuses every output that is not empty
  setMaxDecompressBytes(0);
  EXPECT_EQ(uncompressBytes(compressed)->size, size_t(0));

  // With the limit out of the way, a claimed length that no array can have
  // (above LONG_MAX) gets the same empty result as any other refused length.
  // It used to reach makeArray as a negative length and throw.
  setMaxDecompressBytes(std::numeric_limits<size_t>::max());
  EXPECT_EQ(uncompressBytes(compressed)->size, size_t(64));
  array<uint8_t>* unrepresentable = makeArray<uint8_t>(9);
  unrepresentable->data[0] = 3;
  for (uint64_t claimed : {static_cast<uint64_t>(std::numeric_limits<long>::max()) + 1,
                           std::numeric_limits<uint64_t>::max()}) {
    std::memcpy(unrepresentable->data + 1, &claimed, sizeof(claimed));
    EXPECT_EQ(uncompressBytes(unrepresentable)->size, size_t(0));
  }

  setMaxDecompressBytes(saved);
  EXPECT_EQ(maxDecompressBytes(), size_t(256) * 1024 * 1024);
}

TEST(Arrays, MakeArrayRejectsNegativeLengths) {
  // with 1-byte elements, a length of -9 or lower wraps to a representable
  // allocation size; makeArray must refuse every negative length itself
  for (long n : {-1L, -9L, -16L, std::numeric_limits<long>::min()}) {
    EXPECT_EXCEPTION_MSG(makeArray<uint8_t>(n), std::runtime_error, "array length is negative");
    EXPECT_EXCEPTION_MSG(makeArray<char>(threadRegion(), n), std::runtime_error, "array length is negative");
    EXPECT_EXCEPTION_MSG(makeArray<long>(n), std::runtime_error, "array length is negative");
  }
  EXPECT_EQ(makeArray<uint8_t>(0)->size, size_t(0));
}

TEST(Arrays, Strings) {
  EXPECT_TRUE ((c().compileFn<bool()>("\"foo\" <= \"foo\"")()));
  EXPECT_TRUE ((c().compileFn<bool()>("\"foo\" < \"fooo\"")()));
  EXPECT_FALSE((c().compileFn<bool()>("\"fooo\" <  \"foo\"")()));
  EXPECT_FALSE((c().compileFn<bool()>("\"fooo\" <= \"foo\"")()));
  EXPECT_TRUE ((c().compileFn<bool()>("\"fob\" > \"foa\"")()));

  std::string x = "frank";
  EXPECT_TRUE((c().compileFn<bool(std::string*)>("x", "x <= x")(&x)));
  EXPECT_TRUE((c().compileFn<bool(std::string*)>("x", "x <= \"frank\"")(&x)));
  EXPECT_TRUE((c().compileFn<bool(std::string*)>("x", "\"fran\" < x")(&x)));
}

TEST(Arrays, Slices) {
  std::string x = "abcdefghijklmnopqrstuvwxyz";

  EXPECT_TRUE((c().compileFn<bool(std::string*)>("x", "x[0:2] == \"ab\"")(&x)));
  EXPECT_TRUE((c().compileFn<bool(std::string*)>("x", "x[2:0] == \"ba\"")(&x)));
  EXPECT_TRUE((c().compileFn<bool(std::string*)>("x", "x[-5:-1] == \"vwxy\"")(&x)));
  EXPECT_TRUE((c().compileFn<bool(std::string*)>("x", "x[-5:] == \"vwxyz\"")(&x)));
  EXPECT_TRUE((c().compileFn<bool(std::string*)>("x", "x[:-10] == \"zyxwvutsrq\"")(&x)));
  EXPECT_TRUE((c().compileFn<bool(std::string*)>("x", "x[0:0] == \"\"")(&x)));
  EXPECT_TRUE((c().compileFn<bool(std::string*)>("x", "length(x[:-10]) == 10L")(&x)));

  // slice through lexed time (resolve lexical ambiguity in a way that makes the most sense)
  EXPECT_TRUE((c().compileFn<bool(std::string*)>("x", "x[10:20] == \"klmnopqrst\"")(&x)));
}

TEST(Arrays, Comprehensions) {
  EXPECT_TRUE((c().compileFn<bool()>("sum([x | x <- [1..1000], x <= 100]) == 5050")()));
  EXPECT_TRUE((c().compileFn<bool()>("countBy(.0,[(x,y)|x<-[1..5]|y<-[1..x]]) == [(i,i)|i<-[1..5]]")()));
}

TEST(Arrays, Streams) {
  EXPECT_TRUE((c().compileFn<bool()>(
    "takeS(10, [n+1 | n <- [100..], n%2 == 0]) == [101, 103, 105, 107, 109, 111, 113, 115, 117, 119]")()
  ));
  EXPECT_TRUE((c().compileFn<bool()>(
    "takeS(10, [s | |even='12(?<s>[4-9]+)'| <- [if (x%2 == 0) then |even=show(x)| else |odd=x|::|even:[char],odd:int| | x <- [0..], x > 20]]) == [\"4\", \"6\", \"8\", \"44\", \"46\", \"48\", \"54\", \"56\", \"58\", \"64\"]"
  )()));
}

TEST(Arrays, WithStdVector) {
  std::vector<int> xs = {1, 2, 3, 4, 5};
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*(std::vector<int>&)>("xs", "show(xs)")(xs)), "[1, 2, 3, 4, 5]");
  EXPECT_EQ(((c().compileFn<int(std::vector<int>&)>("xs", "sum(xs[0:])")(xs))), 15);
}

// A std::vector is seen as the bytes of the vector object, whose size says
// nothing of how many elements the vector has. Indexing one used to take its
// bound from that size (24 bytes, so 24 elements whatever the vector held):
// 'elementM' and 'elements' read past the end of a shorter vector and found
// nothing past the 24th element of a longer one, and 'element' allowed index
// 0 alone. Each now takes its bound from the vector's own length, under
// 'option Safe' as without it.
TEST(Arrays, StdVectorIsReadWithinItsElements) {
  using VI = std::vector<int>;
  auto safe = [](const std::string& e) {
    return hobbes::translateExprWithOpts(std::vector<std::string>{"Safe"}, c().readExpr(e));
  };
  const std::string atM = "match elementM(xs, i) with | |1=x| -> x | _ -> -1";
  const std::string cut = "length(elements(xs, i, e))";

  auto size  = c().compileFn<long(VI&)>("xs", "size(xs)");
  auto at    = c().compileFn<int(VI&, long)>("xs", "i", "element(xs, i)");
  auto atm   = c().compileFn<int(VI&, long)>("xs", "i", atM);
  auto satm  = c().compileFn<int(VI&, long)>("xs", "i", safe(atM));
  auto sidx  = c().compileFn<int(VI&, long)>("xs", "i", safe("match element(xs, i) with | |1=x| -> x | _ -> -1"));
  auto len   = c().compileFn<long(VI&, long, long)>("xs", "i", "e", cut);
  auto slen  = c().compileFn<long(VI&, long, long)>("xs", "i", "e", safe(cut));
  auto total = c().compileFn<int(VI&, long, long)>("xs", "i", "e", "sum(elements(xs, i, e))");
  auto whole = c().compileFn<long(VI&)>("xs", "length(xs[0:])");

  // no elements, fewer than the object has bytes, as many, and more
  for (long n : {0L, 3L, 24L, 40L}) {
    VI xs;
    for (long i = 0; i < n; ++i) { xs.push_back(static_cast<int>(100 + i)); }

    EXPECT_EQ(size(xs), n);
    EXPECT_EQ(whole(xs), n);
    for (long i = 0; i < n; ++i) {
      EXPECT_EQ(at(xs, i), 100 + i);
      EXPECT_EQ(atm(xs, i), 100 + i);
      EXPECT_EQ(satm(xs, i), 100 + i);
      EXPECT_EQ(sidx(xs, i), 100 + i);
    }
    for (long i : {-1L, n, n + 1, 23L, 24L, 39L, 40L, 1000L}) {
      if (i >= 0 && i < n) { continue; }
      EXPECT_EQ(atm(xs, i), -1);
      EXPECT_EQ(satm(xs, i), -1);
      EXPECT_EQ(sidx(xs, i), -1);
#if !defined(__APPLE__)
      // (compiled code can't be unwound by an exception on macOS)
      EXPECT_EXCEPTION_MSG(at(xs, i), std::exception, "Array index out of range");
#endif
    }

    EXPECT_EQ(len(xs, 0, n), n);
    EXPECT_EQ(slen(xs, 0, n), n);
    EXPECT_EQ(total(xs, 0, n), static_cast<int>(100 * n + n * (n - 1) / 2));
    if (n > 1) {
      EXPECT_EQ(len(xs, 1, n), n - 1);
    }
    // a range that is not within the vector selects nothing
    EXPECT_EQ(len(xs, 0, n + 1), 0L);
    EXPECT_EQ(slen(xs, 0, n + 1), 0L);
    EXPECT_EQ(len(xs, 0, 24), n >= 24 ? 24L : 0L);
    EXPECT_EQ(slen(xs, -1, n), 0L);
  }
}

TEST(Arrays, CppRAIIConsistency) {
  array<std::string>* xs = makeArray<std::string>(300);
  for (size_t i = 0; i < xs->size; ++i) {
    EXPECT_EQ(xs->data[i], "");
  }
}

TEST(Arrays, Alignment) {
  auto*        s = reinterpret_cast<short*>(threadRegion().malloc(sizeof(short), alignof(short)));
  int*          i = reinterpret_cast<int*>(threadRegion().malloc(sizeof(int)), alignof(int));
  auto*       d = reinterpret_cast<double*>(threadRegion().malloc(sizeof(double)), alignof(double));
  array<int>*   a = makeArray<int>(100);

  EXPECT_EQ(reinterpret_cast<size_t>(s)%sizeof(short),  size_t(0));
  EXPECT_EQ(reinterpret_cast<size_t>(i)%sizeof(int),    size_t(0));
  EXPECT_EQ(reinterpret_cast<size_t>(d)%sizeof(double), size_t(0));
  EXPECT_EQ(reinterpret_cast<size_t>(a)%sizeof(size_t), size_t(0));
}

TEST(Arrays, Elements) {
  std::string x = "ab";

  EXPECT_TRUE((c().compileFn<bool(std::string*)>("x", "elements(x, 0L, 2L) == \"ab\"")(&x)));
  EXPECT_TRUE((c().compileFn<bool(std::string*)>("x", "elements(x, -1L, 2L) == \"\"")(&x)));
  EXPECT_TRUE((c().compileFn<bool(std::string*)>("x", "elements(x, 0L, 3L) == \"\"")(&x))); 
  EXPECT_TRUE((c().compileFn<bool(std::string*)>("x", "elements(x, 2L, 1L) == \"\"")(&x)));
}


// makeArray<T> and makeString compute sizeof(long) + sizeof(T) * n directly.
// For a negative or huge n that product wraps to a small size before the
// allocator sees it, so a tiny buffer is allocated while the array's size
// field records the full n, and the n-element construction (or memcpy) runs
// far past the end (STRFR-434031). checkedArrayAllocSize refuses a size that
// cannot be represented, before the wrap.
TEST(Arrays, makeArrayRefusesAnUnrepresentableLength) {
  // the helper directly
  EXPECT_EQ(checkedArrayAllocSize(4, sizeof(int)), sizeof(long) + 4 * sizeof(int));
  EXPECT_EQ(checkedArrayAllocSize(0, 0), sizeof(long));
  EXPECT_EXCEPTION(checkedArrayAllocSize(-1, sizeof(int)));           // negative
  EXPECT_EXCEPTION(checkedArrayAllocSize((1L << 62), sizeof(long)));  // product wraps
  EXPECT_EXCEPTION(checkedArrayAllocSize(std::numeric_limits<long>::max(), 2));

  // an ordinary makeArray still works and is usable
  array<int>* ok = makeArray<int>(8);
  EXPECT_TRUE(ok != nullptr && ok->size == 8);

  // a negative length -- what a script passing -1 sign-extends to -- is refused
  EXPECT_EXCEPTION(makeArray<int>(-1));
  EXPECT_EXCEPTION(makeArray<long>(1L << 62));

  // makeString: a length whose header sum wraps is refused; ordinary works
  EXPECT_TRUE(makeString("hello") != nullptr);
  EXPECT_EXCEPTION(makeString(threadRegion(), "x", std::numeric_limits<size_t>::max()));

  // cc::makeArray -- the function the finding names -- takes size_t, so a
  // script passing a negative count arrives here already huge
  array<int>* ccok = c().makeArray<int>(8);
  EXPECT_TRUE(ccok != nullptr && ccok->size == 8);
  EXPECT_EXCEPTION(c().makeArray<long>(std::numeric_limits<size_t>::max()));
  EXPECT_EXCEPTION(c().makeArray<long>(static_cast<size_t>(-1)));
}

// newArray's length is a runtime long. A negative one, or one large enough
// that multiplying by the element size wraps, used to produce a small
// allocation carrying the full claimed length in its header -- so every
// later index ran off the buffer (STRFR-433921). The check lives in
// checkedArrayByteSize (funcdefs.C), which generated code calls before it
// allocates; it is not in a header, so it is declared here to be tested
// on its own.
namespace hobbes { long checkedArrayByteSize(long len, long esz); }

TEST(Arrays, newArrayRefusesALengthItCannotAllocate) {
  // the check itself
  EXPECT_EXCEPTION(checkedArrayByteSize(-1, sizeof(int)));
  EXPECT_EXCEPTION(checkedArrayByteSize((1L << 62) + 1, sizeof(long)));
  EXPECT_EQ(checkedArrayByteSize(4, sizeof(int)), long(sizeof(long) + 4 * sizeof(int)));
  EXPECT_EQ(checkedArrayByteSize(0, 0), long(sizeof(long)));

  // an ordinary length still allocates and reports its length through
  // generated code
  EXPECT_EQ(c().compileFn<long()>("let a = newArray(4L) :: [int] in size(a)")(), 4L);

#if !defined(__APPLE__)
  // and a refused one reaches the caller as an exception. Not on macOS: the
  // exception is thrown from a runtime function called by JIT-compiled code,
  // and the JIT's frames carry no unwind information the system unwinder can
  // use, so the throw terminates the process there rather than unwinding to
  // the catch -- which used to take the rest of the suite with it.
  EXPECT_EXCEPTION(c().compileFn<long()>("let a = newArray(-1L) :: [int] in size(a)")());
  EXPECT_EXCEPTION(c().compileFn<long()>(
    "let a = newArray(" + std::to_string((1L << 62) + 1) + "L) :: [long] in size(a)")());
#endif
}

// xs[i] and xs[i] <- v compare i with the length of xs in the code compiled
// for them, and an index that is not one of the array's raises an error in
// place of the read or write. The error is raised by failArrayIndex
// (funcdefs.C), which is not in a header.
namespace hobbes { [[noreturn]] void failArrayIndex(const array<char>* file, long line, long i, long len); }

TEST(Arrays, AnIndexOutsideAnArrayIsRefused) {
  // four cells, of which the array claims three: what is done to the fourth
  // can be seen without touching memory that is not the test's
  array<int>* xs = makeArray<int>(4);
  for (int i = 0; i < 4; ++i) { xs->data[i] = 10 + i; }
  xs->size = 3;

  auto rd = c().compileFn<int(const array<int>*, long)>("xs", "i", "xs[i]");
  auto wr = c().compileFn<int(array<int>*, long)>("xs", "i", "do { xs[i] <- 99; return 0 }");
  EXPECT_TRUE(c().checkArrayBounds());

  // an index the array has reads and writes as before
  EXPECT_EQ(rd(xs, 0), 10);
  EXPECT_EQ(rd(xs, 2), 12);
  EXPECT_EQ(wr(xs, 1), 0);
  EXPECT_EQ(xs->data[1], 99);
  EXPECT_EQ(c().compileFn<int()>("[1, 2, 3][2]")(), 3);
  EXPECT_EQ(c().compileFn<int()>("let a = newArray(3L) :: [int] in do { a[2] <- 7; return a[2] }")(), 7);

  // what an index the array does not have is told
  EXPECT_EXCEPTION_MSG(failArrayIndex(makeString("f.hob"), 4, 3, 3), std::runtime_error,
                       "Array index out of range: 3 in an array of length 3 at f.hob:4");
  EXPECT_EXCEPTION_MSG(failArrayIndex(makeString(""), 0, -1, 3), std::runtime_error,
                       "Array index out of range: -1 in an array of length 3");

#if !defined(__APPLE__)
  // and it reaches the caller as an exception. Not on macOS, where a throw
  // from a function that JIT-compiled code calls ends the process (see
  // newArrayRefusesALengthItCannotAllocate): there the read or write is
  // still not made.
  EXPECT_EXCEPTION_MSG(rd(xs, 3), std::runtime_error, "Array index out of range: 3 in an array of length 3");
  EXPECT_EXCEPTION_MSG(rd(xs, -1), std::runtime_error, "Array index out of range: -1");
  EXPECT_EXCEPTION(rd(xs, std::numeric_limits<long>::max()));
  EXPECT_EXCEPTION(rd(xs, std::numeric_limits<long>::min()));

  EXPECT_EXCEPTION_MSG(wr(xs, 3), std::runtime_error, "Array index out of range: 3 in an array of length 3");
  EXPECT_EQ(xs->data[3], 13);
  EXPECT_EXCEPTION(wr(xs, -1));

  EXPECT_EXCEPTION(c().compileFn<int()>("([] :: [int])[0]")());
  EXPECT_EXCEPTION(c().compileFn<int()>("[1, 2, 3][3]")());
  EXPECT_EXCEPTION(c().compileFn<int()>("let a = newArray(3L) :: [int] in do { a[3] <- 7; return 0 }")());
  // an index that is computed, and one into an array of arrays
  EXPECT_EXCEPTION(c().compileFn<int()>("let a = [1, 2, 3] in a[length(a)]")());
  EXPECT_EXCEPTION(c().compileFn<int()>("[[1, 2], [3]][1][1]")());
  EXPECT_EQ(c().compileFn<int()>("[[1, 2], [3]][0][1]")(), 2);
#endif
}

TEST(Arrays, ACompilerCanBeToldNotToCheckIndexes) {
  array<int>* xs = makeArray<int>(4);
  for (int i = 0; i < 4; ++i) { xs->data[i] = 10 + i; }
  xs->size = 3;

  cc u;
  EXPECT_TRUE(u.checkArrayBounds());
  auto checked = u.compileFn<int(const array<int>*, long)>("xs", "i", "xs[i]");

  u.checkArrayBounds(false);
  EXPECT_FALSE(u.checkArrayBounds());
  auto rd = u.compileFn<int(const array<int>*, long)>("xs", "i", "xs[i]");
  auto wr = u.compileFn<int(array<int>*, long)>("xs", "i", "do { xs[i] <- 99; return 0 }");

  // the index is not compared with the length: the cell past the three the
  // array claims is read and written (it is the test's own memory)
  EXPECT_EQ(rd(xs, 2), 12);
  EXPECT_EQ(rd(xs, 3), 13);
  EXPECT_EQ(wr(xs, 3), 0);
  EXPECT_EQ(xs->data[3], 99);

  // what was compiled before the compiler was told still checks
  EXPECT_EQ(checked(xs, 2), 12);
#if !defined(__APPLE__)
  EXPECT_EXCEPTION(checked(xs, 3));
#endif

  // and it can be told to check again
  u.checkArrayBounds(true);
  auto again = u.compileFn<int(const array<int>*, long)>("xs", "i", "xs[i]");
  EXPECT_EQ(again(xs, 2), 12);
#if !defined(__APPLE__)
  EXPECT_EXCEPTION(again(xs, 3));
#endif
}

TEST(Arrays, newBitvecRefusesANegativeLength) {
  // a filter sizes its bit vector from the size its source reports, which for
  // a stored sequence is a count out of a file. Rounded to whole bytes, -1
  // came to one byte and -8 to none, so newArray saw nothing to refuse and the
  // filter then set bits past the vector
  EXPECT_EQ(c().compileFn<long()>("bvLength(newBitvec(0L))")(), 0L);
  EXPECT_EQ(c().compileFn<long()>("bvLength(newBitvec(13L))")(), 13L);
  EXPECT_EQ(c().compileFn<long()>("size([x | x <- [1..20], x % 3 == 0])")(), 6L);

#if !defined(__APPLE__)
  // (not on macOS, see newArrayRefusesALengthItCannotAllocate)
  for (const char* n : {"-1L", "-7L", "-8L", "-15L", "-64L"}) {
    EXPECT_EXCEPTION(c().compileFn<long()>(std::string("bvLength(newBitvec(") + n + "))")());
  }
#endif
}

// An array loaded from a file is used inside the file's mapping, length word
// included, so the process writing the file can change that length between any
// two reads of it. Functions that sized a result by one read and stopped
// filling it by another ran past the result's end when the length had gone up
// (which a bounds check stops, where there is one), and left its tail
// unwritten when it had gone down. Here the function being applied changes the
// length in the middle of the walk, so nothing depends on timing: a walk has
// to visit exactly the elements that were there when it started.
static array<long>* changingArray       = nullptr;
static size_t       changingArrayLength = 0;
static long         lastElementVisited  = 0;

static long changeLength(long x) {
  changingArray->size = changingArrayLength;
  lastElementVisited  = std::max(lastElementVisited, x);
  return x;
}

TEST(Arrays, walksReadTheLengthOnce) {
  c().bind("changeLength", &changeLength);

  // a compiler that leaves the bounds checks out, as an embedder can ask for,
  // shows what a walk does without a check to stop it
  cc u;
  u.checkArrayBounds(false);
  u.bind("changeLength", &changeLength);

  const std::pair<const char*, const char*> walks[] = {
    {"map(changeLength, xs)",                                    "[0, 1, 2]"},
    {"let k = 1L in mapC(\\x.changeLength(x)+k, xs)",            "[1, 2, 3]"},
    {"mapIdx(\\ys i.changeLength(ys[i]), xs)",                   "[0, 1, 2]"},
    {"scanl(\\s x.s+changeLength(x), 0L, xs)",                   "[0, 0, 1, 3]"},
    {"filter(\\x.changeLength(x) >= 0L, xs)",                    "[0, 1, 2]"},
    {"filterMap(\\x.just(changeLength(x)), xs)",                 "[0, 1, 2]"},
    {"map(.0, countBy(changeLength, xs))",                       "[0, 1, 2]"},
    {"let k = 1L in map(.0, countByC(\\x.changeLength(x)+k, xs))", "[1, 2, 3]"},
    {"mergeWith(changeLength, xs, [1L])",                        "[0, 1, 2]"},
    {"mergeWith(changeLength, [1L], xs)",                        "[0, 1, 2]"},
    {"[fromMaybe(-1L, x) | (x, _) <- cmergeWith(changeLength, xs, id, [1L])]", "[0, 1, 2]"},
    {"[fromMaybe(-1L, y) | (_, y) <- cmergeWith(id, [1L], changeLength, xs)]", "[0, 1, 2]"}
  };
  // (the checks are left out of what the host's own expression indexes, which
  //  here is mapIdx's function alone: the walks are functions of the prelude,
  //  and those compare their indexes whatever the compiler was told)
  std::string wrong;
  for (const auto& walk : walks) {
    const std::string e = std::string("show(") + walk.first + ")";
    const bool indexesItself = std::string(walk.first).compare(0, 7, "mapIdx(") == 0;
    auto f = c().compileFn<const array<char>*(const array<long>*)>("xs", e);
    auto g = u.compileFn<const array<char>*(const array<long>*)>("xs", e);
    for (size_t n : {size_t(1), size_t(6)}) {
      for (bool checked : {true, false}) {
        changingArray = makeArray<long>(6);
        for (size_t i = 0; i < changingArray->size; ++i) {
          changingArray->data[i] = i;
        }
        changingArray->size = 3;
        changingArrayLength = n;
        lastElementVisited  = 0;

        // elements that are gone are refused, not left out of the result
        const bool refused = n < 3 && (checked || !indexesItself);
#if defined(__APPLE__)
        if (refused) { continue; }
#endif
        std::string r;
        try {
          r = makeStdString((checked ? f : g)(changingArray));
        } catch (const std::exception&) {
          r = "refused";
        }
        if (r != (refused ? "refused" : walk.second) || lastElementVisited > 2) {
          wrong += "\n" + e + " = " + r + (checked ? "" : " (unchecked)") + " for a length made " + str::from(n);
        }
      }
    }
  }
  EXPECT_EQ(wrong, "");

  // a walk that allocates nothing and only reads has to stop once the length
  // has dropped under its index
  changingArrayLength = 0;
  for (const char* e : {
    "foldl(\\s x.s+changeLength(x)+1L, 0L, xs) == 1L", "count(\\x.changeLength(x)+1L, xs) == 1L", "countTrue(\\x.changeLength(x) == 0L, xs) == 1L",
    "all(\\x.changeLength(x) == 0L, xs)", "not(any(\\x.changeLength(x) > 0L, xs))", "isNothing(find(\\x.changeLength(x) > 0L, xs))"
  }) {
    changingArray->size = 3;
    EXPECT_TRUE(c().compileFn<bool(const array<long>*)>("xs", e)(changingArray));
  }
  changingArray = nullptr;

#if !defined(__APPLE__)
  // (not on macOS, see newArrayRefusesALengthItCannotAllocate)
  // a result sized by adding lengths comes out too short for the rest when one
  // of them is negative or the total wraps, so such a total is refused
  for (const char* e : {
    "concat([ys, xs])", "concat([xs, xs, xs, xs, ys])", "alflatten(cons(ys, cons(xs, nil())))", "scanl((+), 0L, xs)",
    "mergeWith(id, ys, xs)", "cmergeWith(id, ys, id, xs)"
  }) {
    auto f = c().compileFn<long(const array<long>*)>("xs", std::string("let ys = [1L, 2L, 3L] in length(") + e + ")");
    for (long n : {-1L, 1L << 62, std::numeric_limits<long>::max()}) {
      auto* xs = makeArray<long>(1);
      xs->size = static_cast<size_t>(n);
      EXPECT_EXCEPTION(f(xs));
    }
  }
#endif
}

// Any bytes at all can be converted to a bit vector, stored ones too, so the
// bits counted to size a selection need not be the bits that are there when
// the selection is filled. It keeps as much of what it finds as it has room
// for, and nothing beyond that.
static array<uint8_t>* changingMask     = nullptr;
static uint8_t         changingMaskBits = 0;
static size_t          maskedReads      = 0;

static long changeMask(long i) {
  changingMask->data[2] = changingMaskBits;
  ++maskedReads;
  return i;
}

TEST(Arrays, selectionsStayWithinTheBitsCounted) {
  c().bind("changeMask", &changeMask);
  compile(&c(), c().readModule(
    "data maskChanger = long\n"
    "instance Array maskChanger long where\n"
    "  size     _     = 16L\n"
    "  element  _ i   = changeMask(i)\n"
    "  elementM _ i   = just(changeMask(i))\n"
    "  elements _ _ _ = []\n"
  ));
  auto sel = c().compileFn<const array<char>*(const array<uint8_t>*)>("bs", "show(selectB(convert(0L)::maskChanger, convert(bs)::bitvec))");

  changingMask = makeArray<uint8_t>(3);
  for (const auto& bits : {std::make_pair(uint8_t(0x0f), "[0, 8, 9]"), std::make_pair(uint8_t(0x01), "[0, 8]")}) {
    changingMask->data[0] = 0;
    changingMask->data[1] = 0x01;
    changingMask->data[2] = 0x03;
    changingMaskBits = bits.first;
    maskedReads      = 0;
    EXPECT_EQ(makeStdString(sel(changingMask)), bits.second);
    EXPECT_TRUE(maskedReads <= 3);
  }
  changingMask = nullptr;

  // bits set beyond the vector's length are not selected
  EXPECT_TRUE(c().compileFn<bool()>("selectB([1..16], convert(0x03ffff)::bitvec) == [1..11]")());
  EXPECT_TRUE(c().compileFn<bool()>("whereB(convert(0x03ffff)::bitvec) == [0L..10L]")());
}

// concat reads the length of each of its arrays before it makes the result, and
// copies as many elements as it read then
TEST(Arrays, concatCopiesTheLengthsItCounted) {
  EXPECT_TRUE(c().compileFn<bool()>("concatInto([[1L, 2L, 3L], [4L, 5L]], [2L, 1L], 0L, newArray(3L), 0L) == [1L, 2L, 4L]")());
  EXPECT_TRUE(c().compileFn<bool()>("concat([[1L, 2L, 3L], [], [4L, 5L]]) == [1L..5L]")());
  EXPECT_EQ(c().compileFn<long()>("length(concat([]::[[long]]))")(), 0L);
}

// the bytes of a bitvec read back from a log (hog -z) or out of an RPC reply
// are its sender's, and nothing held its first byte to them: [0x01] came to a
// length of -7, which no walk ever reaches, and one above 7 gave more bits
// than the bytes have. The comparison of each index with the array's length
// was then all that stopped print, whereB and selectB, so they are run with
// that comparison left out as well
TEST(Arrays, bitvecWalksStayWithinTheirBytes) {
  cc unchecked;
  unchecked.checkArrayBounds(false);

  for (cc* cx : {&c(), &unchecked}) {
    EXPECT_EQ(cx->compileFn<long()>("bvLength(convert(0x00) :: bitvec)")(), 0L);
    EXPECT_EQ(cx->compileFn<long()>("bvLength(convert(0x0305) :: bitvec)")(), 3L);
    EXPECT_EQ(cx->compileFn<long()>("bvLength(convert(0x0705) :: bitvec)")(), 7L);
    EXPECT_EQ(cx->compileFn<long()>("bvLength(convert(0x0005) :: bitvec)")(), 8L);
    EXPECT_TRUE(cx->compileFn<bool()>("whereB(convert(0x0305) :: bitvec) == [0L, 2L]")());
    EXPECT_TRUE(cx->compileFn<bool()>("selectB([1, 2, 3], convert(0x0305) :: bitvec) == [1, 3]")());

    // bits set in the unused part of the last byte add no elements to the result
    EXPECT_TRUE(cx->compileFn<bool()>("whereB(convert(0x01ff) :: bitvec) == [0L]")());
    EXPECT_TRUE(cx->compileFn<bool()>("selectB([1..8], convert(0x01ff) :: bitvec) == [1]")());

#if !defined(__APPLE__)
    // (not on macOS, see newArrayRefusesALengthItCannotAllocate)
    // (each is compiled first, so that only running it can be what throws)
    for (const char* bytes : {"0x01", "0x07", "0x08", "0xff", "0x0805", "0xff05", "newArray(0L) :: [byte]"}) {
      const std::string bv = std::string("(convert(") + bytes + ") :: bitvec)";
      auto len    = cx->compileFn<long()>("bvLength(" + bv + ")");
      auto shown  = cx->compileFn<void()>("print(" + bv + ")");
      auto where  = cx->compileFn<long()>("length(whereB(" + bv + "))");
      auto select = cx->compileFn<long()>("length(selectB([1..8], " + bv + "))");

      EXPECT_EXCEPTION_MSG(len(), std::exception, "Not a valid bitvec");
      EXPECT_EXCEPTION_MSG(shown(), std::exception, "Not a valid bitvec");
      EXPECT_EXCEPTION_MSG(where(), std::exception, "Not a valid bitvec");
      EXPECT_EXCEPTION_MSG(select(), std::exception, "Not a valid bitvec");
    }
#endif
  }
}

// append concatenates two arrays, taking each length from its operand's own
// header. Those headers come from arrays that may have been loaded from a
// crafted db file (or forged with unsafeSetLength), so the sum c0 + c1 can
// wrap before it is ever multiplied by the element size -- an undersized
// allocation whose header still claims the huge length, then an out-of-bounds
// memcopy (STRFR-433969). checkedArrayConcatByteSize refuses to wrap.
//
// This is tested at the helper rather than through generated code: making the
// arithmetic wrap needs a length header far larger than any array that is
// actually backed in memory, which only a crafted file or unsafeSetLength can
// produce, and either leaves the operand's data buffer too small to read --
// so a live append would fault on the source read regardless of this check.
// The generated-code path is covered by the ordinary-append case below.
namespace hobbes { long checkedArrayConcatByteSize(long c0, long c1, long esz); }

TEST(Arrays, appendRefusesALengthItCannotAllocate) {
  // negative either side
  EXPECT_EXCEPTION(checkedArrayConcatByteSize(-1, 1, sizeof(int)));
  EXPECT_EXCEPTION(checkedArrayConcatByteSize(1, -1, sizeof(int)));

  // the sum wraps
  EXPECT_EXCEPTION(checkedArrayConcatByteSize(std::numeric_limits<long>::max(), 1, sizeof(int)));

  // the sum fits but the byte product does not
  EXPECT_EXCEPTION(checkedArrayConcatByteSize((1L << 62), (1L << 62), sizeof(long)));

  // ordinary counts give the same byte size the raw arithmetic would
  EXPECT_EQ(checkedArrayConcatByteSize(3, 4, sizeof(int)),
            long(sizeof(long) + 7 * sizeof(int)));
  EXPECT_EQ(checkedArrayConcatByteSize(0, 0, 0), long(sizeof(long)));

  // and append itself still works through generated code
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>(
    "show(append([1,2,3], [4,5,6]))")()),
    "[1, 2, 3, 4, 5, 6]");
}

// Everything that allocates an array leaves sizeof(long) for its length and
// puts its contents directly behind it, whatever the element type, and
// compiled code has to look for them there. int128 is the element type that
// shows a disagreement: LLVM >= 18 aligns it to 16 bytes on x86-64, and an
// array laid out by that rule has its contents 16 bytes in, so that the last
// 8 bytes of every [int128] that compiled code filled were past the end of
// its allocation, and an array made anywhere else was read 8 bytes off.
static int128_t int128At(const array<int128_t>* xs, size_t i) {
  // read at the stated offset and through the C++ view of the array, which must agree
  int128_t x = 0;
  memcpy(&x, reinterpret_cast<const char*>(xs) + sizeof(long) + i * sizeof(x), sizeof(x));
  int128_t y = (*xs)[i];
  EXPECT_TRUE(x == y);
  int128_t z = begin(xs)[i];
  EXPECT_TRUE(x == z);
  EXPECT_TRUE(end(xs) - begin(xs) == static_cast<ptrdiff_t>(xs->size));
  EXPECT_TRUE(begin(*xs) == begin(xs) && end(*xs) == end(xs));
  return x;
}

static_assert(offsetof(array<int128_t>, data) == sizeof(size_t), "array contents must directly follow the length");
static_assert(offsetof(array<char>, data) == sizeof(size_t), "array contents must directly follow the length");

TEST(Arrays, Int128ElementsFollowTheLength) {
  // a constant array, one filled in at run time, one made by concatenation,
  // and ones written through element assignment
  const char* exprs[] = {
    "[1H, 2H, 3H]",
    "[convert(i)::int128 | i <- [1L..3L]]",
    "[1H] ++ [convert(i)::int128 | i <- [2L..3L]]",
    "do { xs = newArray(3L)::[int128]; xs[0] <- 1H; xs[1] <- 2H; xs[2] <- 3H; return xs }",
    "do { ys = [convert(i)::int128 | i <- [1L..3L]]; xs = newArray(3L)::[int128]; xs[0] <- ys[0]; xs[1] <- ys[1]; xs[2] <- ys[2]; return xs }"
  };
  for (const char* expr : exprs) {
    const auto* xs = c().compileFn<const array<int128_t>*()>(expr)();
    EXPECT_EQ(xs->size, size_t(3));
    for (size_t i = 0; i < 3; ++i) {
      EXPECT_EQ(int128At(xs, i), int128_t(i + 1));
    }
  }
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>("show([1H, 2H, 3H])")()), "[1, 2, 3]");

  // the same goes for an array of fixed-length arrays of them
  using int128x2 = int128_t[2];
  const auto* ps = c().compileFn<const array<int128x2>*()>(
    "do { ps = newArray(2L)::[[:int128|2:]]; saelem(ps[0], 0L) <- 1H; saelem(ps[0], 1L) <- 2H; saelem(ps[1], 0L) <- 3H; saelem(ps[1], 1L) <- 4H; return ps }")();
  EXPECT_EQ(ps->size, size_t(2));
  for (size_t i = 0; i < 4; ++i) {
    EXPECT_EQ(int128At(reinterpret_cast<const array<int128_t>*>(ps), i), int128_t(i + 1));
  }

  // and an array that compiled code did not make is read from the same place
  auto* ys = reinterpret_cast<array<int128_t>*>(memalloc(sizeof(long) + 3 * sizeof(int128_t), alignof(int128_t)));
  ys->size = 3;
  for (size_t i = 0; i < 3; ++i) {
    int128_t y = int128_t(i + 1);
    memcpy(reinterpret_cast<char*>(ys) + sizeof(long) + i * sizeof(y), &y, sizeof(y));
  }
  EXPECT_TRUE(c().compileFn<bool(const array<int128_t>*)>("ys", "ys == [1H, 2H, 3H]")(ys));
}

// showFA(xs, i, e) shows the elements of a fixed-length array from i up to e,
// in an array as long as what it shows: from 0 it is what it was, and from
// further on it has no cell that nothing was written to. Its arrays are made
// by fixedCAStr (at char) and showSAElems (show.hob) without zeroing them:
// lean/HobbesCore/RegistryShow.lean proves both write every cell, and
// lean/DiffTest.lean pins the terms of the three showFA(_, 0L, n) below
TEST(Arrays, ShowOfPartOfAFixedArrayWritesWhatItShows) {
  const std::string xs = "do { xs = newPrimZ()::[:int|3:]; saelem(xs, 0L) <- 1; saelem(xs, 1L) <- 2; saelem(xs, 2L) <- 3; ";
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>(xs + "return showFA(xs, 0L, 3L) }")()), "[:1, 2, 3:]");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>(xs + "return showFA(xs, 0L, 2L) }")()), "[:1, 2:]");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>(xs + "return showFA(xs, 1L, 3L) }")()), "[:2, 3:]");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>(xs + "return showFA(xs, 2L, 3L) }")()), "[:3:]");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>(xs + "return showFA(xs, 3L, 3L) }")()), "[::]");

  const std::string bs = "do { bs = newPrimZ()::[:byte|3:]; saelem(bs, 0L) <- 0X01; saelem(bs, 1L) <- 0Xab; saelem(bs, 2L) <- 0X03; ";
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>(bs + "return showFA(bs, 0L, 3L) }")()), "0x01ab03");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>(bs + "return show(bs) }")()), "0x01ab03");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>(bs + "return showFA(bs, 1L, 3L) }")()), "0xab03");

  const std::string cs = "do { cs = newPrimZ()::[:char|4:]; saelem(cs, 0L) <- 'a'; saelem(cs, 1L) <- 'b'; saelem(cs, 2L) <- 'c'; ";
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>(cs + "return showFA(cs, 0L, 4L) }")()), "\"abc\"");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>(cs + "return show(cs) }")()), "\"abc\"");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>(cs + "return showFA(cs, 0L, 2L) }")()), "\"ab\"");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>(cs + "return showFA(cs, 1L, 4L) }")()), "\"bc\"");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>(cs + "return showFA(cs, 1L, 2L) }")()), "\"b\"");
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>(cs + "return showFA(cs, 3L, 4L) }")()), "\"\"");
  // a '\0' ends what is shown, and the array is as long as what was written to it
  EXPECT_EQ(c().compileFn<long()>(cs + "return size(showFA(cs, 0L, 4L)) }")(), 5L);
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>(cs + "saelem(cs, 1L) <- '\\0'; return showFA(cs, 0L, 4L) }")()), "\"a\"");
  EXPECT_EQ(c().compileFn<long()>(cs + "saelem(cs, 1L) <- '\\0'; return size(showFA(cs, 0L, 4L)) }")(), 3L);
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>(cs + "saelem(cs, 3L) <- 'd'; return showFA(cs, 0L, 4L) }")()), "\"abcd\"");
  EXPECT_EQ(c().compileFn<long()>(bs + "return size(showFA(bs, 1L, 3L)) }")(), 6L);
#if !defined(__APPLE__)
  // (on macOS an exception thrown under compiled code ends the process)
  // an end before the start, or past the array, is refused as it was
  EXPECT_EXCEPTION(c().compileFn<const array<char>*()>(xs + "return showFA(xs, 2L, 1L) }")());
  EXPECT_EXCEPTION(c().compileFn<const array<char>*()>(xs + "return showFA(xs, 0L, 4L) }")());
  EXPECT_EXCEPTION(c().compileFn<const array<char>*()>(bs + "return showFA(bs, 2L, 1L) }")());
  EXPECT_EXCEPTION(c().compileFn<const array<char>*()>(bs + "return showFA(bs, 1L, 4L) }")());
  EXPECT_EXCEPTION(c().compileFn<const array<char>*()>(cs + "return showFA(cs, 2L, 1L) }")());
  EXPECT_EXCEPTION(c().compileFn<const array<char>*()>(cs + "saelem(cs, 3L) <- 'd'; return showFA(cs, 0L, 5L) }")());
#endif
}

// saelem(xs, i) and saelem(xs, i) <- v compare i with the length the type of
// xs gives, as xs[i] does with the length an array of type [a] carries
TEST(Arrays, AnIndexOutsideAFixedLengthArrayIsRefused) {
  // an array of two with an int after it in the one record: what is done past
  // the array's end can be seen without touching memory that is not the record's
  const std::string r = "let r = {a = newPrim()::[:int|2:], b = 13} in do { saelem(r.a, 0L) <- 10; saelem(r.a, 1L) <- 11; ";
  EXPECT_TRUE(c().checkArrayBounds());

  // an index the array has reads and writes as before
  EXPECT_EQ(c().compileFn<int()>(r + "return saelem(r.a, 0L) + saelem(r.a, 1L) + r.b }")(), 34);
  EXPECT_EQ(c().compileFn<int(long)>("i", r + "saelem(r.a, i) <- 7; return saelem(r.a, i) + r.b }")(1), 20);
  EXPECT_EQ(c().compileFn<long()>("salength(newPrim()::[:int|2:])")(), 2L);
  // (and the prelude's own loops over one stay inside it)
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>(r + "return show(r.a) }")()), "[10, 11]");

#if !defined(__APPLE__)
  // (not on macOS: see AnIndexOutsideAnArrayIsRefused)
  auto rd = c().compileFn<int(long)>("i", r + "return saelem(r.a, i) }");
  auto wr = c().compileFn<int(long)>("i", r + "saelem(r.a, i) <- 99; return r.b }");
  EXPECT_EQ(rd(1), 11);
  EXPECT_EXCEPTION_MSG(rd(2), std::runtime_error, "Array index out of range: 2 in an array of length 2");
  EXPECT_EXCEPTION_MSG(rd(-1), std::runtime_error, "Array index out of range: -1");
  EXPECT_EXCEPTION(rd(std::numeric_limits<long>::max()));
  EXPECT_EXCEPTION(rd(std::numeric_limits<long>::min()));
  EXPECT_EQ(wr(1), 13);
  EXPECT_EXCEPTION_MSG(wr(2), std::runtime_error, "Array index out of range: 2 in an array of length 2");
  EXPECT_EXCEPTION(wr(-1));

  // an index that is written out, an element that is a record, and an array of arrays
  EXPECT_EXCEPTION(c().compileFn<int()>(r + "return saelem(r.a, 2L) }")());
  EXPECT_EXCEPTION(c().compileFn<int()>("saelem(newPrimZ()::[:{x:int,y:long}|3:], 3L).x")());
  EXPECT_EXCEPTION(c().compileFn<int()>("do { xs = newPrimZ()::[:{x:int,y:long}|3:]; saelem(xs, 3L) <- {x=1,y=2L}; return 0 }")());
  EXPECT_EXCEPTION(c().compileFn<int()>("saelem(saelem(newPrimZ()::[:[:int|2:]|2:], 1L), 2L)")());
  EXPECT_EQ(c().compileFn<int()>("saelem(saelem(newPrimZ()::[:[:int|2:]|2:], 1L), 1L)")(), 0);
  // an array of no elements has no index, and one of units has as many as it says
  EXPECT_EXCEPTION(c().compileFn<int()>("saelem(newPrim()::[:int|0:], 0L)")());
  EXPECT_EXCEPTION(c().compileFn<int()>("do { saelem(newPrim()::[:int|0:], 0L) <- 1; return 0 }")());
  EXPECT_EXCEPTION(c().compileFn<int()>("do { saelem(newPrim()::[:()|3:], 3L); return 0 }")());
  EXPECT_EQ(c().compileFn<int()>("do { saelem(newPrim()::[:()|3:], 2L); return 0 }")(), 0);
#endif

  // a compiler that was told not to check does not: the int after the array is read and written
  cc u;
  u.checkArrayBounds(false);
  EXPECT_EQ(u.compileFn<int(long)>("i", r + "return saelem(r.a, i) }")(2), 13);
  EXPECT_EQ(u.compileFn<int(long)>("i", r + "saelem(r.a, i) <- 99; return r.b }")(2), 99);
}

// saacopy(dst, src, n) compares n with the length of each array, so that it
// reads no further than src has and writes no further than dst has. The error
// is raised by failArrayCount (funcdefs.C), which is not in a header.
namespace hobbes { [[noreturn]] void failArrayCount(const array<char>* file, long line, long n, long len); }

TEST(Arrays, ACopyLongerThanEitherArrayIsRefused) {
  // an array of two with an int after it in the one record, as above
  const std::string r = "let r = {a = newPrimZ()::[:int|2:], b = 13} in do { ";

  // a copy that both arrays have room for is made as before, the whole of each included
  EXPECT_EQ(c().compileFn<int()>(r + "saacopy(r.a, [5, 6, 7], 2L); return saelem(r.a, 0L) + saelem(r.a, 1L) + r.b }")(), 24);
  EXPECT_EQ(c().compileFn<int()>(r + "saacopy(r.a, [5], 1L); return saelem(r.a, 0L) + saelem(r.a, 1L) + r.b }")(), 18);
  EXPECT_EQ(c().compileFn<int()>(r + "saacopy(r.a, [5, 6], 0L); return saelem(r.a, 0L) + r.b }")(), 13);

  EXPECT_EXCEPTION_MSG(failArrayCount(makeString("f.hob"), 4, 3, 2), std::runtime_error,
                       "Array length out of range: 3 elements of an array of length 2 at f.hob:4");

#if !defined(__APPLE__)
  // (not on macOS: see AnIndexOutsideAnArrayIsRefused)
  auto cp = c().compileFn<int(const array<int>*, long)>("xs", "n", r + "saacopy(r.a, xs, n); return r.b }");
  array<int>* xs = makeArray<int>(4);
  for (int i = 0; i < 4; ++i) { xs->data[i] = 90 + i; }
  EXPECT_EQ(cp(xs, 2), 13);
  // more than the array that is written to has
  EXPECT_EXCEPTION_MSG(cp(xs, 3), std::runtime_error, "Array length out of range: 3 elements of an array of length 2");
  EXPECT_EXCEPTION(cp(xs, -1));
  EXPECT_EXCEPTION(cp(xs, std::numeric_limits<long>::max()));
  // more than the array that is read has
  xs->size = 1;
  EXPECT_EQ(cp(xs, 1), 13);
  EXPECT_EXCEPTION_MSG(cp(xs, 2), std::runtime_error, "Array length out of range: 2 elements of an array of length 1");
  // an array of no elements takes none
  EXPECT_EXCEPTION(c().compileFn<int()>("do { saacopy(newPrim()::[:int|0:], [1], 1L); return 0 }")());
  EXPECT_EQ(c().compileFn<int()>("do { saacopy(newPrim()::[:int|0:], [1], 0L); return 0 }")(), 0);
#endif

  // a compiler that was told not to check does not: the int after the array is written
  cc u;
  u.checkArrayBounds(false);
  EXPECT_EQ(u.compileFn<int()>(r + "saacopy(r.a, [5, 6, 99], 3L); return r.b }")(), 99);
}

// element(x, i) compares i with the length of x where x is a <std.string>, a
// C string, or a pointer that came with a length, as it does for an array
TEST(Arrays, AStringViewIsAnArrayOfItsLength) {
  // (the view is of part of the buffer: what follows it is not in it)
  char buf[24] = "abcdef-PAST-THE-VIEW";
  std::string_view sv(buf, 6);
  std::string_view none(buf, 0);

  EXPECT_EQ(c().compileFn<long(const std::string_view*)>("v", "size(v)")(&sv), 6L);
  EXPECT_EQ(c().compileFn<long(const std::string_view&)>("v", "size(v)")(none), 0L);
  EXPECT_TRUE(c().compileFn<bool(const std::string_view*)>("v", "v[0:] == \"abcdef\"")(&sv));
  EXPECT_TRUE(c().compileFn<bool(const std::string_view*)>("v", "v[2:4] == \"cd\"")(&sv));

  auto ve = c().compileFn<char(const std::string_view*, long)>("v", "i", "element(v, i)");
  EXPECT_EQ(ve(&sv, 0), 'a'); EXPECT_EQ(ve(&sv, 5), 'f');

#if !defined(__APPLE__)
  // (not on macOS: see AnIndexOutsideAnArrayIsRefused)
  EXPECT_EXCEPTION_MSG(ve(&sv, 6), std::runtime_error, "Array index out of range: 6 in a string view of length 6");
  EXPECT_EXCEPTION_MSG(ve(&sv, -1), std::runtime_error, "Array index out of range: -1");
  EXPECT_EXCEPTION(ve(&none, 0));
#endif
}

TEST(Arrays, AnIndexOutsideAStringIsRefused) {
  std::string str = "abc";
  // (a longer buffer than the C string in it, so that reading past the
  // terminator would stay in the test's own memory)
  char buf[24] = "abc\0PAST-THE-END";

  auto se = c().compileFn<char(std::string*, long)>("x", "i", "element(x, i)");
  auto ce = c().compileFn<char(const char*, long)>("x", "i", "element(x, i)");
  auto pe = c().compileFn<char(const char*, long)>("x", "i", "element((x, 3L), i)");
  auto ep = c().compileFn<char(const char*, long)>("x", "i", "element((3L, x), i)");

  // an index the string has is read as before
  EXPECT_EQ(se(&str, 0), 'a'); EXPECT_EQ(se(&str, 2), 'c');
  EXPECT_EQ(ce(buf, 0),  'a'); EXPECT_EQ(ce(buf, 2),  'c');
  EXPECT_EQ(pe(buf, 0),  'a'); EXPECT_EQ(pe(buf, 2),  'c');
  EXPECT_EQ(ep(buf, 2),  'c');
  // and so is the whole of one, and a part
  EXPECT_TRUE(c().compileFn<bool(std::string*)>("x", "x[0:] == \"abc\"")(&str));
  EXPECT_TRUE(c().compileFn<bool(const char*)>("x", "x[0:] == \"abc\"")(buf));
  EXPECT_TRUE(c().compileFn<bool(const char*)>("x", "(x, 3L)[1:] == \"bc\"")(buf));

#if !defined(__APPLE__)
  // (not on macOS: see AnIndexOutsideAnArrayIsRefused)
  EXPECT_EXCEPTION_MSG(se(&str, 3), std::runtime_error, "Array index out of range: 3 in a string of length 3");
  EXPECT_EXCEPTION_MSG(se(&str, -1), std::runtime_error, "Array index out of range: -1");
  EXPECT_EXCEPTION(se(&str, std::numeric_limits<long>::max()));

  // the terminator of a C string is not an element of it, and nor is what follows
  EXPECT_EXCEPTION_MSG(ce(buf, 3), std::runtime_error, "Array index out of range: 3 in a C string of length 3");
  EXPECT_EXCEPTION(ce(buf, 5));
  EXPECT_EXCEPTION_MSG(ce(buf, -1), std::runtime_error, "Array index out of range: -1");
  EXPECT_EXCEPTION(ce(buf, std::numeric_limits<long>::min()));

  // the length that came with a pointer bounds the index, whatever is past it
  EXPECT_EXCEPTION_MSG(pe(buf, 3), std::runtime_error, "Array index out of range: 3 in an array of length 3");
  EXPECT_EXCEPTION(pe(buf, -1));
  EXPECT_EXCEPTION(ep(buf, 3));
  EXPECT_EXCEPTION(c().compileFn<char(const char*)>("x", "element((x, -1L), 0L)")(buf));
#endif
}

// unsafeSetLength(a, n) writes n where the array keeps its length and compares nothing. Made
// shorter, the array is its first n elements to everything that reads it afterwards.
TEST(Arrays, UnsafeSetLengthShortensAnArray) {
  EXPECT_EQ(c().compileFn<long()>("do { xs = [1, 2, 3]; unsafeSetLength(xs, 2L); return length(xs) }")(), 2L);
  EXPECT_EQ(c().compileFn<int()>("do { xs = [1, 2, 3]; unsafeSetLength(xs, 2L); return xs[0] + xs[1] }")(), 3);
  EXPECT_EQ(c().compileFn<long()>("do { xs = [1, 2, 3]; ys = xs; unsafeSetLength(xs, 1L); return length(ys) }")(), 1L);
  EXPECT_EQ(c().compileFn<long()>("do { xs = [1, 2, 3]; unsafeSetLength(xs, 3L); return length(xs) }")(), 3L);
  EXPECT_EQ(c().compileFn<long()>("do { xs = [1, 2, 3]; unsafeSetLength(xs, 0L); return length(xs ++ [4]) }")(), 1L);
  EXPECT_EQ(c().compileFn<int()>("do { xs = newArray(4L) :: [int]; xs[0] <- 7; unsafeSetLength(xs, 1L); return sum(xs) }")(), 7);
#if !defined(__APPLE__)
  // an element past the new length is no longer one of the array's
  EXPECT_EXCEPTION(c().compileFn<int()>("do { xs = [1, 2, 3]; unsafeSetLength(xs, 2L); return xs[2] }")());
#endif
}

// an array of no size is a unit, and has no address to index from or copy to.
// Code for arrays of any length is compiled for this one too, and the LLVM code
// made for it was invalid (LLVM crashed on some of it).
TEST(Arrays, FixedArraysOfNoSize) {
  cc vc;
  for (const char* e : {"\\x.(saelem(x::[:int|0:], 0L)::int)",
                        "\\x.do{saelem(x::[:int|0:], 0L) <- 1; return ()}",
                        "\\x.(saelem(x::[:{a:int,b:long}|0:], 0L).b)",
                        "\\x.do{saelem(x::[:{a:int,b:long}|0:], 0L) <- {a=1,b=2L}; return ()}",
                        "\\x.(saelem(x::[:[char]|0:], 0L))",
                        "\\x.(saelem(saelem(x::[:[:int|0:]|2:], 1L), 0L))",
                        "\\x f.do{saelem(x::[:(int->int)|0:], 0L) <- f; return saelem(x, 0L)(1)}",
                        "saacopy(newPrim()::[:int|0:],[1],0L)",
                        "saacopy(newPrim()::[:()|3:],[(),(),()],3L)"}) {
    EXPECT_EQ(vc.verifyCodeForExpr(vc.readExpr(e)), std::string());
  }
  EXPECT_EQ(vc.compileFn<long()>("size(newPrim()::[:int|0:])")(), 0L);
  EXPECT_EQ(makeStdString(vc.compileFn<const array<char>*()>("show(newPrim()::[:int|0:])")()), "[]");
  vc.compileFn<void()>("copyToSA(newPrim()::[:int|0:], [1,2,3], 0L)")();
}

// A definition that names an array defined before it is that array, not a copy of it, and a record
// or an array defined with such a name in it refers to that array. (The name was read as a constant
// where there was no function for the code that reads it, which crashed.)
TEST(Arrays, ADefinitionNamingAnArrayRefersToIt) {
  c().define("dnaInts",   "[1, 2, 3]");
  c().define("dnaAlias",  "dnaInts");
  c().define("dnaIn",     "{a=dnaInts, b=2}");
  c().define("dnaNested", "[dnaInts, dnaAlias]");
  c().define("dnaStr",    "\"abc\"");
  c().define("dnaStrs",   "(dnaStr, dnaStr)");
  c().define("dnaRec",    "{f=1, g=2}");
  c().define("dnaRecs",   "[dnaRec, dnaRec]");
  c().define("dnaRecsIn", "{a=dnaRecs, b=1}");

  EXPECT_TRUE(c().compileFn<bool()>("dnaAlias == [1, 2, 3]")());
  EXPECT_TRUE(c().compileFn<bool()>("dnaIn.a == [1, 2, 3] and dnaIn.b == 2")());
  EXPECT_TRUE(c().compileFn<bool()>("dnaNested == [[1, 2, 3], [1, 2, 3]]")());
  EXPECT_TRUE(c().compileFn<bool()>("dnaStrs.0 == \"abc\" and dnaStrs.1 == \"abc\"")());
  EXPECT_EQ(c().compileFn<long()>("length(dnaRecs)")(), 2L);
  EXPECT_EQ(c().compileFn<int()>("dnaRecs[0].f + dnaRecs[1].g")(), 3);
  EXPECT_EQ(c().compileFn<int()>("dnaRecsIn.a[1].f + dnaRecsIn.a[0].g + dnaRecsIn.b")(), 4);

  // the same, where what is named is not a constant
  c().define("dnaMade",       "map(\\x.x*2, [1, 2, 3])");
  c().define("dnaMadeAlias",  "dnaMade");
  c().define("dnaMadeIn",     "(dnaMade, [dnaMadeAlias])");
  c().define("dnaCount",      "length(dnaMade)");
  c().define("dnaCountAlias", "dnaCount");
  EXPECT_TRUE(c().compileFn<bool()>("dnaMadeAlias == [2, 4, 6]")());
  EXPECT_TRUE(c().compileFn<bool()>("dnaMadeIn.0 == [2, 4, 6] and dnaMadeIn.1 == [[2, 4, 6]]")());
  EXPECT_EQ(c().compileFn<long()>("dnaCountAlias")(), 3L);

  // one array under each name: a write through one is read through the others
  c().compileFn<void()>("dnaMadeAlias[0] <- 20")();
  EXPECT_TRUE(c().compileFn<bool()>("dnaMade == [20, 4, 6]")());
  EXPECT_TRUE(c().compileFn<bool()>("dnaMadeIn.0 == [20, 4, 6] and dnaMadeIn.1[0] == [20, 4, 6]")());}

// An array has a copy of each record it is made with, an element that is a
// record is read as a reference to it, and a record written to an element is
// written over the one that is there. Each array here has an element that is
// not a constant, so that the array is made when the code runs.
TEST(Arrays, AnElementThatIsARecordIsCopiedInAndReadByReference) {
  EXPECT_EQ(c().compileFn<int()>("(\\n.let r = {f=n, g=2}; xs = [r, r] in do { r.f <- 5; return xs[0].f })(1)")(), 1);
  EXPECT_EQ(c().compileFn<int()>("(\\n.let r = {f=n, g=2}; xs = [r, r] in do { xs[0].f <- 5; return xs[1].f })(1)")(), 1);
  EXPECT_EQ(c().compileFn<int()>("(\\n.let xs = [{f=n,g=2},{f=3,g=4}]; e = xs[0] in do { e.f <- 5; return xs[0].f })(1)")(), 5);
  EXPECT_EQ(c().compileFn<int()>("(\\n.let xs = [{f=n,g=2},{f=3,g=4}]; e = xs[0] in do { xs[0] <- {f=7,g=8}; return e.f })(1)")(), 7);
  EXPECT_EQ(c().compileFn<int()>("(\\n.let xs = [{f=n,g=2},{f=3,g=4}]; e = xs[0] in do { xs[0] <- xs[1]; xs[1].f <- 9; return e.f })(1)")(), 3);

  // an array in an array is not copied: the outer array has a reference to it
  EXPECT_EQ(c().compileFn<int()>("(\\n.let xs = [[n]]; ys = [xs[0]] in do { xs[0][0] <- 5; return ys[0][0] })(1)")(), 5);
}

// An array written with only constants in it is made when the code is compiled,
// and used to be a constant, in memory that can't be written to: a write to an
// element was a fault where that memory is protected (#865). It is one array
// still -- a string in a loop is not copied each time around -- so a write to
// it is there the next time the literal is evaluated.
TEST(Arrays, AnArrayOfConstantsCanBeWrittenTo) {
  EXPECT_EQ(c().compileFn<int()>("let xs = [1,2,3] in do { xs[0] <- 5; return xs[0] + xs[1] + xs[2] }")(), 10);
  EXPECT_EQ(makeStdString(c().compileFn<const array<char>*()>("let s = \"abc\" in do { s[0] <- 'x'; return s }")()), "xbc");
  EXPECT_EQ(c().compileFn<int()>("let r = {a=[1,2,3], b=[[1,2],[3,4]]} in do { r.a[0] <- 5; r.b[1][0] <- 7; return r.a[0] + r.b[1][0] + r.b[0][1] }")(), 14);

  auto f = c().compileFn<int()>("let xs = [1,2,3] in do { xs[0] <- xs[0] + 1; return xs[0] }");
  EXPECT_EQ(f(), 2);
  EXPECT_EQ(f(), 3);

  // ... whatever the constants are: arrays, and records, which are in the array and not copies
  auto g = c().compileFn<long()>("let xs = [\"ab\", \"cd\"] in do { n = length(xs[1]); xs[1] <- \"q\"; return n }");
  EXPECT_EQ(g(), 2L);
  EXPECT_EQ(g(), 1L);
  auto h = c().compileFn<int()>("let xs = [(1,2),(3,4)] in do { xs[0].0 <- xs[0].0 + 1; return xs[0].0 + xs[1].1 }");
  EXPECT_EQ(h(), 6);
  EXPECT_EQ(h(), 7);
  EXPECT_EQ(c().compileFn<int()>("let xs = [[1,2],[3,4]]; ys = [{a=1, b=\"x\"}, {a=2, b=\"yz\"}] in xs[1][0] + ys[1].a")(), 5);

  c().define("arraysConstArr865", "[1,2,3]");
  EXPECT_EQ(c().compileFn<int()>("do { arraysConstArr865[0] <- 5; return arraysConstArr865[0] }")(), 5);
  EXPECT_EQ(c().compileFn<int()>("arraysConstArr865[0] + arraysConstArr865[1]")(), 7);
}

// The memory a region hands out is memory it has handed out before, and
// newArray and newPrim hand it on as it is. newArrayZ and newPrimZ fill it
// with zeros, so that what has not been written reads as zero and not as what
// was in that memory last.
TEST(Arrays, ZeroedMemoryIsZeroUntilItIsWritten) {
  for (size_t k = 0; k < 3; ++k) {
    // (leave something other than zeros behind in the region)
    EXPECT_EQ(c().compileFn<long()>("sum(map(\\x.x+1L, [0L..9999L]))")(), 50005000L);
    hobbes::resetMemoryPool();

    EXPECT_EQ(c().compileFn<long()>("sum(newArrayZ(10000L)::[long])")(), 0L);
    EXPECT_EQ(c().compileFn<long()>("size(newArrayZ(10000L)::[long])")(), 10000L);
    hobbes::resetMemoryPool();
    EXPECT_EQ(c().compileFn<long()>("do { r = newPrimZ()::{x:long, y:[:long|64:]}; return r.x + saelem(r.y, 63L) }")(), 0L);
    hobbes::resetMemoryPool();
  }
#if !defined(__APPLE__)
  // (not on macOS: see AnIndexOutsideAnArrayIsRefused)
  EXPECT_EXCEPTION(c().compileFn<long()>("size(newArrayZ(-1L)::[long])")());
#endif
}

// What the zero of each primitive type is: the value all of whose bytes are
// zero. Each is read here from a zeroed array and from a zeroed fixed array
// (and the Lean model, which has a zero of its own for each type, is checked
// against these: see lean/README.md). The array is not the last thing in its
// region, so the zero read is the one newArrayZ wrote and not a fresh page's.
TEST(Arrays, TheZeroOfEachPrimitiveType) {
  EXPECT_EQ(c().compileFn<long()>("sum(map(\\x.x+1L, [0L..9999L]))")(), 50005000L);
  hobbes::resetMemoryPool();

  EXPECT_TRUE(!c().compileFn<bool()>("(newArrayZ(3L)::[bool])[1]")());
  EXPECT_EQ(c().compileFn<char()>("(newArrayZ(3L)::[char])[1]")(), '\0');
  EXPECT_EQ(c().compileFn<unsigned char()>("(newArrayZ(3L)::[byte])[1]")(), static_cast<unsigned char>(0));
  EXPECT_EQ(c().compileFn<short()>("(newArrayZ(3L)::[short])[1]")(), static_cast<short>(0));
  EXPECT_EQ(c().compileFn<int()>("(newArrayZ(3L)::[int])[1]")(), 0);
  EXPECT_EQ(c().compileFn<long()>("(newArrayZ(3L)::[long])[1]")(), 0L);
  EXPECT_TRUE(c().compileFn<int128_t()>("(newArrayZ(3L)::[int128])[1]")() == 0);
  float f = c().compileFn<float()>("(newArrayZ(3L)::[float])[1]")();
  EXPECT_TRUE(f == 0.0F && !std::signbit(f));
  double d = c().compileFn<double()>("(newArrayZ(3L)::[double])[1]")();
  EXPECT_TRUE(d == 0.0 && !std::signbit(d));
  c().compileFn<void()>("(newArrayZ(3L)::[()])[1]")();
  EXPECT_EQ(c().compileFn<long()>("size(newArrayZ(3L)::[()])")(), 3L);

  EXPECT_TRUE(!c().compileFn<bool()>("saelem(newPrimZ()::[:bool|3:], 1L)")());
  EXPECT_EQ(c().compileFn<char()>("saelem(newPrimZ()::[:char|3:], 1L)")(), '\0');
  EXPECT_EQ(c().compileFn<unsigned char()>("saelem(newPrimZ()::[:byte|3:], 1L)")(), static_cast<unsigned char>(0));
  EXPECT_EQ(c().compileFn<short()>("saelem(newPrimZ()::[:short|3:], 1L)")(), static_cast<short>(0));
  EXPECT_EQ(c().compileFn<int()>("saelem(newPrimZ()::[:int|3:], 1L)")(), 0);
  EXPECT_EQ(c().compileFn<long()>("saelem(newPrimZ()::[:long|3:], 1L)")(), 0L);
  EXPECT_TRUE(c().compileFn<int128_t()>("saelem(newPrimZ()::[:int128|3:], 1L)")() == 0);
  f = c().compileFn<float()>("saelem(newPrimZ()::[:float|3:], 1L)")();
  EXPECT_TRUE(f == 0.0F && !std::signbit(f));
  d = c().compileFn<double()>("saelem(newPrimZ()::[:double|3:], 1L)")();
  EXPECT_TRUE(d == 0.0 && !std::signbit(d));

  // a record of them, member by member, alone and as the element of an array
  EXPECT_TRUE(c().compileFn<bool()>("let r = newPrimZ()::{b:bool,c:char,s:short,i:int,l:long,f:float,d:double} in "
                                    "not(r.b) and r.c == '\\0' and r.s == 0S and r.i == 0 and r.l == 0L and r.f == 0.0f and r.d == 0.0")());
  EXPECT_EQ(c().compileFn<long()>("let xs = newArrayZ(4L)::[{i:int,l:long}] in xs[3].l + xs[0].l")(), 0L);
  EXPECT_EQ(c().compileFn<int()>("(newArrayZ(4L)::[{i:int,l:long}])[1].i")(), 0);
  EXPECT_TRUE(c().compileFn<double()>("(newArrayZ(4L)::[{i:int,d:double}])[2].d")() == 0.0);

  // writing one cell leaves the others zero
  EXPECT_EQ(c().compileFn<int()>("do { xs = newArrayZ(3L)::[int]; xs[1] <- 7; return xs[0] + xs[1] + xs[2] }")(), 7);
}

// repeat allocates with newArray, which does not fill the memory with zeros:
// its loop writes every element before the array is returned
// (repeat_fills, in lean/HobbesCore/Fill.lean). The first expression here is
// the one the proof's term is pinned to (lean/DiffTest.lean)
TEST(Arrays, RepeatWritesEveryElement) {
  EXPECT_EQ(c().compileFn<long()>("size(repeat(7L, 5L))")(), 5L);
  EXPECT_EQ(c().compileFn<long()>("repeat(7L, 5L)[0] + repeat(7L, 5L)[4]")(), 14L);
  EXPECT_EQ(c().compileFn<long()>("size(repeat(7L, 0L))")(), 0L);
  EXPECT_TRUE(c().compileFn<bool()>("repeat('x', 3L) == \"xxx\"")());
}

// These allocate with newArray too: each loop writes every element before the
// array is returned (lean/HobbesCore/Fill.lean). The first expression of each
// is the one its proof's term is pinned to (lean/DiffTest.lean).
TEST(Arrays, CopyingLoopsWriteEveryElement) {
  EXPECT_EQ(c().compileFn<long()>("size(selectRange([1L, 2L, 3L, 4L, 5L], 1L, 4L))")(), 3L);
  EXPECT_TRUE(c().compileFn<bool()>("selectRange([1L, 2L, 3L, 4L, 5L], 1L, 4L) == [2L, 3L, 4L]")());
  EXPECT_TRUE(c().compileFn<bool()>("selectRange([1L, 2L, 3L], -5L, 50L) == [1L, 2L, 3L]")());
  EXPECT_EQ(c().compileFn<long()>("size(selectRange([1L, 2L, 3L], 2L, 1L))")(), 0L);

  EXPECT_EQ(c().compileFn<long()>("size(reverse([1L, 2L, 3L]))")(), 3L);
  EXPECT_TRUE(c().compileFn<bool()>("reverse([1L, 2L, 3L]) == [3L, 2L, 1L]")());

  EXPECT_EQ(c().compileFn<long()>("size(unzip([(1L, 'a'), (2L, 'b')]).0)")(), 2L);
  EXPECT_TRUE(c().compileFn<bool()>("unzip([(1L, 'a'), (2L, 'b')]) == ([1L, 2L], \"ab\")")());
}

// range writes every element of its array: the loop stops at the array's
// length (lean/HobbesCore/FillLoops.lean); the first expression is the one
// the proof's term is pinned to
TEST(Arrays, RangeWritesEveryElement) {
  EXPECT_EQ(c().compileFn<long()>("size(range(1L, 3L))")(), 3L);
  EXPECT_TRUE(c().compileFn<bool()>("range(1L, 3L) == [1L, 2L, 3L]")());
  EXPECT_TRUE(c().compileFn<bool()>("range(-1, 1) == [-1, 0, 1]")());
  EXPECT_TRUE(c().compileFn<bool()>("range(5L, 5L) == [5L]")());
  EXPECT_EQ(c().compileFn<long()>("size(range(3L, 1L))")(), 0L);

  // hi - lo wraps to 2 here, and there is nothing from lo up to hi
  EXPECT_EQ(c().compileFn<long()>("size(range(9223372036854775807L, -9223372036854775807L))")(), 0L);
  EXPECT_EQ(c().compileFn<long()>("size(range(2147483647, -2147483647))")(), 0L);

  // lo + 1 wraps after the last element, which is not written anywhere
  EXPECT_TRUE(c().compileFn<bool()>(
    "range(9223372036854775806L, 9223372036854775807L) == [9223372036854775806L, 9223372036854775807L]")());
}

// select writes every element of its array or stops with an error at an index
// that xs does not have (lean/HobbesCore/FillStops.lean); the first
// expression is the one the proof's term is pinned to
TEST(Arrays, SelectWritesEveryElementOrStops) {
  EXPECT_EQ(c().compileFn<long()>("size(select([10L, 20L, 30L], [2L, 0L]))")(), 2L);
  EXPECT_TRUE(c().compileFn<bool()>("select([10L, 20L, 30L], [2L, 0L, 2L]) == [30L, 10L, 30L]")());
  EXPECT_EQ(c().compileFn<long()>("size(select([10L, 20L, 30L], []))")(), 0L);
  EXPECT_TRUE(c().compileFn<bool()>("select([(1L, 'a'), (2L, 'b')], [1L]) == [(2L, 'b')]")());
#if !defined(__APPLE__)
  // (on macOS an exception thrown under compiled code ends the process)
  EXPECT_EXCEPTION(c().compileFn<long()>("size(select([10L, 20L, 30L], [0L, 3L]))")());
  EXPECT_EXCEPTION(c().compileFn<long()>("size(select([10L, 20L, 30L], [-1L]))")());
#endif
}

// selectKeys writes the pairs it finds to the front of a new array and then
// sets the array's length to how many it wrote
// (lean/HobbesCore/FillSelectKeys.lean); the first expression is the one the
// proof's term is pinned to
TEST(Arrays, SelectKeysCutsItsArrayToWhatItWrote) {
  EXPECT_EQ(c().compileFn<long()>("size(selectKeys([(1L, 10L), (3L, 30L), (5L, 50L)], [3L, 4L, 5L]))")(), 2L);
  EXPECT_TRUE(c().compileFn<bool()>("selectKeys([(1L, 10L), (3L, 30L), (5L, 50L)], [3L, 4L, 5L]) == [(3L, 30L), (5L, 50L)]")());
  EXPECT_EQ(c().compileFn<long()>("size(selectKeys([(1L, 10L), (3L, 30L)], []))")(), 0L);
  EXPECT_EQ(c().compileFn<long()>("size(selectKeys([] :: [long * long], [1L, 2L]))")(), 0L);
  EXPECT_TRUE(c().compileFn<bool()>("selectKeys([(1L, 'a'), (2L, 'b'), (3L, 'c')], [1L, 2L, 3L]) == [(1L, 'a'), (2L, 'b'), (3L, 'c')]")());
  EXPECT_EQ(c().compileFn<long()>("size(selectKeys([(1L, 10L), (3L, 30L)], [0L, 2L, 4L]))")(), 0L);
  // the arrays it was handed are as long as they were
  EXPECT_EQ(c().compileFn<long()>("do { kvs = [(1L, 10L), (3L, 30L)]; ks = [3L, 4L, 5L]; r = selectKeys(kvs, ks); return length(kvs) * 10L + length(ks) }")(), 23L);
}

// selectKeysFrom is selectKeys from a place in the keys: it answers the place
// it came to with the pairs it found, in an array cut to them. The place it
// starts at is the caller's, and may be past the keys or before them.
TEST(Arrays, SelectKeysFromWritesWhatItKeeps) {
  EXPECT_EQ(c().compileFn<long()>("size(selectKeysFrom([(1L, 10L), (3L, 30L), (5L, 50L)], [1L, 3L, 4L, 5L], 1L).1)")(), 2L);
  EXPECT_TRUE(c().compileFn<bool()>("selectKeysFrom([(1L, 10L), (3L, 30L), (5L, 50L)], [1L, 3L, 4L, 5L], 1L) == (4L, [(3L, 30L), (5L, 50L)])")());
  EXPECT_TRUE(c().compileFn<bool()>("selectKeysFrom([(1L, 10L), (3L, 30L)], [1L, 3L], 0L) == (2L, [(1L, 10L), (3L, 30L)])")());
  EXPECT_TRUE(c().compileFn<bool()>("selectKeysFrom([(1L, 10L), (3L, 30L)], [1L, 3L], 7L) == (7L, [] :: [long * long])")());
  EXPECT_TRUE(c().compileFn<bool()>("selectKeysFrom([] :: [long * long], [1L, 3L], -1L) == (-1L, [] :: [long * long])")());
#if !defined(__APPLE__)
  // (not on macOS, where a throw from compiled code ends the process: see
  //  newArrayRefusesALengthItCannotAllocate)
  EXPECT_EXCEPTION(c().compileFn<long()>("size(selectKeysFrom([(1L, 10L)], [1L, 3L], -1L).1)")());
#endif
  // the arrays it was handed are as long as they were
  EXPECT_EQ(c().compileFn<long()>("do { kvs = [(1L, 10L), (3L, 30L)]; ks = [3L, 4L, 5L]; r = selectKeysFrom(kvs, ks, 0L); return length(kvs) * 10L + length(ks) }")(), 23L);
}

// selectKeys and selectKeysFrom at keys that are not long: the proof is of
// the loop at keys of any type that has an order, and the first expression
// at each type is one its term is pinned to (lean/HobbesCore/FillSelectKeys.lean)
TEST(Arrays, SelectKeysAtKeysOfOtherTypes) {
  EXPECT_EQ(c().compileFn<long()>("size(selectKeys([(1, 10L), (3, 30L), (5, 50L)], [3, 4, 5]))")(), 2L);
  EXPECT_TRUE(c().compileFn<bool()>("selectKeys([(1, 10L), (3, 30L), (5, 50L)], [3, 4, 5]) == [(3, 30L), (5, 50L)]")());
  EXPECT_EQ(c().compileFn<long()>("size(selectKeys([('a', 1L), ('c', 3L), ('e', 5L)], ['c', 'd', 'e']))")(), 2L);
  EXPECT_TRUE(c().compileFn<bool()>("selectKeys([('a', 1L), ('c', 3L), ('e', 5L)], ['c', 'd', 'e']) == [('c', 3L), ('e', 5L)]")());
  EXPECT_EQ(c().compileFn<long()>("size(selectKeysFrom([(1, 10L), (3, 30L), (5, 50L)], [1, 3, 4, 5], 1L).1)")(), 2L);
  EXPECT_TRUE(c().compileFn<bool()>("selectKeysFrom([(1, 10L), (3, 30L), (5, 50L)], [1, 3, 4, 5], 1L) == (4L, [(3, 30L), (5, 50L)])")());
  EXPECT_EQ(c().compileFn<long()>("size(selectKeysFrom([('a', 1L), ('c', 3L)], ['a', 'c'], 0L).1)")(), 2L);
  // keys that are not found, and none to look for
  EXPECT_EQ(c().compileFn<long()>("size(selectKeys([(1, 10L), (3, 30L)], [0, 2, 4]))")(), 0L);
  EXPECT_EQ(c().compileFn<long()>("size(selectKeys([('a', 1L)], [] :: [char]))")(), 0L);
}

// foldGroups keeps a group for each key in a new array as long as the
// sequence, sorted by key, and sets the array's length to how many groups
// it found (lean/HobbesCore/RegistryGroups.lean); the first expression is the
// one the proof's term is pinned to
TEST(Arrays, FoldGroupsCutsItsArrayToTheGroupsItFound) {
  EXPECT_EQ(c().compileFn<long()>("size(foldGroups(\\x.x, \\x s.s+x, [3L, 1L, 3L, 2L], 0L))")(), 3L);
  EXPECT_TRUE(c().compileFn<bool()>("foldGroups(\\x.x, \\x s.s+x, [3L, 1L, 3L, 2L], 0L) == [(1L, 1L), (2L, 2L), (3L, 6L)]")());
  EXPECT_EQ(c().compileFn<long()>("size(foldGroups(\\x.x, \\x s.s+x, [] :: [long], 0L))")(), 0L);
  EXPECT_TRUE(c().compileFn<bool()>("foldGroups(\\x.x, \\x s.s+x, [7L, 7L, 7L], 1L) == [(7L, 22L)]")());
  EXPECT_TRUE(c().compileFn<bool()>("foldGroups(\\x.x % 3L, \\x s.s+1L, [0L..9L], 0L) == [(0L, 4L), (1L, 3L), (2L, 3L)]")());
  // the sequence it was handed is as long as it was
  EXPECT_EQ(c().compileFn<long()>("do { xs = [3L, 1L, 3L, 2L]; r = foldGroups(\\x.x, \\x s.s+x, xs, 0L); return length(xs) * 10L + length(r) }")(), 43L);
}

// foldGroupsC is foldGroups with a closure for the function that gives the key
// (lean/HobbesCore/RegistryGroupsC.lean); the first expression is the one the
// proof's term is pinned to
TEST(Arrays, FoldGroupsCCutsItsArrayToTheGroupsItFound) {
  EXPECT_EQ(c().compileFn<long()>("size((\\k.foldGroupsC(\\x.x+k, \\x s.s+x, [3L, 1L, 3L, 2L], 0L))(10L))")(), 3L);
  EXPECT_TRUE(c().compileFn<bool()>("(\\k.foldGroupsC(\\x.x+k, \\x s.s+x, [3L, 1L, 3L, 2L], 0L))(10L) == [(11L, 1L), (12L, 2L), (13L, 6L)]")());
  EXPECT_EQ(c().compileFn<long()>("size((\\k.foldGroupsC(\\x.x+k, \\x s.s+x, [] :: [long], 0L))(10L))")(), 0L);
  EXPECT_TRUE(c().compileFn<bool()>("(\\k.foldGroupsC(\\x.x % k, \\x s.s+1L, [0L..9L], 0L))(3L) == [(0L, 4L), (1L, 3L), (2L, 3L)]")());
  // the sequence it was handed is as long as it was
  EXPECT_EQ(c().compileFn<long()>("(\\k.do { xs = [3L, 1L, 3L, 2L]; r = foldGroupsC(\\x.x+k, \\x s.s+x, xs, 0L); return length(xs) * 10L + length(r) })(10L)")(), 43L);
}

// foldGroups and foldGroupsC at keys of the other primitive types that have an
// order: the loop is the same but for the two comparisons of keys
// (lean/HobbesCore/RegistryGroups.lean, foldGroupsG); the first, third and last
// expressions are the ones the proof's terms are pinned to
TEST(Arrays, FoldGroupsAtKeysOfOtherPrimitiveTypes) {
  EXPECT_EQ(c().compileFn<long()>("size(foldGroups(\\x.x, \\x s.s+1L, [3, 1, 3, 2], 0L))")(), 3L);
  EXPECT_TRUE(c().compileFn<bool()>("foldGroups(\\x.x, \\x s.s+1L, [3, 1, 3, 2], 0L) == [(1, 1L), (2, 1L), (3, 2L)]")());
  EXPECT_EQ(c().compileFn<long()>("size(foldGroups(\\x.x, \\x s.s+1L, [2.5, 1.5, 2.5], 0L))")(), 2L);
  EXPECT_TRUE(c().compileFn<bool()>("countBy(\\x.x, ['b', 'a', 'b', 'c']) == [('a', 1L), ('b', 2L), ('c', 1L)]")());
  EXPECT_EQ(c().compileFn<long()>("size(foldGroups(\\x.x, \\x s.s+1L, [] :: [short], 0L))")(), 0L);
  EXPECT_EQ(c().compileFn<long()>("size((\\k.foldGroupsC(\\x.x+k, \\x s.s+1L, [3, 1, 3, 2], 0L))(10))")(), 3L);
}

// a new group's value is worked out before the group's cell is written, in
// foldGroups and in foldGroupsC, where the loops used to write the key, call f
// and then write the value. What they answer is what the loop that did answers
// (it is defined here as it was), for keys that come in order, out of order
// and more than once
TEST(Arrays, FoldGroupsAnswersTheSameWithTheValueWorkedOutFirst) {
  compile(&c(), c().readModule(
    "fgWasInt :: (Ord k k) => (a -> k, (a,b) -> b, [a], long, b, [k*b], long) -> [k*b]\n"
    "fgWasInt gby f xs i z gs ge =\n"
    "  if (i == length(xs)) then\n"
    "    do { unsafeSetLength(gs, ge); return gs }\n"
    "  else (\n"
    "    let\n"
    "      x = xs[i];\n"
    "      g = gby(x);\n"
    "      j = lowerBoundFi(gs, .0, g, 0L, ge)\n"
    "    in\n"
    "      if (j == ge) then\n"
    "        do { gv = gs[j]; gv.0 <- g; gv.1 <- f(x, z); return fgWasInt(gby, f, xs, i+1L, z, gs, ge+1L) }\n"
    "      else if (gs[j].0 == g) then\n"
    "        do { gv = gs[j]; gv.1 <- f(x, gv.1); return fgWasInt(gby, f, xs, i+1L, z, gs, ge) }\n"
    "      else\n"
    "        do { pushDownFromTo(gs, j, ge); gv = gs[j]; gv.0 <- g; gv.1 <- f(x, z); return fgWasInt(gby, f, xs, i+1L, z, gs, ge+1L) }\n"
    "  )\n"
    "fgWas :: (Ord k k) => (a -> k, (a,b) -> b, [a], b) -> [k*b]\n"
    "fgWas gby f xs z = fgWasInt(gby, f, xs, 0L, z, newArrayZ(length(xs)), 0L)\n"
  ));
  const char* keys[] = {
    "[] :: [long]",                               // none
    "[5L]",                                       // one
    "[1L, 2L, 3L, 4L]",                           // in order
    "[4L, 3L, 2L, 1L]",                           // in reverse
    "[7L, 7L, 7L]",                               // one key, many times
    "[2L, 9L, 2L, 5L, 9L, 2L, 1L]",               // out of order and repeated
    "[3L, 1L, 2L, 3L, 1L, 0L, 4L, 4L, 0L, 2L]",
    "[(x * 7L) % 11L | x <- [0L..40L]]"
  };
  for (const char* ks : keys) {
    const std::string xs = std::string("(") + ks + ")";
    // a sum, a count, and the elements of each group in the order they are folded in
    EXPECT_TRUE(c().compileFn<bool()>("foldGroups(\\x.x, \\x s.s+x, " + xs + ", 0L) == fgWas(\\x.x, \\x s.s+x, " + xs + ", 0L)")());
    EXPECT_TRUE(c().compileFn<bool()>("foldGroups(\\x.x % 3L, \\x c.c+1L, " + xs + ", 0L) == fgWas(\\x.x % 3L, \\x c.c+1L, " + xs + ", 0L)")());
    EXPECT_TRUE(c().compileFn<bool()>("foldGroups(\\x.x % 4L, \\x s.s ++ [x], " + xs + ", [] :: [long]) == fgWas(\\x.x % 4L, \\x s.s ++ [x], " + xs + ", [] :: [long])")());
    EXPECT_TRUE(c().compileFn<bool()>("(\\k.foldGroupsC(\\x.x % k, \\x s.s ++ [x], " + xs + ", [] :: [long]))(4L) == fgWas(\\x.x % 4L, \\x s.s ++ [x], " + xs + ", [] :: [long])")());
    EXPECT_TRUE(c().compileFn<bool()>("countBy(id, " + xs + ") == fgWas(id, \\_ c.c+1L, " + xs + ", 0L)")());
  }
  // keys that are not long
  EXPECT_TRUE(c().compileFn<bool()>("foldGroups(.0, \\x s.s ++ [x.1], [(\"b\", 1), (\"a\", 2), (\"b\", 3), (\"c\", 4), (\"a\", 5)], [] :: [int]) == [(\"a\", [2, 5]), (\"b\", [1, 3]), (\"c\", [4])]")());
  EXPECT_TRUE(c().compileFn<bool()>("foldGroups(.0, \\x s.s ++ [x.1], [(\"b\", 1), (\"a\", 2), (\"b\", 3), (\"c\", 4), (\"a\", 5)], [] :: [int]) == fgWas(.0, \\x s.s ++ [x.1], [(\"b\", 1), (\"a\", 2), (\"b\", 3), (\"c\", 4), (\"a\", 5)], [] :: [int])")());
  // what goes through them
  EXPECT_TRUE(c().compileFn<bool()>("countBy(id, [2L, 9L, 2L, 5L, 9L, 2L, 1L]) == [(1L, 1L), (2L, 3L), (5L, 1L), (9L, 2L)]")());
  EXPECT_TRUE(c().compileFn<bool()>("unique([3, 1, 2, 3, 1]) == [1, 2, 3]")());
  EXPECT_TRUE(c().compileFn<bool()>("(\\k.countByC(\\x.x % k, [5L, 1L, 4L, 2L, 3L, 0L, 5L]))(3L) == [(0L, 2L), (1L, 2L), (2L, 3L)]")());
  EXPECT_TRUE(c().compileFn<bool()>("(\\k.groupByC(\\x.x % k, [5L, 1L, 4L, 2L, 3L]))(2L) == [(0L, [2L, 4L]), (1L, [3L, 1L, 5L])]")());
}

// mergeWith writes what it merges to a new array as long as its two sources
// together and sets the array's length to how many it wrote
// (lean/HobbesCore/FillMerge.lean); the first expression is the one the
// proof's term is pinned to
TEST(Arrays, MergeWithCutsItsArrayToWhatItWrote) {
  EXPECT_EQ(c().compileFn<long()>("size(mergeWith(\\x.x+1L, [1L, 3L, 5L], [2L, 3L, 6L, 7L]))")(), 6L);
  EXPECT_TRUE(c().compileFn<bool()>("mergeWith(\\x.x+1L, [1L, 3L, 5L], [2L, 3L, 6L, 7L]) == [1L, 2L, 3L, 5L, 6L, 7L]")());
  EXPECT_TRUE(c().compileFn<bool()>("mergeWith(\\x.x, [1L, 2L], []) == [1L, 2L]")());
  EXPECT_TRUE(c().compileFn<bool()>("mergeWith(\\x.x, [], [1L, 2L]) == [1L, 2L]")());
  EXPECT_EQ(c().compileFn<long()>("size(mergeWith(\\x.x, []::[long], []))")(), 0L);
  EXPECT_TRUE(c().compileFn<bool()>("mergeWith(.0, [(1L, 'a'), (2L, 'b')], [(2L, 'c'), (3L, 'd')]) == [(1L, 'a'), (2L, 'c'), (3L, 'd')]")());
  // the arrays it was handed are as long as they were
  EXPECT_EQ(c().compileFn<long()>("do { xs = [1L, 2L]; ys = [2L, 3L, 4L]; r = mergeWith(\\x.x, xs, ys); return length(xs) * 10L + length(ys) }")(), 23L);
}

// cmergeWith pairs each element of one array with the last element of the
// other that is not after it, in a new array as long as the two together,
// and sets the array's length to how many pairs it wrote
// (lean/HobbesCore/FillCMerge.lean)
TEST(Arrays, CMergeWithCutsItsArrayToWhatItWrote) {
  EXPECT_EQ(c().compileFn<long()>("size(cmergeWith(\\x.x+1L, [1L, 3L, 5L], \\x.x+1L, [2L, 3L, 6L, 7L]))")(), 6L);
  EXPECT_EQ(c().compileFn<long()>("size(cmergeWith(\\x.x, []::[long], \\x.x, []::[long]))")(), 0L);
  EXPECT_EQ(c().compileFn<long()>("size(cmergeWith(\\x.x, [1L, 2L], \\x.x, []::[long]))")(), 2L);
  EXPECT_EQ(c().compileFn<long()>("size(cmergeWith(\\x.x, []::[long], \\x.x, [1L, 2L, 3L]))")(), 3L);
  // every pair is written: (1,-) (1,2) (3,3) (5,3) (5,6) (5,7), which sum to 41
  EXPECT_EQ(c().compileFn<long()>("sum(map(\\p.(match p.0 with | |1=x| -> x | _ -> 0L) + (match p.1 with | |1=y| -> y | _ -> 0L), cmergeWith(\\x.x, [1L, 3L, 5L], \\x.x, [2L, 3L, 6L, 7L])))")(), 41L);
  EXPECT_EQ(c().compileFn<long()>("do { xs = [1L, 2L]; ys = [2L, 3L, 4L]; r = cmergeWith(\\x.x, xs, \\x.x, ys); return length(xs) * 10L + length(ys) }")(), 23L);
}

// mergeGroups writes a triple for each key of either array to a new array as
// long as the two together, and sets the array's length to how many it wrote
TEST(Arrays, MergeGroupsCutsItsArrayToWhatItWrote) {
  EXPECT_EQ(c().compileFn<long()>("size(mergeGroups([(1L, [10L]), (3L, [30L, 31L])], [(2L, [20L]), (3L, [32L]), (7L, [70L])]))")(), 4L);
  EXPECT_EQ(c().compileFn<long()>("size(mergeGroups([]::[long*[long]], []::[long*[long]]))")(), 0L);
  EXPECT_EQ(c().compileFn<long()>("size(mergeGroups([(1L, [10L])], []::[long*[long]]))")(), 1L);
  EXPECT_EQ(c().compileFn<long()>("sum(map(\\g.g.0 * 100L + size(g.1) * 10L + size(g.2), mergeGroups([(1L, [10L]), (3L, [30L, 31L])], [(2L, [20L]), (3L, [32L]), (7L, [70L])])))")(), 1333L);
  EXPECT_TRUE(c().compileFn<bool()>("preJoinBy(id, [1,2,2,5], id, [2,3,5,5]) == [(1,[1],[]),(2,[2,2],[2]),(3,[],[3]),(5,[5],[5,5])]")());
}

// mergeGroups at keys of another primitive type that has an order
// (lean/HobbesCore/FillMergeGroups.lean, mergeGroupsG); the first expression is
// the one the proof's term is pinned to
TEST(Arrays, MergeGroupsAtKeysOfOtherPrimitiveTypes) {
  EXPECT_EQ(c().compileFn<long()>("size(mergeGroups([(1, [10L]), (3, [30L, 31L])], [(2, [20L]), (3, [32L]), (7, [70L])]))")(), 4L);
  EXPECT_EQ(c().compileFn<long()>("sum(map(\\g.i2l(g.0) * 100L + size(g.1) * 10L + size(g.2), mergeGroups([(1, [10L]), (3, [30L, 31L])], [(2, [20L]), (3, [32L]), (7, [70L])])))")(), 1333L);
  EXPECT_EQ(c().compileFn<long()>("size(joinBy(\\x.x.0, [(1, 'a'), (2, 'b')], \\x.x.0, [(2, 'x'), (3, 'y')]))")(), 1L);
}

// zip writes the two members of each cell of its new array one at a time, and
// writes both of every cell before it returns the array
// (lean/HobbesCore/RegistryMembers.lean). The first expression is the one its
// proof's term is pinned to
TEST(Arrays, ZipWritesBothMembersOfEveryCell) {
  EXPECT_EQ(c().compileFn<long()>("size(zip([1L, 2L], [3L, 4L, 5L]))")(), 2L);
  EXPECT_TRUE(c().compileFn<bool()>("zip([1L, 2L], [3L, 4L, 5L]) == [(1L, 3L), (2L, 4L)]")());
  EXPECT_TRUE(c().compileFn<bool()>("zip([1L, 2L, 3L], \"ab\") == [(1L, 'a'), (2L, 'b')]")());
  EXPECT_EQ(c().compileFn<long()>("size(zip([]::[long], [1L, 2L]))")(), 0L);
  EXPECT_EQ(c().compileFn<long()>("sum(map(\\p.p.0 * 10L + p.1, zip([1L, 2L, 3L], [4L, 5L, 6L])))")(), 75L);
  // (members that are arrays and records, which a cell holds a reference to or a copy of)
  EXPECT_TRUE(c().compileFn<bool()>("zip([[1L], [2L, 3L]], [(4L, 'x'), (5L, 'y')]) == [([1L], (4L, 'x')), ([2L, 3L], (5L, 'y'))]")());
  EXPECT_TRUE(c().compileFn<bool()>("unzip(zip([1L, 2L, 3L], \"abc\")) == ([1L, 2L, 3L], \"abc\")")());
}

// map and fmap call a function they were handed for each element; whatever
// it does, it cannot reach the new array (lean/HobbesCore/FillCalls.lean).
// The first expression of each is the one its proof's term is pinned to
TEST(Arrays, MappingLoopsWriteEveryElement) {
  EXPECT_EQ(c().compileFn<long()>("size(map(\\x.x+1L, [1L, 2L, 3L]))")(), 3L);
  EXPECT_TRUE(c().compileFn<bool()>("map(\\x.x+1L, [1L, 2L, 3L]) == [2L, 3L, 4L]")());
  EXPECT_EQ(c().compileFn<long()>("size(map(\\x.x+1L, []::[long]))")(), 0L);
  EXPECT_TRUE(c().compileFn<bool()>("map(\\x.(x, x), [1L, 2L]) == [(1L, 1L), (2L, 2L)]")());

  EXPECT_EQ(c().compileFn<long()>("size(map(lneg, [1L, 2L, 3L]))")(), 3L);
  EXPECT_EQ(c().compileFn<long()>("size(map(size, [[1L], [2L, 3L]]))")(), 2L);

  EXPECT_EQ(c().compileFn<long()>("size(fmap(\\x.x+1L, [1L, 2L, 3L]))")(), 3L);
  EXPECT_EQ(c().compileFn<long()>("size(fmap(lneg, [1L, 2L, 3L]))")(), 3L);
  EXPECT_EQ(c().compileFn<long()>("size(fmap(size, [[1L], [2L, 3L]]))")(), 2L);
  EXPECT_TRUE(c().compileFn<bool()>("fmap(\\x.x+1L, [1L, 2L, 3L]) == [2L, 3L, 4L]")());
}

// each of these calls code it was handed (a function, a closure, a class's
// `apply` and `element`) and is proved to write every element whatever that
// code does (lean/HobbesCore/FillForeign.lean, FillZip.lean); `zip` is not
// one of them, and still zeroes its array
TEST(Arrays, MoreMappingLoopsWriteEveryElement) {
  EXPECT_EQ(c().compileFn<long()>("size(mapIdx(\\xs i.xs[i]+i, [1L, 2L, 3L]))")(), 3L);
  EXPECT_TRUE(c().compileFn<bool()>("mapIdx(\\xs i.xs[i]+i, [1L, 2L, 3L]) == [1L, 3L, 5L]")());
  EXPECT_EQ(c().compileFn<long()>("size(scanl(\\s x.s+x, 0L, [1L, 2L, 3L]))")(), 4L);
  EXPECT_TRUE(c().compileFn<bool()>("scanl(\\s x.s+x, 0L, [1L, 2L, 3L]) == [0L, 1L, 3L, 6L]")());
  EXPECT_TRUE(c().compileFn<bool()>("scanl(\\s x.s+x, 7L, []::[long]) == [7L]")());
  EXPECT_EQ(c().compileFn<long()>("size(mapC(toClosure(\\x.x+1L), [1L, 2L, 3L]))")(), 3L);
  EXPECT_TRUE(c().compileFn<bool()>("(\\y.mapC(\\x.x+y, [1L, 2L, 3L]))(2L) == [3L, 4L, 5L]")());
  EXPECT_EQ(c().compileFn<long()>("size((\\y.fmap(\\x.x+y, [1L, 2L, 3L]))(2L))")(), 3L);
  EXPECT_TRUE(c().compileFn<bool()>("(\\y.fmap(\\x.x+y, [1L, 2L, 3L]))(2L) == [3L, 4L, 5L]")());
  EXPECT_EQ(c().compileFn<long()>("size(zipWith(\\x y.x+y, [1L, 2L], [3L, 4L, 5L]))")(), 2L);
  EXPECT_TRUE(c().compileFn<bool()>("zipWith(\\x y.x+y, [1L, 2L], [3L, 4L, 5L]) == [4L, 6L]")());
  EXPECT_TRUE(c().compileFn<bool()>("zip([1L, 2L], \"abc\") == [(1L, 'a'), (2L, 'b')]")());
}

// a slice of an array is filled by a loop that reads through a function it is
// handed (lean/HobbesCore/FillSlice.lean); bounds outside the array give []
TEST(Arrays, SlicesWriteEveryElement) {
  EXPECT_EQ(c().compileFn<long()>("size(elements([1L, 2L, 3L, 4L], 1L, 3L))")(), 2L);
  EXPECT_TRUE(c().compileFn<bool()>("elements([1L, 2L, 3L, 4L], 1L, 3L) == [2L, 3L]")());
  EXPECT_TRUE(c().compileFn<bool()>("elements([1L, 2L, 3L, 4L], 0L, 4L) == [1L, 2L, 3L, 4L]")());
  EXPECT_EQ(c().compileFn<long()>("size(elements([1L, 2L, 3L, 4L], 2L, 2L))")(), 0L);
  EXPECT_EQ(c().compileFn<long()>("size(elements([1L, 2L, 3L, 4L], 3L, 1L))")(), 0L);
  EXPECT_EQ(c().compileFn<long()>("size(elements([1L, 2L, 3L, 4L], 0L, 5L))")(), 0L);
  EXPECT_EQ(c().compileFn<long()>("size(elements([1L, 2L, 3L, 4L], -1L, 2L))")(), 0L);
  EXPECT_TRUE(c().compileFn<bool()>("[1L, 2L, 3L, 4L][1:3] == [2L, 3L]")());
  EXPECT_TRUE(c().compileFn<bool()>("[1L, 2L, 3L, 4L][3:1] == [3L, 2L]")());
}

// a prefix of a stream is written to a new array one element at a time, each
// from the stream's own code (lean/HobbesCore/FillStream.lean)
TEST(Arrays, TakeSWritesEveryElement) {
  EXPECT_EQ(c().compileFn<long()>("size(takeS(3, iterateS(0L, \\x.x+1L)))")(), 3L);
  EXPECT_TRUE(c().compileFn<bool()>("takeS(3, iterateS(0L, \\x.x+1L)) == [0L, 1L, 2L]")());
  EXPECT_EQ(c().compileFn<long()>("size(takeS(0, iterateS(0L, \\x.x+1L)))")(), 0L);
  EXPECT_TRUE(c().compileFn<bool()>("takeS(2, iterateS((1L, 'a'), \\p.(p.0+1L, p.1))) == [(1L, 'a'), (2L, 'a')]")());
#if !defined(__APPLE__)
  // (not on macOS, see newArrayRefusesALengthItCannotAllocate)
  EXPECT_EXCEPTION(c().compileFn<long()>("size(takeS(-1, iterateS(0L, \\x.x+1L)))")());
#endif
}

// a list is counted, and then copied to a new array of that many elements
// (lean/HobbesCore/FillList.lean)
TEST(Arrays, ToArrayWritesEveryElement) {
  EXPECT_EQ(c().compileFn<long()>("size(toArray(cons(1L, cons(2L, cons(3L, nil())))))")(), 3L);
  EXPECT_TRUE(c().compileFn<bool()>("toArray(cons(1L, cons(2L, cons(3L, nil())))) == [1L, 2L, 3L]")());
  EXPECT_EQ(c().compileFn<long()>("size(toArray(nil()::(^x.(()+(long*x)))))")(), 0L);
  EXPECT_TRUE(c().compileFn<bool()>("toArray(cons((1L, 'a'), cons((2L, 'b'), nil()))) == [(1L, 'a'), (2L, 'b')]")());
}

// mapRange maps over the part of an array between two indexes, each brought
// within the array, into a new array of that many elements
// (lean/HobbesCore/FillMapRange.lean)
TEST(Arrays, MapRangeWritesEveryElement) {
  EXPECT_EQ(c().compileFn<long()>("size(mapRange(\\x.x+1L, 1L, 3L, [1L, 2L, 3L, 4L]))")(), 2L);
  EXPECT_TRUE(c().compileFn<bool()>("mapRange(\\x.x+1L, 1L, 3L, [1L, 2L, 3L, 4L]) == [3L, 4L]")());
  EXPECT_TRUE(c().compileFn<bool()>("mapRange(\\x.x+1L, 2L, 10L, [1L, 2L, 3L]) == [4L]")());
  EXPECT_EQ(c().compileFn<long()>("size(mapRange(\\x.x+1L, 2L, 2L, [1L, 2L, 3L]))")(), 0L);
  EXPECT_EQ(c().compileFn<long()>("size(mapRange(\\x.x+1L, 7L, 9L, [1L, 2L, 3L]))")(), 0L);
  EXPECT_TRUE(c().compileFn<bool()>("mapRange(\\x.(x, 'a'), 0L, 2L, [1L, 2L]) == [(1L, 'a'), (2L, 'a')]")());
}

// fixedRange writes every element of its new fixed-length array, and fmap
// over a fixed-length array every element of its result
// (lean/HobbesCore/FillFixed.lean)
TEST(Arrays, FixedArraysAreWrittenWhole) {
  EXPECT_EQ(c().compileFn<long()>("salength(fixedRange::[:long|4:])")(), 4L);
  EXPECT_EQ(c().compileFn<long()>("saelem(fixedRange::[:long|4:], 3L)")(), 3L);
  EXPECT_EQ(c().compileFn<long()>("salength(fmap(\\x.x+1L, fixedRange::[:long|4:]))")(), 4L);
  EXPECT_EQ(c().compileFn<long()>("saelem(fmap(\\x.x+1L, fixedRange::[:long|4:]), 3L)")(), 4L);
  EXPECT_EQ(c().compileFn<long()>("saelem(fmap(\\x.(x, 'a'), fixedRange::[:long|4:]), 2L).0")(), 2L);
  for (size_t k = 0; k < 3; ++k) {
    // (leave something other than zeros behind in the region)
    EXPECT_EQ(c().compileFn<long()>("sum(map(\\x.x+255L, [0L..99L]))")(), 30450L);
    hobbes::resetMemoryPool();
    EXPECT_TRUE(c().compileFn<bool()>("fmap(\\x.x*2L, fixedRange::[:long|9:])[0:] == [0L, 2L, 4L, 6L, 8L, 10L, 12L, 14L, 16L]")());
    hobbes::resetMemoryPool();
  }
}

// fmap over a fixed-length array writes as many elements as its result has
// (the loop's bound is the length of the array it writes to, which is the
// length of the one it reads: lean/HobbesCore/RegistryFixedMap.lean), at
// each length and for a result of another type
TEST(Arrays, FmapOverAFixedArrayWritesEachElementOfItsResult) {
  EXPECT_EQ(c().compileFn<long()>("salength(fmap(\\x.x+1L, fixedRange::[:long|1:]))")(), 1L);
  EXPECT_TRUE(c().compileFn<bool()>("fmap(\\x.x+1L, fixedRange::[:long|1:])[0:] == [1L]")());
  EXPECT_TRUE(c().compileFn<bool()>("fmap(\\x.x+1L, fixedRange::[:long|4:])[0:] == [1L, 2L, 3L, 4L]")());
  EXPECT_TRUE(c().compileFn<bool()>("fmap(\\x.x*x, fixedRange::[:long|7:])[0:] == [0L, 1L, 4L, 9L, 16L, 25L, 36L]")());
  // a result with elements of another size than those read
  EXPECT_TRUE(c().compileFn<bool()>("fmap(\\x.x == 2L, fixedRange::[:long|4:])[0:] == [false, false, true, false]")());
  EXPECT_TRUE(c().compileFn<bool()>("fmap(\\x.(x, x+1L), fixedRange::[:long|3:])[0:] == [(0L, 1L), (1L, 2L), (2L, 3L)]")());
  EXPECT_EQ(c().compileFn<long()>("salength(fmap(\\x.[x], fixedRange::[:long|5:]))")(), 5L);
  EXPECT_EQ(c().compileFn<long()>("sum(concat(fmap(\\x.[x, x], fixedRange::[:long|5:])[0:]))")(), 20L);
  // and mapped again
  EXPECT_TRUE(c().compileFn<bool()>("fmap(\\x.x+1L, fmap(\\x.x*2L, fixedRange::[:long|3:]))[0:] == [1L, 3L, 5L]")());
}

// a bit vector's first byte, and then the rest, are written before it is
// returned (lean/HobbesCore/FillBitvec.lean): no bit of a new one is set,
// whatever the memory held before
TEST(Arrays, NewBitvecWritesEveryByte) {
  EXPECT_EQ(c().compileFn<long()>("bvLength(newBitvec(13L))")(), 13L);
  for (size_t k = 0; k < 3; ++k) {
    // (leave something other than zeros behind in the region)
    EXPECT_EQ(c().compileFn<long()>("sum(map(\\x.x+255L, [0L..99L]))")(), 30450L);
    hobbes::resetMemoryPool();
    EXPECT_TRUE(c().compileFn<bool()>("let bv = newBitvec(203L) in bvLength(bv) == 203L and not(bvIsSet(bv, 0L) or bvIsSet(bv, 7L) or bvIsSet(bv, 100L) or bvIsSet(bv, 202L))")());
    hobbes::resetMemoryPool();
  }
  EXPECT_EQ(c().compileFn<long()>("bvLength(newBitvec(8L))")(), 8L);
  EXPECT_EQ(c().compileFn<long()>("bvLength(whereP(\\x.x > 2L, [1L, 2L, 3L, 4L]))")(), 4L);
}

// the arrays of an array are measured, and then copied one after another to
// a new array of the sum of their lengths (lean/HobbesCore/FillConcat.lean)
TEST(Arrays, ConcatWritesEveryElement) {
  EXPECT_EQ(c().compileFn<long()>("size(concat([[1L, 2L], [3L], [4L, 5L, 6L]]))")(), 6L);
  EXPECT_TRUE(c().compileFn<bool()>("concat([[1L, 2L], [3L], [4L, 5L, 6L]]) == [1L, 2L, 3L, 4L, 5L, 6L]")());
  EXPECT_TRUE(c().compileFn<bool()>("concat([[1L, 2L], [], [3L]]) == [1L, 2L, 3L]")());
  EXPECT_EQ(c().compileFn<long()>("size(concat([]::[[long]]))")(), 0L);
  EXPECT_TRUE(c().compileFn<bool()>("concat([\"ab\", \"\", \"cde\"]) == \"abcde\"")());
  // the same of a list of arrays
  EXPECT_EQ(c().compileFn<long()>("size(alflatten(cons([1L, 2L], cons([3L], cons([4L, 5L, 6L], nil())))))")(), 6L);
  EXPECT_TRUE(c().compileFn<bool()>("alflatten(cons([1L, 2L], cons([]::[long], cons([3L], nil())))) == [1L, 2L, 3L]")());
  EXPECT_EQ(c().compileFn<long()>("size(alflatten(nil()::(^x.(()+([long]*x)))))")(), 0L);
}

// filterMap fills one array with what f answers and a second with the values
// among them, sized by the count the first pass made
TEST(Arrays, FilterMapWritesEveryElement) {
  EXPECT_EQ(c().compileFn<long()>("size(filterMap(\\x.if (x > 1L) then |1=x+1L| else |0=()|, [1L, 2L, 3L]))")(), 2L);
  EXPECT_TRUE(c().compileFn<bool()>("filterMap(\\x.if (x > 1L) then |1=x+1L| else |0=()|, [1L, 2L, 3L]) == [3L, 4L]")());
  EXPECT_EQ(c().compileFn<long()>("size(filterMap(\\x.(|0=()|::(()+long)), [1L, 2L, 3L]))")(), 0L);
  EXPECT_TRUE(c().compileFn<bool()>("filterMap(\\x.(|1=x|::(()+long)), []::[long]) == ([]::[long])")());
  EXPECT_TRUE(c().compileFn<bool()>("filterMap(\\x.(|1=(x, 'a')|::(()+(long*char))), [1L, 2L]) == [(1L, 'a'), (2L, 'a')]")());
  // the same through the classes a comprehension uses, with a plain function and a closure
  EXPECT_EQ(c().compileFn<long()>("size(ffilterMMap(\\x.if (x > 1L) then |1=x+1L| else |0=()|, [1L, 2L, 3L]))")(), 2L);
  EXPECT_TRUE(c().compileFn<bool()>("ffilterMMap(\\x.if (x > 1L) then |1=x+1L| else |0=()|, [1L, 2L, 3L]) == [3L, 4L]")());
  EXPECT_EQ(c().compileFn<long()>("size((\\y.ffilterMMap(\\x.if (x > y) then |1=x+1L| else |0=()|, [1L, 2L, 3L]))(1L))")(), 2L);
  EXPECT_TRUE(c().compileFn<bool()>("(\\y.ffilterMMap(\\x.if (x > y) then |1=x+1L| else |0=()|, [1L, 2L, 3L]))(1L) == [3L, 4L]")());
}

// an array of records holds the records themselves, so these loops copy each
// one into its cell; the proofs are of any element that has a type
// (lean/HobbesCore/Copy.lean)
TEST(Arrays, FillLoopsCopyRecords) {
  EXPECT_TRUE(c().compileFn<bool()>("repeat((1L, 'a'), 3L) == [(1L, 'a'), (1L, 'a'), (1L, 'a')]")());
  EXPECT_TRUE(c().compileFn<bool()>("reverse([(1L, 'a'), (2L, 'b')]) == [(2L, 'b'), (1L, 'a')]")());
  EXPECT_TRUE(c().compileFn<bool()>(
    "selectRange([(1L, 'a'), (2L, 'b'), (3L, 'c')], 1L, 3L) == [(2L, 'b'), (3L, 'c')]")());
  EXPECT_TRUE(c().compileFn<bool()>("unzip([((1L, 2L), 'a'), ((3L, 4L), 'b')]) == ([(1L, 2L), (3L, 4L)], \"ab\")")());
}

// whereB and selectB make an array with a place for every bit set in the
// vector's bytes and write one for each bit set below its length; what they
// return is as long as what they wrote
TEST(Arrays, WhereBAndSelectBReturnWhatTheyWrote) {
  EXPECT_TRUE(c().compileFn<bool()>("whereB(whereP(\\x.x > 1L, [1L, 2L, 3L])) == [1L, 2L]")());
  EXPECT_TRUE(c().compileFn<bool()>("selectB([\"a\", \"b\", \"c\"], whereP(\\x.x > 1L, [1L, 2L, 3L])) == [\"b\", \"c\"]")());
  EXPECT_TRUE(c().compileFn<bool()>("size(whereB(whereP(\\x.x > 9L, [1L, 2L, 3L]))) == 0L")());

  // a vector of three bits whose last byte has bits set past the third
  EXPECT_TRUE(c().compileFn<bool()>("whereB(convert([0X03, 0Xff]) :: bitvec) == [0L, 1L, 2L]")());
  EXPECT_TRUE(c().compileFn<bool()>("selectB([\"a\", \"b\", \"c\"], convert([0X03, 0Xff]) :: bitvec) == [\"a\", \"b\", \"c\"]")());
  EXPECT_TRUE(c().compileFn<bool()>("selectB([1L, 2L, 3L], convert([0X03, 0Xfd]) :: bitvec) == [1L, 3L]")());
}

// The arrays whereB and selectB return are allocated without being filled
// with zeros: everything in what they return is something they wrote (the
// Lean model proves it of these two expressions' terms: see lean/README.md).
TEST(Arrays, WhereBAndSelectBWriteAllTheyReturn) {
  for (size_t k = 0; k < 3; ++k) {
    // (leave something other than zeros behind in the region)
    EXPECT_EQ(c().compileFn<long()>("sum(map(\\x.x+1L, [0L..9999L]))")(), 50005000L);
    hobbes::resetMemoryPool();

    EXPECT_EQ(c().compileFn<long()>("size(whereB(convert([0X03, 0Xff]) :: bitvec))")(), 3L);
    EXPECT_EQ(c().compileFn<long()>("sum(whereB(convert([0X03, 0Xff]) :: bitvec))")(), 3L);
    hobbes::resetMemoryPool();
    EXPECT_EQ(c().compileFn<long()>("size(selectB([1L, 2L, 3L], convert([0X03, 0Xfd]) :: bitvec))")(), 2L);
    EXPECT_EQ(c().compileFn<long()>("sum(selectB([1L, 2L, 3L], convert([0X03, 0Xfd]) :: bitvec))")(), 4L);
    hobbes::resetMemoryPool();
  }
  // a vector of no bits, and one whose bytes are all there is of it
  EXPECT_EQ(c().compileFn<long()>("size(whereB(convert([0X00]) :: bitvec))")(), 0L);
  EXPECT_EQ(c().compileFn<long()>("size(whereB(convert([0X00, 0Xff, 0X01]) :: bitvec))")(), 9L);
  EXPECT_EQ(c().compileFn<long()>("size(selectB([1L, 2L], convert([0X00]) :: bitvec))")(), 0L);
#if !defined(__APPLE__)
  // (not on macOS: see AnIndexOutsideAnArrayIsRefused)
  // a first byte that claims more bits than the vector has bytes for: the
  // loop stops at the byte that is not there
  EXPECT_EXCEPTION(c().compileFn<long()>("size(whereB(convert([0X09, 0X01]) :: bitvec))")());
  EXPECT_EXCEPTION(c().compileFn<long()>("size(selectB([1L, 2L], convert([0X09, 0X01]) :: bitvec))")());
  // more bits set than the array has elements
  EXPECT_EXCEPTION(c().compileFn<long()>("size(selectB([1L, 2L], convert([0X00, 0Xff]) :: bitvec))")());
#endif
}
