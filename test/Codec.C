#include <hobbes/hobbes.H>
#include <hobbes/util/codec.H>
#include "test.H"

#include <csetjmp>
#include <cstring>
#include <unistd.h>

#if defined(__APPLE__)
#  include <malloc/malloc.h>
#elif defined(__GLIBC__)
#  include <malloc.h>
#endif

namespace hobbes {
long fdReadBlockLen(int, long);
void fdRejectBlockTag(int, int);
void readOrMark(int, char*, size_t);
void writeOrMark(int, const char*, size_t);
}

using namespace hobbes;

namespace {
int pipeContaining(const void* data, size_t size) {
  int fds[2];
  if (pipe(fds) != 0) {
    throw std::runtime_error("failed to make test pipe");
  }
  if (size != 0 && write(fds[1], data, size) != static_cast<ssize_t>(size)) {
    close(fds[0]);
    close(fds[1]);
    throw std::runtime_error("failed to write test pipe");
  }
  close(fds[1]);
  return fds[0];
}

void expectBlockLengthRejected(const void* data, size_t size, const std::string& reason, long elemBytes = 8) {
  const int fd = pipeContaining(data, size);
  bool rejected = false;
  try {
    static_cast<void>(fdReadBlockLen(fd, elemBytes));
  } catch (const std::exception& ex) {
    rejected = true;
    EXPECT_TRUE(std::string(ex.what()).find(reason) != std::string::npos);
  }
  EXPECT_TRUE(rejected);
  // nobody defers failures on this descriptor, so nothing is kept for it
  EXPECT_FALSE(unmarkBadFD(fd));
  close(fd);
}

// a descriptor whose failures are deferred for as long as this lives
struct DeferredFD {
  int fd;
  explicit DeferredFD(int fd) : fd(fd) { deferFDFailures(fd); }
  ~DeferredFD() { stopDeferringFDFailures(this->fd); close(this->fd); }
};
}

TEST(Codec, AFailedReadThrows) {
  // four of the eight bytes of a long, and then the end of the stream
  const int half = 7;
  const int fd = pipeContaining(&half, sizeof(half));
  long x = -1;
  bool failed = false;
  try {
    readOrMark(fd, reinterpret_cast<char*>(&x), sizeof(x));
  } catch (const std::exception&) {
    failed = true;
  }
  EXPECT_TRUE(failed);
  EXPECT_FALSE(unmarkBadFD(fd));
  close(fd);

#if !defined(__APPLE__)
  // and through the compiled decode, which is how a call to a spawned process
  // reads its reply: a pair whose second half never arrived is not a pair
  // with a zero in it (not on macOS, see expectDecodeThrows)
  cc compiler;
  auto readPair = compiler.compileFn<const std::pair<long,long>*(int)>(
    "fd", "readFrom(fd) :: (long*long)");
  const long first = 42;
  const int pfd = pipeContaining(&first, sizeof(first));
  failed = false;
  try {
    static_cast<void>(readPair(pfd));
  } catch (const std::exception&) {
    failed = true;
  }
  EXPECT_TRUE(failed);
  close(pfd);
#endif
}

TEST(Codec, AFailedWriteThrows) {
  int fds[2];
  EXPECT_EQ(pipe(fds), 0);
  close(fds[0]);
  close(fds[1]);
  const long x = 1;
  bool failed = false;
  try {
    writeOrMark(fds[1], reinterpret_cast<const char*>(&x), sizeof(x));
  } catch (const std::exception&) {
    failed = true;
  }
  EXPECT_TRUE(failed);
}

TEST(Codec, AnOwnerCanDeferFailuresAndCollectThem) {
  const int half = 7;
  {
    DeferredFD d(pipeContaining(&half, sizeof(half)));
    EXPECT_FALSE(unmarkBadFD(d.fd));

    // the read is filled with zeros and the failure is kept
    long x = -1;
    readOrMark(d.fd, reinterpret_cast<char*>(&x), sizeof(x));
    EXPECT_EQ(x, 0L);
    EXPECT_TRUE(unmarkBadFD(d.fd));
    // collected once
    EXPECT_FALSE(unmarkBadFD(d.fd));

    // a refused length throws all the same, and is kept as well
    bool rejected = false;
    try {
      static_cast<void>(fdReadBlockLen(d.fd, 8));
    } catch (const std::exception&) {
      rejected = true;
    }
    EXPECT_TRUE(rejected);
    EXPECT_TRUE(unmarkBadFD(d.fd));
  }

  // a failure that was never collected goes with its descriptor: the next
  // owner of the same number starts clean
  int fd = pipeContaining(nullptr, 0);
  deferFDFailures(fd);
  long x = -1;
  readOrMark(fd, reinterpret_cast<char*>(&x), sizeof(x));
  stopDeferringFDFailures(fd);
  EXPECT_FALSE(unmarkBadFD(fd));
  deferFDFailures(fd);
  EXPECT_FALSE(unmarkBadFD(fd));
  stopDeferringFDFailures(fd);
  close(fd);
}

TEST(Codec, BlockArrayLengthIsBoundedAndComplete) {
  const long ordinary = 3;
  int fd = pipeContaining(&ordinary, sizeof(ordinary));
  EXPECT_EQ(fdReadBlockLen(fd, 8), ordinary);
  EXPECT_FALSE(unmarkBadFD(fd));
  close(fd);

  const long negative = -1;
  expectBlockLengthRejected(&negative, sizeof(negative), "out of range");

  // 2^28 8-byte elements is the default limit of 2 GiB
  const long overCap = (1L << 28) + 1;
  expectBlockLengthRejected(&overCap, sizeof(overCap), "out of range");

  const long partial = 7;
  expectBlockLengthRejected(&partial, sizeof(partial) / 2, "truncated");
  expectBlockLengthRejected(nullptr, 0, "truncated");
}

TEST(Codec, BlockArrayStillDecodesValidInput) {
  const long n = 3;
  const unsigned char payload[] = {4, 5, 6};
  int fds[2];
  EXPECT_EQ(pipe(fds), 0);
  fdwrite(fds[1], reinterpret_cast<const char*>(&n), sizeof(n));
  fdwrite(fds[1], payload, sizeof(payload));
  close(fds[1]);

  cc compiler;
  auto readBytes = compiler.compileFn<const array<unsigned char>*(int)>(
    "fd", "readFrom(fd) :: [byte]");
  const array<unsigned char>* result = readBytes(fds[0]);
  EXPECT_EQ(result->size, static_cast<size_t>(n));
  EXPECT_TRUE(std::memcmp(result->data, payload, sizeof(payload)) == 0);
  close(fds[0]);
}

namespace {
// sets the BlockCodec array byte limit for one test and restores it after
struct BlockCodecArrayLimit {
  size_t saved;
  explicit BlockCodecArrayLimit(size_t n) : saved(maxBlockCodecArrayBytes()) { setMaxBlockCodecArrayBytes(n); }
  ~BlockCodecArrayLimit() { setMaxBlockCodecArrayBytes(this->saved); }
};

template <typename T>
void put(std::string* out, const T& x) {
  out->append(reinterpret_cast<const char*>(&x), sizeof(x));
}

std::string lengthOnly(long n) {
  std::string wire;
  put(&wire, n);
  return wire;
}

std::string tagOnly(int tag) {
  std::string wire;
  put(&wire, tag);
  return wire;
}

// A decode run on bytes held in memory, the way the net REPL server runs one
// (lib/hobbes/ipc/net.C): the channel's callbacks leave the decode with
// siglongjmp when its input runs out or is refused. That is how a refusal is
// observed here, because it is the only way out of compiled code that works
// on every platform. An exception thrown through compiled frames ends the
// process on macOS, and has done so intermittently on Linux too.
//
// The channel is not a local of the function that calls sigsetjmp, as it is
// changed between that call and the jump back.
struct ChannelRun {
  FDMemoryChannel  ch;
  FDMemoryChannel* prev = nullptr;
  sigjmp_buf       left; // jumped to with 1 (out of bytes) or 2 (refused)
};

enum class Decoded { Whole, Short, Refused };

// no descriptor has this number, so nothing here can be read from a real one
const int channelFD = 1 << 20;

template <typename F>
#if defined(__GNUC__)
__attribute__((noinline))
#endif
Decoded runOnChannel(ChannelRun& d, const F& f) {
  d.prev = setFDMemoryChannel(&d.ch);
  switch (sigsetjmp(d.left, 0)) {
  case 0:
    break;
  case 1:
    setFDMemoryChannel(d.prev);
    return Decoded::Short;
  default:
    setFDMemoryChannel(d.prev);
    return Decoded::Refused;
  }
  f();
  setFDMemoryChannel(d.prev);
  return Decoded::Whole;
}

void openChannel(ChannelRun* d, const char* in, size_t inLen) {
  d->ch.fd        = channelFD;
  d->ch.in        = in;
  d->ch.inLen     = inLen;
  d->ch.inPos     = 0;
  d->ch.refill    = [d](FDMemoryChannel*) -> bool { siglongjmp(d->left, 1); };
  d->ch.malformed = [d](FDMemoryChannel*) { siglongjmp(d->left, 2); };
}

// decode 'wire' from memory; '*out' is set only for Decoded::Whole
template <typename R>
Decoded decodeOnChannel(R (*decode)(int), const std::string& wire, R* out = nullptr) {
  ChannelRun d;
  openChannel(&d, wire.data(), wire.size());
  R r = R();
  R* pr = &r;
  const Decoded how = runOnChannel(d, [decode, pr]() { *pr = decode(channelFD); });
  if (how == Decoded::Whole) {
    EXPECT_EQ(d.ch.inPos, wire.size());
    if (out != nullptr) {
      *out = r;
    }
  }
  return how;
}

// Bytes that should decode, decoded from memory and then from a descriptor.
// From memory first: if they are refused there, that is a failed expectation,
// where from a descriptor it would be an exception through compiled code.
template <typename R>
R decodeFrom(R (*decode)(int), const std::string& wire) {
  EXPECT_TRUE(decodeOnChannel(decode, wire) == Decoded::Whole);

  const int fd = pipeContaining(wire.data(), wire.size());
  R r = decode(fd);
  EXPECT_FALSE(unmarkBadFD(fd));
  close(fd);
  return r;
}

template <typename R>
void expectDecodeRefused(R (*decode)(int), const std::string& wire) {
  EXPECT_TRUE(decodeOnChannel(decode, wire) == Decoded::Refused);
}

#if !defined(__APPLE__)
// From a descriptor a refusal is an exception thrown through the compiled
// decode. Not on macOS: the JIT's frames carry no unwind information the
// system unwinder can use, so the throw terminates the process there rather
// than unwinding to the catch (see newArrayRefusesALengthItCannotAllocate in
// Arrays.C). Used sparingly on Linux as well.
template <typename R>
void expectDecodeThrows(R (*decode)(int), const std::string& wire, const std::string& reason) {
  const int fd = pipeContaining(wire.data(), wire.size());
  bool rejected = false;
  try {
    static_cast<void>(decode(fd));
  } catch (const std::exception& ex) {
    rejected = true;
    EXPECT_TRUE(std::string(ex.what()).find(reason) != std::string::npos);
  }
  EXPECT_TRUE(rejected);
  EXPECT_FALSE(unmarkBadFD(fd));
  close(fd);
}
#endif

// bytes the allocator has handed out and not had back, where that can be asked
bool heapBytesInUse(size_t* n) {
#if defined(__APPLE__)
  malloc_statistics_t st;
  malloc_zone_statistics(nullptr, &st);
  *n = st.size_in_use;
  return true;
#elif defined(__GLIBC__) && defined(__GLIBC_PREREQ)
#  if __GLIBC_PREREQ(2, 33)
  *n = mallinfo2().uordblks;
  return true;
#  else
  static_cast<void>(n);
  return false;
#  endif
#else
  static_cast<void>(n);
  return false;
#endif
}

long codecTestTicks = 0;
void codecTestTick() { ++codecTestTicks; }
}

TEST(Codec, BlockArrayLengthIsBoundedInBytes) {
  // the default limit is in bytes: 2^28 64-byte records was within the old
  // fixed element-count cap, and is 16 GiB
  EXPECT_EQ(maxBlockCodecArrayBytes(), size_t(1) << 31);
  const long manyRecords = 1L << 28;
  expectBlockLengthRejected(&manyRecords, sizeof(manyRecords), "out of range", 64);

  const long atLimit = (1L << 31) / 64;
  int fd = pipeContaining(&atLimit, sizeof(atLimit));
  EXPECT_EQ(fdReadBlockLen(fd, 64), atLimit);
  close(fd);
  const long overLimit = atLimit + 1;
  expectBlockLengthRejected(&overLimit, sizeof(overLimit), "out of range", 64);

  // elements that occupy no memory count a byte each, which keeps the length
  // itself in range (what keeps a decode from looping over them is tested in
  // ZeroSizeElementsAreNotReadOneByOne)
  const long unitsAtLimit = 1L << 31;
  fd = pipeContaining(&unitsAtLimit, sizeof(unitsAtLimit));
  EXPECT_EQ(fdReadBlockLen(fd, 0), unitsAtLimit);
  close(fd);
  const long manyUnits = (1L << 31) + 1;
  expectBlockLengthRejected(&manyUnits, sizeof(manyUnits), "out of range", 0);
}

TEST(Codec, BlockTagRefusalThrowsAndIsKeptForAnOwnerThatDefers) {
  // what the prelude calls for a tag that names no constructor, called here
  // directly so that the exception crosses no compiled frame
  for (bool deferred : {false, true}) {
    const int fd = pipeContaining(nullptr, 0);
    if (deferred) deferFDFailures(fd);
    bool rejected = false;
    try {
      fdRejectBlockTag(fd, 7);
    } catch (const std::exception& ex) {
      rejected = true;
      EXPECT_TRUE(std::string(ex.what()).find("tag is out of range: 7") != std::string::npos);
    }
    EXPECT_TRUE(rejected);
    EXPECT_EQ(unmarkBadFD(fd), deferred);
    if (deferred) stopDeferringFDFailures(fd);
    close(fd);
  }
}

TEST(Codec, RecordArrayLengthIsBoundedInBytes) {
  // one 8-byte header naming 2^28 records of 64 bytes each is refused before
  // anything is allocated for it. The old cap of 2^28 elements allowed it
  cc compiler;
  auto readRecords = compiler.compileFn<const array<long>*(int)>(
    "fd", "unsafeCast(readFrom(fd) :: [{a:long,b:long,c:long,d:long,e:long,f:long,g:long,h:long}])");
  expectDecodeRefused(readRecords, lengthOnly(1L << 28));

  // and the same for an array whose elements hold arrays, sized by what each
  // element occupies (a long and an array reference, 16 bytes): 2^27+1 of
  // them is past 2 GiB, and was also within the old cap
  auto readKeyed = compiler.compileFn<const array<long>*(int)>(
    "fd", "unsafeCast(readFrom(fd) :: [{k:long,v:[byte]}])");
  expectDecodeRefused(readKeyed, lengthOnly((1L << 27) + 1));

  // a refused decode from memory marks no descriptor
  EXPECT_FALSE(unmarkBadFD(channelFD));
}

TEST(Codec, ARecordReadFromAConnectionHasEachMemberRead) {
  // the record is not zeroed: each member is read into it, in order, and a member that is
  // a record is read into where it is
  cc compiler;
  char bytes[20];
  const int  i = 3;
  const long l = 4, m = 5;
  memcpy(bytes, &i, 4);
  memcpy(bytes + 4, &l, 8);
  memcpy(bytes + 12, &m, 8);

  auto readA = compiler.compileFn<int(int)>("fd", "(readFrom(fd) :: {a:int, b:long}).a");
  auto readB = compiler.compileFn<long(int)>("fd", "(readFrom(fd) :: {a:int, b:long}).b");
  auto readT = compiler.compileFn<long(int)>("fd", "(readFrom(fd) :: (int * long)).1");
  auto readY = compiler.compileFn<long(int)>("fd", "(readFrom(fd) :: {a:{x:int, y:long}, b:long}).a.y");
  auto readZ = compiler.compileFn<long(int)>("fd", "(readFrom(fd) :: {a:{x:int, y:long}, b:long}).b");

  int fd = pipeContaining(bytes, 12);
  EXPECT_EQ(readA(fd), 3);
  close(fd);
  fd = pipeContaining(bytes, 12);
  EXPECT_EQ(readB(fd), 4L);
  close(fd);
  fd = pipeContaining(bytes, 12);
  EXPECT_EQ(readT(fd), 4L);
  close(fd);
  fd = pipeContaining(bytes, 20);
  EXPECT_EQ(readY(fd), 4L);
  close(fd);
  fd = pipeContaining(bytes, 20);
  EXPECT_EQ(readZ(fd), 5L);
  close(fd);
}

TEST(Codec, BlockArrayByteLimitIsConfigurable) {
  cc compiler;
  auto readLongs = compiler.compileFn<const array<long>*(int)>(
    "fd", "readFrom(fd) :: [long]");
  auto readPairs = compiler.compileFn<long(int)>(
    "fd", "sum([p.x + p.y | p <- readFrom(fd) :: [{x:long,y:long}]])");
  auto readNested = compiler.compileFn<long(int)>(
    "fd", "length(readFrom(fd) :: [[byte]])");

  {
    BlockCodecArrayLimit limit(64);
    EXPECT_EQ(maxBlockCodecArrayBytes(), size_t(64));

    std::string eightLongs = lengthOnly(8);
    for (long i = 0; i < 8; ++i) {
      put(&eightLongs, i);
    }
    EXPECT_EQ(decodeFrom(readLongs, eightLongs)->size, size_t(8));
    expectDecodeRefused(readLongs, lengthOnly(9));

    // 16-byte records: 4 fit in 64 bytes, 5 do not
    std::string fourPairs = lengthOnly(4);
    for (long i = 0; i < 8; ++i) {
      put(&fourPairs, i);
    }
    EXPECT_EQ(decodeFrom(readPairs, fourPairs), 28L);
    expectDecodeRefused(readPairs, lengthOnly(5));

    // 8-byte array references: 8 fit, 9 do not
    std::string eightEmpty = lengthOnly(8);
    for (long i = 0; i < 8; ++i) {
      put(&eightEmpty, 0L);
    }
    EXPECT_EQ(decodeFrom(readNested, eightEmpty), 8L);
    expectDecodeRefused(readNested, lengthOnly(9));

    // the limit is on each header by itself: an inner array is refused on
    // its own length, after an outer one that was accepted
    auto readLongArrays = compiler.compileFn<long(int)>(
      "fd", "length(readFrom(fd) :: [[long]])");
    std::string innerTooLong = lengthOnly(1);
    put(&innerTooLong, 9L);
    expectDecodeRefused(readLongArrays, innerTooLong);
  }
  EXPECT_EQ(maxBlockCodecArrayBytes(), size_t(1) << 31);

  // 0 admits only empty arrays
  {
    BlockCodecArrayLimit limit(0);
    EXPECT_EQ(decodeFrom(readLongs, lengthOnly(0))->size, size_t(0));
    expectDecodeRefused(readLongs, lengthOnly(1));
  }
  EXPECT_EQ(maxBlockCodecArrayBytes(), size_t(1) << 31);
}

TEST(Codec, EnumTagMustNameAConstructor) {
  cc compiler;
  auto readColor = compiler.compileFn<const array<char>*(int)>(
    "fd", "show(readFrom(fd) :: |Red,Green,Blue|)");
  EXPECT_EQ(makeStdString(decodeFrom(readColor, tagOnly(0))), std::string("|Red|"));
  EXPECT_EQ(makeStdString(decodeFrom(readColor, tagOnly(2))), std::string("|Blue|"));
  expectDecodeRefused(readColor, tagOnly(3));
  expectDecodeRefused(readColor, tagOnly(-1));

  // constructor IDs need not be 0..n-1: those of the type are accepted, and
  // nothing else is
  auto readLevel = compiler.compileFn<const array<char>*(int)>(
    "fd", "show(readFrom(fd) :: |Lo(1),Hi(5)|)");
  EXPECT_EQ(makeStdString(decodeFrom(readLevel, tagOnly(5))), std::string("|Hi|"));
  EXPECT_EQ(makeStdString(decodeFrom(readLevel, tagOnly(1))), std::string("|Lo|"));
  expectDecodeRefused(readLevel, tagOnly(0));
  expectDecodeRefused(readLevel, tagOnly(2));
  expectDecodeRefused(readLevel, tagOnly(-5));
}

TEST(Codec, VariantTagMustNameAConstructor) {
  cc compiler;
  auto readVar = compiler.compileFn<const array<char>*(int)>(
    "fd", "show(readFrom(fd) :: |a:int,b:long|)");

  std::string second = tagOnly(1);
  put(&second, 42L);
  EXPECT_EQ(makeStdString(decodeFrom(readVar, second)), std::string("|b=42|"));

  // a tag past the last constructor, or below the first, used to be read as
  // the last constructor
  std::string past = tagOnly(2);
  put(&past, 42L);
  expectDecodeRefused(readVar, past);
  std::string negative = tagOnly(-1);
  put(&negative, 42L);
  expectDecodeRefused(readVar, negative);
}

TEST(Codec, BoolIsTheLowBitOfItsByte) {
  cc compiler;

  // a peer can send any byte for a bool, and its other bits don't count
  auto readBool  = compiler.compileFn<int(int)>("fd", "if (readFrom(fd) :: bool) then 11 else 10");
  auto readBools = compiler.compileFn<const array<unsigned char>*(int)>("fd", "unsafeCast(readFrom(fd) :: [bool])");
  for (int b = 0; b < 256; ++b) {
    const std::string wire(1, static_cast<char>(b));
    EXPECT_EQ(decodeFrom(readBool, wire), 10 + (b & 1));
    EXPECT_EQ(static_cast<int>(decodeFrom(readBools, lengthOnly(1) + wire)->data[0]), b & 1);
  }

  // and what is sent for one is 0 or 1, whether the bool was computed or was
  // loaded from memory with something else in its byte
  auto writeOdd    = compiler.compileFn<void(int, int)>("fd", "n", "writeTo(fd, iand(n, 1) != 0)");
  auto writeStored = compiler.compileFn<void(int, const array<unsigned char>*)>("fd", "bs", "writeTo(fd, (unsafeCast(bs) :: [bool])[0])");
  array<unsigned char>* stored = makeArray<unsigned char>(1);
  for (int b = 0; b < 256; ++b) {
    ChannelRun d;
    openChannel(&d, nullptr, 0);
    stored->data[0] = static_cast<unsigned char>(b);
    EXPECT_TRUE(runOnChannel(d, [=]() { writeOdd(channelFD, b); writeStored(channelFD, stored); }) == Decoded::Whole);
    EXPECT_TRUE(d.ch.out == std::string(2, static_cast<char>(b & 1)));
  }
}

#if !defined(__APPLE__)
TEST(Codec, RefusalFromADescriptorThrowsThroughTheDecode) {
  // one length and one tag, to show that the compiled decode reaches the
  // same refusals when it reads a descriptor (see expectDecodeThrows)
  cc compiler;
  auto readRecords = compiler.compileFn<const array<long>*(int)>(
    "fd", "unsafeCast(readFrom(fd) :: [{a:long,b:long,c:long,d:long,e:long,f:long,g:long,h:long}])");
  expectDecodeThrows(readRecords, lengthOnly(1L << 28), "length is out of range");

  auto readColor = compiler.compileFn<const array<char>*(int)>(
    "fd", "show(readFrom(fd) :: |Red,Green,Blue|)");
  expectDecodeThrows(readColor, tagOnly(3), "tag is out of range");
}
#endif

TEST(Codec, RefusalOnAChannelLeavesNothingAllocated) {
  // A channel's 'malformed' handler may leave by siglongjmp, so a refusal may
  // own nothing when it calls it. The refusals used to build their message
  // first, and lost it (192 bytes for a length, 48 for a tag) every time
  const int  rounds = 20000;
  const long badLength = -1;

  ChannelRun d;
  int    refused = 0;
  size_t before = 0;
  const bool measured = heapBytesInUse(&before);

  for (int i = 0; i < rounds; ++i) {
    openChannel(&d, reinterpret_cast<const char*>(&badLength), sizeof(badLength));
    if (runOnChannel(d, []() { static_cast<void>(fdReadBlockLen(channelFD, 8)); }) == Decoded::Refused) {
      ++refused;
    }
  }
  for (int i = 0; i < rounds; ++i) {
    openChannel(&d, nullptr, 0);
    if (runOnChannel(d, []() { fdRejectBlockTag(channelFD, 7); }) == Decoded::Refused) {
      ++refused;
    }
  }
  EXPECT_EQ(refused, 2 * rounds);

  size_t after = 0;
  if (measured && heapBytesInUse(&after) && after > before) {
    // well under the smaller of the two old leaks (48 bytes a round, over
    // half of the rounds), with room for whatever else the process allocates
    EXPECT_TRUE(after - before < size_t(rounds) * 8);
  }
}

TEST(Codec, ZeroSizeElementsAreNotReadOneByOne) {
  // An element that occupies no memory encodes to no bytes, so the length in
  // an array header is all there is to such an array, and a decode that
  // looped over its elements would run for as long as 8 bytes from the peer
  // said: 2^31 iterations at the default limit, for nothing.
  cc compiler;

  // Counted rather than timed: an element type of no size whose readFrom
  // counts its calls is called once when read by itself, and not at all for
  // the elements of an array.
  codecTestTicks = 0;
  compiler.bind("codecTestTick", &codecTestTick);
  compile(&compiler, compiler.readModule(
    "data Tick = ()\n"
    "instance BlockCodec Tick where\n"
    "  readFrom fd = let _ = codecTestTick() in unsafeCast(())\n"
    "  writeTo fd _ = ()\n"));

  auto readTick = compiler.compileFn<long(int)>("fd", "let t = (readFrom(fd) :: Tick) in 1L");
  EXPECT_EQ(decodeFrom(readTick, std::string()), 1L);
  EXPECT_EQ(codecTestTicks, 2L); // once from memory, once from a descriptor

  codecTestTicks = 0;
  auto readTicks = compiler.compileFn<long(int)>("fd", "length(readFrom(fd) :: [Tick])");
  EXPECT_EQ(decodeFrom(readTicks, lengthOnly(1000)), 1000L);
  EXPECT_EQ(codecTestTicks, 0L);

  // an element that does occupy memory is still read each time
  compile(&compiler, compiler.readModule(
    "data Tock = int\n"
    "instance BlockCodec Tock where\n"
    "  readFrom fd = let _ = codecTestTick() in unsafeCast(0)\n"
    "  writeTo fd _ = ()\n"));
  auto readTocks = compiler.compileFn<long(int)>("fd", "length(readFrom(fd) :: [Tock])");
  EXPECT_EQ(decodeFrom(readTocks, lengthOnly(1000)), 1000L);
  EXPECT_EQ(codecTestTicks, 2000L);

  // Every type the prelude encodes to no bytes is one that occupies none.
  // These decode the longest array the default limit admits; each would be
  // 2^31 iterations if it were read element by element.
  const long most = 1L << 31;
  auto readUnits = compiler.compileFn<long(int)>("fd", "length(readFrom(fd) :: [()])");
  EXPECT_EQ(decodeFrom(readUnits, lengthOnly(5)), 5L);
  EXPECT_EQ(decodeFrom(readUnits, lengthOnly(most)), most);
  expectDecodeRefused(readUnits, lengthOnly(most + 1));
  expectDecodeRefused(readUnits, lengthOnly(-1));

  auto readUnitRecords = compiler.compileFn<long(int)>("fd", "length(readFrom(fd) :: [{a:(),b:()}])");
  EXPECT_EQ(decodeFrom(readUnitRecords, lengthOnly(most)), most);
  auto readUnitTuples = compiler.compileFn<long(int)>("fd", "length(readFrom(fd) :: [(()*{a:()})])");
  EXPECT_EQ(decodeFrom(readUnitTuples, lengthOnly(most)), most);
  auto readUnitArrays = compiler.compileFn<long(int)>("fd", "length(readFrom(fd) :: [[:()|4:]])");
  EXPECT_EQ(decodeFrom(readUnitArrays, lengthOnly(most)), most);

  // nested: each inner header is 8 bytes read, and no more work than that
  auto readNestedUnits = compiler.compileFn<long(int)>(
    "fd", "sum([length(us) | us <- readFrom(fd) :: [[()]]])");
  std::string nested = lengthOnly(3);
  put(&nested, most);
  put(&nested, 0L);
  put(&nested, most);
  EXPECT_EQ(decodeFrom(readNestedUnits, nested), 2 * most);
}

// An array in a file's mapping can have its length changed by the file's writer
// at any moment: what is sent has to be the length that goes ahead of it and
// that many elements, or everything after it is read out of place. Here the
// array's length goes up as its first element is written.
static array<long>* arrayBeingWritten = nullptr;

static long growArrayBeingWritten() {
  arrayBeingWritten->size = 4;
  return 7;
}

TEST(Codec, writtenArrayIsAsLongAsItSays) {
  cc compiler;
  compiler.bind("growArrayBeingWritten", &growArrayBeingWritten);
  compile(&compiler, compiler.readModule(
    "data Growing = long\n"
    "instance BlockCodec Growing where\n"
    "  readFrom fd = unsafeCast(readFrom(fd) :: long)\n"
    "  writeTo fd _ = writeTo(fd, growArrayBeingWritten())\n"));
  auto send = compiler.compileFn<void(int, array<long>*)>("fd", "xs", "writeTo(fd, unsafeCast(xs) :: [Growing])");

  arrayBeingWritten = makeArray<long>(4);
  for (size_t i = 0; i < 4; ++i) {
    arrayBeingWritten->data[i] = 0;
  }
  arrayBeingWritten->size = 2;

  int fds[2];
  EXPECT_EQ(pipe(fds), 0);
  send(fds[1], arrayBeingWritten);
  close(fds[1]);
  long    sent[8] = {};
  ssize_t n       = read(fds[0], sent, sizeof(sent));
  close(fds[0]);
  arrayBeingWritten = nullptr;

  EXPECT_EQ(n, static_cast<ssize_t>(3 * sizeof(long)));
  EXPECT_EQ(sent[0], 2L);
  EXPECT_EQ(sent[1], 7L);
  EXPECT_EQ(sent[2], 7L);
}
